//! Extraction of documentation data from compiled Roc modules.
//!
//! This module provides functions to extract doc comments from source text,
//! build structured type representations, and build `DocModel` structs from a `ModuleEnv`.

const std = @import("std");
const base = @import("base");
const CIR = @import("can").CIR;
const ModuleEnv = @import("can").ModuleEnv;
const types_mod = @import("types").types;

const DocModel = @import("DocModel.zig");
const render_type = @import("render_type.zig");

const Allocator = std.mem.Allocator;
const Ident = base.Ident;

const TypeStore = @import("types").Store;
const Var = types_mod.Var;
const FlatType = types_mod.FlatType;
const NominalType = types_mod.NominalType;

const DocType = DocModel.DocType;
const TypeAnno = CIR.TypeAnno;

/// A doc comment along with the 1-based source line where its first `##`
/// line begins. Used so downstream consumers (e.g. the docs renderer's
/// broken-link reporter) can tie each character of `text` back to a source
/// position.
pub const DocCommentExtract = struct {
    text: []const u8,
    start_line: u32,
};

/// Precomputed index of newline byte positions for O(log n) byte-to-line lookup.
pub const LineIndex = struct {
    /// Sorted array of byte offsets where each `\n` occurs.
    newline_offsets: []const u32,

    pub fn build(allocator: Allocator, source: []const u8) Allocator.Error!LineIndex {
        var list = std.ArrayList(u32).empty;
        errdefer list.deinit(allocator);
        for (source, 0..) |byte, i| {
            if (byte == '\n') {
                try list.append(allocator, @intCast(i));
            }
        }
        return .{ .newline_offsets = try list.toOwnedSlice(allocator) };
    }

    pub fn deinit(self: LineIndex, allocator: Allocator) void {
        allocator.free(self.newline_offsets);
    }

    /// Convert a byte offset to a 1-based line number using binary search.
    pub fn lineOf(self: LineIndex, offset: u32) u32 {
        return @intCast(std.sort.lowerBound(u32, self.newline_offsets, offset, struct {
            fn compare(context: u32, item: u32) std.math.Order {
                return std.math.order(context, item);
            }
        }.compare) + 1);
    }
};

/// Extract the module-level doc comment from the top of a source file.
///
/// Module doc comments are consecutive `##` lines at the very beginning of the
/// file, before any non-comment content. Returns null if none found.
pub fn extractModuleDocComment(gpa: Allocator, source: []const u8, line_index: LineIndex) Allocator.Error!?DocCommentExtract {
    var lines = std.ArrayList([]const u8).empty;
    defer lines.deinit(gpa);

    var first_line_byte: u32 = 0;

    var pos: usize = 0;
    while (pos < source.len) {
        const line_start = pos;
        // Skip leading whitespace on the line (spaces/tabs only)
        while (pos < source.len and (source[pos] == ' ' or source[pos] == '\t')) {
            pos += 1;
        }

        // Check for ## doc comment
        if (base.doc_comment.isDocCommentLine(source[pos..])) {
            if (lines.items.len == 0) {
                first_line_byte = @intCast(line_start);
            }
            pos += 2;
            // Skip optional leading space after ##
            if (pos < source.len and source[pos] == ' ') {
                pos += 1;
            }
            const content_start = pos;
            // Find end of line
            while (pos < source.len and source[pos] != '\n') {
                pos += 1;
            }
            try lines.append(gpa, source[content_start..pos]);
            // Skip newline
            if (pos < source.len and source[pos] == '\n') {
                pos += 1;
            }
        } else if (pos == source.len or source[pos] == '\n') {
            // Empty line—skip but keep looking
            if (pos < source.len) pos += 1;
            // If we already collected some doc comment lines, an empty line
            // that's purely whitespace can be part of the gap before the header.
            // But a blank line before any ## lines means no module doc.
            if (lines.items.len == 0) {
                continue;
            } else {
                // End of module doc comment block
                break;
            }
        } else {
            // Non-comment content reached
            break;
        }
    }

    if (lines.items.len == 0) return null;

    return .{
        .text = try joinLines(gpa, lines.items),
        .start_line = line_index.lineOf(first_line_byte),
    };
}

/// Extract the doc comment block for the definition at the given byte offset,
/// as `base.doc_comment.gatherBlockBefore` defines it. Returns null if the
/// definition has none.
pub fn extractDocComment(gpa: Allocator, source: []const u8, def_start_offset: u32, line_index: LineIndex) Allocator.Error!?DocCommentExtract {
    const block = (try base.doc_comment.gatherBlockBefore(gpa, source, def_start_offset)) orelse return null;
    defer block.deinit(gpa);

    return .{
        .text = try joinLines(gpa, block.lines),
        .start_line = line_index.lineOf(block.start),
    };
}

/// Controls which source-level entries are included in one module's docs.
pub const ExtractOptions = struct {
    /// When set, retain only these top-level entries and their children.
    exposed_names: ?[]const []const u8 = null,
    /// Exact source type represented by a public package/platform module name.
    public_type: ?PublicTypeProjection = null,
    /// Every exact public type projection in the generated package docs,
    /// including the nominal types `adoptRenamedNominals` found, sorted once
    /// with `sortPublicTypeProjections` before extraction.
    public_types: []const PublicTypeProjection = &.{},
};

/// A borrowed mapping from one exact source type to its public docs namespace.
pub const PublicTypeProjection = struct {
    /// The name the source type's entry has in its page. Items the type owns
    /// are named under it.
    public_name: []const u8,
    /// The public module whose page documents this type: the type's own page
    /// for a public module's type, and the renaming alias's page for a nominal
    /// type a public alias renames.
    page_name: []const u8,
    package_name: []const u8,
    source_env: *const ModuleEnv,
    source_identity: *const [32]u8,
    source_decl: CIR.Statement.Idx,
    /// Declaration order in the owning package's public surface.
    public_order: u32,
    /// The public alias that gives this nominal type its public name, when
    /// `adoptRenamedNominals` found one.
    renamed_by: ?RenamingAlias = null,

    pub const RenamingAlias = struct {
        env: *const ModuleEnv,
        decl: CIR.Statement.Idx,
    };
};

/// One public module of the documented package, as its docs page presents it.
pub const DocumentedModule = struct {
    name: []const u8,
    package_name: []const u8,
    env: *const ModuleEnv,
    /// Exact source type the module's public name stands for, if it is one.
    public_type_decl: ?CIR.Statement.Idx = null,
    /// Restrict a non-type root module to these names and their children.
    exposed_names: ?[]const []const u8 = null,
    public_order: u32 = 0,
};

/// Sort projections for binary-search routing by exact source identity.
pub fn sortPublicTypeProjections(projections: []PublicTypeProjection) void {
    std.mem.sort(PublicTypeProjection, projections, {}, publicTypeProjectionLessThan);
}

fn publicTypeProjectionLessThan(_: void, a: PublicTypeProjection, b: PublicTypeProjection) bool {
    const identity_order = std.mem.order(u8, a.source_identity, b.source_identity);
    if (identity_order != .eq) return identity_order == .lt;
    if (a.public_order != b.public_order) return a.public_order < b.public_order;
    return std.mem.order(u8, a.public_name, b.public_name) == .lt;
}

const PublicReferenceRouting = struct {
    current: ?PublicTypeProjection,
    all: []const PublicTypeProjection,
    /// The page being extracted, and the path its own types are referenced by.
    page_name: []const u8,
    page_path: []const u8,
};

/// The module path a reference to `projection`'s type renders with.
fn projectionModulePath(
    gpa: Allocator,
    routing: PublicReferenceRouting,
    projection: PublicTypeProjection,
) Allocator.Error![]const u8 {
    // A renamed nominal type of this page is one of the page's own types.
    if (projection.renamed_by != null and std.mem.eql(u8, projection.page_name, routing.page_name)) {
        return try gpa.dupe(u8, routing.page_path);
    }
    return try std.fmt.allocPrint(gpa, "{s}.{s}", .{ projection.package_name, projection.page_name });
}

/// One public namespace of the documented package while renamed nominal types
/// are being found: a documented module, or a nominal type already adopted.
const PublicNamespace = struct {
    page_name: []const u8,
    package_name: []const u8,
    env: *const ModuleEnv,
    identity: *const [32]u8,
    projection: ?PublicTypeProjection,
    exposed_names: ?[]const []const u8,
    public_order: u32,
};

/// A public alias that applies a nominal type with no public name of its own
/// to exactly the alias's parameters makes the alias that nominal's public
/// name: users reach the nominal's methods and associated items through the
/// alias. This appends one projection per such nominal, naming it as the
/// alias's entry in the alias's page, so the nominal and the items it owns
/// are documented there. `roc bump` applies the same rule to a package's
/// public API (`adoptRenamedNominals` in src/bump/extract.zig).
///
/// Adopted namespaces can rename further nominals, so this runs in rounds.
/// A nominal named by several aliases takes the name from the earliest
/// round, and within a round the lexicographically smallest name.
///
/// `package_modules` holds every module of the documented package, public or
/// not. `arena` owns the appended projections' names.
pub fn adoptRenamedNominals(
    gpa: Allocator,
    arena: Allocator,
    documented: []const DocumentedModule,
    package_modules: []const *const ModuleEnv,
    projections: *std.ArrayList(PublicTypeProjection),
) Allocator.Error!void {
    var namespaces = std.ArrayList(PublicNamespace).empty;
    defer namespaces.deinit(gpa);
    for (documented) |module| {
        const identity = module.env.contentIdentityHash() orelse
            base.invariant("docs invariant violated: documented module `{s}` has no content identity", .{module.name});
        try namespaces.append(gpa, .{
            .page_name = module.name,
            .package_name = module.package_name,
            .env = module.env,
            .identity = identity,
            .projection = if (module.public_type_decl) |source_decl| .{
                .public_name = module.name,
                .page_name = module.name,
                .package_name = module.package_name,
                .source_env = module.env,
                .source_identity = identity,
                .source_decl = source_decl,
                .public_order = module.public_order,
            } else null,
            .exposed_names = module.exposed_names,
            .public_order = module.public_order,
        });
    }

    var renames = std.AutoArrayHashMapUnmanaged(TypeDeclKey, PublicNamespace).empty;
    defer renames.deinit(gpa);

    var round_start: usize = 0;
    var round_end = namespaces.items.len;
    while (round_start < round_end) {
        renames.clearRetainingCapacity();
        for (round_start..round_end) |namespace_index| {
            try collectRenames(gpa, arena, namespaces.items, namespace_index, package_modules, &renames);
        }
        for (renames.values()) |adopted| {
            try namespaces.append(gpa, adopted);
            try projections.append(gpa, adopted.projection.?);
        }
        round_start = round_end;
        round_end = namespaces.items.len;
    }
}

const TypeDeclKey = struct {
    identity: [32]u8,
    decl: CIR.Statement.Idx,
};

/// A type declaration together with the module that declares it.
const TypeDeclSite = struct {
    env: *const ModuleEnv,
    identity: *const [32]u8,
    decl: CIR.Statement.Idx,
};

fn collectRenames(
    gpa: Allocator,
    arena: Allocator,
    namespaces: []const PublicNamespace,
    namespace_index: usize,
    package_modules: []const *const ModuleEnv,
    renames: *std.AutoArrayHashMapUnmanaged(TypeDeclKey, PublicNamespace),
) Allocator.Error!void {
    const namespace = namespaces[namespace_index];
    const env = namespace.env;
    for (env.store.sliceStatements(env.all_statements)) |stmt_idx| {
        const stmt = env.store.statementAs(stmt_idx, .s_alias_decl) orelse continue;
        if (!namespaceIncludes(namespace, stmt_idx)) continue;
        const nominal = unnamedNominalBehind(namespaces, package_modules, env, stmt_idx) orelse continue;

        const alias_name = env.getIdentText(env.store.getTypeHeader(stmt.header).relative_name);
        const public_name = try projectedEntryName(arena, env, namespace.projection, alias_name);
        const gop = try renames.getOrPut(gpa, .{ .identity = nominal.identity.*, .decl = nominal.decl });
        if (gop.found_existing and std.mem.order(u8, gop.value_ptr.projection.?.public_name, public_name) != .gt) continue;
        gop.value_ptr.* = .{
            .page_name = namespace.page_name,
            .package_name = namespace.package_name,
            .env = nominal.env,
            .identity = nominal.identity,
            .projection = .{
                .public_name = public_name,
                .page_name = namespace.page_name,
                .package_name = namespace.package_name,
                .source_env = nominal.env,
                .source_identity = nominal.identity,
                .source_decl = nominal.decl,
                .public_order = namespace.public_order,
                .renamed_by = .{ .env = env, .decl = stmt_idx },
            },
            .exposed_names = null,
            .public_order = namespace.public_order,
        };
    }
}

/// Whether `namespace` gives the type declaration `statement` of its own
/// module a public name.
fn namespaceIncludes(namespace: PublicNamespace, statement: CIR.Statement.Idx) bool {
    const env = namespace.env;
    const name = typeDeclName(env, statement) orelse return false;
    if (entryIsUndocumented(namespace.package_name, env.module_name, name)) return false;
    if (namespace.exposed_names) |exposed_names| {
        const root_name = if (std.mem.findScalar(u8, name, '.')) |dot| name[0..dot] else name;
        for (exposed_names) |exposed_name| {
            if (std.mem.eql(u8, root_name, exposed_name)) return true;
        }
        return false;
    }
    const root = documentedRootDecl(env, namespace.projection) orelse return true;
    return regionEncloses(env.store.getStatementRegion(root), env.store.getStatementRegion(statement));
}

fn isPubliclyNamed(namespaces: []const PublicNamespace, site: TypeDeclSite) bool {
    for (namespaces) |namespace| {
        if (!std.mem.eql(u8, namespace.identity, site.identity)) continue;
        if (namespaceIncludes(namespace, site.decl)) return true;
    }
    return false;
}

/// The module of the documented package that declares a type `env` records
/// with this origin, if the type is the package's own.
fn packageDeclSite(
    env: *const ModuleEnv,
    package_modules: []const *const ModuleEnv,
    origin_module: base.ModuleIdentity.Idx,
    source_decl: types_mod.SourceDecl,
) ?TypeDeclSite {
    if (!source_decl.present) return null;
    const decl: CIR.Statement.Idx = @fromBackingInt(@intCast(source_decl.statement));
    if (source_decl.originIsBuiltin()) {
        // The Builtin module is its own whole package.
        if (env.module_role != .builtin) return null;
        return .{ .env = env, .identity = env.contentIdentityHash() orelse return null, .decl = decl };
    }
    const identity = env.moduleIdentityHash(origin_module);
    for (package_modules) |module| {
        const module_identity = module.contentIdentityHash() orelse continue;
        if (std.mem.eql(u8, module_identity, identity)) return .{ .env = module, .identity = module_identity, .decl = decl };
    }
    return null;
}

/// The nominal type of this package that the alias declaration `alias_stmt`
/// applies to exactly its own parameters, once private aliases are seen
/// through, if no public namespace names it.
fn unnamedNominalBehind(
    namespaces: []const PublicNamespace,
    package_modules: []const *const ModuleEnv,
    env: *const ModuleEnv,
    alias_stmt: CIR.Statement.Idx,
) ?TypeDeclSite {
    const alias_var = ModuleEnv.varFrom(alias_stmt);
    if (@backingInt(alias_var) >= env.types.len()) return null;
    const declared = env.types.resolveVar(alias_var).desc.content;
    if (declared != .alias) return null;
    const public_alias = declared.alias;

    var current = env.types.getAliasBackingVar(public_alias);
    while (true) {
        const content = env.types.resolveVar(current).desc.content;
        if (content == .alias) {
            const alias = content.alias;
            const site = packageDeclSite(env, package_modules, alias.origin_module, alias.source_decl) orelse return null;
            if (isPubliclyNamed(namespaces, site)) return null;
            current = env.types.getAliasBackingVar(alias);
            continue;
        }
        if (content != .structure or content.structure != .nominal_type) return null;
        const nominal = content.structure.nominal_type;
        const site = packageDeclSite(env, package_modules, nominal.origin_module, nominal.source.sourceDecl()) orelse return null;
        if (isPubliclyNamed(namespaces, site)) return null;

        const alias_args = env.types.sliceAliasArgs(public_alias);
        const nominal_args = env.types.sliceNominalArgs(nominal);
        if (alias_args.len != nominal_args.len) return null;
        for (alias_args, nominal_args) |alias_arg, nominal_arg| {
            if (env.types.resolveVar(alias_arg).var_ != env.types.resolveVar(nominal_arg).var_) return null;
        }
        return site;
    }
}

/// The projection of the nominal type that the alias declaration `alias_stmt`
/// of `alias_env` renames, if it renames one.
fn renamingProjection(
    public_types: []const PublicTypeProjection,
    alias_env: *const ModuleEnv,
    alias_stmt: CIR.Statement.Idx,
) ?PublicTypeProjection {
    for (public_types) |projection| {
        const renamed_by = projection.renamed_by orelse continue;
        if (renamed_by.env == alias_env and renamed_by.decl == alias_stmt) return projection;
    }
    return null;
}

/// The path a reference to one of `source_env`'s own types renders with while
/// the page of `page_env` is extracted.
fn sourceModulePath(
    gpa: Allocator,
    source_env: *const ModuleEnv,
    page_env: *const ModuleEnv,
    page_module_path: []const u8,
    package_name: []const u8,
) Allocator.Error![]const u8 {
    if (source_env == page_env) return try gpa.dupe(u8, page_module_path);
    return try std.fmt.allocPrint(gpa, "{s}.{s}", .{ package_name, source_env.module_name });
}

/// The entry of a nominal type that a public alias renames: the nominal's
/// kind, parameters and backing type under the alias's name. Takes ownership
/// of `name` and `alias_doc` when it returns an entry.
fn renamedNominalEntry(
    gpa: Allocator,
    alias_scope: EntryScope,
    renamed: PublicTypeProjection,
    name: []const u8,
    alias_doc: ?DocCommentExtract,
) Allocator.Error!DocModel.DocEntry {
    const nominal_env = renamed.source_env;
    const nominal = nominal_env.store.statementView(renamed.source_decl).s_nominal_decl.decode();

    const nominal_module_path = try sourceModulePath(
        gpa,
        nominal_env,
        alias_scope.module_env,
        alias_scope.local_module_path,
        alias_scope.package_name,
    );
    defer gpa.free(nominal_module_path);
    const type_sig = try extractDeclTypeSig(gpa, nominal_env, nominal_module_path, .{
        .current = renamed,
        .all = alias_scope.routing.all,
        .page_name = alias_scope.routing.page_name,
        .page_path = alias_scope.routing.page_path,
    }, nominal.anno, nominal.is_non_exhaustive);
    errdefer if (type_sig) |sig| {
        sig.deinit(gpa);
        gpa.destroy(sig);
    };

    const type_header = try render_type.renderRenamedTypeHeaderToString(gpa, name, nominal_env, nominal.header);
    errdefer gpa.free(type_header);

    // The alias is the public declaration, so its comment documents the
    // type; a bare alias leaves that to the comment on the nominal type.
    const nominal_doc: ?DocCommentExtract = if (alias_doc == null) blk: {
        const nominal_source = nominal_env.getSourceAll();
        const nominal_lines = try LineIndex.build(gpa, nominal_source);
        defer nominal_lines.deinit(gpa);
        const region = nominal_env.store.getStatementRegion(renamed.source_decl);
        break :blk try extractDocComment(gpa, nominal_source, region.start.offset, nominal_lines);
    } else null;
    errdefer if (nominal_doc) |doc| gpa.free(doc.text);
    const doc = alias_doc orelse nominal_doc;

    const empty_children = try gpa.alloc(DocModel.DocEntry, 0);
    return .{
        .name = name,
        .type_header = type_header,
        .kind = if (nominal.is_opaque) .@"opaque" else .nominal,
        .type_signature = type_sig,
        .doc_comment = if (doc) |d| d.text else null,
        .children = empty_children,
        .doc_comment_start_line = if (doc) |d| d.start_line else 0,
    };
}

/// Extract documentation for the compiler's Builtin module, which is a whole
/// package of its own: the declarations it publishes through aliases are
/// documented under those aliases.
pub fn extractBuiltinDocs(
    gpa: Allocator,
    builtin_env: *const ModuleEnv,
    package_name: []const u8,
    source_path: ?[]const u8,
) Allocator.Error!DocModel.ModuleDocs {
    std.debug.assert(builtin_env.module_role == .builtin);
    var arena = std.heap.ArenaAllocator.init(gpa);
    defer arena.deinit();
    var projections = std.ArrayList(PublicTypeProjection).empty;
    defer projections.deinit(gpa);
    try adoptRenamedNominals(gpa, arena.allocator(), &.{.{
        .name = builtin_env.module_name,
        .package_name = package_name,
        .env = builtin_env,
    }}, &.{builtin_env}, &projections);
    sortPublicTypeProjections(projections.items);
    return try extractModuleDocsWithOptions(gpa, builtin_env, package_name, source_path, .{
        .public_types = projections.items,
    });
}

/// Extract documentation for all exported definitions in a module.
///
/// For type modules, only the main type entry (the one matching the module name)
/// and its nested children are included. All other top-level definitions are
/// considered private to the module and are excluded from documentation.
/// For example, in a `Color.roc` type module, only `Color := ...` and its
/// methods are documented; any helper functions defined outside the `Color`
/// type declaration are not visible.
///
/// The Builtin module receives additional special handling: the `Builtin` opaque
/// entry itself is removed, and its children are re-distributed under the
/// proper parent types (Str, List, Bool, Num, etc.).
///
/// `options` can restrict the result to explicit top-level names.
pub fn extractModuleDocsWithOptions(
    gpa: Allocator,
    module_env: *const ModuleEnv,
    package_name: []const u8,
    source_path: ?[]const u8,
    options: ExtractOptions,
) Allocator.Error!DocModel.ModuleDocs {
    std.debug.assert(options.exposed_names == null or options.public_type == null);
    std.debug.assert(std.sort.isSorted(
        PublicTypeProjection,
        options.public_types,
        {},
        publicTypeProjectionLessThan,
    ));

    const source = module_env.getSourceAll();
    const line_index = try LineIndex.build(gpa, source);
    defer line_index.deinit(gpa);

    // A projected public type owns its public page, so its declaration comment
    // is the page comment. The source module's comment belongs to the private
    // parent namespace and must not leak into the projection.
    const module_doc_extract = if (options.public_type) |projection| blk: {
        std.debug.assert(projection.source_env == module_env);
        const source_root = projectionRootName(module_env, projection);
        if (std.mem.eql(u8, projection.public_name, module_env.module_name) and
            std.mem.eql(u8, source_root, module_env.module_name))
        {
            break :blk try extractModuleDocComment(gpa, source, line_index);
        }
        const region = module_env.store.getStatementRegion(projection.source_decl);
        break :blk try extractDocComment(gpa, source, region.start.offset, line_index);
    } else try extractModuleDocComment(gpa, source, line_index);
    errdefer if (module_doc_extract) |d| gpa.free(d.text);
    const module_doc: ?[]const u8 = if (module_doc_extract) |d| d.text else null;
    const module_doc_start_line: u32 = if (module_doc_extract) |d| d.start_line else 0;

    // Determine module kind
    const kind = convertModuleKind(module_env.module_kind);

    // Get module name
    const name = try gpa.dupe(u8, if (options.public_type) |projection|
        projection.public_name
    else
        module_env.module_name);
    errdefer gpa.free(name);

    // Dupe package name
    const pkg_name = try gpa.dupe(u8, package_name);
    errdefer gpa.free(pkg_name);

    // Display-qualified path for local type refs ("app.Geometry"): docs must
    // never render identity keys (URLs, canonical paths) as module paths.
    const local_module_name = if (options.public_type) |projection| projection.public_name else module_env.module_name;
    const local_module_path = try std.fmt.allocPrint(gpa, "{s}.{s}", .{ package_name, local_module_name });
    defer gpa.free(local_module_path);
    const reference_routing = PublicReferenceRouting{
        .current = options.public_type,
        .all = options.public_types,
        .page_name = name,
        .page_path = if (module_env.qualified_module_name.len != 0) local_module_path else module_env.module_name,
    };

    // Collect entries from exported defs
    var entries_list = std.ArrayList(DocModel.DocEntry).empty;
    defer {
        for (entries_list.items) |*e| e.deinit(gpa);
        entries_list.deinit(gpa);
    }

    // A nominal type that a public alias of this page renames is documented
    // here, under the alias: its entry stands at the alias's declaration, and
    // the items it owns are collected from the nominal's own declaration.
    // Building the hierarchy below moves an item under a parent that is
    // still top-level when the item is reached, so the items of the deepest
    // renamed type come first and the page's own entries last. A renamed
    // type nested in another has the longer name of the two.
    {
        var renamed_types = std.ArrayList(PublicTypeProjection).empty;
        defer renamed_types.deinit(gpa);
        for (options.public_types) |renamed| {
            if (renamed.renamed_by == null) continue;
            if (!std.mem.eql(u8, renamed.page_name, name) or !std.mem.eql(u8, renamed.package_name, package_name)) continue;
            try renamed_types.append(gpa, renamed);
        }
        std.mem.sort(PublicTypeProjection, renamed_types.items, {}, struct {
            fn lessThan(_: void, a: PublicTypeProjection, b: PublicTypeProjection) bool {
                if (a.public_name.len != b.public_name.len) return a.public_name.len > b.public_name.len;
                return std.mem.order(u8, a.public_name, b.public_name) == .lt;
            }
        }.lessThan);
        for (renamed_types.items) |renamed| {
            const renamed_module_path = try sourceModulePath(gpa, renamed.source_env, module_env, local_module_path, package_name);
            defer gpa.free(renamed_module_path);
            try collectScopeEntries(gpa, .{
                .module_env = renamed.source_env,
                .package_name = package_name,
                .local_module_path = renamed_module_path,
                .routing = .{
                    .current = renamed,
                    .all = options.public_types,
                    .page_name = reference_routing.page_name,
                    .page_path = reference_routing.page_path,
                },
                .exposed_names = null,
                .projection = renamed,
            }, &entries_list);
        }
    }

    try collectScopeEntries(gpa, .{
        .module_env = module_env,
        .package_name = package_name,
        .local_module_path = local_module_path,
        .routing = reference_routing,
        .exposed_names = options.exposed_names,
        .projection = options.public_type,
    }, &entries_list);

    // Build hierarchical structure: move methods under their parent types.
    // Each dotted entry moves under the first entry still at the top level
    // whose name is everything before its last dot.
    {
        var level = try EntryLevel.init(gpa, try entries_list.toOwnedSlice(gpa));
        errdefer level.deinit(gpa);
        for (0..level.entries.items.len) |i| {
            const entry_name = level.entries.items[i].name;
            const dot_idx = std.mem.findScalarLast(u8, entry_name, '.') orelse continue;
            const parent_idx = level.find(entry_name[0..dot_idx]) orelse continue;
            const children = try level.childLevel(gpa, parent_idx);
            var method_entry = try level.take(gpa, i, entry_name[dot_idx + 1 ..]);
            children.append(gpa, method_entry) catch |err| {
                method_entry.deinit(gpa);
                return err;
            };
        }
        entries_list = .fromOwnedSlice(try level.finish(gpa));
    }

    // Re-parent Builtin opaque type's children to their proper parent types.
    // The Builtin module has a single opaque "Builtin" entry with hundreds of
    // children like "Bool.not", "List.append", "Num.Dec.abs". We split those
    // dotted names and move each child under the matching top-level type.
    if (std.mem.eql(u8, module_env.module_name, "Builtin")) {
        try reparentBuiltinChildren(gpa, &entries_list);
    }

    const entries = try entries_list.toOwnedSlice(gpa);

    const duped_source_path: ?[]const u8 = if (source_path) |p| try gpa.dupe(u8, p) else null;
    errdefer if (duped_source_path) |p| gpa.free(p);

    return DocModel.ModuleDocs{
        .name = name,
        .package_name = pkg_name,
        .kind = kind,
        .module_doc = module_doc,
        .entries = entries,
        .source_path = duped_source_path,
        .module_doc_start_line = module_doc_start_line,
    };
}

/// The entries one public namespace contributes to a docs page.
const EntryScope = struct {
    module_env: *const ModuleEnv,
    package_name: []const u8,
    /// Path a reference to one of `module_env`'s own types renders with.
    local_module_path: []const u8,
    routing: PublicReferenceRouting,
    /// When set, retain only these top-level entries and their children.
    exposed_names: ?[]const []const u8,
    /// The source type this namespace presents, if it is one type's.
    projection: ?PublicTypeProjection,
};

/// Append the entries of `scope` to `entries_list`, named as the page shows
/// them. A renamed nominal type contributes only the items it owns: its own
/// entry is appended where the renaming alias is declared.
fn collectScopeEntries(
    gpa: Allocator,
    scope: EntryScope,
    entries_list: *std.ArrayList(DocModel.DocEntry),
) Allocator.Error!void {
    const module_env = scope.module_env;
    const local_module_path = scope.local_module_path;
    const reference_routing = scope.routing;
    const renamed_root: ?CIR.Statement.Idx = if (scope.projection) |projection|
        (if (projection.renamed_by != null) projection.source_decl else null)
    else
        null;

    const source = module_env.getSourceAll();
    const line_index = try LineIndex.build(gpa, source);
    defer line_index.deinit(gpa);

    const documented_region: ?base.Region = if (documentedRootDecl(module_env, scope.projection)) |root|
        module_env.store.getStatementRegion(root)
    else
        null;

    var exposed_names: std.StringHashMapUnmanaged(void) = .empty;
    defer exposed_names.deinit(gpa);
    if (scope.exposed_names) |names_to_expose| {
        try exposed_names.ensureTotalCapacity(gpa, @intCast(names_to_expose.len));
        for (names_to_expose) |exposed_name| exposed_names.putAssumeCapacity(exposed_name, {});
    }

    // For documentation purposes, show all accessible definitions, not just
    // what's explicitly exported. Exports control compilation/linking (what
    // other modules can import), but docs should be comprehensive.
    const defs_slice = if (scope.exposed_names != null)
        module_env.store.sliceDefs(module_env.all_defs)
    else switch (module_env.module_kind) {
        .platform, .hosted => blk: {
            // Platforms and hosted modules: only document explicitly provided items
            const exports_slice = module_env.store.sliceDefs(module_env.exports);
            break :blk if (exports_slice.len > 0)
                exports_slice
            else
                module_env.store.sliceDefs(module_env.all_defs);
        },
        .type_module, .default_app, .app, .package, .module, .malformed => module_env.store.sliceDefs(module_env.all_defs),
    };

    for (defs_slice) |def_idx| {
        if (scope.exposed_names != null) {
            const entry_name = defEntryName(module_env, def_idx) orelse continue;
            if (!isUnderExposedName(&exposed_names, entry_name)) continue;
        }
        if (documented_region) |root_region| {
            if (!regionEncloses(root_region, module_env.store.getNodeRegion(ModuleEnv.nodeIdxFrom(def_idx)))) continue;
        }
        if (try extractDefEntry(gpa, module_env, local_module_path, reference_routing, def_idx, source, line_index)) |entry| {
            var public_entry = entry;
            var public_entry_moved = false;
            errdefer if (!public_entry_moved) public_entry.deinit(gpa);
            if (scope.projection) |projection| {
                try rebaseEntryForProjection(gpa, module_env, projection, &public_entry);
            }
            // Skip internal Builtin functions, and a renamed nominal type's
            // own entry, which stands at its alias.
            const is_renamed_root = if (scope.projection) |projection|
                renamed_root != null and std.mem.eql(u8, public_entry.name, projection.public_name)
            else
                false;
            if (is_renamed_root or entryIsUndocumented(scope.package_name, module_env.module_name, public_entry.name)) {
                public_entry.deinit(gpa);
                public_entry_moved = true;
            } else {
                try entries_list.append(gpa, public_entry);
                public_entry_moved = true;
            }
        }
    }

    // Also scan all_statements for type declarations (alias, nominal)
    // that may not appear in the defs list
    const stmts_slice = module_env.store.sliceStatements(module_env.all_statements);
    for (stmts_slice) |stmt_idx| {
        switch (module_env.store.statementKind(stmt_idx)) {
            .s_alias_decl => {
                const decl = module_env.store.statementView(stmt_idx).s_alias_decl.decode();
                const header = module_env.store.getTypeHeader(decl.header);
                const entry_name = module_env.getIdentText(header.relative_name);
                if (scope.exposed_names != null and !isUnderExposedName(&exposed_names, entry_name)) continue;
                if (documented_region) |root_region| {
                    if (!regionEncloses(root_region, module_env.store.getStatementRegion(stmt_idx))) continue;
                }
                // Skip if already in entries
                if (findProjectedEntryByName(entries_list.items, module_env, scope.projection, entry_name)) continue;
                // Skip internal Builtin types
                if (entryIsUndocumented(scope.package_name, module_env.module_name, entry_name)) continue;

                const region = module_env.store.getStatementRegion(stmt_idx);
                const doc_extract = try extractDocComment(gpa, source, region.start.offset, line_index);
                errdefer if (doc_extract) |d| gpa.free(d.text);

                const duped_name = try projectedEntryName(gpa, module_env, scope.projection, entry_name);
                errdefer gpa.free(duped_name);

                // An alias that renames a nominal type documents that type:
                // its kind and its backing type, under the alias's name.
                if (renamingProjection(reference_routing.all, module_env, stmt_idx)) |renamed| {
                    try entries_list.append(gpa, try renamedNominalEntry(
                        gpa,
                        scope,
                        renamed,
                        duped_name,
                        if (doc_extract) |d| d else null,
                    ));
                    continue;
                }

                const type_sig = try extractDeclTypeSig(gpa, module_env, local_module_path, reference_routing, decl.anno, false);
                errdefer if (type_sig) |s| {
                    s.deinit(gpa);
                    gpa.destroy(s);
                };

                const empty_children = try gpa.alloc(DocModel.DocEntry, 0);
                errdefer gpa.free(empty_children);

                try entries_list.append(gpa, DocModel.DocEntry{
                    .name = duped_name,
                    .kind = .alias,
                    .type_signature = type_sig,
                    .doc_comment = if (doc_extract) |d| d.text else null,
                    .children = empty_children,
                    .doc_comment_start_line = if (doc_extract) |d| d.start_line else 0,
                });
            },
            .s_nominal_decl => {
                const decl = module_env.store.statementView(stmt_idx).s_nominal_decl.decode();
                const header = module_env.store.getTypeHeader(decl.header);
                const entry_name = module_env.getIdentText(header.relative_name);
                if (scope.exposed_names != null and !isUnderExposedName(&exposed_names, entry_name)) continue;
                if (documented_region) |root_region| {
                    if (!regionEncloses(root_region, module_env.store.getStatementRegion(stmt_idx))) continue;
                }
                if (findProjectedEntryByName(entries_list.items, module_env, scope.projection, entry_name)) continue;
                // Skip internal Builtin types
                if (entryIsUndocumented(scope.package_name, module_env.module_name, entry_name)) continue;
                if (renamed_root == stmt_idx) continue;

                const region = module_env.store.getStatementRegion(stmt_idx);
                const doc_extract = try extractDocComment(gpa, source, region.start.offset, line_index);
                errdefer if (doc_extract) |d| gpa.free(d.text);

                const type_sig = try extractDeclTypeSig(gpa, module_env, local_module_path, reference_routing, decl.anno, decl.is_non_exhaustive);
                errdefer if (type_sig) |s| {
                    s.deinit(gpa);
                    gpa.destroy(s);
                };

                const duped_name = try projectedEntryName(gpa, module_env, scope.projection, entry_name);
                errdefer gpa.free(duped_name);

                const type_header = try render_type.renderTypeHeaderToString(gpa, module_env, decl.header);
                errdefer gpa.free(type_header);

                const empty_children = try gpa.alloc(DocModel.DocEntry, 0);
                errdefer gpa.free(empty_children);

                try entries_list.append(gpa, DocModel.DocEntry{
                    .name = duped_name,
                    .type_header = type_header,
                    .kind = if (decl.is_opaque) .@"opaque" else .nominal,
                    .type_signature = type_sig,
                    .doc_comment = if (doc_extract) |d| d.text else null,
                    .children = empty_children,
                    .doc_comment_start_line = if (doc_extract) |d| d.start_line else 0,
                });
            },
            .s_where_alias_decl => {
                const decl = module_env.store.statementView(stmt_idx).s_where_alias_decl.decode();
                const header = module_env.store.getTypeHeader(decl.header);
                const entry_name = module_env.getIdentText(header.relative_name);
                if (scope.exposed_names != null and !isUnderExposedName(&exposed_names, entry_name)) continue;
                if (documented_region) |root_region| {
                    if (!regionEncloses(root_region, module_env.store.getStatementRegion(stmt_idx))) continue;
                }
                if (findProjectedEntryByName(entries_list.items, module_env, scope.projection, entry_name)) continue;
                if (entryIsUndocumented(scope.package_name, module_env.module_name, entry_name)) continue;

                const region = module_env.store.getStatementRegion(stmt_idx);
                const doc_extract = try extractDocComment(gpa, source, region.start.offset, line_index);
                errdefer if (doc_extract) |d| gpa.free(d.text);

                // The signature is the receiver together with every constraint
                // the alias names, so the docs list what an implementor must
                // provide.
                const receiver = try extractTypeAnnoAsDocType(gpa, module_env, local_module_path, reference_routing, decl.receiver);
                var receiver_moved = false;
                errdefer if (receiver) |r| if (!receiver_moved) {
                    r.deinit(gpa);
                    gpa.destroy(r);
                };
                const type_sig: ?*const DocType = if (receiver) |r| wrap: {
                    // A where alias with no renderable constraints still has a
                    // receiver to show, and `wrapInWhereClause` leaves it owned
                    // by this caller.
                    const wrapped = try wrapInWhereClause(gpa, module_env, local_module_path, reference_routing, r, decl.where);
                    receiver_moved = true;
                    break :wrap wrapped orelse r;
                } else null;
                errdefer if (type_sig) |sig| {
                    sig.deinit(gpa);
                    gpa.destroy(sig);
                };

                const duped_name = try projectedEntryName(gpa, module_env, scope.projection, entry_name);
                errdefer gpa.free(duped_name);

                const type_header = try render_type.renderTypeHeaderToString(gpa, module_env, decl.header);
                errdefer gpa.free(type_header);

                const empty_children = try gpa.alloc(DocModel.DocEntry, 0);
                errdefer gpa.free(empty_children);

                try entries_list.append(gpa, DocModel.DocEntry{
                    .name = duped_name,
                    .type_header = type_header,
                    .kind = .where_alias,
                    .type_signature = type_sig,
                    .doc_comment = if (doc_extract) |d| d.text else null,
                    .children = empty_children,
                    .doc_comment_start_line = if (doc_extract) |d| d.start_line else 0,
                });
            },
            .s_decl,
            .s_var,
            .s_var_uninitialized,
            .s_reassign,
            .s_crash,
            .s_dbg,
            .s_expr,
            .s_expect,
            .s_for,
            .s_while,
            .s_break,
            .s_continue,
            .s_return,
            .s_import,
            .s_infinite_loop,
            .s_breakable_loop,
            .s_type_anno,
            .s_type_var_alias,
            .s_runtime_error,
            => {},
        }
    }
}

fn projectionRootName(module_env: *const ModuleEnv, projection: PublicTypeProjection) []const u8 {
    std.debug.assert(module_env == projection.source_env);
    return typeDeclName(projection.source_env, projection.source_decl) orelse
        base.invariant("docs invariant violated: public type projection `{s}` does not name a type declaration", .{projection.public_name});
}

fn typeDeclName(module_env: *const ModuleEnv, statement_idx: CIR.Statement.Idx) ?[]const u8 {
    const header_idx = switch (module_env.store.statementKind(statement_idx)) {
        inline .s_alias_decl, .s_nominal_decl, .s_where_alias_decl => |kind| @field(module_env.store.statementView(statement_idx), @tagName(kind)).get(.header),
        .s_decl,
        .s_var,
        .s_var_uninitialized,
        .s_reassign,
        .s_crash,
        .s_dbg,
        .s_expr,
        .s_expect,
        .s_for,
        .s_while,
        .s_break,
        .s_continue,
        .s_return,
        .s_import,
        .s_infinite_loop,
        .s_breakable_loop,
        .s_type_anno,
        .s_type_var_alias,
        .s_runtime_error,
        => return null,
    };
    return module_env.getIdentText(module_env.store.getTypeHeader(header_idx).relative_name);
}

fn nameIsAtOrUnder(root: []const u8, name: []const u8) bool {
    return std.mem.eql(u8, name, root) or
        (std.mem.startsWith(u8, name, root) and name.len > root.len and name[root.len] == '.');
}

/// The type declaration whose namespace one module's docs present, if the docs
/// are restricted to one: a public projection documents its source declaration,
/// and a type module documents its main type.
fn documentedRootDecl(module_env: *const ModuleEnv, public_type: ?PublicTypeProjection) ?CIR.Statement.Idx {
    if (public_type) |projection| return projection.source_decl;
    return switch (module_env.module_kind) {
        .type_module => |main_type_ident| blk: {
            const node_idx = module_env.getExposedTypeNodeIndexById(main_type_ident) orelse
                base.invariant("docs invariant violated: type module `{s}` does not expose its main type", .{module_env.module_name});
            break :blk @as(CIR.Statement.Idx, @fromBackingInt(@intCast(node_idx)));
        },
        .default_app, .app, .package, .platform, .hosted, .module, .malformed => null,
    };
}

/// Whether `inner` lies within `outer`. Given a type declaration's region as
/// `outer`, this selects exactly the declaration and everything it owns,
/// transitively: the region covers the associated block, and an associated
/// block is the only place a declaration can appear inside another type
/// declaration. Sibling types in the same module lie outside it regardless of
/// how their items' qualified names are spelled.
fn regionEncloses(outer: base.Region, inner: base.Region) bool {
    return inner.start.offset >= outer.start.offset and inner.end.offset <= outer.end.offset;
}

fn projectedEntryName(
    gpa: Allocator,
    module_env: *const ModuleEnv,
    projection: ?PublicTypeProjection,
    source_name: []const u8,
) Allocator.Error![]const u8 {
    const selected = projection orelse return try gpa.dupe(u8, source_name);
    const root_len = projectionRootLen(module_env, selected, source_name);
    return if (source_name.len == root_len)
        try gpa.dupe(u8, selected.public_name)
    else
        try std.fmt.allocPrint(gpa, "{s}{s}", .{ selected.public_name, source_name[root_len..] });
}

/// The length of the prefix of `source_name`, the name of an item
/// `projection`'s source type owns, that spells the source type. A type
/// declaration is named relative to its module. So is a value, except that a
/// value owned by a type declared beside a type module's main type carries
/// the module's name first.
fn projectionRootLen(
    module_env: *const ModuleEnv,
    projection: PublicTypeProjection,
    source_name: []const u8,
) usize {
    const root = projectionRootName(module_env, projection);
    if (nameIsAtOrUnder(root, source_name)) return root.len;
    const module_name = module_env.module_name;
    std.debug.assert(std.mem.startsWith(u8, source_name, module_name) and
        source_name.len > module_name.len and source_name[module_name.len] == '.' and
        nameIsAtOrUnder(root, source_name[module_name.len + 1 ..]));
    return module_name.len + 1 + root.len;
}

fn rebaseEntryForProjection(
    gpa: Allocator,
    module_env: *const ModuleEnv,
    projection: PublicTypeProjection,
    entry: *DocModel.DocEntry,
) Allocator.Error!void {
    const rebased = try projectedEntryName(gpa, module_env, projection, entry.name);
    gpa.free(entry.name);
    entry.name = rebased;
}

fn findProjectedEntryByName(
    entries: []const DocModel.DocEntry,
    module_env: *const ModuleEnv,
    projection: ?PublicTypeProjection,
    source_name: []const u8,
) bool {
    const selected = projection orelse return findEntryByName(entries, source_name);
    const root = projectionRootName(module_env, selected);
    if (!nameIsAtOrUnder(root, source_name)) return false;
    const suffix = source_name[root.len..];
    for (entries) |entry| {
        if (entry.name.len != selected.public_name.len + suffix.len) continue;
        if (!std.mem.startsWith(u8, entry.name, selected.public_name)) continue;
        if (std.mem.eql(u8, entry.name[selected.public_name.len..], suffix)) return true;
    }
    return false;
}

fn projectedTypeReference(
    module_env: *const ModuleEnv,
    current_projection: ?PublicTypeProjection,
    public_types: []const PublicTypeProjection,
    base_ref: TypeAnno.LocalOrExternal,
) ?PublicTypeProjection {
    if (current_projection == null and public_types.len == 0) return null;

    const identity, const target_statement = switch (base_ref) {
        .local => |local| local_blk: {
            const content_identity = module_env.contentIdentityHash() orelse
                base.invariant("docs invariant violated: module `{s}` has no content identity for a local type reference", .{module_env.module_name});
            break :local_blk .{ content_identity.*, local.decl_idx };
        },
        // The compiler's baked `Builtin` module is part of the compiler, so
        // its import records no identity (`ImportResolution.recordImportIdentities`)
        // and none of its types has a public type projection in any package's
        // docs.
        .external => |external| .{
            module_env.moduleIdentityHash(module_env.importIdentity(external.module_idx) orelse return null).*,
            @as(CIR.Statement.Idx, @fromBackingInt(@intCast(external.target_node_idx))),
        },
        .external_identity => |external| .{
            module_env.moduleIdentityHash(external.module_identity).*,
            @as(CIR.Statement.Idx, @fromBackingInt(@intCast(external.target_node_idx))),
        },
        .builtin => return null,
        .pending => base.invariant("docs invariant violated: a pending type reference reached docs extraction, which runs after checking", .{}),
    };

    return selectPublicProjection(current_projection, public_types, &identity, target_statement);
}

fn selectPublicProjection(
    current_projection: ?PublicTypeProjection,
    public_types: []const PublicTypeProjection,
    identity: *const [32]u8,
    target_statement: CIR.Statement.Idx,
) ?PublicTypeProjection {
    if (current_projection) |current| {
        if (projectionContainsIdentityAndStatement(current, identity, target_statement)) return current;
    }

    var low: usize = 0;
    var high = public_types.len;
    while (low < high) {
        const mid = low + (high - low) / 2;
        if (std.mem.order(u8, public_types[mid].source_identity, identity) == .lt)
            low = mid + 1
        else
            high = mid;
    }

    var selected: ?PublicTypeProjection = null;
    var selected_root_len: usize = 0;
    for (public_types[low..]) |candidate| {
        if (!std.mem.eql(u8, candidate.source_identity, identity)) break;
        if (!projectionContainsIdentityAndStatement(candidate, identity, target_statement)) continue;
        const root_len = projectionRootName(candidate.source_env, candidate).len;
        // The nearest public root is the exact namespace owner. Equal roots
        // retain source public-surface order, already established by sorting.
        if (selected == null or root_len > selected_root_len) {
            selected = candidate;
            selected_root_len = root_len;
        }
    }
    return selected;
}

fn typeReferenceStatement(base_ref: TypeAnno.LocalOrExternal) ?CIR.Statement.Idx {
    return switch (base_ref) {
        .local => |local| local.decl_idx,
        .external => |external| @fromBackingInt(@intCast(external.target_node_idx)),
        .external_identity => |external| @fromBackingInt(@intCast(external.target_node_idx)),
        .builtin, .pending => null,
    };
}

fn annotatedTypeReferenceDisplay(
    gpa: Allocator,
    module_env: *const ModuleEnv,
    local_module_path: []const u8,
    routing: PublicReferenceRouting,
    base_ref: TypeAnno.LocalOrExternal,
    source_name: []const u8,
) Allocator.Error!TypeReferenceDisplay {
    if (projectedTypeReference(
        module_env,
        routing.current,
        routing.all,
        base_ref,
    )) |projection| {
        const statement = typeReferenceStatement(base_ref) orelse unreachable; // projectedTypeReference returns null for builtin references, so base_ref names a statement
        const target_name = typeDeclName(projection.source_env, statement) orelse
            base.invariant("docs invariant violated: projected type reference does not target a type declaration in `{s}`", .{projection.public_name});
        const module_path = try projectionModulePath(gpa, routing, projection);
        errdefer gpa.free(module_path);
        return .{
            .module_path = module_path,
            .type_name = try projectedEntryName(gpa, projection.source_env, projection, target_name),
        };
    }

    const module_path = try gpa.dupe(u8, resolveModulePathFromBase(module_env, local_module_path, base_ref));
    errdefer gpa.free(module_path);
    return .{
        .module_path = module_path,
        .type_name = try gpa.dupe(u8, source_name),
    };
}

fn projectionContainsIdentityAndStatement(
    projection: PublicTypeProjection,
    identity: *const [32]u8,
    statement: CIR.Statement.Idx,
) bool {
    if (!std.mem.eql(u8, projection.source_identity, identity)) return false;
    const store = &projection.source_env.store;
    return regionEncloses(store.getStatementRegion(projection.source_decl), store.getStatementRegion(statement));
}

fn isUnderExposedName(exposed_names: *const std.StringHashMapUnmanaged(void), name: []const u8) bool {
    const root_name = if (std.mem.findScalar(u8, name, '.')) |dot| name[0..dot] else name;
    return exposed_names.contains(root_name);
}

test "Builtin docs exclude private sibling types and preserve public nested types" {
    const gpa = std.testing.allocator;
    const source =
        \\Builtin :: [].{
        \\    Public :: [PublicTag].{
        \\        Nested : [NestedTag]
        \\        identity : Public -> Public
        \\        identity = |value| value
        \\    }
        \\    PublicAlias : [AliasTag]
        \\}
        \\ScannedJsonString : { after : [End], body : [NoEscapes, HasEscapes] }
        \\PrivateNominal := [PrivateTag].{
        \\    Nested : [PrivateNestedTag]
        \\}
        \\PrivateOpaque :: [PrivateOpaqueTag]
        \\private_helper : ScannedJsonString -> ScannedJsonString
        \\private_helper = |value| value
    ;
    var env = try ModuleEnv.init(gpa, source);
    defer env.deinit();
    const ast = try @import("parse").file(gpa, &env.common);
    defer ast.deinit();
    try std.testing.expectEqual(0, ast.tokenize_diagnostics.items.len);
    try std.testing.expectEqual(0, ast.parse_diagnostics.items.len);
    try env.initCIRFields("Builtin");
    var can = try @import("can").Can.initBuiltin(@import("can").CoreCtx.testing(gpa, gpa), &env, ast);
    defer can.deinit();
    try can.canonicalizeFile();
    try can.validateForChecking();
    const diagnostics = try env.getDiagnostics();
    defer gpa.free(diagnostics);
    try std.testing.expectEqual(0, diagnostics.len);

    var docs = try extractModuleDocsWithOptions(gpa, &env, "Builtin", null, .{});
    defer docs.deinit(gpa);
    try std.testing.expectEqual(2, docs.entries.len);
    try std.testing.expectEqualStrings("Public", docs.entries[0].name);
    try std.testing.expectEqualStrings("PublicAlias", docs.entries[1].name);
    try std.testing.expectEqual(2, docs.entries[0].children.len);
    try std.testing.expect(findEntryByName(docs.entries[0].children, "Nested"));
    try std.testing.expect(findEntryByName(docs.entries[0].children, "identity"));
}

fn reparentBuiltinChildren(gpa: Allocator, entries_list: *std.ArrayList(DocModel.DocEntry)) Allocator.Error!void {
    // Find the Builtin opaque entry
    var builtin_idx: ?usize = null;
    for (entries_list.items, 0..) |*entry, idx| {
        if (entry.kind == .@"opaque" and std.mem.eql(u8, entry.name, "Builtin")) {
            builtin_idx = idx;
            break;
        }
    }
    const bi = builtin_idx orelse return;

    {
        var level = try EntryLevel.init(gpa, try entries_list.toOwnedSlice(gpa));
        errdefer level.deinit(gpa);

        // Move each of the Builtin entry's children under its proper parent,
        // then remove the Builtin entry itself.
        const builtin_children = level.entries.items[bi].children;
        level.entries.items[bi].children = &.{};
        for (builtin_children, 0..) |child, moved| {
            reparentDottedChildInto(gpa, &level, child) catch |err| {
                for (builtin_children[moved + 1 ..]) |*rest| rest.deinit(gpa);
                gpa.free(builtin_children);
                return err;
            };
        }
        gpa.free(builtin_children);
        var builtin_entry = try level.take(gpa, bi, "");
        builtin_entry.deinit(gpa);
        entries_list.* = .fromOwnedSlice(try level.finish(gpa));
    }

    // Also strip "Builtin." prefix from top-level entries and re-parent them.
    const prefix = "Builtin.";
    for (entries_list.items) |*entry| {
        if (std.mem.startsWith(u8, entry.name, prefix)) {
            const old_name = entry.name;
            const stripped = old_name[prefix.len..];
            const new_name = try gpa.dupe(u8, stripped);
            gpa.free(old_name);
            entry.name = new_name;
        }
    }

    // Second pass: each dotted entry moves under the first other entry still
    // at the top level whose name is everything before its first dot.
    var level = try EntryLevel.init(gpa, try entries_list.toOwnedSlice(gpa));
    errdefer level.deinit(gpa);
    for (0..level.entries.items.len) |j| {
        const name = level.entries.items[j].name;
        const dot_idx = std.mem.findScalar(u8, name, '.') orelse continue;
        const parent_idx = level.find(name[0..dot_idx]) orelse continue;
        const children = try level.childLevel(gpa, parent_idx);
        var method_entry = try level.take(gpa, j, name[dot_idx + 1 ..]);
        if (std.mem.findScalar(u8, method_entry.name, '.') != null) {
            try reparentDottedChildInto(gpa, children, method_entry);
        } else {
            children.append(gpa, method_entry) catch |err| {
                method_entry.deinit(gpa);
                return err;
            };
        }
    }
    entries_list.* = .fromOwnedSlice(try level.finish(gpa));
}

/// Place `child` in `level`: a child with a dotted name goes under the first
/// entry named by everything before its first dot, which is created as an
/// empty group if missing, keeping only the rest of its name.
fn reparentDottedChildInto(
    gpa: Allocator,
    level: *EntryLevel,
    child: DocModel.DocEntry,
) Allocator.Error!void {
    var placed = child;
    errdefer placed.deinit(gpa);
    var current = level;
    while (std.mem.findScalar(u8, placed.name, '.')) |dot_idx| {
        const parent_idx = current.find(placed.name[0..dot_idx]) orelse blk: {
            const group_name = try gpa.dupe(u8, placed.name[0..dot_idx]);
            errdefer gpa.free(group_name);
            try current.append(gpa, .{
                .name = group_name,
                .kind = .nominal,
                .type_signature = null,
                .doc_comment = null,
                .children = &.{},
            });
            break :blk current.entries.items.len - 1;
        };

        const short_name = try gpa.dupe(u8, placed.name[dot_idx + 1 ..]);
        gpa.free(placed.name);
        placed.name = short_name;
        current = try current.childLevel(gpa, parent_idx);
    }
    try current.append(gpa, placed);
}

/// One level of the docs entry tree while entries move between levels.
/// Names are indexed so finding an entry's parent costs the same no matter
/// how many entries the level holds, and each entry's children collect in a
/// level of their own until `finish` turns every level back into slices.
const EntryLevel = struct {
    const none = std.math.maxInt(usize);

    entries: std.ArrayList(DocModel.DocEntry) = .empty,
    /// Per entry: the level its children collect in, once it gains one.
    child_levels: std.ArrayList(?*EntryLevel) = .empty,
    /// Per entry: whether it moved to another level.
    taken: std.ArrayList(bool) = .empty,
    /// Per entry: the next entry with the same name, or `none`.
    next_same_name: std.ArrayList(usize) = .empty,
    /// The first entry still in the level with each name.
    first_by_name: std.StringHashMapUnmanaged(usize) = .empty,
    /// The last entry with each name, for chaining appends.
    last_by_name: std.StringHashMapUnmanaged(usize) = .empty,

    /// A level holding `owned`, which the level frees.
    fn init(gpa: Allocator, owned: []DocModel.DocEntry) Allocator.Error!EntryLevel {
        var level: EntryLevel = .{ .entries = .fromOwnedSlice(owned) };
        errdefer level.deinit(gpa);
        try level.child_levels.ensureTotalCapacity(gpa, owned.len);
        try level.taken.ensureTotalCapacity(gpa, owned.len);
        try level.next_same_name.ensureTotalCapacity(gpa, owned.len);
        for (0..owned.len) |i| try level.index(gpa, i);
        return level;
    }

    fn index(level: *EntryLevel, gpa: Allocator, i: usize) Allocator.Error!void {
        try level.child_levels.append(gpa, null);
        try level.taken.append(gpa, false);
        try level.next_same_name.append(gpa, none);
        const name = level.entries.items[i].name;
        const last = try level.last_by_name.getOrPut(gpa, name);
        if (last.found_existing) {
            level.next_same_name.items[last.value_ptr.*] = i;
        } else {
            try level.first_by_name.put(gpa, name, i);
        }
        last.value_ptr.* = i;
    }

    fn append(level: *EntryLevel, gpa: Allocator, entry: DocModel.DocEntry) Allocator.Error!void {
        try level.entries.append(gpa, entry);
        level.index(gpa, level.entries.items.len - 1) catch |err| {
            _ = level.entries.pop();
            return err;
        };
    }

    /// The first entry still in the level named `name`.
    fn find(level: *const EntryLevel, name: []const u8) ?usize {
        return level.first_by_name.get(name);
    }

    /// The level collecting entry `i`'s children, seeded with the children
    /// it already has.
    fn childLevel(level: *EntryLevel, gpa: Allocator, i: usize) Allocator.Error!*EntryLevel {
        if (level.child_levels.items[i]) |child_level| return child_level;
        const child_level = try gpa.create(EntryLevel);
        errdefer gpa.destroy(child_level);
        child_level.* = try EntryLevel.init(gpa, level.entries.items[i].children);
        level.entries.items[i].children = &.{};
        level.child_levels.items[i] = child_level;
        return child_level;
    }

    /// Moves entry `i` out of the level, renamed to `short_name`, with its
    /// children complete. What stays behind is freed by `finish`.
    fn take(level: *EntryLevel, gpa: Allocator, i: usize, short_name: []const u8) Allocator.Error!DocModel.DocEntry {
        std.debug.assert(!level.taken.items[i]);
        if (level.child_levels.items[i]) |child_level| {
            level.entries.items[i].children = try child_level.finish(gpa);
            gpa.destroy(child_level);
            level.child_levels.items[i] = null;
        }
        const name = level.entries.items[i].name;
        const moved = try moveEntryForReparenting(gpa, &level.entries.items[i], short_name);
        level.taken.items[i] = true;
        const first = level.first_by_name.getPtr(name).?;
        if (first.* == i) {
            var next = level.next_same_name.items[i];
            while (next != none and level.taken.items[next]) next = level.next_same_name.items[next];
            if (next == none) {
                _ = level.first_by_name.remove(name);
            } else {
                first.* = next;
            }
        }
        return moved;
    }

    /// The entries still in the level, in order, each with its children,
    /// and frees the rest of the level.
    fn finish(level: *EntryLevel, gpa: Allocator) Allocator.Error![]DocModel.DocEntry {
        for (level.entries.items, level.child_levels.items) |*entry, *child_level| {
            const children = child_level.* orelse continue;
            entry.children = try children.finish(gpa);
            gpa.destroy(children);
            child_level.* = null;
        }
        var kept: usize = 0;
        for (level.entries.items, level.taken.items) |*entry, taken| {
            if (taken) {
                entry.deinit(gpa);
            } else {
                level.entries.items[kept] = entry.*;
                kept += 1;
            }
        }
        level.entries.shrinkRetainingCapacity(kept);
        const result = try level.entries.toOwnedSlice(gpa);
        level.deinit(gpa);
        return result;
    }

    fn deinit(level: *EntryLevel, gpa: Allocator) void {
        for (level.entries.items, 0..) |*entry, i| {
            if (i < level.child_levels.items.len) {
                if (level.child_levels.items[i]) |child_level| {
                    child_level.deinit(gpa);
                    gpa.destroy(child_level);
                }
            }
            entry.deinit(gpa);
        }
        level.entries.deinit(gpa);
        level.child_levels.deinit(gpa);
        level.taken.deinit(gpa);
        level.next_same_name.deinit(gpa);
        level.first_by_name.deinit(gpa);
        level.last_by_name.deinit(gpa);
    }
};

// --- Internal helpers ---

fn defEntryName(module_env: *const ModuleEnv, def_idx: CIR.Def.Idx) ?[]const u8 {
    const def = module_env.store.getDef(def_idx);
    return switch (module_env.store.patternKind(def.pattern)) {
        inline .assign, .var_assign => |kind| module_env.getIdentText(@field(module_env.store.patternView(def.pattern), @tagName(kind)).get(.ident)),
        .nominal => switch (module_env.store.getStatement(module_env.store.patternView(def.pattern).nominal.get(.nominal_type_decl))) {
            .s_nominal_decl => |decl| module_env.getIdentText(module_env.store.getTypeHeader(decl.header).relative_name),
            .s_decl,
            .s_var,
            .s_var_uninitialized,
            .s_reassign,
            .s_crash,
            .s_dbg,
            .s_expr,
            .s_expect,
            .s_for,
            .s_while,
            .s_break,
            .s_continue,
            .s_return,
            .s_import,
            .s_infinite_loop,
            .s_breakable_loop,
            .s_alias_decl,
            .s_where_alias_decl,
            .s_type_anno,
            .s_type_var_alias,
            .s_runtime_error,
            => null,
        },
        .as,
        .applied_tag,
        .nominal_external,
        .record_destructure,
        .list,
        .tuple,
        .num_literal,
        .small_dec_literal,
        .dec_literal,
        .frac_f32_literal,
        .frac_f64_literal,
        .num_from_numeral_literal,
        .str_literal,
        .str_interpolation,
        .underscore,
        .runtime_error,
        => null,
        .deferred_import_ref => base.invariant("compiler invariant violated: deferred import reference pattern reached a stage that runs after import resolution", .{}),
    };
}

fn extractDefEntry(
    gpa: Allocator,
    module_env: *const ModuleEnv,
    local_module_path: []const u8,
    reference_routing: PublicReferenceRouting,
    def_idx: CIR.Def.Idx,
    source: []const u8,
    line_index: LineIndex,
) Allocator.Error!?DocModel.DocEntry {
    const def = module_env.store.getDef(def_idx);
    const pattern = module_env.store.getPattern(def.pattern);

    switch (pattern) {
        inline .assign, .var_assign => |a| {
            const ident_name = module_env.getIdentText(a.ident);
            const duped_name = try gpa.dupe(u8, ident_name);
            errdefer gpa.free(duped_name);

            // Get the byte offset for doc comment scanning
            const offset = getDefSourceOffset(module_env, def);
            const doc_extract = try extractDocComment(gpa, source, offset, line_index);
            errdefer if (doc_extract) |d| gpa.free(d.text);

            // For annotated definitions, render the checked source annotation.
            // That is the signature the user wrote, and it avoids re-walking
            // recursive inferred type graphs when explicit documentation data
            // is already available in CIR.
            const type_sig: ?*const DocType = blk: {
                if (def.annotation) |anno_idx| {
                    break :blk try extractAnnotationAsDocType(gpa, module_env, local_module_path, reference_routing, anno_idx);
                }

                const def_var = ModuleEnv.varFrom(def_idx);
                if (@backingInt(def_var) >= module_env.types.len()) break :blk null;
                break :blk try extractDocType(
                    gpa,
                    &module_env.types,
                    module_env,
                    local_module_path,
                    reference_routing,
                    def_var,
                );
            };
            errdefer if (type_sig) |s| {
                s.deinit(gpa);
                gpa.destroy(s);
            };

            const empty_children = try gpa.alloc(DocModel.DocEntry, 0);
            errdefer gpa.free(empty_children);

            return DocModel.DocEntry{
                .name = duped_name,
                .kind = .value,
                .type_signature = type_sig,
                .doc_comment = if (doc_extract) |d| d.text else null,
                .children = empty_children,
                .doc_comment_start_line = if (doc_extract) |d| d.start_line else 0,
            };
        },
        .nominal => |n| {
            switch (module_env.store.statementKind(n.nominal_type_decl)) {
                .s_nominal_decl => {
                    const decl = module_env.store.statementView(n.nominal_type_decl).s_nominal_decl.decode();
                    const header = module_env.store.getTypeHeader(decl.header);
                    const entry_name = module_env.getIdentText(header.relative_name);
                    const duped_name = try gpa.dupe(u8, entry_name);
                    errdefer gpa.free(duped_name);

                    const type_header = try render_type.renderTypeHeaderToString(gpa, module_env, decl.header);
                    errdefer gpa.free(type_header);

                    // Use the statement region for doc comment scanning
                    const region = module_env.store.getStatementRegion(n.nominal_type_decl);
                    const doc_extract = try extractDocComment(gpa, source, region.start.offset, line_index);
                    errdefer if (doc_extract) |d| gpa.free(d.text);

                    const type_sig = try extractDeclTypeSig(gpa, module_env, local_module_path, reference_routing, decl.anno, decl.is_non_exhaustive);
                    errdefer if (type_sig) |s| {
                        s.deinit(gpa);
                        gpa.destroy(s);
                    };

                    // Extract children for nominal types with record backing
                    const children = try extractNominalChildren(gpa, module_env, def);
                    errdefer {
                        for (children) |*c| @constCast(c).deinit(gpa);
                        gpa.free(children);
                    }

                    return DocModel.DocEntry{
                        .name = duped_name,
                        .type_header = type_header,
                        .kind = if (decl.is_opaque) .@"opaque" else .nominal,
                        .type_signature = type_sig,
                        .doc_comment = if (doc_extract) |d| d.text else null,
                        .children = children,
                        .doc_comment_start_line = if (doc_extract) |d| d.start_line else 0,
                    };
                },
                .s_decl,
                .s_var,
                .s_var_uninitialized,
                .s_reassign,
                .s_crash,
                .s_dbg,
                .s_expr,
                .s_expect,
                .s_for,
                .s_while,
                .s_break,
                .s_continue,
                .s_return,
                .s_import,
                .s_infinite_loop,
                .s_breakable_loop,
                .s_alias_decl,
                .s_where_alias_decl,
                .s_type_anno,
                .s_type_var_alias,
                .s_runtime_error,
                => return null,
            }
        },
        .as,
        .applied_tag,
        .nominal_external,
        .record_destructure,
        .list,
        .tuple,
        .num_literal,
        .small_dec_literal,
        .dec_literal,
        .frac_f32_literal,
        .frac_f64_literal,
        .num_from_numeral_literal,
        .str_literal,
        .str_interpolation,
        .underscore,
        .runtime_error,
        => return null,
        .deferred_import_ref => base.invariant("compiler invariant violated: deferred import reference pattern reached a stage that runs after import resolution", .{}),
    }
}

fn getDefSourceOffset(module_env: *const ModuleEnv, def: CIR.Def) u32 {
    // If there's an annotation, find the start of the line containing the type
    // annotation. The TypeAnno region points into the middle of the annotation line
    // (e.g. at `Str -> Str` in `greet : Str -> Str`), so we scan backwards to the
    // line start. This ensures extractDocComment sees the line boundary correctly.
    if (def.annotation) |anno_idx| {
        const source = module_env.getSourceAll();
        const annotation = module_env.store.getAnnotation(anno_idx);
        const type_anno_region = module_env.store.getTypeAnnoRegion(annotation.anno);
        var pos: usize = type_anno_region.start.offset;
        // Scan backwards to the start of this line
        while (pos > 0 and source[pos - 1] != '\n') {
            pos -= 1;
        }
        return @intCast(pos);
    }
    // Otherwise use the pattern's region
    const region = module_env.store.getPatternRegion(def.pattern);
    return region.start.offset;
}

fn extractNominalChildren(
    gpa: Allocator,
    module_env: *const ModuleEnv,
    def: CIR.Def,
) Allocator.Error![]DocModel.DocEntry {
    const expr = module_env.store.getExpr(def.expr);
    if (std.meta.activeTag(expr) == .e_nominal) {
        const backing = module_env.store.getExpr(expr.e_nominal.backing_expr);
        if (std.meta.activeTag(backing) == .e_record) {
            return try extractRecordChildren(gpa, module_env, backing.e_record.fields);
        }
    }
    return try gpa.alloc(DocModel.DocEntry, 0);
}

fn extractRecordChildren(
    gpa: Allocator,
    module_env: *const ModuleEnv,
    fields: CIR.RecordField.Span,
) Allocator.Error![]DocModel.DocEntry {
    const fields_slice = module_env.store.sliceRecordFields(fields);
    var children = std.ArrayList(DocModel.DocEntry).empty;
    errdefer {
        for (children.items) |*c| c.deinit(gpa);
        children.deinit(gpa);
    }

    for (fields_slice) |field_idx| {
        const field = module_env.store.getRecordField(field_idx);
        const field_name = try gpa.dupe(u8, module_env.getIdentText(field.name));
        errdefer gpa.free(field_name);

        const empty_children = try gpa.alloc(DocModel.DocEntry, 0);
        errdefer gpa.free(empty_children);

        try children.append(gpa, DocModel.DocEntry{
            .name = field_name,
            .kind = .value,
            .type_signature = null,
            .doc_comment = null,
            .children = empty_children,
        });
    }

    return children.toOwnedSlice(gpa);
}

/// Build a structured DocType for a type declaration (alias/nominal/opaque).
///
/// Extracts the backing type from a declaration's type annotation.
fn extractDeclTypeSig(
    gpa: Allocator,
    module_env: *const ModuleEnv,
    local_module_path: []const u8,
    reference_routing: PublicReferenceRouting,
    anno_idx: CIR.TypeAnno.Idx,
    /// The declaration is a nominal type whose tag list ends with `..`.
    non_exhaustive: bool,
) Allocator.Error!?*const DocType {
    // Extract the backing type from the CIR annotation. The inferred type for a
    // nominal resolves to the nominal itself, so we use the annotation instead.
    // DocEntry.writeToSExpr generates the declaration prefix from kind + name.
    const sig = try extractTypeAnnoAsDocType(gpa, module_env, local_module_path, reference_routing, anno_idx) orelse return null;
    if (!non_exhaustive) return sig;
    // The backing annotation is the closed union of the listed tags; the
    // declaration's `..` is shown on it.
    switch (sig.*) {
        .tag_union => |tag_union| {
            errdefer {
                sig.deinit(gpa);
                gpa.destroy(sig);
            }
            const open = try allocDocType(gpa, .{ .tag_union = .{
                .tags = tag_union.tags,
                .ext = tag_union.ext,
                .is_open = true,
                .layout = tag_union.layout,
            } });
            gpa.destroy(sig);
            return open;
        },
        // A backing that failed to canonicalize documents as the error it is.
        .@"error" => return sig,
        .type_ref, .type_var, .function, .record, .tuple, .apply, .where_clause, .wildcard => unreachable, // a non-exhaustive declaration's backing is a tag union
    }
}

fn extractAnnotationAsDocType(
    gpa: Allocator,
    module_env: *const ModuleEnv,
    local_module_path: []const u8,
    reference_routing: PublicReferenceRouting,
    annotation_idx: CIR.Annotation.Idx,
) Allocator.Error!?*const DocType {
    const annotation = module_env.store.getAnnotation(annotation_idx);
    const base_type = try extractTypeAnnoAsDocType(gpa, module_env, local_module_path, reference_routing, annotation.anno) orelse return null;
    var base_type_moved = false;
    errdefer if (!base_type_moved) {
        base_type.deinit(gpa);
        gpa.destroy(base_type);
    };

    const where_span = annotation.where orelse return base_type;
    const wrapped = try wrapInWhereClause(gpa, module_env, local_module_path, reference_routing, base_type, where_span) orelse return base_type;
    base_type_moved = true;
    return wrapped;
}

/// Wrap a type in the constraints of a where clause. Returns null when the
/// clause contributes nothing renderable, leaving ownership of `base_type` with
/// the caller.
fn wrapInWhereClause(
    gpa: Allocator,
    module_env: *const ModuleEnv,
    local_module_path: []const u8,
    reference_routing: PublicReferenceRouting,
    base_type: *const DocType,
    where_span: CIR.WhereClause.Span,
) Allocator.Error!?*const DocType {
    var constraints = std.ArrayList(DocType.Constraint).empty;
    defer {
        for (constraints.items) |constraint| constraint.deinit(gpa);
        constraints.deinit(gpa);
    }

    for (module_env.store.sliceWhereClauses(where_span)) |where_idx| {
        const where_clause = module_env.store.getWhereClause(where_idx);
        switch (where_clause) {
            .w_method => |method| {
                const constraint = try extractWhereMethodConstraint(gpa, module_env, local_module_path, reference_routing, method);
                errdefer constraint.deinit(gpa);
                try constraints.append(gpa, constraint);
            },
            .w_alias => |alias| {
                const constraint = try extractWhereAliasConstraint(gpa, module_env, local_module_path, reference_routing, alias) orelse continue;
                errdefer constraint.deinit(gpa);
                try constraints.append(gpa, constraint);
            },
            .w_malformed => {},
        }
    }

    if (constraints.items.len == 0) return null;

    const owned_constraints = try gpa.alloc(DocType.Constraint, constraints.items.len);
    var constraints_moved = false;
    errdefer if (!constraints_moved) {
        for (owned_constraints) |constraint| constraint.deinit(gpa);
        gpa.free(owned_constraints);
    };
    @memcpy(owned_constraints, constraints.items);
    constraints.clearRetainingCapacity();

    const wrapped = try allocDocType(gpa, .{ .where_clause = .{
        .type = base_type,
        .constraints = owned_constraints,
        .layout = sourceWhereClauseLayout(module_env, where_span),
    } });
    constraints_moved = true;
    return wrapped;
}

fn extractWhereAliasConstraint(
    gpa: Allocator,
    module_env: *const ModuleEnv,
    local_module_path: []const u8,
    reference_routing: PublicReferenceRouting,
    alias: @TypeOf(@as(CIR.WhereClause, undefined).w_alias),
) Allocator.Error!?DocType.Constraint {
    const type_var = try extractWhereTypeVarName(gpa, module_env, alias.var_);
    errdefer gpa.free(type_var);

    const reference = try extractTypeAnnoAsDocType(gpa, module_env, local_module_path, reference_routing, alias.alias) orelse {
        gpa.free(type_var);
        return null;
    };

    return .{ .where_alias = .{ .type_var = type_var, .alias = reference } };
}

fn extractWhereMethodConstraint(
    gpa: Allocator,
    module_env: *const ModuleEnv,
    local_module_path: []const u8,
    reference_routing: PublicReferenceRouting,
    method: @TypeOf(@as(CIR.WhereClause, undefined).w_method),
) Allocator.Error!DocType.Constraint {
    const type_var = try extractWhereTypeVarName(gpa, module_env, method.var_);
    errdefer gpa.free(type_var);

    const method_name = try gpa.dupe(u8, module_env.getIdentText(method.method_name));
    errdefer gpa.free(method_name);

    const signature = try extractWhereMethodSignature(gpa, module_env, local_module_path, reference_routing, method);
    errdefer {
        signature.deinit(gpa);
        gpa.destroy(signature);
    }

    return .{ .method = .{
        .type_var = type_var,
        .method_name = method_name,
        .signature = signature,
    } };
}

fn extractWhereMethodSignature(
    gpa: Allocator,
    module_env: *const ModuleEnv,
    local_module_path: []const u8,
    reference_routing: PublicReferenceRouting,
    method: @TypeOf(@as(CIR.WhereClause, undefined).w_method),
) Allocator.Error!*const DocType {
    return try extractTypeAnnoAsDocType(gpa, module_env, local_module_path, reference_routing, method.anno) orelse
        try allocDocType(gpa, .@"error");
}

fn extractWhereTypeVarName(
    gpa: Allocator,
    module_env: *const ModuleEnv,
    var_idx: CIR.TypeAnno.Idx,
) Allocator.Error![]const u8 {
    var current = var_idx;
    while (true) {
        switch (module_env.store.typeAnnoKind(current)) {
            .rigid_var => return try gpa.dupe(u8, module_env.getIdentText(module_env.store.typeAnnoView(current).rigid_var.get(.name))),
            .rigid_var_lookup => current = module_env.store.typeAnnoView(current).rigid_var_lookup.get(.ref),
            .apply,
            .underscore,
            .lookup,
            .tag_union,
            .tag,
            .@"fn",
            .tuple,
            .record,
            .parens,
            .malformed,
            => return try gpa.dupe(u8, "?"),
        }
    }
}

/// Resolve the module path from a CIR TypeAnno's LocalOrExternal base.
fn resolveModulePathFromBase(
    module_env: *const ModuleEnv,
    local_module_path: []const u8,
    local_or_ext: TypeAnno.LocalOrExternal,
) []const u8 {
    return switch (local_or_ext) {
        .builtin => "", // Don't expose "Builtin" module as it's an implementation detail
        // Local refs render the display-qualified path ("app.Geometry"), not
        // the package-qualified name (which may embed a URL or canonical
        // filesystem path).
        .local => if (module_env.qualified_module_name.len != 0)
            local_module_path
        else
            module_env.module_name,
        .external => |ext| blk: {
            const idx = @backingInt(ext.module_idx);
            if (idx >= module_env.imports.imports.items().len) break :blk "";
            const str_idx = module_env.imports.imports.items()[idx];
            break :blk getModulePath(module_env.common.getString(str_idx));
        },
        .pending => |pend| blk: {
            const idx = @backingInt(pend.module_idx);
            if (idx >= module_env.imports.imports.items().len) break :blk "";
            const str_idx = module_env.imports.imports.items()[idx];
            break :blk getModulePath(module_env.common.getString(str_idx));
        },
        .external_identity => |ext| module_env.moduleIdentityDisplayText(ext.module_identity),
    };
}

/// Returns true when the annotation is the synthetic `#others` rigid used for
/// anonymous open extensions (`..`). Such extensions should be rendered as
/// `..` with no trailing name, so the caller should skip extracting the ext.
fn isAnonymousOpenExt(module_env: *const ModuleEnv, ext_idx: CIR.TypeAnno.Idx) bool {
    const anno = module_env.store.typeAnnoAs(ext_idx, .rigid_var) orelse return false;
    const name = module_env.getIdentText(anno.name);
    return name.len > 0 and name[0] == '#';
}

/// Recover the parser's explicit collection-layout choice from a CIR source
/// region. A trailing comma requests expanded formatting; line breaks alone do
/// not. Comments after the comma are ignored, matching the parser's token-based
/// decision.
fn sourceCollectionLayout(module_env: *const ModuleEnv, region: base.Region) DocType.Layout {
    return collectionLayoutFromSource(module_env.getSourceAll(), region);
}

fn collectionLayoutFromSource(source: []const u8, region: base.Region) DocType.Layout {
    const start: usize = @min(region.start.offset, source.len);
    const end: usize = @min(region.end.offset, source.len);
    if (start >= end) return .compact;

    var last_significant: ?u8 = null;
    var in_comment = false;
    for (source[start..end]) |byte| {
        if (in_comment) {
            if (byte == '\n' or byte == '\r') in_comment = false;
            continue;
        }
        if (byte == '#') {
            in_comment = true;
            continue;
        }
        if (!std.ascii.isWhitespace(byte) and byte != ')' and byte != ']' and byte != '}') {
            last_significant = byte;
        }
    }

    return if (last_significant == ',') .multiline else .compact;
}

fn sourceWhereClauseLayout(module_env: *const ModuleEnv, where_span: CIR.WhereClause.Span) DocType.Layout {
    const clauses = module_env.store.sliceWhereClauses(where_span);
    if (clauses.len == 0) return .compact;

    const last_node: CIR.Node.Idx = @fromBackingInt(@intCast(@backingInt(clauses[clauses.len - 1])));
    const last_region = module_env.store.getNodeRegion(last_node);
    const source = module_env.getSourceAll();
    const start: usize = @min(last_region.end.offset, source.len);

    var in_comment = false;
    for (source[start..]) |byte| {
        if (in_comment) {
            if (byte == '\n' or byte == '\r') in_comment = false;
            continue;
        }
        if (byte == '#') {
            in_comment = true;
            continue;
        }
        if (std.ascii.isWhitespace(byte)) continue;
        return if (byte == ',') .multiline else .compact;
    }
    return .compact;
}

test "collection layout follows trailing commas rather than source newlines" {
    const compact_source = "List(\n    U8\n)";
    try std.testing.expectEqual(
        DocType.Layout.compact,
        collectionLayoutFromSource(compact_source, base.Region.from_raw_offsets(0, compact_source.len)),
    );

    const multiline_source = "List(U8, # preserve expanded layout\n)";
    try std.testing.expectEqual(
        DocType.Layout.multiline,
        collectionLayoutFromSource(multiline_source, base.Region.from_raw_offsets(0, multiline_source.len)),
    );
}

fn sourceTypeLayout(module_env: *const ModuleEnv, anno_idx: CIR.TypeAnno.Idx) DocType.Layout {
    return sourceCollectionLayout(module_env, module_env.store.getTypeAnnoRegion(anno_idx));
}

/// The trimmed source snippet of a defaulted field's default expression
/// (`?? <here>`), duped into an owned slice, or null when the region yields no
/// text—in which case docs render `?? …` (mirroring TypeWriter's fallback).
fn defaultSourceSnippet(
    gpa: Allocator,
    module_env: *const ModuleEnv,
    default_idx: CIR.Expr.Idx,
) Allocator.Error!?[]const u8 {
    const source = module_env.getSourceAll();
    const region = module_env.store.getExprRegion(default_idx);
    const start: usize = @min(region.start.offset, source.len);
    const end: usize = @min(region.end.offset, source.len);
    if (start >= end) return null;
    const snippet = std.mem.trim(u8, source[start..end], &std.ascii.whitespace);
    if (snippet.len == 0) return null;
    return try gpa.dupe(u8, snippet);
}

/// Extract a CIR TypeAnno as a structured DocType.
fn extractTypeAnnoAsDocType(
    gpa: Allocator,
    module_env: *const ModuleEnv,
    local_module_path: []const u8,
    reference_routing: PublicReferenceRouting,
    type_anno_idx: CIR.TypeAnno.Idx,
) Allocator.Error!?*const DocType {
    const BuildFrame = union(enum) {
        visit: CIR.TypeAnno.Idx,
        malformed_tag,
        finish_apply: struct {
            /// Owned until transferred to the resulting DocType.
            name: []const u8,
            /// Owned until transferred to the resulting DocType.
            module_path: []const u8,
            arg_count: usize,
            layout: DocType.Layout,
        },
        finish_tag: struct {
            name: []const u8,
            arg_count: usize,
            layout: DocType.Layout,
        },
        finish_tag_union: struct {
            tag_count: usize,
            has_ext: bool,
            is_open: bool,
            layout: DocType.Layout,
        },
        finish_tuple: struct {
            elem_count: usize,
            layout: DocType.Layout,
        },
        finish_record: struct {
            fields: []CIR.TypeAnno.RecordField.Idx,
            has_ext: bool,
            is_open: bool,
            layout: DocType.Layout,
        },
        finish_fn: struct {
            arg_count: usize,
            effectful: bool,
        },
    };

    const Builder = struct {
        fn pushResult(results: *std.ArrayList(*const DocType), allocator: Allocator, value: *const DocType) ExtractError!void {
            errdefer {
                value.deinit(allocator);
                allocator.destroy(value);
            }
            try results.append(allocator, value);
        }

        fn cleanupDocTypes(allocator: Allocator, values: []const *const DocType) void {
            for (values) |value| {
                value.deinit(allocator);
                allocator.destroy(value);
            }
        }

        fn cleanupTag(allocator: Allocator, tag: DocType.Tag) void {
            allocator.free(tag.name);
            cleanupDocTypes(allocator, tag.args);
            allocator.free(tag.args);
        }

        fn cleanupFields(allocator: Allocator, fields: []const DocType.Field) void {
            for (fields) |field| {
                allocator.free(field.name);
                if (field.kind == .defaulted) {
                    if (field.kind.defaulted) |snippet| allocator.free(snippet);
                }
                field.type.deinit(allocator);
                allocator.destroy(field.type);
            }
        }

        fn pushVisitsReversed(
            frames: *std.ArrayList(BuildFrame),
            allocator: Allocator,
            children: []const CIR.TypeAnno.Idx,
        ) ExtractError!void {
            var i = children.len;
            while (i > 0) {
                i -= 1;
                try frames.append(allocator, .{ .visit = children[i] });
            }
        }
    };

    var frames = std.ArrayList(BuildFrame).empty;
    defer frames.deinit(gpa);
    errdefer for (frames.items) |pending| switch (pending) {
        .finish_apply => |finish| {
            gpa.free(finish.name);
            gpa.free(finish.module_path);
        },
        .visit,
        .malformed_tag,
        .finish_tag,
        .finish_tag_union,
        .finish_tuple,
        .finish_record,
        .finish_fn,
        => {},
    };

    var results = std.ArrayList(*const DocType).empty;
    defer results.deinit(gpa);
    errdefer Builder.cleanupDocTypes(gpa, results.items);

    try frames.append(gpa, .{ .visit = type_anno_idx });
    while (frames.pop()) |frame| {
        switch (frame) {
            .visit => |idx| {
                switch (module_env.store.typeAnnoKind(idx)) {
                    .apply => {
                        const a = module_env.store.typeAnnoView(idx).apply.decode();
                        const args_slice = module_env.store.sliceTypeAnnos(a.args);
                        const display = try annotatedTypeReferenceDisplay(
                            gpa,
                            module_env,
                            local_module_path,
                            reference_routing,
                            a.base,
                            module_env.getIdentText(a.name),
                        );
                        var display_moved = false;
                        errdefer if (!display_moved) {
                            gpa.free(display.module_path);
                            gpa.free(display.type_name);
                        };
                        if (args_slice.len == 0) {
                            const reference = try allocDocType(gpa, .{ .type_ref = .{
                                .module_path = display.module_path,
                                .type_name = display.type_name,
                            } });
                            display_moved = true;
                            try Builder.pushResult(&results, gpa, reference);
                        } else {
                            try frames.append(gpa, .{ .finish_apply = .{
                                .name = display.type_name,
                                .module_path = display.module_path,
                                .arg_count = args_slice.len,
                                .layout = sourceTypeLayout(module_env, idx),
                            } });
                            display_moved = true;
                            try Builder.pushVisitsReversed(&frames, gpa, args_slice);
                        }
                    },
                    .rigid_var => {
                        const tv = module_env.store.typeAnnoView(idx).rigid_var.decode();
                        try Builder.pushResult(&results, gpa, try allocDocType(gpa, .{
                            .type_var = try gpa.dupe(u8, module_env.getIdentText(tv.name)),
                        }));
                    },
                    .rigid_var_lookup => {
                        const rv = module_env.store.typeAnnoView(idx).rigid_var_lookup.decode();
                        try frames.append(gpa, .{ .visit = rv.ref });
                    },
                    .underscore => {
                        try Builder.pushResult(&results, gpa, try allocDocType(gpa, .wildcard));
                    },
                    .lookup => {
                        const t = module_env.store.typeAnnoView(idx).lookup.decode();
                        const display = try annotatedTypeReferenceDisplay(
                            gpa,
                            module_env,
                            local_module_path,
                            reference_routing,
                            t.base,
                            module_env.getIdentText(t.name),
                        );
                        var display_moved = false;
                        errdefer if (!display_moved) {
                            gpa.free(display.module_path);
                            gpa.free(display.type_name);
                        };
                        const reference = try allocDocType(gpa, .{ .type_ref = .{
                            .module_path = display.module_path,
                            .type_name = display.type_name,
                        } });
                        display_moved = true;
                        try Builder.pushResult(&results, gpa, reference);
                    },
                    .tag_union => {
                        const tu = module_env.store.typeAnnoView(idx).tag_union.decode();
                        const tags_slice = module_env.store.sliceTypeAnnos(tu.tags);
                        const has_ext = if (tu.ext) |ext_idx| !isAnonymousOpenExt(module_env, ext_idx) else false;
                        try frames.append(gpa, .{ .finish_tag_union = .{
                            .tag_count = tags_slice.len,
                            .has_ext = has_ext,
                            .is_open = tu.ext != null,
                            .layout = sourceTypeLayout(module_env, idx),
                        } });
                        if (has_ext) {
                            try frames.append(gpa, .{ .visit = tu.ext.? });
                        }
                        var i = tags_slice.len;
                        while (i > 0) {
                            i -= 1;
                            switch (module_env.store.getTypeAnno(tags_slice[i])) {
                                .tag => |t| {
                                    const tag_args_slice = module_env.store.sliceTypeAnnos(t.args);
                                    try frames.append(gpa, .{ .finish_tag = .{
                                        .name = module_env.getIdentText(t.name),
                                        .arg_count = tag_args_slice.len,
                                        .layout = sourceTypeLayout(module_env, tags_slice[i]),
                                    } });
                                    try Builder.pushVisitsReversed(&frames, gpa, tag_args_slice);
                                },
                                .apply,
                                .rigid_var,
                                .rigid_var_lookup,
                                .underscore,
                                .lookup,
                                .tag_union,
                                .@"fn",
                                .tuple,
                                .record,
                                .parens,
                                .malformed,
                                => {
                                    try frames.append(gpa, .malformed_tag);
                                },
                            }
                        }
                    },
                    .tag => {
                        const t = module_env.store.typeAnnoView(idx).tag.decode();
                        const tag_args_slice = module_env.store.sliceTypeAnnos(t.args);
                        try frames.append(gpa, .{ .finish_tag = .{
                            .name = module_env.getIdentText(t.name),
                            .arg_count = tag_args_slice.len,
                            .layout = sourceTypeLayout(module_env, idx),
                        } });
                        try Builder.pushVisitsReversed(&frames, gpa, tag_args_slice);
                    },
                    .tuple => {
                        const t = module_env.store.typeAnnoView(idx).tuple.decode();
                        const elems_slice = module_env.store.sliceTypeAnnos(t.elems);
                        try frames.append(gpa, .{ .finish_tuple = .{
                            .elem_count = elems_slice.len,
                            .layout = sourceTypeLayout(module_env, idx),
                        } });
                        try Builder.pushVisitsReversed(&frames, gpa, elems_slice);
                    },
                    .record => {
                        const r = module_env.store.typeAnnoView(idx).record.decode();
                        const fields_slice = module_env.store.sliceAnnoRecordFields(r.fields);
                        const has_ext = if (r.ext) |ext_idx| !isAnonymousOpenExt(module_env, ext_idx) else false;
                        try frames.append(gpa, .{ .finish_record = .{
                            .fields = fields_slice,
                            .has_ext = has_ext,
                            .is_open = r.ext != null,
                            .layout = sourceTypeLayout(module_env, idx),
                        } });
                        if (has_ext) {
                            try frames.append(gpa, .{ .visit = r.ext.? });
                        }
                        var i = fields_slice.len;
                        while (i > 0) {
                            i -= 1;
                            const field = module_env.store.getAnnoRecordField(fields_slice[i]);
                            // Optional (`name ?: Type`) and defaulted
                            // (`name : Type ?? default`) fields both carry a
                            // value type; the declared kind is threaded through
                            // `finish_record` below. Every field contributes
                            // exactly one type visit so results stay aligned.
                            try frames.append(gpa, .{ .visit = field.ty });
                        }
                    },
                    .@"fn" => {
                        const f = module_env.store.typeAnnoView(idx).@"fn".decode();
                        const args_slice = module_env.store.sliceTypeAnnos(f.args);
                        try frames.append(gpa, .{ .finish_fn = .{
                            .arg_count = args_slice.len,
                            .effectful = f.effectful,
                        } });
                        try frames.append(gpa, .{ .visit = f.ret });
                        try Builder.pushVisitsReversed(&frames, gpa, args_slice);
                    },
                    .parens => {
                        const p = module_env.store.typeAnnoView(idx).parens.decode();
                        try frames.append(gpa, .{ .visit = p.anno });
                    },
                    .malformed => {
                        try Builder.pushResult(&results, gpa, try allocDocType(gpa, .@"error"));
                    },
                }
            },
            .malformed_tag => {
                const tag_args = try gpa.alloc(*const DocType, 0);
                var tag_args_moved = false;
                errdefer if (!tag_args_moved) gpa.free(tag_args);

                var tags = try gpa.alloc(DocType.Tag, 1);
                var tags_len: usize = 0;
                var tags_moved = false;
                errdefer if (!tags_moved) {
                    for (tags[0..tags_len]) |tag| {
                        Builder.cleanupTag(gpa, tag);
                    }
                    gpa.free(tags);
                };

                tags[0] = .{
                    .name = try gpa.dupe(u8, "?"),
                    .args = tag_args,
                    .layout = .compact,
                };
                tags_len = 1;
                tag_args_moved = true;

                const single_tag = try allocDocType(gpa, .{ .tag_union = .{
                    .tags = tags,
                    .ext = null,
                    .is_open = false,
                } });
                tags_moved = true;
                try Builder.pushResult(&results, gpa, single_tag);
            },
            .finish_apply => |finish| {
                var display_moved = false;
                errdefer if (!display_moved) {
                    gpa.free(finish.name);
                    gpa.free(finish.module_path);
                };
                std.debug.assert(results.items.len >= finish.arg_count);
                const start = results.items.len - finish.arg_count;
                const args = try gpa.alloc(*const DocType, finish.arg_count);
                var args_moved = false;
                errdefer if (!args_moved) {
                    Builder.cleanupDocTypes(gpa, args);
                    gpa.free(args);
                };
                @memcpy(args, results.items[start..]);
                results.shrinkRetainingCapacity(start);

                const constructor = try allocDocType(gpa, .{ .type_ref = .{
                    .module_path = finish.module_path,
                    .type_name = finish.name,
                } });
                display_moved = true;
                var constructor_moved = false;
                errdefer if (!constructor_moved) {
                    constructor.deinit(gpa);
                    gpa.destroy(constructor);
                };

                const app = try allocDocType(gpa, .{ .apply = .{
                    .constructor = constructor,
                    .args = args,
                    .layout = finish.layout,
                } });
                args_moved = true;
                constructor_moved = true;
                try Builder.pushResult(&results, gpa, app);
            },
            .finish_tag => |finish| {
                std.debug.assert(results.items.len >= finish.arg_count);
                const start = results.items.len - finish.arg_count;
                const tag_args = try gpa.alloc(*const DocType, finish.arg_count);
                var tag_args_moved = false;
                errdefer if (!tag_args_moved) {
                    Builder.cleanupDocTypes(gpa, tag_args);
                    gpa.free(tag_args);
                };
                @memcpy(tag_args, results.items[start..]);
                results.shrinkRetainingCapacity(start);

                var tags = try gpa.alloc(DocType.Tag, 1);
                var tags_len: usize = 0;
                var tags_moved = false;
                errdefer if (!tags_moved) {
                    for (tags[0..tags_len]) |tag| {
                        Builder.cleanupTag(gpa, tag);
                    }
                    gpa.free(tags);
                };
                tags[0] = .{
                    .name = try gpa.dupe(u8, finish.name),
                    .args = tag_args,
                    .layout = finish.layout,
                };
                tags_len = 1;
                tag_args_moved = true;

                const single_tag = try allocDocType(gpa, .{ .tag_union = .{
                    .tags = tags,
                    .ext = null,
                    .is_open = false,
                } });
                tags_moved = true;
                try Builder.pushResult(&results, gpa, single_tag);
            },
            .finish_tag_union => |finish| {
                var ext: ?*const DocType = null;
                var ext_moved = false;
                errdefer if (!ext_moved) {
                    if (ext) |ext_type| {
                        ext_type.deinit(gpa);
                        gpa.destroy(ext_type);
                    }
                };
                if (finish.has_ext) {
                    ext = results.pop().?;
                }

                std.debug.assert(results.items.len >= finish.tag_count);
                const start = results.items.len - finish.tag_count;
                var tags = try gpa.alloc(DocType.Tag, finish.tag_count);
                var tags_len: usize = 0;
                var tags_moved = false;
                errdefer if (!tags_moved) {
                    for (tags[0..tags_len]) |tag| {
                        Builder.cleanupTag(gpa, tag);
                    }
                    gpa.free(tags);
                };

                for (results.items[start..], 0..) |single_tag, i| {
                    switch (single_tag.*) {
                        .tag_union => |tu| {
                            std.debug.assert(tu.tags.len == 1);
                            std.debug.assert(tu.ext == null);
                            tags[i] = tu.tags[0];
                            tags_len += 1;
                            gpa.free(tu.tags);
                        },
                        .type_ref,
                        .type_var,
                        .function,
                        .record,
                        .tuple,
                        .apply,
                        .where_clause,
                        .wildcard,
                        .@"error",
                        => unreachable, // each tag's finish_tag frame pushed exactly one single-tag tag_union
                    }
                    gpa.destroy(single_tag);
                }
                results.shrinkRetainingCapacity(start);

                const tag_union = try allocDocType(gpa, .{ .tag_union = .{
                    .tags = tags,
                    .ext = ext,
                    .is_open = finish.is_open,
                    .layout = finish.layout,
                } });
                tags_moved = true;
                ext_moved = true;
                try Builder.pushResult(&results, gpa, tag_union);
            },
            .finish_tuple => |finish| {
                std.debug.assert(results.items.len >= finish.elem_count);
                const start = results.items.len - finish.elem_count;
                const elems = try gpa.alloc(*const DocType, finish.elem_count);
                var elems_moved = false;
                errdefer if (!elems_moved) {
                    Builder.cleanupDocTypes(gpa, elems);
                    gpa.free(elems);
                };
                @memcpy(elems, results.items[start..]);
                results.shrinkRetainingCapacity(start);

                const tuple = try allocDocType(gpa, .{ .tuple = .{
                    .elems = elems,
                    .layout = finish.layout,
                } });
                elems_moved = true;
                try Builder.pushResult(&results, gpa, tuple);
            },
            .finish_record => |finish| {
                var ext: ?*const DocType = null;
                var ext_moved = false;
                errdefer if (!ext_moved) {
                    if (ext) |ext_type| {
                        ext_type.deinit(gpa);
                        gpa.destroy(ext_type);
                    }
                };
                if (finish.has_ext) {
                    ext = results.pop().?;
                }

                std.debug.assert(results.items.len >= finish.fields.len);
                const start = results.items.len - finish.fields.len;
                var field_names = try gpa.alloc([]const u8, finish.fields.len);
                defer gpa.free(field_names);
                var field_kinds = try gpa.alloc(DocType.Field.Kind, finish.fields.len);
                defer gpa.free(field_kinds);
                var field_names_len: usize = 0;
                var field_names_moved = false;
                errdefer if (!field_names_moved) {
                    for (field_names[0..field_names_len]) |name| {
                        gpa.free(name);
                    }
                    for (field_kinds[0..field_names_len]) |kind| {
                        if (kind == .defaulted) {
                            if (kind.defaulted) |snippet| gpa.free(snippet);
                        }
                    }
                };
                for (finish.fields) |field_idx| {
                    const field = module_env.store.getAnnoRecordField(field_idx);
                    // A field is optional (`?:`), defaulted (`?? default`), or a
                    // plain required field (mutually exclusive at can time).
                    const kind: DocType.Field.Kind = if (field.is_optional)
                        .optional
                    else if (field.default_value) |default_idx|
                        .{ .defaulted = try defaultSourceSnippet(gpa, module_env, default_idx) }
                    else
                        .required;
                    errdefer if (kind == .defaulted) {
                        if (kind.defaulted) |snippet| gpa.free(snippet);
                    };
                    field_names[field_names_len] = try gpa.dupe(u8, module_env.getIdentText(field.name));
                    field_kinds[field_names_len] = kind;
                    field_names_len += 1;
                }

                var fields = try gpa.alloc(DocType.Field, finish.fields.len);
                var fields_len: usize = 0;
                var fields_moved = false;
                errdefer if (!fields_moved) {
                    Builder.cleanupFields(gpa, fields[0..fields_len]);
                    gpa.free(fields);
                };

                for (field_names, field_kinds, 0..) |field_name, field_kind, i| {
                    fields[i] = .{
                        .name = field_name,
                        .type = results.items[start + i],
                        .kind = field_kind,
                    };
                    fields_len += 1;
                }
                field_names_moved = true;
                results.shrinkRetainingCapacity(start);

                const record = try allocDocType(gpa, .{ .record = .{
                    .fields = fields,
                    .ext = ext,
                    .is_open = finish.is_open,
                    .layout = finish.layout,
                } });
                fields_moved = true;
                ext_moved = true;
                try Builder.pushResult(&results, gpa, record);
            },
            .finish_fn => |finish| {
                const needed = finish.arg_count + 1;
                std.debug.assert(results.items.len >= needed);
                const ret = results.pop().?;
                var ret_moved = false;
                errdefer if (!ret_moved) {
                    ret.deinit(gpa);
                    gpa.destroy(ret);
                };

                const start = results.items.len - finish.arg_count;
                const args = try gpa.alloc(*const DocType, finish.arg_count);
                var args_moved = false;
                errdefer if (!args_moved) {
                    Builder.cleanupDocTypes(gpa, args);
                    gpa.free(args);
                };
                @memcpy(args, results.items[start..]);
                results.shrinkRetainingCapacity(start);

                const func = try allocDocType(gpa, .{ .function = .{
                    .args = args,
                    .ret = ret,
                    .effectful = finish.effectful,
                } });
                args_moved = true;
                ret_moved = true;
                try Builder.pushResult(&results, gpa, func);
            },
        }
    }

    std.debug.assert(results.items.len == 1);
    return results.pop().?;
}

// --- Type extraction from inferred types ---

const ExtractError = std.mem.Allocator.Error;

/// Extract a structured DocType from a type variable in the type store.
///
/// This walks the type store following the same resolution/dispatch pattern
/// as TypeWriter.writeVarWithContext, but builds a DocType tree instead of
/// a string.
/// Context for type extraction, holding shared mutable state.
const ExtractContext = struct {
    gpa: Allocator,
    types: *const TypeStore,
    env: *const ModuleEnv,
    local_module_path: []const u8,
    reference_routing: PublicReferenceRouting,
    idents: *const Ident.Store,
    seen: std.ArrayList(Var),
    constraints_list: std.ArrayList(ConstraintInfo),
    flex_names: std.AutoHashMap(Var, []const u8),
    next_name_idx: u32,

    fn init(
        gpa: Allocator,
        types: *const TypeStore,
        env: *const ModuleEnv,
        local_module_path: []const u8,
        reference_routing: PublicReferenceRouting,
    ) ExtractContext {
        return .{
            .gpa = gpa,
            .types = types,
            .env = env,
            .local_module_path = local_module_path,
            .reference_routing = reference_routing,
            .idents = env.getIdentStoreConst(),
            .seen = std.ArrayList(Var).empty,
            .constraints_list = std.ArrayList(ConstraintInfo).empty,
            .flex_names = std.AutoHashMap(Var, []const u8).init(gpa),
            .next_name_idx = 0,
        };
    }

    fn deinit(self: *ExtractContext) void {
        self.seen.deinit(self.gpa);
        self.constraints_list.deinit(self.gpa);
        var it = self.flex_names.valueIterator();
        while (it.next()) |value| {
            self.gpa.free(value.*);
        }
        self.flex_names.deinit();
    }

    /// Generate the next flex var name: a, b, c, ..., z, aa, ab, ...
    fn nextFlexName(self: *ExtractContext) ExtractError![]const u8 {
        var n = self.next_name_idx;
        self.next_name_idx += 1;

        var name_buf: [8]u8 = undefined;
        var name_len: usize = 0;

        // Generate name in base-26: a, b, ..., z, aa, ab, ...
        while (name_len < name_buf.len) {
            name_buf[name_len] = @intCast('a' + (n % 26));
            name_len += 1;
            n = n / 26;
            if (n == 0) break;
            n -= 1;
        }

        // Names are generated in reverse order, so reverse
        std.mem.reverse(u8, name_buf[0..name_len]);

        return try self.gpa.dupe(u8, name_buf[0..name_len]);
    }

    /// Get or create a name for a flex var
    fn getFlexVarName(self: *ExtractContext, resolved_var: Var) ExtractError![]const u8 {
        if (self.flex_names.get(resolved_var)) |name| {
            return try self.gpa.dupe(u8, name);
        }
        const name = try self.nextFlexName();
        try self.flex_names.put(resolved_var, name);
        return try self.gpa.dupe(u8, name);
    }
};

// Inferred types have no source request for expansion. Keep collections compact;
// annotated types retain their explicit source layout in extractTypeAnno.
fn extractDocType(
    gpa: Allocator,
    types: *const TypeStore,
    env: *const ModuleEnv,
    local_module_path: []const u8,
    reference_routing: PublicReferenceRouting,
    var_: Var,
) ExtractError!?*const DocType {
    var ctx = ExtractContext.init(gpa, types, env, local_module_path, reference_routing);
    defer ctx.deinit();

    const base_type = try extractDocTypeInner(&ctx, var_);
    if (base_type == null) return null;

    // If there are constraints, wrap in a where clause
    if (ctx.constraints_list.items.len > 0) {
        // Deduplicate constraints by (dispatcher_var_name, fn_name)
        // A solved type's constraints are always method constraints: where
        // aliases are expanded during checking.
        var unique_constraints = std.ArrayList(DocType.Constraint).empty;
        defer {
            for (unique_constraints.items) |c| c.deinit(gpa);
            unique_constraints.deinit(gpa);
        }

        // Extracting a method's signature may append further constraints
        // (from variables that appear only in signatures), so walk the list
        // by index until no new ones arrive.
        var info_idx: usize = 0;
        while (info_idx < ctx.constraints_list.items.len) : (info_idx += 1) {
            const info = ctx.constraints_list.items[info_idx];
            // Check for duplicate
            var is_dup = false;
            for (unique_constraints.items) |existing| {
                if (std.mem.eql(u8, existing.method.type_var, info.dispatcher_name) and
                    std.mem.eql(u8, existing.method.method_name, info.fn_name_text))
                {
                    is_dup = true;
                    break;
                }
            }
            if (is_dup) continue;

            // Extract the method's signature with the same context, so its
            // variables keep the names they have in the main type.
            const fn_type = try extractDocTypeInner(&ctx, info.fn_var) orelse
                try allocDocType(gpa, .@"error");

            try unique_constraints.append(gpa, .{ .method = .{
                .type_var = try gpa.dupe(u8, info.dispatcher_name),
                .method_name = try gpa.dupe(u8, info.fn_name_text),
                .signature = fn_type,
            } });
        }

        // Sort constraints alphabetically by (type_var, method_name)
        std.mem.sort(DocType.Constraint, unique_constraints.items, {}, struct {
            fn lessThan(_: void, a: DocType.Constraint, b: DocType.Constraint) bool {
                const type_cmp = std.mem.order(u8, a.method.type_var, b.method.type_var);
                if (type_cmp != .eq) return type_cmp == .lt;
                return std.mem.order(u8, a.method.method_name, b.method.method_name) == .lt;
            }
        }.lessThan);

        // Move constraints to owned slice
        const owned_constraints = try gpa.alloc(DocType.Constraint, unique_constraints.items.len);
        @memcpy(owned_constraints, unique_constraints.items);

        // Clear the unique_constraints so the deferred free doesn't double-free
        unique_constraints.clearRetainingCapacity();

        return try allocDocType(gpa, .{ .where_clause = .{
            .type = base_type.?,
            .constraints = owned_constraints,
            .layout = .compact,
        } });
    }

    return base_type;
}

const ConstraintInfo = struct {
    dispatcher_name: []const u8, // borrowed from idents store or from the extracted DocType
    fn_name_text: []const u8, // borrowed from idents store
    fn_var: Var,
};

const TypeReferenceDisplay = struct {
    /// Owned by the resulting DocType.
    module_path: []const u8,
    /// Owned by the resulting DocType.
    type_name: []const u8,
};

fn inferredTypeReferenceDisplay(
    ctx: *const ExtractContext,
    origin_module: base.ModuleIdentity.Idx,
    source_decl: ?u32,
    origin_text: []const u8,
    ident_text: []const u8,
) ExtractError!TypeReferenceDisplay {
    if (source_decl) |raw_statement| {
        const origin_identity = ctx.env.moduleIdentityHash(origin_module);
        const statement: CIR.Statement.Idx = @fromBackingInt(@intCast(raw_statement));
        if (selectPublicProjection(
            ctx.reference_routing.current,
            ctx.reference_routing.all,
            origin_identity,
            statement,
        )) |projection| {
            const source_name = typeDeclName(projection.source_env, statement) orelse
                base.invariant("docs invariant violated: projected alias source does not name a type declaration in `{s}`", .{projection.public_name});
            const module_path = try projectionModulePath(ctx.gpa, ctx.reference_routing, projection);
            errdefer ctx.gpa.free(module_path);
            return .{
                .module_path = module_path,
                .type_name = try projectedEntryName(ctx.gpa, projection.source_env, projection, source_name),
            };
        }
    }

    const module_path = try ctx.gpa.dupe(u8, getModulePath(origin_text));
    errdefer ctx.gpa.free(module_path);
    return .{
        .module_path = module_path,
        .type_name = try ctx.gpa.dupe(u8, getDisplayName(origin_text, ident_text)),
    };
}

fn extractDocTypeInner(
    ctx: *ExtractContext,
    var_: Var,
) ExtractError!?*const DocType {
    const gpa = ctx.gpa;
    const types = ctx.types;
    const idents = ctx.idents;

    if (@backingInt(var_) >= types.len()) {
        return try allocDocType(gpa, .@"error");
    }

    const resolved = types.resolveVar(var_);

    if (@backingInt(resolved.var_) >= types.len()) {
        return try allocDocType(gpa, .@"error");
    }

    if (resolved.desc.content == .err) {
        return try allocDocType(gpa, .@"error");
    }

    // Cycle detection
    for (ctx.seen.items) |seen_var| {
        if (seen_var == resolved.var_) {
            return try allocDocType(gpa, .@"error");
        }
    }
    try ctx.seen.append(gpa, resolved.var_);
    defer _ = ctx.seen.pop();

    switch (resolved.desc.content) {
        .flex => |flex| {
            // Check for a literal-conversion constraint and default to the
            // literal kind's default type (numeral -> Dec, quote -> Str).
            const constraints = types.sliceStaticDispatchConstraints(flex.constraints);
            var literal_kind: ?types_mod.StaticDispatchConstraint.LiteralKind = null;
            for (constraints) |constraint| {
                if (constraint.origin.literalKind()) |kind| {
                    literal_kind = kind;
                    break;
                }
            }

            if (literal_kind) |kind| {
                // Default open literal types for display
                return switch (kind) {
                    .numeral => try allocDocType(gpa, .{ .type_ref = .{
                        .module_path = try gpa.dupe(u8, "Num"),
                        .type_name = try gpa.dupe(u8, "Dec"),
                    } }),
                    .quote, .interpolation => try allocDocType(gpa, .{ .type_ref = .{
                        .module_path = try gpa.dupe(u8, ""),
                        .type_name = try gpa.dupe(u8, "Str"),
                    } }),
                };
            }

            // Get the variable name
            const var_name = if (flex.name) |ident_idx|
                try gpa.dupe(u8, idents.getText(ident_idx))
            else
                try ctx.getFlexVarName(resolved.var_);

            // Collect non-numeral constraints for where clause
            for (constraints) |constraint| {
                if (constraint.origin != .from_literal) {
                    const dispatcher_name = if (flex.name) |ident_idx| idents.getText(ident_idx) else var_name;
                    try ctx.constraints_list.append(gpa, .{
                        .dispatcher_name = dispatcher_name,
                        .fn_name_text = idents.getText(constraint.fn_name),
                        .fn_var = constraint.fn_var,
                    });
                }
            }

            return try allocDocType(gpa, .{ .type_var = var_name });
        },
        .rigid => |rigid| {
            const var_name = idents.getText(rigid.name);

            // Collect constraints for where clause
            const constraints = types.sliceStaticDispatchConstraints(rigid.constraints);
            for (constraints) |constraint| {
                try ctx.constraints_list.append(gpa, .{
                    .dispatcher_name = var_name,
                    .fn_name_text = idents.getText(constraint.fn_name),
                    .fn_var = constraint.fn_var,
                });
            }

            return try allocDocType(gpa, .{ .type_var = try gpa.dupe(u8, var_name) });
        },
        .alias => |alias| {
            const origin_text = ctx.env.moduleIdentityDisplayText(alias.origin_module);
            const ident_text = idents.getText(alias.ident.ident_idx);
            const display = try inferredTypeReferenceDisplay(
                ctx,
                alias.origin_module,
                alias.source_decl.toOptional(),
                origin_text,
                ident_text,
            );
            return displayedTypeApplication(ctx, display, types.iterAliasArgs(alias));
        },
        .structure => |flat_type| {
            return try extractFlatType(ctx, flat_type);
        },
        .field_presence => {
            // A presence variable is never a documentable type in its own
            // right; it only appears on a record field's presence axis. Render
            // as the error type, consistent with `.err`.
            return try allocDocType(gpa, .@"error");
        },
        .err => {
            return try allocDocType(gpa, .@"error");
        },
    }
}

fn extractFlatType(
    ctx: *ExtractContext,
    flat_type: FlatType,
) ExtractError!*const DocType {
    const gpa = ctx.gpa;
    switch (flat_type) {
        .fn_pure => |func| {
            return try extractFunction(ctx, func, false);
        },
        .fn_effectful => |func| {
            return try extractFunction(ctx, func, true);
        },
        .fn_unbound => |func| {
            return try extractFunction(ctx, func, false);
        },
        .nominal_type => |nominal| {
            return try extractNominalType(ctx, nominal);
        },
        .record => |record| {
            return try extractRecord(ctx, record);
        },
        .tuple => |tuple| {
            return try extractTuple(ctx, tuple);
        },
        .tag_union => |tag_union| {
            return try extractTagUnion(ctx, tag_union);
        },
        .empty_record => {
            return try allocDocType(gpa, .{ .record = .{
                .fields = try gpa.alloc(DocType.Field, 0),
                .ext = null,
                .is_open = false,
                .layout = .compact,
            } });
        },
        .empty_tag_union => {
            return try allocDocType(gpa, .{ .tag_union = .{
                .tags = try gpa.alloc(DocType.Tag, 0),
                .ext = null,
                .is_open = false,
                .layout = .compact,
            } });
        },
    }
}

fn extractFunction(
    ctx: *ExtractContext,
    func: types_mod.Func,
    effectful: bool,
) ExtractError!*const DocType {
    const gpa = ctx.gpa;
    const arg_vars = ctx.types.sliceVars(func.args);

    var args = try gpa.alloc(*const DocType, arg_vars.len);
    errdefer gpa.free(args);

    for (arg_vars, 0..) |arg_var, i| {
        args[i] = try extractDocTypeInner(ctx, arg_var) orelse
            try allocDocType(gpa, .@"error");
    }

    const ret = try extractDocTypeInner(ctx, func.ret) orelse
        try allocDocType(gpa, .@"error");

    return try allocDocType(gpa, .{ .function = .{
        .args = args,
        .ret = ret,
        .effectful = effectful,
    } });
}

/// Builds the doc type that refers to `display`, applied to the iterated
/// type arguments when there are any. Takes ownership of `display`'s strings.
fn displayedTypeApplication(
    ctx: *ExtractContext,
    display: TypeReferenceDisplay,
    args_iter_in: anytype,
) ExtractError!*const DocType {
    const gpa = ctx.gpa;
    var display_moved = false;
    errdefer if (!display_moved) {
        gpa.free(display.module_path);
        gpa.free(display.type_name);
    };

    var args_iter = args_iter_in;
    if (args_iter.count() == 0) {
        return try allocDocType(gpa, .{ .type_ref = .{
            .module_path = display.module_path,
            .type_name = display.type_name,
        } });
    }

    const constructor = try allocDocType(gpa, .{ .type_ref = .{
        .module_path = display.module_path,
        .type_name = display.type_name,
    } });
    display_moved = true;
    errdefer {
        constructor.deinit(gpa);
        gpa.destroy(constructor);
    }

    var args = std.ArrayList(*const DocType).empty;
    defer args.deinit(gpa);

    while (args_iter.next()) |arg_var| {
        const arg_type = try extractDocTypeInner(ctx, arg_var) orelse
            try allocDocType(gpa, .@"error");
        try args.append(gpa, arg_type);
    }

    const args_slice = try args.toOwnedSlice(gpa);
    return try allocDocType(gpa, .{ .apply = .{
        .constructor = constructor,
        .args = args_slice,
        .layout = .compact,
    } });
}

fn extractNominalType(
    ctx: *ExtractContext,
    nominal: NominalType,
) ExtractError!*const DocType {
    const idents = ctx.idents;
    const origin_text = ctx.env.moduleIdentityDisplayText(nominal.origin_module);
    const ident_text = idents.getText(nominal.ident.ident_idx);
    const display = try inferredTypeReferenceDisplay(
        ctx,
        nominal.origin_module,
        nominal.sourceDeclOptional(),
        origin_text,
        ident_text,
    );
    return displayedTypeApplication(ctx, display, ctx.types.iterNominalArgs(nominal));
}

/// The documentation kind of a solved record field. A field whose kind solved
/// `optional` documents as `name ?: Type`. A required field, a defaulted field
/// (a required slot at runtime—rendering its default value from the solved
/// type is deferred, design.md "Defaulted Fields"), or a still-flex kind (flex
/// defaults to required, design.md "Field Kinds (All-Dynamic Optional Fields)")
/// all document as plain required fields. Mirrors TypeWriter's
/// `writeRecordFieldSeparator`.
fn docFieldKind(
    types: *const TypeStore,
    presence: types_mod.RecordField.Presence,
) DocType.Field.Kind {
    return switch (presence.decode()) {
        .required => .required,
        .unknown => |unknown| switch (types.resolveVar(unknown.presence).desc.content) {
            .field_presence => |fp| switch (fp) {
                .required, .defaulted => .required,
                .optional => .optional,
            },
            .flex, .rigid, .alias, .structure, .err => .required,
        },
    };
}

fn extractRecord(
    ctx: *ExtractContext,
    record: types_mod.Record,
) ExtractError!*const DocType {
    const gpa = ctx.gpa;
    const types = ctx.types;
    const idents = ctx.idents;

    // Gather record fields by following the extension chain
    var all_fields = std.ArrayList(types_mod.RecordField).empty;
    defer all_fields.deinit(gpa);

    // Get fields from the initial record
    const initial_slice = types.getRecordFieldsSlice(record.fields);
    for (initial_slice.items(.name), initial_slice.items(.presence)) |name, presence| {
        try all_fields.append(gpa, .{ .name = name, .presence = presence });
    }

    // Follow the extension chain
    var ext = record.ext;
    var ext_doc_type: ?*const DocType = null;
    var is_open = false;
    var guard_count: usize = 0;
    while (guard_count < 100) : (guard_count += 1) {
        const ext_resolved = types.resolveVar(ext);
        switch (ext_resolved.desc.content) {
            .flex => |flex| {
                // An uncommitted record tail documents as the closed row it
                // reads as (design.md "Uncommitted Record Tails").
                if (ext_resolved.desc.flags.uncommitted_record_tail) break;
                const ident_text: ?[]const u8 = if (flex.name) |ident_idx|
                    idents.getText(ident_idx)
                else
                    null;

                is_open = true;
                // The tail's display name; a generated name is owned by the
                // tail's DocType, which outlives the constraints list.
                const tail_name: []const u8 = if (ident_text) |t| blk: {
                    if (t.len == 0 or t[0] == '#') {
                        // Synthetic anonymous-open name—render as `..` with no name.
                    } else {
                        ext_doc_type = try allocDocType(gpa, .{ .type_var = try gpa.dupe(u8, t) });
                    }
                    break :blk t;
                } else blk: {
                    const name = try ctx.getFlexVarName(ext_resolved.var_);
                    ext_doc_type = try allocDocType(gpa, .{ .type_var = name });
                    break :blk name;
                };

                // Collect constraints from the extension variable
                for (types.sliceStaticDispatchConstraints(flex.constraints)) |constraint| {
                    if (constraint.origin != .from_literal) {
                        try ctx.constraints_list.append(gpa, .{
                            .dispatcher_name = tail_name,
                            .fn_name_text = idents.getText(constraint.fn_name),
                            .fn_var = constraint.fn_var,
                        });
                    }
                }
                break;
            },
            .rigid => |rigid| {
                const var_name = idents.getText(rigid.name);

                const constraints = types.sliceStaticDispatchConstraints(rigid.constraints);
                for (constraints) |constraint| {
                    try ctx.constraints_list.append(gpa, .{
                        .dispatcher_name = var_name,
                        .fn_name_text = idents.getText(constraint.fn_name),
                        .fn_var = constraint.fn_var,
                    });
                }

                is_open = true;
                if (var_name.len == 0 or var_name[0] != '#') {
                    ext_doc_type = try allocDocType(gpa, .{ .type_var = try gpa.dupe(u8, var_name) });
                }
                break;
            },
            .alias => |alias| {
                ext = types.getAliasBackingVar(alias);
            },
            .structure => |ft| {
                switch (ft) {
                    .record => |ext_record| {
                        const ext_slice = types.getRecordFieldsSlice(ext_record.fields);
                        for (ext_slice.items(.name), ext_slice.items(.presence)) |name, presence| {
                            try all_fields.append(gpa, .{ .name = name, .presence = presence });
                        }
                        ext = ext_record.ext;
                    },
                    .empty_record => break,
                    .tuple,
                    .nominal_type,
                    .fn_pure,
                    .fn_effectful,
                    .fn_unbound,
                    .tag_union,
                    .empty_tag_union,
                    => break,
                }
            },
            // A presence variable can never be a record extension tail.
            .field_presence => break,
            .err => break,
        }
    }

    // Sort fields alphabetically
    std.mem.sort(types_mod.RecordField, all_fields.items, idents, comptime types_mod.RecordField.sortByNameAsc);

    // Build DocType.Field array from gathered fields
    var doc_fields = try gpa.alloc(DocType.Field, all_fields.items.len);
    for (all_fields.items, 0..) |field, i| {
        doc_fields[i] = .{
            .name = try gpa.dupe(u8, idents.getText(field.name)),
            // Every field carries a value type on the type axis, independent of
            // the solved kind (design.md "Field Kinds"); the kind only selects
            // the `:` / `?:` separator.
            .type = try extractDocTypeInner(ctx, field.presence.typeVar()) orelse
                try allocDocType(gpa, .@"error"),
            .kind = docFieldKind(types, field.presence),
        };
    }

    return try allocDocType(gpa, .{ .record = .{
        .fields = doc_fields,
        .ext = ext_doc_type,
        .is_open = is_open,
        .layout = .compact,
    } });
}

fn extractTuple(
    ctx: *ExtractContext,
    tuple: types_mod.Tuple,
) ExtractError!*const DocType {
    const gpa = ctx.gpa;
    const elem_vars = ctx.types.sliceVars(tuple.elems);
    var elems = try gpa.alloc(*const DocType, elem_vars.len);
    for (elem_vars, 0..) |elem_var, i| {
        elems[i] = try extractDocTypeInner(ctx, elem_var) orelse
            try allocDocType(gpa, .@"error");
    }
    return try allocDocType(gpa, .{ .tuple = .{
        .elems = elems,
        .layout = .compact,
    } });
}

fn extractTagUnion(
    ctx: *ExtractContext,
    tag_union: types_mod.TagUnion,
) ExtractError!*const DocType {
    const gpa = ctx.gpa;
    const types = ctx.types;
    const idents = ctx.idents;

    // Bounds check the tags range. A range holding no tags addresses no row.
    const tags_start_idx = @backingInt(tag_union.tags.start);
    const tags_len = types.tags.len();
    if (tag_union.tags.count != 0 and (tags_start_idx >= tags_len or tags_start_idx + tag_union.tags.count > tags_len)) {
        return try allocDocType(gpa, .@"error");
    }

    var tags = std.ArrayList(DocType.Tag).empty;
    defer tags.deinit(gpa);

    var iter = tag_union.tags.iterIndices();
    while (iter.next()) |tag_idx| {
        const tag = types.tags.get(tag_idx);
        const tag_name = try gpa.dupe(u8, idents.getText(tag.name));

        const tag_arg_vars = types.sliceVars(tag.args);
        var tag_args = try gpa.alloc(*const DocType, tag_arg_vars.len);
        for (tag_arg_vars, 0..) |arg_var, i| {
            tag_args[i] = try extractDocTypeInner(ctx, arg_var) orelse
                try allocDocType(gpa, .@"error");
        }

        try tags.append(gpa, .{
            .name = tag_name,
            .args = tag_args,
            .layout = .compact,
        });
    }

    // Handle extension variable
    var ext_type: ?*const DocType = null;
    var is_open = false;
    const ext_resolved = types.resolveVar(tag_union.ext);
    switch (ext_resolved.desc.content) {
        .flex => |flex| {
            if (flex.name) |ident_idx| {
                const name = idents.getText(ident_idx);
                is_open = true;
                if (name.len > 0 and name[0] != '#') {
                    ext_type = try allocDocType(gpa, .{ .type_var = try gpa.dupe(u8, name) });
                }
            }
            // unnamed flex with no constraints = closed union (no extension)

            const constraints = types.sliceStaticDispatchConstraints(flex.constraints);
            for (constraints) |constraint| {
                const var_name = if (flex.name) |ident_idx| idents.getText(ident_idx) else "_";
                try ctx.constraints_list.append(gpa, .{
                    .dispatcher_name = var_name,
                    .fn_name_text = idents.getText(constraint.fn_name),
                    .fn_var = constraint.fn_var,
                });
            }
        },
        .rigid => |rigid| {
            const name = idents.getText(rigid.name);
            is_open = true;
            if (name.len > 0 and name[0] != '#') {
                ext_type = try allocDocType(gpa, .{ .type_var = try gpa.dupe(u8, name) });
            }

            const constraints = types.sliceStaticDispatchConstraints(rigid.constraints);
            for (constraints) |constraint| {
                try ctx.constraints_list.append(gpa, .{
                    .dispatcher_name = name,
                    .fn_name_text = idents.getText(constraint.fn_name),
                    .fn_var = constraint.fn_var,
                });
            }
        },
        .structure => |ft| switch (ft) {
            .empty_tag_union => {}, // closed union
            .record,
            .tuple,
            .nominal_type,
            .fn_pure,
            .fn_effectful,
            .fn_unbound,
            .empty_record,
            .tag_union,
            => {
                is_open = true;
                ext_type = try extractDocTypeInner(ctx, tag_union.ext);
            },
        },
        .alias => {
            is_open = true;
            ext_type = try extractDocTypeInner(ctx, tag_union.ext);
        },
        // A presence variable is never a tag-union tail; treat it as a closed
        // union like `.err`.
        .field_presence => {},
        .err => {},
    }

    const tags_slice = try tags.toOwnedSlice(gpa);
    return try allocDocType(gpa, .{ .tag_union = .{
        .tags = tags_slice,
        .ext = ext_type,
        .is_open = is_open,
        .layout = .compact,
    } });
}

// --- Helpers ---

/// Allocate a DocType on the heap.
fn allocDocType(gpa: Allocator, value: DocType) ExtractError!*const DocType {
    const ptr = try gpa.create(DocType);
    ptr.* = value;
    return ptr;
}

/// Parse a full type name (like "Builtin.Str", "Num.U64") into module_path and type_name.
/// For the structured output, we want to preserve the full module path as-is from the compiler.
fn getDisplayName(origin_text: []const u8, ident_text: []const u8) []const u8 {
    // Strip module prefix from the ident text if it matches the origin
    // e.g., origin="Builtin", ident="Builtin.Str" -> display="Str"
    // e.g., origin="Num", ident="Num.U64" -> display="U64"
    if (origin_text.len > 0) {
        // Check if ident starts with origin + "."
        if (std.mem.startsWith(u8, ident_text, origin_text)) {
            if (ident_text.len > origin_text.len and ident_text[origin_text.len] == '.') {
                const after_prefix = ident_text[origin_text.len + 1 ..];
                // Also strip "Num." if present after "Builtin."
                if (std.mem.eql(u8, origin_text, "Builtin") and std.mem.startsWith(u8, after_prefix, "Num.")) {
                    return after_prefix[4..];
                }
                return after_prefix;
            }
        }

        // Check if ident starts with "Builtin." even when origin is something else
        if (std.mem.startsWith(u8, ident_text, "Builtin.")) {
            const after_builtin = ident_text[8..];
            if (std.mem.startsWith(u8, after_builtin, "Num.")) {
                return after_builtin[4..];
            }
            return after_builtin;
        }

        // Check if ident starts with "Num."
        if (std.mem.startsWith(u8, ident_text, "Num.")) {
            return ident_text[4..];
        }
    }

    return ident_text;
}

/// Get the module path from the origin text.
/// The origin_module text is the raw module path from the compiler.
/// Returns empty string for compiler-owned builtin types since Builtin is an implementation detail.
fn getModulePath(origin_text: []const u8) []const u8 {
    if (std.mem.eql(u8, origin_text, "Builtin") or CIR.Import.isCompilerBuiltinImportName(origin_text)) {
        return "";
    }
    return origin_text;
}

fn convertModuleKind(kind: ModuleEnv.ModuleKind) DocModel.ModuleKind {
    return switch (kind) {
        .app, .default_app => .app,
        .module => .module,
        .package => .package,
        .platform => .platform,
        .type_module => .type_module,
        .hosted, .malformed => .app, // hosted and malformed modules are not documented as package modules
    };
}

fn isInternalBuiltin(name: []const u8) bool {
    // Filter out unsafe/internal builtin functions
    return std.mem.endsWith(u8, name, "_unsafe") or
        std.mem.endsWith(u8, name, "_lossy");
}

/// Whether an entry of the module being documented must be left out of the docs.
///
/// Internal builtin types are keyed off the module name rather than the package
/// name because they must stay undocumented however docs were invoked:
/// publishing a type Roc code cannot name would hand readers a signature they
/// have no way to write down.
fn entryIsUndocumented(
    package_name: []const u8,
    module_name: []const u8,
    entry_name: []const u8,
) bool {
    if (std.mem.eql(u8, package_name, "Builtin") and isInternalBuiltin(entry_name)) return true;
    return std.mem.eql(u8, module_name, "Builtin") and CIR.builtinTypeIsInternal(entry_name);
}

fn findEntryByName(entries: []const DocModel.DocEntry, name: []const u8) bool {
    for (entries) |entry| {
        if (std.mem.eql(u8, entry.name, name)) return true;
    }
    return false;
}

fn joinLines(gpa: Allocator, lines: []const []const u8) Allocator.Error![]u8 {
    // Calculate total length
    var total_len: usize = 0;
    for (lines, 0..) |line, i| {
        if (i > 0) total_len += 1; // newline
        total_len += line.len;
    }

    const result = try gpa.alloc(u8, total_len);
    var pos: usize = 0;
    for (lines, 0..) |line, i| {
        if (i > 0) {
            result[pos] = '\n';
            pos += 1;
        }
        @memcpy(result[pos..][0..line.len], line);
        pos += line.len;
    }
    return result;
}

/// Moves `entry` out under the name `short_name`, leaving behind a husk
/// that still owns only its original name.
fn moveEntryForReparenting(
    gpa: Allocator,
    entry: *DocModel.DocEntry,
    short_name: []const u8,
) Allocator.Error!DocModel.DocEntry {
    const new_name = try gpa.dupe(u8, short_name);
    errdefer gpa.free(new_name);

    const empty_children = try gpa.alloc(DocModel.DocEntry, 0);
    errdefer gpa.free(empty_children);

    var moved = entry.*;
    moved.name = new_name;

    entry.children = empty_children;
    entry.type_header = null;
    entry.type_signature = null;
    entry.doc_comment = null;
    entry.doc_refs = &.{};

    return moved;
}

/// Reference implementation of the old byteOffsetToLine for test comparison.
fn oldByteOffsetToLine(source: []const u8, offset: u32) u32 {
    var line: u32 = 1;
    const end = @min(@as(usize, offset), source.len);
    var i: usize = 0;
    while (i < end) : (i += 1) {
        if (source[i] == '\n') line += 1;
    }
    return line;
}

fn expectLineIndexMatches(source: []const u8) Allocator.Error!void {
    const gpa = std.testing.allocator;
    const index = try LineIndex.build(gpa, source);
    defer index.deinit(gpa);

    const end: u32 = @intCast(source.len);
    var offset: u32 = 0;
    while (offset <= end) : (offset += 1) {
        const expected = oldByteOffsetToLine(source, offset);
        const actual = index.lineOf(offset);
        if (expected != actual) {
            base.invariant("lineOf({d}): expected {d}, got {d}", .{ offset, expected, actual });
        }
    }
}

test "extractDocComment: agrees with hover about section headers" {
    const gpa = std.testing.allocator;
    const source = "## a\n### b\n## c\nfoo = 42";
    const index = try LineIndex.build(gpa, source);
    defer index.deinit(gpa);

    const doc = (try extractDocComment(gpa, source, @intCast(std.mem.find(u8, source, "foo").?), index)).?;
    defer gpa.free(doc.text);
    try std.testing.expectEqualStrings("c", doc.text);
    try std.testing.expectEqual(@as(u32, 3), doc.start_line);
}

test "extractModuleDocComment: a section header is not module documentation" {
    const gpa = std.testing.allocator;
    const index = try LineIndex.build(gpa, "");
    defer index.deinit(gpa);

    try std.testing.expect(try extractModuleDocComment(gpa, "### Helpers\nfoo = 42", index) == null);

    const doc = (try extractModuleDocComment(gpa, "## About\n### Helpers\nfoo = 42", index)).?;
    defer gpa.free(doc.text);
    try std.testing.expectEqualStrings("About", doc.text);
}

test "LineIndex: empty source" {
    try expectLineIndexMatches("");
}

test "LineIndex: single line, no newline" {
    try expectLineIndexMatches("hello world");
}

test "LineIndex: single trailing newline" {
    try expectLineIndexMatches("hello\n");
}

test "LineIndex: two lines" {
    try expectLineIndexMatches("hello\nworld");
}

test "LineIndex: two lines with trailing newline" {
    try expectLineIndexMatches("hello\nworld\n");
}

test "LineIndex: multiple lines" {
    try expectLineIndexMatches("line1\nline2\nline3\nline4");
}

test "LineIndex: consecutive newlines" {
    try expectLineIndexMatches("a\n\n\nb\n");
}

test "LineIndex: offset at newline byte" {
    try expectLineIndexMatches("abc\ndef\nghi");
}

test "LineIndex: offset beyond source length clamps to line count" {
    const gpa = std.testing.allocator;
    const source = "one\ntwo\nthree";
    const index = try LineIndex.build(gpa, source);
    defer index.deinit(gpa);

    // Offset past end of source should still return the last line
    const beyond: u32 = @intCast(source.len + 100);
    const expected = oldByteOffsetToLine(source, beyond);
    const actual = index.lineOf(beyond);
    try std.testing.expectEqual(expected, actual);
}

test "LineIndex: offset zero" {
    const gpa = std.testing.allocator;
    const source = "first\nsecond\nthird";
    const index = try LineIndex.build(gpa, source);
    defer index.deinit(gpa);

    try std.testing.expectEqual(@as(u32, 1), index.lineOf(0));
}

test "issue 11592: inferred nested function tag payloads stay compact" {
    const gpa = std.testing.allocator;
    var env = try ModuleEnv.init(gpa, "");
    defer env.deinit();
    var store = try TypeStore.init(gpa);
    defer store.deinit();
    const a = try store.fresh();
    const b = try store.fresh();
    const c = try store.fresh();
    const d = try store.fresh();
    const tags = try store.appendTags(&.{
        .{ .name = try env.getIdentStore().insert(gpa, Ident.for_text("Ok")), .args = try store.appendVars(&.{c}) },
        .{ .name = try env.getIdentStore().insert(gpa, Ident.for_text("Err")), .args = try store.appendVars(&.{d}) },
    });
    const closed = try store.freshFromContent(.{ .structure = .empty_tag_union });
    const result = try store.freshFromContent(.{ .structure = .{ .tag_union = .{ .tags = tags, .ext = closed } } });
    const inner = try store.freshFromContent(.{ .structure = .{ .fn_pure = .{ .args = try store.appendVars(&.{b}), .ret = result } } });
    const outer = try store.freshFromContent(.{ .structure = .{ .fn_pure = .{ .args = try store.appendVars(&.{a}), .ret = inner } } });
    const doc = (try extractDocType(gpa, &store, &env, "Test", .{ .current = null, .all = &.{}, .page_name = "Test", .page_path = "Test" }, outer)).?;
    defer {
        doc.deinit(gpa);
        gpa.destroy(doc);
    }
    const union_doc = doc.function.ret.function.ret.tag_union;
    try std.testing.expectEqual(DocType.Layout.compact, union_doc.layout);
    try std.testing.expectEqual(@as(usize, 2), union_doc.tags.len);
    for (union_doc.tags) |tag| {
        try std.testing.expectEqual(DocType.Layout.compact, tag.layout);
        try std.testing.expectEqual(@as(usize, 1), tag.args.len);
    }
}

// repro for https://github.com/roc-lang/roc/issues/13541
// An inferred `(a, b) -> c where [b.foo : b -> c]` must name the variables in
// the where clause consistently with the outer signature, rather than
// renumbering them from `a` (`where [b.foo : a -> b]`).
test "issue 13541: inferred where clause shares flex var names with the signature" {
    const gpa = std.testing.allocator;
    var env = try ModuleEnv.init(gpa, "");
    defer env.deinit();
    var store = try TypeStore.init(gpa);
    defer store.deinit();
    const a = try store.fresh();
    const b = try store.fresh();
    const c = try store.fresh();
    const foo_fn = try store.freshFromContent(.{ .structure = .{ .fn_pure = .{ .args = try store.appendVars(&.{b}), .ret = c } } });
    const constraints = try store.appendStaticDispatchConstraints(&.{.{
        .fn_name = try env.getIdentStore().insert(gpa, Ident.for_text("foo")),
        .fn_var = foo_fn,
        .origin = .method_call,
    }});
    try store.setVarContent(b, .{ .flex = types_mod.Flex.init().withConstraints(constraints) });
    const outer = try store.freshFromContent(.{ .structure = .{ .fn_pure = .{ .args = try store.appendVars(&.{ a, b }), .ret = c } } });

    const doc = (try extractDocType(gpa, &store, &env, "Test", .{ .current = null, .all = &.{}, .page_name = "Test", .page_path = "Test" }, outer)).?;
    defer {
        doc.deinit(gpa);
        gpa.destroy(doc);
    }

    const where_clause = doc.where_clause;
    const signature = where_clause.type.function;
    try std.testing.expectEqual(@as(usize, 2), signature.args.len);
    const b_name = signature.args[1].type_var;
    const c_name = signature.ret.type_var;
    try std.testing.expect(!std.mem.eql(u8, signature.args[0].type_var, b_name));

    try std.testing.expectEqual(@as(usize, 1), where_clause.constraints.len);
    const method = where_clause.constraints[0].method;
    try std.testing.expectEqualStrings("foo", method.method_name);
    try std.testing.expectEqualStrings(b_name, method.type_var);
    const method_fn = method.signature.function;
    try std.testing.expectEqual(@as(usize, 1), method_fn.args.len);
    try std.testing.expectEqualStrings(b_name, method_fn.args[0].type_var);
    try std.testing.expectEqualStrings(c_name, method_fn.ret.type_var);
}

// An inferred open record whose unnamed tail carries a method constraint must
// not leak the tail's generated name (the testing allocator reports leaks).
test "issue 13541: inferred constrained open record tail does not leak its name" {
    const gpa = std.testing.allocator;
    var env = try ModuleEnv.init(gpa, "");
    defer env.deinit();
    var store = try TypeStore.init(gpa);
    defer store.deinit();
    const ext = try store.fresh();
    const field_var = try store.fresh();
    const foo_fn = try store.freshFromContent(.{ .structure = .{ .fn_pure = .{ .args = try store.appendVars(&.{ext}), .ret = field_var } } });
    const constraints = try store.appendStaticDispatchConstraints(&.{.{
        .fn_name = try env.getIdentStore().insert(gpa, Ident.for_text("foo")),
        .fn_var = foo_fn,
        .origin = .method_call,
    }});
    try store.setVarContent(ext, .{ .flex = types_mod.Flex.init().withConstraints(constraints) });
    const fields = try store.appendRecordFields(&.{.{
        .name = try env.getIdentStore().insert(gpa, Ident.for_text("x")),
        .presence = types_mod.RecordField.Presence.required(field_var),
    }});
    const record = try store.freshFromContent(.{ .structure = .{ .record = .{ .fields = fields, .ext = ext } } });

    const doc = (try extractDocType(gpa, &store, &env, "Test", .{ .current = null, .all = &.{}, .page_name = "Test", .page_path = "Test" }, record)).?;
    defer {
        doc.deinit(gpa);
        gpa.destroy(doc);
    }

    const where_clause = doc.where_clause;
    const ext_name = where_clause.type.record.ext.?.type_var;
    try std.testing.expectEqual(@as(usize, 1), where_clause.constraints.len);
    try std.testing.expectEqualStrings(ext_name, where_clause.constraints[0].method.type_var);
}

/// Counts every byte an allocation or an in-place growth hands out, so the
/// total measures the work of building the extracted entries.
const AllocatedBytesCounter = struct {
    child: Allocator,
    total_bytes: usize = 0,

    fn allocator(self: *AllocatedBytesCounter) Allocator {
        return .{
            .ptr = self,
            .vtable = &.{
                .alloc = alloc,
                .resize = resize,
                .remap = remap,
                .free = free,
            },
        };
    }

    fn alloc(ctx: *anyopaque, len: usize, alignment: std.mem.Alignment, ret_addr: usize) ?[*]u8 {
        const self: *AllocatedBytesCounter = @ptrCast(@alignCast(ctx));
        const result = self.child.rawAlloc(len, alignment, ret_addr);
        if (result != null) self.total_bytes += len;
        return result;
    }

    fn resize(ctx: *anyopaque, memory: []u8, alignment: std.mem.Alignment, new_len: usize, ret_addr: usize) bool {
        const self: *AllocatedBytesCounter = @ptrCast(@alignCast(ctx));
        if (!self.child.rawResize(memory, alignment, new_len, ret_addr)) return false;
        if (new_len > memory.len) self.total_bytes += new_len - memory.len;
        return true;
    }

    fn remap(ctx: *anyopaque, memory: []u8, alignment: std.mem.Alignment, new_len: usize, ret_addr: usize) ?[*]u8 {
        const self: *AllocatedBytesCounter = @ptrCast(@alignCast(ctx));
        const result = self.child.rawRemap(memory, alignment, new_len, ret_addr);
        if (result != null and new_len > memory.len) self.total_bytes += new_len - memory.len;
        return result;
    }

    fn free(ctx: *anyopaque, memory: []u8, alignment: std.mem.Alignment, ret_addr: usize) void {
        const self: *AllocatedBytesCounter = @ptrCast(@alignCast(ctx));
        self.child.rawFree(memory, alignment, ret_addr);
    }
};

/// Bytes allocated while extracting docs for one type with `method_count` methods.
fn bytesToExtractTypeWithMethods(method_count: usize) (Allocator.Error || error{ TestExpectedEqual, TestUnexpectedResult })!usize {
    const gpa = std.testing.allocator;
    var source: std.ArrayList(u8) = .empty;
    defer source.deinit(gpa);
    try source.appendSlice(gpa, "Builtin :: [].{\n    Owner :: [OwnerTag].{\n");
    for (0..method_count) |i| {
        try source.print(gpa, "        m{d:0>5} : Owner -> Owner\n", .{i});
        try source.print(gpa, "        m{d:0>5} = |value| value\n", .{i});
    }
    try source.appendSlice(gpa, "    }\n}\n");

    var env = try ModuleEnv.init(gpa, source.items);
    defer env.deinit();
    const ast = try @import("parse").file(gpa, &env.common);
    defer ast.deinit();
    try std.testing.expectEqual(0, ast.tokenize_diagnostics.items.len);
    try std.testing.expectEqual(0, ast.parse_diagnostics.items.len);
    try env.initCIRFields("Builtin");
    var can = try @import("can").Can.initBuiltin(@import("can").CoreCtx.testing(gpa, gpa), &env, ast);
    defer can.deinit();
    try can.canonicalizeFile();
    try can.validateForChecking();
    const diagnostics = try env.getDiagnostics();
    defer gpa.free(diagnostics);
    try std.testing.expectEqual(0, diagnostics.len);

    var counter: AllocatedBytesCounter = .{ .child = gpa };
    var docs = try extractModuleDocsWithOptions(counter.allocator(), &env, "Builtin", null, .{});
    defer docs.deinit(counter.allocator());

    try std.testing.expectEqual(1, docs.entries.len);
    try std.testing.expectEqualStrings("Owner", docs.entries[0].name);
    try std.testing.expectEqual(method_count, docs.entries[0].children.len);
    return counter.total_bytes;
}

// Reproduces the quadratic reparenting from the tooling scaling report.
// Moving each method under its owning type must cost the same for every
// method, so doubling the methods at most doubles the bytes extraction
// allocates. Growing the owner's children by one element per method copies
// the whole list each time, which makes the total quadratic.
test "issue 13547: reparenting methods under their type allocates linearly in the method count" {
    const small = try bytesToExtractTypeWithMethods(128);
    const medium = try bytesToExtractTypeWithMethods(256);
    const large = try bytesToExtractTypeWithMethods(512);

    const first_increase = medium - small;
    const second_increase = large - medium;
    std.testing.expect(second_increase <= 2 * first_increase) catch |err| {
        std.debug.print(
            "extraction allocated {d} / {d} / {d} bytes for 128 / 256 / 512 methods; " ++
                "increases {d} then {d}\n",
            .{ small, medium, large, first_increase, second_increase },
        );
        return err;
    };
}
