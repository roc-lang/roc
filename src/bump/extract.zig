//! Builds a `PackageApi` from checked compiler artifacts.
//!
//! Public items are enumerated from CIR structure (top-level defs and type
//! declaration statements carry dotted names like "Taxonomy.Domain.Kingdom"),
//! applying the type-module visibility rule: in a type module only the type
//! matching the module name and its associated items are public. Every item's
//! type comes from the checked artifact—the canonical scheme/root published
//! at check time—never from source annotations or rendered strings.
//!
//! Extraction has no fallbacks: missing checked data for a public item, an
//! unknown origin module, or a public type from an unstable (path or
//! versionless) dependency is a hard error with a structured failure.

const std = @import("std");
const base = @import("base");
const collections = @import("collections");
const can = @import("can");
const check = @import("check");

const PackageApi = @import("PackageApi.zig");

const ModuleEnv = can.ModuleEnv;
const CheckedArtifact = check.CheckedArtifact;
const canonical_type_keys = check.CanonicalTypeKeys;

const Allocator = std.mem.Allocator;
const CheckedTypeId = CheckedArtifact.CheckedTypeId;
const CheckedModuleArtifact = CheckedArtifact.CheckedModuleArtifact;
const CheckedTypeStoreView = CheckedArtifact.CheckedTypeStoreView;

/// A module position in the package API being extracted.
const ApiModuleIndex = enum(u32) { _ };

/// One exact public namespace used for API extraction or reference routing.
pub const ModuleInput = struct {
    /// The public namespace name, e.g. "Parser" or a platform root's name.
    exposed_name: []const u8,
    module_env: *const ModuleEnv,
    artifact: *const CheckedModuleArtifact,
    /// Restrict a non-type root module to these names and their children.
    exposed_names: ?[]const []const u8 = null,
    /// Exact source type represented by this public namespace.
    public_type_decl: ?can.CIR.Statement.Idx = null,
};

/// Resolves an origin module identity (as recorded in checked types) to the
/// package that owns it. Built by the caller from resolver results.
pub const OriginMap = struct {
    map: std.StringHashMapUnmanaged(Origin) = .empty,
    identity_map: std.AutoHashMapUnmanaged([32]u8, Origin) = .empty,

    pub const Origin = struct {
        kind: Kind,
        /// The module's bare (unqualified) name. Paths are built from this so
        /// they stay stable when the root package renames a dependency alias.
        /// Platform roots use an empty name because their items are unqualified.
        module_name: []const u8,
        /// Checked artifact for this compilation, used only while extracting a
        /// default literal from the identity that owns it. PackageApi copies
        /// canonical source into its arena and never retains this pointer.
        artifact: ?*const CheckedModuleArtifact = null,

        pub const Kind = union(enum) {
            /// A module of the package being extracted.
            self,
            builtin,
            /// A versioned URL dependency.
            external: PackageApi.TypeOrigin.External,
            /// A path dependency or versionless URL dependency; the payload
            /// is the dependency spec, for error reporting.
            unstable: []const u8,
        };
    };

    pub fn put(self: *OriginMap, gpa: Allocator, key: []const u8, origin: Origin) Allocator.Error!void {
        try self.map.put(gpa, key, origin);
    }

    pub fn putIdentity(self: *OriginMap, gpa: Allocator, key: *const [32]u8, origin: Origin) Allocator.Error!void {
        try self.identity_map.put(gpa, key.*, origin);
    }

    pub fn deinit(self: *OriginMap, gpa: Allocator) void {
        self.identity_map.deinit(gpa);
        self.map.deinit(gpa);
    }
};

/// Extraction fails hard: `ExtractFailed` always comes with a `Failure`.
pub const ExtractError = error{ OutOfMemory, ExtractFailed };

/// Structured description of why extraction failed. The strings are owned
/// (duplicated with the allocator passed to `extractPackageApi`); free them
/// with `deinit`.
pub const Failure = struct {
    kind: Kind,
    module_name: []const u8,
    item_path: []const u8,
    detail: []const u8,

    pub const Kind = enum {
        unpublished_public_type,
        unknown_origin_module,
        unstable_dependency_in_public_api,
        private_type_in_public_api,
    };

    pub fn deinit(self: Failure, gpa: Allocator) void {
        gpa.free(self.module_name);
        gpa.free(self.item_path);
        gpa.free(self.detail);
    }
};

/// Extract the public API from the first `api_input_count` namespaces. Any
/// remaining inputs are exact dependency projections used only to route named
/// references. On `error.ExtractFailed`, `failure` describes the problem.
pub fn extractPackageApi(
    gpa: Allocator,
    inputs: []const ModuleInput,
    api_input_count: usize,
    origins: *const OriginMap,
    failure: *?Failure,
) ExtractError!PackageApi {
    std.debug.assert(api_input_count <= inputs.len);
    var api = PackageApi.init(gpa);
    errdefer api.deinit();

    var extractor = Extractor{
        .gpa = gpa,
        .api = &api,
        .origins = origins,
        .failure = failure,
    };
    defer extractor.deinit();

    try extractor.inputs.appendSlice(gpa, inputs);
    for (inputs, 0..) |input, input_index| {
        const module_index = if (input_index < api_input_count)
            try api.addModule(try api.allocator().dupe(u8, input.exposed_name))
        else
            null;
        try extractor.input_modules.append(gpa, if (module_index) |index| .some(@fromBackingInt(@as(u32, @intCast(index)))) else .none);
    }
    try extractor.sortPublicInputs();
    try extractor.adoptRenamedNominals(api_input_count);

    for (extractor.input_modules.items, 0..) |module_index, input_index| {
        const api_module: usize = @backingInt(module_index.get() orelse continue);
        extractor.current_input = input_index;
        try extractor.extractModule(input_index, api_module);
    }

    try api.normalize();
    try extractor.checkSelfReferenceClosure();

    return api;
}

const Extractor = struct {
    gpa: Allocator,
    api: *PackageApi,
    origins: *const OriginMap,
    failure: *?Failure,
    /// Public namespaces: the caller's inputs followed by the namespaces of
    /// nominal types that a public alias renames (see `adoptRenamedNominals`).
    inputs: std.ArrayList(ModuleInput) = .empty,
    /// The PackageApi module that receives each namespace's items, parallel
    /// to `inputs`; null for namespaces used only to route references.
    input_modules: std.ArrayList(collections.OptionalId(ApiModuleIndex)) = .empty,
    /// Public namespaces sorted by owning checked artifact for binary routing.
    public_input_order: std.ArrayList(usize) = .empty,
    /// Public alias declarations whose nominal type is extracted in their
    /// place, under the alias's path.
    renaming_aliases: std.AutoHashMapUnmanaged(RenamingAlias, void) = .empty,
    current_input: usize = 0,
    /// Current module context for failure reporting.
    current_module: []const u8 = "",
    current_item: []const u8 = "",
    /// All `.self` named-reference paths seen in public signatures, for the
    /// closure check. Slices are arena-owned.
    self_refs: std.StringArrayHashMapUnmanaged(void) = .empty,
    /// Set while `derivedNeeds` converts what a derived method needs, which
    /// names types that need not themselves be public. Aliases are then seen
    /// through, a type of any package may be named, and a new variable is a
    /// backing variable.
    converting_needs: bool = false,

    const RenamingAlias = struct {
        input: usize,
        statement: can.CIR.Statement.Idx,
    };

    const NominalDecl = struct {
        owner_module: [32]u8,
        source_decl: u32,
    };

    const Rename = struct {
        nominal: CheckedArtifact.CheckedNominalType,
        /// The checked artifact recorded for the nominal's declaring module.
        artifact: ?*const CheckedModuleArtifact,
        alias: RenamingAlias,
        path: []const u8,
    };

    fn deinit(self: *Extractor) void {
        self.renaming_aliases.deinit(self.gpa);
        self.public_input_order.deinit(self.gpa);
        self.input_modules.deinit(self.gpa);
        self.inputs.deinit(self.gpa);
    }

    fn sortPublicInputs(self: *Extractor) Allocator.Error!void {
        self.public_input_order.clearRetainingCapacity();
        for (self.inputs.items, 0..) |_, input_index| {
            try self.public_input_order.append(self.gpa, input_index);
        }
        std.mem.sort(usize, self.public_input_order.items, self.inputs.items, struct {
            fn lessThan(all_inputs: []const ModuleInput, a_index: usize, b_index: usize) bool {
                const a = all_inputs[a_index];
                const b = all_inputs[b_index];
                const owner_order = std.mem.order(u8, &a.artifact.key.bytes, &b.artifact.key.bytes);
                if (owner_order != .eq) return owner_order == .lt;
                return a_index < b_index;
            }
        }.lessThan);
    }

    /// A public alias that applies a nominal type with no public name of its
    /// own to exactly the alias's parameters makes the alias that nominal's
    /// public name: users reach the nominal's methods and associated items
    /// through the alias. Each such nominal becomes a public namespace whose
    /// items land in the alias's module under the alias's path, so the
    /// nominal and its associated items are extracted as if declared there.
    ///
    /// Adopted namespaces can rename further nominals, so this runs in rounds.
    /// A nominal named by several aliases takes the name from the earliest
    /// round, and within a round the lexicographically smallest path.
    fn adoptRenamedNominals(self: *Extractor, api_input_count: usize) ExtractError!void {
        var renames = std.AutoArrayHashMapUnmanaged(NominalDecl, Rename).empty;
        defer renames.deinit(self.gpa);

        var round_start: usize = 0;
        var round_end = api_input_count;
        while (round_start < round_end) {
            renames.clearRetainingCapacity();
            for (round_start..round_end) |input_index| {
                try self.collectRenames(input_index, &renames);
            }
            for (renames.values()) |rename| {
                const artifact = rename.artifact orelse {
                    self.current_item = rename.path;
                    return self.fail(.unpublished_public_type, "renamed nominal type's declaring module has no checked artifact");
                };
                std.debug.assert(std.mem.eql(u8, &artifact.key.bytes, &rename.nominal.owner_module.bytes));
                try self.renaming_aliases.put(self.gpa, rename.alias, {});
                try self.inputs.append(self.gpa, .{
                    .exposed_name = rename.path,
                    .module_env = artifact.moduleEnvConst(),
                    .artifact = artifact,
                    .public_type_decl = @fromBackingInt(@intCast(rename.nominal.source_decl)),
                });
                try self.input_modules.append(self.gpa, self.input_modules.items[rename.alias.input]);
            }
            try self.sortPublicInputs();
            round_start = round_end;
            round_end = self.inputs.items.len;
        }
    }

    fn collectRenames(
        self: *Extractor,
        input_index: usize,
        renames: *std.AutoArrayHashMapUnmanaged(NominalDecl, Rename),
    ) ExtractError!void {
        const input = self.inputs.items[input_index];
        const module_env = input.module_env;
        const view = input.artifact.typesView();
        const names = &input.artifact.canonical_names;
        self.current_input = input_index;
        self.current_module = input.exposed_name;

        var exposed_names = try exposedNameSet(self.gpa, input);
        defer exposed_names.deinit(self.gpa);

        const stmts_slice = module_env.store.sliceStatements(module_env.all_statements);
        for (stmts_slice) |stmt_idx| {
            const stmt = module_env.store.statementAs(stmt_idx, .s_alias_decl) orelse continue;
            const header = module_env.store.getTypeHeader(stmt.header);
            const name = module_env.getIdentText(header.relative_name);
            if (!inputIncludesName(input, &exposed_names, module_env.module_kind, name)) continue;

            const path = try publicItemPath(self.api.allocator(), input, name);
            self.current_item = path;
            const key = try canonical_type_keys.fromVar(
                self.gpa,
                &module_env.types,
                module_env,
                ModuleEnv.varFrom(stmt_idx),
            );
            const root = (try view.rootForKey(key)) orelse
                return self.fail(.unpublished_public_type, "exposed type declaration has no published checked root");
            const payload = view.payload(root);
            if (payload != .alias) continue;
            const alias = payload.alias;
            const nominal = self.unnamedNominalBehind(&view, names, alias.backing) orelse continue;
            if (!std.mem.eql(CheckedTypeId, nominal.args, alias.args)) continue;

            const gop = try renames.getOrPut(self.gpa, .{
                .owner_module = nominal.owner_module.bytes,
                .source_decl = nominal.source_decl,
            });
            if (gop.found_existing and std.mem.order(u8, gop.value_ptr.path, path) != .gt) continue;
            const origin_hash = names.moduleIdentityBytes(nominal.origin_module);
            gop.value_ptr.* = .{
                .nominal = nominal,
                .artifact = self.origins.identity_map.get(origin_hash.*).?.artifact,
                .alias = .{ .input = input_index, .statement = stmt_idx },
                .path = path,
            };
        }
    }

    /// The nominal type of this package that a checked type names once
    /// private aliases are seen through, if no public namespace names it.
    fn unnamedNominalBehind(
        self: *Extractor,
        view: *const CheckedTypeStoreView,
        names: *const check.CanonicalNames.CanonicalNameStore,
        id: CheckedTypeId,
    ) ?CheckedArtifact.CheckedNominalType {
        var current = id;
        while (true) {
            switch (view.payload(current)) {
                .alias => |alias| {
                    if (alias.builtin_origin or !self.isSelfOrigin(names, alias.origin_module)) return null;
                    if (self.publicOwner(alias.owner_module.*, alias.source_decl) != null) return null;
                    current = alias.backing;
                },
                .nominal => |nominal| {
                    if (nominal.builtin != null or !self.isSelfOrigin(names, nominal.origin_module)) return null;
                    if (self.publicOwner(nominal.owner_module.*, nominal.source_decl) != null) return null;
                    return nominal;
                },
                .pending,
                .field_kind,
                .err,
                .flex,
                .rigid,
                .record,
                .tuple,
                .function,
                .empty_record,
                .tag_union,
                .empty_tag_union,
                => return null,
            }
        }
    }

    fn isSelfOrigin(
        self: *const Extractor,
        names: *const check.CanonicalNames.CanonicalNameStore,
        origin_module: check.CanonicalNames.ModuleIdentityId,
    ) bool {
        const origin = self.origins.identity_map.get(names.moduleIdentityBytes(origin_module).*) orelse return false;
        return origin.kind == .self;
    }

    fn fail(self: *Extractor, kind: Failure.Kind, detail: []const u8) ExtractError {
        // The failure outlives the PackageApi arena (which errdefer-frees on
        // this same error), so its strings must be owned copies.
        self.failure.* = .{
            .kind = kind,
            .module_name = try self.gpa.dupe(u8, self.current_module),
            .item_path = try self.gpa.dupe(u8, self.current_item),
            .detail = try self.gpa.dupe(u8, detail),
        };
        return error.ExtractFailed;
    }

    fn extractModule(self: *Extractor, input_index: usize, module_index: usize) ExtractError!void {
        const input = self.inputs.items[input_index];
        const module_env = input.module_env;
        self.current_module = self.api.modules.items[module_index].name;
        self.current_item = "";

        const view = input.artifact.typesView();
        const names = &input.artifact.canonical_names;

        var exposed_names = try exposedNameSet(self.gpa, input);
        defer exposed_names.deinit(self.gpa);

        var seen_paths = std.StringHashMapUnmanaged(void).empty;
        defer seen_paths.deinit(self.gpa);

        // Type declaration statements (nominal and alias, including nested
        // associated types—their names are already dotted).
        const stmts_slice = module_env.store.sliceStatements(module_env.all_statements);
        for (stmts_slice) |stmt_idx| {
            const stmt = module_env.store.getStatement(stmt_idx);
            const header_idx = if (stmt == .s_alias_decl)
                stmt.s_alias_decl.header
            else if (stmt == .s_nominal_decl)
                stmt.s_nominal_decl.header
            else
                continue;
            if (self.renaming_aliases.contains(.{ .input = input_index, .statement = stmt_idx })) continue;
            const header = module_env.store.getTypeHeader(header_idx);
            const name = module_env.getIdentText(header.relative_name);
            if (!inputIncludesName(input, &exposed_names, module_env.module_kind, name)) continue;

            const path = try publicItemPath(self.api.allocator(), input, name);
            self.current_item = path;
            const gop = try seen_paths.getOrPut(self.gpa, path);
            if (gop.found_existing) continue;

            const decl_var = ModuleEnv.varFrom(stmt_idx);
            const key = try canonical_type_keys.fromVar(
                self.gpa,
                &module_env.types,
                module_env,
                decl_var,
            );
            const root = (try view.rootForKey(key)) orelse
                return self.fail(.unpublished_public_type, "exposed type declaration has no published checked root");

            const non_exhaustive = stmt == .s_nominal_decl and stmt.s_nominal_decl.is_non_exhaustive;
            const kind = try self.itemKindForTypeDecl(&view, names, root, non_exhaustive);
            try self.api.addItem(module_index, .{ .path = path, .kind = kind });
        }

        // Top-level value defs (values, associated methods, and associated
        // constants—associated names are already dotted).
        const defs_slice = module_env.store.sliceDefs(module_env.all_defs);
        for (defs_slice) |def_idx| {
            const def = module_env.store.getDef(def_idx);
            const pattern = module_env.store.patternAs(def.pattern, .assign);
            // Type declarations reach defs through nominal patterns; the
            // statement walk above already covered them.
            if (pattern == null) continue;
            const ident = pattern.?.ident;
            const name = module_env.getIdentText(ident);
            if (!inputIncludesValue(input, &exposed_names, def_idx, name)) continue;

            const path = try publicValuePath(self.api.allocator(), input, name);
            self.current_item = path;
            const gop = try seen_paths.getOrPut(self.gpa, path);
            if (gop.found_existing) continue;

            if (module_env.store.exprAs(def.expr, .e_derived_method)) |derived| {
                const needs = try self.derivedNeeds(input, def_idx, derived.owner);
                try self.api.addItem(module_index, .{ .path = path, .kind = .{ .derived = needs } });
                continue;
            }

            const root = view.sourceTypeRoot(ModuleEnv.varFrom(def_idx)) orelse
                return self.fail(.unpublished_public_type, "public value has no published checked type");

            var memo = ConvertMemo.empty;
            defer memo.deinit(self.gpa);
            const ty = try self.convertType(&view, names, root, &memo);
            try self.api.addItem(module_index, .{ .path = path, .kind = .{ .value = ty } });
        }
    }

    /// What the compiler-derived method `def_idx` of the type `owner` needs, as
    /// checking recorded it (design.md "Derived Method Needs").
    fn derivedNeeds(
        self: *Extractor,
        input: ModuleInput,
        def_idx: can.CIR.Def.Idx,
        owner: can.CIR.Statement.Idx,
    ) ExtractError!PackageApi.Derived {
        const module_env = input.module_env;
        const view = input.artifact.typesView();
        const names = &input.artifact.canonical_names;
        const entry = module_env.derivedMethodNeeds(def_idx) orelse
            return self.fail(.unpublished_public_type, "derived method has no published needs");
        if (!entry.isAvailable()) return .unavailable;

        const owner_root = view.sourceTypeRoot(ModuleEnv.varFrom(owner)) orelse
            return self.fail(.unpublished_public_type, "type with a derived method has no published checked type");
        const owner_payload = view.payload(owner_root);
        if (owner_payload != .nominal) {
            return self.fail(.unpublished_public_type, "type with a derived method is not a nominal type");
        }
        const formals = owner_payload.nominal.args;
        const root = view.sourceTypeRoot(entry.rootVar()) orelse
            return self.fail(.unpublished_public_type, "derived method's needs have no published checked type");
        const root_payload = view.payload(root);
        if (root_payload != .function) {
            return self.fail(.unpublished_public_type, "derived method's needs are not published as a function type");
        }

        std.debug.assert(!self.converting_needs);
        self.converting_needs = true;
        defer self.converting_needs = false;
        const alloc = self.api.allocator();
        const parameters = root_payload.function.args[0..entry.parameters_len];
        var types = root_payload.function.args[entry.parameters_len..];
        var memo = ConvertMemo.empty;
        defer memo.deinit(self.gpa);
        var needs = std.ArrayListUnmanaged(PackageApi.Need).empty;
        var payloads = std.ArrayListUnmanaged(PackageApi.TypeText).empty;

        // The variables a caller chooses are numbered by position. One that is
        // no variable, or is an earlier one, is fixed by the derivation.
        const FixedParameter = struct { variable: PackageApi.TypeId, required: PackageApi.TypeId };
        var fixed = std.ArrayListUnmanaged(FixedParameter).empty;
        for (parameters, 0..) |parameter, index| {
            const variable: PackageApi.Variable = .{
                .index = @intCast(index),
                .display_name = try self.parameterName(&view, formals, index),
            };
            const seen = memo.contains(parameter);
            const id = try self.convertType(&view, names, parameter, &memo);
            const ty = self.api.getType(id);
            if (!seen and ty.* == .variable) {
                ty.* = .{ .variable = variable };
            } else {
                try fixed.append(alloc, .{ .variable = try self.api.addType(.{ .variable = variable }), .required = id });
            }
        }
        for (fixed.items) |parameter| {
            const variable = try self.api.describeTypes(&.{parameter.variable});
            const required = try self.api.describeTypes(&.{parameter.required});
            try needs.append(alloc, .{
                .method = try std.fmt.allocPrint(alloc, "is {s}", .{variable.canonical}),
                .signature = required.canonical,
                .rendered = try std.fmt.allocPrint(alloc, "{s} is {s}", .{ variable.rendered, required.rendered }),
            });
        }

        for (module_env.derivedMethodNeedItems(entry)) |need| {
            const subject = try self.api.describeTypes(&.{try self.convertType(&view, names, types[0], &memo)});
            types = types[1..];
            const callable: ?PackageApi.TypeText = if (need.kind().hasCallable()) callable: {
                const id = try self.convertType(&view, names, types[0], &memo);
                types = types[1..];
                break :callable try self.api.describeTypes(&.{id});
            } else null;
            const role = switch (need.kind()) {
                .method, .format => "",
                .dict_key => "Dict key ",
                .payload => {
                    try payloads.append(alloc, subject);
                    continue;
                },
                .payload_row => {
                    try payloads.append(alloc, .{
                        .canonical = try std.fmt.allocPrint(alloc, "(row {s})", .{subject.canonical}),
                        .rendered = try std.fmt.allocPrint(alloc, "..{s}", .{subject.rendered}),
                    });
                    continue;
                },
            };
            const method = module_env.getIdentText(need.method());
            const name = try std.fmt.allocPrint(alloc, "{s}{s}.{s}", .{ role, subject.rendered, method });
            try needs.append(alloc, .{
                .method = try std.fmt.allocPrint(alloc, "{s}{s} {s}", .{ role, subject.canonical, method }),
                .signature = if (callable) |text| text.canonical else null,
                .rendered = if (callable) |text| try std.fmt.allocPrint(alloc, "{s} : {s}", .{ name, text.rendered }) else name,
            });
        }
        std.debug.assert(types.len == 0);

        // The order and repetition of the needs follow the backing's own
        // order, which no caller can see, so neither is kept.
        if (payloads.items.len > 0) {
            std.debug.assert(needs.items.len == 0);
            std.mem.sort(PackageApi.TypeText, payloads.items, {}, PackageApi.TypeText.lessThan);
            return .{ .payloads = payloads.items };
        }
        std.mem.sort(PackageApi.Need, needs.items, {}, PackageApi.Need.lessThan);
        var kept: usize = 0;
        for (needs.items) |need| {
            // Of one method's needs, those that state its type sort first and
            // state all that one without a type does.
            const repeats = kept > 0 and std.mem.eql(u8, needs.items[kept - 1].method, need.method) and
                (need.signature == null or std.mem.eql(u8, needs.items[kept - 1].signature.?, need.signature.?));
            if (repeats) continue;
            needs.items[kept] = need;
            kept += 1;
        }
        return .{ .needs = needs.items[0..kept] };
    }

    /// The name shown for a derived method's parameter `index`: its type's
    /// declared parameters come first, then a codec's own three.
    fn parameterName(
        self: *Extractor,
        view: *const CheckedTypeStoreView,
        formals: []const CheckedTypeId,
        index: usize,
    ) ExtractError!?[]const u8 {
        if (index >= formals.len) {
            return ([_][]const u8{ "encoding", "state", "err" })[index - formals.len];
        }
        return switch (view.payload(formals[index])) {
            .flex, .rigid => |variable| if (variable.name) |name| try self.api.allocator().dupe(u8, name) else null,
            .pending, .field_kind, .err, .alias, .nominal, .record, .tuple, .function, .empty_record, .tag_union, .empty_tag_union => self.fail(.unpublished_public_type, "type parameter is not published as a type variable"),
        };
    }

    /// Build the item kind for an exposed type declaration from its published
    /// checked root, which must be an alias or nominal payload.
    /// `non_exhaustive` is whether the declaration's tag list ends with `..`.
    fn itemKindForTypeDecl(
        self: *Extractor,
        view: *const CheckedTypeStoreView,
        names: *const check.CanonicalNames.CanonicalNameStore,
        root: CheckedTypeId,
        non_exhaustive: bool,
    ) ExtractError!PackageApi.Item.Kind {
        var memo = ConvertMemo.empty;
        defer memo.deinit(self.gpa);

        const payload = view.payload(root);
        if (payload == .alias) {
            const alias = payload.alias;
            const formals = try self.convertFormals(view, names, alias.args, &memo);
            return .{ .alias = .{
                .formals = formals,
                .target = try self.convertType(view, names, alias.backing, &memo),
            } };
        }
        if (payload != .nominal) {
            return self.fail(.unpublished_public_type, "exposed type declaration root is not an alias or nominal type");
        }
        const nominal = payload.nominal;
        const backing = if (nominal.is_opaque)
            null
        else
            view.nominalBackingTemplateForPayload(nominal) orelse
                return self.fail(.unpublished_public_type, "transparent exposed nominal type has no published declaration backing");
        // A transparent backing names its declaration's formals; an opaque
        // type has no published backing, so its own arguments stand in.
        const formal_args = if (nominal.is_opaque)
            nominal.args
        else
            (view.nominalDeclarationForPayload(nominal) orelse
                return self.fail(.unpublished_public_type, "transparent exposed nominal type has no published declaration")).declaredFormalArgs(view);
        const formals = try self.convertFormals(view, names, formal_args, &memo);
        return .{ .nominal = .{
            .formals = formals,
            .is_opaque = nominal.is_opaque,
            .non_exhaustive = non_exhaustive and !nominal.is_opaque,
            .backing = if (backing) |backing_ty|
                try self.convertType(view, names, backing_ty, &memo)
            else
                null,
        } };
    }

    const ConvertMemo = collections.DenseMapUnmanaged(CheckedTypeId, PackageApi.TypeId);

    /// Convert a declaration's type parameters, in header order, through the
    /// item's memo, so its body refers to the same variables.
    fn convertFormals(
        self: *Extractor,
        view: *const CheckedTypeStoreView,
        names: *const check.CanonicalNames.CanonicalNameStore,
        args: []const CheckedTypeId,
        memo: *ConvertMemo,
    ) ExtractError![]const PackageApi.TypeId {
        const formals = try self.api.allocator().alloc(PackageApi.TypeId, args.len);
        for (args, formals) |arg, *formal| formal.* = try self.convertType(view, names, arg, memo);
        return formals;
    }

    /// Convert a checked type into the PackageApi arena. The memo is
    /// per-item: variable nodes must not be shared across items, because
    /// normalization assigns per-item binding positions.
    fn convertType(
        self: *Extractor,
        view: *const CheckedTypeStoreView,
        names: *const check.CanonicalNames.CanonicalNameStore,
        id: CheckedTypeId,
        memo: *ConvertMemo,
    ) ExtractError!PackageApi.TypeId {
        if (memo.get(id)) |existing| return existing;
        const alloc = self.api.allocator();

        switch (view.payload(id)) {
            .pending => return self.fail(.unpublished_public_type, "public type contains an unresolved (pending) checked type"),
            .field_kind, .err => return self.fail(.unpublished_public_type, "public type contains an erroneous checked type"),
            .flex, .rigid => |variable| {
                // Insert the memo entry before converting constraints so a
                // constraint signature that mentions its own variable
                // terminates.
                const display_name = if (variable.name) |name| try alloc.dupe(u8, name) else null;
                const api_id = if (self.converting_needs)
                    try self.addBackingVariable(display_name)
                else
                    try self.api.addType(.{ .variable = .{ .display_name = display_name } });
                try memo.put(self.gpa, id, api_id);
                const constraints = try alloc.alloc(PackageApi.Constraint, variable.constraints.len());
                for (0..variable.constraints.len()) |i| {
                    const constraint = variable.constraints.get(i);
                    constraints[i] = .{
                        .method = try alloc.dupe(u8, names.methodNameText(constraint.fn_name)),
                        .fn_ty = try self.convertType(view, names, constraint.fn_ty, memo),
                    };
                }
                self.api.getType(api_id).variable.constraints = constraints;
                return api_id;
            },
            .alias => |alias| {
                if (self.converting_needs) {
                    const target = try self.convertType(view, names, alias.backing, memo);
                    try memo.put(self.gpa, id, target);
                    return target;
                }
                const api_id = try self.convertNamedType(
                    view,
                    names,
                    alias.origin_module,
                    alias.owner_module.*,
                    alias.source_decl,
                    names.typeNameText(alias.name),
                    alias.builtin_origin,
                    alias.args,
                    alias.backing,
                    memo,
                );
                try memo.put(self.gpa, id, api_id);
                return api_id;
            },
            .nominal => |nominal| {
                const api_id = try self.convertNamedType(
                    view,
                    names,
                    nominal.origin_module,
                    nominal.owner_module.*,
                    nominal.source_decl,
                    names.typeNameText(nominal.name),
                    nominal.builtin != null,
                    nominal.args,
                    null,
                    memo,
                );
                try memo.put(self.gpa, id, api_id);
                return api_id;
            },
            .record => |record| {
                const fields = try alloc.alloc(PackageApi.Field, record.fields.len());
                for (0..record.fields.len()) |i| {
                    const field = record.fields.get(i);
                    fields[i] = .{
                        .name = try alloc.dupe(u8, names.recordFieldLabelText(field.name)),
                        .ty = try self.convertType(view, names, field.ty, memo),
                        .kind = try self.convertFieldKind(view, names, field.kind, memo),
                    };
                }
                const ext = try self.convertExt(view, names, record.ext, .empty_record, memo);
                const api_id = try self.api.addType(.{ .record = .{ .fields = fields, .ext = ext } });
                try memo.put(self.gpa, id, api_id);
                return api_id;
            },
            .tuple => |elems| {
                const api_elems = try alloc.alloc(PackageApi.TypeId, elems.len);
                for (elems, 0..) |elem, i| {
                    api_elems[i] = try self.convertType(view, names, elem, memo);
                }
                const api_id = try self.api.addType(.{ .tuple = api_elems });
                try memo.put(self.gpa, id, api_id);
                return api_id;
            },
            .function => |function| {
                const args = try alloc.alloc(PackageApi.TypeId, function.args.len);
                for (function.args, 0..) |arg, i| {
                    args[i] = try self.convertType(view, names, arg, memo);
                }
                const ret = try self.convertType(view, names, function.ret, memo);
                const api_id = try self.api.addType(.{ .function = .{
                    .effectful = CheckedArtifact.finalizedFunctionKind(function.kind) == .effectful,
                    .args = args,
                    .ret = ret,
                } });
                try memo.put(self.gpa, id, api_id);
                return api_id;
            },
            .tag_union => |tag_union| {
                const tags = try alloc.alloc(PackageApi.Tag, tag_union.tags.len());
                for (0..tag_union.tags.len()) |i| {
                    const tag = tag_union.tags.get(i);
                    const tag_args = tag.args;
                    const api_args = try alloc.alloc(PackageApi.TypeId, tag_args.len);
                    for (tag_args, 0..) |arg, j| {
                        api_args[j] = try self.convertType(view, names, arg, memo);
                    }
                    tags[i] = .{
                        .name = try alloc.dupe(u8, names.tagLabelText(tag.name)),
                        .args = api_args,
                    };
                }
                const ext = try self.convertExt(view, names, tag_union.ext, .empty_tag_union, memo);
                const api_id = try self.api.addType(.{ .tag_union = .{ .tags = tags, .ext = ext } });
                try memo.put(self.gpa, id, api_id);
                return api_id;
            },
            .empty_record => {
                const api_id = try self.api.addType(.empty_record);
                try memo.put(self.gpa, id, api_id);
                return api_id;
            },
            .empty_tag_union => {
                const api_id = try self.api.addType(.empty_tag_union);
                try memo.put(self.gpa, id, api_id);
                return api_id;
            },
        }
    }

    /// Add a variable for a type no caller chooses.
    fn addBackingVariable(self: *Extractor, display_name: ?[]const u8) Allocator.Error!PackageApi.TypeId {
        return try self.api.addType(.{ .variable = .{
            .index = PackageApi.first_backing_variable + @as(u32, @intCast(self.api.types.items.len)),
            .display_name = display_name,
        } });
    }

    fn convertFieldKind(
        self: *Extractor,
        view: *const CheckedTypeStoreView,
        names: *const check.CanonicalNames.CanonicalNameStore,
        kind: CheckedArtifact.CheckedFieldKind,
        memo: *ConvertMemo,
    ) ExtractError!PackageApi.Field.Kind {
        return switch (kind.tag) {
            .required => .required,
            .optional => .optional,
            // Only a public field's default is part of what consumers see.
            .defaulted => .{ .defaulted = if (self.converting_needs) "" else try self.defaultLiteralSource(names, kind) },
            .undetermined => blk: {
                const checked_var = kind.undeterminedVariable() orelse
                    return self.fail(.unpublished_public_type, "generalized record field kind has no published presence variable");
                const api_var = try self.convertType(view, names, checked_var, memo);
                if (self.api.getType(api_var).* != .variable) {
                    return self.fail(.unpublished_public_type, "generalized record field kind does not reference a checked variable");
                }
                break :blk .{ .undetermined = api_var };
            },
            .err => return self.fail(.unpublished_public_type, "record field presence failed type checking"),
        };
    }

    /// Translate a compiler-local default identity into deterministic Roc
    /// source emitted from the declaring module's canonical IR. This keeps
    /// PackageApi independent of content hashes and source-node indices: an
    /// unrelated edit in the declaring module does not change the public API,
    /// while a changed literal does.
    fn defaultLiteralSource(
        self: *Extractor,
        names: *const check.CanonicalNames.CanonicalNameStore,
        kind: CheckedArtifact.CheckedFieldKind,
    ) ExtractError![]const u8 {
        const default = kind.defaultIdentity() orelse
            return self.fail(.unpublished_public_type, "defaulted record field has no default identity");
        const origin_id = default.origin() orelse
            return self.fail(.unpublished_public_type, "defaulted record field has no declaring module identity");
        const origin_hash = names.moduleIdentityBytes(origin_id);
        const origin = self.origins.identity_map.get(origin_hash.*) orelse {
            const origin_hex = std.fmt.bytesToHex(origin_hash.*, .lower);
            const detail = try std.fmt.allocPrint(self.gpa, "0x{s}", .{origin_hex[0..]});
            defer self.gpa.free(detail);
            return self.fail(.unknown_origin_module, detail);
        };
        const artifact = origin.artifact orelse
            return self.fail(.unpublished_public_type, "default literal's declaring module has no checked artifact");
        const module_env = artifact.moduleEnvConst();
        if (default.expr_node >= module_env.store.nodes.len()) {
            return self.fail(.unpublished_public_type, "default literal's source node is outside its declaring module");
        }

        var emitter = can.RocEmitter.init(self.gpa, module_env);
        defer emitter.deinit();
        emitter.emitExprWithLexicographicRecords(@fromBackingInt(@intCast(default.expr_node))) catch |err| switch (err) {
            error.OutOfMemory => return error.OutOfMemory,
            error.NoSpaceLeft => return self.fail(.unpublished_public_type, "default literal could not be rendered canonically"),
        };
        return try self.api.allocator().dupe(u8, emitter.getOutput());
    }

    /// A row extension that is the matching empty row means "closed" and is
    /// modeled as null; anything else (a variable, a chained row) is kept.
    fn convertExt(
        self: *Extractor,
        view: *const CheckedTypeStoreView,
        names: *const check.CanonicalNames.CanonicalNameStore,
        ext: CheckedTypeId,
        closed_tag: std.meta.Tag(CheckedArtifact.CheckedTypePayload),
        memo: *ConvertMemo,
    ) ExtractError!?PackageApi.TypeId {
        if (view.payload(ext) == closed_tag) return null;
        return try self.convertType(view, names, ext, memo);
    }

    /// Public aliases retain their named API identity. A private alias from
    /// this package contributes only its already-instantiated checked backing.
    /// Nominals and dependency identities retain the named-reference contract.
    fn convertNamedType(
        self: *Extractor,
        view: *const CheckedTypeStoreView,
        names: *const check.CanonicalNames.CanonicalNameStore,
        origin_module: check.CanonicalNames.ModuleIdentityId,
        owner_module: CheckedArtifact.ModuleId,
        source_decl: ?u32,
        type_name: []const u8,
        is_builtin: bool,
        args: []const CheckedTypeId,
        alias_backing: ?CheckedTypeId,
        memo: *ConvertMemo,
    ) ExtractError!PackageApi.TypeId {
        const alloc = self.api.allocator();

        var path_module: []const u8 = "Builtin";
        const origin_hash = names.moduleIdentityBytes(origin_module);
        const origin: PackageApi.TypeOrigin = if (is_builtin)
            .builtin
        else if (self.origins.identity_map.get(origin_hash.*)) |resolved| origin_blk: {
            path_module = resolved.module_name;
            break :origin_blk switch (resolved.kind) {
                .self => .self,
                .builtin => .builtin,
                .external => |external| .{ .external = .{
                    .url_id = try alloc.dupe(u8, external.url_id),
                    .major = external.major,
                    .minor = external.minor,
                } },
                // A path dependency's source is part of the package, so what
                // a derived method reaches in one is this package's own.
                .unstable => |spec| if (self.converting_needs)
                    .self
                else
                    return self.fail(.unstable_dependency_in_public_api, spec),
            };
        } else {
            const origin_hex = std.fmt.bytesToHex(origin_hash.*, .lower);
            const detail = try std.fmt.allocPrint(self.gpa, "0x{s}", .{origin_hex[0..]});
            defer self.gpa.free(detail);
            return self.fail(.unknown_origin_module, detail);
        };

        if (origin == .self and alias_backing != null and source_decl == null) {
            return self.fail(.unpublished_public_type, "alias has no checked source declaration");
        }
        const projected_path = try self.publicReferencePath(owner_module, source_decl);
        if (origin == .self and projected_path == null) {
            if (alias_backing) |backing| return self.convertType(view, names, backing, memo);
        }
        const path = if (projected_path) |public_path|
            public_path
        else
            try qualifiedPath(alloc, origin, path_module, type_name);
        if (origin == .self and !self.converting_needs) {
            try self.self_refs.put(self.api.allocator(), path, {});
        }

        const api_args = try alloc.alloc(PackageApi.TypeId, args.len);
        for (args, 0..) |arg, i| {
            api_args[i] = try self.convertType(view, names, arg, memo);
        }

        return try self.api.addType(.{ .named = .{
            .origin = origin,
            .path = path,
            .args = api_args,
        } });
    }

    fn publicReferencePath(
        self: *Extractor,
        owner_module: CheckedArtifact.ModuleId,
        source_decl: ?u32,
    ) Allocator.Error!?[]const u8 {
        const input = self.publicOwner(owner_module, source_decl) orelse return null;
        const statement: can.CIR.Statement.Idx = @fromBackingInt(@intCast(source_decl.?));
        const source_name = typeDeclName(input.module_env, statement) orelse return null;
        return try publicItemPath(self.api.allocator(), input, source_name);
    }

    /// The public namespace that names a type declaration, if any.
    fn publicOwner(
        self: *const Extractor,
        owner_module: CheckedArtifact.ModuleId,
        source_decl: ?u32,
    ) ?ModuleInput {
        const raw_statement = source_decl orelse return null;
        const statement: can.CIR.Statement.Idx = @fromBackingInt(@intCast(raw_statement));

        const current = self.inputs.items[self.current_input];
        if (publicInputOwnsType(current, owner_module, statement)) return current;

        var selected: ?ModuleInput = null;
        var selected_root_len: usize = 0;
        var low: usize = 0;
        var high = self.public_input_order.items.len;
        while (low < high) {
            const mid = low + (high - low) / 2;
            const input = self.inputs.items[self.public_input_order.items[mid]];
            if (std.mem.order(u8, &input.artifact.key.bytes, &owner_module.bytes) == .lt)
                low = mid + 1
            else
                high = mid;
        }
        for (self.public_input_order.items[low..]) |input_index| {
            const input = self.inputs.items[input_index];
            if (!std.mem.eql(u8, &input.artifact.key.bytes, &owner_module.bytes)) break;
            if (!publicInputOwnsType(input, owner_module, statement)) continue;
            const root_len = if (input.public_type_decl) |root_statement|
                publicTypeDeclName(input, root_statement).len
            else
                0;
            // The nearest public root owns the reference. Equal roots retain
            // the package header order encoded by the input array.
            if (selected == null or root_len > selected_root_len) {
                selected = input;
                selected_root_len = root_len;
            }
        }
        return selected;
    }

    /// Every `.self` named reference in a public signature must resolve to an
    /// extracted public item; otherwise the API exposes a private type.
    fn checkSelfReferenceClosure(self: *Extractor) ExtractError!void {
        var item_paths = std.StringHashMapUnmanaged(void).empty;
        defer item_paths.deinit(self.gpa);
        for (self.api.modules.items) |module| {
            for (module.items.items) |item| {
                try item_paths.put(self.gpa, item.path, {});
            }
        }

        for (self.self_refs.keys()) |ref_path| {
            if (!item_paths.contains(ref_path)) {
                self.current_module = "";
                self.current_item = "";
                return self.fail(.private_type_in_public_api, ref_path);
            }
        }
    }
};

fn typeDeclName(module_env: *const ModuleEnv, statement_idx: can.CIR.Statement.Idx) ?[]const u8 {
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

fn publicTypeDeclName(input: ModuleInput, root_statement: can.CIR.Statement.Idx) []const u8 {
    return typeDeclName(input.module_env, root_statement) orelse
        base.invariant("bump invariant violated: public namespace '{s}' has a public_type_decl that is not a type declaration", .{input.exposed_name});
}

fn publicInputOwnsType(
    input: ModuleInput,
    owner_module: CheckedArtifact.ModuleId,
    statement: can.CIR.Statement.Idx,
) bool {
    if (!std.mem.eql(u8, &input.artifact.key.bytes, &owner_module.bytes)) return false;
    const type_name = typeDeclName(input.module_env, statement) orelse return false;
    if (input.exposed_names) |exposed_names| {
        const root_name = exposedRootName(type_name);
        for (exposed_names) |name| {
            if (std.mem.eql(u8, root_name, name)) return true;
        }
        return false;
    }
    if (input.public_type_decl) |root_statement| {
        const root_name = typeDeclName(input.module_env, root_statement) orelse return false;
        return nameIsPublic(type_name, root_name);
    }
    return input.module_env.module_kind != .type_module or nameIsPublic(type_name, input.exposed_name);
}

fn publicItemPath(alloc: Allocator, input: ModuleInput, source_name: []const u8) Allocator.Error![]const u8 {
    const root_statement = input.public_type_decl orelse return try alloc.dupe(u8, source_name);
    const root_name = publicTypeDeclName(input, root_statement);
    std.debug.assert(nameIsPublic(source_name, root_name));
    return if (source_name.len == root_name.len)
        try alloc.dupe(u8, input.exposed_name)
    else
        try std.fmt.allocPrint(alloc, "{s}{s}", .{ input.exposed_name, source_name[root_name.len..] });
}

/// In a type module, only the type matching the module name and its
/// associated items (dotted names under it) are public. Platform roots
/// instead supply their exact source-declared public names.
fn exposedNameSet(gpa: Allocator, input: ModuleInput) Allocator.Error!std.StringHashMapUnmanaged(void) {
    var exposed_names: std.StringHashMapUnmanaged(void) = .empty;
    if (input.exposed_names) |names_to_expose| {
        try exposed_names.ensureTotalCapacity(gpa, @intCast(names_to_expose.len));
        for (names_to_expose) |name| exposed_names.putAssumeCapacity(name, {});
    }
    return exposed_names;
}

fn inputIncludesName(
    input: ModuleInput,
    exposed_names: *const std.StringHashMapUnmanaged(void),
    module_kind: can.ModuleEnv.ModuleKind,
    name: []const u8,
) bool {
    if (input.exposed_names != null) {
        return exposed_names.contains(exposedRootName(name));
    }
    if (input.public_type_decl) |root_statement| {
        const root_name = typeDeclName(input.module_env, root_statement) orelse return false;
        return nameIsPublic(name, root_name);
    }
    return module_kind != .type_module or nameIsPublic(name, input.exposed_name);
}

/// The type declaration whose namespace `input` presents, if it presents
/// one type's: its exact public type, or a type module's main type.
fn namespaceRootDecl(input: ModuleInput) ?can.CIR.Statement.Idx {
    if (input.public_type_decl) |root_statement| return root_statement;
    const module_env = input.module_env;
    return switch (module_env.module_kind) {
        .type_module => |main_type_ident| blk: {
            const node_idx = module_env.getExposedTypeNodeIndexById(main_type_ident) orelse
                base.invariant("bump invariant violated: type module '{s}' does not expose its main type", .{module_env.module_name});
            break :blk @as(can.CIR.Statement.Idx, @fromBackingInt(@intCast(node_idx)));
        },
        .default_app, .app, .package, .platform, .hosted, .module, .malformed => null,
    };
}

/// Whether the value `def_idx`, named `name`, belongs to `input`'s
/// namespace. A value a type owns is declared inside that type's
/// declaration, so the declaration's region decides it: the name alone
/// cannot, because a value owned by a type declared beside a type module's
/// main type is named under the module's name too.
fn inputIncludesValue(
    input: ModuleInput,
    exposed_names: *const std.StringHashMapUnmanaged(void),
    def_idx: can.CIR.Def.Idx,
    name: []const u8,
) bool {
    if (input.exposed_names != null) return exposed_names.contains(exposedRootName(name));
    const module_env = input.module_env;
    const root_statement = namespaceRootDecl(input) orelse return true;
    const root_region = module_env.store.getStatementRegion(root_statement);
    const def_region = module_env.store.getNodeRegion(ModuleEnv.nodeIdxFrom(def_idx));
    return def_region.start.offset >= root_region.start.offset and def_region.end.offset <= root_region.end.offset;
}

/// The public path of a value `inputIncludesValue` accepted. The value's
/// source name spells the type that owns it relative to the module, except
/// that a type declared beside a type module's main type is spelled with the
/// module's name first.
fn publicValuePath(alloc: Allocator, input: ModuleInput, source_name: []const u8) Allocator.Error![]const u8 {
    const root_statement = input.public_type_decl orelse return try alloc.dupe(u8, source_name);
    const root_name = publicTypeDeclName(input, root_statement);
    if (nameIsPublic(source_name, root_name)) return try publicItemPath(alloc, input, source_name);
    const module_name = input.module_env.module_name;
    std.debug.assert(nameIsPublic(source_name, module_name) and source_name.len > module_name.len and
        nameIsPublic(source_name[module_name.len + 1 ..], root_name));
    return try std.fmt.allocPrint(alloc, "{s}{s}", .{ input.exposed_name, source_name[module_name.len + 1 + root_name.len ..] });
}

fn exposedRootName(name: []const u8) []const u8 {
    return if (std.mem.findScalar(u8, name, '.')) |dot| name[0..dot] else name;
}

/// A name is public within a type module iff it is the module's type itself
/// or an associated item underneath it ("Color", "Color.hex", never "helper").
fn nameIsPublic(name: []const u8, module_name: []const u8) bool {
    if (std.mem.eql(u8, name, module_name)) return true;
    return std.mem.startsWith(u8, name, module_name) and
        name.len > module_name.len and
        name[module_name.len] == '.';
}

/// The stable qualified path for a named type reference. Type names in CIR
/// are dotted relative to their module's main type, which itself matches the
/// module name—so a name that already starts with the module name is used
/// as-is, and anything else is qualified with its module. Builtin types use
/// their bare name (there is no meaningful "Builtin." namespace for users).
fn qualifiedPath(
    alloc: Allocator,
    origin: PackageApi.TypeOrigin,
    origin_module: []const u8,
    type_name: []const u8,
) Allocator.Error![]const u8 {
    if (origin == .builtin) {
        // Builtin type names may arrive pre-qualified ("Builtin.Str"); users
        // never write that namespace, so drop it (same policy as docs).
        const builtin_prefix = "Builtin.";
        const bare = if (std.mem.startsWith(u8, type_name, builtin_prefix))
            type_name[builtin_prefix.len..]
        else
            type_name;
        return try alloc.dupe(u8, bare);
    }
    if (origin == .self and origin_module.len == 0) return try alloc.dupe(u8, type_name);
    if (nameIsPublic(type_name, origin_module)) return try alloc.dupe(u8, type_name);
    return try std.fmt.allocPrint(alloc, "{s}.{s}", .{ origin_module, type_name });
}

test "nameIsPublic follows the type module visibility rule" {
    try std.testing.expect(nameIsPublic("Color", "Color"));
    try std.testing.expect(nameIsPublic("Color.hex", "Color"));
    try std.testing.expect(nameIsPublic("Color.Nested.deep", "Color"));
    try std.testing.expect(!nameIsPublic("helper", "Color"));
    try std.testing.expect(!nameIsPublic("Colors", "Color"));
    try std.testing.expect(!nameIsPublic("Color2.hex", "Color"));
}

test "a root namespace leaves self type paths unqualified" {
    const path = try qualifiedPath(std.testing.allocator, .self, "", "Blub");
    defer std.testing.allocator.free(path);
    try std.testing.expectEqualStrings("Blub", path);
}
