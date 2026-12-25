//! The names types go by at a place in a document.
//!
//! An annotation the language server writes must name each type the way the
//! source at that place can: under the import's own alias, by the path of a
//! nested declaration, or not at all when no name in scope means that type.
//! The parser's declaration index says which scopes the document has and what
//! each declares, and checked CIR says which declaration each of those is, so
//! a name is offered only after resolving it back to the very declaration it
//! has to mean.

const std = @import("std");
const base = @import("base");
const can = @import("can");
const parse = @import("parse");
const types = @import("types");
const compile = @import("compile");
const module_lookup = @import("module_lookup.zig");
const CirVisitor = @import("cir_visitor.zig").CirVisitor;
const VisitAction = @import("cir_visitor.zig").VisitAction;

const Allocator = std.mem.Allocator;
const CIR = can.CIR;
const ModuleEnv = can.ModuleEnv;
const ImportResolution = can.ImportResolution;
const DeclIndex = parse.DeclIndex;
const Region = base.Region;
const BuildEnv = compile.BuildEnv;

/// Name resolution for the types of one checked document.
pub const TypeNames = struct {
    /// Owns the parsed document and every name handed out.
    arena: std.heap.ArenaAllocator,
    build_env: *BuildEnv,
    env: *ModuleEnv,
    document_path: []const u8,
    ast: *parse.AST,
    /// The declaration index's type declarations by source region, which is
    /// what a declaration in checked CIR shares with its parsed form.
    type_decls: std.AutoHashMapUnmanaged(RegionKey, DeclIndex.DeclIdx) = .empty,
    /// The import statements that import a checked module, by the module.
    imports: std.AutoHashMapUnmanaged(*const ModuleEnv, std.ArrayList(Import)) = .empty,
    /// The import statements that expose each name.
    exposing: std.StringHashMapUnmanaged(std.ArrayList(DeclIndex.DeclIdx)) = .empty,

    const RegionKey = struct {
        start: u32,
        end: u32,

        fn of(region: Region) RegionKey {
            return .{ .start = region.start.offset, .end = region.end.offset };
        }
    };

    /// An import statement and the module it was checked against.
    const Import = struct {
        decl: DeclIndex.DeclIdx,
        statement: CIR.Statement.Idx,
        target: ImportResolution.ResolvedImport.Available,
    };

    /// What a name written at some place denotes.
    const Binder = union(enum) {
        /// A type declared in this document.
        declaration: DeclIndex.DeclIdx,
        /// A name an import statement brings in.
        import: DeclIndex.DeclIdx,
        /// Nothing in the document declares it, which leaves the builtin
        /// types every module can name.
        undeclared,
        /// More than one declaration in the same scope claims it, or its
        /// meaning depends on more than the document.
        ambiguous,
    };

    pub fn create(gpa: Allocator, build_env: *BuildEnv, env: *ModuleEnv, document_path: []const u8) Allocator.Error!*TypeNames {
        const self = try gpa.create(TypeNames);
        errdefer gpa.destroy(self);
        self.* = .{
            .arena = .init(gpa),
            .build_env = build_env,
            .env = env,
            .document_path = undefined,
            .ast = undefined,
        };
        errdefer self.arena.deinit();
        const arena = self.arena.allocator();

        self.document_path = try arena.dupe(u8, document_path);
        const parse_env = try arena.create(ModuleEnv);
        parse_env.* = try ModuleEnv.init(arena, env.common.source);
        self.ast = try parse.file(arena, &parse_env.common);

        var import_decls: std.AutoHashMapUnmanaged(RegionKey, DeclIndex.DeclIdx) = .empty;
        for (self.ast.decl_index.decls.items, 0..) |decl, index| {
            const decl_idx: DeclIndex.DeclIdx = @fromBackingInt(@intCast(index));
            const key = RegionKey.of(self.regionOf(decl.region));
            switch (decl.kind) {
                .type_alias, .nominal, .@"opaque", .where_alias => try self.type_decls.put(arena, key, decl_idx),
                .import => try import_decls.put(arena, key, decl_idx),
                .value, .value_anno, .file_import, .var_decl, .var_anno => {},
            }
        }

        var walk = ImportWalk{ .names = self, .decls = &import_decls };
        var visitor = CirVisitor(ImportWalk).init(&walk, .{ .visit_stmt_pre = ImportWalk.statement });
        for (env.store.sliceDefs(env.all_defs)) |def_idx| {
            visitor.walkExpr(&env.store, env.store.getDef(def_idx).expr);
        }
        visitor.walkModule(&env.store, env.all_statements);
        if (walk.oom) |err| return err;
        return self;
    }

    pub fn destroy(self: *TypeNames, gpa: Allocator) void {
        self.arena.deinit();
        gpa.destroy(self);
    }

    const ImportWalk = struct {
        names: *TypeNames,
        decls: *const std.AutoHashMapUnmanaged(RegionKey, DeclIndex.DeclIdx),
        oom: ?Allocator.Error = null,

        fn statement(self: *ImportWalk, stmt_idx: CIR.Statement.Idx, stmt: CIR.Statement) VisitAction {
            if (stmt != .s_import) return .continue_traversal;
            const region = self.names.env.store.getStatementRegion(stmt_idx);
            const decl_idx = self.decls.get(.of(region)) orelse return .continue_traversal;
            self.names.addImport(decl_idx, stmt_idx, stmt.s_import) catch |err| {
                self.oom = err;
                return .stop;
            };
            return .continue_traversal;
        }
    };

    fn addImport(self: *TypeNames, decl: DeclIndex.DeclIdx, statement: CIR.Statement.Idx, import: @FieldType(CIR.Statement, "s_import")) Allocator.Error!void {
        const arena = self.arena.allocator();
        const store = &self.env.store;
        for (store.sliceExposedItems(import.exposes)) |item_idx| {
            const item = store.getExposedItem(item_idx);
            const entry = try self.exposing.getOrPutValue(arena, self.env.getIdentText(item.alias orelse item.name), .empty);
            try entry.value_ptr.append(arena, decl);
        }
        const import_name = self.env.getIdentText(import.module_name_tok);
        const target = self.build_env.importedTarget(self.document_path, import_name) orelse return;
        const entry = try self.imports.getOrPutValue(arena, target.module_env, .empty);
        try entry.value_ptr.append(arena, .{ .decl = decl, .statement = statement, .target = target });
    }

    /// The names in scope where an annotation is written.
    pub const Place = struct {
        names: *TypeNames,
        offset: u32,

        /// The source an annotation written here is rendered with.
        pub fn annotationSource(self: *Place) types.TypeWriter.AnnotationSource {
            return .{
                .ctx = self,
                .typeName = typeName,
                .quantifies = !self.names.isInsideBlock(self.offset),
            };
        }

        fn typeName(ctx: *anyopaque, decl: types.TypeWriter.TypeDecl) Allocator.Error!?[]const u8 {
            const self: *Place = @ptrCast(@alignCast(ctx));
            return self.names.nameAt(decl, self.offset);
        }
    };

    pub fn at(self: *TypeNames, offset: u32) Place {
        return .{ .names = self, .offset = offset };
    }

    fn regionOf(self: *const TypeNames, region: DeclIndex.TokenRegion) Region {
        return self.ast.tokenizedRegionToRegion(.{ .start = region.start, .end = region.end });
    }

    fn scopeAt(self: *const TypeNames, offset: u32) ?DeclIndex.ScopeIdx {
        // A scope is recorded when it opens, so the last one to open before a
        // place is the innermost around it or is inside a scope that is.
        const scopes = self.ast.decl_index.scopes.items;
        const opened = std.sort.partitionPoint(DeclIndex.Scope, scopes, ScopeSearch{ .names = self, .offset = offset }, ScopeSearch.opensBefore);
        if (opened == 0) return null;
        var next: ?DeclIndex.ScopeIdx = @fromBackingInt(@intCast(opened - 1));
        while (next) |scope_idx| {
            const scope = scopes[@backingInt(scope_idx)];
            if (scope.kind == .module or offset < self.regionOf(scope.region).end.offset) return scope_idx;
            next = scope.parent.get();
        }
        return null;
    }

    const ScopeSearch = struct {
        names: *const TypeNames,
        offset: u32,

        fn opensBefore(search: ScopeSearch, scope: DeclIndex.Scope) bool {
            return scope.kind == .module or search.names.regionOf(scope.region).start.offset <= search.offset;
        }
    };

    fn isInsideBlock(self: *const TypeNames, offset: u32) bool {
        var next = self.scopeAt(offset);
        while (next) |scope_idx| {
            const scope = self.ast.decl_index.scopes.items[@backingInt(scope_idx)];
            if (scope.kind == .block) return true;
            next = scope.parent.get();
        }
        return false;
    }

    /// What `name`, unqualified, denotes at `offset`.
    fn resolve(self: *const TypeNames, name: []const u8, offset: u32) Binder {
        const index = &self.ast.decl_index;
        const ident = self.ast.env.idents.findByString(name);
        var next = self.scopeAt(offset);
        while (next) |scope_idx| {
            const scope = index.scopes.items[@backingInt(scope_idx)];
            next = scope.parent.get();
            var found: Binder = .undeclared;
            if (ident) |name_ident| {
                for ([_]DeclIndex.Namespace{ .type, .import_alias }) |namespace| {
                    var decls = index.scopeDeclsNamed(scope_idx, namespace, name_ident).iter();
                    while (decls.next()) |decl_idx| self.bind(&found, scope, decl_idx, offset);
                }
            }
            if (self.exposing.get(name)) |imports| {
                for (imports.items) |decl_idx| {
                    if (index.decls.items[@backingInt(decl_idx)].scope == scope_idx) self.bind(&found, scope, decl_idx, offset);
                }
            }
            if (found != .undeclared) return found;
        }
        // A package or platform header's own modules are in scope by name.
        for (index.package_header_modules.items) |module| {
            if (sameIdent(module.module_name, ident)) return .ambiguous;
        }
        return .undeclared;
    }

    /// Add a declaration of the looked-up name in `scope` to what the name is
    /// `found` to denote there.
    fn bind(self: *const TypeNames, found: *Binder, scope: DeclIndex.Scope, decl_idx: DeclIndex.DeclIdx, offset: u32) void {
        const decl = self.ast.decl_index.decls.items[@backingInt(decl_idx)];
        // A block's declarations are in scope only below their own.
        if (scope.forward_policy == .source_order and self.regionOf(decl.region).end.offset > offset) return;
        const binder: Binder = switch (decl.kind) {
            .type_alias, .nominal, .@"opaque", .where_alias => .{ .declaration = decl_idx },
            .import => .{ .import = decl_idx },
            .value, .value_anno, .file_import, .var_decl, .var_anno => return,
        };
        // An import that exposes its own module's name binds that name once.
        if (std.meta.eql(found.*, binder)) return;
        found.* = if (found.* == .undeclared) binder else .ambiguous;
    }

    fn sameIdent(a: ?base.Ident.Idx, b: ?base.Ident.Idx) bool {
        return (a orelse return false).eql(b orelse return false);
    }

    fn importAlias(self: *const TypeNames, decl_idx: DeclIndex.DeclIdx) ?[]const u8 {
        const ident = self.ast.decl_index.decls.items[@backingInt(decl_idx)].nameIdent() orelse return null;
        return self.ast.env.getIdent(ident);
    }

    /// The text that names `decl` at `offset`, or null when none does.
    fn nameAt(self: *TypeNames, decl: types.TypeWriter.TypeDecl, offset: u32) Allocator.Error!?[]const u8 {
        if (decl.origin_module == self.env.selfModuleIdentity()) return self.declaredName(decl.statement, offset);
        const owner = module_lookup.moduleEnvForIdentity(self.build_env, self.env, decl.origin_module) orelse return null;
        if (owner == self.build_env.builtin_modules.builtin_module.env) return self.builtinName(owner, decl.statement, offset);
        return self.importedName(owner, decl, offset);
    }

    /// A type of this document goes by its path from the outermost
    /// declaration around it.
    fn declaredName(self: *TypeNames, statement: u32, offset: u32) Allocator.Error!?[]const u8 {
        const index = &self.ast.decl_index;
        const region = self.env.store.getStatementRegion(@fromBackingInt(statement));
        const decl_idx = self.type_decls.get(.of(region)) orelse return null;
        const path = index.decls.items[@backingInt(decl_idx)].type_path.get() orelse return null;

        var segments: std.ArrayList([]const u8) = .empty;
        const arena = self.arena.allocator();
        var root = path;
        while (true) {
            // Two declarations of one path leave the name meaning either.
            if (index.typeDeclsForPath(root).count() != 1) return null;
            const segment = index.type_paths.items[@backingInt(root)];
            try segments.append(arena, self.ast.env.getIdent(segment.name));
            root = segment.parent.get() orelse break;
        }
        std.mem.reverse([]const u8, segments.items);

        switch (self.resolve(segments.items[0], offset)) {
            .declaration => |found| if (found != index.typeDeclsForPath(root).at(0).?) return null,
            .import, .undeclared, .ambiguous => return null,
        }
        return try std.mem.join(arena, ".", segments.items);
    }

    /// A builtin type goes by the name every module has for it, or by its
    /// path below the closest builtin type that has one.
    fn builtinName(self: *TypeNames, builtin_env: *const ModuleEnv, statement: u32, offset: u32) Allocator.Error!?[]const u8 {
        const header = typeHeader(builtin_env, statement) orelse return null;
        const qualified = builtin_env.getIdentText(header.name);
        if (CIR.builtinTypeIsInternal(qualified)) return null;

        var closest: ?CIR.BuiltinTypeSpec = null;
        for (CIR.builtin_type_specs) |spec| {
            if (!spec.auto_import or !std.mem.startsWith(u8, qualified, spec.qualified_name)) continue;
            const rest = qualified[spec.qualified_name.len..];
            if (rest.len > 0 and rest[0] != '.') continue;
            if (closest) |other| if (other.qualified_name.len >= spec.qualified_name.len) continue;
            closest = spec;
        }
        const root = closest orelse return null;
        if (self.resolve(root.display_name, offset) != .undeclared) return null;
        const nested = qualified[root.qualified_name.len..];
        if (nested.len == 0) return root.display_name;
        const target = builtin_env.getExposedTargetById(header.name) orelse return null;
        if (target.typeDeclNode() != statement) return null;
        return try std.mem.concat(self.arena.allocator(), u8, &.{ root.display_name, nested });
    }

    /// A type of another module goes by a name an import statement in scope
    /// gives it.
    fn importedName(self: *TypeNames, owner: *const ModuleEnv, decl: types.TypeWriter.TypeDecl, offset: u32) Allocator.Error!?[]const u8 {
        const imports = self.imports.get(owner) orelse return null;
        const header = typeHeader(owner, decl.statement) orelse return null;
        const relative = owner.getIdentText(header.relative_name);
        const arena = self.arena.allocator();
        var scratch: std.ArrayList(u8) = .empty;

        for (imports.items) |import| {
            const exposes = self.env.store.getStatement(import.statement).s_import.exposes;
            for (self.env.store.sliceExposedItems(exposes)) |item_idx| {
                const item = self.env.store.getExposedItem(item_idx);
                if (item.target != decl.statement) continue;
                const name = self.env.getIdentText(item.alias orelse item.name);
                if (self.denotesImport(name, import.decl, offset)) return name;
            }

            const alias = self.importAlias(import.decl) orelse continue;
            if (!self.denotesImport(alias, import.decl, offset)) continue;
            if (try ImportResolution.importedTypeNode(arena, &scratch, import.target, null) == decl.statement) return alias;
            // The declaration an import selects already carries part of the
            // path, so what is written after the alias is the least of the
            // path that still reaches the type.
            var start = relative.len;
            while (start > 0) {
                start = if (std.mem.findScalarLast(u8, relative[0 .. start - 1], '.')) |dot| dot + 1 else 0;
                const path = relative[start..];
                if (try ImportResolution.importedTypeNode(arena, &scratch, import.target, path) == decl.statement) {
                    return try std.mem.join(arena, ".", &.{ alias, path });
                }
            }
        }
        return null;
    }

    fn denotesImport(self: *const TypeNames, name: []const u8, import_decl: DeclIndex.DeclIdx, offset: u32) bool {
        return switch (self.resolve(name, offset)) {
            .import => |found| found == import_decl,
            .declaration, .undeclared, .ambiguous => false,
        };
    }

    fn typeHeader(env: *const ModuleEnv, statement: u32) ?CIR.TypeHeader {
        const stmt = env.store.getStatement(@fromBackingInt(statement));
        const decl = module_lookup.getTypeDecl(stmt) orelse return null;
        return env.store.getTypeHeader(decl.header);
    }
};
