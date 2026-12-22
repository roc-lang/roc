//! Canonical declaration adapter for the shared polarity equations.
const std = @import("std");
const base = @import("base");
const can = @import("can");
const Allocator = std.mem.Allocator;
const annotation_positions = @This();
const ModuleEnv = can.ModuleEnv;
const CIR = can.CIR;
/// Shared exact occurrence classes.
pub const Positions = base.annotation_positions.Positions;
/// Explicit declaration owners available to the checker.
pub const OwnerResolver = struct {
    context: *const anyopaque,
    builtin_owner: ?*const ModuleEnv,
    resolve: *const fn (*const anyopaque, *const ModuleEnv, base.ModuleIdentity.Idx) *const ModuleEnv,
};

/// A declaration and the module that declares it.
pub const Key = struct { owner: *const ModuleEnv, statement: CIR.Statement.Idx };

/// Every declaration analyzed so far: the positions of its formals, or null
/// for one whose positions reach a rejected declaration. The map owns the
/// slices.
pub const Filed = std.AutoHashMapUnmanaged(Key, ?[]Positions);

const Analysis = base.annotation_positions.Solver(Adapter);
const Adapter = struct {
    pub const Key = annotation_positions.Key;
    pub const Annotation = CIR.TypeAnno.Idx;
    resolver: OwnerResolver,
    filed: *const Filed,
    allocator: Allocator,
    children: std.ArrayList(Annotation) = .empty,
    fn declarationReference(key: Adapter.Key) Analysis.Reference {
        // Platform for-clause aliases carry an abstract rigid backing. Their
        // application arguments are explicit source bookkeeping, with no
        // structural function position supplied by the abstract declaration.
        for (key.owner.for_clause_aliases.items()) |alias| {
            if (alias.alias_stmt_idx == key.statement) return .builtin;
        }
        return .{ .declaration = key };
    }

    fn reference(self: *const Adapter, owner: *const ModuleEnv, base_ref: CIR.TypeAnno.LocalOrExternal) Analysis.Reference {
        return switch (base_ref) {
            .builtin => .builtin,
            .local => |local| declarationReference(.{ .owner = owner, .statement = local.decl_idx }),
            .external => |external| blk: {
                const import_name = owner.common.getString(owner.imports.imports.items()[@backingInt(external.module_idx)]);
                if (CIR.Import.isCompilerBuiltinImportName(import_name)) {
                    break :blk declarationReference(.{
                        .owner = self.resolver.builtin_owner orelse base.invariant("check invariant violated: a compiler-builtin import is resolved only by modules checked with the Builtin module available", .{}),
                        .statement = @fromBackingInt(@intCast(external.target_node_idx)),
                    });
                }
                const identity = owner.importIdentity(external.module_idx) orelse {
                    // A resolved ordinary import must carry the content
                    // identity produced by the canonical import drain.
                    std.debug.assert(owner.imports.getResolvedModule(external.module_idx) == null);
                    break :blk .invalid;
                };
                break :blk declarationReference(.{
                    .owner = self.resolver.resolve(self.resolver.context, owner, identity),
                    .statement = @fromBackingInt(@intCast(external.target_node_idx)),
                });
            },
            .external_identity => |external| declarationReference(.{
                .owner = self.resolver.resolve(self.resolver.context, owner, external.module_identity),
                .statement = @fromBackingInt(@intCast(external.target_node_idx)),
            }),
            .pending => .invalid,
        };
    }

    pub fn solved(self: *const Adapter, key: Adapter.Key) base.annotation_positions.Solved {
        const positions = self.filed.get(key) orelse return .unknown;
        return if (positions) |known| .{ .positions = known } else .invalid;
    }

    pub fn declaration(_: *Adapter, key: Adapter.Key) Allocator.Error!?struct { body: Annotation, formal_count: usize, transparent: bool } {
        const header, const body, const transparent = switch (key.owner.store.statementKind(key.statement)) {
            .s_alias_decl => decl_blk: {
                const decl = key.owner.store.statementView(key.statement).s_alias_decl.decode();
                break :decl_blk .{ decl.header, decl.anno, true };
            },
            .s_nominal_decl => decl_blk: {
                const decl = key.owner.store.statementView(key.statement).s_nominal_decl.decode();
                break :decl_blk .{ decl.header, decl.anno, false };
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
            .s_infinite_loop,
            .s_breakable_loop,
            .s_break,
            .s_return,
            .s_import,
            .s_type_anno,
            .s_type_var_alias,
            => unreachable, // canonicalization resolves type references only to alias, nominal, and where-alias declarations
            .s_where_alias_decl, .s_runtime_error => return null,
        };
        if (body == .placeholder) return null;
        const formals = key.owner.store.sliceTypeAnnos(key.owner.store.getTypeHeader(header).args);

        return .{ .body = body, .formal_count = formals.len, .transparent = transparent };
    }

    pub fn node(self: *Adapter, key: Adapter.Key, initial: Annotation) Allocator.Error!Analysis.Node {
        const owner = key.owner;
        var annotation = initial;
        while (owner.store.typeAnnoKind(annotation) == .rigid_var_lookup) annotation = owner.store.typeAnnoView(annotation).rigid_var_lookup.get(.ref);
        const header = switch (owner.store.statementKind(key.statement)) {
            .s_alias_decl => owner.store.statementView(key.statement).s_alias_decl.get(.header),
            .s_nominal_decl => owner.store.statementView(key.statement).s_nominal_decl.get(.header),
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
            .s_infinite_loop,
            .s_breakable_loop,
            .s_break,
            .s_return,
            .s_import,
            .s_type_anno,
            .s_type_var_alias,
            .s_where_alias_decl,
            .s_runtime_error,
            => unreachable, // the solver walks only declarations that `declaration` admitted, which are alias or nominal
        };
        for (owner.store.sliceTypeAnnos(owner.store.getTypeHeader(header).args), 0..) |formal, index| {
            if (formal == annotation) return .{ .formal = index };
        }
        self.children.clearRetainingCapacity();
        switch (owner.store.typeAnnoKind(annotation)) {
            .parens => return .{ .group = owner.store.typeAnnoView(annotation).parens.get(.anno) },
            .@"fn" => {
                const func = owner.store.typeAnnoView(annotation).@"fn".decode();
                return .{ .function = .{ .args = owner.store.sliceTypeAnnos(func.args), .ret = func.ret } };
            },
            .tag_union => {
                const union_ = owner.store.typeAnnoView(annotation).tag_union.decode();
                try self.children.appendSlice(self.allocator, owner.store.sliceTypeAnnos(union_.tags));
                if (union_.ext) |ext| try self.children.append(self.allocator, ext);
            },
            .tag => return .{ .children = owner.store.sliceTypeAnnos(owner.store.typeAnnoView(annotation).tag.get(.args)) },
            .tuple => return .{ .children = owner.store.sliceTypeAnnos(owner.store.typeAnnoView(annotation).tuple.get(.elems)) },
            .record => {
                const record = owner.store.typeAnnoView(annotation).record.decode();
                for (owner.store.sliceAnnoRecordFields(record.fields)) |field| try self.children.append(self.allocator, owner.store.getAnnoRecordField(field).ty);
                return .{ .record = .{ .fields = self.children.items, .ext = record.ext } };
            },
            .apply => {
                const apply = owner.store.typeAnnoView(annotation).apply.decode();
                return .{ .apply = .{ .reference = self.reference(owner, apply.base), .args = owner.store.sliceTypeAnnos(apply.args) } };
            },
            .rigid_var, .rigid_var_lookup, .lookup, .underscore => return .leaf,
            .malformed => return .invalid,
        }
        return .{ .children = self.children.items };
    }
};

/// Where a canonical application's arguments get their positions.
pub const Application = union(enum) {
    /// A builtin reference: every argument stands at the reference's own
    /// polarity (`builtin_argument`).
    builtin,
    /// Invalid-source recovery.
    invalid,
    /// Each argument takes its formal's positions in this declaration
    /// (`analyzeDeclaration`), whose formal count matches the arguments.
    declaration: struct { owner: *const ModuleEnv, statement: CIR.Statement.Idx },
};

/// The positions of an argument to a builtin reference.
pub const builtin_argument: Positions = .{ .used = true, .same = true };

/// Classify a canonical application by where its arguments get their
/// positions.
pub fn classify(allocator: Allocator, resolver: OwnerResolver, filed: *const Filed, owner: *const ModuleEnv, apply: CIR.TypeAnno.Apply) Allocator.Error!Application {
    var adapter = Adapter{ .allocator = allocator, .resolver = resolver, .filed = filed };
    const args = owner.store.sliceTypeAnnos(apply.args);
    return switch (adapter.reference(owner, apply.base)) {
        .builtin => .builtin,
        .invalid => .invalid,
        .declaration => |key| blk: {
            const declaration = (try adapter.declaration(key)) orelse break :blk .invalid;
            if (declaration.formal_count != args.len) break :blk .invalid;
            break :blk .{ .declaration = .{ .owner = key.owner, .statement = key.statement } };
        },
    };
}

/// A canonical declaration's positions, borrowed from `filed`, or null when
/// it is rejected. Analyzing a declaration files every declaration it
/// reaches.
pub fn declarationPositions(allocator: Allocator, resolver: OwnerResolver, filed: *Filed, key: Key) Allocator.Error!?[]Positions {
    if (filed.get(key)) |positions| return positions;
    var analysis = Analysis.init(allocator, .{ .allocator = allocator, .resolver = resolver, .filed = filed });
    defer analysis.adapter.children.deinit(allocator);
    defer analysis.deinit();
    if (!try analysis.analyze(key)) {
        try filed.put(allocator, key, null);
        return null;
    }
    try filed.ensureUnusedCapacity(allocator, @intCast(analysis.declarations.items.len));
    var solution = analysis.solution();
    while (solution.next()) |declared| filed.putAssumeCapacityNoClobber(declared.key, declared.positions);
    return filed.get(key).?;
}
