//! Lambda-set instances: which instantiations of each generalized binding
//! group are one instance, and how a type reads under an instance
//! (design.md "Lambda Set Instances").
//!
//! Lambda solving generalizes each finished binding group over the callable
//! slots its function types own and records, for every reference to such a
//! group, the instantiation the reference was solved at
//! (`Ast.Polymorphism`). The solver's last step computes this table from
//! that record without changing the program: LIR lowering lowers each
//! function once per instance of its group, reading the function's own
//! types under the instance's substitution. Instantiation copies nothing,
//! so the images an occurrence is compared by and an instance's types read
//! are made and expanded here, through the solver (`ImageSource`).
//!
//! Groups are visited callers first, so every instantiation of a group is
//! known when the group is visited: each was made at a reference in an
//! already visited body, or is an instantiation such a body names read under
//! one of that body's instances. An instantiation read under an instance is
//! an occurrence (`Occ`). Occurrences whose images are equal as infinite
//! types are one instance. The first instance of a group is the one every
//! type outside a further instance reads (the global environment); each
//! further instance is an environment (`Env`) of its own, whose types are
//! the group's own types with the instance's images for its scheme nodes.

const std = @import("std");
const builtin = @import("builtin");
const collections = @import("collections");
const GuardedList = collections.GuardedList;
const diagnostics = @import("base").dev_diagnostics;

const Common = @import("../common.zig");
const Lifted = @import("../monotype_lifted/ast.zig");
const SpecConstr = @import("../monotype_lifted/spec_constr.zig");
const Ast = @import("ast.zig");
const Type = @import("type.zig");

const Allocator = std.mem.Allocator;

/// The instance a type is read under: `global` reads every group at its
/// first instance; any other value names a further instance of one group
/// (`Table.instances`).
pub const Env = enum(u32) {
    global = 0,
    _,
};

/// A solved type read under an instance. A resolved reference (`resolve`)
/// is a unique identity: two resolved references denote one type exactly when they
/// are equal.
pub const Ref = struct {
    ty: Type.TypeVarId,
    env: Env,

    pub fn global(ty: Type.TypeVarId) Ref {
        return .{ .ty = ty, .env = .global };
    }
};

/// One lifted function at one instance of its group. The ids below the
/// lifted function count are the lifted functions at their first instance;
/// each further instance numbers its group's functions after them, in group
/// order.
pub const SpecFnId = enum(u32) { _ };

/// What instance discovery found, for the `lambda_solve_stats` census.
pub const Census = struct {
    groups: usize = 0,
    generic_groups: usize = 0,
    /// References that were solved at an instantiation of a generic group.
    instantiated_references: usize = 0,
    /// Distinct instances over every generic group that has one, and the
    /// most any group has.
    instances: usize = 0,
    max_instances: usize = 0,
    /// Instances whose functions' procedure identities equal an earlier
    /// instance's: they differ only in erased callables' members or in a
    /// function's own callable set. Counted only with the diagnostic set.
    identity_equal_instances: usize = 0,
    /// Functions and expressions the further instances lower, against the
    /// program's expressions.
    instance_fns: usize = 0,
    instance_exprs: usize = 0,
    exprs: usize = 0,
    /// Whole-occurrence comparisons (`instancesEqual`) made while placing
    /// occurrences into their groups' instances.
    instance_comparisons: usize = 0,
    /// Member trials (`memberTrial`) begun while classifying occurrences,
    /// and the type pairs whose contents those comparisons compared.
    member_trials: usize = 0,
    compared_pairs: usize = 0,
};

/// An instantiation read under an instance: a row made in, or named by, a
/// body read under `env`.
const Occ = struct {
    row: Type.InstId,
    env: Env,
};

/// A body type read through the rest of a chain inside an image discovery
/// expanded: `image` stands for `ty`, a type of the group `rest`
/// instantiates, read under the instance `rest` is assigned.
pub const DelayedRead = struct {
    image: Type.TypeVarId,
    ty: Type.TypeVarId,
    rest: Type.InstId,
};

/// What instance discovery asks of the solver that solved the program:
/// instantiation copies nothing, so the images an occurrence is compared
/// by, and those an instance's types read, are made and expanded here.
pub const ImageSource = struct {
    ctx: *anyopaque,
    imageUnderFn: *const fn (ctx: *anyopaque, ty: Type.TypeVarId, inst: Type.InstId, unread: *?Type.InstId) Allocator.Error!Type.TypeVarId,
    expandFn: *const fn (ctx: *anyopaque, root: Type.TypeVarId) Allocator.Error!void,
    composeFn: *const fn (ctx: *anyopaque, inner: Type.InstId, outer: Type.InstId) Allocator.Error!Type.InstId,
    openFn: *const fn (ctx: *anyopaque, group: u32) Allocator.Error!void,
    delayedReadsFn: *const fn (ctx: *anyopaque) *std.ArrayList(DelayedRead),

    /// `ty`, a type of the group `inst` instantiates, read through `inst`,
    /// and the part of `inst` the result was not read through, if any.
    fn imageUnder(self: ImageSource, ty: Type.TypeVarId, inst: Type.InstId, unread: *?Type.InstId) Allocator.Error!Type.TypeVarId {
        return try self.imageUnderFn(self.ctx, ty, inst, unread);
    }

    /// Give the delayed image at `root` its content.
    fn expand(self: ImageSource, root: Type.TypeVarId) Allocator.Error!void {
        try self.expandFn(self.ctx, root);
    }

    /// The chain holding `inner`'s bases and then `outer`'s.
    fn compose(self: ImageSource, inner: Type.InstId, outer: Type.InstId) Allocator.Error!Type.InstId {
        return try self.composeFn(self.ctx, inner, outer);
    }

    /// The delayed reads the expansions since the last call made, for the
    /// caller to consume and clear.
    fn delayedReads(self: ImageSource) *std.ArrayList(DelayedRead) {
        return self.delayedReadsFn(self.ctx);
    }

    /// Let the delayed images living in `group`'s types expand in place.
    fn open(self: ImageSource, group: u32) Allocator.Error!void {
        try self.openFn(self.ctx, group);
    }
};

/// A further instance of a generalized group.
pub const Instance = struct {
    group: u32,
    class: u32,
    /// The occurrence whose images this instance's scheme nodes read.
    rep: Occ,
    /// The chain this instance's scheme nodes are read through: the
    /// occurrence's base instantiation, read through its own instance's
    /// chain.
    chain: Type.InstId,
    /// The spec function id of the group's first function at this instance.
    first_fn: u32,
};

/// The body types of a group with further instances that each instance
/// reads under its own environment, and the instantiations its bodies and
/// those types name whose images are such types.
const Copied = struct {
    types: collections.DenseMapUnmanaged(Type.TypeVarId, void) = .empty,
    insts: collections.DenseMapUnmanaged(Type.InstId, void) = .empty,

    fn deinit(self: *Copied, allocator: Allocator) void {
        self.types.deinit(allocator);
        self.insts.deinit(allocator);
    }
};

const SchemePos = struct {
    group: u32,
    position: u32,
};

/// A lambda-set member read under an instance.
pub const ResolvedMember = struct {
    /// The member's function at its instance.
    source: Lifted.FnId,
    env: Env,
    /// `symbolOf(source, env)`.
    symbol: Common.Symbol,
    /// The member's capture span, whose types read under `captures_env`.
    captures: Type.Span,
    captures_env: Env,
};

/// The instances of every generalized group of one solved program.
pub const Table = struct {
    /// Index 0 stands for `Env.global` and is never read.
    instances: std.ArrayList(Instance) = .empty,
    /// Per group: the environment of its second instance, and how many
    /// instances it has (zero when nothing instantiated it).
    group_first_env: []u32 = &.{},
    group_classes: []u32 = &.{},
    /// Per instantiation row: its instance read in the global environment,
    /// absent until its group is classified. A group's identity row
    /// is its first instance, which for a group nothing instantiated is its
    /// own types.
    row_class: std.ArrayList(collections.OptionalU32) = .empty,
    /// Instances of occurrences read under a further instance, each added
    /// when the occurrence's group is classified.
    pair_class: std.AutoHashMapUnmanaged(Occ, u32) = .empty,
    /// Per group: the chain its first instance's scheme nodes are read
    /// through, if it has an instance.
    chain0: []collections.OptionalU32 = &.{},
    /// The scheme nodes of every group with an instance, and the delayed
    /// images living in its types, which an instance reads as it reads a
    /// scheme node.
    scheme_pos: collections.DenseMapUnmanaged(Type.TypeVarId, SchemePos) = .empty,
    /// Per group with an instance: where its instances' rows start in
    /// `images`, and how many positions a row holds. A row gives, per
    /// position, what the type at that position reads as under the
    /// instance.
    image_starts: []u32 = &.{},
    image_lens: []u32 = &.{},
    images: std.ArrayList(Ref) = .empty,
    /// Per group: its copied types, for a group with further instances.
    copied: []?Copied = &.{},
    /// Types that equal instances showed equal, each mapped to the one type
    /// that stands for its class.
    canon: std.AutoHashMapUnmanaged(Ref, Ref) = .empty,
    /// Per lifted function: its position in its binding group.
    group_positions: []u32 = &.{},
    fn_by_symbol: std.AutoHashMapUnmanaged(Common.Symbol, Lifted.FnId) = .empty,
    fn_count: u32 = 0,
    /// Symbol of the first spec function past the lifted functions.
    first_symbol: u32 = 0,
    /// Source and environment of every spec function past the lifted ones.
    spec_fns: std.ArrayList(SpecFn) = .empty,
    census: Census = .{},

    /// `procedure` is the first spec function of `source` whose signature
    /// equals this one's as procedure identity compares it
    /// (`Discovery.assignProcedures`): LIR lowering interns the two as one
    /// procedure.
    const SpecFn = struct { source: Lifted.FnId, env: Env, procedure: SpecFnId };

    pub fn deinit(self: *Table, allocator: Allocator) void {
        self.instances.deinit(allocator);
        allocator.free(self.group_first_env);
        allocator.free(self.group_classes);
        self.row_class.deinit(allocator);
        self.pair_class.deinit(allocator);
        allocator.free(self.chain0);
        self.scheme_pos.deinit(allocator);
        allocator.free(self.image_starts);
        allocator.free(self.image_lens);
        self.images.deinit(allocator);
        for (self.copied) |*entry| if (entry.*) |*copied| copied.deinit(allocator);
        allocator.free(self.copied);
        self.canon.deinit(allocator);
        allocator.free(self.group_positions);
        self.fn_by_symbol.deinit(allocator);
        self.spec_fns.deinit(allocator);
        self.* = .{};
    }

    /// Whether some group has a further instance.
    pub fn hasFurtherInstances(self: *const Table) bool {
        return self.spec_fns.items.len != 0;
    }

    /// How many spec functions the program has.
    pub fn specFnCount(self: *const Table) usize {
        return self.fn_count + self.spec_fns.items.len;
    }

    pub fn specFnSource(self: *const Table, id: SpecFnId) Lifted.FnId {
        const index = @backingInt(id);
        if (index < self.fn_count) return @fromBackingInt(index);
        return self.spec_fns.items[index - self.fn_count].source;
    }

    /// The spec function standing for the procedure `id` lowers to: the
    /// first spec function of `id`'s source whose signature procedure
    /// identity compares equal to `id`'s. A lifted function at its first
    /// instance stands for itself.
    pub fn specFnProcedure(self: *const Table, id: SpecFnId) SpecFnId {
        const index = @backingInt(id);
        if (index < self.fn_count) return id;
        return self.spec_fns.items[index - self.fn_count].procedure;
    }

    pub fn specFnEnv(self: *const Table, id: SpecFnId) Env {
        const index = @backingInt(id);
        if (index < self.fn_count) return .global;
        return self.spec_fns.items[index - self.fn_count].env;
    }

    /// `fn_id` at the instance `env` reads it under.
    pub fn specFn(self: *const Table, fn_id: Lifted.FnId, env: Env) SpecFnId {
        if (env == .global) return @fromBackingInt(@backingInt(fn_id));
        const instance = self.instances.items[@backingInt(env)];
        return @fromBackingInt(instance.first_fn + self.group_positions[@backingInt(fn_id)]);
    }

    /// The symbol naming `fn_id` at `env`: its own symbol at its first
    /// instance, and a symbol past every lifted symbol at a further one,
    /// numbered in spec function order.
    pub fn symbolOf(self: *const Table, program: *const Ast.Program, fn_id: Lifted.FnId, env: Env) Common.Symbol {
        if (env == .global) return program.lifted.getFn(fn_id).symbol;
        return @fromBackingInt(self.first_symbol + (@backingInt(self.specFn(fn_id, env)) - self.fn_count));
    }

    /// The group whose further instance `env` is.
    pub fn envGroup(self: *const Table, env: Env) u32 {
        return self.instances.items[@backingInt(env)].group;
    }

    fn classEnv(self: *const Table, group: u32, class: u32) Env {
        if (class == 0) return .global;
        return @fromBackingInt(self.group_first_env[group] + class - 1);
    }

    /// The instance `occ` was assigned when its group was classified. Every
    /// occurrence of a classified group has one: classification assigns
    /// each of the group's rows and every occurrence further instances
    /// added to it.
    fn classOf(self: *const Table, occ: Occ) u32 {
        if (occ.env != .global) return self.pair_class.get(occ) orelse
            Common.invariant("an occurrence under a further instance was never assigned an instance");
        return self.row_class.items[@backingInt(occ.row)].get() orelse
            Common.invariant("an instantiation row was never assigned an instance");
    }

    /// Whether `ty`, a body type of `group`, is one each further instance of
    /// `group` reads under its own environment.
    pub fn readsUnderInstance(self: *const Table, group: u32, ty: Type.TypeVarId) bool {
        const copied = self.copied[group] orelse return false;
        return copied.types.contains(ty);
    }

    fn copiedTypes(self: *const Table, env: Env) ?*const collections.DenseMapUnmanaged(Type.TypeVarId, void) {
        if (env == .global) return null;
        const entry = &self.copied[self.envGroup(env)];
        return if (entry.*) |*copied| &copied.types else null;
    }

    /// The occurrence a member or reference naming `inst` denotes in a type
    /// or body read under `env`.
    fn occOf(self: *const Table, program: *const Ast.Program, inst: Type.InstId, env: Env) Occ {
        if (env == .global) return .{ .row = inst, .env = .global };
        const instance = self.instances.items[@backingInt(env)];
        if (inst == Ast.Polymorphism.identity(instance.group)) return instance.rep;
        if (program.poly.isIdentity(inst)) return .{ .row = inst, .env = .global };
        const copied = self.copied[instance.group] orelse return .{ .row = inst, .env = .global };
        const row = program.poly.row(inst);
        if (row.home == instance.group and copied.insts.contains(row.family)) return .{ .row = inst, .env = env };
        return .{ .row = inst, .env = .global };
    }

    /// The chain the scheme nodes of `group` are read through under `env`:
    /// the instance's own for a further instance of `group`, and otherwise
    /// its first instance's, if it has one.
    fn envChain(self: *const Table, group: u32, env: Env) ?Type.InstId {
        if (env != .global) {
            const instance = self.instances.items[@backingInt(env)];
            if (instance.group == group) return instance.chain;
        }
        const chain = self.chain0[group].get() orelse return null;
        return @fromBackingInt(chain);
    }

    fn findCanon(self: *const Table, ref: Ref) Ref {
        var current = ref;
        while (self.canon.get(current)) |parent| current = parent;
        return current;
    }
};

/// `ref` resolved: its root, followed through the scheme nodes and delayed
/// images its instance reads through its chain, read under the instance
/// that owns it, and the representative of the types equal instances showed
/// equal.
pub fn resolve(program: *const Ast.Program, ref: Ref) Ref {
    const table = &program.instances;
    const store = &program.types;
    var ty = ref.ty;
    var env = ref.env;
    while (true) {
        const root = store.root(ty);
        if (table.scheme_pos.get(root)) |pos| {
            const class = if (env != .global and table.envGroup(env) == pos.group) table.instances.items[@backingInt(env)].class else 0;
            const next = table.images.items[table.image_starts[pos.group] + class * table.image_lens[pos.group] + pos.position];
            ty = next.ty;
            env = next.env;
            continue;
        }
        const kept: Env = if (table.copiedTypes(env)) |copied| (if (copied.contains(root)) env else .global) else .global;
        const resolved: Ref = .{ .ty = root, .env = kept };
        if (table.canon.count() == 0) return resolved;
        return table.findCanon(resolved);
    }
}

/// The content of a resolved reference.
pub fn content(program: *const Ast.Program, ref: Ref) Type.Content {
    return program.types.get(ref.ty);
}

/// The instance of `target` a reference to it at `expr`, in a body read
/// under `env`, names.
pub fn referenceEnv(program: *const Ast.Program, expr: Lifted.ExprId, target: Lifted.FnId, env: Env) Env {
    const table = &program.instances;
    const group = program.poly.fn_groups.items[@backingInt(target)];
    if (program.poly.expr_insts.get(expr)) |inst| {
        return table.classEnv(group, table.classOf(table.occOf(program, inst, env)));
    }
    if (env != .global and table.envGroup(env) == group) return env;
    return .global;
}

/// The instance of a lambda-set member's function, for a set read under
/// `env`.
pub fn memberEnv(program: *const Ast.Program, member: Type.FnMember, env: Env) Env {
    const table = &program.instances;
    const occ = table.occOf(program, member.inst, env);
    const group = program.poly.instantiations.items[@backingInt(occ.row)].group;
    return table.classEnv(group, table.classOf(occ));
}

/// The members of the set `members`, read under `env`: each names its
/// function at its instance, ordered by that function's symbol, one member
/// per function and instance (the first in the set's own order).
pub fn canonicalMembers(
    allocator: Allocator,
    program: *const Ast.Program,
    members: Type.Span,
    env: Env,
    out: *std.ArrayList(ResolvedMember),
) Allocator.Error!void {
    const table = &program.instances;
    // Without a further instance, every member names its function at its
    // first instance.
    const further = table.hasFurtherInstances();
    out.clearRetainingCapacity();
    try out.ensureTotalCapacity(allocator, members.count());
    for (0..members.count()) |index| {
        const member = program.types.memberItem(members, index);
        const source = table.fn_by_symbol.get(member.lambda) orelse
            Common.invariant("a lambda-set member named no lifted function");
        const member_env: Env = if (further) memberEnv(program, member, env) else .global;
        out.appendAssumeCapacity(.{
            .source = source,
            .env = member_env,
            .symbol = if (member_env == .global) member.lambda else table.symbolOf(program, source, member_env),
            .captures = member.captures,
            .captures_env = env,
        });
    }
    if (out.items.len < 2) return;
    std.mem.sort(ResolvedMember, out.items, {}, struct {
        fn lessThan(_: void, lhs: ResolvedMember, rhs: ResolvedMember) bool {
            return @backingInt(lhs.symbol) < @backingInt(rhs.symbol);
        }
    }.lessThan);
    var kept: usize = 0;
    for (out.items) |member| {
        if (kept != 0 and out.items[kept - 1].symbol == member.symbol) continue;
        out.items[kept] = member;
        kept += 1;
    }
    out.shrinkRetainingCapacity(kept);
}

/// Use information for one function at one instance
/// (`SpecConstr.ProcedureUse`): the uses of the procedure the spec function
/// lowers to, counted over every spec function that stands for it.
pub const ProcedureUse = struct {
    external_calls: usize = 0,
    /// The external call, when there is exactly one.
    external_call_expr: ?Lifted.ExprId = null,
    /// The function holding the external call, when there is exactly one.
    external_call_owner: ?SpecFnId = null,
    value_refs: usize = 0,
    contains_return: bool = false,
    is_root: bool = false,
};

/// The use of every spec function, counted as SpecConstr counts uses of
/// lifted functions (`SpecConstr.collectProcedureUsage`): in the functions the
/// roots reach, following each direct call and function reference to the
/// instance it names, and summed over the spec functions that lower to one
/// procedure (`countPerProcedure`). `lifted` is SpecConstr's inventory for the lifted
/// functions, which is the answer when no group has a further instance; an
/// empty one means no use information was collected.
pub fn procedureUsage(
    allocator: Allocator,
    program: *const Ast.Program,
    lifted: []const SpecConstr.ProcedureUse,
) Allocator.Error![]ProcedureUse {
    if (lifted.len == 0) return &.{};
    const table = &program.instances;
    const uses = try allocator.alloc(ProcedureUse, table.specFnCount());
    errdefer allocator.free(uses);
    if (!table.hasFurtherInstances()) {
        for (lifted, uses) |use, *out| out.* = .{
            .external_calls = use.external_calls,
            .external_call_expr = use.external_call_expr,
            .external_call_owner = if (use.external_call_owner) |owner| @fromBackingInt(@backingInt(owner)) else null,
            .value_refs = use.value_refs,
            .contains_return = use.contains_return,
            .is_root = use.is_root,
        };
        return uses;
    }
    @memset(uses, .{});
    const program_lifted = &program.lifted;
    for (uses, 0..) |*use, index| {
        const fn_ = program_lifted.getFn(table.specFnSource(@fromBackingInt(@as(u32, @intCast(index)))));
        use.contains_return = switch (fn_.body) {
            .roc => fn_.shapes.contains_return,
            .hosted => false,
        };
    }

    var reached = try std.DynamicBitSetUnmanaged.initEmpty(allocator, uses.len);
    defer reached.deinit(allocator);
    var pending: std.ArrayList(SpecFnId) = .empty;
    defer pending.deinit(allocator);
    for (program_lifted.rootsView()) |root| try reachSpecFn(allocator, @fromBackingInt(@backingInt(root.fn_id)), &reached, &pending);
    for (program_lifted.literalRootsView()) |root| try reachSpecFn(allocator, @fromBackingInt(@backingInt(root.fn_id)), &reached, &pending);
    for (program.layout_requests.items) |request| {
        if (request.fn_id) |fn_id| try reachSpecFn(allocator, @fromBackingInt(@backingInt(fn_id)), &reached, &pending);
    }
    var stack: std.ArrayList(Lifted.ExprChild) = .empty;
    defer stack.deinit(allocator);
    while (pending.pop()) |owner| {
        const env = table.specFnEnv(owner);
        const body = switch (program_lifted.getFn(table.specFnSource(owner)).body) {
            .roc => |body| body,
            .hosted => continue,
        };
        stack.clearRetainingCapacity();
        try stack.append(allocator, .{ .expr = body });
        while (stack.pop()) |child| switch (child) {
            .stmt => |stmt_id| try Lifted.appendStmtChildren(allocator, program_lifted, stmt_id, &stack),
            .expr => |id| {
                switch (program_lifted.getExpr(id).data) {
                    .fn_ref => |fn_ref| {
                        const target = table.specFn(fn_ref.fn_id, referenceEnv(program, id, fn_ref.fn_id, env));
                        uses[@backingInt(target)].value_refs += 1;
                        try reachSpecFn(allocator, target, &reached, &pending);
                    },
                    .call_proc => |call| if (Lifted.localDirectCallee(call)) |callee| {
                        const target = table.specFn(callee, referenceEnv(program, id, callee, env));
                        try reachSpecFn(allocator, target, &reached, &pending);
                        if (target != owner) {
                            const use = &uses[@backingInt(target)];
                            use.external_calls += 1;
                            use.external_call_expr = id;
                            use.external_call_owner = owner;
                        }
                    },
                    .lambda, .def_ref, .fn_def => Common.invariant("pre-lift function expression reached procedure use analysis"),
                    .local, .unit, .@"unreachable", .int_lit, .frac_f32_lit, .frac_f64_lit, .dec_lit, .str_lit, .bytes_lit, .static_data_candidate, .comptime_value, .typed_boundary, .row_widen, .list, .tuple, .record, .record_update, .tag, .nominal, .let_, .call_value, .low_level, .field_access, .tuple_access, .structural_eq, .structural_hash, .match_, .if_, .uninitialized, .uninitialized_payload, .if_initialized_payload, .try_sequence, .try_record_sequence, .block, .loop_, .break_, .continue_, .join_point, .jump, .return_, .crash, .checked_error, .comptime_exhaustiveness_failed, .dbg, .expect_err, .expect, .literal_rejected => {},
                }
                try Lifted.appendChildren(allocator, program_lifted, id, &stack);
            },
        };
    }
    for (uses) |*use| if (use.external_calls != 1) {
        use.external_call_expr = null;
        use.external_call_owner = null;
    };
    for (program_lifted.rootsView()) |root| uses[@backingInt(root.fn_id)].is_root = true;
    try countPerProcedure(allocator, table, uses);
    return uses;
}

/// Give every used spec function the uses of the procedure it lowers to
/// (`Table.specFnProcedure`): LIR lowering interns the spec functions that
/// stand for one procedure as that procedure, so a call to any of them is a
/// call to it, and a body is lowered once per call to it, whichever spec
/// function the call names.
fn countPerProcedure(allocator: Allocator, table: *const Table, uses: []ProcedureUse) Allocator.Error!void {
    const totals = try allocator.alloc(ProcedureUse, uses.len);
    defer allocator.free(totals);
    @memset(totals, .{});
    for (uses, 0..) |use, index| {
        const procedure = @backingInt(table.specFnProcedure(@fromBackingInt(@as(u32, @intCast(index)))));
        const total = &totals[procedure];
        total.external_calls += use.external_calls;
        total.value_refs += use.value_refs;
        total.is_root = total.is_root or use.is_root;
        if (use.external_calls != 0) {
            total.external_call_expr = use.external_call_expr;
            total.external_call_owner = use.external_call_owner;
        }
    }
    for (uses, 0..) |*use, index| {
        if (use.external_calls == 0 and use.value_refs == 0 and !use.is_root) continue;
        const total = totals[@backingInt(table.specFnProcedure(@fromBackingInt(@as(u32, @intCast(index)))))];
        use.external_calls = total.external_calls;
        use.value_refs = total.value_refs;
        use.is_root = total.is_root;
        if (total.external_calls == 1) {
            use.external_call_expr = total.external_call_expr;
            use.external_call_owner = total.external_call_owner;
        } else {
            use.external_call_expr = null;
            use.external_call_owner = null;
        }
    }
}

fn reachSpecFn(allocator: Allocator, id: SpecFnId, reached: *std.DynamicBitSetUnmanaged, pending: *std.ArrayList(SpecFnId)) Allocator.Error!void {
    const index = @backingInt(id);
    if (reached.isSet(index)) return;
    reached.set(index);
    try pending.append(allocator, id);
}

/// Compute `program.instances`, and reserve the symbols of every spec
/// function past the lifted ones.
pub fn discover(allocator: Allocator, program: *Ast.Program, images: ImageSource) Allocator.Error!void {
    program.instances.deinit(allocator);
    var discovery = try Discovery.init(allocator, program, images);
    defer discovery.deinit();
    try discovery.run();
    if (diagnostics.isSet(.lambda_solve_stats)) {
        const census = program.instances.census;
        std.debug.print("lambda-instances groups={d} generic_groups={d} instantiated_references={d} instances={d} max_instances={d} identity_equal_instances={d} instance_fns={d} instance_exprs={d} exprs={d}\n", .{
            census.groups,       census.generic_groups, census.instantiated_references,
            census.instances,    census.max_instances,  census.identity_equal_instances,
            census.instance_fns, census.instance_exprs, census.exprs,
        });
    }
}

/// An occurrence as a body or a type names it, and the occurrence of a base
/// instantiation it denotes.
const Alias = struct { named: Occ, base: Occ };

/// A type, occurrence or lambda-set member reached from an occurrence of a
/// group being classified, as `Discovery.instancesEqual` compares them.
const Probe = union(enum) {
    /// A resolved type.
    ty: Ref,
    occ: Occ,
    /// The member at `index` of the resolved callable set `set`.
    member: struct { set: Ref, index: u32 },
};

/// A probe's children: `ordered` are compared pairwise in order; `members`
/// are runs of one lambda's members, `run_lens` long, each compared as a
/// set.
const ProbeChildren = struct {
    ordered: std.ArrayList(Probe) = .empty,
    members: std.ArrayList(Probe) = .empty,
    run_lens: std.ArrayList(u32) = .empty,

    fn clear(self: *ProbeChildren) void {
        self.ordered.clearRetainingCapacity();
        self.members.clearRetainingCapacity();
        self.run_lens.clearRetainingCapacity();
    }

    fn deinit(self: *ProbeChildren, allocator: Allocator) void {
        self.ordered.deinit(allocator);
        self.members.deinit(allocator);
        self.run_lens.deinit(allocator);
    }
};

/// A pair of probes `Discovery.witnessPath` reached, the pair it was reached
/// from, and the step taken from there.
const WitnessPair = struct { a: Probe, b: Probe, parent: u32, step: u32 };

/// A probe `Discovery.pathLabel` is reading: its own label, its children
/// along the path (in `path_probes`), and the labels those read so far (in
/// `path_labels`).
const PathFrame = struct {
    own: u64,
    depth: u32,
    probes_start: u32,
    probes_len: u32 = 0,
    next: u32 = 0,
    labels_start: u32,
};

/// One `occurrenceKey`'s instances, sorted by where they differ. A split
/// reads a path from each occurrence (`Discovery.pathLabel`), and equal
/// occurrences read equal labels, so an occurrence can equal only the
/// instances under its own label. A leaf holds instances no path has told
/// apart.
const Decision = union(enum) {
    leaf: std.ArrayList(u32),
    split: struct { path: []u32, children: std.AutoHashMapUnmanaged(u64, u32) },

    fn deinit(self: *Decision, allocator: Allocator) void {
        switch (self.*) {
            .leaf => |*classes| classes.deinit(allocator),
            .split => |*split| {
                allocator.free(split.path);
                split.children.deinit(allocator);
            },
        }
    }
};
const Discovery = struct {
    allocator: Allocator,
    program: *Ast.Program,
    images: ImageSource,
    /// Per binding group, every occurrence of a base instantiation of it
    /// found so far, each once.
    group_occs: []std.ArrayList(Occ) = &.{},
    occ_seen: std.AutoHashMapUnmanaged(Occ, void) = .empty,
    /// Per binding group not yet classified: the occurrences found so far
    /// that name a chain, or were named under a further instance. Which
    /// base occurrence each denotes is known once every group the chain
    /// reads through is classified, which they are when its own group is
    /// visited.
    group_named: []std.ArrayList(Occ) = &.{},
    /// Per binding group: the delayed images living in its types.
    group_images: []std.ArrayList(Type.TypeVarId) = &.{},
    /// How many instantiation rows have their instance, or wait in
    /// `group_named` for it.
    rows_seen: usize = 0,
    /// The groups whose occurrences have their instances: monomorphic groups
    /// from the start, and a generalized group once it is visited.
    classified: std.DynamicBitSetUnmanaged = .{},

    // Equality scratch.
    assumed: std.AutoHashMapUnmanaged([2]Ref, void) = .empty,
    assumed_occs: std.AutoHashMapUnmanaged([2]Occ, void) = .empty,
    pending: std.ArrayList([2]Ref) = .empty,
    /// How many member trials (`memberTrial`) enclose the comparison now,
    /// and the assumptions made inside them, which a failed trial takes
    /// back.
    trial_depth: u32 = 0,
    trial_assumed: std.ArrayList([2]Ref) = .empty,
    trial_assumed_occs: std.ArrayList([2]Occ) = .empty,
    /// Within one group's classification: the types earlier successful
    /// comparisons showed equal, as a union-find from each joined type to
    /// its parent, and the member pairs a trial showed unequal. A
    /// comparison reaches a mismatch only through pairs it compared, never
    /// through an assumption, so a failed trial's members are unequal
    /// whatever was assumed around it. Both stay true while the group's
    /// occurrences are classified, and are cleared when the next group's
    /// visit starts.
    proven_equal: std.AutoHashMapUnmanaged(Ref, Ref) = .empty,
    proven_unequal: std.AutoHashMapUnmanaged([2]EnvMember, void) = .empty,
    /// Whether comparisons follow procedure identity (`proc_identity.zig`):
    /// erased callables by their source function type only, and a
    /// function's own callable set not at all.
    relaxed: bool = false,
    /// Pairs of equal types, recorded once their group's instances are
    /// known.
    merges: std.ArrayList([2]Ref) = .empty,
    heads: std.ArrayList(Type.InstId) = .empty,
    decisions: std.ArrayList(Decision) = .empty,
    witness_queue: std.ArrayList(WitnessPair) = .empty,
    witness_seen: std.AutoHashMapUnmanaged([2]Probe, void) = .empty,
    probe_children: [2]ProbeChildren = .{ .{}, .{} },
    path_frames: std.ArrayList(PathFrame) = .empty,
    path_probes: std.ArrayList(Probe) = .empty,
    path_labels: std.ArrayList(u64) = .empty,
    path_children: ProbeChildren = .{},

    fn init(allocator: Allocator, program: *Ast.Program, images: ImageSource) Allocator.Error!Discovery {
        return .{ .allocator = allocator, .program = program, .images = images };
    }

    fn deinit(self: *Discovery) void {
        for (self.group_occs) |*list| list.deinit(self.allocator);
        self.allocator.free(self.group_occs);
        for (self.group_named) |*list| list.deinit(self.allocator);
        self.allocator.free(self.group_named);
        for (self.group_images) |*list| list.deinit(self.allocator);
        self.allocator.free(self.group_images);
        self.occ_seen.deinit(self.allocator);
        self.classified.deinit(self.allocator);
        self.assumed.deinit(self.allocator);
        self.assumed_occs.deinit(self.allocator);
        self.pending.deinit(self.allocator);
        self.trial_assumed.deinit(self.allocator);
        self.trial_assumed_occs.deinit(self.allocator);
        self.proven_equal.deinit(self.allocator);
        self.proven_unequal.deinit(self.allocator);
        self.merges.deinit(self.allocator);
        self.heads.deinit(self.allocator);
        for (self.decisions.items) |*decision| decision.deinit(self.allocator);
        self.decisions.deinit(self.allocator);
        self.witness_queue.deinit(self.allocator);
        self.witness_seen.deinit(self.allocator);
        for (&self.probe_children) |*children| children.deinit(self.allocator);
        self.path_frames.deinit(self.allocator);
        self.path_probes.deinit(self.allocator);
        self.path_labels.deinit(self.allocator);
        self.path_children.deinit(self.allocator);
    }

    fn table(self: *Discovery) *Table {
        return &self.program.instances;
    }

    fn poly(self: *Discovery) *const Ast.Polymorphism {
        return &self.program.poly;
    }

    fn types(self: *Discovery) *const Type.Store {
        return &self.program.types;
    }

    fn run(self: *Discovery) Allocator.Error!void {
        const allocator = self.allocator;
        const groups = self.program.binding_groups;
        const group_count = groups.count();
        const poly_ = self.poly();
        const t = self.table();
        const fn_count = self.program.lifted.fnCount();

        t.fn_count = @intCast(fn_count);
        t.first_symbol = self.program.lifted.next_symbol;
        t.census.groups = group_count;
        t.census.exprs = self.program.lifted.exprCount();
        t.census.instantiated_references = poly_.expr_insts.count();

        t.group_first_env = try allocator.alloc(u32, group_count);
        @memset(t.group_first_env, 0);
        t.group_classes = try allocator.alloc(u32, group_count);
        @memset(t.group_classes, 0);
        t.chain0 = try allocator.alloc(collections.OptionalU32, group_count);
        @memset(t.chain0, .none);
        t.image_starts = try allocator.alloc(u32, group_count);
        @memset(t.image_starts, 0);
        t.image_lens = try allocator.alloc(u32, group_count);
        @memset(t.image_lens, 0);
        t.copied = try allocator.alloc(?Copied, group_count);
        @memset(t.copied, null);
        try t.row_class.appendNTimes(allocator, .none, poly_.instantiations.items.len);
        t.group_positions = try allocator.alloc(u32, fn_count);
        @memset(t.group_positions, 0);
        try t.instances.append(allocator, undefined);
        for (0..group_count) |group_index| {
            for (groups.group(group_index), 0..) |fn_id, position| {
                t.group_positions[@backingInt(fn_id)] = @intCast(position);
            }
        }
        try t.fn_by_symbol.ensureTotalCapacity(allocator, @intCast(fn_count));
        for (0..fn_count) |index| {
            const fn_id: Lifted.FnId = @fromBackingInt(@as(u32, @intCast(index)));
            t.fn_by_symbol.putAssumeCapacity(self.program.lifted.getFn(fn_id).symbol, fn_id);
        }

        self.group_occs = try allocator.alloc(std.ArrayList(Occ), group_count);
        @memset(self.group_occs, .empty);
        self.group_named = try allocator.alloc(std.ArrayList(Occ), group_count);
        @memset(self.group_named, .empty);
        self.group_images = try allocator.alloc(std.ArrayList(Type.TypeVarId), group_count);
        @memset(self.group_images, .empty);
        for (0..self.types().varCount()) |index| {
            const ty: Type.TypeVarId = @fromBackingInt(@as(u32, @intCast(index)));
            const ty_content = self.types().get(ty);
            if (ty_content != .image) continue;
            try self.group_images[poly_.row(ty_content.image.inst).home].append(allocator, ty);
        }
        self.classified = try std.DynamicBitSetUnmanaged.initEmpty(allocator, group_count);
        for (0..group_count) |group_index| {
            if (poly_.schemes.items[group_index].isGeneric()) continue;
            t.row_class.items[group_index] = .some(0);
            self.classified.set(group_index);
        }
        self.rows_seen = group_count;
        try self.noteNewRows();

        var group_index = group_count;
        while (group_index > 0) {
            group_index -= 1;
            if (!poly_.schemes.items[group_index].isGeneric()) continue;
            t.census.generic_groups += 1;
            try self.visitGroup(@intCast(group_index));
        }

        // Every type a program view reads directly is expanded: what is
        // left delayed lives in the types of a group with an instance,
        // which every reader reads through that instance's row.
        var index: usize = 0;
        while (index < self.types().varCount()) : (index += 1) {
            const ty: Type.TypeVarId = @fromBackingInt(@as(u32, @intCast(index)));
            const ty_content = self.types().get(ty);
            if (ty_content != .image) continue;
            if (t.group_classes[poly_.row(ty_content.image.inst).home] != 0) continue;
            // A delayed read reads as the body type it stands for.
            if (t.canon.contains(.global(ty))) continue;
            try self.expandImage(ty);
        }
        try self.noteNewRows();

        // Every merge is made; point each merged type at its class's type.
        var entries = t.canon.iterator();
        while (entries.next()) |entry| entry.value_ptr.* = t.findCanon(entry.value_ptr.*);
        self.program.lifted.next_symbol = t.first_symbol + @as(u32, @intCast(t.spec_fns.items.len));
    }

    /// Give every instantiation row made since the last call its instance,
    /// or leave it for its group's visit. A base instantiation is an
    /// occurrence in the global environment; a chain denotes one.
    fn noteNewRows(self: *Discovery) Allocator.Error!void {
        const t = self.table();
        while (self.rows_seen < self.poly().instantiations.items.len) : (self.rows_seen += 1) {
            const inst: Type.InstId = @fromBackingInt(@as(u32, @intCast(self.rows_seen)));
            const row = self.poly().row(inst);
            if (t.row_class.items.len <= self.rows_seen) try t.row_class.appendNTimes(self.allocator, .none, self.rows_seen + 1 - t.row_class.items.len);
            const occ: Occ = .{ .row = inst, .env = .global };
            if (self.classified.isSet(row.group)) {
                t.row_class.items[self.rows_seen] = .some(t.classOf(try self.baseOcc(occ)));
            } else if (row.len == 1) {
                try self.addOcc(row.group, occ);
            } else {
                try self.group_named[row.group].append(self.allocator, occ);
            }
        }
    }

    fn addOcc(self: *Discovery, group: u32, occ: Occ) Allocator.Error!void {
        if ((try self.occ_seen.getOrPut(self.allocator, occ)).found_existing) return;
        try self.group_occs[group].append(self.allocator, occ);
    }

    /// The occurrence of a base instantiation `occ` denotes. A chain reads
    /// its head through the rest of it, so it is its head's occurrence
    /// under the instance the rest of it is assigned. Every group the chain
    /// reads through must be classified.
    fn baseOcc(self: *Discovery, occ: Occ) Allocator.Error!Occ {
        const t = self.table();
        const poly_ = self.poly();
        const row = poly_.row(occ.row);
        if (row.len <= 1) return occ;
        const outer = poly_.outer(occ.row).?;
        // In the global environment the rest of the chain is a row with its
        // instance already.
        if (occ.env == .global) if (t.row_class.items[@backingInt(outer)].get()) |class| {
            return t.occOf(self.program, row.head, t.classEnv(poly_.row(outer).group, class));
        };
        const base = self.heads.items.len;
        defer self.heads.shrinkRetainingCapacity(base);
        var current: ?Type.InstId = occ.row;
        while (current) |next| {
            try self.heads.append(self.allocator, poly_.row(next).head);
            current = poly_.outer(next);
        }
        var env = occ.env;
        var index = self.heads.items.len;
        while (true) {
            index -= 1;
            const head = self.heads.items[index];
            const head_occ = t.occOf(self.program, head, env);
            if (index == base) return head_occ;
            env = t.classEnv(poly_.row(head).group, t.classOf(head_occ));
        }
    }

    /// The chain the scheme nodes of `occ`'s group are read through at
    /// `occ`: its instantiation, read through the chain of the instance it
    /// is read under.
    fn occChain(self: *Discovery, occ: Occ) Allocator.Error!Type.InstId {
        const outer = self.table().envChain(self.poly().row(occ.row).home, occ.env) orelse return occ.row;
        return try self.images.compose(occ.row, outer);
    }

    /// The scheme node `node` read through `chain`. A type the chain was
    /// not wholly read through is a type of the group the rest of the chain
    /// instantiates, read under the instance that rest is assigned.
    fn chainImage(self: *Discovery, chain: Type.InstId, node: Type.TypeVarId) Allocator.Error!Ref {
        var unread: ?Type.InstId = null;
        const ty = try self.images.imageUnder(node, chain, &unread);
        const rest = unread orelse return .global(ty);
        try self.noteNewRows();
        const t = self.table();
        const row = self.poly().row(rest);
        const class = t.row_class.items[@backingInt(rest)].get() orelse return .global(ty);
        return .{ .ty = ty, .env = t.classEnv(row.group, class) };
    }

    /// `ref` resolved, with its content expanded if it was a delayed image.
    fn resolved(self: *Discovery, ref: Ref) Allocator.Error!Ref {
        const result = resolve(self.program, ref);
        if (self.types().get(result.ty) == .image) try self.expandImage(result.ty);
        return result;
    }

    /// Give the delayed image at `root` its content. A type of an earlier
    /// visited group that the content reads through the rest of a chain is
    /// that group's own type under the instance the rest is assigned, as it
    /// is for a row (`chainImage`); the content names it by a delayed read,
    /// which resolves to that type under that instance.
    fn expandImage(self: *Discovery, root: Type.TypeVarId) Allocator.Error!void {
        try self.images.expand(root);
        const reads = self.images.delayedReads();
        if (reads.items.len == 0) return;
        defer reads.clearRetainingCapacity();
        try self.noteNewRows();
        const t = self.table();
        for (reads.items) |read| {
            const class = t.row_class.items[@backingInt(read.rest)].get() orelse 0;
            const env = t.classEnv(self.poly().row(read.rest).group, class);
            try t.canon.put(self.allocator, .global(read.image), resolve(self.program, .{ .ty = read.ty, .env = env }));
        }
    }

    fn setClass(self: *Discovery, occ: Occ, class: u32) Allocator.Error!void {
        const t = self.table();
        if (occ.env == .global) {
            t.row_class.items[@backingInt(occ.row)] = .some(class);
        } else {
            try t.pair_class.put(self.allocator, occ, class);
        }
    }

    fn visitGroup(self: *Discovery, group: u32) Allocator.Error!void {
        const t = self.table();
        try self.noteNewRows();
        var reps: std.ArrayList(Occ) = .empty;
        defer reps.deinit(self.allocator);
        self.merges.clearRetainingCapacity();
        self.proven_equal.clearRetainingCapacity();
        self.proven_unequal.clearRetainingCapacity();

        // Every group a chain of this group reads through is classified
        // now, so each named occurrence denotes a known base occurrence.
        var aliases: std.ArrayList(Alias) = .empty;
        defer aliases.deinit(self.allocator);
        for (self.group_named[group].items) |named| {
            const base = try self.baseOcc(named);
            try self.addOcc(group, base);
            if (!std.meta.eql(named, base)) try aliases.append(self.allocator, .{ .named = named, .base = base });
        }
        self.group_named[group].clearAndFree(self.allocator);

        // Instances are numbered once every occurrence is placed, so
        // comparisons meet this group's occurrences as types, not as
        // numbered instances.
        var classes: std.ArrayList(u32) = .empty;
        defer classes.deinit(self.allocator);
        const occs = try self.allocator.dupe(Occ, self.group_occs[group].items);
        defer self.allocator.free(occs);
        if (occs.len == 1) {
            try reps.append(self.allocator, occs[0]);
            try classes.append(self.allocator, 0);
        } else if (occs.len > 1) {
            // An occurrence whose key no earlier one has starts an instance
            // of its own; the rest are sorted among their key's instances
            // (`placeOccurrence`).
            for (self.decisions.items) |*decision| decision.deinit(self.allocator);
            self.decisions.clearRetainingCapacity();
            var roots: std.AutoHashMapUnmanaged(u64, u32) = .empty;
            defer roots.deinit(self.allocator);
            for (occs) |occ| {
                const root = try roots.getOrPut(self.allocator, try self.occurrenceKey(group, occ));
                if (root.found_existing) {
                    try classes.append(self.allocator, try self.placeOccurrence(root.value_ptr.*, occ, &reps));
                } else {
                    const class: u32 = @intCast(reps.items.len);
                    root.value_ptr.* = try self.newLeaf(class);
                    try reps.append(self.allocator, occ);
                    try classes.append(self.allocator, class);
                }
            }
        }
        if (builtin.is_test) try self.expectFullScanClasses(group, occs, classes.items);
        for (occs, classes.items) |occ, class| try self.setClass(occ, class);
        for (aliases.items) |alias| try self.setClass(alias.named, t.classOf(alias.base));
        // The identity row reads the group's first instance, which for a
        // group nothing instantiated is its own types.
        t.row_class.items[@backingInt(Ast.Polymorphism.identity(group))] = .some(0);
        self.classified.set(group);
        // Comparing this group's occurrences read each through its chain,
        // which is a row of this group made while it was still unclassified.
        for (self.group_named[group].items) |named| try self.setClass(named, t.classOf(try self.baseOcc(named)));
        self.group_named[group].clearAndFree(self.allocator);
        if (reps.items.len == 0) {
            // Nothing instantiated the group, so it keeps its own types, and
            // the delayed images living in them expand in place.
            try self.images.open(group);
            return;
        }
        if (diagnostics.isSet(.lambda_solve_stats) and reps.items.len > 1) {
            // Relaxed comparisons decide a coarser equality, so what the
            // strict ones proved unequal does not carry over.
            self.proven_unequal.clearRetainingCapacity();
            self.relaxed = true;
            defer self.relaxed = false;
            for (reps.items[1..], 1..) |later, later_index| {
                for (reps.items[0..later_index]) |earlier| {
                    const merges_before = self.merges.items.len;
                    defer self.merges.shrinkRetainingCapacity(merges_before);
                    if (try self.instancesEqual(earlier, later)) {
                        t.census.identity_equal_instances += 1;
                        break;
                    }
                }
            }
        }
        t.census.instances += reps.items.len;
        t.census.max_instances = @max(t.census.max_instances, reps.items.len);

        // The first instance is what every type outside a further instance
        // reads.
        const first = reps.items[0];
        if (first.env != .global) Common.invariant("a group's first instance was not an instantiation its source made");
        t.chain0[group] = .some(@backingInt(try self.occChain(first)));
        if (reps.items.len > 1) {
            try self.addFurtherInstances(group, reps.items);
            try self.assignProcedures(group, reps.items);
        }

        for (self.merges.items) |pair| {
            const kept = t.findCanon(pair[0]);
            const merged = t.findCanon(pair[1]);
            if (!std.meta.eql(kept, merged)) try t.canon.put(self.allocator, merged, kept);
        }

        try self.addImageRows(group, reps.items.len);
        t.group_classes[group] = @intCast(reps.items.len);
        try self.noteNewRows();
    }

    /// Give each instance of `group` its row: what each scheme node, and
    /// each delayed image living in the group's types, reads as under the
    /// instance. A scheme node reads as its image under the instance's
    /// chain. So does a delayed image, which is read through the longer
    /// chain rather than expanded: under a further instance only when the
    /// instantiation it reads through is one the instance copies, and
    /// otherwise as the first instance reads it.
    fn addImageRows(self: *Discovery, group: u32, instance_count: usize) Allocator.Error!void {
        const t = self.table();
        const poly_ = self.poly();
        const scheme = poly_.schemes.items[group];
        var position: u32 = 0;
        for (poly_.schemeNodes(scheme)) |node| {
            try t.scheme_pos.put(self.allocator, self.types().root(node), .{ .group = group, .position = position });
            position += 1;
        }
        for (self.group_images[group].items) |image| {
            if (self.types().get(image) != .image) continue;
            const entry = try t.scheme_pos.getOrPut(self.allocator, image);
            if (entry.found_existing) continue;
            entry.value_ptr.* = .{ .group = group, .position = position };
            position += 1;
        }
        const scheme_len = scheme.nodes_len;
        const start = std.math.cast(u32, t.images.items.len) orelse return error.OutOfMemory;
        t.image_starts[group] = start;
        t.image_lens[group] = position;
        try t.images.appendNTimes(self.allocator, undefined, @as(usize, position) * instance_count);
        const copied: ?*const Copied = if (t.copied[group]) |*found| found else null;
        for (0..instance_count) |class| {
            const chain = t.envChain(group, t.classEnv(group, @intCast(class))).?;
            const row_start = start + @as(u32, @intCast(class)) * position;
            for (poly_.schemeNodes(scheme), 0..) |node, index| {
                const ref = try self.chainImage(chain, node);
                t.images.items[row_start + index] = ref;
            }
            for (self.group_images[group].items) |image| {
                const pos = t.scheme_pos.get(image) orelse continue;
                if (pos.group != group or pos.position < scheme_len) continue;
                const reads_instance = class == 0 or (copied != null and copied.?.insts.contains(poly_.row(self.types().get(image).image.inst).family));
                const ref = if (reads_instance) try self.chainImage(chain, image) else t.images.items[start + pos.position];
                t.images.items[row_start + pos.position] = ref;
            }
        }
    }

    /// Number `group`'s further instances, give each its spec functions,
    /// and add the occurrences its bodies name to the groups they
    /// instantiate, in the order the bodies and types name them.
    fn addFurtherInstances(self: *Discovery, group: u32, reps: []const Occ) Allocator.Error!void {
        const t = self.table();
        const fns = self.program.binding_groups.group(group);
        var region = try Region.init(self, group);
        defer region.deinit(self.allocator);

        t.group_first_env[group] = @intCast(t.instances.items.len);
        for (reps[1..], 1..) |rep, class| {
            const first_fn: u32 = @intCast(t.specFnCount());
            const env: Env = @fromBackingInt(@as(u32, @intCast(t.instances.items.len)));
            const chain = try self.occChain(rep);
            try t.instances.append(self.allocator, .{ .group = group, .class = @intCast(class), .rep = rep, .chain = chain, .first_fn = first_fn });
            for (fns, 0..) |fn_id, position| try t.spec_fns.append(self.allocator, .{
                .source = fn_id,
                .env = env,
                .procedure = @fromBackingInt(first_fn + @as(u32, @intCast(position))),
            });
        }
        t.census.instance_fns += (reps.len - 1) * fns.len;
        t.census.instance_exprs += (reps.len - 1) * region.exprs.items.len;

        const order = try region.copyOrder(self);
        defer self.allocator.free(order);
        t.copied[group] = .{ .types = region.copied, .insts = region.copied_insts };
        region.copied = .empty;
        region.copied_insts = .empty;
        for (1..reps.len) |class| {
            const env = t.classEnv(group, @intCast(class));
            for (order) |inst| {
                const row = self.poly().instantiations.items[@backingInt(inst)];
                // Groups are visited callers first, so the named group is
                // classified later, and this occurrence with it.
                if (self.classified.isSet(row.group)) Common.invariant("a further instance named an instantiation of an already classified group");
                try self.group_named[row.group].append(self.allocator, .{ .row = inst, .env = env });
            }
        }
    }

    /// Record, for each function of `group` at each of its further
    /// instances, the first instance at which the function lowers to the
    /// same procedure. Procedure identity (`proc_identity.zig`) renders a
    /// specialization from its source and its signature: its arguments, its
    /// result and its own captures, with erased callables compared by their
    /// source function type only. So two instances that differ only in an
    /// erased callable's members are one procedure, called from both
    /// instances' call sites, and whoever counts the uses of a procedure
    /// counts them over every spec function that stands for it.
    fn assignProcedures(self: *Discovery, group: u32, reps: []const Occ) Allocator.Error!void {
        const t = self.table();
        const fns = self.program.binding_groups.group(group);
        self.relaxed = true;
        defer self.relaxed = false;
        var buckets: std.AutoHashMapUnmanaged(u64, std.ArrayList(u32)) = .empty;
        defer {
            var lists = buckets.valueIterator();
            while (lists.next()) |list| list.deinit(self.allocator);
            buckets.deinit(self.allocator);
        }
        for (fns, 0..) |fn_id, position| {
            var lists = buckets.valueIterator();
            while (lists.next()) |list| list.clearRetainingCapacity();
            for (reps, 0..) |rep, class| {
                const bucket = try buckets.getOrPut(self.allocator, try self.procedureKey(rep, fn_id, position));
                if (!bucket.found_existing) bucket.value_ptr.* = .empty;
                const same: ?u32 = for (bucket.value_ptr.items) |earlier| {
                    const merges_before = self.merges.items.len;
                    defer self.merges.shrinkRetainingCapacity(merges_before);
                    if (try self.fnProceduresEqual(reps[earlier], rep, fn_id, position)) break earlier;
                } else null;
                if (same) |earlier| {
                    const spec = t.specFn(fn_id, t.classEnv(group, @intCast(class)));
                    t.spec_fns.items[@backingInt(spec) - t.fn_count].procedure = t.specFn(fn_id, t.classEnv(group, earlier));
                } else {
                    try bucket.value_ptr.append(self.allocator, @intCast(class));
                }
            }
        }
    }

    /// Necessary conditions for two occurrences to give the function at
    /// `position` one procedure: each signature type's outer constructor,
    /// the lambdas of a callable set, an erased callable's source function
    /// type, and how many captures the function's own member carries.
    /// `fnProceduresEqual` decides the rest.
    fn procedureKey(self: *Discovery, occ: Occ, fn_id: Lifted.FnId, position: usize) Allocator.Error!u64 {
        const store = self.types();
        const fn_ref = try self.fnSignature(try self.occChain(occ), occ.row, position);
        const signature = store.get(fn_ref.ty).func;
        var hash = std.hash.Wyhash.init(0);
        for (0..signature.args.count()) |index| try self.hashProcedureKeyType(&hash, .{ .ty = store.spanItem(signature.args, index), .env = fn_ref.env });
        try self.hashProcedureKeyType(&hash, .{ .ty = signature.ret, .env = fn_ref.env });
        const captures = try self.ownCaptures(.{ .ty = signature.callable, .env = fn_ref.env }, self.program.lifted.getFn(fn_id).symbol);
        std.hash.autoHash(&hash, if (captures) |own| own.span.count() else std.math.maxInt(usize));
        return hash.final();
    }

    fn hashProcedureKeyType(self: *Discovery, hash: *std.hash.Wyhash, ref: Ref) Allocator.Error!void {
        const resolved_ref = try self.resolved(ref);
        const value = self.types().get(resolved_ref.ty);
        std.hash.autoHash(hash, std.meta.activeTag(value));
        switch (value) {
            .lambda_set => |members| {
                // Multiplicity of a lambda is not a discriminator: members
                // at equivalent instantiations count once (`membersMatch`).
                var i: usize = 0;
                while (i < members.count()) {
                    std.hash.autoHash(hash, self.types().memberItem(members, i).lambda);
                    i = lambdaRunEnd(self.types(), members, i);
                }
            },
            .erased => |erased| hash.update(&erased.source_fn_ty.bytes),
            .link, .unbound, .primitive, .named, .record, .tuple, .tag_union, .list, .box, .func, .zst, .hole, .mono, .image => {},
        }
    }

    /// Whether the function at `position` of the group `rep` and `other`
    /// instantiate has signatures procedure identity renders alike. Runs
    /// with `relaxed` set; the caller takes back the merges it records.
    fn fnProceduresEqual(self: *Discovery, rep: Occ, other: Occ, fn_id: Lifted.FnId, position: usize) Allocator.Error!bool {
        self.assumed.clearRetainingCapacity();
        self.assumed_occs.clearRetainingCapacity();
        self.pending.clearRetainingCapacity();
        if (!try self.pushIdentityRoot(try self.occChain(rep), rep.row, try self.occChain(other), fn_id, position)) return false;
        return try self.drain(0);
    }

    // Equality of occurrences as infinite types.

    /// Equal occurrences agree on every scheme node's outer constructor and
    /// on the lambda symbols in each callable set. Index those necessary
    /// conditions once per occurrence; captures, nested types, instantiations
    /// and hash collisions are still decided by `instancesEqual`.
    fn occurrenceKey(self: *Discovery, group: u32, occ: Occ) Allocator.Error!u64 {
        const chain = try self.occChain(occ);
        const poly_ = self.poly();
        var hash = std.hash.Wyhash.init(0);
        for (poly_.schemeNodes(poly_.schemes.items[group])) |node| {
            const ref = try self.resolved(try self.chainImage(chain, node));
            const value = self.types().get(ref.ty);
            std.hash.autoHash(&hash, std.meta.activeTag(value));
            const members = switch (value) {
                .lambda_set => |span| span,
                .erased => |erased| erased.members,
                .link, .unbound, .primitive, .named, .record, .tuple, .tag_union, .list, .box, .func, .zst, .hole, .mono, .image => continue,
            };
            // Multiplicity of a lambda is not a discriminator: members at
            // equivalent instantiations count once (`membersMatch`).
            var i: usize = 0;
            while (i < members.count()) {
                std.hash.autoHash(&hash, self.types().memberItem(members, i).lambda);
                i = lambdaRunEnd(self.types(), members, i);
            }
        }
        return hash.final();
    }

    /// Whether `rep` and `other`, two occurrences of one group's
    /// instantiations, give every scheme node equal images. Each pair of
    /// types compared is assumed equal while its parts are compared, so
    /// cycles close; any difference outside a member trial
    /// (`memberTrial`) fails the whole comparison, so success means the
    /// assumed pairs are a bisimulation. On success the pairs it
    /// related are appended to `merges`.
    fn instancesEqual(self: *Discovery, rep: Occ, other: Occ) Allocator.Error!bool {
        self.assumed.clearRetainingCapacity();
        self.assumed_occs.clearRetainingCapacity();
        self.pending.clearRetainingCapacity();
        if (self.relaxed) {
            if (!try self.pushIdentityRoots(rep, other)) return false;
        } else if (!try self.pushOccPair(rep, other)) return false;
        return try self.drain(0);
    }

    /// Compare the pending pairs above `base` and every pair they lead to.
    fn drain(self: *Discovery, base: usize) Allocator.Error!bool {
        while (self.pending.items.len > base) {
            const pair = self.pending.pop().?;
            const a = try self.resolved(pair[0]);
            const b = try self.resolved(pair[1]);
            if (std.meta.eql(a, b)) continue;
            if (self.proven_equal.count() != 0 and std.meta.eql(self.provenClass(a), self.provenClass(b))) continue;
            const entry = try self.assumed.getOrPut(self.allocator, .{ a, b });
            if (entry.found_existing) continue;
            if (self.trial_depth != 0) try self.trial_assumed.append(self.allocator, .{ a, b });
            self.table().census.compared_pairs += 1;
            if (!try self.contentsMatch(a, b)) return false;
            try self.merges.append(self.allocator, .{ a, b });
        }
        return true;
    }

    /// The representative of the types earlier comparisons of this group's
    /// occurrences showed equal to `ref`.
    fn provenClass(self: *Discovery, ref: Ref) Ref {
        var current = ref;
        while (self.proven_equal.get(current)) |parent| current = parent;
        return current;
    }

    fn proveEqual(self: *Discovery, a: Ref, b: Ref) Allocator.Error!void {
        const kept = self.provenClass(a);
        const joined = self.provenClass(b);
        if (!std.meta.eql(kept, joined)) try self.proven_equal.put(self.allocator, joined, kept);
    }

    fn pushOccPair(self: *Discovery, a: Occ, b: Occ) Allocator.Error!bool {
        if (std.meta.eql(a, b)) return true;
        const poly_ = self.poly();
        const row_a = poly_.instantiations.items[@backingInt(a.row)];
        const row_b = poly_.instantiations.items[@backingInt(b.row)];
        if (row_a.group != row_b.group) return false;
        // A classified group's occurrences compare by instance; until then
        // they compare by their images.
        if (self.classified.isSet(row_a.group)) {
            try self.noteNewRows();
            const t = self.table();
            return t.classOf(try self.baseOcc(a)) == t.classOf(try self.baseOcc(b));
        }
        if (poly_.isIdentity(a.row) or poly_.isIdentity(b.row)) return false;
        const entry = try self.assumed_occs.getOrPut(self.allocator, .{ a, b });
        if (entry.found_existing) return true;
        if (self.trial_depth != 0) try self.trial_assumed_occs.append(self.allocator, .{ a, b });
        // Every scheme node's image, not only the function types': a set
        // can hold two members of one lambda at two instantiations, so the
        // path from a function type to a member's captures does not single
        // out one instantiation's captures.
        const chain_a = try self.occChain(a);
        const chain_b = try self.occChain(b);
        if (chain_a == chain_b) return true;
        for (poly_.schemeNodes(poly_.schemes.items[row_a.group])) |node| {
            const image_a = try self.chainImage(chain_a, node);
            const image_b = try self.chainImage(chain_b, node);
            try self.pending.append(self.allocator, .{ image_a, image_b });
        }
        return true;
    }

    /// The parts of two occurrences' function types a procedure identity
    /// renders: arguments, results and the function's own captures, not its
    /// own callable set.
    fn pushIdentityRoots(self: *Discovery, a: Occ, b: Occ) Allocator.Error!bool {
        const row = self.poly().instantiations.items[@backingInt(a.row)];
        const chain_a = try self.occChain(a);
        const chain_b = try self.occChain(b);
        for (self.program.binding_groups.group(row.group), 0..) |fn_id, position| {
            if (!try self.pushIdentityRoot(chain_a, a.row, chain_b, fn_id, position)) return false;
        }
        return true;
    }

    /// The signature of the function at `position` of the group `row`
    /// instantiates, read through `chain`.
    fn fnSignature(self: *Discovery, chain: Type.InstId, row: Type.InstId, position: usize) Allocator.Error!Ref {
        const poly_ = self.poly();
        const scheme = poly_.schemes.items[poly_.instantiations.items[@backingInt(row)].group];
        const root = poly_.fn_roots.items[scheme.fn_roots_start + position];
        return try self.resolved(try self.chainImage(chain, poly_.schemeNodes(scheme)[root]));
    }

    /// Push the parts of the signature of the function at `position` that
    /// procedure identity renders, read through `chain_a` and `chain_b`.
    fn pushIdentityRoot(self: *Discovery, chain_a: Type.InstId, row: Type.InstId, chain_b: Type.InstId, fn_id: Lifted.FnId, position: usize) Allocator.Error!bool {
        const store = self.types();
        const left_ref = try self.fnSignature(chain_a, row, position);
        const right_ref = try self.fnSignature(chain_b, row, position);
        const left = store.get(left_ref.ty).func;
        const right = store.get(right_ref.ty).func;
        if (!try self.pushSpanPairs(left.args, left_ref.env, right.args, right_ref.env)) return false;
        try self.pending.append(self.allocator, .{ .{ .ty = left.ret, .env = left_ref.env }, .{ .ty = right.ret, .env = right_ref.env } });
        const symbol = self.program.lifted.getFn(fn_id).symbol;
        const left_captures = try self.ownCaptures(.{ .ty = left.callable, .env = left_ref.env }, symbol) orelse return false;
        const right_captures = try self.ownCaptures(.{ .ty = right.callable, .env = right_ref.env }, symbol) orelse return false;
        if (left_captures.span.count() != right_captures.span.count()) return false;
        for (0..left_captures.span.count()) |index| {
            try self.pending.append(self.allocator, .{
                .{ .ty = store.captureItem(left_captures.span, index).ty, .env = left_captures.env },
                .{ .ty = store.captureItem(right_captures.span, index).ty, .env = right_captures.env },
            });
        }
        return true;
    }

    const EnvSpan = struct { span: Type.Span, env: Env };

    fn ownCaptures(self: *Discovery, callable: Ref, symbol: Common.Symbol) Allocator.Error!?EnvSpan {
        const store = self.types();
        const resolved_ref = try self.resolved(callable);
        const callable_content = store.get(resolved_ref.ty);
        const members = if (callable_content == .lambda_set) callable_content.lambda_set else if (callable_content == .erased) callable_content.erased.members else return null;
        for (0..members.count()) |index| {
            const member = store.memberItem(members, index);
            if (member.lambda == symbol) return .{ .span = member.captures, .env = resolved_ref.env };
        }
        return null;
    }

    fn pushSpanPairs(self: *Discovery, a: Type.Span, a_env: Env, b: Type.Span, b_env: Env) Allocator.Error!bool {
        if (a.count() != b.count()) return false;
        const store = self.types();
        for (0..a.count()) |index| {
            try self.pending.append(self.allocator, .{ .{ .ty = store.spanItem(a, index), .env = a_env }, .{ .ty = store.spanItem(b, index), .env = b_env } });
        }
        return true;
    }

    fn pushPair(self: *Discovery, a: Type.TypeVarId, a_env: Env, b: Type.TypeVarId, b_env: Env) Allocator.Error!void {
        try self.pending.append(self.allocator, .{ .{ .ty = a, .env = a_env }, .{ .ty = b, .env = b_env } });
    }

    fn contentsMatch(self: *Discovery, a: Ref, b: Ref) Allocator.Error!bool {
        const store = self.types();
        const left = store.get(a.ty);
        const right = store.get(b.ty);
        if (!contentsMatchLocally(store, left, right, self.relaxed)) return false;
        switch (left) {
            .link, .unbound, .mono, .image, .zst, .hole, .primitive => {},
            .list => |elem| try self.pushPair(elem, a.env, right.list, b.env),
            .box => |elem| try self.pushPair(elem, a.env, right.box, b.env),
            .tuple => |items| return try self.pushSpanPairs(items, a.env, right.tuple, b.env),
            .func => |func| {
                if (!try self.pushSpanPairs(func.args, a.env, right.func.args, b.env)) return false;
                try self.pushPair(func.callable, a.env, right.func.callable, b.env);
                try self.pushPair(func.ret, a.env, right.func.ret, b.env);
            },
            .record => |fields| {
                const other = right.record;
                for (0..fields.count()) |index| {
                    const lf = store.fieldItem(fields, index);
                    const rf = store.fieldItem(other, index);
                    try self.pushPair(lf.ty, a.env, rf.ty, b.env);
                    if (lf.value_ty.get()) |value| try self.pushPair(value, a.env, rf.value_ty.get().?, b.env);
                }
            },
            .tag_union => |tags| {
                const other = right.tag_union;
                for (0..tags.count()) |index| {
                    if (!try self.pushSpanPairs(store.tagItem(tags, index).payloads, a.env, store.tagItem(other, index).payloads, b.env)) return false;
                }
            },
            .named => |named| {
                const other = right.named;
                if (!try self.pushSpanPairs(named.args, a.env, other.args, b.env)) return false;
                if (named.backing.get()) |backing| try self.pushPair(backing.ty, a.env, other.backing.get().?.ty, b.env);
                for (0..named.declared_order.count()) |index| {
                    switch (store.declaredFieldItem(named.declared_order, index)) {
                        .named => {},
                        .padding => |padding| try self.pushPair(padding, a.env, store.declaredFieldItem(other.declared_order, index).padding, b.env),
                    }
                }
            },
            .lambda_set => |members| return try self.membersMatch(members, a.env, right.lambda_set, b.env),
            .erased => |erased| {
                if (self.relaxed) return true;
                const other = right.erased;
                if (erased.abi_fn) |abi_fn| try self.pushPair(abi_fn, a.env, other.abi_fn.?, b.env);
                return try self.membersMatch(erased.members, a.env, other.members, b.env);
            },
        }
        return true;
    }

    // Sorting a group's occurrences by where they differ.

    /// Checks `classes` against comparing each of `occs` with every instance
    /// of its `occurrenceKey` found before it and taking the first equal
    /// one, which the decision tree must agree with exactly. The comparisons
    /// it makes leave no merges and no counts behind.
    fn expectFullScanClasses(self: *Discovery, group: u32, occs: []const Occ, classes: []const u32) Allocator.Error!void {
        if (occs.len < 2) return;
        const t = self.table();
        const census = t.census;
        defer t.census = census;
        var reps: std.ArrayList(Occ) = .empty;
        defer reps.deinit(self.allocator);
        var buckets: std.AutoHashMapUnmanaged(u64, std.ArrayList(u32)) = .empty;
        defer {
            var lists = buckets.valueIterator();
            while (lists.next()) |list| list.deinit(self.allocator);
            buckets.deinit(self.allocator);
        }
        for (occs, classes) |occ, class| {
            const bucket = try buckets.getOrPut(self.allocator, try self.occurrenceKey(group, occ));
            if (!bucket.found_existing) bucket.value_ptr.* = .empty;
            const full_scan_class = for (bucket.value_ptr.items) |candidate| {
                const merges_before = self.merges.items.len;
                const equal = try self.instancesEqual(reps.items[candidate], occ);
                self.merges.shrinkRetainingCapacity(merges_before);
                if (equal) break candidate;
            } else new: {
                const candidate: u32 = @intCast(reps.items.len);
                try bucket.value_ptr.append(self.allocator, candidate);
                try reps.append(self.allocator, occ);
                break :new candidate;
            };
            if (full_scan_class != class) Common.invariant("lambda-set instance discovery's decision tree disagreed with comparing every instance of a key");
        }
    }

    /// The class of `occ` among the instances under `root`, a decision of
    /// one `occurrenceKey`: the instance it equals, or a new instance
    /// appended to `reps`. A leaf's instances are compared in turn; when
    /// none equals `occ`, a path telling `occ` from the first of them splits
    /// the leaf, so a later occurrence follows its label to its candidates.
    fn placeOccurrence(self: *Discovery, root: u32, occ: Occ, reps: *std.ArrayList(Occ)) Allocator.Error!u32 {
        const t = self.table();
        var at = root;
        while (true) {
            switch (self.decisions.items[at]) {
                .split => |split| {
                    const label = try self.pathLabel(.{ .occ = occ }, split.path);
                    const entry = try self.decisions.items[at].split.children.getOrPut(self.allocator, label);
                    if (entry.found_existing) {
                        at = entry.value_ptr.*;
                        continue;
                    }
                    // No instance under this split reads `occ`'s label.
                    const class: u32 = @intCast(reps.items.len);
                    entry.value_ptr.* = try self.newLeaf(class);
                    try reps.append(self.allocator, occ);
                    return class;
                },
                .leaf => |leaf| {
                    for (leaf.items) |class| {
                        const merges_before = self.merges.items.len;
                        t.census.instance_comparisons += 1;
                        if (try self.instancesEqual(reps.items[class], occ)) {
                            for (self.merges.items[merges_before..]) |pair| try self.proveEqual(pair[0], pair[1]);
                            return class;
                        }
                        self.merges.shrinkRetainingCapacity(merges_before);
                    }
                    const class: u32 = @intCast(reps.items.len);
                    try reps.append(self.allocator, occ);
                    const path = try self.witnessPath(reps.items[leaf.items[0]], occ) orelse {
                        try self.decisions.items[at].leaf.append(self.allocator, class);
                        return class;
                    };
                    errdefer self.allocator.free(path);
                    var children: std.AutoHashMapUnmanaged(u64, u32) = .empty;
                    errdefer children.deinit(self.allocator);
                    for (leaf.items) |leaf_class| try self.sortUnder(&children, leaf_class, try self.pathLabel(.{ .occ = reps.items[leaf_class] }, path));
                    try self.sortUnder(&children, class, try self.pathLabel(.{ .occ = occ }, path));
                    self.decisions.items[at].deinit(self.allocator);
                    self.decisions.items[at] = .{ .split = .{ .path = path, .children = children } };
                    return class;
                },
            }
        }
    }

    fn newLeaf(self: *Discovery, class: u32) Allocator.Error!u32 {
        const at: u32 = @intCast(self.decisions.items.len);
        var classes: std.ArrayList(u32) = .empty;
        try classes.append(self.allocator, class);
        errdefer classes.deinit(self.allocator);
        try self.decisions.append(self.allocator, .{ .leaf = classes });
        return at;
    }

    fn sortUnder(self: *Discovery, children: *std.AutoHashMapUnmanaged(u64, u32), class: u32, label: u64) Allocator.Error!void {
        const entry = try children.getOrPut(self.allocator, label);
        if (entry.found_existing) {
            try self.decisions.items[entry.value_ptr.*].leaf.append(self.allocator, class);
        } else {
            entry.value_ptr.* = try self.newLeaf(class);
        }
    }

    /// A path from `rep` and `occ` to a pair of probes with different
    /// labels, found by walking the two in step as `instancesEqual` does,
    /// nearest pairs first. The walk enters a lambda's members only where
    /// each side holds the lambda once, the one pairing of them; with none
    /// to try, it finds no path.
    fn witnessPath(self: *Discovery, rep: Occ, occ: Occ) Allocator.Error!?[]u32 {
        const queue = &self.witness_queue;
        queue.clearRetainingCapacity();
        self.witness_seen.clearRetainingCapacity();
        try queue.append(self.allocator, .{ .a = .{ .occ = rep }, .b = .{ .occ = occ }, .parent = std.math.maxInt(u32), .step = 0 });
        var at: u32 = 0;
        while (at < queue.items.len) : (at += 1) {
            const pair = queue.items[at];
            if (std.meta.eql(pair.a, pair.b)) continue;
            if ((try self.witness_seen.getOrPut(self.allocator, .{ pair.a, pair.b })).found_existing) continue;
            if (try self.probeLabel(pair.a) != try self.probeLabel(pair.b)) {
                var len: usize = 0;
                var walk = at;
                while (queue.items[walk].parent != std.math.maxInt(u32)) : (walk = queue.items[walk].parent) len += 1;
                const path = try self.allocator.alloc(u32, len);
                walk = at;
                while (len > 0) : (walk = queue.items[walk].parent) {
                    len -= 1;
                    path[len] = queue.items[walk].step;
                }
                return path;
            }
            // Equal labels with different shapes are a collision, and lead
            // nowhere.
            if (!self.probesMatchLocally(pair.a, pair.b)) continue;
            const left = &self.probe_children[0];
            const right = &self.probe_children[1];
            left.clear();
            right.clear();
            try self.probeChildren(pair.a, left);
            try self.probeChildren(pair.b, right);
            for (left.ordered.items, right.ordered.items, 0..) |a, b, index| {
                try queue.append(self.allocator, .{ .a = a, .b = b, .parent = at, .step = @intCast(index) });
            }
            var left_start: usize = 0;
            var right_start: usize = 0;
            for (left.run_lens.items, right.run_lens.items, 0..) |left_len, right_len, run_index| {
                if (left_len == 1 and right_len == 1) try queue.append(self.allocator, .{
                    .a = left.members.items[left_start],
                    .b = right.members.items[right_start],
                    .parent = at,
                    .step = @intCast(left.ordered.items.len + run_index),
                });
                left_start += left_len;
                right_start += right_len;
            }
        }
        return null;
    }

    /// What `probe` reads along `path`: its label, then what the child the
    /// step names reads along the rest. A step past the ordered children
    /// names a run of members, which reads the set of what its members
    /// read, as `membersMatch` compares runs. Equal probes read equal labels.
    fn pathLabel(self: *Discovery, probe: Probe, path: []const u32) Allocator.Error!u64 {
        const frames = &self.path_frames;
        const labels = &self.path_labels;
        frames.clearRetainingCapacity();
        self.path_probes.clearRetainingCapacity();
        labels.clearRetainingCapacity();
        try self.pushPathFrame(probe, path, 0);
        while (true) {
            const top = &frames.items[frames.items.len - 1];
            if (top.next < top.probes_len) {
                const child = self.path_probes.items[top.probes_start + top.next];
                const child_depth = top.depth + 1;
                top.next += 1;
                try self.pushPathFrame(child, path, child_depth);
                continue;
            }
            const frame = frames.pop().?;
            const read = labels.items[frame.labels_start..];
            std.mem.sortUnstable(u64, read, {}, std.sort.asc(u64));
            var hash = std.hash.Wyhash.init(0);
            std.hash.autoHash(&hash, frame.own);
            for (read, 0..) |label, index| {
                if (index != 0 and read[index - 1] == label) continue;
                std.hash.autoHash(&hash, label);
            }
            labels.shrinkRetainingCapacity(frame.labels_start);
            self.path_probes.shrinkRetainingCapacity(frame.probes_start);
            if (frames.items.len == 0) return hash.final();
            try labels.append(self.allocator, hash.final());
        }
    }

    /// Starts reading `probe`, `depth` steps along `path`: its own label,
    /// and the children the next step names.
    fn pushPathFrame(self: *Discovery, probe: Probe, path: []const u32, depth: u32) Allocator.Error!void {
        const probes = &self.path_probes;
        var frame: PathFrame = .{
            .own = try self.probeLabel(probe),
            .depth = depth,
            .probes_start = @intCast(probes.items.len),
            .labels_start = @intCast(self.path_labels.items.len),
        };
        if (depth < path.len) {
            const children = &self.path_children;
            children.clear();
            try self.probeChildren(probe, children);
            const step = path[depth];
            if (step < children.ordered.items.len) {
                try probes.append(self.allocator, children.ordered.items[step]);
            } else {
                const run_index = step - children.ordered.items.len;
                if (run_index < children.run_lens.items.len) {
                    var start: usize = 0;
                    for (children.run_lens.items[0..run_index]) |len| start += len;
                    try probes.appendSlice(self.allocator, children.members.items[start..][0..children.run_lens.items[run_index]]);
                }
            }
            frame.probes_len = @intCast(probes.items.len - frame.probes_start);
        }
        try self.path_frames.append(self.allocator, frame);
    }

    /// The probes `instancesEqual` compares `probe`'s parts as, in the
    /// order it pairs them.
    fn probeChildren(self: *Discovery, probe: Probe, children: *ProbeChildren) Allocator.Error!void {
        const store = self.types();
        switch (probe) {
            .occ => |occ| {
                const poly_ = self.poly();
                const row = poly_.instantiations.items[@backingInt(occ.row)];
                // A classified group's occurrence, or an identity one, is
                // compared whole (`pushOccPair`).
                if (self.classified.isSet(row.group) or poly_.isIdentity(occ.row)) return;
                const chain = try self.occChain(occ);
                for (poly_.schemeNodes(poly_.schemes.items[row.group])) |node| {
                    try children.ordered.append(self.allocator, .{ .ty = try self.resolved(try self.chainImage(chain, node)) });
                }
            },
            .member => |at| {
                const member = store.memberItem(callableMembers(store, at.set), at.index);
                try children.ordered.append(self.allocator, .{ .occ = self.table().occOf(self.program, member.inst, at.set.env) });
                for (0..member.captures.count()) |index| {
                    try self.appendTy(&children.ordered, store.captureItem(member.captures, index).ty, at.set.env);
                }
            },
            .ty => |ref| {
                const env = ref.env;
                const ordered = &children.ordered;
                switch (store.get(ref.ty)) {
                    .link, .unbound, .mono, .image, .zst, .hole, .primitive => {},
                    .list => |elem| try self.appendTy(ordered, elem, env),
                    .box => |elem| try self.appendTy(ordered, elem, env),
                    .tuple => |items| try self.appendSpan(ordered, items, env),
                    .func => |func| {
                        try self.appendSpan(ordered, func.args, env);
                        try self.appendTy(ordered, func.callable, env);
                        try self.appendTy(ordered, func.ret, env);
                    },
                    .record => |fields| for (0..fields.count()) |index| {
                        const field = store.fieldItem(fields, index);
                        try self.appendTy(ordered, field.ty, env);
                        if (field.value_ty.get()) |value| try self.appendTy(ordered, value, env);
                    },
                    .tag_union => |tags| for (0..tags.count()) |index| {
                        try self.appendSpan(ordered, store.tagItem(tags, index).payloads, env);
                    },
                    .named => |named| {
                        try self.appendSpan(ordered, named.args, env);
                        if (named.backing.get()) |backing| try self.appendTy(ordered, backing.ty, env);
                        for (0..named.declared_order.count()) |index| switch (store.declaredFieldItem(named.declared_order, index)) {
                            .named => {},
                            .padding => |padding| try self.appendTy(ordered, padding, env),
                        };
                    },
                    .lambda_set => |members| try self.appendRuns(children, ref, members),
                    .erased => |erased| {
                        if (erased.abi_fn) |abi_fn| try self.appendTy(ordered, abi_fn, env);
                        try self.appendRuns(children, ref, erased.members);
                    },
                }
            },
        }
    }

    fn appendTy(self: *Discovery, list: *std.ArrayList(Probe), ty: Type.TypeVarId, env: Env) Allocator.Error!void {
        try list.append(self.allocator, .{ .ty = try self.resolved(.{ .ty = ty, .env = env }) });
    }

    fn appendSpan(self: *Discovery, list: *std.ArrayList(Probe), items: Type.Span, env: Env) Allocator.Error!void {
        for (0..items.count()) |index| try self.appendTy(list, self.types().spanItem(items, index), env);
    }

    fn appendRuns(self: *Discovery, children: *ProbeChildren, set: Ref, members: Type.Span) Allocator.Error!void {
        var start: usize = 0;
        while (start < members.count()) {
            const end = lambdaRunEnd(self.types(), members, start);
            for (start..end) |index| try children.members.append(self.allocator, .{ .member = .{ .set = set, .index = @intCast(index) } });
            try children.run_lens.append(self.allocator, @intCast(end - start));
            start = end;
        }
    }

    fn callableMembers(store: *const Type.Store, set: Ref) Type.Span {
        return switch (store.get(set.ty)) {
            .lambda_set => |span| span,
            .erased => |erased| erased.members,
            .link, .unbound, .primitive, .named, .record, .tuple, .tag_union, .list, .box, .func, .zst, .hole, .mono, .image => Common.invariant("a lambda-set member's set was not a callable set"),
        };
    }

    /// A hash of what `probe` holds apart from its children, which probes
    /// `instancesEqual` finds equal share.
    fn probeLabel(self: *Discovery, probe: Probe) Allocator.Error!u64 {
        var hash = std.hash.Wyhash.init(0);
        std.hash.autoHash(&hash, std.meta.activeTag(probe));
        switch (probe) {
            .occ => |occ| {
                const poly_ = self.poly();
                const group = poly_.instantiations.items[@backingInt(occ.row)].group;
                std.hash.autoHash(&hash, group);
                if (self.classified.isSet(group)) {
                    try self.noteNewRows();
                    std.hash.autoHash(&hash, self.table().classOf(try self.baseOcc(occ)));
                } else if (poly_.isIdentity(occ.row)) {
                    // Equal only to itself.
                    std.hash.autoHash(&hash, occ);
                }
            },
            .member => |at| {
                const store = self.types();
                const member = store.memberItem(callableMembers(store, at.set), at.index);
                std.hash.autoHash(&hash, member.lambda);
                std.hash.autoHash(&hash, member.captures.count());
            },
            .ty => |ref| {
                const store = self.types();
                const value = store.get(ref.ty);
                std.hash.autoHash(&hash, std.meta.activeTag(value));
                switch (value) {
                    // Equal only to itself.
                    .link, .unbound, .mono, .image => std.hash.autoHash(&hash, ref),
                    .zst, .hole, .list, .box => {},
                    .primitive => |primitive| std.hash.autoHash(&hash, primitive),
                    .tuple => |items| std.hash.autoHash(&hash, items.count()),
                    .func => |func| std.hash.autoHash(&hash, func.args.count()),
                    .record => |fields| for (0..fields.count()) |index| {
                        const field = store.fieldItem(fields, index);
                        std.hash.autoHash(&hash, field.name);
                        std.hash.autoHash(&hash, field.value_ty.get() == null);
                    },
                    .tag_union => |tags| for (0..tags.count()) |index| {
                        const tag = store.tagItem(tags, index);
                        std.hash.autoHash(&hash, tag.name);
                        std.hash.autoHash(&hash, tag.payloads.count());
                    },
                    .named => |named| {
                        std.hash.autoHash(&hash, named.named_type);
                        std.hash.autoHash(&hash, named.def);
                        std.hash.autoHash(&hash, named.kind);
                        std.hash.autoHash(&hash, named.args.count());
                        std.hash.autoHash(&hash, named.declared_order.count());
                    },
                    .lambda_set => |members| hashLambdas(store, &hash, members),
                    .erased => |erased| {
                        std.hash.autoHash(&hash, erased.source_fn_ty.bytes);
                        std.hash.autoHash(&hash, erased.abi_fn == null);
                        hashLambdas(store, &hash, erased.members);
                    },
                }
            },
        }
        return hash.final();
    }

    fn hashLambdas(store: *const Type.Store, hash: *std.hash.Wyhash, members: Type.Span) void {
        var index: usize = 0;
        while (index < members.count()) {
            std.hash.autoHash(hash, store.memberItem(members, index).lambda);
            index = lambdaRunEnd(store, members, index);
        }
    }

    /// Whether probes `a` and `b` agree on everything but their children.
    fn probesMatchLocally(self: *Discovery, a: Probe, b: Probe) bool {
        if (std.meta.activeTag(a) != std.meta.activeTag(b)) return false;
        const store = self.types();
        return switch (a) {
            .occ => |occ| self.poly().instantiations.items[@backingInt(occ.row)].group == self.poly().instantiations.items[@backingInt(b.occ.row)].group,
            .member => |at| store.memberItem(callableMembers(store, at.set), at.index).captures.count() ==
                store.memberItem(callableMembers(store, b.member.set), b.member.index).captures.count(),
            .ty => |ref| contentsMatchLocally(store, store.get(ref.ty), store.get(b.ty.ty), false),
        };
    }

    /// Whether two contents agree on everything but the types they hold, as
    /// `contentsMatch` requires before comparing those. A type with no
    /// content of its own is equal only to itself.
    fn contentsMatchLocally(store: *const Type.Store, left: Type.Content, right: Type.Content, relaxed: bool) bool {
        if (std.meta.activeTag(left) != std.meta.activeTag(right)) return false;
        switch (left) {
            .link, .unbound, .mono, .image => return false,
            .zst, .hole, .list, .box => return true,
            .primitive => |primitive| return primitive == right.primitive,
            .tuple => |items| return items.count() == right.tuple.count(),
            .func => |func| return func.args.count() == right.func.args.count(),
            .record => |fields| {
                const other = right.record;
                if (fields.count() != other.count()) return false;
                for (0..fields.count()) |index| {
                    const lf = store.fieldItem(fields, index);
                    const rf = store.fieldItem(other, index);
                    if (lf.name != rf.name or !std.meta.eql(lf.default, rf.default)) return false;
                    if ((lf.value_ty.get() == null) != (rf.value_ty.get() == null)) return false;
                }
                return true;
            },
            .tag_union => |tags| {
                const other = right.tag_union;
                if (tags.count() != other.count()) return false;
                for (0..tags.count()) |index| {
                    const lt = store.tagItem(tags, index);
                    const rt = store.tagItem(other, index);
                    if (lt.name != rt.name or lt.checked_name != rt.checked_name or lt.payloads.count() != rt.payloads.count()) return false;
                }
                return true;
            },
            .named => |named| {
                const other = right.named;
                if (!std.meta.eql(named.named_type, other.named_type) or !std.meta.eql(named.def, other.def) or
                    named.kind != other.kind or named.builtin_owner != other.builtin_owner) return false;
                if (named.args.count() != other.args.count()) return false;
                const lb = named.backing.get();
                const rb = other.backing.get();
                if ((lb == null) != (rb == null)) return false;
                if (lb) |backing| {
                    if (backing.use != rb.?.use or backing.authority != rb.?.authority) return false;
                }
                if (named.declared_order.count() != other.declared_order.count()) return false;
                for (0..named.declared_order.count()) |index| {
                    switch (store.declaredFieldItem(named.declared_order, index)) {
                        .named => |name| switch (store.declaredFieldItem(other.declared_order, index)) {
                            .named => |other_name| if (name != other_name) return false,
                            .padding => return false,
                        },
                        .padding => switch (store.declaredFieldItem(other.declared_order, index)) {
                            .named => return false,
                            .padding => {},
                        },
                    }
                }
                return true;
            },
            .lambda_set => |members| return lambdasMatch(store, members, right.lambda_set),
            .erased => |erased| {
                const other = right.erased;
                if (!std.mem.eql(u8, &erased.source_fn_ty.bytes, &other.source_fn_ty.bytes)) return false;
                if (relaxed) return true;
                if ((erased.abi_fn == null) != (other.abi_fn == null)) return false;
                return lambdasMatch(store, erased.members, other.members);
            },
        }
    }

    /// Whether two sets hold runs of the same lambdas, in order.
    fn lambdasMatch(store: *const Type.Store, a: Type.Span, b: Type.Span) bool {
        var left: usize = 0;
        var right: usize = 0;
        while (left < a.count() and right < b.count()) {
            if (store.memberItem(a, left).lambda != store.memberItem(b, right).lambda) return false;
            left = lambdaRunEnd(store, a, left);
            right = lambdaRunEnd(store, b, right);
        }
        return left == a.count() and right == b.count();
    }

    /// Whether two sets hold the same members. A set is ordered by lambda,
    /// then by instantiation, and can hold one lambda at several
    /// instantiations, whose order says nothing about which of them are
    /// equal; and lowering keeps one member per lambda and instance
    /// (`canonicalMembers`). So the members of each lambda are compared as
    /// sets: every member of one side must equal some member of the other.
    /// A lambda held once on each side has one candidate and is compared
    /// directly; otherwise each candidate pairing is a trial.
    fn membersMatch(self: *Discovery, a: Type.Span, a_env: Env, b: Type.Span, b_env: Env) Allocator.Error!bool {
        const store = self.types();
        var left: usize = 0;
        var right: usize = 0;
        while (left < a.count() or right < b.count()) {
            if (left == a.count() or right == b.count()) return false;
            const lambda = store.memberItem(a, left).lambda;
            if (store.memberItem(b, right).lambda != lambda) return false;
            const left_end = lambdaRunEnd(store, a, left);
            const right_end = lambdaRunEnd(store, b, right);
            if (left_end - left == 1 and right_end - right == 1) {
                if (!try self.pushMemberPair(store.memberItem(a, left), a_env, store.memberItem(b, right), b_env)) return false;
            } else {
                for (left..left_end) |left_index| {
                    const member = store.memberItem(a, left_index);
                    const found = for (right..right_end) |right_index| {
                        if (try self.memberTrial(member, a_env, store.memberItem(b, right_index), b_env)) break true;
                    } else false;
                    if (!found) return false;
                }
                for (right..right_end) |right_index| {
                    const member = store.memberItem(b, right_index);
                    const found = for (left..left_end) |left_index| {
                        if (try self.memberTrial(store.memberItem(a, left_index), a_env, member, b_env)) break true;
                    } else false;
                    if (!found) return false;
                }
            }
            left = left_end;
            right = right_end;
        }
        return true;
    }

    fn lambdaRunEnd(store: *const Type.Store, members: Type.Span, start: usize) usize {
        const lambda = store.memberItem(members, start).lambda;
        var end = start + 1;
        while (end < members.count() and store.memberItem(members, end).lambda == lambda) end += 1;
        return end;
    }

    fn pushMemberPair(self: *Discovery, lm: Type.FnMember, a_env: Env, rm: Type.FnMember, b_env: Env) Allocator.Error!bool {
        const store = self.types();
        const t = self.table();
        if (!try self.pushOccPair(t.occOf(self.program, lm.inst, a_env), t.occOf(self.program, rm.inst, b_env))) return false;
        if (lm.captures.count() != rm.captures.count()) return false;
        for (0..lm.captures.count()) |capture| {
            try self.pushPair(store.captureItem(lm.captures, capture).ty, a_env, store.captureItem(rm.captures, capture).ty, b_env);
        }
        return true;
    }

    /// Whether two members are equal, compared to completion under the
    /// assumptions already made. A trial that fails takes back every
    /// assumption and merge it made, so a failed pairing leaves the
    /// comparison as it was; a trial that succeeds keeps them. Every kept
    /// assumption is then either a pair of equal types or part of a
    /// comparison that fails as a whole, so the comparison stays exact.
    fn memberTrial(self: *Discovery, lm: Type.FnMember, a_env: Env, rm: Type.FnMember, b_env: Env) Allocator.Error!bool {
        const key: [2]EnvMember = .{ .{ .member = lm, .env = a_env }, .{ .member = rm, .env = b_env } };
        if (self.proven_unequal.contains(key)) return false;
        const base = self.pending.items.len;
        const merges_before = self.merges.items.len;
        const assumed_before = self.trial_assumed.items.len;
        const assumed_occs_before = self.trial_assumed_occs.items.len;
        self.table().census.member_trials += 1;
        self.trial_depth += 1;
        defer {
            self.trial_depth -= 1;
            if (self.trial_depth == 0) {
                self.trial_assumed.clearRetainingCapacity();
                self.trial_assumed_occs.clearRetainingCapacity();
            }
        }
        if (try self.pushMemberPair(lm, a_env, rm, b_env) and try self.drain(base)) return true;
        for (self.trial_assumed.items[assumed_before..]) |pair| _ = self.assumed.remove(pair);
        for (self.trial_assumed_occs.items[assumed_occs_before..]) |pair| _ = self.assumed_occs.remove(pair);
        self.trial_assumed.shrinkRetainingCapacity(assumed_before);
        self.trial_assumed_occs.shrinkRetainingCapacity(assumed_occs_before);
        self.pending.shrinkRetainingCapacity(base);
        self.merges.shrinkRetainingCapacity(merges_before);
        try self.proven_unequal.put(self.allocator, key, {});
        return false;
    }
};

/// A member of a callable set, read under an environment.
const EnvMember = struct { member: Type.FnMember, env: Env };

/// The parts of a generic group's bodies, and which of their types depend on
/// the group's instance.
const Region = struct {
    group: u32,
    owner: Type.Owner,
    exprs: std.ArrayList(Lifted.ExprId) = .empty,
    stmts: std.ArrayList(Lifted.StmtId) = .empty,
    pats: std.ArrayList(Lifted.PatId) = .empty,
    /// Scheme position by scheme node.
    positions: collections.DenseMapUnmanaged(Type.TypeVarId, u32) = .empty,
    /// The body types that reach a scheme node or one of the group's own
    /// lambdas, outside the scheme: each instance reads them under its own
    /// environment.
    copied: collections.DenseMapUnmanaged(Type.TypeVarId, void) = .empty,
    copied_nodes: std.ArrayList(Type.TypeVarId) = .empty,
    /// The base instantiations in the bodies whose family has an image that
    /// is such a type: the chains sharing a base as their outermost are its
    /// family, and each reads its images through that base.
    copied_insts: collections.DenseMapUnmanaged(Type.InstId, void) = .empty,

    fn deinit(self: *Region, allocator: Allocator) void {
        self.exprs.deinit(allocator);
        self.stmts.deinit(allocator);
        self.pats.deinit(allocator);
        self.positions.deinit(allocator);
        self.copied.deinit(allocator);
        self.copied_nodes.deinit(allocator);
        self.copied_insts.deinit(allocator);
    }

    fn init(discovery: *Discovery, group: u32) Allocator.Error!Region {
        var region: Region = .{ .group = group, .owner = Type.first_group_owner + group };
        errdefer region.deinit(discovery.allocator);
        const poly_ = discovery.poly();
        const scheme = poly_.schemes.items[group];
        for (poly_.schemeNodes(scheme), 0..) |node, position| try region.positions.put(discovery.allocator, node, @intCast(position));
        try region.collectBodies(discovery);
        try region.findCopied(discovery);
        return region;
    }

    /// The instantiations, in the order the group's bodies and then its
    /// copied types name them, that each further instance reads under its
    /// own environment.
    fn copyOrder(self: *const Region, discovery: *Discovery) Allocator.Error![]Type.InstId {
        const allocator = discovery.allocator;
        const poly_ = discovery.poly();
        const store = discovery.types();
        const identity = Ast.Polymorphism.identity(self.group);
        var order: std.ArrayList(Type.InstId) = .empty;
        errdefer order.deinit(allocator);
        var seen: collections.DenseMapUnmanaged(Type.InstId, void) = .empty;
        defer seen.deinit(allocator);
        for (self.exprs.items) |expr_id| {
            const inst = poly_.expr_insts.get(expr_id) orelse continue;
            const target = namedFn(discovery.program.lifted.getExpr(expr_id).data);
            if (poly_.fn_groups.items[@backingInt(target)] == self.group) continue;
            if (inst == identity or !self.copied_insts.contains(poly_.row(inst).family)) continue;
            if ((try seen.getOrPut(allocator, inst)).found_existing) continue;
            try order.append(allocator, inst);
        }
        for (self.copied_nodes.items) |node| {
            const node_content = store.get(node);
            const members = switch (node_content) {
                .lambda_set => |members| members,
                .erased => |erased| erased.members,
                .link, .unbound, .primitive, .named, .record, .tuple, .tag_union, .list, .box, .func, .zst, .hole, .mono, .image => continue,
            };
            for (0..members.count()) |index| {
                const inst = store.memberItem(members, index).inst;
                if (inst == identity or poly_.isIdentity(inst) or !self.copied_insts.contains(poly_.row(inst).family)) continue;
                if ((try seen.getOrPut(allocator, inst)).found_existing) continue;
                try order.append(allocator, inst);
            }
        }
        return try order.toOwnedSlice(allocator);
    }

    /// Every expression, statement and pattern of the group's bodies.
    fn collectBodies(self: *Region, discovery: *Discovery) Allocator.Error!void {
        const allocator = discovery.allocator;
        const lifted = &discovery.program.lifted;
        var seen_exprs = try std.DynamicBitSetUnmanaged.initEmpty(allocator, lifted.exprCount());
        defer seen_exprs.deinit(allocator);
        var stack: std.ArrayList(Lifted.ExprChild) = .empty;
        defer stack.deinit(allocator);
        var pat_stack: std.ArrayList(Lifted.PatId) = .empty;
        defer pat_stack.deinit(allocator);
        for (discovery.program.binding_groups.group(self.group)) |fn_id| {
            switch (lifted.getFn(fn_id).body) {
                .roc => |body| try stack.append(allocator, .{ .expr = body }),
                .hosted => {},
            }
        }
        while (stack.pop()) |child| switch (child) {
            .stmt => |stmt_id| {
                try self.stmts.append(allocator, stmt_id);
                switch (lifted.getStmt(stmt_id)) {
                    .uninitialized => |pat| try pat_stack.append(allocator, pat),
                    .let_ => |let_| try pat_stack.append(allocator, let_.pat),
                    .expr, .expect, .dbg, .return_, .crash, .checked_error => {},
                }
                try Lifted.appendStmtChildren(allocator, lifted, stmt_id, &stack);
            },
            .expr => |expr_id| {
                if (seen_exprs.isSet(@backingInt(expr_id))) continue;
                seen_exprs.set(@backingInt(expr_id));
                try self.exprs.append(allocator, expr_id);
                const data = lifted.getExpr(expr_id).data;
                if (data == .let_) try pat_stack.append(allocator, data.let_.bind);
                if (data == .match_) {
                    const branches = lifted.branchSpan(data.match_.branches);
                    for (0..branches.len) |index| try pat_stack.append(allocator, GuardedList.at(branches, index).pat);
                }
                try Lifted.appendChildren(allocator, lifted, expr_id, &stack);
            },
        };
        while (pat_stack.pop()) |pat_id| {
            try self.pats.append(allocator, pat_id);
            switch (lifted.getPat(pat_id).data) {
                .as => |as| try pat_stack.append(allocator, as.pattern),
                .nominal => |inner| try pat_stack.append(allocator, inner),
                .tuple => |items| {
                    const pats = lifted.patSpan(items);
                    for (0..pats.len) |index| try pat_stack.append(allocator, GuardedList.at(pats, index));
                },
                .tag => |tag| {
                    const pats = lifted.patSpan(tag.payloads);
                    for (0..pats.len) |index| try pat_stack.append(allocator, GuardedList.at(pats, index));
                },
                .record => |fields| {
                    const destructs = lifted.recordDestructSpan(fields);
                    for (0..destructs.len) |index| try pat_stack.append(allocator, GuardedList.at(destructs, index).pattern);
                },
                .list => |list| {
                    const pats = lifted.patSpan(list.patterns);
                    for (0..pats.len) |index| try pat_stack.append(allocator, GuardedList.at(pats, index));
                    if (list.rest.get()) |rest| if (rest.pattern.get()) |rest_pat| try pat_stack.append(allocator, rest_pat);
                },
                .str_pattern => |str| {
                    const steps = lifted.strPatternStepSpan(str.steps);
                    for (0..steps.len) |index| if (GuardedList.at(steps, index).capture.get()) |capture| try pat_stack.append(allocator, capture);
                },
                .bind, .wildcard, .int_lit, .dec_lit, .frac_f32_lit, .frac_f64_lit, .str_lit => {},
            }
        }
    }

    /// The group's body types outside its scheme that each instance reads
    /// under its own environment: those the group owns that reach a scheme
    /// node, a callable naming one of the group's own lambdas, or an
    /// instantiation whose images are such types. Type nodes are numbered
    /// from zero; instantiation nodes carry `inst_bit`.
    fn findCopied(self: *Region, discovery: *Discovery) Allocator.Error!void {
        const allocator = discovery.allocator;
        const program = discovery.program;
        const store = discovery.types();
        const poly_ = discovery.poly();
        const lifted = &program.lifted;
        const identity = Ast.Polymorphism.identity(self.group);
        var graph: Graph = .{};
        defer graph.deinit(allocator);

        for (program.binding_groups.group(self.group)) |fn_id| {
            try graph.push(allocator, program.fn_tys.items[@backingInt(fn_id)], null);
            const fn_ = lifted.getFn(fn_id);
            try graph.pushLocals(discovery, fn_.args);
            try graph.pushLocals(discovery, fn_.captures);
        }
        for (self.exprs.items) |expr_id| {
            try graph.push(allocator, program.expr_tys.items[@backingInt(expr_id)], null);
            if (poly_.expr_insts.get(expr_id)) |inst| _ = try graph.noteInst(discovery, inst, null);
            for (exprLocals(lifted, expr_id).slice()) |local| try graph.push(allocator, program.local_tys.items[@backingInt(local)], null);
            const data = lifted.getExpr(expr_id).data;
            if (data == .loop_) try graph.pushLocals(discovery, data.loop_.params);
            if (data == .join_point) {
                try graph.pushLocals(discovery, data.join_point.params);
                try graph.pushLocals(discovery, data.join_point.retained);
            }
            if (data == .jump) try graph.pushLocals(discovery, data.jump.loop_params);
        }
        for (self.pats.items) |pat_id| {
            try graph.push(allocator, program.pat_tys.items[@backingInt(pat_id)], null);
            const data = lifted.getPat(pat_id).data;
            if (data == .bind) try graph.push(allocator, program.local_tys.items[@backingInt(data.bind)], null);
            if (data == .as) try graph.push(allocator, program.local_tys.items[@backingInt(data.as.local)], null);
        }

        var children: std.ArrayList(Type.TypeVarId) = .empty;
        defer children.deinit(allocator);
        var member_insts: std.ArrayList(Type.InstId) = .empty;
        defer member_insts.deinit(allocator);
        while (graph.work.pop()) |item| {
            const root = store.root(item.ty);
            // A class no link has given an owner was first read by the
            // body that reaches it.
            const owner = store.owners.items[@backingInt(root)];
            if (owner != self.owner and owner != Type.unowned) continue;
            const entry = try graph.index_of.getOrPut(allocator, root);
            if (entry.found_existing) {
                try graph.edge(allocator, item.parent.get(), entry.value_ptr.*);
                continue;
            }
            const index: u32 = @intCast(graph.nodes.items.len);
            entry.value_ptr.* = index;
            try graph.nodes.append(allocator, root);
            try graph.edge(allocator, item.parent.get(), index);
            if (self.positions.contains(root)) {
                // A scheme node: read through the instance's row, and a seed.
                try graph.reaches.append(allocator, true);
                continue;
            }
            children.clearRetainingCapacity();
            member_insts.clearRetainingCapacity();
            const own = try appendChildren(store, root, &children, &member_insts, identity, allocator);
            try graph.reaches.append(allocator, own);
            for (children.items) |child| try graph.push(allocator, child, index);
            for (member_insts.items) |inst| {
                if (poly_.isIdentity(inst)) continue;
                _ = try graph.noteInst(discovery, inst, index);
            }
        }

        var changed = true;
        while (changed) {
            changed = false;
            for (graph.edges.items) |edge_| {
                if (!graph.get(edge_[1]) or graph.get(edge_[0])) continue;
                graph.set(edge_[0]);
                changed = true;
            }
        }
        for (graph.nodes.items, graph.reaches.items) |node, reaches| {
            if (!reaches or self.positions.contains(node)) continue;
            try self.copied.put(allocator, node, {});
            try self.copied_nodes.append(allocator, node);
        }
        for (graph.insts.items, graph.inst_reaches.items) |inst, reaches| {
            if (reaches) try self.copied_insts.put(allocator, inst, {});
        }
    }

    /// The reference graph `findCopied` walks.
    const Graph = struct {
        const inst_bit: u32 = 1 << 31;
        /// `parent` is absent for a root.
        const Work = struct { ty: Type.TypeVarId, parent: collections.OptionalU32 };

        work: std.ArrayList(Work) = .empty,
        nodes: std.ArrayList(Type.TypeVarId) = .empty,
        reaches: std.ArrayList(bool) = .empty,
        index_of: collections.DenseMapUnmanaged(Type.TypeVarId, u32) = .empty,
        insts: std.ArrayList(Type.InstId) = .empty,
        inst_reaches: std.ArrayList(bool) = .empty,
        inst_index: collections.DenseMapUnmanaged(Type.InstId, u32) = .empty,
        /// Parent to child.
        edges: std.ArrayList([2]u32) = .empty,

        fn deinit(self: *Graph, allocator: Allocator) void {
            self.work.deinit(allocator);
            self.nodes.deinit(allocator);
            self.reaches.deinit(allocator);
            self.index_of.deinit(allocator);
            self.insts.deinit(allocator);
            self.inst_reaches.deinit(allocator);
            self.inst_index.deinit(allocator);
            self.edges.deinit(allocator);
        }

        fn push(self: *Graph, allocator: Allocator, ty: Type.TypeVarId, parent: ?u32) Allocator.Error!void {
            try self.work.append(allocator, .{ .ty = ty, .parent = .of(parent) });
        }

        fn pushLocals(self: *Graph, discovery: *Discovery, span: Lifted.Span(Lifted.TypedLocal)) Allocator.Error!void {
            const program = discovery.program;
            const locals = program.lifted.typedLocalSpan(span);
            for (0..locals.len) |index| try self.push(discovery.allocator, program.local_tys.items[@backingInt(GuardedList.at(locals, index).local)], null);
        }

        fn edge(self: *Graph, allocator: Allocator, parent: ?u32, child: u32) Allocator.Error!void {
            try self.edges.append(allocator, .{ parent orelse return, child });
        }

        /// The node of `named`'s family: one node stands for every chain
        /// sharing an outermost base, and reaches every image made of any
        /// of them. What a delayed image or an image never made reaches,
        /// once expanded, is an image of one of them.
        fn noteInst(self: *Graph, discovery: *Discovery, named: Type.InstId, parent: ?u32) Allocator.Error!u32 {
            const allocator = discovery.allocator;
            const poly_ = discovery.poly();
            const inst = poly_.row(named).family;
            const entry = try self.inst_index.getOrPut(allocator, inst);
            if (!entry.found_existing) {
                const index = @as(u32, @intCast(self.insts.items.len)) | inst_bit;
                entry.value_ptr.* = index;
                try self.insts.append(allocator, inst);
                try self.inst_reaches.append(allocator, false);
                var chain: u32 = @backingInt(inst) + 1;
                while (chain != 0) {
                    const row = poly_.instantiations.items[chain - 1];
                    var next = row.last_entry;
                    while (next != 0) {
                        const image = poly_.entries.items[next - 1];
                        next = image.next;
                        try self.push(allocator, image.image, index);
                    }
                    chain = if (chain - 1 == @backingInt(inst)) row.family_rows else row.next_in_family;
                }
            }
            const index = self.inst_index.get(inst).?;
            try self.edge(allocator, parent, index);
            return index;
        }

        fn get(self: *const Graph, index: u32) bool {
            if (index & inst_bit != 0) return self.inst_reaches.items[index & ~inst_bit];
            return self.reaches.items[index];
        }

        fn set(self: *Graph, index: u32) void {
            if (index & inst_bit != 0) {
                self.inst_reaches.items[index & ~inst_bit] = true;
            } else {
                self.reaches.items[index] = true;
            }
        }
    };
};

/// The locals an expression names in fields of its own.
const ExprLocals = struct {
    items: [3]Lifted.LocalId = undefined,
    len: usize = 0,

    fn add(self: *ExprLocals, local: Lifted.LocalId) void {
        self.items[self.len] = local;
        self.len += 1;
    }

    fn slice(self: *const ExprLocals) []const Lifted.LocalId {
        return self.items[0..self.len];
    }
};

fn exprLocals(lifted: *const Lifted.Program, expr_id: Lifted.ExprId) ExprLocals {
    var out: ExprLocals = .{};
    const data = lifted.getExpr(expr_id).data;
    if (data == .local) out.add(data.local);
    if (data == .uninitialized_payload) out.add(data.uninitialized_payload.condition);
    if (data == .if_initialized_payload) out.add(data.if_initialized_payload.payload);
    if (data == .try_sequence) out.add(data.try_sequence.ok_local);
    if (data == .try_record_sequence) {
        out.add(data.try_record_sequence.value_local);
        out.add(data.try_record_sequence.rest_local);
    }
    return out;
}

/// `root`'s child types into `children` and the instantiations its members
/// name into `insts`; true when it names `identity`.
fn appendChildren(
    store: *const Type.Store,
    root: Type.TypeVarId,
    children: *std.ArrayList(Type.TypeVarId),
    insts: *std.ArrayList(Type.InstId),
    identity: Type.InstId,
    allocator: Allocator,
) Allocator.Error!bool {
    var own = false;
    switch (store.get(root)) {
        .link => Common.invariant("Lambda Solved root returned a link"),
        .unbound, .primitive, .zst, .hole, .mono => {},
        // A delayed image reaches what its instantiation's family reaches.
        .image => |image| try insts.append(allocator, image.inst),
        .list, .box => |elem| try children.append(allocator, elem),
        .tuple => |items| for (0..items.count()) |index| try children.append(allocator, store.spanItem(items, index)),
        .record => |fields| for (0..fields.count()) |index| {
            const field = store.fieldItem(fields, index);
            try children.append(allocator, field.ty);
            if (field.value_ty.get()) |value_ty| try children.append(allocator, value_ty);
        },
        .tag_union => |tags| for (0..tags.count()) |tag_index| {
            const tag = store.tagItem(tags, tag_index);
            for (0..tag.payloads.count()) |index| try children.append(allocator, store.spanItem(tag.payloads, index));
        },
        .func => |func| {
            for (0..func.args.count()) |index| try children.append(allocator, store.spanItem(func.args, index));
            try children.append(allocator, func.callable);
            try children.append(allocator, func.ret);
        },
        .named => |named| {
            for (0..named.args.count()) |index| try children.append(allocator, store.spanItem(named.args, index));
            if (named.backing.get()) |backing| try children.append(allocator, backing.ty);
            for (0..named.declared_order.count()) |index| switch (store.declaredFieldItem(named.declared_order, index)) {
                .named => {},
                .padding => |padding| try children.append(allocator, padding),
            };
        },
        .lambda_set => |members| own = try appendMembers(store, members, children, insts, identity, allocator),
        .erased => |erased| {
            own = try appendMembers(store, erased.members, children, insts, identity, allocator);
            if (erased.abi_fn) |abi_fn| try children.append(allocator, abi_fn);
        },
    }
    return own;
}

fn appendMembers(
    store: *const Type.Store,
    members: Type.Span,
    children: *std.ArrayList(Type.TypeVarId),
    insts: *std.ArrayList(Type.InstId),
    identity: Type.InstId,
    allocator: Allocator,
) Allocator.Error!bool {
    var own = false;
    for (0..members.count()) |member_index| {
        const member = store.memberItem(members, member_index);
        if (member.inst == identity) own = true;
        try insts.append(allocator, member.inst);
        for (0..member.captures.count()) |index| try children.append(allocator, store.captureItem(member.captures, index).ty);
    }
    return own;
}

/// The function a reference names: only `fn_ref` and direct `call_proc`
/// expressions record an instantiation.
fn namedFn(data: Lifted.ExprData) Lifted.FnId {
    if (data == .fn_ref) return data.fn_ref.fn_id;
    if (data == .call_proc) return Lifted.localDirectCallee(data.call_proc).?;
    Common.invariant("an instantiation was recorded for an expression that names no function");
}

test "lambda solved instances declarations are referenced" {
    std.testing.refAllDecls(@This());
}
