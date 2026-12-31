//! Fuse a tag-valued join directly into its discriminant consumer.
//!
//! A value producer lowered in continuation-passing style commonly ends in
//! several `assign_tag; jump join` edges, while the join body immediately
//! reads the discriminant and switches. Materializing the union is unnecessary:
//! each producer edge already proves its exact variant. This pass replaces the
//! one union-valued join with one continuation per produced variant and passes
//! only that variant's payload. No branch is predicted or deleted; the same
//! producer control-flow edge selects the same consumer arm explicitly.
//!
//! Statements that leave the union alone can stand between the join and its
//! match. Where that keeps one arm's data alive for another, the match is taken
//! first, and each arm starts with a copy of them (`EarlierMatch`).

const std = @import("std");
const base = @import("base");
const builtin = @import("builtin");
const core = @import("lir_core");
const collections = @import("collections");
const layout_mod = @import("layout");
const body_clone = @import("body_clone.zig");
const ResultWalk = @import("result_walk.zig").ResultWalk;

const LIR = core.LIR;
const LirStore = core.LirStore;
const GuardedList = LirStore.GuardedList;
const Allocator = std.mem.Allocator;

/// Allocation failures produced while cloning fused tag branches.
pub const ResourceError = Allocator.Error;

const BuildSite = struct {
    stmt: LIR.CFStmtId,
    /// The `jump` that ends this producer edge. Between the constructor and
    /// the jump the edge may release values the arm no longer needs; those
    /// statements are carried over to the redirected edge unchanged.
    edge_jump: LIR.CFStmtId,
    variant_index: u32,
    discriminant: u32,
    payload: collections.OptionalId(LIR.LocalId),
};

comptime {
    if (@sizeOf(usize) == 8) std.debug.assert(@sizeOf(BuildSite) == 20);
}

/// One variant whose arm the rewrite gives its own join.
const Variant = struct {
    variant_index: u32,
    discriminant: u32,
    /// Whether the variant's join receives the payload.
    has_payload: bool,
};

fn variantKey(variant_index: u32, discriminant: u32) u64 {
    return (@as(u64, variant_index) << 32) | discriminant;
}

/// First-producer order is retained even though identity lookup is indexed.
const Variants = struct {
    indices: std.AutoHashMap(u64, usize),
    items: std.ArrayList(Variant) = .empty,
    targets: std.ArrayList(LIR.CFStmtId) = .empty,

    fn init(allocator: Allocator) Variants {
        return .{ .indices = std.AutoHashMap(u64, usize).init(allocator) };
    }

    fn deinit(self: *Variants) void {
        self.items.deinit(self.indices.allocator);
        self.targets.deinit(self.indices.allocator);
        self.indices.deinit();
    }

    fn add(self: *Variants, variant: Variant, stats: *WorkStats) ResourceError!bool {
        stats.variant_lookups += 1;
        const entry = try self.indices.getOrPut(variantKey(variant.variant_index, variant.discriminant));
        if (entry.found_existing) return self.items.items[entry.value_ptr.*].has_payload == variant.has_payload;
        entry.value_ptr.* = self.items.items.len;
        try self.items.append(self.indices.allocator, variant);
        return true;
    }

    /// The variant `discriminant` names, if it has a join of its own.
    fn named(self: *const Variants, discriminant: u64) ?usize {
        for (self.items.items, 0..) |variant, index| {
            if (variant.discriminant == discriminant) return index;
        }
        return null;
    }

    fn resolveTargets(self: *Variants, store: *LirStore, switch_stmt: @FieldType(LIR.CFStmt, "switch_stmt"), stats: *WorkStats) ResourceError!void {
        var targets = std.AutoHashMap(u64, LIR.CFStmtId).init(self.indices.allocator);
        defer targets.deinit();
        const branches = store.getCFSwitchBranches(switch_stmt.branches);
        for (0..branches.len) |index| {
            const branch = GuardedList.at(branches, index);
            stats.variant_lookups += 1;
            const entry = try targets.getOrPut(branch.value);
            if (!entry.found_existing) entry.value_ptr.* = branch.body;
        }
        for (self.items.items) |variant| {
            stats.variant_lookups += 1;
            try self.targets.append(self.indices.allocator, targets.get(variant.discriminant) orelse switch_stmt.default_branch);
        }
    }
};

const Candidate = struct {
    proc: LIR.LirProcSpecId,
    join_stmt: LIR.CFStmtId,
    param: LIR.LocalId,
    matched_value: LIR.LocalId,
    builds: std.ArrayList(BuildSite),
    variants: Variants,
    branch_facts: RegionCache,
    /// The parameter, its linear aliases, and the matched value: every local
    /// through which an arm can release the union.
    union_locals: std.ArrayList(LIR.LocalId),
    /// Joins declared at the head of the union join's body, outermost first,
    /// before the match itself. Lowering a match whose result initializes a
    /// binding declares that binding's continuation here, and every arm
    /// jumps to it. Fusion keeps these declarations enclosing the fused arms
    /// and the producers alike, so those jumps stay in scope.
    wrappers: std.ArrayList(LIR.CFStmtId),
    /// A structural entry outside the consumer also enters a wrapper. Its
    /// original remainder must survive when this consumer is hoisted.
    shared_wrappers: bool,
    /// The first statement of the match: the innermost wrapper's remainder,
    /// or the union join's body when nothing wraps it.
    match_start: LIR.CFStmtId,
    complete: bool,
    /// The only edge the union join would be kept for.
    sole_edge: ?SoleEdge,
    /// How the edges no constructor decides match the union themselves, where
    /// more than one enters the join.
    split: ?Split,

    fn deinit(self: *Candidate, allocator: Allocator) void {
        if (self.split) |*split| split.deinit(allocator);
        self.builds.deinit(allocator);
        self.variants.deinit();
        self.branch_facts.deinit();
        self.union_locals.deinit(allocator);
        self.wrappers.deinit(allocator);
    }
};

/// Several edges into the union join that carry unions no constructor on them
/// decides, at least one of them computed. Each edge matches its union itself
/// and jumps to arms all of them share, so whoever reads the call that
/// produced a union sees which statement decides its result, and what one arm
/// reads is dead across that call on the other arms.
const Split = struct {
    edges: std.ArrayList(Edge) = .empty,
    /// Where each branch of the match leads, in branch order.
    branches: std.ArrayList(Route) = .empty,
    default: Route = .union_join,

    const Edge = struct {
        /// The statement that gives the parameter its value.
        producer: LIR.CFStmtId,
        jump: LIR.CFStmtId,
        /// The tag of an edge that carries a constant.
        discriminant: ?u32,
    };

    const Route = union(enum) {
        /// The arm reads one variant's payload: the index of that variant.
        variant: usize,
        /// The arm reads nothing of the union.
        shared: LIR.CFStmtId,
        /// The arm reads the union as a whole, so the union join stays for it.
        union_join,
    };

    fn deinit(self: *Split, allocator: Allocator) void {
        self.edges.deinit(allocator);
        self.branches.deinit(allocator);
    }

    fn keepsUnionJoin(self: *const Split) bool {
        if (self.default == .union_join) return true;
        for (self.branches.items) |route| {
            if (route == .union_join) return true;
        }
        return false;
    }

    fn routesAny(self: *const Split) bool {
        if (self.default != .union_join) return true;
        for (self.branches.items) |route| {
            if (route != .union_join) return true;
        }
        return false;
    }

    /// Where an edge carrying the tag `discriminant` leads.
    fn routeOf(self: *const Split, store: *const LirStore, switch_stmt: @FieldType(LIR.CFStmt, "switch_stmt"), discriminant: u32) Route {
        const branches = store.getCFSwitchBranches(switch_stmt.branches);
        for (self.branches.items, 0..) |route, index| {
            if (GuardedList.at(branches, index).value == discriminant) return route;
        }
        return self.default;
    }

    /// Find the statement that gives the parameter its value on every edge in
    /// `jumps` that no constructor decides. Null when an edge shares its jump
    /// with another path, or gives the parameter its value anywhere else.
    fn findEdges(
        self: *Split,
        store: *LirStore,
        predecessors: *const collections.DenseMap(LIR.CFStmtId, u32),
        remainder: LIR.CFStmtId,
        jumps: []const LIR.CFStmtId,
        builds: []const BuildSite,
        constants: []const ConstantEdge,
        param: LIR.LocalId,
        analysis: *body_clone.AnalysisScratch,
        allocator: Allocator,
    ) ResourceError!bool {
        var open = collections.DenseMap(LIR.CFStmtId, void).init(allocator);
        defer open.deinit();
        for (jumps) |jump| try open.put(jump, {});
        for (builds) |build| _ = open.remove(build.edge_jump);
        const wanted = open.count();
        var walk = try body_clone.ReachableStmts.initWithScratch(store, remainder, analysis);
        defer walk.deinit();
        while (try walk.next()) |stmt_id| {
            var stmt = store.getCFStmt(stmt_id);
            const next = body_clone.linearNextPtr(&stmt) orelse continue;
            if (!open.contains(next.*)) continue;
            if ((predecessors.get(next.*) orelse 0) != 1) return false;
            if (body_clone.definedTarget(stmt) != param) return false;
            const discriminant = for (constants) |constant| {
                if (constant.jump == next.*) break constant.discriminant;
            } else null;
            try self.edges.append(allocator, .{ .producer = stmt_id, .jump = next.*, .discriminant = discriminant });
        }
        return self.edges.items.len == wanted;
    }

    /// Decide where every branch of the match leads, adding each variant an
    /// arm reads the payload of to `variants`.
    fn routeBranches(
        self: *Split,
        store: *LirStore,
        layouts: *const layout_mod.Store,
        switch_stmt: @FieldType(LIR.CFStmt, "switch_stmt"),
        matched_value: LIR.LocalId,
        union_locals: []const LIR.LocalId,
        variants: *Variants,
        cache: *RegionCache,
        stats: *WorkStats,
        allocator: Allocator,
    ) ResourceError!void {
        const branch_count = store.getCFSwitchBranches(switch_stmt.branches).len;
        const variant_count = layouts.getTagUnionInfo(layouts.getLayout(store.getLocal(matched_value).layout_idx)).variants.len;
        // A literal edge that leads to the default arm names the one variant
        // that arm is for when every other variant has a branch.
        const default_is_one = branch_count + 1 == variant_count;
        const default_variant: ?usize = if (default_is_one) for (variants.targets.items, 0..) |target, index| {
            if (target == switch_stmt.default_branch) break index;
        } else null else null;
        for (0..branch_count) |index| {
            const branch = GuardedList.at(store.getCFSwitchBranches(switch_stmt.branches), index);
            const route: Route = if (variants.named(branch.value)) |variant|
                .{ .variant = variant }
            else
                try routeArm(store, layouts, branch.body, branch.value, true, matched_value, union_locals, variants, cache, stats);
            try self.branches.append(allocator, route);
        }
        self.default = if (default_variant) |variant|
            .{ .variant = variant }
        else
            try routeArm(store, layouts, switch_stmt.default_branch, null, default_is_one, matched_value, union_locals, variants, cache, stats);
    }

    fn routeArm(
        store: *LirStore,
        layouts: *const layout_mod.Store,
        arm: LIR.CFStmtId,
        value: ?u64,
        one_variant: bool,
        matched_value: LIR.LocalId,
        union_locals: []const LIR.LocalId,
        variants: *Variants,
        cache: *RegionCache,
        stats: *WorkStats,
    ) ResourceError!Route {
        const facts = try cache.get(store, arm, stats);
        const unread = for (union_locals) |local| {
            if (facts.reads.get(local) != 0) break false;
        } else true;
        if (unread) return .{ .shared = arm };
        if (!one_variant) return .union_join;
        const variant: Variant = for (facts.projections.items) |stmt_id| {
            const stmt = store.getCFStmtImmediate(stmt_id);
            if (stmt.* != .assign_ref) continue;
            const op = stmt.assign_ref.op;
            if (op.kind != .tag_payload and op.kind != .tag_payload_struct) continue;
            if (op.source != matched_value) continue;
            break .{ .variant_index = op.variant_index, .discriminant = op.tag_discriminant, .has_payload = true };
        } else return .union_join;
        if (value) |named| {
            if (named != variant.discriminant) return .union_join;
        }
        if (!try branchUsesOnlyPayload(store, layouts, matched_value, matched_value, variant, arm, cache, stats)) return .union_join;
        const index = variants.items.items.len;
        if (!try variants.add(variant, stats) or variants.items.items.len == index) return .union_join;
        try variants.targets.append(variants.indices.allocator, arm);
        return .{ .variant = index };
    }
};

/// An edge into the union join that carries a union no constructor on it
/// decides, where every other edge is redirected around the join. The match
/// then follows the edge directly, so whoever reads the call that produced the
/// union sees which statement decides its result.
const SoleEdge = struct {
    /// The statement that gives the parameter its value.
    producer: LIR.CFStmtId,
    jump: LIR.CFStmtId,

    fn find(
        store: *LirStore,
        predecessors: *const collections.DenseMap(LIR.CFStmtId, u32),
        remainder: LIR.CFStmtId,
        jumps: []const LIR.CFStmtId,
        builds: []const BuildSite,
        param: LIR.LocalId,
        analysis: *body_clone.AnalysisScratch,
    ) ResourceError!?SoleEdge {
        const jump = for (jumps) |jump| {
            for (builds) |build| {
                if (build.edge_jump == jump) break;
            } else break jump;
        } else return null;
        if ((predecessors.get(jump) orelse 0) != 1) return null;
        var walk = try body_clone.ReachableStmts.initWithScratch(store, remainder, analysis);
        defer walk.deinit();
        while (try walk.next()) |stmt_id| {
            var stmt = store.getCFStmt(stmt_id);
            const next = body_clone.linearNextPtr(&stmt) orelse continue;
            if (next.* != jump) continue;
            var defines = Defines{ .local = param };
            body_clone.forEachStmtDef(store, stmt, &defines, Defines.visit);
            return if (defines.found) .{ .producer = stmt_id, .jump = jump } else null;
        }
        return null;
    }

    const Defines = struct {
        local: LIR.LocalId,
        found: bool = false,

        fn visit(self: *Defines, local: LIR.LocalId) void {
            if (local == self.local) self.found = true;
        }
    };
};

const VariantDest = struct {
    payload_param: collections.OptionalId(LIR.LocalId),
    join_id: LIR.JoinPointId,
    join_stmt: LIR.CFStmtId,
};

comptime {
    if (@sizeOf(usize) == 8) std.debug.assert(@sizeOf(VariantDest) == 12);
}

const BranchRewriter = struct {
    param: LIR.LocalId,
    variant_index: u32,
    payload: LIR.LocalId,
    payload_layout: layout_mod.Idx,
    layouts: *const layout_mod.Store,
    /// Locals naming the union inside the arm; releasing one of them releases
    /// this variant's payload, which the fused arm holds directly.
    union_locals: []const LIR.LocalId,
    /// Whether this variant even has a payload local to release. A variant
    /// without one (or whose payload holds nothing refcounted) makes the
    /// release a no-op, and the statement disappears.
    has_payload: bool,
    /// Binders of the arm's copied statements, which the copy defines fresh.
    copied_defs: *const body_clone.ReadCounts,

    /// Every local but a copied statement's binder is the same local in the
    /// copy.
    pub fn preserveLocal(self: *BranchRewriter, local: LIR.LocalId) bool {
        return self.copied_defs.get(local) == 0;
    }

    pub fn cloneRet(_: *BranchRewriter, cloner: anytype, value: LIR.LocalId, origin: LIR.StmtOrigin) ResourceError!LIR.CFStmtId {
        return try cloner.store.addCFStmt(.{ .ret = .{ .value = try cloner.mapLocal(value) } }, origin);
    }

    fn namesUnion(self: *const BranchRewriter, local: LIR.LocalId) bool {
        return namesLocal(self.union_locals, local);
    }

    /// The helper that releases this variant's payload, or null when the
    /// payload owns nothing.
    fn payloadRelease(self: *const BranchRewriter) ?LIR.RcHelper {
        if (!self.has_payload) return null;
        var layout_idx = self.payload_layout;
        while (self.layouts.getLayout(layout_idx).tag == .closure) {
            layout_idx = self.layouts.getLayout(layout_idx).getClosure().captures_layout_idx;
        }
        const helper = layout_mod.RcHelper{ .op = .decref, .layout_idx = layout_idx };
        if (self.layouts.rcHelperPlan(helper) == .noop) return null;
        return LIR.RcHelper.fromConcrete(helper);
    }

    /// Claim releases of the matched union and reads of its payload.
    pub fn interceptStmt(self: *BranchRewriter, cloner: anytype, _: LIR.CFStmtId, stmt: LIR.CFStmt, _: LIR.StmtOrigin) ResourceError!body_clone.Intercept {
        switch (stmt) {
            inline .decref, .decref_if_initialized => |release| {
                if (!self.namesUnion(release.value)) return .none;
                return body_clone.Intercept.one(release.next);
            },
            .assign_ref => {},
            .init_uninitialized,
            .assign_literal,
            .assign_call,
            .assign_call_erased,
            .assign_packed_erased_fn,
            .assign_low_level,
            .assign_list,
            .assign_struct,
            .assign_tag,
            .store_struct,
            .store_tag,
            .set_local,
            .dyn,
            .debug,
            .expect,
            .expect_err,
            .runtime_error,
            .comptime_exhaustiveness_failed,
            .incref,
            .free,
            .switch_stmt,
            .switch_initialized_payload,
            .str_match,
            .str_match_set,
            .join,
            .jump,
            .ret,
            .crash,
            => return .none,
        }
        const assign = stmt.assign_ref;
        if (assign.op.kind == .tag_payload_struct) {
            const payload = assign.op;
            if (payload.source != self.param) return .none;
            std.debug.assert(payload.variant_index == self.variant_index);
            try cloner.local_map.put(assign.target, self.payload);
            return body_clone.Intercept.one(assign.next);
        }
        if (assign.op.kind != .tag_payload) return .none;
        const payload = assign.op;
        if (payload.source != self.param) return .none;
        std.debug.assert(payload.variant_index == self.variant_index);
        _ = try cloner.mapLocal(assign.target);
        return body_clone.Intercept.one(assign.next);
    }

    /// Build the replacement for a statement `interceptStmt` claimed, once
    /// its successor's clone is available. Retargeted releases keep the ARC
    /// origin of the release they copy; the rewritten payload read carries
    /// this pass's kind.
    pub fn finishIntercept(
        self: *BranchRewriter,
        cloner: anytype,
        _: LIR.CFStmtId,
        stmt: LIR.CFStmt,
        origin: LIR.StmtOrigin,
        cloned: []const LIR.CFStmtId,
    ) ResourceError!LIR.CFStmtId {
        const next = cloned[0];
        switch (stmt) {
            .decref => |release| {
                const rc = self.payloadRelease() orelse return next;
                return try cloner.store.addCFStmt(.{ .decref = .{
                    .value = self.payload,
                    .rc = try cloner.store.addRcHelperRef(rc),
                    .atomicity = release.atomicity,
                    .next = next,
                } }, origin);
            },
            .decref_if_initialized => |release| {
                const rc = self.payloadRelease() orelse return next;
                return try cloner.store.addCFStmt(.{ .decref_if_initialized = .{
                    .cond = try cloner.mapLocal(release.cond),
                    .value = self.payload,
                    .data = try cloner.store.addStmtRow(LIR.DecrefIfInitializedData, .{
                        .cond_mask = cloner.store.stmtRow(release.data).cond_mask,
                        .rc = rc,
                        .atomicity = cloner.store.stmtRow(release.data).atomicity,
                    }),
                    .next = next,
                } }, origin);
            },
            .assign_ref => |assign| switch (assign.op.kind) {
                .tag_payload_struct => return next,
                .tag_payload => {
                    const op: LIR.RefOp = if (self.layouts.getLayout(self.payload_layout).tag == .struct_)
                        LIR.RefOp.field(self.payload, assign.op.index)
                    else blk: {
                        std.debug.assert(assign.op.index == 0);
                        break :blk LIR.RefOp.local(self.payload);
                    };
                    return try cloner.store.addCFStmt(.{ .assign_ref = .{
                        .target = try cloner.mapLocal(assign.target),
                        .op = op,
                        .next = next,
                    } }, fusionOrigin(origin));
                },
                .local, .discriminant, .field, .list_reinterpret, .nominal => unreachable, // interceptStmt claims an assign_ref only for tag_payload and tag_payload_struct reads
            },
            .init_uninitialized, .assign_literal, .assign_call, .assign_call_erased, .assign_packed_erased_fn, .assign_low_level, .assign_list, .assign_struct, .assign_tag, .store_struct, .store_tag, .set_local, .dyn, .debug, .expect, .expect_err, .runtime_error, .comptime_exhaustiveness_failed, .incref, .free, .switch_stmt, .switch_initialized_payload, .str_match, .str_match_set, .join, .jump, .ret, .crash => unreachable, // interceptStmt claims only decref, decref_if_initialized, and assign_ref
        }
    }
};

/// Origin of a statement this pass produces for, or in place of, `anchor`.
fn fusionOrigin(anchor: LIR.StmtOrigin) LIR.StmtOrigin {
    var origin = anchor;
    origin.kind = .tag_case_fusion;
    return origin;
}

/// Deterministic work counts; separate discovery from immutable-region analysis.
pub const WorkStats = struct {
    global_statement_visits: usize = 0,
    discovery_walks: usize = 0,
    discovery_statement_visits: usize = 0,
    inventory_walks: usize = 0,
    inventory_statement_visits: usize = 0,
    definition_walks: usize = 0,
    definition_statement_visits: usize = 0,
    variant_lookups: usize = 0,
    /// Statements the procedure graph counted entering or leaving.
    graph_statement_visits: usize = 0,
    fusions: usize = 0,
};

/// Fuse eligible tag-producing joins with their immediate case analysis.
pub fn run(store: *LirStore, layouts: *const layout_mod.Store) ResourceError!void {
    _ = try runWithStats(store, layouts);
}

/// Run the same fixed point while reporting deterministic work for scaling tests.
pub fn runWithStats(store: *LirStore, layouts: *const layout_mod.Store) ResourceError!WorkStats {
    var stats: WorkStats = .{};
    var analysis = body_clone.AnalysisScratch.init(store.allocator);
    defer analysis.deinit();
    var join_params = body_clone.JoinParamIndex.init(store.allocator);
    defer join_params.deinit();
    // The identity domain includes other procedures and unreachable old clones.
    // Reserve it once; destinations and branch clones share the same allocator.
    join_params.next_join_point = body_clone.firstFreshJoinPoint(store);
    stats.global_statement_visits = store.cfStmtCount();
    for (0..store.procSpecCount()) |proc_index| {
        const proc: LIR.LirProcSpecId = @fromBackingInt(@intCast(@as(u32, @intCast(proc_index))));
        try runProcWithStats(store, layouts, proc, store.allocator, &join_params, &stats, &analysis);
    }
    return stats;
}

/// Fusion applies to every available body, including erased-ABI procedures.
pub fn rewritableProcBody(store: *const LirStore, proc: LIR.LirProcSpecId) ?LIR.CFStmtId {
    return store.getProcSpecImmediate(proc).body.get();
}

/// Reach the procedure's fixed point using task-owned scratch. The caller must
/// seed the scratch-owned join index above every source join identity before
/// dispatch; only emitted LIR is retained by the store.
pub fn runProc(
    store: *LirStore,
    layouts: *const layout_mod.Store,
    proc: LIR.LirProcSpecId,
    scratch_allocator: Allocator,
    join_params: *body_clone.JoinParamIndex,
) ResourceError!void {
    var analysis = body_clone.AnalysisScratch.init(scratch_allocator);
    defer analysis.deinit();
    try runProcWithScratch(store, layouts, proc, scratch_allocator, join_params, &analysis);
}

/// Keep region inventories independent while reusing empty lane-owned storage.
pub fn runProcWithScratch(
    store: *LirStore,
    layouts: *const layout_mod.Store,
    proc: LIR.LirProcSpecId,
    scratch_allocator: Allocator,
    join_params: *body_clone.JoinParamIndex,
    analysis: *body_clone.AnalysisScratch,
) ResourceError!void {
    var stats: WorkStats = .{};
    try runProcWithStats(store, layouts, proc, scratch_allocator, join_params, &stats, analysis);
}

fn runProcWithStats(
    store: *LirStore,
    layouts: *const layout_mod.Store,
    proc: LIR.LirProcSpecId,
    allocator: Allocator,
    join_params: *body_clone.JoinParamIndex,
    stats: *WorkStats,
    analysis: *body_clone.AnalysisScratch,
) ResourceError!void {
    const body = rewritableProcBody(store, proc) orelse return;
    var indexed = false;
    var new_locals: NewLocals = .{ .allocator = allocator };
    defer new_locals.deinit();
    // Statements a round's rewrites replaced in place. Every statement a
    // rewrite creates is reachable only through one of them.
    var mutated = collections.DenseMap(LIR.CFStmtId, void).init(allocator);
    defer mutated.deinit();
    // A candidate's scratch is as large as the procedure and no fact survives
    // its rewrite, so each rewrite gives it back. Otherwise scratch grows with
    // the procedure's size times its number of fusions. `join_params` keeps
    // accumulating across rewrites, and `analysis` keeps its pools for reuse,
    // so both stay on the allocators their owners gave them.
    var iteration = collections.SingleThreadArena.init(allocator);
    defer iteration.deinit();
    var graph: LazyProcGraph = .{ .store = store, .body = body, .stats = stats, .allocator = allocator };
    defer graph.deinit();
    var changes = std.ArrayList(ProcGraph.Change).empty;
    defer changes.deinit(allocator);
    // Statements a match may no longer be taken ahead of (`EarlierMatch`).
    var settled = collections.DenseMap(LIR.CFStmtId, void).init(allocator);
    defer settled.deinit();
    var first_round = true;
    while (true) {
        var discovery = try Discovery.init(store, layouts, proc, body, if (first_round) null else &mutated, &graph, &settled, stats, allocator, analysis);
        defer discovery.deinit();
        mutated.clearRetainingCapacity();
        var rewrote = false;
        while (true) : (_ = iteration.reset(.retain_capacity)) {
            const iteration_allocator = iteration.allocator();
            var found = (try discovery.nextCandidate(iteration_allocator)) orelse break;
            defer switch (found) {
                inline .fuse, .earlier => |*owned| owned.deinit(iteration_allocator),
            };
            if (!indexed) {
                try join_params.indexReachable(store, body);
                indexed = true;
            }
            const first_new_stmt = store.cfStmtCount();
            changes.clearRetainingCapacity();
            if (found == .earlier) {
                const earlier = &found.earlier;
                try changes.append(allocator, .{ .stmt = earlier.join_stmt, .old = store.getCFStmt(earlier.join_stmt) });
                for (earlier.wrappers.items) |wrapper| try changes.append(allocator, .{ .stmt = wrapper, .old = store.getCFStmt(wrapper) });
                for (changes.items) |change| try mutated.put(change.stmt, {});
                try earlier.apply(store, join_params, &new_locals, &(try graph.get()).reads, iteration_allocator);
                try graph.update(changes.items, iteration_allocator);
                try discovery.rewrote(earlier.join_stmt, earlier.wrappers.items, first_new_stmt);
                rewrote = true;
                continue;
            }
            const candidate = &found.fuse;
            try changes.append(allocator, .{ .stmt = candidate.join_stmt, .old = store.getCFStmt(candidate.join_stmt) });
            if (!candidate.shared_wrappers) {
                for (candidate.wrappers.items) |wrapper| try changes.append(allocator, .{ .stmt = wrapper, .old = store.getCFStmt(wrapper) });
                for (candidate.builds.items) |build| try changes.append(allocator, .{ .stmt = build.stmt, .old = store.getCFStmt(build.stmt) });
                if (candidate.split) |split| {
                    for (split.edges.items) |edge| {
                        for ([_]LIR.CFStmtId{ edge.producer, edge.jump }) |stmt| try changes.append(allocator, .{ .stmt = stmt, .old = store.getCFStmt(stmt) });
                    }
                }
                if (candidate.sole_edge) |edge| {
                    for ([_]LIR.CFStmtId{ edge.producer, edge.jump }) |stmt| try changes.append(allocator, .{ .stmt = stmt, .old = store.getCFStmt(stmt) });
                }
            }
            for (changes.items) |change| try mutated.put(change.stmt, {});
            if (candidate.shared_wrappers) {
                // Cloning changes binder and statement identities. The walk
                // returns to the join and discovers its fusion plan from that
                // committed graph, never reusing old facts.
                try cloneSharedConsumer(store, join_params, candidate, &new_locals, try graph.get(), iteration_allocator);
            } else {
                const fused_id = store.getCFStmtImmediate(candidate.join_stmt).join.id;
                try applyCandidate(store, layouts, join_params, candidate, &new_locals, try graph.get(), stats, iteration_allocator);
                stats.fusions += 1;
                try debugCheckJumpScopes(store, proc, fused_id, iteration_allocator);
            }
            try graph.update(changes.items, iteration_allocator);
            rewrote = true;
            try discovery.rewrote(candidate.join_stmt, candidate.wrappers.items, first_new_stmt);
        }
        // A rewrite can change the verdict on a join the round had already
        // decided: one whose statements reach the rewritten ones. The next
        // round decides exactly those joins again.
        if (!rewrote) break;
        first_round = false;
    }
    if (new_locals.locals.items.len == 0) return;
    const old_frame = store.getLocalSpan(store.getProcSpecImmediate(proc).frame_locals);
    var frame = try std.ArrayList(LIR.LocalId).initCapacity(allocator, old_frame.len + new_locals.locals.items.len);
    defer frame.deinit(allocator);
    for (0..old_frame.len) |index| frame.appendAssumeCapacity(GuardedList.at(old_frame, index));
    frame.appendSliceAssumeCapacity(new_locals.locals.items);
    std.mem.sort(LIR.LocalId, frame.items, {}, body_clone.localIdLessThan);
    const unique_len = body_clone.uniqueSortedLocals(frame.items);
    const frame_locals = try store.addLocalSpan(frame.items[0..unique_len]);
    const updated = store.getProcSpecPtr(proc);
    updated.frame_locals = frame_locals;
    if (store.procNeedsStackProbe(layouts, updated.*)) updated.stack_probe = .required;
}

/// Debug-only invariant: after a fusion, every jump in the procedure still
/// targets a join whose declaration encloses it. A fusion moves arms into
/// fresh joins and hoists the match's continuation joins around them, and a
/// jump left outside its declaration's scope would only surface later as an
/// ARC lift failure with no pointer back here.
fn debugCheckJumpScopes(store: *LirStore, proc: LIR.LirProcSpecId, fused_id: LIR.JoinPointId, allocator: Allocator) ResourceError!void {
    if (builtin.mode != .debug) return;
    const Item = struct { stmt: LIR.CFStmtId, depth: usize };
    var work = std.ArrayList(Item).empty;
    defer work.deinit(allocator);
    var scope = std.ArrayList(LIR.JoinPointId).empty;
    defer scope.deinit(allocator);
    var successors = std.ArrayList(LIR.CFStmtId).empty;
    defer successors.deinit(allocator);
    var visited = collections.DenseMap(LIR.CFStmtId, void).init(allocator);
    defer visited.deinit();
    var declarations = collections.DenseMap(LIR.JoinPointId, void).init(allocator);
    defer declarations.deinit();
    try work.append(allocator, .{ .stmt = store.getProcSpecImmediate(proc).body.get() orelse return, .depth = 0 });
    while (work.pop()) |item| {
        if ((try visited.getOrPut(item.stmt)).found_existing) continue;
        scope.shrinkRetainingCapacity(item.depth);
        switch (store.getCFStmtImmediate(item.stmt).*) {
            .join => |join| {
                if ((try declarations.getOrPut(join.id)).found_existing) {
                    base.invariant("tag case fusion of j{d} duplicated declaration j{d}", .{ @backingInt(fused_id), @backingInt(join.id) });
                }
                try scope.append(allocator, join.id);
                try work.append(allocator, .{ .stmt = join.body, .depth = scope.items.len });
                try work.append(allocator, .{ .stmt = join.remainder, .depth = scope.items.len });
            },
            .jump => |jump| {
                var in_scope = false;
                for (scope.items) |id| {
                    if (id == jump.target) in_scope = true;
                }
                if (!in_scope) {
                    base.invariant("tag case fusion of j{d} in {s} left a jump to j{d} outside its declaration", .{
                        @backingInt(fused_id),
                        store.procDebugName(proc) orelse "an unnamed procedure",
                        @backingInt(jump.target),
                    });
                }
            },
            .init_uninitialized,
            .assign_ref,
            .assign_literal,
            .assign_call,
            .assign_call_erased,
            .assign_packed_erased_fn,
            .assign_low_level,
            .assign_list,
            .assign_struct,
            .assign_tag,
            .store_struct,
            .store_tag,
            .set_local,
            .dyn,
            .debug,
            .expect,
            .expect_err,
            .runtime_error,
            .comptime_exhaustiveness_failed,
            .incref,
            .decref,
            .decref_if_initialized,
            .free,
            .switch_stmt,
            .switch_initialized_payload,
            .str_match,
            .str_match_set,
            .ret,
            .crash,
            => {
                successors.clearRetainingCapacity();
                try body_clone.appendSuccessors(store, &successors, item.stmt, allocator);
                for (successors.items) |next| try work.append(allocator, .{ .stmt = next, .depth = item.depth });
            },
        }
    }
}

/// Locals a procedure's rewrites create. They join its frame inventory once,
/// when the procedure reaches its fixed point.
const NewLocals = struct {
    locals: std.ArrayList(LIR.LocalId) = .empty,
    allocator: Allocator,

    fn deinit(self: *NewLocals) void {
        self.locals.deinit(self.allocator);
    }

    fn appendSlice(self: *NewLocals, locals: []const LIR.LocalId) ResourceError!void {
        try self.locals.appendSlice(self.allocator, locals);
    }

    fn append(self: *NewLocals, local: LIR.LocalId) ResourceError!void {
        try self.locals.append(self.allocator, local);
    }
};

/// The procedure's reachable statements, each with its structural
/// predecessors, and the operand reads they make. A rewrite reports the
/// statements it changed in place with their old contents, and the graph
/// follows it in time proportional to the statements that enter or leave the
/// procedure. Structural successors form a DAG, so a statement leaves exactly
/// when its last predecessor does.
const ProcGraph = struct {
    store: *const LirStore,
    body: LIR.CFStmtId,
    allocator: Allocator,
    stats: *WorkStats,
    /// Every reachable statement, mapped to its predecessors, one entry per
    /// edge. The body has none.
    preds: collections.DenseMap(LIR.CFStmtId, std.ArrayList(LIR.CFStmtId)),
    /// Operand reads of every local by the reachable statements.
    reads: body_clone.ReadCounts,
    edges: std.ArrayList(Edge) = .empty,
    successors: std.ArrayList(LIR.CFStmtId) = .empty,

    const Edge = struct { from: LIR.CFStmtId, to: LIR.CFStmtId };

    /// A statement a rewrite replaced in place, and what it held before.
    const Change = struct { stmt: LIR.CFStmtId, old: LIR.CFStmt };

    fn init(store: *const LirStore, body: LIR.CFStmtId, stats: *WorkStats, allocator: Allocator) ResourceError!ProcGraph {
        var self: ProcGraph = .{
            .store = store,
            .body = body,
            .allocator = allocator,
            .stats = stats,
            .preds = collections.DenseMap(LIR.CFStmtId, std.ArrayList(LIR.CFStmtId)).init(allocator),
            .reads = .{ .counts = collections.DenseMap(LIR.LocalId, u32).init(allocator) },
        };
        errdefer self.deinit();
        try self.preds.put(body, .empty);
        try self.enter(body);
        try self.linkPending();
        return self;
    }

    fn deinit(self: *ProcGraph) void {
        self.successors.deinit(self.allocator);
        self.edges.deinit(self.allocator);
        self.reads.deinit();
        var lists = self.preds.valueIterator();
        while (lists.next()) |list| list.deinit(self.allocator);
        self.preds.deinit();
    }

    /// The structural predecessors of a reachable statement.
    fn predecessors(self: *const ProcGraph, stmt: LIR.CFStmtId) []const LIR.CFStmtId {
        return self.preds.getPtrConst(stmt).?.items;
    }

    /// Follow a rewrite that replaced each change's statement in place.
    /// Every statement the rewrite created is reachable only through them.
    fn update(self: *ProcGraph, changes: []const Change) ResourceError!void {
        // New edges go in first, so a statement both the old and the new
        // contents reach never leaves.
        for (changes) |change| {
            const stmt = self.store.getCFStmt(change.stmt);
            try body_clone.addStmtReads(self.store, &self.reads, stmt);
            body_clone.removeStmtReads(self.store, &self.reads, change.old);
            self.successors.clearRetainingCapacity();
            try body_clone.appendStmtSuccessors(self.store, &self.successors, stmt, self.allocator);
            for (self.successors.items) |next| try self.edges.append(self.allocator, .{ .from = change.stmt, .to = next });
        }
        try self.linkPending();
        for (changes) |change| {
            self.successors.clearRetainingCapacity();
            try body_clone.appendStmtSuccessors(self.store, &self.successors, change.old, self.allocator);
            for (self.successors.items) |next| try self.edges.append(self.allocator, .{ .from = change.stmt, .to = next });
        }
        try self.unlinkPending();
    }

    /// Count a statement that just became reachable, and queue its edges.
    fn enter(self: *ProcGraph, stmt_id: LIR.CFStmtId) ResourceError!void {
        self.stats.graph_statement_visits += 1;
        const stmt = self.store.getCFStmt(stmt_id);
        try body_clone.addStmtReads(self.store, &self.reads, stmt);
        self.successors.clearRetainingCapacity();
        try body_clone.appendStmtSuccessors(self.store, &self.successors, stmt, self.allocator);
        for (self.successors.items) |next| try self.edges.append(self.allocator, .{ .from = stmt_id, .to = next });
    }

    fn linkPending(self: *ProcGraph) ResourceError!void {
        while (self.edges.pop()) |edge| {
            const entry = try self.preds.getOrPut(edge.to);
            if (!entry.found_existing) entry.value_ptr.* = .empty;
            try entry.value_ptr.append(self.allocator, edge.from);
            if (!entry.found_existing) try self.enter(edge.to);
        }
    }

    fn unlinkPending(self: *ProcGraph) ResourceError!void {
        while (self.edges.pop()) |edge| {
            const list = self.preds.getPtr(edge.to).?;
            const index = std.mem.findScalar(LIR.CFStmtId, list.items, edge.from).?;
            _ = list.swapRemove(index);
            if (list.items.len != 0 or edge.to == self.body) continue;
            list.deinit(self.allocator);
            _ = self.preds.remove(edge.to);
            self.stats.graph_statement_visits += 1;
            const stmt = self.store.getCFStmt(edge.to);
            body_clone.removeStmtReads(self.store, &self.reads, stmt);
            self.successors.clearRetainingCapacity();
            try body_clone.appendStmtSuccessors(self.store, &self.successors, stmt, self.allocator);
            for (self.successors.items) |next| try self.edges.append(self.allocator, .{ .from = edge.to, .to = next });
        }
    }

    /// Debug-only invariant: the graph matches a fresh walk of the procedure.
    fn debugCheck(self: *const ProcGraph, scratch: Allocator) ResourceError!void {
        if (builtin.mode != .debug) return;
        var stats: WorkStats = .{};
        var fresh = try ProcGraph.init(self.store, self.body, &stats, scratch);
        defer fresh.deinit();
        std.debug.assert(fresh.preds.count() == self.preds.count());
        var entries = fresh.preds.constIterator();
        while (entries.next()) |entry| {
            const mine = self.preds.getPtrConst(entry.key_ptr.*).?.items;
            std.debug.assert(mine.len == entry.value_ptr.items.len);
            for (entry.value_ptr.items) |pred| {
                std.debug.assert(std.mem.count(LIR.CFStmtId, mine, &.{pred}) == std.mem.count(LIR.CFStmtId, entry.value_ptr.items, &.{pred}));
            }
        }
        var counts = fresh.reads.counts.constIterator();
        while (counts.next()) |entry| std.debug.assert(self.reads.get(entry.key_ptr.*) == entry.value_ptr.*);
        var mine = self.reads.counts.constIterator();
        while (mine.next()) |entry| std.debug.assert(fresh.reads.get(entry.key_ptr.*) == entry.value_ptr.*);
    }
};

/// The procedure graph, built the first time a candidate needs it. Most
/// procedures have none.
const LazyProcGraph = struct {
    store: *const LirStore,
    body: LIR.CFStmtId,
    stats: *WorkStats,
    allocator: Allocator,
    graph: ?ProcGraph = null,

    fn deinit(self: *LazyProcGraph) void {
        if (self.graph) |*graph| graph.deinit();
    }

    fn get(self: *LazyProcGraph) ResourceError!*ProcGraph {
        if (self.graph == null) self.graph = try ProcGraph.init(self.store, self.body, self.stats, self.allocator);
        return &self.graph.?;
    }

    /// Follow a rewrite, when the graph exists; otherwise it is built from
    /// the rewritten procedure when first needed. `scratch` holds the debug
    /// check, which is given back after the rewrite.
    fn update(self: *LazyProcGraph, changes: []const ProcGraph.Change, scratch: Allocator) ResourceError!void {
        const graph = if (self.graph) |*graph| graph else return;
        try graph.update(changes);
        try graph.debugCheck(scratch);
    }
};

/// One round's search for fusion candidates. The round walks the procedure
/// once. A rewrite replaces the rewritten join's statement and what it
/// reaches, so the walk returns to that statement and continues into its new
/// contents instead of starting over.
const Discovery = struct {
    store: *LirStore,
    layouts: *const layout_mod.Store,
    proc: LIR.LirProcSpecId,
    stats: *WorkStats,
    allocator: Allocator,
    analysis: *body_clone.AnalysisScratch,
    /// Every local a statement in the procedure writes a tag to. A join is
    /// fused only when literal tag writes to its parameter produce it, so a
    /// parameter outside this set is decided before its regions are
    /// inventoried. Statements a rewrite leaves unreachable may keep their
    /// target here, which only sends that join on to the full inventory.
    tag_targets: collections.DenseMap(LIR.LocalId, void),
    /// How many jumps enter each join. A join of a refcounted union that one
    /// jump enters takes its match to that jump, whatever produces the union.
    /// A count from before a rewrite only sends a join on to the full
    /// inventory, or leaves it for the next round.
    entries: collections.DenseMap(LIR.JoinPointId, u32),
    /// After the first round, the joins whose verdict the previous round's
    /// rewrites may have changed. Every other join this round meets was
    /// decided by an earlier round, on the statements it still reaches.
    /// Null in the first round, which decides every join.
    stale: ?collections.DenseMap(LIR.CFStmtId, void),
    /// Statements created from this round's start on, which the round
    /// decides whatever `stale` holds.
    first_new_stmt: usize,
    walk: body_clone.ReachableStmts,
    graph: *LazyProcGraph,
    settled: *collections.DenseMap(LIR.CFStmtId, void),
    // Every candidate join's inventory reuses one predecessor map and
    // successor buffer.
    predecessors: collections.DenseMap(LIR.CFStmtId, u32),
    successors: std.ArrayList(LIR.CFStmtId),

    fn init(
        store: *LirStore,
        layouts: *const layout_mod.Store,
        proc: LIR.LirProcSpecId,
        body: LIR.CFStmtId,
        mutated: ?*const collections.DenseMap(LIR.CFStmtId, void),
        graph: *LazyProcGraph,
        settled: *collections.DenseMap(LIR.CFStmtId, void),
        stats: *WorkStats,
        allocator: Allocator,
        analysis: *body_clone.AnalysisScratch,
    ) ResourceError!Discovery {
        stats.discovery_walks += 1;
        var tag_targets = collections.DenseMap(LIR.LocalId, void).init(allocator);
        errdefer tag_targets.deinit();
        var entries = collections.DenseMap(LIR.JoinPointId, u32).init(allocator);
        errdefer entries.deinit();
        var stale: ?collections.DenseMap(LIR.CFStmtId, void) = null;
        errdefer if (stale) |*joins| joins.deinit();
        if (mutated) |rewritten| {
            stale = collections.DenseMap(LIR.CFStmtId, void).init(allocator);
            try scanRewrittenProc(store, body, rewritten, &tag_targets, &entries, &stale.?, allocator);
        } else {
            var targets_walk = try body_clone.ReachableStmts.initWithScratch(store, body, analysis);
            defer targets_walk.deinit();
            while (try targets_walk.next()) |stmt_id| {
                const stmt = store.getCFStmtImmediate(stmt_id);
                try noteProducer(stmt, &tag_targets, &entries);
            }
        }
        var walk = try body_clone.ReachableStmts.initWithScratch(store, body, analysis);
        errdefer walk.deinit();
        return .{
            .store = store,
            .layouts = layouts,
            .proc = proc,
            .stats = stats,
            .allocator = allocator,
            .analysis = analysis,
            .tag_targets = tag_targets,
            .entries = entries,
            .stale = stale,
            .first_new_stmt = store.cfStmtCount(),
            .walk = walk,
            .graph = graph,
            .settled = settled,
            .predecessors = collections.DenseMap(LIR.CFStmtId, u32).init(allocator),
            .successors = .empty,
        };
    }

    fn deinit(self: *Discovery) void {
        self.successors.deinit(self.allocator);
        self.predecessors.deinit();
        self.walk.deinit();
        if (self.stale) |*joins| joins.deinit();
        self.tag_targets.deinit();
        self.entries.deinit();
    }

    /// Continue the walk after the join `join_stmt` declares was rewritten,
    /// creating every statement from `first_new_stmt` on. No match is taken
    /// ahead of those (`EarlierMatch`).
    fn rewrote(self: *Discovery, join_stmt: LIR.CFStmtId, wrappers: []const LIR.CFStmtId, first_new_stmt: usize) ResourceError!void {
        for (first_new_stmt..self.store.cfStmtCount()) |index| {
            const stmt_id: LIR.CFStmtId = @fromBackingInt(@intCast(index));
            try self.settled.put(stmt_id, {});
            const stmt = self.store.getCFStmtImmediate(stmt_id);
            if (stmt.* == .assign_tag) try self.tag_targets.put(stmt.assign_tag.target, {});
        }
        if (self.stale) |*joins| {
            // The join's statement and the wrappers it keeps now reach new
            // statements; this round decides them again.
            try joins.put(join_stmt, {});
            for (wrappers) |wrapper| try joins.put(wrapper, {});
        }
        try self.walk.revisitLast(join_stmt);
    }

    /// Whether this round decides `join_stmt`.
    fn decides(self: *const Discovery, join_stmt: LIR.CFStmtId) bool {
        const stale = self.stale orelse return true;
        return stale.contains(join_stmt) or @as(usize, @backingInt(join_stmt)) >= self.first_new_stmt;
    }

    /// Whether control that leaves the match at `match_start` can come to
    /// another read of the union, one that no new union reaches first.
    /// `match_reads` counts the match's own reads.
    fn readsPastMatch(self: *Discovery, match_start: LIR.CFStmtId, param: LIR.LocalId, union_locals: []const LIR.LocalId, match_reads: *const body_clone.ReadCounts) ResourceError!bool {
        const store = self.store;
        var bodies = collections.DenseMap(LIR.JoinPointId, LIR.CFStmtId).init(self.allocator);
        defer bodies.deinit();
        var stmts = (try self.graph.get()).preds.constIterator();
        while (stmts.next()) |entry| {
            const stmt = store.getCFStmtImmediate(entry.key_ptr.*);
            if (stmt.* == .join) try bodies.put(stmt.join.id, stmt.join.body);
        }
        var reads: body_clone.ReadCounts = .{ .counts = collections.DenseMap(LIR.LocalId, u32).init(self.allocator) };
        defer reads.deinit();
        var visited = collections.DenseMap(LIR.CFStmtId, void).init(self.allocator);
        defer visited.deinit();
        var work = std.ArrayList(LIR.CFStmtId).empty;
        defer work.deinit(self.allocator);
        try work.append(self.allocator, match_start);
        while (work.pop()) |stmt_id| {
            if ((try visited.getOrPut(stmt_id)).found_existing) continue;
            const stmt = store.getCFStmt(stmt_id);
            try body_clone.addStmtReads(store, &reads, stmt);
            if (body_clone.definedTarget(stmt) == param) continue;
            if (stmt == .jump) {
                try work.append(self.allocator, bodies.get(stmt.jump.target).?);
            } else {
                try body_clone.appendStmtSuccessors(store, &work, stmt, self.allocator);
            }
        }
        for (union_locals) |local| {
            if (reads.get(local) != match_reads.get(local)) return true;
        }
        return false;
    }

    /// The next join in the walk that fusion accepts, or null when the round
    /// has decided every join.
    fn nextCandidate(self: *Discovery, allocator: Allocator) ResourceError!?Found {
        const store = self.store;
        const layouts = self.layouts;
        const proc = self.proc;
        const stats = self.stats;
        const analysis = self.analysis;
        const tag_targets = &self.tag_targets;
        const predecessors = &self.predecessors;
        const successors = &self.successors;
        const walk = &self.walk;
        while (try walk.next()) |join_stmt| {
            stats.discovery_statement_visits += 1;
            const node = store.getCFStmtImmediate(join_stmt);
            if (node.* != .join) continue;
            if (!self.decides(join_stmt)) continue;
            const join = node.join;
            const params = store.getLocalSpan(join.params);
            if (params.len != 1 or !store.stmtRowOrDefault(join.extra).maybe_uninitialized_params.isEmpty()) continue;
            if (store.getLocalSpan(store.stmtRowOrDefault(join.extra).retained).len != 0) continue;
            const param = GuardedList.at(params, 0);
            const param_layout = layouts.getLayout(store.getLocal(param).layout_idx);
            if (param_layout.tag != .tag_union) continue;
            const counted = layouts.layoutContainsRefcounted(param_layout);
            if (!tag_targets.contains(param) and !(counted and self.entries.contains(join.id))) continue;

            var wrappers = std.ArrayList(LIR.CFStmtId).empty;
            var keep_wrappers = false;
            defer if (!keep_wrappers) wrappers.deinit(allocator);
            var match_start = join.body;
            while (store.getCFStmtImmediate(match_start).* == .join) {
                try wrappers.append(allocator, match_start);
                match_start = store.getCFStmtImmediate(match_start).join.remainder;
            }

            var matched_value = param;
            var match_stmt = match_start;
            var alias_sources = std.ArrayList(LIR.LocalId).empty;
            defer alias_sources.deinit(allocator);
            while (true) {
                const alias_node = store.getCFStmtImmediate(match_stmt);
                if (alias_node.* != .assign_ref or alias_node.assign_ref.op.kind != .local) break;
                if (alias_node.assign_ref.op.source != matched_value) break;
                try alias_sources.append(allocator, matched_value);
                matched_value = alias_node.assign_ref.target;
                match_stmt = alias_node.assign_ref.next;
            }

            const match_node = store.getCFStmtImmediate(match_stmt);
            const immediate: ?LIR.CFStmtId = if (match_node.* == .assign_ref and match_node.assign_ref.op.kind == .discriminant) blk: {
                const discriminant = match_node.assign_ref;
                if (discriminant.op.source != matched_value) break :blk null;
                const switch_node = store.getCFStmtImmediate(discriminant.next);
                if (switch_node.* != .switch_stmt or switch_node.switch_stmt.cond != discriminant.target) break :blk null;
                break :blk discriminant.next;
            } else if (match_node.* == .switch_stmt and match_node.switch_stmt.cond == matched_value)
                match_stmt
            else
                null;
            const switch_stmt = immediate orelse {
                if (!counted or !tag_targets.contains(param)) continue;
                const earlier = try EarlierMatch.find(self, join_stmt, param, allocator) orelse continue;
                return .{ .earlier = earlier };
            };
            const switch_node = store.getCFStmt(switch_stmt);
            if (switch_node.switch_stmt.continuation != null) continue;

            var union_locals = std.ArrayList(LIR.LocalId).empty;
            errdefer union_locals.deinit(allocator);
            try union_locals.append(allocator, param);
            for (alias_sources.items) |source| {
                if (source != param) try union_locals.append(allocator, source);
            }
            if (matched_value != param) try union_locals.append(allocator, matched_value);

            // The consumer may re-enter the match with a new value, jumping back
            // to the union join from an arm or from later code. Such an edge is a
            // producer the union join must still receive, and it lies inside the
            // region the hoisted continuations would enclose, so fusion cannot
            // keep every jump in scope; the join stays as lowered.
            var body_facts = try RegionFacts.init(store, join.body, stats, allocator, analysis);
            defer body_facts.deinit();
            if (body_facts.jump_targets.contains(join.id)) {
                union_locals.deinit(allocator);
                continue;
            }

            const join_reads = &body_facts.reads;
            const release_reads = &body_facts.releases;
            var aliases_are_linear = true;
            for (alias_sources.items) |source| {
                if (join_reads.get(source) != 1 + release_reads.get(source)) {
                    aliases_are_linear = false;
                    break;
                }
            }
            // A statement the match jumps out to may read the union too: one
            // outside the consumer, or in the continuation a wrapper declares.
            if (aliases_are_linear) {
                const proc_reads = &(try self.graph.get()).reads;
                var match_facts: ?RegionFacts = if (wrappers.items.len == 0) null else try RegionFacts.init(store, match_start, stats, allocator, analysis);
                defer if (match_facts) |*facts| facts.deinit();
                const match_reads = if (match_facts) |*facts| &facts.reads else join_reads;
                for (union_locals.items) |local| {
                    if (match_reads.get(local) == proc_reads.get(local)) continue;
                    aliases_are_linear = !try self.readsPastMatch(match_start, param, union_locals.items, match_reads);
                    break;
                }
            }
            if (!aliases_are_linear) {
                union_locals.deinit(allocator);
                continue;
            }
            if (match_node.* == .assign_ref and join_reads.get(match_node.assign_ref.target) != 1) {
                union_locals.deinit(allocator);
                continue;
            }

            var builds = std.ArrayList(BuildSite).empty;
            errdefer builds.deinit(allocator);
            var variants = Variants.init(allocator);
            var keep_variants = false;
            defer if (!keep_variants) variants.deinit();
            var consistent_payloads = true;
            // Edges that carry a constant read from static data. Whether a
            // constant is built in place or read from static data is a
            // representation choice compile-time evaluation makes, and it
            // must not decide whether the literal edges beside it fuse: such
            // an edge keeps the union join, still matching, and every literal
            // edge is redirected around it.
            var constants = std.ArrayList(ConstantEdge).empty;
            defer constants.deinit(allocator);
            var jumps = std.ArrayList(LIR.CFStmtId).empty;
            defer jumps.deinit(allocator);
            predecessors.clearRetainingCapacity();
            successors.clearRetainingCapacity();
            var remainder_walk = try body_clone.ReachableStmts.initWithScratch(store, join.remainder, analysis);
            defer remainder_walk.deinit();
            stats.inventory_walks += 1;
            while (try remainder_walk.next()) |stmt_id| {
                stats.inventory_statement_visits += 1;
                successors.clearRetainingCapacity();
                try body_clone.appendSuccessors(store, successors, stmt_id, self.allocator);
                for (successors.items) |next| try predecessors.put(next, (predecessors.get(next) orelse 0) + 1);
                const stmt = store.getCFStmtImmediate(stmt_id);
                if (stmt.* == .jump and stmt.jump.target == join.id) try jumps.append(allocator, stmt_id);
                if (constantEdge(store, stmt.*, param, join.id)) |constant| {
                    try constants.append(allocator, constant);
                    continue;
                }
                if (stmt.* != .assign_tag) continue;
                const assign = stmt.assign_tag;
                if (assign.target != param) continue;
                const edge_jump = producerEdgeJump(store, assign.next, param, assign.payload, join.id) orelse continue;
                const build: BuildSite = .{
                    .stmt = stmt_id,
                    .edge_jump = edge_jump,
                    .variant_index = assign.variant_index,
                    .discriminant = assign.discriminant,
                    .payload = .of(assign.payload),
                };
                try builds.append(allocator, build);
                const variant: Variant = .{
                    .variant_index = build.variant_index,
                    .discriminant = build.discriminant,
                    .has_payload = build.payload != .none,
                };
                if (!try variants.add(variant, stats)) consistent_payloads = false;
                // Every producer's payload must be checked, including duplicates
                // of a variant whose consumer only needs to be analyzed once.
                const payload_layout = variantPayloadLayout(store, layouts, param, build.variant_index);
                if (payload_layout) |expected| {
                    if (build.payload.get()) |payload| {
                        if (store.getLocal(payload).layout_idx != expected) consistent_payloads = false;
                    }
                } else consistent_payloads = false;
            }
            // Any other edge carries a union the procedure computes, such as a
            // call's result. The join stays for it, and redirecting the
            // literal edges around the join frees what only another arm reads
            // from staying live across their producers. That matters where the
            // union can hold refcounted data; an `and` or `or` of comparisons
            // keeps its join as lowered.
            const computed_edges = builds.items.len + constants.items.len != jumps.items.len;
            if (jumps.items.len == 0 or (builds.items.len == 0 and !computed_edges and jumps.items.len != 1) or (computed_edges and !counted)) {
                builds.deinit(allocator);
                union_locals.deinit(allocator);
                continue;
            }
            // A producer edge's statements may also be reached from elsewhere:
            // lowering shares a jump between a constructor's continuation and the
            // body of a join it declared for the same result. Redirecting the
            // constructor's edge leaves that other path arriving at the union
            // join with whatever it holds, so the join must stay for it.
            var shared_edge = false;
            {
                for (builds.items) |build| {
                    var current = store.getCFStmtImmediate(build.stmt).assign_tag.next;
                    while (true) {
                        if ((predecessors.get(current) orelse 0) != 1) shared_edge = true;
                        if (current == build.edge_jump) break;
                        current = edgeStmt(store, current).next;
                    }
                }
            }
            if (!consistent_payloads) {
                builds.deinit(allocator);
                union_locals.deinit(allocator);
                continue;
            }
            var branch_facts = RegionCache.init(allocator, analysis);
            var keep_branch_facts = false;
            defer if (!keep_branch_facts) branch_facts.deinit();
            try variants.resolveTargets(store, switch_node.switch_stmt, stats);
            if (!try branchesUseOnlyPayloads(store, layouts, matched_value, param, &variants, &branch_facts, stats)) {
                builds.deinit(allocator);
                union_locals.deinit(allocator);
                continue;
            }
            const known_edges_cover = if (builds.items.len == 0) false else classifyJoinTagUses(store, layouts, &body_facts, matched_value, match_stmt, &variants, stats) orelse {
                builds.deinit(allocator);
                union_locals.deinit(allocator);
                continue;
            };
            const complete = known_edges_cover and !shared_edge and !computed_edges and constants.items.len == 0;
            const sole_edge = if (!complete and !shared_edge and jumps.items.len == builds.items.len + 1)
                try SoleEdge.find(store, predecessors, join.remainder, jumps.items, builds.items, param, analysis)
            else
                null;
            var split: ?Split = null;
            var keep_split = false;
            defer if (split) |*owned| if (!keep_split) owned.deinit(allocator);
            if (computed_edges and !shared_edge and sole_edge == null and match_node.* == .assign_ref) {
                split = .{};
                const found = try split.?.findEdges(store, predecessors, join.remainder, jumps.items, builds.items, constants.items, param, analysis, allocator);
                if (found) try split.?.routeBranches(store, layouts, switch_node.switch_stmt, matched_value, union_locals.items, &variants, &branch_facts, stats, allocator);
                if (!found or !split.?.routesAny()) {
                    split.?.deinit(allocator);
                    split = null;
                }
            }
            if (builds.items.len == 0 and sole_edge == null and split == null) {
                builds.deinit(allocator);
                union_locals.deinit(allocator);
                continue;
            }
            const shared_wrappers = wrappers.items.len != 0 and
                try hasExternalWrapperEntry(store, try self.graph.get(), join_stmt, join.body, wrappers.items, stats, allocator);
            keep_wrappers = true;
            keep_variants = true;
            keep_branch_facts = true;
            keep_split = true;
            return .{ .fuse = .{
                .proc = proc,
                .join_stmt = join_stmt,
                .param = param,
                .matched_value = matched_value,
                .builds = builds,
                .variants = variants,
                .branch_facts = branch_facts,
                .union_locals = union_locals,
                .wrappers = wrappers,
                .shared_wrappers = shared_wrappers,
                .match_start = match_start,
                .complete = complete,
                .sole_edge = sole_edge,
                .split = split,
            } };
        }
        return null;
    }
};

/// What a round's walk stops at.
const Found = union(enum) {
    fuse: Candidate,
    earlier: EarlierMatch,
};

/// A match on a union join's value that other statements come before, which
/// never touch the value. Taking the match first, with a copy of those
/// statements at the start of each arm, runs the same statements in the same
/// order on every path, and leaves the match where fusion can reach it.
///
/// Statements are copied once at most: neither a statement a copy was made of
/// nor one a rewrite created is ever copied. A procedure therefore grows by at
/// most its own size for each arm of its widest match, however its matches
/// nest and follow each other.
const EarlierMatch = struct {
    join_stmt: LIR.CFStmtId,
    /// The first statement of the union join's body.
    start: LIR.CFStmtId,
    read: LIR.CFStmtId,
    switch_stmt: LIR.CFStmtId,
    /// The joins declared before the match that only its arms jump to. They
    /// stay around the match.
    wrappers: std.ArrayList(LIR.CFStmtId) = .empty,
    /// The statements that name the value again. They stay before the match.
    aliases: std.ArrayList(LIR.CFStmtId) = .empty,
    /// The statements the arms get copies of.
    moved: std.ArrayList(LIR.CFStmtId) = .empty,

    fn deinit(self: *EarlierMatch, allocator: Allocator) void {
        self.wrappers.deinit(allocator);
        self.aliases.deinit(allocator);
        self.moved.deinit(allocator);
    }

    fn find(discovery: *Discovery, join_stmt: LIR.CFStmtId, param: LIR.LocalId, allocator: Allocator) ResourceError!?EarlierMatch {
        const store = discovery.store;
        const start = store.getCFStmtImmediate(join_stmt).join.body;
        var between = std.ArrayList(LIR.CFStmtId).empty;
        defer between.deinit(allocator);
        var walk = ResultWalk.init(allocator, store, &between);
        defer walk.deinit();
        const found = try walk.find(param, start) orelse return null;
        const read = store.getCFStmtImmediate(found.read);
        if (read.* != .assign_ref) return null;
        const switch_stmt = store.getCFStmtImmediate(found.switch_stmt).switch_stmt;
        if (switch_stmt.continuation != null) return null;

        // How many jumps on the way enter each join declared on the way.
        var entered = collections.DenseMap(LIR.JoinPointId, u32).init(allocator);
        defer entered.deinit();
        for (between.items) |stmt_id| {
            const stmt = store.getCFStmtImmediate(stmt_id);
            if (stmt.* != .jump) continue;
            const entry = try entered.getOrPut(stmt.jump.target);
            entry.value_ptr.* = if (entry.found_existing) entry.value_ptr.* + 1 else 1;
        }
        var self: EarlierMatch = .{ .join_stmt = join_stmt, .start = start, .read = found.read, .switch_stmt = found.switch_stmt };
        var keep = false;
        defer if (!keep) self.deinit(allocator);
        try self.aliases.appendSlice(allocator, walk.aliases.items);
        const graph = try discovery.graph.get();
        // Fusion takes the match only where nothing but the match and its arms
        // reads the value.
        for (walk.aliases.items) |stmt_id| {
            if (graph.reads.get(store.getCFStmtImmediate(stmt_id).assign_ref.op.source) != 1) return null;
        }
        for (between.items) |stmt_id| {
            if (std.mem.findScalar(LIR.CFStmtId, walk.aliases.items, stmt_id) != null) continue;
            const stmt = store.getCFStmtImmediate(stmt_id);
            if (stmt.* == .join) {
                const jumps = entered.get(stmt.join.id) orelse {
                    // Another path into the declaration keeps it where it is.
                    if (graph.predecessors(stmt_id).len != 1) return null;
                    try self.wrappers.append(allocator, stmt_id);
                    continue;
                };
                // A jump from an arm would enter a copy it is not part of.
                if (jumps != discovery.entries.get(stmt.join.id)) return null;
                if (!store.stmtRowOrDefault(stmt.join.extra).maybe_uninitialized_params.isEmpty()) return null;
            }
            if (discovery.settled.contains(stmt_id)) return null;
            try self.moved.append(allocator, stmt_id);
        }
        if (!try freesAnArm(store, discovery.layouts, switch_stmt, allocator)) return null;
        if (graph.reads.get(read.assign_ref.op.source) != 1 + try armPayloads(store, found.switch_stmt, read.assign_ref.op.source, allocator)) return null;
        for (self.moved.items) |stmt_id| try discovery.settled.put(stmt_id, {});
        keep = true;
        return self;
    }

    /// Whether some arm reads counted data from before the match that another
    /// arm does not. Only then does it matter to a producer which arm its
    /// value goes to: what the other arms read need not outlive it.
    fn freesAnArm(store: *const LirStore, layouts: *const layout_mod.Store, switch_stmt: @FieldType(LIR.CFStmt, "switch_stmt"), allocator: Allocator) ResourceError!bool {
        var arms = std.ArrayList(LIR.CFStmtId).empty;
        defer arms.deinit(allocator);
        try appendArms(store, switch_stmt, &arms, allocator);
        var readers = collections.DenseMap(LIR.LocalId, u32).init(allocator);
        defer readers.deinit();
        for (arms.items) |arm| {
            var reads = ArmReads.init(store, allocator);
            defer reads.deinit();
            try reads.collect(arm);
            for (reads.whole.items) |local| {
                if (reads.writers.contains(local)) continue;
                if (!layouts.layoutContainsRefcounted(layouts.getLayout(store.getLocal(local).layout_idx))) continue;
                const reader = try readers.getOrPut(local);
                reader.value_ptr.* = if (reader.found_existing) reader.value_ptr.* + 1 else 1;
            }
        }
        var entries = readers.constIterator();
        while (entries.next()) |entry| if (entry.value_ptr.* < arms.items.len) return true;
        return false;
    }

    /// How many times the arms take a payload out of `value`.
    fn armPayloads(store: *const LirStore, switch_stmt: LIR.CFStmtId, value: LIR.LocalId, allocator: Allocator) ResourceError!u32 {
        var walk = try body_clone.ReachableStmts.initWithAllocator(store, switch_stmt, allocator);
        defer walk.deinit();
        var taken: u32 = 0;
        while (try walk.next()) |stmt_id| {
            const stmt = store.getCFStmtImmediate(stmt_id);
            if (stmt.* != .assign_ref or stmt.assign_ref.op.source != value) continue;
            taken += @intFromBool(stmt.assign_ref.op.kind == .tag_payload or stmt.assign_ref.op.kind == .tag_payload_struct);
        }
        return taken;
    }

    /// Every statement `switch_stmt` can go on to, once.
    fn appendArms(store: *const LirStore, switch_stmt: @FieldType(LIR.CFStmt, "switch_stmt"), arms: *std.ArrayList(LIR.CFStmtId), allocator: Allocator) ResourceError!void {
        try arms.append(allocator, switch_stmt.default_branch);
        const branches = store.getCFSwitchBranches(switch_stmt.branches);
        for (0..branches.len) |index| {
            const arm = GuardedList.at(branches, index).body;
            if (std.mem.findScalar(LIR.CFStmtId, arms.items, arm) == null) try arms.append(allocator, arm);
        }
    }

    fn apply(self: *const EarlierMatch, store: *LirStore, join_params: *body_clone.JoinParamIndex, new_locals: *NewLocals, proc_reads: *const body_clone.ReadCounts, allocator: Allocator) ResourceError!void {
        const switch_stmt = store.getCFStmt(self.switch_stmt).switch_stmt;
        var reads: body_clone.ReadCounts = .{ .counts = collections.DenseMap(LIR.LocalId, u32).init(allocator) };
        defer reads.deinit();
        var defs: body_clone.ReadCounts = .{ .counts = collections.DenseMap(LIR.LocalId, u32).init(allocator) };
        defer defs.deinit();
        for (self.moved.items) |stmt_id| {
            const stmt = store.getCFStmt(stmt_id);
            try body_clone.addStmtReads(store, &reads, stmt);
            try body_clone.addStmtDefs(store, &defs, stmt);
        }
        // What the copied statements define for themselves is renamed. What
        // anything else reads keeps its local, and so does the descriptor it
        // names: every path runs one copy.
        var kept = collections.DenseMap(LIR.LocalId, void).init(allocator);
        defer kept.deinit();
        var defined = defs.counts.constIterator();
        while (defined.next()) |entry| {
            const local = entry.key_ptr.*;
            if (reads.get(local) == proc_reads.get(local)) continue;
            try kept.put(local, {});
            if (store.getLocal(local).dyn) |dyn| try kept.put(dyn.desc, {});
        }
        // A join takes parameters of its own in each copy. One that something
        // else reads is an ordinary local, given its value where the copied
        // join's body starts.
        var escaping = std.ArrayList(EscapingParam).empty;
        defer escaping.deinit(allocator);
        for (self.moved.items) |stmt_id| {
            const stmt = store.getCFStmtImmediate(stmt_id);
            if (stmt.* != .join) continue;
            const params = store.getLocalSpan(stmt.join.params);
            // Each is given its value in front of the ones listed before it,
            // so a dynamic value comes after the descriptor it names.
            for ([_]bool{ true, false }) |dynamic| {
                for (0..params.len) |index| {
                    const param = GuardedList.at(params, index);
                    if ((store.getLocal(param).dyn != null) != dynamic or !kept.remove(param)) continue;
                    try escaping.append(allocator, .{ .join_stmt = stmt_id, .param = param });
                    join_params.forgetParam(param);
                }
            }
        }

        var arms = std.ArrayList(LIR.CFStmtId).empty;
        defer arms.deinit(allocator);
        try appendArms(store, switch_stmt, &arms, allocator);
        const copies = try allocator.alloc(LIR.CFStmtId, arms.items.len);
        defer allocator.free(copies);
        for (arms.items, copies) |arm, *copy| {
            var cloner = try body_clone.BodyCloner(ArmPrefixRewriter).initWithFreshDeclaredJoinsAndAllocator(store, .{
                .match = self,
                .arm = arm,
                .kept = &kept,
                .defs = &defs,
            }, self.start, join_params, allocator);
            defer cloner.deinit();
            copy.* = try cloner.cloneStmt(self.start);
            for (escaping.items) |escape| {
                const copied_join = cloner.stmt_map.get(escape.join_stmt).?;
                const body = try store.addCFStmt(.{ .assign_ref = .{
                    .target = escape.param,
                    .op = LIR.RefOp.local(try cloner.mapLocal(escape.param)),
                    .next = store.getCFStmtImmediate(copied_join).join.body,
                } }, fusionOrigin(store.stmtOrigin(escape.join_stmt)));
                store.getCFStmtPtr(copied_join).join.body = body;
            }
            try new_locals.appendSlice(cloner.new_locals.items);
        }

        const old_branches = store.getCFSwitchBranches(switch_stmt.branches);
        const branches = try allocator.alloc(LIR.CFSwitchBranch, old_branches.len);
        defer allocator.free(branches);
        for (branches, 0..) |*branch, index| {
            branch.* = GuardedList.at(old_branches, index);
            branch.body = copies[std.mem.findScalar(LIR.CFStmtId, arms.items, branch.body).?];
        }
        var match = switch_stmt;
        match.branches = try store.addCFSwitchBranches(branches);
        match.default_branch = copies[0];
        var next = try store.addCFStmt(.{ .switch_stmt = match }, fusionOrigin(store.stmtOrigin(self.switch_stmt)));
        next = try self.placeBefore(store, self.read, next);
        var index = self.aliases.items.len;
        while (index > 0) {
            index -= 1;
            next = try self.placeBefore(store, self.aliases.items[index], next);
        }
        index = self.wrappers.items.len;
        while (index > 0) {
            index -= 1;
            store.getCFStmtPtr(self.wrappers.items[index]).join.remainder = next;
            next = self.wrappers.items[index];
        }
        store.getCFStmtPtr(self.join_stmt).join.body = next;
    }

    /// A parameter of a join before the match that something after it reads.
    const EscapingParam = struct { join_stmt: LIR.CFStmtId, param: LIR.LocalId };

    /// `stmt` again, with `next` after it.
    fn placeBefore(_: *const EarlierMatch, store: *LirStore, stmt_id: LIR.CFStmtId, next: LIR.CFStmtId) ResourceError!LIR.CFStmtId {
        var stmt = store.getCFStmt(stmt_id);
        body_clone.setLinearNext(&stmt, next);
        return store.addCFStmt(stmt, fusionOrigin(store.stmtOrigin(stmt_id)));
    }
};

/// The locals an arm reads. Building a record or tag, naming a value again and
/// reading a part out of one read nothing themselves: only what something else
/// reads of the result counts, and of a record only the fields it reads.
const ArmReads = struct {
    store: *const LirStore,
    allocator: Allocator,
    /// The locals the arm defines or writes, and the last statement in `links`
    /// that gives each one its value.
    writers: collections.DenseMap(LIR.LocalId, ?u32),
    links: std.ArrayList(Writer) = .empty,
    /// The locals read, in the order they were found, and whether each was.
    whole: std.ArrayList(LIR.LocalId) = .empty,
    is_read: collections.DenseMap(LIR.LocalId, void),
    /// The fields read of locals.
    fields: std.AutoArrayHashMapUnmanaged(Field, void) = .empty,

    const Writer = struct { stmt: LIR.CFStmtId, earlier: ?u32 };
    const Field = struct { local: LIR.LocalId, index: u32 };

    fn init(store: *const LirStore, allocator: Allocator) ArmReads {
        return .{ .store = store, .allocator = allocator, .writers = .init(allocator), .is_read = .init(allocator) };
    }

    fn deinit(self: *ArmReads) void {
        self.writers.deinit();
        self.links.deinit(self.allocator);
        self.whole.deinit(self.allocator);
        self.is_read.deinit();
        self.fields.deinit(self.allocator);
    }

    fn collect(self: *ArmReads, arm: LIR.CFStmtId) ResourceError!void {
        const store = self.store;
        var direct: body_clone.ReadCounts = .{ .counts = collections.DenseMap(LIR.LocalId, u32).init(self.allocator) };
        defer direct.deinit();
        var defs: body_clone.ReadCounts = .{ .counts = collections.DenseMap(LIR.LocalId, u32).init(self.allocator) };
        defer defs.deinit();
        var walk = try body_clone.ReachableStmts.initWithAllocator(store, arm, self.allocator);
        defer walk.deinit();
        while (try walk.next()) |stmt_id| {
            const stmt = store.getCFStmt(stmt_id);
            if (passesOn(stmt)) |target| {
                const entry = try self.writers.getOrPut(target);
                try self.links.append(self.allocator, .{ .stmt = stmt_id, .earlier = if (entry.found_existing) entry.value_ptr.* else null });
                entry.value_ptr.* = @intCast(self.links.items.len - 1);
                continue;
            }
            try body_clone.addStmtReads(store, &direct, stmt);
            try body_clone.addStmtDefs(store, &defs, stmt);
        }
        var defined = defs.counts.constIterator();
        while (defined.next()) |entry| {
            const writer = try self.writers.getOrPut(entry.key_ptr.*);
            if (!writer.found_existing) writer.value_ptr.* = null;
        }
        var read = direct.counts.constIterator();
        while (read.next()) |entry| try self.addWhole(entry.key_ptr.*);

        var next_whole: usize = 0;
        var next_field: usize = 0;
        while (true) {
            if (next_whole < self.whole.items.len) {
                try self.follow(self.whole.items[next_whole], null);
                next_whole += 1;
            } else if (next_field < self.fields.count()) {
                const field = self.fields.keys()[next_field];
                try self.follow(field.local, field.index);
                next_field += 1;
            } else break;
        }
    }

    fn addWhole(self: *ArmReads, local: LIR.LocalId) ResourceError!void {
        if ((try self.is_read.getOrPut(local)).found_existing) return;
        try self.whole.append(self.allocator, local);
    }

    /// What `stmt` defines, where it only passes on what it reads.
    fn passesOn(stmt: LIR.CFStmt) ?LIR.LocalId {
        return switch (stmt) {
            .assign_ref => |assign| assign.target,
            .assign_struct => |assign| assign.target,
            .assign_tag => |assign| assign.target,
            .init_uninitialized, .assign_literal, .assign_call, .assign_call_erased, .assign_packed_erased_fn, .assign_low_level, .assign_list, .store_struct, .store_tag, .set_local, .dyn, .debug, .expect, .expect_err, .runtime_error, .comptime_exhaustiveness_failed, .incref, .decref, .decref_if_initialized, .free, .switch_stmt, .switch_initialized_payload, .str_match, .str_match_set, .join, .jump, .ret, .crash => null,
        };
    }

    /// Note what gives `local`, or its field `index`, its value.
    fn follow(self: *ArmReads, local: LIR.LocalId, index: ?u32) ResourceError!void {
        const last = self.writers.get(local) orelse {
            // The arm reads part of a value from before it.
            return self.addWhole(local);
        };
        var link = last;
        while (link) |position| {
            const writer = self.links.items[position];
            link = writer.earlier;
            switch (self.store.getCFStmt(writer.stmt)) {
                .assign_ref => |assign| {
                    const source = assign.op.source;
                    if (assign.op.kind == .field) {
                        try self.fields.put(self.allocator, .{ .local = source, .index = assign.op.index }, {});
                    } else if (index != null and assign.op.kind == .local) {
                        try self.fields.put(self.allocator, .{ .local = source, .index = index.? }, {});
                    } else {
                        try self.addWhole(source);
                    }
                },
                .assign_struct => |assign| {
                    const fields = self.store.getLocalSpan(assign.fields);
                    if (index) |field| {
                        try self.addWhole(GuardedList.at(fields, field));
                    } else for (0..fields.len) |field| {
                        try self.addWhole(GuardedList.at(fields, field));
                    }
                },
                .assign_tag => |assign| if (assign.payload) |held| try self.addWhole(held),
                .init_uninitialized, .assign_literal, .assign_call, .assign_call_erased, .assign_packed_erased_fn, .assign_low_level, .assign_list, .store_struct, .store_tag, .set_local, .dyn, .debug, .expect, .expect_err, .runtime_error, .comptime_exhaustiveness_failed, .incref, .decref, .decref_if_initialized, .free, .switch_stmt, .switch_initialized_payload, .str_match, .str_match_set, .join, .jump, .ret, .crash => unreachable, // `passesOn` names every statement in `links`
            }
        }
    }
};

/// Copies the statements before an `EarlierMatch` in front of one arm.
const ArmPrefixRewriter = struct {
    match: *const EarlierMatch,
    arm: LIR.CFStmtId,
    /// The locals the copied statements define.
    defs: *const body_clone.ReadCounts,
    /// The defined locals that every copy defines, rather than one of its own.
    kept: *const collections.DenseMap(LIR.LocalId, void),

    pub fn preserveLocal(self: *ArmPrefixRewriter, local: LIR.LocalId) bool {
        return self.defs.get(local) == 0 or self.kept.contains(local);
    }

    pub fn interceptStmt(self: *ArmPrefixRewriter, _: anytype, id: LIR.CFStmtId, stmt: LIR.CFStmt, _: LIR.StmtOrigin) ResourceError!body_clone.Intercept {
        if (id == self.match.switch_stmt) return .{ .done = self.arm };
        if (id == self.match.read) return body_clone.Intercept.one(body_clone.linearNext(stmt));
        if (std.mem.findScalar(LIR.CFStmtId, self.match.aliases.items, id) != null) return body_clone.Intercept.one(body_clone.linearNext(stmt));
        if (std.mem.findScalar(LIR.CFStmtId, self.match.wrappers.items, id) != null) return body_clone.Intercept.one(stmt.join.remainder);
        return .none;
    }

    pub fn finishIntercept(_: *ArmPrefixRewriter, _: anytype, _: LIR.CFStmtId, _: LIR.CFStmt, _: LIR.StmtOrigin, cloned: []const LIR.CFStmtId) ResourceError!LIR.CFStmtId {
        return cloned[0];
    }
};

/// Note the local a statement writes a tag to, or the join it jumps to.
fn noteProducer(
    stmt: *const LIR.CFStmt,
    tag_targets: *collections.DenseMap(LIR.LocalId, void),
    entries: *collections.DenseMap(LIR.JoinPointId, u32),
) ResourceError!void {
    if (stmt.* == .assign_tag) try tag_targets.put(stmt.assign_tag.target, {});
    if (stmt.* != .jump) return;
    const entry = try entries.getOrPut(stmt.jump.target);
    entry.value_ptr.* = if (entry.found_existing) entry.value_ptr.* + 1 else 1;
}

/// Walk the procedure once after a round that rewrote the statements in
/// `mutated`: record every local a statement writes a tag to, and every join
/// from which a rewritten statement is reachable, whose verdict may have
/// changed. Structural successors form a DAG, so a statement is finished
/// only after every successor is.
fn scanRewrittenProc(
    store: *const LirStore,
    body: LIR.CFStmtId,
    mutated: *const collections.DenseMap(LIR.CFStmtId, void),
    tag_targets: *collections.DenseMap(LIR.LocalId, void),
    entries: *collections.DenseMap(LIR.JoinPointId, u32),
    stale: *collections.DenseMap(LIR.CFStmtId, void),
    allocator: Allocator,
) ResourceError!void {
    const Frame = struct { stmt: LIR.CFStmtId, finished: bool };
    // Entered statements, each mapped once finished to whether it reaches a
    // rewritten statement.
    var reaches = collections.DenseMap(LIR.CFStmtId, bool).init(allocator);
    defer reaches.deinit();
    var stack = std.ArrayList(Frame).empty;
    defer stack.deinit(allocator);
    var successors = std.ArrayList(LIR.CFStmtId).empty;
    defer successors.deinit(allocator);
    try stack.append(allocator, .{ .stmt = body, .finished = false });
    while (stack.pop()) |frame| {
        if (!frame.finished) {
            const entry = try reaches.getOrPut(frame.stmt);
            if (entry.found_existing) continue;
            entry.value_ptr.* = false;
            const stmt = store.getCFStmtImmediate(frame.stmt);
            try noteProducer(stmt, tag_targets, entries);
            try stack.append(allocator, .{ .stmt = frame.stmt, .finished = true });
            successors.clearRetainingCapacity();
            try body_clone.appendSuccessors(store, &successors, frame.stmt, allocator);
            for (successors.items) |next| try stack.append(allocator, .{ .stmt = next, .finished = false });
            continue;
        }
        var hit = mutated.contains(frame.stmt);
        successors.clearRetainingCapacity();
        try body_clone.appendSuccessors(store, &successors, frame.stmt, allocator);
        for (successors.items) |next| {
            if (reaches.get(next).?) hit = true;
        }
        reaches.getPtr(frame.stmt).?.* = hit;
        if (hit and store.getCFStmtImmediate(frame.stmt).* == .join) try stale.put(frame.stmt, {});
    }
}

/// Whether a statement outside `owner` and its consumer enters one of the
/// consumer's wrapper joins.
fn hasExternalWrapperEntry(
    store: *LirStore,
    graph: *const ProcGraph,
    owner: LIR.CFStmtId,
    consumer: LIR.CFStmtId,
    wrappers: []const LIR.CFStmtId,
    stats: *WorkStats,
    allocator: Allocator,
) ResourceError!bool {
    var inside = collections.DenseMap(LIR.CFStmtId, void).init(allocator);
    defer inside.deinit();
    var consumer_walk = try body_clone.ReachableStmts.initWithAllocator(store, consumer, allocator);
    defer consumer_walk.deinit();
    stats.inventory_walks += 1;
    while (try consumer_walk.next()) |stmt| {
        stats.inventory_statement_visits += 1;
        try inside.put(stmt, {});
    }
    for (wrappers) |wrapper| {
        for (graph.predecessors(wrapper)) |pred| {
            if (pred != owner and !inside.contains(pred)) return true;
        }
    }
    return false;
}

const ConsumerRewriter = struct {
    /// Definitions in the consumer, by local.
    defs: *const body_clone.ReadCounts,
    outside: *const OutsideReads,
    body_reads: *const body_clone.ReadCounts,

    /// A local the consumer does not define, or one whose binder the copy
    /// keeps, is the same local in the copy.
    pub fn preserveLocal(self: *ConsumerRewriter, local: LIR.LocalId) bool {
        return self.defs.get(local) == 0 or self.outside.keepsBinder(self.body_reads, local);
    }

    pub fn cloneRet(_: *ConsumerRewriter, cloner: anytype, value: LIR.LocalId, origin: LIR.StmtOrigin) ResourceError!LIR.CFStmtId {
        return cloner.store.addCFStmt(.{ .ret = .{ .value = try cloner.mapLocal(value) } }, origin);
    }
};

fn cloneSharedConsumer(
    store: *LirStore,
    join_params: *body_clone.JoinParamIndex,
    candidate: *const Candidate,
    new_locals: *NewLocals,
    graph: *const ProcGraph,
    allocator: Allocator,
) ResourceError!void {
    const body = store.getCFStmtImmediate(candidate.join_stmt).join.body;
    var defs = try body_clone.collectReachableDefinitionsWithAllocator(store, body, allocator);
    defer defs.deinit();
    const outside: OutsideReads = .{ .proc_reads = &graph.reads, .join_params = join_params };
    var body_reads = try body_clone.countReachableReadsWithAllocator(store, body, allocator);
    defer body_reads.deinit();
    var cloner = try body_clone.BodyCloner(ConsumerRewriter).initWithFreshDeclaredJoinsAndAllocator(store, .{
        .defs = &defs,
        .outside = &outside,
        .body_reads = &body_reads,
    }, body, join_params, allocator);
    defer cloner.deinit();
    const cloned = try cloner.cloneStmt(body);
    try new_locals.appendSlice(cloner.new_locals.items);
    store.getCFStmtPtr(candidate.join_stmt).join.body = cloned;
}

/// Whether `stmt` starts an edge that carries a constant read from static
/// data into `param` and jumps to `join_id`: the read writes `param`
/// itself, or a local the edge then moves into `param`, as a read of a
/// stored constant does.
fn constantEdge(store: *const LirStore, stmt: LIR.CFStmt, param: LIR.LocalId, join_id: LIR.JoinPointId) ?ConstantEdge {
    if (stmt != .assign_literal or stmt.assign_literal.value != .static_data) return null;
    const read = stmt.assign_literal;
    const discriminant = store.literalExtra(read.value).discriminant;
    if (read.target == param) {
        const jump = producerEdgeJump(store, read.next, param, null, join_id) orelse return null;
        return .{ .jump = jump, .discriminant = discriminant };
    }
    const move = store.getCFStmtImmediate(read.next).*;
    if (move != .set_local) return null;
    const set = move.set_local;
    if (set.target != param or set.value != read.target or set.mode != .initialize_join_param) return null;
    const jump = producerEdgeJump(store, set.next, param, read.target, join_id) orelse return null;
    return .{ .jump = jump, .discriminant = discriminant };
}

/// An edge that carries a constant read from static data, and the constant's
/// tag where its producer recorded it.
const ConstantEdge = struct {
    jump: LIR.CFStmtId,
    discriminant: ?u32,
};

/// Follow a producer edge from the statement after its constructor to the
/// jump into the join. Lowering releases values the arm has finished with
/// between the two, and such releases never touch the union or its payload,
/// so the edge is still an exact producer of one variant. Anything else on
/// the edge makes it opaque.
fn producerEdgeJump(
    store: *const LirStore,
    start: LIR.CFStmtId,
    param: LIR.LocalId,
    payload: ?LIR.LocalId,
    join_id: LIR.JoinPointId,
) ?LIR.CFStmtId {
    var current = start;
    while (true) {
        switch (store.getCFStmtImmediate(current).*) {
            .jump => |jump| return if (jump.target == join_id) current else null,
            inline .decref, .decref_if_initialized => |release| {
                if (release.value == param or release.value == payload) return null;
                current = release.next;
            },
            .incref => |retain| {
                if (retain.value == param or retain.value == payload) return null;
                current = retain.next;
            },
            .init_uninitialized,
            .assign_ref,
            .assign_literal,
            .assign_call,
            .assign_call_erased,
            .assign_packed_erased_fn,
            .assign_low_level,
            .assign_list,
            .assign_struct,
            .assign_tag,
            .store_struct,
            .store_tag,
            .set_local,
            .dyn,
            .debug,
            .expect,
            .expect_err,
            .runtime_error,
            .comptime_exhaustiveness_failed,
            .free,
            .switch_stmt,
            .switch_initialized_payload,
            .str_match,
            .str_match_set,
            .join,
            .ret,
            .crash,
            => return null,
        }
    }
}

/// Count, per statement, how many statements in the subtree under `root`
/// continue into it structurally. Jumps do not count: they name joins, and a
/// join reached only by jumps has one structural predecessor, its declarer.
/// An immutable region inventory belongs to one candidate analysis.
/// Reads, releases, projections, and reentry therefore describe the same
/// reachable DAG, with shared suffixes counted once. Branch binders remain
/// valid during append-only cloning; no fact is reused after rewiring.
const RegionFacts = struct {
    reads: body_clone.ReadCounts,
    releases: body_clone.ReadCounts,
    projections: std.ArrayList(LIR.CFStmtId) = .empty,
    jump_targets: collections.DenseMap(LIR.JoinPointId, void),

    fn init(store: *LirStore, body: LIR.CFStmtId, stats: *WorkStats, allocator: Allocator, analysis: *body_clone.AnalysisScratch) ResourceError!RegionFacts {
        var self: RegionFacts = blk: {
            var reads = try analysis.acquireCounts();
            errdefer reads.deinit();
            const releases = try analysis.acquireCounts();
            break :blk .{
                .reads = reads,
                .releases = releases,
                .jump_targets = collections.DenseMap(LIR.JoinPointId, void).init(allocator),
            };
        };
        errdefer self.deinit();
        var walk = try body_clone.ReachableStmts.initWithScratch(store, body, analysis);
        defer walk.deinit();
        stats.inventory_walks += 1;
        while (try walk.next()) |stmt_id| {
            stats.inventory_statement_visits += 1;
            const stmt = store.getCFStmt(stmt_id);
            body_clone.forEachStmtRead(store, stmt, &self.reads, noteRead);
            if (self.reads.failure) |failure| return failure;
            if (stmt == .assign_ref) {
                try self.projections.append(allocator, stmt_id);
            } else if (stmt == .jump) {
                try self.jump_targets.put(stmt.jump.target, {});
            } else if (stmt == .decref) {
                try self.noteRelease(stmt.decref.value);
            } else if (stmt == .decref_if_initialized) {
                try self.noteRelease(stmt.decref_if_initialized.value);
            }
        }
        return self;
    }

    fn noteRead(reads: *body_clone.ReadCounts, local: LIR.LocalId) void {
        reads.counts.put(local, reads.get(local) + 1) catch |err| {
            reads.failure = err;
        };
    }

    fn noteRelease(self: *RegionFacts, local: LIR.LocalId) ResourceError!void {
        try self.releases.counts.put(local, self.releases.get(local) + 1);
    }

    fn deinit(self: *RegionFacts) void {
        self.projections.deinit(self.jump_targets.allocator);
        self.jump_targets.deinit();
        self.reads.deinit();
        self.releases.deinit();
    }
};

/// The inputs `BranchRewriter` rewrites in an arm: payload reads of the
/// matched union and releases of a local naming the union.
const ArmRewrite = struct {
    matched_value: LIR.LocalId,
    union_locals: []const LIR.LocalId,

    fn changes(self: ArmRewrite, stmt: LIR.CFStmt) bool {
        return switch (stmt) {
            inline .decref, .decref_if_initialized => |release| namesLocal(self.union_locals, release.value),
            .assign_ref => |assign| switch (assign.op.kind) {
                inline .tag_payload, .tag_payload_struct => assign.op.source == self.matched_value,
                .local, .discriminant, .field, .list_reinterpret, .nominal => false,
            },
            .init_uninitialized,
            .assign_literal,
            .assign_call,
            .assign_call_erased,
            .assign_packed_erased_fn,
            .assign_low_level,
            .assign_list,
            .assign_struct,
            .assign_tag,
            .store_struct,
            .store_tag,
            .set_local,
            .dyn,
            .debug,
            .expect,
            .expect_err,
            .runtime_error,
            .comptime_exhaustiveness_failed,
            .incref,
            .free,
            .switch_stmt,
            .switch_initialized_payload,
            .str_match,
            .str_match_set,
            .join,
            .jump,
            .ret,
            .crash,
            => false,
        };
    }
};

/// How a fused variant's copy of one arm is built. Only the statements the
/// rewrite changes, and what copying them forces (see
/// `body_clone.collectCopiedStmts`), are copied. Every other statement is
/// shared with the original arm. A partial fusion keeps the original arm for
/// opaque producers, so copying unchanged statements would duplicate code;
/// when that code holds further fusion candidates, each later fusion would
/// duplicate it again, growing the procedure exponentially in the number of
/// sequential matches.
const ArmCopyPlan = struct {
    copied: collections.DenseMap(LIR.CFStmtId, void),
    shared: std.ArrayList(LIR.CFStmtId),
    /// Binders of copied statements, which the copy defines fresh. Cloning
    /// needs lexical binders, not operand writes (`set_local` writes an
    /// outer binder). A binder the copy keeps (`OutsideReads.keepsBinder`)
    /// is not among them: the copy defines that same local.
    copied_defs: body_clone.ReadCounts,

    fn init(
        store: *LirStore,
        arm: LIR.CFStmtId,
        rewrite: ArmRewrite,
        join_params: *const body_clone.JoinParamIndex,
        outside: *const OutsideReads,
        stats: *WorkStats,
        allocator: Allocator,
    ) ResourceError!ArmCopyPlan {
        var seeds = std.ArrayList(LIR.CFStmtId).empty;
        defer seeds.deinit(allocator);
        var seed_walk = try body_clone.ReachableStmts.initWithAllocator(store, arm, allocator);
        defer seed_walk.deinit();
        while (try seed_walk.next()) |stmt_id| {
            stats.definition_statement_visits += 1;
            if (rewrite.changes(store.getCFStmt(stmt_id))) try seeds.append(allocator, stmt_id);
        }
        stats.definition_walks += 1;
        var copied = try body_clone.collectCopiedStmts(store, arm, seeds.items, join_params, allocator);
        errdefer copied.deinit();
        var shared = std.ArrayList(LIR.CFStmtId).empty;
        errdefer shared.deinit(allocator);
        var copied_defs: body_clone.ReadCounts = .{ .counts = collections.DenseMap(LIR.LocalId, u32).init(allocator) };
        errdefer copied_defs.deinit();
        var arm_reads: body_clone.ReadCounts = .{ .counts = collections.DenseMap(LIR.LocalId, u32).init(allocator) };
        defer arm_reads.deinit();
        var walk = try body_clone.ReachableStmts.initWithAllocator(store, arm, allocator);
        defer walk.deinit();
        while (try walk.next()) |stmt_id| {
            body_clone.forEachStmtRead(store, store.getCFStmt(stmt_id), &arm_reads, RegionFacts.noteRead);
            if (arm_reads.failure) |failure| return failure;
            if (copied.contains(stmt_id)) {
                try body_clone.markStmtDefinitionsSparse(store, &copied_defs, stmt_id);
            } else {
                try shared.append(allocator, stmt_id);
            }
        }
        var kept = std.ArrayList(LIR.LocalId).empty;
        defer kept.deinit(allocator);
        var defined = copied_defs.counts.keyIterator();
        while (defined.next()) |local| {
            if (outside.keepsBinder(&arm_reads, local.*)) try kept.append(allocator, local.*);
        }
        for (kept.items) |local| _ = copied_defs.counts.remove(local);
        return .{ .copied = copied, .shared = shared, .copied_defs = copied_defs };
    }

    fn deinit(self: *ArmCopyPlan) void {
        self.shared.deinit(self.copied.allocator);
        self.copied_defs.deinit();
        self.copied.deinit();
    }
};

/// A procedure's reads of each local and its join parameters, which decide
/// the binders a copy of one of its regions keeps (`keepsBinder`).
const OutsideReads = struct {
    proc_reads: *const body_clone.ReadCounts,
    join_params: *const body_clone.JoinParamIndex,

    /// Whether a copy of a region keeps `local` rather than renaming it,
    /// given the region's reads: a statement outside the region reads it
    /// (the procedure reads it more often than the region does), and it is
    /// no join parameter, which a copied jump bridges into the join it
    /// leaves for (`BodyCloner.cloneJump`). A join the region jumps to may
    /// read a local the region defines without taking it as a parameter, as
    /// a `.boxy` or-pattern's shared body reads the binders each alternative
    /// writes. The copy then defines that local itself, as the original
    /// does, and exactly one of the two runs on any path into the join.
    fn keepsBinder(self: *const OutsideReads, region_reads: *const body_clone.ReadCounts, local: LIR.LocalId) bool {
        if (self.join_params.isParam(local)) return false;
        return self.proc_reads.get(local) != region_reads.get(local);
    }
};

fn namesLocal(locals: []const LIR.LocalId, local: LIR.LocalId) bool {
    for (locals) |candidate| {
        if (candidate == local) return true;
    }
    return false;
}

/// Different discriminants can select the same default arm. Its reachable
/// reads and definitions are invariant, even when the projection proof differs.
const RegionCache = struct {
    regions: collections.DenseMap(LIR.CFStmtId, RegionFacts),
    analysis: *body_clone.AnalysisScratch,

    fn init(allocator: Allocator, analysis: *body_clone.AnalysisScratch) RegionCache {
        return .{ .regions = collections.DenseMap(LIR.CFStmtId, RegionFacts).init(allocator), .analysis = analysis };
    }

    fn deinit(self: *RegionCache) void {
        var values = self.regions.valueIterator();
        while (values.next()) |facts| facts.deinit();
        self.regions.deinit();
    }

    fn get(self: *RegionCache, store: *LirStore, body: LIR.CFStmtId, stats: *WorkStats) ResourceError!*const RegionFacts {
        if (self.regions.getPtr(body)) |facts| return facts;
        var facts = try RegionFacts.init(store, body, stats, self.regions.allocator, self.analysis);
        errdefer facts.deinit();
        try self.regions.put(body, facts);
        return self.regions.getPtr(body).?;
    }
};

/// Prove that every use of the joined tag is the match itself or a valid
/// payload projection in one of its arms. Returns whether the known literal
/// producer edges cover every projected variant. When they do not, fusion is
/// partial: known edges bypass the tag while the original join remains for
/// opaque producers and retains the complete match.
fn classifyJoinTagUses(
    store: *LirStore,
    layouts: *const layout_mod.Store,
    facts: *const RegionFacts,
    matched_value: LIR.LocalId,
    match_stmt: LIR.CFStmtId,
    variants: *const Variants,
    stats: *WorkStats,
) ?bool {
    const tag_layout = layouts.getLayout(store.getLocal(matched_value).layout_idx);
    const info = layouts.getTagUnionInfo(tag_layout);
    var allowed: u32 = 1; // the discriminant read or direct switch condition
    var known: u32 = 1;
    for (facts.projections.items) |stmt_id| {
        if (stmt_id == match_stmt) continue;
        const stmt = store.getCFStmtImmediate(stmt_id);
        if (stmt.* != .assign_ref) continue;
        const op = stmt.assign_ref.op;
        const projection = if (op.kind == .tag_payload_struct)
            if (op.source == matched_value)
                .{ op.variant_index, op.tag_discriminant }
            else
                null
        else if (op.kind == .tag_payload)
            if (op.source == matched_value)
                .{ op.variant_index, op.tag_discriminant }
            else
                null
        else
            null;
        if (projection) |indices| {
            if (indices[0] >= info.variants.len) return null;
            allowed += 1;
            stats.variant_lookups += 1;
            if (variants.indices.contains(variantKey(indices[0], indices[1]))) known += 1;
        }
    }
    if (facts.reads.get(matched_value) != allowed + facts.releases.get(matched_value)) return null;
    return known == allowed;
}

fn branchesUseOnlyPayloads(
    store: *LirStore,
    layouts: *const layout_mod.Store,
    matched_value: LIR.LocalId,
    layout_param: LIR.LocalId,
    variants: *const Variants,
    cache: *RegionCache,
    stats: *WorkStats,
) ResourceError!bool {
    for (variants.items.items, variants.targets.items) |variant, branch| {
        if (!try branchUsesOnlyPayload(store, layouts, matched_value, layout_param, variant, branch, cache, stats)) return false;
    }
    return true;
}

/// Whether the arm `branch` reads nothing of the matched union but the payload
/// of `variant`.
fn branchUsesOnlyPayload(
    store: *LirStore,
    layouts: *const layout_mod.Store,
    matched_value: LIR.LocalId,
    layout_param: LIR.LocalId,
    variant: Variant,
    branch: LIR.CFStmtId,
    cache: *RegionCache,
    stats: *WorkStats,
) ResourceError!bool {
    const payload_layout = variantPayloadLayout(store, layouts, layout_param, variant.variant_index) orelse return false;
    const facts = try cache.get(store, branch, stats);

    var allowed: u32 = 0;
    for (facts.projections.items) |stmt_id| {
        const stmt = store.getCFStmtImmediate(stmt_id);
        if (stmt.* != .assign_ref) continue;
        const op = stmt.assign_ref.op;
        if (op.kind != .tag_payload and op.kind != .tag_payload_struct) continue;
        if (op.source != matched_value or
            op.variant_index != variant.variant_index or
            op.tag_discriminant != variant.discriminant) continue;
        if (op.kind == .tag_payload and layouts.getLayout(payload_layout).tag != .struct_ and op.index != 0) return false;
        allowed += 1;
    }
    if (!variant.has_payload and allowed != 0) return false;
    return facts.reads.get(matched_value) == allowed + facts.releases.get(matched_value);
}

fn variantPayloadLayout(
    store: *const LirStore,
    layouts: *const layout_mod.Store,
    param: LIR.LocalId,
    variant_index: u32,
) ?layout_mod.Idx {
    const tag_layout = layouts.getLayout(store.getLocal(param).layout_idx);
    const info = layouts.getTagUnionInfo(tag_layout);
    if (variant_index >= info.variants.len) return null;
    return info.variants.get(variant_index).payload_layout;
}

fn applyCandidate(
    store: *LirStore,
    layouts: *const layout_mod.Store,
    join_params: *body_clone.JoinParamIndex,
    candidate: *const Candidate,
    new_locals: *NewLocals,
    graph: *const ProcGraph,
    stats: *WorkStats,
    allocator: Allocator,
) ResourceError!void {
    const join = store.getCFStmtImmediate(candidate.join_stmt).join;
    var dests = std.ArrayList(VariantDest).empty;
    defer dests.deinit(allocator);
    // Different discriminants can select the same default arm; its copy plan
    // does not depend on the variant.
    var plans = collections.DenseMap(LIR.CFStmtId, ArmCopyPlan).init(allocator);
    defer {
        var owned = plans.valueIterator();
        while (owned.next()) |plan| plan.deinit();
        plans.deinit();
    }
    // Every arm copy borrows the same clone tables.
    var clone_scratch = body_clone.CloneScratch.init(allocator);
    defer clone_scratch.deinit();
    const rewrite: ArmRewrite = .{ .matched_value = candidate.matched_value, .union_locals = candidate.union_locals.items };
    const outside: OutsideReads = .{ .proc_reads = &graph.reads, .join_params = join_params };
    for (candidate.variants.targets.items) |branch| {
        if (plans.contains(branch)) continue;
        var plan = try ArmCopyPlan.init(store, branch, rewrite, join_params, &outside, stats, allocator);
        errdefer plan.deinit();
        try plans.put(branch, plan);
    }
    for (candidate.variants.items.items, candidate.variants.targets.items) |variant, branch| {
        const payload_layout = variantPayloadLayout(store, layouts, candidate.param, variant.variant_index) orelse unreachable; // branchesUseOnlyPayloads accepted this candidate only after resolving every variant's payload layout
        const payload_param = if (variant.has_payload) try store.addLocal(.{ .layout_idx = payload_layout }) else null;
        if (payload_param) |payload| try new_locals.append(payload);
        const join_id = join_params.freshJoinPoint();
        const params = if (payload_param) |payload| try store.addLocalSpan(&.{payload}) else LIR.LocalSpan.empty();

        // Body and remainder are replaced before the declaration is reachable.
        const join_stmt = try store.addCFStmt(.{ .join = .{
            .id = join_id,
            .params = params,
            .body = join.remainder,
            .remainder = join.remainder,
        } }, fusionOrigin(store.stmtOrigin(candidate.join_stmt)));
        try join_params.record(store, store.getCFStmtImmediate(join_stmt).join);

        const plan = plans.getPtr(branch).?;
        var cloner = try body_clone.BodyCloner(BranchRewriter).initWithFreshDeclaredJoinsInScratch(store, .{
            .param = candidate.matched_value,
            .variant_index = variant.variant_index,
            .payload = payload_param orelse candidate.param,
            .payload_layout = payload_layout,
            .layouts = layouts,
            .union_locals = candidate.union_locals.items,
            .has_payload = payload_param != null,
            .copied_defs = &plan.copied_defs,
        }, branch, join_params, &clone_scratch);
        defer cloner.deinit();
        // Statements the rewrite leaves unchanged are shared with the
        // original arm, and copied statements define fresh locals.
        for (plan.shared.items) |stmt_id| try cloner.stmt_map.put(stmt_id, stmt_id);
        const body = try cloner.cloneStmt(branch);
        try new_locals.appendSlice(cloner.new_locals.items);
        store.getCFStmtPtr(join_stmt).join.body = body;
        try dests.append(allocator, .{
            .payload_param = .of(payload_param),
            .join_id = join_id,
            .join_stmt = join_stmt,
        });
    }

    for (candidate.builds.items) |build| {
        stats.variant_lookups += 1;
        const dest_index = candidate.variants.indices.get(variantKey(build.variant_index, build.discriminant)).?;
        const dest = dests.items[dest_index];
        const edge = try redirectProducerEdge(store, store.getCFStmtImmediate(build.stmt).assign_tag.next, build.edge_jump, dest.join_id);
        if (dest.payload_param.get()) |payload_param| {
            const payload = build.payload.get() orelse unreachable; // Variants.add rejects candidates whose builds of one variant disagree on having a payload
            try store.replaceCFStmt(build.stmt, .{ .set_local = .{
                .target = payload_param,
                .value = payload,
                .mode = .initialize_join_param,
                .next = edge,
            } }, fusionOrigin(store.stmtOrigin(build.stmt)));
        } else {
            try store.replaceCFStmt(build.stmt, store.getCFStmt(edge), store.stmtOrigin(edge));
        }
    }

    // A complete fusion removes the original tag join. A partial fusion keeps
    // an exact copy for producer edges that were not literal constructors in
    // this procedure; known edges have already been redirected around it. A
    // single other edge takes the match itself.
    if (candidate.sole_edge) |edge| {
        // Nothing binds the parameter as one any more, so a write of it is
        // its definition.
        if (store.getCFStmtImmediate(edge.producer).* == .set_local) {
            const write = store.getCFStmt(edge.producer).set_local;
            try store.replaceCFStmt(edge.producer, .{ .assign_ref = .{
                .target = write.target,
                .op = LIR.RefOp.local(write.value),
                .next = write.next,
            } }, fusionOrigin(store.stmtOrigin(edge.producer)));
        }
        try store.replaceCFStmt(edge.jump, store.getCFStmt(candidate.match_start), store.stmtOrigin(candidate.match_start));
    }
    var shared_arms = std.ArrayList(SharedArm).empty;
    defer shared_arms.deinit(allocator);
    if (candidate.split) |*split| {
        try splitEdges(store, layouts, join_params, candidate, split, dests.items, &shared_arms, new_locals, allocator);
    }
    const drops_union_join = candidate.complete or candidate.sole_edge != null or
        (if (candidate.split) |*split| !split.keepsUnionJoin() else false);
    var replacement = if (drops_union_join)
        join.remainder
    else blk: {
        var kept = join;
        kept.body = if (candidate.split) |*split| try unionJoinMatch(store, candidate, split, allocator) else candidate.match_start;
        break :blk try store.addCFStmt(.{ .join = kept }, store.stmtOrigin(candidate.join_stmt));
    };
    var index = dests.items.len;
    while (index > 0) {
        index -= 1;
        const dest = dests.items[index];
        store.getCFStmtPtr(dest.join_stmt).join.remainder = replacement;
        replacement = dest.join_stmt;
    }
    for (shared_arms.items) |arm| {
        store.getCFStmtPtr(arm.join_stmt).join.remainder = replacement;
        replacement = arm.join_stmt;
    }
    if (candidate.wrappers.items.len == 0) {
        try store.replaceCFStmt(candidate.join_stmt, store.getCFStmt(replacement), store.stmtOrigin(replacement));
    } else {
        const innermost = candidate.wrappers.items[candidate.wrappers.items.len - 1];
        store.getCFStmtPtr(innermost).join.remainder = replacement;
        try store.replaceCFStmt(candidate.join_stmt, store.getCFStmt(candidate.wrappers.items[0]), store.stmtOrigin(candidate.wrappers.items[0]));
    }
}

/// The join of an arm that reads nothing of the union.
const SharedArm = struct {
    arm: LIR.CFStmtId,
    join_id: LIR.JoinPointId,
    join_stmt: LIR.CFStmtId,
};

const Match = struct {
    /// The discriminant read, after any aliases of the parameter.
    read: LIR.CFStmtId,
    switch_stmt: @FieldType(LIR.CFStmt, "switch_stmt"),
};

/// The discriminant read and the switch of a match that reads one.
fn matchOf(store: *const LirStore, match_start: LIR.CFStmtId) Match {
    var read = match_start;
    while (store.getCFStmtImmediate(read).assign_ref.op.kind == .local) read = store.getCFStmtImmediate(read).assign_ref.next;
    return .{ .read = read, .switch_stmt = store.getCFStmt(store.getCFStmtImmediate(read).assign_ref.next).switch_stmt };
}

/// Give every edge of `split` its own match, which jumps to the arms' joins.
fn splitEdges(
    store: *LirStore,
    layouts: *const layout_mod.Store,
    join_params: *body_clone.JoinParamIndex,
    candidate: *const Candidate,
    split: *const Split,
    dests: []const VariantDest,
    shared_arms: *std.ArrayList(SharedArm),
    new_locals: *NewLocals,
    allocator: Allocator,
) ResourceError!void {
    const match = matchOf(store, candidate.match_start);
    const switch_stmt = match.switch_stmt;
    const read_origin = fusionOrigin(store.stmtOrigin(match.read));
    const switch_origin = fusionOrigin(store.stmtOrigin(store.getCFStmtImmediate(match.read).assign_ref.next));
    const disc_layout = store.getLocal(store.getCFStmtImmediate(match.read).assign_ref.target).layout_idx;

    for (0..split.branches.items.len + 1) |index| {
        const route = if (index < split.branches.items.len) split.branches.items[index] else split.default;
        if (route != .shared) continue;
        const known = for (shared_arms.items) |shared| {
            if (shared.arm == route.shared) break true;
        } else false;
        if (known) continue;
        const join_id = join_params.freshJoinPoint();
        const join_stmt = try store.addCFStmt(.{ .join = .{
            .id = join_id,
            .params = LIR.LocalSpan.empty(),
            .body = route.shared,
            .remainder = route.shared,
        } }, fusionOrigin(store.stmtOrigin(candidate.join_stmt)));
        try join_params.record(store, store.getCFStmtImmediate(join_stmt).join);
        try shared_arms.append(allocator, .{ .arm = route.shared, .join_id = join_id, .join_stmt = join_stmt });
    }

    var branches = std.ArrayList(LIR.CFSwitchBranch).empty;
    defer branches.deinit(allocator);
    for (split.edges.items) |edge| {
        const value = try store.addLocal(.{ .layout_idx = store.getLocal(candidate.param).layout_idx });
        try new_locals.append(value);
        const to: EdgeRouter = .{
            .store = store,
            .layouts = layouts,
            .candidate = candidate,
            .dests = dests,
            .shared_arms = shared_arms.items,
            .new_locals = new_locals,
            .value = value,
            .origin = switch_origin,
        };
        const block = if (edge.discriminant) |discriminant|
            try to.block(split.routeOf(store, switch_stmt, discriminant))
        else blk: {
            branches.clearRetainingCapacity();
            for (split.branches.items, 0..) |route, index| {
                try branches.append(allocator, .{
                    .value = GuardedList.at(store.getCFSwitchBranches(switch_stmt.branches), index).value,
                    .body = try to.block(route),
                });
            }
            const disc = try store.addLocal(.{ .layout_idx = disc_layout });
            try new_locals.append(disc);
            const decide = try store.addCFStmt(.{ .switch_stmt = .{
                .cond = disc,
                .default_branch = try to.block(split.default),
                .branches = try store.addCFSwitchBranches(branches.items),
                .default_is_cold = switch_stmt.default_is_cold,
            } }, switch_origin);
            break :blk try store.addCFStmt(.{ .assign_ref = .{
                .target = disc,
                .op = LIR.RefOp.discriminant(value),
                .next = decide,
            } }, read_origin);
        };
        try store.replaceCFStmt(edge.jump, store.getCFStmt(block), store.stmtOrigin(block));
        try store.replaceCFStmt(edge.producer, retargeted(store.getCFStmt(edge.producer), value), store.stmtOrigin(edge.producer));
    }
}

/// Builds the jumps from one edge's match to the arms.
const EdgeRouter = struct {
    store: *LirStore,
    layouts: *const layout_mod.Store,
    candidate: *const Candidate,
    dests: []const VariantDest,
    shared_arms: []const SharedArm,
    new_locals: *NewLocals,
    /// The union this edge carries.
    value: LIR.LocalId,
    origin: LIR.StmtOrigin,

    fn block(self: *const EdgeRouter, route: Split.Route) ResourceError!LIR.CFStmtId {
        const store = self.store;
        switch (route) {
            .variant => |index| {
                const dest = self.dests[index];
                const jump = try store.addCFStmt(.{ .jump = .{ .target = dest.join_id } }, self.origin);
                const payload_param = dest.payload_param.get() orelse return jump;
                const variant = self.candidate.variants.items.items[index];
                const payload_layout = store.getLocal(payload_param).layout_idx;
                const payload = try store.addLocal(.{ .layout_idx = payload_layout });
                try self.new_locals.append(payload);
                const pass = try store.addCFStmt(.{ .set_local = .{
                    .target = payload_param,
                    .value = payload,
                    .mode = .initialize_join_param,
                    .next = jump,
                } }, self.origin);
                const variant_index: layout_mod.VariantIndex = @intCast(variant.variant_index);
                const discriminant: layout_mod.VariantIndex = @intCast(variant.discriminant);
                return try store.addCFStmt(.{ .assign_ref = .{
                    .target = payload,
                    .op = if (self.layouts.getLayout(payload_layout).tag == .struct_)
                        LIR.RefOp.tagPayloadStruct(self.value, variant_index, discriminant)
                    else
                        LIR.RefOp.tagPayload(self.value, 0, variant_index, discriminant),
                    .next = pass,
                } }, self.origin);
            },
            .shared => |arm| {
                const join_id = for (self.shared_arms) |shared| {
                    if (shared.arm == arm) break shared.join_id;
                } else unreachable; // splitEdges declares a join for every shared arm before it routes an edge
                return try store.addCFStmt(.{ .jump = .{ .target = join_id } }, self.origin);
            },
            .union_join => {
                const jump = try store.addCFStmt(.{ .jump = .{ .target = store.getCFStmtImmediate(self.candidate.join_stmt).join.id } }, self.origin);
                return try store.addCFStmt(.{ .set_local = .{
                    .target = self.candidate.param,
                    .value = self.value,
                    .mode = .initialize_join_param,
                    .next = jump,
                } }, self.origin);
            },
        }
    }
};

/// The match the union join keeps after a split: the aliases of the parameter,
/// then a choice among the arms the edges leave to the join.
fn unionJoinMatch(store: *LirStore, candidate: *const Candidate, split: *const Split, allocator: Allocator) ResourceError!LIR.CFStmtId {
    const match = matchOf(store, candidate.match_start);
    const switch_id = store.getCFStmtImmediate(match.read).assign_ref.next;
    var branches = std.ArrayList(LIR.CFSwitchBranch).empty;
    defer branches.deinit(allocator);
    for (split.branches.items, 0..) |route, index| {
        if (route == .union_join) try branches.append(allocator, GuardedList.at(store.getCFSwitchBranches(match.switch_stmt.branches), index));
    }
    const default = if (split.default == .union_join) match.switch_stmt.default_branch else branches.pop().?.body;
    var next = default;
    if (branches.items.len != 0) {
        const decide = try store.addCFStmt(.{ .switch_stmt = .{
            .cond = match.switch_stmt.cond,
            .branches = try store.addCFSwitchBranches(branches.items),
            .default_branch = default,
            .default_is_cold = split.default == .union_join and match.switch_stmt.default_is_cold,
        } }, store.stmtOrigin(switch_id));
        var read = store.getCFStmt(match.read);
        read.assign_ref.next = decide;
        next = try store.addCFStmt(read, store.stmtOrigin(match.read));
    }
    var aliases = std.ArrayList(LIR.CFStmtId).empty;
    defer aliases.deinit(allocator);
    var cursor = candidate.match_start;
    while (cursor != match.read) : (cursor = store.getCFStmtImmediate(cursor).assign_ref.next) try aliases.append(allocator, cursor);
    while (aliases.pop()) |alias_id| {
        var alias = store.getCFStmt(alias_id);
        alias.assign_ref.next = next;
        next = try store.addCFStmt(alias, store.stmtOrigin(alias_id));
    }
    return next;
}

/// `producer` defining `target` instead. A write of the join's parameter
/// becomes the new local's definition.
fn retargeted(producer: LIR.CFStmt, target: LIR.LocalId) LIR.CFStmt {
    var result = producer;
    switch (result) {
        .set_local => |write| return .{ .assign_ref = .{
            .target = target,
            .op = LIR.RefOp.local(write.value),
            .next = write.next,
        } },
        inline .init_uninitialized,
        .assign_ref,
        .assign_literal,
        .assign_call,
        .assign_call_erased,
        .assign_packed_erased_fn,
        .assign_low_level,
        .assign_list,
        .assign_struct,
        .assign_tag,
        .dyn,
        => |*definition| definition.target = target,
        .join,
        .jump,
        .store_struct,
        .store_tag,
        .debug,
        .expect,
        .expect_err,
        .runtime_error,
        .comptime_exhaustiveness_failed,
        .incref,
        .decref,
        .decref_if_initialized,
        .free,
        .switch_stmt,
        .switch_initialized_payload,
        .str_match,
        .str_match_set,
        .ret,
        .crash,
        => unreachable, // Split.findEdges accepts only a producer that defines the parameter
    }
    return result;
}

/// A statement on a producer edge between the constructor and the edge's
/// jump, which is always a reference-count operation, and its successor.
fn edgeStmt(store: *const LirStore, stmt_id: LIR.CFStmtId) struct { stmt: LIR.CFStmt, next: LIR.CFStmtId } {
    const stmt = store.getCFStmtImmediate(stmt_id);
    return switch (stmt.*) {
        .decref, .decref_if_initialized, .incref => .{ .stmt = stmt.*, .next = body_clone.linearNext(stmt.*) },
        .init_uninitialized,
        .assign_ref,
        .assign_literal,
        .assign_call,
        .assign_call_erased,
        .assign_packed_erased_fn,
        .assign_low_level,
        .assign_list,
        .assign_struct,
        .assign_tag,
        .store_struct,
        .store_tag,
        .set_local,
        .dyn,
        .debug,
        .expect,
        .expect_err,
        .runtime_error,
        .comptime_exhaustiveness_failed,
        .free,
        .switch_stmt,
        .switch_initialized_payload,
        .str_match,
        .str_match_set,
        .join,
        .jump,
        .ret,
        .crash,
        => unreachable, // producerEdgeJump admits only incref, decref, and decref_if_initialized between a constructor and its jump
    };
}

/// Copy the releases carried on a producer edge so that the edge ends in
/// a jump to the variant's own join. The original statements are left in
/// place: an edge is only ever redirected through a fresh copy, so a release
/// reachable from elsewhere keeps its old continuation.
fn redirectProducerEdge(
    store: *LirStore,
    start: LIR.CFStmtId,
    edge_jump: LIR.CFStmtId,
    target: LIR.JoinPointId,
) ResourceError!LIR.CFStmtId {
    // The edge's releases are copied innermost first, so each copy's
    // continuation exists before it.
    var chain = std.ArrayList(LIR.CFStmtId).empty;
    defer chain.deinit(store.allocator);
    var cursor = start;
    while (cursor != edge_jump) {
        try chain.append(store.allocator, cursor);
        cursor = edgeStmt(store, cursor).next;
    }
    var next = try store.addCFStmt(.{ .jump = .{ .target = target } }, fusionOrigin(store.stmtOrigin(edge_jump)));
    while (chain.pop()) |stmt_id| {
        var copy = edgeStmt(store, stmt_id).stmt;
        body_clone.setLinearNext(&copy, next);
        next = try store.addCFStmt(copy, store.stmtOrigin(stmt_id));
    }
    return next;
}

test "tag case fusion declarations are referenced" {
    std.testing.refAllDecls(@This());
}

const TestGraph = struct {
    store: *LirStore,
    locals: std.ArrayList(LIR.LocalId) = .empty,
    next_join: u32 = 0,

    fn deinit(self: *TestGraph) void {
        self.locals.deinit(self.store.allocator);
    }

    fn local(self: *TestGraph, layout_idx: layout_mod.Idx) ResourceError!LIR.LocalId {
        const id = try self.store.addLocal(.{ .layout_idx = layout_idx });
        try self.locals.append(self.store.allocator, id);
        return id;
    }

    fn freshJoin(self: *TestGraph) LIR.JoinPointId {
        defer self.next_join += 1;
        return @fromBackingInt(@intCast(self.next_join));
    }

    fn tag(self: *TestGraph, param: LIR.LocalId, variant: u32, next: LIR.CFStmtId) ResourceError!LIR.CFStmtId {
        return self.store.addCFStmt(.{ .assign_tag = .{
            .target = param,
            .variant_index = variant,
            .discriminant = variant,
            .payload = null,
            .next = next,
        } }, .test_fixture);
    }

    fn consumer(self: *TestGraph, param: LIR.LocalId, arms: [2]LIR.CFStmtId) ResourceError!LIR.CFStmtId {
        const disc = try self.local(.u16);
        const choose = try self.store.addCFStmt(.{ .switch_stmt = .{
            .cond = disc,
            .branches = try self.store.addCFSwitchBranches(&.{.{ .value = 0, .body = arms[0] }}),
            .default_branch = arms[1],
        } }, .test_fixture);
        return self.store.addCFStmt(.{ .assign_ref = .{
            .target = disc,
            .op = .discriminant(param),
            .next = choose,
        } }, .test_fixture);
    }

    fn candidate(self: *TestGraph, selector: LIR.LocalId, arms: [2]LIR.CFStmtId, producer_count: usize) ResourceError!LIR.CFStmtId {
        return self.candidateOver(try self.local(.bool), selector, arms, producer_count);
    }

    /// A candidate whose union parameter the caller allocated, so its arms
    /// can refer to the union.
    fn candidateOver(self: *TestGraph, param: LIR.LocalId, selector: LIR.LocalId, arms: [2]LIR.CFStmtId, producer_count: usize) ResourceError!LIR.CFStmtId {
        const id = self.freshJoin();
        var producers = std.ArrayList(LIR.CFSwitchBranch).empty;
        defer producers.deinit(self.store.allocator);
        for (0..producer_count) |index| {
            const jump = try self.store.addCFStmt(.{ .jump = .{ .target = id } }, .test_fixture);
            const build = try self.tag(param, @intCast(index % 2), jump);
            try producers.append(self.store.allocator, .{ .value = index, .body = build });
        }
        const choose = try self.store.addCFStmt(.{ .switch_stmt = .{
            .cond = selector,
            .branches = try self.store.addCFSwitchBranches(producers.items),
            .default_branch = producers.items[0].body,
        } }, .test_fixture);
        return self.store.addCFStmt(.{ .join = .{
            .id = id,
            .params = try self.store.addLocalSpan(&.{param}),
            .body = try self.consumer(param, arms),
            .remainder = choose,
        } }, .test_fixture);
    }

    /// Release a payload-free union. Each fused variant's copy of an arm
    /// holding this release drops it, so the arm depends on the union and
    /// fusion copies it.
    fn releaseUnion(self: *TestGraph, param: LIR.LocalId, next: LIR.CFStmtId) ResourceError!LIR.CFStmtId {
        return self.store.addCFStmt(.{ .decref = .{
            .value = param,
            .rc = try self.store.addRcHelperRef(LIR.RcHelper.fromConcrete(.{ .op = .decref, .layout_idx = .bool })),
            .atomicity = .single_thread,
            .next = next,
        } }, .test_fixture);
    }

    fn proc(self: *TestGraph, body: LIR.CFStmtId) ResourceError!LIR.LirProcSpecId {
        return self.store.addProcSpec(.{
            .name = LIR.Symbol.fromRaw(1),
            .identity = LIR.ProcIdentity.forTest(2),
            .args = try self.store.addLocalSpan(self.locals.items[0..2]),
            .body = .some(body),
            .frame_locals = try self.store.addLocalSpan(self.locals.items),
            .ret_layout = .u64,
        }, .none);
    }
};

const TestError = ResourceError || error{ TestExpectedEqual, TestUnexpectedResult };

test "tag case fusion procedure scratch is bounded and output survives scratch destruction" {
    const testing = std.testing;
    var layouts = try layout_mod.Store.init(testing.allocator, .u64);
    defer layouts.deinit();
    const layout_count = layouts.layoutCount();
    var standalone = LirStore.init(testing.allocator);
    defer standalone.deinit();
    var procedures = LirStore.init(testing.allocator);
    defer procedures.deinit();
    for ([_]*LirStore{ &standalone, &procedures }) |store| {
        var graph: TestGraph = .{ .store = store };
        defer graph.deinit();
        // Put the small procedure beyond a large unrelated identity prefix.
        for (0..16384) |_| {
            const local = try store.addLocal(.{ .layout_idx = .u64 });
            _ = try store.addCFStmt(.{ .ret = .{ .value = local } }, .test_fixture);
        }
        const selector = try graph.local(.u64);
        const result = try graph.local(.u64);
        const ret = try store.addCFStmt(.{ .ret = .{ .value = result } }, .test_fixture);
        _ = try store.addCFStmt(.{ .join = .{
            .id = @fromBackingInt(@intCast(50000)),
            .params = .empty(),
            .body = ret,
            .remainder = ret,
        } }, .test_fixture);
        for (0..2) |index| {
            const body = try graph.candidate(selector, .{ ret, ret }, 2);
            const proc = try graph.proc(body);
            // Unlike call-specializing passes, fusion does not change the ABI.
            if (index == 1) store.getProcSpecPtr(proc).abi = .erased_callable;
        }
    }
    try run(&standalone, &layouts);
    var next_join = body_clone.firstFreshJoinPoint(&procedures);
    try testing.expectEqual(@as(u32, 50001), next_join);
    for (0..procedures.procSpecCount()) |index| {
        var scratch: [65536]u8 = undefined;
        {
            var fixed = std.heap.FixedBufferAllocator.init(&scratch);
            var joins = body_clone.JoinParamIndex.init(fixed.allocator());
            defer joins.deinit();
            joins.next_join_point = next_join;
            try runProc(&procedures, &layouts, @fromBackingInt(@intCast(index)), fixed.allocator(), &joins);
            next_join = joins.next_join_point;
        }
        // Poison the storage to catch accidentally retained temporary spans.
        @memset(&scratch, 0xa5);
    }
    try testing.expectEqual(@as(u32, 50005), next_join);
    try testing.expectEqual(layout_count, layouts.layoutCount());
    try testing.expectEqual(standalone.cfStmtCount(), procedures.cfStmtCount());
    for (0..standalone.cfStmtCount()) |index| {
        try testing.expectEqualDeep(standalone.getCFStmt(@fromBackingInt(@intCast(index))), procedures.getCFStmt(@fromBackingInt(@intCast(index))));
    }
    for (0..procedures.procSpecCount()) |index| {
        const proc: LIR.LirProcSpecId = @fromBackingInt(@intCast(index));
        try testing.expectEqualDeep(standalone.getProcSpec(proc), procedures.getProcSpec(proc));
        var walk = try body_clone.ReachableStmts.init(&procedures, rewritableProcBody(&procedures, proc).?);
        defer walk.deinit();
        while (try walk.next()) |stmt| {
            const node = procedures.getCFStmt(stmt);
            try testing.expect(node != .assign_tag);
            if (node == .join) try testing.expect(@backingInt(node.join.id) > 50000);
        }
    }
}

/// The candidate a procedure's first round fuses first.
fn testFirstCandidate(store: *LirStore, layouts: *const layout_mod.Store, proc: LIR.LirProcSpecId, stats: *WorkStats, analysis: *body_clone.AnalysisScratch) ResourceError!?Candidate {
    const body = rewritableProcBody(store, proc).?;
    var graph: LazyProcGraph = .{ .store = store, .body = body, .stats = stats, .allocator = std.testing.allocator };
    defer graph.deinit();
    var settled = collections.DenseMap(LIR.CFStmtId, void).init(std.testing.allocator);
    defer settled.deinit();
    var discovery = try Discovery.init(store, layouts, proc, body, null, &graph, &settled, stats, std.testing.allocator, analysis);
    defer discovery.deinit();
    const found = try discovery.nextCandidate(std.testing.allocator) orelse return null;
    return found.fuse;
}

fn testIndependentFusions(allocator: Allocator, candidate_count: usize, unrelated_count: usize, producer_count: usize) TestError!WorkStats {
    const testing = std.testing;
    var store = LirStore.init(allocator);
    defer store.deinit();
    // Layouts are immutable pass inputs, outside the LIR allocation sweep.
    var layouts = try layout_mod.Store.init(testing.allocator, .u64);
    defer layouts.deinit();
    var graph: TestGraph = .{ .store = &store };
    defer graph.deinit();
    const selector = try graph.local(.u64);
    const result = try graph.local(.u64);
    const ret = try store.addCFStmt(.{ .ret = .{ .value = result } }, .test_fixture);
    var branches = std.ArrayList(LIR.CFSwitchBranch).empty;
    defer branches.deinit(allocator);
    for (0..candidate_count) |index| {
        const candidate = try graph.candidate(selector, .{ ret, ret }, producer_count);
        try branches.append(allocator, .{ .value = index, .body = candidate });
    }
    const root = try store.addCFStmt(.{ .switch_stmt = .{
        .cond = selector,
        .branches = try store.addCFSwitchBranches(branches.items),
        .default_branch = ret,
    } }, .test_fixture);
    _ = try graph.proc(root);
    // Unreachable declarations still occupy the global identity domain.
    _ = try store.addCFStmt(.{ .join = .{
        .id = @fromBackingInt(@intCast(50000)),
        .params = LIR.LocalSpan.empty(),
        .body = ret,
        .remainder = ret,
    } }, .test_fixture);
    for (0..unrelated_count) |_| _ = try store.addCFStmt(.{ .ret = .{ .value = result } }, .test_fixture);
    const initial_statement_count = store.getCFStmts().len;
    const stats = try runWithStats(&store, &layouts);
    try testing.expectEqual(candidate_count, stats.fusions);
    try testing.expectEqual(initial_statement_count, stats.global_statement_visits);
    var walk = try body_clone.ReachableStmts.init(&store, root);
    defer walk.deinit();
    while (try walk.next()) |stmt_id| {
        const stmt = store.getCFStmtImmediate(stmt_id);
        try testing.expect(stmt.* != .assign_tag);
        if (stmt.* == .join) try testing.expect(@backingInt(stmt.join.id) > 50000);
    }
    return stats;
}

fn testFusionAllocationFailures(allocator: Allocator) TestError!void {
    _ = try testIndependentFusions(allocator, 1, 0, 2);
}

test "tag case fusion releases candidate on every allocation failure including initial join indexing" {
    // Heap-layout dependent remaps would vary the allocation count between runs.
    var deterministic = base.DeterministicAllocator.init(std.testing.allocator);
    try std.testing.checkAllAllocationFailures(deterministic.allocator(), testFusionAllocationFailures, .{});
}

/// The scratch bytes one procedure's fixed point asks for, for a body of
/// `candidate_count` independent fusions under one switch.
fn testFusionScratchBytes(candidate_count: usize) TestError!usize {
    const testing = std.testing;
    var store = LirStore.init(testing.allocator);
    defer store.deinit();
    var layouts = try layout_mod.Store.init(testing.allocator, .u64);
    defer layouts.deinit();
    var graph: TestGraph = .{ .store = &store };
    defer graph.deinit();
    const selector = try graph.local(.u64);
    const result = try graph.local(.u64);
    const ret = try store.addCFStmt(.{ .ret = .{ .value = result } }, .test_fixture);
    var branches = std.ArrayList(LIR.CFSwitchBranch).empty;
    defer branches.deinit(testing.allocator);
    for (0..candidate_count) |index| {
        const candidate = try graph.candidate(selector, .{ ret, ret }, 2);
        try branches.append(testing.allocator, .{ .value = index, .body = candidate });
    }
    const root = try store.addCFStmt(.{ .switch_stmt = .{
        .cond = selector,
        .branches = try store.addCFSwitchBranches(branches.items),
        .default_branch = ret,
    } }, .test_fixture);
    const proc = try graph.proc(root);
    // The arena's capacity moves in whole chunks, so the test counts the bytes
    // the pass asks for. Whether a chunk grows in place depends on the page
    // size, so the arena never grows one in place.
    var deterministic = base.DeterministicAllocator.init(testing.allocator);
    var scratch = collections.SingleThreadArena.init(deterministic.allocator());
    defer scratch.deinit();
    var requests = std.testing.FailingAllocator.init(scratch.allocator(), .{});
    var joins = body_clone.JoinParamIndex.init(requests.allocator());
    defer joins.deinit();
    joins.next_join_point = body_clone.firstFreshJoinPoint(&store);
    try runProc(&store, &layouts, proc, requests.allocator(), &joins);
    return requests.allocated_bytes;
}

test "tag case fusion scratch scales with the procedure and not with its fusion count" {
    const small = try testFusionScratchBytes(64);
    const large = try testFusionScratchBytes(1024);
    // Sixteen times the body asks for about sixteen times the scratch.
    // Scratch every iteration kept would be about 256 times as much.
    try std.testing.expect(large < small * 32);
}

test "tag case fusion inventories scale with producers and not unrelated store size" {
    const testing = std.testing;
    const small = try testIndependentFusions(testing.allocator, 1, 0, 2);
    try testing.expectEqual(@as(usize, 3), small.inventory_walks);
    try testing.expectEqual(@as(usize, 9), small.inventory_statement_visits);
    try testing.expectEqual(@as(usize, 1), small.definition_walks);
    try testing.expectEqual(@as(usize, 7), small.variant_lookups);
    const unrelated = try testIndependentFusions(testing.allocator, 1, 4096, 2);
    try testing.expectEqual(small.global_statement_visits + 4096, unrelated.global_statement_visits);
    try testing.expectEqual(small.discovery_statement_visits, unrelated.discovery_statement_visits);
    try testing.expectEqual(small.inventory_statement_visits, unrelated.inventory_statement_visits);
    try testing.expectEqual(small.variant_lookups, unrelated.variant_lookups);
    const many = try testIndependentFusions(testing.allocator, 8, 4096, 2);
    try testing.expectEqual(8 * small.inventory_walks, many.inventory_walks);
    try testing.expectEqual(8 * small.definition_walks, many.definition_walks);
    try testing.expectEqual(8 * small.variant_lookups, many.variant_lookups);
    const repeated = try testIndependentFusions(testing.allocator, 1, 0, 128);
    try testing.expectEqual(small.inventory_walks, repeated.inventory_walks);
    try testing.expectEqual(small.definition_walks, repeated.definition_walks);
    try testing.expectEqual(small.inventory_statement_visits + 2 * (128 - 2), repeated.inventory_statement_visits);
    try testing.expectEqual(small.variant_lookups + 2 * (128 - 2), repeated.variant_lookups);
}

test "tag case fusion does not recover opaque producers after descendant cloning" {
    const testing = std.testing;
    var store = LirStore.init(testing.allocator);
    defer store.deinit();
    var layouts = try layout_mod.Store.init(testing.allocator, .u64);
    defer layouts.deinit();
    var graph: TestGraph = .{ .store = &store };
    defer graph.deinit();
    const selector = try graph.local(.u64);
    const result = try graph.local(.u64);
    const outer_param = try graph.local(.bool);
    const outer_id = graph.freshJoin();
    const ret = try store.addCFStmt(.{ .ret = .{ .value = result } }, .test_fixture);
    const shared_jump = try store.addCFStmt(.{ .jump = .{ .target = outer_id } }, .test_fixture);
    // Each arm releases the inner union after building the outer one, so
    // fusion copies the outer constructor ahead of that release and the copy
    // renames it.
    const inner_param = try graph.local(.bool);
    const zero = try graph.tag(outer_param, 0, try graph.releaseUnion(inner_param, shared_jump));
    const one = try graph.tag(outer_param, 1, try graph.releaseUnion(inner_param, shared_jump));
    const inner = try graph.candidateOver(inner_param, selector, .{ zero, one }, 2);
    const outer = try store.addCFStmt(.{ .join = .{
        .id = outer_id,
        .params = try store.addLocalSpan(&.{outer_param}),
        .body = try graph.consumer(outer_param, .{ ret, ret }),
        .remainder = inner,
    } }, .test_fixture);
    const proc = try graph.proc(outer);
    var analysis = body_clone.AnalysisScratch.init(testing.allocator);
    defer analysis.deinit();
    var before: WorkStats = .{};
    var first = (try testFirstCandidate(&store, &layouts, proc, &before, &analysis)).?;
    defer first.deinit(testing.allocator);
    try testing.expectEqual(inner, first.join_stmt);
    const stats = try runWithStats(&store, &layouts);
    try testing.expectEqual(@as(usize, 1), stats.fusions);
    try testing.expectEqual(outer_id, store.getCFStmtImmediate(outer).join.id);
    // Renamed constructors now initialize the outer parameter through explicit
    // transfers. Those are deliberately not recovered as literal producers.
    var walk = try body_clone.ReachableStmts.init(&store, outer);
    defer walk.deinit();
    while (try walk.next()) |stmt_id| {
        const stmt = store.getCFStmt(stmt_id);
        if (stmt == .assign_tag) try testing.expect(stmt.assign_tag.target != outer_param);
    }
}

test "tag case fusion retries an ancestor after a descendant removes an unproduced reentry arm" {
    const testing = std.testing;
    var store = LirStore.init(testing.allocator);
    defer store.deinit();
    var layouts = try layout_mod.Store.init(testing.allocator, .u64);
    defer layouts.deinit();
    var graph: TestGraph = .{ .store = &store };
    defer graph.deinit();
    const selector = try graph.local(.u64);
    const result = try graph.local(.u64);
    const outer_param = try graph.local(.bool);
    const outer_id = graph.freshJoin();
    const ret = try store.addCFStmt(.{ .ret = .{ .value = result } }, .test_fixture);
    const reenter = try store.addCFStmt(.{ .jump = .{ .target = outer_id } }, .test_fixture);
    // Only variant zero is produced. Fusing this join removes the consumer
    // arm that reenters the outer join, making the previously rejected outer
    // candidate eligible without changing any actually selected effect path.
    const inner = try graph.candidate(selector, .{ ret, reenter }, 1);
    const zero_jump = try store.addCFStmt(.{ .jump = .{ .target = outer_id } }, .test_fixture);
    const one_jump = try store.addCFStmt(.{ .jump = .{ .target = outer_id } }, .test_fixture);
    const zero = try graph.tag(outer_param, 0, zero_jump);
    const one = try graph.tag(outer_param, 1, one_jump);
    const choose = try store.addCFStmt(.{ .switch_stmt = .{
        .cond = selector,
        .branches = try store.addCFSwitchBranches(&.{.{ .value = 0, .body = zero }}),
        .default_branch = one,
    } }, .test_fixture);
    const outer = try store.addCFStmt(.{ .join = .{
        .id = outer_id,
        .params = try store.addLocalSpan(&.{outer_param}),
        .body = try graph.consumer(outer_param, .{ inner, ret }),
        .remainder = choose,
    } }, .test_fixture);
    const proc = try graph.proc(outer);
    var analysis = body_clone.AnalysisScratch.init(testing.allocator);
    defer analysis.deinit();
    var before: WorkStats = .{};
    {
        var first = (try testFirstCandidate(&store, &layouts, proc, &before, &analysis)).?;
        defer first.deinit(testing.allocator);
        try testing.expectEqual(inner, first.join_stmt);
    }
    const stats = try runWithStats(&store, &layouts);
    try testing.expectEqual(@as(usize, 2), stats.fusions);
    var walk = try body_clone.ReachableStmts.init(&store, outer);
    defer walk.deinit();
    while (try walk.next()) |stmt_id| {
        const stmt = store.getCFStmt(stmt_id);
        try testing.expect(stmt != .assign_tag);
        if (stmt == .jump) try testing.expect(stmt.jump.target != outer_id);
    }
}

test "tag case fusion fuses a nested candidate in the arm it shares" {
    const testing = std.testing;
    var store = LirStore.init(testing.allocator);
    defer store.deinit();
    var layouts = try layout_mod.Store.init(testing.allocator, .u64);
    defer layouts.deinit();
    var graph: TestGraph = .{ .store = &store };
    defer graph.deinit();
    const selector = try graph.local(.u64);
    const result = try graph.local(.u64);
    const ret = try store.addCFStmt(.{ .ret = .{ .value = result } }, .test_fixture);
    const inner = try graph.candidate(selector, .{ ret, ret }, 2);
    const inner_id = store.getCFStmtImmediate(inner).join.id;
    const outer = try graph.candidate(selector, .{ inner, ret }, 2);
    _ = try graph.proc(outer);
    const stats = try runWithStats(&store, &layouts);
    try testing.expectEqual(@as(usize, 2), stats.fusions);
    // The nested candidate does not read the outer union, so the fused outer
    // variant shares it instead of copying it, and it is fused in place.
    try testing.expect(store.getCFStmtImmediate(inner).join.id != inner_id);
    var reached_inner = false;
    var walk = try body_clone.ReachableStmts.init(&store, outer);
    defer walk.deinit();
    while (try walk.next()) |stmt_id| {
        if (stmt_id == inner) reached_inner = true;
        try testing.expect(store.getCFStmtImmediate(stmt_id).* != .assign_tag);
    }
    try testing.expect(reached_inner);
}

test "tag case fusion rejects a consumer that loops back to the union join" {
    const testing = std.testing;
    var store = LirStore.init(testing.allocator);
    defer store.deinit();
    var layouts = try layout_mod.Store.init(testing.allocator, .u64);
    defer layouts.deinit();
    var graph: TestGraph = .{ .store = &store };
    defer graph.deinit();
    const selector = try graph.local(.u64);
    const result = try graph.local(.u64);
    const ret = try store.addCFStmt(.{ .ret = .{ .value = result } }, .test_fixture);
    const reenter = try store.addCFStmt(.{ .jump = .{ .target = @fromBackingInt(@intCast(graph.next_join)) } }, .test_fixture);
    const root = try graph.candidate(selector, .{ ret, reenter }, 2);
    _ = try graph.proc(root);
    const stats = try runWithStats(&store, &layouts);
    try testing.expectEqual(@as(usize, 0), stats.fusions);
    try testing.expectEqual(@as(usize, 1), stats.inventory_walks);
}

test "tag case fusion shares conditional alias release suffix and rejects extra alias reads" {
    try testConditionalAliasRelease(false);
    try testConditionalAliasRelease(true);
}

fn testConditionalAliasRelease(extra_read: bool) TestError!void {
    const testing = std.testing;
    var store = LirStore.init(testing.allocator);
    defer store.deinit();
    var layouts = try layout_mod.Store.init(testing.allocator, .u64);
    defer layouts.deinit();
    var graph: TestGraph = .{ .store = &store };
    defer graph.deinit();
    const text = try graph.local(.str);
    const result = try graph.local(.u64);
    const tag_layout = try layouts.putTagUnion(&.{ .str, .zst });
    const param = try graph.local(tag_layout);
    const alias = try graph.local(tag_layout);
    const matched = try graph.local(tag_layout);
    const join_id = graph.freshJoin();
    const ret = try store.addCFStmt(.{ .ret = .{ .value = result } }, .test_fixture);
    const release = try store.addCFStmt(.{ .decref_if_initialized = .{
        .cond = result,
        .value = alias,
        .data = try store.addStmtRow(LIR.DecrefIfInitializedData, .{
            .cond_mask = 8,
            .rc = LIR.RcHelper.fromConcrete(.{ .op = .decref, .layout_idx = tag_layout }),
            .atomicity = .single_thread,
        }),
        .next = if (extra_read) try store.addCFStmt(.{ .ret = .{ .value = alias } }, .test_fixture) else ret,
    } }, .test_fixture);
    const left = try graph.local(.u64);
    const right = try graph.local(.u64);
    const prefix_left = try store.addCFStmt(.{ .assign_literal = .{
        .target = left,
        .value = .{ .i64_literal = .{ .value = 1, .layout_idx = .u64 } },
        .next = release,
    } }, .test_fixture);
    const prefix_right = try store.addCFStmt(.{ .assign_literal = .{
        .target = right,
        .value = .{ .i64_literal = .{ .value = 2, .layout_idx = .u64 } },
        .next = release,
    } }, .test_fixture);
    const arm = try store.addCFStmt(.{ .switch_stmt = .{
        .cond = result,
        .branches = try store.addCFSwitchBranches(&.{.{ .value = 0, .body = prefix_left }}),
        .default_branch = prefix_right,
    } }, .test_fixture);
    const consume = try graph.consumer(matched, .{ arm, arm });
    const second_alias = try store.addCFStmt(.{ .assign_ref = .{
        .target = matched,
        .op = .local(alias),
        .next = consume,
    } }, .test_fixture);
    const first_alias = try store.addCFStmt(.{ .assign_ref = .{
        .target = alias,
        .op = .local(param),
        .next = second_alias,
    } }, .test_fixture);
    const jump = try store.addCFStmt(.{ .jump = .{ .target = join_id } }, .test_fixture);
    const build = try store.addCFStmt(.{ .assign_tag = .{
        .target = param,
        .variant_index = 0,
        .discriminant = 0,
        .payload = text,
        .next = jump,
    } }, .test_fixture);
    const root = try store.addCFStmt(.{ .join = .{
        .id = join_id,
        .params = try store.addLocalSpan(&.{param}),
        .body = first_alias,
        .remainder = build,
    } }, .test_fixture);
    _ = try graph.proc(root);
    const stats = try runWithStats(&store, &layouts);
    if (extra_read) {
        try testing.expectEqual(@as(usize, 0), stats.fusions);
        return;
    }
    try testing.expectEqual(@as(usize, 1), stats.fusions);
    var releases: usize = 0;
    var walk = try body_clone.ReachableStmts.init(&store, root);
    defer walk.deinit();
    while (try walk.next()) |stmt_id| {
        const stmt = store.getCFStmtImmediate(stmt_id);
        try testing.expect(stmt.* != .assign_tag);
        if (stmt.* == .decref_if_initialized) {
            releases += 1;
            const cloned = stmt.decref_if_initialized;
            try testing.expectEqual(result, cloned.cond);
            try testing.expectEqual(@as(u64, 8), store.stmtRow(cloned.data).cond_mask);
            try testing.expectEqual(LIR.RcAtomicity.single_thread, store.stmtRow(cloned.data).atomicity);
            try testing.expectEqual(layout_mod.Idx.str, store.getLocal(cloned.value).layout_idx);
            try testing.expect(cloned.value != param and cloned.value != alias and cloned.value != matched);
        }
    }
    try testing.expectEqual(@as(usize, 1), releases);
}

test "tag case fusion variant index preserves pair identity and checks repeated payload presence" {
    var variants = Variants.init(std.testing.allocator);
    defer variants.deinit();
    var stats: WorkStats = .{};
    const first: Variant = .{
        .variant_index = 1,
        .discriminant = 2,
        .has_payload = false,
    };
    try std.testing.expect(try variants.add(first, &stats));
    try std.testing.expect(try variants.add(first, &stats));
    var different = first;
    different.variant_index = 2;
    try std.testing.expect(try variants.add(different, &stats));
    different = first;
    different.discriminant = 1;
    try std.testing.expect(try variants.add(different, &stats));
    different = first;
    different.has_payload = true;
    try std.testing.expect(!try variants.add(different, &stats));
    try std.testing.expectEqual(@as(usize, 3), variants.items.items.len);
    try std.testing.expectEqual(@as(usize, 5), stats.variant_lookups);
}

test "tag case fusion routes distinct discriminants and shares default facts but requires projected payload" {
    try testDiscriminantRouting(false);
    try testDiscriminantRouting(true);
}

fn testDiscriminantRouting(missing_payload: bool) TestError!void {
    const testing = std.testing;
    var store = LirStore.init(testing.allocator);
    defer store.deinit();
    var layouts = try layout_mod.Store.init(testing.allocator, .u64);
    defer layouts.deinit();
    var graph: TestGraph = .{ .store = &store };
    defer graph.deinit();
    const selector = try graph.local(.u64);
    const payload = try graph.local(.u64);
    const param = try graph.local(try layouts.putTagUnion(&.{ .u64, .zst, .zst }));
    const projected = try graph.local(.u64);
    const disc = try graph.local(.u16);
    const join_id = graph.freshJoin();
    const explicit_ret = try store.addCFStmt(.{ .ret = .{ .value = projected } }, .test_fixture);
    const explicit = try store.addCFStmt(.{ .assign_ref = .{
        .target = projected,
        .op = .tagPayload(param, 0, 0, 7),
        .next = explicit_ret,
    } }, .test_fixture);
    const default = try store.addCFStmt(.{ .ret = .{ .value = selector } }, .test_fixture);
    const choose = try store.addCFStmt(.{ .switch_stmt = .{
        .cond = disc,
        .branches = try store.addCFSwitchBranches(&.{.{ .value = 7, .body = explicit }}),
        .default_branch = default,
    } }, .test_fixture);
    const consume = try store.addCFStmt(.{ .assign_ref = .{
        .target = disc,
        .op = .discriminant(param),
        .next = choose,
    } }, .test_fixture);
    var producers: [3]LIR.CFStmtId = undefined;
    for (&producers, 0..) |*producer, index| {
        producer.* = try store.addCFStmt(.{ .assign_tag = .{
            .target = param,
            .variant_index = @intCast(index),
            .discriminant = @intCast(7 + index),
            .payload = if (index == 0 and !missing_payload) payload else null,
            .next = try store.addCFStmt(.{ .jump = .{ .target = join_id } }, .test_fixture),
        } }, .test_fixture);
    }
    const produce = try store.addCFStmt(.{ .switch_stmt = .{
        .cond = selector,
        .branches = try store.addCFSwitchBranches(&.{
            .{ .value = 0, .body = producers[0] },
            .{ .value = 1, .body = producers[1] },
        }),
        .default_branch = producers[2],
    } }, .test_fixture);
    const root = try store.addCFStmt(.{ .join = .{
        .id = join_id,
        .params = try store.addLocalSpan(&.{param}),
        .body = consume,
        .remainder = produce,
    } }, .test_fixture);
    _ = try graph.proc(root);
    const stats = try runWithStats(&store, &layouts);
    try testing.expectEqual(@as(usize, if (missing_payload) 0 else 1), stats.fusions);
    if (missing_payload) return;
    // One inventory per distinct arm, not per variant selecting the default.
    try testing.expectEqual(@as(usize, 2), stats.definition_walks);
    for (producers, 0..) |producer, index| {
        const rewritten = store.getCFStmtImmediate(producer);
        const target = if (rewritten.* == .set_local)
            store.getCFStmtImmediate(rewritten.set_local.next).jump.target
        else
            rewritten.jump.target;
        var destination = root;
        while (store.getCFStmtImmediate(destination).join.id != target) {
            destination = store.getCFStmtImmediate(destination).join.remainder;
        }
        const join = store.getCFStmtImmediate(destination).join;
        if (index == 0) {
            const write = rewritten.set_local;
            try testing.expectEqual(payload, write.value);
            try testing.expectEqual(GuardedList.at(store.getLocalSpan(join.params), 0), write.target);
            try testing.expectEqual(join.id, store.getCFStmtImmediate(write.next).jump.target);
            const projection = store.getCFStmtImmediate(join.body).assign_ref;
            try testing.expectEqual(write.target, projection.op.source);
            try testing.expectEqual(projection.target, store.getCFStmtImmediate(projection.next).ret.value);
        } else {
            try testing.expectEqual(join.id, rewritten.jump.target);
            try testing.expectEqual(selector, store.getCFStmtImmediate(join.body).ret.value);
        }
    }
    var defaults: usize = 0;
    var explicit_returns: usize = 0;
    var walk = try body_clone.ReachableStmts.init(&store, root);
    defer walk.deinit();
    while (try walk.next()) |id| {
        const stmt = store.getCFStmtImmediate(id);
        try testing.expect(stmt.* != .assign_tag);
        if (stmt.* == .ret) {
            if (stmt.ret.value == selector) {
                defaults += 1;
            } else {
                explicit_returns += 1;
                try testing.expect(stmt.ret.value != projected);
                try testing.expectEqual(layout_mod.Idx.u64, store.getLocal(stmt.ret.value).layout_idx);
            }
        }
    }
    // Both variants selecting the default arm share it; it reads nothing of
    // the union, so neither needs a copy.
    try testing.expectEqual(@as(usize, 1), defaults);
    try testing.expectEqual(@as(usize, 1), explicit_returns);
}

test "tag case fusion indexes reused join ids per procedure when cloning nested and external jumps" {
    const testing = std.testing;
    var store = LirStore.init(testing.allocator);
    defer store.deinit();
    var layouts = try layout_mod.Store.init(testing.allocator, .u64);
    defer layouts.deinit();
    var roots: [2]LIR.CFStmtId = undefined;
    var results: [2]LIR.LocalId = undefined;
    const external_id: LIR.JoinPointId = @fromBackingInt(@intCast(1));
    const internal_id: LIR.JoinPointId = @fromBackingInt(@intCast(2));
    for (&roots, &results) |*root, *result| {
        // Both procedures reuse all source join IDs but own distinct parameters.
        var graph: TestGraph = .{ .store = &store };
        defer graph.deinit();
        const selector = try graph.local(.u64);
        result.* = try graph.local(.u64);
        const ret = try store.addCFStmt(.{ .ret = .{ .value = result.* } }, .test_fixture);
        const external_jump = try store.addCFStmt(.{ .jump = .{ .target = external_id } }, .test_fixture);
        const internal_jump = try store.addCFStmt(.{ .jump = .{ .target = internal_id } }, .test_fixture);
        const initialize = try store.addCFStmt(.{ .assign_literal = .{
            .target = result.*,
            .value = .{ .i64_literal = .{ .value = 42, .layout_idx = .u64 } },
            .next = internal_jump,
        } }, .test_fixture);
        // Releasing the union makes each fused variant copy the arm.
        const param = try graph.local(.bool);
        const arm = try store.addCFStmt(.{ .join = .{
            .id = internal_id,
            .params = try store.addLocalSpan(&.{result.*}),
            .body = external_jump,
            .remainder = try graph.releaseUnion(param, initialize),
        } }, .test_fixture);
        const candidate = try graph.candidateOver(param, selector, .{ arm, arm }, 2);
        root.* = try store.addCFStmt(.{ .join = .{
            .id = external_id,
            .params = try store.addLocalSpan(&.{result.*}),
            .body = ret,
            .remainder = candidate,
        } }, .test_fixture);
        _ = try graph.proc(root.*);
    }
    const stats = try runWithStats(&store, &layouts);
    try testing.expectEqual(@as(usize, 2), stats.fusions);
    var cloned_ids = collections.DenseMap(LIR.JoinPointId, void).init(testing.allocator);
    defer cloned_ids.deinit();
    for (roots, results) |root, result| {
        var bridges: usize = 0;
        var nested: usize = 0;
        var walk = try body_clone.ReachableStmts.init(&store, root);
        defer walk.deinit();
        while (try walk.next()) |id| {
            const stmt = store.getCFStmt(id);
            try testing.expect(stmt != .assign_tag);
            if (stmt == .join and stmt.join.id != external_id) {
                try testing.expect(@backingInt(stmt.join.id) > @backingInt(internal_id));
                try testing.expect(!cloned_ids.contains(stmt.join.id));
                try cloned_ids.put(stmt.join.id, {});
                const params = store.getLocalSpan(stmt.join.params);
                if (params.len == 0) continue; // The payload-free variant join.
                nested += 1;
                const cloned_param = GuardedList.at(params, 0);
                try testing.expect(cloned_param != result);
                const bridge = store.getCFStmtImmediate(stmt.join.body).set_local;
                try testing.expectEqual(result, bridge.target);
                try testing.expectEqual(cloned_param, bridge.value);
                try testing.expectEqual(LIR.SetLocalWriteMode.initialize_join_param, bridge.mode);
                try testing.expectEqual(external_id, store.getCFStmtImmediate(bridge.next).jump.target);
                const initialized = store.getCFStmtImmediate(stmt.join.remainder).assign_literal;
                try testing.expectEqual(cloned_param, initialized.target);
                try testing.expectEqual(stmt.join.id, store.getCFStmtImmediate(initialized.next).jump.target);
                bridges += 1;
            }
        }
        try testing.expectEqual(@as(usize, 2), nested);
        try testing.expectEqual(@as(usize, 2), bridges);
    }
}

test "tag case fusion routes exact constructor edges without materializing tags" {
    const testing = std.testing;
    var store = LirStore.init(testing.allocator);
    defer store.deinit();
    var layouts = try layout_mod.Store.init(testing.allocator, .u64);
    defer layouts.deinit();

    const param = try store.addLocal(.{ .layout_idx = .bool });
    const disc = try store.addLocal(.{ .layout_idx = .u16 });
    const selector = try store.addLocal(.{ .layout_idx = .bool });
    const zero = try store.addLocal(.{ .layout_idx = .u64 });
    const one = try store.addLocal(.{ .layout_idx = .u64 });
    const join_id: LIR.JoinPointId = @fromBackingInt(@intCast(body_clone.firstFreshJoinPoint(&store)));

    const ret_zero = try store.addCFStmt(.{ .ret = .{ .value = zero } }, .test_fixture);
    const branch_zero = try store.addCFStmt(.{ .assign_literal = .{
        .target = zero,
        .value = .{ .i64_literal = .{ .value = 0, .layout_idx = .u64 } },
        .next = ret_zero,
    } }, .test_fixture);
    const ret_one = try store.addCFStmt(.{ .ret = .{ .value = one } }, .test_fixture);
    const branch_one = try store.addCFStmt(.{ .assign_literal = .{
        .target = one,
        .value = .{ .i64_literal = .{ .value = 1, .layout_idx = .u64 } },
        .next = ret_one,
    } }, .test_fixture);
    const consume = try store.addCFStmt(.{ .switch_stmt = .{
        .cond = disc,
        .branches = try store.addCFSwitchBranches(&.{.{ .value = 0, .body = branch_zero }}),
        .default_branch = branch_one,
    } }, .test_fixture);
    const read_disc = try store.addCFStmt(.{ .assign_ref = .{
        .target = disc,
        .op = .discriminant(param),
        .next = consume,
    } }, .test_fixture);

    const jump_zero = try store.addCFStmt(.{ .jump = .{ .target = join_id } }, .test_fixture);
    const build_zero = try store.addCFStmt(.{ .assign_tag = .{
        .target = param,
        .variant_index = 0,
        .discriminant = 0,
        .payload = null,
        .next = jump_zero,
    } }, .test_fixture);
    const jump_one = try store.addCFStmt(.{ .jump = .{ .target = join_id } }, .test_fixture);
    const build_one = try store.addCFStmt(.{ .assign_tag = .{
        .target = param,
        .variant_index = 1,
        .discriminant = 1,
        .payload = null,
        .next = jump_one,
    } }, .test_fixture);
    const choose = try store.addCFStmt(.{ .switch_stmt = .{
        .cond = selector,
        .branches = try store.addCFSwitchBranches(&.{.{ .value = 0, .body = build_zero }}),
        .default_branch = build_one,
    } }, .test_fixture);
    const body = try store.addCFStmt(.{ .join = .{
        .id = join_id,
        .params = try store.addLocalSpan(&.{param}),
        .body = read_disc,
        .remainder = choose,
    } }, .test_fixture);
    const proc = try store.addProcSpec(.{
        .name = LIR.Symbol.fromRaw(1),
        .identity = LIR.ProcIdentity.forTest(2),
        .args = try store.addLocalSpan(&.{selector}),
        .body = .some(body),
        .frame_locals = try store.addLocalSpan(&.{ param, disc, selector, zero, one }),
        .ret_layout = .u64,
    }, .none);

    try run(&store, &layouts);

    var walk = try body_clone.ReachableStmts.init(&store, store.getProcSpecImmediate(proc).body.get().?);
    defer walk.deinit();
    while (try walk.next()) |stmt_id| {
        const stmt = store.getCFStmt(stmt_id);
        if (stmt == .assign_tag) try testing.expect(stmt.assign_tag.target != param);
        if (stmt == .assign_ref and stmt.assign_ref.target == disc) return error.TestUnexpectedResult;
    }
}

test "tag case fusion shares the suffix its arms converge on" {
    const testing = std.testing;
    var store = LirStore.init(testing.allocator);
    defer store.deinit();
    var layouts = try layout_mod.Store.init(testing.allocator, .u64);
    defer layouts.deinit();

    const tag_layout = try layouts.putTagUnion(&.{ .zst, .zst, .zst });
    const param = try store.addLocal(.{ .layout_idx = tag_layout });
    const disc = try store.addLocal(.{ .layout_idx = .u16 });
    const selector = try store.addLocal(.{ .layout_idx = .u16 });
    const zero = try store.addLocal(.{ .layout_idx = .u64 });
    const one_prefix = try store.addLocal(.{ .layout_idx = .u64 });
    const two_prefix = try store.addLocal(.{ .layout_idx = .u64 });
    const shared_default = try store.addLocal(.{ .layout_idx = .u64 });
    const join_id: LIR.JoinPointId = @fromBackingInt(@intCast(body_clone.firstFreshJoinPoint(&store)));

    const ret_zero = try store.addCFStmt(.{ .ret = .{ .value = zero } }, .test_fixture);
    const branch_zero = try store.addCFStmt(.{ .assign_literal = .{
        .target = zero,
        .value = .{ .i64_literal = .{ .value = 0, .layout_idx = .u64 } },
        .next = ret_zero,
    } }, .test_fixture);
    const ret_default = try store.addCFStmt(.{ .ret = .{ .value = shared_default } }, .test_fixture);
    const branch_default = try store.addCFStmt(.{ .assign_literal = .{
        .target = shared_default,
        .value = .{ .i64_literal = .{ .value = 7, .layout_idx = .u64 } },
        .next = ret_default,
    } }, .test_fixture);
    const branch_one = try store.addCFStmt(.{ .assign_literal = .{
        .target = one_prefix,
        .value = .{ .i64_literal = .{ .value = 1, .layout_idx = .u64 } },
        .next = branch_default,
    } }, .test_fixture);
    const branch_two = try store.addCFStmt(.{ .assign_literal = .{
        .target = two_prefix,
        .value = .{ .i64_literal = .{ .value = 2, .layout_idx = .u64 } },
        .next = branch_default,
    } }, .test_fixture);
    const consume = try store.addCFStmt(.{ .switch_stmt = .{
        .cond = disc,
        .branches = try store.addCFSwitchBranches(&.{
            .{ .value = 0, .body = branch_zero },
            .{ .value = 1, .body = branch_one },
        }),
        .default_branch = branch_two,
    } }, .test_fixture);
    const read_disc = try store.addCFStmt(.{ .assign_ref = .{
        .target = disc,
        .op = .discriminant(param),
        .next = consume,
    } }, .test_fixture);

    const jump_zero = try store.addCFStmt(.{ .jump = .{ .target = join_id } }, .test_fixture);
    const build_zero = try store.addCFStmt(.{ .assign_tag = .{
        .target = param,
        .variant_index = 0,
        .discriminant = 0,
        .payload = null,
        .next = jump_zero,
    } }, .test_fixture);
    const jump_one = try store.addCFStmt(.{ .jump = .{ .target = join_id } }, .test_fixture);
    const build_one = try store.addCFStmt(.{ .assign_tag = .{
        .target = param,
        .variant_index = 1,
        .discriminant = 1,
        .payload = null,
        .next = jump_one,
    } }, .test_fixture);
    const jump_two = try store.addCFStmt(.{ .jump = .{ .target = join_id } }, .test_fixture);
    const build_two = try store.addCFStmt(.{ .assign_tag = .{
        .target = param,
        .variant_index = 2,
        .discriminant = 2,
        .payload = null,
        .next = jump_two,
    } }, .test_fixture);
    const choose = try store.addCFStmt(.{ .switch_stmt = .{
        .cond = selector,
        .branches = try store.addCFSwitchBranches(&.{
            .{ .value = 0, .body = build_zero },
            .{ .value = 1, .body = build_one },
        }),
        .default_branch = build_two,
    } }, .test_fixture);
    const body = try store.addCFStmt(.{ .join = .{
        .id = join_id,
        .params = try store.addLocalSpan(&.{param}),
        .body = read_disc,
        .remainder = choose,
    } }, .test_fixture);
    const proc = try store.addProcSpec(.{
        .name = LIR.Symbol.fromRaw(1),
        .identity = LIR.ProcIdentity.forTest(1),
        .args = try store.addLocalSpan(&.{selector}),
        .body = .some(body),
        .frame_locals = try store.addLocalSpan(&.{ param, disc, selector, zero, one_prefix, two_prefix, shared_default }),
        .ret_layout = .u64,
    }, .none);

    try run(&store, &layouts);

    // Neither arm reads the union, so both fused variants keep their arm and
    // the suffix it converges on, which still defines its local once.
    var default_count: usize = 0;
    var walk = try body_clone.ReachableStmts.init(&store, store.getProcSpecImmediate(proc).body.get().?);
    defer walk.deinit();
    while (try walk.next()) |stmt_id| {
        const stmt = store.getCFStmt(stmt_id);
        if (stmt != .assign_literal or stmt.assign_literal.value != .i64_literal) continue;
        if (stmt.assign_literal.value.i64_literal.value != 7) continue;
        try testing.expectEqual(branch_default, stmt_id);
        try testing.expectEqual(shared_default, stmt.assign_literal.target);
        default_count += 1;
    }
    try testing.expectEqual(@as(usize, 1), default_count);
}

test "tag case fusion carries releases on a producer edge" {
    const testing = std.testing;
    var store = LirStore.init(testing.allocator);
    defer store.deinit();
    var layouts = try layout_mod.Store.init(testing.allocator, .u64);
    defer layouts.deinit();

    const tag_layout = try layouts.putTagUnion(&.{ .zst, .zst });
    const param = try store.addLocal(.{ .layout_idx = tag_layout });
    const disc = try store.addLocal(.{ .layout_idx = .u16 });
    const selector = try store.addLocal(.{ .layout_idx = .bool });
    const finished = try store.addLocal(.{ .layout_idx = .str });
    const zero = try store.addLocal(.{ .layout_idx = .u64 });
    const one = try store.addLocal(.{ .layout_idx = .u64 });
    const join_id: LIR.JoinPointId = @fromBackingInt(@intCast(body_clone.firstFreshJoinPoint(&store)));

    const ret_zero = try store.addCFStmt(.{ .ret = .{ .value = zero } }, .test_fixture);
    const branch_zero = try store.addCFStmt(.{ .assign_literal = .{
        .target = zero,
        .value = .{ .i64_literal = .{ .value = 0, .layout_idx = .u64 } },
        .next = ret_zero,
    } }, .test_fixture);
    const ret_one = try store.addCFStmt(.{ .ret = .{ .value = one } }, .test_fixture);
    const branch_one = try store.addCFStmt(.{ .assign_literal = .{
        .target = one,
        .value = .{ .i64_literal = .{ .value = 1, .layout_idx = .u64 } },
        .next = ret_one,
    } }, .test_fixture);
    const consume = try store.addCFStmt(.{ .switch_stmt = .{
        .cond = disc,
        .branches = try store.addCFSwitchBranches(&.{.{ .value = 0, .body = branch_zero }}),
        .default_branch = branch_one,
    } }, .test_fixture);
    const read_disc = try store.addCFStmt(.{ .assign_ref = .{
        .target = disc,
        .op = .discriminant(param),
        .next = consume,
    } }, .test_fixture);

    // The first edge releases a value it has finished with before jumping.
    const jump_zero = try store.addCFStmt(.{ .jump = .{ .target = join_id } }, .test_fixture);
    const release = try store.addCFStmt(.{ .decref = .{
        .value = finished,
        .rc = try store.addRcHelperRef(LIR.RcHelper.fromConcrete(.{ .op = .decref, .layout_idx = .str })),
        .next = jump_zero,
    } }, .test_fixture);
    const build_zero = try store.addCFStmt(.{ .assign_tag = .{
        .target = param,
        .variant_index = 0,
        .discriminant = 0,
        .payload = null,
        .next = release,
    } }, .test_fixture);
    const jump_one = try store.addCFStmt(.{ .jump = .{ .target = join_id } }, .test_fixture);
    const build_one = try store.addCFStmt(.{ .assign_tag = .{
        .target = param,
        .variant_index = 1,
        .discriminant = 1,
        .payload = null,
        .next = jump_one,
    } }, .test_fixture);
    const choose = try store.addCFStmt(.{ .switch_stmt = .{
        .cond = selector,
        .branches = try store.addCFSwitchBranches(&.{.{ .value = 0, .body = build_zero }}),
        .default_branch = build_one,
    } }, .test_fixture);
    const body = try store.addCFStmt(.{ .join = .{
        .id = join_id,
        .params = try store.addLocalSpan(&.{param}),
        .body = read_disc,
        .remainder = choose,
    } }, .test_fixture);
    const proc = try store.addProcSpec(.{
        .name = LIR.Symbol.fromRaw(1),
        .identity = LIR.ProcIdentity.forTest(1),
        .args = try store.addLocalSpan(&.{ selector, finished }),
        .body = .some(body),
        .frame_locals = try store.addLocalSpan(&.{ param, disc, selector, finished, zero, one }),
        .ret_layout = .u64,
    }, .none);

    try run(&store, &layouts);

    var releases: u32 = 0;
    var walk = try body_clone.ReachableStmts.init(&store, store.getProcSpecImmediate(proc).body.get().?);
    defer walk.deinit();
    while (try walk.next()) |stmt_id| {
        const stmt = store.getCFStmt(stmt_id);
        if (stmt == .assign_tag) try testing.expect(stmt.assign_tag.target != param);
        if (stmt == .assign_ref and stmt.assign_ref.target == disc) return error.TestUnexpectedResult;
        if (stmt == .decref and stmt.decref.value == finished) releases += 1;
    }
    try testing.expectEqual(@as(u32, 1), releases);
}

test "tag case fusion releases the payload where an arm released the union" {
    const testing = std.testing;
    var store = LirStore.init(testing.allocator);
    defer store.deinit();
    var layouts = try layout_mod.Store.init(testing.allocator, .u64);
    defer layouts.deinit();

    const tag_layout = try layouts.putTagUnion(&.{ .zst, .str });
    const param = try store.addLocal(.{ .layout_idx = tag_layout });
    const disc = try store.addLocal(.{ .layout_idx = .u16 });
    const selector = try store.addLocal(.{ .layout_idx = .bool });
    const text = try store.addLocal(.{ .layout_idx = .str });
    const taken = try store.addLocal(.{ .layout_idx = .str });
    const zero = try store.addLocal(.{ .layout_idx = .u64 });
    const one = try store.addLocal(.{ .layout_idx = .u64 });
    const join_id: LIR.JoinPointId = @fromBackingInt(@intCast(body_clone.firstFreshJoinPoint(&store)));

    // The payload arm reads the payload, then releases the whole union.
    const ret_one = try store.addCFStmt(.{ .ret = .{ .value = one } }, .test_fixture);
    const release_union = try store.addCFStmt(.{ .decref = .{
        .value = param,
        .rc = try store.addRcHelperRef(LIR.RcHelper.fromConcrete(.{ .op = .decref, .layout_idx = tag_layout })),
        .next = ret_one,
    } }, .test_fixture);
    const lit_one = try store.addCFStmt(.{ .assign_literal = .{
        .target = one,
        .value = .{ .i64_literal = .{ .value = 1, .layout_idx = .u64 } },
        .next = release_union,
    } }, .test_fixture);
    const branch_one = try store.addCFStmt(.{ .assign_ref = .{
        .target = taken,
        .op = .tagPayloadStruct(param, 1, 1),
        .next = lit_one,
    } }, .test_fixture);
    const ret_zero = try store.addCFStmt(.{ .ret = .{ .value = zero } }, .test_fixture);
    const branch_zero = try store.addCFStmt(.{ .assign_literal = .{
        .target = zero,
        .value = .{ .i64_literal = .{ .value = 0, .layout_idx = .u64 } },
        .next = ret_zero,
    } }, .test_fixture);
    const consume = try store.addCFStmt(.{ .switch_stmt = .{
        .cond = disc,
        .branches = try store.addCFSwitchBranches(&.{.{ .value = 1, .body = branch_one }}),
        .default_branch = branch_zero,
    } }, .test_fixture);
    const read_disc = try store.addCFStmt(.{ .assign_ref = .{
        .target = disc,
        .op = .discriminant(param),
        .next = consume,
    } }, .test_fixture);

    const jump_zero = try store.addCFStmt(.{ .jump = .{ .target = join_id } }, .test_fixture);
    const build_zero = try store.addCFStmt(.{ .assign_tag = .{
        .target = param,
        .variant_index = 0,
        .discriminant = 0,
        .payload = null,
        .next = jump_zero,
    } }, .test_fixture);
    const jump_one = try store.addCFStmt(.{ .jump = .{ .target = join_id } }, .test_fixture);
    const build_one = try store.addCFStmt(.{ .assign_tag = .{
        .target = param,
        .variant_index = 1,
        .discriminant = 1,
        .payload = text,
        .next = jump_one,
    } }, .test_fixture);
    const choose = try store.addCFStmt(.{ .switch_stmt = .{
        .cond = selector,
        .branches = try store.addCFSwitchBranches(&.{.{ .value = 0, .body = build_zero }}),
        .default_branch = build_one,
    } }, .test_fixture);
    const body = try store.addCFStmt(.{ .join = .{
        .id = join_id,
        .params = try store.addLocalSpan(&.{param}),
        .body = read_disc,
        .remainder = choose,
    } }, .test_fixture);
    const proc = try store.addProcSpec(.{
        .name = LIR.Symbol.fromRaw(1),
        .identity = LIR.ProcIdentity.forTest(1),
        .args = try store.addLocalSpan(&.{ selector, text }),
        .body = .some(body),
        .frame_locals = try store.addLocalSpan(&.{ param, disc, selector, text, taken, zero, one }),
        .ret_layout = .u64,
    }, .none);

    try run(&store, &layouts);

    var payload_releases: u32 = 0;
    var walk = try body_clone.ReachableStmts.init(&store, store.getProcSpecImmediate(proc).body.get().?);
    defer walk.deinit();
    while (try walk.next()) |stmt_id| {
        const stmt = store.getCFStmt(stmt_id);
        if (stmt == .assign_tag) try testing.expect(stmt.assign_tag.target != param);
        if (stmt == .assign_ref and stmt.assign_ref.target == disc) return error.TestUnexpectedResult;
        if (stmt == .decref) {
            try testing.expect(stmt.decref.value != param);
            if (store.getLocal(stmt.decref.value).layout_idx == .str) payload_releases += 1;
        }
    }
    try testing.expectEqual(@as(u32, 1), payload_releases);
}

fn testContinuationJoin(shared_continuation: bool) TestError!void {
    const testing = std.testing;
    var store = LirStore.init(testing.allocator);
    defer store.deinit();
    var layouts = try layout_mod.Store.init(testing.allocator, .u64);
    defer layouts.deinit();

    const tag_layout = try layouts.putTagUnion(&.{ .zst, .zst });
    const param = try store.addLocal(.{ .layout_idx = tag_layout });
    const disc = try store.addLocal(.{ .layout_idx = .u16 });
    const selector = try store.addLocal(.{ .layout_idx = .u8 });
    const out = try store.addLocal(.{ .layout_idx = .u64 });
    const zero = try store.addLocal(.{ .layout_idx = .u64 });
    const one = try store.addLocal(.{ .layout_idx = .u64 });
    const join_id: LIR.JoinPointId = @fromBackingInt(@intCast(body_clone.firstFreshJoinPoint(&store)));
    const cont_id: LIR.JoinPointId = @fromBackingInt(@intCast(@backingInt(join_id) + 1));

    // Each arm initializes the match result and jumps to its continuation,
    // which lowering declared at the head of the union join's body.
    const jump_cont_zero = try store.addCFStmt(.{ .jump = .{ .target = cont_id } }, .test_fixture);
    const set_zero = try store.addCFStmt(.{ .set_local = .{ .target = out, .value = zero, .mode = .initialize_join_param, .next = jump_cont_zero } }, .test_fixture);
    const branch_zero = try store.addCFStmt(.{ .assign_literal = .{
        .target = zero,
        .value = .{ .i64_literal = .{ .value = 0, .layout_idx = .u64 } },
        .next = set_zero,
    } }, .test_fixture);
    const jump_cont_one = try store.addCFStmt(.{ .jump = .{ .target = cont_id } }, .test_fixture);
    const set_one = try store.addCFStmt(.{ .set_local = .{ .target = out, .value = one, .mode = .initialize_join_param, .next = jump_cont_one } }, .test_fixture);
    const branch_one = try store.addCFStmt(.{ .assign_literal = .{
        .target = one,
        .value = .{ .i64_literal = .{ .value = 1, .layout_idx = .u64 } },
        .next = set_one,
    } }, .test_fixture);
    const consume = try store.addCFStmt(.{ .switch_stmt = .{
        .cond = disc,
        .branches = try store.addCFSwitchBranches(&.{.{ .value = 0, .body = branch_zero }}),
        .default_branch = branch_one,
    } }, .test_fixture);
    const read_disc = try store.addCFStmt(.{ .assign_ref = .{
        .target = disc,
        .op = .discriminant(param),
        .next = consume,
    } }, .test_fixture);
    const ret_out = try store.addCFStmt(.{ .ret = .{ .value = out } }, .test_fixture);
    const cont = try store.addCFStmt(.{ .join = .{
        .id = cont_id,
        .params = try store.addLocalSpan(&.{out}),
        .body = ret_out,
        .remainder = read_disc,
    } }, .test_fixture);

    const jump_zero = try store.addCFStmt(.{ .jump = .{ .target = join_id } }, .test_fixture);
    const build_zero = try store.addCFStmt(.{ .assign_tag = .{
        .target = param,
        .variant_index = 0,
        .discriminant = 0,
        .payload = null,
        .next = jump_zero,
    } }, .test_fixture);
    const jump_one = try store.addCFStmt(.{ .jump = .{ .target = join_id } }, .test_fixture);
    const build_one = try store.addCFStmt(.{ .assign_tag = .{
        .target = param,
        .variant_index = 1,
        .discriminant = 1,
        .payload = null,
        .next = jump_one,
    } }, .test_fixture);
    const external_id: LIR.JoinPointId = @fromBackingInt(@intCast(@backingInt(cont_id) + 1));
    const external_build: ?LIR.CFStmtId = if (shared_continuation) try store.addCFStmt(.{ .assign_tag = .{
        .target = param,
        .variant_index = 0,
        .discriminant = 0,
        .payload = null,
        .next = try store.addCFStmt(.{ .jump = .{ .target = external_id } }, .test_fixture),
    } }, .test_fixture) else null;
    const producer_branches = [_]LIR.CFSwitchBranch{
        .{ .value = 0, .body = build_zero },
        .{ .value = 2, .body = external_build orelse build_zero },
    };
    const choose = try store.addCFStmt(.{ .switch_stmt = .{
        .cond = selector,
        .branches = try store.addCFSwitchBranches(producer_branches[0..(if (shared_continuation) @as(usize, 2) else 1)]),
        .default_branch = build_one,
    } }, .test_fixture);
    const body = try store.addCFStmt(.{ .join = .{
        .id = join_id,
        .params = try store.addLocalSpan(&.{param}),
        .body = cont,
        .remainder = choose,
    } }, .test_fixture);
    const proc = try store.addProcSpec(.{
        .name = LIR.Symbol.fromRaw(1),
        .identity = LIR.ProcIdentity.forTest(1),
        .args = try store.addLocalSpan(&.{selector}),
        // Inlined control flow can retain the same continuation as the body
        // of an enclosing join as well as the tag consumer's wrapper.
        .body = .some(if (shared_continuation) try store.addCFStmt(.{ .join = .{
            .id = external_id,
            .params = .empty(),
            .body = cont,
            .remainder = body,
        } }, .test_fixture) else body),
        .frame_locals = try store.addLocalSpan(&.{ param, disc, selector, out, zero, one }),
        .ret_layout = .u64,
    }, .none);

    try run(&store, &layouts);

    // The continuation is now the outermost declaration, and every jump to it
    // sits inside its remainder.
    const proc_body = store.getProcSpecImmediate(proc).body.get().?;
    const root = store.getCFStmtImmediate(if (shared_continuation) store.getCFStmtImmediate(proc_body).join.remainder else proc_body);
    try testing.expect(root.* == .join);
    if (shared_continuation) {
        try testing.expect(root.join.id != cont_id);
        try testing.expect(GuardedList.at(store.getLocalSpan(root.join.params), 0) != out);
        try testing.expect(store.getCFStmtImmediate(external_build.?).* == .assign_tag);
        try testing.expectEqual(cont, store.getCFStmtImmediate(proc_body).join.body);
        try testing.expectEqual(read_disc, store.getCFStmtImmediate(cont).join.remainder);
    } else {
        try testing.expectEqual(cont_id, root.join.id);
    }
    var jumps_to_cont: u32 = 0;
    var walk = try body_clone.ReachableStmts.init(&store, root.join.remainder);
    defer walk.deinit();
    while (try walk.next()) |stmt_id| {
        const stmt = store.getCFStmtImmediate(stmt_id);
        if (stmt.* == .assign_tag and stmt.assign_tag.target == param) {
            try testing.expectEqual(external_build, @as(?LIR.CFStmtId, stmt_id));
        }
        if (stmt.* == .assign_ref and stmt.assign_ref.target == disc) return error.TestUnexpectedResult;
        if (stmt.* == .jump and stmt.jump.target == root.join.id) jumps_to_cont += 1;
    }
    try testing.expectEqual(@as(u32, 2), jumps_to_cont);

    var declarations = collections.DenseMap(LIR.JoinPointId, LIR.CFStmtId).init(testing.allocator);
    defer declarations.deinit();
    var all = try body_clone.ReachableStmts.init(&store, store.getProcSpecImmediate(proc).body.get().?);
    defer all.deinit();
    while (try all.next()) |stmt_id| {
        const stmt = store.getCFStmtImmediate(stmt_id);
        if (stmt.* != .join) continue;
        const entry = try declarations.getOrPut(stmt.join.id);
        try testing.expect(!entry.found_existing);
        entry.value_ptr.* = stmt_id;
    }
}

test "tag case fusion keeps the match's continuation join enclosing the fused arms" {
    try testContinuationJoin(false);
}

test "tag case fusion preserves a continuation declaration shared with a producer" {
    try testContinuationJoin(true);
}

test "tag case fusion keeps an arm's binder that the continuation it jumps to reads" {
    const testing = std.testing;
    var store = LirStore.init(testing.allocator);
    defer store.deinit();
    var layouts = try layout_mod.Store.init(testing.allocator, .u64);
    defer layouts.deinit();

    const param = try store.addLocal(.{ .layout_idx = try layouts.putTagUnion(&.{ .u64, .u64 }) });
    const disc = try store.addLocal(.{ .layout_idx = .u16 });
    const selector = try store.addLocal(.{ .layout_idx = .u8 });
    const binder = try store.addLocal(.{ .layout_idx = .u64 });
    const three = try store.addLocal(.{ .layout_idx = .u64 });
    const four = try store.addLocal(.{ .layout_idx = .u64 });
    const join_id: LIR.JoinPointId = @fromBackingInt(@intCast(body_clone.firstFreshJoinPoint(&store)));
    const shared_id: LIR.JoinPointId = @fromBackingInt(@intCast(@backingInt(join_id) + 1));

    // `match value { A(v) | B(v) => v }` as `.boxy` lowers it: each
    // alternative binds the one local of `v` and jumps to the body they
    // share, a join with no parameters whose body reads that local.
    var arms: [2]LIR.CFStmtId = undefined;
    for (&arms, 0..) |*arm, variant| {
        arm.* = try store.addCFStmt(.{ .assign_ref = .{
            .target = binder,
            .op = .tagPayload(param, 0, @intCast(variant), @intCast(variant)),
            .next = try store.addCFStmt(.{ .jump = .{ .target = shared_id } }, .test_fixture),
        } }, .test_fixture);
    }
    const consume = try store.addCFStmt(.{ .switch_stmt = .{
        .cond = disc,
        .branches = try store.addCFSwitchBranches(&.{.{ .value = 0, .body = arms[0] }}),
        .default_branch = arms[1],
    } }, .test_fixture);
    const read_disc = try store.addCFStmt(.{ .assign_ref = .{
        .target = disc,
        .op = .discriminant(param),
        .next = consume,
    } }, .test_fixture);
    const ret_binder = try store.addCFStmt(.{ .ret = .{ .value = binder } }, .test_fixture);
    const shared = try store.addCFStmt(.{ .join = .{
        .id = shared_id,
        .params = .empty(),
        .body = ret_binder,
        .remainder = read_disc,
    } }, .test_fixture);

    var producers: [2]LIR.CFStmtId = undefined;
    for (&producers, [_]LIR.LocalId{ three, four }, [_]i64{ 3, 4 }, 0..) |*producer, payload, value, variant| {
        producer.* = try store.addCFStmt(.{ .assign_literal = .{
            .target = payload,
            .value = .{ .i64_literal = .{ .value = value, .layout_idx = .u64 } },
            .next = try store.addCFStmt(.{ .assign_tag = .{
                .target = param,
                .variant_index = @intCast(variant),
                .discriminant = @intCast(variant),
                .payload = payload,
                .next = try store.addCFStmt(.{ .jump = .{ .target = join_id } }, .test_fixture),
            } }, .test_fixture),
        } }, .test_fixture);
    }
    const choose = try store.addCFStmt(.{ .switch_stmt = .{
        .cond = selector,
        .branches = try store.addCFSwitchBranches(&.{.{ .value = 0, .body = producers[0] }}),
        .default_branch = producers[1],
    } }, .test_fixture);
    const body = try store.addCFStmt(.{ .join = .{
        .id = join_id,
        .params = try store.addLocalSpan(&.{param}),
        .body = shared,
        .remainder = choose,
    } }, .test_fixture);
    const proc = try store.addProcSpec(.{
        .name = LIR.Symbol.fromRaw(1),
        .identity = LIR.ProcIdentity.forTest(1),
        .args = try store.addLocalSpan(&.{selector}),
        .body = .some(body),
        .frame_locals = try store.addLocalSpan(&.{ param, disc, selector, binder, three, four }),
        .ret_layout = .u64,
    }, .none);

    try run(&store, &layouts);

    // Both variants' copies of their arm still write the local the shared
    // body returns, and no union is built.
    var binder_writes: u32 = 0;
    var walk = try body_clone.ReachableStmts.init(&store, store.getProcSpecImmediate(proc).body.get().?);
    defer walk.deinit();
    while (try walk.next()) |stmt_id| {
        const stmt = store.getCFStmtImmediate(stmt_id);
        try testing.expect(stmt.* != .assign_tag);
        if (stmt.* == .assign_ref and stmt.assign_ref.target == binder) binder_writes += 1;
    }
    try testing.expectEqual(@as(u32, 2), binder_writes);
    try testing.expectEqual(ret_binder, store.getCFStmtImmediate(shared).join.body);
}

test "tag case fusion keeps the join when a producer edge is shared with another path" {
    const testing = std.testing;
    var store = LirStore.init(testing.allocator);
    defer store.deinit();
    var layouts = try layout_mod.Store.init(testing.allocator, .u64);
    defer layouts.deinit();

    const tag_layout = try layouts.putTagUnion(&.{ .zst, .zst });
    const param = try store.addLocal(.{ .layout_idx = tag_layout });
    const disc = try store.addLocal(.{ .layout_idx = .u16 });
    const selector = try store.addLocal(.{ .layout_idx = .bool });
    const zero = try store.addLocal(.{ .layout_idx = .u64 });
    const one = try store.addLocal(.{ .layout_idx = .u64 });
    const join_id: LIR.JoinPointId = @fromBackingInt(@intCast(body_clone.firstFreshJoinPoint(&store)));
    const dead_id: LIR.JoinPointId = @fromBackingInt(@intCast(@backingInt(join_id) + 1));

    const ret_zero = try store.addCFStmt(.{ .ret = .{ .value = zero } }, .test_fixture);
    const branch_zero = try store.addCFStmt(.{ .assign_literal = .{
        .target = zero,
        .value = .{ .i64_literal = .{ .value = 0, .layout_idx = .u64 } },
        .next = ret_zero,
    } }, .test_fixture);
    const ret_one = try store.addCFStmt(.{ .ret = .{ .value = one } }, .test_fixture);
    const branch_one = try store.addCFStmt(.{ .assign_literal = .{
        .target = one,
        .value = .{ .i64_literal = .{ .value = 1, .layout_idx = .u64 } },
        .next = ret_one,
    } }, .test_fixture);
    const consume = try store.addCFStmt(.{ .switch_stmt = .{
        .cond = disc,
        .branches = try store.addCFSwitchBranches(&.{.{ .value = 0, .body = branch_zero }}),
        .default_branch = branch_one,
    } }, .test_fixture);
    const read_disc = try store.addCFStmt(.{ .assign_ref = .{
        .target = disc,
        .op = .discriminant(param),
        .next = consume,
    } }, .test_fixture);

    // One jump statement serves both the second constructor's edge and the
    // body of a join lowering declared for the same result.
    const shared_jump = try store.addCFStmt(.{ .jump = .{ .target = join_id } }, .test_fixture);
    const build_one = try store.addCFStmt(.{ .assign_tag = .{
        .target = param,
        .variant_index = 1,
        .discriminant = 1,
        .payload = null,
        .next = shared_jump,
    } }, .test_fixture);
    const dead = try store.addCFStmt(.{ .join = .{
        .id = dead_id,
        .params = try store.addLocalSpan(&.{param}),
        .body = shared_jump,
        .remainder = build_one,
    } }, .test_fixture);
    const jump_zero = try store.addCFStmt(.{ .jump = .{ .target = join_id } }, .test_fixture);
    const build_zero = try store.addCFStmt(.{ .assign_tag = .{
        .target = param,
        .variant_index = 0,
        .discriminant = 0,
        .payload = null,
        .next = jump_zero,
    } }, .test_fixture);
    const choose = try store.addCFStmt(.{ .switch_stmt = .{
        .cond = selector,
        .branches = try store.addCFSwitchBranches(&.{.{ .value = 0, .body = build_zero }}),
        .default_branch = dead,
    } }, .test_fixture);
    const body = try store.addCFStmt(.{ .join = .{
        .id = join_id,
        .params = try store.addLocalSpan(&.{param}),
        .body = read_disc,
        .remainder = choose,
    } }, .test_fixture);
    const proc = try store.addProcSpec(.{
        .name = LIR.Symbol.fromRaw(1),
        .identity = LIR.ProcIdentity.forTest(1),
        .args = try store.addLocalSpan(&.{selector}),
        .body = .some(body),
        .frame_locals = try store.addLocalSpan(&.{ param, disc, selector, zero, one }),
        .ret_layout = .u64,
    }, .none);

    try run(&store, &layouts);

    // The literal edges bypass the join, but the join itself survives for the
    // shared path, still matching the tag.
    var union_joins: u32 = 0;
    var tag_builds: u32 = 0;
    var walk = try body_clone.ReachableStmts.init(&store, store.getProcSpecImmediate(proc).body.get().?);
    defer walk.deinit();
    while (try walk.next()) |stmt_id| {
        const stmt = store.getCFStmt(stmt_id);
        if (stmt == .join and stmt.join.id == join_id) union_joins += 1;
        if (stmt == .assign_tag and stmt.assign_tag.target == param) tag_builds += 1;
    }
    try testing.expectEqual(@as(u32, 1), union_joins);
    try testing.expectEqual(@as(u32, 0), tag_builds);
}

const RepeatedFusionCost = struct {
    stats: WorkStats,
    /// Entries `store.local_ids` gained while the pass ran.
    local_id_growth: usize,
};

/// One procedure whose root switch holds `fusible_count` independent
/// fusible candidates followed by `rejected_count` joins that loop back into
/// themselves, so fusion rejects them.
fn testRepeatedFusionCost(rejected_count: usize, fusible_count: usize) TestError!RepeatedFusionCost {
    const testing = std.testing;
    var store = LirStore.init(testing.allocator);
    defer store.deinit();
    var layouts = try layout_mod.Store.init(testing.allocator, .u64);
    defer layouts.deinit();
    var graph: TestGraph = .{ .store = &store };
    defer graph.deinit();
    const selector = try graph.local(.u64);
    const result = try graph.local(.u64);
    const ret = try store.addCFStmt(.{ .ret = .{ .value = result } }, .test_fixture);
    var branches = std.ArrayList(LIR.CFSwitchBranch).empty;
    defer branches.deinit(testing.allocator);
    for (0..fusible_count) |_| {
        const fusible = try graph.candidate(selector, .{ ret, ret }, 2);
        try branches.append(testing.allocator, .{ .value = branches.items.len, .body = fusible });
    }
    for (0..rejected_count) |_| {
        const reenter = try store.addCFStmt(.{ .jump = .{ .target = @fromBackingInt(@intCast(graph.next_join)) } }, .test_fixture);
        const rejected = try graph.candidate(selector, .{ ret, reenter }, 2);
        try branches.append(testing.allocator, .{ .value = branches.items.len, .body = rejected });
    }
    const root = try store.addCFStmt(.{ .switch_stmt = .{
        .cond = selector,
        .branches = try store.addCFSwitchBranches(branches.items),
        .default_branch = ret,
    } }, .test_fixture);
    _ = try graph.proc(root);
    const local_ids_before = store.local_ids.len();
    const stats = try runWithStats(&store, &layouts);
    try testing.expectEqual(fusible_count, stats.fusions);
    return .{ .stats = stats, .local_id_growth = store.local_ids.len() - local_ids_before };
}

// repro for https://github.com/roc-lang/roc/issues/13527
// Each fusion must not re-store the procedure's whole `frame_locals` span:
// with K independent fusions in a frame of about 2K locals, the local ids
// the pass adds to the store grow linearly in K, not as K * frame size.
test "tag case fusion local id storage grows linearly with the fusion count" {
    const small = try testRepeatedFusionCost(0, 64);
    const medium = try testRepeatedFusionCost(0, 128);
    const large = try testRepeatedFusionCost(0, 256);
    // Doubling the fusions at most about doubles the stored local ids.
    try std.testing.expect(medium.local_id_growth - small.local_id_growth <= 2 * small.local_id_growth);
    try std.testing.expect(large.local_id_growth - medium.local_id_growth <= 2 * (medium.local_id_growth - small.local_id_growth));
    try std.testing.expect(large.local_id_growth <= 3 * medium.local_id_growth);
}

// repro for https://github.com/roc-lang/roc/issues/13527
// A join fusion rejects stays rejected while other, unrelated joins fuse, so
// the inventory work the rejected joins add must not be repeated once per
// fusion round.
test "tag case fusion does not re-inventory rejected joins on every fusion round" {
    const rejected_count = 32;
    const one_round = try testRepeatedFusionCost(rejected_count, 1);
    const one_round_base = try testRepeatedFusionCost(0, 1);
    const many_rounds = try testRepeatedFusionCost(rejected_count, 64);
    const many_rounds_base = try testRepeatedFusionCost(0, 64);
    const rejected_cost_once = one_round.stats.inventory_statement_visits - one_round_base.stats.inventory_statement_visits;
    const rejected_cost_many = many_rounds.stats.inventory_statement_visits - many_rounds_base.stats.inventory_statement_visits;
    // Sixty-four fusion rounds at most double the rejected joins' inventory
    // work; re-inventorying them every round multiplies it by about 64.
    try std.testing.expect(rejected_cost_many <= 2 * rejected_cost_once);
}

/// Statements every walk of one fusion fixed point visits, as `stats`
/// counts them.
fn totalStatementVisits(stats: WorkStats) usize {
    return stats.discovery_statement_visits + stats.inventory_statement_visits + stats.definition_statement_visits + stats.graph_statement_visits;
}

/// One procedure whose root switch holds `count` independent fusible
/// candidates, each consumer inside a continuation join that its arms jump
/// to, so every fusion hoists a wrapper.
fn testWrappedFusionWork(count: usize) TestError!WorkStats {
    const testing = std.testing;
    var store = LirStore.init(testing.allocator);
    defer store.deinit();
    var layouts = try layout_mod.Store.init(testing.allocator, .u64);
    defer layouts.deinit();
    var graph: TestGraph = .{ .store = &store };
    defer graph.deinit();
    const selector = try graph.local(.u64);
    const result = try graph.local(.u64);
    const ret = try store.addCFStmt(.{ .ret = .{ .value = result } }, .test_fixture);
    var branches = std.ArrayList(LIR.CFSwitchBranch).empty;
    defer branches.deinit(testing.allocator);
    for (0..count) |_| {
        const param = try graph.local(.bool);
        const cont_id = graph.freshJoin();
        const leave = try store.addCFStmt(.{ .jump = .{ .target = cont_id } }, .test_fixture);
        const id = graph.freshJoin();
        var producers: [2]LIR.CFSwitchBranch = undefined;
        for (&producers, 0..) |*producer, index| {
            const jump = try store.addCFStmt(.{ .jump = .{ .target = id } }, .test_fixture);
            producer.* = .{ .value = index, .body = try graph.tag(param, @intCast(index), jump) };
        }
        const choose = try store.addCFStmt(.{ .switch_stmt = .{
            .cond = selector,
            .branches = try store.addCFSwitchBranches(&producers),
            .default_branch = producers[0].body,
        } }, .test_fixture);
        const wrapper = try store.addCFStmt(.{ .join = .{
            .id = cont_id,
            .params = .empty(),
            .body = ret,
            .remainder = try graph.consumer(param, .{ leave, leave }),
        } }, .test_fixture);
        const candidate = try store.addCFStmt(.{ .join = .{
            .id = id,
            .params = try store.addLocalSpan(&.{param}),
            .body = wrapper,
            .remainder = choose,
        } }, .test_fixture);
        try branches.append(testing.allocator, .{ .value = branches.items.len, .body = candidate });
    }
    const root = try store.addCFStmt(.{ .switch_stmt = .{
        .cond = selector,
        .branches = try store.addCFSwitchBranches(branches.items),
        .default_branch = ret,
    } }, .test_fixture);
    _ = try graph.proc(root);
    const stats = try runWithStats(&store, &layouts);
    try testing.expectEqual(count, stats.fusions);
    return stats;
}

test "tag case fusion work per fusion does not grow with the procedure" {
    const small = totalStatementVisits(try testWrappedFusionWork(64));
    const medium = totalStatementVisits(try testWrappedFusionWork(128));
    const large = totalStatementVisits(try testWrappedFusionWork(256));
    // Doubling the fusions, and with them the procedure, at most about
    // doubles the work; a walk of the whole procedure for every fusion
    // quadruples it.
    try std.testing.expect(medium * 2 <= small * 5);
    try std.testing.expect(large * 2 <= medium * 5);
}

/// How an edge beside a literal edge obtains the union it passes.
const OpaqueEdge = enum {
    /// Read from static data into the join's parameter.
    constant,
    /// Read from static data into a local the edge moves into the parameter.
    moved_constant,
    /// Received by the procedure.
    computed,
    /// Received by the procedure, in a union that can hold refcounted data.
    computed_counted,
};

/// What fusion leaves of a join: how often it is declared, how many edges
/// still build the union, and how many jumps still enter it.
const OpaqueEdgeShape = struct { union_joins: u32, tag_builds: u32, jumps_to_union_join: u32, matches: u32 };

/// Fuse a join that one literal edge and one `opaque_edge` enter.
fn fuseBesideOpaqueEdge(opaque_edge: OpaqueEdge) Allocator.Error!OpaqueEdgeShape {
    const testing = std.testing;
    var store = LirStore.init(testing.allocator);
    defer store.deinit();
    var layouts = try layout_mod.Store.init(testing.allocator, .u64);
    defer layouts.deinit();

    const tag_layout = try layouts.putTagUnion(&.{ .zst, if (opaque_edge == .computed_counted) .str else .zst });
    const param = try store.addLocal(.{ .layout_idx = tag_layout });
    const disc = try store.addLocal(.{ .layout_idx = .u16 });
    const selector = try store.addLocal(.{ .layout_idx = .bool });
    const received = try store.addLocal(.{ .layout_idx = tag_layout });
    const staged = try store.addLocal(.{ .layout_idx = tag_layout });
    const zero = try store.addLocal(.{ .layout_idx = .u64 });
    const one = try store.addLocal(.{ .layout_idx = .u64 });
    const join_id: LIR.JoinPointId = @fromBackingInt(@intCast(body_clone.firstFreshJoinPoint(&store)));

    const ret_zero = try store.addCFStmt(.{ .ret = .{ .value = zero } }, .test_fixture);
    const branch_zero = try store.addCFStmt(.{ .assign_literal = .{
        .target = zero,
        .value = .{ .i64_literal = .{ .value = 0, .layout_idx = .u64 } },
        .next = ret_zero,
    } }, .test_fixture);
    const ret_one = try store.addCFStmt(.{ .ret = .{ .value = one } }, .test_fixture);
    const branch_one = try store.addCFStmt(.{ .assign_literal = .{
        .target = one,
        .value = .{ .i64_literal = .{ .value = 1, .layout_idx = .u64 } },
        .next = ret_one,
    } }, .test_fixture);
    const consume = try store.addCFStmt(.{ .switch_stmt = .{
        .cond = disc,
        .branches = try store.addCFSwitchBranches(&.{.{ .value = 0, .body = branch_zero }}),
        .default_branch = branch_one,
    } }, .test_fixture);
    const read_disc = try store.addCFStmt(.{ .assign_ref = .{
        .target = disc,
        .op = .discriminant(param),
        .next = consume,
    } }, .test_fixture);

    const jump_zero = try store.addCFStmt(.{ .jump = .{ .target = join_id } }, .test_fixture);
    const build_zero = try store.addCFStmt(.{ .assign_tag = .{
        .target = param,
        .variant_index = 0,
        .discriminant = 0,
        .payload = null,
        .next = jump_zero,
    } }, .test_fixture);
    const jump_opaque = try store.addCFStmt(.{ .jump = .{ .target = join_id } }, .test_fixture);
    // Fusion reads only that an edge reads static data, never which datum,
    // and nothing here evaluates the read.
    const datum: LIR.StaticDataLiteral = .{ .id = undefined };
    const pass_received = switch (opaque_edge) {
        .constant => try store.addCFStmt(.{ .assign_literal = .{
            .target = param,
            .value = .{ .static_data = datum },
            .next = jump_opaque,
        } }, .test_fixture),
        .moved_constant => try store.addCFStmt(.{ .assign_literal = .{
            .target = staged,
            .value = .{ .static_data = datum },
            .next = try store.addCFStmt(.{ .set_local = .{
                .target = param,
                .value = staged,
                .mode = .initialize_join_param,
                .next = jump_opaque,
            } }, .test_fixture),
        } }, .test_fixture),
        .computed, .computed_counted => try store.addCFStmt(.{ .assign_ref = .{
            .target = param,
            .op = .local(received),
            .next = jump_opaque,
        } }, .test_fixture),
    };
    const choose = try store.addCFStmt(.{ .switch_stmt = .{
        .cond = selector,
        .branches = try store.addCFSwitchBranches(&.{.{ .value = 0, .body = build_zero }}),
        .default_branch = pass_received,
    } }, .test_fixture);
    const body = try store.addCFStmt(.{ .join = .{
        .id = join_id,
        .params = try store.addLocalSpan(&.{param}),
        .body = read_disc,
        .remainder = choose,
    } }, .test_fixture);
    const proc = try store.addProcSpec(.{
        .name = LIR.Symbol.fromRaw(1),
        .identity = LIR.ProcIdentity.forTest(1),
        .args = try store.addLocalSpan(&.{ selector, received }),
        .body = .some(body),
        .frame_locals = try store.addLocalSpan(&.{ param, disc, selector, received, staged, zero, one }),
        .ret_layout = .u64,
    }, .none);

    try run(&store, &layouts);

    var shape: OpaqueEdgeShape = .{ .union_joins = 0, .tag_builds = 0, .jumps_to_union_join = 0, .matches = 0 };
    var walk = try body_clone.ReachableStmts.init(&store, store.getProcSpecImmediate(proc).body.get().?);
    defer walk.deinit();
    while (try walk.next()) |stmt_id| {
        const stmt = store.getCFStmt(stmt_id);
        if (stmt == .join and stmt.join.id == join_id) shape.union_joins += 1;
        if (stmt == .assign_tag and stmt.assign_tag.target == param) shape.tag_builds += 1;
        if (stmt == .jump and stmt.jump.target == join_id) shape.jumps_to_union_join += 1;
        if (stmt == .assign_ref and stmt.assign_ref.op.kind == .discriminant) shape.matches += 1;
    }
    return shape;
}

test "tag case fusion redirects a literal edge around a join that a constant edge also enters" {
    // The literal edge bypasses the join, and the edge reading static data,
    // left as the only one, matches the union it passes itself.
    try std.testing.expectEqual(
        OpaqueEdgeShape{ .union_joins = 0, .tag_builds = 0, .jumps_to_union_join = 0, .matches = 1 },
        try fuseBesideOpaqueEdge(.constant),
    );
    try std.testing.expectEqual(
        OpaqueEdgeShape{ .union_joins = 0, .tag_builds = 0, .jumps_to_union_join = 0, .matches = 1 },
        try fuseBesideOpaqueEdge(.moved_constant),
    );
}

test "tag case fusion keeps a join of payload-free unions that an edge carrying a computed union enters" {
    try std.testing.expectEqual(
        OpaqueEdgeShape{ .union_joins = 1, .tag_builds = 1, .jumps_to_union_join = 2, .matches = 1 },
        try fuseBesideOpaqueEdge(.computed),
    );
}

test "tag case fusion redirects a literal edge around a computed edge where the union can hold refcounted data" {
    try std.testing.expectEqual(
        OpaqueEdgeShape{ .union_joins = 0, .tag_builds = 0, .jumps_to_union_join = 0, .matches = 1 },
        try fuseBesideOpaqueEdge(.computed_counted),
    );
}

const TestProgram = @import("test_program.zig");

/// What stands between a join of a tag and the match on it in `matchAfterWork`,
/// and what its arms do.
const WorkBeforeMatch = enum {
    /// An operation, and one arm reads a list the other does not.
    operation,
    /// As `operation`, with another name for the tag that the match is on.
    renamed,
    /// As `operation`, inside the declaration of a join both arms jump to.
    shared_end,
    /// Both arms read the same list.
    same_reads,
    /// One arm jumps back to a join that holds the operation.
    repeated,
    /// As `shared_end`, after a join whose parameter only the join both arms
    /// jump to reads.
    read_at_end,
    /// As `operation`, and the join both arms jump to reads the tag.
    tag_read_at_end,
};

/// `t = if cond Has(x) else None`, then an operation, then
/// `match t { Has(h) => h, None => y }`. Returns how many matches and how many
/// copies of the operation fusion leaves. Where a join takes a parameter, no
/// other join does, and only its own body reads it.
fn matchAfterWork(work: WorkBeforeMatch) TestProgram.Error!struct { matches: usize, operations: usize } {
    var program = try TestProgram.init();
    defer program.deinit();
    const tag_layout = try program.result(program.list);
    const x = try program.local(program.list);
    const y = try program.local(program.list);
    const cond = try program.local(.u64);
    const t = try program.local(tag_layout);
    const name = try program.local(tag_layout);
    const held = try program.local(program.list);
    const end = try program.local(program.list);
    const length = try program.local(.u64);

    const matched = if (work == .renamed) name else t;
    const has = switch (work) {
        .operation, .renamed, .repeated => try program.payload(held, matched, try program.ret(held)),
        .shared_end, .read_at_end, .tag_read_at_end => try program.payload(held, matched, try program.set(end, held, try program.jump(2))),
        .same_reads => try program.ret(y),
    };
    const none = switch (work) {
        .operation, .renamed, .same_reads => try program.ret(y),
        .shared_end, .read_at_end, .tag_read_at_end => try program.set(end, y, try program.jump(2)),
        .repeated => try program.jump(1),
    };
    const match = try program.match(matched, has, none);
    const operation = try program.lowLevel(length, .list_len, &.{y}, if (work == .renamed) try program.alias(name, t, match) else match);
    const chosen = try program.local(.u64);
    const one = try program.local(.u64);
    const total = try program.local(.u64);
    const other_held = try program.local(program.list);
    const body = switch (work) {
        .operation, .renamed, .same_reads => operation,
        .shared_end => try program.join(2, &.{end}, try program.ret(end), operation),
        .repeated => try program.join(1, &.{}, operation, try program.jump(1)),
        .read_at_end => try program.join(
            2,
            &.{end},
            try program.lowLevel(total, .num_int_add_wrap, &.{ chosen, chosen }, try program.ret(end)),
            try program.join(3, &.{chosen}, operation, try program.lowLevel(one, .list_len, &.{y}, try program.branch(
                cond,
                try program.set(chosen, one, try program.jump(3)),
                try program.set(chosen, cond, try program.jump(3)),
            ))),
        ),
        .tag_read_at_end => try program.join(2, &.{end}, try program.match(
            t,
            try program.payload(other_held, t, try program.ret(other_held)),
            try program.ret(end),
        ), operation),
    };
    const entered = try program.branch(cond, try program.tag(t, x, try program.jump(0)), try program.tag(t, null, try program.jump(0)));
    const proc = try program.proc(&.{ x, y, cond }, try program.join(0, &.{t}, body, entered), program.list);
    try run(&program.store, &program.layouts);

    var matches: usize = 0;
    var walk = try body_clone.ReachableStmts.initWithAllocator(&program.store, program.bodyOf(proc), std.testing.allocator);
    defer walk.deinit();
    var reads = try body_clone.countReachableReadsWithAllocator(&program.store, program.bodyOf(proc), std.testing.allocator);
    defer reads.deinit();
    var params = collections.DenseMap(LIR.LocalId, void).init(std.testing.allocator);
    defer params.deinit();
    while (try walk.next()) |stmt_id| {
        const stmt = program.store.getCFStmtImmediate(stmt_id);
        matches += @intFromBool(stmt.* == .assign_ref and stmt.assign_ref.op.kind == .discriminant);
        if (stmt.* != .join) continue;
        var body_reads = try body_clone.countReachableReadsWithAllocator(&program.store, stmt.join.body, std.testing.allocator);
        defer body_reads.deinit();
        const declared = program.store.getLocalSpan(stmt.join.params);
        for (0..declared.len) |index| {
            const param = GuardedList.at(declared, index);
            try std.testing.expect(!(try params.getOrPut(param)).found_existing);
            try std.testing.expectEqual(reads.get(param), body_reads.get(param));
        }
    }
    return .{ .matches = matches, .operations = try program.count(proc, .assign_low_level) };
}

test "tag case fusion takes a match ahead of the work in front of it where one arm frees a list" {
    for ([_]WorkBeforeMatch{ .operation, .renamed, .shared_end }) |work| {
        const left = try matchAfterWork(work);
        try std.testing.expectEqual(0, left.matches);
        try std.testing.expectEqual(2, left.operations);
    }
}

test "tag case fusion gives each arm's copy of a join its own parameter where the join both arms go on to reads it" {
    const left = try matchAfterWork(.read_at_end);
    try std.testing.expectEqual(0, left.matches);
    // The operation and the length before the branch, in front of each arm,
    // and what the join at the end adds.
    try std.testing.expectEqual(5, left.operations);
}

test "tag case fusion keeps a tag that the join both arms go on to reads" {
    const left = try matchAfterWork(.tag_read_at_end);
    try std.testing.expectEqual(2, left.matches);
    try std.testing.expectEqual(1, left.operations);
}

test "tag case fusion leaves a match behind work that both arms need the same lists after, or that an arm repeats" {
    for ([_]WorkBeforeMatch{ .same_reads, .repeated }) |work| {
        const left = try matchAfterWork(work);
        try std.testing.expectEqual(1, left.matches);
        try std.testing.expectEqual(1, left.operations);
    }
}

test "tag case fusion keeps a tag built under another name that the join both arms go on to reads" {
    for ([_]bool{ false, true }) |read_at_end| {
        var program = try TestProgram.init();
        defer program.deinit();
        const tag_layout = try program.result(program.list);
        const x = try program.local(program.list);
        const y = try program.local(program.list);
        const cond = try program.local(.u64);
        const t = try program.local(tag_layout);
        const some = try program.local(tag_layout);
        const none = try program.local(tag_layout);
        const held = try program.local(program.list);
        const other_held = try program.local(program.list);
        const end = try program.local(program.list);

        // `t = if cond Has(x) else None`, `end = match t { Has(h) => h, None => y }`,
        // and then the end, which may match `t` once more.
        const match = try program.match(
            t,
            try program.payload(held, t, try program.set(end, held, try program.jump(2))),
            try program.set(end, y, try program.jump(2)),
        );
        const at_end = if (read_at_end) try program.match(
            t,
            try program.payload(other_held, t, try program.ret(other_held)),
            try program.ret(end),
        ) else try program.ret(end);
        const entered = try program.branch(
            cond,
            try program.tag(some, x, try program.set(t, some, try program.jump(0))),
            try program.tag(none, null, try program.set(t, none, try program.jump(0))),
        );
        const body = try program.join(2, &.{end}, at_end, match);
        const proc = try program.proc(&.{ x, y, cond }, try program.join(0, &.{t}, body, entered), program.list);
        try run(&program.store, &program.layouts);

        const joins: usize = if (read_at_end) 1 else 0;
        var union_joins: usize = 0;
        var walk = try body_clone.ReachableStmts.initWithAllocator(&program.store, program.bodyOf(proc), std.testing.allocator);
        defer walk.deinit();
        while (try walk.next()) |stmt_id| {
            const stmt = program.store.getCFStmtImmediate(stmt_id);
            if (stmt.* != .join) continue;
            const params = program.store.getLocalSpan(stmt.join.params);
            union_joins += @intFromBool(params.len == 1 and GuardedList.at(params, 0) == t);
        }
        try std.testing.expectEqual(joins, union_joins);
    }
}
