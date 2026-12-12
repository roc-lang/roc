//! Fuse a tag-valued join directly into its discriminant consumer.
//!
//! A value producer lowered in continuation-passing style commonly ends in
//! several `assign_tag; jump join` edges, while the join body immediately
//! reads the discriminant and switches. Materializing the union is unnecessary:
//! each producer edge already proves its exact variant. This pass replaces the
//! one union-valued join with one continuation per produced variant and passes
//! only that variant's payload. No branch is predicted or deleted; the same
//! producer control-flow edge selects the same consumer arm explicitly.

const std = @import("std");
const base = @import("base");
const builtin = @import("builtin");
const core = @import("lir_core");
const collections = @import("collections");
const layout_mod = @import("layout");
const body_clone = @import("body_clone.zig");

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

fn variantKey(variant_index: u32, discriminant: u32) u64 {
    return (@as(u64, variant_index) << 32) | discriminant;
}

/// First-producer order is retained even though identity lookup is indexed.
const Variants = struct {
    indices: std.AutoHashMap(u64, usize),
    builds: std.ArrayList(BuildSite) = .empty,
    targets: std.ArrayList(LIR.CFStmtId) = .empty,

    fn init(allocator: Allocator) Variants {
        return .{ .indices = std.AutoHashMap(u64, usize).init(allocator) };
    }

    fn deinit(self: *Variants) void {
        self.builds.deinit(self.indices.allocator);
        self.targets.deinit(self.indices.allocator);
        self.indices.deinit();
    }

    fn add(self: *Variants, build: BuildSite, stats: *WorkStats) ResourceError!bool {
        stats.variant_lookups += 1;
        const entry = try self.indices.getOrPut(variantKey(build.variant_index, build.discriminant));
        if (entry.found_existing) {
            return (self.builds.items[entry.value_ptr.*].payload == .none) == (build.payload == .none);
        }
        entry.value_ptr.* = self.builds.items.len;
        try self.builds.append(self.indices.allocator, build);
        return true;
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
        for (self.builds.items) |build| {
            stats.variant_lookups += 1;
            try self.targets.append(self.indices.allocator, targets.get(build.discriminant) orelse switch_stmt.default_branch);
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

    fn deinit(self: *Candidate, allocator: Allocator) void {
        self.builds.deinit(allocator);
        self.variants.deinit();
        self.branch_facts.deinit();
        self.union_locals.deinit(allocator);
        self.wrappers.deinit(allocator);
    }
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
    // An iteration's scratch is as large as the procedure and no fact survives
    // its rewrite, so each iteration gives it back. Otherwise scratch grows with
    // the procedure's size times its number of fusions. `join_params` keeps
    // accumulating across iterations, and `analysis` keeps its pools for reuse,
    // so both stay on the allocators their owners gave them.
    var iteration = collections.SingleThreadArena.init(allocator);
    defer iteration.deinit();
    while (true) : (_ = iteration.reset(.retain_capacity)) {
        const iteration_allocator = iteration.allocator();
        var candidate = (try findCandidate(store, layouts, proc, stats, iteration_allocator, analysis)) orelse return;
        defer candidate.deinit(iteration_allocator);
        if (!indexed) {
            try join_params.indexReachable(store, body);
            indexed = true;
        }
        if (candidate.shared_wrappers) {
            try cloneSharedConsumer(store, layouts, join_params, &candidate, iteration_allocator);
            // Cloning changes binder and statement identities. Discover the
            // fusion plan from that committed graph, never reuse old facts.
            continue;
        }
        const fused_id = store.getCFStmtImmediate(candidate.join_stmt).join.id;
        try applyCandidate(store, layouts, join_params, &candidate, stats, iteration_allocator);
        stats.fusions += 1;
        try debugCheckJumpScopes(store, proc, fused_id, iteration_allocator);
    }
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

fn findCandidate(
    store: *LirStore,
    layouts: *const layout_mod.Store,
    proc: LIR.LirProcSpecId,
    stats: *WorkStats,
    allocator: Allocator,
    analysis: *body_clone.AnalysisScratch,
) ResourceError!?Candidate {
    const body = rewritableProcBody(store, proc) orelse return null;
    stats.discovery_walks += 1;
    // A join is fused only when literal tag writes to its parameter produce
    // it, so a parameter no reachable statement writes a tag to is decided
    // before its regions are inventoried.
    var tag_targets = collections.DenseMap(LIR.LocalId, void).init(allocator);
    defer tag_targets.deinit();
    {
        var targets_walk = try body_clone.ReachableStmts.initWithScratch(store, body, analysis);
        defer targets_walk.deinit();
        while (try targets_walk.next()) |stmt_id| {
            const stmt = store.getCFStmtImmediate(stmt_id);
            if (stmt.* == .assign_tag) try tag_targets.put(stmt.assign_tag.target, {});
        }
    }
    // Every candidate join's inventory reuses one predecessor map and
    // successor buffer.
    var predecessors = collections.DenseMap(LIR.CFStmtId, u32).init(allocator);
    defer predecessors.deinit();
    var successors = std.ArrayList(LIR.CFStmtId).empty;
    defer successors.deinit(allocator);
    var walk = try body_clone.ReachableStmts.initWithScratch(store, body, analysis);
    defer walk.deinit();
    while (try walk.next()) |join_stmt| {
        stats.discovery_statement_visits += 1;
        const node = store.getCFStmtImmediate(join_stmt);
        if (node.* != .join) continue;
        const join = node.join;
        const params = store.getLocalSpan(join.params);
        if (params.len != 1 or !store.stmtRowOrDefault(join.extra).maybe_uninitialized_params.isEmpty()) continue;
        if (store.getLocalSpan(store.stmtRowOrDefault(join.extra).retained).len != 0) continue;
        const param = GuardedList.at(params, 0);
        const param_layout = layouts.getLayout(store.getLocal(param).layout_idx);
        if (param_layout.tag != .tag_union) continue;
        if (!tag_targets.contains(param)) continue;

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
        const switch_stmt = if (match_node.* == .assign_ref and match_node.assign_ref.op.kind == .discriminant) blk: {
            const discriminant = match_node.assign_ref;
            if (discriminant.op.source != matched_value) continue;
            const switch_node = store.getCFStmtImmediate(discriminant.next);
            if (switch_node.* != .switch_stmt or switch_node.switch_stmt.cond != discriminant.target) continue;
            break :blk discriminant.next;
        } else if (match_node.* == .switch_stmt and match_node.switch_stmt.cond == matched_value)
            match_stmt
        else
            continue;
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
        //
        // The join's body is the wrapper bodies and the match region. Fusion
        // hoists the wrappers unchanged, so they must neither re-enter the
        // join nor read anything the match defines or reads from the union;
        // every remaining use is then inside the match region.
        const discriminant_local: ?LIR.LocalId = if (match_node.* == .assign_ref) match_node.assign_ref.target else null;
        if (try wrappersUseMatch(store, wrappers.items, join.id, union_locals.items, discriminant_local, stats, analysis)) {
            union_locals.deinit(allocator);
            continue;
        }
        var body_facts = try RegionFacts.init(store, match_start, stats, allocator, analysis);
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
        var jump_count: usize = 0;
        predecessors.clearRetainingCapacity();
        successors.clearRetainingCapacity();
        var remainder_walk = try body_clone.ReachableStmts.initWithScratch(store, join.remainder, analysis);
        defer remainder_walk.deinit();
        stats.inventory_walks += 1;
        while (try remainder_walk.next()) |stmt_id| {
            stats.inventory_statement_visits += 1;
            successors.clearRetainingCapacity();
            try body_clone.appendSuccessors(store, &successors, stmt_id, allocator);
            for (successors.items) |next| try predecessors.put(next, (predecessors.get(next) orelse 0) + 1);
            const stmt = store.getCFStmtImmediate(stmt_id);
            if (stmt.* == .jump and stmt.jump.target == join.id) jump_count += 1;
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
            if (!try variants.add(build, stats)) consistent_payloads = false;
            // Every producer's payload must be checked, including duplicates
            // of a variant whose consumer only needs to be analyzed once.
            const payload_layout = variantPayloadLayout(store, layouts, param, build.variant_index);
            if (payload_layout) |expected| {
                if (build.payload.get()) |payload| {
                    if (store.getLocal(payload).layout_idx != expected) consistent_payloads = false;
                }
            } else consistent_payloads = false;
        }
        if (builds.items.len == 0 or builds.items.len != jump_count) {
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
        const known_edges_cover = classifyJoinTagUses(store, layouts, &body_facts, matched_value, match_stmt, &variants, stats) orelse {
            builds.deinit(allocator);
            union_locals.deinit(allocator);
            continue;
        };
        const complete = known_edges_cover and !shared_edge;
        const shared_wrappers = try hasExternalWrapperEntry(store, body, join_stmt, join.body, wrappers.items, stats, allocator);
        keep_wrappers = true;
        keep_variants = true;
        keep_branch_facts = true;
        return .{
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
        };
    }
    return null;
}

/// Whether a wrapper join declared ahead of the match jumps back into the
/// union join or reads a local the match owns: one naming the union or the
/// discriminant read from it. Fusion hoists wrapper bodies unchanged, and a
/// fused edge reaches them through a copied arm without ever defining those
/// locals, so only the match region may project, release or read them.
fn wrappersUseMatch(
    store: *LirStore,
    wrappers: []const LIR.CFStmtId,
    join_id: LIR.JoinPointId,
    union_locals: []const LIR.LocalId,
    discriminant_local: ?LIR.LocalId,
    stats: *WorkStats,
    analysis: *body_clone.AnalysisScratch,
) ResourceError!bool {
    const MatchRead = struct {
        union_locals: []const LIR.LocalId,
        discriminant_local: ?LIR.LocalId,
        found: bool = false,

        fn note(self: *@This(), local: LIR.LocalId) void {
            if (namesLocal(self.union_locals, local) or self.discriminant_local == local) self.found = true;
        }
    };
    var read: MatchRead = .{ .union_locals = union_locals, .discriminant_local = discriminant_local };
    for (wrappers) |wrapper| {
        var walk = try body_clone.ReachableStmts.initWithScratch(store, store.getCFStmtImmediate(wrapper).join.body, analysis);
        defer walk.deinit();
        stats.inventory_walks += 1;
        while (try walk.next()) |stmt_id| {
            stats.inventory_statement_visits += 1;
            const stmt = store.getCFStmt(stmt_id);
            if (stmt == .jump and stmt.jump.target == join_id) return true;
            body_clone.forEachStmtRead(store, stmt, &read, MatchRead.note);
            if (read.found) return true;
        }
    }
    return false;
}

fn hasExternalWrapperEntry(
    store: *LirStore,
    proc_body: LIR.CFStmtId,
    owner: LIR.CFStmtId,
    consumer: LIR.CFStmtId,
    wrappers: []const LIR.CFStmtId,
    stats: *WorkStats,
    allocator: Allocator,
) ResourceError!bool {
    if (wrappers.len == 0) return false;
    var inside = collections.DenseMap(LIR.CFStmtId, void).init(allocator);
    defer inside.deinit();
    var consumer_walk = try body_clone.ReachableStmts.initWithAllocator(store, consumer, allocator);
    defer consumer_walk.deinit();
    stats.inventory_walks += 1;
    while (try consumer_walk.next()) |stmt| {
        stats.inventory_statement_visits += 1;
        try inside.put(stmt, {});
    }
    var walk = try body_clone.ReachableStmts.initWithAllocator(store, proc_body, allocator);
    defer walk.deinit();
    var successors = std.ArrayList(LIR.CFStmtId).empty;
    defer successors.deinit(allocator);
    stats.inventory_walks += 1;
    while (try walk.next()) |stmt| {
        stats.inventory_statement_visits += 1;
        if (stmt == owner or inside.contains(stmt)) continue;
        successors.clearRetainingCapacity();
        try body_clone.appendSuccessors(store, &successors, stmt, allocator);
        for (successors.items) |next| {
            for (wrappers) |wrapper| if (next == wrapper) return true;
        }
    }
    return false;
}

const ConsumerRewriter = struct {
    pub fn cloneRet(_: *ConsumerRewriter, cloner: anytype, value: LIR.LocalId, origin: LIR.StmtOrigin) ResourceError!LIR.CFStmtId {
        return cloner.store.addCFStmt(.{ .ret = .{ .value = try cloner.mapLocal(value) } }, origin);
    }
};

fn cloneSharedConsumer(
    store: *LirStore,
    layouts: *const layout_mod.Store,
    join_params: *body_clone.JoinParamIndex,
    candidate: *const Candidate,
    allocator: Allocator,
) ResourceError!void {
    const body = store.getCFStmtImmediate(candidate.join_stmt).join.body;
    var defs = try body_clone.collectReachableDefinitionsWithAllocator(store, body, allocator);
    defer defs.deinit();
    var outside = try OutsideReads.init(store, candidate.proc, join_params, allocator);
    defer outside.deinit();
    var body_reads = try body_clone.countReachableReadsWithAllocator(store, body, allocator);
    defer body_reads.deinit();
    var cloner = try body_clone.BodyCloner(ConsumerRewriter).initWithFreshDeclaredJoinsAndAllocator(store, .{}, body, join_params, allocator);
    defer cloner.deinit();
    const frame = store.getLocalSpan(store.getProcSpecImmediate(candidate.proc).frame_locals);
    for (0..frame.len) |index| {
        const local = GuardedList.at(frame, index);
        if (defs.get(local) == 0 or outside.keepsBinder(&body_reads, local)) try cloner.local_map.put(local, local);
    }
    const cloned = try cloner.cloneStmt(body);
    var locals = std.ArrayList(LIR.LocalId).empty;
    defer locals.deinit(allocator);
    const old_frame = store.getLocalSpan(store.getProcSpecImmediate(candidate.proc).frame_locals);
    for (0..old_frame.len) |index| try locals.append(allocator, GuardedList.at(old_frame, index));
    try locals.appendSlice(allocator, cloner.new_locals.items);
    const frame_locals = try store.addLocalSpan(locals.items);
    store.getCFStmtPtr(candidate.join_stmt).join.body = cloned;
    const proc = store.getProcSpecPtr(candidate.proc);
    proc.frame_locals = frame_locals;
    if (store.procNeedsStackProbe(layouts, proc.*)) proc.stack_probe = .required;
}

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
    proc_reads: body_clone.ReadCounts,
    params: collections.DenseMap(LIR.LocalId, void),

    fn init(store: *LirStore, proc: LIR.LirProcSpecId, join_params: *body_clone.JoinParamIndex, allocator: Allocator) ResourceError!OutsideReads {
        var proc_reads = try body_clone.countReachableReadsWithAllocator(store, rewritableProcBody(store, proc).?, allocator);
        errdefer proc_reads.deinit();
        var params = collections.DenseMap(LIR.LocalId, void).init(allocator);
        errdefer params.deinit();
        var spans = join_params.params.valueIterator();
        while (spans.next()) |span| {
            const locals = store.getLocalSpan(span.*);
            for (0..locals.len) |index| try params.put(GuardedList.at(locals, index), {});
        }
        return .{ .proc_reads = proc_reads, .params = params };
    }

    fn deinit(self: *OutsideReads) void {
        self.params.deinit();
        self.proc_reads.deinit();
    }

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
        if (self.params.contains(local)) return false;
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
    for (variants.builds.items, variants.targets.items) |build, branch| {
        const payload_layout = variantPayloadLayout(store, layouts, layout_param, build.variant_index) orelse return false;
        if (build.payload.get()) |payload| {
            if (store.getLocal(payload).layout_idx != payload_layout) return false;
        }
        const facts = try cache.get(store, branch, stats);

        var allowed: u32 = 0;
        for (facts.projections.items) |stmt_id| {
            const stmt = store.getCFStmtImmediate(stmt_id);
            if (stmt.* != .assign_ref) continue;
            const op = stmt.assign_ref.op;
            if (op.kind == .tag_payload_struct) {
                const payload = op;
                if (payload.source == matched_value and
                    payload.variant_index == build.variant_index and
                    payload.tag_discriminant == build.discriminant)
                {
                    allowed += 1;
                }
            } else if (op.kind == .tag_payload) {
                const payload = op;
                if (payload.source == matched_value and
                    payload.variant_index == build.variant_index and
                    payload.tag_discriminant == build.discriminant)
                {
                    if (layouts.getLayout(payload_layout).tag != .struct_ and payload.index != 0) return false;
                    allowed += 1;
                }
            }
        }
        if (build.payload == .none and allowed != 0) return false;
        if (facts.reads.get(matched_value) != allowed + facts.releases.get(matched_value)) return false;
    }
    return true;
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
    stats: *WorkStats,
    allocator: Allocator,
) ResourceError!void {
    const join = store.getCFStmtImmediate(candidate.join_stmt).join;
    var dests = std.ArrayList(VariantDest).empty;
    defer dests.deinit(allocator);
    var cloned_locals = std.ArrayList(LIR.LocalId).empty;
    defer cloned_locals.deinit(allocator);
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
    var outside = try OutsideReads.init(store, candidate.proc, join_params, allocator);
    defer outside.deinit();
    for (candidate.variants.targets.items) |branch| {
        if (plans.contains(branch)) continue;
        var plan = try ArmCopyPlan.init(store, branch, rewrite, join_params, &outside, stats, allocator);
        errdefer plan.deinit();
        try plans.put(branch, plan);
    }
    for (candidate.variants.builds.items, candidate.variants.targets.items) |build, branch| {
        const payload_layout = variantPayloadLayout(store, layouts, candidate.param, build.variant_index) orelse unreachable; // branchesUseOnlyPayloads accepted this candidate only after resolving every variant's payload layout
        const payload_param = if (build.payload != .none) try store.addLocal(.{ .layout_idx = payload_layout }) else null;
        const join_id = join_params.freshJoinPoint();
        const params = if (payload_param) |payload| try store.addLocalSpan(&.{payload}) else LIR.LocalSpan.empty();

        // Body and remainder are replaced before the declaration is reachable.
        const join_stmt = try store.addCFStmt(.{ .join = .{
            .id = join_id,
            .params = params,
            .body = join.remainder,
            .remainder = join.remainder,
        } }, fusionOrigin(store.stmtOrigin(candidate.join_stmt)));
        try join_params.record(store.getCFStmtImmediate(join_stmt).join);

        const plan = plans.getPtr(branch).?;
        var cloner = try body_clone.BodyCloner(BranchRewriter).initWithFreshDeclaredJoinsInScratch(store, .{
            .param = candidate.matched_value,
            .variant_index = build.variant_index,
            .payload = payload_param orelse candidate.param,
            .payload_layout = payload_layout,
            .layouts = layouts,
            .union_locals = candidate.union_locals.items,
            .has_payload = payload_param != null,
        }, branch, join_params, &clone_scratch);
        defer cloner.deinit();
        // Statements the rewrite leaves unchanged are shared with the
        // original arm, and copied statements define fresh locals.
        for (plan.shared.items) |stmt_id| try cloner.stmt_map.put(stmt_id, stmt_id);
        const frame = store.getLocalSpan(store.getProcSpecImmediate(candidate.proc).frame_locals);
        for (0..frame.len) |index| {
            const local = GuardedList.at(frame, index);
            if (plan.copied_defs.get(local) == 0) try cloner.local_map.put(local, local);
        }
        const body = try cloner.cloneStmt(branch);
        try cloned_locals.appendSlice(allocator, cloner.new_locals.items);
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
    // this procedure; known edges have already been redirected around it.
    var replacement = if (candidate.complete)
        join.remainder
    else blk: {
        var kept = join;
        kept.body = candidate.match_start;
        break :blk try store.addCFStmt(.{ .join = kept }, store.stmtOrigin(candidate.join_stmt));
    };
    var index = dests.items.len;
    while (index > 0) {
        index -= 1;
        const dest = dests.items[index];
        store.getCFStmtPtr(dest.join_stmt).join.remainder = replacement;
        replacement = dest.join_stmt;
    }
    if (candidate.wrappers.items.len == 0) {
        try store.replaceCFStmt(candidate.join_stmt, store.getCFStmt(replacement), store.stmtOrigin(replacement));
    } else {
        const innermost = candidate.wrappers.items[candidate.wrappers.items.len - 1];
        store.getCFStmtPtr(innermost).join.remainder = replacement;
        try store.replaceCFStmt(candidate.join_stmt, store.getCFStmt(candidate.wrappers.items[0]), store.stmtOrigin(candidate.wrappers.items[0]));
    }

    const proc = store.getProcSpecPtr(candidate.proc);
    var frame = std.ArrayList(LIR.LocalId).empty;
    defer frame.deinit(allocator);
    const old_frame = store.getLocalSpan(proc.frame_locals);
    for (0..old_frame.len) |old_index| try frame.append(allocator, GuardedList.at(old_frame, old_index));
    for (dests.items) |dest| if (dest.payload_param.get()) |payload| try frame.append(allocator, payload);
    try frame.appendSlice(allocator, cloned_locals.items);
    std.mem.sort(LIR.LocalId, frame.items, {}, body_clone.localIdLessThan);
    const unique_len = body_clone.uniqueSortedLocals(frame.items);
    proc.frame_locals = try store.addLocalSpan(frame.items[0..unique_len]);
    if (store.procNeedsStackProbe(layouts, proc.*)) proc.stack_probe = .required;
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

/// The scratch one procedure's fixed point holds when it finishes, for a body
/// of `candidate_count` independent fusions under one switch.
fn testFusionScratchCapacity(candidate_count: usize) TestError!usize {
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
    var scratch = collections.SingleThreadArena.init(testing.allocator);
    defer scratch.deinit();
    var joins = body_clone.JoinParamIndex.init(scratch.allocator());
    defer joins.deinit();
    joins.next_join_point = body_clone.firstFreshJoinPoint(&store);
    try runProc(&store, &layouts, proc, scratch.allocator(), &joins);
    return scratch.queryCapacity();
}

test "tag case fusion scratch scales with the procedure and not with its fusion count" {
    const small = try testFusionScratchCapacity(64);
    const large = try testFusionScratchCapacity(1024);
    // Sixteen times the body holds about sixteen times one iteration's scratch.
    // Scratch every iteration kept would hold about 256 times as much.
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
    var first = (try findCandidate(&store, &layouts, proc, &before, testing.allocator, &analysis)).?;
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
        var first = (try findCandidate(&store, &layouts, proc, &before, testing.allocator, &analysis)).?;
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
    var store = LirStore.init(std.testing.allocator);
    defer store.deinit();
    var layouts = try layout_mod.Store.init(std.testing.allocator, .u64);
    defer layouts.deinit();
    var graph: TestGraph = .{ .store = &store };
    defer graph.deinit();
    const payload = try graph.local(.u64);
    const param = try graph.local(try layouts.putTagUnion(&.{ .u64, .zst, .zst }));
    const jump = try store.addCFStmt(.{ .jump = .{ .target = graph.freshJoin() } }, .test_fixture);
    const build = try store.addCFStmt(.{ .assign_tag = .{
        .target = param,
        .variant_index = 1,
        .discriminant = 2,
        .payload = null,
        .next = jump,
    } }, .test_fixture);
    var variants = Variants.init(std.testing.allocator);
    defer variants.deinit();
    var stats: WorkStats = .{};
    const first: BuildSite = .{
        .stmt = build,
        .edge_jump = jump,
        .variant_index = 1,
        .discriminant = 2,
        .payload = .none,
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
    different.payload = .some(payload);
    try std.testing.expect(!try variants.add(different, &stats));
    try std.testing.expectEqual(@as(usize, 3), variants.builds.items.len);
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

const WrapperUnionUse = enum { release, projection };

// A wrapper join declared at the start of the union join's body releases or
// projects the union. Fusion hoists wrapper bodies unchanged and fused edges
// reach them without defining the union, so every read of the union that
// remains must still have a definition: a constructor or the union join's
// parameter.
fn testWrapperUnionUse(use: WrapperUnionUse) TestError!void {
    const testing = std.testing;
    var store = LirStore.init(testing.allocator);
    defer store.deinit();
    var layouts = try layout_mod.Store.init(testing.allocator, .u64);
    defer layouts.deinit();

    const tag_layout = try layouts.putTagUnion(&.{ .u64, .u64 });
    const param = try store.addLocal(.{ .layout_idx = tag_layout });
    const disc = try store.addLocal(.{ .layout_idx = .u16 });
    const selector = try store.addLocal(.{ .layout_idx = .u8 });
    const result = try store.addLocal(.{ .layout_idx = .u64 });
    const three = try store.addLocal(.{ .layout_idx = .u64 });
    const four = try store.addLocal(.{ .layout_idx = .u64 });
    const join_id: LIR.JoinPointId = @fromBackingInt(@intCast(body_clone.firstFreshJoinPoint(&store)));
    const wrapper_id: LIR.JoinPointId = @fromBackingInt(@intCast(@backingInt(join_id) + 1));

    // Both arms jump to the wrapper, whose body uses the union.
    var arms: [2]LIR.CFStmtId = undefined;
    for (&arms) |*arm| {
        arm.* = try store.addCFStmt(.{ .jump = .{ .target = wrapper_id } }, .test_fixture);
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
    const ret_result = try store.addCFStmt(.{ .ret = .{ .value = result } }, .test_fixture);
    const wrapper_body = switch (use) {
        .release => try store.addCFStmt(.{ .decref = .{
            .value = param,
            .rc = try store.addRcHelperRef(LIR.RcHelper.fromConcrete(.{ .op = .decref, .layout_idx = tag_layout })),
            .atomicity = .single_thread,
            .next = try store.addCFStmt(.{ .assign_literal = .{
                .target = result,
                .value = .{ .i64_literal = .{ .value = 0, .layout_idx = .u64 } },
                .next = ret_result,
            } }, .test_fixture),
        } }, .test_fixture),
        .projection => try store.addCFStmt(.{ .assign_ref = .{
            .target = result,
            .op = .tagPayload(param, 0, 0, 0),
            .next = ret_result,
        } }, .test_fixture),
    };
    const wrapper = try store.addCFStmt(.{ .join = .{
        .id = wrapper_id,
        .params = .empty(),
        .body = wrapper_body,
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
        .body = wrapper,
        .remainder = choose,
    } }, .test_fixture);
    const proc = try store.addProcSpec(.{
        .name = LIR.Symbol.fromRaw(1),
        .identity = LIR.ProcIdentity.forTest(1),
        .args = try store.addLocalSpan(&.{selector}),
        .body = .some(body),
        .frame_locals = try store.addLocalSpan(&.{ param, disc, selector, result, three, four }),
        .ret_layout = .u64,
    }, .none);

    try run(&store, &layouts);

    var union_defs: u32 = 0;
    var wrapper_uses: u32 = 0;
    var walk = try body_clone.ReachableStmts.init(&store, store.getProcSpecImmediate(proc).body.get().?);
    defer walk.deinit();
    while (try walk.next()) |stmt_id| {
        switch (store.getCFStmt(stmt_id)) {
            .assign_tag => |assign| if (assign.target == param) {
                union_defs += 1;
            },
            .join => |join| {
                const params = store.getLocalSpan(join.params);
                for (0..params.len) |index| {
                    if (GuardedList.at(params, index) == param) union_defs += 1;
                }
            },
            .decref => |release| if (release.value == param) {
                wrapper_uses += 1;
            },
            .assign_ref => |assign| if (assign.op.kind == .tag_payload and assign.op.source == param) {
                wrapper_uses += 1;
            },
            else => {},
        }
    }
    try testing.expectEqual(@as(u32, 1), wrapper_uses);
    try testing.expect(union_defs > 0);
}

test "tag case fusion keeps the join when a wrapper join releases the union" {
    try testWrapperUnionUse(.release);
}

test "tag case fusion keeps the join when a wrapper join projects the union" {
    try testWrapperUnionUse(.projection);
}
