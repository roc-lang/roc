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
const SingleJumpJoins = @import("single_jump_joins.zig");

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
    /// What the union join's body computes before the match, in order.
    prefix: Prefix,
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
        self.prefix.deinit(allocator);
    }
};

/// Statements between the head of a union join's body and its match, such as
/// the constructor of the other operand of a comparison. Each one only builds,
/// loads or reads a value, so a fused arm runs copies of the ones it reads
/// before its own statements, exactly where the body ran them. A copy writes
/// the same local as the original: an arm's statements can be shared between
/// variants, and one path runs one copy.
const Prefix = struct {
    stmts: std.ArrayList(LIR.CFStmtId) = .empty,
    /// How many of `stmts` run before the innermost wrapper's declaration. The
    /// others are reached from `Candidate.match_start`.
    outside_match: usize = 0,
    /// Results a wrapper's body reads. The wrappers come to enclose the
    /// producers, so these are computed before the outermost wrapper.
    hoisted: collections.DenseMap(LIR.LocalId, void),

    fn init(allocator: Allocator) Prefix {
        return .{ .hoisted = collections.DenseMap(LIR.LocalId, void).init(allocator) };
    }

    fn deinit(self: *Prefix, allocator: Allocator) void {
        self.stmts.deinit(allocator);
        self.hoisted.deinit();
    }

    /// The local a prefix statement writes, or null for a statement that
    /// cannot be part of a prefix.
    fn target(stmt: LIR.CFStmt) ?LIR.LocalId {
        return switch (stmt) {
            inline .assign_literal, .assign_ref, .assign_struct, .assign_tag => |assign| assign.target,
            .init_uninitialized,
            .assign_call,
            .assign_call_erased,
            .assign_packed_erased_fn,
            .assign_low_level,
            .assign_list,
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
            .join,
            .jump,
            .ret,
            .crash,
            => null,
        };
    }

    /// Decide what the wrappers' bodies read. Returns false when one reads a
    /// value that cannot be computed earlier: a reference-counted value would
    /// be held while the producers run, and a payload read is only valid
    /// where the body made it.
    fn placeWrapperReads(self: *Prefix, store: *LirStore, layouts: *const layout_mod.Store, wrappers: []const LIR.CFStmtId, cache: *RegionCache, stats: *WorkStats) ResourceError!bool {
        if (wrappers.len == 0 or self.outside_match == 0) return true;
        var index = self.outside_match;
        while (index > 0) {
            index -= 1;
            const stmt = store.getCFStmt(self.stmts.items[index]);
            const local = target(stmt).?;
            if (!self.hoisted.contains(local)) {
                for (wrappers) |wrapper| {
                    const facts = try cache.get(store, store.getCFStmtImmediate(wrapper).join.body, stats);
                    if (facts.reads.get(local) != 0) break;
                } else continue;
                try self.hoisted.put(local, {});
            }
            if (layouts.layoutContainsRefcounted(layouts.getLayout(store.getLocal(local).layout_idx))) return false;
            if (stmt == .assign_ref) switch (stmt.assign_ref.op.kind) {
                .local, .field, .nominal => {},
                .discriminant, .tag_payload, .tag_payload_struct, .list_reinterpret => return false,
            };
            // Its own operands are needed as early as it is.
            var operands: body_clone.ReadCounts = .{ .counts = collections.DenseMap(LIR.LocalId, u32).init(self.hoisted.allocator) };
            defer operands.deinit();
            body_clone.forEachStmtRead(store, stmt, &operands, RegionFacts.noteRead);
            if (operands.failure) |failure| return failure;
            for (self.stmts.items[0..index]) |earlier| {
                const operand = target(store.getCFStmt(earlier)).?;
                if (operands.get(operand) != 0) try self.hoisted.put(operand, {});
            }
        }
        return true;
    }

    /// Copies of the prefix's first `count` statements that `reads` needs and
    /// no hoisted copy provides, ending in `next`.
    fn before(self: *const Prefix, store: *LirStore, count: usize, reads: *const body_clone.ReadCounts, next: LIR.CFStmtId, allocator: Allocator) ResourceError!LIR.CFStmtId {
        if (count == 0) return next;
        var needed: body_clone.ReadCounts = .{ .counts = collections.DenseMap(LIR.LocalId, u32).init(allocator) };
        defer needed.deinit();
        var head = next;
        var index = count;
        while (index > 0) {
            index -= 1;
            const stmt_id = self.stmts.items[index];
            var copy = store.getCFStmt(stmt_id);
            const local = target(copy).?;
            if (self.hoisted.contains(local)) continue;
            if (reads.get(local) == 0 and needed.get(local) == 0) continue;
            body_clone.forEachStmtRead(store, copy, &needed, RegionFacts.noteRead);
            if (needed.failure) |failure| return failure;
            body_clone.setLinearNext(&copy, head);
            head = try store.addCFStmt(copy, store.stmtOrigin(stmt_id));
        }
        return head;
    }

    /// Copies of the hoisted statements, ending in `next`.
    fn hoistedBefore(self: *const Prefix, store: *LirStore, next: LIR.CFStmtId) ResourceError!LIR.CFStmtId {
        var head = next;
        var index = self.outside_match;
        while (index > 0) {
            index -= 1;
            const stmt_id = self.stmts.items[index];
            var copy = store.getCFStmt(stmt_id);
            if (!self.hoisted.contains(target(copy).?)) continue;
            body_clone.setLinearNext(&copy, head);
            head = try store.addCFStmt(copy, store.stmtOrigin(stmt_id));
        }
        return head;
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
        _ = try runProcWithStats(store, layouts, proc, store.allocator, &join_params, null, &stats, &analysis);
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
    _ = try runProcWithScratch(store, layouts, proc, scratch_allocator, join_params, null, &analysis);
}

/// Fuse, and put the body of every join that one jump enters where that jump
/// is, until neither finds more. Such a join can stand between a tag and the
/// match on it, and fusion leaves one for each variant a single edge builds.
pub fn runProcInliningJoins(
    store: *LirStore,
    layouts: *const layout_mod.Store,
    proc: LIR.LirProcSpecId,
    scratch_allocator: Allocator,
    join_params: *body_clone.JoinParamIndex,
    analysis: *body_clone.AnalysisScratch,
) ResourceError!void {
    _ = try SingleJumpJoins.runProc(store, proc, null, scratch_allocator);
    if (!try runProcWithScratch(store, layouts, proc, scratch_allocator, join_params, null, analysis)) return;
    var changed = collections.DenseMap(LIR.CFStmtId, void).init(scratch_allocator);
    defer changed.deinit();
    while (true) {
        const followers: SingleJumpJoins.Followers = .{ .changed = &changed, .join_params = join_params };
        if (!try SingleJumpJoins.runProc(store, proc, followers, scratch_allocator)) return;
        if (!try runProcWithScratch(store, layouts, proc, scratch_allocator, join_params, &changed, analysis)) return;
        changed.clearRetainingCapacity();
    }
}

/// Keep region inventories independent while reusing empty lane-owned storage.
/// With `changed`, the procedure was at its fixed point, with `join_params`
/// naming its joins, until exactly those statements changed in place. Returns
/// whether anything was rewritten.
pub fn runProcWithScratch(
    store: *LirStore,
    layouts: *const layout_mod.Store,
    proc: LIR.LirProcSpecId,
    scratch_allocator: Allocator,
    join_params: *body_clone.JoinParamIndex,
    changed: ?*const collections.DenseMap(LIR.CFStmtId, void),
    analysis: *body_clone.AnalysisScratch,
) ResourceError!bool {
    var stats: WorkStats = .{};
    return try runProcWithStats(store, layouts, proc, scratch_allocator, join_params, changed, &stats, analysis);
}

fn runProcWithStats(
    store: *LirStore,
    layouts: *const layout_mod.Store,
    proc: LIR.LirProcSpecId,
    allocator: Allocator,
    join_params: *body_clone.JoinParamIndex,
    changed: ?*const collections.DenseMap(LIR.CFStmtId, void),
    stats: *WorkStats,
    analysis: *body_clone.AnalysisScratch,
) ResourceError!bool {
    const body = rewritableProcBody(store, proc) orelse return false;
    var indexed = changed != null;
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
    var rewritten = changed;
    var rewrote_any = false;
    while (true) {
        var discovery = try Discovery.init(store, layouts, proc, body, rewritten, &graph, stats, allocator, analysis);
        defer discovery.deinit();
        mutated.clearRetainingCapacity();
        var rewrote = false;
        while (true) : (_ = iteration.reset(.retain_capacity)) {
            const iteration_allocator = iteration.allocator();
            var candidate = (try discovery.nextCandidate(iteration_allocator)) orelse break;
            defer candidate.deinit(iteration_allocator);
            if (!indexed) {
                try join_params.indexReachable(store, body);
                indexed = true;
            }
            const first_new_stmt = store.cfStmtCount();
            changes.clearRetainingCapacity();
            try changes.append(allocator, .{ .stmt = candidate.join_stmt, .old = store.getCFStmt(candidate.join_stmt) });
            if (!candidate.shared_wrappers) {
                for (candidate.wrappers.items) |wrapper| try changes.append(allocator, .{ .stmt = wrapper, .old = store.getCFStmt(wrapper) });
                for (candidate.builds.items) |build| try changes.append(allocator, .{ .stmt = build.stmt, .old = store.getCFStmt(build.stmt) });
            }
            for (changes.items) |change| try mutated.put(change.stmt, {});
            if (candidate.shared_wrappers) {
                // Cloning changes binder and statement identities. The walk
                // returns to the join and discovers its fusion plan from that
                // committed graph, never reusing old facts.
                try cloneSharedConsumer(store, join_params, &candidate, &new_locals, try graph.get(), iteration_allocator);
            } else {
                const fused_id = store.getCFStmtImmediate(candidate.join_stmt).join.id;
                try applyCandidate(store, layouts, join_params, &candidate, &new_locals, try graph.get(), stats, iteration_allocator);
                stats.fusions += 1;
                try debugCheckJumpScopes(store, proc, fused_id, iteration_allocator);
            }
            try graph.update(changes.items, iteration_allocator);
            rewrote = true;
            try discovery.rewrote(&candidate, first_new_stmt);
        }
        // A rewrite can change the verdict on a join the round had already
        // decided: one whose statements reach the rewritten ones. The next
        // round decides exactly those joins again.
        if (!rewrote) break;
        rewrote_any = true;
        rewritten = &mutated;
    }
    if (new_locals.locals.items.len == 0) return rewrote_any;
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
    return true;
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
        stats: *WorkStats,
        allocator: Allocator,
        analysis: *body_clone.AnalysisScratch,
    ) ResourceError!Discovery {
        stats.discovery_walks += 1;
        var tag_targets = collections.DenseMap(LIR.LocalId, void).init(allocator);
        errdefer tag_targets.deinit();
        var stale: ?collections.DenseMap(LIR.CFStmtId, void) = null;
        errdefer if (stale) |*joins| joins.deinit();
        if (mutated) |rewritten| {
            stale = collections.DenseMap(LIR.CFStmtId, void).init(allocator);
            try scanRewrittenProc(store, body, rewritten, &tag_targets, &stale.?, allocator);
        } else {
            var targets_walk = try body_clone.ReachableStmts.initWithScratch(store, body, analysis);
            defer targets_walk.deinit();
            while (try targets_walk.next()) |stmt_id| {
                const stmt = store.getCFStmtImmediate(stmt_id);
                if (stmt.* == .assign_tag) try tag_targets.put(stmt.assign_tag.target, {});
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
            .stale = stale,
            .first_new_stmt = store.cfStmtCount(),
            .walk = walk,
            .graph = graph,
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
    }

    /// Continue the walk after `candidate`'s join was rewritten, creating
    /// every statement from `first_new_stmt` on.
    fn rewrote(self: *Discovery, candidate: *const Candidate, first_new_stmt: usize) ResourceError!void {
        for (first_new_stmt..self.store.cfStmtCount()) |index| {
            const stmt = self.store.getCFStmtImmediate(@fromBackingInt(@intCast(index)));
            if (stmt.* == .assign_tag) try self.tag_targets.put(stmt.assign_tag.target, {});
        }
        if (self.stale) |*joins| {
            // The join's statement and the wrappers it keeps now reach new
            // statements; this round decides them again.
            try joins.put(candidate.join_stmt, {});
            for (candidate.wrappers.items) |wrapper| try joins.put(wrapper, {});
        }
        try self.walk.revisitLast(candidate.join_stmt);
    }

    /// Whether this round decides `join_stmt`.
    fn decides(self: *const Discovery, join_stmt: LIR.CFStmtId) bool {
        const stale = self.stale orelse return true;
        return stale.contains(join_stmt) or @as(usize, @backingInt(join_stmt)) >= self.first_new_stmt;
    }

    /// The next join in the walk that fusion accepts, or null when the round
    /// has decided every join.
    fn nextCandidate(self: *Discovery, allocator: Allocator) ResourceError!?Candidate {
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
            if (!tag_targets.contains(param)) continue;

            var wrappers = std.ArrayList(LIR.CFStmtId).empty;
            var keep_wrappers = false;
            defer if (!keep_wrappers) wrappers.deinit(allocator);
            var prefix = Prefix.init(allocator);
            var keep_prefix = false;
            defer if (!keep_prefix) prefix.deinit(allocator);
            var match_start = join.body;
            var matched_value = param;
            var match_stmt = match_start;
            var alias_sources = std.ArrayList(LIR.LocalId).empty;
            defer alias_sources.deinit(allocator);
            while (true) {
                const head = store.getCFStmt(match_stmt);
                if (head == .join) {
                    // A wrapper is hoisted around the producers, which run
                    // before the union the alias names exists.
                    if (matched_value != param) break;
                    try wrappers.append(allocator, match_stmt);
                    match_stmt = head.join.remainder;
                    match_start = match_stmt;
                    prefix.outside_match = prefix.stmts.items.len;
                    continue;
                }
                if (head == .assign_ref and head.assign_ref.op.source == matched_value) switch (head.assign_ref.op.kind) {
                    .local => {
                        try alias_sources.append(allocator, matched_value);
                        matched_value = head.assign_ref.target;
                        match_stmt = head.assign_ref.next;
                        continue;
                    },
                    .discriminant, .tag_payload, .tag_payload_struct, .field, .list_reinterpret, .nominal => break,
                };
                if (Prefix.target(head) == null) break;
                try prefix.stmts.append(allocator, match_stmt);
                match_stmt = body_clone.linearNext(head);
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
            // Edges that carry a constant read from static data. Whether a
            // constant is built in place or read from static data is a
            // representation choice compile-time evaluation makes, and it
            // must not decide whether the literal edges beside it fuse: such
            // an edge keeps the union join, still matching, and every literal
            // edge is redirected around it. An edge carrying a value the
            // procedure computes keeps the join as lowered.
            var constant_edges: usize = 0;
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
                if (stmt.* == .jump and stmt.jump.target == join.id) jump_count += 1;
                if (constantEdge(store, stmt.*, param, join.id)) {
                    constant_edges += 1;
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
            if (builds.items.len == 0 or builds.items.len + constant_edges != jump_count) {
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
            if (!try prefix.placeWrapperReads(store, layouts, wrappers.items, &branch_facts, stats)) {
                builds.deinit(allocator);
                union_locals.deinit(allocator);
                continue;
            }
            const complete = known_edges_cover and !shared_edge and constant_edges == 0;
            const shared_wrappers = wrappers.items.len != 0 and
                try hasExternalWrapperEntry(store, try self.graph.get(), join_stmt, join.body, wrappers.items, stats, allocator);
            keep_wrappers = true;
            keep_prefix = true;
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
                .prefix = prefix,
                .shared_wrappers = shared_wrappers,
                .match_start = match_start,
                .complete = complete,
            };
        }
        return null;
    }
};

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
            if (stmt.* == .assign_tag) try tag_targets.put(stmt.assign_tag.target, {});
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
    /// The parameters of the joins the consumer declares.
    body_params: *const body_clone.ReadCounts,

    /// A local the consumer does not define, or one whose binder the copy
    /// keeps, is the same local in the copy.
    pub fn preserveLocal(self: *ConsumerRewriter, local: LIR.LocalId) bool {
        return self.defs.get(local) == 0 or self.outside.keepsBinder(self.body_reads, self.body_params, local);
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
    var body_params: body_clone.ReadCounts = .{ .counts = collections.DenseMap(LIR.LocalId, u32).init(allocator) };
    defer body_params.deinit();
    var walk = try body_clone.ReachableStmts.initWithAllocator(store, body, allocator);
    defer walk.deinit();
    while (try walk.next()) |stmt_id| try noteDeclaredParams(store, &body_params, stmt_id);
    var cloner = try body_clone.BodyCloner(ConsumerRewriter).initWithFreshDeclaredJoinsAndAllocator(store, .{
        .defs = &defs,
        .outside = &outside,
        .body_reads = &body_reads,
        .body_params = &body_params,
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
fn constantEdge(store: *const LirStore, stmt: LIR.CFStmt, param: LIR.LocalId, join_id: LIR.JoinPointId) bool {
    if (stmt != .assign_literal or stmt.assign_literal.value != .static_data) return false;
    const read = stmt.assign_literal;
    if (read.target == param) return producerEdgeJump(store, read.next, param, null, join_id) != null;
    const move = store.getCFStmtImmediate(read.next).*;
    if (move != .set_local) return false;
    const set = move.set_local;
    if (set.target != param or set.value != read.target or set.mode != .initialize_join_param) return false;
    return producerEdgeJump(store, set.next, param, read.target, join_id) != null;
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
        var arm_params: body_clone.ReadCounts = .{ .counts = collections.DenseMap(LIR.LocalId, u32).init(allocator) };
        defer arm_params.deinit();
        var walk = try body_clone.ReachableStmts.initWithAllocator(store, arm, allocator);
        defer walk.deinit();
        while (try walk.next()) |stmt_id| {
            body_clone.forEachStmtRead(store, store.getCFStmt(stmt_id), &arm_reads, RegionFacts.noteRead);
            if (arm_reads.failure) |failure| return failure;
            try noteDeclaredParams(store, &arm_params, stmt_id);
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
            if (outside.keepsBinder(&arm_reads, &arm_params, local.*)) try kept.append(allocator, local.*);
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
    /// given what the region reads and the parameters of the joins it
    /// declares: a statement outside the region reads the local (the
    /// procedure reads it more often than the region does), or a join
    /// outside the region takes it as a parameter. The copy then defines
    /// that same local, as the original does, and exactly one of the two
    /// runs on any path into the join. A join the region jumps to may read a
    /// local the region defines without taking it as a parameter, as a
    /// `.boxy` or-pattern's shared body reads the binders each alternative
    /// writes. An edge of an outer join that writes a tag into the join's
    /// parameter still writes it there in the copy, where fusion of that
    /// join looks for it.
    fn keepsBinder(self: *const OutsideReads, region_reads: *const body_clone.ReadCounts, region_params: *const body_clone.ReadCounts, local: LIR.LocalId) bool {
        if (self.join_params.isParam(local)) return region_params.get(local) == 0;
        return self.proc_reads.get(local) != region_reads.get(local);
    }
};

/// Count the parameters `stmt_id` declares, when it is a join.
fn noteDeclaredParams(store: *const LirStore, params: *body_clone.ReadCounts, stmt_id: LIR.CFStmtId) ResourceError!void {
    const stmt = store.getCFStmtImmediate(stmt_id);
    if (stmt.* == .join) try body_clone.addStmtDefs(store, params, stmt.*);
}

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
    for (candidate.variants.builds.items, candidate.variants.targets.items) |build, branch| {
        const payload_layout = variantPayloadLayout(store, layouts, candidate.param, build.variant_index) orelse unreachable; // branchesUseOnlyPayloads accepted this candidate only after resolving every variant's payload layout
        const payload_param = if (build.payload != .none) try store.addLocal(.{ .layout_idx = payload_layout }) else null;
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
            .variant_index = build.variant_index,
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
        const arm_facts = candidate.branch_facts.regions.get(branch).?; // branchesUseOnlyPayloads inventoried every variant's arm
        const arm = try candidate.prefix.before(store, candidate.prefix.stmts.items.len, &arm_facts.reads, body, allocator);
        store.getCFStmtPtr(join_stmt).join.body = arm;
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
        kept.body = if (candidate.prefix.outside_match == 0) candidate.match_start else outer: {
            var match_reads = try body_clone.countReachableReadsWithAllocator(store, candidate.match_start, allocator);
            defer match_reads.deinit();
            break :outer try candidate.prefix.before(store, candidate.prefix.outside_match, &match_reads, candidate.match_start, allocator);
        };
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
        for (candidate.wrappers.items, 1..) |wrapper, inner| {
            store.getCFStmtPtr(wrapper).join.remainder = if (inner == candidate.wrappers.items.len) replacement else candidate.wrappers.items[inner];
        }
        const outermost = try candidate.prefix.hoistedBefore(store, candidate.wrappers.items[0]);
        try store.replaceCFStmt(candidate.join_stmt, store.getCFStmt(outermost), store.stmtOrigin(outermost));
    }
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
    var discovery = try Discovery.init(store, layouts, proc, body, null, &graph, stats, std.testing.allocator, analysis);
    defer discovery.deinit();
    return discovery.nextCandidate(std.testing.allocator);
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
};

/// What fusion leaves of a join: how often it is declared, how many edges
/// still build the union, and how many jumps still enter it.
const OpaqueEdgeShape = struct { union_joins: u32, tag_builds: u32, jumps_to_union_join: u32 };

/// Fuse a join that one literal edge and one `opaque_edge` enter.
fn fuseBesideOpaqueEdge(opaque_edge: OpaqueEdge) Allocator.Error!OpaqueEdgeShape {
    const testing = std.testing;
    var store = LirStore.init(testing.allocator);
    defer store.deinit();
    var layouts = try layout_mod.Store.init(testing.allocator, .u64);
    defer layouts.deinit();

    const tag_layout = try layouts.putTagUnion(&.{ .zst, .zst });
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
        .computed => try store.addCFStmt(.{ .assign_ref = .{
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

    var shape: OpaqueEdgeShape = .{ .union_joins = 0, .tag_builds = 0, .jumps_to_union_join = 0 };
    var walk = try body_clone.ReachableStmts.init(&store, store.getProcSpecImmediate(proc).body.get().?);
    defer walk.deinit();
    while (try walk.next()) |stmt_id| {
        const stmt = store.getCFStmt(stmt_id);
        if (stmt == .join and stmt.join.id == join_id) shape.union_joins += 1;
        if (stmt == .assign_tag and stmt.assign_tag.target == param) shape.tag_builds += 1;
        if (stmt == .jump and stmt.jump.target == join_id) shape.jumps_to_union_join += 1;
    }
    return shape;
}

test "tag case fusion redirects a literal edge around a join that a constant edge also enters" {
    // The join survives for the edge reading static data, still matching the
    // union that edge passes, and the literal edge bypasses it.
    try std.testing.expectEqual(
        OpaqueEdgeShape{ .union_joins = 1, .tag_builds = 0, .jumps_to_union_join = 1 },
        try fuseBesideOpaqueEdge(.constant),
    );
    try std.testing.expectEqual(
        OpaqueEdgeShape{ .union_joins = 1, .tag_builds = 0, .jumps_to_union_join = 1 },
        try fuseBesideOpaqueEdge(.moved_constant),
    );
}

test "tag case fusion keeps a join that an edge carrying a computed union enters" {
    try std.testing.expectEqual(
        OpaqueEdgeShape{ .union_joins = 1, .tag_builds = 1, .jumps_to_union_join = 2 },
        try fuseBesideOpaqueEdge(.computed),
    );
}

/// `join union [u] { wrapper; prefix; match u } ` with one producer per variant. The prefix
/// builds `held = Some(three)`, which the first arm returns through a payload
/// read. With `wrapper_reads`, a join declared after the prefix returns it
/// instead and both arms jump there.
fn testPrefixedMatch(wrapper_reads: bool, counted: bool) TestError!void {
    const testing = std.testing;
    var store = LirStore.init(testing.allocator);
    defer store.deinit();
    var layouts = try layout_mod.Store.init(testing.allocator, .u64);
    defer layouts.deinit();
    var graph: TestGraph = .{ .store = &store };
    defer graph.deinit();

    const payload_layout: layout_mod.Idx = if (counted) .str else .u64;
    const option = try layouts.putTagUnion(&.{ try layouts.ensureZstLayout(), payload_layout });
    const selector = try graph.local(.u8);
    const three = try graph.local(payload_layout);
    const param = try graph.local(.bool);
    const held = try graph.local(option);
    const read = try graph.local(payload_layout);

    const ret_read = try store.addCFStmt(.{ .ret = .{ .value = read } }, .test_fixture);
    const read_held = try store.addCFStmt(.{ .assign_ref = .{
        .target = read,
        .op = .tagPayload(held, 0, 1, 1),
        .next = ret_read,
    } }, .test_fixture);
    const wrapper_id = graph.freshJoin();
    const to_wrapper = try store.addCFStmt(.{ .jump = .{ .target = wrapper_id } }, .test_fixture);
    const ret_three = try store.addCFStmt(.{ .ret = .{ .value = three } }, .test_fixture);
    const arms: [2]LIR.CFStmtId = if (wrapper_reads) .{ to_wrapper, ret_three } else .{ read_held, ret_three };
    const body = try graph.candidateOver(param, selector, arms, 2);
    const join = store.getCFStmtPtr(body);
    const match = join.join.body;
    const enclosed = if (wrapper_reads) try store.addCFStmt(.{ .join = .{
        .id = wrapper_id,
        .params = .empty(),
        .body = read_held,
        .remainder = match,
    } }, .test_fixture) else match;
    const prefix = try store.addCFStmt(.{ .assign_tag = .{
        .target = held,
        .variant_index = 1,
        .discriminant = 1,
        .payload = three,
        .next = enclosed,
    } }, .test_fixture);
    store.getCFStmtPtr(body).join.body = prefix;
    const proc = try graph.proc(body);
    const stats = try runWithStats(&store, &layouts);

    var held_builds: usize = 0;
    var union_builds: usize = 0;
    var walk = try body_clone.ReachableStmts.init(&store, store.getProcSpecImmediate(proc).body.get().?);
    defer walk.deinit();
    while (try walk.next()) |stmt_id| {
        const stmt = store.getCFStmtImmediate(stmt_id);
        if (stmt.* != .assign_tag) continue;
        if (stmt.assign_tag.target == held) held_builds += 1;
        if (stmt.assign_tag.target == param) union_builds += 1;
    }
    try testing.expectEqual(@as(usize, 1), held_builds);
    const start = store.getCFStmtImmediate(store.getProcSpecImmediate(proc).body.get().?);
    if (wrapper_reads and counted) {
        // Building the string's holder before the producers would keep the
        // string referenced while they run.
        try testing.expectEqual(@as(usize, 0), stats.fusions);
        try testing.expect(union_builds != 0);
        return;
    }
    try testing.expectEqual(@as(usize, 1), stats.fusions);
    try testing.expectEqual(@as(usize, 0), union_builds);
    // Only a value the wrapper's body reads is built before the producers.
    try testing.expectEqual(wrapper_reads, start.* == .assign_tag);
}

test "tag case fusion builds what precedes the match in the arm that reads it" {
    try testPrefixedMatch(false, false);
    try testPrefixedMatch(false, true);
}

test "tag case fusion builds what a continuation reads before the producers when it holds no counts" {
    try testPrefixedMatch(true, false);
    try testPrefixedMatch(true, true);
}

test "tag case fusion fuses a match fed by the arms of a match it already fused" {
    // `match (match u { None => None, Some(n) => Some(n) }) { None => zero, Some(n) => n }`:
    // copying the inner match's `Some` arm keeps its write to the outer
    // join's parameter, so the outer match still sees a tag on every edge.
    const testing = std.testing;
    var store = LirStore.init(testing.allocator);
    defer store.deinit();
    var layouts = try layout_mod.Store.init(testing.allocator, .u64);
    defer layouts.deinit();
    var graph: TestGraph = .{ .store = &store };
    defer graph.deinit();

    const option = try layouts.putTagUnion(&.{ try layouts.ensureZstLayout(), .u64 });
    const selector = try graph.local(.u8);
    const number = try graph.local(.u64);
    const params = [2]LIR.LocalId{ try graph.local(option), try graph.local(option) };
    const reads = [2]LIR.LocalId{ try graph.local(.u64), try graph.local(.u64) };
    const ids = [2]LIR.JoinPointId{ graph.freshJoin(), graph.freshJoin() };
    // Index 0 is the inner match's union, 1 the outer's.
    const outer_match = try graph.consumer(params[1], .{
        try store.addCFStmt(.{ .ret = .{ .value = number } }, .test_fixture),
        try store.addCFStmt(.{ .assign_ref = .{
            .target = reads[1],
            .op = .tagPayloadStruct(params[1], 1, 1),
            .next = try store.addCFStmt(.{ .ret = .{ .value = reads[1] } }, .test_fixture),
        } }, .test_fixture),
    });
    var edges: [2][2]LIR.CFStmtId = undefined;
    for (&edges, params, ids, [2]LIR.LocalId{ number, reads[0] }) |*pair, param, id, payload| {
        const none = try graph.tag(param, 0, try store.addCFStmt(.{ .jump = .{ .target = id } }, .test_fixture));
        const some = try graph.tag(param, 1, try store.addCFStmt(.{ .jump = .{ .target = id } }, .test_fixture));
        store.getCFStmtPtr(some).assign_tag.payload = payload;
        pair.* = .{ none, some };
    }
    const inner_match = try graph.consumer(params[0], .{ edges[1][0], try store.addCFStmt(.{ .assign_ref = .{
        .target = reads[0],
        .op = .tagPayloadStruct(params[0], 1, 1),
        .next = edges[1][1],
    } }, .test_fixture) });
    const choose = try store.addCFStmt(.{ .switch_stmt = .{
        .cond = selector,
        .branches = try store.addCFSwitchBranches(&.{.{ .value = 0, .body = edges[0][0] }}),
        .default_branch = edges[0][1],
    } }, .test_fixture);
    const inner = try store.addCFStmt(.{ .join = .{ .id = ids[0], .params = try store.addLocalSpan(params[0..1]), .body = inner_match, .remainder = choose } }, .test_fixture);
    const outer = try store.addCFStmt(.{ .join = .{ .id = ids[1], .params = try store.addLocalSpan(params[1..2]), .body = outer_match, .remainder = inner } }, .test_fixture);
    const proc = try graph.proc(outer);
    const stats = try runWithStats(&store, &layouts);

    try testing.expectEqual(@as(usize, 2), stats.fusions);
    var walk = try body_clone.ReachableStmts.init(&store, store.getProcSpecImmediate(proc).body.get().?);
    defer walk.deinit();
    while (try walk.next()) |stmt_id| try testing.expect(store.getCFStmtImmediate(stmt_id).* != .assign_tag);
}
