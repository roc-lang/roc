//! Tail Recursion Modulo Constructor (TRMC) and plain tail-call elimination.
//!
//! Consumes producer-authored self-tail sites after lowering and before
//! Arc.insert. Constructor candidates additionally require a LIR use walk.
//! For each
//! self-recursive proc it either:
//!
//! - applies TRMC, when at least one recursive call's result flows directly
//!   into a constructor of the proc's (recursive tag-union) return type that
//!   is itself returned: the proc becomes a join-point loop threading a
//!   `hole: ptr(Ret)` (where the next child value will be written) and a
//!   `head: ptr(Ret)` (the eventual result slot). Plain tail self-calls in
//!   the same proc also become jumps; or
//! - applies plain TCE, when the proc has tail self-calls but no constructor
//!   candidates; or
//! - leaves the proc untouched.
//!
//! Without this pass, list builders like `repeat`, `map`, and `filter` grow a
//! stack frame per element and overflow on large inputs—a correctness
//! issue, not just performance.
//!
//! ## Value holes (vs. the old Rust compiler's pointer holes)
//!
//! The old compiler represented a recursive union value as one tagged
//! pointer; heap cells held payloads only, so its TRMC hole was a
//! pointer-sized slot and a GEP expression (`UnionFieldPtrAtIndex`) computed
//! interior field addresses. This compiler represents a recursive union as a
//! by-value blob (payload struct + in-cell discriminant); recursion is broken
//! only at struct-field edges, which have layout `box(Union)`, and the heap
//! allocation in LIR is the `box_box` low-level—not the tag construction.
//!
//! The hole here is therefore "a pointer to where a child union VALUE lives":
//! initially a stack slot for the result (`ptr_alloca`), afterwards the
//! interior of a freshly allocated, zero-filled box cell
//! (`box_alloc_zeroed`). A box's data pointer already IS the address of the
//! child slot, so no GEP op is needed; per iteration the rewrite allocates
//! the empty child cell, builds the node with that cell as its box field,
//! copies the whole node through the current hole (`ptr_store`), and advances
//! the hole to the new cell (`ptr_cast`). The base case fills the final hole
//! and returns `ptr_load(head)`. Allocation counts and the final memory shape
//! are identical to the untransformed code.
//!
//! ## ARC contract
//!
//! The pass must run before Arc.insert (it deletes calls and changes an
//! allocation site, and ARC panics on pre-existing RC statements). The
//! `ptr(T)` layout is never refcounted, so hole/head locals are invisible to
//! ARC; the cell keeps its `box(U)` layout and ARC accounts it exactly like
//! the `box_box` it replaced. `ptr_store` consumes its value operand
//! (ownership moves into the structure), and the stored local is always the
//! chain head—dead on every loop path—so no protective retain is needed.
//! Zero-filled cells are decref-safe: in-flight box fields read as null, and
//! the RC runtime treats null as a no-op.
//!
//! Build debug options:
//! - `-Dprint-trmc=true`: one line per transformed proc on stderr.
//! - `-Dprint-ir-after-trmc=true`: full IR dump of each transformed proc.

const std = @import("std");
const invariant = @import("base").invariant;
const builtin = @import("builtin");
const collections = @import("collections");
const Allocator = std.mem.Allocator;
const build_options = @import("build_options");
const core = @import("lir_core");
const layout_mod = @import("layout");
const debug_print = @import("debug_print.zig");
const body_clone = @import("body_clone.zig");

const LIR = core.LIR;
const LirStore = core.LirStore;
const GuardedList = collections.GuardedList;
const LocalId = LIR.LocalId;
const CFStmtId = LIR.CFStmtId;
const JoinPointId = LIR.JoinPointId;
const LowLevelOp = LIR.LowLevel;

pub const ResourceError = std.mem.Allocator.Error;

/// Diagnostic facts retained before rewriting removes the original sites.
pub const Report = struct {
    construct_count: usize,
    tail_count: usize,
};

/// Intern worker-required layouts before freezing the phase's shared store.
pub fn prepareLayouts(store: *const LirStore, layouts: *layout_mod.Store) ResourceError!void {
    for (0..store.procSpecCount()) |index| {
        const proc = store.getProcSpecImmediate(@fromBackingInt(@intCast(index)));
        // Only a procedure that calls itself can be rewritten to thread a
        // pointer to its result.
        if (proc.body != .none and proc.hosted.get() == null and proc.abi == .roc and proc.shapes.self_call and
            layouts.getLayout(proc.ret_layout).tag == .tag_union)
        {
            _ = try layouts.insertPtr(proc.ret_layout);
        }
    }
}

/// Rewrite one proc without mutating layouts or emitting unordered diagnostics.
pub fn runProc(store: *LirStore, layouts: *const layout_mod.Store, proc_id: LIR.LirProcSpecId, scratch_allocator: Allocator) ResourceError!?Report {
    var scratch = Scratch.init(scratch_allocator);
    defer scratch.deinit();
    var next_join = body_clone.firstFreshJoinPoint(store);
    return runProcWithScratch(store, layouts, proc_id, &scratch, &next_join);
}

/// Detection and rewrite storage one executor lane retains across
/// procedures; only empty storage survives a procedure.
pub const LaneScratch = Scratch;

/// `runProc` with lane-retained storage. The loop a rewrite builds takes
/// the fresh join identity `next_join` holds, and `next_join` moves past it.
pub fn runProcWithScratch(store: *LirStore, layouts: *const layout_mod.Store, proc_id: LIR.LirProcSpecId, scratch: *Scratch, next_join: *u32) ResourceError!?Report {
    std.debug.assert(store.tail_call_builder == null);
    defer scratch.release();
    return transformProc(store, layouts, proc_id, scratch, next_join);
}

/// Apply TRMC/TCE to every eligible proc in the store.
pub fn run(store: *LirStore, layouts: *layout_mod.Store) ResourceError!void {
    std.debug.assert(store.tail_call_builder == null);
    try prepareLayouts(store, layouts);

    var scratch = Scratch.init(store.allocator);
    defer scratch.deinit();
    var next_join = body_clone.firstFreshJoinPoint(store);
    const proc_count = store.procSpecCount();
    var proc_index: usize = 0;
    while (proc_index < proc_count) : (proc_index += 1) {
        const proc_id: LIR.LirProcSpecId = @fromBackingInt(@intCast(proc_index));
        if (try runProcWithScratch(store, layouts, proc_id, &scratch, &next_join)) |report| {
            reportProc(store, layouts, proc_id, report);
        }
    }
}

fn transformProc(
    store: *LirStore,
    layouts: *const layout_mod.Store,
    proc_id: LIR.LirProcSpecId,
    scratch: *Scratch,
    next_join: *u32,
) ResourceError!?Report {
    const proc = store.getProcSpecImmediate(proc_id);
    if (proc.body == .none or proc.hosted.get() != null or proc.abi != .roc) return null;

    var detection = Detection.init(store, layouts, proc_id, scratch);
    defer detection.deinit();
    // Ordinary TCE consumes producer facts directly; only constructor
    // rewriting needs the graph walk and its path-specific use analysis.
    if (layouts.getLayout(proc.ret_layout).tag == .tag_union) {
        try detection.detect();
        if (detection.bail) scratch.candidates.clearRetainingCapacity();
    }

    var construct_count: usize = 0;
    var tail_count: usize = 0;
    for (scratch.candidates.items) |candidate| {
        if (candidate.state == .confirmed_construct) {
            construct_count += 1;
        }
    }

    var tail_site: ?CFStmtId = if (proc.tail_calls.get()) |sites| sites.head else null;
    while (tail_site) |id| {
        tail_count += 1;
        tail_site = store.getCFStmtImmediate(id).assign_call.tail_call.next();
    }
    if (construct_count == 0 and tail_count == 0) return null;
    if (builtin.mode == .debug) detection.assertRewrittenStmtsUnshared();

    const loop: JoinPointId = @fromBackingInt(next_join.*);
    next_join.* = std.math.add(u32, next_join.*, 1) catch invariant("{s}", .{"join-point id space exhausted"});
    if (construct_count > 0) {
        var transform = Transform.init(scratch.gpa, store, layouts, proc_id, &detection, loop);
        defer transform.deinit();
        try transform.applyTrmc();
        store.getProcSpecPtr(proc_id).tail_transform = .trmc;
    } else {
        var transform = Transform.init(scratch.gpa, store, layouts, proc_id, &detection, loop);
        defer transform.deinit();
        try transform.applyTce();
        store.getProcSpecPtr(proc_id).tail_transform = .tce;
    }

    store.getProcSpecPtr(proc_id).tail_calls = .none;
    return .{ .construct_count = construct_count, .tail_count = tail_count };
}

/// Emit diagnostics on the coordinator, after committing the proc in order.
pub fn reportProc(store: *const LirStore, layouts: *const layout_mod.Store, proc_id: LIR.LirProcSpecId, report: Report) void {
    if (build_options.print_trmc) {
        const transformed = store.getProcSpecImmediate(proc_id);
        debugPrint("{s}: proc p{d} ({d} construct sites, {d} tail calls)\n", .{
            @tagName(transformed.tail_transform),
            @backingInt(proc_id),
            report.construct_count,
            report.tail_count,
        });
    }
    if (build_options.print_ir_after_trmc) {
        dumpProc(store, layouts, proc_id);
    }
}

test "trmc per-proc and serial TCE preserve metadata and no-op procs" {
    for ([_]bool{ false, true }) |per_proc| {
        const allocator = std.testing.allocator;
        var store = LirStore.init(allocator);
        defer store.deinit();
        var layouts = try layout_mod.Store.init(allocator, @import("base").target.TargetUsize.native);
        defer layouts.deinit();
        const arg = try store.addLocal(.{ .layout_idx = .u64 });
        const result = try store.addLocal(.{ .layout_idx = .u64 });
        const args = try store.addLocalSpan(&.{arg});
        const frame = try store.addLocalSpan(&.{ arg, result });
        const proc_id = try store.addProcSpec(.{
            .identity = LIR.ProcIdentity.forTest(@intCast(store.procSpecCount())),
            .name = store.freshSyntheticSymbol(),
            .args = args,
            .frame_locals = frame,
            .ret_layout = .u64,
        }, .none);
        var builder = core.TailCallBuilder.init(allocator, proc_id);
        defer builder.deinit();
        store.tail_call_builder = &builder;
        const ret = try store.addCFStmt(.{ .ret = .{ .value = result } }, .test_fixture);
        const call = try store.addCFStmt(.{ .assign_call = .{
            .target = result,
            .proc = proc_id,
            .args = args,
            .next = ret,
        } }, .test_fixture);
        store.getProcSpecPtr(proc_id).body = .some(call);
        const sites = try builder.finish(&store);
        store.getProcSpecPtr(proc_id).tail_calls = .of(sites);
        store.tail_call_builder = null;
        const untouched = try store.addProcSpec(.{
            .identity = LIR.ProcIdentity.forTest(@intCast(store.procSpecCount())),
            .name = store.freshSyntheticSymbol(),
            .args = args,
            .frame_locals = frame,
            .body = .some(ret),
            .ret_layout = .u64,
        }, .none);
        const untouched_before = store.getProcSpec(untouched);
        try prepareLayouts(&store, &layouts);
        const layout_count = layouts.layoutCount();
        if (per_proc) {
            var scratch = collections.SingleThreadArena.init(allocator);
            defer scratch.deinit();
            const report = (try runProc(&store, &layouts, proc_id, scratch.allocator())).?;
            try std.testing.expectEqual(@as(usize, 0), report.construct_count);
            try std.testing.expectEqual(@as(usize, 1), report.tail_count);
            try std.testing.expect(try runProc(&store, &layouts, untouched, scratch.allocator()) == null);
        } else {
            try run(&store, &layouts);
        }
        try std.testing.expectEqual(layout_count, layouts.layoutCount());
        try std.testing.expectEqualDeep(untouched_before, store.getProcSpec(untouched));
        const proc = store.getProcSpec(proc_id);
        try std.testing.expectEqual(LIR.TailTransform.tce, proc.tail_transform);
        try std.testing.expect(proc.tail_calls.get() == null);
        const join = store.getCFStmtImmediate(proc.body.get().?).join;
        try std.testing.expectEqual(call, join.body);
        try std.testing.expectEqual(join.id, store.getCFStmtImmediate(call).jump.target);
    }
}

test "TCE loop carries only the parameters some tail call changes" {
    const allocator = std.testing.allocator;
    var store = LirStore.init(allocator);
    defer store.deinit();
    var layouts = try layout_mod.Store.init(allocator, @import("base").target.TargetUsize.native);
    defer layouts.deinit();
    const kept = try store.addLocal(.{ .layout_idx = .u64 });
    const counter = try store.addLocal(.{ .layout_idx = .u64 });
    const kept_alias = try store.addLocal(.{ .layout_idx = .u64 });
    const next_counter = try store.addLocal(.{ .layout_idx = .u64 });
    const result = try store.addLocal(.{ .layout_idx = .u64 });
    const proc_id = try store.addProcSpec(.{
        .identity = LIR.ProcIdentity.forTest(@intCast(store.procSpecCount())),
        .name = store.freshSyntheticSymbol(),
        .args = try store.addLocalSpan(&.{ kept, counter }),
        .frame_locals = try store.addLocalSpan(&.{ kept, counter, kept_alias, next_counter, result }),
        .ret_layout = .u64,
    }, .none);
    var builder = core.TailCallBuilder.init(allocator, proc_id);
    defer builder.deinit();
    store.tail_call_builder = &builder;
    // f(kept, counter) = { kept_alias = kept; next_counter = 1; f(kept_alias, next_counter) }
    const ret = try store.addCFStmt(.{ .ret = .{ .value = result } }, .test_fixture);
    const call = try store.addCFStmt(.{ .assign_call = .{
        .target = result,
        .proc = proc_id,
        .args = try store.addLocalSpan(&.{ kept_alias, next_counter }),
        .next = ret,
    } }, .test_fixture);
    const one = try store.addCFStmt(.{ .assign_literal = .{
        .target = next_counter,
        .value = .{ .i64_literal = .{ .value = 1, .layout_idx = .u64 } },
        .next = call,
    } }, .test_fixture);
    const alias = try store.addCFStmt(.{ .assign_ref = .{
        .target = kept_alias,
        .op = .local(kept),
        .next = one,
    } }, .test_fixture);
    store.getProcSpecPtr(proc_id).body = .some(alias);
    const sites = try builder.finish(&store);
    store.getProcSpecPtr(proc_id).tail_calls = .of(sites);
    store.tail_call_builder = null;
    try prepareLayouts(&store, &layouts);
    try run(&store, &layouts);

    const proc = store.getProcSpec(proc_id);
    try std.testing.expectEqual(LIR.TailTransform.tce, proc.tail_transform);
    const join = store.getCFStmtImmediate(proc.body.get().?).join;
    const params = store.getLocalSpan(join.params);
    try std.testing.expectEqual(@as(usize, 1), params.len);
    try std.testing.expectEqual(counter, GuardedList.at(params, 0));
    // The loop-back writes the counter and nothing else.
    var cursor = alias;
    var writes: usize = 0;
    while (true) {
        const stmt = store.getCFStmtImmediate(cursor).*;
        if (stmt == .set_local) {
            try std.testing.expectEqual(counter, stmt.set_local.target);
            writes += 1;
            cursor = stmt.set_local.next;
        } else if (stmt == .jump) {
            try std.testing.expectEqual(join.id, stmt.jump.target);
            break;
        } else if (stmt == .assign_ref) {
            cursor = stmt.assign_ref.next;
        } else if (stmt == .assign_literal) {
            cursor = stmt.assign_literal.next;
        } else return error.TestUnexpectedResult;
    }
    try std.testing.expectEqual(@as(usize, 1), writes);
}

// ═══════════════════════════════════════════════════════════════════════════
// Detection
// ═══════════════════════════════════════════════════════════════════════════

/// How a statement is reached: the incoming reference the transform redirects
/// to splice statements out of the graph. Statement graphs are DAGs (lowering
/// shares linear tails), so this is the FIRST-seen reference. Constructor
/// eligibility rejects candidates whose recorded edge or rewritten statements
/// are reachable through a shared tail; otherwise splicing or repurposing the
/// shared node would change another path through the proc.
const Edge = union(enum) {
    proc_body,
    stmt_next: CFStmtId,
    join_body: CFStmtId,
    join_remainder: CFStmtId,
    switch_branch: struct { stmt: CFStmtId, index: u32 },
    switch_default: CFStmtId,
    switch_continuation: CFStmtId,
    initialized_payload_branch: struct { stmt: CFStmtId, initialized: bool },
    str_match_hit: CFStmtId,
    str_match_miss: CFStmtId,
    str_match_set_arm: struct { stmt: CFStmtId, index: u32 },
    str_match_set_miss: CFStmtId,
};

const CandidateState = enum {
    /// Call result tracked; no use seen yet.
    active,
    /// Result was heap-celled by box_box into the chain's box local.
    boxed,
    /// Box local placed (exactly once) into a payload struct.
    in_struct,
    /// Payload reached an assign_tag of the return layout (possibly followed
    /// by alias hops).
    tagged,
    confirmed_construct,
    invalid,
};

const max_chain = 8;
const max_alias_stmts = 4;
const max_candidates = 64;

const Candidate = struct {
    state: CandidateState,
    /// Value-flow chain: call result, box cell, payload struct, tag value,
    /// then alias hops. `chain[chain_len - 1]` is the local currently tracked.
    chain: [max_chain]LocalId,
    chain_len: u8,
    call_stmt: CFStmtId,
    call_edge: Edge,
    call_args: LIR.LocalSpan,
    /// The box_box statement (rewritten to box_alloc_zeroed). Valid from .boxed.
    box_stmt: CFStmtId,
    /// The assign_tag target—what gets stored through the hole. Valid from .tagged.
    head_local: LocalId,
    /// Alias-hop statements after the tag (unlinked on the rewritten path),
    /// with their incoming edges as recorded during the walk.
    alias_stmts: [max_alias_stmts]CFStmtId,
    alias_edges: [max_alias_stmts]Edge,
    alias_len: u8,
    /// The `ret`/`jump` terminal the rewrite overwrites. Valid when confirmed.
    terminal_stmt: CFStmtId,

    fn current(self: *const Candidate) LocalId {
        return self.chain[self.chain_len - 1];
    }

    fn chainContains(self: *const Candidate, local: LocalId) bool {
        for (self.chain[0..self.chain_len]) |tracked| {
            if (tracked == local) return true;
        }
        return false;
    }

    fn push(self: *Candidate, local: LocalId) bool {
        if (self.chain_len == max_chain) return false;
        self.chain[self.chain_len] = local;
        self.chain_len += 1;
        return true;
    }
};

const JoinInfo = struct {
    params: LIR.LocalSpan,
    body: CFStmtId,
};

/// A work-stack entry for the detection walk.
const WorkItem = struct { stmt: CFStmtId, edge: Edge };

const LoopMove = struct {
    target: LocalId,
    source: LocalId = undefined,
    source_index: ?usize = null,
    readers: usize = 0,
    pending: bool = false,
};

/// Proc-local detection and rewriting storage. Sparse marks scale with reachable
/// statements, never with the frozen program's global statement ID domain.
const Scratch = struct {
    gpa: Allocator,
    /// Visited marks for the walk, indexed by CFStmtId:
    ///
    /// - generation: reached once on a unique path in this proc
    /// - generation + 1: reached through a shared tail, not yet propagated
    /// - generation + 2: reached through a shared tail, propagated
    ///
    /// Once a statement has two incoming references, every statement reachable
    /// through it is shared too: mutating any of them changes both paths.
    stamps: collections.DenseMap(CFStmtId, u32),
    /// Bumped by 3 in beginProc so all stamp values are fresh.
    generation: u32 = 0,
    work: std.ArrayList(WorkItem) = .empty,
    /// Statements still to stamp while propagating shared tails.
    shared_work: std.ArrayList(CFStmtId) = .empty,
    candidates: std.ArrayList(Candidate) = .empty,
    /// Heads of shared tails discovered during the walk.
    shared_heads: std.ArrayList(CFStmtId) = .empty,
    /// Every original `ret` statement of the current proc (epilogue-rewritten
    /// by TRMC).
    rets: std.ArrayList(CFStmtId) = .empty,
    old_args: std.ArrayList(LocalId) = .empty,
    new_locals: std.ArrayList(LocalId) = .empty,
    moves: std.ArrayList(LoopMove) = .empty,
    ready_moves: std.ArrayList(usize) = .empty,
    /// The current procedure's join declarations, for `Detection`.
    joins: collections.DenseMap(JoinPointId, JoinInfo),
    /// The current rewrite's moved parameters, for `Transform`.
    move_targets: collections.DenseMap(LocalId, usize),

    pub fn init(gpa: Allocator) Scratch {
        return .{ .gpa = gpa, .stamps = .init(gpa), .joins = .init(gpa), .move_targets = .init(gpa) };
    }

    pub fn deinit(self: *Scratch) void {
        self.stamps.deinit();
        self.joins.deinit();
        self.move_targets.deinit();
        self.work.deinit(self.gpa);
        self.shared_work.deinit(self.gpa);
        self.candidates.deinit(self.gpa);
        self.shared_heads.deinit(self.gpa);
        self.rets.deinit(self.gpa);
        self.old_args.deinit(self.gpa);
        self.new_locals.deinit(self.gpa);
        self.moves.deinit(self.gpa);
        self.ready_moves.deinit(self.gpa);
    }

    /// Empty every table after a procedure, keeping capacity, so no stamp,
    /// candidate or join reaches the next one.
    fn release(self: *Scratch) void {
        self.beginProc();
        self.stamps.clearRetainingCapacity();
        self.generation = 0;
        self.shared_work.clearRetainingCapacity();
    }

    fn beginProc(self: *Scratch) void {
        self.joins.clearRetainingCapacity();
        self.move_targets.clearRetainingCapacity();
        self.work.clearRetainingCapacity();
        self.candidates.clearRetainingCapacity();
        self.shared_heads.clearRetainingCapacity();
        self.rets.clearRetainingCapacity();
        self.old_args.clearRetainingCapacity();
        self.new_locals.clearRetainingCapacity();
        self.moves.clearRetainingCapacity();
        self.ready_moves.clearRetainingCapacity();
        // The next generation stamps up to its value plus two. Wrapping
        // would make stale stamps read as visited.
        if (@addWithOverflow(self.generation, 3 + 2)[1] != 0) {
            self.stamps.clearRetainingCapacity();
            self.generation = 0;
        }
        self.generation += 3;
    }
};

const Detection = struct {
    store: *LirStore,
    layouts: *const layout_mod.Store,
    proc_id: LIR.LirProcSpecId,
    scratch: *Scratch,
    /// Whether the proc's return layout permits TRMC candidates at all.
    eligible_trmc: bool = false,
    /// Set when the proc exceeds a pass limit; the proc is left untouched.
    bail: bool = false,
    joins: *collections.DenseMap(JoinPointId, JoinInfo),

    fn init(store: *LirStore, layouts: *const layout_mod.Store, proc_id: LIR.LirProcSpecId, scratch: *Scratch) Detection {
        scratch.beginProc();
        return .{
            .store = store,
            .layouts = layouts,
            .proc_id = proc_id,
            .scratch = scratch,
            .joins = &scratch.joins,
        };
    }

    fn deinit(self: *Detection) void {
        self.joins.clearRetainingCapacity();
    }

    fn detect(self: *Detection) ResourceError!void {
        const proc = self.store.getProcSpec(self.proc_id);
        const ret_layout_val = self.layouts.getLayout(proc.ret_layout);
        self.eligible_trmc = ret_layout_val.tag == .tag_union;

        try self.walk(proc.body.get().?);
        if (self.bail) return;
        try self.propagateSharedTails();
        self.invalidateSharedRewriteCandidates();
    }

    /// Does jumping to `target` ultimately return `local`? True when the join
    /// has exactly `local` as its single param and its body (chasing through
    /// same-param forwarding jumps) is `ret local`.
    fn returnsLocal(self: *const Detection, target: JoinPointId, local: LocalId) bool {
        var join = self.joins.get(target) orelse return false;
        var steps: usize = 0;
        const limit = self.joins.count() + 1;
        while (steps < limit) : (steps += 1) {
            const params = self.store.getLocalSpan(join.params);
            if (params.len != 1 or GuardedList.at(params, 0) != local) return false;
            const stmt = self.store.getCFStmtImmediate(join.body);
            if (stmt.* == .ret) return stmt.ret.value == local;
            if (stmt.* != .jump) return false;
            join = self.joins.get(stmt.jump.target) orelse return false;
        }
        return false;
    }

    /// Single DFS over the proc body, doing two jobs per statement: record
    /// join points / ret statements / the highest join id (the wrapper join
    /// uses max + 1), and run the candidate walk. One shared mutable candidate
    /// set across all branches (matching the old Rust pass): a candidate
    /// confirmed on one path is invalidated retroactively if any other
    /// statement uses a chain local. Join bodies are walked before remainders
    /// so a done-join's `ret res` is seen before any branch makes `res` a
    /// tracked alias.
    ///
    /// Fusing join collection with the candidate walk is sound because a jump
    /// may only target an enclosing join point, and every enclosing join's
    /// statement is an ancestor on every DFS path to the jump—so it is
    /// recorded before the jump (or any returnsLocal forwarding chase through
    /// it) is processed.
    ///
    /// Statement graphs are DAGs, not trees: lowering shares linear tails
    /// (two predecessors pointing at the same `next` chain), so the visited
    /// stamps are what guarantees each statement is processed—and each ret
    /// epilogue-rewritten—exactly once.
    fn walk(self: *Detection, body: CFStmtId) ResourceError!void {
        const gpa = self.scratch.gpa;
        const work = &self.scratch.work;
        const stamps = &self.scratch.stamps;
        const gen = self.scratch.generation;

        try work.append(gpa, .{ .stmt = body, .edge = .proc_body });
        while (work.pop()) |item| {
            const entry = try stamps.getOrPut(item.stmt);
            if (!entry.found_existing) entry.value_ptr.* = 0;
            const stamp = entry.value_ptr;
            if (stamp.* >= gen) {
                // Second arrival: this statement is the head of a shared tail.
                // Record it so the sharing mark can be propagated to every
                // downstream statement before final candidate eligibility.
                if (stamp.* == gen) {
                    try self.scratch.shared_heads.append(gpa, item.stmt);
                    stamp.* = gen + 1;
                }
                continue;
            }
            stamp.* = gen;

            const stmt = self.store.getCFStmt(item.stmt);
            if (stmt == .join) {
                const s = stmt.join;
                try self.joins.put(s.id, .{ .params = s.params, .body = s.body });
            } else if (stmt == .ret) {
                try self.scratch.rets.append(gpa, item.stmt);
            }

            try self.processStmt(item.stmt, item.edge, stmt);
            if (self.bail) return;

            switch (stmt) {
                .join => |s| {
                    // Pushed in reverse pop order: body is processed first.
                    try work.append(gpa, .{ .stmt = s.remainder, .edge = .{ .join_remainder = item.stmt } });
                    try work.append(gpa, .{ .stmt = s.body, .edge = .{ .join_body = item.stmt } });
                },
                .switch_stmt => |s| {
                    if (s.continuation) |continuation| {
                        try work.append(gpa, .{ .stmt = continuation, .edge = .{ .switch_continuation = item.stmt } });
                    }
                    try work.append(gpa, .{ .stmt = s.default_branch, .edge = .{ .switch_default = item.stmt } });
                    const branches = self.store.getCFSwitchBranches(s.branches);
                    var i = branches.len;
                    while (i > 0) {
                        i -= 1;
                        try work.append(gpa, .{ .stmt = GuardedList.at(branches, i).body, .edge = .{ .switch_branch = .{ .stmt = item.stmt, .index = @intCast(i) } } });
                    }
                },
                .switch_initialized_payload => |s| {
                    try work.append(gpa, .{ .stmt = s.uninitialized_branch, .edge = .{ .initialized_payload_branch = .{ .stmt = item.stmt, .initialized = false } } });
                    try work.append(gpa, .{ .stmt = s.initialized_branch, .edge = .{ .initialized_payload_branch = .{ .stmt = item.stmt, .initialized = true } } });
                },
                .str_match => |s| {
                    try work.append(gpa, .{ .stmt = s.on_miss, .edge = .{ .str_match_miss = item.stmt } });
                    try work.append(gpa, .{ .stmt = s.on_match, .edge = .{ .str_match_hit = item.stmt } });
                },
                .str_match_set => |s| {
                    try work.append(gpa, .{ .stmt = s.on_miss, .edge = .{ .str_match_set_miss = item.stmt } });
                    const arms = self.store.getStrMatchArms(s.arms);
                    var i = arms.len;
                    while (i > 0) {
                        i -= 1;
                        try work.append(gpa, .{ .stmt = GuardedList.at(arms, i).on_match, .edge = .{ .str_match_set_arm = .{ .stmt = item.stmt, .index = @intCast(i) } } });
                    }
                },
                .jump, .ret, .crash, .expect_err, .runtime_error, .comptime_exhaustiveness_failed => {},
                inline .assign_ref, .assign_literal, .init_uninitialized, .assign_call, .assign_call_erased, .assign_packed_erased_fn, .assign_low_level, .assign_list, .assign_struct, .assign_tag, .store_struct, .store_tag, .set_local, .dyn, .debug, .expect, .incref, .decref, .decref_if_initialized, .free => |s| {
                    try work.append(gpa, .{ .stmt = s.next, .edge = .{ .stmt_next = item.stmt } });
                },
            }
        }
    }

    /// A shared tail head makes every reachable descendant shared for the
    /// purpose of TRMC/TCE rewrites. Direct in-degree is not enough: if two
    /// branches point at `a` and `a.next` is `b`, then mutating `b` still
    /// changes both branch paths even though only `a` points directly at `b`.
    fn propagateSharedTails(self: *Detection) ResourceError!void {
        const gpa = self.scratch.gpa;
        const work = &self.scratch.shared_work;
        const stamps = &self.scratch.stamps;
        const gen = self.scratch.generation;

        work.clearRetainingCapacity();
        try work.appendSlice(gpa, self.scratch.shared_heads.items);

        while (work.pop()) |stmt_id| {
            const stamp = stamps.getPtr(stmt_id).?;
            if (stamp.* == gen + 2) continue;
            stamp.* = gen + 2;
            try body_clone.appendSuccessors(self.store, work, stmt_id, gpa);
        }
    }

    fn processStmt(self: *Detection, stmt_id: CFStmtId, edge: Edge, stmt: LIR.CFStmt) ResourceError!void {
        // Advance or invalidate every live candidate. A statement can be the
        // blessed next step for at most ONE candidate: when two candidates'
        // chains meet (e.g. `Node(build(a), v, build(b))` placing two cells in
        // one payload struct), the first claims the constructor and the others
        // see it as an ordinary use of their tracked cell and drop out—their
        // recursive calls remain real calls, exactly like the old Rust pass.
        var claimed = false;
        for (self.scratch.candidates.items) |*candidate| {
            if (candidate.state == .invalid) continue;
            if (!claimed and self.blessedTransition(candidate, stmt_id, edge, stmt)) {
                claimed = true;
                continue;
            }
            if (self.stmtTouchesChain(stmt, candidate)) {
                candidate.state = .invalid;
            }
        }

        // A self-call starts a new candidate (after the use checks above, so
        // its arguments invalidate any candidate locals they mention).
        if (stmt == .assign_call and stmt.assign_call.proc == self.proc_id and !stmt.assign_call.tail_call.isSite()) {
            if (self.scratch.candidates.items.len == max_candidates) {
                self.bail = true;
                return;
            }
            var candidate = Candidate{
                .state = .active,
                .chain = undefined,
                .chain_len = 0,
                .call_stmt = stmt_id,
                .call_edge = edge,
                .call_args = stmt.assign_call.args,
                .box_stmt = undefined,
                .head_local = undefined,
                .alias_stmts = undefined,
                .alias_edges = undefined,
                .alias_len = 0,
                .terminal_stmt = undefined,
            };
            _ = candidate.push(stmt.assign_call.target);
            try self.scratch.candidates.append(self.scratch.gpa, candidate);
        }
    }

    /// Returns true when `stmt` is the unique blessed next step for this
    /// candidate (and advances it).
    fn blessedTransition(self: *Detection, candidate: *Candidate, stmt_id: CFStmtId, edge: Edge, stmt: LIR.CFStmt) bool {
        switch (stmt) {
            .assign_low_level => |s| {
                if (candidate.state != .active) return false;
                if (s.op != .box_box) return false;
                const args = self.store.getLocalSpan(s.args);
                if (args.len != 1 or GuardedList.at(args, 0) != candidate.current()) return false;
                if (!self.eligible_trmc) return false;
                if (!self.isBoxOfRetLayout(s.target)) return false;
                if (!candidate.push(s.target)) {
                    candidate.state = .invalid;
                    return true;
                }
                candidate.box_stmt = stmt_id;
                candidate.state = .boxed;
                return true;
            },
            .assign_struct => |s| {
                if (candidate.state != .boxed) return false;
                var occurrences: usize = 0;
                const fields = self.store.getLocalSpan(s.fields);
                for (0..fields.len) |index| {
                    if (GuardedList.at(fields, index) == candidate.current()) occurrences += 1;
                }
                if (occurrences == 0) return false;
                if (occurrences > 1) {
                    // The cell may appear in a constructor exactly once; a
                    // duplicate would alias the hole.
                    candidate.state = .invalid;
                    return true;
                }
                if (!candidate.push(s.target)) {
                    candidate.state = .invalid;
                    return true;
                }
                candidate.state = .in_struct;
                return true;
            },
            .assign_tag => |s| {
                const payload = s.payload orelse return false;
                // The usual shape boxes into a payload struct; accept the cell
                // as a direct payload defensively.
                if (candidate.state != .in_struct and candidate.state != .boxed) return false;
                if (payload != candidate.current()) return false;
                if (!self.isRetLayoutLocal(s.target)) {
                    candidate.state = .invalid;
                    return true;
                }
                if (!candidate.push(s.target)) {
                    candidate.state = .invalid;
                    return true;
                }
                candidate.head_local = s.target;
                candidate.state = .tagged;
                return true;
            },
            .assign_ref => |s| {
                if (candidate.state != .tagged) return false;
                const source = if (s.op.kind == .local)
                    s.op.source
                else if (s.op.kind == .nominal)
                    s.op.source
                else if (s.op.kind == .list_reinterpret)
                    s.op.source
                else
                    return false;
                if (source != candidate.current()) return false;
                if (candidate.alias_len == max_alias_stmts or !candidate.push(s.target)) {
                    candidate.state = .invalid;
                    return true;
                }
                candidate.alias_stmts[candidate.alias_len] = stmt_id;
                candidate.alias_edges[candidate.alias_len] = edge;
                candidate.alias_len += 1;
                return true;
            },
            .ret => |s| {
                if (s.value != candidate.current()) return false;
                return confirmAtTerminal(candidate, stmt_id);
            },
            .jump => |s| {
                if (!self.returnsLocal(s.target, candidate.current())) return false;
                return confirmAtTerminal(candidate, stmt_id);
            },
            .init_uninitialized,
            .assign_literal,
            .assign_call,
            .assign_call_erased,
            .assign_packed_erased_fn,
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
            .crash,
            => return false,
        }
    }

    fn confirmAtTerminal(candidate: *Candidate, stmt_id: CFStmtId) bool {
        switch (candidate.state) {
            .active => {
                candidate.terminal_stmt = stmt_id;
                // Plain tails require the producer's exact continuation proof.
                // A result-use chain alone does not exclude intervening effects.
                candidate.state = .invalid;
                return true;
            },
            .tagged => {
                candidate.terminal_stmt = stmt_id;
                candidate.state = .confirmed_construct;
                return true;
            },
            // Returning a half-built chain (the bare cell or payload struct)
            // is not a use we can rewrite.
            .boxed, .in_struct => {
                candidate.state = .invalid;
                return true;
            },
            .confirmed_construct, .invalid => return false,
        }
    }

    fn isBoxOfRetLayout(self: *const Detection, local: LocalId) bool {
        const local_layout = self.layouts.getLayout(self.store.getLocal(local).layout_idx);
        if (local_layout.tag != .box) return false;
        const inner = self.layouts.getLayout(local_layout.getIdx());
        const ret_layout = self.layouts.getLayout(self.store.getProcSpecImmediate(self.proc_id).ret_layout);
        return inner.eql(ret_layout);
    }

    fn isRetLayoutLocal(self: *const Detection, local: LocalId) bool {
        const local_layout = self.layouts.getLayout(self.store.getLocal(local).layout_idx);
        const ret_layout = self.layouts.getLayout(self.store.getProcSpecImmediate(self.proc_id).ret_layout);
        return local_layout.eql(ret_layout);
    }

    /// Any read of a chain local (or write over one mid-chain) outside the
    /// blessed transitions permanently invalidates the candidate.
    fn stmtTouchesChain(self: *const Detection, stmt: LIR.CFStmt, candidate: *const Candidate) bool {
        switch (stmt) {
            // Initializing or overwriting a tracked local would corrupt the
            // chain, so those writes disqualify like reads do.
            .init_uninitialized => |s| if (candidate.chainContains(s.target)) return true,
            .set_local => |s| if (candidate.chainContains(s.target)) return true,
            // A string match binds views into its source and its arms are
            // not blessed transitions, so it always ends the candidate.
            .str_match, .str_match_set => return true,
            .assign_ref,
            .assign_literal,
            .assign_call,
            .assign_call_erased,
            .assign_packed_erased_fn,
            .assign_low_level,
            .assign_list,
            .dyn,
            .assign_struct,
            .assign_tag,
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
            .join,
            .jump,
            .ret,
            .crash,
            => {},
        }
        var probe: ChainProbe = .{ .candidate = candidate };
        body_clone.forEachStmtRead(self.store, stmt, &probe, ChainProbe.note);
        return probe.hit;
    }

    const ChainProbe = struct {
        candidate: *const Candidate,
        hit: bool = false,

        fn note(probe: *ChainProbe, local: LocalId) void {
            if (probe.candidate.chainContains(local)) probe.hit = true;
        }
    };

    fn invalidateSharedRewriteCandidates(self: *Detection) void {
        for (self.scratch.candidates.items) |*candidate| {
            switch (candidate.state) {
                .confirmed_construct => {},
                .active, .boxed, .in_struct, .tagged, .invalid => continue,
            }
            if (self.candidateTouchesSharedRewritePath(candidate)) {
                candidate.state = .invalid;
            }
        }
    }

    fn candidateTouchesSharedRewritePath(self: *const Detection, candidate: *const Candidate) bool {
        if (self.edgeOwnerIsShared(candidate.call_edge)) return true;
        if (self.isSharedPath(candidate.call_stmt)) return true;
        if (self.isSharedPath(candidate.terminal_stmt)) return true;

        if (candidate.state == .confirmed_construct) {
            if (self.isSharedPath(candidate.box_stmt)) return true;
            for (
                candidate.alias_stmts[0..candidate.alias_len],
                candidate.alias_edges[0..candidate.alias_len],
            ) |alias_stmt, alias_edge| {
                if (self.edgeOwnerIsShared(alias_edge)) return true;
                if (self.isSharedPath(alias_stmt)) return true;
            }
        }

        return false;
    }

    fn edgeOwnerIsShared(self: *const Detection, edge: Edge) bool {
        return switch (edge) {
            .proc_body => false,
            .stmt_next => |stmt| self.isSharedPath(stmt),
            .join_body => |stmt| self.isSharedPath(stmt),
            .join_remainder => |stmt| self.isSharedPath(stmt),
            inline .switch_branch, .initialized_payload_branch, .str_match_set_arm => |info| self.isSharedPath(info.stmt),
            .switch_default => |stmt| self.isSharedPath(stmt),
            .switch_continuation => |stmt| self.isSharedPath(stmt),
            .str_match_hit, .str_match_miss, .str_match_set_miss => |stmt| self.isSharedPath(stmt),
        };
    }

    fn isSharedPath(self: *const Detection, stmt_id: CFStmtId) bool {
        return (self.scratch.stamps.get(stmt_id) orelse 0) >= self.scratch.generation + 1;
    }

    /// Debug check, run just before transforming: candidate eligibility must
    /// have rejected every path-specific rewrite that touches a shared tail.
    /// Epilogue-rewritten rets are exempt: that rewrite is uniform for every
    /// path reaching them.
    fn assertRewrittenStmtsUnshared(self: *const Detection) void {
        for (self.scratch.candidates.items) |candidate| {
            switch (candidate.state) {
                .confirmed_construct => {},
                .active, .boxed, .in_struct, .tagged, .invalid => continue,
            }
            if (self.candidateTouchesSharedRewritePath(&candidate)) {
                invariant(
                    "TRMC invariant violated: candidate reached transform after touching a shared rewrite path",
                    .{},
                );
            }
        }
    }
};

// ═══════════════════════════════════════════════════════════════════════════
// Transform
// ═══════════════════════════════════════════════════════════════════════════

/// Origin of a statement this pass produces for, or in place of, `anchor`.
fn trmcOrigin(anchor: LIR.StmtOrigin) LIR.StmtOrigin {
    var origin = anchor;
    origin.kind = .trmc;
    return origin;
}

const Transform = struct {
    gpa: Allocator,
    store: *LirStore,
    layouts: *const layout_mod.Store,
    proc_id: LIR.LirProcSpecId,
    detection: *const Detection,
    /// Every local created by the transform, merged into frame_locals at the end.
    new_locals: *std.ArrayList(LocalId),
    /// Scratch copy of the original proc arg locals; they become loop params.
    old_args: []const LocalId,
    join_id: JoinPointId,
    /// Movement state is indexed only for parameters of this procedure.
    move_targets: *collections.DenseMap(LocalId, usize),
    moves: *std.ArrayList(LoopMove),
    ready_moves: *std.ArrayList(usize),
    hole: LocalId = undefined,
    head: LocalId = undefined,
    /// Per loop parameter, whether every tail site passes it back unchanged
    /// (`carriedLoopParams`); empty when the loop carries every parameter.
    invariant_params: []bool = &.{},

    fn init(gpa: Allocator, store: *LirStore, layouts: *const layout_mod.Store, proc_id: LIR.LirProcSpecId, detection: *const Detection, loop: JoinPointId) Transform {
        return .{
            .gpa = gpa,
            .store = store,
            .layouts = layouts,
            .proc_id = proc_id,
            .detection = detection,
            .new_locals = &detection.scratch.new_locals,
            .moves = &detection.scratch.moves,
            .ready_moves = &detection.scratch.ready_moves,
            .old_args = &.{},
            .move_targets = &detection.scratch.move_targets,
            .join_id = loop,
        };
    }

    fn deinit(self: *Transform) void {
        self.move_targets.clearRetainingCapacity();
        self.gpa.free(self.invariant_params);
    }

    fn copyArgs(self: *Transform, span: LIR.LocalSpan) ResourceError!void {
        const args = self.store.getLocalSpan(span);
        const buffer = &self.detection.scratch.old_args;
        try buffer.ensureTotalCapacity(self.gpa, args.len);
        for (0..args.len) |index| buffer.appendAssumeCapacity(GuardedList.at(args, index));
        self.old_args = buffer.items;
    }

    /// The locals the loop carries: the producer's (`LIR.TailCalls.params`),
    /// or else the procedure's arguments.
    fn loopParams(self: *const Transform) LIR.LocalSpan {
        const proc = self.store.getProcSpecImmediate(self.proc_id);
        if (proc.tail_calls.get()) |sites| if (sites.params.len != 0) return sites.params;
        return proc.args;
    }

    fn addLocal(self: *Transform, layout_idx: layout_mod.Idx) ResourceError!LocalId {
        const id = try self.store.addLocal(.{ .layout_idx = layout_idx });
        try self.new_locals.append(self.gpa, id);
        return id;
    }

    fn applyTrmc(self: *Transform) ResourceError!void {
        self.store.shapes.loop = true;
        const proc = self.store.getProcSpec(self.proc_id);
        const ret_layout = proc.ret_layout;
        try self.copyArgs(self.loopParams());

        const ptr_ret = self.layouts.getPtr(ret_layout).?;
        self.hole = try self.addLocal(ptr_ret);
        self.head = try self.addLocal(ptr_ret);
        const initial = try self.addLocal(ptr_ret);
        try self.initLoopMoves(self.hole);

        // Rewrite every original ret into the hole-fill epilogue. Confirmed
        // site terminals (which may be rets in hand-built shapes) are excluded:
        // they become loop-backs below.
        for (self.detection.scratch.rets.items) |ret_stmt| {
            if (self.isSiteTerminal(ret_stmt)) continue;
            try self.rewriteRetEpilogue(ret_stmt, ret_layout);
        }

        for (self.detection.scratch.candidates.items) |*candidate| {
            switch (candidate.state) {
                .confirmed_construct => try self.rewriteConstructSite(candidate, ptr_ret),
                .active, .boxed, .in_struct, .tagged, .invalid => {},
            }
        }

        try self.rewriteTailSites();
        try self.installWrapper(true, initial);
    }

    fn applyTce(self: *Transform) ResourceError!void {
        self.store.shapes.loop = true;
        try self.copyArgs(self.loopParams());
        try self.initLoopMoves(null);

        const carried = try self.carriedLoopParams();
        try self.rewriteTailSites();
        try self.installTceLoop(carried);
    }

    /// The loop parameters some tail site passes a different value. A
    /// parameter every tail site passes back unchanged keeps its value for
    /// the whole loop, so it stays the plain local it is rather than a join
    /// parameter, which would carry an ownership unit of its own into every
    /// iteration and so could not stay borrowed.
    fn carriedLoopParams(self: *Transform) ResourceError!LIR.LocalSpan {
        // A local bound exactly once to another by `ref.local` is that
        // local's value, so a tail site may pass a parameter back through
        // such an alias.
        var alias_sources = std.AutoHashMapUnmanaged(u32, OptionalLocal).empty;
        defer alias_sources.deinit(self.gpa);
        var walk = try body_clone.ReachableStmts.initWithAllocator(self.store, self.store.getProcSpecImmediate(self.proc_id).body.get().?, self.gpa);
        defer walk.deinit();
        while (try walk.next()) |stmt_id| {
            const stmt = self.store.getCFStmt(stmt_id);
            var defs = DefCollector{ .gpa = self.gpa, .sources = &alias_sources, .source = if (stmt == .assign_ref and stmt.assign_ref.op.kind == .local) stmt.assign_ref.op.source else null };
            body_clone.forEachStmtDef(self.store, stmt, &defs, DefCollector.note);
            if (defs.failure) |err| return err;
        }
        var carried = std.ArrayList(LocalId).empty;
        defer carried.deinit(self.gpa);
        self.invariant_params = try self.gpa.alloc(bool, self.old_args.len);
        @memset(self.invariant_params, true);
        for (self.old_args, 0..) |param, position| {
            // A parameter the body binds again does not keep its value.
            if (alias_sources.contains(@backingInt(param))) {
                self.invariant_params[position] = false;
                try carried.append(self.gpa, param);
                continue;
            }
            var site: ?CFStmtId = if (self.store.getProcSpecImmediate(self.proc_id).tail_calls.get()) |sites| sites.head else null;
            const changed = while (site) |id| {
                const call = self.store.getCFStmtImmediate(id).assign_call;
                site = call.tail_call.next();
                var arg = GuardedList.at(self.store.getLocalSpan(call.args), position);
                var steps: usize = 0;
                while (arg != param and steps <= alias_sources.count()) : (steps += 1) {
                    arg = (alias_sources.get(@backingInt(arg)) orelse break).get() orelse break;
                }
                if (arg != param) break true;
            } else false;
            if (changed) {
                self.invariant_params[position] = false;
                try carried.append(self.gpa, param);
            }
        }
        return self.store.addLocalSpan(carried.items);
    }

    const OptionalLocal = collections.OptionalId(LocalId);

    /// Records each defined local's `ref.local` source, or none for a local
    /// with another definition.
    const DefCollector = struct {
        gpa: Allocator,
        sources: *std.AutoHashMapUnmanaged(u32, OptionalLocal),
        source: ?LocalId,
        failure: ?Allocator.Error = null,

        fn note(self: *DefCollector, local: LocalId) void {
            const slot = self.sources.getOrPut(self.gpa, @backingInt(local)) catch |err| {
                self.failure = err;
                return;
            };
            slot.value_ptr.* = if (slot.found_existing or self.source == null) .none else .of(self.source.?);
        }
    };

    fn isSiteTerminal(self: *const Transform, stmt_id: CFStmtId) bool {
        for (self.detection.scratch.candidates.items) |candidate| {
            switch (candidate.state) {
                .confirmed_construct => {
                    if (candidate.terminal_stmt == stmt_id) return true;
                },
                .active, .boxed, .in_struct, .tagged, .invalid => {},
            }
        }
        return false;
    }

    /// `ret v` becomes: write v through the hole, load the head, return it.
    fn rewriteRetEpilogue(self: *Transform, ret_stmt: CFStmtId, ret_layout: layout_mod.Idx) ResourceError!void {
        const value = self.store.getCFStmtImmediate(ret_stmt).ret.value;
        const origin = trmcOrigin(self.store.stmtOrigin(ret_stmt));

        const final = try self.addLocal(ret_layout);
        const st = try self.addLocal(.zst);
        const ret_final = try self.store.addCFStmt(.{ .ret = .{ .value = final } }, origin);
        const load = try self.store.addLowLevelStmt(final, .ptr_load, &.{self.head}, ret_final, origin);
        const store_args = try self.store.addLocalSpan(&.{ self.hole, value });
        try self.store.replaceCFStmt(ret_stmt, .{ .assign_low_level = .{
            .target = st,
            .op = .ptr_store,
            .rc_effect = try self.store.addRcEffect(LowLevelOp.ptr_store.rcEffect()),
            .args = store_args,
            .next = load,
        } }, origin);
    }

    fn rewriteConstructSite(self: *Transform, candidate: *const Candidate, ptr_ret: layout_mod.Idx) ResourceError!void {
        // 1. Splice out the recursive call.
        self.unlink(candidate.call_edge, self.nextOf(candidate.call_stmt));

        // 2. The heap cell is now allocated empty (and zeroed, so its own box
        //    fields read as null holes) instead of copying the call result in.
        const empty_args = try self.store.addLocalSpan(&.{});
        const box_origin = trmcOrigin(self.store.stmtOrigin(candidate.box_stmt));
        const cell = blk: {
            var alloc = self.store.getCFStmtImmediate(candidate.box_stmt).assign_low_level;
            alloc.op = .box_alloc_zeroed;
            alloc.rc_effect = try self.store.addRcEffect(LowLevelOp.box_alloc_zeroed.rcEffect());
            alloc.args = empty_args;
            try self.store.replaceCFStmt(candidate.box_stmt, .{ .assign_low_level = alloc }, box_origin);
            break :blk alloc.target;
        };

        // 3. Peephole: take the next hole pointer right after the allocation
        //    so the constructor below is the cell's last use (sets up the ARC
        //    transfer-into-constructor follow-up).
        const next_hole = try self.addLocal(ptr_ret);
        const cast = try self.store.addCFStmt(.{ .assign_low_level = .{
            .target = next_hole,
            .op = .ptr_cast,
            .rc_effect = try self.store.addRcEffect(LowLevelOp.ptr_cast.rcEffect()),
            .args = try self.store.addLocalSpan(&.{cell}),
            .next = self.nextOf(candidate.box_stmt),
        } }, box_origin);
        self.setNext(candidate.box_stmt, cast);

        // 4. Unlink the alias hops on this path: the store below uses the
        //    chain head directly, and a surviving alias of the stored node
        //    would make ARC retain it with no consumer (a leak per iteration).
        //    Reverse order keeps each recorded predecessor edge valid.
        var i = candidate.alias_len;
        while (i > 0) {
            i -= 1;
            self.unlink(candidate.alias_edges[i], self.nextOf(candidate.alias_stmts[i]));
        }

        // 5. The terminal becomes: fill the current hole with the node value,
        //    thread the args + new hole, and loop.
        const st = try self.addLocal(.zst);
        const terminal_origin = trmcOrigin(self.store.stmtOrigin(candidate.terminal_stmt));
        const loop_back = try self.buildLoopBack(candidate.call_args, .{ .target = self.hole, .value = next_hole }, null, trmcOrigin(self.store.stmtOrigin(candidate.call_stmt)));
        const store_args = try self.store.addLocalSpan(&.{ self.hole, candidate.head_local });
        try self.store.replaceCFStmt(candidate.terminal_stmt, .{ .assign_low_level = .{
            .target = st,
            .op = .ptr_store,
            .rc_effect = try self.store.addRcEffect(LowLevelOp.ptr_store.rcEffect()),
            .args = store_args,
            .next = loop_back,
        } }, terminal_origin);
    }

    fn rewriteTailSites(self: *Transform) ResourceError!void {
        var site: ?CFStmtId = if (self.store.getProcSpecImmediate(self.proc_id).tail_calls.get()) |sites| sites.head else null;
        while (site) |id| {
            const call = self.store.getCFStmtImmediate(id).assign_call;
            site = call.tail_call.next();
            // Every incoming reference reaches the same replacement. The
            // shared return continuation remains available to other paths.
            const loop_back = try self.buildLoopBack(call.args, null, id, trmcOrigin(self.store.stmtOrigin(id)));
            std.debug.assert(loop_back == id);
        }
    }

    const ExtraParamWrite = struct { target: LocalId, value: LocalId };

    fn initLoopMoves(self: *Transform, extra: ?LocalId) ResourceError!void {
        for (self.old_args) |param| try self.addLoopMoveTarget(param);
        // The generated hole can be far from the original argument IDs. Keep
        // its single index explicit instead of spanning that gap in the ID map.
        if (extra) |param| try self.moves.append(self.gpa, .{ .target = param });
    }

    fn addLoopMoveTarget(self: *Transform, param: LocalId) ResourceError!void {
        try self.move_targets.putNoClobber(param, self.moves.items.len);
        try self.moves.append(self.gpa, .{ .target = param });
    }

    /// Schedule simultaneous parameter writes in linear time. A destination
    /// can be overwritten once no pending move reads it. After those moves
    /// drain, the remaining components are disjoint cycles, each requiring
    /// just one temporary. Identity writes are omitted, including the hole
    /// preserved by an ordinary tail site inside a TRMC procedure.
    fn buildLoopBack(self: *Transform, call_args: LIR.LocalSpan, extra: ?ExtraParamWrite, reuse_head: ?CFStmtId, origin: LIR.StmtOrigin) ResourceError!CFStmtId {
        const args = self.store.getLocalSpan(call_args);
        std.debug.assert(args.len == self.old_args.len);
        const moves = self.moves.items;
        for (moves) |*move| {
            move.source = move.target;
            move.source_index = null;
            move.readers = 0;
            move.pending = false;
        }
        // A parameter the loop does not carry keeps its value: its site
        // argument is the same value under another name.
        for (moves[0..args.len], 0..) |*move, index| {
            if (index < self.invariant_params.len and self.invariant_params[index]) continue;
            move.source = GuardedList.at(args, index);
        }
        if (extra) |write| {
            const move = &moves[args.len];
            std.debug.assert(move.target == write.target);
            move.source = write.value;
        }
        for (moves) |*move| {
            if (move.source == move.target) continue;
            move.pending = true;
            move.source_index = if (moves.len > args.len and move.source == moves[args.len].target)
                args.len
            else
                self.move_targets.get(move.source);
            if (move.source_index) |index| moves[index].readers += 1;
        }
        self.ready_moves.clearRetainingCapacity();
        for (moves, 0..) |move, index| {
            if (move.pending and move.readers == 0) try self.ready_moves.append(self.gpa, index);
        }

        var first: ?CFStmtId = reuse_head;
        var last: ?CFStmtId = null;
        while (self.ready_moves.pop()) |index| {
            const move = &moves[index];
            try self.appendLoopBackStmt(&first, &last, origin, .{ .set_local = .{
                .target = move.target,
                .value = move.source,
                .mode = .initialize_join_param,
                .next = undefined,
            } });
            move.pending = false;
            if (move.source_index) |source_index| {
                const source = &moves[source_index];
                source.readers -= 1;
                if (source.pending and source.readers == 0) try self.ready_moves.append(self.gpa, source_index);
            }
        }

        for (moves, 0..) |move, start| {
            if (!move.pending) continue;
            const tmp = try self.addLocal(self.store.getLocal(move.target).layout_idx);
            try self.appendLoopBackStmt(&first, &last, origin, .{ .assign_ref = .{
                .target = tmp,
                .op = .local(move.target),
                .next = undefined,
            } });
            var index = start;
            while (true) {
                const cycle_move = &moves[index];
                std.debug.assert(cycle_move.pending and cycle_move.readers == 1);
                const source_index = cycle_move.source_index.?;
                try self.appendLoopBackStmt(&first, &last, origin, .{ .set_local = .{
                    .target = cycle_move.target,
                    .value = if (source_index == start) tmp else cycle_move.source,
                    .mode = .initialize_join_param,
                    .next = undefined,
                } });
                cycle_move.pending = false;
                if (source_index == start) break;
                index = source_index;
            }
        }
        try self.appendLoopBackStmt(&first, &last, origin, .{ .jump = .{ .target = self.join_id } });
        return first.?;
    }

    fn appendLoopBackStmt(self: *Transform, first: *?CFStmtId, last: *?CFStmtId, origin: LIR.StmtOrigin, stmt: LIR.CFStmt) ResourceError!void {
        // Ordinary tail sites already own a head row. Emit into it directly,
        // avoiding an unreachable copy.
        if (last.* == null) {
            if (first.*) |id| {
                try self.store.replaceCFStmt(id, stmt, origin);
                last.* = id;
                return;
            }
        }
        const id = try self.store.addCFStmt(stmt, origin);
        if (last.*) |previous| self.setNext(previous, id) else first.* = id;
        last.* = id;
    }

    /// Wrap the (rewritten) body in the loop join and re-point the proc at
    /// fresh argument locals; the original args become the join params.
    fn installWrapper(self: *Transform, comptime is_trmc: bool, initial: LocalId) ResourceError!void {
        if (self.loopEntry() != null) return self.installWrapperAtEntry(is_trmc, initial);
        // Producer loop parameters are copied from the arguments at entry
        // statements, so a loop without an entry carries the arguments.
        std.debug.assert(self.loopParams().start == self.store.getProcSpecImmediate(self.proc_id).args.start);
        const old_body = self.store.getProcSpecImmediate(self.proc_id).body.get().?;
        const origin = trmcOrigin(self.store.stmtOrigin(old_body));

        const fresh = try self.gpa.alloc(LocalId, self.old_args.len);
        defer self.gpa.free(fresh);
        for (self.old_args, fresh) |old_arg, *fresh_arg| {
            fresh_arg.* = try self.addLocal(self.store.getLocal(old_arg).layout_idx);
        }

        // Entry chain (built backward): [alloca initial;] set params; jump J.
        var current = try self.store.addCFStmt(.{ .jump = .{ .target = self.join_id } }, origin);
        if (is_trmc) {
            current = try self.store.addCFStmt(.{ .set_local = .{
                .target = self.head,
                .value = initial,
                .mode = .initialize_join_param,
                .next = current,
            } }, origin);
            current = try self.store.addCFStmt(.{ .set_local = .{
                .target = self.hole,
                .value = initial,
                .mode = .initialize_join_param,
                .next = current,
            } }, origin);
        }
        var i = self.old_args.len;
        while (i > 0) {
            i -= 1;
            current = try self.store.addCFStmt(.{ .set_local = .{
                .target = self.old_args[i],
                .value = fresh[i],
                .mode = .initialize_join_param,
                .next = current,
            } }, origin);
        }
        if (is_trmc) {
            current = try self.store.addLowLevelStmt(initial, .ptr_alloca, &.{}, current, origin);
        }

        const param_count = self.old_args.len + if (is_trmc) @as(usize, 2) else 0;
        const params = try self.gpa.alloc(LocalId, param_count);
        defer self.gpa.free(params);
        @memcpy(params[0..self.old_args.len], self.old_args);
        if (is_trmc) {
            params[self.old_args.len] = self.hole;
            params[self.old_args.len + 1] = self.head;
        }

        const join_stmt = try self.store.addCFStmt(.{ .join = .{
            .id = self.join_id,
            .params = try self.store.addLocalSpan(params),
            .body = old_body,
            .remainder = current,
        } }, origin);

        const fresh_span = try self.store.addLocalSpan(fresh);
        const frame_locals = try self.rebuildFrameLocals();
        const proc_ptr = self.store.getProcSpecPtr(self.proc_id);
        proc_ptr.args = fresh_span;
        proc_ptr.body = .some(join_stmt);
        proc_ptr.frame_locals = frame_locals;
        self.requireStackProbeIfNeeded(proc_ptr);
    }

    /// Plain TCE does not need a wrapper argument frame. The proc's existing
    /// argument locals are already the initial loop-carried values, so enter
    /// the join directly and only rewrite recursive sites to rebind params.
    fn installTceLoop(self: *Transform, params: LIR.LocalSpan) ResourceError!void {
        const proc = self.store.getProcSpecImmediate(self.proc_id);
        const loop_start = self.loopEntry() orelse proc.body.get().?;
        const origin = trmcOrigin(self.store.stmtOrigin(loop_start));
        const entry_jump = try self.store.addCFStmt(.{ .jump = .{ .target = self.join_id } }, origin);
        try self.installJoin(params, entry_jump, origin);

        const proc_ptr = self.store.getProcSpecPtr(self.proc_id);
        proc_ptr.frame_locals = try self.rebuildFrameLocals();
        self.requireStackProbeIfNeeded(proc_ptr);
    }

    /// The statement the producer begins the loop at when the statements
    /// before it run once per call (`LIR.TailCalls.entry`).
    fn loopEntry(self: *const Transform) ?CFStmtId {
        const sites = self.store.getProcSpecImmediate(self.proc_id).tail_calls.get() orelse return null;
        return sites.entry.get();
    }

    /// Install the loop's join where the loop begins, entered by `remainder`.
    /// At the body's first statement the join becomes the body; at a later
    /// entry statement the join takes that statement's place, and a copy of
    /// the statement begins the join's body, so the statements before it
    /// run once.
    fn installJoin(self: *Transform, params: LIR.LocalSpan, remainder: CFStmtId, origin: LIR.StmtOrigin) ResourceError!void {
        const entry = self.loopEntry() orelse {
            const old_body = self.store.getProcSpecImmediate(self.proc_id).body.get().?;
            const join_stmt = try self.store.addCFStmt(.{ .join = .{
                .id = self.join_id,
                .params = params,
                .body = old_body,
                .remainder = remainder,
            } }, origin);
            self.store.getProcSpecPtr(self.proc_id).body = .some(join_stmt);
            return;
        };
        const first = try self.store.addCFStmt(self.store.getCFStmt(entry), self.store.stmtOrigin(entry));
        const join_stmt: LIR.CFStmt = .{ .join = .{
            .id = self.join_id,
            .params = params,
            .body = first,
            .remainder = remainder,
        } };
        try self.store.replaceCFStmt(entry, join_stmt, origin);
        // Replacing a statement records no shapes; the loop's join is one
        // the procedure's shapes must admit to the join phases.
        self.store.noteStmtShapes(join_stmt);
    }

    /// TRMC's loop when it begins after the entry statements, which read
    /// the procedure's own parameters: those stay the procedure's
    /// parameters, and enter the loop as its first values, as in plain TCE.
    fn installWrapperAtEntry(self: *Transform, comptime is_trmc: bool, initial: LocalId) ResourceError!void {
        const entry = self.loopEntry().?;
        const origin = trmcOrigin(self.store.stmtOrigin(entry));
        var current = try self.store.addCFStmt(.{ .jump = .{ .target = self.join_id } }, origin);
        if (is_trmc) {
            current = try self.store.addCFStmt(.{ .set_local = .{
                .target = self.head,
                .value = initial,
                .mode = .initialize_join_param,
                .next = current,
            } }, origin);
            current = try self.store.addCFStmt(.{ .set_local = .{
                .target = self.hole,
                .value = initial,
                .mode = .initialize_join_param,
                .next = current,
            } }, origin);
            current = try self.store.addLowLevelStmt(initial, .ptr_alloca, &.{}, current, origin);
        }
        const param_count = self.old_args.len + if (is_trmc) @as(usize, 2) else 0;
        const params = try self.gpa.alloc(LocalId, param_count);
        defer self.gpa.free(params);
        @memcpy(params[0..self.old_args.len], self.old_args);
        if (is_trmc) {
            params[self.old_args.len] = self.hole;
            params[self.old_args.len + 1] = self.head;
        }
        try self.installJoin(try self.store.addLocalSpan(params), current, origin);

        const proc_ptr = self.store.getProcSpecPtr(self.proc_id);
        proc_ptr.frame_locals = try self.rebuildFrameLocals();
        self.requireStackProbeIfNeeded(proc_ptr);
    }

    fn requireStackProbeIfNeeded(self: *const Transform, proc: *LIR.LirProcSpec) void {
        // Lowering already accounted for the original frame, arguments, and
        // return layout. Only the locals introduced here can add a requirement.
        if (proc.stack_probe == .required) return;
        for (self.new_locals.items) |local| {
            if (LIR.layoutNeedsStackProbe(self.layouts, self.store.getLocal(local).layout_idx)) {
                proc.stack_probe = .required;
                return;
            }
        }
    }

    /// frame_locals must stay complete, unique, and sorted: the interpreter
    /// binary-searches it for every local in the proc.
    fn rebuildFrameLocals(self: *Transform) ResourceError!LIR.LocalSpan {
        const old_span = self.store.getProcSpecImmediate(self.proc_id).frame_locals;
        const old = self.store.getLocalSpan(old_span);
        if (builtin.mode == .debug) {
            var previous: ?LocalId = null;
            for (0..old.len) |index| {
                const local = GuardedList.at(old, index);
                if (previous) |prev| std.debug.assert(@backingInt(prev) < @backingInt(local));
                previous = local;
            }
            for (self.new_locals.items) |local| {
                if (previous) |prev| std.debug.assert(@backingInt(prev) < @backingInt(local));
                previous = local;
            }
        }
        if (self.new_locals.items.len == 0) return old_span;
        // Producers publish a sorted, unique inventory. addLocal allocates
        // monotonically above every existing ID, so concatenation preserves it.
        var merged = try std.ArrayList(LocalId).initCapacity(self.gpa, old.len + self.new_locals.items.len);
        defer merged.deinit(self.gpa);
        for (0..old.len) |index| merged.appendAssumeCapacity(GuardedList.at(old, index));
        merged.appendSliceAssumeCapacity(self.new_locals.items);
        return try self.store.addLocalSpan(merged.items);
    }

    fn nextOf(self: *const Transform, stmt_id: CFStmtId) CFStmtId {
        return body_clone.linearNext(self.store.getCFStmt(stmt_id));
    }

    fn setNext(self: *Transform, stmt_id: CFStmtId, next: CFStmtId) void {
        body_clone.setLinearNext(self.store.getCFStmtPtr(stmt_id), next);
    }

    fn unlink(self: *Transform, edge: Edge, replacement: CFStmtId) void {
        switch (edge) {
            .proc_body => self.store.getProcSpecPtr(self.proc_id).body = .some(replacement),
            .stmt_next => |pred| self.setNext(pred, replacement),
            .join_body => |join_stmt| self.store.getCFStmtPtr(join_stmt).join.body = replacement,
            .join_remainder => |join_stmt| self.store.getCFStmtPtr(join_stmt).join.remainder = replacement,
            .switch_branch => |info| {
                const span = self.store.getCFStmtImmediate(info.stmt).switch_stmt.branches;
                GuardedList.atPtr(self.store.getCFSwitchBranchesMut(span), info.index).body = replacement;
            },
            .switch_default => |switch_id| self.store.getCFStmtPtr(switch_id).switch_stmt.default_branch = replacement,
            .switch_continuation => |switch_id| self.store.getCFStmtPtr(switch_id).switch_stmt.continuation = replacement,
            .initialized_payload_branch => |info| {
                const switch_stmt = &self.store.getCFStmtPtr(info.stmt).switch_initialized_payload;
                if (info.initialized) {
                    switch_stmt.initialized_branch = replacement;
                } else {
                    switch_stmt.uninitialized_branch = replacement;
                }
            },
            .str_match_hit => |stmt| self.store.getCFStmtPtr(stmt).str_match.on_match = replacement,
            .str_match_miss => |stmt| self.store.getCFStmtPtr(stmt).str_match.on_miss = replacement,
            .str_match_set_arm => |info| {
                const arms = self.store.getCFStmtImmediate(info.stmt).str_match_set.arms;
                GuardedList.atPtr(self.store.getStrMatchArmsMut(arms), info.index).on_match = replacement;
            },
            .str_match_set_miss => |stmt| self.store.getCFStmtPtr(stmt).str_match_set.on_miss = replacement,
        }
    }
};

// ═══════════════════════════════════════════════════════════════════════════
// Debug output
// ═══════════════════════════════════════════════════════════════════════════

/// std.debug.print reaches stderr through std.Io.Threaded, which does not
/// compile for freestanding wasm. These build-option dumps are dev-only and
/// should not pull Io.Threaded into freestanding wasm builds.
fn debugPrint(comptime fmt: []const u8, args: anytype) void {
    if (comptime builtin.target.os.tag != .freestanding) {
        std.debug.print(fmt, args);
    }
}

fn dumpProc(store: *const LirStore, layouts: *const layout_mod.Store, proc_id: LIR.LirProcSpecId) void {
    var buffer: std.Io.Writer.Allocating = .init(store.allocator);
    defer buffer.deinit();
    debug_print.writeProc(store.allocator, store, layouts, proc_id, &buffer.writer) catch return;
    debugPrint("{s}", .{buffer.written()});
}
