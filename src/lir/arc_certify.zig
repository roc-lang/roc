//! Debug-only borrow certifier for ARC-complete LIR.
//!
//! The certifier re-checks emitted RC statements against the ownership rules
//! that ARC insertion is supposed to uphold, using only the emitted LIR and
//! the ARC-stage signature table:
//!
//! - every use of a refcounted local happens while its value is provably live
//!   (it carries an ownership unit, or it borrows from a value that does)
//! - every `decref`/`free` releases a unit that exists (no double-free, and
//!   never a release of a borrowed value)
//! - every ownership unit is released or transferred exactly once on every
//!   path (no leaks at `ret`, `crash`, or `runtime_error`)
//! - all jumps to one join point agree on which locals carry units, how local
//!   names alias one value, and where borrows take their liveness from
//!
//! Ownership units are tracked per value, not per local: a local-to-local
//! assignment makes both names share one value, and the RC statements on
//! either name act on that shared value's balance. Payload reads produce
//! fresh values that borrow from their source value. Aggregate construction
//! moves one unit per refcounted operand occurrence into the aggregate; the
//! emitted trailing increfs restore the operands' own units, so aggregate
//! consumption tolerates a transiently negative balance and relies on the
//! per-path terminal balance check to flag a missing restore.
//!
//! Conditional ownership is refined by explicit initialized-payload control
//! flow. The initialized edge promotes the payload to ordinary owned state;
//! the uninitialized edge removes its possible unit and binding. Keeping the
//! old condition on the initialized edge is both imprecise and non-convergent:
//! independent presence tests accumulate stale mode dimensions at later joins.
//!
//! ## Join points: dataflow fixpoint over a finite-height lattice
//!
//! Every jump into a join is summarized over the locals the join body reads
//! before rebinding (`summarizeForJoin`): per name, an ownership mode drawn
//! from `unbound`, `owned(units)`, `conditional_owned(cond, mask)`, or
//! `borrowed(anchor)`, plus the must-alias partition of the names (`repr`).
//! Rather than walking the body once per distinct summary—for a loop
//! carrying K refcounted mutable locals whose body merges and re-splits
//! their alias groups, the number of distinct partitions grows like the
//! Bell number of K (B(6) = 203, B(12) = 4.2 million; issue 9658 was a
//! valid program that outgrew the old per-summary enumeration cap)—
//! summaries are *joined* and the body is walked once per joined state
//! (`JoinGroup`, `absorbJoinSummary`):
//!
//! - Summaries agreeing on every name's mode (same class, same presence
//!   condition, same holder and payload proof) share one group. The group's
//!   partition is the meet (common refinement) of the members' partitions,
//!   and each fine class's balance is attributed from the members' class
//!   balances by constraint propagation (`meetGroupSummary`). A name's
//!   lender conjunction in the group is the union of the members'.
//! - Summaries whose modes disagree go to separate groups. This is the
//!   refinement rule: the abstraction splits exactly on entry-state modes
//!   real in-edges disagree about, so every group is witnessed by at least one real jump
//!   and a group-walk finding always corresponds to a real entry state. In
//!   the worst case this degenerates to one group per distinct summary—
//!   the pre-fixpoint exact behavior. No join discards a lender: discarding
//!   a borrowed value's lender would manufacture an invalid state no edge
//!   supplied. A proof with lenders stays separate from one without them, as
//!   do proofs with different holders or payload sources, regardless of the
//!   number of groups.
//!
//! A name with a lender union is live only while it is live under every
//! member. That is the shape of a selection between borrowed elements: the
//! selection stays valid while both sources live, and one group per arm would
//! multiply across consecutive selections. A union is taken only when it is
//! exact (`lenderUnionsAreExact`): the members share a partition and balances,
//! and every lender of a disagreeing name has one proof in both, so a dead
//! lender in the union is a dead lender in the member that named it. Any other
//! disagreement starts its own group.
//!
//! Why one walk under the group's meet partition covers every member
//! (soundness of the join): a member's entry state is the group state with
//! some fine classes merged, each merged class's balance the sum of its
//! parts (that is exactly the attribution constraint). Every certifier
//! check is monotone under that merge: a release through name x needs a
//! unit on x's fine class, and the merged class holds the sum of the fine
//! remainders, which stays >= any single part on every walk prefix; the
//! per-path terminal check demands all fine balances hit exactly zero, so
//! their sums do too; and a fine value that is live (a unit remaining, a
//! live borrow anchor, or a live holder chain) only gains liveness sources
//! when merged with more names' units. So a passing walk under the finer
//! partition implies a passing walk under any member's coarser one; the
//! transfer functions are monotone in the entry state, and the walked state
//! only moves down the refinement order as members arrive.
//!
//! Termination and re-walk bound: a group's partition strictly refines at
//! most (relevant locals - 1) times, each conditional cell's
//! may-already-released fact changes from false to true at most once, each
//! name's known variant is dropped at most once, each active discriminant
//! association is dropped at most once, each name's lender
//! conjunction grows at most (relevant locals - 1) times, and an immortal
//! value's balance only falls until a mortal value takes its place. A group is
//! re-walked only for one of those strict changes, so the lattice height
//! replaces summary enumeration. Group *creation* is
//! bounded by
//! Dickson's lemma: mode vectors and partitions are finite, and among
//! groups sharing both, balance vectors of mortal values that keep growing
//! pointwise are reported as a per-iteration accumulation finding after
//! `balance_growth_finding_threshold` strictly-increasing witnesses (two
//! mode- and partition-identical entries with different balances cannot
//! both certify against the one shared body: every terminal path consumes a
//! fixed unit count, so divergent balances either fail a walk or are
//! shunted through jumps forever, which is unbounded refcount growth—a
//! leak either way).
//!
//! ## Lexical frames: summaries cover only what a join's region names
//!
//! An inner loop jumps back to every enclosing loop, so every enclosing
//! loop's state is relevant to it; summarizing all of it at every jump would
//! make a loop nest cost the square of its depth. A join's region is every
//! statement its body reaches without entering a nested join's body,
//! together with the regions of the joins nested in it. At an entry jump
//! (taken in a walk of the region holding the join's statement), the summary
//! covers only the relevant locals the region names; every other relevant
//! local is the arrival's frame. The summary domain is closed under aliasing
//! and provenance in both directions, so summarized values never share,
//! depend on, or support a frame value, and since the region never names a
//! frame local, the frame passes the whole region unchanged. Walks of the
//! body therefore track only the summarized part:
//!
//! - A jump leaving the region (to an enclosing join, or to a join whose
//!   statement sits outside the region) is recorded. The enclosing region
//!   replays it against each arrival's frame by merging in the walk's
//!   bindings of locals named outside the region, which is exactly the state
//!   the walk would have reached carrying that frame.
//! - A terminal inside the region requires every covered arrival's frame to
//!   be balanced already (the region cannot release it), and carries the
//!   same requirement out to the frames the arrival's own walk passes.
//! - A walk covers exactly the arrivals absorbed at or before the group
//!   version it started from: its entry state is the meet of those arrivals,
//!   so the argument above applies to each, and a replay never pairs a frame
//!   with a walk that did not certify its arrival.
//! - Records are deduplicated by the summary their target computes for them.
//!   Every later step merges in only frames, independent of the record's
//!   values, so records their target cannot distinguish have the same effect
//!   under every frame. Computing that summary also checks every unit the
//!   record carries reaches the target.
//! - Arrivals are deduplicated by their walk and frame summary. Versions
//!   only grow, so a walk covering a repeated arrival covers the earlier
//!   one too, and every replay or terminal check against the repeat is the
//!   earlier one's again. A chain of joins each forwarding to the previous
//!   one would otherwise collect one arrival per join below it at every
//!   level, costing the square of the chain's length.
//!
//! A unit carried through a region by a frame local is checked where that
//! local is summarized: at the enclosing region's jumps and terminals.
//!
//! The guaranteed property on a clean return: for every procedure—with no
//! unverified residue and no capacity escape—every emitted schedule
//! balances ownership on all paths: each unit is released or transferred
//! exactly once, nothing is used after its value dies, and no borrowed
//! value is released.
//!
//! Certification also checks the structural contract of erased-callable proc
//! arguments. This keeps the hidden capture/reuse ABI and its ownership marker
//! synchronized across every transform that clones or rewrites proc specs.
//!
//! A certification failure is a compiler bug in ARC insertion. The production
//! entry point panics in debug builds; release builds never run the certifier.

const std = @import("std");
const builtin = @import("builtin");
const base = @import("base");
const collections = @import("collections");
const core = @import("lir_core");
const layout_mod = @import("layout");
const rc_effect_rules = base.rc_effect_rules;
const arc_sig = @import("arc_sig.zig");
const body_clone = @import("body_clone.zig");
const ParamRecords = @import("param_records.zig");
const arc_dismantle = @import("arc_dismantle.zig");
const arc_read_slots = @import("arc_read_slots.zig");
const DirectCall = arc_read_slots.DirectCall;
const arc_solve = @import("arc_solve.zig");
const ArcSnapshot = @import("arc_state.zig").Snapshot;
const arc_liveness = @import("arc_liveness.zig");
const ClaimSet = @import("arc_claims.zig").Set;
const debug_print = @import("debug_print.zig");
const erased_owner = @import("erased_owner.zig");

const LIR = core.LIR;
const LirStore = core.LirStore;
const DynOps = core.DynOps;
const GuardedList = collections.GuardedList;
const Allocator = std.mem.Allocator;

/// Errors produced while certifying: allocation failure or a violation of
/// the ownership rules (a compiler bug in ARC insertion).
/// `Certification` is a positive finding: ARC insertion produced refcount-incorrect code
/// (a leak, a use-after-free, or a balance mismatch)—a real bug, so it aborts the build.
/// The certifier has no incompleteness escape hatch: every procedure is
/// verified to a fixpoint (see the join handling in `runSegment`), so a
/// clean return means every emitted RC schedule was checked.
pub const CertifyError = error{ OutOfMemory, Certification };

/// Deterministic balance reads for scaling tests through the compilation
/// pipeline. Sparse enumeration and constraint work are counted separately;
/// direct LIR tests can also observe work items through CertifierWorkStats.
pub var balance_queries_certified: u64 = 0;

/// Sparse ownership entries visited by settlement and boundary checks.
pub var ownership_entries_certified: u64 = 0;

/// Constraints constructed or updated while attributing join ownership.
pub var join_constraint_steps: u64 = 0;

/// Holds the first violation message for test inspection.
pub const Diagnostic = struct {
    buffer: [512]u8 = undefined,
    len: usize = 0,
    /// Local implicated by the violation, for failure-context dumps.
    context_local: ?LIR.LocalId = null,
    /// Proc containing the violation.
    context_proc: ?LIR.LirProcSpecId = null,
    /// Statement where the violation was detected.
    context_stmt: ?LIR.CFStmtId = null,
    /// Lender/holder chain of the dead value at the violation.
    chain: [8]ChainLink = undefined,
    chain_len: usize = 0,
    pub const ChainLink = struct {
        value: u32,
        origin: LIR.LocalId,
        balance: i32,
        holder: u32,
        always_live: bool,
        lender_count: usize,
    };

    pub fn message(self: *const Diagnostic) []const u8 {
        return self.buffer[0..self.len];
    }

    fn set(self: *Diagnostic, comptime fmt: []const u8, args: anytype) void {
        self.len = (std.fmt.bufPrint(&self.buffer, fmt, args) catch {
            self.len = self.buffer.len;
            return;
        }).len;
    }
};

/// Certifies every proc body in the store. Returns `error.Certification`
/// with `diag` filled on the first violation.
pub fn certifyStore(
    allocator: Allocator,
    store: *const LirStore,
    layouts: *const layout_mod.Store,
    sigs: arc_sig.SigTable,
    roots: []const LIR.LirProcSpecId,
    diag: *Diagnostic,
) CertifyError!void {
    return certifyStoreWithWorkStats(allocator, store, layouts, sigs, roots, diag, null);
}

/// Deterministic work counters used by certifier complexity regression tests.
/// Optional per-invocation counts for direct LIR certification tests.
const CertifierWorkStats = struct {
    work_items: usize = 0,
    conditional_payload_splits: usize = 0,
    /// Values the liveness walks look at.
    liveness_visits: usize = 0,
};

fn certifyStoreWithWorkStats(
    allocator: Allocator,
    store: *const LirStore,
    layouts: *const layout_mod.Store,
    sigs: arc_sig.SigTable,
    roots: []const LIR.LirProcSpecId,
    diag: *Diagnostic,
    work_stats: ?*CertifierWorkStats,
) CertifyError!void {
    try certifyProcAbiMetadata(allocator, store, layouts, diag);

    const rc_local = try arc_solve.computeLocalContainsRefcounted(allocator, store, layouts);
    defer allocator.free(rc_local);

    var maybe_uninitialized = try MaybeUninitializedConditions.init(allocator, store, diag);
    defer maybe_uninitialized.deinit();

    try certifyRcAtomicity(allocator, store, layouts, roots, diag);
    try certifyUniqueArgs(allocator, store, layouts, rc_local, sigs, diag);

    var certifier = Certifier.initStore(allocator, store, layouts, sigs, rc_local, &maybe_uninitialized, diag, work_stats);
    defer certifier.deinit();

    for (0..store.procSpecCount()) |index| {
        const proc_id: LIR.LirProcSpecId = @fromBackingInt(@intCast(@as(u32, @intCast(index))));
        const proc = store.getProcSpecImmediate(proc_id);
        const body = proc.arcBody() orelse continue;
        try certifier.certifyProc(proc_id, proc.*, body);
    }
}

/// Verifies the structural ownership contract of procedure arguments.
///
/// Every erased-callable entry has two hidden trailing arguments: an opaque
/// borrowed capture pointer followed by the nullable reuse pointer. The reuse
/// pointer is always an ARC-visible ownership input: its exact final-argument
/// local is recorded in `erased_reuse_arg` and has erased-callable layout, even
/// when the result has no reusable callable slot and a non-null input must be
/// decrefed. Internal Roc-ABI destination variants may also carry the marker,
/// so every non-null marker names a final erased-callable argument.
fn certifyProcAbiMetadata(
    allocator: Allocator,
    store: *const LirStore,
    layouts: *const layout_mod.Store,
    diag: *Diagnostic,
) CertifyError!void {
    for (0..store.procSpecCount()) |proc_index| {
        const proc_id: LIR.LirProcSpecId = @fromBackingInt(@intCast(@as(u32, @intCast(proc_index))));
        const proc = store.getProcSpec(proc_id);
        const args = store.getLocalSpan(proc.args);

        if (proc.erased_reuse_arg.get()) |marker| {
            if (GuardedList.borrowLen(args) == 0 or
                GuardedList.at(args, GuardedList.borrowLen(args) - 1) != marker)
            {
                diag.context_proc = proc_id;
                diag.set("proc={d}: erased reuse marker must name the final argument", .{proc_index});
                return error.Certification;
            }
            const marker_layout = store.getLocal(marker).layout_idx;
            if (layouts.getLayout(marker_layout).tag != .erased_callable) {
                diag.context_proc = proc_id;
                diag.set("proc={d}: marked erased reuse argument must have erased-callable layout", .{proc_index});
                return error.Certification;
            }
        }

        if (proc.abi == .erased_record) {
            // A `.boxy` erased worker receives the packed argument record as
            // its one explicit argument, besides its capture pointer and the
            // reuse input its ownership marker names, which come last. A
            // procedure another emission unit supplies has no parameters
            // here; that unit certifies them.
            if (!proc.external) {
                const capture_marker = proc.erased_capture_arg.get() orelse {
                    diag.context_proc = proc_id;
                    diag.set("proc={d}: erased-record capture argument must carry its marker", .{proc_index});
                    return error.Certification;
                };
                if (proc.erased_reuse_arg == .none) {
                    diag.context_proc = proc_id;
                    diag.set("proc={d}: erased-record reuse argument must carry its ownership marker", .{proc_index});
                    return error.Certification;
                }
                if (GuardedList.borrowLen(args) < 2 or GuardedList.at(args, GuardedList.borrowLen(args) - 2) != capture_marker) {
                    diag.context_proc = proc_id;
                    diag.set("proc={d}: erased-record capture argument must precede the reuse argument", .{proc_index});
                    return error.Certification;
                }
            }
            var explicit_args: usize = 0;
            for (0..GuardedList.borrowLen(args)) |index| {
                const arg = GuardedList.at(args, index);
                if (proc.erased_capture_arg != .none and arg == proc.erased_capture_arg.get().?) {
                    if (store.getLocal(arg).layout_idx != .opaque_ptr) {
                        diag.context_proc = proc_id;
                        diag.set("proc={d}: erased-record capture argument must have opaque-pointer layout", .{proc_index});
                        return error.Certification;
                    }
                    continue;
                }
                if (proc.erased_reuse_arg != .none and arg == proc.erased_reuse_arg.get().?) continue;
                explicit_args += 1;
            }
            if (explicit_args > 1 or proc.erased_call_args != .none) {
                diag.context_proc = proc_id;
                diag.set("proc={d}: erased-record ABI proc must take only its argument record", .{proc_index});
                return error.Certification;
            }
            continue;
        }
        if (proc.abi != .erased_callable) {
            if (proc.erased_call_args != .none) {
                diag.context_proc = proc_id;
                diag.set("proc={d}: ordinary Roc ABI proc carried an erased-call argument plan", .{proc_index});
                return error.Certification;
            }
            continue;
        }
        if (GuardedList.borrowLen(args) < 2) {
            diag.context_proc = proc_id;
            diag.set("proc={d}: erased-callable ABI requires trailing capture and reuse arguments", .{proc_index});
            return error.Certification;
        }

        const capture_arg = GuardedList.at(args, GuardedList.borrowLen(args) - 2);
        if (store.getLocal(capture_arg).layout_idx != .opaque_ptr) {
            diag.context_proc = proc_id;
            diag.set("proc={d}: erased-callable capture argument must have opaque-pointer layout", .{proc_index});
            return error.Certification;
        }

        if (proc.erased_reuse_arg == .none) {
            diag.context_proc = proc_id;
            diag.set("proc={d}: erased-callable reuse argument must carry its ownership marker", .{proc_index});
            return error.Certification;
        }

        const arg_plan = proc.erased_call_args.get() orelse {
            diag.context_proc = proc_id;
            diag.set("proc={d}: erased-callable ABI proc lacks an argument plan", .{proc_index});
            return error.Certification;
        };
        try certifyErasedCallArgsPlan(
            allocator,
            store,
            layouts,
            arg_plan,
            proc.args,
            GuardedList.borrowLen(args) - 2,
            diag,
        );
    }
}

fn certifyErasedCallArgsPlan(
    allocator: Allocator,
    store: *const LirStore,
    layouts: *const layout_mod.Store,
    plan_id: LIR.ErasedCallArgsPlanId,
    args_span: LIR.LocalSpan,
    explicit_count: usize,
    diag: *Diagnostic,
) CertifyError!void {
    if (@backingInt(plan_id) >= store.erasedCallArgsPlanCount()) {
        diag.set("erased-call argument plan index is out of bounds", .{});
        return error.Certification;
    }

    const args = store.getLocalSpan(args_span);
    if (explicit_count > GuardedList.borrowLen(args)) {
        diag.set("erased-call argument plan has more fields than the argument span", .{});
        return error.Certification;
    }
    const arg_layouts = try allocator.alloc(layout_mod.Idx, explicit_count);
    defer allocator.free(arg_layouts);
    for (0..explicit_count) |i| {
        arg_layouts[i] = store.getLocal(GuardedList.at(args, i)).layout_idx;
    }
    const expected_offsets = try allocator.alloc(u32, explicit_count);
    defer allocator.free(expected_offsets);
    const expected = layout_mod.erased_call_abi.plan(layouts, arg_layouts, expected_offsets);

    const actual = store.getErasedCallArgsPlan(plan_id);
    const actual_offsets = store.getErasedCallArgOffsets(actual);
    if (actual.size != expected.size or
        actual.alignment != expected.alignment or
        GuardedList.borrowLen(actual_offsets) != explicit_count)
    {
        diag.set("erased-call argument plan metrics do not match its arguments", .{});
        return error.Certification;
    }
    for (expected_offsets, 0..) |expected_offset, i| {
        if (GuardedList.at(actual_offsets, i) != expected_offset) {
            diag.set("erased-call argument plan offset {d} does not match its argument", .{i});
            return error.Certification;
        }
    }
}

/// Production wrapper: certifies and panics on violation. Callers gate this
/// behind debug builds; release builds never run the certifier.
/// Mirror of the host-visibility analysis: no single-thread RC statement may
/// name a local that is flow-connected to a host-visibility seed.
fn certifyRcAtomicity(
    allocator: Allocator,
    store: *const LirStore,
    layouts: *const layout_mod.Store,
    roots: []const LIR.LirProcSpecId,
    diag: *Diagnostic,
) CertifyError!void {
    var pinned = try arc_solve.computePinnedProcs(allocator, store, roots);
    defer pinned.deinit(allocator);
    var visible = try arc_solve.computeVisibility(allocator, store, layouts, &pinned);
    defer visible.deinit(allocator);

    for (0..store.cfStmtCount()) |stmt_index| {
        const stmt = store.getCFStmtImmediate(@fromBackingInt(@intCast(@as(u32, @intCast(stmt_index)))));
        const checked: struct { value: LIR.LocalId, atomicity: LIR.RcAtomicity } = if (stmt.* == .incref)
            .{ .value = stmt.incref.value, .atomicity = stmt.incref.atomicity }
        else if (stmt.* == .decref)
            .{ .value = stmt.decref.value, .atomicity = stmt.decref.atomicity }
        else if (stmt.* == .decref_if_initialized)
            .{ .value = stmt.decref_if_initialized.value, .atomicity = store.stmtRow(stmt.decref_if_initialized.data).atomicity }
        else if (stmt.* == .free)
            .{ .value = stmt.free.value, .atomicity = stmt.free.atomicity }
        else
            continue;
        if (checked.atomicity == .atomic) continue;
        const index = @backingInt(checked.value);
        if (index < visible.capacity() and visible.isSet(index)) {
            diag.set("stmt={d}: single-thread RC statement on host-visible local {d}", .{ stmt_index, index });
            return error.Certification;
        }
    }
}

/// Mirror of the born-unique analysis: every `assign_low_level` claiming a
/// check-free unique argument must name a position the op may runtime-check
/// and a local whose every definition is a unique birth—a fresh
/// allocation, a direct call whose callee's signature returns unique, a
/// pure same-value alias whose source is born unique, or a parameter the
/// containing proc's signature seeds born-unique. The balance and borrow
/// conditions behind the claim are enforced by the per-value certification;
/// this rule covers the unique-origin claim. Variants share all source
/// LocalIds while cloning the body statements, so origins are re-derived
/// per proc body and parameter seeds use that proc's signature.
fn certifyUniqueArgs(
    allocator: Allocator,
    store: *const LirStore,
    layouts: *const layout_mod.Store,
    rc_local: []const bool,
    sigs: arc_sig.SigTable,
    diag: *Diagnostic,
) CertifyError!void {
    var local_to_dense = try arc_solve.DenseLocalColumn.initFilled(allocator, store.localCount());
    defer local_to_dense.deinit(allocator);
    var dense_locals = std.ArrayList(LIR.LocalId).empty;
    defer dense_locals.deinit(allocator);
    var proc_stmts = std.ArrayList(LIR.CFStmtId).empty;
    defer proc_stmts.deinit(allocator);
    var order_scratch = try arc_solve.UseOrderScratch.init(allocator, store);
    defer order_scratch.deinit(allocator);

    const addLocal = struct {
        fn go(
            alloc: Allocator,
            rc: []const bool,
            mapping: *arc_solve.DenseLocalColumn,
            locals: *std.ArrayList(LIR.LocalId),
            local: LIR.LocalId,
        ) Allocator.Error!void {
            const raw = @backingInt(local);
            if (raw >= rc.len or !rc[raw] or mapping.isPresent(raw)) return;
            mapping.set(raw, @fromBackingInt(@as(u32, @intCast(locals.items.len))));
            try locals.append(alloc, local);
        }
    }.go;

    for (0..store.procSpecCount()) |proc_index| {
        const proc_id: LIR.LirProcSpecId = @fromBackingInt(@intCast(@as(u32, @intCast(proc_index))));
        const proc = store.getProcSpec(proc_id);
        const body = proc.arcBody() orelse continue;
        const sig = sigs.get(proc_id);

        for (dense_locals.items) |local| local_to_dense.clear(@backingInt(local));
        dense_locals.clearRetainingCapacity();
        const params = store.getLocalSpan(proc.args);
        for (0..GuardedList.borrowLen(params)) |index| {
            try addLocal(allocator, rc_local, &local_to_dense, &dense_locals, GuardedList.at(params, index));
        }
        const frame_locals = store.getLocalSpan(proc.frame_locals);
        for (0..GuardedList.borrowLen(frame_locals)) |index| {
            try addLocal(allocator, rc_local, &local_to_dense, &dense_locals, GuardedList.at(frame_locals, index));
        }

        try arc_solve.collectProcStatements(allocator, store, body, &proc_stmts);
        var uniqueness = try arc_solve.computeProcUniqueness(
            allocator,
            store,
            rc_local,
            sigs,
            proc_id,
            proc_stmts.items,
            local_to_dense.view(),
            dense_locals.items,
            layouts,
            &order_scratch,
        );
        defer uniqueness.deinit(allocator);

        for (proc_stmts.items) |current| {
            const stmt = store.getCFStmtImmediate(current);
            if (stmt.* != .assign_low_level) continue;
            const assign = stmt.assign_low_level;
            const unique_args = store.stmtRowOrDefault(assign.extra).unique_args;
            if (unique_args == 0) continue;
            const stmt_index = @backingInt(current);
            if ((unique_args & ~store.stmtRow(assign.rc_effect).may_runtime_uniqueness_check_args) != 0) {
                diag.context_proc = proc_id;
                diag.context_stmt = current;
                diag.set("stmt={d}: unique_args bit outside the op's runtime-checked argument mask", .{stmt_index});
                return error.Certification;
            }
            const args = store.getLocalSpan(assign.args);
            for (0..GuardedList.borrowLen(args)) |position| {
                const arg = GuardedList.at(args, position);
                if (position >= 64) break;
                const bit = @as(u64, 1) << @as(u6, @intCast(position));
                if ((unique_args & bit) == 0) continue;
                const raw = @backingInt(arg);
                const dense = if (raw < local_to_dense.len()) local_to_dense.get(raw) else null;
                // The birth must hold under the parameter positions this
                // emission's signature seeds born-unique.
                if (dense) |dense_id| {
                    if (uniqueness.born_unique.isSet(@backingInt(dense_id)) and
                        (uniqueness.conds[@backingInt(dense_id)] & ~sig.unique_params) == 0) continue;
                    // A check that only reads its argument reads the count
                    // of the value the argument aliases, so the birth may
                    // hold at the end of its chain of single-source
                    // aliases.
                    if ((store.stmtRow(assign.rc_effect).consume_args & bit) == 0) {
                        var cursor: u32 = @backingInt(dense_id);
                        var steps: usize = 0;
                        const viewed_birth = while (uniqueness.read_source[cursor].get()) |source| : (steps += 1) {
                            if (steps > uniqueness.read_source.len) break false;
                            cursor = source;
                            if (uniqueness.born_unique.isSet(cursor) and
                                (uniqueness.conds[cursor] & ~sig.unique_params) == 0) break true;
                        } else false;
                        if (viewed_birth) continue;
                    }
                }
                diag.context_proc = proc_id;
                diag.context_stmt = current;
                diag.set("stmt={d}: check-free uniqueness claim on argument {d} (local {d}) without a unique birth under the seeded parameters", .{ stmt_index, position, raw });
                return error.Certification;
            }
        }
    }
}

/// Like `certifyStore`, but panics with a rendered failure context instead
/// of returning `error.Certification`.
pub fn certifyStoreOrPanic(
    allocator: Allocator,
    store: *const LirStore,
    layouts: *const layout_mod.Store,
    sigs: arc_sig.SigTable,
    roots: []const LIR.LirProcSpecId,
) Allocator.Error!void {
    var diag = Diagnostic{};
    certifyStore(allocator, store, layouts, sigs, roots, &diag) catch |err| switch (err) {
        error.OutOfMemory => return error.OutOfMemory,
        error.Certification => if (comptime builtin.target.os.tag == .freestanding) {
            base.invariant("{s}", .{"ARC certification failed"});
        } else {
            var context = FailureContext{};
            if (diag.context_proc) |proc_id| {
                var extra_locals: [8]LIR.LocalId = undefined;
                for (diag.chain[0..diag.chain_len], 0..) |link, index| {
                    extra_locals[index] = link.origin;
                }
                writeFailureContext(&context, store, layouts, sigs, proc_id, diag.context_stmt, diag.context_local, extra_locals[0..diag.chain_len]);
                // Say what went wrong before dumping the procedure. The dump
                // runs to thousands of lines, and a reader whose output is
                // truncated -- a CI log, a test harness capturing a child --
                // otherwise keeps the part they cannot use and loses the part
                // they need.
                std.debug.print("\nARC: {s}{s}\n", .{ diag.message(), context.text() });
                var buffer: std.Io.Writer.Allocating = .init(allocator);
                defer buffer.deinit();
                debug_print.writeProc(allocator, store, layouts, proc_id, &buffer.writer) catch {};
                std.debug.print("\n{s}\n", .{buffer.written()});
            }
            base.invariant("ARC: {s}{s}", .{ diag.message(), context.text() });
        },
    };
}

/// Bounded, allocation-free text buffer for panic context. Output past the
/// capacity is truncated.
const FailureContext = struct {
    buffer: [65536]u8 = undefined,
    len: usize = 0,

    fn text(self: *const FailureContext) []const u8 {
        return self.buffer[0..self.len];
    }

    fn append(self: *FailureContext, comptime fmt: []const u8, args: anytype) void {
        const remaining = self.buffer[self.len..];
        const written = std.fmt.bufPrint(remaining, fmt, args) catch return;
        self.len += written.len;
    }
};

/// Writes every statement of the failing proc that mentions the implicated
/// local, plus all join/jump structure, into the panic context buffer.
fn writeFailureContext(
    context: *FailureContext,
    store: *const LirStore,
    layouts: *const layout_mod.Store,
    sigs: arc_sig.SigTable,
    proc_id: LIR.LirProcSpecId,
    stmt_id: ?LIR.CFStmtId,
    local: ?LIR.LocalId,
    extra_locals: []const LIR.LocalId,
) void {
    const proc = store.getProcSpecImmediate(proc_id);
    context.append("\nfailure context: proc={d}", .{@backingInt(proc_id)});
    if (store.procDebugName(proc_id)) |name| context.append(" name={s}", .{name});
    if (local) |l| {
        context.append(" local={d} layout={d}", .{
            @backingInt(l),
            @backingInt(store.getLocal(l).layout_idx),
        });
        if (store.localName(l)) |name| context.append(" local_name={s}", .{name});
    }
    context.append("\n  args:", .{});
    const proc_args = store.getLocalSpan(proc.args);
    for (0..GuardedList.borrowLen(proc_args)) |arg_index| {
        const arg = GuardedList.at(proc_args, arg_index);
        context.append(" {d}", .{@backingInt(arg)});
    }
    context.append("\n", .{});

    var reachable = collections.DenseMap(LIR.CFStmtId, void).init(store.allocator);
    defer reachable.deinit();
    if (proc.body.get()) |body| {
        var walk = std.ArrayList(LIR.CFStmtId).empty;
        defer walk.deinit(store.allocator);
        walk.append(store.allocator, body) catch return;
        while (walk.pop()) |current| {
            if (reachable.contains(current)) continue;
            reachable.put(current, {}) catch return;
            body_clone.appendSuccessors(store, &walk, current, store.allocator) catch return;
        }
    }

    for (0..store.cfStmtCount()) |index| {
        if (!reachable.contains(@fromBackingInt(@intCast(@as(u32, @intCast(index)))))) continue;
        const stmt = store.getCFStmtImmediate(@fromBackingInt(@intCast(@as(u32, @intCast(index)))));
        var mentions = if (local) |l| body_clone.stmtMentionsLocal(store, stmt.*, l) else false;
        for (extra_locals) |extra| {
            mentions = mentions or body_clone.stmtMentionsLocal(store, stmt.*, extra);
        }
        const structural = false;
        const nearby = if (stmt_id) |focus_stmt| if (index > @backingInt(focus_stmt))
            index - @backingInt(focus_stmt) <= 50
        else
            @backingInt(focus_stmt) - index <= 50 else false;
        if (!mentions and !structural and !nearby) continue;
        context.append("  stmt {d}: {s}", .{ index, @tagName(stmt.*) });
        switch (stmt.*) {
            .join => |j| {
                context.append(" id={d} body={d} remainder={d} params=[", .{
                    @backingInt(j.id), @backingInt(j.body), @backingInt(j.remainder),
                });
                const jp = store.getLocalSpan(j.params);
                for (0..GuardedList.borrowLen(jp)) |jpi| {
                    context.append(" {d}", .{@backingInt(GuardedList.at(jp, jpi))});
                }
                context.append(" ]", .{});
            },
            .jump => |j| context.append(" target={d}", .{@backingInt(j.target)}),
            .assign_ref => |a| {
                context.append(" target={d} op=", .{@backingInt(a.target)});
                appendRefOp(context, a.op);
                context.append(" next={d}", .{@backingInt(a.next)});
            },
            .set_local => |a| context.append(" target={d} value={d} mode={s} next={d}", .{
                @backingInt(a.target), @backingInt(a.value), @tagName(a.mode), @backingInt(a.next),
            }),
            .init_uninitialized => |a| context.append(" target={d} next={d}", .{ @backingInt(a.target), @backingInt(a.next) }),
            .incref => |rc| context.append(" value={d} next={d}", .{ @backingInt(rc.value), @backingInt(rc.next) }),
            .decref => |rc| context.append(" value={d} next={d}", .{ @backingInt(rc.value), @backingInt(rc.next) }),
            .decref_if_initialized => |rc_stmt| blk_rc: {
                const rc = store.stmtRow(rc_stmt.data);
                break :blk_rc context.append(" cond={d}/0x{x} value={d} next={d}", .{
                    @backingInt(rc_stmt.cond),
                    rc.cond_mask,
                    @backingInt(rc_stmt.value),
                    @backingInt(rc_stmt.next),
                });
            },
            .free => |rc| context.append(" value={d} next={d}", .{ @backingInt(rc.value), @backingInt(rc.next) }),
            .assign_call => |a| {
                const sig = sigs.get(a.proc);
                context.append(" target={d} proc={d} sig(borrowed=0x{x}, ret={s}) args=", .{
                    @backingInt(a.target),
                    @backingInt(a.proc),
                    sig.borrowed_params,
                    @tagName(sig.ret_mode),
                });
                appendLocalSpan(context, store, a.args);
                context.append(" next={d}", .{@backingInt(a.next)});
            },
            .assign_call_erased => |inline_a| {
                const a = store.stmtRow(inline_a.data);
                context.append(" target={d} closure={d} args=", .{ @backingInt(inline_a.target), @backingInt(a.closure) });
                appendLocalSpan(context, store, a.args);
                context.append(" next={d}", .{@backingInt(inline_a.next)});
            },
            .assign_low_level => |a| {
                context.append(" target={d} op={s} args=", .{ @backingInt(a.target), @tagName(a.op) });
                appendLocalSpan(context, store, a.args);
                context.append(" next={d}", .{@backingInt(a.next)});
            },
            .str_match => |a| context.append(" source={d} match={d} miss={d}", .{
                @backingInt(a.source), @backingInt(a.on_match), @backingInt(a.on_miss),
            }),
            .str_match_set => |a| context.append(" source={d} arms={d} miss={d}", .{
                @backingInt(a.source), a.arms.len, @backingInt(a.on_miss),
            }),
            .switch_stmt => |s| {
                context.append(" cond={d} default={d}", .{ @backingInt(s.cond), @backingInt(s.default_branch) });
                const branches = store.getCFSwitchBranches(s.branches);
                for (0..GuardedList.borrowLen(branches)) |branch_index| {
                    const branch = GuardedList.at(branches, branch_index);
                    context.append(" branch({d}->{d})", .{ branch.value, @backingInt(branch.body) });
                }
                if (s.continuation) |continuation| context.append(" continuation={d}", .{@backingInt(continuation)});
            },
            .switch_initialized_payload => |s| context.append(" cond={d}/0x{x} payload={d} initialized={d} uninitialized={d}", .{
                @backingInt(s.cond),
                s.cond_mask,
                @backingInt(s.payload),
                @backingInt(s.initialized_branch),
                @backingInt(s.uninitialized_branch),
            }),
            .ret => |r| context.append(" value={d}", .{@backingInt(r.value)}),
            .assign_list => |a| {
                context.append(" target={d} elems=", .{@backingInt(a.target)});
                appendLocalSpan(context, store, a.elems);
                context.append(" next={d}", .{@backingInt(a.next)});
            },
            .assign_struct => |a| {
                context.append(" target={d} fields=", .{@backingInt(a.target)});
                appendLocalSpan(context, store, a.fields);
                context.append(" next={d}", .{@backingInt(a.next)});
            },
            .assign_tag => |a| {
                const target_layout_idx = store.getLocal(a.target).layout_idx;
                const target_layout = layouts.getLayout(target_layout_idx);
                context.append(" target={d} target_layout={d}:{s}:rc={}", .{
                    @backingInt(a.target),
                    @backingInt(target_layout_idx),
                    @tagName(target_layout.tag),
                    layouts.layoutContainsRefcounted(target_layout),
                });
                if (a.payload) |payload| context.append(" payload={d} payload_layout={d}", .{
                    @backingInt(payload),
                    @backingInt(store.getLocal(payload).layout_idx),
                });
                context.append(" next={d}", .{@backingInt(a.next)});
            },
            inline .assign_literal, .assign_packed_erased_fn => |a| context.append(" target={d} next={d}", .{ @backingInt(a.target), @backingInt(a.next) }),
            .dyn => |a| {
                const op = store.stmtRow(a.data);
                if (a.target) |target| context.append(" target={d}", .{@backingInt(target)});
                context.append(" op={s} operands=[", .{@tagName(op)});
                const operands = DynOps.Operands.of(op);
                const Append = struct {
                    fn visit(ctx: *FailureContext, operand: LIR.LocalId) error{}!void {
                        ctx.append(" {d}", .{@backingInt(operand)});
                    }
                };
                operands.each(store, context, Append.visit) catch |err| switch (err) {};
                context.append(" ] next={d}", .{@backingInt(a.next)});
            },
            .store_struct,
            .store_tag,
            .debug,
            .expect,
            .expect_err,
            .runtime_error,
            .comptime_exhaustiveness_failed,
            .crash,
            => {},
        }
        context.append("\n", .{});
    }
}

fn appendLocalSpan(context: *FailureContext, store: *const LirStore, span: LIR.LocalSpan) void {
    context.append("[", .{});
    const locals = store.getLocalSpan(span);
    for (0..GuardedList.borrowLen(locals)) |index| {
        const local = GuardedList.at(locals, index);
        if (index > 0) context.append(", ", .{});
        context.append("{d}", .{@backingInt(local)});
    }
    context.append("]", .{});
}

fn appendRefOp(context: *FailureContext, op: LIR.RefOp) void {
    switch (op.kind) {
        .local => context.append("local({d})", .{@backingInt(op.source)}),
        .discriminant => context.append("discriminant({d})", .{@backingInt(op.source)}),
        .field => context.append("field({d}, {d})", .{ @backingInt(op.source), op.index }),
        .tag_payload => context.append("tag_payload({d}, variant={d}, payload={d}, disc={d})", .{
            @backingInt(op.source),
            op.variant_index,
            op.index,
            op.tag_discriminant,
        }),
        .tag_payload_struct => context.append("tag_payload_struct({d}, variant={d}, disc={d})", .{
            @backingInt(op.source),
            op.variant_index,
            op.tag_discriminant,
        }),
        .list_reinterpret => context.append("list_reinterpret({d})", .{@backingInt(op.source)}),
        .nominal => context.append("nominal({d})", .{@backingInt(op.source)}),
    }
}

/// A value of the current proc walk. `Certifier.values` reserves slot zero
/// and issues ids from one, so `no_value` is never a value.
const ValueId = u32;
const no_value: ValueId = 0;
const OptionalU32 = collections.OptionalU32;

fn appendUniqueValueId(list: *std.ArrayList(ValueId), allocator: Allocator, value: ValueId) Allocator.Error!void {
    for (list.items) |existing| {
        if (existing == value) return;
    }
    try list.append(allocator, value);
}

fn appendUniqueU32(list: *std.ArrayList(u32), allocator: Allocator, value: u32) Allocator.Error!void {
    for (list.items) |existing| {
        if (existing == value) return;
    }
    try list.append(allocator, value);
}

const PresenceCondition = struct {
    local: LIR.LocalId,
    mask: u64,

    fn eql(self: PresenceCondition, other: PresenceCondition) bool {
        return self.local == other.local and self.mask == other.mask;
    }
};

/// One exact LocalId-indexed view of the condition metadata that LIR joins
/// carry for maybe-uninitialized payload cells. ARC's solver treats this as a
/// property of the payload cell, not of one particular join: every later
/// release of the cell must remain guarded by the same condition. The
/// certifier consumes the producer-authored facts through the same indexing
/// model so intermediate joins preserve one symbolic conditional state instead
/// of enumerating the cell's initialized and uninitialized runtime states.
const MaybeUninitializedConditions = struct {
    allocator: Allocator,
    condition: collections.OptionalIndexColumn(LIR.LocalId),
    mask: []u64,

    fn init(
        allocator: Allocator,
        store: *const LirStore,
        diag: *Diagnostic,
    ) CertifyError!MaybeUninitializedConditions {
        var condition = try collections.OptionalIndexColumn(LIR.LocalId).initFilled(allocator, store.localCount());
        errdefer condition.deinit(allocator);
        const mask = try allocator.alloc(u64, store.localCount());
        errdefer allocator.free(mask);
        @memset(mask, 0);

        for (0..store.cfStmtCount()) |stmt_index| {
            const stmt_id: LIR.CFStmtId = @fromBackingInt(@intCast(@as(u32, @intCast(stmt_index))));
            const stmt = store.getCFStmtImmediate(stmt_id);
            if (stmt.* != .join) continue;

            const join_extra = store.stmtRowOrDefault(stmt.join.extra);
            const params = store.getLocalSpan(join_extra.maybe_uninitialized_params);
            const conditions = store.getLocalSpan(join_extra.maybe_uninitialized_conditions);
            const masks = store.getU64Span(join_extra.maybe_uninitialized_condition_masks);
            if (params.len != conditions.len or params.len != masks.len) {
                diag.context_stmt = stmt_id;
                diag.set("stmt={d}: maybe-uninitialized join metadata arity mismatch", .{stmt_index});
                return error.Certification;
            }

            for (0..GuardedList.borrowLen(params)) |index| {
                const param = GuardedList.at(params, index);
                const presence = GuardedList.at(conditions, index);
                const presence_mask = GuardedList.at(masks, index);
                const param_index = @backingInt(param);
                if (param_index >= condition.len() or @backingInt(presence) >= condition.len()) {
                    diag.context_stmt = stmt_id;
                    diag.set("stmt={d}: maybe-uninitialized join metadata names an out-of-bounds local", .{stmt_index});
                    return error.Certification;
                }
                if (!condition.isPresent(param_index)) {
                    condition.set(param_index, presence);
                    mask[param_index] = presence_mask;
                } else if (condition.get(param_index).? != presence or mask[param_index] != presence_mask) {
                    diag.context_stmt = stmt_id;
                    diag.context_local = param;
                    diag.set("stmt={d}: maybe-uninitialized local {d} has conflicting presence conditions", .{ stmt_index, param_index });
                    return error.Certification;
                }
            }
        }

        return .{ .allocator = allocator, .condition = condition, .mask = mask };
    }

    fn deinit(self: *MaybeUninitializedConditions) void {
        self.condition.deinit(self.allocator);
        self.allocator.free(self.mask);
    }

    fn get(self: *const MaybeUninitializedConditions, local: LIR.LocalId) ?PresenceCondition {
        const index = @backingInt(local);
        if (index >= self.condition.len()) return null;
        const condition = self.condition.get(index) orelse return null;
        return .{
            .local = condition,
            .mask = self.mask[index],
        };
    }
};

/// One exact state mutation made while transferring a call argument. A
/// restituted outcome replays these mutations backwards, proving that the
/// returned unit is the same ownership place the call received (including a
/// unit claimed from a nested aggregate field), not a manufactured unit.
const OwnershipMutation = union(enum) {
    balance: struct { value: ValueId, before: i32, after: i32 },
    claims: struct { value: ValueId, before: ClaimSet, after: ClaimSet },
    repeat_claims: struct { value: ValueId, before: ?*const RepeatClaims, after: ?*const RepeatClaims },
};

/// The fields a value's further units have given away, when more than one of
/// its units is partly dismantled (design.md "Field Takes From Dying
/// Aggregates"). Every unit of a struct value stores one unit of each of its
/// refcounted fields, so the claims of all its units together count, per
/// field, how many units have given that field away. `State.claims` holds the
/// fields claimed at least once; layer `k` of this list holds the fields
/// claimed at least `k + 2` times. Each layer is nonempty and lies inside the
/// one before it, so a claim joins the first layer missing its field and the
/// first unit to complete is always the one `State.claims` describes.
const RepeatClaims = struct {
    set: ClaimSet,
    next: ?*const RepeatClaims = null,

    fn depth(layers: ?*const RepeatClaims) u32 {
        var count: u32 = 0;
        var layer = layers;
        while (layer) |repeat| : (layer = repeat.next) count += 1;
        return count;
    }

    fn eql(left: ?*const RepeatClaims, right: ?*const RepeatClaims) bool {
        var a = left;
        var b = right;
        while (true) {
            const x = a orelse return b == null;
            const y = b orelse return false;
            if (x == y) return true;
            if (!x.set.eql(y.set)) return false;
            a = x.next;
            b = y.next;
        }
    }

    fn hashInto(layers: ?*const RepeatClaims, hasher: *std.hash.Wyhash) void {
        const count = depth(layers);
        hasher.update(std.mem.asBytes(&count));
        var layer = layers;
        while (layer) |repeat| : (layer = repeat.next) repeat.set.hashInto(hasher);
    }
};

const RestitutionReceipt = struct {
    value: ValueId = no_value,
    mutations: []const OwnershipMutation = &.{},
    /// The argument carried no refcounted state, so the position has no
    /// unit to hand back and its restoration does nothing.
    unitless: bool = false,
};

/// Which of its arguments a direct call handed back, on the paths of one state.
/// The call's outcomes decide it, so the state after the call forks into one
/// per answer and each holds exactly the units it has at run time. The switch
/// that refines the call then has only the arms of outcomes with that answer
/// open to such a state.
const DecidedOutcome = struct {
    /// The one switch that refines the call (`ValueInfo.call_refinement`).
    refinement: LIR.CFStmtId,
    outcomes: arc_sig.OutcomeSpan,
    /// The argument positions that carried a unit.
    counted: arc_sig.ParamMask,
    /// The counted positions whose units came back.
    handed_back: arc_sig.ParamMask,

    /// Whether an arm that returns `mask` can be reached with this answer. An
    /// arm no outcome of the call reaches has no mask.
    fn reaches(self: DecidedOutcome, mask: ?arc_sig.ParamMask) bool {
        return (mask orelse return false) & self.counted == self.handed_back;
    }
};

/// Immutable per-value data shared by every forked state in one proc walk.
const ValueInfo = struct {
    /// First local bound to this value; used for stable cross-path naming.
    origin: LIR.LocalId,
    /// Values this value borrows from. The borrow is live only while every
    /// lender is reachable-live.
    lenders: []const ValueId,
    /// True for borrowed proc parameters: live for the whole call by ABI.
    always_live: bool,
    /// An immortal value (design.md "Borrows Beyond One Lender"): an image
    /// literal, an aggregate holding no refcounted operand, or a borrowed
    /// call result with no lender. It is always live, and the units left on
    /// it at a terminal are no leak: nothing it holds is ever freed.
    immortal: bool = false,
    /// Container value this value was field-read from, or `no_value`. A
    /// unit-less consume or release of this value may claim the container's
    /// stored unit for that field instead of failing (a field take).
    payload_source: ValueId = no_value,
    /// Aggregate projection read from `payload_source`, encoded by
    /// `arc_dismantle.encodeProjection`.
    payload_projection: arc_dismantle.Projection = .none,
    /// The read was stamped a take: the value claims its stored unit from
    /// `payload_source` and is never a view of the container's slots.
    payload_taken: bool = false,
    /// The slot read can be a recursion box and the read was not stamped a
    /// take: the value is in the box, so no later consumption of it moves
    /// the slot's unit, which only a take that releases the box does.
    payload_in_box: bool = false,
    /// The read was stamped a supply (`LIR.TakeKind.supply`): an incref of
    /// the value gives the container it was read from, through any chain of
    /// supply reads, one more unit of the slots it reaches.
    payload_supply: bool = false,
    /// The last value read out of this one as a tag union's payload struct, and
    /// for such a value the one read before it, or `no_value`.
    last_payload_struct: ValueId = no_value,
    earlier_payload_struct: ValueId = no_value,
    /// Complete outcome rows and exact argument-transfer receipts for a
    /// direct call result. Empty for every other value.
    call_outcomes: arc_sig.OutcomeSpan = .empty,
    call_restitution: []const RestitutionReceipt = &.{},
    /// The one switch that refines a direct call result's outcome
    /// (`arc_solve.findOutcomeRefinement`), or null when nothing refines it.
    /// Only that switch decides what the call handed back: the call hands its
    /// arguments back once, and a later switch on the same result decides
    /// nothing about them.
    call_refinement: ?LIR.CFStmtId = null,
};

/// One exact ownership state along a control-flow path. Forks share all
/// unchanged facts; a transfer allocates only bounded-depth paths to the facts
/// it changes in the current procedure's state arena.
const State = struct {
    /// True until the state first forks. Before that point its tree nodes have
    /// one owner and construction can update them in place.
    unique: bool = true,
    /// The state arena every snapshot of this state allocates its nodes in.
    allocator: Allocator,
    /// Dense proc-local position per store local, owned by the certifier and
    /// stable for the lifetime of every state for the current proc.
    local_dense: []const collections.OptionalU32,
    /// Value bound to each reference-counted local used by this proc;
    /// `no_value` when unbound.
    local_value: ArcSnapshot(ValueId, no_value),
    /// Ownership units per value. Values created after a fork are absent in
    /// sibling states; absent means zero.
    balance: ArcSnapshot(i32, 0),
    /// Aggregate value currently holding a moved-in unit of this value, or
    /// `no_value`. Keeps consumed operands live until the holder dies.
    holder: ArcSnapshot(ValueId, no_value),
    /// Presence condition for a value that represents conditional ownership.
    /// An absent condition means the value is ordinary. A conditional value carries a
    /// possible ownership unit: if the condition is true, the unit exists and
    /// must be released; if false, the payload was never initialized.
    conditional: ArcSnapshot(ConditionalEntry, .{}),
    /// Fields of a value whose stored units have been claimed by field
    /// takes. A claimed value's remaining unit covers only its unclaimed
    /// fields: it can no longer be released or consumed whole, and at a
    /// terminal it must be fully claimed and residual-released instead.
    claims: ArcSnapshot(ClaimSet, .{}),
    /// Fields claimed again from further units of a value that holds several
    /// (`RepeatClaims`). Empty unless `claims` is nonempty.
    repeat_claims: ArcSnapshot(?*const RepeatClaims, null),
    /// Scalar discriminant locals explicitly read from a direct call result
    /// carrying outcome-conditioned ownership.
    outcome_discriminants: ArcSnapshot(ValueId, no_value),
    outcome_discriminant_count: usize = 0,
    /// For a direct call's result whose refining switch lies ahead: what this
    /// state holds the call to have handed back.
    decided_outcomes: ArcSnapshot(?DecidedOutcome, null),
    /// Discriminant each tag-union container value is proven to hold on this
    /// exact path: reading a variant's payload proves it, and a discriminant
    /// switch arm refines it. A dismantled union's residual release dispatches
    /// on its discriminant, and this is what makes that dispatch certifiable:
    /// on the path that took the variant's fields, the arms for other
    /// variants and the whole-release default are infeasible.
    known_variants: ArcSnapshot(collections.OptionalU32, .none),
    /// Scalar discriminant locals read from a tag-union container value on
    /// this path, so a switch on one refines that container's variant.
    variant_discriminants: ArcSnapshot(ValueId, no_value),
    /// Statically known discriminant of the current proc's top-level result
    /// along this exact path. The initial restitution capability consumes it
    /// before a terminal jump/return, so it never crosses a join summary.
    result_discriminant: OptionalU32 = .none,
    /// The returned local `result_discriminant` describes.
    result_witness: ?LIR.LocalId = null,
    /// Producer-declared maybe-uninitialized payload conditions not yet
    /// refined by an explicit initialized-payload switch on this path. The
    /// declaration is an exact LIR scope boundary: nested joins preserve its
    /// symbolic cells until a switch resolves them, while joins that precede
    /// or sit outside the declaration must not manufacture them.
    maybe_uninitialized_unresolved: ArcSnapshot(bool, false),
    /// Payload cells that may already have been spent by a guarded release on
    /// one path. The bit is a may-fact: joins union it, a fresh payload write or
    /// producer-authored conditional join clears it, and another guarded read
    /// before either transition is a possible double release.
    maybe_uninitialized_released: ArcSnapshot(bool, false),
    /// Exact sign index, changed only when a balance crosses zero. Each bit
    /// names a deferred ownership debt; empty subtrees require no scanning.
    /// It shares path roots like balance, and is private to certification.
    negative_balance: ArcSnapshot(u64, 0),
    /// Names what this state says about which values are live. A change that
    /// can end a value's life takes a new id, and a fork shares its source's
    /// id until then, so a value proven live under an id is live in every
    /// state that has it. Other changes only add live values and keep the id.
    liveness: u64,
    /// The last liveness id taken, shared by every state of one certifier.
    last_liveness: *u64,

    const ConditionalEntry = struct {
        /// The raw presence-condition local, absent for an ordinary value.
        condition: OptionalU32 = .none,
        mask: u64 = 0,
    };

    fn init(allocator: Allocator, local_dense: []const collections.OptionalU32, proc_local_count: usize, last_liveness: *u64) Allocator.Error!State {
        last_liveness.* += 1;
        return .{
            .allocator = allocator,
            .local_dense = local_dense,
            .local_value = ArcSnapshot(ValueId, no_value).init(proc_local_count),
            .balance = ArcSnapshot(i32, 0).init(proc_local_count),
            .holder = ArcSnapshot(ValueId, no_value).init(proc_local_count),
            .conditional = ArcSnapshot(ConditionalEntry, .{}).init(proc_local_count),
            .claims = ArcSnapshot(ClaimSet, .{}).init(proc_local_count),
            .repeat_claims = ArcSnapshot(?*const RepeatClaims, null).init(proc_local_count),
            .outcome_discriminants = ArcSnapshot(ValueId, no_value).init(local_dense.len),
            .decided_outcomes = ArcSnapshot(?DecidedOutcome, null).init(proc_local_count),
            .known_variants = ArcSnapshot(collections.OptionalU32, .none).init(proc_local_count),
            .variant_discriminants = ArcSnapshot(ValueId, no_value).init(local_dense.len),
            .result_discriminant = .none,
            .result_witness = null,
            .maybe_uninitialized_unresolved = ArcSnapshot(bool, false).init(proc_local_count),
            .maybe_uninitialized_released = ArcSnapshot(bool, false).init(proc_local_count),
            .negative_balance = ArcSnapshot(u64, 0).init((proc_local_count + 63) / 64),
            .liveness = last_liveness.*,
            .last_liveness = last_liveness,
        };
    }

    fn mayEndLives(self: *State) void {
        self.last_liveness.* += 1;
        self.liveness = self.last_liveness.*;
    }

    fn deinit(_: *State) void {}

    fn clone(self: *State) Allocator.Error!State {
        self.unique = false;
        var cloned = self.*;
        cloned.unique = false;
        return cloned;
    }

    fn put(self: *State, snapshot: anytype, index: u32, value: anytype) Allocator.Error!void {
        if (self.unique) {
            try snapshot.putUnique(self.allocator, index, value);
        } else {
            try snapshot.put(self.allocator, index, value);
        }
    }

    fn decidedOutcome(self: *const State, value: ValueId) ?DecidedOutcome {
        return self.decided_outcomes.get(value);
    }

    fn setDecidedOutcome(self: *State, value: ValueId, decided: ?DecidedOutcome) Allocator.Error!void {
        try self.put(&self.decided_outcomes, value, decided);
    }

    fn knownVariant(self: *const State, value: ValueId) ?u32 {
        return self.known_variants.get(value).get();
    }

    fn setKnownVariant(self: *State, value: ValueId, variant: u32) Allocator.Error!void {
        try self.put(&self.known_variants, value, collections.OptionalU32.some(variant));
    }

    fn variantDiscriminant(self: *const State, local: LIR.LocalId) ?ValueId {
        const value = self.variant_discriminants.get(@backingInt(local));
        return if (value == no_value) null else value;
    }

    fn setVariantDiscriminant(self: *State, local: LIR.LocalId, value: ValueId) Allocator.Error!void {
        if (self.variant_discriminants.get(@backingInt(local)) != value)
            try self.put(&self.variant_discriminants, @backingInt(local), value);
    }

    fn claimsOf(self: *const State, value: ValueId) ClaimSet {
        return self.claims.get(value);
    }

    fn setClaims(self: *State, value: ValueId, mask: ClaimSet) Allocator.Error!void {
        self.mayEndLives();
        try self.put(&self.claims, value, mask);
    }

    fn repeatClaimsOf(self: *const State, value: ValueId) ?*const RepeatClaims {
        return self.repeat_claims.get(value);
    }

    fn setRepeatClaims(self: *State, value: ValueId, repeat: ?*const RepeatClaims) Allocator.Error!void {
        try self.put(&self.repeat_claims, value, repeat);
    }

    /// How many of the value's units have given `field` away.
    fn claimCount(self: *const State, value: ValueId, field: u32) u32 {
        if (!self.claimsOf(value).contains(field)) return 0;
        var count: u32 = 1;
        var layer = self.repeatClaimsOf(value);
        while (layer) |repeat| : (layer = repeat.next) {
            if (!repeat.set.contains(field)) break;
            count += 1;
        }
        return count;
    }

    /// How many of the value's units are partly dismantled: one for
    /// nonempty `claims`, plus one per repeat layer.
    fn dismantlingUnitCount(self: *const State, value: ValueId) u32 {
        if (self.claimsOf(value).isEmpty()) return 0;
        return 1 + RepeatClaims.depth(self.repeatClaimsOf(value));
    }

    fn denseIndex(self: *const State, local: LIR.LocalId) usize {
        const raw = @backingInt(local);
        const dense = if (raw < self.local_dense.len) self.local_dense[raw].get() else null;
        return dense orelse base.invariant("ARC certifier invariant violated: local {d} is outside the current proc-local map", .{raw});
    }

    fn valueOf(self: *const State, local: LIR.LocalId) ValueId {
        return self.valueAtDense(self.denseIndex(local));
    }

    fn valueAtDense(self: *const State, dense: usize) ValueId {
        return self.local_value.get(@intCast(dense));
    }

    fn maybeUninitializedIsUnresolved(self: *const State, dense: usize) bool {
        return self.maybe_uninitialized_unresolved.get(@intCast(dense));
    }

    fn maybeUninitializedMayBeReleased(self: *const State, dense: usize) bool {
        return self.maybe_uninitialized_released.get(@intCast(dense));
    }

    fn setMaybeUninitializedUnresolved(self: *State, dense: usize, value: bool) Allocator.Error!void {
        try self.put(&self.maybe_uninitialized_unresolved, @intCast(dense), value);
    }

    fn setMaybeUninitializedReleased(self: *State, dense: usize, value: bool) Allocator.Error!void {
        try self.put(&self.maybe_uninitialized_released, @intCast(dense), value);
    }

    fn bindValue(self: *State, local: LIR.LocalId, value: ValueId) Allocator.Error!void {
        try self.put(&self.local_value, @intCast(self.denseIndex(local)), value);
    }

    fn balanceOf(self: *const State, value: ValueId) i32 {
        balance_queries_certified += 1;
        return self.balance.get(value);
    }

    fn holderOf(self: *const State, value: ValueId) ValueId {
        return self.holder.get(value);
    }

    fn conditionalConditionOf(self: *const State, value: ValueId) ?PresenceCondition {
        const entry = self.conditional.get(value);
        const condition = entry.condition.get() orelse return null;
        return .{ .local = @fromBackingInt(@intCast(condition)), .mask = entry.mask };
    }

    fn addBalance(self: *State, value: ValueId, delta: i32) Allocator.Error!void {
        const previous = self.balanceOf(value);
        const next = std.math.add(i32, previous, delta) catch return error.OutOfMemory;
        if (previous > 0 and delta < 0) self.mayEndLives();
        try self.put(&self.balance, value, next);
        if ((previous < 0) != (next < 0)) {
            const word_index = value / 64;
            const bit = @as(u64, 1) << @as(u6, @intCast(value % 64));
            const word = self.negative_balance.get(word_index);
            try self.put(&self.negative_balance, word_index, if (next < 0) word | bit else word & ~bit);
        }
    }

    fn setHolder(self: *State, value: ValueId, holder_value: ValueId) Allocator.Error!void {
        const previous = self.holderOf(value);
        if (previous != no_value and previous != holder_value) self.mayEndLives();
        try self.put(&self.holder, value, holder_value);
    }

    fn setConditional(self: *State, value: ValueId, condition: PresenceCondition) Allocator.Error!void {
        try self.put(&self.conditional, value, ConditionalEntry{ .condition = .some(@backingInt(condition.local)), .mask = condition.mask });
    }

    fn markDefinitelyInitialized(self: *State, value: ValueId) Allocator.Error!void {
        try self.put(&self.conditional, value, ConditionalEntry{});
    }

    fn outcomeDiscriminantCount(self: *const State) usize {
        return self.outcome_discriminant_count;
    }

    fn outcomeDiscriminant(self: *const State, local: LIR.LocalId) ?ValueId {
        const value = self.outcome_discriminants.get(@backingInt(local));
        return if (value == no_value) null else value;
    }

    fn setOutcomeDiscriminant(self: *State, local: LIR.LocalId, value: ValueId) Allocator.Error!void {
        const index = @backingInt(local);
        if (self.outcome_discriminants.get(index) == no_value) self.outcome_discriminant_count += 1;
        try self.put(&self.outcome_discriminants, index, value);
    }

    fn removeOutcomeDiscriminant(self: *State, local: LIR.LocalId) Allocator.Error!void {
        const index = @backingInt(local);
        if (self.outcome_discriminants.get(index) == no_value) return;
        try self.put(&self.outcome_discriminants, index, no_value);
        self.outcome_discriminant_count -= 1;
    }

    fn clearOutcomeDiscriminants(self: *State) void {
        self.outcome_discriminants.clear();
        self.outcome_discriminant_count = 0;
    }
};

test "forked state preserves independent tag-union variant witnesses" {
    var arena = base.SingleThreadArena.init(testing.allocator);
    defer arena.deinit();

    var store = LirStore.init(testing.allocator);
    defer store.deinit();
    const discriminant = try store.addLocal(.{ .layout_idx = .u8 });
    var last_liveness: u64 = 0;
    var source = try State.init(arena.allocator(), &[_]collections.OptionalU32{.some(0)}, 2, &last_liveness);
    const value: ValueId = 1;
    try source.setKnownVariant(value, 1);
    try source.put(&source.variant_discriminants, @backingInt(discriminant), value);
    var forked = try source.clone();
    try forked.setKnownVariant(value, 2);
    try forked.put(&forked.variant_discriminants, @backingInt(discriminant), no_value);

    try testing.expectEqual(@as(?u32, 1), source.knownVariant(value));
    try testing.expectEqual(@as(?u32, 2), forked.knownVariant(value));
    try testing.expectEqual(@as(?ValueId, value), source.variantDiscriminant(discriminant));
    try testing.expectEqual(@as(?ValueId, null), forked.variantDiscriminant(discriminant));
}

test "forked state shares unchanged maybe-uninitialized facts" {
    var arena = base.SingleThreadArena.init(testing.allocator);
    defer arena.deinit();

    var last_liveness: u64 = 0;
    var source = try State.init(arena.allocator(), &.{}, 4, &last_liveness);
    try source.setMaybeUninitializedUnresolved(1, true);
    try source.setMaybeUninitializedReleased(2, true);

    var forked = try source.clone();
    try forked.setMaybeUninitializedUnresolved(0, true);
    try forked.setMaybeUninitializedReleased(2, false);

    try testing.expect(!source.maybeUninitializedIsUnresolved(0));
    try testing.expect(source.maybeUninitializedIsUnresolved(1));
    try testing.expect(source.maybeUninitializedMayBeReleased(2));
    try testing.expect(forked.maybeUninitializedIsUnresolved(0));
    try testing.expect(!forked.maybeUninitializedMayBeReleased(2));
}

test "certifier debt index follows sign changes and isolates branches" {
    var arena = base.SingleThreadArena.init(testing.allocator);
    defer arena.deinit();
    var last_liveness: u64 = 0;
    var state = try State.init(arena.allocator(), &.{}, 0, &last_liveness);
    try state.addBalance(7, -2);
    try state.addBalance(99999, 1);
    var fork = try state.clone();
    try fork.addBalance(7, 1);
    try testing.expect(fork.negative_balance.get(0) != 0);
    try fork.addBalance(7, 1);
    try testing.expect(fork.negative_balance.root == null);
    try fork.addBalance(99999, -3);
    var debts = fork.negative_balance.iterator();
    const entry = debts.next().?;
    try testing.expectEqual(@as(u32, 99999 / 64), entry.index);
    try testing.expectEqual(@as(u64, 1) << (99999 % 64), entry.value);
    try testing.expectEqual(null, debts.next());
    try testing.expectEqual(@as(i32, -2), state.balanceOf(7));
    try testing.expectEqual(@as(i32, 1), state.balanceOf(99999));
    try testing.expectEqual(@as(u64, 1) << 7, state.negative_balance.get(0));
}

fn joinAttributionChainWork(count: usize) (Allocator.Error || error{ TestUnexpectedResult, TestExpectedEqual })!u64 {
    const allocator = testing.allocator;
    const left = try allocator.alloc(LocalSummary, count);
    defer allocator.free(left);
    const right = try allocator.alloc(LocalSummary, count);
    defer allocator.free(right);
    // Interleaved pairs form a path. Its endpoints force one variable,
    // whose solution propagates along the whole path one edge at a time.
    for (left, right, 0..) |*a, *b, i| {
        const left_repr = i - i % 2;
        const right_repr = if (i == 0) 0 else i - (i - 1) % 2;
        a.* = .{
            .class = .owned,
            .repr = @intCast(left_repr),
            .balance = if (left_repr + 1 < count) 2 else 1,
            .condition = .none,
            .condition_mask = 0,
        };
        b.* = .{
            .class = .owned,
            .repr = @intCast(right_repr),
            .balance = if (i == 0 or right_repr + 1 == count) 1 else 2,
            .condition = .none,
            .condition_mask = 0,
        };
    }
    var scratch = JoinMeetScratch{};
    defer scratch.deinit(allocator);
    const before = join_constraint_steps;
    try testing.expect(try scratch.solve(allocator, left, right));
    for (scratch.units.items) |units| try testing.expectEqual(@as(u64, 1), units);
    return join_constraint_steps - before;
}

test "certifier join attribution visits each constraint edge once" {
    const narrow = try joinAttributionChainWork(32);
    const wide = try joinAttributionChainWork(128);
    try testing.expectEqual(@as(u64, 4 * 32), narrow);
    try testing.expectEqual(narrow * 4, wide);
}

test "certifier join attribution rejects inconsistent and undetermined intersections" {
    var left = repeated: {
        const pattern = [_]LocalSummary{.{ .class = .owned, .repr = 0, .balance = 2, .condition = .none, .condition_mask = 0 }};
        var result: [pattern.len * (4)]@TypeOf(pattern[0]) = undefined;
        for (0..(4)) |i| @memcpy(result[i * pattern.len ..][0..pattern.len], &pattern);
        break :repeated result;
    };
    var right = left;
    // Two crossing two-element classes have no forcing equation.
    left[2].repr = 2;
    left[3].repr = 2;
    right[1].repr = 1;
    right[3].repr = 1;
    var scratch = JoinMeetScratch{};
    defer scratch.deinit(testing.allocator);
    try testing.expect(!try scratch.solve(testing.allocator, &left, &right));
    // Singleton right-hand classes force units which disagree with the
    // left-hand totals. Reuse the scratch to also check reset discipline.
    for (&right, 0..) |*entry, i| {
        entry.repr = @intCast(i);
        entry.balance = 2;
    }
    try testing.expect(!try scratch.solve(testing.allocator, &left, &right));
    for (&right) |*entry| entry.balance = 1;
    try testing.expect(try scratch.solve(testing.allocator, &left, &right));
}

/// Sparse lifetime provenance for one alias-class representative. Ownership
/// balance is deliberately absent: a value can carry an explicit unit while
/// these dormant sources remain available after that unit is spent.
const SummaryProvenance = struct {
    /// Every lender in this normalized conjunction must remain live.
    lender_reprs: []const u32 = &.{},
    /// Alternative proof supplied by a live aggregate holder. Multiple
    /// entries are the normalized conjunction that keeps that holder live.
    holder_reprs: []const u32 = &.{},
    /// Immediate container and projection retained for a deferred field take.
    payload_source: OptionalU32 = .none,
    payload_projection: arc_dismantle.Projection = .none,
    payload_taken: bool = false,
    payload_in_box: bool = false,
};

fn summaryProvenanceEql(a: ?*const SummaryProvenance, b: ?*const SummaryProvenance) bool {
    if (a == b) return true;
    if (a == null or b == null) return a == b;
    return std.mem.eql(u32, a.?.lender_reprs, b.?.lender_reprs) and
        std.mem.eql(u32, a.?.holder_reprs, b.?.holder_reprs) and
        a.?.payload_source == b.?.payload_source and
        a.?.payload_projection.eql(b.?.payload_projection) and
        a.?.payload_taken == b.?.payload_taken and
        a.?.payload_in_box == b.?.payload_in_box;
}

/// Whether two proofs can join to one: they are the same proof, or they differ
/// only in their nonempty lender conjunctions. A proof with no lenders stays
/// apart from one with lenders, because a union with it would state a lender
/// the other edge never had.
fn summaryProofsJoinable(a: ?*const SummaryProvenance, b: ?*const SummaryProvenance) bool {
    if (a == b) return true;
    if (a == null or b == null) return false;
    return a.?.lender_reprs.len != 0 and b.?.lender_reprs.len != 0 and
        std.mem.eql(u32, a.?.holder_reprs, b.?.holder_reprs) and
        a.?.payload_source == b.?.payload_source and
        a.?.payload_projection.eql(b.?.payload_projection) and
        a.?.payload_taken == b.?.payload_taken and
        a.?.payload_in_box == b.?.payload_in_box;
}

const SummaryProvenanceContext = struct {
    pub fn hash(_: SummaryProvenanceContext, provenance: SummaryProvenance) u64 {
        var hasher = std.hash.Wyhash.init(0x6172635f70726f76);
        const lender_count: u32 = @intCast(provenance.lender_reprs.len);
        hasher.update(std.mem.asBytes(&lender_count));
        hasher.update(std.mem.sliceAsBytes(provenance.lender_reprs));
        const holder_count: u32 = @intCast(provenance.holder_reprs.len);
        hasher.update(std.mem.asBytes(&holder_count));
        hasher.update(std.mem.sliceAsBytes(provenance.holder_reprs));
        hasher.update(std.mem.asBytes(&provenance.payload_source));
        hasher.update(std.mem.asBytes(&provenance.payload_projection));
        hasher.update(std.mem.asBytes(&provenance.payload_taken));
        hasher.update(std.mem.asBytes(&provenance.payload_in_box));
        return hasher.final();
    }

    pub fn eql(_: SummaryProvenanceContext, a: SummaryProvenance, b: SummaryProvenance) bool {
        return std.mem.eql(u32, a.lender_reprs, b.lender_reprs) and
            std.mem.eql(u32, a.holder_reprs, b.holder_reprs) and
            a.payload_source == b.payload_source and
            a.payload_projection.eql(b.payload_projection) and
            a.payload_taken == b.payload_taken and
            a.payload_in_box == b.payload_in_box;
    }
};

const SummaryProvenanceInterner = std.HashMapUnmanaged(
    SummaryProvenance,
    *const SummaryProvenance,
    SummaryProvenanceContext,
    80,
);

/// Per-proc-local quotient-state entry used to compare states at join points
/// and to deduplicate walks of shared statement chains. Indices are dense
/// proc-local positions, not store local ids.
const LocalSummary = struct {
    /// Dense proc-local position this entry describes. Summaries list only
    /// their domain's positions, ascending; an absent position is unbound
    /// with no conditional-cell facts.
    dense: u32 = 0,
    class: LocalClass,
    /// Lowest dense position bound to the same value (alias-set representative).
    repr: u32,
    /// Ownership units on the value (owned class only).
    balance: u32,
    /// Allocated only for an alias class with lender, holder, or payload
    /// provenance. Aliases share their representative's pointer.
    provenance: ?*const SummaryProvenance = null,
    /// True when the summarized value is a borrowed proc parameter's value:
    /// live for the whole call by ABI even while it transiently carries an
    /// ownership unit, so rebuilt states must keep it readable after the
    /// unit moves on.
    abi_live: bool = false,
    /// True when the summarized value is immortal (design.md "Borrows Beyond
    /// One Lender"): an image literal or a value built only from immortal
    /// parts, exempt from the leak check and always live (so `abi_live` is
    /// set too). An entry immortal in one state and mortal in another meets
    /// to the mortal entry (`immortalMeetsMortal`).
    immortal: bool = false,
    /// The payload's producer-declared conditional state is unresolved on this
    /// path. This is independent of ownership class because the cell can be
    /// physically uninitialized until its explicit refining switch.
    maybe_uninitialized_unresolved: bool = false,
    /// At least one represented path already spent this conditional cell.
    /// Unlike ownership mode, this is a may-fact and joins by union.
    maybe_uninitialized_released: bool = false,
    /// For conditional-owned locals: raw local id of the presence condition.
    condition: OptionalU32,
    /// For conditional-owned locals: presence mask on `condition`.
    condition_mask: u64,
    /// For owned locals: fields of the value already claimed by field takes.
    /// Set identically on every member of the alias set.
    claims: ClaimSet = .{},
    /// For owned locals: fields further units of the value gave away
    /// (`RepeatClaims`). Set identically on every member of the alias set.
    repeat_claims: ?*const RepeatClaims = null,
    /// Discriminant the value is proven to hold on every represented path, if
    /// any. Joins meet it: paths that disagree forget the variant
    /// rather than walking separately. That loses nothing a residual dispatch
    /// needs, because a path that took a variant's fields carries claims, and
    /// claims already keep such paths in their own group.
    known_variant: collections.OptionalU32 = .none,
    /// For a direct call's result whose refining switch lies ahead: what the
    /// represented paths hold the call to have handed back. Paths with
    /// different answers hold different units, so they stay apart.
    decided_outcome: ?DecidedOutcome = null,
};

const unbound_summary = LocalSummary{ .class = .unbound, .repr = 0, .balance = 0, .condition = .none, .condition_mask = 0 };

/// Association between a scalar discriminant local and the summarized
/// tag-union container whose discriminant it holds. Carried in join and
/// memo summaries so a later switch on the discriminant local still knows
/// which container's `known_variant` it tests and refines.
const VariantDiscriminantSummary = struct {
    /// Raw `LocalId` of the scalar discriminant local.
    local: u32,
    /// Dense proc-local position of the container's alias-class representative
    /// in the accompanying `LocalSummary` slice.
    container_repr: u32,
};

/// Quotient summary of a state, pairing per-local ownership/variant entries
/// with scalar discriminant-to-container associations.
const Summary = struct {
    locals: []const LocalSummary,
    variant_discriminants: []const VariantDiscriminantSummary = &.{},
};

/// Walks two ascending summaries position by position. A position absent
/// from one side is unbound there, with no conditional-cell facts.
const SummaryPairs = struct {
    a: []const LocalSummary,
    b: []const LocalSummary,
    i: usize = 0,
    j: usize = 0,

    const Pair = struct { dense: u32, a: LocalSummary, b: LocalSummary };

    /// The dense position of an exhausted side: past every real position,
    /// so `@min` keeps the other side's.
    const exhausted: u32 = std.math.maxInt(u32);

    fn next(self: *SummaryPairs) ?Pair {
        const a_dense = if (self.i < self.a.len) self.a[self.i].dense else exhausted;
        const b_dense = if (self.j < self.b.len) self.b[self.j].dense else exhausted;
        const dense = @min(a_dense, b_dense);
        if (dense >= exhausted) return null;
        var pair = Pair{ .dense = dense, .a = unbound_summary, .b = unbound_summary };
        if (a_dense == dense) {
            pair.a = self.a[self.i];
            self.i += 1;
        }
        if (b_dense == dense) {
            pair.b = self.b[self.j];
            self.j += 1;
        }
        return pair;
    }
};

const LocalClass = enum(u8) {
    unbound,
    owned,
    conditional_owned,
    borrowed,
    /// An inline struct or copied list descriptor whose RC unit is gone. Its
    /// representation remains available only for same-value aliases and
    /// non-RC field or descriptor reads; no operation may observe or consume
    /// RC state through it.
    representation,
};

const JoinRecord = struct {
    body: LIR.CFStmtId,
    params: LIR.LocalSpan,
    /// Lexical region slot of the join's body.
    region: u32,
    /// Dense proc-local positions whose entry state the join body relies on:
    /// every local the body subtree reads before rebinding. Jump states must
    /// agree only on these; everything else was settled before the jump.
    relevant: arc_liveness.Row,
    /// Dense proc-local positions declared maybe-uninitialized by this join,
    /// ascending.
    maybe_uninitialized: []const u32,
    /// Joined entry-state abstractions. Every jump summary is absorbed into
    /// exactly one group (see `absorbJoinSummary`); the body is certified
    /// once per group state, re-walked only when absorbing a summary strictly
    /// refines its must-alias partition or adds a may-already-released fact.
    groups: std.ArrayList(JoinGroup),
};

/// One joined entry-state abstraction at a join point, covering every
/// mode-compatible jump summary absorbed into it.
///
/// The group state is itself a summary vector: per dense proc-local, the
/// per-name ownership mode (`class`, `condition`/`condition_mask`, sparse
/// `provenance`) is identical across all absorbed summaries, `repr` encodes
/// the *meet* (common refinement) of their must-alias partitions, `balance`
/// carries the per-fine-class attributed units, and sparse `provenance`
/// retains any dormant liveness proof independently of ownership. A
/// maybe-uninitialized cell's released bit is a may-fact unioned across
/// members, so a possible repeated guarded use is certified once rather
/// than creating separate groups. Walking
/// the body under this state certifies every absorbed summary at once—see
/// the module doc comment for why a walk under the finer partition covers
/// the coarser member states.
const JoinGroup = struct {
    summary: []LocalSummary,
    /// Discriminant-to-container associations agreed upon across every jump
    /// absorbed into this group, sorted ascending by `local`. Met by
    /// intersection across incoming jumps.
    variant_discriminants: []VariantDiscriminantSummary = &.{},
    /// A body walk with the group's current state is queued on the work
    /// stack; refinements while queued are picked up when the walk starts.
    queued: bool,
    /// Counts the refinements of `summary`. A walk covers exactly the
    /// arrivals absorbed at or before the version it started from.
    version: u32 = 0,
    /// Entry jumps absorbed into this group, each with its frame.
    arrivals: std.ArrayList(Arrival) = .empty,
    /// What this group's walks left for the enclosing region to replay
    /// against each arrival's frame.
    records: std.ArrayList(FrameRecord) = .empty,
    /// One record per distinct effect: a jump is identified by its target
    /// and the summary its target computes for it, so jumps the target
    /// cannot tell apart replay once.
    record_lookup: std.AutoHashMapUnmanaged(FrameRecordKey, u32) = .empty,
    /// One arrival per walk and frame summary. An arrival repeating an
    /// earlier one's walk and frame summary is covered by every walk that
    /// covers the earlier one (versions only grow), and each replay or
    /// terminal check against it repeats the earlier one's exactly, so it is
    /// not registered.
    arrival_lookup: std.AutoHashMapUnmanaged(ArrivalKey, void) = .empty,
    /// Highest version of a walk of this group that reached a terminal.
    /// Every frame such a walk covers must already be balanced there.
    terminal_version: ?u32 = null,

    fn asSummary(self: *const JoinGroup) Summary {
        return .{ .locals = self.summary, .variant_discriminants = self.variant_discriminants };
    }
};

const FrameRecordKey = struct {
    target: u32,
    digest: u64,
};

const ArrivalKey = struct {
    walk: u32,
    digest: u64,
};

/// One body walk of a join group (or the proc body walk, slot 0). Segments
/// carry their walk; a walk's region is its join's lexical body.
const Walk = struct {
    join: ?LIR.JoinPointId,
    group: usize,
    version: u32,
};

/// An entry jump into a join from the region its statement sits in. Entry
/// summaries cover only the relevant locals the join's region mentions; every
/// other relevant local of the entry state is the frame. The join's region
/// never names a frame local and, by the alias and provenance closure of the
/// summary domain, never reaches a frame value, so the frame passes the
/// whole region unchanged. Walks therefore track only the summarized part,
/// and what they leave for the enclosing region is replayed per arrival.
const Arrival = struct {
    /// Walk the entry jump was taken in.
    walk: u32,
    /// The entry state restricted to its frame locals and the values they
    /// reach.
    frame: State,
    version: u32,
    /// Set once a terminal reached inside the region has checked this
    /// frame for leaks.
    terminal_checked: bool = false,
};

/// A jump leaving a join region, which the enclosing region replays
/// against each arrival's frame.
const FrameRecord = struct {
    /// Walk that produced the record; its version selects the arrivals it
    /// covers.
    walk: u32,
    target: LIR.JoinPointId,
    /// The walk state at the jump.
    state: State,
};

/// Result of absorbing one jump summary into a join's groups.
const AbsorbOutcome = union(enum) {
    /// The summary is covered by this group's already-walked state.
    covered: usize,
    /// This group must be (re)walked: it was created for the summary, or
    /// absorbing the summary refined its partition.
    walk: usize,
};

const MemoEntry = struct {
    stmt: u32,
    /// Walk the memoized state belongs to. Records are per walk, so a state
    /// reached in another walk is not a repeat.
    walk: u32,
    digest: u64,
};

const ScalarFact = struct { value: u32, from_variant: bool };
const ScalarFacts = collections.DenseMapUnmanaged(LIR.LocalId, ScalarFact);

const WorkItem = union(enum) {
    segment: Segment,
    join_body: JoinWalk,
    replay: Replay,
};

/// One frame record of a join group to replay against one of its arrivals.
const Replay = struct {
    join: LIR.JoinPointId,
    group: u32,
    arrival: u32,
    record: u32,
};

const JoinWalk = struct {
    join: LIR.JoinPointId,
    group: usize,
};

/// Finish pending paths before walking their joined state. Components are
/// ordered by actual control-flow dependencies; loop components converge
/// before downstream continuations run. FIFO order within a component lets
/// already pending arrivals refine a queued group before its next walk.
const WorkQueue = struct {
    const PendingJoin = struct { walk: JoinWalk, component: u32, sequence: usize };
    const Joins = std.PriorityQueue(PendingJoin, void, order);

    segments: std.ArrayList(Segment) = .empty,
    replays: std.ArrayList(Replay) = .empty,
    joins: Joins,
    components: *const collections.DenseMap(LIR.JoinPointId, u32),
    sequence: usize = 0,

    fn order(_: void, a: PendingJoin, b: PendingJoin) std.math.Order {
        const component_order = std.math.order(a.component, b.component);
        return if (component_order == .eq) std.math.order(a.sequence, b.sequence) else component_order;
    }

    fn init(components: *const collections.DenseMap(LIR.JoinPointId, u32)) WorkQueue {
        return .{ .joins = .empty, .components = components };
    }

    fn deinit(self: *WorkQueue, allocator: Allocator) void {
        self.segments.deinit(allocator);
        self.replays.deinit(allocator);
        self.joins.deinit(allocator);
    }

    fn append(self: *WorkQueue, allocator: Allocator, item: WorkItem) Allocator.Error!void {
        switch (item) {
            .segment => |segment| try self.segments.append(allocator, segment),
            .replay => |replay| try self.replays.append(allocator, replay),
            .join_body => |walk| {
                try self.joins.push(allocator, .{
                    .walk = walk,
                    .component = self.components.get(walk.join) orelse
                        base.invariant("ARC borrow certifier invariant violated: queued join {d} has no liveness component", .{@backingInt(walk.join)}),
                    .sequence = self.sequence,
                });
                self.sequence += 1;
            },
        }
    }

    fn pop(self: *WorkQueue) ?WorkItem {
        if (self.segments.pop()) |segment| return .{ .segment = segment };
        if (self.replays.pop()) |replay| return .{ .replay = replay };
        if (self.joins.pop()) |pending| return .{ .join_body = pending.walk };
        return null;
    }
};

/// Each fine alias class is the intersection of exactly one class from each
/// incoming partition, so its ownership variable occurs in exactly two sum
/// constraints. Keep those two edges explicit and propagate each solution
/// once, rather than rebuilding member lists or rescanning every equation.
const JoinMeetScratch = struct {
    const Constraint = struct { remaining: u64 = 0, unknown: u32 = 0, unknown_xor: u32 = 0 };
    pairs: std.AutoHashMapUnmanaged(u64, u32) = .empty,
    reprs: std.ArrayList(u32) = .empty,
    units: std.ArrayList(u64) = .empty,
    constraints: std.ArrayList(Constraint) = .empty,
    work: std.ArrayList(usize) = .empty,

    fn deinit(self: *JoinMeetScratch, allocator: Allocator) void {
        self.pairs.deinit(allocator);
        self.reprs.deinit(allocator);
        self.units.deinit(allocator);
        self.constraints.deinit(allocator);
        self.work.deinit(allocator);
    }

    fn solve(self: *JoinMeetScratch, allocator: Allocator, left: []const LocalSummary, right: []const LocalSummary) Allocator.Error!bool {
        const n = left.len;
        std.debug.assert(right.len == n);
        try self.reprs.resize(allocator, n);
        try self.units.resize(allocator, n);
        @memset(self.units.items, 0);
        try self.constraints.resize(allocator, 2 * n);
        @memset(self.constraints.items, .{});
        self.pairs.clearRetainingCapacity();
        self.work.clearRetainingCapacity();
        try self.work.ensureTotalCapacity(allocator, 2 * n);

        var unknown_count: usize = 0;
        for (left, right, 0..) |a, b, dense| {
            // An unbound position has no representative; the commit never
            // reads its entry.
            if (a.class == .unbound) continue;
            const pair = (@as(u64, a.repr) << 32) | b.repr;
            const entry = try self.pairs.getOrPut(allocator, pair);
            if (!entry.found_existing) entry.value_ptr.* = @intCast(dense);
            self.reprs.items[dense] = entry.value_ptr.*;
            // Only the first name of a fine class contributes a variable.
            if (entry.found_existing or (a.class != .owned and a.class != .conditional_owned)) continue;
            unknown_count += 1;
            for ([_]usize{ a.repr, n + b.repr }, [_]u64{ a.balance, b.balance }) |index, total| {
                const constraint = &self.constraints.items[index];
                constraint.remaining = total;
                constraint.unknown += 1;
                constraint.unknown_xor ^= @intCast(dense);
                join_constraint_steps += 1;
            }
        }
        for (self.constraints.items, 0..) |constraint, index| {
            if (constraint.unknown == 1) self.work.appendAssumeCapacity(index);
        }
        while (self.work.pop()) |index| {
            const constraint = self.constraints.items[index];
            if (constraint.unknown == 0) continue;
            std.debug.assert(constraint.unknown == 1);
            // An owned fine class must receive a strictly positive unit count.
            if (constraint.remaining == 0) return false;
            const repr = constraint.unknown_xor;
            const units = constraint.remaining;
            std.debug.assert(self.units.items[repr] == 0);
            self.units.items[repr] = units;
            unknown_count -= 1;
            for ([_]usize{ left[repr].repr, n + right[repr].repr }) |incident| {
                const affected = &self.constraints.items[incident];
                join_constraint_steps += 1;
                if (units > affected.remaining) return false;
                affected.remaining -= units;
                affected.unknown -= 1;
                affected.unknown_xor ^= repr;
                if (affected.unknown == 0) {
                    if (affected.remaining != 0) return false;
                } else if (affected.unknown == 1) {
                    self.work.appendAssumeCapacity(incident);
                }
            }
        }
        // Underdetermined intersections require separate exact entry groups.
        return unknown_count == 0;
    }
};

const MentionSite = struct { dense: u32, region: u32 };
const ScalarWriteSite = struct { local: u32, region: u32 };
const ScalarWriteEnter = struct { local: u32, enter: u32 };

const RegionEdge = struct { region: u32, parent: u32 };

const Segment = struct {
    cursor: LIR.CFStmtId,
    state: State,
    /// Scalar facts of the path that reached this segment. A branch continues
    /// its path, so a fact proven before the branch, like a literal read by a
    /// comparison inside an arm, still holds in each arm.
    scalars: ScalarFacts = .empty,
    /// Join whose body walk produced this segment, for diagnostics.
    origin_join: ?LIR.JoinPointId = null,
    /// Walk this segment belongs to.
    walk: u32 = 0,
};

/// Flow-insensitive producer identity for an erased-callable local. Only exact
/// representation-transparent `assign_ref` operations create an alias edge;
/// every other definition starts a new allocation identity, and multiple
/// definitions make the identity unavailable for reuse certification.
const ErasedCallOwnerCheck = struct {
    stmt: LIR.CFStmtId,
    closure: LIR.LocalId,
    reuse_source: LIR.LocalId,
};

const Certifier = struct {
    allocator: Allocator,
    store: *const LirStore,
    layouts: *const layout_mod.Store,
    sigs: arc_sig.SigTable,
    rc_local: []const bool,
    maybe_uninitialized: *const MaybeUninitializedConditions,
    values: std.ArrayList(ValueInfo) = .empty,
    lender_arena: base.SingleThreadArena,
    /// Persistent path-state nodes share this procedure-scoped lifetime.
    state_arena: base.SingleThreadArena,
    records: collections.DenseMap(LIR.JoinPointId, JoinRecord),
    memo: std.AutoHashMap(MemoEntry, void),
    /// Statements with more than one structural predecessor. Only these
    /// statements can be revisited by distinct control-flow walks, so only
    /// these need quotient-state memoization.
    memo_points: collections.DenseMap(LIR.CFStmtId, void),
    /// Structural predecessor counts (saturating at 2) of the statements
    /// `collectMemoPoints` reaches, and the statements it has walked. Both
    /// are kept for their capacity across procedures and hold only the
    /// current procedure's statements.
    memo_predecessors: collections.DenseMap(LIR.CFStmtId, u8),
    memo_walked: collections.DenseMap(LIR.CFStmtId, void),
    summary_scratch: std.ArrayList(LocalSummary) = .empty,
    variant_discriminant_summary_scratch: std.ArrayList(VariantDiscriminantSummary) = .empty,
    variant_discriminant_meet_scratch: std.ArrayList(VariantDiscriminantSummary) = .empty,
    align_left_scratch: std.ArrayList(LocalSummary) = .empty,
    align_right_scratch: std.ArrayList(LocalSummary) = .empty,
    solve_left_scratch: std.ArrayList(LocalSummary) = .empty,
    solve_right_scratch: std.ArrayList(LocalSummary) = .empty,
    join_meet_scratch: JoinMeetScratch = .{},
    repr_scratch: collections.DenseMap(ValueId, u32),
    /// Hash-conses sparse descriptors within one proc so join comparisons
    /// usually reduce to pointer equality and repeated walks retain no copies.
    provenance_interner: SummaryProvenanceInterner = .empty,
    /// Reused while normalizing sparse provenance for one summary entry.
    provenance_value_scratch: std.ArrayList(ValueId) = .empty,
    provenance_lender_scratch: std.ArrayList(u32) = .empty,
    provenance_holder_scratch: std.ArrayList(u32) = .empty,
    provenance_relevant_work: std.ArrayList(u32) = .empty,
    /// Dense position per reference-counted store local used by the proc
    /// being certified, absent otherwise. Retained across procs: each proc
    /// clears only its own locals, and growth adds absent (zero) entries.
    local_dense: std.ArrayList(collections.OptionalU32) = .empty,
    /// Reference-counted store local id per dense position.
    proc_locals: std.ArrayList(LIR.LocalId) = .empty,
    /// The dynamic products of the proc being certified that are views into
    /// bytes the proc's own locals hold; see `collectInlineViews`.
    inline_views: collections.DenseMapUnmanaged(LIR.LocalId, void) = .empty,
    /// Join bodies of the proc being certified, for jump-following scans.
    join_bodies: collections.DenseMap(LIR.JoinPointId, LIR.CFStmtId),
    /// The records the current procedure builds out of its own parameters.
    /// Empty for a procedure that hands no parameter back.
    param_records: ParamRecords,
    /// Forward topological component per join in the final-LIR control graph.
    join_components: collections.DenseMap(LIR.JoinPointId, u32),
    /// Per-proc cache for join-body read-before-rebind sets. These bitsets use
    /// dense proc-local positions, so the cache is cleared at each proc boundary.
    reads_before_rebind_cache: collections.DenseMap(LIR.CFStmtId, arc_liveness.Row),
    /// Backs the current proc's read-before-rebind rows.
    liveness_arena: base.SingleThreadArena,
    /// Exact erased-allocation producer relation for the current proc, plus
    /// calls checked after every reachable definition has been collected.
    erased_owners: erased_owner.Owners,
    erased_call_owner_checks: std.ArrayList(ErasedCallOwnerCheck) = .empty,
    /// Result discriminants independently reached while certifying the
    /// current outcome-specialized proc.
    seen_outcomes: std.AutoHashMap(u32, void),
    /// Whether some switch on a call's result has an arm for a variant the
    /// callee never returns. The solve reads such an arm too, so it can publish
    /// an outcome no call of the procedure yields, whose row is then about
    /// nothing.
    has_vacant_arm: bool = false,
    /// Lexical join regions of the current proc. Slot 0 is the proc body and
    /// every join body is one slot, with its parent slot and its preorder
    /// interval in the region tree: a region contains another exactly when
    /// its interval contains the other's entry. The proc body has no parent.
    region_parent: std.ArrayList(collections.OptionalU32) = .empty,
    region_enter: std.ArrayList(u32) = .empty,
    region_exit: std.ArrayList(u32) = .empty,
    region_of_join: collections.DenseMap(LIR.JoinPointId, u32),
    /// Further regions reaching a join statement besides its parent region
    /// (a continuation shared with an enclosing region), by
    /// `join_region << 32 | region`.
    join_statement_regions: std.AutoHashMapUnmanaged(u64, void) = .empty,
    /// Parents of a join body region besides its tree parent, where sibling
    /// regions share the continuation holding the join's statement.
    region_extra_parents: std.ArrayList(RegionEdge) = .empty,
    region_nest_stack: std.ArrayList(u32) = .empty,
    /// Region of the statement `collectProcLocals` is visiting.
    collect_region: u32 = 0,
    /// Every reference to a refcounted local while collecting, by region.
    mention_sites: std.ArrayList(MentionSite) = .empty,
    /// Per dense local, the ascending distinct preorder entries of the
    /// regions naming it: `mention_enters[mention_starts[d]..mention_starts[d + 1]]`.
    mention_starts: std.ArrayList(u32) = .empty,
    mention_enters: std.ArrayList(u32) = .empty,
    /// Every write to a non-refcounted local inside a join body region, used
    /// to avoid keeping stale frame discriminant associations across an inner
    /// join that overwrites the scalar local.
    scalar_write_sites: std.ArrayList(ScalarWriteSite) = .empty,
    scalar_write_enters: std.ArrayList(ScalarWriteEnter) = .empty,
    /// Walks of the current proc; slot 0 is the proc body walk.
    walks: std.ArrayList(Walk) = .empty,
    /// Walks whose terminals still need carrying out to enclosing frames.
    terminal_walks: std.ArrayList(u32) = .empty,
    /// Summary domain under construction, by dense position.
    domain_scratch: collections.DenseMap(u32, void),
    domain_list_scratch: std.ArrayList(u32) = .empty,
    /// Values carried by a relevant bound local, to that local's lowest dense
    /// position.
    carrier_scratch: collections.DenseMap(ValueId, u32),
    /// Position of each dense local's entry in `summary_scratch`.
    summary_index_scratch: collections.DenseMap(u32, u32),
    /// Relevant positions the summarized state binds, ascending.
    relevant_bound_scratch: std.ArrayList(u32) = .empty,
    /// Exact scalar facts within one straight-line segment. Equality of a
    /// tag's known discriminant with a numeric literal is a tag test just
    /// like switching on the discriminant itself.
    segment_scalars: ScalarFacts = .empty,
    /// Every local the current procedure defines, mapped to the value of its
    /// integer literal when that literal is its only definition. Such a
    /// local holds that value wherever it is read, on every path, so its
    /// fact holds beyond the segment that defines it.
    literal_locals: collections.DenseMapUnmanaged(LIR.LocalId, collections.OptionalU32) = .empty,
    /// Bound positions the join's body never reads that are nonetheless
    /// relevant to one summary: each is the only carrier of a container in a
    /// relevant value's payload chain.
    provenance_carrier_scratch: collections.DenseMap(u32, void),
    /// Values bound to a position of the summary domain.
    domain_values_scratch: collections.DenseMap(ValueId, void),
    value_reach_seen: collections.DenseMap(ValueId, void),
    value_reach_stack: std.ArrayList(ValueId) = .empty,
    /// Values the target of `copyReachedValues` binds to some local.
    target_carried_scratch: collections.DenseMap(ValueId, void),
    /// Scratch bitset over values, reused by the liveness and borrow-anchor
    /// chain walks. Both walks unset every bit they set on the way out, so
    /// the set is all zero between top-level calls and only ever needs to
    /// track the value count.
    value_walk_scratch: std.bit_set.DynamicBitSetUnmanaged = .{},
    /// Per value, the last `State.liveness` it was proven live under; zero,
    /// which no state has, before any proof.
    proven_live: std.ArrayList(u64) = .empty,
    last_liveness: u64 = 0,
    diag: *Diagnostic,
    work_stats: ?*CertifierWorkStats,
    /// Immutable layout claim sets survive per-procedure state-arena resets.
    claim_layouts: std.AutoHashMapUnmanaged(layout_mod.Idx, ClaimSet) = .empty,
    /// Scratch for one `dyn` statement's operands.
    dyn_operands: std.ArrayList(LIR.LocalId) = .empty,
    claim_arena: base.SingleThreadArena,
    /// Proc and statement being certified; written by `certifyProc` and
    /// `runSegment` before any read.
    current_proc: LIR.LirProcSpecId = undefined,
    current_sig: arc_sig.RcSig = arc_sig.RcSig.all_owned,
    current_proc_body: LIR.CFStmtId = undefined,
    /// The locals an outcome-specialized procedure returns, whose
    /// constructors are its discriminant witnesses. Empty for any other.
    returned_locals: collections.DenseMap(LIR.LocalId, void),
    current_stmt: LIR.CFStmtId = undefined,
    /// Join whose body the current segment certifies, for diagnostics.
    current_origin_join: ?LIR.JoinPointId = null,

    fn initStore(
        allocator: Allocator,
        store: *const LirStore,
        layouts: *const layout_mod.Store,
        sigs: arc_sig.SigTable,
        rc_local: []const bool,
        maybe_uninitialized: *const MaybeUninitializedConditions,
        diag: *Diagnostic,
        work_stats: ?*CertifierWorkStats,
    ) Certifier {
        return .{
            .allocator = allocator,
            .store = store,
            .layouts = layouts,
            .sigs = sigs,
            .rc_local = rc_local,
            .maybe_uninitialized = maybe_uninitialized,
            .lender_arena = base.SingleThreadArena.init(allocator),
            .state_arena = base.SingleThreadArena.init(allocator),
            .claim_arena = base.SingleThreadArena.init(allocator),
            .records = collections.DenseMap(LIR.JoinPointId, JoinRecord).init(allocator),
            .memo = std.AutoHashMap(MemoEntry, void).init(allocator),
            .repr_scratch = collections.DenseMap(ValueId, u32).init(allocator),
            .join_bodies = collections.DenseMap(LIR.JoinPointId, LIR.CFStmtId).init(allocator),
            .param_records = .init(allocator),
            .memo_points = collections.DenseMap(LIR.CFStmtId, void).init(allocator),
            .memo_predecessors = collections.DenseMap(LIR.CFStmtId, u8).init(allocator),
            .memo_walked = collections.DenseMap(LIR.CFStmtId, void).init(allocator),
            .join_components = collections.DenseMap(LIR.JoinPointId, u32).init(allocator),
            .region_of_join = collections.DenseMap(LIR.JoinPointId, u32).init(allocator),
            .domain_scratch = collections.DenseMap(u32, void).init(allocator),
            .carrier_scratch = collections.DenseMap(ValueId, u32).init(allocator),
            .target_carried_scratch = collections.DenseMap(ValueId, void).init(allocator),
            .provenance_carrier_scratch = collections.DenseMap(u32, void).init(allocator),
            .summary_index_scratch = collections.DenseMap(u32, u32).init(allocator),
            .domain_values_scratch = collections.DenseMap(ValueId, void).init(allocator),
            .value_reach_seen = collections.DenseMap(ValueId, void).init(allocator),
            .reads_before_rebind_cache = collections.DenseMap(LIR.CFStmtId, arc_liveness.Row).init(allocator),
            .liveness_arena = base.SingleThreadArena.init(allocator),
            .erased_owners = erased_owner.Owners.init(allocator),
            .seen_outcomes = std.AutoHashMap(u32, void).init(allocator),
            .returned_locals = .init(allocator),
            .diag = diag,
            .work_stats = work_stats,
        };
    }

    fn deinit(self: *Certifier) void {
        self.values.deinit(self.allocator);
        self.lender_arena.deinit();
        self.state_arena.deinit();
        self.claim_layouts.deinit(self.allocator);
        self.dyn_operands.deinit(self.allocator);
        self.claim_arena.deinit();
        self.clearRecords();
        self.records.deinit();
        self.memo.deinit();
        self.memo_points.deinit();
        self.memo_predecessors.deinit();
        self.memo_walked.deinit();
        self.summary_scratch.deinit(self.allocator);
        self.variant_discriminant_summary_scratch.deinit(self.allocator);
        self.variant_discriminant_meet_scratch.deinit(self.allocator);
        self.align_left_scratch.deinit(self.allocator);
        self.align_right_scratch.deinit(self.allocator);
        self.solve_left_scratch.deinit(self.allocator);
        self.solve_right_scratch.deinit(self.allocator);
        self.join_meet_scratch.deinit(self.allocator);
        self.repr_scratch.deinit();
        self.provenance_interner.deinit(self.allocator);
        self.provenance_value_scratch.deinit(self.allocator);
        self.provenance_lender_scratch.deinit(self.allocator);
        self.provenance_holder_scratch.deinit(self.allocator);
        self.provenance_relevant_work.deinit(self.allocator);
        self.local_dense.deinit(self.allocator);
        self.proc_locals.deinit(self.allocator);
        self.inline_views.deinit(self.allocator);
        self.join_bodies.deinit();
        self.param_records.deinit();
        self.clearReadsBeforeRebindCache();
        self.join_components.deinit();
        self.region_parent.deinit(self.allocator);
        self.region_enter.deinit(self.allocator);
        self.region_exit.deinit(self.allocator);
        self.region_of_join.deinit();
        self.join_statement_regions.deinit(self.allocator);
        self.region_extra_parents.deinit(self.allocator);
        self.region_nest_stack.deinit(self.allocator);
        self.mention_sites.deinit(self.allocator);
        self.mention_starts.deinit(self.allocator);
        self.mention_enters.deinit(self.allocator);
        self.scalar_write_sites.deinit(self.allocator);
        self.scalar_write_enters.deinit(self.allocator);
        self.walks.deinit(self.allocator);
        self.terminal_walks.deinit(self.allocator);
        self.domain_scratch.deinit();
        self.domain_list_scratch.deinit(self.allocator);
        self.carrier_scratch.deinit();
        self.target_carried_scratch.deinit();
        self.provenance_carrier_scratch.deinit();
        self.summary_index_scratch.deinit();
        self.relevant_bound_scratch.deinit(self.allocator);
        self.segment_scalars.deinit(self.allocator);
        self.literal_locals.deinit(self.allocator);
        self.domain_values_scratch.deinit();
        self.value_reach_seen.deinit();
        self.value_reach_stack.deinit(self.allocator);
        self.reads_before_rebind_cache.deinit();
        self.liveness_arena.deinit();
        self.erased_owners.deinit();
        self.erased_call_owner_checks.deinit(self.allocator);
        self.seen_outcomes.deinit();
        self.returned_locals.deinit();
        self.value_walk_scratch.deinit(self.allocator);
        self.proven_live.deinit(self.allocator);
    }

    fn clearRecords(self: *Certifier) void {
        var iter = self.records.valueIterator();
        while (iter.next()) |record| {
            self.allocator.free(record.maybe_uninitialized);
            for (record.groups.items) |*group| {
                self.allocator.free(group.summary);
                self.allocator.free(group.variant_discriminants);
                group.arrivals.deinit(self.allocator);
                group.records.deinit(self.allocator);
                group.record_lookup.deinit(self.allocator);
                group.arrival_lookup.deinit(self.allocator);
            }
            record.groups.deinit(self.allocator);
        }
        self.records.clearRetainingCapacity();
    }

    fn clearReadsBeforeRebindCache(self: *Certifier) void {
        self.join_components.clearRetainingCapacity();
        self.reads_before_rebind_cache.clearRetainingCapacity();
        _ = self.liveness_arena.reset(.retain_capacity);
    }

    fn fail(self: *Certifier, comptime fmt: []const u8, args: anytype) error{Certification} {
        const full_args = .{
            @backingInt(self.current_proc),
            @backingInt(self.current_stmt),
        } ++ args;
        self.diag.context_proc = self.current_proc;
        self.diag.context_stmt = self.current_stmt;
        self.diag.context_proc = self.current_proc;
        self.diag.set("proc={d} stmt={d}: " ++ fmt, full_args);
        return error.Certification;
    }

    fn isRc(self: *const Certifier, local: LIR.LocalId) bool {
        const index = @backingInt(local);
        if (index >= self.rc_local.len) return false;
        return self.rc_local[index];
    }

    fn denseOf(self: *const Certifier, local: LIR.LocalId) ?u32 {
        const index = @backingInt(local);
        if (index >= self.local_dense.items.len) return null;
        return self.local_dense.items[index].get();
    }

    fn newValue(
        self: *Certifier,
        origin: LIR.LocalId,
        lenders: []const ValueId,
        always_live: bool,
    ) Allocator.Error!ValueId {
        // Slot zero is reserved for `no_value`.
        if (self.values.items.len == 0) try self.values.append(self.allocator, .{ .origin = undefined, .lenders = &.{}, .always_live = false });
        const id: ValueId = @intCast(self.values.items.len);
        const stored_lenders: []const ValueId = if (lenders.len == 0)
            &.{}
        else
            try self.lender_arena.allocator().dupe(ValueId, lenders);
        try self.values.append(self.allocator, .{
            .origin = origin,
            .lenders = stored_lenders,
            .always_live = always_live,
        });
        return id;
    }

    fn bindFresh(
        self: *Certifier,
        state: *State,
        local: LIR.LocalId,
        units: i32,
        lenders: []const ValueId,
    ) CertifyError!ValueId {
        return self.bindFreshWithLifetime(state, local, units, lenders, false);
    }

    fn bindFreshWithLifetime(
        self: *Certifier,
        state: *State,
        local: LIR.LocalId,
        units: i32,
        lenders: []const ValueId,
        always_live: bool,
    ) CertifyError!ValueId {
        const value = try self.newValue(local, lenders, always_live);
        try state.addBalance(value, units);
        try state.bindValue(local, value);
        return value;
    }

    fn bindImmortal(self: *Certifier, state: *State, local: LIR.LocalId, units: i32) CertifyError!ValueId {
        const value = try self.newValue(local, &.{}, true);
        self.values.items[value].immortal = true;
        try state.addBalance(value, units);
        try state.bindValue(local, value);
        return value;
    }

    fn bindBorrowedFromImplicitLive(
        self: *Certifier,
        state: *State,
        local: LIR.LocalId,
    ) CertifyError!ValueId {
        const value = try self.newValue(local, &.{}, true);
        try state.bindValue(local, value);
        return value;
    }

    /// Reports whether the value is reachable-live: it carries a unit, is an
    /// ABI-borrowed parameter, sits inside a live holder, or borrows from
    /// values that are all reachable-live. A value with both a holder and
    /// lenders is live through either path: the holder keeps the moved unit's
    /// allocation alive, and live lenders keep the borrowed-from allocation
    /// alive.
    fn valueIsLive(self: *Certifier, state: *const State, value: ValueId) Allocator.Error!bool {
        const seen = try self.valueWalkScratch();
        return self.valueIsLiveSeen(state, value, seen);
    }

    /// The shared chain-walk scratch, grown to the current value count. The
    /// walks' unset-on-exit discipline keeps it all zero between top-level
    /// calls, so growing (zero-filled) is the only maintenance it needs.
    fn valueWalkScratch(self: *Certifier) Allocator.Error!*std.bit_set.DynamicBitSetUnmanaged {
        if (self.value_walk_scratch.bit_length < self.values.items.len) {
            try self.value_walk_scratch.resize(self.allocator, self.values.items.len, false);
        }
        return &self.value_walk_scratch;
    }

    fn valueIsLiveSeen(self: *Certifier, state: *const State, value: ValueId, seen: *std.bit_set.DynamicBitSetUnmanaged) Allocator.Error!bool {
        if (self.proven_live.items.len < self.values.items.len) {
            try self.proven_live.appendNTimes(self.allocator, 0, self.values.items.len - self.proven_live.items.len);
        }
        var liveness = LivenessWalk{ .certifier = self, .state = state, .seen = seen };
        return LivenessWalk.Eval.run(self.allocator, &liveness, value);
    }

    /// A value is live when it decides so itself, or through any of: its
    /// holder, or all of its (nonempty) lenders. `seen` holds the values on
    /// the current path, so a cycle is not live through itself.
    ///
    /// A `false` can rest on `seen`, but a `true` never does, so each value
    /// found live is recorded for the state's liveness id. A chain of borrows
    /// each made from the one before is then walked one link per borrow.
    const LivenessWalk = struct {
        certifier: *Certifier,
        state: *const State,
        seen: *std.bit_set.DynamicBitSetUnmanaged,

        const Eval = collections.AnyAll.Evaluation(ValueId, LivenessWalk);

        pub fn enter(self: *LivenessWalk, items: Eval.Items, value: ValueId) Allocator.Error!Eval.Expansion {
            const certifier = self.certifier;
            if (value == no_value or value >= certifier.values.items.len) return .{ .value = false };
            const value_index: usize = @intCast(value);
            if (self.seen.isSet(value_index)) return .{ .value = false };
            const info = certifier.values.items[value];
            if (certifier.work_stats) |stats| stats.liveness_visits += 1;
            if (info.always_live) return .{ .value = true };
            if (certifier.proven_live.items[value_index] == self.state.liveness) return .{ .value = true };
            self.seen.set(value_index);
            if (self.state.balanceOf(value) > 0 and !(certifier.claimsSpendUnit(self.state, value) catch |err| {
                self.seen.unset(value_index);
                return err;
            })) {
                self.seen.unset(value_index);
                return .{ .value = true };
            }
            errdefer self.seen.unset(value_index);
            const holder = self.state.holderOf(value);
            if (holder == no_value and info.lenders.len == 0) {
                self.seen.unset(value_index);
                return .{ .value = false };
            }
            if (holder != no_value) try items.add(holder);
            if (info.lenders.len != 0) {
                try items.group(.all, info.lenders.len);
                for (info.lenders) |lender| try items.add(lender);
            }
            return .{ .group = .any };
        }

        pub fn exit(self: *LivenessWalk, value: ValueId, live: ?bool) Allocator.Error!void {
            const value_index: usize = @intCast(value);
            self.seen.unset(value_index);
            if (live orelse false) self.certifier.proven_live.items[value_index] = self.state.liveness;
        }
    };

    /// Records the dead value's lender/holder chain in the diagnostic for
    /// panic context.
    fn describeValueChain(self: *Certifier, state: *const State, value: ValueId) void {
        var cursor = value;
        var steps: usize = 0;
        self.diag.chain_len = 0;
        while (steps < 8) : (steps += 1) {
            if (cursor == no_value or cursor >= self.values.items.len) return;
            const info = self.values.items[cursor];
            if (self.diag.chain_len < self.diag.chain.len) {
                self.diag.chain[self.diag.chain_len] = .{
                    .value = cursor,
                    .origin = info.origin,
                    .balance = state.balanceOf(cursor),
                    .holder = state.holderOf(cursor),
                    .always_live = info.always_live,
                    .lender_count = info.lenders.len,
                };
                self.diag.chain_len += 1;
            }
            const holder = state.holderOf(cursor);
            if (holder != no_value) {
                cursor = holder;
                continue;
            }
            if (info.lenders.len == 0) return;
            cursor = info.lenders[0];
        }
    }

    fn requireLive(self: *Certifier, state: *const State, local: LIR.LocalId) CertifyError!ValueId {
        if (!self.isRc(local)) return no_value;
        const value = state.valueOf(local);
        if (value == no_value) {
            self.diag.context_local = local;
            self.diag.context_proc = self.current_proc;
            return self.fail("use of unbound refcounted local {d}", .{@backingInt(local)});
        }
        if (!try self.valueIsLive(state, value)) {
            self.diag.context_local = local;
            self.diag.context_proc = self.current_proc;
            self.describeValueChain(state, value);
            if (self.current_origin_join) |join_id| {
                return self.fail("use of dead refcounted local {d} (walking body of join {d})", .{
                    @backingInt(local),
                    @backingInt(join_id),
                });
            }
            return self.fail("use of dead refcounted local {d}", .{@backingInt(local)});
        }
        return value;
    }

    fn isInlineProductRepresentation(self: *const Certifier, local: LIR.LocalId) bool {
        const value = self.store.getLocal(local);
        return self.layouts.getLayout(value.layout_idx).tag == .struct_ or
            (value.product != .none and (value.dyn.?.storage != .view or self.inline_views.contains(local)));
    }

    /// Collects the dynamic products that are views into bytes the proc's own
    /// locals hold: each is defined once, by the read of a field its
    /// container stores in place, and the container is an inline product too.
    /// Those bytes stay readable after every unit they name has left, as the
    /// container's own do. Any other view may point into an allocation, whose
    /// bytes last only as long as a unit holds it.
    fn collectInlineViews(self: *Certifier, proc_stmts: []const LIR.CFStmtId) Allocator.Error!void {
        self.inline_views.clearRetainingCapacity();
        var reads: collections.DenseMapUnmanaged(LIR.LocalId, ?LIR.LocalId) = .empty;
        defer reads.deinit(self.allocator);
        for (proc_stmts) |stmt_id| {
            const stmt = self.store.getCFStmt(stmt_id);
            const target = body_clone.definedTarget(stmt) orelse continue;
            const view = self.store.getLocal(target);
            if (view.product == .none or view.dyn.?.storage != .view) continue;
            const entry = try reads.getOrPut(self.allocator, target);
            entry.value_ptr.* = if (entry.found_existing or stmt != .assign_ref or stmt.assign_ref.op.kind != .field or
                self.readsBoxableField(stmt.assign_ref.op)) null else stmt.assign_ref.op.source;
        }
        while (true) {
            const known = self.inline_views.count();
            var views = reads.constIterator();
            while (views.next()) |view| {
                if (self.isInlineProductRepresentation(view.value_ptr.* orelse continue)) try self.inline_views.put(self.allocator, view.key_ptr.*, {});
            }
            if (self.inline_views.count() == known) return;
        }
    }

    /// Whether a field read's slot can hold its value in a recursion box.
    fn readsBoxableField(self: *const Certifier, op: LIR.RefOp) bool {
        return self.store.getLocal(op.source).product != .none and
            arc_dismantle.ProductFields.of(self.store, self.layouts, op.source).?.at(op.index).boxable;
    }

    /// Whether a value of this layout can be a representation shell: a struct,
    /// or a tag union, whose tag sits in its inline bytes.
    fn isShellLayout(self: *const Certifier, layout_idx: layout_mod.Idx) bool {
        return switch (self.layouts.getLayout(layout_idx).tag) {
            .struct_, .tag_union => true,
            .scalar,
            .box,
            .box_of_zst,
            .list,
            .list_of_zst,
            .closure,
            .erased_callable,
            .zst,
            .hole,
            .ptr,
            .dynamic,
            => false,
        };
    }

    fn isInlineAggregateRepresentation(self: *const Certifier, local: LIR.LocalId) bool {
        return self.isInlineProductRepresentation(local) or
            self.layouts.getLayout(self.store.getLocal(local).layout_idx).tag == .tag_union;
    }

    fn isListRepresentation(self: *const Certifier, local: LIR.LocalId) bool {
        const tag = self.layouts.getLayout(self.store.getLocal(local).layout_idx).tag;
        return tag == .list or tag == .list_of_zst;
    }

    /// A copied list descriptor remains readable after its buffer dies. Its
    /// ValueId still records the original allocation, so payload reads and
    /// retains must separately prove that allocation live with requireLive.
    fn requireListRepresentation(self: *Certifier, state: *const State, local: LIR.LocalId) CertifyError!ValueId {
        if (!self.isListRepresentation(local)) return self.fail("list representation read has non-list operand", .{});
        if (!self.isRc(local)) return no_value;
        const value = state.valueOf(local);
        if (value == no_value) return self.fail("use of unbound list representation {d}", .{@backingInt(local)});
        return value;
    }

    /// Requires only the inline representation of an aggregate, not an RC unit
    /// reachable through it. ARC may move or release every stored RC unit and
    /// still read an inline scalar sibling or union tag; operations that observe RC
    /// state continue to use `requireLive` instead.
    fn requireAggregateRepresentation(
        self: *Certifier,
        state: *const State,
        local: LIR.LocalId,
    ) CertifyError!ValueId {
        if (!self.isRc(local)) return no_value;
        if (!self.isInlineAggregateRepresentation(local)) return self.requireLive(state, local);
        const value = state.valueOf(local);
        if (value == no_value) {
            self.diag.context_local = local;
            self.diag.context_proc = self.current_proc;
            return self.fail("use of unbound aggregate representation {d}", .{@backingInt(local)});
        }
        return value;
    }

    /// Strict consumption: a transferred unit must exist when it leaves this
    /// proc's hands (call arguments, consumed low-level arguments, returns).
    /// A unit-less field-read value may instead claim its container's stored
    /// unit for that field (a field take).
    fn consumeUnit(self: *Certifier, state: *State, value: ValueId, local: LIR.LocalId) CertifyError!void {
        try self.consumeUnitRecording(state, value, local, null);
    }

    fn consumeUnitRecording(
        self: *Certifier,
        state: *State,
        value: ValueId,
        local: LIR.LocalId,
        mutations: ?*std.ArrayList(OwnershipMutation),
    ) CertifyError!void {
        if (value == no_value) return;
        if (!state.claimsOf(value).isEmpty()) {
            if (try self.consumeIntactSurplusUnit(state, value, mutations)) return;
            return self.fail("consumed partially dismantled local {d}", .{@backingInt(local)});
        }
        if (state.balanceOf(value) < 1) {
            const seen = try self.valueWalkScratch();
            if (try self.tryClaimSeen(state, value, seen, mutations)) return;
            return self.fail("consumed local {d} without an ownership unit", .{@backingInt(local)});
        }
        const before = state.balanceOf(value);
        try state.addBalance(value, -1);
        if (mutations) |list| try list.append(self.allocator, .{ .balance = .{
            .value = value,
            .before = before,
            .after = before - 1,
        } });
    }

    /// Attempts to spend the container's stored unit for the field this value
    /// was read from. A unit-less container may itself claim a complete
    /// projection from its parent, which certifies nested ownership-place
    /// transfers without flattening their runtime representation. Each stored
    /// unit can be claimed once; complete claim sets mark the corresponding
    /// unit spent (`claimsSpendUnit`) rather than releasable.
    fn tryClaim(self: *Certifier, state: *State, value: ValueId) Allocator.Error!bool {
        const seen = try self.valueWalkScratch();
        return try self.tryClaimSeen(state, value, seen, null);
    }

    /// A container that must claim its own unit from its parent before the
    /// field under it is claimed. When `settles_spent`, the container's one
    /// explicit unit is already fully spent by its claims: the parent's unit
    /// replaces it, so those claims settle and the field starts a fresh set.
    const PendingContainerClaim = struct {
        container: ValueId,
        claim: ClaimSet,
        existing: ClaimSet,
        settles_spent: bool = false,
        /// Earlier claims took some of the same fields from the container's
        /// other units.
        repeats: bool = false,
    };

    /// A range of a struct's ownership slots.
    const SlotRange = struct {
        first: u32,
        count: u32,
    };

    /// The parent a unit-less struct view reads its slots from in place, and
    /// the view's first slot there. An unstamped struct field read that holds
    /// no unit and has claimed nothing of its own is a view of its parent's
    /// slots; claims through it are claims of the parent's slots. A stamped
    /// take instead claims its whole field as a unit of its own.
    fn viewParent(self: *Certifier, state: *const State, value: ValueId) ?ViewLink {
        return self.readViewParent(state, value, .struct_);
    }

    /// The parent an unstamped tag union field read that holds no unit and
    /// has claimed nothing of its own copies its one slot from, and that
    /// slot there. Reading the union's payload reads that slot, so a payload
    /// read through the union checks the slot against the parent's claims.
    fn unionViewParent(self: *Certifier, state: *const State, value: ValueId) ?ViewLink {
        return self.readViewParent(state, value, .tag_union);
    }

    /// A unit-less view read out of a struct's slots, and where its slots
    /// start in that struct.
    const ViewLink = struct { parent: ValueId, first: u32 };

    fn readViewParent(self: *Certifier, state: *const State, value: ValueId, comptime view_tag: layout_mod.LayoutTag) ?ViewLink {
        if (state.balanceOf(value) != 0 or state.conditionalConditionOf(value) != null) return null;
        if (!state.claimsOf(value).isEmpty()) return null;
        const info = self.values.items[value];
        if (info.payload_source == no_value or info.payload_projection.kind != .field or info.payload_taken) return null;
        if (self.layouts.getLayout(self.store.getLocal(info.origin).layout_idx).tag != view_tag) return null;
        const parent = arc_dismantle.ProductFields.of(self.store, self.layouts, self.values.items[info.payload_source].origin) orelse return null;
        return .{
            .parent = info.payload_source,
            .first = parent.slotBase(info.payload_projection.first),
        };
    }

    /// The required claims of `container` within `range`.
    fn claimsInRange(self: *Certifier, required: ClaimSet, range: SlotRange) Allocator.Error!ClaimSet {
        var claim: ClaimSet = .{};
        var slot = range.first;
        while (slot < range.first + range.count) : (slot += 1) {
            if (required.contains(slot)) claim = try claim.withField(self.claim_arena.allocator(), slot);
        }
        return claim;
    }

    /// Claims walk up the projection chain: a container without a unit of
    /// its own claims it from its parent first. The chain is followed in a
    /// loop, and each container's own unit and field claim are recorded on
    /// the way back down once its parent's claim succeeds.
    fn tryClaimSeen(
        self: *Certifier,
        state: *State,
        root: ValueId,
        seen: *std.bit_set.DynamicBitSetUnmanaged,
        mutations: ?*std.ArrayList(OwnershipMutation),
    ) Allocator.Error!bool {
        return self.parentUnit(state, root, null, seen, mutations, .consume);
    }

    /// Observing the same projection uses the same availability proof,
    /// without settling balances or recording a claim on the path. The walk
    /// starts at the projection `root` denotes, or at the slots `own_slots`
    /// of `root` itself.
    fn parentUnit(
        self: *Certifier,
        state: *State,
        root: ValueId,
        own_slots: ?SlotRange,
        seen: *std.bit_set.DynamicBitSetUnmanaged,
        mutations: ?*std.ArrayList(OwnershipMutation),
        comptime mode: enum { observe, consume },
    ) Allocator.Error!bool {
        var marked = std.ArrayList(ValueId).empty;
        defer {
            for (marked.items) |value| seen.unset(@intCast(value));
            marked.deinit(self.allocator);
        }
        var pending = std.ArrayList(PendingContainerClaim).empty;
        defer pending.deinit(self.allocator);

        var value = root;
        // The slots a view's read addresses in the view's parent, once the
        // walk has passed through that view.
        var carried: ?SlotRange = null;
        var start = own_slots;
        var claimed = walk: while (true) {
            const container: ValueId, const range: SlotRange = if (start) |slots| own: {
                start = null;
                break :own .{ value, slots };
            } else projected: {
                if (value == no_value or value >= self.values.items.len) break :walk false;
                const value_index: usize = @intCast(value);
                if (seen.isSet(value_index)) break :walk false;
                try marked.ensureUnusedCapacity(self.allocator, 1);
                seen.set(value_index);
                marked.appendAssumeCapacity(value);

                const info = self.values.items[value];
                if (info.payload_source == no_value) break :walk false;
                const parent = info.payload_source;
                if (info.payload_projection.isNone()) break :walk false;
                // Consuming a value still in its slot's recursion box would
                // leave the box behind.
                if (mode == .consume and info.payload_in_box) break :walk false;
                const container_origin = self.values.items[parent].origin;
                const container_layout_idx = self.store.getLocal(container_origin).layout_idx;
                const container_layout = self.layouts.getLayout(container_layout_idx);
                const projected_range: SlotRange = switch (container_layout.tag) {
                    .struct_, .dynamic => blk: {
                        const fields = arc_dismantle.ProductFields.of(self.store, self.layouts, container_origin) orelse {
                            // A dynamic tag union has no enumerated shape: its
                            // complete payload projection spends its one unit.
                            if (container_layout.tag != .dynamic or !arc_dismantle.projectionOwnsAllRc(
                                self.store,
                                self.layouts,
                                container_origin,
                                info.origin,
                                info.payload_projection,
                            )) break :walk false;
                            break :blk .{ .first = 0, .count = 1 };
                        };
                        break :blk carried orelse .{
                            .first = fields.slotBase(info.payload_projection.first),
                            .count = self.layouts.ownershipSlotCount(self.store.getLocal(info.origin).layout_idx),
                        };
                    },
                    .tag_union => blk: {
                        if (!arc_dismantle.projectionOwnsAllRc(
                            self.store,
                            self.layouts,
                            container_origin,
                            info.origin,
                            info.payload_projection,
                        )) break :walk false;
                        break :blk .{ .first = 0, .count = 1 };
                    },
                    .scalar,
                    .box,
                    .box_of_zst,
                    .list,
                    .list_of_zst,
                    .closure,
                    .erased_callable,
                    .zst,
                    .hole,
                    .ptr,
                    => break :walk false,
                };
                break :projected .{ parent, projected_range };
            };
            carried = null;
            if (self.viewParent(state, container)) |view| {
                carried = .{ .first = view.first + range.first, .count = range.count };
                value = container;
                continue :walk;
            }
            const required = try self.requiredClaims(container) orelse break :walk false;
            const claim = try self.claimsInRange(required, range);
            if (claim.isEmpty()) break :walk false;
            const existing = state.claimsOf(container);
            if (existing.intersects(claim)) {
                if (!required.eql(claim)) {
                    // A partial field claim that repeats an earlier one
                    // spends the field from another unit of the container.
                    // While the earlier claim set is incomplete, that is
                    // another explicit unit the container holds, which starts
                    // or continues a dismantle of its own.
                    if (state.conditionalConditionOf(container) != null) break :walk false;
                    // A projected container's own unit can still be counted
                    // in its parent while the container holds a further one
                    // it raised for itself; the walk then goes on to the
                    // parent's.
                    if (mode == .observe and (!existing.eql(required) or state.balanceOf(container) >= 2)) {
                        if (mostClaimed(state, container, required, range) < state.balanceOf(container)) return true;
                        value = container;
                        continue :walk;
                    }
                    if (!existing.eql(required)) {
                        const most_claimed = mostClaimed(state, container, required, range);
                        if (most_claimed < state.balanceOf(container)) {
                            break :walk try self.claimRepeatedFields(state, container, required, claim, mutations);
                        }
                        if (most_claimed != state.balanceOf(container)) break :walk false;
                        if (mode == .consume) try pending.append(self.allocator, .{ .container = container, .claim = claim, .existing = existing, .repeats = true });
                        value = container;
                        continue :walk;
                    }
                    // A complete earlier claim set spent a whole unit, and
                    // settles against it. The field is then spent from an
                    // intact surplus unit, or from the original unit, which
                    // a retained projection still holds in its parent.
                    if (state.balanceOf(container) >= 2) {
                        try self.settleSpentClaims(state, container, existing, mutations);
                        const remaining = state.claimsOf(container);
                        if (remaining.intersects(claim)) {
                            break :walk try self.claimRepeatedFields(state, container, required, claim, mutations);
                        }
                        try self.claimContainerField(state, container, claim, remaining, mutations);
                        break :walk true;
                    }
                    if (state.balanceOf(container) != 1) break :walk false;
                    if (mode == .consume) try pending.append(self.allocator, .{ .container = container, .claim = claim, .existing = .{}, .settles_spent = true });
                    value = container;
                    continue :walk;
                }
                // A second stamped take of the same projection spends that field
                // from an intact surplus aggregate unit. The first unit remains
                // represented by the existing claim set.
                if (try self.hasIntactSurplusUnit(state, container)) {
                    if (mode == .observe) return true;
                    const before = state.balanceOf(container);
                    try state.addBalance(container, -1);
                    if (mutations) |list| try list.append(self.allocator, .{ .balance = .{
                        .value = container,
                        .before = before,
                        .after = before - 1,
                    } });
                    break :walk true;
                }
                // A complete projected container can hold another unit in its
                // parent even when its only explicit balance is the unit already
                // described by `existing`. Claim that exact parent unit for the
                // duplicate projection.
                value = container;
                continue :walk;
            }
            if (state.balanceOf(container) >= 1) {
                if (mode == .observe) return true;
                try self.claimContainerField(state, container, claim, existing, mutations);
                break :walk true;
            }
            if (state.conditionalConditionOf(container) != null) break :walk false;
            // A nested projection container's unit becomes explicit in the
            // certifier's state by claiming that complete container from its
            // own parent. This is bookkeeping only: the parent claim and child
            // balance are the two sides of the same single runtime ownership
            // unit.
            if (mode == .consume) try pending.append(self.allocator, .{ .container = container, .claim = claim, .existing = existing });
            value = container;
        };

        while (pending.pop()) |claim| {
            if (!claimed) break;
            const before = state.balanceOf(claim.container);
            try state.addBalance(claim.container, 1);
            if (mutations) |list| try list.append(self.allocator, .{ .balance = .{
                .value = claim.container,
                .before = before,
                .after = before + 1,
            } });
            if (claim.settles_spent) try self.settleSpentClaims(state, claim.container, state.claimsOf(claim.container), mutations);
            if (claim.repeats) {
                const required = (try self.requiredClaims(claim.container)).?;
                claimed = try self.claimRepeatedFields(state, claim.container, required, claim.claim, mutations);
                continue;
            }
            try self.claimContainerField(state, claim.container, claim.claim, claim.existing, mutations);
            claimed = true;
        }
        return claimed;
    }

    /// Credits the incref of a supply read's result to the container the
    /// supply chain was read from (`LIR.TakeKind.supply`): a real unit of
    /// exactly the slots the read reaches (`supplySlots`).
    fn supplyContainerUnit(self: *Certifier, state: *State, value: ValueId, count: u32) CertifyError!void {
        const origin = self.values.items[value].origin;
        if (count != 1) return self.fail("supply incref of local {d} raised {d} units", .{ @backingInt(origin), count });
        try self.supplySlots(state, value, .{ .first = 0, .count = self.layouts.ownershipSlotCount(self.store.getLocal(origin).layout_idx) });
    }

    /// Credits a retain of the slots `slots` of `value` to the container
    /// `value` was read from through a chain of supply reads, or to `value`
    /// itself when no supply read defines it. The container gains a further
    /// unit with every other slot claimed. Those claims join the claims of
    /// the units already being dismantled (`RepeatClaims`), so a unit that
    /// gave the supplied slots away gets them back, and several owners of one
    /// value can each raise the fields they keep. A supply that nothing
    /// consumes stays in the balance and claims, where the leak check finds
    /// it.
    ///
    /// A whole-move site raises the fields its container keeps this way, so
    /// the receiver takes the container's original unit and the container
    /// keeps a unit missing exactly the fields it gives up, which is the
    /// state an incref of the whole container followed by a residual release
    /// of those fields reaches.
    fn supplySlots(self: *Certifier, state: *State, value: ValueId, slots: SlotRange) CertifyError!void {
        const origin = self.values.items[value].origin;
        var range = slots;
        var container = value;
        while (self.values.items[container].payload_supply) {
            const info = self.values.items[container];
            if (info.payload_projection.kind != .field) return self.fail("supply read local {d} is not a field read", .{@backingInt(info.origin)});
            // The slot's unit is the recursion box's, whose count a retain of
            // the value inside it leaves alone.
            if (info.payload_in_box) return self.fail("supply read local {d} reads a slot that can be a recursion box", .{@backingInt(info.origin)});
            const fields = arc_dismantle.ProductFields.of(self.store, self.layouts, self.values.items[info.payload_source].origin) orelse
                return self.fail("supply read local {d} reads a container with no ownership shape", .{@backingInt(info.origin)});
            range.first += fields.slotBase(info.payload_projection.first);
            container = info.payload_source;
        }
        const container_origin = self.values.items[container].origin;
        const required = try self.requiredClaims(container) orelse
            return self.fail("supply retain of local {d} reached local {d}, which has no fields to claim", .{ @backingInt(origin), @backingInt(container_origin) });
        const supplied = try self.claimsInRange(required, range);
        if (supplied.isEmpty()) return self.fail("supply retain of local {d} reached no refcounted slot", .{@backingInt(origin)});
        if (state.conditionalConditionOf(container) != null) {
            return self.fail("supply retain of local {d} reached conditional local {d}", .{ @backingInt(origin), @backingInt(container_origin) });
        }
        const given_up = try required.withoutAll(self.state_arena.allocator(), supplied);
        try state.addBalance(container, 1);
        if (state.claimsOf(container).isEmpty()) {
            try state.setClaims(container, given_up);
            return;
        }
        if (!try self.claimRepeatedFields(state, container, required, given_up, null)) {
            return self.fail("supply retain of local {d} raised local {d}, whose units already gave away more fields than they held", .{ @backingInt(origin), @backingInt(container_origin) });
        }
    }

    /// The ownership slot count of the product `value` was first bound as.
    fn originSlotCount(self: *const Certifier, value: ValueId) u32 {
        const origin = self.values.items[value].origin;
        if (arc_dismantle.ProductFields.of(self.store, self.layouts, origin)) |fields| return fields.slotCount();
        return self.layouts.ownershipSlotCount(self.store.getLocal(origin).layout_idx);
    }

    /// Consumes the stored units of `slots` of `value` itself.
    fn consumeOwnSlots(self: *Certifier, state: *State, value: ValueId, slots: SlotRange) CertifyError!bool {
        if (try self.parentUnit(state, value, slots, try self.valueWalkScratch(), null, .consume)) return true;
        // The units the value holds by name can be ones it raised for itself,
        // while the unit it was taken with is still counted where it was read
        // from. The slots are then of that one.
        if (!try self.tryClaim(state, value)) return false;
        try state.addBalance(value, 1);
        return try self.parentUnit(state, value, slots, try self.valueWalkScratch(), null, .consume);
    }

    /// Releasing a field in its slot spends the unit the product stores there,
    /// exactly as taking the field and releasing what was taken does, and
    /// retaining it there gives the product one more unit of that field.
    fn countField(self: *Certifier, state: *State, record: LIR.LocalId, index: u32, change: LIR.FieldCountChange) CertifyError!void {
        self.diag.context_local = record;
        self.diag.context_proc = self.current_proc;
        const fields = arc_dismantle.ProductFields.of(self.store, self.layouts, record) orelse
            return self.fail("{s} of field {d} of local {d}, which has no ownership shape", .{ @tagName(change), index, @backingInt(record) });
        if (self.store.localDyn(record) == null or index >= fields.len() or self.store.dynFieldAccess(record, index) != .index)
            return self.fail("{s} of field {d} of local {d}, which has no such slot", .{ @tagName(change), index, @backingInt(record) });
        const value = state.valueOf(record);
        if (value == no_value) return self.fail("{s} of field {d} of unbound local {d}", .{ @tagName(change), index, @backingInt(record) });
        const slots: SlotRange = .{
            .first = fields.slotBase(index),
            .count = self.layouts.ownershipSlotCount(fields.at(index).layout),
        };
        switch (change) {
            .retain => try self.supplySlots(state, value, slots),
            .release => if (!try self.consumeOwnSlots(state, value, slots))
                return self.fail("release of field {d} of local {d} without its ownership unit", .{ index, @backingInt(record) }),
        }
    }

    /// Consumes the stored units of the slots of argument `local` that a
    /// call's callee reads (`reads`), which are all an owned position with a
    /// read-slot row receives. The caller keeps the others.
    fn consumeReadSlots(self: *Certifier, state: *State, value: ValueId, local: LIR.LocalId, reads: ReadSlots) CertifyError!void {
        if (value == no_value) return;
        try self.settleNegativeClaims(state);
        const required = try self.requiredClaims(value) orelse
            return self.fail("call owns some slots of local {d}, which is no product", .{@backingInt(local)});
        for (0..self.originSlotCount(value)) |index| {
            const slot: u32 = @intCast(index);
            if (!required.contains(slot) or !reads.has(self.store, slot)) continue;
            if (try self.consumeOwnSlots(state, value, .{ .first = slot, .count = 1 })) continue;
            self.diag.context_local = local;
            self.diag.context_proc = self.current_proc;
            return self.fail("call consumed slot {d} of local {d} without its ownership unit", .{ slot, @backingInt(local) });
        }
        // Units raised for the call out of a value something else keeps live
        // are gone with it, and leave the value as it was.
        if (state.balanceOf(value) != 1 or !state.claimsOf(value).eql(required)) return;
        try state.setClaims(value, .{});
        try state.addBalance(value, -1);
        if (try self.valueIsLive(state, value)) return;
        try state.addBalance(value, 1);
        try state.setClaims(value, required);
    }

    /// Settles a claim set that spent one whole unit of `container` while it
    /// holds another: the spent unit and its claims are both gone, and the
    /// claims of the next partly dismantled unit, if any, take their place.
    fn settleSpentClaims(
        self: *Certifier,
        state: *State,
        container: ValueId,
        spent: ClaimSet,
        mutations: ?*std.ArrayList(OwnershipMutation),
    ) Allocator.Error!void {
        const balance = state.balanceOf(container);
        const repeat = state.repeatClaimsOf(container);
        const next_claims: ClaimSet = if (repeat) |layer| layer.set else .{};
        const next_repeat: ?*const RepeatClaims = if (repeat) |layer| layer.next else null;
        try state.setClaims(container, next_claims);
        try state.setRepeatClaims(container, next_repeat);
        try state.addBalance(container, -1);
        if (mutations) |list| {
            try list.append(self.allocator, .{ .claims = .{
                .value = container,
                .before = spent,
                .after = next_claims,
            } });
            if (repeat != null) try list.append(self.allocator, .{ .repeat_claims = .{
                .value = container,
                .before = repeat,
                .after = next_repeat,
            } });
            try list.append(self.allocator, .{ .balance = .{
                .value = container,
                .before = balance,
                .after = balance - 1,
            } });
        }
    }

    /// Claims the fields `claim` of `container`, whose refcounted fields are
    /// `required`, when earlier claims already took fields from one of its
    /// units: each field is taken from the first unit that still holds it, so
    /// it joins the first claim layer missing it (`RepeatClaims`). Declines,
    /// changing nothing, when some field would need more units than the
    /// container holds: every unit has already given it away.
    fn claimRepeatedFields(
        self: *Certifier,
        state: *State,
        container: ValueId,
        required: ClaimSet,
        claim: ClaimSet,
        mutations: ?*std.ArrayList(OwnershipMutation),
    ) Allocator.Error!bool {
        const balance = state.balanceOf(container);
        if (balance < 2) return false;
        const arena = self.state_arena.allocator();
        const before_claims = state.claimsOf(container);
        const before_repeat = state.repeatClaimsOf(container);
        var layers = std.ArrayList(ClaimSet).empty;
        defer layers.deinit(self.allocator);
        try layers.append(self.allocator, before_claims);
        var layer = before_repeat;
        while (layer) |repeat| : (layer = repeat.next) try layers.append(self.allocator, repeat.set);
        // Each layer absorbs the fields it is missing and passes on the ones
        // it already holds.
        var unplaced = claim;
        for (layers.items) |*held| {
            const missing = try unplaced.withoutAll(arena, held.*);
            held.* = try held.withAll(arena, missing);
            unplaced = try unplaced.withoutAll(arena, missing);
        }
        if (!unplaced.isEmpty()) try layers.append(self.allocator, unplaced);
        if (layers.items.len > @as(usize, @intCast(balance))) return false;

        var after_repeat: ?*const RepeatClaims = null;
        var rebuilt = layers.items.len;
        while (rebuilt > 1) {
            rebuilt -= 1;
            const node = try arena.create(RepeatClaims);
            node.* = .{ .set = layers.items[rebuilt], .next = after_repeat };
            after_repeat = node;
        }
        const after_claims = layers.items[0];
        try state.setClaims(container, after_claims);
        try state.setRepeatClaims(container, after_repeat);
        if (mutations) |list| {
            try list.append(self.allocator, .{ .claims = .{
                .value = container,
                .before = before_claims,
                .after = after_claims,
            } });
            try list.append(self.allocator, .{ .repeat_claims = .{
                .value = container,
                .before = before_repeat,
                .after = after_repeat,
            } });
        }
        // The first unit's claims hold every field any unit gave away, so
        // they are the first to complete; a complete set has spent its unit.
        if (after_claims.eql(required)) try self.settleSpentClaims(state, container, after_claims, mutations);
        return true;
    }

    /// The most units of `container` that already gave away one same slot of
    /// `range`, among its refcounted ones in `required`.
    fn mostClaimed(state: *const State, container: ValueId, required: ClaimSet, range: SlotRange) i64 {
        var most: i64 = 0;
        for (range.first..range.first + range.count) |slot| {
            const field: u32 = @intCast(slot);
            if (required.contains(field)) most = @max(most, state.claimCount(container, field));
        }
        return most;
    }

    fn claimContainerField(
        self: *Certifier,
        state: *State,
        container: ValueId,
        claim: ClaimSet,
        existing: ClaimSet,
        mutations: ?*std.ArrayList(OwnershipMutation),
    ) Allocator.Error!void {
        const updated = try existing.withAll(self.state_arena.allocator(), claim);
        // A complete claim set has spent exactly one unit. When the value
        // holds further explicit units they are intact, so the spent unit
        // settles now and a dismantle of another unit starts its own claim
        // set. The last unit keeps its claims outstanding: they record which
        // stored units are gone for later reads and the leak check.
        const balance = state.balanceOf(container);
        if (balance >= 2) {
            if (try self.requiredClaims(container)) |required| {
                if (updated.eql(required)) {
                    try self.settleSpentClaims(state, container, existing, mutations);
                    return;
                }
            }
        }
        try state.setClaims(container, updated);
        if (mutations) |list| try list.append(self.allocator, .{ .claims = .{
            .value = container,
            .before = existing,
            .after = updated,
        } });
    }

    /// Whether the value's single unit is fully spent by claims: every
    /// refcounted field's stored unit was taken or residually released, so
    /// no whole release is owed and none is allowed.
    fn claimsSpendUnit(self: *Certifier, state: *const State, value: ValueId) Allocator.Error!bool {
        const claims = state.claimsOf(value);
        if (claims.isEmpty()) return false;
        if (state.balanceOf(value) != 1) return false;
        const required = try self.requiredClaims(value) orelse return false;
        return claims.eql(required);
    }

    /// Exact committed RC-field identities, cached once per queried layout.
    /// Scalar siblings never contribute a stored unit or restrict the domain.
    fn requiredClaims(self: *Certifier, value: ValueId) Allocator.Error!?ClaimSet {
        if (value == no_value or value >= self.values.items.len) return null;
        const origin = self.values.items[value].origin;
        if (self.store.getLocal(origin).product != .none) {
            const fields = arc_dismantle.ProductFields.of(self.store, self.layouts, origin).?;
            var slots = std.ArrayList(layout_mod.Store.RcSlot).empty;
            defer slots.deinit(self.allocator);
            try fields.appendRcSlots(self.allocator, &slots);
            var required: ClaimSet = .{};
            for (slots.items) |slot| required = try required.withField(self.claim_arena.allocator(), slot.slot);
            return required;
        }
        // A dynamic value without an enumerated shape is one unit, which only
        // a complete payload projection of a dynamic tag union claims.
        if (self.layouts.getLayout(self.store.getLocal(origin).layout_idx).tag == .dynamic) return .{ .low = 1 };
        return try self.requiredClaimsForLayout(self.store.getLocal(origin).layout_idx);
    }

    /// A struct's claims are its refcounted ownership slots
    /// (`layout.Store.ownershipSlotCount`): one per stored unit, with a
    /// refcounted struct field contributing each of its own slots.
    fn requiredClaimsForLayout(self: *Certifier, layout_idx: layout_mod.Idx) Allocator.Error!?ClaimSet {
        if (self.claim_layouts.get(layout_idx)) |cached| return cached;
        const origin_layout = self.layouts.getLayout(layout_idx);
        const required: ClaimSet = switch (origin_layout.tag) {
            .struct_ => blk: {
                var slots = std.ArrayList(layout_mod.Store.RcSlot).empty;
                defer slots.deinit(self.allocator);
                try self.layouts.appendRcSlots(self.allocator, layout_idx, 0, &slots);
                var fields: ClaimSet = .{};
                for (slots.items) |slot| fields = try fields.withField(self.claim_arena.allocator(), slot.slot);
                break :blk fields;
            },
            // A proven complete projection spends the active tag payload's
            // whole unit, independently of its variant or payload width.
            .tag_union => .{ .low = 1 },
            .scalar,
            .box,
            .box_of_zst,
            .list,
            .list_of_zst,
            .closure,
            .erased_callable,
            .zst,
            .hole,
            .ptr,
            .dynamic,
            => return null,
        };
        try self.claim_layouts.put(self.allocator, layout_idx, required);
        return required;
    }

    /// Whether the value still holds an intact unit beyond the ones being
    /// dismantled. Its claim layers (`RepeatClaims`) describe one partly
    /// dismantled unit each; any further unit is untouched and may be
    /// transferred or released whole. ARC relies on this when a value is both
    /// projected into a sibling and moved whole - `{ level, world:
    /// World.new(level) }` - which it lowers as an incref of the aggregate
    /// followed by dismantling the surplus. The claims stay outstanding
    /// against the remaining unit, so the terminal leak check still proves
    /// every stored unit was spent exactly once.
    fn hasIntactSurplusUnit(self: *Certifier, state: *const State, value: ValueId) Allocator.Error!bool {
        const dismantling = state.dismantlingUnitCount(value);
        if (dismantling == 0) return false;
        if (state.balanceOf(value) <= dismantling) return false;
        return try self.requiredClaims(value) != null;
    }

    /// Consumes an intact unit while keeping the dismantled unit's claims
    /// outstanding. A retained projection can spend its explicit unit through
    /// field takes while its original unit still resides in its parent; a
    /// whole consumption without an explicit surplus claims that exact stored
    /// unit.
    fn consumeIntactSurplusUnit(
        self: *Certifier,
        state: *State,
        value: ValueId,
        mutations: ?*std.ArrayList(OwnershipMutation),
    ) Allocator.Error!bool {
        if (try self.hasIntactSurplusUnit(state, value)) {
            const before = state.balanceOf(value);
            try state.addBalance(value, -1);
            if (mutations) |list| try list.append(self.allocator, .{ .balance = .{
                .value = value,
                .before = before,
                .after = before - 1,
            } });
            return true;
        }
        // Every explicit unit is partly dismantled, so only the unit the parent
        // still holds is intact.
        if (state.balanceOf(value) != state.dismantlingUnitCount(value) or state.conditionalConditionOf(value) != null) return false;
        const seen = try self.valueWalkScratch();
        // The parent's stored unit goes straight to the consumer.
        return try self.tryClaimSeen(state, value, seen, mutations);
    }

    /// Aggregate consumption: one unit moves into the holder. The emitted
    /// trailing incref restores the operand's own unit, so the balance may go
    /// transiently negative here; the per-path terminal balance check flags a
    /// missing restore.
    fn consumeIntoHolder(
        self: *Certifier,
        state: *State,
        value: ValueId,
        holder_value: ValueId,
    ) CertifyError!void {
        if (value == no_value) return;
        if (!state.claimsOf(value).isEmpty()) {
            if (!try self.consumeIntactSurplusUnit(state, value, null)) {
                return self.fail(
                    "partially dismantled value originating at local {d} moved into an aggregate",
                    .{@backingInt(self.values.items[value].origin)},
                );
            }
        } else {
            try state.addBalance(value, -1);
        }
        if (holder_value != no_value) {
            try state.setHolder(value, holder_value);
        }
    }

    /// Settles deferred takes: a field-read value driven negative by an
    /// aggregate move claims its container's stored unit once the path's
    /// outcome is fixed (a terminal or a jump quotient). Valid non-take
    /// emissions never reach a settlement point negative, so this only
    /// rescues balances that were already failures before field takes.
    fn settleNegativeClaims(self: *Certifier, state: *State) Allocator.Error!void {
        if (state.negative_balance.root == null) return;
        // Freeze the sign index while claims change balances. A claim can
        // only increase a container's balance or spend an intact surplus
        // (at least two units), so it cannot introduce a new negative entry.
        // Ascending iteration preserves the original settlement order.
        state.unique = false;
        var pending = state.negative_balance.iterator();
        while (pending.next()) |entry| {
            var bits = entry.value;
            while (bits != 0) {
                const value = entry.index * 64 + @as(u32, @intCast(@ctz(bits)));
                bits &= bits - 1;
                ownership_entries_certified += 1;
                while (state.balanceOf(value) < 0) {
                    if (!try self.tryClaim(state, value)) break;
                    try state.addBalance(value, 1);
                }
            }
        }
    }

    fn checkLeaks(self: *Certifier, state: *State) CertifyError!void {
        try self.settleNegativeClaims(state);

        // Claims remain obligations even at zero balance and after the last
        // local name is rebound. Merge both sparse inventories in value order.
        var balances = state.balance.iterator();
        var claimed = state.claims.iterator();
        var balance_entry = balances.next();
        var claim_entry = claimed.next();
        while (balance_entry != null or claim_entry != null) {
            const value_index = if (balance_entry) |balance|
                (if (claim_entry) |claim| @min(balance.index, claim.index) else balance.index)
            else
                claim_entry.?.index;
            var units: i32 = 0;
            var claims: ClaimSet = .{};
            if (balance_entry) |entry| {
                if (entry.index == value_index) {
                    units = entry.value;
                    balance_entry = balances.next();
                }
            }
            if (claim_entry) |entry| {
                if (entry.index == value_index) {
                    claims = entry.value;
                    claim_entry = claimed.next();
                }
            }
            ownership_entries_certified += 1;
            if (!claims.isEmpty()) {
                // A dismantled value's own unit must still be in hand, and
                // every refcounted field's stored unit must have been spent
                // exactly once by a take or a residual release.
                if (try self.claimsSpendUnit(state, @intCast(value_index))) continue;
                const origin = self.values.items[value_index].origin;
                self.diag.context_local = origin;
                self.diag.context_proc = self.current_proc;
                if (units != 1) {
                    self.describeValueChain(state, @intCast(value_index));
                    return self.fail(
                        "partially dismantled value originating at local {d} ended with balance {d}",
                        .{ @backingInt(origin), units },
                    );
                }
                return self.fail(
                    "dismantled value originating at local {d} left stored units unspent",
                    .{@backingInt(origin)},
                );
            }
            if (units == 0) continue;
            const origin = self.values.items[value_index].origin;
            if (units > 0 and self.values.items[value_index].immortal) continue;
            if (units > 0) {
                self.diag.context_local = origin;
                self.diag.context_proc = self.current_proc;
                self.describeValueChain(state, @intCast(value_index));
                return self.fail(
                    "leaked {d} ownership unit(s) of value originating at local {d}",
                    .{ units, @backingInt(origin) },
                );
            }
            return self.fail(
                "negative ownership balance for value originating at local {d}",
                .{@backingInt(origin)},
            );
        }
    }

    fn restitutedParamsForDiscriminant(self: *const Certifier, discriminant: u32) ?arc_sig.ParamMask {
        return arc_sig.outcomeMaskForValue(arc_sig.returnedOutcomes(self.sigs.outcomesOf(self.current_sig)), discriminant);
    }

    fn applyOutcomeRestitution(self: *Certifier, state: *State, returned: LIR.LocalId) CertifyError!void {
        if (self.current_sig.outcomes.isEmpty()) return;
        // A field moved from one record into another is settled first, so the
        // parameter under its name is seen to hold nothing itself.
        try self.settleNegativeClaims(state);
        const discriminant: u32 = witness: {
            if (state.result_witness == returned) if (state.result_discriminant.get()) |witnessed| break :witness witnessed;
            // A switch on the result's discriminant proves it as well.
            const value = state.valueOf(returned);
            if (value != no_value) if (state.knownVariant(value)) |known| break :witness known;
            if (try self.applyForwardedOutcomes(state, returned)) return;
            return self.fail("outcome-specialized return lacked an exact current result discriminant witness", .{});
        };
        const mask = self.restitutedParamsForDiscriminant(discriminant) orelse {
            return self.fail("returned discriminant {d} was absent from the proc's complete ARC outcome signature", .{discriminant});
        };
        try self.seen_outcomes.put(discriminant, {});
        try self.returnEntryUnits(state, mask, discriminant);
    }

    /// Settle a return of a direct call's own result, whose callee handed
    /// arguments back on some outcomes. The caller's caller learns which
    /// outcome came back, so each of the callee's outcomes is one of this
    /// procedure's, and hands back the parameters the callee does there and
    /// the ones this procedure still holds. False when `returned` is no such
    /// result.
    fn applyForwardedOutcomes(self: *Certifier, state: *State, returned: LIR.LocalId) CertifyError!bool {
        if (!self.isRc(returned)) return false;
        const result = state.valueOf(returned);
        if (result == no_value) return false;
        const info = self.values.items[result];
        if (info.call_outcomes.isEmpty() or info.call_refinement != null) return false;
        var held: ?arc_sig.ParamMask = null;
        for (arc_sig.returnedOutcomes(self.sigs.outcomesOf(.{ .outcomes = info.call_outcomes }))) |outcome| {
            const mask = self.restitutedParamsForDiscriminant(outcome.discriminant) orelse {
                return self.fail("returned discriminant {d} was absent from the proc's complete ARC outcome signature", .{outcome.discriminant});
            };
            var handed_on: arc_sig.ParamMask = 0;
            var positions = outcome.restituted_params;
            while (positions != 0) : (positions &= positions - 1) {
                const receipt = info.call_restitution[@ctz(positions)];
                if (receipt.unitless) continue;
                const given = self.paramsOf(state, receipt.value);
                if (given == 0) return self.fail("returned call hands back an argument that is no parameter of its caller", .{});
                if (handed_on & given != 0 or given & ~mask != 0) {
                    return self.fail("outcome {d} of a returned call hands back a parameter its caller does not", .{outcome.discriminant});
                }
                // The call took one unit of the parameter, or of the record
                // made of parameters, and the procedure is left with none.
                if (state.balanceOf(receipt.value) != 0 or
                    !state.claimsOf(receipt.value).isEmpty() or
                    state.holderOf(receipt.value) != no_value)
                {
                    return self.fail("returned call was not given the exact entry unit of a parameter it hands back", .{});
                }
                // Nor has anything touched the parameters inside the record.
                if (!try self.onlyInRecord(state, given)) {
                    return self.fail("a parameter still has a unit outside the record a returned call hands back", .{});
                }
                handed_on |= given;
            }
            const rest = mask & ~handed_on;
            if (held) |units| {
                if (units != rest) return self.fail("outcomes of a returned call disagree on the parameters its caller holds", .{});
            } else {
                held = rest;
                try self.returnEntryUnits(state, rest, outcome.discriminant);
            }
            try self.seen_outcomes.put(outcome.discriminant, {});
        }
        return true;
    }

    /// The parameters whose entry units `value` is: itself, the ones the
    /// record it names was built of, or the ones it was stored in a record as.
    fn paramsOf(self: *const Certifier, state: *const State, value: ValueId) arc_sig.ParamMask {
        const origin = self.values.items[value].origin;
        const params = self.store.getLocalSpan(self.store.getProcSpecImmediate(self.current_proc).args);
        for (0..GuardedList.borrowLen(params)) |position| {
            const bit = arc_sig.paramBit(position) orelse break;
            if (origin == GuardedList.at(params, position)) return if (self.param_records.keepsValue(origin)) bit else 0;
        }
        for (self.param_records.records.items) |record| {
            if (record.made_of != 0 and state.valueOf(record.local) == value) return record.made_of;
        }
        return self.param_records.paramsIn(origin);
    }

    /// Whether no unit of the parameters in `mask` is left outside the record
    /// that was built of them.
    fn onlyInRecord(self: *Certifier, state: *const State, mask: arc_sig.ParamMask) Allocator.Error!bool {
        const params = self.store.getLocalSpan(self.store.getProcSpecImmediate(self.current_proc).args);
        for (0..GuardedList.borrowLen(params)) |position| {
            const bit = arc_sig.paramBit(position) orelse break;
            if (mask & bit == 0) continue;
            const value = state.valueOf(GuardedList.at(params, position));
            if (value == no_value or try self.claimsSpendUnit(state, value)) continue;
            if (state.balanceOf(value) != 0 or !state.claimsOf(value).isEmpty()) return false;
        }
        return true;
    }

    /// Give the caller back the entry units of the parameters in `returned`.
    fn returnEntryUnits(self: *Certifier, state: *State, returned: arc_sig.ParamMask, discriminant: u32) CertifyError!void {
        if (returned == 0) return;
        var mask = returned;
        // A record made of parameters that still holds its one unit whole
        // holds all of theirs.
        for (self.param_records.records.items) |record| {
            const value = state.valueOf(record.local);
            if (value == no_value or record.made_of == 0 or record.made_of & ~mask != 0 or
                state.balanceOf(value) != 1 or !state.claimsOf(value).isEmpty() or
                state.holderOf(value) != no_value or !try self.onlyInRecord(state, record.made_of)) continue;
            for (0..arc_sig.tracked_param_count) |position| {
                if (record.made_of & arc_sig.paramBit(position).? != 0 and self.current_sig.paramMode(position) != .owned) {
                    return self.fail("outcome restitution named non-owned parameter position {d}", .{position});
                }
            }
            try state.addBalance(value, -1);
            mask &= ~record.made_of;
        }
        // The slots of records that several parameters share are given up once.
        var given_up = std.ArrayList(struct { record: ValueId, slot: u32 }).empty;
        defer given_up.deinit(self.allocator);
        const params = self.store.getLocalSpan(self.store.getProcSpecImmediate(self.current_proc).args);
        for (0..GuardedList.borrowLen(params)) |position| {
            const bit = arc_sig.paramBit(position) orelse break;
            if ((mask & bit) == 0) continue;
            if (self.current_sig.paramMode(position) != .owned) {
                return self.fail("outcome restitution named non-owned parameter position {d}", .{position});
            }
            const param = GuardedList.at(params, position);
            if (!self.isRc(param)) {
                return self.fail("outcome restitution named non-refcounted parameter position {d}", .{position});
            }
            if (try self.returnParts(state, returned, position, param, &given_up)) continue;
            const value = try self.requireLive(state, param);
            const kept = self.values.items[value].origin == param and self.param_records.keepsValue(param) and
                state.claimsOf(value).isEmpty() and state.holderOf(value) == no_value;
            // Read back out of the record it was stored in, the parameter's
            // unit may still be that record's to give up.
            if (kept and state.balanceOf(value) == 0 and try self.tryClaim(state, value)) continue;
            if (!kept or state.balanceOf(value) != 1) {
                return self.fail(
                    "outcome {d} did not preserve the exact entry unit of parameter {d}",
                    .{ discriminant, position },
                );
            }
            try state.addBalance(value, -1);
        }
    }

    /// Give the caller back the unit of a parameter some slots of which lie in
    /// records built here: those give up theirs, and the parameter the rest.
    /// False, changing nothing, when no record that holds any is needed.
    fn returnParts(self: *Certifier, state: *State, returned: arc_sig.ParamMask, position: usize, param: LIR.LocalId, given_up: anytype) CertifyError!bool {
        if (!self.param_records.keepsValue(param)) return false;
        const value = state.valueOf(param);
        if (value == no_value or self.values.items[value].origin != param) return false;
        const claims = state.claimsOf(value);
        const balance = state.balanceOf(value);
        if (balance != 0 and state.holderOf(value) != no_value) return false;
        if (balance > 1 or (balance == 1 and claims.isEmpty())) return false;
        const arena = self.claim_arena.allocator();
        // A value that is no struct has one slot.
        const is_struct = arc_dismantle.ProductFields.of(self.store, self.layouts, param) != null;
        var missing: ClaimSet = if (balance == 1) claims else .{};
        const required: ClaimSet = if (is_struct) (try self.requiredClaims(value)).? else .{ .low = 1 };
        if (balance == 0) missing = required;
        const Found = struct { record: ValueId, part: ParamRecords.Part };
        var found = std.ArrayList(Found).empty;
        defer found.deinit(self.allocator);
        for (self.param_records.records.items) |record| {
            const holder = state.valueOf(record.local);
            if (holder == no_value or state.balanceOf(holder) != 1 or state.holderOf(holder) != no_value) continue;
            for (self.param_records.partsOf(record.local)) |part| {
                if (part.position != position) continue;
                const slots = try self.claimsInRange(required, .{ .first = part.from.first, .count = part.from.count });
                if (slots.isEmpty() or !missing.containsAll(slots)) continue;
                const held = try self.claimsInRange((try self.requiredClaims(holder)).?, .{ .first = part.at.first, .count = part.at.count });
                const is_given_up = for (given_up.items) |entry| {
                    if (entry.record == holder and entry.slot == part.at.first) break true;
                } else false;
                if (!is_given_up and state.claimsOf(holder).intersects(held)) continue;
                missing = try missing.withoutAll(arena, slots);
                try found.append(self.allocator, .{ .record = holder, .part = part });
            }
        }
        if (found.items.len == 0) return false;
        if (!missing.isEmpty()) return self.fail("a return hands back parameter position {d} without some of its slots", .{position});
        for (found.items) |entry| {
            // What shares the slot goes back with it.
            for (self.param_records.records.items) |record| {
                if (state.valueOf(record.local) != entry.record) continue;
                for (self.param_records.partsOf(record.local)) |other| {
                    if (other.at.first == entry.part.at.first and returned & arc_sig.paramBit(other.position).? == 0) {
                        return self.fail("a return hands back parameter position {d} with one it does not hand back", .{position});
                    }
                }
            }
            const is_given_up = for (given_up.items) |earlier| {
                if (earlier.record == entry.record and earlier.slot == entry.part.at.first) break true;
            } else false;
            if (is_given_up) continue;
            try given_up.append(self.allocator, .{ .record = entry.record, .slot = entry.part.at.first });
            const held = try self.claimsInRange((try self.requiredClaims(entry.record)).?, .{ .first = entry.part.at.first, .count = entry.part.at.count });
            try self.claimContainerField(state, entry.record, held, state.claimsOf(entry.record), null);
        }
        if (balance == 1) {
            // What the records did not hold, the parameter still does.
            const rest = try required.withoutAll(arena, claims);
            if (!rest.isEmpty()) try self.claimContainerField(state, value, rest, claims, null);
        }
        return true;
    }

    /// Whether the procedure returns `result` from `next` on, past ARC's own
    /// statements.
    fn returnsResult(self: *const Certifier, result: LIR.LocalId, next: LIR.CFStmtId) bool {
        var cursor = next;
        while (true) {
            const stmt = self.store.getCFStmtImmediate(cursor);
            if (stmt.* == .ret) return stmt.ret.value == result;
            cursor = arc_solve.rcBookkeepingNext(self.store, stmt.*) orelse return false;
        }
    }

    /// Forks the state after a direct call that a switch refines into one per
    /// answer to which arguments came back, and hands those back at once: each
    /// fork holds from the call on what it holds at run time. All forks but
    /// one are queued, and `state` goes on as the last.
    fn decideCallOutcome(
        self: *Certifier,
        work: *WorkQueue,
        segment: Segment,
        state: *State,
        result: ValueId,
        next: LIR.CFStmtId,
    ) CertifyError!void {
        const info = self.values.items[result];
        const refinement = info.call_refinement orelse return;
        const outcomes = arc_sig.returnedOutcomes(self.sigs.outcomesOf(.{ .outcomes = info.call_outcomes }));
        var counted: arc_sig.ParamMask = 0;
        for (info.call_restitution, 0..) |receipt, position| {
            if (!receipt.unitless) counted |= arc_sig.paramBit(position).?;
        }
        for (outcomes, 0..) |outcome, index| {
            const handed_back = outcome.restituted_params & counted;
            const is_last = for (outcomes[index + 1 ..]) |later| {
                if (later.restituted_params & counted == handed_back) break false;
            } else true;
            if (!is_last) continue;
            const decided = DecidedOutcome{
                .refinement = refinement,
                .outcomes = info.call_outcomes,
                .counted = counted,
                .handed_back = handed_back,
            };
            // The last outcome's own answer is the last one listed.
            if (index + 1 == outcomes.len) {
                try self.restoreCallOutcome(state, result, handed_back);
                try state.setDecidedOutcome(result, decided);
                return;
            }
            var fork = try state.clone();
            errdefer fork.deinit();
            try self.restoreCallOutcome(&fork, result, handed_back);
            try fork.setDecidedOutcome(result, decided);
            try self.appendBranch(work, segment, next, fork);
        }
    }

    fn restoreCallOutcome(
        self: *Certifier,
        state: *State,
        result: ValueId,
        mask: arc_sig.ParamMask,
    ) CertifyError!void {
        if (result == no_value or result >= self.values.items.len) return self.fail("outcome refinement named an unknown call result", .{});
        const receipts = self.values.items[result].call_restitution;
        var bits = mask;
        // The call took its arguments in order, so the last goes back first.
        while (bits != 0) {
            const position: usize = @bitSizeOf(arc_sig.ParamMask) - 1 - @clz(bits);
            const bit = arc_sig.paramBit(position).?;
            bits &= ~bit;
            if (position < receipts.len and receipts[position].unitless) continue;
            if (position >= receipts.len or receipts[position].value == no_value) {
                return self.fail("outcome refinement lacked argument receipt {d}", .{position});
            }
            // Each mutation is undone as a change, not a snapshot: a later
            // argument of the same call can claim a sibling field of the
            // same container, and those changes commute with this one's.
            const mutations = receipts[position].mutations;
            var mutation_index = mutations.len;
            undo: while (mutation_index > 0) {
                mutation_index -= 1;
                switch (mutations[mutation_index]) {
                    .balance => |mutation| {
                        // The argument was the first field taken out of its
                        // container, whose own unit was then claimed from its
                        // parent. A field another argument took is still gone
                        // from that unit, so it stays the container's.
                        if (mutation.after > mutation.before and
                            state.balanceOf(mutation.value) + mutation.before - mutation.after == 0 and
                            !state.claimsOf(mutation.value).isEmpty()) break :undo;
                        if (state.balanceOf(mutation.value) + mutation.before - mutation.after < 0) {
                            return self.fail("outcome restitution argument {d} balance changed before refinement", .{position});
                        }
                        try state.addBalance(mutation.value, mutation.before - mutation.after);
                    },
                    .claims => |mutation| {
                        const arena = self.state_arena.allocator();
                        const added = try mutation.after.withoutAll(arena, mutation.before);
                        const removed = try mutation.before.withoutAll(arena, mutation.after);
                        const current = state.claimsOf(mutation.value);
                        if (!current.containsAll(added) or current.intersects(removed)) {
                            return self.fail("outcome restitution argument {d} field claims changed before refinement", .{position});
                        }
                        try state.setClaims(mutation.value, try (try current.withoutAll(arena, added)).withAll(arena, removed));
                    },
                    // Repeat layers are restored whole: they must still be
                    // exactly the ones the argument's claim left.
                    .repeat_claims => |mutation| {
                        if (!RepeatClaims.eql(state.repeatClaimsOf(mutation.value), mutation.after)) {
                            return self.fail("outcome restitution argument {d} field claims changed before refinement", .{position});
                        }
                        try state.setRepeatClaims(mutation.value, mutation.before);
                    },
                }
            }
        }
    }

    /// Quotient summary of a whole path state, for walk memoization: every
    /// position the state binds or holds a conditional-cell fact for.
    fn summarize(self: *Certifier, state: *const State) Allocator.Error!Summary {
        self.repr_scratch.clearRetainingCapacity();
        self.summary_scratch.clearRetainingCapacity();
        self.summary_index_scratch.clearRetainingCapacity();
        try self.collectStateDomain(state);

        for (self.domain_list_scratch.items) |dense| {
            const value = state.valueAtDense(dense);
            if (value == no_value) continue;
            const entry = try self.repr_scratch.getOrPut(value);
            if (!entry.found_existing) entry.value_ptr.* = dense;
        }

        for (self.domain_list_scratch.items) |dense| {
            var summary = LocalSummary{ .dense = dense, .class = .unbound, .repr = 0, .balance = 0, .condition = .none, .condition_mask = 0 };
            const value = state.valueAtDense(dense);
            if (value != no_value) {
                const repr = self.repr_scratch.get(value) orelse 0;
                const units = state.balanceOf(value);
                if (units > 0) {
                    if (state.conditionalConditionOf(value)) |condition| {
                        summary = .{
                            .dense = dense,
                            .class = .conditional_owned,
                            .repr = repr,
                            .balance = @intCast(units),
                            .condition = .some(@backingInt(condition.local)),
                            .condition_mask = condition.mask,
                        };
                    } else {
                        summary = .{ .dense = dense, .class = .owned, .repr = repr, .balance = @intCast(units), .condition = .none, .condition_mask = 0, .claims = state.claimsOf(value), .repeat_claims = state.repeatClaimsOf(value) };
                    }
                } else if (try self.valueIsLive(state, value)) {
                    summary = .{
                        .dense = dense,
                        .class = .borrowed,
                        .repr = repr,
                        .balance = 0,
                        .condition = .none,
                        .condition_mask = 0,
                    };
                } else if (self.isInlineAggregateRepresentation(self.proc_locals.items[dense]) or self.isListRepresentation(self.proc_locals.items[dense])) {
                    summary = .{
                        .dense = dense,
                        .class = .representation,
                        .repr = repr,
                        .balance = 0,
                        .condition = .none,
                        .condition_mask = 0,
                    };
                }
                summary.abi_live = self.values.items[value].always_live;
                summary.immortal = self.values.items[value].immortal;
                if (summary.class != .unbound and summary.class != .representation) {
                    if (repr == dense) {
                        const made = try self.makeSummaryProvenance(state, value);
                        summary.provenance = made.provenance;
                        if (made.uncarried_live_lender) summary.abi_live = true;
                    } else {
                        const representative = self.summary_scratch.items[self.summary_index_scratch.get(repr).?];
                        summary.provenance = representative.provenance;
                        if (representative.abi_live) summary.abi_live = true;
                    }
                }
            }
            summary.maybe_uninitialized_unresolved = state.maybeUninitializedIsUnresolved(dense);
            summary.maybe_uninitialized_released = state.maybeUninitializedMayBeReleased(dense);
            if (summary.class != .unbound) {
                if (state.knownVariant(value)) |known| summary.known_variant = .some(known);
                summary.decided_outcome = state.decidedOutcome(value);
            }
            try self.summary_index_scratch.put(dense, @intCast(self.summary_scratch.items.len));
            try self.summary_scratch.append(self.allocator, summary);
        }

        return .{
            .locals = self.summary_scratch.items,
            .variant_discriminants = try self.collectSummaryVariantDiscriminants(state),
        };
    }

    /// Collects ascending `(local, container_repr)` pairs for active scalar
    /// discriminant associations whose container is bound to a non-unbound
    /// entry in `self.summary_scratch`.
    fn collectSummaryVariantDiscriminants(self: *Certifier, state: *const State) Allocator.Error![]const VariantDiscriminantSummary {
        self.variant_discriminant_summary_scratch.clearRetainingCapacity();
        if (state.variant_discriminants.root == null) return self.variant_discriminant_summary_scratch.items;
        var iter = state.variant_discriminants.iterator();
        while (iter.next()) |entry| {
            if (entry.value == no_value) continue;
            const repr = self.repr_scratch.get(entry.value) orelse continue;
            const summary_idx = self.summary_index_scratch.get(repr) orelse continue;
            const summary_entry = self.summary_scratch.items[summary_idx];
            if (summary_entry.class == .unbound) continue;
            try self.variant_discriminant_summary_scratch.append(self.allocator, .{
                .local = entry.index,
                .container_repr = summary_entry.repr,
            });
        }
        return self.variant_discriminant_summary_scratch.items;
    }

    /// Ascending positions the state binds or holds a conditional-cell fact
    /// for, into `domain_list_scratch`.
    fn collectStateDomain(self: *Certifier, state: *const State) Allocator.Error!void {
        self.domain_list_scratch.clearRetainingCapacity();
        var bound = state.local_value.iterator();
        while (bound.next()) |binding| try self.domain_list_scratch.append(self.allocator, binding.index);
        var unresolved = state.maybe_uninitialized_unresolved.iterator();
        while (unresolved.next()) |flag| try self.domain_list_scratch.append(self.allocator, flag.index);
        var released = state.maybe_uninitialized_released.iterator();
        while (released.next()) |flag| try self.domain_list_scratch.append(self.allocator, flag.index);
        std.mem.sort(u32, self.domain_list_scratch.items, {}, std.sort.asc(u32));
        var unique: usize = 0;
        for (self.domain_list_scratch.items) |dense| {
            if (unique != 0 and self.domain_list_scratch.items[unique - 1] == dense) continue;
            self.domain_list_scratch.items[unique] = dense;
            unique += 1;
        }
        self.domain_list_scratch.shrinkRetainingCapacity(unique);
    }

    /// Collects every normalized value that anchors a borrowed value in a join
    /// summary. ABI-live sources are preferred through complete lender chains:
    /// a retained intermediate may carry a unit, but it is not the durable
    /// source of a borrow whose lender chain continues to an ABI-live value.
    /// If no complete ABI-live lender chain exists, fall back to the shallowest
    /// live carriers, preserving the old unit/holder proof for non-ABI borrows.
    fn collectBorrowSummaryAnchorValues(self: *Certifier, state: *const State, value: ValueId, anchors: *std.ArrayList(ValueId)) Allocator.Error!bool {
        const seen = try self.valueWalkScratch();
        anchors.clearRetainingCapacity();
        if (try self.collectBorrowSummaryAbiAnchorsSeen(value, seen, anchors)) {
            return true;
        }
        anchors.clearRetainingCapacity();
        return self.collectBorrowSummaryCarrierAnchorsSeen(state, value, seen, anchors);
    }

    /// A value whose lenders (and, for carrier anchors, holder) decide its
    /// anchors. Its `seen` bit stays set until the frame finishes.
    const AnchorFrame = struct {
        value: ValueId,
        /// The anchor count before this value's anchors, restored when its
        /// lender chain is incomplete.
        start: usize,
        index: usize = 0,
        stage: enum { lenders, holder, holder_result } = .lenders,
    };

    fn popAnchorFrame(frames: *std.ArrayList(AnchorFrame), seen: *std.bit_set.DynamicBitSetUnmanaged) void {
        const frame = frames.pop().?;
        seen.unset(@intCast(frame.value));
    }

    fn releaseAnchorFrames(self: *Certifier, frames: *std.ArrayList(AnchorFrame), seen: *std.bit_set.DynamicBitSetUnmanaged) void {
        for (frames.items) |frame| seen.unset(@intCast(frame.value));
        frames.deinit(self.allocator);
    }

    /// Anchors of a borrow whose every lender chain reaches ABI-live values.
    fn collectBorrowSummaryAbiAnchorsSeen(self: *Certifier, root: ValueId, seen: *std.bit_set.DynamicBitSetUnmanaged, anchors: *std.ArrayList(ValueId)) Allocator.Error!bool {
        var frames = std.ArrayList(AnchorFrame).empty;
        defer self.releaseAnchorFrames(&frames, seen);
        var answer = try self.enterAbiAnchor(&frames, root, seen, anchors);
        while (frames.items.len > 0) {
            const frame = &frames.items[frames.items.len - 1];
            if (answer) |complete| if (!complete) {
                anchors.shrinkRetainingCapacity(frame.start);
                popAnchorFrame(&frames, seen);
                continue;
            };
            const lenders = self.values.items[frame.value].lenders;
            if (frame.index < lenders.len) {
                const lender = lenders[frame.index];
                frame.index += 1;
                answer = try self.enterAbiAnchor(&frames, lender, seen, anchors);
                continue;
            }
            popAnchorFrame(&frames, seen);
            answer = true;
        }
        return answer.?;
    }

    fn enterAbiAnchor(self: *Certifier, frames: *std.ArrayList(AnchorFrame), value: ValueId, seen: *std.bit_set.DynamicBitSetUnmanaged, anchors: *std.ArrayList(ValueId)) Allocator.Error!?bool {
        if (value == no_value or value >= self.values.items.len) return false;
        const value_index: usize = @intCast(value);
        if (seen.isSet(value_index)) return false;
        const info = self.values.items[value];
        if (info.always_live) {
            try appendUniqueValueId(anchors, self.allocator, value);
            return true;
        }
        if (info.lenders.len == 0) return false;
        try frames.append(self.allocator, .{ .value = value, .start = anchors.items.len });
        seen.set(value_index);
        return null;
    }

    /// Anchors of a borrow at the shallowest live carriers: a value holding a
    /// live unit and a live projection the summary carries each anchor
    /// themselves, then complete lender chains, then the holder. A carried
    /// projection is an anchor because a later take can move the unit it reads
    /// out of its container and into it, which ends the container's life but
    /// not its own: a tag union's payload view holds the fields that remain
    /// once one of them is taken.
    fn collectBorrowSummaryCarrierAnchorsSeen(self: *Certifier, state: *const State, root: ValueId, seen: *std.bit_set.DynamicBitSetUnmanaged, anchors: *std.ArrayList(ValueId)) Allocator.Error!bool {
        var frames = std.ArrayList(AnchorFrame).empty;
        defer self.releaseAnchorFrames(&frames, seen);
        var answer = try self.enterCarrierAnchor(state, &frames, root, seen, anchors);
        while (frames.items.len > 0) {
            const frame = &frames.items[frames.items.len - 1];
            switch (frame.stage) {
                .lenders => {
                    if (answer) |complete| if (!complete) {
                        anchors.shrinkRetainingCapacity(frame.start);
                        frame.stage = .holder;
                        answer = null;
                        continue;
                    };
                    const lenders = self.values.items[frame.value].lenders;
                    if (frame.index < lenders.len) {
                        const lender = lenders[frame.index];
                        frame.index += 1;
                        answer = try self.enterCarrierAnchor(state, &frames, lender, seen, anchors);
                        continue;
                    }
                    popAnchorFrame(&frames, seen);
                    answer = true;
                },
                .holder => {
                    const holder = state.holderOf(frame.value);
                    if (holder == no_value) {
                        popAnchorFrame(&frames, seen);
                        answer = false;
                        continue;
                    }
                    frame.stage = .holder_result;
                    answer = try self.enterCarrierAnchor(state, &frames, holder, seen, anchors);
                },
                .holder_result => popAnchorFrame(&frames, seen),
            }
        }
        return answer.?;
    }

    fn enterCarrierAnchor(self: *Certifier, state: *const State, frames: *std.ArrayList(AnchorFrame), value: ValueId, seen: *std.bit_set.DynamicBitSetUnmanaged, anchors: *std.ArrayList(ValueId)) Allocator.Error!?bool {
        if (value == no_value or value >= self.values.items.len) return false;
        const value_index: usize = @intCast(value);
        if (seen.isSet(value_index)) return false;
        const info = self.values.items[value];
        if (info.always_live) {
            try appendUniqueValueId(anchors, self.allocator, value);
            return true;
        }
        if (info.payload_source != no_value and self.repr_scratch.contains(value) and try self.valueIsLiveSeen(state, value, seen)) {
            try appendUniqueValueId(anchors, self.allocator, value);
            return true;
        }
        seen.set(value_index);
        const live = state.balanceOf(value) > 0 and !(self.claimsSpendUnit(state, value) catch |err| {
            seen.unset(value_index);
            return err;
        });
        if (live) {
            seen.unset(value_index);
            try appendUniqueValueId(anchors, self.allocator, value);
            return true;
        }
        frames.append(self.allocator, .{
            .value = value,
            .start = anchors.items.len,
            .stage = if (info.lenders.len != 0) .lenders else .holder,
        }) catch |err| {
            seen.unset(value_index);
            return err;
        };
        return null;
    }

    /// Adds one lifetime dependency to a normalized representative list. A
    /// directly carried dependency stays as that representative so its own
    /// sparse provenance remains available. An unbound intermediate is
    /// reduced to the live carriers the existing certifier proof uses.
    /// Appends the summarized carrier of every liveness anchor of
    /// `dependency`, and reports whether each live anchor had one. A live
    /// anchor with no summarized carrier cannot be referenced by the summary
    /// at all; per the carried-into-join invariant it is either ABI-live or
    /// fully claimed, so the caller records the liveness it proves on the
    /// entry itself instead of through a dangling local reference.
    fn appendSummaryDependencyReprs(
        self: *Certifier,
        state: *const State,
        dependency: ValueId,
        reprs: *std.ArrayList(u32),
    ) Allocator.Error!bool {
        if (self.repr_scratch.get(dependency)) |repr| {
            try appendUniqueU32(reprs, self.allocator, repr);
            return true;
        }

        if (!try self.collectBorrowSummaryAnchorValues(state, dependency, &self.provenance_value_scratch)) return true;
        var all_carried = true;
        for (self.provenance_value_scratch.items) |anchor| {
            if (self.repr_scratch.get(anchor)) |repr| {
                try appendUniqueU32(reprs, self.allocator, repr);
            } else {
                all_carried = false;
            }
        }
        return all_carried;
    }

    /// Builds the sparse provenance attached to one alias-class
    /// representative. Positive ownership balance does not suppress these
    /// edges: they become active if later statements spend the explicit unit.
    const SummaryProvenanceResult = struct {
        provenance: ?*const SummaryProvenance,
        /// A live lender anchor had no summarized carrier local. Per the
        /// carried-into-join invariant such an anchor is either ABI-live or
        /// fully claimed, and both outlive every read of the borrow, so the
        /// entry itself carries the liveness the dropped reference proved.
        uncarried_live_lender: bool,
    };

    fn makeSummaryProvenance(
        self: *Certifier,
        state: *const State,
        value: ValueId,
    ) Allocator.Error!SummaryProvenanceResult {
        const info = self.values.items[value];
        self.provenance_lender_scratch.clearRetainingCapacity();
        self.provenance_holder_scratch.clearRetainingCapacity();

        // Preserve only currently valid proof alternatives. A dead lender is
        // irrelevant while an explicit unit exists and cannot make the value
        // live after that unit is spent.
        var lenders_live = info.lenders.len != 0;
        for (info.lenders) |lender| {
            if (!try self.valueIsLive(state, lender)) {
                lenders_live = false;
                break;
            }
        }
        var uncarried_live_lender = false;
        if (lenders_live) {
            for (info.lenders) |lender| {
                if (!try self.appendSummaryDependencyReprs(state, lender, &self.provenance_lender_scratch)) {
                    uncarried_live_lender = true;
                }
            }
        }
        const holder = state.holderOf(value);
        if (holder != no_value and try self.valueIsLive(state, holder)) {
            _ = try self.appendSummaryDependencyReprs(state, holder, &self.provenance_holder_scratch);
        }

        const payload_source: OptionalU32 = if (!try self.namesPayloadSource(state, value))
            .none
        else
            .of(self.repr_scratch.get(info.payload_source));
        if (self.provenance_lender_scratch.items.len == 0 and
            self.provenance_holder_scratch.items.len == 0 and
            payload_source == .none)
        {
            return .{ .provenance = null, .uncarried_live_lender = uncarried_live_lender };
        }

        std.mem.sort(u32, self.provenance_lender_scratch.items, {}, comptime std.sort.asc(u32));
        std.mem.sort(u32, self.provenance_holder_scratch.items, {}, comptime std.sort.asc(u32));
        const provenance = try self.internProvenance(.{
            .lender_reprs = self.provenance_lender_scratch.items,
            .holder_reprs = self.provenance_holder_scratch.items,
            .payload_source = payload_source,
            .payload_projection = if (payload_source == .none)
                arc_dismantle.Projection.none
            else
                info.payload_projection,
            .payload_taken = payload_source != .none and info.payload_taken,
            .payload_in_box = payload_source != .none and info.payload_in_box,
        });
        return .{ .provenance = provenance, .uncarried_live_lender = uncarried_live_lender };
    }

    /// Whether what `value` was read out of matters past a join: it lives, or
    /// it is a tag union whose unit went to `value`, its payload. That
    /// payload read again out of the union's own bytes is `value`
    /// (`earlierPayloadStruct`), with the fields `value` still holds.
    fn namesPayloadSource(self: *Certifier, state: *const State, value: ValueId) Allocator.Error!bool {
        const info = self.values.items[value];
        if (info.payload_source == no_value) return false;
        if (try self.valueIsLive(state, info.payload_source)) return true;
        return info.payload_projection.kind == .tag_payload_struct and !info.payload_taken and state.balanceOf(value) != 0 and
            self.isInlineAggregateRepresentation(self.values.items[info.payload_source].origin);
    }

    /// The canonical provenance equal to `candidate`, whose slices may be
    /// scratch storage.
    fn internProvenance(self: *Certifier, candidate: SummaryProvenance) Allocator.Error!*const SummaryProvenance {
        const interned = try self.provenance_interner.getOrPutContext(
            self.allocator,
            candidate,
            .{},
        );
        if (interned.found_existing) return interned.value_ptr.*;
        errdefer _ = self.provenance_interner.removeContext(candidate, .{});

        const arena = self.lender_arena.allocator();
        const provenance = try arena.create(SummaryProvenance);
        provenance.* = .{
            .lender_reprs = if (candidate.lender_reprs.len == 0)
                &.{}
            else
                try arena.dupe(u32, candidate.lender_reprs),
            .holder_reprs = if (candidate.holder_reprs.len == 0)
                &.{}
            else
                try arena.dupe(u32, candidate.holder_reprs),
            .payload_source = candidate.payload_source,
            .payload_projection = candidate.payload_projection,
            .payload_taken = candidate.payload_taken,
            .payload_in_box = candidate.payload_in_box,
        };
        interned.key_ptr.* = provenance.*;
        interned.value_ptr.* = provenance;
        return provenance;
    }

    fn summaryDigest(cursor: LIR.CFStmtId, summary: Summary) u64 {
        var hasher = std.hash.Wyhash.init(0x6172635f63657274);
        hasher.update(std.mem.asBytes(&cursor));
        for (summary.locals) |entry| {
            if (entry.class == .unbound and
                !entry.maybe_uninitialized_unresolved and
                !entry.maybe_uninitialized_released) continue;
            hasher.update(std.mem.asBytes(&entry.dense));
            hasher.update(std.mem.asBytes(&entry.maybe_uninitialized_unresolved));
            hasher.update(std.mem.asBytes(&entry.maybe_uninitialized_released));
            hasher.update(std.mem.asBytes(&entry.class));
            hasher.update(std.mem.asBytes(&entry.repr));
            hasher.update(std.mem.asBytes(&entry.balance));
            const has_provenance: u8 = @intFromBool(entry.provenance != null);
            hasher.update(std.mem.asBytes(&has_provenance));
            if (entry.provenance) |provenance| {
                const lender_count: u32 = @intCast(provenance.lender_reprs.len);
                hasher.update(std.mem.asBytes(&lender_count));
                for (provenance.lender_reprs) |lender_repr| {
                    hasher.update(std.mem.asBytes(&lender_repr));
                }
                const holder_count: u32 = @intCast(provenance.holder_reprs.len);
                hasher.update(std.mem.asBytes(&holder_count));
                for (provenance.holder_reprs) |holder_repr| {
                    hasher.update(std.mem.asBytes(&holder_repr));
                }
                hasher.update(std.mem.asBytes(&provenance.payload_source));
                hasher.update(std.mem.asBytes(&provenance.payload_projection));
                hasher.update(std.mem.asBytes(&provenance.payload_taken));
                hasher.update(std.mem.asBytes(&provenance.payload_in_box));
            }
            hasher.update(std.mem.asBytes(&entry.abi_live));
            hasher.update(std.mem.asBytes(&entry.immortal));
            hasher.update(std.mem.asBytes(&entry.condition));
            hasher.update(std.mem.asBytes(&entry.condition_mask));
            entry.claims.hashInto(&hasher);
            RepeatClaims.hashInto(entry.repeat_claims, &hasher);
            hasher.update(std.mem.asBytes(&entry.known_variant));
            if (entry.decided_outcome) |decided| {
                hasher.update(std.mem.asBytes(&decided.refinement));
                hasher.update(std.mem.asBytes(&decided.outcomes));
                hasher.update(std.mem.asBytes(&decided.counted));
                hasher.update(std.mem.asBytes(&decided.handed_back));
            }
        }
        const vd_count: u32 = @intCast(summary.variant_discriminants.len);
        hasher.update(std.mem.asBytes(&vd_count));
        for (summary.variant_discriminants) |vd| {
            hasher.update(std.mem.asBytes(&vd.local));
            hasher.update(std.mem.asBytes(&vd.container_repr));
        }
        return hasher.final();
    }

    /// Rebuilds a fresh state from an agreed join-entry summary. Alias sets
    /// share one fresh value; borrows are re-linked to the fresh values of the
    /// locals their liveness anchors on.
    fn stateFromSummary(self: *Certifier, summary: Summary) CertifyError!State {
        var state = try State.init(self.state_arena.allocator(), self.local_dense.items, self.proc_locals.items.len, &self.last_liveness);
        errdefer state.deinit();

        for (summary.locals) |entry| {
            if (entry.maybe_uninitialized_unresolved) try state.setMaybeUninitializedUnresolved(entry.dense, true);
            if (entry.maybe_uninitialized_released) try state.setMaybeUninitializedReleased(entry.dense, true);
        }

        // Allocate every representative before attaching provenance. Lender,
        // holder, and payload edges may point forward in dense-local order.
        for (summary.locals) |entry| {
            const dense = entry.dense;
            if (entry.class == .unbound or entry.repr != dense) continue;
            const local = self.proc_locals.items[dense];
            const value = switch (entry.class) {
                .owned => try self.bindFresh(&state, local, @intCast(entry.balance), &.{}),
                .conditional_owned => blk: {
                    const conditional = try self.bindFresh(&state, local, 1, &.{});
                    try state.setConditional(conditional, .{ .local = @fromBackingInt(@intCast(entry.condition.get().?)), .mask = entry.condition_mask });
                    break :blk conditional;
                },
                .borrowed, .representation => try self.bindFresh(&state, local, 0, &.{}),
                .unbound => unreachable, // the loop skips unbound entries above
            };
            if (entry.abi_live) self.values.items[value].always_live = true;
            if (entry.immortal) self.values.items[value].immortal = true;
            if (!entry.claims.isEmpty()) try state.setClaims(value, entry.claims);
            if (entry.repeat_claims != null) try state.setRepeatClaims(value, entry.repeat_claims);
            if (entry.known_variant.get()) |known| try state.setKnownVariant(value, known);
            if (entry.decided_outcome) |decided| try state.setDecidedOutcome(value, decided);
        }

        for (summary.locals) |entry| {
            const dense = entry.dense;
            if (entry.class == .unbound or entry.repr == dense) continue;
            const representative = state.valueAtDense(entry.repr);
            if (representative == no_value) {
                return self.fail("join summary alias at dense local {d} had no representative", .{dense});
            }
            try state.bindValue(self.proc_locals.items[dense], representative);
        }

        var dependency_values = std.ArrayList(ValueId).empty;
        defer dependency_values.deinit(self.allocator);
        for (summary.locals) |entry| {
            const dense = entry.dense;
            if (entry.class == .unbound or entry.repr != dense) continue;
            const provenance = entry.provenance orelse continue;
            const value = state.valueAtDense(dense);
            const origin = self.values.items[value].origin;

            dependency_values.clearRetainingCapacity();
            for (provenance.lender_reprs) |lender_dense| {
                if (lender_dense >= self.proc_locals.items.len) {
                    return self.fail("local {d} crossed a join with an invalid lender", .{@backingInt(origin)});
                }
                const lender = state.valueAtDense(lender_dense);
                if (lender == no_value) {
                    return self.fail("local {d} crossed a join without a live lender local", .{@backingInt(origin)});
                }
                try dependency_values.append(self.allocator, lender);
            }
            if (dependency_values.items.len != 0) {
                self.values.items[value].lenders = try self.lender_arena.allocator().dupe(ValueId, dependency_values.items);
            }

            dependency_values.clearRetainingCapacity();
            for (provenance.holder_reprs) |holder_dense| {
                if (holder_dense >= self.proc_locals.items.len) {
                    return self.fail("local {d} crossed a join with an invalid holder", .{@backingInt(origin)});
                }
                const holder_anchor = state.valueAtDense(holder_dense);
                if (holder_anchor == no_value) {
                    return self.fail("local {d} crossed a join without a live holder local", .{@backingInt(origin)});
                }
                try dependency_values.append(self.allocator, holder_anchor);
            }
            if (dependency_values.items.len == 1) {
                try state.setHolder(value, dependency_values.items[0]);
            } else if (dependency_values.items.len > 1) {
                const synthetic_holder = try self.newValue(origin, dependency_values.items, false);
                try state.setHolder(value, synthetic_holder);
            }

            if (provenance.payload_source.get()) |payload_source| {
                if (payload_source >= self.proc_locals.items.len) {
                    return self.fail("local {d} crossed a join with an invalid payload source", .{@backingInt(origin)});
                }
                const container = state.valueAtDense(payload_source);
                if (container == no_value) {
                    return self.fail("local {d} crossed a join without its payload source", .{@backingInt(origin)});
                }
                self.setPayloadSource(value, container, provenance.payload_projection);
                self.values.items[value].payload_taken = provenance.payload_taken;
                self.values.items[value].payload_in_box = provenance.payload_in_box;
            }
        }

        // Validate only after every provenance edge is restored: an anchor's
        // own sparse provenance may appear later in dense-local order.
        for (summary.locals) |entry| {
            const dense = entry.dense;
            if (entry.class != .borrowed or entry.repr != dense) continue;
            const value = state.valueAtDense(dense);
            if (!try self.valueIsLive(&state, value)) {
                return self.fail("borrowed local {d} crossed a join without a live owner local", .{@backingInt(self.proc_locals.items[dense])});
            }
        }
        for (summary.variant_discriminants) |disc| {
            const container = state.valueAtDense(disc.container_repr);
            if (container == no_value) {
                return self.fail("join summary variant discriminant for local {d} had no container", .{disc.local});
            }
            try state.setVariantDiscriminant(@fromBackingInt(@intCast(disc.local)), container);
        }
        return state;
    }

    /// Groups whose balance vectors sit pointwise strictly below a new
    /// mode-identical, partition-identical summary are per-iteration
    /// accumulation evidence: two such entries can never both certify
    /// against the one shared body (every terminal path consumes a fixed
    /// unit count), so distinct balances either fail a walk or are shunted
    /// through jumps forever—unbounded refcount growth, a leak. Valid
    /// inserter output keeps balances at 0 or 1 outside transient aggregate
    /// windows, so a strictly-growing set this deep is reported as a
    /// finding. Any infinite set of distinct balance vectors contains an
    /// ascending subsequence (Dickson's lemma), so this bound also makes
    /// group creation—and with it the whole fixpoint—structurally
    /// terminating.
    const balance_growth_finding_threshold = 8;

    /// Absorbs one jump-entry summary into the join's groups.
    ///
    /// A group accepts the summary when every name's ownership mode matches
    /// (`modesCompatible`); the group's must-alias partition then becomes
    /// the meet of the two partitions and per-fine-class balances are
    /// re-attributed (`meetGroupSummary`). A summary no group accepts
    /// starts a new group, so refinement splits exactly along the entry-state
    /// modes real in-edges disagree about—every group is witnessed by at least
    /// one real jump, and a group walk can never manufacture a false
    /// positive that no refinement traces back to a real entry state.
    fn absorbJoinSummary(
        self: *Certifier,
        record: *JoinRecord,
        summary: Summary,
        join_id: LIR.JoinPointId,
    ) CertifyError!AbsorbOutcome {
        var growth_witnesses: usize = 0;
        for (record.groups.items, 0..) |*group, group_index| {
            if (!modesCompatible(group.summary, summary.locals)) continue;
            switch (try self.meetGroupSummary(group, summary)) {
                .unchanged => return .{ .covered = group_index },
                .refined => {
                    group.version += 1;
                    return .{ .walk = group_index };
                },
                .conflict => {
                    if (summaryBalanceAbove(summary.locals, group.summary)) {
                        growth_witnesses += 1;
                        if (growth_witnesses >= balance_growth_finding_threshold) {
                            self.diag.context_proc = self.current_proc;
                            return self.fail(
                                "ownership balance grows without bound across jumps to join {d}: per-iteration accumulation",
                                .{@backingInt(join_id)},
                            );
                        }
                    }
                },
            }
        }
        const copy = try self.allocator.dupe(LocalSummary, summary.locals);
        errdefer self.allocator.free(copy);
        const vd_copy = try self.allocator.dupe(VariantDiscriminantSummary, summary.variant_discriminants);
        errdefer self.allocator.free(vd_copy);
        try record.groups.append(self.allocator, .{ .summary = copy, .variant_discriminants = vd_copy, .queued = false });
        return .{ .walk = record.groups.items.len - 1 };
    }

    /// True when the two summaries assign every name the same ownership
    /// mode: same class, same presence condition for conditional ownership,
    /// and joinable sparse provenance. Partition (`repr`), balances, and lender
    /// sets are the joinable components and are deliberately not compared here.
    fn modesCompatible(a: []const LocalSummary, b: []const LocalSummary) bool {
        var pairs = SummaryPairs{ .a = a, .b = b };
        while (pairs.next()) |pair| {
            const ga = pair.a;
            const sb = pair.b;
            if (ga.class != sb.class) return false;
            if (!std.meta.eql(ga.decided_outcome, sb.decided_outcome)) return false;
            if (ga.maybe_uninitialized_unresolved != sb.maybe_uninitialized_unresolved) return false;
            if (immortalMeetsMortal(ga, sb)) {
                // The meet keeps the mortal entry (`meetImmortal`), so only
                // the components that entry cannot absorb must agree.
                if (ga.class == .owned and (!ga.claims.eql(sb.claims) or
                    !RepeatClaims.eql(ga.repeat_claims, sb.repeat_claims))) return false;
                continue;
            }
            if (ga.abi_live != sb.abi_live) return false;
            if (ga.immortal != sb.immortal) return false;
            switch (ga.class) {
                .unbound, .representation => {},
                // Claims are per-field spend records, not attributable
                // balances; states disagreeing on them walk separately.
                .owned => if (!ga.claims.eql(sb.claims) or
                    !RepeatClaims.eql(ga.repeat_claims, sb.repeat_claims) or
                    !summaryProofsJoinable(ga.provenance, sb.provenance)) return false,
                .conditional_owned => if (ga.condition != sb.condition or
                    ga.condition_mask != sb.condition_mask or
                    !summaryProvenanceEql(ga.provenance, sb.provenance)) return false,
                .borrowed => if (!summaryProofsJoinable(ga.provenance, sb.provenance)) return false,
            }
        }
        return true;
    }

    /// Whether an aligned pair of entries holds different lender conjunctions.
    /// `modesCompatible` has already proved every other component of the two
    /// proofs equal, and a `.representation` entry's proof is not compared.
    fn lendersDisagree(a: LocalSummary, b: LocalSummary) bool {
        if (immortalMeetsMortal(a, b)) return false;
        return switch (a.class) {
            .unbound, .representation, .conditional_owned => false,
            .owned, .borrowed => !summaryProvenanceEql(a.provenance, b.provenance),
        };
    }

    /// Whether every lender disagreement between two summaries of one
    /// partition joins without changing what either summary proves: each
    /// lender of a disagreeing name must have the same proof in both, so a
    /// failed liveness check of that name under the union is a failed check
    /// under the summary that named the dead lender.
    ///
    /// Lender graphs stay acyclic under this rule. A union can only close a
    /// cycle by combining an edge only the group has with an edge only the
    /// summary has, each leaving a disagreeing name, and a disagreeing name
    /// lends only from names that agree, whose edges both sides share.
    fn lenderUnionsAreExact(group: []const LocalSummary, incoming: []const LocalSummary) bool {
        for (group, incoming) |a, b| {
            if (!lendersDisagree(a, b)) continue;
            for ([_]*const SummaryProvenance{ a.provenance.?, b.provenance.? }) |proof| {
                for (proof.lender_reprs) |lender| {
                    const position = std.sort.binarySearch(LocalSummary, group, lender, compareSummaryDense).?;
                    if (lendersDisagree(group[position], incoming[position])) return false;
                }
            }
        }
        return true;
    }

    /// Whether an aligned pair holds an immortal value on one side and a
    /// mortal value of the same owned or borrowed class on the other. Such a
    /// pair meets to the mortal entry: the merged value must be released and
    /// lives only by the mortal entry's units, lenders and ABI liveness, which
    /// is stricter than an immortal value needs. Splitting the group instead
    /// would double the groups at every join a literal or payload-free tag
    /// reaches on some paths, so joins in sequence would walk exponentially
    /// many groups.
    fn immortalMeetsMortal(a: LocalSummary, b: LocalSummary) bool {
        if (a.immortal == b.immortal) return false;
        return switch (a.class) {
            .owned, .borrowed => true,
            .unbound, .representation, .conditional_owned => false,
        };
    }

    /// Meets the group entry with an arriving entry of an immortal-mortal
    /// pair. Reports whether the group entry changed.
    fn meetImmortal(entry: *LocalSummary, arriving: LocalSummary) bool {
        if (!immortalMeetsMortal(entry.*, arriving)) return false;
        if (!entry.immortal) return false;
        entry.immortal = false;
        entry.abi_live = arriving.abi_live;
        entry.provenance = arriving.provenance;
        return true;
    }

    fn compareSummaryDense(dense: u32, entry: LocalSummary) std.math.Order {
        return std.math.order(dense, entry.dense);
    }

    /// The group entry's lender conjunction extended by the arriving entry's.
    /// Reports whether it grew.
    fn joinLenders(self: *Certifier, entry: *LocalSummary, arriving: LocalSummary) Allocator.Error!bool {
        const proof = entry.provenance.?;
        self.provenance_lender_scratch.clearRetainingCapacity();
        try self.provenance_lender_scratch.appendSlice(self.allocator, proof.lender_reprs);
        for (arriving.provenance.?.lender_reprs) |lender| {
            try appendUniqueU32(&self.provenance_lender_scratch, self.allocator, lender);
        }
        if (self.provenance_lender_scratch.items.len == proof.lender_reprs.len) return false;
        std.mem.sort(u32, self.provenance_lender_scratch.items, {}, comptime std.sort.asc(u32));
        var joined = proof.*;
        joined.lender_reprs = self.provenance_lender_scratch.items;
        entry.provenance = try self.internProvenance(joined);
        return true;
    }

    /// Gives an alias set the same balance in both aligned summaries when
    /// either side's value is immortal. No runtime count observes an immortal
    /// value's units and none has to be spent, so its balance says nothing
    /// the other entry must match: a mortal side's balance stands, and of two
    /// immortal balances the lower one, which demands more of the body.
    /// Reports whether a group entry changed.
    fn reconcileImmortalBalances(group: []LocalSummary, incoming: []LocalSummary) bool {
        var changed = false;
        for (group, incoming) |a, b| {
            if (a.class != .owned or a.balance == b.balance) continue;
            if (!a.immortal and !b.immortal) continue;
            if (a.dense != a.repr or b.dense != b.repr) continue;
            // Names aliased on one side only are attributed by the partition
            // meet instead.
            const same_names = for (group, incoming) |other_a, other_b| {
                if (other_a.class != .owned) continue;
                if ((other_a.repr == a.repr) != (other_b.repr == b.repr)) break false;
            } else true;
            if (!same_names) continue;
            const balance = if (!a.immortal) a.balance else if (!b.immortal) b.balance else @min(a.balance, b.balance);
            if (balance != a.balance) changed = true;
            for (group, incoming) |*entry, *arriving| {
                if (entry.class != .owned or entry.repr != a.repr) continue;
                entry.balance = balance;
                arriving.balance = balance;
            }
        }
        return changed;
    }

    /// True when `b` and `a` have identical partitions and `a`'s balances
    /// are pointwise >= `b`'s with at least one strictly greater, over the
    /// values that are mortal in both.
    fn summaryBalanceAbove(a: []const LocalSummary, b: []const LocalSummary) bool {
        var strict = false;
        var pairs = SummaryPairs{ .a = a, .b = b };
        while (pairs.next()) |pair| {
            const ea = pair.a;
            const eb = pair.b;
            if (ea.repr != eb.repr) return false;
            if (ea.class != .owned and ea.class != .conditional_owned) continue;
            if (ea.immortal or eb.immortal) continue;
            if (ea.balance < eb.balance) return false;
            if (ea.balance > eb.balance) strict = true;
        }
        return strict;
    }

    const MeetOutcome = enum {
        /// The summary is subsumed: same partition, same balances.
        unchanged,
        /// The group's partition was refined (and balances re-attributed), a
        /// conditional cell gained a may-already-released fact, a known
        /// variant or discriminant association was dropped, an immortal
        /// value's balance fell or gave way to a mortal one, or a lender
        /// conjunction grew. The body must be re-walked under the stricter
        /// state. Each of these moves one name strictly down a finite chain.
        refined,
        /// Balance attribution failed: the summary's units cannot be
        /// reconciled with the group's (divergent entry balances, or an
        /// attribution the constraints leave ambiguous), or a lender
        /// disagreement has no exact union. The summary starts its own group.
        conflict,
    };

    /// Meets the group's must-alias partition with the summary's and
    /// re-attributes per-fine-class balances by constraint propagation.
    ///
    /// Two names share a meet class iff they share a class in the group AND
    /// in the summary. Each group class and each summary class then
    /// constrains the sum of its member meet-class balances to its own
    /// balance; propagation solves constraints with a single unknown until
    /// nothing changes. A full, consistent solution updates the group in
    /// place; anything else is a conflict.
    ///
    /// Lender conjunctions join by union only between summaries of one
    /// partition (`lenderUnionsAreExact`). Across a refinement, a name the
    /// summary aliased with its lender becomes a separate class, and a union
    /// there could reject a read that summary proves.
    fn meetGroupSummary(self: *Certifier, group: *JoinGroup, summary: Summary) CertifyError!MeetOutcome {
        // Align both summaries over the union of their positions.
        self.align_left_scratch.clearRetainingCapacity();
        self.align_right_scratch.clearRetainingCapacity();
        var pairs = SummaryPairs{ .a = group.summary, .b = summary.locals };
        while (pairs.next()) |pair| {
            var left = pair.a;
            left.dense = pair.dense;
            var right = pair.b;
            right.dense = pair.dense;
            try self.align_left_scratch.append(self.allocator, left);
            try self.align_right_scratch.append(self.allocator, right);
        }
        const g = self.align_left_scratch.items;
        const incoming = self.align_right_scratch.items;
        const immortal_balance_changed = reconcileImmortalBalances(g, incoming);
        // Identical partitions already state every constraint's solution.
        // Validate balances directly and avoid allocating or hashing a meet
        // graph for unchanged arrivals (the usual case for field parsers).
        var same_partition = true;
        var same_balances = true;
        for (g, incoming) |a, b| {
            if (a.class == .unbound) continue;
            if (a.repr != b.repr) same_partition = false;
            if ((a.class == .owned or a.class == .conditional_owned) and a.balance != b.balance) same_balances = false;
        }
        if (same_partition) {
            if (!same_balances or !lenderUnionsAreExact(g, incoming)) return .conflict;
            var changed = immortal_balance_changed;
            for (g, incoming) |*entry, arriving| {
                if (!entry.maybe_uninitialized_released and arriving.maybe_uninitialized_released) {
                    entry.maybe_uninitialized_released = true;
                    changed = true;
                }
                if (entry.known_variant != .none and entry.known_variant != arriving.known_variant) {
                    entry.known_variant = .none;
                    changed = true;
                }
                if (lendersDisagree(entry.*, arriving) and try self.joinLenders(entry, arriving)) {
                    changed = true;
                }
                if (meetImmortal(entry, arriving)) changed = true;
            }
            const vd_changed = try self.meetVariantDiscriminantsSamePartition(group.variant_discriminants, summary.variant_discriminants);
            if (!changed and !vd_changed) return .unchanged;
            try self.commitGroupSummary(group, g, vd_changed);
            return .refined;
        }

        for (g, incoming) |a, b| {
            if (lendersDisagree(a, b)) return .conflict;
            // The mortal entry's lender positions name the group's
            // partition, which this meet is about to refine.
            if (immortalMeetsMortal(a, b) and (a.provenance != null or b.provenance != null)) return .conflict;
        }

        // The solver indexes classes by position, so representatives are
        // translated from dense positions to aligned positions and back.
        self.summary_index_scratch.clearRetainingCapacity();
        for (g, 0..) |entry, position| try self.summary_index_scratch.put(entry.dense, @intCast(position));
        self.solve_left_scratch.clearRetainingCapacity();
        self.solve_right_scratch.clearRetainingCapacity();
        for (g, incoming) |a, b| {
            var left = a;
            var right = b;
            if (a.class != .unbound) {
                left.repr = self.summary_index_scratch.get(a.repr).?;
                right.repr = self.summary_index_scratch.get(b.repr).?;
            }
            try self.solve_left_scratch.append(self.allocator, left);
            try self.solve_right_scratch.append(self.allocator, right);
        }
        const scratch = &self.join_meet_scratch;
        if (!try scratch.solve(self.allocator, self.solve_left_scratch.items, self.solve_right_scratch.items)) return .conflict;
        const meet_repr = scratch.reprs.items;
        const solved = scratch.units.items;

        // Commit: rewrite the group's partition and balances.
        var changed = immortal_balance_changed;
        for (g, incoming, 0..) |*entry, arriving, position| {
            if (!entry.maybe_uninitialized_released and arriving.maybe_uninitialized_released) {
                entry.maybe_uninitialized_released = true;
                changed = true;
            }
            if (entry.known_variant != .none and entry.known_variant != arriving.known_variant) {
                entry.known_variant = .none;
                changed = true;
            }
            if (entry.class == .unbound) continue;
            if (meetImmortal(entry, arriving)) changed = true;
            const representative = meet_repr[position];
            const new_repr = g[representative].dense;
            if (entry.repr != new_repr) {
                entry.repr = new_repr;
                changed = true;
            }
            if (entry.class == .owned or entry.class == .conditional_owned) {
                const units: u32 = @intCast(solved[representative]);
                if (entry.balance != units) {
                    entry.balance = units;
                    changed = true;
                }
            }
        }
        const vd_changed = try self.meetVariantDiscriminantsRefined(group.variant_discriminants, summary.variant_discriminants, g);
        if (!changed and !vd_changed) return .unchanged;
        try self.commitGroupSummary(group, g, vd_changed);
        return .refined;
    }

    fn meetVariantDiscriminantsSamePartition(
        self: *Certifier,
        group_vds: []const VariantDiscriminantSummary,
        incoming_vds: []const VariantDiscriminantSummary,
    ) Allocator.Error!bool {
        self.variant_discriminant_meet_scratch.clearRetainingCapacity();
        if (group_vds.len == 0) return false;
        var changed = false;
        var i: usize = 0;
        var j: usize = 0;
        while (i < group_vds.len and j < incoming_vds.len) {
            const a = group_vds[i];
            const b = incoming_vds[j];
            if (a.local < b.local) {
                changed = true;
                i += 1;
            } else if (a.local > b.local) {
                j += 1;
            } else {
                if (a.container_repr == b.container_repr) {
                    try self.variant_discriminant_meet_scratch.append(self.allocator, a);
                } else {
                    changed = true;
                }
                i += 1;
                j += 1;
            }
        }
        if (i < group_vds.len) changed = true;
        return changed;
    }

    fn meetVariantDiscriminantsRefined(
        self: *Certifier,
        group_vds: []const VariantDiscriminantSummary,
        incoming_vds: []const VariantDiscriminantSummary,
        aligned_group: []const LocalSummary,
    ) Allocator.Error!bool {
        self.variant_discriminant_meet_scratch.clearRetainingCapacity();
        if (group_vds.len == 0) return false;
        var changed = false;
        var i: usize = 0;
        var j: usize = 0;
        while (i < group_vds.len and j < incoming_vds.len) {
            const a = group_vds[i];
            const b = incoming_vds[j];
            if (a.local < b.local) {
                changed = true;
                i += 1;
            } else if (a.local > b.local) {
                j += 1;
            } else {
                const g_idx = self.summary_index_scratch.get(a.container_repr).?;
                const inc_idx = self.summary_index_scratch.get(b.container_repr).?;
                const pair = (@as(u64, g_idx) << 32) | inc_idx;
                if (self.join_meet_scratch.pairs.get(pair)) |rep_pos| {
                    const new_repr = aligned_group[rep_pos].dense;
                    if (new_repr != a.container_repr) changed = true;
                    try self.variant_discriminant_meet_scratch.append(self.allocator, .{
                        .local = a.local,
                        .container_repr = new_repr,
                    });
                } else {
                    changed = true;
                }
                i += 1;
                j += 1;
            }
        }
        if (i < group_vds.len) changed = true;
        return changed;
    }

    /// Stores an aligned meet result as the group's summary.
    fn commitGroupSummary(
        self: *Certifier,
        group: *JoinGroup,
        aligned: []const LocalSummary,
        vd_changed: bool,
    ) Allocator.Error!void {
        if (aligned.len == group.summary.len) {
            @memcpy(group.summary, aligned);
        } else {
            const replacement = try self.allocator.dupe(LocalSummary, aligned);
            self.allocator.free(group.summary);
            group.summary = replacement;
        }
        if (vd_changed) {
            const new_vds = self.variant_discriminant_meet_scratch.items;
            if (new_vds.len == group.variant_discriminants.len) {
                @memcpy(group.variant_discriminants, new_vds);
            } else {
                const vd_replacement = try self.allocator.dupe(VariantDiscriminantSummary, new_vds);
                self.allocator.free(group.variant_discriminants);
                group.variant_discriminants = vd_replacement;
            }
        }
    }

    /// Every erased call's closure and reuse source denote one allocation: both
    /// resolve to the same root. The reuse source need not be that root, because
    /// a committed reread (design.md "Field Takes From Dying Aggregates") is an
    /// alias that holds a unit of its own; the ledger walk checks which local
    /// has the unit a transfer moves.
    fn certifyErasedCallOwnerUses(self: *Certifier) CertifyError!void {
        for (self.erased_call_owner_checks.items) |check| {
            const closure_root = self.erased_owners.reuseSource(self.store, self.layouts, check.closure);
            const source_root = self.erased_owners.reuseSource(self.store, self.layouts, check.reuse_source);
            if (closure_root == source_root) continue;
            self.current_stmt = check.stmt;
            return self.fail(
                "erased call closure local {d} and reuse source local {d} do not denote the same allocation",
                .{ @backingInt(check.closure), @backingInt(check.reuse_source) },
            );
        }
    }

    /// Collect the records `proc` builds out of its own parameters, when some
    /// outcome hands parameters back.
    fn collectParamRecords(self: *Certifier, proc: LIR.LirProcSpec, body: LIR.CFStmtId) CertifyError!void {
        var stmts = std.ArrayList(LIR.CFStmtId).empty;
        defer stmts.deinit(self.allocator);
        if (!self.current_sig.outcomes.isEmpty()) {
            var walk = try body_clone.ReachableStmts.initWithAllocator(self.store, body, self.allocator);
            defer walk.deinit();
            while (try walk.next()) |stmt| try stmts.append(self.allocator, stmt);
        }
        try self.param_records.collect(self.store, self.layouts, stmts.items, proc.args, self.rc_local);
    }

    fn collectProcLocals(self: *Certifier, proc: LIR.LirProcSpec, body: LIR.CFStmtId) CertifyError!void {
        for (self.proc_locals.items) |local| self.local_dense.items[@backingInt(local)] = .none;
        self.proc_locals.clearRetainingCapacity();
        self.erased_owners.clear();
        self.erased_call_owner_checks.clearRetainingCapacity();
        if (self.local_dense.items.len < self.store.localCount()) {
            const old_len = self.local_dense.items.len;
            try self.local_dense.resize(self.allocator, self.store.localCount());
            @memset(self.local_dense.items[old_len..], .none);
        }

        self.region_parent.clearRetainingCapacity();
        self.region_enter.clearRetainingCapacity();
        self.region_exit.clearRetainingCapacity();
        self.region_of_join.clearRetainingCapacity();
        self.join_statement_regions.clearRetainingCapacity();
        self.region_extra_parents.clearRetainingCapacity();
        self.mention_sites.clearRetainingCapacity();
        self.scalar_write_sites.clearRetainingCapacity();
        try self.region_parent.append(self.allocator, .none);
        self.collect_region = 0;

        try self.collectParamRecords(proc, body);

        const proc_args = self.store.getLocalSpan(proc.args);
        for (0..GuardedList.borrowLen(proc_args)) |param_index| {
            const param = GuardedList.at(proc_args, param_index);
            try self.noteProcLocal(param);
            try self.erased_owners.noteDefinition(param, null);
        }

        // A statement belongs to every region whose walks reach it: the
        // innermost join body containing it, where a join's remainder belongs
        // to the region of its statement. Shared continuations can belong to
        // several regions; each one records the statement's references.
        const RegionStmt = struct { stmt: LIR.CFStmtId, region: u32 };
        var visited = collections.DenseMap(LIR.CFStmtId, void).init(self.allocator);
        defer visited.deinit();
        var region_visits = std.AutoHashMapUnmanaged(u64, void).empty;
        defer region_visits.deinit(self.allocator);
        var stack = std.ArrayList(RegionStmt).empty;
        defer stack.deinit(self.allocator);
        try stack.append(self.allocator, .{ .stmt = body, .region = 0 });
        var successors = std.ArrayList(LIR.CFStmtId).empty;
        defer successors.deinit(self.allocator);

        // A take must be the only observation of the hidden capture address:
        // on the unique path its bytes no longer own the values they encode.
        // A borrowed load of words that own nothing (a dynamic record's
        // descriptor and table words) observes none of those values.
        const CaptureReads = struct {
            arg: LIR.LocalId,
            count: usize = 0,

            fn note(reads: *@This(), local: LIR.LocalId) void {
                if (local == reads.arg) reads.count += 1;
            }
        };
        var capture_reads: ?CaptureReads = if (proc.erased_capture_arg != .none)
            .{ .arg = proc.erased_capture_arg.get().? }
        else
            null;
        var capture_take: ?LIR.CFStmtId = null;
        while (stack.pop()) |entry| {
            const current = entry.stmt;
            const region = entry.region;
            const region_visit = try region_visits.getOrPut(self.allocator, (@as(u64, @backingInt(current)) << 32) | region);
            if (region_visit.found_existing) continue;
            const first_visit = !visited.contains(current);
            if (first_visit) try visited.put(current, {});
            self.collect_region = region;

            const current_stmt = self.store.getCFStmtImmediate(current);
            if (region != 0) {
                if (body_clone.writtenLocal(current_stmt.*)) |target| {
                    if (!self.isRc(target)) {
                        try self.scalar_write_sites.append(self.allocator, .{ .local = @backingInt(target), .region = region });
                    }
                }
            }
            if (first_visit) try self.erased_owners.noteStmt(self.store, self.layouts, current_stmt.*);
            if (first_visit) if (capture_reads) |*reads| {
                const owns_nothing = current_stmt.* == .assign_low_level and
                    current_stmt.assign_low_level.op == .erased_capture_load_borrowed and
                    !self.isRc(current_stmt.assign_low_level.target);
                if (!owns_nothing) body_clone.forEachStmtRead(self.store, current_stmt.*, reads, CaptureReads.note);
            };
            switch (current_stmt.*) {
                .assign_ref => |assign| {
                    try self.noteProcLocal(assign.target);
                    try self.noteProcLocal(body_clone.refOpSource(assign.op));
                },
                .assign_literal => |assign| try self.noteProcLocal(assign.target),
                .init_uninitialized => |init| try self.noteProcLocal(init.target),
                inline .assign_call, .assign_low_level => |assign| {
                    if (current_stmt.* == .assign_low_level and current_stmt.assign_low_level.op == .erased_capture_take) {
                        if (region != 0 or (capture_take != null and capture_take != current)) {
                            self.current_stmt = current;
                            return self.fail("erased captures may only be taken once, outside repeatable joins", .{});
                        }
                        capture_take = current;
                    }
                    try self.noteProcLocal(assign.target);
                    try self.noteProcLocalSpan(assign.args);
                },
                .assign_call_erased => |assign_stmt| {
                    const assign = self.store.stmtRow(assign_stmt.data);
                    self.diag.context_proc = self.current_proc;
                    self.diag.context_stmt = current;
                    try certifyErasedCallArgsPlan(
                        self.allocator,
                        self.store,
                        self.layouts,
                        assign.arg_plan,
                        assign.args,
                        self.store.getLocalSpan(assign.args).len,
                        self.diag,
                    );
                    try self.noteProcLocal(assign_stmt.target);
                    try self.noteProcLocal(assign.closure);
                    if (assign.reuse_source.get()) |reuse_source| {
                        try self.noteProcLocal(reuse_source);
                        try self.erased_call_owner_checks.append(self.allocator, .{
                            .stmt = current,
                            .closure = assign.closure,
                            .reuse_source = reuse_source,
                        });
                    }
                    try self.noteProcLocalSpan(assign.args);
                },
                .assign_packed_erased_fn => |assign_stmt| {
                    const assign = self.store.stmtRow(assign_stmt.data);
                    try self.noteProcLocal(assign_stmt.target);
                    if (assign.capture.get()) |capture| try self.noteProcLocal(capture);
                    if (assign.reuse.get()) |reuse| try self.noteProcLocal(reuse);
                },
                .assign_list => |assign| {
                    try self.noteProcLocal(assign.target);
                    try self.noteProcLocalSpan(assign.elems);
                },
                .assign_struct => |assign| {
                    try self.noteProcLocal(assign.target);
                    try self.noteProcLocalSpan(assign.fields);
                },
                .assign_tag => |assign| {
                    try self.noteProcLocal(assign.target);
                    if (assign.payload) |payload| try self.noteProcLocal(payload);
                },
                .store_struct => |assign| {
                    try self.noteProcLocal(assign.dest);
                    try self.noteProcLocalSpan(assign.fields);
                },
                .store_tag => |assign| {
                    try self.noteProcLocal(assign.dest);
                    if (assign.payload) |payload| try self.noteProcLocal(payload);
                },
                .set_local => |assign| {
                    try self.noteProcLocal(assign.target);
                    try self.noteProcLocal(assign.value);
                },
                .debug => |debug_stmt| try self.noteProcLocal(debug_stmt.message),
                .expect_err => |expect_err_stmt| try self.noteProcLocal(expect_err_stmt.message),
                .expect => |expect_stmt| try self.noteProcLocal(expect_stmt.condition),
                inline .incref, .decref, .free => |rc| try self.noteProcLocal(rc.value),
                .decref_if_initialized => |rc| {
                    try self.noteProcLocal(rc.cond);
                    try self.noteProcLocal(rc.value);
                },
                .switch_stmt => |switch_stmt| try self.noteProcLocal(switch_stmt.cond),
                .switch_initialized_payload => |switch_stmt| {
                    try self.noteProcLocal(switch_stmt.cond);
                    try self.noteProcLocal(switch_stmt.payload);
                },
                .str_match => |str_match_stmt| {
                    const str_match = self.store.stmtRow(str_match_stmt.data);
                    try self.noteProcLocal(str_match_stmt.source);
                    const steps = self.store.getStrMatchSteps(str_match.steps);
                    for (0..GuardedList.borrowLen(steps)) |step_index| {
                        const step = GuardedList.at(steps, step_index);
                        switch (step.capture) {
                            .discard => {},
                            .view => |local| try self.noteProcLocal(local),
                        }
                    }
                },
                .str_match_set => |str_match_set| {
                    try self.noteProcLocal(str_match_set.source);
                    const arms = self.store.getStrMatchArms(str_match_set.arms);
                    for (0..GuardedList.borrowLen(arms)) |arm_index| {
                        const arm = GuardedList.at(arms, arm_index);
                        const steps = self.store.getStrMatchSteps(arm.steps);
                        for (0..GuardedList.borrowLen(steps)) |step_index| {
                            const step = GuardedList.at(steps, step_index);
                            switch (step.capture) {
                                .discard => {},
                                .view => |local| try self.noteProcLocal(local),
                            }
                        }
                    }
                },
                .join => |join_stmt| {
                    if (!first_visit) {
                        // A continuation shared with an enclosing region
                        // reaches this join from both. The join's body nests
                        // under the innermost of them, which keeps it inside
                        // every region that reaches its statement.
                        const join_region = self.region_of_join.get(join_stmt.id).?;
                        const existing_parent = self.region_parent.items[join_region].get().?;
                        if (self.regionIsAncestor(existing_parent, region)) {
                            self.region_parent.items[join_region] = .some(region);
                            try self.join_statement_regions.put(self.allocator, (@as(u64, join_region) << 32) | existing_parent, {});
                        } else if (self.regionIsAncestor(region, existing_parent)) {
                            try self.join_statement_regions.put(self.allocator, (@as(u64, join_region) << 32) | region, {});
                        } else {
                            // Sibling regions share the continuation: the
                            // join's body nests under both.
                            try self.join_statement_regions.put(self.allocator, (@as(u64, join_region) << 32) | region, {});
                            try self.region_extra_parents.append(self.allocator, .{ .region = join_region, .parent = region });
                        }
                        try self.noteProcLocalSpan(join_stmt.params);
                        try stack.append(self.allocator, .{ .stmt = join_stmt.remainder, .region = region });
                        continue;
                    }
                    try self.noteProcLocalSpan(join_stmt.params);
                    try self.join_bodies.put(join_stmt.id, join_stmt.body);
                    const join_region: u32 = @intCast(self.region_parent.items.len);
                    try self.region_parent.append(self.allocator, .some(region));
                    try self.region_of_join.put(join_stmt.id, join_region);
                    try stack.append(self.allocator, .{ .stmt = join_stmt.body, .region = join_region });
                    try stack.append(self.allocator, .{ .stmt = join_stmt.remainder, .region = region });
                    continue;
                },
                .ret => |ret_stmt| {
                    try self.noteProcLocal(ret_stmt.value);
                    try self.noteRestitutedParams();
                },
                .crash => |crash_stmt| if (crash_stmt.msg.localId()) |message| try self.noteProcLocal(message),
                .dyn => |dyn_stmt| {
                    if (dyn_stmt.target) |target| try self.noteProcLocal(target);
                    const op = self.store.stmtRow(dyn_stmt.data);
                    try DynOps.Operands.of(op).each(self.store, self, Certifier.noteProcLocal);
                    if (op == .call_erased) {
                        if (op.call_erased.reuse_source.get()) |reuse_source| {
                            try self.noteProcLocal(reuse_source);
                            try self.erased_call_owner_checks.append(self.allocator, .{
                                .stmt = current,
                                .closure = op.call_erased.closure,
                                .reuse_source = reuse_source,
                            });
                        }
                    }
                },
                .jump => |jump_stmt| {
                    // A jump to a join whose body returns is a restitution
                    // boundary (`applyOutcomeRestitution`): it hands the
                    // restituted parameters back exactly as that return
                    // does, so its region names them.
                    if (self.join_bodies.get(jump_stmt.target)) |target_body| {
                        if (self.store.getCFStmtImmediate(target_body).* == .ret) try self.noteRestitutedParams();
                    }
                },
                .runtime_error, .comptime_exhaustiveness_failed => {},
            }
            // Every other statement's successors stay in its region.
            successors.clearRetainingCapacity();
            try body_clone.appendSuccessorsInOrder(self.store, &successors, current, self.allocator, .{ .switch_edges = .arms_first });
            for (successors.items) |successor| try stack.append(self.allocator, .{ .stmt = successor, .region = region });
        }

        if (capture_take) |stmt| {
            if (capture_reads == null or capture_reads.?.count != 1) {
                self.current_stmt = stmt;
                return self.fail("erased capture take requires exclusive use of the capture pointer", .{});
            }
        }
        try self.indexRegionsAndMentions();
        try self.certifyErasedCallOwnerUses();
    }

    /// Marks the control-flow convergence points that can be reached more
    /// than once. Straight-line statements have exactly one structural
    /// predecessor and cannot participate in a fixpoint or shared-tail
    /// deduplication, so summarizing the whole proc state at each one would
    /// turn large generated initializers into quadratic work.
    fn collectMemoPoints(self: *Certifier, body: LIR.CFStmtId) Allocator.Error!void {
        self.memo_points.clearRetainingCapacity();
        self.memo_predecessors.clearRetainingCapacity();
        self.memo_walked.clearRetainingCapacity();
        self.literal_locals.clearRetainingCapacity();
        const predecessor_counts = &self.memo_predecessors;
        // A parameter is defined at entry, so no literal is its only definition.
        const params = self.store.getLocalSpan(self.store.getProcSpecImmediate(self.current_proc).args);
        for (0..GuardedList.borrowLen(params)) |position| {
            try self.literal_locals.put(self.allocator, GuardedList.at(params, position), .none);
        }

        var stack = std.ArrayList(LIR.CFStmtId).empty;
        defer stack.deinit(self.allocator);
        var successors = std.ArrayList(LIR.CFStmtId).empty;
        defer successors.deinit(self.allocator);

        const MemoWalk = struct {
            fn add(
                counts: *collections.DenseMap(LIR.CFStmtId, u8),
                work: *std.ArrayList(LIR.CFStmtId),
                allocator: Allocator,
                successor: LIR.CFStmtId,
            ) Allocator.Error!void {
                const count = try counts.getOrPutValue(successor, 0);
                if (count.value_ptr.* < 2) count.value_ptr.* += 1;
                try work.append(allocator, successor);
            }
        };

        // The procedure entry is a structural predecessor. A back edge to
        // the entry therefore makes it a memo point like any other cycle.
        try predecessor_counts.put(body, 1);
        try stack.append(self.allocator, body);

        while (stack.pop()) |current| {
            if ((try self.memo_walked.getOrPut(current)).found_existing) continue;

            const current_stmt = self.store.getCFStmtImmediate(current).*;
            if (body_clone.writtenLocal(current_stmt)) |target| {
                const literal = try self.literal_locals.getOrPut(self.allocator, target);
                // A second definition, or any other kind, leaves no fact.
                // `OptionalU32` cannot hold `maxInt(u32)`, so that literal
                // leaves none either.
                const only_literal: ?u32 = if (!literal.found_existing and current_stmt == .assign_literal and current_stmt.assign_literal.value == .i64_literal)
                    std.math.cast(u32, current_stmt.assign_literal.value.i64_literal.value)
                else
                    null;
                literal.value_ptr.* = if (only_literal) |value| (if (value < std.math.maxInt(u32)) .some(value) else .none) else .none;
            }

            switch (current_stmt) {
                .jump => |jump| {
                    if (self.join_bodies.get(jump.target)) |target_body| {
                        try MemoWalk.add(predecessor_counts, &stack, self.allocator, target_body);
                    }
                },
                // A join body is a separately scheduled control-flow root;
                // jumps contribute its remaining predecessors.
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
                .ret,
                .crash,
                .dyn,
                => {
                    successors.clearRetainingCapacity();
                    try body_clone.appendSuccessorsInOrder(self.store, &successors, current, self.allocator, .{ .switch_edges = .arms_first });
                    for (successors.items) |successor| try MemoWalk.add(predecessor_counts, &stack, self.allocator, successor);
                },
            }
        }

        var counts = predecessor_counts.iterator();
        while (counts.next()) |entry| {
            if (entry.value_ptr.* > 1) try self.memo_points.put(entry.key_ptr.*, {});
        }
    }

    fn noteExposedReadLocal(
        self: *const Certifier,
        reads: *std.ArrayList(u32),
        local: LIR.LocalId,
    ) Allocator.Error!void {
        if (!self.isRc(local)) return;
        const dense = self.denseOf(local) orelse return;
        try reads.append(self.allocator, dense);
    }

    const ExposedReads = struct {
        certifier: *const Certifier,
        reads: *std.ArrayList(u32),

        fn note(self: *ExposedReads, local: LIR.LocalId) Allocator.Error!void {
            try self.certifier.noteExposedReadLocal(self.reads, local);
        }
    };

    const ReadBeforeRebindNode = struct {
        stmt: LIR.CFStmtId,
        /// The node's read dense positions in `ReadBeforeRebindGraph.read_bits`.
        read_start: u32 = 0,
        read_len: u32 = 0,
        successor_start: usize,
        successor_len: usize,
        def: ?LIR.LocalId,
    };

    const ReadBeforeRebindGraph = struct {
        allocator: Allocator,
        nodes: std.ArrayList(ReadBeforeRebindNode),
        successors: std.ArrayList(LIR.CFStmtId),
        read_bits: std.ArrayList(u32),
        indices: collections.DenseMap(LIR.CFStmtId, usize),

        fn init(allocator: Allocator) ReadBeforeRebindGraph {
            return .{
                .allocator = allocator,
                .nodes = .empty,
                .successors = .empty,
                .read_bits = .empty,
                .indices = collections.DenseMap(LIR.CFStmtId, usize).init(allocator),
            };
        }
    };

    fn ensureReadBeforeRebindNode(
        graph: *ReadBeforeRebindGraph,
        work: *std.ArrayList(LIR.CFStmtId),
        stmt: LIR.CFStmtId,
    ) Allocator.Error!void {
        if (graph.indices.contains(stmt)) return;

        const index = graph.nodes.items.len;
        try graph.indices.put(stmt, index);
        errdefer _ = graph.indices.remove(stmt);

        try graph.nodes.append(graph.allocator, .{
            .stmt = stmt,
            .successor_start = 0,
            .successor_len = 0,
            .def = null,
        });

        try work.append(graph.allocator, stmt);
    }

    fn appendReadBeforeRebindSuccessor(
        graph: *ReadBeforeRebindGraph,
        work: *std.ArrayList(LIR.CFStmtId),
        node_index: usize,
        successor: LIR.CFStmtId,
    ) Allocator.Error!void {
        const successor_index = graph.successors.items.len;
        if (graph.nodes.items[node_index].successor_len == 0) {
            graph.nodes.items[node_index].successor_start = successor_index;
        }
        try graph.successors.append(graph.allocator, successor);
        graph.nodes.items[node_index].successor_len += 1;
        try ensureReadBeforeRebindNode(graph, work, successor);
    }

    fn setReadBeforeRebindDef(
        self: *const Certifier,
        graph: *ReadBeforeRebindGraph,
        node_index: usize,
        local: LIR.LocalId,
    ) void {
        if (self.isRc(local)) graph.nodes.items[node_index].def = local;
    }

    /// Read-before-rebind row of a join body: every refcounted proc local
    /// some path from `start` reads before rebinding it. One solve over the
    /// whole proc graph caches every join body's row; rows share structure
    /// across the loop nest (see `arc_liveness`).
    fn computeReadsBeforeRebind(self: *Certifier, start: LIR.CFStmtId) Allocator.Error!*const arc_liveness.Row {
        if (self.reads_before_rebind_cache.getPtr(start)) |cached| {
            return cached;
        }
        errdefer self.clearReadsBeforeRebindCache();

        var graph_arena = base.SingleThreadArena.init(self.allocator);
        defer graph_arena.deinit();
        const graph_allocator = graph_arena.allocator();

        var graph = ReadBeforeRebindGraph.init(graph_allocator);
        var work = std.ArrayList(LIR.CFStmtId).empty;
        var cache_roots = std.ArrayList(LIR.CFStmtId).empty;

        try ensureReadBeforeRebindNode(&graph, &work, self.current_proc_body);

        var node_reads = std.ArrayList(u32).empty;
        defer node_reads.deinit(self.allocator);
        var successors = std.ArrayList(LIR.CFStmtId).empty;
        defer successors.deinit(self.allocator);
        while (work.pop()) |stmt| {
            const node_index = graph.indices.get(stmt) orelse unreachable; // ensureReadBeforeRebindNode indexes every stmt before queueing it
            node_reads.clearRetainingCapacity();

            // String-match captures are branch-local definitions. The graph
            // tracks one def per statement, not per edge, so they are not
            // marked as unconditional defs; that would hide reads on the miss
            // path. Over-reporting relevance is safe.
            const current = self.store.getCFStmtImmediate(stmt);
            var exposed: ExposedReads = .{ .certifier = self, .reads = &node_reads };
            try body_clone.tryForEachStmtRead(self.store, current.*, &exposed, ExposedReads.note);
            if (current.* == .ret) {
                for (self.param_records.records.items) |record| try exposed.note(record.local);
                const params = self.store.getLocalSpan(self.store.getProcSpecImmediate(self.current_proc).args);
                const restituted = self.restitutableParams();
                for (0..GuardedList.borrowLen(params)) |position| {
                    const bit = arc_sig.paramBit(position) orelse break;
                    if ((restituted & bit) != 0) try exposed.note(GuardedList.at(params, position));
                }
            }
            if (body_clone.definedTarget(current.*)) |target| self.setReadBeforeRebindDef(&graph, node_index, target);
            switch (current.*) {
                .join => |join| {
                    try ensureReadBeforeRebindNode(&graph, &work, join.body);
                    try cache_roots.append(graph_allocator, join.body);
                    try appendReadBeforeRebindSuccessor(&graph, &work, node_index, join.remainder);
                },
                .jump => |jump| {
                    if (self.join_bodies.get(jump.target)) |target_body| {
                        try appendReadBeforeRebindSuccessor(&graph, &work, node_index, target_body);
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
                .dyn,
                => {
                    successors.clearRetainingCapacity();
                    try body_clone.appendSuccessors(self.store, &successors, stmt, self.allocator);
                    for (successors.items) |successor| try appendReadBeforeRebindSuccessor(&graph, &work, node_index, successor);
                },
            }
            graph.nodes.items[node_index].read_start = @intCast(graph.read_bits.items.len);
            graph.nodes.items[node_index].read_len = @intCast(node_reads.items.len);
            try graph.read_bits.appendSlice(graph_allocator, node_reads.items);
        }

        const node_count = graph.nodes.items.len;
        const succ_starts = try graph_allocator.alloc(u32, node_count + 1);
        const succs = try graph_allocator.alloc(u32, graph.successors.items.len);
        const read_starts = try graph_allocator.alloc(u32, node_count + 1);
        const def_starts = try graph_allocator.alloc(u32, node_count + 1);
        var reads = std.ArrayList(u32).empty;
        var defs = std.ArrayList(u32).empty;
        succ_starts[0] = 0;
        read_starts[0] = 0;
        def_starts[0] = 0;
        var succ_cursor: u32 = 0;
        for (graph.nodes.items, 0..) |node, node_index| {
            for (graph.successors.items[node.successor_start..][0..node.successor_len]) |successor| {
                const successor_node = graph.indices.get(successor) orelse unreachable; // appendReadBeforeRebindSuccessor indexes every successor it records
                succs[succ_cursor] = @intCast(successor_node);
                succ_cursor += 1;
            }
            succ_starts[node_index + 1] = succ_cursor;
            try reads.appendSlice(graph_allocator, graph.read_bits.items[node.read_start..][0..node.read_len]);
            read_starts[node_index + 1] = @intCast(reads.items.len);
            if (node.def) |local| {
                if (self.denseOf(local)) |dense| try defs.append(graph_allocator, dense);
            }
            def_starts[node_index + 1] = @intCast(defs.items.len);
        }
        const preds = try collections.csr.transpose(graph_allocator, succ_starts, succs);

        // Numbering components in forward order makes every inter-component
        // predecessor settle before a queued successor join is walked.
        const components = try collections.scc.compute(graph_allocator, succ_starts, succs, preds.starts, preds.targets);
        var joins = self.join_bodies.iterator();
        while (joins.next()) |join| {
            const node = graph.indices.get(join.value_ptr.*) orelse
                base.invariant("ARC borrow certifier invariant violated: join {d} body is missing from the read-before-rebind graph", .{@backingInt(join.key_ptr.*)});
            try self.join_components.put(join.key_ptr.*, components.component_of[node]);
        }

        const liveness_graph = arc_liveness.Graph{
            .succ_starts = succ_starts,
            .succs = succs,
            .pred_starts = preds.starts,
            .preds = preds.targets,
            .read_starts = read_starts,
            .reads = reads.items,
            .def_starts = def_starts,
            .defs = defs.items,
            .bit_len = self.proc_locals.items.len,
        };
        const rows = try arc_liveness.solve(self.liveness_arena.allocator(), self.allocator, &liveness_graph);

        for (cache_roots.items) |root| {
            if (self.reads_before_rebind_cache.contains(root)) continue;
            const node_index = graph.indices.get(root) orelse unreachable; // every cache root was indexed by ensureReadBeforeRebindNode before being recorded
            try self.reads_before_rebind_cache.put(root, rows[node_index]);
        }

        const cached = self.reads_before_rebind_cache.getPtr(start) orelse {
            base.invariant("ARC borrow certifier invariant violated: read-before-rebind cache missing stmt {d}", .{@backingInt(start)});
        };
        return cached;
    }

    /// Ascending dense positions of a join's maybe-uninitialized params.
    fn computeJoinMaybeUninitialized(
        self: *Certifier,
        params_span: LIR.LocalSpan,
    ) Allocator.Error![]const u32 {
        var maybe_uninitialized = std.ArrayList(u32).empty;
        errdefer maybe_uninitialized.deinit(self.allocator);
        const params = self.store.getLocalSpan(params_span);
        for (0..GuardedList.borrowLen(params)) |index| {
            if (self.denseOf(GuardedList.at(params, index))) |dense| try appendUniqueU32(&maybe_uninitialized, self.allocator, dense);
        }
        std.mem.sort(u32, maybe_uninitialized.items, {}, std.sort.asc(u32));
        return maybe_uninitialized.toOwnedSlice(self.allocator);
    }

    /// Adds every local carrier needed to restore one dependency to the
    /// summary domain. The direct value is preferred because its own sparse
    /// provenance preserves the exact liveness alternatives; unnamed
    /// intermediates and transparent borrows are reduced to the live anchors
    /// that can actually cross the join.
    fn markSummaryDependencyRelevant(
        self: *Certifier,
        state: *const State,
        dependency: ValueId,
    ) Allocator.Error!void {
        if (!self.isTransparentBorrow(state, dependency)) {
            if (self.repr_scratch.get(dependency)) |carrier| {
                try self.addSummaryDomain(state, carrier);
                return;
            }
        }

        if (!try self.collectBorrowSummaryAnchorValues(state, dependency, &self.provenance_value_scratch)) return;
        for (self.provenance_value_scratch.items) |anchor| {
            const carrier = self.repr_scratch.get(anchor) orelse continue;
            try self.addSummaryDomain(state, carrier);
        }
    }

    /// A borrow the join's body never reads, with no ownership of its own and
    /// no container above it. Its liveness is exactly its lenders' liveness and
    /// nothing can be claimed through it, so a summary loses nothing by naming
    /// its anchors in place of it.
    fn isTransparentBorrow(self: *Certifier, state: *const State, value: ValueId) bool {
        if (self.carrier_scratch.contains(value)) return false;
        const info = self.values.items[value];
        return info.lenders.len != 0 and
            !info.always_live and
            info.payload_source == no_value and
            self.holdsNoOwnership(state, value);
    }

    /// Whether `value` holds no unit, claim, presence condition, or holder.
    fn holdsNoOwnership(_: *const Certifier, state: *const State, value: ValueId) bool {
        return state.balanceOf(value) == 0 and
            state.claimsOf(value).isEmpty() and
            state.conditionalConditionOf(value) == null and
            state.holderOf(value) == no_value;
    }

    /// Whether a link of `value`'s payload chain stores anything a local must
    /// name across a join.
    fn payloadChainStoresOwnership(self: *const Certifier, state: *const State, value: ValueId) bool {
        var link = self.values.items[value].payload_source;
        while (link != no_value) : (link = self.values.items[link].payload_source) {
            if (!self.holdsNoOwnership(state, link)) return true;
        }
        return false;
    }

    fn addSummaryDomain(self: *Certifier, state: *const State, dense: u32) Allocator.Error!void {
        const slot = try self.domain_scratch.getOrPut(dense);
        if (slot.found_existing) return;
        try self.domain_list_scratch.append(self.allocator, dense);
        try self.provenance_relevant_work.append(self.allocator, dense);
        const value = state.valueAtDense(dense);
        if (value != no_value) try self.domain_values_scratch.put(value, {});
    }

    /// Whether `value` is a summarized value or reaches one through its
    /// lenders, holder, or payload source.
    fn valueReachesSummaryDomain(self: *Certifier, state: *const State, value: ValueId) Allocator.Error!bool {
        self.value_reach_seen.clearRetainingCapacity();
        self.value_reach_stack.clearRetainingCapacity();
        try self.value_reach_stack.append(self.allocator, value);
        while (self.value_reach_stack.pop()) |current| {
            if (current == no_value) continue;
            const seen = try self.value_reach_seen.getOrPut(current);
            if (seen.found_existing) continue;
            if (self.domain_values_scratch.contains(current)) return true;
            const info = self.values.items[current];
            try self.value_reach_stack.appendSlice(self.allocator, info.lenders);
            try self.value_reach_stack.append(self.allocator, info.payload_source);
            try self.value_reach_stack.append(self.allocator, state.holderOf(current));
        }
        return false;
    }

    /// Builds the jump-state summary over the join's summary domain,
    /// extending it through the lender anchors of summarized borrows, and
    /// verifies every outstanding ownership unit is carried into the join.
    ///
    /// The domain is every relevant local the state binds or holds a
    /// conditional-cell fact for, plus the join's relevant declared cells. At
    /// an entry jump (`entry`), a relevant local the join's region never names
    /// is part of the frame instead (see `Arrival`) unless its value is
    /// summarized or reaches a summarized value: such a local joins the
    /// domain, so frame values and summarized values never meet.
    fn summarizeForJoin(
        self: *Certifier,
        state: *State,
        record: *const JoinRecord,
        join_id: LIR.JoinPointId,
        entry: bool,
    ) CertifyError!Summary {
        // Relevant bound locals, and the lowest such local carrying each value.
        self.carrier_scratch.clearRetainingCapacity();
        self.relevant_bound_scratch.clearRetainingCapacity();
        var bound = state.local_value.iterator();
        while (bound.next()) |binding| {
            if (!record.relevant.isSet(binding.index)) continue;
            try self.relevant_bound_scratch.append(self.allocator, binding.index);
            const carrier = try self.carrier_scratch.getOrPut(binding.value);
            if (!carrier.found_existing) carrier.value_ptr.* = binding.index;
        }
        try self.addProvenanceCarriers(state);

        // A relevant join value can be the only carrier of storage selected
        // from an aggregate that is not itself relevant after this edge. Move
        // that stored unit into the join value before quotienting. When the
        // root is independently relevant this remains an ordinary borrow;
        // `tryClaim` declines a read whose exact claim is unavailable or
        // conditionally present. A value whose explicit unit its claims have
        // fully spent holds no unit either; the stored unit it claims
        // replaces the spent one, whose claims settle here.
        for (self.relevant_bound_scratch.items) |dense| {
            const value = state.valueAtDense(dense);
            const spent = try self.claimsSpendUnit(state, value);
            if (state.balanceOf(value) != 0 and !spent) continue;
            if (!self.values.items[value].payload_taken) continue;

            var root = value;
            while (self.values.items[root].payload_source != no_value) {
                root = self.values.items[root].payload_source;
                if (state.balanceOf(root) > 0) break;
            }
            if (self.carrier_scratch.contains(root)) continue;
            if (try self.tryClaim(state, value)) {
                if (spent) {
                    try state.setClaims(value, .{});
                } else {
                    try state.addBalance(value, 1);
                }
            }
        }

        // Settle deferred takes before quotienting: a field-read value driven
        // negative by an aggregate move claims its container's stored unit
        // here, so the claim crosses the join on the container instead of a
        // negative balance failing below.
        try self.settleNegativeClaims(state);
        try self.addUnclaimedSelectionCarriers(state);
        try self.addSpentUnionCarriers(state);

        // Every bound value's lowest carrier names provenance anchors.
        self.repr_scratch.clearRetainingCapacity();
        bound = state.local_value.iterator();
        while (bound.next()) |binding| {
            const carrier = try self.repr_scratch.getOrPut(binding.value);
            if (!carrier.found_existing) carrier.value_ptr.* = binding.index;
        }

        self.domain_scratch.clearRetainingCapacity();
        self.domain_list_scratch.clearRetainingCapacity();
        self.domain_values_scratch.clearRetainingCapacity();
        self.provenance_relevant_work.clearRetainingCapacity();
        for (self.relevant_bound_scratch.items) |dense| try self.addSummaryDomainCandidate(state, record, dense, entry);
        var unresolved = state.maybe_uninitialized_unresolved.iterator();
        while (unresolved.next()) |flag| try self.addSummaryDomainCandidate(state, record, flag.index, entry);
        var released = state.maybe_uninitialized_released.iterator();
        while (released.next()) |flag| try self.addSummaryDomainCandidate(state, record, flag.index, entry);
        for (record.maybe_uninitialized) |dense| try self.addSummaryDomainCandidate(state, record, dense, entry);

        // Extend through every dormant provenance edge, even while the value
        // has positive balance. The edge becomes observable if the join body
        // spends that unit, which is precisely the issue #10935 shape. At an
        // entry, then pull in frame candidates that would share or depend on
        // a summarized value, until neither adds anything.
        while (true) {
            while (self.provenance_relevant_work.pop()) |dense| {
                const value = state.valueAtDense(dense);
                if (value == no_value) continue;
                const info = self.values.items[value];
                if (try self.namesPayloadSource(state, value)) {
                    try self.markSummaryDependencyRelevant(state, info.payload_source);
                }
                var lenders_live = info.lenders.len != 0;
                for (info.lenders) |lender| {
                    if (!try self.valueIsLive(state, lender)) {
                        lenders_live = false;
                        break;
                    }
                }
                if (lenders_live) {
                    for (info.lenders) |lender| try self.markSummaryDependencyRelevant(state, lender);
                }
                const holder = state.holderOf(value);
                if (holder != no_value and try self.valueIsLive(state, holder)) {
                    try self.markSummaryDependencyRelevant(state, holder);
                }
            }
            if (!entry) break;
            var grew = false;
            for (self.relevant_bound_scratch.items) |dense| {
                if (self.domain_scratch.contains(dense)) continue;
                if (!try self.valueReachesSummaryDomain(state, state.valueAtDense(dense))) continue;
                try self.addSummaryDomain(state, dense);
                grew = true;
            }
            if (!grew) break;
        }

        // Build the restricted summary in ascending position order.
        std.mem.sort(u32, self.domain_list_scratch.items, {}, std.sort.asc(u32));
        self.repr_scratch.clearRetainingCapacity();
        self.summary_scratch.clearRetainingCapacity();
        self.summary_index_scratch.clearRetainingCapacity();

        for (self.domain_list_scratch.items) |dense| {
            const value = state.valueAtDense(dense);
            if (value == no_value) continue;
            const carrier = try self.repr_scratch.getOrPut(value);
            if (!carrier.found_existing) carrier.value_ptr.* = dense;
        }

        for (self.domain_list_scratch.items) |dense| {
            const local = self.proc_locals.items[dense];
            var summary = LocalSummary{ .dense = dense, .class = .unbound, .repr = 0, .balance = 0, .condition = .none, .condition_mask = 0 };
            const condition_unresolved = state.maybeUninitializedIsUnresolved(dense);
            const condition_released = state.maybeUninitializedMayBeReleased(dense);
            const declared_by_target = std.mem.findScalar(u32, record.maybe_uninitialized, dense) != null;
            const value = state.valueAtDense(dense);
            const declared_condition = self.maybe_uninitialized.get(local);
            // A producer-declared maybe-uninitialized cell represents one
            // optional ownership unit. Its declaring target is the
            // authoritative ownership boundary and always canonicalizes
            // the cell. An intermediate continuation canonicalizes only
            // an unresolved intact/absent cell; once the unit is consumed,
            // claimed, or transferred into a holder it summarizes the
            // real post-consumption state instead of manufacturing a unit.
            const value_is_absent = value == no_value or
                (state.balanceOf(value) == 0 and !try self.valueIsLive(state, value));
            const value_is_intact_cell = value != no_value and
                state.balanceOf(value) == 1 and
                state.claimsOf(value).isEmpty() and
                state.holderOf(value) == no_value;
            const canonicalize_conditional = declared_condition != null and
                (declared_by_target or
                    (condition_unresolved and (value_is_absent or value_is_intact_cell)));
            if (canonicalize_conditional) {
                const condition = declared_condition.?;
                if (value != no_value) {
                    if (state.conditionalConditionOf(value)) |actual_condition| {
                        if (!actual_condition.eql(condition)) {
                            return self.fail(
                                "maybe-uninitialized local {d} carried a conflicting presence condition",
                                .{@backingInt(local)},
                            );
                        }
                    }
                }
                summary = .{
                    .dense = dense,
                    .class = .conditional_owned,
                    .repr = self.denseOf(local).?,
                    .balance = 1,
                    .condition = .some(@backingInt(condition.local)),
                    .condition_mask = condition.mask,
                };
            } else if (value != no_value) {
                const repr = self.repr_scratch.get(value) orelse 0;
                const units = state.balanceOf(value);
                const abi_live = self.values.items[value].always_live;
                if (units > 0) {
                    if (state.conditionalConditionOf(value)) |condition| {
                        summary = .{
                            .dense = dense,
                            .class = .conditional_owned,
                            .repr = repr,
                            .balance = @intCast(units),
                            .abi_live = abi_live,
                            .condition = .some(@backingInt(condition.local)),
                            .condition_mask = condition.mask,
                        };
                    } else {
                        summary = .{ .dense = dense, .class = .owned, .repr = repr, .balance = @intCast(units), .abi_live = abi_live, .condition = .none, .condition_mask = 0, .claims = state.claimsOf(value), .repeat_claims = state.repeatClaimsOf(value) };
                    }
                } else if (try self.valueIsLive(state, value)) {
                    summary = .{
                        .dense = dense,
                        .class = .borrowed,
                        .repr = repr,
                        .balance = 0,
                        .abi_live = abi_live,
                        .condition = .none,
                        .condition_mask = 0,
                    };
                } else if (self.isInlineAggregateRepresentation(local) or self.isListRepresentation(local)) {
                    summary = .{
                        .dense = dense,
                        .class = .representation,
                        .repr = repr,
                        .balance = 0,
                        .abi_live = abi_live,
                        .condition = .none,
                        .condition_mask = 0,
                    };
                }
                summary.abi_live = self.values.items[value].always_live;
                summary.immortal = self.values.items[value].immortal;
                if (summary.class != .unbound and summary.class != .representation) {
                    if (repr == dense) {
                        const made = try self.makeSummaryProvenance(state, value);
                        summary.provenance = made.provenance;
                        if (made.uncarried_live_lender) summary.abi_live = true;
                    } else {
                        const representative = self.summary_scratch.items[self.summary_index_scratch.get(repr).?];
                        summary.provenance = representative.provenance;
                        if (representative.abi_live) summary.abi_live = true;
                    }
                }
            }
            // The target declaration consumes the incoming scope marker and
            // establishes one canonical conditional entry state. Retaining
            // the per-edge marker here would split that one declared state
            // back into every runtime presence subset.
            summary.maybe_uninitialized_unresolved = condition_unresolved and !declared_by_target;
            summary.maybe_uninitialized_released = condition_released and !declared_by_target;
            if (summary.class != .unbound) {
                if (state.knownVariant(value)) |known| summary.known_variant = .some(known);
                summary.decided_outcome = state.decidedOutcome(value);
            }
            try self.summary_index_scratch.put(dense, @intCast(self.summary_scratch.items.len));
            try self.summary_scratch.append(self.allocator, summary);
        }

        // Every outstanding ownership unit must be carried into the join by
        // a summarized local or, at an entry, a frame local; anything else
        // can never be released again. A fully dismantled value is exempt:
        // its unit is already spent by its claims and owes no further
        // release. An immortal value is exempt too: no runtime count ever
        // observes its units, as the leak check also holds.
        var outstanding = state.balance.iterator();
        while (outstanding.next()) |outstanding_entry| {
            const value_index = outstanding_entry.index;
            const units = outstanding_entry.value;
            ownership_entries_certified += 1;
            if (try self.claimsSpendUnit(state, @intCast(value_index))) continue;
            if (units > 0 and self.values.items[value_index].immortal) continue;
            const origin = self.values.items[value_index].origin;
            if (units < 0) {
                return self.fail(
                    "negative ownership balance for value originating at local {d} at jump to join {d}",
                    .{ @backingInt(origin), @backingInt(join_id) },
                );
            }
            if (!self.repr_scratch.contains(@intCast(value_index)) and !self.carrier_scratch.contains(@intCast(value_index))) {
                self.diag.context_proc = self.current_proc;
                self.diag.context_local = origin;
                return self.fail(
                    "ownership unit of value originating at local {d} not carried into join {d}",
                    .{ @backingInt(origin), @backingInt(join_id) },
                );
            }
        }

        return .{
            .locals = self.summary_scratch.items,
            .variant_discriminants = try self.collectSummaryVariantDiscriminants(state),
        };
    }

    /// A relevant value selected from a container borrows that container's
    /// storage, and a later take of the selection claims the container's unit
    /// through the whole payload chain. When that chain reaches a container a
    /// relevant local carries, an intermediate container on the way whose only
    /// carrier is a local the join's body never reads is still part of the
    /// relevant state: dropping its carrier would cut the chain, so the
    /// selection could no longer reach the unit that pays for it. Each such
    /// carrier joins the relevant bound positions for this summary. A chain
    /// that reaches no carried container gains no carriers when the selection
    /// holds no unit of its own: it claims the stored unit before quotienting
    /// instead. A selection that holds its own unit (retained after a take)
    /// cannot absorb a stored unit, so when its chain stores one every carrier
    /// on the chain joins the relevant bound positions too; otherwise the
    /// stored unit would cross the join with no local naming it. A chain of
    /// plain borrows stores nothing and gains no carriers. At an entry jump
    /// such a carrier lands in the frame or the summary domain by the same
    /// region rule as every other relevant position.
    fn addProvenanceCarriers(self: *Certifier, state: *const State) Allocator.Error!void {
        self.provenance_carrier_scratch.clearRetainingCapacity();
        self.repr_scratch.clearRetainingCapacity();
        var bound = state.local_value.iterator();
        while (bound.next()) |binding| {
            const carrier = try self.repr_scratch.getOrPut(binding.value);
            if (!carrier.found_existing) carrier.value_ptr.* = binding.index;
        }
        const relevant_len = self.relevant_bound_scratch.items.len;
        var index: usize = 0;
        while (index < self.relevant_bound_scratch.items.len) : (index += 1) {
            const value = state.valueAtDense(self.relevant_bound_scratch.items[index]);
            const reaches_carried = reach: {
                var link = self.values.items[value].payload_source;
                while (link != no_value) : (link = self.values.items[link].payload_source) {
                    if (self.carrier_scratch.contains(link)) break :reach true;
                }
                break :reach false;
            };
            const holds_unit = state.balanceOf(value) != 0 and !try self.claimsSpendUnit(state, value);
            // A borrow has no authority to take the stored unit. Preserve
            // its lender before any competing stamped read settles at this
            // quotient; otherwise the surviving borrow loses its anchor.
            if (!reaches_carried and !((holds_unit or !self.values.items[value].payload_taken) and self.payloadChainStoresOwnership(state, value))) continue;
            var link = self.values.items[value].payload_source;
            while (link != no_value and !self.carrier_scratch.contains(link)) : (link = self.values.items[link].payload_source) {
                const carrier = self.repr_scratch.get(link) orelse continue;
                try self.provenance_carrier_scratch.put(carrier, {});
                try self.relevant_bound_scratch.append(self.allocator, carrier);
                try self.carrier_scratch.put(link, carrier);
            }
        }
        if (self.relevant_bound_scratch.items.len != relevant_len) {
            std.mem.sort(u32, self.relevant_bound_scratch.items, {}, std.sort.asc(u32));
        }
    }

    /// A relevant selection that holds no unit and reaches no carried
    /// container claims its stored unit before quotienting. When a sibling's
    /// take already claimed part of that unit, as when a record's `name` is
    /// released on one branch and its `value` is read after the join, the
    /// claim is unavailable and the rest of the unit stays with the container,
    /// which the selection's later reads still need. Every carrier on the
    /// selection's chain then joins the relevant bound positions, exactly as
    /// for a selection that holds a unit of its own.
    fn addUnclaimedSelectionCarriers(self: *Certifier, state: *const State) Allocator.Error!void {
        const relevant_len = self.relevant_bound_scratch.items.len;
        for (0..relevant_len) |index| {
            const value = state.valueAtDense(self.relevant_bound_scratch.items[index]);
            if (value == no_value or self.values.items[value].payload_source == no_value) continue;
            if (!self.holdsNoOwnership(state, value)) continue;
            if (!self.payloadChainStoresOwnership(state, value)) continue;
            var reaches_carried = false;
            var probe = self.values.items[value].payload_source;
            while (probe != no_value) : (probe = self.values.items[probe].payload_source) {
                if (self.carrier_scratch.contains(probe)) {
                    reaches_carried = true;
                    break;
                }
            }
            if (reaches_carried) continue;
            var link = self.values.items[value].payload_source;
            while (link != no_value and !self.carrier_scratch.contains(link)) : (link = self.values.items[link].payload_source) {
                const carrier = self.repr_scratch.get(link) orelse continue;
                try self.provenance_carrier_scratch.put(carrier, {});
                try self.relevant_bound_scratch.append(self.allocator, carrier);
                try self.carrier_scratch.put(link, carrier);
            }
        }
        if (self.relevant_bound_scratch.items.len != relevant_len) {
            std.mem.sort(u32, self.relevant_bound_scratch.items, {}, std.sort.asc(u32));
        }
    }

    /// A relevant tag union whose unit went to its payload is read again
    /// through its own bytes, which hold what the payload does. The local that
    /// carries the payload then joins the relevant bound positions, though the
    /// join's body names only the union.
    fn addSpentUnionCarriers(self: *Certifier, state: *const State) Allocator.Error!void {
        const relevant_len = self.relevant_bound_scratch.items.len;
        var bound = state.local_value.iterator();
        while (bound.next()) |binding| {
            const value = binding.value;
            const info = self.values.items[value];
            if (info.payload_projection.kind != .tag_payload_struct or info.payload_source == no_value) continue;
            if (!self.carrier_scratch.contains(info.payload_source) or self.carrier_scratch.contains(value)) continue;
            if (!try self.namesPayloadSource(state, value) or state.balanceOf(value) == 0) continue;
            try self.provenance_carrier_scratch.put(binding.index, {});
            try self.relevant_bound_scratch.append(self.allocator, binding.index);
            try self.carrier_scratch.put(value, binding.index);
        }
        if (self.relevant_bound_scratch.items.len != relevant_len) {
            std.mem.sort(u32, self.relevant_bound_scratch.items, {}, std.sort.asc(u32));
        }
    }

    /// Adds a relevant position to the summary domain. At an entry, a local
    /// the join's region never names stays in the frame.
    fn addSummaryDomainCandidate(self: *Certifier, state: *const State, record: *const JoinRecord, dense: u32, entry: bool) Allocator.Error!void {
        if (!record.relevant.isSet(dense) and !self.provenance_carrier_scratch.contains(dense)) return;
        if (entry and !self.regionMentions(record.region, dense)) return;
        try self.addSummaryDomain(state, dense);
    }

    fn noteProcLocal(self: *Certifier, local: LIR.LocalId) Allocator.Error!void {
        if (!self.isRc(local)) return;
        const index = @backingInt(local);
        if (index >= self.local_dense.items.len) return;
        const dense = self.local_dense.items[index].get() orelse added: {
            const added: u32 = @intCast(self.proc_locals.items.len);
            self.local_dense.items[index] = .some(added);
            try self.proc_locals.append(self.allocator, local);
            break :added added;
        };
        try self.mention_sites.append(self.allocator, .{ .dense = dense, .region = self.collect_region });
    }

    /// Numbers the region tree in preorder and indexes, per dense local, the
    /// regions that name it.
    fn indexRegionsAndMentions(self: *Certifier) Allocator.Error!void {
        const region_count = self.region_parent.items.len;
        try self.region_enter.resize(self.allocator, region_count);
        try self.region_exit.resize(self.allocator, region_count);
        const child_starts = try self.allocator.alloc(u32, region_count + 1);
        defer self.allocator.free(child_starts);
        @memset(child_starts, 0);
        for (self.region_parent.items[1..]) |parent| child_starts[parent.get().? + 1] += 1;
        for (1..region_count + 1) |slot| child_starts[slot] += child_starts[slot - 1];
        const children = try self.allocator.alloc(u32, region_count -| 1);
        defer self.allocator.free(children);
        const fill = try self.allocator.dupe(u32, child_starts[0..region_count]);
        defer self.allocator.free(fill);
        for (self.region_parent.items[1..], 1..) |maybe_parent, slot| {
            const parent = maybe_parent.get().?;
            children[fill[parent]] = @intCast(slot);
            fill[parent] += 1;
        }
        const Frame = struct { slot: u32, next_child: u32 };
        var frames = std.ArrayList(Frame).empty;
        defer frames.deinit(self.allocator);
        var counter: u32 = 0;
        self.region_enter.items[0] = counter;
        counter += 1;
        try frames.append(self.allocator, .{ .slot = 0, .next_child = child_starts[0] });
        while (frames.items.len != 0) {
            const frame = &frames.items[frames.items.len - 1];
            if (frame.next_child < child_starts[frame.slot + 1]) {
                const child = children[frame.next_child];
                frame.next_child += 1;
                self.region_enter.items[child] = counter;
                counter += 1;
                try frames.append(self.allocator, .{ .slot = child, .next_child = child_starts[child] });
                continue;
            }
            self.region_exit.items[frame.slot] = counter - 1;
            _ = frames.pop();
        }

        // A region with extra parents nests under each of them, so what its
        // subtree names, those parents name too. Carried to a fixpoint, since
        // an extra parent can itself sit inside another shared region.
        if (self.region_extra_parents.items.len != 0) {
            var known = std.AutoHashMapUnmanaged(u64, void).empty;
            defer known.deinit(self.allocator);
            for (self.mention_sites.items) |site| try known.put(self.allocator, (@as(u64, site.dense) << 32) | site.region, {});
            var grew = true;
            while (grew) {
                grew = false;
                for (self.region_extra_parents.items) |edge| {
                    const enter = self.region_enter.items[edge.region];
                    const exit = self.region_exit.items[edge.region];
                    var site_index: usize = 0;
                    while (site_index < self.mention_sites.items.len) : (site_index += 1) {
                        const site = self.mention_sites.items[site_index];
                        const site_enter = self.region_enter.items[site.region];
                        if (site_enter < enter or site_enter > exit) continue;
                        const slot = try known.getOrPut(self.allocator, (@as(u64, site.dense) << 32) | edge.parent);
                        if (slot.found_existing) continue;
                        try self.mention_sites.append(self.allocator, .{ .dense = site.dense, .region = edge.parent });
                        grew = true;
                    }
                }
            }
        }

        const local_count = self.proc_locals.items.len;
        const enters = self.region_enter.items;
        std.mem.sort(MentionSite, self.mention_sites.items, enters, struct {
            fn lessThan(region_enters: []const u32, lhs: MentionSite, rhs: MentionSite) bool {
                if (lhs.dense != rhs.dense) return lhs.dense < rhs.dense;
                return region_enters[lhs.region] < region_enters[rhs.region];
            }
        }.lessThan);
        try self.mention_starts.resize(self.allocator, local_count + 1);
        self.mention_enters.clearRetainingCapacity();
        var site_index: usize = 0;
        for (0..local_count) |dense| {
            self.mention_starts.items[dense] = @intCast(self.mention_enters.items.len);
            while (site_index < self.mention_sites.items.len and self.mention_sites.items[site_index].dense == dense) : (site_index += 1) {
                const enter = enters[self.mention_sites.items[site_index].region];
                const last = self.mention_enters.items.len;
                if (last > self.mention_starts.items[dense] and self.mention_enters.items[last - 1] == enter) continue;
                try self.mention_enters.append(self.allocator, enter);
            }
        }
        self.mention_starts.items[local_count] = @intCast(self.mention_enters.items.len);

        if (self.region_extra_parents.items.len != 0 and self.scalar_write_sites.items.len != 0) {
            var known = std.AutoHashMapUnmanaged(u64, void).empty;
            defer known.deinit(self.allocator);
            for (self.scalar_write_sites.items) |site| try known.put(self.allocator, (@as(u64, site.local) << 32) | site.region, {});
            var grew = true;
            while (grew) {
                grew = false;
                for (self.region_extra_parents.items) |edge| {
                    if (edge.parent == 0) continue;
                    const enter = self.region_enter.items[edge.region];
                    const exit = self.region_exit.items[edge.region];
                    var write_index: usize = 0;
                    while (write_index < self.scalar_write_sites.items.len) : (write_index += 1) {
                        const site = self.scalar_write_sites.items[write_index];
                        const site_enter = self.region_enter.items[site.region];
                        if (site_enter < enter or site_enter > exit) continue;
                        const slot = try known.getOrPut(self.allocator, (@as(u64, site.local) << 32) | edge.parent);
                        if (slot.found_existing) continue;
                        try self.scalar_write_sites.append(self.allocator, .{ .local = site.local, .region = edge.parent });
                        grew = true;
                    }
                }
            }
        }
        self.scalar_write_enters.clearRetainingCapacity();
        for (self.scalar_write_sites.items) |site| {
            try self.scalar_write_enters.append(self.allocator, .{ .local = site.local, .enter = enters[site.region] });
        }
        std.mem.sort(ScalarWriteEnter, self.scalar_write_enters.items, {}, struct {
            fn lessThan(_: void, lhs: ScalarWriteEnter, rhs: ScalarWriteEnter) bool {
                if (lhs.local != rhs.local) return lhs.local < rhs.local;
                return lhs.enter < rhs.enter;
            }
        }.lessThan);
        var unique_writes: usize = 0;
        for (self.scalar_write_enters.items) |item| {
            if (unique_writes != 0) {
                const prev = self.scalar_write_enters.items[unique_writes - 1];
                if (prev.local == item.local and prev.enter == item.enter) continue;
            }
            self.scalar_write_enters.items[unique_writes] = item;
            unique_writes += 1;
        }
        self.scalar_write_enters.shrinkRetainingCapacity(unique_writes);
    }

    /// Whether region `slot` (or a region inside it) writes non-RC local `local`.
    fn regionWritesScalar(self: *const Certifier, slot: u32, local: LIR.LocalId) bool {
        const target_local = @backingInt(local);
        const enter = self.region_enter.items[slot];
        const exit = self.region_exit.items[slot];
        const items = self.scalar_write_enters.items;
        var low: usize = 0;
        var high: usize = items.len;
        while (low < high) {
            const mid = low + (high - low) / 2;
            const item = items[mid];
            if (item.local < target_local or (item.local == target_local and item.enter < enter)) {
                low = mid + 1;
            } else {
                high = mid;
            }
        }
        return low < items.len and items[low].local == target_local and items[low].enter <= exit;
    }

    /// Whether region `ancestor` is `descendant` or encloses it, by parent
    /// links (usable while regions are still being collected).
    fn regionIsAncestor(self: *const Certifier, ancestor: u32, descendant: u32) bool {
        var next: ?u32 = descendant;
        while (next) |current| : (next = self.region_parent.items[current].get()) {
            if (current == ancestor) return true;
        }
        return false;
    }

    /// Whether a walk of `region` reaches the statement of the join whose
    /// body is `join_region`.
    fn regionHoldsJoinStatement(self: *const Certifier, join_region: u32, region: u32) bool {
        if (self.region_parent.items[join_region].get() == region) return true;
        return self.join_statement_regions.contains((@as(u64, join_region) << 32) | region);
    }

    /// Whether region `inner` lies inside region `outer`, by preorder interval.
    fn regionContains(self: *const Certifier, outer: u32, inner: u32) bool {
        const enter = self.region_enter.items[inner];
        return self.region_enter.items[outer] <= enter and enter <= self.region_exit.items[outer];
    }

    /// Whether region `inner` lies inside region `outer` through tree
    /// nesting or through a region's extra parents.
    fn regionNestedIn(self: *Certifier, outer: u32, inner: u32) Allocator.Error!bool {
        if (self.regionContains(outer, inner)) return true;
        if (self.region_extra_parents.items.len == 0) return false;
        self.region_nest_stack.clearRetainingCapacity();
        try self.region_nest_stack.append(self.allocator, inner);
        while (self.region_nest_stack.pop()) |current| {
            for (self.region_extra_parents.items) |edge| {
                if (!self.regionContains(edge.region, current)) continue;
                if (self.regionContains(outer, edge.parent)) return true;
                try self.region_nest_stack.append(self.allocator, edge.parent);
            }
        }
        return false;
    }

    /// Whether region `slot` (or a region inside it) names dense local `dense`.
    fn regionMentions(self: *const Certifier, slot: u32, dense: u32) bool {
        const enter = self.region_enter.items[slot];
        const exit = self.region_exit.items[slot];
        const mentions = self.mention_enters.items[self.mention_starts.items[dense]..self.mention_starts.items[dense + 1]];
        var low: usize = 0;
        var high: usize = mentions.len;
        while (low < high) {
            const mid = low + (high - low) / 2;
            if (mentions[mid] < enter) low = mid + 1 else high = mid;
        }
        return low < mentions.len and mentions[low] <= exit;
    }

    /// Whether every statement naming dense local `dense` lies in region
    /// `slot`: such a local is dead wherever control leaves the region.
    fn regionOwnsLocal(self: *const Certifier, slot: u32, dense: u32) bool {
        const mentions = self.mention_enters.items[self.mention_starts.items[dense]..self.mention_starts.items[dense + 1]];
        if (mentions.len == 0) return false;
        return mentions[0] >= self.region_enter.items[slot] and mentions[mentions.len - 1] <= self.region_exit.items[slot];
    }

    /// The parameters some outcome of the current procedure restitutes. A
    /// return hands each back to the caller, so it reads them: their units
    /// stay live up to it even when nothing else names them. Every outcome's
    /// parameters count, since which outcome a return takes is not known
    /// where reads are collected.
    fn restitutableParams(self: *const Certifier) arc_sig.ParamMask {
        var restituted: arc_sig.ParamMask = 0;
        for (arc_sig.returnedOutcomes(self.sigs.outcomesOf(self.current_sig))) |outcome| restituted |= outcome.restituted_params;
        return restituted;
    }

    fn noteRestitutedParams(self: *Certifier) Allocator.Error!void {
        for (self.param_records.records.items) |record| try self.noteProcLocal(record.local);
        const params = self.store.getLocalSpan(self.store.getProcSpecImmediate(self.current_proc).args);
        const restituted = self.restitutableParams();
        for (0..GuardedList.borrowLen(params)) |position| {
            const bit = arc_sig.paramBit(position) orelse break;
            if ((restituted & bit) != 0) try self.noteProcLocal(GuardedList.at(params, position));
        }
    }

    fn noteProcLocalSpan(self: *Certifier, span: LIR.LocalSpan) Allocator.Error!void {
        const locals = self.store.getLocalSpan(span);
        for (0..GuardedList.borrowLen(locals)) |index| {
            const local = GuardedList.at(locals, index);
            try self.noteProcLocal(local);
        }
    }

    fn certifyProc(
        self: *Certifier,
        proc_id: LIR.LirProcSpecId,
        proc: LIR.LirProcSpec,
        body: LIR.CFStmtId,
    ) CertifyError!void {
        self.current_proc = proc_id;
        self.current_sig = self.sigs.get(proc_id);
        self.current_proc_body = body;
        _ = self.state_arena.reset(.retain_capacity);
        self.returned_locals.clearRetainingCapacity();
        self.values.clearRetainingCapacity();
        self.provenance_interner.clearRetainingCapacity();
        _ = self.lender_arena.reset(.retain_capacity);
        self.clearRecords();
        self.memo.clearRetainingCapacity();
        self.join_bodies.clearRetainingCapacity();
        self.seen_outcomes.clearRetainingCapacity();
        self.has_vacant_arm = false;
        self.clearReadsBeforeRebindCache();
        try self.collectProcLocals(proc, body);
        var proc_stmts = std.ArrayList(LIR.CFStmtId).empty;
        defer proc_stmts.deinit(self.allocator);
        try arc_solve.collectProcStatements(self.allocator, self.store, body, &proc_stmts);
        try self.collectInlineViews(proc_stmts.items);
        try self.certifyReadSlotRows(proc, proc_stmts.items);
        const published_rows = self.sigs.outcomesOf(self.current_sig);
        if (published_rows.len != 0) {
            self.current_stmt = body;
            const returns_tag_union = self.layouts.getLayout(proc.ret_layout).tag == .tag_union;
            for (proc_stmts.items) |stmt_id| {
                const stmt = self.store.getCFStmtImmediate(stmt_id);
                if (stmt.* != .ret) continue;
                const returned = stmt.ret.value;
                if (!self.isRc(returned) or (!returns_tag_union and proc.dyn_result.get() != returned)) {
                    return self.fail("outcome-specialized proc did not return an RC-bearing top-level tag union", .{});
                }
                try self.returned_locals.put(returned, {});
            }
            try arc_solve.followReturnedCopies(self.allocator, self.store, proc_stmts.items, &self.returned_locals);
            const params = self.store.getLocalSpan(proc.args);
            var previous: ?u32 = null;
            for (published_rows) |outcome| {
                if (previous != null and outcome.discriminant <= previous.?) {
                    return self.fail("outcome signature rows were not strictly discriminant-sorted", .{});
                }
                previous = outcome.discriminant;
                var bits = outcome.restituted_params;
                while (bits != 0) {
                    const position: usize = @intCast(@ctz(bits));
                    const bit = arc_sig.paramBit(position).?;
                    bits &= ~bit;
                    if (position >= GuardedList.borrowLen(params) or
                        self.current_sig.paramMode(position) != .owned or
                        !self.isRc(GuardedList.at(params, position)))
                    {
                        return self.fail("outcome signature named unavailable owned parameter position {d}", .{position});
                    }
                }
            }
        }
        try self.collectMemoPoints(body);
        self.walks.clearRetainingCapacity();
        try self.walks.append(self.allocator, .{ .join = null, .group = 0, .version = 0 });

        var state = try State.init(self.state_arena.allocator(), self.local_dense.items, self.proc_locals.items.len, &self.last_liveness);
        {
            errdefer state.deinit();
            const proc_args = self.store.getLocalSpan(proc.args);
            for (0..GuardedList.borrowLen(proc_args)) |index| {
                const param = GuardedList.at(proc_args, index);
                if (!self.isRc(param)) continue;
                switch (self.current_sig.paramMode(index)) {
                    .owned => {
                        const value = try self.bindFresh(&state, param, 1, &.{});
                        // The caller kept the units of the slots this body
                        // never reads.
                        if (self.sigs.paramReadSlots(proc_id, index)) |reads| {
                            const required = try self.requiredClaims(value) orelse
                                return self.fail("read-slot row named parameter position {d}, which is no tracked product", .{index});
                            var kept: ClaimSet = .{};
                            for (0..self.originSlotCount(value)) |slot| {
                                if (!required.contains(@intCast(slot)) or (reads >> @intCast(slot)) & 1 != 0) continue;
                                kept = try kept.withField(self.state_arena.allocator(), @intCast(slot));
                            }
                            try state.setClaims(value, kept);
                        }
                    },
                    .borrowed => {
                        const value = try self.newValue(param, &.{}, true);
                        try state.bindValue(param, value);
                    },
                }
            }
        }

        var work = WorkQueue.init(&self.join_components);
        defer {
            while (work.pop()) |item| {
                switch (item) {
                    .segment => |segment| {
                        var owned_state = segment.state;
                        owned_state.deinit();
                        var owned_scalars = segment.scalars;
                        owned_scalars.deinit(self.allocator);
                    },
                    .join_body, .replay => {},
                }
            }
            work.deinit(self.allocator);
        }

        try work.append(self.allocator, .{ .segment = .{ .cursor = body, .state = state } });
        while (work.pop()) |item| {
            if (self.work_stats) |stats| stats.work_items += 1;
            switch (item) {
                .segment => |segment| try self.runSegment(&work, segment),
                .join_body => |walk| try self.scheduleJoinBody(&work, walk),
                .replay => |replay| try self.runReplay(&work, replay),
            }
        }
        for (arc_sig.returnedOutcomes(published_rows)) |outcome| {
            if (!self.has_vacant_arm and !self.seen_outcomes.contains(outcome.discriminant)) {
                return self.fail("published outcome discriminant {d} was not reached by emitted control flow", .{outcome.discriminant});
            }
        }
    }

    fn scheduleJoinBody(self: *Certifier, work: *WorkQueue, walk: JoinWalk) CertifyError!void {
        const record = self.records.getPtr(walk.join) orelse return;
        const group = &record.groups.items[walk.group];
        // A refinement while this item sat on the stack re-queued the group;
        // the earlier of the two items walks the refined state, the later
        // one is a no-op.
        if (!group.queued) return;
        group.queued = false;
        const version = group.version;
        var body_state = try self.stateFromSummary(group.asSummary());
        errdefer body_state.deinit();
        for (record.maybe_uninitialized) |dense| {
            try body_state.setMaybeUninitializedUnresolved(dense, false);
            try body_state.setMaybeUninitializedReleased(dense, false);
        }
        const walk_index: u32 = @intCast(self.walks.items.len);
        try self.walks.append(self.allocator, .{ .join = walk.join, .group = walk.group, .version = version });
        try work.append(self.allocator, .{ .segment = .{
            .cursor = record.body,
            .state = body_state,
            .origin_join = walk.join,
            .walk = walk_index,
        } });
    }

    /// Certifies a jump taken in `walk_index` with `state`. A jump to the
    /// walk's own join is a back edge, and a jump to a join whose statement
    /// sits in the walk's region is an entry; both are summarized and
    /// absorbed. Any other target encloses the walk's join, so the jump
    /// leaves the region: it is recorded for the enclosing region to replay
    /// against each arrival's frame.
    fn processJump(self: *Certifier, work: *WorkQueue, walk_index: u32, state: *State, target: LIR.JoinPointId) CertifyError!void {
        const walk = self.walks.items[walk_index];
        const walk_region: u32 = if (walk.join) |join| self.region_of_join.get(join).? else 0;
        const record = self.records.getPtr(target) orelse {
            return self.fail("jump to join {d} before its definition", .{@backingInt(target)});
        };
        // A join is visible from its body and from its remainder, at any
        // depth. Only a walk of a region holding the join's statement sees
        // the join's whole entry state, so a jump from deeper inside the
        // remainder, like one from inside the body, leaves the walk's region
        // and is replayed outward until it reaches that level.
        const back_edge = if (walk.join) |join| join == target else false;
        const entry = !back_edge and self.regionHoldsJoinStatement(record.region, walk_region);
        if (!back_edge and !entry) {
            if (!try self.regionNestedIn(record.region, walk_region) and !try self.regionNestedIn(self.region_parent.items[record.region].get().?, walk_region)) {
                return self.fail("jump to join {d} outside every enclosing region", .{@backingInt(target)});
            }
            try self.addFrameRecord(work, walk_index, target, try state.clone());
            return;
        }
        const jump_summary = try self.summarizeForJoin(state, record, target, entry);
        const outcome = try self.absorbJoinSummary(record, jump_summary, target);
        const group_index = switch (outcome) {
            .covered => |index| index,
            .walk => |index| index,
        };
        if (outcome == .walk) {
            const group = &record.groups.items[group_index];
            if (!group.queued) {
                group.queued = true;
                try work.append(self.allocator, .{ .join_body = .{
                    .join = target,
                    .group = group_index,
                } });
            }
        }
        if (entry) {
            const frame = try self.buildArrivalFrame(state);
            const key = ArrivalKey{ .walk = walk_index, .digest = summaryDigest(record.body, try self.summarize(&frame)) };
            const seen = try record.groups.items[group_index].arrival_lookup.getOrPut(self.allocator, key);
            if (seen.found_existing) return;
            try self.addArrival(work, target, group_index, .{ .walk = walk_index, .frame = frame, .version = record.groups.items[group_index].version });
        }
    }

    /// The entry state restricted to its frame: the relevant locals outside
    /// the summary domain just built, and every value they reach.
    fn buildArrivalFrame(self: *Certifier, state: *const State) Allocator.Error!State {
        var frame = try State.init(self.state_arena.allocator(), self.local_dense.items, self.proc_locals.items.len, &self.last_liveness);
        self.value_reach_seen.clearRetainingCapacity();
        self.value_reach_stack.clearRetainingCapacity();
        for (self.relevant_bound_scratch.items) |dense| {
            if (self.domain_scratch.contains(dense)) continue;
            const value = state.valueAtDense(dense);
            try frame.bindValue(self.proc_locals.items[dense], value);
            if (state.maybeUninitializedIsUnresolved(dense)) try frame.setMaybeUninitializedUnresolved(dense, true);
            if (state.maybeUninitializedMayBeReleased(dense)) try frame.setMaybeUninitializedReleased(dense, true);
            try self.value_reach_stack.append(self.allocator, value);
        }
        try self.copyReachedValues(state, &frame);
        if (state.variant_discriminants.root != null) {
            var vd_iter = state.variant_discriminants.iterator();
            while (vd_iter.next()) |entry| {
                if (self.value_reach_seen.contains(entry.value)) {
                    try frame.setVariantDiscriminant(@fromBackingInt(@intCast(entry.index)), entry.value);
                }
            }
        }
        frame.unique = false;
        return frame;
    }

    /// Copies every value reachable from `value_reach_stack` (through
    /// lenders, holders, and payload sources) with its ownership facts from
    /// `source` into `target`. When a projection still needs its container's
    /// unit as a claim target or a lender, preserve its carrier binding too.
    fn copyReachedValues(self: *Certifier, source: *const State, target: *State) Allocator.Error!void {
        self.repr_scratch.clearRetainingCapacity();
        var bindings = source.local_value.iterator();
        while (bindings.next()) |binding| {
            const carrier = try self.repr_scratch.getOrPut(binding.value);
            if (!carrier.found_existing) carrier.value_ptr.* = binding.index;
        }
        self.target_carried_scratch.clearRetainingCapacity();
        var carried = target.local_value.iterator();
        while (carried.next()) |binding| try self.target_carried_scratch.put(binding.value, {});
        while (self.value_reach_stack.pop()) |value| {
            if (value == no_value) continue;
            const seen = try self.value_reach_seen.getOrPut(value);
            if (seen.found_existing) continue;
            const balance = source.balanceOf(value);
            if (balance != 0) try target.addBalance(value, balance - target.balanceOf(value));
            const holder = source.holderOf(value);
            if (holder != no_value) try target.setHolder(value, holder);
            const conditional = source.conditional.get(value);
            if (conditional.condition != .none) try target.put(&target.conditional, value, conditional);
            const claims = source.claimsOf(value);
            if (!claims.isEmpty()) try target.setClaims(value, claims);
            const repeat = source.repeatClaimsOf(value);
            if (repeat != null) try target.setRepeatClaims(value, repeat);
            if (source.knownVariant(value)) |known| try target.setKnownVariant(value, known);
            if (source.decidedOutcome(value)) |decided| try target.setDecidedOutcome(value, decided);
            const info = self.values.items[value];
            try self.value_reach_stack.appendSlice(self.allocator, info.lenders);
            // A borrowed selection may keep a nonlocal lender across a
            // frame exit just as a deferred take keeps its claim path.
            // Copying the lender's balance without a binding would orphan
            // that unit at the very next jump.
            if (balance <= 0 and info.payload_source != no_value and
                (info.payload_taken or self.payloadChainStoresOwnership(source, value)))
                try self.bindProjectionCarriers(source, target, value);
            try self.value_reach_stack.append(self.allocator, info.payload_source);
            try self.value_reach_stack.append(self.allocator, holder);
        }
    }

    /// Later summaries encode the path to a stored unit by carrier local.
    /// Keep its lowest source binding through frame exits even when the
    /// selection itself only borrows: a live but unnamed unit cannot be
    /// spent at the continuation that owns it.
    fn bindProjectionCarriers(self: *Certifier, source: *const State, target: *State, selection: ValueId) Allocator.Error!void {
        var container = self.values.items[selection].payload_source;
        while (container != no_value) : (container = self.values.items[container].payload_source) {
            if (!self.target_carried_scratch.contains(container)) {
                if (self.repr_scratch.get(container)) |carrier| {
                    try target.bindValue(self.proc_locals.items[carrier], container);
                    try self.target_carried_scratch.put(container, {});
                }
            }
            if (source.balanceOf(container) != 0 or
                !source.claimsOf(container).isEmpty() or
                source.conditionalConditionOf(container) != null) break;
        }
    }

    /// An arrival's frame with what a walk of the region left at a jump out
    /// of it: the walk's bindings of locals named outside the region, every
    /// value they reach, and every value still holding a unit or claims (so
    /// an uncarried one is still found).
    fn mergeFrameRecord(self: *Certifier, frame: *const State, region: u32, record_state: *const State) Allocator.Error!State {
        // Frames are stored forked, so a copy shares their tree. The copy
        // takes one record's facts about its values, which other records of
        // the same walk may not share, so it is no fork of the frame and
        // what it proves live must not be cached under the frame's id.
        var merged = frame.*;
        merged.mayEndLives();
        self.value_reach_seen.clearRetainingCapacity();
        self.value_reach_stack.clearRetainingCapacity();
        var bound = record_state.local_value.iterator();
        while (bound.next()) |binding| {
            if (self.regionOwnsLocal(region, binding.index)) continue;
            try merged.bindValue(self.proc_locals.items[binding.index], binding.value);
            try self.value_reach_stack.append(self.allocator, binding.value);
        }
        var unresolved = record_state.maybe_uninitialized_unresolved.iterator();
        while (unresolved.next()) |flag| {
            if (!self.regionOwnsLocal(region, flag.index)) try merged.setMaybeUninitializedUnresolved(flag.index, true);
        }
        var released = record_state.maybe_uninitialized_released.iterator();
        while (released.next()) |flag| {
            if (!self.regionOwnsLocal(region, flag.index)) try merged.setMaybeUninitializedReleased(flag.index, true);
        }
        var balances = record_state.balance.iterator();
        while (balances.next()) |balance| try self.value_reach_stack.append(self.allocator, balance.index);
        var claimed = record_state.claims.iterator();
        while (claimed.next()) |claim| try self.value_reach_stack.append(self.allocator, claim.index);
        try self.copyReachedValues(record_state, &merged);
        merged.outcome_discriminants = record_state.outcome_discriminants;
        merged.outcome_discriminant_count = record_state.outcome_discriminant_count;
        if (frame.variant_discriminants.root == null) {
            merged.variant_discriminants = record_state.variant_discriminants;
        } else {
            var frame_vd = frame.variant_discriminants.iterator();
            while (frame_vd.next()) |entry| {
                const local: LIR.LocalId = @fromBackingInt(@intCast(entry.index));
                if (self.regionWritesScalar(region, local)) {
                    try merged.setVariantDiscriminant(local, no_value);
                }
            }
            if (record_state.variant_discriminants.root != null) {
                var rec_vd = record_state.variant_discriminants.iterator();
                while (rec_vd.next()) |entry| {
                    try merged.setVariantDiscriminant(@fromBackingInt(@intCast(entry.index)), entry.value);
                }
            }
        }
        merged.result_discriminant = record_state.result_discriminant;
        merged.result_witness = record_state.result_witness;
        merged.unique = false;
        return merged;
    }

    /// Registers an entry jump in its group and replays every record of a
    /// walk that covers it.
    fn addArrival(self: *Certifier, work: *WorkQueue, join: LIR.JoinPointId, group_index: usize, arrival: Arrival) CertifyError!void {
        const group = &self.records.getPtr(join).?.groups.items[group_index];
        const arrival_index: u32 = @intCast(group.arrivals.items.len);
        try group.arrivals.append(self.allocator, arrival);
        for (group.records.items, 0..) |frame_record, record_index| {
            if (self.walks.items[frame_record.walk].version < arrival.version) continue;
            try work.append(self.allocator, .{ .replay = .{ .join = join, .group = @intCast(group_index), .arrival = arrival_index, .record = @intCast(record_index) } });
        }
        if (group.terminal_version) |version| {
            if (version >= arrival.version) {
                self.terminal_walks.clearRetainingCapacity();
                try self.checkTerminalFrame(join, group_index, arrival_index);
                try self.drainTerminalWalks();
            }
        }
    }

    /// Records that a walk reached a terminal, then checks every frame it
    /// covers and carries the terminal out to the walks those arrivals were
    /// taken in, iteratively, since regions nest as deeply as the source.
    fn propagateTerminal(self: *Certifier, walk_index: u32) CertifyError!void {
        self.terminal_walks.clearRetainingCapacity();
        try self.terminal_walks.append(self.allocator, walk_index);
        try self.drainTerminalWalks();
    }

    fn drainTerminalWalks(self: *Certifier) CertifyError!void {
        while (self.terminal_walks.pop()) |current| {
            const walk = self.walks.items[current];
            const join = walk.join orelse continue;
            const group = &self.records.getPtr(join).?.groups.items[walk.group];
            if (group.terminal_version) |version| {
                if (version >= walk.version) continue;
            }
            group.terminal_version = walk.version;
            var arrival_index: u32 = 0;
            while (arrival_index < self.records.getPtr(join).?.groups.items[walk.group].arrivals.items.len) : (arrival_index += 1) {
                const arrival = self.records.getPtr(join).?.groups.items[walk.group].arrivals.items[arrival_index];
                if (arrival.version > walk.version or arrival.terminal_checked) continue;
                try self.checkTerminalFrame(join, walk.group, arrival_index);
            }
        }
    }

    /// The region never touches an arrival's frame, so at a terminal inside
    /// it the frame must already be balanced, and so must every frame the
    /// arrival's own walk passes through.
    fn checkTerminalFrame(self: *Certifier, join: LIR.JoinPointId, group_index: usize, arrival_index: u32) CertifyError!void {
        const arrival = &self.records.getPtr(join).?.groups.items[group_index].arrivals.items[arrival_index];
        if (arrival.terminal_checked) return;
        arrival.terminal_checked = true;
        var frame = try arrival.frame.clone();
        try self.checkLeaks(&frame);
        if (arrival.walk != 0) try self.terminal_walks.append(self.allocator, arrival.walk);
    }

    /// Registers a jump leaving a walk's region and replays it against every
    /// arrival the walk covers. A record its group already holds replays only
    /// against the arrivals a newer walk adds.
    ///
    /// A jump record is identified by the summary its target computes for
    /// it. Every later step merges in only frames, whose values never share
    /// or depend on the record's, so records the target summarizes alike
    /// have alike effects under every frame. Computing that summary now also
    /// checks that every unit the record carries reaches the target.
    fn addFrameRecord(self: *Certifier, work: *WorkQueue, walk_index: u32, target: LIR.JoinPointId, state: State) CertifyError!void {
        const walk = self.walks.items[walk_index];
        const join = walk.join.?;
        const target_record = self.records.getPtr(target) orelse {
            return self.fail("jump to join {d} before its definition", .{@backingInt(target)});
        };
        // Recorded states are stored forked, so a copy shares their tree.
        var probe = state;
        const summary = try self.summarizeForJoin(&probe, target_record, target, false);
        const key = FrameRecordKey{ .target = @backingInt(target), .digest = summaryDigest(target_record.body, summary) };
        const group = &self.records.getPtr(join).?.groups.items[walk.group];
        var covered_version: ?u32 = null;
        const record_index: u32 = if (group.record_lookup.get(key)) |existing| blk: {
            const existing_walk = self.walks.items[group.records.items[existing].walk];
            if (existing_walk.version >= walk.version) return;
            covered_version = existing_walk.version;
            group.records.items[existing].walk = walk_index;
            break :blk existing;
        } else blk: {
            const index: u32 = @intCast(group.records.items.len);
            try group.records.append(self.allocator, .{ .walk = walk_index, .target = target, .state = state });
            try group.record_lookup.put(self.allocator, key, index);
            break :blk index;
        };
        for (group.arrivals.items, 0..) |arrival, arrival_index| {
            if (arrival.version > walk.version) continue;
            if (covered_version) |version| if (arrival.version <= version) continue;
            try work.append(self.allocator, .{ .replay = .{ .join = join, .group = @intCast(walk.group), .arrival = @intCast(arrival_index), .record = record_index } });
        }
    }

    /// Replays one jump record against one arrival's frame, in the walk the
    /// arrival was taken in.
    fn runReplay(self: *Certifier, work: *WorkQueue, replay: Replay) CertifyError!void {
        const record = self.records.getPtr(replay.join).?;
        const group = &record.groups.items[replay.group];
        const arrival = group.arrivals.items[replay.arrival];
        const frame_record = group.records.items[replay.record];
        var merged = try self.mergeFrameRecord(&arrival.frame, record.region, &frame_record.state);
        try self.processJump(work, arrival.walk, &merged, frame_record.target);
    }

    /// The scalar fact `local` holds here: one its own segment established,
    /// or the value of its only definition, an integer literal.
    fn scalarOf(self: *const Certifier, local: LIR.LocalId) ?ScalarFact {
        if (self.segment_scalars.get(local)) |fact| return fact;
        const literal = (self.literal_locals.get(local) orelse return null).get() orelse return null;
        return .{ .value = literal, .from_variant = false };
    }

    fn scalarResult(self: *Certifier, state: *const State, stmt: LIR.CFStmt) ?ScalarFact {
        return switch (stmt) {
            .assign_literal => |s| if (s.value == .i64_literal)
                .{ .value = std.math.cast(u32, s.value.i64_literal.value) orelse return null, .from_variant = false }
            else
                null,
            .assign_ref => |s| switch (s.op.kind) {
                .local => self.scalarOf(s.op.source),
                .discriminant => if (self.isRc(s.op.source))
                    .{ .value = state.knownVariant(state.valueOf(s.op.source)) orelse return null, .from_variant = true }
                else
                    null,
                .field, .tag_payload, .tag_payload_struct, .list_reinterpret, .nominal => null,
            },
            .set_local => |s| self.scalarOf(s.value),
            .assign_low_level => |s| blk: {
                const args = self.store.getLocalSpan(s.args);
                if (s.op == .bool_not) {
                    const a = self.scalarOf(GuardedList.at(args, 0)) orelse return null;
                    break :blk .{ .value = @intFromBool(a.value == 0), .from_variant = a.from_variant };
                }
                if (s.op != .num_is_eq) return null;
                const a = self.scalarOf(GuardedList.at(args, 0)) orelse return null;
                const b = self.scalarOf(GuardedList.at(args, 1)) orelse return null;
                break :blk .{ .value = @intFromBool(a.value == b.value), .from_variant = a.from_variant or b.from_variant };
            },
            .init_uninitialized, .assign_call, .assign_call_erased, .assign_packed_erased_fn, .assign_list, .assign_struct, .assign_tag, .store_struct, .store_tag, .debug, .expect, .expect_err, .dyn, .runtime_error, .comptime_exhaustiveness_failed, .incref, .decref, .decref_if_initialized, .free, .switch_stmt, .switch_initialized_payload, .str_match, .str_match_set, .join, .jump, .ret, .crash => null,
        };
    }

    /// Queues one arm of a branch in `segment`'s walk, carrying the scalar
    /// facts its path has proven so far.
    fn appendBranch(self: *Certifier, work: *WorkQueue, segment: Segment, cursor: LIR.CFStmtId, state: State) Allocator.Error!void {
        var scalars = try self.segment_scalars.clone(self.allocator);
        errdefer scalars.deinit(self.allocator);
        try work.append(self.allocator, .{ .segment = .{ .cursor = cursor, .state = state, .scalars = scalars, .origin_join = segment.origin_join, .walk = segment.walk } });
    }

    fn runSegment(self: *Certifier, work: *WorkQueue, segment: Segment) CertifyError!void {
        var state = segment.state;
        defer state.deinit();
        self.segment_scalars.deinit(self.allocator);
        self.segment_scalars = segment.scalars;
        var cursor = segment.cursor;
        self.current_origin_join = segment.origin_join;
        while (true) {
            self.current_stmt = cursor;

            if (self.memo_points.contains(cursor)) {
                // Join and memo keys describe ownership and variant facts,
                // not an arbitrary execution history for scalar locals.
                self.segment_scalars.clearRetainingCapacity();
                const summary = try self.summarize(&state);
                const memo_entry = MemoEntry{ .stmt = @backingInt(cursor), .walk = segment.walk, .digest = summaryDigest(cursor, summary) };
                const seen = try self.memo.getOrPut(memo_entry);
                if (seen.found_existing) return;
            }

            const stmt = self.store.getCFStmtImmediate(cursor);
            if (state.variant_discriminants.root != null) {
                if (body_clone.writtenLocal(stmt.*)) |target| {
                    // A copied discriminator keeps its container association;
                    // any other definition kills the old association.
                    const source = switch (stmt.*) {
                        .assign_ref => |s| if (s.op.kind == .local) state.variantDiscriminant(s.op.source) else null,
                        .set_local => |s| state.variantDiscriminant(s.value),
                        .init_uninitialized, .assign_literal, .assign_call, .assign_call_erased, .assign_packed_erased_fn, .assign_low_level, .assign_list, .assign_struct, .assign_tag, .store_struct, .store_tag, .debug, .expect, .expect_err, .dyn, .runtime_error, .comptime_exhaustiveness_failed, .incref, .decref, .decref_if_initialized, .free, .switch_stmt, .switch_initialized_payload, .str_match, .str_match_set, .join, .jump, .ret, .crash => null,
                    };
                    try state.setVariantDiscriminant(target, source orelse no_value);
                }
            }
            if (state.known_variants.root != null) {
                if (body_clone.writtenLocal(stmt.*)) |target| {
                    if (self.scalarResult(&state, stmt.*)) |fact| {
                        try self.segment_scalars.put(self.allocator, target, fact);
                    } else _ = self.segment_scalars.remove(target);
                }
            }
            // Check the constructor on the emitted path, never the solver's
            // witness. Any other write invalidates the previous tag.
            if (self.returned_locals.count() != 0) {
                if (body_clone.writtenLocal(stmt.*)) |target| {
                    if (self.returned_locals.contains(target)) {
                        if (body_clone.constructedDiscriminant(self.store, stmt.*)) |discriminant| {
                            state.result_discriminant = .of(discriminant);
                            state.result_witness = target;
                        } else if (state.result_witness != null and state.result_witness == body_clone.copiedLocal(stmt.*)) {
                            state.result_witness = target;
                        } else if (state.result_witness == target) {
                            state.result_discriminant = .none;
                            state.result_witness = null;
                        }
                    }
                }
            }
            if (state.outcomeDiscriminantCount() != 0) {
                // The local names the discriminant until it is written again.
                if (body_clone.writtenLocal(stmt.*)) |target| try state.removeOutcomeDiscriminant(target);
            }
            switch (stmt.*) {
                .assign_ref => |assign| {
                    try self.validateResidualShellFields(&state, assign);
                    try self.rejectHoleRead(assign.target, body_clone.refOpSource(assign.op));
                    switch (assign.op.kind) {
                        .local => {
                            if (assign.target != assign.op.source) {
                                try self.bindLocalAlias(&state, assign.target, assign.op.source);
                            }
                        },
                        .discriminant => {
                            const source_value = try self.requireAggregateRepresentation(&state, assign.op.source);
                            if (source_value != no_value and state.decidedOutcome(source_value) != null) {
                                try state.setOutcomeDiscriminant(assign.target, source_value);
                            }
                            try state.setVariantDiscriminant(assign.target, source_value);
                        },
                        .field => {
                            const in_box = try self.checkBoxReleaseStamp(assign.target, assign.op, self.store.stmtRowOrDefault(assign.extra));
                            try self.bindPayloadReadWithShell(
                                &state,
                                assign.target,
                                assign.op.source,
                                arc_dismantle.encodeProjection(assign.op).?,
                                self.store.stmtRowOrDefault(assign.extra).take_kind,
                                null,
                                in_box,
                                self.store.getU32Span(self.store.stmtRowOrDefault(assign.extra).residual_shell_absent_fields),
                            );
                        },
                        .tag_payload => try self.bindPayloadRead(
                            &state,
                            assign.target,
                            assign.op.source,
                            arc_dismantle.encodeProjection(assign.op).?,
                            self.store.stmtRowOrDefault(assign.extra).take_kind,
                            assign.op.tag_discriminant,
                            false,
                        ),
                        .tag_payload_struct => {
                            const in_box = try self.checkBoxReleaseStamp(assign.target, assign.op, self.store.stmtRowOrDefault(assign.extra));
                            try self.bindPayloadRead(
                                &state,
                                assign.target,
                                assign.op.source,
                                arc_dismantle.encodeProjection(assign.op).?,
                                self.store.stmtRowOrDefault(assign.extra).take_kind,
                                assign.op.tag_discriminant,
                                in_box,
                            );
                        },
                        inline .list_reinterpret, .nominal => try self.bindSameValue(&state, assign.target, assign.op.source),
                    }
                    cursor = assign.next;
                },
                .assign_literal => |assign| {
                    if (self.isRc(assign.target)) switch (assign.value) {
                        .str_literal, .static_data, .bytes_literal => _ = try self.bindImmortal(&state, assign.target, 1),
                        .i64_literal, .i128_literal, .f64_literal, .f32_literal, .dec_literal, .proc_ref => _ = try self.bindFresh(&state, assign.target, 1, &.{}),
                    };
                    cursor = assign.next;
                },
                .init_uninitialized => |init| {
                    if (self.isRc(init.target)) {
                        try state.bindValue(init.target, no_value);
                        if (self.denseOf(init.target)) |dense| {
                            try state.setMaybeUninitializedUnresolved(dense, false);
                            try state.setMaybeUninitializedReleased(dense, false);
                        }
                    }
                    cursor = init.next;
                },
                .assign_call => |*assign| {
                    const plan = self.store.stmtRowOrDefault(assign.extra).frame_call;
                    if (plan != .ordinary) try self.checkFrameCall(plan, assign.*);
                    try self.applyCall(&state, assign.target, assign, self.sigs.get(assign.proc), assign.args, assign.next);
                    if (self.isRc(assign.target)) try self.decideCallOutcome(work, segment, &state, state.valueOf(assign.target), assign.next);
                    cursor = assign.next;
                },
                .assign_call_erased => |assign_stmt| {
                    const assign = self.store.stmtRow(assign_stmt.data);
                    const closure_value = try self.requireLive(&state, assign.closure);
                    const owner = LIR.erasedCallOwner(assign);
                    // Only a pending borrow owns a separate retain. Its
                    // original owner may already have left the frame.
                    const pending_borrow = assign.deferred and !assign.reuse_closure;
                    const owner_value = if (pending_borrow) no_value else try self.requireLive(&state, owner);
                    if (pending_borrow) try self.consumeUnit(&state, closure_value, assign.closure);
                    // A transferring call moves one unit of its closure's
                    // allocation into the callee; any other call borrows it.
                    try self.applyCall(&state, assign_stmt.target, null, arc_sig.RcSig.all_owned, assign.args, assign_stmt.next);
                    if (assign.reuse_closure) try self.consumeUnit(&state, owner_value, owner);
                    cursor = assign_stmt.next;
                },
                .assign_packed_erased_fn => |assign_stmt| {
                    const assign = self.store.stmtRow(assign_stmt.data);
                    const capture_value = if (assign.capture.get()) |capture|
                        try self.requireLive(&state, capture)
                    else
                        no_value;
                    const reuse_value = if (assign.reuse.get()) |reuse|
                        try self.requireLive(&state, reuse)
                    else
                        no_value;
                    if (self.isRc(assign_stmt.target)) {
                        const target_value = try self.bindFresh(&state, assign_stmt.target, 1, &.{});
                        if (assign.capture != .none) {
                            try self.consumeIntoHolder(&state, capture_value, target_value);
                        }
                        if (assign.reuse != .none) {
                            try self.consumeUnit(&state, reuse_value, assign.reuse.get().?);
                        }
                    } else if (assign.capture != .none) {
                        try self.consumeIntoHolder(&state, capture_value, no_value);
                        if (assign.reuse != .none) {
                            try self.consumeUnit(&state, reuse_value, assign.reuse.get().?);
                        }
                    } else if (assign.reuse != .none) {
                        try self.consumeUnit(&state, reuse_value, assign.reuse.get().?);
                    }
                    cursor = assign_stmt.next;
                },
                .assign_low_level => |assign| {
                    try self.applyLowLevel(&state, assign);
                    cursor = assign.next;
                },
                .assign_list => |assign| {
                    try self.applyAggregate(&state, assign.target, self.store.getLocalSpan(assign.elems));
                    cursor = assign.next;
                },
                .assign_struct => |assign| {
                    try self.applyValueAggregate(&state, assign.target, self.store.getLocalSpan(assign.fields), assign.borrowed);
                    cursor = assign.next;
                },
                .assign_tag => |assign| {
                    if (assign.payload) |payload| {
                        const operands = [_]LIR.LocalId{payload};
                        try self.applyValueAggregate(&state, assign.target, &operands, assign.borrowed);
                    } else {
                        const operands = [_]LIR.LocalId{};
                        try self.applyValueAggregate(&state, assign.target, &operands, assign.borrowed);
                    }
                    // A constructor is as strong a witness as a switch arm.
                    // Track the value (not the local) so copies see the same
                    // fact and a redefinition cannot change an old alias.
                    if (self.isRc(assign.target)) try state.setKnownVariant(state.valueOf(assign.target), assign.discriminant);
                    cursor = assign.next;
                },
                .store_struct => |assign| {
                    try self.applyAggregateStore(&state, assign.dest, self.store.getLocalSpan(assign.fields));
                    cursor = assign.next;
                },
                .store_tag => |assign| {
                    if (assign.payload) |payload| {
                        try self.applyAggregateStore(&state, assign.dest, &[_]LIR.LocalId{payload});
                    } else {
                        try self.applyAggregateStore(&state, assign.dest, &[_]LIR.LocalId{});
                    }
                    cursor = assign.next;
                },
                .set_local => |assign| {
                    if (assign.target != assign.value) {
                        const value = try self.requireLive(&state, assign.value);
                        if (assign.mode == .initialize_join_param and
                            value != no_value and
                            state.balanceOf(value) == 0 and
                            switch (assign.param_unit) {
                                .moved => true,
                                .retained => self.values.items[value].payload_taken,
                                .borrowed => false,
                            } and
                            try self.tryClaim(&state, value))
                        {
                            // A field moving into its explicit join cell
                            // settles here, so later residual releases cannot
                            // claim the transferred field first, and so does
                            // a retained one that a take already moved out of
                            // its container. Any other field a retained or
                            // borrowed write reads stays in its container.
                            try state.addBalance(value, 1);
                        }
                        if (self.isRc(assign.target)) {
                            try state.bindValue(assign.target, value);
                        }
                    }
                    if (assign.mode == .initialize_join_param and self.maybe_uninitialized.get(assign.target) != null) {
                        if (self.denseOf(assign.target)) |dense| try state.setMaybeUninitializedUnresolved(dense, true);
                    }
                    if (self.denseOf(assign.target)) |target_dense| try state.setMaybeUninitializedReleased(target_dense, false);
                    cursor = assign.next;
                },
                .debug => |debug_stmt| {
                    _ = try self.requireLive(&state, debug_stmt.message);
                    cursor = debug_stmt.next;
                },
                .expect => |expect_stmt| {
                    _ = try self.requireLive(&state, expect_stmt.condition);
                    cursor = expect_stmt.next;
                },
                .incref => |rc| {
                    if (!self.isRc(rc.value)) {
                        return self.fail("incref of non-refcounted local {d}", .{@backingInt(rc.value)});
                    }
                    try self.checkDynamicRcHelper(rc.value, rc.rc);
                    const value = try self.requireLive(&state, rc.value);
                    if (value != no_value and self.values.items[value].payload_supply) {
                        try self.supplyContainerUnit(&state, value, rc.count);
                    } else {
                        try state.addBalance(value, std.math.cast(i32, rc.count) orelse return error.OutOfMemory);
                    }
                    cursor = rc.next;
                },
                .decref => |rc| {
                    try self.checkDynamicRcHelper(rc.value, rc.rc);
                    try self.applyRelease(&state, rc.value);
                    cursor = rc.next;
                },
                .free => |rc| {
                    // A dynamic value's contents are not statically known, so
                    // nothing can have been moved out of it first.
                    if (self.store.getLocal(rc.value).dyn != null) {
                        return self.fail("free of dynamic local {d}", .{@backingInt(rc.value)});
                    }
                    try self.applyRelease(&state, rc.value);
                    cursor = rc.next;
                },
                .dyn => |dyn_stmt| {
                    const op = self.store.stmtRow(dyn_stmt.data);
                    try self.applyDyn(&state, dyn_stmt.target, op);
                    switch (op) {
                        // A descriptor read of a call result's discriminant
                        // refines that call's outcomes, as a layout read does.
                        .tag_discriminant => |read| {
                            const target = dyn_stmt.target.?;
                            const source_value = try self.requireAggregateRepresentation(&state, read.base);
                            if (source_value != no_value and state.decidedOutcome(source_value) != null) {
                                try state.setOutcomeDiscriminant(target, source_value);
                            }
                        },
                        .frame_alloc,
                        .erased_slot,
                        .table_entry,
                        .copy,
                        .field_addr,
                        .count_field,
                        .list_item_addr,
                        .box_payload_addr,
                        .tag_payload_addr,
                        .record,
                        .record_update,
                        .tag,
                        .list,
                        .box,
                        .eq,
                        .hash,
                        .inspect,
                        .call_erased,
                        .closure,
                        .view,
                        .adapt,
                        => {},
                    }
                    cursor = dyn_stmt.next;
                },
                .decref_if_initialized => |rc| {
                    _ = try self.requireLive(&state, rc.cond);
                    if (!self.isRc(rc.value)) {
                        return self.fail("decref_if_initialized of non-refcounted local {d}", .{@backingInt(rc.value)});
                    }
                    const dense = self.denseOf(rc.value);
                    if (dense != null and state.maybeUninitializedMayBeReleased(dense.?)) {
                        return self.fail(
                            "conditional payload local {d} may already have been released",
                            .{@backingInt(rc.value)},
                        );
                    }
                    if (state.valueOf(rc.value) != no_value) {
                        try self.applyRelease(&state, rc.value);
                        try state.bindValue(rc.value, no_value);
                        if (dense) |index| try state.setMaybeUninitializedReleased(index, true);
                    }
                    if (dense) |index| try state.setMaybeUninitializedUnresolved(index, false);
                    cursor = rc.next;
                },
                .switch_stmt => |switch_stmt| {
                    _ = try self.requireLive(&state, switch_stmt.cond);
                    const branches = self.store.getCFSwitchBranches(switch_stmt.branches);
                    // At the switch that refines a call, only the arms of
                    // outcomes with this state's answer are open to it.
                    const refined = if (state.outcomeDiscriminant(switch_stmt.cond)) |result| blk: {
                        const decided = state.decidedOutcome(result) orelse break :blk null;
                        if (decided.refinement != cursor) break :blk null;
                        try state.setDecidedOutcome(result, null);
                        break :blk decided;
                    } else null;
                    const refined_outcomes = if (refined) |decided| arc_sig.returnedOutcomes(self.sigs.outcomesOf(.{ .outcomes = decided.outcomes })) else &.{};
                    // A switch on a container's discriminant: arms for other
                    // variants are infeasible once the variant is proven, and
                    // an arm proves its variant where nothing did before.
                    const variant_container = state.variantDiscriminant(switch_stmt.cond);
                    const known_variant: ?u32 = if (variant_container) |container| state.knownVariant(container) else blk: {
                        const fact = self.scalarOf(switch_stmt.cond) orelse break :blk null;
                        break :blk if (fact.from_variant) fact.value else null;
                    };
                    var known_is_listed = false;
                    for (0..GuardedList.borrowLen(branches)) |branch_index| {
                        const branch = GuardedList.at(branches, branch_index);
                        if (known_variant) |known| {
                            if (branch.value != known) continue;
                            known_is_listed = true;
                        }
                        if (refined) |decided| {
                            const mask = arc_sig.outcomeMaskForValue(refined_outcomes, branch.value);
                            if (mask == null) self.has_vacant_arm = true;
                            if (!decided.reaches(mask)) continue;
                        }
                        var branch_state = try state.clone();
                        errdefer branch_state.deinit();
                        branch_state.clearOutcomeDiscriminants();
                        if (variant_container) |container| {
                            // A known variant is stored as an `OptionalU32`,
                            // which holds the variant plus one.
                            if (known_variant == null and std.math.cast(u32, branch.value +| 1) != null) {
                                try branch_state.setKnownVariant(container, @intCast(branch.value));
                            }
                        }
                        try self.appendBranch(work, segment, branch.body, branch_state);
                    }
                    const default_is_open = !known_is_listed and (if (refined) |decided| reached: {
                        const mask = arc_sig.defaultOutcomeMask(refined_outcomes, branches);
                        if (mask == null) self.has_vacant_arm = true;
                        break :reached decided.reaches(mask);
                    } else true);
                    if (default_is_open) {
                        var default_state = try state.clone();
                        errdefer default_state.deinit();
                        default_state.clearOutcomeDiscriminants();
                        if (variant_container) |container| {
                            if (known_variant == null) {
                                if (try self.soleDefaultVariant(container, branches)) |variant|
                                    try default_state.setKnownVariant(container, variant);
                            }
                        }
                        try self.appendBranch(work, segment, switch_stmt.default_branch, default_state);
                    }
                    return;
                },
                .switch_initialized_payload => |switch_stmt| {
                    _ = try self.requireLive(&state, switch_stmt.cond);
                    if (self.isRc(switch_stmt.payload)) {
                        const payload_dense = self.denseOf(switch_stmt.payload);
                        if (payload_dense != null and state.maybeUninitializedMayBeReleased(payload_dense.?)) {
                            return self.fail(
                                "initialized-payload switch reads local {d} after its conditional unit may have been released",
                                .{@backingInt(switch_stmt.payload)},
                            );
                        }
                        const payload_value = state.valueOf(switch_stmt.payload);
                        if (payload_value != no_value) {
                            if (state.conditionalConditionOf(payload_value)) |condition| {
                                if (!condition.eql(.{ .local = switch_stmt.cond, .mask = switch_stmt.cond_mask })) {
                                    return self.fail(
                                        "initialized-payload switch condition l{d}/0x{x} did not match payload l{d} condition l{d}/0x{x}",
                                        .{ @backingInt(switch_stmt.cond), switch_stmt.cond_mask, @backingInt(switch_stmt.payload), @backingInt(condition.local), condition.mask },
                                    );
                                }

                                if (self.work_stats) |stats| stats.conditional_payload_splits += 1;

                                var initialized_state = try state.clone();
                                errdefer initialized_state.deinit();
                                try initialized_state.markDefinitelyInitialized(payload_value);
                                if (payload_dense) |index| try initialized_state.setMaybeUninitializedUnresolved(index, false);
                                try self.appendBranch(work, segment, switch_stmt.initialized_branch, initialized_state);

                                var uninitialized_state = try state.clone();
                                errdefer uninitialized_state.deinit();
                                const units = uninitialized_state.balanceOf(payload_value);
                                if (units > 0) try uninitialized_state.addBalance(payload_value, -units);
                                try uninitialized_state.bindValue(switch_stmt.payload, no_value);
                                if (payload_dense) |index| try uninitialized_state.setMaybeUninitializedUnresolved(index, false);
                                try self.appendBranch(work, segment, switch_stmt.uninitialized_branch, uninitialized_state);
                                return;
                            }
                        }

                        const payload_is_initialized = payload_value != no_value;
                        const target = if (payload_is_initialized)
                            switch_stmt.initialized_branch
                        else
                            switch_stmt.uninitialized_branch;
                        var branch_state = try state.clone();
                        errdefer branch_state.deinit();
                        if (payload_dense) |index| try branch_state.setMaybeUninitializedUnresolved(index, false);
                        try self.appendBranch(work, segment, target, branch_state);
                        return;
                    }
                    var initialized_state = try state.clone();
                    errdefer initialized_state.deinit();
                    try self.appendBranch(work, segment, switch_stmt.initialized_branch, initialized_state);
                    var uninitialized_state = try state.clone();
                    errdefer uninitialized_state.deinit();
                    try self.appendBranch(work, segment, switch_stmt.uninitialized_branch, uninitialized_state);
                    return;
                },
                .str_match => |str_match_stmt| {
                    const str_match = self.store.stmtRow(str_match_stmt.data);
                    const source_value = try self.requireLive(&state, str_match_stmt.source);
                    var match_state = try state.clone();
                    errdefer match_state.deinit();
                    const steps = self.store.getStrMatchSteps(str_match.steps);
                    for (0..GuardedList.borrowLen(steps)) |step_index| {
                        const step = GuardedList.at(steps, step_index);
                        switch (step.capture) {
                            .discard => {},
                            .view => |local| if (self.isRc(local)) {
                                try match_state.bindValue(local, source_value);
                            },
                        }
                    }
                    try self.appendBranch(work, segment, str_match_stmt.on_match, match_state);

                    var miss_state = try state.clone();
                    errdefer miss_state.deinit();
                    try self.appendBranch(work, segment, str_match_stmt.on_miss, miss_state);
                    return;
                },
                .str_match_set => |str_match_set| {
                    const source_value = try self.requireLive(&state, str_match_set.source);
                    const arms = self.store.getStrMatchArms(str_match_set.arms);
                    for (0..GuardedList.borrowLen(arms)) |arm_index| {
                        const arm = GuardedList.at(arms, arm_index);
                        var match_state = try state.clone();
                        errdefer match_state.deinit();
                        const steps = self.store.getStrMatchSteps(arm.steps);
                        for (0..GuardedList.borrowLen(steps)) |step_index| {
                            const step = GuardedList.at(steps, step_index);
                            switch (step.capture) {
                                .discard => {},
                                .view => |local| if (self.isRc(local)) {
                                    try match_state.bindValue(local, source_value);
                                },
                            }
                        }
                        try self.appendBranch(work, segment, arm.on_match, match_state);
                    }

                    var miss_state = try state.clone();
                    errdefer miss_state.deinit();
                    try self.appendBranch(work, segment, str_match_set.on_miss, miss_state);
                    return;
                },
                .join => |join_stmt| {
                    const join_maybe_uninitialized = self.store.stmtRowOrDefault(join_stmt.extra).maybe_uninitialized_params;
                    const maybe_uninitialized_params = self.store.getLocalSpan(join_maybe_uninitialized);
                    for (0..GuardedList.borrowLen(maybe_uninitialized_params)) |index| {
                        if (self.denseOf(GuardedList.at(maybe_uninitialized_params, index))) |dense| {
                            try state.setMaybeUninitializedUnresolved(dense, true);
                            try state.setMaybeUninitializedReleased(dense, false);
                        }
                    }
                    const record = try self.records.getOrPut(join_stmt.id);
                    if (record.found_existing) {
                        if (record.value_ptr.body != join_stmt.body) {
                            return self.fail("join {d} redefined with a different body", .{@backingInt(join_stmt.id)});
                        }
                    } else {
                        // Relevance is every refcounted local the body reads
                        // before rebinding. Join parameters are ordinary locals
                        // here: carrying every parameter unconditionally would
                        // split loops with conditionally initialized payload
                        // cells into one entry summary per field-presence subset.
                        const relevant = (try self.computeReadsBeforeRebind(join_stmt.body)).*;
                        const maybe_uninitialized = try self.computeJoinMaybeUninitialized(join_maybe_uninitialized);
                        record.value_ptr.* = .{
                            .body = join_stmt.body,
                            .params = join_stmt.params,
                            .region = self.region_of_join.get(join_stmt.id).?,
                            .relevant = relevant,
                            .maybe_uninitialized = maybe_uninitialized,
                            .groups = .empty,
                        };
                    }
                    cursor = join_stmt.remainder;
                },
                .jump => |jump_stmt| {
                    const record = self.records.getPtr(jump_stmt.target) orelse {
                        return self.fail("jump to join {d} before its definition", .{@backingInt(jump_stmt.target)});
                    };
                    const target_stmt = self.store.getCFStmtImmediate(record.body);
                    if (target_stmt.* == .ret) try self.applyOutcomeRestitution(&state, target_stmt.ret.value);
                    try self.processJump(work, segment.walk, &state, jump_stmt.target);
                    return;
                },
                .ret => |ret_stmt| {
                    var restitution_applied_at_terminal_join = false;
                    if (!self.current_sig.outcomes.isEmpty() and
                        state.result_discriminant == .none)
                    {
                        if (self.current_origin_join) |join_id| {
                            if (self.records.getPtr(join_id)) |record| {
                                restitution_applied_at_terminal_join = record.body == cursor;
                            }
                        }
                    }
                    if (!restitution_applied_at_terminal_join) {
                        try self.applyOutcomeRestitution(&state, ret_stmt.value);
                    }
                    if (self.isRc(ret_stmt.value)) {
                        const value = try self.requireLive(&state, ret_stmt.value);
                        switch (self.current_sig.ret_mode) {
                            .owned => try self.consumeUnit(&state, value, ret_stmt.value),
                            .borrowed => {},
                        }
                    }
                    try self.checkLeaks(&state);
                    if (segment.walk != 0) try self.propagateTerminal(segment.walk);
                    return;
                },
                .crash => |crash_stmt| {
                    if (crash_stmt.msg.localId()) |message| {
                        if (self.isRc(message)) {
                            const value = try self.requireLive(&state, message);
                            try self.consumeUnit(&state, value, message);
                        }
                    }
                    try self.checkLeaks(&state);
                    if (segment.walk != 0) try self.propagateTerminal(segment.walk);
                    return;
                },
                .expect_err => |expect_err_stmt| {
                    // The failure report consumes the message's unit.
                    if (self.isRc(expect_err_stmt.message)) {
                        const value = try self.requireLive(&state, expect_err_stmt.message);
                        try self.consumeUnit(&state, value, expect_err_stmt.message);
                    }
                    try self.checkLeaks(&state);
                    if (segment.walk != 0) try self.propagateTerminal(segment.walk);
                    return;
                },
                .runtime_error, .comptime_exhaustiveness_failed => {
                    try self.checkLeaks(&state);
                    if (segment.walk != 0) try self.propagateTerminal(segment.walk);
                    return;
                },
            }
        }
    }

    /// A take releases the slot it leaves exactly when that slot is boxable
    /// (a field its source's product shape marks, or a `payload_boxable` tag
    /// payload), and then moves the value into storage of the target's own:
    /// the slot's box does not outlive the take. A supply read of such a slot
    /// would raise the value in the box and not the box, which is what the
    /// slot holds. Returns whether the read leaves its value in such a slot.
    fn checkBoxReleaseStamp(self: *Certifier, target: LIR.LocalId, op: LIR.RefOp, extra: LIR.RefExtra) CertifyError!bool {
        const boxable = switch (op.kind) {
            .field => self.readsBoxableField(op),
            .tag_payload_struct => extra.payload_boxable,
            .local, .discriminant, .tag_payload, .list_reinterpret, .nominal => false,
        };
        if (extra.releases_recursion_box != (boxable and extra.take_kind == .take)) {
            self.diag.context_local = op.source;
            self.diag.context_proc = self.current_proc;
            return self.fail("read {d} of dynamic value {d} disagrees with its slot on releasing a recursion box", .{ op.index, @backingInt(op.source) });
        }
        if (boxable and extra.take_kind == .supply) {
            self.diag.context_local = op.source;
            self.diag.context_proc = self.current_proc;
            return self.fail("supply read of boxable slot {d} of dynamic value {d} raises no recursion box", .{ op.index, @backingInt(op.source) });
        }
        if (!extra.releases_recursion_box) return boxable;
        if (self.store.getLocal(target).dyn) |dyn| {
            if (dyn.storage == .view) {
                self.diag.context_local = target;
                self.diag.context_proc = self.current_proc;
                return self.fail("take of boxable slot {d} of dynamic value {d} binds a view of the box it releases", .{ op.index, @backingInt(op.source) });
            }
        }
        return false;
    }

    fn bindPayloadRead(self: *Certifier, state: *State, target: LIR.LocalId, source: LIR.LocalId, projection: arc_dismantle.Projection, take_kind: LIR.TakeKind, tag_discriminant: ?u32, in_box: bool) CertifyError!void {
        return self.bindPayloadReadWithShell(state, target, source, projection, take_kind, tag_discriminant, in_box, self.store.getU32Span(LIR.U32Span.empty()));
    }

    /// `in_box` is `ValueInfo.payload_in_box`. `shell` names the target's
    /// ownership slots a struct or tag union view no longer holds; see
    /// `validateResidualShellFields`.
    fn bindPayloadReadWithShell(
        self: *Certifier,
        state: *State,
        target: LIR.LocalId,
        source: LIR.LocalId,
        projection: arc_dismantle.Projection,
        take_kind: LIR.TakeKind,
        tag_discriminant: ?u32,
        in_box: bool,
        shell: anytype,
    ) CertifyError!void {
        if (!self.isRc(target) and self.isRc(source)) {
            // A read that yields no refcounted data reads only the source's
            // inline bytes, so it needs the source's bound representation
            // rather than a live unit: a struct's scalar sibling of a field
            // given away, or a scalar payload of an inline tag union whose
            // refcounted payload slots have left. A tag union payload read
            // still proves the variant it reads.
            if (self.isInlineProductRepresentation(source)) {
                _ = try self.requireAggregateRepresentation(state, source);
                return;
            }
            if (tag_discriminant) |discriminant| {
                if (self.layouts.getLayout(self.store.getLocal(source).layout_idx).tag == .tag_union) {
                    const representation = try self.requireAggregateRepresentation(state, source);
                    try self.recordPayloadVariant(state, representation, discriminant);
                    return;
                }
            }
        }
        // A view whose residual shell names every refcounted slot of its
        // layout holds no unit: it copies only its container's inline
        // representation, which stays readable after every stored unit has
        // left. No refcounted payload is read through a tag union shell:
        // `requireFieldUntaken` reads through it as a view of the slot it
        // copied (design.md "Field Takes From Dying Aggregates").
        if (shell.len != 0 and try self.shellCoversLayout(self.store.getLocal(target).layout_idx, shell)) {
            std.debug.assert(take_kind == .none);
            const representation = try self.requireAggregateRepresentation(state, source);
            const value = if (representation == no_value)
                try self.bindBorrowedFromImplicitLive(state, target)
            else
                try self.bindFresh(state, target, 0, &.{representation});
            const info = &self.values.items[value];
            info.payload_source = representation;
            info.payload_projection = projection;
            info.payload_taken = false;
            return;
        }
        if (take_kind == .none and tag_discriminant == null and projection.kind == .field and
            self.layouts.getLayout(self.store.getLocal(source).layout_idx).tag == .struct_ and
            self.isListRepresentation(target))
        {
            const repr_value = try self.requireAggregateRepresentation(state, source);
            if (!self.isRc(target)) return;
            if (repr_value == no_value) {
                _ = try self.bindBorrowedFromImplicitLive(state, target);
                return;
            }
            if ((try self.valueIsLive(state, repr_value)) and (try self.isFieldUntaken(state, repr_value, target, projection, shell))) {
                const value = try self.bindFresh(state, target, 0, &.{repr_value});
                const info = &self.values.items[value];
                info.payload_source = repr_value;
                info.payload_projection = projection;
                info.payload_taken = false;
            } else {
                _ = try self.bindFresh(state, target, 0, &.{});
            }
            return;
        }
        if (projection.kind == .tag_payload_struct and take_kind == .none and self.isRc(target) and self.isInlineAggregateRepresentation(source)) {
            // Reading the payload again reads the tag union's inline bytes, so
            // it needs no unit that a take through the first read has moved.
            const representation = try self.requireAggregateRepresentation(state, source);
            if (representation != no_value) {
                if (self.earlierPayloadStruct(state, representation, projection)) |earlier| return try state.bindValue(target, earlier);
            }
        }
        const source_value = try self.requireLive(state, source);
        if (tag_discriminant) |discriminant| {
            if (source_value != no_value and self.isRc(source)) {
                const source_layout = self.layouts.getLayout(self.store.getLocal(self.values.items[source_value].origin).layout_idx);
                if (source_layout.tag == .tag_union) try self.recordPayloadVariant(state, source_value, discriminant);
            }
        }
        if (!self.isRc(target)) return;
        if (source_value != no_value and take_kind != .take) try self.requireFieldUntaken(state, source_value, source, target, projection, shell);
        const value = if (source_value == no_value)
            try self.bindBorrowedFromImplicitLive(state, target)
        else
            try self.bindFresh(state, target, 0, &.{source_value});
        const info = &self.values.items[value];
        self.setPayloadSource(value, source_value, projection);
        info.payload_taken = take_kind == .take;
        info.payload_supply = take_kind == .supply;
        info.payload_in_box = in_box;
    }

    fn setPayloadSource(self: *Certifier, value: ValueId, source: ValueId, projection: arc_dismantle.Projection) void {
        const info = &self.values.items[value];
        info.payload_source = source;
        info.payload_projection = projection;
        if (projection.kind != .tag_payload_struct or source == no_value) return;
        const source_info = &self.values.items[source];
        info.earlier_payload_struct = source_info.last_payload_struct;
        source_info.last_payload_struct = value;
    }

    /// The payload struct that `projection` read out of the tag union `source`
    /// earlier on this path. The payload read again is the same struct, less
    /// the fields that were taken through the first read.
    fn earlierPayloadStruct(self: *const Certifier, state: *const State, source: ValueId, projection: arc_dismantle.Projection) ?ValueId {
        var value = self.values.items[source].last_payload_struct;
        while (value != no_value) : (value = self.values.items[value].earlier_payload_struct) {
            const info = self.values.items[value];
            if (std.meta.eql(info.payload_projection, projection) and !info.payload_taken and state.valueOf(info.origin) == value) return value;
        }
        return null;
    }

    /// A default edge proves a variant when the explicit arms name every
    /// other discriminant. In particular a later residual-release switch
    /// must not inspect a payload whose arm was already ruled out.
    fn soleDefaultVariant(self: *Certifier, value: ValueId, branches: anytype) Allocator.Error!?u32 {
        return arc_solve.soleDefaultVariant(self.allocator, self.layouts, self.store.getLocal(self.values.items[value].origin).layout_idx, branches);
    }

    /// Reading a variant's payload proves the tag union `value` holds that
    /// variant on this path; anything else is already undefined.
    fn recordPayloadVariant(self: *Certifier, state: *State, value: ValueId, discriminant: u32) CertifyError!void {
        if (state.knownVariant(value)) |known| {
            if (known != discriminant) {
                return self.fail(
                    "payload read of discriminant {d} on a value proven to hold discriminant {d}",
                    .{ discriminant, known },
                );
            }
        } else {
            try state.setKnownVariant(value, discriminant);
        }
    }

    /// Whether `shell`, already validated against `layout_idx` by
    /// `validateResidualShellFields`, names every refcounted slot of it.
    fn shellCoversLayout(self: *Certifier, layout_idx: layout_mod.Idx, shell: anytype) Allocator.Error!bool {
        const required = try self.requiredClaimsForLayout(layout_idx) orelse return false;
        var listed: ClaimSet = .{};
        for (0..shell.len) |index| {
            listed = try listed.withField(self.state_arena.allocator(), @intCast(GuardedList.at(shell, index)));
        }
        return listed.eql(required);
    }

    /// The slots of its argument that a direct call reads at one position.
    const ReadSlots = struct {
        slots: arc_read_slots.ParamSlots,
        param_reads: u64,

        fn has(self: ReadSlots, store: *const LirStore, slot: u32) bool {
            return self.slots.reads(store, self.param_reads, slot);
        }
    };

    /// The read-slot row of position `index` of a call, which must say where
    /// its argument's slots lie in the callee's parameter, or null when the
    /// position has no row or its argument holds nothing refcounted, and so no
    /// unit the row could name.
    fn requireReadSlots(self: *Certifier, direct_call: ?*const DirectCall, index: usize) CertifyError!?ReadSlots {
        const call = direct_call orelse return null;
        if (!self.isRc(GuardedList.at(self.store.getLocalSpan(call.args), index))) return null;
        const param_reads = self.sigs.paramReadSlots(call.proc, index) orelse return null;
        const slots = arc_read_slots.ParamSlots.of(self.store, self.layouts, call, index) orelse
            return self.fail("call does not say where the slots of its argument at position {d} lie", .{index});
        return .{ .slots = slots, .param_reads = param_reads };
    }

    /// Whether a direct callee's parameter `index` holds a demand hole. The
    /// callee reads only the bytes it is passed there, never an allocation
    /// they name (`rejectHoleRead` checks its body), so the argument needs to
    /// be bound but not live (design.md "Specialization By Demand").
    fn paramHoldsHole(self: *const Certifier, callee: LIR.LirProcSpecId, index: usize) bool {
        const params = self.store.getLocalSpan(self.store.getProcSpecImmediate(callee).args);
        if (index >= GuardedList.borrowLen(params)) return false;
        return self.layouts.layoutHoldsHole(self.store.getLocal(GuardedList.at(params, index)).layout_idx);
    }

    /// The value of an argument whose bytes the callee reads and whose
    /// allocations it never does.
    fn requireBoundBytes(self: *Certifier, state: *const State, local: LIR.LocalId) CertifyError!ValueId {
        if (!self.isRc(local)) return no_value;
        const value = state.valueOf(local);
        if (value == no_value) return self.fail("use of unbound demand hole argument {d}", .{@backingInt(local)});
        return value;
    }

    /// The allocations a value holding a demand hole names may already be
    /// released, so no counted value may be read out of one.
    fn rejectHoleRead(self: *Certifier, target: LIR.LocalId, source: LIR.LocalId) CertifyError!void {
        if (!self.isRc(target) or !self.layouts.layoutHoldsHole(self.store.getLocal(source).layout_idx)) return;
        self.diag.context_local = source;
        self.diag.context_proc = self.current_proc;
        self.diag.context_stmt = self.current_stmt;
        return self.fail("refcounted local {d} was read out of local {d}, which holds a demand hole", .{ @backingInt(target), @backingInt(source) });
    }

    /// Whether a call reads none of the refcounted slots of its argument
    /// `arg` at a position with a read-slot row. Such a position reads only
    /// the argument's inline bytes, like a scalar field read, so it needs the
    /// argument's representation rather than a live unit (design.md "Borrowed
    /// Read Slots").
    fn readsOnlyRepresentation(self: *Certifier, reads: ReadSlots, arg: LIR.LocalId) Allocator.Error!bool {
        if (!self.isRc(arg) or !self.isInlineAggregateRepresentation(arg)) return false;
        const fields = arc_dismantle.ProductFields.of(self.store, self.layouts, arg) orelse return false;
        var slots = std.ArrayList(layout_mod.Store.RcSlot).empty;
        defer slots.deinit(self.allocator);
        try fields.appendRcSlots(self.allocator, &slots);
        for (slots.items) |slot| if (reads.has(self.store, slot.slot)) return false;
        return true;
    }

    /// The read-slot row of `call`'s position `index`, in the slots of its
    /// argument there, or null when the callee may read every slot or the
    /// argument has more slots than a row counts.
    fn directReadSlots(self: *Certifier, call: *const DirectCall, index: usize) ?u64 {
        const reads = self.sigs.paramReadSlots(call.proc, index) orelse return null;
        const slots = arc_read_slots.ParamSlots.of(self.store, self.layouts, call, index) orelse return null;
        return slots.read(self.store, reads);
    }

    /// A borrowed call position lends the callee the stored units of every
    /// slot it may read: `read_slots`, or every slot when null. A slot whose
    /// unit the caller has already taken must be one the callee never reads
    /// (design.md "Borrowed Read Slots").
    fn requireLentSlotsHeld(
        self: *Certifier,
        state: *State,
        arg: LIR.LocalId,
        value: ValueId,
        read_slots: ?u64,
        position: usize,
    ) CertifyError!void {
        if (value == no_value) return;
        const count = if (arc_dismantle.ProductFields.of(self.store, self.layouts, arg)) |fields|
            fields.slotCount()
        else
            self.layouts.ownershipSlotCount(self.store.getLocal(arg).layout_idx);
        if (count == 0) return;
        try self.settleNegativeClaims(state);
        const no_shell = self.store.getU32Span(.empty());
        for (0..count) |index| {
            const slot: u32 = @intCast(index);
            if (read_slots) |slots| {
                if (slot < 64 and (slots >> @intCast(slot)) & 1 == 0) continue;
            }
            if (try self.slotsReadable(state, value, .{ .first = slot, .count = 1 }, no_shell)) continue;
            self.diag.context_local = arg;
            self.diag.context_proc = self.current_proc;
            self.diag.context_stmt = self.current_stmt;
            return self.fail(
                "borrowed call position {d} may read slot {d} of local {d} after its stored unit was taken",
                .{ position, slot, @backingInt(arg) },
            );
        }
    }

    /// Each read-slot row of the current signature names every refcounted
    /// slot its parameter's body reads: the slots of each field it reads,
    /// and the read slots of each position it forwards the parameter to,
    /// which no callee lends back. A product read out of the parameter is
    /// followed as the parameter is, within the slots it holds. A list field
    /// read copies only the field's saved descriptor, so the list it binds
    /// reads the field's slots wherever it is used for more than that
    /// representation. Any other use of the parameter or of a part of it may
    /// read every slot the part holds.
    fn certifyReadSlotRows(self: *Certifier, proc: LIR.LirProcSpec, proc_stmts: []const LIR.CFStmtId) CertifyError!void {
        const rows = self.sigs.readSlotsOf(self.current_proc);
        if (rows.len == 0) return;
        const params = self.store.getLocalSpan(proc.args);
        var parts = std.AutoHashMapUnmanaged(u32, ParamPart).empty;
        defer parts.deinit(self.allocator);
        var list_reads = std.AutoHashMapUnmanaged(u32, u64).empty;
        defer list_reads.deinit(self.allocator);
        for (rows) |row| {
            if (row.position >= GuardedList.borrowLen(params)) return self.fail("read-slot row named absent parameter position {d}", .{row.position});
            const param = GuardedList.at(params, row.position);
            if (arc_read_slots.trackedSlotCount(self.store, self.layouts, param) == null) {
                return self.fail("read-slot row named parameter position {d}, which is no tracked product", .{row.position});
            }
            const refcounted = try arc_read_slots.refcountedSlots(self.allocator, self.store, self.layouts, param);
            parts.clearRetainingCapacity();
            try parts.put(self.allocator, @backingInt(param), .{ .slots = ~@as(u64, 0), .first = 0 });
            while (true) {
                var changed = false;
                for (proc_stmts) |stmt_id| {
                    const stmt = self.store.getCFStmtImmediate(stmt_id);
                    if (stmt.* != .assign_ref) continue;
                    const assign = stmt.assign_ref;
                    const source = parts.get(@backingInt(assign.op.source)) orelse continue;
                    const read = self.partRead(source, assign, row.position) orelse continue;
                    const entry = try parts.getOrPut(self.allocator, @backingInt(assign.target));
                    if (!entry.found_existing) {
                        entry.value_ptr.* = read;
                    } else {
                        const merged = entry.value_ptr.merge(read);
                        if (std.meta.eql(merged, entry.value_ptr.*)) continue;
                        entry.value_ptr.* = merged;
                    }
                    changed = true;
                }
                if (!changed) break;
            }
            // A list field read out of the struct copies only the field's
            // saved descriptor. The list reads the field's slots where it is
            // used for more than that representation.
            list_reads.clearRetainingCapacity();
            while (true) {
                var added = false;
                for (proc_stmts) |stmt_id| {
                    const stmt = self.store.getCFStmtImmediate(stmt_id);
                    if (stmt.* != .assign_ref) continue;
                    const assign = stmt.assign_ref;
                    if (!self.isListRepresentation(assign.target)) continue;
                    const slots: u64 = if (assign.op.kind == .field and parts.contains(@backingInt(assign.op.source)))
                        parts.get(@backingInt(assign.op.source)).?.held(arc_read_slots.fieldSlots(self.store, self.layouts, assign.op.source, assign.op.index, assign.target))
                    else if (list_reads.get(@backingInt(assign.op.source))) |source_slots| switch (assign.op.kind) {
                        .local, .list_reinterpret, .nominal => source_slots,
                        .field, .discriminant, .tag_payload, .tag_payload_struct => continue,
                    } else continue;
                    const entry = try list_reads.getOrPut(self.allocator, @backingInt(assign.target));
                    if (!entry.found_existing) entry.value_ptr.* = 0;
                    if (entry.value_ptr.* | slots == entry.value_ptr.*) continue;
                    entry.value_ptr.* |= slots;
                    added = true;
                }
                if (!added) break;
            }
            for (proc_stmts) |stmt_id| {
                self.current_stmt = stmt_id;
                const stmt = self.store.getCFStmtImmediate(stmt_id).*;
                const read: u64 = switch (stmt) {
                    .assign_ref => |assign| blk: {
                        if (list_reads.get(@backingInt(assign.op.source))) |slots| {
                            break :blk switch (assign.op.kind) {
                                .local, .list_reinterpret, .nominal => if (self.isListRepresentation(assign.target)) 0 else slots,
                                .field, .discriminant, .tag_payload, .tag_payload_struct => slots,
                            };
                        }
                        const source = parts.get(@backingInt(assign.op.source)) orelse continue;
                        // The target is followed in its own right.
                        if (self.partRead(source, assign, row.position) != null) continue;
                        break :blk switch (assign.op.kind) {
                            .field => if (self.isListRepresentation(assign.target)) 0 else source.held(self.viewReadSlots(assign, row.position)),
                            .local, .discriminant, .tag_payload, .tag_payload_struct, .list_reinterpret, .nominal => source.slots,
                        };
                    },
                    .assign_call => |*call| blk: {
                        const args = self.store.getLocalSpan(call.args);
                        const callee_sig = self.sigs.get(call.proc);
                        var read: u64 = 0;
                        for (0..GuardedList.borrowLen(args)) |position| {
                            const arg = GuardedList.at(args, position);
                            if (list_reads.get(@backingInt(arg))) |slots| read |= slots;
                            const part = parts.get(@backingInt(arg)) orelse continue;
                            const bit = arc_sig.paramBit(position) orelse {
                                read |= part.slots;
                                continue;
                            };
                            const lent_back = callee_sig.ret_mode == .borrowed and (callee_sig.ret_lenders & bit) != 0;
                            read |= if (lent_back) part.slots else if (self.directReadSlots(call, position)) |slots| part.held(slots) else part.slots;
                        }
                        break :blk read;
                    },
                    .assign_low_level => |assign| blk: {
                        const args = self.store.getLocalSpan(assign.args);
                        const consumes = self.store.stmtRow(assign.rc_effect).consume_args;
                        const representation = assign.op.representationArgs() & ~consumes;
                        var read: u64 = 0;
                        for (0..GuardedList.borrowLen(args)) |position| {
                            const arg = GuardedList.at(args, position);
                            if (parts.get(@backingInt(arg))) |part| read |= part.slots;
                            const slots = list_reads.get(@backingInt(arg)) orelse continue;
                            const representation_only = position < 64 and
                                (representation & (@as(u64, 1) << @intCast(position))) != 0;
                            if (!representation_only) read |= slots;
                        }
                        break :blk read;
                    },
                    .dyn => |dyn| blk: {
                        // Counting one field in its slot reads that field.
                        const op = self.store.stmtRow(dyn.data);
                        if (op == .count_field) if (parts.get(@backingInt(op.count_field.base))) |part| {
                            const base_local = op.count_field.base;
                            break :blk part.held(arc_read_slots.fieldSlots(self.store, self.layouts, base_local, op.count_field.field, base_local));
                        };
                        break :blk PartMention.readBy(self.store, stmt, &parts, &list_reads);
                    },
                    .init_uninitialized,
                    .assign_literal,
                    .assign_call_erased,
                    .assign_packed_erased_fn,
                    .assign_list,
                    .assign_struct,
                    .assign_tag,
                    .store_struct,
                    .store_tag,
                    .set_local,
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
                    => PartMention.readBy(self.store, stmt, &parts, &list_reads),
                };
                if (read & refcounted & ~row.slots != 0) {
                    return self.fail("parameter position {d} reads refcounted slots its read-slot row omits", .{row.position});
                }
            }
        }
    }

    /// Slots of a parameter that a binding holds: the parameter itself, an
    /// alias of it, or a product read out of it.
    const ParamPart = struct {
        slots: u64,
        /// The first of them, or null when the binding holds different parts
        /// on different paths, so that every use reads all of `slots`.
        first: ?u32,

        /// The parameter's slots that `own`, a set of the binding's, names.
        fn held(self: ParamPart, own: u64) u64 {
            const first = self.first orelse return self.slots;
            return std.math.shl(u64, own, first) & self.slots;
        }

        fn merge(self: ParamPart, other: ParamPart) ParamPart {
            return .{ .slots = self.slots | other.slots, .first = if (self.first == other.first) self.first else null };
        }
    };

    /// What `assign`, a read of `source`, leaves in its target, when the
    /// target is a product whose own uses decide what the read reads: an alias
    /// of the source, or a field of it that no recursion box holds. Null for
    /// any other read. The slots an owned view's shell names as absent are
    /// not part of it.
    fn partRead(self: *const Certifier, source: ParamPart, assign: @FieldType(LIR.CFStmt, "assign_ref"), position: usize) ?ParamPart {
        switch (assign.op.kind) {
            .local => return if (arc_read_slots.sameSlots(self.store, assign.target, assign.op.source)) source else null,
            .field => {
                const first = source.first orelse return null;
                const field = arc_dismantle.ProductFields.of(self.store, self.layouts, assign.op.source).?;
                if (field.at(assign.op.index).boxable) return null;
                const count = arc_read_slots.trackedSlotCount(self.store, self.layouts, assign.target) orelse return null;
                if (count != @popCount(arc_read_slots.fieldSlots(self.store, self.layouts, assign.op.source, assign.op.index, assign.target))) return null;
                return .{ .slots = source.held(self.viewReadSlots(assign, position)), .first = first + field.slotBase(assign.op.index) };
            },
            .discriminant, .tag_payload, .tag_payload_struct, .list_reinterpret, .nominal => return null,
        }
    }

    /// The slots of its source, part of a parameter at `position`, that the
    /// field read `assign` reads. An owned parameter's unread slots start out claimed, so a view
    /// of a field holding some of them, whose shell names them, can only be
    /// read for the others.
    fn viewReadSlots(self: *const Certifier, assign: @FieldType(LIR.CFStmt, "assign_ref"), position: usize) u64 {
        const read = arc_read_slots.fieldSlots(self.store, self.layouts, assign.op.source, assign.op.index, assign.target);
        if (self.current_sig.paramMode(position) != .owned) return read;
        const first = arc_dismantle.ProductFields.of(self.store, self.layouts, assign.op.source).?.slotBase(assign.op.index);
        const shell = self.store.getU32Span(self.store.stmtRowOrDefault(assign.extra).residual_shell_absent_fields);
        var absent: u64 = 0;
        for (0..shell.len) |index| absent |= @as(u64, 1) << @intCast(first + GuardedList.at(shell, index));
        return read & ~absent;
    }

    /// The slots a statement reads through the parts of a parameter and the
    /// lists read out of its fields.
    const PartMention = struct {
        parts: *const std.AutoHashMapUnmanaged(u32, ParamPart),
        list_reads: *const std.AutoHashMapUnmanaged(u32, u64),
        read: u64 = 0,

        fn readBy(
            store: *const LirStore,
            stmt: LIR.CFStmt,
            parts: *const std.AutoHashMapUnmanaged(u32, ParamPart),
            list_reads: *const std.AutoHashMapUnmanaged(u32, u64),
        ) u64 {
            var mention = PartMention{ .parts = parts, .list_reads = list_reads };
            body_clone.forEachStmtRead(store, stmt, &mention, note);
            return mention.read;
        }

        fn note(self: *PartMention, local: LIR.LocalId) void {
            if (self.parts.get(@backingInt(local))) |part| self.read |= part.slots;
            if (self.list_reads.get(@backingInt(local))) |slots| self.read |= slots;
        }
    };

    /// An RC-bearing projection read observes the stored unit behind the
    /// projected field. Once a take has spent that unit on this path (settled,
    /// or pending settlement from an aggregate move), the field's bytes no
    /// longer denote a unit this value holds, so reading them again is
    /// invalid unless another unit of the container still holds the field.
    fn requireFieldUntaken(
        self: *Certifier,
        state: *State,
        read_container: ValueId,
        source: LIR.LocalId,
        target: LIR.LocalId,
        projection: arc_dismantle.Projection,
        shell: anytype,
    ) CertifyError!void {
        if (try self.isFieldUntaken(state, read_container, target, projection, shell)) return;
        self.diag.context_local = source;
        self.diag.context_proc = self.current_proc;
        self.diag.context_stmt = self.current_stmt;
        return self.fail(
            "refcounted read into local {d} through local {d} after the field's stored unit was taken",
            .{ @backingInt(target), @backingInt(source) },
        );
    }

    fn isFieldUntaken(
        self: *Certifier,
        state: *State,
        read_container: ValueId,
        target: LIR.LocalId,
        projection: arc_dismantle.Projection,
        shell: anytype,
    ) CertifyError!bool {
        try self.settleNegativeClaims(state);
        const fields = arc_dismantle.ProductFields.of(self.store, self.layouts, self.values.items[read_container].origin);
        return self.slotsReadable(state, read_container, if (fields) |product| .{
            .first = product.slotBase(projection.first),
            .count = self.layouts.ownershipSlotCount(self.store.getLocal(target).layout_idx),
        } else .{ .first = 0, .count = 1 }, shell);
    }

    /// Whether a unit still holds each refcounted slot in `slots` of
    /// `value`, except the ones `shell` names, counted from the range's
    /// start: a view may copy slots already given away when its residual
    /// shell names them.
    ///
    /// The unit is the value's own, or one of whatever the value was read out
    /// of or borrows from. A borrowed product whose fields are raised one by
    /// one (`supplyContainerUnit`) holds units of its own that miss slots its
    /// lender still holds.
    fn slotsReadable(self: *Certifier, state: *State, value: ValueId, slots: SlotRange, shell: anytype) CertifyError!bool {
        var container = value;
        var range = slots;
        var steps: usize = 0;
        while (true) : (steps += 1) {
            if (steps > self.values.items.len) return self.fail("struct view chain contained a cycle", .{});
            if (self.viewParent(state, container) orelse self.unionViewParent(state, container)) |view| {
                range.first += view.first;
                container = view.parent;
                continue;
            }
            if (state.claimsOf(container).isEmpty()) return true;
            if (try self.ownUnitsHold(state, container, range, shell)) return true;
            const balance = state.balanceOf(container);
            if (balance < 1 or state.conditionalConditionOf(container) != null) return false;
            const info = self.values.items[container];
            if (info.payload_source == no_value) {
                if (info.always_live) return true;
                for (info.lenders) |lender| if (!try self.valueIsLive(state, lender)) return false;
                return info.lenders.len != 0;
            }
            if (balance == 1 and try self.parentUnit(state, container, null, try self.valueWalkScratch(), null, .observe)) return true;
            if (info.payload_projection.isNone() or !try self.valueIsLive(state, info.payload_source)) return false;
            container = info.payload_source;
            if (arc_dismantle.ProductFields.of(self.store, self.layouts, self.values.items[container].origin)) |fields| {
                range.first += fields.slotBase(info.payload_projection.first);
            } else {
                // A tag union holds its payload in one unit.
                range = .{ .first = 0, .count = 1 };
            }
        }
    }

    /// Whether one of `container`'s own units holds each refcounted slot in
    /// `range` that `shell` does not name (`slotsReadable`). A claimed
    /// container keeps a conceptual unit even when its explicit balance is
    /// zero.
    fn ownUnitsHold(self: *Certifier, state: *const State, container: ValueId, range: SlotRange, shell: anytype) CertifyError!bool {
        const container_layout = self.layouts.getLayout(self.store.getLocal(self.values.items[container].origin).layout_idx);
        const units: u32 = @intCast(@max(state.balanceOf(container), 1));
        switch (container_layout.tag) {
            .struct_, .dynamic => {
                const required = try self.requiredClaims(container) orelse return true;
                var slot = range.first;
                while (slot < range.first + range.count) : (slot += 1) {
                    if (!required.contains(slot)) continue;
                    if (state.claimCount(container, slot) < units) continue;
                    var listed = false;
                    for (0..shell.len) |index| {
                        if (GuardedList.at(shell, index) == slot - range.first) listed = true;
                    }
                    if (!listed) return false;
                }
                return true;
            },
            .tag_union => return state.claimCount(container, 0) < units,
            .scalar,
            .box,
            .box_of_zst,
            .list,
            .list_of_zst,
            .closure,
            .erased_callable,
            .zst,
            .hole,
            .ptr,
            => return true,
        }
    }

    fn validateResidualShellFields(
        self: *Certifier,
        state: *const State,
        assign: @FieldType(LIR.CFStmt, "assign_ref"),
    ) CertifyError!void {
        const absent_fields = self.store.getU32Span(self.store.stmtRowOrDefault(assign.extra).residual_shell_absent_fields);
        const source = switch (assign.op.kind) {
            .local => assign.op.source,
            .field => {
                // A view's shell names refcounted slots of its own layout (a
                // tag union's one slot is slot 0); the read itself checks
                // them against the claims of the container it views.
                if (absent_fields.len == 0) return;
                const target_layout = self.store.getLocal(assign.target).layout_idx;
                if (!self.isRc(assign.target) or !self.isShellLayout(target_layout)) {
                    return self.fail("residual-shell field metadata attached to a field read that is no struct or tag union", .{});
                }
                const required = try self.requiredClaimsForLayout(target_layout) orelse ClaimSet{};
                for (0..absent_fields.len) |index| {
                    const slot = GuardedList.at(absent_fields, index);
                    if (!required.contains(slot)) {
                        return self.fail("residual-shell metadata names non-RC or absent field {d}", .{slot});
                    }
                    for (0..index) |earlier| {
                        if (GuardedList.at(absent_fields, earlier) == slot) {
                            return self.fail("residual-shell metadata repeats field {d}", .{slot});
                        }
                    }
                }
                return;
            },
            .discriminant,
            .tag_payload,
            .tag_payload_struct,
            .list_reinterpret,
            .nominal,
            => {
                if (absent_fields.len != 0) {
                    return self.fail("residual-shell field metadata attached to a non-local alias", .{});
                }
                return;
            },
        };
        const target_layout = self.store.getLocal(assign.target).layout_idx;
        const source_layout = self.store.getLocal(source).layout_idx;
        const source_layout_value = self.layouts.getLayout(source_layout);
        if (!self.isRc(source) or !self.isRc(assign.target) or target_layout != source_layout or !self.isShellLayout(source_layout)) {
            if (absent_fields.len != 0) {
                return self.fail("residual-shell field metadata attached to a layout-changing alias or one that is no struct or tag union", .{});
            }
            return;
        }
        if (source_layout_value.tag == .tag_union) {
            // An alias of a tag union view whose slot its container gave
            // away names that one slot. The alias shares the view's value,
            // which the view's own read already checked.
            if (absent_fields.len == 0) return;
            if (absent_fields.len != 1 or GuardedList.at(absent_fields, 0) != 0) {
                return self.fail("residual-shell metadata of a tag union alias names other than its one slot", .{});
            }
            return;
        }

        const source_value = state.valueOf(source);
        if (source_value == no_value) {
            if (absent_fields.len != 0) {
                return self.fail("residual-shell field metadata named an unbound source", .{});
            }
            return;
        }
        const required = try self.requiredClaims(source_value) orelse ClaimSet{};
        var observed: ClaimSet = .{};
        for (0..absent_fields.len) |index| {
            const field_index = GuardedList.at(absent_fields, index);
            const field: u32 = field: {
                if (std.math.cast(u32, field_index)) |field| if (required.contains(field)) break :field field;
                return self.fail("residual-shell metadata names non-RC or absent field {d}", .{field_index});
            };
            if (observed.contains(field)) {
                return self.fail("residual-shell metadata repeats field {d}", .{field_index});
            }
            observed = try observed.withField(self.state_arena.allocator(), field);
        }

        // The certifier's field claims settle lazily at consumption and are
        // shared by every alias of one ValueId. They are therefore not the
        // path-local residual snapshot attached to this particular binding;
        // ARC's solved plan is the authority for partial masks. Once the
        // whole value is dead, however, every RC field must be absent.
        if (!try self.valueIsLive(state, source_value) and !observed.eql(required)) {
            return self.fail("released struct representation is missing exact residual-shell metadata", .{});
        }
    }

    fn bindLocalAlias(self: *Certifier, state: *State, target: LIR.LocalId, source: LIR.LocalId) CertifyError!void {
        const target_layout = self.store.getLocal(target).layout_idx;
        const source_layout = self.store.getLocal(source).layout_idx;
        const source_value = if (self.isRc(source) and target_layout == source_layout and self.isInlineAggregateRepresentation(source))
            try self.requireAggregateRepresentation(state, source)
        else if (self.isListRepresentation(source) and self.isListRepresentation(target))
            try self.requireListRepresentation(state, source)
        else
            try self.requireLive(state, source);
        if (!self.isRc(target)) return;
        if (source_value == no_value) {
            self.diag.context_local = source;
            self.diag.context_proc = self.current_proc;
            self.diag.context_stmt = self.current_stmt;
            return self.fail(
                "reinterpret into refcounted local {d} from non-refcounted source {d}",
                .{ @backingInt(target), @backingInt(source) },
            );
        }
        try state.bindValue(target, source_value);
    }

    fn bindSameValue(self: *Certifier, state: *State, target: LIR.LocalId, source: LIR.LocalId) CertifyError!void {
        const source_value = if (self.isListRepresentation(source) and self.isListRepresentation(target))
            try self.requireListRepresentation(state, source)
        else
            try self.requireLive(state, source);
        if (!self.isRc(target)) return;
        if (source_value == no_value) {
            self.diag.context_local = source;
            self.diag.context_proc = self.current_proc;
            self.diag.context_stmt = self.current_stmt;
            return self.fail(
                "reinterpret into refcounted local {d} from non-refcounted source {d}",
                .{ @backingInt(target), @backingInt(source) },
            );
        }
        try state.bindValue(target, source_value);
    }

    fn applyRelease(self: *Certifier, state: *State, local: LIR.LocalId) CertifyError!void {
        if (!self.isRc(local)) {
            return self.fail("release of non-refcounted local {d}", .{@backingInt(local)});
        }
        const value = state.valueOf(local);
        if (value == no_value) {
            self.diag.context_local = local;
            self.diag.context_proc = self.current_proc;
            return self.fail("release of unbound local {d}", .{@backingInt(local)});
        }
        if (!state.claimsOf(value).isEmpty()) {
            if (try self.consumeIntactSurplusUnit(state, value, null)) return;
            self.diag.context_local = local;
            self.diag.context_proc = self.current_proc;
            return self.fail("whole release of partially dismantled local {d}", .{@backingInt(local)});
        }
        if (state.balanceOf(value) < 1) {
            if (try self.tryClaim(state, value)) return;
            self.diag.context_local = local;
            self.diag.context_proc = self.current_proc;
            return self.fail("release of local {d} without an ownership unit", .{@backingInt(local)});
        }
        try state.addBalance(value, -1);
    }

    /// No outgoing address may name bytes in the dead frame or a released carry.
    fn checkFrameCall(self: *Certifier, plan: LIR.FrameCall, call: anytype) error{Certification}!void {
        const caller = self.store.getProcSpecImmediate(self.current_proc);
        const callee = self.store.getProcSpecImmediate(call.proc);
        if (callee.takesTailCarry() != (plan != .forward) or (plan == .transfer and !caller.takesTailCarry()))
            return self.fail("frame call {s} disagrees with carry ABI", .{@tagName(plan)});
        if (plan == .relocate) return;
        const args = self.store.getLocalSpan(call.args);
        const params = self.store.getLocalSpan(callee.args);
        for (0..params.len) |i| {
            if (self.store.localDyn(GuardedList.at(params, i)) == null) continue;
            const arg = GuardedList.at(args, i);
            const dyn = self.store.localDyn(arg);
            if (dyn == null or dyn.?.storage != .param or (caller.takesTailCarry() and plan != .transfer))
                return self.fail("frame call forwards local {d} without its storage", .{@backingInt(arg)});
        }
    }

    fn applyCall(
        self: *Certifier,
        state: *State,
        target: LIR.LocalId,
        direct: ?*const DirectCall,
        callee_sig: arc_sig.RcSig,
        args: LIR.LocalSpan,
        next: LIR.CFStmtId,
    ) CertifyError!void {
        const arg_locals = self.store.getLocalSpan(args);
        // The certifier follows only outcomes that come back, so it never
        // enters an arm for a variant the callee never returns.
        const outcomes = arc_sig.returnedOutcomes(self.sigs.outcomesOf(callee_sig));
        var restitutable_mask: arc_sig.ParamMask = 0;
        for (outcomes) |outcome| restitutable_mask |= outcome.restituted_params;
        if (outcomes.len != 0 and callee_sig.ret_mode != .owned) {
            return self.fail("outcome-conditioned call returned a borrow", .{});
        }

        var arg_values_buffer: [arc_sig.tracked_param_count]ValueId = undefined;
        var receipts_buffer = @as([arc_sig.tracked_param_count]RestitutionReceipt, @splat(.{}));
        // Owned arguments are checked here and consumed below; borrowed
        // arguments are checked only after every owned unit has moved into
        // the callee, because the callee may end an owned argument's value
        // while it still reads its borrowed ones.
        for (0..GuardedList.borrowLen(arg_locals)) |index| {
            if (callee_sig.paramMode(index) != .owned) continue;
            const arg = GuardedList.at(arg_locals, index);
            const reads = try self.requireReadSlots(direct, index);
            const value = if (reads != null and try self.readsOnlyRepresentation(reads.?, arg))
                try self.requireAggregateRepresentation(state, arg)
            else
                try self.requireLive(state, arg);
            if (index < arg_values_buffer.len) arg_values_buffer[index] = value;
        }
        if (restitutable_mask != 0) {
            for (0..@min(GuardedList.borrowLen(arg_locals), arc_sig.tracked_param_count)) |position| {
                const bit = arc_sig.paramBit(position).?;
                if ((restitutable_mask & bit) == 0) continue;
                // A borrowed position is rejected as a restitution below.
                if (callee_sig.paramMode(position) != .owned) continue;
                // Two positions may name one value: each spent one of its
                // units, and each receipt hands exactly that unit back.
                if (!self.isRc(GuardedList.at(arg_locals, position))) receipts_buffer[position].unitless = true;
            }
        }

        for (0..GuardedList.borrowLen(arg_locals)) |index| {
            const arg = GuardedList.at(arg_locals, index);
            if (!self.isRc(arg)) continue;
            if (callee_sig.paramMode(index) != .owned) continue;
            const value = if (index < arg_values_buffer.len)
                arg_values_buffer[index]
            else
                state.valueOf(arg);
            const bit = arc_sig.paramBit(index);
            if (try self.requireReadSlots(direct, index)) |reads| {
                if (bit != null and (restitutable_mask & bit.?) != 0) {
                    return self.fail("outcome restitution named position {d}, which its callee does not receive whole", .{index});
                }
                try self.consumeReadSlots(state, value, arg, reads);
            } else if (bit != null and (restitutable_mask & bit.?) != 0) {
                var mutations = std.ArrayList(OwnershipMutation).empty;
                defer mutations.deinit(self.allocator);
                try self.consumeUnitRecording(state, value, arg, &mutations);
                receipts_buffer[index] = .{
                    .value = value,
                    .mutations = try self.lender_arena.allocator().dupe(OwnershipMutation, mutations.items),
                };
            } else {
                try self.consumeUnit(state, value, arg);
            }
        }
        // Positions past the tracked count are always owned.
        for (0..@min(GuardedList.borrowLen(arg_locals), arg_values_buffer.len)) |index| {
            if (callee_sig.paramMode(index) != .borrowed) continue;
            const arg = GuardedList.at(arg_locals, index);
            if (direct) |call| if (self.paramHoldsHole(call.proc, index)) {
                arg_values_buffer[index] = try self.requireBoundBytes(state, arg);
                continue;
            };
            const reads = try self.requireReadSlots(direct, index);
            arg_values_buffer[index] = if (reads != null and try self.readsOnlyRepresentation(reads.?, arg))
                try self.requireAggregateRepresentation(state, arg)
            else
                try self.requireLive(state, arg);
            if (!self.isRc(arg)) continue;
            try self.requireLentSlotsHeld(
                state,
                arg,
                arg_values_buffer[index],
                if (direct) |call| self.directReadSlots(call, index) else null,
                index,
            );
        }

        var target_value: ValueId = no_value;
        if (self.isRc(target)) {
            switch (callee_sig.ret_mode) {
                .owned => target_value = try self.bindFresh(state, target, 1, &.{}),
                .borrowed => {
                    var lenders_buffer: [arc_sig.tracked_param_count]ValueId = undefined;
                    var lender_count: usize = 0;
                    for (0..GuardedList.borrowLen(arg_locals)) |index| {
                        const arg = GuardedList.at(arg_locals, index);
                        const bit = arc_sig.paramBit(index) orelse break;
                        if ((callee_sig.ret_lenders & bit) == 0) continue;
                        if (!self.isRc(arg)) continue;
                        const value = arg_values_buffer[index];
                        if (value == no_value) continue;
                        lenders_buffer[lender_count] = value;
                        lender_count += 1;
                    }
                    // A borrowed return with no lender is an immortal value.
                    target_value = if (lender_count == 0)
                        try self.bindImmortal(state, target, 0)
                    else
                        try self.bindFresh(state, target, 0, lenders_buffer[0..lender_count]);
                },
            }
        }
        if (outcomes.len != 0) {
            if (target_value == no_value) {
                if (restitutable_mask == 0) return;
                return self.fail("outcome-conditioned call result was not reference-counted", .{});
            }
            const receipt_len = @min(GuardedList.borrowLen(arg_locals), arc_sig.tracked_param_count);
            for (outcomes) |outcome| {
                var bits = outcome.restituted_params;
                while (bits != 0) {
                    const position: usize = @intCast(@ctz(bits));
                    const bit = arc_sig.paramBit(position).?;
                    bits &= ~bit;
                    if (position >= receipt_len or
                        callee_sig.paramMode(position) != .owned or
                        (receipts_buffer[position].value == no_value and !receipts_buffer[position].unitless))
                    {
                        return self.fail("outcome restitution named unavailable owned argument position {d}", .{position});
                    }
                }
            }
            const receipts = try self.lender_arena.allocator().dupe(
                RestitutionReceipt,
                receipts_buffer[0..receipt_len],
            );
            const refinement = try arc_solve.findOutcomeRefinement(self.allocator, self.store, self.layouts, target, next, callee_sig.outcomes, null);
            if (refinement) |switch_stmt| {
                // A unit only some outcomes of the default arm hand back is
                // lost on the paths that do.
                const branches = self.store.getCFSwitchBranches(self.store.getCFStmtImmediate(switch_stmt).switch_stmt.branches);
                var conflict = arc_sig.defaultOutcomeConflict(outcomes, branches);
                while (conflict != 0) : (conflict &= conflict - 1) {
                    const position: usize = @ctz(conflict);
                    if (!receipts[position].unitless) {
                        return self.fail("outcomes reaching one switch arm disagree on returning argument position {d}", .{position});
                    }
                }
            } else if (self.current_sig.outcomes.isEmpty() or !self.returnsResult(target, next)) {
                for (receipts, 0..) |receipt, position| {
                    if ((restitutable_mask & arc_sig.paramBit(position).?) != 0 and !receipt.unitless) {
                        return self.fail("no switch refines the outcome that returns argument position {d}", .{position});
                    }
                }
            }
            const info = &self.values.items[target_value];
            info.call_outcomes = callee_sig.outcomes;
            info.call_restitution = receipts;
            info.call_refinement = refinement;
        }
    }

    fn applyLowLevel(self: *Certifier, state: *State, assign: anytype) CertifyError!void {
        if (assign.op.deadLenderArg() != null) {
            return self.fail("post-ARC LIR retained a consuming {s} instead of explicit RC statements", .{@tagName(assign.op)});
        }
        const arg_locals = self.store.getLocalSpan(assign.args);

        if (assign.op == .erased_capture_take) {
            const proc = self.store.getProcSpecImmediate(self.current_proc);
            if ((proc.abi != .erased_callable and proc.abi != .erased_record) or GuardedList.borrowLen(arg_locals) != 2 or
                proc.erased_capture_arg.get() != GuardedList.at(arg_locals, 0) or
                proc.erased_reuse_arg.get() != GuardedList.at(arg_locals, 1) or !self.isRc(assign.target))
                return self.fail("erased capture take must acquire the executing worker's refcounted captures", .{});
        }

        // The masks in an `RcEffect` row name argument positions, but the row
        // is written next to the op's name, not its signature. A bit above the
        // real argument count names nothing: the ownership it describes is
        // dropped instead of applied. This is the one place where a row and the
        // arguments it talks about are both in hand.
        if (rc_effect_rules.maskExceedsArgCount(self.store.stmtRow(assign.rc_effect), GuardedList.borrowLen(arg_locals))) |position| {
            return self.fail(
                "low-level op {s} has an RcEffect mask naming argument {d}, but it takes {d} arguments",
                .{ @tagName(assign.op), position, GuardedList.borrowLen(arg_locals) },
            );
        }

        var arg_values_buffer: [64]ValueId = undefined;
        const consumes = self.store.stmtRow(assign.rc_effect).consume_args;
        // Settle the consumed units first. A payload borrow needs a live
        // lender even after the op has taken everything it is owed.
        var remaining = consumes;
        while (remaining != 0) : (remaining &= remaining - 1) {
            const index = @ctz(remaining);
            const arg = GuardedList.at(arg_locals, index);
            const value = try self.requireLive(state, arg);
            arg_values_buffer[index] = value;
            if (self.isRc(arg)) try self.consumeUnit(state, value, arg);
        }
        for (0..GuardedList.borrowLen(arg_locals)) |index| {
            if (index < 64 and consumes & (@as(u64, 1) << @intCast(index)) != 0) continue;
            const arg = GuardedList.at(arg_locals, index);
            // Only a closed list's inline header outlives its buffer; a
            // dynamic list operand is read through its address.
            const representation_only = index < 64 and (assign.op.representationArgs() & (@as(u64, 1) << @as(u6, @intCast(index)))) != 0 and
                self.isListRepresentation(arg);
            const value = if (representation_only) try self.requireListRepresentation(state, arg) else try self.requireLive(state, arg);
            if (index < arg_values_buffer.len) arg_values_buffer[index] = value;
        }

        var target_value: ValueId = no_value;
        if (self.isRc(assign.target)) {
            if (self.store.stmtRow(assign.rc_effect).retain_result) {
                // The result reads payload data out of the op's refcounted
                // arguments; it borrows until the trailing incref lands. When
                // the row names the arguments the result borrows, only those
                // lend: a string cut borrows the string it cuts, not the
                // prefix it compared against.
                const borrows = self.store.stmtRow(assign.rc_effect).result_borrows_args;
                var lenders_buffer: [64]ValueId = undefined;
                var lender_count: usize = 0;
                for (0..GuardedList.borrowLen(arg_locals)) |index| {
                    const arg = GuardedList.at(arg_locals, index);
                    if (index >= lenders_buffer.len) break;
                    if (!self.isRc(arg)) continue;
                    if (borrows != 0 and (borrows & (@as(u64, 1) << @as(u6, @intCast(index)))) == 0) continue;
                    lenders_buffer[lender_count] = arg_values_buffer[index];
                    lender_count += 1;
                }
                if (lender_count == 0) {
                    // The payload source is implicit (the executing frame's
                    // capture environment); it is live for the whole call.
                    target_value = try self.newValue(assign.target, &.{}, true);
                    try state.bindValue(assign.target, target_value);
                } else {
                    target_value = try self.bindFresh(state, assign.target, 0, lenders_buffer[0..lender_count]);
                }
            } else {
                target_value = try self.bindFresh(state, assign.target, 1, &.{});
            }
        }

        // Retained positions are stored inside the result; the trailing
        // incref restores the unit the op moved into its result.
        for (0..GuardedList.borrowLen(arg_locals)) |index| {
            const arg = GuardedList.at(arg_locals, index);
            if (index >= 64) break;
            if (!self.isRc(arg)) continue;
            const bit = @as(u64, 1) << @as(u6, @intCast(index));
            if ((self.store.stmtRow(assign.rc_effect).retain_args & bit) == 0) continue;
            try self.consumeIntoHolder(state, arg_values_buffer[index], target_value);
        }
    }

    /// `assign_struct` and `assign_tag`, whose layouts are by value: with no
    /// refcounted operand the aggregate is immortal; stamped borrowed, it
    /// holds no unit and lives while its refcounted operand does; otherwise
    /// each refcounted operand moves one unit into it.
    fn applyValueAggregate(
        self: *Certifier,
        state: *State,
        target: LIR.LocalId,
        operands: anytype,
        borrowed: bool,
    ) CertifyError!void {
        // Only a borrowed aggregate binds its lender, and it has exactly one,
        // so the first refcounted operand is the only one kept.
        var first_lender: ValueId = no_value;
        var lender_count: usize = 0;
        for (0..GuardedList.borrowLen(operands)) |index| {
            const operand = GuardedList.at(operands, index);
            const value = try self.requireLive(state, operand);
            if (!self.isRc(operand)) continue;
            if (lender_count == 0) first_lender = value;
            lender_count += 1;
        }
        if (borrowed) {
            if (lender_count != 1) return self.fail("borrowed aggregate {d} had {d} refcounted operands", .{ @backingInt(target), lender_count });
            if (!self.isRc(target)) return self.fail("borrowed aggregate {d} is not refcounted", .{@backingInt(target)});
            _ = try self.bindFresh(state, target, 0, &.{first_lender});
            return;
        }
        if (lender_count == 0) {
            if (self.isRc(target)) _ = try self.bindImmortal(state, target, 1);
            return;
        }
        try self.applyAggregate(state, target, operands);
    }

    fn applyAggregate(
        self: *Certifier,
        state: *State,
        target: LIR.LocalId,
        operands: anytype,
    ) CertifyError!void {
        var operand_values_buffer: [64]ValueId = undefined;
        for (0..GuardedList.borrowLen(operands)) |index| {
            const operand = GuardedList.at(operands, index);
            const value = try self.requireLive(state, operand);
            if (index < operand_values_buffer.len) operand_values_buffer[index] = value;
        }

        var target_value: ValueId = no_value;
        if (self.isRc(target)) {
            target_value = try self.bindFresh(state, target, 1, &.{});
        }

        for (0..GuardedList.borrowLen(operands)) |index| {
            const operand = GuardedList.at(operands, index);
            if (!self.isRc(operand)) continue;
            const value = if (index < operand_values_buffer.len)
                operand_values_buffer[index]
            else
                state.valueOf(operand);
            try self.consumeIntoHolder(state, value, target_value);
        }
    }

    /// A dynamic local is reference counted through its runtime descriptor:
    /// its RC statements name the dynamic layout itself, never a layout plan
    /// of some other shape.
    fn checkDynamicRcHelper(self: *Certifier, local: LIR.LocalId, rc: LIR.RcHelperRef) CertifyError!void {
        const local_layout = self.store.getLocal(local).layout_idx;
        const is_dynamic = self.layouts.getLayout(local_layout).tag == .dynamic;
        const helper_layout = rc.concrete.layout_idx;
        const helper_dynamic = self.layouts.getLayout(helper_layout).tag == .dynamic;
        if (is_dynamic != helper_dynamic) {
            return self.fail("RC statement on local {d} named layout {d}, but the local has layout {d}", .{
                @backingInt(local),
                @backingInt(helper_layout),
                @backingInt(local_layout),
            });
        }
    }

    /// A `dyn` statement, by `DynOps.ownership`: every operand must be live;
    /// a component read borrows its target from the base (an immortal
    /// dictionary component, whose base holds no unit, is owned as a static
    /// literal is); `copy` binds its target to the source's value; a
    /// construction moves one unit per refcounted operand into its fresh
    /// target; an operand-borrowing operation produces a fresh target; and
    /// `call_erased` consumes its argument record and produces a fresh
    /// result while its callable is only read, unless the call is deferred,
    /// which takes one reference to the callable. Descriptor, name, and
    /// dictionary operands are never refcounted.
    fn applyDyn(self: *Certifier, state: *State, target: ?LIR.LocalId, op: LIR.DynOp) CertifyError!void {
        self.dyn_operands.clearRetainingCapacity();
        try DynOps.Operands.of(op).appendAll(self.store, self.allocator, &self.dyn_operands);
        const ownership = DynOps.ownership(op);
        const defines_nothing = op == .frame_alloc or op == .count_field;
        if (target == null and !defines_nothing) return self.fail("dyn {s} has no target", .{@tagName(op)});
        if (target != null and defines_nothing) return self.fail("dyn {s} has a target", .{@tagName(op)});
        for (self.dyn_operands.items) |operand| _ = try self.requireLive(state, operand);
        switch (ownership) {
            .none => {
                for (self.dyn_operands.items) |operand| {
                    if (self.isRc(operand)) return self.fail("dyn {s} named refcounted operand {d}", .{ @tagName(op), @backingInt(operand) });
                }
                if (target) |defined| {
                    if (self.isRc(defined)) return self.fail("dyn {s} defined refcounted local {d}", .{ @tagName(op), @backingInt(defined) });
                }
            },
            .borrow_component => |base_local| {
                const defined = target.?;
                if (!self.isRc(defined)) return;
                if (!self.isRc(base_local)) {
                    // Storage outside the procedure's values (a capture
                    // record, an immortal dictionary) keeps the component
                    // alive; an owned use retains it explicitly.
                    _ = try self.bindBorrowedFromImplicitLive(state, defined);
                } else {
                    _ = try self.bindFresh(state, defined, 0, &.{state.valueOf(base_local)});
                }
            },
            .count_component => |record| try self.countField(state, record, op.count_field.field, op.count_field.change),
            .alias => |source| {
                const defined = target.?;
                if (defined == source) return self.fail("dyn copy into its own source {d}", .{@backingInt(source)});
                // A copy of a value with no reference-counted content is a
                // fresh value.
                if (!self.isRc(source)) {
                    if (self.isRc(defined)) _ = try self.bindFresh(state, defined, 1, &.{});
                    return;
                }
                try self.bindSameValue(state, defined, source);
            },
            .construct => {
                if (op == .record_update) {
                    // The old record isn't held in the result: the operation
                    // releases it. Unlike a stored operand, it cannot run
                    // a temporary deficit to be restored by a trailing retain.
                    const original = op.record_update.base;
                    if (self.isRc(original)) try self.consumeUnit(state, state.valueOf(original), original);
                    try self.applyAggregate(state, target.?, self.dyn_operands.items[1..]);
                } else try self.applyAggregate(state, target.?, self.dyn_operands.items);
            },
            .borrow_operands => {
                const defined = target.?;
                if (self.isRc(defined)) _ = try self.bindFresh(state, defined, 1, &.{});
            },
            .call_erased => {
                const call = op.call_erased;
                // A transferring call moves one unit of its closure to the
                // callee, and a deferred call keeps one reference to its
                // closure until whoever makes the call transfers or
                // releases it. Any other call borrows its closure.
                // A deferred call that transfers nothing is recorded after
                // everything else the frame owns is released, its reuse
                // source's unit included, and reads its closure alone.
                const owner = LIR.erasedCallOwner(call);
                if (call.reuse_closure) {
                    const owner_value = try self.requireLive(state, owner);
                    if (self.isRc(owner)) try self.consumeUnit(state, owner_value, owner);
                } else if (call.deferred) {
                    const closure_value = try self.requireLive(state, call.closure);
                    if (self.isRc(call.closure)) try self.consumeUnit(state, closure_value, call.closure);
                } else {
                    _ = try self.requireLive(state, owner);
                }
                if (call.args) |args| {
                    if (self.isRc(args)) try self.consumeUnit(state, state.valueOf(args), args);
                }
                const defined = target.?;
                if (self.isRc(defined)) _ = try self.bindFresh(state, defined, 1, &.{});
            },
        }
    }

    fn applyAggregateStore(
        self: *Certifier,
        state: *State,
        dest: LIR.LocalId,
        operands: anytype,
    ) CertifyError!void {
        _ = try self.requireLive(state, dest);

        var operand_values_buffer: [64]ValueId = undefined;
        for (0..GuardedList.borrowLen(operands)) |index| {
            const operand = GuardedList.at(operands, index);
            const value = try self.requireLive(state, operand);
            if (index < operand_values_buffer.len) operand_values_buffer[index] = value;
        }

        for (0..GuardedList.borrowLen(operands)) |index| {
            const operand = GuardedList.at(operands, index);
            if (!self.isRc(operand)) continue;
            const value = if (index < operand_values_buffer.len)
                operand_values_buffer[index]
            else
                state.valueOf(operand);
            try self.consumeIntoHolder(state, value, no_value);
        }
    }
};

test "certifier declarations are referenced" {
    std.testing.refAllDecls(@This());
}

test "certify list metadata survives release but payload and retain do not" {
    const Use = enum { length, capacity, payload, retain };
    for (std.enums.values(Use)) |use| {
        for ([_]bool{ false, true }) |cross_join| {
            var f = try CertifyTest.init(testing.allocator);
            defer f.deinit();
            const list_layout = try f.layouts.insertList(.u64);
            const list = try f.local(list_layout);
            const alias = try f.local(list_layout);
            const result = try f.local(.u64);
            const index = try f.local(.u64);
            const ret = try f.ret(result);
            const op: LIR.LowLevel = switch (use) {
                .length, .retain => .list_len,
                .capacity => .list_capacity,
                .payload => .list_get_unsafe,
            };
            var read = try f.store.addCFStmt(.{ .assign_low_level = .{
                .target = result,
                .op = op,
                .rc_effect = try f.store.addRcEffect(op.rcEffect()),
                .args = try f.store.addLocalSpan(if (use == .payload) &.{ alias, index } else &.{alias}),
                .next = ret,
            } }, .test_fixture);
            if (use == .retain) read = try f.increfStmt(alias, list_layout, read);
            const copy = try f.store.addCFStmt(.{ .assign_ref = .{
                .target = alias,
                .op = .local(list),
                .next = read,
            } }, .test_fixture);
            const continuation = if (cross_join) blk: {
                const join_id = f.freshJoinPointId();
                const jump = try f.store.addCFStmt(.{ .jump = .{ .target = join_id } }, .test_fixture);
                break :blk try f.store.addCFStmt(.{ .join = .{
                    .id = join_id,
                    .params = .empty(),
                    .body = copy,
                    .remainder = jump,
                } }, .test_fixture);
            } else copy;
            const release = try f.decrefStmt(list, list_layout, continuation);
            _ = try f.addProc(&.{ list, index }, release, .u64);
            if (use == .length or use == .capacity) {
                try f.certify();
            } else {
                try testing.expectError(error.Certification, f.certify());
                try testing.expect(std.mem.find(u8, f.diag.message(), "dead refcounted local") != null);
            }
        }
    }
}

test "certify list metadata from a container requires extraction before release" {
    for ([_]bool{ false, true }) |extract_first| {
        var f = try CertifyTest.init(testing.allocator);
        defer f.deinit();
        const inner_layout = try f.layouts.insertList(.u64);
        const outer_layout = try f.layouts.insertList(inner_layout);
        const outer = try f.local(outer_layout);
        const inner = try f.local(inner_layout);
        const index = try f.local(.u64);
        const length = try f.local(.u64);
        const ret = try f.ret(length);
        const read_length = try f.store.addCFStmt(.{ .assign_low_level = .{
            .target = length,
            .op = .list_len,
            .rc_effect = try f.store.addRcEffect(LIR.LowLevel.list_len.rcEffect()),
            .args = try f.store.addLocalSpan(&.{inner}),
            .next = ret,
        } }, .test_fixture);
        const after_extract = if (extract_first) try f.decrefStmt(outer, outer_layout, read_length) else read_length;
        const extract = try f.store.addCFStmt(.{ .assign_low_level = .{
            .target = inner,
            .op = .list_get_unsafe,
            .rc_effect = try f.store.addRcEffect(LIR.LowLevel.list_get_unsafe.rcEffect()),
            .args = try f.store.addLocalSpan(&.{ outer, index }),
            .next = after_extract,
        } }, .test_fixture);
        const body = if (extract_first) extract else try f.decrefStmt(outer, outer_layout, extract);
        _ = try f.addProc(&.{ outer, index }, body, .u64);
        if (extract_first) {
            try f.certify();
        } else {
            try testing.expectError(error.Certification, f.certify());
            try testing.expect(std.mem.find(u8, f.diag.message(), "dead refcounted local") != null);
        }
    }
}

const testing = std.testing;

test "certifier state indexes explicit proc locals" {
    const first: LIR.LocalId = @fromBackingInt(@intCast(1));
    const second: LIR.LocalId = @fromBackingInt(@intCast(3));
    const local_dense = [_]collections.OptionalU32{ .none, .some(0), .none, .some(1) };
    var arena = base.SingleThreadArena.init(testing.allocator);
    defer arena.deinit();

    var last_liveness: u64 = 0;
    var state = try State.init(arena.allocator(), &local_dense, 2, &last_liveness);
    defer state.deinit();
    try state.bindValue(first, 7);
    try state.bindValue(second, 11);

    try testing.expectEqual(@as(ValueId, 7), state.valueOf(first));
    try testing.expectEqual(@as(ValueId, 11), state.valueOf(second));

    var cloned = try state.clone();
    defer cloned.deinit();
    try cloned.bindValue(first, 13);
    try testing.expectEqual(@as(ValueId, 13), cloned.valueOf(first));
    try testing.expectEqual(@as(ValueId, 7), state.valueOf(first));
}

const CertifyTest = struct {
    allocator: Allocator,
    store: LirStore,
    layouts: layout_mod.Store,
    pair_str: layout_mod.Idx,
    diag: Diagnostic = .{},
    next_join_point: u32 = 0,

    fn init(allocator: Allocator) Allocator.Error!CertifyTest {
        var layouts = try layout_mod.Store.init(allocator, .u64);
        errdefer layouts.deinit();
        const pair_str = try layouts.putStructFields(&[_]layout_mod.StructField{
            .{ .index = 0, .layout = .str },
            .{ .index = 1, .layout = .str },
        });
        return .{
            .allocator = allocator,
            .store = LirStore.init(allocator),
            .layouts = layouts,
            .pair_str = pair_str,
        };
    }

    fn deinit(self: *CertifyTest) void {
        self.store.deinit();
        self.layouts.deinit();
    }

    fn local(self: *CertifyTest, layout_idx: layout_mod.Idx) Allocator.Error!LIR.LocalId {
        return try self.store.addLocal(.{ .layout_idx = layout_idx });
    }

    fn freshJoinPointId(self: *CertifyTest) LIR.JoinPointId {
        const id: LIR.JoinPointId = @fromBackingInt(@intCast(self.next_join_point));
        self.next_join_point += 1;
        return id;
    }

    fn rcHelper(op: layout_mod.RcOp, layout_idx: layout_mod.Idx) LIR.RcHelper {
        return LIR.RcHelper.fromConcrete(.{ .op = op, .layout_idx = layout_idx });
    }

    /// Binds `target` to a fresh heap string the proc owns.
    fn assignStr(self: *CertifyTest, target: LIR.LocalId, next: LIR.CFStmtId) Allocator.Error!LIR.CFStmtId {
        return try self.store.addCFStmt(.{ .assign_low_level = .{
            .target = target,
            .op = .str_with_capacity,
            .rc_effect = try self.store.addRcEffect(LIR.LowLevel.RcEffect.allocates()),
            .args = LIR.LocalSpan.empty(),
            .next = next,
        } }, .test_fixture);
    }

    fn assignI64(self: *CertifyTest, target: LIR.LocalId, next: LIR.CFStmtId) Allocator.Error!LIR.CFStmtId {
        return try self.store.addCFStmt(.{ .assign_literal = .{
            .target = target,
            .value = .{ .i64_literal = .{ .value = 1, .layout_idx = .i64 } },
            .next = next,
        } }, .test_fixture);
    }

    fn decrefStmt(self: *CertifyTest, value: LIR.LocalId, layout_idx: layout_mod.Idx, next: LIR.CFStmtId) Allocator.Error!LIR.CFStmtId {
        return try self.store.addCFStmt(.{ .decref = .{
            .value = value,
            .rc = try self.store.addRcHelperRef(rcHelper(.decref, layout_idx)),
            .next = next,
        } }, .test_fixture);
    }

    fn decrefIfInitializedStmt(self: *CertifyTest, cond: LIR.LocalId, value: LIR.LocalId, layout_idx: layout_mod.Idx, next: LIR.CFStmtId) Allocator.Error!LIR.CFStmtId {
        return try self.store.addCFStmt(.{ .decref_if_initialized = .{
            .cond = cond,
            .value = value,
            .data = try self.store.addStmtRow(LIR.DecrefIfInitializedData, .{
                .rc = rcHelper(.decref, layout_idx),
            }),
            .next = next,
        } }, .test_fixture);
    }

    fn increfStmt(self: *CertifyTest, value: LIR.LocalId, layout_idx: layout_mod.Idx, next: LIR.CFStmtId) Allocator.Error!LIR.CFStmtId {
        return try self.store.addCFStmt(.{ .incref = .{
            .value = value,
            .rc = try self.store.addRcHelperRef(rcHelper(.incref, layout_idx)),
            .next = next,
        } }, .test_fixture);
    }

    fn ret(self: *CertifyTest, value: LIR.LocalId) Allocator.Error!LIR.CFStmtId {
        return try self.store.addCFStmt(.{ .ret = .{ .value = value } }, .test_fixture);
    }

    fn addProc(self: *CertifyTest, args: []const LIR.LocalId, body: LIR.CFStmtId, ret_layout: layout_mod.Idx) Allocator.Error!LIR.LirProcSpecId {
        var frame_locals = try std.ArrayList(LIR.LocalId).initCapacity(self.allocator, self.store.localCount());
        defer frame_locals.deinit(self.allocator);
        for (0..self.store.localCount()) |index| {
            frame_locals.appendAssumeCapacity(@fromBackingInt(@intCast(@as(u32, @intCast(index)))));
        }
        return try self.store.addProcSpec(.{
            .name = self.store.freshSyntheticSymbol(),
            .identity = LIR.ProcIdentity.forTest(99),
            .args = try self.store.addLocalSpan(args),
            .frame_locals = try self.store.addLocalSpan(frame_locals.items),
            .body = .some(body),
            .ret_layout = ret_layout,
        }, .none);
    }

    fn certify(self: *CertifyTest) CertifyError!void {
        return certifyStore(self.allocator, &self.store, &self.layouts, arc_sig.SigTable.all_owned, &.{}, &self.diag);
    }

    fn certifyAndMeasureWork(self: *CertifyTest) CertifyError!CertifierWorkStats {
        var stats = CertifierWorkStats{};
        try certifyStoreWithWorkStats(self.allocator, &self.store, &self.layouts, arc_sig.SigTable.all_owned, &.{}, &self.diag, &stats);
        return stats;
    }

    fn certifyWith(self: *CertifyTest, sigs: arc_sig.SigTable) CertifyError!void {
        return certifyStore(self.allocator, &self.store, &self.layouts, sigs, &.{}, &self.diag);
    }

    fn certifyUniqueArgsOnly(self: *CertifyTest) CertifyError!void {
        const rc_local = try self.allocator.alloc(bool, self.store.localCount());
        defer self.allocator.free(rc_local);
        for (0..self.store.localCount()) |index| {
            const lir_local = self.store.getLocal(@fromBackingInt(@intCast(@as(u32, @intCast(index)))));
            rc_local[index] = self.layouts.layoutIsCounted(lir_local.layout_idx);
        }
        return certifyUniqueArgs(self.allocator, &self.store, &self.layouts, rc_local, arc_sig.SigTable.all_owned, &self.diag);
    }

    fn certifyProcAbiMetadataOnly(self: *CertifyTest) CertifyError!void {
        return certifyProcAbiMetadata(self.allocator, &self.store, &self.layouts, &self.diag);
    }
};

test "certify accepts consistent erased-callable proc ABI metadata" {
    {
        var f = try CertifyTest.init(testing.allocator);
        defer f.deinit();

        const erased_callable = try f.layouts.insertErasedCallable();
        const capture = try f.local(.opaque_ptr);
        const reuse = try f.local(erased_callable);
        const result = try f.local(.i64);
        const body = try f.ret(result);
        const arg_plan = try f.store.internErasedCallArgsPlan(&f.layouts, &.{});
        _ = try f.store.addProcSpec(.{
            .name = f.store.freshSyntheticSymbol(),
            .identity = LIR.ProcIdentity.forTest(5),
            .args = try f.store.addLocalSpan(&.{ capture, reuse }),
            .erased_reuse_arg = .of(reuse),
            .erased_call_args = .of(arg_plan),
            .body = .some(body),
            .ret_layout = .i64,
            .abi = .erased_callable,
        }, .none);

        try f.certifyProcAbiMetadataOnly();
    }

    {
        var f = try CertifyTest.init(testing.allocator);
        defer f.deinit();

        const erased_callable = try f.layouts.insertErasedCallable();
        const capture = try f.local(.opaque_ptr);
        const reuse = try f.local(erased_callable);
        const body = try f.ret(reuse);
        const arg_plan = try f.store.internErasedCallArgsPlan(&f.layouts, &.{});
        _ = try f.store.addProcSpec(.{
            .name = f.store.freshSyntheticSymbol(),
            .identity = LIR.ProcIdentity.forTest(2),
            .args = try f.store.addLocalSpan(&.{ capture, reuse }),
            .erased_reuse_arg = .of(reuse),
            .erased_call_args = .of(arg_plan),
            .body = .some(body),
            .ret_layout = erased_callable,
            .abi = .erased_callable,
        }, .none);

        try f.certifyProcAbiMetadataOnly();
    }
}

test "certify rejects erased-callable proc ABI metadata mismatches" {
    {
        var f = try CertifyTest.init(testing.allocator);
        defer f.deinit();

        const result = try f.local(.i64);
        const body = try f.ret(result);
        _ = try f.store.addProcSpec(.{
            .name = f.store.freshSyntheticSymbol(),
            .identity = LIR.ProcIdentity.forTest(4),
            .args = LIR.LocalSpan.empty(),
            .body = .some(body),
            .ret_layout = .i64,
            .abi = .erased_callable,
        }, .none);

        try testing.expectError(error.Certification, f.certifyProcAbiMetadataOnly());
        try testing.expect(std.mem.find(u8, f.diag.message(), "requires trailing capture and reuse arguments") != null);
    }

    {
        var f = try CertifyTest.init(testing.allocator);
        defer f.deinit();

        const erased_callable = try f.layouts.insertErasedCallable();
        const capture = try f.local(.i64);
        const reuse = try f.local(erased_callable);
        const result = try f.local(.i64);
        const body = try f.ret(result);
        _ = try f.store.addProcSpec(.{
            .name = f.store.freshSyntheticSymbol(),
            .identity = LIR.ProcIdentity.forTest(1),
            .args = try f.store.addLocalSpan(&.{ capture, reuse }),
            .erased_reuse_arg = .of(reuse),
            .body = .some(body),
            .ret_layout = .i64,
            .abi = .erased_callable,
        }, .none);

        try testing.expectError(error.Certification, f.certifyProcAbiMetadataOnly());
        try testing.expect(std.mem.find(u8, f.diag.message(), "capture argument must have opaque-pointer layout") != null);
    }

    {
        var f = try CertifyTest.init(testing.allocator);
        defer f.deinit();

        const erased_callable = try f.layouts.insertErasedCallable();
        const capture = try f.local(.opaque_ptr);
        const marked_reuse = try f.local(erased_callable);
        const final_reuse = try f.local(.opaque_ptr);
        const body = try f.ret(marked_reuse);
        _ = try f.store.addProcSpec(.{
            .name = f.store.freshSyntheticSymbol(),
            .identity = LIR.ProcIdentity.forTest(1),
            .args = try f.store.addLocalSpan(&.{ capture, marked_reuse, final_reuse }),
            .erased_reuse_arg = .of(marked_reuse),
            .body = .some(body),
            .ret_layout = erased_callable,
            .abi = .erased_callable,
        }, .none);

        try testing.expectError(error.Certification, f.certifyProcAbiMetadataOnly());
        try testing.expect(std.mem.find(u8, f.diag.message(), "marker must name the final argument") != null);
    }

    {
        var f = try CertifyTest.init(testing.allocator);
        defer f.deinit();

        const capture = try f.local(.opaque_ptr);
        const reuse = try f.local(.opaque_ptr);
        const result = try f.local(.i64);
        const body = try f.ret(result);
        _ = try f.store.addProcSpec(.{
            .name = f.store.freshSyntheticSymbol(),
            .identity = LIR.ProcIdentity.forTest(1),
            .args = try f.store.addLocalSpan(&.{ capture, reuse }),
            .erased_reuse_arg = .of(reuse),
            .body = .some(body),
            .ret_layout = .i64,
            .abi = .erased_callable,
        }, .none);

        try testing.expectError(error.Certification, f.certifyProcAbiMetadataOnly());
        try testing.expect(std.mem.find(u8, f.diag.message(), "must have erased-callable layout") != null);
    }

    {
        var f = try CertifyTest.init(testing.allocator);
        defer f.deinit();

        const erased_callable = try f.layouts.insertErasedCallable();
        const capture = try f.local(.opaque_ptr);
        const reuse = try f.local(erased_callable);
        const body = try f.ret(reuse);
        _ = try f.store.addProcSpec(.{
            .name = f.store.freshSyntheticSymbol(),
            .identity = LIR.ProcIdentity.forTest(1),
            .args = try f.store.addLocalSpan(&.{ capture, reuse }),
            .body = .some(body),
            .ret_layout = erased_callable,
            .abi = .erased_callable,
        }, .none);

        try testing.expectError(error.Certification, f.certifyProcAbiMetadataOnly());
        try testing.expect(std.mem.find(u8, f.diag.message(), "must carry its ownership marker") != null);
    }
}

test "certify rejects an erased-call argument plan that differs from the signature" {
    var f = try CertifyTest.init(testing.allocator);
    defer f.deinit();

    const first = try f.local(.u8);
    const second = try f.local(.u64);
    const capture = try f.local(.opaque_ptr);
    const erased_callable = try f.layouts.insertErasedCallable();
    const reuse = try f.local(erased_callable);
    const result = try f.local(.i64);
    const body = try f.ret(result);
    const wrong_plan = try f.store.internErasedCallArgsPlan(&f.layouts, &.{ .u8, .u8 });
    _ = try f.store.addProcSpec(.{
        .name = f.store.freshSyntheticSymbol(),
        .identity = LIR.ProcIdentity.forTest(3),
        .args = try f.store.addLocalSpan(&.{ first, second, capture, reuse }),
        .erased_reuse_arg = .of(reuse),
        .erased_call_args = .of(wrong_plan),
        .body = .some(body),
        .ret_layout = .i64,
        .abi = .erased_callable,
    }, .none);

    try testing.expectError(error.Certification, f.certifyProcAbiMetadataOnly());
    try testing.expect(std.mem.find(u8, f.diag.message(), "plan metrics do not match") != null);
}

test "certify rejects an erased call site whose argument plan differs" {
    var f = try CertifyTest.init(testing.allocator);
    defer f.deinit();

    const erased_callable = try f.layouts.insertErasedCallable();
    const closure = try f.local(erased_callable);
    const first = try f.local(.u8);
    const second = try f.local(.u64);
    const result = try f.local(.i64);
    const ret = try f.ret(result);
    const args = try f.store.addLocalSpan(&.{ first, second });
    const wrong_plan = try f.store.internErasedCallArgsPlan(&f.layouts, &.{ .u8, .u8 });
    const body = try f.store.addCFStmt(.{ .assign_call_erased = .{
        .target = result,
        .data = try f.store.addStmtRow(LIR.ErasedCallData, .{
            .closure = closure,
            .args = args,
            .arg_plan = wrong_plan,
        }),
        .next = ret,
    } }, .test_fixture);
    _ = try f.addProc(&.{ closure, first, second }, body, .i64);

    try testing.expectError(error.Certification, f.certify());
    try testing.expect(std.mem.find(u8, f.diag.message(), "plan metrics do not match") != null);
}

test "unique-argument certification isolates shared locals between procedures" {
    var f = try CertifyTest.init(testing.allocator);
    defer f.deinit();

    const left = try f.local(.str);
    const right = try f.local(.str);
    const fresh = try f.local(.str);
    const result = try f.local(.str);
    const args = try f.store.addLocalSpan(&.{ left, right });
    const checked_args = try f.store.addLocalSpan(&.{ fresh, right });

    // Model base and specialized ARC emissions: both procedure bodies bind
    // the same source LocalIds, but each body has its own statement clones.
    // A sibling's definitions and uses must not turn this procedure's one
    // fresh binding into a flow-sensitive multi-definition.
    for (0..2) |_| {
        const ret = try f.ret(result);
        const checked = try f.store.addCFStmt(.{ .assign_low_level = .{
            .target = result,
            .op = .str_concat,
            .rc_effect = try f.store.addRcEffect(LIR.LowLevel.str_concat.rcEffect()),
            .args = checked_args,
            .extra = try f.store.addOptionalStmtRow(LIR.LowLevelExtra, .{
                .unique_args = 1,
            }),
            .next = ret,
        } }, .test_fixture);
        const birth = try f.store.addCFStmt(.{ .assign_low_level = .{
            .target = fresh,
            .op = .str_concat,
            .rc_effect = try f.store.addRcEffect(LIR.LowLevel.str_concat.rcEffect()),
            .args = args,
            .next = checked,
        } }, .test_fixture);
        _ = try f.addProc(&.{ left, right }, birth, .str);
    }

    // An unrelated sibling may bind that shared numeric LocalId from a
    // foreign/static origin. Its origin is irrelevant to the two procedures
    // above and must not poison their check-free claims.
    const foreign_ret = try f.ret(fresh);
    const foreign_body = try f.assignStr(fresh, foreign_ret);
    _ = try f.addProc(&.{}, foreign_body, .str);

    try f.certifyUniqueArgsOnly();
}

test "unique-argument certification rejects a multiply-defined local with a foreign definition" {
    var f = try CertifyTest.init(testing.allocator);
    defer f.deinit();

    const cond = try f.local(.bool);
    const left = try f.local(.str);
    const right = try f.local(.str);
    const fresh = try f.local(.str);
    const result = try f.local(.str);
    const args = try f.store.addLocalSpan(&.{ left, right });
    const checked_args = try f.store.addLocalSpan(&.{ fresh, right });
    const ret = try f.ret(result);
    const checked = try f.store.addCFStmt(.{ .assign_low_level = .{
        .target = result,
        .op = .str_concat,
        .rc_effect = try f.store.addRcEffect(LIR.LowLevel.str_concat.rcEffect()),
        .args = checked_args,
        .extra = try f.store.addOptionalStmtRow(LIR.LowLevelExtra, .{
            .unique_args = 1,
        }),
        .next = ret,
    } }, .test_fixture);
    const first_birth = try f.store.addCFStmt(.{ .assign_low_level = .{
        .target = fresh,
        .op = .str_concat,
        .rc_effect = try f.store.addRcEffect(LIR.LowLevel.str_concat.rcEffect()),
        .args = args,
        .next = checked,
    } }, .test_fixture);
    // The other arm binds the parameter's value, which is no birth at all.
    const second_def = try f.store.addCFStmt(.{ .assign_ref = .{
        .target = fresh,
        .op = .local(left),
        .next = checked,
    } }, .test_fixture);
    const body = try f.store.addCFStmt(.{ .switch_stmt = .{
        .cond = cond,
        .branches = try f.store.addCFSwitchBranches(&.{.{ .value = 1, .body = first_birth }}),
        .default_branch = second_def,
        .continuation = checked,
    } }, .test_fixture);
    _ = try f.addProc(&.{ cond, left, right }, body, .str);

    try testing.expectError(error.Certification, f.certifyUniqueArgsOnly());
    try testing.expect(std.mem.find(u8, f.diag.message(), "without a unique birth") != null);
}

/// A record holding one fresh string is built, then one arm of a switch
/// copies the string and releases the record's own, and the other arm moves
/// the string out into a check-free append. With `copied_before_move` the
/// moving arm copies the string first.
fn buildFieldMovedBesideReleasingArm(f: *CertifyTest, copied_before_move: bool) Allocator.Error!void {
    const record = try f.layouts.putStructFields(&[_]layout_mod.StructField{
        .{ .index = 0, .layout = .str },
        .{ .index = 1, .layout = .i64 },
    });
    const cond = try f.local(.bool);
    const left = try f.local(.str);
    const right = try f.local(.str);
    const number = try f.local(.i64);
    const fresh = try f.local(.str);
    const container = try f.local(record);
    const copy = try f.local(.str);
    const released = try f.local(.str);
    const moved = try f.local(.str);
    const result = try f.local(.str);
    const concat_effect = try f.store.addRcEffect(LIR.LowLevel.str_concat.rcEffect());

    const append = try f.store.addCFStmt(.{ .assign_low_level = .{
        .target = result,
        .op = .str_concat,
        .rc_effect = concat_effect,
        .args = try f.store.addLocalSpan(&.{ moved, right }),
        .extra = try f.store.addOptionalStmtRow(LIR.LowLevelExtra, .{ .unique_args = 1 }),
        .next = try f.ret(result),
    } }, .test_fixture);
    const move = try takeFieldStmt(f, moved, container, 0, append);
    const release_field = try takeFieldStmt(f, released, container, 0, try f.decrefStmt(released, .str, try f.ret(copy)));
    const copyThen = struct {
        fn build(fixture: *CertifyTest, target: LIR.LocalId, source: LIR.LocalId, next: LIR.CFStmtId) Allocator.Error!LIR.CFStmtId {
            return fixture.store.addCFStmt(.{ .assign_ref = .{
                .target = target,
                .op = .field(source, 0),
                .next = try fixture.increfStmt(target, .str, next),
            } }, .test_fixture);
        }
    }.build;
    const releasing_arm = try copyThen(f, copy, container, release_field);
    const moving_arm = if (copied_before_move) try copyThen(f, try f.local(.str), container, move) else move;
    const dispatch = try f.store.addCFStmt(.{ .switch_stmt = .{
        .cond = cond,
        .branches = try f.store.addCFSwitchBranches(&.{.{ .value = 1, .body = moving_arm }}),
        .default_branch = releasing_arm,
        .continuation = null,
    } }, .test_fixture);
    const build = try f.store.addCFStmt(.{ .assign_struct = .{
        .target = container,
        .fields = try f.store.addLocalSpan(&.{ fresh, number }),
        .next = dispatch,
    } }, .test_fixture);
    const birth = try f.store.addCFStmt(.{ .assign_low_level = .{
        .target = fresh,
        .op = .str_concat,
        .rc_effect = concat_effect,
        .args = try f.store.addLocalSpan(&.{ left, right }),
        .next = try f.assignI64(number, build),
    } }, .test_fixture);
    _ = try f.addProc(&.{ cond, left, right }, birth, .str);
}

test "unique-argument certification keeps a moved field's birth beside an arm that copies and releases the field" {
    var f = try CertifyTest.init(testing.allocator);
    defer f.deinit();
    try buildFieldMovedBesideReleasingArm(&f, false);
    try f.certifyUniqueArgsOnly();
}

test "unique-argument certification rejects a field moved after it was copied" {
    var f = try CertifyTest.init(testing.allocator);
    defer f.deinit();
    try buildFieldMovedBesideReleasingArm(&f, true);
    try testing.expectError(error.Certification, f.certifyUniqueArgsOnly());
    try testing.expect(std.mem.find(u8, f.diag.message(), "without a unique birth") != null);
}

test "certify accepts owned binding released once" {
    var f = try CertifyTest.init(testing.allocator);
    defer f.deinit();
    const value = try f.local(.str);
    const result = try f.local(.i64);
    const ret = try f.ret(result);
    const release = try f.decrefStmt(value, .str, ret);
    const result_assign = try f.assignI64(result, release);
    const body = try f.assignStr(value, result_assign);
    _ = try f.addProc(&.{}, body, .i64);
    try f.certify();
}

test "certify accepts a deferred erased call that transfers its closure" {
    var f = try CertifyTest.init(testing.allocator);
    defer f.deinit();
    const erased_callable = try f.layouts.insertErasedCallable();
    const closure = try f.local(erased_callable);
    const result = try f.local(erased_callable);
    const ret = try f.ret(result);
    const arg_plan = try f.store.internErasedCallArgsPlan(&f.layouts, &.{});
    const body = try f.store.addCFStmt(.{ .assign_call_erased = .{
        .target = result,
        .data = try f.store.addStmtRow(LIR.ErasedCallData, .{
            .closure = closure,
            .args = LIR.LocalSpan.empty(),
            .arg_plan = arg_plan,
            .reuse_closure = true,
            .deferred = true,
        }),
        .next = ret,
    } }, .test_fixture);
    _ = try f.addProc(&.{closure}, body, erased_callable);
    try f.certify();
}

test "certify rejects a second acquisition from an empty erased shell" {
    var f = try CertifyTest.init(testing.allocator);
    defer f.deinit();
    const owner = try f.local(try f.layouts.insertErasedCallable());
    const capture = try f.local(.opaque_ptr);
    const args = try f.store.addLocalSpan(&.{ capture, owner });
    const record = try f.local(.str);
    const op = LIR.LowLevel.erased_capture_take;
    const effect = try f.store.addRcEffect(op.rcEffect());
    const take = try f.store.addCFStmt(.{ .assign_low_level = .{
        .target = record,
        .op = op,
        .args = args,
        .rc_effect = effect,
        .next = try f.decrefStmt(owner, f.store.getLocal(owner).layout_idx, try f.ret(record)),
    } }, .test_fixture);
    const body = try f.store.addCFStmt(.{ .assign_low_level = .{
        .target = record,
        .op = op,
        .args = args,
        .rc_effect = effect,
        .next = try f.decrefStmt(record, .str, take),
    } }, .test_fixture);
    const plan = try f.store.internErasedCallArgsPlan(&f.layouts, &.{});
    const proc = f.store.getProcSpecPtr(try f.addProc(&.{ capture, owner }, body, .str));
    proc.abi = .erased_callable;
    proc.erased_capture_arg = .of(capture);
    proc.erased_reuse_arg = .of(owner);
    proc.erased_call_args = .of(plan);
    try testing.expectError(error.Certification, f.certify());
    try testing.expect(std.mem.find(u8, f.diag.message(), "only be taken once") != null);
}

/// An erased worker that reads its capture pointer twice: a borrowed load
/// into a local of `first_layout`, then a take of a string record.
fn certifyCaptureTakeAfterBorrowedLoad(f: *CertifyTest, first_layout: layout_mod.Idx) (Allocator.Error || CertifyError)!void {
    const owner = try f.local(try f.layouts.insertErasedCallable());
    const capture = try f.local(.opaque_ptr);
    const args = try f.store.addLocalSpan(&.{ capture, owner });
    const first = try f.local(first_layout);
    const record = try f.local(.str);
    const take_op = LIR.LowLevel.erased_capture_take;
    const take = try f.store.addCFStmt(.{ .assign_low_level = .{
        .target = record,
        .op = take_op,
        .args = args,
        .rc_effect = try f.store.addRcEffect(take_op.rcEffect()),
        .next = try f.decrefStmt(owner, f.store.getLocal(owner).layout_idx, try f.ret(record)),
    } }, .test_fixture);
    const load_op = LIR.LowLevel.erased_capture_load_borrowed;
    const body = try f.store.addCFStmt(.{ .assign_low_level = .{
        .target = first,
        .op = load_op,
        .args = args,
        .rc_effect = try f.store.addRcEffect(load_op.rcEffect()),
        .next = take,
    } }, .test_fixture);
    const plan = try f.store.internErasedCallArgsPlan(&f.layouts, &.{});
    const proc = f.store.getProcSpecPtr(try f.addProc(&.{ capture, owner }, body, .str));
    proc.abi = .erased_callable;
    proc.erased_capture_arg = .of(capture);
    proc.erased_reuse_arg = .of(owner);
    proc.erased_call_args = .of(plan);
    try f.certify();
}

test "certify accepts a capture take beside a borrowed load of words that own nothing" {
    var f = try CertifyTest.init(testing.allocator);
    defer f.deinit();
    try certifyCaptureTakeAfterBorrowedLoad(&f, .opaque_ptr);
}

test "certify rejects a capture take beside a borrowed load of refcounted captures" {
    var f = try CertifyTest.init(testing.allocator);
    defer f.deinit();
    try testing.expectError(error.Certification, certifyCaptureTakeAfterBorrowedLoad(&f, .str));
    try testing.expect(std.mem.find(u8, f.diag.message(), "exclusive use of the capture pointer") != null);
}

test "certify rejects releasing a transferred deferred call's owner again" {
    var f = try CertifyTest.init(testing.allocator);
    defer f.deinit();
    const layout_idx = try f.layouts.insertErasedCallable();
    const closure = try f.local(layout_idx);
    const result = try f.local(layout_idx);
    const release = try f.decrefStmt(closure, layout_idx, try f.ret(result));
    const call = try f.store.addCFStmt(.{ .assign_call_erased = .{
        .target = result,
        .data = try f.store.addStmtRow(LIR.ErasedCallData, .{
            .closure = closure,
            .args = .empty(),
            .arg_plan = try f.store.internErasedCallArgsPlan(&f.layouts, &.{}),
            .reuse_closure = true,
            .deferred = true,
        }),
        .next = release,
    } }, .test_fixture);
    _ = try f.addProc(&.{closure}, call, layout_idx);
    try testing.expectError(error.Certification, f.certify());
}

test "certify accepts a deferred erased call recorded after its tag wrapper reuse source is released" {
    var f = try CertifyTest.init(testing.allocator);
    defer f.deinit();
    const erased_callable = try f.layouts.insertErasedCallable();
    const wrapper = try f.layouts.putTagUnion(&.{erased_callable});
    const owner = try f.local(wrapper);
    const closure = try f.local(erased_callable);
    const result = try f.local(erased_callable);
    const ret = try f.ret(result);
    const arg_plan = try f.store.internErasedCallArgsPlan(&f.layouts, &.{});
    // The pending call holds the reference retained through `closure`; the
    // frame's own unit of the allocation, held by `owner`, ends first.
    const call = try f.store.addCFStmt(.{ .assign_call_erased = .{
        .target = result,
        .data = try f.store.addStmtRow(LIR.ErasedCallData, .{
            .closure = closure,
            .args = LIR.LocalSpan.empty(),
            .arg_plan = arg_plan,
            .reuse_source = .some(owner),
            .deferred = true,
        }),
        .next = ret,
    } }, .test_fixture);
    const release = try f.decrefStmt(owner, wrapper, call);
    const retain = try f.increfStmt(closure, erased_callable, release);
    const body = try f.store.addCFStmt(.{ .assign_ref = .{
        .target = closure,
        .op = .tagPayloadStruct(owner, 0, 0),
        .next = retain,
    } }, .test_fixture);
    _ = try f.addProc(&.{owner}, body, erased_callable);
    try f.certify();
}

test "certify keeps a borrowed erased call's closure with its caller" {
    var f = try CertifyTest.init(testing.allocator);
    defer f.deinit();
    const erased_callable = try f.layouts.insertErasedCallable();
    const closure = try f.local(erased_callable);
    const result = try f.local(erased_callable);
    const ret = try f.ret(result);
    const arg_plan = try f.store.internErasedCallArgsPlan(&f.layouts, &.{});
    // The call borrows the owned closure parameter, which is never released.
    const body = try f.store.addCFStmt(.{ .assign_call_erased = .{
        .target = result,
        .data = try f.store.addStmtRow(LIR.ErasedCallData, .{
            .closure = closure,
            .args = LIR.LocalSpan.empty(),
            .arg_plan = arg_plan,
            .reuse_source = .some(closure),
        }),
        .next = ret,
    } }, .test_fixture);
    _ = try f.addProc(&.{closure}, body, erased_callable);
    try testing.expectError(error.Certification, f.certify());
}

test "certify accepts erased call reuse from a transparent outer owner" {
    var f = try CertifyTest.init(testing.allocator);
    defer f.deinit();
    const erased_callable = try f.layouts.insertErasedCallable();
    const owner = try f.local(erased_callable);
    const closure = try f.local(erased_callable);
    const result = try f.local(erased_callable);
    const ret = try f.ret(result);
    const arg_plan = try f.store.internErasedCallArgsPlan(&f.layouts, &.{});
    const call = try f.store.addCFStmt(.{ .assign_call_erased = .{
        .target = result,
        .data = try f.store.addStmtRow(LIR.ErasedCallData, .{
            .closure = closure,
            .args = LIR.LocalSpan.empty(),
            .arg_plan = arg_plan,
            .reuse_closure = true,
            .reuse_source = .some(owner),
        }),
        .next = ret,
    } }, .test_fixture);
    const body = try f.store.addCFStmt(.{ .assign_ref = .{
        .target = closure,
        .op = .nominal(owner),
        .next = call,
    } }, .test_fixture);
    _ = try f.addProc(&.{owner}, body, erased_callable);
    try f.certify();
}

/// Certify a procedure that calls its closure parameter through an alias and
/// then calls the parameter itself, transferring a unit at each call. The
/// alias holds a unit of its own only when `retained`.
fn certifyAliasThenOwnerTransfers(f: *CertifyTest, retained: bool) CertifyError!void {
    const erased_callable = try f.layouts.insertErasedCallable();
    const owner = try f.local(erased_callable);
    const alias = try f.local(erased_callable);
    const first = try f.local(erased_callable);
    const result = try f.local(erased_callable);
    const arg_plan = try f.store.internErasedCallArgsPlan(&f.layouts, &.{});
    var next = try f.ret(result);
    next = try f.store.addCFStmt(.{ .assign_call_erased = .{
        .target = result,
        .data = try f.store.addStmtRow(LIR.ErasedCallData, .{
            .closure = owner,
            .args = LIR.LocalSpan.empty(),
            .arg_plan = arg_plan,
            .reuse_closure = true,
            .reuse_source = .some(owner),
        }),
        .next = next,
    } }, .test_fixture);
    next = try f.decrefStmt(first, erased_callable, next);
    next = try f.store.addCFStmt(.{ .assign_call_erased = .{
        .target = first,
        .data = try f.store.addStmtRow(LIR.ErasedCallData, .{
            .closure = alias,
            .args = LIR.LocalSpan.empty(),
            .arg_plan = arg_plan,
            .reuse_closure = true,
            .reuse_source = .some(alias),
        }),
        .next = next,
    } }, .test_fixture);
    if (retained) next = try f.increfStmt(alias, erased_callable, next);
    const body = try f.store.addCFStmt(.{ .assign_ref = .{
        .target = alias,
        .op = .local(owner),
        .next = next,
    } }, .test_fixture);
    _ = try f.addProc(&.{owner}, body, erased_callable);
    try f.certify();
}

test "certify accepts an erased call transferring an alias's own unit" {
    var f = try CertifyTest.init(testing.allocator);
    defer f.deinit();
    try certifyAliasThenOwnerTransfers(&f, true);
}

test "certify rejects an erased call transferring a unit its alias does not hold" {
    var f = try CertifyTest.init(testing.allocator);
    defer f.deinit();
    try testing.expectError(error.Certification, certifyAliasThenOwnerTransfers(&f, false));
    try testing.expect(std.mem.find(u8, f.diag.message(), "do not denote the same allocation") == null);
}

test "erased owner resolution re-derives a reuse source that became an alias" {
    var f = try CertifyTest.init(testing.allocator);
    defer f.deinit();
    const erased_callable = try f.layouts.insertErasedCallable();
    const owner = try f.local(erased_callable);
    const read = try f.local(erased_callable);
    const closure = try f.local(erased_callable);
    const result = try f.local(erased_callable);
    const ret = try f.ret(result);
    const arg_plan = try f.store.internErasedCallArgsPlan(&f.layouts, &.{});
    // The reuse source names `read`, as it did when `read` was a field read;
    // `read` is now an alias of `owner`, so `owner` is the allocation.
    const call = try f.store.addCFStmt(.{ .assign_call_erased = .{
        .target = result,
        .data = try f.store.addStmtRow(LIR.ErasedCallData, .{
            .closure = closure,
            .args = LIR.LocalSpan.empty(),
            .arg_plan = arg_plan,
            .reuse_closure = true,
            .reuse_source = .some(read),
        }),
        .next = ret,
    } }, .test_fixture);
    const closure_assign = try f.store.addCFStmt(.{ .assign_ref = .{
        .target = closure,
        .op = .local(read),
        .next = call,
    } }, .test_fixture);
    const body = try f.store.addCFStmt(.{ .assign_ref = .{
        .target = read,
        .op = .local(owner),
        .next = closure_assign,
    } }, .test_fixture);
    const proc_id = try f.addProc(&.{owner}, body, erased_callable);

    var scratch = erased_owner.Scratch.init(f.allocator);
    defer scratch.deinit();
    try erased_owner.resolveProcReuseSources(&scratch, &f.store, &f.layouts, proc_id);
    try testing.expectEqual(owner, f.store.stmtRow(f.store.getCFStmtImmediate(call).assign_call_erased.data).reuse_source.get().?);
    try f.certify();
}

test "certify rejects erased call reuse from a different allocation" {
    var f = try CertifyTest.init(testing.allocator);
    defer f.deinit();
    const erased_callable = try f.layouts.insertErasedCallable();
    const closure = try f.local(erased_callable);
    const unrelated = try f.local(erased_callable);
    const result = try f.local(erased_callable);
    const ret = try f.ret(result);
    const arg_plan = try f.store.internErasedCallArgsPlan(&f.layouts, &.{});
    const body = try f.store.addCFStmt(.{ .assign_call_erased = .{
        .target = result,
        .data = try f.store.addStmtRow(LIR.ErasedCallData, .{
            .closure = closure,
            .args = LIR.LocalSpan.empty(),
            .arg_plan = arg_plan,
            .reuse_closure = true,
            .reuse_source = .some(unrelated),
        }),
        .next = ret,
    } }, .test_fixture);
    _ = try f.addProc(&.{ closure, unrelated }, body, erased_callable);
    try testing.expectError(error.Certification, f.certify());
    try testing.expect(std.mem.find(u8, f.diag.message(), "do not denote the same allocation") != null);
}

test "certifier terminal checks retain zero-balance claims without a local name" {
    var f = try CertifyTest.init(testing.allocator);
    defer f.deinit();
    const record = try f.local(f.pair_str);
    const body = try f.ret(record);
    const proc_id = try f.addProc(&.{record}, body, f.pair_str);
    var conditions = try MaybeUninitializedConditions.init(f.allocator, &f.store, &f.diag);
    defer conditions.deinit();
    var certifier = Certifier.initStore(f.allocator, &f.store, &f.layouts, .{ .sigs = &.{} }, &.{true}, &conditions, &f.diag, null);
    defer certifier.deinit();
    certifier.current_proc = proc_id;
    certifier.current_stmt = body;
    try certifier.collectProcLocals(f.store.getProcSpec(proc_id), body);
    var state = try State.init(certifier.state_arena.allocator(), certifier.local_dense.items, certifier.proc_locals.items.len, &certifier.last_liveness);
    const value = try certifier.bindFresh(&state, record, 0, &.{});
    try state.setClaims(value, .{ .low = 1 });
    try state.bindValue(record, no_value);
    try testing.expectError(error.Certification, certifier.checkLeaks(&state));
    try testing.expect(std.mem.find(u8, f.diag.message(), "ended with balance 0") != null);
}

test "certifier boundary checks retain ownership after rebinding" {
    for ([_]bool{ false, true }) |through_join| {
        var f = try CertifyTest.init(testing.allocator);
        defer f.deinit();
        const value = try f.local(.str);
        const result = try f.local(.i64);
        const ret = try f.ret(result);
        var next = try f.assignI64(result, ret);
        if (through_join) {
            const join_id = f.freshJoinPointId();
            const jump = try f.store.addCFStmt(.{ .jump = .{ .target = join_id } }, .test_fixture);
            next = try f.store.addCFStmt(.{ .join = .{
                .id = join_id,
                .params = LIR.LocalSpan.empty(),
                .body = next,
                .remainder = jump,
            } }, .test_fixture);
        }
        const release = try f.decrefStmt(value, .str, next);
        const replacement = try f.assignStr(value, release);
        const body = try f.assignStr(value, replacement);
        _ = try f.addProc(&.{}, body, .i64);
        try testing.expectError(error.Certification, f.certify());
        const expected = if (through_join) "not carried into join" else "leaked";
        try testing.expect(std.mem.find(u8, f.diag.message(), expected) != null);
    }
}

test "certify flags a leaked binding" {
    var f = try CertifyTest.init(testing.allocator);
    defer f.deinit();
    const value = try f.local(.str);
    const result = try f.local(.i64);
    const ret = try f.ret(result);
    const result_assign = try f.assignI64(result, ret);
    const body = try f.assignStr(value, result_assign);
    _ = try f.addProc(&.{}, body, .i64);
    try testing.expectError(error.Certification, f.certify());
    try testing.expect(std.mem.find(u8, f.diag.message(), "leaked") != null);
}

test "certify flags a double release" {
    var f = try CertifyTest.init(testing.allocator);
    defer f.deinit();
    const value = try f.local(.str);
    const result = try f.local(.i64);
    const ret = try f.ret(result);
    const second = try f.decrefStmt(value, .str, ret);
    const first = try f.decrefStmt(value, .str, second);
    const result_assign = try f.assignI64(result, first);
    const body = try f.assignStr(value, result_assign);
    _ = try f.addProc(&.{}, body, .i64);
    try testing.expectError(error.Certification, f.certify());
    try testing.expect(std.mem.find(u8, f.diag.message(), "without an ownership unit") != null);
}

test "certify flags use after release" {
    var f = try CertifyTest.init(testing.allocator);
    defer f.deinit();
    const value = try f.local(.str);
    const ret = try f.ret(value);
    const release = try f.decrefStmt(value, .str, ret);
    const body = try f.assignStr(value, release);
    _ = try f.addProc(&.{}, body, .str);
    try testing.expectError(error.Certification, f.certify());
    try testing.expect(std.mem.find(u8, f.diag.message(), "dead refcounted local") != null);
}

test "certify checks a same-operation borrow after consuming its lender's unit" {
    for ([_]bool{ false, true }) |protect| {
        var f = try CertifyTest.init(testing.allocator);
        defer f.deinit();
        const value = try f.local(.str);
        const result = try f.local(.i64);
        const ret = try f.ret(result);
        const op = try f.store.addCFStmt(.{ .assign_low_level = .{
            .target = result,
            .op = .compare,
            .rc_effect = try f.store.addRcEffect(.{ .consume_args = 1 }),
            .args = try f.store.addLocalSpan(&.{ value, value }),
            .next = if (protect) try f.decrefStmt(value, .str, ret) else ret,
        } }, .test_fixture);
        _ = try f.addProc(&.{value}, if (protect) try f.increfStmt(value, .str, op) else op, .i64);
        if (protect) {
            try f.certify();
        } else {
            try testing.expectError(error.Certification, f.certify());
            try testing.expect(std.mem.find(u8, f.diag.message(), "dead refcounted local") != null);
        }
    }
}

test "certify accepts an aliased value released through either name" {
    var f = try CertifyTest.init(testing.allocator);
    defer f.deinit();
    const original = try f.local(.str);
    const alias = try f.local(.str);
    const result = try f.local(.i64);
    const ret = try f.ret(result);
    const release = try f.decrefStmt(alias, .str, ret);
    const result_assign = try f.assignI64(result, release);
    const alias_stmt = try f.store.addCFStmt(.{ .assign_ref = .{
        .target = alias,
        .op = .local(original),
        .next = result_assign,
    } }, .test_fixture);
    const body = try f.assignStr(original, alias_stmt);
    _ = try f.addProc(&.{}, body, .i64);
    try f.certify();
}

test "certify flags releasing an aliased value through both names" {
    var f = try CertifyTest.init(testing.allocator);
    defer f.deinit();
    const original = try f.local(.str);
    const alias = try f.local(.str);
    const result = try f.local(.i64);
    const ret = try f.ret(result);
    const second = try f.decrefStmt(original, .str, ret);
    const first = try f.decrefStmt(alias, .str, second);
    const result_assign = try f.assignI64(result, first);
    const alias_stmt = try f.store.addCFStmt(.{ .assign_ref = .{
        .target = alias,
        .op = .local(original),
        .next = result_assign,
    } }, .test_fixture);
    const body = try f.assignStr(original, alias_stmt);
    _ = try f.addProc(&.{}, body, .i64);
    try testing.expectError(error.Certification, f.certify());
}

test "certify accepts a payload borrow used while the owner is live" {
    var f = try CertifyTest.init(testing.allocator);
    defer f.deinit();
    const pair = try f.local(f.pair_str);
    const field = try f.local(.str);
    const result = try f.local(.i64);
    const a = try f.local(.str);
    const b = try f.local(.str);

    // assign a; assign b; incref a; incref b; pair = {a, b}; decref a;
    // decref b; field = pair.0 (borrow, no incref); expect field;
    // result = 1; decref pair; ret result
    const ret = try f.ret(result);
    const release_pair = try f.decrefStmt(pair, f.pair_str, ret);
    const result_assign = try f.assignI64(result, release_pair);
    const use_field = try f.store.addCFStmt(.{ .expect = .{
        .condition = field,
        .next = result_assign,
    } }, .test_fixture);
    const field_read = try f.store.addCFStmt(.{ .assign_ref = .{
        .target = field,
        .op = .field(pair, 0),
        .next = use_field,
    } }, .test_fixture);
    const release_b = try f.decrefStmt(b, .str, field_read);
    const release_a = try f.decrefStmt(a, .str, release_b);
    const pair_assign = try f.store.addCFStmt(.{ .assign_struct = .{
        .target = pair,
        .fields = try f.store.addLocalSpan(&.{ a, b }),
        .next = release_a,
    } }, .test_fixture);
    const incref_b = try f.increfStmt(b, .str, pair_assign);
    const incref_a = try f.increfStmt(a, .str, incref_b);
    const assign_b = try f.assignStr(b, incref_a);
    const body = try f.assignStr(a, assign_b);
    _ = try f.addProc(&.{}, body, .i64);
    try f.certify();
}

test "certify flags a payload borrow used after the owner dies" {
    var f = try CertifyTest.init(testing.allocator);
    defer f.deinit();
    const pair = try f.local(f.pair_str);
    const field = try f.local(.str);
    const result = try f.local(.i64);
    const ret = try f.ret(result);
    const result_assign = try f.assignI64(result, ret);
    const use_field = try f.store.addCFStmt(.{ .expect = .{
        .condition = field,
        .next = result_assign,
    } }, .test_fixture);
    const release_pair = try f.decrefStmt(pair, f.pair_str, use_field);
    const field_read = try f.store.addCFStmt(.{ .assign_ref = .{
        .target = field,
        .op = .field(pair, 0),
        .next = release_pair,
    } }, .test_fixture);
    const a = try f.local(.str);
    const b = try f.local(.str);
    const release_b = try f.decrefStmt(b, .str, field_read);
    const release_a = try f.decrefStmt(a, .str, release_b);
    const pair_assign = try f.store.addCFStmt(.{ .assign_struct = .{
        .target = pair,
        .fields = try f.store.addLocalSpan(&.{ a, b }),
        .next = release_a,
    } }, .test_fixture);
    const incref_b = try f.increfStmt(b, .str, pair_assign);
    const incref_a = try f.increfStmt(a, .str, incref_b);
    const assign_b = try f.assignStr(b, incref_a);
    const body = try f.assignStr(a, assign_b);
    _ = try f.addProc(&.{}, body, .i64);
    try testing.expectError(error.Certification, f.certify());
    try testing.expect(std.mem.find(u8, f.diag.message(), "dead refcounted local") != null);
}

test "certify flags an incref-restored payload borrow only when over-released" {
    var f = try CertifyTest.init(testing.allocator);
    defer f.deinit();
    const pair = try f.local(f.pair_str);
    const field = try f.local(.str);
    const result = try f.local(.i64);
    const ret = try f.ret(result);
    const result_assign = try f.assignI64(result, ret);
    const use_field = try f.store.addCFStmt(.{ .expect = .{
        .condition = field,
        .next = result_assign,
    } }, .test_fixture);
    const release_field = try f.decrefStmt(field, .str, use_field);
    const release_pair = try f.decrefStmt(pair, f.pair_str, release_field);
    const incref_field = try f.increfStmt(field, .str, release_pair);
    const field_read = try f.store.addCFStmt(.{ .assign_ref = .{
        .target = field,
        .op = .field(pair, 0),
        .next = incref_field,
    } }, .test_fixture);
    const a = try f.local(.str);
    const b = try f.local(.str);
    const release_b = try f.decrefStmt(b, .str, field_read);
    const release_a = try f.decrefStmt(a, .str, release_b);
    const pair_assign = try f.store.addCFStmt(.{ .assign_struct = .{
        .target = pair,
        .fields = try f.store.addLocalSpan(&.{ a, b }),
        .next = release_a,
    } }, .test_fixture);
    const incref_b = try f.increfStmt(b, .str, pair_assign);
    const incref_a = try f.increfStmt(a, .str, incref_b);
    const assign_b = try f.assignStr(b, incref_a);
    const body = try f.assignStr(a, assign_b);
    _ = try f.addProc(&.{}, body, .i64);
    // The borrow took its own unit via incref before the owner died and the
    // use-then-release order is sound: incref field, release pair, release
    // field after use. The chain above releases field BEFORE its use, which
    // must fail.
    try testing.expectError(error.Certification, f.certify());
}

test "certify flags an unreleased owned argument consumed twice" {
    var f = try CertifyTest.init(testing.allocator);
    defer f.deinit();
    const value = try f.local(.str);
    const target = try f.local(.i64);
    const callee = try f.store.addProcSpec(.{
        .name = f.store.freshSyntheticSymbol(),
        .identity = LIR.ProcIdentity.forTest(2),
        .args = LIR.LocalSpan.empty(),
        .body = .none,
        .ret_layout = .i64,
    }, .none);
    const ret = try f.ret(target);
    const call = try f.store.addCFStmt(.{ .assign_call = .{
        .target = target,
        .proc = callee,
        .args = try f.store.addLocalSpan(&.{ value, value }),
        .next = ret,
    } }, .test_fixture);
    const body = try f.assignStr(value, call);
    _ = try f.addProc(&.{}, body, .i64);
    try testing.expectError(error.Certification, f.certify());
    try testing.expect(std.mem.find(u8, f.diag.message(), "without an ownership unit") != null);
}

test "certify accepts a doubly-consumed argument with one incref" {
    var f = try CertifyTest.init(testing.allocator);
    defer f.deinit();
    const value = try f.local(.str);
    const target = try f.local(.i64);
    const callee = try f.store.addProcSpec(.{
        .name = f.store.freshSyntheticSymbol(),
        .identity = LIR.ProcIdentity.forTest(1),
        .args = LIR.LocalSpan.empty(),
        .body = .none,
        .ret_layout = .i64,
    }, .none);
    const ret = try f.ret(target);
    const call = try f.store.addCFStmt(.{ .assign_call = .{
        .target = target,
        .proc = callee,
        .args = try f.store.addLocalSpan(&.{ value, value }),
        .next = ret,
    } }, .test_fixture);
    const retain = try f.increfStmt(value, .str, call);
    const body = try f.assignStr(value, retain);
    _ = try f.addProc(&.{}, body, .i64);
    try f.certify();
}

test "certify flags release of a borrowed parameter" {
    var f = try CertifyTest.init(testing.allocator);
    defer f.deinit();
    const param = try f.local(.str);
    const result = try f.local(.i64);
    const ret = try f.ret(result);
    const result_assign = try f.assignI64(result, ret);
    const release = try f.decrefStmt(param, .str, result_assign);
    _ = try f.addProc(&.{param}, release, .i64);

    const sigs = [_]arc_sig.RcSig{arc_sig.RcSig.all_owned.withBorrowedParam(0)};
    try testing.expectError(error.Certification, f.certifyWith(.{ .sigs = &sigs }));
    try testing.expect(std.mem.find(u8, f.diag.message(), "without an ownership unit") != null);
}

test "certify accepts a borrowed parameter used without RC statements" {
    var f = try CertifyTest.init(testing.allocator);
    defer f.deinit();
    const param = try f.local(.str);
    const result = try f.local(.i64);
    const ret = try f.ret(result);
    const result_assign = try f.assignI64(result, ret);
    const use_param = try f.store.addCFStmt(.{ .expect = .{
        .condition = param,
        .next = result_assign,
    } }, .test_fixture);
    _ = try f.addProc(&.{param}, use_param, .i64);

    const sigs = [_]arc_sig.RcSig{arc_sig.RcSig.all_owned.withBorrowedParam(0)};
    try f.certifyWith(.{ .sigs = &sigs });
}

test "certify preserves borrowed parameter lifetime through an owned alias join" {
    var f = try CertifyTest.init(testing.allocator);
    defer f.deinit();
    const param = try f.local(.str);
    const alias = try f.local(.str);
    const result = try f.local(.i64);

    const ret = try f.ret(result);
    const result_assign = try f.assignI64(result, ret);
    const release_replacement = try f.decrefStmt(alias, .str, result_assign);
    const use_param = try f.store.addCFStmt(.{ .expect = .{
        .condition = param,
        .next = release_replacement,
    } }, .test_fixture);
    const replace_alias = try f.assignStr(alias, use_param);
    const release_old_alias = try f.decrefStmt(alias, .str, replace_alias);

    const join_id = f.freshJoinPointId();
    const jump = try f.store.addCFStmt(.{ .jump = .{ .target = join_id } }, .test_fixture);
    const join_stmt = try f.store.addCFStmt(.{ .join = .{
        .id = join_id,
        .params = LIR.LocalSpan.empty(),
        .body = release_old_alias,
        .remainder = jump,
    } }, .test_fixture);
    const retain_alias = try f.increfStmt(alias, .str, join_stmt);
    const bind_alias = try f.store.addCFStmt(.{ .assign_ref = .{
        .target = alias,
        .op = .local(param),
        .next = retain_alias,
    } }, .test_fixture);
    _ = try f.addProc(&.{param}, bind_alias, .i64);

    const sigs = [_]arc_sig.RcSig{arc_sig.RcSig.all_owned.withBorrowedParam(0)};
    try f.certifyWith(.{ .sigs = &sigs });
}

test "certify flags an owned parameter that is never released" {
    var f = try CertifyTest.init(testing.allocator);
    defer f.deinit();
    const param = try f.local(.str);
    const result = try f.local(.i64);
    const ret = try f.ret(result);
    const body = try f.assignI64(result, ret);
    _ = try f.addProc(&.{param}, body, .i64);
    try testing.expectError(error.Certification, f.certify());
    try testing.expect(std.mem.find(u8, f.diag.message(), "leaked") != null);
}

test "certify accepts conditional decref of live payload" {
    var f = try CertifyTest.init(testing.allocator);
    defer f.deinit();
    const payload = try f.local(.str);
    const cond = try f.local(.i64);
    const result = try f.local(.i64);

    const ret = try f.ret(result);
    const conditional_release = try f.decrefIfInitializedStmt(cond, payload, .str, ret);
    const result_assign = try f.assignI64(result, conditional_release);
    const cond_assign = try f.assignI64(cond, result_assign);
    const body = try f.assignStr(payload, cond_assign);
    _ = try f.addProc(&.{}, body, .i64);

    try f.certify();
}

test "certify accepts conditional decref of unbound payload" {
    var f = try CertifyTest.init(testing.allocator);
    defer f.deinit();
    const payload = try f.local(.str);
    const cond = try f.local(.i64);
    const result = try f.local(.i64);

    const ret = try f.ret(result);
    const conditional_release = try f.decrefIfInitializedStmt(cond, payload, .str, ret);
    const result_assign = try f.assignI64(result, conditional_release);
    const body = try f.assignI64(cond, result_assign);
    _ = try f.addProc(&.{}, body, .i64);

    try f.certify();
}

test "certify follows initialized payload switch branch when rc payload is live" {
    var f = try CertifyTest.init(testing.allocator);
    defer f.deinit();
    const payload = try f.local(.str);
    const cond = try f.local(.i64);
    const result = try f.local(.i64);

    const ret = try f.ret(result);
    const initialized_release = try f.decrefStmt(payload, .str, ret);
    const initialized_branch = try f.assignI64(result, initialized_release);
    const uninitialized_branch = try f.assignI64(result, ret);

    const switch_stmt = try f.store.addCFStmt(.{ .switch_initialized_payload = .{
        .cond = cond,
        .payload = payload,
        .initialized_branch = initialized_branch,
        .uninitialized_branch = uninitialized_branch,
    } }, .test_fixture);
    const cond_assign = try f.assignI64(cond, switch_stmt);
    const body = try f.assignStr(payload, cond_assign);
    _ = try f.addProc(&.{}, body, .i64);

    // The uninitialized branch would leak the live payload if the certifier
    // explored both branches. This proves the switch is an explicit
    // initialized-cell test, not an ordinary runtime value switch.
    try f.certify();
}

test "certify follows uninitialized payload switch branch when rc payload is unbound" {
    var f = try CertifyTest.init(testing.allocator);
    defer f.deinit();
    const payload = try f.local(.str);
    const cond = try f.local(.i64);
    const result = try f.local(.i64);

    const ret = try f.ret(result);
    const bad_initialized_release = try f.decrefStmt(payload, .str, ret);
    const initialized_branch = try f.assignI64(result, bad_initialized_release);
    const uninitialized_branch = try f.assignI64(result, ret);

    const switch_stmt = try f.store.addCFStmt(.{ .switch_initialized_payload = .{
        .cond = cond,
        .payload = payload,
        .initialized_branch = initialized_branch,
        .uninitialized_branch = uninitialized_branch,
    } }, .test_fixture);
    const body = try f.assignI64(cond, switch_stmt);
    _ = try f.addProc(&.{}, body, .i64);

    // The initialized branch reads an unbound RC local, so this only passes if
    // the certifier follows the uninitialized branch selected by ownership
    // state.
    try f.certify();
}

test "decref_if_initialized tracks a guarded cell release across aliases" {
    var f = try CertifyTest.init(testing.allocator);
    defer f.deinit();
    const payload = try f.local(.str);
    const alias = try f.local(.str);
    const cond = try f.local(.i64);
    const result = try f.local(.i64);

    const ret = try f.ret(result);
    const release_alias = try f.decrefStmt(alias, .str, ret);
    const second_guarded_release = try f.decrefIfInitializedStmt(cond, payload, .str, release_alias);
    const first_guarded_release = try f.decrefIfInitializedStmt(cond, payload, .str, second_guarded_release);
    const retain_alias = try f.increfStmt(alias, .str, first_guarded_release);
    const bind_alias = try f.store.addCFStmt(.{ .assign_ref = .{
        .target = alias,
        .op = .local(payload),
        .next = retain_alias,
    } }, .test_fixture);
    const result_assign = try f.assignI64(result, bind_alias);
    const cond_assign = try f.assignI64(cond, result_assign);
    const body = try f.assignStr(payload, cond_assign);
    _ = try f.addProc(&.{}, body, .i64);

    // The condition is unchanged, so the second guarded release can run on
    // the same initialized path and must be rejected even though another alias
    // still carries an independent retained unit.
    try testing.expectError(error.Certification, f.certify());
    try testing.expect(std.mem.find(u8, f.diag.message(), "may already have been released") != null);
}

fn conditionalJoinChainWork(field_count: usize) CertifyError!CertifierWorkStats {
    var f = try CertifyTest.init(testing.allocator);
    defer f.deinit();

    var payloads: [16]LIR.LocalId = undefined;
    var conditions: [16]LIR.LocalId = undefined;
    var masks: [16]u64 = undefined;
    const presence = try f.local(.i64);
    const result = try f.local(.i64);
    for (0..field_count) |index| {
        payloads[index] = try f.local(.str);
        conditions[index] = presence;
        masks[index] = @as(u64, 1) << @intCast(index);
    }

    const loop_join = f.freshJoinPointId();
    const ret = try f.ret(result);
    var loop_body = try f.assignI64(result, ret);
    for (payloads[0..field_count], masks[0..field_count]) |payload, mask| {
        loop_body = try f.store.addCFStmt(.{ .decref_if_initialized = .{
            .cond = presence,
            .value = payload,
            .data = try f.store.addStmtRow(LIR.DecrefIfInitializedData, .{
                .cond_mask = mask,
                .rc = CertifyTest.rcHelper(.decref, .str),
            }),
            .next = loop_body,
        } }, .test_fixture);
    }

    var field_flow = try f.store.addCFStmt(.{ .jump = .{ .target = loop_join } }, .test_fixture);
    var field_index = field_count;
    while (field_index > 0) {
        field_index -= 1;
        const field_join = f.freshJoinPointId();
        const initialized_jump = try f.store.addCFStmt(.{ .jump = .{ .target = field_join } }, .test_fixture);
        const uninitialized_jump = try f.store.addCFStmt(.{ .jump = .{ .target = field_join } }, .test_fixture);
        const parsed = try f.local(.str);
        const initialize_payload = try f.store.addCFStmt(.{ .set_local = .{
            .target = payloads[field_index],
            .value = parsed,
            .mode = .initialize_join_param,
            .next = initialized_jump,
        } }, .test_fixture);
        const parse_value = try f.assignStr(parsed, initialize_payload);
        const clear_old_payload = try f.store.addCFStmt(.{ .decref_if_initialized = .{
            .cond = presence,
            .value = payloads[field_index],
            .data = try f.store.addStmtRow(LIR.DecrefIfInitializedData, .{
                .cond_mask = masks[field_index],
                .rc = CertifyTest.rcHelper(.decref, .str),
            }),
            .next = parse_value,
        } }, .test_fixture);
        const choose = try f.store.addCFStmt(.{ .switch_stmt = .{
            .cond = presence,
            .branches = try f.store.addCFSwitchBranches(&[_]LIR.CFSwitchBranch{
                .{ .value = 1, .body = clear_old_payload },
            }),
            .default_branch = uninitialized_jump,
        } }, .test_fixture);
        field_flow = try f.store.addCFStmt(.{ .join = .{
            .id = field_join,
            .params = LIR.LocalSpan.empty(),
            .body = field_flow,
            .remainder = choose,
        } }, .test_fixture);
    }

    const outer_join = try f.store.addCFStmt(.{ .join = .{
        .id = loop_join,
        .params = try f.store.addLocalSpan(payloads[0..field_count]),
        .body = loop_body,
        .remainder = field_flow,
        .extra = try f.store.addOptionalStmtRow(LIR.JoinExtra, .{
            .maybe_uninitialized_params = try f.store.addLocalSpan(payloads[0..field_count]),
            .maybe_uninitialized_conditions = try f.store.addLocalSpan(conditions[0..field_count]),
            .maybe_uninitialized_condition_masks = try f.store.addU64Span(masks[0..field_count]),
        }),
    } }, .test_fixture);
    const body = try f.assignI64(presence, outer_join);
    _ = try f.addProc(&.{}, body, .i64);
    return f.certifyAndMeasureWork();
}

test "certifier keeps conditionally initialized join-chain work linear" {
    const narrow = try conditionalJoinChainWork(4);
    const wide = try conditionalJoinChainWork(8);

    // Doubling a chain may double its structural work plus constants. A 3x
    // bound leaves ample headroom while deterministically rejecting the old
    // one-group-per-field-presence-subset behavior.
    try testing.expect(wide.work_items <= narrow.work_items * 3);
}

test "certify flags uninitialized payload switch branch that reads unbound payload" {
    var f = try CertifyTest.init(testing.allocator);
    defer f.deinit();
    const payload = try f.local(.str);
    const cond = try f.local(.i64);
    const result = try f.local(.i64);

    const ret = try f.ret(result);
    const initialized_branch = try f.assignI64(result, ret);
    const bad_uninitialized_release = try f.decrefStmt(payload, .str, ret);
    const uninitialized_branch = try f.assignI64(result, bad_uninitialized_release);

    const switch_stmt = try f.store.addCFStmt(.{ .switch_initialized_payload = .{
        .cond = cond,
        .payload = payload,
        .initialized_branch = initialized_branch,
        .uninitialized_branch = uninitialized_branch,
    } }, .test_fixture);
    const body = try f.assignI64(cond, switch_stmt);
    _ = try f.addProc(&.{}, body, .i64);

    try testing.expectError(error.Certification, f.certify());
    try testing.expect(std.mem.find(u8, f.diag.message(), "unbound") != null);
}

test "certify compresses maybe-initialized join payload states" {
    var f = try CertifyTest.init(testing.allocator);
    defer f.deinit();
    const payload = try f.local(.str);
    const cond = try f.local(.i64);
    const result = try f.local(.i64);

    const join_id = f.freshJoinPointId();
    const ret = try f.ret(result);
    const conditional_release = try f.decrefIfInitializedStmt(cond, payload, .str, ret);
    const result_assign = try f.assignI64(result, conditional_release);

    const jump_with_payload = try f.store.addCFStmt(.{ .jump = .{ .target = join_id } }, .test_fixture);
    const jump_without_payload = try f.store.addCFStmt(.{ .jump = .{ .target = join_id } }, .test_fixture);
    const release_before_jump = try f.decrefStmt(payload, .str, jump_without_payload);

    const switch_stmt = try f.store.addCFStmt(.{ .switch_stmt = .{
        .cond = cond,
        .branches = try f.store.addCFSwitchBranches(&[_]LIR.CFSwitchBranch{
            .{ .value = 1, .body = jump_with_payload },
        }),
        .default_branch = release_before_jump,
    } }, .test_fixture);
    const join_stmt = try f.store.addCFStmt(.{ .join = .{
        .id = join_id,
        .params = try f.store.addLocalSpan(&.{payload}),
        .body = result_assign,
        .remainder = switch_stmt,
        .extra = try f.store.addOptionalStmtRow(LIR.JoinExtra, .{
            .maybe_uninitialized_params = try f.store.addLocalSpan(&.{payload}),
            .maybe_uninitialized_conditions = try f.store.addLocalSpan(&.{cond}),
            .maybe_uninitialized_condition_masks = try f.store.addU64Span(&.{1}),
        }),
    } }, .test_fixture);
    const cond_assign = try f.assignI64(cond, join_stmt);
    const body = try f.assignStr(payload, cond_assign);
    _ = try f.addProc(&.{}, body, .i64);

    try f.certify();
}

test "certify promotes conditional payload on initialized switch edge" {
    var f = try CertifyTest.init(testing.allocator);
    defer f.deinit();
    const payload = try f.local(.str);
    const presence = try f.local(.i64);
    const result = try f.local(.i64);

    const ret = try f.ret(result);
    const release = try f.decrefStmt(payload, .str, ret);
    const second_initialized = try f.assignI64(result, release);
    const second_uninitialized = try f.assignI64(result, release);
    const second_switch = try f.store.addCFStmt(.{ .switch_initialized_payload = .{
        .cond = presence,
        .payload = payload,
        .initialized_branch = second_initialized,
        .uninitialized_branch = second_uninitialized,
    } }, .test_fixture);
    const first_uninitialized = try f.assignI64(result, ret);
    const first_switch = try f.store.addCFStmt(.{ .switch_initialized_payload = .{
        .cond = presence,
        .payload = payload,
        .initialized_branch = second_switch,
        .uninitialized_branch = first_uninitialized,
    } }, .test_fixture);

    const join_id = f.freshJoinPointId();
    const jump_with_payload = try f.store.addCFStmt(.{ .jump = .{ .target = join_id } }, .test_fixture);
    const jump_without_payload = try f.store.addCFStmt(.{ .jump = .{ .target = join_id } }, .test_fixture);
    const release_before_jump = try f.decrefStmt(payload, .str, jump_without_payload);
    const choose_presence = try f.store.addCFStmt(.{ .switch_stmt = .{
        .cond = presence,
        .branches = try f.store.addCFSwitchBranches(&[_]LIR.CFSwitchBranch{
            .{ .value = 1, .body = jump_with_payload },
        }),
        .default_branch = release_before_jump,
    } }, .test_fixture);
    const join_stmt = try f.store.addCFStmt(.{ .join = .{
        .id = join_id,
        .params = try f.store.addLocalSpan(&.{payload}),
        .body = first_switch,
        .remainder = choose_presence,
        .extra = try f.store.addOptionalStmtRow(LIR.JoinExtra, .{
            .maybe_uninitialized_params = try f.store.addLocalSpan(&.{payload}),
            .maybe_uninitialized_conditions = try f.store.addLocalSpan(&.{presence}),
            .maybe_uninitialized_condition_masks = try f.store.addU64Span(&.{1}),
        }),
    } }, .test_fixture);
    const presence_assign = try f.assignI64(presence, join_stmt);
    const body = try f.assignStr(payload, presence_assign);
    _ = try f.addProc(&.{}, body, .i64);

    // The first switch's initialized edge proves the payload exists. Re-testing
    // that condition therefore follows only the initialized edge; retaining
    // the stale conditional state also explores the unreachable uninitialized
    // edge, where the deliberately invalid release exposes the false path.
    try f.certify();
}

test "certify does not repeat conditional payload work after initialized edge" {
    var f = try CertifyTest.init(testing.allocator);
    defer f.deinit();
    const payload = try f.local(.str);
    const presence = try f.local(.i64);
    const result = try f.local(.i64);

    const ret = try f.ret(result);
    const release = try f.decrefStmt(payload, .str, ret);
    var initialized_branch = try f.assignI64(result, release);
    const uninitialized_branch = try f.assignI64(result, ret);

    // Re-check one proven presence condition enough times that retained
    // conditional state would deterministically exceed the structural work
    // bound below. Wall-clock speed is deliberately irrelevant.
    const repeated_checks = 32;
    for (0..repeated_checks) |_| {
        initialized_branch = try f.store.addCFStmt(.{ .switch_initialized_payload = .{
            .cond = presence,
            .payload = payload,
            .initialized_branch = initialized_branch,
            .uninitialized_branch = uninitialized_branch,
        } }, .test_fixture);
    }

    const join_id = f.freshJoinPointId();
    const jump_with_payload = try f.store.addCFStmt(.{ .jump = .{ .target = join_id } }, .test_fixture);
    const jump_without_payload = try f.store.addCFStmt(.{ .jump = .{ .target = join_id } }, .test_fixture);
    const release_before_jump = try f.decrefStmt(payload, .str, jump_without_payload);
    const choose_presence = try f.store.addCFStmt(.{ .switch_stmt = .{
        .cond = presence,
        .branches = try f.store.addCFSwitchBranches(&[_]LIR.CFSwitchBranch{
            .{ .value = 1, .body = jump_with_payload },
        }),
        .default_branch = release_before_jump,
    } }, .test_fixture);
    const join_stmt = try f.store.addCFStmt(.{ .join = .{
        .id = join_id,
        .params = try f.store.addLocalSpan(&.{payload}),
        .body = initialized_branch,
        .remainder = choose_presence,
        .extra = try f.store.addOptionalStmtRow(LIR.JoinExtra, .{
            .maybe_uninitialized_params = try f.store.addLocalSpan(&.{payload}),
            .maybe_uninitialized_conditions = try f.store.addLocalSpan(&.{presence}),
            .maybe_uninitialized_condition_masks = try f.store.addU64Span(&.{1}),
        }),
    } }, .test_fixture);
    const presence_assign = try f.assignI64(presence, join_stmt);
    const body = try f.assignStr(payload, presence_assign);
    _ = try f.addProc(&.{}, body, .i64);

    const stats = try f.certifyAndMeasureWork();
    try testing.expectEqual(@as(usize, 1), stats.conditional_payload_splits);
    try testing.expectEqual(@as(usize, repeated_checks + 6), stats.work_items);
}

test "certify rejects a mismatched conditional payload guard before refinement" {
    var f = try CertifyTest.init(testing.allocator);
    defer f.deinit();
    const payload = try f.local(.str);
    const presence = try f.local(.i64);
    const unrelated = try f.local(.i64);
    const result = try f.local(.i64);

    const ret = try f.ret(result);
    const release = try f.decrefStmt(payload, .str, ret);
    const initialized = try f.assignI64(result, release);
    const uninitialized = try f.assignI64(result, ret);
    const mismatched_switch = try f.store.addCFStmt(.{ .switch_initialized_payload = .{
        .cond = unrelated,
        .payload = payload,
        .initialized_branch = initialized,
        .uninitialized_branch = uninitialized,
    } }, .test_fixture);

    const join_id = f.freshJoinPointId();
    const jump_with_payload = try f.store.addCFStmt(.{ .jump = .{ .target = join_id } }, .test_fixture);
    const jump_without_payload = try f.store.addCFStmt(.{ .jump = .{ .target = join_id } }, .test_fixture);
    const release_before_jump = try f.decrefStmt(payload, .str, jump_without_payload);
    const choose_presence = try f.store.addCFStmt(.{ .switch_stmt = .{
        .cond = presence,
        .branches = try f.store.addCFSwitchBranches(&[_]LIR.CFSwitchBranch{
            .{ .value = 1, .body = jump_with_payload },
        }),
        .default_branch = release_before_jump,
    } }, .test_fixture);
    const join_stmt = try f.store.addCFStmt(.{ .join = .{
        .id = join_id,
        .params = try f.store.addLocalSpan(&.{payload}),
        .body = mismatched_switch,
        .remainder = choose_presence,
        .extra = try f.store.addOptionalStmtRow(LIR.JoinExtra, .{
            .maybe_uninitialized_params = try f.store.addLocalSpan(&.{payload}),
            .maybe_uninitialized_conditions = try f.store.addLocalSpan(&.{presence}),
            .maybe_uninitialized_condition_masks = try f.store.addU64Span(&.{1}),
        }),
    } }, .test_fixture);
    const unrelated_assign = try f.assignI64(unrelated, join_stmt);
    const presence_assign = try f.assignI64(presence, unrelated_assign);
    const body = try f.assignStr(payload, presence_assign);
    _ = try f.addProc(&.{}, body, .i64);

    try testing.expectError(error.Certification, f.certify());
    try testing.expect(std.mem.find(u8, f.diag.message(), "did not match") != null);
}

test "certify flags branches that disagree at a join" {
    var f = try CertifyTest.init(testing.allocator);
    defer f.deinit();
    const value = try f.local(.str);
    const cond = try f.local(.i64);
    const result = try f.local(.i64);

    const join_id = f.freshJoinPointId();
    const ret = try f.ret(result);
    const release_in_body = try f.decrefStmt(value, .str, ret);
    const result_assign = try f.assignI64(result, release_in_body);

    const jump_a = try f.store.addCFStmt(.{ .jump = .{ .target = join_id } }, .test_fixture);
    const jump_b = try f.store.addCFStmt(.{ .jump = .{ .target = join_id } }, .test_fixture);
    // Branch B releases the value before jumping; branch A does not.
    const branch_b = try f.decrefStmt(value, .str, jump_b);

    const switch_stmt = try f.store.addCFStmt(.{ .switch_stmt = .{
        .cond = cond,
        .branches = try f.store.addCFSwitchBranches(&[_]LIR.CFSwitchBranch{
            .{ .value = 1, .body = jump_a },
        }),
        .default_branch = branch_b,
    } }, .test_fixture);
    const join_stmt = try f.store.addCFStmt(.{ .join = .{
        .id = join_id,
        .params = LIR.LocalSpan.empty(),
        .body = result_assign,
        .remainder = switch_stmt,
    } }, .test_fixture);
    const cond_assign = try f.assignI64(cond, join_stmt);
    const body = try f.assignStr(value, cond_assign);
    _ = try f.addProc(&.{}, body, .i64);
    // The disagreement weakens the join's entry assumption to unbound, and
    // re-certifying the body flags the release of the unbound name.
    try testing.expectError(error.Certification, f.certify());
    try testing.expect(std.mem.find(u8, f.diag.message(), "unbound") != null);
}

fn certifyDistinctBorrowLenders(release_last_lender: bool) (CertifyError || error{ TestUnexpectedResult, TestExpectedError, TestUnexpectedError, NoSpaceLeft })!void {
    var f = try CertifyTest.init(testing.allocator);
    defer f.deinit();
    var owners: [12]LIR.LocalId = undefined;
    for (&owners) |*owner| owner.* = try f.local(f.pair_str);
    const field = try f.local(.str);
    const cond = try f.local(.i64);
    const result = try f.local(.u64);
    const join_id = f.freshJoinPointId();

    var body = try f.ret(result);
    for (owners) |owner| body = try f.decrefStmt(owner, f.pair_str, body);
    body = try f.store.addCFStmt(.{ .assign_low_level = .{
        .target = result,
        .op = .str_count_utf8_bytes,
        .rc_effect = try f.store.addRcEffect(LIR.LowLevel.str_count_utf8_bytes.rcEffect()),
        .args = try f.store.addLocalSpan(&.{field}),
        .next = body,
    } }, .test_fixture);

    var branches: [owners.len]LIR.CFSwitchBranch = undefined;
    for (owners, &branches, 0..) |owner, *branch, index| {
        const jump = try f.store.addCFStmt(.{ .jump = .{ .target = join_id } }, .test_fixture);
        const read = try f.store.addCFStmt(.{ .assign_ref = .{
            .target = field,
            .op = .field(owner, 0),
            .next = if (release_last_lender and index == owners.len - 1)
                try f.decrefStmt(owner, f.pair_str, jump)
            else
                jump,
        } }, .test_fixture);
        branch.* = .{ .value = @intCast(index), .body = read };
    }
    const choose = try f.store.addCFStmt(.{ .switch_stmt = .{
        .cond = cond,
        .branches = try f.store.addCFSwitchBranches(&branches),
        .default_branch = branches[0].body,
    } }, .test_fixture);
    const join = try f.store.addCFStmt(.{ .join = .{
        .id = join_id,
        .params = .empty(),
        .body = body,
        .remainder = choose,
    } }, .test_fixture);
    _ = try f.addProc(&owners, try f.assignI64(cond, join), .u64);
    if (release_last_lender) {
        try testing.expectError(error.Certification, f.certify());
        errdefer std.debug.print("{s}\n", .{f.diag.message()});
        var buffer: [96]u8 = undefined;
        const expected = try std.fmt.bufPrint(&buffer, "use of unbound refcounted local {d}", .{@backingInt(field)});
        try testing.expect(std.mem.find(u8, f.diag.message(), expected) != null);
    } else {
        f.certify() catch |err| {
            std.debug.print("{s}\n", .{f.diag.message()});
            return err;
        };
    }
}

test "certify preserves distinct borrow lenders beyond eight join arrivals" {
    try certifyDistinctBorrowLenders(false);
}

test "certify rejects a dead lender among distinct borrow lenders" {
    try certifyDistinctBorrowLenders(true);
}

test "certify accepts agreeing jumps through a join" {
    var f = try CertifyTest.init(testing.allocator);
    defer f.deinit();
    const value = try f.local(.str);
    const cond = try f.local(.i64);
    const result = try f.local(.i64);

    const join_id = f.freshJoinPointId();
    const ret = try f.ret(result);
    const release_in_body = try f.decrefStmt(value, .str, ret);
    const result_assign = try f.assignI64(result, release_in_body);

    const jump_a = try f.store.addCFStmt(.{ .jump = .{ .target = join_id } }, .test_fixture);
    const jump_b = try f.store.addCFStmt(.{ .jump = .{ .target = join_id } }, .test_fixture);

    const switch_stmt = try f.store.addCFStmt(.{ .switch_stmt = .{
        .cond = cond,
        .branches = try f.store.addCFSwitchBranches(&[_]LIR.CFSwitchBranch{
            .{ .value = 1, .body = jump_a },
        }),
        .default_branch = jump_b,
    } }, .test_fixture);
    const join_stmt = try f.store.addCFStmt(.{ .join = .{
        .id = join_id,
        .params = LIR.LocalSpan.empty(),
        .body = result_assign,
        .remainder = switch_stmt,
    } }, .test_fixture);
    const cond_assign = try f.assignI64(cond, join_stmt);
    const body = try f.assignStr(value, cond_assign);
    _ = try f.addProc(&.{}, body, .i64);
    try f.certify();
}

test "certify preserves payload lender when retained holder crosses join" {
    var f = try CertifyTest.init(testing.allocator);
    defer f.deinit();
    const owner = try f.local(f.pair_str);
    const field = try f.local(.str);
    const retained_holder = try f.local(f.pair_str);
    const holder_other = try f.local(.str);
    const result = try f.local(.i64);

    const join_id = f.freshJoinPointId();
    const ret = try f.ret(result);
    const result_assign = try f.assignI64(result, ret);
    const use_field = try f.store.addCFStmt(.{ .expect = .{
        .condition = field,
        .next = result_assign,
    } }, .test_fixture);
    const release_holder = try f.decrefStmt(retained_holder, f.pair_str, use_field);
    const jump = try f.store.addCFStmt(.{ .jump = .{ .target = join_id } }, .test_fixture);
    const join_stmt = try f.store.addCFStmt(.{ .join = .{
        .id = join_id,
        .params = LIR.LocalSpan.empty(),
        .body = release_holder,
        .remainder = jump,
    } }, .test_fixture);
    const holder_assign = try f.store.addCFStmt(.{ .assign_struct = .{
        .target = retained_holder,
        .fields = try f.store.addLocalSpan(&.{ field, holder_other }),
        .next = join_stmt,
    } }, .test_fixture);
    const assign_holder_other = try f.assignStr(holder_other, holder_assign);
    const retain_field = try f.increfStmt(field, .str, assign_holder_other);
    const field_read = try f.store.addCFStmt(.{ .assign_ref = .{
        .target = field,
        .op = .field(owner, 0),
        .next = retain_field,
    } }, .test_fixture);
    _ = try f.addProc(&.{owner}, field_read, .i64);

    const sigs = [_]arc_sig.RcSig{arc_sig.RcSig.all_owned.withBorrowedParam(0)};
    try f.certifyWith(.{ .sigs = &sigs });
}

test "issue 13305 certify carries a record field through its second read after borrowing the first" {
    var f = try CertifyTest.init(testing.allocator);
    defer f.deinit();
    const record_layout = try f.layouts.putStructFields(&.{.{ .index = 0, .layout = .str }});
    const record = try f.local(record_layout);
    const borrowed = try f.local(.str);
    const owned = try f.local(.str);
    const length = try f.local(.u64);
    const outer = f.freshJoinPointId();
    const inner = f.freshJoinPointId();

    // Both reads name the same string. Measuring its length borrows it;
    // releasing the second read then spends the record's only stored unit.
    const release = try f.decrefStmt(owned, .str, try f.ret(length));
    const jump_outer = try f.store.addCFStmt(.{ .jump = .{ .target = outer } }, .test_fixture);
    const measure = try f.store.addCFStmt(.{ .assign_low_level = .{
        .target = length,
        .op = .str_count_utf8_bytes,
        .rc_effect = try f.store.addRcEffect(LIR.LowLevel.str_count_utf8_bytes.rcEffect()),
        .args = try f.store.addLocalSpan(&.{borrowed}),
        .next = jump_outer,
    } }, .test_fixture);
    const jump_inner = try f.store.addCFStmt(.{ .jump = .{ .target = inner } }, .test_fixture);
    const inner_join = try f.store.addCFStmt(.{ .join = .{
        .id = inner,
        .params = .empty(),
        .body = measure,
        .remainder = jump_inner,
    } }, .test_fixture);
    const outer_join = try f.store.addCFStmt(.{ .join = .{
        .id = outer,
        .params = .empty(),
        .body = release,
        .remainder = inner_join,
    } }, .test_fixture);
    const second_read = try takeFieldStmt(&f, owned, record, 0, outer_join);
    const body = try fieldReadStmt(&f, borrowed, record, 0, second_read);
    _ = try f.addProc(&.{record}, body, .u64);
    errdefer std.debug.print("{s}\n", .{f.diag.message()});
    try f.certify();
}

/// A record's two units, its own and with `retain` a retained one, are each
/// dismantled through their own alias: a take and a residual release apiece.
fn buildRecordDismantledTwice(f: *CertifyTest, retain: bool) Allocator.Error!void {
    const first = try f.local(.str);
    const second = try f.local(.str);
    const record = try f.local(f.pair_str);
    const left = try f.local(f.pair_str);
    const left_taken = try f.local(.str);
    const left_residual = try f.local(.str);
    const right = try f.local(f.pair_str);
    const right_taken = try f.local(.str);
    const right_residual = try f.local(.str);
    const result = try f.local(.i64);

    const ret = try f.ret(result);
    const assign_result = try f.assignI64(result, ret);
    const release_right_taken = try f.decrefStmt(right_taken, .str, assign_result);
    const release_right_residual = try f.decrefStmt(right_residual, .str, release_right_taken);
    const take_right_residual = try takeFieldStmt(f, right_residual, right, 1, release_right_residual);
    const take_right = try takeFieldStmt(f, right_taken, right, 0, take_right_residual);
    const alias_right = try f.store.addCFStmt(.{ .assign_ref = .{
        .target = right,
        .op = .local(record),
        .next = take_right,
    } }, .test_fixture);
    const release_left_taken = try f.decrefStmt(left_taken, .str, alias_right);
    const release_left_residual = try f.decrefStmt(left_residual, .str, release_left_taken);
    const take_left_residual = try takeFieldStmt(f, left_residual, left, 0, release_left_residual);
    const take_left = try takeFieldStmt(f, left_taken, left, 1, take_left_residual);
    const retain_left = if (retain) try f.increfStmt(left, f.pair_str, take_left) else take_left;
    const alias_left = try f.store.addCFStmt(.{ .assign_ref = .{
        .target = left,
        .op = .local(record),
        .next = retain_left,
    } }, .test_fixture);
    const make_record = try f.store.addCFStmt(.{ .assign_struct = .{
        .target = record,
        .fields = try f.store.addLocalSpan(&.{ first, second }),
        .next = alias_left,
    } }, .test_fixture);
    const assign_second = try f.assignStr(second, make_record);
    const body = try f.assignStr(first, assign_second);
    _ = try f.addProc(&.{}, body, .i64);
}

test "certify accepts dismantling a retained record's two units through separate aliases" {
    var f = try CertifyTest.init(testing.allocator);
    defer f.deinit();
    try buildRecordDismantledTwice(&f, true);
    try f.certify();
}

test "certify rejects dismantling a record's only unit twice" {
    var f = try CertifyTest.init(testing.allocator);
    defer f.deinit();
    try buildRecordDismantledTwice(&f, false);
    try testing.expectError(error.Certification, f.certify());
}

/// A payload view holds no unit of its own; its record's unit is stored in
/// the tag. Takes and a residual release dismantle one unit of the view,
/// then its copy enters a join whose body dismantles the copy. With `retain`
/// the copy's incref supplies that dismantled unit and the tag's stored unit
/// crosses the join intact; without it the stored unit is the one already
/// dismantled.
fn buildPayloadViewDismantledBeforeJoin(f: *CertifyTest, retain: bool) Allocator.Error!void {
    const tag_layout = try f.layouts.putTagUnion(&[_]layout_mod.Idx{
        try f.layouts.ensureZstLayout(),
        f.pair_str,
    });
    const first = try f.local(.str);
    const second = try f.local(.str);
    const record = try f.local(f.pair_str);
    const tag_value = try f.local(tag_layout);
    const view = try f.local(f.pair_str);
    const copy = try f.local(f.pair_str);
    const taken = try f.local(.str);
    const residual = try f.local(.str);
    const state = try f.local(f.pair_str);
    const state_first = try f.local(.str);
    const state_second = try f.local(.str);
    const result = try f.local(.i64);

    const join_id = f.freshJoinPointId();
    const ret = try f.ret(result);
    const assign_result = try f.assignI64(result, ret);
    const release_state_second = try f.decrefStmt(state_second, .str, assign_result);
    const take_state_second = try takeFieldStmt(f, state_second, state, 1, release_state_second);
    const release_state_first = try f.decrefStmt(state_first, .str, take_state_second);
    const take_state_first = try takeFieldStmt(f, state_first, state, 0, release_state_first);
    const jump = try f.store.addCFStmt(.{ .jump = .{ .target = join_id } }, .test_fixture);
    const initialize = try f.store.addCFStmt(.{ .set_local = .{
        .target = state,
        .value = copy,
        .mode = .initialize_join_param,
        .next = jump,
    } }, .test_fixture);
    const join_stmt = try f.store.addCFStmt(.{ .join = .{
        .id = join_id,
        .params = try f.store.addLocalSpan(&.{state}),
        .body = take_state_first,
        .remainder = initialize,
    } }, .test_fixture);
    const release_residual = try f.decrefStmt(residual, .str, join_stmt);
    const take_residual = try takeFieldStmt(f, residual, view, 0, release_residual);
    const release_taken = try f.decrefStmt(taken, .str, take_residual);
    const take = try takeFieldStmt(f, taken, view, 1, release_taken);
    const retain_copy = if (retain) try f.increfStmt(copy, f.pair_str, take) else take;
    const alias_copy = try f.store.addCFStmt(.{ .assign_ref = .{
        .target = copy,
        .op = .local(view),
        .next = retain_copy,
    } }, .test_fixture);
    const project = try f.store.addCFStmt(.{ .assign_ref = .{
        .target = view,
        .op = .tagPayloadStruct(tag_value, 1, 1),
        .extra = try f.store.addOptionalStmtRow(LIR.RefExtra, .{
            .take_kind = .take,
        }),
        .next = alias_copy,
    } }, .test_fixture);
    const make_tag = try f.store.addCFStmt(.{ .assign_tag = .{
        .target = tag_value,
        .variant_index = 1,
        .discriminant = 1,
        .payload = record,
        .next = project,
    } }, .test_fixture);
    const make_record = try f.store.addCFStmt(.{ .assign_struct = .{
        .target = record,
        .fields = try f.store.addLocalSpan(&.{ first, second }),
        .next = make_tag,
    } }, .test_fixture);
    const assign_second = try f.assignStr(second, make_record);
    const body = try f.assignStr(first, assign_second);
    _ = try f.addProc(&.{}, body, .i64);
}

test "certify carries a payload view's stored unit into a join after its retained unit is dismantled" {
    var f = try CertifyTest.init(testing.allocator);
    defer f.deinit();
    try buildPayloadViewDismantledBeforeJoin(&f, true);
    try f.certify();
}

test "certify rejects dismantling a payload view in a join after its only unit was dismantled" {
    var f = try CertifyTest.init(testing.allocator);
    defer f.deinit();
    try buildPayloadViewDismantledBeforeJoin(&f, false);
    try testing.expectError(error.Certification, f.certify());
    try testing.expect(std.mem.find(u8, f.diag.message(), "use of dead refcounted local") != null);
}

/// A payload view of `tag_value` enters a join with a retain after the write,
/// and the join's body releases both the parameter and the whole tag.
fn buildPayloadViewEnteringJoin(f: *CertifyTest, param_unit: LIR.JoinParamUnit) Allocator.Error!void {
    const tag_layout = try f.layouts.putTagUnion(&[_]layout_mod.Idx{
        try f.layouts.ensureZstLayout(),
        f.pair_str,
    });
    const tag_value = try f.local(tag_layout);
    const view = try f.local(f.pair_str);
    const state = try f.local(f.pair_str);
    const result = try f.local(.i64);

    const join_id = f.freshJoinPointId();
    const ret = try f.ret(result);
    const assign_result = try f.assignI64(result, ret);
    const release_tag = try f.decrefStmt(tag_value, tag_layout, assign_result);
    const release_state = try f.decrefStmt(state, f.pair_str, release_tag);
    const jump = try f.store.addCFStmt(.{ .jump = .{ .target = join_id } }, .test_fixture);
    const retain = try f.increfStmt(state, f.pair_str, jump);
    const initialize = try f.store.addCFStmt(.{ .set_local = .{
        .target = state,
        .value = view,
        .mode = .initialize_join_param,
        .param_unit = param_unit,
        .next = retain,
    } }, .test_fixture);
    const join_stmt = try f.store.addCFStmt(.{ .join = .{
        .id = join_id,
        .params = try f.store.addLocalSpan(&.{state}),
        .body = release_state,
        .remainder = initialize,
    } }, .test_fixture);
    const body = try f.store.addCFStmt(.{ .assign_ref = .{
        .target = view,
        .op = .tagPayloadStruct(tag_value, 1, 1),
        .next = join_stmt,
    } }, .test_fixture);
    _ = try f.addProc(&.{tag_value}, body, .i64);
}

test "certify keeps a tag whole when a view of its payload enters a join retained" {
    var f = try CertifyTest.init(testing.allocator);
    defer f.deinit();
    try buildPayloadViewEnteringJoin(&f, .retained);
    errdefer std.debug.print("{s}\n", .{f.diag.message()});
    try f.certify();
}

test "certify rejects releasing a tag whole after its payload moved into a join" {
    var f = try CertifyTest.init(testing.allocator);
    defer f.deinit();
    try buildPayloadViewEnteringJoin(&f, .moved);
    try testing.expectError(error.Certification, f.certify());
    try testing.expect(std.mem.find(u8, f.diag.message(), "whole release of partially dismantled") != null);
}

test "certify a field borrow after dismantling one of a projected record's two units" {
    try checkProjectedRecordBorrow(false);
}

test "certify rejects the same borrow after the parent slot was also spent" {
    try checkProjectedRecordBorrow(true);
}

fn checkProjectedRecordBorrow(spend_parent: bool) (CertifyError || error{ TestExpectedError, TestUnexpectedError, TestUnexpectedResult })!void {
    var f = try CertifyTest.init(testing.allocator);
    defer f.deinit();
    const record_layout = try f.layouts.putStructFields(&.{.{ .index = 0, .layout = .str }});
    const parent_layout = try f.layouts.putStructFields(&.{ .{ .index = 0, .layout = record_layout }, .{ .index = 1, .layout = .str } });
    const parent = try f.local(parent_layout);
    const record = try f.local(record_layout);
    const spent = try f.local(.str);
    const borrowed = try f.local(.str);
    const length = try f.local(.u64);

    // A take out of the parent supplies the original record; retaining it
    // supplies a second unit. Releasing one via its sole field does not
    // invalidate a borrow from the record that is still owed a release.
    // Leave a distinct live unit in the parent: being live is not evidence
    // that the parent still owns the record's slot.
    const sibling = try f.local(.str);
    var body = try takeFieldStmt(&f, sibling, parent, 1, try f.decrefStmt(sibling, .str, try f.ret(length)));
    if (!spend_parent) body = try f.decrefStmt(record, record_layout, body);
    body = try f.store.addCFStmt(.{ .assign_low_level = .{
        .target = length,
        .op = .str_count_utf8_bytes,
        .rc_effect = try f.store.addRcEffect(LIR.LowLevel.str_count_utf8_bytes.rcEffect()),
        .args = try f.store.addLocalSpan(&.{borrowed}),
        .next = body,
    } }, .test_fixture);
    body = try fieldReadStmt(&f, borrowed, record, 0, body);
    if (spend_parent) body = try f.decrefStmt(record, record_layout, body);
    body = try takeFieldStmt(&f, spent, record, 0, try f.decrefStmt(spent, .str, body));
    body = try f.increfStmt(record, record_layout, body);
    body = try takeFieldStmt(&f, record, parent, 0, body);
    _ = try f.addProc(&.{parent}, body, .u64);
    errdefer std.debug.print("{s}\n", .{f.diag.message()});
    if (spend_parent) {
        try testing.expectError(error.Certification, f.certify());
        try testing.expect(std.mem.find(u8, f.diag.message(), "stored unit was taken") != null or
            std.mem.find(u8, f.diag.message(), "use of dead refcounted local") != null);
    } else try f.certify();
}

/// A payload taken from a tag borrows the tag's stored unit until it is
/// consumed, and an incref gives it a unit of its own. An inner join whose
/// region never names the payload enters with the payload in its frame, and
/// the inner body jumps to an outer join whose body spends both units. The
/// tag's stored unit is named only by the tag, which nothing reads again, so
/// the frame must carry the tag along with the payload. Without
/// `release_both` the outer body spends only one of the two units.
fn buildTakenPayloadInInnerJoinFrame(f: *CertifyTest, release_both: bool) Allocator.Error!void {
    const tag_layout = try f.layouts.putTagUnion(&[_]layout_mod.Idx{
        try f.layouts.ensureZstLayout(),
        .str,
    });
    const text = try f.local(.str);
    const tag_value = try f.local(tag_layout);
    const payload = try f.local(.str);
    const result = try f.local(.i64);

    const outer_id = f.freshJoinPointId();
    const inner_id = f.freshJoinPointId();
    const ret = try f.ret(result);
    const assign_result = try f.assignI64(result, ret);
    const release_stored = try f.decrefStmt(payload, .str, assign_result);
    const outer_body = if (release_both) try f.decrefStmt(payload, .str, release_stored) else release_stored;
    const jump_outer = try f.store.addCFStmt(.{ .jump = .{ .target = outer_id } }, .test_fixture);
    const jump_inner = try f.store.addCFStmt(.{ .jump = .{ .target = inner_id } }, .test_fixture);
    const inner_join = try f.store.addCFStmt(.{ .join = .{
        .id = inner_id,
        .params = try f.store.addLocalSpan(&.{}),
        .body = jump_outer,
        .remainder = jump_inner,
    } }, .test_fixture);
    const outer_join = try f.store.addCFStmt(.{ .join = .{
        .id = outer_id,
        .params = try f.store.addLocalSpan(&.{}),
        .body = outer_body,
        .remainder = inner_join,
    } }, .test_fixture);
    const retain_payload = try f.increfStmt(payload, .str, outer_join);
    const take = try f.store.addCFStmt(.{ .assign_ref = .{
        .target = payload,
        .op = .tagPayloadStruct(tag_value, 1, 1),
        .extra = try f.store.addOptionalStmtRow(LIR.RefExtra, .{
            .take_kind = .take,
        }),
        .next = retain_payload,
    } }, .test_fixture);
    const make_tag = try f.store.addCFStmt(.{ .assign_tag = .{
        .target = tag_value,
        .variant_index = 1,
        .discriminant = 1,
        .payload = text,
        .next = take,
    } }, .test_fixture);
    const body = try f.assignStr(text, make_tag);
    _ = try f.addProc(&.{}, body, .i64);
}

test "certify carries a taken payload's stored unit through an inner join's frame" {
    var f = try CertifyTest.init(testing.allocator);
    defer f.deinit();
    try buildTakenPayloadInInnerJoinFrame(&f, true);
    try f.certify();
}

test "certify flags a leaked unit of a taken payload carried through an inner join's frame" {
    var f = try CertifyTest.init(testing.allocator);
    defer f.deinit();
    try buildTakenPayloadInInnerJoinFrame(&f, false);
    try testing.expectError(error.Certification, f.certify());
    try testing.expect(std.mem.find(u8, f.diag.message(), "leaked") != null);
}

test "certify preserves an owned payload's dormant lender across a join" {
    var f = try CertifyTest.init(testing.allocator);
    defer f.deinit();
    const owner = try f.local(f.pair_str);
    const field = try f.local(.str);
    const result = try f.local(.i64);

    const join_id = f.freshJoinPointId();
    const ret = try f.ret(result);
    const release_owner = try f.decrefStmt(owner, f.pair_str, ret);
    const result_assign = try f.assignI64(result, release_owner);
    const use_field = try f.store.addCFStmt(.{ .expect = .{
        .condition = field,
        .next = result_assign,
    } }, .test_fixture);
    const release_surplus = try f.decrefStmt(field, .str, use_field);
    const jump = try f.store.addCFStmt(.{ .jump = .{ .target = join_id } }, .test_fixture);
    const join_stmt = try f.store.addCFStmt(.{ .join = .{
        .id = join_id,
        .params = LIR.LocalSpan.empty(),
        .body = release_surplus,
        .remainder = jump,
    } }, .test_fixture);
    const retain_field = try f.increfStmt(field, .str, join_stmt);
    const field_read = try f.store.addCFStmt(.{ .assign_ref = .{
        .target = field,
        .op = .field(owner, 0),
        .next = retain_field,
    } }, .test_fixture);
    _ = try f.addProc(&.{owner}, field_read, .i64);

    try f.certify();
}

test "certify preserves a holder alternative to a payload lender across a join" {
    var f = try CertifyTest.init(testing.allocator);
    defer f.deinit();
    const owner = try f.local(f.pair_str);
    const field = try f.local(.str);
    const holder = try f.local(f.pair_str);
    const holder_other = try f.local(.str);
    const result = try f.local(.i64);

    const join_id = f.freshJoinPointId();
    const ret = try f.ret(result);
    const release_holder = try f.decrefStmt(holder, f.pair_str, ret);
    const result_assign = try f.assignI64(result, release_holder);
    const use_field = try f.store.addCFStmt(.{ .expect = .{
        .condition = field,
        .next = result_assign,
    } }, .test_fixture);
    const release_owner = try f.decrefStmt(owner, f.pair_str, use_field);
    const jump = try f.store.addCFStmt(.{ .jump = .{ .target = join_id } }, .test_fixture);
    const join_stmt = try f.store.addCFStmt(.{ .join = .{
        .id = join_id,
        .params = LIR.LocalSpan.empty(),
        .body = release_owner,
        .remainder = jump,
    } }, .test_fixture);
    const holder_assign = try f.store.addCFStmt(.{ .assign_struct = .{
        .target = holder,
        .fields = try f.store.addLocalSpan(&.{ field, holder_other }),
        .next = join_stmt,
    } }, .test_fixture);
    const assign_holder_other = try f.assignStr(holder_other, holder_assign);
    const retain_field = try f.increfStmt(field, .str, assign_holder_other);
    const field_read = try f.store.addCFStmt(.{ .assign_ref = .{
        .target = field,
        .op = .field(owner, 0),
        .next = retain_field,
    } }, .test_fixture);
    _ = try f.addProc(&.{owner}, field_read, .i64);

    try f.certify();
}

test "a fully claimed holder does not keep a stale alias live across a join" {
    var f = try CertifyTest.init(testing.allocator);
    defer f.deinit();
    const holder_layout = try f.layouts.putStructFields(&.{.{ .index = 0, .layout = .str }});
    const payload = try f.local(.str);
    const holder = try f.local(holder_layout);
    const taken = try f.local(.str);
    const result = try f.local(.i64);

    const ret = try f.ret(result);
    const result_assign = try f.assignI64(result, ret);
    const use_stale_payload = try f.store.addCFStmt(.{ .expect = .{
        .condition = payload,
        .next = result_assign,
    } }, .test_fixture);
    const join_id = f.freshJoinPointId();
    const jump = try f.store.addCFStmt(.{ .jump = .{ .target = join_id } }, .test_fixture);
    const release_taken = try f.decrefStmt(taken, .str, jump);
    const take = try fieldReadStmt(&f, taken, holder, 0, release_taken);
    const make_holder = try f.store.addCFStmt(.{ .assign_struct = .{
        .target = holder,
        .fields = try f.store.addLocalSpan(&.{payload}),
        .next = take,
    } }, .test_fixture);
    const join = try f.store.addCFStmt(.{ .join = .{
        .id = join_id,
        .params = LIR.LocalSpan.empty(),
        .body = use_stale_payload,
        .remainder = make_holder,
    } }, .test_fixture);
    const body = try f.assignStr(payload, join);
    _ = try f.addProc(&.{}, body, .i64);

    try testing.expectError(error.Certification, f.certify());
    try testing.expect(std.mem.find(u8, f.diag.message(), "unbound") != null);
}

test "certify drops a dead dormant lender from an owned join value" {
    var f = try CertifyTest.init(testing.allocator);
    defer f.deinit();
    const owner = try f.local(f.pair_str);
    const field = try f.local(.str);
    const result = try f.local(.i64);

    const join_id = f.freshJoinPointId();
    const ret = try f.ret(result);
    const result_assign = try f.assignI64(result, ret);
    const release_field = try f.decrefStmt(field, .str, result_assign);
    const jump = try f.store.addCFStmt(.{ .jump = .{ .target = join_id } }, .test_fixture);
    const join_stmt = try f.store.addCFStmt(.{ .join = .{
        .id = join_id,
        .params = LIR.LocalSpan.empty(),
        .body = release_field,
        .remainder = jump,
    } }, .test_fixture);
    const release_owner = try f.decrefStmt(owner, f.pair_str, join_stmt);
    const retain_field = try f.increfStmt(field, .str, release_owner);
    const field_read = try f.store.addCFStmt(.{ .assign_ref = .{
        .target = field,
        .op = .field(owner, 0),
        .next = retain_field,
    } }, .test_fixture);
    _ = try f.addProc(&.{owner}, field_read, .i64);

    try f.certify();
}

test "certify rejects a join value after every dormant lifetime alternative dies" {
    var f = try CertifyTest.init(testing.allocator);
    defer f.deinit();
    const owner = try f.local(f.pair_str);
    const field = try f.local(.str);
    const holder = try f.local(f.pair_str);
    const holder_other = try f.local(.str);
    const result = try f.local(.i64);

    const join_id = f.freshJoinPointId();
    const ret = try f.ret(result);
    const result_assign = try f.assignI64(result, ret);
    const use_field = try f.store.addCFStmt(.{ .expect = .{
        .condition = field,
        .next = result_assign,
    } }, .test_fixture);
    const release_holder = try f.decrefStmt(holder, f.pair_str, use_field);
    const release_owner = try f.decrefStmt(owner, f.pair_str, release_holder);
    const jump = try f.store.addCFStmt(.{ .jump = .{ .target = join_id } }, .test_fixture);
    const join_stmt = try f.store.addCFStmt(.{ .join = .{
        .id = join_id,
        .params = LIR.LocalSpan.empty(),
        .body = release_owner,
        .remainder = jump,
    } }, .test_fixture);
    const holder_assign = try f.store.addCFStmt(.{ .assign_struct = .{
        .target = holder,
        .fields = try f.store.addLocalSpan(&.{ field, holder_other }),
        .next = join_stmt,
    } }, .test_fixture);
    const assign_holder_other = try f.assignStr(holder_other, holder_assign);
    const retain_field = try f.increfStmt(field, .str, assign_holder_other);
    const field_read = try f.store.addCFStmt(.{ .assign_ref = .{
        .target = field,
        .op = .field(owner, 0),
        .next = retain_field,
    } }, .test_fixture);
    _ = try f.addProc(&.{owner}, field_read, .i64);

    try testing.expectError(error.Certification, f.certify());
    try testing.expect(std.mem.find(u8, f.diag.message(), "dead") != null);
}

test "certify preserves deep ABI lender when join body releases retained intermediate" {
    // Repro for https://github.com/roc-lang/roc/issues/10471
    // The inner field remains borrowed from the ABI-live owner after the
    // retained intermediate field is released inside the join body.
    var f = try CertifyTest.init(testing.allocator);
    defer f.deinit();

    const nested_pair = try f.layouts.putStructFields(&[_]layout_mod.StructField{
        .{ .index = 0, .layout = f.pair_str },
    });
    const owner = try f.local(nested_pair);
    const retained_intermediate = try f.local(f.pair_str);
    const inner_field = try f.local(.str);
    const result = try f.local(.i64);

    const join_id = f.freshJoinPointId();
    const ret = try f.ret(result);
    const result_assign = try f.assignI64(result, ret);
    const use_inner_field = try f.store.addCFStmt(.{ .expect = .{
        .condition = inner_field,
        .next = result_assign,
    } }, .test_fixture);
    const release_intermediate = try f.decrefStmt(retained_intermediate, f.pair_str, use_inner_field);
    const jump = try f.store.addCFStmt(.{ .jump = .{ .target = join_id } }, .test_fixture);
    const join_stmt = try f.store.addCFStmt(.{ .join = .{
        .id = join_id,
        .params = LIR.LocalSpan.empty(),
        .body = release_intermediate,
        .remainder = jump,
    } }, .test_fixture);
    const read_inner_field = try f.store.addCFStmt(.{ .assign_ref = .{
        .target = inner_field,
        .op = .field(retained_intermediate, 0),
        .next = join_stmt,
    } }, .test_fixture);
    const retain_intermediate = try f.increfStmt(retained_intermediate, f.pair_str, read_inner_field);
    const read_intermediate = try f.store.addCFStmt(.{ .assign_ref = .{
        .target = retained_intermediate,
        .op = .field(owner, 0),
        .next = retain_intermediate,
    } }, .test_fixture);
    _ = try f.addProc(&.{owner}, read_intermediate, .i64);

    const sigs = [_]arc_sig.RcSig{arc_sig.RcSig.all_owned.withBorrowedParam(0)};
    try f.certifyWith(.{ .sigs = &sigs });
}

/// Builds the issue-9658 loop shape: `k` refcounted mutable locals whose
/// alias groups merge and re-split across nested loop iterations. Branch i
/// of the loop body retains x[i], releases x[i+1]'s old binding, re-aliases
/// x[i+1] onto x[i], and jumps back, so every name always carries one unit
/// and every alias class's balance equals its size—valid on every path,
/// but the distinct must-alias partitions reaching the join grow like the
/// Bell number of `k` when enumerated. The default branch releases every
/// name once and returns.
const AliasLoopInjection = enum {
    none,
    /// Branch 0 drops the release of x[1]'s old binding before re-aliasing:
    /// a per-iteration leak (the orphaned unit cannot reach the join).
    leak_on_rebind,
    /// The exit path releases x[0] twice.
    double_release_on_exit,
    /// The exit path uses x[0] after releasing every name.
    use_after_release_on_exit,
};

fn buildAliasLoop(f: *CertifyTest, comptime k: usize, injection: AliasLoopInjection) Allocator.Error!void {
    var locals: [k]LIR.LocalId = undefined;
    for (&locals) |*local| local.* = try f.local(.str);
    const cond = try f.local(.i64);
    const result = try f.local(.i64);
    const join_id = f.freshJoinPointId();

    // Exit path: release every name once, then return.
    const ret = try f.ret(result);
    var exit_head = try f.assignI64(result, ret);
    if (injection == .use_after_release_on_exit) {
        exit_head = try f.store.addCFStmt(.{ .expect = .{ .condition = locals[0], .next = exit_head } }, .test_fixture);
    }
    var index: usize = k;
    while (index > 0) {
        index -= 1;
        exit_head = try f.decrefStmt(locals[index], .str, exit_head);
    }
    if (injection == .double_release_on_exit) {
        exit_head = try f.decrefStmt(locals[0], .str, exit_head);
    }

    // Loop branches: branch i re-aliases x[i+1] onto x[i].
    var branches: [k - 1]LIR.CFSwitchBranch = undefined;
    for (&branches, 0..) |*branch, i| {
        const jump = try f.store.addCFStmt(.{ .jump = .{ .target = join_id } }, .test_fixture);
        const rebind = try f.store.addCFStmt(.{ .assign_ref = .{
            .target = locals[i + 1],
            .op = .local(locals[i]),
            .next = jump,
        } }, .test_fixture);
        const release_old = if (injection == .leak_on_rebind and i == 0)
            rebind
        else
            try f.decrefStmt(locals[i + 1], .str, rebind);
        const retain = try f.increfStmt(locals[i], .str, release_old);
        branch.* = .{ .value = @intCast(i + 1), .body = retain };
    }

    const switch_stmt = try f.store.addCFStmt(.{ .switch_stmt = .{
        .cond = cond,
        .branches = try f.store.addCFSwitchBranches(&branches),
        .default_branch = exit_head,
    } }, .test_fixture);
    const first_jump = try f.store.addCFStmt(.{ .jump = .{ .target = join_id } }, .test_fixture);
    const join_stmt = try f.store.addCFStmt(.{ .join = .{
        .id = join_id,
        .params = LIR.LocalSpan.empty(),
        .body = switch_stmt,
        .remainder = first_jump,
    } }, .test_fixture);
    const cond_assign = try f.assignI64(cond, join_stmt);
    var body = cond_assign;
    index = k;
    while (index > 0) {
        index -= 1;
        body = try f.assignStr(locals[index], body);
    }
    _ = try f.addProc(&.{}, body, .i64);
}

test "certify converges on issue-9658 alias-merging loop over 6 locals" {
    var f = try CertifyTest.init(testing.allocator);
    defer f.deinit();
    try buildAliasLoop(&f, 6, .none);
    try f.certify();
}

test "certify converges on a join-heavy alias-merging loop over 12 locals" {
    // Enumerating distinct entry summaries here would need on the order of
    // Bell(12) = 4.2 million body walks (the old certifier gave up at
    // 4096 and left the proc unverified); the lattice join must converge in
    // a handful of walks.
    // There is no explicit timing assertion: enumeration at this size does
    // not finish in any tolerable test budget, so completing at all is the
    // bound.
    var f = try CertifyTest.init(testing.allocator);
    defer f.deinit();
    try buildAliasLoop(&f, 12, .none);
    try f.certify();
}

test "certify flags a per-iteration leak inside a state-complex loop" {
    // The shape the old capacity cap could have skipped: the leak is only
    // reachable through the alias-merging loop.
    var f = try CertifyTest.init(testing.allocator);
    defer f.deinit();
    try buildAliasLoop(&f, 6, .leak_on_rebind);
    try testing.expectError(error.Certification, f.certify());
    try testing.expect(std.mem.find(u8, f.diag.message(), "not carried into join") != null);
}

test "certify flags a double release inside a state-complex loop" {
    var f = try CertifyTest.init(testing.allocator);
    defer f.deinit();
    try buildAliasLoop(&f, 6, .double_release_on_exit);
    try testing.expectError(error.Certification, f.certify());
    try testing.expect(std.mem.find(u8, f.diag.message(), "without an ownership unit") != null);
}

test "certify flags a use after release inside a state-complex loop" {
    var f = try CertifyTest.init(testing.allocator);
    defer f.deinit();
    try buildAliasLoop(&f, 6, .use_after_release_on_exit);
    try testing.expectError(error.Certification, f.certify());
    try testing.expect(std.mem.find(u8, f.diag.message(), "dead refcounted local") != null);
}

/// `count` joins in sequence, each choosing its own cell between a literal and
/// a fresh string, before one body reads every cell. `release_last` controls
/// whether the body also releases the last cell.
fn certifyCellsChosenBetweenLiteralAndFresh(comptime count: usize, release_last: bool) (Allocator.Error || CertifyError)!void {
    var f = try CertifyTest.init(testing.allocator);
    defer f.deinit();
    const cond = try f.local(.i64);
    const result = try f.local(.i64);
    var cells: [count]LIR.LocalId = undefined;
    for (&cells) |*cell| cell.* = try f.local(.str);

    var next = try f.assignI64(result, try f.ret(result));
    for (cells, 0..) |cell, index| {
        if (index == count - 1 and !release_last) continue;
        next = try f.decrefStmt(cell, .str, next);
    }
    var remaining = cells.len;
    while (remaining > 0) {
        remaining -= 1;
        const cell = cells[remaining];
        const join_id = f.freshJoinPointId();
        const literal = try f.local(.str);
        const fresh_jump = try f.store.addCFStmt(.{ .jump = .{ .target = join_id } }, .test_fixture);
        const make_fresh = try f.assignStr(cell, fresh_jump);
        const literal_jump = try f.store.addCFStmt(.{ .jump = .{ .target = join_id } }, .test_fixture);
        const retain = try f.increfStmt(cell, .str, literal_jump);
        const choose_literal = try f.store.addCFStmt(.{ .assign_ref = .{
            .target = cell,
            .op = .local(literal),
            .next = retain,
        } }, .test_fixture);
        const make_literal = try f.store.addCFStmt(.{ .assign_literal = .{
            .target = literal,
            .value = .{ .str_literal = try f.store.insertStringView("", 0, 0) },
            .next = choose_literal,
        } }, .test_fixture);
        const choose = try f.store.addCFStmt(.{ .switch_stmt = .{
            .cond = cond,
            .branches = try f.store.addCFSwitchBranches(&[_]LIR.CFSwitchBranch{
                .{ .value = 1, .body = make_fresh },
            }),
            .default_branch = make_literal,
        } }, .test_fixture);
        next = try f.store.addCFStmt(.{ .join = .{
            .id = join_id,
            .params = try f.store.addLocalSpan(&.{cell}),
            .body = next,
            .remainder = choose,
        } }, .test_fixture);
    }
    _ = try f.addProc(&.{}, try f.assignI64(cond, next), .i64);
    try f.certify();
}

test "certify meets a literal's spare units with a fresh value's across many joins" {
    try certifyCellsChosenBetweenLiteralAndFresh(8, true);
}

test "certify flags a fresh value left unreleased where a literal needs no release" {
    try testing.expectError(error.Certification, certifyCellsChosenBetweenLiteralAndFresh(8, false));
}

test "certify joins entries whose partitions differ but balances agree" {
    // Jump A reaches the join with x and y as separate values carrying one
    // unit each; jump B re-aliases y onto x with the shared value carrying
    // two units. The shared body releases through each name once—valid on
    // both edges. The lattice join must absorb both into one group (meet
    // partition = singletons, balances attributed 2 = 1 + 1) and certify
    // with a single body walk.
    var f = try CertifyTest.init(testing.allocator);
    defer f.deinit();
    const x = try f.local(.str);
    const y = try f.local(.str);
    const cond = try f.local(.i64);
    const result = try f.local(.i64);
    const join_id = f.freshJoinPointId();

    const ret = try f.ret(result);
    const result_assign = try f.assignI64(result, ret);
    const release_y = try f.decrefStmt(y, .str, result_assign);
    const release_x = try f.decrefStmt(x, .str, release_y);

    const jump_separate = try f.store.addCFStmt(.{ .jump = .{ .target = join_id } }, .test_fixture);
    const jump_aliased = try f.store.addCFStmt(.{ .jump = .{ .target = join_id } }, .test_fixture);
    const rebind = try f.store.addCFStmt(.{ .assign_ref = .{
        .target = y,
        .op = .local(x),
        .next = jump_aliased,
    } }, .test_fixture);
    const release_old_y = try f.decrefStmt(y, .str, rebind);
    const retain_x = try f.increfStmt(x, .str, release_old_y);

    const switch_stmt = try f.store.addCFStmt(.{ .switch_stmt = .{
        .cond = cond,
        .branches = try f.store.addCFSwitchBranches(&[_]LIR.CFSwitchBranch{
            .{ .value = 1, .body = jump_separate },
        }),
        .default_branch = retain_x,
    } }, .test_fixture);
    const join_stmt = try f.store.addCFStmt(.{ .join = .{
        .id = join_id,
        .params = LIR.LocalSpan.empty(),
        .body = release_x,
        .remainder = switch_stmt,
    } }, .test_fixture);
    const cond_assign = try f.assignI64(cond, join_stmt);
    const assign_y = try f.assignStr(y, cond_assign);
    const body = try f.assignStr(x, assign_y);
    _ = try f.addProc(&.{}, body, .i64);
    try f.certify();
}

test "certify flags unbounded per-iteration balance accumulation" {
    // A loop whose only effect is retaining one more unit per iteration,
    // with no exit: entry balances grow 1, 2, 3, ... forever. The old
    // certifier enumerated these summaries until its capacity cap and then
    // skipped the whole procedure; the fixpoint reports the growth itself
    // as a finding, because mode- and partition-identical entries with
    // diverging balances can never all certify against one shared body.
    var f = try CertifyTest.init(testing.allocator);
    defer f.deinit();
    const value = try f.local(.str);
    const join_id = f.freshJoinPointId();

    const jump_back = try f.store.addCFStmt(.{ .jump = .{ .target = join_id } }, .test_fixture);
    const retain = try f.increfStmt(value, .str, jump_back);
    const first_jump = try f.store.addCFStmt(.{ .jump = .{ .target = join_id } }, .test_fixture);
    const join_stmt = try f.store.addCFStmt(.{ .join = .{
        .id = join_id,
        .params = LIR.LocalSpan.empty(),
        .body = retain,
        .remainder = first_jump,
    } }, .test_fixture);
    const body = try f.assignStr(value, join_stmt);
    _ = try f.addProc(&.{}, body, .i64);
    try testing.expectError(error.Certification, f.certify());
    try testing.expect(std.mem.find(u8, f.diag.message(), "accumulation") != null);
}

fn fieldReadStmt(f: *CertifyTest, target: LIR.LocalId, source: LIR.LocalId, field_idx: u32, next: LIR.CFStmtId) Allocator.Error!LIR.CFStmtId {
    return try f.store.addCFStmt(.{ .assign_ref = .{
        .target = target,
        .op = .field(source, field_idx),
        .next = next,
    } }, .test_fixture);
}

fn takeFieldStmt(f: *CertifyTest, target: LIR.LocalId, source: LIR.LocalId, field_idx: u32, next: LIR.CFStmtId) Allocator.Error!LIR.CFStmtId {
    return try f.store.addCFStmt(.{ .assign_ref = .{
        .target = target,
        .op = .field(source, field_idx),
        .extra = try f.store.addOptionalStmtRow(LIR.RefExtra, .{
            .take_kind = .take,
        }),
        .next = next,
    } }, .test_fixture);
}

fn tagPayloadStructReadStmt(
    f: *CertifyTest,
    target: LIR.LocalId,
    source: LIR.LocalId,
    variant_index: layout_mod.VariantIndex,
    next: LIR.CFStmtId,
) Allocator.Error!LIR.CFStmtId {
    return try f.store.addCFStmt(.{ .assign_ref = .{
        .target = target,
        .op = .tagPayloadStruct(source, variant_index, variant_index),
        .next = next,
    } }, .test_fixture);
}

test "certify carries a released struct representation across a join for scalar field reads" {
    var f = try CertifyTest.init(testing.allocator);
    defer f.deinit();
    const record_layout = try f.layouts.putStructFields(&[_]layout_mod.StructField{
        .{ .index = 0, .layout = .str },
        .{ .index = 1, .layout = .i64 },
    });
    const record = try f.local(record_layout);
    const alias = try f.local(record_layout);
    const scalar = try f.local(.i64);
    const join_id = f.freshJoinPointId();

    const ret = try f.ret(scalar);
    const read_scalar = try fieldReadStmt(&f, scalar, alias, 1, ret);
    const alias_shell = try f.store.addCFStmt(.{ .assign_ref = .{
        .target = alias,
        .op = .local(record),
        .extra = try f.store.addOptionalStmtRow(LIR.RefExtra, .{
            .residual_shell_absent_fields = try f.store.addU32Span(&.{0}),
        }),
        .next = read_scalar,
    } }, .test_fixture);
    const jump = try f.store.addCFStmt(.{ .jump = .{ .target = join_id } }, .test_fixture);
    const release = try f.decrefStmt(record, record_layout, jump);
    const body = try f.store.addCFStmt(.{ .join = .{
        .id = join_id,
        .params = LIR.LocalSpan.empty(),
        .body = alias_shell,
        .remainder = release,
    } }, .test_fixture);
    _ = try f.addProc(&.{record}, body, .i64);
    try f.certify();
}

test "certify carries a released union tag across a join and alias" {
    var f = try CertifyTest.init(testing.allocator);
    defer f.deinit();
    const tag_layout = try f.layouts.putTagUnion(&.{ try f.layouts.ensureZstLayout(), f.pair_str });
    const tag = try f.local(tag_layout);
    const alias = try f.local(tag_layout);
    const disc = try f.local(.u16);
    const join_id = f.freshJoinPointId();
    const ret = try f.ret(disc);
    const read = try f.store.addCFStmt(.{ .assign_ref = .{
        .target = disc,
        .op = .discriminant(alias),
        .next = ret,
    } }, .test_fixture);
    const copy = try f.store.addCFStmt(.{ .assign_ref = .{
        .target = alias,
        .op = .local(tag),
        .next = read,
    } }, .test_fixture);
    const jump = try f.store.addCFStmt(.{ .jump = .{ .target = join_id } }, .test_fixture);
    const release = try f.decrefStmt(tag, tag_layout, jump);
    const body = try f.store.addCFStmt(.{ .join = .{
        .id = join_id,
        .params = LIR.LocalSpan.empty(),
        .body = copy,
        .remainder = release,
    } }, .test_fixture);
    _ = try f.addProc(&.{tag}, body, .u16);
    try f.certify();
}

test "certify rejects a payload view through a released union representation" {
    var f = try CertifyTest.init(testing.allocator);
    defer f.deinit();
    const tag_layout = try f.layouts.putTagUnion(&.{ try f.layouts.ensureZstLayout(), f.pair_str });
    const tag = try f.local(tag_layout);
    const view = try f.local(f.pair_str);
    const disc = try f.local(.u16);
    const result = try f.local(.i64);
    const ret = try f.ret(result);
    const result_assign = try f.assignI64(result, ret);
    const read_payload = try tagPayloadStructReadStmt(&f, view, tag, 1, result_assign);
    const read_tag = try f.store.addCFStmt(.{ .assign_ref = .{
        .target = disc,
        .op = .discriminant(tag),
        .next = read_payload,
    } }, .test_fixture);
    const release = try f.decrefStmt(tag, tag_layout, read_tag);
    _ = try f.addProc(&.{tag}, release, .i64);
    try testing.expectError(error.Certification, f.certify());
    try testing.expect(std.mem.find(u8, f.diag.message(), "dead refcounted local") != null);
    try testing.expectEqual(read_payload, f.diag.context_stmt.?);
}

test "certify rejects a released struct alias without exact residual-shell fields" {
    var f = try CertifyTest.init(testing.allocator);
    defer f.deinit();
    const record_layout = try f.layouts.putStructFields(&[_]layout_mod.StructField{
        .{ .index = 0, .layout = .str },
        .{ .index = 1, .layout = .i64 },
    });
    const record = try f.local(record_layout);
    const alias = try f.local(record_layout);
    const scalar = try f.local(.i64);

    const ret = try f.ret(scalar);
    const read_scalar = try fieldReadStmt(&f, scalar, alias, 1, ret);
    const malformed_alias = try f.store.addCFStmt(.{ .assign_ref = .{
        .target = alias,
        .op = .local(record),
        .next = read_scalar,
    } }, .test_fixture);
    const release = try f.decrefStmt(record, record_layout, malformed_alias);
    _ = try f.addProc(&.{record}, release, .i64);

    try testing.expectError(error.Certification, f.certify());
    try testing.expect(std.mem.find(u8, f.diag.message(), "missing exact residual-shell metadata") != null);
}

test "certify accepts shell fields transferred before their lazy claims settle" {
    var f = try CertifyTest.init(testing.allocator);
    defer f.deinit();
    const record_layout = try f.layouts.putStructFields(&[_]layout_mod.StructField{
        .{ .index = 0, .layout = .str },
        .{ .index = 1, .layout = .i64 },
    });
    const record = try f.local(record_layout);
    const alias = try f.local(record_layout);
    const field = try f.local(.str);
    const scalar = try f.local(.i64);

    const ret = try f.ret(scalar);
    const release_field = try f.decrefStmt(field, .str, ret);
    const read_scalar = try fieldReadStmt(&f, scalar, alias, 1, release_field);
    const alias_shell = try f.store.addCFStmt(.{ .assign_ref = .{
        .target = alias,
        .op = .local(record),
        .extra = try f.store.addOptionalStmtRow(LIR.RefExtra, .{
            .residual_shell_absent_fields = try f.store.addU32Span(&.{0}),
        }),
        .next = read_scalar,
    } }, .test_fixture);
    const body = try fieldReadStmt(&f, field, record, 0, alias_shell);
    _ = try f.addProc(&.{record}, body, .i64);

    try f.certify();
}

test "certify rejects an RC field read through a released struct representation" {
    var f = try CertifyTest.init(testing.allocator);
    defer f.deinit();
    const record_layout = try f.layouts.putStructFields(&[_]layout_mod.StructField{
        .{ .index = 0, .layout = .str },
        .{ .index = 1, .layout = .i64 },
    });
    const record = try f.local(record_layout);
    const field = try f.local(.str);
    const result = try f.local(.i64);
    const ret = try f.ret(result);
    const assign_result = try f.assignI64(result, ret);
    const read_field = try fieldReadStmt(&f, field, record, 0, assign_result);
    const body = try f.decrefStmt(record, record_layout, read_field);
    _ = try f.addProc(&.{record}, body, .i64);
    try testing.expectError(error.Certification, f.certify());
    try testing.expect(std.mem.find(u8, f.diag.message(), "dead refcounted local") != null);
}

test "certify rejects an RC field read after a take through its payload projection spent the unit" {
    // The shape issue 10968 produced: a `Try` payload record is projected
    // borrowed, aliased, and its sole refcounted field is taken without a
    // retain into a holder that is then released. A second read of that
    // field through another alias of the projection denotes a spent unit.
    var f = try CertifyTest.init(testing.allocator);
    defer f.deinit();
    const record_layout = try f.layouts.putStructFields(&[_]layout_mod.StructField{
        .{ .index = 0, .layout = .str },
    });
    const tag_layout = try f.layouts.putTagUnion(&[_]layout_mod.Idx{
        try f.layouts.ensureZstLayout(),
        record_layout,
    });
    const payload = try f.local(.str);
    const record = try f.local(record_layout);
    const tag_value = try f.local(tag_layout);
    const projection = try f.local(record_layout);
    const first_alias = try f.local(record_layout);
    const first = try f.local(.str);
    const holder = try f.local(record_layout);
    const second_alias = try f.local(record_layout);
    const second = try f.local(.str);
    const result = try f.local(.i64);

    const ret = try f.ret(result);
    const assign_result = try f.assignI64(result, ret);
    const release_second = try f.decrefStmt(second, .str, assign_result);
    const retain_second = try f.increfStmt(second, .str, release_second);
    const read_second = try fieldReadStmt(&f, second, second_alias, 0, retain_second);
    const alias_second = try f.store.addCFStmt(.{ .assign_ref = .{
        .target = second_alias,
        .op = .local(projection),
        .next = read_second,
    } }, .test_fixture);
    const release_holder = try f.decrefStmt(holder, record_layout, alias_second);
    const make_holder = try f.store.addCFStmt(.{ .assign_struct = .{
        .target = holder,
        .fields = try f.store.addLocalSpan(&.{first}),
        .next = release_holder,
    } }, .test_fixture);
    const read_first = try fieldReadStmt(&f, first, first_alias, 0, make_holder);
    const alias_first = try f.store.addCFStmt(.{ .assign_ref = .{
        .target = first_alias,
        .op = .local(projection),
        .next = read_first,
    } }, .test_fixture);
    const project = try tagPayloadStructReadStmt(&f, projection, tag_value, 1, alias_first);
    const make_tag = try f.store.addCFStmt(.{ .assign_tag = .{
        .target = tag_value,
        .variant_index = 1,
        .discriminant = 1,
        .payload = record,
        .next = project,
    } }, .test_fixture);
    const make_record = try f.store.addCFStmt(.{ .assign_struct = .{
        .target = record,
        .fields = try f.store.addLocalSpan(&.{payload}),
        .next = make_tag,
    } }, .test_fixture);
    const body = try f.assignStr(payload, make_record);
    _ = try f.addProc(&.{}, body, .i64);
    try testing.expectError(error.Certification, f.certify());
    try testing.expect(std.mem.find(u8, f.diag.message(), "stored unit was taken") != null);
}

test "certify accepts a retained payload field read twice through aliases of its projection" {
    var f = try CertifyTest.init(testing.allocator);
    defer f.deinit();
    const record_layout = try f.layouts.putStructFields(&[_]layout_mod.StructField{
        .{ .index = 0, .layout = .str },
    });
    const tag_layout = try f.layouts.putTagUnion(&[_]layout_mod.Idx{
        try f.layouts.ensureZstLayout(),
        record_layout,
    });
    const payload = try f.local(.str);
    const record = try f.local(record_layout);
    const tag_value = try f.local(tag_layout);
    const projection = try f.local(record_layout);
    const first_alias = try f.local(record_layout);
    const first = try f.local(.str);
    const holder = try f.local(record_layout);
    const second_alias = try f.local(record_layout);
    const second = try f.local(.str);
    const result = try f.local(.i64);

    const ret = try f.ret(result);
    const assign_result = try f.assignI64(result, ret);
    const release_tag = try f.decrefStmt(tag_value, tag_layout, assign_result);
    const release_second = try f.decrefStmt(second, .str, release_tag);
    const retain_second = try f.increfStmt(second, .str, release_second);
    const read_second = try fieldReadStmt(&f, second, second_alias, 0, retain_second);
    const alias_second = try f.store.addCFStmt(.{ .assign_ref = .{
        .target = second_alias,
        .op = .local(projection),
        .next = read_second,
    } }, .test_fixture);
    const release_holder = try f.decrefStmt(holder, record_layout, alias_second);
    const make_holder = try f.store.addCFStmt(.{ .assign_struct = .{
        .target = holder,
        .fields = try f.store.addLocalSpan(&.{first}),
        .next = release_holder,
    } }, .test_fixture);
    const retain_first = try f.increfStmt(first, .str, make_holder);
    const read_first = try fieldReadStmt(&f, first, first_alias, 0, retain_first);
    const alias_first = try f.store.addCFStmt(.{ .assign_ref = .{
        .target = first_alias,
        .op = .local(projection),
        .next = read_first,
    } }, .test_fixture);
    const project = try tagPayloadStructReadStmt(&f, projection, tag_value, 1, alias_first);
    const make_tag = try f.store.addCFStmt(.{ .assign_tag = .{
        .target = tag_value,
        .variant_index = 1,
        .discriminant = 1,
        .payload = record,
        .next = project,
    } }, .test_fixture);
    const make_record = try f.store.addCFStmt(.{ .assign_struct = .{
        .target = record,
        .fields = try f.store.addLocalSpan(&.{payload}),
        .next = make_tag,
    } }, .test_fixture);
    const body = try f.assignStr(payload, make_record);
    _ = try f.addProc(&.{}, body, .i64);
    try f.certify();
}

test "certify accepts a retained record moved whole beside a take of its field" {
    // ARC lowers `{ level, world: World.new(level) }` as an incref of the
    // whole record, a take of the field the sibling needs, and residual
    // releases of the rest. The claims describe the dismantled unit only, so
    // the retained surplus unit is still intact and may move into the holder.
    var f = try CertifyTest.init(testing.allocator);
    defer f.deinit();
    const holder_layout = try f.layouts.putStructFields(&[_]layout_mod.StructField{
        .{ .index = 0, .layout = .str },
        .{ .index = 1, .layout = f.pair_str },
    });
    const pair = try f.local(f.pair_str);
    const taken = try f.local(.str);
    const dropped = try f.local(.str);
    const holder = try f.local(holder_layout);

    const ret = try f.ret(holder);
    const holder_assign = try f.store.addCFStmt(.{ .assign_struct = .{
        .target = holder,
        .fields = try f.store.addLocalSpan(&.{ taken, pair }),
        .next = ret,
    } }, .test_fixture);
    const release_dropped = try f.decrefStmt(dropped, .str, holder_assign);
    const read_dropped = try fieldReadStmt(&f, dropped, pair, 1, release_dropped);
    const read_taken = try fieldReadStmt(&f, taken, pair, 0, read_dropped);
    const body = try f.increfStmt(pair, f.pair_str, read_taken);
    _ = try f.addProc(&.{pair}, body, holder_layout);
    try f.certify();
}

test "certify accepts a retained record moved whole after a field take across a join" {
    // Regression for https://github.com/roc-lang/roc/issues/11609.
    // Both paths release one retained unit through the sole RC field and
    // return the other inside a holder, in opposite orders.
    // The original unit may be explicit on the record or still held by the
    // parent it was projected from; both ownership representations are valid.
    for ([_]bool{ false, true }) |projected| {
        var f = try CertifyTest.init(testing.allocator);
        defer f.deinit();
        const record_layout = try f.layouts.putStructFields(&.{.{ .index = 0, .layout = .str }});
        const holder_layout = try f.layouts.putStructFields(&.{.{ .index = 0, .layout = record_layout }});
        const parent = try f.local(holder_layout);
        const record = try f.local(record_layout);
        const cond = try f.local(.bool);
        const retained_alias = try f.local(record_layout);
        const carried_alias = try f.local(record_layout);
        const moved_alias = try f.local(record_layout);
        const taken = try f.local(.str);
        const holder = try f.local(holder_layout);
        const join_id = f.freshJoinPointId();

        const ret = try f.ret(holder);
        const move_after_take = try f.store.addCFStmt(.{ .assign_struct = .{
            .target = holder,
            .fields = try f.store.addLocalSpan(&.{moved_alias}),
            .next = ret,
        } }, .test_fixture);
        const join_body = try f.store.addCFStmt(.{ .assign_ref = .{
            .target = moved_alias,
            .op = .local(carried_alias),
            .next = move_after_take,
        } }, .test_fixture);
        const jump = try f.store.addCFStmt(.{ .jump = .{ .target = join_id } }, .test_fixture);
        const release_before_jump = try f.decrefStmt(taken, .str, jump);
        const take_before_jump = try f.store.addCFStmt(.{ .assign_ref = .{
            .target = taken,
            .op = .field(record, 0),
            .extra = try f.store.addOptionalStmtRow(LIR.RefExtra, .{
                .take_kind = .take,
            }),
            .next = release_before_jump,
        } }, .test_fixture);

        const release_after_move = try f.decrefStmt(taken, .str, ret);
        const take_after_move = try f.store.addCFStmt(.{ .assign_ref = .{
            .target = taken,
            .op = .field(record, 0),
            .extra = try f.store.addOptionalStmtRow(LIR.RefExtra, .{
                .take_kind = .take,
            }),
            .next = release_after_move,
        } }, .test_fixture);
        const move_before_take = try f.store.addCFStmt(.{ .assign_struct = .{
            .target = holder,
            .fields = try f.store.addLocalSpan(&.{carried_alias}),
            .next = take_after_move,
        } }, .test_fixture);
        const branch = try f.store.addCFStmt(.{ .switch_stmt = .{
            .cond = cond,
            .branches = try f.store.addCFSwitchBranches(&.{.{ .value = 1, .body = move_before_take }}),
            .default_branch = take_before_jump,
        } }, .test_fixture);
        const join = try f.store.addCFStmt(.{ .join = .{
            .id = join_id,
            .params = LIR.LocalSpan.empty(),
            .body = join_body,
            .remainder = branch,
        } }, .test_fixture);
        const carry = try f.store.addCFStmt(.{ .assign_ref = .{
            .target = carried_alias,
            .op = .local(retained_alias),
            .next = join,
        } }, .test_fixture);
        const retain = try f.increfStmt(retained_alias, record_layout, carry);
        const alias = try f.store.addCFStmt(.{ .assign_ref = .{
            .target = retained_alias,
            .op = .local(record),
            .next = retain,
        } }, .test_fixture);
        const body = if (projected) try f.store.addCFStmt(.{ .assign_ref = .{
            .target = record,
            .op = .field(parent, 0),
            .extra = try f.store.addOptionalStmtRow(LIR.RefExtra, .{
                .take_kind = .take,
            }),
            .next = alias,
        } }, .test_fixture) else alias;
        _ = try f.addProc(&.{ if (projected) parent else record, cond }, body, holder_layout);
        errdefer std.debug.print("{s}\n", .{f.diag.message()});
        try f.certify();
    }
}

test "certify whole consumption of dismantled projections requires an available parent unit" {
    const Consumption = enum { aggregate, returned, released };
    for ([_]usize{ 1, 8, 32 }) |depth| {
        for (std.enums.values(Consumption)) |consumption| {
            for ([_]bool{ false, true }) |release_parent| {
                var f = try CertifyTest.init(testing.allocator);
                defer f.deinit();
                var layouts: [33]layout_mod.Idx = undefined;
                var locals: [33]LIR.LocalId = undefined;
                layouts[0] = try f.layouts.putStructFields(&.{.{ .index = 0, .layout = .str }});
                locals[0] = try f.local(layouts[0]);
                for (1..depth + 1) |index| {
                    layouts[index] = try f.layouts.putStructFields(&.{.{ .index = 0, .layout = layouts[index - 1] }});
                    locals[index] = try f.local(layouts[index]);
                }
                const record = locals[0];
                const parent = locals[depth];
                const taken = try f.local(.str);
                const result = try f.local(.i64);
                const cond = try f.local(.bool);
                const holder = try f.local(layouts[1]);
                const ret_layout: layout_mod.Idx = switch (consumption) {
                    .aggregate => layouts[1],
                    .returned => layouts[0],
                    .released => .i64,
                };
                var consume = switch (consumption) {
                    .aggregate => try f.store.addCFStmt(.{ .assign_struct = .{
                        .target = holder,
                        .fields = try f.store.addLocalSpan(&.{record}),
                        .next = try f.ret(holder),
                    } }, .test_fixture),
                    .returned => try f.ret(record),
                    .released => try f.decrefStmt(record, layouts[0], try f.assignI64(result, try f.ret(result))),
                };
                // Repeated diamonds carry the partially dismantled value
                // and its parent provenance. Equal arrivals must continue to
                // share a join walk instead of multiplying path states.
                for (0..depth) |_| {
                    const id = f.freshJoinPointId();
                    const left = try f.store.addCFStmt(.{ .jump = .{ .target = id } }, .test_fixture);
                    const right = try f.store.addCFStmt(.{ .jump = .{ .target = id } }, .test_fixture);
                    const branch = try f.store.addCFStmt(.{ .switch_stmt = .{
                        .cond = cond,
                        .branches = try f.store.addCFSwitchBranches(&.{.{ .value = 1, .body = left }}),
                        .default_branch = right,
                    } }, .test_fixture);
                    consume = try f.store.addCFStmt(.{ .join = .{
                        .id = id,
                        .params = LIR.LocalSpan.empty(),
                        .body = consume,
                        .remainder = branch,
                    } }, .test_fixture);
                }
                var body = try f.store.addCFStmt(.{ .assign_ref = .{
                    .target = taken,
                    .op = .field(record, 0),
                    .extra = try f.store.addOptionalStmtRow(LIR.RefExtra, .{
                        .take_kind = .take,
                    }),
                    .next = try f.decrefStmt(taken, .str, consume),
                } }, .test_fixture);
                // Releasing the parent after the retain leaves only the unit
                // dismantled by the leaf take. A whole use must then fail.
                if (release_parent) body = try f.decrefStmt(parent, layouts[depth], body);
                body = try f.increfStmt(record, layouts[0], body);
                for (0..depth) |index| {
                    body = try f.store.addCFStmt(.{ .assign_ref = .{
                        .target = locals[index],
                        .op = .field(locals[index + 1], 0),
                        .extra = try f.store.addOptionalStmtRow(LIR.RefExtra, .{
                            .take_kind = .take,
                        }),
                        .next = body,
                    } }, .test_fixture);
                }
                _ = try f.addProc(&.{ parent, cond }, body, ret_layout);
                if (release_parent) {
                    try testing.expectError(error.Certification, f.certify());
                } else {
                    errdefer std.debug.print("{s}\n", .{f.diag.message()});
                    const stats = try f.certifyAndMeasureWork();
                    try testing.expect(stats.work_items <= 4 * depth + 1);
                }
            }
        }
    }
}

test "certifier restitution restores a claimed surplus parent unit exactly once" {
    var f = try CertifyTest.init(testing.allocator);
    defer f.deinit();
    const record_layout = try f.layouts.putStructFields(&.{.{ .index = 0, .layout = .str }});
    const parent_layout = try f.layouts.putStructFields(&.{.{ .index = 0, .layout = record_layout }});
    const parent = try f.local(parent_layout);
    const record = try f.local(record_layout);
    const result = try f.local(.str);
    const body = try f.ret(result);
    const proc = try f.addProc(&.{ parent, record, result }, body, .str);
    var conditions = try MaybeUninitializedConditions.init(f.allocator, &f.store, &f.diag);
    defer conditions.deinit();
    var certifier = Certifier.initStore(f.allocator, &f.store, &f.layouts, arc_sig.SigTable.all_owned, &.{ true, true, true }, &conditions, &f.diag, null);
    defer certifier.deinit();
    certifier.current_proc = proc;
    certifier.current_stmt = body;
    try certifier.collectProcLocals(f.store.getProcSpec(proc), body);
    var state = try State.init(certifier.state_arena.allocator(), certifier.local_dense.items, certifier.proc_locals.items.len, &certifier.last_liveness);
    const parent_value = try certifier.bindFresh(&state, parent, 1, &.{});
    const record_value = try certifier.bindFresh(&state, record, 1, &.{parent_value});
    certifier.values.items[record_value].payload_source = parent_value;
    certifier.values.items[record_value].payload_projection = arc_dismantle.encodeProjection(LIR.RefOp.field(parent, 0)).?;
    try state.setClaims(record_value, .{ .low = 1 });
    const result_value = try certifier.bindFresh(&state, result, 0, &.{});
    var mutations = std.ArrayList(OwnershipMutation).empty;
    defer mutations.deinit(f.allocator);
    try certifier.consumeUnitRecording(&state, record_value, record, &mutations);
    try testing.expect(state.claimsOf(parent_value).contains(0));
    try testing.expectEqual(@as(i32, 1), state.balanceOf(record_value));
    try testing.expectError(error.Certification, certifier.consumeUnit(&state, record_value, record));

    const receipts = [_]RestitutionReceipt{.{ .value = record_value, .mutations = mutations.items }};
    certifier.values.items[result_value].call_restitution = &receipts;
    try certifier.restoreCallOutcome(&state, result_value, 1);
    try testing.expect(state.claimsOf(parent_value).isEmpty());
    try testing.expectEqual(@as(i32, 1), state.balanceOf(parent_value));
    try testing.expectEqual(@as(i32, 1), state.balanceOf(record_value));
    try testing.expect(state.claimsOf(record_value).contains(0));
    // The original parent unit is usable again, but the dismantled retained
    // unit must not have been restored along with it.
    try certifier.applyRelease(&state, parent);
    try testing.expectError(error.Certification, certifier.consumeUnit(&state, record_value, record));
    try certifier.checkLeaks(&state);
}

test "certify rejects a dismantled record moved whole without a retained surplus" {
    // The same shape without the incref has one unit only: the field take and
    // the residual release already spent it, so moving the record whole would
    // hand out ownership twice.
    var f = try CertifyTest.init(testing.allocator);
    defer f.deinit();
    const holder_layout = try f.layouts.putStructFields(&[_]layout_mod.StructField{
        .{ .index = 0, .layout = .str },
        .{ .index = 1, .layout = f.pair_str },
    });
    const pair = try f.local(f.pair_str);
    const taken = try f.local(.str);
    const dropped = try f.local(.str);
    const holder = try f.local(holder_layout);

    const ret = try f.ret(holder);
    const holder_assign = try f.store.addCFStmt(.{ .assign_struct = .{
        .target = holder,
        .fields = try f.store.addLocalSpan(&.{ taken, pair }),
        .next = ret,
    } }, .test_fixture);
    const release_dropped = try f.decrefStmt(dropped, .str, holder_assign);
    const read_dropped = try fieldReadStmt(&f, dropped, pair, 1, release_dropped);
    const body = try fieldReadStmt(&f, taken, pair, 0, read_dropped);
    _ = try f.addProc(&.{pair}, body, holder_layout);

    try testing.expectError(error.Certification, f.certify());
    try testing.expect(std.mem.find(u8, f.diag.message(), "partially dismantled") != null);
}

fn supplyFieldStmt(f: *CertifyTest, target: LIR.LocalId, source: LIR.LocalId, field_idx: u32, next: LIR.CFStmtId) Allocator.Error!LIR.CFStmtId {
    return try f.store.addCFStmt(.{ .assign_ref = .{
        .target = target,
        .op = .field(source, field_idx),
        .extra = try f.store.addOptionalStmtRow(LIR.RefExtra, .{
            .take_kind = .supply,
        }),
        .next = next,
    } }, .test_fixture);
}

const KeptFieldShape = enum {
    /// The container raises its kept field, moves its original unit into
    /// the holder, reads the kept field again, and releases its residual.
    sound,
    /// The container also releases the field it gave up.
    releases_given_up,
    /// The kept field is supplied twice and released once.
    supplied_twice,
    /// The kept field is retained through an ordinary read.
    unstamped,
};

/// `holder = { pair }` while `pair.0` is read afterwards: a whole-move site
/// that keeps field 0 and gives field 1 up (design.md "Field Takes From
/// Dying Aggregates").
fn keptFieldSite(shape: KeptFieldShape) (CertifyError || error{ TestExpectedError, TestUnexpectedError, TestUnexpectedResult })!void {
    var f = try CertifyTest.init(testing.allocator);
    defer f.deinit();
    const holder_layout = try f.layouts.putStructFields(&[_]layout_mod.StructField{
        .{ .index = 0, .layout = f.pair_str },
    });
    const pair = try f.local(f.pair_str);
    const kept = try f.local(.str);
    const again = try f.local(.str);
    const residual = try f.local(.str);
    const given_up = try f.local(.str);
    const holder = try f.local(holder_layout);

    var body = try f.ret(holder);
    if (shape == .releases_given_up) {
        body = try f.decrefStmt(given_up, .str, body);
        body = try takeFieldStmt(&f, given_up, pair, 1, body);
    }
    body = try f.decrefStmt(residual, .str, body);
    body = try takeFieldStmt(&f, residual, pair, 0, body);
    body = try fieldReadStmt(&f, again, pair, 0, body);
    body = try f.store.addCFStmt(.{ .assign_struct = .{
        .target = holder,
        .fields = try f.store.addLocalSpan(&.{pair}),
        .next = body,
    } }, .test_fixture);
    body = try f.increfStmt(kept, .str, body);
    body = if (shape == .unstamped) try fieldReadStmt(&f, kept, pair, 0, body) else try supplyFieldStmt(&f, kept, pair, 0, body);
    if (shape == .supplied_twice) {
        const kept_again = try f.local(.str);
        body = try f.increfStmt(kept_again, .str, body);
        body = try supplyFieldStmt(&f, kept_again, pair, 0, body);
    }
    _ = try f.addProc(&.{pair}, body, holder_layout);

    switch (shape) {
        .sound => try f.certify(),
        .releases_given_up, .supplied_twice, .unstamped => try testing.expectError(error.Certification, f.certify()),
    }
}

test "certify a whole-move site that raises only the field its container keeps" {
    try keptFieldSite(.sound);
}

test "certify rejects a whole-move site whose container also releases the field it gave up" {
    try keptFieldSite(.releases_given_up);
}

test "certify rejects a field supplied twice and released once" {
    try keptFieldSite(.supplied_twice);
}

test "certify rejects a kept field raised through an ordinary read" {
    try keptFieldSite(.unstamped);
}

/// Two owners of one record each raise field 0, move their original unit into
/// a holder of their own, and release field 0. `owned_units` is how many whole
/// units the record starts with, and `releases` how often field 0 is released.
fn twoKeptFieldSites(owned_units: u16, releases: usize) (CertifyError || error{ TestExpectedError, TestUnexpectedError })!void {
    var f = try CertifyTest.init(testing.allocator);
    defer f.deinit();
    const holder_layout = try f.layouts.putStructFields(&[_]layout_mod.StructField{
        .{ .index = 0, .layout = f.pair_str },
    });
    const pair = try f.local(f.pair_str);
    const returned = try f.local(holder_layout);

    var body = try f.ret(returned);
    for (0..releases) |_| {
        const residual = try f.local(.str);
        body = try f.decrefStmt(residual, .str, body);
        body = try takeFieldStmt(&f, residual, pair, 0, body);
    }
    const dropped = try f.local(holder_layout);
    body = try f.decrefStmt(dropped, holder_layout, body);
    for ([_]LIR.LocalId{ returned, dropped }) |holder| {
        const kept = try f.local(.str);
        body = try f.store.addCFStmt(.{ .assign_struct = .{
            .target = holder,
            .fields = try f.store.addLocalSpan(&.{pair}),
            .next = body,
        } }, .test_fixture);
        body = try f.increfStmt(kept, .str, body);
        body = try supplyFieldStmt(&f, kept, pair, 0, body);
    }
    for (1..owned_units) |_| body = try f.increfStmt(pair, f.pair_str, body);
    _ = try f.addProc(&.{pair}, body, holder_layout);

    if (owned_units == 2 and releases == 2) {
        try f.certify();
    } else {
        try testing.expectError(error.Certification, f.certify());
    }
}

test "certify two owners of one record that each raise the same kept field" {
    try twoKeptFieldSites(2, 2);
}

test "certify rejects two whole moves of a record that owns one unit" {
    try twoKeptFieldSites(1, 2);
}

test "certify rejects a kept field two owners raise unless it is released exactly twice" {
    try twoKeptFieldSites(2, 1);
    try twoKeptFieldSites(2, 3);
}

test "certify complete projections spend exactly the retained units" {
    for ([_]bool{ false, true }) |tagged| {
        for (0..3) |retains| {
            var f = try CertifyTest.init(testing.allocator);
            defer f.deinit();
            const singleton = try f.layouts.putStructFields(&.{.{ .index = 0, .layout = .str }});
            const container_layout = if (tagged)
                try f.layouts.putTagUnion(&.{ try f.layouts.ensureZstLayout(), .str })
            else
                singleton;
            const container = try f.local(container_layout);
            const first = try f.local(.str);
            const second = try f.local(.str);
            const pair = try f.local(f.pair_str);
            const ret = try f.ret(pair);
            const join_id = f.freshJoinPointId();
            const jump = try f.store.addCFStmt(.{ .jump = .{ .target = join_id } }, .test_fixture);
            var body = try f.store.addCFStmt(.{ .assign_struct = .{
                .target = pair,
                .fields = try f.store.addLocalSpan(&.{ first, second }),
                .next = jump,
            } }, .test_fixture);
            for ([_]LIR.LocalId{ second, first }) |target| {
                const op: LIR.RefOp = if (tagged)
                    LIR.RefOp.tagPayload(container, 0, 1, 1)
                else
                    LIR.RefOp.field(container, 0);
                body = try f.store.addCFStmt(.{ .assign_ref = .{ .target = target, .op = op, .next = body } }, .test_fixture);
            }
            for (0..retains) |_| body = try f.increfStmt(container, container_layout, body);
            const join = try f.store.addCFStmt(.{ .join = .{
                .id = join_id,
                .params = LIR.LocalSpan.empty(),
                .body = ret,
                .remainder = body,
            } }, .test_fixture);
            _ = try f.addProc(&.{container}, join, f.pair_str);
            // Two complete projections need two units. One unit is a double
            // consume; three units leave a leak. Neither may be accepted.
            if (retains == 1) {
                try f.certify();
            } else {
                try testing.expectError(error.Certification, f.certify());
            }
        }
    }
}

test "certify accepts a fully dismantled record via field takes" {
    // Both refcounted fields of a dying owned pair are read without retains
    // and released; each release claims the pair's stored unit for its
    // field, and the fully claimed pair needs no whole release.
    var f = try CertifyTest.init(testing.allocator);
    defer f.deinit();
    const pair = try f.local(f.pair_str);
    const first = try f.local(.str);
    const second = try f.local(.str);
    const result = try f.local(.i64);
    const ret = try f.ret(result);
    const result_assign = try f.assignI64(result, ret);
    const release_second = try f.decrefStmt(second, .str, result_assign);
    const release_first = try f.decrefStmt(first, .str, release_second);
    const read_second = try fieldReadStmt(&f, second, pair, 1, release_first);
    const body = try fieldReadStmt(&f, first, pair, 0, read_second);
    _ = try f.addProc(&.{pair}, body, .i64);
    try f.certify();
}

test "certify accepts a complete field transfer with wide scalar siblings" {
    for ([_]u32{ 0, 63, 64, 128 }) |rc_index| {
        var f = try CertifyTest.init(testing.allocator);
        defer f.deinit();
        var fields: [129]layout_mod.StructField = undefined;
        for (&fields, 0..) |*field, index| {
            field.* = .{ .index = @intCast(index), .layout = if (index == rc_index) .str else .i64 };
        }
        const record_layout = try f.layouts.putStructFields(&fields);
        const record = try f.local(record_layout);
        const field = try f.local(.str);
        const ret = try f.ret(field);
        const body = try fieldReadStmt(&f, field, record, rc_index, ret);
        _ = try f.addProc(&.{record}, body, .str);
        try f.certify();
    }
}

test "certify accounts for every stored unit beyond one word of fields" {
    for ([_]bool{ false, true }) |leave_unspent| {
        var f = try CertifyTest.init(testing.allocator);
        defer f.deinit();
        var fields: [65]layout_mod.StructField = undefined;
        for (&fields, 0..) |*field, index| {
            field.* = .{ .index = @intCast(index * 2), .layout = .str };
        }
        const record_layout = try f.layouts.putStructFields(&fields);
        const record = try f.local(record_layout);
        const result = try f.local(.i64);
        var body = try f.assignI64(result, try f.ret(result));
        for (fields) |field| {
            if (leave_unspent and field.index == 128) continue;
            const target = try f.local(.str);
            const release = try f.decrefStmt(target, .str, body);
            body = try fieldReadStmt(&f, target, record, field.index, release);
        }
        _ = try f.addProc(&.{record}, body, .i64);
        if (leave_unspent) {
            try testing.expectError(error.Certification, f.certify());
            try testing.expect(std.mem.find(u8, f.diag.message(), "unspent") != null);
        } else {
            try f.certify();
        }
    }
}

test "certify joins equal wide claims made in different orders" {
    var f = try CertifyTest.init(testing.allocator);
    defer f.deinit();
    const record_layout = try f.layouts.putStructFields(&.{
        .{ .index = 0, .layout = .str },
        .{ .index = 128, .layout = .str },
        .{ .index = 129, .layout = .str },
    });
    const record = try f.local(record_layout);
    const cond = try f.local(.u8);
    const last = try f.local(.str);
    const result = try f.local(.i64);
    const end = try f.assignI64(result, try f.ret(result));
    const join_body = try fieldReadStmt(&f, last, record, 0, try f.decrefStmt(last, .str, end));
    const join_id = f.freshJoinPointId();
    var branches: [2]LIR.CFStmtId = undefined;
    const orders = [_][2]u32{ .{ 128, 129 }, .{ 129, 128 } };
    for (&branches, orders) |*branch, order| {
        var body = try f.store.addCFStmt(.{ .jump = .{ .target = join_id } }, .test_fixture);
        for (order) |index| {
            const field = try f.local(.str);
            body = try fieldReadStmt(&f, field, record, index, try f.decrefStmt(field, .str, body));
        }
        branch.* = body;
    }
    const choose = try f.store.addCFStmt(.{ .switch_stmt = .{
        .cond = cond,
        .branches = try f.store.addCFSwitchBranches(&.{.{ .value = 1, .body = branches[0] }}),
        .default_branch = branches[1],
    } }, .test_fixture);
    const body = try f.store.addCFStmt(.{ .join = .{
        .id = join_id,
        .params = LIR.LocalSpan.empty(),
        .body = join_body,
        .remainder = choose,
    } }, .test_fixture);
    _ = try f.addProc(&.{ record, cond }, body, .i64);
    try f.certify();
}

test "certify rejects repeated wide field takes and reads after a take" {
    for ([_]bool{ false, true }) |read_after_take| {
        var f = try CertifyTest.init(testing.allocator);
        defer f.deinit();
        const record_layout = try f.layouts.putStructFields(&.{
            .{ .index = 0, .layout = .str },
            .{ .index = 128, .layout = .str },
        });
        const record = try f.local(record_layout);
        const first = try f.local(.str);
        const again = try f.local(.str);
        const result = try f.local(.i64);
        const end = try f.assignI64(result, try f.ret(result));
        const release_again = try f.decrefStmt(again, .str, end);
        const release_first = try f.decrefStmt(first, .str, release_again);
        const read_again = try fieldReadStmt(&f, again, record, 128, if (read_after_take) release_again else release_first);
        const body = try fieldReadStmt(&f, first, record, 128, if (read_after_take)
            try f.decrefStmt(first, .str, read_again)
        else
            read_again);
        _ = try f.addProc(&.{record}, body, .i64);
        try testing.expectError(error.Certification, f.certify());
        const expected = if (read_after_take) "after the field's stored unit was taken" else "without an ownership unit";
        try testing.expect(std.mem.find(u8, f.diag.message(), expected) != null);
    }
}

test "certify validates wide residual shell identities across a join" {
    const cases = [_][]const u32{ &.{128}, &.{}, &.{ 128, 128 }, &.{0}, &.{65536} };
    for (cases, 0..) |absent, case_index| {
        var f = try CertifyTest.init(testing.allocator);
        defer f.deinit();
        const record_layout = try f.layouts.putStructFields(&.{
            .{ .index = 0, .layout = .i64 },
            .{ .index = 128, .layout = .str },
        });
        const record = try f.local(record_layout);
        const alias = try f.local(record_layout);
        const scalar = try f.local(.i64);
        const join_id = f.freshJoinPointId();
        const read_scalar = try fieldReadStmt(&f, scalar, alias, 0, try f.ret(scalar));
        const alias_shell = try f.store.addCFStmt(.{ .assign_ref = .{
            .target = alias,
            .op = .local(record),
            .extra = try f.store.addOptionalStmtRow(LIR.RefExtra, .{
                .residual_shell_absent_fields = try f.store.addU32Span(absent),
            }),
            .next = read_scalar,
        } }, .test_fixture);
        const jump = try f.store.addCFStmt(.{ .jump = .{ .target = join_id } }, .test_fixture);
        const release = try f.decrefStmt(record, record_layout, jump);
        const body = try f.store.addCFStmt(.{ .join = .{
            .id = join_id,
            .params = LIR.LocalSpan.empty(),
            .body = alias_shell,
            .remainder = release,
        } }, .test_fixture);
        _ = try f.addProc(&.{record}, body, .i64);
        if (case_index == 0) {
            try f.certify();
        } else {
            try testing.expectError(error.Certification, f.certify());
            try testing.expect(std.mem.find(u8, f.diag.message(), "residual-shell") != null);
        }
    }
}

test "certify flags a whole release of a partially dismantled record" {
    var f = try CertifyTest.init(testing.allocator);
    defer f.deinit();
    const pair = try f.local(f.pair_str);
    const first = try f.local(.str);
    const result = try f.local(.i64);
    const ret = try f.ret(result);
    const result_assign = try f.assignI64(result, ret);
    const release_pair = try f.decrefStmt(pair, f.pair_str, result_assign);
    const release_first = try f.decrefStmt(first, .str, release_pair);
    const body = try fieldReadStmt(&f, first, pair, 0, release_first);
    _ = try f.addProc(&.{pair}, body, .i64);
    try testing.expectError(error.Certification, f.certify());
    try testing.expect(std.mem.find(u8, f.diag.message(), "partially dismantled") != null);
}

test "certify flags a dismantle that leaves a stored unit unspent" {
    // Only one of the pair's two refcounted fields is taken and the pair is
    // never released whole: the other field's stored unit leaks.
    var f = try CertifyTest.init(testing.allocator);
    defer f.deinit();
    const pair = try f.local(f.pair_str);
    const first = try f.local(.str);
    const result = try f.local(.i64);
    const ret = try f.ret(result);
    const result_assign = try f.assignI64(result, ret);
    const release_first = try f.decrefStmt(first, .str, result_assign);
    const body = try fieldReadStmt(&f, first, pair, 0, release_first);
    _ = try f.addProc(&.{pair}, body, .i64);
    try testing.expectError(error.Certification, f.certify());
    try testing.expect(std.mem.find(u8, f.diag.message(), "unspent") != null);
}

/// `outer = { 0: { 0: Str, 1: Str }, 1: Str }` as a parameter, taking
/// slot 1 through one view and the other slots through a second view
/// (marked with `second_view_shell`) and directly. `release_a` decides
/// whether slot 0 is spent.
fn buildNestedViewTakes(f: *CertifyTest, second_view_shell: []const u32, release_a: bool) Allocator.Error!void {
    const outer_layout = try f.layouts.putStructFields(&.{
        .{ .index = 0, .layout = f.pair_str },
        .{ .index = 1, .layout = .str },
    });
    const outer = try f.local(outer_layout);
    const first_view = try f.local(f.pair_str);
    const b = try f.local(.str);
    const second_view = try f.local(f.pair_str);
    const a = try f.local(.str);
    const c = try f.local(.str);
    const result = try f.local(.i64);
    const ret = try f.ret(result);
    const result_assign = try f.assignI64(result, ret);
    const release_c = try f.decrefStmt(c, .str, result_assign);
    const take_c = try takeFieldStmt(f, c, outer, 1, release_c);
    const after_a = if (release_a) try f.decrefStmt(a, .str, take_c) else take_c;
    const take_a = if (release_a) try takeFieldStmt(f, a, second_view, 0, after_a) else after_a;
    const read_second_view = try f.store.addCFStmt(.{ .assign_ref = .{
        .target = second_view,
        .op = .field(outer, 0),
        .extra = try f.store.addOptionalStmtRow(LIR.RefExtra, .{
            .residual_shell_absent_fields = try f.store.addU32Span(second_view_shell),
        }),
        .next = take_a,
    } }, .test_fixture);
    const release_b = try f.decrefStmt(b, .str, read_second_view);
    const take_b = try takeFieldStmt(f, b, first_view, 1, release_b);
    const body = try fieldReadStmt(f, first_view, outer, 0, take_b);
    _ = try f.addProc(&.{outer}, body, .i64);
}

test "certify accepts takes of nested record fields through views" {
    var f = try CertifyTest.init(testing.allocator);
    defer f.deinit();
    try buildNestedViewTakes(&f, &.{1}, true);
    try f.certify();
}

test "certify flags a view that copies a taken nested field without naming it absent" {
    var f = try CertifyTest.init(testing.allocator);
    defer f.deinit();
    try buildNestedViewTakes(&f, &.{}, true);
    try testing.expectError(error.Certification, f.certify());
    try testing.expect(std.mem.find(u8, f.diag.message(), "after the field's stored unit was taken") != null);
}

test "certify flags a nested field a view dismantle leaves unspent" {
    var f = try CertifyTest.init(testing.allocator);
    defer f.deinit();
    try buildNestedViewTakes(&f, &.{1}, false);
    try testing.expectError(error.Certification, f.certify());
    try testing.expect(std.mem.find(u8, f.diag.message(), "unspent") != null);
}

/// `outer = { 0: { 0: I64, 1: Str }, 1: Str }` as a parameter, both of whose
/// stored units are taken and released, then field 0 read again as a view
/// (marked with `view_shell`) and the scalar inside it read through that view.
fn buildScalarReadThroughSpentView(f: *CertifyTest, view_shell: []const u32) Allocator.Error!void {
    const inner_layout = try f.layouts.putStructFields(&.{
        .{ .index = 0, .layout = .i64 },
        .{ .index = 1, .layout = .str },
    });
    const outer_layout = try f.layouts.putStructFields(&.{
        .{ .index = 0, .layout = inner_layout },
        .{ .index = 1, .layout = .str },
    });
    const outer = try f.local(outer_layout);
    const inner = try f.local(inner_layout);
    const other = try f.local(.str);
    const view = try f.local(inner_layout);
    const scalar = try f.local(.i64);
    const ret = try f.ret(scalar);
    const read_scalar = try fieldReadStmt(f, scalar, view, 0, ret);
    const read_view = try f.store.addCFStmt(.{ .assign_ref = .{
        .target = view,
        .op = .field(outer, 0),
        .extra = try f.store.addOptionalStmtRow(LIR.RefExtra, .{
            .residual_shell_absent_fields = try f.store.addU32Span(view_shell),
        }),
        .next = read_scalar,
    } }, .test_fixture);
    const release_other = try f.decrefStmt(other, .str, read_view);
    const take_other = try takeFieldStmt(f, other, outer, 1, release_other);
    const release_inner = try f.decrefStmt(inner, inner_layout, take_other);
    const body = try takeFieldStmt(f, inner, outer, 0, release_inner);
    _ = try f.addProc(&.{outer}, body, .i64);
}

test "certify accepts a scalar read through a view of a dismantled record whose shell names every slot" {
    var f = try CertifyTest.init(testing.allocator);
    defer f.deinit();
    try buildScalarReadThroughSpentView(&f, &.{1});
    try f.certify();
}

test "certify flags a view of a dismantled record that leaves its taken slot unnamed" {
    var f = try CertifyTest.init(testing.allocator);
    defer f.deinit();
    try buildScalarReadThroughSpentView(&f, &.{});
    try testing.expectError(error.Certification, f.certify());
    try testing.expect(std.mem.find(u8, f.diag.message(), "use of dead refcounted local") != null);
}

/// What `buildUnionReadAfterTake` reads through the tag union view after its
/// discriminant.
const UnionViewPayloadRead = enum { none, whole, scalar };

/// `outer = { 0: [Z, P({ Str, U64 })], 1: Str }` as a parameter whose union
/// is taken and released, then read again as a tag union (marked with
/// `union_shell`) for its discriminant, and then per `payload_read` for its
/// whole payload or the payload's scalar, before field 1 is taken and
/// released.
fn buildUnionReadAfterTake(f: *CertifyTest, union_shell: []const u32, payload_read: UnionViewPayloadRead) Allocator.Error!void {
    const payload_layout = try f.layouts.putStructFields(&.{
        .{ .index = 0, .layout = .str },
        .{ .index = 1, .layout = .u64 },
    });
    const union_layout = try f.layouts.putTagUnion(&[_]layout_mod.Idx{
        try f.layouts.ensureZstLayout(),
        payload_layout,
    });
    const outer_layout = try f.layouts.putStructFields(&.{
        .{ .index = 0, .layout = union_layout },
        .{ .index = 1, .layout = .str },
    });
    const outer = try f.local(outer_layout);
    const taken_union = try f.local(union_layout);
    const other = try f.local(.str);
    const view = try f.local(union_layout);
    const discriminant = try f.local(.u32);
    const payload = try f.local(payload_layout);
    const scalar = try f.local(.u64);
    const result = try f.local(.i64);
    const ret = try f.ret(result);
    const result_assign = try f.assignI64(result, ret);
    const release_other = try f.decrefStmt(other, .str, result_assign);
    const take_other = try takeFieldStmt(f, other, outer, 1, release_other);
    const after_discriminant = switch (payload_read) {
        .none => take_other,
        .whole => try tagPayloadStructReadStmt(f, payload, view, 1, take_other),
        .scalar => try f.store.addCFStmt(.{ .assign_ref = .{
            .target = scalar,
            .op = .tagPayload(view, 1, 1, 1),
            .next = take_other,
        } }, .test_fixture),
    };
    const read_discriminant = try f.store.addCFStmt(.{ .assign_ref = .{
        .target = discriminant,
        .op = .discriminant(view),
        .next = after_discriminant,
    } }, .test_fixture);
    const read_view = try f.store.addCFStmt(.{ .assign_ref = .{
        .target = view,
        .op = .field(outer, 0),
        .extra = try f.store.addOptionalStmtRow(LIR.RefExtra, .{
            .residual_shell_absent_fields = try f.store.addU32Span(union_shell),
        }),
        .next = read_discriminant,
    } }, .test_fixture);
    const release_union = try f.decrefStmt(taken_union, union_layout, read_view);
    const body = try takeFieldStmt(f, taken_union, outer, 0, release_union);
    _ = try f.addProc(&.{outer}, body, .i64);
}

/// `tag = [Z, P(Str, I64)]` as a parameter whose `P` payload's `Str` is
/// taken and released, after which its `I64` sibling is read: `scalar` as
/// that sibling, or, when `reread`, the `Str` again.
fn buildUnionPayloadReadAfterTake(f: *CertifyTest, reread: bool) Allocator.Error!void {
    const payload_layout = try f.layouts.putStructFields(&[_]layout_mod.StructField{
        .{ .index = 0, .layout = .str },
        .{ .index = 1, .layout = .i64 },
    });
    const tag_layout = try f.layouts.putTagUnion(&.{ try f.layouts.ensureZstLayout(), payload_layout });
    const tag = try f.local(tag_layout);
    const taken = try f.local(.str);
    const again = try f.local(.str);
    const scalar = try f.local(.i64);
    var next = try f.ret(scalar);
    if (reread) next = try f.store.addCFStmt(.{ .assign_ref = .{
        .target = again,
        .op = .tagPayload(tag, 0, 1, 1),
        .next = next,
    } }, .test_fixture);
    next = try f.store.addCFStmt(.{ .assign_ref = .{
        .target = scalar,
        .op = .tagPayload(tag, 1, 1, 1),
        .next = next,
    } }, .test_fixture);
    next = try f.decrefStmt(taken, .str, next);
    next = try f.store.addCFStmt(.{ .assign_ref = .{
        .target = taken,
        .op = .tagPayload(tag, 0, 1, 1),
        .extra = try f.store.addOptionalStmtRow(LIR.RefExtra, .{ .take_kind = .take }),
        .next = next,
    } }, .test_fixture);
    _ = try f.addProc(&.{tag}, next, .i64);
}

test "certify accepts a scalar payload read of a tag union after its refcounted sibling was taken" {
    var f = try CertifyTest.init(testing.allocator);
    defer f.deinit();
    try buildUnionPayloadReadAfterTake(&f, false);
    try f.certify();
}

test "certify flags a refcounted payload read of a tag union after that payload was taken" {
    var f = try CertifyTest.init(testing.allocator);
    defer f.deinit();
    try buildUnionPayloadReadAfterTake(&f, true);
    try testing.expectError(error.Certification, f.certify());
}

test "certify accepts a discriminant read of a taken tag union whose shell names its slot" {
    var f = try CertifyTest.init(testing.allocator);
    defer f.deinit();
    try buildUnionReadAfterTake(&f, &.{0}, .none);
    try f.certify();
}

test "certify flags a tag union read after its slot was taken without naming it absent" {
    var f = try CertifyTest.init(testing.allocator);
    defer f.deinit();
    try buildUnionReadAfterTake(&f, &.{}, .none);
    try testing.expectError(error.Certification, f.certify());
    try testing.expect(std.mem.find(u8, f.diag.message(), "after the field's stored unit was taken") != null);
}

test "certify flags a payload read through a tag union shell" {
    var f = try CertifyTest.init(testing.allocator);
    defer f.deinit();
    try buildUnionReadAfterTake(&f, &.{0}, .whole);
    try testing.expectError(error.Certification, f.certify());
    try testing.expect(std.mem.find(u8, f.diag.message(), "after the field's stored unit was taken") != null);
}

test "certify accepts a scalar payload read through a tag union shell" {
    var f = try CertifyTest.init(testing.allocator);
    defer f.deinit();
    try buildUnionReadAfterTake(&f, &.{0}, .scalar);
    try f.certify();
}

/// What `buildInlineUnionReadAfterTake` reads from the union once its
/// payload's one refcounted field has been taken and released.
const InlineUnionRead = enum {
    /// The scalar beside the taken field, in the variant the take proved.
    scalar,
    /// The same scalar through the other variant.
    scalar_other_variant,
    /// The taken refcounted field again.
    refcounted,
};

/// `tag = [P({ Str, U64 }), Q({ Str, U64 })]` as a parameter holding `Q`,
/// whose payload's `Str` is taken and released, after which `read` reads the
/// union again. Derived equality of a recursive union lowers to this shape,
/// with the recursion box in place of the `Str`.
fn buildInlineUnionReadAfterTake(f: *CertifyTest, read: InlineUnionRead) Allocator.Error!void {
    const payload_layout = try f.layouts.putStructFields(&.{
        .{ .index = 0, .layout = .str },
        .{ .index = 1, .layout = .u64 },
    });
    const union_layout = try f.layouts.putTagUnion(&[_]layout_mod.Idx{ payload_layout, payload_layout });
    const tag = try f.local(union_layout);
    const taken = try f.local(.str);
    const scalar = try f.local(.u64);
    const again = try f.local(.str);
    const result = try f.local(.i64);
    const ret = try f.ret(result);
    const result_assign = try f.assignI64(result, ret);
    const read_stmt = switch (read) {
        .scalar => try f.store.addCFStmt(.{ .assign_ref = .{
            .target = scalar,
            .op = .tagPayload(tag, 1, 1, 1),
            .next = result_assign,
        } }, .test_fixture),
        .scalar_other_variant => try f.store.addCFStmt(.{ .assign_ref = .{
            .target = scalar,
            .op = .tagPayload(tag, 1, 0, 0),
            .next = result_assign,
        } }, .test_fixture),
        .refcounted => try f.store.addCFStmt(.{ .assign_ref = .{
            .target = again,
            .op = .tagPayload(tag, 0, 1, 1),
            .next = try f.decrefStmt(again, .str, result_assign),
        } }, .test_fixture),
    };
    const release_taken = try f.decrefStmt(taken, .str, read_stmt);
    const body = try f.store.addCFStmt(.{ .assign_ref = .{
        .target = taken,
        .op = .tagPayload(tag, 0, 1, 1),
        .extra = try f.store.addOptionalStmtRow(LIR.RefExtra, .{
            .take_kind = .take,
        }),
        .next = release_taken,
    } }, .test_fixture);
    _ = try f.addProc(&.{tag}, body, .i64);
}

test "certify accepts a scalar payload read of an inline tag union whose refcounted payload was taken" {
    var f = try CertifyTest.init(testing.allocator);
    defer f.deinit();
    try buildInlineUnionReadAfterTake(&f, .scalar);
    try f.certify();
}

test "certify flags a scalar payload read of an inline tag union through another variant" {
    var f = try CertifyTest.init(testing.allocator);
    defer f.deinit();
    try buildInlineUnionReadAfterTake(&f, .scalar_other_variant);
    try testing.expectError(error.Certification, f.certify());
    try testing.expect(std.mem.find(u8, f.diag.message(), "payload read of discriminant 0 on a value proven to hold discriminant 1") != null);
}

test "certify flags a refcounted payload read of an inline tag union whose refcounted payload was taken" {
    var f = try CertifyTest.init(testing.allocator);
    defer f.deinit();
    try buildInlineUnionReadAfterTake(&f, .refcounted);
    try testing.expectError(error.Certification, f.certify());
    try testing.expect(std.mem.find(u8, f.diag.message(), "use of dead refcounted local") != null);
}

/// `record = { 0: Str, 1: Str }` as a parameter, copied into the join cell
/// `cell` by a retained alias, so the one record value holds two units. The
/// record gives field 0 away before the jump; in the join body the cell's
/// field 0 moves into `held`, which is carried into a second join; there the
/// cell gives field 1 away and the record gives field 1 away last.
/// `.overtake` also takes the record's field 0 a second time, a third claim
/// of a field the two units hold only twice; `.read_spent` reads the
/// record's field 0 once the cell's field 0 has moved into `held`, when both
/// units have given it away.
const RetainedCopyVariant = enum { sound, overtake, read_spent };

fn buildRetainedCopyDismantledAcrossJoin(f: *CertifyTest, variant: RetainedCopyVariant) Allocator.Error!void {
    const held_layout = try f.layouts.putStructFields(&.{.{ .index = 0, .layout = .str }});
    const record = try f.local(f.pair_str);
    const copy = try f.local(f.pair_str);
    const cell = try f.local(f.pair_str);
    const record_first = try f.local(.str);
    const cell_first = try f.local(.str);
    const held = try f.local(held_layout);
    const out = try f.local(held_layout);
    const cell_second = try f.local(.str);
    const record_second = try f.local(.str);
    const record_first_again = try f.local(.str);
    const record_first_peek = try f.local(.str);
    const result = try f.local(.i64);
    const join_cell = f.freshJoinPointId();
    const join_out = f.freshJoinPointId();

    var after = try f.ret(result);
    after = try f.assignI64(result, after);
    after = try f.decrefStmt(out, held_layout, after);
    if (variant == .overtake) {
        after = try f.decrefStmt(record_first_again, .str, after);
        after = try takeFieldStmt(f, record_first_again, record, 0, after);
    }
    after = try f.decrefStmt(record_second, .str, after);
    after = try takeFieldStmt(f, record_second, record, 1, after);
    after = try f.decrefStmt(cell_second, .str, after);
    after = try takeFieldStmt(f, cell_second, cell, 1, after);

    var cell_body = try f.store.addCFStmt(.{ .jump = .{ .target = join_out } }, .test_fixture);
    cell_body = try f.store.addCFStmt(.{ .set_local = .{ .target = out, .value = held, .mode = .initialize_join_param, .next = cell_body } }, .test_fixture);
    if (variant == .read_spent) cell_body = try fieldReadStmt(f, record_first_peek, record, 0, cell_body);
    cell_body = try f.store.addCFStmt(.{ .assign_struct = .{ .target = held, .fields = try f.store.addLocalSpan(&.{cell_first}), .next = cell_body } }, .test_fixture);
    cell_body = try takeFieldStmt(f, cell_first, cell, 0, cell_body);
    cell_body = try f.store.addCFStmt(.{ .join = .{
        .id = join_out,
        .params = try f.store.addLocalSpan(&.{out}),
        .body = after,
        .remainder = cell_body,
    } }, .test_fixture);

    var enter = try f.store.addCFStmt(.{ .jump = .{ .target = join_cell } }, .test_fixture);
    enter = try f.decrefStmt(record_first, .str, enter);
    enter = try takeFieldStmt(f, record_first, record, 0, enter);
    enter = try f.store.addCFStmt(.{ .set_local = .{ .target = cell, .value = copy, .mode = .initialize_join_param, .next = enter } }, .test_fixture);
    enter = try f.increfStmt(copy, f.pair_str, enter);
    enter = try f.store.addCFStmt(.{ .assign_ref = .{ .target = copy, .op = .local(record), .next = enter } }, .test_fixture);
    const body = try f.store.addCFStmt(.{ .join = .{
        .id = join_cell,
        .params = try f.store.addLocalSpan(&.{cell}),
        .body = cell_body,
        .remainder = enter,
    } }, .test_fixture);
    _ = try f.addProc(&.{record}, body, .i64);
}

test "certify accepts dismantling a retained copy while the original's dismantle is incomplete" {
    var f = try CertifyTest.init(testing.allocator);
    defer f.deinit();
    try buildRetainedCopyDismantledAcrossJoin(&f, .sound);
    f.certify() catch |err| {
        std.debug.print("certifier: {s}\n", .{f.diag.message()});
        return err;
    };
}

test "certify flags a field taken more times than its value holds units" {
    var f = try CertifyTest.init(testing.allocator);
    defer f.deinit();
    try buildRetainedCopyDismantledAcrossJoin(&f, .overtake);
    try testing.expectError(error.Certification, f.certify());
}

test "certify flags a read of a field every unit of its value gave away" {
    var f = try CertifyTest.init(testing.allocator);
    defer f.deinit();
    try buildRetainedCopyDismantledAcrossJoin(&f, .read_spent);
    try testing.expectError(error.Certification, f.certify());
    try testing.expect(std.mem.find(u8, f.diag.message(), "after the field's stored unit was taken") != null);
}

test "certify flags a double take of one field" {
    var f = try CertifyTest.init(testing.allocator);
    defer f.deinit();
    const pair = try f.local(f.pair_str);
    const first = try f.local(.str);
    const again = try f.local(.str);
    const result = try f.local(.i64);
    const ret = try f.ret(result);
    const result_assign = try f.assignI64(result, ret);
    const release_again = try f.decrefStmt(again, .str, result_assign);
    const release_first = try f.decrefStmt(first, .str, release_again);
    const read_again = try fieldReadStmt(&f, again, pair, 0, release_first);
    const body = try fieldReadStmt(&f, first, pair, 0, read_again);
    _ = try f.addProc(&.{pair}, body, .i64);
    try testing.expectError(error.Certification, f.certify());
}

test "certify accepts a take consumed by an owned call argument" {
    // The taken field's unit leaves through a call instead of a release; the
    // residual other field is released at the pair's death point.
    var f = try CertifyTest.init(testing.allocator);
    defer f.deinit();
    const pair = try f.local(f.pair_str);
    const taken = try f.local(.str);
    const residual = try f.local(.str);
    const callee_arg = try f.local(.str);
    const callee_result = try f.local(.i64);
    const callee_ret = try f.ret(callee_result);
    const callee_result_assign = try f.assignI64(callee_result, callee_ret);
    const callee_release = try f.decrefStmt(callee_arg, .str, callee_result_assign);
    const callee = try f.addProc(&.{callee_arg}, callee_release, .i64);

    const result = try f.local(.i64);
    const ret = try f.ret(result);
    const call = try f.store.addCFStmt(.{ .assign_call = .{
        .target = result,
        .proc = callee,
        .args = try f.store.addLocalSpan(&.{taken}),
        .next = ret,
    } }, .test_fixture);
    const release_residual = try f.decrefStmt(residual, .str, call);
    const read_residual = try fieldReadStmt(&f, residual, pair, 1, release_residual);
    const body = try fieldReadStmt(&f, taken, pair, 0, read_residual);
    _ = try f.addProc(&.{pair}, body, .i64);
    try f.certify();
}

test "certify accepts moving an active tag variant's complete RC payload" {
    var f = try CertifyTest.init(testing.allocator);
    defer f.deinit();
    const tag_pair = try f.layouts.putTagUnion(&[_]layout_mod.Idx{
        try f.layouts.ensureZstLayout(),
        f.pair_str,
    });

    const callee_arg = try f.local(f.pair_str);
    const callee_result = try f.local(.i64);
    const callee_ret = try f.ret(callee_result);
    const callee_result_assign = try f.assignI64(callee_result, callee_ret);
    const callee_release = try f.decrefStmt(callee_arg, f.pair_str, callee_result_assign);
    const callee = try f.addProc(&.{callee_arg}, callee_release, .i64);

    const tag = try f.local(tag_pair);
    const payload = try f.local(f.pair_str);
    const result = try f.local(.i64);
    const ret = try f.ret(result);
    const call = try f.store.addCFStmt(.{ .assign_call = .{
        .target = result,
        .proc = callee,
        .args = try f.store.addLocalSpan(&.{payload}),
        .next = ret,
    } }, .test_fixture);
    const body = try tagPayloadStructReadStmt(&f, payload, tag, 1, call);
    _ = try f.addProc(&.{tag}, body, .i64);
    try f.certify();
}

test "certify carries a complete tag payload's unit through a join cell" {
    var f = try CertifyTest.init(testing.allocator);
    defer f.deinit();
    const tag_pair = try f.layouts.putTagUnion(&[_]layout_mod.Idx{
        try f.layouts.ensureZstLayout(),
        f.pair_str,
    });

    const tag = try f.local(tag_pair);
    const payload = try f.local(f.pair_str);
    const join_payload = try f.local(f.pair_str);
    const result = try f.local(.i64);
    const join_id = f.freshJoinPointId();

    const ret = try f.ret(result);
    const result_assign = try f.assignI64(result, ret);
    const release_payload = try f.decrefStmt(join_payload, f.pair_str, result_assign);
    const jump = try f.store.addCFStmt(.{ .jump = .{ .target = join_id } }, .test_fixture);
    const set_payload = try f.store.addCFStmt(.{ .set_local = .{
        .target = join_payload,
        .value = payload,
        .mode = .initialize_join_param,
        .next = jump,
    } }, .test_fixture);
    const payload_read = try tagPayloadStructReadStmt(&f, payload, tag, 1, set_payload);
    const join_stmt = try f.store.addCFStmt(.{ .join = .{
        .id = join_id,
        .params = try f.store.addLocalSpan(&.{join_payload}),
        .body = release_payload,
        .remainder = payload_read,
    } }, .test_fixture);
    _ = try f.addProc(&.{tag}, join_stmt, .i64);
    try f.certify();
}

test "certify rejects moving only part of an active tag payload" {
    var f = try CertifyTest.init(testing.allocator);
    defer f.deinit();
    const tag_pair = try f.layouts.putTagUnion(&[_]layout_mod.Idx{
        try f.layouts.ensureZstLayout(),
        f.pair_str,
    });

    const tag = try f.local(tag_pair);
    const partial = try f.local(.str);
    const result = try f.local(.i64);
    const ret = try f.ret(result);
    const result_assign = try f.assignI64(result, ret);
    const release_partial = try f.decrefStmt(partial, .str, result_assign);
    const body = try f.store.addCFStmt(.{ .assign_ref = .{
        .target = partial,
        .op = .tagPayload(tag, 0, 1, 1),
        .next = release_partial,
    } }, .test_fixture);
    _ = try f.addProc(&.{tag}, body, .i64);
    try testing.expectError(error.Certification, f.certify());
    try testing.expect(std.mem.find(u8, f.diag.message(), "without an ownership unit") != null);
}

test "certify rejects an outcome-specialized return without an exact discriminant witness" {
    var f = try CertifyTest.init(testing.allocator);
    defer f.deinit();

    const result_layout = try f.layouts.putTagUnion(&[_]layout_mod.Idx{
        try f.layouts.ensureZstLayout(),
        .str,
    });
    const restitutable = try f.local(.str);
    const result = try f.local(result_layout);
    const body = try f.ret(result);
    _ = try f.addProc(&.{ restitutable, result }, body, result_layout);

    const sigs = [_]arc_sig.RcSig{.{
        .outcomes = .{ .start = 0, .len = 1 },
    }};
    const outcomes = [_]arc_sig.Outcome{.{
        .discriminant = 0,
        .restituted_params = arc_sig.paramBit(0).?,
    }};

    try testing.expectError(error.Certification, f.certifyWith(.{
        .sigs = &sigs,
        .outcomes = &outcomes,
    }));
    try testing.expect(std.mem.find(
        u8,
        f.diag.message(),
        "outcome-specialized return lacked an exact current result discriminant witness",
    ) != null);
}

test "certify rejects an outcome-specialized return witnessed only through another returned local" {
    var f = try CertifyTest.init(testing.allocator);
    defer f.deinit();

    const result_layout = try f.layouts.putTagUnion(&[_]layout_mod.Idx{ .str, .str });
    const choose = try f.local(.i64);
    const text = try f.local(.str);
    const witnessed = try f.local(result_layout);
    const unwitnessed = try f.local(result_layout);

    const returns_witnessed = try f.store.addCFStmt(.{ .assign_tag = .{
        .target = witnessed,
        .variant_index = 0,
        .discriminant = 0,
        .payload = text,
        .next = try f.ret(witnessed),
    } }, .test_fixture);
    const returns_other = try f.store.addCFStmt(.{ .assign_tag = .{
        .target = witnessed,
        .variant_index = 0,
        .discriminant = 0,
        .payload = text,
        .next = try f.ret(unwitnessed),
    } }, .test_fixture);
    const body = try f.store.addCFStmt(.{ .switch_stmt = .{
        .cond = choose,
        .branches = try f.store.addCFSwitchBranches(&.{.{ .value = 1, .body = returns_witnessed }}),
        .default_branch = returns_other,
        .continuation = null,
    } }, .test_fixture);
    _ = try f.addProc(&.{ choose, unwitnessed }, try f.assignStr(text, body), result_layout);

    const sigs = [_]arc_sig.RcSig{.{ .outcomes = .{ .start = 0, .len = 1 } }};
    const outcomes = [_]arc_sig.Outcome{.{ .discriminant = 0, .restituted_params = 0 }};
    try testing.expectError(error.Certification, f.certifyWith(.{
        .sigs = &sigs,
        .outcomes = &outcomes,
    }));
    try testing.expect(std.mem.find(
        u8,
        f.diag.message(),
        "outcome-specialized return lacked an exact current result discriminant witness",
    ) != null);
}

test "certify rejects an arm whose outcomes disagree on returning an argument" {
    // The callee returns its string on outcomes 0 and 2 and consumes it on
    // outcome 1. The caller names only outcome 0, so its default arm would
    // lose the string whenever outcome 2 reaches it.
    var f = try CertifyTest.init(testing.allocator);
    defer f.deinit();
    const result_layout = try f.layouts.putTagUnion(&[_]layout_mod.Idx{
        try f.layouts.ensureZstLayout(),
        .str,
        try f.layouts.ensureZstLayout(),
    });

    const text = try f.local(.str);
    const select = try f.local(.i64);
    const returned = try f.local(result_layout);
    var arms: [3]LIR.CFStmtId = undefined;
    for (&arms, [_]?LIR.LocalId{ null, text, null }, 0..) |*arm, payload, discriminant| {
        arm.* = try f.store.addCFStmt(.{ .assign_tag = .{
            .target = returned,
            .variant_index = @intCast(discriminant),
            .discriminant = @intCast(discriminant),
            .payload = payload,
            .next = try f.ret(returned),
        } }, .test_fixture);
    }
    const callee_body = try f.store.addCFStmt(.{ .switch_stmt = .{
        .cond = select,
        .branches = try f.store.addCFSwitchBranches(&.{ .{ .value = 0, .body = arms[0] }, .{ .value = 1, .body = arms[1] } }),
        .default_branch = arms[2],
    } }, .test_fixture);
    const callee = try f.addProc(&.{ text, select }, callee_body, result_layout);

    const argument = try f.local(.str);
    const caller_select = try f.local(.i64);
    const result = try f.local(result_layout);
    const discriminant = try f.local(.u8);
    const output = try f.local(.i64);
    const restored = try f.decrefStmt(result, result_layout, try f.assignI64(output, try f.ret(output)));
    const restored_arm = try f.decrefStmt(argument, .str, restored);
    const default_arm = try f.decrefStmt(result, result_layout, try f.assignI64(output, try f.ret(output)));
    const refine = try f.store.addCFStmt(.{ .switch_stmt = .{
        .cond = discriminant,
        .branches = try f.store.addCFSwitchBranches(&.{.{ .value = 0, .body = restored_arm }}),
        .default_branch = default_arm,
    } }, .test_fixture);
    const read_discriminant = try f.store.addCFStmt(.{ .assign_ref = .{
        .target = discriminant,
        .op = .discriminant(result),
        .next = refine,
    } }, .test_fixture);
    const call = try f.store.addCFStmt(.{ .assign_call = .{
        .target = result,
        .proc = callee,
        .args = try f.store.addLocalSpan(&.{ argument, caller_select }),
        .next = read_discriminant,
    } }, .test_fixture);
    _ = try f.addProc(&.{ argument, caller_select }, call, .i64);

    const sigs = [_]arc_sig.RcSig{ .{ .outcomes = .{ .start = 0, .len = 3 } }, .{} };
    const text_bit = arc_sig.paramBit(0).?;
    const outcomes = [_]arc_sig.Outcome{
        .{ .discriminant = 0, .restituted_params = text_bit },
        .{ .discriminant = 1, .restituted_params = 0 },
        .{ .discriminant = 2, .restituted_params = text_bit },
    };
    try testing.expectError(error.Certification, f.certifyWith(.{ .sigs = &sigs, .outcomes = &outcomes }));
    try testing.expect(std.mem.find(u8, f.diag.message(), "disagree on returning argument position 0") != null);
}

test "certify holds a procedure to the variants its signature never returns" {
    // `keep` takes a string and returns it in variant 1. Its signature says
    // that it returns no other variant, and a caller releases the string itself
    // on the arm for variant 0.
    const Case = enum { as_declared, returns_the_other, borrows_its_argument };
    for ([_]Case{ .as_declared, .returns_the_other, .borrows_its_argument }) |case| {
        var f = try CertifyTest.init(testing.allocator);
        defer f.deinit();
        const result_layout = try f.layouts.putTagUnion(&.{ .str, .str });
        const text = try f.local(.str);
        const returned = try f.local(result_layout);
        const variant: u16 = if (case == .returns_the_other) 0 else 1;
        const keep = try f.addProc(&.{text}, try f.store.addCFStmt(.{ .assign_tag = .{
            .target = returned,
            .variant_index = variant,
            .discriminant = variant,
            .payload = text,
            .next = try f.ret(returned),
        } }, .test_fixture), result_layout);

        const argument = try f.local(.str);
        const result = try f.local(result_layout);
        const discriminant = try f.local(.u8);
        const output = try f.local(.i64);
        const kept = try f.decrefStmt(result, result_layout, try f.assignI64(output, try f.ret(output)));
        const other = try f.decrefStmt(argument, .str, try f.decrefStmt(result, result_layout, try f.assignI64(output, try f.ret(output))));
        const refine = try f.store.addCFStmt(.{ .switch_stmt = .{
            .cond = discriminant,
            .branches = try f.store.addCFSwitchBranches(&.{.{ .value = 1, .body = kept }}),
            .default_branch = other,
        } }, .test_fixture);
        _ = try f.addProc(&.{argument}, try f.store.addCFStmt(.{ .assign_call = .{
            .target = result,
            .proc = keep,
            .args = try f.store.addLocalSpan(&.{argument}),
            .next = try f.store.addCFStmt(.{ .assign_ref = .{
                .target = discriminant,
                .op = .discriminant(result),
                .next = refine,
            } }, .test_fixture),
        } }, .test_fixture), .i64);

        const text_bit = arc_sig.paramBit(0).?;
        const sigs = [_]arc_sig.RcSig{ .{
            .outcomes = .{ .start = 0, .len = 2 },
            .borrowed_params = if (case == .borrows_its_argument) text_bit else 0,
        }, .{} };
        const outcomes = [_]arc_sig.Outcome{
            .{ .discriminant = 1, .restituted_params = 0 },
            .{ .discriminant = arc_sig.Outcome.never_returned, .restituted_params = text_bit },
        };
        const checked = f.certifyWith(.{ .sigs = &sigs, .outcomes = &outcomes });
        const message = switch (case) {
            .as_declared => {
                try checked;
                continue;
            },
            .returns_the_other => "returned discriminant 0 was absent from the proc's complete ARC outcome signature",
            .borrows_its_argument => "outcome signature named unavailable owned parameter position 0",
        };
        try testing.expectError(error.Certification, checked);
        try testing.expect(std.mem.find(u8, f.diag.message(), message) != null);
    }
}

// Outcome reachability is checked per procedure: a discriminant returned by an
// earlier procedure does not count as reached by a later procedure that
// publishes it without ever returning it.
test "certify rejects a published outcome reached only by an earlier procedure" {
    var f = try CertifyTest.init(testing.allocator);
    defer f.deinit();

    const result_layout = try f.layouts.putTagUnion(&[_]layout_mod.Idx{ .str, .str });

    // Procedure 0 returns discriminant 0 and publishes only outcome 0.
    const first_text = try f.local(.str);
    const first_result = try f.local(result_layout);
    const first_ret = try f.ret(first_result);
    const first_tag = try f.store.addCFStmt(.{ .assign_tag = .{
        .target = first_result,
        .variant_index = 0,
        .discriminant = 0,
        .payload = first_text,
        .next = first_ret,
    } }, .test_fixture);
    _ = try f.addProc(&.{}, try f.assignStr(first_text, first_tag), result_layout);

    // Procedure 1 returns only discriminant 1 but publishes outcomes 0 and 1.
    const second_text = try f.local(.str);
    const second_result = try f.local(result_layout);
    const second_ret = try f.ret(second_result);
    const second_tag = try f.store.addCFStmt(.{ .assign_tag = .{
        .target = second_result,
        .variant_index = 1,
        .discriminant = 1,
        .payload = second_text,
        .next = second_ret,
    } }, .test_fixture);
    _ = try f.addProc(&.{}, try f.assignStr(second_text, second_tag), result_layout);

    const sigs = [_]arc_sig.RcSig{
        .{ .outcomes = .{ .start = 0, .len = 1 } },
        .{ .outcomes = .{ .start = 1, .len = 2 } },
    };
    const outcomes = [_]arc_sig.Outcome{
        .{ .discriminant = 0, .restituted_params = 0 },
        .{ .discriminant = 0, .restituted_params = 0 },
        .{ .discriminant = 1, .restituted_params = 0 },
    };

    try testing.expectError(error.Certification, f.certifyWith(.{
        .sigs = &sigs,
        .outcomes = &outcomes,
    }));
    try testing.expect(std.mem.find(
        u8,
        f.diag.message(),
        "published outcome discriminant 0 was not reached by emitted control flow",
    ) != null);
}

test "certify rejects consuming Box.unbox after the ARC boundary" {
    var f = try CertifyTest.init(testing.allocator);
    defer f.deinit();

    const box_str = try f.layouts.insertBox(.str);
    const boxed = try f.local(box_str);
    const payload = try f.local(.str);
    const ret = try f.ret(payload);
    const body = try f.store.addCFStmt(.{ .assign_low_level = .{
        .target = payload,
        .op = .box_unbox,
        .rc_effect = try f.store.addRcEffect(LIR.LowLevel.box_unbox.rcEffect()),
        .args = try f.store.addLocalSpan(&.{boxed}),
        .next = ret,
    } }, .test_fixture);
    _ = try f.addProc(&.{boxed}, body, .str);

    try testing.expectError(error.Certification, f.certify());
    try testing.expect(std.mem.find(u8, f.diag.message(), "post-ARC LIR retained a consuming box_unbox") != null);
}

test "certify rejects a consuming capture load after the ARC boundary" {
    var f = try CertifyTest.init(testing.allocator);
    defer f.deinit();

    const erased_callable = try f.layouts.insertErasedCallable();
    const captures = try f.layouts.putStructFields(&[_]layout_mod.StructField{.{ .index = 0, .layout = .str }});
    const capture_ptr = try f.local(.opaque_ptr);
    const owner = try f.local(erased_callable);
    const record = try f.local(captures);
    const ret = try f.ret(record);
    const body = try f.store.addCFStmt(.{ .assign_low_level = .{
        .target = record,
        .op = .erased_capture_load,
        .rc_effect = try f.store.addRcEffect(LIR.LowLevel.erased_capture_load.rcEffect()),
        .args = try f.store.addLocalSpan(&.{ capture_ptr, owner }),
        .next = ret,
    } }, .test_fixture);
    _ = try f.addProc(&.{ capture_ptr, owner }, body, captures);

    try testing.expectError(error.Certification, f.certify());
    try testing.expect(std.mem.find(u8, f.diag.message(), "post-ARC LIR retained a consuming erased_capture_load") != null);
}

const FrameNestShape = enum {
    /// The inner loop never names the outer string; the outer loop's exit
    /// releases it.
    valid,
    /// The inner loop releases the outer string through an alias bound before
    /// it, and the outer exit releases it again.
    inner_alias_release,
    /// An inner path returns while the outer string is still owned.
    inner_terminal_leak,
};

/// An outer loop owning a string, around an inner loop that exits by
/// continuing the outer loop. The string is a frame value of the inner loop
/// unless the inner loop names it.
fn buildFrameNest(f: *CertifyTest, shape: FrameNestShape) Allocator.Error!void {
    const outer_value = try f.local(.str);
    const alias = try f.local(.str);
    const inner_value = try f.local(.str);
    const cond = try f.local(.i64);
    const result = try f.local(.i64);
    const outer_join = f.freshJoinPointId();
    const inner_join = f.freshJoinPointId();

    // Inner loop: exit releases its own string and continues the outer loop.
    const continue_outer = try f.store.addCFStmt(.{ .jump = .{ .target = outer_join } }, .test_fixture);
    const inner_exit_tail = switch (shape) {
        .inner_alias_release => try f.decrefStmt(alias, .str, continue_outer),
        .valid, .inner_terminal_leak => continue_outer,
    };
    const inner_exit = try f.decrefStmt(inner_value, .str, inner_exit_tail);
    const inner_back = try f.store.addCFStmt(.{ .jump = .{ .target = inner_join } }, .test_fixture);
    const inner_default = switch (shape) {
        .inner_terminal_leak => try f.decrefStmt(inner_value, .str, try f.assignI64(result, try f.ret(result))),
        .valid, .inner_alias_release => inner_back,
    };
    const inner_body = try f.store.addCFStmt(.{ .switch_stmt = .{
        .cond = cond,
        .branches = try f.store.addCFSwitchBranches(&.{.{ .value = 1, .body = inner_exit }}),
        .default_branch = inner_default,
    } }, .test_fixture);
    const inner_entry = try f.store.addCFStmt(.{ .jump = .{ .target = inner_join } }, .test_fixture);
    const inner = try f.store.addCFStmt(.{ .join = .{
        .id = inner_join,
        .params = LIR.LocalSpan.empty(),
        .body = inner_body,
        .remainder = inner_entry,
    } }, .test_fixture);
    var outer_default = try f.assignStr(inner_value, inner);
    if (shape == .inner_alias_release) {
        outer_default = try f.store.addCFStmt(.{ .assign_ref = .{
            .target = alias,
            .op = .local(outer_value),
            .next = outer_default,
        } }, .test_fixture);
    }

    // Outer loop: exit releases the outer string and returns.
    const outer_exit = try f.decrefStmt(outer_value, .str, try f.assignI64(result, try f.ret(result)));
    const outer_body = try f.store.addCFStmt(.{ .switch_stmt = .{
        .cond = cond,
        .branches = try f.store.addCFSwitchBranches(&.{.{ .value = 1, .body = outer_exit }}),
        .default_branch = outer_default,
    } }, .test_fixture);
    const outer_entry = try f.store.addCFStmt(.{ .jump = .{ .target = outer_join } }, .test_fixture);
    const outer = try f.store.addCFStmt(.{ .join = .{
        .id = outer_join,
        .params = LIR.LocalSpan.empty(),
        .body = outer_body,
        .remainder = outer_entry,
    } }, .test_fixture);
    const body = try f.assignStr(outer_value, try f.assignI64(cond, outer));
    _ = try f.addProc(&.{}, body, .i64);
}

test "certify carries an outer loop's value through an inner loop that never names it" {
    var f = try CertifyTest.init(testing.allocator);
    defer f.deinit();
    try buildFrameNest(&f, .valid);
    try f.certify();
}

test "certify rejects an inner loop releasing an outer value through an alias" {
    var f = try CertifyTest.init(testing.allocator);
    defer f.deinit();
    try buildFrameNest(&f, .inner_alias_release);
    try testing.expectError(error.Certification, f.certify());
}

test "certify rejects an inner loop returning while an outer value is still owned" {
    var f = try CertifyTest.init(testing.allocator);
    defer f.deinit();
    try buildFrameNest(&f, .inner_terminal_leak);
    try testing.expectError(error.Certification, f.certify());
    try testing.expect(std.mem.find(u8, f.diag.message(), "leaked") != null);
}

/// One sibling of a nested record is carried while a loop rebuilds the other.
/// The loop's inner join never names that sibling, so its frame must preserve
/// the intermediate projection needed to claim the sibling on the next exit.
fn buildNestedSiblingAcrossInnerJoin(f: *CertifyTest, overconsume: bool) Allocator.Error!void {
    const chosen_layout = try f.layouts.insertList(.str);
    const sibling_layout = try f.layouts.insertList(f.pair_str);
    const pair = try f.layouts.putStructFields(&.{ .{ .index = 0, .layout = chosen_layout }, .{ .index = 1, .layout = sibling_layout } });
    const root_layout = try f.layouts.putStructFields(&.{
        .{ .index = 0, .layout = pair },
        .{ .index = 1, .layout = .str },
    });
    const root = try f.local(root_layout);
    const cond = try f.local(.i64);
    const inner = try f.local(pair);
    const inner_again = try f.local(pair);
    const sibling = try f.local(sibling_layout);
    const chosen = try f.local(chosen_layout);
    const outer_piece = try f.local(.str);
    const loop_param = try f.local(chosen_layout);
    const result_pair = try f.local(pair);
    const result_root = try f.local(root_layout);
    const outer_param = try f.local(pair);
    const sibling_field = try f.local(sibling_layout);
    const acc = try f.local(chosen_layout);
    const next_acc = try f.local(chosen_layout);
    const outer = f.freshJoinPointId();
    const loop = f.freshJoinPointId();
    const done = try f.store.addCFStmt(.{ .assign_struct = .{ .target = result_root, .fields = try f.store.addLocalSpan(&.{ outer_param, outer_piece }), .next = try f.ret(result_root) } }, .test_fixture);
    var exit = try f.store.addCFStmt(.{ .jump = .{ .target = outer } }, .test_fixture);
    exit = try f.store.addCFStmt(.{ .set_local = .{ .target = outer_param, .value = result_pair, .mode = .initialize_join_param, .next = exit } }, .test_fixture);
    exit = try f.store.addCFStmt(.{ .assign_struct = .{ .target = result_pair, .fields = try f.store.addLocalSpan(&.{ acc, sibling }), .next = exit } }, .test_fixture);

    if (overconsume) exit = try f.decrefStmt(sibling, sibling_layout, exit);
    exit = try f.decrefStmt(loop_param, chosen_layout, exit);
    var back = try f.store.addCFStmt(.{ .jump = .{ .target = loop } }, .test_fixture);
    back = try f.store.addCFStmt(.{ .set_local = .{ .target = acc, .value = next_acc, .mode = .initialize_join_param, .next = back } }, .test_fixture);
    back = try f.store.addCFStmt(.{ .assign_list = .{ .target = next_acc, .elems = .empty(), .next = back } }, .test_fixture);
    back = try f.decrefStmt(acc, chosen_layout, back);
    const nested = f.freshJoinPointId();
    back = try f.store.addCFStmt(.{ .join = .{ .id = nested, .params = .empty(), .body = back, .remainder = try f.store.addCFStmt(.{ .jump = .{ .target = nested } }, .test_fixture) } }, .test_fixture);
    exit = try f.store.addCFStmt(.{ .switch_stmt = .{ .cond = cond, .branches = try f.store.addCFSwitchBranches(&.{.{ .value = 1, .body = exit }}), .default_branch = back } }, .test_fixture);
    var enter = try f.store.addCFStmt(.{ .jump = .{ .target = loop } }, .test_fixture);
    enter = try f.store.addCFStmt(.{ .assign_list = .{ .target = acc, .elems = .empty(), .next = enter } }, .test_fixture);
    enter = try f.store.addCFStmt(.{ .set_local = .{ .target = loop_param, .value = chosen, .mode = .initialize_join_param, .next = enter } }, .test_fixture);
    enter = try f.store.addCFStmt(.{ .assign_ref = .{ .target = chosen, .op = .field(inner_again, 0), .extra = try f.store.addOptionalStmtRow(LIR.RefExtra, .{ .take_kind = .take }), .next = enter } }, .test_fixture);
    enter = try f.store.addCFStmt(.{ .assign_ref = .{ .target = inner_again, .op = .field(root, 0), .next = enter } }, .test_fixture);
    var remainder = try f.store.addCFStmt(.{ .join = .{ .id = loop, .params = try f.store.addLocalSpan(&.{ loop_param, acc }), .body = exit, .remainder = enter } }, .test_fixture);
    remainder = try f.store.addCFStmt(.{ .assign_ref = .{ .target = sibling, .op = .local(sibling_field), .next = remainder } }, .test_fixture);
    remainder = try f.store.addCFStmt(.{ .assign_ref = .{ .target = sibling_field, .op = .field(inner, 1), .extra = try f.store.addOptionalStmtRow(LIR.RefExtra, .{ .take_kind = .take }), .next = remainder } }, .test_fixture);
    remainder = try f.store.addCFStmt(.{ .assign_ref = .{ .target = inner, .op = .field(root, 0), .next = remainder } }, .test_fixture);
    var body = try f.store.addCFStmt(.{ .join = .{ .id = outer, .params = try f.store.addLocalSpan(&.{outer_param}), .body = done, .remainder = remainder } }, .test_fixture);
    body = try takeFieldStmt(f, outer_piece, root, 1, body);
    _ = try f.addProc(&.{ root, cond }, body, root_layout);
}

test "issue 12505 taken nested sibling survives inner join" {
    var f = try CertifyTest.init(testing.allocator);
    defer f.deinit();
    try buildNestedSiblingAcrossInnerJoin(&f, false);
    try f.certify();
}

test "issue 12505 nested sibling cannot be consumed twice across inner join" {
    var f = try CertifyTest.init(testing.allocator);
    defer f.deinit();
    try buildNestedSiblingAcrossInnerJoin(&f, true);
    try testing.expectError(error.Certification, f.certify());
}

test "issue 12505 taken tag record list crosses nested result joins" {
    var f = try CertifyTest.init(testing.allocator);
    defer f.deinit();
    const list_layout = try f.layouts.insertList(.str);
    const payload_layout = try f.layouts.putStructFields(&.{ .{ .index = 0, .layout = .i64 }, .{ .index = 1, .layout = .i64 }, .{ .index = 2, .layout = list_layout } });
    const tag_layout = try f.layouts.putTagUnion(&.{ payload_layout, try f.layouts.ensureZstLayout() });
    const tag = try f.local(tag_layout);
    const payload = try f.local(payload_layout);
    const selected = try f.local(list_layout);
    const result = try f.local(.i64);
    const outer = f.freshJoinPointId();
    const inner = f.freshJoinPointId();
    const done = try f.decrefStmt(selected, list_layout, try f.assignI64(result, try f.ret(result)));
    const jump_outer = try f.store.addCFStmt(.{ .jump = .{ .target = outer } }, .test_fixture);
    var enter = try f.store.addCFStmt(.{ .jump = .{ .target = inner } }, .test_fixture);
    enter = try takeFieldStmt(&f, selected, payload, 2, enter);
    enter = try f.store.addCFStmt(.{ .assign_ref = .{ .target = payload, .op = .tagPayloadStruct(tag, 0, 0), .extra = try f.store.addOptionalStmtRow(LIR.RefExtra, .{ .take_kind = .take }), .next = enter } }, .test_fixture);
    const inner_join = try f.store.addCFStmt(.{ .join = .{ .id = inner, .params = try f.store.addLocalSpan(&.{selected}), .body = jump_outer, .remainder = enter } }, .test_fixture);
    const middle = f.freshJoinPointId();
    const middle_join = try f.store.addCFStmt(.{ .join = .{ .id = middle, .params = .empty(), .body = inner_join, .remainder = try f.store.addCFStmt(.{ .jump = .{ .target = middle } }, .test_fixture) } }, .test_fixture);
    const body = try f.store.addCFStmt(.{ .join = .{ .id = outer, .params = try f.store.addLocalSpan(&.{selected}), .body = done, .remainder = middle_join } }, .test_fixture);
    _ = try f.addProc(&.{tag}, body, .i64);
    try f.certify();
}

/// The selected field escapes a region that owns its intermediate projection,
/// while the outer record remains live to supply the other fields.
fn buildEscapingProjectionWithLiveRoot(f: *CertifyTest, overconsume: bool) Allocator.Error!void {
    const root_layout = try f.layouts.putStructFields(&.{ .{ .index = 0, .layout = f.pair_str }, .{ .index = 1, .layout = .str } });
    const root = try f.local(root_layout);
    const inner_view = try f.local(f.pair_str);
    const selected = try f.local(.str);
    const remaining_view = try f.local(f.pair_str);
    const sibling = try f.local(.str);
    const outer_field = try f.local(.str);
    const result = try f.local(.i64);
    const outer = f.freshJoinPointId();
    const middle = f.freshJoinPointId();
    const inner = f.freshJoinPointId();
    var done = try f.assignI64(result, try f.ret(result));
    done = try f.decrefStmt(outer_field, .str, done);
    done = try f.decrefStmt(sibling, .str, done);
    done = try f.decrefStmt(selected, .str, done);
    if (overconsume) done = try f.decrefStmt(selected, .str, done);
    done = try takeFieldStmt(f, outer_field, root, 1, done);
    done = try takeFieldStmt(f, sibling, remaining_view, 1, done);
    done = try f.store.addCFStmt(.{ .assign_ref = .{ .target = remaining_view, .op = .field(root, 0), .next = done } }, .test_fixture);
    const jump_outer = try f.store.addCFStmt(.{ .jump = .{ .target = outer } }, .test_fixture);
    var enter = try f.store.addCFStmt(.{ .jump = .{ .target = inner } }, .test_fixture);
    enter = try takeFieldStmt(f, selected, inner_view, 0, enter);
    enter = try f.store.addCFStmt(.{ .assign_ref = .{ .target = inner_view, .op = .field(root, 0), .next = enter } }, .test_fixture);
    const inner_join = try f.store.addCFStmt(.{ .join = .{ .id = inner, .params = try f.store.addLocalSpan(&.{selected}), .body = jump_outer, .remainder = enter } }, .test_fixture);
    const middle_join = try f.store.addCFStmt(.{ .join = .{ .id = middle, .params = .empty(), .body = inner_join, .remainder = try f.store.addCFStmt(.{ .jump = .{ .target = middle } }, .test_fixture) } }, .test_fixture);
    const body = try f.store.addCFStmt(.{ .join = .{ .id = outer, .params = try f.store.addLocalSpan(&.{selected}), .body = done, .remainder = middle_join } }, .test_fixture);
    _ = try f.addProc(&.{root}, body, .i64);
}

test "issue 12505 escaping nested projection preserves its independently live root" {
    var f = try CertifyTest.init(testing.allocator);
    defer f.deinit();
    try buildEscapingProjectionWithLiveRoot(&f, false);
    try f.certify();
}

test "issue 12505 escaping nested projection cannot spend its field twice" {
    var f = try CertifyTest.init(testing.allocator);
    defer f.deinit();
    try buildEscapingProjectionWithLiveRoot(&f, true);
    try testing.expectError(error.Certification, f.certify());
}

/// A record taken from its parent is retained once and dismantled field by
/// field, then dismantled again starting from a field the first claim set
/// already spent. With `retain` the second dismantle spends the record's
/// original unit, still held in the parent; without it that unit is the one
/// the first dismantle already spent.
fn buildRetainedRecordDismantledFromParentTwice(f: *CertifyTest, retain: bool) Allocator.Error!void {
    const parent_layout = try f.layouts.putStructFields(&.{.{ .index = 0, .layout = f.pair_str }});
    const parent = try f.local(parent_layout);
    const record = try f.local(f.pair_str);
    const first_a = try f.local(.str);
    const first_b = try f.local(.str);
    const second_a = try f.local(.str);
    const second_b = try f.local(.str);
    const result = try f.local(.i64);
    var body = try f.assignI64(result, try f.ret(result));
    body = try f.decrefStmt(second_a, .str, body);
    body = try takeFieldStmt(f, second_a, record, 0, body);
    body = try f.decrefStmt(second_b, .str, body);
    body = try takeFieldStmt(f, second_b, record, 1, body);
    body = try f.decrefStmt(first_b, .str, body);
    body = try takeFieldStmt(f, first_b, record, 1, body);
    body = try f.decrefStmt(first_a, .str, body);
    body = try takeFieldStmt(f, first_a, record, 0, body);
    if (retain) body = try f.increfStmt(record, f.pair_str, body);
    body = try takeFieldStmt(f, record, parent, 0, body);
    _ = try f.addProc(&.{parent}, body, .i64);
}

test "issue 12505 a retained record's second dismantle spends its unit held in the parent" {
    var f = try CertifyTest.init(testing.allocator);
    defer f.deinit();
    try buildRetainedRecordDismantledFromParentTwice(&f, true);
    try f.certify();
}

test "issue 12505 a record taken from its parent cannot be dismantled twice from one unit" {
    var f = try CertifyTest.init(testing.allocator);
    defer f.deinit();
    try buildRetainedRecordDismantledFromParentTwice(&f, false);
    try testing.expectError(error.Certification, f.certify());
}

/// A record taken from its parent is retained, then two of its units are
/// partly dismantled, each followed by a whole release. The second whole
/// release finds every explicit unit partly dismantled. With `retain_again`
/// it spends the record's original unit, still held in the parent; without
/// it one unit too few exists.
fn buildRecordReleasedWholeBesidePartialUnits(f: *CertifyTest, retain_again: bool) Allocator.Error!void {
    const parent_layout = try f.layouts.putStructFields(&.{.{ .index = 0, .layout = f.pair_str }});
    const parent = try f.local(parent_layout);
    const record = try f.local(f.pair_str);
    const result = try f.local(.i64);
    var taken: [4]LIR.LocalId = undefined;
    for (&taken) |*local| local.* = try f.local(.str);
    var body = try f.assignI64(result, try f.ret(result));
    for ([_]usize{ 0, 1 }) |index| {
        body = try f.decrefStmt(taken[index], .str, body);
        body = try takeFieldStmt(f, taken[index], record, 0, body);
    }
    for ([_]usize{ 2, 3 }) |index| {
        body = try f.decrefStmt(record, f.pair_str, body);
        body = try f.decrefStmt(taken[index], .str, body);
        body = try takeFieldStmt(f, taken[index], record, 1, body);
        if (index == 3 or retain_again) body = try f.increfStmt(record, f.pair_str, body);
    }
    body = try f.increfStmt(record, f.pair_str, body);
    body = try takeFieldStmt(f, record, parent, 0, body);
    _ = try f.addProc(&.{parent}, body, .i64);
}

test "a record's whole release beside partly dismantled units spends its unit held in the parent" {
    var f = try CertifyTest.init(testing.allocator);
    defer f.deinit();
    try buildRecordReleasedWholeBesidePartialUnits(&f, true);
    try f.certify();
}

test "a record's whole release beside partly dismantled units needs a unit of its own" {
    var f = try CertifyTest.init(testing.allocator);
    defer f.deinit();
    try buildRecordReleasedWholeBesidePartialUnits(&f, false);
    try testing.expectError(error.Certification, f.certify());
}

/// Two lists of records and the control flow that selects a string out of
/// either one, the shape a sort's pivot selection takes once it is inlined.
const SelectionFixture = struct {
    list_a: LIR.LocalId,
    list_b: LIR.LocalId,
    list_layout: layout_mod.Idx,
    index: LIR.LocalId,

    fn init(f: *CertifyTest) Allocator.Error!SelectionFixture {
        const list_layout = try f.layouts.insertList(f.pair_str);
        return .{
            .list_a = try f.local(list_layout),
            .list_b = try f.local(list_layout),
            .list_layout = list_layout,
            .index = try f.local(.u64),
        };
    }

    fn arm(
        self: SelectionFixture,
        f: *CertifyTest,
        list: LIR.LocalId,
        param: LIR.LocalId,
        join_id: LIR.JoinPointId,
        ownership: SelectionOwnership,
    ) Allocator.Error!LIR.CFStmtId {
        const element = try f.local(f.pair_str);
        const field = try f.local(.str);
        const jump = try f.store.addCFStmt(.{ .jump = .{ .target = join_id } }, .test_fixture);
        const set = try f.store.addCFStmt(.{ .set_local = .{
            .target = param,
            .value = field,
            .next = jump,
            .mode = .initialize_join_param,
        } }, .test_fixture);
        const retain = switch (ownership) {
            .retained => try f.increfStmt(field, .str, set),
            .borrowed => set,
        };
        const read = try f.store.addCFStmt(.{ .assign_ref = .{
            .target = field,
            .op = .field(element, 0),
            .next = retain,
        } }, .test_fixture);
        return f.store.addCFStmt(.{ .assign_low_level = .{
            .target = element,
            .op = .list_get_unsafe,
            .rc_effect = try f.store.addRcEffect(LIR.LowLevel.list_get_unsafe.rcEffect()),
            .args = try f.store.addLocalSpan(&.{ list, self.index }),
            .next = read,
        } }, .test_fixture);
    }

    fn select(
        self: SelectionFixture,
        f: *CertifyTest,
        param: LIR.LocalId,
        ownership: SelectionOwnership,
        body: LIR.CFStmtId,
    ) Allocator.Error!LIR.CFStmtId {
        const join_id = f.freshJoinPointId();
        const from_a = try self.arm(f, self.list_a, param, join_id, ownership);
        const from_b = try self.arm(f, self.list_b, param, join_id, ownership);
        const choose = try f.store.addCFStmt(.{ .switch_stmt = .{
            .cond = self.index,
            .branches = try f.store.addCFSwitchBranches(&[_]LIR.CFSwitchBranch{.{ .value = 1, .body = from_a }}),
            .default_branch = from_b,
        } }, .test_fixture);
        return f.store.addCFStmt(.{ .join = .{
            .id = join_id,
            .params = try f.store.addLocalSpan(&.{param}),
            .body = body,
            .remainder = choose,
        } }, .test_fixture);
    }
};

const SelectionOwnership = enum { retained, borrowed };

/// Selects a string from either list, releases `released_first` if any, and
/// then reads the selection.
fn certifySelectionRead(ownership: SelectionOwnership, released_first: enum { neither, a, b }) CertifyError!void {
    var f = try CertifyTest.init(testing.allocator);
    defer f.deinit();
    const s = try SelectionFixture.init(&f);
    const selected = try f.local(.str);
    const result = try f.local(.i64);
    const ret = try f.ret(result);
    const assign = try f.assignI64(result, ret);
    const tail = switch (released_first) {
        .neither => try f.decrefStmt(s.list_b, s.list_layout, try f.decrefStmt(s.list_a, s.list_layout, assign)),
        .a => try f.decrefStmt(s.list_b, s.list_layout, assign),
        .b => try f.decrefStmt(s.list_a, s.list_layout, assign),
    };
    const read = try f.store.addCFStmt(.{ .expect = .{ .condition = selected, .next = tail } }, .test_fixture);
    const release = switch (released_first) {
        .neither => read,
        .a => try f.decrefStmt(s.list_a, s.list_layout, read),
        .b => try f.decrefStmt(s.list_b, s.list_layout, read),
    };
    const body = switch (ownership) {
        .retained => try f.decrefStmt(selected, .str, release),
        .borrowed => release,
    };
    const flow = try s.select(&f, selected, ownership, body);
    _ = try f.addProc(&.{ s.list_a, s.list_b, s.index }, flow, .i64);
    try f.certify();
}

test "certify accepts reading a selection while every possible lender lives" {
    try certifySelectionRead(.retained, .neither);
    try certifySelectionRead(.borrowed, .neither);
}

test "certify rejects reading a selection after either possible lender dies" {
    try testing.expectError(error.Certification, certifySelectionRead(.retained, .a));
    try testing.expectError(error.Certification, certifySelectionRead(.retained, .b));
    try testing.expectError(error.Certification, certifySelectionRead(.borrowed, .a));
    try testing.expectError(error.Certification, certifySelectionRead(.borrowed, .b));
}

fn selectionChainWork(count: usize) CertifyError!CertifierWorkStats {
    var f = try CertifyTest.init(testing.allocator);
    defer f.deinit();
    const s = try SelectionFixture.init(&f);
    const result = try f.local(.i64);
    const ret = try f.ret(result);
    var flow = try f.assignI64(result, ret);
    flow = try f.decrefStmt(s.list_b, s.list_layout, try f.decrefStmt(s.list_a, s.list_layout, flow));
    var params = std.ArrayList(LIR.LocalId).empty;
    defer params.deinit(testing.allocator);
    for (0..count) |_| {
        const param = try f.local(.str);
        try params.append(testing.allocator, param);
        flow = try f.decrefStmt(param, .str, flow);
    }
    for (params.items) |param| flow = try s.select(&f, param, .retained, flow);
    _ = try f.addProc(&.{ s.list_a, s.list_b, s.index }, flow, .i64);
    return f.certifyAndMeasureWork();
}

test "certifier keeps consecutive selection work linear" {
    const narrow = try selectionChainWork(4);
    const wide = try selectionChainWork(8);

    // Each selection has two arms, so one group per combination of arms
    // multiplies the work by 16 here. A 3x bound leaves ample headroom for
    // the structural doubling.
    try testing.expect(wide.work_items <= narrow.work_items * 3);
}

/// Certifies a chain of `depth` one-field aggregates, each borrowing the one
/// inside it and the innermost a parameter, whose last link is read either
/// side of the parameter's release.
fn borrowedAggregateChainWork(depth: usize, read: enum { before_release, after_release, both }) CertifyError!CertifierWorkStats {
    var f = try CertifyTest.init(testing.allocator);
    defer f.deinit();
    const wrapper = try f.layouts.putStructFields(&.{.{ .index = 0, .layout = .str }});
    const param = try f.local(.str);
    const links = try testing.allocator.alloc(LIR.LocalId, depth);
    defer testing.allocator.free(links);
    for (links) |*link| link.* = try f.local(wrapper);
    const result = try f.local(.i64);
    const last = links[depth - 1];
    var body = try f.assignI64(result, try f.ret(result));
    if (read != .before_release) body = try f.store.addCFStmt(.{ .expect = .{ .condition = last, .next = body } }, .test_fixture);
    body = try f.decrefStmt(param, .str, body);
    if (read != .after_release) body = try f.store.addCFStmt(.{ .expect = .{ .condition = last, .next = body } }, .test_fixture);
    var level = depth;
    while (level > 0) {
        level -= 1;
        body = try f.store.addCFStmt(.{ .assign_struct = .{
            .target = links[level],
            .fields = try f.store.addLocalSpan(&.{if (level == 0) param else links[level - 1]}),
            .borrowed = true,
            .next = body,
        } }, .test_fixture);
    }
    _ = try f.addProc(&.{param}, body, .i64);
    return f.certifyAndMeasureWork();
}

test "certifier walks a chain of borrowed aggregates once" {
    const small = try borrowedAggregateChainWork(32, .before_release);
    const large = try borrowedAggregateChainWork(256, .before_release);
    try testing.expect(small.liveness_visits >= 32);
    try testing.expect(large.liveness_visits <= small.liveness_visits * 9);
}

test "certify rejects reading a chain of borrowed aggregates after its lender dies" {
    try testing.expectError(error.Certification, borrowedAggregateChainWork(4, .after_release));
    // A value proven live before the release is dead after it.
    try testing.expectError(error.Certification, borrowedAggregateChainWork(4, .both));
}

test "lender unions are exact only over lenders with one proof" {
    const lender_a = SummaryProvenance{ .lender_reprs = &.{0} };
    const lender_b = SummaryProvenance{ .lender_reprs = &.{1} };
    const entry = struct {
        fn at(dense: u32, provenance: ?*const SummaryProvenance) LocalSummary {
            return .{ .dense = dense, .class = .borrowed, .repr = dense, .balance = 0, .condition = .none, .condition_mask = 0, .provenance = provenance };
        }
    }.at;

    // A selection between two lenders that agree on their own proofs.
    const group = [_]LocalSummary{ entry(0, null), entry(1, null), entry(2, &lender_a) };
    const arriving = [_]LocalSummary{ entry(0, null), entry(1, null), entry(2, &lender_b) };
    try testing.expect(Certifier.lenderUnionsAreExact(&group, &arriving));

    // A lender that itself disagrees could die in the union while the member
    // that names it still lives.
    const chained_group = [_]LocalSummary{ entry(0, &lender_b), entry(1, null), entry(2, &lender_a) };
    const chained_arriving = [_]LocalSummary{ entry(0, &lender_a), entry(1, null), entry(2, &lender_b) };
    try testing.expect(!Certifier.lenderUnionsAreExact(&chained_group, &chained_arriving));

    // Each side lending the other name would close a cycle in the union.
    const cycle_group = [_]LocalSummary{ entry(0, &lender_b), entry(1, &lender_b) };
    const cycle_arriving = [_]LocalSummary{ entry(0, &lender_a), entry(1, &lender_a) };
    try testing.expect(!Certifier.lenderUnionsAreExact(&cycle_group, &cycle_arriving));
}

/// A join whose body switches on `tag`, entered from one jump per variant in
/// `entry_variants`. Variant 0's arm leaks `tag`, so the procedure is invalid
/// exactly when the body can be entered under variant 0 or an unknown variant.
fn certifyKnownVariantJoin(entry_variants: []const u32) CertifyError!void {
    var f = try CertifyTest.init(testing.allocator);
    defer f.deinit();
    const tag_pair = try f.layouts.putTagUnion(&[_]layout_mod.Idx{ f.pair_str, f.pair_str, f.pair_str });
    const tag = try f.local(tag_pair);
    const entry_discriminant = try f.local(.u8);
    const body_discriminant = try f.local(.u8);
    const result = try f.local(.i64);
    const join_id = f.freshJoinPointId();

    const invalid_arm = try f.assignI64(result, try f.ret(result));
    const valid_arm = try f.decrefStmt(tag, tag_pair, try f.assignI64(result, try f.ret(result)));
    const body_switch = try f.store.addCFStmt(.{ .switch_stmt = .{
        .cond = body_discriminant,
        .branches = try f.store.addCFSwitchBranches(&[_]LIR.CFSwitchBranch{.{ .value = 0, .body = invalid_arm }}),
        .default_branch = valid_arm,
    } }, .test_fixture);
    const body = try f.store.addCFStmt(.{ .assign_ref = .{
        .target = body_discriminant,
        .op = .discriminant(tag),
        .next = body_switch,
    } }, .test_fixture);

    var branches = std.ArrayList(LIR.CFSwitchBranch).empty;
    defer branches.deinit(testing.allocator);
    for (entry_variants) |variant| {
        try branches.append(testing.allocator, .{
            .value = variant,
            .body = try f.store.addCFStmt(.{ .jump = .{ .target = join_id } }, .test_fixture),
        });
    }
    const entry_switch = try f.store.addCFStmt(.{ .switch_stmt = .{
        .cond = entry_discriminant,
        .branches = try f.store.addCFSwitchBranches(branches.items),
        .default_branch = try f.decrefStmt(tag, tag_pair, try f.assignI64(result, try f.ret(result))),
    } }, .test_fixture);
    const entry_read = try f.store.addCFStmt(.{ .assign_ref = .{
        .target = entry_discriminant,
        .op = .discriminant(tag),
        .next = entry_switch,
    } }, .test_fixture);
    const join_stmt = try f.store.addCFStmt(.{ .join = .{
        .id = join_id,
        .params = try f.store.addLocalSpan(&.{}),
        .body = body,
        .remainder = entry_read,
    } }, .test_fixture);
    _ = try f.addProc(&.{tag}, join_stmt, .i64);
    try f.certify();
}

test "certify known variant prunes a join body's infeasible arm" {
    try certifyKnownVariantJoin(&.{1});
}

test "issue 13304 certify reads the constructed variant after a switch on its alias" {
    var f = try CertifyTest.init(testing.allocator);
    defer f.deinit();
    const tag_layout = try f.layouts.putTagUnion(&.{ .str, try f.layouts.ensureZstLayout(), .i64 });
    const payload = try f.local(.i64);
    const tag = try f.local(tag_layout);
    const alias = try f.local(tag_layout);
    const disc = try f.local(.u8);
    const result = try f.local(.i64);
    const join_id = f.freshJoinPointId();

    // The default arm returns the original payload. The arm that would
    // carry a variant-0 witness into the join is unreachable.
    const read = try f.store.addCFStmt(.{ .assign_ref = .{
        .target = result,
        .op = .tagPayload(tag, 0, 2, 2),
        .next = try f.decrefStmt(tag, tag_layout, try f.ret(result)),
    } }, .test_fixture);
    const jump = try f.store.addCFStmt(.{ .jump = .{ .target = join_id } }, .test_fixture);
    const choose = try f.store.addCFStmt(.{ .switch_stmt = .{
        .cond = disc,
        .branches = try f.store.addCFSwitchBranches(&.{.{ .value = 0, .body = jump }}),
        .default_branch = try f.decrefStmt(tag, tag_layout, try f.ret(payload)),
    } }, .test_fixture);
    const read_disc = try f.store.addCFStmt(.{ .assign_ref = .{
        .target = disc,
        .op = .discriminant(alias),
        .next = choose,
    } }, .test_fixture);
    const join = try f.store.addCFStmt(.{ .join = .{
        .id = join_id,
        .params = .empty(),
        .body = read,
        .remainder = read_disc,
    } }, .test_fixture);
    const copy = try f.store.addCFStmt(.{ .assign_ref = .{ .target = alias, .op = .local(tag), .next = join } }, .test_fixture);
    const body = try f.store.addCFStmt(.{ .assign_tag = .{
        .target = tag,
        .variant_index = 2,
        .discriminant = 2,
        .payload = payload,
        .next = copy,
    } }, .test_fixture);
    _ = try f.addProc(&.{payload}, body, .i64);
    errdefer std.debug.print("{s}\n", .{f.diag.message()});
    try f.certify();
}

test "certify known variant does not prune an arm a later jump reaches" {
    // Branches arrive last-listed first, so variant 1 reaches the join first.
    try testing.expectError(error.Certification, certifyKnownVariantJoin(&.{ 0, 1 }));
}

test "certify reused discriminant across join prunes infeasible variant arm" {
    var f = try CertifyTest.init(testing.allocator);
    defer f.deinit();
    const tag_pair = try f.layouts.putTagUnion(&[_]layout_mod.Idx{ f.pair_str, f.pair_str });
    const tag = try f.local(tag_pair);
    const payload = try f.local(f.pair_str);
    const disc = try f.local(.u8);
    const result = try f.local(.i64);
    const join_id = f.freshJoinPointId();

    const release_default = try f.decrefStmt(tag, tag_pair, try f.assignI64(result, try f.ret(result)));
    const read_v1 = try tagPayloadStructReadStmt(&f, payload, tag, 1, try f.decrefStmt(tag, tag_pair, try f.assignI64(result, try f.ret(result))));
    const join_body = try f.store.addCFStmt(.{ .switch_stmt = .{
        .cond = disc,
        .branches = try f.store.addCFSwitchBranches(&[_]LIR.CFSwitchBranch{.{ .value = 1, .body = read_v1 }}),
        .default_branch = release_default,
    } }, .test_fixture);
    const join_stmt = try f.store.addCFStmt(.{ .join = .{
        .id = join_id,
        .params = .empty(),
        .body = join_body,
        .remainder = try f.store.addCFStmt(.{ .jump = .{ .target = join_id } }, .test_fixture),
    } }, .test_fixture);

    const case_1 = try f.decrefStmt(tag, tag_pair, try f.assignI64(result, try f.ret(result)));
    const entry_switch = try f.store.addCFStmt(.{ .switch_stmt = .{
        .cond = disc,
        .branches = try f.store.addCFSwitchBranches(&[_]LIR.CFSwitchBranch{.{ .value = 1, .body = case_1 }}),
        .default_branch = join_stmt,
    } }, .test_fixture);
    const entry_read = try f.store.addCFStmt(.{ .assign_ref = .{
        .target = disc,
        .op = .discriminant(tag),
        .next = entry_switch,
    } }, .test_fixture);
    _ = try f.addProc(&.{tag}, entry_read, .i64);
    errdefer std.debug.print("{s}\n", .{f.diag.message()});
    try f.certify();
}

test "certify reused discriminant drops association when overwritten on another jump" {
    for ([_]bool{ false, true }) |overwrite_first| {
        var f = try CertifyTest.init(testing.allocator);
        defer f.deinit();
        const tag_pair = try f.layouts.putTagUnion(&[_]layout_mod.Idx{ f.pair_str, f.pair_str });
        const tag = try f.local(tag_pair);
        const payload = try f.local(f.pair_str);
        const flag = try f.local(.bool);
        const disc = try f.local(.u8);
        const result = try f.local(.i64);
        const join_id = f.freshJoinPointId();

        const release_default = try f.decrefStmt(tag, tag_pair, try f.assignI64(result, try f.ret(result)));
        const read_v1 = try tagPayloadStructReadStmt(&f, payload, tag, 1, try f.decrefStmt(tag, tag_pair, try f.assignI64(result, try f.ret(result))));
        const join_body = try f.store.addCFStmt(.{ .switch_stmt = .{
            .cond = disc,
            .branches = try f.store.addCFSwitchBranches(&[_]LIR.CFSwitchBranch{.{ .value = 1, .body = read_v1 }}),
            .default_branch = release_default,
        } }, .test_fixture);

        const keep_jump = try f.store.addCFStmt(.{ .jump = .{ .target = join_id } }, .test_fixture);
        const overwrite_jump = try f.store.addCFStmt(.{ .assign_literal = .{
            .target = disc,
            .value = .{ .i64_literal = .{ .value = 1, .layout_idx = .u8 } },
            .next = try f.store.addCFStmt(.{ .jump = .{ .target = join_id } }, .test_fixture),
        } }, .test_fixture);
        // `runSegment` queues branches in order and pops from the end, so
        // `default_branch` runs first and `branch(1)` arrives second.
        const choose = try f.store.addCFStmt(.{ .switch_stmt = .{
            .cond = flag,
            .branches = try f.store.addCFSwitchBranches(&[_]LIR.CFSwitchBranch{.{
                .value = 1,
                .body = if (overwrite_first) keep_jump else overwrite_jump,
            }}),
            .default_branch = if (overwrite_first) overwrite_jump else keep_jump,
        } }, .test_fixture);
        const join_stmt = try f.store.addCFStmt(.{ .join = .{
            .id = join_id,
            .params = .empty(),
            .body = join_body,
            .remainder = choose,
        } }, .test_fixture);

        const case_1 = try f.decrefStmt(tag, tag_pair, try f.assignI64(result, try f.ret(result)));
        const entry_switch = try f.store.addCFStmt(.{ .switch_stmt = .{
            .cond = disc,
            .branches = try f.store.addCFSwitchBranches(&[_]LIR.CFSwitchBranch{.{ .value = 1, .body = case_1 }}),
            .default_branch = join_stmt,
        } }, .test_fixture);
        const entry_read = try f.store.addCFStmt(.{ .assign_ref = .{
            .target = disc,
            .op = .discriminant(tag),
            .next = entry_switch,
        } }, .test_fixture);
        _ = try f.addProc(&.{ tag, flag }, entry_read, .i64);
        try testing.expectError(error.Certification, f.certify());
        try testing.expect(std.mem.find(u8, f.diag.message(), "payload read of discriminant 1 on a value proven to hold discriminant 0") != null);
    }
}

test "certify reused discriminant tracks container across alias partition refinement" {
    for ([_]bool{ false, true }) |split_invalid_variant| {
        var f = try CertifyTest.init(testing.allocator);
        defer f.deinit();
        const tag_pair = try f.layouts.putTagUnion(&[_]layout_mod.Idx{ f.pair_str, f.pair_str });
        const p1 = try f.local(f.pair_str);
        const p2 = try f.local(f.pair_str);
        const flag = try f.local(.bool);
        const tag = try f.local(tag_pair);
        const alias = try f.local(tag_pair);
        const payload = try f.local(f.pair_str);
        const disc = try f.local(.u8);
        const result = try f.local(.i64);
        const join_id = f.freshJoinPointId();

        const release_both = try f.decrefStmt(tag, tag_pair, try f.decrefStmt(alias, tag_pair, try f.assignI64(result, try f.ret(result))));
        const read_v1 = try tagPayloadStructReadStmt(&f, payload, if (split_invalid_variant) tag else alias, 1, release_both);
        const join_body = try f.store.addCFStmt(.{ .switch_stmt = .{
            .cond = disc,
            .branches = try f.store.addCFSwitchBranches(&[_]LIR.CFSwitchBranch{.{ .value = 1, .body = read_v1 }}),
            .default_branch = release_both,
        } }, .test_fixture);

        // Arm A: `tag` and `alias` share one variant-0 value (`disc` reads `alias`).
        const jump_aliased = try f.store.addCFStmt(.{ .jump = .{ .target = join_id } }, .test_fixture);
        const read_aliased = try f.store.addCFStmt(.{ .assign_ref = .{ .target = disc, .op = .discriminant(alias), .next = jump_aliased } }, .test_fixture);
        const retain_aliased = try f.increfStmt(alias, tag_pair, read_aliased);
        const copy_alias = try f.store.addCFStmt(.{ .assign_ref = .{ .target = alias, .op = .local(tag), .next = retain_aliased } }, .test_fixture);
        const arm_aliased = try f.store.addCFStmt(.{ .assign_tag = .{
            .target = tag,
            .variant_index = 0,
            .discriminant = 0,
            .payload = p1,
            .next = try f.decrefStmt(p2, f.pair_str, copy_alias),
        } }, .test_fixture);

        // Arm B: `tag` and `alias` are distinct values (`disc` reads `alias` only).
        // When `split_invalid_variant` is true, `tag` stays variant 0 while `alias`
        // is variant 1, so `disc` must move from `tag`'s old class to `alias` and
        // `switch disc` must NOT prune `case 1:` on `tag`'s variant-0 proof.
        const jump_split = try f.store.addCFStmt(.{ .jump = .{ .target = join_id } }, .test_fixture);
        const read_split = try f.store.addCFStmt(.{ .assign_ref = .{ .target = disc, .op = .discriminant(alias), .next = jump_split } }, .test_fixture);
        const arm_split = if (split_invalid_variant) blk: {
            const set_tag = try f.store.addCFStmt(.{ .assign_tag = .{
                .target = tag,
                .variant_index = 0,
                .discriminant = 0,
                .payload = p1,
                .next = read_split,
            } }, .test_fixture);
            break :blk try f.store.addCFStmt(.{ .assign_tag = .{
                .target = alias,
                .variant_index = 1,
                .discriminant = 1,
                .payload = p2,
                .next = set_tag,
            } }, .test_fixture);
        } else blk: {
            const set_tag = try f.store.addCFStmt(.{ .assign_tag = .{
                .target = tag,
                .variant_index = 1,
                .discriminant = 1,
                .payload = p1,
                .next = read_split,
            } }, .test_fixture);
            break :blk try f.store.addCFStmt(.{ .assign_tag = .{
                .target = alias,
                .variant_index = 0,
                .discriminant = 0,
                .payload = p2,
                .next = set_tag,
            } }, .test_fixture);
        };

        // `switch` pops `branch(1)` last -> `arm_aliased` enters first, then
        // `arm_split` refines the partition `{tag, alias}` into `{tag}, {alias}`.
        const choose = try f.store.addCFStmt(.{ .switch_stmt = .{
            .cond = flag,
            .branches = try f.store.addCFSwitchBranches(&[_]LIR.CFSwitchBranch{.{ .value = 1, .body = arm_split }}),
            .default_branch = arm_aliased,
        } }, .test_fixture);
        const join_stmt = try f.store.addCFStmt(.{ .join = .{
            .id = join_id,
            .params = .empty(),
            .body = join_body,
            .remainder = choose,
        } }, .test_fixture);
        _ = try f.addProc(&.{ p1, p2, flag }, join_stmt, .i64);
        if (split_invalid_variant) {
            try testing.expectError(error.Certification, f.certify());
            try testing.expect(std.mem.find(u8, f.diag.message(), "payload read of discriminant 1 on a value proven to hold discriminant 0") != null);
        } else {
            try f.certify();
        }
    }
}

test "certify reused discriminant across nested join frame exit" {
    for ([_]bool{ false, true }) |inner_overwrites_disc| {
        var f = try CertifyTest.init(testing.allocator);
        defer f.deinit();
        const tag_pair = try f.layouts.putTagUnion(&[_]layout_mod.Idx{ f.pair_str, f.pair_str });
        const tag = try f.local(tag_pair);
        const payload = try f.local(f.pair_str);
        const disc = try f.local(.u8);
        const result = try f.local(.i64);
        const outer_join = f.freshJoinPointId();
        const inner_join = f.freshJoinPointId();

        const release_default = try f.decrefStmt(tag, tag_pair, try f.assignI64(result, try f.ret(result)));
        const read_v1 = try tagPayloadStructReadStmt(&f, payload, tag, 1, try f.decrefStmt(tag, tag_pair, try f.assignI64(result, try f.ret(result))));
        const outer_body = try f.store.addCFStmt(.{ .switch_stmt = .{
            .cond = disc,
            .branches = try f.store.addCFSwitchBranches(&[_]LIR.CFSwitchBranch{.{ .value = 1, .body = read_v1 }}),
            .default_branch = release_default,
        } }, .test_fixture);

        const jump_outer = try f.store.addCFStmt(.{ .jump = .{ .target = outer_join } }, .test_fixture);
        const inner_body = if (inner_overwrites_disc)
            try f.store.addCFStmt(.{ .assign_literal = .{
                .target = disc,
                .value = .{ .i64_literal = .{ .value = 1, .layout_idx = .u8 } },
                .next = jump_outer,
            } }, .test_fixture)
        else
            jump_outer;

        const inner_stmt = try f.store.addCFStmt(.{ .join = .{
            .id = inner_join,
            .params = .empty(),
            .body = inner_body,
            .remainder = try f.store.addCFStmt(.{ .jump = .{ .target = inner_join } }, .test_fixture),
        } }, .test_fixture);
        const outer_stmt = try f.store.addCFStmt(.{ .join = .{
            .id = outer_join,
            .params = .empty(),
            .body = outer_body,
            .remainder = inner_stmt,
        } }, .test_fixture);

        const case_1 = try f.decrefStmt(tag, tag_pair, try f.assignI64(result, try f.ret(result)));
        const entry_switch = try f.store.addCFStmt(.{ .switch_stmt = .{
            .cond = disc,
            .branches = try f.store.addCFSwitchBranches(&[_]LIR.CFSwitchBranch{.{ .value = 1, .body = case_1 }}),
            .default_branch = outer_stmt,
        } }, .test_fixture);
        const entry_read = try f.store.addCFStmt(.{ .assign_ref = .{
            .target = disc,
            .op = .discriminant(tag),
            .next = entry_switch,
        } }, .test_fixture);
        _ = try f.addProc(&.{tag}, entry_read, .i64);
        if (inner_overwrites_disc) {
            try testing.expectError(error.Certification, f.certify());
            try testing.expect(std.mem.find(u8, f.diag.message(), "payload read of discriminant 1 on a value proven to hold discriminant 0") != null);
        } else {
            try f.certify();
        }
    }
}

test "certify a discriminant equality prunes only the infeasible Boolean arm" {
    for ([_]u32{ 0, 1 }) |discriminant| {
        var f = try CertifyTest.init(testing.allocator);
        defer f.deinit();
        const layout = try f.layouts.putTagUnion(&.{ .str, .str });
        const tag = try f.local(layout);
        const payload = try f.local(.str);
        const disc = try f.local(.u8);
        const zero = try f.local(.u8);
        const eq = try f.local(.bool);
        const result = try f.local(.i64);
        const leak = try f.assignI64(result, try f.ret(result));
        const choose = try f.store.addCFStmt(.{ .switch_stmt = .{
            .cond = eq,
            .branches = try f.store.addCFSwitchBranches(&.{.{ .value = 1, .body = leak }}),
            .default_branch = try f.decrefStmt(tag, layout, leak),
        } }, .test_fixture);
        const compare = try f.store.addCFStmt(.{ .assign_low_level = .{
            .target = eq,
            .op = .num_is_eq,
            .rc_effect = try f.store.addRcEffect(LIR.LowLevel.num_is_eq.rcEffect()),
            .args = try f.store.addLocalSpan(&.{ disc, zero }),
            .next = choose,
        } }, .test_fixture);
        const constant = try f.store.addCFStmt(.{ .assign_literal = .{
            .target = zero,
            .value = .{ .i64_literal = .{ .value = 0, .layout_idx = .u8 } },
            .next = compare,
        } }, .test_fixture);
        const read = try f.store.addCFStmt(.{ .assign_ref = .{ .target = disc, .op = .discriminant(tag), .next = constant } }, .test_fixture);
        const body = try f.store.addCFStmt(.{ .assign_tag = .{
            .target = tag,
            .variant_index = discriminant,
            .discriminant = discriminant,
            .payload = payload,
            .next = read,
        } }, .test_fixture);
        _ = try f.addProc(&.{payload}, body, .i64);
        if (discriminant == 0) try testing.expectError(error.Certification, f.certify()) else try f.certify();
    }
}

test "issue 13720 certify a discriminant equality inside a branch arm sees a literal defined before the branch" {
    for ([_]u32{ 0, 1 }) |discriminant| {
        var f = try CertifyTest.init(testing.allocator);
        defer f.deinit();
        const layout = try f.layouts.putTagUnion(&.{ .str, .str });
        const tag = try f.local(layout);
        const payload = try f.local(.str);
        const flag = try f.local(.bool);
        const disc = try f.local(.u8);
        const zero = try f.local(.u8);
        const eq = try f.local(.bool);
        const result = try f.local(.i64);
        // The arm for a true comparison leaks `tag`, so certification
        // succeeds only when the comparison prunes that arm.
        const leak = try f.assignI64(result, try f.ret(result));
        const choose = try f.store.addCFStmt(.{ .switch_stmt = .{
            .cond = eq,
            .branches = try f.store.addCFSwitchBranches(&.{.{ .value = 1, .body = leak }}),
            .default_branch = try f.decrefStmt(tag, layout, try f.assignI64(result, try f.ret(result))),
        } }, .test_fixture);
        const compare = try f.store.addCFStmt(.{ .assign_low_level = .{
            .target = eq,
            .op = .num_is_eq,
            .rc_effect = try f.store.addRcEffect(LIR.LowLevel.num_is_eq.rcEffect()),
            .args = try f.store.addLocalSpan(&.{ disc, zero }),
            .next = choose,
        } }, .test_fixture);
        const read = try f.store.addCFStmt(.{ .assign_ref = .{ .target = disc, .op = .discriminant(tag), .next = compare } }, .test_fixture);
        const branch = try f.store.addCFStmt(.{ .switch_stmt = .{
            .cond = flag,
            .branches = try f.store.addCFSwitchBranches(&.{.{ .value = 1, .body = read }}),
            .default_branch = try f.decrefStmt(tag, layout, try f.assignI64(result, try f.ret(result))),
        } }, .test_fixture);
        const constant = try f.store.addCFStmt(.{ .assign_literal = .{
            .target = zero,
            .value = .{ .i64_literal = .{ .value = 0, .layout_idx = .u8 } },
            .next = branch,
        } }, .test_fixture);
        const body = try f.store.addCFStmt(.{ .assign_tag = .{
            .target = tag,
            .variant_index = discriminant,
            .discriminant = discriminant,
            .payload = payload,
            .next = constant,
        } }, .test_fixture);
        _ = try f.addProc(&.{ payload, flag }, body, .i64);
        if (discriminant == 0) try testing.expectError(error.Certification, f.certify()) else try f.certify();
    }
}

test "certify a discriminant equality in a join sees a literal defined before the join" {
    // Value numbering leaves one literal for comparisons anywhere in the
    // procedure, including in a join's body and remainder, which the walk
    // reaches as their own roots rather than as arms of the literal's path.
    // A literal that is its local's only definition holds there too.
    for ([_]bool{ false, true }) |in_body| {
        for ([_]u32{ 0, 1 }) |discriminant| {
            var f = try CertifyTest.init(testing.allocator);
            defer f.deinit();
            const layout = try f.layouts.putTagUnion(&.{ .str, .str });
            const tag = try f.local(layout);
            const payload = try f.local(.str);
            const disc = try f.local(.u8);
            const zero = try f.local(.u8);
            const eq = try f.local(.bool);
            const result = try f.local(.i64);
            const join_id = f.freshJoinPointId();
            // The arm for a true comparison leaks `tag`, so certification
            // succeeds only when the comparison prunes that arm.
            const leak = try f.assignI64(result, try f.ret(result));
            const choose = try f.store.addCFStmt(.{ .switch_stmt = .{
                .cond = eq,
                .branches = try f.store.addCFSwitchBranches(&.{.{ .value = 1, .body = leak }}),
                .default_branch = try f.decrefStmt(tag, layout, try f.assignI64(result, try f.ret(result))),
            } }, .test_fixture);
            const compare = try f.store.addCFStmt(.{ .assign_low_level = .{
                .target = eq,
                .op = .num_is_eq,
                .rc_effect = try f.store.addRcEffect(LIR.LowLevel.num_is_eq.rcEffect()),
                .args = try f.store.addLocalSpan(&.{ disc, zero }),
                .next = choose,
            } }, .test_fixture);
            const read = try f.store.addCFStmt(.{ .assign_ref = .{ .target = disc, .op = .discriminant(tag), .next = compare } }, .test_fixture);
            const jump = try f.store.addCFStmt(.{ .jump = .{ .target = join_id } }, .test_fixture);
            const join_stmt = try f.store.addCFStmt(.{ .join = .{
                .id = join_id,
                .params = LIR.LocalSpan.empty(),
                .body = if (in_body) read else try f.decrefStmt(tag, layout, try f.assignI64(result, try f.ret(result))),
                .remainder = if (in_body) jump else read,
            } }, .test_fixture);
            const constant = try f.store.addCFStmt(.{ .assign_literal = .{
                .target = zero,
                .value = .{ .i64_literal = .{ .value = 0, .layout_idx = .u8 } },
                .next = join_stmt,
            } }, .test_fixture);
            const body = try f.store.addCFStmt(.{ .assign_tag = .{
                .target = tag,
                .variant_index = discriminant,
                .discriminant = discriminant,
                .payload = payload,
                .next = constant,
            } }, .test_fixture);
            _ = try f.addProc(&.{payload}, body, .i64);
            if (discriminant == 0) try testing.expectError(error.Certification, f.certify()) else try f.certify();
        }
    }
}

test "certify dynamic product scalar reads preserve representation but not released payloads" {
    for ([_]LIR.DynStorage{ .param, .view }) |storage| {
        for ([_]bool{ false, true }) |read_rc| {
            var f = try CertifyTest.init(testing.allocator);
            defer f.deinit();
            const dynamic = try f.layouts.dynamicLayout();
            const desc = try f.local(.opaque_ptr);
            const record = try f.store.addLocal(.{
                .layout_idx = dynamic,
                .dyn = .{ .desc = desc, .storage = storage },
                .product = try f.store.addStmtRow(LIR.ProductShape, .{
                    .layouts = try f.store.addU32Span(&.{ @backingInt(layout_mod.Idx.str), @backingInt(layout_mod.Idx.i64) }),
                    .slots = try f.store.addU32Span(&.{ 0, 1, 2 }),
                    .descriptors = try f.store.addLocalSpan(&.{ desc, desc }),
                }),
            });
            const field = try f.local(.str);
            const result_layout: layout_mod.Idx = if (read_rc) .str else .i64;
            const result = try f.local(result_layout);
            const ret = try f.ret(result);
            const read = try fieldReadStmt(&f, result, record, if (read_rc) 0 else 1, ret);
            const join_id = f.freshJoinPointId();
            const jump = try f.store.addCFStmt(.{ .jump = .{ .target = join_id } }, .test_fixture);
            const release = try f.decrefStmt(field, .str, jump);
            const take = try fieldReadStmt(&f, field, record, 0, release);
            const body = try f.store.addCFStmt(.{ .join = .{
                .id = join_id,
                .params = .empty(),
                .body = read,
                .remainder = take,
            } }, .test_fixture);
            _ = try f.addProc(&.{ desc, record }, body, result_layout);
            if (storage == .param and !read_rc) {
                try f.certify();
            } else {
                try testing.expectError(error.Certification, f.certify());
                try testing.expect(std.mem.find(u8, f.diag.message(), "dead refcounted local") != null);
            }
        }
    }
}

/// Reads the only refcounted slot of an owned dynamic parameter (a record's
/// field, or a tag union's only payload) and releases the value read.
fn certifySlotRelease(comptime slot: enum { field, payload }, boxable: bool, extra: LIR.RefExtra) CertifyError!void {
    var f = try CertifyTest.init(testing.allocator);
    defer f.deinit();
    const dynamic = try f.layouts.dynamicLayout();
    const desc = try f.local(.opaque_ptr);
    const container = try f.store.addLocal(.{
        .layout_idx = dynamic,
        .dyn = .{ .desc = desc, .storage = .param },
        .product = if (slot == .payload) .none else try f.store.addStmtRow(LIR.ProductShape, .{
            .layouts = try f.store.addU32Span(&.{@backingInt(dynamic)}),
            .slots = try f.store.addU32Span(&.{ 0, 1 }),
            .descriptors = try f.store.addLocalSpan(&.{desc}),
            .boxable = try f.store.addU32Span(&.{@intFromBool(boxable)}),
        }),
    });
    const value = try f.store.addLocal(.{ .layout_idx = dynamic, .dyn = .{ .desc = desc, .storage = .frame } });
    const result = try f.local(.i64);
    var read_extra = extra;
    read_extra.payload_boxable = slot == .payload and boxable;
    const release = try f.decrefStmt(value, dynamic, try f.assignI64(result, try f.ret(result)));
    const read = try f.store.addCFStmt(.{ .assign_ref = .{
        .target = value,
        .op = if (slot == .field) .field(container, 0) else .tagPayloadStruct(container, 1, 1),
        .extra = try f.store.addOptionalStmtRow(LIR.RefExtra, read_extra),
        .next = release,
    } }, .test_fixture);
    _ = try f.addProc(&.{ desc, container }, read, .i64);
    f.certify() catch |err| switch (err) {
        error.OutOfMemory => return err,
        error.Certification => {
            if (!boxable) std.debug.print("certification failed: {s}\n", .{f.diag.message()});
            return err;
        },
    };
}

test "certify moves a boxable slot's unit only through the read that releases its recursion box" {
    inline for (.{ .field, .payload }) |slot| {
        try certifySlotRelease(slot, false, .{});
        try certifySlotRelease(slot, true, .{ .take_kind = .take, .releases_recursion_box = true });
        try testing.expectError(error.Certification, certifySlotRelease(slot, true, .{}));
        try testing.expectError(error.Certification, certifySlotRelease(slot, true, .{ .take_kind = .take }));
        try testing.expectError(error.Certification, certifySlotRelease(slot, true, .{ .take_kind = .supply }));
    }
}

/// Certifies `retain record.0 in its slot; release record; release record.f in
/// its slot` for each `f` of `released`, over a dynamic record of two fields
/// whose slots can be recursion boxes.
fn certifySlotRetain(released: []const u32) CertifyError!void {
    var f = try CertifyTest.init(testing.allocator);
    defer f.deinit();
    const dynamic = try f.layouts.dynamicLayout();
    const desc = try f.local(.opaque_ptr);
    const record = try f.store.addLocal(.{
        .layout_idx = dynamic,
        .dyn = .{ .desc = desc, .storage = .param },
        .product = try f.store.addStmtRow(LIR.ProductShape, .{
            .layouts = try f.store.addU32Span(&.{ @backingInt(dynamic), @backingInt(dynamic) }),
            .slots = try f.store.addU32Span(&.{ 0, 1, 2 }),
            .descriptors = try f.store.addLocalSpan(&.{ desc, desc }),
            .boxable = try f.store.addU32Span(&.{ 1, 1 }),
        }),
    });
    const result = try f.local(.i64);
    var body = try f.assignI64(result, try f.ret(result));
    for (released) |field| {
        body = try f.store.addDynStmt(null, .{ .count_field = .{ .base = record, .field = field, .change = .release } }, body, .test_fixture);
    }
    body = try f.decrefStmt(record, dynamic, body);
    body = try f.store.addDynStmt(null, .{ .count_field = .{ .base = record, .field = 0, .change = .retain } }, body, .test_fixture);
    _ = try f.addProc(&.{ desc, record }, body, .i64);
    f.certify() catch |err| switch (err) {
        error.OutOfMemory => return err,
        error.Certification => {
            if (std.mem.eql(u32, released, &.{0})) std.debug.print("certification failed: {s}\n", .{f.diag.message()});
            return err;
        },
    };
}

test "certify a field retained in its slot is one more unit of that field" {
    try certifySlotRetain(&.{0});
    try testing.expectError(error.Certification, certifySlotRetain(&.{}));
    try testing.expectError(error.Certification, certifySlotRetain(&.{1}));
    try testing.expectError(error.Certification, certifySlotRetain(&.{ 0, 0 }));
}

test "certify dynamic erased call retains the explicit ownership source across a join" {
    var f = try CertifyTest.init(testing.allocator);
    defer f.deinit();
    const callable = try f.layouts.insertErasedCallable();
    const owner = try f.local(callable);
    const alias = try f.local(callable);
    const result = try f.local(callable);
    const ret = try f.ret(result);
    const call = try f.store.addCFStmt(.{ .dyn = .{
        .target = result,
        .data = try f.store.addStmtRow(LIR.DynOp, .{ .call_erased = .{
            .closure = alias,
            .args = null,
            .reuse_closure = true,
            .reuse_source = .some(owner),
        } }),
        .next = ret,
    } }, .test_fixture);
    const join_id = f.freshJoinPointId();
    const jump = try f.store.addCFStmt(.{ .jump = .{ .target = join_id } }, .test_fixture);
    const join = try f.store.addCFStmt(.{ .join = .{
        .id = join_id,
        .params = .empty(),
        .body = call,
        .remainder = jump,
    } }, .test_fixture);
    const body = try f.store.addCFStmt(.{ .assign_ref = .{
        .target = alias,
        .op = .local(owner),
        .next = join,
    } }, .test_fixture);
    _ = try f.addProc(&.{owner}, body, callable);
    try f.certify();
}

test "certify rejects a refcounted read out of a value holding a demand hole" {
    var f = try CertifyTest.init(testing.allocator);
    defer f.deinit();

    const hole = try f.layouts.insertLayout(layout_mod.Layout.hole());
    const shaped = try f.layouts.putStructFields(&.{
        .{ .index = 0, .layout = try f.layouts.insertList(hole) },
        .{ .index = 1, .layout = .str },
    });
    const param = try f.local(shaped);
    const name = try f.local(.str);
    const count = try f.local(.i64);
    const one = try f.assignI64(count, try f.ret(count));
    _ = try f.addProc(&.{param}, try fieldReadStmt(&f, name, param, 1, one), .i64);

    const sigs = [_]arc_sig.RcSig{.{ .borrowed_params = 1 }};
    try testing.expectError(error.Certification, f.certifyWith(.{ .sigs = &sigs }));
    try testing.expect(std.mem.find(u8, f.diag.message(), "which holds a demand hole") != null);
}

/// Certifies `caller() { pair = {a, b}; x = take pair.0; release x;
/// n = helper(pair); y = take pair.1; release y; n }`, where `helper`
/// borrows the pair and reads field `helper_reads`, under a signature
/// table that gives `helper` the read-slot row `row_slots`, if any.
fn certifyBorrowedCallAfterTake(f: *CertifyTest, helper_reads: u32, row_slots: ?u64) CertifyError!void {
    const param = try f.local(f.pair_str);
    const read = try f.local(.str);
    const read_count = try f.local(.i64);
    const helper_ret = try f.ret(read_count);
    const helper_one = try f.assignI64(read_count, helper_ret);
    const helper_body = try fieldReadStmt(f, read, param, helper_reads, helper_one);
    const helper = try f.addProc(&.{param}, helper_body, .i64);

    const a = try f.local(.str);
    const b = try f.local(.str);
    const pair = try f.local(f.pair_str);
    const x = try f.local(.str);
    const y = try f.local(.str);
    const count = try f.local(.i64);
    const ret = try f.ret(count);
    const release_y = try f.decrefStmt(y, .str, ret);
    const take_y = try takeFieldStmt(f, y, pair, 1, release_y);
    const call = try f.store.addCFStmt(.{ .assign_call = .{
        .target = count,
        .proc = helper,
        .args = try f.store.addLocalSpan(&.{pair}),
        .next = take_y,
    } }, .test_fixture);
    const release_x = try f.decrefStmt(x, .str, call);
    const take_x = try takeFieldStmt(f, x, pair, 0, release_x);
    const make_pair = try f.store.addCFStmt(.{ .assign_struct = .{
        .target = pair,
        .fields = try f.store.addLocalSpan(&.{ a, b }),
        .next = take_x,
    } }, .test_fixture);
    const assign_b = try f.assignStr(b, make_pair);
    const body = try f.assignStr(a, assign_b);
    _ = try f.addProc(&.{}, body, .i64);

    var sigs: [2]arc_sig.RcSig = .{ .{}, .{} };
    sigs[@backingInt(helper)] = .{ .borrowed_params = 1 };
    const rows = [_]arc_sig.ParamReadSlots{.{ .position = 0, .slots = row_slots orelse 0 }};
    var spans: [2]arc_sig.ReadSlotSpan = .{ .empty, .empty };
    if (row_slots != null) spans[@backingInt(helper)] = .{ .start = 0, .len = 1 };
    return certifyStore(f.allocator, &f.store, &f.layouts, .{
        .sigs = &sigs,
        .read_slots = &rows,
        .read_slot_spans = &spans,
    }, &.{}, &f.diag);
}

test "certify accepts a borrowed call after a take of a field its callee never reads" {
    var f = try CertifyTest.init(testing.allocator);
    defer f.deinit();
    try certifyBorrowedCallAfterTake(&f, 1, 0b10);
}

test "certify flags a borrowed call after a take of a field its callee's row names" {
    var f = try CertifyTest.init(testing.allocator);
    defer f.deinit();
    try testing.expectError(error.Certification, certifyBorrowedCallAfterTake(&f, 0, 0b01));
    try testing.expect(std.mem.find(u8, f.diag.message(), "may read slot 0") != null);
}

test "certify flags a borrowed call after a take when the callee has no read-slot row" {
    var f = try CertifyTest.init(testing.allocator);
    defer f.deinit();
    try testing.expectError(error.Certification, certifyBorrowedCallAfterTake(&f, 1, null));
    try testing.expect(std.mem.find(u8, f.diag.message(), "may read slot 0") != null);
}

/// Certifies `caller() { pair = {a, b}; x = take pair.0; release x;
/// n = helper(pair); y = take pair.1; release y; n }`, where `helper` borrows
/// a dynamic record whose row names one field and reads its field
/// `helper_reads`, under a row naming that field's slot. The call records
/// that the parameter holds the pair's slots in `param_slots`, if anything.
fn certifyOpenRecordCallAfterTake(f: *CertifyTest, helper_reads: u32, param_slots: ?[2]u32) CertifyError!void {
    const dynamic = try f.layouts.dynamicLayout();
    const desc = try f.local(.opaque_ptr);
    const position = try f.local(.u32);
    const param = try f.store.addLocal(.{
        .layout_idx = dynamic,
        .dyn = .{ .desc = desc, .storage = .param },
        .product = try f.store.addStmtRow(LIR.ProductShape, .{
            .layouts = try f.store.addU32Span(&.{ @backingInt(layout_mod.Idx.str), @backingInt(dynamic) }),
            .slots = try f.store.addU32Span(&.{ 0, 1, 2 }),
            .descriptors = try f.store.addLocalSpan(&.{ desc, desc }),
            .positions = try f.store.addLocalSpan(&.{ position, desc }),
        }),
    });
    const read = if (helper_reads == 0) try f.local(.str) else try f.store.addLocal(.{ .layout_idx = dynamic, .dyn = .{ .desc = desc, .storage = .view } });
    const read_count = try f.local(.i64);
    const helper_one = try f.assignI64(read_count, try f.ret(read_count));
    const helper_body = try fieldReadStmt(f, read, param, helper_reads, helper_one);
    const helper = try f.addProc(&.{ param, desc, position }, helper_body, .i64);

    const a = try f.local(.str);
    const b = try f.local(.str);
    const pair = try f.local(f.pair_str);
    const x = try f.local(.str);
    const y = try f.local(.str);
    const table = try f.local(.opaque_ptr);
    const index = try f.local(.u32);
    const count = try f.local(.i64);
    const release_y = try f.decrefStmt(y, .str, try f.ret(count));
    const take_y = try takeFieldStmt(f, y, pair, 1, release_y);
    const call = try f.store.addCFStmt(.{ .assign_call = .{
        .target = count,
        .proc = helper,
        .args = try f.store.addLocalSpan(&.{ pair, table, index }),
        .extra = try f.store.addOptionalStmtRow(LIR.CallExtra, .{
            .param_slots = if (param_slots) |slots| try f.store.addU32Span(&.{ 0, 2, slots[0], slots[1] }) else .empty(),
        }),
        .next = take_y,
    } }, .test_fixture);
    const release_x = try f.decrefStmt(x, .str, call);
    const take_x = try takeFieldStmt(f, x, pair, 0, release_x);
    const make_pair = try f.store.addCFStmt(.{ .assign_struct = .{
        .target = pair,
        .fields = try f.store.addLocalSpan(&.{ a, b }),
        .next = take_x,
    } }, .test_fixture);
    const body = try f.assignStr(a, try f.assignStr(b, make_pair));
    _ = try f.addProc(&.{ table, index }, body, .i64);

    var sigs: [2]arc_sig.RcSig = .{ .{}, .{} };
    sigs[@backingInt(helper)] = .{ .borrowed_params = 1 };
    const rows = [_]arc_sig.ParamReadSlots{.{ .position = 0, .slots = @as(u64, 1) << @intCast(helper_reads) }};
    var spans: [2]arc_sig.ReadSlotSpan = .{ .empty, .empty };
    spans[@backingInt(helper)] = .{ .start = 0, .len = 1 };
    return certifyStore(f.allocator, &f.store, &f.layouts, .{
        .sigs = &sigs,
        .read_slots = &rows,
        .read_slot_spans = &spans,
    }, &.{}, &f.diag);
}

test "certify reads an open record parameter's row through the slots its call records" {
    // The helper reads only its named field, which holds the pair's second.
    {
        var f = try CertifyTest.init(testing.allocator);
        defer f.deinit();
        try certifyOpenRecordCallAfterTake(&f, 0, .{ 1, 0 });
    }
    // Its named field holds the taken one.
    {
        var f = try CertifyTest.init(testing.allocator);
        defer f.deinit();
        try testing.expectError(error.Certification, certifyOpenRecordCallAfterTake(&f, 0, .{ 0, 1 }));
        try testing.expect(std.mem.find(u8, f.diag.message(), "may read slot 0") != null);
    }
    // It reads its rest, which holds the taken field.
    {
        var f = try CertifyTest.init(testing.allocator);
        defer f.deinit();
        try testing.expectError(error.Certification, certifyOpenRecordCallAfterTake(&f, 1, .{ 1, 0 }));
        try testing.expect(std.mem.find(u8, f.diag.message(), "may read slot 0") != null);
    }
    // A call must record where the slots of an argument lie in a parameter
    // its callee reads part of.
    {
        var f = try CertifyTest.init(testing.allocator);
        defer f.deinit();
        try testing.expectError(error.Certification, certifyOpenRecordCallAfterTake(&f, 0, null));
        try testing.expect(std.mem.find(u8, f.diag.message(), "does not say where the slots") != null);
    }
}

/// Certifies `caller() { pair = {a, b}; n = helper(pair); n }`, where `helper`
/// owns the pair under a row naming only slot 1, releases that slot's unit,
/// and with `helper_releases_unread` the other's too. The caller releases the
/// unit of slot 0 where `caller_releases` says.
fn certifyOwnedReadSlotCall(f: *CertifyTest, caller_releases: enum { before_call, after_call, never }, helper_releases_unread: bool) CertifyError!void {
    const param = try f.local(f.pair_str);
    const y = try f.local(.str);
    const read_count = try f.local(.i64);
    const release_read = try f.decrefStmt(y, .str, try f.assignI64(read_count, try f.ret(read_count)));
    var helper_body = try takeFieldStmt(f, y, param, 1, release_read);
    if (helper_releases_unread) {
        const z = try f.local(.str);
        helper_body = try takeFieldStmt(f, z, param, 0, try f.decrefStmt(z, .str, helper_body));
    }
    const helper = try f.addProc(&.{param}, helper_body, .i64);

    const a = try f.local(.str);
    const b = try f.local(.str);
    const pair = try f.local(f.pair_str);
    const x = try f.local(.str);
    const count = try f.local(.i64);
    var after = try f.ret(count);
    if (caller_releases == .after_call) after = try takeFieldStmt(f, x, pair, 0, try f.decrefStmt(x, .str, after));
    var call = try f.store.addCFStmt(.{ .assign_call = .{
        .target = count,
        .proc = helper,
        .args = try f.store.addLocalSpan(&.{pair}),
        .next = after,
    } }, .test_fixture);
    if (caller_releases == .before_call) call = try takeFieldStmt(f, x, pair, 0, try f.decrefStmt(x, .str, call));
    const make_pair = try f.store.addCFStmt(.{ .assign_struct = .{
        .target = pair,
        .fields = try f.store.addLocalSpan(&.{ a, b }),
        .next = call,
    } }, .test_fixture);
    const body = try f.assignStr(a, try f.assignStr(b, make_pair));
    _ = try f.addProc(&.{}, body, .i64);

    const sigs: [2]arc_sig.RcSig = .{ .{}, .{} };
    const rows = [_]arc_sig.ParamReadSlots{.{ .position = 0, .slots = 0b10 }};
    var spans: [2]arc_sig.ReadSlotSpan = .{ .empty, .empty };
    spans[@backingInt(helper)] = .{ .start = 0, .len = 1 };
    return certifyStore(f.allocator, &f.store, &f.layouts, .{
        .sigs = &sigs,
        .read_slots = &rows,
        .read_slot_spans = &spans,
    }, &.{}, &f.diag);
}

test "certify moves only the read slots into an owned position with a read-slot row" {
    {
        var f = try CertifyTest.init(testing.allocator);
        defer f.deinit();
        try certifyOwnedReadSlotCall(&f, .before_call, false);
    }
    {
        var f = try CertifyTest.init(testing.allocator);
        defer f.deinit();
        try certifyOwnedReadSlotCall(&f, .after_call, false);
    }
}

test "certify moves a taken payload's own slots into a call after raising one of them for a later read" {
    // The unit raised for the later read holds only that slot, so the call
    // receives the others from the unit the payload was taken with, which the
    // union still counts.
    var f = try CertifyTest.init(testing.allocator);
    defer f.deinit();
    const triple_str = try f.layouts.putStructFields(&[_]layout_mod.StructField{
        .{ .index = 0, .layout = .str },
        .{ .index = 1, .layout = .str },
        .{ .index = 2, .layout = .str },
    });
    const tag_triple = try f.layouts.putTagUnion(&[_]layout_mod.Idx{
        try f.layouts.ensureZstLayout(),
        triple_str,
    });

    // helper(param) owns slots 1 and 2.
    const param = try f.local(triple_str);
    const y = try f.local(.str);
    const z = try f.local(.str);
    const read_count = try f.local(.i64);
    const release_z = try f.decrefStmt(z, .str, try f.assignI64(read_count, try f.ret(read_count)));
    const release_y = try f.decrefStmt(y, .str, try takeFieldStmt(&f, z, param, 2, release_z));
    const helper = try f.addProc(&.{param}, try takeFieldStmt(&f, y, param, 1, release_y), .i64);

    // caller(tag) takes the payload, raises slot 2, moves slots 1 and 2 into
    // the helper, then releases the raised unit and slot 0.
    const tag = try f.local(tag_triple);
    const payload = try f.local(triple_str);
    const raised = try f.local(.str);
    const kept = try f.local(.str);
    const unread = try f.local(.str);
    const count = try f.local(.i64);
    const release_unread = try takeFieldStmt(&f, unread, payload, 0, try f.decrefStmt(unread, .str, try f.ret(count)));
    const release_kept = try takeFieldStmt(&f, kept, payload, 2, try f.decrefStmt(kept, .str, release_unread));
    const call = try f.store.addCFStmt(.{ .assign_call = .{
        .target = count,
        .proc = helper,
        .args = try f.store.addLocalSpan(&.{payload}),
        .next = release_kept,
    } }, .test_fixture);
    const raise = try supplyFieldStmt(&f, raised, payload, 2, try f.increfStmt(raised, .str, call));
    const take_payload = try f.store.addCFStmt(.{ .assign_ref = .{
        .target = payload,
        .op = .tagPayloadStruct(tag, 1, 1),
        .extra = try f.store.addOptionalStmtRow(LIR.RefExtra, .{ .take_kind = .take }),
        .next = raise,
    } }, .test_fixture);
    _ = try f.addProc(&.{tag}, take_payload, .i64);

    const sigs: [2]arc_sig.RcSig = .{ .{}, .{} };
    const rows = [_]arc_sig.ParamReadSlots{.{ .position = 0, .slots = 0b110 }};
    var spans: [2]arc_sig.ReadSlotSpan = .{ .empty, .empty };
    spans[@backingInt(helper)] = .{ .start = 0, .len = 1 };
    errdefer std.debug.print("{s}\n", .{f.diag.message()});
    try certifyStore(f.allocator, &f.store, &f.layouts, .{
        .sigs = &sigs,
        .read_slots = &rows,
        .read_slot_spans = &spans,
    }, &.{}, &f.diag);
}

test "certify flags a caller that forgets the slots its owning callee never reads" {
    var f = try CertifyTest.init(testing.allocator);
    defer f.deinit();
    try testing.expectError(error.Certification, certifyOwnedReadSlotCall(&f, .never, false));
}

test "certify flags an owned parameter's release of a slot its row says it never reads" {
    var f = try CertifyTest.init(testing.allocator);
    defer f.deinit();
    try testing.expectError(error.Certification, certifyOwnedReadSlotCall(&f, .before_call, true));
}

/// Certifies `caller(whole) { view = whole.0; x = take view.0; release x;
/// helper(view) }`, where `whole` is an owned dynamic record whose one
/// refcounted slot is the `x` in its nested record, and `helper` owns that
/// record's slots and reads none of them. `container` says where the record
/// is: in the frame, or in an allocation some other value holds.
fn certifyInlineViewCall(f: *CertifyTest, container: LIR.DynStorage) CertifyError!void {
    const dynamic = try f.layouts.dynamicLayout();
    const desc = try f.local(.opaque_ptr);
    const shape = try f.store.addStmtRow(LIR.ProductShape, .{
        .layouts = try f.store.addU32Span(&.{ @backingInt(layout_mod.Idx.str), @backingInt(layout_mod.Idx.i64) }),
        .slots = try f.store.addU32Span(&.{ 0, 1, 2 }),
        .descriptors = try f.store.addLocalSpan(&.{ desc, desc }),
    });
    const param = try f.store.addLocal(.{ .layout_idx = dynamic, .dyn = .{ .desc = desc, .storage = .param }, .product = shape });
    const helper_count = try f.local(.i64);
    const helper = try f.addProc(&.{ desc, param }, try fieldReadStmt(f, helper_count, param, 1, try f.ret(helper_count)), .i64);

    const whole = try f.store.addLocal(.{
        .layout_idx = dynamic,
        .dyn = .{ .desc = desc, .storage = container },
        .product = try f.store.addStmtRow(LIR.ProductShape, .{
            .layouts = try f.store.addU32Span(&.{ @backingInt(dynamic), @backingInt(layout_mod.Idx.i64) }),
            .slots = try f.store.addU32Span(&.{ 0, 2, 3 }),
            .descriptors = try f.store.addLocalSpan(&.{ desc, desc }),
        }),
    });
    const view = try f.store.addLocal(.{ .layout_idx = dynamic, .dyn = .{ .desc = desc, .storage = .view }, .product = shape });
    const x = try f.local(.str);
    const count = try f.local(.i64);
    const call = try f.store.addCFStmt(.{ .assign_call = .{
        .target = count,
        .proc = helper,
        .args = try f.store.addLocalSpan(&.{ desc, view }),
        .extra = try f.store.addOptionalStmtRow(LIR.CallExtra, .{ .param_slots = try f.store.addU32Span(&.{ 1, 2, 0, 1 }) }),
        .next = try f.ret(count),
    } }, .test_fixture);
    const take_x = try takeFieldStmt(f, x, view, 0, try f.decrefStmt(x, .str, call));
    _ = try f.addProc(&.{ desc, whole }, try fieldReadStmt(f, view, whole, 0, take_x), .i64);

    const sigs: [2]arc_sig.RcSig = .{ .{}, .{} };
    const rows = [_]arc_sig.ParamReadSlots{.{ .position = 1, .slots = 0 }};
    var spans: [2]arc_sig.ReadSlotSpan = .{ .empty, .empty };
    spans[@backingInt(helper)] = .{ .start = 0, .len = 1 };
    return certifyStore(f.allocator, &f.store, &f.layouts, .{
        .sigs = &sigs,
        .read_slots = &rows,
        .read_slot_spans = &spans,
    }, &.{}, &f.diag);
}

test "certify passes a view of the frame's own bytes once every slot it names has left" {
    var f = try CertifyTest.init(testing.allocator);
    defer f.deinit();
    errdefer std.debug.print("{s}\n", .{f.diag.message()});
    try certifyInlineViewCall(&f, .param);
}

test "certify flags a view into an allocation once every slot it names has left" {
    var f = try CertifyTest.init(testing.allocator);
    defer f.deinit();
    try testing.expectError(error.Certification, certifyInlineViewCall(&f, .view));
    try testing.expect(std.mem.find(u8, f.diag.message(), "dead refcounted local") != null);
}

/// pair = {a, b}; x = pair.0 (take); release x; y = pair.1 (take); release y;
/// helper(pair), whose body reads no field of its borrowed parameter.
fn certifyBorrowedCallAfterEveryTake(f: *CertifyTest, row_slots: ?u64) CertifyError!void {
    const param = try f.local(f.pair_str);
    const read_count = try f.local(.i64);
    const helper_ret = try f.ret(read_count);
    const helper_body = try f.assignI64(read_count, helper_ret);
    const helper = try f.addProc(&.{param}, helper_body, .i64);

    const a = try f.local(.str);
    const b = try f.local(.str);
    const pair = try f.local(f.pair_str);
    const x = try f.local(.str);
    const y = try f.local(.str);
    const count = try f.local(.i64);
    const ret = try f.ret(count);
    const call = try f.store.addCFStmt(.{ .assign_call = .{
        .target = count,
        .proc = helper,
        .args = try f.store.addLocalSpan(&.{pair}),
        .next = ret,
    } }, .test_fixture);
    const release_y = try f.decrefStmt(y, .str, call);
    const take_y = try takeFieldStmt(f, y, pair, 1, release_y);
    const release_x = try f.decrefStmt(x, .str, take_y);
    const take_x = try takeFieldStmt(f, x, pair, 0, release_x);
    const make_pair = try f.store.addCFStmt(.{ .assign_struct = .{
        .target = pair,
        .fields = try f.store.addLocalSpan(&.{ a, b }),
        .next = take_x,
    } }, .test_fixture);
    const assign_b = try f.assignStr(b, make_pair);
    const body = try f.assignStr(a, assign_b);
    _ = try f.addProc(&.{}, body, .i64);

    var sigs: [2]arc_sig.RcSig = .{ .{}, .{} };
    sigs[@backingInt(helper)] = .{ .borrowed_params = 1 };
    const rows = [_]arc_sig.ParamReadSlots{.{ .position = 0, .slots = row_slots orelse 0 }};
    var spans: [2]arc_sig.ReadSlotSpan = .{ .empty, .empty };
    if (row_slots != null) spans[@backingInt(helper)] = .{ .start = 0, .len = 1 };
    return certifyStore(f.allocator, &f.store, &f.layouts, .{
        .sigs = &sigs,
        .read_slots = &rows,
        .read_slot_spans = &spans,
    }, &.{}, &f.diag);
}

test "certify accepts a borrowed call reading no stored slot of a container that gave every one away" {
    var f = try CertifyTest.init(testing.allocator);
    defer f.deinit();
    try certifyBorrowedCallAfterEveryTake(&f, 0);
}

test "certify flags a borrowed call without a read-slot row on a container that gave every stored slot away" {
    var f = try CertifyTest.init(testing.allocator);
    defer f.deinit();
    try testing.expectError(error.Certification, certifyBorrowedCallAfterEveryTake(&f, null));
}

test "certify flags a read-slot row that omits a slot its body reads" {
    var f = try CertifyTest.init(testing.allocator);
    defer f.deinit();
    try testing.expectError(error.Certification, certifyBorrowedCallAfterTake(&f, 0, 0b10));
    try testing.expect(std.mem.find(u8, f.diag.message(), "read-slot row omits") != null);
}

/// Certifies `helper(pair) { r = pair.0; s = r; n = op(s); n }`, which borrows
/// a pair of lists, under a read-slot row naming only slot 1.
fn certifyListFieldUseOutsideRow(f: *CertifyTest, comptime op: LIR.LowLevel) CertifyError!void {
    const list = try f.layouts.insertList(.i64);
    const pair_list = try f.layouts.putStructFields(&[_]layout_mod.StructField{
        .{ .index = 0, .layout = list },
        .{ .index = 1, .layout = list },
    });
    const param = try f.local(pair_list);
    const read = try f.local(list);
    const copy = try f.local(list);
    const index = try f.local(.i64);
    const result = try f.local(.i64);
    const use = try f.store.addCFStmt(.{ .assign_low_level = .{
        .target = result,
        .op = op,
        .rc_effect = try f.store.addRcEffect(op.rcEffect()),
        .args = try f.store.addLocalSpan(if (op == .list_get_unsafe) &.{ copy, index } else &.{copy}),
        .next = try f.ret(result),
    } }, .test_fixture);
    const copy_list = try f.store.addCFStmt(.{ .assign_ref = .{
        .target = copy,
        .op = .local(read),
        .next = use,
    } }, .test_fixture);
    const body = try f.assignI64(index, try fieldReadStmt(f, read, param, 0, copy_list));
    const helper = try f.addProc(&.{param}, body, .i64);

    var sigs: [1]arc_sig.RcSig = .{.{}};
    sigs[@backingInt(helper)] = .{ .borrowed_params = 1 };
    const rows = [_]arc_sig.ParamReadSlots{.{ .position = 0, .slots = 0b10 }};
    const spans = [_]arc_sig.ReadSlotSpan{.{ .start = 0, .len = 1 }};
    return certifyStore(f.allocator, &f.store, &f.layouts, .{
        .sigs = &sigs,
        .read_slots = &rows,
        .read_slot_spans = &spans,
    }, &.{}, &f.diag);
}

test "certify accepts a read-slot row that omits a list field its body only measures" {
    var f = try CertifyTest.init(testing.allocator);
    defer f.deinit();
    try certifyListFieldUseOutsideRow(&f, .list_len);
}

test "certify flags a read-slot row that omits a list field whose elements its body reads" {
    var f = try CertifyTest.init(testing.allocator);
    defer f.deinit();
    try testing.expectError(error.Certification, certifyListFieldUseOutsideRow(&f, .list_get_unsafe));
    try testing.expect(std.mem.find(u8, f.diag.message(), "read-slot row omits") != null);
}
