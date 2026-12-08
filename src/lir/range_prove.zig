//! Elides always-safe checks by proving unsigned value-range facts.
//!
//! Fully checked Roc lowers each safety decision into ordinary LIR: a bounds
//! test is a comparison feeding a switch whose failing arm produces the error
//! value, and integer arithmetic carries an explicit behavior family member
//! that the backends implement directly. When a dominating
//! branch already implies a check cannot fail (a decode loop's margin test
//! `cursor + 16 <= len` implies every eight-byte read at `cursor` is in
//! bounds), the check is pure overhead on every iteration.
//!
//! This pass proves such implications and rewrites only what it proves:
//!
//! - a comparison whose outcome is implied becomes a constant `Bool` tag
//! - a switch on a constant condition becomes its surviving branch
//! - an arithmetic op proved exact becomes `*_proven_cannot_overflow`
//!
//! Anything the prover cannot justify keeps its checks, so the failure mode of
//! a weak proof is missing speedup, never unsoundness.
//!
//! Facts come from three sources. A branch edge asserts its condition: inside
//! the taken arm of `switch` on `a <= b`, that ordering holds. The
//! continuation of a surviving `*_crash_on_overflow` op asserts exactness: control only
//! reaches it when the operation did not wrap, so its result equals the
//! mathematical sum, which is precisely the no-overflow knowledge that plain
//! wrapping ops cannot carry. Bit operations assert constant ranges: masking
//! with a literal bounds the result by that literal.
//!
//! An overflow predicate's true edge asserts what overflowing means (the
//! subtrahend exceeds the minuend, the mathematical sum exceeds the type's
//! highest value), and each other unsigned operation asserts the orderings it
//! always has with its operands (a quotient is at most its dividend, a
//! remainder is below its divisor, `or` is at least either operand).
//!
//! A merge meets a local's bounds over its non-constant edges, keeping each
//! bound every constant edge satisfies by the bound root's own range; an
//! upper bound only a zero edge fails holds whenever the merged value is not
//! zero, and a branch edge that puts the value at or above one asserts it.
//! That is the shape of a saturating subtraction, which bounds a fixed-width
//! read with one comparison.
//!
//! Soundness rests on dominance by construction. Facts and value bindings are
//! collected along single-predecessor statement chains and dropped at every
//! merge (any statement with more than one predecessor, including join bodies
//! entered by multiple jumps). A rewrite therefore only ever happens at a
//! statement dominated by every branch that contributed a fact to its proof.
//! Loop-carried join parameters get fresh unknown values in the loop body, so
//! only facts re-established inside the body (like a margin test re-checked
//! every iteration) apply to them. Facts every entry edge of a loop carries
//! about values the loop never rebinds hold throughout it; an edge is an
//! entry edge when it comes from outside the loop's body, and a jump from a
//! join nested inside that body is a back edge like any other. The pass runs proof rounds to a fixpoint
//! because folding a branch can leave a join body with a single remaining
//! jump, which lets facts flow through it on the next round. What a round
//! persists for later rounds only ever weakens once admitted (see "Persisted
//! state lattice"), so the rounds reach that fixpoint without a cap.
//!
//! A loop rebinds a value only by assigning it something else: a parameter
//! every back edge passes along as it arrived keeps its entry value, and the
//! entry edges' facts about it hold throughout the loop like those about any
//! local the loop leaves alone.
//!
//! Some checks no branch in the procedure implies. A loop that walks a list
//! by an index it stops at a literal, a local, or another list's length
//! tests that index against the list's own length on every pass. When the
//! proof rounds reach their fixpoint with such a comparison undecided, and
//! one length test made where the loop is entered would decide it, the pass
//! makes that test there: the loop's entries go through a guard that runs a
//! copy of the loop when the test holds and the loop itself when it does
//! not (see "Hoisted length tests"). That step removes nothing. It adds a
//! branch, and the rounds that follow prove the copy's checks from that
//! branch's edge exactly as they prove any other, so the failure mode of a
//! guard that proves nothing is a copy with its checks intact, never
//! unsoundness. Checked unsigned arithmetic on a loop's cycle asks the same
//! way: an addition or a multiplication for one test of a loop-invariant
//! operand against a literal limit, a subtraction for one test that a
//! loop-invariant value at or above its right operand is at most one at or
//! below its left, and the copy's operation is then proved exact. A loop is
//! guarded only when the facts at its undecided check compose with the test
//! into a proof, only when it encloses no other loop, and at most once, so
//! the pass copies a statement at most once and only where the copy loses a
//! check.
//!
//! Only fixed-width unsigned integers up to 64 bits participate. List lengths
//! are modeled as opaque terms keyed by the list value they measure, so
//! repeated `list_len` reads of the same unmodified list unify; appending one
//! element yields the term plus one, and reserving capacity keeps it.
//!
//! The sum of two dynamic values gets a root of its own, shared by every
//! addition of the same two operands. The fact base relates that root to each
//! operand and to every other sum sharing an operand: `a + y` and `a + z`
//! order exactly as `y` and `z` do. A read at `base + offset` inside a loop
//! whose head bounds `offset + 8 <= limit` is thereby bounded by a guard on
//! `base + limit` established once before the loop, which is the shape of a
//! word-at-a-time compare over two cursors into one buffer.
//!
//! Short-circuit boolean conditions lower as a join whose single Bool
//! parameter feeds a switch: each operand arm writes the parameter and jumps,
//! and the merged value is re-tested. That merge would kill every fact a
//! condition establishes (a `while` loop's margin test lowers this way, with
//! the guarded loop body behind the re-test). The pass therefore threads such
//! joins before proving: the arm switch moves to each jump site, targeting
//! two new parameterless joins that wrap the original arms. Sites that wrote
//! a constant fold to direct jumps, and the site that wrote a real comparison
//! now branches on it directly, so its true edge dominates the guarded arm
//! and the comparison's facts flow there without any merge in between.

const std = @import("std");
const base_mod = @import("base");
const invariant = base_mod.invariant;
const dev_diagnostics = base_mod.dev_diagnostics;
const builtin = @import("builtin");
const Allocator = std.mem.Allocator;
const collections = @import("collections");
const core = @import("lir_core");
const layout_mod = @import("layout");

const LIR = core.LIR;
const LirStore = core.LirStore;
const CheckedArithmetic = core.CheckedArithmetic;
const BodyClone = @import("body_clone.zig");
const GuardedList = LirStore.GuardedList;
const CFStmtId = LIR.CFStmtId;
const LocalId = LIR.LocalId;
const JoinPointId = LIR.JoinPointId;

/// Allocation failure raised while proving and rewriting.
pub const ResourceError = Allocator.Error;

/// Bound on collected facts along one path.
const max_facts: usize = 1024;
/// Bound on nodes touched by one inequality query.
const query_visit_cap: usize = 64;

// A round allocates value nodes in proportion to the procedure it walks, so
// the node table needs no budget of its own: modeling a statement allocates
// a bounded number beyond one per operand it reads, seeding a region
// materializes fixed-capacity persisted lists plus a bounded number per join
// parameter, and inequality queries allocate none. Debug builds hold every
// round to that bound (`Pass.node_allowance`), so a change that allocates
// per query step or per pair of values fails there rather than growing with
// the procedure.

/// The most nodes modeling one statement allocates beyond one per operand it
/// reads. A checked addition is the costliest: proving it exact through the
/// sum of its operands makes the sum's root, an offset node, and a limit
/// constant; re-deriving the surviving sum makes another offset node; and its
/// overflow predicate or unproven result makes one more.
const statement_nodes: usize = 5;

/// The most nodes seeding one loop parameter from persisted bounds
/// allocates: its met value, a binding if it has none, and at most two (a
/// list's value and its length term) for each stored length invariant,
/// lower bound, and upper bound.
const loop_param_seed_nodes: usize = 2 + 2 * 3 * meet_bound_cap;

/// The most nodes seeding one region allocates besides its loop parameters:
/// each persisted environment entry's met value, its local's value if not
/// yet materialized, and two per stored bound,
/// two per in-round met entry, and two per term of each of the at most three
/// persisted fact lists a region seeds.
const region_seed_nodes: usize = merge_env_persist_cap * (2 + 2 * 2 * meet_bound_cap) + merge_env_cap * 2 + 3 * loop_fact_cap * 2 * 2;

/// Prove and rewrite qualifying checks in every proc.
pub fn run(store: *LirStore, layouts: *const layout_mod.Store) ResourceError!void {
    _ = try runWithStats(store, layouts);
}

/// Proven length relationship between a procedure's returned list (or struct
/// list field) and one of its arguments (Z3 rules #153 & #154).
pub const LenOrigin = union(enum) {
    /// No proven interprocedural length relation.
    unknown,
    /// Returned list length equals `len(arg[param])`.
    param_len: u8,
    /// Returned list length equals `len(arg[param].field[field])`.
    param_field_len: struct { param: u8, field: u16 },
    /// Returned list length equals unsigned scalar value `arg[param]`.
    param_val: u8,

    fn eql(a: LenOrigin, b: LenOrigin) bool {
        return switch (a) {
            .unknown => b == .unknown,
            .param_len => |pa| b == .param_len and b.param_len == pa,
            .param_val => |pa| b == .param_val and b.param_val == pa,
            .param_field_len => |fa| b == .param_field_len and b.param_field_len.param == fa.param and b.param_field_len.field == fa.field,
        };
    }

    fn meet(a: ?LenOrigin, b: LenOrigin) LenOrigin {
        const prev = a orelse return b;
        return if (prev.eql(b)) prev else .unknown;
    }
};

/// Proven list-length origin for one field of a procedure's returned struct.
pub const FieldLenSummary = struct {
    field_idx: u16,
    origin: LenOrigin,
};

/// Interprocedural list-length summary for one LIR procedure.
pub const ProcLenSummary = struct {
    /// Non-`.unknown` when the procedure returns a `List` (or single-list-payload
    /// tag like `Try(List(a), [OutOfBounds])`) of proven length.
    ret_list: LenOrigin = .unknown,
    /// True when `ret_list` describes the list payload inside a returned tag union.
    ret_list_through_tag: bool = false,
    /// Field indices and origins when the procedure returns a struct (or
    /// single-payload tag wrapping a struct) containing lists of proven length.
    ret_fields_start: u32 = 0,
    ret_fields_len: u16 = 0,
    /// True when the summarized struct is wrapped inside a tag returned by every `ret`.
    ret_fields_through_tag: bool = false,
};

/// Immutable whole-program table of interprocedural list-length summaries,
/// shared read-only across parallel `RangeProve` worker shards.
pub const ProcSummaryTable = struct {
    summaries: []ProcLenSummary = &.{},
    field_storage: []FieldLenSummary = &.{},

    /// Release all memory owned by this table.
    pub fn deinit(self: *ProcSummaryTable, allocator: Allocator) void {
        if (self.summaries.len > 0) allocator.free(self.summaries);
        if (self.field_storage.len > 0) allocator.free(self.field_storage);
        self.* = .{};
    }

    /// Return the summary for `proc_id`, or an empty summary if out of range.
    pub fn get(self: *const ProcSummaryTable, proc_id: LIR.LirProcSpecId) ProcLenSummary {
        const idx = @backingInt(proc_id);
        if (idx >= self.summaries.len) return .{};
        return self.summaries[idx];
    }

    /// Return the slice of summarized struct fields for `summary`.
    pub fn fieldsOf(self: *const ProcSummaryTable, summary: ProcLenSummary) []const FieldLenSummary {
        if (summary.ret_fields_len == 0) return &.{};
        return self.field_storage[summary.ret_fields_start..][0..summary.ret_fields_len];
    }
};

const max_summary_fields: usize = 8;
const max_summary_stmts: usize = 4096;

const StructFieldOrigins = [max_summary_fields]LenOrigin;
const CountedExit = struct { lp: LocalId, origin: LenOrigin };

/// Reusable per-call scratch for `computeProcSummaries` so summarizing hundreds of
/// procedures across multiple rounds performs zero per-procedure map allocations.
const SummaryScratch = struct {
    stmts: std.ArrayList(CFStmtId) = .empty,
    seen: collections.DenseMap(CFStmtId, void),
    work: std.ArrayList(CFStmtId) = .empty,
    list_origin: collections.DenseMap(LocalId, LenOrigin),
    scalar_origin: collections.DenseMap(LocalId, LenOrigin),
    struct_origin: collections.DenseMap(LocalId, StructFieldOrigins),
    tag_origin: collections.DenseMap(LocalId, StructFieldOrigins),
    tag_list_origin: collections.DenseMap(LocalId, LenOrigin),
    payloadless_tag: collections.DenseMap(LocalId, void),
    param_struct_idx: collections.DenseMap(LocalId, u8),
    def_count: collections.DenseMap(LocalId, u32),
    lit_val: collections.DenseMap(LocalId, i128),
    empty_list: collections.DenseMap(LocalId, void),
    alias_src: collections.DenseMap(LocalId, LocalId),
    join_stmts: std.ArrayList(CFStmtId) = .empty,
    counted_exit_stmts: collections.DenseMap(CFStmtId, CountedExit),
    exit_work: std.ArrayList(CFStmtId) = .empty,
    eseen: collections.DenseMap(CFStmtId, void),

    fn init(allocator: Allocator) SummaryScratch {
        return .{
            .seen = collections.DenseMap(CFStmtId, void).init(allocator),
            .list_origin = collections.DenseMap(LocalId, LenOrigin).init(allocator),
            .scalar_origin = collections.DenseMap(LocalId, LenOrigin).init(allocator),
            .struct_origin = collections.DenseMap(LocalId, StructFieldOrigins).init(allocator),
            .tag_origin = collections.DenseMap(LocalId, StructFieldOrigins).init(allocator),
            .tag_list_origin = collections.DenseMap(LocalId, LenOrigin).init(allocator),
            .payloadless_tag = collections.DenseMap(LocalId, void).init(allocator),
            .param_struct_idx = collections.DenseMap(LocalId, u8).init(allocator),
            .def_count = collections.DenseMap(LocalId, u32).init(allocator),
            .lit_val = collections.DenseMap(LocalId, i128).init(allocator),
            .empty_list = collections.DenseMap(LocalId, void).init(allocator),
            .alias_src = collections.DenseMap(LocalId, LocalId).init(allocator),
            .counted_exit_stmts = collections.DenseMap(CFStmtId, CountedExit).init(allocator),
            .eseen = collections.DenseMap(CFStmtId, void).init(allocator),
        };
    }

    fn deinit(self: *SummaryScratch, allocator: Allocator) void {
        self.stmts.deinit(allocator);
        self.seen.deinit();
        self.work.deinit(allocator);
        self.list_origin.deinit();
        self.scalar_origin.deinit();
        self.struct_origin.deinit();
        self.tag_origin.deinit();
        self.tag_list_origin.deinit();
        self.payloadless_tag.deinit();
        self.param_struct_idx.deinit();
        self.def_count.deinit();
        self.lit_val.deinit();
        self.empty_list.deinit();
        self.alias_src.deinit();
        self.join_stmts.deinit(allocator);
        self.counted_exit_stmts.deinit();
        self.exit_work.deinit(allocator);
        self.eseen.deinit();
    }

    fn clearRetainingCapacity(self: *SummaryScratch) void {
        self.stmts.clearRetainingCapacity();
        self.seen.clearRetainingCapacity();
        self.work.clearRetainingCapacity();
        self.list_origin.clearRetainingCapacity();
        self.scalar_origin.clearRetainingCapacity();
        self.struct_origin.clearRetainingCapacity();
        self.tag_origin.clearRetainingCapacity();
        self.tag_list_origin.clearRetainingCapacity();
        self.payloadless_tag.clearRetainingCapacity();
        self.param_struct_idx.clearRetainingCapacity();
        self.def_count.clearRetainingCapacity();
        self.lit_val.clearRetainingCapacity();
        self.empty_list.clearRetainingCapacity();
        self.alias_src.clearRetainingCapacity();
        self.join_stmts.clearRetainingCapacity();
        self.counted_exit_stmts.clearRetainingCapacity();
        self.exit_work.clearRetainingCapacity();
        self.eseen.clearRetainingCapacity();
    }
};

/// True only when a procedure's return layout can carry a list length summary
/// (`.list`, `.struct_`, or `.tag_union`). Plain scalar/zst/str/box returns can
/// never produce a non-empty `ProcLenSummary`, so skipping them is O(1).
fn retLayoutMayHaveLenSummary(layouts: *const layout_mod.Store, ret_layout: layout_mod.Idx) bool {
    const lay = layouts.getLayout(ret_layout);
    return switch (lay.tag) {
        .list, .list_of_zst, .struct_, .tag_union => true,
        .scalar, .zst, .box, .box_of_zst, .closure, .erased_callable, .ptr, .hole, .dynamic => false,
    };
}

/// Compute interprocedural return-list and struct-field list-length summaries
/// across every procedure in `store` (Z3 rules #153 & #154).
pub fn computeProcSummaries(store: *const LirStore, layouts: *const layout_mod.Store, allocator: Allocator) ResourceError!ProcSummaryTable {
    const proc_count = store.procSpecCount();
    if (proc_count == 0) return .{};

    const cur_summaries = try allocator.alloc(ProcLenSummary, proc_count);
    errdefer allocator.free(cur_summaries);
    @memset(cur_summaries, .{});
    var cur_fields: std.ArrayList(FieldLenSummary) = .empty;
    errdefer cur_fields.deinit(allocator);

    var next_summaries = try allocator.alloc(ProcLenSummary, proc_count);
    defer allocator.free(next_summaries);
    var next_fields: std.ArrayList(FieldLenSummary) = .empty;
    defer next_fields.deinit(allocator);

    // Track which procedures call other procedures (and reverse callee -> caller edges)
    // so rounds 1..3 only re-summarize callers whose callee summaries actually changed.
    const dirty = try allocator.alloc(bool, proc_count);
    defer allocator.free(dirty);
    @memset(dirty, true);
    const next_dirty = try allocator.alloc(bool, proc_count);
    defer allocator.free(next_dirty);
    const reverse_edges = try allocator.alloc(std.ArrayList(u32), proc_count);
    defer {
        for (reverse_edges) |*list| list.deinit(allocator);
        allocator.free(reverse_edges);
    }
    for (reverse_edges) |*list| list.* = .empty;

    var scratch = SummaryScratch.init(allocator);
    defer scratch.deinit(allocator);

    var round: usize = 0;
    while (round < 4) : (round += 1) {
        @memset(next_dirty, false);
        next_fields.clearRetainingCapacity();
        const prev_table = ProcSummaryTable{
            .summaries = cur_summaries,
            .field_storage = cur_fields.items,
        };
        var any_changed = false;
        for (0..proc_count) |proc_idx| {
            const prev = cur_summaries[proc_idx];
            if (!dirty[proc_idx]) {
                // Copy unchanged summary & its field slice forward without re-walking.
                var copied = prev;
                if (prev.ret_fields_len > 0) {
                    const fstart: u32 = @intCast(next_fields.items.len);
                    try next_fields.appendSlice(allocator, cur_fields.items[prev.ret_fields_start..][0..prev.ret_fields_len]);
                    copied.ret_fields_start = fstart;
                }
                next_summaries[proc_idx] = copied;
                continue;
            }
            const proc_id: LIR.LirProcSpecId = @fromBackingInt(@as(u32, @intCast(proc_idx)));
            const summary = try summarizeProc(
                store,
                layouts,
                proc_id,
                &prev_table,
                &next_fields,
                &scratch,
                if (round == 0) reverse_edges else null,
                allocator,
            );
            next_summaries[proc_idx] = summary;
            if (!prev.ret_list.eql(summary.ret_list) or
                prev.ret_list_through_tag != summary.ret_list_through_tag or
                prev.ret_fields_len != summary.ret_fields_len or
                prev.ret_fields_through_tag != summary.ret_fields_through_tag)
            {
                any_changed = true;
                for (reverse_edges[proc_idx].items) |caller_idx| {
                    next_dirty[caller_idx] = true;
                }
            }
        }
        @memcpy(cur_summaries, next_summaries);
        cur_fields.clearRetainingCapacity();
        try cur_fields.appendSlice(allocator, next_fields.items);
        if (!any_changed) break;
        @memcpy(dirty, next_dirty);
    }

    return .{
        .summaries = cur_summaries,
        .field_storage = try cur_fields.toOwnedSlice(allocator),
    };
}

fn isLengthPreservingListOp(op: LIR.LowLevel) bool {
    return op == .list_set or
        op == .list_set_in_place_unsafe or
        op == .list_map_write_unsafe or
        op == .list_map_prepare_reuse or
        op == .list_map_cast_unsafe or
        op == .list_reserve or
        op == .list_reserve_for_append or
        op == .list_prefetched or
        op == .list_reverse or
        op == .list_swap or
        op == .list_copy_range_within or
        op == .list_release_excess_capacity;
}

fn summarizeProc(
    store: *const LirStore,
    layouts: *const layout_mod.Store,
    proc_id: LIR.LirProcSpecId,
    prev_table: *const ProcSummaryTable,
    out_fields: *std.ArrayList(FieldLenSummary),
    scratch: *SummaryScratch,
    reverse_edges: ?[]std.ArrayList(u32),
    allocator: Allocator,
) ResourceError!ProcLenSummary {
    const proc = store.getProcSpecImmediate(proc_id);
    if (proc.body == .none or proc.hosted.get() != null or proc.is_static_initializer) return .{};
    if (!retLayoutMayHaveLenSummary(layouts, proc.ret_layout)) return .{};
    const root = proc.body.get().?;

    scratch.clearRetainingCapacity();

    // Collect reachable statements, capping huge procs so whole-program summary stays <1ms.
    const stmts = &scratch.stmts;
    const seen = &scratch.seen;
    const work = &scratch.work;
    try work.append(allocator, root);
    while (work.pop()) |sid| {
        if ((try seen.getOrPut(sid)).found_existing) continue;
        try stmts.append(allocator, sid);
        if (stmts.items.len > max_summary_stmts) return .{};
        if (reverse_edges) |rev| {
            const st = store.getCFStmtImmediate(sid).*;
            if (st == .assign_call) {
                const callee_idx = @backingInt(st.assign_call.proc);
                const caller_idx: u32 = @backingInt(proc_id);
                if (callee_idx < rev.len and callee_idx != caller_idx) {
                    const list = &rev[callee_idx];
                    if (list.items.len == 0 or list.items[list.items.len - 1] != caller_idx) {
                        try list.append(allocator, caller_idx);
                    }
                }
            }
        }
        try BodyClone.appendSuccessors(store, work, sid, allocator);
    }

    // Track per-local scalar/list length origins and struct-field list length origins.
    const empty_sfo: StructFieldOrigins = @splat(.unknown);

    const list_origin = &scratch.list_origin;
    const scalar_origin = &scratch.scalar_origin;
    const struct_origin = &scratch.struct_origin;
    const tag_origin = &scratch.tag_origin;
    const tag_list_origin = &scratch.tag_list_origin;
    const payloadless_tag = &scratch.payloadless_tag;
    const param_struct_idx = &scratch.param_struct_idx;

    const proc_args = store.getLocalSpan(proc.args);
    const seedParams = struct {
        fn run(
            st_in: *const LirStore,
            lays: *const layout_mod.Store,
            args: anytype,
            lo: *collections.DenseMap(LocalId, LenOrigin),
            so: *collections.DenseMap(LocalId, LenOrigin),
            psi: *collections.DenseMap(LocalId, u8),
        ) ResourceError!void {
            for (0..GuardedList.borrowLen(args)) |pi| {
                if (pi >= 255) break;
                const p_lid = GuardedList.at(args, pi);
                const p_lay_idx = st_in.getLocal(p_lid).layout_idx;
                const p_lay = lays.getLayout(p_lay_idx);
                if (p_lay.tag == .list) {
                    try lo.put(p_lid, .{ .param_len = @intCast(pi) });
                } else if (p_lay.tag == .struct_) {
                    try psi.put(p_lid, @intCast(pi));
                } else if (Pass.trackedIntMax(p_lay_idx) != null) {
                    try so.put(p_lid, .{ .param_val = @intCast(pi) });
                }
            }
        }
    }.run;
    try seedParams(store, layouts, proc_args, list_origin, scalar_origin, param_struct_idx);

    // Identify single-definition zero ints, one ints, and empty lists for counted-append loops.
    const def_count = &scratch.def_count;
    const lit_val = &scratch.lit_val;
    const empty_list = &scratch.empty_list;
    const alias_src = &scratch.alias_src;
    const join_stmts = &scratch.join_stmts;

    for (stmts.items) |sid| {
        switch (store.getCFStmtImmediate(sid).*) {
            .assign_literal => |s| {
                const c = def_count.get(s.target) orelse 0;
                try def_count.put(s.target, c + 1);
                switch (s.value) {
                    .i64_literal => |lit| try lit_val.put(s.target, lit.value),
                    .i128_literal => |lit_id| try lit_val.put(s.target, store.stmtRow(lit_id).value),
                    .f64_literal, .f32_literal, .dec_literal, .str_literal, .static_data, .bytes_literal, .proc_ref => {},
                }
            },
            .assign_ref => |s| {
                const c = def_count.get(s.target) orelse 0;
                try def_count.put(s.target, c + 1);
                if (s.op.kind == .local) try alias_src.put(s.target, s.op.source);
            },
            .assign_low_level => |s| {
                const c = def_count.get(s.target) orelse 0;
                try def_count.put(s.target, c + 1);
                if (s.op == .list_with_capacity or s.op == .list_clear) {
                    try empty_list.put(s.target, {});
                }
            },
            .assign_list => |s| {
                const c = def_count.get(s.target) orelse 0;
                try def_count.put(s.target, c + 1);
                if (GuardedList.borrowLen(store.getLocalSpan(s.elems)) == 0) {
                    try empty_list.put(s.target, {});
                }
            },
            .set_local => |s| {
                const c = def_count.get(s.target) orelse 0;
                try def_count.put(s.target, c + 1);
            },
            .join => |j| {
                try join_stmts.append(allocator, sid);
                const jps = store.getLocalSpan(j.params);
                for (0..GuardedList.borrowLen(jps)) |ji| {
                    const jp = GuardedList.at(jps, ji);
                    const c = def_count.get(jp) orelse 0;
                    try def_count.put(jp, c + 1);
                }
            },
            inline .init_uninitialized, .assign_call, .assign_call_erased, .assign_packed_erased_fn, .assign_struct, .assign_tag => |s| {
                const c = def_count.get(s.target) orelse 0;
                try def_count.put(s.target, c + 1);
            },
            inline .store_struct, .store_tag => |s| {
                const c = def_count.get(s.dest) orelse 0;
                try def_count.put(s.dest, c + 1);
            },
            .dyn => |s| if (s.target) |t| {
                const c = def_count.get(t) orelse 0;
                try def_count.put(t, c + 1);
            },
            .switch_stmt, .switch_initialized_payload, .str_match, .str_match_set, .jump, .ret, .crash, .runtime_error, .comptime_exhaustiveness_failed, .debug, .expect, .expect_err, .incref, .decref, .decref_if_initialized, .free, .arena_enter, .arena_exit => {},
        }
    }

    const resolveAlias = struct {
        fn get(aliases: *const collections.DenseMap(LocalId, LocalId), defs: *const collections.DenseMap(LocalId, u32), lid: LocalId) LocalId {
            var cur = lid;
            var hops: usize = 0;
            while (hops < 16) : (hops += 1) {
                if ((defs.get(cur) orelse 0) != 1) break;
                cur = aliases.get(cur) orelse break;
            }
            return cur;
        }
    }.get;

    // Monotone flat-lattice propagation (up to 4 iterations).
    const meetList = struct {
        fn put(map: *collections.DenseMap(LocalId, LenOrigin), dst: LocalId, orig: LenOrigin) ResourceError!bool {
            if (map.getPtr(dst)) |ptr| {
                const merged = LenOrigin.meet(ptr.*, orig);
                if (!ptr.eql(merged)) {
                    ptr.* = merged;
                    return true;
                }
                return false;
            }
            try map.put(dst, orig);
            return true;
        }
    }.put;

    const meetStruct = struct {
        fn put(map: *collections.DenseMap(LocalId, StructFieldOrigins), dst: LocalId, sfo: StructFieldOrigins) ResourceError!bool {
            if (map.getPtr(dst)) |ptr| {
                var ch = false;
                for (0..max_summary_fields) |fi| {
                    const merged = LenOrigin.meet(ptr[fi], sfo[fi]);
                    if (!ptr[fi].eql(merged)) {
                        ptr[fi] = merged;
                        ch = true;
                    }
                }
                return ch;
            }
            try map.put(dst, sfo);
            return true;
        }
    }.put;

    // Per-statement counted-append loop exit overrides: when `sid` lies strictly
    // inside a verified counted-append loop's exit arm, reading `lp` yields `origin`.
    const counted_exit_stmts = &scratch.counted_exit_stmts;

    const propagate = struct {
        fn run(
            st_in: *const LirStore,
            lays: *const layout_mod.Store,
            pt: *const ProcSummaryTable,
            all_s: []const CFStmtId,
            lo: *collections.DenseMap(LocalId, LenOrigin),
            so: *collections.DenseMap(LocalId, LenOrigin),
            sto: *collections.DenseMap(LocalId, StructFieldOrigins),
            to: *collections.DenseMap(LocalId, StructFieldOrigins),
            tlo: *collections.DenseMap(LocalId, LenOrigin),
            plt: *collections.DenseMap(LocalId, void),
            psi: *const collections.DenseMap(LocalId, u8),
            ces: *const collections.DenseMap(CFStmtId, CountedExit),
        ) ResourceError!void {
            var iter: usize = 0;
            while (iter < 4) : (iter += 1) {
                var ch = false;
                for (all_s) |sid| {
                    const ce_opt = ces.get(sid);
                    switch (st_in.getCFStmtImmediate(sid).*) {
                        .assign_ref => |s| switch (s.op.kind) {
                            .local => {
                                const src_list_orig: ?LenOrigin = if (ce_opt != null and ce_opt.?.lp == s.op.source)
                                    ce_opt.?.origin
                                else
                                    lo.get(s.op.source);
                                if (src_list_orig) |o| ch = (try meetList(lo, s.target, o)) or ch;
                                if (so.get(s.op.source)) |o| ch = (try meetList(so, s.target, o)) or ch;
                                if (sto.get(s.op.source)) |sfo| ch = (try meetStruct(sto, s.target, sfo)) or ch;
                                if (to.get(s.op.source)) |tfo| ch = (try meetStruct(to, s.target, tfo)) or ch;
                                if (tlo.get(s.op.source)) |o| ch = (try meetList(tlo, s.target, o)) or ch;
                                if (plt.contains(s.op.source) and !plt.contains(s.target)) {
                                    try plt.put(s.target, {});
                                    ch = true;
                                }
                            },
                            .field => {
                                if (s.op.index < max_summary_fields) {
                                    if (sto.get(s.op.source)) |sfo| {
                                        if (sfo[s.op.index] != .unknown) {
                                            ch = (try meetList(lo, s.target, sfo[s.op.index])) or ch;
                                        }
                                    } else if (psi.get(s.op.source)) |pidx| {
                                        if (lays.getLayout(st_in.getLocal(s.target).layout_idx).tag == .list) {
                                            ch = (try meetList(lo, s.target, .{ .param_field_len = .{ .param = pidx, .field = @intCast(s.op.index) } })) or ch;
                                        }
                                    }
                                }
                            },
                            .tag_payload, .tag_payload_struct => {
                                const t_lay = lays.getLayout(st_in.getLocal(s.target).layout_idx);
                                if (t_lay.tag == .list) {
                                    if (tlo.get(s.op.source)) |o| ch = (try meetList(lo, s.target, o)) or ch;
                                } else if (t_lay.tag == .struct_) {
                                    if (to.get(s.op.source)) |tfo| ch = (try meetStruct(sto, s.target, tfo)) or ch;
                                }
                            },
                            .discriminant, .list_reinterpret, .nominal => {},
                        },
                        .set_local => |s| {
                            if (s.target != s.value) {
                                const src_list_orig: ?LenOrigin = if (ce_opt != null and ce_opt.?.lp == s.value)
                                    ce_opt.?.origin
                                else
                                    lo.get(s.value);
                                if (src_list_orig) |o| ch = (try meetList(lo, s.target, o)) or ch;
                                if (so.get(s.value)) |o| ch = (try meetList(so, s.target, o)) or ch;
                                if (sto.get(s.value)) |sfo| ch = (try meetStruct(sto, s.target, sfo)) or ch;
                                if (to.get(s.value)) |tfo| ch = (try meetStruct(to, s.target, tfo)) or ch;
                                if (tlo.get(s.value)) |o| ch = (try meetList(tlo, s.target, o)) or ch;
                                if (plt.contains(s.value) and !plt.contains(s.target)) {
                                    try plt.put(s.target, {});
                                    ch = true;
                                }
                            }
                        },
                        .assign_low_level => |s| {
                            const args = st_in.getLocalSpan(s.args);
                            const n_args = GuardedList.borrowLen(args);
                            if (s.op == .list_len and n_args >= 1) {
                                const a0 = GuardedList.at(args, 0);
                                const a0_orig: ?LenOrigin = if (ce_opt != null and ce_opt.?.lp == a0) ce_opt.?.origin else lo.get(a0);
                                if (a0_orig) |o| {
                                    ch = (try meetList(so, s.target, o)) or ch;
                                }
                            } else if (isLengthPreservingListOp(s.op) and n_args >= 1) {
                                const a0 = GuardedList.at(args, 0);
                                const a0_orig: ?LenOrigin = if (ce_opt != null and ce_opt.?.lp == a0) ce_opt.?.origin else lo.get(a0);
                                if (a0_orig) |o| {
                                    ch = (try meetList(lo, s.target, o)) or ch;
                                }
                            } else if (lays.getLayout(st_in.getLocal(s.target).layout_idx).tag == .list) {
                                ch = (try meetList(lo, s.target, .unknown)) or ch;
                            }
                        },
                        .assign_call => |s| {
                            const callee_sum = pt.get(s.proc);
                            const cargs = st_in.getLocalSpan(s.args);
                            const n_cargs = GuardedList.borrowLen(cargs);
                            if (callee_sum.ret_list != .unknown) {
                                const inst = instantiateOrigin(callee_sum.ret_list, cargs, n_cargs, lo, so, sto);
                                if (callee_sum.ret_list_through_tag) {
                                    ch = (try meetList(tlo, s.target, inst)) or ch;
                                } else {
                                    ch = (try meetList(lo, s.target, inst)) or ch;
                                }
                            } else if (lays.getLayout(st_in.getLocal(s.target).layout_idx).tag == .list) {
                                ch = (try meetList(lo, s.target, .unknown)) or ch;
                            }
                            const rfields = pt.fieldsOf(callee_sum);
                            if (rfields.len > 0) {
                                var sfo = empty_sfo;
                                var any_known = false;
                                for (rfields) |rf| {
                                    if (rf.field_idx < max_summary_fields) {
                                        const inst = instantiateOrigin(rf.origin, cargs, n_cargs, lo, so, sto);
                                        sfo[rf.field_idx] = inst;
                                        if (inst != .unknown) any_known = true;
                                    }
                                }
                                if (any_known) {
                                    if (callee_sum.ret_fields_through_tag) {
                                        ch = (try meetStruct(to, s.target, sfo)) or ch;
                                    } else {
                                        ch = (try meetStruct(sto, s.target, sfo)) or ch;
                                    }
                                }
                            }
                        },
                        .assign_struct => |s| {
                            const flds = st_in.getLocalSpan(s.fields);
                            var sfo = empty_sfo;
                            var any_known = false;
                            for (0..@min(GuardedList.borrowLen(flds), max_summary_fields)) |fi| {
                                const fl = GuardedList.at(flds, fi);
                                const fl_orig: ?LenOrigin = if (ce_opt != null and ce_opt.?.lp == fl) ce_opt.?.origin else lo.get(fl);
                                if (fl_orig) |o| {
                                    if (o != .unknown) {
                                        sfo[fi] = o;
                                        any_known = true;
                                    }
                                }
                            }
                            if (any_known) ch = (try meetStruct(sto, s.target, sfo)) or ch;
                        },
                        .assign_tag => |s| {
                            if (s.payload) |p| {
                                const p_lay = lays.getLayout(st_in.getLocal(p).layout_idx);
                                if (p_lay.tag == .list) {
                                    const p_orig: LenOrigin = if (ce_opt != null and ce_opt.?.lp == p)
                                        ce_opt.?.origin
                                    else
                                        (lo.get(p) orelse .unknown);
                                    ch = (try meetList(tlo, s.target, p_orig)) or ch;
                                } else if (p_lay.tag == .struct_) {
                                    const sfo = sto.get(p) orelse empty_sfo;
                                    ch = (try meetStruct(to, s.target, sfo)) or ch;
                                }
                            } else if (!plt.contains(s.target)) {
                                try plt.put(s.target, {});
                                ch = true;
                            }
                        },
                        .assign_literal, .assign_list, .assign_call_erased, .assign_packed_erased_fn, .store_struct, .store_tag, .init_uninitialized, .dyn, .join, .jump, .ret, .switch_stmt, .switch_initialized_payload, .str_match, .str_match_set, .crash, .runtime_error, .comptime_exhaustiveness_failed, .debug, .expect, .expect_err, .incref, .decref, .decref_if_initialized, .free, .arena_enter, .arena_exit => {},
                    }
                }
                if (!ch) break;
            }
        }
    }.run;

    // Phase A: propagate origins without counted-loop overrides so loop limits
    // (such as `length = prepared_list.len()`) have known `scalar_origin`.
    try propagate(store, layouts, prev_table, stmts.items, list_origin, scalar_origin, struct_origin, tag_origin, tag_list_origin, payloadless_tag, param_struct_idx, counted_exit_stmts);

    // Phase B: detect counted-append loops (Z3 rule #153) and tag every statement
    // strictly inside each verified exit arm with `(ce.lp, ce.origin)`.
    for (join_stmts.items) |jsid| {
        const j = store.getCFStmtImmediate(jsid).join;
        if (try detectCountedAppendLoop(store, layouts, j, stmts, lit_val, empty_list, def_count, alias_src, scalar_origin, allocator)) |ce| {
            const exit_work = &scratch.exit_work;
            const eseen = &scratch.eseen;
            exit_work.clearRetainingCapacity();
            eseen.clearRetainingCapacity();
            try exit_work.append(allocator, ce.exit_stmt);
            while (exit_work.pop()) |esid| {
                if ((try eseen.getOrPut(esid)).found_existing) continue;
                try counted_exit_stmts.put(esid, .{ .lp = ce.lp, .origin = ce.origin });
                switch (store.getCFStmtImmediate(esid).*) {
                    .ret, .jump, .join, .switch_stmt, .switch_initialized_payload, .str_match, .str_match_set, .crash, .runtime_error, .comptime_exhaustiveness_failed, .expect_err => {},
                    inline .assign_ref, .set_local, .assign_literal, .assign_low_level, .assign_call, .assign_call_erased, .assign_packed_erased_fn, .assign_list, .assign_struct, .assign_tag, .store_struct, .store_tag, .init_uninitialized, .incref, .decref, .decref_if_initialized, .free, .arena_enter, .arena_exit, .debug, .expect, .dyn => |s| {
                        try exit_work.append(allocator, s.next);
                    },
                }
            }
        }
    }

    // Phase C: if any counted-append loop was verified, re-propagate cleanly from
    // parameter seeds so exit-arm uses of `ce.lp` do not get poisoned by the
    // loop body's `list_append_unsafe` writes.
    if (counted_exit_stmts.count() > 0) {
        list_origin.clearRetainingCapacity();
        struct_origin.clearRetainingCapacity();
        tag_origin.clearRetainingCapacity();
        tag_list_origin.clearRetainingCapacity();
        payloadless_tag.clearRetainingCapacity();
        try seedParams(store, layouts, proc_args, list_origin, scalar_origin, param_struct_idx);
        try propagate(store, layouts, prev_table, stmts.items, list_origin, scalar_origin, struct_origin, tag_origin, tag_list_origin, payloadless_tag, param_struct_idx, counted_exit_stmts);
    }

    // Meet across every reachable `.ret` statement in `proc`.
    var ret_count: usize = 0;
    var met_list: ?LenOrigin = null;
    var met_tag_list: ?LenOrigin = null;
    var met_struct: ?StructFieldOrigins = null;
    var met_tag: ?StructFieldOrigins = null;
    var all_ret_tag_list = true;
    var all_ret_tag = true;
    var all_ret_struct = true;

    for (stmts.items) |sid| {
        const st = store.getCFStmtImmediate(sid).*;
        if (st != .ret) continue;
        ret_count += 1;
        const rval = st.ret.value;
        const rlay = layouts.getLayout(store.getLocal(rval).layout_idx);
        const ce_opt = counted_exit_stmts.get(sid);
        if (rlay.tag == .list) {
            all_ret_struct = false;
            all_ret_tag = false;
            all_ret_tag_list = false;
            const orig: LenOrigin = if (ce_opt != null and (rval == ce_opt.?.lp or resolveAlias(alias_src, def_count, rval) == ce_opt.?.lp))
                ce_opt.?.origin
            else
                (list_origin.get(rval) orelse .unknown);
            met_list = LenOrigin.meet(met_list, orig);
        } else if (rlay.tag == .struct_) {
            all_ret_tag = false;
            all_ret_tag_list = false;
            const sfo = struct_origin.get(rval) orelse empty_sfo;
            if (met_struct) |*ms| {
                for (0..max_summary_fields) |fi| ms[fi] = LenOrigin.meet(ms[fi], sfo[fi]);
            } else {
                met_struct = sfo;
            }
        } else {
            all_ret_struct = false;
            if (tag_list_origin.get(rval)) |tlo_orig| {
                met_tag_list = LenOrigin.meet(met_tag_list, tlo_orig);
            } else if (!payloadless_tag.contains(rval)) {
                all_ret_tag_list = false;
            }
            if (tag_origin.get(rval)) |tfo| {
                if (met_tag) |*mt| {
                    for (0..max_summary_fields) |fi| mt[fi] = LenOrigin.meet(mt[fi], tfo[fi]);
                } else {
                    met_tag = tfo;
                }
            } else if (!payloadless_tag.contains(rval)) {
                all_ret_tag = false;
            }
        }
    }

    if (ret_count == 0) return .{};
    if (met_list) |ml| {
        if (ml != .unknown) return .{ .ret_list = ml };
    }
    if (all_ret_tag_list) {
        if (met_tag_list) |mtl| {
            if (mtl != .unknown) return .{ .ret_list = mtl, .ret_list_through_tag = true };
        }
    }
    const chosen_sfo_opt: ?struct { sfo: StructFieldOrigins, through_tag: bool } = if (all_ret_struct and met_struct != null)
        .{ .sfo = met_struct.?, .through_tag = false }
    else if (all_ret_tag and met_tag != null)
        .{ .sfo = met_tag.?, .through_tag = true }
    else
        null;
    if (chosen_sfo_opt) |chosen| {
        const start: u32 = @intCast(out_fields.items.len);
        var count: u16 = 0;
        for (chosen.sfo, 0..) |orig, fi| {
            if (orig != .unknown) {
                try out_fields.append(allocator, .{ .field_idx = @intCast(fi), .origin = orig });
                count += 1;
            }
        }
        if (count > 0) {
            return .{
                .ret_fields_start = start,
                .ret_fields_len = count,
                .ret_fields_through_tag = chosen.through_tag,
            };
        }
    }
    return .{};
}

fn instantiateOrigin(
    orig: LenOrigin,
    cargs: anytype,
    n_cargs: usize,
    list_origin: *const collections.DenseMap(LocalId, LenOrigin),
    scalar_origin: *const collections.DenseMap(LocalId, LenOrigin),
    struct_origin: *const collections.DenseMap(LocalId, [max_summary_fields]LenOrigin),
) LenOrigin {
    return switch (orig) {
        .unknown => .unknown,
        .param_len => |p| if (p < n_cargs) (list_origin.get(GuardedList.at(cargs, p)) orelse .unknown) else .unknown,
        .param_val => |p| if (p < n_cargs) (scalar_origin.get(GuardedList.at(cargs, p)) orelse .unknown) else .unknown,
        .param_field_len => |pf| if (pf.param < n_cargs and pf.field < max_summary_fields)
            (if (struct_origin.get(GuardedList.at(cargs, pf.param))) |sfo| sfo[pf.field] else .unknown)
        else
            .unknown,
    };
}

const DetectedCountedLoop = struct {
    lp: LocalId,
    origin: LenOrigin,
    exit_stmt: CFStmtId,
};

/// Verify a counted append loop (Z3 rule #153):
///   - `lp` starts empty (`len == 0`) on every entry edge outside `j.body`
///   - `ip` starts at `0` on every entry edge outside `j.body`
///   - `j.body` branches on `ip < N` (for loop-invariant `N` with known `scalar_origin`)
///   - Every non-trapping path in the `ip < N` arm performs exactly one `list_append_unsafe`
///     on `lp` and exactly one `+ 1` on `ip` before jumping back to `j.id`.
fn detectCountedAppendLoop(
    store: *const LirStore,
    layouts: *const layout_mod.Store,
    j: anytype,
    all_stmts: *const std.ArrayList(CFStmtId),
    lit_val: *const collections.DenseMap(LocalId, i128),
    empty_list: *const collections.DenseMap(LocalId, void),
    def_count: *const collections.DenseMap(LocalId, u32),
    alias_src: *const collections.DenseMap(LocalId, LocalId),
    scalar_origin: *const collections.DenseMap(LocalId, LenOrigin),
    allocator: Allocator,
) ResourceError!?DetectedCountedLoop {
    const jps = store.getLocalSpan(j.params);
    const n_jps = GuardedList.borrowLen(jps);
    if (n_jps < 2 or n_jps > 8) return null;

    // Collect statements inside `j.body`.
    var in_body = collections.DenseMap(CFStmtId, void).init(allocator);
    defer in_body.deinit();
    var bwork: std.ArrayList(CFStmtId) = .empty;
    defer bwork.deinit(allocator);
    try bwork.append(allocator, j.body);
    while (bwork.pop()) |bsid| {
        if ((try in_body.getOrPut(bsid)).found_existing) continue;
        if (in_body.count() > 256) return null;
        try BodyClone.appendSuccessors(store, &bwork, bsid, allocator);
    }

    const resolveAlias = struct {
        fn get(aliases: *const collections.DenseMap(LocalId, LocalId), defs: *const collections.DenseMap(LocalId, u32), lid: LocalId) LocalId {
            var cur = lid;
            var hops: usize = 0;
            while (hops < 16) : (hops += 1) {
                if ((defs.get(cur) orelse 0) != 1) break;
                cur = aliases.get(cur) orelse break;
            }
            return cur;
        }
    }.get;

    // Find candidate list param `lp` (all external inits empty) and unsigned int param `ip` (all external inits 0).
    var cand_lp: ?LocalId = null;
    var cand_ip: ?LocalId = null;
    for (0..n_jps) |ji| {
        const p = GuardedList.at(jps, ji);
        const play_idx = store.getLocal(p).layout_idx;
        const play = layouts.getLayout(play_idx);
        if (play.tag == .list) {
            var ext_inits: usize = 0;
            var all_empty = true;
            for (all_stmts.items) |sid| {
                if (in_body.contains(sid)) continue;
                const st = store.getCFStmtImmediate(sid).*;
                if (st == .set_local and st.set_local.target == p) {
                    ext_inits += 1;
                    const src = resolveAlias(alias_src, def_count, st.set_local.value);
                    if (!empty_list.contains(src)) all_empty = false;
                }
            }
            if (ext_inits > 0 and all_empty) {
                if (cand_lp != null) return null;
                cand_lp = p;
            }
        } else if (Pass.trackedIntMax(play_idx) != null) {
            var ext_inits: usize = 0;
            var all_zero = true;
            for (all_stmts.items) |sid| {
                if (in_body.contains(sid)) continue;
                const st = store.getCFStmtImmediate(sid).*;
                if (st == .set_local and st.set_local.target == p) {
                    ext_inits += 1;
                    const src = resolveAlias(alias_src, def_count, st.set_local.value);
                    if ((lit_val.get(src) orelse -1) != 0) all_zero = false;
                }
            }
            if (ext_inits > 0 and all_zero) {
                if (cand_ip != null) return null;
                cand_ip = p;
            }
        }
    }
    const lp = cand_lp orelse return null;
    const ip = cand_ip orelse return null;

    // Walk straight-line prefix of `j.body` to find the header `ip < N` switch.
    var cur = j.body;
    var cmp_local: ?LocalId = null;
    var cmp_invert = false;
    var limit_local: ?LocalId = null;
    var header_sw: ?CFStmtId = null;
    var steps: usize = 0;
    while (steps < 16) : (steps += 1) {
        switch (store.getCFStmtImmediate(cur).*) {
            .assign_ref => |ar| {
                if (ar.op.kind == .local) {
                    if (cmp_local != null and ar.op.source == cmp_local.?) cmp_local = ar.target;
                    cur = ar.next;
                } else return null;
            },
            .assign_low_level => |al| {
                const args = store.getLocalSpan(al.args);
                const na = GuardedList.borrowLen(args);
                if (na == 2 and (al.op == .num_is_lt or al.op == .num_is_gte or al.op == .num_is_gt or al.op == .num_is_lte)) {
                    const a0 = resolveAlias(alias_src, def_count, GuardedList.at(args, 0));
                    const a1 = resolveAlias(alias_src, def_count, GuardedList.at(args, 1));
                    if (al.op == .num_is_lt and a0 == ip) {
                        cmp_local = al.target;
                        cmp_invert = false;
                        limit_local = a1;
                    } else if (al.op == .num_is_gt and a1 == ip) {
                        cmp_local = al.target;
                        cmp_invert = false;
                        limit_local = a0;
                    } else if (al.op == .num_is_gte and a0 == ip) {
                        cmp_local = al.target;
                        cmp_invert = true;
                        limit_local = a1;
                    } else if (al.op == .num_is_lte and a1 == ip) {
                        cmp_local = al.target;
                        cmp_invert = true;
                        limit_local = a0;
                    } else return null;
                    cur = al.next;
                } else if (na == 1 and al.op == .bool_not and cmp_local != null and GuardedList.at(args, 0) == cmp_local.?) {
                    cmp_local = al.target;
                    cmp_invert = !cmp_invert;
                    cur = al.next;
                } else if (na == 1 and al.op == .bool_likely and cmp_local != null and GuardedList.at(args, 0) == cmp_local.?) {
                    cmp_local = al.target;
                    cur = al.next;
                } else return null;
            },
            .switch_stmt => {
                header_sw = cur;
                break;
            },
            .init_uninitialized, .assign_literal, .assign_call, .assign_call_erased, .assign_packed_erased_fn, .assign_list, .assign_struct, .assign_tag, .store_struct, .store_tag, .set_local, .dyn, .debug, .expect, .expect_err, .runtime_error, .comptime_exhaustiveness_failed, .incref, .decref, .decref_if_initialized, .free, .arena_enter, .arena_exit, .switch_initialized_payload, .str_match, .str_match_set, .join, .jump, .ret, .crash => return null,
        }
    }
    const sw_id = header_sw orelse return null;
    const lim = limit_local orelse return null;
    const lim_orig = scalar_origin.get(lim) orelse return null;
    if (lim_orig == .unknown) return null;
    // Verify `lim` is never mutated inside `j.body`.
    {
        var bit = in_body.iterator();
        while (bit.next()) |kv| {
            const st = store.getCFStmtImmediate(kv.key_ptr.*).*;
            if (st == .set_local and st.set_local.target == lim) return null;
        }
    }

    const sw = store.getCFStmtImmediate(sw_id).switch_stmt;
    if (cmp_local == null or sw.cond != cmp_local.?) return null;
    const brs = store.getCFSwitchBranches(sw.branches);
    if (GuardedList.borrowLen(brs) != 1) return null;
    const br0 = GuardedList.at(brs, 0);
    if (br0.value != 0 and br0.value != 1) return null;
    const br0_is_true = (br0.value == 1) != cmp_invert;
    const true_arm = if (br0_is_true) br0.body else sw.default_branch;
    const exit_arm = if (br0_is_true) sw.default_branch else br0.body;

    // Walk all non-trapping paths through `true_arm` (including acyclic
    // `join`/`switch_stmt` diamonds such as an inlined `minus_saturated` inside
    // `List.map`): every path must reach `jump j.id` with exactly one
    // `list_append_unsafe` on `lp` and exactly one `+ 1` on `ip`.
    const WalkState = struct {
        lp_cur: LocalId,
        lp_appends: u8,
        lp_written_back: bool,
        ip_cur: LocalId,
        ip_incs: u8,
        ip_written_back: bool,

        fn eql(a: @This(), b: @This()) bool {
            return a.lp_cur == b.lp_cur and
                a.lp_appends == b.lp_appends and
                a.lp_written_back == b.lp_written_back and
                a.ip_cur == b.ip_cur and
                a.ip_incs == b.ip_incs and
                a.ip_written_back == b.ip_written_back;
        }
    };
    const WorkItem = struct { sid: CFStmtId, state: WalkState };

    var inner_joins = collections.DenseMap(JoinPointId, CFStmtId).init(allocator);
    defer inner_joins.deinit();
    var visited_state = collections.DenseMap(CFStmtId, WalkState).init(allocator);
    defer visited_state.deinit();
    var wstack: std.ArrayList(WorkItem) = .empty;
    defer wstack.deinit(allocator);

    try wstack.append(allocator, .{
        .sid = true_arm,
        .state = .{
            .lp_cur = lp,
            .lp_appends = 0,
            .lp_written_back = false,
            .ip_cur = ip,
            .ip_incs = 0,
            .ip_written_back = false,
        },
    });
    var saw_backedge = false;
    var visits: usize = 0;
    while (wstack.pop()) |item| {
        visits += 1;
        if (visits > 192) return null;
        if (visited_state.get(item.sid)) |prev| {
            if (!prev.eql(item.state)) return null;
            continue;
        }
        try visited_state.put(item.sid, item.state);
        var st = item.state;
        switch (store.getCFStmtImmediate(item.sid).*) {
            .jump => |jp| {
                if (jp.target == j.id) {
                    if (st.lp_appends != 1 or !st.lp_written_back or st.ip_incs != 1 or !st.ip_written_back) return null;
                    saw_backedge = true;
                } else if (inner_joins.get(jp.target)) |ibody| {
                    try wstack.append(allocator, .{ .sid = ibody, .state = st });
                } else return null;
            },
            .join => |ij| {
                if (ij.id == j.id) return null;
                try inner_joins.put(ij.id, ij.body);
                try wstack.append(allocator, .{ .sid = ij.remainder, .state = st });
            },
            .switch_stmt => |isw| {
                const ibrs = store.getCFSwitchBranches(isw.branches);
                for (0..GuardedList.borrowLen(ibrs)) |bi| {
                    try wstack.append(allocator, .{ .sid = GuardedList.at(ibrs, bi).body, .state = st });
                }
                try wstack.append(allocator, .{ .sid = isw.default_branch, .state = st });
            },
            .assign_ref => |ar| {
                if (ar.op.kind == .local) {
                    if (ar.op.source == st.lp_cur) st.lp_cur = ar.target;
                    if (ar.op.source == st.ip_cur) st.ip_cur = ar.target;
                }
                try wstack.append(allocator, .{ .sid = ar.next, .state = st });
            },
            .set_local => |sl| {
                if (sl.target == lp) {
                    if (sl.value != st.lp_cur or st.lp_appends != 1) return null;
                    st.lp_written_back = true;
                } else if (sl.target == ip) {
                    if (sl.value != st.ip_cur or st.ip_incs != 1) return null;
                    st.ip_written_back = true;
                }
                try wstack.append(allocator, .{ .sid = sl.next, .state = st });
            },
            .assign_low_level => |al| {
                const args = store.getLocalSpan(al.args);
                const na = GuardedList.borrowLen(args);
                if (al.op == .list_append_unsafe and na >= 2 and GuardedList.at(args, 0) == st.lp_cur) {
                    if (st.lp_appends >= 2) return null;
                    st.lp_cur = al.target;
                    st.lp_appends += 1;
                } else if (isLengthPreservingListOp(al.op) and na >= 1 and GuardedList.at(args, 0) == st.lp_cur) {
                    st.lp_cur = al.target;
                } else if ((al.op == .num_int_add_crash_on_overflow or al.op == .num_int_add_proven_cannot_overflow or al.op == .num_int_add_wrap) and na == 2) {
                    const a0 = GuardedList.at(args, 0);
                    const a1 = GuardedList.at(args, 1);
                    const r0 = resolveAlias(alias_src, def_count, a0);
                    const r1 = resolveAlias(alias_src, def_count, a1);
                    if ((a0 == st.ip_cur and (lit_val.get(r1) orelse 0) == 1) or
                        (a1 == st.ip_cur and (lit_val.get(r0) orelse 0) == 1))
                    {
                        if (st.ip_incs >= 2) return null;
                        st.ip_cur = al.target;
                        st.ip_incs += 1;
                    }
                }
                try wstack.append(allocator, .{ .sid = al.next, .state = st });
            },
            inline .assign_literal, .assign_call, .assign_call_erased, .assign_packed_erased_fn, .assign_list, .assign_struct, .assign_tag, .store_struct, .store_tag, .init_uninitialized, .incref, .decref, .decref_if_initialized, .free, .arena_enter, .arena_exit, .debug, .expect, .dyn => |s| {
                try wstack.append(allocator, .{ .sid = s.next, .state = st });
            },
            .crash, .runtime_error, .comptime_exhaustiveness_failed => {},
            .ret, .switch_initialized_payload, .str_match, .str_match_set, .expect_err => return null,
        }
    }
    if (saw_backedge) {
        return .{ .lp = lp, .origin = lim_orig, .exit_stmt = exit_arm };
    }
    return null;
}

/// `run`, reporting the deterministic work every procedure cost together.
pub fn runWithStats(store: *LirStore, layouts: *const layout_mod.Store) ResourceError!WorkStats {
    var total: WorkStats = .{};
    var summaries = try computeProcSummaries(store, layouts, store.allocator);
    defer summaries.deinit(store.allocator);
    var analysis = BodyClone.AnalysisScratch.init(store.allocator);
    defer analysis.deinit();
    var joins = BodyClone.JoinParamIndex.init(store.allocator);
    defer joins.deinit();
    joins.next_join_point = BodyClone.firstFreshJoinPoint(store);
    var pass = Pass.init(store.allocator);
    defer pass.deinit();
    pass.attach(store, layouts, &analysis, &joins, &summaries);

    const proc_count = store.procSpecCount();
    var proc_index: usize = 0;
    while (proc_index < proc_count) : (proc_index += 1) {
        const proc_id: LIR.LirProcSpecId = @fromBackingInt(@intCast(proc_index));
        try pass.transformProc(proc_id);
        reportWork(store, proc_id, pass.work);
        total.add(pass.work);
    }
    return total;
}

/// Prove one procedure with task-local scratch; rewritten LIR stays in the store.
pub fn runProc(store: *LirStore, layouts: *const layout_mod.Store, proc_id: LIR.LirProcSpecId, scratch_allocator: Allocator) ResourceError!void {
    var analysis = BodyClone.AnalysisScratch.init(scratch_allocator);
    defer analysis.deinit();
    var joins = BodyClone.JoinParamIndex.init(scratch_allocator);
    defer joins.deinit();
    joins.next_join_point = BodyClone.firstFreshJoinPoint(store);
    var lane = LaneScratch.init(scratch_allocator);
    defer lane.deinit();
    _ = try runProcWithScratch(store, layouts, proc_id, &lane, &analysis, &joins);
}

/// Proof storage one executor lane retains across procedures: every map,
/// list and scratch object of the prover keeps its capacity, and only empty
/// storage survives a procedure.
pub const LaneScratch = struct {
    pass: Pass,

    pub fn init(allocator: Allocator) LaneScratch {
        return .{ .pass = Pass.init(allocator) };
    }

    pub fn deinit(self: *LaneScratch) void {
        self.pass.deinit();
    }
};

/// Retain counting and traversal capacity across procedures and proof rounds.
/// Joins split by Bool-flag threading take their identities from `joins`,
/// which the caller starts above every join id in the store: a join nested in
/// a body the prover never enters still occupies its id. Returns the
/// deterministic work the procedure cost.
pub fn runProcWithScratch(store: *LirStore, layouts: *const layout_mod.Store, proc_id: LIR.LirProcSpecId, lane: *LaneScratch, analysis: *BodyClone.AnalysisScratch, joins: *BodyClone.JoinParamIndex) ResourceError!WorkStats {
    return runProcWithScratchAndSummaries(store, layouts, proc_id, lane, analysis, joins, null);
}

/// `runProcWithScratch`, also consuming read-only whole-program interprocedural
/// list-length summaries computed before the parallel range-proof pass.
pub fn runProcWithScratchAndSummaries(
    store: *LirStore,
    layouts: *const layout_mod.Store,
    proc_id: LIR.LirProcSpecId,
    lane: *LaneScratch,
    analysis: *BodyClone.AnalysisScratch,
    joins: *BodyClone.JoinParamIndex,
    summaries: ?*const ProcSummaryTable,
) ResourceError!WorkStats {
    const pass = &lane.pass;
    pass.attach(store, layouts, analysis, joins, summaries);
    defer pass.release();
    try pass.transformProc(proc_id);
    return pass.work;
}

/// Deterministic work counts for one procedure, or summed over several:
/// what the proof cost and what it did, independent of elapsed time. Tests
/// read them, and `ROC_RANGE_PROVE_STATS` prints them per procedure.
pub const WorkStats = struct {
    /// Proof rounds, and the rounds among them that threaded Bool joins
    /// instead of walking.
    rounds: usize = 0,
    thread_rounds: usize = 0,
    /// Times the proof started over after guarding a loop or withdrawing a
    /// guard.
    restarts: usize = 0,
    /// Loop guards made, and the ones among them withdrawn.
    guards: usize = 0,
    guards_withdrawn: usize = 0,
    /// Undecided checks examined for a hoisted test, and the fact-graph
    /// walks made looking for one.
    demand_queries: usize = 0,
    demand_walks: usize = 0,
    /// Loop-invariant candidates admitted as pending assumptions, and the
    /// assumptions that verified and that died.
    invariant_candidates: usize = 0,
    invariants_verified: usize = 0,
    invariants_died: usize = 0,
    /// Regions walked and statements modeled.
    regions: usize = 0,
    statements: usize = 0,
    /// Slack walks, and the roots they took off their worklists.
    walks: usize = 0,
    walk_roots: usize = 0,
    /// Sum refreshes, the sums they stated, the roots and facts their
    /// closures gathered, the passes they ran, and the fact and sum
    /// relaxations in those passes.
    refreshes: usize = 0,
    refresh_sums: usize = 0,
    closure_roots: usize = 0,
    closure_facts: usize = 0,
    closure_passes: usize = 0,
    closure_relaxations: usize = 0,
    /// Sum refreshes that stopped at the pass cap with bounds still moving.
    capped_refreshes: usize = 0,

    /// Add another procedure's counts to these.
    pub fn add(self: *WorkStats, other: WorkStats) void {
        inline for (@typeInfo(WorkStats).@"struct".field_names) |name| {
            @field(self, name) += @field(other, name);
        }
    }
};

/// Print what proving procedure `proc_id` cost when `ROC_RANGE_PROVE_STATS`
/// is set. `store` is the program's store, which holds the debug names the
/// lowering recorded: the store a procedure is proved in is a rewrite shard
/// that carries none. A procedure the compiler generated has no source name.
pub fn reportWork(store: *const LirStore, proc_id: LIR.LirProcSpecId, work: WorkStats) void {
    if (!dev_diagnostics.isSet(.range_prove_stats)) return;
    std.debug.print("range-prove-stats: p{d} {s}", .{ @backingInt(proc_id), store.procDebugName(proc_id) orelse "<unnamed>" });
    inline for (@typeInfo(WorkStats).@"struct".field_names) |name| {
        std.debug.print(" {s}={d}", .{ name, @field(work, name) });
    }
    std.debug.print("\n", .{});
}

/// One pending statement of `scanJoinNesting`, with the join whose body
/// lexically contains it.
const NestingItem = struct { stmt: CFStmtId, join: ?JoinPointId };

/// The node a struct root's field read resolves to, and whether the field
/// holds a tracked integer: only those meet as scalars at a merge. A list
/// field keeps its value's length term and must not be replaced by a met
/// scalar.
const FieldValue = struct { node: NodeId, int: bool };

/// A map over pairs of a dense `Primary` id and a `u32` whose primary id
/// pairs with only a few second keys (a join's parameters, a struct root's
/// fields). The primary id indexes a dense column of chain heads, and each
/// chain threads that id's entries through one shared node list, so a lookup
/// reads a column slot and walks a few nodes, iteration visits entries in
/// insertion order, and clearing is proportional to the live entries.
fn PairMap(comptime Primary: type, comptime V: type) type {
    return struct {
        const Self = @This();
        const Entry = struct { primary: Primary, second: u32, value: V, next: collections.OptionalU32 };

        heads: collections.DenseMap(Primary, u32),
        nodes: std.ArrayList(Entry) = .empty,

        const GetOrPutResult = struct { value_ptr: *V, found_existing: bool };

        fn init(allocator: Allocator) Self {
            return .{ .heads = collections.DenseMap(Primary, u32).init(allocator) };
        }

        fn deinit(self: *Self) void {
            self.nodes.deinit(self.heads.allocator);
            self.heads.deinit();
        }

        fn clearRetainingCapacity(self: *Self) void {
            self.heads.clearRetainingCapacity();
            self.nodes.clearRetainingCapacity();
        }

        fn find(self: *const Self, primary: Primary, second: u32) ?u32 {
            var next = self.heads.get(primary);
            while (next) |index| {
                const node = &self.nodes.items[index];
                if (node.second == second) return index;
                next = node.next.get();
            }
            return null;
        }

        fn get(self: *const Self, primary: Primary, second: u32) ?V {
            const index = self.find(primary, second) orelse return null;
            return self.nodes.items[index].value;
        }

        fn getPtr(self: *Self, primary: Primary, second: u32) ?*V {
            const index = self.find(primary, second) orelse return null;
            return &self.nodes.items[index].value;
        }

        fn contains(self: *const Self, primary: Primary, second: u32) bool {
            return self.find(primary, second) != null;
        }

        /// The entry for the pair, appending one with an undefined value
        /// when absent. The pointer is valid until the next insertion.
        fn getOrPut(self: *Self, primary: Primary, second: u32) ResourceError!GetOrPutResult {
            if (self.find(primary, second)) |index| return .{ .value_ptr = &self.nodes.items[index].value, .found_existing = true };
            // A later entry's `next` stores this index plus one.
            if (std.math.cast(u32, self.nodes.items.len + 1) == null) return error.OutOfMemory;
            try self.nodes.ensureUnusedCapacity(self.heads.allocator, 1);
            const head = try self.heads.getOrPut(primary);
            const index: u32 = @intCast(self.nodes.items.len);
            self.nodes.appendAssumeCapacity(.{
                .primary = primary,
                .second = second,
                .value = undefined,
                .next = if (head.found_existing) .some(head.value_ptr.*) else .none,
            });
            head.value_ptr.* = index;
            return .{ .value_ptr = &self.nodes.items[index].value, .found_existing = false };
        }

        fn put(self: *Self, primary: Primary, second: u32, value: V) ResourceError!void {
            (try self.getOrPut(primary, second)).value_ptr.* = value;
        }

        /// Every entry's value, in insertion order.
        fn values(self: *Self) ValueIterator {
            return .{ .nodes = self.nodes.items };
        }

        const ValueIterator = struct {
            nodes: []Entry,
            index: usize = 0,

            fn next(self: *ValueIterator) ?*V {
                if (self.index >= self.nodes.len) return null;
                self.index += 1;
                return &self.nodes[self.index - 1].value;
            }
        };
    };
}

/// Identifier of one symbolic value node.
const NodeId = u32;

test "range prove ordered procedure runs match whole-store constant arithmetic and no-op" {
    const testing = std.testing;
    for ([_]bool{ false, true }) |procedure_local| {
        var store = LirStore.init(testing.allocator);
        defer store.deinit();
        var layouts = try layout_mod.Store.init(testing.allocator, .u64);
        defer layouts.deinit();
        const lhs = try store.addLocal(.{ .layout_idx = .u64 });
        const rhs = try store.addLocal(.{ .layout_idx = .u64 });
        const result = try store.addLocal(.{ .layout_idx = .u64 });
        const done = try store.addCFStmt(.{ .ret = .{ .value = result } }, .test_fixture);
        const add = try store.addCFStmt(.{ .assign_low_level = .{
            .target = result,
            .op = .num_int_add_crash_on_overflow,
            .rc_effect = try store.addRcEffect(.none()),
            .args = try store.addLocalSpan(&.{ lhs, rhs }),
            .next = done,
        } }, .test_fixture);
        const right = try store.addCFStmt(.{ .assign_literal = .{
            .target = rhs,
            .value = .{ .i64_literal = .{ .value = 2, .layout_idx = .u64 } },
            .next = add,
        } }, .test_fixture);
        const body = try store.addCFStmt(.{ .assign_literal = .{
            .target = lhs,
            .value = .{ .i64_literal = .{ .value = 1, .layout_idx = .u64 } },
            .next = right,
        } }, .test_fixture);
        _ = try store.addProcSpec(.{
            .identity = LIR.ProcIdentity.forTest(@intCast(store.procSpecCount())),
            .name = store.freshSyntheticSymbol(),
            .args = .empty(),
            .body = .some(body),
            .ret_layout = .u64,
        }, .none);
        const arg = try store.addLocal(.{ .layout_idx = .u64 });
        const noop_body = try store.addCFStmt(.{ .ret = .{ .value = arg } }, .test_fixture);
        const noop = try store.addProcSpec(.{
            .identity = LIR.ProcIdentity.forTest(@intCast(store.procSpecCount())),
            .name = store.freshSyntheticSymbol(),
            .args = try store.addLocalSpan(&.{arg}),
            .body = .some(noop_body),
            .ret_layout = .u64,
        }, .none);
        if (procedure_local) {
            for (0..store.procSpecCount()) |index| {
                var scratch = collections.SingleThreadArena.init(testing.allocator);
                defer scratch.deinit();
                try runProc(&store, &layouts, @fromBackingInt(@intCast(index)), scratch.allocator());
            }
        } else {
            try run(&store, &layouts);
        }
        try testing.expectEqual(.num_int_add_proven_cannot_overflow, store.getCFStmtImmediate(add).assign_low_level.op);
        try testing.expectEqual(noop_body, store.getProcSpecImmediate(noop).body.get().?);
        try testing.expectEqual(arg, store.getCFStmtImmediate(noop_body).ret.value);
    }
}

test "range prove retargets jumps inside unreached join bodies when threading a Bool join" {
    const testing = std.testing;
    var store = LirStore.init(testing.allocator);
    defer store.deinit();
    var layouts = try layout_mod.Store.init(testing.allocator, .u64);
    defer layouts.deinit();
    const flag = try store.addLocal(.{ .layout_idx = .bool });
    const result = try store.addLocal(.{ .layout_idx = .u64 });
    var fixture_join_ids = BodyClone.JoinParamIndex.init(testing.allocator);
    defer fixture_join_ids.deinit();
    const bool_join = fixture_join_ids.freshJoinPoint();
    const unreached_join = fixture_join_ids.freshJoinPoint();

    // join 0(flag) = switch flag { 1 => ret, _ => ret }
    const ret_true = try store.addCFStmt(.{ .ret = .{ .value = result } }, .test_fixture);
    const ret_false = try store.addCFStmt(.{ .ret = .{ .value = result } }, .test_fixture);
    const bool_body = try store.addCFStmt(.{ .switch_stmt = .{
        .cond = flag,
        .branches = try store.addCFSwitchBranches(&.{.{ .value = 1, .body = ret_true }}),
        .default_branch = ret_false,
    } }, .test_fixture);
    // join 1() has no jump to it, so the prescan never scans its body.
    const unreached_jump = try store.addCFStmt(.{ .jump = .{ .target = bool_join } }, .test_fixture);
    const reached_jump = try store.addCFStmt(.{ .jump = .{ .target = bool_join } }, .test_fixture);
    const unreached = try store.addCFStmt(.{ .join = .{
        .id = unreached_join,
        .params = try store.addLocalSpan(&.{}),
        .body = unreached_jump,
        .remainder = reached_jump,
    } }, .test_fixture);
    const set_result = try store.addCFStmt(.{ .assign_literal = .{
        .target = result,
        .value = .{ .i64_literal = .{ .value = 0, .layout_idx = .u64 } },
        .next = unreached,
    } }, .test_fixture);
    const body = try store.addCFStmt(.{ .join = .{
        .id = bool_join,
        .params = try store.addLocalSpan(&.{flag}),
        .body = bool_body,
        .remainder = set_result,
    } }, .test_fixture);
    const proc = try store.addProcSpec(.{
        .identity = LIR.ProcIdentity.forTest(0),
        .name = store.freshSyntheticSymbol(),
        .args = try store.addLocalSpan(&.{flag}),
        .body = .some(body),
        .ret_layout = .u64,
    }, .none);

    var scratch = collections.SingleThreadArena.init(testing.allocator);
    defer scratch.deinit();
    try runProc(&store, &layouts, proc, scratch.allocator());

    var join_ids = collections.DenseMap(LIR.JoinPointId, void).init(testing.allocator);
    defer join_ids.deinit();
    var jump_targets = std.ArrayList(LIR.JoinPointId).empty;
    defer jump_targets.deinit(testing.allocator);
    var walk = try BodyClone.ReachableStmts.initWithAllocator(&store, store.getProcSpecImmediate(proc).body.get().?, testing.allocator);
    defer walk.deinit();
    while (try walk.next()) |stmt| {
        const cf = store.getCFStmt(stmt);
        if (cf == .join) try join_ids.put(cf.join.id, {});
        if (cf == .jump) try jump_targets.append(testing.allocator, cf.jump.target);
    }
    try testing.expect(!join_ids.contains(bool_join));
    for (jump_targets.items) |target| try testing.expect(join_ids.contains(target));
}

test "range prove gives threaded Bool joins identities unused by joins in unreached bodies" {
    const testing = std.testing;
    var store = LirStore.init(testing.allocator);
    defer store.deinit();
    var layouts = try layout_mod.Store.init(testing.allocator, .u64);
    defer layouts.deinit();
    const flag = try store.addLocal(.{ .layout_idx = .bool });
    const result = try store.addLocal(.{ .layout_idx = .u64 });
    var fixture_join_ids = BodyClone.JoinParamIndex.init(testing.allocator);
    defer fixture_join_ids.deinit();
    const bool_join = fixture_join_ids.freshJoinPoint();
    const unreached_join = fixture_join_ids.freshJoinPoint();
    // The highest id lives where the prescan never looks: inside the body of
    // a join nothing jumps to. The split joins must not reuse it.
    const nested_join = fixture_join_ids.freshJoinPoint();

    // join 0(flag) = switch flag { 1 => ret, _ => ret }
    const ret_true = try store.addCFStmt(.{ .ret = .{ .value = result } }, .test_fixture);
    const ret_false = try store.addCFStmt(.{ .ret = .{ .value = result } }, .test_fixture);
    const bool_body = try store.addCFStmt(.{ .switch_stmt = .{
        .cond = flag,
        .branches = try store.addCFSwitchBranches(&.{.{ .value = 1, .body = ret_true }}),
        .default_branch = ret_false,
    } }, .test_fixture);
    // join 1() = (join 2() = ret in jump 0), with no jump to join 1.
    const nested_body = try store.addCFStmt(.{ .ret = .{ .value = result } }, .test_fixture);
    const nested_remainder = try store.addCFStmt(.{ .jump = .{ .target = bool_join } }, .test_fixture);
    const nested = try store.addCFStmt(.{ .join = .{
        .id = nested_join,
        .params = try store.addLocalSpan(&.{}),
        .body = nested_body,
        .remainder = nested_remainder,
    } }, .test_fixture);
    const reached_jump = try store.addCFStmt(.{ .jump = .{ .target = bool_join } }, .test_fixture);
    const unreached = try store.addCFStmt(.{ .join = .{
        .id = unreached_join,
        .params = try store.addLocalSpan(&.{}),
        .body = nested,
        .remainder = reached_jump,
    } }, .test_fixture);
    const set_result = try store.addCFStmt(.{ .assign_literal = .{
        .target = result,
        .value = .{ .i64_literal = .{ .value = 0, .layout_idx = .u64 } },
        .next = unreached,
    } }, .test_fixture);
    const body = try store.addCFStmt(.{ .join = .{
        .id = bool_join,
        .params = try store.addLocalSpan(&.{flag}),
        .body = bool_body,
        .remainder = set_result,
    } }, .test_fixture);
    const proc = try store.addProcSpec(.{
        .identity = LIR.ProcIdentity.forTest(0),
        .name = store.freshSyntheticSymbol(),
        .args = try store.addLocalSpan(&.{flag}),
        .body = .some(body),
        .ret_layout = .u64,
    }, .none);

    var scratch = std.heap.ArenaAllocator.init(testing.allocator);
    defer scratch.deinit();
    try runProc(&store, &layouts, proc, scratch.allocator());

    // The bool join was split, and every join in the procedure, entered or
    // not, has its own identity.
    var join_ids = collections.DenseMap(LIR.JoinPointId, CFStmtId).init(testing.allocator);
    defer join_ids.deinit();
    var walk = try BodyClone.ReachableStmts.initWithAllocator(&store, store.getProcSpecImmediate(proc).body.get().?, testing.allocator);
    defer walk.deinit();
    while (try walk.next()) |stmt| {
        const cf = store.getCFStmt(stmt);
        if (cf != .join) continue;
        const entry = try join_ids.getOrPut(cf.join.id);
        if (entry.found_existing) try testing.expectEqual(entry.value_ptr.*, stmt);
        entry.value_ptr.* = stmt;
    }
    try testing.expect(!join_ids.contains(bool_join));
    try testing.expect(join_ids.contains(nested_join));
}

// A short-circuit condition's constant arm writes its Bool as a literal
// when the constant comes back from compile-time evaluation, and as a tag
// when it is lowered in place. Either form is the discriminant, so the
// threaded jump site that wrote a literal folds to a direct jump, and the
// arm it chose is the one control reaches.
test "range prove folds a threaded Bool join site that wrote the parameter as a literal" {
    const testing = std.testing;
    var store = LirStore.init(testing.allocator);
    defer store.deinit();
    var layouts = try layout_mod.Store.init(testing.allocator, .u64);
    defer layouts.deinit();
    const flag = try store.addLocal(.{ .layout_idx = .bool });
    const written = try store.addLocal(.{ .layout_idx = .bool });
    const one = try store.addLocal(.{ .layout_idx = .u64 });
    const zero = try store.addLocal(.{ .layout_idx = .u64 });
    var fixture_join_ids = BodyClone.JoinParamIndex.init(testing.allocator);
    defer fixture_join_ids.deinit();
    const bool_join = fixture_join_ids.freshJoinPoint();

    // join 0(flag) = switch flag { 1 => ret one, _ => ret zero }
    const ret_true = try store.addCFStmt(.{ .ret = .{ .value = one } }, .test_fixture);
    const ret_false = try store.addCFStmt(.{ .ret = .{ .value = zero } }, .test_fixture);
    const bool_body = try store.addCFStmt(.{ .switch_stmt = .{
        .cond = flag,
        .branches = try store.addCFSwitchBranches(&.{.{ .value = 1, .body = ret_true }}),
        .default_branch = ret_false,
    } }, .test_fixture);
    // written = literal 1 : Bool; flag := written; jump 0
    const jump = try store.addCFStmt(.{ .jump = .{ .target = bool_join } }, .test_fixture);
    const set_flag = try store.addCFStmt(.{ .set_local = .{
        .target = flag,
        .value = written,
        .mode = .initialize_join_param,
        .next = jump,
    } }, .test_fixture);
    const set_written = try store.addCFStmt(.{ .assign_literal = .{
        .target = written,
        .value = .{ .i128_literal = try store.addStmtRow(LIR.I128Literal, .{ .value = 1, .layout_idx = .bool }) },
        .next = set_flag,
    } }, .test_fixture);
    const set_zero = try store.addCFStmt(.{ .assign_literal = .{
        .target = zero,
        .value = .{ .i64_literal = .{ .value = 0, .layout_idx = .u64 } },
        .next = set_written,
    } }, .test_fixture);
    const set_one = try store.addCFStmt(.{ .assign_literal = .{
        .target = one,
        .value = .{ .i64_literal = .{ .value = 1, .layout_idx = .u64 } },
        .next = set_zero,
    } }, .test_fixture);
    const body = try store.addCFStmt(.{ .join = .{
        .id = bool_join,
        .params = try store.addLocalSpan(&.{flag}),
        .body = bool_body,
        .remainder = set_one,
    } }, .test_fixture);
    const proc = try store.addProcSpec(.{
        .identity = LIR.ProcIdentity.forTest(0),
        .name = store.freshSyntheticSymbol(),
        .args = try store.addLocalSpan(&.{}),
        .body = .some(body),
        .ret_layout = .u64,
    }, .none);

    var scratch = collections.SingleThreadArena.init(testing.allocator);
    defer scratch.deinit();
    try runProc(&store, &layouts, proc, scratch.allocator());

    // No switch survives, and the one jump left is the threaded site's,
    // targeting the join whose body is the true arm.
    var switches: usize = 0;
    var jump_targets = std.ArrayList(LIR.JoinPointId).empty;
    defer jump_targets.deinit(testing.allocator);
    var join_bodies = collections.DenseMap(LIR.JoinPointId, CFStmtId).init(testing.allocator);
    defer join_bodies.deinit();
    var walk = try BodyClone.ReachableStmts.initWithAllocator(&store, store.getProcSpecImmediate(proc).body.get().?, testing.allocator);
    defer walk.deinit();
    while (try walk.next()) |stmt| {
        const cf = store.getCFStmt(stmt);
        if (cf == .switch_stmt) switches += 1;
        if (cf == .jump) try jump_targets.append(testing.allocator, cf.jump.target);
        if (cf == .join) try join_bodies.put(cf.join.id, cf.join.body);
    }
    try testing.expectEqual(@as(usize, 0), switches);
    try testing.expectEqual(@as(usize, 1), jump_targets.items.len);
    const chosen = store.getCFStmt(join_bodies.get(jump_targets.items[0]).?);
    try testing.expect(chosen == .ret);
    try testing.expectEqual(one, chosen.ret.value);
}

// A loop's `break`s share the statement after the loop, so a join declared for
// one `break`'s value and another `break` that writes the result both enter it.
// A literal written on that path says nothing about the join's own jump.
test "range prove keeps a join body's arms when another path arrives at it with a literal" {
    const testing = std.testing;
    var store = LirStore.init(testing.allocator);
    defer store.deinit();
    var layouts = try layout_mod.Store.init(testing.allocator, .u64);
    defer layouts.deinit();
    const input = try store.addLocal(.{ .layout_idx = .bool });
    const flag = try store.addLocal(.{ .layout_idx = .bool });
    const copy = try store.addLocal(.{ .layout_idx = .bool });
    const one = try store.addLocal(.{ .layout_idx = .u64 });
    const zero = try store.addLocal(.{ .layout_idx = .u64 });
    var fixture_join_ids = BodyClone.JoinParamIndex.init(testing.allocator);
    defer fixture_join_ids.deinit();
    const arrival_join = fixture_join_ids.freshJoinPoint();
    const result_join = fixture_join_ids.freshJoinPoint();

    // consumer = copy = flag; switch copy { 1 => ret one, _ => ret zero }
    const ret_true = try store.addCFStmt(.{ .ret = .{ .value = one } }, .test_fixture);
    const ret_false = try store.addCFStmt(.{ .ret = .{ .value = zero } }, .test_fixture);
    const consumer_switch = try store.addCFStmt(.{ .switch_stmt = .{
        .cond = copy,
        .branches = try store.addCFSwitchBranches(&.{.{ .value = 1, .body = ret_true }}),
        .default_branch = ret_false,
    } }, .test_fixture);
    const consumer = try store.addCFStmt(.{ .assign_ref = .{
        .target = copy,
        .op = .{ .kind = .local, .source = flag },
        .next = consumer_switch,
    } }, .test_fixture);
    // arrival = flag = literal 0; consumer
    const arrival = try store.addCFStmt(.{ .assign_literal = .{
        .target = flag,
        .value = .{ .i128_literal = try store.addStmtRow(LIR.I128Literal, .{ .value = 0, .layout_idx = .bool }) },
        .next = consumer,
    } }, .test_fixture);
    // switch input { 1 => flag := input; jump result, _ => jump arrival }
    const jump_result = try store.addCFStmt(.{ .jump = .{ .target = result_join } }, .test_fixture);
    const write_flag = try store.addCFStmt(.{ .set_local = .{
        .target = flag,
        .value = input,
        .mode = .initialize_join_param,
        .next = jump_result,
    } }, .test_fixture);
    const jump_arrival = try store.addCFStmt(.{ .jump = .{ .target = arrival_join } }, .test_fixture);
    const dispatch = try store.addCFStmt(.{ .switch_stmt = .{
        .cond = input,
        .branches = try store.addCFSwitchBranches(&.{.{ .value = 1, .body = write_flag }}),
        .default_branch = jump_arrival,
    } }, .test_fixture);
    const inner = try store.addCFStmt(.{ .join = .{
        .id = result_join,
        .params = try store.addLocalSpan(&.{flag}),
        .body = consumer,
        .remainder = dispatch,
    } }, .test_fixture);
    const outer = try store.addCFStmt(.{ .join = .{
        .id = arrival_join,
        .params = try store.addLocalSpan(&.{}),
        .body = arrival,
        .remainder = inner,
    } }, .test_fixture);
    const set_zero = try store.addCFStmt(.{ .assign_literal = .{
        .target = zero,
        .value = .{ .i64_literal = .{ .value = 0, .layout_idx = .u64 } },
        .next = outer,
    } }, .test_fixture);
    const set_one = try store.addCFStmt(.{ .assign_literal = .{
        .target = one,
        .value = .{ .i64_literal = .{ .value = 1, .layout_idx = .u64 } },
        .next = set_zero,
    } }, .test_fixture);
    const proc = try store.addProcSpec(.{
        .identity = LIR.ProcIdentity.forTest(0),
        .name = store.freshSyntheticSymbol(),
        .args = try store.addLocalSpan(&.{input}),
        .body = .some(set_one),
        .ret_layout = .u64,
    }, .none);

    var scratch = collections.SingleThreadArena.init(testing.allocator);
    defer scratch.deinit();
    try runProc(&store, &layouts, proc, scratch.allocator());

    var returns_one = false;
    var returns_zero = false;
    var walk = try BodyClone.ReachableStmts.initWithAllocator(&store, store.getProcSpecImmediate(proc).body.get().?, testing.allocator);
    defer walk.deinit();
    while (try walk.next()) |stmt| {
        const cf = store.getCFStmt(stmt);
        if (cf != .ret) continue;
        returns_one = returns_one or cf.ret.value == one;
        returns_zero = returns_zero or cf.ret.value == zero;
    }
    try testing.expect(returns_one);
    try testing.expect(returns_zero);
}

// A loop's `break`s share the statement after the loop, so the joins declared
// for two `break`s' values share a body. A literal one join's only jump writes
// says nothing about the other join's.
test "range prove keeps a body's arms when two joins share it" {
    const testing = std.testing;
    var store = LirStore.init(testing.allocator);
    defer store.deinit();
    var layouts = try layout_mod.Store.init(testing.allocator, .u64);
    defer layouts.deinit();
    const input = try store.addLocal(.{ .layout_idx = .bool });
    const unknown = try store.addLocal(.{ .layout_idx = .bool });
    const flag = try store.addLocal(.{ .layout_idx = .bool });
    const copy = try store.addLocal(.{ .layout_idx = .bool });
    const one = try store.addLocal(.{ .layout_idx = .u64 });
    const zero = try store.addLocal(.{ .layout_idx = .u64 });
    var fixture_join_ids = BodyClone.JoinParamIndex.init(testing.allocator);
    defer fixture_join_ids.deinit();
    const literal_join = fixture_join_ids.freshJoinPoint();
    const unknown_join = fixture_join_ids.freshJoinPoint();

    // consumer = copy = flag; switch copy { 1 => ret one, _ => ret zero }
    const ret_true = try store.addCFStmt(.{ .ret = .{ .value = one } }, .test_fixture);
    const ret_false = try store.addCFStmt(.{ .ret = .{ .value = zero } }, .test_fixture);
    const consumer_switch = try store.addCFStmt(.{ .switch_stmt = .{
        .cond = copy,
        .branches = try store.addCFSwitchBranches(&.{.{ .value = 1, .body = ret_true }}),
        .default_branch = ret_false,
    } }, .test_fixture);
    const consumer = try store.addCFStmt(.{ .assign_ref = .{
        .target = copy,
        .op = .{ .kind = .local, .source = flag },
        .next = consumer_switch,
    } }, .test_fixture);
    // switch input { 1 => flag = literal 0; jump literal, _ => flag := unknown; jump unknown }
    const jump_unknown = try store.addCFStmt(.{ .jump = .{ .target = unknown_join } }, .test_fixture);
    const write_unknown = try store.addCFStmt(.{ .set_local = .{
        .target = flag,
        .value = unknown,
        .mode = .initialize_join_param,
        .next = jump_unknown,
    } }, .test_fixture);
    const jump_literal = try store.addCFStmt(.{ .jump = .{ .target = literal_join } }, .test_fixture);
    const write_literal = try store.addCFStmt(.{ .assign_literal = .{
        .target = flag,
        .value = .{ .i128_literal = try store.addStmtRow(LIR.I128Literal, .{ .value = 0, .layout_idx = .bool }) },
        .next = jump_literal,
    } }, .test_fixture);
    const dispatch = try store.addCFStmt(.{ .switch_stmt = .{
        .cond = input,
        .branches = try store.addCFSwitchBranches(&.{.{ .value = 1, .body = write_literal }}),
        .default_branch = write_unknown,
    } }, .test_fixture);
    const inner = try store.addCFStmt(.{ .join = .{
        .id = literal_join,
        .params = try store.addLocalSpan(&.{flag}),
        .body = consumer,
        .remainder = dispatch,
    } }, .test_fixture);
    const outer = try store.addCFStmt(.{ .join = .{
        .id = unknown_join,
        .params = try store.addLocalSpan(&.{flag}),
        .body = consumer,
        .remainder = inner,
    } }, .test_fixture);
    const set_zero = try store.addCFStmt(.{ .assign_literal = .{
        .target = zero,
        .value = .{ .i64_literal = .{ .value = 0, .layout_idx = .u64 } },
        .next = outer,
    } }, .test_fixture);
    const set_one = try store.addCFStmt(.{ .assign_literal = .{
        .target = one,
        .value = .{ .i64_literal = .{ .value = 1, .layout_idx = .u64 } },
        .next = set_zero,
    } }, .test_fixture);
    const proc = try store.addProcSpec(.{
        .identity = LIR.ProcIdentity.forTest(0),
        .name = store.freshSyntheticSymbol(),
        .args = try store.addLocalSpan(&.{ input, unknown }),
        .body = .some(set_one),
        .ret_layout = .u64,
    }, .none);

    var scratch = collections.SingleThreadArena.init(testing.allocator);
    defer scratch.deinit();
    try runProc(&store, &layouts, proc, scratch.allocator());

    var returns_one = false;
    var returns_zero = false;
    var walk = try BodyClone.ReachableStmts.initWithAllocator(&store, store.getProcSpecImmediate(proc).body.get().?, testing.allocator);
    defer walk.deinit();
    while (try walk.next()) |stmt| {
        const cf = store.getCFStmt(stmt);
        if (cf != .ret) continue;
        returns_one = returns_one or cf.ret.value == one;
        returns_zero = returns_zero or cf.ret.value == zero;
    }
    try testing.expect(returns_one);
    try testing.expect(returns_zero);
}

test "range prove reads a static list of copies' stated item count as its length" {
    const testing = std.testing;
    // `list = static s0; n = list_len(list); switch 512 < n { 1 => ret one, _ => ret zero }`:
    // the test folds when the read states the item count, and stays when it does not.
    for ([_]?u64{ 513, null }) |list_len| {
        var store = LirStore.init(testing.allocator);
        defer store.deinit();
        var layouts = try layout_mod.Store.init(testing.allocator, .u64);
        defer layouts.deinit();
        const list = try store.addLocal(.{ .layout_idx = try layouts.insertList(.u32) });
        const len = try store.addLocal(.{ .layout_idx = .u64 });
        const last = try store.addLocal(.{ .layout_idx = .u64 });
        const in_range = try store.addLocal(.{ .layout_idx = .bool });
        const one = try store.addLocal(.{ .layout_idx = .u64 });
        const zero = try store.addLocal(.{ .layout_idx = .u64 });
        const ret_one = try store.addCFStmt(.{ .ret = .{ .value = one } }, .test_fixture);
        const ret_zero = try store.addCFStmt(.{ .ret = .{ .value = zero } }, .test_fixture);
        const test_switch = try store.addCFStmt(.{ .switch_stmt = .{
            .cond = in_range,
            .branches = try store.addCFSwitchBranches(&.{.{ .value = 1, .body = ret_one }}),
            .default_branch = ret_zero,
        } }, .test_fixture);
        const compare = try store.addCFStmt(.{ .assign_low_level = .{
            .target = in_range,
            .op = .num_is_lt,
            .rc_effect = try store.addRcEffect(.none()),
            .args = try store.addLocalSpan(&.{ last, len }),
            .next = test_switch,
        } }, .test_fixture);
        const set_zero = try store.addCFStmt(.{ .assign_literal = .{
            .target = zero,
            .value = .{ .i64_literal = .{ .value = 0, .layout_idx = .u64 } },
            .next = compare,
        } }, .test_fixture);
        const set_one = try store.addCFStmt(.{ .assign_literal = .{
            .target = one,
            .value = .{ .i64_literal = .{ .value = 1, .layout_idx = .u64 } },
            .next = set_zero,
        } }, .test_fixture);
        const set_last = try store.addCFStmt(.{ .assign_literal = .{
            .target = last,
            .value = .{ .i64_literal = .{ .value = 512, .layout_idx = .u64 } },
            .next = set_one,
        } }, .test_fixture);
        const measure = try store.addCFStmt(.{ .assign_low_level = .{
            .target = len,
            .op = .list_len,
            .rc_effect = try store.addRcEffect(LIR.LowLevel.list_len.rcEffect()),
            .args = try store.addLocalSpan(&.{list}),
            .next = set_last,
        } }, .test_fixture);
        const body = try store.addCFStmt(.{
            .assign_literal = .{
                .target = list,
                // The prover reads only the literal's stated length, never its
                // static data.
                .value = .{ .static_data = .{
                    .id = undefined,
                    .copies = try store.addOptionalStmtRow(LIR.LiteralExtra, .{
                        .list_len = list_len,
                    }),
                } },
                .next = measure,
            },
        }, .test_fixture);
        const proc = try store.addProcSpec(.{
            .identity = LIR.ProcIdentity.forTest(0),
            .name = store.freshSyntheticSymbol(),
            .args = try store.addLocalSpan(&.{}),
            .body = .some(body),
            .ret_layout = .u64,
        }, .none);

        var scratch = collections.SingleThreadArena.init(testing.allocator);
        defer scratch.deinit();
        try runProc(&store, &layouts, proc, scratch.allocator());

        var switches: usize = 0;
        var rets = std.ArrayList(LocalId).empty;
        defer rets.deinit(testing.allocator);
        var walk = try BodyClone.ReachableStmts.initWithAllocator(&store, store.getProcSpecImmediate(proc).body.get().?, testing.allocator);
        defer walk.deinit();
        while (try walk.next()) |stmt| {
            const cf = store.getCFStmt(stmt);
            if (cf == .switch_stmt) switches += 1;
            if (cf == .ret) try rets.append(testing.allocator, cf.ret.value);
        }
        if (list_len != null) {
            try testing.expectEqual(@as(usize, 0), switches);
            try testing.expectEqualSlices(LocalId, &.{one}, rets.items);
        } else {
            try testing.expectEqual(@as(usize, 1), switches);
            try testing.expectEqual(@as(usize, 2), rets.items.len);
        }
    }
}

test "range prove keeps a loop test whose body allocates many value nodes" {
    const testing = std.testing;
    // `join head [i] { body: c = i <= 258; switch c { 1 => (filler); n = i + 1; i := n; jump head, _ => ret i },
    // remainder: i := 3; jump head }`. The filler reassigns one local from a
    // literal over a quarter million times, so every node the loop's back
    // edge needs comes after a quarter million others; the counter still
    // changes on the back edge, and the loop test must stay.
    const filler_count = (1 << 18) + 64;
    var store = LirStore.init(testing.allocator);
    defer store.deinit();
    var layouts = try layout_mod.Store.init(testing.allocator, .u64);
    defer layouts.deinit();
    const i = try store.addLocal(.{ .layout_idx = .u64 });
    const limit = try store.addLocal(.{ .layout_idx = .u64 });
    const in_range = try store.addLocal(.{ .layout_idx = .bool });
    const one = try store.addLocal(.{ .layout_idx = .u64 });
    const next = try store.addLocal(.{ .layout_idx = .u64 });
    const start = try store.addLocal(.{ .layout_idx = .u64 });
    const filler = try store.addLocal(.{ .layout_idx = .u64 });
    var fixture_join_ids = BodyClone.JoinParamIndex.init(testing.allocator);
    defer fixture_join_ids.deinit();
    const head = fixture_join_ids.freshJoinPoint();

    const back_edge = try store.addCFStmt(.{ .jump = .{ .target = head } }, .test_fixture);
    const rebind = try store.addCFStmt(.{ .set_local = .{ .target = i, .value = next, .mode = .initialize_join_param, .next = back_edge } }, .test_fixture);
    const increment = try store.addCFStmt(.{ .assign_low_level = .{
        .target = next,
        .op = .num_int_add_crash_on_overflow,
        .rc_effect = try store.addRcEffect(.none()),
        .args = try store.addLocalSpan(&.{ i, one }),
        .next = rebind,
    } }, .test_fixture);
    var continue_arm = try store.addCFStmt(.{ .assign_literal = .{
        .target = one,
        .value = .{ .i64_literal = .{ .value = 1, .layout_idx = .u64 } },
        .next = increment,
    } }, .test_fixture);
    for (0..filler_count) |index| {
        continue_arm = try store.addCFStmt(.{ .assign_literal = .{
            .target = filler,
            .value = .{ .i64_literal = .{ .value = @intCast(index), .layout_idx = .u64 } },
            .next = continue_arm,
        } }, .test_fixture);
    }
    const exit = try store.addCFStmt(.{ .ret = .{ .value = i } }, .test_fixture);
    const loop_switch = try store.addCFStmt(.{ .switch_stmt = .{
        .cond = in_range,
        .branches = try store.addCFSwitchBranches(&.{.{ .value = 1, .body = continue_arm }}),
        .default_branch = exit,
    } }, .test_fixture);
    const loop_test = try store.addCFStmt(.{ .assign_low_level = .{
        .target = in_range,
        .op = .num_is_lte,
        .rc_effect = try store.addRcEffect(.none()),
        .args = try store.addLocalSpan(&.{ i, limit }),
        .next = loop_switch,
    } }, .test_fixture);
    const loop_body = try store.addCFStmt(.{ .assign_literal = .{
        .target = limit,
        .value = .{ .i64_literal = .{ .value = 258, .layout_idx = .u64 } },
        .next = loop_test,
    } }, .test_fixture);
    const entry_jump = try store.addCFStmt(.{ .jump = .{ .target = head } }, .test_fixture);
    const entry_rebind = try store.addCFStmt(.{ .set_local = .{ .target = i, .value = start, .mode = .initialize_join_param, .next = entry_jump } }, .test_fixture);
    const entry = try store.addCFStmt(.{ .assign_literal = .{
        .target = start,
        .value = .{ .i64_literal = .{ .value = 3, .layout_idx = .u64 } },
        .next = entry_rebind,
    } }, .test_fixture);
    const body = try store.addCFStmt(.{ .join = .{
        .id = head,
        .params = try store.addLocalSpan(&.{i}),
        .body = loop_body,
        .remainder = entry,
    } }, .test_fixture);
    const proc = try store.addProcSpec(.{
        .identity = LIR.ProcIdentity.forTest(0),
        .name = store.freshSyntheticSymbol(),
        .args = try store.addLocalSpan(&.{}),
        .body = .some(body),
        .ret_layout = .u64,
    }, .none);

    var scratch = collections.SingleThreadArena.init(testing.allocator);
    defer scratch.deinit();
    try runProc(&store, &layouts, proc, scratch.allocator());

    const tested = store.getCFStmtImmediate(loop_test);
    try testing.expect(tested.* == .assign_low_level);
    try testing.expectEqual(.num_is_lte, tested.assign_low_level.op);
    try testing.expect(store.getCFStmtImmediate(loop_switch).* == .switch_stmt);
}

test "range prove verifies inductive upper bound across inner conditional update" {
    const testing = std.testing;
    // Models BtMatchfinder's `$pending_lt` pattern:
    //   p starts at `start <= 65534` (non-constant via bitmask `arg0 & 65534`),
    //   inside loop `head [p]`:
    //     check `p < 65536`;
    //     if branch_cond:
    //       p_next = (arg1 & 32767) + 32768  (<= 65535, strictly weaker than entry)
    //     else:
    //       p_next = p                       (unchanged -> needs inductive upper bound)
    //     join j_if [p_next] -> if cont jump head [p := p_next] else ret p_next
    // The inductive upper bound widens `<= 65534` to `<= 65535`, verifies by
    // induction, and proves `p < 65536` unconditionally.
    var store = LirStore.init(testing.allocator);
    defer store.deinit();
    var layouts = try layout_mod.Store.init(testing.allocator, .u64);
    defer layouts.deinit();

    const arg0 = try store.addLocal(.{ .layout_idx = .u64 });
    const arg1 = try store.addLocal(.{ .layout_idx = .u64 });
    const branch_cond = try store.addLocal(.{ .layout_idx = .bool });
    const cont_cond = try store.addLocal(.{ .layout_idx = .bool });
    const p = try store.addLocal(.{ .layout_idx = .u64 });
    const p_next = try store.addLocal(.{ .layout_idx = .u64 });
    const mask_entry = try store.addLocal(.{ .layout_idx = .u64 });
    const start = try store.addLocal(.{ .layout_idx = .u64 });
    const mask_arm = try store.addLocal(.{ .layout_idx = .u64 });
    const masked_arm = try store.addLocal(.{ .layout_idx = .u64 });
    const offset_arm = try store.addLocal(.{ .layout_idx = .u64 });
    const arm_val = try store.addLocal(.{ .layout_idx = .u64 });
    const limit = try store.addLocal(.{ .layout_idx = .u64 });
    const in_bounds = try store.addLocal(.{ .layout_idx = .bool });

    var fixture_join_ids = BodyClone.JoinParamIndex.init(testing.allocator);
    defer fixture_join_ids.deinit();
    const head = fixture_join_ids.freshJoinPoint();
    const j_if = fixture_join_ids.freshJoinPoint();

    // After j_if: if cont_cond -> jump head(p := p_next), else -> ret p_next
    const back_jump = try store.addCFStmt(.{ .jump = .{ .target = head } }, .test_fixture);
    const back_set = try store.addCFStmt(.{ .set_local = .{ .target = p, .value = p_next, .mode = .initialize_join_param, .next = back_jump } }, .test_fixture);
    const exit_ret = try store.addCFStmt(.{ .ret = .{ .value = p_next } }, .test_fixture);
    const j_if_body = try store.addCFStmt(.{ .switch_stmt = .{
        .cond = cont_cond,
        .branches = try store.addCFSwitchBranches(&.{.{ .value = 1, .body = back_set }}),
        .default_branch = exit_ret,
    } }, .test_fixture);

    // if-arm: check `p < 65536` (only on this arm, never dominating else!), then
    // arm_val = (arg1 & 32767) + 32768 <= 65535; p_next := arm_val; jump j_if
    const arm_jump = try store.addCFStmt(.{ .jump = .{ .target = j_if } }, .test_fixture);
    const arm_set = try store.addCFStmt(.{ .set_local = .{ .target = p_next, .value = arm_val, .mode = .initialize_join_param, .next = arm_jump } }, .test_fixture);
    const arm_add = try store.addCFStmt(.{ .assign_low_level = .{
        .target = arm_val,
        .op = .num_int_add_crash_on_overflow,
        .rc_effect = try store.addRcEffect(.none()),
        .args = try store.addLocalSpan(&.{ masked_arm, offset_arm }),
        .next = arm_set,
    } }, .test_fixture);
    const arm_off = try store.addCFStmt(.{ .assign_literal = .{
        .target = offset_arm,
        .value = .{ .i64_literal = .{ .value = 32768, .layout_idx = .u64 } },
        .next = arm_add,
    } }, .test_fixture);
    const arm_and = try store.addCFStmt(.{ .assign_low_level = .{
        .target = masked_arm,
        .op = .num_bitwise_and,
        .rc_effect = try store.addRcEffect(.none()),
        .args = try store.addLocalSpan(&.{ arg1, mask_arm }),
        .next = arm_off,
    } }, .test_fixture);
    const arm_mask = try store.addCFStmt(.{ .assign_literal = .{
        .target = mask_arm,
        .value = .{ .i64_literal = .{ .value = 32767, .layout_idx = .u64 } },
        .next = arm_and,
    } }, .test_fixture);
    const oob_ret = try store.addCFStmt(.{ .ret = .{ .value = limit } }, .test_fixture);
    const check_switch = try store.addCFStmt(.{ .switch_stmt = .{
        .cond = in_bounds,
        .branches = try store.addCFSwitchBranches(&.{.{ .value = 1, .body = arm_mask }}),
        .default_branch = oob_ret,
    } }, .test_fixture);
    const check_cmp = try store.addCFStmt(.{ .assign_low_level = .{
        .target = in_bounds,
        .op = .num_is_lt,
        .rc_effect = try store.addRcEffect(.none()),
        .args = try store.addLocalSpan(&.{ p, limit }),
        .next = check_switch,
    } }, .test_fixture);
    const arm_entry = try store.addCFStmt(.{ .assign_literal = .{
        .target = limit,
        .value = .{ .i64_literal = .{ .value = 65536, .layout_idx = .u64 } },
        .next = check_cmp,
    } }, .test_fixture);

    // else-arm: p_next := p; jump j_if (unchanged, no bounds check!)
    const else_jump = try store.addCFStmt(.{ .jump = .{ .target = j_if } }, .test_fixture);
    const else_set = try store.addCFStmt(.{ .set_local = .{ .target = p_next, .value = p, .mode = .initialize_join_param, .next = else_jump } }, .test_fixture);

    const inner_switch = try store.addCFStmt(.{ .switch_stmt = .{
        .cond = branch_cond,
        .branches = try store.addCFSwitchBranches(&.{.{ .value = 1, .body = arm_entry }}),
        .default_branch = else_set,
    } }, .test_fixture);
    const loop_body = try store.addCFStmt(.{ .join = .{
        .id = j_if,
        .params = try store.addLocalSpan(&.{p_next}),
        .body = j_if_body,
        .remainder = inner_switch,
    } }, .test_fixture);

    // Entry: start = arg0 & 65534 (<= 65534); p := start; jump head
    const entry_jump = try store.addCFStmt(.{ .jump = .{ .target = head } }, .test_fixture);
    const entry_set = try store.addCFStmt(.{ .set_local = .{ .target = p, .value = start, .mode = .initialize_join_param, .next = entry_jump } }, .test_fixture);
    const entry_and = try store.addCFStmt(.{ .assign_low_level = .{
        .target = start,
        .op = .num_bitwise_and,
        .rc_effect = try store.addRcEffect(.none()),
        .args = try store.addLocalSpan(&.{ arg0, mask_entry }),
        .next = entry_set,
    } }, .test_fixture);
    const entry_mask = try store.addCFStmt(.{ .assign_literal = .{
        .target = mask_entry,
        .value = .{ .i64_literal = .{ .value = 65534, .layout_idx = .u64 } },
        .next = entry_and,
    } }, .test_fixture);

    const body = try store.addCFStmt(.{ .join = .{
        .id = head,
        .params = try store.addLocalSpan(&.{p}),
        .body = loop_body,
        .remainder = entry_mask,
    } }, .test_fixture);
    const proc = try store.addProcSpec(.{
        .identity = LIR.ProcIdentity.forTest(0),
        .name = store.freshSyntheticSymbol(),
        .args = try store.addLocalSpan(&.{ arg0, arg1, branch_cond, cont_cond }),
        .body = .some(body),
        .ret_layout = .u64,
    }, .none);

    var scratch = collections.SingleThreadArena.init(testing.allocator);
    defer scratch.deinit();
    try runProc(&store, &layouts, proc, scratch.allocator());

    var switches: usize = 0;
    var rets = std.ArrayList(LocalId).empty;
    defer rets.deinit(testing.allocator);
    var walk = try BodyClone.ReachableStmts.initWithAllocator(&store, store.getProcSpecImmediate(proc).body.get().?, testing.allocator);
    defer walk.deinit();
    while (try walk.next()) |stmt| {
        const cf = store.getCFStmt(stmt);
        if (cf == .switch_stmt) switches += 1;
        if (cf == .ret) try rets.append(testing.allocator, cf.ret.value);
    }
    try testing.expectEqual(@as(usize, 2), switches);
    try testing.expectEqualSlices(LocalId, &.{p_next}, rets.items);
}

/// A merge environment meet for `local` carrying the given upper bounds.
fn testEnvMeet(local: LocalId, bounds: []const MeetBound) EnvMeet {
    var meet: EnvMeet = .{
        .local = local,
        .root = 0,
        .off_lo = 0,
        .off_hi = 0,
        .valid = false,
        .bounds = .{},
        .lower = .{},
    };
    for (bounds) |bound| meet.bounds.append(bound);
    return meet;
}

test "range prove keeps a persisted byte refinement inside its region after a definition folds away" {
    const allocator = std.testing.allocator;
    var store = LirStore.init(allocator);
    defer store.deinit();
    var pass = Pass.init(allocator);
    defer pass.deinit();
    pass.store = &store;
    const byte = try store.addLocal(.{ .layout_idx = .u8 });
    const alias = try store.addLocal(.{ .layout_idx = .u8 });
    const cr = try store.addLocal(.{ .layout_idx = .u8 });
    const head: CFStmtId = @fromBackingInt(7);

    // The guarded list read still has two arms. Both paths into a later
    // merge inside the carriage-return branch carry the bound byte == 13.
    pass.resetRound();
    try pass.bumpAssign(byte);
    try pass.bumpAssign(byte);
    const zero = try pass.constNode(0);
    var state = MergeState{ .live = true, .captures = 2, .facts = .empty, .stable = .{}, .env = .empty, .entry_captures = 0, .entry_stable = .{} };
    defer state.env.deinit(allocator);
    var meet = testEnvMeet(byte, &.{.{ .root = zero, .c = 13 }});
    meet.lower.append(.{ .root = zero, .c = -13 });
    try state.env.append(allocator, meet);
    try pass.persistMergeEnv(head, &state);

    // The bounds check folded: byte now has one definition. A copy made
    // before the merge denotes that same byte, including inside the arm.
    pass.resetRound();
    pass.grantRegionSeedNodes(head);
    try pass.bumpAssign(byte);
    try pass.bindCopy(alias, byte);
    try pass.bind(cr, .{ .node = try pass.constNode(13) });
    try pass.seedMergeEnv(head);

    for ([_]LocalId{ alias, byte }, 0..) |operand, i| {
        if (i == 1) try pass.rewindTo(0, 0, 0); // the continuation outside the CR arm
        const result = try store.addLocal(.{ .layout_idx = .bool });
        const done = try store.addCFStmt(.{ .ret = .{ .value = result } }, .test_fixture);
        const cmp = try store.addCFStmt(.{ .assign_low_level = .{
            .target = result,
            .op = .num_is_eq,
            .rc_effect = try store.addRcEffect(.none()),
            .args = try store.addLocalSpan(&.{ operand, cr }),
            .next = done,
        } }, .test_fixture);
        try pass.modelLowLevel(cmp, store.getCFStmt(cmp).assign_low_level);
        const stmt = store.getCFStmt(cmp);
        if (i == 0) {
            try std.testing.expect(stmt == .assign_tag and stmt.assign_tag.discriminant == 1);
        } else {
            try std.testing.expect(stmt == .assign_low_level and stmt.assign_low_level.op == .num_is_eq);
        }
    }
}

test "range prove reaches a fixpoint when a merge's bound drops out and reappears" {
    const testing = std.testing;
    var pass = Pass.init(testing.allocator);
    defer pass.deinit();
    // A merged local bounded by two list lengths, as a merge in a large
    // procedure is when a capped query reaches the second length only on
    // every other round.
    const list_a: LocalId = @fromBackingInt(1);
    const list_b: LocalId = @fromBackingInt(2);
    const merged: LocalId = @fromBackingInt(3);
    const len_a: NodeId = 0;
    const len_b: NodeId = 1;
    try pass.nodes.append(testing.allocator, .{ .root = len_a, .off_lo = 0, .off_hi = 0, .lo = 0, .hi = std.math.maxInt(i64) });
    try pass.nodes.append(testing.allocator, .{ .root = len_b, .off_lo = 0, .off_hi = 0, .lo = 0, .hi = std.math.maxInt(i64) });
    try pass.putLenRoot(len_a, list_a);
    try pass.putLenRoot(len_b, list_b);
    const head: CFStmtId = @fromBackingInt(7);

    var state = MergeState{ .live = true, .captures = 2, .facts = .empty, .stable = .{}, .env = .empty, .entry_captures = 0, .entry_stable = .{} };
    defer state.env.deinit(testing.allocator);
    try state.env.append(testing.allocator, testEnvMeet(merged, &.{}));

    var rounds: usize = 0;
    var round: usize = 0;
    while (round < 40) : (round += 1) {
        // The first length's slack weakens on odd rounds and tightens on
        // even ones; the second length's bound is derived on even rounds
        // only.
        const slack_a: i128 = if (round % 2 == 0) -4 else -2;
        state.env.items[0] = if (round % 2 == 0)
            testEnvMeet(merged, &.{ .{ .root = len_a, .c = slack_a }, .{ .root = len_b, .c = -1 } })
        else
            testEnvMeet(merged, &.{.{ .root = len_a, .c = slack_a }});
        pass.seeds_grew = false;
        try pass.persistMergeEnv(head, &state);
        if (pass.seeds_grew) rounds = round + 1;
    }
    // Only the first round admits anything; every later round, whatever it
    // derives, only weakens what is persisted.
    try testing.expectEqual(@as(usize, 1), rounds);

    const stored = pass.merge_env.getPtr(head).?;
    try testing.expectEqual(@as(usize, 1), stored.len);
    const entry = stored.items[0];
    try testing.expectEqual(merged, entry.local);
    try testing.expectEqual(@as(usize, 2), entry.len);
    for (entry.bounds[0..entry.len]) |bound| {
        switch (bound.base) {
            // The slack only grew, to the loosest any round derived.
            .len_of => |list| if (list == list_a) {
                try testing.expectEqual(@as(i128, -2), bound.c);
            } else {
                // Dropped on the first round that missed it, and never
                // admitted again.
                try testing.expectEqual(list_b, list);
                try testing.expect(bound.c >= Pass.dropped_slack);
            },
            .value_of, .constant => return error.TestUnexpectedResult,
        }
    }
}

test "range prove summarizes counted-append loop return length across calls" {
    const testing = std.testing;
    var store = LirStore.init(testing.allocator);
    defer store.deinit();
    var layouts = try layout_mod.Store.init(testing.allocator, .u64);
    defer layouts.deinit();
    const list_u16 = try layouts.insertList(.u16);

    // Callee: repeat(item: U16, n: U64) -> List(U16) using a counted append loop.
    const p_item = try store.addLocal(.{ .layout_idx = .u16 });
    const p_n = try store.addLocal(.{ .layout_idx = .u64 });
    const l_acc = try store.addLocal(.{ .layout_idx = list_u16 });
    const l_idx = try store.addLocal(.{ .layout_idx = .u64 });
    const l_init_list = try store.addLocal(.{ .layout_idx = list_u16 });
    const l_zero = try store.addLocal(.{ .layout_idx = .u64 });
    const l_one = try store.addLocal(.{ .layout_idx = .u64 });
    const l_cond = try store.addLocal(.{ .layout_idx = .bool });
    const l_app = try store.addLocal(.{ .layout_idx = list_u16 });
    const l_next_idx = try store.addLocal(.{ .layout_idx = .u64 });
    const jp_loop: LIR.JoinPointId = @fromBackingInt(1);

    const jump_back = try store.addCFStmt(.{ .jump = .{ .target = jp_loop } }, .test_fixture);
    const set_idx_back = try store.addCFStmt(.{ .set_local = .{ .target = l_idx, .value = l_next_idx, .mode = .initialize_join_param, .next = jump_back } }, .test_fixture);
    const add_idx = try store.addCFStmt(.{ .assign_low_level = .{
        .target = l_next_idx,
        .op = .num_int_add_wrap,
        .rc_effect = try store.addRcEffect(.none()),
        .args = try store.addLocalSpan(&.{ l_idx, l_one }),
        .next = set_idx_back,
    } }, .test_fixture);
    const set_acc_back = try store.addCFStmt(.{ .set_local = .{ .target = l_acc, .value = l_app, .mode = .initialize_join_param, .next = add_idx } }, .test_fixture);
    const do_append = try store.addCFStmt(.{ .assign_low_level = .{
        .target = l_app,
        .op = .list_append_unsafe,
        .rc_effect = try store.addRcEffect(.none()),
        .args = try store.addLocalSpan(&.{ l_acc, p_item }),
        .next = set_acc_back,
    } }, .test_fixture);
    const ret_acc = try store.addCFStmt(.{ .ret = .{ .value = l_acc } }, .test_fixture);
    const loop_sw = try store.addCFStmt(.{ .switch_stmt = .{
        .cond = l_cond,
        .branches = try store.addCFSwitchBranches(&.{.{ .value = 1, .body = do_append }}),
        .default_branch = ret_acc,
    } }, .test_fixture);
    const loop_cmp = try store.addCFStmt(.{ .assign_low_level = .{
        .target = l_cond,
        .op = .num_is_lt,
        .rc_effect = try store.addRcEffect(.none()),
        .args = try store.addLocalSpan(&.{ l_idx, p_n }),
        .next = loop_sw,
    } }, .test_fixture);
    const jump_enter = try store.addCFStmt(.{ .jump = .{ .target = jp_loop } }, .test_fixture);
    const init_idx = try store.addCFStmt(.{ .set_local = .{ .target = l_idx, .value = l_zero, .mode = .initialize_join_param, .next = jump_enter } }, .test_fixture);
    const init_acc = try store.addCFStmt(.{ .set_local = .{ .target = l_acc, .value = l_init_list, .mode = .initialize_join_param, .next = init_idx } }, .test_fixture);
    const def_one = try store.addCFStmt(.{ .assign_literal = .{
        .target = l_one,
        .value = .{ .i64_literal = .{ .value = 1, .layout_idx = .u64 } },
        .next = init_acc,
    } }, .test_fixture);
    const def_zero = try store.addCFStmt(.{ .assign_literal = .{
        .target = l_zero,
        .value = .{ .i64_literal = .{ .value = 0, .layout_idx = .u64 } },
        .next = def_one,
    } }, .test_fixture);
    const def_empty = try store.addCFStmt(.{ .assign_low_level = .{
        .target = l_init_list,
        .op = .list_with_capacity,
        .rc_effect = try store.addRcEffect(.none()),
        .args = try store.addLocalSpan(&.{p_n}),
        .next = def_zero,
    } }, .test_fixture);
    const callee_body = try store.addCFStmt(.{ .join = .{
        .id = jp_loop,
        .params = try store.addLocalSpan(&.{ l_acc, l_idx }),
        .body = loop_cmp,
        .remainder = def_empty,
    } }, .test_fixture);
    const callee = try store.addProcSpec(.{
        .identity = LIR.ProcIdentity.forTest(0),
        .name = store.freshSyntheticSymbol(),
        .args = try store.addLocalSpan(&.{ p_item, p_n }),
        .body = .some(callee_body),
        .ret_layout = list_u16,
    }, .none);

    // Caller: list = repeat(0, 286); if 255 < list.len() { 1 } else { 0 } -> folds to 1.
    const c_item = try store.addLocal(.{ .layout_idx = .u16 });
    const c_n = try store.addLocal(.{ .layout_idx = .u64 });
    const c_list = try store.addLocal(.{ .layout_idx = list_u16 });
    const c_len = try store.addLocal(.{ .layout_idx = .u64 });
    const c_idx = try store.addLocal(.{ .layout_idx = .u64 });
    const c_ok = try store.addLocal(.{ .layout_idx = .bool });
    const c_one = try store.addLocal(.{ .layout_idx = .u64 });
    const c_zero = try store.addLocal(.{ .layout_idx = .u64 });
    const c_ret_one = try store.addCFStmt(.{ .ret = .{ .value = c_one } }, .test_fixture);
    const c_ret_zero = try store.addCFStmt(.{ .ret = .{ .value = c_zero } }, .test_fixture);
    const c_sw = try store.addCFStmt(.{ .switch_stmt = .{
        .cond = c_ok,
        .branches = try store.addCFSwitchBranches(&.{.{ .value = 1, .body = c_ret_one }}),
        .default_branch = c_ret_zero,
    } }, .test_fixture);
    const c_cmp = try store.addCFStmt(.{ .assign_low_level = .{
        .target = c_ok,
        .op = .num_is_lt,
        .rc_effect = try store.addRcEffect(.none()),
        .args = try store.addLocalSpan(&.{ c_idx, c_len }),
        .next = c_sw,
    } }, .test_fixture);
    const c_def_zero = try store.addCFStmt(.{ .assign_literal = .{
        .target = c_zero,
        .value = .{ .i64_literal = .{ .value = 0, .layout_idx = .u64 } },
        .next = c_cmp,
    } }, .test_fixture);
    const c_def_one = try store.addCFStmt(.{ .assign_literal = .{
        .target = c_one,
        .value = .{ .i64_literal = .{ .value = 1, .layout_idx = .u64 } },
        .next = c_def_zero,
    } }, .test_fixture);
    const c_def_idx = try store.addCFStmt(.{ .assign_literal = .{
        .target = c_idx,
        .value = .{ .i64_literal = .{ .value = 255, .layout_idx = .u64 } },
        .next = c_def_one,
    } }, .test_fixture);
    const c_get_len = try store.addCFStmt(.{ .assign_low_level = .{
        .target = c_len,
        .op = .list_len,
        .rc_effect = try store.addRcEffect(LIR.LowLevel.list_len.rcEffect()),
        .args = try store.addLocalSpan(&.{c_list}),
        .next = c_def_idx,
    } }, .test_fixture);
    const c_call = try store.addCFStmt(.{ .assign_call = .{
        .target = c_list,
        .proc = callee,
        .args = try store.addLocalSpan(&.{ c_item, c_n }),
        .next = c_get_len,
    } }, .test_fixture);
    const c_def_n = try store.addCFStmt(.{ .assign_literal = .{
        .target = c_n,
        .value = .{ .i64_literal = .{ .value = 286, .layout_idx = .u64 } },
        .next = c_call,
    } }, .test_fixture);
    const caller_body = try store.addCFStmt(.{ .assign_literal = .{
        .target = c_item,
        .value = .{ .i64_literal = .{ .value = 0, .layout_idx = .u16 } },
        .next = c_def_n,
    } }, .test_fixture);
    const caller = try store.addProcSpec(.{
        .identity = LIR.ProcIdentity.forTest(1),
        .name = store.freshSyntheticSymbol(),
        .args = try store.addLocalSpan(&.{}),
        .body = .some(caller_body),
        .ret_layout = .u64,
    }, .none);

    _ = try runWithStats(&store, &layouts);

    var switches: usize = 0;
    var rets = std.ArrayList(LocalId).empty;
    defer rets.deinit(testing.allocator);
    var walk = try BodyClone.ReachableStmts.initWithAllocator(&store, store.getProcSpecImmediate(caller).body.get().?, testing.allocator);
    defer walk.deinit();
    while (try walk.next()) |stmt| {
        const cf = store.getCFStmt(stmt);
        if (cf == .switch_stmt) switches += 1;
        if (cf == .ret) try rets.append(testing.allocator, cf.ret.value);
    }
    try testing.expectEqual(@as(usize, 0), switches);
    try testing.expectEqualSlices(LocalId, &.{c_one}, rets.items);
}

test "range prove summarizes length-preserving struct-in-tag return across calls" {
    const testing = std.testing;
    var store = LirStore.init(testing.allocator);
    defer store.deinit();
    var layouts = try layout_mod.Store.init(testing.allocator, .u64);
    defer layouts.deinit();
    const list_u16 = try layouts.insertList(.u16);
    const state_struct = try layouts.putStructFields(&.{
        .{ .index = 0, .layout = list_u16 },
        .{ .index = 1, .layout = .u64 },
    });
    const try_state = try layouts.putTagUnion(&.{state_struct});

    // Callee: step(xs: List(U16), idx: U64, val: U16) -> Ok({ list_set(xs, idx, val), idx }).
    const p_xs = try store.addLocal(.{ .layout_idx = list_u16 });
    const p_idx = try store.addLocal(.{ .layout_idx = .u64 });
    const p_val = try store.addLocal(.{ .layout_idx = .u16 });
    const l_xs2 = try store.addLocal(.{ .layout_idx = list_u16 });
    const l_st = try store.addLocal(.{ .layout_idx = state_struct });
    const l_ok = try store.addLocal(.{ .layout_idx = try_state });

    const s_ret = try store.addCFStmt(.{ .ret = .{ .value = l_ok } }, .test_fixture);
    const s_tag = try store.addCFStmt(.{ .assign_tag = .{
        .target = l_ok,
        .variant_index = 0,
        .discriminant = 0,
        .payload = l_st,
        .next = s_ret,
    } }, .test_fixture);
    const s_struct = try store.addCFStmt(.{ .assign_struct = .{
        .target = l_st,
        .fields = try store.addLocalSpan(&.{ l_xs2, p_idx }),
        .next = s_tag,
    } }, .test_fixture);
    const callee_body = try store.addCFStmt(.{ .assign_low_level = .{
        .target = l_xs2,
        .op = .list_set,
        .rc_effect = try store.addRcEffect(.none()),
        .args = try store.addLocalSpan(&.{ p_xs, p_idx, p_val }),
        .next = s_struct,
    } }, .test_fixture);
    const callee = try store.addProcSpec(.{
        .identity = LIR.ProcIdentity.forTest(0),
        .name = store.freshSyntheticSymbol(),
        .args = try store.addLocalSpan(&.{ p_xs, p_idx, p_val }),
        .body = .some(callee_body),
        .ret_layout = try_state,
    }, .none);

    // Caller: xs0 = static(len=32768); ok = step(xs0, 0, 0); st = tag_payload(ok);
    // xs1 = field(st, 0); if 100 < xs1.len() { 1 } else { 0 } -> folds to 1.
    const c_xs0 = try store.addLocal(.{ .layout_idx = list_u16 });
    const c_idx0 = try store.addLocal(.{ .layout_idx = .u64 });
    const c_val0 = try store.addLocal(.{ .layout_idx = .u16 });
    const c_res = try store.addLocal(.{ .layout_idx = try_state });
    const c_st = try store.addLocal(.{ .layout_idx = state_struct });
    const c_xs1 = try store.addLocal(.{ .layout_idx = list_u16 });
    const c_len = try store.addLocal(.{ .layout_idx = .u64 });
    const c_probe = try store.addLocal(.{ .layout_idx = .u64 });
    const c_cmp_res = try store.addLocal(.{ .layout_idx = .bool });
    const c_one = try store.addLocal(.{ .layout_idx = .u64 });
    const c_zero = try store.addLocal(.{ .layout_idx = .u64 });

    const c_ret_one = try store.addCFStmt(.{ .ret = .{ .value = c_one } }, .test_fixture);
    const c_ret_zero = try store.addCFStmt(.{ .ret = .{ .value = c_zero } }, .test_fixture);
    const c_sw = try store.addCFStmt(.{ .switch_stmt = .{
        .cond = c_cmp_res,
        .branches = try store.addCFSwitchBranches(&.{.{ .value = 1, .body = c_ret_one }}),
        .default_branch = c_ret_zero,
    } }, .test_fixture);
    const c_cmp = try store.addCFStmt(.{ .assign_low_level = .{
        .target = c_cmp_res,
        .op = .num_is_lt,
        .rc_effect = try store.addRcEffect(.none()),
        .args = try store.addLocalSpan(&.{ c_probe, c_len }),
        .next = c_sw,
    } }, .test_fixture);
    const c_def_zero = try store.addCFStmt(.{ .assign_literal = .{
        .target = c_zero,
        .value = .{ .i64_literal = .{ .value = 0, .layout_idx = .u64 } },
        .next = c_cmp,
    } }, .test_fixture);
    const c_def_one = try store.addCFStmt(.{ .assign_literal = .{
        .target = c_one,
        .value = .{ .i64_literal = .{ .value = 1, .layout_idx = .u64 } },
        .next = c_def_zero,
    } }, .test_fixture);
    const c_def_probe = try store.addCFStmt(.{ .assign_literal = .{
        .target = c_probe,
        .value = .{ .i64_literal = .{ .value = 100, .layout_idx = .u64 } },
        .next = c_def_one,
    } }, .test_fixture);
    const c_get_len = try store.addCFStmt(.{ .assign_low_level = .{
        .target = c_len,
        .op = .list_len,
        .rc_effect = try store.addRcEffect(LIR.LowLevel.list_len.rcEffect()),
        .args = try store.addLocalSpan(&.{c_xs1}),
        .next = c_def_probe,
    } }, .test_fixture);
    const c_get_field = try store.addCFStmt(.{ .assign_ref = .{
        .target = c_xs1,
        .op = .{ .kind = .field, .source = c_st, .index = 0 },
        .next = c_get_len,
    } }, .test_fixture);
    const c_untag = try store.addCFStmt(.{ .assign_ref = .{
        .target = c_st,
        .op = .{ .kind = .tag_payload, .source = c_res, .index = 0 },
        .next = c_get_field,
    } }, .test_fixture);
    const c_call = try store.addCFStmt(.{ .assign_call = .{
        .target = c_res,
        .proc = callee,
        .args = try store.addLocalSpan(&.{ c_xs0, c_idx0, c_val0 }),
        .next = c_untag,
    } }, .test_fixture);
    const c_def_val0 = try store.addCFStmt(.{ .assign_literal = .{
        .target = c_val0,
        .value = .{ .i64_literal = .{ .value = 0, .layout_idx = .u16 } },
        .next = c_call,
    } }, .test_fixture);
    const c_def_idx0 = try store.addCFStmt(.{ .assign_literal = .{
        .target = c_idx0,
        .value = .{ .i64_literal = .{ .value = 0, .layout_idx = .u64 } },
        .next = c_def_val0,
    } }, .test_fixture);
    const caller_body = try store.addCFStmt(.{ .assign_literal = .{
        .target = c_xs0,
        .value = .{ .static_data = .{
            .id = undefined,
            .copies = try store.addOptionalStmtRow(LIR.LiteralExtra, .{ .list_len = 32768 }),
        } },
        .next = c_def_idx0,
    } }, .test_fixture);
    const caller = try store.addProcSpec(.{
        .identity = LIR.ProcIdentity.forTest(1),
        .name = store.freshSyntheticSymbol(),
        .args = try store.addLocalSpan(&.{}),
        .body = .some(caller_body),
        .ret_layout = .u64,
    }, .none);

    _ = try runWithStats(&store, &layouts);

    var switches: usize = 0;
    var rets = std.ArrayList(LocalId).empty;
    defer rets.deinit(testing.allocator);
    var walk = try BodyClone.ReachableStmts.initWithAllocator(&store, store.getProcSpecImmediate(caller).body.get().?, testing.allocator);
    defer walk.deinit();
    while (try walk.next()) |stmt| {
        const cf = store.getCFStmt(stmt);
        if (cf == .switch_stmt) switches += 1;
        if (cf == .ret) try rets.append(testing.allocator, cf.ret.value);
    }
    try testing.expectEqual(@as(usize, 0), switches);
    try testing.expectEqualSlices(LocalId, &.{c_one}, rets.items);
}

test "range prove threads multi-param constant-flag joins and folds constant arm" {
    const testing = std.testing;
    var store = LirStore.init(testing.allocator);
    defer store.deinit();
    var layouts = try layout_mod.Store.init(testing.allocator, .u64);
    defer layouts.deinit();

    // if arg == 0 { val := 10; pending := 0; jump j } else { val := 20; pending := 1; jump j }
    // join j(val, pending) { if pending == 1 { ret val } else { ret zero } }
    // Threading `j` folds the `arg == 0` arm straight to `ret zero` and the else arm to `ret val`,
    // leaving only the single outer `arg` switch (no `pending == 1` switch!).
    const p_arg = try store.addLocal(.{ .layout_idx = .bool });
    const l_val = try store.addLocal(.{ .layout_idx = .u64 });
    const l_pending = try store.addLocal(.{ .layout_idx = .u64 });
    const l_ten = try store.addLocal(.{ .layout_idx = .u64 });
    const l_twenty = try store.addLocal(.{ .layout_idx = .u64 });
    const l_zero = try store.addLocal(.{ .layout_idx = .u64 });
    const l_one_a = try store.addLocal(.{ .layout_idx = .u64 });
    const l_one_b = try store.addLocal(.{ .layout_idx = .u64 });
    const l_cmp = try store.addLocal(.{ .layout_idx = .bool });
    const jp: JoinPointId = @fromBackingInt(1);

    const ret_val = try store.addCFStmt(.{ .ret = .{ .value = l_val } }, .test_fixture);
    const ret_zero = try store.addCFStmt(.{ .ret = .{ .value = l_zero } }, .test_fixture);
    const j_sw = try store.addCFStmt(.{ .switch_stmt = .{
        .cond = l_cmp,
        .branches = try store.addCFSwitchBranches(&.{.{ .value = 1, .body = ret_val }}),
        .default_branch = ret_zero,
    } }, .test_fixture);
    const j_cmp = try store.addCFStmt(.{ .assign_low_level = .{
        .target = l_cmp,
        .op = .num_is_eq,
        .rc_effect = try store.addRcEffect(.none()),
        .args = try store.addLocalSpan(&.{ l_pending, l_one_b }),
        .next = j_sw,
    } }, .test_fixture);
    const j_body = try store.addCFStmt(.{ .assign_literal = .{
        .target = l_one_b,
        .value = .{ .i64_literal = .{ .value = 1, .layout_idx = .u64 } },
        .next = j_cmp,
    } }, .test_fixture);

    const jmp_a = try store.addCFStmt(.{ .jump = .{ .target = jp } }, .test_fixture);
    const set_pa = try store.addCFStmt(.{ .set_local = .{ .target = l_pending, .value = l_zero, .mode = .initialize_join_param, .next = jmp_a } }, .test_fixture);
    const arm_a = try store.addCFStmt(.{ .set_local = .{ .target = l_val, .value = l_ten, .mode = .initialize_join_param, .next = set_pa } }, .test_fixture);

    const jmp_b = try store.addCFStmt(.{ .jump = .{ .target = jp } }, .test_fixture);
    const set_pb = try store.addCFStmt(.{ .set_local = .{ .target = l_pending, .value = l_one_a, .mode = .initialize_join_param, .next = jmp_b } }, .test_fixture);
    const arm_b = try store.addCFStmt(.{ .set_local = .{ .target = l_val, .value = l_twenty, .mode = .initialize_join_param, .next = set_pb } }, .test_fixture);

    const outer_sw = try store.addCFStmt(.{ .switch_stmt = .{
        .cond = p_arg,
        .branches = try store.addCFSwitchBranches(&.{.{ .value = 1, .body = arm_a }}),
        .default_branch = arm_b,
    } }, .test_fixture);
    const s_join = try store.addCFStmt(.{ .join = .{
        .id = jp,
        .params = try store.addLocalSpan(&.{ l_val, l_pending }),
        .body = j_body,
        .remainder = outer_sw,
    } }, .test_fixture);
    const s_one_a = try store.addCFStmt(.{ .assign_literal = .{ .target = l_one_a, .value = .{ .i64_literal = .{ .value = 1, .layout_idx = .u64 } }, .next = s_join } }, .test_fixture);
    const s_zero = try store.addCFStmt(.{ .assign_literal = .{ .target = l_zero, .value = .{ .i64_literal = .{ .value = 0, .layout_idx = .u64 } }, .next = s_one_a } }, .test_fixture);
    const s_twenty = try store.addCFStmt(.{ .assign_literal = .{ .target = l_twenty, .value = .{ .i64_literal = .{ .value = 20, .layout_idx = .u64 } }, .next = s_zero } }, .test_fixture);
    const root = try store.addCFStmt(.{ .assign_literal = .{ .target = l_ten, .value = .{ .i64_literal = .{ .value = 10, .layout_idx = .u64 } }, .next = s_twenty } }, .test_fixture);

    const proc = try store.addProcSpec(.{
        .identity = LIR.ProcIdentity.forTest(0),
        .name = store.freshSyntheticSymbol(),
        .args = try store.addLocalSpan(&.{p_arg}),
        .body = .some(root),
        .ret_layout = .u64,
    }, .none);

    var scratch = collections.SingleThreadArena.init(testing.allocator);
    defer scratch.deinit();
    try runProc(&store, &layouts, proc, scratch.allocator());

    var switches: usize = 0;
    var walk = try BodyClone.ReachableStmts.initWithAllocator(&store, store.getProcSpecImmediate(proc).body.get().?, testing.allocator);
    defer walk.deinit();
    while (try walk.next()) |stmt| {
        if (store.getCFStmt(stmt) == .switch_stmt) switches += 1;
    }
    try testing.expectEqual(@as(usize, 1), switches);
}

test "range prove threads discriminant-dispatched Try join and preserves list length" {
    const testing = std.testing;
    var store = LirStore.init(testing.allocator);
    defer store.deinit();
    var layouts = try layout_mod.Store.init(testing.allocator, .u64);
    defer layouts.deinit();
    const list_u32 = try layouts.insertList(.u32);
    const try_list = try layouts.putTagUnion(&.{ .zst, list_u32 });

    // xs0 = static(len=513);
    // join j(tag) { d = disc(tag); switch d { 1 => xs1 = payload(tag); if 255 < xs1.len() { ret 1 } else { ret 0 }, _ => crash } }
    // in if flag { t1 = Ok(list_set(xs0, 0, 0)); tag := t1; jump j } else { t0 = Err; tag := t0; jump j }
    // Threading `j` eliminates the `disc(tag)` switch AND preserves `len(xs1) == 513` so `255 < xs1.len()` folds to 1!
    const p_flag = try store.addLocal(.{ .layout_idx = .bool });
    const l_xs0 = try store.addLocal(.{ .layout_idx = list_u32 });
    const l_xs_set = try store.addLocal(.{ .layout_idx = list_u32 });
    const l_tag_ok = try store.addLocal(.{ .layout_idx = try_list });
    const l_tag_err = try store.addLocal(.{ .layout_idx = try_list });
    const l_tag_p = try store.addLocal(.{ .layout_idx = try_list });
    const l_disc = try store.addLocal(.{ .layout_idx = .u8 });
    const l_xs1 = try store.addLocal(.{ .layout_idx = list_u32 });
    const l_len = try store.addLocal(.{ .layout_idx = .u64 });
    const l_255 = try store.addLocal(.{ .layout_idx = .u64 });
    const l_in_b = try store.addLocal(.{ .layout_idx = .bool });
    const l_one = try store.addLocal(.{ .layout_idx = .u64 });
    const l_zero = try store.addLocal(.{ .layout_idx = .u64 });
    const l_z32 = try store.addLocal(.{ .layout_idx = .u32 });
    const jp: JoinPointId = @fromBackingInt(1);

    const ret_one = try store.addCFStmt(.{ .ret = .{ .value = l_one } }, .test_fixture);
    const ret_zero = try store.addCFStmt(.{ .ret = .{ .value = l_zero } }, .test_fixture);
    const b_sw = try store.addCFStmt(.{ .switch_stmt = .{
        .cond = l_in_b,
        .branches = try store.addCFSwitchBranches(&.{.{ .value = 1, .body = ret_one }}),
        .default_branch = ret_zero,
    } }, .test_fixture);
    const b_cmp = try store.addCFStmt(.{ .assign_low_level = .{
        .target = l_in_b,
        .op = .num_is_lt,
        .rc_effect = try store.addRcEffect(.none()),
        .args = try store.addLocalSpan(&.{ l_255, l_len }),
        .next = b_sw,
    } }, .test_fixture);
    const b_len = try store.addCFStmt(.{ .assign_low_level = .{
        .target = l_len,
        .op = .list_len,
        .rc_effect = try store.addRcEffect(LIR.LowLevel.list_len.rcEffect()),
        .args = try store.addLocalSpan(&.{l_xs1}),
        .next = b_cmp,
    } }, .test_fixture);
    const ok_arm = try store.addCFStmt(.{ .assign_ref = .{
        .target = l_xs1,
        .op = .{ .kind = .tag_payload, .source = l_tag_p, .index = 0 },
        .next = b_len,
    } }, .test_fixture);
    const err_arm = try store.addCFStmt(.{ .ret = .{ .value = l_zero } }, .test_fixture);
    const j_sw = try store.addCFStmt(.{ .switch_stmt = .{
        .cond = l_disc,
        .branches = try store.addCFSwitchBranches(&.{.{ .value = 1, .body = ok_arm }}),
        .default_branch = err_arm,
    } }, .test_fixture);
    const j_body = try store.addCFStmt(.{ .assign_ref = .{
        .target = l_disc,
        .op = .{ .kind = .discriminant, .source = l_tag_p, .index = 0 },
        .next = j_sw,
    } }, .test_fixture);

    const jmp_ok = try store.addCFStmt(.{ .jump = .{ .target = jp } }, .test_fixture);
    const set_ok = try store.addCFStmt(.{ .set_local = .{ .target = l_tag_p, .value = l_tag_ok, .mode = .initialize_join_param, .next = jmp_ok } }, .test_fixture);
    const mk_ok = try store.addCFStmt(.{ .assign_tag = .{ .target = l_tag_ok, .variant_index = 1, .discriminant = 1, .payload = l_xs_set, .next = set_ok } }, .test_fixture);
    const do_set = try store.addCFStmt(.{ .assign_low_level = .{
        .target = l_xs_set,
        .op = .list_set,
        .rc_effect = try store.addRcEffect(.none()),
        .args = try store.addLocalSpan(&.{ l_xs0, l_zero, l_z32 }),
        .next = mk_ok,
    } }, .test_fixture);

    const jmp_err = try store.addCFStmt(.{ .jump = .{ .target = jp } }, .test_fixture);
    const set_err = try store.addCFStmt(.{ .set_local = .{ .target = l_tag_p, .value = l_tag_err, .mode = .initialize_join_param, .next = jmp_err } }, .test_fixture);
    const mk_err = try store.addCFStmt(.{ .assign_tag = .{ .target = l_tag_err, .variant_index = 0, .discriminant = 0, .payload = null, .next = set_err } }, .test_fixture);

    const outer_sw = try store.addCFStmt(.{ .switch_stmt = .{
        .cond = p_flag,
        .branches = try store.addCFSwitchBranches(&.{.{ .value = 1, .body = do_set }}),
        .default_branch = mk_err,
    } }, .test_fixture);
    const s_join = try store.addCFStmt(.{ .join = .{
        .id = jp,
        .params = try store.addLocalSpan(&.{l_tag_p}),
        .body = j_body,
        .remainder = outer_sw,
    } }, .test_fixture);
    const s_z32 = try store.addCFStmt(.{ .assign_literal = .{ .target = l_z32, .value = .{ .i64_literal = .{ .value = 0, .layout_idx = .u32 } }, .next = s_join } }, .test_fixture);
    const s_255 = try store.addCFStmt(.{ .assign_literal = .{ .target = l_255, .value = .{ .i64_literal = .{ .value = 255, .layout_idx = .u64 } }, .next = s_z32 } }, .test_fixture);
    const s_one = try store.addCFStmt(.{ .assign_literal = .{ .target = l_one, .value = .{ .i64_literal = .{ .value = 1, .layout_idx = .u64 } }, .next = s_255 } }, .test_fixture);
    const s_zero = try store.addCFStmt(.{ .assign_literal = .{ .target = l_zero, .value = .{ .i64_literal = .{ .value = 0, .layout_idx = .u64 } }, .next = s_one } }, .test_fixture);
    const root = try store.addCFStmt(.{ .assign_literal = .{
        .target = l_xs0,
        .value = .{ .static_data = .{
            .id = undefined,
            .copies = try store.addOptionalStmtRow(LIR.LiteralExtra, .{ .list_len = 513 }),
        } },
        .next = s_zero,
    } }, .test_fixture);

    const proc = try store.addProcSpec(.{
        .identity = LIR.ProcIdentity.forTest(0),
        .name = store.freshSyntheticSymbol(),
        .args = try store.addLocalSpan(&.{p_flag}),
        .body = .some(root),
        .ret_layout = .u64,
    }, .none);

    var scratch = collections.SingleThreadArena.init(testing.allocator);
    defer scratch.deinit();
    try runProc(&store, &layouts, proc, scratch.allocator());

    var switches: usize = 0;
    var rets = std.ArrayList(LocalId).empty;
    defer rets.deinit(testing.allocator);
    var walk = try BodyClone.ReachableStmts.initWithAllocator(&store, store.getProcSpecImmediate(proc).body.get().?, testing.allocator);
    defer walk.deinit();
    while (try walk.next()) |stmt| {
        const cf = store.getCFStmt(stmt);
        if (cf == .switch_stmt) switches += 1;
        if (cf == .ret) try rets.append(testing.allocator, cf.ret.value);
    }
    try testing.expectEqual(@as(usize, 1), switches);
    try testing.expectEqual(@as(usize, 2), rets.items.len);
}

test "range_prove unwraps derived list_append_unsafe length terms in loop seeds (Z3 #172)" {
    // Regression test for exercism/roc `split-second-stopwatch`:
    //   len0 = list_len(xs0)
    //   xs1  = list_append_unsafe(xs0, elem)   // len_terms[xs1] = derived(len0, +1)
    //   len1 = list_len(xs1)
    //   join loop(i, n) {
    //     if i == n { ret i }
    //     else { next_i = i + 1; cur_n = list_len(xs1); _ = cur_n - next_i; jump loop(next_i, cur_n) }
    //   } in { i = 1; n = len1; jump loop }
    // Seeding `n`'s persisted `.len_of` bounds must unwrap `derived(len0, +1)` to its root + offset;
    // passing the derived NodeId directly to `addFact` reads its dummy `hi = 0` and falsely folds `i == n` to true.
    const testing = std.testing;
    var store = LirStore.init(testing.allocator);
    defer store.deinit();
    var layouts = try layout_mod.Store.init(testing.allocator, .u64);
    defer layouts.deinit();

    const list_layout = try layouts.insertList(.u64);
    const p_xs0 = try store.addLocal(.{ .layout_idx = list_layout });
    const p_elem = try store.addLocal(.{ .layout_idx = .u64 });
    const l_len0 = try store.addLocal(.{ .layout_idx = .u64 });
    const l_xs1 = try store.addLocal(.{ .layout_idx = list_layout });
    const l_len1 = try store.addLocal(.{ .layout_idx = .u64 });
    const l_one = try store.addLocal(.{ .layout_idx = .u64 });
    const l_i = try store.addLocal(.{ .layout_idx = .u64 });
    const l_n = try store.addLocal(.{ .layout_idx = .u64 });
    const l_eq = try store.addLocal(.{ .layout_idx = .bool });
    const l_next_i = try store.addLocal(.{ .layout_idx = .u64 });
    const l_cur_n = try store.addLocal(.{ .layout_idx = .u64 });
    const l_rem = try store.addLocal(.{ .layout_idx = .u64 });

    const jp: JoinPointId = @fromBackingInt(1);

    const s_ret = try store.addCFStmt(.{ .ret = .{ .value = l_i } }, .test_fixture);
    const s_back_jump = try store.addCFStmt(.{ .jump = .{ .target = jp } }, .test_fixture);
    const s_set_back_n = try store.addCFStmt(.{ .set_local = .{ .target = l_n, .value = l_cur_n, .mode = .initialize_join_param, .next = s_back_jump } }, .test_fixture);
    const s_set_back_i = try store.addCFStmt(.{ .set_local = .{ .target = l_i, .value = l_next_i, .mode = .initialize_join_param, .next = s_set_back_n } }, .test_fixture);
    const s_sub = try store.addCFStmt(.{ .assign_low_level = .{
        .target = l_rem,
        .op = .num_int_sub_crash_on_overflow,
        .rc_effect = try store.addRcEffect(.none()),
        .args = try store.addLocalSpan(&.{ l_cur_n, l_next_i }),
        .next = s_set_back_i,
    } }, .test_fixture);
    const s_cur_n = try store.addCFStmt(.{ .assign_low_level = .{
        .target = l_cur_n,
        .op = .list_len,
        .rc_effect = try store.addRcEffect(.none()),
        .args = try store.addLocalSpan(&.{l_xs1}),
        .next = s_sub,
    } }, .test_fixture);
    const s_inc = try store.addCFStmt(.{ .assign_low_level = .{
        .target = l_next_i,
        .op = .num_int_add_crash_on_overflow,
        .rc_effect = try store.addRcEffect(.none()),
        .args = try store.addLocalSpan(&.{ l_i, l_one }),
        .next = s_cur_n,
    } }, .test_fixture);
    const s_loop_sw = try store.addCFStmt(.{ .switch_stmt = .{
        .cond = l_eq,
        .branches = try store.addCFSwitchBranches(&.{.{ .value = 1, .body = s_ret }}),
        .default_branch = s_inc,
    } }, .test_fixture);
    const s_eq = try store.addCFStmt(.{ .assign_low_level = .{
        .target = l_eq,
        .op = .num_is_eq,
        .rc_effect = try store.addRcEffect(.none()),
        .args = try store.addLocalSpan(&.{ l_i, l_n }),
        .next = s_loop_sw,
    } }, .test_fixture);

    const s_enter_jump = try store.addCFStmt(.{ .jump = .{ .target = jp } }, .test_fixture);
    const s_set_init_n = try store.addCFStmt(.{ .set_local = .{ .target = l_n, .value = l_len1, .mode = .initialize_join_param, .next = s_enter_jump } }, .test_fixture);
    const s_set_init_i = try store.addCFStmt(.{ .set_local = .{ .target = l_i, .value = l_one, .mode = .initialize_join_param, .next = s_set_init_n } }, .test_fixture);
    const s_join = try store.addCFStmt(.{ .join = .{
        .id = jp,
        .params = try store.addLocalSpan(&.{ l_i, l_n }),
        .body = s_eq,
        .remainder = s_set_init_i,
    } }, .test_fixture);
    const s_one = try store.addCFStmt(.{ .assign_literal = .{ .target = l_one, .value = .{ .i64_literal = .{ .value = 1, .layout_idx = .u64 } }, .next = s_join } }, .test_fixture);
    const s_len1 = try store.addCFStmt(.{ .assign_low_level = .{
        .target = l_len1,
        .op = .list_len,
        .rc_effect = try store.addRcEffect(.none()),
        .args = try store.addLocalSpan(&.{l_xs1}),
        .next = s_one,
    } }, .test_fixture);
    const s_append = try store.addCFStmt(.{ .assign_low_level = .{
        .target = l_xs1,
        .op = .list_append_unsafe,
        .rc_effect = try store.addRcEffect(.none()),
        .args = try store.addLocalSpan(&.{ p_xs0, p_elem }),
        .next = s_len1,
    } }, .test_fixture);
    const root = try store.addCFStmt(.{ .assign_low_level = .{
        .target = l_len0,
        .op = .list_len,
        .rc_effect = try store.addRcEffect(.none()),
        .args = try store.addLocalSpan(&.{p_xs0}),
        .next = s_append,
    } }, .test_fixture);

    const proc = try store.addProcSpec(.{
        .identity = LIR.ProcIdentity.forTest(0),
        .name = store.freshSyntheticSymbol(),
        .args = try store.addLocalSpan(&.{ p_xs0, p_elem }),
        .body = .some(root),
        .ret_layout = .u64,
    }, .none);

    var scratch = collections.SingleThreadArena.init(testing.allocator);
    defer scratch.deinit();
    try runProc(&store, &layouts, proc, scratch.allocator());

    // The loop exit check `i == n` must survive (n = len(xs0) + 1 can be >= 2)!
    try testing.expect(store.getCFStmtImmediate(s_eq).* == .assign_low_level);
    try testing.expectEqual(LIR.LowLevel.num_is_eq, store.getCFStmtImmediate(s_eq).assign_low_level.op);
    try testing.expect(store.getCFStmtImmediate(s_loop_sw).* == .switch_stmt);
}

test "range prove boundSumRoots deduplicates gathered facts across refreshes, truncations, and stamp wraparound" {
    const testing = std.testing;
    var pass = Pass.init(testing.allocator);
    defer pass.deinit();

    const a: NodeId = 0;
    const b: NodeId = 1;
    const sum_root: NodeId = 2;
    try pass.nodes.append(testing.allocator, .{ .root = a, .off_lo = 0, .off_hi = 0, .lo = 0, .hi = 100 });
    try pass.nodes.append(testing.allocator, .{ .root = b, .off_lo = 0, .off_hi = 0, .lo = 0, .hi = 10 });
    try pass.nodes.append(testing.allocator, .{ .root = sum_root, .off_lo = 0, .off_hi = 0, .lo = 0, .hi = 200 });
    try pass.sums.append(testing.allocator, .{ .root = sum_root, .a = a, .b = b });
    try pass.refresh_set.append(testing.allocator, 0);

    // First refresh: a fact between two closure roots is visited from both ends
    // and gathered once.
    try pass.pushFact(.{ .a = a, .b = b, .c = 5, .origin = .meet });
    try pass.boundSumRoots();
    try testing.expectEqual(@as(u32, 1), pass.edge_gather_stamp);
    try testing.expectEqual(@as(usize, 1), pass.closure_facts.items.len);
    try testing.expectEqual(@as(i128, 15), pass.closure_bounds.items[pass.closure_positions.get(a).?].hi);
    try testing.expectEqual(@as(i128, 25), pass.closure_bounds.items[pass.closure_positions.get(sum_root).?].hi);
    try testing.expectEqual(@as(u32, 1), pass.edge_gather_marks.items[0]);

    // Truncate and replace fact 0, then grow past the previous mark length.
    pass.truncateFacts(0);
    try pass.pushFact(.{ .a = a, .b = b, .c = 2, .origin = .meet });
    try pass.pushFact(.{ .a = sum_root, .b = a, .c = 4, .origin = .meet });
    try pass.boundSumRoots();
    try testing.expectEqual(@as(u32, 2), pass.edge_gather_stamp);
    try testing.expectEqual(@as(usize, 2), pass.closure_facts.items.len);
    try testing.expectEqual(@as(i128, 12), pass.closure_bounds.items[pass.closure_positions.get(a).?].hi);
    try testing.expectEqual(@as(i128, 16), pass.closure_bounds.items[pass.closure_positions.get(sum_root).?].hi);

    // Stamp wraparound clears stale marks (including slots beyond current facts)
    // before restarting at stamp 1 so live facts are still gathered.
    pass.truncateFacts(1);
    pass.edge_gather_marks.items[0] = 1;
    pass.edge_gather_marks.items[1] = 1;
    pass.edge_gather_stamp = std.math.maxInt(u32);
    try pass.boundSumRoots();
    try testing.expectEqual(@as(u32, 1), pass.edge_gather_stamp);
    try testing.expectEqual(@as(usize, 1), pass.closure_facts.items.len);
    try testing.expectEqual(@as(u32, 1), pass.edge_gather_marks.items[0]);
    try testing.expectEqual(@as(u32, 0), pass.edge_gather_marks.items[1]);
    try testing.expectEqual(@as(i128, 12), pass.closure_bounds.items[pass.closure_positions.get(a).?].hi);
    try testing.expectEqual(@as(i128, 22), pass.closure_bounds.items[pass.closure_positions.get(sum_root).?].hi);
}

/// One symbolic value. A node is either a root (its own `root`, carrying
/// inclusive unsigned bounds in `lo`/`hi`) or a bounded affine offset from a
/// root: control reaching the defining statement guarantees
/// `root + off_lo <= value <= root + off_hi` with no wraparound. An exact
/// derivation has equal offsets; a cursor advanced by a masked amount keeps
/// its root with a widened offset window.
const Node = struct {
    root: NodeId,
    off_lo: i128,
    off_hi: i128,
    lo: i128,
    hi: i128,
};

/// Comparison kinds whose branch edges yield ordering facts. Equality
/// asserts both orderings on its holding edge; inequality tightens an
/// ordering already known to be non-strict.
const PredOp = enum {
    lt,
    lte,
    gt,
    gte,
    eq,
    ne,

    fn negated(self: PredOp) PredOp {
        return switch (self) {
            .lt => .gte,
            .lte => .gt,
            .gt => .lte,
            .gte => .lt,
            .eq => .ne,
            .ne => .eq,
        };
    }
};

/// The comparison that defined a Bool local, kept so a later switch on that
/// local can assert the comparison (or its negation) along each arm.
const Pred = struct {
    op: PredOp,
    a: NodeId,
    b: NodeId,
};

/// The arithmetic question that defined a Bool local. Its false switch edge
/// proves that the matching wrapping operation is exact on that path, and
/// its true edge asserts `holds_fact`, the ordering that overflowing means.
const OverflowPred = struct {
    operation: CheckedArithmetic.Operation,
    lhs: NodeId,
    rhs: NodeId,
    operand_layout: layout_mod.Idx,
    predicate_stmt: CFStmtId,
    holds_fact: ?Fact = null,
};

/// A false overflow-predicate edge that proves matching arithmetic exact.
const NoOverflowFact = struct {
    predicate: OverflowPred,
    switch_stmt: CFStmtId,
    edge_head: CFStmtId,
};

/// A same-sign constant checked chain whose defining statement can be
/// combined with the immediately following checked operation.
const ArithmeticChain = struct {
    operation: CheckedArithmetic.Operation,
    base: LocalId,
    constant: i128,
    stmt: CFStmtId,
};

/// Symbolic knowledge about one local at one program point.
const Binding = struct {
    node: NodeId,
    pred: ?Pred = null,
    overflow_pred: ?OverflowPred = null,
    arithmetic_chain: ?ArithmeticChain = null,
};

/// Where an ordering fact's justification lives.
const FactOrigin = union(enum) {
    /// Asserted by taking one arm of this switch statement.
    branch: CFStmtId,
    /// Established by running this statement, so it holds only where the
    /// statement dominates.
    definition: CFStmtId,
    /// Rests on no single statement: met over a merge's incoming edges
    /// (whose copies may differ in origin) or derived from other facts and
    /// value ranges already in the fact base.
    meet,
};

/// One ordering fact between root nodes: `value(a) <= value(b) + c`.
/// A fact without its origin, for recognizing one seeded twice.
const FactKey = struct {
    a: NodeId,
    b: NodeId,
    c: i128,
    assumed: u64,
};

const Fact = struct {
    a: NodeId,
    b: NodeId,
    c: i128,
    origin: FactOrigin,
    /// The round's pending length assumptions this fact rests on, as bits
    /// of their seeding order (bit 63 stands for any assumption past the
    /// first 63). A fact derived through the fact graph inherits the bits of
    /// every fact the derivation touched.
    assumed: u64 = 0,
};

/// Bit for an assumption whose index exceeds the mask; nothing resting on
/// it can verify this round.
const unknown_assumption_bit: u64 = 1 << 63;

const EdgeFact = union(enum) {
    ordering: Fact,
    no_overflow: NoOverflowFact,
    /// Both orderings between the two nodes hold along this edge.
    equal: EqualityEdge,
    /// The two nodes differ along this edge: an ordering between them known
    /// to be non-strict becomes strict.
    unequal: EqualityEdge,
};

const EqualityEdge = struct {
    a: NodeId,
    b: NodeId,
    switch_stmt: CFStmtId,
};

/// A root standing for the mathematical sum of two other roots.
const SumRoot = struct {
    root: NodeId,
    a: NodeId,
    b: NodeId,
    /// The previous sum touching this sum's root, `a`, and `b`, in that
    /// order, under `Pass.sum_heads`; absent ends each chain.
    prev: [3]OptionalU32 = @splat(.none),
    /// The `Pass.closure_group_valid` index under which this sum's facts were
    /// last stated on the path; absent or pointing to `false` means they may
    /// be missing or stale.
    fresh_group: OptionalU32 = .none,
};
const OptionalU32 = collections.OptionalU32;

/// One entry in a root's intrusive watch chain: a `ClosureGroup` whose
/// `boundSumRoots` closure included this root, invalidated when a fact on
/// this root is pushed or popped.
const RootWatch = struct {
    group: u32,
    next: OptionalU32,
};

/// Constant bounds of a root under the path facts, with the assumptions
/// each bound's derivation touched.
const RootBounds = struct {
    lo: i128,
    hi: i128,
    lo_assumed: u64,
    hi_assumed: u64,
    /// The relaxation step of `boundSumRoots` that last moved each bound.
    lo_moved: u32 = 0,
    hi_moved: u32 = 0,
};

/// A path fact `a <= b + c` between two roots of a sum closure, each named
/// by its position in the closure.
const ClosureFact = struct {
    a: u32,
    b: u32,
    c: i128,
    assumed: u64,
    /// The relaxation step that last relaxed this fact.
    relaxed: u32 = 0,
};

/// A sum being refreshed, its root and operands named by their positions in
/// the closure.
const ClosureSum = struct {
    root: u32,
    a: u32,
    b: u32,
    /// The relaxation step that last relaxed this sum.
    relaxed: u32 = 0,
};

/// Saved path-environment entry for backtracking.
const Undo = struct {
    local: LocalId,
    prev: ?Binding,
};

/// One pending single-predecessor walk continuation.
const Frame = struct {
    stmt: CFStmtId,
    facts_len: usize,
    no_overflow_facts_len: usize,
    undo_len: usize,
    /// `nodes.items.len` at the branch point that pushed this frame (0 for the
    /// initial region-head frame). Any local whose binding node id is strictly
    /// below this value was already bound before the branch split.
    branch_nodes_len: u32 = 0,
    /// Path fact asserted by the branch edge leading here, if any.
    edge_fact: ?EdgeFact,
};

/// One jump statement and its target, collected during the pre-scan.
const JumpRecord = struct {
    target: JoinPointId,
    stmt: CFStmtId,
};

const ProofClaim = union(enum) {
    ordering: struct { a: NodeId, b: NodeId, m: i128 },
    no_overflow: NoOverflowFact,
};

/// Debug-only record of one applied rewrite and the path claim that justified
/// it. Certified independently at the end of the round.
const ProofRecord = struct {
    stmt: CFStmtId,
    claim: ProofClaim,
    facts_start: u32,
    facts_len: u32,
};

/// One synthesized upper bound `value <= root + c` carried through a merge.
const MeetBound = struct {
    root: NodeId,
    c: i128,
    /// Pending assumptions the bound's derivation touched.
    assumed: u64 = 0,
};

/// Best slack a bounds query has found to one root, with the pending
/// assumptions the path that found it touched.
const QueryBest = struct {
    c: i128,
    assumed: u64 = 0,
    /// On the `relaxFrom` worklist already.
    queued: bool = false,
    /// Times the root has come off the `relaxFrom` worklist.
    visits: u32 = 0,
};

/// Index links of one path fact, see `Pass.fact_links`.
const FactLink = struct {
    fwd_prev: OptionalU32,
    bwd_prev: OptionalU32,
};

/// Bound on synthesized upper bounds per met local.
const meet_bound_cap: usize = 6;

/// What a hoisted length test compares a list's length against.
const HoistBase = union(enum) {
    /// A literal, folded into the test's slack.
    constant,
    /// An integer local that holds one value from the loop's entry to its
    /// exit.
    local: LocalId,
    /// The length of the list a local holds from the loop's entry to its
    /// exit.
    length: LocalId,
};

/// A test that, made once where a loop is entered, decides a comparison or
/// a checked operation the loop makes on every pass: `base <= against + c`,
/// where a constant base stands for zero. See "Hoisted length tests".
const HoistDemand = struct {
    join: JoinPointId,
    against: HoistAgainst,
    base: HoistBase,
    c: i128,
};

/// What a hoisted test compares its base against.
const HoistAgainst = union(enum) {
    /// The literal `c` alone: `base <= c`, a limit test.
    limit,
    /// The length of the list a local holds where the loop is entered:
    /// `base <= len(list) + c`. A carried list is a parameter the loop
    /// rebinds, so the test holds on every pass only when no back edge
    /// passes a shorter list.
    length: struct { list: LocalId, carried: bool },
    /// An integer local that holds one value from the loop's entry to its
    /// exit: `base <= value + c`, with `c` at most zero.
    value: LocalId,
};

/// A guard the proof rounds have yet to confirm: see "Hoisted length tests".
const GuardTrial = struct {
    loop_id: JoinPointId,
    guard_id: JoinPointId,
    /// The join statements of the loop and of its copy.
    loop_stmt: CFStmtId,
    copy_stmt: CFStmtId,
    /// The loop's remainder before the guard wrapped it.
    remainder: CFStmtId,
};

/// Bound on the length tests one proof round collects.
const hoist_demand_cap: usize = 64;
/// Bound on the lists or the bases one comparison's demands pair up.
const hoist_term_cap: usize = 8;
/// The largest distance between a local base and the length it is tested
/// against: the test adds or subtracts it, and a length is below `2^63`.
const hoist_offset_cap: i128 = 1 << 32;

/// A length, an integer local or a literal at or below one side of an
/// undecided claim: `value(root) <= side + c`. For a literal, `root` is the
/// value whose least value is the literal.
const HoistFloor = struct { against: HoistAgainst, root: NodeId, c: i128 };
/// A value that bounds the other side: `side <= value(root) + c`, where
/// `root` is the base's value.
const HoistValue = struct { base: HoistBase, root: NodeId, c: i128 };

/// A merge bound in round-stable form: node ids die at every round reset,
/// so bounds that must cross rounds are keyed by what the roots denote.
const StableBase = union(enum) {
    /// The length of the list held by this single-assignment local.
    len_of: LocalId,
    /// The value of this single-assignment integer local.
    value_of: LocalId,
    /// An absolute constant bound.
    constant,
};

const StableBound = struct {
    base: StableBase,
    c: i128,
};

/// A round-stable lower bound on the length of a list-valued loop parameter:
/// `base + c <= len(param)`. Length facts are loop invariants—nothing on a
/// back edge re-derives them from branch conditions—so they are proved by
/// induction: a candidate discovered on the entry edges is seeded as an
/// assumption, and promoted only once a round re-derives it on every edge
/// (entry edges seed-free, back edges under the assumption). Rounds with
/// unverified assumptions in play apply no rewrites.
const LenInvariant = struct {
    base: StableBase,
    /// `base - c <= len`, matching the fact form `base <= len + c`.
    c: i128,
    /// Whether the bounded quantity is a list parameter's length (lower bound),
    /// an integer parameter's value (lower bound), or an integer parameter's
    /// value (upper bound `param <= base + c`).
    kind: enum(u8) { length, value, upper } = .length,
    status: enum(u8) { pending, verified, dead },
    /// Re-derived on every captured edge this round.
    hit: bool,
    /// Number of times a pending `.upper` invariant's slack was widened to
    /// match a weaker back-edge bound (e.g., entry `<= 65534`, body `<= 65535`).
    widens: u8 = 0,
    /// Widened during the current assumption round; retried next round instead
    /// of dying immediately.
    widened: bool = false,
    /// This round's bit for the assumption, when seeded pending.
    assume_bit: u64 = 0,
    /// Assumptions the re-derivations rested on. An invariant verifies once
    /// every assumption it used is itself or has verified; resting on one
    /// that died kills it too.
    hit_deps: u64 = 0,
    /// The progress epoch in which this invariant last failed verification;
    /// it is seeded again only after a later epoch rewrites a statement or
    /// persists a new bound and reaches its fixpoint.
    died_epoch: u32 = 0,
};

/// Cross-round bounds of one loop parameter: the bounds every jump into its
/// join proved in a round, and the invariants assumed and verified across
/// rounds. Each list holds up to `meet_bound_cap`; storage follows use,
/// since a procedure persists one of these per loop parameter.
const LoopBounds = struct {
    items: []StableBound = &.{},
    len: usize = 0,
    /// Lower bounds `base <= value + c` of an integer parameter.
    lower_items: []StableBound = &.{},
    lower_len: usize = 0,
    len_items: []LenInvariant = &.{},
    len_count: usize = 0,

    fn ensureCapacity(self: *LoopBounds, allocator: Allocator, bounds: usize, lower: usize, invariants: usize) ResourceError!void {
        if (self.items.len < bounds) {
            const grown = try allocator.alloc(StableBound, bounds);
            @memcpy(grown[0..self.len], self.items[0..self.len]);
            allocator.free(self.items);
            self.items = grown;
        }
        if (self.lower_items.len < lower) {
            const grown = try allocator.alloc(StableBound, lower);
            @memcpy(grown[0..self.lower_len], self.lower_items[0..self.lower_len]);
            allocator.free(self.lower_items);
            self.lower_items = grown;
        }
        if (self.len_items.len < invariants) {
            const grown = try allocator.alloc(LenInvariant, invariants);
            @memcpy(grown[0..self.len_count], self.len_items[0..self.len_count]);
            allocator.free(self.len_items);
            self.len_items = grown;
        }
    }

    fn deinit(self: *LoopBounds, allocator: Allocator) void {
        allocator.free(self.items);
        allocator.free(self.lower_items);
        allocator.free(self.len_items);
    }
};

/// Roots a bounds query can reach before normalization; wider than a meet
/// keeps, so the constant bound among them is never crowded out.
const query_bound_cap: usize = 32;

const MeetBounds = struct {
    items: [meet_bound_cap]MeetBound = undefined,
    len: usize = 0,

    fn append(self: *MeetBounds, bound: MeetBound) void {
        if (self.len < meet_bound_cap) {
            self.items[self.len] = bound;
            self.len += 1;
        }
    }

    fn slice(self: *const MeetBounds) []const MeetBound {
        return self.items[0..self.len];
    }
};

/// Meet of one local's value across a merge's incoming edges: every edge
/// binds the local within this window of the same root, or the window is
/// invalid and only the upper bounds that every edge can prove against a
/// common root survive (a loop cursor bounded by the same list length on the
/// entry and back edges, say).
const EnvMeet = struct {
    local: LocalId,
    /// When set, the entry describes this field of the struct the local
    /// holds rather than the local itself, keyed by the struct's root in
    /// `field_values`.
    field: ?u32 = null,
    root: NodeId,
    off_lo: i128,
    off_hi: i128,
    valid: bool,
    /// True when this merge is a complete simple-diamond merge and `local` was
    /// already bound before the diamond split and is never modified on any arm
    /// of the diamond. Subsequent edges share the exact same binding, so
    /// per-edge bound queries are skipped.
    unchanged: bool = false,
    bounds: MeetBounds,
    /// Lower bounds `root <= value + c` provable for an integer local on
    /// every captured edge, in the same fact form as `len_bounds`.
    lower: MeetBounds,
    /// Pooled optional `MeetBounds` indices into `Pass.meet_bounds_pool` for
    /// the rarely-populated lists (loop-param any-edge bounds, list length
    /// bounds, and mixed constant/non-constant edge bounds).
    bounds_any: OptionalU32 = .none,
    lower_any: OptionalU32 = .none,
    len_bounds: OptionalU32 = .none,
    len_bounds_any: OptionalU32 = .none,
    nonconst_bounds: OptionalU32 = .none,
    nonconst_lower: OptionalU32 = .none,
    /// A non-constant edge has been captured, so the two lists above are a
    /// meet rather than empty for lack of one.
    nonconst_edges: bool = false,
    /// The constants the constant edges bound the local to.
    const_values: [meet_const_cap]i128 = undefined,
    const_len: u8 = 0,
    /// More distinct constants arrived than `const_values` holds, or an edge
    /// carried no binding for the local, so the lists above say nothing.
    const_unusable: bool = false,

    fn noteConstant(self: *EnvMeet, value: i128) void {
        for (self.const_values[0..self.const_len]) |seen| {
            if (seen == value) return;
        }
        if (self.const_len == meet_const_cap) {
            self.const_unusable = true;
            return;
        }
        self.const_values[self.const_len] = value;
        self.const_len += 1;
    }
};

/// Distinct constant edges one met local keeps track of.
const meet_const_cap: usize = 4;

/// Bound on locals carried through one merge's environment meet.
const merge_env_cap: usize = 128;
/// Struct fields considered when a struct local's fields meet.
const max_struct_meet_fields: u32 = 16;

/// Accumulated meet state of one merge head: the facts present on every
/// captured incoming edge, and the per-local value meet of the path
/// environment. A merge only seeds its region when every predecessor was
/// captured, so a missing edge (a loop back edge captured mid-walk, say)
/// keeps the merge at bottom for the round.
const MergeState = struct {
    /// Captured this round. A state from an earlier round keeps its lists'
    /// memory: the pass runs on an arena, where a freed list returns
    /// nothing, so the lists are cleared and refilled rather than remade.
    live: bool,
    captures: u32,
    facts: std.ArrayList(Fact),
    /// The all-edge meet of the facts in round-stable form, for persisting
    /// across rounds; `facts` keeps the raw meet for in-round seeding, which
    /// only helps when the edges share the head's region and its node ids.
    stable: LoopFacts,
    env: std.ArrayList(EnvMeet),
    /// Facts held by every captured edge arriving from OUTSIDE the merge
    /// head's own region, in round-stable form. For a loop join these are
    /// its entry edges; a fact between round-stable single-assignment values
    /// that holds on entry is a loop invariant outright, because nothing in
    /// the loop can reassign the values it relates. Entry edges may arrive
    /// from different walk regions, whose nodes for the same value differ,
    /// so the meet is taken on what the nodes denote rather than on node ids.
    entry_captures: u32,
    entry_stable: LoopFacts,
};

/// One endpoint of a cross-round persisted fact, in round-stable form.
/// Constants are interned into `Pass.stable_consts` so `StableTerm` is 8 B
/// instead of 32 B, cutting `StableFact` from 96 B to 48 B and `StableFactKey`
/// from 80 B to 32 B.
const StableTerm = union(enum) {
    /// The value of this integer local: a single-assignment local anywhere,
    /// or a reassignable local within a loop whose body never assigns it.
    value_of: LocalId,
    /// The length of the list held by this local, under the same rule.
    len_of: LocalId,
    /// Index into `Pass.stable_consts`.
    constant: u32,
};

/// A persisted fact `value(a) <= value(b) + c` between round-stable terms,
/// re-seeded into its loop body each round (whose walk always precedes its
/// back-edge captures, so in-round meets can never deliver it).
const StableFact = struct {
    a: StableTerm,
    b: StableTerm,
    c: i128,
    assumed: u64 = 0,
};

/// The endpoints of a stable fact, which identify it in a persisted list:
/// a list holds one fact per pair of endpoints (see `Pass.weakenFacts`).
const FactEndpoints = struct {
    a: StableTerm,
    b: StableTerm,
};

/// Bound on persisted facts per loop join.
const loop_fact_cap: usize = 256;

/// A list of stable facts with room for `loop_fact_cap`; `items` is the
/// storage held, `len` the live prefix. Thousands of merge heads each
/// persist one, most well under the cap, so storage follows use: it grows
/// by half at least, which bounds the copies an arena keeps.
const LoopFacts = struct {
    items: []StableFact = &.{},
    len: usize = 0,

    fn ensureCapacity(self: *LoopFacts, allocator: Allocator, needed: usize) ResourceError!void {
        if (self.items.len >= needed) return;
        const grown = try allocator.alloc(StableFact, @min(loop_fact_cap, @max(needed, self.items.len + self.items.len / 2)));
        @memcpy(grown[0..self.len], self.items[0..self.len]);
        allocator.free(self.items);
        self.items = grown;
    }

    fn deinit(self: *LoopFacts, allocator: Allocator) void {
        allocator.free(self.items);
    }

    /// Copy the live prefix.
    fn assign(dst: *LoopFacts, allocator: Allocator, src: *const LoopFacts) ResourceError!void {
        try dst.ensureCapacity(allocator, src.len);
        @memcpy(dst.items[0..src.len], src.items[0..src.len]);
        dst.len = src.len;
    }
};

/// Identity of a stable fact without its bookkeeping, for the sets the
/// stabilizations and meets dedupe and intersect through.
const StableFactKey = struct {
    a: StableTerm,
    b: StableTerm,
    c: i128,
};

fn stableFactKey(fact: StableFact) StableFactKey {
    return .{ .a = fact.a, .b = fact.b, .c = fact.c };
}

inline fn packStableTerm(term: StableTerm) u64 {
    return switch (term) {
        .value_of => |local| (@as(u64, 0) << 32) | @backingInt(local),
        .len_of => |local| (@as(u64, 1) << 32) | @backingInt(local),
        .constant => |idx| (@as(u64, 2) << 32) | idx,
    };
}

inline fn mix64(x: u64) u64 {
    var h = x;
    h ^= h >> 30;
    h *%= 0xbf58476d1ce4e5b9;
    h ^= h >> 27;
    h *%= 0x94d049bb133111eb;
    h ^= h >> 31;
    return h;
}

inline fn hashI128(value: i128) u64 {
    const bits: u128 = @bitCast(value);
    const lo: u64 = @truncate(bits);
    const hi: u64 = @truncate(bits >> 64);
    return mix64(lo ^ (hi *% 0x9e3779b97f4a7c15));
}

const StableFactKeyContext = struct {
    pub fn hash(_: @This(), key: StableFactKey) u64 {
        const a = packStableTerm(key.a);
        const b = packStableTerm(key.b);
        return mix64(mix64(a ^ (b *% 0x9e3779b97f4a7c15)) ^ hashI128(key.c));
    }

    pub fn eql(_: @This(), a: StableFactKey, b: StableFactKey) bool {
        return packStableTerm(a.a) == packStableTerm(b.a) and
            packStableTerm(a.b) == packStableTerm(b.b) and
            a.c == b.c;
    }
};

const FactEndpointsContext = struct {
    pub fn hash(_: @This(), key: FactEndpoints) u64 {
        return mix64(packStableTerm(key.a) ^ (packStableTerm(key.b) *% 0x9e3779b97f4a7c15));
    }

    pub fn eql(_: @This(), a: FactEndpoints, b: FactEndpoints) bool {
        return packStableTerm(a.a) == packStableTerm(b.a) and
            packStableTerm(a.b) == packStableTerm(b.b);
    }
};

const FactKeyContext = struct {
    pub fn hash(_: @This(), key: FactKey) u64 {
        const ab: u64 = (@as(u64, key.a) << 32) | key.b;
        return mix64(mix64(ab ^ (key.assumed *% 0x9e3779b97f4a7c15)) ^ hashI128(key.c));
    }

    pub fn eql(_: @This(), a: FactKey, b: FactKey) bool {
        return a.a == b.a and a.b == b.b and a.c == b.c and a.assumed == b.assumed;
    }
};

const I128Context = struct {
    pub fn hash(_: @This(), key: i128) u64 {
        return hashI128(key);
    }

    pub fn eql(_: @This(), a: i128, b: i128) bool {
        return a == b;
    }
};

/// Normalized root-level result of `relaxFresh(root, dir)` before adding a
/// specific node's offset (`off_hi`/`off_lo`) and checking `natural_hi`/`own.lo`.
const RootBoundsSummary = struct {
    has_reached_const: bool = false,
    reached_const_c: i128 = 0,
    reached_const_assumed: u64 = 0,
    nonconst: MeetBounds = .{},
};

/// Bound on persisted per-merge env locals.
const merge_env_persist_cap: usize = 128;

/// One local's stable upper bounds carried across rounds for a merge head.
const StoredEnvBound = struct {
    local: LocalId,
    bounds: [meet_bound_cap]StableBound,
    len: usize,
    /// Lower bounds `base <= value + c`, a constant base standing for zero.
    lower: [meet_bound_cap]StableBound,
    lower_len: usize,
};

/// Last round's stabilized env meet of one merge head, seeded when the
/// region must walk before its captures complete.
const MergeEnvBounds = struct {
    items: []StoredEnvBound = &.{},
    len: usize = 0,

    /// Storage follows use, as for `LoopFacts`.
    fn ensureCapacity(self: *MergeEnvBounds, allocator: Allocator, needed: usize) ResourceError!void {
        if (self.items.len >= needed) return;
        const grown = try allocator.alloc(StoredEnvBound, @min(merge_env_persist_cap, @max(needed, self.items.len + self.items.len / 2)));
        @memcpy(grown[0..self.len], self.items[0..self.len]);
        allocator.free(self.items);
        self.items = grown;
    }

    fn deinit(self: *MergeEnvBounds, allocator: Allocator) void {
        allocator.free(self.items);
    }
};

const Pass = struct {
    store: *LirStore,
    layouts: *const layout_mod.Store,
    allocator: Allocator,

    // Per-proc, per-round state. Reset by `resetRound`.
    nodes: std.ArrayList(Node),
    facts: std.ArrayList(Fact),
    no_overflow_facts: std.ArrayList(NoOverflowFact),
    global_env: collections.DenseMap(LocalId, Binding),
    path_env: collections.DenseMap(LocalId, Binding),
    undo: std.ArrayList(Undo),
    len_terms: collections.DenseMap(NodeId, NodeId),
    assign_counts: collections.DenseMap(LocalId, u32),
    /// Source local of every `ref.local` alias, so a stable term can name
    /// the value a chain of single-assignment aliases denotes rather than
    /// whichever alias first computed it.
    alias_of: collections.DenseMap(LocalId, LocalId),
    pred_counts: collections.DenseMap(CFStmtId, u32),
    jump_counts: collections.DenseMap(JoinPointId, u32),
    join_stmts: collections.DenseMap(JoinPointId, CFStmtId),
    visited: collections.DenseMap(CFStmtId, void),
    region_seen: collections.DenseMap(CFStmtId, void),
    regions: std.ArrayList(CFStmtId),
    frames: std.ArrayList(Frame),
    joins_in_order: std.ArrayList(CFStmtId),
    jump_records: std.ArrayList(JumpRecord),
    merge_states: collections.DenseMap(CFStmtId, MergeState),
    /// Recycled `MergeState` buffers from acyclic merges already consumed by
    /// `seedFromMerge` this round, reused by downstream merges without fresh
    /// heap allocations.
    free_merge_states: std.ArrayList(MergeState) = .empty,
    /// Round-scoped pool for rarely-populated `EnvMeet` bound lists.
    meet_bounds_pool: std.ArrayList(MeetBounds) = .empty,
    /// Procedure-scoped table of interned `i128` constants referenced by
    /// `StableTerm.constant`, cleared alongside persisted `LoopFacts`.
    stable_consts: std.ArrayList(i128) = .empty,
    stable_const_map: std.HashMap(i128, u32, I128Context, std.hash_map.default_max_load_percentage),
    /// Round-scoped cache mapping non-zero `stable_consts` index -> shared
    /// constant `NodeId`, so seeding stable facts reuses constant nodes and
    /// `fact_seen` deduplicates them across sequential merges.
    stable_const_nodes: collections.EpochColumn(u32, NodeId, .internal) = .{},
    body_joins: collections.DenseMap(CFStmtId, JoinPointId),
    /// Join bodies other paths also arrive at without a jump.
    shared_join_bodies: collections.DenseMap(CFStmtId, void),
    len_roots: collections.EpochColumn(NodeId, LocalId, .internal) = .{},
    value_roots: collections.EpochColumn(NodeId, LocalId, .internal) = .{},
    /// Cross-round bounds per (loop join, parameter).
    loop_bounds: PairMap(JoinPointId, LoopBounds),
    loop_facts: collections.DenseMap(JoinPointId, LoopFacts),
    /// The round's shared root for constant bounds, made on first use.
    zero_node: ?NodeId = null,
    /// Upper bounds of a merged value that hold whenever the value is not
    /// zero, keyed by the value's root (see `EnvMeet.nonconst_bounds`). A
    /// branch edge that puts the value at or above one asserts them.
    nonzero_bounds: collections.DenseMap(NodeId, MeetBounds),
    /// Per merge head: last round's all-edge fact intersection in stable
    /// form, seeded when the merge must walk before its captures complete
    /// (a forced loop-body or cycle-interior region). Facts held by every
    /// path in a round still hold after rewrites, which only remove paths;
    /// round one's intersections are seed-free, grounding the induction.
    merge_facts: collections.DenseMap(CFStmtId, LoopFacts),
    /// Per merge head: last round's env meet in stable form, seeded with
    /// merge_facts under the same induction.
    merge_env: collections.DenseMap(CFStmtId, MergeEnvBounds),
    /// Field reads unified by (struct value root, field index): reading the
    /// same field of the same struct value yields the same value, so every
    /// read site shares one node and facts proved through one site's read
    /// reach the others.
    field_values: PairMap(NodeId, FieldValue),
    /// Roots of constructed structs, whose fields `field_values` records.
    struct_roots: collections.DenseMap(NodeId, void),
    /// The node each loop parameter was bound to when its join's body was
    /// seeded this round, keyed by (join, param). A back edge
    /// into that same join carrying that very value brings the parameter
    /// back unchanged, so the join's entry edges' bounds hold on it too.
    seeded_param_roots: PairMap(JoinPointId, NodeId),
    /// Roots of those nodes, so merges keep a parameter's identity even
    /// before any fact mentions it.
    seeded_param_root_set: collections.DenseMap(NodeId, void),
    /// Sum roots by operand root pair, so every addition of the same two
    /// values shares one root for the round.
    sum_roots: PairMap(NodeId, NodeId),
    sums: std.ArrayList(SumRoot),
    /// Per root, the most recent sum whose root or operand it is this
    /// round, if any: the sums' derived facts touch only these roots, so a
    /// query reaching none of them cannot be changed by deriving them.
    /// Indexed by root; grown as sums appear. Emptied every round, so it
    /// empties by advancing an epoch.
    sum_heads: collections.EpochColumn(NodeId, u32, .internal),
    /// Sums whose facts the current query needs stated, by index.
    refresh_set: std.ArrayList(u32),
    /// Per sum, the `refresh_stamp` under which it joined `refresh_set`.
    refresh_marks: std.ArrayList(u32),
    refresh_stamp: u32 = 0,
    /// Per refresh closure group, whether no fact touching any non-constant
    /// root of its closure has been pushed or popped since it was stated.
    closure_group_valid: std.ArrayList(bool) = .empty,
    /// Intrusive watch chains from each watched root to the closure groups
    /// depending on it; cleared in O(1) on first invalidation and per round.
    root_watches: std.ArrayList(RootWatch) = .empty,
    watch_heads: collections.EpochColumn(NodeId, OptionalU32, .internal) = .{},
    /// Whether `addFact` dropped a fact at `max_facts` since the last time the
    /// stack was below the cap.
    facts_hit_cap: bool = false,
    /// Per root in the sums' closure, its position in the closure, which
    /// indexes `query_queue` and `closure_bounds`.
    closure_positions: collections.EpochColumn(NodeId, u32, .internal) = .{},
    /// Per closure position, the root's bounds from `boundSumRoots`.
    closure_bounds: std.ArrayList(RootBounds) = .empty,
    /// The path facts between closure roots, in the order gathered, and the
    /// sums of `refresh_set`, in its order.
    closure_facts: std.ArrayList(ClosureFact) = .empty,
    closure_sums: std.ArrayList(ClosureSum) = .empty,
    /// Debug builds only: the closure's bounds relaxed without skipping, to
    /// check `closure_bounds` against.
    closure_check: std.ArrayList(RootBounds) = .empty,
    /// Per path fact, the `edge_gather_stamp` under which `boundSumRoots`
    /// gathered it.
    edge_gather_marks: std.ArrayList(u32),
    edge_gather_stamp: u32 = 0,
    /// Whether the last `relaxFrom` reached a root `sum_heads` lists.
    reached_sum_end: bool = false,
    refreshing_sums: bool = false,
    /// Reassignable locals bound to a root (their value, or their list's
    /// length term) this round. A loop whose body never assigns such a
    /// local may treat entry facts about it as invariants; the binding is
    /// re-checked at use because these are not rewound with the path.
    path_value_roots: collections.EpochColumn(NodeId, LocalId, .internal) = .{},
    path_len_roots: collections.EpochColumn(NodeId, LocalId, .internal) = .{},
    /// (loop join id, local) pairs where the local is assigned on some path
    /// around the loop: from the join's body back to a jump to the join.
    join_assigned: PairMap(LocalId, void),
    /// Per loop join, how many of its jumps are back edges (jumps on a path
    /// around the loop); the rest are entry edges.
    back_jumps: collections.DenseMap(JoinPointId, u32),
    /// The merge head whose region is currently being walked; captures into
    /// it from within are its own back or interior edges.
    current_region: ?CFStmtId,
    /// The statement that defines each `ref.local` alias `alias_of` lists.
    alias_defs: collections.DenseMap(LocalId, CFStmtId),
    /// A statement that defines each local the procedure's statements
    /// define: the one that does, for a single-assignment local.
    def_stmts: collections.DenseMap(LocalId, CFStmtId),
    /// Locals some `init_uninitialized` statement defines: reading one is
    /// only valid where its initialization condition holds.
    uninit_locals: collections.DenseMap(LocalId, void),
    /// The innermost loop whose cycle each statement lies on.
    cycle_of: collections.DenseMap(CFStmtId, JoinPointId),
    /// Joins whose body encloses a loop.
    enclosing_loops: collections.DenseMap(JoinPointId, void),
    /// (local, loop join) pairs where a statement in the join's body defines
    /// the local, and the pairs where a statement on the join's cycle reads
    /// it, computed for the joins in `body_locals_ready`.
    body_defined: PairMap(LocalId, void),
    cycle_read: PairMap(LocalId, void),
    body_locals_ready: collections.DenseMap(JoinPointId, void),
    /// Per root, the integer local most recently bound to exactly that
    /// root's value, and per length term, the list local a `list_len` most
    /// recently read it from. A root's value or a term's length may have
    /// many names; these are the ones nearest the statement being walked,
    /// re-checked against the path's bindings wherever they are used.
    exact_ints: collections.DenseMap(NodeId, LocalId),
    len_readers: collections.DenseMap(NodeId, LocalId),
    /// (loop join, list parameter) pairs where some back edge this round
    /// passed a list not proved at least as long as the one the pass began
    /// with.
    shrinking_params: PairMap(JoinPointId, void),
    /// Length terms some `list_len` read through an element descriptor.
    dyn_len_terms: collections.DenseMap(NodeId, void),
    /// The length tests this round's undecided comparisons ask for.
    hoist_demands: std.ArrayList(HoistDemand) = .empty,
    /// Loops a length test already guards, and the copies it guards: each is
    /// versioned at most once per procedure.
    hoisted_joins: collections.DenseMap(JoinPointId, void),
    /// Locals the procedure's hoisted tests and loop copies made.
    new_locals: std.ArrayList(LocalId) = .empty,
    /// The switches of the procedure's hoisted tests. Their failing edge
    /// states nothing.
    guard_switches: collections.DenseMap(CFStmtId, void),
    /// Guards made at the last fixpoint, to be confirmed at the next.
    guard_trials: std.ArrayList(GuardTrial) = .empty,
    /// What the procedure being proved has cost so far.
    work: WorkStats = .{},
    /// Innermost join whose body lexically contains each statement. A jump to
    /// a loop head from a region inside that loop's body is a back edge even
    /// when a nested join's region lies between; only jumps from outside the
    /// body are entry edges.
    enclosing_join: collections.DenseMap(CFStmtId, JoinPointId),
    /// For each join declared inside another join's body, that outer join.
    join_parent: collections.DenseMap(JoinPointId, JoinPointId),
    /// The round seeds_grew what later rounds are seeded with: it
    /// admitted a persisted bound, fact, or environment entry (see
    /// "Persisted state lattice"), admitted or revived an invariant to
    /// assume, or resolved assumed ones. Only such a round, a round that
    /// rewrote, or one that deferred a rewrite asks for another round.
    seeds_grew: bool,
    /// Assumed invariants whose status this round changed (admission as
    /// pending aside, which grows the persisted lists): debug builds hold
    /// every round that asks for another to some one-way progress.
    invariant_moves: u32 = 0,
    /// An unverified invariant was seeded this round: nothing is persisted
    /// from the round, and a rewrite whose proof rests on an assumption
    /// (see `proof_assumed`) waits until the assumption is promoted or
    /// discarded.
    live_pending: bool,
    /// A provable rewrite waited on an assumption; forces another round.
    deferred_rewrites: bool,
    /// Counts the rounds of this procedure that rewrote a statement or
    /// persisted new bounds, so a failed invariant can tell whether the
    /// facts have grown since it failed.
    progress_epoch: u32,
    scratch: std.ArrayList(CFStmtId),
    /// The prescan's visited statements.
    prescan_seen: collections.DenseMap(CFStmtId, void),
    /// `scanJoinNesting`'s work stack, visited statements and successor
    /// buffer.
    nesting_stack: std.ArrayList(NestingItem) = .empty,
    nesting_seen: collections.DenseMap(CFStmtId, void),
    nesting_successors: std.ArrayList(CFStmtId) = .empty,
    /// Reachable statements and predecessors for the loop-cycle scans.
    loop_scan: LoopScan,
    /// Exact backward liveness of multi-assign locals at merge heads, built in
    /// `prescanProc` and reused across unchanged-CFG rounds.
    merge_liveness: MergeLiveness,
    /// Best slack reached per root in the current `relaxFrom` walk, indexed
    /// directly by `NodeId` and cleared in O(1) via epoch bump, together with
    /// the dense list of roots reached during that walk.
    query_best: collections.EpochColumn(NodeId, QueryBest, .internal) = .{},
    query_reached: std.ArrayList(NodeId) = .empty,
    /// The slacks one operand's walk reached, kept while `relateSumsByOperands`
    /// walks from the other operand.
    operand_slack: collections.DenseMap(NodeId, QueryBest),
    /// Worklist of `relaxFrom`: roots whose best slack improved and whose
    /// edges are still to be relaxed.
    query_queue: std.ArrayList(NodeId),
    /// The facts under the root `relaxFrom` is relaxing, oldest last.
    query_edges: std.ArrayList(u32),
    /// Per path fact, the previous fact with the same left root and the
    /// previous with the same right root, so a query walks only the facts
    /// touching the roots it reaches. Parallel to `facts`.
    fact_links: std.ArrayList(FactLink),
    /// Per root, the most recent path fact whose left root (`fwd_heads`)
    /// or right root (`bwd_heads`) it is, if any. Indexed by root; grown
    /// absent (zero) as roots appear.
    fwd_heads: std.ArrayList(OptionalU32),
    bwd_heads: std.ArrayList(OptionalU32),
    /// The facts seeded into the region so far, while `seeding`.
    fact_seen: std.HashMap(FactKey, void, FactKeyContext, std.hash_map.default_max_load_percentage),
    seeding: bool = false,
    /// Monotonic version bumped whenever facts or sums change; guards the
    /// per-root normalized bounds caches below.
    facts_version: u64 = 1,
    bounds_cache_version: u64 = 0,
    upper_bounds_cache: collections.EpochColumn(NodeId, u32, .internal) = .{},
    upper_bounds_entries: std.ArrayList(RootBoundsSummary) = .empty,
    lower_bounds_cache: collections.EpochColumn(NodeId, u32, .internal) = .{},
    lower_bounds_entries: std.ArrayList(RootBoundsSummary) = .empty,
    /// Debug builds only: the nodes this round may hold, granted as the walk
    /// seeds regions and visits statements.
    node_allowance: usize = 0,
    /// Positions of stable facts by identity, for the stabilizations and
    /// the merge meets. Scratch, cleared by each user.
    stable_index: std.HashMap(StableFactKey, u32, StableFactKeyContext, std.hash_map.default_max_load_percentage),
    /// Per-root `stabilizeTermFor` cache within one stabilization or edge
    /// intersection, cleared in O(1) via epoch bump.
    term_cache: collections.EpochColumn(NodeId, ?StableTerm, .internal) = .{},
    /// Scratch local-to-index map for O(N) `persistMergeEnv`.
    persist_env_index: collections.EpochColumn(LocalId, u32, .internal) = .{},
    /// A stabilization's qualifying facts before the cap applies.
    stable_candidates: std.ArrayList(StableFact),
    /// The identities a head persisted last round, while a stabilization
    /// over the cap keeps them first.
    previous_keys: std.HashMap(StableFactKey, void, StableFactKeyContext, std.hash_map.default_max_load_percentage),
    /// `dropImpliedCandidates` scratch: the candidates' indices sorted by
    /// endpoints and constant, and which candidates another implies.
    candidate_order: std.ArrayList(u32),
    candidate_implied: std.ArrayList(bool),
    /// Stable-form scratch for a captured edge's facts and its entry
    /// facts; heap-allocated once, as each is sized for its cap.
    stable_scratch: LoopFacts = .{},
    entry_scratch: LoopFacts = .{},
    /// `weakenFacts` scratch: the tightest slack a round derived for each
    /// pair of endpoints it has not yet joined into the persisted list.
    fact_slack: std.HashMap(FactEndpoints, i128, FactEndpointsContext, std.hash_map.default_max_load_percentage),
    /// Assumption bits of the facts the current fact-graph query relaxed
    /// through; reset by each top-level query.
    query_used: u64 = 0,
    /// Assumption bits every `proveLe` since the last reset relaxed
    /// through: a rewrite's proof rests on an unverified assumption
    /// exactly when this is nonzero after its queries, and only such a
    /// rewrite waits for the assumption's verification.
    proof_assumed: u64 = 0,
    /// Pending assumptions seeded so far this round.
    assumption_count: u8 = 0,
    rewrites: u32,
    // Debug-only certification state; unused (and empty) in release builds.
    proof_records: std.ArrayList(ProofRecord),
    proof_facts: std.ArrayList(Fact),
    last_claim: ?ProofClaim,
    read_counts: ?BodyClone.ReadCounts,
    /// Current procedure body being transformed, used to compute `read_counts`
    /// lazily only when a constant-chain fold needs it.
    proc_body: ?CFStmtId,
    /// Whether the current round is an assumption-test round immediately
    /// following a clean fixpoint round that only revived dead invariants.
    /// While set, `hoist_demands` and `shrinking_params` from that clean
    /// fixpoint round are preserved untouched so that if all revived
    /// invariants die with no rewrites, the duplicate post-death clean round
    /// can be skipped directly into `settleGuards`/`hoistLengthTests`.
    testing_revived_invariants: bool = false,
    /// Merge heads that walked before all incoming edges were captured in the
    /// current round, and therefore consumed (and need updated) persisted
    /// `merge_facts` / `merge_env`.
    incomplete_heads: collections.DenseMap(CFStmtId, void),
    /// `nodes.items.len` recorded by the active branch frame in `walkRegion`.
    current_branch_nodes_len: u32 = 0,
    /// Whether any CFG or read/def-changing rewrite has invalidated the
    /// procedure prescan since `prescanProc` last ran.
    prescan_dirty: bool,
    /// Whether a non-CFG rewrite changed operand reads since
    /// `buildMergeLiveness` last ran (without invalidating the rest of the
    /// prescan).
    liveness_dirty: bool = true,
    analysis: *BodyClone.AnalysisScratch,
    /// Identity source for the joins Bool-flag threading splits off.
    joins: *BodyClone.JoinParamIndex,
    /// Read-only whole-program interprocedural list-length summaries, if computed.
    proc_summaries: ?*const ProcSummaryTable = null,
    /// Tag root -> payload struct or list root (for unwrapping `Try` tags).
    tag_payload_roots: collections.DenseMap(NodeId, NodeId),
    /// Tag root -> known discriminant value stamped by `assign_tag` (Z3 rule #156).
    tag_discriminants: collections.DenseMap(NodeId, u32),
    /// Reusable `threadBoolJoins` scratch buffers (retained in `LaneScratch`).
    thread_structural_jumps: std.ArrayList(JumpRecord) = .empty,
    thread_lit_locals: collections.DenseMap(LocalId, i128),
    thread_tag_locals: collections.DenseMap(LocalId, void),
    thread_has_const_set: collections.DenseMap(LocalId, void),
    thread_has_tag_set: collections.DenseMap(LocalId, void),
    thread_def_cnt: collections.DenseMap(LocalId, u32),
    thread_set_stmts: std.ArrayList(ThreadSetStmt) = .empty,

    const ThreadSetStmt = struct { target: LocalId, value: LocalId };

    /// Empty prover storage; `attach` names the store a procedure is proved in.
    fn init(allocator: Allocator) Pass {
        return .{
            .store = undefined,
            .layouts = undefined,
            .allocator = allocator,
            .nodes = .empty,
            .facts = .empty,
            .no_overflow_facts = .empty,
            .global_env = collections.DenseMap(LocalId, Binding).init(allocator),
            .path_env = collections.DenseMap(LocalId, Binding).init(allocator),
            .undo = .empty,
            .len_terms = collections.DenseMap(NodeId, NodeId).init(allocator),
            .nonzero_bounds = collections.DenseMap(NodeId, MeetBounds).init(allocator),
            .assign_counts = collections.DenseMap(LocalId, u32).init(allocator),
            .alias_of = collections.DenseMap(LocalId, LocalId).init(allocator),
            .pred_counts = collections.DenseMap(CFStmtId, u32).init(allocator),
            .jump_counts = collections.DenseMap(JoinPointId, u32).init(allocator),
            .join_stmts = collections.DenseMap(JoinPointId, CFStmtId).init(allocator),
            .visited = collections.DenseMap(CFStmtId, void).init(allocator),
            .region_seen = collections.DenseMap(CFStmtId, void).init(allocator),
            .regions = .empty,
            .frames = .empty,
            .joins_in_order = .empty,
            .jump_records = .empty,
            .merge_states = collections.DenseMap(CFStmtId, MergeState).init(allocator),
            .stable_const_map = std.HashMap(i128, u32, I128Context, std.hash_map.default_max_load_percentage).init(allocator),
            .body_joins = collections.DenseMap(CFStmtId, JoinPointId).init(allocator),
            .shared_join_bodies = collections.DenseMap(CFStmtId, void).init(allocator),
            .loop_bounds = PairMap(JoinPointId, LoopBounds).init(allocator),
            .loop_facts = collections.DenseMap(JoinPointId, LoopFacts).init(allocator),
            .merge_facts = collections.DenseMap(CFStmtId, LoopFacts).init(allocator),
            .merge_env = collections.DenseMap(CFStmtId, MergeEnvBounds).init(allocator),
            .field_values = PairMap(NodeId, FieldValue).init(allocator),
            .struct_roots = collections.DenseMap(NodeId, void).init(allocator),
            .seeded_param_roots = PairMap(JoinPointId, NodeId).init(allocator),
            .seeded_param_root_set = collections.DenseMap(NodeId, void).init(allocator),
            .sum_roots = PairMap(NodeId, NodeId).init(allocator),
            .sum_heads = .{},
            .refresh_set = .empty,
            .refresh_marks = .empty,
            .edge_gather_marks = .empty,
            .sums = .empty,
            .join_assigned = PairMap(LocalId, void).init(allocator),
            .back_jumps = collections.DenseMap(JoinPointId, u32).init(allocator),
            .current_region = null,
            .alias_defs = collections.DenseMap(LocalId, CFStmtId).init(allocator),
            .def_stmts = collections.DenseMap(LocalId, CFStmtId).init(allocator),
            .uninit_locals = collections.DenseMap(LocalId, void).init(allocator),
            .cycle_of = collections.DenseMap(CFStmtId, JoinPointId).init(allocator),
            .enclosing_loops = collections.DenseMap(JoinPointId, void).init(allocator),
            .body_defined = PairMap(LocalId, void).init(allocator),
            .cycle_read = PairMap(LocalId, void).init(allocator),
            .exact_ints = collections.DenseMap(NodeId, LocalId).init(allocator),
            .len_readers = collections.DenseMap(NodeId, LocalId).init(allocator),
            .body_locals_ready = collections.DenseMap(JoinPointId, void).init(allocator),
            .shrinking_params = PairMap(JoinPointId, void).init(allocator),
            .dyn_len_terms = collections.DenseMap(NodeId, void).init(allocator),
            .hoisted_joins = collections.DenseMap(JoinPointId, void).init(allocator),
            .guard_switches = collections.DenseMap(CFStmtId, void).init(allocator),
            .enclosing_join = collections.DenseMap(CFStmtId, JoinPointId).init(allocator),
            .join_parent = collections.DenseMap(JoinPointId, JoinPointId).init(allocator),
            .seeds_grew = false,
            .live_pending = false,
            .deferred_rewrites = false,
            .progress_epoch = 0,
            .scratch = .empty,
            .prescan_seen = collections.DenseMap(CFStmtId, void).init(allocator),
            .nesting_seen = collections.DenseMap(CFStmtId, void).init(allocator),
            .loop_scan = LoopScan.init(allocator),
            .merge_liveness = MergeLiveness.init(allocator),
            .operand_slack = collections.DenseMap(NodeId, QueryBest).init(allocator),
            .query_queue = .empty,
            .query_edges = .empty,
            .fact_links = .empty,
            .fwd_heads = .empty,
            .bwd_heads = .empty,
            .fact_seen = std.HashMap(FactKey, void, FactKeyContext, std.hash_map.default_max_load_percentage).init(allocator),
            .stable_index = std.HashMap(StableFactKey, u32, StableFactKeyContext, std.hash_map.default_max_load_percentage).init(allocator),
            .stable_candidates = .empty,
            .previous_keys = std.HashMap(StableFactKey, void, StableFactKeyContext, std.hash_map.default_max_load_percentage).init(allocator),
            .fact_slack = std.HashMap(FactEndpoints, i128, FactEndpointsContext, std.hash_map.default_max_load_percentage).init(allocator),
            .candidate_order = .empty,
            .candidate_implied = .empty,
            .rewrites = 0,
            .proof_records = .empty,
            .proof_facts = .empty,
            .last_claim = null,
            .read_counts = null,
            .proc_body = null,
            .incomplete_heads = collections.DenseMap(CFStmtId, void).init(allocator),
            .prescan_dirty = true,
            .liveness_dirty = true,
            .analysis = undefined,
            .joins = undefined,
            .proc_summaries = null,
            .tag_payload_roots = collections.DenseMap(NodeId, NodeId).init(allocator),
            .tag_discriminants = collections.DenseMap(NodeId, u32).init(allocator),
            .thread_lit_locals = collections.DenseMap(LocalId, i128).init(allocator),
            .thread_tag_locals = collections.DenseMap(LocalId, void).init(allocator),
            .thread_has_const_set = collections.DenseMap(LocalId, void).init(allocator),
            .thread_has_tag_set = collections.DenseMap(LocalId, void).init(allocator),
            .thread_def_cnt = collections.DenseMap(LocalId, u32).init(allocator),
        };
    }

    /// Name the store, layouts and per-task identity sources the next
    /// procedure is proved against.
    fn attach(self: *Pass, store: *LirStore, layouts: *const layout_mod.Store, analysis: *BodyClone.AnalysisScratch, joins: *BodyClone.JoinParamIndex, summaries: ?*const ProcSummaryTable) void {
        self.store = store;
        self.layouts = layouts;
        self.analysis = analysis;
        self.joins = joins;
        self.proc_summaries = summaries;
    }

    /// Size the stable-form scratch objects for their caps; a no-op once
    /// they have been sized.
    fn reserveScratch(self: *Pass) ResourceError!void {
        try self.stable_scratch.ensureCapacity(self.allocator, loop_fact_cap);
        try self.entry_scratch.ensureCapacity(self.allocator, loop_fact_cap);
    }

    /// Return the prover to the state `init` left it in, keeping capacity,
    /// so storage that survives a procedure is empty and no fact, count or
    /// mark reaches the next one.
    fn release(self: *Pass) void {
        self.resetRound();
        self.freePersisted();
        self.loop_bounds.clearRetainingCapacity();
        self.loop_facts.clearRetainingCapacity();
        self.merge_facts.clearRetainingCapacity();
        self.merge_env.clearRetainingCapacity();
        self.meet_bounds_pool.clearRetainingCapacity();
        self.freeMergeStates();
        self.sum_heads.reset();
        self.refresh_set.clearRetainingCapacity();
        self.refresh_stamp = 0;
        self.closure_group_valid.clearRetainingCapacity();
        self.root_watches.clearRetainingCapacity();
        self.watch_heads.reset();
        self.facts_hit_cap = false;
        self.closure_positions.reset();
        self.closure_bounds.clearRetainingCapacity();
        self.closure_facts.clearRetainingCapacity();
        self.closure_sums.clearRetainingCapacity();
        self.edge_gather_marks.clearRetainingCapacity();
        self.edge_gather_stamp = 0;
        self.reached_sum_end = false;
        self.refreshing_sums = false;
        self.current_region = null;
        self.seeds_grew = false;
        self.progress_epoch = 0;
        self.hoisted_joins.clearRetainingCapacity();
        self.new_locals.clearRetainingCapacity();
        self.guard_switches.clearRetainingCapacity();
        self.guard_trials.clearRetainingCapacity();
        self.loop_scan.release(self.allocator);
        self.merge_liveness.clear();
        self.query_best.reset();
        self.query_reached.clearRetainingCapacity();
        self.operand_slack.clearRetainingCapacity();
        self.thread_structural_jumps.clearRetainingCapacity();
        self.thread_lit_locals.clearRetainingCapacity();
        self.thread_tag_locals.clearRetainingCapacity();
        self.thread_has_const_set.clearRetainingCapacity();
        self.thread_has_tag_set.clearRetainingCapacity();
        self.thread_def_cnt.clearRetainingCapacity();
        self.thread_set_stmts.clearRetainingCapacity();
        self.query_queue.clearRetainingCapacity();
        self.query_edges.clearRetainingCapacity();
        self.fact_links.clearRetainingCapacity();
        self.fwd_heads.clearRetainingCapacity();
        self.bwd_heads.clearRetainingCapacity();
        self.fact_seen.clearRetainingCapacity();
        self.seeding = false;
        self.facts_version +%= 1;
        self.bounds_cache_version = 0;
        self.upper_bounds_cache.reset();
        self.upper_bounds_entries.clearRetainingCapacity();
        self.lower_bounds_cache.reset();
        self.lower_bounds_entries.clearRetainingCapacity();
        self.stable_index.clearRetainingCapacity();
        self.term_cache.reset();
        self.persist_env_index.reset();
        self.stable_candidates.clearRetainingCapacity();
        self.previous_keys.clearRetainingCapacity();
        self.candidate_order.clearRetainingCapacity();
        self.candidate_implied.clearRetainingCapacity();
        self.stable_scratch.len = 0;
        self.entry_scratch.len = 0;
        self.fact_slack.clearRetainingCapacity();
        self.query_used = 0;
        self.proof_assumed = 0;
        self.prescan_seen.clearRetainingCapacity();
        self.nesting_stack.clearRetainingCapacity();
        self.nesting_seen.clearRetainingCapacity();
        self.nesting_successors.clearRetainingCapacity();
        if (self.read_counts) |*counts| counts.deinit();
        self.read_counts = null;
        self.proc_body = null;
        self.incomplete_heads.clearRetainingCapacity();
        self.current_branch_nodes_len = 0;
        self.testing_revived_invariants = false;
        self.prescan_dirty = true;
        self.liveness_dirty = true;
        self.store = undefined;
        self.layouts = undefined;
        self.analysis = undefined;
        self.joins = undefined;
        self.proc_summaries = null;
    }

    fn deinit(self: *Pass) void {
        self.nodes.deinit(self.allocator);
        self.facts.deinit(self.allocator);
        self.no_overflow_facts.deinit(self.allocator);
        self.global_env.deinit();
        self.path_env.deinit();
        self.undo.deinit(self.allocator);
        self.len_terms.deinit();
        self.nonzero_bounds.deinit();
        self.assign_counts.deinit();
        self.alias_of.deinit();
        self.pred_counts.deinit();
        self.jump_counts.deinit();
        self.join_stmts.deinit();
        self.visited.deinit();
        self.region_seen.deinit();
        self.regions.deinit(self.allocator);
        self.frames.deinit(self.allocator);
        self.joins_in_order.deinit(self.allocator);
        self.jump_records.deinit(self.allocator);
        self.freeMergeStates();
        self.merge_states.deinit();
        self.free_merge_states.deinit(self.allocator);
        self.meet_bounds_pool.deinit(self.allocator);
        self.body_joins.deinit();
        self.shared_join_bodies.deinit();
        self.len_roots.deinit(self.allocator);
        self.value_roots.deinit(self.allocator);
        self.freePersisted();
        self.stable_consts.deinit(self.allocator);
        self.stable_const_map.deinit();
        self.stable_const_nodes.deinit(self.allocator);
        self.loop_bounds.deinit();
        self.loop_facts.deinit();
        self.merge_facts.deinit();
        self.merge_env.deinit();
        self.field_values.deinit();
        self.struct_roots.deinit();
        self.tag_payload_roots.deinit();
        self.tag_discriminants.deinit();
        self.seeded_param_roots.deinit();
        self.seeded_param_root_set.deinit();
        self.sum_roots.deinit();
        self.sum_heads.deinit(self.allocator);
        self.refresh_set.deinit(self.allocator);
        self.refresh_marks.deinit(self.allocator);
        self.closure_group_valid.deinit(self.allocator);
        self.root_watches.deinit(self.allocator);
        self.watch_heads.deinit(self.allocator);
        self.closure_positions.deinit(self.allocator);
        self.closure_bounds.deinit(self.allocator);
        self.closure_facts.deinit(self.allocator);
        self.closure_sums.deinit(self.allocator);
        self.closure_check.deinit(self.allocator);
        self.edge_gather_marks.deinit(self.allocator);
        self.sums.deinit(self.allocator);
        self.path_value_roots.deinit(self.allocator);
        self.path_len_roots.deinit(self.allocator);
        self.join_assigned.deinit();
        self.back_jumps.deinit();
        self.alias_defs.deinit();
        self.def_stmts.deinit();
        self.uninit_locals.deinit();
        self.cycle_of.deinit();
        self.enclosing_loops.deinit();
        self.body_defined.deinit();
        self.cycle_read.deinit();
        self.exact_ints.deinit();
        self.len_readers.deinit();
        self.body_locals_ready.deinit();
        self.shrinking_params.deinit();
        self.dyn_len_terms.deinit();
        self.hoist_demands.deinit(self.allocator);
        self.hoisted_joins.deinit();
        self.new_locals.deinit(self.allocator);
        self.guard_switches.deinit();
        self.guard_trials.deinit(self.allocator);
        self.enclosing_join.deinit();
        self.join_parent.deinit();
        self.scratch.deinit(self.allocator);
        self.loop_scan.deinit(self.allocator);
        self.merge_liveness.deinit(self.allocator);
        self.query_best.deinit(self.allocator);
        self.query_reached.deinit(self.allocator);
        self.operand_slack.deinit();
        self.thread_structural_jumps.deinit(self.allocator);
        self.thread_lit_locals.deinit();
        self.thread_tag_locals.deinit();
        self.thread_has_const_set.deinit();
        self.thread_has_tag_set.deinit();
        self.thread_def_cnt.deinit();
        self.thread_set_stmts.deinit(self.allocator);
        self.query_queue.deinit(self.allocator);
        self.query_edges.deinit(self.allocator);
        self.fact_links.deinit(self.allocator);
        self.fwd_heads.deinit(self.allocator);
        self.bwd_heads.deinit(self.allocator);
        self.fact_seen.deinit();
        self.upper_bounds_cache.deinit(self.allocator);
        self.upper_bounds_entries.deinit(self.allocator);
        self.lower_bounds_cache.deinit(self.allocator);
        self.lower_bounds_entries.deinit(self.allocator);
        self.stable_index.deinit();
        self.term_cache.deinit(self.allocator);
        self.persist_env_index.deinit(self.allocator);
        self.stable_candidates.deinit(self.allocator);
        self.previous_keys.deinit();
        self.candidate_order.deinit(self.allocator);
        self.candidate_implied.deinit(self.allocator);
        self.stable_scratch.deinit(self.allocator);
        self.entry_scratch.deinit(self.allocator);
        self.fact_slack.deinit();
        self.prescan_seen.deinit();
        self.nesting_stack.deinit(self.allocator);
        self.nesting_seen.deinit();
        self.nesting_successors.deinit(self.allocator);
        self.proof_records.deinit(self.allocator);
        self.proof_facts.deinit(self.allocator);
        self.incomplete_heads.deinit();
        if (self.read_counts) |*counts| counts.deinit();
    }

    fn invalidatePrescan(self: *Pass) void {
        self.prescan_dirty = true;
        self.liveness_dirty = true;
        if (self.read_counts) |*counts| {
            counts.deinit();
            self.read_counts = null;
        }
    }

    /// Invalidate read-dependent analyses without forcing a full CFG prescan
    /// when a rewrite replaces a statement in place with the same `target` and
    /// `next` (only changing which operands are read).
    fn invalidateReads(self: *Pass) void {
        self.liveness_dirty = true;
        self.body_defined.clearRetainingCapacity();
        self.cycle_read.clearRetainingCapacity();
        self.body_locals_ready.clearRetainingCapacity();
        if (self.read_counts) |*counts| {
            counts.deinit();
            self.read_counts = null;
        }
    }

    fn ensureReadCounts(self: *Pass) ResourceError!?*const BodyClone.ReadCounts {
        if (self.read_counts == null) {
            const body = self.proc_body orelse return null;
            self.read_counts = try BodyClone.countReachableReadsWithScratch(self.store, body, self.analysis);
        }
        return &self.read_counts.?;
    }

    fn clearPrescan(self: *Pass) void {
        self.assign_counts.clearRetainingCapacity();
        self.alias_of.clearRetainingCapacity();
        self.pred_counts.clearRetainingCapacity();
        self.jump_counts.clearRetainingCapacity();
        self.join_stmts.clearRetainingCapacity();
        self.joins_in_order.clearRetainingCapacity();
        self.jump_records.clearRetainingCapacity();
        self.body_joins.clearRetainingCapacity();
        self.shared_join_bodies.clearRetainingCapacity();
        self.enclosing_join.clearRetainingCapacity();
        self.join_parent.clearRetainingCapacity();
        self.join_assigned.clearRetainingCapacity();
        self.back_jumps.clearRetainingCapacity();
        self.alias_defs.clearRetainingCapacity();
        self.def_stmts.clearRetainingCapacity();
        self.uninit_locals.clearRetainingCapacity();
        self.cycle_of.clearRetainingCapacity();
        self.enclosing_loops.clearRetainingCapacity();
        self.body_defined.clearRetainingCapacity();
        self.cycle_read.clearRetainingCapacity();
        self.body_locals_ready.clearRetainingCapacity();
        self.merge_liveness.clear();
        if (self.read_counts) |*counts| {
            counts.deinit();
            self.read_counts = null;
        }
    }

    inline fn getNodeLocal(col: *const collections.EpochColumn(NodeId, LocalId, .internal), root: NodeId) ?LocalId {
        if (root >= col.len()) return null;
        return col.get(root);
    }

    fn putNodeLocal(self: *Pass, col: *collections.EpochColumn(NodeId, LocalId, .internal), root: NodeId, local: LocalId) ResourceError!void {
        if (root >= col.len()) try col.ensureLen(self.allocator, @max(root + 1, self.nodes.items.len));
        col.set(root, local);
    }

    inline fn getLenRoot(self: *const Pass, root: NodeId) ?LocalId {
        return getNodeLocal(&self.len_roots, root);
    }

    fn putLenRoot(self: *Pass, root: NodeId, local: LocalId) ResourceError!void {
        try self.putNodeLocal(&self.len_roots, root, local);
    }

    inline fn getValueRoot(self: *const Pass, root: NodeId) ?LocalId {
        return getNodeLocal(&self.value_roots, root);
    }

    fn putValueRoot(self: *Pass, root: NodeId, local: LocalId) ResourceError!void {
        try self.putNodeLocal(&self.value_roots, root, local);
    }

    inline fn getPathValueRoot(self: *const Pass, root: NodeId) ?LocalId {
        return getNodeLocal(&self.path_value_roots, root);
    }

    fn putPathValueRoot(self: *Pass, root: NodeId, local: LocalId) ResourceError!void {
        try self.putNodeLocal(&self.path_value_roots, root, local);
    }

    inline fn getPathLenRoot(self: *const Pass, root: NodeId) ?LocalId {
        return getNodeLocal(&self.path_len_roots, root);
    }

    fn putPathLenRoot(self: *Pass, root: NodeId, local: LocalId) ResourceError!void {
        try self.putNodeLocal(&self.path_len_roots, root, local);
    }

    fn resetRound(self: *Pass) void {
        self.resetRoundState(false, false);
        self.testing_revived_invariants = false;
        self.prescan_dirty = true;
        self.liveness_dirty = true;
    }

    fn resetRoundState(self: *Pass, keep_prescan: bool, keep_hoist: bool) void {
        self.assumption_count = 0;
        self.query_used = 0;
        self.nodes.clearRetainingCapacity();
        self.zero_node = null;
        self.stable_const_nodes.reset();
        // The shared zero root, which merge captures may make.
        self.node_allowance = 1;
        self.nonzero_bounds.clearRetainingCapacity();
        self.truncateFacts(0);
        self.no_overflow_facts.clearRetainingCapacity();
        self.field_values.clearRetainingCapacity();
        self.struct_roots.clearRetainingCapacity();
        self.tag_payload_roots.clearRetainingCapacity();
        self.tag_discriminants.clearRetainingCapacity();
        self.seeded_param_roots.clearRetainingCapacity();
        self.seeded_param_root_set.clearRetainingCapacity();
        self.sum_roots.clearRetainingCapacity();
        self.sums.clearRetainingCapacity();
        self.refresh_marks.clearRetainingCapacity();
        self.edge_gather_marks.clearRetainingCapacity();
        self.sum_heads.reset();
        self.closure_group_valid.clearRetainingCapacity();
        self.root_watches.clearRetainingCapacity();
        self.watch_heads.reset();
        self.facts_hit_cap = false;
        self.facts_version +%= 1;
        self.path_value_roots.reset();
        self.path_len_roots.reset();
        self.global_env.clearRetainingCapacity();
        self.path_env.clearRetainingCapacity();
        self.undo.clearRetainingCapacity();
        self.len_terms.clearRetainingCapacity();
        if (!keep_prescan) self.clearPrescan();
        self.visited.clearRetainingCapacity();
        self.region_seen.clearRetainingCapacity();
        self.regions.clearRetainingCapacity();
        self.frames.clearRetainingCapacity();
        self.incomplete_heads.clearRetainingCapacity();
        self.current_branch_nodes_len = 0;
        self.retireMergeStates();
        self.meet_bounds_pool.clearRetainingCapacity();
        self.exact_ints.clearRetainingCapacity();
        self.len_readers.clearRetainingCapacity();
        if (!keep_hoist) self.shrinking_params.clearRetainingCapacity();
        self.dyn_len_terms.clearRetainingCapacity();
        if (!keep_hoist) self.hoist_demands.clearRetainingCapacity();
        self.len_roots.reset();
        self.value_roots.reset();
        self.scratch.clearRetainingCapacity();
        self.proof_records.clearRetainingCapacity();
        self.proof_facts.clearRetainingCapacity();
        self.last_claim = null;
        self.rewrites = 0;
        self.live_pending = false;
        self.deferred_rewrites = false;
        self.invariant_moves = 0;
        // An invariant's assumption bit and re-derivation marks belong to
        // the round that seeds it; one this round does not seed (its join
        // went unwalked, or it is dead) carries none into resolution.
        var bounds_it = self.loop_bounds.values();
        while (bounds_it.next()) |stored| {
            for (stored.len_items[0..stored.len_count]) |*item| {
                item.hit = false;
                item.widened = false;
                item.assume_bit = 0;
                item.hit_deps = 0;
            }
        }
    }

    // Layout helpers

    fn trackedIntMax(layout_idx: layout_mod.Idx) ?i128 {
        return switch (layout_idx) {
            .u8 => std.math.maxInt(u8),
            .u16 => std.math.maxInt(u16),
            .u32 => std.math.maxInt(u32),
            .u64 => std.math.maxInt(u64),
            .bool, .str, .i8, .i16, .i32, .i64, .u128, .i128, .f32, .f64, .dec, .opaque_ptr, .zst, .u8x16, .i8x16, .u16x8, .i16x8, .u32x4, .i32x4, .u64x2, .i64x2, .f32x4, .f64x2 => null,
            _ => null,
        };
    }

    fn localLayout(self: *const Pass, local: LocalId) layout_mod.Idx {
        return self.store.getLocal(local).layout_idx;
    }

    // Node table

    fn addNode(self: *Pass, node: Node) ResourceError!NodeId {
        self.assertNodeAllowance();
        const id: NodeId = @intCast(self.nodes.items.len);
        try self.nodes.append(self.allocator, node);
        return id;
    }

    fn freshRoot(self: *Pass, lo: i128, hi: i128) ResourceError!NodeId {
        self.assertNodeAllowance();
        const id: NodeId = @intCast(self.nodes.items.len);
        try self.nodes.append(self.allocator, .{ .root = id, .off_lo = 0, .off_hi = 0, .lo = lo, .hi = hi });
        return id;
    }

    fn assertNodeAllowance(self: *const Pass) void {
        if (builtin.mode != .debug) return;
        if (self.nodes.items.len >= self.node_allowance) {
            invariant("range_prove allocated more value nodes than its walk accounts for ({d})", .{self.node_allowance});
        }
    }

    fn grantStatementNodes(self: *Pass, stmt: LIR.CFStmt) void {
        if (builtin.mode != .debug) return;
        self.node_allowance += statement_nodes;
        BodyClone.forEachStmtRead(self.store, stmt, &self.node_allowance, grantReadNode);
    }

    fn grantReadNode(allowance: *usize, _: LocalId) void {
        allowance.* += 1;
    }

    fn grantRegionSeedNodes(self: *Pass, head: CFStmtId) void {
        if (builtin.mode != .debug) return;
        self.node_allowance += region_seed_nodes;
        const join_id = self.body_joins.get(head) orelse return;
        const join_stmt = self.join_stmts.get(join_id) orelse return;
        const params = self.store.getLocalSpan(self.store.getCFStmtImmediate(join_stmt).join.params);
        self.node_allowance += GuardedList.borrowLen(params) * loop_param_seed_nodes;
    }

    fn constNode(self: *Pass, value: i128) ResourceError!NodeId {
        return self.freshRoot(value, value);
    }

    fn unknownFor(self: *Pass, layout_idx: layout_mod.Idx) ResourceError!NodeId {
        const hi = trackedIntMax(layout_idx) orelse std.math.maxInt(u64);
        return self.freshRoot(0, hi);
    }

    /// Exact affine derivation: `value == base + delta` with no wraparound,
    /// justified by the caller (checked-op survival or a proven bound).
    fn derived(self: *Pass, base: NodeId, delta: i128) ResourceError!NodeId {
        return self.derivedRange(base, delta, delta);
    }

    /// Bounded affine derivation: `base + dlo <= value <= base + dhi` with no
    /// wraparound, justified by the caller.
    fn derivedRange(self: *Pass, base: NodeId, dlo: i128, dhi: i128) ResourceError!NodeId {
        const b = self.nodes.items[base];
        return self.addNode(.{
            .root = b.root,
            .off_lo = b.off_lo + dlo,
            .off_hi = b.off_hi + dhi,
            .lo = 0,
            .hi = 0,
        });
    }

    fn rootOf(self: *const Pass, id: NodeId) NodeId {
        return self.nodes.items[id].root;
    }

    fn offLoOf(self: *const Pass, id: NodeId) i128 {
        return self.nodes.items[id].off_lo;
    }

    fn offHiOf(self: *const Pass, id: NodeId) i128 {
        return self.nodes.items[id].off_hi;
    }

    /// Inclusive absolute bounds of a node's value.
    fn absLoOf(self: *const Pass, id: NodeId) i128 {
        const node = self.nodes.items[id];
        return self.nodes.items[node.root].lo + node.off_lo;
    }

    fn absHiOf(self: *const Pass, id: NodeId) i128 {
        const node = self.nodes.items[id];
        return self.nodes.items[node.root].hi + node.off_hi;
    }

    /// Whether two nodes always hold the same value: the same node, or one
    /// root at the same exact offset. Every literal gets a node of its own,
    /// so two reads of one constant are the same value at distinct nodes.
    fn sameValue(self: *const Pass, a: NodeId, b: NodeId) bool {
        if (a == b) return true;
        const node_a = self.nodes.items[a];
        const node_b = self.nodes.items[b];
        if (node_a.off_lo != node_a.off_hi or node_b.off_lo != node_b.off_hi) return false;
        if (node_a.root == node_b.root) return node_a.off_lo == node_b.off_lo;
        const value_a = self.constValueOf(a) orelse return false;
        const value_b = self.constValueOf(b) orelse return false;
        return value_a == value_b;
    }

    fn constValueOf(self: *const Pass, id: NodeId) ?i128 {
        const node = self.nodes.items[id];
        if (node.off_lo != node.off_hi) return null;
        const root = self.nodes.items[node.root];
        if (root.lo == root.hi) return root.lo + node.off_lo;
        return null;
    }

    // Fact base and inequality queries

    /// Magnitude past which an accumulated slack can only mean the facts
    /// contradict one another (a negative cycle, on a path no execution
    /// takes): every genuine bound stays within a few word-widths of zero,
    /// so clamping here keeps the arithmetic downstream in range while
    /// preserving the contradiction's effect on every query.
    const slack_limit: i128 = 1 << 100;

    fn clampSlack(x: i128) i128 {
        return @max(-slack_limit, @min(slack_limit, x));
    }

    /// State the facts of the sums in `refresh_set` on the path: each
    /// operand sits below the sum by the other operand's proven floor and
    /// above it by the other's proven ceiling. A guard `pos + span <= len`
    /// followed by `span >= 5` thereby puts `pos` five below the length.
    ///
    /// The floors and ceilings are the fixpoint of the facts around these
    /// sums together with their own relations (a sum's ceiling is its
    /// operands' ceilings added, an operand's ceiling the sum's less the
    /// other operand's floor), found by `boundSumRoots`, so one derivation
    /// states each sum's facts at their tightest. Only the sums a query
    /// reaches are stated: a round's sums come from every region walked,
    /// and most touch nothing on the current path.
    fn isSumFresh(self: *const Pass, sum: SumRoot) bool {
        const group = sum.fresh_group.get() orelse return false;
        return self.closure_group_valid.items[group];
    }

    fn watchRoot(self: *Pass, root: NodeId, group_id: u32) ResourceError!void {
        if (root >= self.watch_heads.len()) try self.watch_heads.ensureLen(self.allocator, root + 1);
        const prev = self.watch_heads.get(root) orelse .none;
        const watch_index: u32 = @intCast(self.root_watches.items.len);
        try self.root_watches.append(self.allocator, .{ .group = group_id, .next = prev });
        self.watch_heads.set(root, .some(watch_index));
    }

    fn invalidateRoot(self: *Pass, root: NodeId) void {
        if (root >= self.watch_heads.len()) return;
        var cursor = self.watch_heads.get(root) orelse return;
        if (cursor == .none) return;
        self.watch_heads.set(root, .none);
        while (cursor.get()) |watch_index| {
            const watch = self.root_watches.items[watch_index];
            self.closure_group_valid.items[watch.group] = false;
            cursor = watch.next;
        }
    }

    fn invalidateAllSumGroups(self: *Pass) void {
        @memset(self.closure_group_valid.items, false);
        self.root_watches.clearRetainingCapacity();
        self.watch_heads.reset();
    }

    fn hasFactAtLeastAsTight(self: *const Pass, a: NodeId, b: NodeId, c: i128) bool {
        if (a >= self.fwd_heads.items.len) return false;
        var cursor = self.fwd_heads.items[a];
        while (cursor.get()) |index| {
            const have = self.facts.items[index];
            if (have.b == b and have.c <= c) return true;
            cursor = self.fact_links.items[index].fwd_prev;
        }
        return false;
    }

    /// Debug builds only: when a sum is skipped as fresh under its closure
    /// group, re-derive its standalone closure bounds from the current path
    /// facts (without mutating `work`) and assert that all four sum facts are
    /// already present on the path at least as tightly.
    fn assertSumFreshOracle(self: *Pass, sum_index: u32) ResourceError!void {
        if (self.facts_hit_cap) return;
        self.closure_positions.reset();
        if (self.nodes.items.len > self.closure_positions.len()) {
            try self.closure_positions.ensureLen(self.allocator, self.nodes.items.len);
        }
        self.closure_bounds.clearRetainingCapacity();
        self.closure_facts.clearRetainingCapacity();
        self.closure_sums.clearRetainingCapacity();
        self.query_queue.clearRetainingCapacity();
        self.edge_gather_stamp +%= 1;
        if (self.edge_gather_stamp == 0) {
            @memset(self.edge_gather_marks.items, 0);
            self.edge_gather_stamp = 1;
        }
        if (self.edge_gather_marks.items.len < self.facts.items.len) {
            try self.edge_gather_marks.appendNTimes(self.allocator, 0, self.facts.items.len - self.edge_gather_marks.items.len);
        }
        const sum = self.sums.items[sum_index];
        const pos_root = try self.closurePosition(sum.root);
        const pos_a = try self.closurePosition(sum.a);
        const pos_b = try self.closurePosition(sum.b);
        try self.closure_sums.append(self.allocator, .{ .root = pos_root, .a = pos_a, .b = pos_b });
        var next: u32 = 0;
        while (next < self.query_queue.items.len) : (next += 1) {
            const node = self.query_queue.items[next];
            const own = self.nodes.items[node];
            if (own.lo == own.hi) continue;
            if (node >= self.fwd_heads.items.len) continue;
            for ([_]Direction{ .forward, .backward }) |direction| {
                var cursor = switch (direction) {
                    .forward => self.fwd_heads.items[node],
                    .backward => self.bwd_heads.items[node],
                };
                while (cursor.get()) |fact_index| {
                    const fact = self.facts.items[fact_index];
                    const link = self.fact_links.items[fact_index];
                    const other = try self.closurePosition(switch (direction) {
                        .forward => fact.b,
                        .backward => fact.a,
                    });
                    cursor = switch (direction) {
                        .forward => link.fwd_prev,
                        .backward => link.bwd_prev,
                    };
                    if (self.edge_gather_marks.items[fact_index] != self.edge_gather_stamp) {
                        self.edge_gather_marks.items[fact_index] = self.edge_gather_stamp;
                        try self.closure_facts.append(self.allocator, switch (direction) {
                            .forward => .{ .a = next, .b = other, .c = fact.c, .assumed = fact.assumed },
                            .backward => .{ .a = other, .b = next, .c = fact.c, .assumed = fact.assumed },
                        });
                    }
                }
            }
        }
        const bounds = self.closure_bounds.items;
        var passes: usize = 0;
        var changed = true;
        while (changed and passes < query_visit_cap) : (passes += 1) {
            changed = false;
            for (self.closure_facts.items) |fact| {
                const a_bounds = bounds[fact.a];
                const b_bounds = bounds[fact.b];
                const hi_through = clampSlack(b_bounds.hi + fact.c);
                if (hi_through < a_bounds.hi) {
                    bounds[fact.a].hi = hi_through;
                    bounds[fact.a].hi_assumed = b_bounds.hi_assumed | fact.assumed;
                    changed = true;
                }
                const lo_through = clampSlack(a_bounds.lo - fact.c);
                if (lo_through > b_bounds.lo) {
                    bounds[fact.b].lo = lo_through;
                    bounds[fact.b].lo_assumed = a_bounds.lo_assumed | fact.assumed;
                    changed = true;
                }
            }
            if (relaxSum(bounds, self.closure_sums.items[0], 0)) changed = true;
        }
        // Contradiction (negative cycle hitting the pass cap, or an empty
        // interval `lo > hi` saturating toward `±slack_limit`): an infeasible
        // path has no unique finite fixpoint across repeated relaxations.
        if (changed) return;
        for (bounds) |row| {
            if (row.lo > row.hi) return;
        }
        const a = bounds[pos_a];
        const b = bounds[pos_b];
        if (!self.hasFactAtLeastAsTight(sum.a, sum.root, -b.lo)) {
            invariant("assertSumFreshOracle: missing a<=root-b.lo (sum={d}, a={d}, b={d}, root={d}, -b.lo={d})", .{ sum_index, sum.a, sum.b, sum.root, -b.lo });
        }
        if (!self.hasFactAtLeastAsTight(sum.b, sum.root, -a.lo)) {
            invariant("assertSumFreshOracle: missing b<=root-a.lo (sum={d}, a={d}, b={d}, root={d}, -a.lo={d})", .{ sum_index, sum.a, sum.b, sum.root, -a.lo });
        }
        if (!self.hasFactAtLeastAsTight(sum.root, sum.a, b.hi)) {
            invariant("assertSumFreshOracle: missing root<=a+b.hi (sum={d}, a={d}, b={d}, root={d}, b.hi={d})", .{ sum_index, sum.a, sum.b, sum.root, b.hi });
        }
        if (!self.hasFactAtLeastAsTight(sum.root, sum.b, a.hi)) {
            invariant("assertSumFreshOracle: missing root<=b+a.hi (sum={d}, a={d}, b={d}, root={d}, a.hi={d})", .{ sum_index, sum.a, sum.b, sum.root, a.hi });
        }
    }

    fn refreshSums(self: *Pass) ResourceError!void {
        self.refreshing_sums = true;
        defer self.refreshing_sums = false;
        self.work.refreshes += 1;
        self.work.refresh_sums += self.refresh_set.items.len;
        try self.boundSumRoots();
        for (self.refresh_set.items, self.closure_sums.items) |index, in_closure| {
            const sum = &self.sums.items[index];
            const a = self.closure_bounds.items[in_closure.a];
            const b = self.closure_bounds.items[in_closure.b];
            _ = try self.addFactOnce(.{ .a = sum.a, .b = sum.root, .c = -b.lo, .origin = .meet, .assumed = b.lo_assumed });
            _ = try self.addFactOnce(.{ .a = sum.b, .b = sum.root, .c = -a.lo, .origin = .meet, .assumed = a.lo_assumed });
            _ = try self.addFactOnce(.{ .a = sum.root, .b = sum.a, .c = b.hi, .origin = .meet, .assumed = b.hi_assumed });
            _ = try self.addFactOnce(.{ .a = sum.root, .b = sum.b, .c = a.hi, .origin = .meet, .assumed = a.hi_assumed });
        }
        const group_id: u32 = @intCast(self.closure_group_valid.items.len);
        try self.closure_group_valid.append(self.allocator, true);
        for (self.query_queue.items) |root| {
            const own = self.nodes.items[root];
            if (own.lo == own.hi) continue;
            try self.watchRoot(root, group_id);
        }
        for (self.refresh_set.items) |index| {
            const sum = &self.sums.items[index];
            const own = self.nodes.items[sum.root];
            if (own.lo == own.hi) try self.watchRoot(sum.root, group_id);
            sum.fresh_group = .some(group_id);
        }
    }

    /// Begin gathering sums into `refresh_set`.
    fn beginRefreshSet(self: *Pass) ResourceError!void {
        self.refresh_set.clearRetainingCapacity();
        self.refresh_stamp +%= 1;
        if (self.refresh_marks.items.len < self.sums.items.len) {
            try self.refresh_marks.appendNTimes(self.allocator, 0, self.sums.items.len - self.refresh_marks.items.len);
        }
    }

    /// Gather the sums touching `root` whose facts are not current.
    fn gatherStaleSums(self: *Pass, root: NodeId) ResourceError!void {
        if (root >= self.sum_heads.len()) return;
        var cursor = self.sum_heads.get(root);
        while (cursor) |index| {
            const sum = self.sums.items[index];
            if (self.isSumFresh(sum)) {
                if (builtin.mode == .debug) try self.assertSumFreshOracle(index);
            } else if (self.refresh_marks.items[index] != self.refresh_stamp) {
                self.refresh_marks.items[index] = self.refresh_stamp;
                try self.refresh_set.append(self.allocator, index);
            }
            cursor = sum.prev[sumSlot(sum, root)].get();
        }
    }

    /// Which of a sum's three roots `root` is, as an index into `prev`.
    fn sumSlot(sum: SumRoot, root: NodeId) usize {
        if (sum.root == root) return 0;
        if (sum.a == root) return 1;
        return 2;
    }

    /// Whether any sum touching `root` currently needs refreshing.
    fn rootHasStaleSum(self: *const Pass, root: NodeId) bool {
        if (root >= self.sum_heads.len()) return false;
        var cursor = self.sum_heads.get(root);
        while (cursor) |index| {
            const sum = self.sums.items[index];
            if (!self.isSumFresh(sum)) return true;
            cursor = sum.prev[sumSlot(sum, root)].get();
        }
        return false;
    }

    /// State the facts of the stale sums touching any of `roots`.
    fn refreshSumsTouching(self: *Pass, roots: []const NodeId) ResourceError!void {
        try self.beginRefreshSet();
        for (roots) |root| try self.gatherStaleSums(root);
        if (self.refresh_set.items.len != 0) try self.refreshSums();
    }

    /// Tightest constant bounds of the `refresh_set` sums' roots, their
    /// operands, and the roots those rest on, into `closure_bounds`. The
    /// roots are the closure of the sums' roots over the fact links in both
    /// directions, each
    /// fact relaxed both ways: from `a <= b + c`, `a`'s ceiling is at most
    /// `b`'s plus `c` and `b`'s floor at least `a`'s less `c`. A constant
    /// root ends the closure: its bound is its value, and a fact onward
    /// from it could only tighten that into a contradiction. The sums'
    /// relations relax alongside the facts, and everything repeats until
    /// nothing moves, at most `query_visit_cap` times, which ends it on a
    /// negative cycle. Each bound carries the assumptions of the facts
    /// that produced it.
    ///
    /// The closure's roots are numbered as they are gathered, and its facts
    /// and sums name their roots by those numbers, so a relaxation reads and
    /// writes rows of `closure_bounds` directly. Every relaxation is a
    /// numbered step, and each bound records the step that last moved it. A
    /// fact or sum none of whose inputs moved since its own last step would
    /// find the bounds it left and move nothing, so a pass relaxes only the
    /// others, in the same order as a pass that relaxed them all.
    fn boundSumRoots(self: *Pass) ResourceError!void {
        self.closure_positions.reset();
        if (self.nodes.items.len > self.closure_positions.len()) {
            try self.closure_positions.ensureLen(self.allocator, self.nodes.items.len);
        }
        self.closure_bounds.clearRetainingCapacity();
        self.closure_facts.clearRetainingCapacity();
        self.closure_sums.clearRetainingCapacity();
        self.query_queue.clearRetainingCapacity();
        self.edge_gather_stamp +%= 1;
        if (self.edge_gather_stamp == 0) {
            @memset(self.edge_gather_marks.items, 0);
            self.edge_gather_stamp = 1;
        }
        if (self.edge_gather_marks.items.len < self.facts.items.len) {
            try self.edge_gather_marks.appendNTimes(self.allocator, 0, self.facts.items.len - self.edge_gather_marks.items.len);
        }
        for (self.refresh_set.items) |index| {
            const sum = self.sums.items[index];
            const root = try self.closurePosition(sum.root);
            const a = try self.closurePosition(sum.a);
            const b = try self.closurePosition(sum.b);
            try self.closure_sums.append(self.allocator, .{ .root = root, .a = a, .b = b });
        }
        var next: u32 = 0;
        while (next < self.query_queue.items.len) : (next += 1) {
            const node = self.query_queue.items[next];
            const own = self.nodes.items[node];
            if (own.lo == own.hi) continue;
            if (node >= self.fwd_heads.items.len) continue;
            for ([_]Direction{ .forward, .backward }) |direction| {
                var cursor = switch (direction) {
                    .forward => self.fwd_heads.items[node],
                    .backward => self.bwd_heads.items[node],
                };
                while (cursor.get()) |fact_index| {
                    const fact = self.facts.items[fact_index];
                    const link = self.fact_links.items[fact_index];
                    const other = try self.closurePosition(switch (direction) {
                        .forward => fact.b,
                        .backward => fact.a,
                    });
                    cursor = switch (direction) {
                        .forward => link.fwd_prev,
                        .backward => link.bwd_prev,
                    };
                    // A fact between two closure roots is met from both
                    // ends and gathered once.
                    if (self.edge_gather_marks.items[fact_index] != self.edge_gather_stamp) {
                        self.edge_gather_marks.items[fact_index] = self.edge_gather_stamp;
                        try self.closure_facts.append(self.allocator, switch (direction) {
                            .forward => .{ .a = next, .b = other, .c = fact.c, .assumed = fact.assumed },
                            .backward => .{ .a = other, .b = next, .c = fact.c, .assumed = fact.assumed },
                        });
                    }
                }
            }
        }
        self.work.closure_roots += self.query_queue.items.len;
        self.work.closure_facts += self.closure_facts.items.len;
        if (builtin.mode == .debug) {
            self.closure_check.clearRetainingCapacity();
            try self.closure_check.appendSlice(self.allocator, self.closure_bounds.items);
        }
        const bounds = self.closure_bounds.items;
        var step: u32 = 0;
        var passes: usize = 0;
        var changed = true;
        while (changed and passes < query_visit_cap) : (passes += 1) {
            changed = false;
            for (self.closure_facts.items) |*fact| {
                // The ceiling step writes only `a`'s ceiling and the floor
                // step reads only floors, so both read the rows in place.
                const a = &bounds[fact.a];
                const b = &bounds[fact.b];
                if (b.hi_moved < fact.relaxed and a.lo_moved < fact.relaxed) continue;
                step += 1;
                fact.relaxed = step;
                self.work.closure_relaxations += 1;
                const hi_through = clampSlack(b.hi + fact.c);
                if (hi_through < a.hi) {
                    a.hi = hi_through;
                    a.hi_assumed = b.hi_assumed | fact.assumed;
                    a.hi_moved = step;
                    changed = true;
                }
                const lo_through = clampSlack(a.lo - fact.c);
                if (lo_through > b.lo) {
                    b.lo = lo_through;
                    b.lo_assumed = a.lo_assumed | fact.assumed;
                    b.lo_moved = step;
                    changed = true;
                }
            }
            for (self.closure_sums.items) |*sum| {
                var inputs_moved = false;
                for ([_]u32{ sum.root, sum.a, sum.b }) |position| {
                    if (bounds[position].hi_moved >= sum.relaxed or bounds[position].lo_moved >= sum.relaxed) inputs_moved = true;
                }
                if (!inputs_moved) continue;
                step += 1;
                sum.relaxed = step;
                self.work.closure_relaxations += 1;
                if (relaxSum(bounds, sum.*, step)) changed = true;
            }
        }
        self.work.closure_passes += passes;
        if (changed) self.work.capped_refreshes += 1;
        if (builtin.mode == .debug) self.assertClosureBounds();
    }

    /// Debug builds only: relaxing every fact and every sum on every pass
    /// reaches the bounds, and the assumptions behind them, that skipping
    /// the settled ones reached.
    fn assertClosureBounds(self: *Pass) void {
        const bounds = self.closure_check.items;
        var passes: usize = 0;
        var changed = true;
        while (changed and passes < query_visit_cap) : (passes += 1) {
            changed = false;
            for (self.closure_facts.items) |fact| {
                const a_bounds = bounds[fact.a];
                const b_bounds = bounds[fact.b];
                const hi_through = clampSlack(b_bounds.hi + fact.c);
                if (hi_through < a_bounds.hi) {
                    bounds[fact.a].hi = hi_through;
                    bounds[fact.a].hi_assumed = b_bounds.hi_assumed | fact.assumed;
                    changed = true;
                }
                const lo_through = clampSlack(a_bounds.lo - fact.c);
                if (lo_through > b_bounds.lo) {
                    bounds[fact.b].lo = lo_through;
                    bounds[fact.b].lo_assumed = a_bounds.lo_assumed | fact.assumed;
                    changed = true;
                }
            }
            for (self.closure_sums.items) |sum| {
                if (relaxSum(bounds, sum, 0)) changed = true;
            }
        }
        for (bounds, self.closure_bounds.items) |expected, actual| {
            std.debug.assert(expected.lo == actual.lo and expected.hi == actual.hi);
            std.debug.assert(expected.lo_assumed == actual.lo_assumed and expected.hi_assumed == actual.hi_assumed);
        }
    }

    /// Relax one sum's relations between its root and operands at
    /// relaxation step `step`; whether a bound moved.
    fn relaxSum(bounds: []RootBounds, sum: ClosureSum, step: u32) bool {
        const a = bounds[sum.a];
        const b = bounds[sum.b];
        const root = bounds[sum.root];
        var moved = false;
        const root_hi = clampSlack(a.hi + b.hi);
        if (root_hi < root.hi) {
            const r = &bounds[sum.root];
            r.hi = root_hi;
            r.hi_assumed = a.hi_assumed | b.hi_assumed;
            r.hi_moved = step;
            moved = true;
        }
        const root_lo = clampSlack(a.lo + b.lo);
        if (root_lo > root.lo) {
            const r = &bounds[sum.root];
            r.lo = root_lo;
            r.lo_assumed = a.lo_assumed | b.lo_assumed;
            r.lo_moved = step;
            moved = true;
        }
        const after = bounds[sum.root];
        const a_hi = clampSlack(after.hi - b.lo);
        if (a_hi < a.hi) {
            const p = &bounds[sum.a];
            p.hi = a_hi;
            p.hi_assumed = after.hi_assumed | b.lo_assumed;
            p.hi_moved = step;
            moved = true;
        }
        const b_hi = clampSlack(after.hi - a.lo);
        if (b_hi < b.hi) {
            const p = &bounds[sum.b];
            p.hi = b_hi;
            p.hi_assumed = after.hi_assumed | a.lo_assumed;
            p.hi_moved = step;
            moved = true;
        }
        const a_lo = clampSlack(after.lo - b.hi);
        if (a_lo > a.lo) {
            const p = &bounds[sum.a];
            p.lo = a_lo;
            p.lo_assumed = after.lo_assumed | b.hi_assumed;
            p.lo_moved = step;
            moved = true;
        }
        const b_lo = clampSlack(after.lo - a.hi);
        if (b_lo > b.lo) {
            const p = &bounds[sum.b];
            p.lo = b_lo;
            p.lo_assumed = after.lo_assumed | a.hi_assumed;
            p.lo_moved = step;
            moved = true;
        }
        return moved;
    }

    /// A root's position in the sum closure, entering it at its own window
    /// when it is new.
    fn closurePosition(self: *Pass, root: NodeId) ResourceError!u32 {
        if (self.closure_positions.get(root)) |pos| return pos;
        const pos: u32 = @intCast(self.query_queue.items.len);
        self.closure_positions.set(root, pos);
        try self.query_queue.append(self.allocator, root);
        const node = self.nodes.items[root];
        try self.closure_bounds.append(self.allocator, .{ .lo = node.lo, .hi = node.hi, .lo_assumed = 0, .hi_assumed = 0 });
        return pos;
    }

    /// Fact form of `value(a) <= value(b) + k`, normalized to roots. The
    /// widest offsets keep the root-level fact sound for any value in either
    /// node's window.
    fn orderingFact(self: *const Pass, a: NodeId, b: NodeId, k: i128, origin: FactOrigin) Fact {
        return .{
            .a = self.rootOf(a),
            .b = self.rootOf(b),
            .c = k + self.offHiOf(b) - self.offLoOf(a),
            .origin = origin,
        };
    }

    /// Begin seeding a region's facts: the same fact arrives from several
    /// seeds (the raw meet, the stable meet, persisted loop facts), and a
    /// repeat would spend the fact cap and slow the merge meets, so seeds
    /// are deduplicated as they arrive.
    fn beginSeeding(self: *Pass) void {
        self.fact_seen.clearRetainingCapacity();
        self.seeding = true;
    }

    fn endSeeding(self: *Pass) void {
        self.seeding = false;
    }

    fn addFact(self: *Pass, fact: Fact) ResourceError!void {
        if (builtin.mode == .debug) {
            if (self.nodes.items[fact.a].root != fact.a or self.nodes.items[fact.b].root != fact.b) {
                invariant(
                    "range_prove addFact requires root nodes (a=n{d} root=n{d}, b=n{d} root=n{d})",
                    .{ fact.a, self.nodes.items[fact.a].root, fact.b, self.nodes.items[fact.b].root },
                );
            }
        }
        if (self.seeding) {
            const gop = try self.fact_seen.getOrPut(.{ .a = fact.a, .b = fact.b, .c = fact.c, .assumed = fact.assumed });
            if (gop.found_existing) return;
        }
        if (self.facts.items.len >= max_facts) {
            self.facts_hit_cap = true;
            return;
        }
        try self.pushFact(fact);
    }

    /// Append a fact to the path and link it under both of its roots.
    fn pushFact(self: *Pass, fact: Fact) ResourceError!void {
        const index: u32 = @intCast(self.facts.items.len);
        const top = @max(fact.a, fact.b);
        if (top >= self.fwd_heads.items.len) {
            try self.fwd_heads.appendNTimes(self.allocator, .none, top + 1 - self.fwd_heads.items.len);
            try self.bwd_heads.appendNTimes(self.allocator, .none, top + 1 - self.bwd_heads.items.len);
        }
        try self.facts.append(self.allocator, fact);
        try self.fact_links.append(self.allocator, .{
            .fwd_prev = self.fwd_heads.items[fact.a],
            .bwd_prev = self.bwd_heads.items[fact.b],
        });
        self.fwd_heads.items[fact.a] = .some(index);
        self.bwd_heads.items[fact.b] = .some(index);
        self.facts_version +%= 1;
        self.invalidateRoot(fact.a);
        self.invalidateRoot(fact.b);
    }

    /// Drop the facts above `len`, unlinking each from its roots.
    fn truncateFacts(self: *Pass, len: usize) void {
        if (self.facts.items.len > len) self.facts_version +%= 1;
        while (self.facts.items.len > len) {
            const fact = self.facts.pop().?;
            const link = self.fact_links.pop().?;
            self.fwd_heads.items[fact.a] = link.fwd_prev;
            self.bwd_heads.items[fact.b] = link.bwd_prev;
            self.invalidateRoot(fact.a);
            self.invalidateRoot(fact.b);
        }
        if (self.facts_hit_cap and self.facts.items.len < max_facts) {
            self.facts_hit_cap = false;
            self.invalidateAllSumGroups();
        }
    }

    /// Whether any path fact mentions a root.
    fn rootHasFacts(self: *const Pass, root: NodeId) bool {
        if (root >= self.fwd_heads.items.len) return false;
        return self.fwd_heads.items[root] != .none or self.bwd_heads.items[root] != .none;
    }

    /// Whether any path fact leaves `root` in `direction`.
    fn rootHasDirectedFacts(self: *const Pass, root: NodeId, direction: Direction) bool {
        if (root >= self.fwd_heads.items.len) return false;
        return switch (direction) {
            .forward => self.fwd_heads.items[root] != .none,
            .backward => self.bwd_heads.items[root] != .none,
        };
    }

    const Direction = enum { forward, backward };

    /// Shortest slack from `start` to every root the path's facts reach
    /// from it, into `query_best`: forward along `a <= b + c` from `a` to
    /// `b`, or backward from `b` to `a`. At most `query_visit_cap` roots
    /// are reached, nearest first and through the path's older facts
    /// first, so the roots a region's seeded facts relate are reached
    /// ahead of the ones its own branches add and the bounds persisted
    /// from them come back the same round after round. The worklist is
    /// first in, first out, so a root comes off it at most once per pass
    /// over the roots reached so far, and without a negative cycle among
    /// them its slack settles within as many passes as there are roots: a
    /// root coming off more times than that means the facts hold a
    /// negative cycle (no execution satisfies them together), and the
    /// walk ends there with the slacks it has.
    inline fn queryBestGet(self: *const Pass, root: NodeId) ?QueryBest {
        if (root >= self.query_best.len()) return null;
        return self.query_best.get(root);
    }

    fn relaxFrom(self: *Pass, start: NodeId, direction: Direction) ResourceError!void {
        switch (direction) {
            .forward => try self.relaxFromDir(start, .forward),
            .backward => try self.relaxFromDir(start, .backward),
        }
    }

    inline fn relaxEdge(
        self: *Pass,
        comptime direction: Direction,
        acc_c: i128,
        acc_assumed: u64,
        fact_index: u32,
        queue: *[query_visit_cap]NodeId,
        q_tail: *usize,
    ) void {
        const fact = self.facts.items[fact_index];
        const other = switch (direction) {
            .forward => fact.b,
            .backward => fact.a,
        };
        const next_acc = clampSlack(acc_c + fact.c);
        const other_node = self.nodes.items[other];
        const is_const = other_node.lo == other_node.hi;
        if (self.query_best.contains(other)) {
            const known = self.query_best.ptr(other);
            if (next_acc >= known.c) return;
            known.c = next_acc;
            known.assumed = acc_assumed | fact.assumed;
            self.query_used |= fact.assumed;
            if (is_const or known.queued) return;
            known.queued = true;
        } else {
            if (self.query_reached.items.len >= query_visit_cap) return;
            self.query_best.set(other, .{ .c = next_acc, .assumed = acc_assumed | fact.assumed, .queued = !is_const });
            self.query_reached.appendAssumeCapacity(other);
            self.query_used |= fact.assumed;
            if (self.isSumEnd(other)) self.reached_sum_end = true;
            if (is_const) return;
        }
        queue[q_tail.* & (query_visit_cap - 1)] = other;
        q_tail.* += 1;
    }

    fn relaxFromDir(self: *Pass, start: NodeId, comptime direction: Direction) ResourceError!void {
        comptime std.debug.assert(std.math.isPowerOfTwo(query_visit_cap));
        self.query_best.reset();
        if (self.nodes.items.len > self.query_best.len()) {
            const cur = self.query_best.len();
            try self.query_best.ensureLen(self.allocator, @max(self.nodes.items.len, cur + cur / 2 + 16));
        }
        self.query_reached.clearRetainingCapacity();
        try self.query_reached.ensureTotalCapacity(self.allocator, query_visit_cap);
        self.query_best.set(start, .{ .c = 0, .queued = true });
        self.query_reached.appendAssumeCapacity(start);
        var queue: [query_visit_cap]NodeId = undefined;
        queue[0] = start;
        var q_head: usize = 0;
        var q_tail: usize = 1;
        self.reached_sum_end = self.isSumEnd(start);
        self.work.walks += 1;
        defer self.work.walk_roots += q_head;
        const heads = switch (direction) {
            .forward => self.fwd_heads.items,
            .backward => self.bwd_heads.items,
        };
        const links = self.fact_links.items;
        while (q_head < q_tail) {
            const node = queue[q_head & (query_visit_cap - 1)];
            q_head += 1;
            const acc = self.query_best.ptr(node);
            acc.queued = false;
            acc.visits += 1;
            if (acc.visits > self.query_reached.items.len) return;
            const acc_c = acc.c;
            const acc_assumed = acc.assumed;
            if (node >= heads.len) continue;
            const first = heads[node].get() orelse continue;
            const second_opt = switch (direction) {
                .forward => links[first].fwd_prev,
                .backward => links[first].bwd_prev,
            };
            if (second_opt == .none) {
                self.relaxEdge(direction, acc_c, acc_assumed, first, &queue, &q_tail);
                continue;
            }
            // The links run newest first; gather them to walk oldest first.
            var small_edges: [16]u32 = undefined;
            small_edges[0] = first;
            var small_len: usize = 1;
            var cursor = second_opt;
            while (cursor.get()) |index| {
                if (small_len < small_edges.len) {
                    small_edges[small_len] = index;
                    small_len += 1;
                    cursor = switch (direction) {
                        .forward => links[index].fwd_prev,
                        .backward => links[index].bwd_prev,
                    };
                } else {
                    self.query_edges.clearRetainingCapacity();
                    try self.query_edges.appendSlice(self.allocator, small_edges[0..small_len]);
                    var spill_cursor: OptionalU32 = .some(index);
                    while (spill_cursor.get()) |spill_idx| {
                        try self.query_edges.append(self.allocator, spill_idx);
                        spill_cursor = switch (direction) {
                            .forward => links[spill_idx].fwd_prev,
                            .backward => links[spill_idx].bwd_prev,
                        };
                    }
                    var edge = self.query_edges.items.len;
                    while (edge > 0) {
                        edge -= 1;
                        self.relaxEdge(direction, acc_c, acc_assumed, self.query_edges.items[edge], &queue, &q_tail);
                    }
                    small_len = 0;
                    break;
                }
            }
            while (small_len > 0) {
                small_len -= 1;
                self.relaxEdge(direction, acc_c, acc_assumed, small_edges[small_len], &queue, &q_tail);
            }
        }
    }

    /// `relaxFrom` with the facts of the sums it touches stated on the
    /// path: the walk is redone after stating the stale sums among the
    /// roots it reached, until it reaches none, since a sum's facts cannot
    /// extend a walk that reaches no root of it. The sums touching the
    /// start are stated before the first walk.
    fn relaxFresh(self: *Pass, start: NodeId, direction: Direction) ResourceError!void {
        if (!self.refreshing_sums and self.isSumEnd(start)) {
            if (builtin.mode == .debug or self.rootHasStaleSum(start)) {
                try self.refreshSumsTouching(&.{start});
            }
        }
        const used_before = self.query_used;
        while (true) {
            try self.relaxFrom(start, direction);
            if (self.refreshing_sums or !self.reached_sum_end) return;
            var any_stale = builtin.mode == .debug;
            if (!any_stale) {
                for (self.query_reached.items) |root| {
                    if (self.rootHasStaleSum(root)) {
                        any_stale = true;
                        break;
                    }
                }
            }
            if (!any_stale) return;
            try self.beginRefreshSet();
            for (self.query_reached.items) |root| {
                if (self.isSumEnd(root)) try self.gatherStaleSums(root);
            }
            if (self.refresh_set.items.len == 0) return;
            try self.refreshSums();
            self.query_used = used_before;
        }
    }

    /// Tightest constant upper bound of a root from the roots a forward
    /// walk reached: the least window ceiling plus slack.
    fn hiConstReached(self: *Pass, start: NodeId) i128 {
        var best: i128 = self.nodes.items[start].hi;
        for (self.query_reached.items) |root| {
            const acc = self.query_best.get(root).?;
            const through = clampSlack(self.nodes.items[root].hi + acc.c);
            if (through < best) best = through;
        }
        return best;
    }

    /// Tightest provable constant lower bound of a root node, following fact
    /// edges backward: from `x <= r + c` and a bound on `x`, `r` is bounded.
    fn loConstOfRoot(self: *Pass, start: NodeId) ResourceError!i128 {
        if (!self.isSumEnd(start) and (start >= self.bwd_heads.items.len or self.bwd_heads.items[start] == .none)) {
            return self.nodes.items[start].lo;
        }
        try self.relaxFresh(start, .backward);
        var best: i128 = self.nodes.items[start].lo;
        for (self.query_reached.items) |root| {
            const acc = self.query_best.get(root).?;
            const through = clampSlack(self.nodes.items[root].lo - acc.c);
            if (through > best) best = through;
        }
        return best;
    }

    /// Proves `value(a) <= value(b) + k`, or returns false when unprovable.
    /// The narrowest offsets make the root-level goal imply the node-level
    /// one for any value in either node's window.
    fn proveLe(self: *Pass, a: NodeId, b: NodeId, k: i128) ResourceError!bool {
        const proven = try self.proveLeQuery(a, b, k);
        self.proof_assumed |= self.query_used;
        return proven;
    }

    fn proveLeQuery(self: *Pass, a: NodeId, b: NodeId, k: i128) ResourceError!bool {
        self.query_used = 0;
        const ra = self.rootOf(a);
        const rb = self.rootOf(b);
        const m = k + self.offLoOf(b) - self.offHiOf(a);
        if (builtin.mode == .debug) self.last_claim = .{ .ordering = .{ .a = ra, .b = rb, .m = m } };
        if (ra == rb) return m >= 0;

        // Reach rb from ra along fact edges with accumulated slack <= m.
        try self.relaxFresh(ra, .forward);
        if (self.queryBestGet(rb)) |acc| {
            if (acc.c <= m) return true;
        }

        // Constant route: every value of ra is at most every value of rb + m.
        const hi_a = self.hiConstReached(ra);
        const lo_b = try self.loConstOfRoot(rb);
        return hi_a <= lo_b + m;
    }

    /// Add an ordering fact the current path does not already hold; whether
    /// it was added.
    fn addFactOnce(self: *Pass, fact: Fact) ResourceError!bool {
        if (fact.a < self.fwd_heads.items.len) {
            var cursor = self.fwd_heads.items[fact.a];
            while (cursor.get()) |index| {
                const have = self.facts.items[index];
                if (have.b == fact.b and have.c <= fact.c) return false;
                cursor = self.fact_links.items[index].fwd_prev;
            }
        }
        const before = self.facts.items.len;
        try self.addFact(fact);
        return self.facts.items.len != before;
    }

    /// Link the sum at `index` under one of its roots.
    fn linkSum(self: *Pass, index: u32, slot: usize, root: NodeId) ResourceError!void {
        if (root >= self.sum_heads.len()) try self.sum_heads.ensureLen(self.allocator, root + 1);
        self.sums.items[index].prev[slot] = .of(self.sum_heads.get(root));
        self.sum_heads.set(root, index);
    }

    fn isSumEnd(self: *const Pass, root: NodeId) bool {
        return root < self.sum_heads.len() and self.sum_heads.contains(root);
    }

    /// Relate the sum `root` of the roots `ra` and `rb` to every other sum
    /// whose operands the path's facts bound one by one: from `a <= p + c1`
    /// and `b <= q + c2`, `a + b <= p + q + c1 + c2`, and from `p <= a + c1`
    /// and `q <= b + c2` the reverse. Every sum root stands for the exact
    /// sum, so the facts hold of the mathematical values whatever the
    /// operations computing them do. A read at `candidate + len` is thereby
    /// bounded by a guard on `current + limit` when the candidate is at or
    /// before the current position and the length below the limit, which a
    /// shared operand alone cannot express.
    fn relateSumsByOperands(self: *Pass, root: NodeId, ra: NodeId, rb: NodeId) ResourceError!void {
        for ([_]Direction{ .forward, .backward }) |direction| {
            try self.relaxFresh(ra, direction);
            self.operand_slack.clearRetainingCapacity();
            for (self.query_reached.items) |p| {
                if (p >= self.sum_heads.len()) continue;
                var has_other = false;
                var check = self.sum_heads.get(p);
                while (check) |index| {
                    const other = self.sums.items[index];
                    check = other.prev[sumSlot(other, p)].get();
                    if (other.root != root and other.root != p) {
                        has_other = true;
                        break;
                    }
                }
                if (!has_other) continue;
                const acc = self.query_best.get(p).?;
                try self.operand_slack.put(p, .{ .c = acc.c, .assumed = acc.assumed });
            }
            if (self.operand_slack.count() == 0) continue;
            try self.relaxFresh(rb, direction);
            var from_a = self.operand_slack.iterator();
            while (from_a.next()) |entry| {
                const p = entry.key_ptr.*;
                var cursor = self.sum_heads.get(p);
                while (cursor) |index| {
                    const other = self.sums.items[index];
                    cursor = other.prev[sumSlot(other, p)].get();
                    // Under `p` as the sum's own root, not one of its operands.
                    if (other.root == root or other.root == p) continue;
                    const q = if (other.a == p) other.b else other.a;
                    const to_b = self.queryBestGet(q) orelse continue;
                    const c = clampSlack(entry.value_ptr.c + to_b.c);
                    const assumed = entry.value_ptr.assumed | to_b.assumed;
                    _ = try self.addFactOnce(switch (direction) {
                        .forward => .{ .a = root, .b = other.root, .c = c, .origin = .meet, .assumed = assumed },
                        .backward => .{ .a = other.root, .b = root, .c = c, .origin = .meet, .assumed = assumed },
                    });
                }
            }
        }
    }

    /// Node for the mathematical sum of two dynamic values, or null when they
    /// share a root. The operand roots identify one sum root per round; each
    /// use relates that root to both operands and, through the current
    /// path's facts, to every other sum sharing an operand, since
    /// `a + y <= a + z + c` exactly when `y <= z + c`. The node stands for
    /// the exact sum; the caller decides whether the operation computes it.
    fn sumNode(self: *Pass, lhs: NodeId, rhs: NodeId) ResourceError!?NodeId {
        const ra = self.rootOf(lhs);
        const rb = self.rootOf(rhs);
        if (ra == rb) return null;
        const low = @min(ra, rb);
        const high = @max(ra, rb);
        const na = self.nodes.items[ra];
        const nb = self.nodes.items[rb];
        const root = self.sum_roots.get(low, high) orelse blk: {
            const root = try self.freshRoot(na.lo + nb.lo, na.hi + nb.hi);
            try self.sum_roots.put(low, high, root);
            const index: u32 = @intCast(self.sums.items.len);
            try self.sums.append(self.allocator, .{ .root = root, .a = ra, .b = rb });
            try self.linkSum(index, 0, root);
            try self.linkSum(index, 1, ra);
            try self.linkSum(index, 2, rb);
            self.facts_version +%= 1;
            break :blk root;
        };
        try self.refreshSumsTouching(&.{ root, ra, rb });
        if (self.sums.items.len > 1) {
            try self.relateSumsByOperands(root, ra, rb);
        }
        const off_lo = self.offLoOf(lhs) + self.offLoOf(rhs);
        const off_hi = self.offHiOf(lhs) + self.offHiOf(rhs);
        if (off_lo == 0 and off_hi == 0) return root;
        return try self.addNode(.{ .root = root, .off_lo = off_lo, .off_hi = off_hi, .lo = 0, .hi = 0 });
    }

    // Environments

    fn isSingleAssign(self: *const Pass, local: LocalId) bool {
        return (self.assign_counts.get(local) orelse 0) <= 1;
    }

    /// The local a chain of single-assignment aliases denotes: lowering
    /// binds one alias per use, so the same value is read through a
    /// different local each time, and a stable term keyed by the alias
    /// would never meet itself again.
    fn stableLocalOf(self: *const Pass, local: LocalId) LocalId {
        var current = local;
        while (self.isSingleAssign(current)) {
            const source = self.alias_of.get(current) orelse break;
            if (!self.isSingleAssign(source)) break;
            current = source;
        }
        return current;
    }

    fn lookup(self: *const Pass, local: LocalId) ?Binding {
        if (self.isSingleAssign(local)) return self.global_env.get(local);
        return self.path_env.get(local);
    }

    fn bind(self: *Pass, local: LocalId, binding: Binding) ResourceError!void {
        if (trackedIntMax(self.localLayout(local)) != null) {
            const node = self.nodes.items[binding.node];
            if (node.off_lo == 0 and node.off_hi == 0) try self.exact_ints.put(node.root, local);
        }
        if (self.isSingleAssign(local)) {
            // A single-assignment integer local bound to a root names that
            // root's value in round-stable form, wherever the root came
            // from: a sum of two unrelated values or an unproven checked
            // operation gets a fresh root just as an unbound read does, and
            // facts about it must persist the same way.
            if (trackedIntMax(self.localLayout(local)) != null and self.rootOf(binding.node) == binding.node) {
                if (self.getValueRoot(binding.node) == null) {
                    try self.putValueRoot(binding.node, self.stableLocalOf(local));
                }
            }
            try self.global_env.put(local, binding);
            return;
        }
        if (trackedIntMax(self.localLayout(local)) != null and self.rootOf(binding.node) == binding.node) {
            try self.putPathValueRoot(binding.node, local);
        }
        const entry = try self.path_env.getOrPut(local);
        const prev: ?Binding = if (entry.found_existing) entry.value_ptr.* else null;
        entry.value_ptr.* = binding;
        try self.undo.append(self.allocator, .{
            .local = local,
            .prev = prev,
        });
    }

    /// Value node for a local, materializing and binding a fresh root the
    /// first time an unbound local is read so later reads of the same
    /// unchanged local unify with it. The binding is path-scoped for
    /// reassignable locals, so it never outlives the value it names.
    fn valueOf(self: *Pass, local: LocalId) ResourceError!NodeId {
        if (self.lookup(local)) |binding| return binding.node;
        const node = try self.unknownFor(self.localLayout(local));
        // A single-assignment integer local materialized this way keeps its
        // fresh root for the whole round, so the root denotes the local's
        // value in round-stable form.
        if (trackedIntMax(self.localLayout(local)) != null and self.isSingleAssign(local)) {
            try self.putValueRoot(node, self.stableLocalOf(local));
        }
        try self.bind(local, .{ .node = node });
        return node;
    }

    /// Bind `target` to the value `source` holds, along with what that value
    /// is known to decide.
    fn bindCopy(self: *Pass, target: LocalId, source: LocalId) ResourceError!void {
        const node = try self.valueOf(source);
        const source_binding = self.lookup(source);
        try self.bind(target, .{
            .node = node,
            .pred = if (source_binding) |b| b.pred else null,
            .overflow_pred = if (source_binding) |b| b.overflow_pred else null,
            .arithmetic_chain = if (source_binding) |b| b.arithmetic_chain else null,
        });
    }

    fn bindFresh(self: *Pass, local: LocalId) ResourceError!void {
        const node = try self.unknownFor(self.localLayout(local));
        // As in valueOf: a single-assignment integer local's fresh root
        // denotes its value in round-stable form.
        if (trackedIntMax(self.localLayout(local)) != null and self.isSingleAssign(local)) {
            try self.putValueRoot(node, self.stableLocalOf(local));
        }
        try self.bind(local, .{ .node = node });
    }

    /// Bind a constructed struct to a fresh value whose fields are the
    /// values it was built from, so a later field read finds the field's
    /// node rather than a fresh unknown. Loop exits that carry several values
    /// out through one record depend on this to keep their bounds.
    fn modelStruct(self: *Pass, target: LocalId, fields: LIR.LocalSpan) ResourceError!void {
        const node = try self.unknownFor(self.localLayout(target));
        const field_locals = self.store.getLocalSpan(fields);
        for (0..GuardedList.borrowLen(field_locals)) |i| {
            const field_local = GuardedList.at(field_locals, i);
            const flay = self.localLayout(field_local);
            const is_int = trackedIntMax(flay) != null;
            const is_list = !is_int and self.layouts.getLayout(flay).tag == .list;
            if (!is_int and !is_list) continue;
            const field_node = try self.valueOf(field_local);
            try self.putFieldValue(node, @intCast(i), field_node, is_int);
            try self.struct_roots.put(node, {});
        }
        try self.bind(target, .{ .node = node });
    }

    /// Record the node of a struct root's field; a field once known to hold a
    /// tracked integer stays known as one.
    fn putFieldValue(self: *Pass, root: NodeId, field_idx: u32, node: NodeId, is_int: bool) ResourceError!void {
        const entry = try self.field_values.getOrPut(root, field_idx);
        entry.value_ptr.* = .{ .node = node, .int = is_int or (entry.found_existing and entry.value_ptr.int) };
    }

    /// Bind a field-read target, unifying with earlier reads of the same
    /// field of the same struct value so facts reach every read site.
    fn bindFieldRead(self: *Pass, target: LocalId, source: LocalId, field_idx: u32) ResourceError!void {
        const src_node = try self.valueOf(source);
        const src_root = self.rootOf(src_node);
        if (self.field_values.get(src_root, field_idx)) |field| {
            try self.bind(target, .{ .node = field.node });
            return;
        }
        const node = try self.unknownFor(self.localLayout(target));
        const is_int = trackedIntMax(self.localLayout(target)) != null;
        try self.putFieldValue(src_root, field_idx, node, is_int);
        if (is_int and self.isSingleAssign(target)) try self.putValueRoot(node, self.stableLocalOf(target));
        try self.bind(target, .{ .node = node });
    }

    fn rewindTo(self: *Pass, facts_len: usize, no_overflow_facts_len: usize, undo_len: usize) ResourceError!void {
        self.truncateFacts(facts_len);
        self.no_overflow_facts.shrinkRetainingCapacity(no_overflow_facts_len);
        while (self.undo.items.len > undo_len) {
            const entry = self.undo.pop().?;
            if (entry.prev) |prev| {
                try self.path_env.put(entry.local, prev);
            } else {
                _ = self.path_env.remove(entry.local);
            }
        }
    }

    // Pre-scan: predecessor counts, jump counts, and assignment counts.

    /// Free the storage of every persisted list, before the maps that hold
    /// them are cleared or dropped.
    fn freePersisted(self: *Pass) void {
        var bounds_it = self.loop_bounds.values();
        while (bounds_it.next()) |bounds| bounds.deinit(self.allocator);
        var loop_facts_it = self.loop_facts.valueIterator();
        while (loop_facts_it.next()) |facts| facts.deinit(self.allocator);
        var merge_facts_it = self.merge_facts.valueIterator();
        while (merge_facts_it.next()) |facts| facts.deinit(self.allocator);
        var merge_env_it = self.merge_env.valueIterator();
        while (merge_env_it.next()) |env| env.deinit(self.allocator);
        self.stable_consts.clearRetainingCapacity();
        self.stable_const_map.clearRetainingCapacity();
    }

    /// Reserve the per-merge-head maps for every head the procedure has,
    /// so they never grow during the rounds: the pass runs on an arena,
    /// where a map that grows by doubling leaves every earlier copy
    /// allocated.
    fn reserveMergeStorage(self: *Pass) ResourceError!void {
        var heads: usize = 0;
        var it = self.pred_counts.iterator();
        while (it.next()) |entry| {
            if (entry.value_ptr.* > 1) heads += 1;
        }
        const joins = self.join_stmts.count();
        try self.merge_states.ensureTotalCapacity(heads + joins);
        try self.merge_facts.ensureTotalCapacity(heads + joins);
        try self.merge_env.ensureTotalCapacity(heads + joins);
        try self.loop_facts.ensureTotalCapacity(joins);
    }

    fn stmtInsideJoin(self: *const Pass, stmt: CFStmtId, target: JoinPointId) bool {
        var cur = self.enclosing_join.get(stmt);
        while (cur) |join_id| {
            if (join_id == target) return true;
            cur = self.join_parent.get(join_id);
        }
        return false;
    }

    fn prescanProc(self: *Pass, proc: LIR.LirProcSpec) ResourceError!void {
        if (self.read_counts) |*counts| counts.deinit();
        self.read_counts = null;
        const args = self.store.getLocalSpan(proc.args);
        for (0..GuardedList.borrowLen(args)) |i| {
            try self.bumpAssign(GuardedList.at(args, i));
        }

        self.scratch.clearRetainingCapacity();
        const seen = &self.prescan_seen;
        seen.clearRetainingCapacity();

        try self.scratch.append(self.allocator, proc.body.get().?);
        try self.bumpPred(proc.body.get().?);
        while (self.scratch.pop()) |current| {
            if (seen.contains(current)) continue;
            try seen.put(current, {});
            const stmt = self.store.getCFStmt(current);
            switch (stmt) {
                .assign_ref => |s| if (s.op.kind == .local) {
                    try self.alias_of.put(s.target, s.op.source);
                    try self.alias_defs.put(s.target, current);
                },
                .init_uninitialized => |s| try self.uninit_locals.put(s.target, {}),
                inline .store_struct, .store_tag => |s| try self.bumpAssign(s.dest),
                .join => |s| {
                    try self.join_stmts.put(s.id, current);
                    try self.joins_in_order.append(self.allocator, current);
                    // The body is only entered through jumps, so it is only
                    // scanned once a reachable jump to it appears. Scanning it
                    // eagerly would let jumps inside dead arms inflate the
                    // predecessor counts of live statements.
                },
                .jump => |s| {
                    const count = try self.jump_counts.getOrPut(s.target);
                    if (!count.found_existing) count.value_ptr.* = 0;
                    count.value_ptr.* += 1;
                    try self.jump_records.append(self.allocator, .{ .target = s.target, .stmt = current });
                    // The join definition dominates its jumps, so its body is
                    // already known by the time the first jump appears.
                    if (count.value_ptr.* == 1) {
                        if (self.join_stmts.get(s.target)) |join_stmt| {
                            const body = self.store.getCFStmtImmediate(join_stmt).join.body;
                            if (self.body_joins.contains(body)) try self.shared_join_bodies.put(body, {});
                            try self.body_joins.put(body, s.target);
                            if (!seen.contains(body)) try self.scratch.append(self.allocator, body);
                        }
                    }
                },
                .assign_literal,
                .assign_call,
                .assign_call_erased,
                .assign_packed_erased_fn,
                .assign_low_level,
                .assign_list,
                .assign_struct,
                .assign_tag,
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
                .arena_enter,
                .arena_exit,
                .switch_stmt,
                .switch_initialized_payload,
                .str_match,
                .str_match_set,
                .ret,
                .crash,
                => {},
            }
            if (BodyClone.definedTarget(stmt)) |target| {
                try self.bumpAssign(target);
                try self.def_stmts.put(target, current);
            }
            try BodyClone.forEachFlowSuccessor(self.store, stmt, self, edgeTo);
        }
        try self.collectSharedJoinBodies();
        if (self.join_stmts.count() != 0) try self.scanJoinNesting(proc.body.get().?);
        if (self.body_joins.count() != 0) {
            // Only joins with a reachable jump from inside their lexical body
            // can form a loop. Skip building the reverse CFG entirely when the
            // procedure has no loops, and scan only loop joins when it does.
            self.scratch.clearRetainingCapacity();
            for (self.jump_records.items) |record| {
                if (!self.stmtInsideJoin(record.stmt, record.target)) continue;
                const join_stmt = self.join_stmts.get(record.target) orelse continue;
                const join_body = self.store.getCFStmtImmediate(join_stmt).join.body;
                if (self.body_joins.get(join_body) != record.target) continue;
                const gop = try self.back_jumps.getOrPut(record.target);
                if (!gop.found_existing) {
                    gop.value_ptr.* = 0;
                    try self.scratch.append(self.allocator, join_body);
                }
            }
            if (self.scratch.items.len != 0) {
                try self.buildLoopScan(proc.body.get().?);
                for (self.scratch.items) |join_body| {
                    const join_id = self.body_joins.get(join_body).?;
                    try self.scanLoopAssigned(join_id, join_body);
                }
                var back_it = self.back_jumps.iterator();
                while (back_it.next()) |kv| {
                    if (kv.value_ptr.* == 0) continue;
                    var outer = self.join_parent.get(kv.key_ptr.*);
                    while (outer) |join_id| {
                        if ((try self.enclosing_loops.getOrPut(join_id)).found_existing) break;
                        outer = self.join_parent.get(join_id);
                    }
                }
            }
            if (builtin.mode == .debug) {
                if (self.scratch.items.len == 0) try self.buildLoopScan(proc.body.get().?);
                const scan = &self.loop_scan;
                var check_it = self.body_joins.iterator();
                while (check_it.next()) |kv| {
                    const join_id = kv.value_ptr.*;
                    if ((self.back_jumps.get(join_id) orelse 0) != 0) continue;
                    if (scan.jumps_to.getPtr(join_id)) |jumps| {
                        for (jumps.items) |jump| {
                            const owner = self.enclosing_join.get(scan.stmts.items[jump]) orelse continue;
                            if (owner == join_id or scan.encloses(join_id, owner)) {
                                invariant("loop pre-filter missed back-jump for join {d}", .{@backingInt(join_id)});
                            }
                        }
                    }
                }
            }
        }
        try self.buildMergeLiveness(proc.body.get().?);
    }

    /// Lowering may let a join body be a statement another path also arrives
    /// at without a jump, or the body of another join. Such a body is not
    /// entered only through one join's jumps, and its edges come from
    /// different regions, whose nodes cannot be met. It is a merge that starts
    /// from nothing: no edge's bindings or facts reach it.
    fn collectSharedJoinBodies(self: *Pass) ResourceError!void {
        var bodies = self.body_joins.iterator();
        while (bodies.next()) |kv| {
            if (self.predCount(kv.key_ptr.*) != 0) try self.shared_join_bodies.put(kv.key_ptr.*, {});
        }
        for (self.joins_in_order.items) |join_stmt| {
            const join = self.store.getCFStmtImmediate(join_stmt).join;
            if (!self.shared_join_bodies.contains(join.body)) continue;
            _ = self.body_joins.remove(join.body);
            const entry = try self.pred_counts.getOrPut(join.body);
            if (!entry.found_existing) entry.value_ptr.* = 0;
            entry.value_ptr.* += self.jumpCount(join.id);
        }
    }

    fn edgeTo(self: *Pass, stmt: CFStmtId) ResourceError!void {
        try self.bumpPred(stmt);
        try self.scratch.append(self.allocator, stmt);
    }

    fn bumpPred(self: *Pass, stmt: CFStmtId) ResourceError!void {
        const entry = try self.pred_counts.getOrPut(stmt);
        if (!entry.found_existing) entry.value_ptr.* = 0;
        entry.value_ptr.* += 1;
    }

    fn bumpAssign(self: *Pass, local: LocalId) ResourceError!void {
        const entry = try self.assign_counts.getOrPut(local);
        if (!entry.found_existing) entry.value_ptr.* = 0;
        entry.value_ptr.* += 1;
    }

    fn predCount(self: *const Pass, stmt: CFStmtId) u32 {
        return self.pred_counts.get(stmt) orelse 0;
    }

    /// End the round's merge states, keeping each state's lists for the
    /// next round's captures of the same head.
    fn retireMergeStates(self: *Pass) void {
        var it = self.merge_states.valueIterator();
        while (it.next()) |state| {
            state.live = false;
            state.facts.clearRetainingCapacity();
            state.env.clearRetainingCapacity();
            state.stable.len = 0;
            state.entry_stable.len = 0;
            state.captures = 0;
            state.entry_captures = 0;
        }
    }

    fn freeMergeStates(self: *Pass) void {
        var it = self.merge_states.valueIterator();
        while (it.next()) |state| {
            state.facts.deinit(self.allocator);
            state.env.deinit(self.allocator);
            state.stable.deinit(self.allocator);
            state.entry_stable.deinit(self.allocator);
        }
        self.merge_states.clearRetainingCapacity();
        for (self.free_merge_states.items) |*state| {
            state.facts.deinit(self.allocator);
            state.env.deinit(self.allocator);
            state.stable.deinit(self.allocator);
            state.entry_stable.deinit(self.allocator);
        }
        self.free_merge_states.clearRetainingCapacity();
    }

    /// Return an already-consumed acyclic merge's backing storage to the pool
    /// so downstream sequential merges reuse its hot allocations instead of
    /// retaining one buffer per merge head.
    fn recycleMergeState(self: *Pass, head: CFStmtId) ResourceError!void {
        const state = self.merge_states.getPtr(head) orelse return;
        if (!state.live) return;
        var recycled = state.*;
        state.* = .{ .live = false, .captures = 0, .facts = .empty, .stable = .{}, .env = .empty, .entry_captures = 0, .entry_stable = .{} };
        recycled.live = false;
        recycled.captures = 0;
        recycled.entry_captures = 0;
        recycled.facts.clearRetainingCapacity();
        recycled.env.clearRetainingCapacity();
        recycled.stable.len = 0;
        recycled.entry_stable.len = 0;
        try self.free_merge_states.append(self.allocator, recycled);
    }

    fn poolBounds(self: *Pass, bounds: MeetBounds) ResourceError!OptionalU32 {
        if (bounds.len == 0) return .none;
        const idx: u32 = @intCast(self.meet_bounds_pool.items.len);
        try self.meet_bounds_pool.append(self.allocator, bounds);
        return .some(idx);
    }

    fn pooledBoundsSlice(self: *const Pass, slot: OptionalU32) []const MeetBound {
        const idx = slot.get() orelse return &.{};
        return self.meet_bounds_pool.items[idx].slice();
    }

    fn pooledBoundsLen(self: *const Pass, slot: OptionalU32) usize {
        const idx = slot.get() orelse return 0;
        return self.meet_bounds_pool.items[idx].len;
    }

    fn setPooledBounds(self: *Pass, slot: *OptionalU32, bounds: MeetBounds) ResourceError!void {
        if (bounds.len == 0) {
            slot.* = .none;
            return;
        }
        if (slot.get()) |idx| {
            self.meet_bounds_pool.items[idx] = bounds;
        } else {
            slot.* = try self.poolBounds(bounds);
        }
    }

    fn internStableConst(self: *Pass, value: i128) ResourceError!u32 {
        const gop = try self.stable_const_map.getOrPut(value);
        if (!gop.found_existing) {
            const idx: u32 = @intCast(self.stable_consts.items.len);
            try self.stable_consts.append(self.allocator, value);
            gop.value_ptr.* = idx;
        }
        return gop.value_ptr.*;
    }

    /// The upper bound a fresh unconstrained value of `layout_idx` already
    /// carries: `trackedIntMax` for tracked unsigned ints, `1` for `Bool`,
    /// and `maxInt(u64)` otherwise.
    fn typeNaturalHi(layout_idx: layout_mod.Idx) i128 {
        if (trackedIntMax(layout_idx)) |max| return max;
        if (layout_idx == .bool) return 1;
        return std.math.maxInt(u64);
    }

    /// This round's state for a merge head, if any edge into it was
    /// captured this round.
    fn liveMergeState(self: *Pass, head: CFStmtId) ?*MergeState {
        const state = self.merge_states.getPtr(head) orelse return null;
        return if (state.live) state else null;
    }

    /// A binding is worth carrying through a merge when it says something a
    /// fresh unknown of its type would not: a derived offset window, a root
    /// range narrower than the type's own bounds, or a root some collected
    /// fact mentions. Plain temporaries fail all three, which keeps merge
    /// meets small in large procs.
    fn captureWorthy(self: *const Pass, local: ?LocalId, node_id: NodeId) bool {
        const node = self.nodes.items[node_id];
        if (node.root != node_id) return true;
        const natural_hi = if (local) |l| typeNaturalHi(self.localLayout(l)) else std.math.maxInt(u64);
        if (node.lo != 0 or node.hi != natural_hi) return true;
        // A list with a materialized length term carries length bounds.
        if (self.len_terms.contains(node.root)) return true;
        // A constructed struct carries its fields' bounds.
        if (self.struct_roots.contains(node.root)) return true;
        // A loop parameter's value keeps its identity through merges so a
        // back edge carrying it unchanged is recognized.
        if (self.seeded_param_root_set.contains(node.root)) return true;
        return self.rootHasFacts(node.root);
    }

    /// Whether `join_id` has at least one back edge (is an actual loop join).
    fn isLoopJoin(self: *const Pass, join_id: JoinPointId) bool {
        return (self.back_jumps.get(join_id) orelse 0) > 0;
    }

    /// Whether `local` is one of `join_id`'s parameters.
    fn isLoopParam(self: *const Pass, join_id: JoinPointId, local: LocalId) bool {
        const join_stmt = self.join_stmts.get(join_id) orelse return false;
        const params = self.store.getLocalSpan(self.store.getCFStmtImmediate(join_stmt).join.params);
        for (0..GuardedList.borrowLen(params)) |i| {
            if (GuardedList.at(params, i) == local) return true;
        }
        return false;
    }

    /// Whether the edge being captured into `head` comes from outside the
    /// loop `head` begins. A jump from any region inside the loop body is a
    /// back edge, so the regions of joins nested in that body count as
    /// inside; a merge that begins no loop treats every other region as
    /// outside.
    fn edgeEntersLoop(self: *const Pass, head: CFStmtId) bool {
        const region = self.current_region orelse return true;
        if (region == head) return false;
        const loop_join = self.body_joins.get(head) orelse return true;
        var enclosing = self.enclosing_join.get(region);
        while (enclosing) |join_id| {
            if (join_id == loop_join) return false;
            enclosing = self.join_parent.get(join_id);
        }
        return true;
    }

    /// Record which join body lexically contains each reachable statement.
    /// Join bodies are descended directly and jump targets are not followed,
    /// so the result is the declaration nesting rather than the control-flow
    /// reachability the walk itself uses.
    fn scanJoinNesting(self: *Pass, body: CFStmtId) ResourceError!void {
        const stack = &self.nesting_stack;
        const seen = &self.nesting_seen;
        const successors = &self.nesting_successors;
        stack.clearRetainingCapacity();
        seen.clearRetainingCapacity();
        successors.clearRetainingCapacity();

        try stack.append(self.allocator, .{ .stmt = body, .join = null });
        while (stack.pop()) |item| {
            if (seen.contains(item.stmt)) continue;
            try seen.put(item.stmt, {});
            if (item.join) |join_id| try self.enclosing_join.put(item.stmt, join_id);
            switch (self.store.getCFStmtImmediate(item.stmt).*) {
                .join => |s| {
                    if (item.join) |outer| try self.join_parent.put(s.id, outer);
                    try stack.append(self.allocator, .{ .stmt = s.body, .join = s.id });
                    try stack.append(self.allocator, .{ .stmt = s.remainder, .join = item.join });
                },
                // A jump's target is not followed: it has no structural successor.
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
                .jump,
                .ret,
                .crash,
                .arena_enter,
                .arena_exit,
                => {
                    successors.clearRetainingCapacity();
                    try BodyClone.appendSuccessors(self.store, successors, item.stmt, self.allocator);
                    for (successors.items) |next| try stack.append(self.allocator, .{ .stmt = next, .join = item.join });
                },
            }
        }
    }

    /// Every reachable statement of a procedure, numbered, with its
    /// predecessors on the successor relation the loop scans follow, the
    /// reachable jumps to each join, and the join-nesting tree numbered so
    /// that whether a join's body encloses another join is an interval test.
    /// Built once per procedure; each loop's scan reuses it.
    const LoopScan = struct {
        stmts: std.ArrayList(CFStmtId) = .empty,
        index_of: collections.DenseMap(CFStmtId, u32),
        successors: std.ArrayList(CFStmtId) = .empty,
        edges: std.ArrayList(LoopEdge) = .empty,
        pred_start: std.ArrayList(u32) = .empty,
        preds: std.ArrayList(u32) = .empty,
        jumps_to: collections.DenseMap(JoinPointId, std.ArrayList(u32)),
        join_order: collections.DenseMap(JoinPointId, JoinOrder),
        join_children: collections.DenseMap(JoinPointId, std.ArrayList(JoinPointId)),
        join_roots: std.ArrayList(JoinPointId) = .empty,
        join_stack: std.ArrayList(NestingFrame) = .empty,
        /// The nodes on the current loop's cycle.
        mark: collections.EpochSet(u32, .stamps, .internal) = .{},
        pending: std.ArrayList(u32) = .empty,
        cycle: std.ArrayList(u32) = .empty,

        const LoopEdge = struct { from: u32, to: u32 };
        const JoinOrder = struct { pre: u32, post: u32 };
        const NestingFrame = struct { id: JoinPointId, next: u32 };

        fn init(allocator: Allocator) LoopScan {
            return .{
                .index_of = collections.DenseMap(CFStmtId, u32).init(allocator),
                .jumps_to = collections.DenseMap(JoinPointId, std.ArrayList(u32)).init(allocator),
                .join_order = collections.DenseMap(JoinPointId, JoinOrder).init(allocator),
                .join_children = collections.DenseMap(JoinPointId, std.ArrayList(JoinPointId)).init(allocator),
            };
        }

        /// Empty the scan for another build, keeping its memory.
        fn clear(self: *LoopScan) void {
            self.stmts.clearRetainingCapacity();
            self.index_of.clearRetainingCapacity();
            self.successors.clearRetainingCapacity();
            self.edges.clearRetainingCapacity();
            self.pred_start.clearRetainingCapacity();
            self.preds.clearRetainingCapacity();
            var jumps = self.jumps_to.iterator();
            while (jumps.next()) |entry| entry.value_ptr.clearRetainingCapacity();
            self.join_order.clearRetainingCapacity();
            var kids = self.join_children.iterator();
            while (kids.next()) |entry| entry.value_ptr.clearRetainingCapacity();
            self.join_roots.clearRetainingCapacity();
            self.join_stack.clearRetainingCapacity();
            self.pending.clearRetainingCapacity();
            self.cycle.clearRetainingCapacity();
        }

        /// Empty the scan for another procedure: unlike `clear`, the
        /// per-join jump lists are freed too, so no join keeps an entry.
        fn release(self: *LoopScan, allocator: Allocator) void {
            var jumps = self.jumps_to.iterator();
            while (jumps.next()) |entry| entry.value_ptr.deinit(allocator);
            self.jumps_to.clearRetainingCapacity();
            var kids = self.join_children.iterator();
            while (kids.next()) |entry| entry.value_ptr.deinit(allocator);
            self.join_children.clearRetainingCapacity();
            self.clear();
        }

        fn deinit(self: *LoopScan, allocator: Allocator) void {
            self.stmts.deinit(allocator);
            self.index_of.deinit();
            self.successors.deinit(allocator);
            self.edges.deinit(allocator);
            self.pred_start.deinit(allocator);
            self.preds.deinit(allocator);
            var jumps = self.jumps_to.iterator();
            while (jumps.next()) |entry| entry.value_ptr.deinit(allocator);
            self.jumps_to.deinit();
            self.join_order.deinit();
            var kids = self.join_children.iterator();
            while (kids.next()) |entry| entry.value_ptr.deinit(allocator);
            self.join_children.deinit();
            self.join_roots.deinit(allocator);
            self.join_stack.deinit(allocator);
            self.mark.deinit(allocator);
            self.pending.deinit(allocator);
            self.cycle.deinit(allocator);
        }

        fn node(self: *LoopScan, allocator: Allocator, stmt: CFStmtId) ResourceError!u32 {
            const entry = try self.index_of.getOrPut(stmt);
            if (!entry.found_existing) {
                entry.value_ptr.* = @intCast(self.stmts.items.len);
                try self.stmts.append(allocator, stmt);
            }
            return entry.value_ptr.*;
        }

        /// Whether `outer`'s body encloses `inner`'s.
        fn encloses(self: *const LoopScan, outer: JoinPointId, inner: JoinPointId) bool {
            const o = self.join_order.get(outer) orelse return false;
            const i = self.join_order.get(inner) orelse return false;
            return o.pre <= i.pre and i.post <= o.post;
        }
    };

    /// Exact backward liveness of multi-assign locals at basic-block leaders
    /// (including every merge head), computed once per unchanged-CFG phase in
    /// `prescanProc`. Dead multi-assign locals cannot be read on any path from
    /// a merge head, so pruning them at merge entry prevents O(loops^2) carry
    /// of dead locals across sequential loops and branches.
    const MergeLiveness = struct {
        const BlockEdge = struct { from: u32, to: u32 };

        local_bit: collections.DenseMap(LocalId, u32),
        block_of: collections.DenseMap(CFStmtId, u32),
        block_leaders: std.ArrayList(CFStmtId) = .empty,
        word_count: usize = 0,
        use_bits: std.ArrayList(u64) = .empty,
        def_bits: std.ArrayList(u64) = .empty,
        /// Superset of `def_bits` that also includes in-place `store_struct`/
        /// `store_tag` destinations (every local `walkRegion` may rebind).
        write_bits: std.ArrayList(u64) = .empty,
        live_in: std.ArrayList(u64) = .empty,
        pred_start: std.ArrayList(u32) = .empty,
        preds: std.ArrayList(u32) = .empty,
        succ_count: std.ArrayList(u32) = .empty,
        worklist: std.ArrayList(u32) = .empty,
        in_queue: std.ArrayList(bool) = .empty,
        tmp_succs: std.ArrayList(CFStmtId) = .empty,
        tmp_edges: std.ArrayList(BlockEdge) = .empty,
        /// For each simple-diamond merge head (every predecessor block is
        /// either the split block `D` or a single-predecessor block whose sole
        /// predecessor is `D`), maps head -> slot index into `diamond_blocked`
        /// and `diamond_needs_branch_check`.
        diamond_slot: collections.DenseMap(CFStmtId, u32),
        diamond_blocked: std.ArrayList(u64) = .empty,
        diamond_needs_branch_check: std.ArrayList(bool) = .empty,

        fn init(allocator: Allocator) MergeLiveness {
            return .{
                .local_bit = collections.DenseMap(LocalId, u32).init(allocator),
                .block_of = collections.DenseMap(CFStmtId, u32).init(allocator),
                .diamond_slot = collections.DenseMap(CFStmtId, u32).init(allocator),
            };
        }

        fn clear(self: *MergeLiveness) void {
            self.local_bit.clearRetainingCapacity();
            self.block_of.clearRetainingCapacity();
            self.block_leaders.clearRetainingCapacity();
            self.word_count = 0;
            self.use_bits.clearRetainingCapacity();
            self.def_bits.clearRetainingCapacity();
            self.write_bits.clearRetainingCapacity();
            self.live_in.clearRetainingCapacity();
            self.pred_start.clearRetainingCapacity();
            self.preds.clearRetainingCapacity();
            self.succ_count.clearRetainingCapacity();
            self.worklist.clearRetainingCapacity();
            self.in_queue.clearRetainingCapacity();
            self.tmp_succs.clearRetainingCapacity();
            self.tmp_edges.clearRetainingCapacity();
            self.diamond_slot.clearRetainingCapacity();
            self.diamond_blocked.clearRetainingCapacity();
            self.diamond_needs_branch_check.clearRetainingCapacity();
        }

        fn deinit(self: *MergeLiveness, allocator: Allocator) void {
            self.local_bit.deinit();
            self.block_of.deinit();
            self.block_leaders.deinit(allocator);
            self.use_bits.deinit(allocator);
            self.def_bits.deinit(allocator);
            self.write_bits.deinit(allocator);
            self.live_in.deinit(allocator);
            self.pred_start.deinit(allocator);
            self.preds.deinit(allocator);
            self.succ_count.deinit(allocator);
            self.worklist.deinit(allocator);
            self.in_queue.deinit(allocator);
            self.tmp_succs.deinit(allocator);
            self.tmp_edges.deinit(allocator);
            self.diamond_slot.deinit();
            self.diamond_blocked.deinit(allocator);
            self.diamond_needs_branch_check.deinit(allocator);
        }

        fn getOrCreateBlock(self: *MergeLiveness, allocator: Allocator, stmt: CFStmtId) ResourceError!u32 {
            const gop = try self.block_of.getOrPut(stmt);
            if (!gop.found_existing) {
                const id: u32 = @intCast(self.block_leaders.items.len);
                gop.value_ptr.* = id;
                try self.block_leaders.append(allocator, stmt);
                try self.use_bits.appendNTimes(allocator, 0, self.word_count);
                try self.def_bits.appendNTimes(allocator, 0, self.word_count);
                try self.write_bits.appendNTimes(allocator, 0, self.word_count);
                try self.worklist.append(allocator, id);
            }
            return gop.value_ptr.*;
        }
    };

    fn isLiveAtMerge(self: *const Pass, head: CFStmtId, local: LocalId) bool {
        const ml = &self.merge_liveness;
        if (ml.word_count == 0) return true;
        const block_id = ml.block_of.get(head) orelse {
            if (builtin.mode == .debug) {
                invariant("merge liveness missing block for merge head {d}", .{@backingInt(head)});
            }
            return true;
        };
        const bit = ml.local_bit.get(local) orelse return true;
        const word = ml.live_in.items[@as(usize, block_id) * ml.word_count + (bit >> 6)];
        return (word & (@as(u64, 1) << @intCast(bit & 63))) != 0;
    }

    fn isDiamondUnchanged(self: *const Pass, d_slot: u32, local: LocalId, node_id: NodeId) bool {
        const ml = &self.merge_liveness;
        if (ml.diamond_needs_branch_check.items[d_slot] and node_id >= self.current_branch_nodes_len) return false;
        const bit = ml.local_bit.get(local) orelse return false;
        const word = ml.diamond_blocked.items[@as(usize, d_slot) * ml.word_count + (bit >> 6)];
        return (word & (@as(u64, 1) << @intCast(bit & 63))) == 0;
    }

    fn buildMergeLiveness(self: *Pass, body: CFStmtId) ResourceError!void {
        const ml = &self.merge_liveness;
        const gpa = self.allocator;
        ml.clear();

        var has_merge = self.body_joins.count() != 0;
        if (!has_merge) {
            var pred_it = self.pred_counts.iterator();
            while (pred_it.next()) |kv| {
                if (kv.value_ptr.* > 1) {
                    has_merge = true;
                    break;
                }
            }
        }
        if (!has_merge) return;

        var bit_count: u32 = 0;
        var assign_it = self.assign_counts.iterator();
        while (assign_it.next()) |kv| {
            if (kv.value_ptr.* > 1) {
                try ml.local_bit.put(kv.key_ptr.*, bit_count);
                bit_count += 1;
            }
        }
        if (bit_count == 0) return;

        ml.word_count = (bit_count + 63) / 64;
        const wc = ml.word_count;

        const ReadCtx = struct {
            local_bit: *const collections.DenseMap(LocalId, u32),
            use_slice: []u64,
            def_slice: []const u64,

            fn note(ctx: *@This(), local: LocalId) void {
                const bit = ctx.local_bit.get(local) orelse return;
                const w = bit >> 6;
                const mask = @as(u64, 1) << @intCast(bit & 63);
                if ((ctx.def_slice[w] & mask) == 0) ctx.use_slice[w] |= mask;
            }
        };
        const SuccCtx = struct {
            list: *std.ArrayList(CFStmtId),
            allocator: Allocator,

            fn visit(ctx: *@This(), stmt: CFStmtId) Allocator.Error!void {
                try ctx.list.append(ctx.allocator, stmt);
            }
        };

        _ = try ml.getOrCreateBlock(gpa, body);
        while (ml.worklist.pop()) |block_id| {
            var cur = ml.block_leaders.items[block_id];
            const base = @as(usize, block_id) * wc;
            const use_slice = ml.use_bits.items[base .. base + wc];
            const def_slice = ml.def_bits.items[base .. base + wc];
            const write_slice = ml.write_bits.items[base .. base + wc];
            var read_ctx = ReadCtx{
                .local_bit = &ml.local_bit,
                .use_slice = use_slice,
                .def_slice = def_slice,
            };

            while (true) {
                const stmt = self.store.getCFStmt(cur);
                BodyClone.forEachStmtRead(self.store, stmt, &read_ctx, ReadCtx.note);
                if (BodyClone.definedTarget(stmt)) |target| {
                    if (ml.local_bit.get(target)) |bit| {
                        const mask = @as(u64, 1) << @intCast(bit & 63);
                        def_slice[bit >> 6] |= mask;
                        write_slice[bit >> 6] |= mask;
                    }
                } else if (BodyClone.writtenLocal(stmt)) |dest| {
                    if (ml.local_bit.get(dest)) |bit| {
                        write_slice[bit >> 6] |= @as(u64, 1) << @intCast(bit & 63);
                    }
                }
                if (stmt == .jump) {
                    if (self.join_stmts.get(stmt.jump.target)) |join_stmt| {
                        const target_body = self.store.getCFStmtImmediate(join_stmt).join.body;
                        const succ_id = try ml.getOrCreateBlock(gpa, target_body);
                        try ml.tmp_edges.append(gpa, .{ .from = block_id, .to = succ_id });
                    }
                    break;
                }
                ml.tmp_succs.clearRetainingCapacity();
                var succ_ctx = SuccCtx{ .list = &ml.tmp_succs, .allocator = gpa };
                try BodyClone.forEachFlowSuccessor(self.store, stmt, &succ_ctx, SuccCtx.visit);
                if (ml.tmp_succs.items.len == 0) break;
                if (ml.tmp_succs.items.len == 1) {
                    const next = ml.tmp_succs.items[0];
                    if (next != body and
                        self.predCount(next) <= 1 and
                        !self.body_joins.contains(next) and
                        !self.shared_join_bodies.contains(next) and
                        !ml.block_of.contains(next))
                    {
                        cur = next;
                        continue;
                    }
                    const succ_id = try ml.getOrCreateBlock(gpa, next);
                    try ml.tmp_edges.append(gpa, .{ .from = block_id, .to = succ_id });
                    break;
                }
                for (ml.tmp_succs.items) |next| {
                    const succ_id = try ml.getOrCreateBlock(gpa, next);
                    try ml.tmp_edges.append(gpa, .{ .from = block_id, .to = succ_id });
                }
                break;
            }
        }

        const block_count = ml.block_leaders.items.len;
        try ml.pred_start.resize(gpa, block_count + 1);
        try ml.succ_count.resize(gpa, block_count);
        const pred_start = ml.pred_start.items;
        const succ_count = ml.succ_count.items;
        @memset(pred_start, 0);
        @memset(succ_count, 0);
        for (ml.tmp_edges.items) |edge| {
            pred_start[edge.to + 1] += 1;
            succ_count[edge.from] += 1;
        }
        for (1..block_count + 1) |i| pred_start[i] += pred_start[i - 1];
        try ml.preds.resize(gpa, ml.tmp_edges.items.len);
        const preds = ml.preds.items;
        for (ml.tmp_edges.items) |edge| {
            preds[pred_start[edge.to]] = edge.from;
            pred_start[edge.to] += 1;
        }
        var b: usize = block_count;
        while (b > 0) : (b -= 1) pred_start[b] = pred_start[b - 1];
        pred_start[0] = 0;

        // Identify simple-diamond merge heads whose every predecessor block is
        // either a common split block `D` or a single-predecessor arm block
        // whose sole predecessor is `D`. For any local not written on any arm
        // (and not read on any multi-successor arm, or already bound before
        // `D`'s branch), every incoming edge of the merge carries the exact
        // same `NodeId`.
        for (0..block_count) |bid_usize| {
            const bid: u32 = @intCast(bid_usize);
            const p_slice = preds[pred_start[bid]..pred_start[bid + 1]];
            if (p_slice.len < 2) continue;
            var cand_d: ?u32 = null;
            for (p_slice) |p| {
                const pp_begin = pred_start[p];
                const pp_end = pred_start[p + 1];
                if (pp_end - pp_begin == 1 and preds[pp_begin] != bid) {
                    cand_d = preds[pp_begin];
                    break;
                }
            }
            if (cand_d == null and p_slice[0] != bid) cand_d = p_slice[0];
            const d = cand_d orelse continue;
            if (d == bid) continue;
            var ok = true;
            var any_multi_succ_arm = false;
            for (p_slice) |p| {
                if (p == d) continue;
                const pp_begin = pred_start[p];
                const pp_end = pred_start[p + 1];
                if (pp_end - pp_begin != 1 or preds[pp_begin] != d) {
                    ok = false;
                    break;
                }
                if (succ_count[p] > 1) any_multi_succ_arm = true;
            }
            if (!ok) continue;
            const head_stmt = ml.block_leaders.items[bid];
            const slot: u32 = @intCast(ml.diamond_needs_branch_check.items.len);
            try ml.diamond_slot.put(head_stmt, slot);
            try ml.diamond_needs_branch_check.append(gpa, !any_multi_succ_arm);
            const base_w = ml.diamond_blocked.items.len;
            try ml.diamond_blocked.appendNTimes(gpa, 0, wc);
            const blocked = ml.diamond_blocked.items[base_w .. base_w + wc];
            for (p_slice) |p| {
                if (p == d) continue;
                const p_base = @as(usize, p) * wc;
                if (any_multi_succ_arm) {
                    for (0..wc) |w| blocked[w] |= ml.write_bits.items[p_base + w] | ml.use_bits.items[p_base + w];
                } else {
                    for (0..wc) |w| blocked[w] |= ml.write_bits.items[p_base + w];
                }
            }
        }

        const total_words = block_count * wc;
        try ml.live_in.resize(gpa, total_words);
        @memcpy(ml.live_in.items, ml.use_bits.items);

        try ml.in_queue.resize(gpa, block_count);
        @memset(ml.in_queue.items, false);
        ml.worklist.clearRetainingCapacity();

        // Seed blocks whose `use` set is non-empty in reverse block order.
        var seed: usize = block_count;
        while (seed > 0) {
            seed -= 1;
            const slice = ml.live_in.items[seed * wc .. (seed + 1) * wc];
            var nonzero = false;
            for (slice) |w| {
                if (w != 0) {
                    nonzero = true;
                    break;
                }
            }
            if (nonzero) {
                ml.in_queue.items[seed] = true;
                try ml.worklist.append(gpa, @intCast(seed));
            }
        }

        const live_in = ml.live_in.items;
        const def_bits = ml.def_bits.items;
        while (ml.worklist.pop()) |succ_id| {
            ml.in_queue.items[succ_id] = false;
            const s_base = @as(usize, succ_id) * wc;
            const p_begin = pred_start[succ_id];
            const p_end = pred_start[succ_id + 1];
            for (preds[p_begin..p_end]) |pred_id| {
                const p_base = @as(usize, pred_id) * wc;
                var changed = false;
                for (0..wc) |w| {
                    const add = live_in[s_base + w] & ~def_bits[p_base + w];
                    const old = live_in[p_base + w];
                    const next_word = old | add;
                    if (next_word != old) {
                        live_in[p_base + w] = next_word;
                        changed = true;
                    }
                }
                if (changed and !ml.in_queue.items[pred_id]) {
                    ml.in_queue.items[pred_id] = true;
                    try ml.worklist.append(gpa, pred_id);
                }
            }
        }

        if (builtin.mode == .debug) {
            const expected = try gpa.alloc(u64, total_words);
            defer gpa.free(expected);
            @memcpy(expected, ml.use_bits.items);
            for (ml.tmp_edges.items) |edge| {
                const p_base = @as(usize, edge.from) * wc;
                const s_base = @as(usize, edge.to) * wc;
                for (0..wc) |w| {
                    expected[p_base + w] |= live_in[s_base + w] & ~def_bits[p_base + w];
                }
            }
            for (0..total_words) |i| {
                if (expected[i] != live_in[i]) {
                    invariant("merge liveness fixpoint violated at word {d}", .{i});
                }
            }
            var bj_it = self.body_joins.iterator();
            while (bj_it.next()) |kv| {
                if (!ml.block_of.contains(kv.key_ptr.*)) {
                    invariant("merge liveness missing join body {d}", .{@backingInt(kv.key_ptr.*)});
                }
            }
            var pc_it = self.pred_counts.iterator();
            while (pc_it.next()) |kv| {
                if (kv.value_ptr.* > 1 and !ml.block_of.contains(kv.key_ptr.*)) {
                    invariant("merge liveness missing merge head {d}", .{@backingInt(kv.key_ptr.*)});
                }
            }
        }
    }

    /// Build `loop_scan` for a procedure whose join nesting is recorded.
    fn buildLoopScan(self: *Pass, body: CFStmtId) ResourceError!void {
        const scan = &self.loop_scan;
        const gpa = self.allocator;
        const successors = &scan.successors;
        scan.clear();
        _ = try scan.node(gpa, body);
        var cursor: u32 = 0;
        while (cursor < scan.stmts.items.len) : (cursor += 1) {
            const stmt = scan.stmts.items[cursor];
            successors.clearRetainingCapacity();
            switch (self.store.getCFStmtImmediate(stmt).*) {
                .jump => |j| {
                    const target_stmt = self.join_stmts.get(j.target) orelse continue;
                    const entry = try scan.jumps_to.getOrPut(j.target);
                    if (!entry.found_existing) entry.value_ptr.* = .empty;
                    try entry.value_ptr.append(gpa, cursor);
                    try successors.append(gpa, self.store.getCFStmtImmediate(target_stmt).join.body);
                },
                .join => |j| try successors.append(gpa, j.remainder),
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
                .arena_enter,
                .arena_exit,
                => try BodyClone.appendSuccessors(self.store, successors, stmt, gpa),
            }
            for (successors.items) |next| {
                try scan.edges.append(gpa, .{ .from = cursor, .to = try scan.node(gpa, next) });
            }
        }

        const count = scan.stmts.items.len;
        try scan.pred_start.resize(gpa, count + 1);
        const pred_start = scan.pred_start.items;
        @memset(pred_start, 0);
        for (scan.edges.items) |edge| pred_start[edge.to + 1] += 1;
        for (1..pred_start.len) |i| pred_start[i] += pred_start[i - 1];
        try scan.preds.resize(gpa, scan.edges.items.len);
        try scan.pending.resize(gpa, count);
        const fill = scan.pending.items;
        @memcpy(fill, pred_start[0..count]);
        for (scan.edges.items) |edge| {
            scan.preds.items[fill[edge.to]] = edge.from;
            fill[edge.to] += 1;
        }
        scan.pending.clearRetainingCapacity();
        try scan.mark.ensureLen(gpa, count);

        // Number the join-nesting tree in depth-first order: a join's body
        // encloses exactly the joins numbered within its interval.
        const children = &scan.join_children;
        const roots = &scan.join_roots;
        var joins = self.join_stmts.iterator();
        while (joins.next()) |entry| {
            const id = entry.key_ptr.*;
            if (self.join_parent.get(id)) |parent| {
                const kids = try children.getOrPut(parent);
                if (!kids.found_existing) kids.value_ptr.* = .empty;
                try kids.value_ptr.append(gpa, id);
            } else {
                try roots.append(gpa, id);
            }
        }
        const stack = &scan.join_stack;
        var clock: u32 = 0;
        for (roots.items) |root| {
            try scan.join_order.put(root, .{ .pre = clock, .post = clock });
            clock += 1;
            try stack.append(gpa, .{ .id = root, .next = 0 });
            while (stack.items.len != 0) {
                const top = &stack.items[stack.items.len - 1];
                const kids: []const JoinPointId = if (children.getPtr(top.id)) |list| list.items else &.{};
                if (top.next < kids.len) {
                    const child = kids[top.next];
                    top.next += 1;
                    try scan.join_order.put(child, .{ .pre = clock, .post = clock });
                    clock += 1;
                    try stack.append(gpa, .{ .id = child, .next = 0 });
                } else {
                    scan.join_order.getPtr(top.id).?.post = clock;
                    _ = stack.pop();
                }
            }
        }
    }

    /// Record the locals assigned on the cycle of loop `join_id`: statements
    /// reachable from its body from which a jump back to it is reachable.
    /// A local written only after the loop exits, even lexically inside the
    /// join's body, keeps its entry value for every iteration.
    ///
    /// The cycle is found backward from the jumps to the join that its body
    /// encloses. The body is entered only by jumps to the join, so the walk
    /// stops at the body's first statement and never passes the join
    /// statement itself; every statement it reaches lies within the body, and
    /// a statement within the body is reachable from the procedure exactly
    /// when it is reachable from the body.
    fn scanLoopAssigned(self: *Pass, join_id: JoinPointId, body: CFStmtId) ResourceError!void {
        const scan = &self.loop_scan;
        scan.mark.reset();
        scan.pending.clearRetainingCapacity();
        scan.cycle.clearRetainingCapacity();
        const header = self.join_stmts.get(join_id);
        const body_node = scan.index_of.get(body);
        if (scan.jumps_to.getPtr(join_id)) |jumps| {
            for (jumps.items) |jump| {
                const owner = self.enclosing_join.get(scan.stmts.items[jump]) orelse continue;
                if (owner != join_id and !scan.encloses(join_id, owner)) continue;
                if (scan.mark.testAndInsert(jump)) continue;
                try scan.pending.append(self.allocator, jump);
            }
        }
        while (scan.pending.pop()) |current| {
            try scan.cycle.append(self.allocator, current);
            if (body_node != null and current == body_node.?) continue;
            for (scan.preds.items[scan.pred_start.items[current]..scan.pred_start.items[current + 1]]) |pred| {
                if (scan.mark.contains(pred)) continue;
                if (header != null and scan.stmts.items[pred] == header.?) continue;
                scan.mark.insert(pred);
                try scan.pending.append(self.allocator, pred);
            }
        }
        var back: u32 = 0;
        for (scan.cycle.items) |node| {
            const stmt = self.store.getCFStmtImmediate(scan.stmts.items[node]);
            switch (stmt.*) {
                .jump => |j| if (j.target == join_id) {
                    back += 1;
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
                .join,
                .ret,
                .crash,
                .arena_enter,
                .arena_exit,
                => {},
            }
            const innermost = try self.cycle_of.getOrPut(scan.stmts.items[node]);
            if (!innermost.found_existing or scan.encloses(innermost.value_ptr.*, join_id)) innermost.value_ptr.* = join_id;
            if (BodyClone.definedTarget(stmt.*)) |local| {
                if (stmt.* == .set_local and self.copiesOnCycle(local, stmt.set_local.value)) continue;
                try self.join_assigned.put(local, @backingInt(join_id), {});
            }
        }
        try self.back_jumps.put(join_id, back);
    }

    /// Whether `value` holds what `local` held earlier in the pass through
    /// the loop being scanned: it is `local`, or reaches it through
    /// single-assignment `ref.local` aliases defined on the loop's cycle.
    /// Setting a local to such a value leaves it as it was, and a local
    /// whose every definition on the cycle is such a set holds its entry
    /// value on every pass: each alias reads it after the pass began, when
    /// by induction it still held that value.
    fn copiesOnCycle(self: *const Pass, local: LocalId, value: LocalId) bool {
        const scan = &self.loop_scan;
        var current = value;
        var steps: usize = 0;
        while (current != local) : (steps += 1) {
            if (steps == scan.stmts.items.len) return false;
            if (!self.isSingleAssign(current)) return false;
            const def = self.alias_defs.get(current) orelse return false;
            const def_node = scan.index_of.get(def) orelse return false;
            if (!scan.mark.contains(def_node)) return false;
            current = self.alias_of.get(current) orelse return false;
        }
        return true;
    }

    /// Jumps into a loop join from outside its cycle.
    fn entryJumpCount(self: *const Pass, join_id: JoinPointId) u32 {
        const back = self.back_jumps.get(join_id) orelse 0;
        const total = self.jumpCount(join_id);
        return if (total > back) total - back else 0;
    }

    /// Whether every entry edge of a loop join was captured this round, so
    /// the facts they all carry may seed its body now.
    fn entryEdgesComplete(self: *const Pass, join_id: JoinPointId, state: *const MergeState) bool {
        const entries = self.entryJumpCount(join_id);
        return entries > 0 and state.entry_captures >= entries;
    }

    /// Whether `local` is assigned on some path around loop `join_id`.
    fn joinAssigns(self: *const Pass, join_id: JoinPointId, local: LocalId) bool {
        return self.join_assigned.contains(local, @backingInt(join_id));
    }

    /// Stabilize the facts an entry edge carries into loop `join_id`,
    /// keeping the facts the loop persisted last round ahead of new ones
    /// when the cap bites.
    fn stabilizeLoopFacts(self: *Pass, stable: *LoopFacts, facts: []const Fact, join_id: JoinPointId) ResourceError!void {
        try self.stabilizeInto(stable, facts, .{ .loop = join_id }, self.loop_facts.getPtrConst(join_id));
    }

    const StabilizeScope = union(enum) {
        /// Terms stable anywhere on the path.
        path,
        /// Terms stable throughout this loop.
        loop: JoinPointId,
    };

    /// Stabilize a fact list into round-stable form, keeping facts whose
    /// endpoints all denote something stable. When more qualify than the
    /// cap holds, the facts `previous` persisted for the same head come
    /// first: a persisted set then changes only when a member stops
    /// holding or room opens, rather than with the order the walk happens
    /// to put the facts in, which a seed's position can shift from round
    /// to round without any fact changing.
    inline fn stabilizeTermCached(self: *Pass, root: NodeId, loop_join: ?JoinPointId) ResourceError!?StableTerm {
        if (self.term_cache.get(root)) |cached| return cached;
        return self.stabilizeTermCacheMiss(root, loop_join);
    }

    fn stabilizeTermCacheMiss(self: *Pass, root: NodeId, loop_join: ?JoinPointId) ResourceError!?StableTerm {
        const term = try self.stabilizeTermFor(root, loop_join);
        self.term_cache.set(root, term);
        return term;
    }

    fn stabilizeInto(self: *Pass, stable: *LoopFacts, facts: []const Fact, scope: StabilizeScope, previous: ?*const LoopFacts) ResourceError!void {
        stable.len = 0;
        self.stable_index.clearRetainingCapacity();
        self.term_cache.reset();
        if (self.nodes.items.len > self.term_cache.len()) {
            const cur = self.term_cache.len();
            try self.term_cache.ensureLen(self.allocator, @max(self.nodes.items.len, cur + cur / 2 + 16));
        }
        self.stable_candidates.clearRetainingCapacity();
        const loop_join: ?JoinPointId = switch (scope) {
            .path => null,
            .loop => |join_id| join_id,
        };
        for (facts) |fact| {
            const a = (try self.stabilizeTermCached(fact.a, loop_join)) orelse continue;
            const b = (try self.stabilizeTermCached(fact.b, loop_join)) orelse continue;
            if (a == .constant and b == .constant) continue;
            const candidate = StableFact{ .a = a, .b = b, .c = fact.c, .assumed = fact.assumed };
            const gop = try self.stable_index.getOrPut(stableFactKey(candidate));
            if (gop.found_existing) {
                self.stable_candidates.items[gop.value_ptr.*].assumed |= candidate.assumed;
                continue;
            }
            gop.value_ptr.* = @intCast(self.stable_candidates.items.len);
            try self.stable_candidates.append(self.allocator, candidate);
        }
        // Under the cap every candidate persists, implied or not; over it,
        // an implied candidate must not take a slot from one that implies
        // it.
        if (self.stable_candidates.items.len > loop_fact_cap) try self.dropImpliedCandidates();
        const candidates = self.stable_candidates.items;
        if (candidates.len <= loop_fact_cap or previous == null) {
            const take = @min(candidates.len, loop_fact_cap);
            @memcpy(stable.items[0..take], candidates[0..take]);
            stable.len = take;
            return;
        }
        // Over the cap: the previously persisted members first, in
        // candidate order, then the rest until the cap.
        self.previous_keys.clearRetainingCapacity();
        for (previous.?.items[0..previous.?.len]) |fact| try self.previous_keys.put(stableFactKey(fact), {});
        for (candidates) |candidate| {
            if (stable.len >= loop_fact_cap) break;
            if (!self.previous_keys.contains(stableFactKey(candidate))) continue;
            stable.items[stable.len] = candidate;
            stable.len += 1;
        }
        for (candidates) |candidate| {
            if (stable.len >= loop_fact_cap) break;
            if (self.previous_keys.contains(stableFactKey(candidate))) continue;
            stable.items[stable.len] = candidate;
            stable.len += 1;
        }
    }

    /// Drop every candidate another candidate implies: the same endpoints,
    /// a constant no larger, and no assumption the implied one lacks. The
    /// survivors keep their order.
    fn dropImpliedCandidates(self: *Pass) ResourceError!void {
        const candidates = self.stable_candidates.items;
        self.candidate_order.clearRetainingCapacity();
        try self.candidate_order.ensureTotalCapacity(self.allocator, candidates.len);
        for (0..candidates.len) |i| self.candidate_order.appendAssumeCapacity(@intCast(i));
        std.mem.sortUnstable(u32, self.candidate_order.items, candidates, candidateBefore);
        self.candidate_implied.clearRetainingCapacity();
        try self.candidate_implied.appendNTimes(self.allocator, false, candidates.len);
        var any_implied = false;
        var group_start: usize = 0;
        const order = self.candidate_order.items;
        while (group_start < order.len) {
            var group_end = group_start + 1;
            while (group_end < order.len and sameEndpoints(candidates[order[group_start]], candidates[order[group_end]])) group_end += 1;
            // Within a group the constants ascend, so only earlier members
            // can imply a later one.
            for (group_start + 1..group_end) |later| {
                const implied = candidates[order[later]];
                for (group_start..later) |earlier| {
                    if (self.candidate_implied.items[order[earlier]]) continue;
                    const by = candidates[order[earlier]];
                    if (by.assumed & ~implied.assumed == 0) {
                        self.candidate_implied.items[order[later]] = true;
                        any_implied = true;
                        break;
                    }
                }
            }
            group_start = group_end;
        }
        if (!any_implied) return;
        var kept: usize = 0;
        for (candidates, 0..) |candidate, i| {
            if (self.candidate_implied.items[i]) continue;
            candidates[kept] = candidate;
            kept += 1;
        }
        self.stable_candidates.items.len = kept;
    }

    fn sameEndpoints(a: StableFact, b: StableFact) bool {
        return std.meta.eql(a.a, b.a) and std.meta.eql(a.b, b.b);
    }

    /// Candidates ordered by endpoints, then by constant ascending.
    fn candidateBefore(candidates: []const StableFact, x: u32, y: u32) bool {
        const a = candidates[x];
        const b = candidates[y];
        switch (stableTermOrder(a.a, b.a)) {
            .lt => return true,
            .gt => return false,
            .eq => {},
        }
        switch (stableTermOrder(a.b, b.b)) {
            .lt => return true,
            .gt => return false,
            .eq => {},
        }
        return a.c < b.c;
    }

    fn stableTermOrder(a: StableTerm, b: StableTerm) std.math.Order {
        const tag_a = @backingInt(std.meta.activeTag(a));
        const tag_b = @backingInt(std.meta.activeTag(b));
        if (tag_a != tag_b) return std.math.order(tag_a, tag_b);
        return switch (a) {
            .value_of, .len_of => |local| std.math.order(@backingInt(local), @backingInt(switch (b) {
                .value_of, .len_of => |other| other,
                .constant => unreachable, // the tag check above makes b's tag equal a's
            })),
            .constant => |value| std.math.order(value, b.constant),
        };
    }

    /// Keep in `kept` only the facts `other` also holds, each with both
    /// sides' assumptions.
    fn intersectStableFacts(self: *Pass, kept: *LoopFacts, other: *const LoopFacts) ResourceError!void {
        self.stable_index.clearRetainingCapacity();
        for (other.items[0..other.len], 0..) |fact, i| {
            const gop = try self.stable_index.getOrPut(stableFactKey(fact));
            if (!gop.found_existing) gop.value_ptr.* = @intCast(i);
        }
        var keep: usize = 0;
        for (kept.items[0..kept.len]) |fact| {
            const match = self.stable_index.get(stableFactKey(fact)) orelse continue;
            kept.items[keep] = fact;
            kept.items[keep].assumed |= other.items[match].assumed;
            keep += 1;
        }
        kept.len = keep;
    }

    /// Intersect an existing stable fact set `kept` directly against `facts`
    /// when `facts.len <= loop_fact_cap` (which guarantees `stabilizeInto`
    /// would neither drop implied candidates nor truncate to `loop_fact_cap`).
    /// Probes only the `kept.len` keys already in `kept`, avoiding building
    /// `stable_candidates` or copying into scratch storage.
    fn intersectPathFacts(self: *Pass, kept: *LoopFacts, facts: []const Fact, scope: StabilizeScope) ResourceError!void {
        std.debug.assert(facts.len <= loop_fact_cap);
        if (kept.len == 0) return;

        var debug_before: [loop_fact_cap]StableFact = undefined;
        const debug_before_len = kept.len;
        if (builtin.mode == .debug) {
            @memcpy(debug_before[0..debug_before_len], kept.items[0..debug_before_len]);
        }

        self.stable_index.clearRetainingCapacity();
        for (kept.items[0..kept.len], 0..) |fact, i| {
            const gop = try self.stable_index.getOrPut(stableFactKey(fact));
            std.debug.assert(!gop.found_existing);
            gop.value_ptr.* = @intCast(i);
        }
        self.term_cache.reset();
        if (self.nodes.items.len > self.term_cache.len()) {
            const cur = self.term_cache.len();
            try self.term_cache.ensureLen(self.allocator, @max(self.nodes.items.len, cur + cur / 2 + 16));
        }
        var matched: [loop_fact_cap]bool = @splat(false);
        var matched_assumed: [loop_fact_cap]u64 = @splat(0);
        const loop_join: ?JoinPointId = switch (scope) {
            .path => null,
            .loop => |join_id| join_id,
        };
        for (facts) |fact| {
            const a = (try self.stabilizeTermCached(fact.a, loop_join)) orelse continue;
            const b = (try self.stabilizeTermCached(fact.b, loop_join)) orelse continue;
            if (a == .constant and b == .constant) continue;
            const slot = self.stable_index.get(.{ .a = a, .b = b, .c = fact.c }) orelse continue;
            matched[slot] = true;
            matched_assumed[slot] |= fact.assumed;
        }
        var keep: usize = 0;
        for (kept.items[0..kept.len], 0..) |fact, i| {
            if (!matched[i]) continue;
            kept.items[keep] = fact;
            kept.items[keep].assumed |= matched_assumed[i];
            keep += 1;
        }
        kept.len = keep;

        if (builtin.mode == .debug) {
            var expected: LoopFacts = .{};
            defer expected.deinit(self.allocator);
            try expected.ensureCapacity(self.allocator, debug_before_len);
            @memcpy(expected.items[0..debug_before_len], debug_before[0..debug_before_len]);
            expected.len = debug_before_len;
            const mine = &self.stable_scratch;
            try self.stabilizeInto(mine, facts, scope, null);
            try self.intersectStableFacts(&expected, mine);
            std.debug.assert(expected.len == kept.len);
            for (expected.items[0..expected.len], kept.items[0..kept.len]) |exp, act| {
                std.debug.assert(std.meta.eql(exp, act));
            }
        }
    }

    /// Capture the current path state into a merge head's meet: facts keep
    /// only what every captured edge established, and each path-bound local
    /// keeps a common root with a widened offset window.
    fn captureMergeEdge(self: *Pass, head: CFStmtId) ResourceError!void {
        if (self.shared_join_bodies.contains(head)) return;
        const head_join = self.body_joins.get(head);
        const loop_join: ?JoinPointId = if (head_join) |jid| (if (self.isLoopJoin(jid)) jid else null) else null;
        if (loop_join) |join_id| {
            if (!self.edgeEntersLoop(head)) try self.noteCarriedLengths(join_id);
        }
        const entry = try self.merge_states.getOrPut(head);
        if (!entry.found_existing) {
            if (self.free_merge_states.pop()) |recycled| {
                entry.value_ptr.* = recycled;
                entry.value_ptr.live = true;
            } else {
                entry.value_ptr.* = .{ .live = true, .captures = 0, .facts = .empty, .stable = .{}, .env = .empty, .entry_captures = 0, .entry_stable = .{} };
            }
        } else if (!entry.value_ptr.live) {
            if (entry.value_ptr.env.capacity == 0 and entry.value_ptr.facts.capacity == 0 and entry.value_ptr.stable.items.len == 0) {
                if (self.free_merge_states.pop()) |recycled| {
                    entry.value_ptr.* = recycled;
                }
            }
            entry.value_ptr.live = true;
            entry.value_ptr.captures = 0;
            entry.value_ptr.entry_captures = 0;
            entry.value_ptr.stable.len = 0;
            entry.value_ptr.entry_stable.len = 0;
        }
        const state = entry.value_ptr;

        // An edge arriving from outside a real loop is an entry edge; its
        // facts meet separately so loop-invariant relations survive the back
        // edge's inability to derive them before its region is seeded.
        const mine_stable = &self.stable_scratch;
        if (state.captures == 0) {
            try self.stabilizeFacts(mine_stable, self.facts.items, head);
            try state.stable.assign(self.allocator, mine_stable);
        } else if (state.stable.len > 0) {
            if (self.facts.items.len <= loop_fact_cap) {
                try self.intersectPathFacts(&state.stable, self.facts.items, .path);
            } else {
                try self.stabilizeFacts(mine_stable, self.facts.items, head);
                try self.intersectStableFacts(&state.stable, mine_stable);
            }
        }
        if (loop_join) |join_id| {
            if (self.edgeEntersLoop(head)) {
                if (state.entry_captures == 0) {
                    try self.stabilizeLoopFacts(&self.entry_scratch, self.facts.items, join_id);
                    try state.entry_stable.assign(self.allocator, &self.entry_scratch);
                } else if (state.entry_stable.len > 0) {
                    if (self.facts.items.len <= loop_fact_cap) {
                        try self.intersectPathFacts(&state.entry_stable, self.facts.items, .{ .loop = join_id });
                    } else {
                        try self.stabilizeLoopFacts(&self.entry_scratch, self.facts.items, join_id);
                        try self.intersectStableFacts(&state.entry_stable, &self.entry_scratch);
                    }
                }
                state.entry_captures += 1;
            }
        }

        if (state.captures == 0) {
            try state.facts.ensureTotalCapacityPrecise(self.allocator, self.facts.items.len);
            state.facts.appendSliceAssumeCapacity(self.facts.items);
            // Capture the merge's own join parameters first so large procedures
            // with >`merge_env_cap` locals in `path_env` never evict loop or
            // merge parameters (Z3 #139).
            if (self.body_joins.get(head)) |join_id| {
                if (self.join_stmts.get(join_id)) |join_stmt| {
                    const params = self.store.getLocalSpan(self.store.getCFStmtImmediate(join_stmt).join.params);
                    for (0..GuardedList.borrowLen(params)) |pi| {
                        if (state.env.items.len >= merge_env_cap) break;
                        const param = GuardedList.at(params, pi);
                        if (!self.isLiveAtMerge(head, param)) continue;
                        const binding = self.path_env.get(param) orelse continue;
                        if (!self.captureWorthy(param, binding.node)) continue;
                        if (findLocalMeet(state, param) != null) continue;
                        const node = self.nodes.items[binding.node];
                        const track_any = if (loop_join) |jid| self.isLoopParam(jid, param) else false;
                        const len_bounds = try self.localLenBounds(binding.node);
                        const local_lower = try self.valueLowerBounds(param, binding.node);
                        const local_bounds = try self.reachableBounds(binding.node, typeNaturalHi(self.localLayout(param)));
                        const len_slot = try self.poolBounds(len_bounds);
                        const bounds_any_slot = if (track_any) try self.poolBounds(local_bounds) else OptionalU32.none;
                        const lower_any_slot = if (track_any) try self.poolBounds(local_lower) else OptionalU32.none;
                        const len_any_slot = if (track_any) try self.poolBounds(len_bounds) else OptionalU32.none;
                        try state.env.append(self.allocator, .{
                            .local = param,
                            .root = node.root,
                            .off_lo = node.off_lo,
                            .off_hi = node.off_hi,
                            .valid = true,
                            .bounds = local_bounds,
                            .bounds_any = bounds_any_slot,
                            .lower = local_lower,
                            .lower_any = lower_any_slot,
                            .len_bounds = len_slot,
                            .len_bounds_any = len_any_slot,
                        });
                        try self.noteEdgeValue(&state.env.items[state.env.items.len - 1], binding.node, local_bounds, local_lower);
                    }
                }
            }
            const diamond_slot: ?u32 = if (loop_join == null and !self.incomplete_heads.contains(head))
                self.merge_liveness.diamond_slot.get(head)
            else
                null;
            var it = self.path_env.iterator();
            while (it.next()) |kv| {
                if (state.env.items.len >= merge_env_cap) break;
                const local = kv.key_ptr.*;
                if (!self.isLiveAtMerge(head, local)) continue;
                if (!self.captureWorthy(local, kv.value_ptr.node)) continue;
                const node = self.nodes.items[kv.value_ptr.node];
                if (findLocalMeet(state, local) == null) {
                    if (diamond_slot) |d_slot| {
                        if (self.isDiamondUnchanged(d_slot, local, kv.value_ptr.node)) {
                            try state.env.append(self.allocator, .{
                                .local = local,
                                .root = node.root,
                                .off_lo = node.off_lo,
                                .off_hi = node.off_hi,
                                .valid = true,
                                .unchanged = true,
                                .bounds = .{},
                                .lower = .{},
                            });
                            var field_idx: u32 = 0;
                            while (field_idx < max_struct_meet_fields) : (field_idx += 1) {
                                const field = self.field_values.get(node.root, field_idx) orelse continue;
                                if (!field.int) continue;
                                const field_node = field.node;
                                if (!self.captureWorthy(null, field_node)) continue;
                                if (state.env.items.len >= merge_env_cap) break;
                                const fnode = self.nodes.items[field_node];
                                try state.env.append(self.allocator, .{
                                    .local = local,
                                    .field = field_idx,
                                    .root = fnode.root,
                                    .off_lo = fnode.off_lo,
                                    .off_hi = fnode.off_hi,
                                    .valid = true,
                                    .unchanged = true,
                                    .bounds = .{},
                                    .lower = .{},
                                });
                            }
                            continue;
                        }
                    }
                    const track_any = if (loop_join) |jid| self.isLoopParam(jid, local) else false;
                    const len_bounds = try self.localLenBounds(kv.value_ptr.node);
                    const local_lower = try self.valueLowerBounds(local, kv.value_ptr.node);
                    const local_bounds = try self.reachableBounds(kv.value_ptr.node, typeNaturalHi(self.localLayout(local)));
                    const len_slot = try self.poolBounds(len_bounds);
                    const bounds_any_slot = if (track_any) try self.poolBounds(local_bounds) else OptionalU32.none;
                    const lower_any_slot = if (track_any) try self.poolBounds(local_lower) else OptionalU32.none;
                    const len_any_slot = if (track_any) try self.poolBounds(len_bounds) else OptionalU32.none;
                    try state.env.append(self.allocator, .{
                        .local = local,
                        .root = node.root,
                        .off_lo = node.off_lo,
                        .off_hi = node.off_hi,
                        .valid = true,
                        .bounds = local_bounds,
                        .bounds_any = bounds_any_slot,
                        .lower = local_lower,
                        .lower_any = lower_any_slot,
                        .len_bounds = len_slot,
                        .len_bounds_any = len_any_slot,
                    });
                    try self.noteEdgeValue(&state.env.items[state.env.items.len - 1], kv.value_ptr.node, local_bounds, local_lower);
                }
                // A struct's integer fields meet like locals of their own, so
                // a loop exit that carries its state out through one record
                // keeps each carried value's bounds.
                var field_idx: u32 = 0;
                while (field_idx < max_struct_meet_fields) : (field_idx += 1) {
                    const field = self.field_values.get(node.root, field_idx) orelse continue;
                    if (!field.int) continue;
                    const field_node = field.node;
                    // A field with nothing known about it would only take
                    // an environment slot from a value with bounds.
                    if (!self.captureWorthy(null, field_node)) continue;
                    if (state.env.items.len >= merge_env_cap) break;
                    const fnode = self.nodes.items[field_node];
                    const lower = try self.valueLowerBoundsNode(field_node);
                    try state.env.append(self.allocator, .{
                        .local = local,
                        .field = field_idx,
                        .root = fnode.root,
                        .off_lo = fnode.off_lo,
                        .off_hi = fnode.off_hi,
                        .valid = true,
                        .bounds = try self.reachableBounds(field_node, std.math.maxInt(u64)),
                        .lower = lower,
                    });
                }
            }
        } else {
            // Intersect facts: keep only entries this edge also carries.
            var keep: usize = 0;
            for (state.facts.items) |fact| {
                var present = false;
                var same_origin = false;
                // The earliest matching path fact decides the origin.
                var cursor: OptionalU32 = if (fact.a < self.fwd_heads.items.len) self.fwd_heads.items[fact.a] else .none;
                while (cursor.get()) |index| {
                    const mine = self.facts.items[index];
                    cursor = self.fact_links.items[index].fwd_prev;
                    if (mine.b == fact.b and mine.c == fact.c) {
                        present = true;
                        same_origin = std.meta.eql(mine.origin, fact.origin);
                    }
                }
                if (present) {
                    state.facts.items[keep] = fact;
                    if (!same_origin) state.facts.items[keep].origin = .meet;
                    keep += 1;
                }
            }
            state.facts.shrinkRetainingCapacity(keep);

            // On the final edge of a merge that has not walked incomplete and
            // is not a loop header, `seedEnvFromMeet` takes the `meet.valid`
            // fast path directly and never reads `bounds`, `lower`,
            // `len_bounds`, or non-constant edge bounds, nor does any
            // persistence pass run on the merge.
            const final_complete_edge = loop_join == null and !self.incomplete_heads.contains(head) and state.captures + 1 == self.mergeExpected(head);
            for (state.env.items) |*meet| {
                if (meet.unchanged) {
                    if (builtin.mode == .debug) {
                        const b = self.path_env.get(meet.local) orelse invariant("diamond unchanged local {d} missing on merge head {d}", .{ @backingInt(meet.local), @backingInt(head) });
                        const nid: NodeId = if (meet.field) |field_idx|
                            (self.field_values.get(self.rootOf(b.node), field_idx) orelse invariant("diamond unchanged field {d} missing on merge head {d}", .{ field_idx, @backingInt(head) })).node
                        else
                            b.node;
                        const n = self.nodes.items[nid];
                        if (n.root != meet.root or n.off_lo != meet.off_lo or n.off_hi != meet.off_hi) {
                            invariant("diamond unchanged local {d} changed across merge head {d}", .{ @backingInt(meet.local), @backingInt(head) });
                        }
                    }
                    continue;
                }
                const track_any = meet.field == null and loop_join != null and self.isLoopParam(loop_join.?, meet.local);
                const has_len_bounds = self.pooledBoundsLen(meet.len_bounds) > 0;
                const has_nonconst_bounds = self.pooledBoundsLen(meet.nonconst_bounds) > 0;
                const has_nonconst_lower = self.pooledBoundsLen(meet.nonconst_lower) > 0;
                if (!meet.valid and meet.bounds.len == 0 and meet.lower.len == 0 and !track_any and !has_len_bounds and
                    (meet.const_unusable or (meet.nonconst_edges and !has_nonconst_bounds and !has_nonconst_lower))) continue;
                const binding = self.path_env.get(meet.local);
                const node_id: ?NodeId = if (binding) |b|
                    (if (meet.field) |field_idx| if (self.field_values.get(self.rootOf(b.node), field_idx)) |field| field.node else null else b.node)
                else
                    null;
                if (node_id) |nid| {
                    // A loop parameter arriving at its own join as the very
                    // value that join's body was seeded with is unchanged
                    // around the loop: the entry edges' meet already
                    // describes it. Any other merge meets every edge, since
                    // its other edges may carry narrower values.
                    if (meet.field == null) {
                        if (head_join) |join_id| {
                            if (self.seeded_param_roots.get(join_id, @backingInt(meet.local))) |seed_node| {
                                const seeded = self.nodes.items[seed_node];
                                const arriving = self.nodes.items[nid];
                                if (seeded.root == arriving.root and seeded.off_lo == arriving.off_lo and seeded.off_hi == arriving.off_hi) continue;
                            }
                        }
                    }
                    const node = self.nodes.items[nid];
                    if (meet.valid) {
                        if (node.root == meet.root) {
                            meet.off_lo = @min(meet.off_lo, node.off_lo);
                            meet.off_hi = @max(meet.off_hi, node.off_hi);
                            if (final_complete_edge) continue;
                        } else {
                            meet.valid = false;
                        }
                    }
                    const local_layout = self.localLayout(meet.local);
                    const is_tracked_int = meet.field == null and trackedIntMax(local_layout) != null;
                    const note_nonconst = meet.field == null and !meet.const_unusable and is_tracked_int and self.constValueOf(nid) == null;
                    // Keep only the upper bounds this edge can also prove,
                    // widened to cover both edges.
                    const need_upper = meet.bounds.len > 0 or (note_nonconst and (!meet.nonconst_edges or has_nonconst_bounds));
                    const natural_hi = if (meet.field == null) typeNaturalHi(local_layout) else std.math.maxInt(u64);
                    const mine: MeetBounds = if (need_upper) try self.reachableBounds(nid, natural_hi) else .{};
                    if (meet.bounds.len > 0) {
                        var kept: MeetBounds = .{};
                        for (meet.bounds.slice()) |bound| {
                            for (mine.slice()) |candidate| {
                                if (candidate.root == bound.root) {
                                    kept.append(.{ .root = bound.root, .c = @max(bound.c, candidate.c), .assumed = bound.assumed | candidate.assumed });
                                    break;
                                }
                            }
                        }
                        meet.bounds = kept;
                    }
                    if (track_any and is_tracked_int and mine.len > 0) {
                        var merged_bounds_any: MeetBounds = if (meet.bounds_any.get()) |idx| self.meet_bounds_pool.items[idx] else .{};
                        for (mine.slice()) |candidate| {
                            var merged = false;
                            for (merged_bounds_any.items[0..merged_bounds_any.len]) |*have| {
                                if (have.root == candidate.root) {
                                    have.c = @min(have.c, candidate.c);
                                    have.assumed |= candidate.assumed;
                                    merged = true;
                                    break;
                                }
                            }
                            if (!merged) merged_bounds_any.append(candidate);
                        }
                        try self.setPooledBounds(&meet.bounds_any, merged_bounds_any);
                    }
                    const need_lower = meet.lower.len > 0 or (track_any and is_tracked_int) or (note_nonconst and (!meet.nonconst_edges or has_nonconst_lower));
                    const mine_lower: MeetBounds = if (need_lower)
                        (if (meet.field != null) try self.valueLowerBoundsNode(nid) else try self.valueLowerBounds(meet.local, nid))
                    else
                        .{};
                    if (meet.lower.len > 0) {
                        var kept_lower: MeetBounds = .{};
                        for (meet.lower.slice()) |bound| {
                            for (mine_lower.slice()) |candidate| {
                                if (candidate.root == bound.root) {
                                    kept_lower.append(.{ .root = bound.root, .c = @max(bound.c, candidate.c), .assumed = bound.assumed | candidate.assumed });
                                    break;
                                }
                            }
                        }
                        meet.lower = kept_lower;
                    }
                    if (meet.field == null) try self.noteEdgeValue(meet, nid, mine, mine_lower);
                    if (track_any and is_tracked_int and mine_lower.len > 0) {
                        var merged_any: MeetBounds = if (meet.lower_any.get()) |idx| self.meet_bounds_pool.items[idx] else .{};
                        for (mine_lower.slice()) |candidate| {
                            var merged = false;
                            for (merged_any.items[0..merged_any.len]) |*have| {
                                if (have.root == candidate.root) {
                                    have.c = @min(have.c, candidate.c);
                                    have.assumed |= candidate.assumed;
                                    merged = true;
                                    break;
                                }
                            }
                            if (!merged) merged_any.append(candidate);
                        }
                        try self.setPooledBounds(&meet.lower_any, merged_any);
                    }
                    // Same meet for length lower bounds: keep what this edge
                    // also proves, weakened (larger c) to cover both edges.
                    const need_len = has_len_bounds or (track_any and !is_tracked_int);
                    if (need_len) {
                        const mine_len = try self.localLenBounds(nid);
                        if (has_len_bounds) {
                            var kept_len: MeetBounds = .{};
                            for (self.pooledBoundsSlice(meet.len_bounds)) |bound| {
                                for (mine_len.slice()) |candidate| {
                                    if (candidate.root == bound.root) {
                                        kept_len.append(.{ .root = bound.root, .c = @max(bound.c, candidate.c), .assumed = bound.assumed | candidate.assumed });
                                        break;
                                    }
                                }
                            }
                            try self.setPooledBounds(&meet.len_bounds, kept_len);
                        }
                        if (track_any and !is_tracked_int and mine_len.len > 0) {
                            // The any-edge union keeps the smallest c seen for a
                            // root on any edge: the tightest bound any single edge
                            // proves.
                            var merged_len_any: MeetBounds = if (meet.len_bounds_any.get()) |idx| self.meet_bounds_pool.items[idx] else .{};
                            for (mine_len.slice()) |candidate| {
                                var merged = false;
                                for (merged_len_any.items[0..merged_len_any.len]) |*have| {
                                    if (have.root == candidate.root) {
                                        have.c = @min(have.c, candidate.c);
                                        have.assumed |= candidate.assumed;
                                        merged = true;
                                        break;
                                    }
                                }
                                if (!merged) merged_len_any.append(candidate);
                            }
                            try self.setPooledBounds(&meet.len_bounds_any, merged_len_any);
                        }
                    }
                } else {
                    meet.valid = false;
                    meet.bounds = .{};
                    meet.lower = .{};
                    meet.len_bounds = .none;
                    meet.const_unusable = true;
                }
            }
        }
        state.captures += 1;
    }

    /// Fold one captured edge's value of a scalar local into the meet's
    /// constant-edge bookkeeping: a constant joins the edge constants, any
    /// other value meets `nonconst_bounds` and `nonconst_lower`.
    fn noteEdgeValue(self: *Pass, meet: *EnvMeet, node_id: NodeId, bounds: MeetBounds, lower: MeetBounds) ResourceError!void {
        if (meet.const_unusable or meet.field != null) return;
        if (trackedIntMax(self.localLayout(meet.local)) == null) {
            meet.const_unusable = true;
            return;
        }
        if (self.constValueOf(node_id)) |value| {
            meet.noteConstant(value);
            return;
        }
        if (!meet.nonconst_edges) {
            meet.nonconst_edges = true;
            meet.nonconst_bounds = try self.poolBounds(bounds);
            meet.nonconst_lower = try self.poolBounds(lower);
            return;
        }
        if (meet.nonconst_bounds.get()) |idx| {
            try self.setPooledBounds(&meet.nonconst_bounds, meetKept(self.meet_bounds_pool.items[idx], bounds));
        }
        if (meet.nonconst_lower.get()) |idx| {
            try self.setPooledBounds(&meet.nonconst_lower, meetKept(self.meet_bounds_pool.items[idx], lower));
        }
    }

    /// The bounds of `have` whose root `mine` also bounds, weakened to cover
    /// both.
    fn meetKept(have: MeetBounds, mine: MeetBounds) MeetBounds {
        var kept: MeetBounds = .{};
        for (have.slice()) |bound| {
            for (mine.slice()) |candidate| {
                if (candidate.root == bound.root) {
                    kept.append(.{ .root = bound.root, .c = @max(bound.c, candidate.c), .assumed = bound.assumed | candidate.assumed });
                    break;
                }
            }
        }
        return kept;
    }

    /// Add a bound every edge proves to a meet's list, keeping the tighter
    /// of two against one root.
    fn addMetBound(list: *MeetBounds, bound: MeetBound) void {
        for (list.items[0..list.len]) |*have| {
            if (have.root == bound.root) {
                if (bound.c < have.c) have.* = bound;
                return;
            }
        }
        list.append(bound);
    }

    /// Complete a meet whose edges mixed constants with other values. A
    /// bound the non-constant edges proved holds on a constant edge too when
    /// the bound root's own range guarantees it for that constant: `value <=
    /// root + c` needs `root.lo + c >= value`, and `root <= value + c` needs
    /// `root.hi <= value + c`. Those bounds join the meet's own lists. The
    /// upper bounds only a zero edge fails are returned: they hold whenever
    /// the merged value is not zero.
    fn completeConstantEdges(self: *const Pass, meet: *EnvMeet) MeetBounds {
        var nonzero: MeetBounds = .{};
        if (meet.const_unusable or !meet.nonconst_edges or meet.const_len == 0) return nonzero;
        const constants = meet.const_values[0..meet.const_len];
        for (self.pooledBoundsSlice(meet.nonconst_bounds)) |bound| {
            const root = self.nodes.items[bound.root];
            var holds = true;
            var fails_only_at_zero = true;
            for (constants) |value| {
                if (root.lo + bound.c >= value) continue;
                holds = false;
                if (value != 0) fails_only_at_zero = false;
            }
            if (holds) {
                addMetBound(&meet.bounds, bound);
            } else if (fails_only_at_zero) {
                nonzero.append(bound);
            }
        }
        for (self.pooledBoundsSlice(meet.nonconst_lower)) |bound| {
            const root = self.nodes.items[bound.root];
            var holds = true;
            for (constants) |value| {
                if (root.hi <= value + bound.c) continue;
                holds = false;
            }
            if (holds) addMetBound(&meet.lower, bound);
        }
        return nonzero;
    }

    /// Assert a branch edge's ordering. `value(a) <= value(b) + c` puts `b`
    /// at or above `a.lo - c`; when that is at least one and `b` is a merged
    /// value with bounds that hold whenever it is not zero, those bounds hold
    /// along this edge as well.
    fn addEdgeOrdering(self: *Pass, fact: Fact) ResourceError!void {
        try self.addFact(fact);
        const bounds = self.nonzero_bounds.get(fact.b) orelse return;
        if (self.nodes.items[fact.a].lo - fact.c < 1) return;
        for (bounds.slice()) |bound| {
            try self.addFact(.{ .a = fact.b, .b = bound.root, .c = bound.c, .origin = fact.origin, .assumed = fact.assumed | bound.assumed });
        }
    }

    /// Expected incoming edge count of a merge head: jumps for a join body,
    /// counted predecessors otherwise.
    fn mergeExpected(self: *const Pass, head: CFStmtId) u32 {
        if (self.body_joins.get(head)) |id| return self.jumpCount(id);
        return self.predCount(head);
    }

    fn mergeIncomplete(self: *const Pass, head: CFStmtId) bool {
        if (self.shared_join_bodies.contains(head)) return false;
        const expected = self.mergeExpected(head);
        if (expected <= 1) return false;
        const state = self.merge_states.getPtrConst(head) orelse return true;
        if (!state.live) return true;
        if (self.body_joins.get(head)) |join_id| {
            // A loop body can never see its back edges before it walks; it
            // waits only for its entry edges, whose common facts seed it.
            if (state.captures < expected) return !self.entryEdgesComplete(join_id, state);
        }
        return state.captures < expected;
    }

    /// Seed a merge-head region from its meet when every incoming edge was
    /// captured this round. Facts hold because they were present on all
    /// edges; met locals bind to their windows.
    fn seedFromMerge(self: *Pass, head: CFStmtId) ResourceError!void {
        if (self.shared_join_bodies.contains(head)) return;
        // A loop body walks before its back edge can be captured, so its
        // in-round meet never completes; bounds persisted by an earlier
        // round stand in for it.
        if (self.body_joins.get(head)) |join_id| {
            const state = self.liveMergeState(head);
            const captures = if (state) |st| st.captures else 0;
            // Values bind before facts materialize against them, so a fact
            // about a local's length or value lands on the node the region
            // will read, not on a throwaway.
            if (captures != self.jumpCount(join_id)) {
                try self.incomplete_heads.put(head, {});
                try self.seedMergeEnv(head);
                if (self.join_stmts.get(join_id)) |join_stmt| {
                    const join = self.store.getCFStmtImmediate(join_stmt).join;
                    const params = self.store.getLocalSpan(join.params);
                    for (0..GuardedList.borrowLen(params)) |i| {
                        const param = GuardedList.at(params, i);
                        try self.seedLoopParam(join_id, param);
                        if (self.lookup(param) == null) try self.bindFresh(param);
                        if (self.lookup(param)) |b| {
                            try self.seeded_param_roots.put(join_id, @backingInt(param), b.node);
                            try self.seeded_param_root_set.put(self.rootOf(b.node), {});
                        }
                    }
                }
                try self.seedMergeFacts(head);
                try self.seedLoopFacts(join_id);
                // Facts every entry edge captured this round carries about
                // values the loop never assigns hold throughout the body.
                if (state) |st| {
                    if (self.entryEdgesComplete(join_id, st)) {
                        try self.seedEnvFromMeet(st, join_id);
                        try self.seedStableFacts(&st.entry_stable);
                        // A parameter the loop never assigns was just bound
                        // to its entry value.
                        if (self.join_stmts.get(join_id)) |join_stmt| {
                            const params = self.store.getLocalSpan(self.store.getCFStmtImmediate(join_stmt).join.params);
                            for (0..GuardedList.borrowLen(params)) |i| {
                                const param = GuardedList.at(params, i);
                                if (self.joinAssigns(join_id, param)) continue;
                                const binding = self.lookup(param) orelse continue;
                                try self.seeded_param_roots.put(join_id, @backingInt(param), binding.node);
                                try self.seeded_param_root_set.put(self.rootOf(binding.node), {});
                            }
                        }
                    }
                }
                return;
            }
        }
        const state = self.liveMergeState(head) orelse {
            try self.incomplete_heads.put(head, {});
            try self.seedMergeEnv(head);
            try self.seedMergeFacts(head);
            return;
        };
        const expected = self.mergeExpected(head);
        if (state.captures != expected or expected == 0) {
            try self.incomplete_heads.put(head, {});
            try self.seedMergeEnv(head);
            try self.seedMergeFacts(head);
            return;
        }

        // The raw meet carries node ids, which only mean something for edges
        // captured in the head's own region; the stable meet is what edges
        // from other regions agree on. Values bind first so the stable facts
        // materialize against the nodes the region reads.
        for (state.facts.items) |fact| try self.addFact(fact);
        try self.seedEnvFromMeet(state, null);
        try self.seedStableFacts(&state.stable);
        const is_loop_head = if (self.body_joins.get(head)) |jid| self.isLoopJoin(jid) else false;
        if (!is_loop_head and !self.incomplete_heads.contains(head)) try self.recycleMergeState(head);
    }

    /// The node a met integer entry denotes in the region about to walk: the
    /// shared root when every edge bound the same one, otherwise a fresh
    /// value carrying the upper and lower bounds every edge proved; null
    /// when the meet says nothing a fresh unknown would not.
    fn metScalarNode(self: *Pass, meet: *const EnvMeet) ResourceError!?NodeId {
        if (meet.valid) {
            return try self.addNode(.{
                .root = meet.root,
                .off_lo = meet.off_lo,
                .off_hi = meet.off_hi,
                .lo = 0,
                .hi = 0,
            });
        }
        if (meet.bounds.len == 0 and meet.lower.len == 0) return null;
        // Only a bound resting on no assumption folds into the value's own
        // range; a range carries no dependency mask, so an assumed bound
        // stays a fact that keeps naming what it rests on.
        var hi = trackedIntMax(self.localLayout(meet.local)) orelse std.math.maxInt(u64);
        for (meet.bounds.slice()) |bound| {
            const root = self.nodes.items[bound.root];
            if (root.lo == root.hi and bound.assumed == 0) hi = @min(hi, root.lo + bound.c);
        }
        var lo: i128 = 0;
        for (meet.lower.slice()) |bound| {
            const root = self.nodes.items[bound.root];
            if (root.lo == root.hi and bound.assumed == 0) lo = @max(lo, root.lo - bound.c);
        }
        if (lo > hi) lo = hi;
        const node = try self.freshRoot(lo, hi);
        for (meet.bounds.slice()) |bound| {
            const root = self.nodes.items[bound.root];
            if (root.lo == root.hi and bound.assumed == 0) continue;
            try self.addFact(.{ .a = node, .b = bound.root, .c = bound.c, .origin = .meet, .assumed = bound.assumed });
        }
        for (meet.lower.slice()) |bound| {
            const root = self.nodes.items[bound.root];
            if (root.lo == root.hi and bound.assumed == 0) continue;
            try self.addFact(.{ .a = bound.root, .b = node, .c = bound.c, .origin = .meet, .assumed = bound.assumed });
        }
        return node;
    }

    /// Bind the merged values of a completed meet in the region about to
    /// walk: a local every edge bound to one root keeps that root; a list
    /// whose edges agree on length lower bounds gets a fresh value whose
    /// length term carries them; a local whose edges agree on upper bounds
    /// gets a fresh value carrying those. With `loop_join`, only locals no
    /// path around that loop assigns are bound: the meet is over the loop's
    /// entry edges, so it describes their values throughout the loop.
    fn seedEnvFromMeet(self: *Pass, state: *const MergeState, loop_join: ?JoinPointId) ResourceError!void {
        // This round's env meet captures only path_env, hence only locals
        // with multiple definitions this round. Its bindings are path-scoped.
        for (state.env.items) |*meet| {
            if (loop_join) |join_id| {
                if (self.joinAssigns(join_id, meet.local)) continue;
            }
            if (meet.field) |field_idx| {
                // The struct's own entry precedes its fields, so the parent
                // is bound (or freshly made) by the time a field seeds.
                const node = (try self.metScalarNode(meet)) orelse continue;
                const parent = try self.valueOf(meet.local);
                try self.putFieldValue(self.rootOf(parent), field_idx, node, true);
                try self.struct_roots.put(self.rootOf(parent), {});
                continue;
            }
            if (meet.valid) {
                const node = try self.addNode(.{
                    .root = meet.root,
                    .off_lo = meet.off_lo,
                    .off_hi = meet.off_hi,
                    .lo = 0,
                    .hi = 0,
                });
                try self.bind(meet.local, .{ .node = node });
                continue;
            }
            const len_slice = self.pooledBoundsSlice(meet.len_bounds);
            if (len_slice.len > 0) {
                // A list bound to different values per edge whose length
                // lower bounds all edges prove: a fresh value with a fresh
                // length term carrying them preserves the lengths.
                const list_node = try self.unknownFor(self.localLayout(meet.local));
                const len_term = try self.freshRoot(0, std.math.maxInt(i64));
                for (len_slice) |bound| {
                    try self.addFact(.{ .a = bound.root, .b = len_term, .c = bound.c, .origin = .meet, .assumed = bound.assumed });
                }
                try self.len_terms.put(list_node, len_term);
                try self.putPathLenRoot(len_term, meet.local);
                try self.bind(meet.local, .{ .node = list_node });
                continue;
            }
            // The edges bind different values, but each proves the same
            // bounds; a fresh value carrying those bounds preserves them.
            if (meet.const_unusable or !meet.nonconst_edges or meet.const_len == 0) {
                const node = (try self.metScalarNode(meet)) orelse continue;
                try self.bind(meet.local, .{ .node = node });
            } else {
                var met = meet.*;
                const nonzero = self.completeConstantEdges(&met);
                const node = (try self.metScalarNode(&met)) orelse
                    (if (nonzero.len > 0) try self.unknownFor(self.localLayout(met.local)) else continue);
                try self.bind(met.local, .{ .node = node });
                if (nonzero.len > 0) try self.nonzero_bounds.put(self.rootOf(node), nonzero);
            }
        }
    }

    /// Round-stable form of a bound root: a list-length term of a stable
    /// local, or a constant.
    fn stableBase(self: *const Pass, root: NodeId) ?StableBound {
        if (self.getLenRoot(root)) |list_local| {
            return .{ .base = .{ .len_of = list_local }, .c = 0 };
        }
        if (self.getValueRoot(root)) |scalar_local| {
            return .{ .base = .{ .value_of = scalar_local }, .c = 0 };
        }
        const node = self.nodes.items[root];
        if (node.lo == node.hi) return .{ .base = .constant, .c = node.lo };
        return null;
    }

    /// Round-stable form of one captured length lower bound, or null when
    /// its root denotes nothing stable. The result means
    /// `stable_value(base) <= len + c`, where a constant base denotes zero
    /// (its value folded into `c`).
    fn lenStable(self: *const Pass, bound: MeetBound) ?struct { base: StableBase, c: i128 } {
        if (self.getLenRoot(bound.root)) |list_local| {
            return .{ .base = .{ .len_of = list_local }, .c = bound.c };
        }
        if (self.getValueRoot(bound.root)) |scalar_local| {
            return .{ .base = .{ .value_of = scalar_local }, .c = bound.c };
        }
        const node = self.nodes.items[bound.root];
        if (node.lo == node.hi) return .{ .base = .constant, .c = bound.c - node.lo };
        return null;
    }

    // Persisted state lattice
    //
    // Everything a round persists for later rounds (merge environments,
    // merge facts, loop entry facts, loop parameter bounds) is a list of
    // bounds or facts, each identified by what it bounds: a bound by its
    // base, a fact by its endpoints. A round joins what it derived into
    // each list it persists, and every item only ever weakens:
    //
    // - an item this round derived again keeps the larger of its stored
    //   and derived slack;
    // - an item this round did not derive is dropped (`dropped_slack`)
    //   and stays in its list, so it is never admitted again;
    // - an item no round has derived before is admitted while its list
    //   has room.
    //
    // Every persisted item is therefore implied by what the latest round
    // that persisted its list derived, so seeding it is exactly as sound as
    // that round's own derivation. Only admissions add to what the next
    // round is seeded with, so only an admission asks for another round;
    // weakening cannot let a later round prove anything this one could not.
    // Each list admits a base or a pair of endpoints at most once and has a
    // fixed capacity, so the admissions, and with them the rounds, are
    // bounded by the procedure.

    /// A persisted bound or fact with this slack has been dropped: it stays
    /// in its list so it is never admitted again, and every consumer skips
    /// it.
    const dropped_slack: i128 = 1 << 62;

    /// Join one round's bounds on a value (`this_round`, in round-stable form)
    /// into the bounds persisted for it in `stored[0..stored_len.*]`, whose
    /// storage is the list's capacity. Returns whether a base was admitted.
    fn weakenBounds(stored: []StableBound, stored_len: *usize, this_round: []const StableBound) bool {
        for (stored[0..stored_len.*]) |*bound| {
            bound.c = if (tightestFor(this_round, bound.base)) |c| @max(bound.c, c) else dropped_slack;
        }
        var admitted = false;
        for (this_round) |bound| {
            if (stored_len.* == stored.len) break;
            if (tightestFor(stored[0..stored_len.*], bound.base) != null) continue;
            const c = tightestFor(this_round, bound.base).?;
            if (c >= dropped_slack) continue;
            stored[stored_len.*] = .{ .base = bound.base, .c = c };
            stored_len.* += 1;
            admitted = true;
        }
        return admitted;
    }

    /// The smallest slack `bounds` holds for `base`, or null when it holds
    /// none.
    fn tightestFor(bounds: []const StableBound, base: StableBase) ?i128 {
        var best: ?i128 = null;
        for (bounds) |bound| {
            if (!sameLenBase(bound.base, base)) continue;
            best = if (best) |c| @min(c, bound.c) else bound.c;
        }
        return best;
    }

    /// Join one round's facts into a persisted fact list, as `weakenBounds`
    /// does for bounds, identifying a fact by its endpoints. Returns whether
    /// a pair of endpoints was admitted.
    fn weakenFacts(self: *Pass, stored: *LoopFacts, this_round: []const StableFact) ResourceError!bool {
        self.fact_slack.clearRetainingCapacity();
        for (this_round) |fact| {
            // Facts persist only from rounds that seeded no assumption.
            if (builtin.mode == .debug and fact.assumed != 0) {
                invariant("range_prove persisted a fact resting on an unverified assumption", .{});
            }
            const gop = try self.fact_slack.getOrPut(.{ .a = fact.a, .b = fact.b });
            if (!gop.found_existing or fact.c < gop.value_ptr.*) gop.value_ptr.* = fact.c;
        }
        for (stored.items[0..stored.len]) |*fact| {
            fact.c = if (self.fact_slack.fetchRemove(.{ .a = fact.a, .b = fact.b })) |kv| @max(fact.c, kv.value) else dropped_slack;
        }
        var admitted = false;
        for (this_round) |fact| {
            if (stored.len == loop_fact_cap) break;
            const kv = self.fact_slack.fetchRemove(.{ .a = fact.a, .b = fact.b }) orelse continue;
            if (kv.value >= dropped_slack) continue;
            try stored.ensureCapacity(self.allocator, stored.len + 1);
            stored.items[stored.len] = .{ .a = fact.a, .b = fact.b, .c = kv.value };
            stored.len += 1;
            admitted = true;
        }
        return admitted;
    }

    fn sameLenBase(a: StableBase, b: StableBase) bool {
        return switch (a) {
            .len_of => |la| switch (b) {
                .len_of => |lb| la == lb,
                .value_of, .constant => false,
            },
            .value_of => |la| switch (b) {
                .value_of => |lb| la == lb,
                .len_of, .constant => false,
            },
            .constant => b == .constant,
        };
    }

    /// Round-stable form of a fact endpoint root, or null: a
    /// single-assignment local's value or length, a constant, or a
    /// reassignable local currently bound to the root. When `loop_join` is
    /// set (for facts entering a loop), a reassignable local qualifies only
    /// when no path around the loop assigns it, so its value at entry is its
    /// value throughout the loop.
    fn stabilizeTermFor(self: *Pass, root: NodeId, loop_join: ?JoinPointId) ResourceError!?StableTerm {
        if (self.getLenRoot(root)) |list_local| return .{ .len_of = list_local };
        if (self.getValueRoot(root)) |scalar_local| return .{ .value_of = scalar_local };
        const node = self.nodes.items[root];
        if (node.lo == node.hi) return .{ .constant = try self.internStableConst(node.lo) };
        if (self.getPathValueRoot(root)) |local| {
            if (loop_join == null or !self.joinAssigns(loop_join.?, local)) {
                if (self.lookup(local)) |binding| {
                    if (self.rootOf(binding.node) == root) return .{ .value_of = local };
                }
            }
        }
        if (self.getPathLenRoot(root)) |local| {
            if (loop_join == null or !self.joinAssigns(loop_join.?, local)) {
                if (self.lookup(local)) |binding| {
                    if (self.len_terms.get(self.rootOf(binding.node))) |term| {
                        if (term == root) return .{ .len_of = local };
                    }
                }
            }
        }
        return null;
    }

    /// Persist a loop join's entry-edge facts whose endpoints are all
    /// round-stable. Such a fact relates values no loop iteration can
    /// reassign—the endpoint locals were bound before entry—so holding on
    /// every entry edge makes it hold throughout the loop.
    fn persistLoopFacts(self: *Pass, join_id: JoinPointId, state: *const MergeState) ResourceError!void {
        if (state.entry_captures == 0) return;
        const entry = try self.loop_facts.getOrPut(join_id);
        if (!entry.found_existing) entry.value_ptr.* = .{};
        if (try self.weakenFacts(entry.value_ptr, state.entry_stable.items[0..state.entry_stable.len])) self.seeds_grew = true;
    }

    /// Seed a loop body region with its persisted entry-invariant facts,
    /// materialized against this round's nodes.
    fn seedLoopFacts(self: *Pass, join_id: JoinPointId) ResourceError!void {
        const stored = self.loop_facts.getPtr(join_id) orelse return;
        try self.seedStableFacts(stored);
    }

    /// This round's node for a stable term: the local's value, the list
    /// local's length term, or a constant.
    fn materializeTerm(self: *Pass, term: StableTerm) ResourceError!NodeId {
        switch (term) {
            .value_of => |scalar_local| return try self.valueOf(scalar_local),
            .len_of => |list_local| {
                const ln = try self.valueOf(list_local);
                const root = self.rootOf(ln);
                if (self.len_terms.get(root)) |len_term| return len_term;
                const fresh = try self.freshRoot(0, std.math.maxInt(i64));
                try self.len_terms.put(root, fresh);
                if (self.isSingleAssign(list_local)) {
                    try self.putLenRoot(fresh, self.stableLocalOf(list_local));
                } else {
                    try self.putPathLenRoot(fresh, list_local);
                }
                return fresh;
            },
            .constant => |idx| {
                const value = self.stable_consts.items[idx];
                if (value == 0) return try self.constantRoot();
                if (idx < self.stable_const_nodes.len()) {
                    if (self.stable_const_nodes.get(idx)) |node| return node;
                } else {
                    try self.stable_const_nodes.ensureLen(self.allocator, @max(idx + 1, self.stable_consts.items.len));
                }
                const node = try self.constNode(value);
                self.stable_const_nodes.set(idx, node);
                return node;
            },
        }
    }

    /// Stabilize a fact list into round-stable form, keeping facts whose
    /// endpoints all denote something stable.
    fn stabilizeFacts(self: *Pass, stable: *LoopFacts, facts: []const Fact, head: CFStmtId) ResourceError!void {
        try self.stabilizeInto(stable, facts, .path, self.merge_facts.getPtrConst(head));
    }

    /// Persist a fully-captured merge's all-edge fact intersection for
    /// seeding when a later round must walk it before capture completes.
    fn persistMergeFacts(self: *Pass, head: CFStmtId, state: *const MergeState) ResourceError!void {
        const this_round = state.stable.items[0..state.stable.len];
        const entry = try self.merge_facts.getOrPut(head);
        if (!entry.found_existing) entry.value_ptr.* = .{};
        if (try self.weakenFacts(entry.value_ptr, this_round)) self.seeds_grew = true;
    }

    /// Seed a region walked before its captures complete with the facts
    /// every edge carried last round.
    fn seedMergeFacts(self: *Pass, head: CFStmtId) ResourceError!void {
        const stored = self.merge_facts.getPtr(head) orelse return;
        try self.seedStableFacts(stored);
    }

    /// Add round-stable facts to the current path, materialized against
    /// this round's nodes. The persisted relation is between values;
    /// restated on roots: root_a <= value_a - off_lo_a and
    /// value_b <= root_b + off_hi_b.
    fn seedStableFacts(self: *Pass, stored: *const LoopFacts) ResourceError!void {
        for (stored.items[0..stored.len]) |fact| {
            if (fact.c >= dropped_slack) continue;
            const a = try self.materializeTerm(fact.a);
            const b = try self.materializeTerm(fact.b);
            const c = fact.c + self.offHiOf(b) - self.offLoOf(a);
            try self.addFact(.{ .a = self.rootOf(a), .b = self.rootOf(b), .c = c, .origin = .meet, .assumed = fact.assumed });
        }
    }

    /// Persist a fully-captured merge's env meet in round-stable form.
    fn persistMergeEnv(self: *Pass, head: CFStmtId, state: *const MergeState) ResourceError!void {
        const entry = try self.merge_env.getOrPut(head);
        if (!entry.found_existing) entry.value_ptr.* = .{};
        const stored = entry.value_ptr;

        self.persist_env_index.reset();
        var max_local: usize = 0;
        for (state.env.items) |*meet| {
            if (meet.field != null) continue;
            max_local = @max(max_local, @as(usize, @backingInt(meet.local)) + 1);
        }
        for (stored.items[0..stored.len]) |*have| {
            max_local = @max(max_local, @as(usize, @backingInt(have.local)) + 1);
        }
        if (max_local > self.persist_env_index.len()) {
            try self.persist_env_index.ensureLen(self.allocator, max_local);
        }
        for (state.env.items, 0..) |*meet, i| {
            if (meet.field != null) continue;
            if (!self.persist_env_index.contains(meet.local)) {
                self.persist_env_index.set(meet.local, @intCast(i));
            }
        }
        for (stored.items[0..stored.len]) |*have| {
            const this_round = if (self.persist_env_index.get(have.local)) |idx|
                self.derivedBounds(&state.env.items[idx])
            else
                DerivedBounds{};
            if (weakenBounds(&have.bounds, &have.len, this_round.upper[0..this_round.upper_len])) self.seeds_grew = true;
            if (weakenBounds(&have.lower, &have.lower_len, this_round.lower[0..this_round.lower_len])) self.seeds_grew = true;
        }
        self.persist_env_index.reset();
        for (stored.items[0..stored.len], 0..) |have, i| {
            self.persist_env_index.set(have.local, @intCast(i));
        }
        for (state.env.items) |*meet| {
            if (meet.field != null) continue;
            if (stored.len == merge_env_persist_cap) break;
            if (!self.isLiveAtMerge(head, meet.local)) continue;
            if (self.persist_env_index.contains(meet.local)) continue;
            const this_round = self.derivedBounds(meet);
            var admitted = StoredEnvBound{ .local = meet.local, .bounds = undefined, .len = 0, .lower = undefined, .lower_len = 0 };
            _ = weakenBounds(&admitted.bounds, &admitted.len, this_round.upper[0..this_round.upper_len]);
            _ = weakenBounds(&admitted.lower, &admitted.lower_len, this_round.lower[0..this_round.lower_len]);
            if (admitted.len == 0 and admitted.lower_len == 0) continue;
            try stored.ensureCapacity(self.allocator, stored.len + 1);
            stored.items[stored.len] = admitted;
            self.persist_env_index.set(meet.local, @intCast(stored.len));
            stored.len += 1;
            self.seeds_grew = true;
        }
    }

    /// The meet of a merge's environment for a local itself (not one of its
    /// fields), or null when the merge carried none.
    fn findLocalMeet(state: *const MergeState, local: LocalId) ?*const EnvMeet {
        for (state.env.items) |*meet| {
            if (meet.field == null and meet.local == local) return meet;
        }
        return null;
    }

    /// The upper and lower bounds a meet derived this round for its local,
    /// in round-stable form.
    const DerivedBounds = struct {
        upper: [meet_bound_cap]StableBound = undefined,
        upper_len: usize = 0,
        lower: [meet_bound_cap]StableBound = undefined,
        lower_len: usize = 0,
    };

    fn derivedBounds(self: *const Pass, meet: *const EnvMeet) DerivedBounds {
        var bounds: DerivedBounds = .{};
        for (meet.bounds.slice()) |bound| {
            const base = self.stableBase(bound.root) orelse continue;
            bounds.upper[bounds.upper_len] = .{ .base = base.base, .c = base.c + bound.c };
            bounds.upper_len += 1;
        }
        for (meet.lower.slice()) |bound| {
            const stable_lower = self.lenStable(bound) orelse continue;
            bounds.lower[bounds.lower_len] = .{ .base = stable_lower.base, .c = stable_lower.c };
            bounds.lower_len += 1;
        }
        return bounds;
    }

    /// Seed the env of a region walked before its captures complete from
    /// last round's stabilized meet: each local binds to a fresh value
    /// carrying the upper bounds every edge proved.
    fn seedMergeEnv(self: *Pass, head: CFStmtId) ResourceError!void {
        const stored = self.merge_env.getPtr(head) orelse return;
        for (stored.items[0..stored.len]) |*entry| {
            const node = try self.metValueNode(entry.local, entry.bounds[0..entry.len], entry.lower[0..entry.lower_len]);
            var used = false;
            used = try self.seedLowerBounds(node, entry.lower[0..entry.lower_len]) or used;
            for (entry.bounds[0..entry.len]) |bound| {
                if (bound.c >= dropped_slack) continue;
                switch (bound.base) {
                    .len_of => |list_local| {
                        const term = try self.materializeTerm(.{ .len_of = list_local });
                        try self.addFact(.{ .a = node, .b = self.rootOf(term), .c = bound.c + self.offHiOf(term), .origin = .meet });
                        used = true;
                    },
                    .value_of => |scalar_local| {
                        const v = try self.valueOf(scalar_local);
                        try self.addFact(.{ .a = node, .b = self.rootOf(v), .c = bound.c + self.offHiOf(v), .origin = .meet });
                        used = true;
                    },
                    // Folded into the node's own range.
                    .constant => used = true,
                }
            }
            if (used) try self.seedMetValue(entry.local, node);
        }
    }

    /// A persisted meet describes the local in this region, not at its
    /// definition. Folding a branch between rounds can leave the local with
    /// a single definition. In that case its binding (also used by aliases)
    /// is global: relate it to the met value in the path's fact graph
    /// instead of replacing it. Leaving the region drops both inequalities.
    fn seedMetValue(self: *Pass, local: LocalId, met: NodeId) ResourceError!void {
        if (!self.isSingleAssign(local)) return self.bind(local, .{ .node = met });
        const value = try self.valueOf(local);
        try self.addFact(self.orderingFact(value, met, 0, .meet));
        try self.addFact(self.orderingFact(met, value, 0, .meet));
    }

    /// A fresh value for a met local: its layout's range narrowed by the
    /// constant bounds, so the static-range readers (overflow proofs among
    /// them) see those bounds without a fact query.
    fn metValueNode(self: *Pass, local: LocalId, bounds: []const StableBound, lower: []const StableBound) ResourceError!NodeId {
        var hi = trackedIntMax(self.localLayout(local)) orelse std.math.maxInt(u64);
        for (bounds) |bound| {
            if (bound.c >= dropped_slack) continue;
            if (bound.base == .constant) hi = @min(hi, bound.c);
        }
        var lo: i128 = 0;
        for (lower) |bound| {
            if (bound.c >= dropped_slack) continue;
            // `0 <= value + c` is `value >= -c`.
            if (bound.base == .constant) lo = @max(lo, -bound.c);
        }
        if (lo > hi) lo = hi;
        return try self.freshRoot(lo, hi);
    }

    /// Assert stored lower bounds `base <= value + c` on a met node against
    /// this round's nodes for the bases; constant bases are folded into the
    /// node's range already. Returns whether any bound applied.
    fn seedLowerBounds(self: *Pass, node: NodeId, lower: []const StableBound) ResourceError!bool {
        var used = false;
        for (lower) |bound| {
            if (bound.c >= dropped_slack) continue;
            switch (bound.base) {
                .len_of => |list_local| {
                    const term = try self.materializeTerm(.{ .len_of = list_local });
                    try self.addFact(.{ .a = self.rootOf(term), .b = node, .c = bound.c - self.offLoOf(term), .origin = .meet });
                    used = true;
                },
                .value_of => |scalar_local| {
                    const v = try self.valueOf(scalar_local);
                    // `v <= value + c` with `v = root + off`: `root <= value + c - off_lo`.
                    try self.addFact(.{ .a = self.rootOf(v), .b = node, .c = bound.c - self.offLoOf(v), .origin = .meet });
                    used = true;
                },
                .constant => used = true,
            }
        }
        return used;
    }

    /// Persist the completed merges' facts and environments, and their
    /// loops' entry facts and parameter bounds, in round-stable form so the
    /// next round can seed loop bodies, whose own walk always precedes their
    /// back-edge captures.
    fn persistLoopBounds(self: *Pass) ResourceError!void {
        // When a CFG rewrite happened mid-round (`prescan_dirty`), downstream
        // merges had stale `mergeExpected` counts and may have walked with
        // incomplete/empty facts. Persisting from such a round can permanently
        // weaken valid persisted bounds/facts to `dropped_slack`; the rewrite
        // already forces another round with a fresh prescan.
        if (self.prescan_dirty and !self.live_pending) return;
        var it = self.merge_states.iterator();
        while (it.next()) |entry| {
            const head = entry.key_ptr.*;
            const state = entry.value_ptr;
            if (!state.live) continue;
            if (!self.live_pending and self.incomplete_heads.contains(head) and state.captures == self.mergeExpected(head) and state.captures >= 2) {
                try self.persistMergeFacts(head, state);
                try self.persistMergeEnv(head, state);
            }
            const join_id = self.body_joins.get(head) orelse continue;
            if (!self.isLoopJoin(join_id)) continue;
            if (!self.live_pending) try self.persistLoopFacts(join_id, state);
            if (state.captures != self.jumpCount(join_id) or state.captures < 2) continue;
            // Only the join's parameters are seeded from these bounds, so
            // only theirs are persisted; a candidate for any other local
            // would sit pending, never assumed, and its admission would
            // ask for another round for nothing.
            const join_stmt = self.join_stmts.get(join_id) orelse continue;
            const params = self.store.getLocalSpan(self.store.getCFStmtImmediate(join_stmt).join.params);
            for (0..GuardedList.borrowLen(params)) |param_index| {
                const param = GuardedList.at(params, param_index);
                const key = @backingInt(param);
                const meet = findLocalMeet(state, param);
                if (self.live_pending) {
                    // Assumption round: the walk ran under unverified seeds,
                    // so no non-pending facts are persisted. Mark existing
                    // pending invariants re-derived on every edge, and admit
                    // newly visible nested-loop candidates as pending so outer
                    // and inner loops verify together by simultaneous induction.
                    const met = meet orelse continue;
                    const stored = self.loop_bounds.getPtr(join_id, key) orelse blk: {
                        if (!self.hasLenCandidates(join_id, met)) continue;
                        const slot = try self.loop_bounds.getOrPut(join_id, key);
                        slot.value_ptr.* = .{};
                        break :blk slot.value_ptr;
                    };
                    try stored.ensureCapacity(self.allocator, meet_bound_cap, meet_bound_cap, meet_bound_cap);
                    for (stored.len_items[0..stored.len_count]) |*item| {
                        if (item.status != .pending) continue;
                        switch (item.kind) {
                            .length, .value => {
                                const bounds = if (item.kind == .length) self.pooledBoundsSlice(met.len_bounds) else met.lower.slice();
                                for (bounds) |bound| {
                                    if (self.lenStable(bound)) |candidate| {
                                        if (sameLenBase(candidate.base, item.base) and candidate.c <= item.c) {
                                            item.hit = true;
                                            item.hit_deps |= bound.assumed;
                                            break;
                                        }
                                    }
                                }
                            },
                            .upper => {
                                const int_max = trackedIntMax(self.localLayout(param)) orelse std.math.maxInt(u64);
                                for (met.bounds.slice()) |bound| {
                                    if (self.stableBase(bound.root)) |base| {
                                        const c = base.c + bound.c;
                                        if (sameLenBase(base.base, item.base)) {
                                            if (c <= item.c) {
                                                item.hit = true;
                                                item.hit_deps |= bound.assumed;
                                                break;
                                            }
                                            if (item.widens < 1 and c < std.math.maxInt(i64) and (item.base != .constant or c < int_max)) {
                                                item.c = c;
                                                item.widens += 1;
                                                item.widened = true;
                                                break;
                                            }
                                        }
                                    }
                                }
                            },
                        }
                    }
                    self.admitLenCandidates(join_id, met, stored);
                    continue;
                }

                const this_round = if (meet) |met| self.derivedBounds(met) else DerivedBounds{};
                const stored = self.loop_bounds.getPtr(join_id, key) orelse blk: {
                    // A parameter nothing bounds yet persists nothing.
                    const met = meet orelse continue;
                    if (this_round.upper_len == 0 and this_round.lower_len == 0 and !self.hasLenCandidates(join_id, met)) continue;
                    const slot = try self.loop_bounds.getOrPut(join_id, key);
                    slot.value_ptr.* = .{};
                    break :blk slot.value_ptr;
                };
                try stored.ensureCapacity(self.allocator, meet_bound_cap, meet_bound_cap, meet_bound_cap);
                if (weakenBounds(stored.items[0..meet_bound_cap], &stored.len, this_round.upper[0..this_round.upper_len])) self.seeds_grew = true;
                if (weakenBounds(stored.lower_items[0..meet_bound_cap], &stored.lower_len, this_round.lower[0..this_round.lower_len])) self.seeds_grew = true;
                // The invariant list carries forward, admitting new length
                // candidates as pending. A base that already failed
                // verification stays listed as dead rather than re-admitted.
                if (meet) |met| self.admitLenCandidates(join_id, met, stored);
            }
        }
    }

    /// Admit the bounds some captured edge proves for a parameter of loop
    /// `join_id` as pending invariants of that loop, into `stored`, whose
    /// invariant list has room for `meet_bound_cap`; back edges have not
    /// re-derived a candidate yet, so the bounds every edge proves would
    /// miss it. A constant bound below one is what any length already
    /// satisfies, as is a bound slack enough to hold for any pair of values;
    /// assuming either would cost a round for nothing.
    ///
    /// So would a bound against a local that a statement in the loop's
    /// body defines. A bound is against a literal or a single-assignment
    /// local (`lenStable`), and such a local the body defines has no value
    /// where a pass begins: the pass has not reached its definition, and
    /// no entry edge has. A back edge proves bounds against these all the
    /// same, because the local names a value of the pass that is ending: a
    /// length read at the top of the pass, or the loop's own list read
    /// through an alias on the arm that leaves the loop. Stated at the
    /// head, the bound would be against a value the head made up, it could
    /// not verify, and once the pass reached the definition the local would
    /// name two values with the bound restated between them, which says a
    /// value is below itself. A parameter of the loop is assigned by every
    /// jump to it, so it is never the local a bound is against.
    fn admitLenCandidates(self: *Pass, join_id: JoinPointId, meet: *const EnvMeet, stored: *LoopBounds) void {
        const int_max = trackedIntMax(self.localLayout(meet.local));
        const is_int = int_max != null;
        const lower_kind: @TypeOf(stored.len_items[0].kind) = if (is_int) .value else .length;
        for (self.candidateBounds(meet)) |bound| {
            const candidate = self.lenCandidate(join_id, bound) orelse continue;
            var known = false;
            for (stored.len_items[0..stored.len_count]) |item| {
                if (item.kind == lower_kind and sameLenBase(candidate.base, item.base)) {
                    known = true;
                    break;
                }
            }
            if (!known and stored.len_count < meet_bound_cap) {
                stored.len_items[stored.len_count] = .{
                    .base = candidate.base,
                    .c = candidate.c,
                    .kind = lower_kind,
                    .status = .pending,
                    .hit = false,
                };
                stored.len_count += 1;
                self.work.invariant_candidates += 1;
                self.seeds_grew = true;
            }
        }
        if (int_max) |max_val| {
            for (self.pooledBoundsSlice(meet.bounds_any)) |bound| {
                const candidate = self.upperCandidate(bound, max_val) orelse continue;
                var known = false;
                for (stored.items[0..stored.len]) |existing| {
                    if (existing.c < dropped_slack and sameLenBase(existing.base, candidate.base) and existing.c <= candidate.c) {
                        known = true;
                        break;
                    }
                }
                if (!known) {
                    for (stored.len_items[0..stored.len_count]) |item| {
                        if (item.kind == .upper and sameLenBase(candidate.base, item.base)) {
                            known = true;
                            break;
                        }
                    }
                }
                if (!known and stored.len_count < meet_bound_cap) {
                    stored.len_items[stored.len_count] = .{
                        .base = candidate.base,
                        .c = candidate.c,
                        .kind = .upper,
                        .status = .pending,
                        .hit = false,
                    };
                    stored.len_count += 1;
                    self.work.invariant_candidates += 1;
                    self.seeds_grew = true;
                }
            }
        }
    }

    /// The bounds some captured edge proves for a parameter, from which its
    /// invariant candidates come.
    fn candidateBounds(self: *const Pass, meet: *const EnvMeet) []const MeetBound {
        return if (trackedIntMax(self.localLayout(meet.local)) != null) self.pooledBoundsSlice(meet.lower_any) else self.pooledBoundsSlice(meet.len_bounds_any);
    }

    /// One of `candidateBounds` in round-stable form, or null when it is
    /// not worth assuming of a parameter of loop `join_id`.
    fn lenCandidate(self: *const Pass, join_id: JoinPointId, bound: MeetBound) ?struct { base: StableBase, c: i128 } {
        const candidate = self.lenStable(bound) orelse return null;
        switch (candidate.base) {
            .constant => if (candidate.c >= 0) return null,
            .len_of, .value_of => |local| if (self.definedInBody(join_id, local)) return null,
        }
        if (candidate.c >= std.math.maxInt(i64)) return null;
        return .{ .base = candidate.base, .c = candidate.c };
    }

    /// One of `meet.bounds_any` in round-stable constant form for an integer
    /// loop parameter, or null when non-constant or trivial (`<= 0` or `>= int_max`).
    /// Symbolic upper assumptions are not admitted because a false symbolic upper
    /// bound against an increasing loop counter creates a negative cycle in `refresh`.
    fn upperCandidate(self: *const Pass, bound: MeetBound, int_max: i128) ?StableBound {
        const base = self.stableBase(bound.root) orelse return null;
        const c = base.c + bound.c;
        switch (base.base) {
            .constant => if (c <= 0 or c >= int_max) return null,
            .len_of, .value_of => return null,
        }
        if (c >= std.math.maxInt(i64)) return null;
        return .{ .base = base.base, .c = c };
    }

    /// Whether the statement that defines single-assignment `local` lies in
    /// join `join_id`'s body, however deep in the joins that body declares.
    fn definedInBody(self: *const Pass, join_id: JoinPointId, local: LocalId) bool {
        const def = self.def_stmts.get(local) orelse return false;
        var inside = self.enclosing_join.get(def);
        while (inside) |id| {
            if (id == join_id) return true;
            inside = self.join_parent.get(id);
        }
        return false;
    }

    /// Whether `admitLenCandidates` would admit an invariant for a parameter
    /// that has none yet.
    fn hasLenCandidates(self: *const Pass, join_id: JoinPointId, meet: *const EnvMeet) bool {
        for (self.candidateBounds(meet)) |bound| {
            if (self.lenCandidate(join_id, bound) != null) return true;
        }
        if (trackedIntMax(self.localLayout(meet.local))) |int_max| {
            for (self.pooledBoundsSlice(meet.bounds_any)) |bound| {
                if (self.upperCandidate(bound, int_max) != null) return true;
            }
        }
        return false;
    }

    const InvariantResolution = struct {
        revived: bool = false,
        verified: u32 = 0,
        still_pending: u32 = 0,
    };

    /// Resolution of the assumed invariants at round end. In an assumption
    /// round, the assumptions re-derived on every edge stand together
    /// (simultaneous induction): failures die, one resting on a fallen
    /// assumption retries next round without it, and the rest verify. Once
    /// the rounds after a round that made progress reach their fixpoint,
    /// assumptions that died under an earlier epoch's facts are seeded
    /// again, since a failure only means unprovable under those facts.
    fn resolvePendingInvariants(self: *Pass, admitted_new: bool) InvariantResolution {
        if (!self.live_pending) {
            // A round that rewrote statements or seeds_grew the persisted
            // state opens a new epoch; the rounds after it run to their
            // fixpoint first.
            if (self.rewrites > 0 or self.seeds_grew) {
                self.progress_epoch += 1;
                return .{};
            }
            // At the fixpoint, an assumption that failed under an earlier
            // epoch's facts is worth one more try against the stronger ones;
            // one that failed under these very facts is not.
            var revived = false;
            var revive_it = self.loop_bounds.values();
            while (revive_it.next()) |stored| {
                for (stored.len_items[0..stored.len_count]) |*item| {
                    if (item.status != .dead or item.died_epoch >= self.progress_epoch) continue;
                    item.status = .pending;
                    self.invariant_moves += 1;
                    self.seeds_grew = true;
                    revived = true;
                }
            }
            return .{ .revived = revived };
        }
        if (admitted_new) {
            // New nested-loop candidates were admitted during this assumption
            // round. Defer resolving the existing pending set so the next round
            // seeds outer and inner candidates together for simultaneous induction.
            return .{};
        }
        var any_pending = false;
        var it = self.loop_bounds.values();
        while (it.next()) |stored| {
            for (stored.len_items[0..stored.len_count]) |*item| {
                if (item.status != .pending) continue;
                any_pending = true;
                if (!item.hit) {
                    if (item.widened) {
                        item.widened = false;
                        self.invariant_moves += 1;
                        self.seeds_grew = true;
                    } else {
                        item.status = .dead;
                        item.died_epoch = self.progress_epoch;
                        self.invariant_moves += 1;
                        self.work.invariants_died += 1;
                    }
                }
            }
        }
        if (!any_pending) return .{};

        // An assumption verifies when every assumption its re-derivations
        // rested on is verified or is itself verifying now: the standing set
        // starts as every re-derived assumption and sheds those resting on
        // one that fell (a dead assumption, or one shed earlier), so mutually
        // supporting assumptions promote together and an assumption resting
        // on a fallen one retries next round without it.
        var standing_changed = true;
        while (standing_changed) {
            standing_changed = false;
            var standing: u64 = 0;
            var unknown_fell = false;
            it = self.loop_bounds.values();
            while (it.next()) |stored| {
                for (stored.len_items[0..stored.len_count]) |item| {
                    switch (item.status) {
                        .verified => standing |= item.assume_bit,
                        .pending => if (item.hit) {
                            standing |= item.assume_bit;
                        } else if (item.assume_bit == unknown_assumption_bit) {
                            unknown_fell = true;
                        },
                        .dead => if (item.assume_bit == unknown_assumption_bit) {
                            unknown_fell = true;
                        },
                    }
                }
            }
            if (unknown_fell) standing &= ~unknown_assumption_bit;
            it = self.loop_bounds.values();
            while (it.next()) |stored| {
                for (stored.len_items[0..stored.len_count]) |*item| {
                    if (item.status != .pending or !item.hit) continue;
                    if (item.hit_deps & ~standing == 0) continue;
                    item.hit = false;
                    standing_changed = true;
                }
            }
        }
        var verified: u32 = 0;
        var still_pending: u32 = 0;
        it = self.loop_bounds.values();
        while (it.next()) |stored| {
            for (stored.len_items[0..stored.len_count]) |*item| {
                if (item.status != .pending) continue;
                if (item.hit) {
                    item.status = .verified;
                    self.invariant_moves += 1;
                    self.work.invariants_verified += 1;
                    verified += 1;
                } else {
                    still_pending += 1;
                }
            }
        }
        // A survivor that rested on a fallen assumption retries next round:
        // the dependency is recorded over every fact a query relaxed
        // through, so it may name an assumption the bound never needed. A
        // dead one waits for a round that makes progress before it is
        // seeded again.
        self.seeds_grew = true;
        return .{ .verified = verified, .still_pending = still_pending };
    }

    /// Seed a loop parameter from bounds persisted by an earlier round,
    /// materialized against this round's nodes.
    fn seedLoopParam(self: *Pass, join_id: JoinPointId, local: LocalId) ResourceError!void {
        const stored = self.loop_bounds.getPtr(join_id, @backingInt(local)) orelse return;
        if (stored.len_count > 0 and trackedIntMax(self.localLayout(local)) == null) {
            try self.seedLenInvariants(stored, local);
            return;
        }
        const node = try self.metValueNode(local, stored.items[0..stored.len], stored.lower_items[0..stored.lower_len]);
        var used = false;
        // Lower- and upper-bound invariants of an integer parameter: verified
        // ones hold outright, pending ones are this round's assumptions.
        for (stored.len_items[0..stored.len_count]) |*item| {
            item.hit = false;
            item.widened = false;
            item.assume_bit = 0;
            item.hit_deps = 0;
            if (item.status == .dead) continue;
            if (item.status == .pending) {
                self.live_pending = true;
                if (self.assumption_count < 63) {
                    item.assume_bit = @as(u64, 1) << @intCast(self.assumption_count);
                    self.assumption_count += 1;
                } else {
                    item.assume_bit = unknown_assumption_bit;
                }
            }
            switch (item.kind) {
                .length => unreachable, // integer parameters only carry .value and .upper invariants
                .value => {
                    const resolved: struct { root: NodeId, c: i128 } = switch (item.base) {
                        .len_of => |list_local| blk: {
                            const term = try self.materializeTerm(.{ .len_of = list_local });
                            break :blk .{ .root = self.rootOf(term), .c = item.c - self.offLoOf(term) };
                        },
                        .value_of => |scalar_local| blk: {
                            const v = try self.valueOf(scalar_local);
                            break :blk .{ .root = self.rootOf(v), .c = item.c - self.offLoOf(v) };
                        },
                        .constant => .{ .root = try self.constantRoot(), .c = item.c },
                    };
                    try self.addFact(.{ .a = resolved.root, .b = node, .c = resolved.c, .origin = .meet, .assumed = item.assume_bit });
                },
                .upper => {
                    const resolved: struct { root: NodeId, c: i128 } = switch (item.base) {
                        .len_of => |list_local| blk: {
                            const term = try self.materializeTerm(.{ .len_of = list_local });
                            break :blk .{ .root = self.rootOf(term), .c = item.c + self.offHiOf(term) };
                        },
                        .value_of => |scalar_local| blk: {
                            const v = try self.valueOf(scalar_local);
                            break :blk .{ .root = self.rootOf(v), .c = item.c + self.offHiOf(v) };
                        },
                        .constant => .{ .root = try self.constantRoot(), .c = item.c },
                    };
                    try self.addFact(.{ .a = node, .b = resolved.root, .c = resolved.c, .origin = .meet, .assumed = item.assume_bit });
                },
            }
            used = true;
        }
        used = try self.seedLowerBounds(node, stored.lower_items[0..stored.lower_len]) or used;
        for (stored.items[0..stored.len]) |bound| {
            if (bound.c >= dropped_slack) continue;
            switch (bound.base) {
                .len_of => |list_local| {
                    const term = try self.materializeTerm(.{ .len_of = list_local });
                    try self.addFact(.{ .a = node, .b = self.rootOf(term), .c = bound.c + self.offHiOf(term), .origin = .meet });
                    used = true;
                },
                // Folded into the node's own range.
                .constant => used = true,
                .value_of => |scalar_local| {
                    const v = try self.valueOf(scalar_local);
                    try self.addFact(.{ .a = node, .b = self.rootOf(v), .c = bound.c + self.offHiOf(v), .origin = .meet });
                    used = true;
                },
            }
        }
        if (used) try self.seedMetValue(local, node);
    }

    /// Seed a list-valued loop parameter's length invariants: an opaque value
    /// node whose materialized length term carries each stored bound as a
    /// fact. Pending bounds are assumptions—seeding one makes this an
    /// assumption round, so no rewrite can rest on them before they verify.
    fn seedLenInvariants(self: *Pass, stored: *LoopBounds, local: LocalId) ResourceError!void {
        // For a single-definition list, refine its existing length term only
        // on this path. A loop-carried list instead gets a new path binding.
        const single = self.isSingleAssign(local);
        const len_term = if (single)
            try self.materializeTerm(.{ .len_of = local })
        else
            try self.freshRoot(0, std.math.maxInt(i64));
        var seeded = false;
        for (stored.len_items[0..stored.len_count]) |*item| {
            item.hit = false;
            if (item.status == .dead) continue;
            const resolved: struct { root: NodeId, c: i128 } = switch (item.base) {
                .len_of => |list_local| blk: {
                    const term = try self.materializeTerm(.{ .len_of = list_local });
                    break :blk .{ .root = self.rootOf(term), .c = item.c - self.offLoOf(term) };
                },
                .value_of => |scalar_local| blk: {
                    const v = try self.valueOf(scalar_local);
                    // The bound is on the local's value; restated against its
                    // root: root <= value - off_lo <= len + c - off_lo.
                    break :blk .{ .root = self.rootOf(v), .c = item.c - self.offLoOf(v) };
                },
                .constant => .{ .root = try self.constantRoot(), .c = item.c },
            };
            item.assume_bit = 0;
            item.hit_deps = 0;
            if (item.status == .pending) {
                self.live_pending = true;
                if (self.assumption_count < 63) {
                    item.assume_bit = @as(u64, 1) << @intCast(self.assumption_count);
                    self.assumption_count += 1;
                } else {
                    item.assume_bit = unknown_assumption_bit;
                }
            }
            try self.addFact(.{ .a = resolved.root, .b = self.rootOf(len_term), .c = resolved.c + self.offHiOf(len_term), .origin = .meet, .assumed = item.assume_bit });
            seeded = true;
        }
        if (seeded and !single) {
            const list_node = try self.unknownFor(self.localLayout(local));
            try self.len_terms.put(list_node, len_term);
            try self.putPathLenRoot(len_term, local);
            try self.bind(local, .{ .node = list_node });
        }
    }

    fn syncBoundsCache(self: *Pass) void {
        if (self.bounds_cache_version != self.facts_version) {
            self.upper_bounds_cache.reset();
            self.upper_bounds_entries.clearRetainingCapacity();
            self.lower_bounds_cache.reset();
            self.lower_bounds_entries.clearRetainingCapacity();
            self.bounds_cache_version = self.facts_version;
        }
    }

    fn summarizeUpperFromQuery(self: *const Pass) RootBoundsSummary {
        const reached = self.query_reached.items[0..@min(self.query_reached.items.len, query_bound_cap)];
        var summary: RootBoundsSummary = .{};
        for (reached) |root_id| {
            const acc = self.query_best.get(root_id).?;
            const root = self.nodes.items[root_id];
            if (root.lo == root.hi) {
                const c = root.lo + acc.c;
                if (!summary.has_reached_const or c < summary.reached_const_c) {
                    summary.has_reached_const = true;
                    summary.reached_const_c = c;
                    summary.reached_const_assumed = acc.assumed;
                }
            } else {
                summary.nonconst.append(.{ .root = root_id, .c = acc.c, .assumed = acc.assumed });
            }
        }
        return summary;
    }

    fn materializeUpperBounds(self: *Pass, summary: *const RootBoundsSummary, node: Node, natural_hi: i128) ResourceError!MeetBounds {
        var out: MeetBounds = .{};
        var best: ?i128 = if (summary.has_reached_const) summary.reached_const_c + node.off_hi else null;
        var best_assumed: u64 = summary.reached_const_assumed;
        const own = self.nodes.items[node.root];
        if (own.hi < natural_hi) {
            const c = own.hi + node.off_hi;
            if (best == null or c < best.?) {
                best = c;
                best_assumed = 0;
            }
        }
        // The constant bound goes first: a meet keeps only a few bounds, and
        // this is the one every edge can share.
        if (best) |c| {
            const zero = try self.constantRoot();
            out.append(.{ .root = zero, .c = c, .assumed = best_assumed });
        }
        for (summary.nonconst.slice()) |bound| {
            out.append(.{ .root = bound.root, .c = bound.c + node.off_hi, .assumed = bound.assumed });
        }
        return out;
    }

    fn summarizeLowerFromQuery(self: *const Pass) RootBoundsSummary {
        const reached = self.query_reached.items[0..@min(self.query_reached.items.len, query_bound_cap)];
        var summary: RootBoundsSummary = .{};
        for (reached) |root_id| {
            const acc = self.query_best.get(root_id).?;
            const root = self.nodes.items[root_id];
            if (root.lo == root.hi) {
                const c = acc.c - root.lo;
                if (!summary.has_reached_const or c < summary.reached_const_c) {
                    summary.has_reached_const = true;
                    summary.reached_const_c = c;
                    summary.reached_const_assumed = acc.assumed;
                }
            } else {
                summary.nonconst.append(.{ .root = root_id, .c = acc.c, .assumed = acc.assumed });
            }
        }
        return summary;
    }

    fn materializeLowerBounds(self: *Pass, summary: *const RootBoundsSummary, node: Node) ResourceError!MeetBounds {
        var out: MeetBounds = .{};
        var best: ?i128 = if (summary.has_reached_const) summary.reached_const_c - node.off_lo else null;
        var best_assumed: u64 = summary.reached_const_assumed;
        // The node's own range floor is a constant lower bound too.
        const own = self.nodes.items[node.root];
        if (own.lo > 0) {
            const c = -(own.lo + node.off_lo);
            if (best == null or c < best.?) {
                best = c;
                best_assumed = 0;
            }
        }
        // The constant bound goes first, as in `materializeUpperBounds`.
        if (best) |c| {
            const zero = try self.constantRoot();
            out.append(.{ .root = zero, .c = c, .assumed = best_assumed });
        }
        for (summary.nonconst.slice()) |bound| {
            out.append(.{ .root = bound.root, .c = bound.c - node.off_lo, .assumed = bound.assumed });
        }
        return out;
    }

    /// Upper bounds `value <= root + c` provable for a node from the current
    /// path facts, found by walking fact edges forward from its root. Bounds
    /// no tighter than `natural_hi` (the local's own type ceiling) are omitted
    /// when not proven by a tighter constant fact.
    fn reachableBounds(self: *Pass, node_id: NodeId, natural_hi: i128) ResourceError!MeetBounds {
        self.query_used = 0;
        const node = self.nodes.items[node_id];
        if (!self.rootHasDirectedFacts(node.root, .forward) and !self.isSumEnd(node.root)) {
            const root = self.nodes.items[node.root];
            var out: MeetBounds = .{};
            if (root.lo == root.hi) {
                const zero = try self.constantRoot();
                out.append(.{ .root = zero, .c = root.lo + node.off_hi, .assumed = 0 });
            } else {
                if (root.hi < natural_hi) {
                    const zero = try self.constantRoot();
                    out.append(.{ .root = zero, .c = root.hi + node.off_hi, .assumed = 0 });
                }
                out.append(.{ .root = node.root, .c = node.off_hi, .assumed = 0 });
            }
            if (builtin.mode == .debug) {
                const saved_work = self.work;
                defer self.work = saved_work;
                try self.relaxFresh(node.root, .forward);
                const expected = try self.normalizeUpperBoundsFromQuery(node, natural_hi);
                std.debug.assert(expected.len == out.len);
                for (expected.slice(), out.slice()) |exp, act| {
                    std.debug.assert(std.meta.eql(exp, act));
                }
            }
            return out;
        }
        self.syncBoundsCache();
        if (node.root < self.upper_bounds_cache.len()) {
            if (self.upper_bounds_cache.get(node.root)) |idx| {
                const summary = &self.upper_bounds_entries.items[idx];
                const out = try self.materializeUpperBounds(summary, node, natural_hi);
                if (builtin.mode == .debug) {
                    const saved_work = self.work;
                    const saved_ver = self.facts_version;
                    defer self.work = saved_work;
                    try self.relaxFresh(node.root, .forward);
                    std.debug.assert(self.facts_version == saved_ver);
                    const expected = try self.normalizeUpperBoundsFromQuery(node, natural_hi);
                    std.debug.assert(expected.len == out.len);
                    for (expected.slice(), out.slice()) |exp, act| {
                        std.debug.assert(std.meta.eql(exp, act));
                    }
                }
                return out;
            }
        }
        try self.relaxFresh(node.root, .forward);
        self.syncBoundsCache();
        if (node.root >= self.upper_bounds_cache.len()) {
            try self.upper_bounds_cache.ensureLen(self.allocator, @max(node.root + 1, self.nodes.items.len));
        }
        const slot: u32 = @intCast(self.upper_bounds_entries.items.len);
        const summary = try self.upper_bounds_entries.addOne(self.allocator);
        summary.* = self.summarizeUpperFromQuery();
        self.upper_bounds_cache.set(node.root, slot);
        return try self.materializeUpperBounds(summary, node, natural_hi);
    }

    /// Bounds against literal values are keyed by one shared constant root,
    /// with the literal folded into `c`, so two edges that bound a value by
    /// different constants (a guard on entry, a shift's range on the back
    /// edge, say) still meet. A root's own static range is such a bound too.
    fn constantRoot(self: *Pass) ResourceError!NodeId {
        if (self.zero_node) |id| return id;
        const id = try self.constNode(0);
        self.zero_node = id;
        return id;
    }

    fn normalizeUpperBoundsFromQuery(self: *Pass, node: Node, natural_hi: i128) ResourceError!MeetBounds {
        const reached = self.query_reached.items[0..@min(self.query_reached.items.len, query_bound_cap)];
        var out: MeetBounds = .{};
        const zero = try self.constantRoot();
        var best: ?i128 = null;
        var best_assumed: u64 = 0;
        for (reached) |root_id| {
            const acc = self.query_best.get(root_id).?;
            const root = self.nodes.items[root_id];
            if (root.lo == root.hi) {
                const c = root.lo + acc.c + node.off_hi;
                if (best == null or c < best.?) {
                    best = c;
                    best_assumed = acc.assumed;
                }
            }
        }
        const own = self.nodes.items[node.root];
        if (own.hi < natural_hi) {
            const c = own.hi + node.off_hi;
            if (best == null or c < best.?) {
                best = c;
                best_assumed = 0;
            }
        }
        // The constant bound goes first: a meet keeps only a few bounds, and
        // this is the one every edge can share.
        if (best) |c| out.append(.{ .root = zero, .c = c, .assumed = best_assumed });
        for (reached) |root_id| {
            const bound_root = self.nodes.items[root_id];
            if (bound_root.lo != bound_root.hi) {
                const acc = self.query_best.get(root_id).?;
                out.append(.{ .root = root_id, .c = acc.c + node.off_hi, .assumed = acc.assumed });
            }
        }
        return out;
    }

    fn normalizeLowerBoundsFromQuery(self: *Pass, node: Node) ResourceError!MeetBounds {
        const reached = self.query_reached.items[0..@min(self.query_reached.items.len, query_bound_cap)];
        var out: MeetBounds = .{};
        const zero = try self.constantRoot();
        var best: ?i128 = null;
        var best_assumed: u64 = 0;
        for (reached) |root_id| {
            const acc = self.query_best.get(root_id).?;
            const root = self.nodes.items[root_id];
            if (root.lo == root.hi) {
                const c = acc.c - node.off_lo - root.lo;
                if (best == null or c < best.?) {
                    best = c;
                    best_assumed = acc.assumed;
                }
            }
        }
        // The node's own range floor is a constant lower bound too.
        const own = self.nodes.items[node.root];
        if (own.lo > 0) {
            const c = -(own.lo + node.off_lo);
            if (best == null or c < best.?) {
                best = c;
                best_assumed = 0;
            }
        }
        // The constant bound goes first, as in `normalizeUpperBoundsFromQuery`.
        if (best) |c| out.append(.{ .root = zero, .c = c, .assumed = best_assumed });
        for (reached) |root_id| {
            const bound_root = self.nodes.items[root_id];
            if (bound_root.lo != bound_root.hi) {
                const acc = self.query_best.get(root_id).?;
                out.append(.{ .root = root_id, .c = acc.c - node.off_lo, .assumed = acc.assumed });
            }
        }
        return out;
    }

    /// Lower bounds `root <= value(len_node) + c` provable from the current
    /// path facts, found by walking fact edges backward from the length
    /// term's root. Smaller `c` is the stronger claim.
    fn lenLowerBounds(self: *Pass, len_node: NodeId) ResourceError!MeetBounds {
        self.query_used = 0;
        const node = self.nodes.items[len_node];
        if (!self.rootHasDirectedFacts(node.root, .backward) and !self.isSumEnd(node.root)) {
            const root = self.nodes.items[node.root];
            var out: MeetBounds = .{};
            if (root.lo == root.hi) {
                const zero = try self.constantRoot();
                out.append(.{ .root = zero, .c = -(root.lo + node.off_lo), .assumed = 0 });
            } else {
                if (root.lo > 0) {
                    const zero = try self.constantRoot();
                    out.append(.{ .root = zero, .c = -(root.lo + node.off_lo), .assumed = 0 });
                }
                out.append(.{ .root = node.root, .c = -node.off_lo, .assumed = 0 });
            }
            if (builtin.mode == .debug) {
                const saved_work = self.work;
                defer self.work = saved_work;
                try self.relaxFresh(node.root, .backward);
                const expected = try self.normalizeLowerBoundsFromQuery(node);
                std.debug.assert(expected.len == out.len);
                for (expected.slice(), out.slice()) |exp, act| {
                    std.debug.assert(std.meta.eql(exp, act));
                }
            }
            return out;
        }
        self.syncBoundsCache();
        if (node.root < self.lower_bounds_cache.len()) {
            if (self.lower_bounds_cache.get(node.root)) |idx| {
                const summary = &self.lower_bounds_entries.items[idx];
                const out = try self.materializeLowerBounds(summary, node);
                if (builtin.mode == .debug) {
                    const saved_work = self.work;
                    const saved_ver = self.facts_version;
                    defer self.work = saved_work;
                    try self.relaxFresh(node.root, .backward);
                    std.debug.assert(self.facts_version == saved_ver);
                    const expected = try self.normalizeLowerBoundsFromQuery(node);
                    std.debug.assert(expected.len == out.len);
                    for (expected.slice(), out.slice()) |exp, act| {
                        std.debug.assert(std.meta.eql(exp, act));
                    }
                }
                return out;
            }
        }
        try self.relaxFresh(node.root, .backward);
        self.syncBoundsCache();
        if (node.root >= self.lower_bounds_cache.len()) {
            try self.lower_bounds_cache.ensureLen(self.allocator, @max(node.root + 1, self.nodes.items.len));
        }
        const slot: u32 = @intCast(self.lower_bounds_entries.items.len);
        const summary = try self.lower_bounds_entries.addOne(self.allocator);
        summary.* = self.summarizeLowerFromQuery();
        self.lower_bounds_cache.set(node.root, slot);
        return try self.materializeLowerBounds(summary, node);
    }

    /// Lower bounds `root <= value + c` of an integer local's value from
    /// the current path facts, dropping constant bounds no unsigned value
    /// fails (zero or below).
    fn valueLowerBounds(self: *Pass, local: LocalId, node: NodeId) ResourceError!MeetBounds {
        if (trackedIntMax(self.localLayout(local)) == null) return .{};
        return self.valueLowerBoundsNode(node);
    }

    /// `valueLowerBounds` for a node already known to hold an integer.
    fn valueLowerBoundsNode(self: *Pass, node: NodeId) ResourceError!MeetBounds {
        var all = try self.lenLowerBounds(node);
        var kept: usize = 0;
        for (all.slice()) |bound| {
            const root = self.nodes.items[bound.root];
            if (root.lo == root.hi and root.lo - bound.c < 1) continue;
            all.items[kept] = bound;
            kept += 1;
        }
        all.len = kept;
        return all;
    }

    /// This round's length lower bounds for a local, when its value is a
    /// list with a materialized length term. Bounds that say nothing a fresh
    /// length would not (every length is at least zero) are dropped, so a
    /// list without a real invariant never engages the merge machinery.
    fn localLenBounds(self: *Pass, node: NodeId) ResourceError!MeetBounds {
        const len_term = self.len_terms.get(self.rootOf(node)) orelse return .{};
        var all = try self.lenLowerBounds(len_term);
        var kept: usize = 0;
        for (all.slice()) |bound| {
            const root = self.nodes.items[bound.root];
            if (root.lo == root.hi and root.lo - bound.c < 1) continue;
            all.items[kept] = bound;
            kept += 1;
        }
        all.len = kept;
        return all;
    }

    /// Thread joins whose Bool parameter, integer constant-tested flag parameter
    /// (Z3 rule #155), or discriminant-dispatched tag parameter (Z3 rule #156) is
    /// immediately tested at the top of their body. Every jump site receives the
    /// test targeting per-arm joins so each site's constant flag or tag discriminant
    /// folds directly into its arm without merging unrelated paths.
    /// Returns the number of joins threaded.
    fn threadBoolJoins(self: *Pass, body: CFStmtId) ResourceError!u32 {
        var threaded: u32 = 0;
        // Jump records cover only code the prescan reached, and it never scans
        // a join body without a reachable jump. Retargeting must still cover
        // every structural jump, or an unscanned one would keep the join id
        // this rewrite retires. Most procedures thread nothing, so the walk
        // waits for the first join that qualifies.
        const structural_jumps = &self.thread_structural_jumps;
        structural_jumps.clearRetainingCapacity();
        var structural_jumps_ready = false;

        var meta_ready = false;
        const lit_locals = &self.thread_lit_locals;
        const has_const_set = &self.thread_has_const_set;
        const has_tag_set = &self.thread_has_tag_set;

        const ensureMeta = struct {
            fn init(
                p: *Pass,
                root: CFStmtId,
                ready: *bool,
            ) ResourceError!void {
                if (ready.*) return;
                p.thread_lit_locals.clearRetainingCapacity();
                p.thread_tag_locals.clearRetainingCapacity();
                p.thread_has_const_set.clearRetainingCapacity();
                p.thread_has_tag_set.clearRetainingCapacity();
                p.thread_def_cnt.clearRetainingCapacity();
                p.thread_set_stmts.clearRetainingCapacity();
                const lit_map = &p.thread_lit_locals;
                const tags = &p.thread_tag_locals;
                const const_sets = &p.thread_has_const_set;
                const tag_sets = &p.thread_has_tag_set;
                const def_cnt = &p.thread_def_cnt;
                const set_stmts = &p.thread_set_stmts;
                var walk = try BodyClone.ReachableStmts.initWithScratch(p.store, root, p.analysis);
                defer walk.deinit();
                while (try walk.next()) |sid| {
                    switch (p.store.getCFStmtImmediate(sid).*) {
                        .assign_literal => |s| {
                            const c = (def_cnt.get(s.target) orelse 0) + 1;
                            try def_cnt.put(s.target, c);
                            switch (s.value) {
                                .i64_literal => |lit| try lit_map.put(s.target, lit.value),
                                .i128_literal => |lit_id| try lit_map.put(s.target, p.store.stmtRow(lit_id).value),
                                .f64_literal, .f32_literal, .dec_literal, .str_literal, .static_data, .bytes_literal, .proc_ref => {},
                            }
                        },
                        .assign_tag => |s| {
                            const c = (def_cnt.get(s.target) orelse 0) + 1;
                            try def_cnt.put(s.target, c);
                            try tags.put(s.target, {});
                            if (p.localLayout(s.target) == .bool and s.payload == null) {
                                try lit_map.put(s.target, s.discriminant);
                            }
                        },
                        .set_local => |s| {
                            const c = (def_cnt.get(s.target) orelse 0) + 1;
                            try def_cnt.put(s.target, c);
                            try set_stmts.append(p.allocator, .{ .target = s.target, .value = s.value });
                        },
                        inline .init_uninitialized, .assign_ref, .assign_call, .assign_call_erased, .assign_packed_erased_fn, .assign_low_level, .assign_list, .assign_struct => |s| {
                            const c = (def_cnt.get(s.target) orelse 0) + 1;
                            try def_cnt.put(s.target, c);
                        },
                        inline .store_struct, .store_tag => |s| {
                            const c = (def_cnt.get(s.dest) orelse 0) + 1;
                            try def_cnt.put(s.dest, c);
                        },
                        .dyn => |s| if (s.target) |t| {
                            const c = (def_cnt.get(t) orelse 0) + 1;
                            try def_cnt.put(t, c);
                        },
                        .join => |j| {
                            const jps = p.store.getLocalSpan(j.params);
                            for (0..GuardedList.borrowLen(jps)) |ji| {
                                const jp = GuardedList.at(jps, ji);
                                try def_cnt.put(jp, (def_cnt.get(jp) orelse 0) + 1);
                            }
                        },
                        .switch_stmt, .switch_initialized_payload, .str_match, .str_match_set, .jump, .ret, .crash, .runtime_error, .comptime_exhaustiveness_failed, .debug, .expect, .expect_err, .incref, .decref, .decref_if_initialized, .free, .arena_enter, .arena_exit => {},
                    }
                }
                // Drop multi-defined locals from `lit_map` / `tags`.
                var def_it = def_cnt.iterator();
                while (def_it.next()) |kv| {
                    if (kv.value_ptr.* > 1) {
                        _ = lit_map.remove(kv.key_ptr.*);
                        _ = tags.remove(kv.key_ptr.*);
                    }
                }
                for (set_stmts.items) |sl| {
                    if (lit_map.contains(sl.value)) try const_sets.put(sl.target, {});
                    if (tags.contains(sl.value)) try tag_sets.put(sl.target, {});
                }
                ready.* = true;
            }
        }.init;

        const isAcyclicJoin = struct {
            fn ok(p: *Pass, join_id: JoinPointId, jbody: CFStmtId) ResourceError!bool {
                if ((p.back_jumps.get(join_id) orelse 0) != 0) return false;
                var walk = try BodyClone.ReachableStmts.initWithScratch(p.store, jbody, p.analysis);
                defer walk.deinit();
                while (try walk.next()) |sid| {
                    const cf = p.store.getCFStmtImmediate(sid).*;
                    if (cf == .jump and cf.jump.target == join_id) return false;
                }
                return true;
            }
        }.ok;

        const paramInSpan = struct {
            fn contains(p: *const Pass, span: LIR.LocalSpan, lid: LocalId) bool {
                const s = p.store.getLocalSpan(span);
                for (0..GuardedList.borrowLen(s)) |i| {
                    if (GuardedList.at(s, i) == lid) return true;
                }
                return false;
            }
        }.contains;

        for (self.joins_in_order.items) |join_stmt| {
            const join = switch (self.store.getCFStmtImmediate(join_stmt).*) {
                .join => |j| j,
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
                .arena_enter,
                .arena_exit,
                .switch_stmt,
                .switch_initialized_payload,
                .str_match,
                .str_match_set,
                .jump,
                .ret,
                .crash,
                => continue,
            };
            const params = self.store.getLocalSpan(join.params);
            const param_len = GuardedList.borrowLen(params);
            if (param_len == 0 or param_len > 16) continue;
            if (!self.store.stmtRowOrDefault(join.extra).maybe_uninitialized_params.isEmpty()) continue;

            const ThreadPlan = union(enum) {
                bool_switch: struct {
                    param: LocalId,
                    true_arm: CFStmtId,
                    false_arm: CFStmtId,
                    keep_params: bool,
                },
                int_eq_switch: struct {
                    flag: LocalId,
                    op: LIR.LowLevel,
                    k_val: i128,
                    true_arm: CFStmtId,
                    false_arm: CFStmtId,
                },
                disc_switch: struct {
                    tag_param: LocalId,
                    disc_layout: layout_mod.Idx,
                    branch_vals: [2]u64,
                    branch_arms: [2]CFStmtId,
                    branch_len: u8,
                    default_arm: CFStmtId,
                },
            };

            var plan_opt: ?ThreadPlan = null;

            // Kind A: direct Bool switch at `join.body` (1-param classic OR multi-param const flag).
            switch (self.store.getCFStmtImmediate(join.body).*) {
                .switch_stmt => |body_switch| {
                    if (self.localLayout(body_switch.cond) == .bool and paramInSpan(self, join.params, body_switch.cond)) {
                        var true_arm = body_switch.default_branch;
                        var false_arm = body_switch.default_branch;
                        var shape_ok = true;
                        const branches = self.store.getCFSwitchBranches(body_switch.branches);
                        for (0..GuardedList.borrowLen(branches)) |i| {
                            const branch = GuardedList.at(branches, i);
                            switch (branch.value) {
                                0 => false_arm = branch.body,
                                1 => true_arm = branch.body,
                                else => shape_ok = false,
                            }
                        }
                        if (shape_ok) {
                            if (param_len == 1) {
                                plan_opt = .{ .bool_switch = .{
                                    .param = body_switch.cond,
                                    .true_arm = true_arm,
                                    .false_arm = false_arm,
                                    .keep_params = false,
                                } };
                            } else if (!self.shared_join_bodies.contains(join.body) and self.jumpCount(join.id) >= 2 and self.jumpCount(join.id) <= 8) {
                                try ensureMeta(self, body, &meta_ready);
                                if (has_const_set.contains(body_switch.cond) and try isAcyclicJoin(self, join.id, join.body)) {
                                    plan_opt = .{ .bool_switch = .{
                                        .param = body_switch.cond,
                                        .true_arm = true_arm,
                                        .false_arm = false_arm,
                                        .keep_params = true,
                                    } };
                                }
                            }
                        }
                    }
                },
                // Kind B: `[k = assign_literal(K);] cond = num_is_eq/neq(flag, k); [cond2 = bool_not/likely(cond);] switch cond`.
                .assign_literal, .assign_low_level => {
                    if (!self.shared_join_bodies.contains(join.body) and self.jumpCount(join.id) >= 2 and self.jumpCount(join.id) <= 8) {
                        var cur_s = join.body;
                        var local_k: ?LocalId = null;
                        var local_k_val: ?i128 = null;
                        if (self.store.getCFStmtImmediate(cur_s).* == .assign_literal) {
                            const ls = self.store.getCFStmtImmediate(cur_s).assign_literal;
                            switch (ls.value) {
                                .i64_literal => |lit| {
                                    local_k = ls.target;
                                    local_k_val = lit.value;
                                    cur_s = ls.next;
                                },
                                .i128_literal => |lit_id| {
                                    local_k = ls.target;
                                    local_k_val = self.store.stmtRow(lit_id).value;
                                    cur_s = ls.next;
                                },
                                .f64_literal, .f32_literal, .dec_literal, .str_literal, .static_data, .bytes_literal, .proc_ref => {},
                            }
                        }
                        if (self.store.getCFStmtImmediate(cur_s).* == .assign_low_level) {
                            const cmp = self.store.getCFStmtImmediate(cur_s).assign_low_level;
                            if (cmp.op == .num_is_eq) {
                                const cargs = self.store.getLocalSpan(cmp.args);
                                if (GuardedList.borrowLen(cargs) == 2) {
                                    const a0 = GuardedList.at(cargs, 0);
                                    const a1 = GuardedList.at(cargs, 1);
                                    var flag_opt: ?LocalId = null;
                                    var k_loc_opt: ?LocalId = null;
                                    var k_val_opt: ?i128 = null;
                                    if (paramInSpan(self, join.params, a0) and trackedIntMax(self.localLayout(a0)) != null) {
                                        flag_opt = a0;
                                        k_loc_opt = a1;
                                    } else if (paramInSpan(self, join.params, a1) and trackedIntMax(self.localLayout(a1)) != null) {
                                        flag_opt = a1;
                                        k_loc_opt = a0;
                                    }
                                    if (flag_opt) |flag| {
                                        const k_loc = k_loc_opt.?;
                                        var next_s = cmp.next;
                                        var final_cond = cmp.target;
                                        var mid_cond: ?LocalId = null;
                                        var invert = false;
                                        if (self.store.getCFStmtImmediate(next_s).* == .assign_low_level) {
                                            const wrap = self.store.getCFStmtImmediate(next_s).assign_low_level;
                                            const wargs = self.store.getLocalSpan(wrap.args);
                                            if (GuardedList.borrowLen(wargs) == 1 and GuardedList.at(wargs, 0) == final_cond and (wrap.op == .bool_not or wrap.op == .bool_likely)) {
                                                mid_cond = final_cond;
                                                final_cond = wrap.target;
                                                if (wrap.op == .bool_not) invert = true;
                                                next_s = wrap.next;
                                            }
                                        }
                                        if (self.store.getCFStmtImmediate(next_s).* == .switch_stmt) {
                                            const sw = self.store.getCFStmtImmediate(next_s).switch_stmt;
                                            if (sw.cond == final_cond) {
                                                var true_arm = sw.default_branch;
                                                var false_arm = sw.default_branch;
                                                var shape_ok = true;
                                                const brs = self.store.getCFSwitchBranches(sw.branches);
                                                for (0..GuardedList.borrowLen(brs)) |bi| {
                                                    const br = GuardedList.at(brs, bi);
                                                    switch (br.value) {
                                                        0 => false_arm = br.body,
                                                        1 => true_arm = br.body,
                                                        else => shape_ok = false,
                                                    }
                                                }
                                                if (shape_ok) {
                                                    try ensureMeta(self, body, &meta_ready);
                                                    if (local_k != null and k_loc == local_k.?) {
                                                        k_val_opt = local_k_val;
                                                    } else {
                                                        k_val_opt = lit_locals.get(k_loc);
                                                    }
                                                    if (try self.ensureReadCounts()) |rc| {
                                                        const k_dead_after = (local_k == null) or (rc.get(local_k.?) == 1);
                                                        const cond_dead_after = rc.get(final_cond) == 1 and (mid_cond == null or rc.get(mid_cond.?) == 1);
                                                        if (k_val_opt != null and k_dead_after and cond_dead_after and has_const_set.contains(flag) and try isAcyclicJoin(self, join.id, join.body)) {
                                                            plan_opt = .{ .int_eq_switch = .{
                                                                .flag = flag,
                                                                .op = cmp.op,
                                                                .k_val = k_val_opt.?,
                                                                .true_arm = if (invert) false_arm else true_arm,
                                                                .false_arm = if (invert) true_arm else false_arm,
                                                            } };
                                                        }
                                                    }
                                                }
                                            }
                                        }
                                    }
                                }
                            }
                        }
                    }
                },
                // Kind C: `d = assign_ref(.discriminant, tag_param); switch d { ... }` (Z3 rule #156).
                .assign_ref => |ar| {
                    if (ar.op.kind == .discriminant and
                        param_len <= 8 and
                        !self.shared_join_bodies.contains(join.body) and
                        self.jumpCount(join.id) >= 2 and
                        self.jumpCount(join.id) <= 8 and
                        paramInSpan(self, join.params, ar.op.source))
                    {
                        if (self.store.getCFStmtImmediate(ar.next).* == .switch_stmt) {
                            const sw = self.store.getCFStmtImmediate(ar.next).switch_stmt;
                            const brs = self.store.getCFSwitchBranches(sw.branches);
                            const n_brs = GuardedList.borrowLen(brs);
                            if (sw.cond == ar.target and n_brs >= 1 and n_brs <= 2) {
                                try ensureMeta(self, body, &meta_ready);
                                if (try self.ensureReadCounts()) |rc| {
                                    if (rc.get(ar.target) == 1 and has_tag_set.contains(ar.op.source) and try isAcyclicJoin(self, join.id, join.body)) {
                                        var bvals: [2]u64 = .{ 0, 0 };
                                        var barms: [2]CFStmtId = .{ sw.default_branch, sw.default_branch };
                                        for (0..n_brs) |bi| {
                                            const br = GuardedList.at(brs, bi);
                                            bvals[bi] = br.value;
                                            barms[bi] = br.body;
                                        }
                                        plan_opt = .{ .disc_switch = .{
                                            .tag_param = ar.op.source,
                                            .disc_layout = self.localLayout(ar.target),
                                            .branch_vals = bvals,
                                            .branch_arms = barms,
                                            .branch_len = @intCast(n_brs),
                                            .default_arm = sw.default_branch,
                                        } };
                                    }
                                }
                            }
                        }
                    }
                },
                .init_uninitialized,
                .assign_call,
                .assign_call_erased,
                .assign_packed_erased_fn,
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
                .switch_initialized_payload,
                .str_match,
                .str_match_set,
                .join,
                .jump,
                .ret,
                .crash,
                .arena_enter,
                .arena_exit,
                => {},
            }

            const plan = plan_opt orelse continue;

            if (!structural_jumps_ready) {
                var walk = try BodyClone.ReachableStmts.initWithScratch(self.store, body, self.analysis);
                defer walk.deinit();
                while (try walk.next()) |stmt| {
                    const cf = self.store.getCFStmtImmediate(stmt);
                    if (cf.* == .jump) try structural_jumps.append(self.allocator, .{ .target = cf.jump.target, .stmt = stmt });
                }
                structural_jumps_ready = true;
            }

            const join_origin = self.store.stmtOrigin(join_stmt);
            var split_join_origin = join_origin;
            split_join_origin.kind = .range_prove;
            const retained = self.store.stmtRowOrDefault(join.extra).retained;

            switch (plan) {
                .bool_switch => |bp| {
                    const true_id = self.joins.freshJoinPoint();
                    const false_id = self.joins.freshJoinPoint();
                    const split_params = if (bp.keep_params) join.params else try self.store.addLocalSpan(&.{});
                    const false_join = try self.store.addCFStmt(.{ .join = .{
                        .id = false_id,
                        .params = split_params,
                        .body = bp.false_arm,
                        .remainder = join.remainder,
                        .extra = try self.store.addOptionalStmtRow(LIR.JoinExtra, .{ .retained = retained }),
                    } }, split_join_origin);
                    try self.store.replaceCFStmt(join_stmt, .{ .join = .{
                        .id = true_id,
                        .params = split_params,
                        .body = bp.true_arm,
                        .remainder = false_join,
                        .extra = try self.store.addOptionalStmtRow(LIR.JoinExtra, .{ .retained = retained }),
                    } }, join_origin);
                    for (structural_jumps.items) |record| {
                        if (record.target != join.id) continue;
                        if (self.store.getCFStmtImmediate(record.stmt).* != .jump or self.store.getCFStmtImmediate(record.stmt).jump.target != join.id) continue;
                        const site_origin = self.store.stmtOrigin(record.stmt);
                        var split_site_origin = site_origin;
                        split_site_origin.kind = .range_prove;
                        const true_jump = try self.store.addCFStmt(.{ .jump = .{ .target = true_id } }, split_site_origin);
                        const false_jump = try self.store.addCFStmt(.{ .jump = .{ .target = false_id } }, split_site_origin);
                        const site_branches = try self.store.addCFSwitchBranches(&.{.{ .value = 1, .body = true_jump }});
                        try self.store.replaceCFStmt(record.stmt, .{ .switch_stmt = .{
                            .cond = bp.param,
                            .branches = site_branches,
                            .default_branch = false_jump,
                            .continuation = null,
                        } }, site_origin);
                    }
                },
                .int_eq_switch => |ip| {
                    const true_id = self.joins.freshJoinPoint();
                    const false_id = self.joins.freshJoinPoint();
                    const false_join = try self.store.addCFStmt(.{ .join = .{
                        .id = false_id,
                        .params = join.params,
                        .body = ip.false_arm,
                        .remainder = join.remainder,
                        .extra = try self.store.addOptionalStmtRow(LIR.JoinExtra, .{ .retained = retained }),
                    } }, split_join_origin);
                    try self.store.replaceCFStmt(join_stmt, .{ .join = .{
                        .id = true_id,
                        .params = join.params,
                        .body = ip.true_arm,
                        .remainder = false_join,
                        .extra = try self.store.addOptionalStmtRow(LIR.JoinExtra, .{ .retained = retained }),
                    } }, join_origin);
                    const flag_layout = self.localLayout(ip.flag);
                    for (structural_jumps.items) |record| {
                        if (record.target != join.id) continue;
                        if (self.store.getCFStmtImmediate(record.stmt).* != .jump or self.store.getCFStmtImmediate(record.stmt).jump.target != join.id) continue;
                        const site_origin = self.store.stmtOrigin(record.stmt);
                        var split_site_origin = site_origin;
                        split_site_origin.kind = .range_prove;
                        const k_site = try self.hoistLocal(flag_layout);
                        const c_site = try self.hoistLocal(.bool);
                        const true_jump = try self.store.addCFStmt(.{ .jump = .{ .target = true_id } }, split_site_origin);
                        const false_jump = try self.store.addCFStmt(.{ .jump = .{ .target = false_id } }, split_site_origin);
                        const site_branches = try self.store.addCFSwitchBranches(&.{.{ .value = 1, .body = true_jump }});
                        const s_sw = try self.store.addCFStmt(.{ .switch_stmt = .{
                            .cond = c_site,
                            .branches = site_branches,
                            .default_branch = false_jump,
                            .continuation = null,
                        } }, split_site_origin);
                        const s_cmp = try self.store.addLowLevelStmt(c_site, ip.op, &.{ ip.flag, k_site }, s_sw, split_site_origin);
                        const lit_val: LIR.LiteralValue = if (ip.k_val >= std.math.minInt(i64) and ip.k_val <= std.math.maxInt(i64))
                            .{ .i64_literal = .{ .value = @intCast(ip.k_val), .layout_idx = flag_layout } }
                        else
                            .{ .i128_literal = try self.store.addStmtRow(LIR.I128Literal, .{ .value = ip.k_val, .layout_idx = flag_layout }) };
                        try self.store.replaceCFStmt(record.stmt, .{ .assign_literal = .{
                            .target = k_site,
                            .value = lit_val,
                            .next = s_cmp,
                        } }, site_origin);
                    }
                },
                .disc_switch => |dp| {
                    var arm_ids: [2]JoinPointId = undefined;
                    for (0..dp.branch_len) |bi| arm_ids[bi] = self.joins.freshJoinPoint();
                    const default_id = self.joins.freshJoinPoint();
                    var chain_rem = try self.store.addCFStmt(.{ .join = .{
                        .id = default_id,
                        .params = join.params,
                        .body = dp.default_arm,
                        .remainder = join.remainder,
                        .extra = try self.store.addOptionalStmtRow(LIR.JoinExtra, .{ .retained = retained }),
                    } }, split_join_origin);
                    if (dp.branch_len == 2) {
                        chain_rem = try self.store.addCFStmt(.{ .join = .{
                            .id = arm_ids[1],
                            .params = join.params,
                            .body = dp.branch_arms[1],
                            .remainder = chain_rem,
                            .extra = try self.store.addOptionalStmtRow(LIR.JoinExtra, .{ .retained = retained }),
                        } }, split_join_origin);
                    }
                    try self.store.replaceCFStmt(join_stmt, .{ .join = .{
                        .id = arm_ids[0],
                        .params = join.params,
                        .body = dp.branch_arms[0],
                        .remainder = chain_rem,
                        .extra = try self.store.addOptionalStmtRow(LIR.JoinExtra, .{ .retained = retained }),
                    } }, join_origin);
                    for (structural_jumps.items) |record| {
                        if (record.target != join.id) continue;
                        if (self.store.getCFStmtImmediate(record.stmt).* != .jump or self.store.getCFStmtImmediate(record.stmt).jump.target != join.id) continue;
                        const site_origin = self.store.stmtOrigin(record.stmt);
                        var split_site_origin = site_origin;
                        split_site_origin.kind = .range_prove;
                        const d_site = try self.hoistLocal(dp.disc_layout);
                        const default_jump = try self.store.addCFStmt(.{ .jump = .{ .target = default_id } }, split_site_origin);
                        var br_buf: [2]LIR.CFSwitchBranch = undefined;
                        for (0..dp.branch_len) |bi| {
                            const aj = try self.store.addCFStmt(.{ .jump = .{ .target = arm_ids[bi] } }, split_site_origin);
                            br_buf[bi] = .{ .value = dp.branch_vals[bi], .body = aj };
                        }
                        const site_branches = try self.store.addCFSwitchBranches(br_buf[0..dp.branch_len]);
                        const s_sw = try self.store.addCFStmt(.{ .switch_stmt = .{
                            .cond = d_site,
                            .branches = site_branches,
                            .default_branch = default_jump,
                            .continuation = null,
                        } }, split_site_origin);
                        try self.store.replaceCFStmt(record.stmt, .{ .assign_ref = .{
                            .target = d_site,
                            .op = .{ .kind = .discriminant, .source = dp.tag_param, .index = 0 },
                            .next = s_sw,
                        } }, site_origin);
                    }
                },
            }

            threaded += 1;
            self.rewrites += 1;
            self.invalidatePrescan();
        }
        return threaded;
    }

    fn jumpCount(self: *const Pass, id: JoinPointId) u32 {
        return self.jump_counts.get(id) orelse 0;
    }

    /// Debug-only: snapshot the deciding proof of a rewrite for independent
    /// certification at the end of the round.
    fn recordProof(self: *Pass, stmt: CFStmtId) ResourceError!void {
        if (builtin.mode != .debug) return;
        const claim = self.last_claim orelse return;
        const start: u32 = @intCast(self.proof_facts.items.len);
        try self.proof_facts.appendSlice(self.allocator, self.facts.items);
        try self.proof_records.append(self.allocator, .{
            .stmt = stmt,
            .claim = claim,
            .facts_start = start,
            .facts_len = @intCast(self.facts.items.len),
        });
    }

    /// Debug-only certification of every rewrite the round applied, using
    /// machinery independent of the prover's walk: an iterative dominator
    /// computation over the statement graph checks that the switch or
    /// statement each branch or definition fact comes from dominates the
    /// rewritten statement, and a transitive closure over the snapshot facts
    /// re-derives the claim. A failure is a compiler bug in the pass, never a
    /// property of the compiled program.
    fn certifyRound(self: *Pass, body: CFStmtId) ResourceError!void {
        if (builtin.mode != .debug) return;
        if (self.proof_records.items.len == 0) return;

        var doms = try RangeProveCertify.dominators(self.allocator, self.store, body);
        defer doms.deinit();

        for (self.proof_records.items) |record| {
            const facts = self.proof_facts.items[record.facts_start..][0..record.facts_len];
            for (facts) |fact| {
                switch (fact.origin) {
                    .branch, .definition => |origin_stmt| {
                        if (!doms.dominates(origin_stmt, record.stmt)) {
                            invariant(
                                "range_prove certification failed: fact from s{d} does not dominate rewritten s{d}",
                                .{ @backingInt(origin_stmt), @backingInt(record.stmt) },
                            );
                        }
                    },
                    .meet => {},
                }
            }
            switch (record.claim) {
                .ordering => |claim| {
                    if (!RangeProveCertify.implies(self.allocator, facts, self.nodes.items, claim.a, claim.b, claim.m)) {
                        invariant(
                            "range_prove certification failed: claim at s{d} does not follow from its facts",
                            .{@backingInt(record.stmt)},
                        );
                    }
                },
                .no_overflow => |claim| {
                    if (!doms.dominates(claim.edge_head, record.stmt) or
                        !RangeProveCertify.isFalseOverflowEdge(self.store, claim))
                    {
                        invariant(
                            "range_prove certification failed: overflow claim at s{d} does not follow from its false predicate edge",
                            .{@backingInt(record.stmt)},
                        );
                    }
                },
            }
        }
    }

    /// Debug-only: assert that skipping `prescanProc` and `threadBoolJoins`
    /// on an unchanged-CFG round keeps every prescan table identical to a fresh
    /// prescan of `proc`.
    fn debugVerifyPrescan(self: *Pass, proc: LIR.LirProcSpec) ResourceError!void {
        if (builtin.mode != .debug) return;
        var fresh = Pass.init(self.allocator);
        defer fresh.deinit();
        fresh.store = self.store;
        fresh.layouts = self.layouts;
        fresh.analysis = self.analysis;
        fresh.joins = self.joins;
        try fresh.prescanProc(proc);

        if (self.assign_counts.count() != fresh.assign_counts.count()) invariant("prescan reuse: assign_counts count mismatch", .{});
        {
            var it = fresh.assign_counts.iterator();
            while (it.next()) |kv| {
                if (self.assign_counts.get(kv.key_ptr.*) != kv.value_ptr.*) invariant("prescan reuse: assign_counts mismatch", .{});
            }
        }
        if (self.alias_of.count() != fresh.alias_of.count()) invariant("prescan reuse: alias_of count mismatch", .{});
        {
            var it = fresh.alias_of.iterator();
            while (it.next()) |kv| {
                if (self.alias_of.get(kv.key_ptr.*) != kv.value_ptr.*) invariant("prescan reuse: alias_of mismatch", .{});
            }
        }
        if (self.alias_defs.count() != fresh.alias_defs.count()) invariant("prescan reuse: alias_defs count mismatch", .{});
        {
            var it = fresh.alias_defs.iterator();
            while (it.next()) |kv| {
                if (self.alias_defs.get(kv.key_ptr.*) != kv.value_ptr.*) invariant("prescan reuse: alias_defs mismatch", .{});
            }
        }
        if (self.uninit_locals.count() != fresh.uninit_locals.count()) invariant("prescan reuse: uninit_locals count mismatch", .{});
        {
            var it = fresh.uninit_locals.iterator();
            while (it.next()) |kv| {
                if (!self.uninit_locals.contains(kv.key_ptr.*)) invariant("prescan reuse: uninit_locals mismatch", .{});
            }
        }
        if (self.def_stmts.count() != fresh.def_stmts.count()) invariant("prescan reuse: def_stmts count mismatch", .{});
        {
            var it = fresh.def_stmts.iterator();
            while (it.next()) |kv| {
                if (self.def_stmts.get(kv.key_ptr.*) != kv.value_ptr.*) invariant("prescan reuse: def_stmts mismatch", .{});
            }
        }
        if (self.pred_counts.count() != fresh.pred_counts.count()) invariant("prescan reuse: pred_counts count mismatch", .{});
        {
            var it = fresh.pred_counts.iterator();
            while (it.next()) |kv| {
                if (self.pred_counts.get(kv.key_ptr.*) != kv.value_ptr.*) invariant("prescan reuse: pred_counts mismatch", .{});
            }
        }
        if (self.jump_counts.count() != fresh.jump_counts.count()) invariant("prescan reuse: jump_counts count mismatch", .{});
        {
            var it = fresh.jump_counts.iterator();
            while (it.next()) |kv| {
                if (self.jump_counts.get(kv.key_ptr.*) != kv.value_ptr.*) invariant("prescan reuse: jump_counts mismatch", .{});
            }
        }
        if (self.join_stmts.count() != fresh.join_stmts.count()) invariant("prescan reuse: join_stmts count mismatch", .{});
        {
            var it = fresh.join_stmts.iterator();
            while (it.next()) |kv| {
                if (self.join_stmts.get(kv.key_ptr.*) != kv.value_ptr.*) invariant("prescan reuse: join_stmts mismatch", .{});
            }
        }
        if (!std.mem.eql(CFStmtId, self.joins_in_order.items, fresh.joins_in_order.items)) {
            invariant("prescan reuse: joins_in_order mismatch", .{});
        }
        if (self.body_joins.count() != fresh.body_joins.count()) invariant("prescan reuse: body_joins count mismatch", .{});
        {
            var it = fresh.body_joins.iterator();
            while (it.next()) |kv| {
                if (self.body_joins.get(kv.key_ptr.*) != kv.value_ptr.*) invariant("prescan reuse: body_joins mismatch", .{});
            }
        }
        if (self.shared_join_bodies.count() != fresh.shared_join_bodies.count()) invariant("prescan reuse: shared_join_bodies count mismatch", .{});
        {
            var it = fresh.shared_join_bodies.iterator();
            while (it.next()) |kv| {
                if (!self.shared_join_bodies.contains(kv.key_ptr.*)) invariant("prescan reuse: shared_join_bodies mismatch", .{});
            }
        }
        if (self.enclosing_join.count() != fresh.enclosing_join.count()) invariant("prescan reuse: enclosing_join count mismatch", .{});
        {
            var it = fresh.enclosing_join.iterator();
            while (it.next()) |kv| {
                if (self.enclosing_join.get(kv.key_ptr.*) != kv.value_ptr.*) invariant("prescan reuse: enclosing_join mismatch", .{});
            }
        }
        if (self.join_parent.count() != fresh.join_parent.count()) invariant("prescan reuse: join_parent count mismatch", .{});
        {
            var it = fresh.join_parent.iterator();
            while (it.next()) |kv| {
                if (self.join_parent.get(kv.key_ptr.*) != kv.value_ptr.*) invariant("prescan reuse: join_parent mismatch", .{});
            }
        }
        if (self.cycle_of.count() != fresh.cycle_of.count()) invariant("prescan reuse: cycle_of count mismatch", .{});
        {
            var it = fresh.cycle_of.iterator();
            while (it.next()) |kv| {
                if (self.cycle_of.get(kv.key_ptr.*) != kv.value_ptr.*) invariant("prescan reuse: cycle_of mismatch", .{});
            }
        }
        if (self.enclosing_loops.count() != fresh.enclosing_loops.count()) invariant("prescan reuse: enclosing_loops count mismatch", .{});
        {
            var it = fresh.enclosing_loops.iterator();
            while (it.next()) |kv| {
                if (!self.enclosing_loops.contains(kv.key_ptr.*)) invariant("prescan reuse: enclosing_loops mismatch", .{});
            }
        }
        {
            var it = fresh.back_jumps.iterator();
            while (it.next()) |kv| {
                if ((self.back_jumps.get(kv.key_ptr.*) orelse 0) != kv.value_ptr.*) invariant("prescan reuse: back_jumps mismatch", .{});
            }
            var it2 = self.back_jumps.iterator();
            while (it2.next()) |kv| {
                if ((fresh.back_jumps.get(kv.key_ptr.*) orelse 0) != kv.value_ptr.*) invariant("prescan reuse: back_jumps extra mismatch", .{});
            }
        }
        if (self.join_assigned.nodes.items.len != fresh.join_assigned.nodes.items.len) {
            invariant("prescan reuse: join_assigned count mismatch", .{});
        }
        for (fresh.join_assigned.nodes.items) |entry| {
            if (!self.join_assigned.contains(entry.primary, entry.second)) invariant("prescan reuse: join_assigned mismatch", .{});
        }
        if (self.read_counts) |*cached| {
            var fresh_reads = try BodyClone.countReachableReadsWithScratch(self.store, proc.body.get().?, self.analysis);
            defer fresh_reads.deinit();
            if (cached.counts.count() != fresh_reads.counts.count()) invariant("prescan reuse: read_counts count mismatch", .{});
            var it = fresh_reads.counts.iterator();
            while (it.next()) |kv| {
                if (cached.get(kv.key_ptr.*) != kv.value_ptr.*) invariant("prescan reuse: read_counts mismatch", .{});
            }
        }
        if (self.merge_liveness.word_count != fresh.merge_liveness.word_count) {
            invariant("prescan reuse: merge_liveness word_count mismatch", .{});
        }
        if (fresh.merge_liveness.word_count != 0) {
            for (fresh.merge_liveness.block_leaders.items) |leader| {
                var loc_it = fresh.merge_liveness.local_bit.iterator();
                while (loc_it.next()) |kv| {
                    const local = kv.key_ptr.*;
                    if (self.isLiveAtMerge(leader, local) != fresh.isLiveAtMerge(leader, local)) {
                        invariant("prescan reuse: merge_liveness mismatch at stmt {d} local {d}", .{ @backingInt(leader), @backingInt(local) });
                    }
                }
            }
        }
    }

    // Proc driver

    fn transformProc(self: *Pass, proc_id: LIR.LirProcSpecId) ResourceError!void {
        self.work = .{};
        const proc = self.store.getProcSpec(proc_id);
        const body = proc.body.get() orelse return;
        if (proc.hosted.get() != null) return;
        self.proc_body = body;

        self.freePersisted();
        self.loop_bounds.clearRetainingCapacity();
        self.progress_epoch = 0;
        self.loop_facts.clearRetainingCapacity();
        self.merge_facts.clearRetainingCapacity();
        self.merge_env.clearRetainingCapacity();
        self.hoisted_joins.clearRetainingCapacity();
        self.new_locals.clearRetainingCapacity();
        self.guard_switches.clearRetainingCapacity();
        self.guard_trials.clearRetainingCapacity();
        try self.reserveScratch();
        // Rounds run until one neither rewrites, adds to the persisted
        // state, nor defers a rewrite. Each of those is a one-way step the
        // procedure bounds: a rewrite removes a check or a Bool join, the
        // persisted lists only admit what they never held (see "Persisted
        // state lattice"), and an assumed invariant only verifies, dies, or
        // is revived once per epoch, which only those steps open.
        var persisted_size: usize = 0;
        var first = true;
        var prev_revive_only = false;
        self.testing_revived_invariants = false;
        self.invalidatePrescan();
        while (true) {
            self.work.rounds += 1;
            const need_prescan = self.prescan_dirty;
            if (builtin.mode == .debug and need_prescan and prev_revive_only) {
                invariant("revive-only test round unexpectedly dirtied prescan", .{});
            }
            self.resetRoundState(!need_prescan, prev_revive_only);
            self.testing_revived_invariants = prev_revive_only;
            var threaded: u32 = 0;
            if (need_prescan) {
                try self.prescanProc(proc);
                self.prescan_dirty = false;
                self.liveness_dirty = false;
                if (first) try self.reserveMergeStorage();
                first = false;
                // Threading restructures control flow, so a round that threads
                // stops there and the next round re-derives the graph facts.
                self.seeds_grew = false;
                threaded = try self.threadBoolJoins(body);
            } else {
                if (self.liveness_dirty) {
                    try self.buildMergeLiveness(body);
                    self.liveness_dirty = false;
                }
                try self.debugVerifyPrescan(proc);
                self.seeds_grew = false;
            }
            if (threaded != 0) {
                self.work.thread_rounds += 1;
            } else {
                try self.walkRegions(body);
                try self.certifyRound(body);
                try self.persistLoopBounds();
                const persist_grew = self.seeds_grew;
                const resolution = self.resolvePendingInvariants(persist_grew);
                if (prev_revive_only) {
                    prev_revive_only = false;
                    if (self.live_pending and self.rewrites == 0 and !persist_grew and resolution.verified == 0 and resolution.still_pending == 0) {
                        // Every revived invariant died under this unchanged
                        // fixpoint state, so the next clean round would repeat
                        // the preceding fixpoint round identically. Reuse its
                        // preserved hoist demands and settle/hoist immediately.
                        self.seeds_grew = false;
                        self.deferred_rewrites = false;
                    }
                } else if (!self.live_pending and self.rewrites == 0 and !persist_grew and !self.deferred_rewrites and resolution.revived) {
                    prev_revive_only = true;
                }
            }
            self.testing_revived_invariants = false;
            if (self.rewrites == 0 and !self.seeds_grew and !self.deferred_rewrites) {
                // The fixpoint's undecided comparisons are the ones no fact
                // in the procedure decides; guarding a loop adds a fact, so
                // the proof starts over on the guarded procedure.
                const withdrew = try self.settleGuards();
                const guarded = try self.hoistLengthTests(body);
                if (!withdrew and !guarded) break;
                self.work.restarts += 1;
                self.invalidatePrescan();
                self.freePersisted();
                self.loop_bounds.clearRetainingCapacity();
                self.loop_facts.clearRetainingCapacity();
                self.merge_facts.clearRetainingCapacity();
                self.merge_env.clearRetainingCapacity();
                self.progress_epoch = 0;
                persisted_size = 0;
                continue;
            }
            self.assertRoundProgress(&persisted_size);
        }
        if (self.new_locals.items.len == 0) return;
        const frame = self.store.getLocalSpan(self.store.getProcSpecImmediate(proc_id).frame_locals);
        var combined = std.ArrayList(LocalId).empty;
        defer combined.deinit(self.allocator);
        try combined.ensureTotalCapacityPrecise(self.allocator, GuardedList.borrowLen(frame) + self.new_locals.items.len);
        for (0..GuardedList.borrowLen(frame)) |i| combined.appendAssumeCapacity(GuardedList.at(frame, i));
        combined.appendSliceAssumeCapacity(self.new_locals.items);
        const frame_span = try self.store.addLocalSpan(combined.items);
        self.store.getProcSpecPtr(proc_id).frame_locals = frame_span;
    }

    // Hoisted length tests
    //
    // A loop that walks a list by an index it stops at some bound other
    // than the list's own length checks the index against the length on
    // every pass, because no branch in the procedure relates the bound to
    // the length. Asking once, where the loop is entered, whether the bound
    // fits the length gives the prover the branch it lacks: the loop's
    // remainder becomes a guard that makes the test and enters a copy of
    // the loop when it holds and the loop itself when it does not.
    //
    // ```text
    // join loop(params) { body }                join loop(params) { body }
    // in remainder                      =>      in join guard() {
    //                                                 if base <= len(list) + c {
    //                                                     join copy(params) { body' } in jump copy
    //                                                 } else {
    //                                                     jump loop
    //                                                 }
    //                                              } in remainder[jump loop := jump guard]
    // ```
    //
    // Before the body is copied, the statements a pass runs only after it
    // has decided to leave the loop are moved out of it into joins declared
    // around the loop and its guard (`BodyClone.shareLoopExits`), so the
    // copy is of the loop alone and both versions continue into one copy
    // of what follows it.
    //
    // The guard only branches, on a length it reads and a value it reads,
    // and the copy is the loop's body statement for statement, so the
    // procedure computes what it computed before whichever arm runs. No
    // check is removed here: the next proof rounds find the test's holding
    // edge on the copy's entry like any other branch, and remove from the
    // copy exactly the checks that edge proves.
    //
    // A loop is guarded only when the test decides a comparison on its
    // cycle that the procedure's facts leave undecided at the fixpoint:
    //
    // - The comparison needs `x <= y + m`. The facts where it stands give
    //   `x <= base + c1` and `len(list) <= y + c2`, so `base <= len(list) +
    //   (m - c1 - c2)` decides it. Difference constraints compose only
    //   along such a chain, so this is the weakest test of that base
    //   against that list which decides the comparison.
    // - `base` is a literal, or an integer local holding one value from the
    //   loop's entry to its exit. It bounds `x` through the facts of the
    //   path, which come from branches and definitions; the range of `x`'s
    //   type alone is not a base.
    // - `list` is a local holding one list from the loop's entry to its
    //   exit, or a parameter of the loop none of whose back edges passes a
    //   list the prover cannot show to be at least as long as the one the
    //   pass began with. A length that never drops keeps a lower bound it
    //   once had, which is the induction the prover's length invariants run
    //   on the copy.
    // - Both are read where the loop is entered: each is a local no
    //   statement in the loop's body defines, or a parameter of the loop,
    //   which every entry edge has written. Each is also a local the loop's
    //   cycle reads, so it is initialized and live where the guard reads
    //   it: a list a fact merely relates to the comparison, which the
    //   procedure is finished with by then, is not measured.
    // - The loop encloses no other loop and is neither a guarded loop nor a
    //   guard's copy, so the pass copies a statement at most once.
    //
    // A comparison asks for one test. Where several pairings of a base
    // with a list would each decide it, it asks for the weakest for the
    // first list that has one: a test that implies another passes for
    // fewer lists than the one it implies, and conjoining alternatives
    // would make the guard pass only when all of them do.
    //
    // A checked addition asks too. `a + b` crashes, or reports overflow,
    // on every pass because nothing bounds the sum. Where the path's facts
    // put one operand at most a literal `ceiling` (the loop's own test of
    // its counter against a literal or a length, say; a bound by a value
    // that may itself be the type's highest is no ceiling) and the other
    // at most `value + c` for a value held
    // from the loop's entry to its exit, the limit test
    // `value <= max - ceiling - c` bounds the sum by the type's highest
    // value. The guard only branches on it: the copy runs when no pass can
    // overflow, where the next rounds prove the addition exact from the
    // test's edge, and the loop as written, with its checked addition,
    // runs otherwise. An execution that overflows therefore fails the
    // test and crashes in the loop as written, at the pass and statement
    // it always did.
    //
    // A checked multiplication asks like an addition. With one operand at
    // most a literal `ceiling` of two or more and the other at most
    // `value + c`, the limit test `value <= max / ceiling - c` bounds the
    // product, and the copy's multiplication is proved from the two
    // literal bounds the facts then hold (`proveFamilyNoOverflow`). A
    // ceiling of zero or one needs no test: the product is at most the
    // other operand.
    //
    // A checked subtraction `a - b` is exact when `b <= a`, a claim like a
    // comparison's, and asks like one: for `base <= floor + c`, where
    // `base` is at or above `b` and `floor` at or below `a`. The floor may
    // be a list's length, an integer local held from the loop's entry to
    // its exit, or a literal: the least value the facts leave `a`, when
    // that is above zero. A test against a local is asked without a slack
    // above zero, since `floor + c` could pass the type's highest value;
    // the test asked then implies the one wanted.
    //
    // Tests for one loop are conjoined: the copy runs only when all hold.
    // Two checks asking for the same base against the same right side ask
    // for the tighter of their tests, which decides both.
    //
    // The rule above predicts that the copy loses a comparison; the proof
    // rounds decide. The prover's walks are bounded, so a fact the rule
    // counted on can fail to reach the comparison in a large procedure. At
    // the next fixpoint a guard whose copy holds as many ordering
    // comparisons as its loop is withdrawn (`settleGuards`), and the loop
    // is not guarded again. A hoisted test's failing edge states nothing,
    // so the loop itself is proved exactly as it was before the guard, and
    // withdrawing the guard leaves a procedure every remaining rewrite was
    // proved for.

    /// The loop a comparison at `stmt` may ask a length test of: the
    /// innermost loop whose cycle holds the statement, when that loop can
    /// be guarded.
    fn hoistLoopOf(self: *const Pass, stmt: CFStmtId) ?JoinPointId {
        const join_id = self.cycle_of.get(stmt) orelse return null;
        if (self.hoisted_joins.contains(join_id)) return null;
        if (self.enclosing_loops.contains(join_id)) return null;
        if (self.entryJumpCount(join_id) == 0) return null;
        const join_stmt = self.join_stmts.get(join_id) orelse return null;
        const join = self.store.getCFStmtImmediate(join_stmt).join;
        if (self.shared_join_bodies.contains(join.body)) return null;
        // The copy declares the loop's parameters again and nothing else.
        const extra = self.store.stmtRowOrDefault(join.extra);
        if (!extra.retained.isEmpty() or !extra.maybe_uninitialized_params.isEmpty()) return null;
        return join_id;
    }

    fn isListLocal(self: *const Pass, local: LocalId) bool {
        return self.layouts.getLayout(self.localLayout(local)).tag == .list;
    }

    fn isJoinParam(self: *const Pass, join_id: JoinPointId, local: LocalId) bool {
        const join_stmt = self.join_stmts.get(join_id) orelse return false;
        const params = self.store.getLocalSpan(self.store.getCFStmtImmediate(join_stmt).join.params);
        for (0..GuardedList.borrowLen(params)) |i| {
            if (GuardedList.at(params, i) == local) return true;
        }
        return false;
    }

    /// A back edge is being captured into loop `join_id`: note each list
    /// parameter it passes a list not proved at least as long as the one
    /// this pass through the body began with.
    fn noteCarriedLengths(self: *Pass, join_id: JoinPointId) ResourceError!void {
        if (!self.roundMayBeFixpoint()) return;
        if (self.hoisted_joins.contains(join_id) or self.enclosing_loops.contains(join_id)) return;
        const join_stmt = self.join_stmts.get(join_id) orelse return;
        const params = self.store.getLocalSpan(self.store.getCFStmtImmediate(join_stmt).join.params);
        for (0..GuardedList.borrowLen(params)) |i| {
            const param = GuardedList.at(params, i);
            if (!self.isListLocal(param)) continue;
            if (self.shrinking_params.contains(join_id, @backingInt(param))) continue;
            if (!try self.carriesLength(join_id, param)) try self.shrinking_params.put(join_id, @backingInt(param), {});
        }
    }

    fn carriesLength(self: *Pass, join_id: JoinPointId, param: LocalId) ResourceError!bool {
        const began = self.seeded_param_roots.get(join_id, @backingInt(param)) orelse return false;
        const arriving = self.lookup(param) orelse return false;
        if (self.rootOf(arriving.node) == self.rootOf(began)) return true;
        const began_len = self.len_terms.get(self.rootOf(began)) orelse return false;
        const arriving_len = self.len_terms.get(self.rootOf(arriving.node)) orelse return false;
        const assumed = self.proof_assumed;
        defer self.proof_assumed = assumed;
        return try self.proveLe(began_len, arriving_len, 0) and self.query_used == 0;
    }

    /// Record which locals the statements in loop `join_id`'s body define,
    /// and which the statements on its cycle read. The loop encloses no
    /// other loop, so its cycle is the statements whose innermost cycle is
    /// its own.
    fn ensureBodyLocals(self: *Pass, join_id: JoinPointId) ResourceError!void {
        if ((try self.body_locals_ready.getOrPut(join_id)).found_existing) return;
        const join_stmt = self.join_stmts.get(join_id) orelse return;
        const body = self.store.getCFStmtImmediate(join_stmt).join.body;
        {
            var defs = try BodyClone.countReachableDefsWithScratch(self.store, body, self.analysis);
            defer defs.deinit();
            var it = defs.counts.iterator();
            while (it.next()) |entry| {
                if (entry.value_ptr.* != 0) try self.body_defined.put(entry.key_ptr.*, @backingInt(join_id), {});
            }
        }
        const CycleReads = struct {
            pass: *Pass,
            join: u32,
            failure: ?ResourceError = null,

            fn note(reads: *@This(), local: LocalId) void {
                reads.pass.cycle_read.put(local, reads.join, {}) catch |err| {
                    reads.failure = err;
                };
            }
        };
        var reads = CycleReads{ .pass = self, .join = @backingInt(join_id) };
        var walk = try BodyClone.ReachableStmts.initWithScratch(self.store, body, self.analysis);
        defer walk.deinit();
        while (try walk.next()) |stmt| {
            const innermost = self.cycle_of.get(stmt) orelse continue;
            if (innermost != join_id) continue;
            BodyClone.forEachStmtRead(self.store, self.store.getCFStmt(stmt), &reads, CycleReads.note);
            if (reads.failure) |err| return err;
        }
    }

    /// A local that, read where loop `join_id` is entered, holds the value
    /// `local` holds wherever the loop's cycle reads it; null when there is
    /// none. A local nothing in the body defines is its own answer, as is a
    /// parameter the loop never assigns. A single-assignment alias defined
    /// in the body reads its source during the pass, so the source answers
    /// for it.
    ///
    /// The answer is a local the loop's cycle reads. LIR initializes a
    /// local on every path to a read, and every entry reaches the cycle, so
    /// the local is initialized at every entry. It is also live there, so a
    /// read at the entry does not keep its value alive past a use that
    /// would otherwise have been its last.
    fn loopEntryLocal(self: *Pass, join_id: JoinPointId, local: LocalId) ResourceError!?LocalId {
        try self.ensureBodyLocals(join_id);
        var current = local;
        var steps: usize = 0;
        while (self.body_defined.contains(current, @backingInt(join_id))) : (steps += 1) {
            if (self.isJoinParam(join_id, current)) {
                if (self.joinAssigns(join_id, current)) return null;
                break;
            }
            if (steps == self.alias_of.count() or !self.isSingleAssign(current)) return null;
            current = self.alias_of.get(current) orelse return null;
        }
        if (!self.cycle_read.contains(current, @backingInt(join_id))) return null;
        // A local behind an initialization condition, or one whose value
        // needs a descriptor, is not the guard's to read.
        if (self.uninit_locals.contains(current)) return null;
        if (self.store.getLocal(current).dyn != null) return null;
        return current;
    }

    /// Whether the list `local` holds on the current path has length term
    /// `term`.
    fn measures(self: *const Pass, local: LocalId, term: NodeId) bool {
        const binding = self.lookup(local) orelse return false;
        const have = self.len_terms.get(self.rootOf(binding.node)) orelse return false;
        return have == term;
    }

    /// Whether `local` holds exactly `root`'s value on the current path.
    fn holdsExactly(self: *const Pass, local: LocalId, root: NodeId) bool {
        const binding = self.lookup(local) orelse return false;
        const node = self.nodes.items[binding.node];
        return node.root == root and node.off_lo == 0 and node.off_hi == 0;
    }

    /// The list whose length `root` is throughout loop `join_id`, when the
    /// loop's entry can measure it.
    fn hoistLengthOf(self: *Pass, join_id: JoinPointId, root: NodeId) ResourceError!?struct { list: LocalId, carried: bool } {
        if (self.dyn_len_terms.contains(root)) return null;
        // The names the term goes by: the local it was last read from, and
        // the local it was first read from.
        const names = [_]?LocalId{ self.len_readers.get(root), self.getLenRoot(root), self.getPathLenRoot(root) };
        for (names) |name| {
            const local = name orelse continue;
            if (!self.measures(local, root)) continue;
            if (try self.loopEntryLocal(join_id, local)) |entry| return .{ .list = entry, .carried = false };
        }
        // The length of the list a parameter held when this pass began.
        const join_stmt = self.join_stmts.get(join_id) orelse return null;
        const params = self.store.getLocalSpan(self.store.getCFStmtImmediate(join_stmt).join.params);
        for (0..GuardedList.borrowLen(params)) |i| {
            const param = GuardedList.at(params, i);
            if (!self.isListLocal(param)) continue;
            const began = self.seeded_param_roots.get(join_id, @backingInt(param)) orelse continue;
            const term = self.len_terms.get(self.rootOf(began)) orelse continue;
            if (term != root) continue;
            try self.ensureBodyLocals(join_id);
            if (!self.cycle_read.contains(param, @backingInt(join_id))) return null;
            if (self.uninit_locals.contains(param) or self.store.getLocal(param).dyn != null) return null;
            return .{ .list = param, .carried = self.joinAssigns(join_id, param) };
        }
        return null;
    }

    /// The integer local whose value `root` is throughout loop `join_id`,
    /// when the loop's entry can read it.
    fn hoistValueOf(self: *Pass, join_id: JoinPointId, root: NodeId) ResourceError!?LocalId {
        const names = [_]?LocalId{ self.exact_ints.get(root), self.getValueRoot(root), self.getPathValueRoot(root) };
        for (names) |name| {
            const local = name orelse continue;
            if (!self.holdsExactly(local, root)) continue;
            if (try self.loopEntryLocal(join_id, local)) |entry| return entry;
        }
        const join_stmt = self.join_stmts.get(join_id) orelse return null;
        const params = self.store.getLocalSpan(self.store.getCFStmtImmediate(join_stmt).join.params);
        for (0..GuardedList.borrowLen(params)) |i| {
            const param = GuardedList.at(params, i);
            if (!self.holdsExactly(param, root)) continue;
            if (try self.loopEntryLocal(join_id, param)) |entry| return entry;
        }
        return null;
    }

    /// Whether this round can still be the one whose demands are used.
    /// Demands are read only at the fixpoint, which is a round that
    /// rewrites nothing, defers nothing and seeds no assumption, so a round
    /// that has already done one of those need not look for tests.
    fn roundMayBeFixpoint(self: *const Pass) bool {
        return self.rewrites == 0 and !self.deferred_rewrites and !self.live_pending and !self.testing_revived_invariants;
    }

    /// Checked arithmetic no fact proves exact: ask for the test that
    /// would. `a + b` fits its type when `a` is at most a literal `ceiling`
    /// and `b` at most `max - ceiling`, so with a literal bound on one
    /// operand from the path's facts, the test bounds a loop-invariant
    /// value at or above the other.
    ///
    /// A checked multiplication asks the same way: `a * b` fits when `a`
    /// is at most `ceiling` and `b` at most `max / ceiling`. A ceiling of
    /// zero or one needs no test, since the product is then at most `b`.
    ///
    /// A checked subtraction `a - b` is exact when `b <= a`, which is a
    /// claim like a comparison's. It asks for the test of a loop-invariant
    /// value at or above `b` against one at or below `a`.
    fn noteOverflowDemand(self: *Pass, stmt: CFStmtId, operation: CheckedArithmetic.Operation, lhs: NodeId, rhs: NodeId, max: i128) ResourceError!void {
        if (!self.roundMayBeFixpoint()) return;
        const join_id = self.hoistLoopOf(stmt) orelse return;
        const used = self.query_used;
        defer self.query_used = used;
        switch (operation) {
            .add, .mul => {
                if (try self.noteCeilingDemand(join_id, operation, lhs, rhs, max)) return;
                _ = try self.noteCeilingDemand(join_id, operation, rhs, lhs, max);
            },
            .sub => _ = try self.noteClaimDemand(join_id, rhs, lhs, 0, .values),
        }
    }

    /// Ask for the limit test that keeps `bounded + other` or
    /// `bounded * other` within `max`, with `bounded` the operand the facts
    /// give a literal ceiling. Returns whether one was asked for.
    fn noteCeilingDemand(self: *Pass, join_id: JoinPointId, operation: CheckedArithmetic.Operation, bounded_id: NodeId, other_id: NodeId, max: i128) ResourceError!bool {
        const bounded = self.nodes.items[bounded_id];
        self.work.demand_walks += 1;
        try self.relaxFresh(bounded.root, .forward);
        // The ceiling comes from a value whose own range ends below the
        // type's highest value: a literal, a length, a masked or narrower
        // value. A bound by a value that can itself be the highest value
        // says only that the operand is not, which leaves a limit almost
        // no step passes.
        var ceiling: i128 = max;
        {
            for (self.query_reached.items) |root_id| {
                const acc = self.query_best.get(root_id).?;
                const hi = self.nodes.items[root_id].hi;
                if (hi >= max) continue;
                ceiling = @min(ceiling, clampSlack(hi + acc.c + bounded.off_hi));
            }
        }
        if (ceiling < 0 or ceiling >= max) return false;
        const room: i128 = switch (operation) {
            .add => max - ceiling,
            .mul => if (ceiling < 2) return false else @divFloor(max, ceiling),
            .sub => unreachable, // noteOverflowDemand asks a ceiling demand only of sums and products
        };

        // Loop-invariant values at or above the other operand:
        // `other <= value(root) + c`.
        const other = self.nodes.items[other_id];
        var values: [hoist_term_cap]HoistValue = undefined;
        var values_len: usize = 0;
        self.work.demand_walks += 1;
        try self.relaxFresh(other.root, .forward);
        {
            for (self.query_reached.items) |root_id| {
                const acc = self.query_best.get(root_id).?;
                const root = self.nodes.items[root_id];
                if (root.lo == root.hi) continue;
                const value_base: HoistBase = value_base: {
                    if (try self.hoistValueOf(join_id, root_id)) |local| break :value_base .{ .local = local };
                    const term = (try self.hoistLengthOf(join_id, root_id)) orelse continue;
                    if (term.carried) continue;
                    break :value_base .{ .length = term.list };
                };
                const found: HoistValue = .{ .base = value_base, .root = root_id, .c = acc.c + other.off_hi };
                for (values[0..values_len]) |*have| {
                    if (std.meta.eql(have.base, found.base)) {
                        if (found.c < have.c) have.* = found;
                        break;
                    }
                } else if (values_len < hoist_term_cap) {
                    values[values_len] = found;
                    values_len += 1;
                }
            }
        }
        std.mem.sortUnstable(HoistValue, values[0..values_len], {}, hoistValueBefore);
        // A value's test is `value + c <= room`. One test implies
        // another when the other's value and slack are at most its own;
        // the operation asks for the weakest, the first of those that
        // imply each other.
        for (values[0..values_len], 0..) |candidate, index| {
            var weakest = true;
            for (values[0..values_len], 0..) |alternative, alternative_index| {
                if (alternative_index == index) continue;
                if (!try self.proveLeQuery(alternative.root, candidate.root, candidate.c - alternative.c)) continue;
                if (alternative_index < index or !try self.proveLeQuery(candidate.root, alternative.root, alternative.c - candidate.c)) {
                    weakest = false;
                    break;
                }
            }
            if (!weakest) continue;
            const limit = room - candidate.c;
            // A limit the value's own range already exceeds admits no
            // entry.
            if (self.nodes.items[candidate.root].lo > limit) continue;
            if (try self.addHoistDemand(.{
                .join = join_id,
                .against = .limit,
                .base = candidate.base,
                .c = limit,
            })) return true;
        }
        return false;
    }

    /// An ordering comparison no fact decides: collect the length tests
    /// that would decide it either way.
    fn noteHoistDemands(self: *Pass, stmt: CFStmtId, op: PredOp, a: NodeId, b: NodeId) ResourceError!void {
        // A comparison's test compares against a length, and a procedure
        // that has measured none has none to compare against.
        if (!self.roundMayBeFixpoint() or self.len_terms.count() == 0) return;
        const join_id = self.hoistLoopOf(stmt) orelse return;
        self.work.demand_queries += 1;
        // The claim that makes the comparison hold, then the one that makes
        // it fail, each as `x <= y + m`.
        const claims: [2]struct { x: NodeId, y: NodeId, m: i128 } = switch (op) {
            .lt => .{ .{ .x = a, .y = b, .m = -1 }, .{ .x = b, .y = a, .m = 0 } },
            .lte => .{ .{ .x = a, .y = b, .m = 0 }, .{ .x = b, .y = a, .m = -1 } },
            .gt => .{ .{ .x = b, .y = a, .m = -1 }, .{ .x = a, .y = b, .m = 0 } },
            .gte => .{ .{ .x = b, .y = a, .m = 0 }, .{ .x = a, .y = b, .m = -1 } },
            .eq, .ne => return,
        };
        const used = self.query_used;
        defer self.query_used = used;
        // One test per comparison: either outcome decides it.
        for (claims) |claim| {
            if (try self.noteClaimDemand(join_id, claim.x, claim.y, claim.m, .lengths)) break;
        }
    }

    /// What may stand on the right of a claim's test: only a list's length,
    /// or any value the path's facts put at or below the claim's right
    /// side (a length, an integer local, a literal).
    const ClaimFloors = enum { lengths, values };

    /// Keep `found` among `floors`, one per thing compared against: the
    /// one that puts the claim's right side highest.
    fn keepFloor(self: *const Pass, floors: *[hoist_term_cap]HoistFloor, len: *usize, found: HoistFloor) void {
        for (floors[0..len.*]) |*have| {
            if (!std.meta.eql(have.against, found.against)) continue;
            const closer = switch (found.against) {
                .limit => found.c - self.nodes.items[found.root].lo < have.c - self.nodes.items[have.root].lo,
                .length, .value => found.c < have.c,
            };
            if (closer) have.* = found;
            return;
        }
        if (len.* == hoist_term_cap) return;
        floors[len.*] = found;
        len.* += 1;
    }

    /// Ask for the one test that makes `x <= y + m` hold, if a test of
    /// `floors` can. Returns whether one was asked for.
    fn noteClaimDemand(self: *Pass, join_id: JoinPointId, x_id: NodeId, y_id: NodeId, m: i128, floors: ClaimFloors) ResourceError!bool {
        // Floors at or below `y`: `root <= y.root + c` puts the root at
        // most `c - y.off_lo` above `y`.
        self.work.demand_walks += 1;
        const y = self.nodes.items[y_id];
        var lengths: [hoist_term_cap]HoistFloor = undefined;
        var lengths_len: usize = 0;
        try self.relaxFresh(y.root, .backward);
        {
            for (self.query_reached.items) |root| {
                const acc = self.query_best.get(root).?;
                const c = acc.c - y.off_lo;
                switch (floors) {
                    .lengths => {},
                    .values => {
                        // A value's least value, less its distance above
                        // `y`, is a literal at or below `y`, which folds
                        // into the slack. Zero is at or below everything
                        // and says nothing.
                        if (self.nodes.items[root].lo - c > 0) self.keepFloor(&lengths, &lengths_len, .{ .against = .limit, .root = root, .c = c });
                        if (self.nodes.items[root].lo == self.nodes.items[root].hi) continue;
                        if (try self.hoistValueOf(join_id, root)) |local| {
                            self.keepFloor(&lengths, &lengths_len, .{ .against = .{ .value = local }, .root = root, .c = c });
                            continue;
                        }
                    },
                }
                const term = (try self.hoistLengthOf(join_id, root)) orelse continue;
                self.keepFloor(&lengths, &lengths_len, .{ .against = .{ .length = .{ .list = term.list, .carried = term.carried } }, .root = root, .c = c });
            }
        }
        if (lengths_len == 0) return false;

        // Values at or above `x`: `x.root <= root + c` puts `x` at most
        // `c + x.off_hi` above the value. A literal's value folds into the
        // slack, so every literal is the one constant base.
        const x = self.nodes.items[x_id];
        var values: [hoist_term_cap]HoistValue = undefined;
        var values_len: usize = 0;
        self.work.demand_walks += 1;
        try self.relaxFresh(x.root, .forward);
        {
            for (self.query_reached.items) |root_id| {
                const acc = self.query_best.get(root_id).?;
                const root = self.nodes.items[root_id];
                const c = acc.c + x.off_hi;
                const base: HoistBase = base: {
                    if (root.lo == root.hi) break :base .constant;
                    if (try self.hoistValueOf(join_id, root_id)) |local| break :base .{ .local = local };
                    const term = (try self.hoistLengthOf(join_id, root_id)) orelse continue;
                    if (term.carried) continue;
                    break :base .{ .length = term.list };
                };
                const found: HoistValue = .{ .base = base, .root = root_id, .c = c };
                for (values[0..values_len]) |*have| {
                    if (std.meta.eql(have.base, found.base)) {
                        if (self.nodes.items[found.root].lo + found.c < self.nodes.items[have.root].lo + have.c) have.* = found;
                        break;
                    }
                } else if (values_len < hoist_term_cap) {
                    values[values_len] = found;
                    values_len += 1;
                }
            }
        }

        // Any one pairing of a floor with a value decides the claim, so
        // the claim asks for one: the first floor, in the order of
        // `hoistFloorBefore`, that has a test worth asking, and for that
        // floor the weakest test, since a test that implies another holds
        // for fewer entries than the one it implies.
        std.mem.sortUnstable(HoistFloor, lengths[0..lengths_len], {}, hoistFloorBefore);
        std.mem.sortUnstable(HoistValue, values[0..values_len], {}, hoistValueBefore);
        for (lengths[0..lengths_len]) |length| {
            // `value(value.root) <= value(length.root) + c` is a value's
            // test. One both of whose sides are the same value is decided
            // already, as is one the path's facts refute: a pass that
            // reaches this comparison then never runs in the copy.
            var tests: [hoist_term_cap]HoistValue = undefined;
            var tests_len: usize = 0;
            for (values[0..values_len]) |value| {
                if (value.root == length.root) continue;
                // Two literals have nothing to test.
                if (value.base == .constant and length.against == .limit) continue;
                const c = clampSlack(m - value.c - length.c);
                if (try self.proveLeQuery(length.root, value.root, -c - 1)) continue;
                // A limit the value's own range already exceeds admits no
                // entry.
                if (length.against == .limit and self.nodes.items[value.root].lo > c + self.nodes.items[length.root].lo) continue;
                tests[tests_len] = .{ .base = value.base, .root = value.root, .c = c };
                tests_len += 1;
            }
            // A test `i` implies a test `j` when `j`'s value is at most
            // `i`'s shifted by the difference of their slacks. Among tests
            // that imply each other the first stands.
            for (tests[0..tests_len], 0..) |candidate, index| {
                var weakest = true;
                for (tests[0..tests_len], 0..) |other, other_index| {
                    if (other_index == index) continue;
                    if (!try self.proveLeQuery(other.root, candidate.root, other.c - candidate.c)) continue;
                    if (other_index < index or !try self.proveLeQuery(candidate.root, other.root, candidate.c - other.c)) {
                        weakest = false;
                        break;
                    }
                }
                if (!weakest) continue;
                // A literal on either side folds its value into the slack.
                var slack = candidate.c;
                if (candidate.base == .constant) slack -= self.nodes.items[candidate.root].lo;
                if (length.against == .limit) slack += self.nodes.items[length.root].lo;
                if (try self.addHoistDemand(.{
                    .join = join_id,
                    .against = length.against,
                    .base = candidate.base,
                    .c = slack,
                })) return true;
            }
        }
        return false;
    }

    fn hoistFloorBefore(_: void, a: HoistFloor, b: HoistFloor) bool {
        return hoistAgainstOrder(a.against) < hoistAgainstOrder(b.against);
    }

    /// Integer locals, then lengths the loop leaves alone, then lengths it
    /// carries, each by local, then a literal: a comparison the program
    /// wrote against a value says more than the least that value can be.
    fn hoistAgainstOrder(against: HoistAgainst) u64 {
        return switch (against) {
            .value => |local| @backingInt(local),
            .length => |length| (@as(u64, if (length.carried) 2 else 1) << 32) + @backingInt(length.list),
            .limit => @as(u64, 3) << 32,
        };
    }

    fn hoistValueBefore(_: void, a: HoistValue, b: HoistValue) bool {
        return hoistBaseOrder(a.base) < hoistBaseOrder(b.base);
    }

    /// Record a test a comparison asks for. Returns whether the test is one
    /// a guard can make.
    fn addHoistDemand(self: *Pass, asked: HoistDemand) ResourceError!bool {
        var demand = asked;
        switch (demand.against) {
            .limit => {},
            .length => {},
            .value => |local| {
                switch (self.localLayout(local)) {
                    .u8, .u16, .u32, .u64 => {},
                    .bool, .str, .i8, .i16, .i32, .i64, .u128, .i128, .f32, .f64, .dec, .opaque_ptr, .zst, .u8x16, .i8x16, .u16x8, .i16x8, .u32x4, .i32x4, .u64x2, .i64x2, .f32x4, .f64x2 => return false,
                    _ => return false,
                }
                // `value + c` could pass the type's highest value for a
                // slack above zero, so the test asked is the one without
                // it, which implies the one wanted.
                demand.c = @min(demand.c, 0);
            },
        }
        if (demand.against == .limit) {
            // A limit below zero admits nothing, and the base is compared
            // as a `U64`.
            if (std.math.cast(u64, demand.c) == null) return false;
            switch (demand.base) {
                .constant => return false,
                .local => |local| switch (self.localLayout(local)) {
                    .u8, .u16, .u32, .u64 => {},
                    .bool, .str, .i8, .i16, .i32, .i64, .u128, .i128, .f32, .f64, .dec, .opaque_ptr, .zst, .u8x16, .i8x16, .u16x8, .i16x8, .u32x4, .i32x4, .u64x2, .i64x2, .f32x4, .f64x2 => return false,
                    _ => return false,
                },
                .length => {},
            }
        } else switch (demand.base) {
            // A length of zero or less is no test, and no list is `2^63`
            // long.
            .constant => if (demand.c >= 0 or -demand.c > std.math.maxInt(i64)) return false,
            .local => |local| {
                if (demand.c > hoist_offset_cap or -demand.c > hoist_offset_cap) return false;
                switch (self.localLayout(local)) {
                    .u8, .u16, .u32, .u64 => {},
                    .bool, .str, .i8, .i16, .i32, .i64, .u128, .i128, .f32, .f64, .dec, .opaque_ptr, .zst, .u8x16, .i8x16, .u16x8, .i16x8, .u32x4, .i32x4, .u64x2, .i64x2, .f32x4, .f64x2 => return false,
                    _ => return false,
                }
            },
            .length => if (demand.c > hoist_offset_cap or -demand.c > hoist_offset_cap) return false,
        }
        for (self.hoist_demands.items) |*have| {
            if (have.join == demand.join and std.meta.eql(have.against, demand.against) and std.meta.eql(have.base, demand.base)) {
                have.c = @min(have.c, demand.c);
                return true;
            }
        }
        if (self.hoist_demands.items.len == hoist_demand_cap) return false;
        try self.hoist_demands.append(self.allocator, demand);
        return true;
    }

    fn hoistBaseOrder(base: HoistBase) u64 {
        return switch (base) {
            .constant => 0,
            .local => |local| (@as(u64, @backingInt(local)) << 1) + 1,
            .length => |list| (@as(u64, @backingInt(list)) << 1) + 2,
        };
    }

    fn hoistDemandBefore(_: void, a: HoistDemand, b: HoistDemand) bool {
        if (a.join != b.join) return @backingInt(a.join) < @backingInt(b.join);
        const a_against = hoistAgainstOrder(a.against);
        const b_against = hoistAgainstOrder(b.against);
        if (a_against != b_against) return a_against < b_against;
        return hoistBaseOrder(a.base) < hoistBaseOrder(b.base);
    }

    /// Guard every loop the round's demands qualify. Returns whether any
    /// loop was guarded.
    fn hoistLengthTests(self: *Pass, proc_body: CFStmtId) ResourceError!bool {
        // A carried list some back edge may shorten keeps no bound.
        var kept: usize = 0;
        for (self.hoist_demands.items) |demand| {
            switch (demand.against) {
                .length => |length| if (length.carried and self.shrinking_params.contains(demand.join, @backingInt(length.list))) continue,
                .limit, .value => {},
            }
            self.hoist_demands.items[kept] = demand;
            kept += 1;
        }
        self.hoist_demands.shrinkRetainingCapacity(kept);
        if (kept == 0) return false;
        // One demand per (loop, right side, base), so the order is total.
        std.mem.sortUnstable(HoistDemand, self.hoist_demands.items, {}, hoistDemandBefore);
        var start: usize = 0;
        while (start < kept) {
            var end = start + 1;
            while (end < kept and self.hoist_demands.items[end].join == self.hoist_demands.items[start].join) end += 1;
            try self.guardLoop(proc_body, self.hoist_demands.items[start..end]);
            start = end;
        }
        self.hoist_demands.clearRetainingCapacity();
        return true;
    }

    fn hoistLocal(self: *Pass, layout_idx: layout_mod.Idx) ResourceError!LocalId {
        const local = try self.store.addLocal(.{ .layout_idx = layout_idx });
        try self.new_locals.append(self.allocator, local);
        return local;
    }

    fn hoistLiteral(self: *Pass, target: LocalId, value: i128, next: CFStmtId, origin: LIR.StmtOrigin) ResourceError!CFStmtId {
        return try self.store.addCFStmt(.{ .assign_literal = .{
            .target = target,
            .value = .{ .i128_literal = try self.store.addStmtRow(LIR.I128Literal, .{ .value = value, .layout_idx = .u64 }) },
            .next = next,
        } }, origin);
    }

    fn hoistSwitch(self: *Pass, cond: LocalId, holds: CFStmtId, loop_id: JoinPointId, origin: LIR.StmtOrigin) ResourceError!CFStmtId {
        const fails = try self.store.addCFStmt(.{ .jump = .{ .target = loop_id } }, origin);
        const branches = try self.store.addCFSwitchBranches(&.{.{ .value = 1, .body = holds }});
        const test_switch = try self.store.addCFStmt(.{ .switch_stmt = .{
            .cond = cond,
            .branches = branches,
            .default_branch = fails,
            .continuation = null,
        } }, origin);
        try self.guard_switches.put(test_switch, {});
        return test_switch;
    }

    /// A test's base as a `U64` local, and the statement that makes it one;
    /// null for a literal base.
    const HoistWide = struct { local: LocalId, op: ?LIR.LowLevel, source: LocalId };

    fn hoistWide(self: *Pass, base: HoistBase) ResourceError!?HoistWide {
        return switch (base) {
            .constant => null,
            .local => |local| switch (self.localLayout(local)) {
                .u8 => .{ .local = try self.hoistLocal(.u64), .op = .u8_to_u64, .source = local },
                .u16 => .{ .local = try self.hoistLocal(.u64), .op = .u16_to_u64, .source = local },
                .u32 => .{ .local = try self.hoistLocal(.u64), .op = .u32_to_u64, .source = local },
                .u64 => .{ .local = local, .op = null, .source = local },
                .bool, .str, .i8, .i16, .i32, .i64, .u128, .i128, .f32, .f64, .dec, .opaque_ptr, .zst, .u8x16, .i8x16, .u16x8, .i16x8, .u32x4, .i32x4, .u64x2, .i64x2, .f32x4, .f64x2 => unreachable, // addHoistDemand admits only unsigned bases up to 64 bits
                _ => unreachable, // addHoistDemand admits only unsigned bases up to 64 bits
            },
            .length => |list| .{ .local = try self.hoistLocal(.u64), .op = .list_len, .source = list },
        };
    }

    /// The statements of one limit test: continue at `holds` when
    /// `base <= c` and enter the loop itself otherwise.
    fn emitLimitTest(self: *Pass, test_demand: HoistDemand, holds: CFStmtId, origin: LIR.StmtOrigin) ResourceError!CFStmtId {
        const fits = try self.hoistLocal(.bool);
        const limit = try self.hoistLocal(.u64);
        const wide = (try self.hoistWide(test_demand.base)) orelse unreachable; // addHoistDemand admits no literal base for a limit test
        var head = try self.hoistSwitch(fits, holds, test_demand.join, origin);
        head = try self.store.addLowLevelStmt(fits, .num_is_lte, &.{ wide.local, limit }, head, origin);
        head = try self.hoistLiteral(limit, test_demand.c, head, origin);
        if (wide.op) |op| head = try self.store.addLowLevelStmt(wide.local, op, &.{wide.source}, head, origin);
        return head;
    }

    /// The statements of one test: continue at `holds` when the test holds
    /// and enter the loop itself otherwise. Against a length or a value the
    /// test is `base <= right + c`, with `right` read into `len`.
    fn emitLengthTest(self: *Pass, test_demand: HoistDemand, holds: CFStmtId, origin: LIR.StmtOrigin) ResourceError!CFStmtId {
        const right: HoistWide = switch (test_demand.against) {
            .limit => return self.emitLimitTest(test_demand, holds, origin),
            .length => |length| .{ .local = try self.hoistLocal(.u64), .op = .list_len, .source = length.list },
            .value => |local| (try self.hoistWide(.{ .local = local })) orelse unreachable, // a local base always has a `U64` form
        };
        const len = right.local;
        const fits = try self.hoistLocal(.bool);
        var head = try self.hoistSwitch(fits, holds, test_demand.join, origin);
        const wide = try self.hoistWide(test_demand.base);
        if (wide) |base| {
            if (test_demand.c == 0) {
                head = try self.store.addLowLevelStmt(fits, .num_is_lte, &.{ base.local, len }, head, origin);
            } else if (test_demand.c > 0) {
                // `base <= len + c`: only a length has a slack above zero,
                // a length is below `2^63`, and `c` is small, so the sum
                // is exact.
                const slack = try self.hoistLocal(.u64);
                const reach = try self.hoistLocal(.u64);
                head = try self.store.addLowLevelStmt(fits, .num_is_lte, &.{ base.local, reach }, head, origin);
                head = try self.store.addLowLevelStmt(reach, .num_int_add_wrap, &.{ len, slack }, head, origin);
                head = try self.hoistLiteral(slack, test_demand.c, head, origin);
            } else {
                // `base + n <= len`: `n <= len` is tested first, so
                // `len - n` is exact.
                const margin = try self.hoistLocal(.u64);
                const room = try self.hoistLocal(.u64);
                const has_margin = try self.hoistLocal(.bool);
                head = try self.store.addLowLevelStmt(fits, .num_is_lte, &.{ base.local, room }, head, origin);
                head = try self.store.addLowLevelStmt(room, .num_int_sub_wrap, &.{ len, margin }, head, origin);
                head = try self.hoistSwitch(has_margin, head, test_demand.join, origin);
                head = try self.store.addLowLevelStmt(has_margin, .num_is_lte, &.{ margin, len }, head, origin);
                head = try self.hoistLiteral(margin, -test_demand.c, head, origin);
            }
            if (base.op) |op| head = try self.store.addLowLevelStmt(base.local, op, &.{base.source}, head, origin);
        } else {
            const least = try self.hoistLocal(.u64);
            head = try self.store.addLowLevelStmt(fits, .num_is_lte, &.{ least, len }, head, origin);
            head = try self.hoistLiteral(least, -test_demand.c, head, origin);
        }
        if (right.op) |op| head = try self.store.addLowLevelStmt(len, op, &.{right.source}, head, origin);
        return head;
    }

    /// Guard one loop with `tests`, all of which name it: see "Hoisted
    /// length tests".
    fn guardLoop(self: *Pass, proc_body: CFStmtId, tests: []const HoistDemand) ResourceError!void {
        const loop_id = tests[0].join;
        const join_stmt = self.join_stmts.get(loop_id).?;
        const join = self.store.getCFStmtImmediate(join_stmt).join;
        var origin = self.store.stmtOrigin(join_stmt);
        origin.kind = .range_prove;

        // What the loop runs only after it has exited stays out of the copy:
        // both versions continue into the same statements.
        var exits = std.ArrayList(BodyClone.LoopExit).empty;
        defer exits.deinit(self.allocator);
        try BodyClone.shareLoopExits(self.store, join, proc_body, &self.joins.next_join_point, self.analysis, self.allocator, &exits, &self.new_locals, .range_prove);

        const copy_id = self.joins.freshJoinPoint();
        const guard_id = self.joins.freshJoinPoint();
        const copy_stmt = try BodyClone.cloneLoop(self.store, join, copy_id, proc_body, &self.joins.next_join_point, self.analysis, self.allocator, &self.new_locals, exits.items, origin);
        var head = copy_stmt;
        var index = tests.len;
        while (index > 0) {
            index -= 1;
            head = try self.emitLengthTest(tests[index], head, origin);
        }

        // Every jump to the loop from its remainder is an entry.
        self.scratch.clearRetainingCapacity();
        {
            var walk = try BodyClone.ReachableStmts.initWithScratch(self.store, join.remainder, self.analysis);
            defer walk.deinit();
            while (try walk.next()) |stmt| {
                const cf = self.store.getCFStmtImmediate(stmt);
                if (cf.* == .jump and cf.jump.target == loop_id) try self.scratch.append(self.allocator, stmt);
            }
        }
        for (self.scratch.items) |stmt| self.store.getCFStmtPtr(stmt).jump.target = guard_id;
        self.scratch.clearRetainingCapacity();

        const guard = try self.store.addCFStmt(.{ .join = .{
            .id = guard_id,
            .params = try self.store.addLocalSpan(&.{}),
            .body = head,
            .remainder = join.remainder,
        } }, origin);
        // The exits are declared around the loop and its guard, so the loop
        // moves under them and the outermost declaration takes its place.
        var loop_stmt = join_stmt;
        if (exits.items.len == 0) {
            self.store.getCFStmtPtr(join_stmt).join.remainder = guard;
        } else {
            var guarded = join;
            guarded.remainder = guard;
            loop_stmt = try self.store.addCFStmt(.{ .join = guarded }, self.store.stmtOrigin(join_stmt));
            const outermost = exits.items[exits.items.len - 1];
            const inner = try BodyClone.declareLoopExits(self.store, exits.items[0 .. exits.items.len - 1], loop_stmt, origin);
            try self.store.replaceCFStmt(join_stmt, .{ .join = .{
                .id = outermost.id,
                .params = outermost.params,
                .body = outermost.body,
                .remainder = inner,
            } }, origin);
        }
        self.work.guards += 1;
        try self.hoisted_joins.put(loop_id, {});
        try self.hoisted_joins.put(copy_id, {});
        try self.guard_trials.append(self.allocator, .{
            .loop_id = loop_id,
            .guard_id = guard_id,
            .loop_stmt = loop_stmt,
            .copy_stmt = copy_stmt,
            .remainder = join.remainder,
        });
    }

    /// The checks left in a loop body: its ordering comparisons, and the
    /// additions, subtractions and multiplications that crash on overflow
    /// or ask whether they overflow.
    fn remainingChecks(self: *Pass, body: CFStmtId) ResourceError!usize {
        var count: usize = 0;
        var walk = try BodyClone.ReachableStmts.initWithScratch(self.store, body, self.analysis);
        defer walk.deinit();
        while (try walk.next()) |stmt| {
            const cf = self.store.getCFStmtImmediate(stmt);
            if (cf.* != .assign_low_level) continue;
            const op = cf.assign_low_level.op;
            if (op == .num_is_lt or op == .num_is_lte or op == .num_is_gt or op == .num_is_gte) {
                count += 1;
            } else if (CheckedArithmetic.classify(op)) |entry| switch (entry.mode) {
                .crash_on_overflow, .overflows => count += 1,
                .wrap, .proven_cannot_overflow => {},
            };
        }
        return count;
    }

    /// Confirm the guards made at the last fixpoint now that the rounds
    /// since have proved what they can from them. The loop is proved as it
    /// was before its guard, so its copy holds fewer ordering comparisons
    /// exactly when the guard's test decided one. A guard whose copy lost
    /// none is withdrawn: the loop's entries return to the loop, which
    /// leaves the guard and the copy unreachable. Returns whether any
    /// guard was withdrawn.
    fn settleGuards(self: *Pass) ResourceError!bool {
        var withdrew = false;
        for (self.guard_trials.items) |trial| {
            const loop_body = self.store.getCFStmtImmediate(trial.loop_stmt).join.body;
            const copy_body = self.store.getCFStmtImmediate(trial.copy_stmt).join.body;
            if (try self.remainingChecks(copy_body) < try self.remainingChecks(loop_body)) continue;
            self.scratch.clearRetainingCapacity();
            {
                var walk = try BodyClone.ReachableStmts.initWithScratch(self.store, trial.remainder, self.analysis);
                defer walk.deinit();
                while (try walk.next()) |stmt| {
                    const cf = self.store.getCFStmtImmediate(stmt);
                    if (cf.* == .jump and cf.jump.target == trial.guard_id) try self.scratch.append(self.allocator, stmt);
                }
            }
            for (self.scratch.items) |stmt| self.store.getCFStmtPtr(stmt).jump.target = trial.loop_id;
            self.scratch.clearRetainingCapacity();
            self.store.getCFStmtPtr(trial.loop_stmt).join.remainder = trial.remainder;
            self.work.guards_withdrawn += 1;
            withdrew = true;
        }
        self.guard_trials.clearRetainingCapacity();
        return withdrew;
    }

    /// Debug builds only: a round that asks for another made one of the
    /// one-way steps that bound the rounds. The persisted lists never
    /// shrink, since a dropped item stays listed, so their total size
    /// counts admissions.
    fn assertRoundProgress(self: *Pass, persisted_size: *usize) void {
        if (builtin.mode != .debug) return;
        var size: usize = 0;
        var bounds_it = self.loop_bounds.values();
        while (bounds_it.next()) |stored| size += stored.len + stored.lower_len + stored.len_count;
        var loop_facts_it = self.loop_facts.valueIterator();
        while (loop_facts_it.next()) |facts| size += facts.len;
        var merge_facts_it = self.merge_facts.valueIterator();
        while (merge_facts_it.next()) |facts| size += facts.len;
        var merge_env_it = self.merge_env.valueIterator();
        while (merge_env_it.next()) |env| {
            size += env.len;
            for (env.items[0..env.len]) |entry| size += entry.len + entry.lower_len;
        }
        if (size < persisted_size.*) {
            invariant("range_prove persisted lists shrank from {d} to {d} items", .{ persisted_size.*, size });
        }
        if (self.rewrites == 0 and size == persisted_size.* and self.invariant_moves == 0) {
            invariant("range_prove asked for another round without rewriting, admitting persisted state, or resolving an assumed invariant", .{});
        }
        persisted_size.* = size;
    }

    fn enqueueRegion(self: *Pass, head: CFStmtId) ResourceError!void {
        if (self.region_seen.contains(head)) return;
        try self.region_seen.put(head, {});
        try self.regions.append(self.allocator, head);
    }

    fn walkRegions(self: *Pass, body: CFStmtId) ResourceError!void {
        try self.enqueueRegion(body);
        var region_index: usize = 0;
        var defer_streak: usize = 0;
        while (region_index < self.regions.items.len) : (region_index += 1) {
            const head = self.regions.items[region_index];
            // A merge walked before all its incoming edges are captured
            // would start at bottom even though the missing edges are in
            // regions still queued. Defer it to the back until its captures
            // complete. The streak is measured against the pending count so
            // a full cycle of deferrals with no progress forces the next
            // head to walk; a head that can never complete (a loop body
            // waiting on its own back edge) proceeds at bottom that way.
            const pending = self.regions.items.len - region_index;
            if (self.mergeIncomplete(head) and defer_streak <= pending) {
                try self.regions.append(self.allocator, head);
                defer_streak += 1;
                continue;
            }
            defer_streak = 0;
            self.current_region = head;
            self.path_env.clearRetainingCapacity();
            self.undo.clearRetainingCapacity();
            self.truncateFacts(0);
            self.no_overflow_facts.clearRetainingCapacity();
            self.frames.clearRetainingCapacity();
            self.grantRegionSeedNodes(head);
            self.beginSeeding();
            try self.seedFromMerge(head);
            self.endSeeding();
            try self.frames.append(self.allocator, .{
                .stmt = head,
                .facts_len = self.facts.items.len,
                .no_overflow_facts_len = self.no_overflow_facts.items.len,
                .undo_len = self.undo.items.len,
                .edge_fact = null,
            });
            try self.walkRegion(head);
        }
    }

    fn walkRegion(self: *Pass, head: CFStmtId) ResourceError!void {
        self.work.regions += 1;
        while (self.frames.pop()) |frame| {
            self.current_branch_nodes_len = frame.branch_nodes_len;
            try self.rewindTo(frame.facts_len, frame.no_overflow_facts_len, frame.undo_len);
            if (frame.edge_fact) |fact| switch (fact) {
                .ordering => |ordering| try self.addEdgeOrdering(ordering),
                .no_overflow => |no_overflow| try self.no_overflow_facts.append(self.allocator, no_overflow),
                .equal => |edge| try self.addEqualityEdge(edge, true),
                .unequal => |edge| try self.addEqualityEdge(edge, false),
            };

            var current = frame.stmt;
            walk: while (true) {
                if (current != head and self.predCount(current) > 1) {
                    // Merge point: only facts held by every incoming edge may
                    // cross, so capture this edge into the merge's meet and
                    // let the merge head start its own region.
                    try self.captureMergeEdge(current);
                    try self.enqueueRegion(current);
                    break :walk;
                }
                if (self.visited.contains(current)) break :walk;
                self.work.statements += 1;
                self.grantStatementNodes(self.store.getCFStmtImmediate(current).*);

                switch (self.store.getCFStmtImmediate(current).*) {
                    .assign_ref => |s| {
                        try self.visited.put(current, {});
                        switch (s.op.kind) {
                            .local => try self.bindCopy(s.target, s.op.source),
                            .field => {
                                try self.bindFieldRead(s.target, s.op.source, s.op.index);
                            },
                            .tag_payload, .tag_payload_struct => {
                                const src_root = self.rootOf(try self.valueOf(s.op.source));
                                if (self.tag_payload_roots.get(src_root)) |payload_root| {
                                    try self.bind(s.target, .{ .node = payload_root });
                                } else {
                                    try self.bindFresh(s.target);
                                }
                            },
                            .discriminant => {
                                const src_root = self.rootOf(try self.valueOf(s.op.source));
                                if (self.tag_discriminants.get(src_root)) |disc| {
                                    try self.bind(s.target, .{ .node = try self.constNode(disc) });
                                } else {
                                    try self.bindFresh(s.target);
                                }
                            },
                            .list_reinterpret, .nominal => try self.bindFresh(s.target),
                        }
                        current = s.next;
                    },
                    .assign_literal => |s| {
                        try self.visited.put(current, {});
                        try self.modelLiteral(current, s.target, s.value, self.store.literalExtra(s.value).list_len);
                        current = s.next;
                    },
                    .assign_tag => |s| {
                        try self.visited.put(current, {});
                        if (self.localLayout(s.target) == .bool and s.payload == null) {
                            try self.bind(s.target, .{ .node = try self.constNode(s.discriminant) });
                        } else {
                            const tag_node = try self.unknownFor(self.localLayout(s.target));
                            try self.tag_discriminants.put(tag_node, s.discriminant);
                            if (s.payload) |payload| {
                                const p_root = self.rootOf(try self.valueOf(payload));
                                if (self.struct_roots.contains(p_root) or self.len_terms.contains(p_root)) {
                                    try self.tag_payload_roots.put(tag_node, p_root);
                                }
                            }
                            try self.bind(s.target, .{ .node = tag_node });
                        }
                        current = s.next;
                    },
                    .assign_low_level => |s| {
                        try self.visited.put(current, {});
                        // A compare may be rewritten to a constant tag in
                        // place; `s` is a pre-rewrite copy, so its `next`
                        // stays valid either way.
                        try self.modelLowLevel(current, s);
                        if (std.meta.activeTag(self.store.getCFStmt(current)) == .crash) break :walk;
                        current = s.next;
                    },
                    .set_local => |s| {
                        try self.visited.put(current, {});
                        try self.bindCopy(s.target, s.value);
                        current = s.next;
                    },
                    .assign_call => |s| {
                        try self.visited.put(current, {});
                        try self.modelCall(current, s);
                        current = s.next;
                    },
                    inline .init_uninitialized,
                    .assign_call_erased,
                    .assign_packed_erased_fn,
                    => |s| {
                        try self.visited.put(current, {});
                        try self.bindFresh(s.target);
                        current = s.next;
                    },
                    .assign_list => |s| {
                        try self.visited.put(current, {});
                        try self.modelKnownListLen(current, s.target, @intCast(GuardedList.borrowLen(self.store.getLocalSpan(s.elems))));
                        current = s.next;
                    },
                    .assign_struct => |s| {
                        try self.visited.put(current, {});
                        try self.modelStruct(s.target, s.fields);
                        current = s.next;
                    },
                    inline .store_struct, .store_tag => |s| {
                        try self.visited.put(current, {});
                        try self.bindFresh(s.dest);
                        current = s.next;
                    },
                    .dyn => |s| {
                        try self.visited.put(current, {});
                        if (s.target) |target| try self.bindFresh(target);
                        current = s.next;
                    },
                    inline .debug, .expect, .incref, .decref, .decref_if_initialized, .free, .arena_enter, .arena_exit => |s| {
                        try self.visited.put(current, {});
                        current = s.next;
                    },
                    .switch_stmt => |s| {
                        if (try self.foldSwitch(current, s)) {
                            // The statement now holds the surviving branch's
                            // content; reinterpret it under the same facts.
                            continue :walk;
                        }
                        try self.visited.put(current, {});
                        try self.pushSwitchArms(s, current);
                        break :walk;
                    },
                    .switch_initialized_payload => |s| {
                        try self.visited.put(current, {});
                        try self.pushFrame(s.initialized_branch, null);
                        try self.pushFrame(s.uninitialized_branch, null);
                        break :walk;
                    },
                    inline .str_match => |s| {
                        try self.visited.put(current, {});
                        try self.pushFrame(s.on_match, null);
                        try self.pushFrame(s.on_miss, null);
                        break :walk;
                    },
                    .str_match_set => |s| {
                        try self.visited.put(current, {});
                        const arms = self.store.getStrMatchArms(s.arms);
                        for (0..GuardedList.borrowLen(arms)) |i| {
                            try self.pushFrame(GuardedList.at(arms, i).on_match, null);
                        }
                        try self.pushFrame(s.on_miss, null);
                        break :walk;
                    },
                    .join => |s| {
                        try self.visited.put(current, {});
                        if (self.jumpCount(s.id) > 1) {
                            try self.enqueueRegion(s.body);
                        }
                        current = s.remainder;
                    },
                    .jump => |s| {
                        try self.visited.put(current, {});
                        if (self.join_stmts.get(s.target)) |join_stmt| {
                            const join = self.store.getCFStmtImmediate(join_stmt).join;
                            if (self.jumpCount(s.target) == 1 and self.predCount(join.body) == 0) {
                                if (!self.visited.contains(join.body)) {
                                    // Sole entry into the join body: bindings
                                    // for its freshly written parameters and
                                    // the path facts flow through.
                                    current = join.body;
                                    continue :walk;
                                }
                            } else {
                                try self.captureMergeEdge(join.body);
                            }
                        }
                        break :walk;
                    },
                    .ret, .crash, .runtime_error, .expect_err, .comptime_exhaustiveness_failed => {
                        try self.visited.put(current, {});
                        break :walk;
                    },
                }
            }
        }
    }

    fn pushFrame(self: *Pass, stmt: CFStmtId, edge_fact: ?EdgeFact) ResourceError!void {
        try self.frames.append(self.allocator, .{
            .stmt = stmt,
            .facts_len = self.facts.items.len,
            .no_overflow_facts_len = self.no_overflow_facts.items.len,
            .undo_len = self.undo.items.len,
            .branch_nodes_len = @intCast(self.nodes.items.len),
            .edge_fact = edge_fact,
        });
    }

    /// Push switch arms, asserting the condition's comparison along Bool
    /// edges: the `1` arm asserts it and the `0`/default arm asserts its
    /// negation.
    fn pushSwitchArms(self: *Pass, s: anytype, switch_stmt: CFStmtId) ResourceError!void {
        const binding = self.lookup(s.cond);
        const cond_is_bool = self.localLayout(s.cond) == .bool;

        const branches = self.store.getCFSwitchBranches(s.branches);
        const branch_count = GuardedList.borrowLen(branches);

        // A hoisted test's failing edge enters the loop as written and
        // states nothing, so that loop is proved exactly as it was before
        // the guard and the guard can be withdrawn.
        var default_fact: ?EdgeFact = null;
        if (binding != null and cond_is_bool and branch_count == 1 and !self.guard_switches.contains(switch_stmt)) {
            const only = GuardedList.at(branches, 0);
            if (only.value == 1) {
                default_fact = self.boolEdgeFact(binding.?, false, switch_stmt, s.default_branch);
            } else if (only.value == 0) {
                default_fact = self.boolEdgeFact(binding.?, true, switch_stmt, s.default_branch);
            }
        }
        try self.pushFrame(s.default_branch, default_fact);

        for (0..branch_count) |i| {
            const branch = GuardedList.at(branches, i);
            var edge_fact: ?EdgeFact = null;
            if (binding != null and cond_is_bool) {
                if (branch.value == 1) {
                    edge_fact = self.boolEdgeFact(binding.?, true, switch_stmt, branch.body);
                } else if (branch.value == 0) {
                    edge_fact = self.boolEdgeFact(binding.?, false, switch_stmt, branch.body);
                }
            }
            try self.pushFrame(branch.body, edge_fact);
        }
    }

    fn boolEdgeFact(self: *const Pass, binding: Binding, holds: bool, switch_stmt: CFStmtId, edge_head: CFStmtId) ?EdgeFact {
        if (binding.pred) |pred| {
            const edge = EqualityEdge{ .a = pred.a, .b = pred.b, .switch_stmt = switch_stmt };
            return switch (pred.op) {
                .eq => if (holds) .{ .equal = edge } else .{ .unequal = edge },
                .ne => if (holds) .{ .unequal = edge } else .{ .equal = edge },
                .lt, .lte, .gt, .gte => .{ .ordering = self.predFact(pred, holds, switch_stmt) },
            };
        }
        if (binding.overflow_pred) |overflow_pred| {
            if (!holds) return .{ .no_overflow = .{
                .predicate = overflow_pred,
                .switch_stmt = switch_stmt,
                .edge_head = edge_head,
            } };
            if (overflow_pred.holds_fact) |fact| {
                var ordering = fact;
                ordering.origin = .{ .branch = switch_stmt };
                return .{ .ordering = ordering };
            }
        }
        return null;
    }

    /// Ordering fact asserted when a comparison holds (or fails, for the
    /// negated edge). Unsigned only: `a < b` failing means `b <= a`.
    fn predFact(self: *const Pass, pred: Pred, holds: bool, switch_stmt: CFStmtId) Fact {
        const origin = FactOrigin{ .branch = switch_stmt };
        return switch (pred.op) {
            .lt => if (holds)
                self.orderingFact(pred.a, pred.b, -1, origin)
            else
                self.orderingFact(pred.b, pred.a, 0, origin),
            .lte => if (holds)
                self.orderingFact(pred.a, pred.b, 0, origin)
            else
                self.orderingFact(pred.b, pred.a, -1, origin),
            .gt => if (holds)
                self.orderingFact(pred.b, pred.a, -1, origin)
            else
                self.orderingFact(pred.a, pred.b, 0, origin),
            .gte => if (holds)
                self.orderingFact(pred.b, pred.a, 0, origin)
            else
                self.orderingFact(pred.a, pred.b, -1, origin),
            .eq, .ne => unreachable, // the only caller passes ordering predicates (lt, lte, gt, gte)
        };
    }

    /// Assert the facts of an equality edge: equal values order both ways;
    /// unequal values make a non-strict ordering the path already proves
    /// strict.
    fn addEqualityEdge(self: *Pass, edge: EqualityEdge, equal: bool) ResourceError!void {
        const origin = FactOrigin{ .branch = edge.switch_stmt };
        if (equal) {
            try self.addFact(self.orderingFact(edge.a, edge.b, 0, origin));
            try self.addFact(self.orderingFact(edge.b, edge.a, 0, origin));
            return;
        }
        if (try self.proveLe(edge.a, edge.b, 0)) {
            var fact = self.orderingFact(edge.a, edge.b, -1, origin);
            fact.assumed = self.query_used;
            try self.addFact(fact);
        }
        if (try self.proveLe(edge.b, edge.a, 0)) {
            var fact = self.orderingFact(edge.b, edge.a, -1, origin);
            fact.assumed = self.query_used;
            try self.addFact(fact);
        }
    }

    /// Fold a switch whose condition is a known constant, splicing the
    /// surviving branch's first statement over the switch. Returns whether a
    /// fold happened.
    fn foldSwitch(self: *Pass, stmt: CFStmtId, s: anytype) ResourceError!bool {
        const binding = self.lookup(s.cond) orelse return false;
        const value = self.constValueOf(binding.node) orelse return false;
        if (value < 0) return false;

        var survivor = s.default_branch;
        const branches = self.store.getCFSwitchBranches(s.branches);
        for (0..GuardedList.borrowLen(branches)) |i| {
            const branch = GuardedList.at(branches, i);
            if (branch.value == value) {
                survivor = branch.body;
                break;
            }
        }
        const replacement = self.store.getCFStmt(survivor);
        self.store.getCFStmtPtr(stmt).* = replacement;
        self.rewrites += 1;
        self.invalidatePrescan();
        return true;
    }

    // Statement value modeling and check rewrites

    /// Resolve a list local's length term, allocating one if the list has not
    /// been measured yet.
    fn getOrCreateLenTerm(self: *Pass, list_local: LocalId) ResourceError!NodeId {
        const root = self.rootOf(try self.valueOf(list_local));
        if (self.len_terms.get(root)) |existing| return existing;
        const len_node = try self.freshRoot(0, std.math.maxInt(i64));
        try self.len_terms.put(root, len_node);
        if (self.isSingleAssign(list_local)) {
            try self.putLenRoot(len_node, self.stableLocalOf(list_local));
        } else {
            try self.putPathLenRoot(len_node, list_local);
        }
        return len_node;
    }

    fn resolveCallLenOrigin(self: *Pass, origin: LenOrigin, args: anytype, arg_count: usize) ResourceError!?NodeId {
        return switch (origin) {
            .unknown => null,
            .param_val => |p| blk_v: {
                if (p >= arg_count) break :blk_v null;
                const arg_local = GuardedList.at(args, p);
                if (trackedIntMax(self.localLayout(arg_local)) == null) break :blk_v null;
                break :blk_v try self.valueOf(arg_local);
            },
            .param_len => |p| blk_l: {
                if (p >= arg_count) break :blk_l null;
                const arg_local = GuardedList.at(args, p);
                if (self.layouts.getLayout(self.localLayout(arg_local)).tag != .list) break :blk_l null;
                break :blk_l try self.getOrCreateLenTerm(arg_local);
            },
            .param_field_len => |pf| blk_f: {
                if (pf.param >= arg_count) break :blk_f null;
                const arg_local = GuardedList.at(args, pf.param);
                const src_root = self.rootOf(try self.valueOf(arg_local));
                const fld = self.field_values.get(src_root, pf.field) orelse break :blk_f null;
                break :blk_f self.len_terms.get(self.rootOf(fld.node));
            },
        };
    }

    /// Model a direct call using its precomputed interprocedural list-length
    /// summary, if any (Z3 rules #153 & #154).
    fn modelCall(self: *Pass, stmt: CFStmtId, s: anytype) ResourceError!void {
        const table = self.proc_summaries orelse {
            try self.bindFresh(s.target);
            return;
        };
        const summary = table.get(s.proc);
        const args = self.store.getLocalSpan(s.args);
        const arg_count = GuardedList.borrowLen(args);
        if (summary.ret_list != .unknown and
            (summary.ret_list_through_tag or self.layouts.getLayout(self.localLayout(s.target)).tag == .list))
        {
            self.node_allowance += 6;
            if (try self.resolveCallLenOrigin(summary.ret_list, args, arg_count)) |expected| {
                const len_node = try self.freshRoot(0, std.math.maxInt(i64));
                try self.addFact(self.orderingFact(expected, len_node, 0, .{ .definition = stmt }));
                try self.addFact(self.orderingFact(len_node, expected, 0, .{ .definition = stmt }));
                if (summary.ret_list_through_tag) {
                    const out_node = try self.freshRoot(0, std.math.maxInt(i64));
                    try self.len_terms.put(out_node, len_node);
                    const tag_node = try self.unknownFor(self.localLayout(s.target));
                    try self.tag_payload_roots.put(tag_node, out_node);
                    try self.bind(s.target, .{ .node = tag_node });
                } else {
                    const out_node = try self.unknownFor(self.localLayout(s.target));
                    try self.len_terms.put(out_node, len_node);
                    if (self.isSingleAssign(s.target)) {
                        try self.putLenRoot(len_node, self.stableLocalOf(s.target));
                    } else {
                        try self.putPathLenRoot(len_node, s.target);
                    }
                    try self.bind(s.target, .{ .node = out_node });
                }
                return;
            }
        }
        const rfields = table.fieldsOf(summary);
        if (rfields.len > 0) {
            self.node_allowance += 4 * rfields.len + 4;
            const struct_node = try self.freshRoot(0, std.math.maxInt(i64));
            var bound_any = false;
            for (rfields) |rf| {
                if (try self.resolveCallLenOrigin(rf.origin, args, arg_count)) |expected| {
                    const fld_node = try self.freshRoot(0, std.math.maxInt(i64));
                    const len_node = try self.freshRoot(0, std.math.maxInt(i64));
                    try self.addFact(self.orderingFact(expected, len_node, 0, .{ .definition = stmt }));
                    try self.addFact(self.orderingFact(len_node, expected, 0, .{ .definition = stmt }));
                    try self.len_terms.put(fld_node, len_node);
                    try self.putFieldValue(struct_node, rf.field_idx, fld_node, false);
                    try self.struct_roots.put(struct_node, {});
                    bound_any = true;
                }
            }
            if (bound_any) {
                if (summary.ret_fields_through_tag) {
                    const tag_node = try self.unknownFor(self.localLayout(s.target));
                    try self.tag_payload_roots.put(tag_node, struct_node);
                    try self.bind(s.target, .{ .node = tag_node });
                } else {
                    try self.bind(s.target, .{ .node = struct_node });
                }
                return;
            }
        }
        try self.bindFresh(s.target);
    }

    fn modelKnownListLen(self: *Pass, stmt: CFStmtId, target: LocalId, len: u64) ResourceError!void {
        const list_node = try self.unknownFor(self.localLayout(target));
        const len_node = try self.freshRoot(0, std.math.maxInt(i64));
        const count = try self.constNode(len);
        try self.addFact(.{ .a = count, .b = len_node, .c = 0, .origin = .{ .definition = stmt } });
        try self.addFact(.{ .a = len_node, .b = count, .c = 0, .origin = .{ .definition = stmt } });
        try self.len_terms.put(list_node, len_node);
        if (self.isSingleAssign(target)) {
            try self.putLenRoot(len_node, self.stableLocalOf(target));
        } else {
            try self.putPathLenRoot(len_node, target);
        }
        try self.bind(target, .{ .node = list_node });
    }

    fn modelLiteral(self: *Pass, stmt: CFStmtId, target: LocalId, value: LIR.LiteralValue, list_len: ?u64) ResourceError!void {
        // A list literal's item count is known where it is read: a bytes
        // literal carries it, and lowering states it for a static list of
        // copies. The value is a fresh list whose length term equals that
        // count, stated as the two orderings a guard on the length would
        // assert, so loop meets carry it as a length bound like any other.
        const known_len: ?u64 = switch (value) {
            .bytes_literal => |lit| lit.len,
            .static_data => list_len,
            .i64_literal, .i128_literal, .f64_literal, .f32_literal, .dec_literal, .str_literal, .proc_ref => null,
        };
        if (known_len) |len| {
            try self.modelKnownListLen(stmt, target, len);
            return;
        }
        const literal: ?i128 = switch (value) {
            .i64_literal => |lit| if (lit.value >= 0) lit.value else null,
            .i128_literal => |lit_id| blk_lit: {
                const lit = self.store.stmtRow(lit_id);
                break :blk_lit if (lit.value >= 0) lit.value else null;
            },
            .f64_literal, .f32_literal, .dec_literal, .str_literal, .static_data, .bytes_literal, .proc_ref => null,
        };
        if (literal) |v| {
            // A non-negative literal is the same number whatever its type,
            // so a signed literal binds too: as a mask it bounds a masked
            // signed value, which the wrap rules can then carry into the
            // unsigned world. A Bool is a payload-free two-variant union
            // whose discriminant is its byte, so a Bool literal is the
            // discriminant a constant tag would carry, and the switch on a
            // join parameter it feeds folds the same way.
            const layout_idx = self.localLayout(target);
            if (trackedIntMax(layout_idx) != null or isSignedInt(layout_idx) or (layout_idx == .bool and v <= 1)) {
                try self.bind(target, .{ .node = try self.constNode(v) });
                return;
            }
        }
        try self.bindFresh(target);
    }

    fn isSignedInt(layout_idx: layout_mod.Idx) bool {
        return switch (layout_idx) {
            .i8, .i16, .i32, .i64, .i128 => true,
            .u8, .u16, .u32, .u64, .u128, .bool, .str, .f32, .f64, .dec, .opaque_ptr, .zst, .u8x16, .i8x16, .u16x8, .i16x8, .u32x4, .i32x4, .u64x2, .i64x2, .f32x4, .f64x2 => false,
            _ => false,
        };
    }

    fn modelLowLevel(self: *Pass, stmt: CFStmtId, s: anytype) ResourceError!void {
        const args = self.store.getLocalSpan(s.args);
        // An operation over a list of dynamic elements takes the element
        // descriptor as a trailing argument after its value operands.
        const arg_count = GuardedList.borrowLen(args) - @intFromBool(self.store.stmtRowOrDefault(s.extra).dyn_elem_desc);

        switch (s.op) {
            .simd_concat_shift_bytes => {
                std.debug.assert(arg_count == 3);
                const s_extra = self.store.stmtRowOrDefault(s.extra);
                if (s_extra.simd_concat_count == null) {
                    if (self.constValueOf(try self.valueOf(GuardedList.at(args, 2)))) |count| {
                        // Unreachable invalid-count arms can still be in
                        // LIR before their guarding switch is eliminated.
                        // A node's window never rests on an assumption,
                        // so the count needs no verification round.
                        if (count >= 0 and count <= 16) {
                            var extra = s_extra;
                            extra.simd_concat_count = @intCast(count);
                            const row = try self.store.addStmtRow(LIR.LowLevelExtra, extra);
                            self.store.getCFStmtPtr(stmt).assign_low_level.extra = row;
                        }
                    }
                }
                // This annotation neither changes dataflow nor enables another
                // proof, so it does not request another range-analysis round.
                try self.bindFresh(s.target);
            },
            .list_map_prepare_reuse => {
                // Ownership transfer preserves the list value, including its
                // length. Keep the input's value identity across the transfer.
                std.debug.assert(arg_count == 1);
                try self.bind(s.target, .{ .node = try self.valueOf(GuardedList.at(args, 0)) });
            },
            .list_len => {
                if (arg_count == 1) {
                    const list_local = GuardedList.at(args, 0);
                    const root = self.rootOf(try self.valueOf(list_local));
                    const reads_desc = self.store.stmtRowOrDefault(s.extra).dyn_elem_desc;
                    if (self.len_terms.get(root)) |len_node| {
                        if (reads_desc) try self.dyn_len_terms.put(self.rootOf(len_node), {});
                        try self.len_readers.put(len_node, list_local);
                        try self.bind(s.target, .{ .node = len_node });
                        return;
                    }
                    // List lengths fit a signed 64-bit count.
                    const len_node = try self.freshRoot(0, std.math.maxInt(i64));
                    if (reads_desc) try self.dyn_len_terms.put(len_node, {});
                    try self.len_readers.put(len_node, list_local);
                    try self.len_terms.put(root, len_node);
                    if (self.isSingleAssign(list_local)) {
                        try self.putLenRoot(len_node, self.stableLocalOf(list_local));
                    } else {
                        try self.putPathLenRoot(len_node, list_local);
                    }
                    try self.bind(s.target, .{ .node = len_node });
                    return;
                }
                try self.bindFresh(s.target);
            },
            // A hint with no result to describe.
            .list_prefetch => try self.bindFresh(s.target),
            .list_prefetched => unreachable, // LIR lowering splits this into an alias and `list_prefetch`
            .list_capacity => {
                // A list's capacity is a non-negative count with no tighter
                // statically known bound.
                try self.bindFresh(s.target);
            },
            .list_clear => {
                // The cleared list has no items: its length term is zero.
                const out_node = try self.unknownFor(self.localLayout(s.target));
                try self.len_terms.put(out_node, try self.constNode(0));
                try self.bind(s.target, .{ .node = out_node });
            },
            .list_append_unsafe => {
                // One appended element: the result's length is the input's
                // term plus one.
                if (arg_count == 2) {
                    if (self.len_terms.get(self.rootOf(try self.valueOf(GuardedList.at(args, 0))))) |len_term| {
                        const out_node = try self.unknownFor(self.localLayout(s.target));
                        try self.len_terms.put(out_node, try self.derived(len_term, 1));
                        try self.bind(s.target, .{ .node = out_node });
                        return;
                    }
                }
                try self.bindFresh(s.target);
            },
            .list_with_capacity => {
                // A reserved list has no items: its length term is zero.
                const out_node = try self.unknownFor(self.localLayout(s.target));
                try self.len_terms.put(out_node, try self.constNode(0));
                try self.bind(s.target, .{ .node = out_node });
            },
            .list_reserve, .list_reserve_for_append => {
                // Reserving capacity keeps every item, so the result shares
                // the input's length term.
                if (arg_count == 2) {
                    if (self.len_terms.get(self.rootOf(try self.valueOf(GuardedList.at(args, 0))))) |len_term| {
                        const out_node = try self.unknownFor(self.localLayout(s.target));
                        try self.len_terms.put(out_node, len_term);
                        try self.bind(s.target, .{ .node = out_node });
                        return;
                    }
                }
                try self.bindFresh(s.target);
            },
            .list_map_cast_unsafe => {
                // An in-place map's storage keeps every slot, so the cast
                // output has the input's length.
                if (arg_count == 1) {
                    if (self.len_terms.get(self.rootOf(try self.valueOf(GuardedList.at(args, 0))))) |len_term| {
                        const out_node = try self.unknownFor(self.localLayout(s.target));
                        try self.len_terms.put(out_node, len_term);
                        try self.bind(s.target, .{ .node = out_node });
                        return;
                    }
                }
                try self.bindFresh(s.target);
            },
            .list_set, .list_set_in_place_unsafe, .list_map_write_unsafe => {
                // Replacing one element preserves the list's length on every
                // continuing path, so the result shares the input's length
                // term.
                if (arg_count == 3) {
                    if (self.len_terms.get(self.rootOf(try self.valueOf(GuardedList.at(args, 0))))) |len_term| {
                        const out_node = try self.unknownFor(self.localLayout(s.target));
                        try self.len_terms.put(out_node, len_term);
                        try self.bind(s.target, .{ .node = out_node });
                        return;
                    }
                }
                try self.bindFresh(s.target);
            },
            .i8_to_u8_wrap, .i8_to_u16_wrap, .i8_to_u32_wrap, .i8_to_u64_wrap, .i16_to_u8_wrap, .i16_to_u16_wrap, .i16_to_u32_wrap, .i16_to_u64_wrap, .i32_to_u8_wrap, .i32_to_u16_wrap, .i32_to_u32_wrap, .i32_to_u64_wrap, .i64_to_u8_wrap, .i64_to_u16_wrap, .i64_to_u32_wrap, .i64_to_u64_wrap => {
                // A signed value the path proves non-negative and in range
                // (a masked table node, say) is the same number afterwards.
                // Signed values are otherwise untracked, so the argument's
                // range is only ever narrower than its type when a rule here
                // established it.
                if (arg_count == 1) {
                    const node_id = try self.valueOf(GuardedList.at(args, 0));
                    const node = self.nodes.items[node_id];
                    const root = self.nodes.items[node.root];
                    const max = trackedIntMax(self.localLayout(s.target));
                    if (max != null and root.lo + node.off_lo >= 0 and root.hi + node.off_hi <= max.?) {
                        try self.bind(s.target, .{ .node = node_id });
                        return;
                    }
                }
                try self.bindFresh(s.target);
            },
            .u16_to_u8_wrap, .u32_to_u8_wrap, .u32_to_u16_wrap, .u64_to_u8_wrap, .u64_to_u16_wrap, .u64_to_u32_wrap, .u128_to_u8_wrap, .u128_to_u16_wrap, .u128_to_u32_wrap, .u128_to_u64_wrap => {
                // A narrowing that provably cannot wrap leaves the number
                // alone as well: a shift amount computed from literals, say,
                // stays a constant the shift rule can read.
                if (arg_count == 1) {
                    const node_id = try self.valueOf(GuardedList.at(args, 0));
                    const node = self.nodes.items[node_id];
                    const root = self.nodes.items[node.root];
                    const max = trackedIntMax(self.localLayout(s.target));
                    if (max != null and root.hi + node.off_hi <= max.? and root.lo + node.off_lo >= 0) {
                        try self.bind(s.target, .{ .node = node_id });
                        return;
                    }
                }
                try self.bindFresh(s.target);
            },
            .u8_to_u16, .u8_to_u32, .u8_to_u64, .u16_to_u32, .u16_to_u64, .u32_to_u64 => {
                // A widening whose target represents every value of its source
                // leaves the number alone, so the result is the argument: it
                // keeps the argument's bounds and its offsets to other values
                // rather than falling back to the wider type's whole range.
                if (arg_count == 1) {
                    try self.bind(s.target, .{ .node = try self.valueOf(GuardedList.at(args, 0)) });
                    return;
                }
                try self.bindFresh(s.target);
            },
            .bool_not => {
                // Negating a modeled comparison flips its kind, so a switch
                // on the negation asserts the comparison's complement.
                if (arg_count == 1) {
                    if (self.lookup(GuardedList.at(args, 0))) |binding| {
                        if (binding.pred) |pred| {
                            try self.bind(s.target, .{ .node = try self.freshRoot(0, 1), .pred = .{ .op = pred.op.negated(), .a = pred.a, .b = pred.b } });
                            return;
                        }
                    }
                }
                try self.bindFresh(s.target);
            },
            .num_is_eq, .num_is_lt, .num_is_lte, .num_is_gt, .num_is_gte => {
                try self.modelCompare(stmt, s, args, arg_count);
            },
            .bool_likely => {
                // The expected outcome of a branch, not a different value:
                // the result is the operand, with the comparison that
                // defined it, so a switch on it still asserts that
                // comparison along its arms.
                if (arg_count == 1) {
                    try self.bindCopy(s.target, GuardedList.at(args, 0));
                    return;
                }
                try self.bindFresh(s.target);
            },
            .num_int_add_wrap,
            .num_int_add_crash_on_overflow,
            .num_int_add_overflows,
            .num_int_add_proven_cannot_overflow,
            .num_int_sub_wrap,
            .num_int_sub_crash_on_overflow,
            .num_int_sub_overflows,
            .num_int_sub_proven_cannot_overflow,
            .num_int_mul_wrap,
            .num_int_mul_crash_on_overflow,
            .num_int_mul_overflows,
            .num_int_mul_proven_cannot_overflow,
            => try self.modelFamilyArith(stmt, s, args, arg_count),
            .num_bitwise_and => {
                var mask: ?i128 = null;
                if (arg_count == 2) {
                    for (0..2) |i| {
                        if (self.constValueOf(try self.valueOf(GuardedList.at(args, i)))) |v| {
                            if (v >= 0 and (mask == null or v < mask.?)) mask = v;
                        }
                    }
                }
                const node = if (mask) |m| try self.freshRoot(0, m) else try self.unknownFor(self.localLayout(s.target));
                // An unsigned AND is at most either operand, so the
                // result chains to a dynamic mask's own bounds (a table
                // index masked by a runtime table size, say).
                if (arg_count == 2) {
                    for (0..2) |i| {
                        // A signed operand can be negative, where the
                        // result exceeds it; only unsigned operands bound
                        // the result.
                        if (trackedIntMax(self.localLayout(GuardedList.at(args, i))) == null) continue;
                        const operand = try self.valueOf(GuardedList.at(args, i));
                        try self.addFact(.{
                            .a = node,
                            .b = self.rootOf(operand),
                            .c = self.offHiOf(operand),
                            .origin = .{ .definition = stmt },
                        });
                    }
                }
                try self.bind(s.target, .{ .node = node });
            },
            .num_div_by, .num_div_by_checked, .num_div_trunc_by, .num_div_trunc_by_checked => try self.modelUnsignedArith(stmt, s, args, arg_count, .division),
            .num_rem_by, .num_rem_by_checked, .num_mod_by, .num_mod_by_checked => try self.modelUnsignedArith(stmt, s, args, arg_count, .remainder),
            .num_shift_left_by => try self.modelUnsignedArith(stmt, s, args, arg_count, .shift_left),
            .num_shift_right_by, .num_shift_right_zf_by => try self.modelUnsignedArith(stmt, s, args, arg_count, .shift_right),
            .num_bitwise_or => try self.modelUnsignedArith(stmt, s, args, arg_count, .bitwise_or),
            .num_bitwise_xor => try self.modelUnsignedArith(stmt, s, args, arg_count, .bitwise_xor),
            .num_bitwise_not => try self.modelUnsignedArith(stmt, s, args, arg_count, .bitwise_not),
            .num_count_one_bits, .num_count_leading_zero_bits, .num_count_trailing_zero_bits => try self.modelUnsignedArith(stmt, s, args, arg_count, .bit_count),
            .num_abs_diff => try self.modelUnsignedArith(stmt, s, args, arg_count, .abs_diff),
            .str_is_eq,
            .str_is_eq_static_small,
            .str_static_small_word_eq,
            .str_static_small_word_caseless_eq,
            .str_concat,
            .str_append,
            .str_contains,
            .str_trim,
            .str_trim_start,
            .str_trim_end,
            .str_caseless_ascii_equals,
            .str_with_ascii_lowercased,
            .str_with_ascii_uppercased,
            .str_starts_with,
            .str_ends_with,
            .str_repeat,
            .str_drop_prefix,
            .str_drop_prefix_caseless_ascii,
            .str_drop_suffix,
            .str_split_first,
            .str_split_last,
            .str_count_utf8_bytes,
            .str_get_utf8_byte_unsafe,
            .str_substring_unsafe,
            .str_with_capacity,
            .str_reserve,
            .str_release_excess_capacity,
            .str_to_utf8,
            .str_from_utf8_lossy,
            .str_from_utf8_validated,
            .str_from_utf16_le_short,
            .str_from_utf16_be_short,
            .str_from_utf32_le_short,
            .str_from_utf32_be_short,
            .str_from_utf8,
            .str_split_on,
            .str_join_with,
            .str_from_parts,
            .str_inspect,
            .u8_to_str,
            .i8_to_str,
            .u16_to_str,
            .i16_to_str,
            .u32_to_str,
            .i32_to_str,
            .u64_to_str,
            .i64_to_str,
            .u128_to_str,
            .i128_to_str,
            .dec_to_str,
            .f32_to_str,
            .f64_to_str,
            .list_get_unsafe,
            .list_concat,
            .list_append_range_within,
            .list_copy_range_within,
            .list_append_range_within_unsafe,
            .list_append_sublist,
            .list_append_le_bytes,
            .list_append_le_bytes_unsafe,
            .list_slack_unique,
            .list_owned_unique,
            .list_drop_at,
            .list_sublist,
            .list_sublist_borrowed,
            .list_replace_unsafe,
            .list_swap,
            .list_prepend,
            .list_reverse,
            .list_release_excess_capacity,
            .list_map_can_reuse,
            .list_item_size_at_most,
            .list_map_extract_unsafe,
            .list_move_out_unsafe,
            .dict_pseudo_seed,
            .hasher_finish,
            .hasher_write_bool,
            .hasher_write_u8,
            .hasher_write_u16,
            .hasher_write_u32,
            .hasher_write_u64,
            .hasher_write_u128,
            .hasher_write_i8,
            .hasher_write_i16,
            .hasher_write_i32,
            .hasher_write_i64,
            .hasher_write_i128,
            .hasher_write_f32,
            .hasher_write_f64,
            .hasher_write_dec,
            .hasher_write_bytes,
            .hasher_write_str,
            .crypto_sha256_hash_bytes,
            .crypto_sha256_hasher_empty,
            .crypto_sha256_hasher_write,
            .crypto_sha256_hasher_finish,
            .crypto_blake3_hash_bytes,
            .crypto_blake3_hasher_empty,
            .crypto_blake3_hasher_write,
            .crypto_blake3_hasher_finish,
            .num_negate,
            .num_abs,
            .num_float_add,
            .num_float_sub,
            .num_float_mul,
            .dec_mul,
            .dec_mul_saturated,
            .num_negate_checked,
            .num_abs_checked,
            .num_pow,
            .num_atan2,
            .num_sqrt,
            .num_sin,
            .num_cos,
            .num_tan,
            .num_asin,
            .num_acos,
            .num_atan,
            .num_floor,
            .num_ceiling,
            .f32_to_bits,
            .f32_from_bits,
            .f64_to_bits,
            .f64_from_bits,
            .num_from_le_bytes_unchecked,
            .simd_load_16_unchecked,
            .simd_store_16_unchecked,
            .simd_store_16_in_place_unchecked,
            .simd_append_16,
            .simd_splat,
            .simd_get_lane_unchecked,
            .simd_with_lane_unchecked,
            .simd_to_u128_bits,
            .simd_from_u128_bits,
            .simd_add_wrap,
            .simd_sub_wrap,
            .simd_add_sat,
            .simd_sub_sat,
            .simd_neg_wrap,
            .simd_abs_wrap,
            .simd_min,
            .simd_max,
            .simd_abs_diff,
            .simd_avg_rounded,
            .simd_mul_wrap,
            .simd_mul_high,
            .simd_mul_q15_sat,
            .simd_mul_wide_lo,
            .simd_mul_wide_hi,
            .simd_dot_pairs,
            .simd_dot_pairs_sat,
            .simd_sad,
            .simd_and,
            .simd_or,
            .simd_xor,
            .simd_not,
            .simd_bit_select,
            .simd_eq_lanes,
            .simd_gt_lanes,
            .simd_gte_lanes,
            .simd_bitmask,
            .simd_shl_wrap,
            .simd_shr_wrap,
            .simd_shr_zf_wrap,
            .simd_shr_rounded,
            .simd_interleave_lo,
            .simd_interleave_hi,
            .simd_even_lanes,
            .simd_odd_lanes,
            .simd_reverse_lanes,
            .simd_table_lookup,
            .simd_widen_lo,
            .simd_widen_hi,
            .simd_pairwise_add_widen,
            .simd_narrow_wrap,
            .simd_narrow_sat,
            .simd_sum_lanes,
            .simd_sum_lanes_wrap,
            .simd_clmul_lo,
            .simd_clmul_hi,
            .simd_fadd,
            .simd_fsub,
            .simd_fmul,
            .simd_fdiv,
            .simd_fneg,
            .simd_fabs,
            .simd_fsqrt,
            .u8_from_str,
            .i8_from_str,
            .u16_from_str,
            .i16_from_str,
            .u32_from_str,
            .i32_from_str,
            .u64_from_str,
            .i64_from_str,
            .u128_from_str,
            .i128_from_str,
            .dec_from_str,
            .dec_to_attos,
            .dec_from_attos,
            .f32_from_str,
            .f64_from_str,
            .u8_from_str_prefix,
            .u8_from_utf8_prefix,
            .i8_from_str_prefix,
            .i8_from_utf8_prefix,
            .u16_from_str_prefix,
            .u16_from_utf8_prefix,
            .i16_from_str_prefix,
            .i16_from_utf8_prefix,
            .u32_from_str_prefix,
            .u32_from_utf8_prefix,
            .i32_from_str_prefix,
            .i32_from_utf8_prefix,
            .u64_from_str_prefix,
            .u64_from_utf8_prefix,
            .i64_from_str_prefix,
            .i64_from_utf8_prefix,
            .u128_from_str_prefix,
            .u128_from_utf8_prefix,
            .i128_from_str_prefix,
            .i128_from_utf8_prefix,
            .dec_from_str_prefix,
            .dec_from_utf8_prefix,
            .f32_from_str_prefix,
            .f32_from_utf8_prefix,
            .f64_from_str_prefix,
            .f64_from_utf8_prefix,
            .u8_to_i8_wrap,
            .u8_to_i8_try,
            .u8_to_i128,
            .u8_to_u128,
            .u8_to_i16,
            .u8_to_i32,
            .u8_to_i64,
            .u16_to_i32,
            .u16_to_i64,
            .u32_to_i64,
            .i8_to_i16,
            .i8_to_i32,
            .i8_to_i64,
            .i16_to_i32,
            .i16_to_i64,
            .i32_to_i64,
            .u8_to_f32,
            .u8_to_f64,
            .u8_to_dec,
            .i8_to_i128,
            .i8_to_u8_try,
            .i8_to_u16_try,
            .i8_to_u32_try,
            .i8_to_u64_try,
            .i8_to_u128_wrap,
            .i8_to_u128_try,
            .i8_to_f32,
            .i8_to_f64,
            .i8_to_dec,
            .u16_to_i8_wrap,
            .u16_to_i8_try,
            .u16_to_i16_wrap,
            .u16_to_i16_try,
            .u16_to_i128,
            .u16_to_u8_try,
            .u16_to_u128,
            .u16_to_f32,
            .u16_to_f64,
            .u16_to_dec,
            .i16_to_i8_wrap,
            .i16_to_i8_try,
            .i16_to_i128,
            .i16_to_u8_try,
            .i16_to_u16_try,
            .i16_to_u32_try,
            .i16_to_u64_try,
            .i16_to_u128_wrap,
            .i16_to_u128_try,
            .i16_to_f32,
            .i16_to_f64,
            .i16_to_dec,
            .u32_to_i8_wrap,
            .u32_to_i8_try,
            .u32_to_i16_wrap,
            .u32_to_i16_try,
            .u32_to_i32_wrap,
            .u32_to_i32_try,
            .u32_to_i128,
            .u32_to_u8_try,
            .u32_to_u16_try,
            .u32_to_u128,
            .u32_to_f32,
            .u32_to_f64,
            .u32_to_dec,
            .i32_to_i8_wrap,
            .i32_to_i8_try,
            .i32_to_i16_wrap,
            .i32_to_i16_try,
            .i32_to_i128,
            .i32_to_u8_try,
            .i32_to_u16_try,
            .i32_to_u32_try,
            .i32_to_u64_try,
            .i32_to_u128_wrap,
            .i32_to_u128_try,
            .i32_to_f32,
            .i32_to_f64,
            .i32_to_dec,
            .u64_to_i8_wrap,
            .u64_to_i8_try,
            .u64_to_i16_wrap,
            .u64_to_i16_try,
            .u64_to_i32_wrap,
            .u64_to_i32_try,
            .u64_to_i64_wrap,
            .u64_to_i64_try,
            .u64_to_i128,
            .u64_to_u8_try,
            .u64_to_u16_try,
            .u64_to_u32_try,
            .u64_to_u128,
            .u64_to_f32,
            .u64_to_f64,
            .u64_to_dec,
            .i64_to_i8_wrap,
            .i64_to_i8_try,
            .i64_to_i16_wrap,
            .i64_to_i16_try,
            .i64_to_i32_wrap,
            .i64_to_i32_try,
            .i64_to_i128,
            .i64_to_u8_try,
            .i64_to_u16_try,
            .i64_to_u32_try,
            .i64_to_u64_try,
            .i64_to_u128_wrap,
            .i64_to_u128_try,
            .i64_to_f32,
            .i64_to_f64,
            .i64_to_dec,
            .u128_to_i8_wrap,
            .u128_to_i8_try,
            .u128_to_i16_wrap,
            .u128_to_i16_try,
            .u128_to_i32_wrap,
            .u128_to_i32_try,
            .u128_to_i64_wrap,
            .u128_to_i64_try,
            .u128_to_i128_wrap,
            .u128_to_i128_try,
            .u128_to_u8_try,
            .u128_to_u16_try,
            .u128_to_u32_try,
            .u128_to_u64_try,
            .u128_to_f32,
            .u128_to_f64,
            .u128_to_dec_try_unsafe,
            .i128_to_i8_wrap,
            .i128_to_i8_try,
            .i128_to_i16_wrap,
            .i128_to_i16_try,
            .i128_to_i32_wrap,
            .i128_to_i32_try,
            .i128_to_i64_wrap,
            .i128_to_i64_try,
            .i128_to_u8_wrap,
            .i128_to_u8_try,
            .i128_to_u16_wrap,
            .i128_to_u16_try,
            .i128_to_u32_wrap,
            .i128_to_u32_try,
            .i128_to_u64_wrap,
            .i128_to_u64_try,
            .i128_to_u128_wrap,
            .i128_to_u128_try,
            .i128_to_f32,
            .i128_to_f64,
            .i128_to_dec_try_unsafe,
            .f32_to_i8_trunc,
            .f32_to_i8_try_unsafe,
            .f32_to_i16_trunc,
            .f32_to_i16_try_unsafe,
            .f32_to_i32_trunc,
            .f32_to_i32_try_unsafe,
            .f32_to_i64_trunc,
            .f32_to_i64_try_unsafe,
            .f32_to_i128_trunc,
            .f32_to_i128_try_unsafe,
            .f32_to_u8_trunc,
            .f32_to_u8_try_unsafe,
            .f32_to_u16_trunc,
            .f32_to_u16_try_unsafe,
            .f32_to_u32_trunc,
            .f32_to_u32_try_unsafe,
            .f32_to_u64_trunc,
            .f32_to_u64_try_unsafe,
            .f32_to_u128_trunc,
            .f32_to_u128_try_unsafe,
            .f32_to_f64,
            .f64_to_i8_trunc,
            .f64_to_i8_try_unsafe,
            .f64_to_i16_trunc,
            .f64_to_i16_try_unsafe,
            .f64_to_i32_trunc,
            .f64_to_i32_try_unsafe,
            .f64_to_i64_trunc,
            .f64_to_i64_try_unsafe,
            .f64_to_i128_trunc,
            .f64_to_i128_try_unsafe,
            .f64_to_u8_trunc,
            .f64_to_u8_try_unsafe,
            .f64_to_u16_trunc,
            .f64_to_u16_try_unsafe,
            .f64_to_u32_trunc,
            .f64_to_u32_try_unsafe,
            .f64_to_u64_trunc,
            .f64_to_u64_try_unsafe,
            .f64_to_u128_trunc,
            .f64_to_u128_try_unsafe,
            .f64_to_f32_wrap,
            .f64_to_f32_try_unsafe,
            .dec_to_i8_trunc,
            .dec_to_i8_try_unsafe,
            .dec_to_i16_trunc,
            .dec_to_i16_try_unsafe,
            .dec_to_i32_trunc,
            .dec_to_i32_try_unsafe,
            .dec_to_i64_trunc,
            .dec_to_i64_try_unsafe,
            .dec_to_i128_trunc,
            .dec_to_u8_trunc,
            .dec_to_u8_try_unsafe,
            .dec_to_u16_trunc,
            .dec_to_u16_try_unsafe,
            .dec_to_u32_trunc,
            .dec_to_u32_try_unsafe,
            .dec_to_u64_trunc,
            .dec_to_u64_try_unsafe,
            .dec_to_u128_trunc,
            .dec_to_u128_try_unsafe,
            .dec_to_f32_wrap,
            .dec_to_f32_try_unsafe,
            .dec_to_f64,
            .box_box,
            .box_unbox,
            .box_unbox_borrowed,
            .box_prepare_update,
            .box_prepare_overwrite,
            .erased_capture_load,
            .erased_capture_load_borrowed,
            .erased_capture_take,
            .ptr_alloca,
            .box_alloc_zeroed,
            .ptr_store,
            .ptr_load,
            .ptr_cast,
            .compare,
            .crash,
            => try self.bindFresh(s.target),
            .num_plus, .num_minus, .num_times => unreachable, // lowering resolves source-policy arithmetic to a family member before LIR
        }
    }

    fn modelCompare(self: *Pass, stmt: CFStmtId, s: anytype, args: anytype, arg_count: usize) ResourceError!void {
        if (arg_count != 2) {
            try self.bindFresh(s.target);
            return;
        }
        const lhs_local = GuardedList.at(args, 0);
        if (trackedIntMax(self.localLayout(lhs_local)) == null) {
            try self.bindFresh(s.target);
            return;
        }
        const a = try self.valueOf(lhs_local);
        const b = try self.valueOf(GuardedList.at(args, 1));
        const op: PredOp = if (s.op == .num_is_lt)
            .lt
        else if (s.op == .num_is_lte)
            .lte
        else if (s.op == .num_is_gt)
            .gt
        else if (s.op == .num_is_gte)
            .gte
        else if (s.op == .num_is_eq)
            .eq
        else
            unreachable; // the only caller's prong admits just num_is_eq/lt/lte/gt/gte

        // `a < b` holds when `a <= b - 1`; it fails when `b <= a`. The
        // remaining kinds reduce to those two shapes.
        self.proof_assumed = 0;
        const holds = switch (op) {
            .lt => try self.proveLe(a, b, -1),
            .lte => try self.proveLe(a, b, 0),
            .gt => try self.proveLe(b, a, -1),
            .gte => try self.proveLe(b, a, 0),
            .eq => try self.proveLe(a, b, 0) and try self.proveLe(b, a, 0),
            .ne => try self.proveLe(a, b, -1) or try self.proveLe(b, a, -1),
        };
        const fails = if (holds) false else switch (op) {
            .lt => try self.proveLe(b, a, 0),
            .lte => try self.proveLe(b, a, -1),
            .gt => try self.proveLe(a, b, 0),
            .gte => try self.proveLe(a, b, -1),
            .eq => try self.proveLe(a, b, -1) or try self.proveLe(b, a, -1),
            .ne => try self.proveLe(a, b, 0) and try self.proveLe(b, a, 0),
        };

        if ((holds or fails) and self.proof_assumed != 0) {
            // The proof rests on an unverified assumption; defer the fold
            // and model the compare as undecided this round.
            self.deferred_rewrites = true;
        } else if (holds or fails) {
            try self.recordProof(stmt);
            const truth: u16 = if (holds) 1 else 0;
            self.store.getCFStmtPtr(stmt).* = .{ .assign_tag = .{
                .target = s.target,
                .variant_index = truth,
                .discriminant = truth,
                .payload = null,
                .next = s.next,
            } };
            self.rewrites += 1;
            self.invalidateReads();
            try self.bind(s.target, .{ .node = try self.constNode(truth) });
            return;
        }

        if (!holds and !fails) try self.noteHoistDemands(stmt, op, a, b);
        const bool_node = try self.freshRoot(0, 1);
        try self.bind(s.target, .{ .node = bool_node, .pred = .{ .op = op, .a = a, .b = b } });
    }

    const ArithmeticProof = struct {
        proven: bool = false,
        result: ?NodeId = null,
        exact_sum: ?NodeId = null,
    };

    fn modelFamilyArith(self: *Pass, stmt: CFStmtId, s: anytype, args: anytype, arg_count: usize) ResourceError!void {
        const entry = CheckedArithmetic.classify(s.op) orelse unreachable; // the only caller's prong admits just the twelve family members
        const operand_layout = if (arg_count > 0) self.localLayout(GuardedList.at(args, 0)) else self.localLayout(s.target);
        const max = trackedIntMax(operand_layout);
        if (arg_count != 2 or max == null) {
            try self.bindFresh(s.target);
            return;
        }
        const lhs = try self.valueOf(GuardedList.at(args, 0));
        const rhs = try self.valueOf(GuardedList.at(args, 1));

        if (try self.foldSameSignConstantChain(stmt, s, args, entry, lhs, rhs, operand_layout, max.?)) return;

        self.proof_assumed = 0;
        var proof = try self.proveFamilyNoOverflow(entry.operation, lhs, rhs, operand_layout);
        if (!proof.proven) {
            if (self.pathNoOverflowFact(entry.operation, lhs, rhs, operand_layout)) |fact| {
                if (builtin.mode == .debug) self.last_claim = .{ .no_overflow = fact };
                proof = .{
                    .proven = true,
                    .result = proof.exact_sum orelse try self.survivingFamilyResult(entry.operation, lhs, rhs, max.?),
                    .exact_sum = proof.exact_sum,
                };
            }
        }
        const always_overflows = self.familyAlwaysOverflows(entry.operation, lhs, rhs, max.?);
        if (!proof.proven and !always_overflows) switch (entry.mode) {
            .crash_on_overflow, .overflows => try self.noteOverflowDemand(stmt, entry.operation, lhs, rhs, max.?),
            .wrap, .proven_cannot_overflow => {},
        };

        if (entry.mode == .crash_on_overflow and always_overflows) {
            try self.rewriteAsArithmeticCrash(stmt, entry.operation);
            return;
        }

        if (entry.mode == .overflows) {
            if ((proof.proven or always_overflows) and self.proof_assumed != 0) {
                self.deferred_rewrites = true;
            } else if (proof.proven or always_overflows) {
                const truth: u16 = @intFromBool(always_overflows);
                self.store.getCFStmtPtr(stmt).* = .{ .assign_tag = .{
                    .target = s.target,
                    .variant_index = truth,
                    .discriminant = truth,
                    .payload = null,
                    .next = s.next,
                } };
                self.rewrites += 1;
                self.invalidateReads();
                try self.bind(s.target, .{ .node = try self.constNode(truth) });
                return;
            }

            const bool_node = try self.freshRoot(0, 1);
            try self.bind(s.target, .{ .node = bool_node, .overflow_pred = .{
                .operation = entry.operation,
                .lhs = lhs,
                .rhs = rhs,
                .operand_layout = operand_layout,
                .predicate_stmt = stmt,
                .holds_fact = try self.overflowHoldsFact(entry.operation, lhs, rhs, max.?, proof.exact_sum),
            } });
            return;
        }

        if (proof.proven and entry.mode != .proven_cannot_overflow) {
            if (self.proof_assumed != 0) {
                self.deferred_rewrites = true;
            } else if (CheckedArithmetic.provenForm(s.op)) |proven| {
                try self.recordProof(stmt);
                const rc_effect = try self.store.addRcEffect(proven.rcEffect());
                const ptr = &self.store.getCFStmtPtr(stmt).assign_low_level;
                ptr.op = proven;
                ptr.rc_effect = rc_effect;
                self.rewrites += 1;
            }
        }

        var result = proof.result;
        if (result == null and entry.mode == .crash_on_overflow) {
            // Continuing past a surviving checked operation proves its result
            // exact even if its input ranges did not prove safety beforehand.
            result = proof.exact_sum orelse try self.survivingFamilyResult(entry.operation, lhs, rhs, max.?);
        }
        const result_node = result orelse try self.unknownFor(self.localLayout(s.target));
        try self.bind(s.target, .{
            .node = result_node,
            .arithmetic_chain = if (entry.mode == .crash_on_overflow and !proof.proven)
                self.constantArithmeticChain(stmt, entry.operation, args, lhs, rhs)
            else
                null,
        });
    }

    /// Bind the result of an integer operation outside the overflow
    /// families. Only unsigned operands are modeled; each result gets the
    /// range its operands' ranges allow, and the orderings it always has with
    /// its operands become facts.
    ///
    /// Division and remainder by zero crash in their checked forms, so past
    /// one the divisor is at least one; the plain forms are only ever the
    /// checked ones with that already proven. A checked form whose divisor is
    /// proven nonzero becomes the plain form.
    /// The unsigned arithmetic `modelUnsignedArith` models, by result shape;
    /// each member stands for the low-level ops whose results it bounds alike.
    const UnsignedArithOp = enum {
        division,
        remainder,
        shift_left,
        shift_right,
        bitwise_or,
        bitwise_xor,
        bitwise_not,
        bit_count,
        abs_diff,
    };

    fn modelUnsignedArith(self: *Pass, stmt: CFStmtId, s: anytype, args: anytype, arg_count: usize, op: UnsignedArithOp) ResourceError!void {
        const operand_layout = if (arg_count > 0) self.localLayout(GuardedList.at(args, 0)) else self.localLayout(s.target);
        const max = trackedIntMax(operand_layout) orelse {
            if (try self.bitCountResult(op, s.target, operand_layout)) return;
            return self.bindFresh(s.target);
        };
        const width: u7 = @intCast(std.math.log2_int(u128, @intCast(max + 1)));
        const a = (if (arg_count > 0) try self.valueOf(GuardedList.at(args, 0)) else null) orelse return self.bindFresh(s.target);
        const lo_a = self.absLoOf(a);
        const hi_a = @min(self.absHiOf(a), max);
        switch (op) {
            .bit_count => {
                const node = try self.rangeRoot(0, width);
                return self.bind(s.target, .{ .node = node });
            },
            .bitwise_not => {
                const node = try self.rangeRoot(max - hi_a, max - lo_a);
                return self.bind(s.target, .{ .node = node });
            },
            .division, .remainder, .shift_left, .shift_right, .bitwise_or, .bitwise_xor, .abs_diff => {},
        }
        if (arg_count != 2) return self.bindFresh(s.target);
        const b = try self.valueOf(GuardedList.at(args, 1));
        const lo_b = self.absLoOf(b);
        const hi_b = @min(self.absHiOf(b), max);
        const origin: FactOrigin = .{ .definition = stmt };
        switch (op) {
            .division => {
                try self.dischargeDivisor(stmt, s.op, b);
                try self.assertNonzeroDivisor(stmt, b);
                const divisor_lo = @max(lo_b, 1);
                const divisor_hi = @max(hi_b, 1);
                // Rounded up, so the bound covers a division that rounds up.
                const node = try self.rangeRoot(@divFloor(lo_a, divisor_hi), @divFloor(hi_a + divisor_lo - 1, divisor_lo));
                try self.addFact(self.orderingFact(node, a, 0, origin));
                return self.bind(s.target, .{ .node = node });
            },
            .remainder => {
                try self.dischargeDivisor(stmt, s.op, b);
                try self.assertNonzeroDivisor(stmt, b);
                const node = try self.rangeRoot(0, @max(0, @min(hi_a, hi_b - 1)));
                try self.addFact(self.orderingFact(node, a, 0, origin));
                try self.addFact(self.orderingFact(node, b, -1, origin));
                return self.bind(s.target, .{ .node = node });
            },
            .shift_right => {
                // The count is taken modulo the width.
                const node = if (self.constValueOf(b)) |count| blk: {
                    const shift: u7 = @intCast(@mod(count, width));
                    break :blk try self.rangeRoot(lo_a >> shift, hi_a >> shift);
                } else try self.rangeRoot(0, hi_a);
                try self.addFact(self.orderingFact(node, a, 0, origin));
                return self.bind(s.target, .{ .node = node });
            },
            .shift_left => {
                if (self.constValueOf(b)) |count| {
                    const shift: u7 = @intCast(@mod(count, width));
                    if (hi_a <= (max >> shift)) {
                        const node = try self.rangeRoot(lo_a << shift, hi_a << shift);
                        return self.bind(s.target, .{ .node = node });
                    }
                }
                return self.bindFresh(s.target);
            },
            .bitwise_or => {
                const node = try self.rangeRoot(@max(lo_a, lo_b), lowBitsMask(@max(hi_a, hi_b)));
                try self.addFact(self.orderingFact(a, node, 0, origin));
                try self.addFact(self.orderingFact(b, node, 0, origin));
                return self.bind(s.target, .{ .node = node });
            },
            .bitwise_xor => {
                const node = try self.rangeRoot(0, lowBitsMask(@max(hi_a, hi_b)));
                return self.bind(s.target, .{ .node = node });
            },
            .abs_diff => {
                const node = try self.rangeRoot(0, @max(0, hi_a - lo_b, hi_b - lo_a));
                return self.bind(s.target, .{ .node = node });
            },
            .bit_count, .bitwise_not => unreachable, // the unary switch above returned for these
        }
    }

    /// A fresh root over `lo..hi`. On a path no execution takes, the operand
    /// ranges can cross; the root is then empty and a single value stands in.
    fn rangeRoot(self: *Pass, lo: i128, hi: i128) ResourceError!NodeId {
        return self.freshRoot(@min(lo, hi), hi);
    }

    /// A bit count is at most its operand's width, whatever its signedness.
    fn bitCountResult(self: *Pass, op: UnsignedArithOp, target: LocalId, operand_layout: layout_mod.Idx) ResourceError!bool {
        if (op != .bit_count) return false;
        const width: i128 = switch (operand_layout) {
            .u8, .i8 => 8,
            .u16, .i16 => 16,
            .u32, .i32 => 32,
            .u64, .i64 => 64,
            .u128, .i128 => 128,
            .bool, .str, .f32, .f64, .dec, .opaque_ptr, .zst, .u8x16, .i8x16, .u16x8, .i16x8, .u32x4, .i32x4, .u64x2, .i64x2, .f32x4, .f64x2 => return false,
            _ => return false,
        };
        const node = try self.freshRoot(0, width);
        try self.bind(target, .{ .node = node });
        return true;
    }

    /// The smallest all-ones value at or above `value`.
    fn lowBitsMask(value: i128) i128 {
        if (value <= 0) return 0;
        const bits = std.math.log2_int(u128, @intCast(value)) + 1;
        return (@as(i128, 1) << bits) - 1;
    }

    /// Past a division or remainder the divisor is at least one.
    fn assertNonzeroDivisor(self: *Pass, stmt: CFStmtId, divisor: NodeId) ResourceError!void {
        const zero = try self.constantRoot();
        try self.addFact(self.orderingFact(zero, divisor, -1, .{ .definition = stmt }));
    }

    /// Rewrite a checked division or remainder whose divisor is proven at
    /// least one to its plain form.
    fn dischargeDivisor(self: *Pass, stmt: CFStmtId, op: LIR.LowLevel, divisor: NodeId) ResourceError!void {
        const plain = CheckedArithmetic.uncheckedOp(op) orelse return;
        const one = try self.constNode(1);
        self.proof_assumed = 0;
        if (!try self.proveLe(one, divisor, 0)) return;
        if (self.proof_assumed != 0) {
            self.deferred_rewrites = true;
            return;
        }
        try self.recordProof(stmt);
        const ptr = &self.store.getCFStmtPtr(stmt).assign_low_level;
        ptr.op = plain;
        ptr.rc_effect = try self.store.addRcEffect(plain.rcEffect());
        self.rewrites += 1;
    }

    /// The ordering an unsigned overflow predicate's true edge asserts: a
    /// difference overflows when the subtrahend exceeds the minuend, a sum
    /// when the operands' mathematical sum exceeds the type's maximum, and a
    /// product by a positive constant when the other operand exceeds the
    /// maximum divided by that constant. A product of two dynamic values has
    /// no such ordering. The origin is replaced by the switch that asserts it.
    fn overflowHoldsFact(self: *Pass, operation: CheckedArithmetic.Operation, lhs: NodeId, rhs: NodeId, max: i128, exact_sum: ?NodeId) ResourceError!?Fact {
        const zero = try self.constantRoot();
        switch (operation) {
            .sub => return self.orderingFact(lhs, rhs, -1, .meet),
            .add => {
                if (self.constValueOf(rhs)) |constant| return self.orderingFact(zero, lhs, constant - max - 1, .meet);
                if (self.constValueOf(lhs)) |constant| return self.orderingFact(zero, rhs, constant - max - 1, .meet);
                const sum = exact_sum orelse (try self.sumNode(lhs, rhs)) orelse return null;
                return self.orderingFact(zero, sum, -max - 1, .meet);
            },
            .mul => {
                const constant, const other = if (self.constValueOf(rhs)) |c|
                    .{ c, lhs }
                else if (self.constValueOf(lhs)) |c|
                    .{ c, rhs }
                else
                    return null;
                if (constant < 1) return null;
                return self.orderingFact(zero, other, -@divFloor(max, constant) - 1, .meet);
            },
        }
    }

    fn constantArithmeticChain(
        self: *const Pass,
        stmt: CFStmtId,
        operation: CheckedArithmetic.Operation,
        args: anytype,
        lhs: NodeId,
        rhs: NodeId,
    ) ?ArithmeticChain {
        return switch (operation) {
            .add => if (self.constValueOf(rhs)) |constant|
                .{ .operation = .add, .base = GuardedList.at(args, 0), .constant = constant, .stmt = stmt }
            else if (self.constValueOf(lhs)) |constant|
                .{ .operation = .add, .base = GuardedList.at(args, 1), .constant = constant, .stmt = stmt }
            else
                null,
            .sub => if (self.constValueOf(rhs)) |constant|
                .{ .operation = .sub, .base = GuardedList.at(args, 0), .constant = constant, .stmt = stmt }
            else
                null,
            .mul => null,
        };
    }

    fn foldSameSignConstantChain(
        self: *Pass,
        stmt: CFStmtId,
        s: anytype,
        args: anytype,
        entry: CheckedArithmetic.FamilyEntry,
        lhs: NodeId,
        rhs: NodeId,
        operand_layout: layout_mod.Idx,
        max: i128,
    ) ResourceError!bool {
        if (entry.mode != .crash_on_overflow or (entry.operation != .add and entry.operation != .sub)) return false;

        var inner_local: LocalId = undefined;
        var outer_constant_local: LocalId = undefined;
        var outer_constant: i128 = undefined;
        if (entry.operation == .add) {
            if (self.constValueOf(rhs)) |constant| {
                inner_local = GuardedList.at(args, 0);
                outer_constant_local = GuardedList.at(args, 1);
                outer_constant = constant;
            } else if (self.constValueOf(lhs)) |constant| {
                inner_local = GuardedList.at(args, 1);
                outer_constant_local = GuardedList.at(args, 0);
                outer_constant = constant;
            } else return false;
        } else {
            outer_constant = self.constValueOf(rhs) orelse return false;
            inner_local = GuardedList.at(args, 0);
            outer_constant_local = GuardedList.at(args, 1);
        }
        if (outer_constant < 0 or outer_constant > max) return false;

        const chain = (self.lookup(inner_local) orelse return false).arithmetic_chain orelse return false;
        if (chain.operation != entry.operation or chain.constant < 0 or chain.constant > max) return false;

        const inner_stmt = self.store.getCFStmtImmediate(chain.stmt);
        if (std.meta.activeTag(inner_stmt.*) != .assign_low_level) return false;
        const inner = inner_stmt.assign_low_level;
        if (inner.target != inner_local) return false;
        const outer_literal_stmt = self.literalDefinitionOnPath(inner.next, stmt, outer_constant_local) orelse return false;
        const read_counts = (try self.ensureReadCounts()) orelse return false;
        if (read_counts.get(inner_local) != 1 or read_counts.get(outer_constant_local) != 1) return false;
        const inner_entry = CheckedArithmetic.classify(inner.op) orelse return false;
        if (inner_entry.operation != entry.operation or inner_entry.mode != .crash_on_overflow) return false;

        const wrapping_op = CheckedArithmetic.member(entry.operation, .wrap);
        const wrapping_effect = try self.store.addRcEffect(wrapping_op.rcEffect());
        self.store.getCFStmtPtr(chain.stmt).assign_low_level.op = wrapping_op;
        self.store.getCFStmtPtr(chain.stmt).assign_low_level.rc_effect = wrapping_effect;

        if (outer_constant > max - chain.constant) {
            try self.rewriteAsArithmeticCrash(stmt, entry.operation);
            return true;
        }
        const combined_constant = chain.constant + outer_constant;
        const combined_literal = try self.store.addStmtRow(LIR.I128Literal, .{ .value = combined_constant, .layout_idx = operand_layout });
        self.store.getCFStmtPtr(outer_literal_stmt).assign_literal.value = .{ .i128_literal = combined_literal };
        const combined_args = try self.store.addLocalSpan(&.{ chain.base, outer_constant_local });
        self.store.getCFStmtPtr(stmt).assign_low_level.args = combined_args;
        self.rewrites += 1;
        self.invalidateReads();

        const result = (try self.survivingFamilyResult(entry.operation, lhs, rhs, max)) orelse
            try self.unknownFor(self.localLayout(s.target));
        try self.bind(s.target, .{ .node = result, .arithmetic_chain = .{
            .operation = entry.operation,
            .base = chain.base,
            .constant = combined_constant,
            .stmt = stmt,
        } });
        return true;
    }

    fn literalDefinitionOnPath(self: *const Pass, start: CFStmtId, target: CFStmtId, local: LocalId) ?CFStmtId {
        var current = start;
        var remaining = self.store.cfStmtCount();
        var definition: ?CFStmtId = null;
        while (remaining > 0) : (remaining -= 1) {
            if (current == target) return definition;
            const stmt = self.store.getCFStmtImmediate(current);
            if (std.meta.activeTag(stmt.*) != .assign_literal) return null;
            const literal = stmt.assign_literal;
            if (literal.target == local) definition = current;
            current = literal.next;
        }
        return null;
    }

    fn proveFamilyNoOverflow(
        self: *Pass,
        operation: CheckedArithmetic.Operation,
        lhs: NodeId,
        rhs: NodeId,
        operand_layout: layout_mod.Idx,
    ) ResourceError!ArithmeticProof {
        if (builtin.mode == .debug) self.last_claim = null;
        const max = trackedIntMax(operand_layout) orelse return .{};
        const lhs_lo = self.absLoOf(lhs);
        const lhs_hi = self.absHiOf(lhs);
        const rhs_lo = self.absLoOf(rhs);
        const rhs_hi = self.absHiOf(rhs);

        switch (operation) {
            .add => {
                // This numeric proof handles two dynamic unsigned operands
                // without allocating a symbolic limit node.
                if (lhs_lo >= 0 and rhs_lo >= 0 and rhs_hi <= max and lhs_hi <= max - rhs_hi) {
                    const result = if (self.constValueOf(rhs)) |c|
                        try self.derived(lhs, c)
                    else if (self.constValueOf(lhs)) |c|
                        try self.derived(rhs, c)
                    else
                        (try self.sumNode(lhs, rhs)) orelse try self.freshRoot(lhs_lo + rhs_lo, lhs_hi + rhs_hi);
                    return .{ .proven = true, .result = result };
                }

                if (self.constValueOf(rhs)) |c| {
                    if (c >= 0 and c <= max) {
                        if (try self.proveLe(lhs, try self.constNode(max - c), 0)) return .{ .proven = true, .result = try self.derived(lhs, c) };
                    }
                } else if (self.constValueOf(lhs)) |c| {
                    if (c >= 0 and c <= max) {
                        if (try self.proveLe(rhs, try self.constNode(max - c), 0)) return .{ .proven = true, .result = try self.derived(rhs, c) };
                    }
                } else if (lhs_lo >= 0 and rhs_lo >= 0) {
                    // Two dynamic operands: the exact sum fits when the facts
                    // bound it, typically through another sum of a shared
                    // operand that a guard already placed below a length.
                    if (try self.sumNode(lhs, rhs)) |sum| {
                        if (try self.proveLe(sum, try self.constNode(max), 0)) return .{ .proven = true, .result = sum, .exact_sum = sum };
                        return .{ .exact_sum = sum };
                    }
                }
            },
            .sub => {
                if (lhs_lo >= rhs_hi or try self.proveLe(rhs, lhs, 0)) {
                    const result = if (rhs_lo >= 0) try self.derivedRange(lhs, -rhs_hi, -rhs_lo) else null;
                    return .{ .proven = result != null, .result = result };
                }
            },
            .mul => {
                if (try self.mulConstExactNodes(lhs, rhs, operand_layout)) |result| return .{ .proven = true, .result = result };
                // Two operands the path's facts bound by literals: the
                // product of the bounds fits. A bound resting on an
                // assumption proves nothing yet, since a product's range
                // names no assumption; the round asks for another.
                if (lhs_lo < 0 or rhs_lo < 0) return .{};
                if (!self.rootHasFacts(self.rootOf(lhs)) and !self.rootHasFacts(self.rootOf(rhs))) return .{};
                const lhs_bound = try self.factCeiling(lhs);
                const rhs_bound = try self.factCeiling(rhs);
                if (lhs_bound.hi != 0 and rhs_bound.hi > @divFloor(max, lhs_bound.hi)) return .{};
                if (lhs_bound.assumed or rhs_bound.assumed) {
                    self.deferred_rewrites = true;
                    return .{};
                }
                // A floor is taken no higher than its ceiling, so the floors'
                // product fits wherever the ceilings' does.
                const least = @min(lhs_lo, lhs_bound.hi) * @min(rhs_lo, rhs_bound.hi);
                return .{ .proven = true, .result = try self.freshRoot(least, lhs_bound.hi * rhs_bound.hi) };
            },
        }
        return .{};
    }

    /// The least literal the path's facts put a value at or below, and
    /// whether reaching it passed an unverified assumption.
    fn factCeiling(self: *Pass, id: NodeId) ResourceError!struct { hi: i128, assumed: bool } {
        const node = self.nodes.items[id];
        self.query_used = 0;
        try self.relaxFresh(node.root, .forward);
        return .{ .hi = clampSlack(self.hiConstReached(node.root) + node.off_hi), .assumed = self.query_used != 0 };
    }

    fn pathNoOverflowFact(
        self: *const Pass,
        operation: CheckedArithmetic.Operation,
        lhs: NodeId,
        rhs: NodeId,
        operand_layout: layout_mod.Idx,
    ) ?NoOverflowFact {
        var i = self.no_overflow_facts.items.len;
        while (i > 0) {
            i -= 1;
            const fact = self.no_overflow_facts.items[i];
            const predicate = fact.predicate;
            if (predicate.operation != operation or predicate.operand_layout != operand_layout) continue;
            if (self.sameValue(predicate.lhs, lhs) and self.sameValue(predicate.rhs, rhs)) return fact;
            if ((operation == .add or operation == .mul) and self.sameValue(predicate.lhs, rhs) and self.sameValue(predicate.rhs, lhs)) return fact;
        }
        return null;
    }

    fn survivingFamilyResult(self: *Pass, operation: CheckedArithmetic.Operation, lhs: NodeId, rhs: NodeId, max: i128) ResourceError!?NodeId {
        return switch (operation) {
            .add => if (self.constValueOf(rhs)) |c|
                try self.derived(lhs, c)
            else if (self.constValueOf(lhs)) |c|
                try self.derived(rhs, c)
            else
                try self.sumNode(lhs, rhs),
            .sub => blk: {
                const rhs_lo = self.absLoOf(rhs);
                const rhs_hi = self.absHiOf(rhs);
                break :blk if (rhs_lo >= 0) try self.derivedRange(lhs, -rhs_hi, -rhs_lo) else null;
            },
            .mul => blk: {
                // Continuing past a surviving checked unsigned `x * k` (constant `k >= 2`)
                // guarantees `x <= floor(max / k)`, so `x * k <= floor(max / k) * k` (exact multiple of `k`).
                var factor: i128 = 0;
                var operand: NodeId = undefined;
                if (self.constValueOf(rhs)) |c| {
                    if (c < 2) break :blk null;
                    factor = c;
                    operand = lhs;
                } else if (self.constValueOf(lhs)) |c| {
                    if (c < 2) break :blk null;
                    factor = c;
                    operand = rhs;
                } else {
                    break :blk null;
                }
                const max_q = @divTrunc(max, factor);
                const max_exact = max_q * factor;
                const op_lo = self.absLoOf(operand);
                const op_hi = self.absHiOf(operand);
                const hi_res = if (op_hi <= 0) 0 else if (op_hi <= max_q) op_hi * factor else max_exact;
                const lo_res = if (op_lo <= 0) 0 else if (op_lo <= max_q) @min(op_lo * factor, hi_res) else hi_res;
                break :blk try self.rangeRoot(lo_res, hi_res);
            },
        };
    }

    fn familyAlwaysOverflows(self: *const Pass, operation: CheckedArithmetic.Operation, lhs: NodeId, rhs: NodeId, max: i128) bool {
        const a = self.constValueOf(lhs) orelse return false;
        const b = self.constValueOf(rhs) orelse return false;
        return switch (operation) {
            .add => b > max or a > max - b,
            .sub => a < b,
            .mul => b != 0 and a > @divTrunc(max, b),
        };
    }

    fn rewriteAsArithmeticCrash(self: *Pass, stmt: CFStmtId, operation: CheckedArithmetic.Operation) ResourceError!void {
        const op = CheckedArithmetic.member(operation, .crash_on_overflow);
        const message = CheckedArithmetic.overflowMessage(op) orelse unreachable; // op is a family member, and overflowMessage covers every family member
        self.store.getCFStmtPtr(stmt).* = .{ .crash = .{
            .msg = .{ .literal = try self.store.insertString(message) },
        } };
        self.rewrites += 1;
        self.invalidatePrescan();
    }

    fn mulConstExactNodes(self: *Pass, lhs: NodeId, rhs: NodeId, target_layout: layout_mod.Idx) ResourceError!?NodeId {
        const max = trackedIntMax(target_layout) orelse return null;
        var factor: i128 = undefined;
        var operand: NodeId = undefined;
        if (self.constValueOf(rhs)) |c| {
            factor = c;
            operand = lhs;
        } else if (self.constValueOf(lhs)) |c| {
            factor = c;
            operand = rhs;
        } else return null;
        if (factor < 0) return null;
        const lo = self.absLoOf(operand);
        const hi = self.absHiOf(operand);
        if (lo < 0) return null;
        if (factor != 0 and hi > @divTrunc(max, factor)) return null;
        return try self.freshRoot(lo * factor, hi * factor);
    }
};

/// Debug-only certification helpers, deliberately independent of the pass's
/// own walk: dominance is answered by deleted-node reachability over a freshly
/// built successor graph, and implication by a dense all-pairs closure.
const RangeProveCertify = struct {
    const Graph = struct {
        allocator: Allocator,
        root: CFStmtId,
        succs: collections.DenseMap(CFStmtId, []CFStmtId),

        fn deinit(self: *Graph) void {
            var it = self.succs.valueIterator();
            while (it.next()) |list| self.allocator.free(list.*);
            self.succs.deinit();
        }

        /// `a` dominates `b` when every path from the root to `b` passes
        /// through `a`: removing `a` must make `b` unreachable.
        fn dominates(self: *Graph, a: CFStmtId, b: CFStmtId) bool {
            if (a == b) return true;
            var seen = collections.DenseMap(CFStmtId, void).init(self.allocator);
            defer seen.deinit();
            var stack = std.ArrayList(CFStmtId).empty;
            defer stack.deinit(self.allocator);
            if (self.root == a) return true;
            stack.append(self.allocator, self.root) catch return false;
            seen.put(self.root, {}) catch return false;
            while (stack.pop()) |current| {
                const succs = self.succs.get(current) orelse continue;
                for (succs) |succ| {
                    if (succ == a) continue;
                    if (succ == b) return false;
                    if (seen.contains(succ)) continue;
                    seen.put(succ, {}) catch return false;
                    stack.append(self.allocator, succ) catch return false;
                }
            }
            return true;
        }
    };

    fn dominators(allocator: Allocator, store: *const LirStore, body: CFStmtId) ResourceError!Graph {
        var graph = Graph{
            .allocator = allocator,
            .root = body,
            .succs = collections.DenseMap(CFStmtId, []CFStmtId).init(allocator),
        };
        errdefer graph.deinit();

        var join_bodies = collections.DenseMap(JoinPointId, CFStmtId).init(allocator);
        defer join_bodies.deinit();

        var stack = std.ArrayList(CFStmtId).empty;
        defer stack.deinit(allocator);
        var list = std.ArrayList(CFStmtId).empty;
        defer list.deinit(allocator);

        const Edges = struct {
            list: *std.ArrayList(CFStmtId),
            allocator: Allocator,

            fn push(edges: *@This(), succ: CFStmtId) Allocator.Error!void {
                try edges.list.append(edges.allocator, succ);
            }
        };
        var edges: Edges = .{ .list = &list, .allocator = allocator };

        try stack.append(allocator, body);
        while (stack.pop()) |current| {
            if (graph.succs.contains(current)) continue;
            list.clearRetainingCapacity();
            const stmt = store.getCFStmtImmediate(current);
            switch (stmt.*) {
                .join => |t| try join_bodies.put(t.id, t.body),
                .jump => |t| if (join_bodies.get(t.target)) |target_body| try list.append(allocator, target_body),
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
                .arena_enter,
                .arena_exit,
                .switch_stmt,
                .switch_initialized_payload,
                .str_match,
                .str_match_set,
                .ret,
                .crash,
                => {},
            }
            try BodyClone.forEachFlowSuccessor(store, stmt.*, &edges, Edges.push);
            const owned = try allocator.dupe(CFStmtId, list.items);
            try graph.succs.put(current, owned);
            for (owned) |succ| try stack.append(allocator, succ);
        }
        return graph;
    }

    /// Verify that the recorded edge is the False arm of the recorded
    /// overflow predicate's Bool switch.
    fn isFalseOverflowEdge(store: *const LirStore, fact: NoOverflowFact) bool {
        const predicate_stmt = store.getCFStmtImmediate(fact.predicate.predicate_stmt);
        if (std.meta.activeTag(predicate_stmt.*) != .assign_low_level) return false;
        const predicate = predicate_stmt.assign_low_level;
        const entry = CheckedArithmetic.classify(predicate.op) orelse return false;
        if (entry.mode != .overflows or entry.operation != fact.predicate.operation) return false;

        const switch_stmt = store.getCFStmtImmediate(fact.switch_stmt);
        if (std.meta.activeTag(switch_stmt.*) != .switch_stmt) return false;
        const bool_switch = switch_stmt.switch_stmt;
        if (bool_switch.cond != predicate.target) return false;

        const branches = store.getCFSwitchBranches(bool_switch.branches);
        const branch_count = GuardedList.borrowLen(branches);
        for (0..branch_count) |index| {
            const branch = GuardedList.at(branches, index);
            if (branch.value == 0 and branch.body == fact.edge_head) return true;
        }
        return branch_count == 1 and
            GuardedList.at(branches, 0).value == 1 and
            bool_switch.default_branch == fact.edge_head;
    }

    /// Re-derive `value(ra) <= value(rb) + m` from the snapshot facts and the
    /// root nodes' constant bounds, by dense all-pairs shortest offsets.
    fn implies(allocator: Allocator, facts: []const Fact, nodes: []const Node, ra: NodeId, rb: NodeId, m: i128) bool {
        if (ra == rb) return m >= 0;

        var roots = std.ArrayList(NodeId).empty;
        defer roots.deinit(allocator);
        var index_of = collections.DenseMap(NodeId, usize).init(allocator);
        defer index_of.deinit();
        const add_root = struct {
            fn add(list: *std.ArrayList(NodeId), map: *collections.DenseMap(NodeId, usize), alloc: Allocator, id: NodeId) bool {
                const entry = map.getOrPut(id) catch return false;
                if (!entry.found_existing) {
                    entry.value_ptr.* = list.items.len;
                    list.append(alloc, id) catch return false;
                }
                return true;
            }
        }.add;
        if (!add_root(&roots, &index_of, allocator, ra)) return false;
        if (!add_root(&roots, &index_of, allocator, rb)) return false;
        for (facts) |fact| {
            if (!add_root(&roots, &index_of, allocator, fact.a)) return false;
            if (!add_root(&roots, &index_of, allocator, fact.b)) return false;
        }

        const n = roots.items.len;
        const infinite = std.math.maxInt(i128);
        const dist = allocator.alloc(i128, n * n) catch return false;
        defer allocator.free(dist);
        @memset(dist, infinite);
        for (0..n) |i| dist[i * n + i] = 0;
        for (facts) |fact| {
            const i = index_of.get(fact.a).?;
            const j = index_of.get(fact.b).?;
            if (fact.c < dist[i * n + j]) dist[i * n + j] = fact.c;
        }
        for (0..n) |k| {
            for (0..n) |i| {
                if (dist[i * n + k] == infinite) continue;
                for (0..n) |j| {
                    if (dist[k * n + j] == infinite) continue;
                    const through = dist[i * n + k] + dist[k * n + j];
                    if (through < dist[i * n + j]) dist[i * n + j] = through;
                }
            }
        }

        const ia = index_of.get(ra).?;
        const ib = index_of.get(rb).?;
        if (dist[ia * n + ib] != infinite and dist[ia * n + ib] <= m) return true;

        // Constant route: the tightest reachable upper bound of ra against
        // the tightest reverse-reachable lower bound of rb.
        var hi: i128 = nodes[ra].hi;
        var lo: i128 = nodes[rb].lo;
        for (0..n) |j| {
            if (dist[ia * n + j] != infinite) {
                const through = nodes[roots.items[j]].hi;
                if (through != std.math.maxInt(i128) and through + dist[ia * n + j] < hi) {
                    hi = through + dist[ia * n + j];
                }
            }
            if (dist[j * n + ib] != infinite) {
                const through = nodes[roots.items[j]].lo - dist[j * n + ib];
                if (through > lo) lo = through;
            }
        }
        return hi <= lo + m;
    }
};
