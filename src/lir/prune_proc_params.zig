//! Pre-ARC interprocedural pruning of unread procedure parameters and unused
//! struct-parameter fields on closed-world internal `.roc` procedures.
//!
//! When an internal procedure never reads one of its parameters—or only reads
//! a strict subset of a struct-typed parameter's fields—leaving the unread
//! argument or whole struct on the call site extends the unread value's
//! lifetime past earlier consuming operations in the caller (such as
//! `List.set`). ARC must then retain the value for the consuming operation so
//! the later call site still sees a live argument, raising the runtime
//! reference count to 2 and turning an in-place mutation into a full copy.
//!
//! This pass runs after `ReachableProcs` and `ScopedGvn`, and before
//! `SinkPure`, `ErasedOwner`, and `Arc.insert`, in optimized LIR pipelines:
//! - Only closed-world, non-escaping internal `.roc` procedures are eligible:
//!   not roots, exports, module workers, external/linked/hosted/static-init
//!   procedures, stable-signature or site-keyed procedures, procedures with
//!   erased-callable or dynamic-result ABI slots, procedures with dynamic
//!   parameters, or procedures referenced by `proc_ref`, packed erased
//!   functions, dynamic closures, const plans, static data, comptime sites, or
//!   frozen data relocations.
//! - Dead-parameter liveness is solved to an exact monotone fixed point across
//!   direct calls and single-definition pure `.local` copies: a parameter only
//!   forwarded to dead callee parameters (including across mutual or self
//!   recursion) is dead and removed from both the callee and every call site.
//! - Struct-parameter narrowing replaces a struct-typed parameter read solely
//!   via `assign_ref(.field)` on a strict subset of its fields, none of them
//!   refcounted, with per-field parameters (when either a single field
//!   survives, or an unused field contains refcounted data and at most
//!   `max_narrowed_fields` fields survive, while keeping the callee's total
//!   parameter count within the positions whose ownership ARC solves,
//!   `LIR.tracked_param_count`). Call sites project the live fields
//!   immediately before the call.
//! - After each rewriting round, `ScopedGvn.runProcs` cleans up touched
//!   procedures—deleting dead copies of dropped arguments, beta-reducing
//!   newly projected `assign_struct` arguments, and pruning newly dead join
//!   parameters—and rounds repeat until a fixed point is reached.

const std = @import("std");
const builtin = @import("builtin");
const base = @import("base");
const collections = @import("collections");
const core = @import("lir_core");
const layout_mod = @import("layout");
const BodyClone = @import("body_clone.zig");
const ScopedGvn = @import("scoped_gvn.zig");

const Allocator = std.mem.Allocator;
const LIR = core.LIR;
const LirProgram = core.Program;
const LirStore = core.LirStore;
const CFStmtId = LIR.CFStmtId;
const LocalId = LIR.LocalId;
const LirProcSpecId = LIR.LirProcSpecId;
const GuardedList = collections.GuardedList;

/// Maximum field count of a struct parameter considered for narrowing.
const max_struct_fields = 64;

/// Maximum surviving field parameters when narrowing a multi-field struct
/// parameter that drops at least one refcounted field.
const max_narrowed_fields = 16;

/// Aggregate counters returned by `run` for tests and diagnostics.
pub const Stats = struct {
    /// Total unread parameters dropped across all rounds.
    pruned_params: usize = 0,
    /// Total struct parameters narrowed to their live fields across all rounds.
    narrowed_struct_params: usize = 0,
    /// Total procedure signature rewrites across all rounds.
    rewritten_procs: usize = 0,
    /// Total direct call sites rewritten across all rounds.
    rewritten_calls: usize = 0,
    /// Number of rounds that made progress.
    rounds: usize = 0,
};

/// Prune unread parameters and narrow partially-read struct parameters across
/// every eligible closed-world procedure in `result`, iterating with
/// `ScopedGvn.runProcs` on touched procedures until a fixed point.
pub fn run(
    allocator: Allocator,
    result: *LirProgram.Result,
    frozen: ?*const LirProgram.FrozenStaticData,
    guarded_static_slots: ?*const std.DynamicBitSetUnmanaged,
) Allocator.Error!Stats {
    var stats: Stats = .{};
    while (true) {
        const round_stats = try runRound(allocator, result, frozen, guarded_static_slots);
        if (round_stats.pruned_params == 0 and round_stats.narrowed_struct_params == 0) break;
        stats.pruned_params += round_stats.pruned_params;
        stats.narrowed_struct_params += round_stats.narrowed_struct_params;
        stats.rewritten_procs += round_stats.rewritten_procs;
        stats.rewritten_calls += round_stats.rewritten_calls;
        stats.rounds += 1;
    }
    return stats;
}

const ParamAction = union(enum) {
    keep,
    drop,
    narrow: struct {
        struct_idx: layout_mod.RecordIdx,
        used_mask: u64,
        /// Start index in `Round.narrow_field_locals` (one entry per set bit in
        /// `used_mask`, in ascending field-index order).
        new_locals_start: u32,
        new_locals_len: u32,
    },
};

const ProcPlan = struct {
    changed: bool = false,
    actions_start: u32 = 0,
    actions_len: u32 = 0,
};

const EdgeNode = struct {
    target_key: u64,
    next: collections.OptionalU32,
};

const DeadCopy = struct {
    stmt_id: CFStmtId,
    target_key: u64,
};

const FieldReadCheck = struct {
    failed: bool = false,
    used_mask: u64 = 0,
};

const ProcFieldUse = struct {
    param_to_slot: collections.DenseMap(LocalId, u32),
    checks: std.ArrayList(FieldReadCheck) = .empty,

    fn init(allocator: Allocator) ProcFieldUse {
        return .{ .param_to_slot = collections.DenseMap(LocalId, u32).init(allocator) };
    }

    fn deinit(self: *ProcFieldUse, allocator: Allocator) void {
        self.param_to_slot.deinit();
        self.checks.deinit(allocator);
    }
};

fn procLocalKey(proc_idx: usize, local: LocalId) u64 {
    return (@as(u64, @intCast(proc_idx)) << 32) | @as(u64, @backingInt(local));
}

fn isProcHeaderEligible(store: *const LirStore, proc_id: LirProcSpecId) bool {
    const spec = store.getProcSpecImmediate(proc_id);
    if (spec.body == .none) return false;
    if (spec.abi != .roc) return false;
    if (spec.external or spec.linked or spec.exported or spec.module_worker or spec.stable_signature) return false;
    if (spec.code_key != null) return false;
    if (spec.hosted.get() != null or spec.is_static_initializer) return false;
    if (spec.erased_reuse_arg != .none or spec.erased_call_args != .none or spec.erased_capture_arg != .none) return false;
    if (spec.dyn_result != .none) return false;
    const args = store.getLocalSpan(spec.args);
    const arg_len = GuardedList.borrowLen(args);
    if (arg_len == 0) return false;
    for (0..arg_len) |i| {
        const arg = GuardedList.at(args, i);
        if (store.getLocal(arg).dyn != null) return false;
        for (0..i) |prev| {
            if (GuardedList.at(args, prev) == arg) return false;
        }
    }
    return true;
}

fn markPinnedFromProgram(
    eligible: []bool,
    result: *const LirProgram.Result,
    frozen: ?*const LirProgram.FrozenStaticData,
) void {
    const pin = struct {
        fn f(elig: []bool, proc_id: LirProcSpecId) void {
            const idx = @backingInt(proc_id);
            if (idx < elig.len) elig[idx] = false;
        }
    }.f;

    for (result.root_procs.items) |p| pin(eligible, p);
    for (result.exported_procs.items) |p| pin(eligible, p);
    for (result.const_roots.items) |r| pin(eligible, r.proc);
    for (result.literal_roots.items) |r| pin(eligible, r.proc);
    for (result.requested_layouts.items) |r| {
        if (r.initializer.get()) |p| pin(eligible, p);
    }
    for (result.static_data_values.items) |v| {
        if (v.initializer.get()) |p| pin(eligible, p);
        if (v.parts) |parts| {
            if (parts.kind == .callable) pin(eligible, parts.kind.callable.proc);
        }
        if (v.callable.get()) |p| pin(eligible, p);
    }
    for (result.erased_fns.items) |set| {
        for (set.entries) |entry| pin(eligible, entry.entry);
    }
    for (result.comptime_sites.items) |site| pin(eligible, site.proc);
    if (frozen) |data| {
        for (data.exports) |exp| {
            for (exp.relocations) |rel| {
                if (rel.procedure.get()) |p| pin(eligible, p);
            }
        }
    }
}

fn runRound(
    allocator: Allocator,
    result: *LirProgram.Result,
    frozen: ?*const LirProgram.FrozenStaticData,
    guarded_static_slots: ?*const std.DynamicBitSetUnmanaged,
) Allocator.Error!Stats {
    const store = &result.store;
    const layouts = &result.layouts;
    const proc_count = store.procSpecCount();
    if (proc_count == 0) return .{};

    const eligible = try allocator.alloc(bool, proc_count);
    defer allocator.free(eligible);
    for (0..proc_count) |i| {
        eligible[i] = isProcHeaderEligible(store, @fromBackingInt(@as(u32, @intCast(i))));
    }
    markPinnedFromProgram(eligible, result, frozen);

    // Collect reachable statements per procedure, detect any shared statements
    // across procedures, and pin procedures whose addresses escape.
    const proc_stmts = try allocator.alloc(std.ArrayList(CFStmtId), proc_count);
    defer {
        for (proc_stmts) |*list| list.deinit(allocator);
        allocator.free(proc_stmts);
    }
    @memset(proc_stmts, .empty);

    const stmt_owner = try allocator.alloc(collections.OptionalU32, store.cfStmtCount());
    defer allocator.free(stmt_owner);
    @memset(stmt_owner, .none);

    var any_eligible = false;
    for (eligible) |e| {
        if (e) {
            any_eligible = true;
            break;
        }
    }
    if (!any_eligible) return .{};

    for (0..proc_count) |proc_idx| {
        const proc_id: LirProcSpecId = @fromBackingInt(@as(u32, @intCast(proc_idx)));
        const body = store.getProcSpecImmediate(proc_id).body.get() orelse continue;
        var walk = try BodyClone.ReachableStmts.initWithAllocator(store, body, allocator);
        defer walk.deinit();
        while (try walk.next()) |stmt_id| {
            try proc_stmts[proc_idx].append(allocator, stmt_id);
            const raw_stmt = @backingInt(stmt_id);
            if (stmt_owner[raw_stmt].get()) |prev_owner| {
                if (prev_owner != proc_idx) {
                    eligible[prev_owner] = false;
                    eligible[proc_idx] = false;
                }
            } else {
                stmt_owner[raw_stmt] = .some(@intCast(proc_idx));
            }
            switch (store.getCFStmt(stmt_id)) {
                .assign_literal => |lit| {
                    if (lit.value == .proc_ref) {
                        const target = @backingInt(lit.value.proc_ref);
                        if (target < proc_count) eligible[target] = false;
                    }
                },
                .assign_packed_erased_fn => |packed_fn| {
                    const target = @backingInt(store.stmtRow(packed_fn.data).proc);
                    if (target < proc_count) eligible[target] = false;
                },
                .dyn => |dyn| switch (store.stmtRow(dyn.data)) {
                    .closure => |c| {
                        const target = @backingInt(c.proc);
                        if (target < proc_count) eligible[target] = false;
                    },
                    .frame_alloc, .table_entry, .copy, .field_addr, .list_item_addr, .box_payload_addr, .tag_discriminant, .tag_payload_addr, .record, .record_update, .tag, .list, .box, .eq, .hash, .inspect, .call_erased, .view, .adapt, .erased_slot => {},
                },
                .assign_call => |call| {
                    const callee_idx = @backingInt(call.proc);
                    if (callee_idx < proc_count) {
                        const callee_args = store.getLocalSpan(store.getProcSpecImmediate(call.proc).args);
                        std.debug.assert(GuardedList.borrowLen(store.getLocalSpan(call.args)) == GuardedList.borrowLen(callee_args));
                    }
                },
                .init_uninitialized,
                .assign_ref,
                .assign_call_erased,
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
                .jump,
                .ret,
                .crash,
                => {},
            }
        }
    }

    any_eligible = false;
    for (eligible) |e| {
        if (e) {
            any_eligible = true;
            break;
        }
    }
    if (!any_eligible) return .{};

    // Build per-proc definition counts & metadata-observed locals, plus the
    // interprocedural reverse-dependency graph for parameter liveness.
    var live_set = std.AutoHashMapUnmanaged(u64, void).empty;
    defer live_set.deinit(allocator);
    var worklist = std.ArrayList(u64).empty;
    defer worklist.deinit(allocator);
    var rev_head = std.AutoHashMapUnmanaged(u64, u32).empty;
    defer rev_head.deinit(allocator);
    var rev_edges = std.ArrayList(EdgeNode).empty;
    defer rev_edges.deinit(allocator);

    const proc_dead_copies = try allocator.alloc(std.ArrayList(DeadCopy), proc_count);
    defer {
        for (proc_dead_copies) |*list| list.deinit(allocator);
        allocator.free(proc_dead_copies);
    }
    @memset(proc_dead_copies, .empty);

    // Track per-proc pinned locals (defined in body or observed outside operand
    // positions) for eligible procedures so struct-narrowing also checks them.
    const proc_pinned_params = try allocator.alloc(std.DynamicBitSetUnmanaged, proc_count);
    defer {
        for (proc_pinned_params) |*bs| bs.deinit(allocator);
        allocator.free(proc_pinned_params);
    }
    @memset(proc_pinned_params, .{});

    var def_counts = collections.DenseMap(LocalId, u32).init(allocator);
    defer def_counts.deinit();
    var join_params_set = collections.DenseMap(LocalId, void).init(allocator);
    defer join_params_set.deinit();
    var observed = collections.DenseMap(LocalId, void).init(allocator);
    defer observed.deinit();
    var meta_seen = collections.DenseMap(LocalId, void).init(allocator);
    defer meta_seen.deinit();

    for (0..proc_count) |proc_idx| {
        const stmts = proc_stmts[proc_idx].items;
        if (stmts.len == 0) continue;

        const proc_id: LirProcSpecId = @fromBackingInt(@as(u32, @intCast(proc_idx)));
        const spec = store.getProcSpecImmediate(proc_id);

        def_counts.clearRetainingCapacity();
        join_params_set.clearRetainingCapacity();
        observed.clearRetainingCapacity();
        meta_seen.clearRetainingCapacity();

        // Pin locals referenced by local metadata (dynamic descriptors, product
        // shape descriptors/positions) across the procedure frame.
        const frame_locals = store.getLocalSpan(spec.frame_locals);
        for (0..GuardedList.borrowLen(frame_locals)) |fi| {
            try pinLocalMetadata(store, GuardedList.at(frame_locals, fi), &meta_seen, &observed);
        }

        // First scan of the procedure: collect def counts, join parameters, and
        // non-operand metadata reads.
        for (stmts) |stmt_id| {
            const stmt = store.getCFStmt(stmt_id);
            try BodyClone.tryForEachStmtDef(store, stmt, &def_counts, noteDefCount);
            if (stmt == .join) {
                const jparams = store.getLocalSpan(stmt.join.params);
                for (0..GuardedList.borrowLen(jparams)) |ji| {
                    const jp = GuardedList.at(jparams, ji);
                    try join_params_set.put(jp, {});
                    try noteDefCount(&def_counts, jp);
                }
                const extra = store.stmtRowOrDefault(stmt.join.extra);
                try noteObservedSpan(store, extra.retained, &observed);
                try noteObservedSpan(store, extra.maybe_uninitialized_params, &observed);
                try noteObservedSpan(store, extra.maybe_uninitialized_conditions, &observed);
            }
        }

        if (eligible[proc_idx]) {
            const args = store.getLocalSpan(spec.args);
            const arg_len = GuardedList.borrowLen(args);
            proc_pinned_params[proc_idx] = try std.DynamicBitSetUnmanaged.initEmpty(allocator, arg_len);
            for (0..arg_len) |ai| {
                const arg = GuardedList.at(args, ai);
                if (def_counts.contains(arg) or observed.contains(arg)) {
                    proc_pinned_params[proc_idx].set(ai);
                    try markLive(allocator, &live_set, &worklist, procLocalKey(proc_idx, arg));
                }
            }
        }

        // Mark all observed locals live.
        var obs_it = observed.iterator();
        while (obs_it.next()) |entry| {
            try markLive(allocator, &live_set, &worklist, procLocalKey(proc_idx, entry.key_ptr.*));
        }

        // Second scan: wire liveness seeds and reverse dependency edges.
        for (stmts) |stmt_id| {
            const stmt = store.getCFStmt(stmt_id);
            switch (stmt) {
                .assign_call => |call| {
                    const callee_idx = @backingInt(call.proc);
                    const call_args = store.getLocalSpan(call.args);
                    const call_arg_len = GuardedList.borrowLen(call_args);
                    if (callee_idx < proc_count and eligible[callee_idx]) {
                        const callee_args = store.getLocalSpan(store.getProcSpecImmediate(call.proc).args);
                        for (0..call_arg_len) |ai| {
                            const src_key = procLocalKey(callee_idx, GuardedList.at(callee_args, ai));
                            const dst_key = procLocalKey(proc_idx, GuardedList.at(call_args, ai));
                            try addRevEdge(allocator, &rev_head, &rev_edges, src_key, dst_key);
                        }
                    } else {
                        for (0..call_arg_len) |ai| {
                            try markLive(allocator, &live_set, &worklist, procLocalKey(proc_idx, GuardedList.at(call_args, ai)));
                        }
                    }
                },
                .assign_ref => |assign| {
                    const is_transparent_copy = assign.op.kind == .local and
                        assign.extra == .none and
                        assign.target != assign.op.source and
                        (def_counts.get(assign.target) orelse 0) == 1 and
                        !join_params_set.contains(assign.target) and
                        !observed.contains(assign.target) and
                        store.getLocal(assign.target).dyn == null and
                        store.getLocal(assign.op.source).dyn == null;
                    if (is_transparent_copy) {
                        const target_key = procLocalKey(proc_idx, assign.target);
                        const source_key = procLocalKey(proc_idx, assign.op.source);
                        try addRevEdge(allocator, &rev_head, &rev_edges, target_key, source_key);
                        if (eligible[proc_idx]) {
                            try proc_dead_copies[proc_idx].append(allocator, .{
                                .stmt_id = stmt_id,
                                .target_key = target_key,
                            });
                        }
                    } else {
                        try markLive(allocator, &live_set, &worklist, procLocalKey(proc_idx, assign.op.source));
                    }
                },
                .init_uninitialized,
                .assign_literal,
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
                .jump,
                .ret,
                .crash,
                => {
                    var ctx: MarkReadCtx = .{
                        .allocator = allocator,
                        .proc_idx = proc_idx,
                        .live_set = &live_set,
                        .worklist = &worklist,
                    };
                    try BodyClone.tryForEachStmtRead(store, stmt, &ctx, MarkReadCtx.note);
                },
            }
        }
    }

    // Solve interprocedural parameter liveness to exact fixed point.
    while (worklist.pop()) |key| {
        var edge_idx = rev_head.get(key);
        while (edge_idx) |idx| {
            const node = rev_edges.items[idx];
            try markLive(allocator, &live_set, &worklist, node.target_key);
            edge_idx = node.next.get();
        }
    }

    // Build per-proc parameter plans (both dead-parameter drops and
    // struct-parameter field narrowing).
    const plans = try allocator.alloc(ProcPlan, proc_count);
    defer allocator.free(plans);
    @memset(plans, .{});
    var actions = std.ArrayList(ParamAction).empty;
    defer actions.deinit(allocator);
    var narrow_field_locals = std.ArrayList(LocalId).empty;
    defer narrow_field_locals.deinit(allocator);

    var round_stats: Stats = .{};

    var field_use = ProcFieldUse.init(allocator);
    defer field_use.deinit(allocator);
    var dead_copy_stmts = collections.DenseMap(CFStmtId, void).init(allocator);
    defer dead_copy_stmts.deinit();

    for (0..proc_count) |proc_idx| {
        if (!eligible[proc_idx]) continue;
        const proc_id: LirProcSpecId = @fromBackingInt(@as(u32, @intCast(proc_idx)));
        const spec = store.getProcSpecImmediate(proc_id);
        const args = store.getLocalSpan(spec.args);
        const arg_len = GuardedList.borrowLen(args);

        const actions_start: u32 = @intCast(actions.items.len);
        try actions.appendNTimes(allocator, .keep, arg_len);
        const proc_actions = actions.items[actions_start .. actions_start + arg_len];

        var projected_arg_count: usize = arg_len;
        var proc_changed = false;

        // First mark dead parameters and identify candidate live struct params.
        field_use.param_to_slot.clearRetainingCapacity();
        field_use.checks.clearRetainingCapacity();
        var candidate_slots = std.ArrayList(struct { arg_idx: usize, field_count: usize, struct_idx: layout_mod.RecordIdx }).empty;
        defer candidate_slots.deinit(allocator);

        for (0..arg_len) |ai| {
            const arg = GuardedList.at(args, ai);
            if (!live_set.contains(procLocalKey(proc_idx, arg))) {
                std.debug.assert(!proc_pinned_params[proc_idx].isSet(ai));
                proc_actions[ai] = .drop;
                projected_arg_count -= 1;
                proc_changed = true;
                round_stats.pruned_params += 1;
                continue;
            }
            if (proc_pinned_params[proc_idx].isSet(ai)) continue;
            const local = store.getLocal(arg);
            if (local.dyn != null) continue;
            const param_layout = layouts.getLayout(local.layout_idx);
            if (param_layout.tag != .struct_) continue;
            const info = layouts.getStructInfo(param_layout);
            var field_count: usize = 0;
            for (0..info.fields.len) |fi| {
                const field = info.fields.get(@intCast(fi));
                field_count = @max(field_count, @as(usize, field.index) + 1);
            }
            if (field_count < 2 or field_count > max_struct_fields) continue;
            const slot: u32 = @intCast(field_use.checks.items.len);
            try field_use.param_to_slot.put(arg, slot);
            try field_use.checks.append(allocator, .{});
            try candidate_slots.append(allocator, .{
                .arg_idx = ai,
                .field_count = field_count,
                .struct_idx = param_layout.getStruct().idx,
            });
        }

        // Inspect reads of candidate struct parameters in this procedure.
        if (candidate_slots.items.len > 0) {
            dead_copy_stmts.clearRetainingCapacity();
            for (proc_dead_copies[proc_idx].items) |dc| {
                if (!live_set.contains(dc.target_key)) {
                    try dead_copy_stmts.put(dc.stmt_id, {});
                }
            }
            for (proc_stmts[proc_idx].items) |stmt_id| {
                if (dead_copy_stmts.contains(stmt_id)) continue;
                const stmt = store.getCFStmt(stmt_id);
                if (stmt == .assign_ref) {
                    const assign = stmt.assign_ref;
                    if (field_use.param_to_slot.get(assign.op.source)) |slot| {
                        const check = &field_use.checks.items[slot];
                        if (assign.op.kind == .field and
                            assign.extra == .none and
                            assign.op.index < candidate_slots.items[slot].field_count)
                        {
                            check.used_mask |= @as(u64, 1) << @intCast(assign.op.index);
                        } else {
                            check.failed = true;
                        }
                    }
                    continue;
                }
                var fail_ctx: FailParamUseCtx = .{ .field_use = &field_use };
                BodyClone.forEachStmtRead(store, stmt, &fail_ctx, FailParamUseCtx.note);
            }

            for (candidate_slots.items, 0..) |cand, slot| {
                const check = field_use.checks.items[slot];
                if (check.failed or check.used_mask == 0) continue;
                const used_count: usize = @popCount(check.used_mask);
                if (used_count >= cand.field_count) continue;

                var drops_rc_field = false;
                var keeps_rc_field = false;
                for (0..cand.field_count) |fi| {
                    const fl = layouts.getStructFieldLayoutByOriginalIndex(cand.struct_idx, @intCast(fi));
                    if (!layouts.layoutContainsRefcounted(layouts.getLayout(fl))) continue;
                    if ((check.used_mask & (@as(u64, 1) << @intCast(fi))) != 0) keeps_rc_field = true else drops_rc_field = true;
                }
                // A borrowed struct lets the callee retain a field only on the
                // paths that consume it. As its own parameter the field would be
                // owned, and every caller would retain it before every call.
                if (keeps_rc_field) continue;
                if (used_count > 1 and (!drops_rc_field or used_count > max_narrowed_fields)) continue;
                // ARC owns every refcounted parameter past the ones it tracks, so
                // spreading a struct over later positions could turn a borrowed
                // parameter into one the caller must retain for.
                if (used_count > 1 and projected_arg_count - 1 + used_count > LIR.tracked_param_count) continue;

                const new_locals_start: u32 = @intCast(narrow_field_locals.items.len);
                var mask = check.used_mask;
                while (mask != 0) {
                    const fi: u32 = @ctz(mask);
                    mask &= mask - 1;
                    const fl = layouts.getStructFieldLayoutByOriginalIndex(cand.struct_idx, fi);
                    const fresh = try store.addLocal(.{ .layout_idx = fl });
                    try narrow_field_locals.append(allocator, fresh);
                }
                proc_actions[cand.arg_idx] = .{ .narrow = .{
                    .struct_idx = cand.struct_idx,
                    .used_mask = check.used_mask,
                    .new_locals_start = new_locals_start,
                    .new_locals_len = @intCast(used_count),
                } };
                projected_arg_count = projected_arg_count - 1 + used_count;
                proc_changed = true;
                round_stats.narrowed_struct_params += 1;
            }
        }

        if (proc_changed) {
            plans[proc_idx] = .{
                .changed = true,
                .actions_start = actions_start,
                .actions_len = @intCast(arg_len),
            };
            round_stats.rewritten_procs += 1;
        }
    }

    if (round_stats.rewritten_procs == 0) return .{};

    const touched = try allocator.alloc(bool, proc_count);
    defer allocator.free(touched);
    @memset(touched, false);

    // Step 1: Rewrite changed callee signatures, frame_locals, and field reads
    // of narrowed struct parameters.
    var new_args = std.ArrayList(LocalId).empty;
    defer new_args.deinit(allocator);
    var added_frame_locals = std.ArrayList(LocalId).empty;
    defer added_frame_locals.deinit(allocator);
    var narrow_map = std.AutoHashMapUnmanaged(u64, LocalId).empty;
    defer narrow_map.deinit(allocator);
    var debug_removed_params = if (builtin.mode == .debug) std.AutoHashMapUnmanaged(u64, void).empty else {};
    defer if (builtin.mode == .debug) debug_removed_params.deinit(allocator);

    for (0..proc_count) |proc_idx| {
        const plan = plans[proc_idx];
        if (!plan.changed) continue;
        const proc_id: LirProcSpecId = @fromBackingInt(@as(u32, @intCast(proc_idx)));
        const old_args_span = store.getProcSpecImmediate(proc_id).args;
        const old_args = store.getLocalSpan(old_args_span);
        const proc_actions = actions.items[plan.actions_start .. plan.actions_start + plan.actions_len];

        new_args.clearRetainingCapacity();
        added_frame_locals.clearRetainingCapacity();
        narrow_map.clearRetainingCapacity();

        for (proc_actions, 0..) |act, ai| {
            const old_param = GuardedList.at(old_args, ai);
            switch (act) {
                .keep => try new_args.append(allocator, old_param),
                .drop => {
                    if (builtin.mode == .debug) try debug_removed_params.put(allocator, procLocalKey(proc_idx, old_param), {});
                },
                .narrow => |n| {
                    if (builtin.mode == .debug) try debug_removed_params.put(allocator, procLocalKey(proc_idx, old_param), {});
                    const locals = narrow_field_locals.items[n.new_locals_start .. n.new_locals_start + n.new_locals_len];
                    var mask = n.used_mask;
                    var pos: usize = 0;
                    while (mask != 0) : (pos += 1) {
                        const fi: u32 = @ctz(mask);
                        mask &= mask - 1;
                        const field_local = locals[pos];
                        try new_args.append(allocator, field_local);
                        try added_frame_locals.append(allocator, field_local);
                        try narrow_map.put(allocator, (@as(u64, @backingInt(old_param)) << 32) | fi, field_local);
                    }
                },
            }
        }

        const new_args_span = try store.addLocalSpan(new_args.items);
        store.getProcSpecPtr(proc_id).args = new_args_span;
        try appendFrameLocals(allocator, store, layouts, proc_id, added_frame_locals.items);

        if (narrow_map.count() > 0) {
            for (proc_stmts[proc_idx].items) |stmt_id| {
                const stmt_ptr = store.getCFStmtPtr(stmt_id);
                if (stmt_ptr.* != .assign_ref) continue;
                const assign = &stmt_ptr.assign_ref;
                if (assign.op.kind != .field) continue;
                const map_key = (@as(u64, @backingInt(assign.op.source)) << 32) | assign.op.index;
                if (narrow_map.get(map_key)) |field_local| {
                    assign.op = .{ .kind = .local, .source = field_local };
                }
            }
        }
        touched[proc_idx] = true;
    }

    // Step 2: Rewrite every direct call site to a changed callee across all
    // procedures (including ineligible callers such as roots and exports).
    var redirect_map = collections.DenseMap(CFStmtId, CFStmtId).init(allocator);
    defer redirect_map.deinit();
    var call_projs = std.ArrayList(struct { source: LocalId, field_idx: u32, target: LocalId }).empty;
    defer call_projs.deinit(allocator);

    for (0..proc_count) |caller_idx| {
        const stmts = proc_stmts[caller_idx].items;
        if (stmts.len == 0) continue;

        redirect_map.clearRetainingCapacity();
        added_frame_locals.clearRetainingCapacity();
        var caller_changed = false;

        for (stmts) |stmt_id| {
            const stmt = store.getCFStmt(stmt_id);
            if (stmt != .assign_call) continue;
            const call = stmt.assign_call;
            const callee_idx = @backingInt(call.proc);
            if (callee_idx >= proc_count) continue;
            const plan = plans[callee_idx];
            if (!plan.changed) continue;

            const old_call_args = store.getLocalSpan(call.args);
            const callee_actions = actions.items[plan.actions_start .. plan.actions_start + plan.actions_len];
            std.debug.assert(GuardedList.borrowLen(old_call_args) == callee_actions.len);

            new_args.clearRetainingCapacity();
            call_projs.clearRetainingCapacity();

            for (callee_actions, 0..) |act, ai| {
                const old_arg = GuardedList.at(old_call_args, ai);
                switch (act) {
                    .keep => try new_args.append(allocator, old_arg),
                    .drop => {},
                    .narrow => |n| {
                        var mask = n.used_mask;
                        while (mask != 0) {
                            const fi: u32 = @ctz(mask);
                            mask &= mask - 1;
                            const fl = layouts.getStructFieldLayoutByOriginalIndex(n.struct_idx, fi);
                            const proj = try store.addLocal(.{ .layout_idx = fl });
                            try added_frame_locals.append(allocator, proj);
                            try call_projs.append(allocator, .{ .source = old_arg, .field_idx = fi, .target = proj });
                            try new_args.append(allocator, proj);
                        }
                    },
                }
            }

            const new_call_args_span = try store.addLocalSpan(new_args.items);
            store.getCFStmtPtr(stmt_id).assign_call.args = new_call_args_span;
            round_stats.rewritten_calls += 1;
            caller_changed = true;

            if (call_projs.items.len > 0) {
                const call_origin = store.stmtOrigin(stmt_id);
                var next_stmt = stmt_id;
                var pi = call_projs.items.len;
                while (pi > 0) {
                    pi -= 1;
                    const p = call_projs.items[pi];
                    next_stmt = try store.addCFStmt(.{ .assign_ref = .{
                        .target = p.target,
                        .op = .{
                            .kind = .field,
                            .source = p.source,
                            .index = p.field_idx,
                        },
                        .next = next_stmt,
                    } }, call_origin);
                }
                try redirect_map.put(stmt_id, next_stmt);
            }
        }

        if (!caller_changed) continue;
        const caller_id: LirProcSpecId = @fromBackingInt(@as(u32, @intCast(caller_idx)));
        try appendFrameLocals(allocator, store, layouts, caller_id, added_frame_locals.items);
        if (redirect_map.count() > 0) {
            redirectProcEdges(store, caller_id, stmts, &redirect_map);
        }
        touched[caller_idx] = true;
    }

    // Step 3: Delete dead single-definition `.local` copies in changed callees
    // so no dropped parameter has any remaining read in its procedure body.
    var del_map = collections.DenseMap(CFStmtId, CFStmtId).init(allocator);
    defer del_map.deinit();
    var fresh_stmts = std.ArrayList(CFStmtId).empty;
    defer fresh_stmts.deinit(allocator);

    for (0..proc_count) |proc_idx| {
        if (!plans[proc_idx].changed) continue;
        if (proc_dead_copies[proc_idx].items.len == 0) continue;

        del_map.clearRetainingCapacity();
        for (proc_dead_copies[proc_idx].items) |dc| {
            if (live_set.contains(dc.target_key)) continue;
            const stmt = store.getCFStmt(dc.stmt_id);
            if (stmt == .assign_ref) {
                try del_map.put(dc.stmt_id, stmt.assign_ref.next);
            }
        }
        if (del_map.count() == 0) continue;

        const proc_id: LirProcSpecId = @fromBackingInt(@as(u32, @intCast(proc_idx)));
        const body = store.getProcSpecImmediate(proc_id).body.get() orelse continue;
        fresh_stmts.clearRetainingCapacity();
        var walk = try BodyClone.ReachableStmts.initWithAllocator(store, body, allocator);
        defer walk.deinit();
        while (try walk.next()) |sid| {
            if (!del_map.contains(sid)) try fresh_stmts.append(allocator, sid);
        }
        redirectProcEdges(store, proc_id, fresh_stmts.items, &del_map);
    }

    // Step 4: Run `ScopedGvn.runProcs` on touched procedures to delete dead
    // copies of dropped call arguments, beta-reduce newly projected struct
    // arguments, and prune newly dead join parameters.
    var touched_list = std.ArrayList(LirProcSpecId).empty;
    defer touched_list.deinit(allocator);
    for (touched, 0..) |is_touched, idx| {
        if (is_touched) try touched_list.append(allocator, @fromBackingInt(@as(u32, @intCast(idx))));
    }
    _ = try ScopedGvn.runProcs(allocator, store, layouts, touched_list.items, guarded_static_slots);

    // Debug self-check: no dropped or narrowed parameter may remain read in its
    // procedure body.
    if (builtin.mode == .debug) {
        for (0..proc_count) |proc_idx| {
            const plan = plans[proc_idx];
            if (!plan.changed) continue;
            const proc_id: LirProcSpecId = @fromBackingInt(@as(u32, @intCast(proc_idx)));
            const body = store.getProcSpecImmediate(proc_id).body.get() orelse continue;
            var walk = try BodyClone.ReachableStmts.initWithAllocator(store, body, allocator);
            defer walk.deinit();
            var check_ctx = DebugVerifyNoReadCtx{
                .proc_idx = proc_idx,
                .removed_params = &debug_removed_params,
            };
            while (try walk.next()) |sid| {
                BodyClone.forEachStmtRead(store, store.getCFStmt(sid), &check_ctx, DebugVerifyNoReadCtx.note);
            }
        }
    }

    return round_stats;
}

const DebugVerifyNoReadCtx = struct {
    proc_idx: usize,
    removed_params: *const std.AutoHashMapUnmanaged(u64, void),

    fn note(self: *DebugVerifyNoReadCtx, local: LocalId) void {
        std.debug.assert(!self.removed_params.contains(procLocalKey(self.proc_idx, local)));
    }
};

fn redirectProcEdges(
    store: *LirStore,
    proc_id: LirProcSpecId,
    stmts: []const CFStmtId,
    map: *const collections.DenseMap(CFStmtId, CFStmtId),
) void {
    const resolve = struct {
        fn f(m: *const collections.DenseMap(CFStmtId, CFStmtId), id: CFStmtId) CFStmtId {
            var cur = id;
            while (m.get(cur)) |next| {
                if (next == cur) break;
                cur = next;
            }
            return cur;
        }
    }.f;

    const proc_ptr = store.getProcSpecPtr(proc_id);
    if (proc_ptr.body.get()) |body| {
        proc_ptr.body = .some(resolve(map, body));
    }
    for (stmts) |sid| {
        BodyClone.redirectSuccessors(store, sid, map, resolve);
    }
    const join_points = store.getJoinPointSpanMut(store.getProcSpecImmediate(proc_id).join_points);
    for (0..GuardedList.borrowLen(join_points)) |ji| {
        const jp = GuardedList.atPtr(join_points, ji);
        jp.body = resolve(map, jp.body);
    }
}

fn appendFrameLocals(
    allocator: Allocator,
    store: *LirStore,
    layouts: *const layout_mod.Store,
    proc_id: LirProcSpecId,
    added: []const LocalId,
) Allocator.Error!void {
    if (added.len == 0) return;
    const proc_ptr = store.getProcSpecPtr(proc_id);
    const existing = store.getLocalSpan(proc_ptr.frame_locals);
    const existing_len = GuardedList.borrowLen(existing);
    var combined = std.ArrayList(LocalId).empty;
    defer combined.deinit(allocator);
    try combined.ensureTotalCapacity(allocator, existing_len + added.len);
    for (0..existing_len) |i| combined.appendAssumeCapacity(GuardedList.at(existing, i));
    combined.appendSliceAssumeCapacity(added);
    // Preserve unique + ascending `LocalId` ordering invariant on `frame_locals`.
    std.mem.sort(LocalId, combined.items, {}, struct {
        fn lessThan(_: void, a: LocalId, b: LocalId) bool {
            return @backingInt(a) < @backingInt(b);
        }
    }.lessThan);
    var write: usize = 0;
    for (combined.items) |l| {
        if (write == 0 or combined.items[write - 1] != l) {
            combined.items[write] = l;
            write += 1;
        }
    }
    combined.items.len = write;
    const new_span = try store.addLocalSpan(combined.items);
    const updated_proc = store.getProcSpecPtr(proc_id);
    updated_proc.frame_locals = new_span;
    if (store.procNeedsStackProbe(layouts, updated_proc.*)) {
        updated_proc.stack_probe = .required;
    }
}

fn noteDefCount(counts: *collections.DenseMap(LocalId, u32), local: LocalId) Allocator.Error!void {
    const entry = try counts.getOrPut(local);
    if (!entry.found_existing) entry.value_ptr.* = 0;
    entry.value_ptr.* += 1;
}

fn noteObservedSpan(
    store: *const LirStore,
    span: LIR.LocalSpan,
    observed: *collections.DenseMap(LocalId, void),
) Allocator.Error!void {
    const locals = store.getLocalSpan(span);
    for (0..GuardedList.borrowLen(locals)) |i| {
        try observed.put(GuardedList.at(locals, i), {});
    }
}

fn pinLocalMetadata(
    store: *const LirStore,
    local_id: LocalId,
    meta_seen: *collections.DenseMap(LocalId, void),
    observed: *collections.DenseMap(LocalId, void),
) Allocator.Error!void {
    if ((try meta_seen.getOrPut(local_id)).found_existing) return;
    const local = store.getLocal(local_id);
    if (local.dyn) |dyn_info| {
        try observed.put(dyn_info.desc, {});
    }
    if (local.product != .none) {
        try noteObservedSpan(store, store.stmtRow(local.product).descriptors, observed);
        try noteObservedSpan(store, store.stmtRow(local.product).positions, observed);
    }
}

fn markLive(
    allocator: Allocator,
    live_set: *std.AutoHashMapUnmanaged(u64, void),
    worklist: *std.ArrayList(u64),
    key: u64,
) Allocator.Error!void {
    const gop = try live_set.getOrPut(allocator, key);
    if (!gop.found_existing) {
        try worklist.append(allocator, key);
    }
}

fn addRevEdge(
    allocator: Allocator,
    rev_head: *std.AutoHashMapUnmanaged(u64, u32),
    rev_edges: *std.ArrayList(EdgeNode),
    src_key: u64,
    dst_key: u64,
) Allocator.Error!void {
    const gop = try rev_head.getOrPut(allocator, src_key);
    const prev: collections.OptionalU32 = if (gop.found_existing) .some(gop.value_ptr.*) else .none;
    const idx: u32 = @intCast(rev_edges.items.len);
    try rev_edges.append(allocator, .{ .target_key = dst_key, .next = prev });
    gop.value_ptr.* = idx;
}

const MarkReadCtx = struct {
    allocator: Allocator,
    proc_idx: usize,
    live_set: *std.AutoHashMapUnmanaged(u64, void),
    worklist: *std.ArrayList(u64),

    fn note(self: *MarkReadCtx, local: LocalId) Allocator.Error!void {
        try markLive(self.allocator, self.live_set, self.worklist, procLocalKey(self.proc_idx, local));
    }
};

const FailParamUseCtx = struct {
    field_use: *ProcFieldUse,

    fn note(self: *FailParamUseCtx, local: LocalId) void {
        if (self.field_use.param_to_slot.get(local)) |slot| {
            self.field_use.checks.items[slot].failed = true;
        }
    }
};

const testing = std.testing;

test "PruneProcParams drops unread parameter and cleans caller copy" {
    const gpa = testing.allocator;
    var result = try LirProgram.Result.init(gpa, base.target.TargetUsize.native);
    defer result.deinit();

    const list_layout = try result.layouts.insertList(.u8);

    // Callee: proc helper(unused_list: List(U8), x: U64) -> U64 { ret x }
    const h_unused = try result.store.addLocal(.{ .layout_idx = list_layout });
    const h_x = try result.store.addLocal(.{ .layout_idx = .u64 });
    const h_ret = try result.store.addCFStmt(.{ .ret = .{ .value = h_x } }, .test_fixture);
    const helper = try result.store.addProcSpec(.{
        .name = LIR.Symbol.fromRaw(1),
        .identity = LIR.ProcIdentity.forTest(1),
        .args = try result.store.addLocalSpan(&.{ h_unused, h_x }),
        .frame_locals = try result.store.addLocalSpan(&.{ h_unused, h_x }),
        .body = .some(h_ret),
        .ret_layout = .u64,
    }, .none);

    // Caller (root): proc main(xs: List(U8), n: U64) -> U64 {
    //   xs_copy = ref.local xs
    //   r = call helper(xs_copy, n)
    //   ret r
    // }
    const m_xs = try result.store.addLocal(.{ .layout_idx = list_layout });
    const m_n = try result.store.addLocal(.{ .layout_idx = .u64 });
    const m_xs_copy = try result.store.addLocal(.{ .layout_idx = list_layout });
    const m_res = try result.store.addLocal(.{ .layout_idx = .u64 });
    const m_ret = try result.store.addCFStmt(.{ .ret = .{ .value = m_res } }, .test_fixture);
    const m_call = try result.store.addCFStmt(.{ .assign_call = .{
        .target = m_res,
        .proc = helper,
        .args = try result.store.addLocalSpan(&.{ m_xs_copy, m_n }),
        .next = m_ret,
    } }, .test_fixture);
    const m_copy = try result.store.addCFStmt(.{ .assign_ref = .{
        .target = m_xs_copy,
        .op = .{ .kind = .local, .source = m_xs },
        .next = m_call,
    } }, .test_fixture);
    const main_proc = try result.store.addProcSpec(.{
        .name = LIR.Symbol.fromRaw(2),
        .identity = LIR.ProcIdentity.forTest(2),
        .args = try result.store.addLocalSpan(&.{ m_xs, m_n }),
        .frame_locals = try result.store.addLocalSpan(&.{ m_xs, m_n, m_xs_copy, m_res }),
        .body = .some(m_copy),
        .ret_layout = .u64,
    }, .none);
    try result.root_procs.append(gpa, main_proc);

    const stats = try run(gpa, &result, null, null);
    try testing.expectEqual(@as(usize, 1), stats.pruned_params);
    try testing.expectEqual(@as(usize, 1), stats.rewritten_calls);

    // `helper` now takes only `[h_x]`.
    const helper_args = result.store.getLocalSpan(result.store.getProcSpecImmediate(helper).args);
    try testing.expectEqual(@as(usize, 1), GuardedList.borrowLen(helper_args));
    try testing.expectEqual(h_x, GuardedList.at(helper_args, 0));

    // `main` now starts directly at `m_call` (the dead `m_copy` of `m_xs` was deleted)
    // and passes only `[m_n]`.
    const main_body = result.store.getProcSpecImmediate(main_proc).body.get().?;
    try testing.expectEqual(m_call, main_body);
    const call_args = result.store.getLocalSpan(result.store.getCFStmt(m_call).assign_call.args);
    try testing.expectEqual(@as(usize, 1), GuardedList.borrowLen(call_args));
    try testing.expectEqual(m_n, GuardedList.at(call_args, 0));
}

test "PruneProcParams narrows struct parameter dropping unused refcounted field and beta-reduces caller struct" {
    const gpa = testing.allocator;
    var result = try LirProgram.Result.init(gpa, base.target.TargetUsize.native);
    defer result.deinit();

    const list_layout = try result.layouts.insertList(.u8);
    const state_layout = try result.layouts.putCaptureStruct(&.{ list_layout, .u64 });

    // Callee: proc read_tick(s: { List(U8), U64 }) -> U64 { t = ref.field s[1]; ret t }
    const c_s = try result.store.addLocal(.{ .layout_idx = state_layout });
    const c_t = try result.store.addLocal(.{ .layout_idx = .u64 });
    const c_ret = try result.store.addCFStmt(.{ .ret = .{ .value = c_t } }, .test_fixture);
    const c_proj = try result.store.addCFStmt(.{ .assign_ref = .{
        .target = c_t,
        .op = .{ .kind = .field, .source = c_s, .index = 1 },
        .next = c_ret,
    } }, .test_fixture);
    const callee = try result.store.addProcSpec(.{
        .name = LIR.Symbol.fromRaw(1),
        .identity = LIR.ProcIdentity.forTest(1),
        .args = try result.store.addLocalSpan(&.{c_s}),
        .frame_locals = try result.store.addLocalSpan(&.{ c_s, c_t }),
        .body = .some(c_proj),
        .ret_layout = .u64,
    }, .none);

    // Caller (root): builds `s = struct(xs, n)` and calls `read_tick(s)`.
    const m_xs = try result.store.addLocal(.{ .layout_idx = list_layout });
    const m_n = try result.store.addLocal(.{ .layout_idx = .u64 });
    const m_s = try result.store.addLocal(.{ .layout_idx = state_layout });
    const m_res = try result.store.addLocal(.{ .layout_idx = .u64 });
    const m_ret = try result.store.addCFStmt(.{ .ret = .{ .value = m_res } }, .test_fixture);
    const m_call = try result.store.addCFStmt(.{ .assign_call = .{
        .target = m_res,
        .proc = callee,
        .args = try result.store.addLocalSpan(&.{m_s}),
        .next = m_ret,
    } }, .test_fixture);
    const m_struct = try result.store.addCFStmt(.{ .assign_struct = .{
        .target = m_s,
        .fields = try result.store.addLocalSpan(&.{ m_xs, m_n }),
        .next = m_call,
    } }, .test_fixture);
    const main_proc = try result.store.addProcSpec(.{
        .name = LIR.Symbol.fromRaw(2),
        .identity = LIR.ProcIdentity.forTest(2),
        .args = try result.store.addLocalSpan(&.{ m_xs, m_n }),
        .frame_locals = try result.store.addLocalSpan(&.{ m_xs, m_n, m_s, m_res }),
        .body = .some(m_struct),
        .ret_layout = .u64,
    }, .none);
    try result.root_procs.append(gpa, main_proc);

    const stats = try run(gpa, &result, null, null);
    try testing.expectEqual(@as(usize, 1), stats.narrowed_struct_params);

    // `callee` now takes a single `u64` parameter.
    const callee_args = result.store.getLocalSpan(result.store.getProcSpecImmediate(callee).args);
    try testing.expectEqual(@as(usize, 1), GuardedList.borrowLen(callee_args));
    try testing.expectEqual(layout_mod.Idx.u64, result.store.getLocal(GuardedList.at(callee_args, 0)).layout_idx);

    // `main`'s `assign_struct(m_xs, m_n)` was beta-reduced and deleted; `m_call`
    // passes `m_n` directly and `m_xs` is never read.
    const main_body = result.store.getProcSpecImmediate(main_proc).body.get().?;
    try testing.expectEqual(m_call, main_body);
    const call_args = result.store.getLocalSpan(result.store.getCFStmt(m_call).assign_call.args);
    try testing.expectEqual(@as(usize, 1), GuardedList.borrowLen(call_args));
    try testing.expectEqual(m_n, GuardedList.at(call_args, 0));
}

test "PruneProcParams keeps a struct parameter whole when a refcounted field is read" {
    const gpa = testing.allocator;
    var result = try LirProgram.Result.init(gpa, base.target.TargetUsize.native);
    defer result.deinit();

    const list_layout = try result.layouts.insertList(.u8);
    const state_layout = try result.layouts.putCaptureStruct(&.{ list_layout, list_layout });

    // Callee: proc second(s: { List(U8), List(U8) }) -> List(U8) { b = ref.field s[1]; ret b }
    const c_s = try result.store.addLocal(.{ .layout_idx = state_layout });
    const c_b = try result.store.addLocal(.{ .layout_idx = list_layout });
    const c_ret = try result.store.addCFStmt(.{ .ret = .{ .value = c_b } }, .test_fixture);
    const c_proj = try result.store.addCFStmt(.{ .assign_ref = .{
        .target = c_b,
        .op = .{ .kind = .field, .source = c_s, .index = 1 },
        .next = c_ret,
    } }, .test_fixture);
    const callee = try result.store.addProcSpec(.{
        .name = LIR.Symbol.fromRaw(1),
        .identity = LIR.ProcIdentity.forTest(1),
        .args = try result.store.addLocalSpan(&.{c_s}),
        .frame_locals = try result.store.addLocalSpan(&.{ c_s, c_b }),
        .body = .some(c_proj),
        .ret_layout = list_layout,
    }, .none);

    // Caller (root): proc main(s) { r = call second(s); ret r }
    const m_s = try result.store.addLocal(.{ .layout_idx = state_layout });
    const m_res = try result.store.addLocal(.{ .layout_idx = list_layout });
    const m_ret = try result.store.addCFStmt(.{ .ret = .{ .value = m_res } }, .test_fixture);
    const m_call = try result.store.addCFStmt(.{ .assign_call = .{
        .target = m_res,
        .proc = callee,
        .args = try result.store.addLocalSpan(&.{m_s}),
        .next = m_ret,
    } }, .test_fixture);
    const main_proc = try result.store.addProcSpec(.{
        .name = LIR.Symbol.fromRaw(2),
        .identity = LIR.ProcIdentity.forTest(2),
        .args = try result.store.addLocalSpan(&.{m_s}),
        .frame_locals = try result.store.addLocalSpan(&.{ m_s, m_res }),
        .body = .some(m_call),
        .ret_layout = list_layout,
    }, .none);
    try result.root_procs.append(gpa, main_proc);

    const stats = try run(gpa, &result, null, null);
    try testing.expectEqual(@as(usize, 0), stats.narrowed_struct_params);
    const callee_args = result.store.getLocalSpan(result.store.getProcSpecImmediate(callee).args);
    try testing.expectEqual(@as(usize, 1), GuardedList.borrowLen(callee_args));
    try testing.expectEqual(c_s, GuardedList.at(callee_args, 0));
}

test "PruneProcParams skips escaping proc_ref and root procedures" {
    const gpa = testing.allocator;
    var result = try LirProgram.Result.init(gpa, base.target.TargetUsize.native);
    defer result.deinit();

    const e_unused = try result.store.addLocal(.{ .layout_idx = .u64 });
    const e_x = try result.store.addLocal(.{ .layout_idx = .u64 });
    const e_ret = try result.store.addCFStmt(.{ .ret = .{ .value = e_x } }, .test_fixture);
    const escaped = try result.store.addProcSpec(.{
        .name = LIR.Symbol.fromRaw(1),
        .identity = LIR.ProcIdentity.forTest(1),
        .args = try result.store.addLocalSpan(&.{ e_unused, e_x }),
        .frame_locals = try result.store.addLocalSpan(&.{ e_unused, e_x }),
        .body = .some(e_ret),
        .ret_layout = .u64,
    }, .none);

    const m_x = try result.store.addLocal(.{ .layout_idx = .u64 });
    const m_fn = try result.store.addLocal(.{ .layout_idx = .u64 });
    const m_ret = try result.store.addCFStmt(.{ .ret = .{ .value = m_fn } }, .test_fixture);
    const m_ref = try result.store.addCFStmt(.{ .assign_literal = .{
        .target = m_fn,
        .value = .{ .proc_ref = escaped },
        .next = m_ret,
    } }, .test_fixture);
    const main_proc = try result.store.addProcSpec(.{
        .name = LIR.Symbol.fromRaw(2),
        .identity = LIR.ProcIdentity.forTest(2),
        .args = try result.store.addLocalSpan(&.{m_x}),
        .frame_locals = try result.store.addLocalSpan(&.{ m_x, m_fn }),
        .body = .some(m_ref),
        .ret_layout = .u64,
    }, .none);
    try result.root_procs.append(gpa, main_proc);

    const stats = try run(gpa, &result, null, null);
    try testing.expectEqual(@as(usize, 0), stats.pruned_params);
    try testing.expectEqual(@as(usize, 0), stats.narrowed_struct_params);
    try testing.expectEqual(@as(usize, 2), GuardedList.borrowLen(result.store.getLocalSpan(result.store.getProcSpecImmediate(escaped).args)));
}

test "PruneProcParams drops transitively unused recursive parameter" {
    const gpa = testing.allocator;
    var result = try LirProgram.Result.init(gpa, base.target.TargetUsize.native);
    defer result.deinit();

    // Self-recursive `rec(unused, n)` passes `unused` only to itself.
    const r_unused = try result.store.addLocal(.{ .layout_idx = .u64 });
    const r_n = try result.store.addLocal(.{ .layout_idx = .u64 });
    const r_res = try result.store.addLocal(.{ .layout_idx = .u64 });
    const r_ret_base = try result.store.addCFStmt(.{ .ret = .{ .value = r_n } }, .test_fixture);
    const r_ret_rec = try result.store.addCFStmt(.{ .ret = .{ .value = r_res } }, .test_fixture);
    const rec_proc: LirProcSpecId = @fromBackingInt(@as(u32, 0));
    const r_call = try result.store.addCFStmt(.{ .assign_call = .{
        .target = r_res,
        .proc = rec_proc,
        .args = try result.store.addLocalSpan(&.{ r_unused, r_n }),
        .next = r_ret_rec,
    } }, .test_fixture);
    const r_sw = try result.store.addCFStmt(.{ .switch_stmt = .{
        .cond = r_n,
        .branches = try result.store.addCFSwitchBranches(&.{.{ .value = 0, .body = r_ret_base }}),
        .default_branch = r_call,
    } }, .test_fixture);
    const added_rec = try result.store.addProcSpec(.{
        .name = LIR.Symbol.fromRaw(1),
        .identity = LIR.ProcIdentity.forTest(1),
        .args = try result.store.addLocalSpan(&.{ r_unused, r_n }),
        .frame_locals = try result.store.addLocalSpan(&.{ r_unused, r_n, r_res }),
        .body = .some(r_sw),
        .ret_layout = .u64,
    }, .none);
    try testing.expectEqual(rec_proc, added_rec);

    const stats = try run(gpa, &result, null, null);
    try testing.expectEqual(@as(usize, 1), stats.pruned_params);
    const rec_args = result.store.getLocalSpan(result.store.getProcSpecImmediate(rec_proc).args);
    try testing.expectEqual(@as(usize, 1), GuardedList.borrowLen(rec_args));
    try testing.expectEqual(r_n, GuardedList.at(rec_args, 0));
    const self_args = result.store.getLocalSpan(result.store.getCFStmt(r_call).assign_call.args);
    try testing.expectEqual(@as(usize, 1), GuardedList.borrowLen(self_args));
    try testing.expectEqual(r_n, GuardedList.at(self_args, 0));
}
