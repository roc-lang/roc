//! Rewrites direct allocation-replacement wrappers to reuse an existing
//! allocation when the LIR shape carries enough explicit information.
//!
//! This runs after SolvedLirLower/TRMC and before ARC insertion. It only
//! accepts a straight-line shape:
//!
//! ```text
//! payload0 = box_unbox(boxed)
//! payload1 = produce(payload0)
//! result   = box_box(payload1)
//! ret result
//! ```
//!
//! and rewrites it to:
//!
//! ```text
//! result   = box_prepare_update(boxed)
//! payloadp = ptr_cast(result)
//! payload0 = ptr_load(payloadp)
//! payload1 = produce(payload0)
//! _        = ptr_store(payloadp, payload1)
//! ret result
//! ```
//!
//! `produce` may be a call or an inlined straight-line producer region. The
//! rewrite proves from proc-wide operand reads that the consumed box and the
//! returned box have no consumers outside the matched region. It also accepts
//! equivalent wrapper shapes when lowering routes a call result through a
//! one-parameter join before the final `box_box`, including the platform-entrypoint
//! form where the unbox and update call live in the join's remainder. The join
//! matchers only cross local aliases and zero-sized struct statements, and
//! validate the payload/box layouts before rewriting.

const std = @import("std");
const collections = @import("collections");
const Allocator = std.mem.Allocator;
const core = @import("lir_core");
const layout_mod = @import("layout");
const body_clone = @import("body_clone.zig");

const LIR = core.LIR;
const LirStore = core.LirStore;
const GuardedList = LirStore.GuardedList;
const LocalId = LIR.LocalId;
const CFStmtId = LIR.CFStmtId;
const LowLevelOp = LIR.LowLevel;

/// A local reached by forwarding through `assign_ref .local` aliases, paired
/// with the first statement past the alias chain.
const ForwardedAlias = body_clone.ForwardedAlias;

/// Allocation failure raised while rewriting box update statements.
pub const ResourceError = Allocator.Error;

/// Prepare pointer layouts serially for every non-ZST box layout that any
/// box-reuse rewrite can materialize a pointer to.
pub fn prepareLayouts(store: *const LirStore, layouts: *layout_mod.Store) ResourceError!void {
    for (0..store.procSpecCount()) |index| {
        const proc_id: LIR.LirProcSpecId = @fromBackingInt(@intCast(index));
        const proc = store.getProcSpecImmediate(proc_id);
        if (proc.body == .none or proc.hosted.get() != null or proc.abi != .roc) continue;
        const ret = layouts.getLayout(proc.ret_layout);
        if (ret.tag == .box) {
            _ = try layouts.insertPtr(ret.getIdx());
        }
        const locals = store.getLocalSpan(proc.frame_locals);
        for (0..locals.len) |local_index| {
            const local_id = GuardedList.at(locals, local_index);
            const lv = layouts.getLayout(store.getLocal(local_id).layout_idx);
            if (lv.tag == .box and layouts.layoutSizeAlign(layouts.getLayout(lv.getIdx())).size > 0) {
                _ = try layouts.insertPtr(lv.getIdx());
            }
        }
    }
}

/// Rewrite eligible box unwrap/update pairs to direct box reuse helper calls.
pub fn run(store: *LirStore, layouts: *layout_mod.Store) ResourceError!void {
    try prepareLayouts(store, layouts);
    var analysis = body_clone.AnalysisScratch.init(store.allocator);
    defer analysis.deinit();
    const proc_count = store.procSpecCount();
    var proc_index: usize = 0;
    while (proc_index < proc_count) : (proc_index += 1) {
        const proc_id: LIR.LirProcSpecId = @fromBackingInt(@intCast(proc_index));
        try runProcWithScratch(store, layouts, proc_id, store.allocator, &analysis);
    }
}

/// Rewrite one proc against serially prepared, immutable layouts.
pub fn runProc(store: *LirStore, layouts: *const layout_mod.Store, proc_id: LIR.LirProcSpecId, scratch_allocator: Allocator) ResourceError!void {
    var analysis = body_clone.AnalysisScratch.init(scratch_allocator);
    defer analysis.deinit();
    try runProcWithScratch(store, layouts, proc_id, scratch_allocator, &analysis);
}

/// Rewrite with counting storage retained by the exclusive execution lane.
pub fn runProcWithScratch(store: *LirStore, layouts: *const layout_mod.Store, proc_id: LIR.LirProcSpecId, scratch_allocator: Allocator, analysis: *body_clone.AnalysisScratch) ResourceError!void {
    const body = body_clone.rewritableProcBody(store, proc_id) orelse return;

    var has_box_unbox = false;
    var has_box_box = false;
    var has_box_alloc_zeroed = false;
    {
        var reachable = try body_clone.ReachableStmts.initWithScratch(store, body, analysis);
        defer reachable.deinit();
        while (try reachable.next()) |stmt_id| {
            const stmt = store.getCFStmtImmediate(stmt_id);
            if (stmt.* == .assign_low_level) {
                const op = stmt.assign_low_level.op;
                if (op == .box_unbox or op == .box_unbox_borrowed) {
                    has_box_unbox = true;
                } else if (op == .box_box) {
                    has_box_box = true;
                } else if (op == .box_alloc_zeroed) {
                    has_box_alloc_zeroed = true;
                }
            }
        }
    }

    var reads = try body_clone.countReachableReadsWithScratch(store, body, analysis);
    defer reads.deinit();

    var transform = Transform{
        .store = store,
        .scratch_allocator = scratch_allocator,
        .layouts = layouts,
        .proc_id = proc_id,
        .reads = &reads,
        .new_locals = .empty,
    };
    defer transform.new_locals.deinit(scratch_allocator);

    // 1A. Identity box fold: `box_box(box_unbox(b)) -> ref.local b`.
    if (has_box_unbox and has_box_box) {
        if (try transform.runBoxIdentityFold(body, analysis)) {
            reads.deinit();
            reads = try body_clone.countReachableReadsWithScratch(store, body, analysis);
            transform.reads = &reads;
        }
    }

    // Existing straight-line / join / packed-erased rewrites.
    var straight_changed = false;
    var current = body;
    while (true) {
        if (try transform.rewriteAt(current)) straight_changed = true;
        const next = transform.nextOf(current) orelse break;
        current = next;
    }
    if (straight_changed) {
        reads.deinit();
        reads = try body_clone.countReachableReadsWithScratch(store, body, analysis);
        transform.reads = &reads;
    }

    // 1B. TRMC hole reuse: `box_unbox(b) + box_alloc_zeroed() -> box_prepare_update(b) + ptr_cast + ptr_load`.
    if (has_box_unbox and has_box_alloc_zeroed and store.getProcSpecImmediate(proc_id).tail_transform == .trmc) {
        if (try transform.runTrmcBoxReuse(body, analysis)) {
            reads.deinit();
            reads = try body_clone.countReachableReadsWithScratch(store, body, analysis);
            transform.reads = &reads;
        }
    }

    // 1C. General dead-box overwrite reuse: `box_unbox(b) ... box_box(new_val) -> box_prepare_overwrite(b) + ptr_cast + ptr_store`.
    if (has_box_unbox and has_box_box) {
        _ = try transform.runBoxOverwriteReuse(body, analysis);
    }

    if (transform.new_locals.items.len != 0) {
        try transform.updateFrameLocals();
    }
}

const Transform = struct {
    store: *LirStore,
    scratch_allocator: Allocator,
    layouts: *const layout_mod.Store,
    proc_id: LIR.LirProcSpecId,
    reads: *const body_clone.ReadCounts,
    new_locals: std.ArrayList(LocalId),

    fn rewriteAt(self: *Transform, unbox_stmt_id: CFStmtId) ResourceError!bool {
        if (try self.rewritePackedErasedAt(unbox_stmt_id)) return true;
        if (try self.rewriteJoinBoxAt(unbox_stmt_id)) return true;
        return try self.rewriteBoxAt(unbox_stmt_id);
    }

    fn rewriteBoxAt(self: *Transform, unbox_stmt_id: CFStmtId) ResourceError!bool {
        const unbox_node = self.store.getCFStmtImmediate(unbox_stmt_id);
        if (unbox_node.* != .assign_low_level) return false;
        const unbox_stmt = unbox_node.assign_low_level;
        if (unbox_stmt.op != .box_unbox) return false;
        const unbox_args = self.store.getLocalSpan(unbox_stmt.args);
        if (unbox_args.len != 1) return false;
        const boxed = GuardedList.at(unbox_args, 0);
        const boxed_layout = self.layouts.getLayout(self.store.getLocal(boxed).layout_idx);
        if (boxed_layout.tag == .box and payloadNeedsOwnedUnbox(self.layouts, boxed_layout.getIdx())) {
            return false;
        }

        if (try self.rewriteDirectBoxAt(unbox_stmt_id, unbox_stmt, boxed)) return true;
        return try self.rewriteJoinedBoxAt(unbox_stmt_id, unbox_stmt, boxed);
    }

    fn rewriteDirectBoxAt(
        self: *Transform,
        unbox_stmt_id: CFStmtId,
        unbox_stmt: @FieldType(LIR.CFStmt, "assign_low_level"),
        boxed: LocalId,
    ) ResourceError!bool {
        var box_stmt_id = unbox_stmt.next;
        var box_stmt: @FieldType(LIR.CFStmt, "assign_low_level") = undefined;
        var payload_value: LocalId = undefined;
        var ret_stmt_id: CFStmtId = undefined;

        // Follow only explicit straight-line `next` edges. The statement-count
        // bound turns a malformed cycle into a declined rewrite rather than an
        // unbounded compiler loop.
        var remaining = self.store.cfStmtCount();
        while (remaining > 0) : (remaining -= 1) {
            const candidate = self.store.getCFStmtImmediate(box_stmt_id);
            if (candidate.* == .assign_low_level and candidate.assign_low_level.op == .box_box) {
                const candidate_box = candidate.assign_low_level;
                const box_args = self.store.getLocalSpan(candidate_box.args);
                if (box_args.len == 1) {
                    const candidate_ret_id = candidate_box.next;
                    const candidate_ret = self.store.getCFStmtImmediate(candidate_ret_id);
                    if (candidate_ret.* == .ret) {
                        const ret_stmt = candidate_ret.ret;
                        if (ret_stmt.value == candidate_box.target) {
                            box_stmt = candidate_box;
                            payload_value = GuardedList.at(box_args, 0);
                            ret_stmt_id = candidate_ret_id;
                            break;
                        }
                    }
                }
            }

            box_stmt_id = self.nextOf(box_stmt_id) orelse return false;
        } else return false;

        const result_box = box_stmt.target;
        if (boxed == result_box) return false;

        const box_layout = self.store.getLocal(boxed).layout_idx;
        if (self.store.getLocal(result_box).layout_idx != box_layout) return false;
        if (self.store.getProcSpecImmediate(self.proc_id).ret_layout != box_layout) return false;

        const box_layout_value = self.layouts.getLayout(box_layout);
        if (box_layout_value.tag != .box) return false;
        const payload_layout = box_layout_value.getIdx();
        if (payloadNeedsOwnedUnbox(self.layouts, payload_layout)) return false;
        if (self.store.getLocal(unbox_stmt.target).layout_idx != payload_layout) return false;
        if (self.store.getLocal(payload_value).layout_idx != payload_layout) return false;

        // `box_prepare_update` consumes `boxed`, and moving the result-box
        // definition to the start of the region is valid only when neither
        // local has another observable consumer.
        if (self.reads.get(boxed) != 1) return false;
        if (self.reads.get(result_box) != 1) return false;

        const ptr_layout = self.layouts.getPtr(payload_layout).?;
        const payload_ptr = try self.addLocal(ptr_layout);
        const store_unit = try self.addLocal(.zst);

        const load_stmt_id = try self.store.addLowLevelStmt(unbox_stmt.target, .ptr_load, &.{payload_ptr}, unbox_stmt.next, reuseOrigin(self.store.stmtOrigin(unbox_stmt_id)));
        const cast_stmt_id = try self.store.addLowLevelStmt(payload_ptr, .ptr_cast, &.{result_box}, load_stmt_id, reuseOrigin(self.store.stmtOrigin(unbox_stmt_id)));

        try self.store.replaceCFStmt(unbox_stmt_id, .{ .assign_low_level = .{
            .target = result_box,
            .op = .box_prepare_update,
            .rc_effect = try self.store.addRcEffect(LowLevelOp.box_prepare_update.rcEffect()),
            .args = try self.store.addLocalSpan(&.{boxed}),
            .next = cast_stmt_id,
        } }, reuseOrigin(self.store.stmtOrigin(unbox_stmt_id)));

        try self.store.replaceCFStmt(box_stmt_id, .{ .assign_low_level = .{
            .target = store_unit,
            .op = .ptr_store,
            .rc_effect = try self.store.addRcEffect(LowLevelOp.ptr_store.rcEffect()),
            .args = try self.store.addLocalSpan(&.{ payload_ptr, payload_value }),
            .next = ret_stmt_id,
        } }, reuseOrigin(self.store.stmtOrigin(box_stmt_id)));

        return true;
    }

    fn rewriteJoinedBoxAt(
        self: *Transform,
        unbox_stmt_id: CFStmtId,
        unbox_stmt: @FieldType(LIR.CFStmt, "assign_low_level"),
        boxed: LocalId,
    ) ResourceError!bool {
        const prelude = self.forwardThroughLocalAliasesAndZsts(unbox_stmt.target, unbox_stmt.next);
        const join_stmt_id = prelude.next;
        const join_node = self.store.getCFStmtImmediate(join_stmt_id);
        if (join_node.* != .join) return false;
        const join_stmt = join_node.join;

        const join_params = self.store.getLocalSpan(join_stmt.params);
        if (join_params.len != 1) return false;
        const join_extra = self.store.stmtRowOrDefault(join_stmt.extra);
        if (self.store.getLocalSpan(join_extra.maybe_uninitialized_params).len != 0) return false;
        if (self.store.getLocalSpan(join_extra.maybe_uninitialized_conditions).len != 0) return false;
        if (self.store.getU64Span(join_extra.maybe_uninitialized_condition_masks).len != 0) return false;
        const join_payload = GuardedList.at(join_params, 0);

        const body_alias = body_clone.forwardLocalAliasChain(self.store, join_payload, join_stmt.body);
        const payload_value = body_alias.value;
        const box_stmt_id = body_alias.next;
        const box_node = self.store.getCFStmtImmediate(box_stmt_id);
        if (box_node.* != .assign_low_level) return false;
        const box_stmt = box_node.assign_low_level;
        if (box_stmt.op != .box_box) return false;
        const box_args = self.store.getLocalSpan(box_stmt.args);
        if (box_args.len != 1 or GuardedList.at(box_args, 0) != payload_value) return false;

        const ret_stmt_id = box_stmt.next;
        const ret_node = self.store.getCFStmtImmediate(ret_stmt_id);
        if (ret_node.* != .ret) return false;
        const ret_stmt = ret_node.ret;
        if (ret_stmt.value != box_stmt.target) return false;

        const call_prelude = self.forwardThroughLocalAliasesAndZsts(prelude.value, join_stmt.remainder);
        const call_stmt_id = call_prelude.next;
        const call_node = self.store.getCFStmtImmediate(call_stmt_id);
        if (call_node.* != .assign_call) return false;
        const call_stmt = call_node.assign_call;
        if (call_stmt.target != join_payload) return false;
        const call_args = self.store.getLocalSpan(call_stmt.args);
        if (!spanHasLocal(call_args, call_prelude.value)) return false;

        const jump_node = self.store.getCFStmtImmediate(call_stmt.next);
        if (jump_node.* != .jump) return false;
        const jump_stmt = jump_node.jump;
        if (jump_stmt.target != join_stmt.id) return false;

        const result_box = box_stmt.target;
        if (boxed == result_box) return false;

        const box_layout = self.store.getLocal(boxed).layout_idx;
        if (self.store.getLocal(result_box).layout_idx != box_layout) return false;
        if (self.store.getProcSpecImmediate(self.proc_id).ret_layout != box_layout) return false;

        const box_layout_value = self.layouts.getLayout(box_layout);
        if (box_layout_value.tag != .box) return false;
        const payload_layout = box_layout_value.getIdx();
        if (payloadNeedsOwnedUnbox(self.layouts, payload_layout)) return false;
        if (self.store.getLocal(unbox_stmt.target).layout_idx != payload_layout) return false;
        if (self.store.getLocal(prelude.value).layout_idx != payload_layout) return false;
        if (self.store.getLocal(call_prelude.value).layout_idx != payload_layout) return false;
        if (self.store.getLocal(join_payload).layout_idx != payload_layout) return false;
        if (self.store.getLocal(payload_value).layout_idx != payload_layout) return false;

        const ptr_layout = self.layouts.getPtr(payload_layout).?;
        const payload_ptr = try self.addLocal(ptr_layout);
        const store_unit = try self.addLocal(.zst);

        const load_stmt_id = try self.store.addLowLevelStmt(unbox_stmt.target, .ptr_load, &.{payload_ptr}, unbox_stmt.next, reuseOrigin(self.store.stmtOrigin(unbox_stmt_id)));
        const cast_stmt_id = try self.store.addLowLevelStmt(payload_ptr, .ptr_cast, &.{result_box}, load_stmt_id, reuseOrigin(self.store.stmtOrigin(unbox_stmt_id)));

        try self.store.replaceCFStmt(unbox_stmt_id, .{ .assign_low_level = .{
            .target = result_box,
            .op = .box_prepare_update,
            .rc_effect = try self.store.addRcEffect(LowLevelOp.box_prepare_update.rcEffect()),
            .args = try self.store.addLocalSpan(&.{boxed}),
            .next = cast_stmt_id,
        } }, reuseOrigin(self.store.stmtOrigin(unbox_stmt_id)));

        try self.store.replaceCFStmt(box_stmt_id, .{ .assign_low_level = .{
            .target = store_unit,
            .op = .ptr_store,
            .rc_effect = try self.store.addRcEffect(LowLevelOp.ptr_store.rcEffect()),
            .args = try self.store.addLocalSpan(&.{ payload_ptr, payload_value }),
            .next = ret_stmt_id,
        } }, reuseOrigin(self.store.stmtOrigin(box_stmt_id)));

        return true;
    }

    fn rewriteJoinBoxAt(self: *Transform, join_stmt_id: CFStmtId) ResourceError!bool {
        const join_node = self.store.getCFStmtImmediate(join_stmt_id);
        if (join_node.* != .join) return false;
        const join_stmt = join_node.join;

        const join_params = self.store.getLocalSpan(join_stmt.params);
        if (join_params.len != 1) return false;
        const join_extra = self.store.stmtRowOrDefault(join_stmt.extra);
        if (self.store.getLocalSpan(join_extra.maybe_uninitialized_params).len != 0) return false;
        if (self.store.getLocalSpan(join_extra.maybe_uninitialized_conditions).len != 0) return false;
        if (self.store.getU64Span(join_extra.maybe_uninitialized_condition_masks).len != 0) return false;
        const join_payload = GuardedList.at(join_params, 0);

        const body_alias = body_clone.forwardLocalAliasChain(self.store, join_payload, join_stmt.body);
        const payload_value = body_alias.value;
        const box_stmt_id = body_alias.next;
        const box_node = self.store.getCFStmtImmediate(box_stmt_id);
        if (box_node.* != .assign_low_level) return false;
        const box_stmt = box_node.assign_low_level;
        if (box_stmt.op != .box_box) return false;
        const box_args = self.store.getLocalSpan(box_stmt.args);
        if (box_args.len != 1 or GuardedList.at(box_args, 0) != payload_value) return false;

        const ret_stmt_id = box_stmt.next;
        const ret_node = self.store.getCFStmtImmediate(ret_stmt_id);
        if (ret_node.* != .ret) return false;
        const ret_stmt = ret_node.ret;
        if (ret_stmt.value != box_stmt.target) return false;

        const unbox_stmt_id = self.skipLocalAliasesAndZsts(join_stmt.remainder);
        const unbox_node = self.store.getCFStmtImmediate(unbox_stmt_id);
        if (unbox_node.* != .assign_low_level) return false;
        const unbox_stmt = unbox_node.assign_low_level;
        if (unbox_stmt.op != .box_unbox) return false;
        const unbox_args = self.store.getLocalSpan(unbox_stmt.args);
        if (unbox_args.len != 1) return false;
        const boxed = GuardedList.at(unbox_args, 0);

        const call_prelude = self.forwardThroughLocalAliasesAndZsts(unbox_stmt.target, unbox_stmt.next);
        const call_stmt_id = call_prelude.next;
        const call_node = self.store.getCFStmtImmediate(call_stmt_id);
        if (call_node.* != .assign_call) return false;
        const call_stmt = call_node.assign_call;
        if (call_stmt.target != join_payload) return false;
        const call_args = self.store.getLocalSpan(call_stmt.args);
        if (!spanHasLocal(call_args, call_prelude.value)) return false;

        const jump_node = self.store.getCFStmtImmediate(call_stmt.next);
        if (jump_node.* != .jump) return false;
        const jump_stmt = jump_node.jump;
        if (jump_stmt.target != join_stmt.id) return false;
        if (try self.jumpCountToJoin(join_stmt.id) != 1) return false;

        const result_box = box_stmt.target;
        if (boxed == result_box) return false;

        const box_layout = self.store.getLocal(boxed).layout_idx;
        if (self.store.getLocal(result_box).layout_idx != box_layout) return false;
        if (self.store.getProcSpecImmediate(self.proc_id).ret_layout != box_layout) return false;

        const box_layout_value = self.layouts.getLayout(box_layout);
        if (box_layout_value.tag != .box) return false;
        const payload_layout = box_layout_value.getIdx();
        if (payloadNeedsOwnedUnbox(self.layouts, payload_layout)) return false;
        if (self.store.getLocal(unbox_stmt.target).layout_idx != payload_layout) return false;
        if (self.store.getLocal(call_prelude.value).layout_idx != payload_layout) return false;
        if (self.store.getLocal(join_payload).layout_idx != payload_layout) return false;
        if (self.store.getLocal(payload_value).layout_idx != payload_layout) return false;

        const ptr_layout = self.layouts.getPtr(payload_layout).?;
        const payload_ptr = try self.addLocal(ptr_layout);
        const store_unit = try self.addLocal(.zst);

        const load_stmt_id = try self.store.addLowLevelStmt(unbox_stmt.target, .ptr_load, &.{payload_ptr}, unbox_stmt.next, reuseOrigin(self.store.stmtOrigin(unbox_stmt_id)));
        const cast_stmt_id = try self.store.addLowLevelStmt(payload_ptr, .ptr_cast, &.{result_box}, load_stmt_id, reuseOrigin(self.store.stmtOrigin(unbox_stmt_id)));

        try self.store.replaceCFStmt(unbox_stmt_id, .{ .assign_low_level = .{
            .target = result_box,
            .op = .box_prepare_update,
            .rc_effect = try self.store.addRcEffect(LowLevelOp.box_prepare_update.rcEffect()),
            .args = try self.store.addLocalSpan(&.{boxed}),
            .next = cast_stmt_id,
        } }, reuseOrigin(self.store.stmtOrigin(unbox_stmt_id)));

        try self.store.replaceCFStmt(box_stmt_id, .{ .assign_low_level = .{
            .target = store_unit,
            .op = .ptr_store,
            .rc_effect = try self.store.addRcEffect(LowLevelOp.ptr_store.rcEffect()),
            .args = try self.store.addLocalSpan(&.{ payload_ptr, payload_value }),
            .next = ret_stmt_id,
        } }, reuseOrigin(self.store.stmtOrigin(box_stmt_id)));

        self.store.getCFStmtPtr(join_stmt_id).* = .{ .join = .{
            .id = join_stmt.id,
            .params = try self.store.addLocalSpan(&.{ join_payload, result_box, payload_ptr }),
            .extra = join_stmt.extra,
            .body = join_stmt.body,
            .remainder = join_stmt.remainder,
        } };

        return true;
    }

    /// Fuse a discarded erased-callable pack into the same-shape pack that
    /// replaces it, so the second pack reuses the first pack's allocation
    /// instead of allocating fresh.
    ///
    /// The matched shape is a proc that packs one erased callable, immediately
    /// packs another of the same payload size and alignment, and returns the
    /// second while never reading the first. Real lowering interposes
    /// `assign_ref .local` aliases (and zero-sized struct statements) between
    /// the two packs and between the second pack and the return, so the matcher
    /// crosses those the way the box variants do: it skips such statements to
    /// reach the second pack, then forwards the second pack's result through an
    /// alias chain to the `ret`.
    ///
    /// Setting `reuse = old.target` makes ARC treat the first pack's allocation
    /// as consumed by the second, so the fusion is only sound when the first
    /// pack's result has no other consumer and the crossed return-chain aliases
    /// are each single-use. Both preconditions are proven from proc-wide operand
    /// read counts rather than assumed from the local shape.
    fn rewritePackedErasedAt(self: *Transform, old_stmt_id: CFStmtId) ResourceError!bool {
        const old_node = self.store.getCFStmtImmediate(old_stmt_id);
        if (old_node.* != .assign_packed_erased_fn) return false;
        const old_stmt = old_node.assign_packed_erased_fn;
        const old_data = self.store.stmtRow(old_stmt.data);
        if (old_data.reuse != .none) return false;

        const new_stmt_id = self.skipLocalAliasesAndZsts(old_stmt.next);
        const new_node = self.store.getCFStmtImmediate(new_stmt_id);
        if (new_node.* != .assign_packed_erased_fn) return false;
        const new_stmt = new_node.assign_packed_erased_fn;
        const new_data = self.store.stmtRow(new_stmt.data);
        if (new_data.reuse != .none) return false;
        if (old_stmt.target == new_stmt.target) return false;
        if (new_data.capture != .none and new_data.capture.get().? == old_stmt.target) return false;

        var return_chain = std.ArrayList(LocalId).empty;
        defer return_chain.deinit(self.scratch_allocator);
        const returned = try body_clone.forwardLocalAliasChainInto(
            self.store,
            self.scratch_allocator,
            new_stmt.target,
            new_stmt.next,
            &return_chain,
        );
        const ret_node = self.store.getCFStmtImmediate(returned.next);
        if (ret_node.* != .ret) return false;
        const ret_stmt = ret_node.ret;
        if (ret_stmt.value != returned.value) return false;

        const erased_layout = self.store.getLocal(old_stmt.target).layout_idx;
        if (self.store.getLocal(new_stmt.target).layout_idx != erased_layout) return false;
        if (self.store.getProcSpecImmediate(self.proc_id).ret_layout != erased_layout) return false;
        if (self.layouts.getLayout(erased_layout).tag != .erased_callable) return false;

        if (!self.samePackedErasedPayloadShape(old_data.capture_layout.get(), new_data.capture_layout.get())) return false;

        // The first pack's allocation becomes the reuse target, so its result
        // must have no other consumer: any read would still be live after the
        // second pack overwrote the allocation. An alias of it read elsewhere
        // shows up here as a nonzero count and declines the rewrite.
        if (self.reads.get(old_stmt.target) != 0) return false;
        // Each crossed return-chain local (the second pack's result and its
        // aliases) must be read exactly once, so the matched chain is that
        // local's only use and no other statement observes it.
        for (return_chain.items) |local| {
            if (self.reads.get(local) != 1) return false;
        }

        const data = try self.store.addStmtRow(LIR.PackedErasedFnData, .{
            .proc = new_data.proc,
            .capture = new_data.capture,
            .capture_layout = new_data.capture_layout,
            .on_drop = new_data.on_drop,
            .on_copy = new_data.on_copy,
            .frozen_capture_layout = new_data.frozen_capture_layout,
            .reuse = .some(old_stmt.target),
        });
        self.store.getCFStmtPtr(new_stmt_id).* = .{ .assign_packed_erased_fn = .{
            .target = new_stmt.target,
            .data = data,
            .next = new_stmt.next,
        } };

        return true;
    }

    fn samePackedErasedPayloadShape(self: *const Transform, old_layout: ?layout_mod.Idx, new_layout: ?layout_mod.Idx) bool {
        if (old_layout == null or new_layout == null) return old_layout == null and new_layout == null;
        const old_size_align = self.layouts.layoutSizeAlign(self.layouts.getLayout(old_layout.?));
        const new_size_align = self.layouts.layoutSizeAlign(self.layouts.getLayout(new_layout.?));
        return old_size_align.size == new_size_align.size and
            old_size_align.alignment.toByteUnits() == new_size_align.alignment.toByteUnits();
    }

    fn forwardThroughLocalAliasesAndZsts(self: *const Transform, source: LocalId, first_stmt: CFStmtId) ForwardedAlias {
        var value = source;
        var current = first_stmt;
        while (true) {
            const node = self.store.getCFStmt(current);
            if (node == .assign_ref) {
                const stmt = node.assign_ref;
                if (stmt.op.kind != .local) return .{ .value = value, .next = current };
                const local = stmt.op.source;
                if (local == value and self.store.getLocal(stmt.target).layout_idx == self.store.getLocal(value).layout_idx) {
                    value = stmt.target;
                }
                current = stmt.next;
                continue;
            }
            if (node == .assign_struct) {
                const stmt = node.assign_struct;
                if (self.store.getLocal(stmt.target).layout_idx != .zst) return .{ .value = value, .next = current };
                if (self.store.getLocalSpan(stmt.fields).len != 0) return .{ .value = value, .next = current };
                current = stmt.next;
                continue;
            }
            return .{ .value = value, .next = current };
        }
    }

    fn skipLocalAliasesAndZsts(self: *const Transform, first_stmt: CFStmtId) CFStmtId {
        var current = first_stmt;
        while (true) {
            const node = self.store.getCFStmtImmediate(current);
            if (node.* == .assign_ref) {
                const stmt = node.assign_ref;
                if (stmt.op.kind != .local) return current;
                current = stmt.next;
                continue;
            }
            if (node.* == .assign_struct) {
                const stmt = node.assign_struct;
                if (self.store.getLocal(stmt.target).layout_idx != .zst) return current;
                if (self.store.getLocalSpan(stmt.fields).len != 0) return current;
                current = stmt.next;
                continue;
            }
            return current;
        }
    }

    fn jumpCountToJoin(self: *Transform, join_id: LIR.JoinPointId) ResourceError!usize {
        const proc = self.store.getProcSpecImmediate(self.proc_id);
        const body = proc.body.get() orelse return 0;

        var work = std.ArrayList(CFStmtId).empty;
        defer work.deinit(self.scratch_allocator);
        var visited = collections.DenseMapUnmanaged(CFStmtId, void).empty;
        defer visited.deinit(self.scratch_allocator);

        var count: usize = 0;
        try work.append(self.scratch_allocator, body);
        while (work.pop()) |stmt_id| {
            const entry = try visited.getOrPut(self.scratch_allocator, stmt_id);
            if (entry.found_existing) continue;

            const stmt = self.store.getCFStmtImmediate(stmt_id);
            if (stmt.* == .jump) {
                if (stmt.jump.target == join_id) count += 1;
            } else {
                try body_clone.appendSuccessors(self.store, &work, stmt_id, self.scratch_allocator);
            }
        }

        return count;
    }

    fn addLocal(self: *Transform, layout_idx: layout_mod.Idx) ResourceError!LocalId {
        const local = try self.store.addLocal(.{ .layout_idx = layout_idx });
        try self.new_locals.append(self.scratch_allocator, local);
        return local;
    }

    fn updateFrameLocals(self: *Transform) ResourceError!void {
        const proc = self.store.getProcSpecImmediate(self.proc_id);
        const old = self.store.getLocalSpan(proc.frame_locals);
        var merged = try std.ArrayList(LocalId).initCapacity(self.scratch_allocator, old.len + self.new_locals.items.len);
        defer merged.deinit(self.scratch_allocator);
        for (0..old.len) |index| merged.appendAssumeCapacity(GuardedList.at(old, index));
        merged.appendSliceAssumeCapacity(self.new_locals.items);
        std.mem.sort(LocalId, merged.items, {}, body_clone.localIdLessThan);
        const unique_len = body_clone.uniqueSortedLocals(merged.items);

        const frame_locals = try self.store.addLocalSpan(merged.items[0..unique_len]);
        self.store.getProcSpecPtr(self.proc_id).frame_locals = frame_locals;
    }

    /// The straight-line successor this pass scans through.
    fn nextOf(self: *const Transform, stmt_id: CFStmtId) ?CFStmtId {
        return body_clone.linearNextOrNull(self.store.getCFStmtImmediate(stmt_id).*);
    }

    // 1A. Identity Box Fold: `box_box(box_unbox(b)) -> ref.local b`

    const UnboxBinding = struct {
        local: LocalId,
        box: LocalId,
        unbox_stmt: CFStmtId,
        unbox_target: LocalId,
    };

    const IdentityFoldState = struct {
        defs: *const body_clone.ReadCounts,
        mutated_boxes: collections.DenseMapUnmanaged(LocalId, void) = .empty,
        visited: collections.DenseMapUnmanaged(CFStmtId, void) = .empty,
        elided_unboxes: collections.DenseMapUnmanaged(CFStmtId, void) = .empty,
        bindings: std.ArrayList(UnboxBinding) = .empty,
        changed: bool = false,

        fn deinit(self: *IdentityFoldState, allocator: Allocator) void {
            self.mutated_boxes.deinit(allocator);
            self.visited.deinit(allocator);
            self.elided_unboxes.deinit(allocator);
            self.bindings.deinit(allocator);
        }

        fn lookup(self: *const IdentityFoldState, local: LocalId) ?UnboxBinding {
            var i = self.bindings.items.len;
            while (i > 0) {
                i -= 1;
                if (self.bindings.items[i].local == local) return self.bindings.items[i];
            }
            return null;
        }
    };

    fn runBoxIdentityFold(self: *Transform, body: CFStmtId, analysis: *body_clone.AnalysisScratch) ResourceError!bool {
        var defs = try body_clone.countReachableDefsWithScratch(self.store, body, analysis);
        defer defs.deinit();

        var state = IdentityFoldState{ .defs = &defs };
        defer state.deinit(self.scratch_allocator);

        // Collect any box local mutated by an existing box-reuse/overwrite op
        // or written by `set_local`.
        {
            var reachable = try body_clone.ReachableStmts.initWithScratch(self.store, body, analysis);
            defer reachable.deinit();
            while (try reachable.next()) |stmt_id| {
                const stmt = self.store.getCFStmtImmediate(stmt_id);
                if (stmt.* == .set_local) {
                    try state.mutated_boxes.put(self.scratch_allocator, stmt.set_local.target, {});
                } else if (stmt.* == .assign_low_level) {
                    const ll = stmt.assign_low_level;
                    if (ll.op == .box_prepare_update or ll.op == .box_prepare_overwrite) {
                        const args = self.store.getLocalSpan(ll.args);
                        if (args.len >= 1) {
                            try state.mutated_boxes.put(self.scratch_allocator, GuardedList.at(args, 0), {});
                        }
                    }
                }
            }
        }

        try self.walkIdentityFold(&state, body);
        return state.changed;
    }

    fn walkIdentityFold(self: *Transform, state: *IdentityFoldState, start_stmt: CFStmtId) ResourceError!void {
        const saved_len = state.bindings.items.len;
        defer state.bindings.shrinkRetainingCapacity(saved_len);

        var current = start_stmt;
        while (true) {
            const visit = try state.visited.getOrPut(self.scratch_allocator, current);
            if (visit.found_existing) return;

            const stmt = self.store.getCFStmtImmediate(current).*;
            switch (stmt) {
                .assign_low_level => |ll| {
                    const args = self.store.getLocalSpan(ll.args);
                    if ((ll.op == .box_unbox or ll.op == .box_unbox_borrowed) and args.len == 1) {
                        const boxed = GuardedList.at(args, 0);
                        const box_layout = self.layouts.getLayout(self.store.getLocal(boxed).layout_idx);
                        if ((box_layout.tag == .box or box_layout.tag == .box_of_zst) and
                            state.defs.get(boxed) <= 1 and
                            state.defs.get(ll.target) == 1 and
                            !state.mutated_boxes.contains(boxed))
                        {
                            try state.bindings.append(self.scratch_allocator, .{
                                .local = ll.target,
                                .box = boxed,
                                .unbox_stmt = current,
                                .unbox_target = ll.target,
                            });
                        }
                    } else if (ll.op == .box_box and args.len == 1) {
                        const payload = GuardedList.at(args, 0);
                        if (state.lookup(payload)) |binding| {
                            if (self.store.getLocal(ll.target).layout_idx == self.store.getLocal(binding.box).layout_idx) {
                                try self.store.replaceCFStmt(current, .{ .assign_ref = .{
                                    .target = ll.target,
                                    .op = .local(binding.box),
                                    .next = ll.next,
                                } }, reuseOrigin(self.store.stmtOrigin(current)));
                                if (payload == binding.unbox_target and
                                    self.reads.get(binding.unbox_target) == 1 and
                                    !state.elided_unboxes.contains(binding.unbox_stmt))
                                {
                                    const unbox_next = self.store.getCFStmtImmediate(binding.unbox_stmt).assign_low_level.next;
                                    const dead_zst = try self.addLocal(.zst);
                                    try self.store.replaceCFStmt(binding.unbox_stmt, .{ .assign_struct = .{
                                        .target = dead_zst,
                                        .fields = try self.store.addLocalSpan(&.{}),
                                        .next = unbox_next,
                                    } }, reuseOrigin(self.store.stmtOrigin(binding.unbox_stmt)));
                                    try state.elided_unboxes.put(self.scratch_allocator, binding.unbox_stmt, {});
                                }
                                state.changed = true;
                            }
                        }
                    }
                    current = ll.next;
                },
                .assign_ref => |ref_stmt| {
                    if (ref_stmt.op.kind == .local) {
                        if (state.lookup(ref_stmt.op.source)) |binding| {
                            if (state.defs.get(ref_stmt.target) == 1 and
                                self.store.getLocal(ref_stmt.target).layout_idx == self.store.getLocal(ref_stmt.op.source).layout_idx)
                            {
                                try state.bindings.append(self.scratch_allocator, .{
                                    .local = ref_stmt.target,
                                    .box = binding.box,
                                    .unbox_stmt = binding.unbox_stmt,
                                    .unbox_target = binding.unbox_target,
                                });
                            }
                        }
                    }
                    current = ref_stmt.next;
                },
                .join => |join_stmt| {
                    // Bindings active before `join` dominate both `remainder`
                    // and `body`; bindings inside `remainder` do not dominate `body`.
                    try self.walkIdentityFold(state, join_stmt.remainder);
                    try self.walkIdentityFold(state, join_stmt.body);
                    return;
                },
                .switch_stmt => |sw| {
                    const branches = self.store.getCFSwitchBranches(sw.branches);
                    for (0..branches.len) |idx| {
                        try self.walkIdentityFold(state, GuardedList.at(branches, idx).body);
                    }
                    try self.walkIdentityFold(state, sw.default_branch);
                    if (sw.continuation) |cont| {
                        try self.walkIdentityFold(state, cont);
                    }
                    return;
                },
                .str_match => |sm| {
                    try self.walkIdentityFold(state, sm.on_match);
                    try self.walkIdentityFold(state, sm.on_miss);
                    return;
                },
                .str_match_set => |sms| {
                    const arms = self.store.getStrMatchArms(sms.arms);
                    for (0..arms.len) |idx| {
                        try self.walkIdentityFold(state, GuardedList.at(arms, idx).on_match);
                    }
                    try self.walkIdentityFold(state, sms.on_miss);
                    return;
                },
                .switch_initialized_payload => |sw| {
                    try self.walkIdentityFold(state, sw.initialized_branch);
                    try self.walkIdentityFold(state, sw.uninitialized_branch);
                    return;
                },
                .ret,
                .jump,
                .crash,
                .expect_err,
                .runtime_error,
                .comptime_exhaustiveness_failed,
                => return,
                inline .init_uninitialized,
                .assign_literal,
                .assign_call,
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
                .incref,
                .decref,
                .decref_if_initialized,
                .free,
                .dyn,
                .arena_enter,
                .arena_exit,
                => |s| {
                    current = s.next;
                },
            }
        }
    }

    // 1B. TRMC Hole Reuse:
    //     `payload = box_unbox(b); ... hole_box = box_alloc_zeroed(); hole_ptr = ptr_cast(hole_box); ... set loop_hole := hole_ptr; jump loop_j`
    //  -> `hole_box = box_prepare_update(b); hole_ptr = ptr_cast(hole_box); payload = ptr_load(hole_ptr)`

    fn runTrmcBoxReuse(self: *Transform, body: CFStmtId, analysis: *body_clone.AnalysisScratch) ResourceError!bool {
        var defs = try body_clone.countReachableDefsWithScratch(self.store, body, analysis);
        defer defs.deinit();

        var join_by_id = collections.DenseMapUnmanaged(LIR.JoinPointId, CFStmtId).empty;
        defer join_by_id.deinit(self.scratch_allocator);
        var unbox_stmts = std.ArrayList(CFStmtId).empty;
        defer unbox_stmts.deinit(self.scratch_allocator);

        {
            var reachable = try body_clone.ReachableStmts.initWithScratch(self.store, body, analysis);
            defer reachable.deinit();
            while (try reachable.next()) |stmt_id| {
                const stmt = self.store.getCFStmtImmediate(stmt_id);
                if (stmt.* == .join) {
                    try join_by_id.put(self.scratch_allocator, stmt.join.id, stmt_id);
                } else if (stmt.* == .assign_low_level and stmt.assign_low_level.op == .box_unbox) {
                    try unbox_stmts.append(self.scratch_allocator, stmt_id);
                }
            }
        }

        var consumed_boxes = collections.DenseMapUnmanaged(LocalId, void).empty;
        defer consumed_boxes.deinit(self.scratch_allocator);
        var consumed_allocs = collections.DenseMapUnmanaged(CFStmtId, void).empty;
        defer consumed_allocs.deinit(self.scratch_allocator);
        var changed = false;

        for (unbox_stmts.items) |unbox_stmt_id| {
            const unbox_node = self.store.getCFStmtImmediate(unbox_stmt_id);
            if (unbox_node.* != .assign_low_level) continue;
            const unbox_stmt = unbox_node.assign_low_level;
            if (unbox_stmt.op != .box_unbox) continue;
            const unbox_args = self.store.getLocalSpan(unbox_stmt.args);
            if (unbox_args.len != 1) continue;
            const boxed = GuardedList.at(unbox_args, 0);
            if (consumed_boxes.contains(boxed)) continue;
            if (self.reads.get(boxed) != 1 or defs.get(boxed) > 1) continue;

            const box_layout = self.store.getLocal(boxed).layout_idx;
            const box_lv = self.layouts.getLayout(box_layout);
            if (box_lv.tag != .box) continue;
            const payload_layout = box_lv.getIdx();
            if (self.layouts.layoutSizeAlign(self.layouts.getLayout(payload_layout)).size == 0) continue;
            if (self.store.getLocal(unbox_stmt.target).layout_idx != payload_layout) continue;
            const ptr_layout = self.layouts.getPtr(payload_layout) orelse continue;

            // Search straight-line successor chain for matching `hole_box = box_alloc_zeroed()`.
            var alloc_stmt_id: ?CFStmtId = null;
            var cur = unbox_stmt.next;
            var budget = self.store.cfStmtCount();
            while (budget > 0) : (budget -= 1) {
                const node = self.store.getCFStmtImmediate(cur);
                if (node.* == .assign_low_level and node.assign_low_level.op == .box_alloc_zeroed and !consumed_allocs.contains(cur)) {
                    const candidate_box = node.assign_low_level.target;
                    if (candidate_box != boxed and
                        self.store.getLocal(candidate_box).layout_idx == box_layout and
                        defs.get(candidate_box) == 1)
                    {
                        alloc_stmt_id = cur;
                        break;
                    }
                }
                cur = self.nextOf(cur) orelse break;
            }
            const hole_alloc_id = alloc_stmt_id orelse continue;
            const hole_alloc_stmt = self.store.getCFStmtImmediate(hole_alloc_id).assign_low_level;
            const hole_box = hole_alloc_stmt.target;

            // Search straight-line after `hole_alloc_id` for `hole_ptr = ptr_cast(hole_box)`.
            var cast_stmt_id: ?CFStmtId = null;
            cur = hole_alloc_stmt.next;
            budget = self.store.cfStmtCount();
            while (budget > 0) : (budget -= 1) {
                const node = self.store.getCFStmtImmediate(cur);
                if (node.* == .assign_low_level and node.assign_low_level.op == .ptr_cast) {
                    const c_args = self.store.getLocalSpan(node.assign_low_level.args);
                    if (c_args.len == 1 and
                        GuardedList.at(c_args, 0) == hole_box and
                        self.store.getLocal(node.assign_low_level.target).layout_idx == ptr_layout and
                        defs.get(node.assign_low_level.target) == 1)
                    {
                        cast_stmt_id = cur;
                        break;
                    }
                }
                cur = self.nextOf(cur) orelse break;
            }
            const hole_cast_id = cast_stmt_id orelse continue;
            const hole_cast_stmt = self.store.getCFStmtImmediate(hole_cast_id).assign_low_level;
            const hole_ptr = hole_cast_stmt.target;

            // Verify neither `hole_box` nor `hole_ptr` is mentioned before its original definition.
            var clean_prefix = true;
            cur = unbox_stmt.next;
            while (cur != hole_alloc_id) {
                const s = self.store.getCFStmtImmediate(cur).*;
                if (body_clone.stmtMentionsLocal(self.store, s, hole_box) or
                    body_clone.stmtMentionsLocal(self.store, s, hole_ptr))
                {
                    clean_prefix = false;
                    break;
                }
                cur = body_clone.linearNextOrNull(s) orelse {
                    clean_prefix = false;
                    break;
                };
            }
            if (!clean_prefix) continue;
            cur = hole_alloc_stmt.next;
            while (cur != hole_cast_id) {
                const s = self.store.getCFStmtImmediate(cur).*;
                if (body_clone.stmtMentionsLocal(self.store, s, hole_ptr)) {
                    clean_prefix = false;
                    break;
                }
                cur = body_clone.linearNextOrNull(s) orelse {
                    clean_prefix = false;
                    break;
                };
            }
            if (!clean_prefix) continue;

            // Prove the hole is unconditionally filled: `hole_ptr` initializes a
            // join parameter `loop_hole` before `jump loop_j`, and every non-crash
            // path through `loop_j.body` writes `ptr_store(loop_hole, ...)` before
            // returning or jumping.
            var loop_hole_param: ?LocalId = null;
            var target_join_id: ?LIR.JoinPointId = null;
            cur = hole_cast_stmt.next;
            budget = self.store.cfStmtCount();
            while (budget > 0) : (budget -= 1) {
                const node = self.store.getCFStmtImmediate(cur);
                if (node.* == .set_local) {
                    const set_stmt = node.set_local;
                    if (set_stmt.mode == .initialize_join_param and set_stmt.value == hole_ptr) {
                        loop_hole_param = set_stmt.target;
                    } else if (loop_hole_param != null and set_stmt.target == loop_hole_param.?) {
                        loop_hole_param = null;
                    }
                    cur = set_stmt.next;
                } else if (node.* == .jump) {
                    target_join_id = node.jump.target;
                    break;
                } else {
                    cur = self.nextOf(cur) orelse break;
                }
            }
            const hole_param = loop_hole_param orelse continue;
            const join_id = target_join_id orelse continue;
            const join_stmt_id = join_by_id.get(join_id) orelse continue;
            const join_stmt = self.store.getCFStmtImmediate(join_stmt_id).join;
            if (!spanHasLocal(self.store.getLocalSpan(join_stmt.params), hole_param)) continue;
            if (!try self.joinParamAlwaysStored(join_stmt.body, hole_param, join_id, &join_by_id)) continue;

            // Rewrite:
            //   hole_box = box_prepare_update(boxed)
            //   hole_ptr = ptr_cast(hole_box)
            //   payload  = ptr_load(hole_ptr)
            const unbox_origin = reuseOrigin(self.store.stmtOrigin(unbox_stmt_id));
            const load_stmt_id = try self.store.addLowLevelStmt(unbox_stmt.target, .ptr_load, &.{hole_ptr}, unbox_stmt.next, unbox_origin);
            const new_cast_stmt_id = try self.store.addLowLevelStmt(hole_ptr, .ptr_cast, &.{hole_box}, load_stmt_id, unbox_origin);

            try self.store.replaceCFStmt(unbox_stmt_id, .{ .assign_low_level = .{
                .target = hole_box,
                .op = .box_prepare_update,
                .rc_effect = try self.store.addRcEffect(LowLevelOp.box_prepare_update.rcEffect()),
                .args = try self.store.addLocalSpan(&.{boxed}),
                .next = new_cast_stmt_id,
            } }, unbox_origin);

            const dead_zst1 = try self.addLocal(.zst);
            try self.store.replaceCFStmt(hole_alloc_id, .{ .assign_struct = .{
                .target = dead_zst1,
                .fields = try self.store.addLocalSpan(&.{}),
                .next = hole_alloc_stmt.next,
            } }, reuseOrigin(self.store.stmtOrigin(hole_alloc_id)));

            const dead_zst2 = try self.addLocal(.zst);
            try self.store.replaceCFStmt(hole_cast_id, .{ .assign_struct = .{
                .target = dead_zst2,
                .fields = try self.store.addLocalSpan(&.{}),
                .next = hole_cast_stmt.next,
            } }, reuseOrigin(self.store.stmtOrigin(hole_cast_id)));

            try consumed_boxes.put(self.scratch_allocator, boxed, {});
            try consumed_allocs.put(self.scratch_allocator, hole_alloc_id, {});
            changed = true;
        }

        return changed;
    }

    /// True when every non-crash path from `start` executes `ptr_store(hole_param, ...)`
    /// before any `ret`, back-edge jump to `loop_join_id`, or overwrite of `hole_param`.
    fn joinParamAlwaysStored(
        self: *Transform,
        start: CFStmtId,
        hole_param: LocalId,
        loop_join_id: LIR.JoinPointId,
        join_by_id: *const collections.DenseMapUnmanaged(LIR.JoinPointId, CFStmtId),
    ) ResourceError!bool {
        var work = std.ArrayList(CFStmtId).empty;
        defer work.deinit(self.scratch_allocator);
        var visited = collections.DenseMapUnmanaged(CFStmtId, void).empty;
        defer visited.deinit(self.scratch_allocator);

        try work.append(self.scratch_allocator, start);
        while (work.pop()) |stmt_id| {
            const entry = try visited.getOrPut(self.scratch_allocator, stmt_id);
            if (entry.found_existing) continue;

            const stmt = self.store.getCFStmtImmediate(stmt_id).*;
            switch (stmt) {
                .assign_low_level => |ll| {
                    if (ll.op == .ptr_store) {
                        const args = self.store.getLocalSpan(ll.args);
                        if (args.len >= 1 and GuardedList.at(args, 0) == hole_param) {
                            continue; // This path filled `hole_param`.
                        }
                    }
                    try work.append(self.scratch_allocator, ll.next);
                },
                .set_local => |set_stmt| {
                    if (set_stmt.target == hole_param) return false;
                    try work.append(self.scratch_allocator, set_stmt.next);
                },
                .ret => return false,
                .jump => |jmp| {
                    if (jmp.target == loop_join_id) return false;
                    const inner_join_id = join_by_id.get(jmp.target) orelse return false;
                    const inner_join = self.store.getCFStmtImmediate(inner_join_id).join;
                    if (spanHasLocal(self.store.getLocalSpan(inner_join.params), hole_param)) return false;
                    try work.append(self.scratch_allocator, inner_join.body);
                },
                .crash => continue,
                .switch_stmt => |sw| {
                    const branches = self.store.getCFSwitchBranches(sw.branches);
                    for (0..branches.len) |idx| {
                        try work.append(self.scratch_allocator, GuardedList.at(branches, idx).body);
                    }
                    try work.append(self.scratch_allocator, sw.default_branch);
                },
                .join => |j| {
                    try work.append(self.scratch_allocator, j.remainder);
                },
                .str_match => |sm| {
                    try work.append(self.scratch_allocator, sm.on_match);
                    try work.append(self.scratch_allocator, sm.on_miss);
                },
                .str_match_set => |sms| {
                    const arms = self.store.getStrMatchArms(sms.arms);
                    for (0..arms.len) |idx| {
                        try work.append(self.scratch_allocator, GuardedList.at(arms, idx).on_match);
                    }
                    try work.append(self.scratch_allocator, sms.on_miss);
                },
                .switch_initialized_payload => |sw| {
                    try work.append(self.scratch_allocator, sw.initialized_branch);
                    try work.append(self.scratch_allocator, sw.uninitialized_branch);
                },
                .expect_err, .runtime_error, .comptime_exhaustiveness_failed => continue,
                inline .init_uninitialized,
                .assign_ref,
                .assign_literal,
                .assign_call,
                .assign_call_erased,
                .assign_packed_erased_fn,
                .assign_list,
                .assign_struct,
                .assign_tag,
                .store_struct,
                .store_tag,
                .debug,
                .expect,
                .incref,
                .decref,
                .decref_if_initialized,
                .free,
                .dyn,
                .arena_enter,
                .arena_exit,
                => |s| {
                    try work.append(self.scratch_allocator, s.next);
                },
            }
        }
        return true;
    }

    // 1C. General Dead-Box Overwrite Reuse:
    //     `payload = box_unbox(b); ... res = box_box(new_val)`
    //  -> `res = box_prepare_overwrite(b); p = ptr_cast(res); _ = ptr_store(p, new_val)`

    const JumpHop = struct {
        jump_stmt: CFStmtId,
        join_stmt: CFStmtId,
    };

    const OverwriteMatch = struct {
        box_stmt: CFStmtId,
        hop_start: usize,
        hop_len: usize,
    };

    const OverwriteCtx = struct {
        defs: *const body_clone.ReadCounts,
        join_by_id: collections.DenseMapUnmanaged(LIR.JoinPointId, CFStmtId) = .empty,
        jump_counts: collections.DenseMapUnmanaged(LIR.JoinPointId, u32) = .empty,
        visited: collections.DenseMapUnmanaged(CFStmtId, void) = .empty,
        consumed_boxes: collections.DenseMapUnmanaged(LocalId, void) = .empty,
        rewritten_box_stmts: collections.DenseMapUnmanaged(CFStmtId, void) = .empty,
        enclosing_joins: std.ArrayList(CFStmtId) = .empty,
        changed: bool = false,

        fn deinit(self: *OverwriteCtx, allocator: Allocator) void {
            self.join_by_id.deinit(allocator);
            self.jump_counts.deinit(allocator);
            self.visited.deinit(allocator);
            self.consumed_boxes.deinit(allocator);
            self.rewritten_box_stmts.deinit(allocator);
            self.enclosing_joins.deinit(allocator);
        }
    };

    const OverwriteSearch = struct {
        boxed: LocalId,
        box_layout: layout_mod.Idx,
        payload_has_rc: bool,
        enclosing: std.ArrayList(CFStmtId) = .empty,
        hops: std.ArrayList(JumpHop) = .empty,
        forbidden_conts: std.ArrayList(CFStmtId) = .empty,
        all_hops: std.ArrayList(JumpHop) = .empty,
        matches: std.ArrayList(OverwriteMatch) = .empty,
        seen: collections.DenseMapUnmanaged(CFStmtId, void) = .empty,

        fn deinit(self: *OverwriteSearch, allocator: Allocator) void {
            self.enclosing.deinit(allocator);
            self.hops.deinit(allocator);
            self.forbidden_conts.deinit(allocator);
            self.all_hops.deinit(allocator);
            self.matches.deinit(allocator);
            self.seen.deinit(allocator);
        }

        fn isForbiddenCont(self: *const OverwriteSearch, stmt_id: CFStmtId) bool {
            for (self.forbidden_conts.items) |c| {
                if (c == stmt_id) return true;
            }
            return false;
        }
    };

    fn runBoxOverwriteReuse(self: *Transform, body: CFStmtId, analysis: *body_clone.AnalysisScratch) ResourceError!bool {
        var defs = try body_clone.countReachableDefsWithScratch(self.store, body, analysis);
        defer defs.deinit();

        var ctx = OverwriteCtx{ .defs = &defs };
        defer ctx.deinit(self.scratch_allocator);

        {
            var reachable = try body_clone.ReachableStmts.initWithScratch(self.store, body, analysis);
            defer reachable.deinit();
            while (try reachable.next()) |stmt_id| {
                const stmt = self.store.getCFStmtImmediate(stmt_id);
                if (stmt.* == .join) {
                    try ctx.join_by_id.put(self.scratch_allocator, stmt.join.id, stmt_id);
                } else if (stmt.* == .jump) {
                    const entry = try ctx.jump_counts.getOrPut(self.scratch_allocator, stmt.jump.target);
                    if (!entry.found_existing) entry.value_ptr.* = 0;
                    entry.value_ptr.* += 1;
                }
            }
        }

        try self.walkOverwriteCandidates(&ctx, body);
        return ctx.changed;
    }

    fn walkOverwriteCandidates(self: *Transform, ctx: *OverwriteCtx, start_stmt: CFStmtId) ResourceError!void {
        var current = start_stmt;
        while (true) {
            const visit = try ctx.visited.getOrPut(self.scratch_allocator, current);
            if (visit.found_existing) return;

            const stmt = self.store.getCFStmtImmediate(current).*;
            switch (stmt) {
                .assign_low_level => |ll| {
                    if (ll.op == .box_unbox) {
                        const args = self.store.getLocalSpan(ll.args);
                        if (args.len == 1) {
                            const boxed = GuardedList.at(args, 0);
                            if (!ctx.consumed_boxes.contains(boxed) and
                                self.reads.get(boxed) == 1 and
                                ctx.defs.get(boxed) <= 1)
                            {
                                try self.tryRewriteBoxOverwrite(ctx, ll.next, boxed, ll.target);
                            }
                        }
                    }
                    current = ll.next;
                },
                .join => |j| {
                    const saved = ctx.enclosing_joins.items.len;
                    try ctx.enclosing_joins.append(self.scratch_allocator, current);
                    try self.walkOverwriteCandidates(ctx, j.remainder);
                    ctx.enclosing_joins.shrinkRetainingCapacity(saved);
                    try self.walkOverwriteCandidates(ctx, j.body);
                    return;
                },
                .switch_stmt => |sw| {
                    const branches = self.store.getCFSwitchBranches(sw.branches);
                    for (0..branches.len) |idx| {
                        try self.walkOverwriteCandidates(ctx, GuardedList.at(branches, idx).body);
                    }
                    try self.walkOverwriteCandidates(ctx, sw.default_branch);
                    if (sw.continuation) |cont| {
                        try self.walkOverwriteCandidates(ctx, cont);
                    }
                    return;
                },
                .str_match => |sm| {
                    try self.walkOverwriteCandidates(ctx, sm.on_match);
                    try self.walkOverwriteCandidates(ctx, sm.on_miss);
                    return;
                },
                .str_match_set => |sms| {
                    const arms = self.store.getStrMatchArms(sms.arms);
                    for (0..arms.len) |idx| {
                        try self.walkOverwriteCandidates(ctx, GuardedList.at(arms, idx).on_match);
                    }
                    try self.walkOverwriteCandidates(ctx, sms.on_miss);
                    return;
                },
                .switch_initialized_payload => |sw| {
                    try self.walkOverwriteCandidates(ctx, sw.initialized_branch);
                    try self.walkOverwriteCandidates(ctx, sw.uninitialized_branch);
                    return;
                },
                .ret,
                .jump,
                .crash,
                .expect_err,
                .runtime_error,
                .comptime_exhaustiveness_failed,
                => return,
                inline .init_uninitialized,
                .assign_ref,
                .assign_literal,
                .assign_call,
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
                .incref,
                .decref,
                .decref_if_initialized,
                .free,
                .dyn,
                .arena_enter,
                .arena_exit,
                => |s| {
                    current = s.next;
                },
            }
        }
    }

    fn tryRewriteBoxOverwrite(self: *Transform, ctx: *OverwriteCtx, after_unbox: CFStmtId, boxed: LocalId, unbox_target: LocalId) ResourceError!void {
        const box_layout = self.store.getLocal(boxed).layout_idx;
        const box_lv = self.layouts.getLayout(box_layout);
        if (box_lv.tag != .box) return;
        const payload_layout = box_lv.getIdx();
        const payload_lv = self.layouts.getLayout(payload_layout);
        if (self.layouts.layoutSizeAlign(payload_lv).size == 0) return;
        if (self.store.getLocal(unbox_target).layout_idx != payload_layout) return;
        const ptr_layout = self.layouts.getPtr(payload_layout) orelse return;

        var search = OverwriteSearch{
            .boxed = boxed,
            .box_layout = box_layout,
            .payload_has_rc = self.layouts.layoutContainsRefcounted(payload_lv),
        };
        defer search.deinit(self.scratch_allocator);
        try search.enclosing.appendSlice(self.scratch_allocator, ctx.enclosing_joins.items);

        try self.findOverwriteMatches(ctx, &search, after_unbox);
        if (search.matches.items.len == 0) return;

        // Thread `boxed` through any single-jump joins crossed along each match's
        // hop chain, deduplicating by join statement id for this `boxed`.
        var join_param_map = collections.DenseMapUnmanaged(CFStmtId, LocalId).empty;
        defer join_param_map.deinit(self.scratch_allocator);
        var any_rewritten = false;

        for (search.matches.items) |m| {
            const box_node = self.store.getCFStmtImmediate(m.box_stmt);
            if (box_node.* != .assign_low_level or box_node.assign_low_level.op != .box_box) continue;
            if (ctx.rewritten_box_stmts.contains(m.box_stmt)) continue;
            const box_stmt = box_node.assign_low_level;
            const box_args = self.store.getLocalSpan(box_stmt.args);
            if (box_args.len != 1) continue;
            const new_payload = GuardedList.at(box_args, 0);

            var incoming_box = boxed;
            const hops = search.all_hops.items[m.hop_start .. m.hop_start + m.hop_len];
            for (hops) |hop| {
                if (join_param_map.get(hop.join_stmt)) |existing_param| {
                    incoming_box = existing_param;
                    continue;
                }
                const param_local = try self.addLocal(box_layout);
                const join_stmt = self.store.getCFStmtImmediate(hop.join_stmt).join;
                const old_params = self.store.getLocalSpan(join_stmt.params);
                var updated = try std.ArrayList(LocalId).initCapacity(self.scratch_allocator, old_params.len + 1);
                defer updated.deinit(self.scratch_allocator);
                for (0..old_params.len) |pi| updated.appendAssumeCapacity(GuardedList.at(old_params, pi));
                updated.appendAssumeCapacity(param_local);
                const new_params = try self.store.addLocalSpan(updated.items);
                self.store.getCFStmtPtr(hop.join_stmt).join.params = new_params;

                // Replace `jump j` with `set param_local := incoming_box (initialize_join_param); jump j`.
                const jump_stmt = self.store.getCFStmtImmediate(hop.jump_stmt).jump;
                const jump_origin = reuseOrigin(self.store.stmtOrigin(hop.jump_stmt));
                const new_jump_id = try self.store.addCFStmt(.{ .jump = jump_stmt }, jump_origin);
                try self.store.replaceCFStmt(hop.jump_stmt, .{ .set_local = .{
                    .target = param_local,
                    .value = incoming_box,
                    .mode = .initialize_join_param,
                    .next = new_jump_id,
                } }, jump_origin);

                try join_param_map.put(self.scratch_allocator, hop.join_stmt, param_local);
                incoming_box = param_local;
            }

            const payload_ptr = try self.addLocal(ptr_layout);
            const store_unit = try self.addLocal(.zst);
            const box_origin = reuseOrigin(self.store.stmtOrigin(m.box_stmt));
            const store_id = try self.store.addLowLevelStmt(store_unit, .ptr_store, &.{ payload_ptr, new_payload }, box_stmt.next, box_origin);
            const cast_id = try self.store.addLowLevelStmt(payload_ptr, .ptr_cast, &.{box_stmt.target}, store_id, box_origin);

            try self.store.replaceCFStmt(m.box_stmt, .{ .assign_low_level = .{
                .target = box_stmt.target,
                .op = .box_prepare_overwrite,
                .rc_effect = try self.store.addRcEffect(LowLevelOp.box_prepare_overwrite.rcEffect()),
                .args = try self.store.addLocalSpan(&.{incoming_box}),
                .next = cast_id,
            } }, box_origin);

            try ctx.rewritten_box_stmts.put(self.scratch_allocator, m.box_stmt, {});
            any_rewritten = true;
            ctx.changed = true;
        }

        if (any_rewritten) {
            try ctx.consumed_boxes.put(self.scratch_allocator, boxed, {});
        }
    }

    fn findOverwriteMatches(self: *Transform, ctx: *const OverwriteCtx, search: *OverwriteSearch, start_stmt: CFStmtId) ResourceError!void {
        const saved_enclosing = try self.scratch_allocator.dupe(CFStmtId, search.enclosing.items);
        const saved_hops = search.hops.items.len;
        const saved_conts = search.forbidden_conts.items.len;
        defer {
            search.enclosing.clearRetainingCapacity();
            search.enclosing.appendSliceAssumeCapacity(saved_enclosing);
            self.scratch_allocator.free(saved_enclosing);
            search.hops.shrinkRetainingCapacity(saved_hops);
            search.forbidden_conts.shrinkRetainingCapacity(saved_conts);
        }

        var current = start_stmt;
        while (true) {
            if (search.isForbiddenCont(current)) return;
            const visit = try search.seen.getOrPut(self.scratch_allocator, current);
            if (visit.found_existing) return;

            const stmt = self.store.getCFStmtImmediate(current).*;
            switch (stmt) {
                .assign_low_level => |ll| {
                    if (ll.op == .box_box and !ctx.rewritten_box_stmts.contains(current)) {
                        const args = self.store.getLocalSpan(ll.args);
                        if (args.len == 1) {
                            const new_payload = GuardedList.at(args, 0);
                            if (self.store.getLocal(ll.target).layout_idx == search.box_layout and
                                ll.target != search.boxed and
                                new_payload != search.boxed)
                            {
                                const hop_start = search.all_hops.items.len;
                                try search.all_hops.appendSlice(self.scratch_allocator, search.hops.items);
                                try search.matches.append(self.scratch_allocator, .{
                                    .box_stmt = current,
                                    .hop_start = hop_start,
                                    .hop_len = search.hops.items.len,
                                });
                                return; // Consume `boxed` at most once along this path.
                            }
                        }
                    }
                    // Keeping a refcounted-payload box alive across a uniqueness-checked
                    // op would hold child refcounts at >= 2 and force a COW copy.
                    if (search.payload_has_rc) {
                        const effect = ll.op.rcEffect();
                        if (ll.op.observesRefcount() or effect.may_runtime_uniqueness_check_args != 0) {
                            return;
                        }
                    }
                    current = ll.next;
                },
                .assign_call, .assign_call_erased, .dyn => {
                    if (search.payload_has_rc) return;
                    current = body_clone.linearNextOrNull(stmt) orelse return;
                },
                .switch_stmt => |sw| {
                    if (sw.continuation) |cont| {
                        try search.forbidden_conts.append(self.scratch_allocator, cont);
                    }
                    const branches = self.store.getCFSwitchBranches(sw.branches);
                    for (0..branches.len) |idx| {
                        try self.findOverwriteMatches(ctx, search, GuardedList.at(branches, idx).body);
                    }
                    try self.findOverwriteMatches(ctx, search, sw.default_branch);
                    return;
                },
                .join => |j| {
                    try search.enclosing.append(self.scratch_allocator, current);
                    current = j.remainder;
                },
                .jump => |jmp| {
                    // Only cross a forward jump into a lexically enclosing join
                    // whose single entry is this jump.
                    if ((ctx.jump_counts.get(jmp.target) orelse 0) != 1) return;
                    const join_stmt_id = ctx.join_by_id.get(jmp.target) orelse return;
                    var enc_idx: ?usize = null;
                    for (search.enclosing.items, 0..) |enc_stmt, idx| {
                        if (enc_stmt == join_stmt_id) {
                            enc_idx = idx;
                            break;
                        }
                    }
                    const found_idx = enc_idx orelse return;
                    const join_stmt = self.store.getCFStmtImmediate(join_stmt_id).join;
                    const join_extra = self.store.stmtRowOrDefault(join_stmt.extra);
                    if (self.store.getLocalSpan(join_extra.maybe_uninitialized_params).len != 0) return;
                    if (self.store.getLocalSpan(join_extra.maybe_uninitialized_conditions).len != 0) return;
                    if (self.store.getU64Span(join_extra.maybe_uninitialized_condition_masks).len != 0) return;

                    // Pop enclosing joins up to and including `join_stmt_id` so
                    // `join.body` sees only joins outside `join_stmt_id`.
                    search.enclosing.shrinkRetainingCapacity(found_idx);
                    try search.hops.append(self.scratch_allocator, .{
                        .jump_stmt = current,
                        .join_stmt = join_stmt_id,
                    });
                    current = join_stmt.body;
                },
                .switch_initialized_payload,
                .str_match,
                .str_match_set,
                .ret,
                .crash,
                .expect_err,
                .runtime_error,
                .comptime_exhaustiveness_failed,
                .arena_enter,
                .arena_exit,
                => return,
                inline .init_uninitialized,
                .assign_ref,
                .assign_literal,
                .assign_packed_erased_fn,
                .assign_list,
                .assign_struct,
                .assign_tag,
                .store_struct,
                .store_tag,
                .set_local,
                .debug,
                .expect,
                .incref,
                .decref,
                .decref_if_initialized,
                .free,
                => |s| {
                    current = s.next;
                },
            }
        }
    }
};

/// Origin of a statement this pass produces in place of `rewritten`'s.
fn reuseOrigin(rewritten: LIR.StmtOrigin) LIR.StmtOrigin {
    var origin = rewritten;
    origin.kind = .box_reuse;
    return origin;
}

fn payloadNeedsOwnedUnbox(layouts: *const layout_mod.Store, payload_layout: layout_mod.Idx) bool {
    const payload = layouts.getLayout(payload_layout);
    if (!layouts.layoutContainsRefcounted(payload)) return false;
    return switch (payload.tag) {
        .list, .struct_, .tag_union, .closure, .erased_callable => true,
        .scalar, .list_of_zst, .box, .box_of_zst, .zst, .hole, .ptr, .dynamic => false,
    };
}

fn spanHasLocal(locals: anytype, needle: LocalId) bool {
    for (0..locals.len) |index| {
        if (GuardedList.at(locals, index) == needle) return true;
    }
    return false;
}

fn testLocal(store: *LirStore, layout_idx: layout_mod.Idx) ResourceError!LocalId {
    return try store.addLocal(.{ .layout_idx = layout_idx });
}

fn testLowLevel(store: *LirStore, target: LocalId, op: LowLevelOp, args: []const LocalId, next: CFStmtId) ResourceError!CFStmtId {
    return try store.addCFStmt(.{ .assign_low_level = .{
        .target = target,
        .op = op,
        .rc_effect = try store.addRcEffect(op.rcEffect()),
        .args = try store.addLocalSpan(args),
        .next = next,
    } }, .test_fixture);
}

fn testLocalRef(store: *LirStore, target: LocalId, source: LocalId, next: CFStmtId) ResourceError!CFStmtId {
    return try store.addCFStmt(.{ .assign_ref = .{
        .target = target,
        .op = .local(source),
        .next = next,
    } }, .test_fixture);
}

fn testZst(store: *LirStore, target: LocalId, next: CFStmtId) ResourceError!CFStmtId {
    return try store.addCFStmt(.{ .assign_struct = .{
        .target = target,
        .fields = try store.addLocalSpan(&.{}),
        .next = next,
    } }, .test_fixture);
}

fn testFreshJoinPointId(next_join_point: *u32) LIR.JoinPointId {
    const id: LIR.JoinPointId = @fromBackingInt(@intCast(next_join_point.*));
    next_join_point.* += 1;
    return id;
}

fn testPackedErased(
    store: *LirStore,
    target: LocalId,
    proc: LIR.LirProcSpecId,
    capture: ?LocalId,
    capture_layout: ?layout_mod.Idx,
    next: CFStmtId,
) ResourceError!CFStmtId {
    return try store.addCFStmt(.{ .assign_packed_erased_fn = .{
        .target = target,
        .data = try store.addStmtRow(LIR.PackedErasedFnData, .{
            .proc = proc,
            .capture = .of(capture),
            .capture_layout = .of(capture_layout),
            .on_drop = .none,
        }),
        .next = next,
    } }, .test_fixture);
}

test "box reuse rewrites the direct unbox call rebox return chain" {
    try testDirectBoxReuse(false);
    try testDirectBoxReuse(true);
}

fn testDirectBoxReuse(per_proc: bool) (Allocator.Error || error{ TestExpectedEqual, TestUnexpectedResult })!void {
    const allocator = std.testing.allocator;
    var store = LirStore.init(allocator);
    defer store.deinit();
    var layouts = try layout_mod.Store.init(allocator, @import("base").target.TargetUsize.native);
    defer layouts.deinit();

    const box_u64 = try layouts.insertBox(.u64);

    const callee_arg = try testLocal(&store, .u64);
    const callee = try store.addProcSpec(.{
        .name = store.freshSyntheticSymbol(),
        .identity = LIR.ProcIdentity.forTest(1),
        .args = try store.addLocalSpan(&.{callee_arg}),
        .frame_locals = try store.addLocalSpan(&.{callee_arg}),
        .ret_layout = .u64,
    }, .none);

    const boxed_arg = try testLocal(&store, box_u64);
    const old_payload = try testLocal(&store, .u64);
    const new_payload = try testLocal(&store, .u64);
    const result_box = try testLocal(&store, box_u64);

    const ret = try store.addCFStmt(.{ .ret = .{ .value = result_box } }, .test_fixture);
    const rebox = try testLowLevel(&store, result_box, .box_box, &.{new_payload}, ret);
    const call = try store.addCFStmt(.{ .assign_call = .{
        .target = new_payload,
        .proc = callee,
        .args = try store.addLocalSpan(&.{old_payload}),
        .next = rebox,
    } }, .test_fixture);
    const unbox = try testLowLevel(&store, old_payload, .box_unbox, &.{boxed_arg}, call);
    const caller = try store.addProcSpec(.{
        .name = store.freshSyntheticSymbol(),
        .identity = LIR.ProcIdentity.forTest(2),
        .args = try store.addLocalSpan(&.{boxed_arg}),
        .frame_locals = try store.addLocalSpan(&.{ boxed_arg, old_payload, new_payload, result_box }),
        .body = .some(unbox),
        .ret_layout = box_u64,
    }, .none);

    if (per_proc) {
        try prepareLayouts(&store, &layouts);
        const layout_count = layouts.layoutCount();
        var scratch = collections.SingleThreadArena.init(allocator);
        defer scratch.deinit();
        try runProc(&store, &layouts, caller, scratch.allocator());
        try std.testing.expectEqual(layout_count, layouts.layoutCount());
        try std.testing.expect(store.getProcSpecImmediate(callee).body == .none);
    } else {
        try run(&store, &layouts);
    }

    const prepare = store.getCFStmtImmediate(unbox).assign_low_level;
    try std.testing.expectEqual(LowLevelOp.box_prepare_update, prepare.op);
    try std.testing.expectEqual(result_box, prepare.target);
    try std.testing.expectEqual(boxed_arg, GuardedList.at(store.getLocalSpan(prepare.args), 0));

    const cast = store.getCFStmtImmediate(prepare.next).assign_low_level;
    try std.testing.expectEqual(LowLevelOp.ptr_cast, cast.op);
    const payload_ptr = cast.target;
    try std.testing.expectEqual(result_box, GuardedList.at(store.getLocalSpan(cast.args), 0));

    const load = store.getCFStmtImmediate(cast.next).assign_low_level;
    try std.testing.expectEqual(LowLevelOp.ptr_load, load.op);
    try std.testing.expectEqual(old_payload, load.target);
    try std.testing.expectEqual(payload_ptr, GuardedList.at(store.getLocalSpan(load.args), 0));
    try std.testing.expectEqual(call, load.next);

    const store_payload = store.getCFStmtImmediate(rebox).assign_low_level;
    try std.testing.expectEqual(LowLevelOp.ptr_store, store_payload.op);
    const store_args = store.getLocalSpan(store_payload.args);
    try std.testing.expectEqual(payload_ptr, GuardedList.at(store_args, 0));
    try std.testing.expectEqual(new_payload, GuardedList.at(store_args, 1));
    try std.testing.expectEqual(ret, store_payload.next);

    const frame_locals = store.getLocalSpan(store.getProcSpecImmediate(caller).frame_locals);
    try std.testing.expect(frame_locals.len >= 6);
}

test "box reuse rewrites an inlined straight-line payload producer" {
    const allocator = std.testing.allocator;
    var store = LirStore.init(allocator);
    defer store.deinit();
    var layouts = try layout_mod.Store.init(allocator, @import("base").target.TargetUsize.native);
    defer layouts.deinit();

    const box_u64 = try layouts.insertBox(.u64);

    const boxed_arg = try testLocal(&store, box_u64);
    const old_payload = try testLocal(&store, .u64);
    const one = try testLocal(&store, .u64);
    const new_payload = try testLocal(&store, .u64);
    const result_box = try testLocal(&store, box_u64);

    const ret = try store.addCFStmt(.{ .ret = .{ .value = result_box } }, .test_fixture);
    const rebox = try testLowLevel(&store, result_box, .box_box, &.{new_payload}, ret);
    const add = try testLowLevel(&store, new_payload, .num_int_add_wrap, &.{ old_payload, one }, rebox);
    const literal = try store.addCFStmt(.{ .assign_literal = .{
        .target = one,
        .value = .{ .i64_literal = .{ .value = 1, .layout_idx = .u64 } },
        .next = add,
    } }, .test_fixture);
    const unbox = try testLowLevel(&store, old_payload, .box_unbox, &.{boxed_arg}, literal);
    _ = try store.addProcSpec(.{
        .name = store.freshSyntheticSymbol(),
        .identity = LIR.ProcIdentity.forTest(3),
        .args = try store.addLocalSpan(&.{boxed_arg}),
        .frame_locals = try store.addLocalSpan(&.{ boxed_arg, old_payload, one, new_payload, result_box }),
        .body = .some(unbox),
        .ret_layout = box_u64,
    }, .none);

    try run(&store, &layouts);

    const prepare = store.getCFStmtImmediate(unbox).assign_low_level;
    try std.testing.expectEqual(LowLevelOp.box_prepare_update, prepare.op);
    const cast = store.getCFStmtImmediate(prepare.next).assign_low_level;
    try std.testing.expectEqual(LowLevelOp.ptr_cast, cast.op);
    const payload_ptr = cast.target;
    const load = store.getCFStmtImmediate(cast.next).assign_low_level;
    try std.testing.expectEqual(LowLevelOp.ptr_load, load.op);
    try std.testing.expectEqual(literal, load.next);

    const store_payload = store.getCFStmtImmediate(rebox).assign_low_level;
    try std.testing.expectEqual(LowLevelOp.ptr_store, store_payload.op);
    const store_args = store.getLocalSpan(store_payload.args);
    try std.testing.expectEqual(payload_ptr, GuardedList.at(store_args, 0));
    try std.testing.expectEqual(new_payload, GuardedList.at(store_args, 1));
}

test "box reuse rejects a straight-line region with another input-box consumer" {
    try testRejectedBoxReuse(false);
    try testRejectedBoxReuse(true);
}

fn testRejectedBoxReuse(per_proc: bool) (Allocator.Error || error{ TestExpectedEqual, TestUnexpectedResult })!void {
    const allocator = std.testing.allocator;
    var store = LirStore.init(allocator);
    defer store.deinit();
    var layouts = try layout_mod.Store.init(allocator, @import("base").target.TargetUsize.native);
    defer layouts.deinit();

    const box_u64 = try layouts.insertBox(.u64);

    const boxed_arg = try testLocal(&store, box_u64);
    const boxed_copy = try testLocal(&store, box_u64);
    const old_payload = try testLocal(&store, .u64);
    const one = try testLocal(&store, .u64);
    const new_payload = try testLocal(&store, .u64);
    const result_box = try testLocal(&store, box_u64);

    const ret = try store.addCFStmt(.{ .ret = .{ .value = result_box } }, .test_fixture);
    const rebox = try testLowLevel(&store, result_box, .box_box, &.{new_payload}, ret);
    const add = try testLowLevel(&store, new_payload, .num_int_add_wrap, &.{ old_payload, one }, rebox);
    const literal = try store.addCFStmt(.{ .assign_literal = .{
        .target = one,
        .value = .{ .i64_literal = .{ .value = 1, .layout_idx = .u64 } },
        .next = add,
    } }, .test_fixture);
    const extra_consumer = try testLocalRef(&store, boxed_copy, boxed_arg, literal);
    const unbox = try testLowLevel(&store, old_payload, .box_unbox, &.{boxed_arg}, extra_consumer);
    const proc_id = try store.addProcSpec(.{
        .name = store.freshSyntheticSymbol(),
        .identity = LIR.ProcIdentity.forTest(4),
        .args = try store.addLocalSpan(&.{boxed_arg}),
        .frame_locals = try store.addLocalSpan(&.{ boxed_arg, boxed_copy, old_payload, one, new_payload, result_box }),
        .body = .some(unbox),
        .ret_layout = box_u64,
    }, .none);

    if (per_proc) {
        try prepareLayouts(&store, &layouts);
        const layout_count = layouts.layoutCount();
        try runProc(&store, &layouts, proc_id, allocator);
        try std.testing.expectEqual(layout_count, layouts.layoutCount());
    } else {
        try run(&store, &layouts);
    }

    try std.testing.expectEqual(LowLevelOp.box_unbox, store.getCFStmtImmediate(unbox).assign_low_level.op);
    try std.testing.expectEqual(LowLevelOp.box_box, store.getCFStmtImmediate(rebox).assign_low_level.op);
}

test "box reuse rewrites joined update wrappers" {
    const allocator = std.testing.allocator;
    var store = LirStore.init(allocator);
    defer store.deinit();
    var layouts = try layout_mod.Store.init(allocator, @import("base").target.TargetUsize.native);
    defer layouts.deinit();

    const box_u64 = try layouts.insertBox(.u64);

    const callee_old = try testLocal(&store, .u64);
    const callee_delta = try testLocal(&store, .u64);
    const callee = try store.addProcSpec(.{
        .name = store.freshSyntheticSymbol(),
        .identity = LIR.ProcIdentity.forTest(5),
        .args = try store.addLocalSpan(&.{ callee_old, callee_delta }),
        .frame_locals = try store.addLocalSpan(&.{ callee_old, callee_delta }),
        .ret_layout = .u64,
    }, .none);

    const boxed_arg = try testLocal(&store, box_u64);
    const delta_arg = try testLocal(&store, .u64);
    const old_payload = try testLocal(&store, .u64);
    const old_payload_alias = try testLocal(&store, .u64);
    const call_payload_alias = try testLocal(&store, .u64);
    const delta_alias = try testLocal(&store, .u64);
    const join_payload = try testLocal(&store, .u64);
    const body_payload_alias = try testLocal(&store, .u64);
    const result_box = try testLocal(&store, box_u64);
    const prelude_zst = try testLocal(&store, .zst);
    const remainder_zst = try testLocal(&store, .zst);

    var next_join_point: u32 = 0;
    const join_id = testFreshJoinPointId(&next_join_point);

    const ret = try store.addCFStmt(.{ .ret = .{ .value = result_box } }, .test_fixture);
    const rebox = try testLowLevel(&store, result_box, .box_box, &.{body_payload_alias}, ret);
    const body_alias = try testLocalRef(&store, body_payload_alias, join_payload, rebox);

    const jump = try store.addCFStmt(.{ .jump = .{ .target = join_id } }, .test_fixture);
    const call = try store.addCFStmt(.{ .assign_call = .{
        .target = join_payload,
        .proc = callee,
        .args = try store.addLocalSpan(&.{ call_payload_alias, delta_alias }),
        .next = jump,
    } }, .test_fixture);
    const delta_ref = try testLocalRef(&store, delta_alias, delta_arg, call);
    const call_payload_ref = try testLocalRef(&store, call_payload_alias, old_payload_alias, delta_ref);
    const remainder_zst_stmt = try testZst(&store, remainder_zst, call_payload_ref);

    const join = try store.addCFStmt(.{ .join = .{
        .id = join_id,
        .params = try store.addLocalSpan(&.{join_payload}),
        .body = body_alias,
        .remainder = remainder_zst_stmt,
    } }, .test_fixture);
    const prelude_zst_stmt = try testZst(&store, prelude_zst, join);
    const old_payload_ref = try testLocalRef(&store, old_payload_alias, old_payload, prelude_zst_stmt);
    const unbox = try testLowLevel(&store, old_payload, .box_unbox, &.{boxed_arg}, old_payload_ref);
    const caller = try store.addProcSpec(.{
        .name = store.freshSyntheticSymbol(),
        .identity = LIR.ProcIdentity.forTest(6),
        .args = try store.addLocalSpan(&.{ boxed_arg, delta_arg }),
        .frame_locals = try store.addLocalSpan(&.{
            boxed_arg,
            delta_arg,
            old_payload,
            old_payload_alias,
            call_payload_alias,
            delta_alias,
            join_payload,
            body_payload_alias,
            result_box,
            prelude_zst,
            remainder_zst,
        }),
        .body = .some(unbox),
        .ret_layout = box_u64,
    }, .none);

    try run(&store, &layouts);

    const prepare = store.getCFStmtImmediate(unbox).assign_low_level;
    try std.testing.expectEqual(LowLevelOp.box_prepare_update, prepare.op);
    try std.testing.expectEqual(result_box, prepare.target);
    try std.testing.expectEqual(boxed_arg, GuardedList.at(store.getLocalSpan(prepare.args), 0));

    const cast = store.getCFStmtImmediate(prepare.next).assign_low_level;
    try std.testing.expectEqual(LowLevelOp.ptr_cast, cast.op);
    const payload_ptr = cast.target;
    try std.testing.expectEqual(result_box, GuardedList.at(store.getLocalSpan(cast.args), 0));

    const load = store.getCFStmtImmediate(cast.next).assign_low_level;
    try std.testing.expectEqual(LowLevelOp.ptr_load, load.op);
    try std.testing.expectEqual(old_payload, load.target);
    try std.testing.expectEqual(payload_ptr, GuardedList.at(store.getLocalSpan(load.args), 0));
    try std.testing.expectEqual(old_payload_ref, load.next);

    const store_payload = store.getCFStmtImmediate(rebox).assign_low_level;
    try std.testing.expectEqual(LowLevelOp.ptr_store, store_payload.op);
    const store_args = store.getLocalSpan(store_payload.args);
    try std.testing.expectEqual(payload_ptr, GuardedList.at(store_args, 0));
    try std.testing.expectEqual(body_payload_alias, GuardedList.at(store_args, 1));
    try std.testing.expectEqual(ret, store_payload.next);

    const frame_locals = store.getLocalSpan(store.getProcSpecImmediate(caller).frame_locals);
    try std.testing.expect(frame_locals.len >= 13);
}

test "box reuse rewrites platform-style join remainder update wrappers" {
    const allocator = std.testing.allocator;
    var store = LirStore.init(allocator);
    defer store.deinit();
    var layouts = try layout_mod.Store.init(allocator, @import("base").target.TargetUsize.native);
    defer layouts.deinit();

    const box_u64 = try layouts.insertBox(.u64);

    const callee_old = try testLocal(&store, .u64);
    const callee = try store.addProcSpec(.{
        .name = store.freshSyntheticSymbol(),
        .identity = LIR.ProcIdentity.forTest(7),
        .args = try store.addLocalSpan(&.{callee_old}),
        .frame_locals = try store.addLocalSpan(&.{callee_old}),
        .ret_layout = .u64,
    }, .none);

    const boxed_arg = try testLocal(&store, box_u64);
    const boxed_alias_a = try testLocal(&store, box_u64);
    const boxed_alias_b = try testLocal(&store, box_u64);
    const old_payload = try testLocal(&store, .u64);
    const join_payload = try testLocal(&store, .u64);
    const body_payload_alias = try testLocal(&store, .u64);
    const result_box = try testLocal(&store, box_u64);
    const proc_zst = try testLocal(&store, .zst);
    const remainder_zst = try testLocal(&store, .zst);

    var next_join_point: u32 = 0;
    const join_id = testFreshJoinPointId(&next_join_point);

    const ret = try store.addCFStmt(.{ .ret = .{ .value = result_box } }, .test_fixture);
    const rebox = try testLowLevel(&store, result_box, .box_box, &.{body_payload_alias}, ret);
    const body_alias = try testLocalRef(&store, body_payload_alias, join_payload, rebox);

    const jump = try store.addCFStmt(.{ .jump = .{ .target = join_id } }, .test_fixture);
    const call = try store.addCFStmt(.{ .assign_call = .{
        .target = join_payload,
        .proc = callee,
        .args = try store.addLocalSpan(&.{old_payload}),
        .next = jump,
    } }, .test_fixture);
    const unbox = try testLowLevel(&store, old_payload, .box_unbox, &.{boxed_alias_b}, call);
    const boxed_ref_b = try testLocalRef(&store, boxed_alias_b, boxed_alias_a, unbox);
    const boxed_ref_a = try testLocalRef(&store, boxed_alias_a, boxed_arg, boxed_ref_b);
    const remainder_zst_stmt = try testZst(&store, remainder_zst, boxed_ref_a);

    const join = try store.addCFStmt(.{ .join = .{
        .id = join_id,
        .params = try store.addLocalSpan(&.{join_payload}),
        .body = body_alias,
        .remainder = remainder_zst_stmt,
    } }, .test_fixture);
    const proc_zst_stmt = try testZst(&store, proc_zst, join);
    const caller = try store.addProcSpec(.{
        .name = store.freshSyntheticSymbol(),
        .identity = LIR.ProcIdentity.forTest(8),
        .args = try store.addLocalSpan(&.{boxed_arg}),
        .frame_locals = try store.addLocalSpan(&.{
            boxed_arg,
            boxed_alias_a,
            boxed_alias_b,
            old_payload,
            join_payload,
            body_payload_alias,
            result_box,
            proc_zst,
            remainder_zst,
        }),
        .body = .some(proc_zst_stmt),
        .ret_layout = box_u64,
    }, .none);

    try run(&store, &layouts);

    const prepare = store.getCFStmtImmediate(unbox).assign_low_level;
    try std.testing.expectEqual(LowLevelOp.box_prepare_update, prepare.op);
    try std.testing.expectEqual(result_box, prepare.target);
    try std.testing.expectEqual(boxed_alias_b, GuardedList.at(store.getLocalSpan(prepare.args), 0));

    const cast = store.getCFStmtImmediate(prepare.next).assign_low_level;
    try std.testing.expectEqual(LowLevelOp.ptr_cast, cast.op);
    const payload_ptr = cast.target;
    try std.testing.expectEqual(result_box, GuardedList.at(store.getLocalSpan(cast.args), 0));

    const load = store.getCFStmtImmediate(cast.next).assign_low_level;
    try std.testing.expectEqual(LowLevelOp.ptr_load, load.op);
    try std.testing.expectEqual(old_payload, load.target);
    try std.testing.expectEqual(payload_ptr, GuardedList.at(store.getLocalSpan(load.args), 0));
    try std.testing.expectEqual(call, load.next);

    const rewritten_join = store.getCFStmtImmediate(join).join;
    const rewritten_params = store.getLocalSpan(rewritten_join.params);
    try std.testing.expectEqual(@as(usize, 3), rewritten_params.len);
    try std.testing.expectEqual(join_payload, GuardedList.at(rewritten_params, 0));
    try std.testing.expectEqual(result_box, GuardedList.at(rewritten_params, 1));
    try std.testing.expectEqual(payload_ptr, GuardedList.at(rewritten_params, 2));

    const store_payload = store.getCFStmtImmediate(rebox).assign_low_level;
    try std.testing.expectEqual(LowLevelOp.ptr_store, store_payload.op);
    const store_args = store.getLocalSpan(store_payload.args);
    try std.testing.expectEqual(payload_ptr, GuardedList.at(store_args, 0));
    try std.testing.expectEqual(body_payload_alias, GuardedList.at(store_args, 1));
    try std.testing.expectEqual(ret, store_payload.next);

    const frame_locals = store.getLocalSpan(store.getProcSpecImmediate(caller).frame_locals);
    try std.testing.expect(frame_locals.len >= 11);
}

test "erased callable reuse rewrites adjacent same-shape repack" {
    const allocator = std.testing.allocator;
    var store = LirStore.init(allocator);
    defer store.deinit();
    var layouts = try layout_mod.Store.init(allocator, @import("base").target.TargetUsize.native);
    defer layouts.deinit();

    const erased_callable = try layouts.insertErasedCallable();
    const old_capture = try testLocal(&store, .u64);
    const new_capture = try testLocal(&store, .u64);
    const old_callable = try testLocal(&store, erased_callable);
    const new_callable = try testLocal(&store, erased_callable);
    const callee_arg = try testLocal(&store, .u64);

    const old_proc = try store.addProcSpec(.{
        .name = store.freshSyntheticSymbol(),
        .identity = LIR.ProcIdentity.forTest(9),
        .args = try store.addLocalSpan(&.{callee_arg}),
        .frame_locals = try store.addLocalSpan(&.{callee_arg}),
        .ret_layout = .u64,
    }, .none);
    const new_proc = try store.addProcSpec(.{
        .name = store.freshSyntheticSymbol(),
        .identity = LIR.ProcIdentity.forTest(10),
        .args = try store.addLocalSpan(&.{callee_arg}),
        .frame_locals = try store.addLocalSpan(&.{callee_arg}),
        .ret_layout = .u64,
    }, .none);

    const ret = try store.addCFStmt(.{ .ret = .{ .value = new_callable } }, .test_fixture);
    const new_pack = try store.addCFStmt(.{ .assign_packed_erased_fn = .{
        .target = new_callable,
        .data = try store.addStmtRow(LIR.PackedErasedFnData, .{
            .proc = new_proc,
            .capture = .some(new_capture),
            .capture_layout = .some(.u64),
            .on_drop = .none,
        }),
        .next = ret,
    } }, .test_fixture);
    const old_pack = try store.addCFStmt(.{ .assign_packed_erased_fn = .{
        .target = old_callable,
        .data = try store.addStmtRow(LIR.PackedErasedFnData, .{
            .proc = old_proc,
            .capture = .some(old_capture),
            .capture_layout = .some(.u64),
            .on_drop = .none,
        }),
        .next = new_pack,
    } }, .test_fixture);
    const caller = try store.addProcSpec(.{
        .name = store.freshSyntheticSymbol(),
        .identity = LIR.ProcIdentity.forTest(11),
        .args = try store.addLocalSpan(&.{}),
        .frame_locals = try store.addLocalSpan(&.{ old_capture, new_capture, old_callable, new_callable }),
        .body = .some(old_pack),
        .ret_layout = erased_callable,
    }, .none);

    try run(&store, &layouts);

    const rewritten = store.stmtRow(store.getCFStmtImmediate(new_pack).assign_packed_erased_fn.data);
    try std.testing.expectEqual(old_callable, rewritten.reuse.get().?);
    try std.testing.expect(!rewritten.reuse_unique);

    const frame_locals = store.getLocalSpan(store.getProcSpecImmediate(caller).frame_locals);
    try std.testing.expectEqual(@as(usize, 4), frame_locals.len);
}

test "erased callable reuse forwards through aliases between the packs" {
    const allocator = std.testing.allocator;
    var store = LirStore.init(allocator);
    defer store.deinit();
    var layouts = try layout_mod.Store.init(allocator, @import("base").target.TargetUsize.native);
    defer layouts.deinit();

    const erased_callable = try layouts.insertErasedCallable();
    const old_capture = try testLocal(&store, .u64);
    const new_capture = try testLocal(&store, .u64);
    const capture_alias_a = try testLocal(&store, .u64);
    const capture_alias_b = try testLocal(&store, .u64);
    const capture_alias_c = try testLocal(&store, .u64);
    const old_callable = try testLocal(&store, erased_callable);
    const new_callable = try testLocal(&store, erased_callable);
    const callee_arg = try testLocal(&store, .u64);

    const old_proc = try store.addProcSpec(.{
        .name = store.freshSyntheticSymbol(),
        .identity = LIR.ProcIdentity.forTest(12),
        .args = try store.addLocalSpan(&.{callee_arg}),
        .frame_locals = try store.addLocalSpan(&.{callee_arg}),
        .ret_layout = .u64,
    }, .none);
    const new_proc = try store.addProcSpec(.{
        .name = store.freshSyntheticSymbol(),
        .identity = LIR.ProcIdentity.forTest(13),
        .args = try store.addLocalSpan(&.{callee_arg}),
        .frame_locals = try store.addLocalSpan(&.{callee_arg}),
        .ret_layout = .u64,
    }, .none);

    const ret = try store.addCFStmt(.{ .ret = .{ .value = new_callable } }, .test_fixture);
    const new_pack = try testPackedErased(&store, new_callable, new_proc, capture_alias_c, .u64, ret);
    // Three `assign_ref .local` aliases (of the second pack's capture, not of
    // the discarded first pack) sit between the two packs.
    const alias_c = try testLocalRef(&store, capture_alias_c, capture_alias_b, new_pack);
    const alias_b = try testLocalRef(&store, capture_alias_b, capture_alias_a, alias_c);
    const alias_a = try testLocalRef(&store, capture_alias_a, new_capture, alias_b);
    const old_pack = try testPackedErased(&store, old_callable, old_proc, old_capture, .u64, alias_a);
    _ = try store.addProcSpec(.{
        .name = store.freshSyntheticSymbol(),
        .identity = LIR.ProcIdentity.forTest(14),
        .args = try store.addLocalSpan(&.{}),
        .frame_locals = try store.addLocalSpan(&.{
            old_capture,
            new_capture,
            capture_alias_a,
            capture_alias_b,
            capture_alias_c,
            old_callable,
            new_callable,
        }),
        .body = .some(old_pack),
        .ret_layout = erased_callable,
    }, .none);

    try run(&store, &layouts);

    const rewritten = store.stmtRow(store.getCFStmtImmediate(new_pack).assign_packed_erased_fn.data);
    try std.testing.expectEqual(old_callable, rewritten.reuse.get().?);
    try std.testing.expect(!rewritten.reuse_unique);
}

test "erased callable reuse declines when an alias of the old pack is read elsewhere" {
    const allocator = std.testing.allocator;
    var store = LirStore.init(allocator);
    defer store.deinit();
    var layouts = try layout_mod.Store.init(allocator, @import("base").target.TargetUsize.native);
    defer layouts.deinit();

    const erased_callable = try layouts.insertErasedCallable();
    const old_capture = try testLocal(&store, .u64);
    const new_capture = try testLocal(&store, .u64);
    const old_callable = try testLocal(&store, erased_callable);
    const old_callable_alias = try testLocal(&store, erased_callable);
    const old_callable_alias2 = try testLocal(&store, erased_callable);
    const new_callable = try testLocal(&store, erased_callable);
    const callee_arg = try testLocal(&store, .u64);

    const old_proc = try store.addProcSpec(.{
        .name = store.freshSyntheticSymbol(),
        .identity = LIR.ProcIdentity.forTest(15),
        .args = try store.addLocalSpan(&.{callee_arg}),
        .frame_locals = try store.addLocalSpan(&.{callee_arg}),
        .ret_layout = .u64,
    }, .none);
    const new_proc = try store.addProcSpec(.{
        .name = store.freshSyntheticSymbol(),
        .identity = LIR.ProcIdentity.forTest(16),
        .args = try store.addLocalSpan(&.{callee_arg}),
        .frame_locals = try store.addLocalSpan(&.{callee_arg}),
        .ret_layout = .u64,
    }, .none);

    const ret = try store.addCFStmt(.{ .ret = .{ .value = new_callable } }, .test_fixture);
    const new_pack = try testPackedErased(&store, new_callable, new_proc, new_capture, .u64, ret);
    // The discarded first pack is aliased, and that alias is itself read again,
    // so the first pack's allocation still has a live consumer and reuse is
    // unsound.
    const alias2 = try testLocalRef(&store, old_callable_alias2, old_callable_alias, new_pack);
    const alias1 = try testLocalRef(&store, old_callable_alias, old_callable, alias2);
    const old_pack = try testPackedErased(&store, old_callable, old_proc, old_capture, .u64, alias1);
    _ = try store.addProcSpec(.{
        .name = store.freshSyntheticSymbol(),
        .identity = LIR.ProcIdentity.forTest(17),
        .args = try store.addLocalSpan(&.{}),
        .frame_locals = try store.addLocalSpan(&.{
            old_capture,
            new_capture,
            old_callable,
            old_callable_alias,
            old_callable_alias2,
            new_callable,
        }),
        .body = .some(old_pack),
        .ret_layout = erased_callable,
    }, .none);

    try run(&store, &layouts);

    const unchanged = store.stmtRow(store.getCFStmtImmediate(new_pack).assign_packed_erased_fn.data);
    try std.testing.expect(unchanged.reuse == .none);
}

test "erased callable reuse forwards through the aliased return path" {
    const allocator = std.testing.allocator;
    var store = LirStore.init(allocator);
    defer store.deinit();
    var layouts = try layout_mod.Store.init(allocator, @import("base").target.TargetUsize.native);
    defer layouts.deinit();

    const erased_callable = try layouts.insertErasedCallable();
    const old_capture = try testLocal(&store, .u64);
    const new_capture = try testLocal(&store, .u64);
    const old_callable = try testLocal(&store, erased_callable);
    const new_callable = try testLocal(&store, erased_callable);
    const return_alias_a = try testLocal(&store, erased_callable);
    const return_alias_b = try testLocal(&store, erased_callable);
    const callee_arg = try testLocal(&store, .u64);

    const old_proc = try store.addProcSpec(.{
        .name = store.freshSyntheticSymbol(),
        .identity = LIR.ProcIdentity.forTest(18),
        .args = try store.addLocalSpan(&.{callee_arg}),
        .frame_locals = try store.addLocalSpan(&.{callee_arg}),
        .ret_layout = .u64,
    }, .none);
    const new_proc = try store.addProcSpec(.{
        .name = store.freshSyntheticSymbol(),
        .identity = LIR.ProcIdentity.forTest(19),
        .args = try store.addLocalSpan(&.{callee_arg}),
        .frame_locals = try store.addLocalSpan(&.{callee_arg}),
        .ret_layout = .u64,
    }, .none);

    const ret = try store.addCFStmt(.{ .ret = .{ .value = return_alias_b } }, .test_fixture);
    const alias_b = try testLocalRef(&store, return_alias_b, return_alias_a, ret);
    const alias_a = try testLocalRef(&store, return_alias_a, new_callable, alias_b);
    const new_pack = try testPackedErased(&store, new_callable, new_proc, new_capture, .u64, alias_a);
    const old_pack = try testPackedErased(&store, old_callable, old_proc, old_capture, .u64, new_pack);
    _ = try store.addProcSpec(.{
        .name = store.freshSyntheticSymbol(),
        .identity = LIR.ProcIdentity.forTest(20),
        .args = try store.addLocalSpan(&.{}),
        .frame_locals = try store.addLocalSpan(&.{
            old_capture,
            new_capture,
            old_callable,
            new_callable,
            return_alias_a,
            return_alias_b,
        }),
        .body = .some(old_pack),
        .ret_layout = erased_callable,
    }, .none);

    try run(&store, &layouts);

    const rewritten = store.stmtRow(store.getCFStmtImmediate(new_pack).assign_packed_erased_fn.data);
    try std.testing.expectEqual(old_callable, rewritten.reuse.get().?);
    try std.testing.expect(!rewritten.reuse_unique);
}

test "box identity fold rewrites box_box of box_unbox to ref.local and elides single-use unbox" {
    const allocator = std.testing.allocator;
    var store = LirStore.init(allocator);
    defer store.deinit();
    var layouts = try layout_mod.Store.init(allocator, @import("base").target.TargetUsize.native);
    defer layouts.deinit();

    const box_str = try layouts.insertBox(.str);
    const boxed_in = try testLocal(&store, box_str);
    const payload = try testLocal(&store, .str);
    const boxed_out = try testLocal(&store, box_str);

    const ret = try store.addCFStmt(.{ .ret = .{ .value = boxed_out } }, .test_fixture);
    const rebox = try testLowLevel(&store, boxed_out, .box_box, &.{payload}, ret);
    const unbox = try testLowLevel(&store, payload, .box_unbox, &.{boxed_in}, rebox);
    _ = try store.addProcSpec(.{
        .name = store.freshSyntheticSymbol(),
        .identity = LIR.ProcIdentity.forTest(21),
        .args = try store.addLocalSpan(&.{boxed_in}),
        .frame_locals = try store.addLocalSpan(&.{ boxed_in, payload, boxed_out }),
        .body = .some(unbox),
        .ret_layout = box_str,
    }, .none);

    try run(&store, &layouts);

    // `rebox` becomes `boxed_out = ref.local boxed_in`, and single-use `unbox` becomes ZST struct.
    const folded = store.getCFStmtImmediate(rebox);
    try std.testing.expect(folded.* == .assign_ref);
    try std.testing.expectEqual(boxed_out, folded.assign_ref.target);
    try std.testing.expectEqual(LIR.RefOp.Kind.local, folded.assign_ref.op.kind);
    try std.testing.expectEqual(boxed_in, folded.assign_ref.op.source);

    const elided = store.getCFStmtImmediate(unbox);
    try std.testing.expect(elided.* == .assign_struct);
    try std.testing.expectEqual(layout_mod.Idx.zst, store.getLocal(elided.assign_struct.target).layout_idx);
}

test "TRMC hole reuse rewrites box_unbox plus box_alloc_zeroed into box_prepare_update" {
    const allocator = std.testing.allocator;
    var store = LirStore.init(allocator);
    defer store.deinit();
    var layouts = try layout_mod.Store.init(allocator, @import("base").target.TargetUsize.native);
    defer layouts.deinit();

    const box_u64 = try layouts.insertBox(.u64);
    const ptr_u64 = try layouts.insertPtr(.u64);

    const arg_box = try testLocal(&store, box_u64);
    const hole_param = try testLocal(&store, ptr_u64);
    const root_slot = try testLocal(&store, ptr_u64);
    const cur_val = try testLocal(&store, .u64);
    const cond = try testLocal(&store, .bool);
    const unboxed = try testLocal(&store, .u64);
    const hole_box = try testLocal(&store, box_u64);
    const hole_ptr = try testLocal(&store, ptr_u64);
    const loaded_root = try testLocal(&store, .u64);
    const store_unit0 = try testLocal(&store, .zst);
    const store_unit1 = try testLocal(&store, .zst);

    var next_jp: u32 = 1;
    const loop_jp = testFreshJoinPointId(&next_jp);

    // Base case: ptr_store(hole_param, cur_val); loaded_root = ptr_load(root_slot); ret loaded_root
    const ret_stmt = try store.addCFStmt(.{ .ret = .{ .value = loaded_root } }, .test_fixture);
    const load_root = try testLowLevel(&store, loaded_root, .ptr_load, &.{root_slot}, ret_stmt);
    const base_store = try testLowLevel(&store, store_unit0, .ptr_store, &.{ hole_param, cur_val }, load_root);

    // Recursive case: unboxed = box_unbox(arg_box); hole_box = box_alloc_zeroed();
    // hole_ptr = ptr_cast(hole_box); ptr_store(hole_param, unboxed);
    // set hole_param := hole_ptr; jump loop_jp
    const jmp_loop = try store.addCFStmt(.{ .jump = .{ .target = loop_jp } }, .test_fixture);
    const set_hole = try store.addCFStmt(.{ .set_local = .{
        .target = hole_param,
        .value = hole_ptr,
        .mode = .initialize_join_param,
        .next = jmp_loop,
    } }, .test_fixture);
    const rec_store = try testLowLevel(&store, store_unit1, .ptr_store, &.{ hole_param, unboxed }, set_hole);
    const cast_hole = try testLowLevel(&store, hole_ptr, .ptr_cast, &.{hole_box}, rec_store);
    const alloc_hole = try testLowLevel(&store, hole_box, .box_alloc_zeroed, &.{}, cast_hole);
    const unbox_child = try testLowLevel(&store, unboxed, .box_unbox, &.{arg_box}, alloc_hole);

    const sw = try store.addCFStmt(.{ .switch_stmt = .{
        .cond = cond,
        .branches = try store.addCFSwitchBranches(&.{.{ .value = 0, .body = base_store }}),
        .default_branch = unbox_child,
        .default_is_cold = false,
        .continuation = null,
    } }, .test_fixture);

    const init_jmp = try store.addCFStmt(.{ .jump = .{ .target = loop_jp } }, .test_fixture);
    const init_hole = try store.addCFStmt(.{ .set_local = .{
        .target = hole_param,
        .value = root_slot,
        .mode = .initialize_join_param,
        .next = init_jmp,
    } }, .test_fixture);
    const alloca_root = try testLowLevel(&store, root_slot, .ptr_alloca, &.{}, init_hole);
    const loop_join = try store.addCFStmt(.{ .join = .{
        .id = loop_jp,
        .params = try store.addLocalSpan(&.{hole_param}),
        .body = sw,
        .remainder = alloca_root,
    } }, .test_fixture);

    _ = try store.addProcSpec(.{
        .name = store.freshSyntheticSymbol(),
        .identity = LIR.ProcIdentity.forTest(22),
        .args = try store.addLocalSpan(&.{ arg_box, cur_val, cond }),
        .frame_locals = try store.addLocalSpan(&.{
            arg_box,
            hole_param,
            root_slot,
            cur_val,
            cond,
            unboxed,
            hole_box,
            hole_ptr,
            loaded_root,
            store_unit0,
            store_unit1,
        }),
        .body = .some(loop_join),
        .ret_layout = .u64,
        .tail_transform = .trmc,
    }, .none);

    try run(&store, &layouts);

    const prepare = store.getCFStmtImmediate(unbox_child).assign_low_level;
    try std.testing.expectEqual(LowLevelOp.box_prepare_update, prepare.op);
    try std.testing.expectEqual(hole_box, prepare.target);
    try std.testing.expectEqual(arg_box, GuardedList.at(store.getLocalSpan(prepare.args), 0));

    const new_cast = store.getCFStmtImmediate(prepare.next).assign_low_level;
    try std.testing.expectEqual(LowLevelOp.ptr_cast, new_cast.op);
    try std.testing.expectEqual(hole_ptr, new_cast.target);

    const new_load = store.getCFStmtImmediate(new_cast.next).assign_low_level;
    try std.testing.expectEqual(LowLevelOp.ptr_load, new_load.op);
    try std.testing.expectEqual(unboxed, new_load.target);

    try std.testing.expect(store.getCFStmtImmediate(alloc_hole).* == .assign_struct);
    try std.testing.expect(store.getCFStmtImmediate(cast_hole).* == .assign_struct);
}

test "dead-box overwrite reuse rewrites box_box across a single-jump join" {
    const allocator = std.testing.allocator;
    var store = LirStore.init(allocator);
    defer store.deinit();
    var layouts = try layout_mod.Store.init(allocator, @import("base").target.TargetUsize.native);
    defer layouts.deinit();

    const box_u64 = try layouts.insertBox(.u64);
    const boxed_in = try testLocal(&store, box_u64);
    const cond = try testLocal(&store, .bool);
    const old_val = try testLocal(&store, .u64);
    const join_val = try testLocal(&store, .u64);
    const new_val = try testLocal(&store, .u64);
    const out_box = try testLocal(&store, box_u64);
    const err_box = try testLocal(&store, box_u64);

    var next_jp: u32 = 1;
    const jp = testFreshJoinPointId(&next_jp);

    // join body: new_val = 42; out_box = box_box(new_val); ret out_box
    const ret_ok = try store.addCFStmt(.{ .ret = .{ .value = out_box } }, .test_fixture);
    const make_box = try testLowLevel(&store, out_box, .box_box, &.{new_val}, ret_ok);
    const lit42 = try store.addCFStmt(.{ .assign_literal = .{
        .target = new_val,
        .value = .{ .i64_literal = .{ .value = 42, .layout_idx = .u64 } },
        .next = make_box,
    } }, .test_fixture);

    // remainder: old_val = box_unbox(boxed_in); switch cond:
    //   case 1: set join_val := old_val; jump jp
    //   default: ret err_box
    const jmp_jp = try store.addCFStmt(.{ .jump = .{ .target = jp } }, .test_fixture);
    const set_jv = try store.addCFStmt(.{ .set_local = .{
        .target = join_val,
        .value = old_val,
        .mode = .initialize_join_param,
        .next = jmp_jp,
    } }, .test_fixture);
    const ret_err = try store.addCFStmt(.{ .ret = .{ .value = err_box } }, .test_fixture);
    const sw = try store.addCFStmt(.{ .switch_stmt = .{
        .cond = cond,
        .branches = try store.addCFSwitchBranches(&.{.{ .value = 1, .body = set_jv }}),
        .default_branch = ret_err,
        .default_is_cold = false,
        .continuation = null,
    } }, .test_fixture);
    const unbox = try testLowLevel(&store, old_val, .box_unbox, &.{boxed_in}, sw);
    const join_stmt = try store.addCFStmt(.{ .join = .{
        .id = jp,
        .params = try store.addLocalSpan(&.{join_val}),
        .body = lit42,
        .remainder = unbox,
    } }, .test_fixture);

    _ = try store.addProcSpec(.{
        .name = store.freshSyntheticSymbol(),
        .identity = LIR.ProcIdentity.forTest(23),
        .args = try store.addLocalSpan(&.{ boxed_in, cond, err_box }),
        .frame_locals = try store.addLocalSpan(&.{ boxed_in, cond, old_val, join_val, new_val, out_box, err_box }),
        .body = .some(join_stmt),
        .ret_layout = box_u64,
    }, .none);

    try run(&store, &layouts);

    // Join gained a second param carrying the dead box, and `make_box` became `box_prepare_overwrite`.
    const updated_params = store.getLocalSpan(store.getCFStmtImmediate(join_stmt).join.params);
    try std.testing.expectEqual(@as(usize, 2), updated_params.len);
    const threaded_box = GuardedList.at(updated_params, 1);

    const overwrite = store.getCFStmtImmediate(make_box).assign_low_level;
    try std.testing.expectEqual(LowLevelOp.box_prepare_overwrite, overwrite.op);
    try std.testing.expectEqual(out_box, overwrite.target);
    try std.testing.expectEqual(threaded_box, GuardedList.at(store.getLocalSpan(overwrite.args), 0));

    const cast = store.getCFStmtImmediate(overwrite.next).assign_low_level;
    try std.testing.expectEqual(LowLevelOp.ptr_cast, cast.op);
    const store_stmt = store.getCFStmtImmediate(cast.next).assign_low_level;
    try std.testing.expectEqual(LowLevelOp.ptr_store, store_stmt.op);
    try std.testing.expectEqual(ret_ok, store_stmt.next);
}

test "dead-box overwrite reuse rejects crossing a uniqueness-checked op on refcounted payload" {
    const allocator = std.testing.allocator;
    var store = LirStore.init(allocator);
    defer store.deinit();
    var layouts = try layout_mod.Store.init(allocator, @import("base").target.TargetUsize.native);
    defer layouts.deinit();

    const list_u64 = try layouts.insertLayout(layout_mod.Layout.list(.u64));
    const box_list = try layouts.insertBox(list_u64);
    const boxed_in = try testLocal(&store, box_list);
    const idx = try testLocal(&store, .u64);
    const val = try testLocal(&store, .u64);
    const old_list = try testLocal(&store, list_u64);
    const new_list = try testLocal(&store, list_u64);
    const out_box = try testLocal(&store, box_list);

    const ret = try store.addCFStmt(.{ .ret = .{ .value = out_box } }, .test_fixture);
    const rebox = try testLowLevel(&store, out_box, .box_box, &.{new_list}, ret);
    const list_set = try testLowLevel(&store, new_list, .list_set, &.{ old_list, idx, val }, rebox);
    const unbox = try testLowLevel(&store, old_list, .box_unbox, &.{boxed_in}, list_set);
    _ = try store.addProcSpec(.{
        .name = store.freshSyntheticSymbol(),
        .identity = LIR.ProcIdentity.forTest(24),
        .args = try store.addLocalSpan(&.{ boxed_in, idx, val }),
        .frame_locals = try store.addLocalSpan(&.{ boxed_in, idx, val, old_list, new_list, out_box }),
        .body = .some(unbox),
        .ret_layout = box_list,
    }, .none);

    try run(&store, &layouts);

    // Must NOT rewrite `rebox` to `box_prepare_overwrite`, because keeping `boxed_in`
    // live across `list_set` would pin `old_list`'s refcount to 2 and force a COW copy.
    try std.testing.expectEqual(LowLevelOp.box_box, store.getCFStmtImmediate(rebox).assign_low_level.op);
}
