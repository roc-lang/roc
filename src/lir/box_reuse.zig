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

/// Prepare pointer layouts serially; every accepted wrapper returns its box.
pub fn prepareLayouts(store: *const LirStore, layouts: *layout_mod.Store) ResourceError!void {
    for (0..store.procSpecCount()) |index| {
        const proc_id: LIR.LirProcSpecId = @fromBackingInt(@intCast(index));
        const proc = store.getProcSpecImmediate(proc_id);
        if (proc.body == .none or proc.hosted.get() != null or proc.abi != .roc) continue;
        const ret = layouts.getLayout(proc.ret_layout);
        if (ret.tag == .box and !payloadNeedsOwnedUnbox(layouts, ret.getIdx())) {
            _ = try layouts.insertPtr(ret.getIdx());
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

    var current = body;
    while (true) {
        _ = try transform.rewriteAt(current);
        const next = transform.nextOf(current) orelse break;
        current = next;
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
    const result_box = try testLocal(&store, box_u64);

    const ret = try store.addCFStmt(.{ .ret = .{ .value = result_box } }, .test_fixture);
    const rebox = try testLowLevel(&store, result_box, .box_box, &.{old_payload}, ret);
    const extra_consumer = try testLocalRef(&store, boxed_copy, boxed_arg, rebox);
    const unbox = try testLowLevel(&store, old_payload, .box_unbox, &.{boxed_arg}, extra_consumer);
    const proc_id = try store.addProcSpec(.{
        .name = store.freshSyntheticSymbol(),
        .identity = LIR.ProcIdentity.forTest(4),
        .args = try store.addLocalSpan(&.{boxed_arg}),
        .frame_locals = try store.addLocalSpan(&.{ boxed_arg, boxed_copy, old_payload, result_box }),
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

// repro for https://github.com/roc-lang/roc/issues/13516
// The joined wrapper's call also reads the input box, so replacing the unbox
// with `box_prepare_update` would consume the box before the call reads it.
// The rewrite must decline, leaving the unbox and rebox in place.
test "box reuse rejects a joined update wrapper whose call also reads the input box" {
    const allocator = std.testing.allocator;
    var store = LirStore.init(allocator);
    defer store.deinit();
    var layouts = try layout_mod.Store.init(allocator, @import("base").target.TargetUsize.native);
    defer layouts.deinit();

    const box_u64 = try layouts.insertBox(.u64);

    const callee_old = try testLocal(&store, .u64);
    const callee_box = try testLocal(&store, box_u64);
    const callee = try store.addProcSpec(.{
        .name = store.freshSyntheticSymbol(),
        .identity = LIR.ProcIdentity.forTest(30),
        .args = try store.addLocalSpan(&.{ callee_old, callee_box }),
        .frame_locals = try store.addLocalSpan(&.{ callee_old, callee_box }),
        .ret_layout = .u64,
    }, .none);

    const boxed_arg = try testLocal(&store, box_u64);
    const old_payload = try testLocal(&store, .u64);
    const join_payload = try testLocal(&store, .u64);
    const result_box = try testLocal(&store, box_u64);

    var next_join_point: u32 = 0;
    const join_id = testFreshJoinPointId(&next_join_point);

    const ret = try store.addCFStmt(.{ .ret = .{ .value = result_box } }, .test_fixture);
    const rebox = try testLowLevel(&store, result_box, .box_box, &.{join_payload}, ret);

    const jump = try store.addCFStmt(.{ .jump = .{ .target = join_id } }, .test_fixture);
    const call = try store.addCFStmt(.{ .assign_call = .{
        .target = join_payload,
        .proc = callee,
        .args = try store.addLocalSpan(&.{ old_payload, boxed_arg }),
        .next = jump,
    } }, .test_fixture);

    const join = try store.addCFStmt(.{ .join = .{
        .id = join_id,
        .params = try store.addLocalSpan(&.{join_payload}),
        .body = rebox,
        .remainder = call,
    } }, .test_fixture);
    const unbox = try testLowLevel(&store, old_payload, .box_unbox, &.{boxed_arg}, join);
    _ = try store.addProcSpec(.{
        .name = store.freshSyntheticSymbol(),
        .identity = LIR.ProcIdentity.forTest(31),
        .args = try store.addLocalSpan(&.{boxed_arg}),
        .frame_locals = try store.addLocalSpan(&.{ boxed_arg, old_payload, join_payload, result_box }),
        .body = .some(unbox),
        .ret_layout = box_u64,
    }, .none);

    try run(&store, &layouts);

    try std.testing.expectEqual(LowLevelOp.box_unbox, store.getCFStmtImmediate(unbox).assign_low_level.op);
    try std.testing.expectEqual(LowLevelOp.box_box, store.getCFStmtImmediate(rebox).assign_low_level.op);
}

// repro for https://github.com/roc-lang/roc/issues/13516
// The platform-style join remainder's call also reads the input box, so
// replacing the unbox with `box_prepare_update` would consume the box before
// the call reads it. The rewrite must decline, leaving the unbox, rebox, and
// join parameters unchanged.
test "box reuse rejects a platform-style join remainder whose call also reads the input box" {
    const allocator = std.testing.allocator;
    var store = LirStore.init(allocator);
    defer store.deinit();
    var layouts = try layout_mod.Store.init(allocator, @import("base").target.TargetUsize.native);
    defer layouts.deinit();

    const box_u64 = try layouts.insertBox(.u64);

    const callee_old = try testLocal(&store, .u64);
    const callee_box = try testLocal(&store, box_u64);
    const callee = try store.addProcSpec(.{
        .name = store.freshSyntheticSymbol(),
        .identity = LIR.ProcIdentity.forTest(32),
        .args = try store.addLocalSpan(&.{ callee_old, callee_box }),
        .frame_locals = try store.addLocalSpan(&.{ callee_old, callee_box }),
        .ret_layout = .u64,
    }, .none);

    const boxed_arg = try testLocal(&store, box_u64);
    const old_payload = try testLocal(&store, .u64);
    const join_payload = try testLocal(&store, .u64);
    const result_box = try testLocal(&store, box_u64);

    var next_join_point: u32 = 0;
    const join_id = testFreshJoinPointId(&next_join_point);

    const ret = try store.addCFStmt(.{ .ret = .{ .value = result_box } }, .test_fixture);
    const rebox = try testLowLevel(&store, result_box, .box_box, &.{join_payload}, ret);

    const jump = try store.addCFStmt(.{ .jump = .{ .target = join_id } }, .test_fixture);
    const call = try store.addCFStmt(.{ .assign_call = .{
        .target = join_payload,
        .proc = callee,
        .args = try store.addLocalSpan(&.{ old_payload, boxed_arg }),
        .next = jump,
    } }, .test_fixture);
    const unbox = try testLowLevel(&store, old_payload, .box_unbox, &.{boxed_arg}, call);

    const join = try store.addCFStmt(.{ .join = .{
        .id = join_id,
        .params = try store.addLocalSpan(&.{join_payload}),
        .body = rebox,
        .remainder = unbox,
    } }, .test_fixture);
    _ = try store.addProcSpec(.{
        .name = store.freshSyntheticSymbol(),
        .identity = LIR.ProcIdentity.forTest(33),
        .args = try store.addLocalSpan(&.{boxed_arg}),
        .frame_locals = try store.addLocalSpan(&.{ boxed_arg, old_payload, join_payload, result_box }),
        .body = .some(join),
        .ret_layout = box_u64,
    }, .none);

    try run(&store, &layouts);

    try std.testing.expectEqual(LowLevelOp.box_unbox, store.getCFStmtImmediate(unbox).assign_low_level.op);
    try std.testing.expectEqual(LowLevelOp.box_box, store.getCFStmtImmediate(rebox).assign_low_level.op);
    try std.testing.expectEqual(@as(usize, 1), store.getLocalSpan(store.getCFStmtImmediate(join).join.params).len);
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
