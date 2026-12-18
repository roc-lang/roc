//! Keeps a proven answer to `list_owned_unique` from selecting code that
//! assumes more than the proof gives.
//!
//! At runtime `list_owned_unique` answers one only for a list that alone owns
//! an allocation that is not a seamless slice. Two passes answer it one from
//! a proof instead: ARC, when the list was born unique and nothing has
//! retained it since, and loop versioning, when the owned flag the loop
//! carries for the list is one. Both prove only that the list is the only
//! reference to the items in its window. A unique seamless slice and a list
//! that holds no allocation satisfy that, and the runtime check answers zero
//! for both.
//!
//! The answer chooses which code runs, so a proven one may stand in for the
//! runtime check only where no code it can reach needs the difference. That
//! is decided here from explicit data: `answerNeedsOnlyWindow` collects every
//! local that may hold the queried list, and rejects the answer when any of
//! them is the list an operation with a `whole_allocation` ownership
//! assumption (`LowLevel.listOwnershipAssumption`) works on.
//!
//! A local may hold the list when a statement can store the list, or a value
//! that holds it, in that local: a reference to it or into it, an operation
//! that consumes, retains, borrows or shares it (an operation that does none
//! of these cannot return the allocation, since it has no ownership unit of
//! it to hand on), a call it is passed to, a container built from it, and a
//! write of it into a local or a join parameter. Each such relation is
//! followed in both directions, so a list the query reads through a view
//! reaches every other use of the local it views. The search covers the
//! whole procedure regardless of control flow, so a value that leaves the
//! arm the answer selected and merges with the other arm's value at a join
//! is still followed. A call ends the search inside the caller: the callee receives a
//! list and not the answer, so whatever it assumes about that list it must
//! establish with its own query, which a proof answers only through this
//! same check in the callee.
//!
//! Operations that assume spare capacity or a retypable allocation do not
//! count: an answer about ownership says nothing about room past the length
//! or about item layouts, so no code can rest those assumptions on it, and
//! the checks that do establish them (`list_slack_unique`,
//! `list_map_can_reuse`) are never answered from a proof. The check is
//! conservative otherwise: a length cut that some other check guards still
//! keeps a proven answer away if the queried list can reach it, and the
//! runtime check then decides, which is always correct.

const std = @import("std");
const collections = @import("collections");
const core = @import("lir_core");
const body_clone = @import("body_clone.zig");

const Allocator = std.mem.Allocator;
const LIR = core.LIR;
const LirStore = core.LirStore;
const GuardedList = LirStore.GuardedList;
const CFStmtId = LIR.CFStmtId;
const LocalId = LIR.LocalId;

/// One direction of a relation between two locals that may hold one value.
const Flow = struct {
    source: LocalId,
    target: LocalId,

    fn lessThan(_: void, a: Flow, b: Flow) bool {
        return @backingInt(a.source) < @backingInt(b.source);
    }
};

/// The flows and `whole_allocation` operands of one procedure body.
const BodyFlows = struct {
    flows: std.ArrayList(Flow) = .empty,
    whole_allocation_operands: collections.DenseMap(LocalId, void),
    /// One statement's reads and definitions, reused from statement to
    /// statement.
    reads: std.ArrayList(LocalId) = .empty,
    defs: std.ArrayList(LocalId) = .empty,
    allocator: Allocator,

    fn deinit(self: *BodyFlows) void {
        self.flows.deinit(self.allocator);
        self.whole_allocation_operands.deinit();
        self.reads.deinit(self.allocator);
        self.defs.deinit(self.allocator);
    }

    /// Record that `target` may hold what `source` holds. The relation is
    /// followed both ways: a reference leaves its source live, so the
    /// queried list can be a view of a local that other code goes on to
    /// use, and the reverse direction of a move only reaches a value that
    /// has no later uses.
    fn add(self: *BodyFlows, source: LocalId, target: LocalId) Allocator.Error!void {
        if (source == target) return;
        try self.flows.append(self.allocator, .{ .source = source, .target = target });
        try self.flows.append(self.allocator, .{ .source = target, .target = source });
    }

    /// Every local a statement reads flows into every local it defines or
    /// writes through.
    fn addReadsIntoDefs(self: *BodyFlows, store: *const LirStore, stmt: LIR.CFStmt) Allocator.Error!void {
        const reads = &self.reads;
        const defs = &self.defs;
        reads.clearRetainingCapacity();
        defs.clearRetainingCapacity();
        const Collect = struct {
            list: *std.ArrayList(LocalId),
            allocator: Allocator,
            fn note(ctx: @This(), local: LocalId) Allocator.Error!void {
                try ctx.list.append(ctx.allocator, local);
            }
        };
        try body_clone.tryForEachStmtRead(store, stmt, Collect{ .list = reads, .allocator = self.allocator }, Collect.note);
        try body_clone.tryForEachStmtDef(store, stmt, Collect{ .list = defs, .allocator = self.allocator }, Collect.note);
        if (body_clone.writtenLocal(stmt)) |written| try defs.append(self.allocator, written);
        for (reads.items) |read| {
            for (defs.items) |def| try self.add(read, def);
        }
    }

    fn noteDyn(self: *BodyFlows, store: *const LirStore, dyn_stmt: anytype) Allocator.Error!void {
        const target = dyn_stmt.target orelse return;
        switch (store.stmtRow(dyn_stmt.data)) {
            .frame_alloc,
            .table_entry,
            .tag_discriminant,
            .slot_alloc,
            .eq,
            .hash,
            .inspect,
            => {},
            .copy => |op| try self.add(op.src, target),
            .field_addr => |op| try self.add(op.base, target),
            .list_item_addr => |op| try self.add(op.list, target),
            .box_payload_addr => |op| try self.add(op.box, target),
            .tag_payload_addr => |op| try self.add(op.base, target),
            .record => |op| {
                const fields = store.getLocalSpan(op.fields);
                for (0..GuardedList.borrowLen(fields)) |i| try self.add(GuardedList.at(fields, i), target);
            },
            .record_update => |op| {
                try self.add(op.base, target);
                const values = store.getLocalSpan(op.values);
                for (0..GuardedList.borrowLen(values)) |i| try self.add(GuardedList.at(values, i), target);
            },
            .tag => |op| {
                const payloads = store.getLocalSpan(op.payloads);
                for (0..GuardedList.borrowLen(payloads)) |i| try self.add(GuardedList.at(payloads, i), target);
            },
            .list => |op| {
                const elems = store.getLocalSpan(op.elems);
                for (0..GuardedList.borrowLen(elems)) |i| try self.add(GuardedList.at(elems, i), target);
            },
            .box => |op| try self.add(op.payload, target),
            .slot_store => |op| {
                try self.add(op.slot, target);
                try self.add(op.value, target);
            },
            .call_erased => |op| {
                try self.add(op.closure, target);
                if (op.args) |args| try self.add(args, target);
                if (op.reuse_source.get()) |reuse| try self.add(reuse, target);
            },
            .closure => |op| {
                try self.add(op.capture, target);
                if (op.reuse) |reuse| try self.add(reuse, target);
            },
            .view => |op| {
                try self.add(op.address, target);
                if (op.owner) |owner| try self.add(owner, target);
            },
            .adapt => |op| try self.add(op.src, target),
        }
    }

    fn noteStmt(self: *BodyFlows, store: *const LirStore, stmt: LIR.CFStmt) Allocator.Error!void {
        switch (stmt) {
            .assign_ref => |assign| switch (assign.op.kind) {
                // A reference to the list, or to a value inside a container
                // that may hold it.
                .local, .field, .tag_payload, .tag_payload_struct, .list_reinterpret, .nominal => try self.add(assign.op.source, assign.target),
                // A discriminant is a number.
                .discriminant => {},
            },
            .assign_low_level => |assign| {
                const args = store.getLocalSpan(assign.args);
                const arg_count = GuardedList.borrowLen(args);
                if (arg_count > 0) switch (assign.op.listOwnershipAssumption()) {
                    .whole_allocation => try self.whole_allocation_operands.put(GuardedList.at(args, 0), {}),
                    .none, .window, .spare_capacity, .retypable_allocation => {},
                };
                const effect = store.stmtRow(assign.rc_effect);
                const all_args: u64 = std.math.maxInt(u64);
                const effect_held: u64 = if (effect.retain_result and effect.result_borrows_args == 0)
                    all_args
                else
                    effect.consume_args | effect.result_aliases_consumed_args | effect.result_shares_args |
                        effect.result_borrows_args | effect.retain_args;
                const held = assign.op.resultMayHoldArgMask() | effect_held;
                for (0..@min(arg_count, 64)) |i| {
                    if ((held & (@as(u64, 1) << @intCast(i))) == 0) continue;
                    try self.add(GuardedList.at(args, i), assign.target);
                }
                if (effect.args_stored_into != 0) {
                    const stored_raw = effect.consume_args | effect.retain_args;
                    const stored = if (stored_raw != 0) stored_raw else ~effect.args_stored_into;
                    for (0..@min(arg_count, 64)) |dst| {
                        if ((effect.args_stored_into & (@as(u64, 1) << @intCast(dst))) == 0) continue;
                        const dst_local = GuardedList.at(args, dst);
                        for (0..@min(arg_count, 64)) |src| {
                            if ((stored & (@as(u64, 1) << @intCast(src))) == 0) continue;
                            try self.add(GuardedList.at(args, src), dst_local);
                        }
                    }
                }
            },
            .dyn => |dyn_stmt| try self.noteDyn(store, dyn_stmt),
            // A callee may return what it was given, and a container or a
            // write holds what it was built from.
            .assign_call,
            .assign_call_erased,
            .assign_packed_erased_fn,
            .assign_list,
            .assign_struct,
            .assign_tag,
            .store_struct,
            .store_tag,
            .set_local,
            .str_match,
            .str_match_set,
            => try self.addReadsIntoDefs(store, stmt),
            // These hold nothing new: they bind no local, or bind one from
            // no local.
            .init_uninitialized,
            .assign_literal,
            .join,
            .jump,
            .ret,
            .switch_stmt,
            .switch_initialized_payload,
            .debug,
            .expect,
            .expect_err,
            .runtime_error,
            .comptime_exhaustiveness_failed,
            .incref,
            .decref,
            .decref_if_initialized,
            .free,
            .crash,
            => {},
        }
    }
};

/// Whether a `list_owned_unique` query of `list` in the procedure whose body
/// is `body` may be answered one from a proof that `list` is the only
/// reference to the items in its window: no local that may hold `list`
/// reaches an operation that assumes a whole allocation.
pub fn answerNeedsOnlyWindow(store: *const LirStore, body: CFStmtId, list: LocalId, allocator: Allocator) Allocator.Error!bool {
    var body_flows: BodyFlows = .{
        .whole_allocation_operands = collections.DenseMap(LocalId, void).init(allocator),
        .allocator = allocator,
    };
    defer body_flows.deinit();

    var visited = collections.DenseMap(CFStmtId, void).init(allocator);
    defer visited.deinit();
    var work = std.ArrayList(CFStmtId).empty;
    defer work.deinit(allocator);
    try work.append(allocator, body);
    while (work.pop()) |stmt_id| {
        // Statement graphs share tails, so a statement can be reached twice.
        if ((try visited.getOrPut(stmt_id)).found_existing) continue;
        try body_flows.noteStmt(store, store.getCFStmt(stmt_id));
        try body_clone.appendSuccessors(store, &work, stmt_id, allocator);
    }
    if (body_flows.whole_allocation_operands.count() == 0) return true;

    const flows = body_flows.flows.items;
    std.mem.sort(Flow, flows, {}, Flow.lessThan);

    var holders = collections.DenseMap(LocalId, void).init(allocator);
    defer holders.deinit();
    var pending = std.ArrayList(LocalId).empty;
    defer pending.deinit(allocator);
    try holders.put(list, {});
    try pending.append(allocator, list);
    while (pending.pop()) |holder| {
        if (body_flows.whole_allocation_operands.contains(holder)) return false;
        var index = std.sort.lowerBound(Flow, flows, holder, flowSourceOrder);
        while (index < flows.len and flows[index].source == holder) : (index += 1) {
            const target = flows[index].target;
            if ((try holders.getOrPut(target)).found_existing) continue;
            try pending.append(allocator, target);
        }
    }
    return true;
}

fn flowSourceOrder(source: LocalId, flow: Flow) std.math.Order {
    return std.math.order(@backingInt(source), @backingInt(flow.source));
}

test "gate refuses list stored via ptr_store and loaded via ptr_load before list_set_len_unsafe" {
    const testing = std.testing;
    var store = LirStore.init(testing.allocator);
    defer store.deinit();

    const list = try store.addLocal(.{ .layout_idx = .u64 });
    const p = try store.addLocal(.{ .layout_idx = .u64 });
    const done = try store.addLocal(.{ .layout_idx = .zst });
    const x = try store.addLocal(.{ .layout_idx = .u64 });
    const len = try store.addLocal(.{ .layout_idx = .u64 });
    const cut = try store.addLocal(.{ .layout_idx = .u64 });

    const ret = try store.addCFStmt(.{ .ret = .{ .value = cut } }, .test_fixture);
    const set_len = try store.addLowLevelStmt(cut, .list_set_len_unsafe, &.{ x, len }, ret, .test_fixture);
    const load = try store.addLowLevelStmt(x, .ptr_load, &.{p}, set_len, .test_fixture);
    const write = try store.addLowLevelStmt(done, .ptr_store, &.{ p, list }, load, .test_fixture);
    const alloca = try store.addLowLevelStmt(p, .ptr_alloca, &.{}, write, .test_fixture);
    const body = try store.addCFStmt(.{ .assign_list = .{ .target = list, .elems = LIR.LocalSpan.empty(), .next = alloca } }, .test_fixture);

    try testing.expect(!try answerNeedsOnlyWindow(&store, body, list, testing.allocator));
}

test "gate refuses list moved into outer list via list_map_write_unsafe and extracted via list_move_out_unsafe" {
    const testing = std.testing;
    var store = LirStore.init(testing.allocator);
    defer store.deinit();

    const list = try store.addLocal(.{ .layout_idx = .u64 });
    const outer0 = try store.addLocal(.{ .layout_idx = .u64 });
    const outer1 = try store.addLocal(.{ .layout_idx = .u64 });
    const idx = try store.addLocal(.{ .layout_idx = .u64 });
    const m = try store.addLocal(.{ .layout_idx = .u64 });
    const cut = try store.addLocal(.{ .layout_idx = .u64 });

    const ret = try store.addCFStmt(.{ .ret = .{ .value = cut } }, .test_fixture);
    const set_len = try store.addLowLevelStmt(cut, .list_set_len_unsafe, &.{ m, idx }, ret, .test_fixture);
    const move_out = try store.addLowLevelStmt(m, .list_move_out_unsafe, &.{ outer1, idx }, set_len, .test_fixture);
    const write = try store.addLowLevelStmt(outer1, .list_map_write_unsafe, &.{ outer0, idx, list }, move_out, .test_fixture);
    const body = try store.addCFStmt(.{ .assign_list = .{ .target = list, .elems = LIR.LocalSpan.empty(), .next = write } }, .test_fixture);

    try testing.expect(!try answerNeedsOnlyWindow(&store, body, list, testing.allocator));
}
