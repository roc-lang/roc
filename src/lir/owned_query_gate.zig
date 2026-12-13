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
                const held: u64 = if (effect.retain_result)
                    all_args
                else
                    effect.consume_args | effect.result_aliases_consumed_args | effect.result_shares_args |
                        effect.result_borrows_args | effect.retain_args;
                for (0..@min(arg_count, 64)) |i| {
                    if ((held & (@as(u64, 1) << @intCast(i))) == 0) continue;
                    try self.add(GuardedList.at(args, i), assign.target);
                }
            },
            // A callee may return what it was given, and a container or a
            // write holds what it was built from.
            .assign_call,
            .assign_call_erased,
            .assign_packed_erased_fn,
            .assign_list,
            .assign_struct,
            .assign_tag,
            .dyn,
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
