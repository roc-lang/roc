//! Which receiver and callable pairs the entries of a deferred dispatch queue
//! hold, so asking about one pair costs what the queue gained since the last
//! question rather than the whole queue. The queue only gains and loses
//! entries at its end; an entry that stays can lose relations (`drop`) and
//! gains none.

const std = @import("std");
const builtin = @import("builtin");
const base = @import("base");
const types_mod = @import("types");

const DeferredConstraintCheck = @import("unify.zig").DeferredConstraintCheck;

const Allocator = std.mem.Allocator;
const Store = types_mod.Store;
const Var = types_mod.Var;

const QueuedRelations = @This();

const Relation = struct { receiver: Var, callable: Var };
const Recorded = struct { position: u32, relation: Relation, held: bool };

/// How many leading queue entries are recorded.
entries: usize = 0,
/// The relations of those entries, in queue order.
recorded: std.ArrayListUnmanaged(Recorded) = .empty,
/// How many times those entries hold each relation.
held: std.AutoHashMapUnmanaged(Relation, u32) = .empty,
/// How many relations were recorded or looked at to drop one.
test_work: if (builtin.is_test) usize else void = if (builtin.is_test) 0 else {},

/// Free the index.
pub fn deinit(self: *QueuedRelations, gpa: Allocator) void {
    self.recorded.deinit(gpa);
    self.held.deinit(gpa);
}

/// Whether an entry of `queue` holds `callable` on the occurrence `receiver`.
pub fn contains(self: *QueuedRelations, gpa: Allocator, store: *const Store, queue: []const DeferredConstraintCheck, receiver: Var, callable: Var) Allocator.Error!bool {
    std.debug.assert(self.entries <= queue.len);
    while (self.entries < queue.len) : (self.entries += 1) {
        const entry = queue[self.entries];
        const constraints = store.sliceStaticDispatchConstraints(entry.constraints);
        if (builtin.is_test) self.test_work += constraints.len;
        try self.recorded.ensureUnusedCapacity(gpa, constraints.len);
        try self.held.ensureUnusedCapacity(gpa, @intCast(constraints.len));
        for (constraints) |constraint| {
            const relation: Relation = .{ .receiver = entry.var_, .callable = constraint.fn_var };
            self.recorded.appendAssumeCapacity(.{ .position = @intCast(self.entries), .relation = relation, .held = true });
            const count = self.held.getOrPutAssumeCapacity(relation);
            count.value_ptr.* = if (count.found_existing) count.value_ptr.* + 1 else 1;
        }
    }
    const queued = self.held.contains(.{ .receiver = receiver, .callable = callable });
    if (std.debug.runtime_safety) std.debug.assert(queued == queueHolds(store, queue, receiver, callable));
    return queued;
}

/// The answer `contains` gives, from reading the whole queue.
fn queueHolds(store: *const Store, queue: []const DeferredConstraintCheck, receiver: Var, callable: Var) bool {
    for (queue) |entry| {
        if (!types_mod.sameOccurrence(entry.var_, receiver)) continue;
        for (store.sliceStaticDispatchConstraints(entry.constraints)) |constraint| {
            if (types_mod.sameOccurrence(constraint.fn_var, callable)) return true;
        }
    }
    return false;
}

/// The queue lost its entries from `len` on.
pub fn truncate(self: *QueuedRelations, len: usize) void {
    if (self.entries <= len) return;
    self.entries = len;
    while (self.recorded.getLastOrNull()) |last| {
        if (last.position < len) return;
        if (last.held) self.release(last.relation);
        self.recorded.items.len -= 1;
    }
}

/// The entry at `position` lost its relation of `callable` on `receiver`.
pub fn drop(self: *QueuedRelations, position: usize, receiver: Var, callable: Var) void {
    if (position >= self.entries) return;
    const relation: Relation = .{ .receiver = receiver, .callable = callable };
    var low: usize = 0;
    var high = self.recorded.items.len;
    while (low < high) {
        const middle = low + (high - low) / 2;
        if (self.recorded.items[middle].position < position) low = middle + 1 else high = middle;
    }
    for (self.recorded.items[low..]) |*recorded| {
        std.debug.assert(recorded.position == position);
        if (builtin.is_test) self.test_work += 1;
        if (!recorded.held or !std.meta.eql(recorded.relation, relation)) continue;
        recorded.held = false;
        self.release(relation);
        return;
    }
    base.invariant("deferred dispatch queue entry did not hold the relation it lost", .{});
}

fn release(self: *QueuedRelations, relation: Relation) void {
    const count = self.held.getPtr(relation).?;
    count.* -= 1;
    if (count.* == 0) _ = self.held.remove(relation);
}
