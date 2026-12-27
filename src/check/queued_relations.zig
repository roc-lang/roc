//! Which receiver and callable pairs the entries of a deferred dispatch queue
//! hold, so asking about one pair costs what the queue gained since the last
//! question rather than the whole queue. The queue only gains and loses
//! entries at its end; an entry that stays can lose relations (`drop`) and
//! gains none. A failure also asks which entries hold one callable
//! (`appendPositionsOf`).

const std = @import("std");
const builtin = @import("builtin");
const base = @import("base");
const collections = @import("collections");
const types_mod = @import("types");

const ClassEntries = @import("class_entries.zig");
const DeferredConstraintCheck = @import("unify.zig").DeferredConstraintCheck;

const Allocator = std.mem.Allocator;
const Store = types_mod.Store;
const Var = types_mod.Var;
const Ident = base.Ident;
const OptionalU32 = collections.OptionalU32;

const QueuedRelations = @This();

const Relation = struct { receiver: Var, callable: Var };
const Recorded = struct {
    relation: Relation,
    fn_name: Ident.Idx,
    entry: packed struct(u32) { position: u31, held: bool },
};

/// How many leading queue entries are recorded.
entries: usize = 0,
/// The relations of those entries, in queue order.
recorded: std.ArrayListUnmanaged(Recorded) = .empty,
/// How many times those entries hold each relation.
held: std.AutoHashMapUnmanaged(Relation, u32) = .empty,
/// For each leading item of `recorded` that a failure had linked, the one
/// before it that holds its callable, and the latest one holding each callable.
previous: std.ArrayListUnmanaged(OptionalU32) = .empty,
latest: collections.DenseMapUnmanaged(Var, OptionalU32) = .empty,
/// How many relations were recorded, linked, or looked at to drop or find one.
test_work: if (builtin.is_test) usize else void = if (builtin.is_test) 0 else {},

/// Free the index.
pub fn deinit(self: *QueuedRelations, gpa: Allocator) void {
    self.recorded.deinit(gpa);
    self.held.deinit(gpa);
    self.previous.deinit(gpa);
    self.latest.deinit(gpa);
}

/// Whether an entry of `queue` holds `callable` on the occurrence `receiver`.
pub fn contains(self: *QueuedRelations, gpa: Allocator, store: *const Store, queue: []const DeferredConstraintCheck, receiver: Var, callable: Var) Allocator.Error!bool {
    try self.record(gpa, store, queue);
    const queued = self.held.contains(.{ .receiver = receiver, .callable = callable });
    if (std.debug.runtime_safety) std.debug.assert(queued == queueHolds(store, queue, receiver, callable));
    return queued;
}

/// Record the entries `queue` gained.
fn record(self: *QueuedRelations, gpa: Allocator, store: *const Store, queue: []const DeferredConstraintCheck) Allocator.Error!void {
    std.debug.assert(self.entries <= queue.len);
    while (self.entries < queue.len) : (self.entries += 1) {
        const entry = queue[self.entries];
        const constraints = store.sliceStaticDispatchConstraints(entry.constraints);
        if (builtin.is_test) self.test_work += constraints.len;
        try self.recorded.ensureUnusedCapacity(gpa, constraints.len);
        try self.held.ensureUnusedCapacity(gpa, @intCast(constraints.len));
        for (constraints) |constraint| {
            const relation: Relation = .{ .receiver = entry.var_, .callable = constraint.fn_var };
            self.recorded.appendAssumeCapacity(.{
                .relation = relation,
                .fn_name = constraint.fn_name,
                .entry = .{ .position = @intCast(self.entries), .held = true },
            });
            const count = self.held.getOrPutAssumeCapacity(relation);
            count.value_ptr.* = if (count.found_existing) count.value_ptr.* + 1 else 1;
        }
    }
}

/// Link the relations of `queue` by callable, and have `entries` hold each
/// callable, for `appendPositionsOf`.
pub fn addCallables(self: *QueuedRelations, gpa: Allocator, store: *Store, queue: []const DeferredConstraintCheck, entries: *ClassEntries) Allocator.Error!void {
    try self.record(gpa, store, queue);
    try self.previous.ensureTotalCapacity(gpa, self.recorded.items.len);
    while (self.previous.items.len < self.recorded.items.len) {
        const index: u32 = @intCast(self.previous.items.len);
        const callable = self.recorded.items[index].relation.callable;
        if (builtin.is_test) self.test_work += 1;
        const last = try self.latest.getOrPutValue(gpa, callable, .none);
        self.previous.appendAssumeCapacity(last.value_ptr.*);
        last.value_ptr.* = .some(index);
        var held_by = entries.ofVar(.queued_fn, callable);
        if (held_by.next() == null) _ = try entries.add(gpa, store, .queued_fn, @backingInt(callable), callable);
    }
}

/// Append the position of each entry holding exactly `callable` for the method
/// `fn_name`. Every entry has been given to `addCallables`.
pub fn appendPositionsOf(self: *QueuedRelations, gpa: Allocator, callable: Var, fn_name: Ident.Idx, positions: *std.ArrayListUnmanaged(u32)) Allocator.Error!void {
    var next = self.latest.get(callable) orelse return;
    while (next.get()) |index| {
        next = self.previous.items[index];
        if (builtin.is_test) self.test_work += 1;
        const recorded = self.recorded.items[index];
        if (recorded.entry.held and recorded.fn_name.eql(fn_name)) try positions.append(gpa, recorded.entry.position);
    }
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
        if (last.entry.position < len) return;
        if (last.entry.held) self.release(last.relation);
        if (self.previous.items.len == self.recorded.items.len) self.latest.getPtr(last.relation.callable).?.* = self.previous.pop().?;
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
        if (self.recorded.items[middle].entry.position < position) low = middle + 1 else high = middle;
    }
    for (self.recorded.items[low..]) |*recorded| {
        std.debug.assert(recorded.entry.position == position);
        if (builtin.is_test) self.test_work += 1;
        if (!recorded.entry.held or !std.meta.eql(recorded.relation, relation)) continue;
        recorded.entry.held = false;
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
