//! Work that waits for a type variable to be decided. The checker asks which
//! of it can go on, and gets the entries whose variable's class changed from a
//! variable into something else, or which their variable left, since it last
//! asked (`types.Store.trackClass`): asking costs what changed, however much
//! work is waiting.

const std = @import("std");
const builtin = @import("builtin");
const collections = @import("collections");
const types_mod = @import("types");

const Allocator = std.mem.Allocator;
const Store = types_mod.Store;
const Var = types_mod.Var;
const ClassIdx = types_mod.store.ClassIdx;
const OptionalU32 = collections.OptionalU32;

const FlexWaiters = @This();

/// Which of the checker's lists a waiting entry is in.
pub const Kind = enum {
    /// `Check.pending_literals`
    literal,
    /// `Check.instantiation_dispatchers`
    requirement,
};

const Waiter = struct { kind: Kind, index: u32, next: OptionalU32 };
const Chain = struct { first: OptionalU32 = .none, last: OptionalU32 = .none };

waiters: std.ArrayListUnmanaged(Waiter) = .empty,
/// The work waiting for each class.
waiting: std.AutoHashMapUnmanaged(ClassIdx, Chain) = .empty,
/// The entries of each kind that no longer wait and were not taken yet.
ready: std.EnumArray(Kind, std.ArrayListUnmanaged(u32)) = .initFill(.empty),
/// How many entries were added, moved or taken.
test_work: if (builtin.is_test) usize else void = if (builtin.is_test) 0 else {},

pub fn deinit(self: *FlexWaiters, gpa: Allocator) void {
    self.waiters.deinit(gpa);
    self.waiting.deinit(gpa);
    for (&self.ready.values) |*ready| ready.deinit(gpa);
}

inline fn work(self: *FlexWaiters) void {
    if (builtin.is_test) self.test_work += 1;
}

/// Let entry `index` of the list of `kind` wait for the class of `var_`, which
/// is a variable now.
pub fn wait(self: *FlexWaiters, gpa: Allocator, store: *Store, kind: Kind, index: u32, var_: Var) Allocator.Error!void {
    self.work();
    const resolved = store.resolveVar(var_);
    std.debug.assert(resolved.desc.content == .flex);
    try self.takeEvents(gpa, store);
    const waiter: u32 = @intCast(self.waiters.items.len);
    try self.waiters.append(gpa, .{ .kind = kind, .index = index, .next = .none });
    const entry = try self.waiting.getOrPutValue(gpa, resolved.desc_idx, .{});
    self.append(entry.value_ptr, .{ .first = .some(waiter), .last = .some(waiter) });
    try store.trackClass(.waiting_work, resolved.desc_idx);
}

/// Move the entries of `kind` that may no longer wait into `out`, in the order
/// of their list. One that still does has to `wait` anew.
pub fn take(self: *FlexWaiters, gpa: Allocator, store: *Store, kind: Kind, out: *std.ArrayListUnmanaged(u32)) Allocator.Error!void {
    try self.takeEvents(gpa, store);
    const ready = self.ready.getPtr(kind);
    if (ready.items.len == 0) return;
    const start = out.items.len;
    try out.appendSlice(gpa, ready.items);
    ready.clearRetainingCapacity();
    std.sort.pdq(u32, out.items[start..], {}, std.sort.asc(u32));
}

/// The entries of `kind` waiting for the class of `var_`, as of the last
/// `wait` or `take`.
pub fn waitingFor(self: *const FlexWaiters, store: *const Store, kind: Kind, var_: Var) Iterator {
    const chain = self.waiting.get(store.resolveVar(var_).desc_idx) orelse Chain{};
    return .{ .waiters = self.waiters.items, .kind = kind, .next_waiter = chain.first };
}

/// The waiters of one kind on one class.
pub const Iterator = struct {
    waiters: []const Waiter,
    kind: Kind,
    next_waiter: OptionalU32,

    pub fn next(self: *Iterator) ?u32 {
        while (self.next_waiter.get()) |index| {
            const waiter = self.waiters[index];
            self.next_waiter = waiter.next;
            if (waiter.kind == self.kind) return waiter.index;
        }
        return null;
    }
};

/// Put back an entry `take` gave out that does not wait.
pub fn keepReady(self: *FlexWaiters, gpa: Allocator, kind: Kind, index: u32) Allocator.Error!void {
    try self.ready.getPtr(kind).append(gpa, index);
}

fn append(self: *FlexWaiters, chain: *Chain, more: Chain) void {
    if (chain.last.get()) |last| {
        self.waiters.items[last].next = more.first;
    } else chain.first = more.first;
    if (more.last != .none) chain.last = more.last;
}

fn takeEvents(self: *FlexWaiters, gpa: Allocator, store: *Store) Allocator.Error!void {
    const events = store.classEvents(.waiting_work);
    if (events.len == 0) return;
    for (events) |event| {
        self.work();
        switch (event) {
            .merged => |merge| {
                const joined = (self.waiting.fetchRemove(merge.from) orelse continue).value;
                const entry = try self.waiting.getOrPutValue(gpa, merge.into, .{});
                self.append(entry.value_ptr, joined);
            },
            // Its members were taken to a class of their own.
            .freed => |class| {
                const chain = (self.waiting.fetchRemove(class) orelse continue).value;
                try self.release(gpa, chain);
            },
            .changed, .left => {},
            .rejected => unreachable, // only the reader of failures gets rejections
        }
    }
    for (events) |event| {
        const class = switch (event) {
            .changed => |class| class,
            .left => |left| left.class,
            .merged => |merge| merge.into,
            .freed, .rejected => continue,
        };
        const chain = self.waiting.get(class) orelse continue;
        if (event != .left and store.resolveVar(store.classVar(class)).desc.content == .flex) continue;
        _ = self.waiting.remove(class);
        store.untrackClass(.waiting_work, class);
        try self.release(gpa, chain);
    }
    store.clearClassEvents(.waiting_work);
}

fn release(self: *FlexWaiters, gpa: Allocator, chain: Chain) Allocator.Error!void {
    var next = chain.first;
    while (next.get()) |index| {
        self.work();
        const waiter = self.waiters.items[index];
        next = waiter.next;
        try self.ready.getPtr(waiter.kind).append(gpa, waiter.index);
    }
}
