//! Which uses of a record or tag union touch one part of it.
//!
//! A value read out of a record that was itself read out of another lies in
//! both. A later use of either touches that value unless it only reads some
//! other part.

const std = @import("std");
const core = @import("lir_core");
const UseOrder = @import("use_order.zig").UseOrder;

const LIR = core.LIR;
const LirStore = core.LirStore;
const Allocator = std.mem.Allocator;
const LocalId = LIR.LocalId;

/// One step from a value to what it was read out of.
pub const Link = struct {
    /// The record or tag union the read looks into.
    container: LocalId,
    part: LIR.RefOp,
};

/// The uses of what one value was read out of.
pub const PlaceUses = struct {
    allocator: Allocator,
    /// What the value was read out of, innermost first.
    chain: std.ArrayList(Link) = .empty,
    touching: std.ArrayList(u32) = .empty,

    /// Free the chain.
    pub fn deinit(self: *PlaceUses) void {
        self.chain.deinit(self.allocator);
        self.touching.deinit(self.allocator);
    }

    /// Whether `stmt` or something after it touches the value through `local`,
    /// which names the container of the link at `position`. Leaves those uses in
    /// `touching`, and marked in `order` where they follow `stmt`.
    pub fn usedFrom(self: *PlaceUses, store: *const LirStore, order: *UseOrder, stmt: u32, local: LocalId, position: usize) Allocator.Error!bool {
        try self.collectTouching(store, order, local, position);
        if (self.touching.items.len == 0) return false;
        try order.markAmong(local, self.touching.items);
        return self.isTouching(stmt) or (!order.defines(stmt, local) and order.after(stmt, local));
    }

    /// Whether something after `stmt` touches the value through any container
    /// it was read out of.
    pub fn usedAfter(self: *PlaceUses, store: *const LirStore, order: *UseOrder, stmt: u32) Allocator.Error!bool {
        for (self.chain.items, 0..) |link, position| {
            try self.collectTouching(store, order, link.container, position);
            if (self.touching.items.len == 0 or order.defines(stmt, link.container)) continue;
            try order.markAmong(link.container, self.touching.items);
            if (order.after(stmt, link.container)) return true;
        }
        return false;
    }

    /// Whether `stmt` is one of the uses collected last.
    pub fn isTouching(self: *const PlaceUses, stmt: u32) bool {
        return std.mem.findScalar(u32, self.touching.items, stmt) != null;
    }

    /// Collect, in `touching`, the uses of `local`, which names the container
    /// of the link at `position`, that touch the value.
    pub fn collectTouching(self: *PlaceUses, store: *const LirStore, order: *const UseOrder, local: LocalId, position: usize) Allocator.Error!void {
        self.touching.clearRetainingCapacity();
        for (order.topology.reads_of.row(local)) |use| {
            if (self.touches(store, order, use, position)) try self.touching.append(self.allocator, use);
        }
    }

    fn touches(self: *const PlaceUses, store: *const LirStore, order: *const UseOrder, use: u32, position: usize) bool {
        const stmt = store.getCFStmtImmediate(@fromBackingInt(use));
        if (stmt.* != .assign_ref) return true;
        const op = stmt.assign_ref.op;
        const part = self.chain.items[position].part;
        switch (op.kind) {
            .discriminant => return false,
            .field => if (part.kind != .field or op.index != part.index) return false,
            .local, .tag_payload, .tag_payload_struct, .list_reinterpret, .nominal => {},
        }
        if (position == 0 or op.kind != part.kind) return true;
        for (order.topology.reads_of.row(stmt.assign_ref.target)) |inner| {
            if (self.touches(store, order, inner, position - 1)) return true;
        }
        return false;
    }
};

const TestProgram = @import("test_program.zig");

test "a later use touches a part unless it only reads another" {
    // `items = s.inner.a`, then `uses`, where `s = { inner: { a, b }, log }`.
    const Later = enum { other_field, other_inner_field, same_field, inner_whole, whole };
    for (std.enums.values(Later)) |later| {
        var program = try TestProgram.init();
        defer program.deinit();
        const pair = try program.record(&.{ program.list, program.list });
        const state = try program.record(&.{ pair, program.list });
        const s = try program.local(state);
        const inner = try program.local(pair);
        const items = try program.local(program.list);
        const inner_again = try program.local(pair);
        const other = try program.local(program.list);
        const nothing = try program.local(.u64);
        const length = try program.lowLevel(nothing, .list_len, &.{other}, try program.ret(nothing));
        const uses = switch (later) {
            .other_field => try program.field(other, s, 1, length),
            .other_inner_field => try program.field(inner_again, s, 0, try program.field(other, inner_again, 1, length)),
            .same_field => try program.field(inner_again, s, 0, try program.field(other, inner_again, 0, length)),
            .inner_whole => try program.field(inner_again, s, 0, try program.ret(inner_again)),
            .whole => try program.ret(s),
        };
        const read = try program.field(items, inner, 0, uses);
        const proc = try program.proc(&.{s}, try program.field(inner, s, 0, read), .u64);

        var order = try UseOrder.initFromStore(std.testing.allocator, &program.store, proc);
        defer order.deinit();
        var place = PlaceUses{ .allocator = std.testing.allocator };
        defer place.deinit();
        try place.chain.append(std.testing.allocator, .{ .container = inner, .part = .field(inner, 0) });
        try place.chain.append(std.testing.allocator, .{ .container = s, .part = .field(s, 0) });
        const touched = switch (later) {
            .other_field, .other_inner_field => false,
            .same_field, .inner_whole, .whole => true,
        };
        try std.testing.expectEqual(touched, try place.usedAfter(&program.store, &order, @backingInt(read)));
        // The read itself lies in front of all of them.
        try std.testing.expectEqual(true, try place.usedFrom(&program.store, &order, @backingInt(read), inner, 0));
    }
}
