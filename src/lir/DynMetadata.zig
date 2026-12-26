//! The locals a backend reads through a procedure's dynamic locals.
//!
//! A dynamic local's metadata is its descriptor and, for an open row's
//! record, the position or rest descriptor of each field
//! (`LIR.ProductShape.positions`). Reading, writing, copying, addressing into
//! or releasing a dynamic local reads its metadata, and so does placing or
//! returning it, and no statement names that metadata as an operand. LIR
//! liveness therefore says nothing about when metadata is last read, so a
//! backend that reuses storage by that liveness keeps the storage of every
//! local listed here for the whole procedure, sharing it with no other value.
//!
//! Every dynamic local of one record type shares one `LIR.ProductShape`,
//! whose positions are listed once however many locals have it.

const std = @import("std");
const collections = @import("collections");
const core = @import("lir_core");
const LIR = core.LIR;
const LirStore = core.LirStore;

const Allocator = std.mem.Allocator;
const GuardedList = LirStore.GuardedList;
const LocalId = LIR.LocalId;
const Self = @This();

/// The metadata locals, each once, iterated in the order they were first
/// noted, which a backend may allocate storage in.
locals: collections.DenseMapUnmanaged(LocalId, void) = .empty,
/// The shapes whose positions are already listed.
shapes: collections.DenseMapUnmanaged(LIR.StmtRowId(LIR.ProductShape), void) = .empty,

/// No dynamic local noted.
pub const empty: Self = .{};

/// Release the noted locals' storage.
pub fn deinit(self: *Self, allocator: Allocator) void {
    self.locals.deinit(allocator);
    self.shapes.deinit(allocator);
}

/// Forget the noted locals, for the next procedure.
pub fn clearRetainingCapacity(self: *Self) void {
    self.locals.clearRetainingCapacity();
    self.shapes.clearRetainingCapacity();
}

/// List the metadata of `id`, which has some only if it is a dynamic local.
pub fn note(self: *Self, allocator: Allocator, store: *const LirStore, id: LocalId) Allocator.Error!void {
    _ = try self.noteShape(allocator, store, id);
}

/// `note`, and the descriptor of each field of a dynamic record or tuple,
/// which ARC names when it retains or releases that field alone. A pass that
/// runs before ARC keeps the definitions of these too. One inventory is
/// filled either by this or by `note`, since each shape is listed once.
pub fn noteBeforeArc(self: *Self, allocator: Allocator, store: *const LirStore, id: LocalId) Allocator.Error!void {
    const shape = try self.noteShape(allocator, store, id) orelse return;
    try self.putSpan(allocator, store, shape.descriptors);
}

/// List what a backend reads through `id`, and return its shape if this is
/// the first local noted with it.
fn noteShape(self: *Self, allocator: Allocator, store: *const LirStore, id: LocalId) Allocator.Error!?LIR.ProductShape {
    const local = store.getLocal(id);
    const dyn = local.dyn orelse return null;
    try self.locals.put(allocator, dyn.desc, {});
    if (local.product == .none) return null;
    if ((try self.shapes.getOrPut(allocator, local.product)).found_existing) return null;
    const shape = store.stmtRow(local.product);
    try self.putSpan(allocator, store, shape.positions);
    return shape;
}

fn putSpan(self: *Self, allocator: Allocator, store: *const LirStore, span: LIR.LocalSpan) Allocator.Error!void {
    const locals = store.getLocalSpan(span);
    for (0..locals.len) |index| try self.locals.put(allocator, GuardedList.at(locals, index), {});
}

/// Whether `id` is metadata of a noted local.
pub fn contains(self: *const Self, id: LocalId) bool {
    return self.locals.contains(id);
}

test "each metadata local is listed once, in the order it is noted" {
    const gpa = std.testing.allocator;
    var store = LirStore.init(gpa);
    defer store.deinit();
    const closed = try store.addLocal(.{ .layout_idx = .str });
    const desc = try store.addLocal(.{ .layout_idx = .opaque_ptr });
    const rest = try store.addLocal(.{ .layout_idx = .opaque_ptr });
    const field_desc = try store.addLocal(.{ .layout_idx = .opaque_ptr });
    const position = try store.addLocal(.{ .layout_idx = .u32 });
    const shape = try store.addStmtRow(LIR.ProductShape, .{
        .layouts = .empty(),
        .slots = .empty(),
        .descriptors = try store.addLocalSpan(&.{ field_desc, rest }),
        .positions = try store.addLocalSpan(&.{ position, rest }),
    });
    const first = try store.addLocal(.{ .layout_idx = .str, .dyn = .{ .desc = desc, .storage = .param }, .product = shape });
    const second = try store.addLocal(.{ .layout_idx = .str, .dyn = .{ .desc = desc, .storage = .frame }, .product = shape });
    var metadata: Self = .empty;
    defer metadata.deinit(gpa);
    for ([_]LocalId{ closed, first, second, desc }) |local| try metadata.note(gpa, &store, local);
    var listed = metadata.locals.constKeyIterator();
    for ([_]LocalId{ desc, position, rest }) |local| try std.testing.expectEqual(local, listed.next().?);
    try std.testing.expect(listed.next() == null);
    try std.testing.expect(!metadata.contains(closed) and !metadata.contains(first));
    try std.testing.expect(!metadata.contains(field_desc));
    metadata.clearRetainingCapacity();
    try std.testing.expect(!metadata.contains(desc));
    try metadata.noteBeforeArc(gpa, &store, first);
    for ([_]LocalId{ desc, position, rest, field_desc }) |local| try std.testing.expect(metadata.contains(local));
}
