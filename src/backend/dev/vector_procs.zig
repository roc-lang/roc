//! Which procedures hold a SIMD vector value. arm32 has no SIMD code yet,
//! so it compiles each of these procedures to a trap and refuses a program
//! that reaches one (`error.UnsupportedSimd`, design.md "arm32 Limits").
//!
//! A procedure holds a vector when one of its locals is a vector or holds
//! one in place: a field of a struct, a payload of a tag union, or a
//! capture of a closure. A vector behind a pointer (a box or a list) is
//! not counted: only the code that loads it into a local touches its
//! lanes, and that local is counted.
const std = @import("std");
const layout = @import("layout");
const lir = @import("lir");
const GuardedList = @import("collections").GuardedList;
const Allocator = std.mem.Allocator;
const LirStore = lir.LirStore;
const LirProcSpec = lir.LirProcSpec;

/// One bit per entry of `proc_specs`, set when that procedure holds a
/// vector. `LirProcSpec.frame_locals` lists every local of a procedure.
pub fn find(
    allocator: Allocator,
    store: *const LirStore,
    layout_store: *const layout.Store,
    proc_specs: []const LirProcSpec,
) Allocator.Error!std.DynamicBitSetUnmanaged {
    var result = try std.DynamicBitSetUnmanaged.initEmpty(allocator, proc_specs.len);
    errdefer result.deinit(allocator);
    var walk: LayoutWalk = .{ .layout_store = layout_store };
    defer walk.memo.deinit(allocator);
    for (proc_specs, 0..) |proc, index| {
        const locals = store.getLocalSpan(proc.frame_locals);
        for (0..locals.len) |i| {
            if (try walk.holdsVector(allocator, store.localLayout(GuardedList.at(locals, i)))) {
                result.set(index);
                break;
            }
        }
    }
    return result;
}

/// Whether a layout is or holds a vector in place, with each composite
/// layout's answer kept, since locals share layouts.
const LayoutWalk = struct {
    layout_store: *const layout.Store,
    memo: std.AutoHashMapUnmanaged(layout.Idx, bool) = .empty,

    fn holdsVector(self: *LayoutWalk, allocator: Allocator, idx: layout.Idx) Allocator.Error!bool {
        const l = self.layout_store.getLayout(idx);
        switch (l.tag) {
            .scalar => return l.getScalar().tag == .vector,
            .struct_, .tag_union, .closure => {},
            // Behind a pointer, or holding no bytes.
            .list, .list_of_zst, .box, .box_of_zst, .erased_callable, .ptr, .zst, .hole, .dynamic => return false,
        }
        if (self.memo.get(idx)) |known| return known;
        const holds = switch (l.tag) {
            .struct_ => holds: {
                const fields = self.layout_store.getStructInfo(l).fields;
                for (0..fields.len) |i| {
                    if (try self.holdsVector(allocator, fields.get(@intCast(i)).layout)) break :holds true;
                }
                break :holds false;
            },
            .tag_union => holds: {
                const variants = self.layout_store.getTagUnionInfo(l).variants;
                for (0..variants.len) |i| {
                    if (try self.holdsVector(allocator, variants.get(@intCast(i)).payload_layout)) break :holds true;
                }
                break :holds false;
            },
            .closure => try self.holdsVector(allocator, l.getClosure().captures_layout_idx),
            // The switch above returned for every other tag.
            .scalar, .list, .list_of_zst, .box, .box_of_zst, .erased_callable, .ptr, .zst, .hole, .dynamic => unreachable, // the first switch returned for these tags
        };
        try self.memo.put(allocator, idx, holds);
        return holds;
    }
};

const testing = std.testing;

fn addTestLocal(store: *LirStore, layout_idx: layout.Idx) Allocator.Error!lir.LIR.LocalId {
    return try store.addLocal(.{ .layout_idx = layout_idx });
}

test "a procedure holds a vector through a local, a field, a payload or a capture, never through a pointer" {
    const allocator = testing.allocator;
    var store = LirStore.init(allocator);
    defer store.deinit();
    var layout_store = try layout.Store.init(allocator, .u32);
    defer layout_store.deinit();

    const vector = layout.Idx.u8x16;
    const in_struct = try layout_store.putRecord(&.{ layout_store.getLayout(.u32), layout_store.getLayout(vector) });
    const in_union = try layout_store.putTagUnion(&.{ .zst, in_struct });
    const in_closure = try layout_store.insertLayout(layout.Layout.closure(in_struct));
    const boxed = try layout_store.insertBox(vector);
    const listed = try layout_store.insertList(vector);
    const plain = try layout_store.putRecord(&.{ layout_store.getLayout(.u32), layout_store.getLayout(.u64) });
    const plain_closure = try layout_store.insertLayout(layout.Layout.closure(plain));

    const cases = [_]struct { local: layout.Idx, holds: bool }{
        .{ .local = vector, .holds = true },
        .{ .local = in_struct, .holds = true },
        .{ .local = in_union, .holds = true },
        .{ .local = in_closure, .holds = true },
        .{ .local = boxed, .holds = false },
        .{ .local = listed, .holds = false },
        .{ .local = plain, .holds = false },
        .{ .local = plain_closure, .holds = false },
    };
    var procs: [cases.len]LirProcSpec = undefined;
    for (cases, &procs) |case, *proc| {
        const other = try addTestLocal(&store, .u32);
        const local = try addTestLocal(&store, case.local);
        proc.* = .{
            .name = store.freshSyntheticSymbol(),
            .identity = lir.LIR.ProcIdentity.forTest(1),
            .args = lir.LIR.LocalSpan.empty(),
            .frame_locals = try store.addLocalSpan(&.{ other, local }),
            .body = .none,
            .ret_layout = .u32,
        };
    }
    var found = try find(allocator, &store, &layout_store, &procs);
    defer found.deinit(allocator);
    for (cases, 0..) |case, index| try testing.expectEqual(case.holds, found.isSet(index));
}
