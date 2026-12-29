//! The packing of a unit image's block that a fast dev link of every format
//! writes (`patch_link.zig`, `macho/PatchLink.zig`, `coff/PatchLink.zig`):
//! the atoms the program reaches, in image order, without the ones it does
//! not, and the references between atoms fixed again where that moved them.
const std = @import("std");
const base = @import("base");
const backend = @import("backend");
const collections = @import("collections");
const fanout = @import("patch_fanout.zig");

const Allocator = std.mem.Allocator;
const UnitImage = backend.dev.UnitImage;

/// Where each atom of one image's block goes. The link places the packed
/// block page aligned.
pub const PackedBlock = struct {
    /// For each atom, its offset in the packed block, absent for an atom the
    /// link leaves out.
    atoms: []collections.OptionalU32 = &.{},
    /// The size of the packed block.
    size: u64 = 0,

    /// Lay out the atoms of `view`'s block that `reached` marks. Each run of
    /// consecutive reached atoms keeps its bytes together and lands at the
    /// first place at or past the previous run where every atom in it keeps
    /// the alignment its image offset has (the strongest the object could
    /// have required of it, at most the block's), so a run moves back by a
    /// multiple of that alignment.
    pub fn init(gpa: Allocator, view: UnitImage.View, reached: []const bool) Allocator.Error!PackedBlock {
        const starts = view.atoms();
        // One sweep writes every atom's entry, so the table needs no fill.
        const offsets = try gpa.alloc(collections.OptionalU32, starts.len);
        const block_align: u64 = view.blockAlign();
        var cursor: u64 = 0;
        var atom: usize = 0;
        while (atom < starts.len) {
            if (!reached[atom]) {
                offsets[atom] = .none;
                atom += 1;
                continue;
            }
            const first = atom;
            var run_align: u64 = 1;
            while (atom < starts.len and reached[atom]) : (atom += 1) run_align = @max(run_align, atomAlign(starts[atom], block_align));
            const old_start: u64 = starts[first];
            const old_end: u64 = view.atomRange(@intCast(atom - 1)).end;
            std.debug.assert(cursor <= old_start);
            const new_start = cursor + (old_start - cursor) % run_align;
            for (first..atom) |index| offsets[index] = .some(@intCast(new_start + (starts[index] - old_start)));
            cursor = new_start + (old_end - old_start);
        }
        return .{ .atoms = offsets, .size = cursor };
    }

    pub fn deinit(self: PackedBlock, gpa: Allocator) void {
        gpa.free(self.atoms);
    }

    /// Whether the link writes atom `atom`; an image it does not place has
    /// none.
    pub fn holds(self: PackedBlock, atom: u32) bool {
        return self.atoms.len != 0 and self.atoms[atom].get() != null;
    }

    /// How far back from its image offset the reached atom `atom` sits.
    pub fn shift(self: PackedBlock, view: UnitImage.View, atom: u32) u64 {
        return view.atoms()[atom] - self.atoms[atom].get().?;
    }

    /// Add the copies of the reached atoms' bytes, each run of them to where
    /// the packed block, at output offset `to`, puts it.
    pub fn addCopies(self: PackedBlock, gpa: Allocator, view: UnitImage.View, list: *std.ArrayList(fanout.Copy), to: u64) Allocator.Error!void {
        var atom: u32 = 0;
        while (atom < self.atoms.len) {
            const offset = self.atoms[atom].get() orelse {
                atom += 1;
                continue;
            };
            const first = view.atomRange(atom).start;
            while (atom < self.atoms.len and self.atoms[atom].get() != null) atom += 1;
            const end = view.atomRange(atom - 1).end;
            try fanout.addCopies(gpa, list, view.block()[first..end], to + offset);
        }
    }

    /// Fix the resolved references of the reached atoms among the `count`
    /// from `first` whose fields the packing changed
    /// (`UnitImage.RefKind.moved`), in `out`, the packed block's bytes, which
    /// sit at `address`. Keeping a run's alignment can put two atoms further
    /// apart than their image offsets by less than the block's alignment,
    /// which is far inside the margin code generation keeps to a branch's
    /// reach, so every field keeps reaching its target. Returns how many it
    /// fixed.
    pub fn applyRefs(self: PackedBlock, view: UnitImage.View, out: []u8, address: u64, first: u32, count: u32) u64 {
        var fixed: u64 = 0;
        for (first..first + count) |atom_index| {
            const atom: u32 = @intCast(atom_index);
            if (!self.holds(atom)) continue;
            const from_shift = self.shift(view, atom);
            for (view.atomRefs(atom)) |ref| {
                std.debug.assert(self.holds(ref.target)); // a reached atom's edges reach every atom its references name
                const kind: UnitImage.RefKind = @fromBackingInt(ref.kind);
                if (!kind.moved(from_shift, self.shift(view, ref.target))) continue;
                const offset = ref.offset - from_shift;
                const field = out[@intCast(offset)..][0..kind.width()];
                const value = @as(i64, @intCast(address + self.atoms[ref.target].get().?)) + ref.addend;
                if (!UnitImage.applyRef(field, kind, value, address + offset)) {
                    base.invariant("fast dev link invariant violated: a resolved reference no longer reaches its target", .{});
                }
                fixed += 1;
            }
        }
        return fixed;
    }
};

/// The address of the code an image's call frame site names: its block atom,
/// where the link moved it.
pub const BlockCode = struct {
    block: u64,
    code: PackedBlock,
    view: UnitImage.View,

    pub fn of(self: BlockCode, site: UnitImage.Site) u64 {
        return @intCast(@as(i64, @intCast(self.block - self.code.shift(self.view, site.target))) + site.addend);
    }
};

/// The alignment an atom at block offset `start` has: the largest power of
/// two dividing its offset, at most the block's alignment.
fn atomAlign(start: u64, block_align: u64) u64 {
    if (start == 0) return block_align;
    return @min(block_align, start & (~start +% 1));
}

/// A one-object image whose 16-byte-aligned block holds four 8-byte
/// functions at 0, 8, 16 and 24, each its own atom.
fn fourAtomImage(allocator: Allocator) UnitImage.BuildError![]align(UnitImage.alignment.toByteUnits()) u8 {
    const shf_alloc: u64 = 0x2;
    const shf_execinstr: u64 = 0x4;
    const text: [32]u8 = @splat(0x90);
    const object = try UnitImage.TestObject.encode(allocator, &.{
        .{ .name = ".text", .flags = shf_alloc | shf_execinstr, .bytes = &text, .addralign = 16 },
    }, &.{
        .{ .name = "a", .section = 1, .value = 0, .size = 8, .global = true, .func = true },
        .{ .name = "b", .section = 1, .value = 8, .size = 8, .func = true },
        .{ .name = "c", .section = 1, .value = 16, .size = 8, .func = true },
        .{ .name = "d", .section = 1, .value = 24, .size = 8, .func = true },
    }, &.{});
    defer allocator.free(object);
    return UnitImage.build(allocator, &.{object}, .{ .keep_debug = false, .atoms = .{ .symbols = .{ .edges = &.{}, .data_starts = &.{} } } });
}

test "compaction packs runs of reached atoms and keeps each run's alignment" {
    const allocator = std.testing.allocator;
    const image = try fourAtomImage(allocator);
    defer allocator.free(image);
    const view = try UnitImage.View.init(image);
    try std.testing.expectEqual(@as(u32, 16), view.blockAlign());
    // c is 16-aligned, so the run c,d cannot move back by the 8 bytes b
    // leaves; the block keeps its size.
    const held = try PackedBlock.init(allocator, view, &.{ true, false, true, true });
    defer held.deinit(allocator);
    try std.testing.expectEqualSlices(collections.OptionalU32, &.{ .some(0), .none, .some(16), .some(24) }, held.atoms);
    try std.testing.expectEqual(@as(u64, 32), held.size);
    // A run whose atoms are all 8-aligned moves back by 8.
    const moved = try PackedBlock.init(allocator, view, &.{ false, true, false, true });
    defer moved.deinit(allocator);
    try std.testing.expectEqualSlices(collections.OptionalU32, &.{ .none, .some(0), .none, .some(8) }, moved.atoms);
    try std.testing.expectEqual(@as(u64, 16), moved.size);
    // The 16-aligned atom inside a run pins the whole run.
    const pinned = try PackedBlock.init(allocator, view, &.{ false, true, true, false });
    defer pinned.deinit(allocator);
    try std.testing.expectEqualSlices(collections.OptionalU32, &.{ .none, .some(8), .some(16), .none }, pinned.atoms);
    try std.testing.expectEqual(@as(u64, 24), pinned.size);
    // A run moves back by a multiple of its alignment.
    const by_sixteen = try PackedBlock.init(allocator, view, &.{ false, false, true, true });
    defer by_sixteen.deinit(allocator);
    try std.testing.expectEqualSlices(collections.OptionalU32, &.{ .none, .none, .some(0), .some(8) }, by_sixteen.atoms);
    try std.testing.expectEqual(@as(u64, 16), by_sixteen.size);
}
