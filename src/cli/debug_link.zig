//! The debug information a link of unit images writes
//! (`backend.dev.UnitImage`): each placed image's DWARF without the parts
//! that describe procedures the link leaves out.
//!
//! An image's line and info regions are one unit each, divided into pieces
//! (`UnitImage.DebugPiece`): a line sequence and a subprogram entry per
//! procedure, each holding its procedure's address once. A link keeps the
//! pieces of the atoms it places, fills each one's address with where its
//! atom landed, and gives the unit the range and the lengths of what it
//! kept, all as it copies them (`ImageDebug.write`). An image none of whose
//! procedures the link places contributes nothing.
const std = @import("std");
const backend = @import("backend");

const UnitImage = backend.dev.UnitImage;

/// The debug regions in the order links index them (`slotOf`).
pub const regions = [_]UnitImage.Region{ .debug_abbrev, .debug_info, .debug_line };

/// The position in `regions` of a debug region.
pub fn slotOf(region: UnitImage.Region) usize {
    return switch (region) {
        .debug_abbrev => 0,
        .debug_info => 1,
        .debug_line => 2,
        .block, .data, .bss, .pdata, .xdata, .eh_frame => unreachable, // only debug regions have a slot
    };
}

/// The bytes one placed image contributes to each output debug section, by
/// slot.
pub const ImageDebug = struct {
    sizes: [regions.len]u32 = @splat(0),

    /// Measure what a link placing the atoms `atoms_reached` marks keeps of
    /// `view`'s debug information.
    pub fn plan(view: UnitImage.View, atoms_reached: []const bool) ImageDebug {
        const abbrev: u32 = @intCast(view.debugAbbrev().len);
        const info: u32 = @intCast(view.debugInfo().len);
        const line: u32 = @intCast(view.debugLine().len);
        if (!view.debugDivided()) return .{ .sizes = .{ abbrev, info, line } };
        const info_pieces = view.debugPieces(.info);
        const left_out = leftOut(info_pieces, atoms_reached);
        if (left_out.count == info_pieces.len) return .{};
        return .{ .sizes = .{ abbrev, info - left_out.bytes, line - leftOut(view.debugPieces(.line), atoms_reached).bytes } };
    }

    fn leftOut(pieces: []const UnitImage.DebugPiece, atoms_reached: []const bool) struct { count: usize, bytes: u32 } {
        var count: usize = 0;
        var bytes: u32 = 0;
        for (pieces) |piece| {
            if (atoms_reached[piece.atom]) continue;
            count += 1;
            bytes += piece.size;
        }
        return .{ .count = count, .bytes = bytes };
    }

    /// Whether the image contributes no debug information, so none of its
    /// debug sites has a field in the output.
    pub fn isEmpty(self: ImageDebug) bool {
        return self.sizes[0] == 0 and self.sizes[1] == 0 and self.sizes[2] == 0;
    }

    /// Copy what the link keeps of `view`'s debug information to `out`, the
    /// image's part of each output debug section. `code.atomAddress(atom)`
    /// is the address of a placed atom. Offsets into other debug sections
    /// stay sites of the image (`UnitImage.View.sites`), all before the
    /// first piece, so they keep their offsets.
    pub fn write(self: ImageDebug, view: UnitImage.View, atoms_reached: []const bool, out: [regions.len][]u8, code: anytype) void {
        for (out, self.sizes) |bytes, size| std.debug.assert(bytes.len == size);
        if (self.isEmpty()) return;
        @memcpy(out[0], view.debugAbbrev());
        if (!view.debugDivided()) {
            @memcpy(out[1], view.debugInfo());
            @memcpy(out[2], view.debugLine());
            return;
        }
        const info = out[1];
        const range = writeUnit(info, view.debugInfo(), view.debugPieces(.info), atoms_reached, code, true);
        const unit_range = info[view.header.debug_unit_range..][0..16];
        std.mem.writeInt(u64, unit_range[0..8], range.start, .little);
        std.mem.writeInt(u64, unit_range[8..16], range.end - range.start, .little);
        _ = writeUnit(out[2], view.debugLine(), view.debugPieces(.line), atoms_reached, code, false);
    }

    /// The addresses from the first kept procedure's code to the last's.
    const Range = struct { start: u64 = std.math.maxInt(u64), end: u64 = 0 };

    /// Copy the unit `bytes` to `out` without the pieces the link leaves
    /// out, and state its new length. The range covers the kept procedures
    /// when the pieces are subprogram entries, which state their sizes.
    fn writeUnit(out: []u8, bytes: []const u8, pieces: []const UnitImage.DebugPiece, atoms_reached: []const bool, code: anytype, subprograms: bool) Range {
        const pieces_start: usize = if (pieces.len != 0) pieces[0].offset else bytes.len;
        const pieces_end: usize = if (pieces.len != 0) pieces[pieces.len - 1].offset + pieces[pieces.len - 1].size else bytes.len;
        @memcpy(out[0..pieces_start], bytes[0..pieces_start]);
        var at = pieces_start;
        var range: Range = .{};
        for (pieces) |piece| {
            if (!atoms_reached[piece.atom]) continue;
            const to = out[at..][0..piece.size];
            @memcpy(to, bytes[piece.offset..][0..piece.size]);
            at += piece.size;
            const address: u64 = code.atomAddress(piece.atom) + piece.atom_offset;
            const field = to[piece.address_field..];
            std.mem.writeInt(u64, field[0..8], address, .little);
            if (!subprograms) continue;
            range.start = @min(range.start, address);
            range.end = @max(range.end, address + std.mem.readInt(u64, field[8..16], .little));
        }
        @memcpy(out[at..], bytes[pieces_end..]);
        std.mem.writeInt(u32, out[0..4], @intCast(out.len - 4), .little);
        return range;
    }
};

/// The code of an image a link placed whole, at `block`.
pub const WholeBlock = struct {
    view: UnitImage.View,
    block: u64,

    pub fn atomAddress(self: WholeBlock, atom: u32) u64 {
        return self.block + self.view.atoms()[atom];
    }
};

/// The addresses of the test's atoms.
const TestCode = struct {
    addresses: []const u64,

    pub fn atomAddress(self: TestCode, atom: u32) u64 {
        return self.addresses[atom];
    }
};

test "a link keeps the debug information of the procedures it places" {
    const allocator = std.testing.allocator;
    const Dwarf = backend.dev.Dwarf;
    const base = @import("base");
    const shf_alloc: u64 = 0x2;
    const shf_execinstr: u64 = 0x4;
    // Three procedures at 0, 16 and 32, each with a statement at its start.
    const text: [48]u8 = @splat(0x90);
    var entries: [3]backend.dev.LirCodeGenMod.LineEntry = undefined;
    var procs: [3]Dwarf.ProcEntry = undefined;
    for (&entries, &procs, [_][]const u8{ "a", "b", "c" }, 0..) |*entry, *proc, name, index| {
        const loc: base.SourceLoc = .{ .file = .some(0), .line = @intCast(index + 1), .column = 1 };
        entry.* = .{ .offset = @intCast(index * 16), .loc = loc, .region = base.Region.zero() };
        proc.* = .{ .name = name, .code_start = index * 16, .code_size = 16, .loc = loc };
    }
    var dwarf = try Dwarf.build(allocator, "roc test", .eight, &.{"main"}, &entries, &procs, text.len);
    defer dwarf.deinit(allocator);
    const object = try UnitImage.TestObject.encode(allocator, &.{
        .{ .name = ".text", .flags = shf_alloc | shf_execinstr, .bytes = &text, .addralign = 16 },
        .{ .name = ".debug_line", .flags = 0, .bytes = dwarf.debug_line, .addralign = 1 },
        .{ .name = ".debug_abbrev", .flags = 0, .bytes = dwarf.debug_abbrev, .addralign = 1 },
        .{ .name = ".debug_info", .flags = 0, .bytes = dwarf.debug_info, .addralign = 1 },
    }, &.{
        .{ .name = "a", .section = 1, .value = 0, .size = 16, .global = true, .func = true },
        .{ .name = "b", .section = 1, .value = 16, .size = 16, .func = true },
        .{ .name = "c", .section = 1, .value = 32, .size = 16, .func = true },
    }, &.{});
    defer allocator.free(object);
    const image = try UnitImage.build(allocator, &.{object}, .{
        .keep_debug = true,
        .atoms = .{ .symbols = .{ .edges = &.{}, .data_starts = &.{} } },
        .debug_pieces = dwarf.pieces(),
    });
    defer allocator.free(image);
    const view = try UnitImage.View.init(image);

    // The first procedure is left out, and the others moved together.
    const reached = [_]bool{ false, true, true };
    const code: TestCode = .{ .addresses = &.{ 0, 0x4000, 0x4010 } };
    const kept = ImageDebug.plan(view, &reached);
    var buffers: [regions.len][]u8 = undefined;
    for (&buffers, kept.sizes) |*buffer, size| buffer.* = try allocator.alloc(u8, size);
    defer for (buffers) |buffer| allocator.free(buffer);
    kept.write(view, &reached, buffers, code);

    try std.testing.expectEqualSlices(u8, dwarf.debug_abbrev, buffers[0]);
    // The unit spans the two procedures placed.
    const info = buffers[1];
    try std.testing.expectEqual(info.len - 4, std.mem.readInt(u32, info[0..4], .little));
    try std.testing.expectEqual(@as(u64, 0x4000), std.mem.readInt(u64, info[dwarf.unit_range..][0..8], .little));
    try std.testing.expectEqual(@as(u64, 0x20), std.mem.readInt(u64, info[dwarf.unit_range + 8 ..][0..8], .little));
    // Their entries follow the unit's, then the null entry.
    const entries_start = dwarf.info_pieces[0].offset;
    const entry_size = dwarf.info_pieces[0].size;
    try std.testing.expectEqual(entries_start + 2 * entry_size + 1, info.len);
    for ([_][]const u8{ "b", "c" }, [_]u64{ 0x4000, 0x4010 }, 0..) |name, address, index| {
        const entry = info[entries_start + index * entry_size ..][0..entry_size];
        try std.testing.expectEqualStrings(name, std.mem.sliceTo(entry[1..], 0));
        try std.testing.expectEqual(address, std.mem.readInt(u64, entry[dwarf.info_pieces[0].address_field..][0..8], .little));
    }
    try std.testing.expectEqual(@as(u8, 0), info[info.len - 1]);
    // Each keeps its line sequence, at its own address.
    const line = buffers[2];
    try std.testing.expectEqual(line.len - 4, std.mem.readInt(u32, line[0..4], .little));
    var at: usize = dwarf.line_pieces[0].offset;
    for (dwarf.line_pieces[1..], [_]u64{ 0x4000, 0x4010 }) |piece, address| {
        const sequence = line[at..][0..piece.size];
        try std.testing.expectEqual(address, std.mem.readInt(u64, sequence[piece.address_field..][0..8], .little));
        try std.testing.expectEqualSlices(u8, dwarf.debug_line[piece.offset + piece.address_field + 8 ..][0 .. piece.size - piece.address_field - 8], sequence[piece.address_field + 8 ..]);
        at += piece.size;
    }
    try std.testing.expectEqual(line.len, at);

    // An image with no procedure placed describes nothing.
    const none = ImageDebug.plan(view, &.{ false, false, false });
    try std.testing.expect(none.isEmpty());
}
