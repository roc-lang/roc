//! The call frame information a link of unit images writes
//! (`backend.dev.UnitImage`): each placed image's `.eh_frame` records
//! (`UnitImage.View.ehFrame`) without the FDEs of the code the link leaves
//! out, and the binary-search table over every FDE that an `.eh_frame_hdr`
//! section holds, which unwinders find through `PT_GNU_EH_FRAME` on ELF.
//!
//! An image's records are in the one form unit images carry
//! (`eh_frame.normalize`): every FDE's address is a 4-byte PC-relative
//! field and a site into the image's block, which names the atom holding
//! the FDE's code. A link keeps the FDEs of the atoms it places and the CIEs
//! they use, packed in order, and moves each kept FDE's CIE pointer to its
//! CIE's new place; the sites in kept records are then filled like any
//! other, at their records' new offsets (`ImageRecords.map`).
const std = @import("std");
const backend = @import("backend");

const Allocator = std.mem.Allocator;
const UnitImage = backend.dev.UnitImage;
const eh_frame = backend.dev.object.eh_frame;

/// The records of one image's call frame information a link keeps.
pub const ImageRecords = struct {
    /// The kept records in order.
    kept: []const Kept = &.{},
    /// The bytes they take in the output.
    size: u32 = 0,

    pub const Kept = struct {
        /// Offset of the record in the image's call frame information.
        in: u32,
        /// Offset of the record in the image's part of the output.
        out: u32,
        size: u32,
        /// An FDE's CIE, as an offset in the image's call frame information.
        cie_in: ?u32,
    };

    /// The FDEs among the kept records.
    pub fn fdeCount(self: ImageRecords) u64 {
        var count: u64 = 0;
        for (self.kept) |record| count += @intFromBool(record.cie_in != null);
        return count;
    }

    pub fn deinit(self: *ImageRecords, gpa: Allocator) void {
        gpa.free(self.kept);
        self.* = undefined;
    }

    /// Choose the records of `view`'s call frame information that describe
    /// code the link places: the FDEs whose code is in an atom
    /// `atoms_reached` marks, and the CIEs those use. Normalized records
    /// need no parsing beyond their lengths and CIE pointers, and each
    /// FDE's address field is the next of the image's call frame sites
    /// (`View.ehFrameSites`), which names the atom holding its code.
    pub fn plan(gpa: Allocator, view: UnitImage.View, atoms_reached: []const bool) Allocator.Error!ImageRecords {
        const bytes = view.ehFrame();
        if (bytes.len == 0) return .{};
        const fde_sites = view.ehFrameSites();
        var kept: std.ArrayList(Kept) = .empty;
        errdefer kept.deinit(gpa);
        // The CIEs kept FDEs use, by offset; an image has a few.
        var used_cies: std.ArrayList(u32) = .empty;
        defer used_cies.deinit(gpa);
        var site_at: usize = 0;
        var at: u32 = 0;
        while (at < bytes.len) {
            const length = std.mem.readInt(u32, bytes[at..][0..4], .little);
            std.debug.assert(length != 0 and length != 0xffff_ffff); // images hold only normalized call frame information, which has no terminator
            const size = 4 + length;
            const cie_pointer = std.mem.readInt(u32, bytes[at + 4 ..][0..4], .little);
            if (cie_pointer == 0) {
                try kept.append(gpa, .{ .in = at, .out = 0, .size = size, .cie_in = null });
            } else {
                const site = fde_sites[site_at];
                site_at += 1;
                std.debug.assert(site.offset == at + eh_frame.fde_pc_begin_offset and site.target_region == @backingInt(UnitImage.Region.block)); // an image's FDEs name only its own code
                if (atoms_reached[site.target]) {
                    const cie_in = at + 4 - cie_pointer;
                    if (std.mem.findScalar(u32, used_cies.items, cie_in) == null) try used_cies.append(gpa, cie_in);
                    try kept.append(gpa, .{ .in = at, .out = 0, .size = size, .cie_in = cie_in });
                }
            }
            at += size;
        }
        std.debug.assert(site_at == fde_sites.len);
        // Drop the CIEs no kept FDE uses, then lay the rest out in order.
        var count: usize = 0;
        var out: u32 = 0;
        for (kept.items) |record| {
            if (record.cie_in == null and std.mem.findScalar(u32, used_cies.items, record.in) == null) continue;
            kept.items[count] = record;
            kept.items[count].out = out;
            out += record.size;
            count += 1;
        }
        kept.shrinkRetainingCapacity(count);
        return .{ .kept = try kept.toOwnedSlice(gpa), .size = out };
    }

    /// The offset in the image's part of the output of `offset` in its call
    /// frame information, or null when its record is dropped.
    pub fn map(self: ImageRecords, offset: u64) ?u64 {
        var low: usize = 0;
        var high: usize = self.kept.len;
        while (low < high) {
            const mid = low + (high - low) / 2;
            const record = self.kept[mid];
            if (offset < record.in) {
                high = mid;
            } else if (offset >= record.in + record.size) {
                low = mid + 1;
            } else return record.out + (offset - record.in);
        }
        return null;
    }

    /// Copy the kept records of `view`'s call frame information to `out`,
    /// the image's part of the output, each FDE pointing at its CIE's new
    /// place. The address fields are left for the image's sites.
    pub fn write(self: ImageRecords, view: UnitImage.View, out: []u8) void {
        const bytes = view.ehFrame();
        for (self.kept) |record| {
            @memcpy(out[record.out..][0..record.size], bytes[record.in..][0..record.size]);
            const cie_in = record.cie_in orelse continue;
            const cie_out = self.map(cie_in).?;
            std.mem.writeInt(u32, out[record.out + 4 ..][0..4], record.out + 4 - @as(u32, @intCast(cie_out)), .little);
        }
    }
};

/// `.eh_frame_hdr`'s pointer encodings: the section pointer PC-relative,
/// the count a plain word, the table relative to the header's start.
const hdr_version = 1;
const DW_EH_PE_udata4: u8 = 0x03;
const DW_EH_PE_sdata4: u8 = 0x0b;
const DW_EH_PE_pcrel: u8 = 0x10;
const DW_EH_PE_datarel: u8 = 0x30;

/// The record ending a call frame information section.
pub const terminator = [4]u8{ 0, 0, 0, 0 };

/// The length of the records of `bytes`, a linked call frame information
/// section: up to its terminator, or all of it when it has none.
pub fn recordsEnd(bytes: []const u8) usize {
    var it: eh_frame.Iterator = .{ .bytes = bytes };
    var end: usize = 0;
    while (true) {
        const next = it.next() catch unreachable; // the prelink checked the host's records (`host_prelink.finish`)
        const record = next orelse break;
        end = record.offset + record.size;
    }
    return end;
}

/// The size of an `.eh_frame_hdr` indexing `fde_count` FDEs.
pub fn headerSize(fde_count: u64) u64 {
    return 12 + 8 * fde_count;
}

/// The FDEs of `bytes`, a call frame information section ending with a
/// terminator or at its end, which a link writes.
pub fn fdeCount(bytes: []const u8) u64 {
    var count: u64 = 0;
    var it: eh_frame.Iterator = .{ .bytes = bytes };
    while (true) {
        const next = it.next() catch unreachable; // a link writes this section itself
        const record = next orelse break;
        count += @intFromBool(record.kind == .fde);
    }
    return count;
}

/// Why an `.eh_frame_hdr` cannot index a section.
pub const HeaderError = error{
    /// The table's 32-bit fields cannot reach an FDE or its code.
    HeaderOutOfRange,
};

/// Write into `out` (`headerSize` bytes) the `.eh_frame_hdr` at `hdr_vaddr`
/// for `section`, the call frame information at `section_vaddr`: its
/// address, then every FDE's code address and the FDE's own address,
/// sorted by code address, as unwinders binary-search it.
pub fn writeHeader(gpa: Allocator, section: []const u8, section_vaddr: u64, out: []u8, hdr_vaddr: u64) (Allocator.Error || HeaderError)!void {
    const Entry = struct { pc: u64, fde: u64 };
    var entries: std.ArrayList(Entry) = .empty;
    defer entries.deinit(gpa);
    var it: eh_frame.Iterator = .{ .bytes = section };
    while (true) {
        const next = it.next() catch unreachable; // a link writes this section itself
        const record = next orelse break;
        const fde = switch (record.kind) {
            .cie => continue,
            .fde => |fde| fde,
        };
        const pc = eh_frame.pointerTarget(section, section_vaddr, fde.pc_begin) catch unreachable; // a link writes only PC-relative and absolute addresses
        try entries.append(gpa, .{ .pc = pc, .fde = section_vaddr + record.offset });
    }
    std.debug.assert(out.len == headerSize(entries.items.len));
    std.mem.sort(Entry, entries.items, {}, struct {
        fn lessThan(_: void, a: Entry, b: Entry) bool {
            return a.pc < b.pc;
        }
    }.lessThan);
    out[0] = hdr_version;
    out[1] = DW_EH_PE_pcrel | DW_EH_PE_sdata4;
    out[2] = DW_EH_PE_udata4;
    out[3] = DW_EH_PE_datarel | DW_EH_PE_sdata4;
    std.mem.writeInt(i32, out[4..8], try distance(section_vaddr, hdr_vaddr + 4), .little);
    std.mem.writeInt(u32, out[8..12], std.math.cast(u32, entries.items.len) orelse return error.HeaderOutOfRange, .little);
    for (entries.items, 0..) |entry, index| {
        const at = out[12 + 8 * index ..][0..8];
        std.mem.writeInt(i32, at[0..4], try distance(entry.pc, hdr_vaddr), .little);
        std.mem.writeInt(i32, at[4..8], try distance(entry.fde, hdr_vaddr), .little);
    }
}

fn distance(to: u64, from: u64) HeaderError!i32 {
    return std.math.cast(i32, @as(i64, @bitCast(to -% from))) orelse error.HeaderOutOfRange;
}
