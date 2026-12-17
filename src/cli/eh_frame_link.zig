//! The call frame information a link of unit images writes
//! (`backend.dev.UnitImage`): each placed image's `.eh_frame` records
//! (`UnitImage.View.ehFrame`) without the FDEs of the code the link leaves
//! out, and the binary-search table over every FDE that an `.eh_frame_hdr`
//! section holds, which unwinders find through `PT_GNU_EH_FRAME` on ELF.
//!
//! An image's records are in the one form unit images carry
//! (`eh_frame.normalize`): every FDE's address is a 4-byte PC-relative
//! field and a site into the image's block (`View.ehFrameSites`), which
//! names the atom holding the FDE's code. A link keeps the FDEs of the
//! atoms it places and the CIEs they use, packed in order, moves each kept
//! FDE's CIE pointer to its CIE's new place and fills its address field,
//! all as it copies the records (`ImageRecords.write`). What it learns of
//! each FDE there is all the table needs (`PlacedFde`), so no link reads
//! back the records it wrote.
const std = @import("std");
const base = @import("base");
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
    /// The FDEs among them.
    fde_count: u32 = 0,

    pub const Kept = struct {
        /// Offset of the record in the image's call frame information.
        in: u32,
        /// Offset of the record in the image's part of the output.
        out: u32,
        size: u32,
        /// What an FDE needs written; null for a CIE.
        fde: ?KeptFde,
    };

    /// An FDE's CIE and address field.
    pub const KeptFde = struct {
        /// The CIE's offset in the image's part of the output.
        cie_out: u32,
        /// The address field's site, an index into `View.ehFrameSites`.
        site: u32,
    };

    /// The offset in the image's part of the output of its last kept FDE.
    pub fn lastFdeOut(self: ImageRecords) ?u32 {
        var at = self.kept.len;
        while (at > 0) {
            at -= 1;
            if (self.kept[at].fde != null) return self.kept[at].out;
        }
        return null;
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
        // Every record, with each kept FDE's CIE as an offset in `bytes`
        // until the CIEs are laid out.
        var kept: std.ArrayList(Kept) = .empty;
        errdefer kept.deinit(gpa);
        try kept.ensureTotalCapacity(gpa, fde_sites.len + 1);
        // The CIEs kept FDEs use, by offset in `bytes`; an image has a few,
        // and an FDE mostly uses the previous one's.
        var used_cies: std.ArrayList(u32) = .empty;
        defer used_cies.deinit(gpa);
        var last_cie_in: ?u32 = null;
        var site_at: u32 = 0;
        var at: u32 = 0;
        while (at < bytes.len) {
            const length = std.mem.readInt(u32, bytes[at..][0..4], .little);
            std.debug.assert(length != 0 and length != 0xffff_ffff); // images hold only normalized call frame information, which has no terminator
            const size = 4 + length;
            const cie_pointer = std.mem.readInt(u32, bytes[at + 4 ..][0..4], .little);
            if (cie_pointer == 0) {
                try kept.append(gpa, .{ .in = at, .out = 0, .size = size, .fde = null });
            } else {
                const site = fde_sites[site_at];
                std.debug.assert(site.offset == at + eh_frame.fde_pc_begin_offset and site.target_region == @backingInt(UnitImage.Region.block)); // an image's FDEs name only its own code
                if (atoms_reached[site.target]) {
                    const cie_in = at + 4 - cie_pointer;
                    if (last_cie_in != cie_in) {
                        if (std.mem.findScalar(u32, used_cies.items, cie_in) == null) try used_cies.append(gpa, cie_in);
                        last_cie_in = cie_in;
                    }
                    try kept.append(gpa, .{ .in = at, .out = 0, .size = size, .fde = .{ .cie_out = cie_in, .site = site_at } });
                }
                site_at += 1;
            }
            at += size;
        }
        std.debug.assert(site_at == fde_sites.len);
        // Drop the CIEs no kept FDE uses and lay the rest out in order; a
        // CIE precedes every FDE that uses it.
        const cie_outs = try gpa.alloc(u32, used_cies.items.len);
        defer gpa.free(cie_outs);
        var count: usize = 0;
        var fde_count: u32 = 0;
        var out: u32 = 0;
        var last_cie: struct { in: u32, out: u32 } = .{ .in = std.math.maxInt(u32), .out = 0 };
        for (kept.items) |record| {
            var placed = record;
            placed.out = out;
            if (placed.fde) |*fde| {
                if (fde.cie_out != last_cie.in) {
                    const cie = std.mem.findScalar(u32, used_cies.items, fde.cie_out).?; // every kept FDE's CIE was recorded above
                    last_cie = .{ .in = fde.cie_out, .out = cie_outs[cie] };
                }
                fde.cie_out = last_cie.out;
                fde_count += 1;
            } else {
                const cie = std.mem.findScalar(u32, used_cies.items, record.in) orelse continue;
                cie_outs[cie] = out;
            }
            kept.items[count] = placed;
            out += record.size;
            count += 1;
        }
        kept.shrinkRetainingCapacity(count);
        return .{ .kept = try kept.toOwnedSlice(gpa), .size = out, .fde_count = fde_count };
    }

    /// Copy the kept records of `view`'s call frame information to `out`,
    /// the image's part of the output at `out_address`, each FDE pointing
    /// at its CIE's new place and its address field holding the address
    /// `code.of(site)` gives its site. `placed`, when given (`fde_count`
    /// entries), gets each kept FDE, in order.
    pub fn write(self: ImageRecords, view: UnitImage.View, out: []u8, out_address: u64, code: anytype, placed: ?[]PlacedFde) void {
        if (placed) |all| std.debug.assert(all.len == self.fde_count);
        const bytes = view.ehFrame();
        const fde_sites = view.ehFrameSites();
        var fde_at: usize = 0;
        for (self.kept) |record| {
            const to = out[record.out..][0..record.size];
            @memcpy(to, bytes[record.in..][0..record.size]);
            const fde = record.fde orelse continue;
            std.mem.writeInt(u32, to[4..8], record.out + 4 - fde.cie_out, .little);
            const site = fde_sites[fde.site];
            const address = code.of(site);
            const field_address = out_address + record.out + eh_frame.fde_pc_begin_offset;
            if (!UnitImage.applySite(to[eh_frame.fde_pc_begin_offset..][0..4], @fromBackingInt(site.kind), @intCast(address), field_address)) {
                base.invariant("unwind table link invariant violated: an FDE's code is not within 32 bits of it", .{});
            }
            const all = placed orelse continue;
            all[fde_at] = .{
                .code = address,
                .code_size = std.mem.readInt(u32, to[eh_frame.fde_pc_begin_offset + 4 ..][0..4], .little),
                .record = out_address + record.out,
            };
            fde_at += 1;
        }
    }
};

/// A kept FDE as a link placed it.
pub const PlacedFde = struct {
    /// The address of the first instruction it describes.
    code: u64,
    /// How many bytes of code it describes.
    code_size: u32,
    /// The address of the record.
    record: u64,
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
/// section: up to its terminator, or all of it when it has none. Null when
/// a record's length runs past the section or is 64-bit DWARF's escape.
pub fn recordsEnd(bytes: []const u8) ?usize {
    var at: usize = 0;
    while (at + 4 <= bytes.len) {
        const length = std.mem.readInt(u32, bytes[at..][0..4], .little);
        if (length == 0) return at;
        if (length == 0xffff_ffff or length > bytes.len - at - 4) return null;
        at += 4 + length;
    }
    return if (at == bytes.len) at else null;
}

/// The size of an `.eh_frame_hdr` indexing `fde_count` FDEs.
pub fn headerSize(fde_count: u64) u64 {
    return 12 + 8 * fde_count;
}

/// An FDE of a host's call frame information, as the prelink records it
/// for every link of the host to index (`hostIndex`).
pub const HostFde = extern struct {
    /// The address of the first instruction it describes; host code never
    /// moves.
    code: u64,
    /// The record's offset in the host's records.
    record: u64,
};

/// What every link of a host needs of its call frame records, found in
/// one walk over them: the pointers a move rewrites and the FDEs by code
/// address.
pub const HostRecords = struct {
    moves: []eh_frame.MovedField,
    index: []HostFde,

    pub fn deinit(self: *HostRecords, gpa: Allocator) void {
        gpa.free(self.moves);
        gpa.free(self.index);
        self.* = undefined;
    }

    /// Read `bytes`, a host's call frame records at `section_address`.
    pub fn read(gpa: Allocator, bytes: []const u8, section_address: u64) (eh_frame.ReadError || Allocator.Error)!HostRecords {
        var moves: std.ArrayList(eh_frame.MovedField) = .empty;
        errdefer moves.deinit(gpa);
        var fdes: std.ArrayList(HostFde) = .empty;
        errdefer fdes.deinit(gpa);
        var it: eh_frame.Iterator = .{ .bytes = bytes };
        while (try it.next()) |record| {
            switch (record.kind) {
                .cie => |cie| if (cie.personality) |ptr| try eh_frame.appendMovedField(gpa, &moves, ptr),
                .fde => |fde| {
                    try eh_frame.appendMovedField(gpa, &moves, fde.pc_begin);
                    if (fde.lsda) |ptr| try eh_frame.appendMovedField(gpa, &moves, ptr);
                    try fdes.append(gpa, .{ .code = try eh_frame.pointerTarget(bytes, section_address, fde.pc_begin), .record = record.offset });
                },
            }
        }
        std.sort.pdq(HostFde, fdes.items, {}, struct {
            fn lessThan(_: void, a: HostFde, b: HostFde) bool {
                return a.code < b.code;
            }
        }.lessThan);
        const owned_moves = try moves.toOwnedSlice(gpa);
        errdefer gpa.free(owned_moves);
        return .{ .moves = owned_moves, .index = try fdes.toOwnedSlice(gpa) };
    }
};

/// Why an `.eh_frame_hdr` cannot index a section.
pub const HeaderError = error{
    /// The table's 32-bit fields cannot reach an FDE or its code.
    HeaderOutOfRange,
};

/// Write into `out` (`headerSize` bytes) the `.eh_frame_hdr` at `hdr_vaddr`
/// for the call frame information at `section_vaddr`: its address, then
/// every FDE's code address and the FDE's own address, sorted by code
/// address, as unwinders binary-search it. The FDEs are the host's (`host`,
/// whose records start the section) and the app's (`app`, sorted here),
/// whose code is all above the host's.
pub fn writeHeader(out: []u8, hdr_vaddr: u64, section_vaddr: u64, host: []const HostFde, app: []PlacedFde) HeaderError!void {
    const count = host.len + app.len;
    std.debug.assert(out.len == headerSize(count));
    std.sort.pdq(PlacedFde, app, {}, struct {
        fn lessThan(_: void, a: PlacedFde, b: PlacedFde) bool {
            return a.code < b.code;
        }
    }.lessThan);
    std.debug.assert(host.len == 0 or app.len == 0 or host[host.len - 1].code < app[0].code);
    out[0] = hdr_version;
    out[1] = DW_EH_PE_pcrel | DW_EH_PE_sdata4;
    out[2] = DW_EH_PE_udata4;
    out[3] = DW_EH_PE_datarel | DW_EH_PE_sdata4;
    std.mem.writeInt(i32, out[4..8], try distance(section_vaddr, hdr_vaddr + 4), .little);
    std.mem.writeInt(u32, out[8..12], std.math.cast(u32, count) orelse return error.HeaderOutOfRange, .little);
    var at: usize = 12;
    for (host) |fde| {
        std.mem.writeInt(i32, out[at..][0..4], try distance(fde.code, hdr_vaddr), .little);
        std.mem.writeInt(i32, out[at + 4 ..][0..4], try distance(section_vaddr + fde.record, hdr_vaddr), .little);
        at += 8;
    }
    for (app) |fde| {
        std.mem.writeInt(i32, out[at..][0..4], try distance(fde.code, hdr_vaddr), .little);
        std.mem.writeInt(i32, out[at + 4 ..][0..4], try distance(fde.record, hdr_vaddr), .little);
        at += 8;
    }
}

fn distance(to: u64, from: u64) HeaderError!i32 {
    return std.math.cast(i32, @as(i64, @bitCast(to -% from))) orelse error.HeaderOutOfRange;
}
