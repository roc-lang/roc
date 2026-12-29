//! Where a link of unit images (`backend.dev.UnitImage`) puts the atoms it
//! places, the same for every output format: the ELF, Mach-O and COFF patch
//! links and the composed run image of a dev run.
//!
//! Each placed image's block and writable data are packed: only the atoms
//! the walk placed (`unit_walk.Walk.State.atoms`) are written, in image
//! order. An atom whose content another image places
//! (`unit_walk.Walk.State.copies`) resolves to that copy, so every reference
//! into an image asks this for the address of the atom it names, and never
//! computes one from where the image's regions start.
const std = @import("std");
const base = @import("base");
const collections = @import("collections");
const backend = @import("backend");
const unit_walk = @import("unit_walk.zig");
const fanout = @import("patch_fanout.zig");

const Allocator = std.mem.Allocator;
const UnitImage = backend.dev.UnitImage;
const State = unit_walk.Walk.State;

/// One image's atoms in a link. Addresses are whatever the link counts in:
/// virtual addresses, image-relative ones, or offsets in a run image.
pub const AtomPlaces = struct {
    /// For each atom (as `UnitImage.View.atomEdges` takes it), its address
    /// less its image offset, so what the image has at offset `o` of the
    /// atom's region is at `deltas[atom] + o`; `left_out` for an atom
    /// nothing placed reaches. Relative to the packed region's start until
    /// `setBases`.
    deltas: []i64 = &.{},
    /// The packed sizes of the block and the writable data.
    block_size: u64 = 0,
    data_size: u64 = 0,

    const left_out: i64 = std.math.minInt(i64);

    /// Pack the atoms `placed` marks.
    pub fn plan(gpa: Allocator, view: UnitImage.View, placed: []const bool) Allocator.Error!AtomPlaces {
        const block_atoms = view.atoms().len;
        const deltas = try gpa.alloc(i64, placed.len);
        return .{
            .deltas = deltas,
            .block_size = pack(view.atoms(), view.block().len, view.blockAlign(), placed[0..block_atoms], deltas[0..block_atoms]),
            .data_size = pack(view.dataAtoms(), view.data().len, view.dataAlign(), placed[block_atoms..], deltas[block_atoms..]),
        };
    }

    pub fn deinit(self: *AtomPlaces, gpa: Allocator) void {
        gpa.free(self.deltas);
        self.* = undefined;
    }

    /// Count the placed atoms' addresses from where the packed block and
    /// writable data start.
    pub fn setBases(self: AtomPlaces, view: UnitImage.View, block: u64, data: u64) void {
        const block_atoms = view.atoms().len;
        for ([_][]i64{ self.deltas[0..block_atoms], self.deltas[block_atoms..] }, [_]u64{ block, data }) |deltas, start| {
            for (deltas) |*delta| {
                if (delta.* != left_out) delta.* += @intCast(start);
            }
        }
    }

    /// The address of what the image has at offset `offset` of the region
    /// of atom `atom`, in the copy of the atom the link places.
    pub fn address(self: AtomPlaces, atom: u32, offset: i64) u64 {
        const delta = self.deltas[atom];
        std.debug.assert(delta != left_out); // a placed atom's edges reach every atom its fields name
        return @intCast(delta + offset);
    }

    /// The address of symbol `index`, whose region starts at `region_start`
    /// when it holds no atoms.
    pub fn symbolAddress(self: AtomPlaces, view: UnitImage.View, index: u32, region_start: u64) u64 {
        const value = view.symbols()[index].value;
        const atom = view.symbolAtom(index) orelse return region_start + value;
        return self.address(atom, value);
    }

    /// The address of the field `site` fills, whose region starts at
    /// `region_start` when it holds no atoms.
    pub fn fieldAddress(self: AtomPlaces, site: UnitImage.Site, region_start: u64) u64 {
        const atom = site.atom.get() orelse return region_start + site.offset;
        return self.address(atom, site.offset);
    }

    /// The address the field of the local site `site` names, addend
    /// included, whose target's region starts at `region_start` when it
    /// holds no atoms.
    pub fn targetAddress(self: AtomPlaces, site: UnitImage.Site, region_start: u64) i64 {
        return switch (@as(UnitImage.Region, @fromBackingInt(site.target_region))) {
            .block, .data => target: {
                std.debug.assert(self.deltas[site.target] != left_out); // a placed atom's edges reach every atom its fields name
                break :target self.deltas[site.target] + site.addend;
            },
            .bss, .debug_line, .debug_info, .debug_abbrev, .pdata, .xdata, .eh_frame => @as(i64, @intCast(region_start)) + site.addend,
        };
    }

    /// The address of the code an image's call frame site names
    /// (`eh_frame_link.ImageRecords.write`).
    pub fn of(self: AtomPlaces, site: UnitImage.Site) u64 {
        return self.address(site.target, site.addend);
    }

    /// The runs of consecutive placed atoms, each of which keeps its bytes
    /// together, over the block and then the writable data.
    pub fn runs(self: AtomPlaces, view: UnitImage.View, placed: []const bool) Runs {
        return .{ .places = self, .view = view, .placed = placed };
    }

    pub const Runs = struct {
        places: AtomPlaces,
        view: UnitImage.View,
        placed: []const bool,
        atom: u32 = 0,

        pub fn next(self: *Runs) ?struct { bytes: []const u8, address: u64 } {
            const block_atoms: u32 = @intCast(self.view.atoms().len);
            while (self.atom < self.placed.len) {
                const in_block = self.atom < block_atoms;
                const end_atom: u32 = if (in_block) block_atoms else @intCast(self.placed.len);
                while (self.atom < end_atom and !self.placed[self.atom]) self.atom += 1;
                if (self.atom == end_atom) continue;
                const first = self.atom;
                while (self.atom < end_atom and self.placed[self.atom]) self.atom += 1;
                const region = if (in_block) self.view.block() else self.view.data();
                const start = self.view.atomStart(first);
                const end = if (self.atom < end_atom) self.view.atomStart(self.atom) else region.len;
                if (start == end) continue;
                return .{ .bytes = region[start..end], .address = self.places.address(first, start) };
            }
            return null;
        }
    };

    /// Fix the resolved references of the placed atoms among the block's
    /// `count` from `first` whose fields changed when the link moved either
    /// end (`UnitImage.RefKind.moved`). `block` is the packed block's output
    /// bytes, at `block_address`. Returns how many it fixed.
    pub fn fixRefs(self: AtomPlaces, view: UnitImage.View, placed: []const bool, first: u32, count: u32, block: []u8, block_address: u64) u64 {
        const starts = view.atoms();
        var fixed: u64 = 0;
        for (first..first + count) |atom_index| {
            const atom: u32 = @intCast(atom_index);
            if (!placed[atom]) continue;
            const from = self.deltas[atom];
            for (view.atomRefs(atom)) |ref| {
                const kind: UnitImage.RefKind = @fromBackingInt(ref.kind);
                const to = self.deltas[ref.target];
                std.debug.assert(to != left_out); // a placed atom's edges reach every atom its references name
                if (!kind.moved(from, to)) continue;
                const field_address = self.address(atom, ref.offset);
                const field = block[@intCast(field_address - block_address)..][0..kind.width()];
                if (!UnitImage.applyRef(field, kind, to + starts[ref.target] + ref.addend, field_address)) {
                    base.invariant("unit image link invariant violated: a resolved reference does not reach where the link placed its target", .{});
                }
                fixed += 1;
            }
        }
        return fixed;
    }
};

/// Point each atom whose content another image places at that copy, once
/// every placed image has its bases.
pub fn resolveCopies(images: []const unit_walk.ImageInput, states: []const ?State, places: []const AtomPlaces) void {
    for (images, states, places, 0..) |image, state_or_null, place, image_index| {
        const state = state_or_null orelse continue;
        for (state.copies, image.view.shares()) |copy_or_null, share| {
            const copy = copy_or_null orelse continue;
            if (copy.image == image_index and copy.atom == share.atom) continue;
            const copy_view = images[copy.image].view;
            if (@import("builtin").mode == .debug) {
                const placed_share = copy_view.shares()[copy_view.shareIndex(copy.atom).?];
                std.debug.assert(placed_share.size == share.size); // copies of one key hold the same content
            }
            place.deltas[share.atom] = places[copy.image].deltas[copy.atom] + copy_view.atomStart(copy.atom) - image.view.atomStart(share.atom);
        }
    }
}

/// Whether the local site `site` names an atom its image does not place.
pub fn namesLeftOut(site: UnitImage.Site, placed: []const bool) bool {
    return switch (@as(UnitImage.Region, @fromBackingInt(site.target_region))) {
        .block, .data => !placed[site.target],
        .bss, .debug_line, .debug_info, .debug_abbrev, .pdata, .xdata, .eh_frame => false,
    };
}

/// Pack the `placed` atoms of a region of `size` bytes, writing each one's
/// distance from its image offset to `deltas` (`left_out` for the others),
/// and return the packed size. Each run of consecutive placed atoms keeps
/// its bytes together and lands at the first place at or past the previous
/// run where every atom in it keeps the alignment its image offset has (the
/// strongest the object could have required of it, at most the region's),
/// so a run moves back by a multiple of that alignment.
fn pack(starts: []const u32, size: u64, region_align: u64, placed: []const bool, deltas: []i64) u64 {
    var cursor: u64 = 0;
    var atom: usize = 0;
    while (atom < starts.len) {
        if (!placed[atom]) {
            deltas[atom] = AtomPlaces.left_out;
            atom += 1;
            continue;
        }
        const first = atom;
        var run_align: u64 = 1;
        while (atom < starts.len and placed[atom]) : (atom += 1) run_align = @max(run_align, atomAlign(starts[atom], region_align));
        const old_start: u64 = starts[first];
        const old_end: u64 = if (atom < starts.len) starts[atom] else size;
        std.debug.assert(cursor <= old_start);
        const new_start = cursor + (old_start - cursor) % run_align;
        @memset(deltas[first..atom], @as(i64, @intCast(new_start)) - @as(i64, @intCast(old_start)));
        cursor = new_start + (old_end - old_start);
    }
    return cursor;
}

/// The alignment an atom at offset `start` has: the largest power of two
/// dividing its offset, at most its region's alignment.
fn atomAlign(start: u64, region_align: u64) u64 {
    if (start == 0) return region_align;
    return @min(region_align, start & (~start +% 1));
}

/// One image's symbols in an output's symbol table: those of code and data
/// the link leaves out get no entry and no name.
pub const SymbolPlaces = struct {
    slots: []Slot = &.{},
    /// How many entries and bytes of names the image has in the output.
    count: u32 = 0,
    names_size: u32 = 0,

    pub const Slot = struct {
        /// The symbol's position among the image's entries, absent for one
        /// without an entry.
        entry: collections.OptionalU32,
        /// The offset of its name among the image's names.
        name: u32,
    };

    pub fn plan(gpa: Allocator, view: UnitImage.View, placed: []const bool) Allocator.Error!SymbolPlaces {
        var self: SymbolPlaces = .{ .slots = try gpa.alloc(Slot, view.symbols().len) };
        for (view.symbolAtoms(), self.slots, 0..) |atom, *slot, index| {
            if (if (atom.get()) |present| !placed[present] else false) {
                slot.* = .{ .entry = .none, .name = 0 };
                continue;
            }
            slot.* = .{ .entry = .some(self.count), .name = self.names_size };
            const name = view.symbolNameRange(@intCast(index));
            self.count += 1;
            self.names_size += name.end - name.start;
        }
        return self;
    }

    pub fn deinit(self: *SymbolPlaces, gpa: Allocator) void {
        gpa.free(self.slots);
        self.* = undefined;
    }

    /// Add the copies of the names, the image's first at output offset `to`.
    pub fn addNames(self: SymbolPlaces, gpa: Allocator, copies: *std.ArrayList(fanout.Copy), view: UnitImage.View, to: u64) Allocator.Error!void {
        var symbol: u32 = 0;
        while (symbol < self.slots.len) {
            if (self.slots[symbol].entry == .none) {
                symbol += 1;
                continue;
            }
            const first = symbol;
            while (symbol < self.slots.len and self.slots[symbol].entry != .none) symbol += 1;
            const names = view.strings()[view.symbolNameRange(first).start..view.symbolNameRange(symbol - 1).end];
            try fanout.addCopies(gpa, copies, names, to + self.slots[first].name);
        }
    }
};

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

test "packing closes the gaps between runs of placed atoms and keeps each run's alignment" {
    const allocator = std.testing.allocator;
    const image = try fourAtomImage(allocator);
    defer allocator.free(image);
    const view = try UnitImage.View.init(image);
    try std.testing.expectEqual(@as(u32, 16), view.blockAlign());
    // c is 16-aligned, so the run c,d cannot move back by the 8 bytes b
    // leaves; the block keeps its size.
    var held = try AtomPlaces.plan(allocator, view, &.{ true, false, true, true, true });
    defer held.deinit(allocator);
    try std.testing.expectEqualSlices(i64, &.{ 0, AtomPlaces.left_out, 0, 0 }, held.deltas[0..4]);
    try std.testing.expectEqual(@as(u64, 32), held.block_size);
    // A run whose atoms are all 8-aligned moves back by 8.
    var moved = try AtomPlaces.plan(allocator, view, &.{ false, true, false, true, true });
    defer moved.deinit(allocator);
    try std.testing.expectEqualSlices(i64, &.{ AtomPlaces.left_out, -8, AtomPlaces.left_out, -16 }, moved.deltas[0..4]);
    try std.testing.expectEqual(@as(u64, 16), moved.block_size);
    // The 16-aligned atom inside a run pins the whole run.
    var pinned = try AtomPlaces.plan(allocator, view, &.{ false, true, true, false, true });
    defer pinned.deinit(allocator);
    try std.testing.expectEqualSlices(i64, &.{ AtomPlaces.left_out, 0, 0, AtomPlaces.left_out }, pinned.deltas[0..4]);
    try std.testing.expectEqual(@as(u64, 24), pinned.block_size);
    // A run moves back by a multiple of its alignment.
    var by_sixteen = try AtomPlaces.plan(allocator, view, &.{ false, false, true, true, true });
    defer by_sixteen.deinit(allocator);
    try std.testing.expectEqualSlices(i64, &.{ AtomPlaces.left_out, AtomPlaces.left_out, -16, -16 }, by_sixteen.deltas[0..4]);
    try std.testing.expectEqual(@as(u64, 16), by_sixteen.block_size);
}

/// How the units of a sharing test are built.
const SharingCase = struct {
    arm64: bool,
    /// Whether the constants are in the block, as a format keeps ones
    /// without pointers, or in the writable data.
    constants_in_block: bool,
};

const SharingRelocation = UnitImage.TestObject.TestRelocation;

/// A unit whose function `entry`, alone in having it, calls the helper
/// `help`, loads the address of the constant `table` and calls `next`, when
/// it has one. Every unit carries its own `help` and `table`; the
/// `filler_size` bytes of code before `help`, which nothing calls, put the
/// units' copies at different offsets. A `table` in writable data points at
/// `help`.
fn sharingUnit(allocator: Allocator, case: SharingCase, entry: []const u8, next: ?[]const u8, comptime filler_size: usize) UnitImage.BuildError![]align(UnitImage.alignment.toByteUnits()) u8 {
    const shf_write: u64 = 0x1;
    const shf_alloc: u64 = 0x2;
    const shf_execinstr: u64 = 0x4;
    const help_start = 32 + filler_size;
    var text: [help_start + 16]u8 = @splat(0);
    if (case.arm64) {
        // bl help; adrp x0, table; add x0, x0, :lo12:table; bl next
        for ([_]u32{ 0x9400_0000, 0x9000_0000, 0x9100_0000, 0x9400_0000 }, 0..) |word, index| std.mem.writeInt(u32, text[index * 4 ..][0..4], word, .little);
    } else {
        // call help; lea rax, [rip + table]; call next
        text[0..17].* = "\xe8\x00\x00\x00\x00\x48\x8d\x05\x00\x00\x00\x00\xe8\x00\x00\x00\x00".*;
    }
    text[help_start] = 0xc3;
    // A datum nothing names, then `table`, whose symbol follows a header.
    const data: [40]u8 = @splat(0x11);
    const relocations: []const SharingRelocation = if (case.arm64) &.{
        .{ .section = 1, .offset = 0, .symbol = 3, .type = 283, .addend = 0 }, // R_AARCH64_CALL26
        .{ .section = 1, .offset = 4, .symbol = 5, .type = 275, .addend = 0 }, // R_AARCH64_ADR_PREL_PG_HI21
        .{ .section = 1, .offset = 8, .symbol = 5, .type = 277, .addend = 0 }, // R_AARCH64_ADD_ABS_LO12_NC
        .{ .section = 1, .offset = 12, .symbol = 6, .type = 283, .addend = 0 },
        .{ .section = 2, .offset = 24, .symbol = 3, .type = 257, .addend = 0 }, // R_AARCH64_ABS64
    } else &.{
        .{ .section = 1, .offset = 1, .symbol = 3, .type = 4, .addend = -4 }, // R_X86_64_PLT32
        .{ .section = 1, .offset = 8, .symbol = 5, .type = 2, .addend = -4 }, // R_X86_64_PC32
        .{ .section = 1, .offset = 13, .symbol = 6, .type = 4, .addend = -4 },
        .{ .section = 2, .offset = 24, .symbol = 3, .type = 1, .addend = 0 }, // R_X86_64_64
    };
    var kept: std.ArrayList(SharingRelocation) = .empty;
    defer kept.deinit(allocator);
    for (relocations) |relocation| {
        if (relocation.symbol == 6 and next == null) continue;
        if (relocation.section == 2 and case.constants_in_block) continue;
        try kept.append(allocator, relocation);
    }
    const symbols = [_]UnitImage.TestObject.TestSymbol{
        .{ .name = entry, .section = 1, .value = 0, .size = 32, .global = true, .func = true },
        .{ .name = "filler", .section = 1, .value = 32, .size = filler_size, .func = true },
        .{ .name = "help", .section = 1, .value = help_start, .size = 16, .func = true },
        .{ .name = "unnamed", .section = 2, .value = 0, .size = 16 },
        .{ .name = "table", .section = 2, .value = 24, .size = 16 },
        .{ .name = next orelse "", .section = 0, .global = true },
    };
    const sections = [_]UnitImage.TestObject.TestSection{
        .{ .name = ".text", .flags = shf_alloc | shf_execinstr, .bytes = &text, .addralign = 16 },
        if (case.constants_in_block)
            .{ .name = ".rodata", .flags = shf_alloc, .bytes = &data, .addralign = 8 }
        else
            .{ .name = ".data.rel.ro", .flags = shf_alloc | shf_write, .bytes = &data, .addralign = 8 },
    };
    const kept_symbols = symbols[0..if (next == null) symbols.len - 1 else symbols.len];
    const object = if (case.arm64)
        try UnitImage.TestObject.encodeAarch64(allocator, &sections, kept_symbols, kept.items)
    else
        try UnitImage.TestObject.encode(allocator, &sections, kept_symbols, kept.items);
    defer allocator.free(object);
    return UnitImage.build(allocator, &.{object}, .{ .keep_debug = false, .atoms = .{ .symbols = .{
        .edges = &.{},
        .data_starts = &.{ 0, 16 },
        .code_keys = &.{.{ .start = help_start, .size = 16, .key = UnitImage.contentKey("help") }},
        .data_keys = &.{.{ .start = 16, .size = 24, .key = UnitImage.contentKey("table") }},
    } } });
}

/// The index of the symbol of `view` named `name`.
fn symbolNamed(view: UnitImage.View, name: []const u8) u32 {
    for (view.symbols(), 0..) |symbol, index| {
        if (std.mem.eql(u8, view.name(symbol.name), name)) return @intCast(index);
    }
    unreachable; // every unit of a sharing test has the symbols its test asks for
}

fn noHostSymbol(_: *const anyopaque, _: []const u8) ?u64 {
    return null;
}

/// Where a link put what the units of a sharing test share.
const SharedPlaces = struct { help: u64, table: u64 };

/// Link the units `first` and `second`, `first`'s entry calling
/// `second`'s, arriving in that order or the other way around, each unit's
/// regions at the same addresses either way. Check that every reference in
/// both reaches one copy of what they share, and return where those are.
fn linkSharing(allocator: Allocator, case: SharingCase, first: UnitImage.View, second: UnitImage.View, reversed: bool) (Allocator.Error || error{ TestExpectedEqual, TestUnexpectedResult })!SharedPlaces {
    const images: [2]unit_walk.ImageInput = if (reversed) .{ .{ .view = second }, .{ .view = first } } else .{ .{ .view = first }, .{ .view = second } };
    // Bases with different low bits, so a page offset that is not fixed
    // again reads the wrong address.
    const blocks: [2]u64 = if (reversed) .{ 0x24000, 0x11000 } else .{ 0x11000, 0x24000 };
    const data_starts: [2]u64 = if (reversed) .{ 0x40010, 0x30008 } else .{ 0x30008, 0x40010 };
    var exports = try unit_walk.collectExports(allocator, &images);
    defer exports.deinit(allocator);
    var walk: unit_walk.Walk = .{ .gpa = allocator, .images = &images, .resolver = .{ .exports = &exports, .host = .{ .context = &exports, .find = noHostSymbol }, .host_required = &.{} } };
    defer walk.deinit();
    try walk.init();
    const start = exports.get("first").?;
    try walk.reachSymbol(start.image, start.symbol);
    try walk.run();
    try std.testing.expectEqual(@as(u64, 2), walk.sharedCopies());

    var places: [2]AtomPlaces = .{ .{}, .{} };
    defer for (&places) |*place| place.deinit(allocator);
    for (&places, images, walk.states, blocks, data_starts) |*place, image, state, block, data| {
        place.* = try .plan(allocator, image.view, state.?.atoms);
        place.setBases(image.view, block, data);
    }
    resolveCopies(&images, walk.states, &places);

    const shared: SharedPlaces = .{
        .help = places[0].symbolAddress(images[0].view, symbolNamed(images[0].view, "help"), 0),
        .table = places[0].symbolAddress(images[0].view, symbolNamed(images[0].view, "table"), 0),
    };
    var helps: u32 = 0;
    var tables: u32 = 0;
    for (images, walk.states, places, blocks) |image, state, place, block_start| {
        const view = image.view;
        const placed = state.?.atoms;
        const help_symbol = symbolNamed(view, "help");
        const table_symbol = symbolNamed(view, "table");
        try std.testing.expectEqual(shared.help, place.symbolAddress(view, help_symbol, 0));
        try std.testing.expectEqual(shared.table, place.symbolAddress(view, table_symbol, 0));
        helps += @intFromBool(placed[view.symbolAtom(help_symbol).?]);
        tables += @intFromBool(placed[view.symbolAtom(table_symbol).?]);

        const block = try allocator.alloc(u8, @intCast(place.block_size));
        defer allocator.free(block);
        @memset(block, 0);
        var runs = place.runs(view, placed);
        while (runs.next()) |run| {
            if (run.address < block_start or run.address >= block_start + block.len) continue;
            @memcpy(block[@intCast(run.address - block_start)..][0..run.bytes.len], run.bytes);
        }
        _ = place.fixRefs(view, placed, 0, @intCast(view.atoms().len), block, block_start);
        for (view.localSites()) |site| {
            if (!placed[site.atom.get().?]) continue;
            const target = place.targetAddress(site, 0);
            // The pointer in `table`.
            if (site.region == @backingInt(UnitImage.Region.data)) {
                try std.testing.expectEqual(shared.help, @as(u64, @intCast(target)));
                continue;
            }
            const field = place.fieldAddress(site, 0);
            try std.testing.expect(UnitImage.applySite(block[@intCast(field - block_start)..][0..4], @fromBackingInt(site.kind), target, field));
        }

        // What the entry's instructions name, as the processor reads them.
        const at: i64 = @intCast(place.symbolAddress(view, view.exports()[0], 0));
        const code = block[@intCast(at - @as(i64, @intCast(block_start)))..];
        const help: i64, const table: i64 = if (case.arm64) arm64: {
            const bl = std.mem.readInt(u32, code[0..4], .little);
            const adrp = std.mem.readInt(u32, code[4..8], .little);
            const add = std.mem.readInt(u32, code[8..12], .little);
            const words: i26 = @bitCast(@as(u26, @truncate(bl)));
            const pages: i21 = @bitCast(@as(u21, @intCast(((adrp >> 5) & 0x7ffff) << 2 | ((adrp >> 29) & 3))));
            break :arm64 .{ at + @as(i64, words) * 4, ((at + 4) & ~@as(i64, 0xfff)) + @as(i64, pages) * 0x1000 + ((add >> 10) & 0xfff) };
        } else .{
            at + 5 + std.mem.readInt(i32, code[1..5], .little),
            at + 12 + std.mem.readInt(i32, code[8..12], .little),
        };
        try std.testing.expectEqual(shared.help, @as(u64, @intCast(help)));
        try std.testing.expectEqual(shared.table, @as(u64, @intCast(table)));
    }
    try std.testing.expectEqual(@as(u32, 1), helps);
    try std.testing.expectEqual(@as(u32, 1), tables);
    return shared;
}

test "issue 12864: every image's references name the one copy of what images share, whatever order they arrive in" {
    const allocator = std.testing.allocator;
    for ([_]bool{ false, true }) |arm64| for ([_]bool{ false, true }) |constants_in_block| {
        const case: SharingCase = .{ .arm64 = arm64, .constants_in_block = constants_in_block };
        const first = try sharingUnit(allocator, case, "first", "second", 16);
        defer allocator.free(first);
        const second = try sharingUnit(allocator, case, "second", null, 48);
        defer allocator.free(second);
        const views = [2]UnitImage.View{ try .init(first), try .init(second) };
        const one_way = try linkSharing(allocator, case, views[0], views[1], false);
        const other_way = try linkSharing(allocator, case, views[0], views[1], true);
        try std.testing.expectEqual(one_way, other_way);
    };
}

test "issue 12864: a walk that does not share code places each image's helper and one constant" {
    const allocator = std.testing.allocator;
    const case: SharingCase = .{ .arm64 = true, .constants_in_block = true };
    const first = try sharingUnit(allocator, case, "first", "second", 16);
    defer allocator.free(first);
    const second = try sharingUnit(allocator, case, "second", null, 48);
    defer allocator.free(second);
    const images = [2]unit_walk.ImageInput{ .{ .view = try .init(first) }, .{ .view = try .init(second) } };
    var exports = try unit_walk.collectExports(allocator, &images);
    defer exports.deinit(allocator);
    var walk: unit_walk.Walk = .{ .gpa = allocator, .images = &images, .resolver = .{ .exports = &exports, .host = .{ .context = &exports, .find = noHostSymbol }, .host_required = &.{} }, .shares_code = false };
    defer walk.deinit();
    try walk.init();
    try walk.reachSymbol(0, exports.get("first").?.symbol);
    try walk.run();
    try std.testing.expectEqual(@as(u64, 1), walk.sharedCopies());
    for (images, walk.states) |image, state| try std.testing.expect(state.?.atoms[image.view.symbolAtom(symbolNamed(image.view, "help")).?]);
}

test "issue 12864: the symbols of a copy another image places take no entry and no name" {
    const allocator = std.testing.allocator;
    const image = try fourAtomImage(allocator);
    defer allocator.free(image);
    const view = try UnitImage.View.init(image);
    var symbols = try SymbolPlaces.plan(allocator, view, &.{ true, false, true, true, true });
    defer symbols.deinit(allocator);
    try std.testing.expectEqual(@as(u32, 3), symbols.count);
    try std.testing.expectEqual(@as(u32, 6), symbols.names_size);
    var copies: std.ArrayList(fanout.Copy) = .empty;
    defer copies.deinit(allocator);
    try symbols.addNames(allocator, &copies, view, 1);
    var out: [7]u8 = @splat(0xff);
    _ = fanout.runCopies(&out, copies.items);
    // The object's symbol table has its local symbols first.
    try std.testing.expectEqualStrings("\xffc\x00d\x00a\x00", &out);
    for ([_]?[]const u8{ null, "c", "d", "a" }, symbols.slots) |name, slot| {
        try std.testing.expectEqual(name != null, slot.entry != .none);
        if (name) |expected| try std.testing.expectEqualStrings(expected, std.mem.sliceTo(out[1 + slot.name ..], 0));
    }
}
