//! The patch link of a fast dev link of a Windows executable: the
//! executable is the pre-linked host's headers and sections
//! (`HostPrelink.zig`) followed by the app region, made of the unit images
//! (`backend.dev.UnitImage`) the program reaches and the support image, the
//! exception and base relocation tables, the debug information, and a
//! rebuilt symbol table.
//!
//! The app region is `.roctext`, read-and-execute, holding every placed
//! image's code block (text, then its read-only data), and `.rocdata`,
//! read-and-write, holding every image's data with its zero-fill as the
//! section's virtual tail. `.rocpdat` is the exception directory: the host's
//! function table entries and those of the app's placed functions, sorted,
//! then the app's unwind information. `.rocrelo` is the base relocation
//! directory: the host's blocks and one entry for every absolute word the
//! app holds, so the executable keeps its dynamic base. A `provides`
//! symbol's window in the host is filled too: a jump to the entry wrapper,
//! or the value's bytes with their relocations. The host's DWARF sections,
//! which LLD places last, all move after the app, each image's fragments
//! appended to the section of their region; the symbol table follows with
//! the app's symbols appended and the host's entries renumbered for the
//! inserted sections. When the host's
//! header page has no room for the inserted section headers, its section
//! contents move one page down the file.
//!
//! As on Linux, the output is written through a shared mapping in bounded
//! tasks on the compilation's post-check executor, every write landing in
//! the writing task's own region, with the host's words, the windows, the
//! headers and the file tail belonging to the coordinating thread.
const std = @import("std");
const base = @import("base");
const collections = @import("collections");
const backend = @import("backend");
const HostPrelink = @import("HostPrelink.zig");
const unit_walk = @import("../unit_walk.zig");
const fanout = @import("../patch_fanout.zig");
const packed_block = @import("../packed_block.zig");
const jump_window = @import("../jump_window.zig");
const link_output = @import("../link_output.zig");
const patch_link = @import("../patch_link.zig");

const Allocator = std.mem.Allocator;
const UnitImage = backend.dev.UnitImage;
const PackedBlock = packed_block.PackedBlock;
const Executor = base.post_check_task_executor.Executor;

const page_size: u64 = HostPrelink.page_size;
const block_align: u64 = UnitImage.page_size;
const symbol_size = 18;
const section_header_size = 40;
const debug_entry_size = 28;

/// One image to place.
pub const ImageInput = unit_walk.ImageInput;
pub const Timing = patch_link.Timing;
pub const LinkError = patch_link.LinkError;
pub const Outcome = patch_link.Outcome;
pub const OutputFile = link_output.OutputFile;

/// Everything a patch link reads.
pub const Inputs = struct {
    host: HostPrelink.View,
    /// The builtins and the Boxy runtime.
    support: ImageInput,
    /// Every unit of the program; `root` indexes the root unit.
    units: []const ImageInput,
    root: usize,
    /// Symbols the host must provide when the app imports them. Sorted.
    host_required: []const []const u8,
    /// Where the stored images the units' pool imports name are.
    pool: unit_walk.PoolSource,
};

const text_section_name = ".roctext";
const data_section_name = ".rocdata";
const unwind_section_name = ".rocpdat";
const relocation_section_name = ".rocrelo";
const debug_section_names = [_][]const u8{ ".debug_abbrev", ".debug_info", ".debug_line" };
const debug_regions = [_]UnitImage.Region{ .debug_abbrev, .debug_info, .debug_line };

const IMAGE_SCN_CNT_CODE: u32 = 0x0000_0020;
const IMAGE_SCN_CNT_INITIALIZED_DATA: u32 = 0x0000_0040;
const IMAGE_SCN_CNT_UNINITIALIZED_DATA: u32 = 0x0000_0080;
const IMAGE_SCN_MEM_DISCARDABLE: u32 = 0x0200_0000;
const IMAGE_SCN_MEM_EXECUTE: u32 = 0x2000_0000;
const IMAGE_SCN_MEM_READ: u32 = 0x4000_0000;
const IMAGE_SCN_MEM_WRITE: u32 = 0x8000_0000;
const IMAGE_REL_BASED_DIR64: u16 = 10;
const IMAGE_DEBUG_TYPE_CODEVIEW: u32 = 2;
const IMAGE_SYM_CLASS_EXTERNAL: u8 = 2;
const IMAGE_SYM_CLASS_STATIC: u8 = 3;
const IMAGE_SYM_DTYPE_FUNCTION: u16 = 0x20;

/// Link `inputs` into `output`, whose first `host.sections().len` bytes
/// already hold the host's headers and section contents.
pub fn link(gpa: Allocator, arena: Allocator, std_io: std.Io, inputs: Inputs, output: *OutputFile, executor: ?Executor, timing: *Timing, outcome: *Outcome) LinkError!void {
    const layout_started = now(std_io);
    var images: std.ArrayList(ImageInput) = .empty;
    defer images.deinit(gpa);
    try images.append(gpa, inputs.support);
    try images.appendSlice(gpa, inputs.units);
    const root_image = inputs.root + 1;

    var exports = try unit_walk.collectExports(gpa, images.items);
    defer exports.deinit(gpa);

    // What the program reaches from the `provides` symbols.
    const host = inputs.host;
    var pool: unit_walk.Pool = .{ .source = inputs.pool };
    defer pool.deinit(gpa);
    var walk: unit_walk.Walk = .{ .gpa = gpa, .images = images.items, .resolver = .{ .exports = &exports, .host = .{ .context = &host, .find = findHostSymbol }, .host_required = inputs.host_required, .pool = &pool } };
    defer walk.deinit();
    try walk.init();
    for (host.provides()) |provide| {
        const found = exports.get(host.name(provide.name)) orelse base.invariant("fast dev link invariant violated: no unit image defines the provided symbol {s}", .{host.name(provide.name)});
        try walk.reachSymbol(found.image, found.symbol);
    }
    std.debug.assert(walk.states[root_image] != null);
    try walk.run();
    if (walk.resolver.missing.count() != 0) {
        const names_out = try arena.alloc([]const u8, walk.resolver.missing.count());
        for (walk.resolver.missing.keys(), names_out) |name, *out| out.* = try arena.dupe(u8, name);
        outcome.missing = names_out;
        return error.MissingHostSymbols;
    }
    const reached = try gpa.alloc(bool, images.items.len);
    defer gpa.free(reached);
    for (walk.states, reached) |state, *placed| placed.* = state != null;
    // The stored images reached atoms name, each placed once.
    pool.markKept(walk.states);
    try pool.layOut(gpa);
    timing.pool_named = pool.entries.items.len;
    timing.pool_placed = pool.kept.items.len;
    timing.pool_bytes = pool.size;

    // Placement order: the support image, then the units by content digest.
    var order: std.ArrayList(u32) = .empty;
    defer order.deinit(gpa);
    if (reached[0]) try order.append(gpa, 0);
    for (1..images.items.len) |index| if (reached[index]) try order.append(gpa, @intCast(index));
    std.mem.sort(u32, order.items[@intFromBool(reached[0])..], images.items, struct {
        fn lessThan(all: []const ImageInput, a: u32, b: u32) bool {
            return std.mem.order(u8, &all[a].view.header.digest, &all[b].view.header.digest) == .lt;
        }
    }.lessThan);
    timing.images_placed = order.items.len;

    // The host's headers, which the record admitted.
    var parsed: HostPrelink.Executable.Parsed = undefined;
    const exe = parsed.parse(host.host()) catch unreachable; // the host record was admitted only after these headers parsed
    const arm64 = exe.machine == HostPrelink.IMAGE_FILE_MACHINE_ARM64;
    const entry_size: usize = if (arm64) 8 else 12;
    const reached_atoms = try gpa.alloc([]const bool, images.items.len);
    defer gpa.free(reached_atoms);
    for (walk.states, reached_atoms) |state, *atoms| atoms.* = if (state) |placed| placed.atoms else &.{};

    // The host's DWARF sections, which end its section table, move after
    // the app; every other host section stays where it is.
    const host_debug_start = exe.debugSectionsStart();
    var debug_host_index = [_]?usize{ null, null, null };
    for (exe.sections[host_debug_start..], host_debug_start..) |section, index| {
        for (debug_section_names, &debug_host_index) |name, *host_index| {
            if (std.mem.eql(u8, section.name, name)) host_index.* = index;
        }
    }
    var app_rva: u64 = 0;
    for (exe.sections[0..host_debug_start]) |section| {
        app_rva = @max(app_rva, @as(u64, section.rva) + @max(section.virtual_size, section.raw_size));
    }
    app_rva = std.mem.alignForward(u64, app_rva, page_size);

    // Layout: text, data, unwind, relocations, debug sections, symbols.
    const places = try gpa.alloc(Place, images.items.len);
    defer gpa.free(places);
    @memset(places, .{});
    defer for (places) |place| place.code.deinit(gpa);
    var sections: std.ArrayList(OutSection) = .empty;
    defer sections.deinit(gpa);
    const text_rva = app_rva;
    var text_size: u64 = 0;
    for (order.items) |index| {
        const view = images.items[index].view;
        text_size = std.mem.alignForward(u64, text_size, block_align);
        places[index].block = text_rva + text_size;
        places[index].code = try PackedBlock.init(gpa, view, walk.states[index].?.atoms);
        timing.hole_bytes += view.block().len - places[index].code.size;
        text_size += places[index].code.size;
        if (arm64) {
            text_size = std.mem.alignForward(u64, text_size, 4);
            places[index].veneers = text_rva + text_size;
            text_size += view.imports().len * jump_window.veneer_size;
        }
    }
    const text_index = try addSection(gpa, &sections, text_section_name, text_rva, text_size, text_size, IMAGE_SCN_CNT_CODE | IMAGE_SCN_MEM_EXECUTE | IMAGE_SCN_MEM_READ);
    const data_rva = sections.items[text_index].end();
    var data_size: u64 = 0;
    for (order.items) |index| {
        const view = images.items[index].view;
        if (view.data().len == 0) continue;
        data_size = std.mem.alignForward(u64, data_size, block_align);
        places[index].data = data_rva + data_size;
        data_size += view.data().len;
    }
    // The constant pool follows the images' data.
    data_size = std.mem.alignForward(u64, data_size, pool.alignment);
    const pool_rva = data_rva + data_size;
    data_size += pool.size;
    var data_virtual_size = data_size;
    for (order.items) |index| {
        const view = images.items[index].view;
        if (view.bssSize() == 0) continue;
        data_virtual_size = std.mem.alignForward(u64, data_virtual_size, @max(view.bssAlign(), 16));
        places[index].bss = data_rva + data_virtual_size;
        data_virtual_size += view.bssSize();
    }
    const data_index = try addSection(gpa, &sections, data_section_name, data_rva, data_virtual_size, data_size, IMAGE_SCN_CNT_INITIALIZED_DATA | IMAGE_SCN_MEM_READ | IMAGE_SCN_MEM_WRITE);
    // The image's addresses are relative to its base, so its code and data
    // lie within the span from address 0.
    if (sections.items[data_index].end() > jump_window.maxSpan(arm64)) return error.ProgramTooLarge;
    // The exception directory: the host's entries, each placed image's
    // entries, then the unwind information the entries name.
    const unwind_rva = sections.items[data_index].end();
    const host_exceptions = exe.directories[HostPrelink.Executable.exception_directory];
    var unwind_size: u64 = host_exceptions.size;
    for (order.items) |index| {
        const view = images.items[index].view;
        if (view.pdata().len == 0) continue;
        unwind_size = std.mem.alignForward(u64, unwind_size, 4);
        places[index].pdata = unwind_rva + unwind_size;
        unwind_size += view.pdata().len;
    }
    const entries_size = unwind_size;
    for (order.items) |index| {
        const view = images.items[index].view;
        if (view.xdata().len == 0) continue;
        unwind_size = std.mem.alignForward(u64, unwind_size, 16);
        places[index].xdata = unwind_rva + unwind_size;
        unwind_size += view.xdata().len;
    }
    const unwind_index = try addSection(gpa, &sections, unwind_section_name, unwind_rva, unwind_size, unwind_size, IMAGE_SCN_CNT_INITIALIZED_DATA | IMAGE_SCN_MEM_READ);

    // Which unwind entries the link keeps: those of placed functions.
    const kept_entries = try gpa.alloc([]bool, images.items.len);
    @memset(kept_entries, &.{});
    defer {
        for (order.items) |index| gpa.free(kept_entries[index]);
        gpa.free(kept_entries);
    }
    for (order.items) |index| {
        const view = images.items[index].view;
        const count = view.pdata().len / entry_size;
        kept_entries[index] = try gpa.alloc(bool, count);
        @memset(kept_entries[index], true);
        for (view.localSites()) |site| {
            if (@as(UnitImage.Region, @fromBackingInt(site.region)) != .pdata or site.offset % entry_size != 0) continue;
            if (@as(UnitImage.Region, @fromBackingInt(site.target_region)) != .block) continue;
            kept_entries[index][site.offset / entry_size] = reached_atoms[index][site.target];
        }
    }

    // Import addresses, now that every image has its place. Every address
    // in the link is image relative.
    const resolved = try gpa.alloc([]u64, images.items.len);
    @memset(resolved, &.{});
    defer {
        for (order.items) |index| gpa.free(resolved[index]);
        gpa.free(resolved);
    }
    for (order.items) |index| {
        const targets = walk.states[index].?.targets;
        resolved[index] = try gpa.alloc(u64, targets.len);
        for (targets, resolved[index], 0..) |target, *address, import_index| {
            address.* = switch (target) {
                .app => |found| app: {
                    const target_view = images.items[found.image].view;
                    // An import no reached atom names resolves to a symbol
                    // of an image the link may not place, or an atom it may
                    // leave out; no placed field reads it.
                    const atom = target_view.symbolAtoms()[found.symbol];
                    if (!reached[found.image] or (if (atom.get()) |present| !places[found.image].code.holds(present) else false)) {
                        std.debug.assert(!walk.states[index].?.imports_used[import_index]);
                        break :app 0;
                    }
                    break :app places[found.image].symbolAddress(target_view, found.symbol);
                },
                .host => |rva| rva,
                .missing => unreachable, // a missing host symbol failed the link above
                .pool => |entry| pool.address(entry, pool_rva),
            };
        }
    }

    // Every absolute word the app holds gets a base relocation; a value
    // window's words get those of the value they copy.
    var fixups: std.ArrayList(u64) = .empty;
    defer fixups.deinit(gpa);
    for (order.items) |index| {
        const view = images.items[index].view;
        const place = places[index];
        for (view.sites()) |site| {
            if (@as(UnitImage.SiteKind, @fromBackingInt(site.kind)) != .abs64) continue;
            if (view.siteAtom(site)) |atom| if (!reached_atoms[index][atom]) continue;
            const region: UnitImage.Region = @fromBackingInt(site.region);
            switch (region) {
                .block, .data, .pdata, .xdata => {},
                // Debug words are not loaded.
                .bss, .debug_line, .debug_info, .debug_abbrev => continue,
                .eh_frame => unreachable, // a COFF image carries no DWARF call frame information
            }
            try fixups.append(gpa, place.base(region) + place.fieldOffset(view, site));
        }
    }
    // Every pointer word of the kept stored images.
    for (pool.kept.items) |entry_index| {
        const entry = pool.entries.items[entry_index];
        for (entry.image.pointers) |pointer| try fixups.append(gpa, pool_rva + entry.offset + pointer);
    }
    const provided = try gpa.alloc(SymbolRef, host.provides().len);
    defer gpa.free(provided);
    for (host.provides(), provided) |provide, *slot| {
        const name = host.name(provide.name);
        slot.* = exports.get(name) orelse unreachable; // the walk above resolved every provided symbol
        const view = images.items[slot.image].view;
        const symbol = view.symbols()[slot.symbol];
        if (@as(HostPrelink.ProvideKind, @fromBackingInt(@intCast(provide.kind))) == .procedure) continue;
        const region: UnitImage.Region = @fromBackingInt(symbol.region);
        if (region != .data and region != .block) continue;
        for (view.sites()) |site| {
            if (@as(UnitImage.SiteKind, @fromBackingInt(site.kind)) != .abs64) continue;
            if (@as(UnitImage.Region, @fromBackingInt(site.region)) != region) continue;
            if (site.offset < symbol.value or site.offset + 8 > symbol.value + @min(symbol.size, provide.size)) continue;
            try fixups.append(gpa, provide.rva + (site.offset - symbol.value));
        }
    }
    std.mem.sort(u64, fixups.items, {}, std.sort.asc(u64));
    var relocation_blocks: std.ArrayList(u8) = .empty;
    defer relocation_blocks.deinit(gpa);
    const host_relocations = exe.directories[HostPrelink.Executable.base_relocation_directory];
    try relocation_blocks.appendSlice(gpa, hostDirectory(host, exe, host_relocations));
    try encodeRelocations(gpa, &relocation_blocks, fixups.items);
    const relocation_rva = sections.items[unwind_index].end();
    const relocation_index = try addSection(gpa, &sections, relocation_section_name, relocation_rva, relocation_blocks.items.len, relocation_blocks.items.len, IMAGE_SCN_CNT_INITIALIZED_DATA | IMAGE_SCN_MEM_READ | IMAGE_SCN_MEM_DISCARDABLE);

    // The DWARF sections, contiguous after the app: the host's in their
    // order, each with the images' fragments of its region appended, then
    // one for each region with fragments that the host lacks.
    var debug_rva = sections.items[relocation_index].end();
    var debug_index = [_]?usize{ null, null, null };
    const host_debug_out = try gpa.alloc(usize, exe.sections.len - host_debug_start);
    defer gpa.free(host_debug_out);
    for (exe.sections[host_debug_start..], host_debug_out, host_debug_start..) |section, *out_index, index| {
        var size: u64 = section.virtual_size;
        for (debug_regions, debug_host_index, &debug_index, 0..) |region, host_index, *slot_index, slot| {
            if (host_index != index) continue;
            size = placeFragments(images.items, order.items, places, region, slot, size);
            slot_index.* = sections.items.len;
        }
        out_index.* = try addSection(gpa, &sections, section.name, debug_rva, size, size, section.characteristics);
        sections.items[out_index.*].host_index = index;
        debug_rva = sections.items[out_index.*].end();
    }
    for (debug_regions, debug_host_index, &debug_index, 0..) |region, host_index, *slot_index, slot| {
        if (host_index != null) continue;
        const size = placeFragments(images.items, order.items, places, region, slot, 0);
        if (size == 0) continue;
        slot_index.* = try addSection(gpa, &sections, debug_section_names[slot], debug_rva, size, size, IMAGE_SCN_CNT_INITIALIZED_DATA | IMAGE_SCN_MEM_READ | IMAGE_SCN_MEM_DISCARDABLE);
        debug_rva = sections.items[slot_index.*.?].end();
    }
    if (std.math.cast(u32, debug_rva) == null) return error.ProgramTooLarge;

    // Section numbers: the host's sections before its DWARF keep theirs,
    // the app's follow, the DWARF sections come last.
    const host_number = try gpa.alloc(u16, exe.sections.len);
    defer gpa.free(host_number);
    const kept_host_sections: u16 = @intCast(host_debug_start);
    for (host_number[0..host_debug_start], 1..) |*number, kept| number.* = @intCast(kept);
    const section_count = numberSections(sections.items, kept_host_sections);
    for (host_number[host_debug_start..], host_debug_out) |*number, out_index| number.* = sections.items[out_index].number;
    const headers_needed: u64 = exe.section_headers_offset + @as(u64, section_count) * section_header_size;
    // When the header page cannot hold the headers, the host's section
    // contents move one page down the file.
    const file_shift: u64 = if (headers_needed <= exe.size_of_headers) 0 else page_size;
    const size_of_headers: u64 = exe.size_of_headers + file_shift;
    var file_at: u64 = host.trailer.sections_end + file_shift;
    for (sections.items) |*section| {
        section.raw_offset = file_at;
        file_at += section.rawSize();
    }

    // Symbols of code the link leaves out get no entry.
    const symbol_slots = try gpa.alloc([]collections.OptionalU32, images.items.len);
    @memset(symbol_slots, &.{});
    defer {
        for (order.items) |index| gpa.free(symbol_slots[index]);
        gpa.free(symbol_slots);
    }
    const host_strtab = host.host()[@intCast(host.trailer.sections_end + exe.symbol_count * symbol_size)..];
    var app_symbol_count: u64 = 0;
    var app_strings: u64 = 0;
    for (order.items) |index| {
        const view = images.items[index].view;
        const slots = try gpa.alloc(collections.OptionalU32, view.symbols().len);
        symbol_slots[index] = slots;
        var kept: u32 = 0;
        for (view.symbolAtoms(), slots) |atom, *slot| {
            if (if (atom.get()) |present| !reached_atoms[index][present] else false) {
                slot.* = .none;
                continue;
            }
            slot.* = .some(kept);
            kept += 1;
        }
        places[index].first_symbol = exe.symbol_count + app_symbol_count;
        app_symbol_count += kept;
        places[index].strings = host_strtab.len + app_strings;
        app_strings += view.strings().len;
    }
    const symtab_offset = file_at;
    const symbol_count = exe.symbol_count + app_symbol_count;
    const strtab_offset = symtab_offset + symbol_count * symbol_size;
    // Section names: a moved host section keeps its header's name field,
    // and a new one longer than the field gets its name appended to the
    // string table.
    var long_names: std.ArrayList(u8) = .empty;
    defer long_names.deinit(gpa);
    for (sections.items) |*section| {
        if (section.host_index) |index| {
            @memcpy(&section.header_name, host.host()[exe.section_headers_offset + index * section_header_size ..][0..8]);
            continue;
        }
        if (section.name.len <= 8) {
            @memcpy(section.header_name[0..section.name.len], section.name);
            continue;
        }
        const offset = host_strtab.len + app_strings + long_names.items.len;
        if (offset > HostPrelink.max_long_section_name_offset) return error.ProgramTooLarge;
        HostPrelink.writeLongSectionName(&section.header_name, offset);
        try long_names.appendSlice(gpa, section.name);
        try long_names.append(gpa, 0);
    }
    const long_names_offset = host_strtab.len + app_strings;
    const strtab_size = long_names_offset + long_names.items.len;
    const file_size = strtab_offset + strtab_size;
    if (std.math.cast(u32, file_size) == null) return error.ProgramTooLarge;

    // Provided values must fit their windows.
    for (host.provides(), provided) |provide, found| {
        const symbol = images.items[found.image].view.symbols()[found.symbol];
        if (@as(HostPrelink.ProvideKind, @fromBackingInt(@intCast(provide.kind))) == .data and symbol.size > provide.size) {
            outcome.too_large = .{ .symbol = try arena.dupe(u8, host.name(provide.name)), .size = symbol.size };
            return error.ProvidedValueTooLarge;
        }
    }

    try output.resize(file_size);
    const mapped = try output.map(file_size);
    var unmapped = false;
    defer if (!unmapped) output.unmap(mapped);
    timing.layout_ns = elapsed(std_io, layout_started);

    // Fan-out, in two waves of bounded tasks: every byte copy and every
    // symbol entry, then every patch site, which writes into bytes the
    // first wave copied.
    const fan_out_started = now(std_io);
    var app_section_numbers: [3]u16 = undefined;
    app_section_numbers[0] = sections.items[text_index].number;
    app_section_numbers[1] = sections.items[data_index].number;
    app_section_numbers[2] = sections.items[unwind_index].number;
    const context: Context = .{
        .out = mapped,
        .images = images.items,
        .places = places,
        .resolved = resolved,
        .image_base = exe.image_base,
        .sections = sections.items,
        .text_index = text_index,
        .data_index = data_index,
        .unwind_index = unwind_index,
        .debug_index = debug_index,
        .symtab_offset = symtab_offset,
        .section_numbers = app_section_numbers,
        .reached_atoms = reached_atoms,
        .symbol_slots = symbol_slots,
    };
    // Each kept stored image, once, its pointer words relocated as it is
    // copied. An empty pool takes no bytes of the data section, so it has
    // no file offset.
    if (pool.size != 0) pool.write(mapped[@intCast(context.fileOffsetOf(pool_rva))..][0..@intCast(pool.size)], exe.image_base + pool_rva);
    var copy_list: std.ArrayList(fanout.Copy) = .empty;
    defer copy_list.deinit(gpa);
    var symbol_ranges: std.ArrayList(fanout.Range) = .empty;
    defer symbol_ranges.deinit(gpa);
    var site_ranges: std.ArrayList(fanout.Range) = .empty;
    defer site_ranges.deinit(gpa);
    var ref_ranges: std.ArrayList(fanout.Range) = .empty;
    defer ref_ranges.deinit(gpa);
    if (file_shift != 0) {
        // The host's section contents, one page down.
        const contents = host.sections()[@intCast(exe.size_of_headers)..];
        try fanout.addCopies(gpa, &copy_list, contents, exe.size_of_headers + file_shift);
    }
    for (order.items) |index| {
        const view = images.items[index].view;
        const place = places[index];
        // The block's reached atoms; the writable data is placed whole.
        if (place.code.size != 0) try place.code.addCopies(gpa, view, &copy_list, context.fileOffsetOf(place.block));
        if (view.data().len != 0) try fanout.addCopies(gpa, &copy_list, view.data(), context.fileOffsetOf(place.data));
        if (view.pdata().len != 0) try fanout.addCopies(gpa, &copy_list, view.pdata(), context.fileOffsetOf(place.pdata));
        if (view.xdata().len != 0) try fanout.addCopies(gpa, &copy_list, view.xdata(), context.fileOffsetOf(place.xdata));
        for (debug_regions, 0..) |region, slot| {
            const fragment = view.regionBytes(region);
            if (fragment.len != 0) try fanout.addCopies(gpa, &copy_list, fragment, sections.items[debug_index[slot].?].raw_offset + place.debug[slot]);
        }
        try fanout.addCopies(gpa, &copy_list, view.strings(), strtab_offset + place.strings);
        try fanout.addRanges(gpa, &symbol_ranges, index, view.symbols().len);
        try fanout.addRanges(gpa, &site_ranges, index, view.sites().len);
        try fanout.addRanges(gpa, &ref_ranges, index, view.atoms().len);
    }
    // The host's tables: its exception entries, relocation blocks, debug
    // sections, symbols and strings.
    try fanout.addCopies(gpa, &copy_list, hostDirectory(host, exe, host_exceptions), sections.items[unwind_index].raw_offset);
    try fanout.addCopies(gpa, &copy_list, relocation_blocks.items, sections.items[relocation_index].raw_offset);
    for (exe.sections[host_debug_start..], host_debug_out) |section, out_index| {
        const bytes = host.host()[section.raw_offset..][0..@min(section.virtual_size, section.raw_size)];
        try fanout.addCopies(gpa, &copy_list, bytes, sections.items[out_index].raw_offset);
    }
    try fanout.addCopies(gpa, &copy_list, host.host()[@intCast(host.trailer.sections_end)..][0 .. exe.symbol_count * symbol_size], symtab_offset);
    try fanout.addCopies(gpa, &copy_list, host_strtab, strtab_offset);
    const copy_batches = try fanout.batches(gpa, copy_list.items);
    defer gpa.free(copy_batches);
    var copies: std.ArrayList(Task) = .empty;
    defer copies.deinit(gpa);
    for (copy_batches) |batch| try copies.append(gpa, .{ .context = &context, .work = .{ .copies = batch } });
    for (symbol_ranges.items) |range| try copies.append(gpa, .{ .context = &context, .work = .{ .symbols = range } });
    if (arm64) for (order.items) |index| try copies.append(gpa, .{ .context = &context, .work = .{ .veneers = index } });
    var patches: std.ArrayList(Task) = .empty;
    defer patches.deinit(gpa);
    for (site_ranges.items) |range| try patches.append(gpa, .{ .context = &context, .work = .{ .sites = range } });
    for (ref_ranges.items) |range| try patches.append(gpa, .{ .context = &context, .work = .{ .refs = range } });
    try fanout.runTasks(gpa, executor, Task, copies.items);
    try fanout.runTasks(gpa, executor, Task, patches.items);
    for (copies.items) |task| timing.bytes_written += task.bytes;
    for (patches.items) |task| {
        timing.sites_patched += task.sites;
        timing.refs_fixed += task.refs;
    }
    timing.fan_out_ns = elapsed(std_io, fan_out_started);

    // The coordinator's writes: the windows, the exception table's order,
    // the host's symbols' section numbers, the headers.
    const finalize_started = now(std_io);
    for (host.provides(), provided) |provide, found| {
        const window = mapped[@intCast(provide.offset + file_shift)..][0..@intCast(provide.size)];
        const view = images.items[found.image].view;
        const symbol = view.symbols()[found.symbol];
        const region: UnitImage.Region = @fromBackingInt(symbol.region);
        const address = places[found.image].symbolAddress(view, found.symbol);
        switch (@as(HostPrelink.ProvideKind, @fromBackingInt(@intCast(provide.kind)))) {
            .procedure => jump_window.writeJump(arm64, window[0..16], exe.image_base + provide.rva, exe.image_base + address),
            .data => switch (region) {
                .block, .data => {
                    const size: usize = @intCast(@min(symbol.size, provide.size));
                    @memcpy(window[0..size], mapped[@intCast(context.fileOffsetOf(address))..][0..size]);
                },
                // Zero-fill: the window is already zero.
                .bss => {},
                .debug_line, .debug_info, .debug_abbrev, .pdata, .xdata, .eh_frame => unreachable, // image symbols live only in the block, the data and the zero-fill
            },
        }
    }
    // The exception directory: the host's entries and the kept entries of
    // the app, in address order, then zeros up to the unwind information.
    const unwind_out = mapped[@intCast(sections.items[unwind_index].raw_offset)..][0..@intCast(entries_size)];
    var kept_total: u64 = host_exceptions.size;
    for (order.items) |index| {
        const place = places[index];
        for (kept_entries[index], 0..) |keep, entry| {
            if (!keep) continue;
            const from = place.pdata - unwind_rva + entry * entry_size;
            if (from != kept_total) std.mem.copyForwards(u8, unwind_out[@intCast(kept_total)..][0..@intCast(entry_size)], unwind_out[@intCast(from)..][0..@intCast(entry_size)]);
            kept_total += entry_size;
        }
    }
    @memset(unwind_out[@intCast(kept_total)..], 0);
    UnitImage.sortFunctionTable(unwind_out[0..@intCast(kept_total)], entry_size);
    var index: usize = 0;
    while (index < exe.symbol_count) {
        const entry = mapped[@intCast(symtab_offset + index * symbol_size)..][0..symbol_size];
        const aux_count: usize = entry[17];
        defer index += 1 + aux_count;
        const section_number: i16 = @bitCast(std.mem.readInt(u16, entry[12..14], .little));
        if (section_number <= 0) continue;
        std.mem.writeInt(u16, entry[12..14], host_number[@intCast(section_number - 1)], .little);
    }
    var build_id = std.crypto.hash.sha2.Sha256.init(.{});
    build_id.update("roc-fast-dev-link-build-id-v1");
    build_id.update(&host.trailer.host_digest);
    for (order.items) |image| build_id.update(&images.items[image].view.header.digest);
    const digest = build_id.finalResult();
    writeDebugDirectory(mapped, host, exe, file_shift, digest[0..16]);
    writeHeaders(mapped, exe, .{
        .host_section_headers = host.host()[exe.section_headers_offset..][0 .. exe.sections.len * section_header_size],
        .file_shift = file_shift,
        .size_of_headers = size_of_headers,
        .section_count = section_count,
        .kept_host_sections = host_debug_start,
        .host_number = host_number,
        .sections = sections.items,
        .size_of_image = std.mem.alignForward(u64, debug_rva, exe.section_alignment),
        .symtab_offset = symtab_offset,
        .symbol_count = symbol_count,
        .exception_rva = unwind_rva,
        .exception_size = kept_total,
        .relocation_rva = relocation_rva,
        .relocation_size = relocation_blocks.items.len,
    });
    @memcpy(mapped[@intCast(strtab_offset + long_names_offset)..][0..long_names.items.len], long_names.items);
    std.mem.writeInt(u32, mapped[@intCast(strtab_offset)..][0..4], @intCast(strtab_size), .little);
    timing.finalize_ns = elapsed(std_io, finalize_started);
    const unmap_started = now(std_io);
    unmapped = true;
    try output.finish(mapped);
    timing.unmap_ns = elapsed(std_io, unmap_started);
}

const SymbolRef = unit_walk.SymbolRef;

fn findHostSymbol(context: *const anyopaque, name: []const u8) ?u64 {
    const host: *const HostPrelink.View = @ptrCast(@alignCast(context));
    const symbol = host.findSymbol(name) orelse return null;
    return symbol.rva;
}

/// Where an image's regions land, as image-relative addresses.
const Place = struct {
    block: u64 = 0,
    /// Where each atom of the block goes in it.
    code: PackedBlock = .{},
    /// On arm64, the image's veneers, one per import in import order.
    veneers: u64 = 0,
    data: u64 = 0,
    bss: u64 = 0,
    pdata: u64 = 0,
    xdata: u64 = 0,
    /// Offsets of the image's fragments in the output debug sections:
    /// abbrev, info, line.
    debug: [3]u64 = .{ 0, 0, 0 },
    /// The index of the image's first symbol in the output symbol table.
    first_symbol: u64 = 0,
    /// Offset of the image's names in the output string table.
    strings: u64 = 0,

    fn base(self: Place, region: UnitImage.Region) u64 {
        return switch (region) {
            .block => self.block,
            .data => self.data,
            .bss => self.bss,
            .pdata => self.pdata,
            .xdata => self.xdata,
            .eh_frame => unreachable, // a COFF image carries no DWARF call frame information
            .debug_abbrev => self.debug[0],
            .debug_info => self.debug[1],
            .debug_line => self.debug[2],
        };
    }

    /// The address of symbol `symbol_index` of the image placed here; a
    /// block symbol's atom is reached.
    fn symbolAddress(self: Place, view: UnitImage.View, symbol_index: u32) u64 {
        const symbol = view.symbols()[symbol_index];
        const region: UnitImage.Region = @fromBackingInt(symbol.region);
        if (region != .block) return self.base(region) + symbol.value;
        const atom = view.symbolAtoms()[symbol_index].get().?;
        return self.block + symbol.value - self.code.shift(view, atom);
    }

    /// Where the field of `site` sits in its region: a field in the block
    /// moved with its atom, which is reached.
    fn fieldOffset(self: Place, view: UnitImage.View, site: UnitImage.Site) u64 {
        return if (site.atom.get()) |atom| site.offset - self.code.shift(view, atom) else site.offset;
    }

    /// What the addend of `site`, whose target is in the image, counts from;
    /// null when the target is an atom the link leaves out, which only a
    /// debug field or an unwind entry of a left-out function names.
    fn targetBase(self: Place, view: UnitImage.View, site: UnitImage.Site) ?i64 {
        const region: UnitImage.Region = @fromBackingInt(site.target_region);
        if (region != .block) return @intCast(self.base(region));
        if (!self.code.holds(site.target)) return null;
        return @as(i64, @intCast(self.block)) - @as(i64, @intCast(self.code.shift(view, site.target)));
    }
};

/// A section the link appends.
const OutSection = struct {
    name: []const u8,
    /// The header's name field: the name inline when it fits, else a
    /// string table reference.
    header_name: [8]u8 = @splat(0),
    rva: u64,
    virtual_size: u64,
    /// The bytes the file holds; the rest of the virtual size is zero.
    content_size: u64,
    characteristics: u32,
    raw_offset: u64 = 0,
    /// The host section this one moves, whose header name field it keeps.
    host_index: ?usize = null,
    /// One-based PE section number; zero when the region has no virtual extent.
    number: u16 = 0,

    fn rawSize(self: OutSection) u64 {
        return std.mem.alignForward(u64, self.content_size, page_size);
    }

    /// The image-relative address after the section's pages.
    fn end(self: OutSection) u64 {
        return std.mem.alignForward(u64, self.rva + self.virtual_size, page_size);
    }
};

/// Windows rejects zero-extent section headers. Keep logical placement indices
/// separate from PE numbers so omitted regions cannot shift symbols or directories.
fn numberSections(sections: []OutSection, kept_host_sections: u16) u16 {
    var number = kept_host_sections;
    for (sections) |*section| {
        section.number = 0;
        if (section.virtual_size == 0) continue;
        number += 1;
        section.number = number;
    }
    return number;
}

fn addSection(gpa: Allocator, sections: *std.ArrayList(OutSection), name: []const u8, rva: u64, virtual_size: u64, content_size: u64, characteristics: u32) Allocator.Error!usize {
    try sections.append(gpa, .{ .name = name, .rva = rva, .virtual_size = virtual_size, .content_size = content_size, .characteristics = characteristics });
    return sections.items.len - 1;
}

/// Place every placed image's fragment of `region` after `start` bytes of
/// the output debug section in `slot`; returns the section's size.
fn placeFragments(images: []const ImageInput, order: []const u32, places: []Place, region: UnitImage.Region, slot: usize, start: u64) u64 {
    var size = start;
    for (order) |index| {
        places[index].debug[slot] = size;
        size += images[index].view.regionBytes(region).len;
    }
    return size;
}

/// The bytes a data directory of the host names.
fn hostDirectory(host: HostPrelink.View, exe: HostPrelink.Executable, directory: HostPrelink.Executable.Directory) []const u8 {
    if (directory.size == 0) return &.{};
    const index = exe.sectionOf(directory.rva) orelse unreachable; // the host record was admitted with its directories inside its sections
    const section = exe.sections[index];
    return host.host()[section.raw_offset + (directory.rva - section.rva) ..][0..directory.size];
}

/// Append base relocation blocks for `rvas`, which must be sorted: one
/// block per page, each padded to a word.
fn encodeRelocations(gpa: Allocator, out: *std.ArrayList(u8), rvas: []const u64) Allocator.Error!void {
    var at: usize = 0;
    while (at < rvas.len) {
        const page = rvas[at] & ~(page_size - 1);
        var end = at;
        while (end < rvas.len and rvas[end] & ~(page_size - 1) == page) end += 1;
        const count = end - at;
        const padded = count + (count & 1);
        const block_size: u32 = @intCast(8 + padded * 2);
        var header: [8]u8 = undefined;
        std.mem.writeInt(u32, header[0..4], @intCast(page), .little);
        std.mem.writeInt(u32, header[4..8], block_size, .little);
        try out.appendSlice(gpa, &header);
        for (rvas[at..end]) |rva| {
            var entry: [2]u8 = undefined;
            std.mem.writeInt(u16, &entry, (IMAGE_REL_BASED_DIR64 << 12) | @as(u16, @intCast(rva & (page_size - 1))), .little);
            try out.appendSlice(gpa, &entry);
        }
        if (padded != count) try out.appendSlice(gpa, &.{ 0, 0 });
        at = end;
    }
}

/// Bring the host's debug directory along with the host's section contents:
/// each entry's file pointer moves `file_shift` down the file with the data
/// it points at, and the CodeView entry's record gets the link's build id,
/// whose signature identifies the executable.
fn writeDebugDirectory(out: []u8, host: HostPrelink.View, exe: HostPrelink.Executable, file_shift: u64, id: *const [16]u8) void {
    const directory = exe.directories[HostPrelink.Executable.debug_directory];
    const entries = hostDirectory(host, exe, directory);
    if (entries.len == 0) return;
    const entries_offset = @intFromPtr(entries.ptr) - @intFromPtr(host.host().ptr);
    const out_entries = out[@intCast(entries_offset + file_shift)..][0..entries.len];
    var at: usize = 0;
    while (at + debug_entry_size <= entries.len) : (at += debug_entry_size) {
        const entry = entries[at..][0..debug_entry_size];
        const size = std.mem.readInt(u32, entry[16..20], .little);
        const offset = std.mem.readInt(u32, entry[24..28], .little);
        // Only section contents move; an entry whose data is not in the
        // file points at 0.
        const moved: u64 = if (offset >= exe.size_of_headers) offset + file_shift else offset;
        std.mem.writeInt(u32, out_entries[at..][24..28], @intCast(moved), .little);
        if (std.mem.readInt(u32, entry[12..16], .little) != IMAGE_DEBUG_TYPE_CODEVIEW) continue;
        if (size < 24 or @as(u64, offset) + size > host.trailer.sections_end) continue;
        const record = out[@intCast(moved)..][0..size];
        if (!std.mem.eql(u8, record[0..4], "RSDS")) continue;
        @memcpy(record[4..20], id);
    }
}

const HeaderLayout = struct {
    /// The host's section header table, as it was.
    host_section_headers: []const u8,
    file_shift: u64,
    size_of_headers: u64,
    section_count: u16,
    /// How many of the host's sections keep their places: those before its
    /// DWARF sections.
    kept_host_sections: usize,
    host_number: []const u16,
    sections: []const OutSection,
    size_of_image: u64,
    symtab_offset: u64,
    symbol_count: u64,
    exception_rva: u64,
    exception_size: u64,
    relocation_rva: u64,
    relocation_size: u64,
};

/// Rewrite the headers: the section count and symbol table in the file
/// header; the sizes, directories and image size in the optional header;
/// the host's section headers in their new order, the app's after them.
fn writeHeaders(out: []u8, exe: HostPrelink.Executable, layout: HeaderLayout) void {
    const header = out[exe.coff_header_offset..][0..20];
    std.mem.writeInt(u16, header[2..4], layout.section_count, .little);
    std.mem.writeInt(u32, header[8..12], @intCast(layout.symtab_offset), .little);
    std.mem.writeInt(u32, header[12..16], @intCast(layout.symbol_count), .little);
    const optional = out[exe.coff_header_offset + 20 ..][0..240];
    var size_of_code: u64 = 0;
    var size_of_initialized: u64 = 0;
    var size_of_uninitialized: u64 = 0;
    const headers = out[exe.section_headers_offset..][0 .. @as(usize, layout.section_count) * section_header_size];
    @memset(headers, 0);
    const kept = layout.kept_host_sections;
    for (exe.sections[0..kept], layout.host_number[0..kept], 0..) |section, number, index| {
        const entry = headers[(number - 1) * section_header_size ..][0..section_header_size];
        const raw_offset = if (section.raw_size == 0) 0 else section.raw_offset + layout.file_shift;
        writeSectionHeader(entry, layout.host_section_headers[index * section_header_size ..][0..8], section.rva, section.virtual_size, section.raw_size, raw_offset, section.characteristics);
        countSection(section.characteristics, section.virtual_size, section.raw_size, &size_of_code, &size_of_initialized, &size_of_uninitialized);
    }
    _ = &size_of_code;
    for (layout.sections) |section| {
        if (section.number == 0) continue;
        const entry = headers[(section.number - 1) * section_header_size ..][0..section_header_size];
        const raw_offset = if (section.rawSize() == 0) 0 else section.raw_offset;
        writeSectionHeader(entry, &section.header_name, section.rva, section.virtual_size, section.rawSize(), raw_offset, section.characteristics);
        countSection(section.characteristics, section.virtual_size, section.rawSize(), &size_of_code, &size_of_initialized, &size_of_uninitialized);
    }
    std.mem.writeInt(u32, optional[4..8], @intCast(size_of_code), .little);
    std.mem.writeInt(u32, optional[8..12], @intCast(size_of_initialized), .little);
    std.mem.writeInt(u32, optional[12..16], @intCast(size_of_uninitialized), .little);
    std.mem.writeInt(u32, optional[56..60], @intCast(layout.size_of_image), .little);
    std.mem.writeInt(u32, optional[60..64], @intCast(layout.size_of_headers), .little);
    const exception = optional[112 + HostPrelink.Executable.exception_directory * 8 ..][0..8];
    std.mem.writeInt(u32, exception[0..4], @intCast(if (layout.exception_size == 0) 0 else layout.exception_rva), .little);
    std.mem.writeInt(u32, exception[4..8], @intCast(layout.exception_size), .little);
    const relocation = optional[112 + HostPrelink.Executable.base_relocation_directory * 8 ..][0..8];
    std.mem.writeInt(u32, relocation[0..4], @intCast(if (layout.relocation_size == 0) 0 else layout.relocation_rva), .little);
    std.mem.writeInt(u32, relocation[4..8], @intCast(layout.relocation_size), .little);
}

fn writeSectionHeader(entry: *[section_header_size]u8, name: *const [8]u8, rva: u64, virtual_size: u64, raw_size: u64, raw_offset: u64, characteristics: u32) void {
    @memcpy(entry[0..8], name);
    std.mem.writeInt(u32, entry[8..12], @intCast(virtual_size), .little);
    std.mem.writeInt(u32, entry[12..16], @intCast(rva), .little);
    std.mem.writeInt(u32, entry[16..20], @intCast(raw_size), .little);
    std.mem.writeInt(u32, entry[20..24], @intCast(raw_offset), .little);
    std.mem.writeInt(u32, entry[36..40], characteristics, .little);
}

fn countSection(characteristics: u32, virtual_size: u64, raw_size: u64, code: *u64, initialized: *u64, uninitialized: *u64) void {
    if (characteristics & IMAGE_SCN_CNT_CODE != 0) code.* += raw_size;
    if (characteristics & IMAGE_SCN_CNT_INITIALIZED_DATA != 0) initialized.* += raw_size;
    if (characteristics & IMAGE_SCN_CNT_UNINITIALIZED_DATA != 0) uninitialized.* += virtual_size;
    if (virtual_size > raw_size and characteristics & IMAGE_SCN_CNT_INITIALIZED_DATA != 0) uninitialized.* += virtual_size - raw_size;
}

const Context = struct {
    out: []u8,
    images: []const ImageInput,
    places: []const Place,
    resolved: []const []u64,
    image_base: u64,
    sections: []const OutSection,
    text_index: usize,
    data_index: usize,
    unwind_index: usize,
    debug_index: [3]?usize,
    symtab_offset: u64,
    /// Section numbers of the app's text, data and unwind sections.
    section_numbers: [3]u16,
    reached_atoms: []const []const bool,
    symbol_slots: []const []const collections.OptionalU32,

    /// The file offset of an image-relative address in the app's sections.
    fn fileOffsetOf(self: *const Context, rva: u64) u64 {
        for ([_]usize{ self.text_index, self.data_index, self.unwind_index }) |index| {
            const section = self.sections[index];
            if (rva >= section.rva and rva < section.rva + section.content_size) return section.raw_offset + (rva - section.rva);
        }
        unreachable; // every placed region lies in an app section
    }

    /// The output bytes of `region` of the image placed at `place`.
    fn regionOut(self: *const Context, place: Place, view: UnitImage.View, region: UnitImage.Region) []u8 {
        const len: usize = if (region == .block) @intCast(place.code.size) else view.regionBytes(region).len;
        if (len == 0) return &.{};
        return switch (region) {
            .block, .data, .pdata, .xdata => self.out[@intCast(self.fileOffsetOf(place.base(region)))..][0..len],
            .bss => &.{},
            .eh_frame => unreachable, // a COFF image carries no DWARF call frame information
            .debug_abbrev, .debug_info, .debug_line => self.out[@intCast(self.sections[self.debug_index[debugSlot(region)].?].raw_offset + place.base(region))..][0..len],
        };
    }
};

fn debugSlot(region: UnitImage.Region) usize {
    return switch (region) {
        .debug_abbrev => 0,
        .debug_info => 1,
        .debug_line => 2,
        .block, .data, .bss, .pdata, .xdata, .eh_frame => unreachable, // only debug regions have fragment slots
    };
}

const Task = struct {
    context: *const Context,
    work: union(enum) {
        copies: []const fanout.Copy,
        symbols: fanout.Range,
        sites: fanout.Range,
        /// The veneers of one placed image.
        veneers: u32,
        /// A range of atoms whose resolved references are fixed.
        refs: fanout.Range,
    },
    sites: u64 = 0,
    refs: u64 = 0,
    bytes: u64 = 0,

    pub fn run(opaque_task: *anyopaque, _: base.post_check_task_executor.Worker) ?*anyopaque {
        const self: *Task = @ptrCast(@alignCast(opaque_task));
        switch (self.work) {
            .copies => |list| self.bytes += fanout.runCopies(self.context.out, list),
            .symbols => |range| self.writeSymbols(range),
            .sites => |range| self.applySites(range),
            .veneers => |image| self.writeVeneers(image),
            .refs => |range| self.applyRefs(range),
        }
        return opaque_task;
    }

    fn applyRefs(self: *Task, range: fanout.Range) void {
        const context = self.context;
        const view = context.images[range.image].view;
        const place = context.places[range.image];
        self.refs = place.code.applyRefs(view, context.regionOut(place, view, .block), place.block, range.first, range.count);
    }

    fn writeVeneers(self: *Task, image: u32) void {
        const context = self.context;
        const place = context.places[image];
        const view = context.images[image].view;
        const atoms_reached = context.reached_atoms[image];
        for (context.resolved[image], view.imports(), 0..) |target, import, index| {
            if (!jump_window.importNeedsVeneer(view, import, atoms_reached)) continue;
            const address = place.veneers + index * jump_window.veneer_size;
            // The app region is within 4 GiB of the host.
            if (!jump_window.writeVeneer(context.out[@intCast(context.fileOffsetOf(address))..][0..jump_window.veneer_size], context.image_base + address, context.image_base + target, .checked)) {
                base.invariant("fast dev link invariant violated: the veneer for {s} cannot reach its target", .{view.name(import.name)});
            }
        }
        self.bytes = context.resolved[image].len * jump_window.veneer_size;
    }

    fn writeSymbols(self: *Task, range: fanout.Range) void {
        const context = self.context;
        const view = context.images[range.image].view;
        const place = context.places[range.image];
        const symbols = view.symbols()[range.first..][0..range.count];
        const slots = context.symbol_slots[range.image][range.first..][0..range.count];
        var written: u64 = 0;
        for (symbols, slots, range.first..) |symbol, symbol_slot, symbol_index| {
            // A symbol of code the link left out has no entry.
            const slot = symbol_slot.get() orelse continue;
            const entry = context.out[@intCast(context.symtab_offset + (place.first_symbol + slot) * symbol_size)..][0..symbol_size];
            written += symbol_size;
            const region: UnitImage.Region = @fromBackingInt(symbol.region);
            const section_slot: usize = switch (region) {
                .block => 0,
                .data, .bss => 1,
                .pdata, .xdata => 2,
                .debug_line, .debug_info, .debug_abbrev, .eh_frame => unreachable, // image symbols live only in the block, the data, the zero-fill and the unwind tables
            };
            const section = context.sections[
                switch (section_slot) {
                    0 => context.text_index,
                    1 => context.data_index,
                    else => context.unwind_index,
                }
            ];
            @memset(entry[0..4], 0);
            std.mem.writeInt(u32, entry[4..8], @intCast(place.strings + symbol.name), .little);
            std.mem.writeInt(u32, entry[8..12], @intCast(place.symbolAddress(view, @intCast(symbol_index)) - section.rva), .little);
            std.mem.writeInt(u16, entry[12..14], context.section_numbers[section_slot], .little);
            std.mem.writeInt(u16, entry[14..16], if (@as(UnitImage.SymbolType, @fromBackingInt(symbol.type)) == .func) IMAGE_SYM_DTYPE_FUNCTION else 0, .little);
            entry[16] = if (symbol.flags & UnitImage.symbol_exported != 0) IMAGE_SYM_CLASS_EXTERNAL else IMAGE_SYM_CLASS_STATIC;
            entry[17] = 0;
        }
        self.bytes = written;
    }

    fn applySites(self: *Task, range: fanout.Range) void {
        const context = self.context;
        const view = context.images[range.image].view;
        const place = context.places[range.image];
        const addresses = context.resolved[range.image];
        const atoms_reached = context.reached_atoms[range.image];
        for (view.sites()[range.first..][0..range.count]) |site| {
            if (view.siteAtom(site)) |atom| if (!atoms_reached[atom]) continue;
            const region: UnitImage.Region = @fromBackingInt(site.region);
            const kind: UnitImage.SiteKind = @fromBackingInt(site.kind);
            const out = context.regionOut(place, view, region);
            const offset = place.fieldOffset(view, site);
            const field = out[@intCast(offset)..][0..@intCast(UnitImage.kindWidth(kind))];
            const imported = site.target_region == UnitImage.import_target;
            const target: i64 = if (imported) @intCast(addresses[site.target]) else place.targetBase(view, site) orelse {
                // A debug field naming code the link left out gets the DWARF
                // tombstone; an unwind entry naming it is dropped below.
                std.debug.assert(!region.isAllocated() or region == .pdata or region == .xdata);
                @memset(field, 0);
                continue;
            };
            // Every address in the link is image relative: a relative
            // field or an image-relative one takes it as is, an absolute
            // field of an address adds the image base, and a field naming
            // an offset in a debug section holds the offset.
            const absolute = switch (kind) {
                .abs64, .abs32, .abs32s => targetIsAddress(site),
                .pc32, .branch26, .page21, .pageoff12, .rva32 => false,
            };
            const site_address = place.base(region) + offset;
            var value = target + site.addend + @as(i64, if (absolute) @intCast(context.image_base) else 0);
            // A branch to an import beyond its reach takes the import's
            // veneer; the layout keeps the app region within reach of the
            // host and of itself for every other kind, and debug sections
            // within 32-bit offsets.
            if (kind == .branch26 and imported and !jump_window.branchReaches(site_address, @intCast(value))) {
                if (site.addend != 0) base.invariant("fast dev link invariant violated: a veneered branch has an addend", .{});
                value = @intCast(place.veneers + site.target * jump_window.veneer_size);
            }
            if (!UnitImage.applySite(field, kind, value, site_address)) {
                base.invariant("fast dev link invariant violated: a patch site's value does not fit its field", .{});
            }
        }
        self.sites = range.count;
    }
};

/// Whether a site's target is an address in the executable rather than an
/// offset in a debug section.
fn targetIsAddress(site: UnitImage.Site) bool {
    if (site.target_region == UnitImage.import_target) return true;
    return @as(UnitImage.Region, @fromBackingInt(site.target_region)).isAllocated();
}

fn now(std_io: std.Io) i96 {
    return std.Io.Timestamp.now(std_io, .awake).nanoseconds;
}

fn elapsed(std_io: std.Io, started: i96) u64 {
    return @intCast(@max(0, now(std_io) - started));
}

test "base relocation blocks group words by page and pad to a word" {
    const allocator = std.testing.allocator;
    var out: std.ArrayList(u8) = .empty;
    defer out.deinit(allocator);
    try encodeRelocations(allocator, &out, &.{ 0x1008, 0x1010, 0x1ff8, 0x3000 });
    // Page 0x1000: three entries and a pad; page 0x3000: one and a pad.
    try std.testing.expectEqual(@as(usize, 8 + 8 + 8 + 4), out.items.len);
    try std.testing.expectEqual(@as(u32, 0x1000), std.mem.readInt(u32, out.items[0..4], .little));
    try std.testing.expectEqual(@as(u32, 16), std.mem.readInt(u32, out.items[4..8], .little));
    try std.testing.expectEqual(@as(u16, (IMAGE_REL_BASED_DIR64 << 12) | 0x008), std.mem.readInt(u16, out.items[8..10], .little));
    try std.testing.expectEqual(@as(u16, (IMAGE_REL_BASED_DIR64 << 12) | 0xff8), std.mem.readInt(u16, out.items[12..14], .little));
    try std.testing.expectEqual(@as(u16, 0), std.mem.readInt(u16, out.items[14..16], .little));
    try std.testing.expectEqual(@as(u32, 0x3000), std.mem.readInt(u32, out.items[16..20], .little));
    try std.testing.expectEqual(@as(u32, 12), std.mem.readInt(u32, out.items[20..24], .little));
}

test "PE headers omit empty regions and retain zero-fill-only sections" {
    var sections = [_]OutSection{
        .{ .name = text_section_name, .rva = 0x1000, .virtual_size = 1, .content_size = 1, .raw_offset = 0x1000, .characteristics = IMAGE_SCN_CNT_CODE | IMAGE_SCN_MEM_READ | IMAGE_SCN_MEM_EXECUTE },
        .{ .name = data_section_name, .rva = 0x2000, .virtual_size = 0, .content_size = 0, .raw_offset = 0x2000, .characteristics = IMAGE_SCN_CNT_INITIALIZED_DATA | IMAGE_SCN_MEM_READ | IMAGE_SCN_MEM_WRITE },
        .{ .name = ".bss", .rva = 0x2000, .virtual_size = 16, .content_size = 0, .raw_offset = 0x2000, .characteristics = IMAGE_SCN_CNT_UNINITIALIZED_DATA | IMAGE_SCN_MEM_READ | IMAGE_SCN_MEM_WRITE },
        .{ .name = unwind_section_name, .rva = 0x3000, .virtual_size = 12, .content_size = 12, .raw_offset = 0x2000, .characteristics = IMAGE_SCN_CNT_INITIALIZED_DATA | IMAGE_SCN_MEM_READ },
        .{ .name = ".rocrelo", .rva = 0x4000, .virtual_size = 0, .content_size = 0, .raw_offset = 0x3000, .characteristics = IMAGE_SCN_CNT_INITIALIZED_DATA | IMAGE_SCN_MEM_READ },
    };
    for (&sections) |*section| @memcpy(section.header_name[0..section.name.len], section.name);
    // Section numbers are shared with symbol output, not logical array indices.
    try std.testing.expectEqual(@as(u16, 7), numberSections(&sections, 4));
    for (sections, [_]u16{ 5, 0, 6, 7, 0 }) |section, expected| try std.testing.expectEqual(expected, section.number);
    const count = numberSections(&sections, 0);
    try std.testing.expectEqual(@as(u16, 3), count);

    var out: [4096]u8 = @splat(0);
    const exe: HostPrelink.Executable = .{
        .machine = HostPrelink.IMAGE_FILE_MACHINE_AMD64,
        .coff_header_offset = 0,
        .optional_header_size = 240,
        .section_headers_offset = 260,
        .sections = &.{},
        .image_base = 0x140000000,
        .section_alignment = 4096,
        .file_alignment = 4096,
        .size_of_headers = 4096,
        .size_of_image = 0x4000,
        .symtab_offset = 0,
        .symbol_count = 0,
        .directories = @splat(.{ .rva = 0, .size = 0 }),
    };
    writeHeaders(&out, exe, .{
        .host_section_headers = &.{},
        .file_shift = 0,
        .size_of_headers = 4096,
        .section_count = count,
        .kept_host_sections = 0,
        .host_number = &.{},
        .sections = &sections,
        .size_of_image = 0x4000,
        .symtab_offset = 0,
        .symbol_count = 0,
        .exception_rva = 0x3000,
        .exception_size = 12,
        .relocation_rva = 0x4000,
        .relocation_size = 0,
    });
    try std.testing.expectEqual(@as(u16, 3), std.mem.readInt(u16, out[2..4], .little));
    for ([_]usize{ 0, 2, 3 }, 0..) |logical, physical| {
        const section = sections[logical];
        const header = out[exe.section_headers_offset + physical * section_header_size ..][0..section_header_size];
        try std.testing.expectEqualStrings(&section.header_name, header[0..8]);
        try std.testing.expectEqual(@as(u32, @intCast(section.virtual_size)), std.mem.readInt(u32, header[8..12], .little));
        try std.testing.expectEqual(@as(u32, @intCast(section.rva)), std.mem.readInt(u32, header[12..16], .little));
        try std.testing.expectEqual(@as(u32, @intCast(section.rawSize())), std.mem.readInt(u32, header[16..20], .little));
        try std.testing.expectEqual(@as(u32, @intCast(if (section.rawSize() == 0) 0 else section.raw_offset)), std.mem.readInt(u32, header[20..24], .little));
    }
    // Empty relocation output leaves no directory; unwind RVAs do not move.
    const optional = out[20..260];
    try std.testing.expectEqual(@as(u32, 0x3000), std.mem.readInt(u32, optional[112 + HostPrelink.Executable.exception_directory * 8 ..][0..4], .little));
    try std.testing.expectEqual(@as(u32, 0), std.mem.readInt(u32, optional[112 + HostPrelink.Executable.base_relocation_directory * 8 ..][0..4], .little));
    try std.testing.expectEqual(@as(u32, 16), std.mem.readInt(u32, optional[12..16], .little));
}

test "a host's debug directory follows its sections down the file" {
    const allocator = std.testing.allocator;
    // `.rdata` holds a CodeView debug entry and the RSDS record it points at.
    const rdata_rva: u32 = 2 * page_size;
    var rdata: [debug_entry_size + 24]u8 = @splat(0);
    std.mem.writeInt(u32, rdata[12..16], IMAGE_DEBUG_TYPE_CODEVIEW, .little);
    std.mem.writeInt(u32, rdata[16..20], 24, .little);
    std.mem.writeInt(u32, rdata[20..24], rdata_rva + debug_entry_size, .little);
    std.mem.writeInt(u32, rdata[24..28], rdata_rva + debug_entry_size, .little);
    @memcpy(rdata[debug_entry_size..][0..4], "RSDS");
    const exe_bytes = try HostPrelink.TestExecutable.encode(allocator, &.{
        .{ .name = ".text", .bytes = &@as([16]u8, @splat(0x90)), .characteristics = IMAGE_SCN_CNT_CODE | IMAGE_SCN_MEM_EXECUTE | IMAGE_SCN_MEM_READ },
        .{ .name = ".rdata", .bytes = &rdata, .characteristics = IMAGE_SCN_CNT_INITIALIZED_DATA | IMAGE_SCN_MEM_READ },
    }, &.{});
    defer allocator.free(exe_bytes);
    const directory = exe_bytes[0x80 + 4 + 20 + 112 + HostPrelink.Executable.debug_directory * 8 ..][0..8];
    std.mem.writeInt(u32, directory[0..4], rdata_rva, .little);
    std.mem.writeInt(u32, directory[4..8], debug_entry_size, .little);
    const record = try HostPrelink.finish(allocator, exe_bytes, &.{}, &.{});
    defer allocator.free(record);
    const host = try HostPrelink.View.init(record);
    var parsed: HostPrelink.Executable.Parsed = undefined;
    const exe = try parsed.parse(host.host());

    // The headers grew a page, so the section contents lie a page further.
    const out = try allocator.alloc(u8, host.host().len + page_size);
    defer allocator.free(out);
    @memset(out, 0);
    @memcpy(out[exe.size_of_headers + page_size ..][0 .. host.host().len - exe.size_of_headers], host.host()[exe.size_of_headers..]);
    const id: [16]u8 = @splat(0xab);
    writeDebugDirectory(out, host, exe, page_size, &id);
    const entry = out[rdata_rva + page_size ..][0..debug_entry_size];
    const pointer = std.mem.readInt(u32, entry[24..28], .little);
    try std.testing.expectEqual(@as(u32, rdata_rva + page_size + debug_entry_size), pointer);
    try std.testing.expectEqualStrings("RSDS", out[pointer..][0..4]);
    try std.testing.expectEqualSlices(u8, &id, out[pointer + 4 ..][0..16]);
}
