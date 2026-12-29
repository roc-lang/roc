//! The patch link of a fast dev link of an ELF executable (Linux, FreeBSD or
//! NetBSD, x86_64 or AArch64): the
//! executable is the pre-linked host's bytes (`host_prelink.zig`) followed
//! by the app region, made of the unit images (`backend.dev.UnitImage`) the
//! program reaches and the support image, placed at addresses that are a
//! pure function of the images and their keys.
//!
//! The app region is two segments: one read-and-execute segment holding
//! the `provides` windows and every image's code block (text, then its
//! read-only data, without the atoms the program does not reach, after a
//! veneer per import on AArch64, `jump_window`), then the call frame
//! information of the host and the placed code with its index,
//! `eh_frame_link.zig`), and one read-write segment
//! holding every image's data and zero-fill. Every reference left in an
//! image is a patch site the link fills; an import resolves first inside
//! the app region, then against the host's kept symbols, and an AArch64
//! branch that cannot reach its import takes the import's veneer. A
//! reference an image resolved between two of its atoms is fixed again
//! only when dropping unreached atoms changed what its field encodes
//! (`UnitImage.RefKind.moved`). Symbols and the debug information of the
//! code the link places (`debug_link.zig`) are appended after the segments,
//! with the host's own, under a rebuilt section header table.
//!
//! The output file is written through a shared mapping of the file, whose
//! blocks are allocated before any write so running out of room is reported
//! rather than faulted, one task per image on the compilation's post-check
//! executor. Every write lands in the
//! writing task's own region: a fixup writes into the referring site,
//! never into the referent, and every region an image owns is disjoint from
//! every other image's. The host's words, the windows and the file tail
//! belong to the coordinating thread.
const std = @import("std");
const base = @import("base");
const collections = @import("collections");
const backend = @import("backend");
const host_prelink = @import("host_prelink.zig");
const unit_walk = @import("unit_walk.zig");
const fanout = @import("patch_fanout.zig");
const link_output = @import("link_output.zig");
const jump_window = @import("jump_window.zig");
const eh_frame_link = @import("eh_frame_link.zig");
const debug_link = @import("debug_link.zig");

const Allocator = std.mem.Allocator;
const UnitImage = backend.dev.UnitImage;
const eh_frame = backend.dev.object.eh_frame;
const gnu_property = backend.dev.object.gnu_property;
const Executor = base.post_check_task_executor.Executor;

const page_size: u64 = 4096;
/// An AArch64 kernel may run with 4, 16 or 64 KiB pages; a segment boundary
/// congruent modulo 64 KiB loads under any of them, as LLD's own AArch64
/// layout does.
const aarch64_segment_align: u64 = 65536;
const sym_size = 24;
const PT_LOAD = 1;
const PT_GNU_EH_FRAME = 0x6474e550;
const PF_X = 1;
const PF_W = 2;
const PF_R = 4;
const SHT_PROGBITS = 1;
const SHT_SYMTAB = 2;
const SHT_STRTAB = 3;
const SHT_NOBITS = 8;
const SHF_WRITE = 0x1;
const SHF_ALLOC = 0x2;
const SHF_EXECINSTR = 0x4;
const STB_LOCAL = 0;

/// One image to place.
pub const ImageInput = unit_walk.ImageInput;

/// Everything a patch link reads.
pub const Inputs = struct {
    host: host_prelink.View,
    /// The builtins and the Boxy runtime.
    support: ImageInput,
    /// Every unit of the program; `root` indexes the root unit.
    units: []const ImageInput,
    root: usize,
    /// Symbols the host must provide when the app imports them: the
    /// platform's hosted symbols and the runtime set. Sorted.
    host_required: []const []const u8,
    /// Where the stored images the units' pool imports name are.
    pool: unit_walk.PoolSource,
};

/// Where the time went, for `--timings`.
pub const Timing = struct {
    layout_ns: u64 = 0,
    fan_out_ns: u64 = 0,
    finalize_ns: u64 = 0,
    /// Completing and releasing the output's mapping.
    unmap_ns: u64 = 0,
    images_placed: u64 = 0,
    bytes_written: u64 = 0,
    sites_patched: u64 = 0,
    /// Resolved references between atoms re-fixed after compaction.
    refs_fixed: u64 = 0,
    /// Bytes of unreached atoms the output does without.
    hole_bytes: u64 = 0,
    /// Stored images the units name, the ones the link placed, and their
    /// bytes (design.md "Constant Pool").
    pool_named: u64 = 0,
    pool_placed: u64 = 0,
    pool_bytes: u64 = 0,
};

/// Why a patch link failed.
pub const LinkError = Allocator.Error || error{
    /// The app imports a symbol the host must provide and does not. The
    /// names are in `Outcome.missing`.
    MissingHostSymbols,
    /// A `provides` data value is larger than its window.
    ProvidedValueTooLarge,
    /// The app region is too large for 32-bit displacements to the host.
    ProgramTooLarge,
} || OutputFile.Error;

/// What a failed patch link reports beyond its error.
pub const Outcome = struct {
    missing: []const []const u8 = &.{},
    /// The provided data symbol larger than its window, for
    /// `ProvidedValueTooLarge`; allocated from the arena.
    too_large: ?struct { symbol: []const u8, size: u64 } = null,
};

/// Link `inputs` into `output`, whose first `host.host().len` bytes already
/// hold the host. `missing` lists the host symbols the app imports and the
/// host lacks when the link fails with `MissingHostSymbols`, allocated from
/// `arena`.
pub fn link(gpa: Allocator, arena: Allocator, std_io: std.Io, inputs: Inputs, output: *OutputFile, executor: ?Executor, timing: *Timing, outcome: *Outcome) LinkError!void {
    const layout_started = now(std_io);
    var images: std.ArrayList(ImageInput) = .empty;
    defer images.deinit(gpa);
    try images.append(gpa, inputs.support);
    try images.appendSlice(gpa, inputs.units);
    const root_image = inputs.root + 1;

    // Every export of every image, by name (`unit_walk.collectExports`).
    var exports = try unit_walk.collectExports(gpa, images.items);
    defer exports.deinit(gpa);

    // What the program reaches, atom by atom, from the `provides` symbols:
    // an image is placed when one of its atoms is reached, and within it
    // only the reached atoms' bytes are written. Every import of a reached
    // image is resolved, the app region first, then the host.
    const host_view = inputs.host;
    var pool: unit_walk.Pool = .{ .source = inputs.pool };
    defer pool.deinit(gpa);
    var walk: unit_walk.Walk = .{ .gpa = gpa, .images = images.items, .resolver = .{ .exports = &exports, .host = .{ .context = &host_view, .find = findHostSymbol }, .host_required = inputs.host_required, .pool = &pool } };
    defer walk.deinit();
    try walk.init();
    // The link step rejects a program that lacks a `provides` symbol, so
    // each resolves to an export.
    for (0..inputs.host.provideCount()) |index| {
        const found = exports.get(inputs.host.provideName(index)) orelse base.invariant("fast dev link invariant violated: no unit image defines the provided symbol {s}", .{inputs.host.provideName(index)});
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
    const reached_atoms = try gpa.alloc([]const bool, images.items.len);
    defer gpa.free(reached_atoms);
    for (walk.states, reached_atoms) |state, *atoms| atoms.* = if (state) |placed| placed.atoms else &.{};

    // A fixed executable's provided values must fit their fixed windows;
    // section-backed windows are sized by their definitions.
    const provided = try gpa.alloc(SymbolRef, inputs.host.provideCount());
    defer gpa.free(provided);
    for (provided, 0..) |*slot, index| {
        const name = inputs.host.provideName(index);
        slot.* = exports.get(name) orelse unreachable; // the walk above resolved every provided symbol
        const symbol = images.items[slot.image].view.symbols()[slot.symbol];
        if (!inputs.host.hasWindowSections() and @as(UnitImage.SymbolType, @fromBackingInt(symbol.type)) != .func and symbol.size > host_prelink.provide_window) {
            outcome.too_large = .{ .symbol = try arena.dupe(u8, name), .size = symbol.size };
            return error.ProvidedValueTooLarge;
        }
    }

    // Layout.
    const host = inputs.host;
    const arm64 = host.arm64();
    const segment_align: u64 = if (arm64) aarch64_segment_align else page_size;
    const host_size = host.host().len;
    const provide_count = host.provideCount();
    const host_symtab: ?host_prelink.SectionHeader = if (host.header.symtab_index != 0) host.section(host.header.symtab_index) else null;
    const host_strtab: ?host_prelink.SectionHeader = if (host.header.symtab_index != 0) host.section(host.header.strtab_index) else null;
    // A host with a symbol table ends with its string table, and the app's
    // names follow it in place; the app's segments come after them.
    var app_strings: u64 = 0;
    for (order.items) |index| app_strings += images.items[index].view.strings().len;
    if (host_strtab) |strtab| std.debug.assert(strtab.offset + strtab.size == host_size);
    const app_offset = std.mem.alignForward(u64, host_size + (if (host_strtab != null) app_strings else 0), segment_align);
    const places = try gpa.alloc(Place, images.items.len);
    defer gpa.free(places);
    @memset(places, .{});
    defer for (places) |place| if (place.atoms.len != 0) gpa.free(place.atoms);
    // The output keeps the host's Branch Target Identification claim only
    // when every placed image makes it too (design.md "Branch Target
    // Identification"). Stored pool images hold only data.
    const guarded = host.btiFeatureOffset() != null and for (order.items) |index| {
        if (!images.items[index].view.branchTargetIdentification()) break false;
    } else true;
    const branch_reach = assumedBranchReach();
    var landings: Landings = .{};
    defer landings.deinit(gpa);
    if (guarded) try landings.plan(gpa, images.items, walk.states, order.items, branch_reach);
    // Fixed provide windows open the app region; section-backed windows
    // are in the host, independently of whether it is an executable.
    var rx_size: u64 = if (host.hasWindowSections()) 0 else std.mem.alignForward(u64, provide_count * host_prelink.provide_window, page_size);
    for (order.items) |index| {
        const view = images.items[index].view;
        // An image's veneers and landing stubs end where its block starts,
        // which is where its code does, so the size of its data never puts
        // them out of its branches' reach.
        const veneers_size: u64 = if (arm64) view.imports().len * jump_window.veneer_size else 0;
        const landings_size = landings.countOf(index) * jump_window.landing_stub_size;
        rx_size = std.mem.alignForward(u64, rx_size + veneers_size + landings_size, page_size);
        places[index].block = host_prelink.app_base + rx_size;
        places[index].landings = places[index].block - landings_size;
        places[index].veneers = places[index].landings - veneers_size;
        const compact = try compactAtoms(gpa, view, reached_atoms[index]);
        places[index].atoms = compact.offsets;
        places[index].block_size = compact.size;
        timing.hole_bytes += view.block().len - compact.size;
        rx_size += compact.size;
    }
    // A position-independent image's dynamic relocation table, the host's entries then
    // one relative relocation per absolute word the app holds, follows the
    // code.
    var rela_vaddr: u64 = 0;
    var rela_size: u64 = 0;
    if (host.positionIndependent()) {
        var count: u64 = 0;
        for (order.items) |index| count += relativeSiteCount(images.items[index].view, reached_atoms[index], null);
        count += pool.pointerCount();
        for (provided, host.windows()) |found, window| {
            if (window.kind != @backingInt(host_prelink.ProvideKind.data)) continue;
            const view = images.items[found.image].view;
            if (valueRange(view, found, window)) |range|
                count += relativeSiteCount(view, reached_atoms[found.image], range);
        }
        rx_size = std.mem.alignForward(u64, rx_size, 8);
        rela_vaddr = host_prelink.app_base + rx_size;
        rela_size = host.header.rela_size + count * rela_size_bytes;
        rx_size += rela_size;
    }
    // The call frame information: the host's records, moved here, then
    // each placed image's kept records, then a terminator, and the index
    // over all of their FDEs that `PT_GNU_EH_FRAME` names. The records
    // are contiguous, as unwinders walk them.
    // The host's part is what its prelink recorded of it, so a link reads
    // none of its records.
    const host_records = host.ehRecords();
    const eh_records = try gpa.alloc(eh_frame_link.ImageRecords, images.items.len);
    @memset(eh_records, .{});
    defer {
        for (eh_records) |*records| records.deinit(gpa);
        gpa.free(eh_records);
    }
    var app_fde_count: u64 = 0;
    for (order.items) |index| {
        eh_records[index] = try eh_frame_link.ImageRecords.plan(gpa, images.items[index].view, reached_atoms[index]);
        app_fde_count += eh_records[index].fde_count;
    }
    const fde_count = host.ehIndex().len + app_fde_count;
    const app_fdes = try gpa.alloc(eh_frame_link.PlacedFde, @intCast(app_fde_count));
    defer gpa.free(app_fdes);
    var eh_frame_vaddr: u64 = 0;
    var eh_frame_size: u64 = 0;
    var eh_frame_hdr_vaddr: u64 = 0;
    const eh_frame_hdr_size: u64 = if (fde_count != 0) eh_frame_link.headerSize(fde_count) else 0;
    if (fde_count != 0) {
        rx_size = std.mem.alignForward(u64, rx_size, 8);
        eh_frame_vaddr = host_prelink.app_base + rx_size;
        eh_frame_size = host_records.len;
        for (order.items) |index| {
            places[index].eh_frame = eh_frame_vaddr + eh_frame_size;
            places[index].eh_frame_size = eh_records[index].size;
            eh_frame_size += eh_records[index].size;
        }
        eh_frame_size += eh_frame_link.terminator.len;
        rx_size += eh_frame_size;
        rx_size = std.mem.alignForward(u64, rx_size, 4);
        eh_frame_hdr_vaddr = host_prelink.app_base + rx_size;
        rx_size += eh_frame_hdr_size;
    }
    const rw_offset = std.mem.alignForward(u64, app_offset + rx_size, segment_align);
    const rw_base = host_prelink.app_base + (rw_offset - app_offset);
    var rw_file_size: u64 = 0;
    for (order.items) |index| {
        const view = images.items[index].view;
        if (view.data().len == 0) continue;
        rw_file_size = std.mem.alignForward(u64, rw_file_size, page_size);
        places[index].data = rw_base + rw_file_size;
        rw_file_size += view.data().len;
    }
    // The constant pool follows the images' data.
    rw_file_size = std.mem.alignForward(u64, rw_file_size, pool.alignment);
    const pool_base = rw_base + rw_file_size;
    rw_file_size += pool.size;
    var rw_mem_size = rw_file_size;
    for (order.items) |index| {
        const view = images.items[index].view;
        if (view.bssSize() == 0) continue;
        rw_mem_size = std.mem.alignForward(u64, rw_mem_size, @max(view.bssAlign(), 16));
        places[index].bss = rw_base + rw_mem_size;
        rw_mem_size += view.bssSize();
    }
    if (rw_base + rw_mem_size - host_prelink.app_base > std.math.maxInt(i32) - host_prelink.app_base) return error.ProgramTooLarge;

    // The file tail: debug sections, symbols, section names, headers.
    var tail_at = rw_offset + rw_file_size;
    for (order.items) |index| places[index].debug_kept = .plan(images.items[index].view, reached_atoms[index]);
    const debug_host_index = [_]u32{ host.header.debug_abbrev_index, host.header.debug_info_index, host.header.debug_line_index };
    var debug_offsets: [3]u64 = undefined;
    var debug_sizes: [3]u64 = undefined;
    for (debug_host_index, 0..) |host_index, slot| {
        debug_offsets[slot] = tail_at;
        var size: u64 = if (host_index != 0) host.section(host_index).size else 0;
        for (order.items) |index| {
            places[index].debug[slot] = size;
            size += places[index].debug_kept.sizes[slot];
        }
        debug_sizes[slot] = size;
        tail_at += size;
    }
    // Symbols of code the link leaves out get no entry: each placed
    // image's symbol table index maps to its entry's position among the
    // image's kept symbols, absent for an omitted one.
    const symbol_slots = try gpa.alloc([]collections.OptionalU32, images.items.len);
    @memset(symbol_slots, &.{});
    defer {
        for (order.items) |index| gpa.free(symbol_slots[index]);
        gpa.free(symbol_slots);
    }
    var app_symbol_count: u64 = 0;
    var strtab_size: u64 = if (host_strtab) |strtab| strtab.size else 1;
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
        places[index].first_symbol = 1 + app_symbol_count;
        app_symbol_count += kept;
        places[index].strings = strtab_size;
        strtab_size += view.strings().len;
    }
    const host_symbol_count: u64 = if (host_symtab) |symtab| symtab.size / sym_size else 0;
    const symtab_count = 1 + app_symbol_count + (if (host_symbol_count == 0) 0 else host_symbol_count - 1);
    tail_at = std.mem.alignForward(u64, tail_at, 8);
    const symtab_offset = tail_at;
    tail_at += symtab_count * sym_size;
    const strtab_offset = if (host_strtab) |strtab| strtab.offset else tail_at;
    if (host_strtab == null) tail_at += strtab_size;

    // Section headers: the host's, then the app's, then any the host lacks.
    const host_names = host.section(host.header.shstrndx);
    var names: std.ArrayList(u8) = .empty;
    defer names.deinit(gpa);
    try names.appendSlice(gpa, host.host()[@intCast(host_names.offset)..][0..@intCast(host_names.size)]);
    var headers: std.ArrayList(host_prelink.SectionHeader) = .empty;
    defer headers.deinit(gpa);
    for (0..host.header.shnum) |index| try headers.append(gpa, host.section(@intCast(index)));
    const text_index: u32 = @intCast(headers.items.len);
    try headers.append(gpa, .{ .name = try addName(gpa, &names, ".text.roc"), .type = SHT_PROGBITS, .flags = SHF_ALLOC | SHF_EXECINSTR, .addr = host_prelink.app_base, .offset = app_offset, .size = rx_size, .link = 0, .info = 0, .addralign = segment_align, .entsize = 0 });
    const data_index: u32 = @intCast(headers.items.len);
    try headers.append(gpa, .{ .name = try addName(gpa, &names, ".data.roc"), .type = SHT_PROGBITS, .flags = SHF_ALLOC | SHF_WRITE, .addr = rw_base, .offset = rw_offset, .size = rw_file_size, .link = 0, .info = 0, .addralign = segment_align, .entsize = 0 });
    const bss_index: u32 = @intCast(headers.items.len);
    try headers.append(gpa, .{ .name = try addName(gpa, &names, ".bss.roc"), .type = SHT_NOBITS, .flags = SHF_ALLOC | SHF_WRITE, .addr = rw_base + rw_file_size, .offset = rw_offset + rw_file_size, .size = rw_mem_size - rw_file_size, .link = 0, .info = 0, .addralign = 16, .entsize = 0 });
    const debug_names = [_][]const u8{ ".debug_abbrev", ".debug_info", ".debug_line" };
    for (debug_host_index, debug_names, 0..) |host_index, debug_name, slot| {
        const header: host_prelink.SectionHeader = .{ .name = 0, .type = SHT_PROGBITS, .flags = 0, .addr = 0, .offset = debug_offsets[slot], .size = debug_sizes[slot], .link = 0, .info = 0, .addralign = 1, .entsize = 0 };
        if (host_index != 0) {
            headers.items[host_index].offset = header.offset;
            headers.items[host_index].size = header.size;
        } else if (debug_sizes[slot] != 0) {
            var added = header;
            added.name = try addName(gpa, &names, debug_name);
            try headers.append(gpa, added);
        }
    }
    if (fde_count != 0) {
        const unwind = [_]struct { index: u32, name: []const u8, vaddr: u64, size: u64, alignment: u64 }{
            .{ .index = host.header.eh_frame_index, .name = ".eh_frame", .vaddr = eh_frame_vaddr, .size = eh_frame_size, .alignment = 8 },
            .{ .index = host.header.eh_frame_hdr_index, .name = ".eh_frame_hdr", .vaddr = eh_frame_hdr_vaddr, .size = eh_frame_hdr_size, .alignment = 4 },
        };
        for (unwind) |section| {
            const offset = app_offset + (section.vaddr - host_prelink.app_base);
            if (section.index != 0) {
                const header = &headers.items[section.index];
                header.addr = section.vaddr;
                header.offset = offset;
                header.size = section.size;
            } else {
                try headers.append(gpa, .{ .name = try addName(gpa, &names, section.name), .type = SHT_PROGBITS, .flags = SHF_ALLOC, .addr = section.vaddr, .offset = offset, .size = section.size, .link = 0, .info = 0, .addralign = section.alignment, .entsize = 0 });
            }
        }
    }
    const first_global = 1 + app_symbol_count + (if (host_symtab) |symtab| symtab.info -| 1 else 0);
    if (host_symtab != null) {
        const symtab = &headers.items[host.header.symtab_index];
        symtab.offset = symtab_offset;
        symtab.size = symtab_count * sym_size;
        symtab.info = @intCast(first_global);
        const strtab = &headers.items[host.header.strtab_index];
        strtab.offset = strtab_offset;
        strtab.size = strtab_size;
    } else {
        const strtab_index: u32 = @intCast(headers.items.len + 1);
        try headers.append(gpa, .{ .name = try addName(gpa, &names, ".symtab"), .type = SHT_SYMTAB, .flags = 0, .addr = 0, .offset = symtab_offset, .size = symtab_count * sym_size, .link = strtab_index, .info = @intCast(first_global), .addralign = 8, .entsize = sym_size });
        try headers.append(gpa, .{ .name = try addName(gpa, &names, ".strtab"), .type = SHT_STRTAB, .flags = 0, .addr = 0, .offset = strtab_offset, .size = strtab_size, .link = 0, .info = 0, .addralign = 1, .entsize = 0 });
    }
    const shstrtab_offset = tail_at;
    tail_at += names.items.len;
    headers.items[host.header.shstrndx].offset = shstrtab_offset;
    headers.items[host.header.shstrndx].size = names.items.len;
    tail_at = std.mem.alignForward(u64, tail_at, 8);
    const shoff = tail_at;
    tail_at += headers.items.len * 64;
    const file_size = tail_at;

    // Import addresses, now that every image has its place.
    const resolved = try gpa.alloc([]u64, images.items.len);
    @memset(resolved, &.{});
    defer {
        for (order.items) |index| gpa.free(resolved[index]);
        gpa.free(resolved);
    }
    for (order.items) |index| {
        const state = walk.states[index].?;
        resolved[index] = try gpa.alloc(u64, state.targets.len);
        for (state.targets, resolved[index], 0..) |target, *address, import| {
            address.* = switch (target) {
                .app => |found| app: {
                    const target_view = images.items[found.image].view;
                    const atom = target_view.symbolAtoms()[found.symbol];
                    // An import no reached atom names resolves to a symbol
                    // of an image the link may not place, or an atom it may
                    // leave out; no placed field reads it.
                    const target_atoms = reached_atoms[found.image];
                    if (target_atoms.len == 0 or (if (atom.get()) |present| !target_atoms[present] else false)) {
                        std.debug.assert(!state.imports_used[import]);
                        break :app 0;
                    }
                    break :app places[found.image].symbolAddress(target_view, found.symbol);
                },
                .host => |vaddr| vaddr,
                .missing => unreachable, // a missing host symbol failed the link above
                .pool => |entry| pool.address(entry, pool_base),
            };
        }
    }
    try output.resize(file_size);
    const mapped = try output.map(file_size);
    var unmapped = false;
    defer if (!unmapped) output.unmap(mapped);
    timing.layout_ns = elapsed(std_io, layout_started);

    // Fan-out, in two waves of bounded tasks: first every byte copy and
    // every symbol entry, then every patch site, which writes into bytes
    // the first wave copied.
    const fan_out_started = now(std_io);
    const context: Context = .{
        .out = mapped,
        .host = host,
        .states = walk.states,
        .guarded = guarded,
        .landings = &landings,
        .branch_reach = branch_reach,
        .images = images.items,
        .places = places,
        .resolved = resolved,
        .app_offset = app_offset,
        .rw_offset = rw_offset,
        .rw_base = rw_base,
        .debug_offsets = debug_offsets,
        .symtab_offset = symtab_offset,
        .strtab_offset = strtab_offset,
        .section_index = .{ text_index, data_index, bss_index },
        .reached_atoms = reached_atoms,
        .symbol_slots = symbol_slots,
    };
    var copy_list: std.ArrayList(fanout.Copy) = .empty;
    defer copy_list.deinit(gpa);
    var symbol_ranges: std.ArrayList(fanout.Range) = .empty;
    defer symbol_ranges.deinit(gpa);
    var site_ranges: std.ArrayList(fanout.Range) = .empty;
    defer site_ranges.deinit(gpa);
    var ref_ranges: std.ArrayList(fanout.Range) = .empty;
    defer ref_ranges.deinit(gpa);
    for (order.items) |index| {
        const view = images.items[index].view;
        const place = places[index];
        // Only reached atoms of the block are written, each run of them to
        // where the compacted block puts it.
        const atoms_reached = reached_atoms[index][0..view.atoms().len];
        var atom: u32 = 0;
        while (atom < atoms_reached.len) {
            if (!atoms_reached[atom]) {
                atom += 1;
                continue;
            }
            const first_atom = atom;
            const first = view.atomRange(atom).start;
            while (atom < atoms_reached.len and atoms_reached[atom]) atom += 1;
            const end = view.atomRange(atom - 1).end;
            try fanout.addCopies(gpa, &copy_list, view.block()[first..end], context.fileOffsetOf(place.block) + place.atoms[first_atom].get().?);
        }
        if (view.data().len != 0) try fanout.addCopies(gpa, &copy_list, view.data(), context.fileOffsetOf(place.data));
        try fanout.addCopies(gpa, &copy_list, view.strings(), strtab_offset + place.strings);
        try fanout.addRanges(gpa, &symbol_ranges, index, view.symbols().len);
        try fanout.addRanges(gpa, &site_ranges, index, view.sitesOutsideEhFrame().len);
        try fanout.addRanges(gpa, &ref_ranges, index, view.atoms().len);
    }
    if (host_symtab) |symtab| try fanout.addCopies(gpa, &copy_list, hostBytes(host, symtab.offset + sym_size, symtab.size -| sym_size), symtab_offset + (1 + app_symbol_count) * sym_size);
    // Each kept stored image, once, its pointer words relocated as it is
    // copied.
    pool.write(mapped[@intCast(context.fileOffsetOf(pool_base))..][0..@intCast(pool.size)], pool_base);
    for (debug_host_index, 0..) |host_index, slot| {
        if (host_index != 0) try fanout.addCopies(gpa, &copy_list, hostBytes(host, host.section(host_index).offset, host.section(host_index).size), debug_offsets[slot]);
    }
    // Copies in tasks of about `copy_chunk` bytes each, however many
    // pieces that takes, with the symbol entries; then every patch site,
    // which writes into bytes the first wave copied.
    const copy_batches = try fanout.batches(gpa, copy_list.items);
    defer gpa.free(copy_batches);
    var copies: std.ArrayList(Task) = .empty;
    defer copies.deinit(gpa);
    for (copy_batches) |batch| try copies.append(gpa, .{ .context = &context, .work = .{ .copies = batch } });
    for (symbol_ranges.items) |range| try copies.append(gpa, .{ .context = &context, .work = .{ .symbols = range } });
    if (arm64) for (order.items) |index| try copies.append(gpa, .{ .context = &context, .work = .{ .veneers = index } });
    for (order.items) |index| {
        if (!places[index].debug_kept.isEmpty()) try copies.append(gpa, .{ .context = &context, .work = .{ .debug = index } });
    }
    var patches: std.ArrayList(Task) = .empty;
    defer patches.deinit(gpa);
    for (site_ranges.items) |range| try patches.append(gpa, .{ .context = &context, .work = .{ .sites = range } });
    for (ref_ranges.items) |range| try patches.append(gpa, .{ .context = &context, .work = .{ .refs = range } });
    // The call frame information's records, before the waves: the host's
    // moved to their new place, then each image's kept ones with their
    // addresses filled.
    if (fde_count != 0) {
        const records_out = mapped[@intCast(context.fileOffsetOf(eh_frame_vaddr))..][0..@intCast(eh_frame_size)];
        @memcpy(records_out[0..host_records.len], host_records);
        if (host_records.len != 0 and !eh_frame.moveFields(records_out[0..host_records.len], host.ehMoves(), host.section(host.header.eh_frame_index).addr, eh_frame_vaddr)) {
            base.invariant("fast dev link invariant violated: the host's call frame pointers no longer fit once moved", .{});
        }
        var fde_at: usize = 0;
        for (order.items) |index| {
            const place = places[index];
            const records = eh_records[index];
            records.write(
                images.items[index].view,
                records_out[@intCast(place.eh_frame - eh_frame_vaddr)..][0..place.eh_frame_size],
                place.eh_frame,
                BlockCode{ .place = &places[index], .view = images.items[index].view },
                app_fdes[fde_at..][0..records.fde_count],
            );
            fde_at += records.fde_count;
        }
        @memcpy(records_out[records_out.len - eh_frame_link.terminator.len ..], &eh_frame_link.terminator);
    }
    for (landings.slots.keys(), landings.slots.values()) |target, slot| {
        const place = places[target.image];
        const address = place.landings + @as(u64, slot) * jump_window.landing_stub_size;
        jump_window.writeLandingStub(mapped[@intCast(context.fileOffsetOf(address))..][0..jump_window.landing_stub_size], address, place.symbolAddress(images.items[target.image].view, target.symbol));
    }
    try fanout.runTasks(gpa, executor, Task, copies.items);
    try fanout.runTasks(gpa, executor, Task, patches.items);
    for (copies.items) |task| timing.bytes_written += task.bytes;
    for (patches.items) |task| {
        timing.sites_patched += task.sites;
        timing.refs_fixed += task.refs;
    }
    timing.fan_out_ns = elapsed(std_io, fan_out_started);

    // The coordinator's writes: windows, program headers, build id, ELF
    // header, section names and headers.
    const finalize_started = now(std_io);
    for (provided, 0..) |found, index| {
        const window, const window_bytes = if (host.hasWindowSections()) section: {
            const record = host.windows()[index];
            break :section .{ record.vaddr, mapped[@intCast(record.offset)..][0..@intCast(record.size)] };
        } else fixed: {
            const address = host_prelink.provideAddress(index);
            break :fixed .{ address, mapped[@intCast(app_offset + (address - host_prelink.app_base))..][0..@intCast(host_prelink.provide_window)] };
        };
        const symbol = images.items[found.image].view.symbols()[found.symbol];
        const region: UnitImage.Region = @fromBackingInt(symbol.region);
        const address = places[found.image].symbolAddress(images.items[found.image].view, found.symbol);
        if (@as(UnitImage.SymbolType, @fromBackingInt(symbol.type)) == .func) {
            jump_window.writeJump(arm64, window_bytes[0..16], window, address);
            continue;
        }
        switch (region) {
            .block, .data => {
                const from = context.fileOffsetOf(address);
                const size: usize = @intCast(@min(symbol.size, window_bytes.len));
                @memcpy(window_bytes[0..size], mapped[@intCast(from)..][0..size]);
            },
            // Zero-fill: the window is already zero.
            .bss => {},
            .debug_line, .debug_info, .debug_abbrev, .eh_frame => unreachable, // image symbols live only in the block, the data and the zero-fill
            .pdata, .xdata => unreachable, // an ELF image carries no Windows unwind regions
        }
    }
    if (host.positionIndependent()) {
        // The relocation table: the host's entries, then the app's, then
        // the provided values' in their windows; `.dynamic` names it.
        const table = mapped[@intCast(context.fileOffsetOf(rela_vaddr))..][0..@intCast(rela_size)];
        @memcpy(table[0..@intCast(host.header.rela_size)], hostBytes(host, host.header.rela_offset, host.header.rela_size));
        var at: usize = @intCast(host.header.rela_size);
        const r_type: u64 = if (arm64) R_AARCH64_RELATIVE else R_X86_64_RELATIVE;
        for (order.items) |index| {
            at = writeRelatives(table, at, r_type, images.items[index].view, places[index], resolved[index], reached_atoms[index], null, 0);
        }
        at = writePoolRelatives(table, at, r_type, &pool, pool_base);
        for (provided, host.windows()) |found, window| {
            if (window.kind != @backingInt(host_prelink.ProvideKind.data)) continue;
            const view = images.items[found.image].view;
            const range = valueRange(view, found, window) orelse continue;
            at = writeRelatives(table, at, r_type, view, places[found.image], resolved[found.image], reached_atoms[found.image], range, window.vaddr);
        }
        std.debug.assert(at == table.len);
        const dynamic = host.header.dynamic_offset;
        std.mem.writeInt(u64, mapped[@intCast(dynamic + host.header.rela_entry * 16 + 8)..][0..8], rela_vaddr, .little);
        std.mem.writeInt(u64, mapped[@intCast(dynamic + host.header.relasz_entry * 16 + 8)..][0..8], rela_size, .little);
        const rela_header = &headers.items[host.header.rela_section];
        rela_header.addr = rela_vaddr;
        rela_header.offset = context.fileOffsetOf(rela_vaddr);
        rela_header.size = rela_size;
    }
    const phdrs = mapped[@intCast(host.header.phdr_offset)..][0 .. host.header.phnum * 56];
    writeLoad(phdrs[host.header.first_spare * 56 ..][0..56], app_offset, host_prelink.app_base, rx_size, rx_size, PF_R | PF_X, segment_align);
    if (rw_mem_size != 0) writeLoad(phdrs[(host.header.first_spare + 1) * 56 ..][0..56], rw_offset, rw_base, rw_file_size, rw_mem_size, PF_R | PF_W, segment_align);
    if (fde_count != 0) {
        const hdr_offset = context.fileOffsetOf(eh_frame_hdr_vaddr);
        eh_frame_link.writeHeader(mapped[@intCast(hdr_offset)..][0..@intCast(eh_frame_hdr_size)], eh_frame_hdr_vaddr, eh_frame_vaddr, host.ehIndex(), app_fdes) catch |err| switch (err) {
            error.HeaderOutOfRange => unreachable, // the layout keeps every indexed address below `maxInt(i32)`
        };
        const entry = phdrs[host.header.eh_frame_phdr * 56 ..][0..56];
        std.mem.writeInt(u32, entry[0..4], PT_GNU_EH_FRAME, .little);
        std.mem.writeInt(u32, entry[4..8], PF_R, .little);
        std.mem.writeInt(u64, entry[8..16], hdr_offset, .little);
        std.mem.writeInt(u64, entry[16..24], eh_frame_hdr_vaddr, .little);
        std.mem.writeInt(u64, entry[24..32], eh_frame_hdr_vaddr, .little);
        std.mem.writeInt(u64, entry[32..40], eh_frame_hdr_size, .little);
        std.mem.writeInt(u64, entry[40..48], eh_frame_hdr_size, .little);
        std.mem.writeInt(u64, entry[48..56], 4, .little);
    }
    if (host.btiFeatureOffset()) |feature_offset| {
        if (!guarded) {
            const word = mapped[@intCast(feature_offset)..][0..4];
            std.mem.writeInt(u32, word, std.mem.readInt(u32, word, .little) & ~@as(u32, gnu_property.GNU_PROPERTY_AARCH64_FEATURE_1_BTI), .little);
        }
    }
    var build_id = std.crypto.hash.sha2.Sha256.init(.{});
    build_id.update("roc-fast-dev-link-build-id-v1");
    build_id.update(&host.header.host_digest);
    for (order.items) |index| build_id.update(&images.items[index].view.header.digest);
    const digest = build_id.finalResult();
    const id_bytes = mapped[@intCast(host.header.build_id_offset)..][0..host.header.build_id_size];
    for (id_bytes, 0..) |*byte, at| byte.* = digest[at % digest.len];
    @memset(mapped[@intCast(symtab_offset)..][0..sym_size], 0);
    if (host_strtab == null) mapped[@intCast(strtab_offset)] = 0;
    @memcpy(mapped[@intCast(shstrtab_offset)..][0..names.items.len], names.items);
    for (headers.items, 0..) |header, index| header.write(mapped[@intCast(shoff + index * 64)..][0..64]);
    std.mem.writeInt(u64, mapped[40..48], shoff, .little);
    std.mem.writeInt(u16, mapped[60..62], @intCast(headers.items.len), .little);
    timing.finalize_ns = elapsed(std_io, finalize_started);
    const unmap_started = now(std_io);
    unmapped = true;
    try output.finish(mapped);
    timing.unmap_ns = elapsed(std_io, unmap_started);
}

const SymbolRef = unit_walk.SymbolRef;

fn findHostSymbol(context: *const anyopaque, name: []const u8) ?u64 {
    const host: *const host_prelink.View = @ptrCast(@alignCast(context));
    return host.findSymbol(name);
}

/// The address of the code an image's call frame site names: its block
/// atom, where the link moved it.
const BlockCode = struct {
    place: *const Place,
    view: UnitImage.View,

    pub fn of(self: BlockCode, site: UnitImage.Site) u64 {
        return @intCast(@as(i64, @intCast(self.place.block - self.place.shift(self.view, site.target))) + site.addend);
    }
};

/// The direct branch reach the link assumes. The developer-diagnostic
/// variable `ROC_ARM64_BRANCH_REACH` lowers it so that programs of any size
/// link through veneers and landing stubs.
fn assumedBranchReach() u64 {
    const text = base.dev_diagnostics.get(.arm64_branch_reach) orelse return jump_window.branch_reach;
    const bytes = std.fmt.parseInt(u64, text, 10) catch std.debug.panic("ROC_ARM64_BRANCH_REACH must be an unsigned integer, not {s}", .{text});
    return @min(bytes, jump_window.branch_reach);
}

/// The landing stubs of a program that claims Branch Target Identification
/// and is too large for every branch between its images to be direct: one
/// beside the block of the image that defines it for each function without
/// a landing pad that another image branches to, where that function's far
/// callers' veneers land.
const Landings = struct {
    /// Each such function's stub among its image's.
    slots: std.AutoArrayHashMapUnmanaged(SymbolRef, u32) = .empty,
    /// How many each image has, by image; empty when the program needs none.
    counts: []u32 = &.{},

    fn plan(self: *Landings, gpa: Allocator, images: []const ImageInput, states: []const ?unit_walk.Walk.State, order: []const u32, branch_reach: u64) Allocator.Error!void {
        // Each import adds at most one landing stub, to some image.
        var span: u64 = 0;
        for (order) |index| {
            const view = images[index].view;
            span += view.block().len + view.imports().len * (jump_window.veneer_size + jump_window.landing_stub_size) + 2 * page_size;
        }
        if (span < branch_reach) return;
        self.counts = try gpa.alloc(u32, images.len);
        @memset(self.counts, 0);
        for (order) |index| {
            const view = images[index].view;
            const state = states[index].?;
            for (state.targets, view.imports()) |target, import| {
                const found = switch (target) {
                    .app => |found| found,
                    .host, .missing, .pool => continue,
                };
                if (!jump_window.importNeedsVeneer(view, import, state.atoms)) continue;
                const target_view = images[found.image].view;
                if (startsWithLandingPad(target_view, found.symbol)) continue;
                // An image with this much code has functions a stub beside
                // its block cannot reach.
                if (target_view.textSize() >= jump_window.branch_reach / 2) continue;
                const slot = try self.slots.getOrPut(gpa, found);
                if (slot.found_existing) continue;
                slot.value_ptr.* = self.counts[found.image];
                self.counts[found.image] += 1;
            }
        }
    }

    fn deinit(self: *Landings, gpa: Allocator) void {
        self.slots.deinit(gpa);
        gpa.free(self.counts);
    }

    fn countOf(self: *const Landings, image: u32) u64 {
        return if (self.counts.len == 0) 0 else self.counts[image];
    }
};

/// Whether the function `symbol_index` of an image starts with a landing pad.
fn startsWithLandingPad(view: UnitImage.View, symbol_index: u32) bool {
    const symbol = view.symbols()[symbol_index];
    std.debug.assert(@as(UnitImage.Region, @fromBackingInt(symbol.region)) == .block); // a branch's target is code
    return jump_window.isLandingPad(view.block()[@intCast(symbol.value)..][0..4]);
}

const Place = struct {
    block: u64 = 0,
    /// The size of the image's compacted block: its reached atoms, in
    /// order, without the unreached ones (`compactAtoms`).
    block_size: u64 = 0,
    /// For each atom, its offset in the compacted block, absent for an
    /// atom the link leaves out.
    atoms: []collections.OptionalU32 = &.{},
    /// On AArch64, the image's veneers, one per import in import order.
    veneers: u64 = 0,
    /// On AArch64, the landing stubs of the image's functions (`Landings`).
    landings: u64 = 0,
    data: u64 = 0,
    bss: u64 = 0,
    /// The address of the image's kept call frame records
    /// (`eh_frame_link.ImageRecords`).
    eh_frame: u64 = 0,
    eh_frame_size: u32 = 0,
    /// Offsets of the image's fragments in the output debug sections:
    /// abbrev, info, line.
    debug: [3]u64 = .{ 0, 0, 0 },
    /// What the link keeps of the image's debug information.
    debug_kept: debug_link.ImageDebug = .{},
    first_symbol: u64 = 0,
    /// Offset of the image's names in the output string table.
    strings: u64 = 0,

    fn base(self: Place, region: UnitImage.Region) u64 {
        return switch (region) {
            .block => self.block,
            .data => self.data,
            .bss => self.bss,
            .eh_frame => self.eh_frame,
            .pdata, .xdata => unreachable, // an ELF image carries no Windows unwind regions
            .debug_abbrev => self.debug[0],
            .debug_info => self.debug[1],
            .debug_line => self.debug[2],
        };
    }

    /// How far back from its image offset the reached atom `atom` sits in
    /// the compacted block.
    fn shift(self: Place, view: UnitImage.View, atom: u32) u64 {
        return view.atoms()[atom] - self.atoms[atom].get().?;
    }

    /// The address of the block's atom `atom`, which is reached.
    pub fn atomAddress(self: Place, atom: u32) u64 {
        return self.block + self.atoms[atom].get().?;
    }

    /// The address of symbol `symbol_index` of the image placed here; a
    /// block symbol's atom is reached.
    fn symbolAddress(self: Place, view: UnitImage.View, symbol_index: u32) u64 {
        const symbol = view.symbols()[symbol_index];
        const region: UnitImage.Region = @fromBackingInt(symbol.region);
        if (region != .block) return self.base(region) + symbol.value;
        const atom = view.symbolAtoms()[symbol_index].get().?;
        return self.block + symbol.value - self.shift(view, atom);
    }
};

/// Lay out the reached atoms of `view`'s block without the unreached ones.
/// Each run of consecutive reached atoms keeps its bytes together and
/// lands at the first place at or past the previous run where every atom
/// in it keeps the alignment its image offset has (the strongest the
/// object could have required of it, at most the block's), so a run moves
/// back by a multiple of that alignment. Returns each atom's offset in the
/// compacted block, absent for an unreached one, and the compacted size.
fn compactAtoms(gpa: Allocator, view: UnitImage.View, reached: []const bool) Allocator.Error!struct { offsets: []collections.OptionalU32, size: u64 } {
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
    return .{ .offsets = offsets, .size = cursor };
}

/// The alignment an atom at block offset `start` has: the largest power of
/// two dividing its offset, at most the block's alignment.
fn atomAlign(start: u64, block_align: u64) u64 {
    if (start == 0) return block_align;
    return @min(block_align, start & (~start +% 1));
}

const Context = struct {
    out: []u8,
    host: host_prelink.View,
    states: []const ?unit_walk.Walk.State,
    /// Whether the output claims Branch Target Identification.
    guarded: bool,
    landings: *const Landings,
    /// The direct reach assumed of a `B` or `BL`.
    branch_reach: u64,
    images: []const ImageInput,
    places: []const Place,
    resolved: []const []u64,
    app_offset: u64,
    rw_offset: u64,
    rw_base: u64,
    debug_offsets: [3]u64,
    symtab_offset: u64,
    strtab_offset: u64,
    /// Section indices of the app's text, data and zero-fill.
    section_index: [3]u32,
    /// For each placed image, which of its atoms are reached.
    reached_atoms: []const []const bool,
    /// For each placed image, each symbol's position among the image's
    /// entries in the output symbol table, absent for an omitted one.
    symbol_slots: []const []const collections.OptionalU32,

    /// Where the veneer of import `import` of a placed image goes, and how
    /// it enters there.
    fn veneerTarget(self: *const Context, image: u32, import: usize) struct { address: u64, entry: jump_window.Entry } {
        const address = self.resolved[image][import];
        if (!self.guarded) return .{ .address = address, .entry = .checked };
        const marked = switch (self.states[image].?.targets[import]) {
            .app => |found| marked: {
                if (self.landings.slots.get(found)) |slot| return .{
                    .address = self.places[found.image].landings + @as(u64, slot) * jump_window.landing_stub_size,
                    .entry = .checked,
                };
                break :marked startsWithLandingPad(self.images[found.image].view, found.symbol);
            },
            .host => |vaddr| jump_window.isLandingPad(self.host.instructionAt(vaddr)),
            .missing => unreachable, // a missing host symbol failed the link before layout
            .pool => unreachable, // a stored constant is never branched to
        };
        return .{ .address = address, .entry = if (marked) .checked else .unmarked };
    }

    /// Whether a branch at `site` takes a direct branch to `target`.
    fn branchReaches(self: *const Context, site: u64, target: u64) bool {
        return jump_window.branchReaches(site, target) and @max(site, target) - @min(site, target) < self.branch_reach;
    }

    /// The file offset of an address in the app region's file-backed bytes.
    fn fileOffsetOf(self: *const Context, address: u64) u64 {
        if (address >= self.rw_base) return self.rw_offset + (address - self.rw_base);
        return self.app_offset + (address - host_prelink.app_base);
    }

    /// The output bytes of `region` of the image placed at `place`.
    fn regionOut(self: *const Context, place: Place, view: UnitImage.View, region: UnitImage.Region) []u8 {
        const len = if (region.isAllocated()) view.regionBytes(region).len else place.debug_kept.sizes[debug_link.slotOf(region)];
        if (len == 0) return &.{};
        return switch (region) {
            .block => self.out[@intCast(self.fileOffsetOf(place.block))..][0..@intCast(place.block_size)],
            .data => self.out[@intCast(self.fileOffsetOf(place.data))..][0..len],
            .bss => &.{},
            .pdata, .xdata => unreachable, // an ELF image carries no Windows unwind regions
            .eh_frame => unreachable, // a link writes the call frame information with its records (`eh_frame_link.ImageRecords.write`)
            .debug_abbrev => self.out[@intCast(self.debug_offsets[0] + place.debug[0])..][0..len],
            .debug_info => self.out[@intCast(self.debug_offsets[1] + place.debug[1])..][0..len],
            .debug_line => self.out[@intCast(self.debug_offsets[2] + place.debug[2])..][0..len],
        };
    }
};

const Range = fanout.Range;

const Task = struct {
    context: *const Context,
    work: union(enum) {
        copies: []const fanout.Copy,
        symbols: Range,
        sites: Range,
        /// The veneers of one placed image.
        veneers: u32,
        /// The debug information of one placed image.
        debug: u32,
        /// A range of atoms whose resolved references are fixed.
        refs: Range,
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
            .debug => |image| self.writeDebug(image),
            .refs => |range| self.applyRefs(range),
        }
        return opaque_task;
    }

    fn writeVeneers(self: *Task, image: u32) void {
        const context = self.context;
        const place = context.places[image];
        const view = context.images[image].view;
        const atoms_reached = context.reached_atoms[image];
        for (view.imports(), 0..) |import, index| {
            if (!jump_window.importNeedsVeneer(view, import, atoms_reached)) continue;
            const address = place.veneers + index * jump_window.veneer_size;
            const target = context.veneerTarget(image, index);
            // The app region is within 4 GiB of the host.
            if (!jump_window.writeVeneer(context.out[@intCast(context.fileOffsetOf(address))..][0..jump_window.veneer_size], address, target.address, target.entry)) {
                base.invariant("fast dev link invariant violated: the veneer for {s} cannot reach its target", .{view.name(import.name)});
            }
        }
        self.bytes = context.resolved[image].len * jump_window.veneer_size;
    }

    fn writeDebug(self: *Task, image: u32) void {
        const context = self.context;
        const place = context.places[image];
        const view = context.images[image].view;
        var out: [debug_link.regions.len][]u8 = undefined;
        for (debug_link.regions, &out) |region, *bytes| {
            bytes.* = context.regionOut(place, view, region);
            self.bytes += bytes.len;
        }
        place.debug_kept.write(view, context.reached_atoms[image], out, place);
    }

    fn writeSymbols(self: *Task, range: Range) void {
        const context = self.context;
        const view = context.images[range.image].view;
        const place = context.places[range.image];
        const symbols = view.symbols()[range.first..][0..range.count];
        const slots = context.symbol_slots[range.image][range.first..][0..range.count];
        var written: u64 = 0;
        for (symbols, slots, 0..) |symbol, symbol_slot, at| {
            // A symbol of code the link left out has no entry.
            const slot = symbol_slot.get() orelse continue;
            const entry = context.out[@intCast(context.symtab_offset + (place.first_symbol + slot) * sym_size)..][0..sym_size];
            written += sym_size;
            const region: UnitImage.Region = @fromBackingInt(symbol.region);
            const elf_type: u8 = switch (@as(UnitImage.SymbolType, @fromBackingInt(symbol.type))) {
                .notype => 0,
                .object => 1,
                .func => 2,
            };
            std.mem.writeInt(u32, entry[0..4], @intCast(place.strings + symbol.name), .little);
            entry[4] = (STB_LOCAL << 4) | elf_type;
            entry[5] = 0;
            std.mem.writeInt(u16, entry[6..8], @intCast(context.section_index[
                switch (region) {
                    .block => 0,
                    .data => 1,
                    .bss => 2,
                    .debug_line, .debug_info, .debug_abbrev, .eh_frame => unreachable, // image symbols live only in the block, the data and the zero-fill
                    .pdata, .xdata => unreachable, // an ELF image carries no Windows unwind regions
                }
            ]), .little);
            std.mem.writeInt(u64, entry[8..16], place.symbolAddress(view, @intCast(range.first + at)), .little);
            std.mem.writeInt(u64, entry[16..24], symbol.size, .little);
        }
        self.bytes = written;
    }

    fn applySites(self: *Task, range: Range) void {
        const context = self.context;
        const view = context.images[range.image].view;
        const place = context.places[range.image];
        const addresses = context.resolved[range.image];
        const atoms_reached = context.reached_atoms[range.image];
        for (view.sitesOutsideEhFrame()[range.first..][0..range.count]) |site| {
            if (view.siteAtom(site)) |atom| if (!atoms_reached[atom]) continue;
            const region: UnitImage.Region = @fromBackingInt(site.region);
            if (!region.isAllocated() and place.debug_kept.isEmpty()) continue;
            const kind: UnitImage.SiteKind = @fromBackingInt(site.kind);
            // A field in the block sits where its atom moved to.
            const offset: u64 = if (site.atom.get()) |atom| site.offset - place.shift(view, atom) else site.offset;
            const site_address = place.base(region) + offset;
            const out = context.regionOut(place, view, region);
            const field = out[@intCast(offset)..][0..@intCast(UnitImage.kindWidth(kind))];
            const imported = site.target_region == UnitImage.import_target;
            const target: i64 = if (imported)
                @intCast(addresses[site.target])
            else if (site.target_region == @backingInt(UnitImage.Region.block)) block: {
                std.debug.assert(atoms_reached[site.target]); // a reached atom's edges reach every atom its fields name, and debug pieces name their own
                break :block @as(i64, @intCast(place.block)) - @as(i64, @intCast(place.shift(view, site.target)));
            } else @intCast(place.base(@fromBackingInt(site.target_region)));
            var value = target + site.addend;
            // A branch to an import beyond its reach takes the import's
            // veneer; the app region is within reach of the host and of
            // itself for every other kind, and debug sections within 32-bit
            // offsets.
            if (kind == .branch26 and imported and !context.branchReaches(site_address, @intCast(value))) {
                if (site.addend != 0) base.invariant("fast dev link invariant violated: a veneered branch has an addend", .{});
                value = @intCast(place.veneers + site.target * jump_window.veneer_size);
            }
            if (!UnitImage.applySite(field, kind, value, site_address)) {
                base.invariant("fast dev link invariant violated: a patch site's value does not fit its field", .{});
            }
        }
        self.sites = range.count;
    }

    /// Fix the resolved references of the reached atoms in `range` whose
    /// fields the compaction changed (`UnitImage.RefKind.moved`). Two atoms
    /// only ever come closer, so every field keeps reaching its target.
    fn applyRefs(self: *Task, range: Range) void {
        const context = self.context;
        const view = context.images[range.image].view;
        const place = context.places[range.image];
        const atoms_reached = context.reached_atoms[range.image];
        const out = context.regionOut(place, view, .block);
        var fixed: u64 = 0;
        for (range.first..range.first + range.count) |atom_index| {
            const atom: u32 = @intCast(atom_index);
            if (!atoms_reached[atom]) continue;
            const from_shift = place.shift(view, atom);
            for (view.atomRefs(atom)) |ref| {
                std.debug.assert(atoms_reached[ref.target]); // a reached atom's edges reach every atom its references name
                const kind: UnitImage.RefKind = @fromBackingInt(ref.kind);
                if (!kind.moved(from_shift, place.shift(view, ref.target))) continue;
                const offset = ref.offset - from_shift;
                const field = out[@intCast(offset)..][0..kind.width()];
                const value = @as(i64, @intCast(place.block + place.atoms[ref.target].get().?)) + ref.addend;
                if (!UnitImage.applyRef(field, kind, value, place.block + offset)) {
                    base.invariant("fast dev link invariant violated: a resolved reference no longer reaches its target", .{});
                }
                fixed += 1;
            }
        }
        self.refs = fixed;
    }
};

/// The bytes of one `Elf64_Rela`.
const rela_size_bytes: u64 = 24;
const R_X86_64_RELATIVE: u64 = 8;
const R_AARCH64_RELATIVE: u64 = 1027;

/// The image offsets of the bytes of the provided value `found` that its
/// section-backed window copies, when they are in the image's writable data
/// (a value in the block holds no absolute word, and zero-fill no bytes).
fn valueRange(view: UnitImage.View, found: SymbolRef, window: host_prelink.Window) ?[2]u64 {
    const symbol = view.symbols()[found.symbol];
    return switch (@as(UnitImage.Region, @fromBackingInt(symbol.region))) {
        .data => .{ symbol.value, symbol.value + @min(symbol.size, window.size) },
        .block, .bss => null,
        .debug_line, .debug_info, .debug_abbrev, .eh_frame, .pdata, .xdata => unreachable, // image symbols live only in the block, the data and the zero-fill
    };
}

/// Whether `site` is an absolute word the loader or PIE startup relocates:
/// one in a reached atom's data, within `range` when there is one.
fn relativeSite(view: UnitImage.View, site: UnitImage.Site, atoms_reached: []const bool, range: ?[2]u64) bool {
    if (@as(UnitImage.SiteKind, @fromBackingInt(site.kind)) != .abs64) return false;
    if (view.siteAtom(site)) |atom| if (!atoms_reached[atom]) return false;
    switch (@as(UnitImage.Region, @fromBackingInt(site.region))) {
        .data => {},
        // The object writer keeps pointer-bearing read-only data writable.
        .block => base.invariant("fast dev link invariant violated: position-independent code holds an absolute word", .{}),
        // Debug words are not loaded.
        .debug_line, .debug_info, .debug_abbrev => return false,
        .eh_frame => unreachable, // call frame information holds only PC-relative fields
        .bss, .pdata, .xdata => unreachable, // a site is a field in an ELF image's block, data, call frame information or debug sections
    }
    if (range) |bounds| return site.offset >= bounds[0] and site.offset + 8 <= bounds[1];
    return true;
}

fn relativeSiteCount(view: UnitImage.View, atoms_reached: []const bool, range: ?[2]u64) u64 {
    var count: u64 = 0;
    for (view.sitesOutsideEhFrame()) |site| count += @intFromBool(relativeSite(view, site, atoms_reached, range));
    return count;
}

/// Write the relative relocations of the image's absolute words at
/// `table[at..]`, each at its site's address, or for a provided value's
/// copy at `window_address`, holding the value its site holds. Returns the
/// end of the entries written.
fn writeRelatives(table: []u8, at_start: usize, r_type: u64, view: UnitImage.View, place: Place, resolved: []const u64, atoms_reached: []const bool, range: ?[2]u64, window_address: u64) usize {
    var at = at_start;
    for (view.sitesOutsideEhFrame()) |site| {
        if (!relativeSite(view, site, atoms_reached, range)) continue;
        // A block target names its atom, which sits where the compaction
        // moved it; a word in writable data names a reached atom.
        const target: u64 = if (site.target_region == UnitImage.import_target)
            resolved[site.target]
        else if (site.target_region == @backingInt(UnitImage.Region.block))
            place.block - place.shift(view, site.target)
        else
            place.base(@fromBackingInt(site.target_region));
        const address = if (range) |bounds| window_address + (site.offset - bounds[0]) else place.data + site.offset;
        const entry = table[at..][0..@intCast(rela_size_bytes)];
        std.mem.writeInt(u64, entry[0..8], address, .little);
        std.mem.writeInt(u64, entry[8..16], r_type, .little);
        std.mem.writeInt(i64, entry[16..24], @as(i64, @intCast(target)) + site.addend, .little);
        at += @intCast(rela_size_bytes);
    }
    return at;
}

/// Write the relative relocations of the kept stored images' pointer words
/// at `table[at..]`, the pool region being at `pool_base`. Returns the end
/// of the entries written.
fn writePoolRelatives(table: []u8, at_start: usize, r_type: u64, pool: *const unit_walk.Pool, pool_base: u64) usize {
    var at = at_start;
    for (pool.kept.items) |index| {
        const entry = pool.entries.items[index];
        for (entry.image.pointers) |pointer| {
            const record = table[at..][0..@intCast(rela_size_bytes)];
            std.mem.writeInt(u64, record[0..8], pool_base + entry.offset + pointer, .little);
            std.mem.writeInt(u64, record[8..16], r_type, .little);
            std.mem.writeInt(i64, record[16..24], @intCast(pool_base + unit_walk.Pool.pointerTarget(entry, pointer)), .little);
            at += @intCast(rela_size_bytes);
        }
    }
    return at;
}

fn writeLoad(entry: *[56]u8, offset: u64, vaddr: u64, filesz: u64, memsz: u64, flags: u32, alignment: u64) void {
    std.mem.writeInt(u32, entry[0..4], PT_LOAD, .little);
    std.mem.writeInt(u32, entry[4..8], flags, .little);
    std.mem.writeInt(u64, entry[8..16], offset, .little);
    std.mem.writeInt(u64, entry[16..24], vaddr, .little);
    std.mem.writeInt(u64, entry[24..32], vaddr, .little);
    std.mem.writeInt(u64, entry[32..40], filesz, .little);
    std.mem.writeInt(u64, entry[40..48], memsz, .little);
    std.mem.writeInt(u64, entry[48..56], alignment, .little);
}

fn hostBytes(host: host_prelink.View, offset: u64, size: u64) []const u8 {
    return host.host()[@intCast(offset)..][0..@intCast(size)];
}

fn addName(gpa: Allocator, names: *std.ArrayList(u8), name: []const u8) Allocator.Error!u32 {
    const offset: u32 = @intCast(names.items.len);
    try names.appendSlice(gpa, name);
    try names.append(gpa, 0);
    return offset;
}

fn now(std_io: std.Io) i96 {
    return std.Io.Timestamp.now(std_io, .awake).nanoseconds;
}

fn elapsed(std_io: std.Io, started: i96) u64 {
    return @intCast(@max(0, now(std_io) - started));
}

pub const OutputFile = link_output.OutputFile;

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
    const held = try compactAtoms(allocator, view, &.{ true, false, true, true });
    defer allocator.free(held.offsets);
    try std.testing.expectEqualSlices(collections.OptionalU32, &.{ .some(0), .none, .some(16), .some(24) }, held.offsets);
    try std.testing.expectEqual(@as(u64, 32), held.size);
    // A run whose atoms are all 8-aligned moves back by 8.
    const moved = try compactAtoms(allocator, view, &.{ false, true, false, true });
    defer allocator.free(moved.offsets);
    try std.testing.expectEqualSlices(collections.OptionalU32, &.{ .none, .some(0), .none, .some(8) }, moved.offsets);
    try std.testing.expectEqual(@as(u64, 16), moved.size);
    // The 16-aligned atom inside a run pins the whole run.
    const pinned = try compactAtoms(allocator, view, &.{ false, true, true, false });
    defer allocator.free(pinned.offsets);
    try std.testing.expectEqualSlices(collections.OptionalU32, &.{ .none, .some(8), .some(16), .none }, pinned.offsets);
    try std.testing.expectEqual(@as(u64, 24), pinned.size);
    // A run moves back by a multiple of its alignment.
    const by_sixteen = try compactAtoms(allocator, view, &.{ false, false, true, true });
    defer allocator.free(by_sixteen.offsets);
    try std.testing.expectEqualSlices(collections.OptionalU32, &.{ .none, .none, .some(0), .some(8) }, by_sixteen.offsets);
    try std.testing.expectEqual(@as(u64, 16), by_sixteen.size);
}
