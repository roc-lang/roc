//! The pre-linked host of a fast dev link of an ELF executable: Linux,
//! FreeBSD or NetBSD, x86_64 or AArch64.
//!
//! A platform's host is linked once, with the existing embedded LLD flags,
//! from the platform's link inputs plus one generated object, and filed in
//! the cache as a host record: the linked executable's bytes, made ready for
//! app code to be appended, and a side table describing what the patch link
//! needs of them (`patch_link.zig`).
//!
//! A fixed executable's generated object (`linkObject`) carries no code. It defines every
//! `provides` symbol as an absolute address in the app region, at a fixed
//! window per symbol (`provideAddress`), so the host's references to the app
//! resolve at prelink time to bytes each build fills in: a jump to the entry
//! wrapper for a procedure, the value's bytes for a data symbol. It also
//! carries note sections that make LLD write spare program header entries,
//! which the post-processing keeps for the app's segments (`spare_notes`).
//! PIE executables and shared libraries instead use section-backed windows
//! (`linkPositionIndependentObject`): an absolute symbol cannot follow the
//! load base. Their records retain runtime relocation metadata separately
//! from artifact identity; PIE still has executable startup and no exports.
//!
//! Nothing in the host link is compiler-owned code: the builtins and the
//! Boxy runtime are part of the app region (design.md "Sealed Roc Object
//! Boundary"). The link keeps (`-u`) exactly the symbols the app region may
//! import: the platform's hosted symbols, the fixed runtime set, and the
//! support image's imports. Its key is a function of contents only, never
//! of a path (`key`).
const std = @import("std");
const build_options = @import("build_options");
const Allocator = std.mem.Allocator;

/// ELF artifact identity, independent of whether its load addresses slide.
pub const Kind = enum(u32) {
    executable,
    pie,
    shared,

    pub fn positionIndependent(self: Kind) bool {
        return self != .executable;
    }
};

/// Whether a `provides` symbol is a procedure or a value.
pub const ProvideKind = enum(u8) { procedure = 0, data = 1 };

/// One section-backed `provides` symbol (ELF PIE/shared, Mach-O or COFF).
/// Its kind and layout size are known before the host is looked up.
pub const Provide = struct {
    /// The C name, without any Mach-O underscore.
    name: []const u8,
    kind: ProvideKind,
    /// A data symbol's layout size; 0 for a procedure.
    size: u64,

    /// The bytes the symbol's window takes.
    pub fn windowSize(self: Provide) u64 {
        return switch (self.kind) {
            .procedure => procedure_window,
            .data => std.mem.alignForward(u64, self.size, window_align),
        };
    }
};

/// A section-backed procedure window: room for a long jump and a trap.
pub const procedure_window: u64 = 16;
/// The alignment of every section-backed window.
pub const window_align: u64 = 16;

/// The address the app region starts at. The host must end below it, and
/// app code reaches host code with 32-bit displacements, so the app region
/// stays within 2 GiB of the host.
pub const app_base: u64 = 0x4000_0000;
/// The bytes each `provides` symbol owns at the start of the app region: a
/// procedure's window holds a jump to it, a data symbol's window holds the
/// value's bytes, so a provided value can be at most this large. The window
/// is the same for every symbol because the platform header, which the
/// host's key is a function of, names the symbols without their types; a
/// window is never written beyond its contents, so unused room costs no
/// file bytes.
pub const provide_window: u64 = 64 * 1024;
/// Note sections the generated object carries so that the host's program
/// header table has entries for the app's segments. The table must stay
/// where LLD writes it, right after the ELF header: `strip` and `objcopy`
/// rewrite it there, and when it no longer fits before the first section
/// they shift sections away from their addresses (#13567). LLD gives each
/// run of contiguous notes with one alignment a PT_NOTE, so the notes
/// alternate 4- and 8-byte alignment and every one but the first and last
/// gets an entry of its own, which `finish` keeps for the app. Four notes
/// guarantee the two entries the app needs.
pub const spare_notes: u32 = 4;
/// The program header entries the app's segments take: code and data.
const app_phdrs: u32 = 2;

const phdr_size = 56;
const page_size = 4096;

/// The address of the window of the `index`th `provides` symbol, in name
/// order.
pub fn provideAddress(index: usize) u64 {
    return app_base + @as(u64, index) * provide_window;
}

const spare_note_prefix = ".note.roc.";
/// The spare notes' section names, each null-terminated and of one length.
const spare_note_names = blk: {
    std.debug.assert(spare_notes <= 10);
    var names: []const u8 = "";
    for (0..spare_notes) |index| names = names ++ std.fmt.comptimePrint("{s}{d}\x00", .{ spare_note_prefix, index });
    break :blk names;
};
/// A spare note's contents: a note named "Roc" with no descriptor.
const spare_note = [_]u8{ 4, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 'R', 'o', 'c', 0 };

/// A section header of a generated object.
const ObjectSection = struct { name: u32, type: u32, flags: u64, offset: u64, size: u64, link: u32, info: u32, addralign: u64, entsize: u64 };

/// Append the spare notes to a generated object and return their section
/// headers. `names` is the offset of `spare_note_names` in the object's
/// section name table.
fn appendSpareNotes(allocator: Allocator, out: *std.ArrayList(u8), names: u32) Allocator.Error![spare_notes]ObjectSection {
    var headers: [spare_notes]ObjectSection = undefined;
    for (&headers, 0..) |*header, index| {
        const alignment: u64 = if (index % 2 == 0) 4 else 8;
        while (out.items.len % alignment != 0) try out.append(allocator, 0);
        const name_size: u32 = spare_note_prefix.len + 2;
        const name = names + @as(u32, @intCast(index)) * name_size;
        header.* = .{ .name = name, .type = SHT_NOTE, .flags = SHF_ALLOC | SHF_GNU_RETAIN, .offset = out.items.len, .size = spare_note.len, .link = 0, .info = 0, .addralign = alignment, .entsize = 0 };
        try out.appendSlice(allocator, &spare_note);
    }
    return headers;
}

/// The generated object of a host link: the spare notes and an absolute
/// definition of every name in `provides`, which must be sorted and
/// distinct. `arm64` selects the AArch64 machine over x86_64.
pub fn linkObject(allocator: Allocator, arm64: bool, provides: []const []const u8) Allocator.Error![]u8 {
    var out: std.ArrayList(u8) = .empty;
    errdefer out.deinit(allocator);
    try out.appendNTimes(allocator, 0, 64);
    const name_notes = 1;
    const notes = try appendSpareNotes(allocator, &out, name_notes);

    var strtab: std.ArrayList(u8) = .empty;
    defer strtab.deinit(allocator);
    try strtab.append(allocator, 0);
    while (out.items.len % 8 != 0) try out.append(allocator, 0);
    const symtab_offset = out.items.len;
    try out.appendNTimes(allocator, 0, 24);
    for (provides, 0..) |name, index| {
        var entry: [24]u8 = @splat(0);
        std.mem.writeInt(u32, entry[0..4], @intCast(strtab.items.len), .little);
        try strtab.appendSlice(allocator, name);
        try strtab.append(allocator, 0);
        entry[4] = (STB_GLOBAL << 4) | STT_NOTYPE;
        std.mem.writeInt(u16, entry[6..8], SHN_ABS, .little);
        std.mem.writeInt(u64, entry[8..16], provideAddress(index), .little);
        try out.appendSlice(allocator, &entry);
    }
    const symtab_size = out.items.len - symtab_offset;
    const strtab_offset = out.items.len;
    try out.appendSlice(allocator, strtab.items);
    const shstrtab = "\x00" ++ spare_note_names ++ ".symtab\x00.strtab\x00.shstrtab\x00";
    const name_symtab = name_notes + spare_note_names.len;
    const name_strtab = name_symtab + ".symtab".len + 1;
    const name_shstrtab = name_strtab + ".strtab".len + 1;
    const shstrtab_offset = out.items.len;
    try out.appendSlice(allocator, shstrtab);
    while (out.items.len % 8 != 0) try out.append(allocator, 0);
    const shoff = out.items.len;
    const strtab_index = 1 + spare_notes + 1;
    const headers = [_]ObjectSection{std.mem.zeroes(ObjectSection)} ++ notes ++ [_]ObjectSection{
        .{ .name = name_symtab, .type = SHT_SYMTAB, .flags = 0, .offset = symtab_offset, .size = symtab_size, .link = strtab_index, .info = 1, .addralign = 8, .entsize = 24 },
        .{ .name = name_strtab, .type = SHT_STRTAB, .flags = 0, .offset = strtab_offset, .size = strtab.items.len, .link = 0, .info = 0, .addralign = 1, .entsize = 0 },
        .{ .name = name_shstrtab, .type = SHT_STRTAB, .flags = 0, .offset = shstrtab_offset, .size = shstrtab.len, .link = 0, .info = 0, .addralign = 1, .entsize = 0 },
    };
    for (headers) |header| {
        var entry: [64]u8 = undefined;
        std.mem.writeInt(u32, entry[0..4], header.name, .little);
        std.mem.writeInt(u32, entry[4..8], header.type, .little);
        std.mem.writeInt(u64, entry[8..16], header.flags, .little);
        std.mem.writeInt(u64, entry[16..24], 0, .little);
        std.mem.writeInt(u64, entry[24..32], header.offset, .little);
        std.mem.writeInt(u64, entry[32..40], header.size, .little);
        std.mem.writeInt(u32, entry[40..44], header.link, .little);
        std.mem.writeInt(u32, entry[44..48], header.info, .little);
        std.mem.writeInt(u64, entry[48..56], header.addralign, .little);
        std.mem.writeInt(u64, entry[56..64], header.entsize, .little);
        try out.appendSlice(allocator, &entry);
    }
    const ehdr = out.items[0..64];
    @memcpy(ehdr[0..4], "\x7fELF");
    ehdr[4] = 2;
    ehdr[5] = 1;
    ehdr[6] = 1;
    std.mem.writeInt(u16, ehdr[16..18], ET_REL, .little);
    std.mem.writeInt(u16, ehdr[18..20], if (arm64) EM_AARCH64 else EM_X86_64, .little);
    std.mem.writeInt(u32, ehdr[20..24], 1, .little);
    std.mem.writeInt(u64, ehdr[40..48], shoff, .little);
    std.mem.writeInt(u16, ehdr[52..54], 64, .little);
    std.mem.writeInt(u16, ehdr[58..60], 64, .little);
    std.mem.writeInt(u16, ehdr[60..62], headers.len, .little);
    std.mem.writeInt(u16, ehdr[62..64], headers.len - 1, .little);
    return try out.toOwnedSlice(allocator);
}

/// The section of a position-independent host's procedure windows.
const procedure_section_name = ".rocprov";
/// The section of a position-independent host's value windows.
const value_section_name = ".rocprovd";

/// The generated object of a position-independent host link: the spare
/// notes, a window section defining each provide (`provides`, sorted and
/// distinct, with their layouts), as a Mach-O or COFF host's object does,
/// and one absolute word against the first note, whose relocation gives the
/// image a dynamic relocation table for the patch link to extend.
/// `arm64` selects the AArch64 machine over x86_64.
pub fn linkPositionIndependentObject(allocator: Allocator, arm64: bool, provides: []const Provide) Allocator.Error![]u8 {
    var procedure_size: u64 = 0;
    var value_size: u64 = 0;
    for (provides) |provide| switch (provide.kind) {
        .procedure => procedure_size += provide.windowSize(),
        .data => value_size += provide.windowSize(),
    };
    var out: std.ArrayList(u8) = .empty;
    errdefer out.deinit(allocator);
    try out.appendNTimes(allocator, 0, 64);
    const name_notes = 1;
    const notes = try appendSpareNotes(allocator, &out, name_notes);
    // Section indices after the notes, which start at 1.
    const procedure_index = 1 + spare_notes;
    const value_index = procedure_index + 1;
    const anchor_index = value_index + 1;
    const symtab_index = anchor_index + 2;
    while (out.items.len % 16 != 0) try out.append(allocator, 0);
    const procedure_offset = out.items.len;
    if (arm64) {
        var word: u64 = 0;
        while (word < procedure_size) : (word += 4) {
            var bytes: [4]u8 = undefined;
            std.mem.writeInt(u32, &bytes, arm64_brk, .little);
            try out.appendSlice(allocator, &bytes);
        }
    } else {
        try out.appendNTimes(allocator, x86_64_int3, @intCast(procedure_size));
    }
    while (out.items.len % 16 != 0) try out.append(allocator, 0);
    const value_offset = out.items.len;
    try out.appendNTimes(allocator, 0, @intCast(value_size));
    while (out.items.len % 8 != 0) try out.append(allocator, 0);
    const anchor_offset = out.items.len;
    try out.appendNTimes(allocator, 0, 8);
    const rela_offset = out.items.len;
    {
        // The anchor word: the first note's address, through its section
        // symbol (index 1).
        var entry: [24]u8 = @splat(0);
        const r_type: u64 = if (arm64) R_AARCH64_ABS64 else R_X86_64_64;
        std.mem.writeInt(u64, entry[8..16], (@as(u64, 1) << 32) | r_type, .little);
        try out.appendSlice(allocator, &entry);
    }

    var strtab: std.ArrayList(u8) = .empty;
    defer strtab.deinit(allocator);
    try strtab.append(allocator, 0);
    const symtab_offset = out.items.len;
    try out.appendNTimes(allocator, 0, 24);
    {
        var entry: [24]u8 = @splat(0);
        entry[4] = (STB_LOCAL << 4) | STT_SECTION;
        std.mem.writeInt(u16, entry[6..8], 1, .little);
        try out.appendSlice(allocator, &entry);
    }
    var procedure_at: u64 = 0;
    var value_at: u64 = 0;
    for (provides) |provide| {
        var entry: [24]u8 = @splat(0);
        std.mem.writeInt(u32, entry[0..4], @intCast(strtab.items.len), .little);
        try strtab.appendSlice(allocator, provide.name);
        try strtab.append(allocator, 0);
        const size = provide.windowSize();
        switch (provide.kind) {
            .procedure => {
                entry[4] = (STB_GLOBAL << 4) | STT_FUNC;
                std.mem.writeInt(u16, entry[6..8], procedure_index, .little);
                std.mem.writeInt(u64, entry[8..16], procedure_at, .little);
                procedure_at += size;
            },
            .data => {
                entry[4] = (STB_GLOBAL << 4) | STT_OBJECT;
                std.mem.writeInt(u16, entry[6..8], value_index, .little);
                std.mem.writeInt(u64, entry[8..16], value_at, .little);
                value_at += size;
            },
        }
        std.mem.writeInt(u64, entry[16..24], size, .little);
        try out.appendSlice(allocator, &entry);
    }
    const symtab_size = out.items.len - symtab_offset;
    const strtab_offset = out.items.len;
    try out.appendSlice(allocator, strtab.items);
    const shstrtab = "\x00" ++ spare_note_names ++ procedure_section_name ++ "\x00" ++ value_section_name ++ "\x00.rocanchor\x00.rela.rocanchor\x00.symtab\x00.strtab\x00.shstrtab\x00";
    const name_procedures = name_notes + spare_note_names.len;
    const name_values = name_procedures + procedure_section_name.len + 1;
    const name_anchor = name_values + value_section_name.len + 1;
    const name_rela = name_anchor + ".rocanchor".len + 1;
    const name_symtab = name_rela + ".rela.rocanchor".len + 1;
    const name_strtab = name_symtab + ".symtab".len + 1;
    const name_shstrtab = name_strtab + ".strtab".len + 1;
    const shstrtab_offset = out.items.len;
    try out.appendSlice(allocator, shstrtab);
    while (out.items.len % 8 != 0) try out.append(allocator, 0);
    const shoff = out.items.len;
    const headers = [_]ObjectSection{std.mem.zeroes(ObjectSection)} ++ notes ++ [_]ObjectSection{
        .{ .name = name_procedures, .type = SHT_PROGBITS, .flags = SHF_ALLOC | SHF_EXECINSTR | SHF_GNU_RETAIN, .offset = procedure_offset, .size = procedure_size, .link = 0, .info = 0, .addralign = window_align, .entsize = 0 },
        .{ .name = name_values, .type = SHT_PROGBITS, .flags = SHF_ALLOC | SHF_WRITE | SHF_GNU_RETAIN, .offset = value_offset, .size = value_size, .link = 0, .info = 0, .addralign = window_align, .entsize = 0 },
        .{ .name = name_anchor, .type = SHT_PROGBITS, .flags = SHF_ALLOC | SHF_WRITE | SHF_GNU_RETAIN, .offset = anchor_offset, .size = 8, .link = 0, .info = 0, .addralign = 8, .entsize = 0 },
        .{ .name = name_rela, .type = SHT_RELA, .flags = SHF_INFO_LINK, .offset = rela_offset, .size = 24, .link = symtab_index, .info = anchor_index, .addralign = 8, .entsize = 24 },
        .{ .name = name_symtab, .type = SHT_SYMTAB, .flags = 0, .offset = symtab_offset, .size = symtab_size, .link = symtab_index + 1, .info = 2, .addralign = 8, .entsize = 24 },
        .{ .name = name_strtab, .type = SHT_STRTAB, .flags = 0, .offset = strtab_offset, .size = strtab.items.len, .link = 0, .info = 0, .addralign = 1, .entsize = 0 },
        .{ .name = name_shstrtab, .type = SHT_STRTAB, .flags = 0, .offset = shstrtab_offset, .size = shstrtab.len, .link = 0, .info = 0, .addralign = 1, .entsize = 0 },
    };
    for (headers) |header| {
        var entry: [64]u8 = undefined;
        std.mem.writeInt(u32, entry[0..4], header.name, .little);
        std.mem.writeInt(u32, entry[4..8], header.type, .little);
        std.mem.writeInt(u64, entry[8..16], header.flags, .little);
        std.mem.writeInt(u64, entry[16..24], 0, .little);
        std.mem.writeInt(u64, entry[24..32], header.offset, .little);
        std.mem.writeInt(u64, entry[32..40], header.size, .little);
        std.mem.writeInt(u32, entry[40..44], header.link, .little);
        std.mem.writeInt(u32, entry[44..48], header.info, .little);
        std.mem.writeInt(u64, entry[48..56], header.addralign, .little);
        std.mem.writeInt(u64, entry[56..64], header.entsize, .little);
        try out.appendSlice(allocator, &entry);
    }
    const ehdr = out.items[0..64];
    @memcpy(ehdr[0..4], "\x7fELF");
    ehdr[4] = 2;
    ehdr[5] = 1;
    ehdr[6] = 1;
    std.mem.writeInt(u16, ehdr[16..18], ET_REL, .little);
    std.mem.writeInt(u16, ehdr[18..20], if (arm64) EM_AARCH64 else EM_X86_64, .little);
    std.mem.writeInt(u32, ehdr[20..24], 1, .little);
    std.mem.writeInt(u64, ehdr[40..48], shoff, .little);
    std.mem.writeInt(u16, ehdr[52..54], 64, .little);
    std.mem.writeInt(u16, ehdr[58..60], 64, .little);
    std.mem.writeInt(u16, ehdr[60..62], headers.len, .little);
    std.mem.writeInt(u16, ehdr[62..64], headers.len - 1, .little);
    return try out.toOwnedSlice(allocator);
}

/// Everything a pre-linked host is a function of, as content.
pub const KeyInput = struct {
    /// The record format the host is filed in (`format_version` here, or
    /// the Mach-O record's).
    record_version: u32,
    target: []const u8,
    /// The link ABI the host links with (`linker.TargetAbi`).
    link_abi: []const u8,
    /// Sorted, distinct.
    provides: []const []const u8,
    /// Each section-backed provide's kind and layout size, in provides order;
    /// empty for a fixed ELF executable, whose windows do not depend on layout.
    provide_layouts: []const Provide = &.{},
    /// The symbols kept for the app region; sorted, distinct.
    keep: []const []const u8,
    /// Whether the host is linked as a shared library rather than an
    /// executable.
    shared: bool = false,
    /// Opt-in PIE executable; startup inputs must relocate the image.
    pie: bool = false,
    /// For a shared library, the symbols it exports; sorted, distinct.
    exports: []const []const u8 = &.{},
    /// The platform's link items as its header names them, relative to its
    /// target directory, in order, with the app's position.
    link_items: []const []const u8,
    /// For a downloaded platform, its verified bundle hash, which covers
    /// every input file.
    bundle_hash: ?[]const u8,
    /// Otherwise the content digest of every input file, in link order.
    input_digests: []const [32]u8,
};

/// The cache key of a pre-linked host.
pub fn key(input: KeyInput) [32]u8 {
    var hasher = std.crypto.hash.sha2.Sha256.init(.{});
    hasher.update("roc-prelinked-host-v1");
    hasher.update(&build_options.compiler_compatibility_hash);
    hashU64(&hasher, input.record_version);
    hashU64(&hasher, app_base);
    hashU64(&hasher, provide_window);
    hashU64(&hasher, spare_notes);
    hashBytes(&hasher, input.target);
    hashBytes(&hasher, input.link_abi);
    hashList(&hasher, input.provides);
    hashU64(&hasher, input.provide_layouts.len);
    for (input.provide_layouts) |layout| {
        hasher.update(&.{@backingInt(layout.kind)});
        hashU64(&hasher, layout.size);
    }
    hashList(&hasher, input.keep);
    hasher.update(&.{@intFromBool(input.shared)});
    hasher.update(&.{@intFromBool(input.pie)});
    hashList(&hasher, input.exports);
    hashList(&hasher, input.link_items);
    if (input.bundle_hash) |bundle| {
        hasher.update(&.{1});
        hashBytes(&hasher, bundle);
    } else {
        hasher.update(&.{0});
        hashU64(&hasher, input.input_digests.len);
        for (input.input_digests) |digest| hasher.update(&digest);
    }
    return hasher.finalResult();
}

fn hashU64(hasher: *std.crypto.hash.sha2.Sha256, value: u64) void {
    var bytes: [8]u8 = undefined;
    std.mem.writeInt(u64, &bytes, value, .little);
    hasher.update(&bytes);
}

fn hashBytes(hasher: *std.crypto.hash.sha2.Sha256, bytes: []const u8) void {
    hashU64(hasher, bytes.len);
    hasher.update(bytes);
}

fn hashList(hasher: *std.crypto.hash.sha2.Sha256, list: []const []const u8) void {
    hashU64(hasher, list.len);
    for (list) |item| hashBytes(hasher, item);
}

/// The record format; bumped whenever `finish`'s output changes.
pub const format_version: u32 = 7;
const magic = "RHST".*;
/// The offset of the host's bytes in a record, so they can be copied by
/// file range from a page boundary.
pub const host_offset: u32 = page_size;

/// One symbol the host defines that the app region may import.
pub const HostSymbol = extern struct {
    name: u32,
    reserved: u32 = 0,
    vaddr: u64,
};

const Header = extern struct {
    magic: [4]u8,
    version: u32,
    host_offset: u32,
    reserved0: u32 = 0,
    host_size: u64,
    /// The end of the host's highest loadable segment.
    host_end_vaddr: u64,
    /// The program header table in the host: its file offset, its entry
    /// count including the spares, and the index of the first spare.
    phdr_offset: u64,
    phnum: u32,
    first_spare: u32,
    build_id_offset: u64,
    build_id_size: u32,
    shnum: u32,
    /// The record offset of the host's section header table, kept beside
    /// the host's bytes rather than in them.
    sht_offset: u64,
    shstrndx: u32,
    /// Section indices; 0 when the host has none.
    symtab_index: u32,
    strtab_index: u32,
    debug_line_index: u32,
    debug_info_index: u32,
    debug_abbrev_index: u32,
    symbols_offset: u32,
    symbol_count: u32,
    provides_offset: u32,
    provide_count: u32,
    strings_offset: u32,
    strings_size: u32,
    /// Artifact identity (`Kind`). PIE and shared hosts both have section
    /// windows and dynamic relocations, but only shared hosts are libraries.
    kind: u32,
    windows_offset: u32,
    /// The `.dynamic` section's offset in the host's bytes.
    dynamic_offset: u64,
    /// The dynamic relocation table: its address, its offset in the host's
    /// bytes, its size and its section's index.
    rela_vaddr: u64,
    rela_offset: u64,
    rela_size: u64,
    rela_section: u32,
    /// The `.dynamic` entries holding the table's address and size.
    rela_entry: u32,
    relasz_entry: u32,
    reserved1: u32 = 0,
    total_size: u64,
    /// BLAKE3 of the host's bytes: what identifies the host in a link's
    /// build id, whatever compiler or key produced it.
    host_digest: [32]u8,
};

/// Why a linked host cannot be made into a record. Each is reported to the
/// user as a failed link of the platform's host.
pub const FinishError = Allocator.Error || error{
    /// The bytes are not the kind of executable this prelink links.
    UnexpectedHostLayout,
    /// The host's segments reach the app region.
    HostTooLarge,
};

/// Make the host executable LLD linked from `linkObject(provides)` and the
/// platform's inputs into a host record. `keep` is the sorted list of
/// symbols the app region may import; the record holds the address of each
/// one the host defines.
///
/// Position-independent hosts, linked from `linkPositionIndependentObject`,
/// record section-backed windows and the dynamic relocations the patch link
/// extends. `layouts` is in provides order and empty for fixed executables.
pub fn finish(allocator: Allocator, exe: []u8, provides: []const []const u8, keep: []const []const u8, kind: Kind, layouts: []const Provide) FinishError![]align(16) u8 {
    if (exe.len < 64 or !std.mem.eql(u8, exe[0..4], "\x7fELF") or exe[4] != 2 or exe[5] != 1) return error.UnexpectedHostLayout;
    const machine = readU16(exe, 18);
    const expected_type: u16 = if (kind.positionIndependent()) ET_DYN else ET_EXEC;
    if (readU16(exe, 16) != expected_type or (machine != EM_X86_64 and machine != EM_AARCH64)) return error.UnexpectedHostLayout;
    const phoff = readU64(exe, 32);
    const shoff = readU64(exe, 40);
    const phentsize = readU16(exe, 54);
    const phnum = readU16(exe, 56);
    const shentsize = readU16(exe, 58);
    const shnum = readU16(exe, 60);
    const shstrndx = readU16(exe, 62);
    if (phentsize != phdr_size or shentsize != 64 or shstrndx >= shnum) return error.UnexpectedHostLayout;
    if (phoff + @as(u64, phnum) * phdr_size > exe.len or shoff + @as(u64, shnum) * 64 > exe.len) return error.UnexpectedHostLayout;

    // A loadable segment maps file offset 0, and so the program header table.
    var maps_headers = false;
    var host_end: u64 = 0;
    var dynamic: ?[2]u64 = null;
    for (0..phnum) |index| {
        const at: usize = @intCast(phoff + index * phdr_size);
        if (readU32(exe, at) == PT_DYNAMIC) dynamic = .{ readU64(exe, at + 8), readU64(exe, at + 32) };
        if (readU32(exe, at) != PT_LOAD) continue;
        const offset = readU64(exe, at + 8);
        const vaddr = readU64(exe, at + 16);
        const memsz = readU64(exe, at + 40);
        if (offset == 0) maps_headers = true;
        host_end = @max(host_end, vaddr + memsz);
    }
    if (!maps_headers) return error.UnexpectedHostLayout;
    if (host_end > app_base) return error.HostTooLarge;

    const names_header: usize = @intCast(shoff + @as(u64, shstrndx) * 64);
    const names = sliceAt(exe, readU64(exe, names_header + 24), readU64(exe, names_header + 32)) orelse return error.UnexpectedHostLayout;
    // The spare notes' file ranges.
    var notes: [spare_notes][2]u64 = undefined;
    var note_count: usize = 0;
    var build_id_offset: u64 = 0;
    var build_id_size: u32 = 0;
    var symtab_index: u32 = 0;
    var debug_indices = [_]u32{ 0, 0, 0 };
    // Section-backed windows, by their address and file offset.
    var procedure_section: ?[2]u64 = null;
    var value_section: ?[2]u64 = null;
    for (0..shnum) |index| {
        const at: usize = @intCast(shoff + index * 64);
        const name_offset = readU32(exe, at);
        if (name_offset >= names.len) return error.UnexpectedHostLayout;
        const name = std.mem.sliceTo(names[name_offset..], 0);
        const section_type = readU32(exe, at + 4);
        const addr = readU64(exe, at + 16);
        const offset = readU64(exe, at + 24);
        const size = readU64(exe, at + 32);
        if (section_type == SHT_NOTE and std.mem.startsWith(u8, name, spare_note_prefix)) {
            if (note_count == spare_notes) return error.UnexpectedHostLayout;
            notes[note_count] = .{ offset, size };
            note_count += 1;
        } else if (std.mem.eql(u8, name, procedure_section_name)) {
            procedure_section = .{ addr, offset };
        } else if (std.mem.eql(u8, name, value_section_name)) {
            value_section = .{ addr, offset };
        } else if (std.mem.eql(u8, name, ".note.gnu.build-id")) {
            const note = sliceAt(exe, offset, size) orelse return error.UnexpectedHostLayout;
            if (note.len < 12) return error.UnexpectedHostLayout;
            const namesz = readU32(note, 0);
            const descsz = readU32(note, 4);
            const desc = 12 + std.mem.alignForward(u64, namesz, 4);
            if (desc + descsz > note.len) return error.UnexpectedHostLayout;
            build_id_offset = offset + desc;
            build_id_size = descsz;
        } else if (section_type == SHT_SYMTAB) {
            symtab_index = @intCast(index);
        } else if (std.mem.eql(u8, name, ".debug_line")) {
            debug_indices[0] = @intCast(index);
        } else if (std.mem.eql(u8, name, ".debug_info")) {
            debug_indices[1] = @intCast(index);
        } else if (std.mem.eql(u8, name, ".debug_abbrev")) {
            debug_indices[2] = @intCast(index);
        }
    }
    if (build_id_size == 0) return error.UnexpectedHostLayout;

    // Each PT_NOTE of exactly one spare note becomes a spare entry for the
    // app's segments: empty, and after every other entry, so the app's
    // loadable segments follow the host's in address order. The table stays
    // where it is.
    const table = exe[@intCast(phoff)..][0 .. @as(usize, phnum) * phdr_size];
    var first_spare: u32 = 0;
    for (0..phnum) |index| {
        const entry = table[index * phdr_size ..][0..phdr_size];
        const spare = readU32(entry, 0) == PT_NOTE and for (notes[0..note_count]) |note| {
            if (readU64(entry, 8) == note[0] and readU64(entry, 32) == note[1]) break true;
        } else false;
        if (spare) continue;
        @memmove(table[first_spare * phdr_size ..][0..phdr_size], entry);
        first_spare += 1;
    }
    if (phnum - first_spare < app_phdrs) return error.UnexpectedHostLayout;
    @memset(table[first_spare * phdr_size ..], 0);

    // The address of every kept symbol the host defines: a global or weak
    // definition, or a hidden one LLD bound locally in the executable.
    var strings: std.ArrayList(u8) = .empty;
    defer strings.deinit(allocator);
    try strings.append(allocator, 0);
    var symbols: std.ArrayList(HostSymbol) = .empty;
    defer symbols.deinit(allocator);
    var strtab_index: u32 = 0;
    if (symtab_index != 0) {
        const at: usize = @intCast(shoff + @as(u64, symtab_index) * 64);
        strtab_index = readU32(exe, at + 40);
        if (strtab_index >= shnum) return error.UnexpectedHostLayout;
        const entries = sliceAt(exe, readU64(exe, at + 24), readU64(exe, at + 32)) orelse return error.UnexpectedHostLayout;
        const strtab_at: usize = @intCast(shoff + @as(u64, strtab_index) * 64);
        const symbol_names = sliceAt(exe, readU64(exe, strtab_at + 24), readU64(exe, strtab_at + 32)) orelse return error.UnexpectedHostLayout;
        var found = try allocator.alloc(?u64, keep.len);
        defer allocator.free(found);
        @memset(found, null);
        var entry_at: usize = 0;
        while (entry_at + 24 <= entries.len) : (entry_at += 24) {
            const shndx = readU16(entries, entry_at + 6);
            if (shndx == 0) continue;
            const info = entries[entry_at + 4];
            const bind = info >> 4;
            const visibility = entries[entry_at + 5] & 3;
            const eligible = bind == STB_GLOBAL or bind == STB_WEAK or (bind == STB_LOCAL and visibility == STV_HIDDEN);
            if (!eligible) continue;
            const name_offset = readU32(entries, entry_at);
            if (name_offset >= symbol_names.len) return error.UnexpectedHostLayout;
            const name = std.mem.sliceTo(symbol_names[name_offset..], 0);
            const index = findSorted(keep, name) orelse continue;
            found[index] = readU64(entries, entry_at + 8);
        }
        for (keep, found) |name, vaddr_or_null| {
            const vaddr = vaddr_or_null orelse continue;
            const offset: u32 = @intCast(strings.items.len);
            try strings.appendSlice(allocator, name);
            try strings.append(allocator, 0);
            try symbols.append(allocator, .{ .name = offset, .vaddr = vaddr });
        }
    }
    const provide_names = try allocator.alloc(u32, provides.len);
    defer allocator.free(provide_names);
    for (provides, provide_names) |name, *offset| {
        offset.* = @intCast(strings.items.len);
        try strings.appendSlice(allocator, name);
        try strings.append(allocator, 0);
    }

    // A position-independent host: each provide's window and dynamic relocation
    // table and the `.dynamic` entries naming it.
    const windows = try allocator.alloc(Window, if (kind.positionIndependent()) provides.len else 0);
    defer allocator.free(windows);
    var dynamic_info: DynamicInfo = .{};
    if (kind.positionIndependent()) {
        std.debug.assert(layouts.len == provides.len);
        var procedure_at: u64 = 0;
        var value_at: u64 = 0;
        for (layouts, windows) |layout, *window| {
            const section = switch (layout.kind) {
                .procedure => procedure_section,
                .data => value_section,
            } orelse return error.UnexpectedHostLayout;
            const within = switch (layout.kind) {
                .procedure => procedure_at,
                .data => value_at,
            };
            const size = layout.windowSize();
            window.* = .{ .vaddr = section[0] + within, .offset = section[1] + within, .size = size, .kind = @backingInt(layout.kind) };
            switch (layout.kind) {
                .procedure => procedure_at += size,
                .data => value_at += size,
            }
        }
        const dynamic_section = dynamic orelse return error.UnexpectedHostLayout;
        const entries = sliceAt(exe, dynamic_section[0], dynamic_section[1]) orelse return error.UnexpectedHostLayout;
        dynamic_info.offset = dynamic_section[0];
        var rela_entry: ?u32 = null;
        var relasz_entry: ?u32 = null;
        var at: usize = 0;
        while (at + 16 <= entries.len) : (at += 16) {
            const tag = readU64(entries, at);
            const value = readU64(entries, at + 8);
            const entry: u32 = @intCast(at / 16);
            if (tag == DT_NULL) break;
            if (tag == DT_RELA) {
                rela_entry = entry;
                dynamic_info.rela_vaddr = value;
            } else if (tag == DT_RELASZ) {
                relasz_entry = entry;
                dynamic_info.rela_size = value;
            } else if (tag == DT_RELAENT) {
                if (value != 24) return error.UnexpectedHostLayout;
            } else if (tag == DT_RELR or tag == DT_REL or tag == DT_TEXTREL) {
                return error.UnexpectedHostLayout;
            }
        }
        // The generated object's anchor word makes LLD write a table.
        dynamic_info.rela_entry = rela_entry orelse return error.UnexpectedHostLayout;
        dynamic_info.relasz_entry = relasz_entry orelse return error.UnexpectedHostLayout;
        for (0..shnum) |index| {
            const at_header: usize = @intCast(shoff + index * 64);
            if (readU32(exe, at_header + 4) == SHT_RELA and readU64(exe, at_header + 16) == dynamic_info.rela_vaddr) {
                dynamic_info.rela_section = @intCast(index);
                dynamic_info.rela_offset = readU64(exe, at_header + 24);
            }
        }
        if (dynamic_info.rela_section == 0) return error.UnexpectedHostLayout;
    }

    // The host's bytes end with its string table, so a link appends the
    // app's names to it in place; the section header table moves to the
    // record, since every link writes its own.
    if (shoff + @as(u64, shnum) * 64 != exe.len) return error.UnexpectedHostLayout;
    const sht = try allocator.dupe(u8, exe[@intCast(shoff)..][0 .. @as(usize, shnum) * 64]);
    defer allocator.free(sht);
    for (0..shnum) |index| {
        const at = index * 64;
        if (readU32(sht, at + 4) == SHT_NOBITS) continue;
        if (readU64(sht, at + 24) + readU64(sht, at + 32) > shoff) return error.UnexpectedHostLayout;
    }
    var host_len: u64 = shoff;
    var moved_strtab: ?[]const u8 = null;
    if (symtab_index != 0) {
        const at = @as(usize, strtab_index) * 64;
        const offset = readU64(sht, at + 24);
        const size = readU64(sht, at + 32);
        if (offset + size != shoff) {
            moved_strtab = exe[@intCast(offset)..][0..@intCast(size)];
            std.mem.writeInt(u64, sht[at + 24 ..][0..8], shoff, .little);
            host_len = shoff + size;
        }
    }

    var end: u64 = host_offset + host_len;
    end = std.mem.alignForward(u64, end, 8);
    const sht_offset = end;
    end += sht.len;
    const symbols_offset = end;
    end += symbols.items.len * @sizeOf(HostSymbol);
    const provides_offset = end;
    end += provide_names.len * @sizeOf(u32);
    end = std.mem.alignForward(u64, end, 8);
    const windows_offset = end;
    end += windows.len * @sizeOf(Window);
    const strings_offset = end;
    end += strings.items.len;
    const total = std.mem.alignForward(u64, end, 16);
    if (std.math.cast(u32, total) == null) return error.HostTooLarge;

    const out = try allocator.alignedAlloc(u8, .@"16", @intCast(total));
    @memset(out, 0);
    const header: Header = .{
        .magic = magic,
        .version = format_version,
        .host_offset = host_offset,
        .host_size = host_len,
        .host_end_vaddr = host_end,
        .phdr_offset = phoff,
        .phnum = phnum,
        .first_spare = first_spare,
        .build_id_offset = build_id_offset,
        .build_id_size = build_id_size,
        .shnum = shnum,
        .sht_offset = sht_offset,
        .shstrndx = shstrndx,
        .symtab_index = symtab_index,
        .strtab_index = strtab_index,
        .debug_line_index = debug_indices[0],
        .debug_info_index = debug_indices[1],
        .debug_abbrev_index = debug_indices[2],
        .symbols_offset = @intCast(symbols_offset),
        .symbol_count = @intCast(symbols.items.len),
        .provides_offset = @intCast(provides_offset),
        .provide_count = @intCast(provide_names.len),
        .strings_offset = @intCast(strings_offset),
        .strings_size = @intCast(strings.items.len),
        .kind = @backingInt(kind),
        .windows_offset = @intCast(windows_offset),
        .dynamic_offset = dynamic_info.offset,
        .rela_vaddr = dynamic_info.rela_vaddr,
        .rela_offset = dynamic_info.rela_offset,
        .rela_size = dynamic_info.rela_size,
        .rela_section = dynamic_info.rela_section,
        .rela_entry = dynamic_info.rela_entry,
        .relasz_entry = dynamic_info.relasz_entry,
        .total_size = total,
        .host_digest = @splat(0),
    };
    @memcpy(out[0..@sizeOf(Header)], std.mem.asBytes(&header));
    @memcpy(out[host_offset..][0..@intCast(shoff)], exe[0..@intCast(shoff)]);
    if (moved_strtab) |strtab| @memcpy(out[@intCast(host_offset + shoff)..][0..strtab.len], strtab);
    @memcpy(out[@intCast(sht_offset)..][0..sht.len], sht);
    var host_digest: [32]u8 = undefined;
    std.crypto.hash.Blake3.hash(out[host_offset..][0..@intCast(host_len)], &host_digest, .{});
    @memcpy(out[@offsetOf(Header, "host_digest")..][0..32], &host_digest);
    @memcpy(out[@intCast(symbols_offset)..][0 .. symbols.items.len * @sizeOf(HostSymbol)], std.mem.sliceAsBytes(symbols.items));
    @memcpy(out[@intCast(provides_offset)..][0 .. provide_names.len * @sizeOf(u32)], std.mem.sliceAsBytes(provide_names));
    @memcpy(out[@intCast(strings_offset)..][0..strings.items.len], strings.items);
    @memcpy(out[@intCast(windows_offset)..][0 .. windows.len * @sizeOf(Window)], std.mem.sliceAsBytes(windows));
    return out;
}

/// What a position-independent host's patch link reads of its dynamic relocations.
const DynamicInfo = struct {
    offset: u64 = 0,
    rela_vaddr: u64 = 0,
    rela_offset: u64 = 0,
    rela_size: u64 = 0,
    rela_section: u32 = 0,
    rela_entry: u32 = 0,
    relasz_entry: u32 = 0,
};

/// A section-backed window of one provide, in name order.
pub const Window = extern struct {
    vaddr: u64,
    /// The window's offset in the host's bytes.
    offset: u64,
    size: u64,
    /// The provide's `ProvideKind`.
    kind: u32,
    reserved: u32 = 0,
};

/// Why bytes are not a host record this compiler wrote, which only Debug
/// builds check.
pub const ReadError = error{InvalidRecord};

/// Read access to a host record, borrowing its bytes.
pub const View = struct {
    bytes: []align(16) const u8,
    header: Header,

    /// Whether `bytes` is as long as the record's header says it was
    /// written: the one check a release build makes of a cached record
    /// (design.md "Cache storage").
    pub fn lengthMatches(bytes: []align(16) const u8) bool {
        if (bytes.len < @sizeOf(Header)) return false;
        return std.mem.bytesToValue(Header, bytes[0..@sizeOf(Header)]).total_size == bytes.len;
    }

    /// View `bytes`, which only this compiler writes. Debug builds check
    /// that they are a record it wrote (design.md "Cache storage").
    pub fn init(bytes: []align(16) const u8) ReadError!View {
        if (@import("base").checks_cache_contents) try check(bytes);
        return .{ .bytes = bytes, .header = std.mem.bytesToValue(Header, bytes[0..@sizeOf(Header)]) };
    }

    fn check(bytes: []align(16) const u8) ReadError!void {
        if (bytes.len < @sizeOf(Header)) return error.InvalidRecord;
        const header = std.mem.bytesToValue(Header, bytes[0..@sizeOf(Header)]);
        if (!std.mem.eql(u8, &header.magic, &magic) or header.version != format_version) return error.InvalidRecord;
        if (header.total_size != bytes.len or header.host_offset != host_offset) return error.InvalidRecord;
        if (host_offset + header.host_size > bytes.len) return error.InvalidRecord;
        if (header.symbols_offset % 8 != 0 or header.provides_offset % 4 != 0) return error.InvalidRecord;
        if (@as(u64, header.symbols_offset) + @as(u64, header.symbol_count) * @sizeOf(HostSymbol) > bytes.len) return error.InvalidRecord;
        if (@as(u64, header.provides_offset) + @as(u64, header.provide_count) * 4 > bytes.len) return error.InvalidRecord;
        if (@as(u64, header.strings_offset) + header.strings_size > bytes.len or header.strings_size == 0) return error.InvalidRecord;
        if (bytes[header.strings_offset + header.strings_size - 1] != 0) return error.InvalidRecord;
        if (header.phdr_offset + @as(u64, header.phnum) * phdr_size > header.host_size) return error.InvalidRecord;
        if (header.sht_offset % 8 != 0 or header.sht_offset + @as(u64, header.shnum) * 64 > bytes.len) return error.InvalidRecord;
        if (header.build_id_offset + header.build_id_size > header.host_size) return error.InvalidRecord;
        if (header.host_end_vaddr > app_base) return error.InvalidRecord;
        const kind = std.enums.fromInt(Kind, header.kind) orelse return error.InvalidRecord;
        if (kind.positionIndependent()) {
            if (header.windows_offset % 8 != 0 or @as(u64, header.windows_offset) + @as(u64, header.provide_count) * @sizeOf(Window) > bytes.len) return error.InvalidRecord;
            if (header.dynamic_offset >= header.host_size or header.rela_offset + header.rela_size > header.host_size or header.rela_section >= header.shnum) return error.InvalidRecord;
        }
        if (header.host_size < 64) return error.InvalidRecord;
        const machine = readU16(bytes[host_offset..], 18);
        if (machine != EM_X86_64 and machine != EM_AARCH64) return error.InvalidRecord;
        if (readU16(bytes[host_offset..], 16) != @as(u16, if (kind.positionIndependent()) ET_DYN else ET_EXEC)) return error.InvalidRecord;
    }

    /// Whether the host is an AArch64 executable rather than an x86_64 one.
    pub fn arm64(self: View) bool {
        return readU16(self.host(), 18) == EM_AARCH64;
    }

    /// The host executable's bytes, ending with its string table when it
    /// has a symbol table; its section header table is in `section`.
    pub fn host(self: View) []const u8 {
        return self.bytes[host_offset..][0..@intCast(self.header.host_size)];
    }
    pub fn symbols(self: View) []const HostSymbol {
        const start: [*]const HostSymbol = @ptrCast(@alignCast(self.bytes.ptr + self.header.symbols_offset));
        return start[0..self.header.symbol_count];
    }
    pub fn name(self: View, offset: u32) []const u8 {
        return std.mem.sliceTo(self.bytes[self.header.strings_offset + offset ..], 0);
    }
    /// The `provides` symbols in name order; the `index`th owns the window
    /// at `provideAddress(index)`.
    pub fn provideName(self: View, index: usize) []const u8 {
        const offsets: [*]const u32 = @ptrCast(@alignCast(self.bytes.ptr + self.header.provides_offset));
        return self.name(offsets[index]);
    }
    pub fn provideCount(self: View) usize {
        return self.header.provide_count;
    }
    /// Whether the host is a shared library.
    pub fn shared(self: View) bool {
        return self.header.kind == @backingInt(Kind.shared);
    }
    /// Whether runtime startup must apply load-base relocations.
    pub fn positionIndependent(self: View) bool {
        return self.header.kind != @backingInt(Kind.executable);
    }
    /// Whether provides occupy typed host sections rather than fixed app windows.
    pub fn hasWindowSections(self: View) bool {
        return self.positionIndependent();
    }
    /// Section-backed windows, one per provide in name order; empty for
    /// a fixed executable, whose windows are `provideAddress`.
    pub fn windows(self: View) []const Window {
        if (!self.hasWindowSections()) return &.{};
        const start: [*]const Window = @ptrCast(@alignCast(self.bytes.ptr + self.header.windows_offset));
        return start[0..self.header.provide_count];
    }
    /// The address of the kept symbol `wanted`, when the host defines it.
    pub fn findSymbol(self: View, wanted: []const u8) ?u64 {
        const all = self.symbols();
        var low: usize = 0;
        var high: usize = all.len;
        while (low < high) {
            const mid = low + (high - low) / 2;
            switch (std.mem.order(u8, self.name(all[mid].name), wanted)) {
                .lt => low = mid + 1,
                .gt => high = mid,
                .eq => return all[mid].vaddr,
            }
        }
        return null;
    }
    /// The host's section header `index`.
    pub fn section(self: View, index: u32) SectionHeader {
        const at: usize = @intCast(self.header.sht_offset + @as(u64, index) * 64);
        const bytes: []const u8 = self.bytes;
        return .{
            .name = readU32(bytes, at),
            .type = readU32(bytes, at + 4),
            .flags = readU64(bytes, at + 8),
            .addr = readU64(bytes, at + 16),
            .offset = readU64(bytes, at + 24),
            .size = readU64(bytes, at + 32),
            .link = readU32(bytes, at + 40),
            .info = readU32(bytes, at + 44),
            .addralign = readU64(bytes, at + 48),
            .entsize = readU64(bytes, at + 56),
        };
    }
};

/// One ELF section header, as the patch link reads and rewrites it.
pub const SectionHeader = struct {
    name: u32,
    type: u32,
    flags: u64,
    addr: u64,
    offset: u64,
    size: u64,
    link: u32,
    info: u32,
    addralign: u64,
    entsize: u64,

    /// Encode the header into its 64 bytes.
    pub fn write(self: SectionHeader, out: *[64]u8) void {
        std.mem.writeInt(u32, out[0..4], self.name, .little);
        std.mem.writeInt(u32, out[4..8], self.type, .little);
        std.mem.writeInt(u64, out[8..16], self.flags, .little);
        std.mem.writeInt(u64, out[16..24], self.addr, .little);
        std.mem.writeInt(u64, out[24..32], self.offset, .little);
        std.mem.writeInt(u64, out[32..40], self.size, .little);
        std.mem.writeInt(u32, out[40..44], self.link, .little);
        std.mem.writeInt(u32, out[44..48], self.info, .little);
        std.mem.writeInt(u64, out[48..56], self.addralign, .little);
        std.mem.writeInt(u64, out[56..64], self.entsize, .little);
    }
};

fn findSorted(list: []const []const u8, wanted: []const u8) ?usize {
    var low: usize = 0;
    var high: usize = list.len;
    while (low < high) {
        const mid = low + (high - low) / 2;
        switch (std.mem.order(u8, list[mid], wanted)) {
            .lt => low = mid + 1,
            .gt => high = mid,
            .eq => return mid,
        }
    }
    return null;
}

fn sliceAt(bytes: []const u8, offset: u64, size: u64) ?[]const u8 {
    if (offset > bytes.len or bytes.len - offset < size) return null;
    return bytes[@intCast(offset)..][0..@intCast(size)];
}

fn readU16(bytes: []const u8, at: usize) u16 {
    return std.mem.readInt(u16, bytes[at..][0..2], .little);
}
fn readU32(bytes: []const u8, at: usize) u32 {
    return std.mem.readInt(u32, bytes[at..][0..4], .little);
}
fn readU64(bytes: []const u8, at: usize) u64 {
    return std.mem.readInt(u64, bytes[at..][0..8], .little);
}

const PT_LOAD = 1;
const PT_NOTE = 4;
const ET_REL = 1;
const ET_EXEC = 2;
const ET_DYN = 3;
const PT_DYNAMIC = 2;
const DT_NULL = 0;
const DT_RELA = 7;
const DT_RELASZ = 8;
const DT_RELAENT = 9;
const DT_REL = 17;
const DT_TEXTREL = 22;
const DT_RELR = 36;
const EM_X86_64 = 62;
const EM_AARCH64 = 183;
const SHT_PROGBITS = 1;
const SHT_SYMTAB = 2;
const SHT_STRTAB = 3;
const SHT_RELA = 4;
const SHT_NOTE = 7;
const SHT_NOBITS = 8;
const R_X86_64_64 = 1;
const R_AARCH64_ABS64 = 257;
const x86_64_int3: u8 = 0xcc;
const arm64_brk: u32 = 0xd420_0000;
const SHF_WRITE = 0x1;
const SHF_ALLOC = 0x2;
const SHF_EXECINSTR = 0x4;
const SHF_INFO_LINK = 0x40;
const SHF_GNU_RETAIN = 0x200000;
const SHN_ABS = 0xfff1;
const STB_LOCAL = 0;
const STB_GLOBAL = 1;
const STB_WEAK = 2;
const STT_NOTYPE = 0;
const STT_OBJECT = 1;
const STT_FUNC = 2;
const STT_SECTION = 3;
const STV_HIDDEN = 2;

/// The header offset of the generated object's section named `wanted`.
fn testSection(object: []const u8, wanted: []const u8) error{TestUnexpectedResult}!usize {
    const shoff = readU64(object, 40);
    const names_at: usize = @intCast(shoff + @as(u64, readU16(object, 62)) * 64);
    const names = object[@intCast(readU64(object, names_at + 24))..];
    for (0..readU16(object, 60)) |index| {
        const at: usize = @intCast(shoff + index * 64);
        if (std.mem.eql(u8, std.mem.sliceTo(names[readU32(object, at)..], 0), wanted)) return at;
    }
    return error.TestUnexpectedResult;
}

/// The generated object carries the spare notes first, alternating 4- and
/// 8-byte alignment, so LLD writes program header entries for them.
fn expectSpareNotes(object: []const u8) error{ TestUnexpectedResult, TestExpectedEqual }!void {
    const shoff = readU64(object, 40);
    inline for (0..spare_notes) |index| {
        const at = try testSection(object, std.fmt.comptimePrint("{s}{d}", .{ spare_note_prefix, index }));
        try std.testing.expectEqual(shoff + (1 + index) * 64, at);
        try std.testing.expectEqual(@as(u32, SHT_NOTE), readU32(object, at + 4));
        try std.testing.expectEqual(@as(u64, SHF_ALLOC | SHF_GNU_RETAIN), readU64(object, at + 8));
        try std.testing.expectEqual(@as(u64, if (index % 2 == 0) 4 else 8), readU64(object, at + 48));
        try std.testing.expectEqualSlices(u8, &spare_note, object[@intCast(readU64(object, at + 24))..][0..@intCast(readU64(object, at + 32))]);
    }
}

test "the host link object defines each provide at its window" {
    const allocator = std.testing.allocator;
    const object = try linkObject(allocator, false, &.{ "roc_answer", "roc_main" });
    defer allocator.free(object);
    try std.testing.expectEqual(@as(u16, EM_X86_64), readU16(object, 18));
    try expectSpareNotes(object);
    const symtab = try testSection(object, ".symtab");
    const entries = object[@intCast(readU64(object, symtab + 24))..][0..@intCast(readU64(object, symtab + 32))];
    try std.testing.expectEqual(@as(usize, 3 * 24), entries.len);
    try std.testing.expectEqual(provideAddress(1), readU64(entries, 2 * 24 + 8));
    try std.testing.expectEqual(@as(u16, SHN_ABS), readU16(entries, 24 + 6));
    const aarch64 = try linkObject(allocator, true, &.{ "roc_answer", "roc_main" });
    defer allocator.free(aarch64);
    try std.testing.expectEqual(@as(u16, EM_AARCH64), readU16(aarch64, 18));
    try std.testing.expectEqualSlices(u8, object[20..], aarch64[20..]);
}

test "a position-independent host object defines section windows and anchors a relocation" {
    const allocator = std.testing.allocator;
    for ([_]bool{ false, true }) |arm64| {
        const object = try linkPositionIndependentObject(allocator, arm64, &.{
            .{ .name = "roc_config", .kind = .data, .size = 24 },
            .{ .name = "roc_main", .kind = .procedure, .size = 0 },
        });
        defer allocator.free(object);
        try std.testing.expectEqual(@as(u16, if (arm64) EM_AARCH64 else EM_X86_64), readU16(object, 18));
        try expectSpareNotes(object);
        const shoff = readU64(object, 40);
        const procedures = try testSection(object, procedure_section_name);
        const values = try testSection(object, value_section_name);
        try std.testing.expectEqual(procedure_window, readU64(object, procedures + 32));
        try std.testing.expectEqual(@as(u64, 32), readU64(object, values + 32));
        // Each window is its provide's symbol, sized to the window.
        const symtab = try testSection(object, ".symtab");
        const symbols = object[@intCast(readU64(object, symtab + 24))..][0..@intCast(readU64(object, symtab + 32))];
        try std.testing.expectEqual(@as(usize, 4 * 24), symbols.len);
        const Expected = struct { section: usize, type: u8, size: u64 };
        for ([_]Expected{
            .{ .section = values, .type = STT_OBJECT, .size = 32 },
            .{ .section = procedures, .type = STT_FUNC, .size = procedure_window },
        }, 2..) |expected, index| {
            const entry = symbols[index * 24 ..][0..24];
            try std.testing.expectEqual(expected.type, entry[4] & 0xf);
            try std.testing.expectEqual(@as(u64, (expected.section - shoff) / 64), readU16(entry, 6));
            try std.testing.expectEqual(expected.size, readU64(entry, 16));
        }
        // The anchor is one absolute word against the first note's section
        // symbol.
        try std.testing.expectEqual(@as(u16, 1), readU16(symbols, 24 + 6));
        const rela = try testSection(object, ".rela.rocanchor");
        try std.testing.expectEqual(@as(u64, 24), readU64(object, rela + 32));
        const info = readU64(object, @intCast(readU64(object, rela + 24) + 8));
        const r_type: u64 = if (arm64) R_AARCH64_ABS64 else R_X86_64_64;
        try std.testing.expectEqual((@as(u64, 1) << 32) | r_type, info);
    }
}

test "a host key is a function of contents, not of where they are" {
    const input: KeyInput = .{ .record_version = format_version, .target = "x64musl", .link_abi = "musl", .provides = &.{"roc_main"}, .keep = &.{"roc_alloc"}, .link_items = &.{ "crt1.o", "libhost.a" }, .bundle_hash = null, .input_digests = &.{ @splat(1), @splat(2) } };
    const baseline = key(input);
    try std.testing.expectEqual(baseline, key(input));
    var changed = input;
    changed.input_digests = &.{ @splat(1), @splat(3) };
    try std.testing.expect(!std.mem.eql(u8, &baseline, &key(changed)));
    var bundled = input;
    bundled.bundle_hash = "abc";
    try std.testing.expect(!std.mem.eql(u8, &baseline, &key(bundled)));
    var sized = input;
    sized.provide_layouts = &.{.{ .name = "roc_main", .kind = .procedure, .size = 0 }};
    try std.testing.expect(!std.mem.eql(u8, &baseline, &key(sized)));
    var pie = sized;
    pie.pie = true;
    var shared = sized;
    shared.shared = true;
    try std.testing.expect(!std.mem.eql(u8, &key(sized), &key(pie)));
    try std.testing.expect(!std.mem.eql(u8, &key(shared), &key(pie)));
}
