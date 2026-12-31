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
//! reserves, in the host's first loadable segment, room for a larger copy of
//! the program header table, which the post-processing moves there with
//! spare entries for the app's segments. The table keeps the distance from
//! its file offset to its address that the first segment has, so every
//! kernel computes `AT_PHDR` for it correctly.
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
const compiler_identity = @import("compiler_identity");
const eh_frame = @import("backend").dev.object.eh_frame;
const gnu_property = @import("backend").dev.object.gnu_property;
const eh_frame_link = @import("eh_frame_link.zig");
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
/// Program header entries the reserved table holds.
pub const phdr_capacity: u32 = 32;
/// Spare program header entries kept for the app: two for its segments, and
/// a third for `PT_GNU_EH_FRAME` when the host has none.
pub const spare_phdrs: u32 = 4;

const phdr_size = 56;
const page_size = 4096;

/// The address of the window of the `index`th `provides` symbol, in name
/// order.
pub fn provideAddress(index: usize) u64 {
    return app_base + @as(u64, index) * provide_window;
}

const reserve_section_name = ".roc_phdrs";

/// The generated object of a host link: the reserved program header table
/// and an absolute definition of every name in `provides`, which must be
/// sorted and distinct. `arm64` selects the AArch64 machine over x86_64.
pub fn linkObject(allocator: Allocator, arm64: bool, provides: []const []const u8) Allocator.Error![]u8 {
    var out: std.ArrayList(u8) = .empty;
    errdefer out.deinit(allocator);
    try out.appendNTimes(allocator, 0, 64);
    const reserve_offset = out.items.len;
    const reserve_size = phdr_capacity * phdr_size;
    try out.appendNTimes(allocator, 0, reserve_size);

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
    const shstrtab = "\x00" ++ reserve_section_name ++ "\x00.symtab\x00.strtab\x00.shstrtab\x00" ++ gnu_property.section_name ++ "\x00";
    const name_reserve = 1;
    const name_symtab = name_reserve + reserve_section_name.len + 1;
    const name_strtab = name_symtab + ".symtab".len + 1;
    const name_shstrtab = name_strtab + ".strtab".len + 1;
    const name_property = name_shstrtab + ".shstrtab".len + 1;
    const shstrtab_offset = out.items.len;
    try out.appendSlice(allocator, shstrtab);
    // An AArch64 host's objects claim Branch Target Identification, and so
    // does this one: the procedure windows a link writes start with a
    // landing pad (`jump_window.writeJump`).
    const property_offset = if (arm64) try appendPropertyNote(allocator, &out) else 0;
    while (out.items.len % 8 != 0) try out.append(allocator, 0);
    const shoff = out.items.len;
    const ObjectHeader = struct { name: u32, type: u32, flags: u64, offset: u64, size: u64, link: u32, info: u32, addralign: u64, entsize: u64 };
    const all_headers = [_]ObjectHeader{
        std.mem.zeroes(ObjectHeader),
        .{ .name = name_reserve, .type = SHT_PROGBITS, .flags = SHF_ALLOC | SHF_GNU_RETAIN, .offset = reserve_offset, .size = reserve_size, .link = 0, .info = 0, .addralign = 8, .entsize = 0 },
        .{ .name = name_symtab, .type = SHT_SYMTAB, .flags = 0, .offset = symtab_offset, .size = symtab_size, .link = 3, .info = 1, .addralign = 8, .entsize = 24 },
        .{ .name = name_strtab, .type = SHT_STRTAB, .flags = 0, .offset = strtab_offset, .size = strtab.items.len, .link = 0, .info = 0, .addralign = 1, .entsize = 0 },
        .{ .name = name_shstrtab, .type = SHT_STRTAB, .flags = 0, .offset = shstrtab_offset, .size = shstrtab.len, .link = 0, .info = 0, .addralign = 1, .entsize = 0 },
        propertyHeader(ObjectHeader, name_property, property_offset),
    };
    const shstrndx = all_headers.len - 2;
    const headers = if (arm64) all_headers[0..] else all_headers[0 .. all_headers.len - 1];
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
    std.mem.writeInt(u16, ehdr[60..62], @intCast(headers.len), .little);
    std.mem.writeInt(u16, ehdr[62..64], shstrndx, .little);
    return try out.toOwnedSlice(allocator);
}

/// Append the property note claiming Branch Target Identification to a
/// generated object, 8-byte aligned, and return its offset.
fn appendPropertyNote(allocator: Allocator, out: *std.ArrayList(u8)) Allocator.Error!usize {
    while (out.items.len % 8 != 0) try out.append(allocator, 0);
    const offset = out.items.len;
    try out.appendSlice(allocator, &gnu_property.bti_note);
    return offset;
}

/// The section header of a note `appendPropertyNote` appended at `offset`.
fn propertyHeader(comptime ObjectHeader: type, name: u32, offset: usize) ObjectHeader {
    return .{ .name = name, .type = gnu_property.SHT_NOTE, .flags = SHF_ALLOC, .offset = offset, .size = gnu_property.bti_note.len, .link = 0, .info = 0, .addralign = 8, .entsize = 0 };
}

/// The section of a position-independent host's procedure windows.
const procedure_section_name = ".rocprov";
/// The section of a position-independent host's value windows.
const value_section_name = ".rocprovd";

/// The generated object of a position-independent host link: the reserved program
/// header table, a window section defining each provide (`provides`, sorted
/// and distinct, with their layouts), as a Mach-O or COFF host's object
/// does, and one absolute word against the reserve, whose relocation gives
/// the image a dynamic relocation table for the patch link to extend.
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
    const reserve_offset = out.items.len;
    const reserve_size = phdr_capacity * phdr_size;
    try out.appendNTimes(allocator, 0, reserve_size);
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
        // The anchor word: the reserve's address, through the reserve's
        // section symbol (index 1).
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
                std.mem.writeInt(u16, entry[6..8], 2, .little);
                std.mem.writeInt(u64, entry[8..16], procedure_at, .little);
                procedure_at += size;
            },
            .data => {
                entry[4] = (STB_GLOBAL << 4) | STT_OBJECT;
                std.mem.writeInt(u16, entry[6..8], 3, .little);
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
    const shstrtab = "\x00" ++ reserve_section_name ++ "\x00" ++ procedure_section_name ++ "\x00" ++ value_section_name ++ "\x00.rocanchor\x00.rela.rocanchor\x00.symtab\x00.strtab\x00.shstrtab\x00" ++ gnu_property.section_name ++ "\x00";
    const name_reserve = 1;
    const name_procedures = name_reserve + reserve_section_name.len + 1;
    const name_values = name_procedures + procedure_section_name.len + 1;
    const name_anchor = name_values + value_section_name.len + 1;
    const name_rela = name_anchor + ".rocanchor".len + 1;
    const name_symtab = name_rela + ".rela.rocanchor".len + 1;
    const name_strtab = name_symtab + ".symtab".len + 1;
    const name_shstrtab = name_strtab + ".strtab".len + 1;
    const name_property = name_shstrtab + ".shstrtab".len + 1;
    const shstrtab_offset = out.items.len;
    try out.appendSlice(allocator, shstrtab);
    // See `linkObject`.
    const property_offset = if (arm64) try appendPropertyNote(allocator, &out) else 0;
    while (out.items.len % 8 != 0) try out.append(allocator, 0);
    const shoff = out.items.len;
    const ObjectHeader = struct { name: u32, type: u32, flags: u64, offset: u64, size: u64, link: u32, info: u32, addralign: u64, entsize: u64 };
    const symtab_index = 6;
    const all_headers = [_]ObjectHeader{
        std.mem.zeroes(ObjectHeader),
        .{ .name = name_reserve, .type = SHT_PROGBITS, .flags = SHF_ALLOC | SHF_GNU_RETAIN, .offset = reserve_offset, .size = reserve_size, .link = 0, .info = 0, .addralign = 8, .entsize = 0 },
        .{ .name = name_procedures, .type = SHT_PROGBITS, .flags = SHF_ALLOC | SHF_EXECINSTR | SHF_GNU_RETAIN, .offset = procedure_offset, .size = procedure_size, .link = 0, .info = 0, .addralign = window_align, .entsize = 0 },
        .{ .name = name_values, .type = SHT_PROGBITS, .flags = SHF_ALLOC | SHF_WRITE | SHF_GNU_RETAIN, .offset = value_offset, .size = value_size, .link = 0, .info = 0, .addralign = window_align, .entsize = 0 },
        .{ .name = name_anchor, .type = SHT_PROGBITS, .flags = SHF_ALLOC | SHF_WRITE | SHF_GNU_RETAIN, .offset = anchor_offset, .size = 8, .link = 0, .info = 0, .addralign = 8, .entsize = 0 },
        .{ .name = name_rela, .type = SHT_RELA, .flags = SHF_INFO_LINK, .offset = rela_offset, .size = 24, .link = symtab_index, .info = 4, .addralign = 8, .entsize = 24 },
        .{ .name = name_symtab, .type = SHT_SYMTAB, .flags = 0, .offset = symtab_offset, .size = symtab_size, .link = 7, .info = 2, .addralign = 8, .entsize = 24 },
        .{ .name = name_strtab, .type = SHT_STRTAB, .flags = 0, .offset = strtab_offset, .size = strtab.items.len, .link = 0, .info = 0, .addralign = 1, .entsize = 0 },
        .{ .name = name_shstrtab, .type = SHT_STRTAB, .flags = 0, .offset = shstrtab_offset, .size = shstrtab.len, .link = 0, .info = 0, .addralign = 1, .entsize = 0 },
        propertyHeader(ObjectHeader, name_property, property_offset),
    };
    const shstrndx = all_headers.len - 2;
    const headers = if (arm64) all_headers[0..] else all_headers[0 .. all_headers.len - 1];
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
    std.mem.writeInt(u16, ehdr[60..62], @intCast(headers.len), .little);
    std.mem.writeInt(u16, ehdr[62..64], shstrndx, .little);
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
    const compat_hash = compiler_identity.compatibilityHash();
    hasher.update(&compat_hash);
    hashU64(&hasher, input.record_version);
    hashU64(&hasher, app_base);
    hashU64(&hasher, provide_window);
    hashU64(&hasher, phdr_capacity);
    hashU64(&hasher, spare_phdrs);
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
pub const format_version: u32 = 9;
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
    /// The call frame information's section and its index's section; 0
    /// when the host has none. A link moves the host's records into the
    /// app's (`patch_link.zig`).
    eh_frame_index: u32,
    eh_frame_hdr_index: u32,
    /// The program header naming the index: the host's `PT_GNU_EH_FRAME`,
    /// or the spare after the app's segments when the host has none.
    eh_frame_phdr: u32,
    /// The length of the host's records, up to its section's terminator.
    eh_records_size: u64,
    /// The PC-relative pointers of the host's records, which a link moves
    /// with them (`eh_frame.MovedField`).
    eh_moves_offset: u32,
    eh_move_count: u32,
    /// The host's FDEs by code address, which a link's index starts with
    /// (`eh_frame_link.HostFde`).
    eh_index_offset: u32,
    eh_fde_count: u32,
    /// The offset in the host's bytes of its
    /// `GNU_PROPERTY_AARCH64_FEATURE_1_AND` word when that word claims
    /// Branch Target Identification, which a link whose app region does not
    /// clears; 0 when the host makes no claim.
    bti_feature_offset: u64,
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
    if (!fits(exe.len, phoff, @as(u64, phnum) * phdr_size) or !fits(exe.len, shoff, @as(u64, shnum) * 64)) return error.UnexpectedHostLayout;
    if (phnum + spare_phdrs > phdr_capacity) return error.UnexpectedHostLayout;

    // The first loadable segment maps file offset 0; the reserved table
    // must keep its distance from offset to address.
    var first_delta: ?u64 = null;
    var host_end: u64 = 0;
    var dynamic: ?[2]u64 = null;
    var eh_frame_phdr: ?u32 = null;
    for (0..phnum) |index| {
        const at: usize = @intCast(phoff + index * phdr_size);
        if (readU32(exe, at) == PT_DYNAMIC) dynamic = .{ readU64(exe, at + 8), readU64(exe, at + 32) };
        if (readU32(exe, at) == PT_GNU_EH_FRAME) eh_frame_phdr = @intCast(index);
        if (readU32(exe, at) != PT_LOAD) continue;
        const offset = readU64(exe, at + 8);
        const vaddr = readU64(exe, at + 16);
        const memsz = readU64(exe, at + 40);
        if (offset == 0 and first_delta == null) first_delta = vaddr;
        host_end = @max(host_end, std.math.add(u64, vaddr, memsz) catch return error.UnexpectedHostLayout);
    }
    const delta = first_delta orelse return error.UnexpectedHostLayout;
    if (host_end > app_base) return error.HostTooLarge;

    const names_header: usize = @intCast(shoff + @as(u64, shstrndx) * 64);
    const names = sliceAt(exe, readU64(exe, names_header + 24), readU64(exe, names_header + 32)) orelse return error.UnexpectedHostLayout;
    var reserve_offset: ?u64 = null;
    var build_id_offset: u64 = 0;
    var build_id_size: u32 = 0;
    var symtab_index: u32 = 0;
    var debug_indices = [_]u32{ 0, 0, 0 };
    var eh_frame_index: u32 = 0;
    var eh_frame_hdr_index: u32 = 0;
    var eh_records_size: u64 = 0;
    var host_records: eh_frame_link.HostRecords = .{ .moves = &.{}, .index = &.{} };
    defer host_records.deinit(allocator);
    // Section-backed windows, by their address and file offset.
    var procedure_section: ?[2]u64 = null;
    var value_section: ?[2]u64 = null;
    var bti_feature_offset: u64 = 0;
    for (0..shnum) |index| {
        const at: usize = @intCast(shoff + index * 64);
        const name_offset = readU32(exe, at);
        if (name_offset >= names.len) return error.UnexpectedHostLayout;
        const name = std.mem.sliceTo(names[name_offset..], 0);
        const section_type = readU32(exe, at + 4);
        const addr = readU64(exe, at + 16);
        const offset = readU64(exe, at + 24);
        const size = readU64(exe, at + 32);
        if (std.mem.eql(u8, name, reserve_section_name)) {
            if (size != phdr_capacity * phdr_size or addr != (std.math.add(u64, offset, delta) catch return error.UnexpectedHostLayout)) return error.UnexpectedHostLayout;
            reserve_offset = offset;
        } else if (std.mem.eql(u8, name, procedure_section_name)) {
            procedure_section = .{ addr, offset };
        } else if (std.mem.eql(u8, name, value_section_name)) {
            value_section = .{ addr, offset };
        } else if (section_type == gnu_property.SHT_NOTE and std.mem.eql(u8, name, gnu_property.section_name)) {
            const notes = sliceAt(exe, offset, size) orelse return error.UnexpectedHostLayout;
            if (machine == EM_AARCH64) {
                if (gnu_property.aarch64FeatureWord(notes) catch return error.UnexpectedHostLayout) |word| {
                    if (readU32(notes, word) & gnu_property.GNU_PROPERTY_AARCH64_FEATURE_1_BTI != 0) bti_feature_offset = offset + word;
                }
            }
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
        } else if (std.mem.eql(u8, name, ".eh_frame")) {
            // A link copies its records into the app region, which moves
            // their pointers relative to their place by at most the 2 GiB
            // the app region spans: a move to its start shows they hold one
            // of the forms a link can relocate, wide enough to reach.
            // Their pointers, their FDEs and their length are recorded for
            // every link, which then reads none of the records.
            const section_bytes = sliceAt(exe, offset, size) orelse return error.UnexpectedHostLayout;
            const records = section_bytes[0 .. eh_frame_link.recordsEnd(section_bytes) orelse return error.UnexpectedHostLayout];
            host_records = eh_frame_link.HostRecords.read(allocator, records, addr) catch |err| return switch (err) {
                error.OutOfMemory => error.OutOfMemory,
                else => error.UnexpectedHostLayout,
            };
            const copy = try allocator.dupe(u8, records);
            defer allocator.free(copy);
            if (!eh_frame.moveFields(copy, host_records.moves, addr, app_base)) return error.UnexpectedHostLayout;
            eh_records_size = records.len;
            eh_frame_index = @intCast(index);
        } else if (std.mem.eql(u8, name, ".eh_frame_hdr")) {
            eh_frame_hdr_index = @intCast(index);
        } else if (std.mem.eql(u8, name, ".debug_line")) {
            debug_indices[0] = @intCast(index);
        } else if (std.mem.eql(u8, name, ".debug_info")) {
            debug_indices[1] = @intCast(index);
        } else if (std.mem.eql(u8, name, ".debug_abbrev")) {
            debug_indices[2] = @intCast(index);
        }
    }
    const table_offset = reserve_offset orelse return error.UnexpectedHostLayout;
    if (build_id_size == 0) return error.UnexpectedHostLayout;
    if (!fits(exe.len, table_offset, phdr_capacity * phdr_size)) return error.UnexpectedHostLayout;

    // Move the program header table into the reserved space, with spares.
    const new_phnum = phnum + spare_phdrs;
    const table = exe[@intCast(table_offset)..][0 .. new_phnum * phdr_size];
    @memmove(table[0 .. phnum * phdr_size], exe[@intCast(phoff)..][0 .. phnum * phdr_size]);
    @memset(table[phnum * phdr_size ..], 0);
    for (0..phnum) |index| {
        const entry = table[index * phdr_size ..][0..phdr_size];
        if (readU32(entry, 0) != PT_PHDR) continue;
        std.mem.writeInt(u64, entry[8..16], table_offset, .little);
        std.mem.writeInt(u64, entry[16..24], table_offset + delta, .little);
        std.mem.writeInt(u64, entry[24..32], table_offset + delta, .little);
        std.mem.writeInt(u64, entry[32..40], new_phnum * phdr_size, .little);
        std.mem.writeInt(u64, entry[40..48], new_phnum * phdr_size, .little);
    }
    std.mem.writeInt(u64, exe[32..40], table_offset, .little);
    std.mem.writeInt(u16, exe[56..58], @intCast(new_phnum), .little);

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
        if (!fits(shoff, readU64(sht, at + 24), readU64(sht, at + 32))) return error.UnexpectedHostLayout;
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
    end = std.mem.alignForward(u64, end, 8);
    const eh_moves = host_records.moves;
    const eh_index = host_records.index;
    const eh_index_offset = end;
    end += eh_index.len * @sizeOf(eh_frame_link.HostFde);
    const eh_moves_offset = end;
    end += eh_moves.len * @sizeOf(eh_frame.MovedField);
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
        .phdr_offset = table_offset,
        .phnum = new_phnum,
        .first_spare = phnum,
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
        .eh_frame_index = eh_frame_index,
        .eh_frame_hdr_index = eh_frame_hdr_index,
        .eh_frame_phdr = eh_frame_phdr orelse phnum + 2,
        .eh_records_size = eh_records_size,
        .eh_moves_offset = @intCast(eh_moves_offset),
        .eh_move_count = @intCast(eh_moves.len),
        .eh_index_offset = @intCast(eh_index_offset),
        .eh_fde_count = @intCast(eh_index.len),
        .bti_feature_offset = bti_feature_offset,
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
    @memcpy(out[@intCast(eh_index_offset)..][0 .. eh_index.len * @sizeOf(eh_frame_link.HostFde)], std.mem.sliceAsBytes(eh_index));
    @memcpy(out[@intCast(eh_moves_offset)..][0 .. eh_moves.len * @sizeOf(eh_frame.MovedField)], std.mem.sliceAsBytes(eh_moves));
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
        if (!fits(bytes.len, host_offset, header.host_size) or header.host_size < 64) return error.InvalidRecord;
        const host_bytes = bytes[host_offset..][0..@intCast(header.host_size)];
        if (header.symbols_offset % 8 != 0 or header.provides_offset % 4 != 0) return error.InvalidRecord;
        if (!fits(bytes.len, header.symbols_offset, @as(u64, header.symbol_count) * @sizeOf(HostSymbol))) return error.InvalidRecord;
        if (!fits(bytes.len, header.provides_offset, @as(u64, header.provide_count) * 4)) return error.InvalidRecord;
        if (!fits(bytes.len, header.strings_offset, header.strings_size) or header.strings_size == 0) return error.InvalidRecord;
        if (bytes[header.strings_offset + header.strings_size - 1] != 0) return error.InvalidRecord;
        if (!fits(header.host_size, header.phdr_offset, @as(u64, header.phnum) * phdr_size)) return error.InvalidRecord;
        if (header.phnum < 2 or header.first_spare > header.phnum - 2) return error.InvalidRecord;
        if (header.sht_offset % 8 != 0 or !fits(bytes.len, header.sht_offset, @as(u64, header.shnum) * 64)) return error.InvalidRecord;
        if (!fits(header.host_size, header.build_id_offset, header.build_id_size)) return error.InvalidRecord;
        if (header.bti_feature_offset != 0 and !fits(header.host_size, header.bti_feature_offset, 4)) return error.InvalidRecord;
        if (header.host_end_vaddr > app_base) return error.InvalidRecord;
        const kind = std.enums.fromInt(Kind, header.kind) orelse return error.InvalidRecord;
        if (kind.positionIndependent()) {
            if (header.windows_offset % 8 != 0 or !fits(bytes.len, header.windows_offset, @as(u64, header.provide_count) * @sizeOf(Window))) return error.InvalidRecord;
            if (!fits(header.host_size, header.rela_offset, header.rela_size) or header.rela_section >= header.shnum) return error.InvalidRecord;
            const last_entry = @max(header.rela_entry, header.relasz_entry);
            if (!fits(header.host_size, header.dynamic_offset, (@as(u64, last_entry) + 1) * 16)) return error.InvalidRecord;
        }
        if (header.eh_index_offset % 8 != 0 or !fits(bytes.len, header.eh_index_offset, @as(u64, header.eh_fde_count) * @sizeOf(eh_frame_link.HostFde))) return error.InvalidRecord;
        if (header.eh_moves_offset % 4 != 0 or !fits(bytes.len, header.eh_moves_offset, @as(u64, header.eh_move_count) * @sizeOf(eh_frame.MovedField))) return error.InvalidRecord;
        const machine = readU16(host_bytes, 18);
        if (machine != EM_X86_64 and machine != EM_AARCH64) return error.InvalidRecord;
        if (readU16(host_bytes, 16) != @as(u16, if (kind.positionIndependent()) ET_DYN else ET_EXEC)) return error.InvalidRecord;
        const view: View = .{ .bytes = bytes, .header = header };

        // The sections a patch link copies from: each must lie in the
        // host's bytes, and the string table must end them.
        if (header.shstrndx >= header.shnum or !view.sectionInHost(header.shstrndx)) return error.InvalidRecord;
        for ([_]u32{ header.debug_line_index, header.debug_info_index, header.debug_abbrev_index }) |index| {
            if (index != 0 and (index >= header.shnum or !view.sectionInHost(index))) return error.InvalidRecord;
        }
        if (header.symtab_index != 0) {
            if (header.symtab_index >= header.shnum or header.strtab_index >= header.shnum) return error.InvalidRecord;
            if (!view.sectionInHost(header.symtab_index)) return error.InvalidRecord;
            const strtab = view.section(header.strtab_index);
            if (strtab.offset > header.host_size or header.host_size - strtab.offset != strtab.size) return error.InvalidRecord;
        }

        // Every name lies in the string table, which ends with a NUL.
        for (view.symbols()) |symbol| {
            if (symbol.name >= header.strings_size) return error.InvalidRecord;
        }
        const name_offsets: [*]const u32 = @ptrCast(@alignCast(bytes.ptr + header.provides_offset));
        for (name_offsets[0..header.provide_count]) |offset| {
            if (offset >= header.strings_size) return error.InvalidRecord;
        }
    }

    /// Whether section `index`'s contents lie in the host's bytes.
    fn sectionInHost(self: View, index: u32) bool {
        const header = self.section(index);
        return header.type == SHT_NOBITS or fits(self.header.host_size, header.offset, header.size);
    }

    /// The offset in the host's bytes of its AArch64 feature word when it
    /// claims Branch Target Identification (design.md "Branch Target
    /// Identification").
    pub fn btiFeatureOffset(self: View) ?u64 {
        return if (self.header.bti_feature_offset == 0) null else self.header.bti_feature_offset;
    }

    /// The four bytes of code at the address of one of the host's functions.
    pub fn instructionAt(self: View, vaddr: u64) *const [4]u8 {
        for (0..self.header.shnum) |index| {
            const record = self.section(@intCast(index));
            if (record.type == SHT_NOBITS or vaddr < record.addr or vaddr - record.addr >= record.size) continue;
            if (record.flags & SHF_ALLOC == 0) continue;
            return self.host()[@intCast(record.offset + (vaddr - record.addr))..][0..4];
        }
        @import("base").invariant("fast dev link invariant violated: no section of the host holds its function at 0x{x}", .{vaddr});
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
    /// The host's call frame records, up to its section's terminator;
    /// empty when the host has none.
    pub fn ehRecords(self: View) []const u8 {
        if (self.header.eh_frame_index == 0) return &.{};
        const records = self.section(self.header.eh_frame_index);
        return self.host()[@intCast(records.offset)..][0..@intCast(self.header.eh_records_size)];
    }
    /// The PC-relative pointers of `ehRecords`, which a link moves with
    /// them.
    pub fn ehMoves(self: View) []const eh_frame.MovedField {
        const start: [*]const eh_frame.MovedField = @ptrCast(@alignCast(self.bytes.ptr + self.header.eh_moves_offset));
        return start[0..self.header.eh_move_count];
    }
    /// The FDEs of `ehRecords` by code address.
    pub fn ehIndex(self: View) []const eh_frame_link.HostFde {
        const start: [*]const eh_frame_link.HostFde = @ptrCast(@alignCast(self.bytes.ptr + self.header.eh_index_offset));
        return start[0..self.header.eh_fde_count];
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
    if (!fits(bytes.len, offset, size)) return null;
    return bytes[@intCast(offset)..][0..@intCast(size)];
}

/// Whether `size` bytes at `offset` lie within `len` bytes, for any values:
/// the check cannot overflow.
fn fits(len: u64, offset: u64, size: u64) bool {
    return offset <= len and len - offset >= size;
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
const PT_PHDR = 6;
const PT_GNU_EH_FRAME = 0x6474e550;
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

test "Debug builds reject a host record whose ranges overrun it" {
    if (!@import("base").checks_cache_contents) return error.SkipZigTest;
    // A record of a fixed executable with four program headers, one
    // (null) section and an empty string table.
    const host_size = 64 + 4 * phdr_size;
    const sht_offset = std.mem.alignForward(usize, host_offset + host_size, 8);
    const strings_offset = sht_offset + 64;
    const total = std.mem.alignForward(usize, strings_offset + 1, 16);
    const record = try std.testing.allocator.alignedAlloc(u8, .@"16", total);
    defer std.testing.allocator.free(record);
    @memset(record, 0);
    std.mem.writeInt(u16, record[host_offset + 16 ..][0..2], ET_EXEC, .little);
    std.mem.writeInt(u16, record[host_offset + 18 ..][0..2], EM_X86_64, .little);
    var header = std.mem.zeroes(Header);
    header.magic = magic;
    header.version = format_version;
    header.host_offset = host_offset;
    header.host_size = host_size;
    header.phdr_offset = 64;
    header.phnum = 4;
    header.shnum = 1;
    header.sht_offset = sht_offset;
    header.strings_offset = @intCast(strings_offset);
    header.strings_size = 1;
    header.kind = @backingInt(Kind.executable);
    header.total_size = total;
    @memcpy(record[0..@sizeOf(Header)], std.mem.asBytes(&header));
    _ = try View.init(record);

    // A program header table whose end wraps around.
    var wrapped = header;
    wrapped.phdr_offset = std.math.maxInt(u64) - 8;
    @memcpy(record[0..@sizeOf(Header)], std.mem.asBytes(&wrapped));
    try std.testing.expectError(error.InvalidRecord, View.init(record));

    // A build id whose end wraps around.
    wrapped = header;
    wrapped.build_id_offset = std.math.maxInt(u64);
    wrapped.build_id_size = 2;
    @memcpy(record[0..@sizeOf(Header)], std.mem.asBytes(&wrapped));
    try std.testing.expectError(error.InvalidRecord, View.init(record));

    // A section index past the section header table.
    wrapped = header;
    wrapped.shstrndx = 1;
    @memcpy(record[0..@sizeOf(Header)], std.mem.asBytes(&wrapped));
    try std.testing.expectError(error.InvalidRecord, View.init(record));
}

test "the host link object defines each provide at its window" {
    const allocator = std.testing.allocator;
    const object = try linkObject(allocator, false, &.{ "roc_answer", "roc_main" });
    defer allocator.free(object);
    try std.testing.expectEqual(@as(u16, EM_X86_64), readU16(object, 18));
    try std.testing.expectEqual(@as(u16, 5), readU16(object, 60));
    const shoff = readU64(object, 40);
    const symtab: usize = @intCast(shoff + 2 * 64);
    const entries = object[@intCast(readU64(object, symtab + 24))..][0..@intCast(readU64(object, symtab + 32))];
    try std.testing.expectEqual(@as(usize, 3 * 24), entries.len);
    try std.testing.expectEqual(provideAddress(1), readU64(entries, 2 * 24 + 8));
    try std.testing.expectEqual(@as(u16, SHN_ABS), readU16(entries, 24 + 6));
    const aarch64 = try linkObject(allocator, true, &.{ "roc_answer", "roc_main" });
    defer allocator.free(aarch64);
    try std.testing.expectEqual(@as(u16, EM_AARCH64), readU16(aarch64, 18));
    // The AArch64 object is the x86_64 one plus a property note claiming
    // Branch Target Identification, its section header last.
    try std.testing.expectEqual(@as(u16, 6), readU16(aarch64, 60));
    const symtab_size = readU64(object, symtab + 32);
    const arm_symtab: usize = @intCast(readU64(aarch64, 40) + 2 * 64);
    try std.testing.expectEqualSlices(u8, entries, aarch64[@intCast(readU64(aarch64, arm_symtab + 24))..][0..@intCast(symtab_size)]);
    const note_header: usize = @intCast(readU64(aarch64, 40) + 5 * 64);
    try std.testing.expectEqual(@as(u32, gnu_property.SHT_NOTE), readU32(aarch64, note_header + 4));
    const note = aarch64[@intCast(readU64(aarch64, note_header + 24))..][0..@intCast(readU64(aarch64, note_header + 32))];
    try std.testing.expect(try gnu_property.claimsBti(note));
}

test "a position-independent host object defines section windows and anchors a relocation" {
    const UnitImage = @import("backend").dev.UnitImage;
    const allocator = std.testing.allocator;
    for ([_]bool{ false, true }) |arm64| {
        const object = try linkPositionIndependentObject(allocator, arm64, &.{
            .{ .name = "roc_config", .kind = .data, .size = 24 },
            .{ .name = "roc_main", .kind = .procedure, .size = 0 },
        });
        defer allocator.free(object);
        try std.testing.expectEqual(@as(u16, if (arm64) EM_AARCH64 else EM_X86_64), readU16(object, 18));
        // The object is an ELF relocatable the image converter reads: the
        // windows are its exports, the anchor its one absolute word.
        const image = try UnitImage.build(allocator, &.{object}, .{ .keep_debug = false, .atoms = .whole });
        defer allocator.free(image);
        const view = try UnitImage.View.init(image);
        const main_window = view.findExport("roc_main").?;
        try std.testing.expectEqual(@backingInt(UnitImage.SymbolType.func), main_window.type);
        try std.testing.expectEqual(@as(u32, procedure_window), main_window.size);
        const config_window = view.findExport("roc_config").?;
        try std.testing.expectEqual(@backingInt(UnitImage.Region.data), config_window.region);
        try std.testing.expectEqual(@as(u32, 32), config_window.size);
        try std.testing.expectEqual(@as(usize, 0), view.imports().len);
        const sites = view.localSites();
        try std.testing.expectEqual(@as(usize, 1), sites.len);
        try std.testing.expectEqual(@backingInt(UnitImage.SiteKind.abs64), sites[0].kind);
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
