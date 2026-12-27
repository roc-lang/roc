//! The pre-linked host of a fast dev link of a macOS executable, arm64 or
//! x86_64.
//!
//! A platform's host is linked once, with the embedded LLD flags of a macOS
//! link plus `-no_fixup_chains` and a header pad for the app's load
//! commands, from the platform's link inputs plus one generated object, and
//! filed in the cache as a host record: the linked executable's bytes up to
//! its code signature, followed by a side table describing what the patch
//! link needs of them (`PatchLink.zig`).
//!
//! The generated object (`linkObject`) defines every `provides` symbol as a
//! window the host's references resolve to at prelink time: a procedure's
//! window is 16 bytes in `__TEXT,__roc_prov`, which each build fills with a
//! long jump to the entry wrapper; a data symbol's window is the value's
//! layout size in `__DATA,__roc_prov`, which each build fills with the
//! value's bytes and rebase entries for the pointers in it. Which provides
//! are procedures, and how large the values are, is part of the host's key.
//! The object also holds a trampoline, `B _name`, for every symbol the app
//! region may import (`keep`): a host-defined symbol is reached directly at
//! its address, and a symbol from a dylib through its trampoline, which
//! LLD binds through a stub; the trampolines are also what keeps the
//! symbols' archive members in the link. A kept symbol nothing defines is
//! left to dynamic lookup (`-U`), so the host links, and the side table
//! lists it as absent: an app importing it gets the missing-host-symbols
//! error.
//!
//! The record puts the host first, so an output file on the same APFS
//! volume as the cache can begin as a clone of it.
const std = @import("std");
const host_prelink = @import("../host_prelink.zig");
const UnwindInfo = @import("UnwindInfo.zig");
const eh_frame = @import("backend").dev.object.eh_frame;
const eh_frame_link = @import("../eh_frame_link.zig");
const Allocator = std.mem.Allocator;
const macho = std.macho;

pub const ProvideKind = host_prelink.ProvideKind;
pub const Provide = host_prelink.Provide;
/// A procedure window: ADRP, ADD, BR and a trap.
pub const procedure_window = host_prelink.procedure_window;
const window_align = host_prelink.window_align;
/// The bytes of a trampoline: one `B` on arm64, a `jmp rel32` and three
/// traps on x86_64.
pub fn trampolineSize(arm64: bool) u64 {
    return if (arm64) 4 else 8;
}
/// The segment page of a macOS executable: 16 KiB on arm64, 4 KiB on
/// x86_64.
pub fn pageSize(arm64: bool) u64 {
    return if (arm64) 0x4000 else 0x1000;
}
/// The segment commands a patch link adds: the text segment with one
/// section, the data segment with two, the debug segment with three.
pub const app_segment_commands: u32 = (72 + 80) + (72 + 2 * 80) + (72 + 3 * 80);
/// The load commands a patch link adds: the app's segments, and the code
/// signature's, which the host leaves to the patch link, as only the output
/// is signed and the link of the host would hash every page for nothing.
pub const app_load_commands: u32 = app_segment_commands + @sizeOf(macho.linkedit_data_command);
/// Room reserved in the host's load commands for them.
pub const headerpad: u32 = 0x1000;

const prov_section = "__roc_prov";
const tramp_section = "__roc_tramp";
/// The room in `__TEXT` for the unwind tables a patch link rebuilds
/// (`PatchLink.zig`): zero-fill, so it takes addresses and no bytes of the
/// host's file. Only the host's own unwind tables follow it, which the
/// rebuilt ones replace.
pub const unwind_section = "__roc_unwind";
/// The room's size, which holds the tables of every program an executable
/// can describe, so a host serves them all. An `__unwind_info` entry names a
/// function's FDE by a 24-bit offset in `__eh_frame`
/// (`UnwindInfo.max_fde_offset`), so all the records but the last end within
/// that, and there are no more functions than FDEs of the smallest size fit
/// in it, each with an entry in `__unwind_info`. The host's own part of
/// `__unwind_info` fits in the addresses of the host's own table, after the
/// room.
///
/// The linker orders the sections of `__TEXT` by the input that has each
/// first, with the unwind tables last. So the room is the only section of an
/// object of its own (`unwindRoomObject`), which is no argument of the link:
/// the generated object, the last argument, names it as a framework to link,
/// and the linker loads what objects name only after every argument and
/// after compiling the bitcode among them.
pub const unwind_room_size: u64 = room: {
    const records: u64 = @as(u64, UnwindInfo.max_fde_offset) + 1;
    const functions = std.math.divCeil(u64, records, eh_frame.min_fde_size) catch unreachable; // an FDE is never empty
    break :room std.mem.alignForward(u64, records + UnwindInfo.appSize(functions), 1 << unwind_room_align);
};
const unwind_room_align = 3;
/// The code section that anchors the host's `__unwind_info` (`linkObject`).
const unwind_anchor_section = "__roc_unw_anchor";
const unwind_anchor_size = 4;
const compact_unwind_entry_size = 32;
/// The section of Objective-C method names (`linkObject`).
const method_names_section = "__objc_methname";

/// The generated object of a host link, for arm64 or x86_64. `provides` and
/// `keep` must be sorted and distinct. It is the last argument of the link,
/// and links the unwind room (`unwind_room_size`).
pub fn linkObject(allocator: Allocator, arm64: bool, provides: []const Provide, keep: []const []const u8) Allocator.Error![]u8 {
    const trampoline_size = trampolineSize(arm64);
    var procedures: u32 = 0;
    var data_size: u64 = 0;
    for (provides) |provide| switch (provide.kind) {
        .procedure => procedures += 1,
        .data => data_size += provide.windowSize(),
    };
    const text_prov_size: u64 = procedures * procedure_window;
    const tramp_size: u64 = keep.len * trampoline_size;
    const SectionSpec = struct { segname: []const u8, sectname: []const u8, size: u64, flags: u32, @"align": u32 };
    var specs: [6]SectionSpec = undefined;
    var section_count: usize = 0;
    // Section ordinals the symbols refer to, 1-based; 0 when absent.
    var text_prov_ordinal: u8 = 0;
    var tramp_ordinal: u8 = 0;
    var data_prov_ordinal: u8 = 0;
    const code_flags: u32 = macho.S_ATTR_PURE_INSTRUCTIONS | macho.S_ATTR_SOME_INSTRUCTIONS | macho.S_ATTR_NO_DEAD_STRIP;
    if (text_prov_size != 0) {
        specs[section_count] = .{ .segname = "__TEXT", .sectname = prov_section, .size = text_prov_size, .flags = code_flags, .@"align" = 4 };
        section_count += 1;
        text_prov_ordinal = @intCast(section_count);
    }
    if (tramp_size != 0) {
        specs[section_count] = .{ .segname = "__TEXT", .sectname = tramp_section, .size = tramp_size, .flags = code_flags, .@"align" = if (arm64) 2 else 3 };
        section_count += 1;
        tramp_ordinal = @intCast(section_count);
    }
    if (data_size != 0) {
        specs[section_count] = .{ .segname = "__DATA", .sectname = prov_section, .size = data_size, .flags = macho.S_ATTR_NO_DEAD_STRIP, .@"align" = 4 };
        section_count += 1;
        data_prov_ordinal = @intCast(section_count);
    }
    // A trap with a compact unwind entry that says it has no frame to
    // unwind: the linker writes `__unwind_info` only for an executable with
    // such an entry, and a patch link rebuilds the host's table, so the
    // host has one whatever its own objects carry.
    specs[section_count] = .{ .segname = "__TEXT", .sectname = unwind_anchor_section, .size = unwind_anchor_size, .flags = code_flags, .@"align" = 2 };
    section_count += 1;
    const anchor_ordinal: u8 = @intCast(section_count);
    specs[section_count] = .{ .segname = "__LD", .sectname = "__compact_unwind", .size = compact_unwind_entry_size, .flags = macho.S_ATTR_DEBUG, .@"align" = 3 };
    section_count += 1;
    const compact_unwind_ordinal: u8 = @intCast(section_count);
    // The linker makes method names of its own for a host that calls
    // Objective-C methods through `objc_msgSend$` stubs, and orders their
    // section after every input's unless an input has it too.
    specs[section_count] = .{ .segname = "__TEXT", .sectname = method_names_section, .size = 0, .flags = macho.S_CSTRING_LITERALS, .@"align" = 0 };
    section_count += 1;
    const sections = specs[0..section_count];

    const header_size: usize = 32;
    const segment_size: usize = 72 + sections.len * 80;
    const symtab_size: usize = 24;
    const dysymtab_size: usize = 80;
    const build_version_size: usize = 24;
    const commands_size = segment_size + symtab_size + dysymtab_size + build_version_size + unwind_room_option.len;
    const contents_offset = header_size + commands_size;
    // Sections contiguous in one address space, each 16-aligned.
    var addrs: [6]u64 = undefined;
    var total: u64 = 0;
    for (sections, 0..) |section, index| {
        total = std.mem.alignForward(u64, total, window_align);
        addrs[index] = total;
        total += section.size;
    }
    const contents_size: usize = @intCast(total);
    const reloc_offset = contents_offset + contents_size;
    // The trampolines' relocations, then the compact unwind entry's.
    const compact_unwind_reloc_offset = reloc_offset + keep.len * 8;
    const reloc_size = keep.len * 8 + 8;
    const symtab_offset = std.mem.alignForward(usize, reloc_offset + reloc_size, 8);
    // The anchor's local symbol, the provides, the kept names.
    const symbol_count = 1 + provides.len + keep.len;
    const strtab_offset = symtab_offset + symbol_count * 16;

    var out: std.ArrayList(u8) = .empty;
    errdefer out.deinit(allocator);
    try out.appendNTimes(allocator, 0, strtab_offset);
    const bytes = out.items;
    std.mem.writeInt(u32, bytes[0..4], macho.MH_MAGIC_64, .little);
    std.mem.writeInt(u32, bytes[4..8], if (arm64) macho.CPU_TYPE_ARM64 else macho.CPU_TYPE_X86_64, .little);
    std.mem.writeInt(u32, bytes[8..12], if (arm64) 0 else cpu_subtype_x86_64_all, .little);
    std.mem.writeInt(u32, bytes[12..16], macho.MH_OBJECT, .little);
    std.mem.writeInt(u32, bytes[16..20], 5, .little);
    std.mem.writeInt(u32, bytes[20..24], @intCast(commands_size), .little);

    var at: usize = header_size;
    std.mem.writeInt(u32, bytes[at..][0..4], @backingInt(macho.LC.SEGMENT_64), .little);
    std.mem.writeInt(u32, bytes[at + 4 ..][0..4], @intCast(segment_size), .little);
    std.mem.writeInt(u64, bytes[at + 24 ..][0..8], 0, .little);
    std.mem.writeInt(u64, bytes[at + 32 ..][0..8], total, .little);
    std.mem.writeInt(u64, bytes[at + 40 ..][0..8], contents_offset, .little);
    std.mem.writeInt(u64, bytes[at + 48 ..][0..8], contents_size, .little);
    std.mem.writeInt(u32, bytes[at + 56 ..][0..4], 7, .little);
    std.mem.writeInt(u32, bytes[at + 60 ..][0..4], 7, .little);
    std.mem.writeInt(u32, bytes[at + 64 ..][0..4], @intCast(sections.len), .little);
    at += 72;
    for (sections, 0..) |section, index| {
        const entry = bytes[at..][0..80];
        @memset(entry, 0);
        @memcpy(entry[0..section.sectname.len], section.sectname);
        @memcpy(entry[16..][0..section.segname.len], section.segname);
        std.mem.writeInt(u64, entry[32..40], addrs[index], .little);
        std.mem.writeInt(u64, entry[40..48], section.size, .little);
        std.mem.writeInt(u32, entry[48..52], @intCast(contents_offset + addrs[index]), .little);
        std.mem.writeInt(u32, entry[52..56], section.@"align", .little);
        if (index + 1 == tramp_ordinal) {
            std.mem.writeInt(u32, entry[56..60], @intCast(reloc_offset), .little);
            std.mem.writeInt(u32, entry[60..64], @intCast(keep.len), .little);
        } else if (index + 1 == compact_unwind_ordinal) {
            std.mem.writeInt(u32, entry[56..60], @intCast(compact_unwind_reloc_offset), .little);
            std.mem.writeInt(u32, entry[60..64], 1, .little);
        }
        std.mem.writeInt(u32, entry[64..68], section.flags, .little);
        at += 80;
    }
    std.mem.writeInt(u32, bytes[at..][0..4], @backingInt(macho.LC.SYMTAB), .little);
    std.mem.writeInt(u32, bytes[at + 4 ..][0..4], symtab_size, .little);
    std.mem.writeInt(u32, bytes[at + 8 ..][0..4], @intCast(symtab_offset), .little);
    std.mem.writeInt(u32, bytes[at + 12 ..][0..4], @intCast(symbol_count), .little);
    std.mem.writeInt(u32, bytes[at + 16 ..][0..4], @intCast(strtab_offset), .little);
    // strsize is written once the string table is built.
    const strsize_at = at + 20;
    at += symtab_size;
    std.mem.writeInt(u32, bytes[at..][0..4], @backingInt(macho.LC.DYSYMTAB), .little);
    std.mem.writeInt(u32, bytes[at + 4 ..][0..4], dysymtab_size, .little);
    // ilocalsym 0, nlocalsym 1; iextdefsym 1, nextdefsym; iundefsym, nundefsym.
    std.mem.writeInt(u32, bytes[at + 12 ..][0..4], 1, .little);
    std.mem.writeInt(u32, bytes[at + 16 ..][0..4], 1, .little);
    std.mem.writeInt(u32, bytes[at + 20 ..][0..4], @intCast(provides.len), .little);
    std.mem.writeInt(u32, bytes[at + 24 ..][0..4], @intCast(1 + provides.len), .little);
    std.mem.writeInt(u32, bytes[at + 28 ..][0..4], @intCast(keep.len), .little);
    at += dysymtab_size;
    std.mem.writeInt(u32, bytes[at..][0..4], @backingInt(macho.LC.BUILD_VERSION), .little);
    std.mem.writeInt(u32, bytes[at + 4 ..][0..4], build_version_size, .little);
    std.mem.writeInt(u32, bytes[at + 8 ..][0..4], macho_platform_macos, .little);
    std.mem.writeInt(u32, bytes[at + 12 ..][0..4], macos_11, .little);
    std.mem.writeInt(u32, bytes[at + 16 ..][0..4], macos_11, .little);
    at += build_version_size;
    @memcpy(bytes[at..][0..unwind_room_option.len], &unwind_room_option);
    at += unwind_room_option.len;
    std.debug.assert(at == contents_offset);

    // Windows trap until a build fills them; trampolines branch, each
    // through a branch relocation to its kept symbol.
    if (text_prov_ordinal != 0) {
        const start: usize = @intCast(contents_offset + addrs[text_prov_ordinal - 1]);
        if (arm64) {
            var word: usize = 0;
            while (word < text_prov_size) : (word += 4) std.mem.writeInt(u32, bytes[start + word ..][0..4], brk_instruction, .little);
        } else {
            @memset(bytes[start..][0..@intCast(text_prov_size)], int3_instruction);
        }
    }
    if (tramp_ordinal != 0) {
        const start: usize = @intCast(contents_offset + addrs[tramp_ordinal - 1]);
        for (0..keep.len) |index| {
            const trampoline = bytes[start + index * @as(usize, @intCast(trampoline_size)) ..][0..@intCast(trampoline_size)];
            const field_offset: u32 = if (arm64) 0 else 1;
            if (arm64) {
                std.mem.writeInt(u32, trampoline[0..4], b_instruction, .little);
            } else {
                trampoline[0] = jmp_rel32_opcode;
                @memset(trampoline[1..5], 0);
                @memset(trampoline[5..8], int3_instruction);
            }
            const reloc = bytes[reloc_offset + index * 8 ..][0..8];
            std.mem.writeInt(u32, reloc[0..4], @intCast(index * trampoline_size + field_offset), .little);
            const symbolnum: u32 = @intCast(1 + provides.len + index);
            // Pc-relative, 4 bytes, external; `ARM64_RELOC_BRANCH26` and
            // `X86_64_RELOC_BRANCH` share the type number.
            const info: u32 = symbolnum | (1 << 24) | (2 << 25) | (1 << 27) | (@as(u32, reloc_branch) << 28);
            std.mem.writeInt(u32, reloc[4..8], info, .little);
        }
    }

    // The anchor traps, and its compact unwind entry gives its address
    // through an unsigned 8-byte relocation to its symbol, its length, and
    // encoding 0.
    {
        const start: usize = @intCast(contents_offset + addrs[anchor_ordinal - 1]);
        if (arm64) {
            std.mem.writeInt(u32, bytes[start..][0..4], brk_instruction, .little);
        } else {
            @memset(bytes[start..][0..unwind_anchor_size], int3_instruction);
        }
        const entry: usize = @intCast(contents_offset + addrs[compact_unwind_ordinal - 1]);
        std.mem.writeInt(u32, bytes[entry + 8 ..][0..4], unwind_anchor_size, .little);
        const reloc = bytes[compact_unwind_reloc_offset..][0..8];
        std.mem.writeInt(u32, reloc[0..4], 0, .little);
        // Symbol 0, not PC-relative, 8 bytes, external; `ARM64_RELOC_UNSIGNED`
        // and `X86_64_RELOC_UNSIGNED` are type 0.
        std.mem.writeInt(u32, reloc[4..8], (3 << 25) | (1 << 27), .little);
    }

    // Symbols: the anchor as a local, the provides as defined externals,
    // then the kept names as undefined ones; names with the Mach-O
    // underscore.
    var strtab: std.ArrayList(u8) = .empty;
    defer strtab.deinit(allocator);
    try strtab.appendSlice(allocator, " \x00");
    {
        const entry = bytes[symtab_offset..][0..16];
        std.mem.writeInt(u32, entry[0..4], @intCast(strtab.items.len), .little);
        try strtab.appendSlice(allocator, "_roc__unwind_anchor\x00");
        entry[4] = macho.N_SECT;
        entry[5] = anchor_ordinal;
        std.mem.writeInt(u64, entry[8..16], addrs[anchor_ordinal - 1], .little);
    }
    var procedure_index: u64 = 0;
    var data_offset: u64 = 0;
    for (provides, 0..) |provide, index| {
        const entry = bytes[symtab_offset + (1 + index) * 16 ..][0..16];
        std.mem.writeInt(u32, entry[0..4], @intCast(strtab.items.len), .little);
        try strtab.append(allocator, '_');
        try strtab.appendSlice(allocator, provide.name);
        try strtab.append(allocator, 0);
        entry[4] = macho.N_SECT | macho.N_EXT;
        switch (provide.kind) {
            .procedure => {
                entry[5] = text_prov_ordinal;
                std.mem.writeInt(u64, entry[8..16], addrs[text_prov_ordinal - 1] + procedure_index * procedure_window, .little);
                procedure_index += 1;
            },
            .data => {
                entry[5] = data_prov_ordinal;
                std.mem.writeInt(u64, entry[8..16], addrs[data_prov_ordinal - 1] + data_offset, .little);
                data_offset += provide.windowSize();
            },
        }
    }
    for (keep, 0..) |name, index| {
        const entry = bytes[symtab_offset + (1 + provides.len + index) * 16 ..][0..16];
        std.mem.writeInt(u32, entry[0..4], @intCast(strtab.items.len), .little);
        try strtab.append(allocator, '_');
        try strtab.appendSlice(allocator, name);
        try strtab.append(allocator, 0);
        entry[4] = macho.N_UNDF | macho.N_EXT;
    }
    std.mem.writeInt(u32, bytes[strsize_at..][0..4], @intCast(strtab.items.len), .little);
    try out.appendSlice(allocator, strtab.items);
    return try out.toOwnedSlice(allocator);
}

/// The framework the generated object links for the unwind room, which holds
/// `unwindRoomObject` in the directory the link searches frameworks in.
pub const unwind_room_framework = "roc_unwind_room";

/// The load command that names `unwind_room_framework` as one to link.
const unwind_room_option = option: {
    const strings = "-framework\x00" ++ unwind_room_framework ++ "\x00";
    // The command, its size and the count of strings, then the strings.
    const size = std.mem.alignForward(usize, 3 * @sizeOf(u32) + strings.len, 8);
    var bytes: [size]u8 = @splat(0);
    std.mem.writeInt(u32, bytes[0..4], @backingInt(macho.LC.LINKER_OPTION), .little);
    std.mem.writeInt(u32, bytes[4..8], size, .little);
    std.mem.writeInt(u32, bytes[8..12], 2, .little);
    @memcpy(bytes[12..][0..strings.len], strings);
    break :option bytes;
};

/// The object of the host's link that holds the unwind room and nothing
/// else.
pub fn unwindRoomObject(arm64: bool) [unwind_room_object_size]u8 {
    var bytes: [unwind_room_object_size]u8 = @splat(0);
    const header: macho.mach_header_64 = .{
        .cputype = if (arm64) macho.CPU_TYPE_ARM64 else macho.CPU_TYPE_X86_64,
        .cpusubtype = if (arm64) 0 else cpu_subtype_x86_64_all,
        .filetype = macho.MH_OBJECT,
        .ncmds = 1,
        .sizeofcmds = @sizeOf(macho.segment_command_64) + @sizeOf(macho.section_64),
    };
    const segment: macho.segment_command_64 = .{
        .cmdsize = header.sizeofcmds,
        .segname = @splat(0),
        .vmsize = unwind_room_size,
        .maxprot = .{ .READ = true },
        .initprot = .{ .READ = true },
        .nsects = 1,
    };
    const section: macho.section_64 = .{
        .sectname = sectionName(unwind_section),
        .segname = sectionName("__TEXT"),
        .size = unwind_room_size,
        .@"align" = unwind_room_align,
        .flags = macho.S_ZEROFILL | macho.S_ATTR_NO_DEAD_STRIP,
    };
    var at: usize = 0;
    inline for (.{ header, segment, section }) |part| {
        @memcpy(bytes[at..][0..@sizeOf(@TypeOf(part))], std.mem.asBytes(&part));
        at += @sizeOf(@TypeOf(part));
    }
    std.debug.assert(at == bytes.len);
    return bytes;
}

const unwind_room_object_size = @sizeOf(macho.mach_header_64) + @sizeOf(macho.segment_command_64) + @sizeOf(macho.section_64);

fn sectionName(name: []const u8) [16]u8 {
    var bytes: [16]u8 = @splat(0);
    @memcpy(bytes[0..name.len], name);
    return bytes;
}

const brk_instruction: u32 = 0xd420_0000;
const b_instruction: u32 = 0x1400_0000;
const int3_instruction: u8 = 0xcc;
const jmp_rel32_opcode: u8 = 0xe9;
const reloc_branch: u32 = 2;
const cpu_subtype_x86_64_all: u32 = 3;
const macho_platform_macos: u32 = 1;
const macos_11: u32 = 0x000b_0000;

/// The record format; bumped whenever `finish`'s output changes.
pub const format_version: u32 = 6;
const magic = "RHSM".*;

/// One symbol the app region may import, as the host provides it.
pub const HostSymbol = extern struct {
    name: u32,
    /// The library ordinal of a symbol the host imports from a dylib
    /// (`n_desc` of its undefined entry); 0 for one the host defines.
    ordinal: u16,
    /// `symbol_weak_import` when the host imports it weakly.
    flags: u16,
    /// The symbol's address for a definition, else its trampoline's.
    vaddr: u64,
};

/// `HostSymbol.flags` bit: the host imports the symbol weakly.
pub const symbol_weak_import: u16 = 1;

/// One `provides` symbol's window in the host.
pub const ProvideRecord = extern struct {
    name: u32,
    kind: u8,
    reserved: [3]u8 = .{ 0, 0, 0 },
    vaddr: u64,
    /// The window's offset in the host's bytes.
    offset: u64,
    /// The window's bytes.
    size: u64,
};

/// The record's trailer: the last bytes of the record.
const Trailer = extern struct {
    magic: [4]u8,
    version: u32,
    /// The host's bytes: the whole file, which carries no code signature.
    host_size: u64,
    /// Where `__LINKEDIT` starts in the host, which is where its mapped
    /// segments end.
    linkedit_offset: u64,
    linkedit_vmaddr: u64,
    /// The end of the last mapped segment before `__LINKEDIT`.
    host_end_vaddr: u64,
    /// `__TEXT`, the executable segment of the code signature.
    text_offset: u64,
    text_size: u64,
    /// Every segment in the host, `__PAGEZERO` and `__LINKEDIT` included.
    segment_count: u32,
    symbol_count: u32,
    provide_count: u32,
    /// The host's page hashes (SHA-256 per `page_size` of the mapped
    /// segments), after the symbols, provides and strings.
    page_hash_count: u32,
    symbols_offset: u64,
    provides_offset: u64,
    strings_offset: u64,
    strings_size: u64,
    page_hashes_offset: u64,
    /// The host's `__eh_frame` records, moved to the unwind room's start.
    eh_records_offset: u64,
    eh_records_size: u64,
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
    /// The host does not fit the record.
    HostTooLarge,
};

/// The index of the app's data segment in a patched executable: the app's
/// text takes `__LINKEDIT`'s index, and the data follows it.
pub fn appDataSegment(exe: Executable) usize {
    return exe.linkedit + 1;
}

/// The highest segment index dyld's rebase and bind opcodes can name, in
/// their four-bit immediate.
const max_opcode_segment = 15;

/// Make the host executable LLD linked from `linkObject(provides, keep)` and
/// the platform's inputs into a host record.
pub fn finish(allocator: Allocator, exe: []const u8, provides: []const Provide, keep: []const []const u8) FinishError![]align(16) u8 {
    var parsed: Executable.Parsed = undefined;
    const image = parsed.parse(exe) catch return error.UnexpectedHostLayout;
    if (image.code_signature != null) return error.UnexpectedHostLayout;
    if (image.first_content < image.commands_end + app_load_commands) return error.UnexpectedHostLayout;
    if (image.chained_fixups or image.dyld_info == null or image.symtab == null or image.dysymtab == null) return error.UnexpectedHostLayout;
    if (appDataSegment(image) > max_opcode_segment) return error.UnexpectedHostLayout;
    const host_size: u64 = exe.len;
    const page_size = pageSize(image.arm64);
    const trampoline_size = trampolineSize(image.arm64);
    const linkedit = image.segments[image.linkedit];
    if (linkedit.fileoff % page_size != 0 or linkedit.fileoff > host_size) return error.UnexpectedHostLayout;
    // Every __LINKEDIT piece lies within the file.
    if (image.linkeditEnd() > host_size) return error.UnexpectedHostLayout;
    const text = image.segments[image.text];

    // The windows and the trampolines, where LLD placed the sections.
    var text_prov: ?Executable.Section = null;
    var data_prov: ?Executable.Section = null;
    var tramp: ?Executable.Section = null;
    for (image.sections) |section| {
        if (std.mem.eql(u8, section.sectname, prov_section)) {
            if (std.mem.eql(u8, section.segname, "__TEXT")) text_prov = section;
            if (std.mem.eql(u8, section.segname, "__DATA")) data_prov = section;
        } else if (std.mem.eql(u8, section.sectname, tramp_section) and std.mem.eql(u8, section.segname, "__TEXT")) {
            tramp = section;
        }
    }
    var strings: std.ArrayList(u8) = .empty;
    defer strings.deinit(allocator);
    try strings.append(allocator, 0);
    const provide_records = try allocator.alloc(ProvideRecord, provides.len);
    defer allocator.free(provide_records);
    var procedure_at: u64 = 0;
    var data_at: u64 = 0;
    for (provides, provide_records) |provide, *record| {
        const section = switch (provide.kind) {
            .procedure => text_prov orelse return error.UnexpectedHostLayout,
            .data => data_prov orelse return error.UnexpectedHostLayout,
        };
        const within = switch (provide.kind) {
            .procedure => procedure_at,
            .data => data_at,
        };
        const size = provide.windowSize();
        if (within + size > section.size or section.offset == 0) return error.UnexpectedHostLayout;
        record.* = .{
            .name = @intCast(strings.items.len),
            .kind = @backingInt(provide.kind),
            .vaddr = section.addr + within,
            .offset = section.offset + within,
            .size = size,
        };
        try strings.appendSlice(allocator, provide.name);
        try strings.append(allocator, 0);
        switch (provide.kind) {
            .procedure => procedure_at += size,
            .data => data_at += size,
        }
    }
    if (keep.len != 0) {
        const section = tramp orelse return error.UnexpectedHostLayout;
        if (section.size != keep.len * trampoline_size) return error.UnexpectedHostLayout;
    }
    // The unwind tables a patch link rebuilds in the unwind room: the
    // host's `__eh_frame` records move to the room's start, which they must
    // reach. Every link of the host moves them to the same place, so the
    // record holds them moved.
    const tables = image.unwindTables() orelse return error.UnexpectedHostLayout;
    if (tables.room.size != unwind_room_size or !image.textEndsInUnwindTables(tables)) return error.UnexpectedHostLayout;
    _ = UnwindInfo.parse(exe[tables.unwind_info.offset..][0..@intCast(tables.unwind_info.size)]) catch return error.UnexpectedHostLayout;
    const moved_records: []u8 = if (tables.eh_frame) |section| moved: {
        const bytes = exe[section.offset..][0..@intCast(section.size)];
        const moved = try allocator.dupe(u8, bytes[0 .. eh_frame_link.recordsEnd(bytes) orelse return error.UnexpectedHostLayout]);
        errdefer allocator.free(moved);
        eh_frame.relocateSection(moved, section.addr, tables.room.addr) catch return error.UnexpectedHostLayout;
        break :moved moved;
    } else &.{};
    defer allocator.free(moved_records);

    // Each kept symbol: the host's definition, or its trampoline when a
    // dylib defines it; one left to dynamic lookup is absent.
    const symtab = image.symtab.?;
    const symbol_names = exe[symtab.stroff..][0..symtab.strsize];
    var symbols: std.ArrayList(HostSymbol) = .empty;
    defer symbols.deinit(allocator);
    const found = try allocator.alloc(?HostSymbol, keep.len);
    defer allocator.free(found);
    @memset(found, null);
    for (0..symtab.nsyms) |index| {
        const entry = exe[symtab.symoff + index * 16 ..][0..16];
        const n_strx = std.mem.readInt(u32, entry[0..4], .little);
        const n_type = entry[4];
        const n_desc = std.mem.readInt(u16, entry[6..8], .little);
        const n_value = std.mem.readInt(u64, entry[8..16], .little);
        if (n_type & macho.N_STAB != 0) continue;
        if (n_strx >= symbol_names.len) return error.UnexpectedHostLayout;
        const full_name = std.mem.sliceTo(symbol_names[n_strx..], 0);
        if (full_name.len == 0 or full_name[0] != '_') continue;
        const keep_index = findSorted(keep, full_name[1..]) orelse continue;
        const n_kind = n_type & macho.N_TYPE;
        if (n_kind == macho.N_SECT) {
            found[keep_index] = .{ .name = 0, .ordinal = 0, .flags = 0, .vaddr = n_value };
        } else if (n_kind == macho.N_UNDF) {
            const ordinal: u16 = (n_desc >> 8) & 0xff;
            // Self, dynamic lookup and executable ordinals name no dylib.
            if (ordinal == 0 or ordinal >= 0xfe) continue;
            const section = tramp orelse return error.UnexpectedHostLayout;
            found[keep_index] = .{
                .name = 0,
                .ordinal = ordinal,
                .flags = if (n_desc & macho.N_WEAK_REF != 0) symbol_weak_import else 0,
                .vaddr = section.addr + keep_index * trampoline_size,
            };
        }
    }
    for (keep, found) |name, entry_or_null| {
        var entry = entry_or_null orelse continue;
        entry.name = @intCast(strings.items.len);
        try strings.appendSlice(allocator, name);
        try strings.append(allocator, 0);
        try symbols.append(allocator, entry);
    }

    // The mapped segments' page hashes, for the signature.
    const page_count: usize = @intCast(linkedit.fileoff / page_size);
    var host_end: u64 = 0;
    for (image.segments, 0..) |segment, index| {
        if (index == image.linkedit) continue;
        host_end = @max(host_end, segment.vmaddr + segment.vmsize);
    }
    if (host_end > linkedit.vmaddr) return error.UnexpectedHostLayout;

    var end: u64 = std.mem.alignForward(u64, host_size, 16);
    const symbols_offset = end;
    end += symbols.items.len * @sizeOf(HostSymbol);
    const provides_offset = end;
    end += provide_records.len * @sizeOf(ProvideRecord);
    const strings_offset = end;
    end += strings.items.len;
    end = std.mem.alignForward(u64, end, 16);
    const eh_records_offset = end;
    end += moved_records.len;
    end = std.mem.alignForward(u64, end, 16);
    const page_hashes_offset = end;
    end += page_count * 32;
    end = std.mem.alignForward(u64, end, 16);
    const trailer_offset = end;
    end += @sizeOf(Trailer);
    const total = std.mem.alignForward(u64, end, 16);
    if (std.math.cast(u32, total) == null) return error.HostTooLarge;

    const out = try allocator.alignedAlloc(u8, .@"16", @intCast(total));
    @memset(out, 0);
    @memcpy(out[0..@intCast(host_size)], exe[0..@intCast(host_size)]);
    @memcpy(out[@intCast(symbols_offset)..][0 .. symbols.items.len * @sizeOf(HostSymbol)], std.mem.sliceAsBytes(symbols.items));
    @memcpy(out[@intCast(provides_offset)..][0 .. provide_records.len * @sizeOf(ProvideRecord)], std.mem.sliceAsBytes(provide_records));
    @memcpy(out[@intCast(strings_offset)..][0..strings.items.len], strings.items);
    @memcpy(out[@intCast(eh_records_offset)..][0..moved_records.len], moved_records);
    for (0..page_count) |page| {
        @import("base").Sha256.hash(exe[@intCast(page * page_size)..][0..@intCast(page_size)], out[@intCast(page_hashes_offset + page * 32)..][0..32], .{});
    }
    var host_digest: [32]u8 = undefined;
    std.crypto.hash.Blake3.hash(exe[0..@intCast(host_size)], &host_digest, .{});
    const trailer: Trailer = .{
        .magic = magic,
        .version = format_version,
        .host_size = host_size,
        .linkedit_offset = linkedit.fileoff,
        .linkedit_vmaddr = linkedit.vmaddr,
        .host_end_vaddr = host_end,
        .text_offset = text.fileoff,
        .text_size = text.filesize,
        .segment_count = @intCast(image.segments.len),
        .symbol_count = @intCast(symbols.items.len),
        .provide_count = @intCast(provide_records.len),
        .page_hash_count = @intCast(page_count),
        .symbols_offset = symbols_offset,
        .provides_offset = provides_offset,
        .strings_offset = strings_offset,
        .strings_size = strings.items.len,
        .page_hashes_offset = page_hashes_offset,
        .eh_records_offset = eh_records_offset,
        .eh_records_size = moved_records.len,
        .total_size = total,
        .host_digest = host_digest,
    };
    @memcpy(out[@intCast(trailer_offset)..][0..@sizeOf(Trailer)], std.mem.asBytes(&trailer));
    return out;
}

/// Why bytes are not a host record this compiler wrote, which only Debug
/// builds check.
pub const ReadError = error{InvalidRecord};

/// Read access to a host record, borrowing its bytes.
pub const View = struct {
    bytes: []align(16) const u8,
    trailer: Trailer,

    /// Whether `bytes` is as long as the record's trailer says it was
    /// written: the one check a release build makes of a cached record
    /// (design.md "Cache storage").
    pub fn lengthMatches(bytes: []align(16) const u8) bool {
        if (bytes.len < @sizeOf(Trailer) or bytes.len % 16 != 0) return false;
        const trailer_offset = std.mem.alignBackward(usize, bytes.len - @sizeOf(Trailer), 16);
        return std.mem.bytesToValue(Trailer, bytes[trailer_offset..][0..@sizeOf(Trailer)]).total_size == bytes.len;
    }

    /// View `bytes`, which only this compiler writes. Debug builds check
    /// that they are a record it wrote (design.md "Cache storage").
    pub fn init(bytes: []align(16) const u8) ReadError!View {
        if (@import("base").checks_cache_contents) try check(bytes);
        const trailer_offset = std.mem.alignBackward(usize, bytes.len - @sizeOf(Trailer), 16);
        return .{ .bytes = bytes, .trailer = std.mem.bytesToValue(Trailer, bytes[trailer_offset..][0..@sizeOf(Trailer)]) };
    }

    fn check(bytes: []align(16) const u8) ReadError!void {
        if (bytes.len < @sizeOf(Trailer) or bytes.len % 16 != 0) return error.InvalidRecord;
        const cputype = std.mem.readInt(u32, bytes[4..8], .little);
        if (cputype != macho.CPU_TYPE_ARM64 and cputype != macho.CPU_TYPE_X86_64) return error.InvalidRecord;
        const page_size = pageSize(cputype == macho.CPU_TYPE_ARM64);
        const trailer_offset = std.mem.alignBackward(usize, bytes.len - @sizeOf(Trailer), 16);
        const trailer = std.mem.bytesToValue(Trailer, bytes[trailer_offset..][0..@sizeOf(Trailer)]);
        if (!std.mem.eql(u8, &trailer.magic, &magic) or trailer.version != format_version) return error.InvalidRecord;
        if (trailer.total_size != bytes.len) return error.InvalidRecord;
        if (trailer.host_size > trailer_offset or trailer.linkedit_offset > trailer.host_size) return error.InvalidRecord;
        if (trailer.linkedit_offset % page_size != 0 or trailer.page_hash_count != trailer.linkedit_offset / page_size) return error.InvalidRecord;
        if (trailer.symbols_offset % 8 != 0 or trailer.provides_offset % 8 != 0 or trailer.page_hashes_offset % 16 != 0) return error.InvalidRecord;
        if (!fits(trailer_offset, trailer.symbols_offset, @as(u64, trailer.symbol_count) * @sizeOf(HostSymbol))) return error.InvalidRecord;
        if (!fits(trailer_offset, trailer.provides_offset, @as(u64, trailer.provide_count) * @sizeOf(ProvideRecord))) return error.InvalidRecord;
        if (!fits(trailer_offset, trailer.strings_offset, trailer.strings_size) or trailer.strings_size == 0) return error.InvalidRecord;
        if (bytes[@intCast(trailer.strings_offset + trailer.strings_size - 1)] != 0) return error.InvalidRecord;
        if (!fits(trailer_offset, trailer.page_hashes_offset, @as(u64, trailer.page_hash_count) * 32)) return error.InvalidRecord;
        if (!fits(trailer.linkedit_offset, trailer.text_offset, trailer.text_size)) return error.InvalidRecord;
        if (!fits(trailer_offset, trailer.eh_records_offset, trailer.eh_records_size)) return error.InvalidRecord;
        const view: View = .{ .bytes = bytes, .trailer = trailer };
        // A patch link reads the host's load commands.
        var parsed: Executable.Parsed = undefined;
        _ = parsed.parse(view.host()) catch return error.InvalidRecord;
        // Every name lies in the string table, which ends with a NUL.
        for (view.symbols()) |symbol| {
            if (symbol.name >= trailer.strings_size) return error.InvalidRecord;
        }
        for (view.provides()) |provide| {
            if (provide.name >= trailer.strings_size) return error.InvalidRecord;
        }
    }

    /// The host executable's bytes.
    pub fn host(self: View) []const u8 {
        return self.bytes[0..@intCast(self.trailer.host_size)];
    }
    /// The host's mapped segments: its bytes before `__LINKEDIT`.
    pub fn segments(self: View) []const u8 {
        return self.bytes[0..@intCast(self.trailer.linkedit_offset)];
    }
    pub fn symbols(self: View) []const HostSymbol {
        const start: [*]const HostSymbol = @ptrCast(@alignCast(self.bytes.ptr + @as(usize, @intCast(self.trailer.symbols_offset))));
        return start[0..self.trailer.symbol_count];
    }
    pub fn provides(self: View) []const ProvideRecord {
        const start: [*]const ProvideRecord = @ptrCast(@alignCast(self.bytes.ptr + @as(usize, @intCast(self.trailer.provides_offset))));
        return start[0..self.trailer.provide_count];
    }
    pub fn name(self: View, offset: u32) []const u8 {
        return std.mem.sliceTo(self.bytes[@intCast(self.trailer.strings_offset + offset)..], 0);
    }
    /// Whether the host is an arm64 executable rather than an x86_64 one.
    pub fn arm64(self: View) bool {
        return std.mem.readInt(u32, self.bytes[4..8], .little) == macho.CPU_TYPE_ARM64;
    }
    /// The host's `__eh_frame` records, moved to the start of its unwind
    /// room, where every link puts them.
    pub fn ehRecords(self: View) []const u8 {
        return self.bytes[@intCast(self.trailer.eh_records_offset)..][0..@intCast(self.trailer.eh_records_size)];
    }
    /// The SHA-256 of each page (`pageSize`) of `segments()`.
    pub fn pageHashes(self: View) []const [32]u8 {
        const start: [*]const [32]u8 = @ptrCast(self.bytes.ptr + @as(usize, @intCast(self.trailer.page_hashes_offset)));
        return start[0..self.trailer.page_hash_count];
    }
    /// The kept symbol `wanted`, when the host provides it.
    pub fn findSymbol(self: View, wanted: []const u8) ?HostSymbol {
        const all = self.symbols();
        var low: usize = 0;
        var high: usize = all.len;
        while (low < high) {
            const mid = low + (high - low) / 2;
            switch (std.mem.order(u8, self.name(all[mid].name), wanted)) {
                .lt => low = mid + 1,
                .gt => high = mid,
                .eq => return all[mid],
            }
        }
        return null;
    }
};

/// The load commands of a Mach-O arm64 executable the patch link rewrites.
pub const Executable = struct {
    header: Header,
    /// An arm64 executable, else an x86_64 one.
    arm64: bool,
    segments: []const Segment,
    sections: []const Section,
    /// Indices into `segments`.
    text: usize,
    linkedit: usize,
    symtab: ?Symtab,
    dysymtab: ?Dysymtab,
    dyld_info: ?DyldInfo,
    function_starts: ?LinkeditData,
    data_in_code: ?LinkeditData,
    code_signature: ?LinkeditData,
    chained_fixups: bool,
    /// The end of the load commands.
    commands_end: u32,
    /// The lowest file offset of any section's contents: where the load
    /// commands may grow to.
    first_content: u32,

    pub const Header = struct { ncmds: u32, sizeofcmds: u32, flags: u32 };
    pub const Segment = struct {
        name: []const u8,
        /// The load command's offset in the file.
        command_offset: u32,
        vmaddr: u64,
        vmsize: u64,
        fileoff: u64,
        filesize: u64,
        maxprot: u32,
        initprot: u32,
        nsects: u32,
    };
    pub const Section = struct {
        sectname: []const u8,
        segname: []const u8,
        addr: u64,
        size: u64,
        offset: u32,
        /// The index of the section's segment.
        segment: usize,
        /// The section header's offset in the file.
        header_offset: u32,
    };
    /// The sections that hold an executable's unwind tables, and the room a
    /// patch link rebuilds them in.
    pub const UnwindTables = struct {
        unwind_info: Section,
        eh_frame: ?Section,
        room: Section,
    };
    pub const Symtab = struct { command_offset: u32, symoff: u32, nsyms: u32, stroff: u32, strsize: u32 };
    pub const Dysymtab = struct {
        command_offset: u32,
        ilocalsym: u32,
        nlocalsym: u32,
        iextdefsym: u32,
        nextdefsym: u32,
        iundefsym: u32,
        nundefsym: u32,
        indirectsymoff: u32,
        nindirectsyms: u32,
    };
    pub const DyldInfo = struct {
        command_offset: u32,
        rebase_off: u32,
        rebase_size: u32,
        bind_off: u32,
        bind_size: u32,
        weak_bind_off: u32,
        weak_bind_size: u32,
        lazy_bind_off: u32,
        lazy_bind_size: u32,
        export_off: u32,
        export_size: u32,
    };
    pub const LinkeditData = struct { command_offset: u32, dataoff: u32, datasize: u32 };

    pub const ParseError = error{InvalidExecutable};

    const max_segments = 16;
    const max_sections = 64;

    /// Storage for a parse's lists, which outlive the call only inside the
    /// returned `Executable` when the caller keeps it beside the struct.
    pub const Parsed = struct {
        segments: [max_segments]Segment,
        sections: [max_sections]Section,

        pub fn parse(self: *Parsed, bytes: []const u8) ParseError!Executable {
            if (bytes.len < 32 or std.mem.readInt(u32, bytes[0..4], .little) != macho.MH_MAGIC_64) return error.InvalidExecutable;
            const cputype = std.mem.readInt(u32, bytes[4..8], .little);
            const filetype = std.mem.readInt(u32, bytes[12..16], .little);
            if ((cputype != macho.CPU_TYPE_ARM64 and cputype != macho.CPU_TYPE_X86_64) or (filetype != macho.MH_EXECUTE and filetype != macho.MH_DYLIB)) return error.InvalidExecutable;
            const ncmds = std.mem.readInt(u32, bytes[16..20], .little);
            const sizeofcmds = std.mem.readInt(u32, bytes[20..24], .little);
            if (!fits(bytes.len, 32, sizeofcmds) or sizeofcmds > std.math.maxInt(u32) - 32) return error.InvalidExecutable;
            var exe: Executable = .{
                .header = .{ .ncmds = ncmds, .sizeofcmds = sizeofcmds, .flags = std.mem.readInt(u32, bytes[24..28], .little) },
                .arm64 = cputype == macho.CPU_TYPE_ARM64,
                .segments = &.{},
                .sections = &.{},
                .text = 0,
                .linkedit = 0,
                .symtab = null,
                .dysymtab = null,
                .dyld_info = null,
                .function_starts = null,
                .data_in_code = null,
                .code_signature = null,
                .chained_fixups = false,
                .commands_end = 32 + sizeofcmds,
                .first_content = std.math.maxInt(u32),
            };
            var segment_count: usize = 0;
            var section_count: usize = 0;
            var text: ?usize = null;
            var linkedit: ?usize = null;
            var at: u32 = 32;
            for (0..ncmds) |_| {
                if (!fits(exe.commands_end, at, 8)) return error.InvalidExecutable;
                const cmd = std.mem.readInt(u32, bytes[at..][0..4], .little);
                const cmdsize = std.mem.readInt(u32, bytes[at + 4 ..][0..4], .little);
                if (cmdsize < 8 or cmdsize % 8 != 0 or !fits(exe.commands_end, at, cmdsize)) return error.InvalidExecutable;
                if (cmd == @backingInt(macho.LC.SEGMENT_64)) {
                    if (cmdsize < 72 or segment_count == max_segments) return error.InvalidExecutable;
                    const nsects = std.mem.readInt(u32, bytes[at + 64 ..][0..4], .little);
                    if (cmdsize < 72 + @as(u64, nsects) * 80 or nsects > max_sections - section_count) return error.InvalidExecutable;
                    const name = std.mem.sliceTo(bytes[at + 8 ..][0..16], 0);
                    self.segments[segment_count] = .{
                        .name = name,
                        .command_offset = at,
                        .vmaddr = std.mem.readInt(u64, bytes[at + 24 ..][0..8], .little),
                        .vmsize = std.mem.readInt(u64, bytes[at + 32 ..][0..8], .little),
                        .fileoff = std.mem.readInt(u64, bytes[at + 40 ..][0..8], .little),
                        .filesize = std.mem.readInt(u64, bytes[at + 48 ..][0..8], .little),
                        .maxprot = std.mem.readInt(u32, bytes[at + 56 ..][0..4], .little),
                        .initprot = std.mem.readInt(u32, bytes[at + 60 ..][0..4], .little),
                        .nsects = nsects,
                    };
                    if (std.mem.eql(u8, name, "__TEXT")) text = segment_count;
                    if (std.mem.eql(u8, name, "__LINKEDIT")) linkedit = segment_count;
                    for (0..nsects) |index| {
                        const header = at + 72 + @as(u32, @intCast(index)) * 80;
                        const section: Section = .{
                            .sectname = std.mem.sliceTo(bytes[header..][0..16], 0),
                            .segname = std.mem.sliceTo(bytes[header + 16 ..][0..16], 0),
                            .addr = std.mem.readInt(u64, bytes[header + 32 ..][0..8], .little),
                            .size = std.mem.readInt(u64, bytes[header + 40 ..][0..8], .little),
                            .offset = std.mem.readInt(u32, bytes[header + 48 ..][0..4], .little),
                            .segment = segment_count,
                            .header_offset = header,
                        };
                        if (section.offset != 0 and section.size != 0) {
                            if (!fits(bytes.len, section.offset, section.size)) return error.InvalidExecutable;
                            exe.first_content = @min(exe.first_content, section.offset);
                        }
                        self.sections[section_count] = section;
                        section_count += 1;
                    }
                    segment_count += 1;
                } else if (cmd == @backingInt(macho.LC.SYMTAB)) {
                    if (cmdsize < 24) return error.InvalidExecutable;
                    exe.symtab = .{
                        .command_offset = at,
                        .symoff = std.mem.readInt(u32, bytes[at + 8 ..][0..4], .little),
                        .nsyms = std.mem.readInt(u32, bytes[at + 12 ..][0..4], .little),
                        .stroff = std.mem.readInt(u32, bytes[at + 16 ..][0..4], .little),
                        .strsize = std.mem.readInt(u32, bytes[at + 20 ..][0..4], .little),
                    };
                } else if (cmd == @backingInt(macho.LC.DYSYMTAB)) {
                    if (cmdsize < 80) return error.InvalidExecutable;
                    exe.dysymtab = .{
                        .command_offset = at,
                        .ilocalsym = std.mem.readInt(u32, bytes[at + 8 ..][0..4], .little),
                        .nlocalsym = std.mem.readInt(u32, bytes[at + 12 ..][0..4], .little),
                        .iextdefsym = std.mem.readInt(u32, bytes[at + 16 ..][0..4], .little),
                        .nextdefsym = std.mem.readInt(u32, bytes[at + 20 ..][0..4], .little),
                        .iundefsym = std.mem.readInt(u32, bytes[at + 24 ..][0..4], .little),
                        .nundefsym = std.mem.readInt(u32, bytes[at + 28 ..][0..4], .little),
                        .indirectsymoff = std.mem.readInt(u32, bytes[at + 56 ..][0..4], .little),
                        .nindirectsyms = std.mem.readInt(u32, bytes[at + 60 ..][0..4], .little),
                    };
                    // Tables of contents, module tables and external
                    // references belong to dylibs.
                    for ([_]u32{ 32, 36, 40, 44, 48, 52, 64, 68, 72, 76 }) |field| {
                        if (std.mem.readInt(u32, bytes[at + field ..][0..4], .little) != 0) return error.InvalidExecutable;
                    }
                } else if (cmd == @backingInt(macho.LC.DYLD_INFO) or cmd == @backingInt(macho.LC.DYLD_INFO_ONLY)) {
                    if (cmdsize < 48) return error.InvalidExecutable;
                    exe.dyld_info = .{
                        .command_offset = at,
                        .rebase_off = std.mem.readInt(u32, bytes[at + 8 ..][0..4], .little),
                        .rebase_size = std.mem.readInt(u32, bytes[at + 12 ..][0..4], .little),
                        .bind_off = std.mem.readInt(u32, bytes[at + 16 ..][0..4], .little),
                        .bind_size = std.mem.readInt(u32, bytes[at + 20 ..][0..4], .little),
                        .weak_bind_off = std.mem.readInt(u32, bytes[at + 24 ..][0..4], .little),
                        .weak_bind_size = std.mem.readInt(u32, bytes[at + 28 ..][0..4], .little),
                        .lazy_bind_off = std.mem.readInt(u32, bytes[at + 32 ..][0..4], .little),
                        .lazy_bind_size = std.mem.readInt(u32, bytes[at + 36 ..][0..4], .little),
                        .export_off = std.mem.readInt(u32, bytes[at + 40 ..][0..4], .little),
                        .export_size = std.mem.readInt(u32, bytes[at + 44 ..][0..4], .little),
                    };
                } else if (cmd == @backingInt(macho.LC.FUNCTION_STARTS) or cmd == @backingInt(macho.LC.DATA_IN_CODE) or cmd == @backingInt(macho.LC.CODE_SIGNATURE)) {
                    if (cmdsize < 16) return error.InvalidExecutable;
                    const data: LinkeditData = .{
                        .command_offset = at,
                        .dataoff = std.mem.readInt(u32, bytes[at + 8 ..][0..4], .little),
                        .datasize = std.mem.readInt(u32, bytes[at + 12 ..][0..4], .little),
                    };
                    if (cmd == @backingInt(macho.LC.FUNCTION_STARTS)) {
                        exe.function_starts = data;
                    } else if (cmd == @backingInt(macho.LC.DATA_IN_CODE)) {
                        exe.data_in_code = data;
                    } else {
                        exe.code_signature = data;
                    }
                } else if (cmd == @backingInt(macho.LC.DYLD_CHAINED_FIXUPS) or cmd == @backingInt(macho.LC.DYLD_EXPORTS_TRIE)) {
                    exe.chained_fixups = true;
                }
                at += cmdsize;
            }
            exe.segments = self.segments[0..segment_count];
            exe.sections = self.sections[0..section_count];
            exe.text = text orelse return error.InvalidExecutable;
            exe.linkedit = linkedit orelse return error.InvalidExecutable;
            // __LINKEDIT is last, in the file and in memory.
            const last = exe.segments[exe.linkedit];
            for (exe.segments, 0..) |segment, index| {
                if (index == exe.linkedit) continue;
                if (!fits(last.fileoff, segment.fileoff, segment.filesize) or !fits(last.vmaddr, segment.vmaddr, segment.vmsize)) return error.InvalidExecutable;
            }
            if (exe.first_content < exe.commands_end) return error.InvalidExecutable;
            // Every `__LINKEDIT` piece lies in the bytes; the code signature,
            // which a host record leaves out of them, is never read.
            if (exe.linkeditEnd() > bytes.len) return error.InvalidExecutable;
            return exe;
        }
    };

    /// The host's `__TEXT,__unwind_info`, its `__TEXT,__eh_frame` when it
    /// has one, each with its contents in the file, and the unwind room
    /// (`unwind_section`), which has none; null without the table or the
    /// room.
    pub fn unwindTables(self: Executable) ?UnwindTables {
        var unwind_info: ?Section = null;
        var eh_frame_section: ?Section = null;
        var room: ?Section = null;
        for (self.sections) |section| {
            if (section.segment != self.text) continue;
            if (section.offset == 0) {
                if (std.mem.eql(u8, section.sectname, unwind_section)) room = section;
                continue;
            }
            if (std.mem.eql(u8, section.sectname, "__unwind_info")) unwind_info = section;
            if (std.mem.eql(u8, section.sectname, "__eh_frame")) eh_frame_section = section;
        }
        return .{ .unwind_info = unwind_info orelse return null, .eh_frame = eh_frame_section, .room = room orelse return null };
    }

    /// The offset in the file of the unwind room's address: where a patch
    /// link writes the rebuilt tables.
    pub fn roomOffset(self: Executable, tables: UnwindTables) u64 {
        const text = self.segments[self.text];
        return text.fileoff + (tables.room.addr - text.vmaddr);
    }

    /// Whether a patch link can end `__TEXT` with the unwind tables it
    /// writes at the room's address: only the tables they replace follow the
    /// room, every other section of `__TEXT` lies before it, as far into the
    /// file as into the segment, and every later segment lies past `__TEXT`
    /// on pages of its own, so it can move in the file by whole pages.
    pub fn textEndsInUnwindTables(self: Executable, tables: UnwindTables) bool {
        const text = self.segments[self.text];
        for (self.sections) |section| {
            if (section.segment != self.text or section.header_offset == tables.room.header_offset) continue;
            if (section.header_offset == tables.unwind_info.header_offset) continue;
            if (tables.eh_frame) |eh_frame_section| if (section.header_offset == eh_frame_section.header_offset) continue;
            if (section.size == 0) {
                if (section.addr > tables.room.addr) return false;
                continue;
            }
            if (section.addr < text.vmaddr or !fits(tables.room.addr, section.addr, section.size)) return false;
            if (section.offset < text.fileoff or section.offset - text.fileoff != section.addr - text.vmaddr) return false;
        }
        const page_size = pageSize(self.arm64);
        if (self.linkedit != self.segments.len - 1) return false;
        if (!fits(text.vmaddr + text.vmsize, tables.room.addr, tables.room.size)) return false;
        for (self.segments, 0..) |segment, index| {
            if (index < self.text) {
                if (segment.filesize != 0) return false;
            } else if (index > self.text) {
                if (segment.vmaddr < text.vmaddr + text.vmsize) return false;
                if (segment.fileoff < text.fileoff + text.filesize or segment.fileoff % page_size != 0) return false;
            }
        }
        return (text.fileoff + text.filesize) % page_size == 0;
    }

    /// The end of the last `__LINKEDIT` piece other than the signature.
    pub fn linkeditEnd(self: Executable) u64 {
        var end: u64 = 0;
        if (self.symtab) |symtab| {
            end = @max(end, @as(u64, symtab.symoff) + @as(u64, symtab.nsyms) * 16);
            end = @max(end, @as(u64, symtab.stroff) + symtab.strsize);
        }
        if (self.dysymtab) |dysymtab| end = @max(end, @as(u64, dysymtab.indirectsymoff) + @as(u64, dysymtab.nindirectsyms) * 4);
        if (self.dyld_info) |info| {
            end = @max(end, @as(u64, info.rebase_off) + info.rebase_size);
            end = @max(end, @as(u64, info.bind_off) + info.bind_size);
            end = @max(end, @as(u64, info.weak_bind_off) + info.weak_bind_size);
            end = @max(end, @as(u64, info.lazy_bind_off) + info.lazy_bind_size);
            end = @max(end, @as(u64, info.export_off) + info.export_size);
        }
        if (self.function_starts) |data| end = @max(end, @as(u64, data.dataoff) + data.datasize);
        if (self.data_in_code) |data| end = @max(end, @as(u64, data.dataoff) + data.datasize);
        return end;
    }
};

/// Whether `size` bytes at `offset` lie within `len` bytes, for any values:
/// the check cannot overflow.
fn fits(len: u64, offset: u64, size: u64) bool {
    return offset <= len and len - offset >= size;
}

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

test "the host link object defines windows and trampolines" {
    const UnitImage = @import("backend").dev.UnitImage;
    const allocator = std.testing.allocator;
    const object = try linkObject(allocator, true, &.{
        .{ .name = "roc_config", .kind = .data, .size = 24 },
        .{ .name = "roc_main_for_host", .kind = .procedure, .size = 0 },
    }, &.{ "memcpy", "roc_alloc" });
    defer allocator.free(object);
    // The object is a Mach-O relocatable the image converter reads: the
    // windows are its exports, the trampolines' targets its imports.
    const image = try UnitImage.build(allocator, &.{object}, .{ .keep_debug = false, .atoms = .whole });
    defer allocator.free(image);
    const view = try UnitImage.View.init(image);
    try std.testing.expectEqual(@as(usize, 2), view.exports().len);
    const main_window = view.findExport("roc_main_for_host").?;
    try std.testing.expectEqual(@backingInt(UnitImage.SymbolType.func), main_window.type);
    try std.testing.expectEqual(@as(u32, procedure_window), main_window.size);
    const config_window = view.findExport("roc_config").?;
    try std.testing.expectEqual(@backingInt(UnitImage.Region.data), config_window.region);
    try std.testing.expectEqual(@as(u32, 32), config_window.size);
    try std.testing.expectEqual(@as(usize, 2), view.imports().len);
    try std.testing.expectEqualStrings("memcpy", view.name(view.imports()[0].name));
    try std.testing.expectEqualStrings("roc_alloc", view.name(view.imports()[1].name));
    try std.testing.expectEqual(@backingInt(UnitImage.SiteKind.branch26), view.importSites(view.imports()[1])[0].kind);
    try std.testing.expectEqual(@as(u32, 20), view.importSites(view.imports()[1])[0].offset);
    try std.testing.expectEqual(brk_instruction, std.mem.readInt(u32, view.block()[0..4], .little));
    try std.testing.expectEqual(b_instruction, std.mem.readInt(u32, view.block()[16..20], .little));

    // On x86_64 the windows trap with int3, the trampolines jump.
    const x86_object = try linkObject(allocator, false, &.{
        .{ .name = "roc_main_for_host", .kind = .procedure, .size = 0 },
    }, &.{ "memcpy", "roc_alloc" });
    defer allocator.free(x86_object);
    const x86_image = try UnitImage.build(allocator, &.{x86_object}, .{ .keep_debug = false, .atoms = .whole });
    defer allocator.free(x86_image);
    const x86_view = try UnitImage.View.init(x86_image);
    try std.testing.expectEqual(int3_instruction, x86_view.block()[0]);
    try std.testing.expectEqual(jmp_rel32_opcode, x86_view.block()[16]);
    try std.testing.expectEqual(int3_instruction, x86_view.block()[21]);
    try std.testing.expectEqual(jmp_rel32_opcode, x86_view.block()[24]);
    const alloc_site = x86_view.importSites(x86_view.imports()[1])[0];
    try std.testing.expectEqual(@backingInt(UnitImage.SiteKind.pc32), alloc_site.kind);
    try std.testing.expectEqual(@as(u32, 25), alloc_site.offset);
    try std.testing.expectEqual(@as(i64, -4), alloc_site.addend);
}

test "the unwind room holds the tables of the largest program an executable describes" {
    // The records up to the last FDE an entry can name, and an entry for
    // each FDE of the smallest size among them.
    const records: u64 = 1 << 24;
    const functions = records / 24 + 1;
    try std.testing.expect(unwind_room_size >= records + UnwindInfo.appSize(functions));
    try std.testing.expect(unwind_room_size < 2 * records);
    try std.testing.expectEqual(@as(u64, 0), unwind_room_size % 8);
}

test "an executable whose load commands or link-edit data overrun it does not parse" {
    var bytes: [0x1100]u8 align(8) = @splat(0);
    const Command = struct {
        fn segment(out: []u8, name: []const u8, vmaddr: u64, fileoff: u64, size: u64) void {
            std.mem.writeInt(u32, out[0..4], @backingInt(macho.LC.SEGMENT_64), .little);
            std.mem.writeInt(u32, out[4..8], 72, .little);
            @memcpy(out[8..][0..name.len], name);
            std.mem.writeInt(u64, out[24..32], vmaddr, .little);
            std.mem.writeInt(u64, out[32..40], size, .little);
            std.mem.writeInt(u64, out[40..48], fileoff, .little);
            std.mem.writeInt(u64, out[48..56], size, .little);
        }
    };
    std.mem.writeInt(u32, bytes[0..4], macho.MH_MAGIC_64, .little);
    std.mem.writeInt(u32, bytes[4..8], macho.CPU_TYPE_X86_64, .little);
    std.mem.writeInt(u32, bytes[12..16], macho.MH_EXECUTE, .little);
    std.mem.writeInt(u32, bytes[16..20], 3, .little);
    std.mem.writeInt(u32, bytes[20..24], 72 + 72 + 24, .little);
    Command.segment(bytes[32..], "__TEXT", 0, 0, 0x1000);
    Command.segment(bytes[104..], "__LINKEDIT", 0x1000, 0x1000, 0x100);
    const symtab = bytes[176..][0..24];
    std.mem.writeInt(u32, symtab[0..4], @backingInt(macho.LC.SYMTAB), .little);
    std.mem.writeInt(u32, symtab[4..8], 24, .little);
    std.mem.writeInt(u32, symtab[16..20], 0x1000, .little);
    std.mem.writeInt(u32, symtab[20..24], 0x100, .little);
    var parsed: Executable.Parsed = undefined;
    _ = try parsed.parse(&bytes);

    // Strings past the end of the file.
    std.mem.writeInt(u32, symtab[20..24], 0x101, .little);
    try std.testing.expectError(error.InvalidExecutable, parsed.parse(&bytes));
    std.mem.writeInt(u32, symtab[20..24], 0x100, .little);

    // A command size that wraps the next command's offset around.
    std.mem.writeInt(u32, bytes[32 + 4 ..][0..4], std.math.maxInt(u32) - 15, .little);
    try std.testing.expectError(error.InvalidExecutable, parsed.parse(&bytes));
}

test "Debug builds reject bytes that are not a host record" {
    if (!@import("base").checks_cache_contents) return error.SkipZigTest;
    const allocator = std.testing.allocator;
    try std.testing.expectError(error.InvalidRecord, View.init(&[_]u8{}));
    const bytes = try allocator.alignedAlloc(u8, .@"16", 256);
    defer allocator.free(bytes);
    @memset(bytes, 0);
    try std.testing.expectError(error.InvalidRecord, View.init(bytes));
}

/// A Mach-O executable of `segment_count` empty segments, `__TEXT` first and
/// `__LINKEDIT` last, with the load commands a host needs and no content.
fn testSegmentsExecutable(allocator: Allocator, segment_count: u32) Allocator.Error![]u8 {
    const commands_size: u32 = segment_count * 72 + 24 + 80 + 48;
    const linkedit_offset: u32 = (segment_count - 1) * 0x1000;
    const bytes = try allocator.alloc(u8, linkedit_offset + 0x110);
    @memset(bytes, 0);
    std.mem.writeInt(u32, bytes[0..4], macho.MH_MAGIC_64, .little);
    std.mem.writeInt(u32, bytes[4..8], macho.CPU_TYPE_ARM64, .little);
    std.mem.writeInt(u32, bytes[12..16], macho.MH_EXECUTE, .little);
    std.mem.writeInt(u32, bytes[16..20], segment_count + 3, .little);
    std.mem.writeInt(u32, bytes[20..24], commands_size, .little);
    var at: u32 = 32;
    for (0..segment_count) |index| {
        const command = bytes[at..][0..72];
        std.mem.writeInt(u32, command[0..4], @backingInt(macho.LC.SEGMENT_64), .little);
        std.mem.writeInt(u32, command[4..8], 72, .little);
        const name = if (index == 0) "__TEXT" else if (index == segment_count - 1) "__LINKEDIT" else "__OTHER";
        @memcpy(command[8..][0..name.len], name);
        const start: u64 = @as(u64, index) * 0x1000;
        std.mem.writeInt(u64, command[24..32], start, .little);
        std.mem.writeInt(u64, command[32..40], 0x1000, .little);
        std.mem.writeInt(u64, command[40..48], start, .little);
        std.mem.writeInt(u64, command[48..56], if (index == segment_count - 1) 0x110 else 0x1000, .little);
        at += 72;
    }
    std.mem.writeInt(u32, bytes[at..][0..4], @backingInt(macho.LC.SYMTAB), .little);
    std.mem.writeInt(u32, bytes[at + 4 ..][0..4], 24, .little);
    at += 24;
    std.mem.writeInt(u32, bytes[at..][0..4], @backingInt(macho.LC.DYSYMTAB), .little);
    std.mem.writeInt(u32, bytes[at + 4 ..][0..4], 80, .little);
    at += 80;
    std.mem.writeInt(u32, bytes[at..][0..4], @backingInt(macho.LC.DYLD_INFO_ONLY), .little);
    std.mem.writeInt(u32, bytes[at + 4 ..][0..4], 48, .little);
    return bytes;
}

test "a host whose app data segment dyld's opcodes cannot name is not admitted" {
    const allocator = std.testing.allocator;
    // With fifteen segments the app's data segment is 15, the last index a
    // rebase or bind opcode holds.
    const fifteen = try testSegmentsExecutable(allocator, 15);
    defer allocator.free(fifteen);
    var parsed: Executable.Parsed = undefined;
    try std.testing.expectEqual(@as(usize, max_opcode_segment), appDataSegment(try parsed.parse(fifteen)));
    // With sixteen it would be 16, which the opcode's four bits would turn
    // into a different opcode.
    const sixteen = try testSegmentsExecutable(allocator, 16);
    defer allocator.free(sixteen);
    try std.testing.expectEqual(@as(usize, max_opcode_segment + 1), appDataSegment(try parsed.parse(sixteen)));
    try std.testing.expectError(error.UnexpectedHostLayout, finish(allocator, sixteen, &.{}, &.{}));
}
