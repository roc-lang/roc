//! Mach-O object file writer for the dev backend.
//!
//! This module writes Mach-O object files for macOS and iOS from
//! generated machine code and relocations.
//!
//! Reference: https://github.com/apple-oss-distributions/xnu/blob/main/EXTERNAL_HEADERS/mach-o/loader.h

const std = @import("std");
const invariant = @import("base").invariant;
const Allocator = std.mem.Allocator;
const FunctionRelocationKind = @import("../Relocation.zig").FunctionRelocationKind;
const DataRelocationKind = @import("../Relocation.zig").DataRelocationKind;
const roc_target = @import("roc_target");
const object = @import("mod.zig");
const DebugReloc = object.DebugReloc;
const UnitImage = @import("../UnitImage.zig");

/// Mach-O constants
const MachO = struct {
    // Magic numbers
    const MH_MAGIC_64 = 0xfeedfacf;

    // File types
    const MH_OBJECT = 0x1;

    // CPU types
    const CPU_TYPE_X86_64 = 0x01000007;
    const CPU_TYPE_ARM64 = 0x0100000c;

    // CPU subtypes
    const CPU_SUBTYPE_X86_64_ALL = 0x3;
    const CPU_SUBTYPE_ARM64_ALL = 0x0;

    // Load command types
    const LC_SEGMENT_64 = 0x19;
    const LC_SYMTAB = 0x2;
    const LC_DYSYMTAB = 0xb;
    const LC_BUILD_VERSION = 0x32;

    // Platform constants for LC_BUILD_VERSION
    const PLATFORM_MACOS = 1;

    // Section types
    const S_ATTR_PURE_INSTRUCTIONS = 0x80000000;
    const S_ATTR_DEBUG = 0x02000000;
    const S_ATTR_SOME_INSTRUCTIONS = 0x00000400;
    const S_ZEROFILL = 0x1;
    const S_COALESCED = 0xb;
    const S_ATTR_NO_TOC = 0x40000000;
    const S_ATTR_STRIP_STATIC_SYMS = 0x20000000;
    const S_ATTR_LIVE_SUPPORT = 0x08000000;

    // Symbol types
    const N_EXT = 0x01;
    const N_UNDF = 0x0;
    const N_SECT = 0xe;

    // Relocation types (x86_64)
    const X86_64_RELOC_UNSIGNED = 0;
    const X86_64_RELOC_SIGNED = 1;
    const X86_64_RELOC_BRANCH = 2;

    // Relocation types (arm64)
    const ARM64_RELOC_UNSIGNED = 0;
    const ARM64_RELOC_BRANCH26 = 2;
    const ARM64_RELOC_PAGE21 = 3;
    const ARM64_RELOC_PAGEOFF12 = 4;
};

/// Mach-O 64-bit header (32 bytes)
const MachHeader64 = extern struct {
    magic: u32,
    cputype: i32,
    cpusubtype: i32,
    filetype: u32,
    ncmds: u32,
    sizeofcmds: u32,
    flags: u32 = 0,
    reserved: u32 = 0,
};

/// 64-bit segment command (72 bytes)
const SegmentCommand64 = extern struct {
    cmd: u32,
    cmdsize: u32,
    /// Empty, as is typical for the one segment of an object file.
    segname: [16]u8 = @splat(0),
    vmaddr: u64 = 0,
    vmsize: u64,
    fileoff: u64,
    filesize: u64,
    maxprot: i32,
    initprot: i32,
    nsects: u32,
    flags: u32 = 0,
};

/// 64-bit section (80 bytes)
const Section64 = extern struct {
    sectname: [16]u8,
    segname: [16]u8,
    addr: u64,
    size: u64,
    offset: u32,
    @"align": u32 = 0,
    reloff: u32 = 0,
    nreloc: u32 = 0,
    flags: u32 = 0,
    reserved1: u32 = 0,
    reserved2: u32 = 0,
    reserved3: u32 = 0,
};

/// A section or segment name, zero-padded to the 16 bytes its field holds.
fn name16(comptime name: []const u8) [16]u8 {
    var bytes: [16]u8 = @splat(0);
    @memcpy(bytes[0..name.len], name);
    return bytes;
}

/// Symbol table command
const SymtabCommand = extern struct {
    cmd: u32,
    cmdsize: u32,
    symoff: u32,
    nsyms: u32,
    stroff: u32,
    strsize: u32,
};

/// Dynamic symbol table command
const DysymtabCommand = extern struct {
    cmd: u32,
    cmdsize: u32,
    ilocalsym: u32 = 0,
    nlocalsym: u32,
    iextdefsym: u32,
    nextdefsym: u32,
    iundefsym: u32,
    nundefsym: u32,
    tocoff: u32 = 0,
    ntoc: u32 = 0,
    modtaboff: u32 = 0,
    nmodtab: u32 = 0,
    extrefsymoff: u32 = 0,
    nextrefsyms: u32 = 0,
    indirectsymoff: u32 = 0,
    nindirectsyms: u32 = 0,
    extreloff: u32 = 0,
    nextrel: u32 = 0,
    locreloff: u32 = 0,
    nlocrel: u32 = 0,
};

/// Build version command (24 bytes)
const BuildVersionCommand = extern struct {
    cmd: u32,
    cmdsize: u32,
    platform: u32,
    minos: u32, // X.Y.Z encoded as xxxx.yy.zz
    sdk: u32,
    ntools: u32,
};

/// 64-bit nlist (symbol table entry)
const Nlist64 = extern struct {
    n_strx: u32,
    n_type: u8,
    n_sect: u8,
    n_desc: i16 = 0,
    n_value: u64,
};

/// Relocation entry (8 bytes)
const RelocationInfo = extern struct {
    r_address: i32,
    r_info: u32, // r_symbolnum:24, r_pcrel:1, r_length:2, r_extern:1, r_type:4

    fn init(address: u32, symbolnum: u24, pcrel: bool, length: u2, is_extern: bool, reloc_type: u4) RelocationInfo {
        const info: u32 = @as(u32, symbolnum) |
            (@as(u32, @intFromBool(pcrel)) << 24) |
            (@as(u32, length) << 25) |
            (@as(u32, @intFromBool(is_extern)) << 27) |
            (@as(u32, reloc_type) << 28);
        return .{
            .r_address = @bitCast(address),
            .r_info = info,
        };
    }
};

/// Target architecture
pub const Architecture = enum {
    x86_64,
    aarch64,

    fn cpuType(self: Architecture) i32 {
        return switch (self) {
            .x86_64 => MachO.CPU_TYPE_X86_64,
            .aarch64 => MachO.CPU_TYPE_ARM64,
        };
    }

    fn cpuSubtype(self: Architecture) i32 {
        return switch (self) {
            .x86_64 => MachO.CPU_SUBTYPE_X86_64_ALL,
            .aarch64 => MachO.CPU_SUBTYPE_ARM64_ALL,
        };
    }

    /// The relocation type of an absolute address field.
    fn unsignedRelocType(self: Architecture) u4 {
        return switch (self) {
            .x86_64 => MachO.X86_64_RELOC_UNSIGNED,
            .aarch64 => MachO.ARM64_RELOC_UNSIGNED,
        };
    }
};

/// Symbol definition
/// Ordinal of the `__bss` section: it follows the six sections every object
/// declares, so a zero-fill symbol's `n_sect` is stable.
pub const zero_fill_section_number: u8 = 7;

/// A symbol the object defines in one of its sections, or references
/// undefined (section 0).
pub const Symbol = struct {
    name: []const u8,
    section: u8, // 0 = undefined, 1 = __text, etc.
    offset: u64,
    is_external: bool,
};

/// Mach-O object file writer
pub const MachOWriter = struct {
    const Self = @This();

    allocator: Allocator,
    arch: Architecture,

    // Code section
    text: []const u8,

    // Read-only data section
    rodata: UnitImage.PiecedBytes,
    /// Size of `__bss`, which the file declares without storing bytes.
    zero_fill_size: u64,

    // Symbols and relocations
    symbols: std.ArrayList(Symbol),
    text_relocs: std.ArrayList(TextReloc),
    rodata_relocs: std.ArrayList(DataReloc),

    /// DWARF debug sections plus their explicit cross-section relocations.
    debug: object.DebugSections = .{},
    /// The text's call frame information. Its address fields need no
    /// relocation: each holds the distance to its code in the object's one
    /// address space, which linkers read as a reference to that code.
    eh_frame: object.EhFrame = .{},

    // String table
    strtab: std.ArrayList(u8),

    const TextReloc = struct {
        offset: u32,
        symbol_idx: u32,
        is_extern: bool,
        pcrel: bool,
        length: u2,
        reloc_type: u4,
    };

    const TextDataReloc = struct {
        pcrel: bool,
        length: u2,
        reloc_type: u4,
    };

    const DataReloc = struct {
        offset: u32,
        symbol_idx: u32,
        is_extern: bool,
        addend: i64,
    };

    pub fn init(allocator: Allocator, arch: Architecture) Allocator.Error!Self {
        var self = Self{
            .allocator = allocator,
            .arch = arch,
            .text = &.{},
            .rodata = .{},
            .zero_fill_size = 0,
            .symbols = .empty,
            .text_relocs = .empty,
            .rodata_relocs = .empty,
            .strtab = .empty,
        };

        // String table starts with space + null (Mach-O convention)
        try self.strtab.append(allocator, ' ');
        try self.strtab.append(allocator, 0);

        return self;
    }

    pub fn deinit(self: *Self) void {
        self.symbols.deinit(self.allocator);
        self.text_relocs.deinit(self.allocator);
        self.rodata_relocs.deinit(self.allocator);
        self.strtab.deinit(self.allocator);
    }

    /// Borrow code section contents until write completes
    pub fn setCode(self: *Self, code: []const u8) void {
        self.text = code;
    }

    /// Borrow read-only data section contents until write completes.
    pub fn setZeroFill(self: *Self, size: u64) void {
        self.zero_fill_size = size;
    }

    pub fn setRodata(self: *Self, rodata: UnitImage.PiecedBytes) void {
        self.rodata = rodata;
    }

    /// Add a symbol
    pub fn addSymbol(self: *Self, symbol: Symbol) Allocator.Error!u32 {
        const idx: u32 = @intCast(self.symbols.items.len);
        try self.symbols.append(self.allocator, symbol);
        return idx;
    }

    /// Add an external (undefined) symbol
    pub fn addExternalSymbol(self: *Self, name: []const u8) Allocator.Error!u32 {
        return self.addSymbol(.{
            .name = name,
            .section = 0, // NO_SECT
            .offset = 0,
            .is_external = true,
        });
    }

    /// Add a text relocation
    pub fn addTextRelocation(self: *Self, offset: u32, symbol_idx: u32, is_extern: bool, kind: FunctionRelocationKind) Allocator.Error!void {
        std.debug.assert(self.arch == switch (kind) {
            .x86_call_rel32 => Architecture.x86_64,
            .aarch64_call26 => Architecture.aarch64,
            .arm32_call => invariant("Mach-O invariant violated: arm32 call relocation, but arm32 code is written only as ELF", .{}),
        });
        try self.text_relocs.append(self.allocator, .{
            .offset = offset,
            .symbol_idx = symbol_idx,
            .is_extern = is_extern,
            .pcrel = true,
            .length = 2,
            .reloc_type = switch (kind) {
                .x86_call_rel32 => MachO.X86_64_RELOC_BRANCH,
                .aarch64_call26 => MachO.ARM64_RELOC_BRANCH26,
                .arm32_call => invariant("Mach-O invariant violated: arm32 call relocation, but arm32 code is written only as ELF", .{}),
            },
        });
    }

    /// Add a data-symbol relocation in the text section.
    pub fn addTextDataRelocation(self: *Self, offset: u32, symbol_idx: u32, is_extern: bool, kind: DataRelocationKind) Allocator.Error!void {
        const reloc: TextDataReloc = switch (kind) {
            .abs64 => .{
                .pcrel = false,
                .length = @as(u2, 3),
                .reloc_type = self.arch.unsignedRelocType(),
            },
            .rel32 => .{
                .pcrel = true,
                .length = @as(u2, 2),
                .reloc_type = switch (self.arch) {
                    .x86_64 => MachO.X86_64_RELOC_SIGNED,
                    .aarch64 => invariant("Mach-O invariant violated: rel32 data relocation in aarch64 code, which emits page21 and pageoff12", .{}),
                },
            },
            .page21 => .{
                .pcrel = true,
                .length = @as(u2, 2),
                .reloc_type = switch (self.arch) {
                    .x86_64 => invariant("Mach-O invariant violated: page21 data relocation in x86_64 code, which emits rel32", .{}),
                    .aarch64 => MachO.ARM64_RELOC_PAGE21,
                },
            },
            .pageoff12 => .{
                .pcrel = false,
                .length = @as(u2, 2),
                .reloc_type = switch (self.arch) {
                    .x86_64 => invariant("Mach-O invariant violated: pageoff12 data relocation in x86_64 code, which emits rel32", .{}),
                    .aarch64 => MachO.ARM64_RELOC_PAGEOFF12,
                },
            },
            // The field's own bytes hold the addend, as for every Mach-O
            // absolute field.
            .abs32_field => .{
                .pcrel = false,
                .length = @as(u2, 2),
                .reloc_type = switch (self.arch) {
                    .x86_64 => MachO.X86_64_RELOC_UNSIGNED,
                    .aarch64 => invariant("Mach-O invariant violated: abs32_field data relocation in aarch64 code, which only an x86_64 test unit emits", .{}),
                },
            },
            .abs64_field => .{
                .pcrel = false,
                .length = @as(u2, 3),
                .reloc_type = self.arch.unsignedRelocType(),
            },
            .arm32_movw_prel, .arm32_movt_prel => invariant("Mach-O invariant violated: arm32 data relocation, but arm32 code is written only as ELF", .{}),
        };
        try self.text_relocs.append(self.allocator, .{
            .offset = offset,
            .symbol_idx = symbol_idx,
            .is_extern = is_extern,
            .pcrel = reloc.pcrel,
            .length = reloc.length,
            .reloc_type = reloc.reloc_type,
        });
    }

    /// Add an absolute pointer relocation in the read-only data section.
    pub fn addRodataRelocation(self: *Self, offset: u32, symbol_idx: u32, is_extern: bool, addend: i64) Allocator.Error!void {
        if (offset + 8 > self.rodata.len) invariant("Mach-O invariant violated: rodata relocation at offset {d} exceeds rodata length {d}", .{ offset, self.rodata.len });
        try self.rodata_relocs.append(self.allocator, .{
            .offset = offset,
            .symbol_idx = symbol_idx,
            .is_extern = is_extern,
            .addend = addend,
        });
    }

    /// Add string to string table
    fn addString(self: *Self, str: []const u8) Allocator.Error!u32 {
        const offset: u32 = @intCast(self.strtab.items.len);
        try self.strtab.appendSlice(self.allocator, str);
        try self.strtab.append(self.allocator, 0);
        return offset;
    }

    const section_align_log2: u32 = 4;
    const section_alignment: u32 = 1 << section_align_log2;

    fn rodataAddr(text_len: usize) u64 {
        return std.mem.alignForward(u64, text_len, section_alignment);
    }

    /// `__eh_frame` follows the debug sections, 8-byte aligned.
    fn ehFrameAddr(text_len: usize, rodata_len: usize, debug_line_len: usize, debug_abbrev_len: usize, debug_info_len: usize) u64 {
        const debug_end = rodataAddr(text_len) + rodata_len + debug_line_len + debug_abbrev_len + debug_info_len;
        return std.mem.alignForward(u64, debug_end, eh_frame_alignment);
    }

    fn zeroFillAddr(text_len: usize, rodata_len: usize, debug_line_len: usize, debug_abbrev_len: usize, debug_info_len: usize, eh_frame_len: usize) u64 {
        const eh_frame_end = ehFrameAddr(text_len, rodata_len, debug_line_len, debug_abbrev_len, debug_info_len) + eh_frame_len;
        return std.mem.alignForward(u64, eh_frame_end, section_alignment);
    }

    const eh_frame_align_log2: u32 = 3;
    const eh_frame_alignment: u32 = 1 << eh_frame_align_log2;

    /// The `__eh_frame` contents `write` stores: each FDE's address field
    /// holds the distance from the field to its code.
    fn implicitEhFrame(self: *const Self, arena: Allocator, eh_frame_addr: u64) Allocator.Error![]u8 {
        std.debug.assert(self.eh_frame.sites.len == 0 or self.eh_frame.addresses == .pcrel_absptr); // a Mach-O object's FDEs hold 8-byte addresses for ld64.lld
        const bytes = try arena.dupe(u8, self.eh_frame.bytes);
        for (self.eh_frame.sites) |site| {
            const field_addr: i64 = @intCast(eh_frame_addr + site.field_offset);
            std.mem.writeInt(i64, bytes[site.field_offset..][0..8], @as(i64, site.text_offset) - field_addr, .little);
        }
        return bytes;
    }

    /// Write the Mach-O object file
    pub fn write(self: *Self, output: *std.ArrayList(u8)) Allocator.Error!void {
        // Calculate sizes
        const header_size: u32 = @sizeOf(MachHeader64);
        const section_count: u32 = 7;
        const segment_cmd_size: u32 = @sizeOf(SegmentCommand64) + section_count * @sizeOf(Section64);
        const symtab_cmd_size: u32 = @sizeOf(SymtabCommand);
        const dysymtab_cmd_size: u32 = @sizeOf(DysymtabCommand);
        const build_version_cmd_size: u32 = @sizeOf(BuildVersionCommand);
        const total_cmd_size: u32 = segment_cmd_size + symtab_cmd_size + dysymtab_cmd_size + build_version_cmd_size;

        // Calculate offsets, honoring every section's declared alignment so
        // both virtual addresses and file offsets stay aligned (Apple ld
        // rejects 64-bit pointer relocations in `__DATA,__const` when
        // `section.addr` is not aligned).
        const headers_end: u32 = header_size + total_cmd_size;
        const text_offset: u32 = std.mem.alignForward(u32, headers_end, section_alignment);
        const text_pad: u32 = text_offset - headers_end;
        const text_size: u32 = @intCast(self.text.len);

        const rodata_addr: u32 = @intCast(rodataAddr(self.text.len));
        const rodata_pad: u32 = rodata_addr - text_size;
        const rodata_offset: u32 = text_offset + rodata_addr;
        const rodata_size: u32 = @intCast(self.rodata.len);

        const debug_line_offset: u32 = rodata_offset + rodata_size;
        const debug_line_size: u32 = @intCast(self.debug.line.len);
        const debug_abbrev_offset: u32 = debug_line_offset + debug_line_size;
        const debug_abbrev_size: u32 = @intCast(self.debug.abbrev.len);
        const debug_info_offset: u32 = debug_abbrev_offset + debug_abbrev_size;
        const debug_info_size: u32 = @intCast(self.debug.info.len);
        const eh_frame_addr: u64 = ehFrameAddr(self.text.len, self.rodata.len, self.debug.line.len, self.debug.abbrev.len, self.debug.info.len);
        const eh_frame_offset: u32 = text_offset + @as(u32, @intCast(eh_frame_addr));
        const eh_frame_pad: u32 = eh_frame_offset - (debug_info_offset + debug_info_size);
        const eh_frame_size: u32 = @intCast(self.eh_frame.bytes.len);
        const segment_file_end: u32 = eh_frame_offset + eh_frame_size;
        // Segment-backed sections are contiguous. Relocation tables follow
        // the segment (8-byte aligned for `RelocationInfo` and `Nlist64`) and
        // do not inflate its file extent beyond virtual size.
        const text_reloc_offset: u32 = std.mem.alignForward(u32, segment_file_end, 8);
        const reloc_pad: u32 = text_reloc_offset - segment_file_end;
        const text_reloc_size: u32 = @intCast(self.text_relocs.items.len * @sizeOf(RelocationInfo));
        const rodata_reloc_offset: u32 = text_reloc_offset + text_reloc_size;
        const rodata_reloc_size: u32 = @intCast(self.rodata_relocs.items.len * @sizeOf(RelocationInfo));
        const debug_line_text_relocs = textRelocationCount(self.debug.line_relocs);
        const debug_info_text_relocs = textRelocationCount(self.debug.info_relocs);
        const debug_line_reloc_offset: u32 = rodata_reloc_offset + rodata_reloc_size;
        const debug_line_reloc_size: u32 = debug_line_text_relocs * @sizeOf(RelocationInfo);
        const debug_info_reloc_offset: u32 = debug_line_reloc_offset + debug_line_reloc_size;
        const debug_info_reloc_size: u32 = debug_info_text_relocs * @sizeOf(RelocationInfo);

        const symtab_offset: u32 = debug_info_reloc_offset + debug_info_reloc_size;

        // Count symbol types for dysymtab
        var num_local: u32 = 0;
        var num_extdef: u32 = 0;
        var num_undef: u32 = 0;

        for (self.symbols.items) |sym| {
            if (sym.section == 0) {
                num_undef += 1;
            } else if (sym.is_external) {
                num_extdef += 1;
            } else {
                num_local += 1;
            }
        }

        const num_syms: u32 = @intCast(self.symbols.items.len);
        const symtab_size: u32 = num_syms * @sizeOf(Nlist64);

        const strtab_offset: u32 = symtab_offset + symtab_size;

        var symbol_order = try std.ArrayList(u32).initCapacity(self.allocator, num_syms);
        defer symbol_order.deinit(self.allocator);

        const symbol_index_remap = try self.allocator.alloc(u32, num_syms);
        defer self.allocator.free(symbol_index_remap);

        try appendSymbolOrder(self.allocator, &symbol_order, symbol_index_remap, self.symbols.items, .local);
        try appendSymbolOrder(self.allocator, &symbol_order, symbol_index_remap, self.symbols.items, .external_definition);
        try appendSymbolOrder(self.allocator, &symbol_order, symbol_index_remap, self.symbols.items, .undefined);

        // Build string table with symbol names (Mach-O C ABI requires underscore prefix)
        for (symbol_order.items) |original_idx| {
            const sym = &self.symbols.items[@as(usize, @intCast(original_idx))];
            try self.strtab.append(self.allocator, '_');
            _ = try self.addString(sym.name);
        }
        const strtab_size: u32 = @intCast(self.strtab.items.len);

        std.debug.assert(output.items.len == 0);
        const object_size = @as(usize, strtab_offset) + strtab_size;
        try output.ensureTotalCapacityPrecise(self.allocator, object_size);

        // Write Mach-O header. The dev backend currently emits one text section
        // with direct offsets for some internal calls, so this object must be a
        // single dead-strip atom until those internal edges are represented as
        // relocations.
        const header = MachHeader64{
            .magic = MachO.MH_MAGIC_64,
            .cputype = self.arch.cpuType(),
            .cpusubtype = self.arch.cpuSubtype(),
            .filetype = MachO.MH_OBJECT,
            .ncmds = 4, // segment, symtab, dysymtab, build_version
            .sizeofcmds = total_cmd_size,
        };
        output.appendSliceAssumeCapacity(std.mem.asBytes(&header));

        const debug_addr_base: u64 = @as(u64, rodata_addr) + rodata_size;
        const zero_fill_addr: u64 = zeroFillAddr(self.text.len, self.rodata.len, self.debug.line.len, self.debug.abbrev.len, self.debug.info.len, self.eh_frame.bytes.len);

        // Write segment command
        const segment_cmd = SegmentCommand64{
            .cmd = MachO.LC_SEGMENT_64,
            .cmdsize = segment_cmd_size,
            .vmsize = zero_fill_addr + self.zero_fill_size,
            .fileoff = text_offset,
            // The segment's file extent covers the six byte-backed sections,
            // including DWARF; `__bss` adds only to its virtual size.
            .filesize = segment_file_end - text_offset,
            .maxprot = 7, // rwx
            .initprot = 7,
            .nsects = section_count,
        };
        output.appendSliceAssumeCapacity(std.mem.asBytes(&segment_cmd));

        // Write __text section
        const text_section = Section64{
            .sectname = comptime name16("__text"),
            .segname = comptime name16("__TEXT"),
            .addr = 0,
            .size = text_size,
            .offset = text_offset,
            .@"align" = section_align_log2, // 2^4 = 16 byte alignment
            .reloff = if (self.text_relocs.items.len > 0) text_reloc_offset else 0,
            .nreloc = @intCast(self.text_relocs.items.len),
            .flags = MachO.S_ATTR_PURE_INSTRUCTIONS | MachO.S_ATTR_SOME_INSTRUCTIONS,
        };
        output.appendSliceAssumeCapacity(std.mem.asBytes(&text_section));

        const rodata_section = Section64{
            .sectname = comptime name16("__const"),
            .segname = comptime name16("__DATA"),
            .addr = rodata_addr,
            .size = rodata_size,
            .offset = rodata_offset,
            .@"align" = section_align_log2,
            .reloff = if (self.rodata_relocs.items.len > 0) rodata_reloc_offset else 0,
            .nreloc = @intCast(self.rodata_relocs.items.len),
        };
        output.appendSliceAssumeCapacity(std.mem.asBytes(&rodata_section));

        const dwarf_segname = comptime name16("__DWARF");

        const debug_line_section = Section64{
            .sectname = comptime name16("__debug_line"),
            .segname = dwarf_segname,
            .addr = debug_addr_base,
            .size = debug_line_size,
            .offset = debug_line_offset,
            .reloff = if (debug_line_text_relocs > 0) debug_line_reloc_offset else 0,
            .nreloc = debug_line_text_relocs,
            .flags = MachO.S_ATTR_DEBUG,
        };
        output.appendSliceAssumeCapacity(std.mem.asBytes(&debug_line_section));

        const debug_abbrev_section = Section64{
            .sectname = comptime name16("__debug_abbrev"),
            .segname = dwarf_segname,
            .addr = debug_addr_base + debug_line_size,
            .size = debug_abbrev_size,
            .offset = debug_abbrev_offset,
            .flags = MachO.S_ATTR_DEBUG,
        };
        output.appendSliceAssumeCapacity(std.mem.asBytes(&debug_abbrev_section));

        const debug_info_section = Section64{
            .sectname = comptime name16("__debug_info"),
            .segname = dwarf_segname,
            .addr = debug_addr_base + debug_line_size + debug_abbrev_size,
            .size = debug_info_size,
            .offset = debug_info_offset,
            .reloff = if (debug_info_text_relocs > 0) debug_info_reloc_offset else 0,
            .nreloc = debug_info_text_relocs,
            .flags = MachO.S_ATTR_DEBUG,
        };
        output.appendSliceAssumeCapacity(std.mem.asBytes(&debug_info_section));

        const eh_frame_section = Section64{
            .sectname = comptime name16("__eh_frame"),
            .segname = comptime name16("__TEXT"),
            .addr = eh_frame_addr,
            .size = eh_frame_size,
            .offset = eh_frame_offset,
            .@"align" = eh_frame_align_log2,
            .flags = MachO.S_COALESCED | MachO.S_ATTR_NO_TOC | MachO.S_ATTR_STRIP_STATIC_SYMS | MachO.S_ATTR_LIVE_SUPPORT,
        };
        output.appendSliceAssumeCapacity(std.mem.asBytes(&eh_frame_section));

        // `__bss` is last in the segment, as zero-fill sections must be, and
        // has no file offset: the loader maps zero pages for its extent.
        const bss_section = Section64{
            .sectname = comptime name16("__bss"),
            .segname = comptime name16("__DATA"),
            .addr = zero_fill_addr,
            .size = self.zero_fill_size,
            .offset = 0,
            .@"align" = section_align_log2,
            .flags = MachO.S_ZEROFILL,
        };
        output.appendSliceAssumeCapacity(std.mem.asBytes(&bss_section));

        // Compiler invariant: every section's virtual address and file offset
        // must obey its declared alignment, file-backed sections must stay
        // contiguous with `segment_cmd`, and relocation/symbol tables must be
        // naturally aligned.
        for ([_]Section64{ text_section, rodata_section, debug_line_section, debug_abbrev_section, debug_info_section, eh_frame_section, bss_section }) |sec| {
            const sec_align: u64 = @as(u64, 1) << @intCast(sec.@"align");
            std.debug.assert(sec.addr % sec_align == 0);
            if (sec.flags & 0xff != MachO.S_ZEROFILL) {
                std.debug.assert(sec.offset % @as(u32, @intCast(sec_align)) == 0);
                std.debug.assert(@as(u64, sec.offset - segment_cmd.fileoff) == sec.addr);
            }
            if (sec.nreloc != 0) {
                std.debug.assert(sec.reloff % 4 == 0);
            }
        }
        std.debug.assert(symtab_offset % 8 == 0);

        // Write symtab command
        const symtab_cmd = SymtabCommand{
            .cmd = MachO.LC_SYMTAB,
            .cmdsize = symtab_cmd_size,
            .symoff = symtab_offset,
            .nsyms = num_syms,
            .stroff = strtab_offset,
            .strsize = strtab_size,
        };
        output.appendSliceAssumeCapacity(std.mem.asBytes(&symtab_cmd));

        // Write dysymtab command
        const dysymtab_cmd = DysymtabCommand{
            .cmd = MachO.LC_DYSYMTAB,
            .cmdsize = dysymtab_cmd_size,
            .nlocalsym = num_local,
            .iextdefsym = num_local,
            .nextdefsym = num_extdef,
            .iundefsym = num_local + num_extdef,
            .nundefsym = num_undef,
        };
        output.appendSliceAssumeCapacity(std.mem.asBytes(&dysymtab_cmd));

        // Write build version command (required for modern macOS).
        // minos/sdk format: nibbles are xxxx.yy.zz (e.g. 0x000b0000 = 11.0.0).
        const build_version_cmd = BuildVersionCommand{
            .cmd = MachO.LC_BUILD_VERSION,
            .cmdsize = build_version_cmd_size,
            .platform = MachO.PLATFORM_MACOS,
            .minos = roc_target.macos_deployment.macho_encoded_version,
            .sdk = roc_target.macos_deployment.macho_encoded_version,
            .ntools = 0,
        };
        output.appendSliceAssumeCapacity(std.mem.asBytes(&build_version_cmd));

        // Write text section content (padded to 16-byte section alignment)
        const zero_pad: [section_alignment]u8 = @splat(0);
        output.appendSliceAssumeCapacity(zero_pad[0..text_pad]);
        output.appendSliceAssumeCapacity(self.text);

        // Write read-only data section content (padded to 16-byte section alignment)
        output.appendSliceAssumeCapacity(zero_pad[0..rodata_pad]);
        self.rodata.appendAssumeCapacity(output);
        for (self.rodata_relocs.items) |rel| {
            const value = if (rel.is_extern) rel.addend else self.localRelocationValue(rel.symbol_idx, rel.addend);
            std.mem.writeInt(i64, output.items[@as(usize, rodata_offset) + rel.offset ..][0..8], value, .little);
        }

        // Write debug sections within the same contiguous segment
        output.appendSliceAssumeCapacity(self.debug.line);
        output.appendSliceAssumeCapacity(self.debug.abbrev);
        output.appendSliceAssumeCapacity(self.debug.info);
        applyDebugRelocations(output.items[debug_line_offset..][0..debug_line_size], self.debug.line_relocs);
        applyDebugRelocations(output.items[debug_info_offset..][0..debug_info_size], self.debug.info_relocs);
        output.appendNTimesAssumeCapacity(0, eh_frame_pad);
        {
            var arena_state = std.heap.ArenaAllocator.init(self.allocator);
            defer arena_state.deinit();
            output.appendSliceAssumeCapacity(try self.implicitEhFrame(arena_state.allocator(), eh_frame_addr));
        }

        // Pad relocation tables to 8-byte alignment
        output.appendSliceAssumeCapacity(zero_pad[0..reloc_pad]);

        // Write relocations
        for (self.text_relocs.items) |rel| {
            const reloc = RelocationInfo.init(
                rel.offset,
                self.relocationSymbolNumber(rel.symbol_idx, rel.is_extern, symbol_index_remap),
                rel.pcrel,
                rel.length,
                rel.is_extern,
                rel.reloc_type,
            );
            output.appendSliceAssumeCapacity(std.mem.asBytes(&reloc));
        }

        for (self.rodata_relocs.items) |rel| {
            const reloc = RelocationInfo.init(
                rel.offset,
                self.relocationSymbolNumber(rel.symbol_idx, rel.is_extern, symbol_index_remap),
                false, // absolute pointer
                3, // 64-bit (2^3 = 8 bytes)
                rel.is_extern,
                self.arch.unsignedRelocType(),
            );
            output.appendSliceAssumeCapacity(std.mem.asBytes(&reloc));
        }

        for ([_][]const DebugReloc{ self.debug.line_relocs, self.debug.info_relocs }) |relocs| {
            for (relocs) |rel| {
                if (rel.target != .text) continue;
                const reloc = RelocationInfo.init(
                    rel.section_offset,
                    text_section_ordinal,
                    false,
                    debugRelocLength(rel.width),
                    false,
                    self.arch.unsignedRelocType(),
                );
                output.appendSliceAssumeCapacity(std.mem.asBytes(&reloc));
            }
        }

        // Write symbol table
        var str_offset: u32 = 2; // Skip initial " \0"
        for (symbol_order.items) |original_idx| {
            const sym = self.symbols.items[@as(usize, @intCast(original_idx))];
            const n_type: u8 = if (sym.section == 0)
                MachO.N_UNDF | MachO.N_EXT
            else if (sym.is_external)
                MachO.N_SECT | MachO.N_EXT
            else
                MachO.N_SECT;
            const section_addr: u64 = switch (sym.section) {
                0 => 0,
                1 => 0,
                2 => rodata_addr,
                zero_fill_section_number => zero_fill_addr,
                else => invariant("Mach-O invariant violated: symbol names unknown section {d}", .{sym.section}),
            };

            const nlist = Nlist64{
                .n_strx = str_offset,
                .n_type = n_type,
                .n_sect = sym.section,
                .n_value = section_addr + sym.offset,
            };
            output.appendSliceAssumeCapacity(std.mem.asBytes(&nlist));

            str_offset += @intCast(sym.name.len + 2); // +1 underscore prefix, +1 null terminator
        }

        // Write string table
        output.appendSliceAssumeCapacity(self.strtab.items);
        std.debug.assert(output.items.len == object_size);
    }

    /// The object `write` encodes, in the form a unit image is built from:
    /// exactly what `UnitImage` reads back from the encoded bytes
    /// (`UnitImage.Object`), with `keep_debug` deciding whether the debug
    /// sections are kept as `UnitImage.BuildOptions` does. The text stays
    /// borrowed from the writer; the read-only data and debug sections are
    /// copied into `arena` with the addends `write` stores in their fields.
    pub fn imageObject(self: *const Self, arena: Allocator, keep_debug: bool) (Allocator.Error || UnitImage.BuildError)!UnitImage.Object {
        const rodata = try arena.alloc(u8, @intCast(self.rodata.len));
        self.rodata.writeTo(rodata);
        for (self.rodata_relocs.items) |rel| {
            const value = if (rel.is_extern) rel.addend else self.localRelocationValue(rel.symbol_idx, rel.addend);
            std.mem.writeInt(i64, rodata[rel.offset..][0..8], value, .little);
        }
        const debug_line = try arena.dupe(u8, self.debug.line);
        applyDebugRelocations(debug_line, self.debug.line_relocs);
        const debug_info = try arena.dupe(u8, self.debug.info);
        applyDebugRelocations(debug_info, self.debug.info_relocs);
        const debug_class = struct {
            fn of(keep: bool, class: UnitImage.SectionClass) UnitImage.SectionClass {
                return if (keep) class else .skip;
            }
        }.of;
        const sections = try arena.alloc(UnitImage.Section, 7);
        sections[0] = .{ .class = .text, .bytes = self.text, .size = self.text.len, .addralign = 16 };
        sections[1] = .{ .class = .data, .bytes = rodata, .size = rodata.len, .addralign = 16 };
        sections[2] = .{ .class = debug_class(keep_debug, .debug_line), .bytes = debug_line, .size = debug_line.len, .addralign = 1 };
        sections[3] = .{ .class = debug_class(keep_debug, .debug_abbrev), .bytes = self.debug.abbrev, .size = self.debug.abbrev.len, .addralign = 1 };
        sections[4] = .{ .class = debug_class(keep_debug, .debug_info), .bytes = debug_info, .size = debug_info.len, .addralign = 1 };
        sections[5] = .{ .class = .eh_frame, .bytes = self.eh_frame.bytes, .size = self.eh_frame.bytes.len, .addralign = eh_frame_alignment };
        sections[6] = .{ .class = .bss, .bytes = &.{}, .size = self.zero_fill_size, .addralign = 16 };
        // Section start addresses in the object's one address space, which
        // a local relocation's field holds an address in.
        const rodata_addr = rodataAddr(self.text.len);
        const debug_addr_base: u64 = rodata_addr + self.rodata.len;
        const zero_fill_addr = zeroFillAddr(self.text.len, self.rodata.len, self.debug.line.len, self.debug.abbrev.len, self.debug.info.len, self.eh_frame.bytes.len);
        const section_addrs = [_]u64{
            0,
            rodata_addr,
            debug_addr_base,
            debug_addr_base + self.debug.line.len,
            debug_addr_base + self.debug.line.len + self.debug.abbrev.len,
            ehFrameAddr(self.text.len, self.rodata.len, self.debug.line.len, self.debug.abbrev.len, self.debug.info.len),
            zero_fill_addr,
        };
        for (sections, section_addrs) |*section, addr| section.addr = addr;

        // The symbols in symbol-table order (locals, external definitions,
        // undefined), then one section symbol per section.
        const num_syms = self.symbols.items.len;
        const symbol_order = try arena.alloc(u32, num_syms);
        const symbol_index_remap = try arena.alloc(u32, num_syms);
        {
            var order: std.ArrayList(u32) = .initBuffer(symbol_order);
            for ([_]SymbolTableClass{ .local, .external_definition, .undefined }) |class| {
                for (self.symbols.items, 0..) |symbol, original_idx| {
                    if (symbolTableClass(symbol) != class) continue;
                    symbol_index_remap[original_idx] = @intCast(order.items.len);
                    order.appendAssumeCapacity(@intCast(original_idx));
                }
            }
        }
        const symbols = try arena.alloc(UnitImage.ObjectSymbol, num_syms + sections.len);
        for (symbol_order, symbols[0..num_syms]) |original_idx, *symbol| {
            const sym = self.symbols.items[original_idx];
            if (sym.section == 0) {
                symbol.* = .{ .name = sym.name, .value = 0, .size = 0, .section = null, .bind = .global, .kind = .notype, .hidden = false, .skip = false };
                continue;
            }
            const section_index: u32 = sym.section - 1;
            symbol.* = .{
                .name = sym.name,
                .value = sym.offset,
                .size = 0,
                .section = section_index,
                .bind = if (sym.is_external) .global else .local,
                .kind = if (sections[section_index].class == .text) .func else .object,
                .hidden = false,
                .skip = false,
            };
        }
        for (symbols[num_syms..], 0..) |*symbol, index| {
            symbol.* = .{ .name = "", .value = 0, .size = 0, .section = @as(u32, @intCast(index)), .bind = .local, .kind = .section, .hidden = false, .skip = false };
        }
        try UnitImage.sizeByPosition(arena, symbols[0..num_syms], sections);

        var relocs: std.ArrayList(UnitImage.Reloc) = .empty;
        const x86_64 = self.arch == .x86_64;
        for (self.text_relocs.items) |rel| {
            const x86_pcrel = x86_64 and (rel.reloc_type == MachO.X86_64_RELOC_SIGNED or rel.reloc_type == MachO.X86_64_RELOC_BRANCH);
            const kind: UnitImage.RelocKind = if (rel.reloc_type == MachO.ARM64_RELOC_UNSIGNED)
                (if (rel.pcrel) return error.UnsupportedRelocation else switch (rel.length) {
                    3 => .abs64,
                    2 => .abs32,
                    else => return error.UnsupportedRelocation,
                })
            else if (x86_pcrel)
                (if (rel.pcrel) .pc32 else return error.UnsupportedRelocation)
            else if (x86_64)
                return error.UnsupportedRelocation
            else if (rel.reloc_type == MachO.ARM64_RELOC_BRANCH26)
                .branch26
            else if (rel.reloc_type == MachO.ARM64_RELOC_PAGE21)
                .page21
            else if (rel.reloc_type == MachO.ARM64_RELOC_PAGEOFF12)
                .pageoff12
            else
                return error.UnsupportedRelocation;
            const field = self.text[rel.offset..];
            if (rel.is_extern) {
                try relocs.append(arena, .{
                    .section = 0,
                    .offset = rel.offset,
                    .kind = kind,
                    .symbol = symbol_index_remap[rel.symbol_idx],
                    .addend = switch (kind) {
                        .abs64 => @bitCast(std.mem.readInt(u64, field[0..8], .little)),
                        .abs32 => std.mem.readInt(u32, field[0..4], .little),
                        .pc32 => @as(i64, std.mem.readInt(i32, field[0..4], .little)) - 4,
                        // Without an addend entry these fields carry no addend.
                        .abs32s, .branch26, .page21, .pageoff12, .rva32, .got_load_page21, .got_load_pageoff12 => 0,
                    },
                });
            } else {
                if (kind != .abs64 and kind != .abs32 and !x86_pcrel) return error.UnsupportedRelocation;
                const section = self.relocationSymbolNumber(rel.symbol_idx, false, symbol_index_remap);
                const address: i64 = if (kind == .abs64) @bitCast(std.mem.readInt(u64, field[0..8], .little)) else if (kind == .abs32) std.mem.readInt(u32, field[0..4], .little) else @as(i64, std.mem.readInt(i32, field[0..4], .little)) + @as(i64, rel.offset) + 4;
                try relocs.append(arena, .{ .section = 0, .offset = rel.offset, .kind = kind, .symbol = @intCast(num_syms + section - 1), .addend = address - @as(i64, @intCast(section_addrs[section - 1])) - (if (x86_pcrel) @as(i64, 4) else 0) });
            }
        }
        for (self.rodata_relocs.items) |rel| {
            if (rel.is_extern) {
                try relocs.append(arena, .{ .section = 1, .offset = rel.offset, .kind = .abs64, .symbol = symbol_index_remap[rel.symbol_idx], .addend = rel.addend });
            } else {
                const section = self.relocationSymbolNumber(rel.symbol_idx, false, symbol_index_remap);
                const address = self.localRelocationValue(rel.symbol_idx, rel.addend);
                try relocs.append(arena, .{ .section = 1, .offset = rel.offset, .kind = .abs64, .symbol = @intCast(num_syms + section - 1), .addend = address - @as(i64, @intCast(section_addrs[section - 1])) });
            }
        }
        if (keep_debug) for ([_]struct { []const DebugReloc, u32 }{ .{ self.debug.line_relocs, 2 }, .{ self.debug.info_relocs, 4 } }) |group| {
            for (group[0]) |rel| {
                if (rel.target != .text) continue;
                const kind: UnitImage.RelocKind = switch (rel.width) {
                    .four => .abs32,
                    .eight => .abs64,
                };
                const section_bytes = sections[group[1]].bytes[rel.section_offset..];
                const address: i64 = if (kind == .abs64) @bitCast(std.mem.readInt(u64, section_bytes[0..8], .little)) else std.mem.readInt(u32, section_bytes[0..4], .little);
                try relocs.append(arena, .{ .section = group[1], .offset = rel.section_offset, .kind = kind, .symbol = @intCast(num_syms + text_section_ordinal - 1), .addend = address });
            }
        };
        // The references between debug sections, which the encoded object
        // leaves unrelocated, as `UnitImage` derives them from its bytes.
        try UnitImage.addMachODebugOffsetRelocs(arena, sections, @intCast(num_syms), &relocs);
        // The call frame information, which the dev backend encodes in the
        // form unit images hold; its addresses name the text section.
        std.debug.assert(self.eh_frame.sites.len == 0 or self.eh_frame.addresses == .pcrel_sdata4); // a unit image's object is encoded in the form unit images hold
        try UnitImage.addNormalizedEhFrame(arena, sections, 5, @intCast(num_syms), self.eh_frame.sites, &relocs);
        return .{ .sections = sections, .symbols = symbols, .relocs = relocs.items, .text_section = 0, .static_data_section = 1, .x86_64 = x86_64 };
    }

    const SymbolTableClass = enum {
        local,
        external_definition,
        undefined,
    };

    fn symbolTableClass(symbol: Symbol) SymbolTableClass {
        if (symbol.section == 0) return .undefined;
        if (symbol.is_external) return .external_definition;
        return .local;
    }

    fn appendSymbolOrder(
        allocator: Allocator,
        symbol_order: *std.ArrayList(u32),
        symbol_index_remap: []u32,
        symbols: []const Symbol,
        class: SymbolTableClass,
    ) Allocator.Error!void {
        for (symbols, 0..) |symbol, original_idx| {
            if (symbolTableClass(symbol) != class) continue;

            symbol_index_remap[original_idx] = @intCast(symbol_order.items.len);
            try symbol_order.append(allocator, @intCast(original_idx));
        }
    }

    fn relocationSymbolNumber(self: *const Self, symbol_idx: u32, is_extern: bool, symbol_index_remap: []const u32) u24 {
        if (is_extern) return @intCast(symbol_index_remap[@as(usize, @intCast(symbol_idx))]);

        const section = self.symbols.items[symbol_idx].section;
        if (section == 0) {
            invariant("Mach-O invariant violated: local relocation targets undefined symbol {d}", .{symbol_idx});
        }
        return @intCast(section);
    }

    fn localRelocationValue(self: *const Self, symbol_idx: u32, addend: i64) i64 {
        const symbol = self.symbols.items[symbol_idx];
        if (symbol.section == 0) {
            invariant("Mach-O invariant violated: local relocation value requested for undefined symbol {d}", .{symbol_idx});
        }

        const section_addr: u64 = switch (symbol.section) {
            1 => 0,
            2 => rodataAddr(self.text.len),
            else => invariant("Mach-O invariant violated: local relocation targets symbol {d} in section {d}, expected __text or __const", .{ symbol_idx, symbol.section }),
        };
        const base = section_addr + symbol.offset;
        return @as(i64, @intCast(base)) + addend;
    }

    /// Mach-O keeps DWARF in the object for debuggers rather than merging it,
    /// so a reference into another debug section is its section-relative
    /// offset with no relocation. Only `__text` addresses are relocated; the
    /// object stores them as object-space addresses (`__text` starts at 0).
    fn applyDebugRelocations(section_data: []u8, relocs: []const DebugReloc) void {
        for (relocs) |rel| {
            const offset: usize = rel.section_offset;
            switch (rel.width) {
                .four => std.mem.writeInt(u32, section_data[offset..][0..4], @intCast(rel.addend), .little),
                .eight => std.mem.writeInt(u64, section_data[offset..][0..8], rel.addend, .little),
            }
        }
    }

    const text_section_ordinal: u24 = 1;

    fn textRelocationCount(relocs: []const DebugReloc) u32 {
        var count: u32 = 0;
        for (relocs) |rel| {
            if (rel.target == .text) count += 1;
        }
        return count;
    }

    fn debugRelocLength(width: object.DebugRelocWidth) u2 {
        return switch (width) {
            .four => 2,
            .eight => 3,
        };
    }
};

// Tests

test "create minimal macho object" {
    var writer = try MachOWriter.init(std.testing.allocator, .x86_64);
    defer writer.deinit();

    // Add test code (ret instruction)
    writer.setCode(&[_]u8{0xC3});

    // Add a symbol
    _ = try writer.addSymbol(.{
        .name = "_test_func",
        .section = 1, // __text
        .offset = 0,
        .is_external = true,
    });

    var output: std.ArrayList(u8) = .empty;
    defer output.deinit(std.testing.allocator);

    try writer.write(&output);

    // Check Mach-O magic (little endian)
    const magic = std.mem.readInt(u32, output.items[0..4], .little);
    try std.testing.expectEqual(MachO.MH_MAGIC_64, magic);
}

test "macho with external call" {
    var writer = try MachOWriter.init(std.testing.allocator, .x86_64);
    defer writer.deinit();

    // call external; ret
    writer.setCode(&[_]u8{ 0xE8, 0x00, 0x00, 0x00, 0x00, 0xC3 });

    const ext_idx = try writer.addExternalSymbol("_external_func");
    try writer.addTextRelocation(1, ext_idx, true, .x86_call_rel32);

    var output: std.ArrayList(u8) = .empty;
    defer output.deinit(std.testing.allocator);

    try writer.write(&output);

    const magic = std.mem.readInt(u32, output.items[0..4], .little);
    try std.testing.expectEqual(MachO.MH_MAGIC_64, magic);
}

test "DWARF references between debug sections are section-relative" {
    var section_data = std.mem.zeroes([20]u8);
    const relocs = [_]DebugReloc{
        .{
            .section_offset = 0,
            .target = .debug_abbrev,
            .width = .four,
            .addend = 3,
        },
        .{
            .section_offset = 4,
            .target = .debug_line,
            .width = .four,
            .addend = 5,
        },
        .{
            .section_offset = 12,
            .target = .text,
            .width = .eight,
            .addend = 7,
        },
    };

    MachOWriter.applyDebugRelocations(&section_data, &relocs);

    try std.testing.expectEqual(@as(u32, 3), std.mem.readInt(u32, section_data[0..4], .little));
    try std.testing.expectEqual(@as(u32, 5), std.mem.readInt(u32, section_data[4..8], .little));
    try std.testing.expectEqual(@as(u64, 7), std.mem.readInt(u64, section_data[12..20], .little));
    try std.testing.expectEqual(@as(u32, 1), MachOWriter.textRelocationCount(&relocs));
    try std.testing.expectEqual(@as(u2, 2), MachOWriter.debugRelocLength(.four));
}

test "issue 13145: an image relocates the same debug offsets from the writer as from the written object" {
    const allocator = std.testing.allocator;
    const Dwarf = @import("../Dwarf.zig");
    var dwarf = try Dwarf.build(allocator, "roc test", .eight, &.{"main"}, &.{}, &.{}, 4);
    defer dwarf.deinit(allocator);
    var writer = try MachOWriter.init(allocator, .aarch64);
    defer writer.deinit();
    writer.setCode(&.{ 0xc0, 0x03, 0x5f, 0xd6 });
    _ = try writer.addSymbol(.{ .name = "f", .section = 1, .offset = 0, .is_external = true });
    writer.debug = .{ .line = dwarf.debug_line, .abbrev = dwarf.debug_abbrev, .info = dwarf.debug_info, .line_relocs = dwarf.line_relocs, .info_relocs = dwarf.info_relocs };
    var output: std.ArrayList(u8) = .empty;
    defer output.deinit(allocator);
    try writer.write(&output);

    const options: UnitImage.BuildOptions = .{ .keep_debug = true, .atoms = .whole };
    const from_bytes = try UnitImage.build(allocator, &.{output.items}, options);
    defer allocator.free(from_bytes);
    var arena = std.heap.ArenaAllocator.init(allocator);
    defer arena.deinit();
    const from_writer = try UnitImage.buildObjects(allocator, &.{try writer.imageObject(arena.allocator(), true)}, options);
    defer allocator.free(from_writer);
    try std.testing.expectEqualSlices(u8, from_bytes, from_writer);

    // The unit's abbreviation offset and line program are relocated.
    var targets: [2]u32 = .{ 0, 0 };
    for ((try UnitImage.View.init(from_bytes)).localSites()) |site| {
        if (site.target_region == @backingInt(UnitImage.Region.debug_abbrev)) targets[0] += 1;
        if (site.target_region == @backingInt(UnitImage.Region.debug_line)) targets[1] += 1;
    }
    try std.testing.expectEqual([2]u32{ 1, 1 }, targets);
}

test "DWARF sections relocate only text addresses in the written object" {
    const allocator = std.testing.allocator;
    var writer = try MachOWriter.init(allocator, .aarch64);
    defer writer.deinit();
    writer.setCode(&.{ 0xc0, 0x03, 0x5f, 0xd6 });
    // A compile unit header: unit_length, version, debug_abbrev_offset,
    // address_size, then a low_pc address field.
    var info = std.mem.zeroes([19]u8);
    const info_relocs = [_]DebugReloc{
        .{ .section_offset = 6, .target = .debug_abbrev, .width = .four, .addend = 0 },
        .{ .section_offset = 11, .target = .text, .width = .eight, .addend = 0 },
    };
    const line = std.mem.zeroes([16]u8);
    const line_relocs = [_]DebugReloc{
        .{ .section_offset = 8, .target = .text, .width = .eight, .addend = 0 },
    };
    writer.debug = .{ .line = &line, .abbrev = &(@as([8]u8, @splat(0))), .info = &info, .line_relocs = &line_relocs, .info_relocs = &info_relocs };
    var output = std.ArrayList(u8).empty;
    defer output.deinit(allocator);
    try writer.write(&output);

    const segment = std.mem.bytesToValue(SegmentCommand64, output.items[@sizeOf(MachHeader64)..][0..@sizeOf(SegmentCommand64)]);
    const sections_offset = @sizeOf(MachHeader64) + @sizeOf(SegmentCommand64);
    var saw_info = false;
    for (0..segment.nsects) |index| {
        const offset = sections_offset + index * @sizeOf(Section64);
        const section = std.mem.bytesToValue(Section64, output.items[offset..][0..@sizeOf(Section64)]);
        const name = std.mem.sliceTo(&section.sectname, 0);
        if (std.mem.eql(u8, name, "__debug_info")) {
            saw_info = true;
            try std.testing.expectEqual(@as(u32, 1), section.nreloc);
            const abbrev_offset = std.mem.readInt(u32, output.items[section.offset + 6 ..][0..4], .little);
            try std.testing.expectEqual(@as(u32, 0), abbrev_offset);
        } else if (std.mem.eql(u8, name, "__debug_line")) {
            try std.testing.expectEqual(@as(u32, 1), section.nreloc);
        } else if (std.mem.eql(u8, name, "__debug_abbrev")) {
            try std.testing.expectEqual(@as(u32, 0), section.nreloc);
        }
    }
    try std.testing.expect(saw_info);
}

test "macho segment file extent contains every declared section" {
    const allocator = std.testing.allocator;
    var writer = try MachOWriter.init(allocator, .aarch64);
    defer writer.deinit();
    writer.setCode(&.{ 0xc0, 0x03, 0x5f, 0xd6 });
    const external = try writer.addExternalSymbol("_external");
    try writer.addTextRelocation(0, external, true, .aarch64_call26);
    writer.debug.line = &(@as([256]u8, @splat(0)));
    writer.debug.abbrev = &(@as([64]u8, @splat(0)));
    writer.debug.info = &(@as([128]u8, @splat(0)));
    var output = std.ArrayList(u8).empty;
    defer output.deinit(allocator);
    try writer.write(&output);
    const segment = std.mem.bytesToValue(SegmentCommand64, output.items[@sizeOf(MachHeader64)..][0..@sizeOf(SegmentCommand64)]);
    try std.testing.expect(segment.filesize <= segment.vmsize);
    const sections_offset = @sizeOf(MachHeader64) + @sizeOf(SegmentCommand64);
    for (0..segment.nsects) |index| {
        const offset = sections_offset + index * @sizeOf(Section64);
        const section = std.mem.bytesToValue(Section64, output.items[offset..][0..@sizeOf(Section64)]);
        try std.testing.expect(section.addr + section.size <= segment.vmaddr + segment.vmsize);
        // A zero-fill section has a virtual extent and no file extent.
        if (section.flags & 0xff == MachO.S_ZEROFILL) {
            try std.testing.expectEqual(@as(u32, 0), section.offset);
            continue;
        }
        try std.testing.expect(section.offset >= segment.fileoff);
        try std.testing.expect(section.offset + section.size <= segment.fileoff + segment.filesize);
        if (section.nreloc != 0) try std.testing.expect(section.reloff >= segment.fileoff + segment.filesize);
    }
}

test "macho sections and relocation tables honor declared alignment when text size is not 16-byte aligned" {
    const allocator = std.testing.allocator;
    var writer = try MachOWriter.init(allocator, .aarch64);
    defer writer.deinit();

    // 4-byte AArch64 `ret`: `text_size % 16 == 4`, which previously left
    // `__DATA,__const` at `addr = 4` and broke Apple ld with
    // `ld: pointer not aligned` on 64-bit pointer relocations.
    writer.setCode(&.{ 0xc0, 0x03, 0x5f, 0xd6 });
    const fn_sym = try writer.addSymbol(.{ .name = "fn_entry", .section = 1, .offset = 0, .is_external = true });
    const rodata_buf: [32]u8 = @splat(0);
    const rodata_piece = [1]UnitImage.SectionPiece{.{ .offset = 0, .bytes = &rodata_buf }};
    writer.setRodata(UnitImage.PiecedBytes.whole(&rodata_piece));
    const local_data_sym = try writer.addSymbol(.{ .name = "local_data", .section = 2, .offset = 16, .is_external = false });
    const ext_sym = try writer.addExternalSymbol("ext_target");
    try writer.addRodataRelocation(0, ext_sym, true, 0);
    try writer.addRodataRelocation(8, local_data_sym, false, 0);
    try writer.addTextRelocation(0, fn_sym, true, .aarch64_call26);
    writer.debug.line = &(@as([5]u8, @splat(0)));
    writer.debug.abbrev = &(@as([3]u8, @splat(0)));
    writer.debug.info = &(@as([7]u8, @splat(0)));
    writer.zero_fill_size = 16;

    var output: std.ArrayList(u8) = .empty;
    defer output.deinit(allocator);
    try writer.write(&output);

    const segment = std.mem.bytesToValue(SegmentCommand64, output.items[@sizeOf(MachHeader64)..][0..@sizeOf(SegmentCommand64)]);
    const symtab = std.mem.bytesToValue(
        SymtabCommand,
        output.items[@sizeOf(MachHeader64) + segment.cmdsize ..][0..@sizeOf(SymtabCommand)],
    );
    try std.testing.expectEqual(@as(u32, 0), symtab.symoff % 8);

    const sections_offset = @sizeOf(MachHeader64) + @sizeOf(SegmentCommand64);
    var rodata_addr: u64 = 0;
    var rodata_offset: u32 = 0;
    var saw_const = false;
    var saw_bss = false;
    for (0..segment.nsects) |index| {
        const off = sections_offset + index * @sizeOf(Section64);
        const section = std.mem.bytesToValue(Section64, output.items[off..][0..@sizeOf(Section64)]);
        const sec_align: u64 = @as(u64, 1) << @intCast(section.@"align");
        try std.testing.expectEqual(@as(u64, 0), section.addr % sec_align);
        if (section.flags & 0xff != MachO.S_ZEROFILL) {
            try std.testing.expectEqual(@as(u32, 0), section.offset % @as(u32, @intCast(sec_align)));
            try std.testing.expectEqual(section.addr, @as(u64, section.offset - segment.fileoff));
        }
        if (section.nreloc != 0) {
            try std.testing.expectEqual(@as(u32, 0), section.reloff % 4);
        }
        const name = std.mem.sliceTo(&section.sectname, 0);
        if (std.mem.eql(u8, name, "__const")) {
            saw_const = true;
            rodata_addr = section.addr;
            rodata_offset = section.offset;
            try std.testing.expectEqual(@as(u64, 16), section.addr);
        } else if (std.mem.eql(u8, name, "__bss")) {
            saw_bss = true;
            try std.testing.expectEqual(@as(u64, 0), section.addr % 16);
        }
    }
    try std.testing.expect(saw_const);
    try std.testing.expect(saw_bss);

    // Local pointer relocation in `__DATA,__const` at +8 must target `rodata_addr + 16`.
    const local_ptr_val = std.mem.readInt(i64, output.items[rodata_offset + 8 ..][0..8], .little);
    try std.testing.expectEqual(@as(i64, @intCast(rodata_addr + 16)), local_ptr_val);

    // Symbol table `n_value` for `local_data` must match `rodata_addr + 16`.
    var found_local_sym = false;
    for (0..symtab.nsyms) |i| {
        const nlist = std.mem.bytesToValue(Nlist64, output.items[symtab.symoff + i * @sizeOf(Nlist64) ..][0..@sizeOf(Nlist64)]);
        if (nlist.n_sect == 2) {
            found_local_sym = true;
            try std.testing.expectEqual(rodata_addr + 16, nlist.n_value);
        }
    }
    try std.testing.expect(found_local_sym);

    // `UnitImage.build` from emitted Mach-O bytes must stay byte-identical to `writer.imageObject`.
    const options: UnitImage.BuildOptions = .{ .keep_debug = false, .atoms = .whole };
    const from_bytes = try UnitImage.build(allocator, &.{output.items}, options);
    defer allocator.free(from_bytes);
    var arena = std.heap.ArenaAllocator.init(allocator);
    defer arena.deinit();
    const from_writer = try UnitImage.buildObjects(allocator, &.{try writer.imageObject(arena.allocator(), false)}, options);
    defer allocator.free(from_writer);
    try std.testing.expectEqualSlices(u8, from_bytes, from_writer);
}
