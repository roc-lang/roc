//! Relocatable ELF objects (`ET_REL`): 64-bit for x86-64 and aarch64, and
//! 32-bit for 32-bit Arm.
//!
//! The x86-64 and aarch64 relocation arithmetic is adapted from the Zig
//! compiler's `src/link/Elf/Atom.zig` at https://codeberg.org/ziglang/zig,
//! licensed under the MIT license. Thanks, Zig team! The 32-bit Arm
//! arithmetic follows AAELF32 (the ELF for the Arm Architecture ABI
//! document). The equations use the ELF psABI names: S the target address,
//! A the addend, P the field's address, G the address of the target's GOT
//! slot, and on 32-bit Arm T, 1 when the target is a Thumb function.

const std = @import("std");
const loader = @import("mod.zig");
const aarch64 = @import("aarch64.zig");
const arm = @import("arm.zig");

const Allocator = std.mem.Allocator;
const LoadError = loader.LoadError;

/// Where the fields this loader reads sit in each ELF class's records.
const Layout = struct {
    /// `ELFCLASS32` or `ELFCLASS64`.
    class: u8,
    ehdr_size: usize,
    /// The offset of `e_shoff`.
    shoff: usize,
    /// The offset of `e_shentsize`; `e_shnum` and `e_shstrndx` follow it at
    /// +2 and +4.
    shentsize: usize,
    shdr_size: usize,
    sym_size: usize,
    /// The relocation section type: `.rel` in the 32-bit class, `.rela` in
    /// the 64-bit class.
    reloc_section: u32,
    /// A relocation record's size.
    reloc_size: usize,

    const elf32: Layout = .{ .class = ELFCLASS32, .ehdr_size = 52, .shoff = 32, .shentsize = 46, .shdr_size = 40, .sym_size = 16, .reloc_section = SHT_REL, .reloc_size = 8 };
    const elf64: Layout = .{ .class = ELFCLASS64, .ehdr_size = 64, .shoff = 40, .shentsize = 58, .shdr_size = 64, .sym_size = 24, .reloc_section = SHT_RELA, .reloc_size = 24 };
};

const ELFCLASS32: u8 = 1;
const ELFCLASS64: u8 = 2;

const ET_REL: u16 = 1;
const EM_ARM: u16 = 40;
const EM_X86_64: u16 = 62;
const EM_AARCH64: u16 = 183;

const SHT_SYMTAB: u32 = 2;
const SHT_RELA: u32 = 4;
const SHT_NOBITS: u32 = 8;
const SHT_REL: u32 = 9;

const SHF_WRITE: u64 = 0x1;
const SHF_ALLOC: u64 = 0x2;
const SHF_EXECINSTR: u64 = 0x4;
const SHF_TLS: u64 = 0x400;

const SHN_UNDEF: u16 = 0;
const SHN_LORESERVE: u16 = 0xff00;
const SHN_ABS: u16 = 0xfff1;
const SHN_COMMON: u16 = 0xfff2;

const STB_GLOBAL: u8 = 1;
const STB_WEAK: u8 = 2;

const STT_FUNC: u8 = 2;

pub fn matches(bytes: []const u8) bool {
    return bytes.len >= Layout.elf32.ehdr_size and std.mem.eql(u8, bytes[0..4], "\x7fELF") and
        (bytes[4] == ELFCLASS32 or bytes[4] == ELFCLASS64) and bytes[5] == 1;
}

/// The record layout of the object's ELF class.
fn layoutOf(bytes: []const u8) Layout {
    return if (bytes[4] == ELFCLASS32) Layout.elf32 else Layout.elf64;
}

fn readU16(bytes: []const u8, offset: usize) u16 {
    return std.mem.readInt(u16, bytes[offset..][0..2], .little);
}

fn readU32(bytes: []const u8, offset: usize) u32 {
    return std.mem.readInt(u32, bytes[offset..][0..4], .little);
}

fn readU64(bytes: []const u8, offset: usize) u64 {
    return std.mem.readInt(u64, bytes[offset..][0..8], .little);
}

fn slice(bytes: []const u8, offset: u64, len: u64) LoadError![]const u8 {
    const start = std.math.cast(usize, offset) orelse return error.MalformedObject;
    const size = std.math.cast(usize, len) orelse return error.MalformedObject;
    if (start > bytes.len or size > bytes.len - start) return error.MalformedObject;
    return bytes[start..][0..size];
}

fn cString(table: []const u8, offset: u64) LoadError![]const u8 {
    const start = std.math.cast(usize, offset) orelse return error.MalformedObject;
    if (start >= table.len) return error.MalformedObject;
    const end = std.mem.indexOfScalarPos(u8, table, start, 0) orelse return error.MalformedObject;
    return table[start..end];
}

const Shdr = struct {
    name: u32,
    kind: u32,
    flags: u64,
    offset: u64,
    size: u64,
    link: u32,
    info: u32,
    addralign: u64,
    entsize: u64,
};

fn readShdr(layout: Layout, bytes: []const u8, shoff: u64, index: usize) LoadError!Shdr {
    const raw = try slice(bytes, shoff + index * layout.shdr_size, layout.shdr_size);
    if (layout.class == ELFCLASS32) return .{
        .name = readU32(raw, 0),
        .kind = readU32(raw, 4),
        .flags = readU32(raw, 8),
        .offset = readU32(raw, 16),
        .size = readU32(raw, 20),
        .link = readU32(raw, 24),
        .info = readU32(raw, 28),
        .addralign = readU32(raw, 32),
        .entsize = readU32(raw, 36),
    };
    return .{
        .name = readU32(raw, 0),
        .kind = readU32(raw, 4),
        .flags = readU64(raw, 8),
        .offset = readU64(raw, 24),
        .size = readU64(raw, 32),
        .link = readU32(raw, 40),
        .info = readU32(raw, 44),
        .addralign = readU64(raw, 48),
        .entsize = readU64(raw, 56),
    };
}

pub fn parse(arena: Allocator, bytes: []const u8) LoadError!loader.Parsed {
    if (!matches(bytes)) return error.UnsupportedObject;
    const layout = layoutOf(bytes);
    if (bytes.len < layout.ehdr_size) return error.MalformedObject;
    if (readU16(bytes, 16) != ET_REL) return error.UnsupportedObject;
    // Each architecture is read in the one class its objects use.
    const arch: std.Target.Cpu.Arch = switch (readU16(bytes, 18)) {
        EM_X86_64 => if (layout.class == ELFCLASS64) .x86_64 else return error.UnsupportedObject,
        EM_AARCH64 => if (layout.class == ELFCLASS64) .aarch64 else return error.UnsupportedObject,
        EM_ARM => if (layout.class == ELFCLASS32) .arm else return error.UnsupportedObject,
        else => return error.UnsupportedObject,
    };
    const shoff: u64 = if (layout.class == ELFCLASS32) readU32(bytes, layout.shoff) else readU64(bytes, layout.shoff);
    if (readU16(bytes, layout.shentsize) != layout.shdr_size) return error.MalformedObject;
    const shnum: usize = readU16(bytes, layout.shentsize + 2);
    const shstrndx: usize = readU16(bytes, layout.shentsize + 4);
    if (shstrndx >= shnum) return error.MalformedObject;
    const shstr_hdr = try readShdr(layout, bytes, shoff, shstrndx);
    const shstrtab = try slice(bytes, shstr_hdr.offset, shstr_hdr.size);

    // Allocatable sections become image sections; everything else is either
    // metadata read here or debug information the loader never maps.
    const section_map = try arena.alloc(?u32, shnum);
    @memset(section_map, null);
    var sections: std.ArrayList(loader.Section) = .empty;
    var symtab_index: ?usize = null;
    for (0..shnum) |index| {
        const shdr = try readShdr(layout, bytes, shoff, index);
        if (shdr.kind == SHT_SYMTAB) {
            if (symtab_index != null) return error.MalformedObject;
            symtab_index = index;
        }
        if (shdr.flags & SHF_ALLOC == 0) continue;
        if (shdr.flags & SHF_TLS != 0) {
            std.debug.print("relocatable loader: object has a thread-local section {s}\n", .{try cString(shstrtab, shdr.name)});
            return error.UnsupportedObject;
        }
        const kind: loader.SectionKind = if (shdr.flags & SHF_EXECINSTR != 0)
            .code
        else if (shdr.flags & SHF_WRITE != 0)
            .writable
        else
            .readonly;
        const section_bytes: []const u8 = if (shdr.kind == SHT_NOBITS) &.{} else try slice(bytes, shdr.offset, shdr.size);
        section_map[index] = @intCast(sections.items.len);
        try sections.append(arena, .{
            .name = try cString(shstrtab, shdr.name),
            .kind = kind,
            .bytes = section_bytes,
            .size = shdr.size,
            .alignment = shdr.addralign,
        });
    }

    var symbols: std.ArrayList(loader.Symbol) = .empty;
    if (symtab_index) |index| {
        const symtab = try readShdr(layout, bytes, shoff, index);
        if (symtab.entsize != layout.sym_size) return error.MalformedObject;
        const strtab_hdr = try readShdr(layout, bytes, shoff, symtab.link);
        const strtab = try slice(bytes, strtab_hdr.offset, strtab_hdr.size);
        const raw = try slice(bytes, symtab.offset, symtab.size);
        const count = raw.len / layout.sym_size;
        try symbols.ensureTotalCapacityPrecise(arena, count);
        for (0..count) |i| {
            const entry = raw[i * layout.sym_size ..][0..layout.sym_size];
            const name = try cString(strtab, readU32(entry, 0));
            // Elf32_Sym puts the value before the info, other and section
            // index fields; Elf64_Sym puts it after them.
            const info, const shndx, const value: u64 = if (layout.class == ELFCLASS32)
                .{ entry[12], readU16(entry, 14), readU32(entry, 4) }
            else
                .{ entry[4], readU16(entry, 6), readU64(entry, 8) };
            const binding: u8 = info >> 4;
            var symbol = loader.Symbol{
                .name = name,
                .kind = .undefined,
                .value = value,
                .weak = binding == STB_WEAK,
                .global = binding == STB_GLOBAL or binding == STB_WEAK,
                .function = info & 0xf == STT_FUNC,
            };
            if (i == 0) {
                // The null symbol: a section-relative relocation with no
                // symbol names it, and it contributes zero.
                symbol.kind = .absolute;
                symbol.value = 0;
            } else if (shndx == SHN_UNDEF) {
                symbol.kind = .undefined;
            } else if (shndx == SHN_ABS) {
                symbol.kind = .absolute;
            } else if (shndx == SHN_COMMON) {
                std.debug.print("relocatable loader: common symbol {s} is not supported\n", .{name});
                return error.UnsupportedObject;
            } else if (shndx >= SHN_LORESERVE or shndx >= shnum) {
                return error.MalformedObject;
            } else if (section_map[shndx]) |mapped| {
                symbol.kind = .defined;
                symbol.section = mapped;
            } else {
                symbol.kind = .unmapped;
            }
            symbols.appendAssumeCapacity(symbol);
        }
    }

    // 64-bit objects carry each addend in a `.rela` record. A 32-bit Arm
    // object uses `.rel` records, whose addend is in the field it patches.
    var relocations: std.ArrayList(loader.Relocation) = .empty;
    for (0..shnum) |index| {
        const shdr = try readShdr(layout, bytes, shoff, index);
        if (shdr.kind != SHT_REL and shdr.kind != SHT_RELA) continue;
        if (shdr.kind != layout.reloc_section) {
            std.debug.print("relocatable loader: {s} relocation sections are not supported for {t}\n", .{ if (shdr.kind == SHT_REL) "REL" else "RELA", arch });
            return error.UnsupportedObject;
        }
        if (shdr.info >= shnum) return error.MalformedObject;
        const target_section = section_map[shdr.info] orelse continue;
        if (shdr.entsize != layout.reloc_size) return error.MalformedObject;
        const raw = try slice(bytes, shdr.offset, shdr.size);
        const count = raw.len / layout.reloc_size;
        try relocations.ensureUnusedCapacity(arena, count);
        for (0..count) |i| {
            const entry = raw[i * layout.reloc_size ..][0..layout.reloc_size];
            if (layout.reloc_section == SHT_REL) {
                const offset = readU32(entry, 0);
                const info = readU32(entry, 4);
                const symbol_index: u32 = info >> 8;
                if (symbol_index >= symbols.items.len) return error.MalformedObject;
                const kind: u32 = @as(u8, @truncate(info));
                relocations.appendAssumeCapacity(.{
                    .section = target_section,
                    .offset = offset,
                    .target = .{ .symbol = symbol_index },
                    .kind = kind,
                    .addend = try armAddend(sections.items[target_section], offset, kind),
                });
                continue;
            }
            const info = readU64(entry, 8);
            const symbol_index: u32 = @intCast(info >> 32);
            if (symbol_index >= symbols.items.len) return error.MalformedObject;
            relocations.appendAssumeCapacity(.{
                .section = target_section,
                .offset = readU64(entry, 0),
                .target = .{ .symbol = symbol_index },
                .kind = @truncate(info),
                .addend = @bitCast(readU64(entry, 16)),
            });
        }
    }

    return .{
        .format = .elf,
        .arch = arch,
        .sections = sections.items,
        .symbols = symbols.items,
        .relocations = relocations.items,
    };
}

const R_X86_64 = std.elf.R_X86_64;
const R_AARCH64 = std.elf.R_AARCH64;

/// The 32-bit Arm relocation types this loader applies (AAELF32's numbers).
const R_ARM = enum(u32) {
    NONE = 0,
    ABS32 = 2,
    REL32 = 3,
    CALL = 28,
    JUMP24 = 29,
    PREL31 = 42,
    MOVW_PREL_NC = 45,
    MOVT_PREL = 46,
};

/// The addend a 32-bit Arm `.rel` relocation of `kind` keeps in the field
/// at `offset` in `section`.
fn armAddend(section: loader.Section, offset: u32, kind: u32) LoadError!i64 {
    const known = enumFromInt(R_ARM, kind) orelse return 0; // `apply` reports the type
    if (known == .NONE) return 0;
    if (section.bytes.len < 4 or offset > section.bytes.len - 4) return error.MalformedObject;
    const field = std.mem.readInt(u32, section.bytes[offset..][0..4], .little);
    return switch (known) {
        .NONE => unreachable, // returned above
        .ABS32, .REL32 => @as(i32, @bitCast(field)),
        .CALL, .JUMP24 => arm.branchAddend(field),
        .PREL31 => @as(i31, @bitCast(@as(u31, @truncate(field)))),
        .MOVW_PREL_NC, .MOVT_PREL => arm.movAddend(field),
    };
}

/// The enum member with `value`, or null for a value the enum does not name.
fn enumFromInt(comptime E: type, value: u32) ?E {
    inline for (@typeInfo(E).@"enum".field_values) |field_value| {
        if (field_value == value) return @fromBackingInt(@intCast(field_value));
    }
    return null;
}

pub fn needsGot(arch: std.Target.Cpu.Arch, kind: u32) bool {
    return switch (arch) {
        .x86_64 => switch (enumFromInt(R_X86_64, kind) orelse return false) {
            .GOTPCREL, .GOTPCRELX, .REX_GOTPCRELX, .GOT32, .GOTPC32, .GOTPC64 => true,
            else => false,
        },
        .aarch64 => switch (enumFromInt(R_AARCH64, kind) orelse return false) {
            .ADR_GOT_PAGE, .LD64_GOT_LO12_NC => true,
            else => false,
        },
        else => false,
    };
}

pub fn isBranch(arch: std.Target.Cpu.Arch, kind: u32) bool {
    return switch (arch) {
        .x86_64 => switch (enumFromInt(R_X86_64, kind) orelse return false) {
            .PLT32, .PC32 => true,
            else => false,
        },
        .aarch64 => switch (enumFromInt(R_AARCH64, kind) orelse return false) {
            .CALL26, .JUMP26 => true,
            else => false,
        },
        .arm => switch (enumFromInt(R_ARM, kind) orelse return false) {
            .CALL, .JUMP24 => true,
            else => false,
        },
        else => false,
    };
}

pub fn apply(ctx: *loader.Apply, arch: std.Target.Cpu.Arch) LoadError!void {
    return switch (arch) {
        .x86_64 => applyX86_64(ctx),
        .aarch64 => applyAarch64(ctx),
        .arm => applyArm(ctx),
        else => error.UnsupportedObject,
    };
}

fn fits(comptime T: type, value: i64) LoadError!T {
    return std.math.cast(T, value) orelse error.RelocationOutOfRange;
}

fn applyX86_64(ctx: *loader.Apply) LoadError!void {
    const kind = enumFromInt(R_X86_64, ctx.reloc.kind) orelse {
        std.debug.print("relocatable loader: unknown x86-64 relocation type {d}\n", .{ctx.reloc.kind});
        return error.UnsupportedRelocation;
    };
    const P = ctx.placeAddress();
    const A = ctx.addendValue();
    const S = ctx.symbolAddress();
    switch (kind) {
        .NONE => {},
        .@"64" => ctx.write(u64, @bitCast(S + A)),
        .PC64 => ctx.write(u64, @bitCast(S + A - P)),
        .PC32, .PLT32 => {
            // A direct call when the target is in reach, else through a stub.
            if (std.math.cast(i32, S + A - P)) |disp| {
                ctx.write(i32, disp);
            } else {
                const stub: i64 = @intCast(try ctx.stub());
                ctx.write(i32, try fits(i32, stub + A - P));
            }
        },
        .GOTPCREL, .GOTPCRELX, .REX_GOTPCRELX => {
            const G: i64 = @intCast(try ctx.gotSlot());
            ctx.write(i32, try fits(i32, G + A - P));
        },
        .@"32" => ctx.write(u32, try fits(u32, S + A)),
        .@"32S" => ctx.write(i32, try fits(i32, S + A)),
        else => return ctx.unsupported(@tagName(kind)),
    }
}

fn applyAarch64(ctx: *loader.Apply) LoadError!void {
    const kind = enumFromInt(R_AARCH64, ctx.reloc.kind) orelse {
        std.debug.print("relocatable loader: unknown aarch64 relocation type {d}\n", .{ctx.reloc.kind});
        return error.UnsupportedRelocation;
    };
    const P = ctx.placeAddress();
    const A = ctx.addendValue();
    const S = ctx.symbolAddress();
    if (ctx.code.len < 4) return error.MalformedObject;
    const inst = ctx.code[0..4];
    switch (kind) {
        .NONE => {},
        .ABS64 => ctx.write(u64, @bitCast(S + A)),
        .ABS32 => ctx.write(u32, try fits(u32, S + A)),
        .PREL64 => ctx.write(u64, @bitCast(S + A - P)),
        .PREL32 => ctx.write(u32, @bitCast(try fits(i32, S + A - P))),
        .CALL26, .JUMP26 => {
            const disp: i28 = std.math.cast(i28, S + A - P) orelse blk: {
                const stub: i64 = @intCast(try ctx.stub());
                break :blk try fits(i28, stub + A - P);
            };
            aarch64.writeBranchImm(inst, disp);
        },
        .CONDBR19 => aarch64.writeCondBranchImm(inst, try fits(i21, S + A - P)),
        .ADR_PREL_LO21 => aarch64.writeAdrImm(inst, try fits(i21, S + A - P)),
        .ADR_PREL_PG_HI21 => aarch64.writeAdrImm(inst, aarch64.calcNumberOfPages(P, S + A) catch return error.RelocationOutOfRange),
        .ADD_ABS_LO12_NC => aarch64.writeAddImm(inst, @truncate(@as(u64, @bitCast(S + A)))),
        .LDST8_ABS_LO12_NC, .LDST16_ABS_LO12_NC, .LDST32_ABS_LO12_NC, .LDST64_ABS_LO12_NC, .LDST128_ABS_LO12_NC => {
            const scale: u4 = switch (kind) {
                .LDST8_ABS_LO12_NC => 0,
                .LDST16_ABS_LO12_NC => 1,
                .LDST32_ABS_LO12_NC => 2,
                .LDST64_ABS_LO12_NC => 3,
                .LDST128_ABS_LO12_NC => 4,
                else => unreachable,
            };
            const low: u12 = @truncate(@as(u64, @bitCast(S + A)));
            const unit: u12 = @as(u12, 1) << scale;
            if (low % unit != 0) return error.MalformedObject;
            aarch64.writeLoadStoreImm(inst, low / unit);
        },
        .ADR_GOT_PAGE => {
            const G: i64 = @intCast(try ctx.gotSlot());
            aarch64.writeAdrImm(inst, aarch64.calcNumberOfPages(P, G + A) catch return error.RelocationOutOfRange);
        },
        .LD64_GOT_LO12_NC => {
            const G: i64 = @intCast(try ctx.gotSlot());
            const low: u12 = @truncate(@as(u64, @bitCast(G + A)));
            if (low % 8 != 0) return error.MalformedObject;
            aarch64.writeLoadStoreImm(inst, low / 8);
        },
        else => return ctx.unsupported(@tagName(kind)),
    }
}

fn applyArm(ctx: *loader.Apply) LoadError!void {
    const kind = enumFromInt(R_ARM, ctx.reloc.kind) orelse {
        std.debug.print("relocatable loader: unknown 32-bit Arm relocation type {d}\n", .{ctx.reloc.kind});
        return error.UnsupportedRelocation;
    };
    if (kind == .NONE) return;
    if (ctx.code.len < 4) return error.MalformedObject;
    const field = ctx.code[0..4];
    const P = ctx.placeAddress();
    const A = ctx.addendValue();
    const T = armThumbBit(ctx);
    const S = ctx.symbolAddress() - T;
    switch (kind) {
        .NONE => unreachable, // returned above
        // A 32-bit word is computed modulo 2^32.
        .ABS32 => ctx.write(u32, @truncate(@as(u64, @bitCast((S + A) | T)))),
        .REL32 => ctx.write(u32, @truncate(@as(u64, @bitCast(((S + A) | T) - P)))),
        .CALL, .JUMP24 => {
            // A `bl` or `b` reaches 32 MiB and cannot switch to Thumb, so a
            // Thumb target or one out of reach goes through a stub, whose
            // load into pc does both.
            const direct: ?i26 = if (T == 0) std.math.cast(i26, S + A - P) else null;
            const disp: i26 = direct orelse blk: {
                const stub: i64 = @intCast(try ctx.stub());
                break :blk try fits(i26, stub + A - P);
            };
            if (@rem(disp, 4) != 0) return error.MalformedObject;
            arm.writeBranchImm(field, disp);
        },
        // The unwind tables' 31-bit distances; bit 31 is the table's own.
        .PREL31 => {
            const distance: u31 = @bitCast(try fits(i31, ((S + A) | T) - P));
            ctx.write(u32, (std.mem.readInt(u32, field, .little) & 0x8000_0000) | distance);
        },
        .MOVW_PREL_NC => arm.writeMovImm(field, @truncate(@as(u64, @bitCast(((S + A) | T) - P)))),
        .MOVT_PREL => arm.writeMovImm(field, @truncate(@as(u64, @bitCast(S + A - P)) >> 16)),
    }
}

/// AAELF32's T: 1 when the target is a Thumb function, whose address has bit
/// 0 set. The object marks its own functions `STT_FUNC`, so any other symbol
/// it defines, data included, is never Thumb, whatever its address. An address
/// the resolver returns is the host's own, with bit 0 set for Thumb code.
fn armThumbBit(ctx: *const loader.Apply) i64 {
    const thumb_capable = switch (ctx.reloc.target) {
        .section => false,
        .symbol => |index| blk: {
            const symbol = ctx.loader.parsed.symbols[index];
            break :blk symbol.kind == .undefined or symbol.function;
        },
    };
    return if (thumb_capable) ctx.symbolAddress() & 1 else 0;
}
