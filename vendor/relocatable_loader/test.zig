//! Loads small hand-assembled objects and runs them: each format is written
//! by a minimal builder here, patched by the loader, and executed on the host.

const std = @import("std");
const builtin = @import("builtin");
const loader = @import("mod.zig");
const memory = @import("memory.zig");

const testing = std.testing;

fn hostAnswer() callconv(.c) i32 {
    return 41;
}

var host_value: u32 = 1234;

const HostSymbols = struct {
    far_answer: usize = 0,

    fn resolve(raw: ?*anyopaque, name: []const u8) ?usize {
        const self: *const HostSymbols = @ptrCast(@alignCast(raw.?));
        if (std.mem.eql(u8, name, "host_answer")) return @intFromPtr(&hostAnswer);
        if (std.mem.eql(u8, name, "host_value")) return @intFromPtr(&host_value);
        if (std.mem.eql(u8, name, "far_answer") and self.far_answer != 0) return self.far_answer;
        return null;
    }

    fn resolver(self: *HostSymbols) loader.Resolver {
        return .{ .context = self, .resolve = resolve };
    }
};

fn writeLe(list: *std.ArrayList(u8), allocator: std.mem.Allocator, comptime T: type, value: T) !void {
    var buf: [@sizeOf(T)]u8 = undefined;
    std.mem.writeInt(T, &buf, value, .little);
    try list.appendSlice(allocator, &buf);
}

fn padTo(list: *std.ArrayList(u8), allocator: std.mem.Allocator, alignment: usize) !void {
    while (list.items.len % alignment != 0) try list.append(allocator, 0);
}

/// A relocatable ELF object with `.text`, `.data`, and their relocations.
/// On 32-bit Arm it is a 32-bit object with `.rel` sections: each addend is
/// already in the field it patches, and `Rela.addend` must be 0.
const ElfSpec = struct {
    const Symbol = struct { name: []const u8, section: u16, value: u64 };
    const Rela = struct { offset: u64, symbol: u32, kind: u32, addend: i64 };

    text: []const u8,
    data: []const u8 = &.{},
    /// Symbol 0 is the null symbol; these start at index 1.
    symbols: []const Symbol,
    text_relocs: []const Rela = &.{},
    data_relocs: []const Rela = &.{},

    fn build(spec: ElfSpec, allocator: std.mem.Allocator) ![]u8 {
        const machine: u16 = switch (builtin.cpu.arch) {
            .x86_64 => 62,
            .aarch64 => 183,
            .arm => return spec.build32(allocator),
            else => return error.SkipZigTest,
        };
        var out: std.ArrayList(u8) = .empty;
        errdefer out.deinit(allocator);
        // Header, filled in at the end.
        try out.appendNTimes(allocator, 0, 64);

        var strtab: std.ArrayList(u8) = .empty;
        defer strtab.deinit(allocator);
        try strtab.append(allocator, 0);
        var symtab: std.ArrayList(u8) = .empty;
        defer symtab.deinit(allocator);
        try symtab.appendNTimes(allocator, 0, 24);
        for (spec.symbols) |symbol| {
            const name_offset: u32 = @intCast(strtab.items.len);
            try strtab.appendSlice(allocator, symbol.name);
            try strtab.append(allocator, 0);
            try writeLe(&symtab, allocator, u32, name_offset);
            try symtab.append(allocator, (1 << 4) | 0); // STB_GLOBAL, STT_NOTYPE
            try symtab.append(allocator, 0);
            try writeLe(&symtab, allocator, u16, symbol.section);
            try writeLe(&symtab, allocator, u64, symbol.value);
            try writeLe(&symtab, allocator, u64, 0);
        }
        const shstrtab = "\x00.text\x00.data\x00.symtab\x00.strtab\x00.shstrtab\x00.rela.text\x00.rela.data\x00";

        const Placed = struct { offset: usize, size: usize };
        var placed: [8]Placed = undefined;
        const bodies = [_][]const u8{ &.{}, spec.text, spec.data, symtab.items, strtab.items, shstrtab };
        for (bodies, 0..) |body, i| {
            try padTo(&out, allocator, 16);
            placed[i] = .{ .offset = out.items.len, .size = body.len };
            try out.appendSlice(allocator, body);
        }
        for ([_][]const ElfSpec.Rela{ spec.text_relocs, spec.data_relocs }, 6..) |relas, i| {
            try padTo(&out, allocator, 8);
            placed[i] = .{ .offset = out.items.len, .size = relas.len * 24 };
            for (relas) |rela| {
                try writeLe(&out, allocator, u64, rela.offset);
                try writeLe(&out, allocator, u64, (@as(u64, rela.symbol) << 32) | rela.kind);
                try writeLe(&out, allocator, u64, @bitCast(rela.addend));
            }
        }

        try padTo(&out, allocator, 8);
        const shoff = out.items.len;
        const names = [_]u32{ 0, 1, 7, 13, 21, 29, 39, 50 };
        const types = [_]u32{ 0, 1, 1, 2, 3, 3, 4, 4 };
        const flags = [_]u64{ 0, 0x6, 0x3, 0, 0, 0, 0, 0 };
        const links = [_]u32{ 0, 0, 0, 4, 0, 0, 3, 3 };
        const infos = [_]u32{ 0, 0, 0, 1, 0, 0, 1, 2 };
        const entsizes = [_]u64{ 0, 0, 0, 24, 0, 0, 24, 24 };
        for (0..8) |i| {
            try writeLe(&out, allocator, u32, names[i]);
            try writeLe(&out, allocator, u32, types[i]);
            try writeLe(&out, allocator, u64, flags[i]);
            try writeLe(&out, allocator, u64, 0);
            try writeLe(&out, allocator, u64, placed[i].offset);
            try writeLe(&out, allocator, u64, placed[i].size);
            try writeLe(&out, allocator, u32, links[i]);
            try writeLe(&out, allocator, u32, infos[i]);
            try writeLe(&out, allocator, u64, if (i == 0) 0 else 16);
            try writeLe(&out, allocator, u64, entsizes[i]);
        }

        const header = out.items[0..64];
        header[0..4].* = "\x7fELF".*;
        header[4] = 2;
        header[5] = 1;
        header[6] = 1;
        std.mem.writeInt(u16, header[16..18], 1, .little); // ET_REL
        std.mem.writeInt(u16, header[18..20], machine, .little);
        std.mem.writeInt(u32, header[20..24], 1, .little);
        std.mem.writeInt(u64, header[40..48], shoff, .little);
        std.mem.writeInt(u16, header[52..54], 64, .little);
        std.mem.writeInt(u16, header[58..60], 64, .little);
        std.mem.writeInt(u16, header[60..62], 8, .little);
        std.mem.writeInt(u16, header[62..64], 5, .little);
        return out.toOwnedSlice(allocator);
    }

    /// The 32-bit Arm form of `build`: Elf32 records and `.rel` sections.
    fn build32(spec: ElfSpec, allocator: std.mem.Allocator) ![]u8 {
        var out: std.ArrayList(u8) = .empty;
        errdefer out.deinit(allocator);
        // Header, filled in at the end.
        try out.appendNTimes(allocator, 0, 52);

        var strtab: std.ArrayList(u8) = .empty;
        defer strtab.deinit(allocator);
        try strtab.append(allocator, 0);
        var symtab: std.ArrayList(u8) = .empty;
        defer symtab.deinit(allocator);
        try symtab.appendNTimes(allocator, 0, 16);
        for (spec.symbols) |symbol| {
            const name_offset: u32 = @intCast(strtab.items.len);
            try strtab.appendSlice(allocator, symbol.name);
            try strtab.append(allocator, 0);
            try writeLe(&symtab, allocator, u32, name_offset);
            try writeLe(&symtab, allocator, u32, @intCast(symbol.value));
            try writeLe(&symtab, allocator, u32, 0);
            try symtab.append(allocator, (1 << 4) | 0); // STB_GLOBAL, STT_NOTYPE
            try symtab.append(allocator, 0);
            try writeLe(&symtab, allocator, u16, symbol.section);
        }
        const shstrtab = "\x00.text\x00.data\x00.symtab\x00.strtab\x00.shstrtab\x00.rel.text\x00.rel.data\x00";

        const Placed = struct { offset: usize, size: usize };
        var placed: [8]Placed = undefined;
        const bodies = [_][]const u8{ &.{}, spec.text, spec.data, symtab.items, strtab.items, shstrtab };
        for (bodies, 0..) |body, i| {
            try padTo(&out, allocator, 16);
            placed[i] = .{ .offset = out.items.len, .size = body.len };
            try out.appendSlice(allocator, body);
        }
        for ([_][]const ElfSpec.Rela{ spec.text_relocs, spec.data_relocs }, 6..) |rels, i| {
            try padTo(&out, allocator, 4);
            placed[i] = .{ .offset = out.items.len, .size = rels.len * 8 };
            for (rels) |rel| {
                std.debug.assert(rel.addend == 0);
                try writeLe(&out, allocator, u32, @intCast(rel.offset));
                try writeLe(&out, allocator, u32, (rel.symbol << 8) | rel.kind);
            }
        }

        try padTo(&out, allocator, 4);
        const shoff = out.items.len;
        const names = [_]u32{ 0, 1, 7, 13, 21, 29, 39, 49 };
        const types = [_]u32{ 0, 1, 1, 2, 3, 3, 9, 9 };
        const flags = [_]u32{ 0, 0x6, 0x3, 0, 0, 0, 0, 0 };
        const links = [_]u32{ 0, 0, 0, 4, 0, 0, 3, 3 };
        const infos = [_]u32{ 0, 0, 0, 1, 0, 0, 1, 2 };
        const entsizes = [_]u32{ 0, 0, 0, 16, 0, 0, 8, 8 };
        for (0..8) |i| {
            try writeLe(&out, allocator, u32, names[i]);
            try writeLe(&out, allocator, u32, types[i]);
            try writeLe(&out, allocator, u32, flags[i]);
            try writeLe(&out, allocator, u32, 0);
            try writeLe(&out, allocator, u32, @intCast(placed[i].offset));
            try writeLe(&out, allocator, u32, @intCast(placed[i].size));
            try writeLe(&out, allocator, u32, links[i]);
            try writeLe(&out, allocator, u32, infos[i]);
            try writeLe(&out, allocator, u32, if (i == 0) 0 else 16);
            try writeLe(&out, allocator, u32, entsizes[i]);
        }

        const header = out.items[0..52];
        header[0..4].* = "\x7fELF".*;
        header[4] = 1; // ELFCLASS32
        header[5] = 1;
        header[6] = 1;
        std.mem.writeInt(u16, header[16..18], 1, .little); // ET_REL
        std.mem.writeInt(u16, header[18..20], 40, .little); // EM_ARM
        std.mem.writeInt(u32, header[20..24], 1, .little);
        std.mem.writeInt(u32, header[32..36], @intCast(shoff), .little);
        std.mem.writeInt(u32, header[36..40], 0x0500_0000, .little); // EABI version 5
        std.mem.writeInt(u16, header[40..42], 52, .little);
        std.mem.writeInt(u16, header[46..48], 40, .little);
        std.mem.writeInt(u16, header[48..50], 8, .little);
        std.mem.writeInt(u16, header[50..52], 5, .little);
        return out.toOwnedSlice(allocator);
    }
};

/// Little-endian bytes of A32 instruction words.
fn a32(comptime words: []const u32) []const u8 {
    const bytes = comptime blk: {
        var bytes: [words.len * 4]u8 = undefined;
        for (words, 0..) |word, i| std.mem.writeInt(u32, bytes[i * 4 ..][0..4], word, .little);
        break :blk bytes;
    };
    return &bytes;
}

const EntryFn = *const fn () callconv(.c) i32;

/// `entry` calls `host_answer` and adds one. Skips the test on a host with
/// no form of it.
fn callAndAddOneSpec() error{SkipZigTest}!ElfSpec {
    return switch (builtin.cpu.arch) {
        .x86_64 => .{
            // call rel32; add eax, 1; ret
            .text = &.{ 0xe8, 0, 0, 0, 0, 0x83, 0xc0, 0x01, 0xc3 },
            .symbols = &.{ .{ .name = "entry", .section = 1, .value = 0 }, .{ .name = "host_answer", .section = 0, .value = 0 } },
            .text_relocs = &.{.{ .offset = 1, .symbol = 2, .kind = 4, .addend = -4 }}, // R_X86_64_PLT32
        },
        .aarch64 => .{
            // stp x29, x30, [sp, #-16]!; bl; add w0, w0, #1; ldp x29, x30, [sp], #16; ret
            .text = &.{ 0xfd, 0x7b, 0xbf, 0xa9, 0, 0, 0, 0x94, 0x00, 0x04, 0x00, 0x11, 0xfd, 0x7b, 0xc1, 0xa8, 0xc0, 0x03, 0x5f, 0xd6 },
            .symbols = &.{ .{ .name = "entry", .section = 1, .value = 0 }, .{ .name = "host_answer", .section = 0, .value = 0 } },
            .text_relocs = &.{.{ .offset = 4, .symbol = 2, .kind = 283, .addend = 0 }}, // R_AARCH64_CALL26
        },
        .arm => .{
            // push {r4, lr}; bl (addend -8); add r0, r0, #1; pop {r4, pc}
            .text = a32(&.{ 0xe92d4010, 0xebfffffe, 0xe2800001, 0xe8bd8010 }),
            .symbols = &.{ .{ .name = "entry", .section = 1, .value = 0 }, .{ .name = "host_answer", .section = 0, .value = 0 } },
            .text_relocs = &.{.{ .offset = 4, .symbol = 2, .kind = 28, .addend = 0 }}, // R_ARM_CALL
        },
        else => error.SkipZigTest,
    };
}

test "a call to a resolved host function" {
    if (builtin.os.tag == .freestanding) return error.SkipZigTest;
    const allocator = testing.allocator;
    const object = try (try callAndAddOneSpec()).build(allocator);
    defer allocator.free(object);
    var host = HostSymbols{};
    var image = try loader.Image.load(allocator, object, host.resolver());
    defer image.deinit();
    const entry = image.lookup(EntryFn, "entry") orelse return error.TestUnexpectedResult;
    try testing.expectEqual(@as(i32, 42), entry());
}

test "a far call goes through a stub" {
    if (builtin.os.tag == .freestanding) return error.SkipZigTest;
    const allocator = testing.allocator;
    // Put a tiny function far away from this binary; if the address space
    // hands back something closer, the call is simply direct.
    const far_distance: usize = if (@sizeOf(usize) == 8) 1 << 33 else 1 << 30;
    const far_hint = @intFromPtr(&hostAnswer) +% far_distance;
    var far = try memory.Mapping.map(std.heap.page_size_min, far_hint +% (1 << 28));
    defer far.unmap();
    switch (builtin.cpu.arch) {
        .x86_64 => far.base[0..6].* = .{ 0xb8, 0x06, 0, 0, 0, 0xc3 }, // mov eax, 6; ret
        .aarch64 => {
            std.mem.writeInt(u32, far.base[0..4], 0x528000c0, .little); // mov w0, #6
            std.mem.writeInt(u32, far.base[4..8], 0xd65f03c0, .little); // ret
        },
        .arm => {
            std.mem.writeInt(u32, far.base[0..4], 0xe3a00006, .little); // mov r0, #6
            std.mem.writeInt(u32, far.base[4..8], 0xe12fff1e, .little); // bx lr
        },
        else => return error.SkipZigTest,
    }
    try far.protectCode(std.heap.page_size_min);

    var spec = try callAndAddOneSpec();
    spec.symbols = &.{ .{ .name = "entry", .section = 1, .value = 0 }, .{ .name = "far_answer", .section = 0, .value = 0 } };
    const object = try spec.build(allocator);
    defer allocator.free(object);
    var host = HostSymbols{ .far_answer = @intFromPtr(far.base) };
    var image = try loader.Image.load(allocator, object, host.resolver());
    defer image.deinit();
    const entry = image.lookup(EntryFn, "entry") orelse return error.TestUnexpectedResult;
    try testing.expectEqual(@as(i32, 7), entry());
}

test "a GOT-relative load of a host variable" {
    if (builtin.os.tag == .freestanding) return error.SkipZigTest;
    const allocator = testing.allocator;
    const spec: ElfSpec = switch (builtin.cpu.arch) {
        .x86_64 => .{
            // mov rax, [rip + host_value@GOTPCREL]; mov eax, [rax]; ret
            .text = &.{ 0x48, 0x8b, 0x05, 0, 0, 0, 0, 0x8b, 0x00, 0xc3 },
            .symbols = &.{ .{ .name = "entry", .section = 1, .value = 0 }, .{ .name = "host_value", .section = 0, .value = 0 } },
            .text_relocs = &.{.{ .offset = 3, .symbol = 2, .kind = 42, .addend = -4 }}, // R_X86_64_REX_GOTPCRELX
        },
        .aarch64 => .{
            // adrp x8, :got:host_value; ldr x8, [x8, :got_lo12:host_value]; ldr w0, [x8]; ret
            .text = &.{ 0x08, 0x00, 0x00, 0x90, 0x08, 0x01, 0x40, 0xf9, 0x00, 0x01, 0x40, 0xb9, 0xc0, 0x03, 0x5f, 0xd6 },
            .symbols = &.{ .{ .name = "entry", .section = 1, .value = 0 }, .{ .name = "host_value", .section = 0, .value = 0 } },
            .text_relocs = &.{
                .{ .offset = 0, .symbol = 2, .kind = 311, .addend = 0 }, // R_AARCH64_ADR_GOT_PAGE
                .{ .offset = 4, .symbol = 2, .kind = 312, .addend = 0 }, // R_AARCH64_LD64_GOT_LO12_NC
            },
        },
        else => return error.SkipZigTest,
    };
    const object = try spec.build(allocator);
    defer allocator.free(object);
    var host = HostSymbols{};
    var image = try loader.Image.load(allocator, object, host.resolver());
    defer image.deinit();
    const entry = image.lookup(EntryFn, "entry") orelse return error.TestUnexpectedResult;
    host_value = 5678;
    try testing.expectEqual(@as(i32, 5678), entry());
}

test "data holds an absolute pointer to code and code reads data" {
    if (builtin.os.tag == .freestanding) return error.SkipZigTest;
    const allocator = testing.allocator;
    const spec: ElfSpec = switch (builtin.cpu.arch) {
        .x86_64 => .{
            // mov eax, [rip + value]; ret     (value lives in .data at offset 8)
            .text = &.{ 0x8b, 0x05, 0, 0, 0, 0, 0xc3 },
            .data = &.{ 0, 0, 0, 0, 0, 0, 0, 0, 0x2a, 0, 0, 0 },
            .symbols = &.{ .{ .name = "entry", .section = 1, .value = 0 }, .{ .name = "value", .section = 2, .value = 8 }, .{ .name = "pointer", .section = 2, .value = 0 } },
            .text_relocs = &.{.{ .offset = 2, .symbol = 2, .kind = 2, .addend = -4 }}, // R_X86_64_PC32
            .data_relocs = &.{.{ .offset = 0, .symbol = 1, .kind = 1, .addend = 0 }}, // R_X86_64_64
        },
        .aarch64 => .{
            // adrp x8, value; ldr w0, [x8, :lo12:value]; ret
            .text = &.{ 0x08, 0x00, 0x00, 0x90, 0x00, 0x01, 0x40, 0xb9, 0xc0, 0x03, 0x5f, 0xd6 },
            .data = &.{ 0, 0, 0, 0, 0, 0, 0, 0, 0x2a, 0, 0, 0 },
            .symbols = &.{ .{ .name = "entry", .section = 1, .value = 0 }, .{ .name = "value", .section = 2, .value = 8 }, .{ .name = "pointer", .section = 2, .value = 0 } },
            .text_relocs = &.{
                .{ .offset = 0, .symbol = 2, .kind = 275, .addend = 0 }, // R_AARCH64_ADR_PREL_PG_HI21
                .{ .offset = 4, .symbol = 2, .kind = 285, .addend = 0 }, // R_AARCH64_LDST32_ABS_LO12_NC
            },
            .data_relocs = &.{.{ .offset = 0, .symbol = 1, .kind = 257, .addend = 0 }}, // R_AARCH64_ABS64
        },
        .arm => .{
            // movw r0, #0xfff0; movt r0, #0xfff4; add r0, pc, r0; ldr r0, [r0]; bx lr
            // The immediates hold the addends -16 and -12: pc reads as the
            // add's address + 8, which is the movw's address + 16.
            .text = a32(&.{ 0xe30f0ff0, 0xe34f0ff4, 0xe08f0000, 0xe5900000, 0xe12fff1e }),
            .data = &.{ 0, 0, 0, 0, 0, 0, 0, 0, 0x2a, 0, 0, 0 },
            .symbols = &.{ .{ .name = "entry", .section = 1, .value = 0 }, .{ .name = "value", .section = 2, .value = 8 }, .{ .name = "pointer", .section = 2, .value = 0 } },
            .text_relocs = &.{
                .{ .offset = 0, .symbol = 2, .kind = 45, .addend = 0 }, // R_ARM_MOVW_PREL_NC
                .{ .offset = 4, .symbol = 2, .kind = 46, .addend = 0 }, // R_ARM_MOVT_PREL
            },
            .data_relocs = &.{.{ .offset = 0, .symbol = 1, .kind = 2, .addend = 0 }}, // R_ARM_ABS32
        },
        else => return error.SkipZigTest,
    };
    const object = try spec.build(allocator);
    defer allocator.free(object);
    var host = HostSymbols{};
    var image = try loader.Image.load(allocator, object, host.resolver());
    defer image.deinit();
    const entry = image.lookup(EntryFn, "entry") orelse return error.TestUnexpectedResult;
    try testing.expectEqual(@as(i32, 42), entry());
    const pointer = image.lookup(*const usize, "pointer") orelse return error.TestUnexpectedResult;
    try testing.expectEqual(@intFromPtr(entry), pointer.*);
}

test "an undefined symbol nothing resolves is an error naming it" {
    if (builtin.os.tag == .freestanding) return error.SkipZigTest;
    const allocator = testing.allocator;
    var spec = try callAndAddOneSpec();
    spec.symbols = &.{ .{ .name = "entry", .section = 1, .value = 0 }, .{ .name = "nobody_defines_this", .section = 0, .value = 0 } };
    const object = try spec.build(allocator);
    defer allocator.free(object);
    var host = HostSymbols{};
    try testing.expectError(error.UndefinedSymbol, loader.Image.load(allocator, object, host.resolver()));
}

test "a 32-bit Arm call to a Thumb function goes through a stub" {
    if (builtin.cpu.arch != .arm or builtin.os.tag != .linux) return error.SkipZigTest;
    const allocator = testing.allocator;
    // A `bl` cannot switch to Thumb, so whatever the distance, the call
    // must go through the stub, whose load into pc does.
    var thumb = try memory.Mapping.map(std.heap.page_size_min, 0);
    defer thumb.unmap();
    std.mem.writeInt(u16, thumb.base[0..2], 0x2006, .little); // movs r0, #6
    std.mem.writeInt(u16, thumb.base[2..4], 0x4770, .little); // bx lr
    try thumb.protectCode(std.heap.page_size_min);

    var spec = try callAndAddOneSpec();
    spec.symbols = &.{ .{ .name = "entry", .section = 1, .value = 0 }, .{ .name = "far_answer", .section = 0, .value = 0 } };
    const object = try spec.build(allocator);
    defer allocator.free(object);
    var host = HostSymbols{ .far_answer = @intFromPtr(thumb.base) | 1 };
    var image = try loader.Image.load(allocator, object, host.resolver());
    defer image.deinit();
    const entry = image.lookup(EntryFn, "entry") orelse return error.TestUnexpectedResult;
    try testing.expectEqual(@as(i32, 7), entry());
}

test "a 32-bit Arm tail branch to a host function" {
    if (builtin.cpu.arch != .arm or builtin.os.tag != .linux) return error.SkipZigTest;
    const allocator = testing.allocator;
    const spec: ElfSpec = .{
        // b host_answer (addend -8)
        .text = a32(&.{0xeafffffe}),
        .symbols = &.{ .{ .name = "entry", .section = 1, .value = 0 }, .{ .name = "host_answer", .section = 0, .value = 0 } },
        .text_relocs = &.{.{ .offset = 0, .symbol = 2, .kind = 29, .addend = 0 }}, // R_ARM_JUMP24
    };
    const object = try spec.build(allocator);
    defer allocator.free(object);
    var host = HostSymbols{};
    var image = try loader.Image.load(allocator, object, host.resolver());
    defer image.deinit();
    const entry = image.lookup(EntryFn, "entry") orelse return error.TestUnexpectedResult;
    try testing.expectEqual(@as(i32, 41), entry());
}

/// Loads a 32-bit Arm object whose `.data` words are patched by `R_ARM_ABS32`
/// and nothing else, so any host can load it, and returns whether the word
/// at `offset` holds the low 32 bits of `symbol`'s address plus `addend`.
fn armAbs32Holds(data: []const u8, symbols: []const ElfSpec.Symbol, data_relocs: []const ElfSpec.Rela, offset: usize, symbol: []const u8, addend: u32) !bool {
    const allocator = testing.allocator;
    const spec: ElfSpec = .{
        .text = a32(&.{0xe12fff1e}), // bx lr
        .data = data,
        .symbols = symbols,
        .data_relocs = data_relocs,
    };
    const object = try spec.build32(allocator);
    defer allocator.free(object);
    var host = HostSymbols{};
    var image = try loader.Image.load(allocator, object, host.resolver());
    defer image.deinit();
    const data_base = image.lookupAddress("base") orelse return error.TestUnexpectedResult;
    const target = image.lookupAddress(symbol) orelse return error.TestUnexpectedResult;
    const word = std.mem.readInt(u32, @as(*const [4]u8, @ptrFromInt(data_base + offset)), .little);
    return word == @as(u32, @truncate(target)) +% addend;
}

test "a 32-bit Arm ABS32 keeps the addend held in its field" {
    if (builtin.os.tag == .freestanding) return error.SkipZigTest;
    // The word at 0 holds the addend 8, so it ends up pointing at `value`.
    try testing.expect(try armAbs32Holds(
        &.{ 8, 0, 0, 0, 0, 0, 0, 0, 0x2a, 0, 0, 0 },
        &.{ .{ .name = "entry", .section = 1, .value = 0 }, .{ .name = "base", .section = 2, .value = 0 }, .{ .name = "value", .section = 2, .value = 8 } },
        &.{.{ .offset = 0, .symbol = 2, .kind = 2, .addend = 0 }}, // R_ARM_ABS32
        0,
        "value",
        0,
    ));
}

test "a 32-bit Arm REL32 holds the distance from its field, as in .eh_frame" {
    if (builtin.os.tag == .freestanding) return error.SkipZigTest;
    const allocator = testing.allocator;
    // The word at 4 holds the addend 8, so it ends up 8 - 4 from `base`.
    const spec: ElfSpec = .{
        .text = a32(&.{0xe12fff1e}), // bx lr
        .data = &.{ 0, 0, 0, 0, 8, 0, 0, 0 },
        .symbols = &.{ .{ .name = "entry", .section = 1, .value = 0 }, .{ .name = "base", .section = 2, .value = 0 } },
        .data_relocs = &.{.{ .offset = 4, .symbol = 2, .kind = 3, .addend = 0 }}, // R_ARM_REL32
    };
    const object = try spec.build32(allocator);
    defer allocator.free(object);
    var host = HostSymbols{};
    var image = try loader.Image.load(allocator, object, host.resolver());
    defer image.deinit();
    const data_base = image.lookupAddress("base") orelse return error.TestUnexpectedResult;
    try testing.expectEqual(@as(u32, 4), std.mem.readInt(u32, @as(*const [4]u8, @ptrFromInt(data_base + 4)), .little));
}

test "a 32-bit Arm ABS32 to a data symbol at an odd address keeps bit 0" {
    if (builtin.os.tag == .freestanding) return error.SkipZigTest;
    // `odd` is byte data at offset 5, so its address is odd, but it is not
    // a Thumb function: T is 0 and the address is used whole.
    try testing.expect(try armAbs32Holds(
        &.{ 0, 0, 0, 0, 0, 0x2a, 0, 0, 1, 0, 0, 0 },
        &.{ .{ .name = "entry", .section = 1, .value = 0 }, .{ .name = "base", .section = 2, .value = 0 }, .{ .name = "odd", .section = 2, .value = 5 } },
        &.{.{ .offset = 8, .symbol = 3, .kind = 2, .addend = 0 }}, // R_ARM_ABS32
        8,
        "odd",
        1,
    ));
}

test "a 32-bit Arm PREL31 writes 31 bits of distance and keeps the table's top bit" {
    if (builtin.os.tag == .freestanding) return error.SkipZigTest;
    const allocator = testing.allocator;
    const spec: ElfSpec = .{
        .text = a32(&.{ 0xe12fff1e, 0xe12fff1e }), // bx lr; bx lr
        // Addend 4 with bit 31 clear, then addend -4 with it set.
        .data = a32(&.{ 0x0000_0004, 0xffff_fffc }),
        .symbols = &.{ .{ .name = "entry", .section = 1, .value = 0 }, .{ .name = "base", .section = 2, .value = 0 } },
        .data_relocs = &.{
            .{ .offset = 0, .symbol = 1, .kind = 42, .addend = 0 }, // R_ARM_PREL31
            .{ .offset = 4, .symbol = 2, .kind = 42, .addend = 0 },
        },
    };
    const object = try spec.build32(allocator);
    defer allocator.free(object);
    var host = HostSymbols{};
    var image = try loader.Image.load(allocator, object, host.resolver());
    defer image.deinit();
    const entry = image.lookupAddress("entry") orelse return error.TestUnexpectedResult;
    const data = image.lookupAddress("base") orelse return error.TestUnexpectedResult;
    const words: *const [2]u32 = @ptrFromInt(data);
    const to_code: u32 = @truncate(entry +% 4 -% data);
    try testing.expectEqual(to_code & 0x7fff_ffff, words[0]);
    // base - 4, seen from the word at base + 4.
    try testing.expectEqual(@as(u32, @bitCast(@as(i32, -8))), words[1]);
}

test "32-bit Arm objects with the wrong class, machine or relocation sections are rejected on every host" {
    const allocator = testing.allocator;
    const spec: ElfSpec = .{
        // bl host_answer (addend -8)
        .text = a32(&.{0xebfffffe}),
        .symbols = &.{ .{ .name = "entry", .section = 1, .value = 0 }, .{ .name = "host_answer", .section = 0, .value = 0 } },
        .text_relocs = &.{.{ .offset = 0, .symbol = 2, .kind = 28, .addend = 0 }}, // R_ARM_CALL
    };
    const good = try spec.build32(allocator);
    defer allocator.free(good);
    const shoff = std.mem.readInt(u32, good[32..36], .little);
    // Section 6 is `.rel.text`; its header's type is at +4 and its file
    // offset at +16.
    const rel_text_header = shoff + 6 * 40;
    const rel_text = std.mem.readInt(u32, good[rel_text_header + 16 ..][0..4], .little);

    const Edit = enum { none, class64, machine_x86_64, machine_aarch64, rela_section, short_class64_header, reloc_past_section };
    const cases = [_]struct { edit: Edit, expected: ?loader.LoadError }{
        .{ .edit = .none, .expected = null },
        .{ .edit = .class64, .expected = error.UnsupportedObject },
        .{ .edit = .machine_x86_64, .expected = error.UnsupportedObject },
        .{ .edit = .machine_aarch64, .expected = error.UnsupportedObject },
        .{ .edit = .rela_section, .expected = error.UnsupportedObject },
        .{ .edit = .short_class64_header, .expected = error.MalformedObject },
        .{ .edit = .reloc_past_section, .expected = error.MalformedObject },
    };
    for (cases) |case| {
        const object = try allocator.dupe(u8, good);
        defer allocator.free(object);
        var bytes: []u8 = object;
        switch (case.edit) {
            .none => {},
            .class64 => bytes[4] = 2,
            .machine_x86_64 => std.mem.writeInt(u16, bytes[18..20], 62, .little),
            .machine_aarch64 => std.mem.writeInt(u16, bytes[18..20], 183, .little),
            .rela_section => std.mem.writeInt(u32, bytes[rel_text_header + 4 ..][0..4], 4, .little), // SHT_RELA
            .short_class64_header => {
                bytes[4] = 2;
                bytes = bytes[0..60];
            },
            // `.text` is one word, so a field at offset 4 lies past its end.
            .reloc_past_section => std.mem.writeInt(u32, bytes[rel_text..][0..4], 4, .little),
        }
        var arena = std.heap.ArenaAllocator.init(allocator);
        defer arena.deinit();
        if (case.expected) |expected| {
            try testing.expectError(expected, loader.parse(arena.allocator(), bytes));
        } else {
            _ = try loader.parse(arena.allocator(), bytes);
        }
    }
}

/// A minimal x64 COFF object: one `.text` section whose function calls
/// `host_answer` and adds one.
fn buildCoffObject(allocator: std.mem.Allocator) ![]u8 {
    var out: std.ArrayList(u8) = .empty;
    errdefer out.deinit(allocator);
    const text = [_]u8{ 0xe8, 0, 0, 0, 0, 0x83, 0xc0, 0x01, 0xc3 };
    const text_offset: u32 = 20 + 40;
    const reloc_offset: u32 = text_offset + text.len;
    const symtab_offset: u32 = reloc_offset + 10;
    // File header
    try writeLe(&out, allocator, u16, 0x8664);
    try writeLe(&out, allocator, u16, 1);
    try writeLe(&out, allocator, u32, 0);
    try writeLe(&out, allocator, u32, symtab_offset);
    try writeLe(&out, allocator, u32, 2);
    try writeLe(&out, allocator, u16, 0);
    try writeLe(&out, allocator, u16, 0);
    // Section header: .text
    try out.appendSlice(allocator, ".text\x00\x00\x00");
    try writeLe(&out, allocator, u32, 0);
    try writeLe(&out, allocator, u32, 0);
    try writeLe(&out, allocator, u32, text.len);
    try writeLe(&out, allocator, u32, text_offset);
    try writeLe(&out, allocator, u32, reloc_offset);
    try writeLe(&out, allocator, u32, 0);
    try writeLe(&out, allocator, u16, 1);
    try writeLe(&out, allocator, u16, 0);
    try writeLe(&out, allocator, u32, 0x60500020); // code | execute | read | align 16
    try out.appendSlice(allocator, &text);
    // Relocation: REL32 at offset 1 against symbol 1
    try writeLe(&out, allocator, u32, 1);
    try writeLe(&out, allocator, u32, 1);
    try writeLe(&out, allocator, u16, 4);
    // Symbols: entry (section 1), host_answer (undefined)
    try out.appendSlice(allocator, "entry\x00\x00\x00");
    try writeLe(&out, allocator, u32, 0);
    try writeLe(&out, allocator, u16, 1);
    try writeLe(&out, allocator, u16, 0x20);
    try out.append(allocator, 2);
    try out.append(allocator, 0);
    try out.appendSlice(allocator, "host_ans");
    try writeLe(&out, allocator, u32, 0);
    try writeLe(&out, allocator, u16, 0);
    try writeLe(&out, allocator, u16, 0x20);
    try out.append(allocator, 2);
    try out.append(allocator, 0);
    // The second name needs the string table: rewrite it as a long name.
    const second = out.items[symtab_offset + 18 ..][0..8];
    @memset(second, 0);
    std.mem.writeInt(u32, second[4..8], 4, .little);
    try writeLe(&out, allocator, u32, 4 + "host_answer".len + 1);
    try out.appendSlice(allocator, "host_answer\x00");
    return out.toOwnedSlice(allocator);
}

test "a COFF object's call is bound and run" {
    if (builtin.cpu.arch != .x86_64 or builtin.os.tag == .freestanding) return error.SkipZigTest;
    const allocator = testing.allocator;
    const object = try buildCoffObject(allocator);
    defer allocator.free(object);
    var host = HostSymbols{};
    var image = try loader.Image.load(allocator, object, host.resolver());
    defer image.deinit();
    const entry = image.lookup(EntryFn, "entry") orelse return error.TestUnexpectedResult;
    try testing.expectEqual(@as(i32, 42), entry());
}

/// A minimal ARM64 COFF object whose function reads a word eight bytes into
/// `.data`, addressing it as `base + 8` with the offset kept in both the ADRP
/// and the LDR immediates, as LLVM emits it.
fn buildArm64CoffDataReadObject(allocator: std.mem.Allocator) ![]u8 {
    var out: std.ArrayList(u8) = .empty;
    errdefer out.deinit(allocator);
    // adrp x8, base+8; ldr w0, [x8, :lo12:base+8]; ret
    const text = [_]u8{ 0x48, 0x00, 0x00, 0x90, 0x00, 0x09, 0x40, 0xb9, 0xc0, 0x03, 0x5f, 0xd6 };
    const data = [_]u8{ 0, 0, 0, 0, 0, 0, 0, 0, 0x2a, 0, 0, 0 };
    const text_offset: u32 = 20 + 2 * 40;
    const data_offset: u32 = text_offset + text.len;
    const reloc_offset: u32 = data_offset + data.len;
    const symtab_offset: u32 = reloc_offset + 2 * 10;
    // File header
    try writeLe(&out, allocator, u16, 0xaa64);
    try writeLe(&out, allocator, u16, 2);
    try writeLe(&out, allocator, u32, 0);
    try writeLe(&out, allocator, u32, symtab_offset);
    try writeLe(&out, allocator, u32, 2);
    try writeLe(&out, allocator, u16, 0);
    try writeLe(&out, allocator, u16, 0);
    // Section header: .text
    try out.appendSlice(allocator, ".text\x00\x00\x00");
    try writeLe(&out, allocator, u32, 0);
    try writeLe(&out, allocator, u32, 0);
    try writeLe(&out, allocator, u32, text.len);
    try writeLe(&out, allocator, u32, text_offset);
    try writeLe(&out, allocator, u32, reloc_offset);
    try writeLe(&out, allocator, u32, 0);
    try writeLe(&out, allocator, u16, 2);
    try writeLe(&out, allocator, u16, 0);
    try writeLe(&out, allocator, u32, 0x60500020); // code | execute | read | align 16
    // Section header: .data
    try out.appendSlice(allocator, ".data\x00\x00\x00");
    try writeLe(&out, allocator, u32, 0);
    try writeLe(&out, allocator, u32, 0);
    try writeLe(&out, allocator, u32, data.len);
    try writeLe(&out, allocator, u32, data_offset);
    try writeLe(&out, allocator, u32, 0);
    try writeLe(&out, allocator, u32, 0);
    try writeLe(&out, allocator, u16, 0);
    try writeLe(&out, allocator, u16, 0);
    try writeLe(&out, allocator, u32, 0xc0300040); // initialized data | read | write | align 4
    try out.appendSlice(allocator, &text);
    try out.appendSlice(allocator, &data);
    // Relocations against symbol 1 (`base`): PAGEBASE_REL21 at 0, PAGEOFFSET_12L at 4
    try writeLe(&out, allocator, u32, 0);
    try writeLe(&out, allocator, u32, 1);
    try writeLe(&out, allocator, u16, 4);
    try writeLe(&out, allocator, u32, 4);
    try writeLe(&out, allocator, u32, 1);
    try writeLe(&out, allocator, u16, 7);
    // Symbols: entry (section 1), base (section 2)
    try out.appendSlice(allocator, "entry\x00\x00\x00");
    try writeLe(&out, allocator, u32, 0);
    try writeLe(&out, allocator, u16, 1);
    try writeLe(&out, allocator, u16, 0x20);
    try out.append(allocator, 2);
    try out.append(allocator, 0);
    try out.appendSlice(allocator, "base\x00\x00\x00\x00");
    try writeLe(&out, allocator, u32, 0);
    try writeLe(&out, allocator, u16, 2);
    try writeLe(&out, allocator, u16, 0);
    try out.append(allocator, 2);
    try out.append(allocator, 0);
    // Empty string table
    try writeLe(&out, allocator, u32, 4);
    return out.toOwnedSlice(allocator);
}

test "an ARM64 COFF page reference keeps its byte offset into the target" {
    if (builtin.cpu.arch != .aarch64 or builtin.os.tag == .freestanding) return error.SkipZigTest;
    const allocator = testing.allocator;
    const object = try buildArm64CoffDataReadObject(allocator);
    defer allocator.free(object);
    var host = HostSymbols{};
    var image = try loader.Image.load(allocator, object, host.resolver());
    defer image.deinit();
    const entry = image.lookup(EntryFn, "entry") orelse return error.TestUnexpectedResult;
    try testing.expectEqual(@as(i32, 42), entry());
}

/// A minimal x86-64 Mach-O object with the same function.
fn buildMachOObject(allocator: std.mem.Allocator) ![]u8 {
    var out: std.ArrayList(u8) = .empty;
    errdefer out.deinit(allocator);
    const text = [_]u8{ 0xe8, 0, 0, 0, 0, 0x83, 0xc0, 0x01, 0xc3 };
    const header_size: u32 = 32;
    const segment_size: u32 = 72 + 80;
    const symtab_cmd_size: u32 = 24;
    const text_offset: u32 = header_size + segment_size + symtab_cmd_size;
    const reloc_offset: u32 = text_offset + text.len;
    const symoff: u32 = reloc_offset + 8;
    const stroff: u32 = symoff + 2 * 16;
    const strtab = "\x00_entry\x00_host_answer\x00";
    // Header
    try writeLe(&out, allocator, u32, 0xfeedfacf);
    try writeLe(&out, allocator, u32, 0x01000007);
    try writeLe(&out, allocator, u32, 3);
    try writeLe(&out, allocator, u32, 1);
    try writeLe(&out, allocator, u32, 2);
    try writeLe(&out, allocator, u32, segment_size + symtab_cmd_size);
    try writeLe(&out, allocator, u32, 0);
    try writeLe(&out, allocator, u32, 0);
    // LC_SEGMENT_64 with one section
    try writeLe(&out, allocator, u32, 0x19);
    try writeLe(&out, allocator, u32, segment_size);
    try out.appendSlice(allocator, &@as([16]u8, @splat('\x00')));
    try writeLe(&out, allocator, u64, 0);
    try writeLe(&out, allocator, u64, text.len);
    try writeLe(&out, allocator, u64, text_offset);
    try writeLe(&out, allocator, u64, text.len);
    try writeLe(&out, allocator, u32, 7);
    try writeLe(&out, allocator, u32, 7);
    try writeLe(&out, allocator, u32, 1);
    try writeLe(&out, allocator, u32, 0);
    try out.appendSlice(allocator, "__text\x00\x00\x00\x00\x00\x00\x00\x00\x00\x00");
    try out.appendSlice(allocator, "__TEXT\x00\x00\x00\x00\x00\x00\x00\x00\x00\x00");
    try writeLe(&out, allocator, u64, 0);
    try writeLe(&out, allocator, u64, text.len);
    try writeLe(&out, allocator, u32, text_offset);
    try writeLe(&out, allocator, u32, 4);
    try writeLe(&out, allocator, u32, reloc_offset);
    try writeLe(&out, allocator, u32, 1);
    try writeLe(&out, allocator, u32, 0x80000400);
    try writeLe(&out, allocator, u32, 0);
    try writeLe(&out, allocator, u32, 0);
    try writeLe(&out, allocator, u32, 0);
    // LC_SYMTAB
    try writeLe(&out, allocator, u32, 0x2);
    try writeLe(&out, allocator, u32, symtab_cmd_size);
    try writeLe(&out, allocator, u32, symoff);
    try writeLe(&out, allocator, u32, 2);
    try writeLe(&out, allocator, u32, stroff);
    try writeLe(&out, allocator, u32, strtab.len);
    try out.appendSlice(allocator, &text);
    // Relocation: X86_64_RELOC_BRANCH, pcrel, length 2, extern, symbol 1, at offset 1
    try writeLe(&out, allocator, u32, 1);
    try writeLe(&out, allocator, u32, 1 | (1 << 24) | (2 << 25) | (1 << 27) | (2 << 28));
    // Symbols
    try writeLe(&out, allocator, u32, 1); // _entry
    try out.append(allocator, 0x0f); // N_SECT | N_EXT
    try out.append(allocator, 1);
    try writeLe(&out, allocator, u16, 0);
    try writeLe(&out, allocator, u64, 0);
    try writeLe(&out, allocator, u32, 8); // _host_answer
    try out.append(allocator, 0x01); // N_UNDF | N_EXT
    try out.append(allocator, 0);
    try writeLe(&out, allocator, u16, 0);
    try writeLe(&out, allocator, u64, 0);
    try out.appendSlice(allocator, strtab);
    return out.toOwnedSlice(allocator);
}

test "a Mach-O object's call is bound and run" {
    if (builtin.cpu.arch != .x86_64 or builtin.os.tag == .freestanding) return error.SkipZigTest;
    const allocator = testing.allocator;
    const object = try buildMachOObject(allocator);
    defer allocator.free(object);
    var host = HostSymbols{};
    var image = try loader.Image.load(allocator, object, host.resolver());
    defer image.deinit();
    const entry = image.lookup(EntryFn, "entry") orelse return error.TestUnexpectedResult;
    try testing.expectEqual(@as(i32, 42), entry());
}
