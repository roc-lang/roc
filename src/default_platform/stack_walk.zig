//! Walks the native stack of a running Linux program through its unwind
//! tables (design.md "Unwind Tables").
//!
//! Every function linked into a default-platform program has a record in the
//! executable's `.eh_frame` that is exact at each of its instructions, so the
//! walk visits every frame, whether or not its function keeps a frame pointer
//! and wherever in the function it stopped. On 32-bit Arm, LLVM writes
//! `.ARM.exidx` instead, so a walk there ends at the first function LLVM
//! compiled.

const std = @import("std");
const builtin = @import("builtin");
const eh_frame = @import("eh_frame");
const elf = std.elf;

/// The instruction set, which has the name of its CPU architecture on every
/// architecture but Arm.
const isa: eh_frame.Isa = if (builtin.cpu.arch == .arm) .arm32 else @field(eh_frame.Isa, @tagName(builtin.cpu.arch));

/// The registers of one frame, by DWARF register number.
pub const Registers = struct {
    /// The address of the instruction the frame is at.
    pc: usize,
    values: [register_count]usize,
    /// Which `values` are known.
    known: std.StaticBitSet(register_count),

    const register_count = 33;

    /// No register known.
    pub const none: Registers = .{ .pc = 0, .values = @splat(0), .known = .empty };

    /// Record the value of `register`.
    pub fn set(self: *Registers, register: u64, value: usize) void {
        self.values[@intCast(register)] = value;
        self.known.set(@intCast(register));
    }

    fn get(self: *const Registers, register: u64) ?usize {
        if (register >= register_count or !self.known.isSet(@intCast(register))) return null;
        return self.values[@intCast(register)];
    }

    /// The stack pointer, when it is known.
    pub fn stackPointer(self: *const Registers) ?usize {
        return self.get(isa.sp());
    }

    /// The registers of the function this is inlined into, at this point.
    pub inline fn current() Registers {
        var registers: Registers = .none;
        // The frame pointer is read first: an output may be allocated to it.
        switch (isa) {
            .arm32 => {
                var fp: usize = undefined;
                var lr: usize = undefined;
                var sp: usize = undefined;
                var pc: usize = undefined;
                // PC reads as the address of the instruction 8 bytes on.
                asm volatile (
                    \\mov %[fp], r11
                    \\mov %[lr], lr
                    \\mov %[sp], sp
                    \\sub %[pc], pc, #8
                    : [fp] "=&r" (fp),
                      [lr] "=&r" (lr),
                      [sp] "=&r" (sp),
                      [pc] "=&r" (pc),
                );
                registers.pc = pc;
                registers.set(isa.fp(), fp);
                registers.set(isa.returnAddressColumn(), lr);
                registers.set(isa.sp(), sp);
            },
            .x86_64 => {
                var fp: usize = undefined;
                var sp: usize = undefined;
                var pc: usize = undefined;
                asm volatile (
                    \\movq %%rbp, %[fp]
                    \\movq %%rsp, %[sp]
                    \\leaq 0(%%rip), %[pc]
                    : [fp] "=&r" (fp),
                      [sp] "=&r" (sp),
                      [pc] "=&r" (pc),
                );
                registers.pc = pc;
                registers.set(isa.fp(), fp);
                registers.set(isa.sp(), sp);
            },
            .aarch64 => {
                var fp: usize = undefined;
                var lr: usize = undefined;
                var sp: usize = undefined;
                var pc: usize = undefined;
                asm volatile (
                    \\mov %[fp], x29
                    \\mov %[lr], x30
                    \\mov %[sp], sp
                    \\adr %[pc], .
                    : [fp] "=&r" (fp),
                      [lr] "=&r" (lr),
                      [sp] "=&r" (sp),
                      [pc] "=&r" (pc),
                );
                registers.pc = pc;
                registers.set(isa.fp(), fp);
                registers.set(isa.returnAddressColumn(), lr);
                registers.set(isa.sp(), sp);
            },
        }
        return registers;
    }
};

/// A walk of the stack from an inner frame outward.
pub const Walk = struct {
    index: Index,
    registers: Registers,
    /// Whether the frame is waiting for a call to return, so its `pc` is the
    /// instruction after that call.
    in_call: bool = false,

    /// A walk that starts at the frame `registers` describes, or null when
    /// the executable has no index of its unwind tables.
    pub fn init(registers: Registers) ?Walk {
        return .{ .index = Index.ofExecutable() orelse return null, .registers = registers };
    }

    /// An address in the instruction the frame is executing. A call can be
    /// the last instruction of its function, so the address after it may
    /// belong to another function.
    pub fn codeAddress(self: *const Walk) usize {
        return self.registers.pc - @intFromBool(self.in_call);
    }

    /// Move to the calling frame. Returns whether there is one: the process
    /// entry point's record says it has no caller.
    pub fn moveToCaller(self: *Walk) bool {
        const row = self.index.rowAt(self.codeAddress()) orelse return false;
        const frame = self.registers;
        const cfa_base = frame.get(row.cfa_reg) orelse return false;
        const cfa_place = cfa_base +% @as(usize, @bitCast(@as(isize, @intCast(row.cfa_offset))));
        const cfa = if (row.cfa_stored) @as(*const usize, @ptrFromInt(cfa_place)).* else cfa_place;

        var caller = frame;
        for (row.regs, 0..) |rule, register| switch (rule) {
            .same => {},
            .at_cfa => |offset| {
                const saved: *const usize = @ptrFromInt(cfa +% @as(usize, @bitCast(@as(isize, offset))));
                caller.set(register, saved.*);
            },
            .at_reg => |place| if (frame.get(place.reg)) |base| {
                const saved: *const usize = @ptrFromInt(base +% @as(usize, @bitCast(@as(isize, place.offset))));
                caller.set(register, saved.*);
            } else caller.known.unset(register),
            .reg => |other| if (frame.get(other)) |value| caller.set(register, value) else caller.known.unset(register),
        };
        caller.known = caller.known.differenceWith(row.lost);
        caller.set(isa.sp(), cfa);
        caller.pc = caller.get(isa.returnAddressColumn()) orelse return false;
        self.registers = caller;
        self.in_call = true;
        return true;
    }
};

/// The executable's `.eh_frame_hdr`: its functions' unwind records in address
/// order.
const Index = struct {
    header: *align(4) const Header,

    /// The form LLD writes, and the fast dev link after it.
    const Header = extern struct {
        version: u8,
        eh_frame_encoding: u8,
        count_encoding: u8,
        table_encoding: u8,
        /// The address of `.eh_frame`, relative to this field.
        eh_frame: i32,
        count: u32,

        /// `DW_EH_PE_pcrel | DW_EH_PE_sdata4`, `DW_EH_PE_udata4` and
        /// `DW_EH_PE_datarel | DW_EH_PE_sdata4`.
        const encodings = [3]u8{ 0x1b, 0x03, 0x3b };
    };

    /// A function's address and its record's, relative to the header.
    const Entry = extern struct { code: i32, record: i32 };

    fn ofExecutable() ?Index {
        const image = @extern(*const elf.ElfN.Ehdr, .{ .name = "__ehdr_start", .visibility = .hidden });
        const base = @intFromPtr(image);
        const segments = @as([*]const elf.ElfN.Phdr, @ptrFromInt(base + image.phoff))[0..image.phnum];
        var load_offset: usize = 0;
        for (segments) |segment| {
            // The ELF header is the first byte of the file.
            if (segment.type == .LOAD and segment.offset == 0) load_offset = base -% segment.vaddr;
        }
        for (segments) |segment| {
            if (segment.type != elf.PT.GNU_EH_FRAME) continue;
            const header: *align(4) const Header = @ptrFromInt(load_offset +% segment.vaddr);
            std.debug.assert(header.version == 1);
            std.debug.assert(std.mem.eql(u8, &.{ header.eh_frame_encoding, header.count_encoding, header.table_encoding }, &Header.encodings));
            return .{ .header = header };
        }
        return null;
    }

    fn address(self: Index, relative: i32) usize {
        return @intFromPtr(self.header) +% @as(usize, @bitCast(@as(isize, relative)));
    }

    /// How to find the calling frame's registers from the instruction at
    /// `code`, or null when no function's record covers it.
    fn rowAt(self: Index, code: usize) ?eh_frame.Row {
        const entries = @as([*]const Entry, @ptrFromInt(@intFromPtr(self.header) + @sizeOf(Header)))[0..self.header.count];
        var low: usize = 0;
        var high: usize = entries.len;
        while (low < high) {
            const middle = low + (high - low) / 2;
            if (self.address(entries[middle].code) <= code) low = middle + 1 else high = middle;
        }
        if (low == 0) return null;
        const entry = entries[low - 1];

        const section = @intFromPtr(&self.header.eh_frame) +% @as(usize, @bitCast(@as(isize, self.header.eh_frame)));
        const record_offset = self.address(entry.record) - section;
        const record_length = @as(*align(1) const u32, @ptrFromInt(section + record_offset)).*;
        const bytes = @as([*]const u8, @ptrFromInt(section))[0 .. record_offset + 4 + record_length];
        var records: eh_frame.Iterator = .{ .bytes = bytes, .at = record_offset };
        const record = (records.next() catch return null) orelse return null;
        const fde = switch (record.kind) {
            .fde => |fde| fde,
            .cie => return null,
        };
        const offset = code - self.address(entry.code);
        if (offset >= fde.pc_range) return null;
        return eh_frame.rowAt(bytes, fde, offset) catch null;
    }
};
