//! DWARF call frame information in the `.eh_frame` format, for the dev
//! backend's ELF and Mach-O output (design.md "Unwind Tables").
//!
//! Code generation records, for every function it emits, the frame state at
//! each instruction boundary where that state changes (`FrameMark`): where
//! the canonical frame address (CFA) is computed from, and where the frame
//! pointer, the return address and the callee-saved registers can be found.
//! The prologue's marks come from the frame builder as it emits each
//! instruction, the epilogue's and every frame-replacing call's from the
//! code that tears the frame down. `Encoder` turns a function's marks into
//! an FDE whose rows are exact at every instruction.
//!
//! The same format serves every consumer: relocatable objects, unit images,
//! the executables the fast dev links write (which merge the host's FDEs with
//! the app's, so this file also reads and moves existing `.eh_frame` bytes),
//! and code loaded into a running process, registered with its unwinder.
//!
//! This file depends on `std` alone, so Roc's build graph can use it to
//! convert the support objects.

const std = @import("std");

const Allocator = std.mem.Allocator;

/// The instruction sets the dev backend emits.
pub const Isa = enum {
    x86_64,
    aarch64,
    /// 32-bit ARM, whose DWARF register numbers are the A32 ones.
    arm32,

    /// The DWARF register number of the stack pointer.
    pub fn sp(self: Isa) u8 {
        return switch (self) {
            .x86_64 => 7,
            .aarch64 => 31,
            .arm32 => 13,
        };
    }

    /// The DWARF register number of the frame pointer.
    pub fn fp(self: Isa) u8 {
        return switch (self) {
            .x86_64 => 6,
            .aarch64 => 29,
            .arm32 => 11,
        };
    }

    /// The DWARF column of the return address: the instruction pointer on
    /// x86_64, the link register on AArch64 and arm32.
    pub fn returnAddressColumn(self: Isa) u8 {
        return switch (self) {
            .x86_64 => 16,
            .aarch64 => 30,
            .arm32 => 14,
        };
    }

    /// The CIE's data alignment factor: minus the word, since every
    /// saved-register offset this backend describes is a multiple of it.
    pub fn dataAlign(self: Isa) i64 {
        return switch (self) {
            .x86_64, .aarch64 => -8,
            .arm32 => -4,
        };
    }
};

/// Where a register's value for the calling frame is.
pub const Rule = union(enum) {
    /// The register still holds it.
    same,
    /// Saved in memory at this byte offset from the CFA.
    at_cfa: i32,
    /// Held in this other register (a DWARF register number).
    reg: u8,
    /// Saved in memory at an offset from this frame's value of a register,
    /// for a place at no fixed distance from the CFA.
    at_reg: RegisterOffset,

    fn eql(a: Rule, b: Rule) bool {
        return switch (a) {
            .same => b == .same,
            .at_cfa => |offset| b == .at_cfa and b.at_cfa == offset,
            .reg => |reg| b == .reg and b.reg == reg,
            .at_reg => |place| b == .at_reg and b.at_reg.reg == place.reg and b.at_reg.offset == place.offset,
        };
    }
};

/// A byte offset from a register's value.
pub const RegisterOffset = struct {
    /// DWARF register number, below 32.
    reg: u8,
    offset: i32,
};

/// What the CFA is computed from.
pub const CfaBase = union(enum) {
    sp,
    fp,
    /// This other register (a DWARF register number).
    reg: u8,
    /// The word in memory at this place. The CFA is that word itself, so
    /// `FrameState.cfa_offset` is 0.
    stored: RegisterOffset,

    fn eql(a: CfaBase, b: CfaBase) bool {
        return switch (a) {
            .sp => b == .sp,
            .fp => b == .fp,
            .reg => |reg| b == .reg and b.reg == reg,
            .stored => |place| b == .stored and b.stored.reg == place.reg and b.stored.offset == place.offset,
        };
    }
};

/// The frame state at one instruction boundary of a function.
pub const FrameState = struct {
    /// CFA = `cfa_base` + `cfa_offset`.
    cfa_base: CfaBase,
    cfa_offset: i32,
    /// The calling frame's frame pointer.
    fp: Rule,
    /// The return address.
    ra: Rule,
    /// Whether the function's callee-saved registers (`SavedRegisters`) are
    /// in their frame slots; otherwise they hold the caller's values.
    callee_saved: bool,

    /// The state at a function's first instruction, where the call that
    /// entered it left the stack.
    pub fn entry(isa: Isa) FrameState {
        return switch (isa) {
            .x86_64 => .{ .cfa_base = .sp, .cfa_offset = 8, .fp = .same, .ra = .{ .at_cfa = -8 }, .callee_saved = false },
            .aarch64, .arm32 => .{ .cfa_base = .sp, .cfa_offset = 0, .fp = .same, .ra = .same, .callee_saved = false },
        };
    }

    pub fn eql(a: FrameState, b: FrameState) bool {
        return a.cfa_base.eql(b.cfa_base) and a.cfa_offset == b.cfa_offset and a.fp.eql(b.fp) and a.ra.eql(b.ra) and a.callee_saved == b.callee_saved;
    }
};

/// The frame state from `offset` (bytes from the function's first
/// instruction) until the next mark.
pub const FrameMark = struct {
    offset: u32,
    state: FrameState,
};

/// One callee-saved register in its frame slot.
pub const SavedRegister = struct {
    /// DWARF register number.
    reg: u8,
    /// Where the slot is.
    place: Rule,
};

/// The callee-saved registers a dev-backend function stores, and where.
pub const SavedRegisters = struct {
    /// Room for every register an AArch64 frame saves: x19 to x28 and d8
    /// to d15.
    regs: [18]SavedRegister = undefined,
    len: u8 = 0,

    pub fn slice(self: *const SavedRegisters) []const SavedRegister {
        return self.regs[0..self.len];
    }

    fn append(self: *SavedRegisters, reg: SavedRegister) void {
        self.regs[self.len] = reg;
        self.len += 1;
    }

    /// The registers `callee_saved_mask` names (bit N is the backend's
    /// register N), at the slots the frame builder stores them in: on
    /// x86_64 System V, fixed slots below the frame pointer, whose CFA is the
    /// frame pointer plus 16; on AArch64, register pairs above the frame
    /// pointer at the bottom of a `frame_size`-byte frame, both registers of
    /// a pair whenever either is used; on arm32, fixed slots below the frame
    /// pointer, which is at no fixed distance from the CFA.
    pub fn of(isa: Isa, callee_saved_mask: u32, frame_size: u32) SavedRegisters {
        var out: SavedRegisters = .{};
        switch (isa) {
            .x86_64 => {
                const slots = [_]struct { hw: u5, dwarf: u8, rbp_offset: i32 }{
                    .{ .hw = 3, .dwarf = 3, .rbp_offset = -8 }, // rbx
                    .{ .hw = 12, .dwarf = 12, .rbp_offset = -16 },
                    .{ .hw = 13, .dwarf = 13, .rbp_offset = -24 },
                    .{ .hw = 14, .dwarf = 14, .rbp_offset = -32 },
                    .{ .hw = 15, .dwarf = 15, .rbp_offset = -40 },
                };
                for (slots) |slot| {
                    if (callee_saved_mask & (@as(u32, 1) << slot.hw) == 0) continue;
                    out.append(.{ .reg = slot.dwarf, .place = .{ .at_cfa = slot.rbp_offset - 16 } });
                }
            },
            .aarch64 => {
                var pair: u8 = 0;
                while (pair < 5) : (pair += 1) {
                    const first: u5 = @intCast(19 + 2 * pair);
                    const pair_mask = (@as(u32, 1) << first) | (@as(u32, 1) << (first + 1));
                    if (callee_saved_mask & pair_mask == 0) continue;
                    const fp_offset: i32 = 16 + 16 * @as(i32, pair);
                    const cfa_offset = fp_offset - @as(i32, @intCast(frame_size));
                    out.append(.{ .reg = first, .place = .{ .at_cfa = cfa_offset } });
                    out.append(.{ .reg = first + 1, .place = .{ .at_cfa = cfa_offset + 8 } });
                }
            },
            .arm32 => {
                // r4 to r10, r4 in the highest slot.
                var reg: u5 = 4;
                while (reg <= 10) : (reg += 1) {
                    if (callee_saved_mask & (@as(u32, 1) << reg) == 0) continue;
                    const fp_offset = -4 * (@as(i32, reg) - 3);
                    out.append(.{ .reg = reg, .place = .{ .at_reg = .{ .reg = isa.fp(), .offset = fp_offset } } });
                }
            },
        }
        return out;
    }
};

/// The frame an arm64 Mach-O compact unwind encoding (`__compact_unwind`)
/// describes, as libunwind reads it: in FRAME mode, the frame pointer
/// points at the saved frame pointer and link register, and the register
/// pairs the encoding names sit below them, x19 to x28 then d8 to d15, the
/// first of each pair above the second; in FRAMELESS mode, the stack
/// pointer sits the encoded size below the CFA and the return address is
/// in the link register. A compact encoding describes the function's body,
/// not its prologue or epilogue, and so does the row made from it.
pub const Compact = struct {
    state: FrameState,
    saved: SavedRegisters,
};

/// An arm64 compact unwind encoding's mode, its bits 24 to 27.
pub const CompactArm64Mode = enum(u4) {
    frameless = 2,
    dwarf = 3,
    frame = 4,
    _,

    pub fn of(encoding: u32) CompactArm64Mode {
        return @fromBackingInt(@intCast((encoding >> 24) & 0xf));
    }
};

/// The frame an arm64 compact unwind encoding in FRAME or FRAMELESS mode
/// describes; any other is `UnsupportedEhFrame`.
pub fn compactArm64(encoding: u32) ReadError!Compact {
    const pairs = encoding & 0xf1f;
    switch (CompactArm64Mode.of(encoding)) {
        .frame => {
            var saved: SavedRegisters = .{};
            var offset: i32 = -24;
            for ([_]u8{ 19, 21, 23, 25, 27, 72, 74, 76, 78 }, [_]u32{ 0x1, 0x2, 0x4, 0x8, 0x10, 0x100, 0x200, 0x400, 0x800 }) |first, bit| {
                if (pairs & bit == 0) continue;
                saved.append(.{ .reg = first, .place = .{ .at_cfa = offset } });
                saved.append(.{ .reg = first + 1, .place = .{ .at_cfa = offset - 8 } });
                offset -= 16;
            }
            return .{
                .state = .{ .cfa_base = .fp, .cfa_offset = 16, .fp = .{ .at_cfa = -16 }, .ra = .{ .at_cfa = -8 }, .callee_saved = true },
                .saved = saved,
            };
        },
        .frameless => {
            if (pairs != 0) return error.UnsupportedEhFrame;
            const size: i32 = @intCast(16 * ((encoding >> 12) & 0xfff));
            return .{
                .state = .{ .cfa_base = .sp, .cfa_offset = size, .fp = .same, .ra = .same, .callee_saved = false },
                .saved = .{},
            };
        },
        .dwarf, _ => return error.UnsupportedEhFrame,
    }
}

/// The x86_64 System V and arm32 callee-saved slots are fixed regardless of
/// the frame size; only AArch64's depend on it.
pub fn usesFrameSize(isa: Isa) bool {
    return isa == .aarch64;
}

// DWARF call frame instructions: the primary ones hold an operand in
// their low 6 bits, the rest are whole bytes.
const CfaPrimary = enum(u2) {
    extended = 0,
    advance_loc = 1,
    offset = 2,
    restore = 3,

    fn with(self: CfaPrimary, operand: u6) u8 {
        return @as(u8, @backingInt(self)) << 6 | operand;
    }
};

const CfaOp = enum(u8) {
    nop = 0x00,
    set_loc = 0x01,
    advance_loc1 = 0x02,
    advance_loc2 = 0x03,
    advance_loc4 = 0x04,
    offset_extended = 0x05,
    restore_extended = 0x06,
    undefined = 0x07,
    same_value = 0x08,
    register = 0x09,
    remember_state = 0x0a,
    restore_state = 0x0b,
    def_cfa = 0x0c,
    def_cfa_register = 0x0d,
    def_cfa_offset = 0x0e,
    def_cfa_expression = 0x0f,
    expression = 0x10,
    offset_extended_sf = 0x11,
    def_cfa_sf = 0x12,
    def_cfa_offset_sf = 0x13,
    val_offset = 0x14,
    val_offset_sf = 0x15,
    val_expression = 0x16,
    GNU_args_size = 0x2e,
    _,
};

fn cfaOp(op: CfaOp) u8 {
    return @backingInt(op);
}

// Pointer encodings: a format in the low 4 bits, an application above.
const PointerFormat = enum(u4) {
    absptr = 0x0,
    uleb128 = 0x1,
    udata2 = 0x2,
    udata4 = 0x3,
    udata8 = 0x4,
    sleb128 = 0x9,
    sdata2 = 0xa,
    sdata4 = 0xb,
    sdata8 = 0xc,
    _,

    fn of(encoding: u8) PointerFormat {
        return @fromBackingInt(@intCast(encoding & 0x0f));
    }
};

const DW_EH_PE_absptr: u8 = 0x00;
const DW_EH_PE_sdata4: u8 = 0x0b;
const DW_EH_PE_pcrel: u8 = 0x10;
const DW_EH_PE_omit: u8 = 0xff;

/// The pointer encoding of normalized FDEs (`normalize`) and of the FDEs an
/// `Encoder` writes by default: a signed 32-bit offset from the field to
/// the function.
pub const fde_pointer_encoding: u8 = DW_EH_PE_pcrel | DW_EH_PE_sdata4;

/// How the FDEs an `Encoder` writes store their function's address and
/// length.
pub const FdeAddresses = enum {
    /// 4 bytes each, the address as `fde_pointer_encoding`.
    pcrel_sdata4,
    /// 8 bytes each, the address a signed 64-bit offset from the field
    /// (`DW_EH_PE_pcrel | DW_EH_PE_absptr`): the form Mach-O objects carry,
    /// which ld64.lld reads as an 8-byte field it adds to the field's
    /// address. It reads a 4-byte field zero-extended, so an FDE whose code
    /// precedes it would name an address past the object's end.
    pcrel_absptr,

    pub fn encoding(self: FdeAddresses) u8 {
        return switch (self) {
            .pcrel_sdata4 => fde_pointer_encoding,
            .pcrel_absptr => DW_EH_PE_pcrel | DW_EH_PE_absptr,
        };
    }

    pub fn size(self: FdeAddresses) u8 {
        return switch (self) {
            .pcrel_sdata4 => 4,
            .pcrel_absptr => 8,
        };
    }
};

/// Bytes every record is padded to.
pub const record_align = 8;

/// Where an FDE this file writes holds its address field: after its length
/// and its CIE pointer.
pub const fde_pc_begin_offset = 8;

/// The fewest bytes a normalized FDE takes (`normalize`): its length, its
/// CIE pointer, its 4-byte address and range and its empty augmentation
/// data, padded.
pub const min_fde_size = std.mem.alignForward(u32, fde_pc_begin_offset + 4 + 4 + 1, record_align);

fn appendUleb(out: *std.ArrayList(u8), gpa: Allocator, value: u64) Allocator.Error!void {
    var v = value;
    while (true) {
        const byte: u8 = @truncate(v & 0x7f);
        v >>= 7;
        if (v == 0) {
            try out.append(gpa, byte);
            return;
        }
        try out.append(gpa, byte | 0x80);
    }
}

fn appendSleb(out: *std.ArrayList(u8), gpa: Allocator, value: i64) Allocator.Error!void {
    var v = value;
    while (true) {
        const byte: u8 = @truncate(@as(u64, @bitCast(v)) & 0x7f);
        v >>= 7;
        const done = (v == 0 and byte & 0x40 == 0) or (v == -1 and byte & 0x40 != 0);
        if (done) {
            try out.append(gpa, byte);
            return;
        }
        try out.append(gpa, byte | 0x80);
    }
}

fn appendU32(out: *std.ArrayList(u8), gpa: Allocator, value: u32) Allocator.Error!void {
    var bytes: [4]u8 = undefined;
    std.mem.writeInt(u32, &bytes, value, .little);
    try out.appendSlice(gpa, &bytes);
}

/// Pad the record that starts at `start` (its length field) with
/// `DW_CFA_nop` to a multiple of `record_align`, and write its length.
fn finishRecord(out: *std.ArrayList(u8), gpa: Allocator, start: usize) Allocator.Error!void {
    const unpadded = out.items.len - start;
    const padded = std.mem.alignForward(usize, unpadded, record_align);
    try out.appendNTimes(gpa, cfaOp(.nop), padded - unpadded);
    std.mem.writeInt(u32, out.items[start..][0..4], @intCast(padded - 4), .little);
}

/// Writes CIEs and FDEs into one `.eh_frame` section's bytes.
pub const Encoder = struct {
    isa: Isa,
    addresses: FdeAddresses = .pcrel_sdata4,
    out: std.ArrayList(u8) = .empty,

    pub fn deinit(self: *Encoder, gpa: Allocator) void {
        self.out.deinit(gpa);
    }

    /// Append the CIE every FDE of this backend refers to, and return its
    /// offset in the section. Its initial rules are the entry state.
    pub fn appendCie(self: *Encoder, gpa: Allocator) Allocator.Error!u32 {
        const out = &self.out;
        const start = out.items.len;
        try appendU32(out, gpa, 0); // length, written by finishRecord
        try appendU32(out, gpa, 0); // CIE id
        try out.append(gpa, 1); // version
        try out.appendSlice(gpa, "zR\x00");
        try appendUleb(out, gpa, 1); // code alignment factor
        try appendSleb(out, gpa, self.isa.dataAlign());
        try appendUleb(out, gpa, self.isa.returnAddressColumn());
        try appendUleb(out, gpa, 1); // augmentation data length
        try out.append(gpa, self.addresses.encoding());
        try self.appendTransition(gpa, null, FrameState.entry(self.isa), .{});
        try finishRecord(out, gpa, start);
        return @intCast(start);
    }

    /// Append an FDE for `length` bytes of code whose first row is
    /// `initial` and which then follows `marks` (ascending, their offsets
    /// less `mark_base` all below `length`). Returns the offset in the
    /// section of the FDE's PC-relative function address (`addresses`),
    /// which the caller fills or relocates; it holds `pc_begin` until then.
    pub fn appendFde(
        self: *Encoder,
        gpa: Allocator,
        cie_offset: u32,
        pc_begin: i32,
        length: u32,
        initial: FrameState,
        marks: []const FrameMark,
        mark_base: u32,
        saved: SavedRegisters,
    ) Allocator.Error!u32 {
        const out = &self.out;
        // Every byte the record can take, reserved once: its fixed fields,
        // then per row an advance and a transition.
        try out.ensureUnusedCapacity(gpa, fde_fixed_bound + (marks.len + 1) * transitionBound(saved));
        const bytes: Bytes = .{ .list = out };
        const start = out.items.len;
        bytes.u32le(0); // length
        // The CIE pointer: the distance back from this field to the CIE.
        bytes.u32le(@intCast(out.items.len - cie_offset));
        const pc_begin_offset: u32 = @intCast(out.items.len);
        switch (self.addresses) {
            .pcrel_sdata4 => {
                bytes.u32le(@bitCast(pc_begin));
                bytes.u32le(length);
            },
            .pcrel_absptr => {
                bytes.u64le(@bitCast(@as(i64, pc_begin)));
                bytes.u64le(length);
            },
        }
        bytes.uleb(0); // augmentation data length
        var state = FrameState.entry(self.isa);
        self.writeTransition(bytes, state, initial, saved);
        state = initial;
        var at: u32 = 0;
        for (marks) |mark| {
            const offset = mark.offset - mark_base;
            std.debug.assert(offset >= at and offset < length);
            if (mark.state.eql(state)) continue;
            writeAdvance(bytes, offset - at);
            at = offset;
            self.writeTransition(bytes, state, mark.state, saved);
            state = mark.state;
        }
        bytes.pad(start);
        return pc_begin_offset;
    }

    fn appendTransition(self: *Encoder, gpa: Allocator, from: ?FrameState, to: FrameState, saved: SavedRegisters) Allocator.Error!void {
        try self.out.ensureUnusedCapacity(gpa, transitionBound(saved));
        self.writeTransition(.{ .list = &self.out }, from, to, saved);
    }

    fn writeTransition(self: *const Encoder, bytes: Bytes, from: ?FrameState, to: FrameState, saved: SavedRegisters) void {
        const isa = self.isa;
        const base_changed = from == null or !from.?.cfa_base.eql(to.cfa_base);
        const offset_changed = from == null or from.?.cfa_offset != to.cfa_offset;
        if (base_changed or offset_changed) cfa: {
            const base_reg: u8 = switch (to.cfa_base) {
                .sp => isa.sp(),
                .fp => isa.fp(),
                .reg => |reg| reg,
                .stored => |place| {
                    std.debug.assert(to.cfa_offset == 0);
                    bytes.byte(cfaOp(.def_cfa_expression));
                    writeExpression(bytes, place, .word_at);
                    break :cfa;
                },
            };
            if (to.cfa_offset >= 0) {
                if (base_changed) {
                    bytes.byte(cfaOp(.def_cfa));
                    bytes.uleb(base_reg);
                } else {
                    bytes.byte(cfaOp(.def_cfa_offset));
                }
                bytes.uleb(@intCast(to.cfa_offset));
            } else {
                std.debug.assert(@rem(to.cfa_offset, isa.dataAlign()) == 0);
                bytes.byte(cfaOp(.def_cfa_sf));
                bytes.uleb(base_reg);
                bytes.sleb(@divExact(@as(i64, to.cfa_offset), isa.dataAlign()));
            }
        }
        const fp_from: Rule = if (from) |f| f.fp else .same;
        if (from == null or !fp_from.eql(to.fp)) writeRule(bytes, isa, isa.fp(), to.fp, from == null);
        const ra_from: Rule = if (from) |f| f.ra else .same;
        if (from == null or !ra_from.eql(to.ra)) writeRule(bytes, isa, isa.returnAddressColumn(), to.ra, from == null);
        const saved_from = if (from) |f| f.callee_saved else false;
        if (saved_from != to.callee_saved) {
            for (saved.slice()) |reg| {
                writeRule(bytes, isa, reg.reg, if (to.callee_saved) reg.place else .same, false);
            }
        }
    }
};

/// The bytes an FDE's fields other than its instructions take at most: its
/// length, CIE pointer, 8-byte address and range, augmentation length, and
/// padding.
const fde_fixed_bound = 4 + 4 + 16 + 1 + record_align;

/// The bytes one row of an FDE takes at most: an advance, then a
/// transition naming the CFA and every register a rule names. A rule takes
/// an opcode and two LEB128 operands of at most 10 bytes each, or less when
/// it holds an expression (`writeExpression`).
fn transitionBound(saved: SavedRegisters) usize {
    const rule_bound = 1 + 10 + 10;
    return 5 + (3 + saved.slice().len) * rule_bound;
}

/// Writes into an array list whose capacity the caller reserved.
const Bytes = struct {
    list: *std.ArrayList(u8),

    fn byte(self: Bytes, value: u8) void {
        self.list.appendAssumeCapacity(value);
    }
    fn slice(self: Bytes, values: []const u8) void {
        self.list.appendSliceAssumeCapacity(values);
    }
    fn u32le(self: Bytes, value: u32) void {
        var buf: [4]u8 = undefined;
        std.mem.writeInt(u32, &buf, value, .little);
        self.list.appendSliceAssumeCapacity(&buf);
    }
    fn u64le(self: Bytes, value: u64) void {
        var buf: [8]u8 = undefined;
        std.mem.writeInt(u64, &buf, value, .little);
        self.list.appendSliceAssumeCapacity(&buf);
    }
    fn uleb(self: Bytes, value: u64) void {
        var v = value;
        while (true) {
            const low: u8 = @truncate(v & 0x7f);
            v >>= 7;
            if (v == 0) return self.byte(low);
            self.byte(low | 0x80);
        }
    }
    fn sleb(self: Bytes, value: i64) void {
        var v = value;
        while (true) {
            const low: u8 = @truncate(@as(u64, @bitCast(v)) & 0x7f);
            v >>= 7;
            if ((v == 0 and low & 0x40 == 0) or (v == -1 and low & 0x40 != 0)) return self.byte(low);
            self.byte(low | 0x80);
        }
    }
    /// Pad the record that starts at `start` to `record_align` and write
    /// its length.
    fn pad(self: Bytes, start: usize) void {
        const out = self.list;
        const unpadded = out.items.len - start;
        const padded = std.mem.alignForward(usize, unpadded, record_align);
        out.appendNTimesAssumeCapacity(cfaOp(.nop), padded - unpadded);
        std.mem.writeInt(u32, out.items[start..][0..4], @intCast(padded - 4), .little);
    }
};

fn writeRule(bytes: Bytes, isa: Isa, reg: u8, rule: Rule, initial: bool) void {
    switch (rule) {
        // A CIE leaves an unmentioned register as it is.
        .same => if (!initial) {
            bytes.byte(cfaOp(.same_value));
            bytes.uleb(reg);
        },
        .at_cfa => |offset| {
            const factored = @divExact(@as(i64, offset), isa.dataAlign());
            if (factored >= 0 and reg < 64) {
                bytes.byte(CfaPrimary.offset.with(@intCast(reg)));
                bytes.uleb(@intCast(factored));
            } else {
                bytes.byte(cfaOp(.offset_extended_sf));
                bytes.uleb(reg);
                bytes.sleb(factored);
            }
        },
        .reg => |holder| {
            bytes.byte(cfaOp(.register));
            bytes.uleb(reg);
            bytes.uleb(holder);
        },
        .at_reg => |place| {
            bytes.byte(cfaOp(.expression));
            bytes.uleb(reg);
            writeExpression(bytes, place, .address);
        },
    }
}

/// The DWARF operations that push a register's value plus an offset,
/// `DW_OP_breg0` to `DW_OP_breg31`.
const DW_OP_breg0: u8 = 0x70;
/// Replaces an address with the word stored there.
const DW_OP_deref: u8 = 0x06;

/// What an expression gives for a place in memory.
const ExpressionValue = enum {
    /// The place's address.
    address,
    /// The word stored there.
    word_at,
};

/// Write a DWARF expression, with its length, that gives `value` for `place`.
fn writeExpression(bytes: Bytes, place: RegisterOffset, value: ExpressionValue) void {
    std.debug.assert(place.reg < 32);
    const length_at = bytes.list.items.len;
    bytes.byte(0);
    bytes.byte(DW_OP_breg0 + place.reg);
    bytes.sleb(place.offset);
    switch (value) {
        .address => {},
        .word_at => bytes.byte(DW_OP_deref),
    }
    bytes.list.items[length_at] = @intCast(bytes.list.items.len - length_at - 1);
}

fn writeAdvance(bytes: Bytes, delta: u32) void {
    if (delta == 0) return;
    if (delta < 64) {
        bytes.byte(CfaPrimary.advance_loc.with(@intCast(delta)));
    } else if (delta <= std.math.maxInt(u8)) {
        bytes.byte(cfaOp(.advance_loc1));
        bytes.byte(@intCast(delta));
    } else if (delta <= std.math.maxInt(u16)) {
        bytes.byte(cfaOp(.advance_loc2));
        var buf: [2]u8 = undefined;
        std.mem.writeInt(u16, &buf, @intCast(delta), .little);
        bytes.slice(&buf);
    } else {
        bytes.byte(cfaOp(.advance_loc4));
        bytes.u32le(delta);
    }
}

/// A function the code generator recorded: its byte range in the code it
/// was emitted into, its frame marks (offsets from `start`, ascending) and
/// the registers it saves.
pub const Function = struct {
    start: u32,
    end: u32,
    marks: []const FrameMark,
    saved: SavedRegisters,
};

/// A piece of a function that no other function's range overlaps: the
/// unit an FDE describes.
pub const Fragment = struct {
    start: u32,
    end: u32,
    /// The frame state at `start`.
    initial: FrameState,
    /// The function's marks inside the fragment, whose offsets less
    /// `mark_base` count from the fragment's start.
    marks: []const FrameMark,
    mark_base: u32,
    saved: SavedRegisters,
};

/// The frame state `marks` give at `offset`, before which the function
/// was in `FrameState.entry`.
pub fn stateAt(isa: Isa, marks: []const FrameMark, offset: u32) FrameState {
    var state = FrameState.entry(isa);
    for (marks) |mark| {
        if (mark.offset > offset) break;
        state = mark.state;
    }
    return state;
}

/// Cut `functions` into fragments no two of which overlap: code generation
/// emits some functions inside another's byte range (a helper compiled
/// partway through a procedure body), and every address must map to exactly
/// one FDE. An enclosing function keeps the pieces of its range the
/// functions inside it do not cover, each starting in the state its marks
/// give there. The result is sorted by start; its marks are allocated from
/// `arena`.
pub fn fragments(arena: Allocator, isa: Isa, functions: []const Function) Allocator.Error![]Fragment {
    const order = try arena.alloc(u32, functions.len);
    for (order, 0..) |*slot, index| slot.* = @intCast(index);
    const Context = struct {
        functions: []const Function,
        fn lessThan(ctx: @This(), a: u32, b: u32) bool {
            const fa = ctx.functions[a];
            const fb = ctx.functions[b];
            if (fa.start != fb.start) return fa.start < fb.start;
            // An enclosing range sorts ahead of the ranges nested in it.
            return fa.end > fb.end;
        }
    };
    std.sort.pdq(u32, order, Context{ .functions = functions }, Context.lessThan);

    var result: std.ArrayList(Fragment) = .empty;
    const Open = struct { index: u32, cursor: u32 };
    var open: std.ArrayList(Open) = .empty;
    for (order) |index| {
        const function = functions[index];
        if (function.start == function.end) continue;
        while (open.items.len > 0 and functions[open.items[open.items.len - 1].index].end <= function.start) {
            const done = open.pop().?;
            try appendFragment(arena, isa, &result, functions[done.index], done.cursor, functions[done.index].end);
        }
        if (open.items.len > 0) {
            const enclosing = &open.items[open.items.len - 1];
            std.debug.assert(function.end <= functions[enclosing.index].end);
            if (function.end > enclosing.cursor) {
                try appendFragment(arena, isa, &result, functions[enclosing.index], enclosing.cursor, function.start);
                enclosing.cursor = function.end;
            }
        }
        try open.append(arena, .{ .index = index, .cursor = function.start });
    }
    while (open.pop()) |done| {
        try appendFragment(arena, isa, &result, functions[done.index], done.cursor, functions[done.index].end);
    }
    std.sort.pdq(Fragment, result.items, {}, struct {
        fn lessThan(_: void, a: Fragment, b: Fragment) bool {
            return a.start < b.start;
        }
    }.lessThan);
    return result.items;
}

fn appendFragment(arena: Allocator, isa: Isa, out: *std.ArrayList(Fragment), function: Function, start: u32, end: u32) Allocator.Error!void {
    if (start >= end) return;
    const rel_start = start - function.start;
    const rel_end = end - function.start;
    // The marks are ascending: the fragment's are a run of them.
    var first: usize = 0;
    while (first < function.marks.len and function.marks[first].offset <= rel_start) first += 1;
    var last = first;
    while (last < function.marks.len and function.marks[last].offset < rel_end) last += 1;
    try out.append(arena, .{
        .start = start,
        .end = end,
        .initial = stateAt(isa, function.marks, rel_start),
        .marks = function.marks[first..last],
        .mark_base = rel_start,
        .saved = function.saved,
    });
}

/// Append one CIE and an FDE per fragment of `functions` to `encoder`.
/// Each FDE's address field holds its fragment's start; `site` receives
/// the field's offset in the section and that start, for the caller to
/// relocate.
pub fn encodeFunctions(
    gpa: Allocator,
    arena: Allocator,
    encoder: *Encoder,
    functions: []const Function,
    context: anytype,
    comptime site: fn (@TypeOf(context), field_offset: u32, function_start: u32) Allocator.Error!void,
) Allocator.Error!void {
    if (functions.len == 0) return;
    const pieces = try fragments(arena, encoder.isa, functions);
    const cie = try encoder.appendCie(gpa);
    for (pieces) |piece| {
        const field = try encoder.appendFde(gpa, cie, 0, piece.end - piece.start, piece.initial, piece.marks, piece.mark_base, piece.saved);
        try site(context, field, piece.start);
    }
}

// Reading `.eh_frame` sections.

/// Why a section's records do not read.
pub const ReadError = error{
    /// The section is truncated or a record is malformed.
    InvalidEhFrame,
    /// A record uses a 64-bit length, or a pointer encoding this reader
    /// cannot move.
    UnsupportedEhFrame,
};

/// One CIE or FDE in a section.
pub const Record = struct {
    /// Offset of the record's length field.
    offset: u32,
    /// Bytes of the whole record, length field included.
    size: u32,
    kind: union(enum) {
        cie: Cie,
        fde: Fde,
    },
};

/// A CIE's fields, as an FDE that uses it needs them.
pub const Cie = struct {
    code_align: u64,
    data_align: i64,
    ra_column: u64,
    fde_encoding: u8,
    lsda_encoding: u8,
    /// Offset in the section of the personality pointer, with its
    /// encoding, when the CIE names one.
    personality: ?Pointer,
    /// The initial instructions.
    instructions: Span,
};

/// An FDE's fields: its CIE, the code it covers and its instructions.
pub const Fde = struct {
    /// Offset of the CIE this FDE uses.
    cie_offset: u32,
    pc_begin: Pointer,
    pc_range: u64,
    lsda: ?Pointer,
    instructions: Span,
};

/// A range of a section's bytes.
pub const Span = struct { offset: u32, len: u32 };

/// An encoded pointer field: where it is and how it is encoded.
pub const Pointer = struct {
    offset: u32,
    encoding: u8,
};

const Reader = struct {
    bytes: []const u8,
    at: usize,

    fn byte(self: *Reader) ReadError!u8 {
        if (self.at >= self.bytes.len) return error.InvalidEhFrame;
        self.at += 1;
        return self.bytes[self.at - 1];
    }

    fn int(self: *Reader, comptime T: type) ReadError!T {
        const n = @sizeOf(T);
        if (self.at + n > self.bytes.len) return error.InvalidEhFrame;
        self.at += n;
        return std.mem.readInt(T, self.bytes[self.at - n ..][0..n], .little);
    }

    fn uleb(self: *Reader) ReadError!u64 {
        var result: u64 = 0;
        var shift: u7 = 0;
        while (true) {
            const b = try self.byte();
            if (shift < 64) result |= @as(u64, b & 0x7f) << @intCast(shift);
            if (b & 0x80 == 0) return result;
            shift += 7;
            if (shift > 70) return error.InvalidEhFrame;
        }
    }

    fn sleb(self: *Reader) ReadError!i64 {
        var result: i64 = 0;
        var shift: u7 = 0;
        while (true) {
            const b = try self.byte();
            if (shift < 64) result |= @as(i64, b & 0x7f) << @intCast(shift);
            shift += 7;
            if (b & 0x80 == 0) {
                if (shift < 64 and b & 0x40 != 0) result |= @as(i64, -1) << @intCast(shift);
                return result;
            }
            if (shift > 70) return error.InvalidEhFrame;
        }
    }

    /// Skip a pointer encoded with `encoding`, returning where it was.
    fn pointer(self: *Reader, encoding: u8) ReadError!Pointer {
        const at: u32 = @intCast(self.at);
        switch (PointerFormat.of(encoding)) {
            .absptr, .udata8, .sdata8 => _ = try self.int(u64),
            .udata4, .sdata4 => _ = try self.int(u32),
            .udata2, .sdata2 => _ = try self.int(u16),
            .uleb128 => _ = try self.uleb(),
            .sleb128 => _ = try self.sleb(),
            _ => return error.InvalidEhFrame,
        }
        return .{ .offset = at, .encoding = encoding };
    }
};

/// The size in bytes of a fixed-width pointer encoding, or null for LEB128.
fn pointerWidth(encoding: u8) ?u8 {
    return switch (PointerFormat.of(encoding)) {
        .absptr, .udata8, .sdata8 => 8,
        .udata4, .sdata4 => 4,
        .udata2, .sdata2 => 2,
        .uleb128, .sleb128, _ => null,
    };
}

/// Read the encoded value of a fixed-width pointer field, sign-extending
/// the signed formats.
pub fn readPointerValue(bytes: []const u8, ptr: Pointer) i64 {
    const at = bytes[ptr.offset..];
    return switch (PointerFormat.of(ptr.encoding)) {
        .absptr, .udata8 => @bitCast(std.mem.readInt(u64, at[0..8], .little)),
        .sdata8 => std.mem.readInt(i64, at[0..8], .little),
        .udata4 => std.mem.readInt(u32, at[0..4], .little),
        .sdata4 => std.mem.readInt(i32, at[0..4], .little),
        .udata2 => std.mem.readInt(u16, at[0..2], .little),
        .sdata2 => std.mem.readInt(i16, at[0..2], .little),
        .uleb128, .sleb128, _ => unreachable, // callers read fixed-width fields only
    };
}

/// The address a pointer field names, for a section loaded at
/// `section_address`. Only absolute and PC-relative fields can be resolved
/// from the section alone.
pub fn pointerTarget(bytes: []const u8, section_address: u64, ptr: Pointer) ReadError!u64 {
    if (pointerWidth(ptr.encoding) == null) return error.UnsupportedEhFrame;
    const value = readPointerValue(bytes, ptr);
    return switch (ptr.encoding & 0x70) {
        0 => @bitCast(value),
        DW_EH_PE_pcrel => @bitCast(@as(i64, @bitCast(section_address + ptr.offset)) +% value),
        else => error.UnsupportedEhFrame,
    };
}

/// Iterates the records of an `.eh_frame` section, stopping at its end or
/// at a zero terminator.
pub const Iterator = struct {
    bytes: []const u8,
    at: usize = 0,
    /// The CIE the last FDE used, which the next FDE most likely shares.
    last_cie: ?struct { offset: u32, cie: ParsedCie } = null,

    pub fn next(self: *Iterator) ReadError!?Record {
        if (self.at == self.bytes.len) return null;
        if (self.at + 4 > self.bytes.len) return error.InvalidEhFrame;
        const offset = self.at;
        const length = std.mem.readInt(u32, self.bytes[offset..][0..4], .little);
        if (length == 0) {
            // A terminator ends the records.
            self.at = self.bytes.len;
            return null;
        }
        if (length == 0xffff_ffff) return error.UnsupportedEhFrame;
        const end = offset + 4 + @as(usize, length);
        if (end > self.bytes.len) return error.InvalidEhFrame;
        self.at = end;
        var reader: Reader = .{ .bytes = self.bytes[0..end], .at = offset + 4 };
        const id_at = reader.at;
        const id = try reader.int(u32);
        if (id == 0) {
            return .{ .offset = @intCast(offset), .size = @intCast(end - offset), .kind = .{ .cie = (try readCie(&reader, end)).cie } };
        }
        if (id > id_at) return error.InvalidEhFrame;
        const cie_offset: u32 = @intCast(id_at - id);
        const cached = if (self.last_cie) |last| last.offset == cie_offset else false;
        const cie = if (cached) self.last_cie.?.cie else try readCieAt(self.bytes, cie_offset);
        self.last_cie = .{ .offset = cie_offset, .cie = cie };
        const pc_begin = try reader.pointer(cie.fde_encoding);
        // The range has the format of the address, without its application.
        const range_ptr = try reader.pointer(cie.fde_encoding & 0x0f);
        const pc_range: u64 = @bitCast(readPointerValue(self.bytes, range_ptr));
        var lsda: ?Pointer = null;
        if (cie.has_augmentation_data) {
            const aug_len = try reader.uleb();
            if (reader.at > end or aug_len > end - reader.at) return error.InvalidEhFrame;
            const aug_end = reader.at + @as(usize, @intCast(aug_len));
            if (cie.lsda_encoding != DW_EH_PE_omit and aug_len > 0) lsda = try reader.pointer(cie.lsda_encoding);
            if (reader.at > aug_end) return error.InvalidEhFrame;
            reader.at = aug_end;
        }
        return .{ .offset = @intCast(offset), .size = @intCast(end - offset), .kind = .{ .fde = .{
            .cie_offset = cie_offset,
            .pc_begin = pc_begin,
            .pc_range = pc_range,
            .lsda = lsda,
            .instructions = .{ .offset = @intCast(reader.at), .len = @intCast(end - reader.at) },
        } } };
    }
};

const ParsedCie = struct {
    cie: Cie,
    has_augmentation_data: bool,
    fde_encoding: u8,
    lsda_encoding: u8,
    /// The augmentation characters that carry no data ('S', 'B', 'G'), in
    /// the order the CIE lists them.
    flags: [3]u8,
    flag_count: u8,
};

fn readCieAt(bytes: []const u8, offset: u32) ReadError!ParsedCie {
    if (@as(usize, offset) + 8 > bytes.len) return error.InvalidEhFrame;
    const length = std.mem.readInt(u32, bytes[offset..][0..4], .little);
    if (length == 0xffff_ffff) return error.UnsupportedEhFrame;
    const end = @as(usize, offset) + 4 + length;
    if (end > bytes.len) return error.InvalidEhFrame;
    var reader: Reader = .{ .bytes = bytes[0..end], .at = offset + 8 };
    if (std.mem.readInt(u32, bytes[offset + 4 ..][0..4], .little) != 0) return error.InvalidEhFrame;
    return readCie(&reader, end);
}

fn readCie(reader: *Reader, end: usize) ReadError!ParsedCie {
    const version = try reader.byte();
    if (version != 1 and version != 3) return error.UnsupportedEhFrame;
    const aug_start = reader.at;
    while (try reader.byte() != 0) {}
    const augmentation = reader.bytes[aug_start .. reader.at - 1];
    const code_align = try reader.uleb();
    const data_align = try reader.sleb();
    const ra_column: u64 = if (version == 1) try reader.byte() else try reader.uleb();
    var fde_encoding: u8 = DW_EH_PE_absptr;
    var lsda_encoding: u8 = DW_EH_PE_omit;
    var personality: ?Pointer = null;
    var flags: [3]u8 = undefined;
    var flag_count: u8 = 0;
    const has_z = augmentation.len > 0 and augmentation[0] == 'z';
    if (has_z) {
        const aug_len = try reader.uleb();
        if (reader.at > end or aug_len > end - reader.at) return error.InvalidEhFrame;
        const aug_end = reader.at + @as(usize, @intCast(aug_len));
        for (augmentation[1..]) |c| switch (c) {
            'R' => fde_encoding = try reader.byte(),
            'L' => lsda_encoding = try reader.byte(),
            'P' => {
                const encoding = try reader.byte();
                personality = try reader.pointer(encoding);
            },
            // Signal frames, AArch64 branch-target and memory-tag
            // augmentations carry no data.
            'S', 'B', 'G' => {
                if (flag_count == flags.len) return error.UnsupportedEhFrame;
                flags[flag_count] = c;
                flag_count += 1;
            },
            else => return error.UnsupportedEhFrame,
        };
        if (reader.at > aug_end) return error.InvalidEhFrame;
        reader.at = aug_end;
    } else if (augmentation.len != 0) return error.UnsupportedEhFrame;
    return .{
        .cie = .{
            .code_align = code_align,
            .data_align = data_align,
            .ra_column = ra_column,
            .fde_encoding = fde_encoding,
            .lsda_encoding = lsda_encoding,
            .personality = personality,
            .instructions = .{ .offset = @intCast(reader.at), .len = @intCast(end - reader.at) },
        },
        .has_augmentation_data = has_z,
        .fde_encoding = fde_encoding,
        .lsda_encoding = lsda_encoding,
        .flags = flags,
        .flag_count = flag_count,
    };
}

/// A section in the form unit images carry, from `normalize`.
pub const Normalized = struct {
    bytes: []u8,
    /// For each FDE, the offset of its address field in `bytes` and of the
    /// field it was read from in the input. The output fields hold zero.
    addresses: []const Moved,

    pub const Moved = struct { out: u32, in: u32 };
};

/// Rewrite an `.eh_frame` section into the one form unit images carry
/// (`Encoder`'s): every CIE version 1 with augmentation "zR" (plus the
/// data-free 'S', 'B' and 'G' it had) and 4-byte PC-relative FDE addresses,
/// every FDE a 4-byte range and no augmentation data, every record padded
/// to `record_align`, and no terminator. The call frame instructions are
/// kept as they are, after checking that they hold no address
/// (`DW_CFA_set_loc`) and only operations `rowAt` reads. A section in that
/// form comes out byte for byte the same.
///
/// A personality routine or a language-specific data area is
/// `UnsupportedEhFrame`: the code images hold, the dev backend's and the
/// Zig-built support objects', unwinds through no exception handler.
pub fn normalize(arena: Allocator, bytes: []const u8) (ReadError || Allocator.Error)!Normalized {
    var out: std.ArrayList(u8) = .empty;
    var addresses: std.ArrayList(Normalized.Moved) = .empty;
    var cies: std.AutoHashMapUnmanaged(u32, u32) = .empty;
    var it: Iterator = .{ .bytes = bytes };
    while (try it.next()) |record| {
        const start = out.items.len;
        switch (record.kind) {
            .cie => |cie| {
                if (cie.personality != null or cie.lsda_encoding != DW_EH_PE_omit) return error.UnsupportedEhFrame;
                const parsed = try readCieAt(bytes, record.offset);
                if (cie.ra_column > 0x7f) return error.UnsupportedEhFrame;
                var row = Row.init();
                var location: u64 = 0;
                try runInstructions(bytes, cie.instructions, cie, &row, &location, null, null);
                try cies.put(arena, record.offset, @intCast(start));
                try appendU32(&out, arena, 0);
                try appendU32(&out, arena, 0);
                try out.append(arena, 1);
                try out.appendSlice(arena, "zR");
                try out.appendSlice(arena, parsed.flags[0..parsed.flag_count]);
                try out.append(arena, 0);
                try appendUleb(&out, arena, cie.code_align);
                try appendSleb(&out, arena, cie.data_align);
                try appendUleb(&out, arena, cie.ra_column);
                try appendUleb(&out, arena, 1);
                try out.append(arena, fde_pointer_encoding);
                try out.appendSlice(arena, bytes[cie.instructions.offset..][0..cie.instructions.len]);
            },
            .fde => |fde| {
                if (fde.lsda != null) return error.UnsupportedEhFrame;
                const cie_out = cies.get(fde.cie_offset) orelse return error.InvalidEhFrame;
                const parsed = try readCieAt(bytes, fde.cie_offset);
                if (pointerWidth(fde.pc_begin.encoding) == null or fde.pc_begin.encoding & 0x70 != DW_EH_PE_pcrel) return error.UnsupportedEhFrame;
                const pc_range = std.math.cast(u32, fde.pc_range) orelse return error.UnsupportedEhFrame;
                var row = Row.init();
                var location: u64 = 0;
                try runInstructions(bytes, parsed.cie.instructions, parsed.cie, &row, &location, null, null);
                const initial = row;
                try runInstructions(bytes, fde.instructions, parsed.cie, &row, &location, null, initial);
                try appendU32(&out, arena, 0);
                try appendU32(&out, arena, @intCast(out.items.len - cie_out));
                try addresses.append(arena, .{ .out = @intCast(out.items.len), .in = fde.pc_begin.offset });
                try appendU32(&out, arena, 0);
                try appendU32(&out, arena, pc_range);
                try appendUleb(&out, arena, 0);
                try out.appendSlice(arena, bytes[fde.instructions.offset..][0..fde.instructions.len]);
            },
        }
        try finishRecord(&out, arena, start);
    }
    return .{ .bytes = out.items, .addresses = addresses.items };
}

/// Rewrite, in place, every PC-relative pointer in `bytes` (an `.eh_frame`
/// section that was at `from` and is copied to `to`) so it names the same
/// address from its new place. Absolute pointers are left as they are.
pub fn relocateSection(bytes: []u8, from: u64, to: u64) ReadError!void {
    const delta: i64 = @bitCast(to -% from);
    var it: Iterator = .{ .bytes = bytes };
    while (try it.next()) |record| {
        switch (record.kind) {
            .cie => |cie| if (cie.personality) |ptr| try movePointer(bytes, ptr, delta),
            .fde => |fde| {
                try movePointer(bytes, fde.pc_begin, delta);
                if (fde.lsda) |ptr| try movePointer(bytes, ptr, delta);
            },
        }
    }
}

/// A PC-relative pointer of an `.eh_frame` section, which a move of the
/// section rewrites (`appendMovedField`, `moveFields`).
pub const MovedField = extern struct {
    offset: u32,
    /// 2, 4 or 8 bytes.
    width: u32,
};

/// Append `ptr` to `fields` when a move of its section rewrites it: when it
/// is PC-relative.
pub fn appendMovedField(gpa: Allocator, fields: *std.ArrayList(MovedField), ptr: Pointer) (ReadError || Allocator.Error)!void {
    switch (ptr.encoding & 0x70) {
        0 => return,
        DW_EH_PE_pcrel => {},
        else => return error.UnsupportedEhFrame,
    }
    const width = pointerWidth(ptr.encoding) orelse return error.UnsupportedEhFrame;
    try fields.append(gpa, .{ .offset = ptr.offset, .width = width });
}

/// Rewrite `fields` of `bytes`, records that moved `to -% from` bytes, as
/// `relocateSection` does. Returns false when a pointer no longer fits its
/// field.
pub fn moveFields(bytes: []u8, fields: []const MovedField, from: u64, to: u64) bool {
    const delta: i64 = @bitCast(to -% from);
    for (fields) |field| {
        const at = bytes[field.offset..];
        switch (field.width) {
            8 => std.mem.writeInt(i64, at[0..8], std.mem.readInt(i64, at[0..8], .little) -% delta, .little),
            4 => {
                const narrow = std.math.cast(i32, @as(i64, std.mem.readInt(i32, at[0..4], .little)) - delta) orelse return false;
                std.mem.writeInt(i32, at[0..4], narrow, .little);
            },
            2 => {
                const narrow = std.math.cast(i16, @as(i64, std.mem.readInt(i16, at[0..2], .little)) - delta) orelse return false;
                std.mem.writeInt(i16, at[0..2], narrow, .little);
            },
            else => unreachable, // `appendMovedField` records only 2, 4 and 8 byte pointers
        }
    }
    return true;
}

fn movePointer(bytes: []u8, ptr: Pointer, delta: i64) ReadError!void {
    switch (ptr.encoding & 0x70) {
        0 => return,
        DW_EH_PE_pcrel => {},
        else => return error.UnsupportedEhFrame,
    }
    const width = pointerWidth(ptr.encoding) orelse return error.UnsupportedEhFrame;
    const moved = readPointerValue(bytes, ptr) -% delta;
    const at = bytes[ptr.offset..];
    switch (width) {
        8 => std.mem.writeInt(u64, at[0..8], @bitCast(moved), .little),
        4 => {
            const narrow = std.math.cast(i32, moved) orelse return error.UnsupportedEhFrame;
            std.mem.writeInt(u32, at[0..4], @bitCast(narrow), .little);
        },
        2 => {
            const narrow = std.math.cast(i16, moved) orelse return error.UnsupportedEhFrame;
            std.mem.writeInt(u16, at[0..2], @bitCast(narrow), .little);
        },
        else => unreachable, // pointerWidth returns 2, 4 or 8
    }
}

// Evaluating CFA rows, for walking a stack and for checking what an FDE says.

/// The rules of one CFA row for the registers this backend describes.
pub const Row = struct {
    cfa_reg: u64,
    cfa_offset: i64,
    /// Whether the CFA is the word stored at `cfa_reg` + `cfa_offset`
    /// (`CfaBase.stored`) rather than that address.
    cfa_stored: bool,
    /// Rules by DWARF register number, for numbers below 33.
    regs: [33]Rule,
    /// The registers whose value for the calling frame is not recoverable.
    /// The process's outermost frame says so of its return address.
    lost: std.StaticBitSet(33),

    fn init() Row {
        return .{ .cfa_reg = 0, .cfa_offset = 0, .cfa_stored = false, .regs = @splat(.same), .lost = .empty };
    }
};

/// The row an FDE's instructions give at `offset` bytes into its range.
pub fn rowAt(bytes: []const u8, fde: Fde, offset: u64) ReadError!Row {
    const parsed = try readCieAt(bytes, fde.cie_offset);
    var row = Row.init();
    var location: u64 = 0;
    _ = try runInstructions(bytes, parsed.cie.instructions, parsed.cie, &row, &location, null, null);
    const initial = row;
    _ = try runInstructions(bytes, fde.instructions, parsed.cie, &row, &location, offset, initial);
    return row;
}

fn runInstructions(bytes: []const u8, span: Span, cie: Cie, row: *Row, location: *u64, stop_at: ?u64, initial: ?Row) ReadError!void {
    var reader: Reader = .{ .bytes = bytes[0 .. span.offset + span.len], .at = span.offset };
    var stack: [8]Row = undefined;
    var depth: usize = 0;
    while (reader.at < reader.bytes.len) {
        const op = try reader.byte();
        const low = op & 0x3f;
        var advance: ?u64 = null;
        switch (@as(CfaPrimary, @fromBackingInt(@intCast(op >> 6)))) {
            .advance_loc => advance = @as(u64, low) * cie.code_align,
            .offset => setRule(row, low, .{ .at_cfa = @intCast(@as(i64, @intCast(try reader.uleb())) * cie.data_align) }),
            .restore => restoreRule(row, low, initial),
            .extended => switch (@as(CfaOp, @fromBackingInt(@intCast(op)))) {
                .nop => {},
                .set_loc => return error.UnsupportedEhFrame,
                .advance_loc1 => advance = @as(u64, try reader.byte()) * cie.code_align,
                .advance_loc2 => advance = @as(u64, try reader.int(u16)) * cie.code_align,
                .advance_loc4 => advance = @as(u64, try reader.int(u32)) * cie.code_align,
                .offset_extended => {
                    const reg = try reader.uleb();
                    setRule(row, reg, .{ .at_cfa = @intCast(@as(i64, @intCast(try reader.uleb())) * cie.data_align) });
                },
                .offset_extended_sf => {
                    const reg = try reader.uleb();
                    setRule(row, reg, .{ .at_cfa = @intCast(try reader.sleb() * cie.data_align) });
                },
                .restore_extended => restoreRule(row, try reader.uleb(), initial),
                .undefined => {
                    const reg = try reader.uleb();
                    if (reg < row.regs.len) row.lost.set(@intCast(reg));
                },
                .same_value => setRule(row, try reader.uleb(), .same),
                .register => {
                    const reg = try reader.uleb();
                    setRule(row, reg, .{ .reg = @intCast(try reader.uleb()) });
                },
                .expression => {
                    const reg = try reader.uleb();
                    setRule(row, reg, .{ .at_reg = try readExpression(&reader, .address) });
                },
                .remember_state => {
                    if (depth == stack.len) return error.UnsupportedEhFrame;
                    stack[depth] = row.*;
                    depth += 1;
                },
                .restore_state => {
                    if (depth == 0) return error.InvalidEhFrame;
                    depth -= 1;
                    row.* = stack[depth];
                },
                .def_cfa => {
                    row.cfa_reg = try reader.uleb();
                    row.cfa_offset = @intCast(try reader.uleb());
                    row.cfa_stored = false;
                },
                .def_cfa_sf => {
                    row.cfa_reg = try reader.uleb();
                    row.cfa_offset = try reader.sleb() * cie.data_align;
                    row.cfa_stored = false;
                },
                // These change one part of a register and offset, which a CFA
                // from an expression has not got.
                .def_cfa_register => {
                    if (row.cfa_stored) return error.InvalidEhFrame;
                    row.cfa_reg = try reader.uleb();
                },
                .def_cfa_offset => {
                    if (row.cfa_stored) return error.InvalidEhFrame;
                    row.cfa_offset = @intCast(try reader.uleb());
                },
                .def_cfa_offset_sf => {
                    if (row.cfa_stored) return error.InvalidEhFrame;
                    row.cfa_offset = try reader.sleb() * cie.data_align;
                },
                .def_cfa_expression => {
                    const place = try readExpression(&reader, .word_at);
                    row.cfa_reg = place.reg;
                    row.cfa_offset = place.offset;
                    row.cfa_stored = true;
                },
                .GNU_args_size => _ = try reader.uleb(),
                .val_offset, .val_offset_sf, .val_expression, _ => return error.UnsupportedEhFrame,
            },
        }
        if (advance) |delta| {
            if (stop_at) |stop| if (location.* + delta > stop) return;
            location.* += delta;
        }
    }
}

/// Give `reg` the rule the CIE's initial instructions gave it.
fn restoreRule(row: *Row, reg: u64, initial: ?Row) void {
    if (reg >= row.regs.len) return;
    const from = initial orelse Row.init();
    const index: usize = @intCast(reg);
    row.regs[index] = from.regs[index];
    row.lost.setValue(index, from.lost.isSet(index));
}

/// Read the place in an expression `writeExpression` writes for `value`; any
/// other is `UnsupportedEhFrame`.
fn readExpression(reader: *Reader, value: ExpressionValue) ReadError!RegisterOffset {
    const length = try reader.uleb();
    const start = reader.at;
    const op = try reader.byte();
    if (op < DW_OP_breg0 or op >= DW_OP_breg0 + 32) return error.UnsupportedEhFrame;
    const offset = std.math.cast(i32, try reader.sleb()) orelse return error.UnsupportedEhFrame;
    switch (value) {
        .address => {},
        .word_at => if (try reader.byte() != DW_OP_deref) return error.UnsupportedEhFrame,
    }
    if (reader.at - start != length) return error.UnsupportedEhFrame;
    return .{ .reg = op - DW_OP_breg0, .offset = offset };
}

fn setRule(row: *Row, reg: u64, rule: Rule) void {
    if (reg >= row.regs.len) return;
    row.regs[@intCast(reg)] = rule;
    row.lost.unset(@intCast(reg));
}

// Tests

const testing = std.testing;

fn testFunctions(buf: *Encoder, gpa: Allocator, arena: Allocator, functions: []const Function) Allocator.Error![]u32 {
    var fields: std.ArrayList(u32) = .empty;
    const Ctx = struct {
        fields: *std.ArrayList(u32),
        arena: Allocator,
        fn site(ctx: @This(), field: u32, _: u32) Allocator.Error!void {
            try ctx.fields.append(ctx.arena, field);
        }
    };
    try encodeFunctions(gpa, arena, buf, functions, Ctx{ .fields = &fields, .arena = arena }, Ctx.site);
    return fields.items;
}

test "x86_64 frame rows follow the marks at every instruction" {
    const gpa = testing.allocator;
    var arena_state = std.heap.ArenaAllocator.init(gpa);
    defer arena_state.deinit();
    const arena = arena_state.allocator();

    const framed: FrameState = .{ .cfa_base = .fp, .cfa_offset = 16, .fp = .{ .at_cfa = -16 }, .ra = .{ .at_cfa = -8 }, .callee_saved = true };
    const marks = [_]FrameMark{
        .{ .offset = 1, .state = .{ .cfa_base = .sp, .cfa_offset = 16, .fp = .{ .at_cfa = -16 }, .ra = .{ .at_cfa = -8 }, .callee_saved = false } },
        .{ .offset = 4, .state = .{ .cfa_base = .fp, .cfa_offset = 16, .fp = .{ .at_cfa = -16 }, .ra = .{ .at_cfa = -8 }, .callee_saved = false } },
        .{ .offset = 12, .state = framed },
        .{ .offset = 40, .state = FrameState.entry(.x86_64) },
        .{ .offset = 41, .state = framed },
    };
    const functions = [_]Function{.{ .start = 0, .end = 60, .marks = &marks, .saved = SavedRegisters.of(.x86_64, 1 << 3 | 1 << 12, 0) }};
    var encoder: Encoder = .{ .isa = .x86_64 };
    defer encoder.deinit(gpa);
    _ = try testFunctions(&encoder, gpa, arena, &functions);

    var it: Iterator = .{ .bytes = encoder.out.items };
    _ = (try it.next()).?; // CIE
    const fde = (try it.next()).?.kind.fde;
    try testing.expectEqual(@as(u64, 60), fde.pc_range);

    const entry = try rowAt(encoder.out.items, fde, 0);
    try testing.expectEqual(@as(u64, 7), entry.cfa_reg);
    try testing.expectEqual(@as(i64, 8), entry.cfa_offset);
    try testing.expectEqual(Rule{ .at_cfa = -8 }, entry.regs[16]);

    const pushed = try rowAt(encoder.out.items, fde, 3);
    try testing.expectEqual(@as(i64, 16), pushed.cfa_offset);
    try testing.expectEqual(Rule{ .at_cfa = -16 }, pushed.regs[6]);

    const body = try rowAt(encoder.out.items, fde, 20);
    try testing.expectEqual(@as(u64, 6), body.cfa_reg);
    try testing.expectEqual(Rule{ .at_cfa = -24 }, body.regs[3]);
    try testing.expectEqual(Rule{ .at_cfa = -32 }, body.regs[12]);

    const popped = try rowAt(encoder.out.items, fde, 40);
    try testing.expectEqual(@as(u64, 7), popped.cfa_reg);
    try testing.expectEqual(@as(i64, 8), popped.cfa_offset);
    try testing.expectEqual(Rule.same, popped.regs[6]);
    try testing.expectEqual(Rule.same, popped.regs[3]);

    const after = try rowAt(encoder.out.items, fde, 50);
    try testing.expectEqual(@as(u64, 6), after.cfa_reg);
    try testing.expectEqual(Rule{ .at_cfa = -24 }, after.regs[3]);
}

test "a row says when the return address is lost" {
    // A CIE whose initial rule saves the return address, and an FDE that
    // makes it undefined at once, restores the rule 4 bytes in, and makes it
    // undefined again 8 bytes in.
    const section = [_]u8{
        20, 0, 0, 0, 0,  0, 0, 0, 1, 'z', 'R', 0, 1,  0x78, 16, 1, 0x1b, 0x0c, 7,  8,    0x90, 1,    0,    0, //
        24, 0, 0, 0, 28, 0, 0, 0, 0, 0,   0,   0, 16, 0,    0,  0, 0,    0x07, 16, 0x44, 0xd0, 0x44, 0x07, 16,
        0,  0, 0, 0,
    };
    var it: Iterator = .{ .bytes = &section };
    _ = (try it.next()).?; // CIE
    const fde = (try it.next()).?.kind.fde;
    const undefined_at_entry = try rowAt(&section, fde, 0);
    try testing.expect(undefined_at_entry.lost.isSet(16));
    const restored = try rowAt(&section, fde, 4);
    try testing.expect(!restored.lost.isSet(16));
    try testing.expectEqual(Rule{ .at_cfa = -8 }, restored.regs[16]);
    const undefined_again = try rowAt(&section, fde, 8);
    try testing.expect(undefined_again.lost.isSet(16));
    try testing.expect(!undefined_again.lost.isSet(6));
}

test "arm32 rows give a CFA on any register or stored in memory, and registers saved relative to one" {
    const gpa = testing.allocator;
    var arena_state = std.heap.ArenaAllocator.init(gpa);
    defer arena_state.deinit();

    // The frame: the entry sp, the caller's fp and the return address are
    // stored from fp up, and r4 and r10 are saved below it.
    const framed: FrameState = .{
        .cfa_base = .{ .stored = .{ .reg = 11, .offset = 8 } },
        .cfa_offset = 0,
        .fp = .{ .at_reg = .{ .reg = 11, .offset = 0 } },
        .ra = .{ .at_reg = .{ .reg = 11, .offset = 4 } },
        .callee_saved = true,
    };
    // A tail call: the caller's fp and the return address are two words
    // above sp, then are popped while r12 is the callee's entry sp.
    const moving: FrameState = .{
        .cfa_base = .{ .reg = 0 },
        .cfa_offset = 0,
        .fp = .{ .at_reg = .{ .reg = 13, .offset = 4 } },
        .ra = .{ .at_reg = .{ .reg = 13, .offset = 8 } },
        .callee_saved = false,
    };
    const popped: FrameState = .{ .cfa_base = .{ .reg = 12 }, .cfa_offset = -200, .fp = .same, .ra = .same, .callee_saved = false };
    const marks = [_]FrameMark{
        .{ .offset = 4, .state = framed },
        .{ .offset = 8, .state = moving },
        .{ .offset = 12, .state = popped },
        .{ .offset = 16, .state = FrameState.entry(.arm32) },
    };
    const functions = [_]Function{.{ .start = 0, .end = 20, .marks = &marks, .saved = SavedRegisters.of(.arm32, 1 << 4 | 1 << 10, 0) }};
    var encoder: Encoder = .{ .isa = .arm32 };
    defer encoder.deinit(gpa);
    _ = try testFunctions(&encoder, gpa, arena_state.allocator(), &functions);
    for ([_][]const u8{
        &.{ 0x0f, 3, 0x7b, 8, 0x06 }, // DW_CFA_def_cfa_expression, 3 bytes: DW_OP_breg11 8, DW_OP_deref
        &.{ 0x10, 4, 2, 0x7b, 0x7c }, // DW_CFA_expression r4, 2 bytes: DW_OP_breg11 -4
        &.{ 0x10, 10, 2, 0x7b, 0x64 }, // DW_CFA_expression r10, 2 bytes: DW_OP_breg11 -28
        &.{ 0x10, 14, 2, 0x7d, 8 }, // DW_CFA_expression r14, 2 bytes: DW_OP_breg13 8
    }) |instruction| try testing.expect(std.mem.find(u8, encoder.out.items, instruction) != null);

    var it: Iterator = .{ .bytes = encoder.out.items };
    _ = (try it.next()).?; // CIE
    const fde = (try it.next()).?.kind.fde;
    const Want = struct { offset: u64, cfa_reg: u64, cfa_offset: i64, cfa_stored: bool, fp: Rule, lr: Rule, r4: Rule, r10: Rule };
    for ([_]Want{
        .{ .offset = 0, .cfa_reg = 13, .cfa_offset = 0, .cfa_stored = false, .fp = .same, .lr = .same, .r4 = .same, .r10 = .same },
        .{ .offset = 4, .cfa_reg = 11, .cfa_offset = 8, .cfa_stored = true, .fp = framed.fp, .lr = framed.ra, .r4 = .{ .at_reg = .{ .reg = 11, .offset = -4 } }, .r10 = .{ .at_reg = .{ .reg = 11, .offset = -28 } } },
        .{ .offset = 8, .cfa_reg = 0, .cfa_offset = 0, .cfa_stored = false, .fp = moving.fp, .lr = moving.ra, .r4 = .same, .r10 = .same },
        .{ .offset = 12, .cfa_reg = 12, .cfa_offset = -200, .cfa_stored = false, .fp = .same, .lr = .same, .r4 = .same, .r10 = .same },
        .{ .offset = 16, .cfa_reg = 13, .cfa_offset = 0, .cfa_stored = false, .fp = .same, .lr = .same, .r4 = .same, .r10 = .same },
    }) |want| {
        const row = try rowAt(encoder.out.items, fde, want.offset);
        try testing.expectEqual(want, Want{ .offset = want.offset, .cfa_reg = row.cfa_reg, .cfa_offset = row.cfa_offset, .cfa_stored = row.cfa_stored, .fp = row.regs[11], .lr = row.regs[14], .r4 = row.regs[4], .r10 = row.regs[10] });
    }
}

test "a function nested in another's range splits it into fragments" {
    const gpa = testing.allocator;
    var arena_state = std.heap.ArenaAllocator.init(gpa);
    defer arena_state.deinit();
    const arena = arena_state.allocator();
    const framed: FrameState = .{ .cfa_base = .fp, .cfa_offset = 64, .fp = .{ .at_cfa = -64 }, .ra = .{ .at_cfa = -56 }, .callee_saved = false };
    const outer_marks = [_]FrameMark{.{ .offset = 8, .state = framed }};
    const functions = [_]Function{
        .{ .start = 0, .end = 100, .marks = &outer_marks, .saved = .{} },
        .{ .start = 40, .end = 60, .marks = &.{}, .saved = .{} },
    };
    const pieces = try fragments(arena, .aarch64, &functions);
    try testing.expectEqual(@as(usize, 3), pieces.len);
    try testing.expectEqual(@as(u32, 0), pieces[0].start);
    try testing.expectEqual(@as(u32, 40), pieces[0].end);
    try testing.expectEqual(@as(u32, 40), pieces[1].start);
    try testing.expect(pieces[1].initial.eql(FrameState.entry(.aarch64)));
    try testing.expectEqual(@as(u32, 60), pieces[2].start);
    try testing.expect(pieces[2].initial.eql(framed));
}

test "moving a section keeps every PC-relative pointer's target" {
    const gpa = testing.allocator;
    var arena_state = std.heap.ArenaAllocator.init(gpa);
    defer arena_state.deinit();
    const arena = arena_state.allocator();
    const functions = [_]Function{
        .{ .start = 0, .end = 16, .marks = &.{}, .saved = .{} },
        .{ .start = 16, .end = 32, .marks = &.{}, .saved = .{} },
    };
    var encoder: Encoder = .{ .isa = .x86_64 };
    defer encoder.deinit(gpa);
    const fields = try testFunctions(&encoder, gpa, arena, &functions);
    // The section sits at 0x10000, the code at 0x1000.
    const section: u64 = 0x10000;
    for (fields, [_]u64{ 0x1000, 0x1010 }) |field, target| {
        const value: i32 = @intCast(@as(i64, @intCast(target)) - @as(i64, @intCast(section + field)));
        std.mem.writeInt(i32, encoder.out.items[field..][0..4], value, .little);
    }
    try relocateSection(encoder.out.items, section, 0x200000);
    var it: Iterator = .{ .bytes = encoder.out.items };
    var targets: std.ArrayList(u64) = .empty;
    while (try it.next()) |record| switch (record.kind) {
        .cie => {},
        .fde => |fde| try targets.append(arena, try pointerTarget(encoder.out.items, 0x200000, fde.pc_begin)),
    };
    try testing.expectEqualSlices(u64, &.{ 0x1000, 0x1010 }, targets.items);
}
