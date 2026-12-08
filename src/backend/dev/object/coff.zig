//! COFF object file writer for the dev backend.
//!
//! This module writes COFF (Common Object File Format) object files for Windows
//! from generated machine code and relocations. It produces relocatable object
//! files (.obj) that can be linked with other objects to create executables.
//!
//! Reference: https://docs.microsoft.com/en-us/windows/win32/debug/pe-format

const std = @import("std");
const invariant = @import("base").invariant;
const Allocator = std.mem.Allocator;
const FunctionRelocationKind = @import("../Relocation.zig").FunctionRelocationKind;
const DataRelocationKind = @import("../Relocation.zig").DataRelocationKind;
const object = @import("mod.zig");
const DebugReloc = object.DebugReloc;
const UnitImage = @import("../UnitImage.zig");

/// COFF file format constants
const COFF = struct {
    // Machine types
    const IMAGE_FILE_MACHINE_AMD64 = 0x8664;
    const IMAGE_FILE_MACHINE_ARM64 = 0xAA64;

    // Section flags
    const IMAGE_SCN_CNT_CODE = 0x00000020;
    const IMAGE_SCN_CNT_INITIALIZED_DATA = 0x00000040;
    const IMAGE_SCN_CNT_UNINITIALIZED_DATA = 0x00000080;
    const IMAGE_SCN_MEM_WRITE = 0x80000000;
    const IMAGE_SCN_MEM_EXECUTE = 0x20000000;
    const IMAGE_SCN_MEM_READ = 0x40000000;
    const IMAGE_SCN_ALIGN_4BYTES = 0x00300000;
    const IMAGE_SCN_ALIGN_16BYTES = 0x00500000;
    const IMAGE_SCN_ALIGN_1BYTES = 0x00100000;
    const IMAGE_SCN_MEM_DISCARDABLE = 0x02000000;
    /// The section has more than 0xFFFF relocations: the header count is
    /// 0xFFFF and the first relocation entry's address field holds the
    /// real count (including that entry).
    const IMAGE_SCN_LNK_NRELOC_OVFL = 0x01000000;

    // Symbol storage class
    const IMAGE_SYM_CLASS_EXTERNAL = 2;
    const IMAGE_SYM_CLASS_STATIC = 3;

    // Symbol type
    const IMAGE_SYM_TYPE_NULL = 0;
    const IMAGE_SYM_DTYPE_FUNCTION = 0x20;

    // Special section numbers
    const IMAGE_SYM_UNDEFINED = 0;

    // x86_64 relocation types
    const IMAGE_REL_AMD64_ADDR64 = 0x0001;
    const IMAGE_REL_AMD64_ADDR32 = 0x0002;
    const IMAGE_REL_AMD64_REL32 = 0x0004;
    const IMAGE_REL_AMD64_ADDR32NB = 0x0003; // 32-bit address w/o base (RVA)
    const IMAGE_REL_AMD64_SECREL = 0x000B; // 32-bit offset from the target section start

    // ARM64 relocation types
    const IMAGE_REL_ARM64_ADDR32NB = 0x0002; // 32-bit address w/o base (RVA)
    const IMAGE_REL_ARM64_BRANCH26 = 0x0003;
    const IMAGE_REL_ARM64_PAGEBASE_REL21 = 0x0004;
    const IMAGE_REL_ARM64_PAGEOFFSET_12A = 0x0006;
    const IMAGE_REL_ARM64_ADDR64 = 0x000E;
    const IMAGE_REL_ARM64_SECREL = 0x0008; // 32-bit offset from the target section start

    // x64 Unwind operation codes
    const UWOP_PUSH_NONVOL = 0; // Push a nonvolatile register
    const UWOP_ALLOC_LARGE = 1; // Allocate large stack area
    const UWOP_ALLOC_SMALL = 2; // Allocate small stack area (8-128 bytes)
    const UWOP_SET_FPREG = 3; // Set frame pointer register

    // x64 register numbers for unwind info
    const UNWIND_REG_RBP = 5;
};

/// COFF File Header (20 bytes)
const CoffHeader = extern struct {
    machine: u16,
    number_of_sections: u16,
    time_date_stamp: u32 = 0,
    pointer_to_symbol_table: u32,
    number_of_symbols: u32,
    /// Object files have no optional header.
    size_of_optional_header: u16 = 0,
    characteristics: u16 = 0,
};

/// COFF Section Header (40 bytes)
const SectionHeader = extern struct {
    name: [8]u8,
    /// The virtual extent is unused in object files.
    virtual_size: u32 = 0,
    virtual_address: u32 = 0,
    size_of_raw_data: u32,
    pointer_to_raw_data: u32 = 0,
    pointer_to_relocations: u32 = 0,
    pointer_to_line_numbers: u32 = 0,
    number_of_relocations: u16 = 0,
    number_of_line_numbers: u16 = 0,
    characteristics: u32,
};

/// COFF Symbol Table Entry (18 bytes)
/// Note: We cannot use this struct directly with asBytes due to padding.
/// Use writeSymbol() to write exactly 18 bytes.
const CoffSymbol = struct {
    name_bytes: [8]u8, // Either short name or (zeroes:u32, offset:u32)
    value: u32,
    section_number: i16,
    type: u16,
    storage_class: u8,
    number_of_aux_symbols: u8,

    fn setShortName(self: *CoffSymbol, name: []const u8) void {
        @memset(&self.name_bytes, 0);
        @memcpy(self.name_bytes[0..name.len], name);
    }

    fn setLongName(self: *CoffSymbol, str_offset: u32) void {
        // First 4 bytes are zeroes (indicates long name)
        std.mem.writeInt(u32, self.name_bytes[0..4], 0, .little);
        // Next 4 bytes are offset into string table
        std.mem.writeInt(u32, self.name_bytes[4..8], str_offset, .little);
    }

    fn writeToBuffer(self: *const CoffSymbol, buffer: *std.ArrayList(u8), allocator: std.mem.Allocator) Allocator.Error!void {
        // Write exactly 18 bytes
        try buffer.appendSlice(allocator, &self.name_bytes); // 8 bytes
        var value_bytes: [4]u8 = undefined;
        std.mem.writeInt(u32, &value_bytes, self.value, .little);
        try buffer.appendSlice(allocator, &value_bytes); // 4 bytes
        var section_bytes: [2]u8 = undefined;
        std.mem.writeInt(i16, &section_bytes, self.section_number, .little);
        try buffer.appendSlice(allocator, &section_bytes); // 2 bytes
        var type_bytes: [2]u8 = undefined;
        std.mem.writeInt(u16, &type_bytes, self.type, .little);
        try buffer.appendSlice(allocator, &type_bytes); // 2 bytes
        try buffer.append(allocator, self.storage_class); // 1 byte
        try buffer.append(allocator, self.number_of_aux_symbols); // 1 byte
        // Total: 18 bytes
    }
};

/// Target architecture for COFF generation
pub const Architecture = enum {
    x86_64,
    aarch64,

    fn machine(self: Architecture) u16 {
        return switch (self) {
            .x86_64 => COFF.IMAGE_FILE_MACHINE_AMD64,
            .aarch64 => COFF.IMAGE_FILE_MACHINE_ARM64,
        };
    }

    fn absolutePointerRelocType(self: Architecture) u16 {
        return switch (self) {
            .x86_64 => COFF.IMAGE_REL_AMD64_ADDR64,
            .aarch64 => COFF.IMAGE_REL_ARM64_ADDR64,
        };
    }
};

/// Symbol definition for the object file
pub const Symbol = struct {
    name: []const u8,
    section: Section,
    offset: u32,
    is_global: bool,
    is_function: bool,
};

/// Function info for generating Windows unwind data.
/// This is required for proper exception handling and debugger stack walking.
pub const FunctionInfo = struct {
    start_offset: u32, // Offset of function start in .text
    end_offset: u32, // Offset of function end in .text (one past last byte)
    prologue_size: u32, // Size of function prologue in bytes
    frame_reg_offset: u8, // Offset of frame register from RSP (scaled by 16)
    uses_frame_pointer: bool, // Whether function uses RBP as frame pointer
    stack_alloc: u32, // Stack allocation size (for UWOP_ALLOC_*)
    frame_size: u32 = 0, // Full AArch64 frame size
    callee_saved_mask: u32 = 0, // AArch64 callee-saved register mask
    epilogue_offset: u32 = 0, // AArch64 epilogue offset from function start
    has_epilogue: bool = true, // Whether `epilogue_offset` names an epilogue inside this range
};

fn functionRangeLessThan(_: void, lhs: FunctionInfo, rhs: FunctionInfo) bool {
    if (lhs.start_offset != rhs.start_offset) return lhs.start_offset < rhs.start_offset;
    // An enclosing range sorts ahead of the ranges nested inside it.
    return lhs.end_offset > rhs.end_offset;
}

/// Rewrite `functions` so no two ranges overlap, which is what Windows unwind
/// tables require: every code address must map to exactly one entry.
///
/// Code generation emits some functions inside an enclosing function's byte
/// range (a helper compiled partway through a procedure body lands between
/// that body's instructions), so an enclosing range is cut into the fragments
/// it actually owns. The fragment holding the entry point keeps the real
/// prologue; a later fragment runs with the frame already established, which
/// a zero prologue size describes exactly. The epilogue scope travels to
/// whichever fragment contains it, rebased onto that fragment's start.
///
/// The result is sorted by start offset. Caller owns the returned slice.
pub fn splitNestedFunctions(
    allocator: Allocator,
    functions: []const FunctionInfo,
) Allocator.Error![]FunctionInfo {
    var result: std.ArrayList(FunctionInfo) = .empty;
    errdefer result.deinit(allocator);
    // Ranges are cut into fragments in place: sorting puts enclosing ranges
    // first, and ranges only ever nest or sit apart, so the ranges still open
    // at a range's start are exactly the ones enclosing it, innermost on top.
    // Each open range's next fragment starts at its cursor, and fragments come
    // out in ascending order.
    const Open = struct { function: FunctionInfo, cursor: u32 };
    var open: std.ArrayList(Open) = .empty;
    defer open.deinit(allocator);
    const sorted = try allocator.dupe(FunctionInfo, functions);
    defer allocator.free(sorted);
    std.mem.sort(FunctionInfo, sorted, {}, functionRangeLessThan);
    for (sorted) |function| {
        while (open.items.len > 0 and open.items[open.items.len - 1].function.end_offset <= function.start_offset) {
            const done = open.pop().?;
            try appendFunctionFragment(allocator, &result, done.function, done.cursor, done.function.end_offset);
        }
        if (open.items.len > 0) {
            const enclosing = &open.items[open.items.len - 1];
            if (function.end_offset > enclosing.cursor) {
                try appendFunctionFragment(allocator, &result, enclosing.function, enclosing.cursor, function.start_offset);
                enclosing.cursor = function.end_offset;
            }
        }
        try open.append(allocator, .{ .function = function, .cursor = function.start_offset });
    }
    while (open.pop()) |done| {
        try appendFunctionFragment(allocator, &result, done.function, done.cursor, done.function.end_offset);
    }
    return result.toOwnedSlice(allocator);
}

fn appendFunctionFragment(
    allocator: Allocator,
    out: *std.ArrayList(FunctionInfo),
    function: FunctionInfo,
    start: u32,
    end: u32,
) Allocator.Error!void {
    if (start >= end) return;

    const holds_entry = start == function.start_offset;
    const epilogue_start = function.start_offset + function.epilogue_offset;
    const holds_epilogue = function.has_epilogue and epilogue_start >= start and epilogue_start < end;

    var fragment = function;
    fragment.start_offset = start;
    fragment.end_offset = end;
    fragment.prologue_size = if (holds_entry) function.prologue_size else 0;
    fragment.has_epilogue = holds_epilogue;
    fragment.epilogue_offset = if (holds_epilogue) epilogue_start - start else 0;
    try out.append(allocator, fragment);
}

/// Section types
pub const Section = enum {
    text,
    data,
    rdata,
    bss,
    undef, // External symbol
};

/// COFF object file writer
pub const CoffWriter = struct {
    const Self = @This();

    allocator: Allocator,
    arch: Architecture,

    // Borrowed section contents, valid until write completes
    text: []const u8,
    rdata: UnitImage.PiecedBytes,
    /// Size of `.bss`, which the file declares without storing bytes.
    zero_fill_size: u64,

    // Symbol table
    symbols: std.ArrayList(Symbol),

    // Relocations for .text section
    text_relocs: std.ArrayList(TextReloc),
    rdata_relocs: std.ArrayList(DataReloc),

    // String table (for long symbol names)
    strtab: std.ArrayList(u8),

    // Function info for unwind data.
    functions: std.ArrayList(FunctionInfo),

    /// DWARF debug sections. Address fields inside them are zero; their
    /// relocations say what each one refers to. COFF relocations carry no
    /// addend, so each addend is written into the output copy of the field it
    /// relocates.
    debug: object.DebugSections = .{},

    const TextReloc = struct {
        offset: u32, // Offset in .text where relocation applies
        symbol_idx: u32, // Index into symbol table
        reloc_type: u16, // Relocation type
    };

    const DataReloc = struct { offset: u32, symbol_idx: u32, addend: i64 };

    pub fn init(allocator: Allocator, arch: Architecture) Allocator.Error!Self {
        var self = Self{
            .allocator = allocator,
            .arch = arch,
            .text = &.{},
            .rdata = .{},
            .zero_fill_size = 0,
            .symbols = .empty,
            .text_relocs = .empty,
            .rdata_relocs = .empty,
            .strtab = .empty,
            .functions = .empty,
        };

        // String table starts with 4-byte size (will be filled in later)
        // We use a placeholder for now
        try self.strtab.appendSlice(allocator, &[_]u8{ 0, 0, 0, 0 });

        return self;
    }

    pub fn deinit(self: *Self) void {
        self.symbols.deinit(self.allocator);
        self.text_relocs.deinit(self.allocator);
        self.rdata_relocs.deinit(self.allocator);
        self.strtab.deinit(self.allocator);
        self.functions.deinit(self.allocator);
    }

    /// Borrow the code section contents until write completes
    pub fn setCode(self: *Self, code: []const u8) void {
        self.text = code;
    }

    /// Borrow read-only data section contents until write completes.
    pub fn setZeroFill(self: *Self, size: u64) void {
        self.zero_fill_size = size;
    }

    pub fn setRodata(self: *Self, rodata: UnitImage.PiecedBytes) void {
        self.rdata = rodata;
    }

    /// Add a symbol to the object file
    pub fn addSymbol(self: *Self, symbol: Symbol) Allocator.Error!u32 {
        const idx: u32 = @intCast(self.symbols.items.len);
        try self.symbols.append(self.allocator, symbol);
        return idx;
    }

    /// Add an external symbol reference
    pub fn addExternalSymbol(self: *Self, name: []const u8) Allocator.Error!u32 {
        return self.addSymbol(.{
            .name = name,
            .section = .undef,
            .offset = 0,
            .is_global = true,
            .is_function = true,
        });
    }

    /// Add a relocation to the text section
    pub fn addTextRelocation(self: *Self, offset: u32, symbol_idx: u32, kind: FunctionRelocationKind) Allocator.Error!void {
        std.debug.assert(self.arch == switch (kind) {
            .x86_call_rel32 => Architecture.x86_64,
            .aarch64_call26 => Architecture.aarch64,
        });
        try self.text_relocs.append(self.allocator, .{
            .offset = offset,
            .symbol_idx = symbol_idx,
            .reloc_type = switch (kind) {
                .x86_call_rel32 => COFF.IMAGE_REL_AMD64_REL32,
                .aarch64_call26 => COFF.IMAGE_REL_ARM64_BRANCH26,
            },
        });
    }

    /// Add a data-symbol relocation to the text section.
    pub fn addTextDataRelocation(self: *Self, offset: u32, symbol_idx: u32, kind: DataRelocationKind) Allocator.Error!void {
        const reloc_type: u16 = switch (kind) {
            .abs64 => self.arch.absolutePointerRelocType(),
            .rel32 => switch (self.arch) {
                .x86_64 => COFF.IMAGE_REL_AMD64_REL32,
                .aarch64 => invariant("COFF invariant violated: rel32 data relocation in aarch64 code, which emits page21 and pageoff12", .{}),
            },
            .page21 => switch (self.arch) {
                .x86_64 => invariant("COFF invariant violated: page21 data relocation in x86_64 code, which emits rel32", .{}),
                .aarch64 => COFF.IMAGE_REL_ARM64_PAGEBASE_REL21,
            },
            .pageoff12 => switch (self.arch) {
                .x86_64 => invariant("COFF invariant violated: pageoff12 data relocation in x86_64 code, which emits rel32", .{}),
                .aarch64 => COFF.IMAGE_REL_ARM64_PAGEOFFSET_12A,
            },
            // The field's own bytes hold the addend, as for every COFF
            // absolute field.
            .abs32_field => switch (self.arch) {
                .x86_64 => COFF.IMAGE_REL_AMD64_ADDR32,
                .aarch64 => invariant("COFF invariant violated: abs32_field data relocation in aarch64 code, which only an x86_64 test unit emits", .{}),
            },
            .abs64_field => self.arch.absolutePointerRelocType(),
        };
        try self.text_relocs.append(self.allocator, .{
            .offset = offset,
            .symbol_idx = symbol_idx,
            .reloc_type = reloc_type,
        });
    }

    /// Add an absolute pointer relocation to the read-only data section.
    pub fn addRdataRelocation(self: *Self, offset: u32, symbol_idx: u32, addend: i64) Allocator.Error!void {
        if (offset + 8 > self.rdata.len) invariant("COFF invariant violated: rdata relocation at offset {d} exceeds rdata length {d}", .{ offset, self.rdata.len });
        try self.rdata_relocs.append(self.allocator, .{
            .offset = offset,
            .symbol_idx = symbol_idx,
            .addend = addend,
        });
    }

    /// Add function info for unwind data generation (Windows x64)
    /// This must be called for each function to enable proper exception handling.
    pub fn addFunctionInfo(self: *Self, info: FunctionInfo) Allocator.Error!void {
        try self.functions.append(self.allocator, info);
    }

    /// Add a string to the string table, return its offset
    /// COFF string table offsets start at 4 (after the size field)
    fn addString(self: *Self, str: []const u8) Allocator.Error!u32 {
        const offset: u32 = @intCast(self.strtab.items.len);
        try self.strtab.appendSlice(self.allocator, str);
        try self.strtab.append(self.allocator, 0); // Null terminator
        return offset;
    }

    /// Write a COFF relocation entry (10 bytes) manually to avoid struct padding issues
    fn writeRelocation(output: *std.ArrayList(u8), virtual_address: u32, symbol_idx: u32, reloc_type: u16) void {
        var buf: [10]u8 = undefined;
        std.mem.writeInt(u32, buf[0..4], virtual_address, .little);
        std.mem.writeInt(u32, buf[4..8], symbol_idx, .little);
        std.mem.writeInt(u16, buf[8..10], reloc_type, .little);
        output.appendSliceAssumeCapacity(&buf);
    }

    fn pdataEntrySize(self: *const Self) u32 {
        return switch (self.arch) {
            .x86_64 => 12,
            .aarch64 => 8,
        };
    }

    fn pdataRelocCountPerFunction(self: *const Self) u32 {
        return switch (self.arch) {
            .x86_64 => 3,
            .aarch64 => 2,
        };
    }

    fn addr32NbRelocType(self: *const Self) u16 {
        return switch (self.arch) {
            .x86_64 => COFF.IMAGE_REL_AMD64_ADDR32NB,
            .aarch64 => COFF.IMAGE_REL_ARM64_ADDR32NB,
        };
    }

    fn x64UnwindSize(func: FunctionInfo) u32 {
        var code_count: u32 = 0;
        if (func.uses_frame_pointer) {
            code_count += 1; // UWOP_SET_FPREG
            code_count += 1; // UWOP_PUSH_NONVOL for RBP
        }
        if (func.stack_alloc > 0) {
            if (func.stack_alloc <= 128) {
                code_count += 1; // UWOP_ALLOC_SMALL
            } else if (func.stack_alloc <= 512 * 1024 - 8) {
                code_count += 2; // UWOP_ALLOC_LARGE with 1 extra slot
            } else {
                code_count += 3; // UWOP_ALLOC_LARGE with 2 extra slots
            }
        }
        const codes_size = (code_count * 2 + 3) & ~@as(u32, 3);
        return 4 + codes_size;
    }

    fn appendArm64AllocCode(self: *Self, codes: *std.ArrayList(u8), size: u32) Allocator.Error!void {
        if (size == 0 or size % 16 != 0) {
            invariant("COFF invariant violated: ARM64 stack allocation must be non-zero and 16-byte aligned, got {d}", .{size});
        }

        const scaled = size / 16;
        if (scaled < 32) {
            try codes.append(self.allocator, @intCast(scaled));
        } else if (scaled < 2048) {
            try codes.append(self.allocator, @as(u8, 0xC0) | @as(u8, @intCast(scaled >> 8)));
            try codes.append(self.allocator, @truncate(scaled));
        } else {
            if (scaled >= (1 << 24)) {
                invariant("COFF invariant violated: ARM64 stack allocation too large for one unwind code, got {d}", .{size});
            }
            try codes.append(self.allocator, 0xE0);
            try codes.append(self.allocator, @truncate(scaled >> 16));
            try codes.append(self.allocator, @truncate(scaled >> 8));
            try codes.append(self.allocator, @truncate(scaled));
        }
    }

    fn appendArm64SaveFplr(self: *Self, codes: *std.ArrayList(u8), frame_size: u32) Allocator.Error!void {
        if (frame_size <= 504) {
            if (frame_size == 0 or frame_size % 8 != 0) {
                invariant("COFF invariant violated: ARM64 small frame must be a non-zero multiple of 8, got {d}", .{frame_size});
            }
            try codes.append(self.allocator, @as(u8, 0x80) | @as(u8, @intCast(frame_size / 8 - 1)));
        } else {
            try codes.append(self.allocator, 0x40);
        }
    }

    fn appendArm64AllocChunks(self: *Self, codes: *std.ArrayList(u8), frame_size: u32, with_probe_nops: bool) Allocator.Error!void {
        if (frame_size <= 504) return;

        if (frame_size < 4096 or !with_probe_nops) {
            try self.appendArm64AllocCode(codes, frame_size);
            return;
        }

        var chunks: std.ArrayList(u32) = .empty;
        defer chunks.deinit(self.allocator);

        var remaining = frame_size;
        while (remaining > 0) {
            const chunk = @min(remaining, 4096);
            try chunks.append(self.allocator, chunk);
            remaining -= chunk;
        }

        var index = chunks.items.len;
        while (index > 0) {
            index -= 1;
            try codes.append(self.allocator, 0xE3);
            try self.appendArm64AllocCode(codes, chunks.items[index]);
        }
    }

    fn appendArm64RegPair(self: *Self, codes: *std.ArrayList(u8), reg: u8, offset: u32) Allocator.Error!void {
        if (reg < 19 or reg > 28 or offset % 8 != 0 or offset / 8 > 63) {
            invariant("COFF invariant violated: ARM64 saved register pair x{d} at offset {d} is not encodable", .{ reg, offset });
        }

        const reg_delta = reg - 19;
        try codes.append(self.allocator, @as(u8, 0xC8) | @as(u8, @intCast(reg_delta >> 2)));
        try codes.append(self.allocator, (@as(u8, @intCast(reg_delta & 0x3)) << 6) | @as(u8, @intCast(offset / 8)));
    }

    fn arm64PairUsed(mask: u32, reg: u8) bool {
        return (mask & ((@as(u32, 1) << @intCast(reg)) | (@as(u32, 1) << @intCast(reg + 1)))) != 0;
    }

    const Arm64Pair = struct {
        reg: u8,
        offset: u32,
    };

    const arm64_pairs = [_]Arm64Pair{
        .{ .reg = 19, .offset = 16 },
        .{ .reg = 21, .offset = 32 },
        .{ .reg = 23, .offset = 48 },
        .{ .reg = 25, .offset = 64 },
        .{ .reg = 27, .offset = 80 },
    };

    fn appendArm64PairsReverse(self: *Self, codes: *std.ArrayList(u8), mask: u32) Allocator.Error!void {
        var index = arm64_pairs.len;
        while (index > 0) {
            index -= 1;
            const pair = arm64_pairs[index];
            if (arm64PairUsed(mask, pair.reg)) {
                try self.appendArm64RegPair(codes, pair.reg, pair.offset);
            }
        }
    }

    fn appendArm64PairsForward(self: *Self, codes: *std.ArrayList(u8), mask: u32) Allocator.Error!void {
        for (arm64_pairs) |pair| {
            if (arm64PairUsed(mask, pair.reg)) {
                try self.appendArm64RegPair(codes, pair.reg, pair.offset);
            }
        }
    }

    fn appendArm64BodySequence(self: *Self, codes: *std.ArrayList(u8), func: FunctionInfo) Allocator.Error!void {
        try self.appendArm64PairsReverse(codes, func.callee_saved_mask);
        if (func.uses_frame_pointer) {
            try codes.append(self.allocator, 0xE1);
        }
        try self.appendArm64SaveFplr(codes, func.frame_size);
        try self.appendArm64AllocChunks(codes, func.frame_size, true);
        try codes.append(self.allocator, 0xE4);
    }

    fn appendArm64EpilogueSequence(self: *Self, codes: *std.ArrayList(u8), func: FunctionInfo) Allocator.Error!void {
        try self.appendArm64PairsForward(codes, func.callee_saved_mask);
        try self.appendArm64SaveFplr(codes, func.frame_size);
        try self.appendArm64AllocChunks(codes, func.frame_size, false);
        try codes.append(self.allocator, 0xE4);
    }

    const Arm64UnwindData = struct {
        codes: std.ArrayList(u8),
        epilogue_index: u32,
        has_epilogue: bool,

        fn codeWords(self: *const Arm64UnwindData) u32 {
            return @intCast((self.codes.items.len + 3) / 4);
        }

        fn recordSize(self: *const Arm64UnwindData) u32 {
            const words = self.codeWords();
            const extended: u32 = if (words > 31) 4 else 0;
            const epilogue_scope: u32 = if (self.has_epilogue) 4 else 0;
            return 4 + extended + epilogue_scope + words * 4;
        }
    };

    fn buildArm64UnwindData(self: *Self, func: FunctionInfo) Allocator.Error!Arm64UnwindData {
        var codes: std.ArrayList(u8) = .empty;
        errdefer codes.deinit(self.allocator);

        if (func.frame_size == 0) {
            if (func.uses_frame_pointer or func.callee_saved_mask != 0) {
                invariant("COFF invariant violated: ARM64 function {d}-{d} has no frame size", .{ func.start_offset, func.end_offset });
            }
            // Pure frameless leaf function: single `end` (0xE4) code, no epilogue scope.
            try codes.append(self.allocator, 0xE4);
            return .{
                .codes = codes,
                .epilogue_index = 0,
                .has_epilogue = false,
            };
        }

        const effective_has_epilogue = func.has_epilogue and func.epilogue_offset > 0;
        try self.appendArm64BodySequence(&codes, func);
        const epilogue_index: u32 = @intCast(codes.items.len);
        // A fragment with no epilogue scope references no epilogue codes.
        if (effective_has_epilogue) try self.appendArm64EpilogueSequence(&codes, func);

        const code_words = @as(u32, @intCast((codes.items.len + 3) / 4));
        if (code_words > 255) {
            invariant("COFF invariant violated: ARM64 unwind code words exceed xdata limit: {d}", .{code_words});
        }

        return .{
            .codes = codes,
            .epilogue_index = epilogue_index,
            .has_epilogue = effective_has_epilogue,
        };
    }

    fn arm64XdataSize(self: *Self, func: FunctionInfo) Allocator.Error!u32 {
        var data = try self.buildArm64UnwindData(func);
        defer data.codes.deinit(self.allocator);
        return data.recordSize();
    }

    pub fn functionXdataSize(self: *Self, func: FunctionInfo) Allocator.Error!u32 {
        return switch (self.arch) {
            .x86_64 => x64UnwindSize(func),
            .aarch64 => try self.arm64XdataSize(func),
        };
    }

    pub fn appendFunctionXdata(self: *Self, output: *std.ArrayList(u8), func: FunctionInfo) Allocator.Error!void {
        switch (self.arch) {
            .x86_64 => {
                var unwind_codes: std.ArrayList(u8) = .empty;
                defer unwind_codes.deinit(self.allocator);

                const prolog_offset = std.math.cast(u8, func.prologue_size) orelse
                    invariant("COFF invariant violated: x64 prologue too large for UNWIND_INFO: {d}", .{func.prologue_size});

                if (func.stack_alloc > 0) {
                    if (func.stack_alloc <= 128) {
                        const op_info: u8 = @intCast((func.stack_alloc - 8) / 8);
                        try unwind_codes.append(self.allocator, prolog_offset);
                        try unwind_codes.append(self.allocator, (op_info << 4) | COFF.UWOP_ALLOC_SMALL);
                    } else if (func.stack_alloc <= 512 * 1024 - 8) {
                        try unwind_codes.append(self.allocator, prolog_offset);
                        try unwind_codes.append(self.allocator, COFF.UWOP_ALLOC_LARGE);
                        const size_scaled: u16 = @intCast(func.stack_alloc / 8);
                        try unwind_codes.append(self.allocator, @truncate(size_scaled));
                        try unwind_codes.append(self.allocator, @truncate(size_scaled >> 8));
                    } else {
                        try unwind_codes.append(self.allocator, prolog_offset);
                        try unwind_codes.append(self.allocator, (1 << 4) | COFF.UWOP_ALLOC_LARGE);
                        try unwind_codes.append(self.allocator, @truncate(func.stack_alloc));
                        try unwind_codes.append(self.allocator, @truncate(func.stack_alloc >> 8));
                        try unwind_codes.append(self.allocator, @truncate(func.stack_alloc >> 16));
                        try unwind_codes.append(self.allocator, @truncate(func.stack_alloc >> 24));
                    }
                }

                if (func.uses_frame_pointer) {
                    const set_fpreg_offset: u8 = if (prolog_offset > 4) 4 else prolog_offset;
                    try unwind_codes.append(self.allocator, set_fpreg_offset);
                    try unwind_codes.append(self.allocator, COFF.UWOP_SET_FPREG);
                    try unwind_codes.append(self.allocator, 1);
                    try unwind_codes.append(self.allocator, (COFF.UNWIND_REG_RBP << 4) | COFF.UWOP_PUSH_NONVOL);
                }

                const code_count: u8 = @intCast(unwind_codes.items.len / 2);
                const version_flags: u8 = 1;
                const frame_reg: u8 = if (func.uses_frame_pointer) COFF.UNWIND_REG_RBP else 0;
                const frame_offset: u8 = func.frame_reg_offset;

                try output.append(self.allocator, version_flags);
                try output.append(self.allocator, prolog_offset);
                try output.append(self.allocator, code_count);
                try output.append(self.allocator, (frame_offset << 4) | frame_reg);
                try output.appendSlice(self.allocator, unwind_codes.items);

                const total_size = 4 + unwind_codes.items.len;
                const padded_size = (total_size + 3) & ~@as(usize, 3);
                try output.appendNTimes(self.allocator, 0, padded_size - total_size);
            },
            .aarch64 => {
                var data = try self.buildArm64UnwindData(func);
                defer data.codes.deinit(self.allocator);

                const function_bytes = func.end_offset - func.start_offset;
                if (function_bytes % 4 != 0 or function_bytes / 4 > 0x3ffff) {
                    invariant("COFF invariant violated: ARM64 function length is not encodable: {d}", .{function_bytes});
                }

                const code_words = data.codeWords();
                const epilog_count: u32 = if (data.has_epilogue) 1 else 0;
                const extended = code_words > 31;
                const header_code_words: u32 = if (extended) 0 else code_words;
                const header_epilog_count: u32 = if (extended) 0 else epilog_count;
                const arm64_header =
                    (header_code_words << 27) |
                    (header_epilog_count << 22) |
                    (0 << 21) |
                    (0 << 20) |
                    (function_bytes / 4);
                var header_bytes: [4]u8 = undefined;
                std.mem.writeInt(u32, &header_bytes, arm64_header, .little);
                try output.appendSlice(self.allocator, &header_bytes);

                if (extended) {
                    const extension = (code_words << 16) | epilog_count;
                    var extension_bytes: [4]u8 = undefined;
                    std.mem.writeInt(u32, &extension_bytes, extension, .little);
                    try output.appendSlice(self.allocator, &extension_bytes);
                }

                if (data.has_epilogue) {
                    if (func.epilogue_offset % 4 != 0 or func.epilogue_offset / 4 > 0x3ffff or data.epilogue_index > 1023) {
                        invariant("COFF invariant violated: ARM64 epilogue scope is not encodable: offset={d} index={d}", .{ func.epilogue_offset, data.epilogue_index });
                    }

                    const epilog_scope = (data.epilogue_index << 22) | (func.epilogue_offset / 4);
                    var epilog_bytes: [4]u8 = undefined;
                    std.mem.writeInt(u32, &epilog_bytes, epilog_scope, .little);
                    try output.appendSlice(self.allocator, &epilog_bytes);
                }

                try output.appendSlice(self.allocator, data.codes.items);
                try output.appendNTimes(self.allocator, 0, code_words * 4 - data.codes.items.len);
            },
        }
    }

    /// How a section header describes `count` relocations. Past 0xFFFF the
    /// count moves into an extra leading relocation entry.
    const RelocCount = struct {
        header: u16,
        entries: u32,
        flags: u32,

        fn of(count: usize) RelocCount {
            if (count >= std.math.maxInt(u16)) return .{
                .header = std.math.maxInt(u16),
                .entries = @intCast(count + 1),
                .flags = COFF.IMAGE_SCN_LNK_NRELOC_OVFL,
            };
            return .{ .header = @intCast(count), .entries = @intCast(count), .flags = 0 };
        }
    };

    /// Name bytes for a section header: short names inline, longer ones as a
    /// reference into the string table. The reference is "/" and the decimal
    /// offset when that fits in the 8-byte field, and otherwise "//" and the
    /// offset as six big-endian base64 digits, which covers every u32 offset.
    fn sectionName(self: *Self, name: []const u8) Allocator.Error![8]u8 {
        var bytes: [8]u8 = std.mem.zeroes([8]u8);
        if (name.len <= 8) {
            @memcpy(bytes[0..name.len], name);
            return bytes;
        }
        var offset = try self.addString(name);
        if (offset <= 9_999_999) {
            bytes[0] = '/';
            _ = std.fmt.printInt(bytes[1..], offset, 10, .lower, .{});
            return bytes;
        }
        const alphabet = "ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz0123456789+/";
        bytes[0] = '/';
        bytes[1] = '/';
        var i: usize = bytes.len;
        while (i > 2) {
            i -= 1;
            bytes[i] = alphabet[offset % 64];
            offset /= 64;
        }
        return bytes;
    }

    fn debugRelocType(self: *const Self, width: object.DebugRelocWidth) u16 {
        return switch (width) {
            // Section-relative offsets (abbrev and line references).
            .four => switch (self.arch) {
                .x86_64 => COFF.IMAGE_REL_AMD64_SECREL,
                .aarch64 => COFF.IMAGE_REL_ARM64_SECREL,
            },
            // Full virtual addresses (code addresses).
            .eight => self.arch.absolutePointerRelocType(),
        };
    }

    /// Write a debug section's bytes, then store each relocation's addend
    /// into the field it relocates: the linker adds the target on top.
    fn appendDebugSection(output: *std.ArrayList(u8), bytes: []const u8, relocs: []const DebugReloc) void {
        const base = output.items.len;
        output.appendSliceAssumeCapacity(bytes);
        for (relocs) |rel| {
            const field = output.items[base + rel.section_offset ..];
            switch (rel.width) {
                .four => std.mem.writeInt(u32, field[0..4], @intCast(rel.addend), .little),
                .eight => std.mem.writeInt(u64, field[0..8], rel.addend, .little),
            }
        }
    }

    fn writeDebugRelocations(
        self: *const Self,
        output: *std.ArrayList(u8),
        relocs: []const DebugReloc,
        text_sym: u32,
        line_sym: u32,
        abbrev_sym: u32,
    ) void {
        const count = RelocCount.of(relocs.len);
        if (count.flags != 0) writeRelocation(output, count.entries, 0, 0);
        for (relocs) |rel| {
            const symbol_idx = switch (rel.target) {
                .text => text_sym,
                .debug_line => line_sym,
                .debug_abbrev => abbrev_sym,
            };
            writeRelocation(output, rel.section_offset, symbol_idx, self.debugRelocType(rel.width));
        }
    }

    fn debugSectionHeader(name: [8]u8, size: u32, offset: u32, reloc_offset: u32, relocs: RelocCount) SectionHeader {
        return .{
            .name = name,
            .size_of_raw_data = size,
            .pointer_to_raw_data = if (size > 0) offset else 0,
            .pointer_to_relocations = if (relocs.entries > 0) reloc_offset else 0,
            .number_of_relocations = relocs.header,
            .characteristics = COFF.IMAGE_SCN_CNT_INITIALIZED_DATA |
                COFF.IMAGE_SCN_MEM_READ |
                COFF.IMAGE_SCN_MEM_DISCARDABLE |
                COFF.IMAGE_SCN_ALIGN_1BYTES |
                relocs.flags,
        };
    }

    /// The object `write` encodes, in the form a unit image is built from:
    /// exactly what `UnitImage` reads back from the encoded bytes
    /// (`UnitImage.Object`), with `keep_debug` deciding whether the debug
    /// sections are kept as `UnitImage.BuildOptions` does. The text stays
    /// borrowed from the writer; the read-only data, the unwind tables and
    /// the debug sections are laid out in `arena` with the addends `write`
    /// stores in their fields.
    pub fn imageObject(self: *Self, arena: Allocator, keep_debug: bool) (Allocator.Error || UnitImage.BuildError)!UnitImage.Object {
        const functions = try splitNestedFunctions(arena, self.functions.items);
        const has_rdata = self.rdata.len > 0 or blk: {
            for (self.symbols.items) |symbol| {
                if (symbol.section == .rdata) break :blk true;
            }
            break :blk false;
        };
        const need_unwind = functions.len > 0;
        const has_debug = self.debug.info.len > 0;
        const has_bss = self.zero_fill_size > 0;
        const arm64 = self.arch == .aarch64;

        // Sections in `write`'s order; each `null` index is a section the
        // object does not declare.
        var sections: std.ArrayList(UnitImage.Section) = .empty;
        const debug_class = struct {
            fn of(keep: bool, class: UnitImage.SectionClass) UnitImage.SectionClass {
                return if (keep) class else .skip;
            }
        }.of;
        const text_index: u32 = 0;
        try sections.append(arena, .{ .class = .text, .bytes = self.text, .size = self.text.len, .addralign = 16 });
        var rdata_index: ?u32 = null;
        if (has_rdata) {
            const rdata = try arena.alloc(u8, @intCast(self.rdata.len));
            self.rdata.writeTo(rdata);
            for (self.rdata_relocs.items) |rel| std.mem.writeInt(i64, rdata[rel.offset..][0..8], rel.addend, .little);
            rdata_index = @intCast(sections.items.len);
            try sections.append(arena, .{ .class = .rodata, .bytes = rdata, .size = rdata.len, .addralign = 16 });
        }
        var pdata_index: ?u32 = null;
        var xdata_index: ?u32 = null;
        var xdata_offsets: []u32 = &.{};
        if (need_unwind) {
            var xdata: std.ArrayList(u8) = .empty;
            xdata_offsets = try arena.alloc(u32, functions.len);
            for (functions, xdata_offsets) |func, *offset| {
                offset.* = @intCast(xdata.items.len);
                try self.appendFunctionXdata(&xdata, func);
            }
            const pdata = try arena.alloc(u8, functions.len * self.pdataEntrySize());
            for (functions, xdata_offsets, 0..) |func, xdata_offset, func_idx| {
                const entry = pdata[func_idx * self.pdataEntrySize() ..];
                switch (self.arch) {
                    .x86_64 => {
                        std.mem.writeInt(u32, entry[0..4], func.start_offset, .little);
                        std.mem.writeInt(u32, entry[4..8], func.end_offset, .little);
                        std.mem.writeInt(u32, entry[8..12], xdata_offset, .little);
                    },
                    .aarch64 => {
                        std.mem.writeInt(u32, entry[0..4], func.start_offset, .little);
                        std.mem.writeInt(u32, entry[4..8], xdata_offset, .little);
                    },
                }
            }
            pdata_index = @intCast(sections.items.len);
            try sections.append(arena, .{ .class = .pdata, .bytes = pdata, .size = pdata.len, .addralign = 4 });
            xdata_index = @intCast(sections.items.len);
            try sections.append(arena, .{ .class = .xdata, .bytes = xdata.items, .size = xdata.items.len, .addralign = 4 });
        }
        var debug_abbrev_index: ?u32 = null;
        var debug_line_index: ?u32 = null;
        var debug_info_index: ?u32 = null;
        if (has_debug) {
            const debug_line = try arena.dupe(u8, self.debug.line);
            writeDebugAddends(debug_line, self.debug.line_relocs);
            const debug_info = try arena.dupe(u8, self.debug.info);
            writeDebugAddends(debug_info, self.debug.info_relocs);
            const keep = keep_debug;
            debug_abbrev_index = @intCast(sections.items.len);
            try sections.append(arena, .{ .class = debug_class(keep, .debug_abbrev), .bytes = if (keep) self.debug.abbrev else &.{}, .size = self.debug.abbrev.len, .addralign = 1 });
            debug_line_index = @intCast(sections.items.len);
            try sections.append(arena, .{ .class = debug_class(keep, .debug_line), .bytes = if (keep) debug_line else &.{}, .size = debug_line.len, .addralign = 1 });
            debug_info_index = @intCast(sections.items.len);
            try sections.append(arena, .{ .class = debug_class(keep, .debug_info), .bytes = if (keep) debug_info else &.{}, .size = debug_info.len, .addralign = 1 });
        }
        var bss_index: ?u32 = null;
        if (has_bss) {
            bss_index = @intCast(sections.items.len);
            try sections.append(arena, .{ .class = .bss, .bytes = &.{}, .size = self.zero_fill_size, .addralign = 16 });
        }

        // The writer's symbols, then the section symbols `write` appends,
        // each read as the symbol table records it.
        const text_section_sym_idx: u32 = @intCast(self.symbols.items.len);
        const xdata_section_sym_idx: u32 = text_section_sym_idx + 1;
        const debug_abbrev_section_sym_idx: u32 = text_section_sym_idx + 1 + @as(u32, if (need_unwind) 1 else 0);
        const debug_line_section_sym_idx: u32 = debug_abbrev_section_sym_idx + 1;
        const symbol_count = text_section_sym_idx + 1 + @as(u32, if (need_unwind) 1 else 0) + @as(u32, if (has_debug) 2 else 0);
        const symbols = try arena.alloc(UnitImage.ObjectSymbol, symbol_count);
        for (symbols, 0..) |*symbol, idx| {
            const sym: Symbol = if (idx < text_section_sym_idx) self.symbols.items[idx] else if (idx == text_section_sym_idx)
                .{ .name = ".text", .section = .text, .offset = 0, .is_global = false, .is_function = false }
            else if (need_unwind and idx == xdata_section_sym_idx)
                .{ .name = ".xdata", .section = .rdata, .offset = 0, .is_global = false, .is_function = false }
            else if (idx == debug_abbrev_section_sym_idx)
                .{ .name = ".debug_abbrev", .section = .rdata, .offset = 0, .is_global = false, .is_function = false }
            else
                .{ .name = ".debug_line", .section = .rdata, .offset = 0, .is_global = false, .is_function = false };
            const section: ?u32 = if (idx == text_section_sym_idx)
                text_index
            else if (need_unwind and idx == xdata_section_sym_idx)
                xdata_index
            else if (has_debug and idx == debug_abbrev_section_sym_idx)
                debug_abbrev_index
            else if (has_debug and idx == debug_line_section_sym_idx)
                debug_line_index
            else switch (sym.section) {
                .text => text_index,
                .data, .undef => null,
                .rdata => rdata_index,
                .bss => bss_index,
            };
            if (sym.is_global) {
                if (section == null) {
                    // A nonzero value is a common symbol.
                    if (sym.offset != 0) return error.UnsupportedSymbol;
                    symbol.* = .{ .name = sym.name, .value = 0, .size = 0, .section = null, .bind = .global, .kind = .notype, .hidden = false, .skip = false };
                    continue;
                }
            } else if (section == null) {
                symbol.* = .{ .name = sym.name, .value = 0, .size = 0, .section = null, .bind = .local, .kind = .notype, .hidden = false, .skip = true };
                continue;
            }
            if (sym.offset > sections.items[section.?].size) return error.InvalidObject;
            symbol.* = .{
                .name = sym.name,
                .value = sym.offset,
                .size = 0,
                .section = section,
                .bind = if (sym.is_global) .global else .local,
                .kind = if (sym.is_function or sections.items[section.?].class == .text) .func else .object,
                .hidden = false,
                .skip = false,
            };
        }
        try UnitImage.sizeByPosition(arena, symbols, sections.items);

        var relocs: std.ArrayList(UnitImage.Reloc) = .empty;
        for (self.text_relocs.items) |rel| try appendImageReloc(arena, &relocs, arm64, sections.items, symbols, text_index, rel.offset, rel.symbol_idx, rel.reloc_type);
        if (rdata_index) |index| for (self.rdata_relocs.items) |rel| {
            try appendImageReloc(arena, &relocs, arm64, sections.items, symbols, index, rel.offset, rel.symbol_idx, self.arch.absolutePointerRelocType());
        };
        if (pdata_index) |index| for (0..functions.len) |func_idx| {
            const entry: u32 = @as(u32, @intCast(func_idx)) * self.pdataEntrySize();
            const addr32nb = self.addr32NbRelocType();
            switch (self.arch) {
                .x86_64 => {
                    try appendImageReloc(arena, &relocs, arm64, sections.items, symbols, index, entry + 0, text_section_sym_idx, addr32nb);
                    try appendImageReloc(arena, &relocs, arm64, sections.items, symbols, index, entry + 4, text_section_sym_idx, addr32nb);
                    try appendImageReloc(arena, &relocs, arm64, sections.items, symbols, index, entry + 8, xdata_section_sym_idx, addr32nb);
                },
                .aarch64 => {
                    try appendImageReloc(arena, &relocs, arm64, sections.items, symbols, index, entry + 0, text_section_sym_idx, addr32nb);
                    try appendImageReloc(arena, &relocs, arm64, sections.items, symbols, index, entry + 4, xdata_section_sym_idx, addr32nb);
                },
            }
        };
        if (has_debug and keep_debug) for ([_]struct { []const DebugReloc, u32 }{ .{ self.debug.line_relocs, debug_line_index.? }, .{ self.debug.info_relocs, debug_info_index.? } }) |group| {
            for (group[0]) |rel| {
                const symbol_idx = switch (rel.target) {
                    .text => text_section_sym_idx,
                    .debug_line => debug_line_section_sym_idx,
                    .debug_abbrev => debug_abbrev_section_sym_idx,
                };
                try appendImageReloc(arena, &relocs, arm64, sections.items, symbols, group[1], rel.section_offset, symbol_idx, self.debugRelocType(rel.width));
            }
        };
        return .{ .sections = sections.items, .symbols = symbols, .relocs = relocs.items, .text_section = text_index, .static_data_section = rdata_index, .x86_64 = !arm64 };
    }

    /// Store each relocation's addend into the field it relocates, as
    /// `appendDebugSection` does in the encoded object.
    fn writeDebugAddends(bytes: []u8, relocs: []const DebugReloc) void {
        for (relocs) |rel| {
            const field = bytes[rel.section_offset..];
            switch (rel.width) {
                .four => std.mem.writeInt(u32, field[0..4], @intCast(rel.addend), .little),
                .eight => std.mem.writeInt(u64, field[0..8], rel.addend, .little),
            }
        }
    }

    /// A relocation of `section` as `UnitImage` decodes it from its type
    /// and the field's contents.
    fn appendImageReloc(arena: Allocator, relocs: *std.ArrayList(UnitImage.Reloc), arm64: bool, sections: []const UnitImage.Section, symbols: []const UnitImage.ObjectSymbol, section: u32, offset: u32, symbol_idx: u32, reloc_type: u16) (Allocator.Error || UnitImage.BuildError)!void {
        const target = symbols[symbol_idx];
        if (target.skip) return error.InvalidObject;
        const decoded = try UnitImage.decodeCoffReloc(arm64, reloc_type, sections[section].bytes, offset, sections[section].size);
        if (decoded.kind == .abs32 and decoded.section_relative) {
            const target_section = target.section orelse return error.UnsupportedRelocation;
            if (sections[target_section].class.isAllocated()) return error.UnsupportedRelocation;
        }
        try relocs.append(arena, .{ .section = section, .offset = offset, .kind = decoded.kind, .symbol = symbol_idx, .addend = decoded.addend });
    }

    /// Write the COFF object file to a buffer
    pub fn write(self: *Self, output: *std.ArrayList(u8)) Allocator.Error!void {
        // .pdata entries may not overlap, so an enclosing function is cut into
        // the fragments it owns before any of the unwind sections are sized.
        {
            const split = try splitNestedFunctions(self.allocator, self.functions.items);
            self.functions.clearRetainingCapacity();
            defer self.allocator.free(split);
            try self.functions.appendSlice(self.allocator, split);
        }

        // Section indices (1-based in COFF)
        const SECT_TEXT: i16 = 1;
        // A zero-sized definition still needs a section: section zero means
        // undefined in COFF, even when the symbol has external binding.
        const has_rdata = self.rdata.len > 0 or blk: {
            for (self.symbols.items) |symbol| {
                if (symbol.section == .rdata) break :blk true;
            }
            break :blk false;
        };
        const SECT_RDATA: i16 = if (has_rdata) 2 else 0;

        const need_unwind = self.functions.items.len > 0;
        const SECT_PDATA: i16 = if (need_unwind) (if (has_rdata) 3 else 2) else 0;
        const SECT_XDATA: i16 = if (need_unwind) SECT_PDATA + 1 else 0;

        // DWARF sections follow the unwind sections.
        const has_debug = self.debug.info.len > 0;
        const last_fixed_section: i16 = 1 + @as(i16, if (has_rdata) 1 else 0) + @as(i16, if (need_unwind) 2 else 0);
        const SECT_DEBUG_ABBREV: i16 = if (has_debug) last_fixed_section + 1 else 0;
        const SECT_DEBUG_LINE: i16 = if (has_debug) last_fixed_section + 2 else 0;
        // `.bss` comes after every byte-backed section.
        const has_bss = self.zero_fill_size > 0;
        const SECT_BSS: i16 = if (has_bss) last_fixed_section + @as(i16, if (has_debug) 3 else 0) + 1 else 0;

        // Calculate layout
        const header_size: u32 = @sizeOf(CoffHeader);
        const section_header_size: u32 = @sizeOf(SectionHeader);
        const num_sections: u16 = 1 + @as(u16, if (has_rdata) 1 else 0) + @as(u16, if (need_unwind) 2 else 0) + @as(u16, if (has_debug) 3 else 0) + @as(u16, if (has_bss) 1 else 0);

        const function_count: u32 = @intCast(self.functions.items.len);
        const pdata_size: u32 = if (need_unwind) function_count * self.pdataEntrySize() else 0;

        var xdata_size: u32 = 0;
        if (need_unwind) {
            for (self.functions.items) |func| {
                xdata_size += try self.functionXdataSize(func);
            }
        }

        // Calculate offsets
        const section_headers_offset: u32 = header_size;
        const text_offset: u32 = section_headers_offset + section_header_size * num_sections;
        const text_size: u32 = @intCast(self.text.len);

        const rdata_offset: u32 = text_offset + text_size;
        const rdata_size: u32 = @intCast(self.rdata.len);

        // .pdata follows .text and .rdata
        const pdata_offset: u32 = rdata_offset + rdata_size;
        // .xdata follows .pdata
        const xdata_offset: u32 = pdata_offset + pdata_size;

        // DWARF sections follow .xdata.
        const debug_abbrev_offset: u32 = xdata_offset + xdata_size;
        const debug_abbrev_size: u32 = if (has_debug) @intCast(self.debug.abbrev.len) else 0;
        const debug_line_offset: u32 = debug_abbrev_offset + debug_abbrev_size;
        const debug_line_size: u32 = if (has_debug) @intCast(self.debug.line.len) else 0;
        const debug_info_offset: u32 = debug_line_offset + debug_line_size;
        const debug_info_size: u32 = if (has_debug) @intCast(self.debug.info.len) else 0;

        // Relocations follow all section data
        // Note: COFF relocations are exactly 10 bytes (not @sizeOf which may include padding)
        const reloc_entry_size: u32 = 10;
        const text_relocs = RelocCount.of(self.text_relocs.items.len);
        const text_reloc_offset: u32 = debug_info_offset + debug_info_size;
        const text_reloc_size: u32 = text_relocs.entries * reloc_entry_size;

        const rdata_relocs = RelocCount.of(self.rdata_relocs.items.len);
        const rdata_reloc_offset: u32 = text_reloc_offset + text_reloc_size;
        const rdata_reloc_size: u32 = rdata_relocs.entries * reloc_entry_size;

        // .pdata relocations.
        const pdata_reloc_count: u32 = if (need_unwind) function_count * self.pdataRelocCountPerFunction() else 0;
        const pdata_relocs = RelocCount.of(pdata_reloc_count);
        const pdata_reloc_offset: u32 = rdata_reloc_offset + rdata_reloc_size;
        const pdata_reloc_size: u32 = pdata_relocs.entries * reloc_entry_size;

        // DWARF relocations.
        const debug_line_relocs = RelocCount.of(if (has_debug) self.debug.line_relocs.len else 0);
        const debug_info_relocs = RelocCount.of(if (has_debug) self.debug.info_relocs.len else 0);
        const debug_line_reloc_offset: u32 = pdata_reloc_offset + pdata_reloc_size;
        const debug_line_reloc_size: u32 = debug_line_relocs.entries * reloc_entry_size;
        const debug_info_reloc_offset: u32 = debug_line_reloc_offset + debug_line_reloc_size;
        const debug_info_reloc_size: u32 = debug_info_relocs.entries * reloc_entry_size;

        // Symbol table comes after all relocations
        const symtab_offset: u32 = debug_info_reloc_offset + debug_info_reloc_size;

        // Add section symbols for relocations to reference (these must be added before counting)
        // We need symbols for .text, .pdata (for EndAddress relocs), .xdata (for UnwindData relocs)
        const text_section_sym_idx: u32 = @intCast(self.symbols.items.len);
        try self.symbols.append(self.allocator, .{
            .name = ".text",
            .section = .text,
            .offset = 0,
            .is_global = false,
            .is_function = false,
        });

        var xdata_section_sym_idx: u32 = 0;
        if (need_unwind) {
            xdata_section_sym_idx = @intCast(self.symbols.items.len);
            try self.symbols.append(self.allocator, .{
                .name = ".xdata",
                .section = .rdata, // .xdata uses rdata characteristics but we track it separately
                .offset = 0,
                .is_global = false,
                .is_function = false,
            });
        }

        // DWARF section-relative relocations need section symbols to target.
        var debug_abbrev_section_sym_idx: u32 = 0;
        var debug_line_section_sym_idx: u32 = 0;
        if (has_debug) {
            debug_abbrev_section_sym_idx = @intCast(self.symbols.items.len);
            try self.symbols.append(self.allocator, .{ .name = ".debug_abbrev", .section = .rdata, .offset = 0, .is_global = false, .is_function = false });
            debug_line_section_sym_idx = @intCast(self.symbols.items.len);
            try self.symbols.append(self.allocator, .{ .name = ".debug_line", .section = .rdata, .offset = 0, .is_global = false, .is_function = false });
        }

        // Section header names longer than 8 bytes live in the string table,
        // which is sized below, so they are interned first.
        const debug_abbrev_name = if (has_debug) try self.sectionName(".debug_abbrev") else std.mem.zeroes([8]u8);
        const debug_line_name = if (has_debug) try self.sectionName(".debug_line") else std.mem.zeroes([8]u8);
        const debug_info_name = if (has_debug) try self.sectionName(".debug_info") else std.mem.zeroes([8]u8);

        const num_symbols: u32 = @intCast(self.symbols.items.len);

        // Build symbol table entries and string table
        var symtab: std.ArrayList(u8) = .empty;
        defer symtab.deinit(self.allocator);

        for (self.symbols.items, 0..) |sym, idx| {
            // Determine section number - handle special section symbols
            const section_number: i16 = blk: {
                // Check if this is the .xdata section symbol
                if (need_unwind and idx == xdata_section_sym_idx) {
                    break :blk SECT_XDATA;
                }
                if (has_debug and idx == debug_abbrev_section_sym_idx) break :blk SECT_DEBUG_ABBREV;
                if (has_debug and idx == debug_line_section_sym_idx) break :blk SECT_DEBUG_LINE;
                // Check if this is the .text section symbol
                if (idx == text_section_sym_idx) {
                    break :blk SECT_TEXT;
                }
                // Regular symbol
                break :blk switch (sym.section) {
                    .text => SECT_TEXT,
                    .data => 0, // Would be section 2 if we had .data
                    .rdata => SECT_RDATA,
                    .bss => SECT_BSS,
                    .undef => COFF.IMAGE_SYM_UNDEFINED,
                };
            };

            var coff_sym = CoffSymbol{
                .name_bytes = undefined,
                .value = sym.offset,
                .section_number = section_number,
                .type = if (sym.is_function) COFF.IMAGE_SYM_DTYPE_FUNCTION else COFF.IMAGE_SYM_TYPE_NULL,
                .storage_class = if (sym.is_global) COFF.IMAGE_SYM_CLASS_EXTERNAL else COFF.IMAGE_SYM_CLASS_STATIC,
                .number_of_aux_symbols = 0,
            };

            // Handle symbol name (short names <= 8 bytes go directly, longer ones go to string table)
            if (sym.name.len <= 8) {
                coff_sym.setShortName(sym.name);
            } else {
                const str_offset = try self.addString(sym.name);
                coff_sym.setLongName(str_offset);
            }

            try coff_sym.writeToBuffer(&symtab, self.allocator);
        }

        // Update string table size (first 4 bytes) - write as little-endian u32
        const strtab_size: u32 = @intCast(self.strtab.items.len);
        std.mem.writeInt(u32, self.strtab.items[0..4], strtab_size, .little);

        std.debug.assert(output.items.len == 0);
        const object_size = @as(usize, symtab_offset) + symtab.items.len + strtab_size;
        try output.ensureTotalCapacityPrecise(self.allocator, object_size);

        // Write COFF header
        const header = CoffHeader{
            .machine = self.arch.machine(),
            .number_of_sections = num_sections,
            .pointer_to_symbol_table = symtab_offset,
            .number_of_symbols = num_symbols,
        };
        output.appendSliceAssumeCapacity(std.mem.asBytes(&header));

        // Write .text section header
        const text_header = SectionHeader{
            .name = try self.sectionName(".text"),
            .size_of_raw_data = text_size,
            .pointer_to_raw_data = if (text_size > 0) text_offset else 0,
            .pointer_to_relocations = if (text_relocs.entries > 0) text_reloc_offset else 0,
            .number_of_relocations = text_relocs.header,
            .characteristics = COFF.IMAGE_SCN_CNT_CODE |
                COFF.IMAGE_SCN_MEM_EXECUTE |
                COFF.IMAGE_SCN_MEM_READ |
                COFF.IMAGE_SCN_ALIGN_16BYTES |
                text_relocs.flags,
        };
        output.appendSliceAssumeCapacity(std.mem.asBytes(&text_header));

        if (has_rdata) {
            const rdata_header = SectionHeader{
                .name = try self.sectionName(".rdata"),
                .size_of_raw_data = rdata_size,
                .pointer_to_raw_data = rdata_offset,
                .pointer_to_relocations = if (rdata_relocs.entries > 0) rdata_reloc_offset else 0,
                .number_of_relocations = rdata_relocs.header,
                .characteristics = COFF.IMAGE_SCN_CNT_INITIALIZED_DATA |
                    COFF.IMAGE_SCN_MEM_READ |
                    COFF.IMAGE_SCN_ALIGN_16BYTES |
                    rdata_relocs.flags,
            };
            output.appendSliceAssumeCapacity(std.mem.asBytes(&rdata_header));
        }

        // Write .pdata section header (if needed)
        if (need_unwind) {
            const pdata_header = SectionHeader{
                .name = try self.sectionName(".pdata"),
                .size_of_raw_data = pdata_size,
                .pointer_to_raw_data = pdata_offset,
                .pointer_to_relocations = if (pdata_relocs.entries > 0) pdata_reloc_offset else 0,
                .number_of_relocations = pdata_relocs.header,
                .characteristics = COFF.IMAGE_SCN_CNT_INITIALIZED_DATA |
                    COFF.IMAGE_SCN_MEM_READ |
                    COFF.IMAGE_SCN_ALIGN_4BYTES |
                    pdata_relocs.flags,
            };
            output.appendSliceAssumeCapacity(std.mem.asBytes(&pdata_header));

            // Write .xdata section header; the section has no relocations.
            const xdata_header = SectionHeader{
                .name = try self.sectionName(".xdata"),
                .size_of_raw_data = xdata_size,
                .pointer_to_raw_data = xdata_offset,
                .characteristics = COFF.IMAGE_SCN_CNT_INITIALIZED_DATA |
                    COFF.IMAGE_SCN_MEM_READ |
                    COFF.IMAGE_SCN_ALIGN_4BYTES,
            };
            output.appendSliceAssumeCapacity(std.mem.asBytes(&xdata_header));
        }

        if (has_debug) {
            const abbrev_header = debugSectionHeader(debug_abbrev_name, debug_abbrev_size, debug_abbrev_offset, 0, RelocCount.of(0));
            output.appendSliceAssumeCapacity(std.mem.asBytes(&abbrev_header));
            const line_header = debugSectionHeader(debug_line_name, debug_line_size, debug_line_offset, debug_line_reloc_offset, debug_line_relocs);
            output.appendSliceAssumeCapacity(std.mem.asBytes(&line_header));
            const info_header = debugSectionHeader(debug_info_name, debug_info_size, debug_info_offset, debug_info_reloc_offset, debug_info_relocs);
            output.appendSliceAssumeCapacity(std.mem.asBytes(&info_header));
        }

        if (has_bss) {
            // Uninitialized data has a size and no raw data: the loader
            // provides zero pages for its extent.
            const bss_header = SectionHeader{
                .name = try self.sectionName(".bss"),
                .size_of_raw_data = @intCast(self.zero_fill_size),
                .characteristics = COFF.IMAGE_SCN_CNT_UNINITIALIZED_DATA |
                    COFF.IMAGE_SCN_MEM_READ |
                    COFF.IMAGE_SCN_MEM_WRITE |
                    COFF.IMAGE_SCN_ALIGN_16BYTES,
            };
            output.appendSliceAssumeCapacity(std.mem.asBytes(&bss_header));
        }

        // Write .text section content
        output.appendSliceAssumeCapacity(self.text);

        if (has_rdata) {
            self.rdata.appendAssumeCapacity(output);
            for (self.rdata_relocs.items) |rel| {
                std.mem.writeInt(i64, output.items[@as(usize, rdata_offset) + rel.offset ..][0..8], rel.addend, .little);
            }
        }

        // Write .pdata section content (RUNTIME_FUNCTION entries)
        if (need_unwind) {
            for (self.functions.items) |func| {
                switch (self.arch) {
                    .x86_64 => {
                        var runtime_func: [12]u8 = undefined;
                        std.mem.writeInt(u32, runtime_func[0..4], func.start_offset, .little);
                        std.mem.writeInt(u32, runtime_func[4..8], func.end_offset, .little);
                        std.mem.writeInt(u32, runtime_func[8..12], 0, .little);
                        output.appendSliceAssumeCapacity(&runtime_func);
                    },
                    .aarch64 => {
                        var runtime_func: [8]u8 = undefined;
                        std.mem.writeInt(u32, runtime_func[0..4], func.start_offset, .little);
                        std.mem.writeInt(u32, runtime_func[4..8], 0, .little);
                        output.appendSliceAssumeCapacity(&runtime_func);
                    },
                }
            }
        }

        // Write .xdata section content (UNWIND_INFO structures)
        var xdata_offsets: std.ArrayList(u32) = .empty;
        defer xdata_offsets.deinit(self.allocator);

        if (need_unwind) {
            var current_xdata_offset: u32 = 0;
            for (self.functions.items) |func| {
                try xdata_offsets.append(self.allocator, current_xdata_offset);
                const before_len = output.items.len;
                try self.appendFunctionXdata(output, func);
                current_xdata_offset += @intCast(output.items.len - before_len);
            }
        }

        if (has_debug) {
            std.debug.assert(output.items.len == debug_abbrev_offset);
            output.appendSliceAssumeCapacity(self.debug.abbrev);
            appendDebugSection(output, self.debug.line, self.debug.line_relocs);
            appendDebugSection(output, self.debug.info, self.debug.info_relocs);
        }

        // Write .text relocations (10 bytes each: u32 offset, u32 symbol_idx, u16 type)
        if (text_relocs.flags != 0) writeRelocation(output, text_relocs.entries, 0, 0);
        for (self.text_relocs.items) |rel| {
            writeRelocation(output, rel.offset, rel.symbol_idx, rel.reloc_type);
        }

        if (rdata_relocs.flags != 0) writeRelocation(output, rdata_relocs.entries, 0, 0);
        for (self.rdata_relocs.items) |rel| {
            writeRelocation(output, rel.offset, rel.symbol_idx, self.arch.absolutePointerRelocType());
        }

        // Write .pdata relocations.
        if (need_unwind) {
            if (pdata_relocs.flags != 0) writeRelocation(output, pdata_relocs.entries, 0, 0);
            for (self.functions.items, 0..) |_, func_idx| {
                const pdata_entry_offset: u32 = @as(u32, @intCast(func_idx)) * self.pdataEntrySize();
                const xdata_offset_for_func = xdata_offsets.items[func_idx];
                const addr32nb = self.addr32NbRelocType();

                const pdata_content_start = pdata_offset;
                switch (self.arch) {
                    .x86_64 => {
                        writeRelocation(output, pdata_entry_offset + 0, text_section_sym_idx, addr32nb);
                        writeRelocation(output, pdata_entry_offset + 4, text_section_sym_idx, addr32nb);
                        writeRelocation(output, pdata_entry_offset + 8, xdata_section_sym_idx, addr32nb);

                        const unwind_data_field_offset = pdata_content_start + pdata_entry_offset + 8;
                        std.mem.writeInt(u32, output.items[unwind_data_field_offset..][0..4], xdata_offset_for_func, .little);
                    },
                    .aarch64 => {
                        writeRelocation(output, pdata_entry_offset + 0, text_section_sym_idx, addr32nb);
                        writeRelocation(output, pdata_entry_offset + 4, xdata_section_sym_idx, addr32nb);

                        const unwind_data_field_offset = pdata_content_start + pdata_entry_offset + 4;
                        std.mem.writeInt(u32, output.items[unwind_data_field_offset..][0..4], xdata_offset_for_func, .little);
                    },
                }
            }
        }

        if (has_debug) {
            std.debug.assert(output.items.len == debug_line_reloc_offset);
            self.writeDebugRelocations(output, self.debug.line_relocs, text_section_sym_idx, debug_line_section_sym_idx, debug_abbrev_section_sym_idx);
            self.writeDebugRelocations(output, self.debug.info_relocs, text_section_sym_idx, debug_line_section_sym_idx, debug_abbrev_section_sym_idx);
        }

        // Write symbol table
        output.appendSliceAssumeCapacity(symtab.items);

        // Write string table
        output.appendSliceAssumeCapacity(self.strtab.items);
        std.debug.assert(output.items.len == object_size);
    }
};

// Tests

test "coff defines zero-sized readonly symbols in an empty section" {
    for ([_]Architecture{ .x86_64, .aarch64 }) |isa| {
        var writer = try CoffWriter.init(std.testing.allocator, isa);
        defer writer.deinit();
        const index = try writer.addSymbol(.{
            .name = "roc__d1",
            .section = .rdata,
            .offset = 0,
            .is_global = true,
            .is_function = false,
        });

        var output: std.ArrayList(u8) = .empty;
        defer output.deinit(std.testing.allocator);
        try writer.write(&output);

        const symbols = std.mem.readInt(u32, output.items[8..12], .little);
        const symbol_offset = symbols + index * 18;
        const section = std.mem.readInt(i16, output.items[symbol_offset + 12 ..][0..2], .little);
        try std.testing.expect(section > 0);
        const header_offset = @sizeOf(CoffHeader) + @as(usize, @intCast(section - 1)) * @sizeOf(SectionHeader);
        const header = output.items[header_offset..][0..@sizeOf(SectionHeader)];
        try std.testing.expectEqualStrings(".rdata", std.mem.sliceTo(header[0..8], 0));
        try std.testing.expectEqual(@as(u32, 0), std.mem.readInt(u32, header[16..20], .little));
    }
}

test "create minimal coff object" {
    var writer = try CoffWriter.init(std.testing.allocator, .x86_64);
    defer writer.deinit();

    // Add test code (ret instruction)
    writer.setCode(&[_]u8{0xC3});

    // Add a symbol for the function
    _ = try writer.addSymbol(.{
        .name = "test_func",
        .section = .text,
        .offset = 0,
        .is_global = true,
        .is_function = true,
    });

    var output: std.ArrayList(u8) = .empty;
    defer output.deinit(std.testing.allocator);

    try writer.write(&output);

    // Check machine type (x86_64 = 0x8664)
    const machine = std.mem.readInt(u16, output.items[0..2], .little);
    try std.testing.expectEqual(COFF.IMAGE_FILE_MACHINE_AMD64, machine);

    // Check number of sections
    const num_sections = std.mem.readInt(u16, output.items[2..4], .little);
    try std.testing.expectEqual(@as(u16, 1), num_sections);
}

test "coff with external symbol" {
    var writer = try CoffWriter.init(std.testing.allocator, .x86_64);
    defer writer.deinit();

    // Simple code: call to external function (placeholder)
    writer.setCode(&[_]u8{ 0xE8, 0x00, 0x00, 0x00, 0x00, 0xC3 });

    // Add external symbol
    const ext_idx = try writer.addExternalSymbol("external_func");

    // Add relocation for the call
    try writer.addTextRelocation(1, ext_idx, .x86_call_rel32);

    var output: std.ArrayList(u8) = .empty;
    defer output.deinit(std.testing.allocator);

    try writer.write(&output);

    // Should produce valid COFF
    const machine = std.mem.readInt(u16, output.items[0..2], .little);
    try std.testing.expectEqual(COFF.IMAGE_FILE_MACHINE_AMD64, machine);
}

test "coff records more than 0xffff relocations in the extended form" {
    var writer = try CoffWriter.init(std.testing.allocator, .x86_64);
    defer writer.deinit();

    writer.setCode(&[_]u8{0xC3});
    const target = try writer.addSymbol(.{
        .name = "target",
        .section = .text,
        .offset = 0,
        .is_global = true,
        .is_function = true,
    });

    // One pointer-sized .rdata slot per relocation, one past the u16 limit.
    const count: u32 = 0x10000;
    const rdata = try std.testing.allocator.alloc(u8, count * 8);
    defer std.testing.allocator.free(rdata);
    @memset(rdata, 0);
    const rdata_piece = [1]UnitImage.SectionPiece{.{ .offset = 0, .bytes = rdata }};
    writer.setRodata(.whole(&rdata_piece));
    for (0..count) |idx| {
        try writer.addRdataRelocation(@intCast(idx * 8), target, 0);
    }

    var output: std.ArrayList(u8) = .empty;
    defer output.deinit(std.testing.allocator);
    try writer.write(&output);

    // .text is section 1, .rdata section 2. Section headers follow the
    // 20-byte COFF header, 40 bytes each.
    const rdata_header = output.items[20 + 40 ..][0..40];
    const number_of_relocations = std.mem.readInt(u16, rdata_header[32..34], .little);
    const characteristics = std.mem.readInt(u32, rdata_header[36..40], .little);
    const pointer_to_relocations = std.mem.readInt(u32, rdata_header[24..28], .little);

    // The header count saturates and the overflow flag redirects the reader.
    try std.testing.expectEqual(@as(u16, 0xFFFF), number_of_relocations);
    try std.testing.expect(characteristics & COFF.IMAGE_SCN_LNK_NRELOC_OVFL != 0);

    // The real count lives in the VirtualAddress of an extra leading entry
    // and includes that entry itself.
    const first = output.items[pointer_to_relocations..][0..10];
    try std.testing.expectEqual(count + 1, std.mem.readInt(u32, first[0..4], .little));

    // Every relocation still follows it, and the last one is intact.
    const last = output.items[pointer_to_relocations + count * 10 ..][0..10];
    try std.testing.expectEqual((count - 1) * 8, std.mem.readInt(u32, last[0..4], .little));
    try std.testing.expectEqual(target, std.mem.readInt(u32, last[4..8], .little));
}

test "coff with long symbol name" {
    var writer = try CoffWriter.init(std.testing.allocator, .x86_64);
    defer writer.deinit();

    writer.setCode(&[_]u8{0xC3});

    // Add a symbol with a name longer than 8 characters
    _ = try writer.addSymbol(.{
        .name = "this_is_a_very_long_symbol_name",
        .section = .text,
        .offset = 0,
        .is_global = true,
        .is_function = true,
    });

    var output: std.ArrayList(u8) = .empty;
    defer output.deinit(std.testing.allocator);

    try writer.write(&output);

    // Should produce valid COFF
    const machine = std.mem.readInt(u16, output.items[0..2], .little);
    try std.testing.expectEqual(COFF.IMAGE_FILE_MACHINE_AMD64, machine);
}

test "coff long section names stay addressable once the string table exceeds 9,999,999 bytes" {
    // repro for https://github.com/roc-lang/roc/issues/12453
    // A long section name must be encoded so that its 8-byte header field refers
    // back to the name in the string table, even when "/<decimal offset>" no
    // longer fits in 8 bytes; PE/COFF uses "//<base64 offset>" for that case.
    var writer = try CoffWriter.init(std.testing.allocator, .x86_64);
    defer writer.deinit();

    const filler = try std.testing.allocator.alloc(u8, 10_000_000);
    defer std.testing.allocator.free(filler);
    @memset(filler, 'a');
    _ = try writer.addString(filler);

    const name = ".debug_abbrev";
    const bytes = try writer.sectionName(name);

    try std.testing.expectEqual(@as(u8, '/'), bytes[0]);
    const offset: usize = if (bytes[1] == '/') blk: {
        var value: usize = 0;
        for (bytes[2..]) |c| {
            const digit: usize = switch (c) {
                'A'...'Z' => c - 'A',
                'a'...'z' => c - 'a' + 26,
                '0'...'9' => c - '0' + 52,
                '+' => 62,
                '/' => 63,
                else => return error.TestUnexpectedResult,
            };
            value = value * 64 + digit;
        }
        break :blk value;
    } else blk: {
        const digits = std.mem.sliceTo(bytes[1..], 0);
        break :blk try std.fmt.parseInt(usize, digits, 10);
    };

    try std.testing.expect(offset + name.len < writer.strtab.items.len);
    try std.testing.expectEqualSlices(u8, name, writer.strtab.items[offset..][0..name.len]);
    try std.testing.expectEqual(@as(u8, 0), writer.strtab.items[offset + name.len]);
}

test "coff aarch64" {
    var writer = try CoffWriter.init(std.testing.allocator, .aarch64);
    defer writer.deinit();

    // ARM64 ret instruction
    writer.setCode(&[_]u8{ 0xC0, 0x03, 0x5F, 0xD6 });

    _ = try writer.addSymbol(.{
        .name = "test_func",
        .section = .text,
        .offset = 0,
        .is_global = true,
        .is_function = true,
    });

    var output: std.ArrayList(u8) = .empty;
    defer output.deinit(std.testing.allocator);

    try writer.write(&output);

    // Check machine type (ARM64 = 0xAA64)
    const machine = std.mem.readInt(u16, output.items[0..2], .little);
    try std.testing.expectEqual(COFF.IMAGE_FILE_MACHINE_ARM64, machine);
}

test "coff aarch64 unwind sections" {
    var writer = try CoffWriter.init(std.testing.allocator, .aarch64);
    defer writer.deinit();

    writer.setCode(&[_]u8{
        0xFD, 0x7B, 0xBA, 0xA9,
        0xFD, 0x03, 0x00, 0x91,
        0xF3, 0x53, 0x01, 0xA9,
        0xF3, 0x53, 0x41, 0xA9,
        0xFD, 0x7B, 0xC6, 0xA8,
        0xC0, 0x03, 0x5F, 0xD6,
    });

    _ = try writer.addSymbol(.{
        .name = "test_func",
        .section = .text,
        .offset = 0,
        .is_global = true,
        .is_function = true,
    });

    try writer.addFunctionInfo(.{
        .start_offset = 0,
        .end_offset = 24,
        .prologue_size = 12,
        .frame_reg_offset = 0,
        .uses_frame_pointer = true,
        .stack_alloc = 0,
        .frame_size = 96,
        .callee_saved_mask = (@as(u32, 1) << 19) | (@as(u32, 1) << 20),
        .epilogue_offset = 12,
    });

    var output: std.ArrayList(u8) = .empty;
    defer output.deinit(std.testing.allocator);

    try writer.write(&output);

    const machine = std.mem.readInt(u16, output.items[0..2], .little);
    try std.testing.expectEqual(COFF.IMAGE_FILE_MACHINE_ARM64, machine);

    const num_sections = std.mem.readInt(u16, output.items[2..4], .little);
    try std.testing.expectEqual(@as(u16, 3), num_sections);

    const section_headers_offset: usize = @sizeOf(CoffHeader);
    const pdata_header_offset = section_headers_offset + @sizeOf(SectionHeader);
    const xdata_header_offset = pdata_header_offset + @sizeOf(SectionHeader);

    try std.testing.expectEqualSlices(u8, ".pdata", output.items[pdata_header_offset..][0..6]);
    try std.testing.expectEqualSlices(u8, ".xdata", output.items[xdata_header_offset..][0..6]);

    const pdata_size = std.mem.readInt(u32, output.items[pdata_header_offset + 16 ..][0..4], .little);
    const pdata_relocs = std.mem.readInt(u16, output.items[pdata_header_offset + 32 ..][0..2], .little);
    const xdata_size = std.mem.readInt(u32, output.items[xdata_header_offset + 16 ..][0..4], .little);

    try std.testing.expectEqual(@as(u32, 8), pdata_size);
    try std.testing.expectEqual(@as(u16, 2), pdata_relocs);
    try std.testing.expect(xdata_size > 0);
}

fn testFunction(start: u32, end: u32, prologue_size: u32, epilogue_offset: u32) FunctionInfo {
    return .{
        .start_offset = start,
        .end_offset = end,
        .prologue_size = prologue_size,
        .frame_reg_offset = 0,
        .uses_frame_pointer = true,
        .stack_alloc = 0,
        .frame_size = 96,
        .callee_saved_mask = 0,
        .epilogue_offset = epilogue_offset,
    };
}

fn expectDisjointAscending(functions: []const FunctionInfo) error{TestUnexpectedResult}!void {
    var previous_end: u32 = 0;
    for (functions) |function| {
        try std.testing.expect(function.start_offset < function.end_offset);
        try std.testing.expect(function.start_offset >= previous_end);
        previous_end = function.end_offset;
    }
}

test "splitNestedFunctions leaves disjoint ranges alone" {
    const input = [_]FunctionInfo{
        testFunction(0, 64, 12, 40),
        testFunction(64, 128, 12, 40),
    };

    const split = try splitNestedFunctions(std.testing.allocator, &input);
    defer std.testing.allocator.free(split);

    try std.testing.expectEqual(@as(usize, 2), split.len);
    try expectDisjointAscending(split);
    try std.testing.expectEqual(@as(u32, 12), split[0].prologue_size);
    try std.testing.expectEqual(@as(u32, 12), split[1].prologue_size);
    try std.testing.expect(split[0].has_epilogue and split[1].has_epilogue);
}

test "splitNestedFunctions cuts an enclosing range around a nested one" {
    const input = [_]FunctionInfo{
        testFunction(0, 128, 12, 100),
        testFunction(48, 80, 8, 24),
    };

    const split = try splitNestedFunctions(std.testing.allocator, &input);
    defer std.testing.allocator.free(split);

    try std.testing.expectEqual(@as(usize, 3), split.len);
    try expectDisjointAscending(split);

    // The fragment holding the entry point keeps the prologue, and the
    // epilogue lands on the fragment that contains it.
    try std.testing.expectEqual(@as(u32, 0), split[0].start_offset);
    try std.testing.expectEqual(@as(u32, 48), split[0].end_offset);
    try std.testing.expectEqual(@as(u32, 12), split[0].prologue_size);
    try std.testing.expect(!split[0].has_epilogue);

    try std.testing.expectEqual(@as(u32, 48), split[1].start_offset);
    try std.testing.expectEqual(@as(u32, 80), split[1].end_offset);
    try std.testing.expectEqual(@as(u32, 8), split[1].prologue_size);
    try std.testing.expect(split[1].has_epilogue);
    try std.testing.expectEqual(@as(u32, 24), split[1].epilogue_offset);

    try std.testing.expectEqual(@as(u32, 80), split[2].start_offset);
    try std.testing.expectEqual(@as(u32, 128), split[2].end_offset);
    try std.testing.expectEqual(@as(u32, 0), split[2].prologue_size);
    try std.testing.expect(split[2].has_epilogue);
    try std.testing.expectEqual(@as(u32, 20), split[2].epilogue_offset);
}

test "splitNestedFunctions handles several nested ranges and shared edges" {
    const input = [_]FunctionInfo{
        testFunction(0, 200, 12, 180),
        testFunction(0, 40, 8, 32),
        testFunction(40, 90, 8, 80),
        testFunction(150, 200, 8, 40),
    };

    const split = try splitNestedFunctions(std.testing.allocator, &input);
    defer std.testing.allocator.free(split);

    try expectDisjointAscending(split);

    // A range nested against either edge of its enclosing range produces no
    // empty fragment there.
    try std.testing.expectEqual(@as(usize, 4), split.len);
    try std.testing.expectEqual(@as(u32, 0), split[0].start_offset);
    try std.testing.expectEqual(@as(u32, 200), split[split.len - 1].end_offset);
}
