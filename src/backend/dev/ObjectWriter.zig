//! Object file writer for the dev backend.
//!
//! This module takes generated machine code and produces relocatable
//! object files in platform-specific formats (ELF, Mach-O, COFF).

const std = @import("std");
const Allocator = std.mem.Allocator;

const object = @import("object/mod.zig");
const roc_target = @import("roc_target");
const RocTarget = roc_target.RocTarget;
const Relocation = @import("Relocation.zig").Relocation;
const IndexedRelocation = @import("Relocation.zig").IndexedRelocation;
const SymbolTable = @import("SymbolTable.zig");
const isaOf = @import("isa.zig").isaOf;
const isaOfOrNull = @import("isa.zig").isaOfOrNull;
const UnitImage = @import("UnitImage.zig");

/// Generate an object file from code and relocations.
///
/// This is the main entry point for the dev backend. It takes generated
/// machine code and produces a relocatable object file.
pub fn generateObjectFile(
    allocator: Allocator,
    target: RocTarget,
    code: []const u8,
    rodata: []const u8,
    symbols: []const Symbol,
    relocations: []const Relocation,
    rodata_relocations: []const DataRelocation,
    output: *std.ArrayList(u8),
) (Allocator.Error || error{UnsupportedTarget})!void {
    return generateObjectFileWithDebug(allocator, target, code, rodata, symbols, relocations, rodata_relocations, null, output);
}

/// DWARF debug sections to include in the object file.
pub const DebugSections = object.DebugSections;

/// Like `generateObjectFile`, with DWARF debug sections. COFF objects carry
/// them as `.debug_*` sections the way MinGW toolchains do; lld-link keeps
/// them in the image with `/debug:dwarf`, which gdb, lldb, llvm-symbolizer
/// and Zig's own stack traces all read (WinDbg needs CodeView instead).
pub fn generateObjectFileWithDebug(
    allocator: Allocator,
    target: RocTarget,
    code: []const u8,
    rodata: []const u8,
    symbols: []const Symbol,
    relocations: []const Relocation,
    rodata_relocations: []const DataRelocation,
    debug: ?DebugSections,
    output: *std.ArrayList(u8),
) (Allocator.Error || error{UnsupportedTarget})!void {
    var table: SymbolTable.Table = .{};
    defer table.deinit(allocator);
    for (symbols, 0..) |symbol, ordinal| {
        const id = try table.internEmitted(allocator, symbol.name);
        std.debug.assert(@backingInt(id) == ordinal);
    }
    var indexed = try std.ArrayList(IndexedRelocation).initCapacity(allocator, relocations.len);
    defer indexed.deinit(allocator);
    for (relocations) |rel| {
        indexed.appendAssumeCapacity(switch (rel) {
            .linked_function => |f| .{ .linked_function = .{ .offset = f.offset, .symbol = table.indices.get(f.name).?, .kind = f.kind } },
            .linked_data => |d| .{ .linked_data = .{ .offset = d.offset, .symbol = table.indices.get(d.name).?, .kind = d.kind } },
            .local_data => |d| .{ .local_data = d },
        });
    }
    const indexed_data = try allocator.alloc(IndexedDataRelocation, rodata_relocations.len);
    defer allocator.free(indexed_data);
    for (rodata_relocations, indexed_data) |rel, *dest| dest.* = .{
        .offset = rel.offset,
        .symbol = table.indices.get(rel.target_symbol_name).?,
        .addend = rel.addend,
    };
    const rodata_piece = [1]UnitImage.SectionPiece{.{ .offset = 0, .bytes = rodata }};
    return generateIndexedObjectFileWithDebug(allocator, target, code, .whole(&rodata_piece), 0, symbols, indexed.items, indexed_data, .{}, .unguarded, debug, output);
}

/// Write producer-resolved relocations. Every target indexes the supplied symbol column.
///
/// `zero_fill_size` is the byte size of the object's zero-fill section, which
/// symbols in `.zero_fill` address; the object stores no bytes for it.
///
/// `unwind` is what code generation recorded about the frames of the code
/// it emitted, which the object's unwind tables describe.
pub fn generateIndexedObjectFileWithDebug(
    allocator: Allocator,
    target: RocTarget,
    code: []const u8,
    rodata: UnitImage.PiecedBytes,
    zero_fill_size: u64,
    symbols: []const Symbol,
    relocations: []const IndexedRelocation,
    rodata_relocations: []const IndexedDataRelocation,
    unwind: Unwind,
    branch_targets: BranchTargets,
    debug: ?DebugSections,
    output: *std.ArrayList(u8),
) (Allocator.Error || error{UnsupportedTarget})!void {
    emitIndexed(allocator, target, code, rodata, zero_fill_size, symbols, relocations, rodata_relocations, unwind, branch_targets, debug, .{ .bytes = output }) catch |err| switch (err) {
        error.OutOfMemory => return error.OutOfMemory,
        error.UnsupportedTarget => return error.UnsupportedTarget,
        // Only reading an object into its image form fails these ways.
        error.InvalidObject,
        error.UnsupportedSection,
        error.UnsupportedSymbol,
        error.UnsupportedRelocation,
        error.DuplicateDefinition,
        error.RelocationOutOfRange,
        error.ImageTooLarge,
        => unreachable, // encoding bytes reads nothing back
    };
}

/// The object `generateIndexedObjectFileWithDebug` encodes for these inputs,
/// in the form a unit image is built from (`UnitImage.Object`): exactly what
/// `UnitImage` reads back from the encoded bytes, with no object encoded.
/// Section contents are borrowed from the inputs or allocated from `arena`.
pub fn indexedImageObject(
    arena: Allocator,
    target: RocTarget,
    code: []const u8,
    rodata: UnitImage.PiecedBytes,
    zero_fill_size: u64,
    symbols: []const Symbol,
    relocations: []const IndexedRelocation,
    rodata_relocations: []const IndexedDataRelocation,
    unwind: Unwind,
    branch_targets: BranchTargets,
    debug: ?DebugSections,
    keep_debug: bool,
) (UnitImage.BuildError || error{UnsupportedTarget})!UnitImage.Object {
    var out: UnitImage.Object = undefined;
    try emitIndexed(arena, target, code, rodata, zero_fill_size, symbols, relocations, rodata_relocations, unwind, branch_targets, debug, .{ .image_object = .{ .arena = arena, .keep_debug = keep_debug, .out = &out } });
    return out;
}

/// Whether an object claims AArch64 Branch Target Identification (design.md
/// "Branch Target Identification"). A linker keeps the claim in its output
/// only when every input makes it, so an object without code claims it too
/// on a target that uses BTI.
pub const BranchTargets = enum {
    /// The object makes no claim: its target does not use BTI.
    unguarded,
    /// Every indirect branch into the object's code lands on a landing pad,
    /// and so does every one its code makes that BTI checks.
    guarded,

    /// The claim of the dev backend's code for `target`.
    pub fn of(target: RocTarget) BranchTargets {
        return if (target.usesBranchTargetIdentification()) .guarded else .unguarded;
    }
};

/// What code generation recorded about the frames of the code it emitted.
pub const Unwind = struct {
    /// Every callable range, including reference-count helpers emitted
    /// inline after a procedure body without a symbol of their own. Unwind
    /// tables must cover those ranges too: an unwinder walks a frame whose
    /// return address no entry covers as a leaf, or stops there, which
    /// loses every frame above it.
    functions: []const object.coff.FunctionInfo = &.{},
    /// The frame marks the functions index (`FunctionInfo.marks_start`),
    /// offsets from each function's start.
    marks: []const object.eh_frame.FrameMark = &.{},
};

/// The `.eh_frame` section for `unwind`'s functions: a CIE and an FDE per
/// fragment (`eh_frame.fragments`), each FDE's address a site naming the
/// text offset its fragment starts at.
const EncodedEhFrame = struct {
    encoder: object.eh_frame.Encoder,
    sites: std.ArrayList(object.EhFrame.Site) = .empty,

    fn init(allocator: Allocator, isa: object.eh_frame.Isa, addresses: object.eh_frame.FdeAddresses, unwind: Unwind) Allocator.Error!EncodedEhFrame {
        var arena_state = std.heap.ArenaAllocator.init(allocator);
        defer arena_state.deinit();
        const arena = arena_state.allocator();
        var functions: std.ArrayList(object.eh_frame.Function) = .empty;
        for (unwind.functions) |function| {
            if (function.start_offset == function.end_offset) continue;
            // A function either builds a frame, whose prologue records
            // marks, or is frameless (a Branch Target Identification
            // landing-pad thunk) and stays in the entry state throughout.
            std.debug.assert(function.marks_len != 0 or (function.frame_size == 0 and function.callee_saved_mask == 0));
            try functions.append(arena, .{
                .start = function.start_offset,
                .end = function.end_offset,
                .marks = unwind.marks[function.marks_start..][0..function.marks_len],
                .saved = .of(isa, function.callee_saved_mask, function.frame_size),
            });
        }
        var self: EncodedEhFrame = .{ .encoder = .{ .isa = isa, .addresses = addresses } };
        errdefer self.deinit(allocator);
        try object.eh_frame.encodeFunctions(allocator, arena, &self.encoder, functions.items, Site{ .self = &self, .allocator = allocator }, Site.add);
        return self;
    }

    const Site = struct {
        self: *EncodedEhFrame,
        allocator: Allocator,
        fn add(context: Site, field_offset: u32, text_offset: u32) Allocator.Error!void {
            try context.self.sites.append(context.allocator, .{ .field_offset = field_offset, .text_offset = text_offset });
        }
    };

    fn deinit(self: *EncodedEhFrame, allocator: Allocator) void {
        self.encoder.deinit(allocator);
        self.sites.deinit(allocator);
    }

    fn section(self: *const EncodedEhFrame) object.EhFrame {
        return .{ .bytes = self.encoder.out.items, .sites = self.sites.items, .addresses = self.encoder.addresses };
    }
};

/// What `emitIndexed` produces from a populated format writer.
const Emit = union(enum) {
    /// The encoded object, appended to an empty list.
    bytes: *std.ArrayList(u8),
    /// The object in its unit image form (`UnitImage.Object`).
    image_object: struct { arena: Allocator, keep_debug: bool, out: *UnitImage.Object },
};

fn emitIndexed(
    allocator: Allocator,
    target: RocTarget,
    code: []const u8,
    rodata: UnitImage.PiecedBytes,
    zero_fill_size: u64,
    symbols: []const Symbol,
    relocations: []const IndexedRelocation,
    rodata_relocations: []const IndexedDataRelocation,
    unwind: Unwind,
    branch_targets: BranchTargets,
    debug: ?DebugSections,
    emit: Emit,
) (UnitImage.BuildError || error{UnsupportedTarget})!void {
    std.debug.assert(branch_targets == .unguarded or target.usesBranchTargetIdentification());
    const target_indices = try allocator.alloc(u32, symbols.len);
    defer allocator.free(target_indices);
    const isa = isaOfOrNull(target) orelse return error.UnsupportedTarget;
    const os_tag = target.toOsTag();

    switch (roc_target.classifyOs(os_tag)) {
        .linux, .freebsd, .openbsd, .netbsd => {
            const elf_arch: object.elf.Architecture = switch (isa) {
                .x86_64 => .x86_64,
                .aarch64 => .aarch64,
                .arm32 => .arm32,
            };
            var elf = try object.ElfWriter.init(allocator, elf_arch, elfOsabi(os_tag));
            defer elf.deinit();

            elf.setCode(code);
            elf.setRodata(rodata);
            elf.setZeroFill(zero_fill_size);
            elf.branch_target_identification = branch_targets == .guarded;
            if (debug) |d| elf.debug = d;
            var eh = try EncodedEhFrame.init(allocator, ehIsa(isa), .pcrel_sdata4, unwind);
            defer eh.deinit(allocator);
            elf.eh_frame = eh.section();
            var arm_unwind: object.arm_exidx.Tables = .{};
            defer arm_unwind.deinit(allocator);
            switch (isa) {
                .arm32 => if (unwind.functions.len != 0) {
                    arm_unwind = try armUnwindTables(allocator, unwind.functions, @intCast(code.len));
                    elf.setArmUnwind(arm_unwind);
                },
                .x86_64, .aarch64 => {},
            }

            // Add symbols
            for ([_]bool{ false, true }) |global| {
                for (symbols, 0..) |sym, ordinal| {
                    if ((sym.is_global or sym.is_external) != global) continue;
                    const sym_idx = try elf.addSymbol(.{
                        .name = sym.name,
                        .section = if (sym.is_external) .undef else elfSection(sym.section),
                        .offset = sym.offset,
                        .size = sym.size,
                        .is_global = sym.is_global or sym.is_external,
                        .is_function = sym.is_function,
                        .is_hidden = sym.is_hidden,
                    });

                    target_indices[ordinal] = sym_idx;
                }
            }
            for (relocations) |rel| {
                switch (rel) {
                    .linked_function => |f| try elf.addTextRelocation(rel.getOffset(), target_indices[@backingInt(f.symbol)], f.kind),
                    .linked_data => |d| try elf.addTextDataRelocation(rel.getOffset(), target_indices[@backingInt(d.symbol)], d.kind),
                    .local_data, .retired => {},
                }
            }
            for (rodata_relocations) |rel| try elf.addRodataRelocation(rel.offset, target_indices[@backingInt(rel.symbol)], rel.addend);

            switch (emit) {
                .bytes => |output| try elf.write(output),
                .image_object => |image| image.out.* = try elf.imageObject(image.arena, image.keep_debug),
            }
        },
        .macos => {
            const macho_arch: object.macho.Architecture = switch (isa) {
                .x86_64 => .x86_64,
                .aarch64 => .aarch64,
                .arm32 => unreachable, // every arm32 RocTarget is a Linux target
            };
            var macho = try object.MachOWriter.init(allocator, macho_arch);
            defer macho.deinit();

            macho.setCode(code);
            macho.setRodata(rodata);
            macho.setZeroFill(zero_fill_size);
            if (debug) |d| macho.debug = d;
            // An object for a linker gets the 8-byte addresses ld64.lld
            // reads; a unit image's records are taken as they are, in the
            // one form unit images hold (`UnitImage.addNormalizedEhFrame`).
            const addresses: object.eh_frame.FdeAddresses = switch (emit) {
                .bytes => .pcrel_absptr,
                .image_object => .pcrel_sdata4,
            };
            var eh = try EncodedEhFrame.init(allocator, ehIsa(isa), addresses, unwind);
            defer eh.deinit(allocator);
            macho.eh_frame = eh.section();

            // Add symbols (underscore prefix for C ABI is added in MachOWriter.write())
            // A relocation names its target by symbol table index, so a
            // symbol only relocations reference stays local: another
            // object of the link may define the same name.
            for (symbols, 0..) |sym, ordinal| {
                const sym_idx = try macho.addSymbol(.{
                    .name = sym.name,
                    .section = if (sym.is_external) 0 else machoSectionNumber(sym.section),
                    .offset = sym.offset,
                    .is_external = sym.is_global or sym.is_external,
                });

                target_indices[ordinal] = sym_idx;
            }
            for (relocations) |rel| {
                switch (rel) {
                    .linked_function => |f| try macho.addTextRelocation(@intCast(rel.getOffset()), target_indices[@backingInt(f.symbol)], true, f.kind),
                    .linked_data => |d| try macho.addTextDataRelocation(@intCast(rel.getOffset()), target_indices[@backingInt(d.symbol)], true, d.kind),
                    .local_data, .retired => {},
                }
            }
            for (rodata_relocations) |rel| try macho.addRodataRelocation(@intCast(rel.offset), target_indices[@backingInt(rel.symbol)], true, rel.addend);

            switch (emit) {
                .bytes => |output| try macho.write(output),
                .image_object => |image| image.out.* = try macho.imageObject(image.arena, image.keep_debug),
            }
        },
        .windows => {
            const coff_arch: object.coff.Architecture = switch (isa) {
                .x86_64 => .x86_64,
                .aarch64 => .aarch64,
                .arm32 => unreachable, // every arm32 RocTarget is a Linux target
            };
            var coff_writer = try object.CoffWriter.init(allocator, coff_arch);
            defer coff_writer.deinit();

            coff_writer.setCode(code);
            coff_writer.setRodata(rodata);
            coff_writer.setZeroFill(zero_fill_size);
            if (debug) |d| coff_writer.debug = d;

            // Ranges the published symbols already describe, so recorded
            // ranges below are not emitted twice.
            var covered_starts: std.AutoHashMapUnmanaged(u32, void) = .empty;
            defer covered_starts.deinit(allocator);

            // Add symbols and function info for unwind tables
            for (symbols, 0..) |sym, ordinal| {
                const sym_idx = try coff_writer.addSymbol(.{
                    .name = sym.name,
                    .section = if (sym.is_external) .undef else coffSection(sym.section),
                    .offset = @intCast(sym.offset),
                    .is_global = sym.is_global or sym.is_external,
                    .is_function = sym.is_function,
                });

                target_indices[ordinal] = sym_idx;
                // Add function info for Windows unwind tables.
                const has_unwind_info = sym.prologue_size != 0 or
                    sym.stack_alloc != 0 or
                    sym.frame_size != 0 or
                    sym.callee_saved_mask != 0 or
                    sym.epilogue_offset != 0;
                if (sym.is_function and !sym.is_external and has_unwind_info) {
                    try coff_writer.addFunctionInfo(.{
                        .start_offset = @intCast(sym.offset),
                        .end_offset = @intCast(sym.offset + sym.size),
                        .prologue_size = sym.prologue_size,
                        .frame_reg_offset = 0, // RSP offset not scaled for our simple case
                        .uses_frame_pointer = sym.uses_frame_pointer,
                        .stack_alloc = sym.stack_alloc,
                        .frame_size = sym.frame_size,
                        .callee_saved_mask = sym.callee_saved_mask,
                        .epilogue_offset = sym.epilogue_offset,
                    });
                    try covered_starts.put(allocator, @intCast(sym.offset), {});
                }
            }

            // Recorded ranges that no symbol describes (inline reference-count
            // helpers) still need unwind entries. Procedures record themselves
            // too, so a range that starts where a published symbol starts is
            // already covered and is skipped rather than duplicated.
            for (unwind.functions) |function| {
                if (function.start_offset == function.end_offset) continue;
                if (covered_starts.contains(function.start_offset)) continue;
                var info = function;
                info.frame_reg_offset = 0;
                try coff_writer.addFunctionInfo(info);
            }
            for (relocations) |rel| {
                switch (rel) {
                    .linked_function => |f| try coff_writer.addTextRelocation(@intCast(rel.getOffset()), target_indices[@backingInt(f.symbol)], f.kind),
                    .linked_data => |d| try coff_writer.addTextDataRelocation(@intCast(rel.getOffset()), target_indices[@backingInt(d.symbol)], d.kind),
                    .local_data, .retired => {},
                }
            }
            for (rodata_relocations) |rel| try coff_writer.addRdataRelocation(@intCast(rel.offset), target_indices[@backingInt(rel.symbol)], rel.addend);

            switch (emit) {
                .bytes => |output| try coff_writer.write(output),
                .image_object => |image| image.out.* = try coff_writer.imageObject(image.arena, image.keep_debug),
            }
        },
        .other => return error.UnsupportedTarget,
    }
}

fn ehIsa(isa: @import("isa.zig").Isa) object.eh_frame.Isa {
    return switch (isa) {
        .x86_64 => .x86_64,
        .aarch64 => .aarch64,
        .arm32 => .arm32,
    };
}

/// The unwind tables of the arm32 functions code generation recorded, every
/// one of which has the frame `FrameBuilder` emits.
fn armUnwindTables(allocator: Allocator, unwind_functions: []const object.coff.FunctionInfo, text_len: u32) Allocator.Error!object.arm_exidx.Tables {
    // A helper can sit inside the procedure it was compiled for. The index
    // has one entry for each address, so the procedure's range is cut
    // around it.
    const ranges = try object.coff.splitNestedFunctions(allocator, unwind_functions);
    defer allocator.free(ranges);
    const functions = try allocator.alloc(object.arm_exidx.Function, ranges.len);
    defer allocator.free(functions);
    for (ranges, functions) |range, *function| {
        std.debug.assert(range.uses_frame_pointer);
        function.* = .{ .start = range.start_offset, .end = range.end_offset, .callee_saved_mask = range.callee_saved_mask };
    }
    return object.arm_exidx.build(allocator, functions, text_len);
}

/// Symbol information for object file generation
pub const Symbol = struct {
    name: []const u8,
    section: Section = .text,
    offset: u64,
    size: u64,
    is_global: bool,
    is_function: bool,
    is_external: bool,
    is_hidden: bool = false,
    // Unwind metadata for Windows object files.
    prologue_size: u32 = 0,
    stack_alloc: u32 = 0,
    frame_size: u32 = 0,
    callee_saved_mask: u32 = 0,
    epilogue_offset: u32 = 0,
    uses_frame_pointer: bool = true,
};

/// One absolute pointer relocation inside the readonly data section.
pub const DataRelocation = struct {
    offset: u64,
    target_symbol_name: []const u8,
    addend: i64 = 0,
};

/// An absolute pointer relocation carrying its producer-assigned target.
pub const IndexedDataRelocation = struct {
    offset: u64,
    symbol: SymbolTable.Id,
    addend: i64 = 0,
};

/// Logical object section used by the dev object writer facade.
pub const Section = enum {
    text,
    rodata,
    /// Zero-initialized data the object declares by size alone: the file
    /// holds no bytes for it and the loader maps zero pages.
    zero_fill,
    undef,
};

fn machoSectionNumber(section: Section) u8 {
    return switch (section) {
        .text => 1,
        .rodata => 2,
        .zero_fill => object.macho.zero_fill_section_number,
        .undef => 0,
    };
}

fn elfSection(section: Section) object.elf.Section {
    return switch (section) {
        .text => .text,
        .rodata => .rodata,
        .zero_fill => .bss,
        .undef => .undef,
    };
}

/// The OSABI a dev-backend object declares for a target OS, matching what LLVM
/// writes for the same triple so both backends' objects agree in one link.
fn elfOsabi(os_tag: std.Target.Os.Tag) object.elf.Osabi {
    return switch (roc_target.classifyOs(os_tag)) {
        .freebsd => .freebsd,
        .openbsd => .openbsd,
        .macos, .windows, .linux, .netbsd, .other => .none,
    };
}

fn coffSection(section: Section) object.coff.Section {
    return switch (section) {
        .text => .text,
        .rodata => .rdata,
        .zero_fill => .bss,
        .undef => .undef,
    };
}

// Tests

test "generate x86_64 linux object" {
    const allocator = std.testing.allocator;

    // Simple x86_64 code: ret
    const code = &[_]u8{0xC3};

    const symbols = &[_]Symbol{
        .{
            .name = "test_func",
            .offset = 0,
            .size = 1,
            .is_global = true,
            .is_function = true,
            .is_external = false,
        },
    };

    var output: std.ArrayList(u8) = .empty;
    defer output.deinit(allocator);

    try generateObjectFile(
        allocator,
        .x64linux,
        code,
        &.{},
        symbols,
        &.{},
        &.{},
        &output,
    );

    // Verify ELF magic
    try std.testing.expectEqualSlices(u8, "\x7fELF", output.items[0..4]);
}

test "generate x86_64 macos object" {
    const allocator = std.testing.allocator;

    // Simple x86_64 code: ret
    const code = &[_]u8{0xC3};

    // Symbol name without underscore - prefix is added automatically for Mach-O
    const symbols = &[_]Symbol{
        .{
            .name = "test_func",
            .offset = 0,
            .size = 1,
            .is_global = true,
            .is_function = true,
            .is_external = false,
        },
    };

    var output: std.ArrayList(u8) = .empty;
    defer output.deinit(allocator);

    try generateObjectFile(
        allocator,
        .x64mac,
        code,
        &.{},
        symbols,
        &.{},
        &.{},
        &output,
    );

    // Verify Mach-O magic
    const magic = std.mem.readInt(u32, output.items[0..4], .little);
    try std.testing.expectEqual(@as(u32, 0xFEEDFACF), magic);
}

test "generate aarch64 linux object" {
    const allocator = std.testing.allocator;

    // Simple aarch64 code: ret (RET instruction)
    const code = &[_]u8{ 0xC0, 0x03, 0x5F, 0xD6 };

    const symbols = &[_]Symbol{
        .{
            .name = "test_func",
            .offset = 0,
            .size = 4,
            .is_global = true,
            .is_function = true,
            .is_external = false,
        },
    };

    var output: std.ArrayList(u8) = .empty;
    defer output.deinit(allocator);

    try generateObjectFile(
        allocator,
        .arm64linux,
        code,
        &.{},
        symbols,
        &.{},
        &.{},
        &output,
    );

    // Verify ELF magic
    try std.testing.expectEqualSlices(u8, "\x7fELF", output.items[0..4]);
}

test "generate x86_64 windows object" {
    const allocator = std.testing.allocator;

    // Simple x86_64 code: ret
    const code = &[_]u8{0xC3};

    const symbols = &[_]Symbol{
        .{
            .name = "test_func",
            .offset = 0,
            .size = 1,
            .is_global = true,
            .is_function = true,
            .is_external = false,
        },
    };

    var output: std.ArrayList(u8) = .empty;
    defer output.deinit(allocator);

    try generateObjectFile(
        allocator,
        .x64win,
        code,
        &.{},
        symbols,
        &.{},
        &.{},
        &output,
    );

    // Verify COFF machine type (x86_64 = 0x8664)
    const machine = std.mem.readInt(u16, output.items[0..2], .little);
    try std.testing.expectEqual(@as(u16, 0x8664), machine);
}

test "generate aarch64 windows object" {
    const allocator = std.testing.allocator;

    // Simple aarch64 code: ret
    const code = &[_]u8{ 0xC0, 0x03, 0x5F, 0xD6 };

    const symbols = &[_]Symbol{
        .{
            .name = "test_func",
            .offset = 0,
            .size = 4,
            .is_global = true,
            .is_function = true,
            .is_external = false,
        },
    };

    var output: std.ArrayList(u8) = .empty;
    defer output.deinit(allocator);

    try generateObjectFile(
        allocator,
        .arm64win,
        code,
        &.{},
        symbols,
        &.{},
        &.{},
        &output,
    );

    // Verify COFF machine type (ARM64 = 0xAA64)
    const machine = std.mem.readInt(u16, output.items[0..2], .little);
    try std.testing.expectEqual(@as(u16, 0xAA64), machine);
}

test "generate aarch64 windows object with unwind sections" {
    const allocator = std.testing.allocator;

    const code = &[_]u8{
        0xFD, 0x7B, 0xBA, 0xA9, // stp x29, x30, [sp, #-96]!
        0xFD, 0x03, 0x00, 0x91, // mov x29, sp
        0xF3, 0x53, 0x01, 0xA9, // stp x19, x20, [sp, #16]
        0xF3, 0x53, 0x41, 0xA9, // ldp x19, x20, [sp, #16]
        0xFD, 0x7B, 0xC6, 0xA8, // ldp x29, x30, [sp], #96
        0xC0, 0x03, 0x5F, 0xD6, // ret
    };

    const x19_bit = @as(u32, 1) << 19;
    const x20_bit = @as(u32, 1) << 20;
    const symbols = &[_]Symbol{
        .{
            .name = "test_func",
            .offset = 0,
            .size = code.len,
            .is_global = true,
            .is_function = true,
            .is_external = false,
            .prologue_size = 12,
            .frame_size = 96,
            .callee_saved_mask = x19_bit | x20_bit,
            .epilogue_offset = 12,
        },
    };

    var output: std.ArrayList(u8) = .empty;
    defer output.deinit(allocator);

    try generateObjectFile(
        allocator,
        .arm64win,
        code,
        &.{},
        symbols,
        &.{},
        &.{},
        &output,
    );

    const machine = std.mem.readInt(u16, output.items[0..2], .little);
    try std.testing.expectEqual(@as(u16, 0xAA64), machine);

    const num_sections = std.mem.readInt(u16, output.items[2..4], .little);
    try std.testing.expectEqual(@as(u16, 3), num_sections);
}

test "x86_64 windows object covers recorded helper ranges without symbols" {
    const allocator = std.testing.allocator;

    // A procedure followed by an inline helper that has no symbol of its own.
    const code = &[_]u8{
        0x55, 0x48, 0x89, 0xE5, 0x5D, 0xC3, // push rbp; mov rbp, rsp; pop rbp; ret
        0x55, 0x48, 0x89, 0xE5, 0x5D, 0xC3, // the helper: same shape
    };
    const symbols = &[_]Symbol{
        .{
            .name = "proc",
            .offset = 0,
            .size = 6,
            .is_global = false,
            .is_function = true,
            .is_external = false,
            .prologue_size = 4,
            .epilogue_offset = 4,
        },
    };
    // Code generation records the procedure and the helper alike.
    const recorded = &[_]object.coff.FunctionInfo{
        .{ .start_offset = 0, .end_offset = 6, .prologue_size = 4, .frame_reg_offset = 0, .uses_frame_pointer = true, .stack_alloc = 0, .epilogue_offset = 4 },
        .{ .start_offset = 6, .end_offset = 12, .prologue_size = 4, .frame_reg_offset = 0, .uses_frame_pointer = true, .stack_alloc = 0, .epilogue_offset = 4 },
    };

    for ([_]struct { recorded: []const object.coff.FunctionInfo, entries: u32 }{
        .{ .recorded = &.{}, .entries = 1 },
        .{ .recorded = recorded, .entries = 2 },
    }) |case| {
        var output: std.ArrayList(u8) = .empty;
        defer output.deinit(allocator);
        try generateIndexedObjectFileWithDebug(allocator, .x64win, code, .{}, 0, symbols, &.{}, &.{}, .{ .functions = case.recorded }, .unguarded, null, &output);

        // No .rdata, so .pdata is the second section header; each x64 entry is 12 bytes.
        const num_sections = std.mem.readInt(u16, output.items[2..4], .little);
        try std.testing.expectEqual(@as(u16, 3), num_sections);
        const pdata_header = output.items[20 + 40 ..][0..40];
        try std.testing.expectEqualStrings(".pdata", std.mem.sliceTo(pdata_header[0..8], 0));
        const pdata_size = std.mem.readInt(u32, pdata_header[16..20], .little);
        try std.testing.expectEqual(case.entries * 12, pdata_size);
    }
}

test "an arm32 object's unwind tables cover a helper emitted inside a procedure" {
    const allocator = std.testing.allocator;
    const code: [64]u8 = @splat(0);
    // Both functions share one mark, which their `.eh_frame` records need.
    const marks = [_]object.eh_frame.FrameMark{.{ .offset = 0, .state = .entry(.arm32) }};
    const procedure: object.coff.FunctionInfo = .{ .start_offset = 0, .end_offset = 64, .prologue_size = 16, .frame_reg_offset = 0, .uses_frame_pointer = true, .stack_alloc = 0, .callee_saved_mask = 1 << 4, .marks_len = 1 };
    const helper: object.coff.FunctionInfo = .{ .start_offset = 24, .end_offset = 40, .prologue_size = 8, .frame_reg_offset = 0, .uses_frame_pointer = true, .stack_alloc = 0, .marks_len = 1 };
    var output: std.ArrayList(u8) = .empty;
    defer output.deinit(allocator);
    // Recorded in the order code generation finishes them.
    try generateIndexedObjectFileWithDebug(allocator, .arm32musl, &code, .{}, 0, &.{}, &.{}, &.{}, .{ .functions = &.{ helper, procedure }, .marks = &marks }, .unguarded, null, &output);

    const Elf = std.elf.Elf32;
    const header = std.mem.bytesToValue(Elf.Ehdr, output.items[0..@sizeOf(Elf.Ehdr)]);
    try std.testing.expectEqual(@as(u16, 21), header.shnum);
    const index = std.mem.bytesToValue(Elf.Shdr, output.items[header.shoff + 18 * @sizeOf(Elf.Shdr) ..][0..@sizeOf(Elf.Shdr)]);
    // The procedure, the helper, and the rest of the procedure, whose
    // entry is the first one's.
    const expected = [_][2]u32{ .{ 0, 0 }, .{ 24, 16 }, .{ 40, 0 } };
    try std.testing.expectEqualSlices(u8, std.mem.sliceAsBytes(&expected), output.items[index.offset..][0..index.size]);
}

test "ELF objects declare the OSABI their target's linker looks for" {
    const cases = [_]struct { target: RocTarget, osabi: u8 }{
        .{ .target = .x64openbsd, .osabi = 12 },
        .{ .target = .x64freebsd, .osabi = 9 },
        .{ .target = .x64netbsd, .osabi = 0 },
        .{ .target = .x64musl, .osabi = 0 },
    };

    for (cases) |case| {
        var output: std.ArrayList(u8) = .empty;
        defer output.deinit(std.testing.allocator);

        try generateObjectFile(
            std.testing.allocator,
            case.target,
            &[_]u8{0xC3}, // ret
            &.{},
            &.{},
            &.{},
            &.{},
            &output,
        );

        // e_ident[EI_OSABI]
        try std.testing.expectEqual(case.osabi, output.items[7]);
    }
}

test "static strings are emitted into readonly object sections for native targets" {
    const required = "readonly string literal longer than thirty bytes";
    const forbidden = "INTERMEDIATE_ONLY_SHOULD_NOT_BE_EMITTED";

    const targets = [_]RocTarget{
        .x64mac,
        .arm64mac,
        .x64musl,
        .arm64musl,
        .x64glibc,
        .arm64glibc,
        .x64win,
        .arm64win,
        .x64freebsd,
        .x64openbsd,
        .x64netbsd,
        .x64elf,
    };

    for (targets) |target| {
        try expectReadonlyObjectDataForTarget(target, required, forbidden);
    }
}

fn expectReadonlyObjectDataForTarget(target: RocTarget, required: []const u8, forbidden: []const u8) (Allocator.Error || error{ UnsupportedTarget, InvalidObjectFile, SectionNotFound, TestUnexpectedResult })!void {
    const allocator = std.testing.allocator;
    const code = switch (isaOfOrNull(target) orelse return error.UnsupportedTarget) {
        .aarch64 => &[_]u8{ 0xC0, 0x03, 0x5F, 0xD6 }, // ret
        .x86_64 => &[_]u8{0xC3}, // ret
        .arm32 => &[_]u8{ 0x1E, 0xFF, 0x2F, 0xE1 }, // bx lr
    };
    const rodata = required;
    const symbols = [_]Symbol{
        .{
            .name = "roc__hstring",
            .section = .rodata,
            .offset = 0,
            .size = rodata.len,
            .is_global = true,
            .is_function = false,
            .is_external = false,
        },
    };

    var output = std.ArrayList(u8).empty;
    defer output.deinit(allocator);

    try generateObjectFile(
        allocator,
        target,
        code,
        rodata,
        &symbols,
        &.{},
        &.{},
        &output,
    );

    const readonly = try readonlySection(target, output.items);
    try std.testing.expect(std.mem.find(u8, readonly, required) != null);
    try std.testing.expect(std.mem.find(u8, output.items, forbidden) == null);
}

fn readonlySection(target: RocTarget, object_bytes: []const u8) error{ UnsupportedTarget, InvalidObjectFile, SectionNotFound }![]const u8 {
    return switch (roc_target.classifyOs(target.toOsTag())) {
        .macos => try machoSection(object_bytes, "__const"),
        .windows => try coffSectionData(object_bytes, ".rdata"),
        // Pointer-bearing read-only data is `.data.rel.ro`.
        .linux, .freebsd, .openbsd, .netbsd => elfSectionData(object_bytes, ".rodata") catch |err| switch (err) {
            error.SectionNotFound => try elfSectionData(object_bytes, ".data.rel.ro"),
            error.InvalidObjectFile, error.UnsupportedTarget => return err,
        },
        .other => error.UnsupportedTarget,
    };
}

/// The contents of the named section of a 64-bit ELF object.
pub fn elfSectionData(bytes: []const u8, wanted_name: []const u8) error{ InvalidObjectFile, UnsupportedTarget, SectionNotFound }![]const u8 {
    if (bytes.len < 64) return error.InvalidObjectFile;
    if (!std.mem.eql(u8, bytes[0..4], "\x7fELF")) return error.InvalidObjectFile;
    if (bytes[4] != 2) return error.UnsupportedTarget;

    const e_shoff = std.mem.readInt(u64, bytes[40..48], .little);
    const e_shentsize = std.mem.readInt(u16, bytes[58..60], .little);
    const e_shnum = std.mem.readInt(u16, bytes[60..62], .little);
    const e_shstrndx = std.mem.readInt(u16, bytes[62..64], .little);
    if (e_shoff == 0 or e_shnum == 0) return error.SectionNotFound;
    if (e_shoff + @as(u64, e_shnum) * e_shentsize > bytes.len) return error.InvalidObjectFile;
    if (e_shstrndx >= e_shnum) return error.InvalidObjectFile;

    const shstr_hdr_offset = e_shoff + @as(u64, e_shstrndx) * e_shentsize;
    if (shstr_hdr_offset + 64 > bytes.len) return error.InvalidObjectFile;
    const shstr_hdr = bytes[@intCast(shstr_hdr_offset)..];
    const shstr_offset = std.mem.readInt(u64, shstr_hdr[24..32], .little);
    const shstr_size = std.mem.readInt(u64, shstr_hdr[32..40], .little);
    if (shstr_offset + shstr_size > bytes.len) return error.InvalidObjectFile;
    const shstr = bytes[@intCast(shstr_offset)..@intCast(shstr_offset + shstr_size)];

    var i: u16 = 0;
    while (i < e_shnum) : (i += 1) {
        const sh_offset = e_shoff + @as(u64, i) * e_shentsize;
        if (sh_offset + 64 > bytes.len) return error.InvalidObjectFile;
        const sh = bytes[@intCast(sh_offset)..];
        const name_offset = std.mem.readInt(u32, sh[0..4], .little);
        if (name_offset >= shstr.len) return error.InvalidObjectFile;
        const name_tail = shstr[name_offset..];
        const name_len = std.mem.findScalar(u8, name_tail, 0) orelse return error.InvalidObjectFile;
        const name = name_tail[0..name_len];
        if (!std.mem.eql(u8, name, wanted_name)) continue;

        const section_offset = std.mem.readInt(u64, sh[24..32], .little);
        const section_size = std.mem.readInt(u64, sh[32..40], .little);
        if (section_offset + section_size > bytes.len) return error.InvalidObjectFile;
        return bytes[@intCast(section_offset)..@intCast(section_offset + section_size)];
    }

    return error.SectionNotFound;
}

fn machoSection(bytes: []const u8, wanted_name: []const u8) error{ InvalidObjectFile, SectionNotFound }![]const u8 {
    if (bytes.len < 32) return error.InvalidObjectFile;
    if (std.mem.readInt(u32, bytes[0..4], .little) != 0xfeedfacf) return error.InvalidObjectFile;

    const ncmds = std.mem.readInt(u32, bytes[16..20], .little);
    var command_offset: usize = 32;
    var command_index: u32 = 0;
    while (command_index < ncmds) : (command_index += 1) {
        if (command_offset + 8 > bytes.len) return error.InvalidObjectFile;
        const cmd = std.mem.readInt(u32, bytes[command_offset..][0..4], .little);
        const cmdsize = std.mem.readInt(u32, bytes[command_offset..][4..8], .little);
        if (cmdsize < 8 or command_offset + cmdsize > bytes.len) return error.InvalidObjectFile;

        if (cmd == 0x19) {
            if (cmdsize < 72) return error.InvalidObjectFile;
            const nsects = std.mem.readInt(u32, bytes[command_offset + 64 ..][0..4], .little);
            var section_offset = command_offset + 72;
            var section_index: u32 = 0;
            while (section_index < nsects) : (section_index += 1) {
                if (section_offset + 80 > bytes.len) return error.InvalidObjectFile;
                const raw_name = bytes[section_offset..][0..16];
                const name_len = std.mem.findScalar(u8, raw_name, 0) orelse raw_name.len;
                const name = raw_name[0..name_len];
                if (std.mem.eql(u8, name, wanted_name)) {
                    const size = std.mem.readInt(u64, bytes[section_offset + 40 ..][0..8], .little);
                    const offset = std.mem.readInt(u32, bytes[section_offset + 48 ..][0..4], .little);
                    if (@as(u64, offset) + size > bytes.len) return error.InvalidObjectFile;
                    const start: usize = @intCast(offset);
                    const end: usize = @intCast(@as(u64, offset) + size);
                    return bytes[start..end];
                }
                section_offset += 80;
            }
        }

        command_offset += cmdsize;
    }

    return error.SectionNotFound;
}

fn coffSectionData(bytes: []const u8, wanted_name: []const u8) error{ InvalidObjectFile, SectionNotFound }![]const u8 {
    if (bytes.len < 20) return error.InvalidObjectFile;
    const number_of_sections = std.mem.readInt(u16, bytes[2..4], .little);
    const optional_header_size = std.mem.readInt(u16, bytes[16..18], .little);
    var section_offset: usize = 20 + optional_header_size;

    var section_index: u16 = 0;
    while (section_index < number_of_sections) : (section_index += 1) {
        if (section_offset + 40 > bytes.len) return error.InvalidObjectFile;
        const raw_name = bytes[section_offset..][0..8];
        const name_len = std.mem.findScalar(u8, raw_name, 0) orelse raw_name.len;
        var name: []const u8 = raw_name[0..name_len];
        if (name.len > 1 and name[0] == '/') {
            // A long name: "/offset" into the string table after the symbols.
            const symoff = std.mem.readInt(u32, bytes[8..12], .little);
            const count = std.mem.readInt(u32, bytes[12..16], .little);
            if (symoff + count * 18 > bytes.len) return error.InvalidObjectFile;
            const strings = bytes[symoff + count * 18 ..];
            const offset = std.fmt.parseInt(usize, name[1..], 10) catch return error.InvalidObjectFile;
            if (offset >= strings.len) return error.InvalidObjectFile;
            name = std.mem.sliceTo(strings[offset..], 0);
        }
        if (std.mem.eql(u8, name, wanted_name)) {
            const size = std.mem.readInt(u32, bytes[section_offset + 16 ..][0..4], .little);
            const offset = std.mem.readInt(u32, bytes[section_offset + 20 ..][0..4], .little);
            if (@as(u64, offset) + @as(u64, size) > bytes.len) return error.InvalidObjectFile;
            const start: usize = @intCast(offset);
            const end: usize = @intCast(@as(u64, offset) + @as(u64, size));
            return bytes[start..end];
        }
        section_offset += 40;
    }

    return error.SectionNotFound;
}

// repro for https://github.com/roc-lang/roc/issues/11129
//
// Writing an object must cost about as much as the number of symbols plus the
// number of relocations. Resolving each relocation's target by comparing it
// against every symbol name instead costs symbols x relocations, so an
// application whose string literals are all distinct -- one readonly data
// symbol per literal, one relocation per use -- pays quadratic cost in the
// number of literals.
//
// The assertion is a growth ratio rather than a wall-clock budget so it does
// not depend on machine speed: growing the object 16x must grow the work
// roughly 16x, not 16x16.
test "object writing cost grows with symbols plus relocations, not their product" {
    const allocator = std.testing.allocator;

    const small_count = 500;
    const large_count = 8000;
    const growth = large_count / small_count;
    // Cost proportional to symbols + relocations grows by `growth`; cost
    // proportional to symbols x relocations grows by `growth * growth`. Leave a
    // wide margin above linear growth while staying far below quadratic.
    const budget_factor = growth * 4;

    const small_ns = @max(1, try fastestObjectWriteNs(allocator, small_count));
    const large_ns = try fastestObjectWriteNs(allocator, large_count);

    if (large_ns > small_ns * budget_factor) {
        std.debug.print(
            "growing the object {d}x grew object writing {d}x ({d} ns for {d} symbols, {d} ns for {d} symbols): " ++
                "relocation targets are being resolved by scanning every symbol\n",
            .{ growth, large_ns / small_ns, small_ns, small_count, large_ns, large_count },
        );
        return error.ObjectWritingScalesWithSymbolsTimesRelocations;
    }
}

/// Prefix shared by the generated data symbol names in the scaling test. A
/// shared prefix and a fixed width are what string literal symbols look like,
/// and they keep every name comparison the same cost.
const scaling_test_symbol_prefix = "roc__str_lit_";

/// Errors the scaling test's timing helpers can surface: allocating the inputs,
/// formatting a symbol name, and writing the object itself.
const ObjectWriteTimingError = Allocator.Error || error{ NoSpaceLeft, UnsupportedTarget };

/// Fastest of several runs of `timeObjectWriteWithDistinctDataSymbols`, so that
/// a scheduling hiccup during one run cannot decide the measured growth.
fn fastestObjectWriteNs(allocator: Allocator, count: usize) ObjectWriteTimingError!u64 {
    var fastest: u64 = std.math.maxInt(u64);
    for (0..3) |_| {
        fastest = @min(fastest, try timeObjectWriteWithDistinctDataSymbols(allocator, count));
    }
    return fastest;
}

/// Nanoseconds spent writing an object with `count` distinct readonly data
/// symbols, each referenced by exactly one text relocation.
fn timeObjectWriteWithDistinctDataSymbols(allocator: Allocator, count: usize) ObjectWriteTimingError!u64 {
    const name_width = scaling_test_symbol_prefix.len + 7;

    const name_bytes = try allocator.alloc(u8, count * name_width);
    defer allocator.free(name_bytes);

    const symbols = try allocator.alloc(Symbol, count);
    defer allocator.free(symbols);

    const relocations = try allocator.alloc(Relocation, count);
    defer allocator.free(relocations);

    const rodata = try allocator.alloc(u8, count * 8);
    defer allocator.free(rodata);
    @memset(rodata, 0);

    const code = try allocator.alloc(u8, count * 8);
    defer allocator.free(code);
    @memset(code, 0);

    for (0..count) |i| {
        const name = try std.fmt.bufPrint(
            name_bytes[i * name_width ..][0..name_width],
            scaling_test_symbol_prefix ++ "{d:0>7}",
            .{i},
        );
        symbols[i] = .{
            .name = name,
            .section = .rodata,
            .offset = i * 8,
            .size = 8,
            .is_global = false,
            .is_function = false,
            .is_external = false,
        };
        relocations[i] = .{ .linked_data = .{ .offset = i * 8, .name = name } };
    }

    var output: std.ArrayList(u8) = .empty;
    defer output.deinit(allocator);

    const io = std.testing.io;
    const started_ns = std.Io.Timestamp.now(io, .awake).nanoseconds;
    try generateObjectFile(allocator, .x64linux, code, rodata, symbols, relocations, &.{}, &output);
    const finished_ns = std.Io.Timestamp.now(io, .awake).nanoseconds;

    return @intCast(@max(0, finished_ns - started_ns));
}

test "indexed object relocations preserve targets through format symbol ordering" {
    const allocator = std.testing.allocator;
    const symbols = [_]Symbol{
        .{ .name = "external_function", .offset = 0, .size = 0, .is_global = true, .is_function = true, .is_external = true },
        .{ .name = "global_data", .section = .rodata, .offset = 8, .size = 8, .is_global = true, .is_function = false, .is_external = false },
        .{ .name = "local_data", .section = .rodata, .offset = 16, .size = 8, .is_global = false, .is_function = false, .is_external = false },
        .{ .name = "unused_local", .offset = 24, .size = 8, .is_global = false, .is_function = true, .is_external = false },
    };
    var table: SymbolTable.Table = .{};
    defer table.deinit(allocator);
    var ids: [symbols.len]SymbolTable.Id = undefined;
    for (symbols, &ids) |symbol, *id| id.* = try table.internEmitted(allocator, symbol.name);
    const data_relocations = [_]IndexedDataRelocation{
        .{ .offset = 0, .symbol = ids[2], .addend = 3 },
        .{ .offset = 24, .symbol = ids[0] },
    };
    inline for ([_]RocTarget{ .x64linux, .arm64linux, .x64mac, .arm64mac, .x64win, .arm64win }) |target| {
        const isa = comptime isaOf(target);
        const relocations = [_]IndexedRelocation{
            .{ .linked_data = .{ .offset = 8, .symbol = ids[2], .kind = switch (isa) {
                .arm32 => @compileError("the targets above are 64-bit"),
                .x86_64 => .rel32,
                .aarch64 => .page21,
            } } },
            .{ .linked_function = .{ .offset = 0, .symbol = ids[0], .kind = switch (isa) {
                .arm32 => @compileError("the targets above are 64-bit"),
                .x86_64 => .x86_call_rel32,
                .aarch64 => .aarch64_call26,
            } } },
            .{ .linked_data = .{ .offset = 12, .symbol = ids[2], .kind = switch (isa) {
                .arm32 => @compileError("the targets above are 64-bit"),
                .x86_64 => .rel32,
                .aarch64 => .pageoff12,
            } } },
            .{ .linked_data = .{ .offset = 16, .symbol = ids[1] } },
        };
        var output: std.ArrayList(u8) = .empty;
        defer output.deinit(allocator);
        const zero_piece = [1]UnitImage.SectionPiece{.{ .offset = 0, .bytes = &(@as([32]u8, @splat(0))) }};
        try generateIndexedObjectFileWithDebug(allocator, target, &(@as([32]u8, @splat(0))), .whole(&zero_piece), 0, &symbols, &relocations, &data_relocations, .{}, .unguarded, null, &output);
        const decoded = try TestObjectTables.read(target, output.items);
        const expected = [_][]const u8{ "local_data", "external_function", "local_data", "global_data" };
        try std.testing.expectEqual(@as(usize, 4), decoded.text.len / decoded.relocation_size);
        try std.testing.expectEqual(@as(usize, 2), decoded.data.len / decoded.relocation_size);
        const expected_types: [4]usize = switch (decoded.format) {
            .elf => switch (isa) {
                .arm32 => @compileError("the targets above are 64-bit"),
                .x86_64 => .{ 2, 4, 2, 1 },
                .aarch64 => .{ 275, 283, 277, 257 },
            },
            .macho => switch (isa) {
                .arm32 => @compileError("the targets above are 64-bit"),
                .x86_64 => .{ 1, 2, 1, 0 },
                .aarch64 => .{ 3, 2, 4, 0 },
            },
            .coff => switch (isa) {
                .arm32 => @compileError("the targets above are 64-bit"),
                .x86_64 => .{ 4, 4, 4, 1 },
                .aarch64 => .{ 4, 3, 6, 14 },
            },
        };
        for (expected, relocations, 0..) |name, relocation, i| {
            const record = decoded.text[i * decoded.relocation_size ..][0..decoded.relocation_size];
            try std.testing.expectEqual(relocation.getOffset(), decoded.offset(record));
            try std.testing.expectEqualStrings(name, decoded.targetName(record));
            try std.testing.expectEqual(expected_types[i], decoded.relocationType(record));
        }
        try std.testing.expectEqualStrings("local_data", decoded.targetName(decoded.data[0..decoded.relocation_size]));
        // A symbol only relocations reference keeps its local binding.
        if (decoded.format == .macho) try std.testing.expectEqual(@as(u8, 0), decoded.machoSymbolType(decoded.data[0..decoded.relocation_size]) & 0x01);
        try std.testing.expectEqualStrings("external_function", decoded.targetName(decoded.data[decoded.relocation_size..]));
        if (decoded.format == .elf) {
            try std.testing.expectEqual(@as(i64, 3), std.mem.readInt(i64, decoded.data[16..24], .little));
            try std.testing.expectEqual(@as(i64, switch (isa) {
                .arm32 => @compileError("the targets above are 64-bit"),
                .x86_64 => -4,
                .aarch64 => 0,
            }), std.mem.readInt(i64, decoded.text[decoded.relocation_size + 16 ..][0..8], .little));
        } else {
            const bytes = try readonlySection(target, output.items);
            try std.testing.expectEqual(@as(u64, 3), std.mem.readInt(u64, bytes[0..8], .little));
        }
    }
}

/// Independent views of the serialized symbol and relocation tables used by tests.
const TestObjectTables = struct {
    format: enum { elf, macho, coff },
    text: []const u8,
    data: []const u8,
    symbols: []const u8,
    strings: []const u8,
    relocation_size: usize,

    fn read(target: RocTarget, bytes: []const u8) error{ InvalidObjectFile, UnsupportedTarget, SectionNotFound }!TestObjectTables {
        switch (roc_target.classifyOs(target.toOsTag())) {
            .linux => return .{
                .format = .elf,
                .text = try elfSectionData(bytes, ".rela.text"),
                .data = try elfSectionData(bytes, ".rela.data.rel.ro"),
                .symbols = try elfSectionData(bytes, ".symtab"),
                .strings = try elfSectionData(bytes, ".strtab"),
                .relocation_size = 24,
            },
            .windows => {
                const symoff = read32(bytes, 8);
                const count = read32(bytes, 12);
                const textoff = read32(bytes, 20 + 24);
                const textcount = read16(bytes, 20 + 32);
                const dataoff = read32(bytes, 60 + 24);
                const datacount = read16(bytes, 60 + 32);
                return .{ .format = .coff, .text = bytes[textoff..][0 .. textcount * 10], .data = bytes[dataoff..][0 .. datacount * 10], .symbols = bytes[symoff..][0 .. count * 18], .strings = bytes[symoff + count * 18 ..], .relocation_size = 10 };
            },
            .macos => {
                var text: []const u8 = &.{};
                var data: []const u8 = &.{};
                var symbols: []const u8 = &.{};
                var strings: []const u8 = &.{};
                var command: usize = 32;
                for (0..read32(bytes, 16)) |_| {
                    const kind = read32(bytes, command);
                    if (kind == 0x19) {
                        for (0..read32(bytes, command + 64)) |i| {
                            const section = bytes[command + 72 + i * 80 ..][0..80];
                            const relocoff = read32(section, 56);
                            const count = read32(section, 60);
                            if (std.mem.eql(u8, std.mem.sliceTo(section[0..16], 0), "__text")) text = bytes[relocoff..][0 .. count * 8];
                            if (std.mem.eql(u8, std.mem.sliceTo(section[0..16], 0), "__const")) data = bytes[relocoff..][0 .. count * 8];
                        }
                    } else if (kind == 2) {
                        symbols = bytes[read32(bytes, command + 8)..][0 .. read32(bytes, command + 12) * 16];
                        strings = bytes[read32(bytes, command + 16)..][0..read32(bytes, command + 20)];
                    }
                    command += read32(bytes, command + 4);
                }
                return .{ .format = .macho, .text = text, .data = data, .symbols = symbols, .strings = strings, .relocation_size = 8 };
            },
            .freebsd, .openbsd, .netbsd, .other => return error.UnsupportedTarget,
        }
    }

    fn targetName(self: TestObjectTables, relocation: []const u8) []const u8 {
        const index = switch (self.format) {
            .elf => read32(relocation, 12),
            .coff => read32(relocation, 4),
            .macho => read32(relocation, 4) & 0x00ff_ffff,
        };
        const name_offset = switch (self.format) {
            .elf => read32(self.symbols, index * 24),
            .macho => read32(self.symbols, index * 16),
            .coff => read32(self.symbols, index * 18 + 4),
        };
        const name = std.mem.sliceTo(self.strings[name_offset..], 0);
        return if (self.format == .macho) name[1..] else name;
    }

    /// The `n_type` of the symbol a Mach-O relocation record names.
    fn machoSymbolType(self: TestObjectTables, relocation: []const u8) u8 {
        const index = read32(relocation, 4) & 0x00ff_ffff;
        return self.symbols[index * 16 + 4];
    }

    fn relocationType(self: TestObjectTables, record: []const u8) usize {
        return switch (self.format) {
            .elf => read32(record, 8),
            .coff => read16(record, 8),
            .macho => read32(record, 4) >> 28,
        };
    }

    fn offset(self: TestObjectTables, record: []const u8) u64 {
        return if (self.format == .elf) std.mem.readInt(u64, record[0..8], .little) else read32(record, 0);
    }

    fn read32(bytes: []const u8, at: usize) usize {
        return std.mem.readInt(u32, bytes[at..][0..4], .little);
    }

    fn read16(bytes: []const u8, at: usize) usize {
        return std.mem.readInt(u16, bytes[at..][0..2], .little);
    }
};

test "separate static data objects expose private backing symbols to code objects" {
    const allocator = std.testing.allocator;
    const Compiler = @import("ObjectFileCompiler.zig");
    const private_export_index: u32 = 0;
    const relocations = [_]Compiler.StaticDataRelocation{.{
        .offset = 0,
        .target_symbol_name = "private_backing",
        .target = .{ .data_symbol = @fromBackingInt(@intCast(private_export_index)) },
    }};
    const exports = [_]Compiler.StaticDataExport{
        .{ .symbol_name = "private_backing", .bytes = &(@as([8]u8, @splat(0))), .alignment = 8, .is_global = false, .is_exported = false },
        .{ .symbol_name = "public_root", .bytes = &(@as([8]u8, @splat(0))), .alignment = 8, .relocations = &relocations },
    };
    var compiler = Compiler.ObjectFileCompiler.init(allocator);
    var result = try compiler.compileStaticDataObject(&exports, .x64linux);
    defer result.deinit();
    const decoded = try TestObjectTables.read(.x64linux, result.object_bytes);
    var found: usize = 0;
    for (0..decoded.symbols.len / 24) |index| {
        const symbol = decoded.symbols[index * 24 ..][0..24];
        const name_offset = TestObjectTables.read32(symbol, 0);
        const name = std.mem.sliceTo(decoded.strings[name_offset..], 0);
        const private = std.mem.eql(u8, name, "private_backing");
        if (!private and !std.mem.eql(u8, name, "public_root")) continue;
        found += 1;
        // LLVM can fold a root's address relocation into its separate code
        // object. The backing must have global binding but remain hidden.
        try std.testing.expectEqual(@as(u8, 1), symbol[4] >> 4); // STB_GLOBAL
        try std.testing.expectEqual(@as(u8, if (private) 2 else 0), symbol[5] & 3); // visibility
    }
    try std.testing.expectEqual(@as(usize, 2), found);
}

test "all-zero static data without relocations is declared as zero-fill, not stored" {
    const allocator = std.testing.allocator;
    const Compiler = @import("ObjectFileCompiler.zig");
    const zeros = @as([65536]u8, @splat(0));
    var exports: std.ArrayList(Compiler.StaticDataExport) = .empty;
    defer exports.deinit(allocator);
    // Capture the table's actual export index before adding its descriptor.
    const table_id = exports.items.len;
    try exports.append(allocator, .{ .symbol_name = "table", .bytes = &zeros, .symbol_offset = 8, .alignment = 8, .is_exported = false });
    const relocations = [_]Compiler.StaticDataRelocation{.{ .offset = 0, .target_symbol_name = "table", .target = .{ .data_symbol = @fromBackingInt(@intCast(table_id)) }, .addend = 8 }};
    // The descriptor is zeroed too, but its relocation requires stored data.
    try exports.append(allocator, .{ .symbol_name = "descriptor", .bytes = &(@as([24]u8, @splat(0))), .alignment = 8, .is_exported = false, .relocations = &relocations });
    try exports.append(allocator, .{ .symbol_name = "filled", .bytes = &.{ 1, 2, 3, 4, 5, 6, 7, 8 }, .alignment = 8, .is_exported = false });
    for ([_]RocTarget{ .x64linux, .x64mac, .x64win }) |target| {
        var compiler = Compiler.ObjectFileCompiler.init(allocator);
        var result = try compiler.compileStaticDataObject(exports.items, target);
        defer result.deinit();
        // The object declares the table's 64 KB and stores none of it.
        try std.testing.expect(result.object_bytes.len < zeros.len);
        const zero_fill = try zeroFillSection(target, result.object_bytes);
        try std.testing.expectEqual(@as(u64, zeros.len), zero_fill.size);
        try std.testing.expect(zero_fill.stores_no_bytes);
        // The descriptor's relocation survives and names the table.
        const decoded = try TestObjectTables.read(target, result.object_bytes);
        try std.testing.expectEqual(@as(usize, 1), decoded.data.len / decoded.relocation_size);
        // The table's symbol lives in the zero-fill section, past its header
        // word; the other two stay in readonly data.
        try std.testing.expectEqual(zero_fill.section_number, try symbolSectionNumber(decoded, "table"));
        try std.testing.expect(zero_fill.section_number != try symbolSectionNumber(decoded, "descriptor"));
        try std.testing.expect(zero_fill.section_number != try symbolSectionNumber(decoded, "filled"));
    }
}

const ZeroFillSection = struct { size: u64, stores_no_bytes: bool, section_number: u32 };

/// The zero-fill section an object declares: `.bss` on ELF and COFF,
/// `__bss` on Mach-O.
fn zeroFillSection(target: RocTarget, bytes: []const u8) error{ InvalidObjectFile, UnsupportedTarget, SectionNotFound }!ZeroFillSection {
    switch (roc_target.classifyOs(target.toOsTag())) {
        .linux => {
            const e_shoff = std.mem.readInt(u64, bytes[40..48], .little);
            const e_shentsize = std.mem.readInt(u16, bytes[58..60], .little);
            const e_shnum = std.mem.readInt(u16, bytes[60..62], .little);
            const e_shstrndx = std.mem.readInt(u16, bytes[62..64], .little);
            const shstr_hdr = e_shoff + @as(u64, e_shstrndx) * e_shentsize;
            const shstr = bytes[@intCast(std.mem.readInt(u64, bytes[@intCast(shstr_hdr + 24)..][0..8], .little))..];
            for (0..e_shnum) |index| {
                const header = bytes[@intCast(e_shoff + index * e_shentsize)..][0..64];
                const name = std.mem.sliceTo(shstr[std.mem.readInt(u32, header[0..4], .little)..], 0);
                if (!std.mem.eql(u8, name, ".bss")) continue;
                return .{
                    .size = std.mem.readInt(u64, header[32..40], .little),
                    .stores_no_bytes = std.mem.readInt(u32, header[4..8], .little) == 8, // SHT_NOBITS
                    .section_number = @intCast(index),
                };
            }
            return error.SectionNotFound;
        },
        .macos => {
            var command: usize = 32;
            for (0..TestObjectTables.read32(bytes, 16)) |_| {
                if (TestObjectTables.read32(bytes, command) == 0x19) {
                    for (0..TestObjectTables.read32(bytes, command + 64)) |i| {
                        const section = bytes[command + 72 + i * 80 ..][0..80];
                        if (!std.mem.eql(u8, std.mem.sliceTo(section[0..16], 0), "__bss")) continue;
                        return .{
                            .size = std.mem.readInt(u64, section[40..48], .little),
                            .stores_no_bytes = TestObjectTables.read32(section, 48) == 0 and TestObjectTables.read32(section, 64) & 0xff == 0x1, // no offset, S_ZEROFILL
                            .section_number = @intCast(i + 1),
                        };
                    }
                }
                command += TestObjectTables.read32(bytes, command + 4);
            }
            return error.SectionNotFound;
        },
        .windows => {
            const count = TestObjectTables.read16(bytes, 2);
            for (0..count) |index| {
                const header = bytes[20 + index * 40 ..][0..40];
                if (!std.mem.eql(u8, std.mem.sliceTo(header[0..8], 0), ".bss")) continue;
                return .{
                    .size = TestObjectTables.read32(header, 16),
                    .stores_no_bytes = TestObjectTables.read32(header, 20) == 0 and TestObjectTables.read32(header, 36) & 0x80 != 0, // no raw data, IMAGE_SCN_CNT_UNINITIALIZED_DATA
                    .section_number = @intCast(index + 1),
                };
            }
            return error.SectionNotFound;
        },
        .freebsd, .openbsd, .netbsd, .other => return error.UnsupportedTarget,
    }
}

/// The section number of the named symbol in a decoded object.
fn symbolSectionNumber(decoded: TestObjectTables, wanted: []const u8) error{SymbolNotFound}!u32 {
    switch (decoded.format) {
        .elf => for (0..decoded.symbols.len / 24) |index| {
            const symbol = decoded.symbols[index * 24 ..][0..24];
            const name = std.mem.sliceTo(decoded.strings[TestObjectTables.read32(symbol, 0)..], 0);
            if (std.mem.eql(u8, name, wanted)) return @intCast(TestObjectTables.read16(symbol, 6));
        },
        .macho => for (0..decoded.symbols.len / 16) |index| {
            const symbol = decoded.symbols[index * 16 ..][0..16];
            const name = std.mem.sliceTo(decoded.strings[TestObjectTables.read32(symbol, 0)..], 0);
            if (name.len == wanted.len + 1 and name[0] == '_' and std.mem.eql(u8, name[1..], wanted)) return symbol[5];
        },
        .coff => for (0..decoded.symbols.len / 18) |index| {
            const symbol = decoded.symbols[index * 18 ..][0..18];
            // A name longer than eight bytes is an offset into the string
            // table, whose first four bytes are its own size.
            const name = if (TestObjectTables.read32(symbol, 0) == 0)
                std.mem.sliceTo(decoded.strings[TestObjectTables.read32(symbol, 4)..], 0)
            else
                std.mem.sliceTo(symbol[0..8], 0);
            if (std.mem.eql(u8, name, wanted)) return @intCast(TestObjectTables.read16(symbol, 12));
        },
    }
    return error.SymbolNotFound;
}

test "static data object collection scales linearly and preserves cyclic targets" {
    const allocator = std.testing.allocator;
    const small = @max(1, try fastestStaticObjectNs(allocator, 500));
    const large = try fastestStaticObjectNs(allocator, 8000);
    try std.testing.expect(large <= small * 64);
}

fn fastestStaticObjectNs(allocator: Allocator, count: usize) (@import("ObjectFileCompiler.zig").CompilationError || error{ NoSpaceLeft, InvalidObjectFile, SectionNotFound, TestExpectedEqual })!u64 {
    const Compiler = @import("ObjectFileCompiler.zig");
    const exports = try allocator.alloc(Compiler.StaticDataExport, count);
    defer allocator.free(exports);
    const relocations = try allocator.alloc(Compiler.StaticDataRelocation, count);
    defer allocator.free(relocations);
    const names = try allocator.alloc([32]u8, count);
    defer allocator.free(names);
    for (exports, names, 0..) |*data_export, *name, i| data_export.* = .{
        .symbol_name = try std.fmt.bufPrint(name, "static_target_{d:0>7}", .{i}),
        .bytes = &(@as([8]u8, @splat(0))),
        .alignment = 8,
        .is_global = i % 2 == 0,
    };
    for (relocations, exports, 0..) |*relocation, *data_export, i| {
        const next = (i + 1) % count;
        relocation.* = .{
            .offset = 0,
            .target_symbol_name = exports[next].symbol_name,
            .target = .{ .data_symbol = @fromBackingInt(@intCast(next)) },
            .addend = @intCast(i % 8),
        };
        data_export.relocations = relocations[i..][0..1];
    }
    var compiler = Compiler.ObjectFileCompiler.init(allocator);
    var fastest: u64 = std.math.maxInt(u64);
    for (0..3) |_| {
        const start = std.Io.Timestamp.now(std.testing.io, .awake).nanoseconds;
        var result = try compiler.compileStaticDataObject(exports, .x64linux);
        defer result.deinit();
        const end = std.Io.Timestamp.now(std.testing.io, .awake).nanoseconds;
        fastest = @min(fastest, @as(u64, @intCast(@max(0, end - start))));
        const decoded = try TestObjectTables.read(.x64linux, result.object_bytes);
        try std.testing.expectEqual(count, decoded.data.len / decoded.relocation_size);
        for (0..count) |i| {
            const record = decoded.data[i * decoded.relocation_size ..][0..decoded.relocation_size];
            try std.testing.expectEqual(@as(u64, @intCast(i * 8)), decoded.offset(record));
            try std.testing.expectEqualStrings(exports[(i + 1) % count].symbol_name, decoded.targetName(record));
            try std.testing.expectEqual(@as(i64, @intCast(i % 8)), std.mem.readInt(i64, record[16..24], .little));
        }
    }
    return fastest;
}

test "object encoding preserves borrowed sections through addend patches and allocation failure" {
    try std.testing.checkAllAllocationFailures(std.testing.allocator, exerciseBorrowedObjectSections, .{});
}

fn exerciseBorrowedObjectSections(allocator: Allocator) (Allocator.Error || error{ UnsupportedTarget, InvalidObjectFile, SectionNotFound, TestExpectedEqual })!void {
    for ([_]RocTarget{ .x64linux, .arm64linux, .x64mac, .arm64mac, .x64win, .arm64win }) |target| {
        var code = @as([16]u8, @splat(0));
        var data = @as([16]u8, @splat(0));
        var debug_line = @as([16]u8, @splat(0));
        var debug_info = @as([16]u8, @splat(0));
        const symbols = [_]Symbol{.{ .name = "local_target", .section = .rodata, .offset = 8, .size = 8, .is_global = false, .is_function = false, .is_external = false }};
        const data_relocations = [_]DataRelocation{.{ .offset = 0, .target_symbol_name = "local_target", .addend = 7 }};
        const debug: DebugSections = .{
            .line = &debug_line,
            .abbrev = &.{0},
            .info = &debug_info,
            .line_relocs = &.{.{ .section_offset = 0, .target = .text, .width = .eight, .addend = 3 }},
            .info_relocs = &.{
                .{ .section_offset = 0, .target = .debug_abbrev, .width = .four, .addend = 1 },
                .{ .section_offset = 8, .target = .debug_line, .width = .eight, .addend = 2 },
            },
        };
        var output: std.ArrayList(u8) = .empty;
        defer output.deinit(allocator);
        try generateObjectFileWithDebug(allocator, target, &code, &data, &symbols, &.{}, &data_relocations, debug, &output);
        try std.testing.expectEqualSlices(u8, &(@as([16]u8, @splat(0))), &code);
        try std.testing.expectEqualSlices(u8, &(@as([16]u8, @splat(0))), &data);
        try std.testing.expectEqualSlices(u8, &(@as([16]u8, @splat(0))), &debug_line);
        try std.testing.expectEqualSlices(u8, &(@as([16]u8, @splat(0))), &debug_info);
        const section = try readonlySection(target, output.items);
        const expected_addend: u64 = if (target.toOsTag() == .linux) 0 else 7;
        try std.testing.expectEqual(expected_addend, std.mem.readInt(u64, section[0..8], .little));
        if (target.toOsTag() == .windows) {
            // Addends are stored in the fields; the linker adds the targets.
            const line = try coffSectionData(output.items, ".debug_line");
            try std.testing.expectEqual(@as(u64, 3), std.mem.readInt(u64, line[0..8], .little));
            const info = try coffSectionData(output.items, ".debug_info");
            try std.testing.expectEqual(@as(u32, 1), std.mem.readInt(u32, info[0..4], .little));
            try std.testing.expectEqual(@as(u64, 2), std.mem.readInt(u64, info[8..16], .little));
            try std.testing.expectEqual(@as(usize, 1), (try coffSectionData(output.items, ".debug_abbrev")).len);
        }
        if (target.toOsTag() == .macos) {
            // Mach-O keeps references between debug sections section-relative.
            const info = try machoSection(output.items, "__debug_info");
            try std.testing.expectEqual(@as(u32, 1), std.mem.readInt(u32, info[0..4], .little));
            try std.testing.expectEqual(@as(u64, 2), std.mem.readInt(u64, info[8..16], .little));
        }
    }
}
