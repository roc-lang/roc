//! DWARF debug section serialization for dev-backend object files.
//!
//! Builds `.debug_line`, `.debug_abbrev`, and `.debug_info` byte buffers
//! (DWARF version 4) from the line entries recorded during code generation
//! and the LIR store's source file table. Address fields are emitted as
//! zeroes plus a relocation against the text section, so the per-format
//! object writers can encode them natively.

const std = @import("std");
const base = @import("base");
const Allocator = std.mem.Allocator;

const LineEntry = @import("LirCodeGen.zig").LineEntry;

/// One field inside a debug section that must be relocated to another object
/// section plus an explicit addend.
pub const Reloc = @import("object/mod.zig").DebugReloc;

/// One subprogram entry for `.debug_info`.
pub const ProcEntry = struct {
    /// What a debugger shows for the subprogram: a procedure's source name
    /// when it has one, and otherwise its symbol.
    name: []const u8,
    /// The object symbol the code is linked under, stated only when it
    /// differs from `name`.
    linkage_name: ?[]const u8 = null,
    code_start: u64,
    code_size: u64,
    loc: base.SourceLoc,
};

/// The serialized DWARF sections plus the relocations they need.
pub const Sections = struct {
    debug_line: []u8,
    debug_abbrev: []u8,
    debug_info: []u8,
    line_relocs: []Reloc,
    info_relocs: []Reloc,

    pub fn deinit(self: *Sections, gpa: Allocator) void {
        gpa.free(self.debug_line);
        gpa.free(self.debug_abbrev);
        gpa.free(self.debug_info);
        gpa.free(self.line_relocs);
        gpa.free(self.info_relocs);
    }
};

const DW_LNS_copy = 1;
const DW_LNS_advance_pc = 2;
const DW_LNS_advance_line = 3;
const DW_LNS_set_file = 4;
const DW_LNS_set_column = 5;
const DW_LNE_end_sequence = 1;
const DW_LNE_set_address = 2;

const DW_TAG_compile_unit = 0x11;
const DW_TAG_subprogram = 0x2e;
const DW_AT_name = 0x03;
const DW_AT_stmt_list = 0x10;
const DW_AT_low_pc = 0x11;
const DW_AT_high_pc = 0x12;
const DW_AT_language = 0x13;
const DW_AT_producer = 0x25;
const DW_AT_decl_file = 0x3a;
const DW_AT_decl_line = 0x3b;
const DW_AT_linkage_name = 0x6e;
const DW_FORM_addr = 0x01;
const DW_FORM_data2 = 0x05;
const DW_FORM_data8 = 0x07;
const DW_FORM_string = 0x08;
const DW_FORM_udata = 0x0f;
const DW_FORM_sec_offset = 0x17;
const DW_LANG_Roc = 0x0049;

/// Serializes the three DWARF sections. `source_files` supplies the file
/// table (entries match `SourceLoc.file` indices), `line_entries` must be in
/// ascending code-offset order, and `code_size` is the total text size.
pub fn build(
    gpa: Allocator,
    producer: []const u8,
    source_files: []const []const u8,
    line_entries: []const LineEntry,
    procs: []const ProcEntry,
    code_size: u64,
) Allocator.Error!Sections {
    var line_relocs: std.ArrayList(Reloc) = .empty;
    errdefer line_relocs.deinit(gpa);
    var info_relocs: std.ArrayList(Reloc) = .empty;
    errdefer info_relocs.deinit(gpa);

    const debug_line = try buildLineSection(gpa, source_files, line_entries, code_size, &line_relocs);
    errdefer gpa.free(debug_line);
    const debug_abbrev = try buildAbbrevSection(gpa);
    errdefer gpa.free(debug_abbrev);
    const cu_name = try compileUnitName(gpa, source_files, procs);
    const debug_info = try buildInfoSection(gpa, producer, cu_name, procs, code_size, &info_relocs);
    errdefer gpa.free(debug_info);

    return .{
        .debug_line = debug_line,
        .debug_abbrev = debug_abbrev,
        .debug_info = debug_info,
        .line_relocs = try line_relocs.toOwnedSlice(gpa),
        .info_relocs = try info_relocs.toOwnedSlice(gpa),
    };
}

/// The unit's primary source file: the one most of its located procedures'
/// code comes from, the lowest index on a tie. A `--specialize=no` unit is one
/// module, so this names that module. The source file table is program-wide,
/// so its first entry (always `Builtin`) says nothing about the unit.
fn compileUnitName(
    gpa: Allocator,
    source_files: []const []const u8,
    procs: []const ProcEntry,
) Allocator.Error![]const u8 {
    // Each located procedure also counts one, so empty ones still name a file.
    const weights = try gpa.alloc(u64, source_files.len);
    defer gpa.free(weights);
    @memset(weights, 0);
    for (procs) |proc| {
        if (proc.loc.hasLocation()) weights[proc.loc.fileIndex()] += proc.code_size + 1;
    }
    var best: usize = 0;
    for (weights, 0..) |weight, file| {
        if (weight > weights[best]) best = file;
    }
    return if (source_files.len > 0 and weights[best] > 0) source_files[best] else "roc";
}

fn appendUleb(buf: *std.ArrayList(u8), gpa: Allocator, value: u64) Allocator.Error!void {
    var v = value;
    while (true) {
        const byte: u8 = @intCast(v & 0x7f);
        v >>= 7;
        if (v == 0) {
            try buf.append(gpa, byte);
            return;
        }
        try buf.append(gpa, byte | 0x80);
    }
}

fn appendSleb(buf: *std.ArrayList(u8), gpa: Allocator, value: i64) Allocator.Error!void {
    var v = value;
    while (true) {
        const byte: u8 = @intCast(@as(u64, @bitCast(v)) & 0x7f);
        v >>= 7;
        const sign_clear = v == 0 and (byte & 0x40) == 0;
        const sign_set = v == -1 and (byte & 0x40) != 0;
        if (sign_clear or sign_set) {
            try buf.append(gpa, byte);
            return;
        }
        try buf.append(gpa, byte | 0x80);
    }
}

fn appendInt(buf: *std.ArrayList(u8), gpa: Allocator, comptime T: type, value: T) Allocator.Error!void {
    var bytes: [@sizeOf(T)]u8 = undefined;
    std.mem.writeInt(T, &bytes, value, .little);
    try buf.appendSlice(gpa, &bytes);
}

fn buildLineSection(
    gpa: Allocator,
    source_files: []const []const u8,
    line_entries: []const LineEntry,
    code_size: u64,
    relocs: *std.ArrayList(Reloc),
) Allocator.Error![]u8 {
    var buf: std.ArrayList(u8) = .empty;
    errdefer buf.deinit(gpa);

    // Unit header; the length fields are patched once sizes are known.
    try appendInt(&buf, gpa, u32, 0); // unit_length
    try appendInt(&buf, gpa, u16, 4); // version
    const header_length_at = buf.items.len;
    try appendInt(&buf, gpa, u32, 0); // header_length
    const header_start = buf.items.len;
    try buf.append(gpa, 1); // minimum_instruction_length
    try buf.append(gpa, 1); // maximum_operations_per_instruction
    try buf.append(gpa, 1); // default_is_stmt
    try buf.append(gpa, @bitCast(@as(i8, -5))); // line_base
    try buf.append(gpa, 14); // line_range
    try buf.append(gpa, 13); // opcode_base
    try buf.appendSlice(gpa, &[_]u8{ 0, 1, 1, 1, 1, 0, 0, 0, 1, 0, 0, 1 }); // standard_opcode_lengths
    try buf.append(gpa, 0); // include_directories terminator
    for (source_files) |file| {
        try buf.appendSlice(gpa, file);
        try buf.append(gpa, 0);
        try appendUleb(&buf, gpa, 0); // directory index
        try appendUleb(&buf, gpa, 0); // mtime
        try appendUleb(&buf, gpa, 0); // length
    }
    try buf.append(gpa, 0); // file_names terminator
    const header_len: u32 = @intCast(buf.items.len - header_start);
    std.mem.writeInt(u32, buf.items[header_length_at..][0..4], header_len, .little);

    // Line program: one sequence covering the whole text section.
    try buf.append(gpa, 0); // extended opcode
    try appendUleb(&buf, gpa, 9);
    try buf.append(gpa, DW_LNE_set_address);
    try relocs.append(gpa, .{
        .section_offset = @intCast(buf.items.len),
        .target = .text,
        .width = .eight,
        .addend = 0,
    });
    try appendInt(&buf, gpa, u64, 0);

    var address: u64 = 0;
    var file: u64 = 1;
    var line: i64 = 1;
    var column: u64 = 0;
    for (line_entries) |entry| {
        const entry_file: u64 = @as(u64, entry.loc.fileIndex()) + 1;
        if (entry_file != file) {
            try buf.append(gpa, DW_LNS_set_file);
            try appendUleb(&buf, gpa, entry_file);
            file = entry_file;
        }
        if (entry.loc.column != column) {
            try buf.append(gpa, DW_LNS_set_column);
            try appendUleb(&buf, gpa, entry.loc.column);
            column = entry.loc.column;
        }
        const line_delta = @as(i64, entry.loc.line) - line;
        if (line_delta != 0) {
            try buf.append(gpa, DW_LNS_advance_line);
            try appendSleb(&buf, gpa, line_delta);
            line = entry.loc.line;
        }
        const pc_delta = @as(u64, entry.offset) - address;
        if (pc_delta != 0) {
            try buf.append(gpa, DW_LNS_advance_pc);
            try appendUleb(&buf, gpa, pc_delta);
            address = entry.offset;
        }
        try buf.append(gpa, DW_LNS_copy);
    }

    if (code_size > address) {
        try buf.append(gpa, DW_LNS_advance_pc);
        try appendUleb(&buf, gpa, code_size - address);
    }
    try buf.append(gpa, 0); // extended opcode
    try appendUleb(&buf, gpa, 1);
    try buf.append(gpa, DW_LNE_end_sequence);

    const unit_len: u32 = @intCast(buf.items.len - 4);
    std.mem.writeInt(u32, buf.items[0..4], unit_len, .little);
    return buf.toOwnedSlice(gpa);
}

fn buildAbbrevSection(gpa: Allocator) Allocator.Error![]u8 {
    var buf: std.ArrayList(u8) = .empty;
    errdefer buf.deinit(gpa);

    // Abbrev 1: compile unit with children.
    try appendUleb(&buf, gpa, 1);
    try appendUleb(&buf, gpa, DW_TAG_compile_unit);
    try buf.append(gpa, 1); // DW_CHILDREN_yes
    const cu_attrs = [_][2]u8{
        .{ DW_AT_producer, DW_FORM_string },
        .{ DW_AT_language, DW_FORM_data2 },
        .{ DW_AT_name, DW_FORM_string },
        .{ DW_AT_low_pc, DW_FORM_addr },
        .{ DW_AT_high_pc, DW_FORM_data8 },
        .{ DW_AT_stmt_list, DW_FORM_sec_offset },
    };
    for (cu_attrs) |attr| {
        try appendUleb(&buf, gpa, attr[0]);
        try appendUleb(&buf, gpa, attr[1]);
    }
    try appendUleb(&buf, gpa, 0);
    try appendUleb(&buf, gpa, 0);

    // Subprograms, none with children. An abbreviation states the
    // declaration attributes only for a subprogram with a source location
    // (DWARF file index 0 names no file), and the linkage name only for one
    // whose symbol differs from its name (`subprogramAbbrev`).
    const name_attr = [2]u8{ DW_AT_name, DW_FORM_string };
    const linkage_attr = [2]u8{ DW_AT_linkage_name, DW_FORM_string };
    const pc_attrs = [_][2]u8{
        .{ DW_AT_low_pc, DW_FORM_addr },
        .{ DW_AT_high_pc, DW_FORM_data8 },
    };
    const decl_attrs = [_][2]u8{
        .{ DW_AT_decl_file, DW_FORM_udata },
        .{ DW_AT_decl_line, DW_FORM_udata },
    };
    for ([_]bool{ false, true }) |has_linkage_name| {
        for ([_]bool{ true, false }) |has_loc| {
            try appendUleb(&buf, gpa, subprogramAbbrev(has_loc, has_linkage_name));
            try appendUleb(&buf, gpa, DW_TAG_subprogram);
            try buf.append(gpa, 0); // DW_CHILDREN_no
            try buf.appendSlice(gpa, &name_attr);
            if (has_linkage_name) try buf.appendSlice(gpa, &linkage_attr);
            for (pc_attrs) |attr| try buf.appendSlice(gpa, &attr);
            if (has_loc) for (decl_attrs) |attr| try buf.appendSlice(gpa, &attr);
            try appendUleb(&buf, gpa, 0);
            try appendUleb(&buf, gpa, 0);
        }
    }

    try appendUleb(&buf, gpa, 0); // section terminator
    return buf.toOwnedSlice(gpa);
}

/// The abbreviation code of a subprogram entry with or without a source
/// location and a linkage name. Code 1 is the compile unit.
fn subprogramAbbrev(has_loc: bool, has_linkage_name: bool) u8 {
    return 2 + @as(u8, @intFromBool(!has_loc)) + 2 * @as(u8, @intFromBool(has_linkage_name));
}

fn buildInfoSection(
    gpa: Allocator,
    producer: []const u8,
    cu_name: []const u8,
    procs: []const ProcEntry,
    code_size: u64,
    relocs: *std.ArrayList(Reloc),
) Allocator.Error![]u8 {
    var buf: std.ArrayList(u8) = .empty;
    errdefer buf.deinit(gpa);

    try appendInt(&buf, gpa, u32, 0); // unit_length, patched below
    try appendInt(&buf, gpa, u16, 4); // version
    try relocs.append(gpa, .{
        .section_offset = @intCast(buf.items.len),
        .target = .debug_abbrev,
        .width = .four,
        .addend = 0,
    });
    try appendInt(&buf, gpa, u32, 0); // debug_abbrev_offset
    try buf.append(gpa, 8); // address_size

    // Compile unit DIE.
    try appendUleb(&buf, gpa, 1);
    try buf.appendSlice(gpa, producer);
    try buf.append(gpa, 0);
    try appendInt(&buf, gpa, u16, DW_LANG_Roc);
    try buf.appendSlice(gpa, cu_name);
    try buf.append(gpa, 0);
    try relocs.append(gpa, .{
        .section_offset = @intCast(buf.items.len),
        .target = .text,
        .width = .eight,
        .addend = 0,
    });
    try appendInt(&buf, gpa, u64, 0); // low_pc
    try appendInt(&buf, gpa, u64, code_size); // high_pc (length form)
    try relocs.append(gpa, .{
        .section_offset = @intCast(buf.items.len),
        .target = .debug_line,
        .width = .four,
        .addend = 0,
    });
    try appendInt(&buf, gpa, u32, 0); // stmt_list

    for (procs) |proc| {
        try appendUleb(&buf, gpa, subprogramAbbrev(proc.loc.hasLocation(), proc.linkage_name != null));
        try buf.appendSlice(gpa, proc.name);
        try buf.append(gpa, 0);
        if (proc.linkage_name) |linkage_name| {
            try buf.appendSlice(gpa, linkage_name);
            try buf.append(gpa, 0);
        }
        try relocs.append(gpa, .{
            .section_offset = @intCast(buf.items.len),
            .target = .text,
            .width = .eight,
            .addend = proc.code_start,
        });
        try appendInt(&buf, gpa, u64, 0); // low_pc
        try appendInt(&buf, gpa, u64, proc.code_size); // high_pc (length form)
        if (proc.loc.hasLocation()) {
            try appendUleb(&buf, gpa, @as(u64, proc.loc.fileIndex()) + 1);
            try appendUleb(&buf, gpa, proc.loc.line);
        }
    }

    try appendUleb(&buf, gpa, 0); // children terminator

    const unit_len: u32 = @intCast(buf.items.len - 4);
    std.mem.writeInt(u32, buf.items[0..4], unit_len, .little);
    return buf.toOwnedSlice(gpa);
}

test "DWARF sections expose every linker-owned reference" {
    const gpa = std.testing.allocator;
    const files = [_][]const u8{"main"};
    const entries = [_]LineEntry{
        .{ .offset = 0, .loc = .{ .file = .some(0), .line = 3, .column = 1 }, .region = base.Region.zero() },
        .{ .offset = 16, .loc = .{ .file = .some(0), .line = 4, .column = 5 }, .region = base.Region.zero() },
    };
    const procs = [_]ProcEntry{
        .{ .name = "roc_proc_0", .code_start = 0, .code_size = 32, .loc = .{ .file = .some(0), .line = 3, .column = 1 } },
    };
    var sections = try build(gpa, "roc test", &files, &entries, &procs, 32);
    defer sections.deinit(gpa);

    try std.testing.expect(sections.debug_line.len > 0);
    try std.testing.expect(sections.debug_abbrev.len > 0);
    try std.testing.expect(sections.debug_info.len > 0);
    try std.testing.expectEqual(@as(usize, 1), sections.line_relocs.len);
    try std.testing.expectEqual(.text, sections.line_relocs[0].target);
    try std.testing.expectEqual(.eight, sections.line_relocs[0].width);
    try std.testing.expectEqual(@as(usize, 4), sections.info_relocs.len);
    try std.testing.expectEqual(Reloc{
        .section_offset = 6,
        .target = .debug_abbrev,
        .width = .four,
        .addend = 0,
    }, sections.info_relocs[0]);
    try std.testing.expectEqual(.text, sections.info_relocs[1].target);
    try std.testing.expectEqual(.eight, sections.info_relocs[1].width);
    try std.testing.expectEqual(.debug_line, sections.info_relocs[2].target);
    try std.testing.expectEqual(.four, sections.info_relocs[2].width);
    try std.testing.expectEqual(.text, sections.info_relocs[3].target);
    try std.testing.expectEqual(.eight, sections.info_relocs[3].width);
    // unit_length covers the rest of each section exactly.
    try std.testing.expectEqual(
        sections.debug_line.len - 4,
        std.mem.readInt(u32, sections.debug_line[0..4], .little),
    );
    try std.testing.expectEqual(
        sections.debug_info.len - 4,
        std.mem.readInt(u32, sections.debug_info[0..4], .little),
    );
}

test "DWARF subprograms without a source location omit their declaration" {
    const gpa = std.testing.allocator;
    const files = [_][]const u8{"main"};
    const entries = [_]LineEntry{};
    const procs = [_]ProcEntry{
        .{ .name = "roc_generated", .code_start = 0, .code_size = 16, .loc = base.SourceLoc.none },
    };
    var sections = try build(gpa, "roc test", &files, &entries, &procs, 16);
    defer sections.deinit(gpa);

    // The last DIE before the children terminator: abbrev code, name,
    // low_pc, high_pc, and nothing after.
    const die_len = 1 + "roc_generated".len + 1 + 8 + 8;
    const die_start = sections.debug_info.len - 1 - die_len;
    try std.testing.expectEqual(@as(u8, 3), sections.debug_info[die_start]);
    try std.testing.expectEqual(@as(u8, 0), sections.debug_info[sections.debug_info.len - 1]);
}

/// The compile unit's `DW_AT_name`: the string after the unit header, the
/// abbreviation code, the producer and the language.
fn testCompileUnitName(debug_info: []const u8) []const u8 {
    const producer_start = 4 + 2 + 4 + 1 + 1;
    const producer_end = std.mem.findScalarPos(u8, debug_info, producer_start, 0).?;
    const name_start = producer_end + 1 + 2;
    const name_end = std.mem.findScalarPos(u8, debug_info, name_start, 0).?;
    return debug_info[name_start..name_end];
}

test "issue 13150: a compile unit is named after the file most of its code comes from" {
    const gpa = std.testing.allocator;
    const files = [_][]const u8{ "Builtin", "Utils", "main" };
    const entries = [_]LineEntry{};

    const mostly_utils = [_]ProcEntry{
        .{ .name = "generated", .code_start = 0, .code_size = 64, .loc = base.SourceLoc.none },
        .{ .name = "fold", .code_start = 64, .code_size = 16, .loc = .{ .file = .some(0), .line = 9, .column = 1 } },
        .{ .name = "helper", .code_start = 80, .code_size = 24, .loc = .{ .file = .some(1), .line = 3, .column = 1 } },
        .{ .name = "parse", .code_start = 104, .code_size = 8, .loc = .{ .file = .some(1), .line = 7, .column = 1 } },
    };
    var utils_sections = try build(gpa, "roc test", &files, &entries, &mostly_utils, 112);
    defer utils_sections.deinit(gpa);
    try std.testing.expectEqualStrings("Utils", testCompileUnitName(utils_sections.debug_info));

    const only_main = [_]ProcEntry{
        .{ .name = "main", .code_start = 0, .code_size = 0, .loc = .{ .file = .some(2), .line = 1, .column = 1 } },
    };
    var main_sections = try build(gpa, "roc test", &files, &entries, &only_main, 0);
    defer main_sections.deinit(gpa);
    try std.testing.expectEqualStrings("main", testCompileUnitName(main_sections.debug_info));

    const unlocated = [_]ProcEntry{
        .{ .name = "generated", .code_start = 0, .code_size = 16, .loc = base.SourceLoc.none },
    };
    var unlocated_sections = try build(gpa, "roc test", &files, &entries, &unlocated, 16);
    defer unlocated_sections.deinit(gpa);
    try std.testing.expectEqualStrings("roc", testCompileUnitName(unlocated_sections.debug_info));
}

test "issue 12943: a subprogram with a source name states its symbol as the linkage name" {
    const gpa = std.testing.allocator;
    const files = [_][]const u8{"main"};
    const entries = [_]LineEntry{};
    const procs = [_]ProcEntry{
        .{ .name = "App.answer", .linkage_name = "roc__p00", .code_start = 0, .code_size = 16, .loc = .{ .file = .some(0), .line = 7, .column = 1 } },
        .{ .name = "App.helper", .linkage_name = "roc__p01", .code_start = 16, .code_size = 16, .loc = base.SourceLoc.none },
    };
    var sections = try build(gpa, "roc test", &files, &entries, &procs, 32);
    defer sections.deinit(gpa);

    // The last DIE before the children terminator: abbrev code, name,
    // linkage name, low_pc, high_pc, and nothing after.
    const last_len = 1 + "App.helper".len + 1 + "roc__p01".len + 1 + 8 + 8;
    const last_start = sections.debug_info.len - 1 - last_len;
    try std.testing.expectEqual(subprogramAbbrev(false, true), sections.debug_info[last_start]);
    try std.testing.expectEqualStrings("App.helper\x00roc__p01\x00", sections.debug_info[last_start + 1 ..][0 .. "App.helper".len + 1 + "roc__p01".len + 1]);
    // The DIE before it also states its declaration file and line.
    const first_len = 1 + "App.answer".len + 1 + "roc__p00".len + 1 + 8 + 8 + 1 + 1;
    const first_start = last_start - first_len;
    try std.testing.expectEqual(subprogramAbbrev(true, true), sections.debug_info[first_start]);
    try std.testing.expectEqualStrings("App.answer\x00roc__p00\x00", sections.debug_info[first_start + 1 ..][0 .. "App.answer".len + 1 + "roc__p00".len + 1]);
    try std.testing.expectEqualSlices(u8, &.{ 1, 7 }, sections.debug_info[last_start - 2 .. last_start]);
}
