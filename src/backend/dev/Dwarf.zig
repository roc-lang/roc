//! DWARF debug section serialization for dev-backend object files.
//!
//! Builds `.debug_line`, `.debug_abbrev`, and `.debug_info` byte buffers
//! (DWARF version 4) from the line entries recorded during code generation
//! and the LIR store's source file table. Address fields are emitted as
//! zeroes plus a relocation against the text section, so the per-format
//! object writers can encode them natively.
//!
//! Every procedure has a line sequence and a subprogram entry of its own,
//! each naming the procedure's address once. They are the pieces
//! (`UnitImage.DebugPieces`) a link of unit images keeps or leaves out with
//! the procedure's code (design.md "Debug Information Of Linked Units").

const std = @import("std");
const base = @import("base");
const Allocator = std.mem.Allocator;

const LineEntry = @import("LirCodeGen.zig").LineEntry;
const UnitImage = @import("UnitImage.zig");

/// One field inside a debug section that must be relocated to another object
/// section plus an explicit addend.
pub const Reloc = @import("object/mod.zig").DebugReloc;
/// Width of a target address: `.eight` on 64-bit targets, `.four` on 32-bit.
pub const AddressWidth = @import("object/mod.zig").DebugRelocWidth;

const Piece = UnitImage.DebugPieces.Piece;

/// One subprogram entry for `.debug_info`.
pub const ProcEntry = struct {
    /// What a debugger shows for the subprogram: a procedure's source name
    /// when it has one, and otherwise its symbol. The entry never states the
    /// symbol of a procedure that has a source name (design.md "Procedure
    /// Source Names").
    name: []const u8,
    code_start: u64,
    code_size: u64,
    loc: base.SourceLoc,
};

/// The serialized DWARF sections plus the relocations they need, and where
/// each procedure's part of them is.
pub const Sections = struct {
    debug_line: []u8,
    debug_abbrev: []u8,
    debug_info: []u8,
    line_relocs: []Reloc,
    info_relocs: []Reloc,
    line_pieces: []Piece,
    info_pieces: []Piece,
    /// The offset in `debug_info` of the compile unit's `DW_AT_low_pc`.
    unit_range: u32,

    /// How a unit image divides the sections by procedure.
    pub fn pieces(self: *const Sections) UnitImage.DebugPieces {
        return .{ .line = self.line_pieces, .info = self.info_pieces, .unit_range = self.unit_range };
    }

    pub fn deinit(self: *Sections, gpa: Allocator) void {
        gpa.free(self.debug_line);
        gpa.free(self.debug_abbrev);
        gpa.free(self.debug_info);
        gpa.free(self.line_relocs);
        gpa.free(self.info_relocs);
        gpa.free(self.line_pieces);
        gpa.free(self.info_pieces);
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
const DW_FORM_addr = 0x01;
const DW_FORM_data2 = 0x05;
const DW_FORM_data8 = 0x07;
const DW_FORM_string = 0x08;
const DW_FORM_udata = 0x0f;
const DW_FORM_sec_offset = 0x17;
const DW_LANG_Roc = 0x0049;

/// Serializes the three DWARF sections. `source_files` supplies the file
/// table (entries match `SourceLoc.file` indices), `line_entries` must be in
/// ascending code-offset order, `procs` in ascending order of their code,
/// which holds every line entry, and `code_size` is the total text size.
/// `address_width` is the target's address size: it sizes every
/// `DW_FORM_addr` value, the `DW_LNE_set_address` operand, the unit header's
/// `address_size`, and the relocations against `.text`.
pub fn build(
    gpa: Allocator,
    producer: []const u8,
    address_width: AddressWidth,
    source_files: []const []const u8,
    line_entries: []const LineEntry,
    procs: []const ProcEntry,
    code_size: u64,
) Allocator.Error!Sections {
    var line_relocs: std.ArrayList(Reloc) = .empty;
    errdefer line_relocs.deinit(gpa);
    var info_relocs: std.ArrayList(Reloc) = .empty;
    errdefer info_relocs.deinit(gpa);
    var line_pieces: std.ArrayList(Piece) = .empty;
    errdefer line_pieces.deinit(gpa);
    var info_pieces: std.ArrayList(Piece) = .empty;
    errdefer info_pieces.deinit(gpa);
    var unit_range: u32 = undefined;

    const debug_line = try buildLineSection(gpa, address_width, source_files, line_entries, procs, &line_relocs, &line_pieces);
    errdefer gpa.free(debug_line);
    const debug_abbrev = try buildAbbrevSection(gpa);
    errdefer gpa.free(debug_abbrev);
    const cu_name = if (source_files.len > 0) source_files[0] else "roc";
    const debug_info = try buildInfoSection(gpa, address_width, producer, cu_name, procs, code_size, &info_relocs, &info_pieces, &unit_range);
    errdefer gpa.free(debug_info);
    const owned_line_relocs = try line_relocs.toOwnedSlice(gpa);
    errdefer gpa.free(owned_line_relocs);
    const owned_info_relocs = try info_relocs.toOwnedSlice(gpa);
    errdefer gpa.free(owned_info_relocs);
    const owned_line_pieces = try line_pieces.toOwnedSlice(gpa);
    errdefer gpa.free(owned_line_pieces);

    return .{
        .debug_line = debug_line,
        .debug_abbrev = debug_abbrev,
        .debug_info = debug_info,
        .line_relocs = owned_line_relocs,
        .info_relocs = owned_info_relocs,
        .line_pieces = owned_line_pieces,
        .info_pieces = try info_pieces.toOwnedSlice(gpa),
        .unit_range = unit_range,
    };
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

fn addressBytes(width: AddressWidth) u8 {
    return switch (width) {
        .four => 4,
        .eight => 8,
    };
}

/// Append a zero target address of `width` bytes; its relocation supplies
/// the value.
fn appendAddressPlaceholder(buf: *std.ArrayList(u8), gpa: Allocator, width: AddressWidth) Allocator.Error!void {
    switch (width) {
        .four => try appendInt(buf, gpa, u32, 0),
        .eight => try appendInt(buf, gpa, u64, 0),
    }
}

fn buildLineSection(
    gpa: Allocator,
    address_width: AddressWidth,
    source_files: []const []const u8,
    line_entries: []const LineEntry,
    procs: []const ProcEntry,
    relocs: *std.ArrayList(Reloc),
    pieces: *std.ArrayList(Piece),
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

    // Line program: one sequence per procedure with a source position.
    var entry_at: usize = 0;
    for (procs) |proc| {
        const first = entry_at;
        const code_end = proc.code_start + proc.code_size;
        while (entry_at < line_entries.len and line_entries[entry_at].offset < code_end) entry_at += 1;
        const entries = line_entries[first..entry_at];
        std.debug.assert(entries.len == 0 or entries[0].offset >= proc.code_start); // every line entry is in a procedure's code
        if (entries.len == 0 and !proc.loc.hasLocation()) continue;
        try appendSequence(&buf, gpa, address_width, proc, entries, relocs, pieces);
    }
    std.debug.assert(entry_at == line_entries.len); // every line entry is in a procedure's code

    const unit_len: u32 = @intCast(buf.items.len - 4);
    std.mem.writeInt(u32, buf.items[0..4], unit_len, .little);
    return buf.toOwnedSlice(gpa);
}

/// The registers a line sequence's rows change, as each sequence starts.
const LineState = struct {
    address: u64,
    file: u64 = 1,
    line: i64 = 1,
    column: u64 = 0,

    /// Append a row placing `loc` at code offset `offset`.
    fn row(self: *LineState, buf: *std.ArrayList(u8), gpa: Allocator, offset: u64, loc: base.SourceLoc) Allocator.Error!void {
        const file: u64 = @as(u64, loc.fileIndex()) + 1;
        if (file != self.file) {
            try buf.append(gpa, DW_LNS_set_file);
            try appendUleb(buf, gpa, file);
            self.file = file;
        }
        if (loc.column != self.column) {
            try buf.append(gpa, DW_LNS_set_column);
            try appendUleb(buf, gpa, loc.column);
            self.column = loc.column;
        }
        const line_delta = @as(i64, loc.line) - self.line;
        if (line_delta != 0) {
            try buf.append(gpa, DW_LNS_advance_line);
            try appendSleb(buf, gpa, line_delta);
            self.line = loc.line;
        }
        try self.advance(buf, gpa, offset);
        try buf.append(gpa, DW_LNS_copy);
    }

    fn advance(self: *LineState, buf: *std.ArrayList(u8), gpa: Allocator, offset: u64) Allocator.Error!void {
        if (offset == self.address) return;
        try buf.append(gpa, DW_LNS_advance_pc);
        try appendUleb(buf, gpa, offset - self.address);
        self.address = offset;
    }
};

/// Append the line sequence of `proc`, whose code holds `entries`. It covers
/// the procedure's whole code: what precedes the first statement is at the
/// procedure's own location.
fn appendSequence(
    buf: *std.ArrayList(u8),
    gpa: Allocator,
    address_width: AddressWidth,
    proc: ProcEntry,
    entries: []const LineEntry,
    relocs: *std.ArrayList(Reloc),
    pieces: *std.ArrayList(Piece),
) Allocator.Error!void {
    const start = buf.items.len;
    try buf.append(gpa, 0); // extended opcode
    try appendUleb(buf, gpa, 1 + addressBytes(address_width));
    try buf.append(gpa, DW_LNE_set_address);
    const address_field = buf.items.len;
    try relocs.append(gpa, .{
        .section_offset = @intCast(address_field),
        .target = .text,
        .width = address_width,
        .addend = proc.code_start,
    });
    try appendAddressPlaceholder(buf, gpa, address_width);

    var state: LineState = .{ .address = proc.code_start };
    if (entries.len == 0 or entries[0].offset != proc.code_start) {
        try state.row(buf, gpa, proc.code_start, if (proc.loc.hasLocation()) proc.loc else entries[0].loc);
    }
    for (entries) |entry| try state.row(buf, gpa, entry.offset, entry.loc);
    try state.advance(buf, gpa, proc.code_start + proc.code_size);
    try buf.append(gpa, 0); // extended opcode
    try appendUleb(buf, gpa, 1);
    try buf.append(gpa, DW_LNE_end_sequence);
    try pieces.append(gpa, .{
        .offset = @intCast(start),
        .size = @intCast(buf.items.len - start),
        .address_field = @intCast(address_field - start),
        .code_offset = @intCast(proc.code_start),
    });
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
    // (DWARF file index 0 names no file).
    const name_attr = [2]u8{ DW_AT_name, DW_FORM_string };
    const pc_attrs = [_][2]u8{
        .{ DW_AT_low_pc, DW_FORM_addr },
        .{ DW_AT_high_pc, DW_FORM_data8 },
    };
    const decl_attrs = [_][2]u8{
        .{ DW_AT_decl_file, DW_FORM_udata },
        .{ DW_AT_decl_line, DW_FORM_udata },
    };
    for ([_]bool{ true, false }) |has_loc| {
        try appendUleb(&buf, gpa, subprogramAbbrev(has_loc));
        try appendUleb(&buf, gpa, DW_TAG_subprogram);
        try buf.append(gpa, 0); // DW_CHILDREN_no
        try buf.appendSlice(gpa, &name_attr);
        for (pc_attrs) |attr| try buf.appendSlice(gpa, &attr);
        if (has_loc) for (decl_attrs) |attr| try buf.appendSlice(gpa, &attr);
        try appendUleb(&buf, gpa, 0);
        try appendUleb(&buf, gpa, 0);
    }

    try appendUleb(&buf, gpa, 0); // section terminator
    return buf.toOwnedSlice(gpa);
}

/// The abbreviation code of a subprogram entry with or without a source
/// location. Code 1 is the compile unit.
fn subprogramAbbrev(has_loc: bool) u8 {
    return 2 + @as(u8, @intFromBool(!has_loc));
}

fn buildInfoSection(
    gpa: Allocator,
    address_width: AddressWidth,
    producer: []const u8,
    cu_name: []const u8,
    procs: []const ProcEntry,
    code_size: u64,
    relocs: *std.ArrayList(Reloc),
    pieces: *std.ArrayList(Piece),
    unit_range: *u32,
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
    try buf.append(gpa, addressBytes(address_width)); // address_size

    // Compile unit DIE.
    try appendUleb(&buf, gpa, 1);
    try buf.appendSlice(gpa, producer);
    try buf.append(gpa, 0);
    try appendInt(&buf, gpa, u16, DW_LANG_Roc);
    try buf.appendSlice(gpa, cu_name);
    try buf.append(gpa, 0);
    unit_range.* = @intCast(buf.items.len);
    try relocs.append(gpa, .{
        .section_offset = @intCast(buf.items.len),
        .target = .text,
        .width = address_width,
        .addend = 0,
    });
    try appendAddressPlaceholder(&buf, gpa, address_width); // low_pc
    try appendInt(&buf, gpa, u64, code_size); // high_pc (length form)
    try relocs.append(gpa, .{
        .section_offset = @intCast(buf.items.len),
        .target = .debug_line,
        .width = .four,
        .addend = 0,
    });
    try appendInt(&buf, gpa, u32, 0); // stmt_list

    for (procs) |proc| {
        const start = buf.items.len;
        try appendUleb(&buf, gpa, subprogramAbbrev(proc.loc.hasLocation()));
        try buf.appendSlice(gpa, proc.name);
        try buf.append(gpa, 0);
        const address_field = buf.items.len;
        try relocs.append(gpa, .{
            .section_offset = @intCast(address_field),
            .target = .text,
            .width = address_width,
            .addend = proc.code_start,
        });
        try appendAddressPlaceholder(&buf, gpa, address_width); // low_pc
        try appendInt(&buf, gpa, u64, proc.code_size); // high_pc (length form)
        if (proc.loc.hasLocation()) {
            try appendUleb(&buf, gpa, @as(u64, proc.loc.fileIndex()) + 1);
            try appendUleb(&buf, gpa, proc.loc.line);
        }
        try pieces.append(gpa, .{
            .offset = @intCast(start),
            .size = @intCast(buf.items.len - start),
            .address_field = @intCast(address_field - start),
            .code_offset = @intCast(proc.code_start),
        });
    }

    try appendUleb(&buf, gpa, 0); // children terminator

    const unit_len: u32 = @intCast(buf.items.len - 4);
    std.mem.writeInt(u32, buf.items[0..4], unit_len, .little);
    return buf.toOwnedSlice(gpa);
}

test "DWARF sections expose every linker-owned reference" {
    for ([_]AddressWidth{ .eight, .four }) |width| try expectLinkerOwnedReferences(width);
}

fn expectLinkerOwnedReferences(width: AddressWidth) (Allocator.Error || error{ TestExpectedEqual, TestUnexpectedResult })!void {
    const gpa = std.testing.allocator;
    const files = [_][]const u8{"main"};
    const entries = [_]LineEntry{
        .{ .offset = 0, .loc = .{ .file = .some(0), .line = 3, .column = 1 }, .region = base.Region.zero() },
        .{ .offset = 16, .loc = .{ .file = .some(0), .line = 4, .column = 5 }, .region = base.Region.zero() },
    };
    const procs = [_]ProcEntry{
        .{ .name = "roc_proc_0", .code_start = 0, .code_size = 32, .loc = .{ .file = .some(0), .line = 3, .column = 1 } },
    };
    var sections = try build(gpa, "roc test", width, &files, &entries, &procs, 32);
    defer sections.deinit(gpa);

    try std.testing.expect(sections.debug_line.len > 0);
    try std.testing.expect(sections.debug_abbrev.len > 0);
    try std.testing.expect(sections.debug_info.len > 0);
    try std.testing.expectEqual(@as(usize, 1), sections.line_relocs.len);
    try std.testing.expectEqual(.text, sections.line_relocs[0].target);
    try std.testing.expectEqual(width, sections.line_relocs[0].width);
    // The DW_LNE_set_address length byte, before its opcode, counts the
    // opcode and an address of the target's width.
    try std.testing.expectEqual(1 + addressBytes(width), sections.debug_line[sections.line_relocs[0].section_offset - 2]);
    try std.testing.expectEqual(@as(usize, 4), sections.info_relocs.len);
    try std.testing.expectEqual(Reloc{
        .section_offset = 6,
        .target = .debug_abbrev,
        .width = .four,
        .addend = 0,
    }, sections.info_relocs[0]);
    try std.testing.expectEqual(.text, sections.info_relocs[1].target);
    try std.testing.expectEqual(width, sections.info_relocs[1].width);
    try std.testing.expectEqual(.debug_line, sections.info_relocs[2].target);
    // low_pc is an address of the target's width, then an 8-byte high_pc
    // comes before stmt_list.
    try std.testing.expectEqual(
        addressBytes(width) + 8,
        sections.info_relocs[2].section_offset - sections.info_relocs[1].section_offset,
    );
    try std.testing.expectEqual(.four, sections.info_relocs[2].width);
    try std.testing.expectEqual(.text, sections.info_relocs[3].target);
    try std.testing.expectEqual(width, sections.info_relocs[3].width);
    // The unit header declares the address size.
    try std.testing.expectEqual(addressBytes(width), sections.debug_info[10]);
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

test "each procedure has a line sequence and a subprogram of its own" {
    const gpa = std.testing.allocator;
    const files = [_][]const u8{ "main", "Other" };
    const entries = [_]LineEntry{
        .{ .offset = 4, .loc = .{ .file = .some(0), .line = 3, .column = 1 }, .region = base.Region.zero() },
        .{ .offset = 40, .loc = .{ .file = .some(1), .line = 9, .column = 2 }, .region = base.Region.zero() },
    };
    const procs = [_]ProcEntry{
        // A prologue, then a statement.
        .{ .name = "a", .code_start = 0, .code_size = 16, .loc = .{ .file = .some(0), .line = 2, .column = 5 } },
        // Code no source position describes.
        .{ .name = "helper", .code_start = 16, .code_size = 24, .loc = .none },
        // A statement at the procedure's start.
        .{ .name = "b", .code_start = 40, .code_size = 8, .loc = .{ .file = .some(1), .line = 8, .column = 1 } },
    };
    var sections = try build(gpa, "roc test", .eight, &files, &entries, &procs, 48);
    defer sections.deinit(gpa);

    // set_address, then rows, then end_sequence: every sequence states each
    // register it needs, as the registers start over with it.
    const a = [_]u8{ 0, 9, DW_LNE_set_address } ++ @as([8]u8, @splat(0)) ++ [_]u8{
        DW_LNS_set_column, 5,                   DW_LNS_advance_line, 1,  DW_LNS_copy,
        DW_LNS_set_column, 1,                   DW_LNS_advance_line, 1,  DW_LNS_advance_pc,
        4,                 DW_LNS_copy,         DW_LNS_advance_pc,   12, 0,
        1,                 DW_LNE_end_sequence,
    };
    const b = [_]u8{ 0, 9, DW_LNE_set_address } ++ @as([8]u8, @splat(0)) ++ [_]u8{
        DW_LNS_set_file,     2, DW_LNS_set_column, 2,
        DW_LNS_advance_line, 8, DW_LNS_copy,       DW_LNS_advance_pc,
        8,                   0, 1,                 DW_LNE_end_sequence,
    };
    try std.testing.expectEqual(@as(usize, 2), sections.line_pieces.len);
    for (sections.line_pieces, [_][]const u8{ &a, &b }, [_]u32{ 0, 40 }, sections.line_relocs) |piece, bytes, code_offset, reloc| {
        try std.testing.expectEqualSlices(u8, bytes, sections.debug_line[piece.offset..][0..piece.size]);
        try std.testing.expectEqual(code_offset, piece.code_offset);
        try std.testing.expectEqual(piece.offset + piece.address_field, reloc.section_offset);
        try std.testing.expectEqual(@as(u64, code_offset), reloc.addend);
    }
    // The pieces end the line section, and the null entry ending the unit's
    // children follows them in the info section.
    try std.testing.expectEqual(sections.debug_line.len, sections.line_pieces[1].offset + sections.line_pieces[1].size);
    try std.testing.expectEqual(@as(usize, 3), sections.info_pieces.len);
    for (sections.info_pieces, procs) |piece, proc| {
        try std.testing.expectEqual(proc.code_start, piece.code_offset);
        try std.testing.expectEqualStrings(proc.name, std.mem.sliceTo(sections.debug_info[piece.offset + 1 ..], 0));
        // The procedure's size follows its address, as the unit's does.
        try std.testing.expectEqual(proc.code_size, std.mem.readInt(u64, sections.debug_info[piece.offset + piece.address_field + 8 ..][0..8], .little));
    }
    try std.testing.expectEqual(sections.debug_info.len - 1, sections.info_pieces[2].offset + sections.info_pieces[2].size);
    try std.testing.expectEqual(@as(u64, 48), std.mem.readInt(u64, sections.debug_info[sections.unit_range + 8 ..][0..8], .little));
}

test "DWARF subprograms without a source location omit their declaration" {
    const gpa = std.testing.allocator;
    const files = [_][]const u8{"main"};
    const entries = [_]LineEntry{};
    const procs = [_]ProcEntry{
        .{ .name = "roc_generated", .code_start = 0, .code_size = 16, .loc = base.SourceLoc.none },
    };
    var sections = try build(gpa, "roc test", .eight, &files, &entries, &procs, 16);
    defer sections.deinit(gpa);

    // The last DIE before the children terminator: abbrev code, name,
    // low_pc, high_pc, and nothing after.
    const die_len = 1 + "roc_generated".len + 1 + 8 + 8;
    const die_start = sections.debug_info.len - 1 - die_len;
    try std.testing.expectEqual(@as(u8, 3), sections.debug_info[die_start]);
    try std.testing.expectEqual(@as(u8, 0), sections.debug_info[sections.debug_info.len - 1]);
}

test "issue 14423: a subprogram states its name and no linkage name" {
    const gpa = std.testing.allocator;
    const files = [_][]const u8{"main"};
    const entries = [_]LineEntry{};
    const procs = [_]ProcEntry{
        .{ .name = "App.answer", .code_start = 0, .code_size = 16, .loc = .{ .file = .some(0), .line = 7, .column = 1 } },
        .{ .name = "App.helper", .code_start = 16, .code_size = 16, .loc = base.SourceLoc.none },
    };
    var sections = try build(gpa, "roc test", .eight, &files, &entries, &procs, 32);
    defer sections.deinit(gpa);

    // The last DIE before the children terminator: abbrev code, name,
    // low_pc, high_pc, and nothing after.
    const last_len = 1 + "App.helper".len + 1 + 8 + 8;
    const last_start = sections.debug_info.len - 1 - last_len;
    try std.testing.expectEqual(subprogramAbbrev(false), sections.debug_info[last_start]);
    try std.testing.expectEqualStrings("App.helper\x00", sections.debug_info[last_start + 1 ..][0 .. "App.helper".len + 1]);
    // The DIE before it also states its declaration file and line.
    const first_len = 1 + "App.answer".len + 1 + 8 + 8 + 1 + 1;
    const first_start = last_start - first_len;
    try std.testing.expectEqual(subprogramAbbrev(true), sections.debug_info[first_start]);
    try std.testing.expectEqualStrings("App.answer\x00", sections.debug_info[first_start + 1 ..][0 .. "App.answer".len + 1]);
    try std.testing.expectEqualSlices(u8, &.{ 1, 7 }, sections.debug_info[last_start - 2 .. last_start]);
}
