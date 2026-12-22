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
const PlacedFiles = @import("UnitImage.zig").PlacedFiles;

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

/// Where the source files of a program are (`base.SourceFileEntry.path`), by
/// the identity its units name each by.
pub const SourcePaths = std.AutoHashMapUnmanaged([32]u8, []const u8);

/// Serializes the three DWARF sections. `source_files` supplies the path of
/// each file (entries match `SourceLoc.file` indices), `line_entries` must be in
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
    const cu_name = if (source_files.len > 0) source_files[0] else "roc";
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

/// Where a line section's directory and file tables start: after the unit
/// header `buildLineSection` writes.
const file_tables_offset = 4 + 2 + 4 + 6 + 12;

/// Append the include_directories and file_names tables of `paths`: a file
/// entry per path, in order, and a directory entry per directory they name.
/// Directory 0 is the compilation directory, which holds the files with none.
fn appendFileTables(buf: *std.ArrayList(u8), gpa: Allocator, paths: []const []const u8) Allocator.Error!void {
    var directories: std.StringArrayHashMapUnmanaged(void) = .empty;
    defer directories.deinit(gpa);
    for (paths) |path| {
        const directory = std.fs.path.dirnamePosix(path) orelse continue;
        if ((try directories.getOrPut(gpa, directory)).found_existing) continue;
        try buf.appendSlice(gpa, directory);
        try buf.append(gpa, 0);
    }
    try buf.append(gpa, 0); // include_directories terminator
    for (paths) |path| {
        const directory: u64 = if (std.fs.path.dirnamePosix(path)) |name| directories.getIndex(name).? + 1 else 0;
        try buf.appendSlice(gpa, std.fs.path.basenamePosix(path));
        try buf.append(gpa, 0);
        try appendUleb(buf, gpa, directory);
        try appendUleb(buf, gpa, 0); // mtime
        try appendUleb(buf, gpa, 0); // length
    }
    try buf.append(gpa, 0); // file_names terminator
}

/// Place the files of `line` and `info`, one unit's sections as `build`
/// writes them. A cached unit names each file by its identity, because the
/// programs it goes in put the file in different places; a file `paths` has
/// a place for is named by that instead (design.md "Source Files In Debug
/// Information").
pub fn placeFiles(gpa: Allocator, line: []const u8, info: []const u8, paths: *const SourcePaths) Allocator.Error!PlacedFiles {
    var arena_state = std.heap.ArenaAllocator.init(gpa);
    defer arena_state.deinit();
    const arena = arena_state.allocator();

    var at: usize = file_tables_offset;
    var directories: std.ArrayList([]const u8) = .empty;
    while (takeString(line, &at)) |directory| try directories.append(arena, directory);
    var files: std.ArrayList([]const u8) = .empty;
    while (takeString(line, &at)) |name| {
        const directory = takeUleb(line, &at);
        _ = takeUleb(line, &at); // mtime
        _ = takeUleb(line, &at); // length
        try files.append(arena, if (directory == 0) name else placed: {
            const holder = directories.items[@intCast(directory - 1)];
            break :placed placeOf(holder, paths) orelse try std.fmt.allocPrint(arena, "{s}/{s}", .{ holder, name });
        });
    }

    var new_line: std.ArrayList(u8) = .empty;
    errdefer new_line.deinit(gpa);
    try new_line.appendSlice(gpa, line[0..file_tables_offset]);
    try appendFileTables(&new_line, gpa, files.items);
    const line_moved: PlacedFiles.Moved = .{ .start = at, .by = @as(i64, @intCast(new_line.items.len)) - @as(i64, @intCast(at)) };
    try new_line.appendSlice(gpa, line[at..]);
    growLength(new_line.items[0..4], line_moved.by); // unit_length
    growLength(new_line.items[6..10], line_moved.by); // header_length

    // The compile unit is named by the first file's path (`build`).
    var name_at: usize = info_producer_offset;
    _ = takeString(info, &name_at); // producer
    name_at += 2; // language
    const name_start = name_at;
    const name = takeString(info, &name_at).?;
    const new_name = if (std.fs.path.dirnamePosix(name)) |holder| placeOf(holder, paths) orelse name else name;
    var new_info: std.ArrayList(u8) = .empty;
    errdefer new_info.deinit(gpa);
    try new_info.appendSlice(gpa, info[0..name_start]);
    try new_info.appendSlice(gpa, new_name);
    const name_end = name_start + name.len;
    const info_moved: PlacedFiles.Moved = .{ .start = name_end, .by = @as(i64, @intCast(new_name.len)) - @as(i64, @intCast(name.len)) };
    try new_info.appendSlice(gpa, info[name_end..]);
    growLength(new_info.items[0..4], info_moved.by); // unit_length

    const owned_line = try new_line.toOwnedSlice(gpa);
    errdefer gpa.free(owned_line);
    return .{ .line = owned_line, .info = try new_info.toOwnedSlice(gpa), .line_moved = line_moved, .info_moved = info_moved };
}

/// The place `paths` has for the file whose identity names `directory`, if
/// `directory` is one `base.SourceFileEntry.debugPath` makes.
fn placeOf(directory: []const u8, paths: *const SourcePaths) ?[]const u8 {
    const prefix = base.source_root.unplaced ++ "/";
    if (!std.mem.startsWith(u8, directory, prefix)) return null;
    var identity: [32]u8 = undefined;
    _ = std.fmt.hexToBytes(&identity, directory[prefix.len..]) catch unreachable; // `debugPath` writes 64 hex digits after the prefix
    return paths.get(identity) orelse unreachable; // the link's paths cover every module of its units
}

/// The NUL-terminated string at `at.*`, which it moves past the terminator;
/// null for the empty string that ends a table.
fn takeString(bytes: []const u8, at: *usize) ?[]const u8 {
    const string = std.mem.sliceTo(bytes[at.*..], 0);
    at.* += string.len + 1;
    return if (string.len == 0) null else string;
}

fn takeUleb(bytes: []const u8, at: *usize) u64 {
    var value: u64 = 0;
    var shift: u6 = 0;
    while (true) : (shift += 7) {
        const byte = bytes[at.*];
        at.* += 1;
        value |= @as(u64, byte & 0x7f) << shift;
        if (byte & 0x80 == 0) return value;
    }
}

fn growLength(field: *[4]u8, by: i64) void {
    std.mem.writeInt(u32, field, @intCast(@as(i64, std.mem.readInt(u32, field, .little)) + by), .little);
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
    std.debug.assert(buf.items.len == file_tables_offset);
    try appendFileTables(&buf, gpa, source_files);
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

/// Where an info section's compile unit states its producer: after the unit
/// header and the entry's one-byte abbreviation code.
const info_producer_offset = 4 + 2 + 4 + 1 + 1;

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
    std.debug.assert(buf.items.len == info_producer_offset);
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

/// Each file of a line section `build` wrote, as directory index and name.
fn expectFiles(line: []const u8, directories: []const []const u8, files: []const struct { u64, []const u8 }) error{ TestExpectedEqual, TestUnexpectedResult }!void {
    var at: usize = file_tables_offset;
    for (directories) |directory| try std.testing.expectEqualStrings(directory, takeString(line, &at) orelse return error.TestUnexpectedResult);
    try std.testing.expect(takeString(line, &at) == null);
    for (files) |file| {
        try std.testing.expectEqualStrings(file[1], takeString(line, &at) orelse return error.TestUnexpectedResult);
        try std.testing.expectEqual(file[0], takeUleb(line, &at));
        _ = takeUleb(line, &at);
        _ = takeUleb(line, &at);
    }
    try std.testing.expect(takeString(line, &at) == null);
    // header_length ends where the line program starts.
    try std.testing.expectEqual(at, 10 + std.mem.readInt(u32, line[6..10], .little));
    try std.testing.expectEqual(line.len - 4, std.mem.readInt(u32, line[0..4], .little));
}

test "issue 13155: files that share a name are told apart by directory" {
    const gpa = std.testing.allocator;
    const files = [_][]const u8{ "main.roc", "platform/main.roc", "platform/Text.roc", "Text.roc" };
    var sections = try build(gpa, "roc test", &files, &.{}, &.{}, 0);
    defer sections.deinit(gpa);
    try expectFiles(sections.debug_line, &.{"platform"}, &.{ .{ 0, "main.roc" }, .{ 1, "main.roc" }, .{ 1, "Text.roc" }, .{ 0, "Text.roc" } });
}

test "a link places the files of a cached unit and moves what follows them" {
    const gpa = std.testing.allocator;
    var paths: SourcePaths = .empty;
    defer paths.deinit(gpa);
    try paths.put(gpa, @splat(0x11), "main.roc");
    try paths.put(gpa, @splat(0x22), "platform/Text.roc");
    const unplaced = "<roc-module>/4444444444444444444444444444444444444444444444444444444444444444/Text.roc";
    try paths.put(gpa, @splat(0x33), unplaced);
    const files = [_][]const u8{
        "<roc-module>/1111111111111111111111111111111111111111111111111111111111111111/main.roc",
        "<roc-module>/2222222222222222222222222222222222222222222222222222222222222222/Text.roc",
        "<roc-module>/3333333333333333333333333333333333333333333333333333333333333333/Text.roc",
    };
    const entries = [_]LineEntry{
        .{ .offset = 0, .loc = .{ .file = .some(1), .line = 3, .column = 1 }, .region = base.Region.zero() },
    };
    const procs = [_]ProcEntry{
        .{ .name = "roc_proc_0", .code_start = 0, .code_size = 32, .loc = .{ .file = .some(1), .line = 3, .column = 1 } },
    };
    var unit = try build(gpa, "roc test", &files, &entries, &procs, 32);
    defer unit.deinit(gpa);
    var placed = try placeFiles(gpa, unit.debug_line, unit.debug_info, &paths);
    defer placed.deinit(gpa);

    // The unit is what it would have been compiled in place, wherever its
    // relocated fields went.
    const in_place = [_][]const u8{ "main.roc", "platform/Text.roc", unplaced };
    var expected = try build(gpa, "roc test", &in_place, &entries, &procs, 32);
    defer expected.deinit(gpa);
    try std.testing.expectEqualSlices(u8, expected.debug_line, placed.line);
    try std.testing.expectEqualSlices(u8, expected.debug_info, placed.info);
    for (unit.line_relocs, expected.line_relocs) |cached, want| {
        try std.testing.expectEqual(@as(u64, want.section_offset), placed.line_moved.offset(cached.section_offset));
    }
    for (unit.info_relocs, expected.info_relocs) |cached, want| {
        try std.testing.expectEqual(@as(u64, want.section_offset), placed.info_moved.offset(cached.section_offset));
    }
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
