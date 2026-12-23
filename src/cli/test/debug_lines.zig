//! Reads what an executable's DWARF line tables say about source files, for
//! tests of the debug information Roc emits: versions 4 and 5, in ELF and PE.

const std = @import("std");

const Allocator = std.mem.Allocator;

/// Why a table did not read.
pub const Error = Allocator.Error || error{Malformed};

/// One entry of a line table's file table.
pub const File = struct {
    /// The entry's directory and name, joined as a debugger joins them; no
    /// directory for a file in the compilation directory.
    path: []const u8,
    md5: ?[16]u8,
    /// The lines the table's rows give this file.
    lines: std.AutoArrayHashMapUnmanaged(u64, void),
};

/// One line table: the lines and files of one compile unit.
pub const Table = struct {
    version: u16,
    files: []File,
};

/// The contents of the section called `name`, null when there is none.
pub fn section(exe: []const u8, name: []const u8) Error!?[]const u8 {
    if (std.mem.startsWith(u8, exe, "\x7fELF")) {
        const headers: usize = @intCast(try int(u64, exe, 40));
        const size: usize = try int(u16, exe, 58);
        const names = headers + size * try int(u16, exe, 62);
        const names_at: usize = @intCast(try int(u64, exe, names + 24));
        for (0..try int(u16, exe, 60)) |index| {
            const header = headers + size * index;
            const at = names_at + try int(u32, exe, header);
            if (at >= exe.len or !std.mem.eql(u8, std.mem.sliceTo(exe[at..], 0), name)) continue;
            return try bytes(exe, try int(u64, exe, header + 24), try int(u64, exe, header + 32));
        }
        return null;
    }
    const coff: usize = @as(usize, try int(u32, exe, 0x3c)) + 4;
    const headers = coff + 20 + try int(u16, exe, coff + 16);
    const strings = try int(u32, exe, coff + 8) + 18 * @as(usize, try int(u32, exe, coff + 12));
    for (0..try int(u16, exe, coff + 2)) |index| {
        const header = headers + 40 * index;
        var found = std.mem.sliceTo(try bytes(exe, header, 8), 0);
        if (found.len > 1 and found[0] == '/') {
            const at = strings + (std.fmt.parseInt(u32, found[1..], 10) catch return error.Malformed);
            if (at >= exe.len) return error.Malformed;
            found = std.mem.sliceTo(exe[at..], 0);
        }
        if (!std.mem.eql(u8, found, name)) continue;
        return try bytes(exe, try int(u32, exe, header + 20), @min(try int(u32, exe, header + 8), try int(u32, exe, header + 16)));
    }
    return null;
}

/// Every line table of `exe` with a file whose name ends in `.roc`.
pub fn rocTables(arena: Allocator, exe: []const u8) Error![]Table {
    const line = try section(exe, ".debug_line") orelse return &.{};
    var tables: std.ArrayList(Table) = .empty;
    var start: usize = 0;
    // A PE section is padded with zeroes after its last table.
    while (start + 4 <= line.len and try int(u32, line, start) != 0) {
        const end = start + 4 + try int(u32, line, start);
        if (end > line.len) return error.Malformed;
        const table = try readTable(arena, exe, line[0..end], start + 4);
        for (table.files) |file| if (std.mem.endsWith(u8, file.path, ".roc")) {
            try tables.append(arena, table);
            break;
        };
        start = end;
    }
    return tables.items;
}

fn readTable(arena: Allocator, exe: []const u8, line: []const u8, start: usize) Error!Table {
    const version = try int(u16, line, start);
    if (version != 4 and version != 5) return error.Malformed;
    var in: Reader = .{ .bytes = line, .at = start + 2 };
    if (version == 5) in.at += 2; // address and segment selector sizes
    const program = in.at + 4 + try int(u32, line, in.at);
    in.at += 4 + 1 + 1 + 1; // header_length, minimum length, operations, is_stmt
    const line_base: i8 = @bitCast(try in.byte());
    const line_range = try in.byte();
    const opcode_base = try in.byte();
    if (line_range == 0 or opcode_base == 0) return error.Malformed;
    const operand_counts = try bytes(line, in.at, opcode_base - 1);
    in.at += opcode_base - 1;

    var files: std.ArrayList(File) = .empty;
    if (version == 5) {
        const directories = try readEntries(arena, exe, &in);
        for (try readEntries(arena, exe, &in)) |entry| {
            if (entry.directory >= directories.len) return error.Malformed;
            // Directory 0 is the compilation directory.
            const path = if (entry.directory == 0) entry.path else try std.fmt.allocPrint(arena, "{s}/{s}", .{ directories[entry.directory].path, entry.path });
            try files.append(arena, .{ .path = path, .md5 = entry.md5, .lines = .empty });
        }
    } else {
        var directories: std.ArrayList([]const u8) = .empty;
        while (try in.string()) |directory| try directories.append(arena, directory);
        while (try in.string()) |name| {
            const directory: usize = @intCast(try in.uleb());
            _ = try in.uleb();
            _ = try in.uleb();
            if (directory > directories.items.len) return error.Malformed;
            const path = if (directory == 0) name else try std.fmt.allocPrint(arena, "{s}/{s}", .{ directories.items[directory - 1], name });
            try files.append(arena, .{ .path = path, .md5 = null, .lines = .empty });
        }
    }

    in.at = program;
    const first_file: u64 = if (version == 5) 0 else 1;
    var file: u64 = 1;
    var row_line: i64 = 1;
    while (in.at < line.len) {
        const opcode = try in.byte();
        var emit = false;
        if (opcode >= opcode_base) {
            row_line += line_base + @as(i64, (opcode - opcode_base) % line_range);
            emit = true;
        } else switch (opcode) {
            0 => {
                const len: usize = @intCast(try in.uleb());
                const body = try bytes(line, in.at, len);
                in.at += len;
                if (len != 0 and body[0] == 1) { // end_sequence
                    file = 1;
                    row_line = 1;
                }
            },
            1 => emit = true, // copy
            3 => row_line += try in.sleb(), // advance_line
            4 => file = try in.uleb(), // set_file
            9 => in.at += 2, // fixed_advance_pc
            else => for (0..operand_counts[opcode - 1]) |_| {
                _ = try in.uleb();
            },
        }
        if (!emit) continue;
        if (file < first_file or file - first_file >= files.items.len) return error.Malformed;
        if (row_line > 0) try files.items[@intCast(file - first_file)].lines.put(arena, @intCast(row_line), {});
    }
    return .{ .version = version, .files = files.items };
}

const Entry = struct { path: []const u8 = "", directory: usize = 0, md5: ?[16]u8 = null };

/// A version 5 directory or file table: a description of an entry's fields,
/// then the entries.
fn readEntries(arena: Allocator, exe: []const u8, in: *Reader) Error![]Entry {
    const formats = try arena.alloc([2]u64, try in.byte());
    for (formats) |*format| format.* = .{ try in.uleb(), try in.uleb() };
    var entries: std.ArrayList(Entry) = .empty;
    for (0..@intCast(try in.uleb())) |_| {
        var entry: Entry = .{};
        for (formats) |format| {
            const Value = union(enum) { text: []const u8, number: u64, data: [16]u8 };
            const value: Value = switch (format[1]) {
                0x08 => .{ .text = (try in.string()) orelse "" },
                0x1f, 0x0e => text: {
                    const strings = try section(exe, if (format[1] == 0x1f) ".debug_line_str" else ".debug_str") orelse return error.Malformed;
                    const at = try int(u32, in.bytes, in.at);
                    in.at += 4;
                    if (at >= strings.len) return error.Malformed;
                    break :text .{ .text = std.mem.sliceTo(strings[at..], 0) };
                },
                0x0b => .{ .number = try in.byte() },
                0x0f => .{ .number = try in.uleb() },
                0x1e => data: {
                    const data = (try bytes(in.bytes, in.at, 16))[0..16].*;
                    in.at += 16;
                    break :data .{ .data = data };
                },
                else => return error.Malformed,
            };
            switch (format[0]) {
                1 => entry.path = if (value == .text) value.text else return error.Malformed,
                2 => entry.directory = if (value == .number) @intCast(value.number) else return error.Malformed,
                5 => entry.md5 = if (value == .data) value.data else return error.Malformed,
                else => {},
            }
        }
        try entries.append(arena, entry);
    }
    return entries.items;
}

const Reader = struct {
    bytes: []const u8,
    at: usize,

    fn byte(self: *Reader) Error!u8 {
        if (self.at >= self.bytes.len) return error.Malformed;
        defer self.at += 1;
        return self.bytes[self.at];
    }

    /// Null for an empty string, which ends a version 4 table.
    fn string(self: *Reader) Error!?[]const u8 {
        if (self.at >= self.bytes.len) return error.Malformed;
        const text = std.mem.sliceTo(self.bytes[self.at..], 0);
        self.at += text.len + 1;
        return if (text.len == 0) null else text;
    }

    fn uleb(self: *Reader) Error!u64 {
        var value: u64 = 0;
        var shift: u32 = 0;
        while (true) : (shift += 7) {
            if (shift > 63) return error.Malformed;
            const next = try self.byte();
            value |= @as(u64, next & 0x7f) << @intCast(shift);
            if (next & 0x80 == 0) return value;
        }
    }

    fn sleb(self: *Reader) Error!i64 {
        var value: i64 = 0;
        var shift: u32 = 0;
        while (true) {
            if (shift > 63) return error.Malformed;
            const next = try self.byte();
            value |= @as(i64, next & 0x7f) << @intCast(shift);
            shift += 7;
            if (next & 0x80 != 0) continue;
            if (next & 0x40 != 0 and shift < 64) value |= @as(i64, -1) << @intCast(shift);
            return value;
        }
    }
};

fn bytes(all: []const u8, at: u64, len: u64) Error![]const u8 {
    if (at > all.len or len > all.len - at) return error.Malformed;
    return all[@intCast(at)..][0..@intCast(len)];
}

fn int(comptime T: type, all: []const u8, at: usize) Error!T {
    return std.mem.readInt(T, (try bytes(all, at, @sizeOf(T)))[0..@sizeOf(T)], .little);
}
