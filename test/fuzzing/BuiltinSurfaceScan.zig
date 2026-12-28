//! Scans Builtin.roc for the public associated functions of its types, and
//! the small lexical helpers that scan shares with `BuiltinSurface`'s
//! signature parser.
//!
//! The scan runs natively at build time, in `builtin_surface_gen.zig`, rather
//! than at comptime: Builtin.roc is over a megabyte, and Zig's comptime
//! evaluator takes minutes to scan it, once per fuzz target that compiles it.

const std = @import("std");

/// One associated function declared in Builtin.roc.
pub const Function = struct {
    owner: []const u8,
    name: []const u8,
    /// The declaration's line, trimmed: `name : Args -> Result`.
    signature: []const u8,
    line: u32,
    has_where: bool,
};

const Owner = struct {
    name: []const u8,
    indent: usize,
};

/// Every associated function in `source`, in declaration order. The slices in
/// the result point into `source`.
pub fn scan(gpa: std.mem.Allocator, source: []const u8) std.mem.Allocator.Error![]Function {
    var result: std.ArrayList(Function) = .empty;
    errdefer result.deinit(gpa);
    var owners: std.ArrayList(Owner) = .empty;
    defer owners.deinit(gpa);
    var pending_owner: ?Owner = null;
    var last_fn_index: ?usize = null;

    var lines = std.mem.splitScalar(u8, source, '\n');
    var line_number: u32 = 1;
    while (lines.next()) |line| : (line_number += 1) {
        const trimmed = trimLine(line);
        if (trimmed.len == 0 or std.mem.startsWith(u8, trimmed, "##")) continue;

        if (last_fn_index) |fn_idx| {
            if (std.mem.startsWith(u8, trimmed, "where ") or std.mem.startsWith(u8, trimmed, "where[") or std.mem.eql(u8, trimmed, "where")) {
                result.items[fn_idx].has_where = true;
            }
            last_fn_index = null;
        }

        const indent = leadingIndent(line);

        while (owners.items.len > 0 and std.mem.eql(u8, trimmed, "}") and indent <= owners.items[owners.items.len - 1].indent) {
            _ = owners.pop();
        }
        if (pending_owner) |owner| {
            if (std.mem.startsWith(u8, trimmed, "].{") or std.mem.startsWith(u8, trimmed, "}.{")) {
                try owners.append(gpa, owner);
                pending_owner = null;
                continue;
            }
            if (std.mem.eql(u8, trimmed, "}") and indent <= owner.indent) {
                pending_owner = null;
                continue;
            }
            if (indent <= owner.indent and associatedOwnerStart(trimmed) != null) {
                pending_owner = null;
            } else {
                continue;
            }
        }

        if (std.mem.eql(u8, trimmed, "}")) continue;

        if (associatedOwnerStart(trimmed)) |name| {
            const owner: Owner = .{ .name = name, .indent = indent };
            if (std.mem.find(u8, trimmed, ".{") != null) {
                try owners.append(gpa, owner);
            } else {
                pending_owner = owner;
            }
            continue;
        }

        if (owners.items.len == 0) continue;
        if (functionName(trimmed)) |name| {
            const inline_where = std.mem.find(u8, trimmed, " where ") != null or std.mem.find(u8, trimmed, " where[") != null;
            try result.append(gpa, .{
                .owner = owners.items[owners.items.len - 1].name,
                .name = name,
                .signature = trimmed,
                .line = line_number,
                .has_where = inline_where,
            });
            last_fn_index = result.items.len - 1;
        }
    }

    return result.toOwnedSlice(gpa);
}

fn associatedOwnerStart(line: []const u8) ?[]const u8 {
    if (line.len == 0 or !isUpper(line[0])) return null;
    const name_end = identifierEnd(line, 0);
    const after_name = trimLeft(skipTypeParams(line[name_end..]));
    if (!(std.mem.startsWith(u8, after_name, "::") or std.mem.startsWith(u8, after_name, ":="))) return null;
    return line[0..name_end];
}

fn functionName(line: []const u8) ?[]const u8 {
    if (line.len == 0 or !isLower(line[0])) return null;
    if (std.mem.find(u8, line, "->") == null and std.mem.find(u8, line, "=>") == null) return null;

    const name_end = functionIdentifierEnd(line, 0);
    const after_name = trimLeft(line[name_end..]);
    if (!std.mem.startsWith(u8, after_name, ":")) return null;
    return line[0..name_end];
}

fn leadingIndent(line: []const u8) usize {
    var indent: usize = 0;
    while (indent < line.len and (line[indent] == ' ' or line[indent] == '\t')) : (indent += 1) {}
    return indent;
}

fn trimLeft(line: []const u8) []const u8 {
    var index: usize = 0;
    while (index < line.len and (line[index] == ' ' or line[index] == '\t')) : (index += 1) {}
    return line[index..];
}

fn skipTypeParams(line: []const u8) []const u8 {
    var rest = trimLeft(line);
    if (rest.len == 0 or rest[0] != '(') return rest;

    var depth: usize = 0;
    for (rest, 0..) |byte, index| {
        if (byte == '(') {
            depth += 1;
        } else if (byte == ')') {
            depth -= 1;
            if (depth == 0) {
                rest = rest[index + 1 ..];
                return rest;
            }
        }
    }
    return rest;
}

pub fn trimLine(line: []const u8) []const u8 {
    var start: usize = 0;
    while (start < line.len and isTrimByte(line[start])) : (start += 1) {}

    var end = line.len;
    while (end > start and isTrimByte(line[end - 1])) : (end -= 1) {}

    return line[start..end];
}

pub fn isTrimByte(byte: u8) bool {
    return byte == ' ' or byte == '\t' or byte == '\r';
}

fn identifierEnd(line: []const u8, start: usize) usize {
    var index = start;
    while (index < line.len and isIdentifierChar(line[index])) : (index += 1) {}
    return index;
}

fn functionIdentifierEnd(line: []const u8, start: usize) usize {
    var index = start;
    while (index < line.len and (isIdentifierChar(line[index]) or line[index] == '!')) : (index += 1) {}
    return index;
}

pub fn isIdentifierChar(byte: u8) bool {
    return isLower(byte) or isUpper(byte) or std.ascii.isDigit(byte) or byte == '_';
}

pub fn isLower(byte: u8) bool {
    return byte >= 'a' and byte <= 'z';
}

pub fn isUpper(byte: u8) bool {
    return byte >= 'A' and byte <= 'Z';
}
