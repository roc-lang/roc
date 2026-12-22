//! A S-expression tree representation

const std = @import("std");
const Allocator = std.mem.Allocator;
const RegionInfo = @import("RegionInfo.zig");

const SExprTree = @This();

/// Newtype to represent a node begin marker, prevents confusion with raw indices
pub const NodeBegin = struct {
    stack_idx: u32,
};

/// Colors for syntax highlighting S-expressions
pub const Color = enum {
    default,
    node_name,
    string,
    number,
    punctuation,
};

/// Controls whether line/column information is included in output
pub const LineColMode = enum {
    skip_linecol,
    include_linecol,
};

/// Helper function to escape HTML characters
fn escapeHtmlChar(writer: anytype, char: u8) error{WriteFailed}!void {
    switch (char) {
        '<' => try writer.writeAll("&lt;"),
        '>' => try writer.writeAll("&gt;"),
        '&' => try writer.writeAll("&amp;"),
        '"' => try writer.writeAll("&quot;"),
        '\'' => try writer.writeAll("&#x27;"),
        else => try writer.writeByte(char),
    }
}

/// Plain text writer implementation
fn PlainTextSExprWriter(comptime WriterType: type) type {
    return struct {
        writer: WriterType,

        pub fn print(self: *@This(), comptime fmt: []const u8, args: anytype) error{WriteFailed}!void {
            try self.writer.print(fmt, args);
        }

        pub fn setColor(_: *@This(), _: Color) Allocator.Error!void {
            // No-op for plain text
        }

        pub fn beginSourceRange(_: *@This(), _: u32, _: u32) Allocator.Error!void {
            // No-op for plain text
        }

        pub fn endSourceRange(_: *@This()) Allocator.Error!void {
            // No-op for plain text
        }

        pub fn writeIndent(self: *@This(), tabs: usize) error{WriteFailed}!void {
            for (0..tabs) |_| {
                try self.writer.writeAll("\t");
            }
        }
    };
}

/// HTML writer implementation with syntax highlighting
const HtmlSExprWriter = struct {
    writer: *std.Io.Writer,
    current_color: Color = .default,
    color_active: bool = false,
    scratch_buffer: std.array_list.Managed(u8),

    pub fn init(writer: *std.Io.Writer, allocator: std.mem.Allocator) HtmlSExprWriter {
        return HtmlSExprWriter{
            .writer = writer,
            .current_color = .default,
            .color_active = false,
            .scratch_buffer = std.array_list.Managed(u8).init(allocator),
        };
    }

    pub fn print(self: *@This(), comptime fmt: []const u8, args: anytype) (Allocator.Error || error{WriteFailed})!void {
        self.scratch_buffer.clearRetainingCapacity();
        try self.scratch_buffer.print(fmt, args);

        for (self.scratch_buffer.items) |char| {
            try escapeHtmlChar(self.writer, char);
        }
    }

    pub fn setColor(self: *@This(), color: Color) error{WriteFailed}!void {
        if (self.color_active and self.current_color != color) {
            try self.writer.writeAll("</span>");
            self.color_active = false;
        }

        if (color != .default and (!self.color_active or self.current_color != color)) {
            const css_class = switch (color) {
                .default => "token-default",
                .node_name => "token-keyword", // Node names are like keywords in S-expressions
                .string => "token-string",
                .number => "token-number",
                .punctuation => "token-punctuation",
            };
            try self.writer.print("<span class=\"{s}\">", .{css_class});
            self.color_active = true;
        }

        self.current_color = color;
    }

    pub fn beginSourceRange(self: *@This(), start_byte: u32, end_byte: u32) error{WriteFailed}!void {
        try self.writer.print("<span class=\"source-range\" data-start-byte=\"{d}\" data-end-byte=\"{d}\" >", .{ start_byte, end_byte });
    }

    pub fn endSourceRange(self: *@This()) error{WriteFailed}!void {
        try self.writer.writeAll("</span>");
    }

    pub fn writeIndent(self: *@This(), tabs: usize) error{WriteFailed}!void {
        for (0..tabs) |_| {
            try self.writer.writeAll("  ");
        }
    }

    pub fn deinit(self: *@This()) error{WriteFailed}!void {
        if (self.color_active) {
            try self.writer.writeAll("</span>");
            self.color_active = false;
        }
        self.scratch_buffer.deinit();
    }
};

const Node = union(enum) {
    StaticAtom: []const u8,
    DynamicAtom: struct { begin: u32, end: u32 },
    List: struct { begin: u32, attrs_marker: u32, end: u32 },
    String: struct { begin: u32, end: u32 },
    Boolean: bool,
    UnsignedInt: u64,
    NodeIdx: u32,
    BytesRange: struct { begin: u32, end: u32, region: RegionInfo },
};

children: std.array_list.Managed(Node),
data: std.array_list.Managed(u8),
stack: std.array_list.Managed(Node),
allocator: std.mem.Allocator,

pub fn init(allocator: std.mem.Allocator) SExprTree {
    return SExprTree{
        .children = std.array_list.Managed(Node).init(allocator),
        .data = std.array_list.Managed(u8).init(allocator),
        .stack = std.array_list.Managed(Node).init(allocator),
        .allocator = allocator,
    };
}

pub fn deinit(self: *SExprTree) void {
    self.children.deinit();
    self.data.deinit();
    self.stack.deinit();
}

/// Push a static atom (e.g. node name) onto the stack
pub fn pushStaticAtom(self: *SExprTree, value: []const u8) std.mem.Allocator.Error!void {
    try self.stack.append(Node{ .StaticAtom = value });
}

/// Push a string (copied into data buffer) onto the stack
pub fn pushString(self: *SExprTree, value: []const u8) std.mem.Allocator.Error!void {
    const begin: u32 = @intCast(self.data.items.len);
    try self.data.appendSlice(value);
    const end: u32 = @intCast(self.data.items.len);
    try self.stack.append(Node{ .String = .{ .begin = begin, .end = end } });
}

/// Push a string key-value pair onto the stack
pub fn pushStringPair(self: *SExprTree, key: []const u8, value: []const u8) std.mem.Allocator.Error!void {
    return self.pushPair(key, pushString, .{value});
}

/// Push a formatted string (copied into data buffer) onto the stack.
pub fn pushStringFmt(self: *SExprTree, comptime fmt: []const u8, args: anytype) std.mem.Allocator.Error!void {
    const begin: u32 = @intCast(self.data.items.len);
    try self.data.print(fmt, args);
    const end: u32 = @intCast(self.data.items.len);
    try self.stack.append(Node{ .String = .{ .begin = begin, .end = end } });
}

/// Push a formatted string key-value pair onto the stack.
pub fn pushStringPairFmt(self: *SExprTree, key: []const u8, comptime fmt: []const u8, args: anytype) std.mem.Allocator.Error!void {
    return self.pushPair(key, pushStringFmt, .{ fmt, args });
}

/// Reserve bytes in the data buffer for a caller-owned formatter that needs a
/// temporary output buffer. The caller must finish with pushReservedString or
/// discardReservedStringBuffer.
pub fn reserveStringBuffer(self: *SExprTree, byte_count: usize) std.mem.Allocator.Error!u32 {
    const begin: u32 = @intCast(self.data.items.len);
    try self.data.resize(@as(usize, begin) + byte_count);
    return begin;
}

/// Return the currently reserved data-buffer bytes starting at `begin`.
pub fn reservedStringBuffer(self: *SExprTree, begin: u32) []u8 {
    return self.data.items[@intCast(begin)..];
}

/// Release bytes reserved with `reserveStringBuffer` without pushing a node.
pub fn discardReservedStringBuffer(self: *SExprTree, begin: u32) void {
    self.data.shrinkRetainingCapacity(@intCast(begin));
}

/// Push a string produced inside a reserved data-buffer range.
pub fn pushReservedString(self: *SExprTree, begin: u32, value: []const u8) std.mem.Allocator.Error!void {
    const start: usize = @intCast(begin);
    std.debug.assert(start + value.len <= self.data.items.len);
    std.mem.copyForwards(u8, self.data.items[start..][0..value.len], value);
    self.data.shrinkRetainingCapacity(start + value.len);
    try self.stack.append(Node{ .String = .{ .begin = begin, .end = @intCast(start + value.len) } });
}

/// Push a key-value pair for a string produced inside a reserved data-buffer range.
pub fn pushReservedStringPair(self: *SExprTree, key: []const u8, begin: u32, value: []const u8) std.mem.Allocator.Error!void {
    return self.pushPair(key, pushReservedString, .{ begin, value });
}

/// Push a `(key value)` node whose value is pushed by `push` called with `args`.
fn pushPair(self: *SExprTree, key: []const u8, comptime push: anytype, args: anytype) std.mem.Allocator.Error!void {
    const begin = try self.beginNamedNode(key);
    try @call(.auto, push, .{self} ++ args);
    try self.endNodeWithoutChildren(begin);
}

/// Push a boolean node onto the stack
pub fn pushBool(self: *SExprTree, value: bool) std.mem.Allocator.Error!void {
    try self.stack.append(Node{ .Boolean = value });
}

/// Push a boolean key-value pair onto the stack
pub fn pushBoolPair(self: *SExprTree, key: []const u8, value: bool) std.mem.Allocator.Error!void {
    return self.pushPair(key, pushBool, .{value});
}

/// Push an unsigned integer node onto the stack
pub fn pushU64(self: *SExprTree, value: u64) std.mem.Allocator.Error!void {
    try self.stack.append(Node{ .UnsignedInt = value });
}

/// Push an unsigned integer key-value pair onto the stack
pub fn pushU64Pair(self: *SExprTree, key: []const u8, value: u64) std.mem.Allocator.Error!void {
    return self.pushPair(key, pushU64, .{value});
}

/// Push a BytesRange node onto the stack
pub fn pushBytesRange(self: *SExprTree, begin: u32, end: u32, region: RegionInfo) std.mem.Allocator.Error!void {
    try self.stack.append(Node{ .BytesRange = .{ .begin = begin, .end = end, .region = region } });
}

/// Begin a new node, returning a marker for the current stack position
pub fn beginNode(self: *SExprTree) NodeBegin {
    return NodeBegin{ .stack_idx = @intCast(self.stack.items.len) };
}

/// Begin a new node whose first item is the static atom `name`.
pub fn beginNamedNode(self: *SExprTree, name: []const u8) std.mem.Allocator.Error!NodeBegin {
    const begin = self.beginNode();
    try self.pushStaticAtom(name);
    return begin;
}

/// End a node whose items since the begin marker are all attributes.
pub fn endNodeWithoutChildren(self: *SExprTree, begin: NodeBegin) std.mem.Allocator.Error!void {
    try self.endNode(begin, self.beginNode());
}

/// End a node by popping all items since the begin marker and creating a List node
pub fn endNode(self: *SExprTree, begin: NodeBegin, attrsMarker: NodeBegin) std.mem.Allocator.Error!void {
    const total = self.stack.items.len;
    const start_idx = begin.stack_idx;
    std.debug.assert(start_idx <= total);

    const attrs_end_idx: u32 = @intCast(attrsMarker.stack_idx);
    std.debug.assert(attrs_end_idx <= total);
    std.debug.assert(start_idx <= attrs_end_idx);

    const children_begin: u32 = @intCast(self.children.items.len);
    for (self.stack.items[start_idx..total]) |node| {
        try self.children.append(node);
    }
    const children_end: u32 = @intCast(self.children.items.len);
    const attrs_end = children_begin + (attrs_end_idx - start_idx);

    // Remove items from stack
    self.stack.shrinkRetainingCapacity(start_idx);
    try self.stack.append(Node{ .List = .{ .begin = children_begin, .attrs_marker = attrs_end, .end = children_end } });
}

/// Keep one cursor per open list. The tree can be as deep as the source,
/// and neither rendering nor constructing it may consume the native stack.
fn toStringImpl(self: *const SExprTree, root: Node, writer_impl: anytype, linecol_mode: LineColMode) (Allocator.Error || error{WriteFailed})!void {
    const Cursor = struct { next: u32, attrs_end: u32, end: u32, first: bool = true };
    var lists: std.ArrayList(Cursor) = .empty;
    defer lists.deinit(self.allocator);
    var node = root;
    render: while (true) {
        if (node == .List) {
            const range = node.List;
            try writer_impl.setColor(.punctuation);
            try writer_impl.print("(", .{});
            try writer_impl.setColor(.default);
            try lists.append(self.allocator, .{ .next = range.begin, .attrs_end = range.attrs_marker, .end = range.end });
        } else {
            try self.writeAtom(node, writer_impl);
        }
        while (lists.items.len != 0) {
            const list = &lists.items[lists.items.len - 1];
            while (list.next < list.end) {
                const index = list.next;
                list.next += 1;
                node = self.children.items[index];
                if (node == .BytesRange and linecol_mode == .skip_linecol) continue;
                if (!list.first) {
                    if (index < list.attrs_end) {
                        try writer_impl.print(" ", .{});
                    } else {
                        try writer_impl.print("\n", .{});
                        try writer_impl.writeIndent(lists.items.len);
                    }
                }
                list.first = false;
                continue :render;
            }
            _ = lists.pop();
            try writer_impl.setColor(.punctuation);
            try writer_impl.print(")", .{});
            try writer_impl.setColor(.default);
        }
        return;
    }
}

fn writeAtom(self: *const SExprTree, node: Node, writer_impl: anytype) (Allocator.Error || error{WriteFailed})!void {
    switch (node) {
        .StaticAtom => |s| {
            try writer_impl.setColor(.node_name);
            try writer_impl.print("{f}", .{@import("bidi.zig").Display{ .bytes = s }});
            try writer_impl.setColor(.default);
        },
        .DynamicAtom => |range| {
            const s = self.data.items[range.begin..range.end];
            try writer_impl.setColor(.node_name);
            try writer_impl.print("{f}", .{@import("bidi.zig").Display{ .bytes = s }});
            try writer_impl.setColor(.default);
        },
        .String => |range| {
            const s = self.data.items[range.begin..range.end];
            try writer_impl.setColor(.punctuation);
            try writer_impl.print("\"", .{});
            try writer_impl.setColor(.string);
            try writer_impl.print("{f}", .{@import("bidi.zig").Display{ .bytes = s }});
            try writer_impl.setColor(.punctuation);
            try writer_impl.print("\"", .{});
            try writer_impl.setColor(.default);
        },
        .Boolean => |b| {
            try writer_impl.setColor(.number);
            try writer_impl.print("{}", .{b});
            try writer_impl.setColor(.default);
        },
        .UnsignedInt => |value| {
            try writer_impl.setColor(.number);
            try writer_impl.print("{d}", .{value});
            try writer_impl.setColor(.default);
        },
        .NodeIdx => |idx| {
            try writer_impl.setColor(.number);
            try writer_impl.print("node_{d}", .{idx});
            try writer_impl.setColor(.default);
        },
        .BytesRange => |range| {
            try writer_impl.beginSourceRange(range.begin, range.end);
            try writer_impl.print("@{d}.{d}-{d}.{d}", .{
                // add one to display numbers instead of index
                range.region.start_line_idx + 1,
                range.region.start_col_idx + 1,
                range.region.end_line_idx + 1,
                range.region.end_col_idx + 1,
            });
            try writer_impl.endSourceRange();
        },
        .List => unreachable, // toStringImpl handles lists before dispatching atoms
    }
}

/// Render this SExprTree to a writer with pleasing indentation.
pub fn toStringPretty(self: *const SExprTree, writer: anytype, linecol_mode: LineColMode) (Allocator.Error || error{WriteFailed})!void {
    if (self.stack.items.len == 0) return;
    var plain_writer = PlainTextSExprWriter(@TypeOf(writer)){ .writer = writer };
    try self.toStringImpl(self.stack.items[self.stack.items.len - 1], &plain_writer, linecol_mode);
}

/// Render this SExprTree to HTML with syntax highlighting.
pub fn toHtml(self: *const SExprTree, writer: *std.Io.Writer, linecol_mode: LineColMode) (Allocator.Error || error{ WriteFailed, ErrFinalizingHTMLWriter })!void {
    if (self.stack.items.len == 0) return;
    var html_writer = HtmlSExprWriter.init(writer, self.allocator);
    errdefer html_writer.scratch_buffer.deinit();
    try self.toStringImpl(self.stack.items[self.stack.items.len - 1], &html_writer, linecol_mode);
    html_writer.deinit() catch {
        return error.ErrFinalizingHTMLWriter;
    };
}

test "deep single-child lists render without native recursion" {
    var tree = SExprTree.init(std.testing.allocator);
    defer tree.deinit();
    const depth = 20_000;
    const begin = tree.beginNode();
    try tree.pushStaticAtom("x");
    for (0..depth) |_| try tree.endNode(begin, begin);

    var output = std.Io.Writer.Allocating.init(std.testing.allocator);
    defer output.deinit();
    try tree.toStringPretty(&output.writer, .skip_linecol);
    const text = output.written();
    try std.testing.expectEqual(2 * depth + 1, text.len);
    try std.testing.expect(std.mem.allEqual(u8, text[0..depth], '('));
    try std.testing.expectEqual('x', text[depth]);
    try std.testing.expect(std.mem.allEqual(u8, text[depth + 1 ..], ')'));
}
