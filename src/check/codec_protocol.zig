//! The format methods a derived encoder calls to write a container, and a
//! derived parser calls to read a tag union (docs/langref/parsers.md).

const std = @import("std");

/// A shape written by a start method, one call before each part, and an end
/// method.
pub const WriteContainer = enum {
    tag,
    record,
    tuple,
    list,
    dict,

    /// When an encoder calls a method of a container.
    pub const Role = enum { start, part, after_key, end };

    /// The names of the methods that write a container.
    pub const Methods = struct {
        start: []const u8,
        /// Runs before each field, item, payload or entry.
        part: []const u8,
        /// Runs between an entry's key and its value; only a dict has one.
        after_key: ?[]const u8 = null,
        end: []const u8,

        /// Every method, in the order an encoder first calls it.
        pub fn all(self: *const Methods, buffer: *[4]Method) []const Method {
            const end: Method = .{ .role = .end, .name = self.end };
            buffer.* = .{ .{ .role = .start, .name = self.start }, .{ .role = .part, .name = self.part }, end, end };
            const after_key = self.after_key orelse return buffer[0..3];
            buffer[2] = .{ .role = .after_key, .name = after_key };
            return buffer;
        }
    };

    /// One method of a container.
    pub const Method = struct { role: Role, name: []const u8 };

    pub fn methods(self: WriteContainer) Methods {
        return switch (self) {
            .tag => .{ .start = "encode_tag_start", .part = "encode_tag_payload", .end = "encode_tag_end" },
            .record => .{ .start = "encode_record_start", .part = "encode_record_field", .end = "encode_record_end" },
            .tuple => .{ .start = "encode_tuple_start", .part = "encode_tuple_item", .end = "encode_tuple_end" },
            .list => .{ .start = "encode_list_start", .part = "encode_list_item", .end = "encode_list_end" },
            .dict => .{ .start = "encode_dict_start", .part = "encode_dict_entry", .after_key = "encode_dict_after_key", .end = "encode_dict_end" },
        };
    }
};

/// Reads a tag's name, before any payload.
pub const parse_tag_start = "parse_tag_start";
/// Runs before each payload.
pub const parse_tag_payload = "parse_tag_payload";
/// Runs after the last payload.
pub const parse_tag_end = "parse_tag_end";
/// The format's error for a tag the union does not have.
pub const unknown_tag = "unknown_tag";

test "a dict's methods include the one between a key and its value" {
    var buffer: [4]WriteContainer.Method = undefined;
    const dict = WriteContainer.dict.methods();
    try std.testing.expectEqualDeep(
        @as([]const WriteContainer.Method, &.{
            .{ .role = .start, .name = "encode_dict_start" },
            .{ .role = .part, .name = "encode_dict_entry" },
            .{ .role = .after_key, .name = "encode_dict_after_key" },
            .{ .role = .end, .name = "encode_dict_end" },
        }),
        dict.all(&buffer),
    );
    const list = WriteContainer.list.methods();
    try std.testing.expectEqualDeep(
        @as([]const WriteContainer.Method, &.{
            .{ .role = .start, .name = "encode_list_start" },
            .{ .role = .part, .name = "encode_list_item" },
            .{ .role = .end, .name = "encode_list_end" },
        }),
        list.all(&buffer),
    );
}
