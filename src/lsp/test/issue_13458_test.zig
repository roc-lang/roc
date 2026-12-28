//! Regression tests for https://github.com/roc-lang/roc/issues/13458.
//! A `file://` URI's authority is not part of the path, a percent-encoded
//! NUL is not a path, and the transport
//! rejects a message whose length is ambiguous.

const std = @import("std");
const builtin = @import("builtin");
const lsp = @import("lsp");
const uri = lsp.uri;
const transport_module = lsp.transport;

test "issue 13458: file://localhost/ URI maps to the local absolute path" {
    if (builtin.os.tag == .windows) return error.SkipZigTest;
    const allocator = std.testing.allocator;
    const path = try uri.uriToPath(allocator, "file://localhost/tmp/a.roc");
    defer allocator.free(path);
    try std.testing.expectEqualStrings("/tmp/a.roc", path);
}

test "issue 13458: a percent-encoded NUL is not a path" {
    try std.testing.expectError(error.InvalidUri, uri.uriToPath(std.testing.allocator, "file:///tmp/a%00b.roc"));
}

test "issue 13458: a file URI host names a UNC path, which only Windows has" {
    const allocator = std.testing.allocator;
    if (builtin.os.tag == .windows) {
        const path = try uri.uriToPath(allocator, "file://server/share/a.roc");
        defer allocator.free(path);
        try std.testing.expectEqualStrings("\\\\server\\share\\a.roc", path);
    } else {
        try std.testing.expectError(error.InvalidUri, uri.uriToPath(allocator, "file://server/share/a.roc"));
    }
    try std.testing.expectError(error.InvalidUri, uri.uriToPath(allocator, "file://%2F%2Fserver/share/a.roc"));
}

const TestTransport = transport_module.Transport(std.Io.Reader, std.Io.Writer);

fn expectReadRejected(framed: []const u8) error{TestUnexpectedResult}!void {
    const allocator = std.testing.allocator;
    var output_buffer: [16]u8 = undefined;
    var transport = TestTransport.init(allocator, std.testing.io, .fixed(framed), .fixed(&output_buffer), null);
    if (transport.readMessage()) |payload| {
        allocator.free(payload);
        return error.TestUnexpectedResult;
    } else |_| {}
}

test "issue 13458: duplicate Content-Length headers are rejected" {
    try expectReadRejected("Content-Length: 2\r\nContent-Length: 4\r\n\r\n{}{}");
}
