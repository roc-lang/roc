//! The HTTP server behind `roc docs --serve`: serves a generated documentation
//! directory on the loopback interface for local browsing.
//!
//! The server only answers GET requests whose `Host` header names the loopback
//! address it listens on, and it only serves files that lie inside the docs
//! directory. The `Host` check matters because a web page the user visits can
//! point a host name it controls at 127.0.0.1 (DNS rebinding) and then read the
//! responses as same-origin; such requests carry that host name, not ours.

const std = @import("std");
const Allocator = std.mem.Allocator;

/// The loopback port the server listens on unless `--port` names another.
pub const default_port: u16 = 8080;

/// Host names a browser sends in the `Host` header for this server, before the
/// `:port` suffix. They compare case-insensitively.
const allowed_host_names = [_][]const u8{ "localhost", "127.0.0.1" };

/// The largest request head (request line plus headers) the server accepts.
const max_request_head_bytes = 8 * 1024;

/// The largest file the server will send.
const max_file_bytes = 10 * 1024 * 1024;

/// Serializes the error lines that concurrently running connection handlers
/// print.
pub const ErrorLog = struct {
    mutex: std.Io.Mutex = .init,
    writer: *std.Io.Writer,

    fn print(self: *ErrorLog, io: std.Io, comptime format: []const u8, args: anytype) void {
        self.mutex.lockUncancelable(io);
        defer self.mutex.unlock(io);
        self.writer.print(format, args) catch {};
        self.writer.flush() catch {};
    }
};

pub const ServeError = std.Io.Dir.OpenError || std.Io.net.IpAddress.ListenError;

/// Serves the files under `docs_dir_path` on 127.0.0.1:`port` until the process
/// is stopped. Each connection is handled concurrently, so a client that opens
/// a connection and sends nothing (as browsers do when they preconnect) cannot
/// hold up the others.
pub fn serve(
    gpa: Allocator,
    io: std.Io,
    docs_dir_path: []const u8,
    port: u16,
    stdout: *std.Io.Writer,
    errors: *ErrorLog,
) ServeError!void {
    var docs_dir = try std.Io.Dir.cwd().openDir(io, docs_dir_path, .{});
    defer docs_dir.close(io);

    var address: std.Io.net.IpAddress = .{ .ip4 = .loopback(port) };
    var server = try address.listen(io, .{ .reuse_address = true });
    defer server.deinit(io);

    stdout.print("Visit http://localhost:{d} to view the docs at ./{s}/\n", .{ port, docs_dir_path }) catch {};
    stdout.print("Press Ctrl+C to stop the server\n", .{}) catch {};
    stdout.flush() catch {};

    var connections: std.Io.Group = .init;
    defer connections.cancel(io);

    while (true) {
        const stream = server.accept(io) catch |err| {
            errors.print(io, "Error accepting connection: {}\n", .{err});
            continue;
        };
        connections.concurrent(io, handleConnection, .{ gpa, io, stream, docs_dir, port, errors }) catch |err| {
            errors.print(io, "Error handling connection: {}\n", .{err});
            stream.close(io);
        };
    }
}

fn handleConnection(gpa: Allocator, io: std.Io, stream: std.Io.net.Stream, docs_dir: std.Io.Dir, port: u16, errors: *ErrorLog) void {
    defer stream.close(io);
    respond(gpa, io, stream, docs_dir, port) catch |err| {
        errors.print(io, "Error handling connection: {}\n", .{err});
    };
}

const RespondError = Allocator.Error || std.Io.net.Stream.Reader.Error || error{WriteFailed};

fn respond(gpa: Allocator, io: std.Io, stream: std.Io.net.Stream, docs_dir: std.Io.Dir, port: u16) RespondError!void {
    var read_buffer: [4096]u8 = undefined;
    var conn_reader = stream.reader(io, &read_buffer);

    var head_buf: [max_request_head_bytes]u8 = undefined;
    var head_len: usize = 0;
    const head_end = while (true) {
        if (std.mem.find(u8, head_buf[0..head_len], "\r\n\r\n")) |end| break end;
        if (head_len == head_buf.len) {
            return sendResponse(io, stream, "431 Request Header Fields Too Large", "text/plain", "Request Header Fields Too Large");
        }
        var slices = [_][]u8{head_buf[head_len..]};
        const n = std.Io.Reader.readVec(&conn_reader.interface, &slices) catch |err| switch (err) {
            // The client closed the connection before finishing its request.
            error.EndOfStream => return,
            error.ReadFailed => return conn_reader.err orelse unreachable, // the stream reader records its error before reporting ReadFailed
        };
        head_len += n;
    };

    const request = parseRequestHead(head_buf[0..head_end]) orelse {
        return sendResponse(io, stream, "400 Bad Request", "text/plain", "Bad Request");
    };
    if (!isAllowedHost(request.host, port)) {
        return sendResponse(io, stream, "403 Forbidden", "text/plain", "Forbidden");
    }
    if (!std.mem.eql(u8, request.method, "GET")) {
        return sendResponse(io, stream, "405 Method Not Allowed", "text/plain", "Method Not Allowed");
    }

    const file_path = (try resolveFilePath(gpa, request.target)) orelse {
        return sendResponse(io, stream, "400 Bad Request", "text/plain", "Bad Request");
    };
    defer gpa.free(file_path);

    const file_content = docs_dir.readFileAlloc(io, file_path, gpa, .limited(max_file_bytes)) catch |err| switch (err) {
        error.FileNotFound, error.NotDir, error.IsDir => {
            return sendResponse(io, stream, "404 Not Found", "text/plain", "File Not Found");
        },
        else => return sendResponse(io, stream, "500 Internal Server Error", "text/plain", "Internal Server Error"),
    };
    defer gpa.free(file_content);

    try sendResponse(io, stream, "200 OK", getContentType(file_path), file_content);
}

const RequestHead = struct {
    method: []const u8,
    target: []const u8,
    /// The `Host` header's value, or null when the request has none.
    host: ?[]const u8,
};

/// Parses a request head (everything before the blank line that ends it).
/// Returns null when the request line is malformed.
fn parseRequestHead(head: []const u8) ?RequestHead {
    var lines = std.mem.splitSequence(u8, head, "\r\n");
    const request_line = lines.next() orelse return null;

    var parts = std.mem.splitScalar(u8, request_line, ' ');
    const method = parts.next() orelse return null;
    const target = parts.next() orelse return null;
    _ = parts.next() orelse return null; // HTTP version
    if (parts.next() != null) return null;

    var host: ?[]const u8 = null;
    while (lines.next()) |line| {
        const colon = std.mem.findScalar(u8, line, ':') orelse return null;
        if (std.ascii.eqlIgnoreCase(line[0..colon], "host")) {
            // A request with more than one Host header is invalid (RFC 9112 §3.2).
            if (host != null) return null;
            host = std.mem.trim(u8, line[colon + 1 ..], " \t");
        }
    }
    return .{ .method = method, .target = target, .host = host };
}

/// Whether a `Host` header value names this server: a loopback host name
/// followed by the port the server listens on.
fn isAllowedHost(host: ?[]const u8, port: u16) bool {
    const value = host orelse return false;
    const colon = std.mem.findScalarLast(u8, value, ':') orelse return false;
    var port_buf: [5]u8 = undefined;
    const port_text = std.fmt.bufPrint(&port_buf, "{d}", .{port}) catch unreachable; // a u16 has at most 5 digits
    if (!std.mem.eql(u8, value[colon + 1 ..], port_text)) return false;
    for (allowed_host_names) |name| {
        if (std.ascii.eqlIgnoreCase(value[0..colon], name)) return true;
    }
    return false;
}

/// Maps a request target (an origin-form URL path, optionally with a query)
/// to a path relative to the docs directory, expanding directory paths to
/// their `index.html`. Returns null for a target that does not name a file
/// inside the docs directory: one that is not origin-form, has a malformed
/// percent-escape, or has a `.` or `..` segment, a backslash, a colon or a NUL
/// once decoded. Caller owns the returned slice.
fn resolveFilePath(gpa: Allocator, target: []const u8) Allocator.Error!?[]u8 {
    if (target.len == 0 or target[0] != '/') return null;
    const path_end = std.mem.findAny(u8, target, "?#") orelse target.len;
    const raw_path = target[0..path_end];

    const decoded = try gpa.alloc(u8, raw_path.len);
    defer gpa.free(decoded);
    var decoded_len: usize = 0;
    var i: usize = 0;
    while (i < raw_path.len) {
        var c = raw_path[i];
        if (c == '%') {
            if (i + 2 >= raw_path.len) return null;
            c = std.fmt.parseInt(u8, raw_path[i + 1 .. i + 3], 16) catch return null;
            i += 3;
        } else {
            i += 1;
        }
        switch (c) {
            0, '\\', ':' => return null,
            else => {},
        }
        decoded[decoded_len] = c;
        decoded_len += 1;
    }
    const path = decoded[0..decoded_len];

    var out = std.ArrayList(u8).empty;
    errdefer out.deinit(gpa);
    var last_segment: []const u8 = "";
    var segments = std.mem.tokenizeScalar(u8, path, '/');
    while (segments.next()) |segment| {
        if (std.mem.eql(u8, segment, ".") or std.mem.eql(u8, segment, "..")) {
            out.deinit(gpa);
            return null;
        }
        if (out.items.len > 0) try out.append(gpa, '/');
        try out.appendSlice(gpa, segment);
        last_segment = segment;
    }

    // A path ending in a slash, or whose last segment has no extension, names
    // a directory: serve its index.html.
    const names_directory = path[path.len - 1] == '/' or std.mem.findScalar(u8, last_segment, '.') == null;
    if (names_directory) {
        if (out.items.len > 0) try out.append(gpa, '/');
        try out.appendSlice(gpa, "index.html");
    }
    return try out.toOwnedSlice(gpa);
}

/// Map a file extension to its HTTP Content-Type.
fn getContentType(file_path: []const u8) []const u8 {
    if (std.mem.endsWith(u8, file_path, ".html")) {
        return "text/html; charset=utf-8";
    } else if (std.mem.endsWith(u8, file_path, ".css")) {
        return "text/css";
    } else if (std.mem.endsWith(u8, file_path, ".js")) {
        return "application/javascript";
    } else if (std.mem.endsWith(u8, file_path, ".json")) {
        return "application/json";
    } else if (std.mem.endsWith(u8, file_path, ".png")) {
        return "image/png";
    } else if (std.mem.endsWith(u8, file_path, ".jpg") or std.mem.endsWith(u8, file_path, ".jpeg")) {
        return "image/jpeg";
    } else if (std.mem.endsWith(u8, file_path, ".svg")) {
        return "image/svg+xml";
    } else {
        return "text/plain";
    }
}

/// Send a full HTTP/1.1 response (headers + body) over a stream.
fn sendResponse(
    io: std.Io,
    stream: std.Io.net.Stream,
    status: []const u8,
    content_type: []const u8,
    body: []const u8,
) error{WriteFailed}!void {
    var write_buffer: [4096]u8 = undefined;
    var stream_writer = stream.writer(io, &write_buffer);
    const w = &stream_writer.interface;

    try w.print(
        "HTTP/1.1 {s}\r\n" ++
            "Content-Type: {s}\r\n" ++
            "Content-Length: {d}\r\n" ++
            "Connection: close\r\n" ++
            "\r\n",
        .{ status, content_type, body.len },
    );
    try w.writeAll(body);
    try w.flush();
}

const testing = std.testing;

fn expectResolved(target: []const u8, expected: ?[]const u8) (Allocator.Error || error{ TestUnexpectedResult, TestExpectedEqual })!void {
    const resolved = try resolveFilePath(testing.allocator, target);
    defer if (resolved) |r| testing.allocator.free(r);
    if (expected) |e| {
        try testing.expect(resolved != null);
        try testing.expectEqualStrings(e, resolved.?);
    } else {
        if (resolved) |r| std.debug.print("expected {s} to be rejected, got {s}\n", .{ target, r });
        try testing.expect(resolved == null);
    }
}

test "resolveFilePath maps request paths to files inside the docs directory" {
    try expectResolved("/", "index.html");
    try expectResolved("/Str", "Str/index.html");
    try expectResolved("/Str/", "Str/index.html");
    try expectResolved("/langref/functions/", "langref/functions/index.html");
    try expectResolved("/static/search.js", "static/search.js");
    try expectResolved("/static/search.js?v=3#top", "static/search.js");
    try expectResolved("/My%20Module/", "My Module/index.html");
    try expectResolved("//static//styles.css", "static/styles.css");
}

test "resolveFilePath rejects paths that could leave the docs directory" {
    try expectResolved("/../../../../etc/passwd", null);
    try expectResolved("/static/../../.env", null);
    try expectResolved("/%2e%2e/%2E%2E/.gitconfig", null);
    try expectResolved("/..%2f..%2f.gitconfig", null);
    try expectResolved("/./index.html", null);
    try expectResolved("/..\\..\\secret.txt", null);
    try expectResolved("/%5c..%5csecret.txt", null);
    try expectResolved("/C:/Windows/win.ini", null);
    try expectResolved("/index.html%00.png", null);
    try expectResolved("/bad%2", null);
    try expectResolved("/bad%zz", null);
    try expectResolved("http://localhost:8080/index.html", null);
    try expectResolved("*", null);
}

test "parseRequestHead and isAllowedHost accept only requests addressed to the loopback server" {
    const ok = parseRequestHead("GET /index.html HTTP/1.1\r\nHost: localhost:8080\r\nAccept: */*").?;
    try testing.expectEqualStrings("GET", ok.method);
    try testing.expectEqualStrings("/index.html", ok.target);
    try testing.expect(isAllowedHost(ok.host, 8080));

    try testing.expect(isAllowedHost(parseRequestHead("GET / HTTP/1.1\r\nhost:127.0.0.1:8080").?.host, 8080));
    try testing.expect(isAllowedHost(parseRequestHead("GET / HTTP/1.1\r\nHOST: LocalHost:8080").?.host, 8080));

    // DNS rebinding: an attacker's host name resolved to 127.0.0.1.
    try testing.expect(!isAllowedHost(parseRequestHead("GET / HTTP/1.1\r\nHost: rebind.example:8080").?.host, 8080));
    try testing.expect(!isAllowedHost(parseRequestHead("GET / HTTP/1.1\r\nHost: localhost").?.host, 8080));
    try testing.expect(!isAllowedHost(parseRequestHead("GET / HTTP/1.1\r\nHost: localhost:8080.example").?.host, 8080));
    try testing.expect(!isAllowedHost(parseRequestHead("GET / HTTP/1.1\r\nHost: localhost.example:8080").?.host, 8080));
    try testing.expect(!isAllowedHost(parseRequestHead("GET / HTTP/1.1\r\nHost: :8080").?.host, 8080));
    try testing.expect(!isAllowedHost(parseRequestHead("GET / HTTP/1.1").?.host, 8080));

    try testing.expect(parseRequestHead("GET / HTTP/1.1\r\nHost: localhost:8080\r\nHost: evil.example") == null);
    try testing.expect(parseRequestHead("GET /") == null);
    try testing.expect(parseRequestHead("GET / HTTP/1.1\r\nno colon here") == null);
}

test "isAllowedHost accepts only the port the server listens on" {
    try testing.expect(isAllowedHost("localhost:3000", 3000));
    try testing.expect(isAllowedHost("127.0.0.1:65535", 65535));
    try testing.expect(isAllowedHost("localhost:1", 1));

    try testing.expect(!isAllowedHost("localhost:8080", 3000));
    try testing.expect(!isAllowedHost("localhost:3000", 8080));
    try testing.expect(!isAllowedHost("localhost:03000", 3000));
    try testing.expect(!isAllowedHost("localhost:30000", 3000));
    try testing.expect(!isAllowedHost("localhost:", 3000));
}
