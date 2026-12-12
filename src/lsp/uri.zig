//! URI utilities for converting between file:// URIs and filesystem paths.

const std = @import("std");
const Allocator = std.mem.Allocator;
const builtin = @import("builtin");

fn percentDecode(allocator: std.mem.Allocator, input: []const u8) Allocator.Error![]u8 {
    var out: std.ArrayList(u8) = .empty;
    errdefer out.deinit(allocator);

    var i: usize = 0;
    while (i < input.len) : (i += 1) {
        const ch = input[i];
        if (ch == '%' and i + 2 < input.len) {
            const hi = std.fmt.charToDigit(input[i + 1], 16) catch null;
            const lo = std.fmt.charToDigit(input[i + 2], 16) catch null;
            if (hi) |h| {
                if (lo) |l| {
                    try out.append(allocator, @intCast(h * 16 + l));
                    i += 2;
                    continue;
                }
            }
        }

        try out.append(allocator, ch);
    }

    return out.toOwnedSlice(allocator);
}

/// Whether `c` may appear unescaped in a URI path: RFC 3986 `pchar` (unreserved,
/// sub-delims, `:` and `@`) or the `/` segment separator. Every other byte,
/// including each byte of a non-ASCII character, is percent-encoded.
fn isPathChar(c: u8) bool {
    return switch (c) {
        'A'...'Z', 'a'...'z', '0'...'9', '-', '.', '_', '~' => true,
        '!', '$', '&', '\'', '(', ')', '*', '+', ',', ';', '=' => true,
        ':', '@', '/' => true,
        else => false,
    };
}

fn percentEncode(allocator: std.mem.Allocator, input: []const u8) Allocator.Error![]u8 {
    var out: std.ArrayList(u8) = .empty;
    errdefer out.deinit(allocator);

    for (input) |ch| {
        // Convert Windows backslashes to forward slashes for URIs
        const c = if (builtin.os.tag == .windows and ch == '\\') '/' else ch;
        if (!isPathChar(c)) {
            var buf: [3]u8 = .{ '%', 0, 0 };
            const hi = std.fmt.digitToChar((c >> 4) & 0xF, .upper);
            const lo = std.fmt.digitToChar(c & 0xF, .upper);
            buf[1] = hi;
            buf[2] = lo;
            try out.appendSlice(allocator, &buf);
        } else {
            try out.append(allocator, c);
        }
    }

    return out.toOwnedSlice(allocator);
}

/// Errors converting a URI into a filesystem path.
pub const UriToPathError = Allocator.Error || error{
    /// The URI names something no local path can: a byte no path may hold
    /// (NUL), a host on an operating system without UNC paths, or a host that
    /// is not one name.
    InvalidUri,
};

/// Convert a `file://` URI into a local filesystem path. The URI's authority
/// (RFC 8089) is empty or `localhost` for a local file; any other host names
/// a UNC path, which only Windows has.
pub fn uriToPath(allocator: std.mem.Allocator, uri: []const u8) UriToPathError![]u8 {
    if (!std.mem.startsWith(u8, uri, "file://")) {
        return allocator.dupe(u8, uri);
    }

    const after_scheme = uri["file://".len..];
    const authority_end = std.mem.findScalar(u8, after_scheme, '/') orelse after_scheme.len;
    const authority = after_scheme[0..authority_end];
    const rest = after_scheme[authority_end..];
    const is_local = authority.len == 0 or std.ascii.eqlIgnoreCase(authority, "localhost");
    if (!is_local and builtin.os.tag != .windows) return error.InvalidUri;

    var decoded = try percentDecode(allocator, rest);
    errdefer allocator.free(decoded);
    if (std.mem.findScalar(u8, decoded, 0) != null) return error.InvalidUri;

    if (!is_local) {
        const host = try percentDecode(allocator, authority);
        defer allocator.free(host);
        if (std.mem.findAny(u8, host, &.{ 0, '/', '\\' }) != null) return error.InvalidUri;
        const unc = try std.mem.concat(allocator, u8, &.{ "//", host, decoded });
        allocator.free(decoded);
        decoded = unc;
    }

    // On Windows URIs start with /C:/..., drop the leading slash
    if (builtin.os.tag == .windows and decoded.len >= 3 and decoded[0] == '/' and std.ascii.isAlphabetic(decoded[1]) and decoded[2] == ':') {
        const trimmed = try allocator.dupe(u8, decoded[1..]);
        allocator.free(decoded);
        decoded = trimmed;
    }

    // Convert forward slashes to backslashes on Windows
    if (builtin.os.tag == .windows) {
        for (decoded) |*ch| {
            if (ch.* == '/') ch.* = '\\';
        }
    }

    return decoded;
}

/// Convert a filesystem path into a `file://` URI.
pub fn pathToUri(allocator: std.mem.Allocator, path: []const u8) Allocator.Error![]u8 {
    const encoded_path = try percentEncode(allocator, path);
    defer allocator.free(encoded_path);

    if (builtin.os.tag == .windows and encoded_path.len >= 2 and encoded_path[1] == ':') {
        return std.fmt.allocPrint(allocator, "file:///{s}", .{encoded_path});
    }

    return std.fmt.allocPrint(allocator, "file://{s}", .{encoded_path});
}
