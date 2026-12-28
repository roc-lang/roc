//! A reader for the tar archives inside Roc bundles.
//!
//! It reads exactly the format `std.tar.Writer` produces for `roc bundle`:
//! POSIX ustar headers whose numeric fields are octal text, plus the GNU
//! long-name ('L') and long-link ('K') records that writer uses for paths that
//! do not fit in a header. Anything else (PAX extended headers, base-256
//! sizes, hard links, devices) is rejected as an invalid header.
//!
//! An octal size field holds at most twelve digits, so every size and every
//! padding computation fits comfortably in a `u64` whatever the archive
//! claims, and every name is copied into a caller-provided buffer whose length
//! bounds it.

const std = @import("std");

const block_len = 512;

/// What one archive entry is.
pub const Kind = enum { file, directory, sym_link };

/// One entry. `name` and `link_name` borrow the reader's buffers and stay
/// valid until the next call to `next`.
pub const Entry = struct {
    name: []const u8,
    /// The target of a symbolic link; empty for other kinds.
    link_name: []const u8,
    kind: Kind,
    /// Content length in bytes; zero for directories and links.
    size: u64,
};

/// Errors from reading headers. `ReadFailed` comes from the underlying
/// reader; everything malformed, truncated or unsupported is
/// `InvalidTarHeader`.
pub const Error = error{ InvalidTarHeader, ReadFailed };

/// Iterates over the entries of one archive.
pub const Reader = struct {
    in: *std.Io.Reader,
    name_buffer: []u8,
    link_buffer: []u8,
    header: [block_len]u8 = undefined,
    /// Content bytes of the last entry the caller has not consumed.
    unread: u64 = 0,
    /// Padding after the last entry's content, up to the next block.
    padding: u64 = 0,

    pub fn init(in: *std.Io.Reader, name_buffer: []u8, link_buffer: []u8) Reader {
        return .{ .in = in, .name_buffer = name_buffer, .link_buffer = link_buffer };
    }

    /// The next entry, or null at the end of the archive: an all-zero block,
    /// or the end of the stream at a block boundary.
    pub fn next(self: *Reader) Error!?Entry {
        try self.skip(self.unread + self.padding);
        self.unread = 0;
        self.padding = 0;

        var long_name: ?[]const u8 = null;
        var long_link: ?[]const u8 = null;
        while (true) {
            const read = self.in.readSliceShort(&self.header) catch return error.ReadFailed;
            if (read == 0) {
                if (long_name != null or long_link != null) return error.InvalidTarHeader;
                return null;
            }
            if (read < block_len) return error.InvalidTarHeader;
            if (std.mem.allEqual(u8, &self.header, 0)) {
                if (long_name != null or long_link != null) return error.InvalidTarHeader;
                return null;
            }
            try self.checkHeader();

            const size = try octal(self.header[124..136]);
            switch (self.header[156]) {
                'L' => {
                    if (long_name != null) return error.InvalidTarHeader;
                    long_name = try self.readRecord(size, self.name_buffer);
                },
                'K' => {
                    if (long_link != null) return error.InvalidTarHeader;
                    long_link = try self.readRecord(size, self.link_buffer);
                },
                0, '0', '2', '5' => {
                    const kind: Kind = switch (self.header[156]) {
                        '2' => .sym_link,
                        '5' => .directory,
                        else => .file,
                    };
                    if (kind != .file and size != 0) return error.InvalidTarHeader;
                    if (kind != .sym_link and long_link != null) return error.InvalidTarHeader;
                    const name = long_name orelse try self.headerName();
                    const link_name = if (kind == .sym_link)
                        long_link orelse try copyField(nullTerminated(self.header[157..257]), self.link_buffer)
                    else
                        self.link_buffer[0..0];
                    self.unread = size;
                    self.padding = paddingAfter(size);
                    return .{ .name = name, .link_name = link_name, .kind = kind, .size = size };
                },
                else => return error.InvalidTarHeader,
            }
        }
    }

    /// Stream the content of `entry`, the entry `next` just returned, to `w`.
    pub fn streamContent(self: *Reader, entry: Entry, w: *std.Io.Writer) std.Io.Reader.StreamError!void {
        std.debug.assert(self.unread == entry.size);
        try self.in.streamExact64(w, entry.size);
        self.unread = 0;
    }

    fn skip(self: *Reader, len: u64) Error!void {
        self.in.discardAll64(len) catch |err| switch (err) {
            error.EndOfStream => return error.InvalidTarHeader,
            error.ReadFailed => return error.ReadFailed,
        };
    }

    /// Read a long-name record's content into `buffer` and skip its padding.
    fn readRecord(self: *Reader, size: u64, buffer: []u8) Error![]const u8 {
        if (size == 0 or size > buffer.len) return error.InvalidTarHeader;
        const content = buffer[0..@intCast(size)];
        self.in.readSliceAll(content) catch |err| switch (err) {
            error.EndOfStream => return error.InvalidTarHeader,
            error.ReadFailed => return error.ReadFailed,
        };
        try self.skip(paddingAfter(size));
        const name = nullTerminated(content);
        if (name.len == 0) return error.InvalidTarHeader;
        return name;
    }

    /// Verify the header's magic and checksum.
    fn checkHeader(self: *const Reader) Error!void {
        if (!std.mem.eql(u8, self.header[257..265], "ustar\x0000")) return error.InvalidTarHeader;
        const expected = try octal(self.header[148..156]);
        var sum: u64 = 0;
        for (self.header, 0..) |byte, i| {
            sum += if (i >= 148 and i < 156) ' ' else byte;
        }
        if (sum != expected) return error.InvalidTarHeader;
    }

    /// The header's own path: its prefix field, a slash, and its name field.
    fn headerName(self: *Reader) Error![]const u8 {
        const name = nullTerminated(self.header[0..100]);
        const prefix = nullTerminated(self.header[345..500]);
        if (name.len == 0) return error.InvalidTarHeader;
        if (prefix.len == 0) return copyField(name, self.name_buffer);
        const len = prefix.len + 1 + name.len;
        if (len > self.name_buffer.len) return error.InvalidTarHeader;
        @memcpy(self.name_buffer[0..prefix.len], prefix);
        self.name_buffer[prefix.len] = '/';
        @memcpy(self.name_buffer[prefix.len + 1 ..][0..name.len], name);
        return self.name_buffer[0..len];
    }
};

fn copyField(field: []const u8, buffer: []u8) Error![]const u8 {
    if (field.len > buffer.len) return error.InvalidTarHeader;
    @memcpy(buffer[0..field.len], field);
    return buffer[0..field.len];
}

fn nullTerminated(field: []const u8) []const u8 {
    return field[0 .. std.mem.findScalar(u8, field, 0) orelse field.len];
}

fn paddingAfter(size: u64) u64 {
    return (block_len - size % block_len) % block_len;
}

/// Parse a numeric header field: optional leading spaces, one or more octal
/// digits, then only NUL or space terminators.
fn octal(field: []const u8) Error!u64 {
    var i: usize = 0;
    while (i < field.len and field[i] == ' ') i += 1;
    const digits_start = i;
    var value: u64 = 0;
    while (i < field.len and field[i] >= '0' and field[i] <= '7') : (i += 1) {
        value = value * 8 + (field[i] - '0');
    }
    if (i == digits_start) return error.InvalidTarHeader;
    for (field[i..]) |byte| {
        if (byte != 0 and byte != ' ') return error.InvalidTarHeader;
    }
    return value;
}

const testing = std.testing;

fn repeated(comptime byte: u8, comptime len: usize) *const [len]u8 {
    const bytes: [len]u8 = @splat(byte);
    return &bytes;
}

/// Everything building a test archive can fail with. `std.tar.Writer` does
/// not export its error set, so its members are listed here.
const ArchiveError = error{ WriteFailed, OctalOverflow, NameTooLong } || std.fmt.BufPrintError || std.mem.Allocator.Error;

fn testArchive(build: *const fn (*std.tar.Writer) ArchiveError!void) ArchiveError![]u8 {
    var out: std.Io.Writer.Allocating = .init(testing.allocator);
    errdefer out.deinit();
    var writer = std.tar.Writer{ .underlying_writer = &out.writer };
    try build(&writer);
    try writer.finishPedantically();
    return out.toOwnedSlice();
}

test "reads what std.tar.Writer writes, long names included" {
    const long_name = "d/" ++ repeated('n', 300);
    const bytes = try testArchive(struct {
        fn build(w: *std.tar.Writer) ArchiveError!void {
            try w.writeDir("d", .{ .mtime = 0 });
            try w.writeFileBytes("d/a.roc", "hello", .{ .mtime = 0 });
            try w.writeFileBytes("d/" ++ repeated('n', 300), "long", .{ .mtime = 0 });
            try w.writeLink("d/link", "a.roc", .{ .mtime = 0 });
        }
    }.build);
    defer testing.allocator.free(bytes);

    var in = std.Io.Reader.fixed(bytes);
    var name_buffer: [1024]u8 = undefined;
    var link_buffer: [1024]u8 = undefined;
    var reader = Reader.init(&in, &name_buffer, &link_buffer);
    var content: std.Io.Writer.Allocating = .init(testing.allocator);
    defer content.deinit();

    const dir = (try reader.next()).?;
    try testing.expectEqual(Kind.directory, dir.kind);
    try testing.expectEqualStrings("d", dir.name);

    const file = (try reader.next()).?;
    try testing.expectEqual(Kind.file, file.kind);
    try testing.expectEqualStrings("d/a.roc", file.name);
    try reader.streamContent(file, &content.writer);
    try testing.expectEqualStrings("hello", content.written());

    // An unconsumed entry is skipped by the next call.
    const long = (try reader.next()).?;
    try testing.expectEqualStrings(long_name, long.name);
    try testing.expectEqual(@as(u64, 4), long.size);

    const link = (try reader.next()).?;
    try testing.expectEqual(Kind.sym_link, link.kind);
    try testing.expectEqualStrings("d/link", link.name);
    try testing.expectEqualStrings("a.roc", link.link_name);

    try testing.expect(try reader.next() == null);
}

/// A one-entry archive whose header bytes `patch` edits; the checksum is
/// recomputed afterwards unless `keep_checksum` is set.
fn patchedArchive(patch: []const struct { usize, []const u8 }, keep_checksum: bool) ArchiveError![]u8 {
    const bytes = try testArchive(struct {
        fn build(w: *std.tar.Writer) ArchiveError!void {
            try w.writeFileBytes("a.roc", "x", .{ .mtime = 0 });
        }
    }.build);
    for (patch) |edit| @memcpy(bytes[edit[0]..][0..edit[1].len], edit[1]);
    if (!keep_checksum) {
        @memset(bytes[148..156], ' ');
        var sum: u32 = 0;
        for (bytes[0..block_len]) |byte| sum += byte;
        _ = try std.fmt.bufPrint(bytes[148..155], "{o:0>6}\x00", .{sum});
    }
    return bytes;
}

fn expectRejected(bytes: []const u8) error{ TestExpectedError, TestUnexpectedError }!void {
    var in = std.Io.Reader.fixed(bytes);
    var name_buffer: [1024]u8 = undefined;
    var link_buffer: [1024]u8 = undefined;
    var reader = Reader.init(&in, &name_buffer, &link_buffer);
    try testing.expectError(error.InvalidTarHeader, reader.next());
}

test "rejects sizes the writer never produces, without overflow" {
    // GNU base-256 size of maxInt(u64): std.tar.Iterator overflows rounding
    // it up to a block.
    const huge = [_]u8{ 0x80, 0, 0, 0 } ++ repeated(0xff, 8).*;
    const base256 = try patchedArchive(&.{.{ 124, &huge }}, false);
    defer testing.allocator.free(base256);
    try expectRejected(base256);

    // The largest octal size is read exactly, and skipping past the end of
    // the archive it claims is reported as invalid.
    const max_octal = try patchedArchive(&.{.{ 124, "77777777777\x00" }}, false);
    defer testing.allocator.free(max_octal);
    var in = std.Io.Reader.fixed(max_octal);
    var name_buffer: [1024]u8 = undefined;
    var link_buffer: [1024]u8 = undefined;
    var reader = Reader.init(&in, &name_buffer, &link_buffer);
    try testing.expectEqual(@as(u64, 0o77777777777), (try reader.next()).?.size);
    try testing.expectError(error.InvalidTarHeader, reader.next());
}

test "rejects PAX headers, hard links, bad magic and bad checksums" {
    const pax = try patchedArchive(&.{.{ 156, "x" }}, false);
    defer testing.allocator.free(pax);
    try expectRejected(pax);

    const hard_link = try patchedArchive(&.{.{ 156, "1" }}, false);
    defer testing.allocator.free(hard_link);
    try expectRejected(hard_link);

    const gnu_magic = try patchedArchive(&.{.{ 257, "ustar  \x00" }}, false);
    defer testing.allocator.free(gnu_magic);
    try expectRejected(gnu_magic);

    const checksum = try patchedArchive(&.{.{ 0, "b" }}, true);
    defer testing.allocator.free(checksum);
    try expectRejected(checksum);
}

test "rejects a long name larger than the name buffer" {
    const bytes = try testArchive(struct {
        fn build(w: *std.tar.Writer) ArchiveError!void {
            try w.writeFileBytes(repeated('n', 2000), "x", .{ .mtime = 0 });
        }
    }.build);
    defer testing.allocator.free(bytes);
    try expectRejected(bytes);
}
