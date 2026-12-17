//! A macOS executable's `__TEXT,__unwind_info`, the table the system
//! unwinder searches first for the code at an address, as a patch link
//! extends it (`PatchLink.zig`).
//!
//! The table is a header; the common encodings and the personality
//! routines; a first-level index of pages, each entry naming the first
//! function its page covers and ending in a sentinel at the end of the last
//! function; the LSDA index; and the second-level pages, each a sorted list
//! of function starts and their encodings, either regular (a 32-bit offset
//! and encoding per function) or compressed (24-bit offsets from the page's
//! first function and an index into the encodings). Every function offset
//! is counted from the image's Mach-O header.
//!
//! A patch link keeps the host's table, with its index, LSDAs and pages as
//! they were, and adds the app's functions after it in regular pages. The
//! app's code lies after the host's, so the host's sentinel becomes the
//! start of a page that says the code from there to the app's first
//! function has no unwind information, as the sentinel said before. Each
//! app function's encoding names its FDE in `__eh_frame` (`dwarfMode`),
//! within the 24 bits an encoding holds.
const std = @import("std");

const header_size = 28;
const index_entry_size = 12;
const lsda_entry_size = 8;
/// A second-level page's kind, its first word.
const PageKind = enum(u32) {
    regular = 2,
    compressed = 3,
    _,
};
const regular_page_header_size = 8;
const regular_entry_size = 8;
/// The regular entries of one 4 KiB page, as Apple's linker packs them.
const regular_entries_per_page = (4096 - regular_page_header_size) / regular_entry_size;

/// The DWARF mode of an encoding, by instruction set: the low 24 bits are
/// the offset of the function's FDE in `__eh_frame`.
pub fn dwarfMode(arm64: bool) u32 {
    return if (arm64) 0x0300_0000 else 0x0400_0000;
}
/// The largest `__eh_frame` offset an encoding holds.
pub const max_fde_offset: u32 = 0x00ff_ffff;

/// A host's table that does not read as one.
pub const ParseError = error{InvalidUnwindInfo};

/// A host's table, as `parse` read it.
pub const Host = struct {
    bytes: []const u8,
    common: Range,
    personalities: Range,
    /// The first-level index, its sentinel included.
    index: Range,
    lsdas: Range,
    /// Where the function offsets the table covers end: the sentinel's.
    end: u32,

    pub const Range = struct { offset: u32, len: u32 };

    fn indexEntry(self: Host, entry: usize) struct { function: u32, page: u32, lsda: u32 } {
        const at = self.index.offset + entry * index_entry_size;
        return .{
            .function = readU32(self.bytes, at),
            .page = readU32(self.bytes, at + 4),
            .lsda = readU32(self.bytes, at + 8),
        };
    }

    fn indexCount(self: Host) usize {
        return self.index.len / index_entry_size;
    }

    /// The bytes of the second-level page of index entry `entry`, which is
    /// not the sentinel.
    fn page(self: Host, entry: usize) []const u8 {
        const offset = self.indexEntry(entry).page;
        return self.bytes[offset..][0..pageSize(self.bytes, offset).?];
    }
};

/// Read a host's table, which a host record admits only if this succeeds.
pub fn parse(bytes: []const u8) ParseError!Host {
    if (bytes.len < header_size or readU32(bytes, 0) != 1) return error.InvalidUnwindInfo;
    const common = try range(bytes, readU32(bytes, 4), readU32(bytes, 8), 4);
    const personalities = try range(bytes, readU32(bytes, 12), readU32(bytes, 16), 4);
    const index = try range(bytes, readU32(bytes, 20), readU32(bytes, 24), index_entry_size);
    // An index has at least its sentinel.
    if (index.len == 0) return error.InvalidUnwindInfo;
    var host: Host = .{ .bytes = bytes, .common = common, .personalities = personalities, .index = index, .lsdas = undefined, .end = 0 };
    const count = host.indexCount();
    const first_lsda = host.indexEntry(0).lsda;
    const sentinel = host.indexEntry(count - 1);
    if (sentinel.lsda < first_lsda or (sentinel.lsda - first_lsda) % lsda_entry_size != 0) return error.InvalidUnwindInfo;
    host.lsdas = try range(bytes, first_lsda, (sentinel.lsda - first_lsda) / lsda_entry_size, lsda_entry_size);
    host.end = sentinel.function;
    var previous: u32 = 0;
    for (0..count) |entry_index| {
        const entry = host.indexEntry(entry_index);
        if (entry.function < previous or entry.lsda < first_lsda or entry.lsda > sentinel.lsda) return error.InvalidUnwindInfo;
        previous = entry.function;
        if (entry_index + 1 == count) break;
        _ = pageSize(bytes, entry.page) orelse return error.InvalidUnwindInfo;
    }
    return host;
}

fn range(bytes: []const u8, offset: u32, count: u32, entry_size: u32) ParseError!Host.Range {
    const len = std.math.mul(u32, count, entry_size) catch return error.InvalidUnwindInfo;
    if (offset > bytes.len or len > bytes.len - offset) return error.InvalidUnwindInfo;
    return .{ .offset = offset, .len = len };
}

/// The size of the second-level page at `offset`, or null when it is not
/// one that lies within `bytes`.
fn pageSize(bytes: []const u8, offset: u32) ?u32 {
    if (offset > bytes.len or bytes.len - offset < regular_page_header_size) return null;
    const kind: PageKind = @fromBackingInt(@intCast(readU32(bytes, offset)));
    const entries_offset: u32 = readU16(bytes, offset + 4);
    const entry_count: u32 = readU16(bytes, offset + 6);
    const page_size: u32 = switch (kind) {
        .regular => entries_offset + entry_count * regular_entry_size,
        .compressed => compressed: {
            if (bytes.len - offset < 12) return null;
            const encodings_offset: u32 = readU16(bytes, offset + 8);
            const encoding_count: u32 = readU16(bytes, offset + 10);
            break :compressed @max(entries_offset + entry_count * 4, encodings_offset + encoding_count * 4);
        },
        _ => return null,
    };
    if (page_size > bytes.len - offset) return null;
    return page_size;
}

/// One app function: its start, counted from the image's Mach-O header,
/// and its encoding.
pub const Entry = struct {
    function: u32,
    encoding: u32,

    pub fn lessThan(_: void, a: Entry, b: Entry) bool {
        return a.function < b.function;
    }
};

/// The size of the table `write` makes of `host` and `app_count` app
/// functions, at most `hostSize(host) + appSize(app_count)`.
pub fn size(host: Host, app_count: usize) u64 {
    if (app_count == 0) return host.bytes.len;
    return hostPart(host) + appSize(app_count);
}

/// The most of a table `write` makes that `host` takes, whatever the app.
pub fn hostSize(host: Host) u64 {
    return @max(host.bytes.len, hostPart(host));
}

/// The host's part of a table with app functions: its header, arrays and
/// pages, and its index entries but the sentinel.
fn hostPart(host: Host) u64 {
    const host_pages = host.indexCount() - 1;
    var total: u64 = header_size + host.common.len + host.personalities.len;
    total += host_pages * index_entry_size;
    total += host.lsdas.len;
    for (0..host_pages) |entry| total += host.page(entry).len;
    return total;
}

/// What `app_count` app functions add to a table: the page from the
/// host's end to the app, the app's pages, and their index entries and the
/// sentinel.
pub fn appSize(app_count: u64) u64 {
    if (app_count == 0) return 0;
    const pages = appPages(app_count);
    return (1 + pages + 1) * index_entry_size +
        regular_page_header_size + regular_entry_size +
        pages * regular_page_header_size + app_count * regular_entry_size;
}

fn appPages(app_count: u64) u64 {
    return std.math.divCeil(u64, app_count, regular_entries_per_page) catch unreachable; // the divisor is nonzero
}

/// Write the table of `host` and the app's functions, sorted by start and
/// all at or after `host.end`, into `out`, which is `size` bytes. `app_end`
/// is where the last app function ends.
pub fn write(host: Host, out: []u8, app: []const Entry, app_end: u32) void {
    if (app.len == 0) {
        @memcpy(out, host.bytes);
        return;
    }
    std.debug.assert(app[0].function >= host.end and app_end >= app[app.len - 1].function);
    const host_pages = host.indexCount() - 1;
    const app_pages = appPages(app.len);
    const index_count = host_pages + 1 + app_pages + 1;
    var at: u32 = header_size;
    const common_offset = at;
    @memcpy(out[at..][0..host.common.len], host.bytes[host.common.offset..][0..host.common.len]);
    at += host.common.len;
    const personalities_offset = at;
    @memcpy(out[at..][0..host.personalities.len], host.bytes[host.personalities.offset..][0..host.personalities.len]);
    at += host.personalities.len;
    const index_offset = at;
    at += @intCast(index_count * index_entry_size);
    const lsdas_offset = at;
    @memcpy(out[at..][0..host.lsdas.len], host.bytes[host.lsdas.offset..][0..host.lsdas.len]);
    at += host.lsdas.len;
    const lsdas_end = at;

    writeU32(out, 0, 1);
    writeU32(out, 4, common_offset);
    writeU32(out, 8, host.common.len / 4);
    writeU32(out, 12, personalities_offset);
    writeU32(out, 16, host.personalities.len / 4);
    writeU32(out, 20, index_offset);
    writeU32(out, 24, @intCast(index_count));

    var index_at: u32 = index_offset;
    const writeIndex = struct {
        fn entry(bytes: []u8, entry_at: *u32, function: u32, page: u32, lsda: u32) void {
            writeU32(bytes, entry_at.*, function);
            writeU32(bytes, entry_at.* + 4, page);
            writeU32(bytes, entry_at.* + 8, lsda);
            entry_at.* += index_entry_size;
        }
    }.entry;
    // The host's pages, each moved whole: a page's contents are relative
    // to the page.
    for (0..host_pages) |entry_index| {
        const entry = host.indexEntry(entry_index);
        const page = host.page(entry_index);
        @memcpy(out[at..][0..page.len], page);
        writeIndex(out, &index_at, entry.function, at, entry.lsda - host.lsdas.offset + lsdas_offset);
        at += @intCast(page.len);
    }
    // From the host's end to the app's first function: no information.
    writeIndex(out, &index_at, host.end, at, lsdas_end);
    at = writeRegularPage(out, at, &.{.{ .function = host.end, .encoding = 0 }});
    var remaining = app;
    while (remaining.len != 0) {
        const count = @min(remaining.len, regular_entries_per_page);
        writeIndex(out, &index_at, remaining[0].function, at, lsdas_end);
        at = writeRegularPage(out, at, remaining[0..count]);
        remaining = remaining[count..];
    }
    writeIndex(out, &index_at, app_end, 0, lsdas_end);
    std.debug.assert(at == out.len);
}

fn writeRegularPage(out: []u8, at: u32, entries: []const Entry) u32 {
    writeU32(out, at, @backingInt(PageKind.regular));
    std.mem.writeInt(u16, out[at + 4 ..][0..2], regular_page_header_size, .little);
    std.mem.writeInt(u16, out[at + 6 ..][0..2], @intCast(entries.len), .little);
    var entry_at = at + regular_page_header_size;
    for (entries) |entry| {
        writeU32(out, entry_at, entry.function);
        writeU32(out, entry_at + 4, entry.encoding);
        entry_at += regular_entry_size;
    }
    return entry_at;
}

/// The encoding the table gives `function` (an offset from the image's
/// Mach-O header), as the unwinder finds it: null where the table covers
/// nothing.
pub fn lookup(bytes: []const u8, function: u32) ?u32 {
    const index_offset = readU32(bytes, 20);
    const index_count = readU32(bytes, 24);
    if (index_count < 2) return null;
    var low: u32 = 0;
    var high: u32 = index_count - 1;
    if (function < readU32(bytes, index_offset) or function >= readU32(bytes, index_offset + high * index_entry_size)) return null;
    while (high - low > 1) {
        const mid = low + (high - low) / 2;
        if (readU32(bytes, index_offset + mid * index_entry_size) <= function) low = mid else high = mid;
    }
    const first = readU32(bytes, index_offset + low * index_entry_size);
    const page = readU32(bytes, index_offset + low * index_entry_size + 4);
    const entries_offset = page + readU16(bytes, page + 4);
    const count = readU16(bytes, page + 6);
    var found: ?u32 = null;
    switch (@as(PageKind, @fromBackingInt(@intCast(readU32(bytes, page))))) {
        .regular => for (0..count) |entry| {
            const at = entries_offset + @as(u32, @intCast(entry)) * regular_entry_size;
            if (readU32(bytes, at) > function) break;
            found = readU32(bytes, at + 4);
        },
        .compressed => {
            const encodings_offset = page + readU16(bytes, page + 8);
            const common_count = readU32(bytes, 8);
            for (0..count) |entry| {
                const word = readU32(bytes, entries_offset + @as(u32, @intCast(entry)) * 4);
                if (first + (word & 0x00ff_ffff) > function) break;
                const encoding_index = word >> 24;
                found = if (encoding_index < common_count)
                    readU32(bytes, readU32(bytes, 4) + encoding_index * 4)
                else
                    readU32(bytes, encodings_offset + (encoding_index - common_count) * 4);
            }
        },
        _ => return null,
    }
    return found;
}

fn readU32(bytes: []const u8, at: usize) u32 {
    return std.mem.readInt(u32, bytes[at..][0..4], .little);
}

fn readU16(bytes: []const u8, at: usize) u16 {
    return std.mem.readInt(u16, bytes[at..][0..2], .little);
}

fn writeU32(bytes: []u8, at: usize, value: u32) void {
    std.mem.writeInt(u32, bytes[at..][0..4], value, .little);
}

test "the app's functions follow the host's in pages of their own" {
    const allocator = std.testing.allocator;
    // A host table: one common encoding, no personalities, one compressed
    // page covering functions at 0x1000 and 0x1040, ending at 0x1080.
    var host_bytes: std.ArrayList(u8) = .empty;
    defer host_bytes.deinit(allocator);
    const host_words = [_]u32{
        1, 28, 1, 32, 0, 32, 2, // header
        0x0400_0000, // common encoding
        0x1000, 56, 56, // index entry
        0x1080, 0, 56, // sentinel
    };
    for (host_words) |word| try host_bytes.appendSlice(allocator, std.mem.asBytes(&word));
    // The compressed page: entries at 12, no page encodings.
    const page_words = [_]u32{ @backingInt(PageKind.compressed), 2 << 16 | 12, 20 << 0, 0x0000_0000, 0x0000_0040 };
    for (page_words) |word| try host_bytes.appendSlice(allocator, std.mem.asBytes(&word));
    const host = try parse(host_bytes.items);
    try std.testing.expectEqual(@as(u32, 0x1080), host.end);
    try std.testing.expectEqual(@as(?u32, 0x0400_0000), lookup(host_bytes.items, 0x1044));

    // More app functions than one page holds.
    const app = try allocator.alloc(Entry, regular_entries_per_page + 3);
    defer allocator.free(app);
    for (app, 0..) |*entry, index| entry.* = .{ .function = @intCast(0x10000 + index * 16), .encoding = dwarfMode(true) | @as(u32, @intCast(index * 32)) };
    const app_end: u32 = @intCast(0x10000 + app.len * 16);
    const out = try allocator.alloc(u8, @intCast(size(host, app.len)));
    defer allocator.free(out);
    write(host, out, app, app_end);
    // The room a patch link sizes from the parts holds the table.
    try std.testing.expect(out.len <= hostSize(host) + appSize(app.len));
    try std.testing.expectEqual(host_bytes.items.len, size(host, 0));
    try std.testing.expect(size(host, 0) <= hostSize(host) + appSize(0));

    // The host's functions keep their encodings; nothing covers the space
    // between the host and the app, or past the app.
    try std.testing.expectEqual(@as(?u32, 0x0400_0000), lookup(out, 0x1000));
    try std.testing.expectEqual(@as(?u32, 0x0400_0000), lookup(out, 0x1044));
    try std.testing.expectEqual(@as(?u32, 0), lookup(out, 0x1080));
    try std.testing.expectEqual(@as(?u32, 0), lookup(out, 0xfff0));
    try std.testing.expectEqual(@as(?u32, null), lookup(out, app_end));
    // Every app function, on either page, finds its own encoding.
    for (app) |entry| try std.testing.expectEqual(@as(?u32, entry.encoding), lookup(out, entry.function + 4));
    // The result reads back as a table.
    const again = try parse(out);
    try std.testing.expectEqual(app_end, again.end);
}
