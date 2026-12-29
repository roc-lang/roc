//! Tests for unbundle functionality
//!
//! These tests verify:
//! - Path validation and security
//! - Base58 hash validation
//! - Error handling

const std = @import("std");
const Allocator = std.mem.Allocator;
const testing = std.testing;
const unbundle = @import("unbundle.zig");
const base58 = @import("base58");
const test_support = @import("test_support.zig");
const tar = @import("tar.zig");

test "bundle links - symlink followed by a file creates only a regular file" {
    const bytes = try test_support.archive(testing.allocator, &.{
        .{ .name = "a", .kind = .symlink, .data = "x" },
        .{ .name = "a", .data = "regular file" },
    });
    defer testing.allocator.free(bytes);
    const hash = test_support.hash(bytes);
    var reader = std.Io.Reader.fixed(bytes);
    var tmp = testing.tmpDir(.{ .iterate = true });
    defer tmp.cleanup();
    var writer = unbundle.DirExtractWriter.init(tmp.dir, testing.io, testing.allocator);
    defer writer.deinit();

    _ = try unbundle.unbundleStream(testing.allocator, &reader, writer.extractWriter(), &hash, null, .{});

    var iter = tmp.dir.iterate();
    const entry = (try iter.next(testing.io)).?;
    try testing.expectEqualStrings("a", entry.name);
    try testing.expectEqual(std.Io.File.Kind.file, entry.kind);
    try testing.expect(try iter.next(testing.io) == null);
    const content = try tmp.dir.readFileAlloc(testing.io, "a", testing.allocator, .limited(1024));
    defer testing.allocator.free(content);
    try testing.expectEqualStrings("regular file", content);
}

test "bundle links - escaping symlink targets fail without writing outside extraction" {
    var tmp = testing.tmpDir(.{});
    defer tmp.cleanup();
    try tmp.dir.writeFile(testing.io, .{ .sub_path = "x", .data = "outside sentinel" });
    try tmp.dir.createDir(testing.io, "extract", .default_dir);
    var extract = try tmp.dir.openDir(testing.io, "extract", .{ .iterate = true });
    defer extract.close(testing.io);

    const cases = [_]struct { target: []const u8, reason: unbundle.PathValidationReason }{
        .{ .target = "../x", .reason = .path_traversal },
        .{ .target = "/etc", .reason = .absolute_path },
        .{ .target = "./x", .reason = .current_directory_reference },
    };
    for (cases) |case| {
        const bytes = try test_support.archive(testing.allocator, &.{
            .{ .name = "a", .kind = .symlink, .data = case.target },
            .{ .name = "a", .data = "overwrite" },
        });
        defer testing.allocator.free(bytes);
        const hash = test_support.hash(bytes);
        var reader = std.Io.Reader.fixed(bytes);
        var writer = unbundle.DirExtractWriter.init(extract, testing.io, testing.allocator);
        defer writer.deinit();
        var context: unbundle.ErrorContext = undefined;
        try testing.expectError(error.InvalidPath, unbundle.unbundleStream(testing.allocator, &reader, writer.extractWriter(), &hash, &context, .{}));
        try testing.expectEqual(case.reason, context.reason);
        const sentinel = try tmp.dir.readFileAlloc(testing.io, "x", testing.allocator, .limited(1024));
        defer testing.allocator.free(sentinel);
        try testing.expectEqualStrings("outside sentinel", sentinel);
        var iter = extract.iterate();
        try testing.expect(try iter.next(testing.io) == null);
    }
}

test "bundle links - hard links are rejected before a link is created" {
    const bytes = try test_support.archive(testing.allocator, &.{
        .{ .name = "target", .data = "original" },
        .{ .name = "a", .kind = .hard_link, .data = "target" },
        .{ .name = "after", .data = "must not be extracted" },
    });
    defer testing.allocator.free(bytes);

    // The helper wraps tar bytes in a single raw Zstandard block. Pin the
    // underlying rejection too, so a malformed checksum cannot pass this test.
    var tar_reader = std.Io.Reader.fixed(bytes[12..]);
    var name_buffer: [1024]u8 = undefined;
    var link_buffer: [1024]u8 = undefined;
    var iterator = tar.Reader.init(&tar_reader, &name_buffer, &link_buffer);
    const target = (try iterator.next()).?;
    try testing.expectEqualStrings("target", target.name);
    try testing.expectEqual(tar.Kind.file, target.kind);
    try testing.expectError(error.InvalidTarHeader, iterator.next());

    const hash = test_support.hash(bytes);
    var reader = std.Io.Reader.fixed(bytes);
    var tmp = testing.tmpDir(.{ .iterate = true });
    defer tmp.cleanup();
    var writer = unbundle.DirExtractWriter.init(tmp.dir, testing.io, testing.allocator);
    defer writer.deinit();

    try testing.expectError(error.InvalidTarHeader, unbundle.unbundleStream(testing.allocator, &reader, writer.extractWriter(), &hash, null, .{}));
    var iter = tmp.dir.iterate();
    const entry = (try iter.next(testing.io)).?;
    try testing.expectEqualStrings("target", entry.name);
    try testing.expectEqual(std.Io.File.Kind.file, entry.kind);
    try testing.expect(try iter.next(testing.io) == null);
    const content = try tmp.dir.readFileAlloc(testing.io, "target", testing.allocator, .limited(1024));
    defer testing.allocator.free(content);
    try testing.expectEqualStrings("original", content);
}

test "pathHasUnbundleErr - various invalid paths" {
    // Test path traversal
    const err1 = unbundle.pathHasUnbundleErr("../etc/passwd");
    try testing.expect(err1 != null);
    try testing.expect(err1.?.reason == .path_traversal);

    // Test absolute path
    const err2 = unbundle.pathHasUnbundleErr("/etc/passwd");
    try testing.expect(err2 != null);
    try testing.expect(err2.?.reason == .absolute_path);

    // Test current directory reference
    const err3 = unbundle.pathHasUnbundleErr("./file.txt");
    try testing.expect(err3 != null);
    try testing.expect(err3.?.reason == .current_directory_reference);

    // Test Windows reserved name
    const err4 = unbundle.pathHasUnbundleErr("CON");
    try testing.expect(err4 != null);
    try testing.expect(err4.?.reason == .windows_reserved_name);

    // Test path with null byte
    const err5 = unbundle.pathHasUnbundleErr("file\x00name.txt");
    try testing.expect(err5 != null);
    try testing.expect(err5.?.reason == .windows_reserved_char);

    // Test component ending with space
    const err6 = unbundle.pathHasUnbundleErr("file /test.txt");
    try testing.expect(err6 != null);
    try testing.expect(err6.?.reason == .component_ends_with_space);

    // Test component ending with period
    const err7 = unbundle.pathHasUnbundleErr("file./test.txt");
    try testing.expect(err7 != null);
    try testing.expect(err7.?.reason == .component_ends_with_period);

    // Test valid paths
    try testing.expect(unbundle.pathHasUnbundleErr("normal/file.txt") == null);
    try testing.expect(unbundle.pathHasUnbundleErr("file.txt") == null);
    try testing.expect(unbundle.pathHasUnbundleErr("deeply/nested/dir/file.md") == null);
}

test "pathHasUnbundleErr - Windows reserved characters" {
    // Test various Windows reserved characters
    const reserved_chars = [_]u8{ '<', '>', ':', '"', '|', '?', '*' };

    for (reserved_chars) |char| {
        var path_buf: [20]u8 = undefined;
        const path = try std.fmt.bufPrint(&path_buf, "file{c}name.txt", .{char});
        const err = unbundle.pathHasUnbundleErr(path);
        try testing.expect(err != null);
        try testing.expect(err.?.reason == .windows_reserved_char);
        try testing.expectEqual(char, err.?.reason.windows_reserved_char);
    }
}

test "pathHasUnbundleErr - Windows reserved names" {
    const reserved_names = [_][]const u8{
        "CON",  "PRN",  "AUX",  "NUL",
        "COM1", "COM2", "COM3", "COM4",
        "COM5", "COM6", "COM7", "COM8",
        "COM9", "LPT1", "LPT2", "LPT3",
        "LPT4", "LPT5", "LPT6", "LPT7",
        "LPT8", "LPT9",
    };

    for (reserved_names) |name| {
        // Test exact match
        const err1 = unbundle.pathHasUnbundleErr(name);
        try testing.expect(err1 != null);
        try testing.expect(err1.?.reason == .windows_reserved_name);

        // Test with extension (still reserved)
        var path_buf: [20]u8 = undefined;
        const path_with_ext = try std.fmt.bufPrint(&path_buf, "{s}.txt", .{name});
        const err2 = unbundle.pathHasUnbundleErr(path_with_ext);
        try testing.expect(err2 != null);
        try testing.expectEqual(unbundle.PathValidationReason.windows_reserved_name, err2.?.reason);
    }
}

test "pathHasUnbundleErr - backslash handling" {
    const builtin = @import("builtin");
    // Components end at either separator on every host, so `..` and `.`
    // cannot hide behind a backslash.
    const attacks = [_]struct { path: []const u8, reason: unbundle.PathValidationReason }{
        .{ .path = "..\\x", .reason = .path_traversal },
        .{ .path = "a\\..\\..\\x", .reason = .path_traversal },
        .{ .path = "a\\.\\x", .reason = .current_directory_reference },
        .{ .path = "a/..\\x", .reason = .path_traversal },
    };
    for (attacks) |attack| {
        const err = unbundle.pathHasUnbundleErr(attack.path).?;
        try testing.expectEqual(attack.reason, err.reason);
    }

    const ordinary = unbundle.pathHasUnbundleErr("path\\with\\backslash");
    if (builtin.os.tag == .windows) {
        try testing.expect(ordinary == null);
    } else {
        try testing.expect(ordinary.?.reason == .contained_backslash_on_unix);
    }
}

test "DirExtractWriter rejects traversal before creating a file or directory" {
    const io = testing.io;
    var tmp = testing.tmpDir(.{});
    defer tmp.cleanup();

    var writer = unbundle.DirExtractWriter.init(tmp.dir, io, testing.allocator);
    defer writer.deinit();
    try testing.expectError(error.FileCreateFailed, writer.extractWriter().createFile("../outside.txt"));
    try testing.expectError(error.DirectoryCreateFailed, writer.extractWriter().makeDir("../outside"));
    try testing.expectError(error.FileCreateFailed, writer.extractWriter().createFile("..\\outside.txt"));
}

test "DirExtractWriter does not follow links outside its root" {
    if (@import("builtin").os.tag == .windows) return;
    const io = testing.io;
    var tmp = testing.tmpDir(.{});
    defer tmp.cleanup();

    try tmp.dir.createDirPath(io, "extract");
    try tmp.dir.createDirPath(io, "outside");
    const outside_file = try tmp.dir.createFile(io, "outside/secret.txt", .{});
    try outside_file.writeStreamingAll(io, "unchanged");
    outside_file.close(io);

    var extract_dir = try tmp.dir.openDir(io, "extract", .{});
    defer extract_dir.close(io);
    try extract_dir.symLink(io, "../outside", "linked_dir", .{ .is_directory = true });
    try extract_dir.symLink(io, "../outside/secret.txt", "linked_file", .{});

    var writer = unbundle.DirExtractWriter.init(extract_dir, io, testing.allocator);
    defer writer.deinit();
    try testing.expectError(error.DirectoryCreateFailed, writer.extractWriter().makeDir("linked_dir/nested"));
    try testing.expectError(error.FileCreateFailed, writer.extractWriter().createFile("linked_dir/new.txt"));
    try testing.expectError(error.FileCreateFailed, writer.extractWriter().createFile("linked_file"));

    const content = try tmp.dir.readFileAlloc(io, "outside/secret.txt", testing.allocator, .limited(100));
    defer testing.allocator.free(content);
    try testing.expectEqualStrings("unchanged", content);
}

test "pathHasUnbundleErr - traversal behind a backslash separator" {
    // Windows treats a backslash as a separator, so extraction there would
    // follow these components out of the destination directory.
    for ([_][]const u8{ "foo\\..\\..\\evil.txt", "..\\evil.txt", "foo/bar\\.." }) |path| {
        const err = unbundle.pathHasUnbundleErr(path);
        try testing.expect(err != null);
        try testing.expect(err.?.reason == .path_traversal);
    }
}

test "validateBase58Hash - valid and invalid hashes" {
    // Generate a real hash and encode it
    const data = "test data";
    var hasher = std.crypto.hash.Blake3.init(.{});
    hasher.update(data);
    var hash: [32]u8 = undefined;
    hasher.final(&hash);

    var base58_buf: [44]u8 = undefined;
    const base58_hash = base58.encode(hash, &base58_buf);

    // Valid base58 hash should decode correctly
    const decoded = try unbundle.validateBase58Hash(base58_hash);
    try testing.expect(decoded != null);
    try testing.expectEqualSlices(u8, &hash, &decoded.?);

    // Invalid base58 should return null
    const invalid1 = try unbundle.validateBase58Hash("not-valid-base58!@#");
    try testing.expect(invalid1 == null);

    // Short strings should return null (less than typical hash length)
    // "abc" is only 3 characters, but base58 decode might succeed with garbage
    // We need to check for minimum expected length for a 32-byte hash
    const invalid2 = try unbundle.validateBase58Hash("abc");
    try testing.expect(invalid2 == null);

    // Empty string should return null
    const invalid3 = try unbundle.validateBase58Hash("");
    try testing.expect(invalid3 == null);
}

test "BufferExtractWriter - basic functionality" {
    // The testing allocator checks every free and reports leaks, which pins
    // the writer's ownership of file contents and path keys.
    var writer = unbundle.BufferExtractWriter.init(testing.allocator);
    defer writer.deinit();

    // Create a file
    const file_writer = try writer.extractWriter().createFile("test.txt");
    try file_writer.writeAll("Hello, World!");
    try writer.extractWriter().finishFile();

    // Create a directory (should be no-op for buffer writer)
    try writer.extractWriter().makeDir("test_dir");

    // Create another file in a subdirectory
    const file_writer2 = try writer.extractWriter().createFile("subdir/test2.txt");
    try file_writer2.writeAll("Second file");
    try writer.extractWriter().finishFile();

    // Verify files were stored
    try testing.expectEqual(@as(usize, 2), writer.files.count());

    // Check first file
    const file1 = writer.files.get("test.txt");
    try testing.expect(file1 != null);
    try testing.expectEqualStrings("Hello, World!", file1.?.items);

    // Check second file
    const file2 = writer.files.get("subdir/test2.txt");
    try testing.expect(file2 != null);
    try testing.expectEqualStrings("Second file", file2.?.items);
}

test "DirExtractWriter - basic functionality" {
    const io = testing.io;

    // Create temp directory for extraction
    var tmp = testing.tmpDir(.{});
    defer tmp.cleanup();

    var writer = unbundle.DirExtractWriter.init(tmp.dir, io, testing.allocator);
    defer writer.deinit();

    // Create a directory
    try writer.extractWriter().makeDir("test_dir");

    // Verify directory was created
    var test_dir = try tmp.dir.openDir(io, "test_dir", .{});
    test_dir.close(io);

    // Create a file
    const file_writer = try writer.extractWriter().createFile("test.txt");
    try file_writer.writeAll("Test content");
    try writer.extractWriter().finishFile();

    // Verify file was created
    const content = try tmp.dir.readFileAlloc(io, "test.txt", testing.allocator, .limited(1024));
    defer testing.allocator.free(content);
    try testing.expectEqualStrings("Test content", content);

    const replacement_writer = try writer.extractWriter().createFile("test.txt");
    try replacement_writer.writeAll("New");
    try writer.extractWriter().finishFile();
    const replaced = try tmp.dir.readFileAlloc(io, "test.txt", testing.allocator, .limited(1024));
    defer testing.allocator.free(replaced);
    try testing.expectEqualStrings("New", replaced);

    // Create a file in a subdirectory (should create parent dirs)
    const file_writer2 = try writer.extractWriter().createFile("deep/nested/file.txt");
    try file_writer2.writeAll("Nested content");
    try writer.extractWriter().finishFile();

    // Verify nested file was created
    const nested_content = try tmp.dir.readFileAlloc(io, "deep/nested/file.txt", testing.allocator, .limited(1024));
    defer testing.allocator.free(nested_content);
    try testing.expectEqualStrings("Nested content", nested_content);
}

test "unbundle filename validation" {
    const io = testing.io;
    // Use a dummy reader and directory that won't actually be used
    const dummy_data = "";
    var stream_reader = std.Io.Reader.fixed(dummy_data);
    var tmp = testing.tmpDir(.{});
    defer tmp.cleanup();

    // Test with invalid filename (no .tar.zst extension)
    try testing.expectError(error.InvalidFilename, unbundle.unbundle(testing.allocator, &stream_reader, tmp.dir, io, "invalid.txt", null, .{}));

    // Test with invalid base58 hash (create a new reader)
    var stream_reader2 = std.Io.Reader.fixed(dummy_data);
    try testing.expectError(error.InvalidFilename, unbundle.unbundle(testing.allocator, &stream_reader2, tmp.dir, io, "not-valid-base58!@#.tar.zst", null, .{}));

    // Test with empty hash (create a new reader)
    var stream_reader3 = std.Io.Reader.fixed(dummy_data);
    try testing.expectError(error.InvalidFilename, unbundle.unbundle(testing.allocator, &stream_reader3, tmp.dir, io, ".tar.zst", null, .{}));
}

test "pathHasUnbundleErr - long paths" {
    var long_path: [300]u8 = undefined;
    @memset(&long_path, 'a');

    const err = unbundle.pathHasUnbundleErr(&long_path);
    try testing.expect(err != null);
    try testing.expect(err.?.reason == .path_too_long);
}

test "pathHasUnbundleErr - empty path" {
    const err = unbundle.pathHasUnbundleErr("");
    try testing.expect(err != null);
    try testing.expect(err.?.reason == .empty_path);
}

test "pathHasUnbundleErr - Windows drive letters" {
    const paths = [_][]const u8{
        "C:/file.txt",
        "D:\\file.txt",
        "Z:file.txt",
    };

    for (paths) |path| {
        const err = unbundle.pathHasUnbundleErr(path);
        try testing.expect(err != null);
        try testing.expect(err.?.reason == .absolute_path);
    }
}

test "pathHasUnbundleErr - special characters in filenames" {
    // Test null byte
    const err1 = unbundle.pathHasUnbundleErr("file\x00name.txt");
    try testing.expect(err1 != null);
    try testing.expect(err1.?.reason == .windows_reserved_char);
    try testing.expectEqual(@as(u8, 0), err1.?.reason.windows_reserved_char);

    // Test various control characters are allowed (except null)
    try testing.expect(unbundle.pathHasUnbundleErr("file\x01name.txt") == null);
    try testing.expect(unbundle.pathHasUnbundleErr("file\x1fname.txt") == null);
}

test "validateBase58Hash - edge cases" {
    // Exactly 32 characters (minimum valid)
    const short_valid = "21111111111111111111111111111111";
    const result1 = try unbundle.validateBase58Hash(short_valid);
    try testing.expect(result1 != null);

    // 31 characters (too short)
    const too_short = "1111111111111111111111111111111";
    const result2 = try unbundle.validateBase58Hash(too_short);
    try testing.expect(result2 == null);

    // 45 characters (too long)
    const too_long = "211111111111111111111111111111111111111111111";
    const result3 = try unbundle.validateBase58Hash(too_long);
    try testing.expect(result3 == null);

    // A leading '1' (zero digit) is not how the hash is spelled, so the same
    // hash cannot be named a second way.
    const non_canonical = "1" ++ "21111111111111111111111111111111";
    const result4 = try unbundle.validateBase58Hash(non_canonical);
    try testing.expect(result4 == null);
}

test "BufferExtractWriter - overwrite existing file" {
    // The testing allocator checks every free and reports leaks, which pins
    // the writer's ownership of file contents and path keys.
    var writer = unbundle.BufferExtractWriter.init(testing.allocator);
    defer writer.deinit();

    // Create a file with initial content
    const file_writer1 = try writer.extractWriter().createFile("test.txt");
    try file_writer1.writeAll("Initial content");
    try writer.extractWriter().finishFile();

    // Overwrite the same file
    const file_writer2 = try writer.extractWriter().createFile("test.txt");
    try file_writer2.writeAll("New content");
    try writer.extractWriter().finishFile();

    // Verify it was overwritten
    const file = writer.files.get("test.txt");
    try testing.expect(file != null);
    try testing.expectEqualStrings("New content", file.?.items);
}

const download = @import("download.zig");

test "download URL validation parses optional version component" {
    const expected_hash = "4ZGqXJtqH5n9wMmQ7nPQTU8zgHBNfZ3kcVnNcL3hKqXf";

    {
        const url = "https://example.com/packages/1.2.3/4ZGqXJtqH5n9wMmQ7nPQTU8zgHBNfZ3kcVnNcL3hKqXf.tar.zst";
        const parsed = try download.validateUrl(url);

        try testing.expectEqualStrings(expected_hash, parsed.hash);
        try testing.expectEqual(@as(u32, 1), parsed.version.major);
        try testing.expectEqual(@as(u32, 2), parsed.version.minor);
        try testing.expectEqual(@as(u32, 3), parsed.version.patch);
        try testing.expect(parsed.version.isPresent());
        try testing.expectEqualStrings("example.com/packages", parsed.urlIdPrefix(url));
        try testing.expectEqualStrings("", parsed.urlIdSuffix(url));
    }

    {
        const url = "https://example.com/packages/4ZGqXJtqH5n9wMmQ7nPQTU8zgHBNfZ3kcVnNcL3hKqXf.tar.zst";
        const parsed = try download.validateUrl(url);

        try testing.expectEqualStrings(expected_hash, parsed.hash);
        try testing.expectEqual(download.Version.none, parsed.version);
        try testing.expect(!parsed.version.isPresent());
        try testing.expectEqualStrings("example.com/packages", parsed.urlIdPrefix(url));
        try testing.expectEqualStrings("", parsed.urlIdSuffix(url));
    }
}

test "download URL validation ignores non-version number sequences" {
    const expected_hash = "4ZGqXJtqH5n9wMmQ7nPQTU8zgHBNfZ3kcVnNcL3hKqXf";
    const urls = [_][]const u8{
        "https://example.com/packages/1.2/4ZGqXJtqH5n9wMmQ7nPQTU8zgHBNfZ3kcVnNcL3hKqXf.tar.zst",
        "https://example.com/packages/1.2.3.4/4ZGqXJtqH5n9wMmQ7nPQTU8zgHBNfZ3kcVnNcL3hKqXf.tar.zst",
        "https://example.com/packages/1.2.x/4ZGqXJtqH5n9wMmQ7nPQTU8zgHBNfZ3kcVnNcL3hKqXf.tar.zst",
        "https://example.com/packages/1.2.4294967296/4ZGqXJtqH5n9wMmQ7nPQTU8zgHBNfZ3kcVnNcL3hKqXf.tar.zst",
    };

    for (urls) |url| {
        const parsed = try download.validateUrl(url);

        try testing.expectEqualStrings(expected_hash, parsed.hash);
        try testing.expectEqual(download.Version.none, parsed.version);
        try testing.expect(!parsed.version.isPresent());
        try testing.expectEqualStrings(url[8 .. url.len - "/4ZGqXJtqH5n9wMmQ7nPQTU8zgHBNfZ3kcVnNcL3hKqXf.tar.zst".len], parsed.urlIdPrefix(url));
        try testing.expectEqualStrings("", parsed.urlIdSuffix(url));
    }
}

test "download URL validation finds versions embedded in a path segment" {
    const cases = [_]struct { url: []const u8, prefix: []const u8 }{
        .{
            .url = "https://example.com/packages/v1.2.3/4ZGqXJtqH5n9wMmQ7nPQTU8zgHBNfZ3kcVnNcL3hKqXf.tar.zst",
            .prefix = "example.com/packages/v",
        },
        .{
            .url = "https://example.com/packages/-1.2.3/4ZGqXJtqH5n9wMmQ7nPQTU8zgHBNfZ3kcVnNcL3hKqXf.tar.zst",
            .prefix = "example.com/packages/-",
        },
    };

    for (cases) |case| {
        const parsed = try download.validateUrl(case.url);

        try testing.expectEqual(download.Version{ .major = 1, .minor = 2, .patch = 3 }, parsed.version);
        try testing.expectEqualStrings(case.prefix, parsed.urlIdPrefix(case.url));
        try testing.expectEqualStrings("", parsed.urlIdSuffix(case.url));
    }
}

test "download URL validation rejects non-allowlisted URLs via the shared gate" {
    // Plain http to a non-loopback host is rejected by base.url.isSafeUrl
    // before any parsing happens.
    const rejected = [_][]const u8{
        "http://example.com/packages/4ZGqXJtqH5n9wMmQ7nPQTU8zgHBNfZ3kcVnNcL3hKqXf.tar.zst",
        "http://192.168.1.100/packages/4ZGqXJtqH5n9wMmQ7nPQTU8zgHBNfZ3kcVnNcL3hKqXf.tar.zst",
        "ftp://example.com/packages/4ZGqXJtqH5n9wMmQ7nPQTU8zgHBNfZ3kcVnNcL3hKqXf.tar.zst",
        "http://localhost:80@example.com/packages/4ZGqXJtqH5n9wMmQ7nPQTU8zgHBNfZ3kcVnNcL3hKqXf.tar.zst",
        "https://[::1]/packages/4ZGqXJtqH5n9wMmQ7nPQTU8zgHBNfZ3kcVnNcL3hKqXf.tar.zst",
        "./relative/path",
    };
    for (rejected) |url| {
        try testing.expectError(download.DownloadError.InvalidUrl, download.validateUrl(url));
    }

    // Loopback http hosts remain allowed through the same gate.
    const accepted = try download.validateUrl("http://127.0.0.1:8000/packages/4ZGqXJtqH5n9wMmQ7nPQTU8zgHBNfZ3kcVnNcL3hKqXf.tar.zst");
    try testing.expectEqualStrings("4ZGqXJtqH5n9wMmQ7nPQTU8zgHBNfZ3kcVnNcL3hKqXf", accepted.hash);
}

test "download URL validation rejects the reserved 0.0.0 version" {
    try testing.expectError(
        download.DownloadError.InvalidVersion,
        download.validateUrl("https://example.com/packages/0.0.0/4ZGqXJtqH5n9wMmQ7nPQTU8zgHBNfZ3kcVnNcL3hKqXf.tar.zst"),
    );
}

test "download URL validation accepts 0.x versions" {
    const cases = [_]struct { url: []const u8, version: download.Version }{
        .{
            .url = "https://example.com/packages/0.0.1/4ZGqXJtqH5n9wMmQ7nPQTU8zgHBNfZ3kcVnNcL3hKqXf.tar.zst",
            .version = .{ .major = 0, .minor = 0, .patch = 1 },
        },
        .{
            .url = "https://example.com/packages/0.9.9/4ZGqXJtqH5n9wMmQ7nPQTU8zgHBNfZ3kcVnNcL3hKqXf.tar.zst",
            .version = .{ .major = 0, .minor = 9, .patch = 9 },
        },
        .{
            .url = "https://example.com/packages/0.20.0/4ZGqXJtqH5n9wMmQ7nPQTU8zgHBNfZ3kcVnNcL3hKqXf.tar.zst",
            .version = .{ .major = 0, .minor = 20, .patch = 0 },
        },
    };

    for (cases) |case| {
        const parsed = try download.validateUrl(case.url);
        try testing.expectEqual(case.version, parsed.version);
        try testing.expectEqualStrings("example.com/packages", parsed.urlIdPrefix(case.url));
    }
}

test "downloadAndExtract with bad archive returns error without crash" {
    const io = testing.io;

    // Regression test: a bad downloaded archive should return an error, not
    // crash due to double-close of the temporary file handle.
    var allocator: std.mem.Allocator = testing.allocator;
    var tmp = testing.tmpDir(.{});
    defer tmp.cleanup();

    const tmp_path = try tmp.dir.realPathFileAlloc(io, ".", allocator);
    defer allocator.free(tmp_path);

    const loopback = try std.Io.net.IpAddress.parse("127.0.0.1", 0);
    var server = try loopback.listen(io, .{ .reuse_address = true });
    defer server.deinit(io);

    const port = server.socket.address.getPort();

    const ServerContext = struct {
        server: *std.Io.net.Server,
        response_sent: std.Io.Semaphore = .{},

        const ThreadError = std.Io.net.Server.AcceptError || std.Io.net.Stream.Reader.Error || std.Io.net.Stream.Writer.Error || std.Io.Writer.Error || error{Unexpected};

        fn run(ctx: *@This()) void {
            const thread_io = testing.io;
            ctx.runImpl() catch {
                ctx.response_sent.post(thread_io);
            };
        }

        fn runImpl(ctx: *@This()) ThreadError!void {
            const thread_io = testing.io;

            const stream = ctx.server.accept(thread_io) catch return;
            defer stream.close(thread_io);

            var request_buf: [1024]u8 = undefined;
            var recv_buffer: [512]u8 = undefined;
            var reader = stream.reader(thread_io, &recv_buffer);
            var slices = [_][]u8{request_buf[0..]};
            _ = std.Io.Reader.readVec(&reader.interface, &slices) catch |err| switch (err) {
                error.EndOfStream => 0,
                error.ReadFailed => return reader.err orelse error.Unexpected,
            };

            const body = "not a roc bundle";
            var write_buf: [256]u8 = undefined;
            var writer = stream.writer(thread_io, &write_buf);
            try writer.interface.print(
                "HTTP/1.1 200 OK\r\n" ++
                    "Content-Length: {d}\r\n" ++
                    "Connection: close\r\n" ++
                    "\r\n" ++
                    "{s}",
                .{ body.len, body },
            );
            try writer.interface.flush();
            ctx.response_sent.post(thread_io);
        }
    };

    var server_ctx = ServerContext{ .server = &server };
    const server_thread = try std.Thread.spawn(.{}, ServerContext.run, .{&server_ctx});
    defer server_thread.join();

    const url = try std.fmt.allocPrint(
        allocator,
        "http://127.0.0.1:{d}/6jk5DfVBwdRs9C5PwuFbvxNvFKAGcu5FHtK2cWsmqfSV.tar.zst",
        .{port},
    );
    defer allocator.free(url);

    const result = download.downloadAndExtract(
        &allocator,
        io,
        url,
        tmp_path,
        .{},
    );

    try testing.expectError(download.DownloadError.InvalidTarHeader, result);
    try server_ctx.response_sent.wait(io);
}

test "download rejects a redirect to non-loopback HTTP before connecting" {
    const io = testing.io;
    var allocator = testing.allocator;
    var tmp = testing.tmpDir(.{});
    defer tmp.cleanup();
    const path = try tmp.dir.realPathFileAlloc(io, ".", allocator);
    defer allocator.free(path);

    const loopback = try std.Io.net.IpAddress.parse("127.0.0.1", 0);
    var server = try loopback.listen(io, .{ .reuse_address = true });
    defer server.deinit(io);

    const Server = struct {
        server: *std.Io.net.Server,
        fn run(self: *@This()) void {
            const thread_io = testing.io;
            const stream = self.server.accept(thread_io) catch return;
            defer stream.close(thread_io);
            var read_buffer: [1024]u8 = undefined;
            var reader = stream.reader(thread_io, &read_buffer);
            var request_buffer: [1024]u8 = undefined;
            var slices = [_][]u8{&request_buffer};
            _ = std.Io.Reader.readVec(&reader.interface, &slices) catch return;
            var write_buffer: [512]u8 = undefined;
            var writer = stream.writer(thread_io, &write_buffer);
            writer.interface.writeAll("HTTP/1.1 302 Found\r\nLocation: http://example.com/6jk5DfVBwdRs9C5PwuFbvxNvFKAGcu5FHtK2cWsmqfSV.tar.zst\r\nContent-Length: 0\r\nConnection: close\r\n\r\n") catch return;
            writer.interface.flush() catch return;
        }
    };
    var context = Server{ .server = &server };
    const thread = try std.Thread.spawn(.{}, Server.run, .{&context});
    defer thread.join();

    const url = try std.fmt.allocPrint(allocator, "http://127.0.0.1:{d}/6jk5DfVBwdRs9C5PwuFbvxNvFKAGcu5FHtK2cWsmqfSV.tar.zst", .{server.socket.address.getPort()});
    defer allocator.free(url);
    try testing.expectError(error.InvalidUrl, download.downloadAndExtract(&allocator, io, url, path, .{}));
}

test "download follows a validated loopback redirect" {
    const io = testing.io;
    var allocator = testing.allocator;
    var tmp = testing.tmpDir(.{});
    defer tmp.cleanup();
    const path = try tmp.dir.realPathFileAlloc(io, ".", allocator);
    defer allocator.free(path);

    const loopback = try std.Io.net.IpAddress.parse("127.0.0.1", 0);
    var server = try loopback.listen(io, .{ .reuse_address = true });
    defer server.deinit(io);

    const Server = struct {
        server: *std.Io.net.Server,
        port: u16,
        fn run(self: *@This()) void {
            const thread_io = testing.io;
            for (0..2) |hop| {
                const stream = self.server.accept(thread_io) catch return;
                defer stream.close(thread_io);
                var read_buffer: [1024]u8 = undefined;
                var reader = stream.reader(thread_io, &read_buffer);
                var request_buffer: [1024]u8 = undefined;
                var slices = [_][]u8{&request_buffer};
                _ = std.Io.Reader.readVec(&reader.interface, &slices) catch return;
                var write_buffer: [512]u8 = undefined;
                var writer = stream.writer(thread_io, &write_buffer);
                if (hop == 0) {
                    writer.interface.print("HTTP/1.1 302 Found\r\nLocation: http://127.0.0.1:{d}/next/6jk5DfVBwdRs9C5PwuFbvxNvFKAGcu5FHtK2cWsmqfSV.tar.zst\r\nContent-Length: 0\r\nConnection: close\r\n\r\n", .{self.port}) catch return;
                } else {
                    writer.interface.writeAll("HTTP/1.1 200 OK\r\nContent-Length: 16\r\nConnection: close\r\n\r\nnot a roc bundle") catch return;
                }
                writer.interface.flush() catch return;
            }
        }
    };
    var context = Server{ .server = &server, .port = server.socket.address.getPort() };
    const thread = try std.Thread.spawn(.{}, Server.run, .{&context});
    defer thread.join();

    const url = try std.fmt.allocPrint(allocator, "http://127.0.0.1:{d}/6jk5DfVBwdRs9C5PwuFbvxNvFKAGcu5FHtK2cWsmqfSV.tar.zst", .{context.port});
    defer allocator.free(url);
    try testing.expectError(error.InvalidTarHeader, download.downloadAndExtract(&allocator, io, url, path, .{}));
}

test "download fetches an http://[::1] URL from an IPv6 loopback server" {
    // repro for https://github.com/roc-lang/roc/issues/12158
    // `src/base/url.zig` allows `http://[::1]:<port>/...`, so the request must
    // reach the server and the downloaded body must be handed to extraction
    // (which rejects it as not a bundle) instead of failing as an HTTP error.
    const io = testing.io;
    var allocator = testing.allocator;
    var tmp = testing.tmpDir(.{});
    defer tmp.cleanup();
    const path = try tmp.dir.realPathFileAlloc(io, ".", allocator);
    defer allocator.free(path);

    const loopback = try std.Io.net.IpAddress.parse("::1", 0);
    var server = try loopback.listen(io, .{ .reuse_address = true });
    defer server.deinit(io);

    const Server = struct {
        server: *std.Io.net.Server,
        fn run(self: *@This()) void {
            const thread_io = testing.io;
            const stream = self.server.accept(thread_io) catch return;
            defer stream.close(thread_io);
            var read_buffer: [1024]u8 = undefined;
            var reader = stream.reader(thread_io, &read_buffer);
            var request_buffer: [1024]u8 = undefined;
            var slices = [_][]u8{&request_buffer};
            _ = std.Io.Reader.readVec(&reader.interface, &slices) catch return;
            var write_buffer: [512]u8 = undefined;
            var writer = stream.writer(thread_io, &write_buffer);
            writer.interface.writeAll("HTTP/1.1 200 OK\r\nContent-Length: 16\r\nConnection: close\r\n\r\nnot a roc bundle") catch return;
            writer.interface.flush() catch return;
        }
    };
    var context = Server{ .server = &server };
    const thread = try std.Thread.spawn(.{}, Server.run, .{&context});
    defer {
        // Unblock `accept` if the client never connected, so the join cannot hang.
        if (std.Io.net.IpAddress.parse("::1", server.socket.address.getPort())) |address| {
            if (address.connect(io, .{ .mode = .stream })) |stream| stream.close(io) else |_| {}
        } else |_| {}
        thread.join();
    }

    const url = try std.fmt.allocPrint(allocator, "http://[::1]:{d}/6jk5DfVBwdRs9C5PwuFbvxNvFKAGcu5FHtK2cWsmqfSV.tar.zst", .{server.socket.address.getPort()});
    defer allocator.free(url);
    try testing.expectError(error.InvalidTarHeader, download.downloadAndExtract(&allocator, io, url, path, .{}));
}

test "download fetches an http://localhost URL over the family localhost resolves to, with one Host header" {
    const io = testing.io;
    var allocator = testing.allocator;
    var tmp = testing.tmpDir(.{});
    defer tmp.cleanup();
    const path = try tmp.dir.realPathFileAlloc(io, ".", allocator);
    defer allocator.free(path);

    const loopback: std.Io.net.IpAddress = switch (try @import("localhost.zig").resolveLoopback()) {
        .ip4 => .{ .ip4 = .loopback(0) },
        .ip6 => .{ .ip6 = .loopback(0) },
    };
    var server = try loopback.listen(io, .{ .reuse_address = true });
    defer server.deinit(io);

    const Server = struct {
        server: *std.Io.net.Server,
        request: [1024]u8 = undefined,
        request_len: usize = 0,
        fn run(self: *@This()) void {
            const thread_io = testing.io;
            const stream = self.server.accept(thread_io) catch return;
            defer stream.close(thread_io);
            var read_buffer: [1024]u8 = undefined;
            var reader = stream.reader(thread_io, &read_buffer);
            while (std.mem.find(u8, self.request[0..self.request_len], "\r\n\r\n") == null) {
                var slices = [_][]u8{self.request[self.request_len..]};
                self.request_len += std.Io.Reader.readVec(&reader.interface, &slices) catch return;
            }
            var write_buffer: [512]u8 = undefined;
            var writer = stream.writer(thread_io, &write_buffer);
            writer.interface.writeAll("HTTP/1.1 200 OK\r\nContent-Length: 16\r\nConnection: close\r\n\r\nnot a roc bundle") catch return;
            writer.interface.flush() catch return;
        }
    };
    const port = server.socket.address.getPort();
    var context = Server{ .server = &server };
    const thread = try std.Thread.spawn(.{}, Server.run, .{&context});
    var joined = false;
    defer if (!joined) {
        // Unblock `accept` if the client never connected, so the join cannot hang.
        if (server.socket.address.connect(io, .{ .mode = .stream })) |stream| stream.close(io) else |_| {}
        thread.join();
    };

    const url = try std.fmt.allocPrint(allocator, "http://localhost:{d}/6jk5DfVBwdRs9C5PwuFbvxNvFKAGcu5FHtK2cWsmqfSV.tar.zst", .{port});
    defer allocator.free(url);
    try testing.expectError(error.InvalidTarHeader, download.downloadAndExtract(&allocator, io, url, path, .{}));
    thread.join();
    joined = true;

    const host_header = try std.fmt.allocPrint(allocator, "\r\nhost: localhost:{d}\r\n", .{port});
    defer allocator.free(host_header);
    var lowered: [1024]u8 = undefined;
    const request = std.ascii.lowerString(&lowered, context.request[0..context.request_len]);
    try testing.expectEqual(@as(usize, 1), std.mem.count(u8, request, "\r\nhost:"));
    try testing.expect(std.mem.find(u8, request, host_header) != null);
}

test "download routes plain HTTP to an exact loopback address and HTTPS by host" {
    const route = struct {
        fn of(url: []const u8) (std.Uri.ParseError || download.DownloadError)!download.Route {
            return download.routeFor(try std.Uri.parse(url));
        }
    }.of;

    try testing.expectEqual(download.Route{ .loopback_http = .{ .ip4 = .loopback(8000) } }, try route("http://127.0.0.1:8000/x.tar.zst"));
    try testing.expectEqual(download.Route{ .loopback_http = .{ .ip6 = .loopback(80) } }, try route("http://[::1]/x.tar.zst"));
    const localhost_route = try route("http://localhost:8000/x.tar.zst");
    if (localhost_route != .loopback_http) return error.TestUnexpectedResult;
    try testing.expectEqual(@as(u16, 8000), localhost_route.loopback_http.getPort());

    // HTTPS to this machine is never proxied; its host is left as written so
    // TLS checks the certificate against it.
    try testing.expectEqual(download.Route.loopback_https, try route("https://localhost:8443/x.tar.zst"));
    try testing.expectEqual(download.Route.loopback_https, try route("https://127.0.0.1/x.tar.zst"));
    // Host names ignore letter case, so every spelling of localhost routes alike.
    try testing.expectEqual(download.Route.loopback_https, try route("https://LocalHost:8443/x.tar.zst"));
    try testing.expectEqual(download.Route.remote_https, try route("https://example.com/x.tar.zst"));
}

test "download writes a loopback request whose only Host header is the URL authority" {
    var buffer: [256]u8 = undefined;
    var writer: std.Io.Writer = .fixed(&buffer);
    try download.writeLoopbackRequest(&writer, try std.Uri.parse("http://[::1]:8000/a/b.tar.zst?x=1#frag"));
    try testing.expectEqualStrings(
        "GET /a/b.tar.zst?x=1 HTTP/1.1\r\n" ++
            "host: [::1]:8000\r\n" ++
            "connection: close\r\n" ++
            "accept-encoding: identity\r\n" ++
            "\r\n",
        writer.buffered(),
    );
}

// repro for https://github.com/roc-lang/roc/issues/13452
// A redirect from a remote HTTPS package URL must not downgrade to plain HTTP
// or move to a loopback host, while loopback-to-loopback redirects stay allowed.
test "issue 13452: redirects from remote HTTPS cannot downgrade or reach loopback" {
    var arena = std.heap.ArenaAllocator.init(testing.allocator);
    defer arena.deinit();
    const a = arena.allocator();
    const remote = try std.Uri.parse("https://example.com/pkg/6jk5DfVBwdRs9C5PwuFbvxNvFKAGcu5FHtK2cWsmqfSV.tar.zst");

    const rejected = [_][]const u8{
        "http://127.0.0.1:8080/6jk5DfVBwdRs9C5PwuFbvxNvFKAGcu5FHtK2cWsmqfSV.tar.zst",
        "http://localhost:8080/6jk5DfVBwdRs9C5PwuFbvxNvFKAGcu5FHtK2cWsmqfSV.tar.zst",
        "http://[::1]:8080/6jk5DfVBwdRs9C5PwuFbvxNvFKAGcu5FHtK2cWsmqfSV.tar.zst",
        "https://127.0.0.1:8443/6jk5DfVBwdRs9C5PwuFbvxNvFKAGcu5FHtK2cWsmqfSV.tar.zst",
        "https://localhost:8443/6jk5DfVBwdRs9C5PwuFbvxNvFKAGcu5FHtK2cWsmqfSV.tar.zst",
        "http://127.0.0.1:8080/admin/delete?all=1#/6jk5DfVBwdRs9C5PwuFbvxNvFKAGcu5FHtK2cWsmqfSV.tar.zst",
        // Other spellings of this machine: host names ignore case and a
        // trailing dot, all of 127.0.0.0/8 is loopback, 0.0.0.0 connects
        // locally, and a client decodes a percent-encoded host.
        "https://LOCALHOST:8443/6jk5DfVBwdRs9C5PwuFbvxNvFKAGcu5FHtK2cWsmqfSV.tar.zst",
        "https://localhost.:8443/6jk5DfVBwdRs9C5PwuFbvxNvFKAGcu5FHtK2cWsmqfSV.tar.zst",
        "https://127.0.0.2:8443/6jk5DfVBwdRs9C5PwuFbvxNvFKAGcu5FHtK2cWsmqfSV.tar.zst",
        "https://0.0.0.0:8443/6jk5DfVBwdRs9C5PwuFbvxNvFKAGcu5FHtK2cWsmqfSV.tar.zst",
        "https://%6Cocalhost:8443/6jk5DfVBwdRs9C5PwuFbvxNvFKAGcu5FHtK2cWsmqfSV.tar.zst",
    };
    for (rejected) |location| {
        if (download.resolveRedirect(a, remote, location)) |_| {
            std.debug.print("redirect from remote HTTPS to {s} was accepted\n", .{location});
            return error.TestUnexpectedResult;
        } else |err| try testing.expectEqual(error.InvalidUrl, err);
    }

    // Remote-to-remote HTTPS redirects (e.g. CDN presigned URLs) stay allowed.
    _ = try download.resolveRedirect(a, remote, "https://cdn.example.com/blob/6jk5DfVBwdRs9C5PwuFbvxNvFKAGcu5FHtK2cWsmqfSV.tar.zst?sig=abc");
    // Loopback-to-loopback redirects stay allowed.
    const local = try std.Uri.parse("http://127.0.0.1:8080/6jk5DfVBwdRs9C5PwuFbvxNvFKAGcu5FHtK2cWsmqfSV.tar.zst");
    _ = try download.resolveRedirect(a, local, "http://127.0.0.1:8080/next/6jk5DfVBwdRs9C5PwuFbvxNvFKAGcu5FHtK2cWsmqfSV.tar.zst");
}

// repro for https://github.com/roc-lang/roc/issues/13452
// A canonical package URL must not carry a `#fragment`: the hash after `#`
// is never sent to the server, so it cannot identify what is downloaded.
test "issue 13452: package URLs with a fragment are rejected" {
    try testing.expectError(error.InvalidUrl, download.validateUrl("https://example.com/other/path#/6jk5DfVBwdRs9C5PwuFbvxNvFKAGcu5FHtK2cWsmqfSV.tar.zst"));
}

// repro for https://github.com/roc-lang/roc/issues/13452
// Control characters, spaces, and non-ASCII bytes cannot appear in a URL that
// may be written verbatim into an HTTP request line.
test "issue 13452: isSafeUrl rejects CR, LF, space, and other bytes outside RFC 3986" {
    const base = @import("base");
    const unsafe = [_][]const u8{
        "http://127.0.0.1:8080/a\r\nX-Injected: 1\r\n/6jk5DfVBwdRs9C5PwuFbvxNvFKAGcu5FHtK2cWsmqfSV.tar.zst",
        "http://127.0.0.1:8080/a\n/6jk5DfVBwdRs9C5PwuFbvxNvFKAGcu5FHtK2cWsmqfSV.tar.zst",
        "http://127.0.0.1:8080/a HTTP/1.1/6jk5DfVBwdRs9C5PwuFbvxNvFKAGcu5FHtK2cWsmqfSV.tar.zst",
        "https://example.com/a\tb/6jk5DfVBwdRs9C5PwuFbvxNvFKAGcu5FHtK2cWsmqfSV.tar.zst",
        "https://example.com/a\x7fb/6jk5DfVBwdRs9C5PwuFbvxNvFKAGcu5FHtK2cWsmqfSV.tar.zst",
        "https://example.com/a\xc3\xa9b/6jk5DfVBwdRs9C5PwuFbvxNvFKAGcu5FHtK2cWsmqfSV.tar.zst",
    };
    for (unsafe) |url| {
        if (base.url.isSafeUrl(url)) {
            std.debug.print("isSafeUrl accepted \"{f}\"\n", .{std.zig.fmtString(url)});
            return error.TestUnexpectedResult;
        }
    }
}

// repro for https://github.com/roc-lang/roc/issues/13452
// The download itself must respect `max_expanded_bytes`: a server streaming a
// body far larger than the limit must not have the whole body accepted.
test "issue 13452: download stops reading a body larger than max_expanded_bytes" {
    const io = testing.io;
    var allocator = testing.allocator;
    var tmp = testing.tmpDir(.{});
    defer tmp.cleanup();
    const path = try tmp.dir.realPathFileAlloc(io, ".", allocator);
    defer allocator.free(path);

    const loopback = try std.Io.net.IpAddress.parse("127.0.0.1", 0);
    var server = try loopback.listen(io, .{ .reuse_address = true });
    defer server.deinit(io);

    const body_len: usize = 64 * 1024 * 1024;
    const Server = struct {
        server: *std.Io.net.Server,
        written: usize = 0,
        fn run(self: *@This()) void {
            const thread_io = testing.io;
            const stream = self.server.accept(thread_io) catch return;
            defer stream.close(thread_io);
            var read_buffer: [1024]u8 = undefined;
            var reader = stream.reader(thread_io, &read_buffer);
            var request_buffer: [1024]u8 = undefined;
            var slices = [_][]u8{&request_buffer};
            _ = std.Io.Reader.readVec(&reader.interface, &slices) catch return;
            var write_buffer: [512]u8 = undefined;
            var writer = stream.writer(thread_io, &write_buffer);
            writer.interface.print("HTTP/1.1 200 OK\r\nContent-Length: {d}\r\nConnection: close\r\n\r\n", .{body_len}) catch return;
            writer.interface.flush() catch return;
            const chunk: [65536]u8 = @splat(0);
            while (self.written < body_len) {
                writer.interface.writeAll(&chunk) catch return;
                writer.interface.flush() catch return;
                self.written += chunk.len;
            }
        }
    };
    var context = Server{ .server = &server };
    const thread = try std.Thread.spawn(.{}, Server.run, .{&context});

    const url = try std.fmt.allocPrint(allocator, "http://127.0.0.1:{d}/6jk5DfVBwdRs9C5PwuFbvxNvFKAGcu5FHtK2cWsmqfSV.tar.zst", .{server.socket.address.getPort()});
    defer allocator.free(url);
    const result = download.downloadAndExtract(&allocator, io, url, path, .{ .max_expanded_bytes = 1024 * 1024 });
    thread.join();
    if (result) |_| return error.TestUnexpectedResult else |_| {}
    if (context.written >= body_len) {
        std.debug.print("download accepted the whole {d}-byte body despite a {d}-byte limit\n", .{ body_len, 1024 * 1024 });
        return error.TestUnexpectedResult;
    }
}

test "unbundleStream rejects frames only a larger window or an older format can decode" {
    const archive = try test_support.archive(testing.allocator, &.{.{ .name = "main.roc", .data = "app [main] {}\n" }});
    defer testing.allocator.free(archive);
    // The archive's frame: a 9-byte header, then its one block.
    const block = archive[9..];

    const Case = struct { header: []const u8, err: ?unbundle.UnbundleError };
    const cases = [_]Case{
        // Windows of 8 MiB and 16 MiB.
        .{ .header = "\x28\xb5\x2f\xfd\x00\x68", .err = null },
        .{ .header = "\x28\xb5\x2f\xfd\x00\x70", .err = error.InvalidTarHeader },
        // The same 8 MiB frame in zstd 0.7's format.
        .{ .header = "\x27\xb5\x2f\xfd\x00\x68", .err = error.InvalidTarHeader },
    };
    for (cases) |case| {
        const frame = try std.mem.concat(testing.allocator, u8, &.{ case.header, block });
        defer testing.allocator.free(frame);
        const hash = test_support.hash(frame);
        var reader = std.Io.Reader.fixed(frame);
        var tmp = testing.tmpDir(.{});
        defer tmp.cleanup();
        var writer = unbundle.DirExtractWriter.init(tmp.dir, testing.io, testing.allocator);
        defer writer.deinit();
        const result = unbundle.unbundleStream(testing.allocator, &reader, writer.extractWriter(), &hash, null, .{});
        if (case.err) |err| try testing.expectError(err, result) else _ = try result;
    }
}

/// The gzip encoding of `data`. The caller owns the returned bytes.
fn gzipBytes(allocator: std.mem.Allocator, data: []const u8) (std.mem.Allocator.Error || std.Io.Writer.Error)![]u8 {
    const flate = std.compress.flate;
    var out: std.Io.Writer.Allocating = try .initCapacity(allocator, 64);
    defer out.deinit();
    const window = try allocator.alloc(u8, flate.max_window_len);
    defer allocator.free(window);
    const compress = try allocator.create(flate.Compress);
    defer allocator.destroy(compress);
    compress.* = try .init(&out.writer, window, .gzip, .default);
    try compress.writer.writeAll(data);
    try compress.finish();
    return out.toOwnedSlice();
}

/// Serves one response with `body`, in its content encoding, to the first
/// connection.
const EncodedServer = struct {
    server: *std.Io.net.Server,
    encoding: []const u8,
    body: []const u8,

    fn run(self: *@This()) void {
        const thread_io = testing.io;
        const stream = self.server.accept(thread_io) catch return;
        defer stream.close(thread_io);
        var read_buffer: [1024]u8 = undefined;
        var reader = stream.reader(thread_io, &read_buffer);
        var request_buffer: [1024]u8 = undefined;
        var slices = [_][]u8{&request_buffer};
        _ = std.Io.Reader.readVec(&reader.interface, &slices) catch return;
        var write_buffer: [512]u8 = undefined;
        var writer = stream.writer(thread_io, &write_buffer);
        writer.interface.print(
            "HTTP/1.1 200 OK\r\nContent-Encoding: {s}\r\nContent-Length: {d}\r\nConnection: close\r\n\r\n",
            .{ self.encoding, self.body.len },
        ) catch return;
        writer.interface.writeAll(self.body) catch return;
        writer.interface.flush() catch return;
    }
};

/// Download `url_name` from a loopback server that answers with `body`
/// gzip-encoded, extracting into `path` under `max_expanded_bytes`.
fn downloadGzipped(path: []const u8, url_name: []const u8, body: []const u8, max_expanded_bytes: u64) download.DownloadError!u64 {
    const encoded = gzipBytes(testing.allocator, body) catch return error.OutOfMemory;
    defer testing.allocator.free(encoded);
    return downloadEncoded(path, url_name, "gzip", encoded, max_expanded_bytes);
}

/// Download `url_name` from a loopback server that answers with `encoded` in
/// `encoding`, extracting into `path` under `max_expanded_bytes`.
fn downloadEncoded(path: []const u8, url_name: []const u8, encoding: []const u8, encoded: []const u8, max_expanded_bytes: u64) download.DownloadError!u64 {
    const io = testing.io;
    var allocator = testing.allocator;

    const loopback = std.Io.net.IpAddress.parse("127.0.0.1", 0) catch unreachable; // a literal IPv4 address always parses
    var server = loopback.listen(io, .{ .reuse_address = true }) catch return error.HttpError;
    defer server.deinit(io);
    var context = EncodedServer{ .server = &server, .encoding = encoding, .body = encoded };
    const thread = std.Thread.spawn(.{}, EncodedServer.run, .{&context}) catch return error.HttpError;
    defer thread.join();

    const url = try std.fmt.allocPrint(allocator, "http://127.0.0.1:{d}/{s}.tar.zst", .{ server.socket.address.getPort(), url_name });
    defer allocator.free(url);
    return download.downloadAndExtract(&allocator, io, url, path, .{ .max_expanded_bytes = max_expanded_bytes });
}

test "download decodes a gzip-encoded bundle within the size limit" {
    var tmp = testing.tmpDir(.{});
    defer tmp.cleanup();
    const path = try tmp.dir.realPathFileAlloc(testing.io, ".", testing.allocator);
    defer testing.allocator.free(path);

    const bundle = try test_support.archive(testing.allocator, &.{.{ .name = "main.roc", .data = "app [main] {}\n" }});
    defer testing.allocator.free(bundle);
    var name_buffer: [44]u8 = undefined;
    _ = try downloadGzipped(path, test_support.hashName(bundle, &name_buffer), bundle, 64 * 1024);

    const extracted = try tmp.dir.readFileAlloc(testing.io, "main.roc", testing.allocator, .unlimited);
    defer testing.allocator.free(extracted);
    try testing.expectEqualStrings("app [main] {}\n", extracted);
}

test "download decodes a zstd-encoded bundle within the size limit" {
    var tmp = testing.tmpDir(.{});
    defer tmp.cleanup();
    const path = try tmp.dir.realPathFileAlloc(testing.io, ".", testing.allocator);
    defer testing.allocator.free(path);

    const bundle = try test_support.archive(testing.allocator, &.{.{ .name = "main.roc", .data = "app [main] {}\n" }});
    defer testing.allocator.free(bundle);
    const encoded = try test_support.zstdFrame(testing.allocator, bundle);
    defer testing.allocator.free(encoded);
    var name_buffer: [44]u8 = undefined;
    _ = try downloadEncoded(path, test_support.hashName(bundle, &name_buffer), "zstd", encoded, 64 * 1024);

    const extracted = try tmp.dir.readFileAlloc(testing.io, "main.roc", testing.allocator, .unlimited);
    defer testing.allocator.free(extracted);
    try testing.expectEqualStrings("app [main] {}\n", extracted);
}

test "download rejects a gzip-encoded body that decodes past the size limit" {
    var tmp = testing.tmpDir(.{});
    defer tmp.cleanup();
    const path = try tmp.dir.realPathFileAlloc(testing.io, ".", testing.allocator);
    defer testing.allocator.free(path);

    // Its encoding, and so its Content-Length, is far under the limit; only
    // the decoded body exceeds it.
    const body = try testing.allocator.alloc(u8, 4 * 1024 * 1024);
    defer testing.allocator.free(body);
    @memset(body, 0);
    try testing.expectError(
        error.ExpandedSizeLimitExceeded,
        downloadGzipped(path, "6jk5DfVBwdRs9C5PwuFbvxNvFKAGcu5FHtK2cWsmqfSV", body, 64 * 1024),
    );
}
