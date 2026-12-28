//! Build-time zero-copy installer for local debug executables on POSIX hosts.
//!
//! Installing a ~1.2-1.8 GB Debug `roc` binary via `Dir.updateFile` copies every
//! byte (including Zig's self-hosted ELF linker section padding) from `.zig-cache`
//! into `zig-out/bin/roc` on every rebuild, costing 7-12 s on Linux ext4 and
//! duplicating over a gigabyte on disk. For `roc-debug`, pointing `zig-out/bin/roc`
//! at the cached build artifact via an atomic symlink takes <1 ms, uses zero extra
//! disk space, works across mount points, and works identically for both one-shot
//! and `-Dincremental --watch` rebuilds.
//!
//! Usage: link_artifact <target_path> <dest_dir> <dest_filename>

const std = @import("std");

/// Creates `dest_dir` if needed and atomically symlinks `<dest_dir>/<dest_filename>`
/// to `target_path`, skipping the filesystem update when the link already matches.
pub fn linkArtifact(
    io: std.Io,
    allocator: std.mem.Allocator,
    target_path: []const u8,
    dest_dir: []const u8,
    dest_filename: []const u8,
) !void {
    const cwd = std.Io.Dir.cwd();
    try cwd.createDirPath(io, dest_dir);

    const dest_path = try std.fs.path.join(allocator, &.{ dest_dir, dest_filename });
    defer allocator.free(dest_path);

    var existing_buf: [std.Io.Dir.max_path_bytes]u8 = undefined;
    if (cwd.readLink(io, dest_path, &existing_buf)) |existing_len| {
        if (std.mem.eql(u8, existing_buf[0..existing_len], target_path)) return;
    } else |err| switch (err) {
        error.FileNotFound, error.NotLink => {},
        else => return err,
    }

    try cwd.symLinkAtomic(io, target_path, dest_path, .{});
}

/// Entry point: `link_artifact <target_path> <dest_dir> <dest_filename>`.
pub fn main(init: std.process.Init) !void {
    const arena = init.arena.allocator();
    const args = try init.minimal.args.toSlice(arena);
    if (args.len != 4) return error.ExpectedTargetDestDirAndFilename;
    try linkArtifact(init.io, arena, args[1], args[2], args[3]);
}

test "linkArtifact creates, preserves, and atomically replaces symlinks and regular files" {
    if (@import("builtin").os.tag == .windows) return error.SkipZigTest;

    const io = std.testing.io;
    const gpa = std.testing.allocator;
    var tmp = std.testing.tmpDir(.{});
    defer tmp.cleanup();

    const tmp_root = try tmp.dir.realPathFileAlloc(io, ".", gpa);
    defer gpa.free(tmp_root);

    const bin_dir = try std.fs.path.join(gpa, &.{ tmp_root, "out", "bin" });
    defer gpa.free(bin_dir);
    const dest_path = try std.fs.path.join(gpa, &.{ bin_dir, "roc" });
    defer gpa.free(dest_path);

    const target_a = try std.fs.path.join(gpa, &.{ tmp_root, "cache_a", "roc" });
    defer gpa.free(target_a);
    const target_b = try std.fs.path.join(gpa, &.{ tmp_root, "cache_b", "roc" });
    defer gpa.free(target_b);

    // 1. Fresh install creates missing parent directories and symlink.
    try linkArtifact(io, gpa, target_a, bin_dir, "roc");
    var buf: [std.Io.Dir.max_path_bytes]u8 = undefined;
    const len1 = try std.Io.Dir.cwd().readLink(io, dest_path, &buf);
    try std.testing.expectEqualStrings(target_a, buf[0..len1]);

    // 2. Idempotent re-link keeps the exact same target.
    try linkArtifact(io, gpa, target_a, bin_dir, "roc");
    const len2 = try std.Io.Dir.cwd().readLink(io, dest_path, &buf);
    try std.testing.expectEqualStrings(target_a, buf[0..len2]);

    // 3. Updating to a new target atomically replaces the symlink.
    try linkArtifact(io, gpa, target_b, bin_dir, "roc");
    const len3 = try std.Io.Dir.cwd().readLink(io, dest_path, &buf);
    try std.testing.expectEqualStrings(target_b, buf[0..len3]);

    // 4. Replacing an existing regular file (e.g. after `zig build roc`) succeeds atomically.
    try std.Io.Dir.cwd().deleteFile(io, dest_path);
    try std.Io.Dir.cwd().writeFile(io, .{ .sub_path = dest_path, .data = "old binary" });
    try linkArtifact(io, gpa, target_a, bin_dir, "roc");
    const len4 = try std.Io.Dir.cwd().readLink(io, dest_path, &buf);
    try std.testing.expectEqualStrings(target_a, buf[0..len4]);
}
