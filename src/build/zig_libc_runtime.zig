//! Build-time copy of the C runtime files Zig links for a target.
//!
//! Test platforms list the C runtime their executables link against: musl's
//! `libc.a` and Zig's `libzigc.a` (the part of the C library Zig builds from
//! its own sources rather than musl's), or glibc's `Scrt1.o`. The pinned Zig
//! builds these files from the libc sources it ships, but no `std.Build` API
//! hands them out, so this tool asks for them the one way Zig offers: it links
//! an empty C program for the target with `--verbose-link` and copies the
//! files the final link line names. Nothing is committed, and a Zig upgrade
//! brings its own files with it.
//!
//! The link line separates its arguments with spaces but does not quote them,
//! so a cache path containing a space cannot be told apart by splitting the
//! line. The files sit in Zig's global cache instead, which `zig env` reports,
//! so a requested file is the text `<global cache>/o/<hex digest>/<name>`,
//! starting the line or after a space and ending at a space or the end of
//! the line. A link line that names a requested file other than exactly once
//! fails the tool, printing the link line, rather than copying a wrong file.
//!
//! Usage: zig_libc_runtime <zig executable> <target triple> <output directory> <file name>...

const std = @import("std");

const hex_digest_len = std.Build.Cache.hex_digest_len;

const MainError = std.process.Args.ToSliceError || std.process.RunError || std.process.CurrentPathAllocError || std.Io.Dir.CreateDirPathError ||
    std.Io.Dir.WriteFileError || std.Io.Dir.CopyFileError || error{
    ExpectedZigTargetOutputAndFiles,
    ZigEnvFailed,
    ParseZon,
    ZigLinkFailed,
    LinkLineMissing,
    RuntimeFileNotNamedOnce,
    OutOfMemory,
};

/// The part of `zig env`'s output this tool reads.
const ZigEnv = struct {
    global_cache_dir: []const u8,
};

/// Link an empty C program for the target and copy the named runtime files
/// from its link line into the output directory.
pub fn main(init: std.process.Init) MainError!void {
    const arena = init.arena.allocator();
    const io = init.io;
    const args = try init.minimal.args.toSlice(arena);
    if (args.len < 5) return error.ExpectedZigTargetOutputAndFiles;
    const zig = args[1];
    const triple = args[2];
    const output = args[3];
    const wanted = args[4..];

    // The children run in `work`, where a relative global cache directory
    // would name a different directory, and their link line would name files
    // relative to it. They are given the absolute directory the build runner
    // uses, so every path on the link line is absolute.
    if (init.environ_map.get("ZIG_GLOBAL_CACHE_DIR")) |global_cache| {
        const cwd_path = try std.process.currentPathAlloc(io, arena);
        try init.environ_map.put("ZIG_GLOBAL_CACHE_DIR", try std.fs.path.resolve(arena, &.{ cwd_path, global_cache }));
    }

    const cwd = std.Io.Dir.cwd();
    const work = try std.fs.path.join(arena, &.{ output, "link" });
    // The empty program links inside the step's own output directory.
    try cwd.createDirPath(io, work);
    try cwd.writeFile(io, .{ .sub_path = try std.fs.path.join(arena, &.{ work, "main.c" }), .data = "int main(void) { return 0; }\n" });

    // PIE, so a glibc target links `Scrt1.o`, the start file a platform's
    // position-independent executable needs.
    const result = try std.process.run(arena, io, .{
        .argv = &.{ zig, "build-exe", "-target", triple, "-lc", "-fPIE", "main.c", "-femit-bin=main", "--verbose-link" },
        .cwd = .{ .path = work },
        .environ_map = init.environ_map,
        .stdout_limit = .limited(16 * 1024 * 1024),
        .stderr_limit = .limited(16 * 1024 * 1024),
    });
    const linked = switch (result.term) {
        .exited => |code| code == 0,
        .signal, .stopped, .unknown => false,
    };
    if (!linked) {
        std.debug.print("{s}\n{s}\n", .{ result.stdout, result.stderr });
        return error.ZigLinkFailed;
    }

    const link_line = finalLinkLine(result.stderr) orelse {
        std.debug.print("zig build-exe --verbose-link printed no ld.lld line:\n{s}\n", .{result.stderr});
        return error.LinkLineMissing;
    };
    // `zig env` prints directories under the cwd relative to it, so it runs
    // where the link did and prints the cache the way the link line does.
    const env = try zigEnv(init.gpa, arena, io, init.environ_map, zig, work);
    for (wanted) |name| {
        const path = namedOnce(link_line, env.global_cache_dir, std.fs.path.sep_str, name) orelse {
            std.debug.print("the link line names {s} other than exactly once:\n{s}\n", .{ name, link_line });
            return error.RuntimeFileNotNamedOnce;
        };
        try std.Io.Dir.copyFile(cwd, path, cwd, try std.fs.path.join(arena, &.{ output, name }), io, .{});
    }
}

/// The last `ld.lld` command in Zig's verbose output. Zig may first partially
/// link a start file (`ld.lld -r`); the last command links the executable.
fn finalLinkLine(stderr: []const u8) ?[]const u8 {
    var last: ?[]const u8 = null;
    var lines = std.mem.splitScalar(u8, stderr, '\n');
    while (lines.next()) |line| {
        if (std.mem.find(u8, line, "ld.lld") != null) last = line;
    }
    return last;
}

/// Zig's own report of its directories, read from `zig env` run in `cwd` with
/// `environ_map`.
fn zigEnv(
    gpa: std.mem.Allocator,
    arena: std.mem.Allocator,
    io: std.Io,
    environ_map: *const std.process.Environ.Map,
    zig_exe: []const u8,
    cwd: []const u8,
) MainError!ZigEnv {
    const result = try std.process.run(arena, io, .{
        .argv = &.{ zig_exe, "env" },
        .cwd = .{ .path = cwd },
        .environ_map = environ_map,
    });
    if (!result.term.success()) {
        std.debug.print("{s}\n{s}\n", .{ result.stdout, result.stderr });
        return error.ZigEnvFailed;
    }
    var diagnostics: std.zon.parse.Diagnostics = undefined;
    return std.zon.parse.fromSlice(ZigEnv, .{
        .gpa = gpa,
        .arena = arena,
        .source = try arena.dupeSentinel(u8, result.stdout, 0),
        .diagnostics = &diagnostics,
        .ignore_unknown_fields = true,
    }) catch |err| switch (err) {
        error.ParseZon => {
            diagnostics.log("zig env");
            return err;
        },
        error.OutOfMemory => return err,
    };
}

/// The one file of `line` at `<cache>/o/<hex digest>/<name>`, or null when
/// none or several are. A file starts the line or follows a space, and ends
/// at a space or the end of the line, so a space inside `cache` stays part of
/// the path. `sep` is the path separator between the parts: the link line
/// uses the host's, so it is a parameter for the tests to cover both `/` and
/// `\`.
fn namedOnce(line: []const u8, cache: []const u8, comptime sep: []const u8, name: []const u8) ?[]const u8 {
    var found: ?[]const u8 = null;
    var offset: usize = 0;
    while (std.mem.findPos(u8, line, offset, cache)) |start| : (offset = start + 1) {
        if (start != 0 and line[start - 1] != ' ') continue;
        const len = cacheFileLen(line[start..], cache.len, sep, name) orelse continue;
        if (found != null) return null;
        found = line[start..][0..len];
    }
    return found;
}

/// The length of the cache file `<cache>/o/<hex digest>/<name>` that `text`
/// starts with, given that `text` starts with the `cache_len` bytes of the
/// cache, or null when it starts with no such file. `sep` is the path
/// separator between the parts, as for `namedOnce`.
fn cacheFileLen(text: []const u8, cache_len: usize, comptime sep: []const u8, name: []const u8) ?usize {
    var rest = text[cache_len..];
    if (!std.mem.startsWith(u8, rest, sep ++ "o" ++ sep)) return null;
    rest = rest[sep.len + 1 + sep.len ..];
    if (rest.len < hex_digest_len or !isHexDigest(rest[0..hex_digest_len])) return null;
    rest = rest[hex_digest_len..];
    if (!std.mem.startsWith(u8, rest, sep)) return null;
    rest = rest[sep.len..];
    if (!std.mem.startsWith(u8, rest, name)) return null;
    rest = rest[name.len..];
    if (rest.len != 0 and rest[0] != ' ') return null;
    return text.len - rest.len;
}

/// Whether `text` is a cache directory name: lowercase hex digits.
fn isHexDigest(text: []const u8) bool {
    for (text) |c| switch (c) {
        '0'...'9', 'a'...'f' => {},
        else => return false,
    };
    return true;
}

test "the final link line is the last ld.lld command, and namedOnce finds its files" {
    const stderr =
        \\ld.lld -r -o /c/o/0123456789abcdef0123456789abcdef/crt1.o /c/o/00000000000000000000000000000000/crt1.o
        \\ld.lld -o main /c/o/0123456789abcdef0123456789abcdef/crt1.o main.o /c/o/22222222222222222222222222222222/libc.a
        \\
    ;
    const line = finalLinkLine(stderr).?;
    try std.testing.expectEqualStrings("/c/o/22222222222222222222222222222222/libc.a", namedOnce(line, "/c", "/", "libc.a").?);
    try std.testing.expectEqualStrings("/c/o/0123456789abcdef0123456789abcdef/crt1.o", namedOnce(line, "/c", "/", "crt1.o").?);
    try std.testing.expectEqual(@as(?[]const u8, null), finalLinkLine("info: nothing linked\n"));
}

test "a file the link line does not name is not found" {
    const line = "ld.lld -o main /c/o/0123456789abcdef0123456789abcdef/crt1.o main.o /c/o/22222222222222222222222222222222/libc.a";
    try std.testing.expectEqual(@as(?[]const u8, null), namedOnce(line, "/c", "/", "Scrt1.o"));
}

test "a file the link line names twice is not found" {
    const line = "ld.lld /c/o/0123456789abcdef0123456789abcdef/libc.a /c/o/22222222222222222222222222222222/libc.a";
    try std.testing.expectEqual(@as(?[]const u8, null), namedOnce(line, "/c", "/", "libc.a"));
}

test "a global cache path with a space names the whole file" {
    const line = "ld.lld -o main /home/a b/.cache/zig/o/0123456789abcdef0123456789abcdef/Scrt1.o main.o /home/a b/.cache/zig/o/fedcba9876543210fedcba9876543210/libc.a";
    const cache = "/home/a b/.cache/zig";
    try std.testing.expectEqualStrings("/home/a b/.cache/zig/o/0123456789abcdef0123456789abcdef/Scrt1.o", namedOnce(line, cache, "/", "Scrt1.o").?);
    try std.testing.expectEqualStrings("/home/a b/.cache/zig/o/fedcba9876543210fedcba9876543210/libc.a", namedOnce(line, cache, "/", "libc.a").?);
}

test "namedOnce reads the link line with the separator it is given" {
    const line =
        \\ld.lld -o main.exe C:\c\o\0123456789abcdef0123456789abcdef\crt1.o main.o C:\c\o\22222222222222222222222222222222\libc.a
    ;
    try std.testing.expectEqualStrings("C:\\c\\o\\22222222222222222222222222222222\\libc.a", namedOnce(line, "C:\\c", "\\", "libc.a").?);
    try std.testing.expectEqualStrings("C:\\c\\o\\0123456789abcdef0123456789abcdef\\crt1.o", namedOnce(line, "C:\\c", "\\", "crt1.o").?);
    try std.testing.expectEqual(@as(?[]const u8, null), namedOnce(line, "C:\\c", "/", "libc.a"));
}
