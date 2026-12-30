//! Regression test for https://github.com/roc-lang/roc/issues/13530.
//!
//! Package resolution serves a URL package that is already in the package
//! cache from its `.deps` sidecar, without opening the bundle's `main.roc`.
//! Discovery must not then open that `main.roc` anyway to learn what the
//! package exposes.

const std = @import("std");
const roc_target = @import("roc_target");
const CoreCtx = @import("ctx").CoreCtx;

const BuildEnv = @import("../compile_build.zig").BuildEnv;

const fake_hash = "FakeHashAbcDefGhiJkLmNoPqRsTuVwXyZ123456789o";
const util_url = "https://example.com/foo/util/1.2.3/" ++ fake_hash ++ ".tar.zst";

/// Counts how many times one file is read, passing every read through.
const ReadCounter = struct {
    base: CoreCtx,
    path: []const u8,
    count: usize = 0,

    fn io(self: *ReadCounter) CoreCtx {
        var counted = self.base;
        counted.ctx = @ptrCast(self);
        var vtable = self.base.vtable;
        vtable.readFile = &readFile;
        counted.vtable = vtable;
        return counted;
    }

    fn readFile(ctx: ?*anyopaque, std_io: std.Io, path: []const u8, allocator: std.mem.Allocator) CoreCtx.ReadError![]u8 {
        const self: *ReadCounter = @ptrCast(@alignCast(ctx.?));
        if (std.mem.eql(u8, path, self.path)) self.count += 1;
        return self.base.vtable.readFile(self.base.ctx, std_io, path, allocator);
    }
};

test "issue 13530: discovery does not read a warm-cached URL package's main.roc" {
    const gpa = std.testing.allocator;
    const io = std.testing.io;

    var tmp_dir = std.testing.tmpDir(.{});
    defer tmp_dir.cleanup();

    // A pre-extracted bundle in the package cache.
    try tmp_dir.dir.createDirPath(io, "cache/" ++ fake_hash);
    try tmp_dir.dir.writeFile(io, .{
        .sub_path = "cache/" ++ fake_hash ++ "/main.roc",
        .data = "package [Util] {}\n",
    });
    try tmp_dir.dir.writeFile(io, .{
        .sub_path = "cache/" ++ fake_hash ++ "/Util.roc",
        .data =
        \\Util := [].{
        \\    two : I64
        \\    two = 2
        \\}
        \\
        ,
    });

    // A local package depending on the URL package.
    try tmp_dir.dir.createDirPath(io, "consumer");
    try tmp_dir.dir.writeFile(io, .{
        .sub_path = "consumer/main.roc",
        .data = "package [Consumer] { util: \"" ++ util_url ++ "\" }\n",
    });
    try tmp_dir.dir.writeFile(io, .{
        .sub_path = "consumer/Consumer.roc",
        .data =
        \\import util.Util
        \\
        \\Consumer := [].{
        \\    four : I64
        \\    four = Util.two + Util.two
        \\}
        \\
        ,
    });

    const cache_dir = try tmp_dir.dir.realPathFileAlloc(io, "cache", gpa);
    defer gpa.free(cache_dir);
    const consumer_main = try tmp_dir.dir.realPathFileAlloc(io, "consumer/main.roc", gpa);
    defer gpa.free(consumer_main);
    const util_main = try tmp_dir.dir.realPathFileAlloc(io, "cache/" ++ fake_hash ++ "/main.roc", gpa);
    defer gpa.free(util_main);
    const cwd = try tmp_dir.dir.realPathFileAlloc(io, ".", gpa);
    defer gpa.free(cwd);

    // The first discovery writes the bundle's `.deps` sidecar.
    {
        var build_env = try BuildEnv.init(gpa, .single_threaded, 1, roc_target.RocTarget.detectNative(), cwd, io, .lss);
        defer build_env.deinit();
        build_env.package_cache_dir = try gpa.dupe(u8, cache_dir);
        try build_env.discoverDependencies(consumer_main);
    }
    tmp_dir.dir.access(io, "cache/" ++ fake_hash ++ ".deps", .{}) catch return error.TestUnexpectedResult;

    // With the sidecar in place, discovery learns everything it needs about
    // the URL package, including what it exposes, without reading its
    // `main.roc`.
    var build_env = try BuildEnv.init(gpa, .single_threaded, 1, roc_target.RocTarget.detectNative(), cwd, io, .lss);
    defer build_env.deinit();
    build_env.package_cache_dir = try gpa.dupe(u8, cache_dir);
    var counter = ReadCounter{ .base = build_env.filesystem, .path = util_main };
    build_env.filesystem = counter.io();

    try build_env.discoverDependencies(consumer_main);

    const util_pkg = build_env.packages.getPtr(util_url) orelse return error.TestUnexpectedResult;
    try std.testing.expect(util_pkg.url != null);
    try std.testing.expectEqual(@as(usize, 0), counter.count);
}
