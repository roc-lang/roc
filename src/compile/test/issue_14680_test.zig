//! Regression test for https://github.com/roc-lang/roc/issues/14680.
//! A platform's annotation-only declarations are hosted functions, and any
//! other package's have no value. The checked-module cache must keep the two
//! apart for modules whose source is identical, so a check reports the same
//! text whatever was checked before it.

const std = @import("std");
const reporting = @import("reporting");
const roc_target = @import("roc_target");
const compile_build = @import("../compile_build.zig");
const CacheManager = @import("../cache_manager.zig").CacheManager;

const BuildEnv = compile_build.BuildEnv;
const Allocator = std.mem.Allocator;

const TestError = Allocator.Error || compile_build.InitError || std.Io.Dir.WriteFileError ||
    std.Io.Dir.RealPathFileAllocError || std.Io.Dir.CreateDirPathError || std.Io.Writer.Error ||
    error{ TestExpectedEqual, TestUnexpectedResult };

const host_source =
    \\Host := [].{
    \\    put! : Str => {}
    \\}
;

const console_source =
    \\import Host
    \\
    \\Console := [].{
    \\    greet! : Str => {}
    \\    greet! = |name| Host.put!(name)
    \\}
;

const Source = struct { path: []const u8, text: []const u8 };

const sources = [_]Source{
    // The platform's main file is not named `main.roc`, so a module of the
    // platform checked on its own does not find the platform.
    .{
        .path = "platform/main-default.roc",
        .text =
        \\platform ""
        \\    requires {} { main! : () => {} }
        \\    exposes [Host, Console]
        \\    packages {}
        \\    provides { "roc_main": main_for_host! }
        \\    hosted { "host_put": Host.put! }
        \\
        \\import Host
        \\import Console
        \\
        \\main_for_host! : () => {}
        \\main_for_host! = || main!()
        ,
    },
    .{ .path = "platform/Host.roc", .text = host_source },
    .{ .path = "platform/Console.roc", .text = console_source },
    .{
        .path = "platform_app.roc",
        .text =
        \\app [main!] { pf: platform "./platform/main-default.roc" }
        \\
        \\import pf.Host
        \\import pf.Console
        \\
        \\main! = || {
        \\    Host.put!("hi")
        \\    Console.greet!("hi")
        \\}
        ,
    },
    .{
        .path = "bare_platform/main.roc",
        .text =
        \\platform ""
        \\    requires {} { main! : () => {} }
        \\    exposes []
        \\    packages {}
        \\    provides { "roc_main": main_for_host! }
        \\    hosted {}
        \\
        \\main_for_host! : () => {}
        \\main_for_host! = || main!()
        ,
    },
    .{ .path = "package/main.roc", .text = "package [Host, Console] {}" },
    .{ .path = "package/Host.roc", .text = host_source },
    .{ .path = "package/Console.roc", .text = console_source },
    .{
        .path = "package_app.roc",
        .text =
        \\app [main!] { pf: platform "./bare_platform/main.roc", pkg: "./package/main.roc" }
        \\
        \\import pkg.Host
        \\import pkg.Console
        \\
        \\main! = || {
        \\    Host.put!("hi")
        \\    Console.greet!("hi")
        \\}
        ,
    },
};

/// Check `file` below `root` and return every report as rendered text, using
/// the cache at `cache_path`, or no cache when it is null.
fn check(root: []const u8, file: []const u8, cache_path: ?[]const u8) TestError![]u8 {
    const gpa = std.testing.allocator;
    const path = try std.fs.path.join(gpa, &.{ root, file });
    defer gpa.free(path);

    var build_env = try BuildEnv.init(gpa, .single_threaded, 1, roc_target.RocTarget.detectNative(), root, std.testing.io, .lss);
    defer build_env.deinit();
    if (cache_path) |cache_dir| {
        const manager = try gpa.create(CacheManager);
        manager.* = CacheManager.init(gpa, .{ .enabled = true, .cache_dir = cache_dir, .roc_ctx = build_env.filesystem }, build_env.filesystem);
        build_env.setCacheManager(manager);
    }
    // A failed build has reported why, and the reports are what is compared.
    build_env.buildResolvingMain(path, null) catch {};

    const drained = try build_env.drainReports();
    defer build_env.freeDrainedReports(drained);
    var text: std.Io.Writer.Allocating = .init(gpa);
    errdefer text.deinit();
    for (drained) |module_reports| {
        for (module_reports.reports) |*report| {
            try reporting.renderReportToPlain(report, &text.writer, reporting.ReportingConfig.initForTesting());
        }
    }
    return text.toOwnedSlice();
}

/// Check every one of `files` in order against one cache that starts empty.
/// Each must report exactly what it reports without a cache, which is nothing
/// just for the files whose `clean` is set.
fn expectCacheChangesNothing(files: []const struct { path: []const u8, clean: bool }) TestError!void {
    const gpa = std.testing.allocator;
    const io = std.testing.io;
    var tmp = std.testing.tmpDir(.{});
    defer tmp.cleanup();
    for (sources) |source| {
        if (std.fs.path.dirname(source.path)) |dir| try tmp.dir.createDirPath(io, dir);
        try tmp.dir.writeFile(io, .{ .sub_path = source.path, .data = source.text });
    }
    try tmp.dir.createDirPath(io, "cache");
    const root = try tmp.dir.realPathFileAlloc(io, ".", gpa);
    defer gpa.free(root);
    const cache_path = try tmp.dir.realPathFileAlloc(io, "cache", gpa);
    defer gpa.free(cache_path);

    for (files) |file| {
        const uncached = try check(root, file.path, null);
        defer gpa.free(uncached);
        errdefer std.debug.print("while checking {s}, which without a cache reports:\n{s}\n", .{ file.path, uncached });
        try std.testing.expectEqual(file.clean, uncached.len == 0);

        const cached = try check(root, file.path, cache_path);
        defer gpa.free(cached);
        try std.testing.expectEqualStrings(uncached, cached);
    }
}

test "issue 14680: an app is valid after its platform's hosted module was checked on its own" {
    try expectCacheChangesNothing(&.{
        .{ .path = "platform/Host.roc", .clean = false },
        .{ .path = "platform_app.roc", .clean = true },
    });
}

test "issue 14680: an app is valid after a platform module that uses a hosted function was checked on its own" {
    try expectCacheChangesNothing(&.{
        .{ .path = "platform/Console.roc", .clean = false },
        .{ .path = "platform_app.roc", .clean = true },
    });
}

test "issue 14680: a package's declaration has no value after a platform's identical module was hosted" {
    try expectCacheChangesNothing(&.{
        .{ .path = "platform_app.roc", .clean = true },
        .{ .path = "package_app.roc", .clean = false },
        .{ .path = "platform_app.roc", .clean = true },
    });
}
