//! An import that names a module whose source file does not exist is rejected
//! by import resolution like any other invalid import (design.md
//! "Module Completion Boundary"): it is reported once, at the
//! import, and everything else in the build is still checked and reported.

const std = @import("std");
const reporting = @import("reporting");
const roc_target = @import("roc_target");
const compile_build = @import("../compile_build.zig");
const CacheManager = @import("../cache_manager.zig").CacheManager;
const CoreCtx = @import("ctx").CoreCtx;

const BuildEnv = compile_build.BuildEnv;
const Allocator = std.mem.Allocator;

const TestError = Allocator.Error || compile_build.InitError || compile_build.BuildRootError ||
    std.Io.Dir.WriteFileError || std.Io.Dir.RealPathFileAllocError || std.Io.Dir.CreateDirPathError ||
    std.Io.Dir.DeleteFileError || std.Io.Writer.Error ||
    error{ TestExpectedEqual, TestUnexpectedResult };

/// One temporary directory of sources, built repeatedly.
const Workspace = struct {
    tmp: std.testing.TmpDir,
    root: [:0]u8,

    fn init() TestError!Workspace {
        var tmp = std.testing.tmpDir(.{});
        errdefer tmp.cleanup();
        try tmp.dir.createDirPath(std.testing.io, "cache");
        return .{ .tmp = tmp, .root = try tmp.dir.realPathFileAlloc(std.testing.io, ".", std.testing.allocator) };
    }

    fn deinit(self: *Workspace) void {
        std.testing.allocator.free(self.root);
        self.tmp.cleanup();
    }

    fn write(self: *Workspace, name: []const u8, source: []const u8) TestError!void {
        if (std.fs.path.dirname(name)) |dir| try self.tmp.dir.createDirPath(std.testing.io, dir);
        try self.tmp.dir.writeFile(std.testing.io, .{ .sub_path = name, .data = source });
    }

    fn delete(self: *Workspace, name: []const u8) TestError!void {
        try self.tmp.dir.deleteFile(std.testing.io, name);
    }

    const Cache = enum { cached, uncached };

    /// Build `entry` and return everything it reported, in report order, as
    /// text that names each file by its path from the workspace root.
    fn reports(self: *Workspace, entry: []const u8, cache: Cache) TestError![]u8 {
        const gpa = std.testing.allocator;
        const entry_path = try std.fs.path.join(gpa, &.{ self.root, entry });
        defer gpa.free(entry_path);
        const cache_path = try std.fs.path.join(gpa, &.{ self.root, "cache" });
        defer gpa.free(cache_path);

        var build_env = try BuildEnv.init(gpa, .single_threaded, 1, roc_target.RocTarget.detectNative(), self.root, std.testing.io, .lss);
        defer build_env.deinit();
        if (cache == .cached) {
            const manager = try gpa.create(CacheManager);
            manager.* = CacheManager.init(gpa, .{ .enabled = true, .cache_dir = cache_path, .roc_ctx = build_env.filesystem }, build_env.filesystem);
            build_env.setCacheManager(manager);
        }
        try build_env.build(entry_path);

        const drained = try build_env.drainReports();
        defer build_env.freeDrainedReports(drained);
        var text: std.Io.Writer.Allocating = .init(gpa);
        defer text.deinit();
        // Wide enough that no temporary path is wrapped.
        var config = reporting.ReportingConfig.initForTesting();
        config.max_line_width = std.math.maxInt(u16);
        for (drained) |module_reports| {
            for (module_reports.reports) |*report| {
                try reporting.renderReportToPlain(report, &text.writer, config);
            }
        }
        const root_prefix = try std.fmt.allocPrint(gpa, "{s}{c}", .{ self.root, std.fs.path.sep });
        defer gpa.free(root_prefix);
        return std.mem.replaceOwned(u8, gpa, text.written(), root_prefix, "");
    }
};

fn expectContains(text: []const u8, needle: []const u8, count: usize) TestError!void {
    const found = std.mem.count(u8, text, needle);
    if (found == count) return;
    std.debug.print("expected {d} of \"{s}\" and found {d} in:\n{s}\n", .{ count, needle, found, text });
    return error.TestUnexpectedResult;
}

test "a missing import is reported at each import of it, beside every other error of the build" {
    var workspace = try Workspace.init();
    defer workspace.deinit();
    try workspace.write("App.roc",
        \\import Sibling
        \\import Missing exposing [Kind]
        \\import Good
        \\
        \\App := [].{
        \\    number : U64
        \\    number = "app error"
        \\
        \\    first = Missing.one(Good.n)
        \\    second : Missing.Thing -> Kind
        \\    second = |thing| match thing { Missing.Tag(x) => Missing.two(x), other => other.next() }
        \\    third = Missing.Tag(5.Missing)
        \\    fourth = first + 1
        \\}
    );
    try workspace.write("Sibling.roc",
        \\import Missing
        \\
        \\Sibling := [].{
        \\    number : U64
        \\    number = "sibling error"
        \\}
    );
    try workspace.write("Good.roc", "Good := [].{\n    n : U64\n    n = 1\n}\n");

    const text = try workspace.reports("App.roc", .uncached);
    defer std.testing.allocator.free(text);

    // Two modules import it, so there are two reports, each at its import.
    // Its uses report nothing.
    try expectContains(text, "module not found", 2);
    try expectContains(text, "import Missing exposing [Kind]", 1);
    try expectContains(text, "App.roc:2:1", 1);
    try expectContains(text, "Sibling.roc:1:1", 1);
    try expectContains(text, "there is no file at Missing.roc.", 2);
    try expectContains(text, "does not exist", 0);
    try expectContains(text, "\"app error\"", 1);
    try expectContains(text, "\"sibling error\"", 1);
    try expectContains(text, "type mismatch", 2);
}

test "an import through a file that is not a directory is a missing import" {
    var workspace = try Workspace.init();
    defer workspace.deinit();
    try workspace.write("App.roc", "import Foo/Bar\n\nApp := [].{\n    number : U64\n    number = \"app error\"\n}\n");
    try workspace.write("Foo", "not a directory\n");

    const text = try workspace.reports("App.roc", .uncached);
    defer std.testing.allocator.free(text);
    try expectContains(text, "module not found", 1);
    try expectContains(text, "import Foo/Bar", 1);
    try expectContains(text, "\"app error\"", 1);
}

test "a public module whose file is missing is reported at the package header and at an import of it" {
    var workspace = try Workspace.init();
    defer workspace.deinit();
    try workspace.write("dep/main.roc", "package [Present, Absent] {}\n");
    try workspace.write("dep/Present.roc", "Present := [].{\n    n : U64\n    n = \"present error\"\n}\n");
    try workspace.write("user/main.roc", "package [User] { dep: \"../dep/main.roc\" }\n");
    try workspace.write("user/User.roc",
        \\import dep.Present
        \\import dep.Absent
        \\
        \\User := [].{
        \\    n = Present.n + Absent.n
        \\}
    );

    const package = try workspace.reports("dep/main.roc", .uncached);
    defer std.testing.allocator.free(package);
    try expectContains(package, "module not found", 1);
    try expectContains(package, "package [Present, Absent] {}", 1);
    try expectContains(package, "\"present error\"", 1);

    for ([_]Workspace.Cache{ .uncached, .cached, .cached }) |cache| {
        const user = try workspace.reports("user/main.roc", cache);
        defer std.testing.allocator.free(user);
        try expectContains(user, "module not found", 1);
        try expectContains(user, "import dep.Absent", 1);
        try expectContains(user, "Absent.roc.", 1);
        try expectContains(user, "does not exist", 0);
        try expectContains(user, "\"present error\"", 1);
    }
}

test "a platform's hosted entries for a missing module add nothing to the report of its import" {
    var workspace = try Workspace.init();
    defer workspace.deinit();
    try workspace.write("main.roc",
        \\platform ""
        \\    requires { main! : {} => {} }
        \\    exposes [Echo, Gone]
        \\    packages {}
        \\    provides { "roc_main": main_for_host! }
        \\    hosted { "roc_echo": Echo.line!, "roc_gone": Gone.go!, "roc_wrong": Echo.wrong! }
        \\import Echo
        \\import Gone
        \\
        \\main_for_host! : {} => {}
        \\main_for_host! = |_| main!({})
    );
    try workspace.write("Echo.roc", "Echo := [].{\n    line! : Str => {}\n}\n");

    const text = try workspace.reports("main.roc", .uncached);
    defer std.testing.allocator.free(text);
    try expectContains(text, "module not found", 1);
    try expectContains(text, "The module Gone was not found", 1);
    try expectContains(text, "invalid hosted section", 1);
    try expectContains(text, "Echo.wrong", 1);
}

test "creating and deleting an imported file is seen by cached builds, which report what uncached ones do" {
    const gpa = std.testing.allocator;
    var workspace = try Workspace.init();
    defer workspace.deinit();
    // The two imported modules have the same name and the same source, so only
    // the import that names each one tells the builds missing one apart.
    const foo = "Foo := [].{\n    n : U64\n    n = 1\n}\n";
    try workspace.write("App.roc",
        \\import Foo
        \\import Nested/Foo as NestedFoo
        \\
        \\App := [].{
        \\    a = Foo.n
        \\    b = NestedFoo.n
        \\    c = Foo.absent
        \\    d = NestedFoo.absent
        \\}
    );
    try workspace.tmp.dir.createDirPath(std.testing.io, "Nested");

    const Step = struct { foo: bool, nested: bool };
    for ([_]Step{
        .{ .foo = false, .nested = false },
        .{ .foo = true, .nested = false },
        .{ .foo = false, .nested = true },
        .{ .foo = true, .nested = true },
        .{ .foo = false, .nested = true },
        .{ .foo = true, .nested = false },
        .{ .foo = false, .nested = false },
    }) |step| {
        const files = [_]struct { path: []const u8, present: bool }{
            .{ .path = "Foo.roc", .present = step.foo },
            .{ .path = "Nested/Foo.roc", .present = step.nested },
        };
        for (files) |file| {
            if (file.present) {
                try workspace.write(file.path, foo);
            } else {
                workspace.delete(file.path) catch |err| switch (err) {
                    error.FileNotFound => {},
                    else => return err,
                };
            }
        }
        const uncached = try workspace.reports("App.roc", .uncached);
        defer gpa.free(uncached);
        const missing: usize = @as(usize, @intFromBool(!step.foo)) + @intFromBool(!step.nested);
        try expectContains(uncached, "module not found", missing);
        try expectContains(uncached, ".absent does not exist", 2 - missing);
        for (0..2) |_| {
            const cached = try workspace.reports("App.roc", .cached);
            defer gpa.free(cached);
            try std.testing.expectEqualStrings(uncached, cached);
        }
    }
}

test "a missing import's path is a missing watch input" {
    const gpa = std.testing.allocator;
    var workspace = try Workspace.init();
    defer workspace.deinit();
    try workspace.write("App.roc", "import Missing\nimport Sibling\n\nApp := [].{}\n");
    try workspace.write("Sibling.roc", "import Missing\n\nSibling := [].{}\n");
    const entry_path = try std.fs.path.join(gpa, &.{ workspace.root, "App.roc" });
    defer gpa.free(entry_path);
    const missing_path = try std.fs.path.join(gpa, &.{ workspace.root, "Missing.roc" });
    defer gpa.free(missing_path);

    var build_env = try BuildEnv.init(gpa, .single_threaded, 1, roc_target.RocTarget.detectNative(), workspace.root, std.testing.io, .lss);
    defer build_env.deinit();
    build_env.setWatchInputTracking(true);
    try build_env.build(entry_path);

    const inputs = try build_env.collectWatchInputStates();
    defer build_env.freeWatchInputStates(inputs);
    var missing: usize = 0;
    var hashed: usize = 0;
    for (inputs) |input| switch (input.state) {
        .missing => {
            missing += 1;
            try std.testing.expectEqualStrings(missing_path, input.path);
        },
        .hash => hashed += 1,
        .unreadable => return error.TestUnexpectedResult,
    };
    try std.testing.expectEqual(@as(usize, 1), missing);
    try std.testing.expectEqual(@as(usize, 2), hashed);
}

/// A filesystem in which one path cannot be examined or read.
const DeniedPath = struct {
    base: CoreCtx,
    path: []const u8,

    fn io(self: *DeniedPath) CoreCtx {
        var denied = self.base;
        denied.ctx = @ptrCast(self);
        denied.vtable.fileExists = &fileExists;
        denied.vtable.stat = &stat;
        denied.vtable.readFile = &readFile;
        return denied;
    }

    fn of(ctx: ?*anyopaque) *DeniedPath {
        return @ptrCast(@alignCast(ctx.?));
    }

    fn fileExists(ctx: ?*anyopaque, _: std.Io, path: []const u8) bool {
        return !std.mem.eql(u8, path, of(ctx).path) and of(ctx).base.fileExists(path);
    }

    fn stat(ctx: ?*anyopaque, _: std.Io, path: []const u8) CoreCtx.StatError!CoreCtx.FileInfo {
        if (std.mem.eql(u8, path, of(ctx).path)) return error.AccessDenied;
        return of(ctx).base.stat(path);
    }

    fn readFile(ctx: ?*anyopaque, _: std.Io, path: []const u8, allocator: Allocator) CoreCtx.ReadError![]u8 {
        if (std.mem.eql(u8, path, of(ctx).path)) return error.AccessDenied;
        return of(ctx).base.readFile(path, allocator);
    }
};

test "an imported file that cannot be examined is an operational failure, not a missing import" {
    const gpa = std.testing.allocator;
    var workspace = try Workspace.init();
    defer workspace.deinit();
    try workspace.write("App.roc", "import Locked\n\nApp := [].{}\n");
    const entry_path = try std.fs.path.join(gpa, &.{ workspace.root, "App.roc" });
    defer gpa.free(entry_path);
    const locked_path = try std.fs.path.join(gpa, &.{ workspace.root, "Locked.roc" });
    defer gpa.free(locked_path);

    var build_env = try BuildEnv.init(gpa, .single_threaded, 1, roc_target.RocTarget.detectNative(), workspace.root, std.testing.io, .lss);
    defer build_env.deinit();
    var denied = DeniedPath{ .base = build_env.filesystem, .path = locked_path };
    build_env.filesystem = denied.io();
    try std.testing.expectError(error.AccessDenied, build_env.build(entry_path));
}
