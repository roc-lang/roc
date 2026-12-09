//! Regression test for issue #13316.
//!
//! Repro for https://github.com/roc-lang/roc/issues/13316.
//! Import source-path validation canonicalizes paths through the build's
//! filesystem. A module imported by many modules, and the package root, must
//! be canonicalized a fixed number of times, however many import edges lead
//! to that module.

const std = @import("std");
const base = @import("base");
const CoreCtx = @import("ctx").CoreCtx;
const roc_target = @import("roc_target");
const compile_build = @import("../compile_build.zig");

const TestError = compile_build.InitError || compile_build.BuildRootError ||
    std.Io.Dir.WriteFileError || std.Io.Dir.RealPathFileAllocError ||
    std.mem.Allocator.Error || error{ TestExpectedEqual, TestUnexpectedResult };

/// Counts the build filesystem's `canonicalize` calls for the shared
/// module's path and for the package root directory.
const CanonicalizeCounter = struct {
    inner: CoreCtx,
    shared_path: []const u8,
    root_dir: []const u8,
    shared_calls: usize = 0,
    root_calls: usize = 0,

    fn canonicalize(raw: ?*anyopaque, std_io: std.Io, path: []const u8, allocator: std.mem.Allocator) CoreCtx.CanonicalizeError![]const u8 {
        const self: *CanonicalizeCounter = @ptrCast(@alignCast(raw.?));
        if (std.mem.eql(u8, path, self.shared_path)) self.shared_calls += 1;
        if (std.mem.eql(u8, std.mem.trimEnd(u8, path, "/"), self.root_dir)) self.root_calls += 1;
        return self.inner.vtable.canonicalize(self.inner.ctx, std_io, path, allocator);
    }
};

const Counts = struct { shared: usize, root: usize };

/// Builds `Main`, which imports `importer_count` modules that each import
/// `Shared`, and reports the canonicalize calls the build made.
fn countCanonicalizations(importer_count: usize) TestError!Counts {
    const gpa = std.testing.allocator;
    const io = std.testing.io;
    var tmp = std.testing.tmpDir(.{});
    defer tmp.cleanup();

    try tmp.dir.writeFile(io, .{ .sub_path = "Shared.roc", .data = "module [shared]\n\nshared : U64\nshared = 1\n" });

    var main_source: std.ArrayList(u8) = .empty;
    defer main_source.deinit(gpa);
    try main_source.appendSlice(gpa, "module [total]\n\n");
    for (0..importer_count) |i| try main_source.print(gpa, "import User{d}\n", .{i});
    try main_source.appendSlice(gpa, "\ntotal : U64\ntotal = 0");
    for (0..importer_count) |i| {
        var name_buf: [32]u8 = undefined;
        const name = try std.fmt.bufPrint(&name_buf, "User{d}.roc", .{i});
        const source = try std.fmt.allocPrint(gpa, "module [value{d}]\n\nimport Shared\n\nvalue{d} : U64\nvalue{d} = Shared.shared\n", .{ i, i, i });
        defer gpa.free(source);
        try tmp.dir.writeFile(io, .{ .sub_path = name, .data = source });
        try main_source.print(gpa, " + User{d}.value{d}", .{ i, i });
    }
    try main_source.appendSlice(gpa, "\n");
    try tmp.dir.writeFile(io, .{ .sub_path = "Main.roc", .data = main_source.items });

    const root_dir = try tmp.dir.realPathFileAlloc(io, ".", gpa);
    defer gpa.free(root_dir);
    const main_path = try tmp.dir.realPathFileAlloc(io, "Main.roc", gpa);
    defer gpa.free(main_path);
    const shared_path = try std.fs.path.join(gpa, &.{ root_dir, "Shared.roc" });
    defer gpa.free(shared_path);

    var build = try compile_build.BuildEnv.init(gpa, .single_threaded, 1, roc_target.RocTarget.detectNative(), root_dir, io, .boxy);
    defer build.deinit();

    var counter: CanonicalizeCounter = .{ .inner = build.filesystem, .shared_path = shared_path, .root_dir = root_dir };
    build.filesystem.ctx = &counter;
    build.filesystem.vtable.canonicalize = CanonicalizeCounter.canonicalize;

    try build.build(main_path);
    try std.testing.expect(!build.coordinator.?.hasUserErrors());
    return .{ .shared = counter.shared_calls, .root = counter.root_calls };
}

test "issue 13316: import path validation canonicalizes each path a fixed number of times" {
    const one = try countCanonicalizations(1);
    const eight = try countCanonicalizations(8);
    // Eight importers of `Shared` must not canonicalize `Shared.roc` or the
    // package root more often than one importer does.
    try std.testing.expectEqual(one.shared, eight.shared);
    try std.testing.expectEqual(one.root, eight.root);
}
