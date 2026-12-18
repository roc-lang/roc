//! Regression test for https://github.com/roc-lang/roc/issues/14014.
//!
//! `Todos.mk`'s closure reads the polymorphic constant `empty` at its own
//! variable, so `f` and `g` each capture the instance of `empty` they are
//! called at. `f`'s instance names the alias `Item` and `g`'s spells out its
//! record, so the two are separate instance roots of one type, storing equal
//! values. A module reading `Todos.program` with the build cache enabled
//! restores both instances in its compile-time program, and checks cleanly.
const std = @import("std");
const roc_target = @import("roc_target");
const compile_build = @import("../compile_build.zig");
const CacheManager = @import("../cache_manager.zig").CacheManager;

const TestError = std.mem.Allocator.Error || compile_build.InitError || compile_build.BuildRootError ||
    std.Io.Dir.WriteFileError || std.Io.Dir.RealPathFileAllocError || std.Io.Dir.CreateDirPathError ||
    error{ TestExpectedEqual, TestUnexpectedResult };

test "issue 14014: equal instances of a polymorphic constant restored in one cached compile-time program" {
    const gpa = std.testing.allocator;
    const io = std.testing.io;
    var tmp_dir = std.testing.tmpDir(.{});
    defer tmp_dir.cleanup();
    try tmp_dir.dir.writeFile(io, .{
        .sub_path = "Repro.roc",
        .data =
        \\module [x]
        \\import Todos
        \\x = Todos.program
        ,
    });
    try tmp_dir.dir.writeFile(io, .{
        .sub_path = "Todos.roc",
        .data =
        \\module [program]
        \\Item : { n : U64 }
        \\empty : List(_a)
        \\empty = []
        \\mk : () -> (() -> List(a))
        \\mk = || || empty
        \\f : () -> List(Item)
        \\f = mk()
        \\g : () -> List({ n : U64 })
        \\g = mk()
        \\program = (f, g)
        ,
    });
    const cwd = try tmp_dir.dir.realPathFileAlloc(io, ".", gpa);
    defer gpa.free(cwd);
    const path = try tmp_dir.dir.realPathFileAlloc(io, "Repro.roc", gpa);
    defer gpa.free(path);
    try tmp_dir.dir.createDirPath(io, "cache");
    const cache_path = try tmp_dir.dir.realPathFileAlloc(io, "cache", gpa);
    defer gpa.free(cache_path);

    var build_env = try compile_build.BuildEnv.init(gpa, .single_threaded, 1, roc_target.RocTarget.detectNative(), cwd, io, .boxy);
    defer build_env.deinit();
    // As `roc check` does: compile-time evaluation links against each
    // module's cached Boxy object.
    build_env.boxy_object_lowering = .{
        .target = roc_target.RocTarget.detectNative(),
        .config = .{
            .specialization_strategy = .boxy,
            .erased_capture_prefix = @import("builtins").erased_callable.hot_reload_capture_prefix_size,
            .owned_proc_signatures = true,
        },
        .opt = "dev",
        .inline_expects = false,
    };
    const manager = try gpa.create(CacheManager);
    manager.* = CacheManager.init(gpa, .{ .enabled = true, .cache_dir = cache_path }, build_env.filesystem);
    build_env.setCacheManager(manager);
    try build_env.build(path);
    try std.testing.expect(!build_env.coordinator.?.hasUserErrors());
}
