//! Regression tests for https://github.com/roc-lang/roc/issues/13764.
//!
//! A nominal whose backing extends a union with a row parameter, as in
//! `T(r) := [A([B, ..r])]`, can be applied to a row that repeats a head tag at
//! a different arity, as in `T([B(U8)])`. Checking such a module, as
//! `roc check` does, runs to completion: whatever the checker decides about the
//! application, checked-artifact publication never sees a repeated tag whose
//! arity differs between the backing's head and the substituted row.

const std = @import("std");
const roc_target = @import("roc_target");
const compile_build = @import("../compile_build.zig");
const BuildEnv = compile_build.BuildEnv;

const CheckError = std.mem.Allocator.Error || compile_build.InitError || compile_build.BuildRootError ||
    std.Io.Dir.WriteFileError || std.Io.Dir.RealPathFileAllocError;

test "issue 13764: a nominal's row argument repeating a backing head tag at another arity checks" {
    try checkModule(
        \\module [f]
        \\
        \\T(r) := [A([B, ..r])]
        \\f : T([B(U8)]) -> U8
        \\f = |_| 0
    );
}

test "issue 13764: an annotation-only use of a nominal's row argument repeating a backing head tag at another arity checks" {
    try checkModule(
        \\module [x]
        \\
        \\T(r) := [A([B, ..r])]
        \\x : T([B(U8)])
        \\x = crash ""
    );
}

/// Check a single module on its own, as `roc check` does.
fn checkModule(source: []const u8) CheckError!void {
    const gpa = std.testing.allocator;
    const io = std.testing.io;
    var tmp_dir = std.testing.tmpDir(.{});
    defer tmp_dir.cleanup();

    try tmp_dir.dir.writeFile(io, .{ .sub_path = "main.roc", .data = source });

    const cwd = try tmp_dir.dir.realPathFileAlloc(io, ".", gpa);
    defer gpa.free(cwd);
    const module_path = try tmp_dir.dir.realPathFileAlloc(io, "main.roc", gpa);
    defer gpa.free(module_path);
    var build_env = try BuildEnv.init(gpa, .single_threaded, 1, roc_target.RocTarget.detectNative(), cwd, io, .lss);
    defer build_env.deinit();
    try build_env.build(module_path);

    const drained = try build_env.drainReports();
    defer build_env.freeDrainedReports(drained);
}
