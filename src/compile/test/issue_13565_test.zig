//! Regression test for https://github.com/roc-lang/roc/issues/13565.
//!
//! A `where` clause on a record's row variable whose method does not take the
//! value as its first argument (the codec shape `fmt -> (rest, ...)`) is
//! checked to completion: the module either checks cleanly or reports a
//! user-facing problem, and its checked artifact publishes without violating
//! the dispatch evidence invariants.

const std = @import("std");
const roc_target = @import("roc_target");
const compile_build = @import("../compile_build.zig");
const BuildEnv = compile_build.BuildEnv;

test "issue 13565: a row requirement whose method takes the value second checks" {
    const gpa = std.testing.allocator;
    const io = std.testing.io;

    var tmp = std.testing.tmpDir(.{});
    defer tmp.cleanup();

    try tmp.dir.writeFile(io, .{
        .sub_path = "g.roc",
        .data =
        \\module [get_id]
        \\
        \\get_id : { id : Str, ..rest } -> Str where [rest.encoder_for : fmt -> (rest, st -> Try(st, []))]
        \\get_id = |r| r.id
        \\
        ,
    });

    const cwd = try tmp.dir.realPathFileAlloc(io, ".", gpa);
    defer gpa.free(cwd);
    const module_path = try tmp.dir.realPathFileAlloc(io, "g.roc", gpa);
    defer gpa.free(module_path);

    var build_env = try BuildEnv.init(gpa, .single_threaded, 1, roc_target.RocTarget.detectNative(), cwd, io, .lss);
    defer build_env.deinit();

    build_env.build(module_path) catch {};

    const drained = try build_env.drainReports();
    defer build_env.freeDrainedReports(drained);
}
