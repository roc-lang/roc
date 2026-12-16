//! Regression test for https://github.com/roc-lang/roc/issues/13757.
//!
//! `a` reads the optional field `x` from `f` with `.?`, and `f` is a lambda
//! returning `a`, so both are in one SCC and `f` is not a record. Checking it
//! with the Boxy strategy reports the one type mismatch instead of letting an
//! erroneous checked type reach Boxy lowering of the field access.
const std = @import("std");
const roc_target = @import("roc_target");
const compile_build = @import("../compile_build.zig");
const BuildEnv = compile_build.BuildEnv;

test "issue 13757: boxy reports a mismatch for an optional field access on a mutually recursive function" {
    const gpa = std.testing.allocator;
    const io = std.testing.io;
    var tmp_dir = std.testing.tmpDir(.{});
    defer tmp_dir.cleanup();

    try tmp_dir.dir.writeFile(io, .{ .sub_path = "repro.roc", .data =
        \\module [a]
        \\
        \\a = f.?x
        \\f = |_| a
        \\
    });

    const cwd = try tmp_dir.dir.realPathFileAlloc(io, ".", gpa);
    defer gpa.free(cwd);
    const main_path = try tmp_dir.dir.realPathFileAlloc(io, "repro.roc", gpa);
    defer gpa.free(main_path);

    var build_env = try BuildEnv.init(gpa, .single_threaded, 1, roc_target.RocTarget.detectNative(), cwd, io, .boxy);
    defer build_env.deinit();

    build_env.build(main_path) catch {};

    const drained = try build_env.drainReports();
    defer build_env.freeDrainedReports(drained);

    var type_mismatch_reports: usize = 0;
    for (drained) |module_reports| {
        for (module_reports.reports) |report| {
            if (std.mem.eql(u8, report.title, "Type Mismatch")) type_mismatch_reports += 1;
        }
    }

    try std.testing.expectEqual(@as(usize, 1), type_mismatch_reports);
}
