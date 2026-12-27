//! Regression test for https://github.com/roc-lang/roc/issues/13756.
//!
//! `g` is defined by a static-dispatch call with the wrong number of
//! arguments, where one argument is an undefined name and another is a lambda
//! returning `g`. Checking it with the Boxy strategy reports the undefined
//! name and the arity mismatch instead of letting an erroneous checked type
//! reach Boxy lowering of the lambda.
const std = @import("std");
const roc_target = @import("roc_target");
const compile_build = @import("../compile_build.zig");
const BuildEnv = compile_build.BuildEnv;

test "issue 13756: boxy reports a wrong-arity dispatch with an undefined argument and a lambda mentioning the binding" {
    const gpa = std.testing.allocator;
    const io = std.testing.io;
    var tmp_dir = std.testing.tmpDir(.{});
    defer tmp_dir.cleanup();

    try tmp_dir.dir.writeFile(io, .{ .sub_path = "repro.roc", .data =
        \\g = [1].map(|_n| g, h)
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

    var not_in_scope_reports: usize = 0;
    var type_mismatch_reports: usize = 0;
    for (drained) |module_reports| {
        for (module_reports.reports) |report| {
            if (std.mem.eql(u8, report.title, "Name Not In Scope")) not_in_scope_reports += 1;
            if (std.mem.eql(u8, report.title, "Type Mismatch")) type_mismatch_reports += 1;
        }
    }

    try std.testing.expectEqual(@as(usize, 1), not_in_scope_reports);
    try std.testing.expectEqual(@as(usize, 1), type_mismatch_reports);
}
