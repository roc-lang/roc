//! Regression test for https://github.com/roc-lang/roc/issues/13753.
//!
//! `_` in a nominal declaration's backing is an error: `roc check` reports
//! it and finishes. A value built through that backing's payload and then
//! matched on must not stop the build before the report is printed.
const std = @import("std");
const roc_target = @import("roc_target");
const compile_build = @import("../compile_build.zig");
const BuildEnv = compile_build.BuildEnv;
const SpecializationStrategy = @import("base").SpecializationStrategy;

test "issue 13753: an underscore in a nominal's backing is reported, and its use builds (boxy)" {
    try expectOneUnderscoreReport(.boxy);
}

test "issue 13753: an underscore in a nominal's backing is reported, and its use builds (lss)" {
    try expectOneUnderscoreReport(.lss);
}

fn expectOneUnderscoreReport(strategy: SpecializationStrategy) !void {
    const gpa = std.testing.allocator;
    const io = std.testing.io;
    var tmp_dir = std.testing.tmpDir(.{});
    defer tmp_dir.cleanup();

    try tmp_dir.dir.writeFile(io, .{ .sub_path = "Repro.roc", .data =
        \\module [v1]
        \\
        \\T7 := [A16(_)]
        \\
        \\v1 = match v8 {
        \\    T7.A16(_) => 1
        \\}
        \\v8 = T7.A16(A16)
        \\
    });

    const cwd = try tmp_dir.dir.realPathFileAlloc(io, ".", gpa);
    defer gpa.free(cwd);
    const main_path = try tmp_dir.dir.realPathFileAlloc(io, "Repro.roc", gpa);
    defer gpa.free(main_path);

    var build_env = try BuildEnv.init(gpa, .single_threaded, 1, roc_target.RocTarget.detectNative(), cwd, io, strategy);
    defer build_env.deinit();

    build_env.build(main_path) catch {};

    const drained = try build_env.drainReports();
    defer build_env.freeDrainedReports(drained);

    var underscore_reports: usize = 0;
    for (drained) |module_reports| {
        for (module_reports.reports) |report| {
            if (std.ascii.findIgnoreCase(report.title, "underscore") != null) underscore_reports += 1;
        }
    }

    try std.testing.expectEqual(@as(usize, 1), underscore_reports);
}
