//! Regression tests for https://github.com/roc-lang/roc/issues/13752.
//!
//! A record destructure whose only destruct is a `..rest` binder names no
//! field, so destructuring the empty record with it is valid. Checking such a
//! module under Boxy lowers it and reports no errors, both at the top level and
//! inside a tuple element.
const std = @import("std");
const roc_target = @import("roc_target");
const compile_build = @import("../compile_build.zig");
const BuildEnv = compile_build.BuildEnv;

const CheckTestError = compile_build.InitError ||
    compile_build.BuildRootError ||
    std.Io.Dir.WriteFileError ||
    std.Io.Dir.RealPathFileAllocError ||
    error{TestExpectedEqual};

fn expectBoxyChecksCleanly(source: []const u8) CheckTestError!void {
    const gpa = std.testing.allocator;
    const io = std.testing.io;
    var tmp_dir = std.testing.tmpDir(.{});
    defer tmp_dir.cleanup();

    try tmp_dir.dir.writeFile(io, .{ .sub_path = "Repro.roc", .data = source });

    const cwd = try tmp_dir.dir.realPathFileAlloc(io, ".", gpa);
    defer gpa.free(cwd);
    const path = try tmp_dir.dir.realPathFileAlloc(io, "Repro.roc", gpa);
    defer gpa.free(path);

    var build_env = try BuildEnv.init(gpa, .single_threaded, 1, roc_target.RocTarget.detectNative(), cwd, io, .boxy);
    defer build_env.deinit();

    try build_env.build(path);

    const drained = try build_env.drainReports();
    defer build_env.freeDrainedReports(drained);

    var errors: usize = 0;
    for (drained) |module_reports| {
        for (module_reports.reports) |report| {
            switch (report.severity) {
                .runtime_error, .fatal => errors += 1,
                .warning => {},
            }
        }
    }
    try std.testing.expectEqual(@as(usize, 0), errors);
}

test "issue 13752: a top-level { ..rest } destructure of {} checks under Boxy" {
    try expectBoxyChecksCleanly(
        \\module [v0]
        \\
        \\{ ..rest } = {}
        \\
        \\v0 = 1
        \\
    );
}

test "issue 13752: a { ..rest } tuple element destructuring {} checks under Boxy" {
    try expectBoxyChecksCleanly(
        \\module [v0]
        \\
        \\(a, { ..rest }) = (1, {})
        \\
        \\v0 = 1
        \\
    );
}
