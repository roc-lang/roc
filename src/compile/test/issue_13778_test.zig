//! Regression tests for https://github.com/roc-lang/roc/issues/13778.
//!
//! A top-level constant whose `match` has a list pattern with structurally
//! incompatible element patterns (`[A, {}]`) is a type error. Checking it
//! reports that error under both specialization strategies, and compile-time
//! lowering of the constant does not reach an erroneous checked type.
const std = @import("std");
const base = @import("base");
const roc_target = @import("roc_target");
const compile_build = @import("../compile_build.zig");
const BuildEnv = compile_build.BuildEnv;

const ReportsErrorsTestError = compile_build.InitError ||
    std.Io.Dir.WriteFileError ||
    std.Io.Dir.RealPathFileAllocError ||
    error{TestUnexpectedResult};

fn expectReportsErrors(source: []const u8, strategy: base.SpecializationStrategy) ReportsErrorsTestError!void {
    const gpa = std.testing.allocator;
    const io = std.testing.io;

    var tmp = std.testing.tmpDir(.{});
    defer tmp.cleanup();

    try tmp.dir.writeFile(io, .{ .sub_path = "main.roc", .data = source });

    const cwd = try tmp.dir.realPathFileAlloc(io, ".", gpa);
    defer gpa.free(cwd);
    const main_path = try tmp.dir.realPathFileAlloc(io, "main.roc", gpa);
    defer gpa.free(main_path);

    var build_env = try BuildEnv.init(gpa, .single_threaded, 1, roc_target.RocTarget.detectNative(), cwd, io, strategy);
    defer build_env.deinit();

    build_env.build(main_path) catch {};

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

    try std.testing.expect(errors > 0);
}

test "issue 13778: match on an empty list with mismatched list-pattern elements reports errors (boxy)" {
    try expectReportsErrors(
        \\v = match [] {
        \\    [A, {}] => 0
        \\}
        \\
    , .boxy);
}

test "issue 13778: match on an empty list with mismatched list-pattern elements reports errors (lss)" {
    try expectReportsErrors(
        \\v = match [] {
        \\    [A, {}] => 0
        \\}
        \\
    , .lss);
}

test "issue 13778: match on a call with mismatched list-pattern elements reports errors (boxy)" {
    try expectReportsErrors(
        \\v = match (|| crash "x")() {
        \\    [A, (_, _)] => {}
        \\}
        \\
    , .boxy);
}

test "issue 13778: match on a call with mismatched list-pattern elements reports errors (lss)" {
    try expectReportsErrors(
        \\v = match (|| crash "x")() {
        \\    [A, (_, _)] => {}
        \\}
        \\
    , .lss);
}
