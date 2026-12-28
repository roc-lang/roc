//! Regression tests for https://github.com/roc-lang/roc/issues/13728.
//!
//! An ill-typed block whose result leaves a quote or number literal's type
//! variable free must be reported as a type error. Checking it must not crash
//! compile-time evaluation of the literal.
const std = @import("std");
const roc_target = @import("roc_target");
const compile_build = @import("../compile_build.zig");
const BuildEnv = compile_build.BuildEnv;

const ExpectError = compile_build.InitError ||
    std.Io.Dir.WriteFileError ||
    std.Io.Dir.RealPathFileAllocError ||
    error{TestUnexpectedResult};

fn expectBuildReportsErrors(source: []const u8) ExpectError!void {
    const gpa = std.testing.allocator;
    const io = std.testing.io;

    var tmp = std.testing.tmpDir(.{});
    defer tmp.cleanup();

    try tmp.dir.writeFile(io, .{ .sub_path = "main.roc", .data = source });

    const cwd = try tmp.dir.realPathFileAlloc(io, ".", gpa);
    defer gpa.free(cwd);
    const main_path = try tmp.dir.realPathFileAlloc(io, "main.roc", gpa);
    defer gpa.free(main_path);

    var build_env = try BuildEnv.init(gpa, .single_threaded, 1, roc_target.RocTarget.detectNative(), cwd, io, .lss);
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

test "issue 13728: quote literal in a lambda added to a Str inside a block reports a type error" {
    try expectBuildReportsErrors(
        \\x = {
        \\    _ = 3.14
        \\    "hi" + (|| "a")
        \\}
        \\
        \\main! = |_args| Ok({})
        \\
    );
}

test "issue 13728: negated lambda returning a quote literal inside a block reports a type error" {
    try expectBuildReportsErrors(
        \\t = { -(|| "a") }
        \\
        \\main! = |_| Ok({})
        \\
    );
}

test "issue 13728: negated lambda returning a number literal inside a block reports a type error" {
    try expectBuildReportsErrors(
        \\t = { -(|| 0) }
        \\
        \\main! = |_| Ok({})
        \\
    );
}
