//! Regression test for https://github.com/roc-lang/roc/issues/13749.
//!
//! Inside a function body, a local alias (`w = v`) of a polymorphic top-level
//! constant gets a generalized scheme when it reaches `Str.inspect`. Both the
//! function's template and a hoisted root's entry wrapper reach the alias's
//! scope. Checking must succeed with no errors under both specialization
//! strategies, and post-check lowering must find the literal argument the
//! alias's read of the constant forwards, also when the alias sits in a
//! generalized local function nested inside the function.
const std = @import("std");
const base = @import("base");
const roc_target = @import("roc_target");
const compile_build = @import("../compile_build.zig");
const BuildEnv = compile_build.BuildEnv;

const module_source =
    \\T := [A]
    \\
    \\v = B
    \\
    \\f = |_| {
    \\    w = v
    \\    Str.inspect(w)
    \\}
    \\
;

const block_source =
    \\U := [A]
    \\
    \\x = A
    \\
    \\f = |_| Str.inspect({
    \\    z = x
    \\    z
    \\})
    \\
;

const nested_source =
    \\N := [A]
    \\
    \\v = B
    \\
    \\f = |_| {
    \\    g = |_| {
    \\        w = v
    \\        Str.inspect(w)
    \\    }
    \\    g({})
    \\}
    \\
;

const Issue13749TestError = compile_build.InitError ||
    compile_build.BuildRootError ||
    std.Io.Dir.RealPathFileAllocError ||
    std.Io.Dir.WriteFileError ||
    error{TestExpectedEqual};

/// Check `source` as `file_name` under `strategy` and assert that no error is
/// reported.
fn expectChecksCleanly(file_name: []const u8, source: []const u8, strategy: base.SpecializationStrategy) Issue13749TestError!void {
    const gpa = std.testing.allocator;
    const io = std.testing.io;

    var tmp = std.testing.tmpDir(.{});
    defer tmp.cleanup();

    try tmp.dir.writeFile(io, .{ .sub_path = file_name, .data = source });

    const cwd = try tmp.dir.realPathFileAlloc(io, ".", gpa);
    defer gpa.free(cwd);
    const module_path = try tmp.dir.realPathFileAlloc(io, file_name, gpa);
    defer gpa.free(module_path);

    var build_env = try BuildEnv.init(gpa, .single_threaded, 1, roc_target.RocTarget.detectNative(), cwd, io, strategy);
    defer build_env.deinit();

    try build_env.build(module_path);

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

test "issue 13749: local alias of a polymorphic constant read by Str.inspect checks under boxy" {
    try expectChecksCleanly("T.roc", module_source, .boxy);
}

test "issue 13749: local alias of a polymorphic constant read by Str.inspect checks under lss" {
    try expectChecksCleanly("T.roc", module_source, .lss);
}

test "issue 13749: local alias of a polymorphic constant inside an inspected block checks under boxy" {
    try expectChecksCleanly("U.roc", block_source, .boxy);
}

test "issue 13749: local alias of a polymorphic constant inside an inspected block checks under lss" {
    try expectChecksCleanly("U.roc", block_source, .lss);
}

test "issue 13749: local alias of a polymorphic constant inside a nested local function checks under boxy" {
    try expectChecksCleanly("N.roc", nested_source, .boxy);
}

test "issue 13749: local alias of a polymorphic constant inside a nested local function checks under lss" {
    try expectChecksCleanly("N.roc", nested_source, .lss);
}
