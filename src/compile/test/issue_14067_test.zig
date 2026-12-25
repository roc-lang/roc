//! Regression test for https://github.com/roc-lang/roc/issues/14067.
//!
//! An uncalled local closure applies an arithmetic operator (`-Q` or `Q + Q`)
//! to a tag, so the open tag union `[Q, ..row]` carries an arithmetic
//! constraint held on its row tail. Checking such a module must succeed with
//! no errors under both specialization strategies, and post-check lowering
//! must keep the tag row's tail a tag row.
const std = @import("std");
const base = @import("base");
const roc_target = @import("roc_target");
const compile_build = @import("../compile_build.zig");
const BuildEnv = compile_build.BuildEnv;

const negate_source =
    \\a = {
    \\    _ = || -Q
    \\    {}
    \\}
    \\main! = |_| Ok(a)
    \\
;

const add_source =
    \\a = {
    \\    _ = || Q + Q
    \\    {}
    \\}
    \\main! = |_| Ok(a)
    \\
;

const Issue14067TestError = compile_build.InitError ||
    compile_build.BuildRootError ||
    std.Io.Dir.RealPathFileAllocError ||
    std.Io.Dir.WriteFileError ||
    error{TestExpectedEqual};

/// Check `source` under `strategy` and assert that no error is reported.
fn expectChecksCleanly(source: []const u8, strategy: base.SpecializationStrategy) Issue14067TestError!void {
    const gpa = std.testing.allocator;
    const io = std.testing.io;

    var tmp = std.testing.tmpDir(.{});
    defer tmp.cleanup();

    try tmp.dir.writeFile(io, .{ .sub_path = "main.roc", .data = source });

    const cwd = try tmp.dir.realPathFileAlloc(io, ".", gpa);
    defer gpa.free(cwd);
    const module_path = try tmp.dir.realPathFileAlloc(io, "main.roc", gpa);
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

test "issue 14067: negated tag in an uncalled local closure checks under boxy" {
    try expectChecksCleanly(negate_source, .boxy);
}

test "issue 14067: negated tag in an uncalled local closure checks under lss" {
    try expectChecksCleanly(negate_source, .lss);
}

test "issue 14067: added tags in an uncalled local closure check under boxy" {
    try expectChecksCleanly(add_source, .boxy);
}

test "issue 14067: added tags in an uncalled local closure check under lss" {
    try expectChecksCleanly(add_source, .lss);
}
