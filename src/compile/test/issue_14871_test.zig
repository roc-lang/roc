//! Regression test for https://github.com/roc-lang/roc/issues/14871.
//!
//! `a.Both` writes two `read` requirements no type can meet at once, so the
//! where alias declares nothing and `both`, which applies it, is erroneous.
//! Building the module reports only the conflict: `thing`, which uses `both`,
//! is retired rather than evaluated at compile time.

const std = @import("std");
const roc_target = @import("roc_target");
const compile_build = @import("../compile_build.zig");
const BuildEnv = compile_build.BuildEnv;

test "issue 14871: a definition whose where alias writes two conflicting read requirements reports only the conflict" {
    try expectOnlyConflictReport(
        \\Formats := [].{
        \\    Left := [L].{}
        \\    Right := [R].{}
        \\
        \\    a.Both : where [a.read : Left -> a, a.read : Right -> a]
        \\
        \\    both : {} -> a where [a.Both]
        \\    both = |{}| crash "never called"
        \\}
        \\
        \\Thing := [T].{
        \\    read : Formats.Left -> Thing
        \\    read = |_| T
        \\}
        \\
        \\thing : Thing
        \\thing = Formats.both({})
        \\
    );
}

const BuildTestError = compile_build.InitError || compile_build.BuildRootError ||
    std.Io.Dir.WriteFileError || std.Io.Dir.RealPathFileAllocError ||
    error{ TestExpectedEqual, TestUnexpectedResult };

/// Build `module_body` as a module under Boxy lowering and require that its only
/// error report is the one "Type Mismatch" for the method conflict: every use
/// of the rejected definition is retired rather than evaluated.
fn expectOnlyConflictReport(module_body: []const u8) BuildTestError!void {
    const gpa = std.testing.allocator;
    const io = std.testing.io;
    var tmp = std.testing.tmpDir(.{});
    defer tmp.cleanup();
    const module_source = try std.mem.concat(gpa, u8, &.{ "module []\n\n", module_body });
    defer gpa.free(module_source);
    try tmp.dir.writeFile(io, .{ .sub_path = "Repro.roc", .data = module_source });
    const cwd = try tmp.dir.realPathFileAlloc(io, ".", gpa);
    defer gpa.free(cwd);
    const path = try tmp.dir.realPathFileAlloc(io, "Repro.roc", gpa);
    defer gpa.free(path);

    var build = try BuildEnv.init(gpa, .single_threaded, 1, roc_target.RocTarget.detectNative(), cwd, io, .boxy);
    defer build.deinit();
    try build.build(path);
    const reports = try build.drainReports();
    defer build.freeDrainedReports(reports);

    var conflicts: usize = 0;
    var other_errors: usize = 0;
    for (reports) |module_reports| {
        for (module_reports.reports) |report| {
            if (std.mem.eql(u8, report.title, "Type Mismatch")) {
                conflicts += 1;
            } else if (report.severity != .warning) {
                std.debug.print("unexpected report: {s}\n", .{report.title});
                other_errors += 1;
            }
        }
    }
    try std.testing.expectEqual(@as(usize, 0), other_errors);
    try std.testing.expectEqual(@as(usize, 1), conflicts);
}
