//! Regression tests for https://github.com/roc-lang/roc/issues/14008.
//!
//! `both`'s where clause asks one type for two formats' `read` methods, which
//! checking rejects as a method conflict. Using `both` at a type that has the
//! first format's `read` reports that diagnostic and still lowers the program
//! (the rejected use becomes a checked runtime error) under both lowering
//! strategies. The conflict is the only report whether the annotation applies
//! both formats' where aliases itself or through a where alias of its own.

const std = @import("std");
const roc_target = @import("roc_target");
const compile_build = @import("../compile_build.zig");
const BuildEnv = compile_build.BuildEnv;
const expectLowersToLirWithOptions = @import("lower_to_lir_harness.zig").expectLowersToLirWithOptions;

const source =
    \\Formats := [].{
    \\    Left := [L].{
    \\        a.Readable : where [a.read : Left -> a]
    \\    }
    \\
    \\    Right := [R].{
    \\        a.Readable : where [a.read : Right -> a]
    \\    }
    \\
    \\    both : {} -> a where [a.Left.Readable, a.Right.Readable]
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
    \\main! = |_args| {
    \\    echo!("reached main")
    \\    Ok({})
    \\}
;

test "issue 14008: using a definition whose where clause asks for two formats' read reports the conflict and lowers (boxy)" {
    try expectLowersToLirWithOptions(source, .{ .allow_user_errors = true, .expected_report_title = "Type Mismatch", .specialization_strategy = .boxy });
}

test "issue 14008: using a definition whose where clause asks for two formats' read reports the conflict and lowers (lss)" {
    try expectLowersToLirWithOptions(source, .{ .allow_user_errors = true, .expected_report_title = "Type Mismatch", .specialization_strategy = .lss });
}

const formats_and_use =
    \\Thing := [T].{
    \\    read : Formats.Left -> Thing
    \\    read = |_| T
    \\}
    \\
    \\thing : Thing
    \\thing = Formats.both({})
    \\
;

const left_and_right =
    \\    Left := [L].{
    \\        a.Readable : where [a.read : Left -> a]
    \\    }
    \\
    \\    Right := [R].{
    \\        a.Readable : where [a.read : Right -> a]
    \\    }
    \\
;

test "issue 14008: a definition whose where clause applies two formats' read reports only the conflict" {
    try expectOnlyConflictReport("Formats := [].{\n" ++ left_and_right ++
        \\    both : {} -> a where [a.Left.Readable, a.Right.Readable]
        \\    both = |{}| crash "never called"
        \\}
        \\
        \\
    ++ formats_and_use);
}

test "issue 14008: a definition whose where alias applies two formats' read reports only the conflict" {
    try expectOnlyConflictReport("Formats := [].{\n" ++ left_and_right ++
        \\    a.Both : where [a.Left.Readable, a.Right.Readable]
        \\
        \\    both : {} -> a where [a.Both]
        \\    both = |{}| crash "never called"
        \\}
        \\
        \\
    ++ formats_and_use);
}

test "issue 14008: a definition whose where alias writes two read requirements reports only the conflict" {
    try expectOnlyConflictReport("Formats := [].{\n" ++ left_and_right ++
        \\    a.Both : where [a.read : Left -> a, a.read : Right -> a]
        \\
        \\    both : {} -> a where [a.Both]
        \\    both = |{}| crash "never called"
        \\}
        \\
        \\
    ++ formats_and_use);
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
