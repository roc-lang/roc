//! Regression test for https://github.com/roc-lang/roc/issues/13755.
//!
//! A module annotates `c` with a tag union naming an undeclared type, and
//! reads `r`, a polymorphic constant holding a numeral inside a tag, as `x`.
//! Checking it with the Boxy strategy reports the undeclared type instead of
//! letting an erroneous checked type reach Boxy lowering.
const std = @import("std");
const roc_target = @import("roc_target");
const compile_build = @import("../compile_build.zig");
const BuildEnv = compile_build.BuildEnv;

/// Every error the setup of a checked build can return.
const BuildError = std.Io.Dir.WriteFileError ||
    std.Io.Dir.RealPathFileAllocError ||
    compile_build.InitError ||
    std.mem.Allocator.Error;

fn undeclaredTypeReports(source: []const u8) BuildError!usize {
    const gpa = std.testing.allocator;
    const io = std.testing.io;
    var tmp_dir = std.testing.tmpDir(.{});
    defer tmp_dir.cleanup();

    try tmp_dir.dir.writeFile(io, .{ .sub_path = "repro.roc", .data = source });

    const cwd = try tmp_dir.dir.realPathFileAlloc(io, ".", gpa);
    defer gpa.free(cwd);
    const main_path = try tmp_dir.dir.realPathFileAlloc(io, "repro.roc", gpa);
    defer gpa.free(main_path);

    var build_env = try BuildEnv.init(gpa, .single_threaded, 1, roc_target.RocTarget.detectNative(), cwd, io, .boxy);
    defer build_env.deinit();

    build_env.build(main_path) catch {};

    const drained = try build_env.drainReports();
    defer build_env.freeDrainedReports(drained);

    var undeclared_type_reports: usize = 0;
    for (drained) |module_reports| {
        for (module_reports.reports) |report| {
            if (std.mem.eql(u8, report.title, "Undeclared Type")) undeclared_type_reports += 1;
        }
    }
    return undeclared_type_reports;
}

test "issue 13755: boxy reports an undeclared type in a tag-union annotation next to a read polymorphic constant" {
    try std.testing.expectEqual(@as(usize, 1), try undeclaredTypeReports(
        \\r = Ok(3)
        \\c : [Foo(Bad)]
        \\x = r
        \\
    ));
}

test "issue 13755: boxy reports an undeclared type in the annotation of a value next to a read polymorphic constant" {
    try std.testing.expectEqual(@as(usize, 1), try undeclaredTypeReports(
        \\r = Ok(3)
        \\c : [Foo(Bad)]
        \\c = Foo(1)
        \\x = r
        \\
    ));
}

test "issue 13755: boxy reports an undeclared type in an annotation the value's type never reaches" {
    try std.testing.expectEqual(@as(usize, 1), try undeclaredTypeReports(
        \\r = Ok(3)
        \\c : [Foo(Bad), Baz]
        \\c = Baz
        \\x = r
        \\
    ));
}
