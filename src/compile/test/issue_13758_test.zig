//! Regression test for https://github.com/roc-lang/roc/issues/13758.
//!
//! A definition whose type holds a cycle, such as `f = |_| f`, has an infinite
//! type. Checking a module that uses the definition with the Boxy strategy
//! reports the infinite types (and any other errors) instead of letting the
//! rejected cycle reach Boxy lowering.
const std = @import("std");
const roc_target = @import("roc_target");
const compile_build = @import("../compile_build.zig");
const BuildEnv = compile_build.BuildEnv;

const ReportCounts = struct { infinite: usize, not_in_scope: usize };

/// Every error the setup of a checked build can return.
const BuildError = std.Io.Dir.WriteFileError ||
    std.Io.Dir.RealPathFileAllocError ||
    compile_build.InitError ||
    std.mem.Allocator.Error;

fn checkWithBoxy(source: []const u8) BuildError!ReportCounts {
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

    var counts: ReportCounts = .{ .infinite = 0, .not_in_scope = 0 };
    for (drained) |module_reports| {
        for (module_reports.reports) |report| {
            if (std.mem.eql(u8, report.title, "Infinite Type")) counts.infinite += 1;
            if (std.mem.eql(u8, report.title, "Name Not In Scope")) counts.not_in_scope += 1;
        }
    }
    return counts;
}

test "issue 13758: boxy reports an infinite type whose cycle reaches a runtime error's type" {
    const counts = try checkWithBoxy(
        \\module [g]
        \\
        \\f = |_| f
        \\g = (f, h)
        \\
    );
    try std.testing.expectEqual(@as(usize, 2), counts.infinite);
    try std.testing.expectEqual(@as(usize, 1), counts.not_in_scope);
}

test "issue 13758: boxy reports an infinite type on a name a destructuring definition binds" {
    const counts = try checkWithBoxy(
        \\module [v0]
        \\
        \\(v2, _) = (1, 1)
        \\v0 = v2(v2, undef)
        \\
    );
    try std.testing.expectEqual(@as(usize, 1), counts.infinite);
    try std.testing.expectEqual(@as(usize, 1), counts.not_in_scope);
}
