//! Regression test for https://github.com/roc-lang/roc/issues/13708.
//!
//! `lift` is unannotated and returns a record of two closures, each calling
//! both functions of its polymorphic argument. Checking a module whose
//! constant `c_lifted` applies `lift` to a record of identity functions must
//! finish compile-time evaluation under the Boxy strategy without crashing
//! and report no errors.
const std = @import("std");
const roc_target = @import("roc_target");
const compile_build = @import("../compile_build.zig");
const BuildEnv = compile_build.BuildEnv;

test "issue 13708: an unannotated polymorphic closure-record lift constant checks cleanly under boxy" {
    const gpa = std.testing.allocator;
    const io = std.testing.io;
    var tmp_dir = std.testing.tmpDir(.{});
    defer tmp_dir.cleanup();

    try tmp_dir.dir.writeFile(io, .{ .sub_path = "Repro.roc", .data =
        \\Repro := [].{}
        \\
        \\c_pair = { f: |x| x, g: |x| x }
        \\lift = |ops| { f: |x| (ops.f)((ops.g)(x)), g: |x| (ops.g)((ops.f)(x)) }
        \\c_lifted = lift(c_pair)
        \\
        \\expect (c_lifted.g)("m") == "m"
    });

    const cwd = try tmp_dir.dir.realPathFileAlloc(io, ".", gpa);
    defer gpa.free(cwd);
    const module_path = try tmp_dir.dir.realPathFileAlloc(io, "Repro.roc", gpa);
    defer gpa.free(module_path);

    var build_env = try BuildEnv.init(gpa, .single_threaded, 1, roc_target.RocTarget.detectNative(), cwd, io, .boxy);
    defer build_env.deinit();

    try build_env.build(module_path);

    const drained = try build_env.drainReports();
    defer build_env.freeDrainedReports(drained);

    var errors: usize = 0;
    for (drained) |module_reports| {
        for (module_reports.reports) |report| {
            switch (report.severity) {
                .runtime_error, .fatal => {
                    var rendered: std.Io.Writer.Allocating = .init(gpa);
                    defer rendered.deinit();
                    try report.render(&rendered.writer, .markdown);
                    std.debug.print("unexpected report:\n{s}\n", .{rendered.written()});
                    errors += 1;
                },
                .warning => {},
            }
        }
    }
    try std.testing.expectEqual(@as(usize, 0), errors);
}
