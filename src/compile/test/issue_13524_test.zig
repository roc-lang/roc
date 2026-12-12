//! Regression test for https://github.com/roc-lang/roc/issues/13524.
//!
//! Every exported one-line function must be published into the serialized
//! checked artifact once. An exported function's imported template closure
//! (and its checked procedure template) belongs in a single exported table, so
//! each additional exported one-line function may add at most
//! `max_bytes_per_export` bytes to the serialized artifact (the `.checked`
//! cache body). Storing the closure pools and template data a second time for
//! the same export costs roughly another 560 bytes per export and exceeds the
//! budget.

const std = @import("std");
const base = @import("base");
const check = @import("check");
const collections = @import("collections");
const roc_target = @import("roc_target");
const compile_build = @import("../compile_build.zig");
const BuildEnv = compile_build.BuildEnv;

const CompactWriter = collections.CompactWriter;
const CheckedModuleArtifact = check.CheckedArtifact.CheckedModuleArtifact;

/// Serialized artifact bytes one exported `fN = |x| x + N` may add.
const max_bytes_per_export: usize = 2400;

const SerializedArtifactBytesError = std.Io.Dir.WriteFileError ||
    std.Io.Dir.RealPathFileAllocError ||
    compile_build.InitError ||
    compile_build.BuildRootError ||
    error{ TestExpectedEqual, TestUnexpectedResult };

fn moduleSource(gpa: std.mem.Allocator, count: usize) std.mem.Allocator.Error![]u8 {
    var out: std.ArrayList(u8) = .empty;
    errdefer out.deinit(gpa);
    try out.appendSlice(gpa, "module [");
    for (0..count) |i| {
        if (i != 0) try out.appendSlice(gpa, ", ");
        try out.print(gpa, "f{d}", .{i});
    }
    try out.appendSlice(gpa, "]\n\n");
    for (0..count) |i| try out.print(gpa, "f{d} = |x| x + {d}\n", .{ i, i });
    return out.toOwnedSlice(gpa);
}

/// Check a module exporting `count` one-line functions and return the size of
/// its serialized checked artifact.
fn serializedArtifactBytes(count: usize) SerializedArtifactBytesError!usize {
    const gpa = std.testing.allocator;
    const io = std.testing.io;
    var tmp = std.testing.tmpDir(.{});
    defer tmp.cleanup();
    const source = try moduleSource(gpa, count);
    defer gpa.free(source);
    try tmp.dir.writeFile(io, .{ .sub_path = "Fns.roc", .data = source });
    const cwd = try tmp.dir.realPathFileAlloc(io, ".", gpa);
    defer gpa.free(cwd);
    const path = try tmp.dir.realPathFileAlloc(io, "Fns.roc", gpa);
    defer gpa.free(path);

    var build = try BuildEnv.init(gpa, .single_threaded, 1, roc_target.RocTarget.detectNative(), cwd, io, .lss);
    defer build.deinit();
    try build.build(path);
    const reports = try build.drainReports();
    defer build.freeDrainedReports(reports);
    for (reports) |module_reports| for (module_reports.reports) |report| {
        if (std.mem.eql(u8, report.title, "Module Header Deprecated")) continue;
        std.debug.print("unexpected report: {s}\n", .{report.title});
        return error.TestUnexpectedResult;
    };

    const artifact = build.findModuleByPath(path).?.semanticData().?.checked_artifact.?;
    try std.testing.expectEqual(count, artifact.exported_procedure_bindings.bindings.items().len);

    var arena = base.SingleThreadArena.init(gpa);
    defer arena.deinit();
    const aa = arena.allocator();
    var writer = CompactWriter.init();
    const header = try writer.appendAlloc(aa, CheckedModuleArtifact.Serialized);
    try header.serialize(artifact, aa, &writer);
    return writer.total_bytes;
}

test "issue 13524: each exported function is published into the checked artifact once" {
    const at_16 = try serializedArtifactBytes(16);
    const at_32 = try serializedArtifactBytes(32);
    const per_export = (at_32 - at_16) / 16;
    if (per_export > max_bytes_per_export) {
        std.debug.print(
            "serialized checked artifact grows by {d} bytes per exported one-line function (16 exports: {d} bytes, 32 exports: {d} bytes); budget is {d}\n",
            .{ per_export, at_16, at_32, max_bytes_per_export },
        );
    }
    try std.testing.expect(per_export <= max_bytes_per_export);
}
