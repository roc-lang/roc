//! Regression test for https://github.com/roc-lang/roc/issues/13523.
//!
//! The innermost of a deep nest of closures calls a local procedure that
//! captures several values, so each of those values must be captured by every
//! closure the nest wraps around that call. No closure of the nest names the
//! closure nested in it, so only nesting carries those values outward.
//! Publishing those runtime captures must pass each needed value up the nest
//! once, not sweep every closure again for each level the values climb.

const std = @import("std");
const roc_target = @import("roc_target");
const check = @import("check");
const BuildEnv = @import("../compile_build.zig").BuildEnv;

const value_count = 8;

fn setupFailed(err: anytype) error{TestUnexpectedResult} {
    std.debug.print("building the test module failed: {s}\n", .{@errorName(err)});
    return error.TestUnexpectedResult;
}

/// A type module whose `run` nests `depth` closures around a call of a
/// local procedure that captures `value_count` values. Each closure returns
/// its argument and leaves the closure nested in it unused.
fn nest(allocator: std.mem.Allocator, depth: usize) std.mem.Allocator.Error![]u8 {
    var source: std.ArrayList(u8) = .empty;
    errdefer source.deinit(allocator);
    try source.appendSlice(allocator, "Nest := [].{\n    run : Str -> Str\n    run = |s| {\n");
    for (0..value_count) |i| try source.print(allocator, "        v{d} = \"${{s}}{d}\"\n", .{ i, i });
    try source.appendSlice(allocator, "        g = |x| \"");
    for (0..value_count) |i| try source.print(allocator, "${{v{d}}}", .{i});
    try source.appendSlice(allocator, "${x}\"\n");
    try source.appendSlice(allocator, "        f1 = |a1| {\n");
    for (2..depth) |level| try source.print(allocator, "        _f{d} = |a{d}| {{\n", .{ level, level });
    try source.print(allocator, "        _f{d} = |a{d}| g(a{d})\n", .{ depth, depth, depth });
    var level = depth - 1;
    while (level > 0) : (level -= 1) {
        try source.print(allocator, "        a{d}\n        }}\n", .{level});
    }
    try source.appendSlice(allocator, "        f1(s)\n    }\n}\n");
    return source.toOwnedSlice(allocator);
}

/// Check the nest as a type module and report how long publishing its
/// nested procedure sites took.
fn nestedProcSitesNs(depth: usize) error{ TestUnexpectedResult, OutOfMemory }!u64 {
    const gpa = std.testing.allocator;
    const io = std.testing.io;
    const source = try nest(gpa, depth);
    defer gpa.free(source);
    var tmp = std.testing.tmpDir(.{});
    defer tmp.cleanup();
    tmp.dir.writeFile(io, .{ .sub_path = "Nest.roc", .data = source }) catch |err| return setupFailed(err);
    const cwd = tmp.dir.realPathFileAlloc(io, ".", gpa) catch |err| return setupFailed(err);
    defer gpa.free(cwd);
    const path = tmp.dir.realPathFileAlloc(io, "Nest.roc", gpa) catch |err| return setupFailed(err);
    defer gpa.free(path);
    var build = BuildEnv.init(gpa, .single_threaded, 1, roc_target.RocTarget.detectNative(), cwd, io, .lss) catch |err| return setupFailed(err);
    defer build.deinit();
    build.detailed_monotype_diagnostics = true;
    build.build(path) catch |err| return setupFailed(err);
    const reports = build.drainReports() catch |err| return setupFailed(err);
    defer build.freeDrainedReports(reports);
    for (reports) |module_reports| for (module_reports.reports) |report| {
        std.debug.print("unexpected report: {s}\n", .{report.title});
        return error.TestUnexpectedResult;
    };
    const steps = build.getTimingInfo().checking_work.publication_steps;
    return steps.steps_ns[@backingInt(check.CheckedArtifact.PublicationTiming.Step.nested_proc_sites)];
}

test "issue 13523: runtime captures climb a deep closure nest once" {
    // Eight times the depth means eight times the captures to publish; work
    // that sweeps the whole nest once per level grows about sixty-four times.
    var small: u64 = std.math.maxInt(u64);
    var large: u64 = std.math.maxInt(u64);
    for (0..3) |_| {
        small = @min(small, try nestedProcSitesNs(100));
        large = @min(large, try nestedProcSitesNs(800));
    }
    if (large > small * 20) {
        std.debug.print("publishing nested procedure sites took {d}us at depth 100 and {d}us at depth 800\n", .{ small / 1000, large / 1000 });
        return error.RuntimeCapturePublicationGrewSuperlinearly;
    }
}
