//! Checking each generated stress program from `scaling_programs.zig` must
//! grow its allocations and its type store no faster than the program grows.
//!
//! These are deterministic stand-ins for the timings `src/check_bench`
//! measures: a superlinear path in the checker that allocates or creates
//! type variables as it goes fails here in every build mode. A path that only
//! repeats work over data it already has, without allocating, does not show
//! up in these counts.

const std = @import("std");
const Generator = @import("scaling_programs.zig").Generator;
const expectLinearGrowth = @import("growth.zig").expectLinearGrowth;
const TestEnv = @import("TestEnv.zig");

const sizes = [_]usize{ 64, 256, 1024 };

const Counts = struct {
    check: TestEnv.CheckAllocations,
    /// Type variables in the module's store once checking finishes.
    type_vars: usize,
};

const MeasureError = TestEnv.TestEnvError || std.Io.Writer.Error;

/// What checking the program `generator` writes at `size` allocated and left
/// in the type store.
fn measure(generator: Generator, size: usize) MeasureError!Counts {
    var source: std.Io.Writer.Allocating = .init(std.testing.allocator);
    defer source.deinit();
    try generator.write(&source.writer, size);

    var counter = std.testing.FailingAllocator.init(std.testing.allocator, .{});
    var check: TestEnv.CheckAllocations = undefined;
    var env = try TestEnv.initCountingCheckAllocations(&counter, "Test", source.written(), &check);
    defer env.deinit();
    try env.assertNoErrors();
    return .{ .check = check, .type_vars = env.checker.types.len() };
}

const GrowthError = MeasureError || error{TestUnexpectedGrowth};

fn expectLinearCounts(generator: Generator) GrowthError!void {
    var calls: [sizes.len]usize = undefined;
    var bytes: [sizes.len]usize = undefined;
    var type_vars: [sizes.len]usize = undefined;
    for (sizes, 0..) |size, i| {
        const counts = try measure(generator, size);
        calls[i] = counts.check.calls;
        bytes[i] = counts.check.bytes;
        type_vars[i] = counts.type_vars;
    }
    try expectLinearGrowth(.even, &sizes, &calls, "gen:{t} allocation calls while checking", .{generator});
    try expectLinearGrowth(.uneven, &sizes, &bytes, "gen:{t} bytes allocated while checking", .{generator});
    try expectLinearGrowth(.even, &sizes, &type_vars, "gen:{t} type variables", .{generator});
}

test "scaling programs: checking every generated program grows its counts linearly" {
    // Every generator is measured before failing, so one run names every
    // program that regressed.
    var failed = false;
    for (std.enums.values(Generator)) |generator| {
        expectLinearCounts(generator) catch |err| switch (err) {
            error.TestUnexpectedGrowth => failed = true,
            else => |e| return e,
        };
    }
    if (failed) return error.TestUnexpectedGrowth;
}
