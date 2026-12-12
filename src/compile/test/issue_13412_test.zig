//! Regression test for https://github.com/roc-lang/roc/issues/13412.
//!
//! Lambda-set instance discovery places each occurrence of a binding group
//! into one of the group's instances. Here `apply` is instantiated once per
//! handler, and each handler gives it a distinct instance: the same wrapper
//! lambda, capturing a different handler. Placing those occurrences must
//! not compare each one against every instance found before it, so the
//! number of whole-occurrence comparisons grows linearly with the handlers.
const std = @import("std");
const lir = @import("lir");
const harness = @import("lower_to_lir_harness.zig");

fn comparisons(handlers: usize) harness.LowerToLirHarnessError!usize {
    const gpa = std.testing.allocator;
    var source: std.ArrayList(u8) = .empty;
    defer source.deinit(gpa);
    try source.appendSlice(gpa,
        \\wrap : (U64 -> U64) -> (U64 -> U64)
        \\wrap = |f| |x| f(x)
        \\
        \\apply : (U64 -> U64) -> U64
        \\apply = |g| g(1)
        \\
        \\main! = |_args| {
        \\
    );
    for (0..handlers) |index| try source.print(gpa, "    total{d} = apply(wrap(|x| x + {d}))\n", .{ index, index });
    try source.appendSlice(gpa, "    echo!((0");
    for (0..handlers) |index| try source.print(gpa, " + total{d}", .{index});
    try source.appendSlice(gpa, ").to_str())\n    Ok({})\n}\n");

    var metrics: lir.CheckedPipeline.WorkMetrics = .{};
    try harness.expectLowersToLirWithOptions(source.items, .{ .work_metrics_out = &metrics });
    return metrics.lambda_instance_comparisons;
}

test "issue 13412: lambda-set instance discovery compares occurrences linearly" {
    const at_16 = try comparisons(16);
    const at_32 = try comparisons(32);
    const at_64 = try comparisons(64);

    const first_stretch = at_32 - at_16;
    const second_stretch = at_64 - at_32;
    if (second_stretch > first_stretch * 5 / 2) {
        std.debug.print(
            "lambda-set instance discovery made {d}, {d} and {d} occurrence comparisons for 16, 32 and 64 handlers\n",
            .{ at_16, at_32, at_64 },
        );
        return error.InstanceComparisonsGrewSuperlinearly;
    }
}
