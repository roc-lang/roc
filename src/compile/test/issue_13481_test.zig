//! Regression test for https://github.com/roc-lang/roc/issues/13481.
//!
//! Every procedure-local LIR phase other than loop append promotion reads and
//! writes only its own procedure, so the procedure passes run as three
//! segments: every phase before loop append promotion shares one task per
//! procedure, loop append promotion runs alone because it reads the bodies of
//! the procedures a loop calls, and range proving shares its tasks with box
//! reuse. Each committed task counts under the first phase of its segment, so
//! the phases that lead tasks are exactly `trmc`, `loop_append` and `range`. A
//! separate segment for `tag_fusion`, for `scalarize` and `prune_join_params`,
//! or for `box_reuse` makes another phase lead tasks.
const std = @import("std");
const lir = @import("lir");
const harness = @import("lower_to_lir_harness.zig");

const app_body =
    \\Shape : [Circle(U64), Rect(U64, U64)]
    \\
    \\area : Shape -> U64
    \\area = |shape|
    \\    match shape {
    \\        Circle(r) => r * r * 3
    \\        Rect(w, h) => w * h
    \\    }
    \\
    \\pick : U64 -> Shape
    \\pick = |n| if n > 2 { Circle(n) } else { Rect(n, n + 1) }
    \\
    \\total : List(U64) -> U64
    \\total = |items| {
    \\    var $sum = 0
    \\    for item in items {
    \\        $sum = $sum + area(pick(item))
    \\    }
    \\    $sum
    \\}
    \\
    \\main! = |_args| {
    \\    echo!(total([1, 2, 3, 4]).to_str())
    \\    Ok({})
    \\}
;

test "issue 13481: procedure passes before and after loop append promotion each share one task per procedure" {
    var metrics: lir.CheckedPipeline.LirPassParallelMetrics = .{};
    try harness.expectLowersToLirWithOptions(app_body, .{
        .prove_ranges = true,
        .specialization_workers = 2,
        .lir_pass_parallel_metrics_out = &metrics,
    });
    const Phase = lir.CheckedPipeline.LirPassPhase;
    var led: u64 = 0;
    for (metrics.committed_by_leader, 0..) |count, index| {
        const phase: Phase = @fromBackingInt(@intCast(index));
        const leads = switch (phase) {
            .trmc, .loop_append, .range => true,
            .branch_expectation, .tag_fusion, .prune_join_params, .scalarize, .box_reuse => false,
        };
        errdefer std.debug.print("LIR pass segments led by {s} committed {d} tasks\n", .{ @tagName(phase), count });
        try std.testing.expectEqual(leads, count > 0);
        led += count;
    }
    try std.testing.expectEqual(metrics.tasks_committed, led);
}
