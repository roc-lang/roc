//! Regression test for https://github.com/roc-lang/roc/issues/13481.
//!
//! Every procedure-local LIR phase other than loop append promotion reads and
//! writes only its own procedure, so the procedure passes run as three
//! segments: every phase before loop append promotion shares one task per
//! procedure, loop append promotion runs alone because it reads the bodies of
//! the procedures a loop calls, and range proving shares its tasks with box
//! reuse. Each task runs every phase of its segment, so the tasks committed
//! are exactly the tasks of the segments led by `trmc`, `loop_append`, and
//! `box_reuse`. A separate segment for `tag_fusion`, for `scalarize` and
//! `prune_join_params`, or for `range` commits tasks beyond those.
const std = @import("std");
const builtin = @import("builtin");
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
    // Only debug builds run every phase of a segment on each of its procedures,
    // which is what makes a leading phase's count its segment's task count.
    // Other builds run a phase only on the procedures that admit it.
    if (builtin.mode != .debug) return error.SkipZigTest;

    var metrics: lir.CheckedPipeline.LirPassParallelMetrics = .{};
    try harness.expectLowersToLirWithOptions(app_body, .{
        .prove_ranges = true,
        .specialization_workers = 2,
        .lir_pass_parallel_metrics_out = &metrics,
    });
    const Phase = lir.CheckedPipeline.LirPassPhase;
    const by_phase = metrics.committed_by_phase;
    const segment_tasks = by_phase[@backingInt(Phase.trmc)] +
        by_phase[@backingInt(Phase.loop_append)] +
        by_phase[@backingInt(Phase.box_reuse)];
    try std.testing.expect(by_phase[@backingInt(Phase.trmc)] > 0);
    if (metrics.tasks_committed != segment_tasks) {
        std.debug.print("LIR passes committed {d} tasks; segments led by trmc, loop_append and box_reuse hold {d}\n", .{ metrics.tasks_committed, segment_tasks });
        for (by_phase, 0..) |count, index| {
            std.debug.print("  {s}: {d}\n", .{ @tagName(@as(Phase, @fromBackingInt(@intCast(index)))), count });
        }
    }
    try std.testing.expectEqual(segment_tasks, metrics.tasks_committed);
}
