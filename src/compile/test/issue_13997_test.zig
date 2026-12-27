//! Regression test for https://github.com/roc-lang/roc/issues/13997.
//!
//! An insertion sort over 16-element blocks nests three `while` loops. The
//! range prover's work on it must grow in proportion to the program it
//! models: wrapping the innermost loop in one or two more loops of the same
//! kind may not multiply the sum-refresh closure work per modeled statement.
//! The cost counted is `closure_relaxations`, the fact and sum relaxations
//! the prover's sum refreshes run, which is where `roc build` spends its
//! time on this program.

const std = @import("std");
const lir = @import("lir");
const harness = @import("lower_to_lir_harness.zig");

/// The innermost loop of the sort on its own.
const one_loop =
    \\shift : List(I32), U64, U64, I32 -> List(I32)
    \\shift = |src, i, j, key| {
    \\    var $dst = src
    \\    var $k = j
    \\    while $k > 0 and ($dst.get(i + $k - 1) ?? 0.I32) > key {
    \\        prev = $dst.get(i + $k - 1) ?? 0.I32
    \\        $dst = $dst.set(i + $k, prev) ?? $dst
    \\        $k = $k - 1
    \\    }
    \\    $dst.set(i + $k, key) ?? $dst
    \\}
    \\
    \\main! = |args| {
    \\    _ = shift([1.I32, 2, 3, 4], args.len(), 3, 2)
    \\    Ok({})
    \\}
;

/// The sort of one block: the innermost loop inside the loop over the block.
const two_loops =
    \\sort : List(I32), U64 -> List(I32)
    \\sort = |src, i| {
    \\    var $dst = src
    \\    var $j = 1
    \\    while $j < 16 {
    \\        key = $dst.get(i + $j) ?? 0.I32
    \\        var $k = $j
    \\        while $k > 0 and ($dst.get(i + $k - 1) ?? 0.I32) > key {
    \\            prev = $dst.get(i + $k - 1) ?? 0.I32
    \\            $dst = $dst.set(i + $k, prev) ?? $dst
    \\            $k = $k - 1
    \\        }
    \\        $dst = $dst.set(i + $k, key) ?? $dst
    \\        $j = $j + 1
    \\    }
    \\    $dst
    \\}
    \\
    \\main! = |args| {
    \\    _ = sort([1.I32, 2, 3, 4], args.len())
    \\    Ok({})
    \\}
;

/// The issue's reproducer: the block sort inside the loop over blocks.
const three_loops =
    \\sort16 : List(I32) -> List(I32)
    \\sort16 = |src| {
    \\    n = src.len()
    \\    var $dst = src
    \\    var $i = 0
    \\    while $i + 16 <= n {
    \\        var $j = 1
    \\        while $j < 16 {
    \\            key = $dst.get($i + $j) ?? 0.I32
    \\            var $k = $j
    \\            while $k > 0 and ($dst.get($i + $k - 1) ?? 0.I32) > key {
    \\                prev = $dst.get($i + $k - 1) ?? 0.I32
    \\                $dst = $dst.set($i + $k, prev) ?? $dst
    \\                $k = $k - 1
    \\            }
    \\            $dst = $dst.set($i + $k, key) ?? $dst
    \\            $j = $j + 1
    \\        }
    \\        $i = $i + 16
    \\    }
    \\    $dst
    \\}
    \\
    \\main! = |_| {
    \\    var $src = [1.I32, 2, 3, 4]
    \\    _ = sort16($src)
    \\    Ok({})
    \\}
;

/// The range prover's work on `app`, lowered the way an optimized build
/// (`--opt=speed`) lowers it, summed over the app's procedures.
fn proverWork(app: []const u8) harness.LowerToLirHarnessError!lir.RangeProve.WorkStats {
    var metrics: lir.CheckedPipeline.WorkMetrics = .{};
    try harness.expectLowersToLirWithOptions(app, .{
        .inline_mode = .wrappers,
        .optimized_lir = true,
        .prove_ranges = true,
        .work_metrics_out = &metrics,
    });
    return metrics.range_prove;
}

test "issue 13997: range proving nested while loops does work proportional to the statements it models" {
    const base = try proverWork(one_loop);
    try std.testing.expect(base.statements != 0);

    inline for (.{ .{ "two", two_loops }, .{ "three", three_loops } }) |case| {
        const nested = try proverWork(case[1]);
        // Relaxations per modeled statement may at most quadruple from the
        // single loop to the nested ones:
        // nested.relax / nested.stmts <= 4 * base.relax / base.stmts.
        const within = nested.closure_relaxations * base.statements <=
            4 * base.closure_relaxations * nested.statements;
        if (!within) std.debug.print(
            "range prover grew superlinearly with {s} nested loops: one loop modeled {d} statements " ++
                "with {d} closure relaxations ({d} capped refreshes); {s} loops modeled {d} statements " ++
                "with {d} closure relaxations ({d} capped refreshes)\n",
            .{
                case[0], base.statements,   base.closure_relaxations,   base.capped_refreshes,
                case[0], nested.statements, nested.closure_relaxations, nested.capped_refreshes,
            },
        );
        try std.testing.expect(within);
    }
}

/// The loop shape of the issue's second reproducer, a stream cipher's block
/// loop: an inner loop writes each word of a 64-byte block. Within a block,
/// the fail arm of every bounds test contradicts the outer loop's margin
/// test only through a cycle of facts among the offsets (`off + 64 <= n`,
/// the offset read at or past `n`, and the read below `off + 64`), whose
/// bounds no relaxation crosses.
const block_loop =
    \\xor_blocks : List(U8) -> List(U8)
    \\xor_blocks = |src| {
    \\    n = src.len()
    \\    var $dst = List.repeat(0.U8, n)
    \\    var $off = 0
    \\    while $off + 64 <= n {
    \\        var $k = 0
    \\        while $k < 16 {
    \\            b_off = $off + $k * 4
    \\            b = src.get(b_off + 3) ?? 0.U8
    \\            $dst = $dst.set(b_off, b) ?? $dst
    \\            $k = $k + 1
    \\        }
    \\        $off = $off + 64
    \\    }
    \\    $dst
    \\}
    \\
    \\main! = |args| {
    \\    _ = xor_blocks(List.repeat(1.U8, args.len()))
    \\    Ok({})
    \\}
;

test "issue 13997: range proving a block loop's contradicted fail arms does work proportional to the statements it models" {
    const base = try proverWork(one_loop);
    const blocks = try proverWork(block_loop);
    try std.testing.expect(blocks.statements != 0);
    // Relaxations per modeled statement may at most quadruple from the
    // single loop to the block loop.
    const within = blocks.closure_relaxations * base.statements <=
        4 * base.closure_relaxations * blocks.statements;
    if (!within) std.debug.print(
        "range prover grew superlinearly on the block loop: one loop modeled {d} statements with {d} " ++
            "closure relaxations; the block loop modeled {d} statements with {d} closure relaxations " ++
            "({d} capped refreshes)\n",
        .{ base.statements, base.closure_relaxations, blocks.statements, blocks.closure_relaxations, blocks.capped_refreshes },
    );
    try std.testing.expect(within);
}
