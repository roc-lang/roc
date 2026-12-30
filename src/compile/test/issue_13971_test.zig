//! Regression test for https://github.com/roc-lang/roc/issues/13971.
//!
//! Leaving a loop result unread must not make the lifted program larger: each
//! of its expressions is one that lambda-set solving allocates a type column
//! for. Dropping the unread result is a decision about join parameters, which
//! LIR makes without cloning the function that holds the loop.
const std = @import("std");
const harness = @import("lower_to_lir_harness.zig");

/// `walk` carries two scalars through a loop. Apps differ only in `result`,
/// the expression that follows the loop.
fn app(comptime result: []const u8) []const u8 {
    return
    \\walk : List(U64), U64 -> U64
    \\walk = |items, limit| {
    \\    var $sum = 0.U64
    \\    var $steps = 0.U64
    \\    while $steps < limit {
    \\        item = List.get(items, $steps) ?? 0
    \\        if item == 7 {
    \\            break
    \\        }
    \\        $sum = $sum.plus_wrap(item.bitwise_xor(limit))
    \\        $steps = $steps.plus_wrap(1)
    \\    }
    \\
    ++ "    " ++ result ++ "\n" ++
        \\}
        \\
        \\main! = |args| {
        \\    echo!(walk(List.repeat(3, args.len()), args.len()).to_str())
        \\    Ok({})
        \\}
    ;
}

/// The number of expressions in the lifted program that optimized lowering
/// hands to lambda-set solving.
fn liftedExprCount(app_body: []const u8) harness.LowerToLirHarnessError!usize {
    var lifted_exprs: usize = 0;
    try harness.expectLowersToLirWithOptions(app_body, .{
        .inline_mode = .wrappers,
        .lifted_expr_count_out = &lifted_exprs,
    });
    return lifted_exprs;
}

test "issue 13971: an unread loop result does not grow the lifted program" {
    const both_read = try liftedExprCount(comptime app("$sum.bitwise_xor($steps)"));
    const steps_unread = try liftedExprCount(comptime app("$sum"));

    // The app that reads only `$sum` has fewer source expressions than the app
    // that reads both results, so its lifted program is no larger.
    if (steps_unread > both_read) {
        std.debug.print(
            "lifted program held {d} expressions with both loop results read and {d} with one unread\n",
            .{ both_read, steps_unread },
        );
        return error.UnreadLoopResultGrewLiftedProgram;
    }
}
