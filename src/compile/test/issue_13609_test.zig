//! Regression for https://github.com/roc-lang/roc/issues/13609: a lambda's
//! procedure carries a readable debug name that ties it to the definition
//! containing it, under both specialization strategies.
//!
//! Expected: each lambda below has a debug name that starts with its
//! enclosing definition's name and says which lambda it is (for example
//! `scaled.lambda@...` or `scaled.{closure#0}`). Actual: with `.lss` the
//! lambda procedures have no debug name at all, and with `.boxy` every
//! lambda is named `boxy.lambda`.

const std = @import("std");
const lir = @import("lir");
const harness = @import("lower_to_lir_harness.zig");

const source =
    \\scaled : List(U64), U64 -> List(U64)
    \\scaled = |xs, k| xs.map(|x| x * k + 1)
    \\
    \\shifted : List(U64), U64 -> List(U64)
    \\shifted = |xs, k| xs.map(|x| x + k)
    \\
    \\main! = |args| {
    \\    n = args.len() + 1000
    \\    xs = List.repeat(3, n)
    \\    echo!((scaled(xs, n).len() + shifted(xs, n).len()).to_str())
    \\    Ok({})
    \\}
;

test "issue 13609: lambdas have debug names naming their enclosing definition (lss)" {
    try harness.runLoweredInspection(source, .{ .specialization_strategy = .lss }, expectLambdaDebugNames);
}

test "issue 13609: lambdas have debug names naming their enclosing definition (boxy)" {
    try harness.runLoweredInspection(source, .{ .specialization_strategy = .boxy }, expectLambdaDebugNames);
}

/// Some procedure other than the definition itself is named after each
/// enclosing definition: its lambda.
fn expectLambdaDebugNames(lowered: *const lir.CheckedPipeline.LoweredProgram) harness.LowerToLirHarnessError!void {
    const store = &lowered.lir_result.store;
    for ([_][]const u8{ "scaled", "shifted" }) |outer| {
        var found = false;
        for (0..store.getProcSpecs().len) |index| {
            const id: lir.LIR.LirProcSpecId = @fromBackingInt(@intCast(index));
            const name = store.procDebugName(id) orelse continue;
            if (name.len > outer.len and std.mem.startsWith(u8, name, outer)) found = true;
        }
        if (!found) {
            std.debug.print("no lambda debug name for `{s}`; procedure debug names:\n", .{outer});
            for (0..store.getProcSpecs().len) |index| {
                const id: lir.LIR.LirProcSpecId = @fromBackingInt(@intCast(index));
                std.debug.print("  {d}: {s}\n", .{ index, store.procDebugName(id) orelse "(none)" });
            }
        }
        try std.testing.expect(found);
    }
}
