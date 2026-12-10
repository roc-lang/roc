//! Regression test for https://github.com/roc-lang/roc/issues/13325.
//!
//! A chain of functions in which each one calls the next twice, as in
//! `f_1 = |x| f_0(x) + f_0(x + 1)`, must lower to LIR whose size grows
//! linearly with the chain's depth. Only small call-through and low-level
//! wrappers may be substituted at every call site, so lengthening the chain
//! by one level adds a bounded amount of code rather than doubling it.
const std = @import("std");
const layout = @import("layout");
const lir = @import("lir");
const harness = @import("lower_to_lir_harness.zig");

/// An app whose `main!` calls `f_{depth - 1}`, where `f_0` is one arithmetic
/// expression and every later `f_i` calls `f_{i - 1}` twice.
fn chainApp(comptime depth: usize) []const u8 {
    @setEvalBranchQuota(100_000);
    var source: []const u8 =
        \\f_0 : I64 -> I64
        \\f_0 = |x| x * 3 + 1
        \\
        \\
    ;
    for (1..depth) |i| {
        source = source ++ std.fmt.comptimePrint(
            "f_{d} : I64 -> I64\nf_{d} = |x| f_{d}(x) + f_{d}(x + 1)\n\n",
            .{ i, i, i - 1, i - 1 },
        );
    }
    return source ++ std.fmt.comptimePrint(
        \\main! = |args| {{
        \\    x = args.len().to_i64_wrap()
        \\    echo!(f_{d}(x).to_str())
        \\    Ok({{}})
        \\}}
    , .{depth - 1});
}

var measured_statements: usize = 0;

/// Count the reachable statements of every procedure in the lowered program.
fn countStatements(store: *const lir.LirStore, _: *const layout.Store) harness.LowerToLirHarnessError!void {
    var total: usize = 0;
    for (store.getProcSpecs()) |proc| {
        var walk = try lir.BodyClone.ReachableStmts.init(store, proc.body.get() orelse continue);
        defer walk.deinit();
        while (try walk.next()) |_| total += 1;
    }
    measured_statements = total;
}

/// Lower the app the way an optimized build does, with wrapper inlining, and
/// report the number of LIR statements in the result.
fn lirStatementCount(app_body: []const u8) harness.LowerToLirHarnessError!usize {
    measured_statements = 0;
    try harness.expectLirInspectionWithOptions(app_body, .{ .inline_mode = .wrappers }, countStatements);
    return measured_statements;
}

test "issue 13325: a chain of functions that each call the next twice lowers to linear-size LIR" {
    const at_four = try lirStatementCount(comptime chainApp(4));
    const at_six = try lirStatementCount(comptime chainApp(6));
    const at_eight = try lirStatementCount(comptime chainApp(8));

    try std.testing.expect(at_six > at_four);
    const first_stretch = at_six - at_four;
    const second_stretch = at_eight - at_six;
    if (second_stretch > first_stretch * 2) {
        std.debug.print(
            "lowered program held {d}, {d} and {d} statements at depths 4, 6 and 8\n",
            .{ at_four, at_six, at_eight },
        );
        return error.LirGrewSuperlinearly;
    }
}
