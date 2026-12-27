//! Regression tests for https://github.com/roc-lang/roc/issues/14083.
//!
//! An operator used on a function is rejected where it is checked, before its
//! operands are related. The rejected operator is a checked crash that first
//! evaluates its operands, so the program still lowers under both
//! specialization strategies, whichever operator it is and whichever side the
//! function is on.

const std = @import("std");
const base = @import("base");
const harness = @import("lower_to_lir_harness.zig");

/// Lower a program that performs each of `operations` in a function of its own,
/// so that no rejected operator makes another one unreachable. Each is reported
/// once.
fn expectRejectedOperationsLower(comptime operations: []const []const u8, title: []const u8) harness.LowerToLirHarnessError!void {
    comptime var definitions: []const u8 = "f = |a| a\n";
    comptime var calls: []const u8 = "";
    inline for (operations, 0..) |operation, index| {
        const name = std.fmt.comptimePrint("operation_{d}", .{index});
        definitions = definitions ++ name ++ " = |_| " ++ operation ++ "\n";
        calls = calls ++ "    _ = " ++ name ++ "({})\n";
    }
    for ([_]base.SpecializationStrategy{ .lss, .boxy }) |strategy| {
        try harness.expectLowersToLirWithOptions(definitions ++ "main! = |_args| {\n" ++ calls ++ "    Ok({})\n}\n", .{
            .specialization_strategy = strategy,
            .allow_user_errors = true,
            .expected_report_title = title,
            .expected_report_count = operations.len,
        });
    }
}

test "issue 14083: every operator lowers when it is used on a function" {
    try expectRejectedOperationsLower(&.{
        "f + 5.U8",        "5.U8 + f",
        "f - 5.U8",        "5.U8 - f",
        "f * 5.U8",        "5.U8 * f",
        "f / 5.U8",        "5.U8 / f",
        "f // 5.U8",       "5.U8 // f",
        "f % 5.U8",        "5.U8 % f",
        "f < 5.U8",        "5.U8 < f",
        "f > 5.U8",        "5.U8 > f",
        "f <= 5.U8",       "5.U8 <= f",
        "f >= 5.U8",       "5.U8 >= f",
        "f..<5.U8",        "5.U8..<f",
        "f..=5.U8",        "5.U8..=f",
        "f and Bool.True", "Bool.True and f",
        "f or Bool.True",  "Bool.True or f",
        "-f",              "!f",
        "f ?? 5.U8",       "f?",
    }, "Operator Used On Function");
}

test "issue 14083: == and != lower when they compare a function" {
    try expectRejectedOperationsLower(&.{ "f == 5.U8", "5.U8 == f", "f != 5.U8", "5.U8 != f" }, "Type Does Not Support Equality");
}
