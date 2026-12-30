//! Regression test for https://github.com/roc-lang/roc/issues/15156.
//!
//! A program that folds over a numeric range, compiled by the LLVM backend and
//! run in process, returns the range's items.

const std = @import("std");
const builtin = @import("builtin");

const Inspected = @import("../inspected.zig");

fn expectLlvm(source: []const u8, expected: []const u8) (Inspected.Error || error{ SkipZigTest, TestExpectedEqual })!void {
    if (comptime builtin.os.tag == .freestanding) return error.SkipZigTest;

    const allocator = std.testing.allocator;
    var compiled = try Inspected.compileInspectedProgramWithOptions(allocator, std.testing.io, .expr, source, &.{}, .{ .wasm = .skip });
    defer compiled.deinit(allocator);

    const actual = try Inspected.llvmEvaluatorInspectedStr(allocator, &compiled.lowered);
    defer allocator.free(actual);
    try std.testing.expectEqualStrings(expected, actual);
}

test "issue 15156: LLVM exclusive I64 range iterates negative and positive values" {
    try expectLlvm(
        "Iter.fold(((-2.I64)..<2.I64).iter(), [], |acc, item| acc.append(item))",
        "[-2, -1, 0, 1]",
    );
}

test "issue 15156: LLVM inclusive ranges stop at the highest value" {
    try expectLlvm(
        \\{
        \\    count = |range| Iter.fold(range.iter(), 0.U64, |acc, _| acc + 1)
        \\    (
        \\        count(U8.highest..=U8.highest),
        \\        count(I8.highest..=I8.highest),
        \\        count(U16.highest..=U16.highest),
        \\        count(I16.highest..=I16.highest),
        \\        count(U32.highest..=U32.highest),
        \\        count(I32.highest..=I32.highest),
        \\        count(U64.highest..=U64.highest),
        \\        count(I64.highest..=I64.highest),
        \\        count(U128.highest..=U128.highest),
        \\        count(I128.highest..=I128.highest),
        \\        count(Dec.highest..=Dec.highest),
        \\        count((Dec.highest - 0.5)..=Dec.highest),
        \\        count((Dec.highest - 1.0)..=Dec.highest),
        \\    )
        \\}
    ,
        "(1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 2)",
    );
}
