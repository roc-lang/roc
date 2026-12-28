//! A string pattern that matches but whose branch then fails (its guard is
//! false, or another column of the same branch misses) must let `match`
//! continue with the next branch, including later string patterns that also
//! match the same string.
//! Repro for https://github.com/roc-lang/roc/issues/13425
const std = @import("std");
const eval = @import("eval");

const helpers = eval.test_helpers;

fn expectInspected(source: []const u8, expected: []const u8) (helpers.Error || error{TestExpectedEqual})!void {
    const alloc = std.testing.allocator;
    var compiled = try helpers.compileInspectedProgramForTarget(alloc, std.testing.io, .module, source, &.{}, .native);
    defer compiled.deinit(alloc);
    try std.testing.expectEqual(@as(usize, 0), compiled.resources.checker.problems.problems.items.len);
    const out = try helpers.lirInterpreterInspectedStr(alloc, &compiled.lowered);
    defer alloc.free(out);
    try std.testing.expectEqualStrings(expected, out);
}

test "issue 13425: failed guard on a string pattern continues with later string patterns" {
    try expectInspected(
        \\f : Str, U64 -> U64
        \\f = |s, k| match s {
        \\    "a${_}" if k == 0 => 1
        \\    "${_}b" => 2
        \\    _ => 3
        \\}
        \\
        \\main = f("ab", 1)
        \\
    , "2");
}

test "issue 13425: failed later column after a string pattern continues with later string patterns" {
    try expectInspected(
        \\f : (Str, U64) -> U64
        \\f = |x| match x {
        \\    ("${_}", 0) => 0
        \\    ("", 7) => 1
        \\    _ => 2
        \\}
        \\
        \\main = f(("", 7))
        \\
    , "1");
}

test "issue 13425: failed guard between a string literal and an overlapping capture pattern" {
    try expectInspected(
        \\f : Str, U64 -> U64
        \\f = |s, k| match s {
        \\    "ab" if k == 0 => 1
        \\    "a${_}" => 2
        \\    _ => 3
        \\}
        \\
        \\g : Str, U64 -> U64
        \\g = |s, k| match s {
        \\    "a${_}" if k == 0 => 1
        \\    "ab" => 2
        \\    _ => 3
        \\}
        \\
        \\main = (f("ab", 1), g("ab", 1), f("ab", 0), g("ac", 1))
        \\
    , "(2, 2, 1, 3)");
}
