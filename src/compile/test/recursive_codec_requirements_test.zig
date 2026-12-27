//! What a recursive function's codecs require when its own result decides them
//! late, or when nothing ever decides them (design.md "Requirements Of A
//! Recursive Group"). Both specialization strategies must agree.
const std = @import("std");
const base = @import("base");
const harness = @import("lower_to_lir_harness.zig");

/// The program reports exactly one missing method, and still lowers.
fn expectOneMissingMethod(source: []const u8) harness.LowerToLirHarnessError!void {
    for (std.enums.values(base.SpecializationStrategy)) |strategy| {
        try harness.expectLowersToLirWithOptions(source, .{
            .allow_user_errors = true,
            .expected_report_title = "Missing Method",
            .expected_report_count = 1,
            .specialization_strategy = strategy,
        });
    }
}

test "recursive codec requirements: a function encodes an item of the tuple its own call returns" {
    try harness.expectAppSucceedsUnderEveryStrategy(
        \\pair = |n, w| if (n == 0) (w, "") else (w, Json.to_str({ x: pair(0, w).0 }))
        \\
        \\main! = |_args| if pair(1, [3.U8]).1 == "{\"x\":[3]}" { Ok({}) } else { Err(Exit(1)) }
    );
}

test "recursive codec requirements: an encoded tuple item is a list whose items only a caller decides" {
    try harness.expectAppSucceedsUnderEveryStrategy(
        \\pair = |n, w| if (n == 0) (w, "") else (w, Json.to_str({ x: pair(0, []).0 }))
        \\
        \\bare = |n, w| if (n == 0) (w, "") else (w, Json.to_str(bare(0, []).0))
        \\
        \\main! = |_args| if (pair(1, [3.U8]).1, bare(1, ["s"]).1) == ("{\"x\":[]}", "[]") { Ok({}) } else { Err(Exit(1)) }
    );
}

test "recursive codec requirements: a local function encodes an item of the tuple its own call returns" {
    try harness.expectAppSucceedsUnderEveryStrategy(
        \\outer = |k| {
        \\    pair = |n, w| if (n == 0) (w, "") else (w, Json.to_str({ x: pair(0, w).0, k: k }))
        \\    "${pair(1, [3.U8]).1} ${pair(1, "s").1}"
        \\}
        \\
        \\main! = |_args| if outer("k") == "{\"k\":\"k\",\"x\":[3]} {\"k\":\"k\",\"x\":\"s\"}" { Ok({}) } else { Err(Exit(1)) }
    );
}

test "recursive codec requirements: a group member encodes a record nothing decides the items of" {
    try expectOneMissingMethod(
        \\both = |m, w| if (m == 0) w else { _ = f(1)
        \\    w }
        \\
        \\f = |n| if (n == 0) "" else Json.to_str({ x: both(0, []) })
        \\
        \\main! = |_args| Ok({})
    );
    try expectOneMissingMethod(
        \\both = |m, w| if (m == 0) (w, "") else (w, f(1))
        \\
        \\f = |n| if (n == 0) "" else Json.to_str({ x: both(0, []).0 })
        \\
        \\main! = |_args| if f(1) == both(1, [3.U8]).1 { Ok({}) } else { Err(Exit(1)) }
    );
}
