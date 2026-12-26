//! Regression tests for https://github.com/roc-lang/roc/issues/14074.
//!
//! A function that encodes an anonymous record or tuple of its unannotated
//! parameters can be mutually recursive with a function that returns it as a
//! value, whether or not anything calls it.

const base = @import("base");
const harness = @import("lower_to_lir_harness.zig");

fn expectLowers(comptime source: []const u8) harness.LowerToLirHarnessError!void {
    for ([_]base.SpecializationStrategy{ .lss, .boxy }) |strategy| {
        try harness.expectLowersToLirWithOptions(source, .{ .specialization_strategy = strategy });
    }
}

test "issue 14074: a mutually recursive procedure value encodes a generic record" {
    try expectLowers(
        \\main! = |_| Ok({})
        \\
        \\o = || to_json
        \\
        \\to_json = |a, b| {
        \\    _ = o
        \\    Json.to_str({ a, b })
        \\}
    );
}

test "issue 14074: a mutually recursive procedure value encodes a generic tuple" {
    try expectLowers(
        \\main! = |_| Ok({})
        \\
        \\o = || to_json
        \\
        \\to_json = |a, b| {
        \\    _ = o
        \\    Json.to_str((a, b))
        \\}
    );
}

test "issue 14074: calling a mutually recursive procedure value encodes a generic record" {
    try expectLowers(
        \\main! = |_| {
        \\    _ = o()(1.U64, 2.U64)
        \\    Ok({})
        \\}
        \\
        \\o = || to_json
        \\
        \\to_json = |a, b| {
        \\    _ = o
        \\    Json.to_str({ a, b })
        \\}
    );
}
