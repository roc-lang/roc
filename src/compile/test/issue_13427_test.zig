//! Regression test for https://github.com/roc-lang/roc/issues/13427.
//!
//! A match on a nominal tag union may mix bare tag patterns (`A(_)`) with
//! qualified ones (`N.A(3)`); both name the same tag. Such a match must lower
//! to LIR and pass ARC certification under every specialization strategy.

const base = @import("base");
const harness = @import("lower_to_lir_harness.zig");

const strategies = [_]base.SpecializationStrategy{ .lss, .boxy };

fn expectLowers(comptime app_body: []const u8) harness.LowerToLirHarnessError!void {
    inline for (strategies) |strategy| {
        try harness.expectLowersToLirWithOptions(app_body, .{ .specialization_strategy = strategy });
    }
}

test "issue 13427: a match mixing bare and qualified tags of a nominal union with a string literal row lowers" {
    try expectLowers(
        \\N := [A(I64), B(Str)]
        \\
        \\f : N -> U64
        \\f = |x| match x {
        \\    A(_) => 1
        \\    B("") => 2
        \\    N.A(3) => 3
        \\    B(_) => 4
        \\}
        \\
        \\main! = |args| {
        \\    echo!(f(N.B(Str.repeat("a", args.len()))).to_str())
        \\    Ok({})
        \\}
    );
}
