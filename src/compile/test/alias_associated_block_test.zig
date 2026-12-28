//! Regression tests for a type alias written with an associated-items block.
//!
//! Only a nominal declaration owns methods. The parser reports the block on an
//! alias; its items stay reachable as associated values through the alias's
//! name, but canonicalization must not register them as the alias's methods,
//! or checked-artifact publication finds a method owner with no published
//! nominal declaration.

const harness = @import("lower_to_lir_harness.zig");

test "a type alias with an associated block reports the block and lowers" {
    try harness.expectLowersToLirWithOptions(
        \\Foo : [A, B, C].{
        \\    x = 5.U64
        \\    f = |_| 1.U64
        \\}
        \\
        \\main! = |_args| {
        \\    _ = Foo.x
        \\    _ = Foo.f(A)
        \\    Ok({})
        \\}
    , .{ .allow_user_errors = true, .expected_report_title = "Type Alias With Associated Items" });
}
