//! Regression tests for https://github.com/roc-lang/roc/issues/14336.
//!
//! Checking and post-check lowering agree on whether a record whose optional
//! field has type `Try(_, [Missing])` can be parsed and encoded. Either the
//! program is accepted and lowers, or it is rejected with a missing-method
//! report and lowers to a checked crash, under both specialization strategies.

const base = @import("base");
const harness = @import("lower_to_lir_harness.zig");

const parse_source =
    \\parse : Str -> Try({ a? : Try(I64, [Missing]) }, _)
    \\parse = |s| Json.parse(s)
    \\
    \\main! = |_args| {
    \\    echo!(Str.inspect(parse("{\"a\":1}")))
    \\    Ok({})
    \\}
;

const encode_source =
    \\rec : { a? : Try(I64, [Missing]) }
    \\rec = { a: Ok(1) }
    \\
    \\main! = |_args| {
    \\    echo!(Json.to_str(rec))
    \\    Ok({})
    \\}
;

/// Require that `source` either checks cleanly and lowers, or reports a
/// missing method and still lowers. Any other report fails the test.
fn expectAcceptedOrMissingMethod(
    source: []const u8,
    strategy: base.SpecializationStrategy,
) harness.LowerToLirHarnessError!void {
    harness.expectLowersToLirWithOptions(source, .{
        .specialization_strategy = strategy,
    }) catch |err| switch (err) {
        // The harness returns this when checking reported a user error.
        error.TestUnexpectedResult => try harness.expectLowersToLirWithOptions(source, .{
            .specialization_strategy = strategy,
            .allow_user_errors = true,
            .expected_report_title = "Missing Method",
        }),
        else => return err,
    };
}

test "issue 14336: Boxy agrees with checking on parsing an optional field of type Try(_, [Missing])" {
    try expectAcceptedOrMissingMethod(parse_source, .boxy);
}

test "issue 14336: Monotype agrees with checking on parsing an optional field of type Try(_, [Missing])" {
    try expectAcceptedOrMissingMethod(parse_source, .lss);
}

test "issue 14336: Boxy agrees with checking on encoding an optional field of type Try(_, [Missing])" {
    try expectAcceptedOrMissingMethod(encode_source, .boxy);
}

test "issue 14336: Monotype agrees with checking on encoding an optional field of type Try(_, [Missing])" {
    try expectAcceptedOrMissingMethod(encode_source, .lss);
}
