//! Regression tests for https://github.com/roc-lang/roc/issues/14298.
//!
//! Checking and post-check lowering agree on whether `Json.parse` can produce
//! a value whose type is only the element type of an empty list. Either the
//! program is accepted and lowers, or it is rejected with a missing-method
//! report and lowers to a checked crash, under both specialization strategies.

const base = @import("base");
const harness = @import("lower_to_lir_harness.zig");

const source =
    \\main! = |_| {
    \\    echo!(Str.inspect(Json.parse("{}") ?? List.first([])))
    \\    Ok({})
    \\}
;

/// Require that `source` either checks cleanly and lowers, or reports a
/// missing method and still lowers. Any other report fails the test.
fn expectAcceptedOrMissingMethod(strategy: base.SpecializationStrategy) harness.LowerToLirHarnessError!void {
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

test "issue 14298: Boxy agrees with checking on parsing the element type of an empty list" {
    try expectAcceptedOrMissingMethod(.boxy);
}

test "issue 14298: Monotype agrees with checking on parsing the element type of an empty list" {
    try expectAcceptedOrMissingMethod(.lss);
}
