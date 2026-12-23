//! Regression test for https://github.com/roc-lang/roc/issues/14169.
//!
//! A top-level record or tuple that holds both an unannotated function with a
//! method requirement and an undeclared name reports the undeclared name and
//! lowers to a checked crash under both specialization strategies.

const base = @import("base");
const harness = @import("lower_to_lir_harness.zig");

const record_source =
    \\handlers = { on_click: send, on_key: sned }
    \\send = |x| x.dispatch()
    \\
    \\main! = |_args| Ok({})
;

const tuple_source =
    \\handlers = (send, sned)
    \\send = |x| x.dispatch()
    \\
    \\main! = |_args| Ok({})
;

fn expectReportsUndeclaredName(source: []const u8, strategy: base.SpecializationStrategy) harness.LowerToLirHarnessError!void {
    try harness.expectLowersToLirWithOptions(source, .{
        .specialization_strategy = strategy,
        .allow_user_errors = true,
        .expected_report_title = "Name Not In Scope",
    });
}

test "issue 14169: record constant with a generic function and an undeclared name reports the name (lss)" {
    try expectReportsUndeclaredName(record_source, .lss);
}

test "issue 14169: tuple constant with a generic function and an undeclared name reports the name (lss)" {
    try expectReportsUndeclaredName(tuple_source, .lss);
}

test "issue 14169: record constant with a generic function and an undeclared name reports the name (boxy)" {
    try expectReportsUndeclaredName(record_source, .boxy);
}

test "issue 14169: tuple constant with a generic function and an undeclared name reports the name (boxy)" {
    try expectReportsUndeclaredName(tuple_source, .boxy);
}

const nested_source =
    \\handlers = { a: { b: send }, c: (1, sned) }
    \\send = |x| x.dispatch()
    \\
    \\main! = |_args| Ok({})
;

const lambda_source =
    \\handlers = { a: |x| x.dispatch(), b: sned }
    \\
    \\main! = |_args| Ok({})
;

test "issue 14169: nested constant with a generic function and an undeclared name reports the name (lss)" {
    try expectReportsUndeclaredName(nested_source, .lss);
}

test "issue 14169: nested constant with a generic function and an undeclared name reports the name (boxy)" {
    try expectReportsUndeclaredName(nested_source, .boxy);
}

test "issue 14169: record constant with a generic lambda and an undeclared name reports the name (lss)" {
    try expectReportsUndeclaredName(lambda_source, .lss);
}

test "issue 14169: record constant with a generic lambda and an undeclared name reports the name (boxy)" {
    try expectReportsUndeclaredName(lambda_source, .boxy);
}
