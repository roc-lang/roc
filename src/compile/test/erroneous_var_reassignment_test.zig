//! A reassignment of a value whose type contains an error relates nothing to
//! its `var`, so an uninitialized `var` it would have been the only source of
//! a type for keeps no erroneous type for post-check lowering. Found by
//! `fuzz-canonicalize`.

const harness = @import("lower_to_lir_harness.zig");

fn expectReassignedValueLowers(comptime value: []const u8) harness.LowerToLirHarnessError!void {
    try harness.expectLowersToLirWithOptions(
        \\total = {
        \\    var $t
        \\    $t =
    ++ " " ++ value ++
        \\
        \\    0
        \\}
        \\
        \\main! = |_args| {
        \\    _ = total
        \\    Ok({})
        \\}
    , .{ .allow_user_errors = true, .expected_report_title = "Name Not In Scope" });
}

test "uninitialized var reassigned only a list holding an erroneous value lowers" {
    try expectReassignedValueLowers("[undefined_name]");
}

test "uninitialized var reassigned only a tuple holding an erroneous value lowers" {
    try expectReassignedValueLowers("(undefined_name, 1)");
}

test "uninitialized var reassigned only a record holding an erroneous value lowers" {
    try expectReassignedValueLowers("{ a: undefined_name }");
}

test "uninitialized var reassigned only a tag holding an erroneous value lowers" {
    try expectReassignedValueLowers("Ok(undefined_name)");
}

test "uninitialized var reassigned only a nested erroneous value in a loop lowers" {
    try harness.expectLowersToLirWithOptions(
        \\total = {
        \\    var $t
        \\    for _n in [1, 2] {
        \\        $t = [undefined_name]
        \\    }
        \\    0
        \\}
        \\
        \\main! = |_args| {
        \\    _ = total
        \\    Ok({})
        \\}
    , .{ .allow_user_errors = true, .expected_report_title = "Name Not In Scope" });
}

test "uninitialized var reassigned only an erroneous value lowers" {
    try harness.expectLowersToLirWithOptions(
        \\total = {
        \\    var $t
        \\    $t = undefined_name
        \\    0
        \\}
        \\
        \\main! = |_args| {
        \\    _ = total
        \\    Ok({})
        \\}
    , .{ .allow_user_errors = true, .expected_report_title = "Name Not In Scope" });
}
