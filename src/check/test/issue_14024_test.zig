//! Regression test for issue 14024.

const std = @import("std");
const TestEnv = @import("./TestEnv.zig");

// https://github.com/roc-lang/roc/issues/14024
//
// `Button` opts into a derived `to_hash`, but its payload `Digit` does not.
// The missing-method report must name `Digit` as the type lacking `to_hash`,
// not `Button`, which already declares `to_hash : _`.

test "issue 14024: derived to_hash missing on a nested nominal names the nested type" {
    const source =
        \\Digit := U8.{
        \\    is_eq : _
        \\}
        \\
        \\Button := [Push(Digit)].{
        \\    is_eq : _
        \\    to_hash : _
        \\}
        \\
        \\paths : Dict(Button, U8)
        \\paths = [(Push(Digit.(1)), 1.U8)] |> Dict.from_list
    ;
    var test_env = try TestEnv.init("Test", source);
    defer test_env.deinit();

    const rendered = try test_env.allocOneTypeProblemMsg("Missing Method");
    defer test_env.gpa.free(rendered);

    const names_digit = std.mem.find(u8, rendered, "\n    Digit\n") != null;
    const names_button = std.mem.find(u8, rendered, "\n    Button\n") != null;
    if (!names_digit or names_button) {
        std.debug.print("expected the report to name `Digit` (not `Button`) as the type missing `to_hash`, but it was:\n{s}\n", .{rendered});
        return error.TestUnexpectedResult;
    }
}

fn expectContains(rendered: []const u8, expected: []const u8) error{TestUnexpectedResult}!void {
    if (std.mem.find(u8, rendered, expected) == null) {
        std.debug.print("expected the report to contain:\n{s}\nbut it was:\n{s}\n", .{ expected, rendered });
        return error.TestUnexpectedResult;
    }
}

test "issue 14024: derived is_eq missing on a nested nominal names the nested type" {
    const source =
        \\Digit := U8
        \\
        \\Button := [Push(Digit)].{
        \\    is_eq : _
        \\}
        \\
        \\b : Button
        \\b = Push(Digit.(1))
        \\
        \\same : Bool
        \\same = b == b
    ;
    var test_env = try TestEnv.init("Test", source);
    defer test_env.deinit();

    const rendered = try test_env.allocOneTypeProblemMsg("Type Does Not Support Equality");
    defer test_env.gpa.free(rendered);

    try expectContains(rendered, "`Button` gets its `is_eq` method by combining the `is_eq` methods of the types it contains, but it contains this type, which does not have a method named `is_eq`:");
    try expectContains(rendered, "\n    Digit\n");
}

test "issue 14024: derived to_hash blocked by a function component names the function type" {
    const source =
        \\Button := [Push(I64 -> I64)].{
        \\    to_hash : _
        \\}
        \\
        \\b : Button
        \\b = Push(|x| x)
        \\
        \\hashed : U64
        \\hashed = b.to_hash()
    ;
    var test_env = try TestEnv.init("Test", source);
    defer test_env.deinit();

    const rendered = try test_env.allocOneTypeProblemMsg("Missing Method");
    defer test_env.gpa.free(rendered);

    try expectContains(rendered, "`Button` gets its `to_hash` method by combining the `to_hash` methods of the types it contains, but it contains this function type, and functions can't be hashed:");
    try expectContains(rendered, "\n    I64 -> I64\n");
}

test "issue 14024: hashing an anonymous record names the nested nominal missing to_hash" {
    const source =
        \\Digit := U8.{
        \\    is_eq : _
        \\}
        \\
        \\paths : Dict({ d : Digit }, U8)
        \\paths = [({ d: Digit.(1) }, 1.U8)] |> Dict.from_list
    ;
    var test_env = try TestEnv.init("Test", source);
    defer test_env.deinit();

    const rendered = try test_env.allocOneTypeProblemMsg("Missing Method");
    defer test_env.gpa.free(rendered);

    try expectContains(rendered, "This type gets its `to_hash` method by combining the `to_hash` methods of the types it contains, but it contains this type, which does not have a method named `to_hash`:");
    try expectContains(rendered, "\n    Digit\n");
    try expectContains(rendered, "For this to work, `Digit` would need to have a method named `to_hash` associated with it in its type's declaration.");
}

test "issue 14024: comparing an anonymous record names the nested nominal missing is_eq" {
    const source =
        \\Digit := U8
        \\
        \\r : { d : Digit }
        \\r = { d: Digit.(1) }
        \\
        \\same : Bool
        \\same = r == r
    ;
    var test_env = try TestEnv.init("Test", source);
    defer test_env.deinit();

    const rendered = try test_env.allocOneTypeProblemMsg("Type Does Not Support Equality");
    defer test_env.gpa.free(rendered);

    try expectContains(rendered, "This type gets its `is_eq` method by combining the `is_eq` methods of the types it contains, but it contains this type, which does not have a method named `is_eq`:");
    try expectContains(rendered, "\n    Digit\n");
}
