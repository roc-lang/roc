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
