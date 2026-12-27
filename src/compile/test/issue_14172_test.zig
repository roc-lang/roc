//! Regression test for https://github.com/roc-lang/roc/issues/14172: a call
//! rejected for a missing method is reported when an encoding format declared
//! inside the called function uses that method.

const expectLowersToLirWithOptions = @import("lower_to_lir_harness.zig").expectLowersToLirWithOptions;

test "issue 14172: a missing method used by a local encoding format is reported" {
    const source =
        \\describe : a -> (Str -> Try(Str, [])) where [a.label : () -> Str]
        \\describe = |_x| {
        \\    Local := [Default].{
        \\        rename_field : Local, Str -> Str
        \\        rename_field = |_, name| name
        \\
        \\        encode_record = |state, _, write_fields| write_fields(state, |field_state, _name, write_value| write_value(field_state))
        \\
        \\        encode_str = |value, state| {
        \\            Outer : a
        \\            Ok(Str.concat(Str.concat(state, value), Outer.label()))
        \\        }
        \\    }
        \\
        \\    encode : v, Str -> Try(Str, []) where [v.encoder_for : Local -> (v, Str -> Try(Str, []))]
        \\    encode = |v, st| {
        \\        V : v
        \\        V.encoder_for(Local.Default)(v, st)
        \\    }
        \\
        \\    |st| encode({ name: "hi" }, st)
        \\}
        \\
        \\x = describe(1.U64)
        \\
        \\main! = |_args| Ok({})
    ;
    try expectLowersToLirWithOptions(source, .{ .allow_user_errors = true, .expected_report_title = "Missing Method", .specialization_strategy = .lss });
    try expectLowersToLirWithOptions(source, .{ .allow_user_errors = true, .expected_report_title = "Missing Method", .specialization_strategy = .boxy });
}
