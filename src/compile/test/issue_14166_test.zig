//! Regression tests for https://github.com/roc-lang/roc/issues/14166: an
//! undeclared name passed to a builtin type's derived `parser_for` or
//! `encoder_for` is reported, and the rejected call lowers to a checked runtime
//! error under both lowering strategies.

const expectLowersToLirWithOptions = @import("lower_to_lir_harness.zig").expectLowersToLirWithOptions;

fn expectNameNotInScope(source: []const u8) !void {
    try expectLowersToLirWithOptions(source, .{ .allow_user_errors = true, .expected_report_title = "Name Not In Scope", .specialization_strategy = .lss });
    try expectLowersToLirWithOptions(source, .{ .allow_user_errors = true, .expected_report_title = "Name Not In Scope", .specialization_strategy = .boxy });
}

test "issue 14166: an undeclared argument of a derived parser_for is reported" {
    try expectNameNotInScope(
        \\x = U64.parser_for(y)
        \\
        \\main! = |_args| Ok({})
    );
}

test "issue 14166: an undeclared argument of a derived encoder_for is reported" {
    try expectNameNotInScope(
        \\x = Str.encoder_for(y)
        \\
        \\main! = |_args| Ok({})
    );
}

test "issue 14166: an undeclared argument of a derived List.parser_for is reported" {
    try expectNameNotInScope(
        \\x = List.parser_for(y)
        \\
        \\main! = |_args| Ok({})
    );
}

test "issue 14166: an undeclared argument of a derived codec of a type declared in the module is reported" {
    try expectNameNotInScope(
        \\Flag := [Off, On].{ encoder_for : _ }
        \\
        \\x = Flag.encoder_for(y)
        \\
        \\main! = |_args| Ok({})
    );
}

test "issue 14166: an undeclared argument after a valid one of a derived is_eq is reported" {
    try expectNameNotInScope(
        \\Flag := [Off, On].{ is_eq : _ }
        \\
        \\x = Flag.is_eq(Flag.Off, y)
        \\
        \\main! = |_args| Ok({})
    );
}

test "issue 14166: an undeclared argument of a derived codec called in a function body is reported" {
    try expectNameNotInScope(
        \\main! = |_args| {
        \\    Flag := [Off, On].{ encoder_for : _ }
        \\    _flag = Flag.encoder_for(y)
        \\    _num = U64.parser_for(y)
        \\    Ok({})
        \\}
    );
}
