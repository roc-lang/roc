//! Regression tests for https://github.com/roc-lang/roc/issues/14166: an
//! undeclared name passed to a derived method called through its type is
//! reported, and the rejected call lowers to a checked runtime error under both
//! lowering strategies. A derived method of a type declared in a function body
//! is a dispatch there too, and an associated declaration with no body on such
//! a type is reported where it is used.

const harness = @import("lower_to_lir_harness.zig");

fn expectReport(source: []const u8, title: []const u8) harness.LowerToLirHarnessError!void {
    try harness.expectLowersToLirWithOptions(source, .{ .allow_user_errors = true, .expected_report_title = title, .specialization_strategy = .lss });
    try harness.expectLowersToLirWithOptions(source, .{ .allow_user_errors = true, .expected_report_title = title, .specialization_strategy = .boxy });
}

fn expectNameNotInScope(source: []const u8) harness.LowerToLirHarnessError!void {
    try expectReport(source, "Name Not In Scope");
}

fn expectLowers(source: []const u8) harness.LowerToLirHarnessError!void {
    try harness.expectLowersToLirWithOptions(source, .{ .specialization_strategy = .lss });
    try harness.expectLowersToLirWithOptions(source, .{ .specialization_strategy = .boxy });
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

test "issue 14166: a derived method of a type declared in a function body is called through its type" {
    try expectLowers(
        \\main! = |_args| {
        \\    Flag := [Off, On].{ is_eq : _ }
        \\    echo!(Str.inspect(Flag.is_eq(Flag.Off, Flag.On)))
        \\    Ok({})
        \\}
    );
}

test "issue 14166: a closure calls a derived method of a type declared in a function body" {
    try expectLowers(
        \\main! = |_args| {
        \\    Flag := [Off, On].{ is_eq : _ }
        \\    same = |a| Flag.is_eq(a, Flag.On)
        \\    echo!(Str.inspect(same(Flag.Off)))
        \\    Ok({})
        \\}
    );
}

test "issue 14166: a method calls a derived method declared after it on a type declared in a function body" {
    try expectLowers(
        \\main! = |_args| {
        \\    Flag := [Off, On].{
        \\        same = |a, b| Flag.is_eq(a, b)
        \\        is_eq : _
        \\    }
        \\    echo!(Str.inspect(Flag.same(Flag.On, Flag.On)))
        \\    Ok({})
        \\}
    );
}

test "issue 14166: a use of an associated declaration with no body on a type declared in a function body is reported" {
    try expectReport(
        \\main! = |_args| {
        \\    Flag := [Off, On].{ level : U8 }
        \\    get = || Flag.level
        \\    echo!(Str.inspect(get()))
        \\    Ok({})
        \\}
    , "Reference Has No Value");
}

test "issue 14166: a declaration with no body in a function body is reported once" {
    try harness.expectLowersToLirWithOptions(
        \\main! = |_args| {
        \\    arg = 1.U8
        \\    level : U8 -> U8
        \\    level(arg)
        \\}
    , .{ .allow_user_errors = true, .expected_report_title = "Declaration Has No Value", .expected_report_count = 1 });
}

test "issue 14166: a use of a declaration with no body and an undeclared type in a function body is reported" {
    try expectReport(
        \\main! = |_args| {
        \\    arg = 1.U8
        \\    level : Nope -> U8
        \\    echo!(Str.inspect(level(arg)))
        \\    Ok({})
        \\}
    , "Reference Has No Value");
}

test "issue 14166: a closure's use of an associated declaration with no body and an undeclared type is reported" {
    try expectReport(
        \\main! = |_args| {
        \\    Flag := [Off, On].{ blah : Nope -> U8 }
        \\    get = || Flag.blah(1)
        \\    echo!(Str.inspect(get()))
        \\    Ok({})
        \\}
    , "Reference Has No Value");
}
