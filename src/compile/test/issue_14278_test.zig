//! Regression tests for https://github.com/roc-lang/roc/issues/14278.
//!
//! A method of a type declared in a function body may not capture a value of
//! that body. A program with such a method reports its errors and lowers
//! through boxy lowering to a checked crash, including when the capture is
//! inside an expression that is itself rejected, or is reached through a local
//! function or another method.

const base = @import("base");
const harness = @import("lower_to_lir_harness.zig");

test "issue 14278: a local type's method using an enclosing value in a rejected field access reports the mismatch and lowers" {
    try harness.expectLowersToLirWithOptions(
        \\main! = |args| {
        \\    C := [A].{
        \\        get = |_| args.foo
        \\    }
        \\    _ = C.A.get()
        \\    Ok({})
        \\}
    , .{ .allow_user_errors = true, .expected_report_title = "Type Mismatch", .specialization_strategy = .boxy });
}

test "issue 14278: an uncalled local type's method passing an enclosing value to an undefined name reports the name and lowers" {
    try harness.expectLowersToLirWithOptions(
        \\main! = |args| {
        \\    C := [A].{
        \\        get = |_| nope(args)
        \\    }
        \\    Ok({})
        \\}
    , .{ .allow_user_errors = true, .expected_report_title = "Name Not In Scope", .specialization_strategy = .boxy });
}

test "issue 14278: a local type's method calling a local function with a rejected use of an enclosing value reports the mismatch and lowers" {
    try harness.expectLowersToLirWithOptions(
        \\main! = |args| {
        \\    g = |_| args.foo
        \\    C := [A].{
        \\        get = |_| g(1)
        \\    }
        \\    _ = C.A.get()
        \\    Ok({})
        \\}
    , .{ .allow_user_errors = true, .expected_report_title = "Type Mismatch", .specialization_strategy = .boxy });
}

test "issue 14278: a local type's method calling another method that captures an enclosing value reports the capture and lowers" {
    try harness.expectLowersToLirWithOptions(
        \\main = {
        \\    c = 5.U64
        \\    M := [M].{
        \\        one = |x| two(x)
        \\        two = |_| c
        \\    }
        \\    M.one({})
        \\}
        \\
        \\main! = |_| {
        \\    echo!(Str.inspect(main))
        \\    Ok({})
        \\}
    , .{ .allow_user_errors = true, .expected_report_title = "Method Captures a Local Value", .specialization_strategy = .boxy });
}

fn expectReportsAndLowersUnderBothStrategies(source: []const u8, title: []const u8) harness.LowerToLirHarnessError!void {
    for ([_]base.SpecializationStrategy{ .boxy, .lss }) |strategy| {
        try harness.expectLowersToLirWithOptions(source, .{
            .allow_user_errors = true,
            .expected_report_title = title,
            .specialization_strategy = strategy,
        });
    }
}

test "issue 14278: a method calling a rejected sibling method lowers under both strategies" {
    try expectReportsAndLowersUnderBothStrategies(
        \\main! = |_| {
        \\    c = 5.U64
        \\    M := [M].{
        \\        one = |x| two(x)
        \\        two = |_| c
        \\    }
        \\    _ = M.one({})
        \\    Ok({})
        \\}
    , "Method Captures a Local Value");
}

test "issue 14278: a method naming an enclosing value in a rejected return lowers under both strategies" {
    try expectReportsAndLowersUnderBothStrategies(
        \\main! = |args| {
        \\    C := [A].{
        \\        get = |_| {
        \\            expect { return args }
        \\            1
        \\        }
        \\    }
        \\    _ = C.A.get()
        \\    Ok({})
        \\}
    , "Return In Expect");
}

test "issue 14278: a method naming an enclosing value in a string with an unknown type suffix lowers under both strategies" {
    try expectReportsAndLowersUnderBothStrategies(
        \\main! = |_| {
        \\    name = "x"
        \\    C := [A].{
        \\        get = |_| "${name}".Missing
        \\    }
        \\    _ = C.A.get()
        \\    Ok({})
        \\}
    , "Undeclared Type");
}

test "issue 14278: a method using a rejected sibling method at a mismatched type lowers under both strategies" {
    try expectReportsAndLowersUnderBothStrategies(
        \\main! = |_| {
        \\    c = 5.U64
        \\    M := [M].{
        \\        one = |_| {
        \\            text : Str
        \\            text = two
        \\            text
        \\        }
        \\        two = |_| c
        \\    }
        \\    _ = M.one({})
        \\    Ok({})
        \\}
    , "Method Captures a Local Value");
}

test "issue 14278: a method naming an enclosing value in a chained range inside a list lowers under both strategies" {
    try expectReportsAndLowersUnderBothStrategies(
        \\main! = |_| {
        \\    n = 1.U64
        \\    C := [A].{
        \\        get = |_| [n..<n..<n]
        \\    }
        \\    _ = C.A.get()
        \\    Ok({})
        \\}
    , "Chained Range");
}

test "issue 14278: a method naming an enclosing value in a rejected return inside a list lowers under both strategies" {
    try expectReportsAndLowersUnderBothStrategies(
        \\main! = |_| {
        \\    n = 1.U64
        \\    C := [A].{
        \\        get = |_| {
        \\            expect [return n] == []
        \\            1
        \\        }
        \\    }
        \\    _ = C.A.get()
        \\    Ok({})
        \\}
    , "Return In Expect");
}

test "issue 14278: a method naming an enclosing value in the handler of a rejected question operator lowers under both strategies" {
    try expectReportsAndLowersUnderBothStrategies(
        \\main! = |_| {
        \\    n = 1.U64
        \\    C := [A].{
        \\        get = |_| {
        \\            expect (Ok(1.U64) ? |_| n) == 1
        \\            1
        \\        }
        \\    }
        \\    _ = C.A.get()
        \\    Ok({})
        \\}
    , "Try Operator In Expect");
}
