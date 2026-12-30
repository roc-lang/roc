//! A report is withdrawn only as the consequence of another report
//! (design.md "Every Rejection Is Explicit Recovery"), so a module with a
//! mistake always reports one.

const TestEnv = @import("./TestEnv.zig");

/// Assert the title and first line of each of the module's type errors.
fn expectReports(source: []const u8, expected: []const []const u8) TestEnv.TestEnvError!void {
    var test_env = try TestEnv.init("Test", source);
    defer test_env.deinit();
    try test_env.assertTypeErrorsContain(expected);
}

const number_as_other =
    \\**Type Mismatch**
    \\This number is being used where a non-number type is needed.
;
const number_out_of_range =
    \\**Invalid Number**
    \\This number literal does not fit in the inferred type.
;

// https://github.com/roc-lang/roc/issues/14585
test "issue 14585: arithmetic on a number used as a Str is reported" {
    try expectReports(
        \\used = {
        \\    price = 5
        \\    total = price * 3
        \\    Str.is_empty(total)
        \\}
    , &.{ "**Missing Method**", number_as_other });
}

test "issue 14585: arithmetic used directly as a Str is reported" {
    try expectReports(
        \\used = {
        \\    price = 5
        \\    Str.is_empty(price * 3)
        \\}
    , &.{"**Missing Method**"});
}

test "issue 14585: a missing method on a name a closure captures is reported" {
    try expectReports(
        \\used = |_| {
        \\    name = "Ann"
        \\    greet = || name.trimm()
        \\    Str.is_empty(greet())
        \\}
    , &.{"**Missing Method**"});
}

test "issue 14585: a list of a string and a number whose items call a method is reported" {
    try expectReports(
        \\used = |_| {
        \\    names = ["Ann", 7]
        \\    var $count = 0.U64
        \\    for name in names {
        \\        $count = $count + Str.count_utf8_bytes("Hi ${name.trim()}")
        \\    }
        \\    $count
        \\}
    , &.{"**Missing Method**"});
}

// https://github.com/roc-lang/roc/issues/14994
test "issue 14994: a number in a record used as a Str beside another use of the number is reported" {
    try expectReports(
        \\used = {
        \\    age = 30
        \\    person = { name: "Ann", age }
        \\    _named = Str.is_empty("${person.name} is ${person.age}")
        \\    Str.is_empty("Next year: ${(age + 1).to_str()}")
        \\}
    , &.{number_as_other});
}

// https://github.com/roc-lang/roc/issues/14290
test "issue 14290: out-of-range numbers in every branch of an argument are reported" {
    try expectReports(
        \\used = |flag| 255.U8.bitwise_and(if flag 256 else 257)
    , &.{number_out_of_range});
}

test "issue 14290: two out-of-range numbers in one list are reported" {
    try expectReports(
        \\used = {
        \\    bytes = [72, 105, 256, 300]
        \\    Str.from_utf8(bytes)
        \\}
    , &.{number_out_of_range});
}

test "issue 14290: out-of-range numbers do not hide another argument's mismatch" {
    try expectReports(
        \\f : List(U8), U8 -> U64
        \\f = |list, _| list.len()
        \\
        \\used = {
        \\    list = [300, 400]
        \\    f(list, "a")
        \\}
    , &.{
        number_out_of_range,
        \\**Type Mismatch**
        \\This string literal is being used where a non-string type is needed.
    });
}

// Which of two uses of one name is checked first decides the literal's type,
// and the other use only reads a value that use rejected.
test "a use that only reads a rejected value reports nothing of its own" {
    try expectReports(
        \\used = {
        \\    (a, b) = (1, "x")
        \\    _first = Str.is_empty(a)
        \\    _second = List.len(a)
        \\    b
        \\}
    , &.{number_as_other});
}
