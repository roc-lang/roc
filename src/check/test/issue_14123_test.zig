//! Regression tests for issue 14123: a function that matches only the `Ok` of
//! a method result on an unannotated string defined outside it checks exactly
//! as it does when the string is annotated `Str`.
//!
//! The method returns a `Try`, so each program's one problem is its pattern's
//! missing `Err(_)`, with no type mismatch at the definition or at any use.
//! Where the value is constant, compile-time evaluation decides that problem;
//! checking alone does not run it, so these tests see it as pending.
//! `test/cli/Issue14123OkDestructureOuterString.roc` runs the constant programs
//! through evaluation.

const std = @import("std");
const Check = @import("../Check.zig");
const TestEnv = @import("./TestEnv.zig");

// https://github.com/roc-lang/roc/issues/14123
//
// The smallest program: the string's type is decided at the module's end, after
// `f` has generalized, and both `f` and its use must meet `first`'s `Try`.
test "issue 14123: unannotated top-level string's method result destructured in a function" {
    var test_env = try TestEnv.init("Test",
        \\str = "12"
        \\
        \\f = |_| {
        \\    Ok(x) = str.to_utf8().first()
        \\    x
        \\}
        \\
        \\result = f({})
    );
    defer test_env.deinit();
    try test_env.assertOneTypeProblemMsgContains("Non Exhaustive Destructure", "Err(_)");
    try test_env.assertDefTypeOptions("result", "U8", .{ .allow_type_errors = true });
}

// The index is a parameter, so the destructure runs at runtime and its missing
// `Err` is reported against `get`'s `Try`.
test "issue 14123: function argument reaches the method on a top-level string" {
    var test_env = try TestEnv.init("Test",
        \\str = "12"
        \\
        \\at = |i| {
        \\    Ok(x) = str.to_utf8().get(i)
        \\    x
        \\}
        \\
        \\result = at(0)
    );
    defer test_env.deinit();
    try test_env.assertOneTypeProblemMsgContains("Non Exhaustive Destructure", "Err(_)");
    try test_env.assertDefTypeOptions("result", "U8", .{ .allow_type_errors = true });
}

// A `match` waits for the same method choice a destructure does.
test "issue 14123: match on a top-level string's method result in a function" {
    var test_env = try TestEnv.init("Test",
        \\str = "12"
        \\
        \\at = |i| match str.to_utf8().get(i) {
        \\    Ok(x) => x
        \\}
        \\
        \\result = at(0)
    );
    defer test_env.deinit();
    try test_env.assertOneTypeProblemMsgContains("Non Exhaustive Match", "Err(_)");
    try test_env.assertDefTypeOptions("result", "U8", .{ .allow_type_errors = true });
}

// `convert` chooses the element type, so each use of `parse` has its own, while
// the string they share is one `Str`.
test "issue 14123: callback-chosen method result used at two types" {
    var test_env = try TestEnv.init("Test",
        \\str = "12"
        \\
        \\parse = |convert| {
        \\    Ok(xs) = str.split_on(",").map_try(convert)
        \\    xs
        \\}
        \\
        \\numbers = parse(|_| Ok(1.U8))
        \\
        \\result = parse(|_| Ok("a"))
    );
    defer test_env.deinit();
    try test_env.assertOneTypeProblemMsgContains("Non Exhaustive Destructure", "Err(_)");
    try test_env.assertDefTypeOptions("result", "List(Str)", .{ .allow_type_errors = true });
}

// The function that destructures is itself inside another function.
test "issue 14123: top-level string's method result destructured in a nested function" {
    var test_env = try TestEnv.init("Test",
        \\str = "12"
        \\
        \\nested = |k| {
        \\    g = |_| {
        \\        Ok(x) = str.to_utf8().first()
        \\        x
        \\    }
        \\    g(k)
        \\}
        \\
        \\result = nested({})
    );
    defer test_env.deinit();
    try test_env.assertOneTypeProblemMsgContains("Non Exhaustive Destructure", "Err(_)");
    try test_env.assertDefTypeOptions("result", "U8", .{ .allow_type_errors = true });
}

// The string belongs to an enclosing function rather than to the top level.
test "issue 14123: enclosing function's string destructured in a nested function" {
    var test_env = try TestEnv.init("Test",
        \\in_fn = |k| {
        \\    s = "12"
        \\    g = |i| {
        \\        Ok(x) = s.to_utf8().get(i)
        \\        x
        \\    }
        \\    g(k)
        \\}
        \\
        \\result = in_fn(0)
    );
    defer test_env.deinit();
    try test_env.assertOneTypeProblemMsgContains("Non Exhaustive Destructure", "Err(_)");
    try test_env.assertDefTypeOptions("result", "U8", .{ .allow_type_errors = true });
}

// `outer` quantifies the receiver, so its scheme requires a `get` whose result
// holds only `Ok`, even though the pattern sits in a function inside it. A
// type whose `get` can also return `Err` does not meet that requirement.
test "issue 14123: enclosing function's parameter requires an Ok-only method" {
    const definitions =
        \\outer = |s| {
        \\    g = |_| {
        \\        Ok(x) = s.get()
        \\        x
        \\    }
        \\    g({})
        \\}
        \\
        \\A := [A].{
        \\    get : A -> Try(U8, [Bad])
        \\    get = |_| Err(Bad)
        \\}
        \\
        \\B := [B].{
        \\    get : B -> [Ok(U8)]
        \\    get = |_| Ok(7)
        \\}
        \\
    ;
    {
        var test_env = try TestEnv.init("Test", definitions ++
            \\
            \\result = outer(B.B)
        );
        defer test_env.deinit();
        try test_env.assertDefType("result", "U8");
    }
    {
        var test_env = try TestEnv.init("Test", definitions ++
            \\
            \\result = outer(A.A)
        );
        defer test_env.deinit();
        try test_env.assertOneTypeProblemMsgContains("Type Mismatch", "But I need it to have the type:");
    }
}

// Each use of `f` copies the method's result, and `g` copies a copy. Every one
// of them holds both of `first`'s tags once the string is a `Str`.
test "issue 14123: method result returned whole from a function that destructures it" {
    var test_env = try TestEnv.init("Test",
        \\str = "12"
        \\
        \\f = |_| {
        \\    r = str.to_utf8().first()
        \\    Ok(_) = r
        \\    r
        \\}
        \\
        \\g = |k| f(k)
        \\
        \\result = match g({}) {
        \\    Ok(x) => x
        \\    Err(ListWasEmpty) => 0
        \\}
    );
    defer test_env.deinit();
    try test_env.assertOneTypeProblemMsgContains("Non Exhaustive Destructure", "Err(_)");
    try test_env.assertDefTypeOptions("result", "U8", .{ .allow_type_errors = true });
}

// Two functions between the string's scope and the pattern: the site waits
// through both of their boundaries for the one that owns the string.
test "issue 14123: enclosing string's method result destructured two functions deeper" {
    var test_env = try TestEnv.init("Test",
        \\top = |k| {
        \\    s = "12"
        \\    a = |_| {
        \\        b = |i| {
        \\            Ok(x) = s.to_utf8().get(i)
        \\            x
        \\        }
        \\        b(k) + b(1)
        \\    }
        \\    a({}) + a({})
        \\}
        \\
        \\result = top(0)
    );
    defer test_env.deinit();
    try test_env.assertOneTypeProblemMsgContains("Non Exhaustive Destructure", "Err(_)");
    try test_env.assertDefTypeOptions("result", "U8", .{ .allow_type_errors = true });
}

// A use of `outer`'s own `g` asks its copy of the result for a tag that `g`'s
// pattern leaves out, so the mismatch is that use's, reported once.
test "issue 14123: use needs a tag the enclosing definition's pattern leaves out" {
    var test_env = try TestEnv.init("Test",
        \\outer = |s| {
        \\    g = |_| {
        \\        r = s.get()
        \\        Ok(_) = r
        \\        r
        \\    }
        \\    match g({}) {
        \\        Ok(n) => n
        \\        Bad => 0
        \\    }
        \\}
        \\
        \\B := [B].{
        \\    get : B -> [Ok(U8), Bad]
        \\    get = |_| Bad
        \\}
        \\
        \\result = outer(B.B)
    );
    defer test_env.deinit();
    try test_env.assertOneTypeProblemMsgContains("Type Mismatch", "But you are trying to use it as:");
}

// Each use's copy meets the same declared type, and each use is a mismatch of
// its own.
test "issue 14123: every use that needs a tag the definition leaves out is reported" {
    var test_env = try TestEnv.init("Test",
        \\Got : [Ok(U8), Bad]
        \\
        \\outer = |s| {
        \\    g = |_| {
        \\        r = s.get()
        \\        Ok(_) = r
        \\        r
        \\    }
        \\    first : Got
        \\    first = g(1.U8)
        \\    second : Got
        \\    second = g(2.U8)
        \\    third : Got
        \\    third = g(3.U8)
        \\    (first, second, third)
        \\}
    );
    defer test_env.deinit();
    try test_env.assertTypeErrorsContain(&.{ "first = g(1.U8)", "second = g(2.U8)", "third = g(3.U8)" });
}

// `fold` leaves its state's row open, so `f`'s pattern closes it once `str` is
// a `Str`. By then every use has settled at one type, and each is a mismatch.
test "issue 14123: identical uses that need a tag the definition leaves out are each reported" {
    var test_env = try TestEnv.init("Test",
        \\Got : [Ok(U8), Bad]
        \\
        \\str = "12"
        \\
        \\f = |start| {
        \\    r = str.to_utf8().fold(Ok(start), |_, byte| Ok(byte))
        \\    Ok(_) = r
        \\    r
        \\}
        \\
        \\first : U8 -> Got
        \\first = |n| f(n)
        \\
        \\second : U8 -> Got
        \\second = |n| f(n)
        \\
        \\third : U8 -> Got
        \\third = |n| f(n)
        \\
        \\fits : U8 -> [Ok(U8)]
        \\fits = |n| f(n)
    );
    defer test_env.deinit();
    try test_env.assertTypeErrorsContain(&.{ "first = |n| f(n)", "second = |n| f(n)", "third = |n| f(n)" });
}

// `get` decides what `r` is, so `is_ok` is `Try`'s method, not one looked up
// on the plain tag union the branches name.
test "issue 14123: method called on a matched result of a top-level string's method" {
    var test_env = try TestEnv.init("Test",
        \\str = "12"
        \\
        \\f = |i| {
        \\    r = str.to_utf8().get(i)
        \\    n = match r { Ok(x) => x, Err(OutOfBounds) => 0 }
        \\    if r.is_ok() n else 1
        \\}
        \\
        \\result = f(0)
    );
    defer test_env.deinit();
    try test_env.assertDefType("result", "U8");
}

// `a` and `b` have one result type, which the method `b` calls decides, so a
// use of `a` needs that method's requirement as much as a use of `b` does.
// The record inside the list belongs to `f`, so the boundary of the nested
// function that compares it leaves it open to become a `Counter`, as it is when
// `f` compares it itself.
test "issue 15162: nested function compares a record its enclosing function encoded" {
    var test_env = try TestEnv.init("Test",
        \\Counter := { k : Str }.{
        \\    is_eq : _
        \\    encoder_for : _
        \\}
        \\
        \\f = |s| {
        \\    r = { z: [] }
        \\    e = Json.to_str(r)
        \\    g = |b| r == { z: [{ k: b }] }
        \\    c = g(s)
        \\    t : List(Counter)
        \\    t = r.z
        \\    (e, c, t.len())
        \\}
    );
    defer test_env.deinit();
    try test_env.assertNoErrors();
    try test_env.assertDefType("f", "Str -> (Str, Bool, U64)");
}

test "issue 14123: recursive function whose peer calls a top-level string's method" {
    var test_env = try TestEnv.init("Test",
        \\str = "12"
        \\
        \\a = |n| if n == 0 b(n) else a(n - 1)
        \\
        \\b = |n| if n > 5 a(n - 1) else str.count_utf8_bytes()
        \\
        \\result = a(3.U64)
    );
    defer test_env.deinit();
    try test_env.assertDefType("result", "U64");
}

const Shape = enum {
    /// Functions that each match a method result on one outer string.
    shared_string,
    /// Functions that each have an outer string of their own.
    own_strings,
    /// The same strings, all defined before the first function.
    earlier_strings,
    /// One function with every match, on an outer string.
    one_function,
    /// One function with every match, on its parameter.
    parameter,
    /// One function whose matches each have a local string.
    local_strings,
    /// Functions nested in one that defines the string.
    nested_functions,
    /// Functions nested in one that defines the string and calls each of them.
    called_functions,
    /// Functions nested in one whose parameter they match a method result on.
    parameter_functions,
    /// The same functions, each called by the one around them.
    called_parameter_functions,
    /// Functions nested in one whose parameters give both the string and the
    /// index, so that nothing of either is in their own types.
    outer_index_functions,
    /// The same functions, each called by the one around them.
    called_outer_index_functions,
    /// Functions nested in one that each match a method result on one of its
    /// parameters and add to another.
    two_parameter_functions,
    /// The same functions, each called by the one around them.
    called_two_parameter_functions,
    /// Functions nested in one that each compare its parameter with an
    /// interpolation of their own.
    interpolating_functions,
    /// The same functions, each called by the one around them.
    called_interpolating_functions,
    /// Functions nested in one that each compare a method result on its
    /// parameter with a string literal.
    quote_result_functions,
    /// The same functions, each called by the one around them.
    called_quote_result_functions,
    /// Functions nested in one that each compare a method result on its
    /// parameter with a number literal.
    numeral_result_functions,
    /// The same functions, each called by the one around them.
    called_numeral_result_functions,
    /// Functions nested in one that each compare a method result on its
    /// parameter with an interpolation.
    interpolation_result_functions,
    /// The same functions, each called by the one around them.
    called_interpolation_result_functions,
    /// Functions nested in one that each compare a method result on its
    /// parameter with an interpolation of another method result.
    method_part_result_functions,
    /// The same functions, each called by the one around them.
    called_method_part_result_functions,
    /// Functions nested in one that each compare its parameter with an
    /// interpolation, and a method result on it with a string literal.
    two_literal_functions,
    /// The same functions, each called by the one around them.
    called_two_literal_functions,
    /// Functions that each have a parameter, a function nested in them that
    /// matches a method result on it, and one nested in that calling it.
    own_nested_functions,
    /// Functions that each match one outer method result.
    shared_result,
    /// Functions that each return a method result on one outer string.
    returned_results,
    /// Functions that each return the string beside a method result on it.
    returned_strings,
    /// The same functions, each with a number literal that defaults in it.
    returned_strings_and_literals,
    /// Functions that each return the string beside the result of a function
    /// nested in them that calls a method on it.
    returned_strings_and_nested,
    /// Functions that each use one that matches a method result.
    uses,
    /// Outer strings a function each uses as a `Str`, after all of them.
    decided_strings,
    /// Annotated methods that each call the next.
    forward_methods,
    /// Calls in one function to annotated methods declared after it.
    forward_calls,
    /// `for` loops, one in each function.
    loops,
    /// Constants that each compare two records.
    compared_records,
};

/// Programs with many calls that checking rejects.
const Rejected = enum {
    /// Functions that each have a requirement of their own, and beside each a
    /// call to a method a string literal does not have.
    calls,
    /// Calls to different missing methods of one outer string.
    shared_string,
    /// Outer strings a function each calls a missing method on.
    outer_strings,
    /// Calls to a missing method of a number literal.
    numbers,
    /// Calls to a missing method of an interpolation.
    interpolations,
    /// Calls to a method `Str` has, with an argument of the wrong type.
    wrong_arguments,
    /// Uses of one function that calls a method its argument does not have.
    uses,
    /// Uses of a function annotated with that requirement.
    annotated_uses,
    /// Functions in one function, each called with such an argument.
    called_functions,
    /// The same functions, each called in a function of its own.
    called_nested_functions,
    /// Missing methods called in functions nested in one function.
    nested_functions,
    /// Missing methods called in one function's body.
    one_function,
    /// Calls to one method whose own requirement its argument does not have.
    derived_calls,
    /// Records of a field and a missing method's result.
    records,
    /// Missing methods of records that hold a number whose type a default chose.
    records_of_numbers,
    /// Number literals too large for their annotated types.
    large_numbers,
    /// Mutable functions called with a number and then with a string.
    mutable_functions,
    /// Functions that read an item of an argument that may be any tuple.
    tuple_items,
    /// Interpolations of a number literal, in one function.
    number_parts,
    /// `for` loops over a number.
    loops,
    /// Missing methods called in `main!`, whose results are used in it.
    used_results,

    fn write(self: Rejected, w: *std.Io.Writer, count: usize) std.Io.Writer.Error!void {
        switch (self) {
            .shared_string => try w.writeAll("str = \"12\"\n\n"),
            .uses => try w.writeAll("f = |x| x.nope()\n\n"),
            .annotated_uses => try w.writeAll("f : a -> U64 where [a.nope : a -> U64]\nf = |x| x.nope()\n\n"),
            .called_functions, .called_nested_functions, .nested_functions, .one_function => try w.writeAll("f = |str, i| {\n"),
            .derived_calls => try w.writeAll("A := [A(U64)].{\n    go : A, a -> U64 where [a.nope : a -> U64]\n    go = |_, x| x.nope()\n}\n\n"),
            .mutable_functions, .number_parts => try w.writeAll("f = |_| {\n"),
            .used_results => try w.writeAll("main! = |_| {\n"),
            .calls, .outer_strings, .numbers, .interpolations, .wrong_arguments, .records, .records_of_numbers, .large_numbers, .tuple_items, .loops => {},
        }
        for (0..count) |i| switch (self) {
            .calls => try w.print("f{d} = |x| x.keep{d}()\n\ng{d} = |_| \"a\".nope{d}()\n\n", .{ i, i, i, i }),
            .shared_string => try w.print("f{d} = |i| str.nope{d}(i)\n\n", .{ i, i }),
            .outer_strings => try w.print("str{d} = \"12\"\n\nf{d} = |i| str{d}.nope(i)\n\n", .{ i, i, i }),
            .numbers => try w.print("f{d} = |_| 3.nope()\n\n", .{i}),
            .interpolations => try w.print("f{d} = |x| \"a${{x}}b\".nope()\n\n", .{i}),
            .wrong_arguments => try w.print("f{d} = |_| \"a\".concat(1.U64)\n\n", .{i}),
            .uses, .annotated_uses => try w.print("u{d} = |_| f(\"a\")\n\n", .{i}),
            .called_functions => try w.print("    f{d} = |s| s.keep(str)\n    _r{d} = f{d}(\"a\")\n", .{ i, i, i }),
            .called_nested_functions => try w.print("    f{d} = |s| s.keep(str)\n    _r{d} = |_| f{d}(\"a\")\n", .{ i, i, i }),
            .nested_functions => try w.print("    _f{d} = |j| \"a\".nope(str.get(i + j))\n", .{i}),
            .one_function => try w.print("    _r{d} = \"a\".nope(str)\n", .{i}),
            .derived_calls => try w.print("u{d} = |x| (x.keep(), A.A(1).go(\"a\"))\n\n", .{i}),
            .records => try w.print("f{d} = |r| {{ a: r.x, b: \"k\".nope{d}(r) }}\n\n", .{ i, i }),
            .records_of_numbers => try w.print("x{d} = {{ z: 2 }}.nope()\n\n", .{i}),
            .large_numbers => try w.print("f{d} : U8\nf{d} = 300\n\n", .{ i, i }),
            .tuple_items => try w.print("f{d} = |t| t.0\n\n", .{i}),
            .number_parts => try w.print("    _r{d} = \"a${{1}}b\"\n", .{i}),
            .used_results => try w.print("    x{d} = \"a\".nope{d}()\n    _y{d} = x{d}.more()\n", .{ i, i, i, i }),
            .loops => try w.print("f{d} = |_| {{\n    for _ in 1.U64 {{}}\n    0.U64\n}}\n\n", .{i}),
            .mutable_functions => try w.print("    var $g{d} = |x| [x]\n    _a{d} = $g{d}(1)\n    _b{d} = $g{d}(\"a\")\n", .{ i, i, i, i, i }),
        };
        switch (self) {
            .called_functions, .called_nested_functions, .nested_functions, .one_function => try w.writeAll("    (str, i)\n}\n"),
            .mutable_functions, .number_parts => try w.writeAll("    0.U64\n}\n"),
            .used_results => try w.writeAll("    Ok({})\n}\n"),
            .calls, .shared_string, .outer_strings, .numbers, .interpolations, .wrong_arguments, .uses, .annotated_uses, .derived_calls, .records, .records_of_numbers, .large_numbers, .tuple_items, .loops => {},
        }
    }
};

/// What the checker's passes over open method choices, and over the literals,
/// requirements and schemes that wait for them, have looked at, and what its
/// failures looked up.
/// Kinds of program whose method calls are on records and tag unions of
/// top-level constants, each of which waits until the module's end to be
/// decided.
const OuterRecord = enum {
    /// Constants that each compare one shared record.
    compared,
    /// Functions that each compare one shared record.
    compared_in_functions,
    /// Constants that each compare one shared list of records.
    compared_in_list,
    /// Constants that each compare one shared tag union.
    compared_tags,
    /// Constants that each encode a record of their own.
    encoded_own,
    /// Constants that each encode one shared record.
    encoded,
    /// Functions that each encode one shared record.
    encoded_in_functions,
    /// Functions that each compare one shared record, and a record of their own
    /// whose field's type is settled there.
    compared_with_own,
    /// Constants that each compare a record of their own, whose types are all
    /// decided afterwards, in the same order.
    compared_then_decided,
    /// Calls that each compare one shared record through a function.
    compared_by_calls,
    /// Constants that each call a missing method on one shared record.
    missing_method,

    fn write(self: OuterRecord, w: *std.Io.Writer, count: usize) std.Io.Writer.Error!void {
        try w.writeAll(switch (self) {
            .compared, .compared_in_functions, .encoded, .encoded_in_functions, .compared_with_own, .missing_method => "y = { z: 2.U8 }\n\n",
            .compared_by_calls => "y = { z: 2.U8 }\n\nsame = |a, b| a == b\n\n",
            .compared_in_list => "y = [{ z: 2.U8 }]\n\n",
            .compared_tags => "y = [A(2.U8), B]\n\n",
            .encoded_own, .compared_then_decided => "",
        });
        for (0..count) |i| switch (self) {
            .compared => try w.print("x{d} = y == {{ z: 3.U8 }}\n\n", .{i}),
            .compared_in_functions => try w.print("f{d} = |n| y == {{ z: n }}\n\n", .{i}),
            .compared_in_list => try w.print("x{d} = y == [{{ z: 3.U8 }}]\n\n", .{i}),
            .compared_tags => try w.print("x{d} = y == [B]\n\n", .{i}),
            .encoded_own => try w.print("x{d} = Json.to_str({{ z: 2.U8 }})\n\n", .{i}),
            .encoded => try w.print("x{d} = Json.to_str(y)\n\n", .{i}),
            .encoded_in_functions => try w.print("f{d} = |s| if s == \"\" s else Json.to_str(y)\n\n", .{i}),
            .compared_with_own => try w.print("f{d} = |s| {{\n\tr = {{ a: s }}\n\tr == {{ a: \"x\" }} and y == {{ z: 3.U8 }}\n}}\n\n", .{i}),
            .compared_then_decided => try w.print("y{d} = {{ z: 2.U8 }}\n\nx{d} = y{d} == {{ z: 3.U8 }}\n\n", .{ i, i, i }),
            .compared_by_calls => try w.print("f{d} = |s| same(s, \"x\") and same(y, {{ z: 3.U8 }})\n\n", .{i}),
            .missing_method => try w.print("x{d} = y.nope()\n\n", .{i}),
        };
        if (self == .compared_then_decided) {
            for (0..count) |i| try w.print("w{d} : {{ z : U8 }}\nw{d} = y{d}\n\n", .{ i, i, i });
        }
    }
};

const Work = struct {
    choices: usize,
    waiting: usize,
    candidates: usize,
    literals: usize,
    requirements: usize,
    schemes: usize,
    reached: usize,
    deduplicated: usize,
    joined: usize,
    same_method: usize,
    queued: usize,
    interpolations: usize,
    failures: usize,
    failure_lists: usize,
    var_calls: usize,
    literal_kinds: usize,
    snapshots: usize,
    tuple_accesses: usize,
    predeclared_uses: usize,
    constant_requirements: usize,
    deferred_entries: usize,
    dependency_bindings: usize,
};

/// The work of checking `count` matches or functions.
fn workOf(shape: Shape, count: usize) TestEnv.TestEnvError!Work {
    var source = std.Io.Writer.Allocating.init(std.testing.allocator);
    defer source.deinit();
    const w = &source.writer;
    switch (shape) {
        .shared_string, .one_function, .shared_result, .returned_results, .returned_strings, .returned_strings_and_literals, .returned_strings_and_nested, .uses => try w.writeAll("str = \"12\"\n\n"),
        .earlier_strings, .decided_strings => for (0..count) |i| try w.print("str{d} = \"12\"\n\n", .{i}),
        .own_strings, .parameter, .local_strings, .nested_functions, .called_functions, .parameter_functions, .called_parameter_functions, .outer_index_functions, .called_outer_index_functions, .two_parameter_functions, .called_two_parameter_functions, .interpolating_functions, .called_interpolating_functions, .quote_result_functions, .called_quote_result_functions, .numeral_result_functions, .called_numeral_result_functions, .interpolation_result_functions, .called_interpolation_result_functions, .method_part_result_functions, .called_method_part_result_functions, .two_literal_functions, .called_two_literal_functions, .own_nested_functions, .forward_methods, .forward_calls, .loops, .compared_records => {},
    }
    switch (shape) {
        .shared_result => try w.writeAll("shared = str.to_utf8().get(0)\n\n"),
        .uses => try w.writeAll("f = |i| match str.to_utf8().get(i) { Ok(x) => x, Err(_) => 0 }\n\n"),
        .one_function, .local_strings => try w.writeAll("f = |i| {\n"),
        .parameter, .parameter_functions, .called_parameter_functions, .outer_index_functions, .called_outer_index_functions, .interpolating_functions, .called_interpolating_functions, .quote_result_functions, .called_quote_result_functions, .numeral_result_functions, .called_numeral_result_functions, .interpolation_result_functions, .called_interpolation_result_functions, .method_part_result_functions, .called_method_part_result_functions, .two_literal_functions, .called_two_literal_functions => try w.writeAll("f = |str, i| {\n"),
        .two_parameter_functions, .called_two_parameter_functions => try w.writeAll("f = |str, i, k| {\n"),
        .nested_functions, .called_functions => try w.writeAll("f = |i| {\n    str = \"12\"\n"),
        .forward_methods => try w.writeAll("A := [A(U64)].{\n"),
        .forward_calls => try w.writeAll("use = |_| {\n    a = A.A(1)\n"),
        .shared_string, .own_strings, .earlier_strings, .own_nested_functions, .returned_results, .returned_strings, .returned_strings_and_literals, .returned_strings_and_nested, .decided_strings, .loops, .compared_records => {},
    }
    for (0..count) |i| {
        switch (shape) {
            .shared_string => try w.print("f{d} = |i| match str.to_utf8().get(i)", .{i}),
            .own_strings => try w.print("str{d} = \"12\"\n\nf{d} = |i| match str{d}.to_utf8().get(i)", .{ i, i, i }),
            .earlier_strings => try w.print("f{d} = |i| match str{d}.to_utf8().get(i)", .{ i, i }),
            .one_function, .parameter => try w.print("    _r{d} = match str.to_utf8().get(i)", .{i}),
            .local_strings => try w.print("    str{d} = \"12\"\n    _r{d} = match str{d}.to_utf8().get(i)", .{ i, i, i }),
            .nested_functions, .parameter_functions => try w.print("    _f{d} = |j| match str.to_utf8().get(i + j)", .{i}),
            .called_functions, .called_parameter_functions => try w.print("    f{d} = |j| match str.to_utf8().get(i + j)", .{i}),
            .outer_index_functions => try w.print("    _f{d} = |_| match str.to_utf8().get(i + 1)", .{i}),
            .called_outer_index_functions => try w.print("    f{d} = |_| match str.to_utf8().get(i + 1)", .{i}),
            .two_parameter_functions => try w.print("    _f{d} = |_| match str.to_utf8().get(k + 1) {{ Ok(_) => i + 1, Err(_) => i }}\n", .{i}),
            .called_two_parameter_functions => try w.print("    f{d} = |_| match str.to_utf8().get(k + 1) {{ Ok(_) => i + 1, Err(_) => i }}\n", .{i}),
            .interpolating_functions => try w.print("    _f{d} = |part| str == \"a${{part}}b\"\n", .{i}),
            .called_interpolating_functions => try w.print("    f{d} = |part| str == \"a${{part}}b\"\n", .{i}),
            .quote_result_functions => try w.print("    _f{d} = |part| str.concat(part) == \"ab\"\n", .{i}),
            .called_quote_result_functions => try w.print("    f{d} = |part| str.concat(part) == \"ab\"\n", .{i}),
            .numeral_result_functions => try w.print("    _f{d} = |part| str.plus(part) == 3\n", .{i}),
            .called_numeral_result_functions => try w.print("    f{d} = |part| str.plus(part) == 3\n", .{i}),
            .interpolation_result_functions => try w.print("    _f{d} = |part| str.concat(part) == \"a${{part}}\"\n", .{i}),
            .called_interpolation_result_functions => try w.print("    f{d} = |part| str.concat(part) == \"a${{part}}\"\n", .{i}),
            .method_part_result_functions => try w.print("    _f{d} = |part| str.concat(part) == \"a${{part.trim()}}\"\n", .{i}),
            .called_method_part_result_functions => try w.print("    f{d} = |part| str.concat(part) == \"a${{part.trim()}}\"\n", .{i}),
            .two_literal_functions => try w.print("    _f{d} = |part| str == \"a${{part}}b\" and str.concat(part) == \"ab\"\n", .{i}),
            .called_two_literal_functions => try w.print("    f{d} = |part| str == \"a${{part}}b\" and str.concat(part) == \"ab\"\n", .{i}),
            .own_nested_functions => try w.print(
                \\f{d} = |str, i| {{
                \\    g = |j| {{
                \\        h = |k| match str.to_utf8().get(k) {{ Ok(x) => x, Err(_) => 0 }}
                \\        h(j)
                \\    }}
                \\    g(i)
                \\}}
                \\
            , .{i}),
            .shared_result => try w.print("f{d} = |_| match shared", .{i}),
            .returned_results => try w.print("f{d} = |i| str.to_utf8().get(i)\n", .{i}),
            .returned_strings => try w.print("f{d} = |i| (str, str.to_utf8().get(i))\n", .{i}),
            .returned_strings_and_literals => try w.print("f{d} = |i| (str, str.to_utf8().get(i), 1 == 2)\n", .{i}),
            .returned_strings_and_nested => try w.print("f{d} = |i| {{\n    g = |j| str.to_utf8().get(j)\n    (str, g(i))\n}}\n", .{i}),
            .uses => try w.print("u{d} = |i| f(i)\n", .{i}),
            .forward_methods => try w.print("    m{d} : A, U64 -> U64\n    m{d} = |a, i| a.m{d}(i)\n", .{ i, i, i + 1 }),
            .forward_calls => try w.print("    _r{d} = a.m{d}(1)\n", .{ i, i }),
            .loops => try w.print("f{d} = |list| {{\n    for _ in list {{}}\n    0.U64\n}}\n", .{i}),
            .compared_records => try w.print("x{d} = {{ z: 2.U8 }} == {{ z: 3.U8 }}\n", .{i}),
            .decided_strings => try w.print("f{d} = |s| Str.concat(str{d}, s)\n", .{ i, i }),
        }
        switch (shape) {
            .shared_string, .own_strings, .earlier_strings, .one_function, .parameter, .local_strings, .nested_functions, .called_functions, .parameter_functions, .called_parameter_functions, .outer_index_functions, .called_outer_index_functions, .shared_result => try w.writeAll(" { Ok(x) => x, Err(_) => 0 }\n"),
            .own_nested_functions, .returned_results, .returned_strings, .returned_strings_and_literals, .returned_strings_and_nested, .uses, .decided_strings, .forward_methods, .forward_calls, .loops, .compared_records, .two_parameter_functions, .called_two_parameter_functions, .interpolating_functions, .called_interpolating_functions, .quote_result_functions, .called_quote_result_functions, .numeral_result_functions, .called_numeral_result_functions, .interpolation_result_functions, .called_interpolation_result_functions, .method_part_result_functions, .called_method_part_result_functions, .two_literal_functions, .called_two_literal_functions => {},
        }
        switch (shape) {
            .called_functions, .called_parameter_functions, .called_outer_index_functions, .called_two_parameter_functions, .called_interpolating_functions, .called_quote_result_functions, .called_numeral_result_functions, .called_interpolation_result_functions, .called_method_part_result_functions, .called_two_literal_functions => try w.print("    _a{d} = f{d}(i)\n", .{ i, i }),
            .shared_string, .own_strings, .earlier_strings, .one_function, .parameter, .local_strings, .nested_functions, .parameter_functions, .outer_index_functions, .own_nested_functions, .shared_result, .returned_results, .returned_strings, .returned_strings_and_literals, .returned_strings_and_nested, .uses, .decided_strings, .forward_methods, .forward_calls, .loops, .compared_records, .two_parameter_functions, .interpolating_functions, .quote_result_functions, .numeral_result_functions, .interpolation_result_functions, .method_part_result_functions, .two_literal_functions => {},
        }
    }
    switch (shape) {
        .one_function, .parameter, .local_strings, .nested_functions, .called_functions, .parameter_functions, .called_parameter_functions, .outer_index_functions, .called_outer_index_functions, .two_parameter_functions, .called_two_parameter_functions, .interpolating_functions, .called_interpolating_functions, .quote_result_functions, .called_quote_result_functions, .numeral_result_functions, .called_numeral_result_functions, .interpolation_result_functions, .called_interpolation_result_functions, .method_part_result_functions, .called_method_part_result_functions, .two_literal_functions, .called_two_literal_functions => try w.writeAll("    i\n}\n"),
        .shared_string, .own_strings, .earlier_strings, .own_nested_functions, .shared_result, .returned_results, .returned_strings, .returned_strings_and_literals, .returned_strings_and_nested, .uses, .decided_strings, .loops, .compared_records => {},
        .forward_methods => try w.print("    m{d} : A, U64 -> U64\n    m{d} = |_, i| i\n}}\n", .{ count, count }),
        .forward_calls => {
            try w.writeAll("    a\n}\n\nA := [A(U64)].{\n");
            for (0..count) |i| try w.print("    m{d} : A, U64 -> U64\n    m{d} = |_, i| i\n", .{ i, i });
            try w.writeAll("}\n");
        },
    }

    var env = try TestEnv.init("Test", source.written());
    defer env.deinit();
    const checker = &env.checker;
    // Matching a constant is a warning of its own.
    if (shape == .shared_result) {
        for (checker.problems.problems.items) |item| try std.testing.expect(item == .comptime_condition);
    } else try env.assertNoErrors();
    return workIn(checker);
}

/// The work of checking a program with `count` rejected calls.
fn rejectedWorkOf(shape: Rejected, count: usize) TestEnv.TestEnvError!Work {
    var source = std.Io.Writer.Allocating.init(std.testing.allocator);
    defer source.deinit();
    try shape.write(&source.writer, count);
    var env = try TestEnv.init("Test", source.written());
    defer env.deinit();
    // A string's missing methods are one problem that names each of them.
    const problems = if (shape == .shared_string) 1 else count;
    try std.testing.expectEqual(problems, env.checker.problems.problems.items.len);
    return workIn(&env.checker);
}

/// The work of checking a program with `count` method calls on records of
/// top-level constants.
fn outerRecordWorkOf(shape: OuterRecord, count: usize) TestEnv.TestEnvError!Work {
    var source = std.Io.Writer.Allocating.init(std.testing.allocator);
    defer source.deinit();
    try shape.write(&source.writer, count);
    var env = try TestEnv.init("Test", source.written());
    defer env.deinit();
    if (shape != .missing_method) try env.assertNoErrors();
    return workIn(&env.checker);
}

fn workIn(checker: *const Check) Work {
    return .{
        .choices = checker.pending_choices.test_work,
        .waiting = checker.flex_waiters.test_work,
        .candidates = checker.test_ambiguity_candidate_visits,
        .literals = checker.test_pending_literal_visits,
        .requirements = checker.test_pending_requirement_visits,
        .schemes = checker.test_scheme_retirement_visits,
        .reached = checker.test_reachable_visits,
        .deduplicated = checker.test_deduplication_visits,
        .joined = checker.unify_scratch.test_constraint_reads,
        .same_method = checker.test_same_method_visits,
        .queued = checker.test_queued_relation_visits,
        .interpolations = checker.test_interpolation_visits,
        .failures = checker.failure_index.entries.test_work,
        .failure_lists = checker.failure_index.test_work,
        .var_calls = checker.failure_index.var_calls.test_work,
        .literal_kinds = checker.literal_kinds.test_work,
        .snapshots = checker.snapshots.test_capture_steps,
        .tuple_accesses = checker.test_tuple_access_visits,
        .predeclared_uses = checker.test_predeclared_use_visits,
        .constant_requirements = checker.test_constant_requirement_visits,
        .deferred_entries = checker.test_deferred_entry_visits,
        .dependency_bindings = checker.test_dependency_binding_visits,
    };
}

/// How far a count may be from exactly linear. A requirement list moves each
/// time its length reaches a power of two, and a pass then reads it from its
/// start again. All of those readings together are as long as the list, give or
/// take where between two functions each move falls, which varies only for a
/// list that gains several requirements from each function. One reading for
/// every thousand pairs of functions would already exceed this.
fn rereadOffset(shape: Shape) usize {
    return switch (shape) {
        .two_literal_functions, .called_two_literal_functions => 4,
        .shared_string, .own_strings, .earlier_strings, .one_function, .parameter, .local_strings, .nested_functions, .called_functions, .parameter_functions, .called_parameter_functions, .outer_index_functions, .called_outer_index_functions, .two_parameter_functions, .called_two_parameter_functions, .interpolating_functions, .called_interpolating_functions, .quote_result_functions, .called_quote_result_functions, .numeral_result_functions, .called_numeral_result_functions, .interpolation_result_functions, .called_interpolation_result_functions, .method_part_result_functions, .called_method_part_result_functions, .own_nested_functions, .shared_result, .returned_results, .returned_strings, .returned_strings_and_literals, .returned_strings_and_nested, .uses, .decided_strings, .forward_methods, .forward_calls, .loops, .compared_records => 0,
    };
}

// The strings and the number default together, and each class that joins the
// default's type gives up its number, which a class made later takes. A failure
// still finds the default that chose its own class.
test "issue 14123: each failure on a defaulted type finds its default" {
    const source =
        \\literal_signature = 35.plus("s")
        \\
        \\shared_literals = if True 1 else "s"
        \\
        \\string_method = "s".foo()
    ;
    var test_env = try TestEnv.init("Test", source);
    defer test_env.deinit();
    try std.testing.expectEqual(@as(usize, 3), try test_env.typeProblemCount());
}

// What a boundary has to look at is what its definition added or changed,
// however much of the module is still open, so each further match or function
// adds the same work.
test "issue 14123: matches on outer method results take linear work" {
    var linear = true;
    for (std.enums.values(Shape)) |shape| {
        const works = [_]Work{ try workOf(shape, 32), try workOf(shape, 64), try workOf(shape, 128) };
        if (!growsLinearly(@tagName(shape), works, rereadOffset(shape))) linear = false;
    }
    try std.testing.expect(linear);
}

// Each rejected call looks up what concerns it, however many others the module
// has, so each further one adds the same work.
test "issue 14123: rejected calls take linear work" {
    var linear = true;
    for (std.enums.values(Rejected)) |shape| {
        const works = [_]Work{ try rejectedWorkOf(shape, 32), try rejectedWorkOf(shape, 64), try rejectedWorkOf(shape, 128) };
        if (!growsLinearly(@tagName(shape), works, 0)) linear = false;
    }
    try std.testing.expect(linear);
}

test "issue 14123: method calls on shared records and tag unions take linear work" {
    var linear = true;
    for (std.enums.values(OuterRecord)) |shape| {
        const works = [_]Work{ try outerRecordWorkOf(shape, 32), try outerRecordWorkOf(shape, 64), try outerRecordWorkOf(shape, 128) };
        // The queue is made whole each time half of its places are empty, which
        // rounds how many entries that visits.
        const offset: usize = if (shape == .compared_then_decided) 4 else 0;
        if (!growsLinearly(@tagName(shape), works, offset)) linear = false;
    }
    try std.testing.expect(linear);
}

/// Whether each count of the work at 32, 64 and 128 matches, functions or calls
/// grew in proportion, within `offset`.
fn growsLinearly(name: []const u8, works: [3]Work, offset: usize) bool {
    var linear = true;
    inline for (@typeInfo(Work).@"struct".field_names) |pass| {
        const counts = [_]usize{ @field(works[0], pass), @field(works[1], pass), @field(works[2], pass) };
        // Each count can only grow with the program.
        const grew = counts[2] - counts[1];
        const expected = 2 * (counts[1] - counts[0]);
        if (@max(grew, expected) - @min(grew, expected) > offset) {
            linear = false;
            std.debug.print("{s}, {s}: 32: {d}; 64: {d}; 128: {d}\n", .{ name, pass, counts[0], counts[1], counts[2] });
        }
    }
    return linear;
}
