//! A method that syntax calls must be pure (design.md "Methods Called By
//! Syntax Are Pure"): every kind of syntax accepts a pure method and rejects an
//! effectful one, and an explicit call accepts both.
const std = @import("std");
const TestEnv = @import("TestEnv.zig");

const testing = std.testing;

const effect_hint = "This function is effectful, but a pure function is expected.";

const Outcome = struct {
    /// Reports that say syntax needed a pure method and found an effectful one.
    rejections: usize = 0,
    /// Every other report, apart from the warning that an effectful function's
    /// name must end in `!`, which no method that syntax calls can satisfy.
    others: usize = 0,
};

fn outcomeOf(env: *TestEnv) TestEnv.TestEnvError!Outcome {
    try env.assertNoParseProblems();
    var builder = try env.initReportBuilder();
    defer builder.deinit();
    var outcome: Outcome = .{};
    for (env.checker.problems.problems.items) |problem| {
        var report = try builder.build(problem);
        defer report.deinit();
        if (std.mem.eql(u8, report.title, "Effectful Function Name")) continue;
        var text = try std.array_list.Managed(u8).initCapacity(testing.allocator, 256);
        defer text.deinit();
        try TestEnv.renderReportToMarkdownBuffer(&text, &report);
        if (std.mem.eql(u8, report.title, "Type Mismatch") and std.mem.find(u8, text.items, effect_hint) != null) {
            outcome.rejections += 1;
        } else {
            outcome.others += 1;
            std.debug.print("unexpected report:\n{s}\n", .{text.items});
        }
    }
    return outcome;
}

fn expectAccepted(source: []const u8) TestEnv.TestEnvError!void {
    var env = try TestEnv.init("Test", source);
    defer env.deinit();
    errdefer std.debug.print("source:\n{s}\n", .{source});
    try testing.expectEqual(Outcome{}, try outcomeOf(&env));
}

fn expectRejected(source: []const u8) TestEnv.TestEnvError!void {
    var env = try TestEnv.init("Test", source);
    defer env.deinit();
    errdefer std.debug.print("source:\n{s}\n", .{source});
    try testing.expectEqual(Outcome{ .rejections = 1 }, try outcomeOf(&env));
}

const Syntax = struct {
    /// The method the syntax calls.
    method: []const u8,
    /// The method's parameter and result types.
    params: []const u8,
    ret: []const u8,
    /// The method's implementation, as a lambda's parameters and result.
    args: []const u8,
    body: []const u8,
    /// Other methods of the type that the syntax needs.
    also: []const u8 = "",
    /// The body of `use`, a function of two `T` values, containing the syntax.
    use: []const u8,
};

const numeral_type = "Try(T, [InvalidNumeral(Str)])";
const quote_type = "Try(T, [BadQuotedBytes(Str)])";
const pure_eq = "    is_eq : T, T -> Bool\n    is_eq = |a, b| a.n == b.n\n";
const pure_numeral = "    from_numeral : Numeral -> " ++ numeral_type ++ "\n    from_numeral = |_| Ok(T.{ n: 1 })\n";
const pure_quote = "    from_quote : Str -> " ++ quote_type ++ "\n    from_quote = |_| Ok(T.{ n: 1 })\n";

fn operator(comptime method: []const u8, comptime ret: []const u8, comptime body: []const u8, comptime use: []const u8) Syntax {
    return .{ .method = method, .params = "T, T", .ret = ret, .args = "_, _", .body = body, .use = use };
}

const syntaxes = [_]Syntax{
    operator("plus", "T", "T.{ n: 1 }", "a + b"),
    operator("minus", "T", "T.{ n: 1 }", "a - b"),
    operator("times", "T", "T.{ n: 1 }", "a * b"),
    operator("div_by", "T", "T.{ n: 1 }", "a / b"),
    operator("div_trunc_by", "T", "T.{ n: 1 }", "a // b"),
    operator("rem_by", "T", "T.{ n: 1 }", "a % b"),
    operator("is_eq", "Bool", "True", "a == b"),
    operator("is_eq", "Bool", "True", "a != b"),
    operator("is_lt", "Bool", "True", "a < b"),
    operator("is_lte", "Bool", "True", "a <= b"),
    operator("is_gt", "Bool", "True", "a > b"),
    operator("is_gte", "Bool", "True", "a >= b"),
    operator("range_exclusive_to", "Range(T)", "crash \"unused\"", "a..<b"),
    operator("range_inclusive_to", "Range(T)", "crash \"unused\"", "a..=b"),
    .{ .method = "negate", .params = "T", .ret = "T", .args = "a", .body = "a", .use = "(-a, b)" },
    // Structural equality calls the `is_eq` of what the values hold.
    operator("is_eq", "Bool", "True", "{ x: a } == { x: b }"),
    operator("is_eq", "Bool", "True", "(a, 1.U64) == (b, 1)"),
    operator("is_eq", "Bool", "True", "Ok(a) == Ok(b)"),
    operator("is_eq", "Bool", "True", "[a] == [b]"),
    // Literals.
    .{ .method = "from_numeral", .params = "Numeral", .ret = numeral_type, .args = "_", .body = "Ok(T.{ n: 1 })", .use = "[a, b, 3]" },
    .{ .method = "from_numeral", .params = "Numeral", .ret = numeral_type, .args = "_", .body = "Ok(T.{ n: 1 })", .use = "(a, b, 3.T)" },
    .{ .method = "from_quote", .params = "Str", .ret = quote_type, .args = "_", .body = "Ok(T.{ n: 1 })", .use = "[a, b, \"three\"]" },
    .{
        .method = "from_interpolation",
        .params = "List(Str)",
        .ret = "Try((Iter(Str) -> T), [InvalidInterpolation(Str)])",
        .args = "_",
        .body = "Ok(|_| T.{ n: 1 })",
        .use = "{\n    s = \"x\"\n    [a, b, \"${s}y\"]\n}",
    },
    // Literal patterns convert the literal and compare against it.
    .{
        .method = "from_numeral",
        .params = "Numeral",
        .ret = numeral_type,
        .args = "_",
        .body = "Ok(T.{ n: 1 })",
        .also = pure_eq,
        .use = "match a {\n    3 => a\n    _ => b\n}",
    },
    .{
        .method = "is_eq",
        .params = "T, T",
        .ret = "Bool",
        .args = "_, _",
        .body = "True",
        .also = pure_numeral,
        .use = "match a {\n    3 => a\n    _ => b\n}",
    },
    .{
        .method = "from_quote",
        .params = "Str",
        .ret = quote_type,
        .args = "_",
        .body = "Ok(T.{ n: 1 })",
        .also = pure_eq,
        .use = "match a {\n    \"three\" => a\n    _ => b\n}",
    },
    .{
        .method = "is_eq",
        .params = "T, T",
        .ret = "Bool",
        .args = "_, _",
        .body = "True",
        .also = pure_quote,
        .use = "match a {\n    \"three\" => a\n    _ => b\n}",
    },
    // `for` loops. `iter` has to return the builtin `Iter`, so the loop's `next`
    // is always the builtin's pure one.
    .{
        .method = "iter",
        .params = "T",
        .ret = "Iter(U64)",
        .args = "a",
        .body = "[a.n].iter()",
        .use = "{\n    var $sum = b.n\n    for item in a {\n        $sum = $sum + item\n    }\n    $sum\n}",
    },
};

const Method = enum { pure, effectful, effectful_unannotated };

fn sourceOf(gpa: std.mem.Allocator, syntax: Syntax, method: Method, use_header: []const u8) std.mem.Allocator.Error![]u8 {
    const arrow = if (method == .pure) "->" else "=>";
    const annotation = if (method == .effectful_unannotated) "" else try std.fmt.allocPrint(gpa, "    {s} : {s} {s} {s}\n", .{ syntax.method, syntax.params, arrow, syntax.ret });
    defer if (annotation.len != 0) gpa.free(annotation);
    const effect = if (method == .pure) "" else "        _ = effect!(1)\n";
    return std.fmt.allocPrint(gpa,
        \\effect! : U64 => U64
        \\effect! = |n| n
        \\
        \\T := {{ n : U64 }}.{{
        \\{s}    {s} = |{s}| {{
        \\{s}        {s}
        \\    }}
        \\{s}}}
        \\
        \\{s} = |a, b| {s}
        \\
    , .{ annotation, syntax.method, syntax.args, effect, syntax.body, syntax.also, use_header, syntax.use });
}

test "every kind of syntax accepts a pure method" {
    const gpa = testing.allocator;
    for (syntaxes) |syntax| {
        const source = try sourceOf(gpa, syntax, .pure, "use : T, T -> _\nuse");
        defer gpa.free(source);
        try expectAccepted(source);
    }
}

test "every kind of syntax rejects an effectful method in a pure function" {
    const gpa = testing.allocator;
    for (syntaxes) |syntax| {
        for ([_]Method{ .effectful, .effectful_unannotated }) |method| {
            const source = try sourceOf(gpa, syntax, method, "use : T, T -> _\nuse");
            defer gpa.free(source);
            try expectRejected(source);
        }
    }
}

test "every kind of syntax rejects an effectful method in an effectful function" {
    const gpa = testing.allocator;
    for (syntaxes) |syntax| {
        const source = try sourceOf(gpa, syntax, .effectful, "use! : T, T => _\nuse!");
        defer gpa.free(source);
        try expectRejected(source);
    }
}

test "an explicit call accepts an effectful method that syntax would call" {
    try expectAccepted(
        \\effect! : U64 => U64
        \\effect! = |n| n
        \\
        \\T := { n : U64 }.{
        \\    plus : T, T => T
        \\    plus = |a, _| {
        \\        _ = effect!(1)
        \\        a
        \\    }
        \\    is_eq : T, T => Bool
        \\    is_eq = |a, b| effect!(a.n) == effect!(b.n)
        \\    negate : T => T
        \\    negate = |a| T.{ n: effect!(a.n) }
        \\    from_numeral : Numeral => Try(T, [InvalidNumeral(Str)])
        \\    from_numeral = |_| Ok(T.{ n: effect!(1) })
        \\    iter : T => Iter(U64)
        \\    iter = |a| [effect!(a.n)].iter()
        \\}
        \\
        \\use! : T, T, Numeral => U64
        \\use! = |a, b, digits| {
        \\    var $sum = 0
        \\    for item in a.plus(b).negate().iter() {
        \\        $sum = $sum + item
        \\    }
        \\    converted = T.from_numeral(digits)
        \\    if a.is_eq(b) and converted.is_ok() $sum else 0
        \\}
    );
}

test "an explicit call of an effectful method stays an effect of the function around it" {
    var env = try TestEnv.init("Test",
        \\effect! : U64 => U64
        \\effect! = |n| n
        \\
        \\T := { n : U64 }.{
        \\    plus! : T, T => T
        \\    plus! = |a, b| T.{ n: effect!(a.n + b.n) }
        \\}
        \\
        \\use : T, T -> T
        \\use = |a, b| a.plus!(b)
    );
    defer env.deinit();
    try env.assertOneTypeError("Effectful Function Annotated As Pure");
}

const effectful_plus =
    \\effect! : U64 => U64
    \\effect! = |n| n
    \\
    \\T := { n : U64 }.{
    \\    plus : T, T => T
    \\    plus = |a, b| T.{ n: effect!(a.n + b.n) }
    \\}
    \\
    \\
;

test "a generic function's operator rejects an effectful method where the function is used" {
    try expectRejected(effectful_plus ++
        \\twice = |a| a + a
        \\
        \\use! = |a| twice(T.{ n: a })
    );
}

test "an expect's operator rejects an effectful method" {
    try expectRejected(effectful_plus ++
        \\expect {
        \\    sum = T.{ n: 1 } + T.{ n: 2 }
        \\    sum.n == 3
        \\}
    );
}

test "a where clause's effectful method cannot be called by an operator" {
    try expectRejected(
        \\same! : a, a => Bool where [a.is_eq : a, a => Bool]
        \\same! = |x, y| x == y
    );
}

test "a where clause's effectful method is reported at an operator in a function the annotated one calls" {
    try expectRejected(
        \\twice = |x| x + x
        \\
        \\add! : a => a where [a.plus : a, a => a]
        \\add! = |x| twice(x)
    );
}

test "a where clause's effectful method can be called explicitly" {
    try expectAccepted(
        \\same! : a, a => Bool where [a.is_eq : a, a => Bool]
        \\same! = |x, y| x.is_eq(y)
    );
}

test "an operator and an explicit call of one method on one type variable need a pure method" {
    var env = try TestEnv.init("Test",
        \\both = |x, y| x == y and x.is_eq(y)
    );
    defer env.deinit();
    try env.assertNoErrors();
    try env.assertDefType("both", "a, a -> Bool where [a.is_eq : a, a -> Bool]");
}

test "an effectful method that uses its own operator rejects the operator" {
    try expectRejected(
        \\effect! : U64 => U64
        \\effect! = |n| n
        \\
        \\T := { n : U64 }.{
        \\    plus = |a, b| if a.n == 0 T.{ n: effect!(b.n) } else T.{ n: 0 } + b
        \\}
        \\
        \\use! : T, T => T
        \\use! = |a, b| a.plus(b)
    );
}

test "an operator leaves no effect dependency on the function around it" {
    var env = try TestEnv.init("Test",
        \\twice = |a| a + a
    );
    defer env.deinit();
    try env.assertNoErrors();
    const def_idx = env.module_env.store.sliceDefs(env.module_env.all_defs)[0];
    const func = env.module_env.types.resolveVar(@import("can").ModuleEnv.varFrom(def_idx)).desc.content.unwrapFunc() orelse return error.TestUnexpectedResult;
    try testing.expectEqual(@as(usize, 0), func.effect_deps.len());
}

test "an operator on an imported type rejects its effectful method" {
    var other = try TestEnv.init("Money", "Money := { n : U64 }.{\n" ++
        \\    plus : Money, Money => Money
        \\    plus = |a, _| a
        \\}
    );
    defer other.deinit();
    var env = try TestEnv.initWithImport("Test",
        \\import Money
        \\
        \\add! : Money, Money => Money
        \\add! = |a, b| a + b
    , "Money", &other);
    defer env.deinit();
    try testing.expectEqual(Outcome{ .rejections = 1 }, try outcomeOf(&env));
}

/// A method that a compiler-derived encoder or parser calls.
const CodecMethod = struct {
    /// The method's declaration, with `{arrow}` at the arrow under test and
    /// `{effect}` where its body can perform an effect.
    format: []const u8,
    /// A type declared beside the format.
    types: []const u8 = "",
    /// A pure function that builds and runs the derived codec.
    use: []const u8,
};

const pure_encode_record =
    \\    rename_field : Format, Str -> Str
    \\    rename_field = |_, name| name
    \\    encode_record : U64, U64, (U64, (U64, Str, (U64 -> Try(U64, [])) -> Try(U64, [])) -> Try(U64, [])) -> Try(U64, [])
    \\    encode_record = |state, _, write_fields| write_fields(state, |field_state, _, write_value| write_value(field_state))
    \\
;

const codec_methods = [_]CodecMethod{
    .{
        .format =
        \\    encode_str : Str, U64 {arrow} Try(U64, [])
        \\    encode_str = |_, state| {
        \\        {effect}
        \\        Ok(state)
        \\    }
        \\
        ,
        .use =
        \\use : Str, U64 -> Try(U64, [])
        \\use = |value, state| (Str.encoder_for(Format.Default))(value, state)
        ,
    },
    // A record's fields and its own method.
    .{
        .format = pure_encode_record ++
            \\    encode_str : Str, U64 {arrow} Try(U64, [])
            \\    encode_str = |_, state| {
            \\        {effect}
            \\        Ok(state)
            \\    }
            \\
        ,
        .types =
        \\Value := { name : Str }.{
        \\    encoder_for : _
        \\}
        ,
        .use =
        \\use : Value, U64 -> Try(U64, [])
        \\use = |value, state| (Value.encoder_for(Format.Default))(value, state)
        ,
    },
    .{
        .format =
        \\    rename_field : Format, Str -> Str
        \\    rename_field = |_, name| name
        \\    encode_record : U64, U64, (U64, (U64, Str, (U64 -> Try(U64, [])) -> Try(U64, [])) -> Try(U64, [])) {arrow} Try(U64, [])
        \\    encode_record = |state, _, _| {
        \\        {effect}
        \\        Ok(state)
        \\    }
        \\    encode_str : Str, U64 -> Try(U64, [])
        \\    encode_str = |_, state| Ok(state)
        \\
        ,
        .types =
        \\Value := { name : Str }.{
        \\    encoder_for : _
        \\}
        ,
        .use =
        \\use : Value, U64 -> Try(U64, [])
        \\use = |value, state| (Value.encoder_for(Format.Default))(value, state)
        ,
    },
    // A part of the value with an encoder of its own.
    .{
        .format = pure_encode_record,
        .types =
        \\Inner := { n : U64 }.{
        \\    encoder_for : Format -> (Inner, U64 {arrow} Try(U64, []))
        \\    encoder_for = |_| |_, state| {
        \\        {effect}
        \\        Ok(state)
        \\    }
        \\}
        \\
        \\Value := { inner : Inner }.{
        \\    encoder_for : _
        \\}
        ,
        .use =
        \\use : Value, U64 -> Try(U64, [])
        \\use = |value, state| (Value.encoder_for(Format.Default))(value, state)
        ,
    },
    .{
        .format =
        \\    parse_str : Format, U64 {arrow} Try({ value : Str, rest : U64 }, [Bad])
        \\    parse_str = |_, state| {
        \\        {effect}
        \\        Ok({ value: "", rest: state })
        \\    }
        \\
        ,
        .use =
        \\use : U64 -> Try({ value : Str, rest : U64 }, [Bad])
        \\use = |state| (Str.parser_for(Format.Default))(state)
        ,
    },
};

fn codecSource(gpa: std.mem.Allocator, codec: CodecMethod, effectful: bool) std.mem.Allocator.Error![]u8 {
    const template = try std.mem.concat(gpa, u8, &.{
        "effect! : U64 => U64\neffect! = |n| n\n\nFormat := [Default].{\n",
        codec.format,
        "}\n\n",
        codec.types,
        "\n\n",
        codec.use,
        "\n",
    });
    defer gpa.free(template);
    const with_arrow = try std.mem.replaceOwned(u8, gpa, template, "{arrow}", if (effectful) "=>" else "->");
    defer gpa.free(with_arrow);
    return std.mem.replaceOwned(u8, gpa, with_arrow, "{effect}", if (effectful) "_ = effect!(1)" else "_ = 1.U64");
}

test "a derived encoder or parser accepts pure methods" {
    const gpa = testing.allocator;
    for (codec_methods) |codec| {
        const source = try codecSource(gpa, codec, false);
        defer gpa.free(source);
        try expectAccepted(source);
    }
}

test "a derived encoder or parser rejects an effectful method" {
    const gpa = testing.allocator;
    for (codec_methods) |codec| {
        const source = try codecSource(gpa, codec, true);
        defer gpa.free(source);
        try expectRejected(source);
    }
}
