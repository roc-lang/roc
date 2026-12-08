//! Runtime host-effects tests over the fixed production `host_abi` contract.

const eval = @import("eval");
const TestCase = @import("host_effects_runner.zig").TestCase;
const Termination = eval.RuntimeHostEnv.Termination;

fn dbg(bytes: []const u8) TestCase.ExpectedEvent {
    return .{ .dbg = bytes };
}

fn dbgContains(bytes: []const u8) TestCase.ExpectedEvent {
    return .{ .dbg_contains = bytes };
}

fn dbgAny() TestCase.ExpectedEvent {
    return .{ .dbg_any = {} };
}

fn expectFailed(bytes: []const u8) TestCase.ExpectedEvent {
    return .{ .expect_failed = bytes };
}

fn crashed(bytes: []const u8) TestCase.ExpectedEvent {
    return .{ .crashed = bytes };
}

fn exprTest(
    name: []const u8,
    source: []const u8,
    expected_events: []const TestCase.ExpectedEvent,
    expected_termination: Termination,
) TestCase {
    return .{
        .name = name,
        .source = source,
        .expected_events = expected_events,
        .expected_termination = expected_termination,
    };
}

fn exprTestWithLiveAllocations(
    name: []const u8,
    source: []const u8,
    expected_events: []const TestCase.ExpectedEvent,
    expected_termination: Termination,
    expected_live_allocations: u32,
) TestCase {
    return .{
        .name = name,
        .source = source,
        .expected_events = expected_events,
        .expected_termination = expected_termination,
        .expected_live_allocations = expected_live_allocations,
    };
}

fn moduleTestWithLiveAllocations(
    name: []const u8,
    source: []const u8,
    expected_events: []const TestCase.ExpectedEvent,
    expected_termination: Termination,
    expected_live_allocations: u32,
) TestCase {
    return .{
        .name = name,
        .source = source,
        .source_kind = .module,
        .expected_events = expected_events,
        .expected_termination = expected_termination,
        .expected_live_allocations = expected_live_allocations,
    };
}

/// Public value `tests`.
pub const tests = [_]TestCase{
    // https://github.com/roc-lang/roc/issues/13101
    moduleTestWithLiveAllocations(
        "issue 13101: a dispatched method returns a custom stream with replaced state",
        \\Counter := {}.{
        \\    restart : Counter, Stream(U8) -> Stream(U8)
        \\    restart = |_c, source| Stream.custom(source, (0.U64).range_len_if_known(0, 1, Inclusive), |s| step!(s))
        \\}
        \\
        \\step! : Stream(U8) => Try((U8, Stream(U8)), [NoMore])
        \\step! = |s|
        \\    match s.next!() {
        \\        One({ item, rest: _ }) => Ok((item, Stream.from_iter([].iter())))
        \\        _ => Err(NoMore)
        \\    }
        \\
        \\main : () => {}
        \\main = || {
        \\    n = Counter.{}.restart(Stream.from_iter([1].iter())).collect!().len()
        \\    dbg n
        \\    {}
        \\}
    ,
        &.{dbg("1")},
        .returned,
        0,
    ),
    moduleTestWithLiveAllocations(
        "issue 13101: a closed method consumes a private stream and returns a fixed scalar",
        \\Counter := {}.{
        \\    count! : Counter, Stream(U8) => U64
        \\    count! = |_c, source| source.collect!().len()
        \\}
        \\
        \\main : () => {}
        \\main = || {
        \\    dbg Counter.{}.count!(Stream.from_iter([1, 2, 3].iter()))
        \\    {}
        \\}
    ,
        &.{dbg("3")},
        .returned,
        0,
    ),
    moduleTestWithLiveAllocations(
        "issue 13101: a closed method preserves a stream nested inside a record",
        \\Counter := {}.{
        \\    pass : Counter, { source : Stream(U8) } -> { source : Stream(U8) }
        \\    pass = |_c, wrapped| wrapped
        \\}
        \\
        \\main : () => {}
        \\main = || {
        \\    wrapped = Counter.{}.pass({ source: Stream.from_iter([1, 2].iter()) })
        \\    dbg wrapped.source.collect!().len()
        \\    {}
        \\}
    ,
        &.{dbg("2")},
        .returned,
        0,
    ),
    moduleTestWithLiveAllocations(
        "issue 12887: shared boxed streams step and release their captured state",
        \\main : () => {}
        \\main = || {
        \\    text = Str.concat("abcdefghijklmnopqrstuvwxyz", "0123456789")
        \\    original = Box.box(Stream.from_iter(text.iter_utf8()))
        \\    nested = Box.box(original)
        \\    repacked = Box.box(Box.unbox(original))
        \\    first = Stream.collect!(Box.unbox(repacked))
        \\    second = Stream.collect!(Box.unbox(Box.unbox(nested)))
        \\    expect first == second
        \\    expect first.len() == 36
        \\    {}
        \\}
    ,
        &.{},
        .returned,
        0,
    ),
    exprTestWithLiveAllocations(
        "rc balance: Set storage mutations and early fold release shared heap items",
        \\{
        \\    words = Set.from_list(["a long string stored in the shared original set", "another long string stored in the shared original set"])
        \\    reserved = words.reserve(100)
        \\    cleared = reserved.clear()
        \\    rebuilt = reserved.remove("a long string stored in the shared original set").release_excess_capacity()
        \\    joined = words.join_map(|word| Set.single([word]))
        \\    first = words.fold_until("", |_, word| Break(word))
        \\    expect first == "a long string stored in the shared original set"
        \\    expect words.len() == 2
        \\    expect rebuilt.len() == 1
        \\    expect cleared.is_empty()
        \\    expect joined.len() == 2
        \\    {}
        \\}
    ,
        &.{},
        .returned,
        0,
    ),
    // Ported from origin/main:src/eval/test/interpreter_style_test.zig
    exprTest(
        "host effects: crash statement triggers crash callback",
        \\{
        \\    crash "boom"
        \\    0
        \\}
    ,
        &.{crashed("boom")},
        .crashed,
    ),
    exprTest(
        "issue 9856: crash accepts multiline strings",
        \\{
        \\    crash
        \\        \\This does not
        \\        \\work.
        \\}
    ,
        &.{crashed("This does not\nwork.")},
        .crashed,
    ),
    exprTest(
        "issue 9856: crash evaluates string interpolation",
        \\{
        \\    n : I64
        \\    n = 42
        \\    crash "runtime-built crash message long enough for heap storage: ${n.to_str()}"
        \\}
    ,
        &.{crashed("runtime-built crash message long enough for heap storage: 42")},
        .crashed,
    ),
    exprTest(
        "host effects: crash at end of block in if branch does not fire on untaken path",
        \\{
        \\    f : Dec -> Dec
        \\    f = |x| {
        \\        if x == 0 {
        \\            crash "division by zero"
        \\        }
        \\        42 / x
        \\    }
        \\    f(2)
        \\}
    ,
        &.{},
        .returned,
    ),
    exprTest(
        "host effects: expect expression succeeds",
        \\{
        \\    expect 1 == 1
        \\    {}
        \\}
    ,
        &.{},
        .returned,
    ),
    exprTest(
        "host effects: expect expression failure reports and continues",
        \\{
        \\    expect 1 == 0
        \\    {}
        \\}
    ,
        &.{expectFailed("expect failed")},
        .returned,
    ),
    exprTest(
        "host effects: dbg statement in block",
        \\{
        \\    x = 42.I64
        \\    dbg x
        \\    x + 1.I64
        \\}
    ,
        &.{dbg("42")},
        .returned,
    ),
    exprTest(
        "host effects: dbg statement with string",
        \\{
        \\    msg = "hello"
        \\    dbg msg
        \\    msg
        \\}
    ,
        &.{dbg("\"hello\"")},
        .returned,
    ),
    exprTest(
        "host effects: dbg integer literal",
        \\{
        \\    dbg 42.I64
        \\    123.I64
        \\}
    ,
        &.{dbg("42")},
        .returned,
    ),
    exprTest(
        "host effects: dbg negative integer",
        \\{
        \\    x : I64
        \\    x = -99
        \\    dbg x
        \\    x
        \\}
    ,
        &.{dbg("-99")},
        .returned,
    ),
    exprTest(
        "host effects: dbg float value",
        \\{
        \\    x : F64
        \\    x = 3.14
        \\    dbg x
        \\    x
        \\}
    ,
        &.{dbg("3.14")},
        .returned,
    ),
    exprTest(
        "host effects: dbg boolean True",
        \\{
        \\    dbg True
        \\    False
        \\}
    ,
        &.{dbg("True")},
        .returned,
    ),
    exprTest(
        "host effects: dbg boolean False",
        \\{
        \\    dbg False
        \\    True
        \\}
    ,
        &.{dbg("False")},
        .returned,
    ),
    exprTest(
        "host effects: dbg empty string",
        \\{
        \\    dbg ""
        \\    "done"
        \\}
    ,
        &.{dbg("\"\"")},
        .returned,
    ),
    exprTest(
        "host effects: dbg list of integers",
        \\{
        \\    xs = [1.I64, 2.I64, 3.I64]
        \\    dbg xs
        \\    xs
        \\}
    ,
        &.{dbg("[1, 2, 3]")},
        .returned,
    ),
    exprTest(
        "host effects: dbg tuple",
        \\{
        \\    t = (1.I64, "two", 3.I64)
        \\    dbg t
        \\    t
        \\}
    ,
        &.{dbg("(1, \"two\", 3)")},
        .returned,
    ),
    exprTest(
        "host effects: dbg record",
        \\{
        \\    r = { name: "Alice", age: 30.I64 }
        \\    dbg r
        \\    r
        \\}
    ,
        &.{dbg("{ age: 30, name: \"Alice\" }")},
        .returned,
    ),
    exprTest(
        "host effects: dbg empty record",
        \\{
        \\    r = {}
        \\    dbg r
        \\    r
        \\}
    ,
        &.{dbg("{}")},
        .returned,
    ),
    exprTest(
        "host effects: dbg tag without payload",
        \\{
        \\    x : [A, B, C]
        \\    x = B
        \\    dbg x
        \\    x
        \\}
    ,
        &.{dbg("B")},
        .returned,
    ),
    exprTest(
        "host effects: dbg tag with payload",
        \\{
        \\    x = Ok(42.I64)
        \\    dbg x
        \\    match x { Ok(n) => n, Err(_) => 0.I64 }
        \\}
    ,
        &.{dbg("Ok(42)")},
        .returned,
    ),
    exprTest(
        "host effects: dbg function value",
        \\{
        \\    f : I64 -> I64
        \\    f = |x| x + 1.I64
        \\    dbg f
        \\    f(5.I64)
        \\}
    ,
        &.{dbg("<function>")},
        .returned,
    ),
    exprTest(
        "host effects: dbg expression form returns unit",
        \\{
        \\    x = 42.I64
        \\    dbg x
        \\    x + 1.I64
        \\}
    ,
        &.{dbg("42")},
        .returned,
    ),
    exprTest(
        "host effects: multiple dbg calls in sequence",
        \\{
        \\    x = 1.I64
        \\    y = 2.I64
        \\    z = 3.I64
        \\    dbg x
        \\    dbg y
        \\    dbg z
        \\    x + y + z
        \\}
    ,
        &.{ dbg("1"), dbg("2"), dbg("3") },
        .returned,
    ),
    exprTest(
        "host effects: nested dbg calls",
        \\{
        \\    dbg(dbg(dbg(5)))
        \\}
    ,
        &.{ dbg("5.0"), dbg("{}"), dbg("{}") },
        .returned,
    ),
    exprTest(
        "host effects: dbg in if branch",
        \\{
        \\    x = 10
        \\    if x > 5 {
        \\        dbg "greater"
        \\        True
        \\    } else {
        \\        dbg "less or equal"
        \\        False
        \\    }
        \\}
    ,
        &.{dbg("\"greater\"")},
        .returned,
    ),
    exprTest(
        "host effects: dbg in match branch",
        \\{
        \\    x = 5
        \\    match x {
        \\        0 => {
        \\            dbg "zero"
        \\        }
        \\        _ => {
        \\            dbg "other"
        \\        }
        \\    }
        \\}
    ,
        &.{dbg("\"other\"")},
        .returned,
    ),
    exprTest(
        "host effects: dbg in for loop",
        \\{
        \\    items : List(I64)
        \\    items = [1, 2, 3]
        \\    for item in items {
        \\        dbg item
        \\    }
        \\    items
        \\}
    ,
        &.{ dbg("1"), dbg("2"), dbg("3") },
        .returned,
    ),
    exprTest(
        "host effects: dbg as final expression returns unit",
        \\{
        \\    dbg 42
        \\}
    ,
        &.{dbg("42.0")},
        .returned,
    ),
    exprTest(
        "host effects: dbg with arithmetic expression",
        \\{
        \\    dbg(2 + 3 * 4)
        \\}
    ,
        &.{dbg("14.0")},
        .returned,
    ),
    exprTest(
        "host effects: dbg inside function body",
        \\{
        \\    double : I64 -> I64
        \\    double = |x| {
        \\        dbg x
        \\        x * 2.I64
        \\    }
        \\    double(21.I64)
        \\}
    ,
        &.{dbg("21")},
        .returned,
    ),
    exprTest(
        "host effects: dbg function called multiple times",
        \\{
        \\    f : I64 -> I64
        \\    f = |x| {
        \\        dbg x
        \\        x
        \\    }
        \\    f(1.I64) + f(2.I64) + f(3.I64)
        \\}
    ,
        &.{ dbg("1"), dbg("2"), dbg("3") },
        .returned,
    ),
    exprTest(
        "host effects: dbg string with special chars",
        \\{
        \\    dbg "hello\nworld"
        \\    "done"
        \\}
    ,
        &.{dbg(
            "\"hello\nworld\"",
        )},
        .returned,
    ),
    exprTest(
        "host effects: dbg large integer",
        \\{
        \\    x : I64
        \\    x = 9223372036854775807
        \\    dbg x
        \\    x
        \\}
    ,
        &.{dbg("9223372036854775807")},
        .returned,
    ),
    exprTest(
        "host effects: dbg variable after mutation in binding",
        \\{
        \\    x = 10.I64
        \\    dbg x
        \\    y = x + 5.I64
        \\    dbg y
        \\    y
        \\}
    ,
        &.{ dbg("10"), dbg("15") },
        .returned,
    ),
    exprTest(
        "host effects: dbg list of strings",
        \\{
        \\    xs = ["a", "b", "c"]
        \\    dbg xs
        \\    xs
        \\}
    ,
        &.{dbg("[\"a\", \"b\", \"c\"]")},
        .returned,
    ),
    exprTest(
        "host effects: issue 8729 tuple pattern var reassignment in while loop",
        \\{
        \\    get_pair : I64 -> (Str, I64)
        \\    get_pair = |n| ("word", n + 1.I64)
        \\    var $index = 0.I64
        \\    while $index < 3.I64 {
        \\        (word, $index) = get_pair($index)
        \\        dbg word
        \\    }
        \\    $index
        \\}
    ,
        &.{ dbg("\"word\""), dbg("\"word\""), dbg("\"word\"") },
        .returned,
    ),

    // Additional fixed-ABI host-effects coverage.
    exprTest(
        "host effects: distinct dbg sites with identical bytes preserve order",
        \\{
        \\    dbg "same"
        \\    if True {
        \\        dbg "same"
        \\    }
        \\    {}
        \\}
    ,
        &.{ dbg("\"same\""), dbg("\"same\"") },
        .returned,
    ),
    exprTest(
        "host effects: dbg before crash is preserved in order",
        \\{
        \\    dbg "before"
        \\    crash "boom"
        \\    0
        \\}
    ,
        &.{ dbg("\"before\""), crashed("boom") },
        .crashed,
    ),
    exprTest(
        "host effects: expect failure does not halt execution",
        \\{
        \\    expect 1 == 0
        \\    dbg "after"
        \\    {}
        \\}
    ,
        &.{ expectFailed("expect failed"), dbg("\"after\"") },
        .returned,
    ),
    exprTest(
        "host effects: mixed dbg and expect ordering",
        \\{
        \\    dbg "before"
        \\    expect 1 == 0
        \\    dbg "after"
        \\    {}
        \\}
    ,
        &.{ dbg("\"before\""), expectFailed("expect failed"), dbg("\"after\"") },
        .returned,
    ),
    exprTest(
        "host effects: repeated host effects from recursion",
        \\{
        \\    loop : I64 -> I64
        \\    loop = |n| {
        \\        if n == 0.I64 {
        \\            0.I64
        \\        } else {
        \\            dbg "tick"
        \\            loop(n - 1.I64)
        \\        }
        \\    }
        \\    loop(3.I64)
        \\}
    ,
        &.{ dbg("\"tick\""), dbg("\"tick\""), dbg("\"tick\"") },
        .returned,
    ),
    // Legacy interpreter_style_test names preserved.
    exprTest(
        "interpreter: crash statement triggers crash error and message",
        \\{
        \\    crash "boom"
        \\    0
        \\}
    ,
        &.{crashed("boom")},
        .crashed,
    ),
    exprTest(
        "interpreter: crash at end of block in if branch",
        \\{
        \\    f : Dec -> Dec
        \\    f = |x| {
        \\        if x == 0 {
        \\            crash "division by zero"
        \\        }
        \\        42 / x
        \\    }
        \\    f(2)
        \\}
    ,
        &.{},
        .returned,
    ),
    exprTest(
        "interpreter: expect expression succeeds",
        \\{
        \\    expect 1 == 1
        \\    {}
        \\}
    ,
        &.{},
        .returned,
    ),
    exprTest(
        "interpreter: expect expression failure crashes with message",
        \\{
        \\    expect 1 == 0
        \\    {}
        \\}
    ,
        &.{expectFailed("expect failed")},
        .returned,
    ),
    exprTest(
        "interpreter: dbg statement in block",
        \\{
        \\    x = 42.I64
        \\    dbg x
        \\    x + 1.I64
        \\}
    ,
        &.{dbg("42")},
        .returned,
    ),
    exprTest(
        "interpreter: dbg statement with string",
        \\{
        \\    msg = "hello"
        \\    dbg msg
        \\    msg
        \\}
    ,
        &.{dbg("\"hello\"")},
        .returned,
    ),
    exprTest(
        "debug List.len expression",
        \\{
        \\    dbg List.len([1.I64, 2.I64, 3.I64])
        \\    {}
        \\}
    ,
        &.{dbg("3")},
        .returned,
    ),
    exprTest(
        "dbg: integer literal",
        \\{
        \\    dbg 42.I64
        \\    123.I64
        \\}
    ,
        &.{dbg("42")},
        .returned,
    ),
    exprTest(
        "dbg: negative integer",
        \\{
        \\    x : I64
        \\    x = -99
        \\    dbg x
        \\    x
        \\}
    ,
        &.{dbg("-99")},
        .returned,
    ),
    exprTest(
        "dbg: float value",
        \\{
        \\    x : F64
        \\    x = 3.14
        \\    dbg x
        \\    x
        \\}
    ,
        &.{dbgContains("3.14")},
        .returned,
    ),
    exprTest(
        "dbg: boolean True",
        \\{
        \\    dbg True
        \\    False
        \\}
    ,
        &.{dbg("True")},
        .returned,
    ),
    exprTest(
        "dbg: boolean False",
        \\{
        \\    dbg False
        \\    True
        \\}
    ,
        &.{dbg("False")},
        .returned,
    ),
    exprTest(
        "dbg: empty string",
        \\{
        \\    dbg ""
        \\    "done"
        \\}
    ,
        &.{dbg("\"\"")},
        .returned,
    ),
    exprTest(
        "dbg: list of integers",
        \\{
        \\    xs = [1.I64, 2.I64, 3.I64]
        \\    dbg xs
        \\    xs
        \\}
    ,
        &.{dbg("[1, 2, 3]")},
        .returned,
    ),
    exprTest(
        "dbg: list of strings",
        \\{
        \\    xs = ["a", "b", "c"]
        \\    dbg xs
        \\    xs
        \\}
    ,
        &.{dbg("[\"a\", \"b\", \"c\"]")},
        .returned,
    ),
    exprTest(
        "dbg: tuple",
        \\{
        \\    t = (1.I64, "two", 3.I64)
        \\    dbg t
        \\    t
        \\}
    ,
        &.{dbg("(1, \"two\", 3)")},
        .returned,
    ),
    exprTest(
        "dbg: record",
        \\{
        \\    r = { name: "Alice", age: 30.I64 }
        \\    dbg r
        \\    r
        \\}
    ,
        &.{dbg("{ age: 30, name: \"Alice\" }")},
        .returned,
    ),
    exprTest(
        "dbg: empty record",
        \\{
        \\    r = {}
        \\    dbg r
        \\    r
        \\}
    ,
        &.{dbg("{}")},
        .returned,
    ),
    exprTest(
        "dbg: tag without payload",
        \\{
        \\    x : [A, B, C]
        \\    x = B
        \\    dbg x
        \\    x
        \\}
    ,
        &.{dbg("B")},
        .returned,
    ),
    exprTest(
        "dbg: tag with payload",
        \\{
        \\    x = Ok(42.I64)
        \\    dbg x
        \\    match x { Ok(n) => n, Err(_) => 0.I64 }
        \\}
    ,
        &.{dbg("Ok(42)")},
        .returned,
    ),
    exprTest(
        "dbg: function prints as unsupported or function marker",
        \\{
        \\    f : I64 -> I64
        \\    f = |x| x + 1.I64
        \\    dbg f
        \\    f(5.I64)
        \\}
    ,
        &.{dbgAny()},
        .returned,
    ),
    exprTest(
        "dbg: expression form returns unit",
        \\{
        \\    x = 42.I64
        \\    dbg x
        \\    x + 1.I64
        \\}
    ,
        &.{dbg("42")},
        .returned,
    ),
    exprTest(
        "dbg: multiple dbg calls in sequence",
        \\{
        \\    x = 1.I64
        \\    y = 2.I64
        \\    z = 3.I64
        \\    dbg x
        \\    dbg y
        \\    dbg z
        \\    x + y + z
        \\}
    ,
        &.{ dbg("1"), dbg("2"), dbg("3") },
        .returned,
    ),
    exprTest(
        "dbg: nested dbg calls",
        \\{
        \\    dbg(dbg(dbg(5)))
        \\}
    ,
        &.{ dbg("5.0"), dbg("{}"), dbg("{}") },
        .returned,
    ),
    exprTest(
        "dbg: in if-then-else branch",
        \\{
        \\    x = 10
        \\    if x > 5 {
        \\        dbg "greater"
        \\        True
        \\    } else {
        \\        dbg "less or equal"
        \\        False
        \\    }
        \\}
    ,
        &.{dbg("\"greater\"")},
        .returned,
    ),
    exprTest(
        "dbg: in match pattern",
        \\{
        \\    x = 5
        \\    match x {
        \\        0 => {
        \\            dbg "zero"
        \\        }
        \\        _ => {
        \\            dbg "other"
        \\        }
        \\    }
        \\}
    ,
        &.{dbg("\"other\"")},
        .returned,
    ),
    exprTest(
        "dbg: in for loop",
        \\{
        \\    items : List(I64)
        \\    items = [1, 2, 3]
        \\    for item in items {
        \\        dbg item
        \\    }
        \\    items
        \\}
    ,
        &.{ dbg("1"), dbg("2"), dbg("3") },
        .returned,
    ),
    exprTest(
        "dbg: as final expression returns unit",
        \\{
        \\    dbg 42
        \\}
    ,
        &.{dbg("42.0")},
        .returned,
    ),
    exprTest(
        "dbg: with arithmetic expression",
        \\{
        \\    dbg(2 + 3 * 4)
        \\}
    ,
        &.{dbg("14.0")},
        .returned,
    ),
    exprTest(
        "dbg: inside function body",
        \\{
        \\    double : I64 -> I64
        \\    double = |x| {
        \\        dbg x
        \\        x * 2.I64
        \\    }
        \\    double(21.I64)
        \\}
    ,
        &.{dbg("21")},
        .returned,
    ),
    exprTest(
        "dbg: function called multiple times",
        \\{
        \\    f : I64 -> I64
        \\    f = |x| {
        \\        dbg x
        \\        x
        \\    }
        \\    f(1.I64) + f(2.I64) + f(3.I64)
        \\}
    ,
        &.{ dbg("1"), dbg("2"), dbg("3") },
        .returned,
    ),
    exprTest(
        "dbg: with string containing special chars",
        \\{
        \\    dbg "hello\nworld"
        \\    "done"
        \\}
    ,
        &.{dbgContains("hello\nworld")},
        .returned,
    ),
    exprTest(
        "dbg: large integer",
        \\{
        \\    x : I64
        \\    x = 9223372036854775807
        \\    dbg x
        \\    x
        \\}
    ,
        &.{dbg("9223372036854775807")},
        .returned,
    ),
    exprTest(
        "dbg: variable after mutation in binding",
        \\{
        \\    x = 10.I64
        \\    dbg x
        \\    y = x + 5.I64
        \\    dbg y
        \\    y
        \\}
    ,
        &.{ dbg("10"), dbg("15") },
        .returned,
    ),
    exprTestWithLiveAllocations(
        "rc balance: nested list of heap strings is fully released",
        \\{
        \\    nested = [
        \\        [
        \\            "alpha string definitely long enough to allocate outside small-string storage",
        \\            "beta string definitely long enough to allocate outside small-string storage",
        \\        ],
        \\        [],
        \\        [
        \\            "gamma string definitely long enough to allocate outside small-string storage",
        \\        ],
        \\    ]
        \\    expect List.len(nested) == 3
        \\    {}
        \\}
    ,
        &.{},
        .returned,
        0,
    ),
    exprTestWithLiveAllocations(
        "rc balance: aliased list inside record is released once per live reference",
        \\{
        \\    items = [
        \\        "shared first string definitely long enough to allocate outside small-string storage",
        \\        "shared second string definitely long enough to allocate outside small-string storage",
        \\    ]
        \\    record = { left: items, right: items }
        \\    expect List.len(record.left) == 2
        \\    expect List.len(record.right) == 2
        \\    {}
        \\}
    ,
        &.{},
        .returned,
        0,
    ),
    exprTestWithLiveAllocations(
        "rc balance: List.set releases the displaced refcounted element",
        \\{
        \\    entries = [{ words: [1.U64, 2.U64, 3.U64] }]
        \\    updated = List.set(entries, 0, { words: [] }) ?? []
        \\    expect List.len(updated) == 1
        \\    {}
        \\}
    ,
        &.{},
        .returned,
        0,
    ),
    exprTestWithLiveAllocations(
        "rc balance: Dict update and escaped refcounted field are fully released",
        \\{
        \\    step = |model| {
        \\        key = "hello"
        \\        (entries, used_words) = match model.entries.get(key) {
        \\            Ok(entry) => {
        \\                refreshed = { ..entry, generation: model.generation }
        \\                (model.entries.insert(key, refreshed), refreshed.words)
        \\            }
        \\            Err(_) => {
        \\                entry = { words: [1.U64, 2.U64, 3.U64], generation: model.generation }
        \\                (model.entries.insert(key, entry), entry.words)
        \\            }
        \\        }
        \\        { entries, generation: model.generation + 1, used_words }
        \\    }
        \\    initial = { entries: Dict.empty(), generation: 0.U64, used_words: [] }
        \\    first = step(initial)
        \\    second = step(first)
        \\    expect List.len(second.used_words) == 3
        \\    {}
        \\}
    ,
        &.{},
        .returned,
        0,
    ),
    exprTestWithLiveAllocations(
        "rc balance: boxed list of heap strings is released after unbox",
        \\{
        \\    boxed = Box.box([
        \\        "boxed first string definitely long enough to allocate outside small-string storage",
        \\        "boxed second string definitely long enough to allocate outside small-string storage",
        \\    ])
        \\    items = Box.unbox(boxed)
        \\    expect List.len(items) == 2
        \\    {}
        \\}
    ,
        &.{},
        .returned,
        0,
    ),
    exprTestWithLiveAllocations(
        "rc balance: closure capture containing heap data is released",
        \\{
        \\    prefix = "captured prefix string definitely long enough to allocate outside small-string storage"
        \\    suffix = " captured suffix string definitely long enough to allocate outside small-string storage"
        \\    f = |tail| Str.concat(Str.concat(prefix, suffix), tail)
        \\    expect f("!") == "captured prefix string definitely long enough to allocate outside small-string storage captured suffix string definitely long enough to allocate outside small-string storage!"
        \\    {}
        \\}
    ,
        &.{},
        .returned,
        0,
    ),
    exprTestWithLiveAllocations(
        "rc balance: boxed callable capture containing nested heap data is released",
        \\{
        \\    record = {
        \\        label: "boxed callable captured label definitely long enough to allocate outside small-string storage",
        \\        items: [
        \\            "boxed callable first item definitely long enough to allocate outside small-string storage",
        \\            "boxed callable second item definitely long enough to allocate outside small-string storage",
        \\        ],
        \\    }
        \\    boxed : Box((I64 -> I64))
        \\    boxed = Box.box(|x| x + List.len(record.items).to_i64_wrap())
        \\    f = Box.unbox(boxed)
        \\    expect f(40) == 42
        \\    {}
        \\}
    ,
        &.{},
        .returned,
        0,
    ),
    exprTestWithLiveAllocations(
        "rc balance: boxed callable capture containing another boxed callable is released",
        \\{
        \\    inner = Box.box(|x| x + 1)
        \\    outer = Box.box(|x| {
        \\        f = Box.unbox(inner)
        \\
        \\        f(x) + 1
        \\    })
        \\    f = Box.unbox(outer)
        \\    expect f(40) == 42
        \\    {}
        \\}
    ,
        &.{},
        .returned,
        0,
    ),
    // Repro for https://github.com/roc-lang/roc/issues/9953:
    // successful Json.parse should release a runtime-allocated input string.
    exprTestWithLiveAllocations(
        "rc balance: Json.parse releases runtime string input after success",
        \\{
        \\    json = Str.concat("{ \"name\": \"", "a value long enough to force a heap allocation for the whole json string\" }")
        \\    result : Try({ name : Str }, _)
        \\    result = Json.parse(json)
        \\    n = match result {
        \\        Ok(rec) => Str.count_utf8_bytes(rec.name)
        \\        Err(_) => 0
        \\    }
        \\    expect n > 0
        \\    {}
        \\}
    ,
        &.{},
        .returned,
        0,
    ),
    moduleTestWithLiveAllocations(
        "rc balance: recursive tag union with boxed children is fully released",
        \\Tree := [Leaf(Str), Node(Box(Tree), Box(Tree))]
        \\
        \\count : Tree -> I64
        \\count = |tree| match tree {
        \\    Leaf(_) => 1
        \\    Node(left, right) => count(Box.unbox(left)) + count(Box.unbox(right))
        \\}
        \\
        \\main = || {
        \\    tree = Node(
        \\        Box.box(Leaf("left recursive string definitely long enough to allocate outside small-string storage")),
        \\        Box.box(Node(
        \\            Box.box(Leaf("middle recursive string definitely long enough to allocate outside small-string storage")),
        \\            Box.box(Leaf("right recursive string definitely long enough to allocate outside small-string storage")),
        \\        )),
        \\    )
        \\    expect count(tree) == 3
        \\    {}
        \\}
    ,
        &.{},
        .returned,
        0,
    ),
    moduleTestWithLiveAllocations(
        "Stream.custom: construction is lazy and runs no advance",
        \\counter! : U64 => Try((U64, U64), [NoMore])
        \\counter! = |n| {
        \\    dbg n
        \\    Ok((n, n + 1))
        \\}
        \\
        \\main : () => {}
        \\main = || {
        \\    _stream = Stream.custom(0, Err(Unknown), counter!)
        \\    dbg "built"
        \\    {}
        \\}
    ,
        &.{dbg("\"built\"")},
        .returned,
        0,
    ),
    moduleTestWithLiveAllocations(
        "Stream.custom: each pull advances exactly once from the updated state",
        \\counter! : U64 => Try((U64, U64), [NoMore])
        \\counter! = |n| {
        \\    dbg n
        \\    Ok((n * 10, n + 1))
        \\}
        \\
        \\main : () => {}
        \\main = || {
        \\    stream = Stream.custom(1, Err(Unknown), counter!)
        \\    first = match Stream.next!(stream) {
        \\        One({ item, rest }) => {
        \\            dbg "pulled"
        \\            match Stream.next!(rest) {
        \\                One(second) => [item, second.item]
        \\                _ => []
        \\            }
        \\        }
        \\        _ => []
        \\    }
        \\    expect first == [10, 20]
        \\    {}
        \\}
    ,
        &.{ dbg("1"), dbg("\"pulled\""), dbg("2") },
        .returned,
        0,
    ),
    moduleTestWithLiveAllocations(
        "Stream.custom: empty source terminates after one advance",
        \\none! : U64 => Try((U64, U64), [NoMore])
        \\none! = |n| {
        \\    dbg n
        \\    Err(NoMore)
        \\}
        \\
        \\main : () => {}
        \\main = || {
        \\    items = Stream.collect!(Stream.custom(7, Err(Unknown), none!))
        \\    expect items == []
        \\    {}
        \\}
    ,
        &.{dbg("7")},
        .returned,
        0,
    ),
    moduleTestWithLiveAllocations(
        "Stream.custom: finite source with known length collects every item then terminates",
        \\up_to_three! : U64 => Try((U64, U64), [NoMore])
        \\up_to_three! = |n| {
        \\    dbg n
        \\    if n < 3 { Ok((n, n + 1)) } else { Err(NoMore) }
        \\}
        \\
        \\main : () => {}
        \\main = || {
        \\    stream = Stream.custom(0, Ok(3), up_to_three!)
        \\    expect Stream.len_if_known(stream) == Ok(3)
        \\    items = Stream.collect!(stream)
        \\    expect items == [0, 1, 2]
        \\    {}
        \\}
    ,
        &.{ dbg("0"), dbg("1"), dbg("2"), dbg("3") },
        .returned,
        0,
    ),
    moduleTestWithLiveAllocations(
        "Stream.custom: an undercounted Ok hint degrades to Err(Unknown) and still collects every item",
        \\count! : U64 => Try((U64, U64), [NoMore])
        \\count! = |n| if n < 4 { Ok((n, n + 1)) } else { Err(NoMore) }
        \\
        \\main : () => {}
        \\main = || {
        \\    stream = Stream.custom(0, Ok(1), count!)
        \\    match Stream.next!(stream) {
        \\        One({ rest, .. }) => {
        \\            expect Stream.len_if_known(rest) == Ok(0)
        \\            match Stream.next!(rest) {
        \\                One({ rest: after, .. }) => {
        \\                    expect Stream.len_if_known(after) == Err(Unknown)
        \\                }
        \\                _ => {
        \\                    crash "expected a second item"
        \\                }
        \\            }
        \\        }
        \\        _ => {
        \\            crash "expected an item"
        \\        }
        \\    }
        \\    actual0 = Stream.collect!(Stream.custom(0, Ok(0), count!))
        \\    expect actual0 == [0, 1, 2, 3]
        \\    actual1 = Stream.collect!(Stream.custom(0, Ok(2), count!))
        \\    expect actual1 == [0, 1, 2, 3]
        \\    {}
        \\}
    ,
        &.{},
        .returned,
        0,
    ),
    moduleTestWithLiveAllocations(
        "for!: pulls each stream item exactly once, interleaved with the loop body",
        \\up_to_three! : U64 => Try((U64, U64), [NoMore])
        \\up_to_three! = |n| {
        \\    dbg n
        \\    if n < 3 { Ok((n * 10, n + 1)) } else { Err(NoMore) }
        \\}
        \\
        \\main : () => {}
        \\main = || {
        \\    var $sum = 0
        \\    for! item in Stream.custom(0, Err(Unknown), up_to_three!) {
        \\        dbg "body"
        \\        $sum = $sum + item
        \\    }
        \\    expect $sum == 30
        \\    {}
        \\}
    ,
        &.{ dbg("0"), dbg("\"body\""), dbg("1"), dbg("\"body\""), dbg("2"), dbg("\"body\""), dbg("3") },
        .returned,
        0,
    ),
    moduleTestWithLiveAllocations(
        "for!: consumes an Iter through Iter.stream",
        \\main : () => {}
        \\main = || {
        \\    var $total = 0.U64
        \\    for! n in [1.U64, 2, 3].iter() {
        \\        $total = $total + n
        \\    }
        \\    expect $total == 6
        \\    var $stream_total = 0.U64
        \\    for! n in [1.U64, 2, 3].iter().stream() {
        \\        $stream_total = $stream_total + n
        \\    }
        \\    expect $stream_total == 6
        \\    {}
        \\}
    ,
        &.{},
        .returned,
        0,
    ),
    moduleTestWithLiveAllocations(
        "for!: break stops pulling from the stream",
        \\counter! : U64 => Try((U64, U64), [NoMore])
        \\counter! = |n| {
        \\    dbg n
        \\    Ok((n, n + 1))
        \\}
        \\
        \\main : () => {}
        \\main = || {
        \\    var $last = 0
        \\    for! n in Stream.custom(0, Err(Unknown), counter!) {
        \\        $last = n
        \\        if n == 2 {
        \\            break
        \\        }
        \\    }
        \\    expect $last == 2
        \\    {}
        \\}
    ,
        &.{ dbg("0"), dbg("1"), dbg("2") },
        .returned,
        0,
    ),
    moduleTestWithLiveAllocations(
        "for!: return exits the enclosing function from inside the loop",
        \\counter! : U64 => Try((U64, U64), [NoMore])
        \\counter! = |n| {
        \\    dbg n
        \\    Ok((n, n + 1))
        \\}
        \\
        \\first_above! : U64 => U64
        \\first_above! = |limit| {
        \\    for! n in Stream.custom(0, Err(Unknown), counter!) {
        \\        if n > limit {
        \\            return n
        \\        }
        \\    }
        \\    0
        \\}
        \\
        \\main : () => {}
        \\main = || {
        \\    actual2 = first_above!(1)
        \\    expect actual2 == 2
        \\    {}
        \\}
    ,
        &.{ dbg("0"), dbg("1"), dbg("2") },
        .returned,
        0,
    ),
    moduleTestWithLiveAllocations(
        "for!: expression form drives the stream",
        \\print_all! : Stream(Str) => {}
        \\print_all! = |stream| for! word in stream { dbg word }
        \\
        \\main : () => {}
        \\main = || {
        \\    print_all!(["a", "b"].iter().stream())
        \\}
    ,
        &.{ dbg("\"a\""), dbg("\"b\"") },
        .returned,
        0,
    ),
    // repro for https://github.com/roc-lang/roc/issues/12026
    moduleTestWithLiveAllocations(
        "Stream: next! on a stream captured by a returned closure",
        \\make : U64 -> ({} => U64)
        \\make = |value| {
        \\    stream = [value].iter().stream()
        \\    |{}| match stream.next!() {
        \\        One({ item, .. }) => item
        \\        _ => 0
        \\    }
        \\}
        \\
        \\main : () => {}
        \\main = || {
        \\    f! = make(42)
        \\    actual = f!({})
        \\    expect actual == 42
        \\    {}
        \\}
    ,
        &.{},
        .returned,
        0,
    ),
    moduleTestWithLiveAllocations(
        "Stream: next! on returned, captured custom, and local streams",
        \\first! : Stream(U64) => U64
        \\first! = |stream| match stream.next!() {
        \\    One({ item, .. }) => item
        \\    _ => 0
        \\}
        \\
        \\make_stream : U64 -> Stream(U64)
        \\make_stream = |value| [value].iter().stream()
        \\
        \\make_custom : U64 -> ({} => U64)
        \\make_custom = |value| {
        \\    stream = Stream.custom(value, Err(Unknown), |s| if s > 50 { Err(NoMore) } else { Ok((s, s + 100)) })
        \\    |{}| first!(stream)
        \\}
        \\
        \\main : () => {}
        \\main = || {
        \\    returned = first!(make_stream(1))
        \\    expect returned == 1
        \\    custom! = make_custom(2)
        \\    captured = custom!({})
        \\    expect captured == 2
        \\    local = [3.U64].iter().stream()
        \\    direct = match local.next!() {
        \\        One({ item, .. }) => item
        \\        _ => 0
        \\    }
        \\    expect direct == 3
        \\    {}
        \\}
    ,
        &.{},
        .returned,
        0,
    ),
    moduleTestWithLiveAllocations(
        "Stream: keep_if, drop_if, with_index, take_first, and drop_first",
        \\main : () => {}
        \\main = || {
        \\    nums = [1.U64, 2, 3, 4, 5, 6].iter().stream()
        \\    actual3 = nums.keep_if(|n| n % 2 == 0).collect!()
        \\    expect actual3 == [2, 4, 6]
        \\    actual4 = nums.drop_if(|n| n % 2 == 0).collect!()
        \\    expect actual4 == [1, 3, 5]
        \\    actual5 = nums.keep_if(|n| n > 4).with_index().collect!()
        \\    expect actual5 == [(0, 5), (1, 6)]
        \\    actual6 = nums.take_first(2).collect!()
        \\    expect actual6 == [1, 2]
        \\    actual7 = nums.take_first(10).collect!()
        \\    expect actual7 == [1, 2, 3, 4, 5, 6]
        \\    actual8 = nums.drop_first(4).collect!()
        \\    expect actual8 == [5, 6]
        \\    actual9 = nums.drop_first(10).collect!()
        \\    expect actual9 == []
        \\    expect nums.take_first(3).len_if_known() == Ok(3)
        \\    expect nums.drop_first(4).len_if_known() == Ok(2)
        \\    {}
        \\}
    ,
        &.{},
        .returned,
        0,
    ),
    moduleTestWithLiveAllocations(
        "Stream: take_first stops pulling the source after n items",
        \\counter! : U64 => Try((U64, U64), [NoMore])
        \\counter! = |n| {
        \\    dbg n
        \\    Ok((n, n + 1))
        \\}
        \\
        \\main : () => {}
        \\main = || {
        \\    actual10 = Stream.custom(0, Err(Unknown), counter!).take_first(2).collect!()
        \\    expect actual10 == [0, 1]
        \\    {}
        \\}
    ,
        &.{ dbg("0"), dbg("1") },
        .returned,
        0,
    ),
    moduleTestWithLiveAllocations(
        "Stream: fold! and for_each! drive the stream in order",
        \\main : () => {}
        \\main = || {
        \\    words = ["a", "b", "c"].iter().stream()
        \\    actual11 = words.fold!("", |acc, word| Str.concat(acc, word))
        \\    expect actual11 == "abc"
        \\    words.for_each!(|word| {
        \\        dbg word
        \\        {}
        \\    })
        \\}
    ,
        &.{ dbg("\"a\""), dbg("\"b\""), dbg("\"c\"") },
        .returned,
        0,
    ),
    moduleTestWithLiveAllocations(
        "Stream: effectful keep_if predicates run once per pulled item",
        \\keep! : U64 => Bool
        \\keep! = |n| {
        \\    dbg n
        \\    n != 2
        \\}
        \\
        \\main : () => {}
        \\main = || {
        \\    actual12 = [1.U64, 2, 3].iter().stream().keep_if(keep!).collect!()
        \\    expect actual12 == [1, 3]
        \\    {}
        \\}
    ,
        &.{ dbg("1"), dbg("2"), dbg("3") },
        .returned,
        0,
    ),
    moduleTestWithLiveAllocations(
        "Stream.custom: len_if_known counts down per pull and Err(Unknown) stays Err(Unknown)",
        \\count! : U64 => Try((U64, U64), [NoMore])
        \\count! = |n| if n < 3 { Ok((n, n + 1)) } else { Err(NoMore) }
        \\
        \\main : () => {}
        \\main = || {
        \\    known = Stream.custom(0, Ok(3), count!)
        \\    match Stream.next!(known) {
        \\        One({ rest, .. }) => {
        \\            expect Stream.len_if_known(rest) == Ok(2)
        \\        }
        \\        _ => {
        \\            crash "expected an item"
        \\        }
        \\    }
        \\    unknown = Stream.custom(0, Err(Unknown), count!)
        \\    match Stream.next!(unknown) {
        \\        One({ rest, .. }) => {
        \\            expect Stream.len_if_known(rest) == Err(Unknown)
        \\        }
        \\        _ => {
        \\            crash "expected an item"
        \\        }
        \\    }
        \\    {}
        \\}
    ,
        &.{},
        .returned,
        0,
    ),
    moduleTestWithLiveAllocations(
        "Stream.custom: map composes lazily in per-element pull order",
        \\up_to_two! : U64 => Try((U64, U64), [NoMore])
        \\up_to_two! = |n| {
        \\    dbg n
        \\    if n < 2 { Ok((n, n + 1)) } else { Err(NoMore) }
        \\}
        \\
        \\main : () => {}
        \\main = || {
        \\    mapped = Stream.custom(0, Err(Unknown), up_to_two!).map(|x| {
        \\        dbg x * 10
        \\        x * 10
        \\    })
        \\    dbg "mapped"
        \\    items = Stream.collect!(mapped)
        \\    expect items == [0, 10]
        \\    {}
        \\}
    ,
        &.{ dbg("\"mapped\""), dbg("0"), dbg("0"), dbg("1"), dbg("10"), dbg("2") },
        .returned,
        0,
    ),
    moduleTestWithLiveAllocations(
        "Stream.custom: early termination of an infinite source stops advancing and releases state",
        \\forever! : Str => Try((Str, Str), [NoMore])
        \\forever! = |s| {
        \\    dbg Str.count_utf8_bytes(s)
        \\    Ok((s, Str.concat(s, "!")))
        \\}
        \\
        \\main : () => {}
        \\main = || {
        \\    stream = Stream.custom("a heap string definitely long enough to allocate outside small-string storage", Err(Unknown), forever!)
        \\    match Stream.next!(stream) {
        \\        One({ rest, .. }) => {
        \\            match Stream.next!(rest) {
        \\                One(_) => {}
        \\                _ => {
        \\                    crash "expected a second item"
        \\                }
        \\            }
        \\        }
        \\        _ => {
        \\            crash "expected an item"
        \\        }
        \\    }
        \\    {}
        \\}
    ,
        &.{ dbg("77"), dbg("78") },
        .returned,
        0,
    ),
    moduleTestWithLiveAllocations(
        "Stream.custom: error item with terminal state drops the resource",
        \\Source : [Open(Str), Finished]
        \\
        \\read! : Source => Try((Try(U64, [ReadErr(Str)]), Source), [NoMore])
        \\read! = |source| match source {
        \\    Open(handle) => {
        \\        dbg "read"
        \\        Ok((Err(ReadErr(handle)), Finished))
        \\    }
        \\    Finished => Err(NoMore)
        \\}
        \\
        \\main : () => {}
        \\main = || {
        \\    items = Stream.collect!(Stream.custom(Open("a heap handle definitely long enough to allocate outside small-string storage"), Err(Unknown), read!))
        \\    expect List.len(items) == 1
        \\    {}
        \\}
    ,
        &.{dbg("\"read\"")},
        .returned,
        0,
    ),
    moduleTestWithLiveAllocations(
        "list fusion: for_each!, map_try!, and keep_if_try! preserve exact effect order",
        \\main : () => {}
        \\main = || {
        \\    var $xs = [1.U64, 2, 3, 4]
        \\    List.for_each!(List.map(List.keep_if($xs, |x| x % 2 == 1), |x| U64.times_wrap(x, 10)), |v| {
        \\        dbg v
        \\        {}
        \\    })
        \\    List.for_each!(List.join_map([1.U64, 2], |x| [x, U64.plus_wrap(x, 100)]), |v| {
        \\        dbg v
        \\        {}
        \\    })
        \\    mt_res = List.map_try!(List.keep_if($xs, |x| x >= 2), |x| {
        \\        dbg x
        \\        if x == 3 { Err(HitThree) } else { Ok(U64.times_wrap(x, 2)) }
        \\    })
        \\    expect mt_res == Err(HitThree)
        \\    kit_res = List.keep_if_try!(List.map($xs, |x| U64.plus_wrap(x, 10)), |x| {
        \\        dbg x
        \\        if x == 12 { Err(HitTwelve) } else { Ok(x > 10) }
        \\    })
        \\    expect kit_res == Err(HitTwelve)
        \\    kit_ok = List.keep_if_try!(List.keep_if($xs, |x| x <= 3), |x| {
        \\        dbg x
        \\        Ok(x != 2)
        \\    })
        \\    expect kit_ok == Ok([1, 3])
        \\    {}
        \\}
    ,
        &.{
            dbg("10"),
            dbg("30"),
            dbg("1"),
            dbg("101"),
            dbg("2"),
            dbg("102"),
            dbg("2"),
            dbg("3"),
            dbg("11"),
            dbg("12"),
            dbg("1"),
            dbg("2"),
            dbg("3"),
        },
        .returned,
        0,
    ),
    .{
        .name = "list fusion: trapping producer before for_each! runs zero consumer effects",
        .source =
        \\main : () => {}
        \\main = || {
        \\    var $a = 1.I64
        \\    xs = [$a, 2]
        \\    mapped = List.map(xs, |x| if x == 2 { crash "prod_before_fx" } else { x })
        \\    List.for_each!(mapped, |v| {
        \\        dbg v
        \\        {}
        \\    })
        \\}
        ,
        .source_kind = .module,
        .expected_events = &.{crashed("prod_before_fx")},
        .expected_termination = .crashed,
    },
    moduleTestWithLiveAllocations(
        "list fusion: map_try! early Err with heap Str elements and Err payload leaks nothing",
        \\main : () => {}
        \\main = || {
        \\    var $xs = [1.U64, 2, 3]
        \\    res = List.map_try!(List.keep_if($xs, |x| x >= 1), |x| {
        \\        dbg x
        \\        if x == 3 {
        \\            Err(Msg("a heap error message definitely long enough for heap allocation"))
        \\        } else {
        \\            Ok("a heap element string definitely long enough for heap allocation ${x.to_str()}")
        \\        }
        \\    })
        \\    expect res == Err(Msg("a heap error message definitely long enough for heap allocation"))
        \\    {}
        \\}
    ,
        &.{ dbg("1"), dbg("2"), dbg("3") },
        .returned,
        0,
    ),
};
