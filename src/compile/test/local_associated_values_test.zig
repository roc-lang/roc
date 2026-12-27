//! Values and methods in the associated block of a type declared in a function
//! body, read by direct name or through a type alias, before or after their own
//! statement. Both specialization strategies must agree on every result.
const std = @import("std");
const base = @import("base");
const harness = @import("lower_to_lir_harness.zig");

test "local associated values: a generic function's closures capture a value read through an alias" {
    try harness.expectAppSucceedsUnderEveryStrategy(
        \\make = |m| {
        \\    Counter := [Counter(U64)].{
        \\        start = [m, m]
        \\    }
        \\    Alias : Counter
        \\    |x| |y| Str.inspect((x, y, Alias.start))
        \\}
        \\
        \\both = (make("a string too long to be stored inline")(1.U8)(2.U8), make(7.U8)(1.U8)(2.U8))
        \\
        \\main! = |_args| if both == ("(1, 2, [\"a string too long to be stored inline\", \"a string too long to be stored inline\"])", "(1, 2, [7, 7])") { Ok({}) } else { Err(Exit(1)) }
    );
}

test "local associated values: an alias of an alias names the same captured value" {
    try harness.expectAppSucceedsUnderEveryStrategy(
        \\offset = |m| {
        \\    Counter := [Counter(U64)].{
        \\        start = m + 1
        \\    }
        \\    First : Counter
        \\    Second : First
        \\    add = |x| Second.start + x
        \\    add(m)
        \\}
        \\
        \\main! = |_args| if offset(2.U64) == 5 { Ok({}) } else { Err(Exit(1)) }
    );
}

test "local associated values: a chain of values each reads the next one" {
    try harness.expectAppSucceedsUnderEveryStrategy(
        \\offset = |m| {
        \\    C := [C(U64)].{
        \\        a = C.b * 2
        \\        b = C.c + 1
        \\        c = m
        \\    }
        \\    (C.a, C.b, C.c)
        \\}
        \\
        \\main! = |_args| if offset(7.U64) == (16, 8, 7) { Ok({}) } else { Err(Exit(1)) }
    );
}

test "local associated values: a value reads a later one through an alias" {
    try harness.expectAppSucceedsUnderEveryStrategy(
        \\offset = |m| {
        \\    Counter := [Counter(U64)].{
        \\        Self : Counter
        \\        double = Self.start * 2
        \\        start = m + 1
        \\    }
        \\    Counter.double
        \\}
        \\
        \\main! = |_args| if offset(7.U64) == 16 { Ok({}) } else { Err(Exit(1)) }
    );
}

test "local associated values: a chain of later methods stays polymorphic" {
    try harness.expectAppSucceedsUnderEveryStrategy(
        \\offset = |m| {
        \\    C := [C(U64)].{
        \\        a = |x| (C.b(x), C.b("s"))
        \\        b = |x| (C.c(x), C.c("t"))
        \\        c = |x| [x]
        \\    }
        \\    Str.inspect(C.a(m))
        \\}
        \\
        \\main! = |_args| if offset(7.U64) == "(([7], [\"t\"]), ([\"s\"], [\"t\"]))" { Ok({}) } else { Err(Exit(1)) }
    );
}

test "local associated values: a later method read through an alias stays polymorphic" {
    try harness.expectAppSucceedsUnderEveryStrategy(
        \\offset = |m| {
        \\    Counter(a) := [Counter(a)].{
        \\        Self(b) : Counter(b)
        \\        go = |n| (Self.show(n), Self.show("x"))
        \\        show = |n| "<${Str.inspect(n)}>"
        \\    }
        \\    Counter.go(m)
        \\}
        \\
        \\main! = |_args| if offset(7.U8) == ("<7>", "<\"x\">") { Ok({}) } else { Err(Exit(1)) }
    );
}

test "local associated values: to_inspect calls a later method through an alias" {
    try harness.expectAppSucceedsUnderEveryStrategy(
        \\offset = |m| {
        \\    Counter(a) := [Counter(a)].{
        \\        Self(b) : Counter(b)
        \\        to_inspect = |c| match c { Counter(n) => Self.show(n) }
        \\        show = |n| "<${Str.inspect(n)}>"
        \\    }
        \\    Str.inspect(Counter.Counter(m))
        \\}
        \\
        \\main! = |_args| if offset(7.U8) == "<7>" { Ok({}) } else { Err(Exit(1)) }
    );
}

test "local associated values: mutually recursive methods call each other through an alias" {
    try harness.expectAppSucceedsUnderEveryStrategy(
        \\offset = |m| {
        \\    C := [C(U64)].{
        \\        Self : C
        \\        even = |n| if n == 0 { Bool.True } else { Self.odd(n - 1) }
        \\        odd = |n| if n == 0 { Bool.False } else { Self.even(n - 1) }
        \\    }
        \\    (C.even(m), C.odd(m))
        \\}
        \\
        \\main! = |_args| if offset(7.U64) == (Bool.False, Bool.True) { Ok({}) } else { Err(Exit(1)) }
    );
}

test "local associated values: an expect reads a later value" {
    try harness.expectAppSucceedsUnderEveryStrategy(
        \\offset = |m| {
        \\    Counter := [Counter(U64)].{
        \\        expect Counter.start == m
        \\        start = m
        \\    }
        \\    Counter.start
        \\}
        \\
        \\main! = |_args| if offset(7.U64) == 7 { Ok({}) } else { Err(Exit(1)) }
    );
}

test "local associated values: a value's own function may not refer to that value" {
    const programs = [_]struct { title: []const u8, body: []const u8 }{
        // By its own name.
        .{ .title = "Recursive Value", .body =
        \\main! = |args| {
        \\    m = args.len()
        \\    Counter := [Counter(U64)].{
        \\        a = { f: |n| if n == 0 { m } else { (Counter.a.f)(n - 1) } }
        \\    }
        \\    if (Counter.a.f)(3.U64) == m { Ok({}) } else { Err(Exit(1)) }
        \\}
        },
        // Through an alias.
        .{ .title = "Recursive Value", .body =
        \\main! = |args| {
        \\    m = args.len()
        \\    Counter := [Counter(U64)].{
        \\        Self : Counter
        \\        a = { f: |n| if n == 0 { m } else { (Self.a.f)(n - 1) } }
        \\    }
        \\    if (Counter.a.f)(3.U64) == m { Ok({}) } else { Err(Exit(1)) }
        \\}
        },
        // A function that a call makes.
        .{ .title = "Invalid Recursion", .body =
        \\same = |f| f
        \\main! = |args| {
        \\    m = args.len()
        \\    Counter := [Counter(U64)].{
        \\        Self : Counter
        \\        a = same(|n| if n == 0 { m } else { Self.a(n - 1) })
        \\    }
        \\    if Counter.a(3.U64) == m { Ok({}) } else { Err(Exit(1)) }
        \\}
        },
    };
    for (programs) |program| {
        for (std.enums.values(base.SpecializationStrategy)) |strategy| {
            try harness.expectLowersToLirWithOptions(program.body, .{
                .allow_user_errors = true,
                .expected_report_title = program.title,
                .specialization_strategy = strategy,
            });
        }
    }
}

test "local associated values: a type's values and a nested type's values read each other" {
    try harness.expectAppSucceedsUnderEveryStrategy(
        \\offset = |m| {
        \\    C := [C(U64)].{
        \\        w = C.D.x + C.z
        \\        D := [D(U64)].{
        \\            x = C.y + 1
        \\            v = C.w
        \\        }
        \\        y = C.z * 2
        \\        z = m
        \\    }
        \\    (C.w, C.D.v)
        \\}
        \\
        \\main! = |_args| if offset(7.U64) == (22, 22) { Ok({}) } else { Err(Exit(1)) }
    );
}

test "local associated values: a method calls a sibling bound to another method" {
    try harness.expectAppSucceedsUnderEveryStrategy(
        \\offset = |m| {
        \\    outer : U64 -> U64
        \\    outer = |n| n + 10
        \\    named = outer
        \\    C := [C(U64)].{
        \\        double : U64 -> U64
        \\        double = |n| n * 2
        \\        same : U64 -> U64
        \\        same = C.double
        \\        add_ten : U64 -> U64
        \\        add_ten = named
        \\        both : U64 -> U64
        \\        both = |n| C.same(n) + C.add_ten(n)
        \\    }
        \\    C.both(m)
        \\}
        \\
        \\main! = |_args| if offset(7.U64) == 31 { Ok({}) } else { Err(Exit(1)) }
    );
}

test "local associated values: a method is recursive through a sibling bound to it" {
    try harness.expectAppSucceedsUnderEveryStrategy(
        \\offset = |m| {
        \\    C := [C(U64)].{
        \\        f : U64 -> U64
        \\        f = |n| if n == 0 { 9 } else { C.g(n - 1) }
        \\        g : U64 -> U64
        \\        g = C.f
        \\    }
        \\    C.g(m)
        \\}
        \\
        \\main! = |_args| if offset(7.U64) == 9 { Ok({}) } else { Err(Exit(1)) }
    );
}

test "local associated values: an unannotated method is recursive through a sibling bound to it" {
    try harness.expectAppSucceedsUnderEveryStrategy(
        \\offset = |m| {
        \\    C := [C(U64)].{
        \\        f = |n| if n == 0 { 9 } else { C.g(n - 1) }
        \\        g = C.f
        \\    }
        \\    C.g(m)
        \\}
        \\
        \\main! = |_args| if offset(7.U64) == 9 { Ok({}) } else { Err(Exit(1)) }
    );
}

test "local associated values: a recursive method calls a sibling name in a stored function" {
    try harness.expectAppSucceedsUnderEveryStrategy(
        \\make = |s| {
        \\    T := [T].{
        \\        wrap = |v| [v]
        \\        name : Str -> List(Str)
        \\        name = T.wrap
        \\        again = |v| if v == "" { T.name(v) } else { T.again("") }
        \\    }
        \\    { f: |v| (v, T.again("b"), s) }
        \\}
        \\
        \\held = make("s")
        \\
        \\main! = |_args| if (held.f)(1.U8) == (1, [""], "s") and (make("t").f)("u") == ("u", [""], "t") { Ok({}) } else { Err(Exit(1)) }
    );
}

test "local associated values: a constant holds a function that calls a recursive method" {
    try harness.expectAppSucceedsUnderEveryStrategy(
        \\held = {
        \\    T := [T].{
        \\        same = |v| v
        \\        name = T.same
        \\        again : Str -> Str
        \\        again = |v| if v == "" { T.name(v) } else { T.again("") }
        \\    }
        \\    |{}| T.again("b")
        \\}
        \\
        \\main! = |_args| if held({}) == "" { Ok({}) } else { Err(Exit(1)) }
    );
}

test "local associated values: a method calls a local function through its name" {
    try harness.expectAppSucceedsUnderEveryStrategy(
        \\make = |s| {
        \\    wrap = |v| [v]
        \\    name = wrap
        \\    T := [T].{
        \\        again = |v| if v == "" { name(v) } else { T.again("") }
        \\    }
        \\    pair = |v| (v, T.again("b"))
        \\    { pair, s }
        \\}
        \\
        \\held = make("s")
        \\
        \\main! = |_args| if (held.pair)("x") == ("x", [""]) and held.s == "s" { Ok({}) } else { Err(Exit(1)) }
    );
}

test "local associated values: a method calls siblings that name top-level functions" {
    try harness.expectAppSucceedsUnderEveryStrategy(
        \\add_one : U64 -> U64
        \\add_one = |n| n + 1
        \\
        \\describe : a -> Str where [a.is_eq : a, a -> Bool]
        \\describe = |v| if v == v { Str.inspect(v) } else { "no" }
        \\
        \\run = |x| {
        \\    T := { n : U64 }.{
        \\        next = add_one
        \\        again = T.next
        \\        size = List.len
        \\        show = describe
        \\        all = |t| (T.next(t.n), T.again(1), T.size(["a", "b"]), T.show("s"), T.show(t.n))
        \\    }
        \\    T.{ n: x }.all()
        \\}
        \\
        \\main! = |_args| if run(4.U64) == (5, 2, 2, "\"s\"", "4") { Ok({}) } else { Err(Exit(1)) }
    );
}

test "local associated values: a method calls local names for functions of other modules" {
    try harness.expectAppSucceedsUnderEveryStrategy(
        \\Top := [].{
        \\    same = |v| v
        \\    size = 5.U64
        \\}
        \\
        \\run = |x| {
        \\    trim = Str.trim
        \\    T := { s : Str }.{
        \\        same = Top.same
        \\        size = Top.size
        \\        trimmed = trim
        \\        all = |t| (T.same(t.s), T.same(1.U8), T.trimmed(" b "), T.size)
        \\    }
        \\    T.{ s: x }.all()
        \\}
        \\
        \\main! = |_args| if run("a") == ("a", 1, "b", 5) { Ok({}) } else { Err(Exit(1)) }
    );
}

test "local associated values: a value dispatches to methods declared after it" {
    try harness.expectAppSucceedsUnderEveryStrategy(
        \\run = |x| {
        \\    T := { n : U64 }.{
        \\        two = T.one.next()
        \\        same = T.one == T.two
        \\        one = T.{ n: x }
        \\        next = |t| T.{ n: t.n + 1 }
        \\        is_eq = |a, b| a.n % 3 == b.n % 3
        \\        wraps = T.one == T.{ n: x + 3 }
        \\    }
        \\    (T.two.n, T.same, T.wraps)
        \\}
        \\
        \\main! = |_args| if run(4.U64) == (5, False, True) { Ok({}) } else { Err(Exit(1)) }
    );
}

test "local associated values: a rejected method and a value declared between methods still lower" {
    for (std.enums.values(base.SpecializationStrategy)) |strategy| {
        try harness.expectLowersToLirWithOptions(
            \\run = |x| {
            \\    T := { n : U64 }.{
            \\        make = |n| T.{ n: n }
            \\        zero = T.make(T.start)
            \\        start = x
            \\        is_eq = |a, b| T.key(a) == T.key(b)
            \\        key = |t| t.n % T.modulus
            \\        modulus = 10
            \\    }
            \\    f = |y| (T.zero == T.make(x + 10), y)
            \\    (f("a"), f(1.U8))
            \\}
            \\
            \\main! = |_args| if run(4.U64) == ((True, "a"), (True, 1)) { Ok({}) } else { Err(Exit(1)) }
        , .{ .allow_user_errors = true, .specialization_strategy = strategy });
    }
}

test "local associated values: an imported function returns a value whose method uses a local name for a function" {
    try harness.expectAppWithModulesSucceedsUnderEveryStrategy(
        \\held = Lib.wrapped(3.U64)
        \\
        \\equal : a, a -> Bool where [a.is_eq : a, a -> Bool]
        \\equal = |a, b| a == b
        \\
        \\main! = |_args| {
        \\    (p, q) = Lib.wrapped(4.U64)
        \\    if (equal(p, p), equal(p, q), equal([p, q], [p, q]), equal(held.0, held.1)) == (True, False, True, False) { Ok({}) } else { Err(Exit(1)) }
        \\}
    , &.{.{ .name = "Lib", .source =
        \\Lib := [].{
        \\    wrapped = |x| {
        \\        wrap = |v| [v]
        \\        name = wrap
        \\        T := [T(U64)].{
        \\            is_eq = |a, b| T.key(a) == T.key(b)
        \\            key = |t| match t { T(n) => (wrap(n), name("s"), T.size(["q"])) }
        \\            size = List.len
        \\        }
        \\        (T.T(x), T.T(x + 1))
        \\    }
        \\}
    }});
}

test "local associated values: an imported generic function's method calls itself by name" {
    try harness.expectAppWithModulesSucceedsUnderEveryStrategy(
        \\main! = |_args| if (Lib.poly("a"), Lib.poly(2.U8)) == (3, 3) { Ok({}) } else { Err(Exit(1)) }
    , &.{.{ .name = "Lib", .source =
        \\Lib := [].{
        \\    poly : a -> U64
        \\    poly = |x| {
        \\        T := [T(a)].{
        \\            step : T, U64 -> U64
        \\            step = |t, n| if n == 0 { 0 } else { T.step(t, n - 1) + 1 }
        \\        }
        \\        T.step(T.T(x), 3)
        \\    }
        \\}
    }});
}

test "local associated values: an imported generic function's methods dispatch to each other" {
    try harness.expectAppWithModulesSucceedsUnderEveryStrategy(
        \\main! = |_args| if (Lib.poly("a"), Lib.poly(2.U8)) == (3, 3) { Ok({}) } else { Err(Exit(1)) }
    , &.{.{ .name = "Lib", .source =
        \\Lib := [].{
        \\    poly : a -> U64 where [a.is_eq : a, a -> Bool]
        \\    poly = |x| {
        \\        T := [T(a)].{
        \\            step : T, U64 -> U64
        \\            step = |t, n| if n == 0 { 0 } else { t.next(n) }
        \\            next = |t, n| T.step(t, n - 1) + 1
        \\        }
        \\        t = T.T(x)
        \\        if t.step(0) == 0 { t.step(3) } else { 9 }
        \\    }
        \\}
    }});
}

test "local associated values: a method dispatches to an annotated method declared after it" {
    try harness.expectAppSucceedsUnderEveryStrategy(
        \\poly : a -> (U64, Str)
        \\poly = |x| {
        \\    T := [T(a)].{
        \\        step : T, U64 -> (U64, Str)
        \\        step = |t, n| (t.next(n), t.next("s"))
        \\        next : T, b -> b
        \\        next = |_, n| n
        \\    }
        \\    T.step(T.T(x), 3)
        \\}
        \\
        \\main! = |_args| if (poly("a"), poly(2.U8)) == ((3, "s"), (3, "s")) { Ok({}) } else { Err(Exit(1)) }
    );
}

test "local associated values: methods of a generic function's type call each other in a cycle" {
    try harness.expectAppSucceedsUnderEveryStrategy(
        \\poly : a -> U64
        \\poly = |x| {
        \\    T := [T(a)].{
        \\        step : T, U64 -> U64
        \\        step = |t, n| if n == 0 { 0 } else { T.next(t, n) }
        \\        next = |t, n| T.step(t, n - 1) + 1
        \\    }
        \\    t = T.T(x)
        \\    t.step(3)
        \\}
        \\
        \\main! = |_args| if (poly("a"), poly(2.U8)) == (3, 3) { Ok({}) } else { Err(Exit(1)) }
    );
}

test "local associated values: annotated methods in a cycle use each other at several types" {
    try harness.expectAppSucceedsUnderEveryStrategy(
        \\poly : a -> List(Str)
        \\poly = |x| {
        \\    T := [T(a)].{
        \\        first : T, U64, b, (b -> Str) -> List(Str)
        \\        first = |t, n, v, show| if n == 0 { [show(v)] } else { List.concat(T.second(t, n - 1, 1.U8, |b| Str.inspect(b)), T.second(t, n - 1, v, show)) }
        \\        second : T, U64, c, (c -> Str) -> List(Str)
        \\        second = |t, n, v, show| if n == 0 { [show(v)] } else { T.first(t, n - 1, v, show) }
        \\    }
        \\    T.first(T.T(x), 1, "s", |s| s)
        \\}
        \\
        \\main! = |_args| if (poly("a"), poly(2.U8)) == (["1", "s"], ["1", "s"]) { Ok({}) } else { Err(Exit(1)) }
    );
}

test "local associated values: a dispatch gives an unannotated method a type that holds its generic function's variable" {
    try harness.expectAppSucceedsUnderEveryStrategy(
        \\poly : a -> (Str, Bool) where [a.is_eq : a, a -> Bool]
        \\poly = |x| {
        \\    T := [T(a)].{
        \\        is_eq : T, T -> Bool
        \\        is_eq = |T(p), T(q)| p == q
        \\        describe : T -> Str
        \\        describe = |t| "T(${t.show(1)})"
        \\        show = |t, n| if n == 0 { "done" } else { t.show(n - 1) }
        \\    }
        \\    t = T.T(x)
        \\    (t.describe(), (t, [t]) == (t, [t]))
        \\}
        \\
        \\main! = |_args| if (poly("a"), poly(2.U8)) == (("T(done)", True), ("T(done)", True)) { Ok({}) } else { Err(Exit(1)) }
    );
}

test "local associated values: unannotated methods in a cycle leave their function generic" {
    try harness.expectAppSucceedsUnderEveryStrategy(
        \\parity = |m| {
        \\    C := [C].{
        \\        even = |n| if n == 0 { Bool.True } else { C.odd(n - 1) }
        \\        odd = |n| if n == 0 { Bool.False } else { C.even(n - 1) }
        \\    }
        \\    C.even(m)
        \\}
        \\
        \\main! = |_args| if (parity(7.U64), parity(8.U8)) == (False, True) { Ok({}) } else { Err(Exit(1)) }
    );
}

test "local associated values: a dispatch to an unannotated method declared later leaves the function generic" {
    try harness.expectAppSucceedsUnderEveryStrategy(
        \\describe = |x| {
        \\    T := [T].{
        \\        first : T, U64 -> Str
        \\        first = |t, n| Str.inspect(t.second(n))
        \\        second = |_, n| if n == 0 { [] } else { [x_of({})] }
        \\    }
        \\    (T.T.first(1), Str.inspect(x))
        \\}
        \\
        \\x_of = |{}| "x"
        \\
        \\main! = |_args| if (describe("a"), describe(2.U8)) == (("[\"x\"]", "\"a\""), ("[\"x\"]", "2")) { Ok({}) } else { Err(Exit(1)) }
    );
}

test "local associated values: a method converts a literal at its function's type variable" {
    try harness.expectAppSucceedsUnderEveryStrategy(
        \\f : a -> (List(a), List(a)) where [a.from_numeral : Numeral -> Try(a, [InvalidNumeral(Str)])]
        \\f = |x| {
        \\    T := [T].{
        \\        h : T, b, a -> (List(a), b) where [b.from_numeral : Numeral -> Try(b, [InvalidNumeral(Str)])]
        \\        h = |_, y, z| ([z, 0], y)
        \\        i : T, b, a -> (List(a), List(b)) where [b.from_numeral : Numeral -> Try(b, [InvalidNumeral(Str)])]
        \\        i = |t, y, z| {
        \\            (l, r) = t.h(y, z)
        \\            (l, [r, 1])
        \\        }
        \\    }
        \\    (l, _) = T.T.i(2.I8, x)
        \\    (_, m) = T.T.i(x, x)
        \\    (l, m)
        \\}
        \\
        \\main! = |_args| if (f(1.U8), f(2.U64)) == (([1, 0], [1, 1]), ([2, 0], [2, 1])) { Ok({}) } else { Err(Exit(1)) }
    );
}

test "local associated values: a method passes the generic function around it a literal" {
    try harness.expectAppSucceedsUnderEveryStrategy(
        \\f = |x, k| {
        \\    T := [T].{
        \\        g = |y| f(y, 0)
        \\        h = |_, y| f(y, 0)
        \\        run = |t, y| t.h(y)
        \\    }
        \\    if k == 0 { [x] } else if k == 1 { T.g(x) } else if k == 2 { T.T.h(x) } else { T.T.run(x) }
        \\}
        \\
        \\main! = |_args| if (f("a", 1.U8), f(2.U8, 2.U64), f(3.U8, 3.I8)) == (["a"], [2], [3]) { Ok({}) } else { Err(Exit(1)) }
    );
}

test "local associated values: a requirement passes a method the literal conversion only its body needs" {
    try harness.expectAppSucceedsUnderEveryStrategy(
        \\run = |t, y| t.h(y)
        \\f = |x, k| {
        \\    T := [T].{
        \\        h = |_, y| f(y, 0)
        \\    }
        \\    if k == 0 { [x] } else { run(T.T, x) }
        \\}
        \\
        \\main! = |_args| if (f("a", 1.U8), f(2.U8, 2.U64)) == (["a"], [2]) { Ok({}) } else { Err(Exit(1)) }
    );
}

test "local associated values: a method that calls the generic function around it is called on the type that function returns" {
    try harness.expectAppSucceedsUnderEveryStrategy(
        \\f = |x, k| {
        \\    T := [T].{
        \\        g = |_, y| if is_same(y) { [y, 0] } else { f(y, 0.U8).b }
        \\    }
        \\    { a: T.T, b: if k == 0.U8 { [x] } else { T.T.g(x) } }
        \\}
        \\
        \\is_same = |y| y == y
        \\
        \\main! = |_args| {
        \\    r = f(3.U8, 1)
        \\    s = f(3.I8, 1)
        \\    if (r.b, s.b, r.a.g(4.U16)) == ([3, 0], [3, 0], [4, 0]) { Ok({}) } else { Err(Exit(1)) }
        \\}
    );
}

test "local associated values: methods depend on the generic function around them through each other" {
    try harness.expectAppSucceedsUnderEveryStrategy(
        \\f = |x, b| {
        \\    T := [T].{
        \\        g = |_, y| f(y, Bool.False)
        \\        h = |t| List.len(t.g([]))
        \\        i = |t| t.h() + 1
        \\    }
        \\    if x == x and b { [Str.inspect(x), Str.inspect(T.T.i())] } else { [Str.inspect(x)] }
        \\}
        \\
        \\main! = |_args| if (f([1.U8], Bool.True), f(["a"], Bool.True)) == (["[1]", "2"], ["[\"a\"]", "2"]) { Ok({}) } else { Err(Exit(1)) }
    );
}

test "local associated values: a method calls an unannotated sibling on a type that holds the function's type variable" {
    try harness.expectAppSucceedsUnderEveryStrategy(
        \\poly : a -> (Str, U64, Bool) where [a.is_eq : a, a -> Bool]
        \\poly = |x| {
        \\    T := [T(a)].{
        \\        is_eq : T, T -> Bool
        \\        is_eq = |T(p), T(q)| p == q
        \\
        \\        size : T -> Str
        \\        size = |t| "size ${t.show(1)}"
        \\
        \\        show = |t, n| if n == 0.U8 { "done" } else { if t == t { "same" } else { "different" } }
        \\    }
        \\    t = T.T(x)
        \\    (t.size(), List.len([t]), t == t)
        \\}
        \\
        \\main! = |_args| if (poly("a"), poly(2.U8)) == (("size same", 1, True), ("size same", 1, True)) { Ok({}) } else { Err(Exit(1)) }
    );
}

test "local associated values: comparing and hashing a value that holds a type of the generic function around it calls the type's methods" {
    try harness.expectAppSucceedsUnderEveryStrategy(
        \\poly : a, a -> List(Bool) where [a.is_eq : a, a -> Bool, a.to_hash : a, Hasher -> Hasher]
        \\poly = |x, y| {
        \\    T := { id : a, note : U8 }.{
        \\        is_eq : T, T -> Bool
        \\        is_eq = |p, q| p.id == q.id
        \\
        \\        to_hash : T, Hasher -> Hasher
        \\        to_hash = |t, hasher| t.id.to_hash(hasher)
        \\    }
        \\    p = T.{ id: x, note: 1 }
        \\    q = T.{ id: x, note: 2 }
        \\    r = T.{ id: y, note: 1 }
        \\    seen = Set.from_list([(p, 1.U8), (q, 1), (r, 1)])
        \\    [(p, 1.U8) == (q, 1), { v: p } == { v: r }, [Ok(p)] == [Ok(q), Err(1.U8)], Set.len(seen) == 2]
        \\}
        \\
        \\main! = |_args| {
        \\    if (poly("a", "b"), poly(2.U8, 3)) == ([True, False, False, True], [True, False, False, True]) { Ok({}) } else { Err(Exit(1)) }
        \\}
    );
}

test "local associated values: a chain of three values each declared before the one it reads" {
    try harness.expectAppSucceedsUnderEveryStrategy(
        \\main! = |args| {
        \\    k = args.len()
        \\    Local := [A].{
        \\        first = Local.second + 1
        \\        second = Local.third + 1
        \\        third = k + 0.U64
        \\    }
        \\    if Local.first.to_str() == "2" { Ok({}) } else { Err(Exit(1)) }
        \\}
    );
}

test "local associated values: expects declare recursive local functions and methods in a cycle" {
    try harness.expectAppSucceedsUnderEveryStrategy(
        \\expect {
        \\    loop = |n, acc| if (n == 0) acc else loop(n - 1, acc + 1)
        \\    loop(3.U64, 0.U64) == 3
        \\}
        \\
        \\expect {
        \\    T := [L].{
        \\        a = |n| T.b(n)
        \\        b = |n| n
        \\    }
        \\    T.a(1.U8) == 1
        \\}
        \\
        \\expect {
        \\    show = |n, v| {
        \\        Local := [L(U8)].{
        \\            to_inspect = |_| show(0, 7)
        \\        }
        \\        if (n == 0) Str.inspect({ v: v }) else Str.inspect({ l: Local.L(1), n: 1.U8 })
        \\    }
        \\    show(1, 2.U8) == "{ l: { v: 7.0 }, n: 1 }"
        \\}
        \\
        \\expect {
        \\    T := [L].{
        \\        a = |n| {
        \\            g = T.b
        \\            if (n == 0) 0 else g(n - 1)
        \\        }
        \\        b = |n| T.a(n)
        \\    }
        \\    T.a(1.U8) == 0
        \\}
        \\
        \\expect {
        \\    f : U64 -> U64
        \\    f = |n| if (n == 0) 0 else f(n - 1)
        \\    f(3) == 0
        \\}
        \\
        \\main! = |_args| Ok({})
    );
}

test "local associated values: a method encodes a list of the function around it that no use of the method decides" {
    for (std.enums.values(base.SpecializationStrategy)) |strategy| {
        try harness.expectLowersToLirWithOptions(
            \\both = |m, w| {
            \\    f = |n, v| {
            \\        T := [L].{
            \\            to_inspect = |_| f(0, 7)
            \\        }
            \\        if (n == 0) Json.to_str({ x: both(0, []).0, v: v }) else Str.inspect({ t: T.L, n: 1.U8 })
            \\    }
            \\    if (m == 0) (w, "") else (w, f(1, 2.U8))
            \\}
            \\
            \\main! = |_args| if both(1, [3.U8]).1 == both(1, [4.I64]).1 { Ok({}) } else { Err(Exit(1)) }
        , .{
            .allow_user_errors = true,
            .expected_report_title = "Missing Method",
            .specialization_strategy = strategy,
        });
    }
}

test "local associated values: values that depend on each other are rejected and still lower" {
    const programs = [_][]const u8{
        // Directly.
        \\main! = |args| {
        \\    k = args.len()
        \\    Local := [A].{
        \\        first = Local.second + k
        \\        second = Local.first + k
        \\    }
        \\    if Local.first == 0 { Ok({}) } else { Err(Exit(1)) }
        \\}
        ,
        // Through functions the values hold.
        \\main! = |args| {
        \\    k = args.len()
        \\    Local := [A].{
        \\        first = { get: |n| if n == 0 { k } else { (Local.second.get)(n - 1) } }
        \\        second = { get: |n| if n == 0 { k } else { (Local.first.get)(n - 1) } }
        \\    }
        \\    if (Local.first.get)(3.U64) == 0 { Ok({}) } else { Err(Exit(1)) }
        \\}
        ,
        // Through functions called to compute the values.
        \\main! = |args| {
        \\    k = args.len()
        \\    Local := [A].{
        \\        first = (|n| Local.second + n)(k)
        \\        second = (|n| Local.first + n)(k)
        \\    }
        \\    if Local.first == 0 { Ok({}) } else { Err(Exit(1)) }
        \\}
        ,
    };
    for (programs) |program| {
        for (std.enums.values(base.SpecializationStrategy)) |strategy| {
            try harness.expectLowersToLirWithOptions(program, .{
                .allow_user_errors = true,
                .expected_report_title = "Circular Value Definition",
                .specialization_strategy = strategy,
            });
        }
    }
}
