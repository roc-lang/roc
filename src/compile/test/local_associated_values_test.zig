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

test "local associated values: a value's own function calls that value again" {
    try harness.expectRecursiveValueAppSucceedsUnderEveryStrategy(
        \\offset = |m| {
        \\    Counter := [Counter(U64)].{
        \\        a = { f: |n| if n == 0 { m } else { (Counter.a.f)(n - 1) } }
        \\    }
        \\    (Counter.a.f)(3.U64)
        \\}
        \\
        \\main! = |_args| if offset(7.U64) == 7 { Ok({}) } else { Err(Exit(1)) }
    );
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
