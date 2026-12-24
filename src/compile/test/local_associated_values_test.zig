//! Values and methods in the associated block of a type declared in a function
//! body, read by direct name or through a type alias, before or after their own
//! statement. Both specialization strategies must agree on every result.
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
