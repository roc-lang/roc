//! A closure keeps the value a `var` had when the closure was declared, wherever
//! the closure is called from and whatever the `var` holds by then.
const harness = @import("lower_to_lir_harness.zig");

test "captured var: a later closure calling one that captured a var" {
    try harness.expectAppSucceedsUnderEveryStrategy(
        \\run = |x| {
        \\    var $x = x
        \\    a = || $x
        \\    $x = 2
        \\    b = || a() + $x
        \\    $x = 3
        \\    c = || a()
        \\    (b(), c(), $x)
        \\}
        \\
        \\main! = |_args| if run(1.U64) == (3, 1, 3) { Ok({}) } else { Err(Exit(1)) }
    );
}

test "captured var: a generalized closure called at several types from later closures" {
    try harness.expectAppSucceedsUnderEveryStrategy(
        \\run = |x| {
        \\    var $x = x
        \\    a = |y| (y, $x)
        \\    $x = 2
        \\    b = || (a("s"), a(1.U8), $x)
        \\    $x = 3
        \\    c = || (b(), a("t"), $x)
        \\    $x = 4
        \\    (c(), $x)
        \\}
        \\
        \\main! = |_args| if run(1.U64) == (((("s", 1), (1, 1), 2), ("t", 1), 3), 4) { Ok({}) } else { Err(Exit(1)) }
    );
}

test "captured var: a generalized closure called from a later generalized closure" {
    try harness.expectAppSucceedsUnderEveryStrategy(
        \\run = |x| {
        \\    var $x = x
        \\    a = |y| (y, $x)
        \\    $x = 2
        \\    b = |z| (a(z), a("q"), $x)
        \\    $x = 3
        \\    (b(1.U8), b("s"), $x)
        \\}
        \\
        \\main! = |_args| if run(1.U64) == (((1, 1), ("q", 1), 2), (("s", 1), ("q", 1), 2), 3) { Ok({}) } else { Err(Exit(1)) }
    );
}

test "captured var: a recursive closure called through nested closures" {
    try harness.expectAppSucceedsUnderEveryStrategy(
        \\run = |s| {
        \\    var $s = s
        \\    a = |n| if n == 0 { $s } else { a(n - 1) }
        \\    $s = "two"
        \\    b = |n| |k| "${a(n)}${k}${$s}"
        \\    $s = "three"
        \\    c = |k| b(2.U64)(k)
        \\    $s = "four"
        \\    (c("-"), b(1)("+"), $s)
        \\}
        \\
        \\long = "a string too long to be stored inline"
        \\
        \\main! = |_args| if run(long) == ("${long}-two", "${long}+two", "four") { Ok({}) } else { Err(Exit(1)) }
    );
}

test "captured var: closures declared in a loop that reassigns the var" {
    try harness.expectAppSucceedsUnderEveryStrategy(
        \\run = |x| {
        \\    var $x = x
        \\    var $out = []
        \\    while $x < 4 {
        \\        a = || $x
        \\        $x = $x + 1
        \\        b = || a() * 10 + $x
        \\        $out = $out.append(b())
        \\    }
        \\    $out
        \\}
        \\
        \\main! = |_args| if run(1.U64) == [12, 23, 34] { Ok({}) } else { Err(Exit(1)) }
    );
}

test "captured var: a generalized function passed on after the var changes" {
    try harness.expectAppSucceedsUnderEveryStrategy(
        \\run = |x| {
        \\    var $x = x
        \\    f = |n| (n, $x)
        \\    $x = "two"
        \\    now = [1.U8].map(f)
        \\    later = || [2.U8].map(f)
        \\    nested = || {
        \\        inner = || ["s"].map(f)
        \\        inner()
        \\    }
        \\    $x = "three"
        \\    (now, later(), nested(), $x)
        \\}
        \\
        \\main! = |_args| if run("one") == ([(1, "one")], [(2, "one")], [("s", "one")], "three") { Ok({}) } else { Err(Exit(1)) }
    );
}

test "captured var: a function returned from later functions" {
    try harness.expectAppSucceedsUnderEveryStrategy(
        \\run = |x| {
        \\    var $x = x
        \\    f = |_| $x
        \\    $x = "two"
        \\    held = || { g: f }
        \\    chosen = |b| if b { f } else { |_| "no" }
        \\    $x = "three"
        \\    ((held().g)(1.U8), (chosen(True))("z"), $x)
        \\}
        \\
        \\long = "a string too long to be stored inline"
        \\
        \\main! = |_args| if run(long) == (long, long, "three") { Ok({}) } else { Err(Exit(1)) }
    );
}

test "captured var: names for a generalized function used at several types" {
    try harness.expectAppSucceedsUnderEveryStrategy(
        \\run = |x| {
        \\    var $x = x
        \\    f = |n| (n, $x)
        \\    g = f
        \\    h = g
        \\    a = f
        \\    b = |n| h(n)
        \\    $x = "two"
        \\    k = |t| (h(t), a(t), b(t), $x)
        \\    m = k
        \\    $x = "three"
        \\    (m(1.U8), m("s"), [2.U8].map(h))
        \\}
        \\
        \\main! = |_args| if run("one") == (((1, "one"), (1, "one"), (1, "one"), "two"), (("s", "one"), ("s", "one"), ("s", "one"), "two"), [(2, "one")]) { Ok({}) } else { Err(Exit(1)) }
    );
}

test "captured var: a name for an annotated function" {
    try harness.expectAppSucceedsUnderEveryStrategy(
        \\run = |x| {
        \\    var $x = x
        \\    f : U8 -> Str
        \\    f = |_n| $x
        \\    h = f
        \\    $x = "two"
        \\    k = || h(1)
        \\    (k(), $x)
        \\}
        \\
        \\main! = |_args| if run("one") == ("one", "two") { Ok({}) } else { Err(Exit(1)) }
    );
}

test "captured var: a function passed to a generalized one" {
    try harness.expectAppSucceedsUnderEveryStrategy(
        \\run = |x| {
        \\    var $x = x
        \\    f = |n| (n, $x)
        \\    apply = |g, v| g(v)
        \\    $x = "two"
        \\    k = |t| (apply(f, t), apply(f, 1.U8))
        \\    $x = "three"
        \\    k("t")
        \\}
        \\
        \\main! = |_args| if run("one") == (("t", "one"), (1, "one")) { Ok({}) } else { Err(Exit(1)) }
    );
}

test "captured var: a constant holds a function that calls one that captured a var" {
    try harness.expectAppSucceedsUnderEveryStrategy(
        \\make = |s| {
        \\    var $x = s
        \\    f = |_| $x
        \\    |t| (f({}), t)
        \\}
        \\
        \\held = make("old")
        \\
        \\record = {
        \\    var $n = 10.U64
        \\    f = |n| n + $n
        \\    $n = 20
        \\    g = |n| (f(n), $n)
        \\    $n = 30
        \\    { g, k: |t| (g(1), t) }
        \\}
        \\
        \\main! = |_args| if held("t") == ("old", "t") and (record.g)(2) == (12, 20) and (record.k)("t") == ((11, 20), "t") { Ok({}) } else { Err(Exit(1)) }
    );
}

test "captured var: a constant holds a function that reads a var built in a loop" {
    try harness.expectAppSucceedsUnderEveryStrategy(
        \\unique : List(a) -> (a -> Bool) where [a.is_eq : a, a -> Bool]
        \\unique = |list| {
        \\    var $seen = []
        \\    for item in list {
        \\        if !(List.contains($seen, item)) {
        \\            $seen = $seen.append(item)
        \\        }
        \\    }
        \\    holds = |v| List.contains($seen, v)
        \\    |v| holds(v)
        \\}
        \\
        \\is_vowel = unique(["a", "e", "a"])
        \\
        \\main! = |_args| if is_vowel("e") and !(is_vowel("b")) { Ok({}) } else { Err(Exit(1)) }
    );
}

test "captured var: a constant holds a generalized function in a record" {
    try harness.expectAppSucceedsUnderEveryStrategy(
        \\make = |s| {
        \\    var $x = [s]
        \\    f = |n| ($x, n)
        \\    { get: |n| f(n) }
        \\}
        \\
        \\held = make(10.U64)
        \\
        \\main! = |_args| if (held.get)("q") == ([10], "q") { Ok({}) } else { Err(Exit(1)) }
    );
}

test "captured var: functions inside a function read the outer function's value" {
    try harness.expectAppSucceedsUnderEveryStrategy(
        \\run = |x| {
        \\    var $x = x
        \\    f = |n| {
        \\        g = |m| {
        \\            h = |k| "${$x}${k}"
        \\            h(m)
        \\        }
        \\        g(n)
        \\    }
        \\    $x = "two"
        \\    (f("a"), $x)
        \\}
        \\
        \\main! = |_args| if run("one") == ("onea", "two") { Ok({}) } else { Err(Exit(1)) }
    );
}

test "captured var: a function's own var changes between its inner functions" {
    try harness.expectAppSucceedsUnderEveryStrategy(
        \\run = |x| {
        \\    var $x = x
        \\    f = |n| {
        \\        var $n = n
        \\        first = || ($x, $n)
        \\        $n = $n + 1
        \\        second = || (first(), $x, $n)
        \\        $n = $n + 1
        \\        (second(), $n)
        \\    }
        \\    $x = $x + 10
        \\    (f($x), $x)
        \\}
        \\
        \\main! = |_args| if run(1.U64) == ((((1, 11), 1, 12), 13), 11) { Ok({}) } else { Err(Exit(1)) }
    );
}
