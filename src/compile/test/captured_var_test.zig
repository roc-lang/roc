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
