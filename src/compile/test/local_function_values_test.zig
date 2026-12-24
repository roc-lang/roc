//! A local function used as a value inside its own body or another function is
//! built from the captures that body received.
const harness = @import("lower_to_lir_harness.zig");

test "local function values: one passed on and also called in a lambda" {
    try harness.expectAppSucceedsUnderEveryStrategy(
        \\split_by = |items, wanted| {
        \\    is_wanted = |item| item == wanted
        \\    (items.keep_if(is_wanted), items.keep_if(|item| !is_wanted(item)))
        \\}
        \\
        \\main! = |_args| if split_by(["a", "b", "c"], "b") == (["b"], ["a", "c"]) { Ok({}) } else { Err(Exit(1)) }
    );
}

test "local function values: a recursive one stored in a record" {
    try harness.expectAppSucceedsUnderEveryStrategy(
        \\run = |s| {
        \\    a = |n| if n == 0 { s } else { a(n - 1) }
        \\    f = { a: a }
        \\    ((f.a)(2.U64), a(0))
        \\}
        \\
        \\long = "a string too long to be stored inline"
        \\
        \\main! = |_args| if run(long) == (long, long) { Ok({}) } else { Err(Exit(1)) }
    );
}

test "local function values: one built from another inside a lambda that also reads its captures" {
    try harness.expectAppSucceedsUnderEveryStrategy(
        \\run = |s, t| {
        \\    a = |n| if n == 0 { s } else { a(n - 1) }
        \\    b = |n| (a(n), t)
        \\    f = { a: a, b: b }
        \\    c = |ns| ns.map(|n| ((f.b)(n), b(n), a(n), [a, a].map(|g| g(n)), s))
        \\    c([0.U64, 1])
        \\}
        \\
        \\long = "a string too long to be stored inline"
        \\
        \\main! = |_args| {
        \\    item = ((long, 1.U8), (long, 1.U8), long, [long, long], long)
        \\    if run(long, 1.U8) == [item, item] { Ok({}) } else { Err(Exit(1)) }
        \\}
    );
}

test "local function values: one called and passed on inside a loop of a lambda" {
    try harness.expectAppSucceedsUnderEveryStrategy(
        \\run = |items, wanted| {
        \\    is_wanted = |item| item == wanted
        \\    f = { is_wanted: is_wanted }
        \\    count = |lists| {
        \\        var $n = 0.U64
        \\        for list in lists {
        \\            $n = $n + list.keep_if(is_wanted).len()
        \\            for item in list {
        \\                if is_wanted(item) { $n = $n + 10 }
        \\            }
        \\        }
        \\        $n
        \\    }
        \\    (count([items, items]), items.keep_if(f.is_wanted).len())
        \\}
        \\
        \\main! = |_args| if run(["a", "b", "a"], "a") == (44, 2) { Ok({}) } else { Err(Exit(1)) }
    );
}
