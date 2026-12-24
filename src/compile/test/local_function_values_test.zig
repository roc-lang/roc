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

test "local function values: one that calls the generic function around it" {
    try harness.expectAppSucceedsUnderEveryStrategy(
        \\f = |x, k| {
        \\    g = |y| f(y, 0)
        \\    if k == 0 { [x] } else { g(x) }
        \\}
        \\
        \\main! = |_args| if (f("a", 1.U8), f(2.U8, 1.U8)) == (["a"], [2]) { Ok({}) } else { Err(Exit(1)) }
    );
}

test "local function values: one that calls the generic function around it at a type of its own" {
    try harness.expectAppSucceedsUnderEveryStrategy(
        \\f = |x, k| {
        \\    g = |{}| List.len(f([], 0))
        \\    if k == 0 { [Str.inspect(x)] } else { [Str.inspect(x), Str.inspect(g({}))] }
        \\}
        \\
        \\main! = |_args| if (f([1.U8], 1.U8), f(["a"], 1.U8)) == (["[1]", "1"], ["[\"a\"]", "1"]) { Ok({}) } else { Err(Exit(1)) }
    );
}

test "local function values: one that calls another member of its function's recursive group" {
    try harness.expectAppSucceedsUnderEveryStrategy(
        \\f = |x, k, n| {
        \\    g = |y| h(y, n)
        \\    if k == n { [x] } else { g(x) }
        \\}
        \\
        \\h = |x, n| if n == n { f(x, n, n) } else { [x, x] }
        \\
        \\main! = |_args| if (f("a", 1.U8, 2), f(2.U8, 1.U8, 2), h("b", 1.U8), h(3.U8, 1.U64)) == (["a"], [2], ["b"], [3]) { Ok({}) } else { Err(Exit(1)) }
    );
}

test "local function values: one that calls the generic local function around it" {
    try harness.expectAppSucceedsUnderEveryStrategy(
        \\outer = |z| {
        \\    f = |x, k| {
        \\        g = |y, j| if j == 0 { f(y, 0) } else { g(y, j - 1) }
        \\        h = |y| g(y, 2.U8)
        \\        if k == 0 { Str.inspect(x) } else { h(x) }
        \\    }
        \\    (f(z, 1.U8), f("b", 1.U8))
        \\}
        \\
        \\main! = |_args| if (outer([1.U8]), outer("a")) == (("[1]", "\"b\""), ("\"a\"", "\"b\"")) { Ok({}) } else { Err(Exit(1)) }
    );
}

test "local function values: one that dispatches to the generic method around it" {
    try harness.expectAppSucceedsUnderEveryStrategy(
        \\Foo := [Foo].{
        \\    go = |_, x, k| {
        \\        g = |y| foo({}).go(y, 0)
        \\        if k == 0 { [x] } else { g(x) }
        \\    }
        \\}
        \\
        \\foo : {} -> Foo
        \\foo = |_| Foo.Foo
        \\
        \\main! = |_args| if (Foo.Foo.go("a", 1.U8), Foo.Foo.go(2.U8, 1.U8)) == (["a"], [2]) { Ok({}) } else { Err(Exit(1)) }
    );
}

test "local function values: one whose literal has the type of the function around it, called by a sibling" {
    try harness.expectAppSucceedsUnderEveryStrategy(
        \\f = |x, k| {
        \\    g = |j| if j == j { Str.inspect([k, 7]) } else { "" }
        \\    h = |z| if z == z { g(2.U8) } else { "" }
        \\    if x == x { h("q") } else { "" }
        \\}
        \\
        \\main! = |_args| if (f([1.U8], 1.U8), f("a", 5.U8), f("b", 2.U64)) == ("[1, 7]", "[5, 7]", "[2, 7]") { Ok({}) } else { Err(Exit(1)) }
    );
}

test "local function values: one whose literal has the type of the function around it, called through a name in nested functions" {
    try harness.expectAppSucceedsUnderEveryStrategy(
        \\f = |x, k| {
        \\    g = |j| if j == j { Str.inspect([k, 7]) } else { "" }
        \\    a = g
        \\    h = |z| if z == z {
        \\        i = |v| if v == v { a(v) } else { g(z) }
        \\        i(3.U8).concat(i("n"))
        \\    } else { "" }
        \\    if x == x { h("q") } else { "" }
        \\}
        \\
        \\main! = |_args| if (f([1.U8], 1.U8), f("b", 2.U64)) == ("[1, 7][1, 7]", "[2, 7][2, 7]") { Ok({}) } else { Err(Exit(1)) }
    );
}

test "local function values: one whose own type names every variable it shares" {
    try harness.expectAppSucceedsUnderEveryStrategy(
        \\f = |x, b| {
        \\    g = |y| f(y, Bool.False)
        \\    h = |y| k(y)
        \\    if x == x and b { g(x).concat(h(x)) } else { [x] }
        \\}
        \\
        \\k = |x| f(x, Bool.False)
        \\
        \\main! = |_args| if (f("a", Bool.True), f(2.U8, Bool.True), k("q")) == (["a", "a"], [2, 2], ["q"]) { Ok({}) } else { Err(Exit(1)) }
    );
}

test "local function values: one that depends on the function around it through another" {
    try harness.expectAppSucceedsUnderEveryStrategy(
        \\f = |x, b| {
        \\    g = |y| f(y, Bool.False)
        \\    h = |{}| List.len(g([]))
        \\    if x == x and b { [Str.inspect(x), Str.inspect(h({}))] } else { [Str.inspect(x)] }
        \\}
        \\
        \\main! = |_args| if (f([1.U8], Bool.True), f(["a"], Bool.True)) == (["[1]", "1"], ["[\"a\"]", "1"]) { Ok({}) } else { Err(Exit(1)) }
    );
}

test "local function values: a constant call of the generic function around it runs at that function's types" {
    try harness.expectAppSucceedsUnderEveryStrategy(
        \\f = |x, b| {
        \\    r = if b { if f([], Bool.False) == 7.U8 { f([], Bool.False) } else { 2 } } else { 3 }
        \\    if x == x and b { r + 1 } else { 7 }
        \\}
        \\
        \\Foo := [Foo].{
        \\    go = |_, x, b| {
        \\        r = if b { if foo({}).go([], Bool.False) == 7.U8 { foo({}).go([], Bool.False) } else { 2 } } else { 3 }
        \\        if x == x and b { r + 1 } else { 7 }
        \\    }
        \\}
        \\
        \\foo : {} -> Foo
        \\foo = |_| Foo.Foo
        \\
        \\main! = |_args| if (f([1.U8], Bool.True), f(["a"], Bool.True), Foo.Foo.go([1.U8], Bool.True), Foo.Foo.go(["a"], Bool.True)) == (8, 8, 8, 8) { Ok({}) } else { Err(Exit(1)) }
    );
}
