//! Ported interpreter polymorphism tests into the inspect-only runner.

const TestCase = @import("parallel_runner.zig").TestCase;

/// Public value `tests`.
pub const tests = [_]TestCase{
    .{
        .name = "boxy: root whose type quantifies an unconstrained variable",
        .source_kind = .module,
        .source = "main = []\n",
        .expected = .{ .inspect_str = "[]" },
        .specialization_strategy = .boxy,
        .skip = .{ .wasm = true },
    },
    .{
        .name = "boxy: root call whose result quantifies an unconstrained variable",
        .source_kind = .module,
        .source = "empty = |_x| []\nmain = empty(1.U64)\n",
        .expected = .{ .inspect_str = "[]" },
        .specialization_strategy = .boxy,
        .skip = .{ .wasm = true },
    },
    .{
        .name = "boxy: ambiguous tuple access leaves the root type unconstrained",
        .source_kind = .module,
        .source = "g = |p| p.0\nmain = g((7.U64, 8.U64))\n",
        .expected = .{ .problem_and_crash = {} },
        .specialization_strategy = .boxy,
        .skip = .{ .wasm = true },
    },
    .{
        .name = "interpreter poly: return a function then call (int)",
        .source = "(|_| (|x| x))(0)(42)",
        .expected = .{ .inspect_str = "42.0" },
    },
    .{
        .name = "interpreter poly: return a function then call (string)",
        .source = "(|_| (|x| x))(0)(\"hi\")",
        .expected = .{ .inspect_str = "\"hi\"" },
    },
    .{
        .name = "interpreter captures (monomorphic): adder",
        .source = "(|n| (|x| n + x))(1)(41)",
        .expected = .{ .inspect_str = "42.0" },
    },
    .{
        .name = "interpreter captures (monomorphic): constant function",
        .source = "(|x| (|_| x))(\"hi\")(0)",
        .expected = .{ .inspect_str = "\"hi\"" },
    },
    .{
        .name = "interpreter captures (polymorphic): capture id and apply to int",
        .source = "((|id| (|x| id(x)))(|y| y))(41)",
        .expected = .{ .inspect_str = "41.0" },
    },
    .{
        .name = "interpreter captures (polymorphic): capture id and apply to string",
        .source = "((|id| (|x| id(x)))(|y| y))(\"ok\")",
        .expected = .{ .inspect_str = "\"ok\"" },
    },
    .{
        .name = "interpreter higher-order: apply f then call with 41",
        .source = "((|f| (|x| f(x)))(|n| n + 1))(41)",
        .expected = .{ .inspect_str = "42.0" },
    },
    .{
        .name = "interpreter higher-order: apply f twice",
        .source = "((|f| (|x| f(f(x))))(|n| n + 1))(40)",
        .expected = .{ .inspect_str = "42.0" },
    },
    .{
        .name = "interpreter higher-order: compose id with +1",
        .source = "(((|f| (|g| (|x| f(g(x)))))(|n| n + 1))(|y| y))(41)",
        .expected = .{ .inspect_str = "42.0" },
    },
    .{
        .name = "interpreter higher-order: construct then pass then call",
        .source = "((|make| (|z| (make(|n| n + 1))(z)))(|f| (|x| f(x))))(41)",
        .expected = .{ .inspect_str = "42.0" },
    },
    .{
        .name = "interpreter higher-order: pass constructed closure and apply",
        .source = "(|g| g(41))((|f| (|x| f(x)))(|y| y))",
        .expected = .{ .inspect_str = "41.0" },
    },
    .{
        .name = "interpreter higher-order: return poly fn using captured +n",
        .source = "(((|n| (|id| (|x| id(x + n))))(1))(|y| y))(41)",
        .expected = .{ .inspect_str = "42.0" },
    },
    .{
        // The lambda returned by `|n|` is that function's result, not a
        // scheme of its own, so `id`'s result type is the call's `Dec` all
        // the way down; the non-tail call keeps the result from being
        // delivered by a pending erased call.
        .name = "interpreter higher-order: non-tail call through a captured function in a returned lambda",
        .source = "(((|n| (|id| (|x| { v = id(x + n)\n v })))(1))(|y| y))(41)",
        .expected = .{ .inspect_str = "42.0" },
    },
    .{
        .name = "interpreter if: else-if chain selects middle branch",
        .source =
        \\{
        \\    n = 1
        \\    if n == 0 { "zero" } else if n == 1 { "one" } else { "other" }
        \\}
        ,
        .expected = .{ .inspect_str = "\"one\"" },
    },
    .{
        .name = "interpreter logical or is short-circuiting",
        .source = "if ((1 == 1) or { crash \"nope\" }) { \"ok\" } else { \"bad\" }",
        .expected = .{ .inspect_str = "\"ok\"" },
    },
    .{
        .name = "interpreter logical and is short-circuiting",
        .source = "if ((1 == 0) and { crash \"nope\" }) { \"bad\" } else { \"ok\" }",
        .expected = .{ .inspect_str = "\"ok\"" },
    },
    .{
        .name = "interpreter recursion: factorial 5 -> 120",
        .source =
        \\{
        \\    fact = (|n| if n == 0 { 1 } else { n * fact(n - 1) })
        \\    fact(5)
        \\}
        ,
        .expected = .{ .inspect_str = "120.0" },
    },
    .{
        .name = "interpreter recursion: fibonacci 5 -> 5",
        .source =
        \\{
        \\    fib = (|n| if n == 0 { 0 } else if n == 1 { 1 } else { fib(n - 1) + fib(n - 2) })
        \\    fib(5)
        \\}
        ,
        .expected = .{ .inspect_str = "5.0" },
    },
    .{
        .name = "interpreter recursion: simple countdown",
        .source =
        \\{
        \\    rec = (|n| if n == 0 { 0 } else { rec(n - 1) + 1 })
        \\    rec(2)
        \\}
        ,
        .expected = .{ .inspect_str = "2.0" },
    },
    .{
        .name = "interpreter tag union: one-arg tag Ok(42)",
        .source = "Ok(42.0)",
        .expected = .{ .inspect_str = "Ok(42.0)" },
    },
    .{
        .name = "interpreter tag union: multi-arg tag Point(1, 2)",
        .source = "Point(1.0, 2.0)",
        .expected = .{ .inspect_str = "Point(1.0, 2.0)" },
    },
    .{
        .name = "interpreter tag union: nested tag in tuple in tag (issue #8750)",
        .source = "Ok((Name(\"hello\"), 5))",
        .expected = .{ .inspect_str = "Ok((Name(\"hello\"), 5.0))" },
    },
    .{
        .name = "interpreter var and reassign",
        .source =
        \\{
        \\    var x = 1
        \\    x = x + 1
        \\    x
        \\}
        ,
        .expected = .{ .inspect_str = "2.0" },
    },
    // Regression tests for #13735, #13740, and #13750: top-level and local
    // multi-binder destructuring of polymorphic constants under both .lss and
    // .boxy.
    .{
        .name = "lss #13735 repro A: top-level destructure of ([A], {})",
        .source_kind = .module,
        .source =
        \\v : ([A], {})
        \\v = (A, {})
        \\(a, b) = v
        \\main = (a, b)
        ,
        .expected = .{ .inspect_str = "(A, {})" },
        .specialization_strategy = .lss,
    },
    .{
        .name = "boxy #13735 repro A: top-level destructure of ([A], {})",
        .source_kind = .module,
        .source =
        \\v : ([A], {})
        \\v = (A, {})
        \\(a, b) = v
        \\main = (a, b)
        ,
        .expected = .{ .inspect_str = "(A, {})" },
        .specialization_strategy = .boxy,
        .skip = .{ .wasm = true },
    },
    .{
        .name = "lss #13735 repro B: weak top-level destructure keeps 0 scheme vars",
        .source_kind = .module,
        .source =
        \\empty : List(_a)
        \\empty = []
        \\id = |x| x
        \\(a, b) = id((empty, {}))
        \\main = (a, b)
        ,
        .expected = .{ .inspect_str = "([], {})" },
        .specialization_strategy = .lss,
    },
    .{
        .name = "boxy #13735 repro B: weak top-level destructure keeps 0 scheme vars",
        .source_kind = .module,
        .source =
        \\empty : List(_a)
        \\empty = []
        \\id = |x| x
        \\(a, b) = id((empty, {}))
        \\main = (a, b)
        ,
        .expected = .{ .inspect_str = "([], {})" },
        .specialization_strategy = .boxy,
        .skip = .{ .wasm = true },
    },
    .{
        .name = "lss #13735 repro B callable: weak top-level callable destructure",
        .source_kind = .module,
        .source =
        \\id = |x| x
        \\(f, b) = id((|x| x, {}))
        \\main = (f(1.U64), b)
        ,
        .expected = .{ .inspect_str = "(1, {})" },
        .specialization_strategy = .lss,
    },
    .{
        .name = "boxy #13735 repro B callable: weak top-level callable destructure",
        .source_kind = .module,
        .source =
        \\id = |x| x
        \\(f, b) = id((|x| x, {}))
        \\main = (f(1.U64), b)
        ,
        .expected = .{ .inspect_str = "(1, {})" },
        .specialization_strategy = .boxy,
        .skip = .{ .wasm = true },
    },
    .{
        .name = "lss #13735 repro C: flipped binding order (b, a) = v read at two unions",
        .source_kind = .module,
        .source =
        \\v : ({}, [B])
        \\v = ({}, B)
        \\(b, a) = v
        \\f1 : [A, B]
        \\f1 = a
        \\f2 : [B, C]
        \\f2 = a
        \\main = (f1, f2, b)
        ,
        .expected = .{ .inspect_str = "(B, B, {})" },
        .specialization_strategy = .lss,
    },
    .{
        .name = "boxy #13735 repro C: flipped binding order (b, a) = v read at two unions",
        .source_kind = .module,
        .source =
        \\v : ({}, [B])
        \\v = ({}, B)
        \\(b, a) = v
        \\f1 : [A, B]
        \\f1 = a
        \\f2 : [B, C]
        \\f2 = a
        \\main = (f1, f2, b)
        ,
        .expected = .{ .inspect_str = "(B, B, {})" },
        .specialization_strategy = .boxy,
        .skip = .{ .wasm = true },
    },
    .{
        .name = "lss #13735 repro D: two distinct polymorphic binders (a, b) = v",
        .source_kind = .module,
        .source =
        \\v : ([B], [C])
        \\v = (B, C)
        \\(a, b) = v
        \\f1 : [A, B]
        \\f1 = a
        \\f2 : [B, C]
        \\f2 = b
        \\main = (f1, f2)
        ,
        .expected = .{ .inspect_str = "(B, C)" },
        .specialization_strategy = .lss,
    },
    .{
        .name = "boxy #13735 repro D: two distinct polymorphic binders (a, b) = v",
        .source_kind = .module,
        .source =
        \\v : ([B], [C])
        \\v = (B, C)
        \\(a, b) = v
        \\f1 : [A, B]
        \\f1 = a
        \\f2 : [B, C]
        \\f2 = b
        \\main = (f1, f2)
        ,
        .expected = .{ .inspect_str = "(B, C)" },
        .specialization_strategy = .boxy,
        .skip = .{ .wasm = true },
    },
    .{
        .name = "lss #13735 comment 1: unannotated tuple and record destructure",
        .source_kind = .module,
        .source =
        \\v = (B, 0.U64)
        \\(x, y) = v
        \\r = { a: B, b: 0.U64 }
        \\{ a, b } = r
        \\main = (x == B, y, a == B, b)
        ,
        .expected = .{ .inspect_str = "(True, 0, True, 0)" },
        .specialization_strategy = .lss,
    },
    .{
        .name = "boxy #13735 comment 1: unannotated tuple and record destructure",
        .source_kind = .module,
        .source =
        \\v = (B, 0.U64)
        \\(x, y) = v
        \\r = { a: B, b: 0.U64 }
        \\{ a, b } = r
        \\main = (x == B, y, a == B, b)
        ,
        .expected = .{ .inspect_str = "(True, 0, True, 0)" },
        .specialization_strategy = .boxy,
        .skip = .{ .wasm = true },
    },
    .{
        .name = "lss #13735 cross-module: destructuring imported polymorphic constant Dep.v and Dep.r",
        .source_kind = .module,
        .imports = &.{.{
            .name = "Dep",
            .source =
            \\Dep := [A].{
            \\    v = (B, 0.U64)
            \\    r = { a: B, b: 0.U64 }
            \\}
            ,
        }},
        .source =
        \\import Dep
        \\(a, b) = Dep.v
        \\{ a: ra, b: rb } = Dep.r
        \\f1 : [A, B]
        \\f1 = a
        \\f2 : [B, C]
        \\f2 = a
        \\r1 : [A, B]
        \\r1 = ra
        \\r2 : [B, C]
        \\r2 = ra
        \\main = (f1, f2, b, r1, r2, rb)
        ,
        .expected = .{ .inspect_str = "(B, B, 0, B, B, 0)" },
        .specialization_strategy = .lss,
    },
    .{
        .name = "boxy #13735 cross-module: destructuring imported polymorphic constant Dep.v and Dep.r",
        .source_kind = .module,
        .imports = &.{.{
            .name = "Dep",
            .source =
            \\Dep := [A].{
            \\    v = (B, 0.U64)
            \\    r = { a: B, b: 0.U64 }
            \\}
            ,
        }},
        .source =
        \\import Dep
        \\(a, b) = Dep.v
        \\{ a: ra, b: rb } = Dep.r
        \\f1 : [A, B]
        \\f1 = a
        \\f2 : [B, C]
        \\f2 = a
        \\r1 : [A, B]
        \\r1 = ra
        \\r2 : [B, C]
        \\r2 = ra
        \\main = (f1, f2, b, r1, r2, rb)
        ,
        .expected = .{ .inspect_str = "(B, B, 0, B, B, 0)" },
        .specialization_strategy = .boxy,
        .skip = .{ .wasm = true },
    },
    .{
        .name = "lss #13735 comment 2: block-local destructure inside top-level constant",
        .source_kind = .module,
        .source =
        \\v = (B, 0.U64)
        \\z = {
        \\    (_x, y) = v
        \\    y
        \\}
        \\z2 = {
        \\    (x, y) = v
        \\    p : [A, B]
        \\    p = x
        \\    q : [B, C]
        \\    q = x
        \\    (p, q, y)
        \\}
        \\main = (z, z2)
        ,
        .expected = .{ .inspect_str = "(0, (B, B, 0))" },
        .specialization_strategy = .lss,
    },
    .{
        .name = "boxy #13735 comment 2: block-local destructure inside top-level constant",
        .source_kind = .module,
        .source =
        \\v = (B, 0.U64)
        \\z = {
        \\    (_x, y) = v
        \\    y
        \\}
        \\z2 = {
        \\    (x, y) = v
        \\    p : [A, B]
        \\    p = x
        \\    q : [B, C]
        \\    q = x
        \\    (p, q, y)
        \\}
        \\main = (z, z2)
        ,
        .expected = .{ .inspect_str = "(0, (B, B, 0))" },
        .specialization_strategy = .boxy,
        .skip = .{ .wasm = true },
    },
    .{
        .name = "lss #13735 refutable local destructure Ok(x) = ok_poly inside constant block",
        .source_kind = .module,
        .source =
        \\ok_poly = Ok(B)
        \\z = {
        \\    Ok(x) = ok_poly
        \\    p : [A, B]
        \\    p = x
        \\    q : [B, C]
        \\    q = x
        \\    (p, q)
        \\}
        \\main = z
        ,
        .expected = .{ .inspect_str = "(B, B)" },
        .specialization_strategy = .lss,
    },
    .{
        .name = "boxy #13735 refutable local destructure Ok(x) = ok_poly inside constant block",
        .source_kind = .module,
        .source =
        \\ok_poly = Ok(B)
        \\z = {
        \\    Ok(x) = ok_poly
        \\    p : [A, B]
        \\    p = x
        \\    q : [B, C]
        \\    q = x
        \\    (p, q)
        \\}
        \\main = z
        ,
        .expected = .{ .inspect_str = "(B, B)" },
        .specialization_strategy = .boxy,
        .skip = .{ .wasm = true },
    },
    .{
        .name = "lss #13750: top-level destructure second binder with tag returned by function",
        .source_kind = .module,
        .source =
        \\v : ({}, [A, B(Str)])
        \\v = ({}, A)
        \\(x, y) = v
        \\f : {} -> [A, B(Str)]
        \\f = |_| y
        \\main = (x, f({}))
        ,
        .expected = .{ .inspect_str = "({}, A)" },
        .specialization_strategy = .lss,
    },
    .{
        .name = "boxy #13750: top-level destructure second binder with tag returned by function",
        .source_kind = .module,
        .source =
        \\v : ({}, [A, B(Str)])
        \\v = ({}, A)
        \\(x, y) = v
        \\f : {} -> [A, B(Str)]
        \\f = |_| y
        \\main = (x, f({}))
        ,
        .expected = .{ .inspect_str = "({}, A)" },
        .specialization_strategy = .boxy,
        .skip = .{ .wasm = true },
    },
};
