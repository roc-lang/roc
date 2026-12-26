//! repro for https://github.com/roc-lang/roc/issues/14847
//! Methods without annotations that all call each other on the same value
//! must check in work that grows with the calls the source makes, not with
//! the number of paths through those calls. Measures the solver's method
//! requirements, not time.

const std = @import("std");
const TestEnv = @import("TestEnv.zig");

/// The method requirements checking stores and reads for `method_count`
/// unannotated methods that each call every other one, and one use of the
/// first.
fn requirementWork(method_count: usize) TestEnv.TestEnvError!usize {
    var source = std.Io.Writer.Allocating.init(std.testing.allocator);
    defer source.deinit();
    const w = &source.writer;
    try w.writeAll("T := [T].{\n");
    for (0..method_count) |method| {
        try w.print("    m{d} = |t, n| if n == 0 0 else ", .{method});
        var separator: []const u8 = "";
        for (0..method_count) |callee| {
            if (callee == method) continue;
            try w.print("{s}t.m{d}(n - 1)", .{ separator, callee });
            separator = " + ";
        }
        try w.writeAll("\n");
    }
    try w.writeAll("}\n\nresult : U64\nresult = T.T.m0(2)\n");

    // The store stays open, so it counts every requirement checking made,
    // including those sealing would drop.
    var env = try TestEnv.initOpen("Test", source.written());
    defer env.deinit();
    try env.assertNoErrors();
    const stored: usize = @intCast(env.checker.types.static_dispatch_constraints.len());
    return stored + env.checker.unify_scratch.test_constraint_reads;
}

/// Each method calls every other one, and each of those calls can relate one
/// requirement per method.
fn expectedScale(method_count: usize) usize {
    return method_count * (method_count - 1) * method_count;
}

test "issue 14847: unannotated methods that all call each other check in work proportional to their calls" {
    const small = try requirementWork(4);
    const large = try requirementWork(6);
    // Allow twice the growth of the calls and the requirements they relate.
    const limit = 2 * small * expectedScale(6) / expectedScale(4);
    if (large > limit) {
        std.debug.print("requirement work: 4 methods: {d}; 6 methods: {d} (limit {d})\n", .{ small, large, limit });
    }
    try std.testing.expect(large <= limit);
}

/// The method targets checking selects for `depth` layers of two unannotated
/// methods, where each method calls both methods of the next layer, and one
/// use of the first layer. No method can reach itself, and the number of
/// paths doubles with every layer.
fn layeredSelections(depth: usize) TestEnv.TestEnvError!usize {
    var source = std.Io.Writer.Allocating.init(std.testing.allocator);
    defer source.deinit();
    const w = &source.writer;
    try w.writeAll("T := [T].{\n");
    for (0..depth) |layer| {
        for ("ab") |side| {
            if (layer + 1 == depth) {
                try w.print("    {c}{d} = |_, n| n\n", .{ side, layer });
            } else {
                try w.print("    {c}{d} = |t, n| t.a{d}(n + 1) + t.b{d}(n + 2)\n", .{ side, layer, layer + 1, layer + 1 });
            }
        }
    }
    try w.writeAll("}\n\nresult : U64\nresult = T.T.a0(2)\n");

    var env = try TestEnv.initOpen("Test", source.written());
    defer env.deinit();
    try env.assertNoErrors();
    return env.checker.dispatch_target_instantiations.items.len;
}

test "layers of unannotated methods select targets in proportion to their calls" {
    const small = try layeredSelections(5);
    const large = try layeredSelections(10);
    // Twice the layers make a little over twice the calls.
    try std.testing.expect(large <= 3 * small);
}

test "calls to one method at different types on two paths each select their own target" {
    var env = try TestEnv.init("Test",
        \\T := [T].{
        \\    left = |t, x| t.wrap(x)
        \\    right = |t, x| t.wrap((x, x))
        \\    wrap = |t, x| t.pair(x)
        \\    pair = |_, x| [x]
        \\    both = |t, x| (t.left(x), t.right(x))
        \\}
        \\result = T.T.both("a")
    );
    defer env.deinit();
    try env.assertNoErrors();
    try env.assertDefType("result", "(List(Str), List((Str, Str)))");
}

test "a missing method reached on two paths is still reported" {
    var env = try TestEnv.init("Test",
        \\T := [T].{
        \\    left = |t| t.shared()
        \\    right = |t| t.shared()
        \\    shared = |t| t.missing()
        \\    both = |t| (t.left(), t.right())
        \\}
        \\result = T.T.both()
    );
    defer env.deinit();
    try env.assertHasTypeError("Missing Method");
}

/// A chain through `go` whose receiver grows twice, with a use whose own
/// chain starts at the chain's second receiver.
fn growingChainSource(comptime both: []const u8) []const u8 {
    return
    \\A := [A].{
    \\    next : A -> Wrap(Wrap(A))
    \\    next = |a| Wrap.W(Wrap.W(a))
    \\    up : A -> Wrap(Wrap(Wrap(A)))
    \\    up = |a| Wrap.W(Wrap.W(Wrap.W(a)))
    \\}
    \\Stop := [S].{
    \\    go : Stop -> U64
    \\    go = |_| 7
    \\}
    \\Wrap(a) := [W(a)].{
    \\    next = |Wrap.W(x)| x.up()
    \\    up = |_| Stop.S
    \\    go = |Wrap.W(x)| x.next().go()
    \\}
    \\R := [R].{
    \\    small = |_, x| x.go()
    \\    big = |_, y| y.go()
    \\
    ++ "    both = |r, x, y| " ++ both ++
        \\
        \\}
        \\result = R.R.both(Wrap.W(A.A), Wrap.W(Wrap.W(A.A)))
    ;
}

test "a growing chain is rejected whatever other call reaches its states first" {
    inline for (.{
        "(r.small(x), y)",
        "(r.small(x), r.big(y))",
        "(r.big(y), r.small(x))",
        "[0.U64, r.small(x), r.big(y)]",
        "[0.U64, r.big(y), r.small(x)]",
    }) |both| {
        var env = try TestEnv.init("Test", growingChainSource(both));
        defer env.deinit();
        try env.assertOneTypeError("Recursive Dispatch");
    }
}

test "states a growing chain passes through check on their own" {
    var env = try TestEnv.init("Test", growingChainSource("(x, r.big(y))"));
    defer env.deinit();
    try env.assertNoErrors();
}

/// The method targets checking selects for `method_count` unannotated
/// methods that each call every other one with the result of a method call,
/// whose type is known only once that call's own method is.
fn selectionsThroughCallResults(method_count: usize) TestEnv.TestEnvError!usize {
    var source = std.Io.Writer.Allocating.init(std.testing.allocator);
    defer source.deinit();
    const w = &source.writer;
    try w.writeAll("N := [N(U64)].{\n    pred = |N.N(n)| N.N(n - 1)\n    is_zero = |N.N(n)| n == 0\n}\nT := [T].{\n");
    for (0..method_count) |method| {
        try w.print("    m{d} = |t, n| if n.is_zero() 0 else ", .{method});
        var separator: []const u8 = "";
        for (0..method_count) |callee| {
            if (callee == method) continue;
            try w.print("{s}t.m{d}(n.pred())", .{ separator, callee });
            separator = " + ";
        }
        try w.writeAll("\n");
    }
    try w.writeAll("}\n\nresult : U64\nresult = T.T.m0(N.N(2))\n");

    var env = try TestEnv.initOpen("Test", source.written());
    defer env.deinit();
    try env.assertNoErrors();
    return env.checker.dispatch_target_instantiations.items.len;
}

test "unannotated methods that pass on call results select targets in proportion to their calls" {
    const small = try selectionsThroughCallResults(3);
    const large = try selectionsThroughCallResults(6);
    // Six methods make five times the calls of three.
    try std.testing.expect(large <= 10 * small);
}

/// How many targets checking selects for the method `name` in `source`.
fn selectionsOf(source: []const u8, name: []const u8) TestEnv.TestEnvError!usize {
    var env = try TestEnv.initOpen("Test", source);
    defer env.deinit();
    try env.assertNoErrors();
    var count: usize = 0;
    for (env.checker.dispatch_target_instantiations.items) |edge| {
        if (std.mem.eql(u8, env.checker.cir.getIdent(edge.method_name), name)) count += 1;
    }
    return count;
}

test "every encoder of a nested list whose element literal is undecided selects its target" {
    const annotated = try selectionsOf(
        \\nested : List(List(List(Str)))
        \\nested = [[["deep"]]]
        \\result = Json.to_str(nested)
    , "encoder_for");
    const undecided = try selectionsOf(
        \\result = Json.to_str([[["deep"]]])
    , "encoder_for");
    // One for each of the three lists.
    try std.testing.expect(annotated >= 3);
    try std.testing.expectEqual(annotated, undecided);
}

/// Two unannotated methods reach `make` with a list whose element type is
/// unknown, and `make` decides that its result takes a list of `Owner`s, whose
/// `tags` a record literal may omit.
fn twoPathsSource(comptime body: []const u8) []const u8 {
    return
    \\Owner := { name : Str, tags : List(Str) ?? [] }
    \\T := [T].{
    \\    inner : T, List(i) -> (List(Owner) -> U64)
    \\    inner = |_, _| |o| o.len()
    \\    make = |t, xs| t.inner(xs)
    \\    left = |t, x| t.make(x)
    \\    right = |t, y| t.make(y)
    \\    two = |t, x, y| { p: t.left(x), q: t.right(y) }
    \\    ins : T, List(Owner) -> U64
    \\    ins = |_, o| o.len()
    \\    add = |t, o| t.ins(o)
    \\    first = |t, a| t.add(a)
    \\    second = |t, b| t.add(b)
    \\    sum = |t, a, b| t.first(a) + t.second(b)
    \\}
    \\total = |t, a, b| t.sum(a, b)
    \\
    ++ body;
}

test "code after a call sees the types each of two paths to one method gives its result" {
    inline for (.{ "p", "q" }) |field| {
        var env = try TestEnv.init("Test", twoPathsSource("result = {\n    r = T.T.two([], [])\n    f = r." ++ field ++
            "\n    f([{ name: \"Ada\" }]) + f([{ name: \"Bob\" }])\n}\n"));
        defer env.deinit();
        try env.assertNoErrors();
    }
}

test "code after a call cannot omit a field from an existing value on either of two paths to one method" {
    inline for (.{ "p", "q" }) |field| {
        var env = try TestEnv.init("Test", twoPathsSource("result = {\n    r = T.T.two([], [])\n    rows = [{ name: \"Ada\" }]\n    (r." ++ field ++ ")(rows)\n}\n"));
        defer env.deinit();
        try env.assertOneTypeError("Type Mismatch");
    }
}

test "each argument of a call sees the types an earlier one gave it on two paths to one method" {
    var env = try TestEnv.init("Test", twoPathsSource("result = total(T.T, [{ name: \"Ada\" }], [{ name: \"Bob\" }])\n"));
    defer env.deinit();
    try env.assertNoErrors();
}

test "each of two paths to one method lifts its own inferred row into its own nominal type" {
    var env = try TestEnv.init("Test",
        \\Paint := [Red, Blue]
        \\Light := [Red, Blue]
        \\code = |c| match c {
        \\    Red => 1.U64
        \\    Blue => 2.U64
        \\}
        \\T := [T].{
        \\    tick = |_, n| n
        \\    describe = |t, c| t.tick(code(c))
        \\    first = |t, c| code(c) + t.describe(c)
        \\    second = |t, c| code(c) + t.describe(c)
        \\    both = |t| { p: |c| t.first(c), q: |c| t.second(c) }
        \\}
        \\paint : Paint
        \\paint = Red
        \\light : Light
        \\light = Blue
        \\result = {
        \\    r = T.T.both()
        \\    (r.p)(paint) + (r.q)(light)
        \\}
        \\
    );
    defer env.deinit();
    try env.assertNoErrors();
}

test "a method closes on an ancestor whose types were solved after it was selected" {
    // `m1` is selected for a list whose element type `leaf` decides only
    // later, and `m0` then needs `m1` for that very list.
    var env = try TestEnv.init("Test",
        \\Owner := { name : Str }
        \\T := [T].{
        \\    leaf : T, List(Owner) -> U64
        \\    leaf = |_, o| o.len()
        \\    m0 = |t, x| if x.is_empty() t.leaf(x) else t.m1(x)
        \\    m1 = |t, x| if x.is_empty() t.leaf(x) else t.m0([])
        \\}
        \\result = T.T.m1([])
        \\
    );
    defer env.deinit();
    try env.assertNoErrors();
}

/// `growingChainSource` in a type module that exposes the use.
fn exposedGrowingChainSource(comptime both: []const u8) []const u8 {
    return
    \\A := [A].{
    \\    next : A -> Wrap(Wrap(A))
    \\    next = |a| Wrap.W(Wrap.W(a))
    \\    up : A -> Wrap(Wrap(Wrap(A)))
    \\    up = |a| Wrap.W(Wrap.W(Wrap.W(a)))
    \\    result = R.R.both(Wrap.W(A.A), Wrap.W(Wrap.W(A.A)))
    \\}
    \\Stop := [S].{
    \\    go : Stop -> U64
    \\    go = |_| 7
    \\}
    \\Wrap(a) := [W(a)].{
    \\    next = |Wrap.W(x)| x.up()
    \\    up = |_| Stop.S
    \\    go = |Wrap.W(x)| x.next().go()
    \\}
    \\R := [R].{
    \\    small = |_, x| x.go()
    \\    big = |_, y| y.go()
    \\
    ++ "    both = |r, x, y| " ++ both ++
        \\
        \\}
    ;
}

test "a module whose methods a late recursion judgment rejects publishes when checking ends" {
    // With the calls' results known to be `U64`, the chain from `small` joins
    // the one from `big` when that comes first, so nothing is wrong until the
    // end of inference judges the chain through the state they share.
    inline for (.{
        .{ "[0.U64, r.big(y), r.small(x)]", false },
        .{ "[0.U64, r.small(x), r.big(y)]", false },
        .{ "(x, [0.U64, r.big(y)])", true },
    }) |case| {
        var env = try TestEnv.init("A", exposedGrowingChainSource(case[0]));
        defer env.deinit();
        try std.testing.expectEqual(case[1], env.published_early);
        if (case[1]) try env.assertNoErrors() else try env.assertOneTypeError("Recursive Dispatch");
    }
}
