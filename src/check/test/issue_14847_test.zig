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

/// What the methods of one layer return, and so what a call to the next
/// layer has to wait for before its result's type is known.
const LayerResult = enum {
    /// A string literal in every method.
    literal,
    /// A `Str` that only the last layer's methods name.
    last_layer,
    /// A string literal that only the last layer's methods hold.
    last_layer_literal,
    /// A `U64`, which each call converts to a `Str`.
    converted,
    /// A list whose element type each call shares with its result.
    list,
    /// A list whose element type nothing ever decides.
    undecided_list,
};

/// The method targets checking selects for `depth` layers of two unannotated
/// methods that each use both calls to the next layer only as receivers and
/// arguments of further calls, so each call's result type is a new unknown.
fn receiverLayerSelections(depth: usize, result: LayerResult) TestEnv.TestEnvError!usize {
    var source = std.Io.Writer.Allocating.init(std.testing.allocator);
    defer source.deinit();
    const w = &source.writer;
    try w.writeAll("T := [T].{\n    s : T -> Str\n    s = |_| \"x\"\n");
    for (0..depth) |layer| {
        for ("ab") |side| {
            const next = layer + 1;
            if (next == depth) {
                try w.print("    {c}{d} = {s}\n", .{ side, layer, switch (result) {
                    .literal, .last_layer_literal => "|_, _| \"z\"",
                    .last_layer => "|t, _| t.s()",
                    .converted => "|_, n| n",
                    .list, .undecided_list => "|_, _| []",
                } });
                continue;
            }
            try w.print("    {c}{d} = |t, n| ", .{ side, layer });
            switch (result) {
                .literal => try w.print("if n == 0 \"x\" else t.a{d}(n - 1).concat(t.b{d}(n - 1))\n", .{ next, next }),
                .last_layer, .last_layer_literal => try w.print("t.a{d}(n - 1).concat(t.b{d}(n - 1))\n", .{ next, next }),
                .converted => try w.print("t.a{d}(n).to_str().concat(t.b{d}(n).to_str()).count_utf8_bytes()\n", .{ next, next }),
                .list => try w.print("if n == 0 [] else t.a{d}(n - 1).concat(t.b{d}(n - 1))\n", .{ next, next }),
                .undecided_list => try w.print("if t.a{d}(n - 1).len() == t.b{d}(n - 1).len() [] else []\n", .{ next, next }),
            }
        }
    }
    try w.writeAll("}\n\n");
    try w.writeAll(switch (result) {
        .literal, .last_layer, .last_layer_literal => "result : Str\nresult = T.T.a0(2)\n",
        .converted => "result : U64\nresult = T.T.a0(2.U64)\n",
        .list => "result : List(Str)\nresult = T.T.a0(2)\n",
        .undecided_list => "result : U64\nresult = T.T.a0(2).len()\n",
    });

    var env = try TestEnv.initOpen("Test", source.written());
    defer env.deinit();
    try env.assertNoErrors();
    return env.checker.dispatch_target_instantiations.items.len;
}

test "calls whose results are only receivers select targets in proportion to the calls" {
    for (std.enums.values(LayerResult)) |result| {
        const shallow = try receiverLayerSelections(6, result);
        const deep = try receiverLayerSelections(12, result);
        // Twice the layers make a little over twice the calls: the first and
        // the last layer make fewer than the others.
        if (deep > 3 * shallow) std.debug.print("{t}: 6 layers select {d}, 12 layers {d}\n", .{ result, shallow, deep });
        try std.testing.expect(deep <= 3 * shallow);
    }
}

/// The method targets checking selects, and the errors it reports, for
/// `method_count` unannotated methods that each call every other one and use
/// each result only as a receiver or an argument, which no selection decides.
fn undeterminedCliqueWork(method_count: usize) TestEnv.TestEnvError!struct { selections: usize, problems: usize } {
    var source = std.Io.Writer.Allocating.init(std.testing.allocator);
    defer source.deinit();
    const w = &source.writer;
    try w.writeAll("T := [T].{\n");
    for (0..method_count) |method| {
        try w.print("    m{d} = |t, n| if n == 0 \"x\" else ", .{method});
        var open: usize = 0;
        for (0..method_count) |callee| {
            if (callee == method) continue;
            if (open != 0) try w.writeAll(".concat(");
            try w.print("t.m{d}(n - 1)", .{callee});
            open += 1;
        }
        try w.splatByteAll(')', open - 1);
        try w.writeAll("\n");
    }
    try w.writeAll("}\n\nresult : Str\nresult = T.T.m0(2)\n");

    var env = try TestEnv.initOpen("Test", source.written());
    defer env.deinit();
    for (env.checker.problems.problems.items) |problem| {
        try std.testing.expect(problem == .static_dispatch and problem.static_dispatch == .recursive_dispatch);
    }
    return .{ .selections = env.checker.dispatch_target_instantiations.items.len, .problems = env.checker.problems.len() };
}

test "methods that call each other with undetermined results are rejected in work proportional to their calls" {
    const small = try undeterminedCliqueWork(3);
    const large = try undeterminedCliqueWork(4);
    try std.testing.expect(small.problems > 0 and large.problems > 0);
    // Four methods make twice the calls of three, and each call is one error
    // at most.
    if (large.selections > 6 * small.selections or large.problems > 12) {
        std.debug.print("3 methods: {any}; 4 methods: {any}\n", .{ small, large });
    }
    try std.testing.expect(large.selections <= 6 * small.selections);
    try std.testing.expect(large.problems <= 12);
}

/// Layers of two unannotated methods that each call both methods of the next
/// layer, and one use of the first layer.
const LayeredProgram = struct {
    name: []const u8,
    /// A method of every layer but the last, `@` standing for the next layer's
    /// number, and one of the last layer.
    method: []const u8,
    last_method: []const u8,
    use: []const u8,

    /// The method targets checking selects with `depth` layers.
    fn selections(self: LayeredProgram, depth: usize) TestEnv.TestEnvError!usize {
        var source = std.Io.Writer.Allocating.init(std.testing.allocator);
        defer source.deinit();
        const w = &source.writer;
        try w.writeAll("T := [T].{\n");
        for (0..depth) |layer| {
            for ("ab") |side| {
                try w.print("    {c}{d} = ", .{ side, layer });
                if (layer + 1 == depth) {
                    try w.writeAll(self.last_method);
                } else {
                    var parts = std.mem.splitScalar(u8, self.method, '@');
                    try w.writeAll(parts.first());
                    while (parts.next()) |part| try w.print("{d}{s}", .{ layer + 1, part });
                }
                try w.writeAll("\n");
            }
        }
        try w.print("}}\n\n{s}\n", .{self.use});

        var env = try TestEnv.initOpen("Test", source.written());
        defer env.deinit();
        try env.assertNoErrors();
        return env.checker.dispatch_target_instantiations.items.len;
    }
};

test "a use of layered methods does not select targets for every path, whatever is still undecided" {
    const programs = [_]LayeredProgram{
        .{
            .name = "a requirement on a generalized argument",
            .method = "|t, n| t.a@(n).concat(t.b@(n))",
            .last_method = "|_, n| n",
            .use = "f = |n| T.T.a0(n)\nresult = f(\"a\")\nresult2 = f([1.U8])",
        },
        .{
            .name = "a requirement on the argument of an enclosing function",
            .method = "|t, n| t.a@(n).concat(t.b@(n))",
            .last_method = "|_, n| n",
            .use = "f = |n| {\n    g = |_| T.T.a0(n)\n    g(1.U64)\n}\nresult = f(\"a\")",
        },
        .{
            .name = "the types of two strings",
            .method = "|t, n, m| t.a@(m, n.concat(m)).concat(t.b@(n, m))",
            .last_method = "|_, n, m| n.concat(m)",
            .use = "result = T.T.a0(\"a\", \"b\")",
        },
        .{
            .name = "the element type of an empty list",
            .method = "|t, n| if t.a@(n - 1).len() == t.b@(n - 1).len() [] else []",
            .last_method = "|_, _| []",
            .use = "result = T.T.a0(2)",
        },
        .{
            .name = "the type of a list's number literals",
            .method = "|t, n| if t.a@(n - 1).len() == t.b@(n - 1).len() [1] else [2]",
            .last_method = "|_, _| [7]",
            .use = "result : U64\nresult = T.T.a0(2).len()",
        },
        .{
            .name = "the type of a string result that an enclosing function decides",
            .method = "|t, n| if n == 0 \"x\" else t.a@(n - 1).concat(t.b@(n - 1))",
            .last_method = "|_, _| \"z\"",
            .use = "f = |_| {\n    x = T.T.a0(2)\n    x\n}\nresult = f(1.U64)",
        },
        .{
            .name = "the tags of a result",
            .method = "|t, n| if t.a@(n) == t.b@(n) Red else Blue",
            .last_method = "|_, _| Red",
            .use = "result = T.T.a0(2)",
        },
        .{
            .name = "the kinds of a result's fields",
            .method = "|t, n| if t.a@(n).x == t.b@(n).x { x: \"p\" } else { x: \"q\" }",
            .last_method = "|_, _| { x: \"z\" }",
            .use = "result = T.T.a0(2)",
        },
        .{
            .name = "the effect of a returned function",
            .method = "|t, n| |x| (t.a@(n))((t.b@(n))(x))",
            .last_method = "|_, _| |x| x",
            .use = "result = (T.T.a0(2))(\"a\")",
        },
    };
    for (programs) |program| {
        const counts = [_]usize{ try program.selections(7), try program.selections(10), try program.selections(13) };
        // Paths double with each layer, so selecting for each path would add
        // eight times as many targets for the last three layers as for the
        // three before. The calls of each layer add at most a few for every
        // layer above it.
        if (counts[2] - counts[1] <= 2 * (counts[1] - counts[0])) continue;
        std.debug.print("{s}: 7, 10 and 13 layers select {any} targets\n", .{ program.name, counts });
        return error.TestUnexpectedResult;
    }
}

test "postponing a repeated method call changes neither what checks nor what is rejected" {
    const Program = struct { name: []const u8, problems: usize, source: []const u8 };
    const programs = [_]Program{
        .{
            .name = "a literal argument of a method that a postponed call also requires",
            .problems = 0,
            .source =
            \\T := [T].{
            \\    top = |t, r1, r2, n| t.a(r1, n).concat(t.a(r2, n))
            \\    a = |_, r, n| r.foo(n)
            \\}
            \\Q := [Q].{
            \\    foo : Q, U64 -> Str
            \\    foo = |_, n| n.to_str()
            \\}
            \\f = |r1, r2| {
            \\    a = T.T.top(r1, r2, 3.U64)
            \\    b = r2.foo(1)
            \\    a.concat(b)
            \\}
            \\result = f(Q.Q, Q.Q)
            ,
        },
        .{
            .name = "the same with the calls inside an inner function",
            .problems = 0,
            .source =
            \\T := [T].{
            \\    top = |t, r1, r2, n| t.a(r1, n).concat(t.a(r2, n))
            \\    a = |_, r, n| r.foo(n)
            \\}
            \\Q := [Q].{
            \\    foo : Q, U64 -> Str
            \\    foo = |_, n| n.to_str()
            \\}
            \\f = |r1, r2| {
            \\    g = |_| T.T.top(r1, r2, 3.U64)
            \\    b = r2.foo(1)
            \\    g({}).concat(b)
            \\}
            \\result = f(Q.Q, Q.Q)
            ,
        },
        .{
            .name = "two results of one method on an enclosing function's argument keep their own types",
            .problems = 0,
            .source =
            \\T := [T].{
            \\    a = |t, n| (t.b(n), t.c(n))
            \\    b = |t, n| t.d(n)
            \\    c = |t, n| t.d(n)
            \\    d = |_, n| n.foo()
            \\}
            \\V := [V].{
            \\    foo : V -> List(_a)
            \\    foo = |_| []
            \\}
            \\f = |n| {
            \\    g = |_| T.T.a(n)
            \\    p = g(1.U64)
            \\    _q = V.foo(n)
            \\    (p.0.append(1.U8), p.1.append("s"))
            \\}
            \\result = f(V.V)
            ,
        },
        .{
            .name = "uses of an inner function share what an enclosing argument already decided",
            .problems = 2,
            .source =
            \\T := [T].{
            \\    a = |t, n| (t.b(n), t.c(n))
            \\    b = |t, n| t.d(n)
            \\    c = |t, n| t.d(n)
            \\    d = |_, n| n.foo()
            \\}
            \\V := [V].{
            \\    foo : V -> List(_a)
            \\    foo = |_| []
            \\}
            \\f = |n| {
            \\    g = |_| T.T.a(n)
            \\    _q = V.foo(n)
            \\    p = g(1.U64)
            \\    r = g("x")
            \\    (p.0.append(1.U8), p.1.append("s"), r.0.append("s"), r.1.append(1.U8))
            \\}
            \\result = f(V.V)
            ,
        },
        .{
            .name = "each use of an inner function has its own argument type",
            .problems = 0,
            .source =
            \\T := [T].{
            \\    a = |t, n, m| (t.b(n, m), t.c(n, m))
            \\    b = |t, n, m| t.d(n, m)
            \\    c = |t, n, m| t.d(n, m)
            \\    d = |_, n, m| n.foo(m)
            \\}
            \\V := [V].{
            \\    foo : V, m -> List(m)
            \\    foo = |_, m| [m]
            \\}
            \\f = |n| {
            \\    g = |m| T.T.a(n, m)
            \\    _q = V.foo(n, 1.U8)
            \\    p = g(1.U64)
            \\    r = g("x")
            \\    (p.0.append(2.U64), p.1, r.0.append("s"), r.1)
            \\}
            \\result = f(V.V)
            ,
        },
        .{
            .name = "a missing method on the result of a postponed call",
            .problems = 1,
            .source =
            \\T := [T].{
            \\    a = |t, n, m| (t.b(n, m), t.c(n, m))
            \\    b = |t, n, m| t.d(n, m)
            \\    c = |t, n, m| t.d(n, m)
            \\    d = |_, n, m| n.foo(m).bar()
            \\}
            \\f = |n| {
            \\    g = |m| T.T.a(n, m)
            \\    g("x")
            \\}
            \\V := [V].{
            \\    foo = |_, m| m
            \\}
            \\result = f(V.V)
            ,
        },
        .{
            .name = "two functions one method returns",
            .problems = 0,
            .source =
            \\T := [T].{
            \\    a = |t, n| (t.b(n), t.c(n))
            \\    b = |t, n| t.d(n)
            \\    c = |t, n| t.d(n)
            \\    d = |_, n| |x| n(x)
            \\}
            \\run! = |f!, x| f!(x)
            \\one = |f, x| f(x)
            \\f = |g| {
            \\    p = T.T.a(g)
            \\    (one(p.0, "a"), one(p.1, "b"))
            \\}
            \\result = f(|s| s)
            ,
        },
        .{
            .name = "a constant whose type another constant decides",
            .problems = 0,
            .source =
            \\T := [T].{
            \\    a = |t, n| (t.b(n), t.c(n))
            \\    b = |t, n| t.d(n)
            \\    c = |t, n| t.d(n)
            \\    d = |_, n| n.concat(n)
            \\}
            \\weak = T.T.a("s")
            \\next = T.T.a(weak.0)
            \\use : Str
            \\use = next.1
            ,
        },
        .{
            .name = "a number constant that a later definition decides",
            .problems = 0,
            .source =
            \\T := [T].{
            \\    a = |t, n| (t.b(n), t.c(n))
            \\    b = |t, n| t.d(n)
            \\    c = |t, n| t.d(n)
            \\    d = |_, n| n + 1
            \\}
            \\weak = T.T.a(2)
            \\use : U8
            \\use = weak.0
            \\other : U8
            \\other = weak.1
            ,
        },
        .{
            .name = "a constant that nothing but the end of checking decides",
            .problems = 0,
            .source =
            \\T := [T].{
            \\    a0 = |t, n| { x: t.a1(n).x, y: t.b1(n).y }
            \\    a1 = |t, n| { x: t.a2(n).x, y: t.b2(n).y }
            \\    b1 = |t, n| { x: t.a2(n).x, y: t.b2(n).y }
            \\    a2 = |t, n| { x: t.a3(n).x, y: t.b3(n).y }
            \\    b2 = |t, n| { x: t.b3(n).x, y: t.a3(n).y }
            \\    a3 = |_, n| { x: 1, y: n }
            \\    b3 = |_, n| { x: n, y: [] }
            \\}
            \\result = T.T.a0("q")
            ,
        },
        .{
            .name = "a number constant that later definitions decide differently",
            .problems = 1,
            .source =
            \\T := [T].{
            \\    a = |t, n| (t.b(n), t.c(n))
            \\    b = |t, n| t.d(n)
            \\    c = |t, n| t.d(n)
            \\    d = |_, n| n + 1
            \\}
            \\weak = T.T.a(2)
            \\use : U8
            \\use = weak.0
            \\other : Str
            \\other = weak.1
            ,
        },
        .{
            .name = "a constant that every use gives its own type",
            .problems = 0,
            .source =
            \\T := [T].{
            \\    a = |t, n| (t.b(n), t.c(n))
            \\    b = |t, n| t.d(n)
            \\    c = |t, n| t.d(n)
            \\    d = |_, _| []
            \\}
            \\poly = T.T.a(2)
            \\use = poly.0.append(1.U8)
            \\other = poly.0.append("s")
            \\third = poly.1.append("s")
            \\fourth = poly.1.append(1.U64)
            ,
        },
    };
    for (programs) |program| {
        var env = try TestEnv.initOpen("Test", program.source);
        defer env.deinit();
        if (env.checker.problems.len() == program.problems) continue;
        std.debug.print("{s}: {d} problems\n", .{ program.name, env.checker.problems.len() });
        return error.TestUnexpectedResult;
    }
}

test "a repeated method call whose result repeats an error tag is judged without its type being settled" {
    // Each `?` lets the errors of the call it follows into a row that already
    // names `Serve`, and the mismatched argument leaves `m2`'s repeated state
    // undecided until the end of inference.
    var env = try TestEnv.init("Test",
        \\T := [T].{
        \\    leaf : T, List(i) -> Try(U64, [Bad])
        \\    leaf = |_, _| Ok(3)
        \\    m0 = |t, x| {
        \\        v = t.leaf(x)?
        \\        if v == 9 Err(Serve) else Ok(v)
        \\    }
        \\    m1 = |t, x| {
        \\        v = t.m0(x)?
        \\        if v == 9 Err(Serve) else Ok(v)
        \\    }
        \\    m2 = |t, x| if x.is_empty() t.m1(x) else if x.len() == 1 t.m2(x.drop_first(1)) else t.m2(x)
        \\    two = |t, x, y| { p: t.m2(x), s: t.m2(y) }
        \\}
        \\
        \\pair = |t, x, y| t.two(x, y)
        \\
        \\use = |_| {
        \\    _ = pair(T.T, [{ name: "Ada", tags: [] }], [[]])
        \\    {}
        \\}
    );
    defer env.deinit();
    try env.assertOneTypeError("Type Mismatch");
}
