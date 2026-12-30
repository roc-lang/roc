//! A derived `is_eq` or `to_hash` resolves every component of its type at the
//! type's own arguments, exactly as a direct comparison of that component
//! would, whichever nominal backings the component sits inside.

const std = @import("std");
const TestEnv = @import("./TestEnv.zig");

const testing = std.testing;

fn expectNoErrors(source: []const u8) TestEnv.TestEnvError!void {
    var env = try TestEnv.init("Test", source);
    defer env.deinit();
    try env.assertNoErrors();
}

fn expectOneError(source: []const u8, title: []const u8) TestEnv.TestEnvError!void {
    var env = try TestEnv.init("Test", source);
    defer env.deinit();
    try env.assertOneTypeError(title);
}

test "derived is_eq rejects a component whose is_eq has the wrong type" {
    try expectOneError(
        \\Inner := { s : Str }.{
        \\    is_eq : List(Str), List(Str) -> Bool
        \\    is_eq = |a, b| a == b
        \\}
        \\
        \\Outer := { inner : Inner }.{
        \\    is_eq : _
        \\}
        \\
        \\same : Outer -> Bool
        \\same = |x| x == x
    , "Type Mismatch");
}

test "derived to_hash rejects a component whose to_hash has the wrong type" {
    var env = try TestEnv.init("Test",
        \\Inner := { s : Str }.{
        \\    is_eq : _
        \\    to_hash : List(Str), Hasher -> Hasher
        \\    to_hash = |_, hasher| hasher
        \\}
        \\
        \\Outer := { inner : Inner }.{
        \\    is_eq : _
        \\    to_hash : _
        \\}
        \\
        \\hash = |x, hasher| Outer.to_hash(x, hasher)
        \\
        \\use : Outer, Hasher -> Hasher
        \\use = |x, hasher| x.to_hash(hasher)
    );
    defer env.deinit();
    try testing.expect(try env.typeProblemCount() > 0);
}

test "derived is_eq checks a component method's where clause at the type's argument" {
    const types =
        \\Plain := [Plain(U64)]
        \\
        \\Maybe(a) := [None, Some(a)].{
        \\    is_eq : Maybe(a), Maybe(a) -> Bool where [a.is_eq : a, a -> Bool]
        \\    is_eq = |l, r| match (l, r) {
        \\        (Some(v), Some(w)) => v == w
        \\        (None, None) => True
        \\        _ => False
        \\    }
        \\}
        \\
        \\Holder(a) := { value : Maybe(a) }.{
        \\    is_eq : _
        \\}
        \\
        \\Closed := { value : Maybe(Plain) }.{
        \\    is_eq : _
        \\}
        \\
        \\
    ;
    try expectNoErrors(types ++
        \\same : Holder(Str) -> Bool
        \\same = |x| x == x
    );
    try expectOneError(types ++
        \\same : Closed -> Bool
        \\same = |x| x == x
    , "Missing Method");
}

test "derived is_eq reaches a component through nested derived backings" {
    const types =
        \\Inner(a) := { items : List(a) }.{
        \\    is_eq : _
        \\}
        \\
        \\Middle(b) := [Empty, Full(Inner(b))].{
        \\    is_eq : _
        \\}
        \\
        \\Bad := { middle : Middle(U64), items : Middle(List(Box(U64))) }.{
        \\    is_eq : _
        \\}
        \\
        \\Good := { middle : Middle(U64), items : Middle(List(Str)) }.{
        \\    is_eq : _
        \\}
        \\
        \\
    ;
    try expectNoErrors(types ++
        \\same : Good -> Bool
        \\same = |x| x == x
    );
    var env = try TestEnv.init("Test", types ++
        \\same : Bad -> Bool
        \\same = |x| x == x
    );
    defer env.deinit();
    try testing.expectEqual(1, try env.typeProblemCount());
}

test "every comparison of a type with an incomparable component is rejected" {
    var env = try TestEnv.init("Test",
        \\Handlers := { handlers : List(U64 -> U64) }.{
        \\    is_eq : _
        \\}
        \\
        \\first : Handlers -> Bool
        \\first = |x| x == x
        \\
        \\second : Handlers, Handlers -> Bool
        \\second = |x, y| x == y
    );
    defer env.deinit();
    try testing.expect(try env.typeProblemCount() >= 1);
    // Neither comparison is lowered, whether or not its report is a repeat.
    for ([_][]const u8{ "first", "second" }) |name| {
        const store = &env.module_env.store;
        const lambda = store.getExpr(try env.defExpr(name));
        try testing.expect(store.getExpr(lambda.e_lambda.body) == .e_runtime_error);
    }
}

test "derived is_eq in a generic function requires is_eq of its type variable" {
    const types =
        \\Items(a) := { items : List(a) }.{
        \\    is_eq : _
        \\}
        \\
        \\
    ;
    try expectNoErrors(types ++
        \\same : Items(a), Items(a) -> Bool where [a.is_eq : a, a -> Bool]
        \\same = |x, y| x == y
    );
    var env = try TestEnv.init("Test", types ++
        \\same : Items(a), Items(a) -> Bool
        \\same = |x, y| x == y
    );
    defer env.deinit();
    try testing.expectEqual(1, try env.typeProblemCount());
}

test "derived methods of recursive types close through List" {
    try expectNoErrors(
        \\Tree(a) := [Leaf, Node(a, List(Tree(a)))].{
        \\    is_eq : _
        \\    to_hash : _
        \\}
        \\
        \\Expr := [Num(U64), Block(List(Stmt))].{
        \\    is_eq : _
        \\    to_hash : _
        \\}
        \\
        \\Stmt := [Run(Expr), Let(Str, List(Expr))].{
        \\    is_eq : _
        \\    to_hash : _
        \\}
        \\
        \\same_tree : Tree(Str) -> Bool
        \\same_tree = |x| x == x
        \\
        \\same_generic : Tree(a) -> Bool where [a.is_eq : a, a -> Bool]
        \\same_generic = |x| x == x
        \\
        \\same_expr : Expr -> Bool
        \\same_expr = |x| x == x
        \\
        \\hash_expr : Expr, Hasher -> Hasher
        \\hash_expr = |x, hasher| x.to_hash(hasher)
    );
}

test "a recursive type with an incomparable component is rejected once" {
    var env = try TestEnv.init("Test",
        \\Expr := [Num(U64), Block(List(Stmt))].{
        \\    is_eq : _
        \\}
        \\
        \\Stmt := [Run(Expr), Callbacks(List(U64 -> U64))].{
        \\    is_eq : _
        \\}
        \\
        \\same : Expr -> Bool
        \\same = |x| x == x
    );
    defer env.deinit();
    try env.assertOneTypeError("Type Does Not Support Equality");
}

/// How many component relations checking `env` dispatched.
fn componentDispatches(env: *const TestEnv) usize {
    var count: usize = 0;
    for (env.checker.component_derivations.items) |derivation| {
        if (derivation.kind == .dispatch) count += 1;
    }
    return count;
}

test "a comparison derives each mutually recursive type's components once" {
    // Every type holds a list of every other, so a walk that only stops at
    // its own ancestors visits every path through the types.
    const counts = [_]usize{ 4, 8, 16 };
    var derived: [counts.len]usize = undefined;
    for (counts, &derived) |count, *out| {
        var source: std.ArrayList(u8) = .empty;
        defer source.deinit(testing.allocator);
        for (0..count) |i| {
            try source.print(testing.allocator, "T{d} := {{ ", .{i});
            for (1..4) |step| try source.print(testing.allocator, "f{d} : List(T{d}), ", .{ step, (i + step) % count });
            try source.appendSlice(testing.allocator, "}.{\n    is_eq : _\n}\n\n");
        }
        try source.appendSlice(testing.allocator, "same : T0 -> Bool\nsame = |x| x == x\n");
        var env = try TestEnv.init("Test", source.items);
        defer env.deinit();
        try env.assertNoErrors();
        out.* = componentDispatches(&env);
    }
    for (counts, derived) |count, components| try testing.expectEqual(3 * count, components);
}

/// How many component relations checking `types` with `count` comparisons,
/// each in its own function, dispatches.
fn componentsDerived(types: []const u8, comparison_type: []const u8, count: usize) TestEnv.TestEnvError!usize {
    var source: std.ArrayList(u8) = .empty;
    defer source.deinit(testing.allocator);
    try source.appendSlice(testing.allocator, types);
    for (0..count) |i| {
        try source.print(testing.allocator, "\nsame{d} : {s} -> Bool\nsame{d} = |x| x == x\n", .{ i, comparison_type, i });
    }
    var env = try TestEnv.init("Test", source.items);
    defer env.deinit();
    try env.assertNoErrors();
    return componentDispatches(&env);
}

test "comparisons of a type whose components are known to succeed derive them once" {
    const types =
        \\Expr(a) := [Leaf(a), Block(List(Stmt(a)))].{
        \\    is_eq : _
        \\}
        \\
        \\Stmt(a) := [Run(Expr(a)), Names(List(a))].{
        \\    is_eq : _
        \\}
        \\
    ;
    const once = try componentsDerived(types, "Expr(Str)", 1);
    try testing.expect(once > 0);
    try testing.expectEqual(once, try componentsDerived(types, "Expr(Str)", 5));
    try testing.expectEqual(once, try componentsDerived(types, "{ expr : Expr(Str), name : Str }", 5));
}

test "each comparison that selects a method of this module derives its components" {
    const types =
        \\Id := { raw : U64 }.{
        \\    is_eq : Id, Id -> Bool
        \\    is_eq = |a, b| a.raw == b.raw
        \\}
        \\
        \\User := { ids : List(Id) }.{
        \\    is_eq : _
        \\}
        \\
    ;
    const once = try componentsDerived(types, "User", 1);
    try testing.expect(once > 0);
    try testing.expectEqual(3 * once, try componentsDerived(types, "User", 3));
}

test "each comparison that selects an imported method with requirements derives its components" {
    var shown = try TestEnv.init("Shown",
        \\Shown(a) := [S(a)].{
        \\    is_eq = |Shown.S(x), Shown.S(y)| x.to_str() == y.to_str()
        \\}
    );
    defer shown.deinit();
    try shown.assertNoErrors();

    var counts: [2]usize = undefined;
    for ([_][]const u8{
        "",
        \\
        \\again : Holder -> Bool
        \\again = |x| x == x
        ,
    }, &counts) |second, *count| {
        const source = try std.mem.concat(testing.allocator, u8, &.{
            \\import Shown
            \\
            \\Holder := { shown : List(Shown(U8)) }.{
            \\    is_eq : _
            \\}
            \\
            \\same : Holder -> Bool
            \\same = |x| x == x
            \\
            ,
            second,
        });
        defer testing.allocator.free(source);
        var env = try TestEnv.initWithImport("Test", source, "Shown", &shown);
        defer env.deinit();
        try env.assertNoErrors();
        count.* = componentDispatches(&env);
    }
    try testing.expect(counts[0] > 0);
    try testing.expectEqual(2 * counts[0], counts[1]);
}

test "a comparison closes over applications whose arguments change once" {
    try expectNoErrors(
        \\Turn(a) := [More(List(a), Turn(List(U8))), End].{
        \\    is_eq : _
        \\}
        \\
        \\same : Turn(Str) -> Bool
        \\same = |x| x == x
    );
}

test "a comparison is rejected after another comparison of its components succeeds" {
    var env = try TestEnv.init("Test",
        \\Fine := { names : List(Str) }.{
        \\    is_eq : _
        \\}
        \\
        \\Holder(a) := { fine : Fine, values : List(a) }.{
        \\    is_eq : _
        \\}
        \\
        \\Plain := [Plain]
        \\
        \\same_fine : Fine -> Bool
        \\same_fine = |x| x == x
        \\
        \\same_names : Holder(Str) -> Bool
        \\same_names = |x| x == x
        \\
        \\same_plain : Holder(Plain) -> Bool
        \\same_plain = |x| x == x
    );
    defer env.deinit();
    try testing.expectEqual(1, try env.typeProblemCount());
}

test "every expect that compares a component whose is_eq performs effects is reported" {
    var noisy = try TestEnv.init("Noisy",
        \\Noisy := { s : Str }.{
        \\    make : Str -> Noisy
        \\    make = |s| { s: s }
        \\
        \\    ping! : Str => Str
        \\    ping! = |s| s
        \\
        \\    is_eq : Noisy, Noisy => Bool
        \\    is_eq = |a, b| Noisy.ping!(a.s) == b.s
        \\}
    );
    defer noisy.deinit();
    try testing.expectEqual(0, try noisy.typeProblemCount());

    var env = try TestEnv.initWithImport("Test",
        \\import Noisy
        \\
        \\Outer := { noisy : Noisy }.{
        \\    is_eq : _
        \\}
        \\
        \\outer : Outer
        \\outer = { noisy: Noisy.make("a") }
        \\
        \\expect outer == outer
        \\
        \\expect outer == outer
    , "Noisy", &noisy);
    defer env.deinit();
    try testing.expectEqual(2, try env.typeProblemCount());
}

test "an imported type's derived is_eq resolves a component type the importer does not import" {
    const slot =
        \\Slot(a) := { value : a }.{
        \\    is_eq : Slot(a), Slot(a) -> Bool where [a.is_eq : a, a -> Bool]
        \\    is_eq = |l, r| l.value == r.value
        \\}
        \\
        \\
    ;
    const comparable =
        \\Crate(a) :: { own : Slot(a), fixed : List(Slot(Str)) }.{
        \\    is_eq : _
        \\}
        \\
    ;
    // `Slot`'s `where` clause requires `is_eq` of `Plain`, which has none, and
    // no argument of `Crate` shows it to the importer.
    const incomparable =
        \\Plain := [Plain]
        \\
        \\Crate(a) :: { own : Slot(a), fixed : List(Slot(Plain)) }.{
        \\    is_eq : _
        \\}
        \\
    ;
    const importer =
        \\import Crate
        \\
        \\same : Crate(Str) -> Bool
        \\same = |x| x == x
    ;

    var slot_module = try TestEnv.init("Slot", slot);
    defer slot_module.deinit();
    try slot_module.assertNoErrors();

    inline for (.{ .{ comparable, true }, .{ incomparable, false } }) |case| {
        const crate, const accepted = case;

        // `Slot` is private to the module declaring `Crate`.
        var declares_slot = try TestEnv.init("Crate", slot ++ crate);
        defer declares_slot.deinit();
        try declares_slot.assertNoErrors();

        // `Slot` is another module's, which only the module declaring `Crate`
        // imports.
        var imports_slot = try TestEnv.initWithImport("Crate", "import Slot\n\n" ++ crate, "Slot", &slot_module);
        defer imports_slot.deinit();
        try imports_slot.assertNoErrors();

        for ([_]*const TestEnv{ &declares_slot, &imports_slot }) |crate_module| {
            var env = try TestEnv.initWithImport("Test", importer, "Crate", crate_module);
            defer env.deinit();
            if (accepted) {
                try env.assertNoErrors();
            } else {
                try env.assertOneTypeError("Missing Method");
            }
        }
    }
}

test "one comparison reports each type variable without the method once" {
    var env = try TestEnv.init("Test",
        \\Pair(a, b) := { lefts : List(a), rights : List(b), again : List(a) }.{
        \\    is_eq : _
        \\}
        \\
        \\same : Pair(a, b), Pair(a, b) -> Bool
        \\same = |x, y| x == y
    );
    defer env.deinit();
    try testing.expectEqual(2, try env.typeProblemCount());
}

test "one comparison reports a type that several components share once" {
    try expectOneError(
        \\Holder := { items : List(Box(U64)), last : Try(Box(U64), Str), by_name : Dict(Str, Box(U64)) }.{
        \\    is_eq : _
        \\}
        \\
        \\same : Holder -> Bool
        \\same = |x| x == x
    , "Missing Method");
}

test "one comparison reports each argument that several components share once" {
    var env = try TestEnv.init("Test",
        \\Pair(a, b) := { first : a, lefts : List(a), rights : List(b), again : List(a) }.{
        \\    is_eq : _
        \\}
        \\
        \\same : Pair(a, b) -> Bool
        \\same = |x| x == x
    );
    defer env.deinit();
    try testing.expectEqual(2, try env.typeProblemCount());
}

test "each comparison reports a type without the method" {
    var env = try TestEnv.init("Test",
        \\Holder(a) := { items : List(a) }.{
        \\    is_eq : _
        \\}
        \\
        \\first : Holder(Box(U64)) -> Bool
        \\first = |x| x == x
        \\
        \\second : Holder(Box(U64)) -> Bool
        \\second = |x| x == x
    );
    defer env.deinit();
    try testing.expectEqual(2, try env.typeProblemCount());
}

test "a component whose is_eq has the wrong type is reported at the comparison" {
    const wrong_method =
        \\Inner := { s : Str }.{
        \\    is_eq : List(Str), List(Str) -> Bool
        \\    is_eq = |a, b| a == b
        \\}
        \\
    ;
    const nominal = wrong_method ++
        \\
        \\Outer := { inner : Inner }.{
        \\    is_eq : _
        \\}
        \\
        \\same : Outer -> Bool
        \\same = |x| x == x
    ;
    const record = wrong_method ++
        \\
        \\same : { inner : Inner } -> Bool
        \\same = |x| x == x
    ;
    for ([_]struct { []const u8, u32 }{ .{ nominal, 11 }, .{ record, 7 } }) |case| {
        const source, const line = case;
        var env = try TestEnv.init("Test", source);
        defer env.deinit();
        try env.assertOneTypeErrorHighlightsWithin("Type Mismatch", .{ .line = line, .start_column = 12, .end_column = 18 });
    }
}

/// Expect exactly the errors `titles` from comparing or hashing an `Outer(arg)`.
fn expectOuterProblems(declarations: []const u8, arg: []const u8, method: enum { is_eq, to_hash }, titles: []const []const u8) TestEnv.TestEnvError!void {
    const use = switch (method) {
        .is_eq => try std.fmt.allocPrint(testing.allocator, "{s}\nuse : Outer({s}) -> Bool\nuse = |x| x == x\n", .{ declarations, arg }),
        .to_hash => try std.fmt.allocPrint(testing.allocator, "{s}\nuse : Outer({s}), Hasher -> Hasher\nuse = |x, hasher| x.to_hash(hasher)\n", .{ declarations, arg }),
    };
    defer testing.allocator.free(use);
    var env = try TestEnv.init("Test", use);
    defer env.deinit();
    errdefer std.debug.print("source:\n{s}\n", .{use});
    try env.assertTypeErrorTitles(titles);
}

/// `Shown` has `to_str` and neither derived method, and `Plain` the reverse.
/// `Inner`'s own methods require only `to_str` of `a`.
const unrelated_requirement =
    \\Shown := [Shown(U64)].{
    \\    to_str : Shown -> Str
    \\    to_str = |Shown.Shown(n)| n.to_str()
    \\}
    \\
    \\Plain := [Plain(U64)].{
    \\    is_eq : _
    \\    to_hash : _
    \\}
    \\
    \\Inner(a) := { value : a }.{
    \\    is_eq : Inner(a), Inner(a) -> Bool where [a.to_str : a -> Str]
    \\    is_eq = |x, y| x.value.to_str() == y.value.to_str()
    \\
    \\    to_hash : Inner(a), Hasher -> Hasher where [a.to_str : a -> Str]
    \\    to_hash = |x, hasher| x.value.to_str().to_hash(hasher)
    \\}
    \\
    \\
;

/// The declarations `Outer` can hold an `Inner(a)` through.
const outers_of_inner = [_][]const u8{
    "Outer(a) := { inner : Inner(a) }.{\n    is_eq : _\n    to_hash : _\n}\n",
    "Outer(a) := [None, Some(Str, (U8, { inner : Inner(a) }))].{\n    is_eq : _\n    to_hash : _\n}\n",
    "Outer(a) := { inners : List(Inner(a)) }.{\n    is_eq : _\n    to_hash : _\n}\n",
    "Middle(b) := { inner : Inner(b) }.{\n    is_eq : _\n    to_hash : _\n}\n\n" ++
        "Outer(a) := { middle : Middle(a) }.{\n    is_eq : _\n    to_hash : _\n}\n",
    "Outer(a) := [End(Inner(a)), More(Try(Outer(a), Str))].{\n    is_eq : _\n    to_hash : _\n}\n",
};

test "a derived method requires exactly what a component's own method requires" {
    inline for (outers_of_inner) |outer| {
        try expectOuterProblems(unrelated_requirement ++ outer, "Shown", .is_eq, &.{});
        try expectOuterProblems(unrelated_requirement ++ outer, "Shown", .to_hash, &.{});
        try expectOuterProblems(unrelated_requirement ++ outer, "Plain", .is_eq, &.{"Missing Method"});
        try expectOuterProblems(unrelated_requirement ++ outer, "Plain", .to_hash, &.{"Missing Method"});
    }
}

test "a function comparing or hashing a derived type states what its components' methods require" {
    const Case = struct { []const u8, []const []const u8 };
    const cases = [_]Case{
        .{ " where [a.to_str : a -> Str]", &.{} },
        .{ "", &.{"Missing Method"} },
        .{ " where [a.is_eq : a, a -> Bool, a.to_hash : a, Hasher -> Hasher]", &.{"Missing Method"} },
    };
    for (cases) |case| {
        const clause, const titles = case;
        for ([_][]const u8{
            "use : Outer(a) -> Bool{s}\nuse = |x| x == x\n",
            "use : Outer(a), Hasher -> Hasher{s}\nuse = |x, hasher| x.to_hash(hasher)\n",
        }) |template| {
            const use = try std.mem.replaceOwned(u8, testing.allocator, template, "{s}", clause);
            defer testing.allocator.free(use);
            const source = try std.mem.concat(testing.allocator, u8, &.{ unrelated_requirement, outers_of_inner[3], "\n", use });
            defer testing.allocator.free(source);
            var env = try TestEnv.init("Test", source);
            defer env.deinit();
            try env.assertTypeErrorTitles(titles);
        }
    }
}

test "a derived method requires everything each of its components requires" {
    const outer = unrelated_requirement ++
        \\Both := [Both(U64)].{
        \\    is_eq : _
        \\    to_hash : _
        \\
        \\    to_str : Both -> Str
        \\    to_str = |Both.Both(n)| n.to_str()
        \\}
        \\
        \\Outer(a) := { inner : Inner(a), items : List(a) }.{
        \\    is_eq : _
        \\    to_hash : _
        \\}
        \\
    ;
    try expectOuterProblems(outer, "Both", .is_eq, &.{});
    try expectOuterProblems(outer, "Both", .to_hash, &.{});
    try expectOuterProblems(outer, "Shown", .is_eq, &.{"Missing Method"});
    try expectOuterProblems(outer, "Shown", .to_hash, &.{"Missing Method"});
    try expectOuterProblems(outer, "Plain", .is_eq, &.{"Missing Method"});
    try expectOuterProblems(outer, "Plain", .to_hash, &.{"Missing Method"});
    // Neither component's requirement is met.
    try expectOuterProblems(outer, "[Tag(U8 -> U8)]", .is_eq, &.{ "Missing Method", "Type Does Not Support Equality" });
}

test "a derived method requires nothing of an argument no component's method needs" {
    const phantom =
        \\Plain := [Plain]
        \\
        \\Outer(unit) := { amount : U64, names : List(Str) }.{
        \\    is_eq : _
        \\    to_hash : _
        \\}
        \\
    ;
    const structural_phantom =
        \\Plain := [Plain]
        \\
        \\Outer(unit) := { amount : U64 }.{
        \\    is_eq : _
        \\    to_hash : _
        \\}
        \\
    ;
    const ignored =
        \\Plain := [Plain]
        \\
        \\Named(a) := { name : Str, value : a }.{
        \\    is_eq : Named(a), Named(a) -> Bool
        \\    is_eq = |x, y| x.name == y.name
        \\
        \\    to_hash : Named(a), Hasher -> Hasher
        \\    to_hash = |x, hasher| x.name.to_hash(hasher)
        \\}
        \\
        \\Middle(unit, b) := { named : Named(b) }.{
        \\    is_eq : _
        \\    to_hash : _
        \\}
        \\
        \\Outer(a) := { middle : Middle(a, a) }.{
        \\    is_eq : _
        \\    to_hash : _
        \\}
        \\
    ;
    for ([_][]const u8{ phantom, structural_phantom, ignored }) |outer| {
        for ([_][]const u8{ "Plain", "U64 -> U64", "Box(U64)" }) |arg| {
            try expectOuterProblems(outer, arg, .is_eq, &.{});
            try expectOuterProblems(outer, arg, .to_hash, &.{});
        }
        for ([_][]const u8{
            "\nuse : Outer(a) -> Bool\nuse = |x| x == x\n",
            "\nuse : Outer(a), Hasher -> Hasher\nuse = |x, hasher| x.to_hash(hasher)\n",
        }) |use| {
            const source = try std.mem.concat(testing.allocator, u8, &.{ outer, use });
            defer testing.allocator.free(source);
            try expectNoErrors(source);
        }
    }
}

test "a Dict's keys and a Set's items need to_hash wherever a derived type holds them" {
    const types =
        \\Key := [Key(U64)].{
        \\    is_eq : _
        \\}
        \\
        \\
    ;
    const outer_marker = ".{\n    is_eq : _\n    to_hash : _\n}\n";
    for ([_][]const u8{
        types ++ "Outer(a) := { dict : Dict(a, U64) }" ++ outer_marker,
        types ++ "Outer(a) := { set : Set(a) }" ++ outer_marker,
        types ++ "Outer(a) := { dicts : List(Dict(a, U64)) }" ++ outer_marker,
        types ++ "Middle(b) := { set : Set(b) }" ++ outer_marker ++ "\nOuter(a) := [Some(Middle(a))]" ++ outer_marker,
        types ++ "Middle(b) := { value : b }" ++ outer_marker ++ "\nOuter(a) := { set : Set(Middle(a)) }" ++ outer_marker,
    }) |outer| {
        try expectOuterProblems(outer, "Str", .is_eq, &.{});
        try expectOuterProblems(outer, "Key", .is_eq, &.{"Missing Method"});
    }
    // A value is compared and never hashed.
    try expectOuterProblems(types ++ "Outer(a) := { dict : Dict(Str, a) }" ++ outer_marker, "Key", .is_eq, &.{});
}

test "a derived method of recursive types requires what their arguments become" {
    const types =
        \\Plain := [Plain]
        \\
        \\Ping(a, b) := [End, Ping(Pong(a, b)), Swapped(Turn(a))].{
        \\    is_eq : _
        \\    to_hash : _
        \\}
        \\
        \\Pong(a, b) := [End(a), Pong(Ping(a, b))].{
        \\    is_eq : _
        \\    to_hash : _
        \\}
        \\
        \\Turn(a) := [Turn(Over(U8, a))].{
        \\    is_eq : _
        \\    to_hash : _
        \\}
        \\
        \\Over(c, d) := [End(c), Over(Over(d, c))].{
        \\    is_eq : _
        \\    to_hash : _
        \\}
        \\
        \\
    ;
    const marker = ".{\n    is_eq : _\n    to_hash : _\n}\n";
    // `Pong` stores its first argument, which `Ping` passes it, and neither
    // stores the second. `Over` stores each of its arguments in turn.
    for ([_]struct { []const u8, []const []const u8 }{
        .{ "Outer(a) := [Some(Ping(Str, a))]", &.{} },
        .{ "Outer(a) := [Some(Ping(a, Str))]", &.{"Type Does Not Support Equality"} },
        .{ "Outer(a) := [Some(Turn(a))]", &.{"Type Does Not Support Equality"} },
        .{ "Outer(a) := { pings : List(Ping(Str, a)) }", &.{} },
        .{ "Outer(a) := { pings : List(Turn(a)) }", &.{"Type Does Not Support Equality"} },
    }) |case| {
        const outer, const titles = case;
        const source = try std.mem.concat(testing.allocator, u8, &.{ types, outer, marker });
        defer testing.allocator.free(source);
        try expectOuterProblems(source, "Str", .is_eq, &.{});
        try expectOuterProblems(source, "Str", .to_hash, &.{});
        try expectOuterProblems(source, "Plain", .is_eq, titles);
    }
}

test "a derived method requires itself of the row a type's parameter supplies" {
    const outers = [_][]const u8{
        "Outer(others) := [Known, ..others].{\n    is_eq : _\n}\n",
        "Outer(others) := { names : List(Str), tag : [Known, ..others] }.{\n    is_eq : _\n}\n",
        "Outer(others) := { name : Str, ..others }.{\n    is_eq : _\n}\n",
        "Outer(others) := { names : List(Str), ..others }.{\n    is_eq : _\n}\n",
    };
    for (outers) |outer| {
        for ([_]struct { []const u8, usize }{
            .{ "\nsame : Outer(others) -> Bool where [others.is_eq : others, others -> Bool]\nsame = |x| x == x\n", 0 },
            .{ "\nsame : Outer(others) -> Bool\nsame = |x| x == x\n", 1 },
        }) |use| {
            const clause, const problems = use;
            const source = try std.mem.concat(testing.allocator, u8, &.{ outer, clause });
            defer testing.allocator.free(source);
            var env = try TestEnv.init("Test", source);
            defer env.deinit();
            errdefer std.debug.print("source:\n{s}\n", .{source});
            try testing.expectEqual(problems, try env.typeProblemCount());
        }
    }
}
