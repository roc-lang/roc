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

test "deriving the components of mutually recursive types grows with the types" {
    // Every type holds a list of others, so a walk that only stops at its own
    // ancestors visits every path through the types.
    const counts = [_]usize{ 4, 8, 16 };
    var derived: [counts.len]usize = undefined;
    for (counts, &derived) |count, *out| {
        var source: std.ArrayList(u8) = .empty;
        defer source.deinit(testing.allocator);
        for (0..count) |i| {
            try source.print(testing.allocator, "T{d} := {{ ", .{i});
            for (1..4) |step| try source.print(testing.allocator, "f{d} : List(T{d}), ", .{ step, (i + step) % count });
            if (i == count - 1) try source.appendSlice(testing.allocator, "callbacks : List(U64 -> U64), ");
            try source.appendSlice(testing.allocator, "}.{\n    is_eq : _\n}\n\n");
        }
        try source.appendSlice(testing.allocator, "same : T0 -> Bool\nsame = |x| x == x\n");
        var env = try TestEnv.init("Test", source.items);
        defer env.deinit();
        try env.assertOneTypeError("Type Does Not Support Equality");
        out.* = env.checker.component_derivations.items.len;
    }
    try testing.expect(derived[0] > 0);
    // Twice the types derive about twice the components.
    for (derived[0 .. derived.len - 1], derived[1..]) |fewer, more| try testing.expect(more < 3 * fewer);
}

test "components whose every requirement is met derive no relation" {
    var env = try TestEnv.init("Test",
        \\Key := { id : U64 }.{
        \\    is_eq : _
        \\    to_hash : _
        \\}
        \\
        \\Config := { names : List(Str), by_key : Dict(Key, List(Config)), seen : Set(Key), last : Try(Key, Str) }.{
        \\    is_eq : _
        \\}
        \\
        \\same : Config -> Bool
        \\same = |x| x == x
    );
    defer env.deinit();
    try env.assertNoErrors();
    try testing.expectEqual(0, env.checker.component_derivations.items.len);
}

test "derived is_eq rejects a Dict key or Set item without to_hash" {
    for ([_][]const u8{ "Dict(Key, U64)", "Set(Key)", "List(Set(Key))" }) |component| {
        const source = try std.fmt.allocPrint(testing.allocator,
            \\Key := {{ id : U64 }}.{{
            \\    is_eq : _
            \\}}
            \\
            \\Holder := {{ held : {s} }}.{{
            \\    is_eq : _
            \\}}
            \\
            \\same : Holder -> Bool
            \\same = |x| x == x
        , .{component});
        defer testing.allocator.free(source);
        try expectOneError(source, "Missing Method");
    }
}

test "derived is_eq accepts a Dict value and a List item without to_hash" {
    try expectNoErrors(
        \\Value := { id : U64 }.{
        \\    is_eq : _
        \\}
        \\
        \\Holder := { by_name : Dict(Str, Value), all : List(Value) }.{
        \\    is_eq : _
        \\}
        \\
        \\same : Holder -> Bool
        \\same = |x| x == x
    );
}

test "derived is_eq rejects a derived type inside a List that holds a function" {
    try expectOneError(
        \\Handler := { run : U64 -> U64 }.{
        \\    is_eq : _
        \\}
        \\
        \\Holder := { handlers : List(Handler) }.{
        \\    is_eq : _
        \\}
        \\
        \\same : Holder -> Bool
        \\same = |x| x == x
    , "Type Does Not Support Equality");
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

test "a comparison is decided the same way whichever related type is compared first" {
    // `Top` and `Middle` reach the function through each other, and `Leaf`,
    // which both hold, does not.
    const types =
        \\Leaf := { id : U64, others : List(Leaf) }.{
        \\    is_eq : _
        \\}
        \\
        \\Middle := { leaf : Leaf, tops : List(Top) }.{
        \\    is_eq : _
        \\}
        \\
        \\Top := { run : List(U64 -> U64), middles : List(Middle), leaves : List(Leaf), leaf : Leaf }.{
        \\    is_eq : _
        \\}
        \\
    ;
    const names = [_][]const u8{ "Leaf", "Middle", "Top" };
    for ([_][3]usize{ .{ 0, 1, 2 }, .{ 0, 2, 1 }, .{ 1, 0, 2 }, .{ 1, 2, 0 }, .{ 2, 0, 1 }, .{ 2, 1, 0 } }) |order| {
        var source: std.ArrayList(u8) = .empty;
        defer source.deinit(testing.allocator);
        try source.appendSlice(testing.allocator, types);
        for (order, 0..) |name, i| try source.print(testing.allocator, "\nsame{d} : {s} -> Bool\nsame{d} = |x| x == x\n", .{ i, names[name], i });
        var env = try TestEnv.init("Test", source.items);
        defer env.deinit();
        try testing.expectEqual(2, try env.typeProblemCount());
        for (order, 0..) |name, i| {
            var buffer: [8]u8 = undefined;
            const store = &env.module_env.store;
            const lambda = store.getExpr(try env.defExpr(try std.fmt.bufPrint(&buffer, "same{d}", .{i})));
            try testing.expectEqual(name != 0, store.getExpr(lambda.e_lambda.body) == .e_runtime_error);
        }
    }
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
