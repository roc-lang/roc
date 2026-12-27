//! Comprehensive tests for where clause type checking functionality.
//!
//! These tests cover:
//! - Basic where clause parsing and type inference
//! - Method constraints on type variables
//! - Multiple constraints
//! - Constraint satisfaction
//! - Error cases

const std = @import("std");
const CIR = @import("can").CIR;
const TestEnv = @import("./TestEnv.zig");

// Basic where clause tests

test "where clause - basic method constraint infers correctly" {
    // Module A defines a type with to_str method
    const source_a =
        \\A := [Val(Str)].{
        \\  to_str : A -> Str
        \\  to_str = |A.Val(s)| s
        \\}
    ;
    var test_env_a = try TestEnv.init("A", source_a);
    defer test_env_a.deinit();

    // Module B uses A and defines a helper with where clause
    const source_b =
        \\import A
        \\
        \\helper : a -> Str where [a.to_str : a -> Str]
        \\helper = |x| x.to_str()
        \\
        \\main : Str
        \\main = helper(A.Val("hello"))
    ;
    var test_env_b = try TestEnv.initWithImport("B", source_b, "A", &test_env_a);
    defer test_env_b.deinit();
    try test_env_b.assertDefType(
        "helper",
        "a -> Str where [a.to_str : a -> Str]",
    );
    try test_env_b.assertDefType("main", "Str");
}

test "where clause - effectful method constraint preserves callable kind" {
    const source =
        \\helper! : a => {} where [a.run! : () => {}]
        \\helper! = |_| {
        \\  A : a
        \\  A.run!()
        \\}
    ;
    var test_env = try TestEnv.init("EffectfulWhere", source);
    defer test_env.deinit();

    try test_env.assertDefType(
        "helper!",
        "a => {} where [a.run! : () => {}]",
    );
}

test "where clause - polymorphic return type" {
    const source_a =
        \\A := [Val(Str)].{
        \\  to_str : A -> Str
        \\  to_str = |A.Val(s)| s
        \\}
    ;
    var test_env_a = try TestEnv.init("A", source_a);
    defer test_env_a.deinit();

    const source_b =
        \\import A
        \\
        \\helper : a -> b where [a.to_str : a -> b]
        \\helper = |x| x.to_str()
        \\
        \\main : Str
        \\main = helper(A.Val("hello"))
    ;
    var test_env_b = try TestEnv.initWithImport("B", source_b, "A", &test_env_a);
    defer test_env_b.deinit();
    try test_env_b.assertDefType(
        "helper",
        "a -> b where [a.to_str : a -> b]",
    );
    try test_env_b.assertDefType("main", "Str");
}

test "where clause - constraint with multiple args" {
    const source_a =
        \\A := [Box(Str)].{
        \\  transform : A, (Str -> Str) -> A
        \\  transform = |A.Box(s), fn| A.Box(fn(s))
        \\}
    ;
    var test_env_a = try TestEnv.init("A", source_a);
    defer test_env_a.deinit();

    const source_b =
        \\import A
        \\
        \\modify : a, (Str -> Str) -> a where [a.transform : a, (Str -> Str) -> a]
        \\modify = |x, fn| x.transform(fn)
        \\
        \\main : A
        \\main = modify(A.Box("hello"), |s| s)
    ;
    var test_env_b = try TestEnv.initWithImport("B", source_b, "A", &test_env_a);
    defer test_env_b.deinit();
    try test_env_b.assertDefType(
        "modify",
        "a, (Str -> Str) -> a where [a.transform : a, (Str -> Str) -> a]",
    );
    try test_env_b.assertDefType("main", "A");
}

// Multiple constraints tests

test "where clause - constraint-only receiver is linked through another constraint" {
    const source =
        \\chain : c -> a where [c.get : c -> item, item.get : item -> a]
        \\chain = |value| value.get().get()
    ;
    var test_env = try TestEnv.init("ConstraintChain", source);
    defer test_env.deinit();

    try test_env.assertDefType(
        "chain",
        "c -> a where [c.get : c -> item, item.get : item -> a]",
    );
}

test "where clause - constraint-only receiver is independent of declaration order" {
    const source =
        \\chain : c -> a where [item.get : item -> a, c.get : c -> item]
        \\chain = |value| value.get().get()
    ;
    var test_env = try TestEnv.init("ConstraintChainReversed", source);
    defer test_env.deinit();

    try test_env.assertDefType(
        "chain",
        "c -> a where [c.get : c -> item, item.get : item -> a]",
    );
}

test "where clause - issue 10084 nested iterator constraint resolves" {
    const source =
        \\join : c -> Iter(Iter(a)) where [c.iter : c -> Iter(item), item.iter : item -> Iter(a)]
        \\join = |iters| iters.iter().map(|item| item.iter())
    ;
    var test_env = try TestEnv.init("NestedIteratorConstraint", source);
    defer test_env.deinit();

    try test_env.assertDefType(
        "join",
        "c -> Iter(Iter(a)) where [c.iter : c -> Iter(item), item.iter : item -> Iter(a)]",
    );
}

test "where clause - cyclic constraint signatures resolve through canonical owners" {
    const source =
        \\cycle : a -> a where [a.next : a -> b, b.prev : b -> a]
        \\cycle = |value| value.next().prev()
    ;
    var test_env = try TestEnv.init("CyclicConstraintOwners", source);
    defer test_env.deinit();

    try test_env.assertDefType(
        "cycle",
        "a -> a where [a.next : a -> b, b.prev : b -> a]",
    );
}

test "where clause - cannot constrain rigid introduced by enclosing annotation" {
    const source =
        \\outer : a -> Str
        \\outer = |value| {
        \\    inner : a -> Str where [a.show : a -> Str]
        \\    inner = |_ignored| "ok"
        \\    inner(value)
        \\}
    ;
    var test_env = try TestEnv.init("EnclosingWhereReceiver", source);
    defer test_env.deinit();

    try test_env.assertOneTypeError("Unbound Where Receiver");
    try std.testing.expectEqual(
        .where_clause_receiver_not_introduced,
        std.meta.activeTag(test_env.checker.problems.problems.items[0]),
    );
}

test "where clause - detached receiver cannot introduce itself" {
    const source =
        \\foo : {} -> {} where [a.decode : {} -> {}]
        \\foo = |_| {
        \\    A : a
        \\    A.decode({})
        \\}
    ;
    var test_env = try TestEnv.init("DetachedWhereReceiver", source);
    defer test_env.deinit();

    try test_env.assertOneTypeError("Unbound Where Receiver");
    try std.testing.expectEqual(
        .where_clause_receiver_not_introduced,
        std.meta.activeTag(test_env.checker.problems.problems.items[0]),
    );
}

test "where clause - body-local nominal naming an unbound receiver reports it" {
    // The checker must report the unbound where receiver rather than
    // violating an invariant while finalizing the body-local type `U`.
    const source =
        \\f : {} -> {} where [a.n : a]
        \\f = |_| {
        \\    U := a
        \\    {}
        \\}
    ;
    var test_env = try TestEnv.init("NominalNamesUnboundWhereReceiver", source);
    defer test_env.deinit();

    try test_env.assertOneTypeError("Unbound Where Receiver");
    try std.testing.expectEqual(
        .where_clause_receiver_not_introduced,
        std.meta.activeTag(test_env.checker.problems.problems.items[0]),
    );
}

test "where clause - body-local nominal naming a variable of a rejected method signature reports the receiver" {
    const source =
        \\f : {} -> {} where [x.m : y -> y]
        \\f = |_| {
        \\    U := y
        \\    {}
        \\}
    ;
    var test_env = try TestEnv.init("NominalNamesRejectedSignatureVar", source);
    defer test_env.deinit();

    try test_env.assertOneTypeError("Unbound Where Receiver");
}

test "where clause - body-local nominal of a constant naming an unbound receiver reports it" {
    const source =
        \\f : {} where [a.n : a]
        \\f = {
        \\    U := [A(a)]
        \\    {}
        \\}
    ;
    var test_env = try TestEnv.init("ConstantNominalNamesUnboundWhereReceiver", source);
    defer test_env.deinit();

    try test_env.assertOneTypeError("Unbound Where Receiver");
}

test "where clause - nested annotation constraining an enclosing variable keeps it the enclosing binding's" {
    const source =
        \\f : a -> a where [a.n : a -> a]
        \\f = |x| {
        \\    _g : {} -> {} where [a.n : a -> a]
        \\    _g = |_| {
        \\        U := a
        \\        {}
        \\    }
        \\    x
        \\}
    ;
    var test_env = try TestEnv.init("NestedNominalNamesEnclosingReceiver", source);
    defer test_env.deinit();

    try test_env.assertOneTypeError("Unbound Where Receiver");
}

test "where clause - non-function requirement is reported at its where clause" {
    // `U8.highest` is an associated value, so the call satisfies nothing a
    // method could; the requirement itself is the error.
    const source =
        \\f : a -> Str where [a.highest : a, a.to_str : a -> Str]
        \\f = |n| n.to_str()
        \\
        \\main = f(12.U8)
    ;
    var test_env = try TestEnv.init("NonFunctionWhereRequirement", source);
    defer test_env.deinit();

    // Columns 21-34 span `a.highest : a`.
    try test_env.assertOneTypeErrorHighlightsWithin("Where Requirement Not A Function", .{
        .line = 1,
        .start_column = 21,
        .end_column = 34,
    });
}

test "where clause - non-function requirement in a where alias is reported" {
    const source =
        \\a.HasHighest : where [a.highest : a]
        \\
        \\f : a -> Str where [a.HasHighest, a.to_str : a -> Str]
        \\f = |n| n.to_str()
    ;
    var test_env = try TestEnv.init("NonFunctionWhereAliasRequirement", source);
    defer test_env.deinit();

    try test_env.assertOneTypeError("Where Requirement Not A Function");
}

test "where clause - zero-argument and inferred requirements are functions" {
    const source =
        \\make : {} -> thing where [thing.default : () -> thing]
        \\make = |_| {
        \\    Thing : thing
        \\
        \\    Thing.default()
        \\}
        \\
        \\show : a -> Str where [a.to_str : _]
        \\show = |n| n.to_str()
        \\
        \\main = show(12.U8)
    ;
    var test_env = try TestEnv.init("FunctionWhereRequirements", source);
    defer test_env.deinit();

    try test_env.assertNoErrors();
}

test "where clause - multiple constraints on same variable" {
    const source_a =
        \\A := [D(Str, U64)].{
        \\  to_str : A -> Str
        \\  to_str = |A.D(s, _)| s
        \\
        \\  to_u64 : A -> U64
        \\  to_u64 = |A.D(_, n)| n
        \\}
    ;
    var test_env_a = try TestEnv.init("A", source_a);
    defer test_env_a.deinit();

    const source_b =
        \\import A
        \\
        \\both : a -> (Str, U64) where [a.to_str : a -> Str, a.to_u64 : a -> U64]
        \\both = |x| (x.to_str(), x.to_u64())
        \\
        \\main : (Str, U64)
        \\main = both(A.D("hello", 42))
    ;
    var test_env_b = try TestEnv.initWithImport("B", source_b, "A", &test_env_a);
    defer test_env_b.deinit();
    try test_env_b.assertDefType(
        "both",
        "a -> (Str, U64) where [a.to_str : a -> Str, a.to_u64 : a -> U64]",
    );
    try test_env_b.assertDefType("main", "(Str, U64)");
}

test "where clause - duplicate identical method constraints share one obligation" {
    const source =
        \\f : a -> {} where [a.foo : a, {} -> {}, a.foo : a, {} -> {}]
        \\f = |x| {
        \\    _ = x.foo({})
        \\    {}
        \\}
    ;
    var test_env = try TestEnv.init("DuplicateWhereConstraint", source);
    defer test_env.deinit();

    try test_env.assertDefType(
        "f",
        "a -> {} where [a.foo : a, {} -> {}]",
    );
}

test "where clause - duplicate incompatible method constraints report a mismatch" {
    const source =
        \\f : a -> {} where [a.foo : a, {} -> {}, a.foo : a, Str -> {}]
        \\f = |_| {}
    ;
    var test_env = try TestEnv.init("ConflictingDuplicateWhereConstraint", source);
    defer test_env.deinit();

    try test_env.assertFirstTypeError("Type Mismatch");
}

// Cross-module where clause tests

test "where clause - cross-module constraint satisfaction" {
    const source_a =
        \\A := [A(Str)].{
        \\  to_str : A -> Str
        \\  to_str = |A.A(val)| val
        \\}
    ;
    var test_env_a = try TestEnv.init("A", source_a);
    defer test_env_a.deinit();
    try test_env_a.assertDefType("A.to_str", "A -> Str");

    const source_b =
        \\import A
        \\
        \\helper : a -> Str where [a.to_str : a -> Str]
        \\helper = |x| x.to_str()
        \\
        \\main : Str
        \\main = helper(A.A("hello"))
    ;
    var test_env_b = try TestEnv.initWithImport("B", source_b, "A", &test_env_a);
    defer test_env_b.deinit();
    try test_env_b.assertDefType(
        "helper",
        "a -> Str where [a.to_str : a -> Str]",
    );
    try test_env_b.assertDefType("main", "Str");
}

test "where clause - cross-module polymorphic constraint" {
    const source_a =
        \\A := [A(Str)].{
        \\  to_str = |A.A(val)| val
        \\  to_str2 = |x| x.to_str()
        \\}
    ;
    var test_env_a = try TestEnv.init("A", source_a);
    defer test_env_a.deinit();
    try test_env_a.assertDefType("A.to_str", "A -> Str");
    try test_env_a.assertDefType(
        "A.to_str2",
        "a -> b where [a.to_str : a -> b]",
    );

    const source_b =
        \\import A
        \\
        \\main : Str
        \\main = (A.A("hello")).to_str2()
    ;
    var test_env_b = try TestEnv.initWithImport("B", source_b, "A", &test_env_a);
    defer test_env_b.deinit();
    try test_env_b.assertDefType("main", "Str");
}

// Nested/chained where clause tests

test "where clause - chained method calls" {
    const source_a =
        \\A := [Box(Str)].{
        \\  get_value : A -> Str
        \\  get_value = |A.Box(s)| s
        \\
        \\  transform : A, (Str -> Str) -> A
        \\  transform = |A.Box(s), fn| A.Box(fn(s))
        \\}
    ;
    var test_env_a = try TestEnv.init("A", source_a);
    defer test_env_a.deinit();

    const source_b =
        \\import A
        \\
        \\chain : a, (Str -> Str) -> Str where [a.transform : a, (Str -> Str) -> a, a.get_value : a -> Str]
        \\chain = |x, fn| x.transform(fn).get_value()
        \\
        \\main : Str
        \\main = chain(A.Box("hello"), |s| s)
    ;
    var test_env_b = try TestEnv.initWithImport("B", source_b, "A", &test_env_a);
    defer test_env_b.deinit();
    try test_env_b.assertDefType("main", "Str");
}

// Error case tests

test "where clause - missing method on type" {
    const source_a =
        \\A := [Val(Str)].{}
    ;
    var test_env_a = try TestEnv.init("A", source_a);
    defer test_env_a.deinit();

    const source_b =
        \\import A
        \\
        \\helper : a -> Str where [a.to_str : a -> Str]
        \\helper = |x| x.to_str()
        \\
        \\main = helper(A.Val("hello"))
    ;
    var test_env_b = try TestEnv.initWithImport("B", source_b, "A", &test_env_a);
    defer test_env_b.deinit();
    try test_env_b.assertFirstTypeError("Missing Method");
}

test "where clause - method signature mismatch" {
    const source_a =
        \\A := [Val(Str)].{
        \\  to_str : A -> U64
        \\  to_str = |_| 42
        \\}
    ;
    var test_env_a = try TestEnv.init("A", source_a);
    defer test_env_a.deinit();

    const source_b =
        \\import A
        \\
        \\helper : a -> Str where [a.to_str : a -> Str]
        \\helper = |x| x.to_str()
        \\
        \\main = helper(A.Val("hello"))
    ;
    var test_env_b = try TestEnv.initWithImport("B", source_b, "A", &test_env_a);
    defer test_env_b.deinit();
    try test_env_b.assertFirstTypeError("Type Mismatch");
}

test "where clause - discarded unpinned return type reports an undetermined type" {
    const source =
        \\Thing := [Thing]
        \\
        \\Sink := [Sink].{
        \\  from_thing : Thing -> Sink
        \\  from_thing = |_| Sink
        \\}
        \\
        \\make : Thing -> output where [output.from_thing : Thing -> output]
        \\make = |thing| {
        \\  Output : output
        \\  Output.from_thing(thing)
        \\}
        \\
        \\main = {
        \\  _ = make(Thing)
        \\  {}
        \\}
    ;
    var test_env = try TestEnv.init("Test", source);
    defer test_env.deinit();

    try test_env.assertOneTypeError("Missing Method");
    try std.testing.expect(hasRuntimeErrorExpr(&test_env));
}

// repro for https://github.com/roc-lang/roc/issues/14068
// `drop_key(MyList.empty, ...)` is the use whose `item` is never determined.
// The report and the runtime error belong to it alone: not to the argument
// checked after `MyList.empty`, nor to a `_ = ...` right-hand side around it.
const undetermined_key_prelude =
    \\MyList(item) := [Nil, Cons(item)].{
    \\  empty : MyList(item)
    \\  empty = MyList.Nil
    \\
    \\  my_hash : MyList(item) -> U64 where [item.my_hash : item -> U64]
    \\  my_hash = |m| match m {
    \\    MyList.Nil => 0
    \\    MyList.Cons(x) => x.my_hash()
    \\  }
    \\}
    \\
    \\drop_key : k, v -> v where [k.my_hash : k -> U64]
    \\drop_key = |k, v| {
    \\  _ = k.my_hash()
    \\  v
    \\}
    \\
    \\
;

test "where clause - undetermined nested requirement is reported at its call, not a sibling argument" {
    var test_env = try TestEnv.init("Test", undetermined_key_prelude ++
        \\main = drop_key(MyList.empty, (1.U8 + 2.U8))
    );
    defer test_env.deinit();

    try test_env.assertOneTypeErrorHighlightsWithin("Missing Method", .{
        .line = 18,
        .start_column = 8,
        .end_column = 45,
    });
    try expectOnlyRuntimeError(&test_env, "drop_key(MyList.empty, (1.U8 + 2.U8))");
}

test "where clause - undetermined requirement in a discarded value is reported at its call" {
    var test_env = try TestEnv.init("Test", undetermined_key_prelude ++
        \\main = |bad| {
        \\  _ = if bad drop_key(MyList.empty, 1.U8) else 0.U8
        \\  7.U8
        \\}
    );
    defer test_env.deinit();

    try test_env.assertOneTypeErrorHighlightsWithin("Missing Method", .{
        .line = 19,
        .start_column = 14,
        .end_column = 42,
    });
    try expectOnlyRuntimeError(&test_env, "drop_key(MyList.empty, 1.U8)");
}

// repro for https://github.com/roc-lang/roc/issues/11427
// `f0` passes an unconstrained rigid `a` to `f1`, whose annotation requires
// `a.to_hash`. The violation belongs to the call `f1(a)` inside `f0`; `f1` and
// `f2` are each correct in isolation and must not be blamed.
test "where clause - unsatisfied annotated constraint is reported at the violating call" {
    const source =
        \\f0 : a -> a
        \\f0 = |a| f1(a)
        \\
        \\f1 : a -> a where [a.to_hash : a, Hasher -> Hasher]
        \\f1 = |a| f2(a)
        \\
        \\f2 : a -> a where [a.to_hash : a, Hasher -> Hasher]
        \\f2 = |a| a
    ;
    var test_env = try TestEnv.init("Test", source);
    defer test_env.deinit();

    // Line 2 is `f0 = |a| f1(a)`; columns 10-15 span the call `f1(a)`.
    try test_env.assertOneTypeErrorHighlightsWithin("Missing Method", .{
        .line = 2,
        .start_column = 10,
        .end_column = 15,
    });
}

test "where clause - unsatisfied equality constraint is reported at the violating call" {
    const source =
        \\eq : a -> Bool where [a.is_eq : a, a -> Bool]
        \\eq = |x| x == x
        \\
        \\main = eq({ f: |y| y })
    ;
    var test_env = try TestEnv.init("Test", source);
    defer test_env.deinit();

    // Line 4 is `main = eq({ f: |y| y })`; columns 8-24 span the call.
    try test_env.assertOneTypeErrorHighlightsWithin("Type Does Not Support Equality", .{
        .line = 4,
        .start_column = 8,
        .end_column = 24,
    });
}

test "where clause - unsatisfied derived map constraint is reported at the violating call" {
    const source =
        \\mapper : a -> a where [a.map : a, (U8 -> U8) -> a]
        \\mapper = |x| x.map(|n| n)
        \\
        \\value : [A(U8), B(U8)]
        \\value = A(1)
        \\
        \\main = mapper(value)
    ;
    var test_env = try TestEnv.init("Test", source);
    defer test_env.deinit();

    // Line 7 is `main = mapper(value)`; columns 8-21 span the call.
    try test_env.assertOneTypeErrorHighlightsWithin("Type Does Not Support Map", .{
        .line = 7,
        .start_column = 8,
        .end_column = 21,
    });
}

// Let polymorphism with where clauses

test "where clause - same type used multiple times with where constraint" {
    const source_a =
        \\A := [A(Str)].{
        \\  to_str : A -> Str
        \\  to_str = |A.A(s)| s
        \\}
    ;
    var test_env_a = try TestEnv.init("A", source_a);
    defer test_env_a.deinit();

    const source_b =
        \\import A
        \\
        \\helper : a -> Str where [a.to_str : a -> Str]
        \\helper = |x| x.to_str()
        \\
        \\main : (Str, Str)
        \\main = (helper(A.A("hello")), helper(A.A("world")))
    ;
    var test_env_b = try TestEnv.initWithImport("B", source_b, "A", &test_env_a);
    defer test_env_b.deinit();
    try test_env_b.assertDefType("main", "(Str, Str)");
}

// Where clause without annotation (inferred)

test "where clause - inferred from method call without annotation" {
    const source_a =
        \\A := [Val(Str)].{
        \\  to_str : A -> Str
        \\  to_str = |A.Val(s)| s
        \\}
    ;
    var test_env_a = try TestEnv.init("A", source_a);
    defer test_env_a.deinit();

    const source_b =
        \\import A
        \\
        \\helper = |x| x.to_str()
        \\
        \\main : Str
        \\main = helper(A.Val("hello"))
    ;
    var test_env_b = try TestEnv.initWithImport("B", source_b, "A", &test_env_a);
    defer test_env_b.deinit();
    try test_env_b.assertDefType(
        "helper",
        "a -> b where [a.to_str : a -> b]",
    );
    try test_env_b.assertDefType("main", "Str");
}

/// Every expression checking replaced with a runtime error is `source`, and at
/// least one is.
fn expectOnlyRuntimeError(test_env: *const TestEnv, source: []const u8) error{ TestExpectedEqual, TestUnexpectedResult }!void {
    const store = &test_env.checker.cir.store;
    var found = false;
    var raw_node_idx: u32 = 0;
    while (raw_node_idx < store.nodes.len()) : (raw_node_idx += 1) {
        const node = store.nodes.get(@fromBackingInt(@intCast(raw_node_idx)));
        if (!std.mem.startsWith(u8, @tagName(node.tag), "expr_") and node.tag != .malformed) continue;

        const expr_idx: CIR.Expr.Idx = @fromBackingInt(@intCast(raw_node_idx));
        if (store.getExpr(expr_idx) != .e_runtime_error) continue;
        const region = store.getExprRegion(expr_idx);
        try std.testing.expectEqualStrings(source, test_env.checker.cir.common.source[region.start.offset..region.end.offset]);
        found = true;
    }
    try std.testing.expect(found);
}

fn hasRuntimeErrorExpr(test_env: *const TestEnv) bool {
    var raw_node_idx: u32 = 0;
    while (raw_node_idx < test_env.checker.cir.store.nodes.len()) : (raw_node_idx += 1) {
        const node_idx: CIR.Node.Idx = @fromBackingInt(@intCast(raw_node_idx));
        const node = test_env.checker.cir.store.nodes.get(node_idx);
        if (!std.mem.startsWith(u8, @tagName(node.tag), "expr_") and node.tag != .malformed) continue;

        const expr_idx: CIR.Expr.Idx = @fromBackingInt(@intCast(raw_node_idx));
        if (test_env.checker.cir.store.getExpr(expr_idx) == .e_runtime_error) return true;
    }
    return false;
}

test "where alias - constraints apply to the referencing signature" {
    const source =
        \\a.Stringable : where [a.to_str : a -> Str]
        \\
        \\stringify : a -> Str where [a.Stringable]
        \\stringify = |value| value.to_str()
    ;
    var test_env = try TestEnv.init("Test", source);
    defer test_env.deinit();
    try test_env.assertLastDefType("a -> Str where [a.to_str : a -> Str]");
}

test "where alias - an unbound receiver is reported" {
    const source =
        \\Wrap(x) := [W(x)]
        \\
        \\x.Wrapped(w) : where [x.wrap : w -> x]
        \\
        \\f : {} -> Str where [a.Wrapped(Wrap(Str))]
        \\f = |_| "hi"
    ;
    var test_env = try TestEnv.init("UnboundWhereAliasReceiver", source);
    defer test_env.deinit();

    try test_env.assertOneTypeProblemMsgContains(
        "Unbound Where Receiver",
        "The type variable `a` is not introduced by this annotation's type or a connected method constraint, so this where clause cannot add the `Wrapped` requirements to it.",
    );
}

test "where alias - body-local nominal naming an unbound receiver reports it" {
    const source =
        \\Wrap(x) := [W(x)]
        \\
        \\x.Wrapped(w) : where [x.wrap : w -> x]
        \\
        \\f : {} -> {} where [a.Wrapped(Wrap(e))]
        \\f = |_| {
        \\    U := [A(a), B(e)]
        \\    {}
        \\}
    ;
    var test_env = try TestEnv.init("NominalNamesUnboundWhereAliasReceiver", source);
    defer test_env.deinit();

    try test_env.assertOneTypeError("Unbound Where Receiver");
}

test "where clause - an unbound method receiver names the method" {
    const source =
        \\f : {} -> {} where [a.n : a]
        \\f = |_| {}
    ;
    var test_env = try TestEnv.init("UnboundWhereMethodReceiver", source);
    defer test_env.deinit();

    try test_env.assertOneTypeProblemMsgContains(
        "Unbound Where Receiver",
        "The type variable `a` is not introduced by this annotation's type or a connected method constraint, so this where clause cannot add the `n` method to it.",
    );
}

test "where alias - naming another where alias applies both constraint sets" {
    const source =
        \\a.Showable : where [a.to_str : a -> Str]
        \\
        \\a.Sized : where [a.size : a -> U64]
        \\
        \\a.Renderable : where [a.Showable, a.Sized]
        \\
        \\render : a -> Str where [a.Renderable]
        \\render = |value| value.to_str()
    ;
    var test_env = try TestEnv.init("Test", source);
    defer test_env.deinit();
    try test_env.assertLastDefType("a -> Str where [a.size : a -> U64, a.to_str : a -> Str]");
}

test "where alias - a repeated method unifies with the written constraint" {
    const source =
        \\a.Stringable : where [a.to_str : a -> Str]
        \\
        \\stringify : a -> Str where [a.Stringable, a.to_str : a -> Str]
        \\stringify = |value| value.to_str()
    ;
    var test_env = try TestEnv.init("Test", source);
    defer test_env.deinit();
    try test_env.assertLastDefType("a -> Str where [a.to_str : a -> Str]");
}

test "where alias - imported from another module" {
    const source_a =
        \\module [Stringable]
        \\
        \\a.Stringable : where [a.to_str : a -> Str]
    ;
    var test_env_a = try TestEnv.init("A", source_a);
    defer test_env_a.deinit();

    const source_b =
        \\import A exposing [Stringable]
        \\
        \\stringify : a -> Str where [a.Stringable]
        \\stringify = |value| value.to_str()
    ;
    var test_env_b = try TestEnv.initWithImport("B", source_b, "A", &test_env_a);
    defer test_env_b.deinit();
    try test_env_b.assertLastDefType("a -> Str where [a.to_str : a -> Str]");
}

test "where alias - imported under a module qualifier" {
    const source_a =
        \\module [Stringable]
        \\
        \\a.Stringable : where [a.to_str : a -> Str]
    ;
    var test_env_a = try TestEnv.init("A", source_a);
    defer test_env_a.deinit();

    const source_b =
        \\import A
        \\
        \\stringify : a -> Str where [a.A.Stringable]
        \\stringify = |value| value.to_str()
    ;
    var test_env_b = try TestEnv.initWithImport("B", source_b, "A", &test_env_a);
    defer test_env_b.deinit();
    try test_env_b.assertLastDefType("a -> Str where [a.to_str : a -> Str]");
}

test "where alias - phantom alias argument appears nowhere else in the signature" {
    // The alias argument `b` is pinned by neither the referencing signature's
    // arguments nor its return type, so the where clause's `b` node is the
    // rigid var's primary occurrence. The annotation pre-pass must reset that
    // node along with the rest of the annotation, or the body pass finds a
    // stale rigid and reports `b` is not `b` (#10884-style phantom alias arg).
    const source =
        \\a.Conv(b) : where [a.conv : a -> b]
        \\
        \\phantom : a -> {} where [a.Conv(b)]
        \\phantom = |x| {
        \\    _ = x.conv()
        \\    {}
        \\}
    ;
    var test_env = try TestEnv.init("Test", source);
    defer test_env.deinit();
    try test_env.assertLastDefType("a -> {} where [a.conv : a -> b]");
}

test "where alias - parameterized alias substitutes its argument" {
    const source =
        \\a.Encodable(fmt) : where [a.encode : a, fmt -> fmt]
        \\
        \\encode_str : a, Str -> Str where [a.Encodable(Str)]
        \\encode_str = |value, fmt| value.encode(fmt)
    ;
    var test_env = try TestEnv.init("Test", source);
    defer test_env.deinit();
    try test_env.assertLastDefType("a, Str -> Str where [a.encode : a, Str -> Str]");
}

test "where clause - whole method hole infers receiver arguments and return" {
    const source =
        \\helper : a, Str -> Str where [a.render : _]
        \\helper = |value, suffix| value.render(suffix)
    ;
    var test_env = try TestEnv.init("WholeMethodHole", source);
    defer test_env.deinit();
    try test_env.assertDefType("helper", "a, Str -> Str where [a.render : a, Str -> Str]");
}

test "where clause - parenthesized method annotations retain their meaning" {
    const source =
        \\hole : a -> Str where [a.render : (_)]
        \\hole = |value| value.render()
        \\
        \\function : a -> Str where [a.render : (_ -> _)]
        \\function = |value| value.render()
    ;
    var test_env = try TestEnv.init("ParenthesizedMethod", source);
    defer test_env.deinit();
    try test_env.assertDefType("hole", "a -> Str where [a.render : a -> Str]");
    try test_env.assertDefType("function", "a -> Str where [a.render : a -> Str]");
}

test "where clause - function type aliases retain their meaning" {
    const source =
        \\Render(a) : a -> Str
        \\helper : a -> Str where [a.render : Render(a)]
        \\helper = |value| value.render()
    ;
    var test_env = try TestEnv.init("AliasedMethod", source);
    defer test_env.deinit();
    try test_env.assertDefType("helper", "a -> Str where [a.render : Render(a)]");
}

test "where clause - aliased method signatures are satisfied at call sites" {
    const source =
        \\Render(a) : a -> Str
        \\
        \\Thing := [T(Str)].{
        \\    render : Thing -> Str
        \\    render = |T(s)| s
        \\}
        \\
        \\helper : a -> Str where [a.render : Render(a)]
        \\helper = |value| value.render()
        \\
        \\main = helper(Thing.T("ok"))
    ;
    var test_env = try TestEnv.init("AliasedMethodCall", source);
    defer test_env.deinit();
    try test_env.assertNoErrors();
    try test_env.assertDefType("helper", "a -> Str where [a.render : Render(a)]");
}

test "where clause - aliased and plain method signatures forward to each other" {
    const source =
        \\Render(a) : a -> Str
        \\
        \\aliased : a -> Str where [a.to_str : Render(a)]
        \\aliased = |value| plain(value)
        \\
        \\plain : a -> Str where [a.to_str : a -> Str]
        \\plain = |value| nested(value)
        \\
        \\nested : a -> Str where [a.to_str : Render(a)]
        \\nested = |value| value.to_str()
        \\
        \\main = aliased(1.U8)
    ;
    var test_env = try TestEnv.init("AliasedMethodForwarding", source);
    defer test_env.deinit();
    try test_env.assertNoErrors();
}

test "where clause - whole method hole accepts a nullary effectful implementation" {
    const source =
        \\Nom := [Nom].{
        \\    run! : () => {}
        \\    run! = || {}
        \\}
        \\helper! : a => {} where [a.run! : _]
        \\helper! = |_| {
        \\    A : a
        \\    A.run!()
        \\}
        \\main! = || helper!(Nom.Nom)
    ;
    var test_env = try TestEnv.init("EffectfulMethodHole", source);
    defer test_env.deinit();
    try test_env.assertDefType("main!", "() => {}");
}

test "where clause - explicit nullary method hole cannot accept a receiver" {
    const source =
        \\helper : a -> Str where [a.render : () -> _]
        \\helper = |value| value.render()
    ;
    var test_env = try TestEnv.init("NullaryMethodHole", source);
    defer test_env.deinit();
    try test_env.assertFirstTypeError("Type Mismatch");
}

test "where clause - whole method hole rejects conflicting body uses" {
    const source =
        \\helper : a -> Str where [a.render : _]
        \\helper = |value| {
        \\    _ = value.render({})
        \\    value.render(Bool.True)
        \\}
    ;
    var test_env = try TestEnv.init("ConflictingMethodHole", source);
    defer test_env.deinit();
    try test_env.assertFirstTypeError("Type Mismatch");
}

test "where clause - whole method hole and explicit duplicate share a signature" {
    const source =
        \\helper : a -> Str where [a.render : _, a.render : a -> Str]
        \\helper = |value| value.render()
    ;
    var test_env = try TestEnv.init("DuplicateMethodHole", source);
    defer test_env.deinit();
    try test_env.assertDefType("helper", "a -> Str where [a.render : a -> Str]");
}

test "where clause - whole method hole generalizes across imports and forward uses" {
    const source_a =
        \\A := [Val(Str)].{
        \\    render : A -> Str
        \\    render = |A.Val(s)| s
        \\    helper : a -> Str where [a.render : _]
        \\    helper = |value| value.render()
        \\}
    ;
    var test_env_a = try TestEnv.init("A", source_a);
    defer test_env_a.deinit();

    const source_b =
        \\import A
        \\B := [Val].{
        \\    render : B -> Str
        \\    render = |_| "B"
        \\}
        \\main : (Str, Str, Str)
        \\main = (A.helper(A.Val("A")), A.helper(B.Val), local(B.Val))
        \\local : a -> Str where [a.render : _]
        \\local = |value| value.render()
    ;
    var test_env_b = try TestEnv.initWithImport("B", source_b, "A", &test_env_a);
    defer test_env_b.deinit();
    try test_env_a.assertDefType("A.helper", "a -> Str where [a.render : a -> Str]");
    try test_env_b.assertDefType("main", "(Str, Str, Str)");
}

test "where clause - unused whole method hole still requires the method" {
    const source =
        \\Nom := [Nom]
        \\helper : a -> Str where [a.render : _]
        \\helper = |_| "unused"
        \\main = helper(Nom.Nom)
    ;
    var test_env = try TestEnv.init("UnusedMethodHole", source);
    defer test_env.deinit();
    try test_env.assertFirstTypeError("Missing Method");
}

test "where clause - whole method hole rejects an incompatible implementation" {
    const source =
        \\Nom := [Nom].{
        \\    render : Nom -> U64
        \\    render = |_| 42
        \\}
        \\helper : a -> Str where [a.render : _]
        \\helper = |value| value.render()
        \\main = helper(Nom.Nom)
    ;
    var test_env = try TestEnv.init("IncompatibleMethodHole", source);
    defer test_env.deinit();
    try test_env.assertFirstTypeError("Type Mismatch");
}

test "where clause - a bare result type is not an implicit nullary function" {
    const source =
        \\helper : a -> Str where [a.render : Str]
        \\helper = |_| {
        \\    A : a
        \\    A.render()
        \\}
    ;
    var test_env = try TestEnv.init("BareResultMethod", source);
    defer test_env.deinit();
    try test_env.assertHasTypeError("Where Requirement Not A Function");
    try test_env.assertHasTypeError("Type Mismatch");
}

test "where clause - a bare type variable method signature is not a callable" {
    // `a.render : b` is a LEAF signature, same as the whole-method hole
    // `a.render : _`, except that it resolves to a `.rigid` rather than a
    // `.flex`. `Instantiator` shares every leaf it is handed
    // (`types/instantiate.zig:733-740`), so per-use instantiation of such a
    // signature copies nothing; `Check.recordWhereMethodUse` used to panic
    // with "where-method use instantiation produced no callable copy" on the
    // empty map. The requirement is reported where it is declared, and the
    // body dispatch gets an ordinary type error, like the bare `Str`
    // signature in the test above.
    const source =
        \\Probe := {}
        \\
        \\helper : a -> b where [a.render : b]
        \\helper = |x| x.render()
    ;
    var test_env = try TestEnv.init("BareTypeVarMethod", source);
    defer test_env.deinit();
    try test_env.assertHasTypeError("Where Requirement Not A Function");
    try test_env.assertHasTypeError("Type Mismatch");
}

test "where clause - partial method result hole preserves explicit purity" {
    const source =
        \\Nom := [Nom].{
        \\    run! : Nom => {}
        \\    run! = |_| {}
        \\}
        \\helper : a -> {} where [a.run! : a -> _]
        \\helper = |value| value.run!()
        \\main! = || helper(Nom.Nom)
    ;
    var test_env = try TestEnv.init("PureMethodHole", source);
    defer test_env.deinit();
    try test_env.assertFirstTypeError("Type Mismatch");
}

// https://github.com/roc-lang/roc/issues/12022
// https://github.com/roc-lang/roc/issues/12023

const alias_receiver_item =
    \\Item := [Item(U64)].{
    \\    score : Item -> U64
    \\    score = |Item.Item(n)| n
    \\}
    \\
    \\Wrapper(a) : a
    \\
;

test "where clause - a receiver typed by a transparent alias of the constrained variable dispatches through it" {
    var test_env = try TestEnv.init("Test", alias_receiver_item ++
        \\score_wrapped : Wrapper(a) -> U64 where [a.score : a -> U64]
        \\score_wrapped = |value| value.score()
        \\
        \\answer = score_wrapped(Item.Item(42))
    );
    defer test_env.deinit();
    try test_env.assertDefType("score_wrapped", "Wrapper(a) -> U64 where [a.score : a -> U64]");
    try test_env.assertDefType("answer", "U64");
}

test "where clause - a receiver typed by a transparent alias of an unconstrained variable has no method" {
    var test_env = try TestEnv.init("Test", alias_receiver_item ++
        \\score_wrapped : Wrapper(a) -> U64
        \\score_wrapped = |value| value.score()
    );
    defer test_env.deinit();
    try test_env.assertFirstTypeError("Missing Method");
}
