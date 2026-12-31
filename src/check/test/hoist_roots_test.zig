//! Tests for checker selection of top-level-equivalent compile-time roots.

const std = @import("std");
const CIR = @import("can").CIR;
const TestEnv = @import("./TestEnv.zig");
const hoist_roots = @import("can").HoistRoots;

test "hoist roots consume transitive producer callable observations" {
    const leaves = [_][]const u8{
        "Leaf := {}.{ get : {} -> I64\n get = |_| 7\n}\n",
        "Leaf := {}.{ get : {} -> I64\n get = |_| { dbg 7.I64\n 7 }\n}\n",
    };
    for (leaves, 0..) |source, index| {
        var leaf = try TestEnv.init("Leaf", source);
        defer leaf.deinit();
        try leaf.assertNoErrors();
        var bridge = try TestEnv.initWithImport("Bridge",
            \\import Leaf
            \\Bridge := {}.{
            \\    get : {} -> I64
            \\    get = |arg| Leaf.get(arg)
            \\}
        , "Leaf", &leaf);
        defer bridge.deinit();
        try bridge.assertNoErrors();
        var root = try TestEnv.initWithImport("Root",
            \\import Bridge
            \\main = |_| Bridge.get({})
        , "Bridge", &bridge);
        defer root.deinit();
        try root.assertNoErrors();
        try std.testing.expectEqual(@as(usize, if (index == 0) 1 else 0), root.checker.selectedHoistedRoots().len);
    }
}

test "hoist roots selected for referenced closed local binding chain" {
    var test_env = try TestEnv.init("Test",
        \\main = |arg| {
        \\    x = 41.I64
        \\    y = x + 1.I64
        \\    y + arg
        \\}
    );
    defer test_env.deinit();

    try test_env.assertNoErrors();
    const roots = test_env.checker.selectedHoistedRoots();
    try std.testing.expectEqual(@as(usize, 2), roots.len);
    try std.testing.expect(roots[0].pattern != .none);
    try std.testing.expect(roots[1].pattern != .none);
}

test "hoist roots selected for closed ordinary call binding RHS" {
    var test_env = try TestEnv.init("Test",
        \\add_one = |n| n + 1.I64
        \\
        \\main = |arg| {
        \\    x = add_one(41.I64)
        \\    x + arg
        \\}
    );
    defer test_env.deinit();

    try test_env.assertNoErrors();
    const roots = test_env.checker.selectedHoistedRoots();
    try std.testing.expectEqual(@as(usize, 1), roots.len);
    try std.testing.expect(roots[0].pattern != .none);
    try expectExprTag(&test_env, roots[0].expr, .e_call);
}

test "hoist roots selected for closed local block with internal locals" {
    var test_env = try TestEnv.init("Test",
        \\main = |arg| {
        \\    z = {
        \\        x = 41.I64
        \\        y = x + 1.I64
        \\        y
        \\    }
        \\    z + arg
        \\}
    );
    defer test_env.deinit();

    try test_env.assertNoErrors();
    const roots = test_env.checker.selectedHoistedRoots();
    try std.testing.expectEqual(@as(usize, 1), roots.len);
    try std.testing.expect(roots[0].pattern != .none);
    try expectExprTag(&test_env, roots[0].expr, .e_block);
}

test "hoist roots selected for direct closed ordinary call function body" {
    var test_env = try TestEnv.init("Test",
        \\add_one = |n| n + 1.I64
        \\
        \\main = |_| add_one(41.I64)
    );
    defer test_env.deinit();

    try test_env.assertNoErrors();
    const roots = test_env.checker.selectedHoistedRoots();
    try std.testing.expectEqual(@as(usize, 1), roots.len);
    try std.testing.expectEqual(@as(?CIR.Pattern.Idx, null), roots[0].pattern.get());
    try expectExprTag(&test_env, roots[0].expr, .e_call);
}

test "hoist roots selected for a closed interpolation its context types as Str" {
    // The body's result is annotated `Str` and its one part is a `Str`, so
    // the interpolation is introduced as the builtin `Str` with no dispatch
    // variables (design.md "Concrete Builtin Interpolation Introduction"). It
    // is a compile-time root exactly as one that keeps its conversion is.
    var test_env = try TestEnv.init("Test",
        \\show : I64 -> Str
        \\show = |n| Str.inspect(n)
        \\
        \\main : {} -> Str
        \\main = |_| "${show(41.I64)}!"
    );
    defer test_env.deinit();

    try test_env.assertNoErrors();
    const roots = test_env.checker.selectedHoistedRoots();
    try std.testing.expectEqual(@as(usize, 1), roots.len);
    try std.testing.expectEqual(@as(?CIR.Pattern.Idx, null), roots[0].pattern.get());
}

test "hoist roots are not selected for ordinary call with dbg in reachable body" {
    var test_env = try TestEnv.init("Test",
        \\dbg_value = || {
        \\    x = 42.I64
        \\    dbg x
        \\    x
        \\}
        \\
        \\main = |arg| {
        \\    x = dbg_value()
        \\    x + arg
        \\}
    );
    defer test_env.deinit();

    try test_env.assertNoErrors();
    try std.testing.expectEqual(@as(usize, 0), countExprRootsByTag(&test_env, .e_call));
}

test "hoist roots are not selected for ordinary call with expect in reachable body" {
    var test_env = try TestEnv.init("Test",
        \\expect_value = || {
        \\    expect 1.I64 == 1.I64
        \\    42.I64
        \\}
        \\
        \\main = |arg| {
        \\    x = expect_value()
        \\    x + arg
        \\}
    );
    defer test_env.deinit();

    try test_env.assertNoErrors();
    try std.testing.expectEqual(@as(usize, 0), countExprRootsByTag(&test_env, .e_call));
}

test "hoist roots selected for direct closed arithmetic function body" {
    var test_env = try TestEnv.init("Test",
        \\main = |_| 1.I64 + 2.I64
    );
    defer test_env.deinit();

    try test_env.assertNoErrors();
    const roots = test_env.checker.selectedHoistedRoots();
    try std.testing.expectEqual(@as(usize, 1), roots.len);
    try std.testing.expectEqual(@as(?CIR.Pattern.Idx, null), roots[0].pattern.get());
    try expectExprTag(&test_env, roots[0].expr, .e_dispatch_call);
}

test "hoist roots select closed ordinary call dependencies first" {
    var test_env = try TestEnv.init("Test",
        \\add_one = |n| n + 1.I64
        \\
        \\main = |arg| {
        \\    base = 41.I64
        \\    x = add_one(base)
        \\    x + arg
        \\}
    );
    defer test_env.deinit();

    try test_env.assertNoErrors();
    const roots = test_env.checker.selectedHoistedRoots();
    try std.testing.expectEqual(@as(usize, 2), roots.len);
    try std.testing.expect(roots[0].pattern != .none);
    try std.testing.expect(roots[1].pattern != .none);
    try expectExprTag(&test_env, roots[1].expr, .e_call);
}

test "hoist roots select closed ordinary call child expressions" {
    var test_env = try TestEnv.init("Test",
        \\add_one = |n| n + 1.I64
        \\
        \\main = |arg| {
        \\    _ = [add_one(41.I64), arg]
        \\    arg
        \\}
    );
    defer test_env.deinit();

    try test_env.assertNoErrors();
    const roots = test_env.checker.selectedHoistedRoots();
    try std.testing.expectEqual(@as(usize, 1), roots.len);
    try std.testing.expectEqual(@as(?CIR.Pattern.Idx, null), roots[0].pattern.get());
    try expectExprTag(&test_env, roots[0].expr, .e_call);
}

test "hoist roots selected for closed pure static dispatch call binding RHS" {
    var test_env = try TestEnv.init("Test",
        \\DispatchBox := [Val(I64)].{
        \\    inc = |DispatchBox.Val(n)| n + 1.I64
        \\}
        \\
        \\main = |arg| {
        \\    x = DispatchBox.Val(41.I64).inc()
        \\    x + arg
        \\}
    );
    defer test_env.deinit();

    try test_env.assertNoErrors();
    const roots = test_env.checker.selectedHoistedRoots();
    try std.testing.expectEqual(@as(usize, 1), roots.len);
    try std.testing.expect(roots[0].pattern != .none);
    try expectExprTag(&test_env, roots[0].expr, .e_dispatch_call);
}

test "hoist roots selected for direct closed static dispatch function body" {
    var test_env = try TestEnv.init("Test",
        \\DispatchBox := [Val(I64)].{
        \\    inc = |DispatchBox.Val(n)| n + 1.I64
        \\}
        \\
        \\main = |_| DispatchBox.Val(41.I64).inc()
    );
    defer test_env.deinit();

    try test_env.assertNoErrors();
    const roots = test_env.checker.selectedHoistedRoots();
    try std.testing.expectEqual(@as(usize, 1), roots.len);
    try std.testing.expectEqual(@as(?CIR.Pattern.Idx, null), roots[0].pattern.get());
    try expectExprTag(&test_env, roots[0].expr, .e_dispatch_call);
}

test "iterator producer calls leave their closed inputs available for hoisting" {
    var test_env = try TestEnv.init("Test",
        \\main = |runtime| {
        \\    reversed = [1.U64, 2, 3].iter_rev()
        \\    List.len(List.from_iter(reversed)) + runtime
        \\}
    );
    defer test_env.deinit();

    try test_env.assertNoErrors();
    try std.testing.expectEqual(@as(usize, 1), countExprRootsByTag(&test_env, .e_list));
}

test "a closed method call whose result holds a function leaves its receiver as the root" {
    // `walk` is an arbitrary user method; its `Iter` result holds a step
    // function, so the call is not stored and its receiver is.
    var test_env = try TestEnv.init("Test",
        \\Bag := { items : List(U64) }.{
        \\    walk : Bag -> Iter(U64)
        \\    walk = |bag| bag.items.iter()
        \\}
        \\
        \\main = |runtime| {
        \\    var $sum = runtime
        \\    for n in Bag.{ items: [1.U64, 2, 3] }.walk() {
        \\        $sum = $sum + n
        \\    }
        \\    $sum
        \\}
    );
    defer test_env.deinit();

    try test_env.assertNoErrors();
    const roots = test_env.checker.selectedHoistedRoots();
    try std.testing.expectEqual(@as(usize, 1), roots.len);
    try expectExprTag(&test_env, roots[0].expr, .e_nominal);
}

test "a closed call whose result holds a function leaves each closed argument as a root" {
    // The result is a record with a function field, not an iterator: holding
    // a function is what keeps the call from being stored.
    var test_env = try TestEnv.init("Test",
        \\make_counter : List(U64), U64 -> { step : U64 -> U64, items : List(U64) }
        \\make_counter = |items, by| { step: |n| n + by, items }
        \\
        \\main = |runtime| {
        \\    counter = make_counter([1.U64, 2, 3], 1.U64 + 1)
        \\    (counter.step)(runtime) + List.len(counter.items)
        \\}
    );
    defer test_env.deinit();

    try test_env.assertNoErrors();
    try std.testing.expectEqual(@as(usize, 1), countExprRootsByTag(&test_env, .e_list));
    try std.testing.expectEqual(@as(usize, 1), countExprRootsByTag(&test_env, .e_dispatch_call));
    try std.testing.expectEqual(@as(usize, 0), countExprRootsByTag(&test_env, .e_call));
    for (test_env.checker.selectedHoistedRoots()) |root| {
        try std.testing.expectEqual(@as(?CIR.Pattern.Idx, null), root.pattern.get());
    }
}

test "an iterator adapter chain leaves its source collection as the root" {
    var test_env = try TestEnv.init("Test",
        \\main = |runtime| {
        \\    var $sum = runtime
        \\    for n in [1.U64, 2, 3].iter().map(|x| x * 2).keep_if(|x| x > 2) {
        \\        $sum = $sum + n
        \\    }
        \\    $sum
        \\}
    );
    defer test_env.deinit();

    try test_env.assertNoErrors();
    const roots = test_env.checker.selectedHoistedRoots();
    try std.testing.expectEqual(@as(usize, 1), roots.len);
    try expectExprTag(&test_env, roots[0].expr, .e_list);
}

test "a closed call whose result holds no function is a root over a function-holding part" {
    // The `List` built from the iterator holds no function, so its binding
    // is a root; the `Iter` inside it is not stored, so its receiver is a
    // root of its own.
    var test_env = try TestEnv.init("Test",
        \\Bag := { items : List(U64) }.{
        \\    walk : Bag -> Iter(U64)
        \\    walk = |bag| bag.items.iter()
        \\}
        \\
        \\main = |runtime| {
        \\    items = List.from_iter(Bag.{ items: [1.U64, 2, 3] }.walk())
        \\    if runtime == 0 { List.len(items) } else { runtime }
        \\}
    );
    defer test_env.deinit();

    try test_env.assertNoErrors();
    const roots = test_env.checker.selectedHoistedRoots();
    // The receiver, the binding, then the guarded `List.len` root.
    try std.testing.expectEqual(@as(usize, 3), roots.len);
    try expectExprTag(&test_env, roots[0].expr, .e_nominal);
    try std.testing.expectEqual(@as(?CIR.Pattern.Idx, null), roots[0].pattern.get());
    try expectExprTag(&test_env, roots[1].expr, .e_call);
    try std.testing.expect(roots[1].pattern != .none);
    try std.testing.expect(roots[2].guarded);
}

test "a destructured binding of a function-holding value keeps its binders and closed parts" {
    var test_env = try TestEnv.init("Test",
        \\add_one = |n| n + 1.U64
        \\
        \\main = |runtime| {
        \\    (inc, items) = (add_one, [1.U64, 2, 3])
        \\    inc(runtime) + List.len(items)
        \\}
    );
    defer test_env.deinit();

    try test_env.assertNoErrors();
    var extraction_count: usize = 0;
    var callable_count: usize = 0;
    for (test_env.checker.selectedHoistedRoots()) |root| {
        switch (root.body) {
            .pattern_extraction => extraction_count += 1,
            .expr, .pattern_validation, .pattern_error, .valueless_binding => {},
        }
        if (root.value_kind == .callable_binding) callable_count += 1;
    }
    try std.testing.expectEqual(@as(usize, 2), extraction_count);
    try std.testing.expectEqual(@as(usize, 1), callable_count);
    try std.testing.expectEqual(@as(usize, 1), countExprRootsByTag(&test_env, .e_list));
}

test "a payload-free tag of a function-holding nominal is no root of its own" {
    // `Step` holds a function, so `Step.End` is not stored; its backing tag
    // carries no payload, so like any zero-argument tag it computes nothing
    // and is no root either.
    var test_env = try TestEnv.init("Test",
        \\Machine := [Machine(Box(U64 -> Step))]
        \\Step := [End, Emit({ machine : Machine, observed : U64 })]
        \\
        \\from_state : U64 -> Machine
        \\from_state = |remaining|
        \\    Machine.Machine(
        \\        Box.box(|wake|
        \\            if remaining == 0 {
        \\                Step.End
        \\            } else {
        \\                Step.Emit({ machine: from_state(remaining - 1), observed: remaining + wake })
        \\            }),
        \\    )
    );
    defer test_env.deinit();

    try test_env.assertNoErrors();
    try std.testing.expectEqual(@as(usize, 0), test_env.checker.selectedHoistedRoots().len);
}

test "a closed method call whose result holds no function is hoistable whatever the method is named" {
    const cases = [_]struct {
        source: []const u8,
        method_name: []const u8,
    }{
        .{
            .source =
            \\main = |runtime| {
            \\    values = [1.U64, 2.U64].append(3)
            \\    if runtime == 0 { List.len(values) } else { runtime }
            \\}
            ,
            .method_name = "append",
        },
        .{
            .source =
            \\main = |runtime| {
            \\    values = [1.U64, 2.U64].take_first(1)
            \\    if runtime == 0 { List.len(values) } else { runtime }
            \\}
            ,
            .method_name = "take_first",
        },
        .{
            .source =
            \\main = |runtime| {
            \\    value = "a".concat("b")
            \\    if runtime == 0 { Str.count_utf8_bytes(value) } else { runtime }
            \\}
            ,
            .method_name = "concat",
        },
        .{
            .source =
            \\Parcel := { value : U64 }.{
            \\    iter : Parcel -> List(U64)
            \\    iter = |box| [box.value]
            \\}
            \\
            \\main = |runtime| {
            \\    values = Parcel.{ value: 1 }.iter()
            \\    if runtime == 0 { List.len(values) } else { runtime }
            \\}
            ,
            .method_name = "iter",
        },
        .{
            .source =
            \\Parcel := { value : U64 }.{
            \\    iter_rev : Parcel -> List(U64)
            \\    iter_rev = |box| [box.value]
            \\}
            \\
            \\main = |runtime| {
            \\    values = Parcel.{ value: 1 }.iter_rev()
            \\    if runtime == 0 { List.len(values) } else { runtime }
            \\}
            ,
            .method_name = "iter_rev",
        },
    };

    for (cases) |case| {
        var test_env = try TestEnv.init("Test", case.source);
        defer test_env.deinit();

        try test_env.assertNoErrors();
        const roots = test_env.checker.selectedHoistedRoots();
        // The binding root, then the guarded `List.len` root in the branch.
        try std.testing.expectEqual(@as(usize, 2), roots.len);
        try std.testing.expect(roots[0].pattern != .none);
        try std.testing.expect(!roots[0].guarded);
        try std.testing.expect(roots[1].guarded);
        const root_expr = test_env.module_env.store.getExpr(roots[0].expr);
        const root_tag = std.meta.activeTag(root_expr);
        try std.testing.expect(root_tag == .e_method_call or root_tag == .e_dispatch_call);
        const method_name = if (root_tag == .e_method_call)
            root_expr.e_method_call.method_name
        else
            root_expr.e_dispatch_call.method_name;
        try std.testing.expectEqualStrings(
            case.method_name,
            test_env.module_env.getIdent(method_name),
        );
    }
}

test "hoist roots are not selected for static dispatch requiring where evidence" {
    var test_env = try TestEnv.init("Test",
        \\f : a -> _ where [a.f : () -> {}]
        \\f = |_| {
        \\    A : a
        \\    A.f
        \\}
    );
    defer test_env.deinit();

    try test_env.assertNoErrors();
    try std.testing.expectEqual(@as(usize, 0), test_env.checker.selectedHoistedRoots().len);
}

test "hoist roots are not selected for a boxed callable" {
    var test_env = try TestEnv.init("Test",
        \\make_probe = || Box.box(|value| value + 1.I64)
        \\
        \\main = |arg| {
        \\    boxed = make_probe()
        \\    Box.unbox(boxed)(arg)
        \\}
    );
    defer test_env.deinit();

    try test_env.assertNoErrors();
    try std.testing.expectEqual(@as(usize, 0), test_env.checker.selectedHoistedRoots().len);
}

test "hoist roots are not selected for an opaque nominal wrapping a callable" {
    var test_env = try TestEnv.init("Test",
        \\Holder :: { inner : Box((I64 -> I64)) }
        \\
        \\make_probe = || Box.box(|value| value + 1.I64)
        \\
        \\main = |arg| {
        \\    holder : Holder
        \\    holder = { inner: make_probe() }
        \\    Box.unbox(holder.inner)(arg)
        \\}
    );
    defer test_env.deinit();

    try test_env.assertNoErrors();
    try std.testing.expectEqual(@as(usize, 0), test_env.checker.selectedHoistedRoots().len);
}

test "hoist roots are selected for an opaque nominal wrapping only data" {
    var test_env = try TestEnv.init("Test",
        \\Holder :: { inner : I64 }
        \\
        \\main = |arg| {
        \\    holder : Holder
        \\    holder = { inner: 41.I64 }
        \\    holder.inner + arg
        \\}
    );
    defer test_env.deinit();

    try test_env.assertNoErrors();
    // The binding and its record literal are both closed data.
    const roots = test_env.checker.selectedHoistedRoots();
    try std.testing.expectEqual(@as(usize, 2), roots.len);
}

test "hoist roots are not selected for ordinary call with runtime argument" {
    var test_env = try TestEnv.init("Test",
        \\add_one = |n| n + 1.I64
        \\
        \\main = |arg| {
        \\    x = add_one(arg)
        \\    x
        \\}
    );
    defer test_env.deinit();

    try test_env.assertNoErrors();
    try std.testing.expectEqual(@as(usize, 0), test_env.checker.selectedHoistedRoots().len);
}

test "hoist roots are not selected for ordinary call with runtime callee" {
    var test_env = try TestEnv.init("Test",
        \\main = |arg, f| {
        \\    x = f(41.I64)
        \\    x + arg
        \\}
    );
    defer test_env.deinit();

    try test_env.assertNoErrors();
    try std.testing.expectEqual(@as(usize, 0), test_env.checker.selectedHoistedRoots().len);
}

test "hoist roots are not selected for direct runtime-dependent function body" {
    var test_env = try TestEnv.init("Test",
        \\add_one = |n| n + 1.I64
        \\
        \\main = |arg| add_one(arg)
    );
    defer test_env.deinit();

    try test_env.assertNoErrors();
    try std.testing.expectEqual(@as(usize, 0), test_env.checker.selectedHoistedRoots().len);
}

test "hoist roots selected for closed nested lambda body child" {
    var test_env = try TestEnv.init("Test",
        \\main = |arg| {
        \\    f = |_| 1.I64 + 2.I64
        \\    f(arg)
        \\}
    );
    defer test_env.deinit();

    try test_env.assertNoErrors();
    const roots = test_env.checker.selectedHoistedRoots();
    try std.testing.expectEqual(@as(usize, 1), roots.len);
    try std.testing.expectEqual(@as(?CIR.Pattern.Idx, null), roots[0].pattern.get());
    try expectExprTag(&test_env, roots[0].expr, .e_dispatch_call);
}

test "hoist roots are not selected for nested lambda body depending on its argument" {
    var test_env = try TestEnv.init("Test",
        \\main = |arg| {
        \\    f = |n| n + 2.I64
        \\    f(arg)
        \\}
    );
    defer test_env.deinit();

    try test_env.assertNoErrors();
    try std.testing.expectEqual(@as(usize, 0), test_env.checker.selectedHoistedRoots().len);
}

test "hoist context matrix selects roots in unguarded eligible positions" {
    const cases = [_]struct {
        name: []const u8,
        source: []const u8,
        expected_call_roots: usize,
        expected_comptime_condition_warnings: usize = 0,
    }{
        .{
            .name = "statement_rhs",
            .source =
            \\add_one = |n| n + 1.I64
            \\
            \\main = |arg| {
            \\    x = add_one(41.I64)
            \\    x + arg
            \\}
            ,
            .expected_call_roots = 1,
        },
        .{
            .name = "eager_list_child",
            .source =
            \\add_one = |n| n + 1.I64
            \\
            \\main = |arg| {
            \\    _ = [add_one(41.I64), arg]
            \\    arg
            \\}
            ,
            .expected_call_roots = 1,
        },
        .{
            .name = "first_if_condition",
            .source =
            \\is_answer = |n| n == 41.I64
            \\
            \\main = |arg| if is_answer(41.I64) {
            \\    arg
            \\} else {
            \\    arg
            \\}
            ,
            .expected_call_roots = 1,
            .expected_comptime_condition_warnings = 1,
        },
        .{
            .name = "match_scrutinee",
            .source =
            \\add_one = |n| n + 1.I64
            \\
            \\main = |arg| match add_one(41.I64) {
            \\    _ => arg
            \\}
            ,
            .expected_call_roots = 1,
            .expected_comptime_condition_warnings = 1,
        },
        .{
            .name = "for_iterable",
            .source =
            \\make_list = |n| [n]
            \\
            \\main = |arg| {
            \\    for _n in make_list(41.I64) {
            \\        _ = arg
            \\    }
            \\    arg
            \\}
            ,
            .expected_call_roots = 1,
        },
        .{
            .name = "while_condition",
            .source =
            \\is_answer = |n| n == 41.I64
            \\
            \\main = |_| {
            \\    while is_answer(41.I64) {
            \\        break
            \\    }
            \\    0.I64
            \\}
            ,
            .expected_call_roots = 1,
        },
        .{
            .name = "block_final_after_dbg",
            .source =
            \\add_one = |n| n + 1.I64
            \\
            \\main = |_| {
            \\    dbg 0.I64
            \\    add_one(41.I64)
            \\}
            ,
            .expected_call_roots = 1,
        },
        .{
            .name = "statement_after_while",
            .source =
            \\add_one = |n| n + 1.I64
            \\
            \\main = |arg| {
            \\    while arg == 0.I64 {
            \\        break
            \\    }
            \\    result = add_one(41.I64)
            \\    result + arg
            \\}
            ,
            .expected_call_roots = 1,
        },
        .{
            .name = "dbg_operand",
            .source =
            \\add_one = |n| n + 1.I64
            \\
            \\main = |_| {
            \\    dbg add_one(41.I64)
            \\    0.I64
            \\}
            ,
            .expected_call_roots = 1,
        },
    };

    for (&cases) |matrix_case| {
        var test_env = try TestEnv.init(matrix_case.name, matrix_case.source);
        defer test_env.deinit();

        if (matrix_case.expected_comptime_condition_warnings == 0) {
            try test_env.assertNoErrors();
        } else {
            try expectOnlyComptimeConditionWarnings(&test_env, matrix_case.expected_comptime_condition_warnings);
        }
        try std.testing.expectEqual(matrix_case.expected_call_roots, countExprRootsByTag(&test_env, .e_call));
    }
}

test "hoist context matrix marks guarded positions and suppresses default-suppressed positions" {
    const cases = [_]struct {
        name: []const u8,
        source: []const u8,
        expected_comptime_condition_warnings: usize = 0,
        expected_guarded_roots: usize = 0,
        /// The case writes code after a `return`, which canonicalization
        /// reports as unreachable.
        expects_unreachable_code_warning: bool = false,
    }{
        .{
            .name = "if_branch_body",
            .source =
            \\add_one = |n| n + 1.I64
            \\
            \\main = |arg| if arg == 0.I64 {
            \\    add_one(41.I64)
            \\} else {
            \\    arg
            \\}
            ,
            .expected_guarded_roots = 1,
        },
        .{
            .name = "later_if_condition",
            .source =
            \\is_answer = |n| n == 41.I64
            \\
            \\main = |arg| if arg == 0.I64 {
            \\    arg
            \\} else if is_answer(41.I64) {
            \\    arg
            \\} else {
            \\    arg
            \\}
            ,
            .expected_guarded_roots = 1,
            .expected_comptime_condition_warnings = 1,
        },
        .{
            .name = "match_guard",
            .source =
            \\is_answer = |n| n == 41.I64
            \\
            \\main = |arg| match arg {
            \\    x if is_answer(41.I64) => x
            \\    _ => arg
            \\}
            ,
            .expected_guarded_roots = 1,
            .expected_comptime_condition_warnings = 1,
        },
        .{
            .name = "match_branch_body",
            .source =
            \\add_one = |n| n + 1.I64
            \\
            \\main = |arg| {
            \\    input = if arg == 0.I64 { A } else { B }
            \\    match input {
            \\        A => add_one(41.I64)
            \\        B => arg
            \\    }
            \\}
            ,
            .expected_guarded_roots = 3,
        },
        .{
            .name = "expect_body",
            .source =
            \\add_one = |n| n + 1.I64
            \\
            \\main = |arg| {
            \\    expect {
            \\        result = add_one(41.I64)
            \\        result == 42.I64
            \\    }
            \\    arg
            \\}
            ,
            .expected_guarded_roots = 1,
        },
        .{
            .name = "lambda_inside_branch_body",
            .source =
            \\main = |arg| if arg == 0.I64 {
            \\    f = |_| 1.I64 + 2.I64
            \\    f(arg)
            \\} else {
            \\    arg
            \\}
            ,
            .expected_guarded_roots = 1,
        },
        .{
            .name = "for_body",
            .source =
            \\add_one = |n| n + 1.I64
            \\
            \\main = |items| {
            \\    for _n in items {
            \\        _ = add_one(41.I64)
            \\    }
            \\    items
            \\}
            ,
            .expected_guarded_roots = 1,
        },
        .{
            .name = "while_body",
            .source =
            \\add_one = |n| n + 1.I64
            \\
            \\main = |arg| {
            \\    while arg == 0.I64 {
            \\        _ = add_one(41.I64)
            \\        break
            \\    }
            \\    arg
            \\}
            ,
        },
        .{
            .name = "block_final_after_return",
            .source =
            \\add_one = |n| n + 1.I64
            \\
            \\main = |arg| {
            \\    return arg
            \\    add_one(41.I64)
            \\}
            ,
            .expects_unreachable_code_warning = true,
        },
        .{
            .name = "lambda_inside_expect_body",
            .source =
            \\add_one = |n| n + 1.I64
            \\
            \\expect {
            \\    f = |_| add_one(41.I64)
            \\    f(0.I64) == 42.I64
            \\}
            ,
        },
    };

    for (&cases) |matrix_case| {
        var test_env = try TestEnv.init(matrix_case.name, matrix_case.source);
        defer test_env.deinit();

        if (matrix_case.expects_unreachable_code_warning) {
            try expectOnlyUnreachableCodeWarning(&test_env);
        } else if (matrix_case.expected_comptime_condition_warnings == 0) {
            try test_env.assertNoErrors();
        } else {
            try expectOnlyComptimeConditionWarnings(&test_env, matrix_case.expected_comptime_condition_warnings);
        }
        const roots = test_env.checker.selectedHoistedRoots();
        try std.testing.expectEqual(matrix_case.expected_guarded_roots, roots.len);
        for (roots) |root| try std.testing.expect(root.guarded);
    }
}

test "hoist roots selected for record destructure extraction binders" {
    var test_env = try TestEnv.init("Test",
        \\main = |arg| {
        \\    { x } = { x: 41.I64 }
        \\    y = x + 1.I64
        \\    y + arg
        \\}
    );
    defer test_env.deinit();

    try test_env.assertNoErrors();
    const roots = test_env.checker.selectedHoistedRoots();
    try std.testing.expectEqual(@as(usize, 2), roots.len);
    try expectPatternExtractionRoot(roots[0]);
    try std.testing.expect(!test_env.checker.selectedHoistedRootIsTopLevel(roots[0]));
    try std.testing.expect(roots[1].pattern != .none);
    try std.testing.expect(!test_env.checker.selectedHoistedRootIsTopLevel(roots[1]));
}

test "hoist roots selected for tuple destructure extraction binders" {
    var test_env = try TestEnv.init("Test",
        \\main = |arg| {
        \\    pair = (40.I64, 2.I64)
        \\    (left, right) = pair
        \\    total = left + right
        \\    total + arg
        \\}
    );
    defer test_env.deinit();

    try test_env.assertNoErrors();
    const roots = test_env.checker.selectedHoistedRoots();
    try std.testing.expectEqual(@as(usize, 4), roots.len);
    try std.testing.expect(roots[0].pattern != .none);
    try expectPatternExtractionRoot(roots[1]);
    try expectPatternExtractionRoot(roots[2]);
    try std.testing.expect(roots[3].pattern != .none);
}

test "hoist roots selected for tag payload extraction binders" {
    var test_env = try TestEnv.init("Test",
        \\main = |arg| {
        \\    Ok(n) = Ok(41.I64)
        \\    y = n + 1.I64
        \\    y + arg
        \\}
    );
    defer test_env.deinit();

    try test_env.assertNoErrors();
    const roots = test_env.checker.selectedHoistedRoots();
    try std.testing.expectEqual(@as(usize, 2), roots.len);
    try expectPatternExtractionRoot(roots[0]);
    try std.testing.expect(roots[1].pattern != .none);
}

test "refutable closed destructure selects validation root without live binders" {
    var test_env = try TestEnv.init("Test",
        \\main = || {
        \\    Ok(_) = List.get([1], 0)
        \\    Ok({})
        \\}
    );
    defer test_env.deinit();

    const roots = test_env.checker.selectedHoistedRoots();
    try std.testing.expectEqual(@as(usize, 1), roots.len);
    const validation = switch (roots[0].body) {
        .pattern_validation => |validation| validation,
        .expr, .pattern_extraction, .pattern_error, .valueless_binding => return error.ExpectedPatternValidationRoot,
    };
    try std.testing.expectEqual(roots[0].expr, validation.base_expr);
    try std.testing.expectEqual(@as(?CIR.Pattern.Idx, null), roots[0].pattern.get());
}

test "unused concrete binder retains refutable destructure validation root" {
    var test_env = try TestEnv.init("Test",
        \\main = || {
        \\    Ok(value) = List.get([1], 0)
        \\    Ok({})
        \\}
    );
    defer test_env.deinit();

    const roots = test_env.checker.selectedHoistedRoots();
    try std.testing.expectEqual(@as(usize, 1), roots.len);
    const validation = switch (roots[0].body) {
        .pattern_validation => |validation| validation,
        .expr, .pattern_extraction, .pattern_error, .valueless_binding => return error.ExpectedPatternValidationRoot,
    };
    try std.testing.expectEqual(roots[0].expr, validation.base_expr);
}

test "live concrete extraction and validation remain candidates until request publication" {
    var test_env = try TestEnv.init("Test",
        \\main = |arg| {
        \\    Ok(value) = List.get([1.I64], 0)
        \\    value + arg
        \\}
    );
    defer test_env.deinit();

    const roots = test_env.checker.selectedHoistedRoots();
    try std.testing.expectEqual(@as(usize, 2), roots.len);
    try expectPatternExtractionRoot(roots[0]);
    try std.testing.expectEqual(hoist_roots.ValueKind.proven_data_constant, roots[0].value_kind);
    try std.testing.expectEqual(roots[0].body.pattern_extraction.scrutinee_pattern, roots[1].body.pattern_validation.scrutinee_pattern);
}

test "refutable destructure needing its enclosing function's evidence selects no validation root" {
    var test_env = try TestEnv.init("Test",
        \\mk : List(a) -> Try(List(a), [Bad]) where [a.to_str : a -> Str]
        \\mk = |xs| {
        \\    _ = List.map(xs, |x| x.to_str())
        \\    Ok(xs)
        \\}
        \\
        \\f = |_x| {
        \\    Try.Ok(v) = mk([])
        \\    v
        \\}
    );
    defer test_env.deinit();

    for (test_env.checker.selectedHoistedRoots()) |root| {
        try std.testing.expect(root.body != .pattern_validation);
    }
}

test "refutable destructure inside a function whose value needs no evidence selects a validation root" {
    // `f`'s type does not mention the list item's numeral, so `f` supplies
    // no evidence for it and every call sees the same value.
    var test_env = try TestEnv.init("Test",
        \\f = |_x| {
        \\    Ok(_) = List.get([1], 0)
        \\    0
        \\}
    );
    defer test_env.deinit();

    var validations: usize = 0;
    for (test_env.checker.selectedHoistedRoots()) |root| {
        if (root.body == .pattern_validation) validations += 1;
    }
    try std.testing.expectEqual(@as(usize, 1), validations);
}

test "a value whose closed tag row each call copies selects no root" {
    // `beside`'s parameter ends in the same closed row as `fixed`, so each
    // call decides whether `fixed` is a nominal type's value.
    var test_env = try TestEnv.init("Test",
        \\beside = |c| {
        \\    fixed = Blue
        \\    match c {
        \\        Red => [fixed, c]
        \\        Blue => [c, fixed]
        \\    }
        \\}
    );
    defer test_env.deinit();

    try test_env.assertNoErrors();
    try std.testing.expectEqual(@as(usize, 0), test_env.checker.selectedHoistedRoots().len);
}

test "a value whose closed tag row no call copies selects a root" {
    // The closed row of `fixed` occurs only inside `apart`, so it is one
    // value for every call.
    var test_env = try TestEnv.init("Test",
        \\apart = |arg| {
        \\    fixed = Blue
        \\    match fixed {
        \\        Red => 1.I64
        \\        Blue => arg
        \\    }
        \\}
    );
    defer test_env.deinit();

    const roots = test_env.checker.selectedHoistedRoots();
    try std.testing.expect(roots.len >= 1);
    try std.testing.expect(roots[0].pattern != .none);
}

test "non-concrete extraction retains refutable destructure validation root" {
    var test_env = try TestEnv.init("Test",
        \\main = |arg| {
        \\    Ok(value) = List.get([[]], 0)
        \\    List.len(value) + arg
        \\}
    );
    defer test_env.deinit();

    const roots = test_env.checker.selectedHoistedRoots();
    try std.testing.expectEqual(@as(usize, 1), roots.len);
    const validation = switch (roots[0].body) {
        .pattern_validation => |validation| validation,
        .expr, .pattern_extraction, .pattern_error, .valueless_binding => return error.ExpectedPatternValidationRoot,
    };
    try std.testing.expectEqual(roots[0].expr, validation.base_expr);
}

test "hoist roots selected for nested tag payload extraction binders" {
    var test_env = try TestEnv.init("Test",
        \\main = |arg| {
        \\    Ok((left, right)) = Ok((40.I64, 2.I64))
        \\    total = left + right
        \\    total + arg
        \\}
    );
    defer test_env.deinit();

    try test_env.assertNoErrors();
    const roots = test_env.checker.selectedHoistedRoots();
    try std.testing.expectEqual(@as(usize, 3), roots.len);
    try expectPatternExtractionRoot(roots[0]);
    try expectPatternExtractionRoot(roots[1]);
    try std.testing.expect(roots[2].pattern != .none);
}

test "hoist roots selected for nested record and tuple destructure extraction binders" {
    var test_env = try TestEnv.init("Test",
        \\main = |arg| {
        \\    { outer: { pair: (left, right) } } = { outer: { pair: (40.I64, 2.I64) } }
        \\    total = left + right
        \\    total + arg
        \\}
    );
    defer test_env.deinit();

    try test_env.assertNoErrors();
    const roots = test_env.checker.selectedHoistedRoots();
    try std.testing.expectEqual(@as(usize, 3), roots.len);
    try expectPatternExtractionRoot(roots[0]);
    try expectPatternExtractionRoot(roots[1]);
    try std.testing.expect(roots[2].pattern != .none);
}

test "hoist roots selected for record rest extraction binders" {
    var test_env = try TestEnv.init("Test",
        \\main = |arg| {
        \\    { name: _, ..rest } = { name: "Roc", count: 41.I64 }
        \\    total = rest.count + 1.I64
        \\    total + arg
        \\}
    );
    defer test_env.deinit();

    try test_env.assertNoErrors();
    const roots = test_env.checker.selectedHoistedRoots();
    try std.testing.expectEqual(@as(usize, 2), roots.len);
    try expectPatternExtractionRoot(roots[0]);
    try std.testing.expect(roots[1].pattern != .none);
}

test "hoist roots publish top-level destructure binders used by executable roots" {
    var test_env = try TestEnv.initWithExecutableRootNames("Test",
        \\Rec : { req : U8, other : U8 }
        \\s : Rec
        \\s = { req: 7, other: 1 }
        \\{ req, .. } = s
        \\pair : (U8, U8)
        \\pair = (1, 2)
        \\(a, b) = pair
        \\ops : { scale : U64 -> U64, other : U64 }
        \\ops = { scale: |x| x * 2, other: 0 }
        \\{ scale, .. } = ops
        \\main = scale(21)
    , &.{"main"});
    defer test_env.deinit();

    try test_env.assertNoErrors();
    const roots = test_env.checker.selectedHoistedRoots();
    try std.testing.expectEqual(@as(usize, 4), roots.len);
    var data_constant_count: usize = 0;
    var callable_binding_count: usize = 0;
    for (roots) |root| {
        try expectPatternExtractionRoot(root);
        try std.testing.expect(test_env.checker.selectedHoistedRootIsTopLevel(root));
        switch (root.value_kind) {
            .data_constant => data_constant_count += 1,
            .callable_binding => callable_binding_count += 1,
            .discarded, .proven_data_constant => return error.TestUnexpectedResult,
        }
    }
    try std.testing.expectEqual(@as(usize, 3), data_constant_count);
    try std.testing.expectEqual(@as(usize, 1), callable_binding_count);
}

test "hoist roots retain required top-level destructures with non-hoistable bodies (issue 11211)" {
    const sources = [_][]const u8{
        \\Ok(value) = {
        \\    expect 1 == 1
        \\    Ok(5.U64)
        \\}
        \\main = || value
        ,
        \\{ value } = {
        \\    dbg 1
        \\    { value: 5.U64 }
        \\}
        \\main = || value
        ,
        \\(value, _) = {
        \\    var $n = 0.U64
        \\    $n = $n + 5
        \\    ($n, {})
        \\}
        \\main = || value
        ,
        \\Ok(value) = {
        \\    var $n = 0.U64
        \\    for item in [2.U64, 3] { $n = $n + item }
        \\    Ok($n)
        \\}
        \\main = || value
        ,
        \\make = |n| {
        \\    expect n == 5.U64
        \\    Ok(n)
        \\}
        \\Ok(value) = make(5)
        \\main = || value
        ,
        \\Ok(value) = Ok(Dict.empty().insert(5.U64, 5.U64).len())
        \\main = || value
        ,
    };
    for (sources) |source| {
        var test_env = try TestEnv.init("Test", source);
        defer test_env.deinit();
        try test_env.assertNoErrors();

        var required_count: usize = 0;
        for (test_env.checker.selectedHoistedRoots()) |root| {
            if (!test_env.checker.selectedHoistedRootIsTopLevel(root)) continue;
            try expectPatternExtractionRoot(root);
            try std.testing.expectEqual(hoist_roots.ValueKind.data_constant, root.value_kind);
            required_count += 1;
        }
        try std.testing.expectEqual(@as(usize, 1), required_count);
    }
}

test "hoist roots retain independent data and callable top-level binders (issue 11211)" {
    var test_env = try TestEnv.init("Test",
        \\(value, identity) = {
        \\    expect 1 == 1
        \\    (5.U64, |arg| arg)
        \\}
        \\main = || identity(value)
    );
    defer test_env.deinit();
    try test_env.assertNoErrors();

    const roots = test_env.checker.selectedHoistedRoots();
    try std.testing.expectEqual(@as(usize, 2), roots.len);
    try std.testing.expectEqual(hoist_roots.ValueKind.data_constant, roots[0].value_kind);
    try std.testing.expectEqual(hoist_roots.ValueKind.callable_binding, roots[1].value_kind);
    for (roots) |root| {
        try expectPatternExtractionRoot(root);
        try std.testing.expect(test_env.checker.selectedHoistedRootIsTopLevel(root));
    }
}

test "hoist roots selected for single-branch match tuple binders" {
    var test_env = try TestEnv.init("Test",
        \\main = |arg| {
        \\    match (40.I64, 2.I64) {
        \\        (left, right) => left + right + arg
        \\    }
        \\}
    );
    defer test_env.deinit();

    try expectOnlyComptimeConditionWarnings(&test_env, 1);
    try std.testing.expectEqual(@as(usize, 2), countPatternExtractionRoots(test_env.checker.selectedHoistedRoots()));
}

test "hoist roots selected for single-branch match alias binders" {
    var test_env = try TestEnv.init("Test",
        \\main = |arg| {
        \\    match 41.I64 {
        \\        _n as whole => whole + arg
        \\    }
        \\}
    );
    defer test_env.deinit();

    try expectOnlyComptimeConditionWarnings(&test_env, 1);
    try std.testing.expectEqual(@as(usize, 1), countPatternExtractionRoots(test_env.checker.selectedHoistedRoots()));
}

test "hoist roots selected for single-branch match list rest binders" {
    var test_env = try TestEnv.init("Test",
        \\main = |arg| {
        \\    match [40.I64, 2.I64] {
        \\        [.. as rest] => List.len(rest).to_i64_wrap() + List.len(arg).to_i64_wrap()
        \\    }
        \\}
    );
    defer test_env.deinit();

    try expectOnlyComptimeConditionWarnings(&test_env, 1);
    try std.testing.expectEqual(@as(usize, 1), countPatternExtractionRoots(test_env.checker.selectedHoistedRoots()));
}

test "hoist roots selected for closed multi-branch match with branch binders" {
    var test_env = try TestEnv.init("Test",
        \\main = |arg| {
        \\    input : Try(I64, I64)
        \\    input = Ok(40.I64)
        \\    value = match input {
        \\        Ok(n) => n + 2.I64
        \\        Err(code) => code
        \\    }
        \\    value + List.len(arg).to_i64_wrap()
        \\}
    );
    defer test_env.deinit();

    try expectOnlyComptimeConditionWarnings(&test_env, 1);
    const roots = test_env.checker.selectedHoistedRoots();
    try std.testing.expectEqual(@as(usize, 2), roots.len);
    try std.testing.expectEqual(@as(usize, 1), countMatchExprRoots(&test_env));
    try std.testing.expectEqual(@as(usize, 0), countPatternExtractionRoots(roots));
}

test "hoist roots are not selected for runtime-dependent multi-branch match" {
    var test_env = try TestEnv.init("Test",
        \\main = |arg| {
        \\    input : Try(I64, I64)
        \\    input = if List.len(arg) == 0 {
        \\        Ok(40.I64)
        \\    } else {
        \\        Err(0.I64)
        \\    }
        \\    value = match input {
        \\        Ok(n) => n + 2.I64
        \\        Err(code) => code
        \\    }
        \\    value
        \\}
    );
    defer test_env.deinit();

    try test_env.assertNoErrors();
    try std.testing.expectEqual(@as(usize, 0), countMatchExprRoots(&test_env));
}

test "guarded hoist roots are selected for runtime-controlled match branch bodies" {
    var test_env = try TestEnv.init("Test",
        \\main = |arg| {
        \\    input : Try(I64, I64)
        \\    input = if arg == 0.I64 {
        \\        Ok(40.I64)
        \\    } else {
        \\        Err(0.I64)
        \\    }
        \\    match input {
        \\        Ok(_) => 1.I64 + 2.I64
        \\        Err(_) => arg
        \\    }
        \\}
    );
    defer test_env.deinit();

    try test_env.assertNoErrors();
    const roots = test_env.checker.selectedHoistedRoots();
    try std.testing.expectEqual(@as(usize, 3), roots.len);
    for (roots) |root| try std.testing.expect(root.guarded);
}

test "hoist roots are not selected for local values depending on function arguments" {
    var test_env = try TestEnv.init("Test",
        \\main = |arg| {
        \\    x = arg + 1.I64
        \\    x
        \\}
    );
    defer test_env.deinit();

    try test_env.assertNoErrors();
    try std.testing.expectEqual(@as(usize, 0), test_env.checker.selectedHoistedRoots().len);
}

test "hoist roots are not selected for many unused closed locals" {
    var test_env = try TestEnv.init("Test",
        \\main = |arg| {
        \\    a00 = 0.I64
        \\    a01 = a00 + 1.I64
        \\    a02 = a01 + 1.I64
        \\    a03 = a02 + 1.I64
        \\    a04 = a03 + 1.I64
        \\    a05 = a04 + 1.I64
        \\    a06 = a05 + 1.I64
        \\    a07 = a06 + 1.I64
        \\    a08 = a07 + 1.I64
        \\    a09 = a08 + 1.I64
        \\    a10 = a09 + 1.I64
        \\    a11 = a10 + 1.I64
        \\    a12 = a11 + 1.I64
        \\    a13 = a12 + 1.I64
        \\    a14 = a13 + 1.I64
        \\    a15 = a14 + 1.I64
        \\    a16 = a15 + 1.I64
        \\    a17 = a16 + 1.I64
        \\    a18 = a17 + 1.I64
        \\    _a19 = a18 + 1.I64
        \\    arg
        \\}
    );
    defer test_env.deinit();

    try test_env.assertNoErrors();
    try std.testing.expectEqual(@as(usize, 0), test_env.checker.selectedHoistedRoots().len);
}

fn expectPatternExtractionRoot(root: hoist_roots.SelectedHoistedRoot) error{ TestUnexpectedResult, TestExpectedEqual, ExpectedPatternExtractionRoot }!void {
    try std.testing.expect(root.pattern != .none);
    const extraction = switch (root.body) {
        .pattern_extraction => |extraction| extraction,
        .expr, .pattern_validation, .pattern_error, .valueless_binding => return error.ExpectedPatternExtractionRoot,
    };
    try std.testing.expectEqual(root.expr, extraction.base_expr);
    try std.testing.expectEqual(root.pattern.get().?, extraction.result_pattern);
    try std.testing.expect(extraction.scrutinee_pattern != extraction.result_pattern);
}

fn expectExprTag(test_env: *const TestEnv, expr: CIR.Expr.Idx, expected: std.meta.Tag(CIR.Expr)) error{TestExpectedEqual}!void {
    try std.testing.expectEqual(expected, std.meta.activeTag(test_env.checker.cir.store.getExpr(expr)));
}

fn expectOnlyComptimeConditionWarnings(test_env: *TestEnv, expected_count: usize) error{ OutOfMemory, TestExpectedEqual, TestUnexpectedResult }!void {
    try std.testing.expect(!test_env.parse_ast.hasErrors());

    const diagnostics = try test_env.module_env.getDiagnostics();
    defer test_env.gpa.free(diagnostics);
    try std.testing.expectEqual(@as(usize, 0), diagnostics.len);

    try std.testing.expectEqual(expected_count, test_env.checker.problems.problems.items.len);
    for (test_env.checker.problems.problems.items) |problem| {
        if (problem != .comptime_condition) return error.TestUnexpectedResult;
    }
}

fn expectOnlyUnreachableCodeWarning(test_env: *TestEnv) error{ OutOfMemory, TestExpectedEqual, TestUnexpectedResult }!void {
    try std.testing.expect(!test_env.parse_ast.hasErrors());

    const diagnostics = try test_env.module_env.getDiagnostics();
    defer test_env.gpa.free(diagnostics);
    try std.testing.expectEqual(@as(usize, 1), diagnostics.len);
    try std.testing.expect(diagnostics[0] == .unreachable_code);

    try std.testing.expectEqual(@as(usize, 0), test_env.checker.problems.problems.items.len);
}

fn countPatternExtractionRoots(roots: []const hoist_roots.SelectedHoistedRoot) usize {
    var count: usize = 0;
    for (roots) |root| {
        switch (root.body) {
            .pattern_extraction => count += 1,
            .expr, .pattern_validation, .pattern_error, .valueless_binding => {},
        }
    }
    return count;
}

fn countMatchExprRoots(test_env: *const TestEnv) usize {
    var count: usize = 0;
    for (test_env.checker.selectedHoistedRoots()) |root| {
        switch (test_env.checker.cir.store.getExpr(root.expr)) {
            .e_match => count += 1,
            .e_lookup_local,
            .e_lookup_external,
            .e_lookup_associated_local,
            .e_lookup_associated,
            .e_lookup_associated_resolved,
            .e_lookup_required,
            .e_str_segment,
            .e_bytes_literal,
            .e_num,
            .e_num_from_numeral,
            .e_frac_f32,
            .e_frac_f64,
            .e_dec,
            .e_dec_small,
            .e_typed_int,
            .e_typed_frac,
            .e_typed_num_from_numeral,
            .e_empty_list,
            .e_empty_record,
            .e_zero_argument_tag,
            .e_runtime_error,
            .e_ellipsis,
            .e_anno_only,
            .e_derived_method,
            .e_crash,
            .e_closure,
            .e_lambda,
            .e_hosted_lambda,
            .e_str,
            .e_list,
            .e_tuple,
            .e_block,
            .e_if,
            .e_call,
            .e_method_call,
            .e_dispatch_call,
            .e_record,
            .e_tag,
            .e_nominal,
            .e_nominal_external,
            .e_binop,
            .e_unary_minus,
            .e_field_access,
            .e_interpolation,
            .e_structural_eq,
            .e_structural_hash,
            .e_method_eq,
            .e_type_method_call,
            .e_type_dispatch_call,
            .e_tuple_access,
            .e_dbg,
            .e_expect_err,
            .e_expect,
            .e_for,
            .e_return,
            .e_break,
            .e_run_low_level,
            => {},
            .e_deferred_import_ref => std.debug.panic("compiler invariant violated: deferred import reference reached a stage that runs after import resolution", .{}),
        }
    }
    return count;
}

fn countExprRootsByTag(test_env: *const TestEnv, tag: std.meta.Tag(CIR.Expr)) usize {
    var count: usize = 0;
    for (test_env.checker.selectedHoistedRoots()) |root| {
        if (std.meta.activeTag(test_env.checker.cir.store.getExpr(root.expr)) == tag) count += 1;
    }
    return count;
}

test "hoist roots are not selected for local values indirectly depending on function arguments" {
    var test_env = try TestEnv.init("Test",
        \\main = |arg| {
        \\    x = arg + 1.I64
        \\    y = x + 1.I64
        \\    y
        \\}
    );
    defer test_env.deinit();

    try test_env.assertNoErrors();
    try std.testing.expectEqual(@as(usize, 0), test_env.checker.selectedHoistedRoots().len);
}

test "hoist roots are not selected for branch-local binding dependencies" {
    var test_env = try TestEnv.init("Test",
        \\main = |arg| {
        \\    input : [A(I64), B]
        \\    input = if arg == 0.I64 {
        \\        A(41.I64)
        \\    } else {
        \\        B
        \\    }
        \\    value = match input {
        \\        A(n) => {
        \\            x = n + 1.I64
        \\            x
        \\        }
        \\        B => 0.I64
        \\    }
        \\    value
        \\}
    );
    defer test_env.deinit();

    try test_env.assertNoErrors();
    for (test_env.checker.selectedHoistedRoots()) |root| {
        try std.testing.expectEqual(@as(?CIR.Pattern.Idx, null), root.pattern.get());
    }
}

test "hoist roots are not selected for mutable local dependencies" {
    var test_env = try TestEnv.init("Test",
        \\main = |_| {
        \\    var $x = 41.I64
        \\    y = $x + 1.I64
        \\    y
        \\}
    );
    defer test_env.deinit();

    try test_env.assertNoErrors();
    try std.testing.expectEqual(@as(usize, 0), test_env.checker.selectedHoistedRoots().len);
}

test "hoist roots are not selected for observable debug expressions" {
    var test_env = try TestEnv.init("Test",
        \\main = |_| {
        \\    dbg 1.I64
        \\    0.I64
        \\}
    );
    defer test_env.deinit();

    try test_env.assertNoErrors();
    try std.testing.expectEqual(@as(usize, 0), test_env.checker.selectedHoistedRoots().len);
}

test "hoist roots selected after observable effects in blocks match those without the effect" {
    var with_dbg = try TestEnv.init("Test",
        \\main = |arg| {
        \\    before = 1.I64 + 2.I64
        \\    dbg 0.I64
        \\    after = 3.I64 + 4.I64
        \\    before + after + arg
        \\}
    );
    defer with_dbg.deinit();

    var without_dbg = try TestEnv.init("Test",
        \\main = |arg| {
        \\    before = 1.I64 + 2.I64
        \\    after = 3.I64 + 4.I64
        \\    before + after + arg
        \\}
    );
    defer without_dbg.deinit();

    try with_dbg.assertNoErrors();
    try without_dbg.assertNoErrors();
    try std.testing.expectEqual(@as(usize, 3), countExprRootsByTag(&without_dbg, .e_dispatch_call));
    try std.testing.expectEqual(
        countExprRootsByTag(&without_dbg, .e_dispatch_call),
        countExprRootsByTag(&with_dbg, .e_dispatch_call),
    );
}

test "refutable destructure after an effect selects validation root" {
    var test_env = try TestEnv.init("Test",
        \\main = |_| {
        \\    dbg 0.I64
        \\    Ok(_) = List.get([1], 0)
        \\    Ok({})
        \\}
    );
    defer test_env.deinit();

    const roots = test_env.checker.selectedHoistedRoots();
    try std.testing.expectEqual(@as(usize, 1), roots.len);
    const validation = switch (roots[0].body) {
        .pattern_validation => |validation| validation,
        .expr, .pattern_extraction, .pattern_error, .valueless_binding => return error.ExpectedPatternValidationRoot,
    };
    try std.testing.expectEqual(roots[0].expr, validation.base_expr);
}

test "hoist roots with non-concrete compile-time types are pruned" {
    var test_env = try TestEnv.init("Test",
        \\main = |arg| {
        \\    x = []
        \\    _y = x
        \\    arg
        \\}
    );
    defer test_env.deinit();

    try test_env.assertNoErrors();
    try std.testing.expectEqual(@as(usize, 0), test_env.checker.selectedHoistedRoots().len);
}

test "hoist block roots admit non-concrete transient internal locals" {
    var test_env = try TestEnv.init("Test",
        \\main = |arg| {
        \\    _ = [
        \\        {
        \\            x = []
        \\            List.len(x).to_i64_wrap()
        \\        },
        \\        arg,
        \\    ]
        \\    arg
        \\}
    );
    defer test_env.deinit();

    try test_env.assertNoErrors();
    try std.testing.expectEqual(@as(usize, 1), test_env.checker.selectedHoistedRoots().len);
}

test "hoist block roots admit non-concrete transient destructure binders" {
    var test_env = try TestEnv.init("Test",
        \\main = |arg| {
        \\    _ = [
        \\        {
        \\            { xs } = { xs: [] }
        \\            List.len(xs).to_i64_wrap()
        \\        },
        \\        arg,
        \\    ]
        \\    arg
        \\}
    );
    defer test_env.deinit();

    try test_env.assertNoErrors();
    try std.testing.expectEqual(@as(usize, 1), test_env.checker.selectedHoistedRoots().len);
}

test "hoist match roots admit non-concrete transient contextual binders" {
    var test_env = try TestEnv.init("Test",
        \\main = |arg| {
        \\    _ = [
        \\        match [] {
        \\            xs => List.len(xs).to_i64_wrap()
        \\        },
        \\        arg,
        \\    ]
        \\    arg
        \\}
    );
    defer test_env.deinit();

    try expectOnlyComptimeConditionWarnings(&test_env, 1);
    try std.testing.expectEqual(@as(usize, 1), test_env.checker.selectedHoistedRoots().len);
}

test "hoist roots admit non-concrete transient dependencies" {
    var test_env = try TestEnv.init("Test",
        \\main = |_| {
        \\    x = []
        \\    y = List.len(x).to_i64_wrap()
        \\    y
        \\}
    );
    defer test_env.deinit();

    try test_env.assertNoErrors();
    try std.testing.expectEqual(@as(usize, 1), test_env.checker.selectedHoistedRoots().len);
}

test "hoist roots depending on pruned custom literal roots are pruned" {
    var test_env = try TestEnv.init("Test",
        \\Picky := [Picky(Numeral)].{
        \\    from_numeral : Numeral -> Try(Picky, [InvalidNumeral(Str)])
        \\    from_numeral = |numeral| Ok(Picky(numeral))
        \\}
        \\
        \\main = |_| {
        \\    x : Picky
        \\    x = 42
        \\    y = match x {
        \\        Picky(_) => 7.I64
        \\    }
        \\    y
        \\}
    );
    defer test_env.deinit();

    try test_env.assertNoErrors();
    try std.testing.expectEqual(@as(usize, 0), test_env.checker.selectedHoistedRoots().len);
}

test "hoist roots are not selected inside ordinary top-level constants" {
    var test_env = try TestEnv.init("Test",
        \\value = {
        \\    x = 41.I64
        \\    y = x + 1.I64
        \\    y
        \\}
    );
    defer test_env.deinit();

    try test_env.assertNoErrors();
    try std.testing.expectEqual(@as(usize, 0), test_env.checker.selectedHoistedRoots().len);
}

test "hoist roots are not selected inside top-level expects" {
    var test_env = try TestEnv.init("Test",
        \\expensive = |n| n + 1.I64
        \\
        \\expect {
        \\    result = expensive(41.I64)
        \\    result == 42.I64
        \\}
    );
    defer test_env.deinit();

    try test_env.assertNoErrors();
    // repro for https://github.com/roc-lang/roc/issues/9747
    try std.testing.expectEqual(@as(usize, 0), test_env.checker.selectedHoistedRoots().len);
}

test "guarded hoist roots are selected for runtime-controlled branch bodies" {
    var test_env = try TestEnv.init("Test",
        \\main = |arg| {
        \\    if arg == 0.I64 {
        \\        1.I64 + 2.I64
        \\    } else {
        \\        arg
        \\    }
        \\}
    );
    defer test_env.deinit();

    try test_env.assertNoErrors();
    const roots = test_env.checker.selectedHoistedRoots();
    try std.testing.expectEqual(@as(usize, 1), roots.len);
    try std.testing.expect(roots[0].guarded);
}

test "guarded function-typed destructure binders are not selected as callable roots" {
    var test_env = try TestEnv.init("Test",
        \\main = |arg| {
        \\    if arg == 0.I64 {
        \\        (f, _) = (|n| n + 1.I64, 0.I64)
        \\        f(arg)
        \\    } else {
        \\        arg
        \\    }
        \\}
    );
    defer test_env.deinit();

    try test_env.assertNoErrors();
    for (test_env.checker.selectedHoistedRoots()) |root| {
        try std.testing.expect(root.value_kind != .callable_binding);
    }
}

test "hoist roots selected for whole closed conditional expressions" {
    var test_env = try TestEnv.init("Test",
        \\main = |_| if 1.I64 == 1.I64 {
        \\    1.I64 + 2.I64
        \\} else {
        \\    3.I64 + 4.I64
        \\}
    );
    defer test_env.deinit();

    try expectOnlyComptimeConditionWarnings(&test_env, 1);
    const roots = test_env.checker.selectedHoistedRoots();
    try std.testing.expectEqual(@as(usize, 1), roots.len);
    try std.testing.expectEqual(@as(?CIR.Pattern.Idx, null), roots[0].pattern.get());
    try expectExprTag(&test_env, roots[0].expr, .e_if);
}

test "hoist roots are not selected for custom from_numeral conversion roots" {
    var test_env = try TestEnv.init("Test",
        \\Picky := [Picky(Numeral)].{
        \\    from_numeral : Numeral -> Try(Picky, [InvalidNumeral(Str)])
        \\    from_numeral = |numeral| Ok(Picky(numeral))
        \\}
        \\
        \\main = |_| {
        \\    x : Picky
        \\    x = 42
        \\    _ = x
        \\    0.I64
        \\}
    );
    defer test_env.deinit();

    try test_env.assertNoErrors();
    try std.testing.expectEqual(@as(usize, 0), test_env.checker.selectedHoistedRoots().len);
}

test "hoist roots are not selected for custom from_quote conversion roots" {
    var test_env = try TestEnv.init("Test",
        \\Tag := [Tag(Str)].{
        \\    from_quote : Str -> Try(Tag, [BadQuotedBytes(Str)])
        \\    from_quote = |str| Ok(Tag(str))
        \\}
        \\
        \\main = |_| {
        \\    x : Tag
        \\    x = "Roc"
        \\    _ = x
        \\    0.I64
        \\}
    );
    defer test_env.deinit();

    try test_env.assertNoErrors();
    try std.testing.expectEqual(@as(usize, 0), test_env.checker.selectedHoistedRoots().len);
}

test "hoist roots select the pure receiver binding of an effectful static dispatch call, never the call" {
    // The receiver's type is known, so the method resolves before the call
    // is finished checking and the call is effectful from the start, exactly
    // like the plain call `Foo.show!(foo)`. The pure receiver binding is
    // still a root of its own; the effectful call is not one.
    var test_env = try TestEnv.init("Test",
        \\Foo := { x: I64 }.{
        \\    show! : Foo => I64
        \\    show! = |_self| 41.I64
        \\}
        \\
        \\main! = |_| {
        \\    foo : Foo
        \\    foo = { x: 42.I64 }
        \\    y = foo.show!()
        \\    _ = y
        \\    {}
        \\}
    );
    defer test_env.deinit();

    try test_env.assertNoErrors();
    const roots = test_env.checker.selectedHoistedRoots();
    try std.testing.expectEqual(@as(usize, 1), roots.len);
    const root_region = test_env.module_env.store.getExprRegion(roots[0].expr);
    try std.testing.expectEqualStrings("{ x: 42.I64 }", test_env.module_env.getSource(root_region));
    try std.testing.expect(roots[0].pattern != .none);
}

test "issue 12954: hoist roots exclude annotated recursive effectful calls" {
    // A recursive call's body-inference contribution must not make the call
    // eligible for compile-time execution.
    var test_env = try TestEnv.init("Test",
        \\effect! : () => {}
        \\effect! = || {}
        \\
        \\forever! : () => {}
        \\forever! = || {
        \\    effect!()
        \\    forever!()
        \\}
    );
    defer test_env.deinit();

    try test_env.assertNoErrors();
    try std.testing.expectEqual(@as(usize, 0), test_env.checker.selectedHoistedRoots().len);
}

test "hoist roots are not selected when an effectful function argument is called" {
    // Repro for https://github.com/roc-lang/roc/issues/10154
    var test_env = try TestEnv.init("Test",
        \\effect! : () => I64
        \\effect! = || 42.I64
        \\
        \\call! = |effect_arg!| effect_arg!()
        \\
        \\main! = |runtime| {
        \\    value = call!(effect!)
        \\    value + runtime
        \\}
    );
    defer test_env.deinit();

    try test_env.assertNoErrors();
    try std.testing.expectEqual(@as(usize, 0), test_env.checker.selectedHoistedRoots().len);
}

test "hoist roots remain selectable when a pure function argument is called" {
    var test_env = try TestEnv.init("Test",
        \\pure : () -> I64
        \\pure = || 42.I64
        \\
        \\call! = |function| function()
        \\
        \\main! = |runtime| {
        \\    value = call!(pure)
        \\    value + runtime
        \\}
    );
    defer test_env.deinit();

    try test_env.assertNoErrors();
    try std.testing.expectEqual(@as(usize, 1), test_env.checker.selectedHoistedRoots().len);
}

test "hoist roots are not selected through transitive function effect dependencies" {
    var test_env = try TestEnv.init("Test",
        \\effect! : () => I64
        \\effect! = || 42.I64
        \\
        \\call_once! = |effect_arg!| effect_arg!()
        \\call_transitively! = |effect_arg!| call_once!(effect_arg!)
        \\
        \\main! = |runtime| {
        \\    value = call_transitively!(effect!)
        \\    value + runtime
        \\}
    );
    defer test_env.deinit();

    try test_env.assertNoErrors();
    try std.testing.expectEqual(@as(usize, 0), test_env.checker.selectedHoistedRoots().len);
}

test "hoist roots resolve function effect dependencies through a recursive group" {
    var test_env = try TestEnv.init("Test",
        \\effect! : () => I64
        \\effect! = || 42.I64
        \\
        \\first! = |n, effect_arg!| {
        \\    if n == 0.U64 effect_arg!() else second!(n - 1.U64, effect_arg!)
        \\}
        \\second! = |n, effect_arg!| {
        \\    if n == 0.U64 0.I64 else first!(n - 1.U64, effect_arg!)
        \\}
        \\
        \\main! = |runtime| {
        \\    value = second!(1.U64, effect!)
        \\    value + runtime
        \\}
    );
    defer test_env.deinit();

    try test_env.assertNoErrors();
    try std.testing.expectEqual(@as(usize, 0), test_env.checker.selectedHoistedRoots().len);
}

test "hoist roots preserve function effect dependencies across modules" {
    var helper_env = try TestEnv.init("Helper",
        \\call! = |effect_arg!| effect_arg!()
    );
    defer helper_env.deinit();
    try helper_env.assertNoErrors();

    var test_env = try TestEnv.initWithImport("Test",
        \\import Helper
        \\
        \\effect! : () => I64
        \\effect! = || 42.I64
        \\
        \\main! = |runtime| {
        \\    value = Helper.call!(effect!)
        \\    value + runtime
        \\}
    , "Helper", &helper_env);
    defer test_env.deinit();

    try test_env.assertNoErrors();
    try std.testing.expectEqual(@as(usize, 0), test_env.checker.selectedHoistedRoots().len);
}

test "hoist roots are not selected for dict pseudo-seed dependent values" {
    var test_env = try TestEnv.init("Test",
        \\main! = || {
        \\    dict = Dict.single("a", "b")
        \\    _ = Dict.get(dict, "a")
        \\    {}
        \\}
    );
    defer test_env.deinit();

    try test_env.assertNoErrors();
    try std.testing.expectEqual(@as(usize, 0), test_env.checker.selectedHoistedRoots().len);
}

test "issue 11731 - unit closure preserves runtime dependency" {
    var test_env = try TestEnv.init("Test",
        \\choose = |hay| {
        \\    contains = |{}| Str.contains(hay, "99")
        \\    if contains({}) { hay } else { "free" }
        \\}
    );
    defer test_env.deinit();

    try test_env.assertNoErrors();
    try std.testing.expectEqual(@as(usize, 0), countExprRootsByTag(&test_env, .e_call));
}

test "issue 11731 - match scrutinee preserves runtime dependency" {
    var test_env = try TestEnv.init("Test",
        \\choose = |hay| {
        \\    contains = |n| Str.contains(hay, n)
        \\    match contains("99") {
        \\        True => hay
        \\        False => "free"
        \\    }
        \\}
    );
    defer test_env.deinit();

    try test_env.assertNoErrors();
    try std.testing.expectEqual(@as(usize, 0), countExprRootsByTag(&test_env, .e_call));
}

test "issue 11731 - match guard preserves runtime dependency" {
    var test_env = try TestEnv.init("Test",
        \\choose = |hay| {
        \\    contains = |n| Str.contains(hay, n)
        \\    match hay {
        \\        _ if contains("99") => "full"
        \\        _ => "free"
        \\    }
        \\}
    );
    defer test_env.deinit();

    try test_env.assertNoErrors();
    try std.testing.expectEqual(@as(usize, 0), countExprRootsByTag(&test_env, .e_call));
}

test "issue 11731 - binding aliases preserves runtime dependency" {
    var test_env = try TestEnv.init("Test",
        \\choose = |hay| {
        \\    contains = |n| Str.contains(hay, n)
        \\    found = contains("99")
        \\    alias = found
        \\    if alias { hay } else { "free" }
        \\}
    );
    defer test_env.deinit();

    try test_env.assertNoErrors();
    try std.testing.expectEqual(@as(usize, 0), countExprRootsByTag(&test_env, .e_call));
}

test "issue 11731 - destructured binding preserves runtime dependency" {
    var test_env = try TestEnv.init("Test",
        \\choose = |hay| {
        \\    contains = |n| Str.contains(hay, n)
        \\    (found, extra) = (contains("99"), "free")
        \\    if found { hay } else { extra }
        \\}
    );
    defer test_env.deinit();

    try test_env.assertNoErrors();
    try std.testing.expectEqual(@as(usize, 0), countExprRootsByTag(&test_env, .e_call));
}

test "issue 11731 - transitive helper preserves runtime dependency" {
    var test_env = try TestEnv.init("Test",
        \\choose = |hay| {
        \\    contains = |n| Str.contains(hay, n)
        \\    helper = |n| contains(n)
        \\    if helper("99") { hay } else { "free" }
        \\}
    );
    defer test_env.deinit();

    try test_env.assertNoErrors();
    try std.testing.expectEqual(@as(usize, 0), countExprRootsByTag(&test_env, .e_call));
}

test "issue 11731 - recursive helper preserves runtime dependency" {
    var test_env = try TestEnv.init("Test",
        \\choose = |hay| {
        \\    helper = |n| if n == 0.U8 { Str.contains(hay, "99") } else { helper(n - 1) }
        \\    if helper(2.U8) { hay } else { "free" }
        \\}
    );
    defer test_env.deinit();

    try test_env.assertNoErrors();
    try std.testing.expectEqual(@as(usize, 0), countExprRootsByTag(&test_env, .e_call));
}

test "issue 11731 - combined helpers preserves runtime dependency" {
    var test_env = try TestEnv.init("Test",
        \\choose = |hay| {
        \\    contains = |n| Str.contains(hay, n)
        \\    closed = |n| Str.contains("999", n)
        \\    if (contains("99"), closed("99")) == (True, True) { hay } else { "free" }
        \\}
    );
    defer test_env.deinit();

    try test_env.assertNoErrors();
}

test "issue 11731 - closed helper still warns" {
    var test_env = try TestEnv.init("Test",
        \\choose = |hay| {
        \\    contains = |n| Str.contains("999", n)
        \\    if contains("99") { hay } else { "free" }
        \\}
    );
    defer test_env.deinit();

    try test_env.assertTypeErrorTitles(&.{"Unconditional Condition"});
    try std.testing.expectEqual(@as(usize, 1), countExprRootsByTag(&test_env, .e_call));
}

test "issue 11731 - closed helper binding aliases still warns" {
    var test_env = try TestEnv.init("Test",
        \\choose = |hay| {
        \\    contains = |n| Str.contains("999", n)
        \\    found = contains("99")
        \\    alias = found
        \\    if alias { hay } else { "free" }
        \\}
    );
    defer test_env.deinit();

    try test_env.assertTypeErrorTitles(&.{"Unconditional Condition"});
}

test "issue 11731 - closed helper destructure still warns" {
    var test_env = try TestEnv.init("Test",
        \\choose = |hay| {
        \\    contains = |n| Str.contains("999", n)
        \\    (found, extra) = (contains("99"), "free")
        \\    if found { hay } else { extra }
        \\}
    );
    defer test_env.deinit();

    try test_env.assertTypeErrorTitles(&.{"Unconditional Condition"});
}

test "issue 11731 - closed recursive helper still warns" {
    var test_env = try TestEnv.init("Test",
        \\choose = |hay| {
        \\    helper = |n| if n == 0.U8 { True } else { helper(n - 1) }
        \\    if helper(2.U8) { hay } else { "free" }
        \\}
    );
    defer test_env.deinit();

    try test_env.assertTypeErrorTitles(&.{"Unconditional Condition"});
    try std.testing.expectEqual(@as(usize, 1), countExprRootsByTag(&test_env, .e_call));
}

test "issue 11731 - closed helper match scrutinee still warns" {
    var test_env = try TestEnv.init("Test",
        \\choose = |hay| {
        \\    contains = |n| Str.contains("999", n)
        \\    match contains("99") {
        \\        True => hay
        \\        False => "free"
        \\    }
        \\}
    );
    defer test_env.deinit();

    try test_env.assertTypeErrorTitles(&.{"Unconditional Condition"});
    try std.testing.expectEqual(@as(usize, 1), countExprRootsByTag(&test_env, .e_call));
}

test "issue 11731 - closed helper guard still warns" {
    var test_env = try TestEnv.init("Test",
        \\choose = |hay| {
        \\    contains = |n| Str.contains("999", n)
        \\    match hay {
        \\        _ if contains("99") => "full"
        \\        _ => "free"
        \\    }
        \\}
    );
    defer test_env.deinit();

    try test_env.assertTypeErrorTitles(&.{"Unconditional Condition"});
}

test "issue 11731 - subsumed condition still warns" {
    var test_env = try TestEnv.init("Test",
        \\choose = |hay| {
        \\    contains = |n| Str.contains("999", n)
        \\    result = if contains("99") { "full" } else { "free" }
        \\    Str.concat(result, hay)
        \\}
    );
    defer test_env.deinit();

    try test_env.assertTypeErrorTitles(&.{"Unconditional Condition"});
    try std.testing.expectEqual(@as(usize, 1), countExprRootsByTag(&test_env, .e_if));
}

test "issue 11731 - suppressed branch condition still warns" {
    var test_env = try TestEnv.init("Test",
        \\choose = |hay| {
        \\    contains = |n| Str.contains("999", n)
        \\    if hay == "runtime" {
        \\        if contains("99") { hay } else { "free" }
        \\    } else { hay }
        \\}
    );
    defer test_env.deinit();

    try test_env.assertTypeErrorTitles(&.{"Unconditional Condition"});
}

test "issue 11731 - combined closed helpers still warns" {
    var test_env = try TestEnv.init("Test",
        \\choose = |hay| {
        \\    first = |n| Str.contains("999", n)
        \\    second = |n| Str.contains("111", n)
        \\    if (first("99"), second("11")) == (True, True) { hay } else { "free" }
        \\}
    );
    defer test_env.deinit();

    try test_env.assertTypeErrorTitles(&.{"Unconditional Condition"});
}

test "issue 11731 - independent conditions keep their own promotion proof" {
    const source =
        \\choose = |hay| {
        \\    runtime = |n| Str.contains(hay, n)
        \\    closed = |n| Str.contains("999", n)
        \\    first = if runtime("99") { hay } else { "free" }
        \\    if closed("99") { first } else { hay }
        \\}
    ;
    var test_env = try TestEnv.init("Test", source);
    defer test_env.deinit();

    try test_env.assertTypeErrorTitles(&.{"Unconditional Condition"});
    const warning = test_env.checker.problems.problems.items[0].comptime_condition;
    try std.testing.expectEqualStrings("closed(\"99\")", source[warning.region.start.offset..warning.region.end.offset]);
}

test "issue 11731 - repeated binding dependencies share proof storage" {
    const gpa = std.testing.allocator;
    var small_proof_count: usize = 0;
    for ([_]usize{ 1, 128 }) |alias_count| {
        var source: std.ArrayList(u8) = .empty;
        defer source.deinit(gpa);
        try source.appendSlice(gpa,
            \\choose = |hay| {
            \\    runtime = |n| Str.contains(hay, n)
            \\    closed = |n| Str.contains("999", n)
            \\    v0 = (runtime("99"), closed("99")) == (True, True)
            \\
        );
        for (0..alias_count) |i| {
            const line = try std.fmt.allocPrint(gpa, "    v{d} = (v{d}, v{d}) == (True, True)\n", .{ i + 1, i, i });
            defer gpa.free(line);
            try source.appendSlice(gpa, line);
        }
        const ending = try std.fmt.allocPrint(gpa, "    if v{d} {{ hay }} else {{ \"free\" }}\n}}", .{alias_count});
        defer gpa.free(ending);
        try source.appendSlice(gpa, ending);
        var test_env = try TestEnv.init("Test", source.items);
        defer test_env.deinit();

        try test_env.assertNoErrors();
        const proof_count = test_env.checker.hoist_promotion_dependencies.items.len;
        if (alias_count == 1) {
            small_proof_count = proof_count;
            try std.testing.expect(small_proof_count > 0);
        } else {
            try std.testing.expectEqual(small_proof_count, proof_count);
        }
    }
}

test "issue 11731 - recursive condition inside captured helper does not warn" {
    inline for (.{ "", "    helper : U8 -> Bool\n" }) |annotation| {
        var test_env = try TestEnv.init("Test",
            \\choose = |hay| {
            \\
        ++ annotation ++
            \\    helper = |n| {
            \\        if n == 0.U8 { Str.contains(hay, "99") } else {
            \\            if helper(0.U8) { True } else { False }
            \\        }
            \\    }
            \\    if helper(1.U8) { hay } else { "free" }
            \\}
        );
        defer test_env.deinit();

        try test_env.assertNoErrors();
        try std.testing.expectEqual(@as(usize, 0), test_env.checker.promotedLocalProcedures().len);
        try std.testing.expectEqual(@as(usize, 0), countExprRootsByTag(&test_env, .e_call));
    }
}

test "issue 11731 - nested helper records reference to enclosing captured helper" {
    var test_env = try TestEnv.init("Test",
        \\choose = |hay| {
        \\    outer = |n| {
        \\        inner = |m| outer(m)
        \\        if n == 0.U8 { Str.contains(hay, "99") } else {
        \\            if inner(0.U8) { True } else { False }
        \\        }
        \\    }
        \\    if outer(1.U8) { hay } else { "free" }
        \\}
    );
    defer test_env.deinit();

    try test_env.assertNoErrors();
    try std.testing.expectEqual(@as(usize, 0), test_env.checker.promotedLocalProcedures().len);
    try std.testing.expectEqual(@as(usize, 0), countExprRootsByTag(&test_env, .e_call));
}

test "issue 11731 - recursive condition inside closed helper still warns" {
    inline for (.{ "", "    helper : U8 -> Bool\n" }) |annotation| {
        var test_env = try TestEnv.init("Test",
            \\choose = |hay| {
            \\
        ++ annotation ++
            \\    helper = |n| {
            \\        if n == 0.U8 { True } else {
            \\            if helper(0.U8) { True } else { False }
            \\        }
            \\    }
            \\    if helper(1.U8) { hay } else { "free" }
            \\}
        );
        defer test_env.deinit();

        try test_env.assertTypeErrorTitles(&.{ "Unconditional Condition", "Unconditional Condition" });
        try std.testing.expectEqual(@as(usize, 1), test_env.checker.promotedLocalProcedures().len);
    }
}

test "issue 11731 - nested closed helpers retain recursive promotion" {
    var test_env = try TestEnv.init("Test",
        \\choose = |hay| {
        \\    outer = |n| {
        \\        inner = |m| outer(m)
        \\        if n == 0.U8 { True } else {
        \\            if inner(0.U8) { True } else { False }
        \\        }
        \\    }
        \\    if outer(1.U8) { hay } else { "free" }
        \\}
    );
    defer test_env.deinit();

    try test_env.assertTypeErrorTitles(&.{ "Unconditional Condition", "Unconditional Condition" });
    try std.testing.expectEqual(@as(usize, 2), test_env.checker.promotedLocalProcedures().len);
}

test "issue 11993 - condition dispatching to a rejected capturing local method does not warn" {
    var test_env = try TestEnv.init("Test",
        \\choose = |hay| {
        \\    offset = 1
        \\    Counter := { count : U64 }.{
        \\        value = |counter| counter.count + offset
        \\    }
        \\    counter = Counter.{ count: 0 }
        \\    if counter.value() == 2 { hay } else { "free" }
        \\}
    );
    defer test_env.deinit();

    try test_env.assertTypeErrorTitles(&.{"Method Captures a Local Value"});
}

test "issue 11993 - comparison dispatching to a rejected capturing local is_eq does not warn" {
    var test_env = try TestEnv.init("Test",
        \\choose = |hay| {
        \\    offset = 1
        \\    Counter := { count : U64 }.{
        \\        is_eq = |a, b| a.count + offset == b.count
        \\    }
        \\    if Counter.{ count: 0 } == Counter.{ count: 1 } { hay } else { "free" }
        \\}
    );
    defer test_env.deinit();

    try test_env.assertTypeErrorTitles(&.{"Method Captures a Local Value"});
}

test "issue 11993 - condition dispatching to a promoted local method still warns" {
    var test_env = try TestEnv.init("Test",
        \\choose = |hay| {
        \\    Counter := { count : U64 }.{
        \\        value = |counter| counter.count + 1
        \\    }
        \\    counter = Counter.{ count: 0 }
        \\    if counter.value() == 2 { hay } else { "free" }
        \\}
    );
    defer test_env.deinit();

    try test_env.assertTypeErrorTitles(&.{"Unconditional Condition"});
    try std.testing.expectEqual(@as(usize, 1), test_env.checker.promotedLocalProcedures().len);
}

test "issue 11993 - condition through a helper whose evidence is a rejected capturing local method does not warn" {
    var test_env = try TestEnv.init("Test",
        \\choose = |hay| {
        \\    offset = 1
        \\    Counter := { count : U64 }.{
        \\        value = |counter| counter.count + offset
        \\    }
        \\    get = |c| c.value()
        \\    if get(Counter.{ count: 0 }) == 2 { hay } else { "free" }
        \\}
    );
    defer test_env.deinit();

    try test_env.assertTypeErrorTitles(&.{"Method Captures a Local Value"});
}

test "issue 11993 - condition through a helper whose evidence is a promoted local method still warns" {
    var test_env = try TestEnv.init("Test",
        \\choose = |hay| {
        \\    Counter := { count : U64 }.{
        \\        value = |counter| counter.count
        \\    }
        \\    get = |c| c.value()
        \\    if get(Counter.{ count: 0 }) == 2 { hay } else { "free" }
        \\}
    );
    defer test_env.deinit();

    try test_env.assertTypeErrorTitles(&.{"Unconditional Condition"});
}

test "issue 11993 - structural comparison whose component is_eq is a rejected capturing method does not warn" {
    var test_env = try TestEnv.init("Test",
        \\choose = |hay| {
        \\    offset = 1
        \\    Counter := { count : U64 }.{
        \\        is_eq = |a, b| a.count + offset == b.count
        \\    }
        \\    if { c: Counter.{ count: 0 } } == { c: Counter.{ count: 1 } } { hay } else { "free" }
        \\}
    );
    defer test_env.deinit();

    try test_env.assertTypeErrorTitles(&.{"Method Captures a Local Value"});
}

test "issue 11993 - structural comparison whose component is_eq is promoted still warns" {
    var test_env = try TestEnv.init("Test",
        \\choose = |hay| {
        \\    Counter := { count : U64 }.{
        \\        is_eq = |a, b| a.count + 1 == b.count
        \\    }
        \\    if { c: Counter.{ count: 0 } } == { c: Counter.{ count: 1 } } { hay } else { "free" }
        \\}
    );
    defer test_env.deinit();

    try test_env.assertTypeErrorTitles(&.{"Unconditional Condition"});
}

test "issue 11993 - method bound to a capturing local function is rejected and does not warn" {
    var test_env = try TestEnv.init("Test",
        \\choose = |hay| {
        \\    offset = 1
        \\    helper = |c| c.count + offset
        \\    alias = helper
        \\    Counter := { count : U64 }.{
        \\        value = alias
        \\    }
        \\    if Counter.{ count: 0 }.value() == 2 { hay } else { "free" }
        \\}
    );
    defer test_env.deinit();

    try test_env.assertTypeErrorTitles(&.{"Method Captures a Local Value"});
}

test "issue 11993 - method bound to a promoted local function still warns" {
    var test_env = try TestEnv.init("Test",
        \\choose = |hay| {
        \\    helper = |c| c.count + 1
        \\    alias = helper
        \\    Counter := { count : U64 }.{
        \\        value = alias
        \\    }
        \\    if Counter.{ count: 0 }.value() == 2 { hay } else { "free" }
        \\}
    );
    defer test_env.deinit();

    try test_env.assertTypeErrorTitles(&.{"Unconditional Condition"});
}

test "issue 11993 - generic is_eq whose evidence is a rejected capturing local is_eq does not warn" {
    var test_env = try TestEnv.init("Test",
        \\Wrap(a) := { inner : a }.{
        \\    is_eq = |x, y| x.inner == y.inner
        \\}
        \\
        \\choose = |hay| {
        \\    offset = 1
        \\    Counter := { count : U64 }.{
        \\        is_eq = |a, b| a.count + offset == b.count
        \\    }
        \\    if Wrap.{ inner: Counter.{ count: 0 } } == Wrap.{ inner: Counter.{ count: 1 } } { hay } else { "free" }
        \\}
    );
    defer test_env.deinit();

    try test_env.assertTypeErrorTitles(&.{"Method Captures a Local Value"});
}

test "hoist roots exclude a recursive call of an annotated effectful function" {
    var test_env = try TestEnv.init("Test",
        \\echo! : Str => {}
        \\echo! = |_| {}
        \\
        \\forever! : () => {}
        \\forever! = || {
        \\    echo!("again")
        \\    forever!()
        \\}
    );
    defer test_env.deinit();

    try test_env.assertNoErrors();
    try std.testing.expectEqual(@as(usize, 0), test_env.checker.selectedHoistedRoots().len);
}

test "hoist roots exclude a recursive call of an inferred effectful function" {
    var test_env = try TestEnv.init("Test",
        \\echo! : Str => {}
        \\echo! = |_| {}
        \\
        \\loop! = || {
        \\    echo!("again")
        \\    U64.max(loop!(), 1)
        \\}
    );
    defer test_env.deinit();

    try test_env.assertNoErrors();
    try std.testing.expectEqual(@as(usize, 0), test_env.checker.selectedHoistedRoots().len);
}

test "hoist roots exclude mutually recursive calls of effectful functions" {
    var test_env = try TestEnv.init("Test",
        \\echo! : Str => {}
        \\echo! = |_| {}
        \\
        \\ping! : () => U64
        \\ping! = || {
        \\    echo!("ping")
        \\    pong!()
        \\}
        \\
        \\pong! : () => U64
        \\pong! = || {
        \\    echo!("pong")
        \\    ping!()
        \\}
    );
    defer test_env.deinit();

    try test_env.assertNoErrors();
    try std.testing.expectEqual(@as(usize, 0), test_env.checker.selectedHoistedRoots().len);
}

test "hoist roots keep a recursive call of a pure function" {
    var test_env = try TestEnv.init("Test",
        \\count : U64 -> U64
        \\count = |n| if n == 0 0 else count(n - 1)
        \\
        \\main = |arg| {
        \\    x = count(3)
        \\    x + arg
        \\}
    );
    defer test_env.deinit();

    try test_env.assertNoErrors();
    try std.testing.expectEqual(@as(usize, 1), test_env.checker.selectedHoistedRoots().len);
}

// Each caller of `parse_into` chooses the type that "5" is parsed as, so the
// match inspects `Ok(5)` for one caller and `Err(_)` for the other. It must not
// be reported as always inspecting the same value.
test "issue 15297 - match on a value whose type the caller chooses does not warn" {
    var test_env = try TestEnv.init("Test",
        \\parse_into = |fallback| match Json.parse("5") {
        \\    Ok(value) => value
        \\    Err(_) => fallback
        \\}
        \\
        \\number = parse_into(9.U8)
        \\string = parse_into("not a string")
    );
    defer test_env.deinit();

    try test_env.assertNoErrors();
}

test "issue 15297 - condition depending on a type the caller chooses does not warn" {
    inline for (.{
        // Through a binding, a destructure and a helper.
        \\parse_into = |fallback| {
        \\    parsed = Json.parse("5")
        \\    again = parsed
        \\    match again {
        \\        Ok(value) => value
        \\        Err(_) => fallback
        \\    }
        \\}
        ,
        \\parse_into = |fallback| {
        \\    (parsed, _) = (Json.parse("5"), 1.U8)
        \\    match parsed {
        \\        Ok(value) => value
        \\        Err(_) => fallback
        \\    }
        \\}
        ,
        \\parse_into = |fallback| {
        \\    read = |text| Json.parse(text)
        \\    match read("5") {
        \\        Ok(value) => value
        \\        Err(_) => fallback
        \\    }
        \\}
        ,
        // Through the part of a tuple and a record that holds it.
        \\parse_into = |fallback| {
        \\    held = (1.U8, { parsed: Json.parse("5") })
        \\    (_, { parsed }) = held
        \\    match parsed {
        \\        Ok(value) => value
        \\        Err(_) => fallback
        \\    }
        \\}
        ,
        \\parse_into = |fallback| {
        \\    held = { n: 1.U8, parsed: Json.parse("5") }
        \\    match held.parsed {
        \\        Ok(value) => value
        \\        Err(_) => fallback
        \\    }
        \\}
        ,
        // The condition's own type is `Bool` for every caller.
        \\label : a -> Str where [a.Json.Parseable([InvalidJson(Str)])]
        \\label = |_| {
        \\    parsed : Try(a, [InvalidJson(Str)])
        \\    parsed = Json.parse("5")
        \\    if parsed.is_ok() { "yes" } else { "no" }
        \\}
        ,
        \\label : a, Bool -> Str where [a.Json.Parseable([InvalidJson(Str)])]
        \\label = |_, flag| {
        \\    parsed : Try(a, [InvalidJson(Str)])
        \\    parsed = Json.parse("5")
        \\    match flag {
        \\        _ if parsed.is_ok() => "yes"
        \\        _ => "no"
        \\    }
        \\}
        ,
        // The caller chooses for a function inside another.
        \\outer = |text| {
        \\    inner = |fallback| match Json.parse("5") {
        \\        Ok(value) => value
        \\        Err(_) => fallback
        \\    }
        \\    (text, inner(1.U8), inner("s"))
        \\}
        ,
        // The dispatch's receiver is concrete, and the method it selects
        // takes the caller's evidence.
        \\Decoder := [Decoder].{
        \\    decode : Decoder, Str -> Try(a, [InvalidJson(Str)]) where [a.Json.Parseable([InvalidJson(Str)])]
        \\    decode = |_, text| Json.parse(text)
        \\}
        \\
        \\parse_into = |fallback| match Decoder.Decoder.decode("5") {
        \\    Ok(value) => value
        \\    Err(_) => fallback
        \\}
        ,
        // A literal converts to the type the caller chooses.
        \\pick = |x| match 5 {
        \\    6 => x
        \\    other => other
        \\}
        ,
        // `fixed` prints as the nominal type a caller can lift it into.
        \\beside = |c| {
        \\    fixed = Blue
        \\    word = if Str.inspect(fixed) == "Blue" { "plain" } else { "custom" }
        \\    pair = [fixed, c]
        \\    match c {
        \\        Blue => (word, pair)
        \\        Red => (word, pair)
        \\    }
        \\}
    }) |source| {
        var test_env = try TestEnv.init("Test", source);
        defer test_env.deinit();

        try test_env.assertNoErrors();
    }
}

test "issue 15297 - condition with one value for every caller still warns" {
    inline for (.{
        // The item type is the caller's, but the list is empty for each.
        \\pick = |x| match [] {
        \\    [] => [x + 1]
        \\    rest => rest
        \\}
        ,
        \\pick = |x| {
        \\    none = []
        \\    if List.is_empty(none) { [x + 1] } else { none }
        \\}
        ,
        // The parsed type is fixed here.
        \\label = |text| match Json.parse("5") {
        \\    Ok(5.U8) => text
        \\    _ => "other"
        \\}
        ,
        // The helper's own uses choose its type, and this use fixes it.
        \\label = |text| {
        \\    read = |t| Json.parse(t)
        \\    if read("5") == Ok(5.U8) { text } else { "other" }
        \\}
        ,
        // `free` converts to the caller's type, and the condition does not
        // read it.
        \\pick = |x| {
        \\    { found, free } = { found: Str.contains("999", "99"), free: 5 }
        \\    if found { x } else { free }
        \\}
        ,
        \\pick = |x| {
        \\    pair = (Str.contains("999", "99"), 5)
        \\    if pair.0 { x } else { pair.1 }
        \\}
        ,
        \\pick = |x| {
        \\    both = { found: Str.contains("999", "99"), free: 5 }
        \\    if both.found { x } else { both.free }
        \\}
        ,
        \\label = |text| if 1 == 2 { text } else { "x" }
    }) |source| {
        var test_env = try TestEnv.init("Test", source);
        defer test_env.deinit();

        try test_env.assertTypeErrorTitles(&.{"Unconditional Condition"});
    }
}
