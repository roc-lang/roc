//! Type checking of var update calls (design.md "Var Update Calls").
//!
//! Written as a statement, `$x->f(args)` means `$x = $x.f(args)`. Used as a
//! value, it means `{ (returned, $x) = $x.f(args); returned }`. A `?` after
//! the call applies to the method's result before it is stored.

const TestEnv = @import("./TestEnv.zig");

const counter_type =
    \\Counter := { count : U64 }.{
    \\    next : Counter -> (U64, Counter)
    \\    next = |{ count }| (count, { count: count + 1 })
    \\
    \\    bump : Counter -> Counter
    \\    bump = |{ count }| { count: count + 1 }
    \\
    \\    checked_bump : Counter -> Try(Counter, [TooBig])
    \\    checked_bump = |{ count }| if count >= 10 Err(TooBig) else Ok({ count: count + 1 })
    \\
    \\    checked_next : Counter -> Try((U64, Counter), [TooBig])
    \\    checked_next = |{ count }| if count >= 10 Err(TooBig) else Ok((count, { count: count + 1 }))
    \\}
    \\
;

test "var update call: a statement stores the method's result in the var" {
    const source = counter_type ++
        \\f : Counter -> Counter
        \\f = |counter| {
        \\    var $counter = counter
        \\    $counter->bump()
        \\    $counter
        \\}
    ;
    var test_env = try TestEnv.init("Test", source);
    defer test_env.deinit();
    try test_env.assertNoErrors();
}

test "var update call: a value is the first element of the method's pair" {
    const source = counter_type ++
        \\f : Counter -> (U64, Counter)
        \\f = |counter| {
        \\    var $counter = counter
        \\    first = $counter->next()
        \\    (first, $counter)
        \\}
    ;
    var test_env = try TestEnv.init("Test", source);
    defer test_env.deinit();
    try test_env.assertNoErrors();
}

test "var update call: a question mark applies before the result is stored, in both forms" {
    const source = counter_type ++
        \\f : Counter -> Try((U64, Counter), [TooBig])
        \\f = |counter| {
        \\    var $counter = counter
        \\    $counter->checked_bump()?
        \\    first = $counter->checked_next()?
        \\    $counter->checked_bump() ? |_| TooBig
        \\    second = $counter->checked_next() ? |_| TooBig
        \\    Ok((first + second, $counter))
        \\}
    ;
    var test_env = try TestEnv.init("Test", source);
    defer test_env.deinit();
    try test_env.assertNoErrors();
}

test "var update call: a statement whose method returns a pair suggests the value form" {
    const source = counter_type ++
        \\f : Counter -> Counter
        \\f = |counter| {
        \\    var $counter = counter
        \\    $counter->next()
        \\    $counter
        \\}
    ;
    var test_env = try TestEnv.init("Test", source);
    defer test_env.deinit();
    try test_env.assertOneTypeProblemMsgContains("Type Mismatch", "result = $counter->method(args)");
}

test "var update call: a value whose method returns no pair asks for one" {
    const source = counter_type ++
        \\f : Counter -> Counter
        \\f = |counter| {
        \\    var $counter = counter
        \\    bumped = $counter->bump()
        \\    bumped
        \\}
    ;
    var test_env = try TestEnv.init("Test", source);
    defer test_env.deinit();
    try test_env.assertOneTypeProblemMsgContains("Type Mismatch", "a pair whose second element has");
}

test "var update call: the last line of a block is a statement" {
    const source = counter_type ++
        \\f : Counter -> Counter
        \\f = |counter| {
        \\    var $counter = counter
        \\    _ = {
        \\        $counter->bump()
        \\    }
        \\    $counter
        \\}
    ;
    var test_env = try TestEnv.init("Test", source);
    defer test_env.deinit();
    try test_env.assertNoErrors();
}

test "var update call: an immutable binding cannot be updated" {
    const source =
        \\f = |items| {
        \\    items->append(1)
        \\    items
        \\}
    ;
    var test_env = try TestEnv.init("Test", source);
    defer test_env.deinit();
    try test_env.assertOneCanError("Var Update Of Immutable Binding");
}

test "var update call: a field cannot be updated" {
    const source =
        \\f = |record| {
        \\    var $record = record
        \\    $record.items->append(1)
        \\    $record
        \\}
    ;
    var test_env = try TestEnv.init("Test", source);
    defer test_env.deinit();
    try test_env.assertOneCanError("Var Update Of A Field");
}

test "var update call: a var declared in an enclosing function cannot be updated" {
    const source =
        \\f = |items| {
        \\    var $items = items
        \\    add = |_| $items->append(1)
        \\    _ = add
        \\    $items
        \\}
    ;
    var test_env = try TestEnv.init("Test", source);
    defer test_env.deinit();
    try test_env.assertCanErrors(&.{"Var Reassignment Error"});
}
