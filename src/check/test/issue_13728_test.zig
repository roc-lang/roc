//! Regression coverage for https://github.com/roc-lang/roc/issues/13728.
//! An expression-position function generalizes only where its consumer
//! instantiates it. A lambda bound by a mutable `var` is consumed by the
//! binder's own type, which never generalizes, so the binder stays
//! monomorphic; an immutable binding of the same lambda still generalizes.
const std = @import("std");
const TestEnv = @import("TestEnv.zig");

test "issue 13728 - var-bound lambda is not polymorphic" {
    const source =
        \\main = |_| {
        \\    var $f = |x| x
        \\    _a = $f("a")
        \\    _b = $f(1)
        \\    {}
        \\}
    ;
    var env = try TestEnv.init("Test", source);
    defer env.deinit();

    try env.assertTypeErrorTitles(&.{"Type Mismatch"});
}

test "issue 13728 - immutably bound lambda is polymorphic" {
    const source =
        \\main = |_| {
        \\    f = |x| x
        \\    _a = f("a")
        \\    _b = f(1)
        \\    {}
        \\}
    ;
    var env = try TestEnv.init("Test", source);
    defer env.deinit();

    try env.assertNoErrors();
}

test "issue 13728 - literals passed to two calls of a var name the var" {
    const source =
        \\main = |_| {
        \\    var $f = |x| x
        \\    _a = $f("a")
        \\    _b = $f(1)
        \\    {}
        \\}
    ;
    var env = try TestEnv.init("Test", source);
    defer env.deinit();

    try env.assertOneTypeProblemMsgContains("Type Mismatch", "This string literal and a number literal are both passed to `$f`");
    try env.assertOneTypeProblemMsgContains("Type Mismatch", "The number literal is passed to `$f` here:");
    try env.assertOneTypeProblemMsgContains("Type Mismatch", "a mutable variable is never generalized");
}

test "issue 13728 - wrong argument to a var used elsewhere names the var" {
    const source =
        \\main = |_| {
        \\    var $f = |x| x
        \\    s = Str.concat("a", "b")
        \\    n = List.len([s])
        \\    _a = $f(s)
        \\    _b = $f(n)
        \\    {}
        \\}
    ;
    var env = try TestEnv.init("Test", source);
    defer env.deinit();

    try env.assertOneTypeProblemMsgContains("Type Mismatch", "a mutable variable is never generalized");
}

test "issue 13728 - literals that share a type through an immutable value don't name a var" {
    const source =
        \\main = |_| {
        \\    var $f = |x| x
        \\    n = 1
        \\    _a = $f(n)
        \\    _b = n + "a"
        \\    {}
        \\}
    ;
    var env = try TestEnv.init("Test", source);
    defer env.deinit();

    const rendered = try env.allocOneTypeProblemMsg("Type Mismatch");
    defer env.gpa.free(rendered);
    try std.testing.expect(std.mem.find(u8, rendered, "mutable variable") == null);
}

test "issue 13728 - lambda operand of an arithmetic operator reports the operator" {
    const source =
        \\x = { (|| 1) + 2 }
    ;
    var env = try TestEnv.init("Test", source);
    defer env.deinit();

    try env.assertOneTypeProblemMsgContains("Type Mismatch", "I'm having trouble with this `+` operation.");
    try env.assertOneTypeProblemMsgContains("Type Mismatch", "The other side of `+` is a number, so the left side must be a number too");
}
