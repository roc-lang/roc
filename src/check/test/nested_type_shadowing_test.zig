//! A type declared in a type's `.{ }` block shadows an outer type of the same
//! name, whichever of the two is written first. The declaration reports that
//! once, naming the nearest outer type. An alias that only gives the outer type
//! its own name again reports nothing.

const TestEnv = @import("./TestEnv.zig");

fn expectOnlyShadowed(source: []const u8, expected: []const TestEnv.ShadowedTypeLines) TestEnv.TestEnvError!void {
    var test_env = try TestEnv.init("Test", source);
    defer test_env.deinit();
    try test_env.assertOnlyTypesShadowed(expected);
}

test "a nested type shadows a top-level type declared above it" {
    try expectOnlyShadowed(
        \\Test := [A]
        \\
        \\I := [Bar]
        \\
        \\B := [].{
        \\    I := [Foo]
        \\}
    , &.{.{ .name = "I", .line = 6, .original_line = 3 }});
}

test "a nested type shadows a top-level type declared below it" {
    try expectOnlyShadowed(
        \\Test := [A]
        \\
        \\B := [].{
        \\    I := [Foo]
        \\}
        \\
        \\I := [Bar]
    , &.{.{ .name = "I", .line = 4, .original_line = 7 }});
}

test "a nested alias shadows a top-level alias in either order" {
    try expectOnlyShadowed(
        \\Test := [A]
        \\
        \\I : [Bar]
        \\
        \\B := [].{
        \\    I : [Foo]
        \\}
    , &.{.{ .name = "I", .line = 6, .original_line = 3 }});
    try expectOnlyShadowed(
        \\Test := [A]
        \\
        \\B := [].{
        \\    I : [Foo]
        \\}
        \\
        \\I : [Bar]
    , &.{.{ .name = "I", .line = 4, .original_line = 7 }});
}

test "references to either type do not change what is reported" {
    try expectOnlyShadowed(
        \\Test := [A]
        \\
        \\x : (I, B.I)
        \\x = (I.Bar, B.I.Foo)
        \\
        \\B := [].{
        \\    y : I
        \\    y = I.Foo
        \\
        \\    I := [Foo]
        \\}
        \\
        \\I := [Bar]
        \\
        \\z : (I, B.I)
        \\z = (I.Bar, B.I.Foo)
    , &.{.{ .name = "I", .line = 10, .original_line = 13 }});
}

test "a type nested in a nested type shadows the nearest type of its name" {
    try expectOnlyShadowed(
        \\Test := [A]
        \\
        \\T := [].{
        \\    B := [].{
        \\        I := [Inner]
        \\    }
        \\
        \\    I := [Middle]
        \\}
        \\
        \\I := [Outer]
    , &.{
        .{ .name = "I", .line = 5, .original_line = 8 },
        .{ .name = "I", .line = 8, .original_line = 11 },
    });
    try expectOnlyShadowed(
        \\Test := [A]
        \\
        \\I := [Outer]
        \\
        \\T := [].{
        \\    I := [Middle]
        \\
        \\    B := [].{
        \\        I := [Inner]
        \\    }
        \\}
    , &.{
        .{ .name = "I", .line = 6, .original_line = 3 },
        .{ .name = "I", .line = 9, .original_line = 6 },
    });
}

test "a type nested two blocks deep shadows a top-level type" {
    try expectOnlyShadowed(
        \\Test := [A]
        \\
        \\T := [].{
        \\    B := [].{
        \\        I := [Inner]
        \\    }
        \\}
        \\
        \\I := [Outer]
    , &.{.{ .name = "I", .line = 5, .original_line = 9 }});
}

test "a nested type shadows the type it is nested in when they share a name" {
    try expectOnlyShadowed(
        \\Test := [A]
        \\
        \\I := [Outer].{
        \\    I := [Inner]
        \\}
    , &.{.{ .name = "I", .line = 4, .original_line = 3 }});
}

test "a type in the main type's block shadows a top-level type, and one in another block shadows neither" {
    try expectOnlyShadowed(
        \\Test := [A].{
        \\    I := [Foo]
        \\}
        \\
        \\I := [Bar]
    , &.{.{ .name = "I", .line = 2, .original_line = 5 }});
    try expectOnlyShadowed(
        \\Test := [A].{
        \\    I := [Foo]
        \\}
        \\
        \\B := [].{
        \\    I := [Bar]
        \\}
    , &.{});
    try expectOnlyShadowed(
        \\x : Test.I
        \\x = Test.I.Foo
        \\
        \\B := [].{
        \\    I := [Bar]
        \\}
        \\
        \\Test := [A].{
        \\    I := [Foo]
        \\}
    , &.{});
}

test "types of different names, and of the same name in separate blocks, do not shadow each other" {
    try expectOnlyShadowed(
        \\Test := [A]
        \\
        \\I := [Bar]
        \\
        \\B := [].{
        \\    J := [Foo]
        \\}
    , &.{});
    try expectOnlyShadowed(
        \\Test := [A]
        \\
        \\B := [].{
        \\    I := [Foo]
        \\}
        \\
        \\C := [].{
        \\    I := [Bar]
        \\}
    , &.{});
    // `T.B` shadows `B`, but `T.B.I` is not written inside `B`, so it does not
    // shadow `B.I`.
    try expectOnlyShadowed(
        \\Test := [A]
        \\
        \\B := [].{
        \\    I := [Foo]
        \\}
        \\
        \\T := [].{
        \\    B := [].{
        \\        I := [Bar]
        \\    }
        \\}
    , &.{.{ .name = "B", .line = 8, .original_line = 3 }});
}

test "a type declared in a function shadows a top-level type in either order" {
    try expectOnlyShadowed(
        \\Test := [A]
        \\
        \\I := [Bar]
        \\
        \\f : U8 -> Bool
        \\f = |_| {
        \\    I := [Foo]
        \\    is_foo : I -> Bool
        \\    is_foo = |i| match i {
        \\        I.Foo => True
        \\    }
        \\    is_foo(I.Foo)
        \\}
    , &.{.{ .name = "I", .line = 7, .original_line = 3 }});
    try expectOnlyShadowed(
        \\Test := [A]
        \\
        \\f : U8 -> Bool
        \\f = |_| {
        \\    I := [Foo]
        \\    is_foo : I -> Bool
        \\    is_foo = |i| match i {
        \\        I.Foo => True
        \\    }
        \\    is_foo(I.Foo)
        \\}
        \\
        \\I := [Bar]
    , &.{.{ .name = "I", .line = 5, .original_line = 13 }});
}

test "issue 14830: a type that is referenced ahead of its declaration does not shadow itself" {
    try expectOnlyShadowed(
        \\Test := [A]
        \\
        \\x : Shapes.Circle
        \\x = Round
        \\
        \\Shapes := [].{
        \\    Pair : (Circle, Circle)
        \\
        \\    Circle := [Round]
        \\}
    , &.{});
    try expectOnlyShadowed(
        \\x : Test.Circle
        \\x = Round
        \\
        \\Test := [].{
        \\    Pair : (Circle, Circle)
        \\
        \\    Circle := [Round]
        \\}
    , &.{});
}

fn expectOnlyShadowedWithImport(import_source: []const u8, source: []const u8, expected: []const TestEnv.ShadowedTypeLines) TestEnv.TestEnvError!void {
    var imported = try TestEnv.init("Shapes", import_source);
    defer imported.deinit();
    try imported.assertNoErrors();
    var test_env = try TestEnv.initWithImport("Test", source, "Shapes", &imported);
    defer test_env.deinit();
    try test_env.assertOnlyTypesShadowed(expected);
}

test "an alias that re-exports a top-level type under its own name does not shadow it" {
    try expectOnlyShadowed(
        \\Test := [].{
        \\    I : I
        \\    J : (J)
        \\    Pair(a, b) : Pair(a, b)
        \\}
        \\
        \\I := [Bar]
        \\J : { count : U64 }
        \\Pair(a, b) : { first : a, second : b }
        \\
        \\x : Test.I
        \\x = I.Bar
    , &.{});
    try expectOnlyShadowed(
        \\I := [Bar]
        \\
        \\Test := [].{
        \\    use : Test.I -> I
        \\    use = |i| i
        \\
        \\    I : I
        \\}
    , &.{});
}

test "an alias that re-exports a type through nested blocks does not shadow it" {
    try expectOnlyShadowed(
        \\Test := [].{
        \\    B := [].{
        \\        I : I
        \\    }
        \\
        \\    I : I
        \\}
        \\
        \\I := [Bar]
    , &.{});
    try expectOnlyShadowed(
        \\Test := [].{
        \\    I := [Foo]
        \\
        \\    B := [].{
        \\        I : Test.I
        \\    }
        \\}
    , &.{});
}

test "an alias that re-exports an outer type inside a function does not shadow it" {
    try expectOnlyShadowed(
        \\Test := [A]
        \\
        \\f : U8 -> U8
        \\f = |n| {
        \\    I : I
        \\    g : I -> U8
        \\    g = |_| n
        \\    g(I.Bar)
        \\}
        \\
        \\I := [Bar]
    , &.{});
}

test "an alias that re-exports a builtin type under its own name does not shadow it" {
    try expectOnlyShadowed(
        \\Test := [].{
        \\    Str : Str
        \\    U8 : U8
        \\    List(a) : List(a)
        \\    Try(ok, err) : Try(ok, err)
        \\}
    , &.{});
}

test "an alias that re-exports an imported type under its own name does not shadow it" {
    const shapes =
        \\Shapes := [Any].{
        \\    Circle := [Round]
        \\    Square := [Flat]
        \\}
    ;
    try expectOnlyShadowedWithImport(shapes,
        \\import Shapes
        \\
        \\Test := [].{
        \\    Shapes : Shapes
        \\}
    , &.{});
    try expectOnlyShadowedWithImport(shapes,
        \\import Shapes exposing [Circle]
        \\
        \\Test := [].{
        \\    Circle : Circle
        \\}
    , &.{});
    try expectOnlyShadowedWithImport(shapes,
        \\import Shapes exposing [Circle]
        \\
        \\Test := [].{
        \\    Circle : Shapes.Circle
        \\}
    , &.{});
    // An import's own name and the main type's path in it are one type.
    try expectOnlyShadowedWithImport(shapes,
        \\import Shapes
        \\
        \\Test := [].{
        \\    Shapes : Shapes.Shapes
        \\}
    , &.{});
    try expectOnlyShadowedWithImport(shapes,
        \\import Shapes as Forms
        \\
        \\Test := [].{
        \\    Forms : Forms.Shapes
        \\}
    , &.{});
    try expectOnlyShadowedWithImport(shapes,
        \\import Shapes
        \\
        \\f = || {
        \\    Shapes : Shapes.Shapes
        \\    x : Shapes
        \\    x = Any
        \\    x
        \\}
    , &.{});
    const boxed =
        \\Shapes(a) := [Any(a)].{
        \\    Pair(b, c) := [Both(b, c)]
        \\}
    ;
    try expectOnlyShadowedWithImport(boxed,
        \\import Shapes exposing [Pair]
        \\
        \\Test := [].{
        \\    Shapes(item) : Shapes.Shapes(item)
        \\    Pair(a, b) : Shapes.Pair(a, b)
        \\}
    , &.{});
    try expectOnlyShadowedWithImport(boxed,
        \\import Shapes exposing [Pair]
        \\
        \\Test := [].{
        \\    Shapes : Shapes.Shapes(U8)
        \\    Pair(a, b) : Shapes.Pair(b, a)
        \\}
    , &.{
        .{ .name = "Shapes", .line = 4, .original_line = 1 },
        .{ .name = "Pair", .line = 5, .original_line = 1 },
    });
    // An alias for a different type of the same import still shadows.
    try expectOnlyShadowedWithImport(shapes,
        \\import Shapes exposing [Circle]
        \\
        \\Test := [].{
        \\    Circle : Shapes.Square
        \\}
    , &.{.{ .name = "Circle", .line = 4, .original_line = 1 }});
    try expectOnlyShadowedWithImport(shapes,
        \\import Shapes
        \\
        \\Test := [].{
        \\    Shapes : Shapes.Circle
        \\}
    , &.{.{ .name = "Shapes", .line = 4, .original_line = 1 }});
}

test "an alias for anything but the outer type itself still shadows it" {
    try expectOnlyShadowed(
        \\Test := [].{
        \\    I : J
        \\    K : List(K)
        \\    Pair(a, b) : Pair(b, a)
        \\    Box2(a) : Box2(U8)
        \\    N := { inner : N }
        \\}
        \\
        \\I := [Bar]
        \\J := [Foo]
        \\K := [Baz]
        \\Pair(a, b) : { first : a, second : b }
        \\Box2(a) : { item : a }
        \\N := [Qux]
    , &.{
        .{ .name = "I", .line = 2, .original_line = 9 },
        .{ .name = "K", .line = 3, .original_line = 11 },
        .{ .name = "Pair", .line = 4, .original_line = 12 },
        .{ .name = "Box2", .line = 5, .original_line = 13 },
        .{ .name = "N", .line = 6, .original_line = 14 },
    });
    // The nearest outer `I` is `Test.I`, so `B.I` hides it.
    try expectOnlyShadowed(
        \\Test := [].{
        \\    I := [Foo]
        \\
        \\    B := [].{
        \\        I : J
        \\    }
        \\}
        \\
        \\J := [Bar]
    , &.{.{ .name = "I", .line = 5, .original_line = 2 }});
}
