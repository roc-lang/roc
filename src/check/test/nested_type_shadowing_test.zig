//! A type declared in a type's `.{ }` block shadows an outer type of the same
//! name, whichever of the two is written first. The declaration reports that
//! once, naming the nearest outer type.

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
