//! Which declaration a type name means when unrelated types share the name.
//!
//! Inside a type's `.{ }` block, a nested type's plain name means that type
//! wherever the block or the module declares anything else of that name.
//! Outside the block, only its qualified name does. References written ahead of
//! a declaration follow the same rules as references written after it.

const std = @import("std");
const CIR = @import("can").CIR;
const TestEnv = @import("./TestEnv.zig");

fn expectNoErrors(source: []const u8) TestEnv.TestEnvError!void {
    var test_env = try TestEnv.init("Test", source);
    defer test_env.deinit();
    try test_env.assertNoErrors();
}

/// Checks a program whose only report is one canonicalization diagnostic.
fn expectOnlyDiagnostic(source: []const u8, expected: std.meta.Tag(CIR.Diagnostic)) TestEnv.TestEnvError!void {
    var test_env = try TestEnv.init("Test", source);
    defer test_env.deinit();
    try std.testing.expect(!test_env.parse_ast.hasErrors());
    const diagnostics = try test_env.module_env.getDiagnostics();
    defer test_env.gpa.free(diagnostics);
    try std.testing.expectEqual(@as(usize, 1), diagnostics.len);
    try std.testing.expectEqual(expected, std.meta.activeTag(diagnostics[0]));
    try std.testing.expectEqual(@as(usize, 0), test_env.checker.problems.problems.items.len);
}

test "a nested type's plain name means that type in its block when the outer type is declared first" {
    try expectNoErrors(
        \\Test := [A]
        \\
        \\I := [Bar]
        \\
        \\B := [].{
        \\    z : I
        \\    z = I.Foo
        \\
        \\    I := [Foo]
        \\}
    );
}

test "a nested type's plain name means that type in its block when the outer type is declared last" {
    try expectNoErrors(
        \\Test := [A]
        \\
        \\B := [].{
        \\    z : I
        \\    z = I.Foo
        \\
        \\    I := [Foo]
        \\}
        \\
        \\I := [Bar]
    );
}

test "a nested type's plain name means that type in its block when the outer type is referenced ahead" {
    try expectNoErrors(
        \\Test := [A]
        \\
        \\x : I
        \\x = I.Bar
        \\
        \\B := [].{
        \\    z : I
        \\    z = I.Foo
        \\
        \\    I := [Foo]
        \\}
        \\
        \\I := [Bar]
    );
}

test "a sibling's definition names a nested type declared after it" {
    try expectNoErrors(
        \\Test := [A]
        \\
        \\I := [Bar]
        \\
        \\B := [].{
        \\    K := [W(I)]
        \\    I := [Foo]
        \\}
        \\
        \\y : B.K
        \\y = B.K.W(B.I.Foo)
    );
}

test "a nested type's associated value is reached by its plain name ahead of its declaration" {
    try expectNoErrors(
        \\Test := [A]
        \\
        \\I := [].{
        \\    v : U8
        \\    v = 1
        \\}
        \\
        \\B := [].{
        \\    z : Str
        \\    z = I.v
        \\
        \\    I := [].{
        \\        v : Str
        \\        v = "s"
        \\    }
        \\}
    );
}

test "a qualified name starts from the nested type ahead of its declaration" {
    try expectNoErrors(
        \\Test := [A]
        \\
        \\I := [].{
        \\    J := [Bar]
        \\}
        \\
        \\B := [].{
        \\    z : I.J
        \\    z = I.J.Foo
        \\
        \\    I := [].{
        \\        J := [Foo]
        \\    }
        \\}
    );
    try expectNoErrors(
        \\Test := [A]
        \\
        \\B := [].{
        \\    z : I.J
        \\    z = I.J.Foo
        \\
        \\    I := [].{
        \\        J := [Foo]
        \\    }
        \\}
    );
}

test "a nested alias can re-export the outer type of the same name" {
    try expectNoErrors(
        \\Test := [A]
        \\
        \\I := [Bar]
        \\
        \\B := [].{
        \\    I : I
        \\}
        \\
        \\y : B.I
        \\y = I.Bar
    );
}

test "a type's definition is outside its block, so its nested type does not hide an outer type there" {
    try expectNoErrors(
        \\Test := [A]
        \\
        \\I := [Bar]
        \\
        \\T := [W(I)].{
        \\    I := [Foo]
        \\}
        \\
        \\t : T
        \\t = T.W(I.Bar)
    );
    try expectNoErrors(
        \\Test := [A]
        \\
        \\T := [W(I)].{
        \\    I := [Foo]
        \\}
        \\
        \\t : T
        \\t = T.W(I.Bar)
        \\
        \\I := [Bar]
    );
}

test "a type nested in another block can name its own nested type in its definition" {
    try expectNoErrors(
        \\Test := [].{
        \\    T := [W(I)].{
        \\        I := [Foo]
        \\    }
        \\
        \\    m : T
        \\    m = T.W(T.I.Foo)
        \\}
    );
}

test "naming a nested type in its owner's definition does not make its plain name visible to siblings" {
    try expectOnlyDiagnostic(
        \\Test := [].{
        \\    T := [W(I)].{
        \\        I := [Foo]
        \\    }
        \\
        \\    m : I
        \\    m = T.I.Foo
        \\}
    , .undeclared_type);
    try expectNoErrors(
        \\Test := [A]
        \\
        \\B := [].{
        \\    T := [W(I)].{
        \\        I := [Foo]
        \\    }
        \\
        \\    m : I
        \\    m = I.Bar
        \\}
        \\
        \\I := [Bar]
    );
}

test "a qualified reference does not make a deeply nested type's plain name visible" {
    try expectOnlyDiagnostic(
        \\x : Test.B.I
        \\x = Test.B.I.Foo
        \\
        \\y : I
        \\y = x
        \\
        \\Test := [].{
        \\    B := [].{
        \\        I := [Foo]
        \\    }
        \\}
    , .undeclared_type);
}

test "a top-level type and the main type's nested type of the same name are separate in every order" {
    try expectNoErrors(
        \\x : Test.I
        \\x = Test.I.Foo
        \\
        \\I := [Bar]
        \\
        \\y : I
        \\y = I.Bar
        \\
        \\Test := [A].{
        \\    I := [Foo]
        \\}
    );
    try expectNoErrors(
        \\I := [Bar]
        \\
        \\Test := [A].{
        \\    I := [Foo]
        \\}
        \\
        \\x : Test.I
        \\x = Test.I.Foo
        \\
        \\y : I
        \\y = I.Bar
    );
    try expectNoErrors(
        \\Test := [A].{
        \\    I := [Foo]
        \\}
        \\
        \\x : Test.I
        \\x = Test.I.Foo
        \\
        \\y : I
        \\y = I.Bar
        \\
        \\I := [Bar]
    );
}

test "a qualified name does not match the tail of a longer type path" {
    try expectNoErrors(
        \\Test := [A]
        \\
        \\T := [].{
        \\    B := [].{
        \\        I := [Foo]
        \\    }
        \\}
        \\
        \\B := [].{
        \\    I := [Bar]
        \\}
        \\
        \\y : B.I
        \\y = B.I.Bar
    );
}

test "a function-local type's nested type is reached by its qualified name" {
    try expectNoErrors(
        \\Test := [A]
        \\
        \\f : U8 -> Bool
        \\f = |_| {
        \\    T := [].{
        \\        I := [Foo]
        \\    }
        \\    y : T.I
        \\    y = T.I.Foo
        \\    is_foo : T.I -> Bool
        \\    is_foo = |i| match i {
        \\        T.I.Foo => Bool.True
        \\    }
        \\    is_foo(y)
        \\}
    );
}

test "a function-local type's nested type is separate from a module-level type's" {
    try expectOnlyDiagnostic(
        \\Test := [A]
        \\
        \\T := [].{
        \\    I := [Bar]
        \\}
        \\
        \\f : U8 -> Bool
        \\f = |_| {
        \\    T := [].{
        \\        I := [Foo]
        \\    }
        \\    y : T.I
        \\    y = T.I.Foo
        \\    is_foo : T.I -> Bool
        \\    is_foo = |i| match i {
        \\        T.I.Foo => Bool.True
        \\    }
        \\    is_foo(y)
        \\}
    , .type_shadowed_warning);
    try expectNoErrors(
        \\Test := [A]
        \\
        \\x : I
        \\x = I.Bar
        \\
        \\f : U8 -> Bool
        \\f = |_| {
        \\    T := [].{
        \\        I := [Foo]
        \\    }
        \\    y : T.I
        \\    y = T.I.Foo
        \\    is_foo : T.I -> Bool
        \\    is_foo = |i| match i {
        \\        T.I.Foo => Bool.True
        \\    }
        \\    is_foo(y)
        \\}
        \\
        \\I := [Bar]
    );
}

test "redeclaring a nested type is an error whether or not it is referenced ahead" {
    try expectOnlyDiagnostic(
        \\Test := [A]
        \\
        \\B := [].{
        \\    I := [Foo]
        \\    I := [Bar]
        \\}
    , .type_redeclared);
    try expectOnlyDiagnostic(
        \\Test := [A]
        \\
        \\x : B.I
        \\x = B.I.Foo
        \\
        \\B := [].{
        \\    I := [Foo]
        \\    I := [Bar]
        \\}
    , .type_redeclared);
}

test "a recursive type can name itself by its qualified name" {
    try expectNoErrors(
        \\Test := [].{
        \\    L := [Nil, Cons(Test.L)]
        \\
        \\    l : L
        \\    l = Test.L.Cons(L.Nil)
        \\}
    );
    try expectNoErrors(
        \\Test := [A]
        \\
        \\B := [].{
        \\    L := [Nil, Cons(B.L)]
        \\}
        \\
        \\l : B.L
        \\l = B.L.Cons(B.L.Nil)
    );
}

test "a type's definition can name its own nested type by its qualified name" {
    try expectNoErrors(
        \\Test := [A]
        \\
        \\T := [W(T.I)].{
        \\    I := [Foo]
        \\}
        \\
        \\B := [].{
        \\    U := [W(U.I)].{
        \\        I := [Foo]
        \\    }
        \\
        \\    u : U
        \\    u = U.W(U.I.Foo)
        \\}
        \\
        \\t : T
        \\t = T.W(T.I.Foo)
    );
}

test "a top-level type's definition cannot reach into its nested type by plain name" {
    // `I` names nothing where `T`'s definition is written, so `I.J` does not
    // either, exactly as if `I` were an unknown module.
    try expectOnlyDiagnostic(
        \\Test := [A]
        \\
        \\T := [W(I.J)].{
        \\    I := [].{
        \\        J := [Foo]
        \\    }
        \\}
    , .module_not_imported);
}
