//! A declaration that takes a generalized value apart (design.md "Procedure
//! Aliases", a destructuring scheme alias): its pattern is the generalized
//! binding, so each name it binds is instantiated at every use, whether a
//! tuple pattern or a record pattern binds it.

const std = @import("std");
const can = @import("can");
const types = @import("types");
const TestEnv = @import("./TestEnv.zig");

const CIR = can.CIR;
const ModuleEnv = can.ModuleEnv;

/// Constants whose types keep their variables: each holds a function that
/// requires a method of the type it is called at.
const hooks_source =
    \\Hooks :: [].{
    \\    pair = (|s| s.concat(s), 1)
    \\    rec = { twice: |s| s.concat(s), tag: "t" }
    \\    nested = { outer: { twice: |s| s.concat(s) } }
    \\    opt : { twice ?: _, tag : Str }
    \\    opt = { twice: |s| s.concat(s), tag: "t" }
    \\}
;

/// Functions that each take an optional field's destructured value at one
/// type.
const try_users =
    \\use_str : Try(Str -> Str, [MissingField]) -> Str
    \\use_str = |t| match t {
    \\    Ok(f) => f("ab")
    \\    Err(MissingField) => ""
    \\}
    \\
    \\use_list : Try(List(U8) -> List(U8), [MissingField]) -> List(U8)
    \\use_list = |t| match t {
    \\    Ok(f) => f([1, 2])
    \\    Err(MissingField) => []
    \\}
    \\
;

fn expectDefType(comptime source: []const u8, def_name: []const u8, expected: []const u8) TestEnv.TestEnvError!void {
    var hooks = try TestEnv.init("Hooks", hooks_source);
    defer hooks.deinit();
    try hooks.assertNoErrors();

    var env = try TestEnv.initWithImport("Test", source, "Hooks", &hooks);
    defer env.deinit();
    try env.assertDefType(def_name, expected);
}

/// The rank of the name the first statement of `v`'s block binds for the
/// record field `twice`.
fn destructuredNameRank(env: *const TestEnv) TestEnv.TestEnvError!types.Rank {
    const store = &env.module_env.store;
    const block = store.getExpr(try env.defExpr("v"));
    try std.testing.expect(block == .e_block);
    const stmt = store.getStatement(store.sliceStatements(block.e_block.stmts)[0]);
    try std.testing.expect(stmt == .s_decl);
    const pattern = store.getPattern(stmt.s_decl.pattern);
    try std.testing.expect(pattern == .record_destructure);
    const destruct_idx: CIR.Pattern.RecordDestruct.Idx = store.sliceRecordDestructs(pattern.record_destructure.destructs)[0];
    return env.module_env.types.resolveVar(ModuleEnv.varFrom(destruct_idx)).desc.rank;
}

test "destructured scheme alias: a record-destructured name is generalized" {
    var hooks = try TestEnv.init("Hooks", hooks_source);
    defer hooks.deinit();
    try hooks.assertNoErrors();

    var env = try TestEnv.initWithImport("Test",
        \\import Hooks
        \\
        \\v = {
        \\    { twice, tag: _ } = Hooks.rec
        \\    twice("xy")
        \\}
    , "Hooks", &hooks);
    defer env.deinit();
    try env.assertDefType("v", "Str");
    try std.testing.expectEqual(types.Rank.generalized, try destructuredNameRank(&env));
}

test "destructured scheme alias: a record-destructured name called with a bare literal settles the literal" {
    try expectDefType(
        \\import Hooks
        \\
        \\v = {
        \\    { twice, tag } = Hooks.rec
        \\    (twice("xy"), tag)
        \\}
    , "v", "(Str, Str)");
}

test "destructured scheme alias: a record-destructured name is used at two types" {
    try expectDefType(
        \\import Hooks
        \\
        \\v = {
        \\    { twice, tag: _ } = Hooks.rec
        \\    (twice("xy"), twice([1.U8, 2]))
        \\}
    , "v", "(Str, List(U8))");
}

test "destructured scheme alias: a tuple-destructured name is used at two types" {
    try expectDefType(
        \\import Hooks
        \\
        \\v = {
        \\    (twice, _) = Hooks.pair
        \\    (twice("xy"), twice([1.U8, 2]))
        \\}
    , "v", "(Str, List(U8))");
}

test "destructured scheme alias: a name a nested record pattern binds is used at two types" {
    try expectDefType(
        \\import Hooks
        \\
        \\v = {
        \\    { outer: { twice } } = Hooks.nested
        \\    (twice("xy"), twice([1.U8, 2]))
        \\}
    , "v", "(Str, List(U8))");
}

test "destructured scheme alias: a record pattern over a local name for the constant is used at two types" {
    try expectDefType(
        \\import Hooks
        \\
        \\v = {
        \\    rec = Hooks.rec
        \\    { twice, tag: _ } = rec
        \\    (twice("xy"), twice([1.U8, 2]))
        \\}
    , "v", "(Str, List(U8))");
}

test "destructured scheme alias: a record-destructured name's use at a variable of the enclosing function" {
    try expectDefType(
        \\import Hooks
        \\
        \\v = |x| {
        \\    { twice, tag: _ } = Hooks.rec
        \\    twice(x)
        \\}
    , "v", "a -> b where [a.concat : a, a -> b]");
}

test "destructured scheme alias: a name destructured out of an optional field is used at two types" {
    try expectDefType("import Hooks\n\n" ++ try_users ++
        \\v = {
        \\    { twice, tag: _ } = Hooks.opt
        \\    (use_str(twice), use_list(twice))
        \\}
    , "v", "(Str, List(U8))");
}

test "destructured scheme alias: a name destructured out of an optional field and matched settles a literal" {
    try expectDefType(
        \\import Hooks
        \\
        \\v = {
        \\    { twice, tag } = Hooks.opt
        \\    match twice {
        \\        Ok(f) => (f("xy"), tag)
        \\        Err(MissingField) => ("", tag)
        \\    }
        \\}
    , "v", "(Str, Str)");
}

test "destructured scheme alias: a top-level record-destructured name is used at two types" {
    try expectDefType(
        \\import Hooks
        \\
        \\{ twice, tag: _ } = Hooks.rec
        \\
        \\v = (twice("xy"), twice([1.U8, 2]))
    , "v", "(Str, List(U8))");
}

test "destructured scheme alias: a top-level tuple-destructured name is used at two types" {
    try expectDefType(
        \\import Hooks
        \\
        \\(twice, _) = Hooks.pair
        \\
        \\v = (twice("xy"), twice([1.U8, 2]))
    , "v", "(Str, List(U8))");
}

test "destructured scheme alias: a misuse of a record-destructured name is reported at the use alone" {
    var hooks = try TestEnv.init("Hooks", hooks_source);
    defer hooks.deinit();
    try hooks.assertNoErrors();

    var env = try TestEnv.initWithImport("Test",
        \\import Hooks
        \\
        \\v = {
        \\    { twice, tag } = Hooks.rec
        \\    (twice("xy"), tag + 1)
        \\}
    , "Hooks", &hooks);
    defer env.deinit();
    try env.assertOneTypeError("Missing Method");
}

// A value that is not generalized has one type, shared by every use of a name
// destructured out of it.

test "destructured scheme alias: a record-destructured name of a weak value has one type" {
    var env = try TestEnv.init("Test",
        \\v = {
        \\    rec = { twice: |s| s.concat(s) }
        \\    { twice } = rec
        \\    (twice("xy"), twice([1.U8, 2]))
        \\}
    );
    defer env.deinit();
    try env.assertHasTypeError("Type Mismatch");
}

test "destructured scheme alias: a tuple-destructured name of a weak value has one type" {
    var env = try TestEnv.init("Test",
        \\v = {
        \\    pair = (|s| s.concat(s), 1)
        \\    (twice, _) = pair
        \\    (twice("xy"), twice([1.U8, 2]))
        \\}
    );
    defer env.deinit();
    try env.assertHasTypeError("Type Mismatch");
}

test "destructured scheme alias: a name destructured out of a weak value's optional field has one type" {
    var env = try TestEnv.init("Test", try_users ++
        \\v = {
        \\    rec : { twice ?: _ }
        \\    rec = { twice: |s| s.concat(s) }
        \\    { twice } = rec
        \\    (use_str(twice), use_list(twice))
        \\}
    );
    defer env.deinit();
    try env.assertHasTypeError("Type Mismatch");
}

test "destructured scheme alias: a shared field kind does not make the tag row weak" {
    var env = try TestEnv.init("Test",
        \\r = { a: B, b: 0 }
        \\{ a, b } = r
        \\f1 : [A, B]
        \\f1 = a
        \\f2 : [B, C]
        \\f2 = a
        \\v = (f1, f2, b)
    );
    defer env.deinit();
    try env.assertNoErrors();
}

test "destructured scheme alias: a numeral with a conversion requirement stays weak" {
    var env = try TestEnv.init("Test",
        \\r = { a: B, b: 0 }
        \\{ a: _, b } = r
        \\x : U8
        \\x = b
        \\y : U64
        \\y = b
    );
    defer env.deinit();
    try env.assertHasTypeError("Type Mismatch");
}

test "destructured scheme alias: a later optional annotation wraps each payload instance" {
    var env = try TestEnv.init("Test",
        \\r = { a: B }
        \\{ a } = r
        \\x : Try([A, B], [MissingField])
        \\x = a
        \\y : Try([B, C], [MissingField])
        \\y = a
        \\other : { a ?: [B] }
        \\other = r
        \\expect x == Ok(B) and y == Ok(B)
    );
    defer env.deinit();
    try env.assertNoErrors();
}

test "destructured scheme alias: a bare alias of a pending field keeps the scheme" {
    var env = try TestEnv.init("Test",
        \\r = { a: B }
        \\{ a } = r
        \\again = a
        \\x : [A, B]
        \\x = again
        \\y : [B, C]
        \\y = again
        \\expect (x, y) == (B, B)
    );
    defer env.deinit();
    try env.assertNoErrors();
}

test "destructured scheme alias: nested fields share kind but not payload instances" {
    var env = try TestEnv.init("Test",
        \\r = { nest: { a: B } }
        \\{ nest: { a } } = r
        \\x : [A, B]
        \\x = a
        \\y : [B, C]
        \\y = a
        \\expect (x, y) == (B, B)
    );
    defer env.deinit();
    try env.assertNoErrors();
}

test "destructured scheme alias: a pending field still rejects a use incompatible with its payload" {
    var env = try TestEnv.init("Test",
        \\r = { a: B }
        \\{ a } = r
        \\x : Str
        \\x = a
        \\expect a == B
    );
    defer env.deinit();
    try env.assertOneTypeError("Type Mismatch");
}

test "destructured scheme alias: annotated same-module record with required field generalizes destructured binder" {
    var env = try TestEnv.init("Test",
        \\r : { a: [B], b: Dec }
        \\r = { a: B, b: 0 }
        \\{ a, b } = r
        \\f1 : [A, B]
        \\f1 = a
        \\f2 : [B, C]
        \\f2 = a
        \\v = (f1, f2, b)
    );
    defer env.deinit();
    try env.assertNoErrors();
}

test "destructured scheme alias: nominal-wrapped record keeps the generalized payload" {
    var env = try TestEnv.init("Test",
        \\Boxed(t) := t
        \\boxed = Boxed.({ a: B, b: 0 })
        \\Boxed.({ a, b }) = boxed
        \\f1 : [A, B]
        \\f1 = a
        \\f2 : [B, C]
        \\f2 = a
        \\v = b
    );
    defer env.deinit();
    try env.assertNoErrors();
}

test "destructured scheme alias: nominal-wrapped same-module record literal checks cleanly at one closed type" {
    var env = try TestEnv.init("Test",
        \\Boxed(t) := { wrapped: t }
        \\boxed = Boxed.{ wrapped: { a: B, b: 0 } }
        \\Boxed.{ wrapped: { a, b } } = boxed
        \\expect a == B and b == 0
    );
    defer env.deinit();
    try env.assertNoErrors();
}

test "destructured scheme alias: annotated nominal-wrapped record with required field generalizes destructured binder" {
    var env = try TestEnv.init("Test",
        \\Boxed(t) := t
        \\boxed : Boxed({ a: [B], b: Dec })
        \\boxed = Boxed.({ a: B, b: 0 })
        \\Boxed.({ a, b }) = boxed
        \\f1 : [A, B]
        \\f1 = a
        \\f2 : [B, C]
        \\f2 = a
        \\v = (f1, f2, b)
    );
    defer env.deinit();
    try env.assertNoErrors();
}

// While a constant's field kind is undetermined, each use of the name relates
// its own copy of the field's value only when the kind settles. The copy's open
// row waits with it, so a method the use calls is decided against the plain
// type, in every construct that takes the constant apart.

test "destructured scheme alias: a method missing on a pending field's open row is reported" {
    const sources = [_][]const u8{
        \\r = { a: B, b: 0.U64 }
        \\{ a, b } = r
        \\v = (a.foo(), b)
        ,
        \\r = ({ a: B }, 0.U64)
        \\({ a }, b) = r
        \\v = (a.foo(), b)
        ,
        \\r = { a: B, b: 0.U64 }
        \\v = || {
        \\    { a, b: _ } = r
        \\    a.foo()
        \\}
        ,
        \\r = { a: B, b: 0.U64 }
        \\v = |_| match r {
        \\    { a, b: _ } => a.foo()
        \\}
        ,
    };
    for (sources) |source| {
        var env = try TestEnv.init("Test", source);
        defer env.deinit();
        try env.assertHasTypeError("Missing Method");
    }
}

test "destructured scheme alias: a pending field's derived is_eq returns Bool" {
    var env = try TestEnv.init("Test",
        \\r = { a: B, b: 0.U64 }
        \\{ a, b } = r
        \\v : (Str, U64)
        \\v = (a.is_eq(a), b)
    );
    defer env.deinit();
    try env.assertOneTypeError("Type Mismatch");
}

test "destructured scheme alias: a pending field with a function payload has no is_eq" {
    var env = try TestEnv.init("Test",
        \\r = { a: B(|n| n + 1.U64), b: 0.U64 }
        \\{ a, b } = r
        \\v = (a.is_eq(a), b)
    );
    defer env.deinit();
    try env.assertHasTypeError("Type Does Not Support Equality");
}

test "destructured scheme alias: methods on a pending field's open row are decided per use" {
    var env = try TestEnv.init("Test",
        \\r = { a: B, b: 0.U64 }
        \\{ a, b } = r
        \\same = || a.is_eq(a)
        \\v = (a == B, a == C, a.is_eq(a), same(), b)
    );
    defer env.deinit();
    try env.assertDefType("v", "(Bool, Bool, Bool, Bool, U64)");
}
