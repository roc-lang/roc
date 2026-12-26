//! Tests for cross-module type checking functionality.

const std = @import("std");
const TestEnv = @import("./TestEnv.zig");

const testing = std.testing;

test "issue 13067 - imported nominal record update reports incompatible list element fields" {
    // https://github.com/roc-lang/roc/issues/13067
    var model = try TestEnv.init("Model",
        \\Model := { items : List({ name : Str }) }.{
        \\    Other : Str
        \\    empty : Model
        \\    empty = Model.{ items: [] }
        \\}
    );
    defer model.deinit();
    try model.assertNoErrors();

    var project = try TestEnv.initWithImport("Project",
        \\import Model
        \\
        \\expect {
        \\    model = { ..Model.empty, items: [{ name: "a", extra: Bool.False }] }
        \\    model.items.len() == 1
        \\}
    , "Model", &model);
    defer project.deinit();
    try project.assertOneTypeError("Type Mismatch");
    try project.assertOneTypeProblemMsgContains("Type Mismatch", "The type of the field `items` is incompatible.");
    try project.assertOneTypeProblemMsgContains("Type Mismatch", "extra");
}

test "cross-module - check type - monomorphic function passes" {
    const source_a =
        \\main! : Str -> Str
        \\main! = |s| s
    ;
    var test_env_a = try TestEnv.init("A", source_a);
    defer test_env_a.deinit();
    // Str is auto-imported from Builtin module, so it prints as "Str"
    try test_env_a.assertLastDefType("Str -> Str");

    const source_b =
        \\import A
        \\
        \\main : Str
        \\main = A.main!("hello")
    ;
    var test_env_b = try TestEnv.initWithImport("B", source_b, "A", &test_env_a);
    defer test_env_b.deinit();
    // Str is auto-imported from Builtin module, so it prints as "Str"
    try test_env_b.assertLastDefType("Str");
}

test "cross-module - check type - monomorphic function fails" {
    const source_a =
        \\main! : Str -> Str
        \\main! = |s| s
    ;
    var test_env_a = try TestEnv.init("A", source_a);
    defer test_env_a.deinit();
    try test_env_a.assertLastDefType("Str -> Str");

    const source_b =
        \\import A
        \\
        \\main : U8
        \\main = A.main!(1)
    ;
    var test_env_b = try TestEnv.initWithImport("B", source_b, "A", &test_env_a);
    defer test_env_b.deinit();
    // The result and the argument are independent mistakes. Rejecting the
    // result poisons only this call's occurrence, not the instantiated
    // callee, so the argument is still checked against `Str`.
    try test_env_b.assertTypeErrorTitles(&.{ "Type Mismatch", "Type Mismatch" });
}

test "cross-module - check type - polymorphic function passes" {
    const source_a =
        \\main! : a -> a
        \\main! = |s| s
    ;
    var test_env_a = try TestEnv.init("A", source_a);
    defer test_env_a.deinit();
    try test_env_a.assertLastDefType("a -> a");

    const source_b =
        \\import A
        \\
        \\main : Str
        \\main = A.main!("hello")
    ;
    var test_env_b = try TestEnv.initWithImport("B", source_b, "A", &test_env_a);
    defer test_env_b.deinit();
    // Str is auto-imported from Builtin module, so it prints as "Str"
    try test_env_b.assertLastDefType("Str");
}

test "cross-module - check type - polymorphic function with multiple uses passes" {
    const source_a =
        \\main! : a -> a
        \\main! = |s| s
    ;
    var test_env_a = try TestEnv.init("A", source_a);
    defer test_env_a.deinit();
    try test_env_a.assertLastDefType("a -> a");

    const source_b =
        \\import A
        \\
        \\main : U64
        \\main = {
        \\  a =  A.main!(10)
        \\  b =  A.main!(15)
        \\  _c =  A.main!("Hello")
        \\  a + b
        \\}
    ;
    var test_env_b = try TestEnv.initWithImport("B", source_b, "A", &test_env_a);
    defer test_env_b.deinit();
    try test_env_b.assertLastDefType("U64");
}

test "cross-module - generic structural codec specializes in importing module" {
    const source_a =
        \\to_json! = |a, b| Json.to_str({ a, b })
    ;
    var test_env_a = try TestEnv.init("A", source_a);
    defer test_env_a.deinit();
    try test_env_a.assertNoErrors();

    const source_b =
        \\import A
        \\result = A.to_json!("hi", {})
    ;
    var test_env_b = try TestEnv.initWithImport("B", source_b, "A", &test_env_a);
    defer test_env_b.deinit();
    try test_env_b.assertNoErrors();
}

test "cross-module - settled weak-receiver scheme remains polymorphic" {
    const source_a =
        \\top_str = "a,b,c"
        \\main! = |g| top_str.split_on(",").map(g)
    ;
    var test_env_a = try TestEnv.init("A", source_a);
    defer test_env_a.deinit();
    try test_env_a.assertDefType("main!", "(Str -> b) -> List(b)");

    // Module publication happens after A's weak receiver has settled. Its
    // discharged root scheme must retain the same independent quantified
    // result variable even though checker-local pending requirements are gone.
    const source_b =
        \\import A
        \\lengths = A.main!(|s| s.count_utf8_bytes())
        \\selves = A.main!(|s| s)
    ;
    var test_env_b = try TestEnv.initWithImport("B", source_b, "A", &test_env_a);
    defer test_env_b.deinit();
    try test_env_b.assertDefType("lengths", "List(U64)");
    try test_env_b.assertDefType("selves", "List(Str)");
}

test "cross-module - nested capturing closure publishes its dispatch relation" {
    const source_a =
        \\main! : a, a -> a where [a.plus : a, a -> a]
        \\main! = |x, z| {
        \\  add_x = |y| x + y
        \\  add_x(z)
        \\}
    ;
    var test_env_a = try TestEnv.init("A", source_a);
    defer test_env_a.deinit();
    try test_env_a.assertDefType("main!", "a, a -> a where [a.plus : a, a -> a]");

    const source_b =
        \\import A
        \\answer = A.main!(42, 1)
    ;
    var test_env_b = try TestEnv.initWithImport("B", source_b, "A", &test_env_a);
    defer test_env_b.deinit();
    try test_env_b.assertDefType("answer", "Dec");

    const source_c =
        \\import A
        \\bad = A.main!("not a number", "either")
    ;
    var test_env_c = try TestEnv.initWithImport("C", source_c, "A", &test_env_a);
    defer test_env_c.deinit();
    try test_env_c.assertOneTypeError("Missing Method");
}

test "cross-module - optional record - one optional value shared by two exports unifies" {
    // `other = orig` shares `orig`'s type; both exports carry the same
    // structural `optional` field kind, so their imported copies unify
    // (design.md "Field Kinds (All-Dynamic Optional Fields)").
    const source_a =
        \\orig! : { world ?: U8 }
        \\orig! = { world: 5 }
        \\
        \\other! = orig!
    ;
    var test_env_a = try TestEnv.init("A", source_a);
    defer test_env_a.deinit();
    try test_env_a.assertLastDefType("{ world ?: U8 }");

    const source_b =
        \\import A
        \\
        \\lst = [A.orig!, A.other!]
    ;
    var test_env_b = try TestEnv.initWithImport("B", source_b, "A", &test_env_a);
    defer test_env_b.deinit();
    try test_env_b.assertLastDefType("List({ world ?: U8 })");
}

test "cross-module - optional record - two same-shape optional annotations are one type" {
    // A field kind is structural, not a hidden per-definition witness: two
    // `?:` annotations of the same shape are the same type, so separately
    // annotated values mix freely (design.md "Field Kinds (All-Dynamic
    // Optional Fields)").
    const source_a =
        \\orig! : { world ?: U8 }
        \\orig! = { world: 5 }
        \\
        \\separate! : { world ?: U8 }
        \\separate! = { world: 5 }
    ;
    var test_env_a = try TestEnv.init("A", source_a);
    defer test_env_a.deinit();

    const source_b =
        \\import A
        \\
        \\lst = [A.orig!, A.separate!]
    ;
    var test_env_b = try TestEnv.initWithImport("B", source_b, "A", &test_env_a);
    defer test_env_b.deinit();
    try test_env_b.assertLastDefType("List({ world ?: U8 })");
}

test "cross-module - optional record - imported optional value still requires optional access" {
    // The `optional` kind crosses the module boundary: a direct `.world`
    // read of the imported value is rejected, `.?world` binds.
    const source_a =
        \\orig! : { world ?: U8 }
        \\orig! = { world: 5 }
    ;
    var test_env_a = try TestEnv.init("A", source_a);
    defer test_env_a.deinit();

    const source_direct =
        \\import A
        \\
        \\bad = A.orig!.world
    ;
    var test_env_direct = try TestEnv.initWithImport("B", source_direct, "A", &test_env_a);
    defer test_env_direct.deinit();
    try test_env_direct.assertOneTypeError("Type Mismatch");

    const source_optional =
        \\import A
        \\
        \\good = A.orig!.?world
    ;
    var test_env_optional = try TestEnv.initWithImport("C", source_optional, "A", &test_env_a);
    defer test_env_optional.deinit();
    try test_env_optional.assertLastDefType("Try(U8, [MissingField])");
}

test "cross-module - optional record - imported type declaration keeps the optional kind" {
    // The `optional` kind is pinned by the DECLARATION's annotation and
    // crosses the module boundary with the type: B constructs at A's alias
    // omitting the optional field (opt-in width absorption), and reading it
    // demands `.?` (design.md "Field Kinds (All-Dynamic Optional Fields)").
    const source_a =
        \\Thing : { world ?: U8 }
        \\
        \\mk! : Thing
        \\mk! = {}
    ;
    var test_env_a = try TestEnv.init("A", source_a);
    defer test_env_a.deinit();
    try test_env_a.assertLastDefType("Thing");

    const source_b =
        \\import A
        \\
        \\use = A.mk!.?world
    ;
    var test_env_b = try TestEnv.initWithImport("B", source_b, "A", &test_env_a);
    defer test_env_b.deinit();
    try test_env_b.assertLastDefType("Try(U8, [MissingField])");
}

test "cross-module - defaulted record - imported nominal default crosses the boundary (review M3)" {
    // The DefaultId's origin half is env-local and must rebase across the
    // store boundary (design.md "Defaulted Fields"): B constructs at A's
    // nominal, omitting the defaulted field.
    const source_a =
        \\Cfg := { count : U8 ?? 10, name : Str }.{
        \\  get_count! : Cfg -> U8
        \\  get_count! = |c| c.count
        \\}
    ;
    var test_env_a = try TestEnv.init("Cfg", source_a);
    defer test_env_a.deinit();
    try test_env_a.assertDefType("Cfg.get_count!", "Cfg -> U8");

    const source_b =
        \\import Cfg
        \\
        \\use_it = Cfg.get_count!(Cfg.{ name: "b" })
    ;
    var test_env_b = try TestEnv.initWithImport("B", source_b, "Cfg", &test_env_a);
    defer test_env_b.deinit();
    try test_env_b.assertLastDefType("U8");
}

test "cross-module - defaulted record - textually identical local declaration does not merge (review M3)" {
    // One written declaration is one identity: B declaring its own
    // textually identical nominal (default included) is a DIFFERENT type
    // than A's, so the two never merge. Pre-restriction this fired the
    // default-identity conflict on structural rows; with `??` confined to
    // nominal backings, the nominal identities mismatch first and the
    // default-identity conflict (Incompatible Defaults) is no longer
    // constructible from source—it stays pinned at the unify level
    // (unify_test "different default identities still mismatch").
    const source_a =
        \\Cfg := { count : U8 ?? 10 }
        \\
        \\mk! : Cfg
        \\mk! = Cfg.{}
    ; // declared in module A; B declares its own textually identical backing
    var test_env_a = try TestEnv.init("A", source_a);
    defer test_env_a.deinit();

    const source_b =
        \\import A
        \\
        \\Local := { count : U8 ?? 10 }
        \\
        \\local : Local
        \\local = Local.{}
        \\
        \\lst = [A.mk!, local]
    ;
    var test_env_b = try TestEnv.initWithImport("B", source_b, "A", &test_env_a);
    defer test_env_b.deinit();
    try test_env_b.assertOneTypeError("Type Mismatch");
}

test "cross-module - defaulted record - foreign-helper dispatch cycle is check's residue" {
    // The cycle's connecting edges are invisible to canonicalization TWICE
    // over: the default calls `Helper.go`—a FOREIGN def whose body CAN
    // cannot walk—and `go` dispatches on its parameter, resolved only by
    // constraint discharge back to B's own `make`, whose body omits `x`.
    // The checker's residue walk closes it through scheme-use evidence:
    // seeding at the walked lookup nodes joins the where-clause constraint's
    // per-use copies to the discharged instantiation that stamped the local
    // target (design.md "Defaulted Fields"). A default may name an imported
    // item directly: qualified imports resolve through the parser-owned
    // declaration index regardless of statement position.
    const source_helper =
        \\Helper := {}.{
        \\  go : c -> U8 where [c.make : c -> U8]
        \\  go = |c| c.make()
        \\}
    ;
    var test_env_helper = try TestEnv.init("Helper", source_helper);
    defer test_env_helper.deinit();

    const source_b =
        \\import Helper
        \\
        \\Cfg := { x : U8 ?? Helper.go(Cfg.{ x: 1 }) }.{
        \\    make = |_cfg| Cfg.{}.x
        \\}
    ;
    var test_env_b = try TestEnv.initWithImport("B", source_b, "Helper", &test_env_helper);
    defer test_env_b.deinit();
    try test_env_b.assertCanErrors(&.{});
    try test_env_b.assertOneTypeError("Recursive Default Value");
}

test "cross-module - check type - static dispatch" {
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
        \\a_val = A.A("hello")
        \\
        \\main = a_val.to_str()
    ;
    var test_env_b = try TestEnv.initWithImport("B", source_b, "A", &test_env_a);
    defer test_env_b.deinit();
    try test_env_b.assertDefType("a_val", "A");
    try test_env_b.assertDefType("main", "Str");
}

test "cross-module - check type - static dispatch - no annotation & indirection" {
    const source_a =
        \\A := [A(Str)].{
        \\  to_str = |A.A(val)| val
        \\  to_str2 = |x| x.to_str()
        \\}
    ;
    var test_env_a = try TestEnv.init("A", source_a);
    defer test_env_a.deinit();
    try test_env_a.assertDefType("A.to_str", "A -> Str");
    try test_env_a.assertDefType("A.to_str2", "a -> b where [a.to_str : a -> b]");

    const source_b =
        \\import A
        \\
        \\val1 = A.A("hello")
        \\val2 = A.A("world")
        \\
        \\main = (val1.to_str(), val1.to_str2(), val2.to_str2())
        \\
    ;
    var test_env_b = try TestEnv.initWithImport("B", source_b, "A", &test_env_a);
    defer test_env_b.deinit();
    try test_env_b.assertDefType("val1", "A");
    try test_env_b.assertDefType("val2", "A");
    try test_env_b.assertDefType("main", "(Str, Str, Str)");
}

test "cross-module - check type - method call on imported associated constant" {
    const source_html =
        \\Html := { foo : U8 }.{
        \\  href : Html, Str -> Html
        \\  href = |html, _val| html
        \\
        \\  a : Html
        \\  a = { foo: 4 }
        \\}
    ;
    var test_env_html = try TestEnv.init("Html", source_html);
    defer test_env_html.deinit();

    const source_main =
        \\import Html
        \\
        \\main : Html
        \\main = Html.a.href("./other-page.html")
    ;
    var test_env_main = try TestEnv.initWithImport("Main", source_main, "Html", &test_env_html);
    defer test_env_main.deinit();
    try test_env_main.assertDefType("main", "Html");
}

test "cross-module - check type - opaque types 1" {
    const source_a =
        \\A :: [A(Str)].{}
    ;
    var test_env_a = try TestEnv.init("A", source_a);
    defer test_env_a.deinit();

    const source_b =
        \\import A
        \\
        \\a_val : A.A 
        \\a_val = A("hello")
    ;
    var test_env_b = try TestEnv.initWithImport("B", source_b, "A", &test_env_a);
    defer test_env_b.deinit();
    try test_env_b.assertFirstTypeError("Type Mismatch");
}

test "cross-module - check type - opaque types 2" {
    const source_a =
        \\A :: [A(Str)].{}
    ;
    var test_env_a = try TestEnv.init("A", source_a);
    defer test_env_a.deinit();

    const source_b =
        \\import A
        \\
        \\a_val = A.A("hello")
    ;
    var test_env_b = try TestEnv.initWithImport("B", source_b, "A", &test_env_a);
    defer test_env_b.deinit();
    try test_env_b.assertFirstTypeError("Cannot Use Opaque Nominal Type");
}

test "displayNameIsBetter - shorter names are preferred" {
    // Tests the core comparison logic used when multiple imports provide different
    // display names for the same type (e.g., `import Foo as F` and `import Foo as Foo`).
    // The shortest name wins for error message display. For equal lengths, the
    // lexicographically smaller name wins (deterministic regardless of import order).
    const displayNameIsBetter = @import("can").Can.displayNameIsBetter;

    // Shorter is better
    try testing.expect(displayNameIsBetter("T", "Type"));
    try testing.expect(displayNameIsBetter("AB", "ABC"));
    try testing.expect(!displayNameIsBetter("Type", "T"));
    try testing.expect(!displayNameIsBetter("ABC", "AB"));

    // Equal length: lexicographically smaller wins
    try testing.expect(displayNameIsBetter("Abc", "Bbc")); // 'A' < 'B'
    try testing.expect(displayNameIsBetter("Aac", "Abc")); // 'a' < 'b' at position 1
    try testing.expect(!displayNameIsBetter("Bbc", "Abc"));
    try testing.expect(!displayNameIsBetter("Abc", "Aac"));

    // Identical strings: no replacement
    try testing.expect(!displayNameIsBetter("Same", "Same"));
    try testing.expect(!displayNameIsBetter("", ""));
}

test "cross-module - check type - nested module access" {
    // Test access to nested modules across files (issue #9074)
    // When a module Outer contains a nested module Inner with a value inner,
    // accessing Outer.Inner.inner from another file that imports Outer should work.
    const source_outer =
        \\Outer := [].{
        \\    outer : I64
        \\    outer = 20
        \\    Inner := [].{
        \\        inner : I64
        \\        inner = 10
        \\    }
        \\}
    ;
    var test_env_outer = try TestEnv.init("Outer", source_outer);
    defer test_env_outer.deinit();
    try test_env_outer.assertDefType("Outer.outer", "I64");
    try test_env_outer.assertDefType("Outer.Inner.inner", "I64");

    const source_main =
        \\import Outer
        \\
        \\test1 : I64
        \\test1 = Outer.outer
        \\test2 : I64
        \\test2 = Outer.Inner.inner
        \\main : I64
        \\main = test1 + test2
    ;
    var test_env_main = try TestEnv.initWithImport("Main", source_main, "Outer", &test_env_outer);
    defer test_env_main.deinit();
    try test_env_main.assertDefType("test1", "I64");
    try test_env_main.assertDefType("test2", "I64");
    try test_env_main.assertDefType("main", "I64");
}

test "cross-module - ambiguous instantiation of an imported where-clause scheme reports in the instantiating module" {
    // Module A exposes a legitimate polymorphic scheme in the `Iter.collect`
    // shape: the constrained var appears in return position (any caller can
    // pin it by using the result) and the body dispatches the contract, so
    // the constraint is body-forced. A itself is clean.
    const source_a =
        \\A := [A].{
        \\    make : List(U64) -> output where [output.from_list : List(U64) -> output]
        \\    make = |xs| {
        \\        Output : output
        \\        Output.from_list(xs)
        \\    }
        \\}
    ;
    var test_env_a = try TestEnv.init("A", source_a);
    defer test_env_a.deinit();
    try test_env_a.assertNoErrors();

    // Module B instantiates the scheme and throws the result away, so nothing
    // can ever pin the copied receiver: the body-forced contract is a genuine
    // dead end (the issue 9815/9819 shape, across a module boundary).
    // Constraint provenance is module-scoped (cleared on import), so the
    // diagnostic must land on B's own instantiating expression.
    const source_b =
        \\import A
        \\
        \\use_it = || {
        \\    _ = A.make([1, 2, 3])
        \\    {}
        \\}
    ;
    var test_env_b = try TestEnv.initWithImport("B", source_b, "A", &test_env_a);
    defer test_env_b.deinit();

    try test_env_b.assertOneTypeError("Missing Method");
}

test "cross-module - a codec relation for a format declared in the imported body checks in the importer" {
    const source_a =
        \\A := [A].{
        \\    encode : a -> Try(U64, [])
        \\    encode = |_| {
        \\        Format := [Default].{
        \\            rename_field : Format, Str -> Str
        \\            rename_field = |_, name| name
        \\
        \\            encode_record_start : U64, U64 -> Try({ container : {}, rest : U64 }, [])
        \\            encode_record_start = |state, _| Ok({ container: {}, rest: state })
        \\
        \\            encode_record_field : {}, U64, Str -> Try({ container : {}, rest : U64 }, [])
        \\            encode_record_field = |container, state, _| Ok({ container, rest: state })
        \\
        \\            encode_record_end : {}, U64 -> Try(U64, [])
        \\            encode_record_end = |_, state| Ok(state)
        \\
        \\            encode_u64 : U64, U64 -> Try(U64, [])
        \\            encode_u64 = |value, state| Ok(state + value)
        \\        }
        \\        encode_local : value -> Try(U64, [])
        \\            where [value.encoder_for : Format -> (value, U64 -> Try(U64, []))]
        \\        encode_local = |value| {
        \\            Shape : value
        \\            encode_value = Shape.encoder_for(Format.Default)
        \\            encode_value(value, 0)
        \\        }
        \\        encode_local({ count: 7.U64 })
        \\    }
        \\}
    ;
    var test_env_a = try TestEnv.init("A", source_a);
    defer test_env_a.deinit();
    try test_env_a.assertNoErrors();

    const source_b =
        \\import A
        \\
        \\out = A.encode("hi")
    ;
    var test_env_b = try TestEnv.initWithImport("B", source_b, "A", &test_env_a);
    defer test_env_b.deinit();
    try test_env_b.assertNoErrors();
}

const inferred_union_lib =
    \\Lib := [].{
    \\    describe = |c| match c {
    \\        Red => "red"
    \\        Green => "green"
    \\    }
    \\
    \\    same = |a, b| describe(a) == describe(b)
    \\}
;

const inferred_union_types =
    \\import Lib
    \\
    \\Paint := [Red, Green]
    \\
    \\Light := [Green, Red]
    \\
    \\paint : Paint
    \\paint = Red
    \\
    \\light : Light
    \\light = Green
    \\
    \\
;

test "cross-module - each use of an inferred closed union lifts it into its own nominal type" {
    var lib = try TestEnv.init("Lib", inferred_union_lib);
    defer lib.deinit();

    const source = inferred_union_types ++
        \\one = Lib.describe(paint)
        \\two = Lib.describe(light)
        \\three = Lib.describe(paint)
        \\four = Lib.same(Red, paint)
        \\five = Lib.same(paint, light)
        \\six = Lib.describe(Green)
    ;
    var test_env = try TestEnv.initWithImport("Main", source, "Lib", &lib);
    defer test_env.deinit();
    try test_env.assertNoErrors();
}

test "cross-module - each nested use of an inferred closed union lifts it into its own nominal type" {
    var lib = try TestEnv.init("Lib", inferred_union_lib);
    defer lib.deinit();

    const source = inferred_union_types ++
        \\show = |str| Str.concat(str, "!")
        \\
        \\all = |_| {
        \\    one = show(Lib.describe(paint))
        \\    two = show(Lib.describe(light))
        \\    three = show(Lib.describe(paint))
        \\    [one, two, three]
        \\}
    ;
    var test_env = try TestEnv.initWithImport("Main", source, "Lib", &lib);
    defer test_env.deinit();
    try test_env.assertNoErrors();
}
