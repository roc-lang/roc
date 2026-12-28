//! Integration tests for let-polymorphism that parse, canonicalize, and type-check
//! actual code to ensure polymorphic values work correctly in practice.

const std = @import("std");
const base = @import("base");
const can = @import("can");
const TestEnv = @import("./TestEnv.zig");
const canonical = @import("../canonical_names.zig");
const checked_ids = @import("../checked_ids.zig");
const static_dispatch = @import("../static_dispatch_registry.zig");
const checked_artifact = @import("../checked_artifact.zig");
const TypedCIR = @import("../typed_cir.zig");
const types = @import("types");

const Ident = base.Ident;
const ModuleEnv = can.ModuleEnv;
const testing = std.testing;

const MethodRegistryTestCheckedTypes = struct {
    store: Store = .{},
    owner: canonical.NominalTypeKey,

    pub fn nominalMethodOwner(self: *const @This(), _: *const ModuleEnv, stmt: can.CIR.Statement.Idx) ?canonical.NominalTypeKey {
        std.debug.assert(@backingInt(stmt) == self.owner.source_decl);
        return self.owner;
    }

    const Store = struct {
        pub fn typeCount(_: Store) usize {
            @panic("the method registry test source declares no methods, so the registry never queries checked types");
        }

        pub fn payload(_: Store, _: checked_ids.CheckedTypeId) checked_artifact.CheckedTypePayload {
            @panic("the method registry test source declares no methods, so the registry never queries checked types");
        }
    };

    pub fn publishMethodCallableType(
        _: *const @This(),
        _: std.mem.Allocator,
        _: TypedCIR.Module,
        _: *canonical.CanonicalNameStore,
        _: types.Var,
    ) std.mem.Allocator.Error!checked_ids.CheckedTypeId {
        @panic("the method registry test source declares no methods, so the registry never queries checked types");
    }
};

const MethodRegistryTestModuleIndex = struct {
    pub fn reachesExpr(_: *const @This(), _: can.CIR.Expr.Idx) bool {
        @panic("the method registry test source declares no methods, so the registry never queries the module index");
    }

    pub fn reachesPattern(_: *const @This(), _: can.CIR.Pattern.Idx) bool {
        @panic("the method registry test source declares no methods, so the registry never queries the module index");
    }

    pub fn reachesStatement(_: *const @This(), _: can.CIR.Statement.Idx) bool {
        @panic("the method registry test source declares no methods, so the registry never queries the module index");
    }
};

/// The source's only associated value is a record, which is not a
/// reference, so publication resolves it to no method target.
const MethodRegistryTestReferencedTargets = struct {
    pub fn methodBindingTarget(_: *@This(), _: ModuleEnv.MethodBinding, _: can.CIR.Expr.Idx) error{OutOfMemory}!?static_dispatch.ReferencedMethodTarget {
        return null;
    }
};

// primitives - nums //

test "check type - num - float" {
    const source =
        \\10.1
    ;
    try checkTypesExpr(
        source,
        .pass,
        "Dec",
    );
}

// primitives - strs //

// https://github.com/roc-lang/roc/issues/13112
test "issue 13112: builtin Try declares its derived JSON encoder" {
    const source =
        \\Probe := [].{
        \\    Outcome(ok, err) := [Ok(ok), Err(err)].{
        \\        encoder_for : _
        \\    }
        \\    mine : Outcome(Str, Str)
        \\    mine = Ok("x")
        \\    theirs : Try(Str, Str)
        \\    theirs = Ok("x")
        \\}
        \\expect Json.to_str(Probe.mine) == "{\"Ok\":\"x\"}"
        \\expect Json.to_str(Probe.theirs) == "{\"Ok\":\"x\"}"
    ;
    var test_env = try TestEnv.init("Probe", source);
    defer test_env.deinit();
    try test_env.assertNoErrors();
}

test "issue 13112: builtin Try declares its derived JSON parser" {
    const source =
        \\parsed : Try(Try(Str, Str), _)
        \\parsed = Json.parse("{\"Ok\":\"x\"}")
        \\expect parsed == Ok(Ok("x"))
    ;
    var test_env = try TestEnv.init("Test", source);
    defer test_env.deinit();
    try test_env.assertNoErrors();
}

// https://github.com/roc-lang/roc/issues/13110
test "issue 13110: nominal tag value cannot inhabit a plain tag union annotation" {
    const source =
        \\Color := [Red, Green].{
        \\    name : Color -> Str
        \\    name = |color| match color {
        \\        Red => "red"
        \\        Green => "green"
        \\    }
        \\    plain : [Red, Green]
        \\    plain = Color.Red
        \\}
        \\expect Color.plain.name() == "red"
    ;
    var test_env = try TestEnv.init("Color", source);
    defer test_env.deinit();
    try test_env.assertFirstTypeError("Type Mismatch");
}

test "issue 13110: builtin Try cannot return as its structural backing" {
    const source =
        \\plain : Try(U64, Str) -> [Ok(U64), Err(Str)]
        \\plain = |value| value
    ;
    try checkTypesModule(source, .fail, "Type Mismatch");
}

test "check type - str annotation mismatch with number" {
    const source =
        \\x : I64
        \\x = "hello"
    ;
    try checkTypesModule(source, .fail, "Type Mismatch");
}

test "check type - number annotation mismatch with string" {
    const source =
        \\x : Str
        \\x = 42
    ;
    // Number literal used where Str is expected
    try checkTypesModule(source, .fail, "Type Mismatch");
}

test "check type - i64 annotation with fractional literal fails type checking" {
    const source =
        \\x : I64
        \\x = 3.14
    ;
    try checkTypesModule(source, .fail, "Invalid Number");
}

test "check type - string plus number should fail" {
    // Both operands of `+` are one type, and nothing determines a type that
    // is both a string literal's and a number literal's.
    const source =
        \\x = "hello" + 123
    ;
    try checkTypesModule(source, .fail_first, "Type Mismatch");
}

test "check type - string plus string should fail (no plus method)" {
    const source =
        \\x = "hello" + "world"
    ;
    try checkTypesModule(source, .fail, "Missing Method");
}

// binop operand type unification //

test "check type - binop operands must have same type - I64 plus I32 should fail" {
    const source =
        \\a : I64
        \\a = 1
        \\b : I32
        \\b = 2
        \\x = a + b
    ;
    try checkTypesModule(source, .fail, "Type Mismatch");
}

test "check type - binop operands same type works - I64 plus I64" {
    const source =
        \\x : I64
        \\x = 1 + 2
    ;
    try checkTypesModule(source, .{ .pass = .last_def }, "I64");
}

test "issue 10755: large boolean-or expression checks" {
    try checkLargeBooleanChain("value = False", " or False");
}

test "large boolean-and expression checks" {
    try checkLargeBooleanChain("value = True", " and True");
}

fn checkLargeBooleanChain(first_term: []const u8, remaining_term: []const u8) TestEnv.TestEnvError!void {
    const allocator = testing.allocator;
    const term_count = 1200;

    var source = std.ArrayList(u8).empty;
    defer source.deinit(allocator);
    try source.appendSlice(allocator, first_term);
    for (1..term_count) |_| {
        try source.appendSlice(allocator, remaining_term);
    }

    var test_env = try TestEnv.init("Test", source.items);
    defer test_env.deinit();
    try test_env.assertNoErrors();
}

// BOUNDARY DEFAULTING: a literal flowing through method-call dispatch
// (`add_x(5)` with `add_x : a -> r where [a.plus : (a, x) -> r]`) lives on a
// var unreachable from the enclosing def's signature. Instantiation copies only
// signature-reachable vars, so that literal var would be shared by every caller
// and can never adapt per call site. At the generalization boundary it is
// defaulted to Dec, the deferred dispatches cascade into the
// signature (pinning `x`, `y`, and the return to Dec), and a LITERAL DEFAULTED
// warning fires per literal—the Haskell §4.3.4 / `-Wtype-defaults` analogue.
// A signature-reachable literal (binop form `|x| 5 + x`) stays open instead—
// see the guard test below. Full design:
// CONTRIBUTING/design/open-literal-defaulting.md.
test "check type - numeric literal through method-call dispatch resolves" {
    const source =
        \\func = |x, y| {
        \\  add_x = |a| a.plus(x)
        \\  add_y = |b| b.plus(y)
        \\  add_x(5).plus(add_y(5))
        \\}
    ;
    try checkTypesModule(source, .{ .pass_with_warnings = .{
        .def = .last_def,
        .warnings = &.{ "Literal Defaulted", "Literal Defaulted" },
    } }, "Dec, Dec -> Dec");
}

test "check type - literal receiver of method call defaults at generalization boundary" {
    // The literal `5` is the dispatch receiver. The def's signature reaches
    // only `x` and the dispatch return, not the receiver var, so the literal is
    // boundary-defaulted (warning) and the fired `Dec.plus` signature pins the
    // rest of the def to `Dec -> Dec`.
    const source =
        \\five_plus = |x| (5).plus(x)
    ;
    try checkTypesModule(source, .{ .pass_with_warnings = .{
        .def = .last_def,
        .warnings = &.{"Literal Defaulted"},
    } }, "Dec -> Dec");
}

test "check type - literal binop receiver stays polymorphic (no boundary defaulting)" {
    // Guard against over-eager boundary defaulting: an arithmetic operator's
    // operands and result are one type, so the literal's type is the
    // parameter's and the result's. It is reachable from the def's type and
    // must stay open and polymorphic, with no warning.
    const source =
        \\five_plus_binop = |x| 5 + x
    ;
    try checkTypesModule(
        source,
        .{ .pass = .last_def },
        "a -> a\n" ++
            "  where [\n" ++
            "    a.from_numeral : Numeral -> Try(a, [InvalidNumeral(Str)]),\n" ++
            "    a.plus : a, a -> a,\n" ++
            "  ]",
    );
}

// DEC-ONLY DEFAULTING: a number literal nothing else decides becomes `Dec`.
// No other builtin number type is tried, so a literal whose uses `Dec` cannot
// satisfy is an error asking for a suffix or an annotation.

test "check type - numeral defaulting - literal with no requirements is Dec" {
    const source =
        \\x = 5
    ;
    try checkTypesModule(source, .{ .pass = .last_def }, "Dec");
}

test "check type - an arithmetic operator gives a literal operand the other operand's type" {
    // `index` is a `U64`, and both operands of `+` are one type, so the
    // elements are `U64` with no defaulting involved.
    const source =
        \\result = List.map_with_index([10, 20, 30], |num, index| num + index)
    ;
    try checkTypesModule(source, .{ .pass = .last_def }, "List(U64)");
}

test "check type - numeral defaulting - suffix decides the literal needing plus with a U64" {
    const source =
        \\result = List.map_with_index([10.U64, 20, 30], |num, index| num + index)
    ;
    try checkTypesModule(source, .{ .pass = .last_def }, "List(U64)");
}

test "check type - numeral defaulting - method call on a bare literal does not take its argument's type" {
    // The receiver's only requirement is `plus` taking a `U8`, which `Dec`
    // does not satisfy.
    const source =
        \\some_u8 : U8
        \\some_u8 = 7
        \\x = (5).plus(some_u8)
    ;
    try checkTypesModule(source, .fail_with,
        \\**Missing Method**
        \\This number's type never resolved to a concrete type, so it has no `plus` method.
        \\```roc
        \\x = (5).plus(some_u8)
        \\```
        \\     ^
        \\
        \\Its type needs all of these:
        \\
        \\    a where [a.plus : a, U8 -> _ret]
        \\
        \\Giving the number a suffix, using it somewhere that requires a specific type, or annotating it will give it one.
        \\
        \\
    );
}

test "check type - numeral defaulting - binop literal takes its concrete operand's type" {
    const source =
        \\some_u8 : U8
        \\some_u8 = 7
        \\x = 5 + some_u8
    ;
    try checkTypesModule(source, .{ .pass = .last_def }, "U8");
}

test "issue 10296: single quote literals do not emit defaulted warning" {
    const source =
        \\x = || 'M' == 'M'
    ;
    try checkTypesModule(source, .{ .pass = .last_def }, "() -> Bool");
}

test "issue 10296: single quote literal compared to number literal without warning" {
    const source =
        \\y = || 'M' == 1
    ;
    try checkTypesModule(source, .{ .pass = .last_def }, "() -> Bool");
}

test "issue 10296: single quote literal compared to fractional number without warning" {
    const source =
        \\z = || 'M' == 1.5
    ;
    try checkTypesModule(source, .{ .pass = .last_def }, "() -> Bool");
}

test "check type - is_eq operands must have same type - I64 eq I32 should fail" {
    const source =
        \\a : I64
        \\a = 1
        \\b : I32
        \\b = 2
        \\x = a == b
    ;
    try checkTypesModule(source, .fail, "Type Mismatch");
}

test "check type - comparison operands must have same type - I64 lt I32 should fail" {
    const source =
        \\a : I64
        \\a = 1
        \\b : I32
        \\b = 2
        \\x = a < b
    ;
    try checkTypesModule(source, .fail, "Type Mismatch");
}

// primitives - lists //

test "check type - list - same elems 1" {
    const source =
        \\["hello", "world"]
    ;
    try checkTypesExpr(source, .pass, "List(Str)");
}

test "check type - list - 1st elem more specific coreces 2nd elem" {
    const source =
        \\{
        \\  x : U64
        \\  x = 100
        \\
        \\  [x, 200]
        \\}
    ;
    try checkTypesExpr(source, .pass, "List(U64)");
}

test "check type - list - 2nd elem more specific coreces 1st elem" {
    const source =
        \\{
        \\  x : U32
        \\  x = 200
        \\
        \\  [100, x]
        \\}
    ;
    try checkTypesExpr(source, .pass, "List(U32)");
}

// records //

test "check type - record - field typo" {
    // spellchecker:off
    const source =
        \\main! = |_| {}
        \\
        \\MyRecord : { hello: Str }
        \\
        \\my_record : MyRecord
        \\my_record = { helo : "world" }
    ;
    try checkTypesModule(source, .fail_with,
        \\**Type Mismatch**
        \\This expression is used in an unexpected way.
        \\```roc
        \\my_record = { helo : "world" }
        \\```
        \\            ^^^^^^^^^^^^^^^^^^
        \\
        \\It has the type:
        \\
        \\    { helo: a } where [a.from_quote : Str -> Try(a, [BadQuotedBytes(Str)])]
        \\
        \\But the annotation says it should be:
        \\
        \\    MyRecord
        \\
        \\**Hint:** Maybe `helo` should be `hello`?
        \\
        \\
    );
    // spellchecker:on
}

test "check type - record - field missing" {
    const source =
        \\main! = |_| {}
        \\
        \\MyRecord : { hello: Str, world: U8 }
        \\
        \\my_record : MyRecord
        \\my_record = { hello : "world" }
    ;
    try checkTypesModule(source, .fail_with,
        \\**Type Mismatch**
        \\This expression is used in an unexpected way.
        \\```roc
        \\my_record = { hello : "world" }
        \\```
        \\            ^^^^^^^^^^^^^^^^^^^
        \\
        \\It has the type:
        \\
        \\    { hello: Str }
        \\
        \\But the annotation says it should be:
        \\
        \\    MyRecord
        \\
        \\**Hint:** This record is missing the field: `world`
        \\
        \\
    );
}

test "check type - record - ext - field missing" {
    const source =
        \\main! = |_| {}
        \\
        \\MyRecord(ext) : {  hello: Str, ..ext }
        \\
        \\my_record : MyRecord({ world: U8 })
        \\my_record = { hello : "world" }
    ;
    try checkTypesModule(source, .fail_with,
        \\**Type Mismatch**
        \\This expression is used in an unexpected way.
        \\```roc
        \\my_record = { hello : "world" }
        \\```
        \\            ^^^^^^^^^^^^^^^^^^^
        \\
        \\It has the type:
        \\
        \\    { hello: Str }
        \\
        \\But the annotation says it should be:
        \\
        \\    MyRecord({ world: U8 })
        \\
        \\**Hint:** This record is missing the field: `world`
        \\
        \\
    );
}

// optional fields //

test "check type - record - opt - field" {
    const source =
        \\main! = |_| {}
        \\
        \\MyRecord : { hello: Str, world ?: U8 }
        \\
        \\my_record : MyRecord
        \\my_record = { hello : "world" }
    ;
    try checkTypesModule(source, .{ .pass = .{ .def = "my_record" } },
        \\MyRecord
    );
}

test "check type - record - opt - field supplied" {
    const source =
        \\main! = |_| {}
        \\
        \\MyRecord : { hello: Str, world ?: U8 }
        \\
        \\my_record : MyRecord
        \\my_record = { hello : "world", world : 5 }
    ;
    // Supplying an optional field is allowed—`?:` is an upper bound, so the
    // (use-site, flex) presence binds to present.
    try checkTypesModule(source, .{ .pass = .{ .def = "my_record" } },
        \\MyRecord
    );
}

test "check type - record - opt - field supplied with wrong type" {
    const source =
        \\main! = |_| {}
        \\
        \\MyRecord : { hello: Str, world ?: U8 }
        \\
        \\my_record : MyRecord
        \\my_record = { hello : "world", world : "nope" }
    ;
    // The optional field's type still applies when it is supplied: Str vs U8.
    try checkTypesModule(source, .fail_with,
        \\**Type Mismatch**
        \\This string literal is being used where a non-string type is needed.
        \\```roc
        \\my_record = { hello : "world", world : "nope" }
        \\```
        \\                                       ^^^^^^
        \\
        \\Other code expects this to have the type:
        \\
        \\    U8
        \\
        \\String literals can only have the type `Str`, or another type with a `from_quote` method.
        \\
        \\
    );
}

test "check type - record - opt - absent field infers as optional" {
    const source =
        \\main! = |_| {}
        \\
        \\my_record = { hello : "world", world : _ }
    ;
    // The optional field's type still applies when it is supplied: Str vs U8.
    try checkTypesModule(source, .{ .pass = .{ .def = "my_record" } },
        \\{ hello: Str, world ?: _field }
    );
}

test "check type - record - opt - absent field unifies with optional field anno" {
    const source =
        \\main! = |_| {}
        \\
        \\MyRecord : { hello : Str, world ?: U8 }
        \\
        \\my_record : MyRecord
        \\my_record = { hello : "world", world : _ }
    ;
    // The optional field's type still applies when it is supplied: Str vs U8.
    try checkTypesModule(source, .{ .pass = .{ .def = "my_record" } },
        \\MyRecord
    );
}

test "check type - record - opt - unset field unifies with optional field anno" {
    const source =
        \\main! = |_| {}
        \\
        \\MyRecord : { hello : Str, world ?: U8 }
        \\
        \\my_record_a : MyRecord
        \\my_record_a = { hello : "world", world : 15 }
        \\
        \\my_record_b : MyRecord
        \\my_record_b = { ..my_record_a, world: _  }
    ;
    // The optional field's type still applies when it is supplied: Str vs U8.
    try checkTypesModule(source, .{ .pass = .{ .def = "my_record_b" } },
        \\MyRecord
    );
}

test "check type - record - opt - unset field errors if presence mismatch" {
    const source =
        \\main! = |_| {}
        \\
        \\MyRecord : { hello : Str, world : U8 }
        \\
        \\my_record_a : MyRecord
        \\my_record_a = { hello : "world", world : 15 }
        \\
        \\my_record_b : MyRecord
        \\my_record_b = { ..my_record_a, world: _  }
    ;
    // The base field's kind resolved `required`, so the unset is rejected by
    // the judgment (design.md "In Progress: Unsetting an Optional Field").
    try checkTypesModule(source, .fail_with,
        \\**Unset Of Required Field**
        \\The `world` field is required, but it is being unset as if it were optional.
        \\```roc
        \\my_record_b = { ..my_record_a, world: _  }
        \\```
        \\                               ^^^^^^^^
        \\
        \\Unsetting a field selects the missing state of an optional field—but a required field is always present, so there is no missing state to select. You cannot change whether a field is required or optional here. To get a record without this field, construct a new record that omits it.
        \\
        \\
    );
}

test "check type - record - opt - unset of defaulted field rejected" {
    const source =
        \\main! = |_| {}
        \\
        \\MyRecord := { hello : Str, world : U8 ?? 7 }
        \\
        \\my_record_a : MyRecord
        \\my_record_a = MyRecord.{ hello : "world", world : 15 }
        \\
        \\my_record_b : MyRecord
        \\my_record_b = { ..my_record_a, world: _  }
    ;
    // The base field's kind resolved `defaulted`: an inline slot with no
    // missing state, so the unset is rejected with the construction hint
    // (design.md "In Progress: Unsetting an Optional Field").
    try checkTypesModule(source, .fail_with,
        \\**Unset Of Defaulted Field**
        \\The `world` field has a default value, but it is being unset as if it were optional.
        \\```roc
        \\my_record_b = { ..my_record_a, world: _  }
        \\```
        \\                               ^^^^^^^^
        \\
        \\A defaulted field always has a value, so there is no missing state to select. If you want the field to take its default, construct a new record that omits the field instead.
        \\
        \\
    );
}

test "check type - record - opt - unset of missing field is a mismatch" {
    const source =
        \\main! = |_| {}
        \\
        \\MyRecord : { hello : Str, world ?: U8 }
        \\
        \\my_record_a : MyRecord
        \\my_record_a = { hello : "world", world : 15 }
        \\
        \\my_record_b : MyRecord
        \\my_record_b = { ..my_record_a, wrold: _  }
    ;
    // Typo'd field name against a closed base row: the kind-flexible probe
    // must NOT be absorbed (a concrete `optional` demand would be), so this
    // is an ordinary missing-field mismatch (design.md "In Progress:
    // Unsetting an Optional Field").
    try checkTypesModule(source, .fail_with,
        \\**Type Mismatch**
        \\This record does not have a field named `wrold`.
        \\```roc
        \\my_record_b = { ..my_record_a, wrold: _  }
        \\```
        \\                  ^^^^^^^^^^^
        \\
        \\This is often due to a typo. The most similar fields are:
        \\
        \\    - `world`
        \\    - `hello`
        \\
        \\So maybe `wrold` should be `world`?
        \\
        \\__Note:__ You cannot add new fields to a record with the record update syntax.
        \\
        \\
    );
}

test "check type - record - opt - mixed set and unset in one update" {
    const source =
        \\main! = |_| {}
        \\
        \\MyRecord : { hello : Str, world ?: U8 }
        \\
        \\my_record_a : MyRecord
        \\my_record_a = { hello : "a", world : 15 }
        \\
        \\my_record_b : MyRecord
        \\my_record_b = { ..my_record_a, hello: "b", world: _ }
    ;
    // Each mentioned field runs its own probe against the base, then one
    // wholesale base ~ result unify: the set field checks at the payload
    // type, the unset field selects the missing state, and the result type
    // equals the base type (design.md "In Progress: Unsetting an Optional
    // Field").
    try checkTypesModule(source, .{ .pass = .{ .def = "my_record_b" } },
        \\MyRecord
    );
}

test "check type - record - opt - unset pins an undetermined base kind to optional" {
    const source =
        \\main! = |_| {}
        \\
        \\my_record_a = { world: 15 }
        \\
        \\my_record_b = { ..my_record_a, world: _ }
    ;
    // The base literal's field kind is still flex when the unset probes it.
    // An unset is presence-evidence for optionality, so the judgment pins
    // the kind to `optional` (before the literal defaulting sweep could
    // commit `required`), and BOTH records carry `world ?:` (design.md "In
    // Progress: Unsetting an Optional Field").
    try checkTypesModule(source, .{ .pass = .{ .def = "my_record_b" } },
        \\{ world ?: Dec }
    );
}

test "check type - record - opt - unset through generalized function accepted at optional row" {
    const source =
        \\main! = |_| {}
        \\
        \\MyRecord : { hello : Str, world ?: U8 }
        \\
        \\unset_world = |r| { ..r, world: _ }
        \\
        \\my_record_a : MyRecord
        \\my_record_a = { hello : "a", world : 15 }
        \\
        \\my_record_b : MyRecord
        \\my_record_b = unset_world(my_record_a)
    ;
    // The unset's kind evidence is judged at the lambda's generalization
    // boundary: the still-flex kind pins to `optional` BEFORE the scheme
    // forms, so the scheme's row carries `world ?:` and instantiates
    // cleanly at an optional caller row (design.md "In Progress: Unsetting
    // an Optional Field").
    try checkTypesModule(source, .{ .pass = .{ .def = "my_record_b" } },
        \\MyRecord
    );
}

test "check type - record - opt - unset through generalized function rejects required row" {
    const source =
        \\main! = |_| {}
        \\
        \\MyRecord : { hello : Str, world : U8 }
        \\
        \\unset_world = |r| { ..r, world: _ }
        \\
        \\my_record_a : MyRecord
        \\my_record_a = { hello : "a", world : 15 }
        \\
        \\my_record_b : MyRecord
        \\my_record_b = unset_world(my_record_a)
    ;
    // The scheme's row committed `world ?:` at the lambda's generalization
    // boundary, so instantiating it at a row whose `world` is required is
    // an ordinary call-site mismatch—the judgment cannot be escaped through
    // generalization (design.md "In Progress: Unsetting an Optional
    // Field").
    try checkTypesModule(source, .fail_with,
        \\**Type Mismatch**
        \\The first argument being passed to this function has the wrong type.
        \\```roc
        \\my_record_b = unset_world(my_record_a)
        \\```
        \\                          ^^^^^^^^^^^
        \\
        \\This argument has the type:
        \\
        \\    MyRecord
        \\
        \\But `unset_world` needs the first argument to be:
        \\
        \\    { hello: Str, world ?: U8 }
        \\
        \\
    );
}

test "check type - record - opt - construction unset rejected by required annotation" {
    const source =
        \\main! = |_| {}
        \\
        \\MyRecord : { hello : Str, world : U8 }
        \\
        \\my_record : MyRecord
        \\my_record = { hello : "world", world : _ }
    ;
    // A construction unset joins the literal row with a flex kind; the
    // annotation pins that kind `required`, and the judgment rejects the
    // unset through the same path as updates (design.md "In Progress:
    // Unsetting an Optional Field").
    try checkTypesModule(source, .fail_with,
        \\**Unset Of Required Field**
        \\The `world` field is required, but it is being unset as if it were optional.
        \\```roc
        \\my_record = { hello : "world", world : _ }
        \\```
        \\                               ^^^^^^^^^
        \\
        \\Unsetting a field selects the missing state of an optional field—but a required field is always present, so there is no missing state to select. You cannot change whether a field is required or optional here. To get a record without this field, construct a new record that omits it.
        \\
        \\
    );
}

test "check type - record - opt - construction unset rejected by defaulted annotation" {
    const source =
        \\main! = |_| {}
        \\
        \\MyRecord := { hello : Str, world : U8 ?? 7 }
        \\
        \\my_record : MyRecord
        \\my_record = MyRecord.{ hello : "world", world : _ }
    ;
    // Same judgment as above with the kind pinned `defaulted`: an unset
    // cannot select a missing state the inline slot does not have
    // (design.md "In Progress: Unsetting an Optional Field").
    try checkTypesModule(source, .fail_with,
        \\**Unset Of Defaulted Field**
        \\The `world` field has a default value, but it is being unset as if it were optional.
        \\```roc
        \\my_record = MyRecord.{ hello : "world", world : _ }
        \\```
        \\                                        ^^^^^^^^^
        \\
        \\A defaulted field always has a value, so there is no missing state to select. If you want the field to take its default, construct a new record that omits the field instead.
        \\
        \\
    );
}

test "check type - record - opt - required field where optional expected rejected (presence is invariant)" {
    const source =
        \\main! = |_| {}
        \\
        \\MyReq : { hello : Str, world : U8 }
        \\MyOpt : { hello : Str, world ?: U8 }
        \\
        \\req_record : MyReq
        \\req_record = { hello : "a", world : 15 }
        \\
        \\opt_record : MyOpt
        \\opt_record = req_record
    ;
    // Presence is INVARIANT: a committed `required` kind does NOT subsume
    // into an `optional` demand (`required ~ optional` is a mismatch in
    // both directions—the two kinds have different runtime slot layouts).
    // There is no "a required field can be used where an optional one is
    // expected" rule; only a still-FLEX kind (creation semantics) can join
    // an optional row.
    try checkTypesModule(source, .fail_with,
        \\**Type Mismatch**
        \\This expression is used in an unexpected way.
        \\```roc
        \\opt_record = req_record
        \\```
        \\             ^^^^^^^^^^
        \\
        \\It has the type:
        \\
        \\    MyReq
        \\
        \\But the annotation says it should be:
        \\
        \\    MyOpt
        \\
        \\**Hint:** The `world` field is optional, so it may be missing. It cannot be used as if it is always present—access it with `.?` instead.
        \\
        \\
    );
}

test "check type - record - opt - optional field where required expected rejected (presence is invariant)" {
    const source =
        \\main! = |_| {}
        \\
        \\MyReq : { hello : Str, world : U8 }
        \\MyOpt : { hello : Str, world ?: U8 }
        \\
        \\opt_record : MyOpt
        \\opt_record = { hello : "a", world : 15 }
        \\
        \\req_record : MyReq
        \\req_record = opt_record
    ;
    // The mirror of the invariance test above: a committed `optional` kind
    // does not subsume into a `required` demand either.
    try checkTypesModule(source, .fail_with,
        \\**Type Mismatch**
        \\This expression is used in an unexpected way.
        \\```roc
        \\req_record = opt_record
        \\```
        \\             ^^^^^^^^^^
        \\
        \\It has the type:
        \\
        \\    MyOpt
        \\
        \\But the annotation says it should be:
        \\
        \\    MyReq
        \\
        \\**Hint:** The `world` field is optional here, so it may be missing—but I expected a record whose `world` field is always present.
        \\
        \\
    );
}

test "check type - record - opt - direct access rejected" {
    const source =
        \\main! = |_| {}
        \\
        \\get_world : { world ?: U8 } -> U8
        \\get_world = |r| r.world
    ;
    // Direct access demands the field be present, but the signature's presence
    // is rigid (skolemized while checking the body), so `r.world` must fail—
    // the caller may not have supplied `world`.
    try checkTypesModule(source, .fail_with,
        \\**Type Mismatch**
        \\The `world` field is optional, but it is being accessed as if it is always present.
        \\```roc
        \\get_world = |r| r.world
        \\```
        \\                 ^^^^^^
        \\
        \\An optional field may be missing from the record. Use `.?` to access it—that produces a `Try` you can match on or default with `??`.
        \\
        \\
    );
}

test "check type - record - opt - optional access allowed" {
    const source =
        \\main! = |_| {}
        \\
        \\get_world : { world ?: U8 } -> U8
        \\get_world = |r| r.?world ?? 0
    ;
    // The optional accessor introduces a fresh flex presence, which unifies
    // with the rigid presence, so the body type-checks and defaults on absence.
    try checkTypesModule(source, .{ .pass = .{ .def = "get_world" } },
        \\{ world ?: U8 } -> U8
    );
}

test "check type - record - opt - local annotation is a use site" {
    const source =
        \\main! = |_| {
        \\    r : { world ?: U8 }
        \\    r = { world : 5 }
        \\    r
        \\}
    ;
    // Existential sealing (design.md "Existential Presence"): the body freely
    // supplies the optional field (flex while checking), but the annotation
    // wins in the exported type—the presence is sealed, so the row still
    // renders `world ?: U8` rather than the body-solved `world: U8`.
    try checkTypesModule(source, .{ .pass = .{ .def = "main!" } },
        \\_arg -> { world ?: U8 }
    );
}

test "check type - record - opt - sealed field direct access rejected" {
    // spellchecker:off
    const source =
        \\main! = |_| {}
        \\
        \\my_record : { hello: Str, world ?: U8 }
        \\my_record = { hello : "hi", world : 5 }
        \\
        \\use_it : U8
        \\use_it = my_record.world
    ;
    // The rejected side of existential sealing: even though the body supplied
    // `world`, the annotation sealed its presence, so a consumer may not
    // direct-read it (it must use `.?world`).
    try checkTypesModule(source, .fail_with,
        \\**Type Mismatch**
        \\The `world` field is optional, but it is being accessed as if it is always present.
        \\```roc
        \\use_it = my_record.world
        \\```
        \\                  ^^^^^^
        \\
        \\An optional field may be missing from the record. Use `.?` to access it—that produces a `Try` you can match on or default with `??`.
        \\
        \\
    );
}

test "check type - record - opt - sealed field optional access allowed" {
    // spellchecker:off
    const source =
        \\main! = |_| {}
        \\
        \\my_record : { hello: Str, world ?: U8 }
        \\my_record = { hello : "hi", world : 5 }
        \\
        \\use_it = my_record.?world
    ;
    // The accepted side of existential sealing: `.?world` introduces a fresh
    // flex presence, which binds to the seal, yielding
    // Try(U8, [MissingField]) that `?? 0` unwraps.
    try checkTypesModule(source, .{ .pass = .{ .def = "use_it" } },
        \\Try(U8, [MissingField])
    );
}

test "check type - record - opt - chained optional accesses collapse to one Try" {
    const source =
        \\main! = |_| {}
        \\
        \\Outer : { b ?: { c ?: U8 } }
        \\
        \\get : Outer -> Try(U8, [MissingField])
        \\get = |o| o.?b.?c
    ;
    // The Try wrapper is per-CHAIN, not per-segment (design.md: a contiguous
    // access chain with at least one optional segment produces ONE flat
    // `Try`, never `Try(Try(..))`); the first missing slot short-circuits to
    // the shared `MissingField` error.
    try checkTypesModule(source, .{ .pass = .{ .def = "get" } },
        \\Outer -> Try(U8, [MissingField])
    );
}

test "check type - record - opt - required segment after optional rides the Ok path" {
    const source =
        \\main! = |_| {}
        \\
        \\Outer : { b ?: { c : U8 } }
        \\
        \\get : Outer -> Try(U8, [MissingField])
        \\get = |o| o.?b.c
    ;
    // A required segment after an optional one reads the successful payload
    // of the preceding segment—it performs no presence check of its own,
    // but the chain still wraps in the single shared Try.
    try checkTypesModule(source, .{ .pass = .{ .def = "get" } },
        \\Outer -> Try(U8, [MissingField])
    );
}

test "check type - record - opt - chain then default unwraps to the field type" {
    const source =
        \\main! = |_| {}
        \\
        \\Outer : { b ?: { c ?: U8 } }
        \\
        \\get : Outer -> U8
        \\get = |o| o.?b.?c ?? 0
    ;
    // Because the chain is one flat Try, a single `??` handles every missing
    // slot along it.
    try checkTypesModule(source, .{ .pass = .{ .def = "get" } },
        \\Outer -> U8
    );
}

test "check type - record - opt - destructure of optional field binds Try" {
    const source =
        \\main! = |_| {}
        \\
        \\my_record : { hello: Str, world ?: U8 }
        \\my_record = { hello : "hi" }
        \\
        \\use_it = {
        \\    { world, .. } = my_record
        \\    world
        \\}
    ;
    // Destructuring an optional field surfaces its runtime presence: the
    // binder is `Try(U8, [MissingField])`, constructed by the deferred
    // kind-directed judgment (`judgeRecordDestructBinds`) exactly as a `.?`
    // access's chain result (design.md "Field Kinds").
    try checkTypesModule(source, .{ .pass = .{ .def = "use_it" } },
        \\Try(U8, [MissingField])
    );
}

test "check type - record - opt - nested destructure of optional field binds Try" {
    const source =
        \\main! = |_| {}
        \\
        \\my_record : { outer : { n ?: Str } }
        \\my_record = { outer: {} }
        \\
        \\use_it = {
        \\    { outer: { n } } = my_record
        \\    n
        \\}
    ;
    // A record pattern means the same thing nested as it does on its own:
    // the inner pattern checks against the outer field's value, whose `n` is
    // optional, so `n` binds `Try(Str, [MissingField])`.
    try checkTypesModule(source, .{ .pass = .{ .def = "use_it" } },
        \\Try(Str, [MissingField])
    );
}

test "check type - record - opt - nested destructure of optional field in a parameter binds Try" {
    const source =
        \\main! = |_| {}
        \\
        \\inner : { outer : { n ?: Str } } -> Try(Str, [MissingField])
        \\inner = |{ outer: { n } }| n
    ;
    try checkTypesModule(source, .{ .pass = .{ .def = "inner" } },
        \\{ outer: { n ?: Str } } -> Try(Str, [MissingField])
    );
}

test "check type - record - opt - nested destructure of still-flex base pins required" {
    const source =
        \\main! = |_| {}
        \\
        \\my_record = { outer: { n: "hi" } }
        \\
        \\use_it = {
        \\    { outer: { n } } = my_record
        \\    n
        \\}
    ;
    try checkTypesModule(source, .{ .pass = .{ .def = "use_it" } },
        \\Str
    );
}

test "check type - record - opt - destructure of required sibling unchanged" {
    const source =
        \\main! = |_| {}
        \\
        \\my_record : { hello: Str, world ?: U8 }
        \\my_record = { hello : "hi" }
        \\
        \\use_it = {
        \\    { hello, .. } = my_record
        \\    hello
        \\}
    ;
    // A required field's destructure binds the value plainly, exactly as
    // before optional fields existed.
    try checkTypesModule(source, .{ .pass = .{ .def = "use_it" } },
        \\Str
    );
}

test "check type - record - opt - destructure of still-flex base pins required" {
    const source =
        \\main! = |_| {}
        \\
        \\my_record = { a: "hi" }
        \\
        \\use_it = {
        \\    { a } = my_record
        \\    a
        \\}
    ;
    // Nothing ever declared `a` optional, so the destructure judgment pins
    // the still-flex kind to `required` and binds plainly—a destructure
    // alone must not silently make a field optional. The binder is the plain
    // field value...
    try checkTypesModule(source, .{ .pass = .{ .def = "use_it" } },
        \\Str
    );
}

test "check type - record - opt - destructure of still-flex base commits the row kind required" {
    const source =
        \\main! = |_| {}
        \\
        \\my_record = { a: "hi" }
        \\
        \\use_it = {
        \\    { a } = my_record
        \\    a
        \\}
    ;
    // ...and the literal's row renders the committed `required` kind (`a:`,
    // not `a ?:`)—the destructure judgment made the kind decision; the
    // finalize defaulting sweep never saw an undetermined kind here.
    try checkTypesModule(source, .{ .pass = .{ .def = "my_record" } },
        \\{ a: Str }
    );
}

test "check type - record - opt - destructure with nested Ok pattern binds the payload" {
    const source =
        \\main! = |_| {}
        \\
        \\check : { age ?: U8 } -> U8
        \\check = |r| match(r) {
        \\    { age: Ok(v) } => v
        \\    { age: Err(_) } => 7
        \\}
    ;
    // The nested sub-pattern checks against the binder's judged type—the
    // nominal `Try(U8, [MissingField])`—so `Ok(v)` binds `v : U8` and the
    // `Err` branch covers the missing slot.
    try checkTypesModule(source, .{ .pass = .{ .def = "check" } },
        \\{ age ?: U8 } -> U8
    );
}

test "check type - record - opt - nested pattern over optional field must be exhaustive" {
    const source =
        \\main! = |_| {}
        \\
        \\check : { age ?: U8 } -> U8
        \\check = |record| match record {
        \\    { age: Ok(value) } => value
        \\}
    ;
    try checkTypesModule(source, .fail, "Non Exhaustive Match");
}

test "check type - record - opt - destructure in a parameter pattern binds Try" {
    const source =
        \\main! = |_| {}
        \\
        \\get : { age ?: U8 } -> Try(U8, [MissingField])
        \\get = |{ age }| age
    ;
    // Parameter destructure positions run the same judgment: the binder is
    // the field's Try, which the annotation's return type pins exactly.
    try checkTypesModule(source, .{ .pass = .{ .def = "get" } },
        \\{ age ?: U8 } -> Try(U8, [MissingField])
    );
}

test "check type - record - opt - destructure of a missing field still rejected" {
    const source =
        \\main! = |_| {}
        \\
        \\my_record = { a: 1 }
        \\
        \\use_it = {
        \\    { nope } = my_record
        \\    nope
        \\}
    ;
    // The kind-flexible destructure probe changes what a binder SEES, not
    // which fields exist: destructuring a field the record does not have is
    // the same mismatch as before.
    try checkTypesModule(source, .fail_first, "Type Mismatch");
}

test "check type - record - opt - parenthesized receiver ends the chain (nested stays error)" {
    const source =
        \\main! = |_| {}
        \\
        \\outer : { b ?: { c ?: U8 } }
        \\outer = {}
        \\
        \\bad = (outer.?b).?c
    ;
    // Parentheses end the access path (design.md): `(x.?b)` is a closed
    // chain producing a nominal `Try`, so a further `.?c` demands a record
    // from a `Try` and is rejected—the flat collapse never crosses an
    // explicit chain boundary.
    try checkTypesModule(source, .fail_first, "Type Mismatch");
}

test "check type - record - opt - conditional presence accepted (annotated)" {
    const source =
        \\main! = |_| {}
        \\
        \\with_y = { x: 1, y: 2, z: 7 }
        \\without_y = { x: 1, z: 7 }
        \\
        \\y_optional : { x : U32, y ?: U32, z : U32 }
        \\y_optional = if True with_y else without_y
    ;
    // Pins the accepted side of design.md "Field Kinds (All-Dynamic Optional
    // Fields)": under a `?:` annotation, one definition may supply the
    // optional field on one control-flow branch and omit it on the other.
    // The annotation's concrete `optional` kind seeds the branch
    // accumulator, so the supplying branch's undetermined kind pins to
    // `optional` and the omitting branch absorbs the field as an optional
    // (tagged, constructed-missing) slot. Width absorption is OPT-IN: the
    // same program without the `?:` annotation stays rejected (see
    // "conditional presence rejected (unannotated)").
    try checkTypesModule(source, .{ .pass = .{ .def = "y_optional" } },
        \\{ x: U32, y ?: U32, z: U32 }
    );
}

test "check type - record - opt - conditional presence rejected (unannotated)" {
    const source =
        \\main! = |_| {}
        \\
        \\with_y = { x: 1, y: 2, z: 7 }
        \\without_y = { x: 1, z: 7 }
        \\
        \\y_maybe = if True with_y else without_y
    ;
    // The rejected side of opt-in width absorption: with no `?:` annotation
    // in scope, an undetermined field kind does NOT absorb into the closed
    // sibling row—optionality must be declared, so the unannotated
    // conditional stays a branch mismatch.
    try checkTypesModule(source, .fail_with,
        \\**Type Mismatch**
        \\The second branch of this `if` does not match the previous branch.
        \\```roc
        \\y_maybe = if True with_y else without_y
        \\```
        \\                              ^^^^^^^^^
        \\
        \\The second branch is:
        \\
        \\    { x: a, z: b }
        \\      where [
        \\        a.from_numeral : Numeral -> Try(a, [InvalidNumeral(Str)]),
        \\        b.from_numeral : Numeral -> Try(b, [InvalidNumeral(Str)]),
        \\      ]
        \\
        \\But the previous branch results in:
        \\
        \\    { x: a, y: b, z: c }
        \\      where [
        \\        a.from_numeral : Numeral -> Try(a, [InvalidNumeral(Str)]),
        \\        b.from_numeral : Numeral -> Try(b, [InvalidNumeral(Str)]),
        \\        c.from_numeral : Numeral -> Try(c, [InvalidNumeral(Str)]),
        \\      ]
        \\
        \\**Hint:** This record is missing the field: `y`
        \\
        \\
    );
}

test "check type - record - opt - nominal backing rejects wider committed value" {
    const source =
        \\Cfg := { a : Str }
        \\
        \\to_cfg : { a : Str, b ?: Str } -> Cfg
        \\to_cfg = |ext| Cfg.(ext)
        \\main! = |_| {}
    ;
    // A committed closed row has one fixed layout. Nominal construction from
    // an existing value is exact-width, so the argument cannot widen Cfg's
    // backing with an extra optional slot.
    try checkTypesModule(source, .fail_first, "Invalid Nominal Type");
}

test "check type - record - opt - list literal absorbs omitted optional field (annotated)" {
    const source =
        \\main! = |_| {}
        \\
        \\xs : List({ a ?: U8 })
        \\xs = [{ a: 1 }, {}]
    ;
    // The list analog of "conditional presence accepted (annotated)": the
    // annotation's element type seeds the list's element accumulator (a
    // rigids-flexed orphan copy, same machinery as the if/match branch
    // accumulator), so `a`'s concrete `optional` kind is resolved BEFORE the
    // elements meet. The supplying element's undetermined kind pins to
    // `optional` and the omitting element absorbs the field as an optional
    // (tagged, constructed-missing) slot (design.md "Field Kinds
    // (All-Dynamic Optional Fields)").
    try checkTypesModule(source, .{ .pass = .{ .def = "xs" } },
        \\List({ a ?: U8 })
    );
}

test "check type - record - default - list literal absorbs omitted defaulted field (annotated)" {
    const source =
        \\main! = |_| {}
        \\
        \\Cfg := { a : U8 ?? 7 }
        \\
        \\xs : List(Cfg)
        \\xs = [Cfg.{ a: 1 }, Cfg.{}]
    ;
    // Same as the optional-kind list test above, for the `defaulted` kind:
    // each nominal construction's backing literal absorbs `a` as a defaulted
    // slot (constructed missing; reads materialize 7), and the elements mix
    // because one declaration is one default identity.
    try checkTypesModule(source, .{ .pass = .{ .def = "xs" } },
        \\List(Cfg)
    );
}

test "issue 10886 - Set result annotation supplies defaults to implicit nominal list elements" {
    // https://github.com/roc-lang/roc/issues/10886
    const source =
        \\Foo := { a : U64, b : U64 ?? 0 }.{
        \\    is_eq : _
        \\    to_hash : _
        \\}
        \\
        \\set : Set(Foo)
        \\set = Set.from_list([{ a: 123 }, { a: 456, b: 789 }])
    ;
    try checkTypesModule(source, .{ .pass = .{ .def = "set" } }, "Set(Foo)");
}

test "issue 10886 - generic call result context reaches list element defaults" {
    const source =
        \\Foo := { a : U64, b : U64 ?? 0 }
        \\identity = |xs| xs
        \\
        \\items : List(Foo)
        \\items = identity([{ a: 123 }, { a: 456, b: 789 }])
    ;
    try checkTypesModule(source, .{ .pass = .{ .def = "items" } }, "List(Foo)");
}

test "issue 10886 - nested calls reuse result context for omitted defaults" {
    const source =
        \\Foo := { a : U64, b : U64 ?? 0 }
        \\identity = |value| value
        \\
        \\items : List(Foo)
        \\items = identity(identity([{ a: 123 }, { a: 456, b: 789 }]))
    ;
    try checkTypesModule(source, .{ .pass = .{ .def = "items" } }, "List(Foo)");
}

test "issue 10886 - result context reaches a resolved method's arguments" {
    const source =
        \\Foo := { a : U64, b : U64 ?? 0 }
        \\Factory := [New].{
        \\    identity : Factory, a -> a
        \\    identity = |_, value| value
        \\}
        \\
        \\items : List(Foo)
        \\items = Factory.New.identity([{ a: 123 }, { a: 456, b: 789 }])
    ;
    try checkTypesModule(source, .{ .pass = .{ .def = "items" } }, "List(Foo)");
}

test "issue 10886 - generic result context cannot absorb required fields" {
    const source =
        \\Foo := { a : U64, b : U64 }
        \\identity = |value| value
        \\
        \\items : List(Foo)
        \\items = identity([{ a: 123 }, { a: 456, b: 789 }])
    ;
    try checkTypesModule(source, .fail_first, "Type Mismatch");
}

test "issue 10886 - callback result context reaches early and final returns" {
    const source =
        \\Foo := { a : U64, b : U64 ?? 0 }
        \\items : List(Foo)
        \\items = List.map([True, False], |flag| {
        \\    if flag { return { a: 123 } }
        \\    { a: 456, b: 789 }
        \\})
    ;
    try checkTypesModule(source, .{ .pass = .{ .def = "items" } }, "List(Foo)");
}

test "issue 10886 - rejected result context preserves the callee and argument types" {
    const source =
        \\identity = |value| value
        \\bad : Str
        \\bad = identity(42.U64)
        \\good = identity(True)
    ;
    try checkTypesModule(source, .fail_first, "Type Mismatch");
}

test "issue 10886 - result context still checks actual dispatch obligations" {
    const source =
        \\Foo := { a : U64, b : U64 ?? 0 }
        \\identity : a -> a where [a.missing : a -> a]
        \\identity = |value| value.missing()
        \\item : Foo
        \\item = identity({ a: 123 })
    ;
    try checkTypesModule(source, .fail_first, "Missing Method");
}

test "issue 10886 - call parameter shape reaches nested list record constructions" {
    const source =
        \\Foo := { a : U64, b : U64 ?? 0 }
        \\Wrapped : { items : List(Foo) }
        \\
        \\count : List(Foo) -> U64
        \\count = |foos| List.len(foos)
        \\
        \\count_wrapped : Wrapped -> U64
        \\count_wrapped = |wrapped| List.len(wrapped.items)
        \\
        \\direct = count([Foo.{ a: 123 }, Foo.{ a: 456, b: 789 }])
        \\nested = count_wrapped({ items: [Foo.{ a: 123 }, Foo.{ a: 456, b: 789 }] })
    ;
    try checkTypesModule(source, .{ .pass = .last_def }, "U64");
}

test "issue 10886 - call parameter shape does not absorb required fields" {
    const source =
        \\Required : { a : U64, b : U64 }
        \\count : List(Required) -> U64
        \\count = |records| List.len(records)
        \\bad = count([{ a: 123 }, { a: 456, b: 789 }])
    ;
    try checkTypesModule(source, .fail_first, "Type Mismatch");
}

test "check type - record - opt - list literal conditional presence rejected (unannotated)" {
    const source =
        \\main! = |_| {}
        \\
        \\xs = [{ a: 1 }, {}]
    ;
    // The rejected side of opt-in width absorption for lists: with no
    // annotation in scope there is no expected type to seed the element
    // accumulator, `a`'s kind never resolves, and an undetermined kind does
    // NOT absorb into the closed sibling row—typo protection stands.
    try checkTypesModule(source, .fail_first, "Type Mismatch");
}

test "check type - record - list literal with annotated required field still rejects omission" {
    const source =
        \\main! = |_| {}
        \\
        \\xs : List({ a : U8 })
        \\xs = [{ a: 1 }, {}]
    ;
    // Seeding must not loosen required fields: under a `:` (required)
    // annotation, an element that omits the field is still a mismatch, and
    // the diagnostic points at the offending element (`{}`), not at the
    // annotation.
    try checkTypesModule(source, .fail_with,
        \\**Type Mismatch**
        \\The two elements in this list have incompatible types.
        \\```roc
        \\xs = [{ a: 1 }, {}]
        \\```
        \\                ^^
        \\
        \\The first element has this type:
        \\
        \\    { a: U8 }
        \\
        \\However, the second element has this type:
        \\
        \\    {}
        \\
        \\All elements in a list must have compatible types.
        \\__Note:__ You can wrap each element in a tag to make them compatible.
        \\To learn about tags, see <https://www.roc-lang.org/tutorial#tags>
        \\
        \\
    );
}

test "check type - list literal with annotated elem type rejects wrong element" {
    const source =
        \\main! = |_| {}
        \\
        \\xs : List(U8)
        \\xs = [1, "x"]
    ;
    // Seeding must not change which programs typecheck for ordinary
    // (kind-free) mismatches: a genuinely wrong element is still an error,
    // and the diagnostic stays on the offending element (`"x"`), not on the
    // annotation.
    try checkTypesModule(source, .fail_with,
        \\**Type Mismatch**
        \\This string literal is being used where a non-string type is needed.
        \\```roc
        \\xs = [1, "x"]
        \\```
        \\         ^^^
        \\
        \\Other code expects this to have the type:
        \\
        \\    U8
        \\
        \\String literals can only have the type `Str`, or another type with a `from_quote` method.
        \\
        \\
    );
}

test "check type - each mismatched string literal pattern is reported at itself" {
    const source =
        \\main! = |_| {}
        \\
        \\x : List(U8)
        \\x = []
        \\
        \\y = match x {
        \\    "a" => 0
        \\    "b" => 0
        \\    _ => 1
        \\}
    ;
    // Both patterns' conversions fail on the one receiver they share, and
    // each report highlights its own literal.
    try checkTypesModule(source, .{ .fail_with_all = &.{
        \\**Type Mismatch**
        \\This string literal is being used where a non-string type is needed.
        \\```roc
        \\    "a" => 0
        \\```
        \\    ^^^
        \\
        \\Other code expects this to have the type:
        \\
        \\    List(U8)
        \\
        \\String literals can only have the type `Str`, or another type with a `from_quote` method.
        \\
        \\
        ,
        \\**Type Mismatch**
        \\This string literal is being used where a non-string type is needed.
        \\```roc
        \\    "b" => 0
        \\```
        \\    ^^^
        \\
        \\Other code expects this to have the type:
        \\
        \\    List(U8)
        \\
        \\String literals can only have the type `Str`, or another type with a `from_quote` method.
        \\
        \\
        ,
    } }, "");
}

test "check type - record - opt - optional access on required field" {
    // spellchecker:off
    const source =
        \\main! = |_| {}
        \\
        \\my_record : { hello: Str }
        \\my_record = { hello : "hi" }
        \\
        \\use_it : Str
        \\use_it = my_record.?hello ?? "default"
    ;
    // The inverse direction: `.?` on a REQUIRED field is rejected. It is
    // sound (the Try would always be Ok), but it is almost certainly not what
    // the user intended—the field can never be missing, so direct access is
    // the right tool (design.md "Existential Presence", definitely-present
    // optional access).
    try checkTypesModule(source, .fail_with,
        \\**Optional Access Of Required Field**
        \\The `hello` field is always present, but it is being accessed as if it were optional.
        \\```roc
        \\use_it = my_record.?hello ?? "default"
        \\```
        \\                  ^^^^^^^
        \\
        \\An optional access produces a `Try` for a field that may be missing—but this field can never be missing, so the `Try` would always be `Ok`. Use `.` to access it directly.
        \\
        \\
    );
}

test "check type - record - default - construction may omit, access is direct" {
    const source =
        \\main! = |_| {}
        \\
        \\MyRecord := { hello : Str, count : U8 ?? 10 }
        \\
        \\my_record : MyRecord
        \\my_record = MyRecord.{ hello: "hi" }
        \\
        \\use_it : U8
        \\use_it = my_record.count
    ;
    // The accepted side of design.md "Defaulted Fields": construction omits
    // `count` (the closed literal absorbs the RESOLVED `defaulted` kind, to
    // be materialized from the default), and access is plain `.count`—a
    // defaulted field is a required field at runtime.
    try checkTypesModule(source, .{ .pass = .{ .def = "use_it" } },
        \\U8
    );
}

test "check type - record - default - rendered type shows the default" {
    const source =
        \\main! = |_| {}
        \\
        \\MyRecord := { count : U8 ?? 10 }
        \\
        \\my_record : MyRecord
        \\my_record = MyRecord.{}
    ;
    // A nominal-backed value renders as its nominal name; the backing row's
    // `?? <default>` rendering (discoverability + distinguishable identity
    // mismatches) is pinned by the snapshot type sections
    // (test/snapshots/record_default_expressions.md), since structural rows can
    // no longer carry defaults from source (design.md "Defaulted Fields").
    try checkTypesModule(source, .{ .pass = .{ .def = "my_record" } },
        \\MyRecord
    );
}

test "check type - record - default - supplied value wins over default" {
    const source =
        \\main! = |_| {}
        \\
        \\MyRecord := { count : U8 ?? 10 }
        \\
        \\my_record : MyRecord
        \\my_record = MyRecord.{ count: 5 }
        \\
        \\use_it : U8
        \\use_it = my_record.count
    ;
    try checkTypesModule(source, .{ .pass = .{ .def = "use_it" } },
        \\U8
    );
}

test "check type - record - default - defaulted flows where required expected" {
    const source =
        \\main! = |_| {}
        \\
        \\MyRecord := { count : U8 ?? 10 }
        \\
        \\my_record : MyRecord
        \\my_record = MyRecord.{}
        \\
        \\updated : MyRecord
        \\updated = { ..my_record, count: 5 }
        \\
        \\use_it : U8
        \\use_it = updated.count
    ;
    // required ~ defaulted merges to required: a supplied update field has
    // creation semantics, so updating a defaulted slot checks the value at
    // the inline type without adopting or conflicting with the default
    // identity. (The structural-flow direction of this merge is pinned at
    // the unify level—structural rows can no longer carry defaults from
    // source.)
    try checkTypesModule(source, .{ .pass = .{ .def = "use_it" } },
        \\U8
    );
}

test "check type - record - default - supplied literal does not adopt a default identity" {
    const source =
        \\main! = |_| {}
        \\
        \\A := { x : U64 ?? 3 }
        \\B := { x : U64 ?? 4 }
        \\
        \\fa : A -> U64
        \\fa = |r| r.x
        \\
        \\fb : B -> U64
        \\fb = |r| r.x
        \\
        \\result = fa(A.{ x: 7 }) + fb(B.{ x: 7 }) + fa(A.{}) + fb(B.{})
    ;
    // Two nominal types defaulting the same-shaped field differently coexist
    // freely: a supplied construction field checks at the inline type without
    // adopting a default identity, and each omission materializes its own
    // type's default. (The original structural form of this test—one literal
    // flowing to both defaulted types—is not constructible post-restriction;
    // that merge direction is pinned at the unify level.)
    try checkTypesModule(source, .{ .pass = .{ .def = "result" } },
        \\U64
    );
}

test "check type - record - default - default must match field type" {
    const source =
        \\main! = |_| {}
        \\
        \\MyRecord := { count : U8 ?? "hi" }
        \\
        \\my_record : MyRecord
        \\my_record = MyRecord.{}
    ;
    // The default expression is typed against the field's annotated type
    // where the annotation is materialized. (`.fail_first`: the mismatch can
    // report more than once—once at materialization and once via the
    // body's use of the poisoned annotation.)
    try checkTypesModule(source, .fail_first, "Type Mismatch");
}

test "check type - record - default - optional access on defaulted field rejected" {
    const source =
        \\main! = |_| {}
        \\
        \\MyRecord := { count : U8 ?? 10 }
        \\
        \\my_record : MyRecord
        \\my_record = MyRecord.{}
        \\
        \\use_it = my_record.?count ?? 3
    ;
    // A defaulted field is always present at runtime, so `.?` on it is
    // rejected by the same finalize judgment as on a required field.
    try checkTypesModule(source, .fail, "Optional Access Of Required Field");
}

test "check type - record - opt - optional access through generalized function accepted (review H3)" {
    const source =
        \\main! = |_| {}
        \\
        \\getx = |r| r.?x
        \\
        \\ok = getx({ x: 5 })
    ;
    // The `.?` inside `getx` pins its arg-row kind to `optional` AT THE
    // GENERALIZATION BOUNDARY, so the scheme carries the concrete kind and
    // a literal caller's flex kind pins optional at the call.
    try checkTypesModule(source, .{ .pass = .{ .def = "ok" } },
        \\Try(Dec, [MissingField])
    );
}

test "check type - record - opt - optional access through generalized function rejects required (review H3)" {
    const source =
        \\main! = |_| {}
        \\
        \\getx = |r| r.?x
        \\
        \\bad_rec : { x: U8 }
        \\bad_rec = { x: 5 }
        \\
        \\bad = getx(bad_rec)
    ;
    // The let-generalization escape (review H3): instantiated copies of the
    // scheme carry CONCRETE `optional`, so an annotated-required receiver
    // mismatches at the call instead of being silently accepted.
    try checkTypesModule(source, .fail_first, "Type Mismatch");
}

test "check type - record - opt - generalized optional access rejects a field absent from the caller row" {
    const source =
        \\Rec := { present : Str }
        \\
        \\get_missing = |r| r.?zzz
        \\
        \\use : Rec -> Str
        \\use = |r| get_missing(r) ?? "missing"
        \\
        \\main! = |_| {}
    ;
    // The helper's inferred optional slot cannot widen `Rec`'s committed row.
    try checkTypesModule(source, .fail_first, "Type Mismatch");
}

test "check type - record - opt - unconstrained literal field kind commits to required at finalize" {
    // Kind defaulting as a checker pass (design.md "Field Kinds"): a record
    // literal mints a flex kind var per field, and `hello` is never used at
    // either kind, so nothing pins it during checking. The finalize sweep
    // (`defaultLiteralFieldKinds`) commits it to `required` IN THE SOLVED
    // GRAPH—the presence var RESOLVES to `.field_presence = .required`,
    // rather than staying flex for the read boundaries to reinterpret.
    const source =
        \\x = { hello: 1 }
    ;
    var test_env = try TestEnv.init("Test", source);
    defer test_env.deinit();
    try test_env.assertNoErrors();

    const kind = try resolveOnlyFieldKindContent(&test_env, "x");
    try testing.expectEqual(types.Content{ .field_presence = .required }, kind);
}

test "check type - record - opt - unconstrained instantiated field kind commits to required at finalize" {
    // An instantiation copies `mk`'s still-flex literal kind into `x`'s type,
    // outside every scheme, and nothing pins the copy. The finalize sweep
    // commits it to `required` like the literal's own kind, so a module
    // constant's type carries no undetermined kind (design.md "Field Kinds").
    const source =
        \\mk = |v| { a: v }
        \\x = mk(1)
    ;
    var test_env = try TestEnv.init("Test", source);
    defer test_env.deinit();
    try test_env.assertNoErrors();

    const kind = try resolveOnlyFieldKindContent(&test_env, "x");
    try testing.expectEqual(types.Content{ .field_presence = .required }, kind);
}

test "check type - record - opt - scheme interior kind stays flex and joins optional at instantiation" {
    // GUARD for the finalize kind sweep (design.md "Field Kinds", kind
    // defaulting): `mk` generalizes with its literal-minted kind var still
    // flex IN THE SCHEME—the sweep must skip generalized kind vars—so
    // this instantiation can still join the `?:` annotation. If this fails,
    // the sweep is committing too early or too broadly.
    const source =
        \\main! = |_| {}
        \\
        \\mk = |v| { a: v }
        \\
        \\x : { a ?: U8 }
        \\x = mk(1)
    ;
    try checkTypesModule(source, .{ .pass = .{ .def = "x" } },
        \\{ a ?: U8 }
    );
}

/// Resolve the named top-level def to a record with exactly one field and
/// return that field's kind (presence) var's resolved content.
fn resolveOnlyFieldKindContent(test_env: *TestEnv, def_name: []const u8) error{ TestUnexpectedResult, TestExpectedEqual }!types.Content {
    const idents = test_env.module_env.getIdentStoreConst();
    const defs_slice = test_env.module_env.store.sliceDefs(test_env.module_env.all_defs);
    for (defs_slice) |def_idx| {
        const def = test_env.module_env.store.getDef(def_idx);
        const ptrn = test_env.module_env.store.getPattern(def.pattern);
        if (ptrn != .assign) return error.TestUnexpectedResult;
        if (!std.mem.eql(u8, def_name, idents.getText(ptrn.assign.ident))) continue;
        const resolved = test_env.module_env.types.resolveVar(ModuleEnv.varFrom(def_idx));
        if (resolved.desc.content != .structure) return error.TestUnexpectedResult;
        if (resolved.desc.content.structure != .record) return error.TestUnexpectedResult;
        const record = resolved.desc.content.structure.record;
        const fields = test_env.module_env.types.getRecordFieldsSlice(record.fields);
        try testing.expectEqual(@as(usize, 1), fields.len);
        const kind_var = fields.items(.presence)[0].presenceVar() orelse return error.TestUnexpectedResult;
        return test_env.module_env.types.resolveVar(kind_var).desc.content;
    }
    return error.TestUnexpectedResult;
}

test "check type - record - default - def-referencing default checks against the field type" {
    const source =
        \\main! = |_| {}
        \\
        \\Cfg := { a: U8 ?? foo }
        \\
        \\foo = 10
        \\
        \\other : U64
        \\other = foo
    ;
    // A default is any pure expression, typed at finalize against an
    // instantiated copy of its field type. `other` pins `foo : U64`, so the
    // U8 field's default mismatches—through the reference, not a literal.
    try checkTypesModule(source, .fail_first, "Type Mismatch");
}

test "check type - record - default - def-referencing default is accepted" {
    const source =
        \\main! = |_| {}
        \\
        \\Cfg := { a: U8 ?? foo }
        \\
        \\foo : U8
        \\foo = 10
        \\
        \\c : Cfg
        \\c = Cfg.{ a: 1 }
        \\
        \\use_it = c.a
    ;
    // The heir of the old "alias-mediated gap" scenario: a def-referencing
    // default is now legal, and the cycle it COULD form is what the
    // canonicalization cycle pass and the checker's dispatch residue judge
    // (design.md "Defaulted Fields"). No cycle here: `foo` never touches
    // `Cfg`, so everything checks cleanly.
    var test_env = try TestEnv.init("Test", source);
    defer test_env.deinit();

    try test_env.assertCanErrors(&.{});
    try std.testing.expectEqual(0, test_env.checker.problems.problems.items.len);
}

test "check type - record - default - effectful default via type decl rejected at finalize" {
    const source =
        \\main! = |_| {}
        \\
        \\eff! : {} => U8
        \\eff! = |_| 5
        \\
        \\Cfg := { a: U8 ?? eff!({}) }
        \\
        \\c : Cfg
        \\c = Cfg.{ a: 1 }
    ;
    // The LIVE purity judgment (design.md "Defaulted Fields"): the compiler
    // materializes a default at every omitting construction site, so an
    // effectful default is rejected at finalize—even though every
    // construction in this module supplies the field.
    try checkTypesModule(source, .fail_first, "Effectful Default Value");
}

test "check type - record - default - parametric default accepted (review H6)" {
    const source =
        \\main! = |_| {}
        \\
        \\Pair(x) := { items: List(x) ?? [] }
        \\
        \\p : Pair(U8)
        \\p = Pair.{}
    ;
    // Defaults materialize PER SPECIALIZATION (design.md "Defaulted
    // Fields"): a parametric field lowers its default at each site's
    // monotype, so `?? []` on `List(x)` is legal and `Pair(U8)` gets a
    // `List(U8)` default.
    try checkTypesModule(source, .{ .pass = .{ .def = "p" } },
        \\Pair(U8)
    );
}

test "check type - record - default - parametric literal default rejected" {
    const source =
        \\main! = |_| {}
        \\
        \\Config(a) := { value: a ?? 0 }
        \\
        \\config : Config(Str)
        \\config = Config.{}
    ;
    // The default EXPRESSION may be polymorphic (`?? []` is pinned accepted
    // above), but this default hangs a `from_numeral` constraint on the
    // parameter `a`, and defaults are OBLIGATION-FREE: type declarations
    // carry no where clauses and none are inferred, so there is nowhere the
    // requirement could live (design.md "Defaulted Fields").
    try checkTypesModule(source, .fail_first, "Default Constrains A Type Parameter");
}

test "check type - record - default - constrained helper call carries the constraint" {
    const source =
        \\main! = |_| {}
        \\
        \\zero : {} -> a where [a.from_numeral : Numeral -> Try(a, [InvalidNumeral(Str)])]
        \\zero = |_| 0
        \\
        \\Config(a) := { value : a ?? zero({}) }
        \\
        \\config : Config(Str)
        \\config = Config.{}
    ;
    // A CALL of a where-constrained helper: the constraint arrives through
    // `zero`'s instantiated scheme rather than a literal written in the
    // default, and the constraint-based judgment sees both identically (the
    // constraint parks on the same parameter copy).
    try checkTypesModule(source, .fail_with,
        \\**Default Constrains A Type Parameter**
        \\The default value for the `value` field requires the type parameter `a` to have a `from_numeral` method.
        \\```roc
        \\Config(a) := { value : a ?? zero({}) }
        \\```
        \\                            ^^^^^^^^
        \\
        \\A field default can never place a requirement on the type's parameters: type declarations do not carry where clauses, and the compiler never infers such requirements onto a type. Make the field's type concrete, or use a default value that demands nothing of the parameter.
        \\
        \\
    );
}

test "check type - record - default - unannotated numeral reference carries the constraint" {
    const source =
        \\main! = |_| {}
        \\
        \\zero = 0
        \\
        \\Config(a) := { value : a ?? zero }
        \\
        \\config : Config(Str)
        \\config = Config.{}
    ;
    // An UNANNOTATED top-level numeral def generalizes with its
    // `from_numeral` constraint still pending (it is not boundary-defaulted
    // before defaults are checked), so referencing it from a default smuggles
    // the same constraint as writing the literal inline—and the judgment
    // rejects both identically.
    try checkTypesModule(source, .fail_with,
        \\**Default Constrains A Type Parameter**
        \\The default value for the `value` field requires the type parameter `a` to have a `from_numeral` method.
        \\```roc
        \\Config(a) := { value : a ?? zero }
        \\```
        \\                            ^^^^
        \\
        \\A field default can never place a requirement on the type's parameters: type declarations do not carry where clauses, and the compiler never infers such requirements onto a type. Make the field's type concrete, or use a default value that demands nothing of the parameter.
        \\
        \\
    );
}

test "check type - record - default - internal numeral on concrete field accepted" {
    const source =
        \\main! = |_| {}
        \\
        \\Config := { value : U8 ?? 1 + 2 }
        \\
        \\config : Config
        \\config = Config.{}
    ;
    // Internal numeral constraints discharge against the concrete field
    // type (or default normally); they never touch a declaration
    // parameter, so the parameter-constraint judgment stays silent.
    try checkTypesModule(source, .{ .pass = .{ .def = "config" } },
        \\Config
    );
}

test "check type - record - default - unconstrained generic helper on parametric field accepted" {
    const source =
        \\main! = |_| {}
        \\
        \\id = |x| x
        \\
        \\Config(a) := { items : List(a) ?? id([]) }
        \\
        \\config : Config(Str)
        \\config = Config.{}
    ;
    // A helper whose scheme carries no dispatch constraints demands nothing
    // of the parameter: unconstrained parametricity stays legal.
    try checkTypesModule(source, .{ .pass = .{ .def = "config" } },
        \\Config(Str)
    );
}

test "check type - record - default - structurally pinning list default rejected" {
    const source =
        \\main! = |_| {}
        \\
        \\Config(a) := { value : a ?? [] }
        \\
        \\config : Config(Str)
        \\config = Config.{}
    ;
    // The structural-pin arm of the judgment (formerly an empirical panic:
    // postcheck "instantiation unified a List with a non-List type"): `[]`
    // unifies the parameter's copy with `List(elem)`, silently deciding `a`
    // for every specialization. No dispatch constraint is involved—the
    // parked and deferred evidence are both empty—so only the copy's
    // resolution to structure can convict, with the method-less wording.
    try checkTypesModule(source, .fail_with,
        \\**Default Constrains A Type Parameter**
        \\The default value for the `value` field forces the type parameter `a` to a concrete type.
        \\```roc
        \\Config(a) := { value : a ?? [] }
        \\```
        \\                            ^^
        \\
        \\A field default can never place a requirement on the type's parameters: type declarations do not carry where clauses, and the compiler never infers such requirements onto a type. Make the field's type concrete, or use a default value that demands nothing of the parameter.
        \\
        \\
    );
}

test "check type - record - default - structurally pinning record default rejected" {
    const source =
        \\main! = |_| {}
        \\
        \\Config(a) := { value : a ?? {} }
        \\
        \\config : Config(Str)
        \\config = Config.{}
    ;
    // Same structural pin through a record literal: `{}` forces the
    // parameter's copy to record structure.
    try checkTypesModule(source, .fail_first, "Default Constrains A Type Parameter");
}

test "check type - record - default - structurally pinning function default rejected" {
    const source =
        \\main! = |_| {}
        \\
        \\Config(a) := { value : a ?? (|x| x) }
        \\
        \\config : Config(Str)
        \\config = Config.{}
    ;
    // Same structural pin through a function value: the lambda forces the
    // parameter's copy to function structure.
    try checkTypesModule(source, .fail_first, "Default Constrains A Type Parameter");
}

test "check type - record - default - parameter-aliasing default rejected" {
    const source =
        \\main! = |_| {}
        \\
        \\Pair(a, b) := { pair : (List(a), List(b)) ?? (|x| (x, x))([]) }
        \\
        \\p : Pair(U8, Str)
        \\p = Pair.{}
    ;
    // The parameter-aliasing arm of the judgment (formerly an empirical
    // panic: postcheck "instantiation unified two different primitive
    // types"): duplicating one `[]` into both tuple slots unifies the
    // copies of `a` and `b` WITH EACH OTHER without pinning either, so
    // every per-parameter rule passes (the merged root is still flex and
    // unconstrained)—only the pairwise shared-root judgment can convict,
    // naming both parameters.
    try checkTypesModule(source, .fail_with,
        \\**Default Constrains A Type Parameter**
        \\The default value for the `pair` field forces the type parameters `a` and `b` to be the same type.
        \\```roc
        \\Pair(a, b) := { pair : (List(a), List(b)) ?? (|x| (x, x))([]) }
        \\```
        \\                                             ^^^^^^^^^^^^^^^^
        \\
        \\A field default can never place a requirement on the type's parameters: type declarations do not carry where clauses, and the compiler never infers such requirements onto a type. Make the field's type concrete, or use a default value that demands nothing of the parameter.
        \\
        \\
    );
}

test "check type - record - default - block-local parameter-aliasing default rejected" {
    const source =
        \\main! = |_| {}
        \\
        \\Pair(a, b) := { pair : (List(a), List(b)) ?? {
        \\    same = []
        \\    (same, same)
        \\} }
        \\
        \\p : Pair(U8, Str)
        \\p = Pair.{}
    ;
    // Same aliasing through a block-local binding: `same` is one list var
    // used in both tuple slots, merging the copies of `a` and `b`.
    try checkTypesModule(source, .fail_first, "Default Constrains A Type Parameter");
}

test "check type - record - default - independent parametric tuple default accepted" {
    const source =
        \\main! = |_| {}
        \\
        \\Pair(a, b) := { pair : (List(a), List(b)) ?? ([], []) }
        \\
        \\p : Pair(U8, Str)
        \\p = Pair.{}
    ;
    // Two INDEPENDENT parametric literals demand nothing: each `[]` is its
    // own list var, so both parameter copies stay flex and unmerged—
    // unconstrained parametricity stays legal per slot.
    try checkTypesModule(source, .{ .pass = .{ .def = "p" } },
        \\Pair(U8, Str)
    );
}

test "check type - record - default - indirect reference that never omits is accepted" {
    const source =
        \\main! = |_| {}
        \\
        \\X := { a: U8 ?? helper }
        \\
        \\x : X
        \\x = X.{ a: 1 }
        \\
        \\helper = x.a
    ;
    // The default references `helper`, which reads the very field the
    // default fills—but through a construction that SUPPLIES the field, so
    // no materialization cycle exists and the cycle pass accepts it
    // (design.md "Defaulted Fields"; the omitting variant is pinned as a
    // rejection in src/canonicalize/test/optional_field_test.zig).
    var test_env = try TestEnv.init("Test", source);
    defer test_env.deinit();

    try test_env.assertCanErrors(&.{});
    try std.testing.expectEqual(0, test_env.checker.problems.problems.items.len);
}

test "check type - record - default - omitted recursive default is rejected at Can" {
    const source =
        \\main! = |_| {}
        \\
        \\Node := { next : Node ?? Node.{} }
        \\
        \\root : Node
        \\root = Node.{}
    ;
    // `Node.{}` inside the default omits `next` and therefore materializes
    // this same default again: a pure omission self-edge, caught by the
    // canonicalization cycle pass now that omission sites are explicit
    // nominal constructions (the checker's residue only judges edges CAN
    // cannot see). The default is dropped, `next` degrades to required, and
    // the follow-on missing-field type error on `root` is expected—only the
    // CAN error set is asserted here.
    var test_env = try TestEnv.init("Test", source);
    defer test_env.deinit();

    try test_env.assertCanErrors(&.{"Default Value Cycle"});
}

test "check type - record - default - dispatch-mediated cycle is check's residue" {
    const source =
        \\main! = |_| {}
        \\
        \\Cfg := { x : U8 ?? go(Cfg.{ x: 1 }) }.{
        \\    make = |_cfg| Cfg.{}.x
        \\}
        \\
        \\go = |c| c.make()
    ;
    // The cycle threads through an edge canonicalization CANNOT see: the
    // default references `go` (a CAN-visible reference edge), but `go`
    // dispatches on its PARAMETER (`c.make()`), and the argument
    // `Cfg.{ x: 1 }` supplies `x`, so CAN records no omission edge either.
    // Only constraint discharge resolves `make`—whose body's `Cfg.{}` omits
    // `x`—so the checker's residue walk must close the cycle: the site's
    // constraint var inside `go`'s generalized body is joined to the
    // discharged copy through the recorded scheme-use pairs (the site var
    // itself never equals the instantiation's var; generalization copies it
    // per use).
    var test_env = try TestEnv.init("Test", source);
    defer test_env.deinit();

    try test_env.assertCanErrors(&.{});
    try std.testing.expectEqual(1, test_env.checker.problems.problems.items.len);
    try std.testing.expectEqualStrings(
        "recursive_default_value",
        @tagName(test_env.checker.problems.problems.items[0]),
    );
}

test "check type - record - default - function-valued default referencing a def is accepted" {
    const source =
        \\main! = |_| {}
        \\
        \\Cfg := { n : U8 ?? 0, mk : (U8 -> Cfg) ?? make }
        \\
        \\make : U8 -> Cfg
        \\make = |x| Cfg.{ n: x }
    ;
    // Materializing `mk`'s default only creates the `make` function value—
    // its body is NOT evaluated at materialization, so the omission of `mk`
    // inside that body is no edge and there is no cycle. The residue walk
    // follows canonicalization's DefaultCycles rule: a lambda reached as a
    // VALUE does not walk its body (CAN pins the same acceptance in
    // src/canonicalize/test/optional_field_test.zig).
    var test_env = try TestEnv.init("Test", source);
    defer test_env.deinit();

    try test_env.assertCanErrors(&.{});
    try std.testing.expectEqual(0, test_env.checker.problems.problems.items.len);
}

test "check type - record - default - value-position lambda default with omission accepted" {
    const source =
        \\main! = |_| {}
        \\
        \\Cfg := { n : U8 ?? 0, mk : ({} -> Cfg) ?? (|{}| Cfg.{}) }
    ;
    // The default IS a lambda value whose body omits both fields:
    // materialization creates the closure without running the body, so no
    // cycle exists and the walk must not descend the value-position body.
    var test_env = try TestEnv.init("Test", source);
    defer test_env.deinit();

    try test_env.assertCanErrors(&.{});
    try std.testing.expectEqual(0, test_env.checker.problems.problems.items.len);
}

test "check type - record - default - immediately-invoked lambda cycle behind dispatch is check's residue" {
    const source =
        \\main! = |_| {}
        \\
        \\Cfg := { x : U8 ?? go(Cfg.{ x: 1 }) }.{
        \\    make = |_cfg| (|{}| Cfg.{}.x)({})
        \\}
        \\
        \\go = |c| c.make()
    ;
    // The dispatch-mediated shape above, with the omitting construction
    // moved inside an immediately-invoked lambda in `make`'s body: CAN sees
    // neither the dispatch edge nor the IIFE it guards, so only the
    // checker's walk can close the cycle—the stamped target's body is
    // INVOKED (so it walks), and the direct-callee lambda inside it is
    // invoked too (so its body walks to the omission). If either invoked
    // position were treated as a value, this cycle would be missed.
    var test_env = try TestEnv.init("Test", source);
    defer test_env.deinit();

    try test_env.assertCanErrors(&.{});
    try std.testing.expectEqual(1, test_env.checker.problems.problems.items.len);
    try std.testing.expectEqualStrings(
        "recursive_default_value",
        @tagName(test_env.checker.problems.problems.items[0]),
    );
}

test "check type - record - default - cycle through a default-local binding is check's residue" {
    const source =
        \\main! = |_| {}
        \\
        \\Loop := { a : U8 ?? { f = |_| Loop.{}.a
        \\                      f({}) } }
        \\
        \\x : Loop
        \\x = Loop.{}
    ;
    // The invoked callee resolves to a binding LOCAL to the default
    // expression itself (a block statement), not to a top-level def:
    // canonicalization's DefaultCycles pass does not map default-local
    // binders, so the residue walk must record block-statement pattern
    // bindings encountered during the walk and follow an invoked lookup
    // into the bound lambda's body, where `Loop.{}` omits `a` and closes
    // the cycle. Without the local-binding edge this materialization
    // diverges at compile time instead of being rejected.
    var test_env = try TestEnv.init("Test", source);
    defer test_env.deinit();

    try test_env.assertCanErrors(&.{});
    try std.testing.expectEqual(1, test_env.checker.problems.problems.items.len);
    try std.testing.expectEqualStrings(
        "recursive_default_value",
        @tagName(test_env.checker.problems.problems.items[0]),
    );
}

test "check type - record - default - acyclic default-local binding is accepted" {
    const source =
        \\main! = |_| {}
        \\
        \\Cfg := { a : U8 ?? { f = |n| n + 1
        \\                     f(4) } }
        \\
        \\x : Cfg
        \\x = Cfg.{}
    ;
    // The rejected side's acyclic twin: the local binding's lambda body
    // reaches no omitting construction, so following the invoked
    // local-binding edge must not manufacture a cycle.
    var test_env = try TestEnv.init("Test", source);
    defer test_env.deinit();

    try test_env.assertCanErrors(&.{});
    try std.testing.expectEqual(0, test_env.checker.problems.problems.items.len);
}

test "check type - record - default - call through def reference is CAN's cycle" {
    const source =
        \\main! = |_| {}
        \\
        \\Loop := { a : U8 ?? go({}) }
        \\
        \\go = |_| Loop.{}.a
    ;
    // The callee is a name-resolvable REFERENCE, but the call still
    // evaluates `go`'s body at materialization, and that body's `Loop.{}`
    // omits `a`: invoked-ness follows the reference to the def's body. The
    // whole path is name-resolvable, so canonicalization's DefaultCycles
    // pass owns it (its invoked-flavored def nodes; positive pin in
    // src/canonicalize/test/optional_field_test.zig): CAN reports the
    // cycle and drops the default, so the checker's residue never sees it.
    // The follow-on missing-field type error on `go`'s now-required `a` is
    // expected—only the CAN error set is asserted here. The residue keeps
    // owning invoked-ness where the invocation is dispatch-mediated (see
    // the dispatch/IIFE tests above).
    var test_env = try TestEnv.init("Test", source);
    defer test_env.deinit();

    try test_env.assertCanErrors(&.{"Default Value Cycle"});
    for (test_env.checker.problems.problems.items) |problem| {
        try std.testing.expect(problem != .recursive_default_value);
    }
}

test "check type - record - default - higher-order argument cycle is CAN's" {
    const source =
        \\main! = |_| {}
        \\
        \\X := { a : U8 ?? apply(make) }
        \\
        \\apply = |g| g({})
        \\
        \\make = |_| X.{}.a
    ;
    // `apply` calls its PARAMETER—an edge no walk can name-resolve—but the
    // conservative argument rule treats every argument of a walked call as
    // invoked, so `make`'s body walks in canonicalization's DefaultCycles
    // pass and the whole cycle is name-resolvable: CAN reports it and drops
    // the default before the checker's residue runs (positive pin in
    // src/canonicalize/test/optional_field_test.zig). Only the CAN error
    // set is asserted; follow-on type errors from the now-required field
    // are expected.
    var test_env = try TestEnv.init("Test", source);
    defer test_env.deinit();

    try test_env.assertCanErrors(&.{"Default Value Cycle"});
    for (test_env.checker.problems.problems.items) |problem| {
        try std.testing.expect(problem != .recursive_default_value);
    }
}

test "check type - record - default - cycle through a def-body block binding is check's residue" {
    const source =
        \\main! = |_| {}
        \\
        \\Loop := { a : U8 ?? f({}) }
        \\
        \\f = {
        \\    g = |_| Loop.{}.a
        \\    g
        \\}
    ;
    // Invoked-ness flows through the called def's block RESULT position,
    // where the final expression is a lookup of a binding LOCAL to that
    // def's body: canonicalization's DefaultCycles pass maps only top-level
    // binders, so the invoked lookup of `g` is terminal there and CAN
    // accepts. The residue walk owns it: the invoked `.e_block` arm records
    // the block's statement bindings BEFORE its final expression drains (the
    // value walk has not popped the block yet), so the invoked lookup
    // resolves to `g`'s lambda, whose body's `Loop.{}` omits `a` and closes
    // the cycle.
    var test_env = try TestEnv.init("Test", source);
    defer test_env.deinit();

    try test_env.assertCanErrors(&.{});
    try std.testing.expectEqual(1, test_env.checker.problems.problems.items.len);
    try std.testing.expectEqualStrings(
        "recursive_default_value",
        @tagName(test_env.checker.problems.problems.items[0]),
    );
}

test "check type - record - default - associated-value-mediated cycle is check's residue" {
    const source =
        \\main! = |_| {}
        \\
        \\Alias : Cfg
        \\
        \\Cfg := { x : U8 ?? Alias.fallback }.{
        \\    fallback = Cfg.{}.x
        \\}
    ;
    // The default references the associated value through a local ALIAS of
    // the declaring type: `Alias.fallback` canonicalizes to
    // `e_lookup_associated_local` (a direct `Cfg.fallback` resolves in
    // scope and is CAN's cycle). Canonicalization CANNOT resolve the alias
    // form to its target def—resolution follows transparent aliases
    // through the type store (`resolveAssociatedLookup` in
    // src/check/Check.zig), which only exists after checking—so the
    // lookup is terminal in DefaultCycles and CAN accepts. The checker's
    // residue walk owns the edge: checking rewrites the lookup to
    // `e_lookup_associated_resolved`, and the walk's value arm follows the
    // same-module target def into `fallback`'s body, whose `Cfg.{}` omits
    // `x` and closes the cycle.
    var test_env = try TestEnv.init("Test", source);
    defer test_env.deinit();

    try test_env.assertCanErrors(&.{});
    try std.testing.expectEqual(1, test_env.checker.problems.problems.items.len);
    try std.testing.expectEqualStrings(
        "recursive_default_value",
        @tagName(test_env.checker.problems.problems.items[0]),
    );
}

test "check type - record - default - invoked associated-value cycle is check's residue" {
    const source =
        \\main! = |_| {}
        \\
        \\Alias : Cfg
        \\
        \\Cfg := { x : U8 ?? Alias.mk({}) }.{
        \\    mk = |_| Cfg.{}.x
        \\}
    ;
    // The invoked twin of the test above: the default CALLS the associated
    // value through the alias, so only invoked-ness reaches the lambda's
    // body (a lambda reached as a value does not walk its body). CAN still
    // cannot resolve the aliased associated callee, so the checker's
    // residue walk must follow the invoked resolved reference into `mk`'s
    // body, where `Cfg.{}` omits `x` and closes the cycle.
    var test_env = try TestEnv.init("Test", source);
    defer test_env.deinit();

    try test_env.assertCanErrors(&.{});
    try std.testing.expectEqual(1, test_env.checker.problems.problems.items.len);
    try std.testing.expectEqualStrings(
        "recursive_default_value",
        @tagName(test_env.checker.problems.problems.items[0]),
    );
}

test "check type - record - default - nested omitted defaults terminate" {
    const source =
        \\main! = |_| {}
        \\
        \\Inner := { value : U8 ?? 1 }
        \\Outer := { inner : Inner ?? Inner.{} }
        \\
        \\root : Outer
        \\root = Outer.{}
        \\
        \\value = root.inner.value
    ;
    try checkTypesModule(source, .{ .pass = .{ .def = "value" } }, "U8");
}

test "check type - record - default - module-constant default accepted and materialized" {
    const source =
        \\main! = |_| {}
        \\
        \\ten : U8
        \\ten = 10
        \\
        \\X := { a: U8 ?? ten }
        \\
        \\x : X
        \\x = X.{}
        \\
        \\use_it = x.a
    ;
    // A non-cycling reference to a module constant is an ordinary pure
    // default: accepted, typed against the field, and materialized at the
    // omitting construction (runtime value pinned in eval tests).
    var test_env = try TestEnv.init("Test", source);
    defer test_env.deinit();

    try test_env.assertCanErrors(&.{});
    try std.testing.expectEqual(0, test_env.checker.problems.problems.items.len);
}

test "check type - record - default - pure call default accepted" {
    const source =
        \\main! = |_| {}
        \\
        \\get_default : {} -> U8
        \\get_default = |_| 5
        \\
        \\MyRecord := { count: U8 ?? get_default({}) }
        \\
        \\my_record : MyRecord
        \\my_record = MyRecord.{ count: 1 }
    ;
    // A PURE call is a legal default; only effectful defaults are rejected
    // (the finalize-time purity judgment, pinned above).
    var test_env = try TestEnv.init("Test", source);
    defer test_env.deinit();

    try test_env.assertCanErrors(&.{});
    try std.testing.expectEqual(0, test_env.checker.problems.problems.items.len);
}

test "check type - record - default - structural default rejected at Can (was: separately written defaults)" {
    const source =
        \\main! = |_| {}
        \\
        \\a : { x: U8 ?? 1 }
        \\a = { x: 1 }
        \\
        \\b : { x: U8 ?? 2 }
        \\b = { x: 2 }
        \\
        \\lst = [a, b]
    ;
    // Post-restriction, a structural row cannot carry a `??` default, so the
    // separately-written-defaults conflict this test used to pin is no
    // longer constructible from source: both annotations reject at
    // canonicalization and the defaults drop (the fields degrade to plain
    // required and are supplied, so `lst` then checks—`a` and `b` are the
    // same shape). The
    // Incompatible Defaults report and the `defaulted(d1) ~ defaulted(d2)`
    // unify rule remain as identity-skew invariants, pinned at the unify
    // level (unify_test "different default identities still mismatch") and
    // rendered by report.zig's snapshot divert. Full report text for this
    // rejection is pinned in test/snapshots/record_default_structural_rejected.md.
    var test_env = try TestEnv.init("Test", source);
    defer test_env.deinit();

    try test_env.assertCanErrors(&.{
        "Default Not Allowed In Structural Record",
        "Default Not Allowed In Structural Record",
    });
    try std.testing.expectEqual(0, test_env.checker.problems.problems.items.len);
}

test "check type - record - default - inline annotation default rejected at Can (was: incompatible defaults via annotation)" {
    const source =
        \\main! = |_| {}
        \\
        \\a : { x: U8 ?? 1 }
        \\a = { x: 1 }
        \\
        \\b : { x: U8 ?? 2 }
        \\b = a
    ;
    // Same as above through the annotation context: both inline defaults
    // reject at canonicalization, the defaults drop, and `b = a` then
    // checks (same required shape).
    var test_env = try TestEnv.init("Test", source);
    defer test_env.deinit();

    try test_env.assertCanErrors(&.{
        "Default Not Allowed In Structural Record",
        "Default Not Allowed In Structural Record",
    });
    try std.testing.expectEqual(0, test_env.checker.problems.problems.items.len);
}

test "check type - record - default - nominal-shared default is one identity" {
    const source =
        \\main! = |_| {}
        \\
        \\Cfg := { x: U8 ?? 1 }
        \\
        \\a : Cfg
        \\a = Cfg.{}
        \\
        \\b : Cfg
        \\b = Cfg.{}
        \\
        \\lst = [a, b]
    ;
    // One written default is one identity: both constructions instantiate
    // the same declaration, so the defaulted kinds carry equal identities
    // and the values mix freely.
    try checkTypesModule(source, .{ .pass = .{ .def = "lst" } },
        \\List(Cfg)
    );
}

test "check type - record - opt - optional access on missing field" {
    // spellchecker:off
    const source =
        \\main! = |_| {}
        \\
        \\my_record : { hello: Str }
        \\my_record = { hello : "hi" }
        \\
        \\use_it : U8
        \\use_it = my_record.?world ?? 7
    ;
    // `.?` on a field a closed record does not declare AT ALL is a
    // missing-field error: optionality is opt-in via `?:`, so an undeclared
    // field cannot be absorbed as optional and probing for it is almost
    // certainly a bug (design.md "Field Kinds (All-Dynamic Optional
    // Fields)", width absorption).
    try checkTypesModule(source, .fail_with,
        \\**Type Mismatch**
        \\This record does not have a field named `world`.
        \\```roc
        \\use_it = my_record.?world ?? 7
        \\```
        \\                  ^^^^^^^
        \\
        \\This is often due to a typo. The most similar fields are:
        \\
        \\    - `hello`
        \\
        \\So maybe `world` should be `hello`?
        \\
        \\
    );
}

test "check type - record - opt - sealed omitted field keeps row" {
    // spellchecker:off
    const source =
        \\main! = |_| {}
        \\
        \\my_record : { world ?: U8 }
        \\my_record = {}
    ;
    // The omit side of design.md "Existential Presence": the body may omit the
    // optional field, and the exported type still keeps `world ?: U8`—the
    // row survives unification with the empty record (each undetermined
    // presence binds absent, then the seal hides that fact), rather than the
    // def's type collapsing to `{}`.
    try checkTypesModule(source, .{ .pass = .{ .def = "my_record" } },
        \\{ world ?: U8 }
    );
}

test "check type - record - opt - sealed omitted field optional access defaults" {
    // spellchecker:off
    const source =
        \\main! = |_| {}
        \\
        \\my_record : { world ?: U8 }
        \\my_record = {}
        \\
        \\use_it : U8
        \\use_it = my_record.?world ?? 7
    ;
    // The always-Err side of sealing: the body omitted the optional field, so
    // the consumer's `.?world` is always Err and the default is taken—
    // still well-typed, exactly like the always-Ok side.
    try checkTypesModule(source, .{ .pass = .{ .def = "use_it" } },
        \\U8
    );
}

test "check type - record - opt - function arg caller may omit or supply" {
    // spellchecker:off
    const source =
        \\main! = |_| {}
        \\
        \\get_world : { world ?: U8 } -> U8
        \\get_world = |r| r.?world ?? 0
        \\
        \\use_a : U8
        \\use_a = get_world({})
        \\
        \\use_b : U8
        \\use_b = get_world({ world : 3 })
    ;
    // The forall side at call sites: each call instantiates a fresh flex
    // presence, so one caller may omit `world` (presence binds absent) and
    // another may supply it (presence binds present)—independently.
    try checkTypesModule(source, .{ .pass = .{ .def = "use_b" } },
        \\U8
    );
}

test "check type - record - opt - sealed optional passed where required expected (fail)" {
    // spellchecker:off
    const source =
        \\main! = |_| {}
        \\
        \\my_record : { world ?: U8 }
        \\my_record = { world : 5 }
        \\
        \\needs_world : { world : U8 } -> U8
        \\needs_world = |r| r.world
        \\
        \\use_it : U8
        \\use_it = needs_world(my_record)
    ;
    // The actual-direction presence hint: the sealed value's `world` may be
    // missing (as far as consumers know), so it cannot satisfy a parameter
    // that requires `world` to always be present.
    try checkTypesModule(source, .fail_with,
        \\**Type Mismatch**
        \\The first argument being passed to this function has the wrong type.
        \\```roc
        \\use_it = needs_world(my_record)
        \\```
        \\                     ^^^^^^^^^
        \\
        \\This argument has the type:
        \\
        \\    { world ?: U8 }
        \\
        \\But `needs_world` needs the first argument to be:
        \\
        \\    { world: U8 }
        \\
        \\**Hint:** The `world` field is optional here, so it may be missing—but I expected a record whose `world` field is always present.
        \\
        \\
    );
}

// anonymous type equality (is_eq) //

test "check type - record equality - same records are equal" {
    const source =
        \\{ x: 1, y: 2 } == { x: 1, y: 2 }
    ;
    try checkTypesExpr(source, .pass, "Bool");
}

test "check type - tuple equality - same tuples are equal" {
    const source =
        \\(1, 2) == (1, 2)
    ;
    try checkTypesExpr(source, .pass, "Bool");
}

test "check type - empty record equality" {
    const source =
        \\{} == {}
    ;
    try checkTypesExpr(source, .pass, "Bool");
}

test "check type - tuple with function element - no is_eq" {
    // Tuples containing functions should not have is_eq because functions don't have is_eq
    const source =
        \\(1, |a| a) == (1, |a| a)
    ;
    try checkTypesExpr(source, .fail, "Type Does Not Support Equality");
}

test "check type - nested record equality" {
    // Nested records should type-check as Bool
    const source =
        \\{ a: { x: 1 }, b: 2 } == { a: { x: 1 }, b: 2 }
    ;
    try checkTypesExpr(source, .pass, "Bool");
}

test "check type - nested tuple equality" {
    // Nested tuples should type-check as Bool
    const source =
        \\((1, 2), 3) == ((1, 2), 3)
    ;
    try checkTypesExpr(source, .pass, "Bool");
}

test "check type - nested record with function - no is_eq" {
    // Nested records containing functions should not have is_eq
    const source =
        \\{ a: { f: |x| x } } == { a: { f: |x| x } }
    ;
    try checkTypesExpr(source, .fail, "Type Does Not Support Equality");
}

test "check type - tag union equality" {
    // Tag unions should type-check for equality
    const source =
        \\Ok(1) == Ok(1)
    ;
    try checkTypesExpr(source, .pass, "Bool");
}

test "check type - tag union with function payload - no is_eq" {
    // Tag unions with function payloads should not have is_eq
    const source =
        \\Fn(|x| x) == Fn(|x| x)
    ;
    try checkTypesExpr(source, .fail, "Type Does Not Support Equality");
}

test "check type - direct lambda equality - no is_eq" {
    // Lambdas/functions should not support equality comparison
    const source =
        \\(|x| x) == (|y| y)
    ;
    try checkTypesExpr(source, .fail, "Type Does Not Support Equality");
}

test "check type - lambda equality - a numeral argument is decided by relating its plus requirements" {
    // `x + n` and `x + 1` are two `plus` requirements on one `x`, whose
    // relation makes the literal `1` a `U64` rather than defaulting it first.
    var test_env = try TestEnv.init("Test",
        \\f = |args| {
        \\    n = List.len(args)
        \\    {
        \\        dbg "lhs"
        \\        |x| x + n
        \\    } == {
        \\        dbg "rhs"
        \\        |x| x + 1
        \\    }
        \\}
    );
    defer test_env.deinit();

    try test_env.assertTypeErrorTitles(&.{"Type Does Not Support Equality"});
}

test "check type - lambda equality - plus operands at two types are a type mismatch" {
    var test_env = try TestEnv.init("Test",
        \\f = |args| {
        \\    n = List.len(args)
        \\    {
        \\        dbg "lhs"
        \\        |x| x + n
        \\    } == {
        \\        dbg "rhs"
        \\        |x| x + "s"
        \\    }
        \\}
    );
    defer test_env.deinit();

    try test_env.assertTypeErrorTitles(&.{ "Type Mismatch", "Type Does Not Support Equality" });
}

// anonymous type inequality (desugars to is_eq().not()) //

test "check type - (a == b) desugars to a.is_eq(b) with unified args" {
    // `a == b` desugars to `a.is_eq(b)` with additional constraint that a and b have the same type
    const src_binop =
        \\|a, b| a == b
    ;

    // The binop version unifies a and b, so they have the same type variable
    const expected_binop: []const u8 = "c, c -> Bool where [c.is_eq : c, c -> Bool]";
    try checkTypesExpr(src_binop, .pass, expected_binop);

    // The direct method call version does NOT unify a and b
    const src_direct =
        \\|a, b| a.is_eq(b)
    ;
    const expected_direct: []const u8 = "c, d -> e where [c.is_eq : c, d -> e]";
    try checkTypesExpr(src_direct, .pass, expected_direct);
}

test "check type - (a != b) desugars to a.is_eq(b).not() with unified args" {
    // `a != b` desugars to `a.is_eq(b).not()` with additional constraint that a and b have the same type
    const src_binop =
        \\|a, b| a != b
    ;

    // The binop version unifies a and b, so they have the same type variable
    const expected_binop: []const u8 = "c, c -> Bool where [c.is_eq : c, c -> Bool]";
    try checkTypesExpr(src_binop, .pass, expected_binop);

    // The direct method call version does NOT unify a and b
    const src_direct =
        \\|a, b| a.is_eq(b).not()
    ;
    const expected_direct: []const u8 = "c, d -> e where [c.is_eq : c, d -> f, f.not : f -> e]";
    try checkTypesExpr(src_direct, .pass, expected_direct);
}

test "check type - record inequality - same records" {
    // != desugars to is_eq().not(), result type is whatever not returns
    const source =
        \\{ x: 1, y: 2 } != { x: 1, y: 2 }
    ;
    // For concrete types, the constraint resolves to Bool since record.is_eq returns Bool and Bool.not returns Bool
    try checkTypesExpr(source, .pass, "Bool");
}

test "check type - record inequality - diff records" {
    const source =
        \\{ x: 1, y: 2 } == { x: 1, z: 2 }
    ;
    try checkTypesExpr(source, .fail, "Type Mismatch");
}

test "check type - tuple inequality" {
    const source =
        \\(1, 2) != (1, 2)
    ;
    try checkTypesExpr(source, .pass, "Bool");
}

test "check type - tag union inequality" {
    const source =
        \\Ok(1) != Ok(1)
    ;
    try checkTypesExpr(source, .pass, "Bool");
}

// tags //

test "check type - tag - args" {
    const source =
        \\MyTag("hello", 1)
    ;
    try checkTypesExpr(
        source,
        .pass,
        "[MyTag(Str, Dec)]",
    );
}

test "check type - tag union - tag typo" {
    // Polarity: `Color` in an output position is implicitly open for the
    // value's users, but the annotation still bounds the value's own body, so
    // the unlisted tag is rejected at the expression that produces it.
    const source =
        \\main! = |_| {}
        \\
        \\Color : [Red, Green, Blue]
        \\
        \\color : Color
        \\color = Greeen
    ;
    try checkTypesModule(source, .fail_with,
        \\**Type Mismatch**
        \\This expression produces the tag `Greeen` but the annotated tag union does not list it.
        \\```roc
        \\color = Greeen
        \\```
        \\        ^^^^^^
        \\
        \\It has the type:
        \\
        \\    [Greeen]
        \\
        \\But the annotation says it should be:
        \\
        \\    Color
        \\
        \\A tag union in an output position is open for the callers of this definition, which may use the result at a wider union, but the annotation still bounds the definition itself: it may only produce the tags the annotation lists.
        \\**Hint:** Maybe `Greeen` should be `Green`?
        \\
        \\
    );
}

test "check type - tag union - tag typo hint on an inline output union" {
    // The absent-ext path: the annotation's own union lists the candidates
    // the hint is chosen from.
    const source =
        \\to_color : Str -> [Red, Green, Blue]
        \\to_color = |_| Greeen
    ;
    try checkTypesModule(source, .fail_with,
        \\**Type Mismatch**
        \\This expression produces the tag `Greeen` but the annotated tag union does not list it.
        \\```roc
        \\to_color = |_| Greeen
        \\```
        \\               ^^^^^^
        \\
        \\It has the type:
        \\
        \\    [Greeen]
        \\
        \\But the annotation says it should be:
        \\
        \\    [Blue, Green, Red]
        \\
        \\A tag union in an output position is open for the callers of this definition, which may use the result at a wider union, but the annotation still bounds the definition itself: it may only produce the tags the annotation lists.
        \\**Hint:** Maybe `Greeen` should be `Green`?
        \\
        \\
    );
}

test "check type - tag union - tag typo hint on an explicit open ext" {
    // An anonymous `..` in an output position is generated like absence, so
    // it carries the same hint, and on a function it is also redundant.
    const source =
        \\to_color : Str -> [Red, Green, Blue, ..]
        \\to_color = |_| Greeen
    ;
    try checkTypesModule(source, .{ .fail_with_all = &.{
        \\**Type Mismatch**
        \\This expression produces the tag `Greeen` but the annotated tag union does not list it.
        \\```roc
        \\to_color = |_| Greeen
        \\```
        \\               ^^^^^^
        \\
        \\It has the type:
        \\
        \\    [Greeen]
        \\
        \\But the annotation says it should be:
        \\
        \\    [Blue, Green, Red]
        \\
        \\A tag union in an output position is open for the callers of this definition, which may use the result at a wider union, but the annotation still bounds the definition itself: it may only produce the tags the annotation lists.
        \\**Hint:** Maybe `Greeen` should be `Green`?
        \\
        \\
        ,
        \\**Redundant Open Tag Union**
        \\This tag union has an explicit `..`, but it is already implicitly open.
        \\```roc
        \\to_color : Str -> [Red, Green, Blue, ..]
        \\```
        \\                                     ^^
        \\
        \\
        \\Tag unions in output positions, like the return type of a function, are automatically open. Remove the `..` or bind it to a named type variable like `..others` if you want to refer to the extension elsewhere.
        \\
        \\
    } }, "");
}

test "check type - tag union - no tag typo hint without a close match" {
    // `Purple` is not within typo distance of any listed tag, so the report
    // ends without a hint.
    const source =
        \\main! = |_| {}
        \\
        \\Color : [Red, Green, Blue]
        \\
        \\color : Color
        \\color = Purple
    ;
    try checkTypesModule(source, .fail_with,
        \\**Type Mismatch**
        \\This expression produces the tag `Purple` but the annotated tag union does not list it.
        \\```roc
        \\color = Purple
        \\```
        \\        ^^^^^^
        \\
        \\It has the type:
        \\
        \\    [Purple]
        \\
        \\But the annotation says it should be:
        \\
        \\    Color
        \\
        \\A tag union in an output position is open for the callers of this definition, which may use the result at a wider union, but the annotation still bounds the definition itself: it may only produce the tags the annotation lists.
        \\
        \\
    );
}

test "check type - tag union - tag typo in input position" {
    // In an input position the alias stays closed, so the typo is an ordinary
    // mismatch at the call.
    const source =
        \\main! = |_| {}
        \\
        \\Color : [Red, Green, Blue]
        \\
        \\to_str : Color -> Str
        \\to_str = |_| "color"
        \\
        \\name = to_str(Greeen)
    ;
    try checkTypesModule(source, .fail_with,
        \\**Type Mismatch**
        \\The first argument being passed to this function has the wrong type.
        \\```roc
        \\name = to_str(Greeen)
        \\```
        \\              ^^^^^^
        \\
        \\This argument has the type:
        \\
        \\    [Greeen]
        \\
        \\But `to_str` needs the first argument to be:
        \\
        \\    Color
        \\
        \\**Hint:** Maybe `Greeen` should be `Green`?
        \\
        \\
    );
}

test "check type - tag - ext - typo" {
    // The applied `[Green]` sits in an output position, so it is implicitly
    // open and the alias's ext is bound to that open row; the value's body
    // still may not extend it.
    const source =
        \\main! = |_| {}
        \\
        \\Color(ext) : [Red, Blue, ..ext]
        \\
        \\color : Color([Green])
        \\color = Greeen
    ;
    try checkTypesModule(source, .fail_first, "Type Mismatch");
}

test "check type - large open tag union annotation preserves all tags" {
    // Regression guard for the tag-union arm of generateAnnoTypeInPlace, which
    // builds the tag union from the scratch_tags buffer. Uses enough tags to
    // grow scratch_tags past its initial capacity (64) so the buffer
    // reallocates while building the annotation, ensuring tags are materialized
    // into the types store rather than read from a stale scratch slice.
    const lo = "abcdefghijklmnopqrstuvwxyz";
    const source = comptime blk: {
        var s: []const u8 = "foo : {} -> [";
        var i: usize = 0;
        while (i < 80) : (i += 1) {
            s = s ++ "T" ++ &[_]u8{ lo[i / 26], lo[i % 26] };
            if (i < 79) s = s ++ ", ";
        }
        s = s ++ ", ..ext]\nfoo = |{}| Taa";
        break :blk s;
    };
    var test_env = try TestEnv.init("Test", source);
    defer test_env.deinit();
    // The first and last tags must both survive intact in the inferred type.
    try test_env.assertLastDefTypeContains("Taa");
    try test_env.assertLastDefTypeContains("Tdb");
}

// blocks //

test "check type - block - return expr" {
    const source =
        \\{
        \\    "Hello"
        \\}
    ;
    try checkTypesExpr(source, .pass, "Str");
}

test "check type - block - implicit empty record" {
    const source =
        \\{
        \\    _test = "hello"
        \\}
    ;
    try checkTypesExpr(source, .pass, "{}");
}

test "check type - block - local value decl" {
    const source =
        \\{
        \\    test = "hello"
        \\
        \\    test
        \\}
    ;
    try checkTypesExpr(source, .pass, "Str");
}

// function //

test "check type - def - value" {
    const source =
        \\pairU64 = "hello"
    ;
    try checkTypesModule(source, .{ .pass = .last_def }, "Str");
}

test "check type - def - func" {
    const source =
        \\id = |_| 20
    ;
    // Numeric literals inside generalized functions stay overloaded so each
    // call site can choose the concrete numeric type. Non-function values still
    // default to Dec after checking.
    try checkTypesModule(
        source,
        .{ .pass = .last_def },
        "_arg -> a where [a.from_numeral : Numeral -> Try(a, [InvalidNumeral(Str)])]",
    );
}

test "check type - def - id without annotation" {
    const source =
        \\id = |x| x
    ;
    try checkTypesModule(source, .{ .pass = .last_def }, "a -> a");
}

test "check type - def - id with annotation" {
    const source =
        \\id : a -> a
        \\id = |x| x
    ;
    try checkTypesModule(source, .{ .pass = .last_def }, "a -> a");
}

test "check type - def - func with annotation 1" {
    const source =
        \\id : x -> Str
        \\id = |_| "test"
    ;
    try checkTypesModule(source, .{ .pass = .last_def }, "x -> Str");
}

// TODO: This test is currently failing because annotation parsing doesn't correctly handle
// constraint syntax for flex vars
// This needs to be fixed in the annotation parser, but is separate from the numeric literal work.
test "check type - def - func with annotation 2" {
    const source =
        \\id : x -> _a
        \\id = |_| 15
    ;
    // The type annotation says _a is unconstrained, but the implementation returns
    // a numeric literal which requires from_numeral method. This is a type error.
    // Number literal used where unconstrained type is expected
    try checkTypesModule(source, .fail, "Type Mismatch");
}

test "check type - def - nested lambda" {
    const source =
        \\id = (((|a| |b| |c| a + b + c)(100))(20))(3)
    ;
    try checkTypesModule(
        source,
        .{ .pass = .last_def },
        "Dec",
    );
}

test "check type - def - forward ref" {
    const source =
        \\run = id1("howdy")
        \\
        \\id1 : x -> x
        \\id1 = |x| id2(x)
        \\
        \\id2 : x -> x
        \\id2 = |x| id3(x)
        \\
        \\id3 : x -> x
        \\id3 = |x| id4(x)
        \\
        \\id4 : x -> x
        \\id4 = |x| x
        \\
        \\id5 : x -> x
        \\id5 = |x| x
    ;
    try checkTypesModule(source, .{ .pass = .{ .def = "run" } }, "Str");
}

test "check type - def - nested lambda with wrong annotation" {
    const source =
        \\curried_add : I64, I64, I64, I64 -> I64
        \\curried_add = |a| |b| |c| |d| a + b + c + d
    ;
    try checkTypesModule(source, .fail, "Type Mismatch");
}

test "check type - def - a body-free declaration with an erroneous annotation is not retired" {
    {
        var env = try TestEnv.init("Test",
            \\missing : U64 -> Missing
        );
        defer env.deinit();
        try testing.expect(env.module_env.store.getExpr(try env.defExpr("missing")) == .e_anno_only);
    }
    {
        var env = try TestEnv.initHosted("Effect",
            \\Effect := [].{
            \\    call! : U64 => Missing
            \\}
        );
        defer env.deinit();
        try testing.expect(env.module_env.store.getExpr(try env.defExpr("Effect.call!")) == .e_hosted_lambda);
    }
}

test "check type - def - wrong arg" {
    const source =
        \\main! = |_| {}
        \\
        \\func : Str, U8 -> U8
        \\func = |_str, u8| u8
        \\
        \\test = func("hello", "world")
    ;
    try checkTypesModule(
        source,
        .fail_with,
        \\**Type Mismatch**
        \\This string literal is being used where a non-string type is needed.
        \\```roc
        \\test = func("hello", "world")
        \\```
        \\                     ^^^^^^^
        \\
        \\Other code expects this to have the type:
        \\
        \\    U8
        \\
        \\String literals can only have the type `Str`, or another type with a `from_quote` method.
        \\
        \\
        ,
    );
}

// calling functions

test "check type - def - monomorphic id" {
    const source =
        \\idStr : Str -> Str
        \\idStr = |x| x
        \\
        \\test = idStr("hello")
    ;
    try checkTypesModule(source, .{ .pass = .last_def }, "Str");
}

test "check type - def - polymorphic id 1" {
    const source =
        \\id : x -> x
        \\id = |x| x
        \\
        \\test = id(5)
    ;
    try checkTypesModule(
        source,
        .{ .pass = .last_def },
        "Dec",
    );
}

test "check type - def - polymorphic id 2" {
    const source =
        \\id : x -> x
        \\id = |x| x
        \\
        \\test = (id(5), id("hello"))
    ;
    try checkTypesModule(
        source,
        .{ .pass = .last_def },
        "(Dec, Str)",
    );
}

test "check type - def - out of order" {
    const source =
        \\id_1 : x -> x
        \\id_1 = |x| id_2(x)
        \\
        \\id_2 : x -> x
        \\id_2 = |x| x
        \\
        \\test = id_1("Hellor")
    ;
    try checkTypesModule(source, .{ .pass = .{ .def = "test" } }, "Str");
}

test "check type - def - polymorphic higher order 1" {
    const source =
        \\f = |g, v| g(v)
    ;
    try checkTypesModule(source, .{ .pass = .last_def }, "(a -> b), a -> b");
}

test "check type - top level polymorphic function is generalized" {
    const source =
        \\id = |x| x
        \\
        \\main = {
        \\    a = id(42)
        \\    _b = id("hello")
        \\    a
        \\}
    ;
    try checkTypesModule(
        source,
        .{ .pass = .last_def },
        "Dec",
    );
}

test "check type - let-def polymorphic function is generalized" {
    const source =
        \\main = {
        \\    id = |x| x
        \\    a = id(42)
        \\    _b = id("hello")
        \\    a
        \\}
    ;
    try checkTypesModule(
        source,
        .{ .pass = .last_def },
        "Dec",
    );
}

test "check type - polymorphic function function param should be constrained" {
    const source =
        \\id = |x| x
        \\
        \\use_twice = |f| {
        \\    a = f(42)
        \\    b = f("hello")
        \\    a
        \\}
        \\result = use_twice(id)
    ;
    // The literal arguments force `f`'s parameter to be both a number and a
    // string literal type at once; the conflict is reported per instantiation.
    try checkTypesModule(source, .fail_first, "Type Mismatch");
}

test "check type - def - call with wrong fn arity - too many" {
    const source =
        \\idStr : Str -> Str
        \\idStr = |x| x
        \\
        \\test = idStr("hello", 10.U8)
    ;
    try checkTypesModule(
        source,
        .fail_with,
        \\**Too Many Args**
        \\The `idStr` function expects 1 argument, but it got 2 instead.
        \\```roc
        \\test = idStr("hello", 10.U8)
        \\```
        \\       ^^^^^^^^^^^^^^^^^^^^^
        \\
        \\The `idStr` function has the type:
        \\
        \\    Str -> Str
        \\
        \\
        ,
    );
}

test "check type - def - call with wrong fn arity - too few" {
    const source =
        \\idStr : Str, U8 -> Str
        \\idStr = |x, _| x
        \\
        \\test = idStr("hello")
    ;
    try checkTypesModule(
        source,
        .fail_with,
        \\**Too Few Args**
        \\The `idStr` function expects 2 arguments, but it got 1 instead.
        \\```roc
        \\test = idStr("hello")
        \\```
        \\       ^^^^^^^^^^^^^^
        \\
        \\The `idStr` function has the type:
        \\
        \\    Str, U8 -> Str
        \\
        \\Are there any missing commas?
        \\
        \\
        ,
    );
}

test "check type - def - call of a non-function value" {
    const source =
        \\greeting : Str
        \\greeting = "hello"
        \\
        \\test = greeting("world", 10.U8)
    ;
    try checkTypesModule(
        source,
        .fail_with,
        \\**Not A Function**
        \\The `greeting` value is not a function, but it was given 2 arguments.
        \\```roc
        \\test = greeting("world", 10.U8)
        \\```
        \\       ^^^^^^^^^^^^^^^^^^^^^^^^
        \\
        \\It has the type:
        \\
        \\    Str
        \\
        \\
        ,
    );
}

test "check type - def - call of an unnamed non-function value" {
    const source =
        \\r : { a : Str }
        \\r = { a: "x" }
        \\
        \\test = (r.a)(1)
    ;
    try checkTypesModule(
        source,
        .fail_with,
        \\**Not A Function**
        \\This value is not a function, but it was given 1 argument.
        \\```roc
        \\test = (r.a)(1)
        \\```
        \\       ^^^^^^^^
        \\
        \\It has the type:
        \\
        \\    Str
        \\
        \\
        ,
    );
}

test "check type - def - call with mismatch arg" {
    const source =
        \\idStr : Str, U8 -> Str
        \\idStr = |x, _| x
        \\
        \\test = idStr("hello", "world")
    ;
    try checkTypesModule(
        source,
        .fail_with,
        \\**Type Mismatch**
        \\This string literal is being used where a non-string type is needed.
        \\```roc
        \\test = idStr("hello", "world")
        \\```
        \\                      ^^^^^^^
        \\
        \\Other code expects this to have the type:
        \\
        \\    U8
        \\
        \\String literals can only have the type `Str`, or another type with a `from_quote` method.
        \\
        \\
        ,
    );
}

// value restriction //

test "check type - value restriction - out of order 1" {
    const source =
        \\main! = |_| {}
        \\
        \\x = 10
        \\
        \\process = |y| {
        \\  [x, y]
        \\}
        \\
        \\test = {
        \\  _a = process(1.U8)
        \\}
    ;
    try checkTypesModuleDefs(
        source,
        &.{
            .{ .def = "x", .expected = "U8" },
            .{ .def = "process", .expected = "U8 -> List(U8)" },
        },
    );
}

test "check type - value restriction - out of order 2" {
    const source =
        \\main! = |_| {}
        \\
        \\test = {
        \\  _a = process(1.U8, "x")
        \\  _b = process(1.U8, Bool.False)
        \\}
        \\
        \\process = |y, _z| {
        \\  _blah = [x, y] # Force x and y to be the same type
        \\  y
        \\}
        \\
        \\x = 10
    ;
    try checkTypesModuleDefs(
        source,
        &.{
            .{ .def = "x", .expected = "U8" },
            .{ .def = "process", .expected = "U8, _arg -> U8" },
        },
    );
}

test "check type - value restriction - curried 1" {
    // Each inline `process(1.U8)` call creates a fresh instantiation, so the
    // two inner applications with differently-typed ignored arguments are
    // independent and both type-check successfully (mirrors curried 2).

    const source =
        \\main! = |_| {}
        \\
        \\test = {
        \\  _a = process(1.U8)("x")
        \\  _b = process(1.U8)(Bool.False)
        \\}
        \\
        \\process = |y| {
        \\  |_z| { [x, y] }
        \\}
        \\
        \\x = 10
    ;
    try checkTypesModuleDefs(
        source,
        &.{
            .{ .def = "x", .expected = "U8" },
            .{ .def = "process", .expected = "U8 -> (_arg -> List(U8))" },
        },
    );
}
test "check type - value restriction - curried 2" {
    const source =
        \\main! = |_| {}
        \\
        \\test = {
        \\  fn_a = process(1.U8)
        \\  _a = fn_a("x")
        \\
        \\  fn_b = process(2.U8)
        \\  _b = fn_b(Bool.False)
        \\}
        \\
        \\process = |y| {
        \\  |_z| { [x, y] }
        \\}
        \\
        \\x = 10
    ;
    try checkTypesModuleDefs(
        source,
        &.{
            .{ .def = "x", .expected = "U8" },
            .{ .def = "process", .expected = "U8 -> (_arg -> List(U8))" },
        },
    );
}

test "check type - value restriction - out of order 3" {
    // Currently errors out in czer

    const source =
        \\main! = |_| {}
        \\
        \\A := [A].{
        \\  exec : A, I64 -> I64
        \\  exec = |A, _| 10
        \\}
        \\
        \\test = {
        \\  _a = run_exec(A.A, "hello")
        \\  _b = run_exec(A.A, Try.Ok("nice"))
        \\}
        \\
        \\run_exec = |y, _z| {
        \\  y.exec(x)
        \\}
        \\
        \\x = 10
    ;
    try checkTypesModuleDefs(
        source,
        &.{
            .{ .def = "x", .expected = "I64" },
            .{ .def = "run_exec", .expected = "a, _arg -> b where [a.exec : a, I64 -> b]" },
        },
    );
}

test "check type - value restriction - should fail 1" {
    const source =
        \\main! = |_| {}
        \\
        \\x = 10
        \\
        \\process = |y| { [x, y] }
        \\
        \\test = {
        \\  _a = process(1.U8)
        \\  _b = process(1.I64) # Should error: U8 != I64
        \\}
    ;
    try checkTypesModule(source, .fail, "Type Mismatch");
}

test "check type - value restriction - should fail 2" {
    const source =
        \\main! = |_| {}
        \\
        \\A := [A].{
        \\  process = |_a, y| { [x, y] }
        \\}
        \\
        \\x = 10
        \\
        \\test = {
        \\  val = A.A
        \\  _a = val.process(1.U8)
        \\  _b = val.process(1.I64) # Should error: U8 != I64
        \\}
    ;
    try checkTypesModule(source, .fail, "Type Mismatch");
}

test "each unrelated use of one type reports its own missing method" {
    const source =
        \\Test := [].{
        \\    first : U64
        \\    first = "one"
        \\
        \\    second : U64
        \\    second = "two"
        \\
        \\    third : U64 -> U64
        \\    third = |n| n.missing_method()
        \\
        \\    fourth : U64 -> U64
        \\    fourth = |n| n.missing_method()
        \\
        \\    fifth : List(U64)
        \\    fifth = ["three", 4, "five"]
        \\}
    ;
    var test_env = try TestEnv.init("Test", source);
    defer test_env.deinit();
    try test_env.assertTypeErrorTitles(&.{
        "Type Mismatch",
        "Type Mismatch",
        "Missing Method",
        "Missing Method",
        "Type Mismatch",
        "Type Mismatch",
    });
}

test "a literal given its type by a rejected use is not reported as well" {
    const source =
        \\Test := [].{
        \\    discard : {} -> {}
        \\    discard = |_| {
        \\        g = |a| a + 0
        \\        g(5)
        \\        {}
        \\    }
        \\}
    ;
    var test_env = try TestEnv.init("Test", source);
    defer test_env.deinit();
    try test_env.assertTypeErrorTitles(&.{ "Type Mismatch", "Missing Method" });
}

test "unrelated literals of one type are each judged by their own value" {
    const source =
        \\Test := [].{
        \\    pairs : {} -> ((U8, U8), (U8, U8))
        \\    pairs = |_| {
        \\        x = 300
        \\        y = 400
        \\        z = 5
        \\        ((x, x), (y, z))
        \\    }
        \\
        \\    compare : U8, U8 -> Bool
        \\    compare = |n, m| n == 500 and m == 5 and n < 999 and m > 7
        \\}
    ;
    var test_env = try TestEnv.init("Test", source);
    defer test_env.deinit();
    try test_env.assertTypeErrorsContain(&.{ "x = 300", "y = 400", "n == 500", "n < 999" });
}

test "a type error in a function's result is reported at the value, not at another binding of its type" {
    const source =
        \\Test := [].{
        \\    early : U64 -> U64
        \\    early = |n| {
        \\        if n == 1 {
        \\            return "no"
        \\        }
        \\        other = n
        \\        other
        \\    }
        \\
        \\    choose : Bool, U64 -> Str
        \\    choose = |b, n| {
        \\        m = n
        \\        if b { m } else { n }
        \\    }
        \\}
    ;
    var test_env = try TestEnv.init("Test", source);
    defer test_env.deinit();
    try test_env.assertTypeErrorsContain(&.{ "return \"no\"", "if b { m } else { n }", "if b { m } else { n }" });
}

test "interpolated values of one type conflict only where the string's own values do" {
    const source =
        \\Test := [].{
        \\    count_first : U64, Str -> Str
        \\    count_first = |count, name| "${count} ${name} ${count}"
        \\
        \\    names : Str, Str -> Str
        \\    names = |a, b| "${a} ${b}"
        \\}
    ;
    var test_env = try TestEnv.init("Test", source);
    defer test_env.deinit();
    try test_env.assertTypeErrorsContain(&.{ "U64", "U64" });
}

test "a mismatch in another argument is not blamed on the interpolated values that share its type" {
    const source =
        \\Test := [].{
        \\    label = |a, b, n| {
        \\        _ = n + 1.U64
        \\        "${a} ${b}"
        \\    }
        \\
        \\    use : Str -> Str
        \\    use = |s| label(s, s, s)
        \\}
    ;
    var test_env = try TestEnv.init("Test", source);
    defer test_env.deinit();
    try test_env.assertTypeErrorsContain(&.{"label(s, s, s)"});
    try std.testing.expect(test_env.checker.problems.problems.items[0].type_mismatch.interpolation_tie == null);
}

test "each wrongly typed interpolated value is reported, and the conversion keeps its annotated type" {
    const source =
        \\Html := [Text(Str)].{
        \\    from_interpolation : List(Str) -> Try((Iter(Html) -> Html), [InvalidInterpolation(Str)])
        \\    from_interpolation = |_segments| Ok(|_items| Html.Text(""))
        \\
        \\    first : Html, Str -> Html
        \\    first = |title, label| "${label}: ${title}"
        \\
        \\    second : Html, Str -> Html
        \\    second = |title, label| "${title}, ${label}"
        \\
        \\    third : U64, Str -> Html
        \\    third = |count, label| "${count}; ${label}"
        \\}
    ;
    var test_env = try TestEnv.init("Html", source);
    defer test_env.deinit();
    try test_env.assertTypeErrorsContain(&.{ "${label}: ${title}", "${title}, ${label}", "${count}; ${label}", "${count}; ${label}" });
}

test "a type error reported beside a discarded speculative import leaves every shared type intact" {
    // The report asks whether the number has a `to_str`, a question whose
    // imports are discarded with it, frozen types and all.
    const source =
        \\Send :: {}.{
        \\    send = |_| Ok({ status: 200, body: [] })
        \\}
        \\
        \\main : {} -> Try(Str, [Exit(I32)])
        \\main = |_| {
        \\    response = Send.send({})?
        \\    if response.status == 200 {
        \\        Ok("OK")
        \\    } else {
        \\        Ok("HTTP status: ${response.status}")
        \\    }
        \\}
    ;
    try checkTypesModule(source, .fail, "Type Mismatch");
}

test "a tuple access settled after its tuple is reported at the access" {
    const source =
        \\pair : (Str, U64)
        \\pair = ("hello", 44)
        \\
        \\bad : Bool -> U64
        \\bad = |run| if run (|t| t.0)(pair) else pair.1
    ;
    var test_env = try TestEnv.init("Test", source);
    defer test_env.deinit();
    try test_env.assertOneTypeErrorHighlightsWithin("Type Mismatch", .{ .line = 5, .start_column = 25, .end_column = 28 });
}

test "an operator's callable keeps the alias names of its operands" {
    const source =
        \\Scalar : F32
        \\
        \\first : Scalar, Scalar -> Scalar
        \\first = |a, b| a + b
        \\
        \\second : Scalar, Scalar -> Scalar
        \\second = |a, b| a + b
        \\
        \\plain : F32, F32 -> F32
        \\plain = |a, b| a + b
    ;
    var test_env = try TestEnv.init("Test", source);
    defer test_env.deinit();
    try test_env.assertNoErrors();
    const store = test_env.module_env.store;
    var type_writer = try test_env.module_env.initTypeWriter();
    defer type_writer.deinit();
    for ([_][]const u8{ "first", "second", "plain" }, [_][]const u8{
        "Scalar, Scalar -> Scalar",
        "Scalar, Scalar -> Scalar",
        "F32, F32 -> F32",
    }) |name, expected| {
        const sum = store.getExpr(store.getExpr(try test_env.defExpr(name)).e_lambda.body);
        try testing.expectEqualStrings(expected, try type_writer.writeGet(sum.e_dispatch_call.constraint_fn_var, .one_line));
    }
}

test "using an annotated value keeps the alias names inside its type" {
    const source =
        \\Test := [].{
        \\    Pos : { x : I64, y : I64 }
        \\
        \\    by_tuple : (Pos, I64) -> Str
        \\    by_tuple = |r| {
        \\        _ = match r { ({ x, y }, n) => x + y + n }
        \\        r
        \\    }
        \\
        \\    by_list : List(Pos) -> Str
        \\    by_list = |r| {
        \\        _ = match r {
        \\            [{ x, y }, ..] => x + y
        \\            _ => 0
        \\        }
        \\        r
        \\    }
        \\
        \\    by_field : { p : Pos, n : I64 } -> Str
        \\    by_field = |r| {
        \\        _ = match r { { p: { x, y }, n } => x + y + n }
        \\        r
        \\    }
        \\
        \\    by_tag : [Ok(I64), At(Pos)] -> Str
        \\    by_tag = |r| {
        \\        _ = match r {
        \\            Ok(n) => n
        \\            At({ x, y }) => x + y
        \\        }
        \\        r
        \\    }
        \\}
    ;
    var test_env = try TestEnv.init("Test", source);
    defer test_env.deinit();
    try test_env.assertTypeErrorsContain(&.{ "(Test.Pos, I64)", "List(Test.Pos)", "p: Test.Pos", "At(Test.Pos)" });
}

test "equal types in separate classes compare structurally with an explicit is_eq" {
    const source =
        \\Test := [].{
        \\    Rec : { a : U64, b : Str }
        \\
        \\    make : U64 -> Rec
        \\    make = |n| { a: n, b: "z" }
        \\
        \\    compare : Rec, Rec -> List(Bool)
        \\    compare = |p, q| [p.is_eq(q), p.is_eq({ a: 1, b: "z" }), p.is_eq(make(1)), { a: 1, b: "z" }.is_eq(p)]
        \\}
    ;
    var test_env = try TestEnv.init("Test", source);
    defer test_env.deinit();
    try test_env.assertNoErrors();
}

test "issue 10763 - a stored call result is monomorphic" {
    // `mk` is rank-1 polymorphic: each call may choose a fresh `val`, but the
    // closure returned by one particular call is not itself polymorphic.
    const source =
        \\mk : {} -> ((() -> val), val -> Try({}, [NotEq])) where [val.is_eq : val, val -> Bool]
        \\mk = |_| |thunk, expected| if thunk() == expected { Ok({}) } else { Err(NotEq) }
        \\
        \\main = {
        \\    check = mk({})
        \\    _ = check(|| 42.U64, 42)
        \\    check(|| "a", "a")
        \\}
    ;
    // Both operands of the second call hold a string where `check`'s one
    // `val` is U64, and each literal is reported.
    var test_env = try TestEnv.init("Test", source);
    defer test_env.deinit();
    try test_env.assertTypeErrorTitles(&.{ "Type Mismatch", "Type Mismatch" });
}

test "issue 11217 - aliasing a stored call result does not generalize it" {
    const source =
        \\mk = |_| |x| x
        \\main = {
        \\    stored = mk({})
        \\    alias = stored
        \\    (alias(1), alias("a"))
        \\}
    ;
    try checkTypesModule(source, .fail, "Type Mismatch");
}

test "issue 10763 - imported partial schemes retain rank-1 binding metadata" {
    const source_a =
        \\module [mk]
        \\
        \\mk : {} -> (val -> val)
        \\mk = |_| |value| value
    ;
    var env_a = try TestEnv.init("A", source_a);
    defer env_a.deinit();
    try testing.expectEqual(0, try env_a.typeProblemCount());
    const defs_a = env_a.module_env.store.sliceDefs(env_a.module_env.all_defs);
    try testing.expectEqual(@as(usize, 1), defs_a.len);
    const mk_def_idx = defs_a[0];
    const mk_def = env_a.module_env.store.getDef(mk_def_idx);
    try testing.expect(env_a.module_env.nodeIsBindingScheme(ModuleEnv.nodeIdxFrom(mk_def.expr)));
    try testing.expect(env_a.module_env.nodeIsBindingScheme(ModuleEnv.nodeIdxFrom(mk_def.pattern)));
    try testing.expect(env_a.module_env.nodeIsBindingScheme(ModuleEnv.nodeIdxFrom(mk_def_idx)));

    const source_b =
        \\import A
        \\
        \\main = {
        \\    check_num = A.mk({})
        \\    check_str = A.mk({})
        \\    (check_num(42.U64), check_str("a"))
        \\}
    ;
    var env_b = try TestEnv.initWithImport("B", source_b, "A", &env_a);
    defer env_b.deinit();
    try env_b.assertNoErrors();

    const source_c =
        \\import A
        \\
        \\main = {
        \\    check = A.mk({})
        \\    _ = check(42.U64)
        \\    check("a")
        \\}
    ;
    var env_c = try TestEnv.initWithImport("C", source_c, "A", &env_a);
    defer env_c.deinit();
    try env_c.assertOneTypeError("Type Mismatch");
}

// type aliases //

test "check type - basic alias" {
    const source =
        \\main! = |_| {}
        \\
        \\MyAlias : Str
        \\
        \\x : MyAlias
        \\x = "hello"
    ;
    try checkTypesModule(source, .{ .pass = .last_def }, "MyAlias");
}

test "check type - alias with arg" {
    const source =
        \\main! = |_| {}
        \\
        \\MyListAlias(a) : List(a)
        \\
        \\x : MyListAlias(I64)
        \\x = [15]
    ;
    try checkTypesModule(source, .{ .pass = .last_def }, "MyListAlias(I64)");
}

test "check type - alias with mismatch arg" {
    const source =
        \\MyListAlias(a) : List(a)
        \\
        \\x : MyListAlias(Str)
        \\x = [15]
    ;
    // Number literal 15 used where Str is expected
    try checkTypesModule(source, .fail, "Type Mismatch");
}

test "check type - alias open tag union" {
    const source =
        \\main! = |_| {}
        \\
        \\MyAlias(others) : [A, B, ..others]
        \\
        \\x : {} -> MyAlias([C])
        \\x = |{}| C
    ;
    try checkTypesModule(source, .{ .pass = .last_def }, "{} -> MyAlias([C])");
}

test "check type - alias forward reference in open tag union completes" {
    // repro for https://github.com/roc-lang/roc/issues/9959
    const source =
        \\Repro :: U8
        \\
        \\hang : Str -> Foo([])
        \\hang = |_| { foo: Thing }
        \\
        \\Foo(tags) : { foo: Union(tags) }
        \\
        \\Union(others) : [Thing, ..others]
    ;

    var test_env = try TestEnv.init("Repro", source);
    defer test_env.deinit();

    try test_env.assertNoErrors();
}

test "check type - alias open record" {
    const source =
        \\main! = |_| {}
        \\
        \\MyAlias(others) : { a: Str, ..others }
        \\
        \\x : {} -> MyAlias({b: U8})
        \\x = |{}| {a: "hello", b: 10} 
    ;
    try checkTypesModule(source, .{ .pass = .last_def }, "{} -> MyAlias({ b: U8 })");
}

// nominal types //

test "check type - basic nominal" {
    const source =
        \\main! = |_| {}
        \\
        \\MyNominal := [MyNominal]
        \\
        \\x : MyNominal
        \\x = MyNominal.MyNominal
    ;
    try checkTypesModule(source, .{ .pass = .last_def }, "MyNominal");
}

test "checked artifact method registry skips nominal associated values" {
    const source =
        \\Basic := [Val(Str)].{
        \\  rec = { foo: "hello", bar: 42 }
        \\}
    ;

    var test_env = try TestEnv.init("Test", source);
    defer test_env.deinit();
    try test_env.assertNoErrors();

    const source_modules = [_]TypedCIR.Modules.SourceModule{
        .{ .precompiled = test_env.module_env },
        .{ .precompiled = test_env.builtin_module.env },
    };
    var modules = try TypedCIR.Modules.init(testing.allocator, &source_modules);
    defer modules.deinit();
    const module = modules.module(0);

    const template_lookup = static_dispatch.ProcedureTemplateLookup{
        .module_idx = module.moduleIndex(),
        .by_def = &.{},
    };
    const module_index = MethodRegistryTestModuleIndex{};
    var referenced_targets = MethodRegistryTestReferencedTargets{};

    var names = canonical.CanonicalNameStore.init(testing.allocator);
    defer names.deinit();

    const checked_types = MethodRegistryTestCheckedTypes{ .owner = .{
        .module = try names.internModuleIdentity(module.moduleEnvConst().contentIdentityHash().?),
        .source_decl = @backingInt(module.methodDefEntries()[0].key.owner),
    } };
    var registry = try static_dispatch.MethodRegistry.fromModule(
        testing.allocator,
        module,
        &names,
        .{},
        &template_lookup,
        &checked_types,
        &module_index,
        &referenced_targets,
    );
    defer registry.deinit(testing.allocator);

    try testing.expectEqual(@as(usize, 0), registry.entries.items().len);
}

test "typed method definition entries expose finalized owner-method keys" {
    const gpa = testing.allocator;

    var env = try ModuleEnv.init(gpa, "");
    defer env.deinit();
    try env.initCIRFields("Test");
    try env.common.calcLineStarts(gpa);

    const method_ident = try env.insertIdent(Ident.for_text("get"));
    const other_method_ident = try env.insertIdent(Ident.for_text("set"));
    const owner: can.CIR.Statement.Idx = @fromBackingInt(@intCast(1));

    try env.registerMethodDefForOwner(owner, method_ident, .{
        .type_node_idx = @fromBackingInt(@intCast(1)),
        .def_idx = @fromBackingInt(@intCast(1)),
    });
    try env.registerMethodDefForOwner(owner, other_method_ident, .{
        .type_node_idx = @fromBackingInt(@intCast(2)),
        .def_idx = @fromBackingInt(@intCast(2)),
    });

    const source_modules = [_]TypedCIR.Modules.SourceModule{
        .{ .precompiled = &env },
    };
    var modules = try TypedCIR.Modules.init(gpa, &source_modules);
    defer modules.deinit();

    try testing.expectEqual(@as(usize, 2), modules.module(0).methodDefEntries().len);
}

test "check type - nominal with tag arg" {
    const source =
        \\main! = |_| {}
        \\
        \\MyNominal := [MyNominal(Str)]
        \\
        \\x : MyNominal
        \\x = MyNominal.MyNominal("hello")
    ;
    try checkTypesModule(source, .{ .pass = .last_def }, "MyNominal");
}

test "check type - nominal with type and tag arg" {
    const source =
        \\main! = |_| {}
        \\
        \\MyNominal(a) := [MyNominal(a)]
        \\
        \\x : MyNominal(U8)
        \\x = MyNominal.MyNominal(10)
    ;
    try checkTypesModule(source, .{ .pass = .last_def }, "MyNominal(U8)");
}

test "check type - nominal with with rigid vars" {
    const source =
        \\main! = |_| {}
        \\
        \\Pair(a) := [Pair(a, a)]
        \\
        \\pairU64 : Pair(U64)
        \\pairU64 = Pair.Pair(1, 2)
    ;
    try checkTypesModule(source, .{ .pass = .last_def }, "Pair(U64)");
}

test "check type - nominal with with rigid vars mismatch" {
    const source =
        \\Pair(a) := [Pair(a, a)]
        \\
        \\u64val : U64
        \\u64val = 1
        \\
        \\pairU64 : Pair(U64)
        \\pairU64 = Pair.Pair(u64val, "Str")
    ;
    try checkTypesModule(source, .fail, "Type Mismatch");
}

test "check type - nominal recursive type" {
    const source =
        \\main! = |_| {}
        \\
        \\ConsList(a) := [Nil, Cons(a, ConsList(a))]
        \\
        \\x : ConsList(Str)
        \\x = ConsList.Cons("hello", ConsList.Nil)
    ;
    try checkTypesModule(source, .{ .pass = .last_def }, "ConsList(Str)");
}

test "check type - nominal recursive type anno mismatch" {
    const source =
        \\ConsList(a) := [Nil, Cons(a, ConsList(a))]
        \\
        \\x : ConsList(I64)
        \\x = ConsList.Cons("hello", ConsList.Nil)
    ;
    try checkTypesModule(source, .fail, "Type Mismatch");
}

test "check type - two nominal types" {
    const source =
        \\main! = |_| {}
        \\
        \\Elem(a) := [Elem(a)]
        \\
        \\ConsList(a) := [Nil, Cons(a, ConsList(a))]
        \\
        \\x = ConsList.Cons(Elem.Elem("hello"), ConsList.Nil)
    ;
    try checkTypesModule(source, .{ .pass = .last_def }, "ConsList(Elem(Str))");
}

test "check type - nominal recursive type no args" {
    const source =
        \\main! = |_| {}
        \\
        \\StrConsList := [Nil, Cons(Str, StrConsList)]
        \\
        \\x : StrConsList
        \\x = StrConsList.Cons("hello", StrConsList.Nil)
    ;
    try checkTypesModule(source, .{ .pass = .last_def }, "StrConsList");
}

test "check type - nominal recursive type wrong type" {
    const source =
        \\StrConsList := [Nil, Cons(Str, StrConsList)]
        \\
        \\x : StrConsList
        \\x = StrConsList.Cons(10, StrConsList.Nil)
    ;
    // Number literal 10 used where Str is expected
    try checkTypesModule(source, .fail, "Type Mismatch");
}

test "check type - nominal w/ polymorphic function with bad args" {
    const source =
        \\Pair(a) := [Pair(a, a)]
        \\
        \\mkPairInvalid : a, b -> Pair(a)
        \\mkPairInvalid = |x, y| Pair.Pair(x, y)
    ;
    try checkTypesModule(source, .fail, "Invalid Nominal Tag");
}

test "check type - nominal w/ polymorphic function" {
    const source =
        \\main! = |_| {}
        \\
        \\Pair(a, b) : (a, b)
        \\
        \\swapPair : Pair(a, b) -> Pair(b, a)
        \\swapPair = |(x, y)| (y, x)
        \\
        \\test = swapPair((1, "test"))
    ;
    try checkTypesModule(
        source,
        .{ .pass = .last_def },
        "Pair(Str, Dec)",
    );
}

// nominal types //

test "check type - nominal - local record value - fail" {
    const source =
        \\main! = |_| {}
        \\
        \\test = |{}| {
        \\  Utf8Format := {}.{
        \\    encode_str : Utf8Format, Str -> List(U8)
        \\    encode_str = |_fmt, s| Str.to_utf8(s)
        \\  }
        \\  fmt = {}
        \\  Str.encode("hi", fmt)
        \\}
    ;
    try checkTypesModule(
        source,
        .fail_with,
        \\**Missing Method**
        \\A `where` clause requires the `encode_str` method here, but the type being used doesn't have that method.
        \\```roc
        \\  Str.encode("hi", fmt)
        \\```
        \\  ^^^^^^^^^^^^^^^^^^^^^
        \\
        \\The value's type, which does not have a method named `encode_str`, is:
        \\
        \\    {}
        \\
        \\
        ,
    );
}

test "check type - nominal - local method type - fail" {
    const source =
        \\main! = |_| {}
        \\
        \\test = |{}| {
        \\  Utf8Format := [Fmt].{
        \\    encode_str : Utf8Format, Str -> List(U8)
        \\    encode_str = |_fmt, s| Str.to_utf8(s)
        \\  }
        \\  fmt = Utf8Format.Fmt
        \\  Str.encode("hi", fmt)
        \\}
    ;
    try checkTypesModule(
        source,
        .fail_with,
        \\**Type Mismatch**
        \\The `encode_str` method on `Utf8Format` has an incompatible type.
        \\```roc
        \\  Str.encode("hi", fmt)
        \\```
        \\  ^^^^^^^^^^^^^^^^^^^^^
        \\
        \\The method `encode_str` has the type:
        \\
        \\    Utf8Format, Str -> List(U8)
        \\
        \\But I need it to have the type:
        \\
        \\    Utf8Format, Str -> Try(_encoded, _err)
        \\
        \\
        ,
    );
}

// bool

test "check type - bool unqualified" {
    const source =
        \\x : Bool
        \\x = True
    ;
    try checkTypesModule(source, .{ .pass = .last_def }, "Bool");
}

test "check type - bool qualified" {
    const source =
        \\x = Bool.True
    ;
    try checkTypesModule(source, .{ .pass = .last_def }, "Bool");
}

test "check type - bool lambda" {
    const source =
        \\x = (|y| !y)(Bool.True)
    ;
    try checkTypesModule(source, .{ .pass = .last_def }, "Bool");
}

// if-else

test "check type - if else" {
    const source =
        \\x : Str
        \\x = if True "true" else "false"
    ;
    try checkTypesModule(source, .{ .pass = .last_def }, "Str");
}

test "check type - if else - qualified bool" {
    const source =
        \\x : Str
        \\x = if Bool.True "true" else "false"
    ;
    try checkTypesModule(source, .{ .pass = .last_def }, "Str");
}

test "check type - if else - invalid condition 1" {
    const source =
        \\x : Str
        \\x = if 5.I64 "true" else "false"
    ;
    // Number literal 5 used where Bool is expected
    try checkTypesModule(
        source,
        .fail_with,
        \\**Type Mismatch**
        \\This `if` condition must evaluate to a `Bool` – either `True` or `False`.
        \\```roc
        \\x = if 5.I64 "true" else "false"
        \\```
        \\       ^^^^^
        \\
        \\It is:
        \\
        \\    I64
        \\
        \\But I need this to be a `Bool` value.
        \\
        \\
        ,
    );
}

test "check type - if else - invalid condition 2" {
    const source =
        \\x : Str
        \\x = if 10 "true" else "false"
    ;
    // Number literal 10 used where Bool is expected
    try checkTypesModule(source, .fail, "Type Mismatch");
}

test "check type - if else - invalid condition 3" {
    const source =
        \\x : Str
        \\x = if "True" "true" else "false"
    ;
    try checkTypesModule(source, .fail, "Type Mismatch");
}

test "check type - if else - different branch types 1" {
    const source =
        \\x = if True "true" else 10.U8
    ;
    try checkTypesModule(
        source,
        .fail_with,
        \\**Type Mismatch**
        \\This string literal is being used where a non-string type is needed.
        \\```roc
        \\x = if True "true" else 10.U8
        \\```
        \\            ^^^^^^
        \\
        \\Other code expects this to have the type:
        \\
        \\    U8
        \\
        \\String literals can only have the type `Str`, or another type with a `from_quote` method.
        \\
        \\
        ,
    );
}

test "check type - if else - different branch types 2" {
    const source =
        \\x = if True "true" else if False "false" else 10
    ;
    // Number literal 10 used where Str is expected
    try checkTypesModule(source, .fail, "Type Mismatch");
}

test "check type - if else - different branch types 3" {
    const source =
        \\x = if True "true" else if False 10 else "last"
    ;
    // Number literal 10 used where Str is expected
    try checkTypesModule(source, .fail, "Type Mismatch");
}

// Dual-kind literal var (flex/flex merge): both branches are OPEN literals, so
// unification merges a numeral-origin and a quote-origin constraint onto one var.
// No type satisfies both, so the program is always
// rejected—but the diagnostic must not depend on which unify side each literal
// arrived on. The defaulting oracle (src/types/literal_defaulting.zig)
// tie-breaks dual-kind vars to `.numeral` for every stage that asks, so BOTH
// orders default the var toward the numeral head and report the quote
// constraint against it: mirror-image programs get the SAME diagnostic (same
// title, same prose; only the source region differs). The default the checker
// chose is never named, because the program never wrote it.
test "check type - if else - dual-kind literal branches (number first) - stable diagnostic" {
    const source =
        \\x = if True 1 else "s"
    ;
    try checkTypesModule(
        source,
        .fail_with,
        \\**Type Mismatch**
        \\This string literal must have the same type as a number literal, and nothing in this program determines a type that can be both.
        \\```roc
        \\x = if True 1 else "s"
        \\```
        \\                   ^^^
        \\
        \\**Hint:** Add a type annotation saying which type it should be.
        \\
        \\
        ,
    );
}

test "check type - if else - dual-kind literal branches (string first) - stable diagnostic" {
    const source =
        \\x = if True "s" else 1
    ;
    try checkTypesModule(
        source,
        .fail_with,
        \\**Type Mismatch**
        \\This string literal must have the same type as a number literal, and nothing in this program determines a type that can be both.
        \\```roc
        \\x = if True "s" else 1
        \\```
        \\            ^^^
        \\
        \\**Hint:** Add a type annotation saying which type it should be.
        \\
        \\
        ,
    );
}

test "check type - negative zero is valid for unsigned type" {
    // `-0` carries the syntactic is_negative flag but has magnitude zero, which
    // is a valid unsigned value and must not be rejected as a negative.
    const source =
        \\x : U8
        \\x = -0
    ;
    try checkTypesModule(source, .{ .pass = .last_def }, "U8");
}

test "check type - tuple access on non-tuple does not cascade" {
    // Accessing `.0` on a record is a tuple access against a non-tuple
    // structure: a single mismatch. The result expression must be poisoned to
    // `.err` so that conflicting downstream uses do not produce additional,
    // cascading errors. Without poisoning, the result is a fresh flex var that
    // unifies with the first use (Str) and then conflicts with the second
    // (U64), yielding a spurious second TYPE MISMATCH.
    const source =
        \\r : { a : Str }
        \\r = { a: "hello" }
        \\x = r.0
        \\y : Str
        \\y = x
        \\z : U64
        \\z = x
    ;
    try checkTypesModule(source, .fail, "Invalid Tuple Access");
}

test "check type - tuple access deferred ambiguity preserves its callable signature" {
    const source =
        \\f = |t| t.0
        \\independent : U64
        \\independent = 42
    ;
    var test_env = try TestEnv.init("Test", source);
    defer test_env.deinit();
    try test_env.assertOneTypeError("Ambiguous Tuple Access");
    try test_env.assertDefTypeOptions("f", "_arg -> _ret", .{ .allow_type_errors = true });
    try test_env.assertDefTypeOptions("independent", "U64", .{ .allow_type_errors = true });
}

test "check type - tuple access deferred invalid shape preserves annotated results" {
    const source =
        \\f : Bool -> U64
        \\f = |run| if run (|t| t.0)({ value: 1 }) else 42
    ;
    var test_env = try TestEnv.init("Test", source);
    defer test_env.deinit();
    try test_env.assertOneTypeError("Invalid Tuple Access");
    try test_env.assertDefTypeOptions("f", "Bool -> U64", .{ .allow_type_errors = true });
}

test "check type - tuple access deferred out of bounds preserves annotated results" {
    const source =
        \\f : Bool -> U64
        \\f = |run| if run (|t| t.2)((1, 2)) else 42
    ;
    var test_env = try TestEnv.init("Test", source);
    defer test_env.deinit();
    try test_env.assertOneTypeError("Invalid Tuple Access");
    try test_env.assertDefTypeOptions("f", "Bool -> U64", .{ .allow_type_errors = true });
}

test "check type - tuple access deferred element mismatch preserves its producer" {
    const source =
        \\pair : (Str, U64)
        \\pair = ("hello", 42)
        \\f : Bool -> U64
        \\f = |run| if run (|t| t.0)(pair) else 42
    ;
    var test_env = try TestEnv.init("Test", source);
    defer test_env.deinit();
    try test_env.assertOneTypeError("Type Mismatch");
    try test_env.assertDefTypeOptions("pair", "(Str, U64)", .{ .allow_type_errors = true });
    try test_env.assertDefTypeOptions("f", "Bool -> U64", .{ .allow_type_errors = true });
}

test "check type - tuple access resolves valid deferred and annotated shapes" {
    const source =
        \\Pair : (Str, U64)
        \\first : Pair -> Str
        \\first = |t| t.0
        \\second = (|t| t.1)(("hello", 42.U64))
    ;
    try checkTypesModule(source, .{ .pass = .last_def }, "U64");
}

test "check type - tuple access batch retires discarded defaults and preserves independent defaults" {
    const source =
        \\Foo := { bar : U64 ?? 3 }
        \\poly : Foo -> a
        \\poly = |_x| crash "unreachable"
        \\first = |_x| (poly({})).0
        \\second = |_x| (poly({})).1
        \\independent : Foo
        \\independent = {}
    ;
    var test_env = try TestEnv.init("Test", source);
    defer test_env.deinit();
    try testing.expectEqual(2, test_env.checker.problems.problems.items.len);
    for (test_env.checker.problems.problems.items) |problem| {
        try testing.expect(problem == .tuple_access_needs_annotation);
    }
    try test_env.assertDefTypeOptions("independent", "Foo", .{ .allow_type_errors = true });
    const omissions = test_env.module_env.record_omitted_defaults.items();
    try testing.expectEqual(1, omissions.len);
    const independent = test_env.module_env.store.getDef(test_env.module_env.store.defAt(test_env.module_env.all_defs, 3));
    try testing.expectEqual(independent.expr, omissions[0].expr);
}

test "check type - if else - annotated branch mismatch reports error" {
    // Exercises the expected-return-type path in checkIfElseExpr
    // (checkBranchBodyAgainstExpected). The else branch (a number) does not
    // match the annotated Str return type, which must be reported.
    const source =
        \\f : Bool -> Str
        \\f = |b| if b "yes" else 42
    ;
    try checkTypesModule(source, .fail, "Type Mismatch");
}

test "check type - match branch conflicting with rigid return type reports error" {
    // Load-bearing case for checkBranchBodyAgainstExpected: the `Ok(_) => ""`
    // branch body (Str) conflicts with the function's rigid annotated return
    // type `e`. The compatibility probe is non-recording; the diagnostic is
    // emitted by checkBranchBodyAgainstExpected itself (recordBranchTypeMismatch)
    // on the incompatible path, so the error is reported with the branch body as
    // the actual type.
    const source =
        \\get_err : [Ok(a), Err(e)] -> e
        \\get_err = |result| match result {
        \\    Ok(_) => ""
        \\    Err(e) => e
        \\}
    ;
    try checkTypesModule(source, .fail, "Type Mismatch");
}

// match

test "check type - match" {
    const source =
        \\flag : [True, False]
        \\flag = True
        \\
        \\x =
        \\  match flag {
        \\    True => "true"
        \\    False => "false"
        \\  }
    ;
    try checkTypesModule(source, .{ .pass = .last_def }, "Str");
}

test "check type - match - diff cond types 1" {
    const source =
        \\x =
        \\  match "hello" {
        \\    True => "true"
        \\    False => "false"
        \\  }
    ;
    try checkTypesModule(
        source,
        .fail_with,
        \\**Type Mismatch**
        \\This string literal is being used where a non-string type is needed.
        \\```roc
        \\  match "hello" {
        \\```
        \\        ^^^^^^^
        \\
        \\Other code expects this to have the type:
        \\
        \\    [True]
        \\
        \\String literals can only have the type `Str`, or another type with a `from_quote` method.
        \\
        \\
        ,
    );
}

test "check type - match - diff branch types" {
    const source =
        \\x =
        \\  match True {
        \\    True => "true"
        \\    False => 100
        \\  }
    ;
    // Number literal 100 used where Str is expected
    try checkTypesModule(source, .fail, "Type Mismatch");
}

test "check type - match alternative binders unify when compatible" {
    const source =
        \\value = if True Ok(1.U8) else Err(2.U8)
        \\result =
        \\  match value {
        \\    Ok(v) | Err(v) => v
        \\  }
    ;
    try checkTypesModule(source, .{ .pass = .{ .def = "result" } }, "U8");
}

test "check type - match alternative binders reject incompatible types" {
    const source =
        \\value = if True A(1.U8) else B("x")
        \\result =
        \\  match value {
        \\    A(v) | B(v) => v
        \\  }
    ;
    try checkTypesModule(
        source,
        .fail_with,
        \\**Type Mismatch**
        \\This string literal is being used where a non-string type is needed.
        \\```roc
        \\value = if True A(1.U8) else B("x")
        \\```
        \\                               ^^^
        \\
        \\Other code expects this to have the type:
        \\
        \\    U8
        \\
        \\String literals can only have the type `Str`, or another type with a `from_quote` method.
        \\
        \\
        ,
    );
}

// unary not

test "check type - unary not" {
    const source =
        \\x = !Bool.True
    ;
    try checkTypesModule(source, .{ .pass = .last_def }, "Bool");
}

test "check type - unary not infers Bool argument" {
    try checkTypesModule("negate = |value| !value", .{ .pass = .last_def }, "Bool -> Bool");
}

test "check type - unary not mutable boolean in loop" {
    const source =
        \\run = |values| {
        \\    var $swapped = False
        \\    while True {
        \\        for value in values {
        \\            if value > 0 { $swapped = True }
        \\        }
        \\        if !$swapped { break }
        \\        $swapped = False
        \\    }
        \\    !$swapped
        \\}
        \\result = run([0, 0])
    ;
    try checkTypesModule(source, .{ .pass = .last_def }, "Bool");
}

test "check type - unary not mismatch" {
    const source =
        \\x = !"Hello"
    ;
    try checkTypesModule(source, .fail, "Type Mismatch");
}

test "check type - unary not rejects custom not method" {
    const source =
        \\Custom := [Value].{
        \\    not : Custom -> Custom
        \\    not = |value| value
        \\}
        \\result = !Custom.Value
    ;
    try checkTypesModule(source, .fail, "Type Mismatch");
}

// unary minus

test "check type - unary minus" {
    const source =
        \\x = -10
    ;
    try checkTypesModule(
        source,
        .{ .pass = .last_def },
        "Dec",
    );
}

test "check type - unary minus mismatch" {
    const source =
        \\x = "hello"
        \\
        \\y = -x
    ;
    try checkTypesModule(source, .fail, "Missing Method");
}

// binops

test "check type - binops math plus" {
    const source =
        \\y : U32
        \\y = 10
        \\x = 10 + y
    ;
    // With flexible binops, the lhs stays polymorphic until constraint resolution
    try checkTypesModule(
        source,
        .{ .pass = .last_def },
        "U32",
    );
}

test "check type - binops math sub" {
    const source =
        \\x = 1 - 0.2
    ;
    try checkTypesModule(
        source,
        .{ .pass = .last_def },
        "Dec",
    );
}

test "check type - binops ord" {
    const source =
        \\{
        \\  a : F32
        \\  a = 10.0
        \\
        \\  a > 15
        \\}
    ;
    try checkTypesExpr(source, .pass, "Bool");
}

test "check type - binops and" {
    const source =
        \\x = True and False
    ;
    try checkTypesModule(source, .{ .pass = .last_def }, "Bool");
}

test "check type - binops and mismatch" {
    const source =
        \\x = "Hello" and False
    ;
    try checkTypesModule(source, .fail, "Type Mismatch");
}

// record access

test "check type - record - access" {
    const source =
        \\r =
        \\  {
        \\    hello: "Hello",
        \\    world: 10,
        \\  }
        \\
        \\x = r.hello
    ;
    try checkTypesModule(source, .{ .pass = .last_def }, "Str");
}

test "check type - record access - field typo" {
    // spellchecker:off
    const source =
        \\main! = |_| {}
        \\
        \\r =
        \\  {
        \\    hello: "Hello",
        \\    world: 10,
        \\  }
        \\
        \\x = r.helo
    ;
    try checkTypesModule(source, .fail_with,
        \\**Type Mismatch**
        \\This record does not have a field named `helo`.
        \\```roc
        \\x = r.helo
        \\```
        \\     ^^^^^
        \\
        \\This is often due to a typo. The most similar fields are:
        \\
        \\    - `hello`
        \\    - `world`
        \\
        \\So maybe `helo` should be `hello`?
        \\
        \\
    );
    // spellchecker:on
}

test "check type - record - access func polymorphic" {
    const source =
        \\x = |r| r.my_field
    ;
    try checkTypesModule(source, .{ .pass = .last_def }, "{ my_field: a, .. } -> a");
}

test "check type - record - access - not a record" {
    const source =
        \\r = "hello"
        \\
        \\x = r.my_field
    ;
    try checkTypesModule(source, .fail, "Type Mismatch");
}

// record update

test "check type - record - update 1" {
    const source =
        \\update_data = |container, new_value| { ..container, data: new_value }
    ;
    try checkTypesModule(
        source,
        .{ .pass = .{ .def = "update_data" } },
        "{ data: a, ..b }, a -> { data: a, ..b }",
    );
}

test "check type - record - update 2" {
    const source =
        \\set_data = |container, new_value| { ..container, data: new_value }
        \\
        \\updated1 = set_data({ data: 10 }, 100) # Updates field
        \\updated2 = set_data({ data: 10, other: "hello" }, 100) # Updates with extra fields
        \\updated3 = set_data({ data: "hello" }, "world") # Polymorphic
        \\
        \\final = (updated1, updated2, updated3)
    ;
    try checkTypesModule(
        source,
        .{ .pass = .{ .def = "final" } },
        "({ data: Dec }, { data: Dec, other: Str }, { data: Str })",
    );
}

test "check type - record - update - fold" {
    const source =
        \\test = List.fold([1.U8, 2, 3], {sum: 0.U8, count: 0.U8}, |acc, item| {..acc, sum: acc.sum + item, count: acc.count + 1})
    ;
    try checkTypesModule(
        source,
        .{ .pass = .{ .def = "test" } },
        "{ count: U8, sum: U8 }",
    );
}

test "check type - record - update - fail - empty record" {
    const source =
        \\main! = |_| {}
        \\
        \\test = {
        \\  r = {}
        \\  { ..r, hello: 10.U8 }
        \\}
    ;
    // Number literal 10 used where Str is expected (data field type)
    try checkTypesModule(source, .fail_with,
        \\**Type Mismatch**
        \\The `r` record does not have a field named `hello`.
        \\```roc
        \\  { ..r, hello: 10.U8 }
        \\```
        \\      ^
        \\
        \\It is actually a record with no fields.
        \\
        \\
    );
}

test "check type - record - update - fail - missing field" {
    const source =
        \\main! = |_| {}
        \\
        \\test = {
        \\  r = { hello: "world" }
        \\  { ..r, hllo: "goodbye" }
        \\}
    ;
    // Number literal 10 used where Str is expected (data field type)
    try checkTypesModule(source, .fail_with,
        \\**Type Mismatch**
        \\This record does not have a field named `hllo`.
        \\```roc
        \\  { ..r, hllo: "goodbye" }
        \\```
        \\      ^
        \\
        \\This is often due to a typo. The most similar fields are:
        \\
        \\    - `hello`
        \\
        \\So maybe `hllo` should be `hello`?
        \\
        \\__Note:__ You cannot add new fields to a record with the record update syntax.
        \\
        \\
    );
}

test "check type - record - update - fail - missing field stored in a tuple" {
    // The rejected update is poisoned, and the tuple stores it as an element.
    const source =
        \\main! = |_| {}
        \\
        \\State : { pos : U64 }
        \\
        \\step : State -> (U64, State)
        \\step = |state| (1, { ..state, last: 2 })
    ;
    try checkTypesModule(source, .fail, "Type Mismatch");
}

test "check type - record - update - fail - missing field stored in a record and a tag payload" {
    const source =
        \\main! = |_| {}
        \\
        \\State : { pos : U64 }
        \\
        \\step : State -> { next : State, wrapped : [Wrapped(State)] }
        \\step = |state| { next: { ..state, last: 2 }, wrapped: Wrapped({ ..state, last: 3 }) }
    ;
    try checkTypesModule(source, .fail_first, "Type Mismatch");
}

test "check type - record - update - fail - field mismatch" {
    const source =
        \\main! = |_| {}
        \\
        \\test = {
        \\  r = { hello: "world" }
        \\  { ..r, hello: 10.U8 }
        \\}
    ;
    try checkTypesModule(source, .fail_with,
        \\**Type Mismatch**
        \\This string literal is being used where a non-string type is needed.
        \\```roc
        \\  r = { hello: "world" }
        \\```
        \\               ^^^^^^^
        \\
        \\Other code expects this to have the type:
        \\
        \\    U8
        \\
        \\String literals can only have the type `Str`, or another type with a `from_quote` method.
        \\
        \\
    );
}

test "check type - record - update - fail - field mismatch 2" {
    const source =
        \\main! = |_| {}
        \\
        \\test = {
        \\  r = { hello: "world", nice: 10.U8 }
        \\  { ..r, hello: 10.Dec }
        \\}
    ;
    try checkTypesModule(source, .fail_with,
        \\**Type Mismatch**
        \\This string literal is being used where a non-string type is needed.
        \\```roc
        \\  r = { hello: "world", nice: 10.U8 }
        \\```
        \\               ^^^^^^^
        \\
        \\Other code expects this to have the type:
        \\
        \\    Dec
        \\
        \\String literals can only have the type `Str`, or another type with a `from_quote` method.
        \\
        \\
    );
}

test "check type - record - update - fail - field mismatch 3" {
    const source =
        \\main! = |_| {}
        \\
        \\test = {
        \\  r = { hello: "world", nice: 10.U8 }
        \\  { ..r, nice: 10.Dec }
        \\}
    ;
    try checkTypesModule(source, .fail_with,
        \\**Type Mismatch**
        \\The type of the field `nice` is incompatible.
        \\```roc
        \\  { ..r, nice: 10.Dec }
        \\```
        \\               ^^^^^^
        \\
        \\You are trying to update the `nice` field to be the type:
        \\
        \\    Dec
        \\
        \\But the `r` record needs it to be
        \\
        \\    U8
        \\
        \\__Note:__ You cannot change the type of a record field with the record update syntax. You can do that by create a new record, copying over the unchanged fields, then transforming `nice` to be the new type.
        \\
        \\
    );
}

test "check type - record - update - fail 2" {
    const source =
        \\set_data = |container, new_value| { ..container, data: new_value }
        \\
        \\updated = set_data({ data: "hello" }, 10.U8)
    ;
    // Number literal 10 used where Str is expected (data field type)
    try checkTypesModule(source, .fail_with,
        \\**Type Mismatch**
        \\This string literal is being used where a non-string type is needed.
        \\```roc
        \\updated = set_data({ data: "hello" }, 10.U8)
        \\```
        \\                           ^^^^^^^
        \\
        \\Other code expects this to have the type:
        \\
        \\    U8
        \\
        \\String literals can only have the type `Str`, or another type with a `from_quote` method.
        \\
        \\
    );
}

test "check type - record - update - opt - setting an optional field keeps ?: (creation semantics)" {
    const source =
        \\main! = |_| {}
        \\
        \\r : { name ?: Str, req : U8 }
        \\r = { req: 1 }
        \\
        \\u = { ..r, name: "amy" }
    ;
    // A supplied update field has CREATION semantics (design.md "Field
    // Kinds"): the kind-flexible probe joins the base's `optional` kind and
    // checks the value against the payload type, so the update is accepted
    // and the result keeps `name ?: Str`.
    try checkTypesModule(source, .{ .pass = .{ .def = "u" } },
        \\{ name ?: Str, req: U8 }
    );
}

test "check type - record - update - opt - flex-kind base stays flex then finalize-defaults to required" {
    // The update probe's kind var is minted flex and recorded in
    // `literal_field_kinds` exactly like a literal's: joined with the
    // literal base's flex kind, nothing ever pins it, and the finalize sweep
    // (`defaultLiteralFieldKinds`) commits it to `required` in the solved
    // graph.
    const source =
        \\x = { hello: 1 }
        \\
        \\y = { ..x, hello: 2 }
    ;
    var test_env = try TestEnv.init("Test", source);
    defer test_env.deinit();
    try test_env.assertNoErrors();

    const kind = try resolveOnlyFieldKindContent(&test_env, "y");
    try testing.expectEqual(types.Content{ .field_presence = .required }, kind);
}

test "issue 10576 - generalized record update cannot adopt an optional field kind" {
    const source =
        \\f = |r| { ..r, a: 5 }
        \\
        \\v : { a ?: U64 }
        \\v = {}
        \\
        \\result = f(v)
    ;
    try checkTypesModule(source, .fail, "Type Mismatch");
}

test "check type - record - update - opt - wrong payload type on optional field rejected" {
    const source =
        \\main! = |_| {}
        \\
        \\r : { name ?: Str }
        \\r = {}
        \\
        \\u = { ..r, name: 5.U8 }
    ;
    // The kind axis joins (`optional`), so the only failure is the PAYLOAD
    // type: the report renders the field-type incompatibility, not the old
    // "cannot update an optional field" kind-axis rejection.
    try checkTypesModule(source, .fail_with,
        \\**Type Mismatch**
        \\The type of the field `name` is incompatible.
        \\```roc
        \\u = { ..r, name: 5.U8 }
        \\```
        \\                 ^^^^
        \\
        \\You are trying to update the `name` field to be the type:
        \\
        \\    U8
        \\
        \\But the `r` record needs it to be
        \\
        \\    Str
        \\
        \\__Note:__ You cannot change the type of a record field with the record update syntax. You can do that by create a new record, copying over the unchanged fields, then transforming `name` to be the new type.
        \\
        \\
    );
}

test "check type - record - pattern destructure rest 1" {
    const source =
        \\strip_name = |{ name: _, ..rest}| rest
    ;
    try checkTypesModule(
        source,
        .{ .pass = .{ .def = "strip_name" } },
        "{ name: _field, ..a } -> a",
    );
}

test "check type - record - pattern destructure rest 2" {
    const source =
        \\strip_name = |{ name: _, ..rest}| rest.age
    ;
    try checkTypesModule(
        source,
        .{ .pass = .{ .def = "strip_name" } },
        "{ age: a, name: _field, .. } -> a",
    );
}

// tags //

test "check type - patterns - wrong type" {
    const source =
        \\{
        \\  x = True
        \\
        \\  match(x) {
        \\    "hello" => "world",
        \\    _ => "other",
        \\  }
        \\}
    ;
    try checkTypesExpr(source, .fail, "Type Mismatch");
}

test "check type - patterns tag with payload" {
    const source =
        \\{
        \\  x : [Ok(Str), Err(Str)]
        \\  x = Ok("ok")
        \\
        \\  match(x) {
        \\    Ok(val) => val,
        \\    Err(_) => "err",
        \\  }
        \\}
    ;
    try checkTypesExpr(source, .pass, "Str");
}

test "check type - patterns tag with payload mismatch" {
    const source =
        \\{
        \\  x = Ok("ok")
        \\
        \\  match(x) {
        \\    Ok(True) => 10 * 10,
        \\    Err(_) => 0,
        \\  }
        \\}
    ;
    try checkTypesExpr(source, .fail_first, "Type Mismatch");
}

test "check type - patterns str" {
    const source =
        \\{
        \\  x = "hello"
        \\
        \\  match(x) {
        \\    "world" => "true",
        \\    _ => "false",
        \\  }
        \\}
    ;
    try checkTypesExpr(source, .pass, "Str");
}

test "check type - patterns num" {
    const source =
        \\{
        \\  x = 10
        \\
        \\  match(x) {
        \\    10 => "true",
        \\    _ => "false",
        \\  }
        \\}
    ;
    try checkTypesExpr(source, .pass, "Str");
}

test "check type - patterns int mismatch" {
    // Test that matching a tag against incompatible tag patterns fails.
    // The scrutinee is a function argument (input position) so its annotated
    // union stays closed; an output-position value's row is open and a use
    // may widen it, so the foreign patterns would surface as a non-exhaustive
    // match instead.
    const source =
        \\|x| {
        \\  y : [Ok(I64), Err(Str)] -> Str
        \\  y = |tag| match(tag) {
        \\    Some(_) => "found",
        \\    None => "empty",
        \\  }
        \\  y(x)
        \\}
    ;
    try checkTypesExpr(source, .fail, "Type Mismatch");
}

test "check type - patterns frac 1" {
    const source =
        \\{
        \\  result : Dec
        \\  result = match(20) {
        \\    10 as x => x,
        \\    _ => 15,
        \\  }
        \\
        \\  result
        \\}
    ;
    try checkTypesExpr(source, .pass, "Dec");
}

test "check type - patterns frac 2" {
    const source =
        \\{
        \\  result : F32
        \\  result = match(10) {
        \\    10 as x => x,
        \\    _ => 15,
        \\  }
        \\
        \\  result
        \\}
    ;
    try checkTypesExpr(source, .pass, "F32");
}

test "check type - patterns frac 3" {
    const source =
        \\{
        \\  result : F64
        \\  result = match(50) {
        \\    10 as x => x,
        \\    15 as x => x,
        \\    _ => 20,
        \\  }
        \\
        \\  result
        \\}
    ;
    try checkTypesExpr(source, .pass, "F64");
}

test "check type - patterns list" {
    // The pattern [_a, .. as b] is redundant because [.. as b, _a] already matches
    // all non-empty lists. Both patterns match lists with 1+ elements, just extracting
    // different parts (first vs last element).
    const source =
        \\{
        \\  x = ["a", "b", "c"]
        \\
        \\  match(x) {
        \\    [.. as b, _a]  => b,
        \\    [_a, .. as b]  => b,
        \\    []  => [],
        \\  }
        \\}
    ;
    try checkTypesExpr(source, .fail, "Redundant Pattern");
}

test "check type - patterns record" {
    const source =
        \\{
        \\  val : { x : Str, y : [True, False] }
        \\  val = { x: "hello", y: True }
        \\
        \\  match(val) {
        \\    { y: False, .. }  => "False",
        \\    { x, .. }  => x,
        \\  }
        \\}
    ;
    try checkTypesExpr(source, .pass, "Str");
}

test "check type - patterns record 2" {
    const source =
        \\{
        \\  val : { x : Str, y : [True, False] }
        \\  val = { x: "hello", y: True }
        \\
        \\  match(val) {
        \\    { y: False, x: "world" }  => 10
        \\    _  => 20,
        \\  }
        \\}
    ;
    try checkTypesExpr(
        source,
        .pass,
        "Dec",
    );
}

test "check type - patterns record field mismatch" {
    const source =
        \\{
        \\  val = { x: "hello" }
        \\
        \\  match(val) {
        \\    { x: False } => 10
        \\    _ => 20
        \\  }
        \\}
    ;
    try checkTypesExpr(source, .fail, "Type Mismatch");
}

// vars + reassignment //

test "check type - var reassignment" {
    const source =
        \\main = {
        \\  var $x = 1
        \\  $x = $x + 1
        \\  $x
        \\}
    ;
    try checkTypesModule(
        source,
        .{ .pass = .last_def },
        "Dec",
    );
}

test "check type - uninitialized var - all if branches assign before final read" {
    const source =
        \\main = |condition| {
        \\  var $value : Dec
        \\
        \\  if condition {
        \\    $value = 1
        \\  } else {
        \\    $value = 2
        \\  }
        \\
        \\  $value
        \\}
    ;
    try checkTypesModule(
        source,
        .{ .pass = .last_def },
        "Bool -> Dec",
    );
}

test "check can - uninitialized var - branch-local read before assignment" {
    const source =
        \\main = |condition| {
        \\  var $value
        \\
        \\  if condition {
        \\    $value = 1
        \\  } else {
        \\    $value
        \\  }
        \\}
    ;
    var test_env = try TestEnv.init("Test", source);
    defer test_env.deinit();

    try test_env.assertOneCanError("Reading Uninitialized Var");
}

test "check can - uninitialized var - missing branch assignment before final read" {
    const source =
        \\main = |condition| {
        \\  var $value
        \\
        \\  if condition {
        \\    $value = 1
        \\  } else {
        \\    {}
        \\  }
        \\
        \\  $value
        \\}
    ;
    var test_env = try TestEnv.init("Test", source);
    defer test_env.deinit();

    try test_env.assertOneCanError("Reading Uninitialized Var");
}

test "check type - uninitialized var - terminal branches do not need assignment" {
    const source =
        \\fallible : {} -> Try({}, Str)
        \\fallible = |_| Try.Err("no value")
        \\
        \\main = |mode| {
        \\  var $value : Dec
        \\
        \\  match mode {
        \\    Return => {
        \\      return Ok(0)
        \\    }
        \\    Crash => {
        \\      crash "no value"
        \\    }
        \\    Try => {
        \\      _ignored = fallible({})?
        \\      $value = 1
        \\    }
        \\    Assign => {
        \\      $value = 1
        \\    }
        \\  }
        \\
        \\  Ok($value)
        \\}
    ;
    try checkTypesModule(
        source,
        .{ .pass = .{ .def = "main" } },
        "[Assign, Crash, Return, Try] -> Try(Dec, Str)",
    );
}

test "check type - uninitialized var - breakable loop assignment counts" {
    const source =
        \\main = {
        \\  var $value : Dec
        \\
        \\  while True {
        \\    $value = 1
        \\    break
        \\  }
        \\
        \\  $value
        \\}
    ;
    try checkTypesModule(
        source,
        .{ .pass = .last_def },
        "Dec",
    );
}

test "check can - uninitialized var - ordinary loop assignment does not guarantee initialization" {
    const source =
        \\main = |condition| {
        \\  var $value
        \\
        \\  while condition {
        \\    $value = 1
        \\    break
        \\  }
        \\
        \\  $value
        \\}
    ;
    var test_env = try TestEnv.init("Test", source);
    defer test_env.deinit();

    try test_env.assertOneCanError("Reading Uninitialized Var");
}

test "check can - uninitialized var - reports each bad read" {
    const source =
        \\main = {
        \\  var $first
        \\  var $second
        \\
        \\  _ = $first
        \\  $second
        \\}
    ;
    var test_env = try TestEnv.init("Test", source);
    defer test_env.deinit();

    try expectReadUninitializedVarDiagnostics(&test_env, 2);
}

// expect //

test "check type - expect" {
    const source =
        \\main = {
        \\  x = 1
        \\  expect x == 1
        \\  x
        \\}
    ;
    // Numeric literals with from_numeral constraints are NOT generalized (GitHub #8666).
    // This means constraints from `x == 1` (the is_eq constraint) DO propagate back
    // to the definition of x, along with the original from_numeral constraint.
    try checkTypesModule(
        source,
        .{ .pass = .last_def },
        "Dec",
    );
}

test "check type - top-level expect suppresses constant match warning" {
    const source =
        \\Color : [Blue, Red]
        \\
        \\get_favorite_color : Str -> Color
        \\get_favorite_color = |name| {
        \\    if name == "Bob" {
        \\        Blue
        \\    } else {
        \\        Red
        \\    }
        \\}
        \\
        \\expect match get_favorite_color("Bob") {
        \\    Blue => True
        \\    _ => False
        \\}
    ;

    try checkTypesModule(
        source,
        .{ .pass = .{ .def = "get_favorite_color" } },
        "Str -> Color",
    );
}

test "check type - inline expect suppresses constant match warning" {
    const source =
        \\Color : [Blue, Red]
        \\
        \\get_favorite_color : Str -> Color
        \\get_favorite_color = |name| {
        \\    if name == "Bob" {
        \\        Blue
        \\    } else {
        \\        Red
        \\    }
        \\}
        \\
        \\main = {
        \\    expect match get_favorite_color("Bob") {
        \\        Blue => True
        \\        _ => False
        \\    }
        \\    {}
        \\}
    ;

    try checkTypesModule(
        source,
        .{ .pass = .{ .def = "main" } },
        "{}",
    );
}

test "check type - expect suppression survives annotated local binding" {
    const source =
        \\Color : [Blue, Red]
        \\
        \\get_favorite_color : Str -> Color
        \\get_favorite_color = |name| {
        \\    if name == "Bob" {
        \\        Blue
        \\    } else {
        \\        Red
        \\    }
        \\}
        \\
        \\expect {
        \\    is_blue : Bool
        \\    is_blue = match get_favorite_color("Bob") {
        \\        Blue => True
        \\        _ => False
        \\    }
        \\    is_blue
        \\}
    ;

    try checkTypesModule(
        source,
        .{ .pass = .{ .def = "get_favorite_color" } },
        "Str -> Color",
    );
}

test "check type - expect not bool" {
    const source =
        \\main = {
        \\  x = 1.U8
        \\  expect x
        \\  x
        \\}
    ;
    // Number literal used where Bool is expected
    try checkTypesModule(
        source,
        .fail_with,
        \\**Type Mismatch**
        \\This `expect` statement must evaluate to a `Bool` – either `True` or `False`.
        \\```roc
        \\  expect x
        \\```
        \\         ^
        \\
        \\It is:
        \\
        \\    U8
        \\
        \\But I need this to be a `Bool` value.
        \\
        \\
        ,
    );
}

// crash //

test "check type - crash" {
    const source =
        \\y : U64
        \\y = {
        \\  crash "bug"
        \\}
        \\
        \\main = {
        \\  x = 1
        \\  x + y
        \\}
    ;
    // With flexible binops, lhs stays polymorphic
    try checkTypesModule(
        source,
        .{ .pass = .{ .def = "main" } },
        "U64",
    );
}

test "check type - issue 10244 - crash body satisfies annotated function type" {
    // Repro for https://github.com/roc-lang/roc/issues/10244
    const source =
        \\fun : Str -> Str
        \\fun = {
        \\  crash "NYI"
        \\}
    ;
    try checkTypesModule(source, .{ .pass = .{ .def = "fun" } }, "Str -> Str");
}

test "check type - if with all crash branches makes following code unreachable" {
    const source =
        \\choose : Bool -> Str
        \\choose = |flag| {
        \\    if flag {
        \\        crash "true branch"
        \\    } else {
        \\        crash "false branch"
        \\    }
        \\
        \\    after = "after"
        \\    after
        \\}
    ;

    var test_env = try TestEnv.init("Test", source);
    defer test_env.deinit();
    try test_env.assertLastDefTypeWithCanDiagnostics("Bool -> Str", &.{.unreachable_code});
}

test "check type - constant if condition warns" {
    const source =
        \\choose : Str -> Str
        \\choose = |value| if False { value } else { value }
    ;

    try checkTypesModule(source, .{ .pass_with_warnings = .{
        .def = .last_def,
        .warnings = &.{"Unconditional Condition"},
    } }, "Str -> Str");
}

test "check type - constant match scrutinee warns" {
    const source =
        \\choose : Str -> Str
        \\choose = |value| match True {
        \\    True => value
        \\    False => value
        \\}
    ;

    try checkTypesModule(source, .{
        .pass_with_warnings = .{
            .def = .last_def,
            // Nothing produces `False`, so its branch is also unmatchable.
            .warnings = &.{ "Unconditional Condition", "Unmatchable Pattern" },
        },
    }, "Str -> Str");
}

test "check type - constant match guard warns" {
    const source =
        \\choose : Bool -> Str
        \\choose = |flag| match flag {
        \\    _ if True => "first"
        \\    _ => "second"
        \\}
    ;

    try checkTypesModule(source, .{ .pass_with_warnings = .{
        .def = .last_def,
        .warnings = &.{"Unconditional Condition"},
    } }, "Bool -> Str");
}

test "check type - match guard depending on pattern binder does not warn" {
    const source =
        \\choose : Bool -> Str
        \\choose = |flag| match flag {
        \\    value if value => "true"
        \\    _ => "false"
        \\}
    ;

    try checkTypesModule(source, .{ .pass = .last_def }, "Bool -> Str");
}

// Repro for https://github.com/roc-lang/roc/issues/11731
// The if condition calls a closure that captures `hay`, a runtime parameter.
// The condition therefore depends on runtime input and must NOT produce an
// "Unconditional Condition" warning.
test "check type - issue 11731 - if condition calling closure capturing runtime value does not warn" {
    const source =
        \\choose : Str -> Str
        \\choose = |hay| {
        \\    contains = |n| Str.contains(hay, n)
        \\    if contains("99") { hay } else { "free" }
        \\}
    ;

    try checkTypesModule(source, .{ .pass = .last_def }, "Str -> Str");
}

// dbg //

test "check type - dbg" {
    // dbg returns {} (not the value it's debugging), so it can be used
    // as a statement/side-effect without affecting the block's return type
    const source =
        \\y : U64
        \\y = {
        \\  dbg 2
        \\  42
        \\}
        \\
        \\main = {
        \\  x = 1
        \\  x + y
        \\}
    ;
    try checkTypesModule(
        source,
        .{ .pass = .{ .def = "main" } },
        "U64",
    );
}

// type modules //

test "check type - type module - fn declarations " {
    const source =
        \\main! = |_| {}
        \\
        \\Person := [].{
        \\    name : Str
        \\    name = "Alice"
        \\
        \\    age : I32
        \\    age = 25
        \\
        \\    height : Dec
        \\    height = 5.8
        \\
        \\    is_active : Bool
        \\    is_active = True
        \\
        \\    colors : List(Str)
        \\    colors = ["red", "green", "blue"]
        \\
        \\    numbers : List(I32)
        \\    numbers = [1, 2, 3, 4, 5]
        \\}
    ;
    try checkTypesModuleDefs(
        source,
        &.{
            .{ .def = "Test.Person.name", .expected = "Str" },
            .{ .def = "Test.Person.age", .expected = "I32" },
            .{ .def = "Test.Person.height", .expected = "Dec" },
            .{ .def = "Test.Person.is_active", .expected = "Bool" },
            .{ .def = "Test.Person.colors", .expected = "List(Str)" },
            .{ .def = "Test.Person.numbers", .expected = "List(I32)" },
        },
    );
}

// for //

test "check type - for" {
    const source =
        \\main = {
        \\  var $result = 0
        \\  for x in [1, 2, 3] {
        \\    $result = $result + x
        \\  }
        \\  $result
        \\}
    ;
    try checkTypesModule(
        source,
        .{ .pass = .{ .def = "main" } },
        "Dec",
    );
}

test "check type - for mismatch" {
    const source =
        \\main : I64
        \\main = {
        \\  var result = 0.I64
        \\  for x in ["a", "b", "c"] {
        \\    result = result + x
        \\  }
        \\  result
        \\}
    ;
    try checkTypesModule(
        source,
        .fail_first,
        "Type Mismatch",
    );
}

// static dispatch //

test "check type - static dispatch - concrete - wrong method name" {
    const source =
        \\Test := [Val(Str)].{
        \\  to_str = |Test.Val(s)| s
        \\}
        \\
        \\main = Test.Val("hello").to_num()
    ;
    try checkTypesModule(
        source,
        .fail,
        "Missing Method",
    );
}

test "check type - static dispatch - concrete - args" {
    const source =
        \\Test := [Val(U8)].{
        \\  add = |Test.Val(a), b| Test.Val(a + b)
        \\}
        \\
        \\main = Test.Val(1).add(1)
    ;
    try checkTypesModule(
        source,
        .{ .pass = .{ .def = "main" } },
        "Test",
    );
}

test "check type - static dispatch - concrete - wrong args" {
    const source =
        \\Test := [Val(U8)].{
        \\  add = |Test.Val(a), b| Test.Val(a + b)
        \\}
        \\
        \\main = Test.Val(1).add("hello")
    ;
    try checkTypesModule(
        source,
        .fail,
        "Type Mismatch",
    );
}

test "check type - static dispatch - concrete - indirection 1" {
    const source =
        \\Test := [Val(Str)].{
        \\  to_str = |Test.Val(s)| s
        \\  to_str2 = |test| test.to_str()
        \\}
    ;
    try checkTypesModule(
        source,
        .{ .pass = .{ .def = "Test.to_str2" } },
        "a -> b where [a.to_str : a -> b]",
    );
}

test "check type - static dispatch - concrete - indirection 2" {
    const source =
        \\main! = |_| {}
        \\
        \\Test := [Val(Str)].{
        \\  to_str = |Test.Val(s)| s
        \\  to_str2 = |test| test.to_str()
        \\}
        \\
        \\
        \\func = Test.Val("hello").to_str2()
    ;
    try checkTypesModule(
        source,
        .{ .pass = .{ .def = "func" } },
        "Str",
    );
}

test "check type - static dispatch - fail if not in type signature" {
    const source =
        \\main! = |_| {}
        \\
        \\func : a -> a
        \\func = |a| {
        \\  _val = a.method()
        \\  a
        \\}
    ;
    try checkTypesModule(
        source,
        .fail,
        "Missing Method",
    );
}

test "check type - static dispatch - let poly" {
    const source =
        \\main! = |_| {}
        \\
        \\process_container : a -> Str where [a.get_or : a, Str -> Str]
        \\process_container = |container| {
        \\  result = container.get_or("empty")
        \\  result
        \\}
    ;
    try checkTypesModule(
        source,
        .{ .pass = .{ .def = "process_container" } },
        "a -> Str where [a.get_or : a, Str -> Str]",
    );
}

test "check type - static dispatch - let poly 2" {
    const source =
        \\main! = |_| {}
        \\
        \\# Define a Container type with methods
        \\Container(a) := [Empty, Value(a)].{
        \\
        \\  # Method to get value or provide default
        \\  get_or : Container(a), a -> a
        \\  get_or = |container, default| {
        \\    match container {
        \\      Value(val) => val
        \\      Empty => default
        \\    }
        \\  }
        \\}
        \\
        \\process_container : a -> Str where [a.get_or : a, Str -> Str]
        \\process_container = |container| {
        \\  result = container.get_or("empty")
        \\  result
        \\}
        \\
        \\func = {
        \\  c = Container.Empty
        \\  process_container(c)
        \\}
    ;
    try checkTypesModule(
        source,
        .{ .pass = .{ .def = "func" } },
        "Str",
    );
}

test "check type - static dispatch - polymorphic type" {
    const source =
        \\main! = |_| {}
        \\
        \\Container(a) := [Value(a)].{
        \\  # Method to map over the contained value
        \\  map : Container(a), (a -> b) -> Container(b)
        \\  map = |Value(val), f| {
        \\      Value(f(val))
        \\  }
        \\}
    ;
    try checkTypesModule(
        source,
        .{ .pass = .{ .def = "Test.Container.map" } },
        "Container(a), (a -> b) -> Container(b)",
    );
}

test "check type - static dispatch - polymorphic type 2" {
    const source =
        \\Container(a) := [Value(a)].{
        \\  # Method to map over the contained value
        \\  map : Container(a), (a -> b) -> Container(b)
        \\  map = |c, f| {
        \\    match c {
        \\      Value(val) => Value(f(val))
        \\    }
        \\  }
        \\}
        \\
        \\main! = |_| {}
    ;
    try checkTypesModule(
        source,
        .{ .pass = .{ .def = "Test.Container.map" } },
        "Container(a), (a -> b) -> Container(b)",
    );
}

test "check type - static dispatch - polymorphic type 3" {
    const source =
        \\Container(a) := [Empty, Value(a)].{
        \\  # Method to map over the contained value
        \\  map : Container(a), (a -> b) -> Container(b)
        \\  map = |container, f| {
        \\    match container {
        \\      Value(val) => Value(f(val))
        \\      Empty => Empty
        \\    }
        \\  }
        \\}
        \\
        \\main! = |_| {}
    ;
    try checkTypesModule(
        source,
        .{ .pass = .{ .def = "Test.Container.map" } },
        "Container(a), (a -> b) -> Container(b)",
    );
}

// comprehensive //

test "check type - comprehensive - multiple layers of let-polymorphism" {
    const source =
        \\main! = |_| {}
        \\
        \\# First layer: polymorphic identity
        \\id : a -> a
        \\id = |x| x
        \\
        \\# Second layer: uses id polymorphically multiple times
        \\apply_twice : (a -> a), a -> a
        \\apply_twice = |f, x| {
        \\  first = f(x)
        \\  second = f(first)
        \\  second
        \\}
        \\
        \\# Third layer: uses apply_twice with different types
        \\func = {
        \\  num_result = apply_twice(id, 42)
        \\  str_result = apply_twice(id, "hello")
        \\  bool_result = apply_twice(id, Bool.True)
        \\  (num_result, str_result, bool_result)
        \\}
    ;
    try checkTypesModule(
        source,
        .{ .pass = .{ .def = "func" } },
        "(Dec, Str, Bool)",
    );
}

test "check type - comprehensive - multiple layers of lambdas" {
    const source =
        \\main! = |_| {}
        \\
        \\# Four layers of nested lambdas
        \\curried_add : a, a, a, a -> a where [a.plus : a, a -> a]
        \\curried_add = |a, b, c, d| a + b + c + d
        \\
        \\func = {
        \\  step1 = curried_add(1, 2, 3, 4)
        \\  step1
        \\}
    ;
    try checkTypesModule(
        source,
        .{ .pass = .{ .def = "func" } },
        "Dec",
    );
}

test "check type - comprehensive - static dispatch with multiple methods 1" {
    const source =
        \\main! = |_| {}
        \\
        \\# Define a polymorphic container with static dispatch
        \\Container(a) := [Empty, Value(a)].{
        \\  # Method with annotation
        \\  map : Container(a), (a -> b) -> Container(b)
        \\  map = |container, f| {
        \\    match container {
        \\      Value(val) => Value(f(val))
        \\      Empty => Empty
        \\    }
        \\  }
        \\
        \\  # Method without annotation (inferred)
        \\  get_or = |container, default| {
        \\    match container {
        \\      Container.Value(val) => val
        \\      Empty => default
        \\    }
        \\  }
        \\
        \\  # Chained method dispatch
        \\  flat_map : Container(a), (a -> Container(b)) -> Container(b)
        \\  flat_map = |container, f| {
        \\    match container {
        \\      Value(val) => f(val)
        \\      Empty => Empty
        \\    }
        \\  }
        \\}
        \\
        \\func = {
        \\  num_container = Container.Value(100)
        \\
        \\  chained = num_container
        \\    .map(|x| x + 1)
        \\    .flat_map(|x| Container.Value(x + 2))
        \\    .get_or(0)
        \\
        \\  chained
        \\}
    ;
    try checkTypesModule(
        source,
        .{ .pass = .{ .def = "func" } },
        "Dec",
    );
}

test "check type - comprehensive - static dispatch with multiple methods 2" {
    const source =
        \\main! = |_| {}
        \\
        \\Container(a) := [Empty, Value(a)].{
        \\  mapAdd5 = |container| {
        \\    container
        \\      .mapAdd4()
        \\      .mapAdd1()
        \\  }
        \\
        \\  mapAdd4 = |container| {
        \\    container
        \\      .mapAdd2()
        \\      .mapAdd2()
        \\  }
        \\
        \\  mapAdd3 = |container| {
        \\    container
        \\      .mapAdd2()
        \\      .mapAdd1()
        \\  }
        \\
        \\  mapAdd2 = |container| {
        \\    container
        \\      .mapAdd1()
        \\      .mapAdd1()
        \\  }
        \\
        \\  mapAdd1 = |container| {
        \\    container.map(|val| val + 1)
        \\  }
        \\
        \\  map : Container(a), (a -> b) -> Container(b)
        \\  map = |container, f| {
        \\    match container {
        \\      Value(val) => Value(f(val))
        \\      Empty => Empty
        \\    }
        \\  }
        \\}
        \\
        \\func = {
        \\  num_container = Container.Value(100)
        \\  num_container.mapAdd5()
        \\}
    ;
    try checkTypesModule(
        source,
        .{ .pass = .{ .def = "func" } },
        "Container(Dec)",
    );
}

// Minimal reproduction test cases for segfault
test "check type - segfault minimal 1 - just annotated plus" {
    const source =
        \\main! = |_| {}
        \\
        \\my_plus : a, a -> a where [a.plus : a, a -> a]
        \\my_plus = |x, y| x + y
        \\
        \\func : U32
        \\func = my_plus(1, 2)
    ;
    try checkTypesModule(
        source,
        .{ .pass = .{ .def = "func" } },
        "U32",
    );
}

test "check type - segfault minimal 2 - plus with inferred caller" {
    const source =
        \\main! = |_| {}
        \\
        \\my_plus : a, a -> a where [a.plus : a, a -> a]
        \\my_plus = |x, y| x + y
        \\
        \\add_two = |a, b| my_plus(a, b)
        \\
        \\func : U32
        \\func = add_two(1, 2)
    ;
    try checkTypesModule(
        source,
        .{ .pass = .{ .def = "func" } },
        "U32",
    );
}

test "check type - segfault minimal 3a - nested direct - SEGFAULTS" {
    const source =
        \\main! = |_| {}
        \\
        \\my_plus : a, a -> a where [a.plus : a, a -> a]
        \\my_plus = |x, y| x + y
        \\
        \\func : U32
        \\func = my_plus(my_plus(1, 2), 3)
    ;
    try checkTypesModule(
        source,
        .{ .pass = .{ .def = "func" } },
        "U32",
    );
}

test "check type - segfault minimal 3b - nested in lambda - SEGFAULTS" {
    const source =
        \\main! = |_| {}
        \\
        \\my_plus : a, a -> a where [a.plus : a, a -> a]
        \\my_plus = |x, y| x + y
        \\
        \\add_three = |a, b, c| my_plus(my_plus(a, b), c)
        \\
        \\func : U32
        \\func = add_three(1, 2, 3)
    ;
    try checkTypesModule(
        source,
        .{ .pass = .{ .def = "func" } },
        "U32",
    );
}

test "check type - segfault minimal 4 - full original - SEGFAULTS" {
    const source =
        \\main! = |_| {}
        \\
        \\# Annotated function
        \\add : a, a -> a where [a.plus : a, a -> a]
        \\add = |x, y| x + y
        \\
        \\# Inferred function that uses annotated one
        \\add_three = |a, b, c| add(add(a, b), c)
        \\
        \\# Annotated function using inferred one
        \\compute : U32 -> U32
        \\compute = |x| add_three(x, 1, 2)
        \\
        \\func = compute(10)
    ;
    try checkTypesModule(
        source,
        .{ .pass = .{ .def = "func" } },
        "U32",
    );
}

test "check type - comprehensive: polymorphism + lambdas + dispatch + annotations" {
    const source =
        \\main! = |_| {}
        \\
        \\# Define a polymorphic container with static dispatch
        \\Container(a) := [Empty, Value(a)].{
        \\  # Method with annotation
        \\  map : Container(a), (a -> b) -> Container(b)
        \\  map = |container, f| {
        \\    match container {
        \\      Value(val) => Value(f(val))
        \\      Empty => Empty
        \\    }
        \\  }
        \\
        \\  # Method without annotation (inferred)
        \\  get_or = |container, default| {
        \\    match container {
        \\      Value(val) => val
        \\      Empty => default
        \\    }
        \\  }
        \\
        \\  # Chained method dispatch
        \\  flat_map : Container(a), (a -> Container(b)) -> Container(b)
        \\  flat_map = |container, f| {
        \\    match container {
        \\      Value(val) => f(val)
        \\      Empty => Empty
        \\    }
        \\  }
        \\}
        \\
        \\# First layer: polymorphic helper with annotation
        \\compose : (b -> c), (a -> b), a -> c
        \\compose = |g, f, x| g(f(x))
        \\
        \\# Second layer: inferred polymorphic function using compose
        \\transform_twice = |f, x| {
        \\  first = compose(f, f, x)
        \\  second = compose(f, f, first)
        \\  second
        \\}
        \\
        \\# Third layer: curried function (multiple lambda layers)
        \\make_processor : (a -> b) -> ((b -> c) -> (a -> c))
        \\make_processor = |f1| |f2| |x| {
        \\  step1 = f1(x)
        \\  step2 = f2(step1)
        \\  step2
        \\}
        \\
        \\# Fourth layer: polymorphic function using static dispatch
        \\process_with_method : a, c -> d where [a.map : a, (b -> c) -> d]
        \\process_with_method = |container, value| {
        \\  # Multiple nested lambdas with let-polymorphism
        \\  id = |x| x
        \\
        \\  result = container.map(|_| id(value))
        \\  result
        \\}
        \\
        \\# Fifth layer: combine everything
        \\main = {
        \\  # Let-polymorphism layer 1
        \\  # TODO LOCAL ANNOS
        \\  # id : a -> a
        \\  id = |x| x
        \\
        \\  # Let-polymorphism layer 2 with nested lambdas
        \\  _apply_to_container = |f| |container| |default| {
        \\    mapped = container.map(f)
        \\    mapped.get_or(default)
        \\  }
        \\
        \\  # Create containers
        \\  num_container = Container.Value(100)
        \\  str_container = Container.Value("hello")
        \\  _empty_container = Container.Empty
        \\
        \\  # Use id polymorphically on different types
        \\  id_num = id(42)
        \\  id_str = id("world")
        \\  id_bool = id(Bool.True)
        \\
        \\  # Multiple layers of curried application
        \\  add_ten = |x| x + 10
        \\  processor = make_processor(add_ten)(add_ten)
        \\  processed = processor(5)
        \\
        \\  # Static dispatch with polymorphic methods
        \\  num_result = num_container.map(|x| x + 1)
        \\  _str_result = str_container.map(|s| s)
        \\
        \\  # Chain method calls with static dispatch
        \\  chained = num_container
        \\    .map(|x| x + 1)
        \\    .flat_map(|x| Container.Value(x + 2))
        \\    .get_or(0)
        \\
        \\  # Use transform_twice with let-polymorphism
        \\  double_fn = |x| x + x
        \\  transformed = transform_twice(double_fn, 3)
        \\
        \\  # Final result combining all techniques
        \\  {
        \\    id_results: (id_num, id_str, id_bool),
        \\    processed: processed,
        \\    chained: chained,
        \\    transformed: transformed,
        \\    final: num_result.get_or(0),
        \\  }
        \\}
    ;
    try checkTypesModule(
        source,
        .{ .pass = .{ .def = "main" } },
        "{ chained: Dec, final: Dec, id_results: (Dec, Str, Bool), processed: Dec, transformed: Dec }",
    );
}

// scoped type variables

test "check type - scoped type variables - pass" {
    const source =
        \\main! = |_| {}
        \\
        \\pass : a -> a
        \\pass = |x| {
        \\  inner : a -> a
        \\  inner = |y| y
        \\
        \\  inner(x)
        \\}
    ;
    try checkTypesModule(
        source,
        .{ .pass = .{ .def = "pass" } },
        "a -> a",
    );
}

test "check type - scoped type variables - fail" {
    const source =
        \\main! = |_| {}
        \\
        \\fail : a -> a
        \\fail = |x| {
        \\  g : b -> b
        \\  g = |z| z
        \\
        \\  result : c
        \\  result = g(x)
        \\
        \\  result
        \\}
    ;
    // `c` is not in scope, so the annotation introduces it, and `result` is a
    // value binding, which cannot quantify it.
    try checkTypesModule(
        source,
        .fail,
        "Value Is Not Polymorphic",
    );
}

test "check type - body w/ anno does not leak to references - top level" {
    // First verify Bool basics work
    const source =
        \\Test := [].{}
        \\
        \\x : Bool
        \\x = "Str"
        \\
        \\y : Bool
        \\y = x or True
    ;

    var test_env = try TestEnv.init("Test", source);
    defer test_env.deinit();

    try test_env.assertOneTypeError("Type Mismatch");
    try test_env.assertDefTypeOptions("y", "Bool", .{ .allow_type_errors = true });
}

test "check type - body w/ anno does not leak to references - inline" {
    // Test that when an inline declaration's body has a type error,
    // the annotation type is preserved for references
    const source =
        \\Test := [].{}
        \\
        \\test = {
        \\  x : Bool
        \\  x = "Str"
        \\
        \\  y : Bool
        \\  y = x or True
        \\
        \\  y
        \\}
    ;

    var test_env = try TestEnv.init("Test", source);
    defer test_env.deinit();

    try test_env.assertOneTypeError("Type Mismatch");
    try test_env.assertDefTypeOptions("test", "Bool", .{ .allow_type_errors = true });
}

test "check type - scoped type variables - bigger example 1" {
    const source =
        \\test_scoped : a, b -> a
        \\test_scoped = |a, b| {
        \\  f : a -> a
        \\  f = |z| z
        \\
        \\  # No err because we correctly provide `a` as the arg
        \\  result : a
        \\  result = f(a)
        \\
        \\  # Err because we incorrectly provide `b` as the arg
        \\  _result2 : b
        \\  _result2 = f(b)
        \\
        \\  result
        \\}
    ;
    try checkTypesModule(
        source,
        .fail,
        "Type Mismatch",
    );
}

test "check type - scoped type variables - bigger example 2" {
    const source =
        \\test : val -> val
        \\test = |a| {
        \\  b : other_val -> other_val
        \\  b = |c| {
        \\    d : other_val
        \\    d = c
        \\
        \\    d
        \\  }
        \\
        \\  b(a)
        \\}
    ;
    try checkTypesModule(
        source,
        .{ .pass = .{ .def = "test" } },
        "val -> val",
    );
}

// Associated items referencing each other

test "associated item can reference another associated item from same type" {
    // First verify Bool basics work
    const bool_basics =
        \\Test := [].{}
        \\
        \\x : Bool
        \\x = True
    ;
    try checkTypesModule(bool_basics, .{ .pass = .{ .def = "x" } }, "Bool");

    // Now test calling MyBool.my_not from within an associated item
    const source =
        \\Test := [].{
        \\  MyBool := [MyTrue, MyFalse].{
        \\    my_not : MyBool -> MyBool
        \\    my_not = |b| match b {
        \\      MyTrue => MyFalse
        \\      MyFalse => MyTrue
        \\    }
        \\
        \\    my_eq : MyBool, MyBool -> MyBool
        \\    my_eq = |a, b| match a {
        \\      MyTrue => b
        \\      MyFalse => MyBool.my_not(b)
        \\    }
        \\  }
        \\}
        \\
        \\x = Test.MyBool.my_eq(Test.MyBool.MyTrue, Test.MyBool.MyFalse)
    ;
    try checkTypesModule(source, .{ .pass = .{ .def = "x" } }, "Test.MyBool");
}

test "Bool.not works as builtin associated item" {
    const source =
        \\Test := [].{}
        \\
        \\x = Bool.not(True)
    ;
    try checkTypesModule(source, .{ .pass = .{ .def = "x" } }, "Bool");
}

test "Str.is_empty works as low-level builtin associated item" {
    const source =
        \\Test := [].{}
        \\
        \\x = Str.is_empty("")
    ;
    try checkTypesModule(source, .{ .pass = .{ .def = "x" } }, "Bool");
}

test "List.fold works as builtin associated item" {
    const source =
        \\Test := [].{}
        \\
        \\x = List.fold([1, 2, 3], 0, |acc, item| acc + item)
    ;
    try checkTypesModule(
        source,
        .{ .pass = .{ .def = "x" } },
        "Dec",
    );
}

test "associated item: type annotation followed by body should not create duplicate definition" {
    const source =
        \\Test := [].{
        \\  apply : (a -> b), a -> b
        \\  apply = |fn, x| fn(x)
        \\}
        \\
        \\result = Test.apply(|n| n, 42)
    ;

    var test_env = try TestEnv.init("Test", source);
    defer test_env.deinit();

    // Should have NO errors - the type annotation should be associated with the body
    const can_diagnostics = try test_env.module_env.getDiagnostics();
    defer test_env.gpa.free(can_diagnostics);
    const type_problems = test_env.checker.problems.problems.items;

    try testing.expectEqual(@as(usize, 0), can_diagnostics.len);
    try testing.expectEqual(@as(usize, 0), type_problems.len);

    // Verify the types
    try test_env.assertDefType("Test.apply", "(a -> b), a -> b");
    try test_env.assertDefType("result", "Dec");
}

// TODO: Move this test to can
test "top-level: type annotation followed by body should not create duplicate definition - REGRESSION TEST" {
    // This reproduces the bug seen in test/snapshots/pass/underscore_in_regular_annotations.md
    // and test/snapshots/type_function_simple.md where a type annotation followed by its body
    // creates TWO defs:
    // 1. A def with e-anno-only for the annotation
    // 2. A def with the actual lambda body
    // This causes a DUPLICATE DEFINITION error
    //
    // NOTE: Using EXACT code from the snapshot that shows the bug!
    const source =
        \\app [main!] { pf: platform "platform.roc" }
        \\
        \\apply : (_a -> _b) -> _a -> _b
        \\apply = |fn, x| fn(x)
        \\
        \\main! = |_| {}
    ;

    var test_env = try TestEnv.init("Test", source);
    defer test_env.deinit();

    // Check for canonicalization problems - should be specifically DUPLICATE DEFINITION
    const can_diagnostics = try test_env.module_env.getDiagnostics();
    defer test_env.gpa.free(can_diagnostics);

    var duplicate_def_found = false;
    for (can_diagnostics) |diagnostic| {
        var report = try test_env.module_env.diagnosticToReport(diagnostic, test_env.gpa, test_env.module_env.module_name);
        defer report.deinit();

        if (std.mem.find(u8, report.title, "Duplicate Definition") != null) {
            duplicate_def_found = true;
            break;
        }
    }

    // The bug causes a DUPLICATE DEFINITION error - this test should FAIL when bug is present
    if (duplicate_def_found) {
        return error.TestUnexpectedResult;
    }
}

// recursive errors //

test "check type - recursive type - infinite" {
    const source =
        \\func = |a| func([a])
    ;
    try checkTypesModule(source, .fail_with,
        \\**Infinite Type**
        \\I am inferring a weird self-referential type.
        \\```roc
        \\func = |a| func([a])
        \\```
        \\^^^^
        \\
        \\Here is my best effort at writing down the type. You will see `<RecursiveType>` for parts of the type that repeat infinitely.
        \\
        \\    List(<RecursiveType>)
        \\
        \\
        \\
    );
}

test "check type - recursive type - recursive alias" {
    const source =
        \\LinkedList(a) : [Nil, Cons(a, LinkedList(a))]
    ;
    try checkTypesModule(source, .fail_with,
        \\**Recursive Alias**
        \\The type alias _LinkedList_ references itself, which is not allowed.
        \\```roc
        \\LinkedList(a) : [Nil, Cons(a, LinkedList(a))]
        \\```
        \\                              ^^^^^^^^^^^^^
        \\
        \\Type aliases cannot be recursive. If you need a recursive type, use a nominal type `:=` instead of an alias `:`.
        \\
        \\
    );
}

test "check type - recursive type - anonymous recursion" {
    const source =
        \\len = |linked_list|
        \\  match linked_list {
        \\    Cons(_a, rest) => 1 + len(rest)
        \\    Nil => 0.U8
        \\  }
    ;
    try checkTypesModule(source, .fail_with,
        \\**Anonymous Recursion**
        \\I am inferring a recursive type that has no name somewhere in `len`.
        \\```roc
        \\len = |linked_list|
        \\```
        \\^^^
        \\
        \\Here is the type I'm inferring. You will see `<RecursiveType>` for parts of the type that repeat.
        \\
        \\    [Cons(_a, <RecursiveType>), Nil]
        \\
        \\**Hint:** Recursive types are only allowed through nominal types. If you need a recursive data structure, define a nominal type using `:=`.
        \\
        \\
    );
}

test "check type - local binding anonymous recursion is rejected even when hidden from enclosing def" {
    const source =
        \\outer = {
        \\  bad = |linked_list|
        \\    match linked_list {
        \\      Cons(_a, rest) => 1 + bad(rest)
        \\      Nil => 0.U8
        \\    }
        \\
        \\  0.U8
        \\}
    ;
    try checkTypesModule(source, .fail, "Anonymous Recursion");
}

// equirecursive static dispatch //

test "check type - equirecursive static dispatch" {
    // Tests that method dispatch works with numeric literals
    // The expression (|x| x.plus(5))(7) should type-check successfully.
    // Both 5 and 7 are from_numeral flex vars that default to Dec,
    // and Dec.plus : Dec, Dec -> Dec, so the result is Dec.
    const source = "(|x| x.plus(5))(7)";

    try checkTypesExpr(
        source,
        .pass,
        "Dec",
    );
}

test "check type - equirecursive static dispatch with type annotation" {
    // This tests the exact pattern from the example (|x| x.plus(b))(a)
    // but with explicit type annotations.
    // This demonstrates that the RecursionVar infrastructure works correctly
    // with the same constraint structure as the motivating example.
    const source =
        \\fn : a, b -> ret where [
        \\    a.plus : a, b -> ret,
        \\    a.is_eq : a, a -> Bool,
        \\    b.is_eq : b, b -> Bool
        \\]
        \\fn = |a, b| (|x| x.plus(b))(a)
    ;

    // The annotated type should match the inferred type
    try checkTypesModule(
        source,
        .{ .pass = .{ .def = "fn" } },
        \\a, b -> ret
        \\  where [a.is_eq : a, a -> Bool
        \\     , a.plus : a, b -> ret
        \\     , b.is_eq : b, b -> Bool]
        ,
    );
}

test "check type - static dispatch nested decoder error rows type-check" {
    // repro for https://github.com/roc-lang/roc/issues/9893
    const source =
        \\generate_u8 : RandomDecoder, List(U8) -> (Try(U8, [TooShort]), List(U8))
        \\generate_u8 = |_, bytes| (Err(TooShort), bytes)
        \\
        \\generate_list : RandomDecoder, List(U8), (List(U8), RandomDecoder -> (Try(elem, err), List(U8))) -> (Try(List(elem), [TooShort, ..err]), List(U8))
        \\generate_list = |_, bytes, elem_decoder| {
        \\    (result, rest) = elem_decoder(bytes, random_decoder)
        \\    match result {
        \\        Ok(value) => (Ok([value]), rest),
        \\        Err(err) => (Err(err), rest)
        \\    }
        \\}
        \\
        \\RandomDecoder := {}.{
        \\    decode_u8 = generate_u8
        \\    decode_list = generate_list
        \\}
        \\
        \\random_decoder = RandomDecoder.({})
        \\
        \\RandomState := List(U8)
        \\
        \\random_value : RandomState -> (a, RandomState) where [a.decode : (List(U8)), RandomDecoder -> (Try(a, err), List(U8))]
        \\random_value = |RandomState.(bytes)| {
        \\    Val : a
        \\    (_, rest) = Val.decode(bytes, random_decoder)
        \\    (Val, RandomState.(rest))
        \\}
        \\
        \\Pair(a, b) := (a, b).{
        \\    decode: (List(U8)), RandomDecoder -> (Try(Pair(a, b), err), List(U8)) where [
        \\        a.decode : (List(U8)), RandomDecoder -> (Try(a, err), List(U8)),
        \\        b.decode : (List(U8)), RandomDecoder -> (Try(b, err), List(U8)),
        \\    ]
        \\    decode = |bytes, format| {
        \\        ValA : a
        \\        ValB : b
        \\        (_, bytes_a) = ValA.decode(bytes, format)
        \\        (_, bytes_b) = ValB.decode(bytes_a, format)
        \\        (Err(TooShort), bytes_b)
        \\    }
        \\}
        \\
        \\expect {
        \\    state = RandomState.([])
        \\    x : (Pair(List(Pair(U8, U8)), List(Pair(U8, U8))), RandomState)
        \\    x = random_value(state)
        \\    match x {
        \\        _ => True
        \\    }
        \\}
    ;

    var test_env = try TestEnv.init("Test", source);
    defer test_env.deinit();

    try test_env.assertFirstTypeError("Type Mismatch");
}

test "check type - static dispatch method type mismatch - REGRESSION TEST" {
    // This test verifies that when a method is called with mismatched types,
    // we get a TYPE MISMATCH error. This is a regression test for the diagnostic
    // output when static dispatch method arguments don't match.
    //
    // The scenario: a function requires is_eq on type `a`, but we call it
    // with two different types (number and string), causing a type mismatch.
    const source =
        \\fn : a, a -> Bool where [a.is_eq : a, a -> Bool]
        \\fn = |x, y| x.is_eq(y)
        \\
        \\a : U64
        \\a = 1
        \\b : U64
        \\b = 2
        \\c : U64
        \\c = 3
        \\d : U64
        \\d = 4
        \\
        \\result = fn(a, b) == fn(c, d)
    ;

    // This should pass - both calls use the same types
    try checkTypesModule(source, .{ .pass = .last_def }, "Bool");
}

// --- Bool diagnostic tests ---
// These tests verify type-checking of Bool expressions from failing REPL snapshots.
// If all pass, the Bool inversion bug is in LIR lowering or codegen, not type-checking.

test "check type - bool diagnostic - Bool.not(True)" {
    try checkTypesExpr("Bool.not(True)", .pass, "Bool");
}

test "check type - bool diagnostic - Bool.not(False)" {
    try checkTypesExpr("Bool.not(False)", .pass, "Bool");
}

test "check type - bool diagnostic - Bool.True and Bool.False" {
    try checkTypesExpr("Bool.True and Bool.False", .pass, "Bool");
}

test "check type - bool diagnostic - !Bool.True or !Bool.True" {
    const source =
        \\x = !Bool.True or !Bool.True
    ;
    try checkTypesModule(source, .{ .pass = .last_def }, "Bool");
}

// --- Nominal Bool vs structural tag union tests ---
// CRITICAL DISTINCTION: In Roc, bare tags like `True` and `False` are structural tag unions,
// NOT Bool primitives. They only become nominal `Bool` when unified with a Bool annotation
// or a qualified reference like `Bool.True`. This is by design.
// See also: corresponding lowering coverage in eval/backend integration tests.

test "check type - structural tag - bare True is open tag union" {
    const source =
        \\x = True
    ;
    try checkTypesModule(source, .{ .pass = .last_def }, "[True]");
}

test "check type - structural tag - bare False is open tag union" {
    const source =
        \\x = False
    ;
    try checkTypesModule(source, .{ .pass = .last_def }, "[False]");
}

test "check type - structural tag - if True True else False is open tag union" {
    const source =
        \\x = if True True else False
    ;
    try checkTypesModule(source, .{ .pass = .last_def }, "[False, True]");
}

// helpers - module //

const ModuleExpectation = union(enum) {
    pass: DefExpectation,
    /// Pass type checking, but expect warning-severity problems—and ONLY
    /// warnings—whose titles must match exactly, in order. Plain `pass` fails
    /// on ANY problem, warnings included, so warning-producing programs must
    /// declare their warnings explicitly here.
    pass_with_warnings: PassWithWarnings,
    fail,
    fail_first, // Allows multiple errors, checks first error title
    fail_with,
    /// Expect exactly these problems (errors AND warnings), in order, each
    /// matching its full rendered message.
    fail_with_all: []const []const u8,
};

const PassWithWarnings = struct {
    def: DefExpectation,
    warnings: []const []const u8,
};

const DefExpectation = union(enum) {
    last_def,
    def: []const u8,
};

const TypeCheckingIntegrationError = TestEnv.TestEnvError || error{
    TestUnexpectedResult,
};

fn expectReadUninitializedVarDiagnostics(test_env: *TestEnv, expected_count: usize) TypeCheckingIntegrationError!void {
    try testing.expect(!test_env.parse_ast.hasErrors());

    const diagnostics = try test_env.module_env.getDiagnostics();
    defer test_env.gpa.free(diagnostics);

    try testing.expectEqual(expected_count, diagnostics.len);

    for (diagnostics) |diagnostic| {
        if (diagnostic != .read_uninitialized_var) return error.TestUnexpectedResult;

        var report = try test_env.module_env.diagnosticToReport(diagnostic, test_env.gpa, test_env.module_env.module_name);
        defer report.deinit();

        try testing.expectEqualStrings("Reading Uninitialized Var", report.title);
    }
}

/// A unified helper to run the full pipeline: parse, canonicalize, and type-check source code.
///
/// Behavior depends on the expectation:
/// Pass: Asserts whole module type checks, and assert the specified def matches the expected type string
/// Fail: Asserts that there is exactly 1 type error in the module and it's title matches the expected string
fn checkTypesModule(
    comptime source_expr: []const u8,
    comptime expectation: ModuleExpectation,
    comptime expected: []const u8,
) TypeCheckingIntegrationError!void {
    var test_env = try TestEnv.init("Test", source_expr);
    defer test_env.deinit();

    switch (expectation) {
        .pass => |def_expectation| {
            switch (def_expectation) {
                .last_def => {
                    return test_env.assertLastDefType(expected);
                },
                .def => |def_name| {
                    return test_env.assertDefType(def_name, expected);
                },
            }
        },
        .pass_with_warnings => |pass_expectation| {
            switch (pass_expectation.def) {
                .last_def => {
                    return test_env.assertLastDefTypeWithWarnings(expected, pass_expectation.warnings);
                },
                .def => {
                    // Not needed yet; add when a warning test targets a named def.
                    return error.TestUnexpectedResult;
                },
            }
        },
        .fail => {
            return test_env.assertOneTypeError(expected);
        },
        .fail_with => {
            return test_env.assertOneTypeErrorMsg(expected);
        },
        .fail_with_all => |expected_msgs| {
            return test_env.assertTypeErrorMsgs(expected_msgs);
        },
        .fail_first => {
            return test_env.assertFirstTypeError(expected);
        },
    }
}

const DefAndExpectation = struct {
    def: []const u8,
    expected: []const u8,
};

fn checkTypesModuleDefs(
    comptime source_expr: []const u8,
    comptime expectations: []const DefAndExpectation,
) TestEnv.TestEnvError!void {
    var test_env = try TestEnv.init("Test", source_expr);
    defer test_env.deinit();

    inline for (expectations) |expectation| {
        try test_env.assertDefType(expectation.def, expectation.expected);
    }
}

// helpers - expr //

const ExprExpectation = union(enum) {
    pass,
    fail,
    fail_with,
    fail_first, // Allows multiple errors, checks first error title
};

/// A unified helper to run the full pipeline: parse, canonicalize, and type-check source code.
///
/// Behavior depends on the expectation:
/// Pass: Asserts expr type checks, and asserts that the expr's type match the expected type string
/// Fail: Asserts that there is exactly 1 type error and it's title matches the expected string
fn checkTypesExpr(
    comptime source_expr: []const u8,
    comptime expectation: ExprExpectation,
    comptime expected: []const u8,
) TestEnv.TestEnvError!void {
    var test_env = try TestEnv.initExpr("Test", source_expr);
    defer test_env.deinit();

    switch (expectation) {
        .pass => {
            return test_env.assertLastDefType(expected);
        },
        .fail => {
            return test_env.assertOneTypeError(expected);
        },
        .fail_with => {
            return test_env.assertOneTypeErrorMsg(expected);
        },
        .fail_first => {
            return test_env.assertFirstTypeError(expected);
        },
    }

    return test_env.assertLastDefType(expected);
}

// effectful function type annotation parsing //

test "check type - effectful zero-arg function annotation" {
    // This test verifies that () => {} is parsed as a zero-arg effectful function,
    // NOT as a function taking a unit tuple argument.
    // The bug was that () => {} was being parsed as (()) => {} - a function taking
    // one empty-tuple argument instead of zero arguments.
    const source =
        \\foo : (() => {})
        \\foo = || {}
    ;
    // Expected: zero-arg effectful function returning empty record
    // If the parser bug exists, this would fail with TYPE MISMATCH because:
    // - annotation parses as: (()) => {} (one empty-tuple arg)
    // - lambda infers as: () -> {} (zero args, pure)
    try checkTypesModule(source, .{ .pass = .last_def }, "() => {}");
}

test "check type - pure zero-arg function annotation" {
    // This test verifies that () -> {} is parsed as a zero-arg pure function,
    // NOT as a function taking a unit tuple argument.
    const source =
        \\foo : (() -> {})
        \\foo = || {}
    ;
    // Expected: zero-arg pure function returning empty record
    try checkTypesModule(source, .{ .pass = .last_def }, "() -> {}");
}

test "qualified imports don't produce MODULE NOT FOUND during canonicalization" {
    // Qualified imports (e.g., "json.Json") are cross-package imports that are
    // resolved by the workspace resolver, not during canonicalization.
    // They should NOT produce MODULE NOT FOUND errors during canonicalization.
    //
    // Source from test/snapshots/can_import_comprehensive.md
    const source =
        \\import json.Json
        \\import http.Client as Http exposing [get, post]
        \\import utils.String as Str
        \\
        \\main = {
        \\    client = Http.get
        \\    parser = Json.utf8
        \\    helper = Str.trim
        \\
        \\    # Test direct module access
        \\    result1 = Json.parse
        \\
        \\    # Test aliased module access
        \\    result2 = Http.post
        \\
        \\    # Test exposed items (should work without module prefix)
        \\    result3 = get
        \\    result4 = post
        \\
        \\    # Test multiple qualified access
        \\    combined = Str.concat(
        \\        client,
        \\        parser,
        \\        helper,
        \\        result1,
        \\        result2,
        \\        result3,
        \\        result4,
        \\        combined,
        \\    )
        \\}
    ;

    const module_not_found_count = try TestEnv.countModuleNotFoundDiagnosticsAfterCanonicalization("Test", source);

    // Qualified imports (json.Json, http.Client, utils.String) should NOT produce
    // MODULE NOT FOUND errors - they're handled by the workspace resolver
    try testing.expectEqual(@as(usize, 0), module_not_found_count);
}

// Try with match and error propagation //

test "check type - composed body preserves shared tagged callback errors" {
    const source =
        \\find = |query| {
        \\    value = query({})?
        \\    if value == 0 { Err(NotFound) } else { Ok(value) }
        \\}
        \\transaction = |query| {
        \\    _ = find(query) ? Wrapped
        \\    find(query)
        \\}
        \\success = transaction(|_| Ok(1.U64))
        \\failure = transaction(|_| Err(QueryFailed("owned callback error")))
    ;
    var test_env = try TestEnv.init("Test", source);
    defer test_env.deinit();
    try test_env.assertNoErrors();
}

test "check type - wrapped try overlap reports the conflicting tag at the value in either source order" {
    // The callback's `PersistFailed(Foo)` meets `run`'s own `PersistFailed`
    // wrapper in `use`'s type, which is where the conflict is reported.
    for ([_][]const u8{
        \\run = |save| {
        \\    _ = save({})?
        \\    _ = save({}) ? PersistFailed
        \\    Ok({})
        \\}
        \\use = run(|_| Err(PersistFailed(Foo)))
        ,
        \\run = |save| {
        \\    _ = save({}) ? PersistFailed
        \\    _ = save({})?
        \\    Ok({})
        \\}
        \\use = run(|_| Err(PersistFailed(Foo)))
        ,
    }) |source| {
        var test_env = try TestEnv.init("Test", source);
        defer test_env.deinit();
        try test_env.assertOneTypeErrorHighlightsWithin("Conflicting Tag", .{
            .line = 6,
            .start_column = 1,
            .end_column = 4,
        });
    }
}

test "check type - issue 11470 rejects wrapper overlap after instantiation" {
    const source =
        \\find = |query| {
        \\    value = query({})?
        \\    if value == 0 { Err(NotFound) } else { Ok(value) }
        \\}
        \\show = |query| {
        \\    first = find(query)?
        \\    second = find(query) ? Wrapped
        \\    Ok(first + second)
        \\}
        \\use = show(|_| Err(Wrapped(NotFound)))
    ;
    try checkTypesModule(source, .fail_first, "Conflicting Tag");
}

test "check type - issue 11470 rejects incompatible shared tag payloads" {
    const source =
        \\first = || Err(Conflict(1.U64))
        \\second = || Err(Conflict("different"))
        \\use = || {
        \\    _ = first()?
        \\    _ = second()?
        \\    Ok({})
        \\}
    ;
    try checkTypesModule(source, .fail_first, "Type Mismatch");
}

test "check type - issue 11470 rejects annotation omits wrapper" {
    const source =
        \\show : (Str -> Try(U64, [NotFound])) -> Try(U64, [NotFound])
        \\show = |query| {
        \\    first = query("first")?
        \\    second = query("second") ? Wrapped
        \\    Ok(first + second)
        \\}
    ;
    try checkTypesModule(source, .fail_first, "Type Mismatch");
}

test "check type - try return with match and error propagation should type-check" {
    // This tests that a function returning Try(Str, _) with a wildcard error type
    // should accept both error propagation (?) and explicit Err tags in match branches.
    // The wildcard _ in the return type annotation should unify with any error type.
    const source =
        \\get_greeting : {} -> Try(Str, _)
        \\get_greeting = |{}| {
        \\    match 0 {
        \\        0 => Try.Ok(List.first(["hello"])?),
        \\        _ => Err(Impossible)
        \\    }
        \\}
    ;
    // Passes with a combined error type (open tag union). The scrutinee literal
    // `0` is unreachable from the annotated signature `{} -> Try(Str, _)` and is
    // boundary-defaulted to Dec—but SILENTLY: its dispatch constraints touch
    // nothing signature-reachable, so the def's interface is identical either
    // way and no LITERAL DEFAULTED warning is emitted.
    try checkTypesModule(source, .{ .pass_with_warnings = .{
        .def = .last_def,
        .warnings = &.{"Unconditional Condition"},
    } }, "{} -> Try(Str, [Impossible, ListWasEmpty])");
}

test "check type - try operator on method call should apply to whole expression (#8646)" {
    // Regression test for https://github.com/roc-lang/roc/issues/8646
    // The `?` suffix on `strings.first()` should apply to the entire method call expression,
    // not just to the callee fragment. Previously, the parser was attaching
    // `?` to `first()` before creating the method_call node, causing a type mismatch error
    // that expected `{ unknown: _field }`.
    const source =
        \\question_fail : List(Str) -> Try(Str, _)
        \\question_fail = |strings| {
        \\    first_str = strings.first()?
        \\    Ok(first_str)
        \\}
    ;
    try checkTypesModule(source, .{ .pass = .last_def }, "List(Str) -> Try(Str, [ListWasEmpty])");
}

test "check type - polarity - try flows error row between open output rows" {
    // Under polarity, every error row in an output position is implicitly
    // open at the call, so `?` flows `inner`'s errors into `outer`'s row
    // through ordinary unification. (Before polarity this was a type error—issue
    // #9798—because `inner`'s written row was closed; that closed
    // spelling no longer exists in output positions.)
    const source =
        \\inner : {} -> Try({}, [InnerErr])
        \\inner = |{}| Err(InnerErr)
        \\
        \\outer : {} -> Try({}, [InnerErr, OuterErr])
        \\outer = |{}| {
        \\    inner({})?
        \\    Err(OuterErr)
        \\}
    ;
    try checkTypesModule(source, .{ .pass = .{ .def = "outer" } }, "{} -> Try({}, [InnerErr, OuterErr])");
}

test "check type - polarity - try may not flow an unlisted error into the annotated row" {
    // The enclosing annotation still bounds `outer`: an error `?` re-raises
    // must be listed.
    const source =
        \\inner : {} -> Try({}, [InnerErr])
        \\inner = |{}| Err(InnerErr)
        \\
        \\outer : {} -> Try({}, [OuterErr])
        \\outer = |{}| {
        \\    inner({})?
        \\    Err(OuterErr)
        \\}
    ;
    try checkTypesModule(source, .fail_with,
        \\**Type Mismatch**
        \\This expression produces the tag `InnerErr` but the annotated tag union does not list it.
        \\```roc
        \\    inner({})?
        \\```
        \\    ^^^^^^^^^^
        \\
        \\It has the type:
        \\
        \\    Try({}, [InnerErr])
        \\
        \\But the annotation says it should be:
        \\
        \\    Try({}, [OuterErr])
        \\
        \\A tag union in an output position is open for the callers of this definition, which may use the result at a wider union, but the annotation still bounds the definition itself: it may only produce the tags the annotation lists.
        \\
        \\
    );
}

test "check type - polarity - a callback's closed error row is included in the composed result" {
    // The callback result is an input of `run`, so its row is closed. The `?`
    // contributes that row's tags to `run`'s composed result without relating
    // the closed tail to it (design.md "Row Subsumption"), so the result also
    // holds `NotAFunction`, and the callback's own row stays closed.
    const source =
        \\run : ({} -> Try(I64, [WrongArity])) -> Try(I64, _)
        \\run = |fn| {
        \\    n = fn({})?
        \\    if n > 0 Ok(n) else Err(NotAFunction)
        \\}
    ;
    var test_env = try TestEnv.init("Test", source);
    defer test_env.deinit();
    try test_env.assertNoErrors();
    try test_env.assertDefType("run", "({} -> Try(I64, [WrongArity])) -> Try(I64, [NotAFunction, WrongArity])");
}

// record extension in type annotations //

test "check type - record extension - basic open record annotation" {
    // Test that a function accepting { name: Str, ..others } can take records with extra fields
    const source =
        \\getName : { name: Str, ..others } -> Str
        \\getName = |record| record.name
    ;
    try checkTypesModule(source, .{ .pass = .last_def }, "{ name: Str, ..others } -> Str");
}

test "check type - record extension - closed record satisfies open record" {
    // A closed record { name: Str, age: I64 } should satisfy { name: Str, ..others }
    const source =
        \\getName : { name: Str, ..others } -> Str
        \\getName = |record| record.name
        \\
        \\result = getName({ name: "Alice", age: 30 })
    ;
    try checkTypesModule(source, .{ .pass = .last_def }, "Str");
}

test "check type - record extension - multiple fields with extension" {
    // Test with multiple required fields and an extension
    const source =
        \\getFullName : { first: Str, last: Str, ..others } -> Str
        \\getFullName = |record| Str.concat(Str.concat(record.first, " "), record.last)
    ;
    try checkTypesModule(source, .{ .pass = .last_def }, "{ first: Str, last: Str, ..others } -> Str");
}

test "check type - record extension - nested records with extension" {
    // Test record extension with nested record types
    const source =
        \\getPersonName : { person: { name: Str, ..inner }, ..outer } -> Str
        \\getPersonName = |record| record.person.name
    ;
    try checkTypesModule(source, .{ .pass = .last_def }, "{ person: { name: Str, ..inner }, ..outer } -> Str");
}

test "check type - record extension - empty record with extension" {
    // An empty record with extension means "any record"
    const source =
        \\takeAnyRecord : { ..others } -> Str
        \\takeAnyRecord = |_record| "got a record"
    ;
    try checkTypesModule(source, .{ .pass = .last_def }, "{ ..others } -> Str");
}

test "check type - record extension - named flex ext from instantiation" {
    // When a function with a named extension annotation (..others) is aliased
    // by another def, rigid vars become flex vars with names during instantiation.
    // Verify the extension prints correctly after fields (no trailing comma).
    const source =
        \\use_record : { name: Str, ..others } -> Str
        \\use_record = |record| record.name
        \\
        \\bar = use_record
    ;
    try checkTypesModule(source, .{ .pass = .{ .def = "bar" } }, "{ name: Str, .._others } -> Str");
}

test "check type - record extension - mismatch should fail" {
    // Test that a record missing a required field should fail
    const source =
        \\getName : { name: Str, ..others } -> Str
        \\getName = |record| record.name
        \\
        \\result = getName({ age: 30 })
    ;
    try checkTypesModule(source, .fail, "Type Mismatch");
}

test "check type - record ext - arg inferred as open" {
    const source =
        \\main! = |_args| {
        \\    rec = create_record()
        \\    use_record(rec)
        \\}
        \\create_record = || {
        \\    foo_val : Str
        \\    foo_val = "bar"
        \\    {foo: foo_val}
        \\}
        \\use_record = |rec| {
        \\    Str.is_empty(rec.blah)
        \\}
    ;
    // The `Str` annotation on `foo_val` pins `create_record`'s return to the
    // concrete `{ foo: Str }`, so the zero-arg thunk is no longer polymorphic
    // (thunks are allowed to generalize, but here nothing is left open). Only the
    // argument mismatch—`rec` lacks the `blah` field `use_record` needs—fires.
    try checkTypesModule(source, .{ .fail_with_all = &.{
        \\**Type Mismatch**
        \\The first argument being passed to this function has the wrong type.
        \\```roc
        \\    use_record(rec)
        \\```
        \\               ^^^
        \\
        \\This argument has the type:
        \\
        \\    { foo: Str }
        \\
        \\But `use_record` needs the first argument to be:
        \\
        \\    { blah: Str, .. }
        \\
        \\**Hint:** This record is missing the field: `blah`
        \\
        \\
    } }, "");
}

// List method syntax tests

test "check type - List.get method syntax" {
    // Check what type is inferred for [1].get(0) (this works at runtime)
    const source =
        \\result = [1].get(0)
    ;
    try checkTypesModule(
        source,
        .{ .pass = .last_def },
        "Try(Dec, [OutOfBounds])",
    );
}

// Nested error type annotation tests

test "check type - nested error should use annotation type" {
    // Test that when an expression has a nested error (not at the root level),
    // the pattern still gets the annotation type, not an error type.
    //
    // For example: if annotation is Try(Try(I64, Str), Bool) and expression is
    // Ok(Err("oops")), the pattern should get the full annotation type even though
    // the nested Err would normally need type information from the annotation.
    //
    // This tests the fix for the TODO at Check.zig lines 1530-1534.
    const source =
        \\nested_err : Try(Try(I64, Str), Bool)
        \\nested_err = Ok(Err("oops"))
    ;
    // Expected: the pattern should have the annotation type
    try checkTypesModule(source, .{ .pass = .last_def }, "Try(Try(I64, Str), Bool)");
}

test "check type - deeply nested error should use annotation type" {
    // Test that errors deeply nested within a structure still get annotation type
    const source =
        \\deep_err : Try(Try(Try(I64, Str), Bool), U8)
        \\deep_err = Ok(Ok(Err("deep error")))
    ;
    try checkTypesModule(source, .{ .pass = .last_def }, "Try(Try(Try(I64, Str), Bool), U8)");
}

test "check type - nested error in function return should use annotation" {
    // Test that nested errors in function return values work correctly
    const source =
        \\get_nested : {} -> Try(Try(I64, Str), Bool)
        \\get_nested = |{}| Ok(Err("inner error"))
    ;
    try checkTypesModule(source, .{ .pass = .last_def }, "{} -> Try(Try(I64, Str), Bool)");
}

// List.first method syntax tests - REGRESSION TEST for cycle detection bug

test "check type - List.first method syntax should not create cyclic types" {
    // Method syntax must infer the same non-cyclic type as List.first([1]).
    const source =
        \\result = [1].first()
    ;
    // Expected: Try(Dec, [ListWasEmpty]) after from_numeral resolution
    try checkTypesModule(
        source,
        .{ .pass = .last_def },
        "Try(Dec, [ListWasEmpty])",
    );
}

test "check type - lambda capturing top-level constant with plus - mono_pure_lambda case" {
    // This test verifies the type inference for the mono_pure_lambda snapshot.
    // The result of add_one(5) should be a numeric type with from_numeral and plus constraints,
    // NOT Bool.
    const source =
        \\one = 1
        \\add_one = |x| x + one
        \\result = add_one(5)
    ;
    // Expected: result should have numeric type resolved to Dec
    try checkTypesModule(
        source,
        .{ .pass = .{ .def = "result" } },
        "Dec",
    );
}

test "check type - simple function call should have return type" {
    // Simpler test: directly call a lambda to verify the call expression gets the right type
    const source =
        \\add_one = |x| x + 1
        \\result = add_one(5)
    ;
    // Both add_one and result should have numeric types resolved to Dec
    try checkTypesModule(
        source,
        .{ .pass = .{ .def = "result" } },
        "Dec",
    );
}

// Lots of inferred constraints

test "check type - range inferred" {
    const source =
        \\range = |var $current, end| {
        \\  if end < $current {
        \\    return []
        \\  }
        \\
        \\  var $answer = List.with_capacity(((end - $current) + 1).to_u64())
        \\  while $current <= end {
        \\    $answer = $answer.append($current)
        \\    $current = $current + 1
        \\  }
        \\  $answer
        \\}
    ;
    // The literal `1` has the bounds' type and must remain overloaded in this
    // generalized helper. Builtin integer range methods reuse this shape for
    // U8, I8, I16, etc.; defaulting it once at the template level would make
    // later instantiations invalid.
    try checkTypesModule(
        source,
        .{ .pass = .last_def },
        \\a, a -> List(a)
        \\  where [
        \\    a.from_numeral : Numeral -> Try(a, [InvalidNumeral(Str)]),
        \\    a.is_lt : a, a -> Bool,
        \\    a.is_lte : a, a -> Bool,
        \\    a.minus : a, a -> a,
        \\    a.plus : a, a -> a,
        \\    a.to_u64 : a -> U64,
        \\  ]
        ,
    );
}

test "check type - issue8934 recursive nominal type unification" {
    // Regression test for https://github.com/roc-lang/roc/issues/8934
    // The bug was that the compiler would stack overflow when type-checking
    // recursive nominal types with nested recursive calls, like:
    //   Node(a) := [One(a), Many(List(Node(a)))]
    //   flatten_aux(rest, flatten_aux(e, acc))
    //
    // The root cause was that unifyNominalType didn't do an early merge before
    // unifying type arguments, causing infinite recursion when the nominal type
    // referenced itself through the tag union backing type.
    const source =
        \\main! = |_| {}
        \\
        \\Node(a) := [One(a), Many(List(Node(a)))]
        \\
        \\flatten : List(Node(a)) -> List(a)
        \\flatten = |input| {
        \\  flatten_aux = |l, acc| {
        \\    match l {
        \\      [] => acc
        \\      [Node.One(e), .. as rest] => flatten_aux(rest, List.append(acc, e))
        \\      [Node.Many(e), .. as rest] => flatten_aux(rest, flatten_aux(e, acc))
        \\    }
        \\  }
        \\  flatten_aux(input, [])
        \\}
    ;
    // The key thing is that the compiler should NOT crash with stack overflow.
    // It should successfully type-check the file.
    try checkTypesModule(source, .{ .pass = .{ .def = "flatten" } }, "List(Node(a)) -> List(a)");
}

test "check type - nested same-module mutually recursive nominal types" {
    const source =
        \\main! = |_| {}
        \\
        \\Tree := [Leaf, Branch(Tree.Forest)].{
        \\    Forest := [Empty, More(Tree, Forest)]
        \\}
        \\
        \\mk : {} -> Tree
        \\mk = |_| Tree.Branch(Tree.Forest.More(Tree.Leaf, Tree.Forest.Empty))
    ;

    try checkTypesModule(source, .{ .pass = .{ .def = "mk" } }, "{} -> Tree");
}

test "check type - bare numeric literal does not lift into a primitive-backed nominal" {
    // A literal does NOT implicitly become a nominal value. `Distance` declares no
    // `from_numeral`, so a bare `0` is rejected; use explicit `Distance.(0)` (see
    // "explicit value-backed nominal construction") or declare a `from_numeral`.
    const source =
        \\main! = |_| {}
        \\
        \\Distance := U64
        \\
        \\d : Distance
        \\d = 0
    ;
    try checkTypesModule(source, .fail, "Type Mismatch");
}

test "check type - bare string literal does not lift into a primitive-backed nominal" {
    const source =
        \\main! = |_| {}
        \\
        \\Token := Str
        \\
        \\token : Token
        \\token = "abc"
    ;
    try checkTypesModule(source, .fail, "Type Mismatch");
}

test "check type - bare numeric literal does not lift through a nominal chain" {
    const source =
        \\main! = |_| {}
        \\
        \\Inner := U64
        \\Outer := Inner
        \\
        \\x : Outer
        \\x = 0
    ;
    try checkTypesModule(source, .fail, "Type Mismatch");
}

test "check type - constructed nominal does not inherit backing methods" {
    // `d` is a real Distance, built explicitly. `+` requires Distance to provide
    // `add`, which it does not: newtypes do not inherit their backing's methods.
    // This is a MISSING METHOD error, distinct from the literal-coercion rejection.
    const source =
        \\main! = |_| {}
        \\
        \\Distance := U64
        \\
        \\d : Distance
        \\d = Distance.(0)
        \\
        \\total = d + d
    ;
    try checkTypesModule(source, .fail, "Missing Method");
}

test "check type - custom from_numeral wins over builtin-backing validation" {
    // `Tiny` is U8-backed but defines its OWN `from_numeral` that accepts any
    // numeral (it ignores the value and yields Tiny.(0)). The literal `300` does
    // NOT fit U8, so if the builtin-backing walk shadowed the custom method we'd
    // get an InvalidNumeral error. The custom `from_numeral` must take precedence,
    // so this should type-check cleanly.
    const source =
        \\main! = |_| {}
        \\
        \\Tiny := U8.{
        \\    from_numeral : Numeral -> Try(Tiny, [InvalidNumeral(Str)])
        \\    from_numeral = |_| Ok(Tiny.(0))
        \\}
        \\
        \\t : Tiny
        \\t = 300
    ;
    try checkTypesModule(source, .{ .pass = .last_def }, "Tiny");
}

test "check type - explicit value-backed nominal construction" {
    const source =
        \\main! = |_| {}
        \\
        \\Distance := U64
        \\
        \\toDistance : U64 -> Distance
        \\toDistance = |n| Distance.(n)
    ;
    try checkTypesModule(source, .{ .pass = .last_def }, "U64 -> Distance");
}

test "check type - bare value does not lift into nominal" {
    const source =
        \\main! = |_| {}
        \\
        \\Distance := U64
        \\
        \\toDistance : U64 -> Distance
        \\toDistance = |n| n
    ;
    try checkTypesModule(source, .fail, "Type Mismatch");
}

test "check type - explicit construction backing mismatch" {
    const source =
        \\main! = |_| {}
        \\
        \\Distance := U64
        \\
        \\d : Distance
        \\d = Distance.("x")
    ;
    try checkTypesModule(source, .fail, "Type Mismatch");
}

test "check type - opaque nominal construction in defining module" {
    const source =
        \\main! = |_| {}
        \\
        \\Secret :: U64
        \\
        \\s : Secret
        \\s = Secret.(7)
    ;
    try checkTypesModule(source, .{ .pass = .last_def }, "Secret");
}

test "check type - nominal destructure pattern in match binds the backing value" {
    const source =
        \\main! = |_| {}
        \\
        \\Distance := U64
        \\
        \\unwrap : Distance -> U64
        \\unwrap = |d| match d {
        \\    Distance.(n) => n
        \\}
    ;
    try checkTypesModule(source, .{ .pass = .last_def }, "Distance -> U64");
}

test "check type - nominal destructure pattern in lambda arg binds the backing value" {
    const source =
        \\main! = |_| {}
        \\
        \\Distance := U64
        \\
        \\unwrap : Distance -> U64
        \\unwrap = |Distance.(n)| n
    ;
    try checkTypesModule(source, .{ .pass = .last_def }, "Distance -> U64");
}

test "check type - nominal record destructure syntax works in every pattern position" {
    const source =
        \\main! = |_| {}
        \\
        \\Point := { x : U64, y : U64 }
        \\
        \\sum_arg : Point -> U64
        \\sum_arg = |Point.{ x, y }| x + y
        \\
        \\sum_let : Point -> U64
        \\sum_let = |point| {
        \\    Point.{ x, y } = point
        \\    x + y
        \\}
        \\
        \\sum_match : Point -> U64
        \\sum_match = |point| match point {
        \\    Point.{ x, y } => x + y
        \\}
    ;
    try checkTypesModule(source, .{ .pass = .last_def }, "Point -> U64");
}

// LITERAL COERCION + STRUCTURAL LIFTING INTO NOMINALS (executable spec)
//
// Two DIFFERENT operations, deliberately kept separate:
//
//  - STRUCTURAL values (records/tags) LIFT into a matching nominal by
//    unification—the value structurally IS the backing. Single-level only;
//    chain composition is unsupported (the "does not lift through a newtype
//    chain" cases below stay rejected).
//
//  - LITERALS do NOT implicitly lift. `from_` is the explicit, per-nominal
//    opt-in: a literal coerces into a nominal only if that nominal is a builtin
//    or declares its own from_. There is no walk into the backing chain to
//    inherit an opt-in the nominal never declared. To put a literal into a
//    transparent newtype, use explicit construction (`Nominal.(value)`).
//    See docs/langref/types.md ("Constructing Nominal Types").

test "consolidated - record literal lifts into record-backed nominal (control)" {
    const source =
        \\main! = |_| {}
        \\
        \\Point := { x : U64 }
        \\
        \\p : Point
        \\p = { x: 1 }
    ;
    try checkTypesModule(source, .{ .pass = .last_def }, "Point");
}

test "nominal constructor rejects an already nominal record backing" {
    const source =
        \\main! = |_| {}
        \\
        \\Wrap :: { a : U8, b : U8 }.{
        \\    inc_a : Wrap -> Wrap
        \\    inc_a = |wrap| Wrap.{ ..wrap, a: wrap.a + 1 }
        \\}
    ;
    try checkTypesModule(source, .fail_first, "Invalid Nominal Record");
}

test "nominal constructor backing allows a nested nominal value" {
    const source =
        \\main! = |_| {}
        \\
        \\Inner :: { value : U8 }
        \\Outer :: { inner : Inner }
        \\
        \\inner = Inner.{ value: 1 }
        \\outer = Outer.{ inner }
    ;
    try checkTypesModule(source, .{ .pass = .last_def }, "Outer");
}

// repro for https://github.com/roc-lang/roc/issues/11931
// A nominal value is not its structural backing: storing a `LogLevel` where a
// nominal declaration's backing names the structural `[Info, Error]` is a type
// mismatch, in a tag payload and in a record field alike.
test "nominal value does not inverse-lift into a structural tag payload of a nominal backing" {
    const source =
        \\main! = |_| {}
        \\
        \\LogLevel := [Info, Error]
        \\LogEntry := [Entry([Info, Error])]
        \\
        \\make_entry : LogLevel -> LogEntry
        \\make_entry = |level| Entry(level)
    ;
    try checkTypesModule(source, .fail_first, "Type Mismatch");
}

test "nominal value does not inverse-lift into a structural record field of a nominal backing" {
    const source =
        \\main! = |_| {}
        \\
        \\LogLevel := [Info, Error]
        \\
        \\Logger(output) :: { name : [Info, Error] }.{
        \\    create : LogLevel -> Logger(output)
        \\    create = |name| { name: name }
        \\}
    ;
    try checkTypesModule(source, .fail_first, "Type Mismatch");
}

test "nominal value does not inverse-lift through a generalized constructor helper" {
    const source =
        \\main! = |_| {}
        \\
        \\LogLevel := [Info, Error]
        \\LogEntry := [Entry([Info, Error])]
        \\
        \\make = |x| LogEntry.Entry(x)
        \\
        \\entry = make(LogLevel.Info)
    ;
    try checkTypesModule(source, .fail_first, "Type Mismatch");
}

test "nominal value does not inverse-lift through an annotated structural parameter feeding a backing" {
    const source =
        \\main! = |_| {}
        \\
        \\LogLevel := [Info, Error]
        \\LogEntry := [Entry([Info, Error])]
        \\
        \\make : [Info, Error] -> LogEntry
        \\make = |x| Entry(x)
        \\
        \\entry = make(LogLevel.Info)
    ;
    try checkTypesModule(source, .fail_first, "Type Mismatch");
}

test "structural value lifts through an annotated structural parameter feeding a backing" {
    const source =
        \\main! = |_| {}
        \\
        \\LogEntry := [Entry([Info, Error])]
        \\
        \\make : [Info, Error] -> LogEntry
        \\make = |x| Entry(x)
        \\
        \\entry = make(Info)
    ;
    try checkTypesModule(source, .{ .pass = .last_def }, "LogEntry");
}

test "nominal value does not inverse-lift into an imported nominal backing" {
    const source_lib =
        \\module [LogEntry]
        \\
        \\LogEntry := [Entry([Info, Error])].{
        \\    make = |x| LogEntry.Entry(x)
        \\}
    ;
    var lib_env = try TestEnv.init("Lib", source_lib);
    defer lib_env.deinit();

    const source_main =
        \\import Lib exposing [LogEntry]
        \\
        \\LogLevel := [Info, Error]
        \\
        \\entry = LogEntry.make(LogLevel.Info)
    ;
    var main_env = try TestEnv.initWithImport("Main", source_main, "Lib", &lib_env);
    defer main_env.deinit();
    try main_env.assertFirstTypeError("Type Mismatch");
}

test "structural and nominal values keep their own positions in a nominal backing (control)" {
    const source =
        \\main! = |_| {}
        \\
        \\LogLevel := [Info, Error]
        \\LogEntry := [Entry([Info, Error]), Leveled(LogLevel)]
        \\
        \\structural : LogEntry
        \\structural = Entry(Info)
        \\
        \\leveled : LogLevel -> LogEntry
        \\leveled = |level| Leveled(level)
        \\
        \\payload : LogEntry -> [Info, Error]
        \\payload = |entry| match entry {
        \\    Entry(level) => level
        \\    Leveled(_) => Error
        \\}
        \\
        \\levels = (payload(structural), payload(leveled(Info)))
    ;
    try checkTypesModule(source, .{ .pass = .last_def }, "([Error, Info], [Error, Info])");
}

test "record update still lifts to its nominal extension" {
    const source =
        \\main! = |_| {}
        \\
        \\Wrap :: { a : U8, b : U8 }
        \\
        \\inc_a : Wrap -> Wrap
        \\inc_a = |wrap| { ..wrap, a: wrap.a + 1 }
    ;
    try checkTypesModule(source, .{ .pass = .last_def }, "Wrap -> Wrap");
}

test "consolidated - record literal does not lift through a newtype chain" {
    // Structural lifting is single-level only: it does NOT compose through a
    // transparent newtype chain (`Outer := Inner := { … }`). Pinned as the
    // current rejection. We may support chain composition in the future—or we
    // may decide not to.
    const source =
        \\main! = |_| {}
        \\
        \\Inner := { x : U64 }
        \\Outer := Inner
        \\
        \\p : Outer
        \\p = { x: 1 }
    ;
    try checkTypesModule(source, .fail_first, "Type Mismatch");
}

test "consolidated - tag lifts into tag-backed nominal (control)" {
    const source =
        \\main! = |_| {}
        \\
        \\Color := [Red, Green]
        \\
        \\c : Color
        \\c = Red
    ;
    try checkTypesModule(source, .{ .pass = .last_def }, "Color");
}

test "consolidated - tag does not lift through a newtype chain" {
    // Same as the record case: tag lifting is single-level and does not compose
    // through a transparent newtype chain. Pinned as the current rejection; we
    // may support chain composition in the future, or we may decide not to.
    const source =
        \\main! = |_| {}
        \\
        \\InnerC := [Red, Green]
        \\OuterC := InnerC
        \\
        \\c : OuterC
        \\c = Red
    ;
    try checkTypesModule(source, .fail_first, "Type Mismatch");
}

test "consolidated - bare literal does not lift through a builtin newtype chain" {
    // OuterN declares no from_; a bare literal is rejected regardless of value.
    const source =
        \\main! = |_| {}
        \\
        \\InnerN := U64
        \\OuterN := InnerN
        \\
        \\n : OuterN
        \\n = 5
    ;
    try checkTypesModule(source, .fail_first, "Type Mismatch");
}

test "consolidated - a mid-chain custom from_ is NOT inherited through a transparent newtype" {
    // Inner declares from_numeral, but Outer (transparent over Inner) does not.
    // No implicit inheritance through the chain, so a bare literal annotated as
    // Outer is rejected. Use Outer.(...) or declare from_ on Outer.
    const source =
        \\main! = |_| {}
        \\
        \\Inner := U8.{
        \\    from_numeral : Numeral -> Try(Inner, [InvalidNumeral(Str)])
        \\    from_numeral = |_| Ok(Inner.(0))
        \\}
        \\Outer := Inner
        \\
        \\x : Outer
        \\x = 300
    ;
    try checkTypesModule(source, .fail_first, "Type Mismatch");
}

test "consolidated - bare string literal does not lift through a builtin newtype chain" {
    const source =
        \\main! = |_| {}
        \\
        \\InnerS := Str
        \\OuterS := InnerS
        \\s : OuterS
        \\s = "hi"
    ;
    try checkTypesModule(source, .fail_first, "Type Mismatch");
}

test "consolidated - explicit construction puts a literal through a newtype chain" {
    const source =
        \\main! = |_| {}
        \\
        \\Inner := U64
        \\Outer := Inner
        \\
        \\x : Outer
        \\x = Outer.(Inner.(5))
    ;
    try checkTypesModule(source, .{ .pass = .last_def }, "Outer");
}

test "consolidated - literal into a record-backed nominal is rejected" {
    const source =
        \\main! = |_| {}
        \\
        \\W := { x : U8 }
        \\w : W
        \\w = 5
    ;
    try checkTypesModule(source, .fail_first, "Type Mismatch");
}

// early return //

test "check type - early return - pass" {
    const source =
        \\|bool| {
        \\  if bool {
        \\    return []
        \\  }
        \\
        \\ []
        \\}
    ;
    try checkTypesExpr(source, .pass, "Bool -> List(_a)");
}

test "check type - unreachable final expression does not constrain early return" {
    const source =
        \\f = |x| {
        \\    return x
        \\    x + 1
        \\}
        \\result = f(1.I64)
    ;
    var test_env = try TestEnv.init("Test", source);
    defer test_env.deinit();
    try test_env.assertLastDefTypeWithCanDiagnostics("I64", &.{.unreachable_code});
}

test "check type - unreachable statements do not constrain early return" {
    const source =
        \\f = |x| {
        \\    return x
        \\    y = x + 1
        \\    y
        \\}
        \\result = f(1.I64)
    ;
    var test_env = try TestEnv.init("Test", source);
    defer test_env.deinit();
    try test_env.assertLastDefTypeWithCanDiagnostics("I64", &.{.unreachable_code});
}

test "check type - final infinite loop can satisfy annotated return type" {
    const source =
        \\looping : Bool -> Str
        \\looping = |bool| {
        \\  while True {
        \\    if bool {
        \\      return "yes"
        \\    }
        \\    crash "no"
        \\  }
        \\}
    ;
    try checkTypesModule(source, .{ .pass = .{ .def = "looping" } }, "Bool -> Str");
}

test "check type - final Bool.True infinite loop can satisfy annotated return type" {
    const source =
        \\looping : Bool -> Str
        \\looping = |bool| {
        \\  while Bool.True {
        \\    if bool {
        \\      return "yes"
        \\    }
        \\    crash "no"
        \\  }
        \\}
    ;
    try checkTypesModule(source, .{ .pass = .{ .def = "looping" } }, "Bool -> Str");
}

test "check type - final block True infinite loop can satisfy annotated return type" {
    const source =
        \\looping : Bool -> Str
        \\looping = |bool| {
        \\  while { True } {
        \\    if bool {
        \\      return "yes"
        \\    }
        \\    crash "no"
        \\  }
        \\}
    ;
    try checkTypesModule(source, .{ .pass = .{ .def = "looping" } }, "Bool -> Str");
}

test "check type - final breakable loop remains empty record" {
    const source =
        \\looping : Bool -> Str
        \\looping = |_| {
        \\  while True {
        \\    break
        \\  }
        \\}
    ;
    try checkTypesModule(source, .fail_first, "Type Mismatch");
}

test "check type - final loop with break and return remains empty record" {
    const source =
        \\looping : Bool -> Str
        \\looping = |bool| {
        \\  while True {
        \\    if bool {
        \\      break
        \\    }
        \\    return "yes"
        \\  }
        \\}
    ;
    try checkTypesModule(source, .fail_first, "Type Mismatch");
}

test "check type - infinite loop branch unifies with sibling branch" {
    const source =
        \\looping : Bool -> Str
        \\looping = |bool| {
        \\  if bool {
        \\    while True {
        \\      return "yes"
        \\    }
        \\  } else {
        \\    "ok"
        \\  }
        \\}
    ;
    try checkTypesModule(source, .{ .pass = .{ .def = "looping" } }, "Bool -> Str");
}

test "check type - early return - fail" {
    const source =
        \\|bool| {
        \\  if bool {
        \\    return "hello"
        \\  }
        \\
        \\ []
        \\}
    ;
    try checkTypesExpr(
        source,
        .fail_with,
        \\**Type Mismatch**
        \\This string literal is being used where a non-string type is needed.
        \\```roc
        \\    return "hello"
        \\```
        \\           ^^^^^^^
        \\
        \\Other code expects this to have the type:
        \\
        \\    List(_a)
        \\
        \\String literals can only have the type `Str`, or another type with a `from_quote` method.
        \\
        \\
        ,
    );
}

test "check type - early return - ? - fail" {
    const source =
        \\|| {
        \\  _val = Try.Err("hello")?
        \\  Try.Err(Bool.True)
        \\}
    ;
    try checkTypesExpr(
        source,
        .fail_with,
        \\**Type Mismatch**
        \\This string literal is being used where a non-string type is needed.
        \\```roc
        \\  _val = Try.Err("hello")?
        \\```
        \\                 ^^^^^^^
        \\
        \\Other code expects this to have the type:
        \\
        \\    Bool
        \\
        \\String literals can only have the type `Str`, or another type with a `from_quote` method.
        \\
        \\
        ,
    );
}

// recursive functions //

test "check type - self recursive function - fibonacci - pass" {
    const source =
        \\fib = |n| {
        \\  if n <= 1.U8 {
        \\    n
        \\  } else {
        \\    fib(n - 1.U8) + fib(n - 2.U8)
        \\  }
        \\}
    ;
    try checkTypesModule(source, .{ .pass = .{ .def = "fib" } }, "U8 -> U8");
}

test "check type - mutually recursive functions - constraint propagation" {
    const source =
        \\f = |x| { a: x, b: g(x) }
        \\g = |y| f(y).a
        \\test = (f ,g)
    ;
    try checkTypesModuleDefs(
        source,
        &.{
            .{ .def = "test", .expected = "((c -> { a: c, b: c }), (d -> d))" },
        },
    );
}

test "check type - self recursive function - fibonacci - fail" {
    const source =
        \\fib = |n| {
        \\  if n <= 1.U8 {
        \\    n
        \\  } else {
        \\    fib("bad arg") + fib(n - 2.U8)
        \\  }
        \\}
    ;
    // The binding-group recursion rule unifies the recursive reference with
    // the def's in-flight type immediately, so the mismatch surfaces at the
    // bad argument itself rather than as a post-hoc recursive-def validation.
    try checkTypesModule(
        source,
        .fail_with,
        \\**Type Mismatch**
        \\This string literal is being used where a non-string type is needed.
        \\```roc
        \\    fib("bad arg") + fib(n - 2.U8)
        \\```
        \\        ^^^^^^^^^
        \\
        \\Other code expects this to have the type:
        \\
        \\    U8
        \\
        \\String literals can only have the type `Str`, or another type with a `from_quote` method.
        \\
        \\
        ,
    );
}

// A numeral whose type is fixed only through a recursive call's return must not
// default before the recursion resolves. Here `1`'s `plus` receiver is the inner
// `fc(...)` call, whose return is a flex placeholder during cycle checking; the
// boundary must keep `1` open (reachable through the recursive return) so it pins
// to `I64` once the cycle resolves, instead of defaulting to `Dec` and reporting
// a spurious `I64, Dec -> I64` mismatch on `plus`.
test "check type - self recursive function - numeral pinned through recursive return" {
    const source =
        \\fc : I64, I64 -> I64
        \\fc = |n, b| if n == 0 b else fc(n - 1, fc(n - 1, b) + 1)
    ;
    try checkTypesModule(source, .{ .pass = .{ .def = "fc" } }, "I64, I64 -> I64");
}

test "check type - mutually recursive functions - is_even and is_odd" {
    const source =
        \\is_even = |n| {
        \\  if n == 0.U64 {
        \\    Bool.True
        \\  } else {
        \\    is_odd(n - 1.U64)
        \\  }
        \\}
        \\
        \\is_odd = |n| {
        \\  if n == 0.U64 {
        \\    Bool.False
        \\  } else {
        \\    is_even(n - 1.U64)
        \\  }
        \\}
    ;
    try checkTypesModule(source, .{ .pass = .{ .def = "is_odd" } }, "U64 -> Bool");
}

// self recursive functions - additional //

test "check type - self recursive function - returning record" {
    const source =
        \\count = |n| {
        \\  if n <= 0.U64 {
        \\    { value: 0.U64, calls: 1.U64 }
        \\  } else {
        \\    prev = count(n - 1.U64)
        \\    { value: prev.value + n, calls: prev.calls + 1.U64 }
        \\  }
        \\}
    ;
    try checkTypesModule(source, .{ .pass = .{ .def = "count" } }, "U64 -> { calls: U64, value: U64 }");
}

test "check type - self recursive function - polymorphic after generalization" {
    const source =
        \\const_rec = |n, x| {
        \\  if n <= 0.U64 {
        \\    x
        \\  } else {
        \\    const_rec(n - 1.U64, x)
        \\  }
        \\}
        \\test = (const_rec(1.U64, "hello"), const_rec(1.U64, 42.U8))
    ;
    try checkTypesModuleDefs(
        source,
        &.{
            .{ .def = "const_rec", .expected = "U64, a -> a" },
            .{ .def = "test", .expected = "(Str, U8)" },
        },
    );
}

test "check type - self recursive function - inner lambda calls outer" {
    const source =
        \\apply_recursive = |n| {
        \\  if n <= 0.U64 {
        \\    0.U64
        \\  } else {
        \\    (|x| apply_recursive(x))(n - 1.U64) + 1.U64
        \\  }
        \\}
    ;
    try checkTypesModule(source, .{ .pass = .{ .def = "apply_recursive" } }, "U64 -> U64");
}

test "check type - self recursive function - with annotation" {
    const source =
        \\fact : U64 -> U64
        \\fact = |n| {
        \\  if n <= 1.U64 {
        \\    1.U64
        \\  } else {
        \\    n * fact(n - 1.U64)
        \\  }
        \\}
    ;
    try checkTypesModule(source, .{ .pass = .{ .def = "fact" } }, "U64 -> U64");
}

test "check type - self recursive function - wrong arg type" {
    const source =
        \\bad = |x| {
        \\  if x == 0.U64 {
        \\    x
        \\  } else {
        \\    bad(Bool.True)
        \\  }
        \\}
    ;
    try checkTypesModule(
        source,
        .fail,
        "Type Mismatch",
    );
}

// self recursive static dispatch //

test "check type - self recursive static dispatch - method calls itself" {
    const source =
        \\Counter := [Val(U64)].{
        \\  count_down = |Counter.Val(n)| {
        \\    if n == 0.U64 {
        \\      0.U64
        \\    } else {
        \\      Counter.Val(n - 1.U64).count_down()
        \\    }
        \\  }
        \\}
        \\
        \\main = Counter.Val(5.U64).count_down()
    ;
    try checkTypesModuleDefs(
        source,
        &.{
            .{ .def = "Test.Counter.count_down", .expected = "Counter -> U64" },
            .{ .def = "main", .expected = "U64" },
        },
    );
}

test "check type - self recursive static dispatch - method with args" {
    const source =
        \\Acc := [Val(U64)].{
        \\  add_n = |Acc.Val(current), n| {
        \\    if n == 0.U64 {
        \\      Acc.Val(current)
        \\    } else {
        \\      Acc.Val(current + 1.U64).add_n(n - 1.U64)
        \\    }
        \\  }
        \\}
        \\
        \\main = Acc.Val(0.U64).add_n(5.U64)
    ;
    try checkTypesModuleDefs(
        source,
        &.{
            .{ .def = "Test.Acc.add_n", .expected = "Acc, U64 -> Acc" },
            .{ .def = "main", .expected = "Acc" },
        },
    );
}

// mutually recursive static dispatch //

test "check type - mutually recursive static dispatch - methods on same type" {
    const source =
        \\Checker := [Val(U64)].{
        \\  is_even = |Checker.Val(n)| {
        \\    if n == 0.U64 {
        \\      Bool.True
        \\    } else {
        \\      Checker.Val(n - 1.U64).is_odd()
        \\    }
        \\  }
        \\  is_odd = |Checker.Val(n)| {
        \\    if n == 0.U64 {
        \\      Bool.False
        \\    } else {
        \\      Checker.Val(n - 1.U64).is_even()
        \\    }
        \\  }
        \\}
    ;
    try checkTypesModuleDefs(
        source,
        &.{
            .{ .def = "Test.Checker.is_even", .expected = "Checker -> Bool" },
            .{ .def = "Test.Checker.is_odd", .expected = "Checker -> Bool" },
        },
    );
}

test "check type - self recursive static dispatch - with annotation" {
    const source =
        \\Counter := [Val(U64)].{
        \\  count_down : Counter -> U64
        \\  count_down = |Counter.Val(n)| {
        \\    if n == 0.U64 {
        \\      0.U64
        \\    } else {
        \\      Counter.Val(n - 1.U64).count_down()
        \\    }
        \\  }
        \\}
    ;
    try checkTypesModule(
        source,
        .{ .pass = .{ .def = "Test.Counter.count_down" } },
        "Counter -> U64",
    );
}

test "check type - self recursive static dispatch - returning record" {
    const source =
        \\Counter := [Val(U64)].{
        \\  count_info = |Counter.Val(n)| {
        \\    if n == 0.U64 {
        \\      { done: Bool.True, value: n }
        \\    } else {
        \\      Counter.Val(n - 1.U64).count_info()
        \\    }
        \\  }
        \\}
    ;
    try checkTypesModule(
        source,
        .{ .pass = .{ .def = "Test.Counter.count_info" } },
        "Counter -> { done: Bool, value: U64 }",
    );
}

test "check type - self recursive static dispatch - polymorphic" {
    const source =
        \\Wrapper(a) := [Val(a)].{
        \\  apply_n = |Wrapper.Val(x), f, n| {
        \\    if n == 0.U64 {
        \\      Wrapper.Val(x)
        \\    } else {
        \\      Wrapper.Val(f(x)).apply_n(f, n - 1.U64)
        \\    }
        \\  }
        \\}
        \\test = (Wrapper.Val(1.U64).apply_n(|x| x + 1.U64, 3.U64), Wrapper.Val("hi").apply_n(|s| s, 1.U64))
    ;
    try checkTypesModuleDefs(
        source,
        &.{
            .{ .def = "Test.Wrapper.apply_n", .expected = "Wrapper(a), (a -> a), U64 -> Wrapper(a)" },
            .{ .def = "test", .expected = "(Wrapper(U64), Wrapper(Str))" },
        },
    );
}

test "check type - self recursive static dispatch - wrong arg type" {
    const source =
        \\Counter := [Val(U64)].{
        \\  bad_count = |Counter.Val(n)| {
        \\    if n == 0.U64 {
        \\      0.U64
        \\    } else {
        \\      Counter.Val("bad").bad_count()
        \\    }
        \\  }
        \\}
    ;
    try checkTypesModule(
        source,
        .fail,
        "Type Mismatch",
    );
}

// mutually recursive functions - additional //

test "check type - mutually recursive functions - polymorphic" {
    const source =
        \\ping = |n, x| {
        \\  if n <= 0.U64 {
        \\    x
        \\  } else {
        \\    pong(n - 1.U64, x)
        \\  }
        \\}
        \\pong = |n, x| {
        \\  if n <= 0.U64 {
        \\    x
        \\  } else {
        \\    ping(n - 1.U64, x)
        \\  }
        \\}
        \\test = (ping(2.U64, "hello"), pong(1.U64, 42.U8))
    ;
    try checkTypesModuleDefs(
        source,
        &.{
            .{ .def = "ping", .expected = "U64, a -> a" },
            .{ .def = "pong", .expected = "U64, a -> a" },
            .{ .def = "test", .expected = "(Str, U8)" },
        },
    );
}

test "check type - mutually recursive functions - record constraint propagation" {
    const source =
        \\make_pair = |x| { fst: x, snd: get_fst(x) }
        \\get_fst = |y| make_pair(y).fst
    ;
    try checkTypesModuleDefs(
        source,
        &.{
            .{ .def = "make_pair", .expected = "a -> { fst: a, snd: a }" },
            .{ .def = "get_fst", .expected = "a -> a" },
        },
    );
}

// mutually recursive static dispatch - additional //

test "check type - mutually recursive static dispatch - polymorphic" {
    const source =
        \\Stepper(a) := [Val(a)].{
        \\  step_even = |Stepper.Val(x), n| {
        \\    if n == 0.U64 {
        \\      x
        \\    } else {
        \\      Stepper.Val(x).step_odd(n - 1.U64)
        \\    }
        \\  }
        \\  step_odd = |Stepper.Val(x), n| {
        \\    if n == 0.U64 {
        \\      x
        \\    } else {
        \\      Stepper.Val(x).step_even(n - 1.U64)
        \\    }
        \\  }
        \\}
        \\test = (Stepper.Val(1.U64).step_even(2.U64), Stepper.Val("hi").step_odd(1.U64))
    ;
    try checkTypesModuleDefs(
        source,
        &.{
            .{ .def = "Test.Stepper.step_even", .expected = "Stepper(a), U64 -> a" },
            .{ .def = "Test.Stepper.step_odd", .expected = "Stepper(a), U64 -> a" },
            .{ .def = "test", .expected = "(U64, Str)" },
        },
    );
}

test "check type - associated items with operators - no mutual recursion regression" {
    const source =
        \\MyType := [C].{
        \\  a = b + c
        \\  b = 10
        \\  c = d + 5
        \\  d = 20
        \\}
    ;
    try checkTypesModuleDefs(
        source,
        &.{
            .{ .def = "Test.MyType.a", .expected = "Dec" },
            .{ .def = "Test.MyType.b", .expected = "Dec" },
            .{ .def = "Test.MyType.c", .expected = "Dec" },
            .{ .def = "Test.MyType.d", .expected = "Dec" },
        },
    );
}

test "check type - mutually recursive functions - type mismatch error" {
    const source =
        \\f = |n| {
        \\  if n <= 0.U64 {
        \\    "hello"
        \\  } else {
        \\    g(n - 1.U64)
        \\  }
        \\}
        \\g = |n| {
        \\  if n <= 0.U64 {
        \\    42.U64
        \\  } else {
        \\    f(n - 1.U64)
        \\  }
        \\}
    ;
    try checkTypesModule(source, .fail, "Type Mismatch");
}

test "check type - recursive non-function top-level cycle is rejected" {
    const source =
        \\force : ({} -> I64) -> I64
        \\force = |thunk| thunk({})
        \\
        \\t1 = |_| force(|_| t2)
        \\t2 = t1(0)
    ;

    var test_env = try TestEnv.init("Test", source);
    defer test_env.deinit();

    try test_env.assertOneTypeError("Circular Value Definition");
}

test "check type - monomorphic top-level numeric constant cannot be used at multiple types" {
    const source =
        \\x = 5
        \\a : I64
        \\a = x
        \\b : U8
        \\b = x
    ;
    try checkTypesModule(source, .fail_first, "Type Mismatch");
}

test "check type - polymorphic top-level empty list is used at multiple element types" {
    // `xs`'s item type carries no requirement, so `xs` generalizes and each
    // use instantiates it (design.md "Polymorphic Constants").
    const source =
        \\xs = []
        \\a : List(I64)
        \\a = xs
        \\b : List(Str)
        \\b = xs
    ;
    try checkTypesModule(source, .{ .pass = .last_def }, "List(Str)");
}

test "check type - mutually recursive functions - three-way polymorphic" {
    const source =
        \\f = |n, x| {
        \\  if n <= 0.U64 {
        \\    x
        \\  } else {
        \\    g(n - 1.U64, x)
        \\  }
        \\}
        \\g = |n, x| {
        \\  if n <= 0.U64 {
        \\    x
        \\  } else {
        \\    h(n - 1.U64, x)
        \\  }
        \\}
        \\h = |n, x| {
        \\  if n <= 0.U64 {
        \\    x
        \\  } else {
        \\    f(n - 1.U64, x)
        \\  }
        \\}
        \\test = (f(3.U64, "hi"), g(2.U64, 42.U8), h(1.U64, Bool.True))
    ;
    try checkTypesModuleDefs(
        source,
        &.{
            .{ .def = "f", .expected = "U64, a -> a" },
            .{ .def = "g", .expected = "U64, a -> a" },
            .{ .def = "h", .expected = "U64, a -> a" },
            .{ .def = "test", .expected = "(Str, U8, Bool)" },
        },
    );
}

test "check type - mutually recursive static dispatch - three-way polymorphic" {
    const source =
        \\Relay(a) := [Val(a)].{
        \\  step_a = |Relay.Val(x), n| {
        \\    if n == 0.U64 {
        \\      x
        \\    } else {
        \\      Relay.Val(x).step_b(n - 1.U64)
        \\    }
        \\  }
        \\  step_b = |Relay.Val(x), n| {
        \\    if n == 0.U64 {
        \\      x
        \\    } else {
        \\      Relay.Val(x).step_c(n - 1.U64)
        \\    }
        \\  }
        \\  step_c = |Relay.Val(x), n| {
        \\    if n == 0.U64 {
        \\      x
        \\    } else {
        \\      Relay.Val(x).step_a(n - 1.U64)
        \\    }
        \\  }
        \\}
        \\test = (Relay.Val(1.U64).step_a(2.U64), Relay.Val("hi").step_c(1.U64))
    ;
    try checkTypesModuleDefs(
        source,
        &.{
            .{ .def = "Test.Relay.step_a", .expected = "Relay(a), U64 -> a" },
            .{ .def = "Test.Relay.step_b", .expected = "Relay(a), U64 -> a" },
            .{ .def = "Test.Relay.step_c", .expected = "Relay(a), U64 -> a" },
            .{ .def = "test", .expected = "(U64, Str)" },
        },
    );
}

test "check type - mutually recursive functions - annotated" {
    const source =
        \\is_even : U64 -> Bool
        \\is_even = |n| {
        \\  if n == 0.U64 {
        \\    Bool.True
        \\  } else {
        \\    is_odd(n - 1.U64)
        \\  }
        \\}
        \\is_odd : U64 -> Bool
        \\is_odd = |n| {
        \\  if n == 0.U64 {
        \\    Bool.False
        \\  } else {
        \\    is_even(n - 1.U64)
        \\  }
        \\}
    ;
    try checkTypesModuleDefs(
        source,
        &.{
            .{ .def = "is_even", .expected = "U64 -> Bool" },
            .{ .def = "is_odd", .expected = "U64 -> Bool" },
        },
    );
}

test "check type - mutually recursive functions - different arities" {
    const source =
        \\f = |a| {
        \\  if a <= 0.U64 {
        \\    0.U64
        \\  } else {
        \\    g(a - 1.U64, a)
        \\  }
        \\}
        \\g = |a, b| {
        \\  if a <= 0.U64 {
        \\    b
        \\  } else {
        \\    f(a - 1.U64)
        \\  }
        \\}
    ;
    try checkTypesModuleDefs(
        source,
        &.{
            .{ .def = "f", .expected = "U64 -> U64" },
            .{ .def = "g", .expected = "U64, U64 -> U64" },
        },
    );
}

test "check type - mutually recursive functions - diamond pattern" {
    const source =
        \\f = |n| if n <= 0.U64 { 0.U64 } else { g(n - 1.U64) + h(n - 1.U64) }
        \\g = |n| if n <= 0.U64 { 0.U64 } else { shared(n - 1.U64) }
        \\h = |n| if n <= 0.U64 { 0.U64 } else { shared(n - 1.U64) }
        \\shared = |n| if n <= 0.U64 { 0.U64 } else { f(n - 1.U64) }
    ;
    try checkTypesModuleDefs(
        source,
        &.{
            .{ .def = "f", .expected = "U64 -> U64" },
            .{ .def = "g", .expected = "U64 -> U64" },
            .{ .def = "h", .expected = "U64 -> U64" },
            .{ .def = "shared", .expected = "U64 -> U64" },
        },
    );
}

test "check type - mutually recursive functions - mixed function and value defs" {
    const source =
        \\f = |x| if x <= 0.U64 { 0.U64 } else { g(x - 1.U64) }
        \\g = |x| if x <= 0.U64 { 0.U64 } else { f(x - 1.U64) }
        \\val = f(10.U64)
    ;
    try checkTypesModuleDefs(
        source,
        &.{
            .{ .def = "f", .expected = "U64 -> U64" },
            .{ .def = "g", .expected = "U64 -> U64" },
            .{ .def = "val", .expected = "U64" },
        },
    );
}

test "check type - mutually recursive functions - entry order independence" {
    const source =
        \\ping = |n, x| if n <= 0.U64 { x } else { pong(n - 1.U64, x) }
        \\pong = |n, x| if n <= 0.U64 { x } else { ping(n - 1.U64, x) }
        \\use_ping = ping(1.U64, "hello")
        \\use_pong = pong(1.U64, 42.U8)
    ;
    try checkTypesModuleDefs(
        source,
        &.{
            .{ .def = "ping", .expected = "U64, a -> a" },
            .{ .def = "pong", .expected = "U64, a -> a" },
            .{ .def = "use_ping", .expected = "Str" },
            .{ .def = "use_pong", .expected = "U8" },
        },
    );
}

test "check type - mutually recursive functions - polymorphic diamond" {
    const source =
        \\wrap = |n, x| if n <= 0.U64 { x } else { via_a(n - 1.U64, x) }
        \\via_a = |n, x| if n <= 0.U64 { x } else { core(n - 1.U64, x) }
        \\via_b = |n, x| if n <= 0.U64 { x } else { core(n - 1.U64, x) }
        \\core = |n, x| if n <= 0.U64 { x } else { wrap(n - 1.U64, x) }
        \\test = (wrap(1.U64, "hi"), via_b(1.U64, 42.U8))
    ;
    try checkTypesModuleDefs(
        source,
        &.{
            .{ .def = "wrap", .expected = "U64, a -> a" },
            .{ .def = "via_a", .expected = "U64, a -> a" },
            .{ .def = "via_b", .expected = "U64, a -> a" },
            .{ .def = "core", .expected = "U64, a -> a" },
            .{ .def = "test", .expected = "(Str, U8)" },
        },
    );
}

test "check type - mutually recursive static dispatch - diamond pattern" {
    const source =
        \\Router(a) := [Val(a)].{
        \\  route = |Router.Val(x), n| if n == 0.U64 { x } else { Router.Val(x).path_a(n - 1.U64) }
        \\  path_a = |Router.Val(x), n| if n == 0.U64 { x } else { Router.Val(x).hub(n - 1.U64) }
        \\  path_b = |Router.Val(x), n| if n == 0.U64 { x } else { Router.Val(x).hub(n - 1.U64) }
        \\  hub = |Router.Val(x), n| if n == 0.U64 { x } else { Router.Val(x).route(n - 1.U64) }
        \\}
        \\test = (Router.Val(1.U64).route(2.U64), Router.Val("hi").path_b(1.U64))
    ;
    try checkTypesModuleDefs(
        source,
        &.{
            .{ .def = "Test.Router.route", .expected = "Router(a), U64 -> a" },
            .{ .def = "Test.Router.path_a", .expected = "Router(a), U64 -> a" },
            .{ .def = "Test.Router.path_b", .expected = "Router(a), U64 -> a" },
            .{ .def = "Test.Router.hub", .expected = "Router(a), U64 -> a" },
            .{ .def = "test", .expected = "(U64, Str)" },
        },
    );
}

test "check type - mutually recursive functions - partially annotated" {
    const source =
        \\f : U64 -> U64
        \\f = |x| if x <= 0.U64 { 0.U64 } else { g(x - 1.U64) }
        \\g = |x| if x <= 0.U64 { 0.U64 } else { f(x - 1.U64) }
    ;
    try checkTypesModuleDefs(
        source,
        &.{
            .{ .def = "f", .expected = "U64 -> U64" },
            .{ .def = "g", .expected = "U64 -> U64" },
        },
    );
}

test "check type - mutually recursive functions - partially annotated polymorphic" {
    const source =
        \\ping : U64, a -> a
        \\ping = |n, x| if n <= 0.U64 { x } else { pong(n - 1.U64, x) }
        \\pong = |n, x| if n <= 0.U64 { x } else { ping(n - 1.U64, x) }
        \\test = (ping(1.U64, "hi"), pong(1.U64, 42.U8))
    ;
    try checkTypesModuleDefs(
        source,
        &.{
            .{ .def = "ping", .expected = "U64, a -> a" },
            .{ .def = "pong", .expected = "U64, a -> a" },
            .{ .def = "test", .expected = "(Str, U8)" },
        },
    );
}

test "check type - mutually recursive functions - all annotated polymorphic" {
    // Both members' schemes are pre-declared from their annotations, so each
    // in-group reference instantiates the other's scheme (sound polymorphic
    // recursion) and both keep their own rigid type parameters.
    const source =
        \\walk : U64, a -> a
        \\walk = |n, x| if n <= 0.U64 { x } else { jump(n - 1.U64, x) }
        \\jump : U64, b -> b
        \\jump = |n, x| if n <= 0.U64 { x } else { walk(n - 1.U64, x) }
        \\test = (walk(1.U64, "hi"), jump(1.U64, 42.U8))
    ;
    try checkTypesModuleDefs(
        source,
        &.{
            .{ .def = "walk", .expected = "U64, a -> a" },
            .{ .def = "jump", .expected = "U64, b -> b" },
            .{ .def = "test", .expected = "(Str, U8)" },
        },
    );
}

test "check type - annotated self recursive function - polymorphic recursion is rejected" {
    // An annotated def's self-reference instantiates its pre-declared scheme,
    // but the recursive use must pass the def's own type variables along
    // unchanged: each call here would need `depth` at a larger type.
    const source =
        \\depth : List(a) -> U64
        \\depth = |list| match list {
        \\    [] => 0
        \\    [first, ..] => 1 + depth([[first]])
        \\}
    ;
    try checkTypesModule(source, .fail, "Polymorphic Recursion");
}

test "check type - annotated self recursive function - recursion at a concrete type allowed" {
    // The recursive use is at `List(U8)`, which mentions none of `depth`'s
    // variables, so the recursion reaches one further instantiation.
    const source =
        \\depth : List(a) -> U64
        \\depth = |list| match list {
        \\    [] => 0
        \\    [_, ..] => 1 + depth([1.U8])
        \\}
    ;
    try checkTypesModule(source, .{ .pass = .{ .def = "depth" } }, "List(a) -> U64");
}

test "check type - annotated self recursive function - swapped type variables are rejected" {
    const source =
        \\swap : U64, a, b -> U64
        \\swap = |n, x, y| if n == 0 0 else 1 + swap(n - 1, y, x)
    ;
    try checkTypesModule(source, .fail, "Polymorphic Recursion");
}

test "check type - annotated self recursive function - a variable passed to another outside any cycle is accepted" {
    // `b` flows into `a`, but `b` is given a closed type, so nothing flows
    // back into `b`: the flow lies on no cycle, and the recursion reaches
    // `(b, U8)` and then `(U8, U8)`, where it stays.
    const source =
        \\mixed : a, b, U64 -> U64
        \\mixed = |_x, y, n| if n == 0 { 0 } else { 1 + mixed(y, 1.U8, n - 1) }
    ;
    try checkTypesModule(source, .{ .pass = .{ .def = "mixed" } }, "a, b, U64 -> U64");
}

test "check type - annotated local function - swapped type variables are rejected" {
    const source =
        \\swap : U64 -> U64
        \\swap = |n| {
        \\    go : a, b, U64 -> U64
        \\    go = |x, y, k| if k == 0 { 0 } else { 1 + go(y, x, k - 1) }
        \\    go("s", 1.U8, n)
        \\}
    ;
    try checkTypesModule(source, .fail, "Polymorphic Recursion");
}

test "check type - annotated self recursive function - unchanged type variables are accepted" {
    const source =
        \\countdown : U64, a -> a
        \\countdown = |count, x| if count == 0 x else countdown(count - 1, x)
    ;
    try checkTypesModule(source, .{ .pass = .{ .def = "countdown" } }, "U64, a -> a");
}

test "check type - annotated self recursive function - recursion at a closed type is accepted" {
    // The recursive use mentions none of the def's own variables, so the
    // recursion reaches one further instantiation and stops there.
    const source =
        \\restart : U64, a -> U64
        \\restart = |count, _x| if count == 0 0 else 1 + restart(count - 1, 5.U64)
    ;
    try checkTypesModule(source, .{ .pass = .{ .def = "restart" } }, "U64, a -> U64");
}

test "check type - annotated mutual recursion - growth around the cycle is rejected" {
    const source =
        \\ping : U64, a -> U64
        \\ping = |n, x| if n == 0 0 else pong(n - 1, x)
        \\pong : U64, a -> U64
        \\pong = |n, x| if n == 0 0 else ping(n - 1, [x])
    ;
    try checkTypesModule(source, .fail, "Polymorphic Recursion");
}

test "check type - mutually recursive annotated functions - polymorphic recursion at a growing type rejected" {
    // Neither use grows on its own, but going around the cycle once wraps
    // `a` in a tuple.
    const source =
        \\ping : a, U64 -> U64
        \\ping = |x, n| if n == 0 { 0 } else { 1 + pong(x, n - 1) }
        \\pong : a, U64 -> U64
        \\pong = |x, n| if n == 0 { 0 } else { 1 + ping((x, 1.U8), n - 1) }
    ;
    try checkTypesModule(source, .fail, "Polymorphic Recursion");
}

test "check type - mutually recursive annotated functions - polymorphic recursion without growth allowed" {
    const source =
        \\ping : a, U64 -> U64
        \\ping = |x, n| if n == 0 { 0 } else { 1 + pong(x, n - 1) }
        \\pong : a, U64 -> U64
        \\pong = |x, n| if n == 0 { 0 } else { 1 + ping(1.U8, n - 1) + ping(x, n - 1) }
    ;
    try checkTypesModuleDefs(source, &.{
        .{ .def = "ping", .expected = "a, U64 -> U64" },
        .{ .def = "pong", .expected = "a, U64 -> U64" },
    });
}

test "check type - annotated mutual recursion - variables that swap across definitions and come back are accepted" {
    // `ping`'s `a` becomes `pong`'s `b` and comes back as `ping`'s `a`, so
    // each component of the recursion holds one variable per definition.
    const source =
        \\ping : a, b, U64 -> U64
        \\ping = |x, y, n| if n == 0 { 0 } else { 1 + pong(y, x, n - 1) }
        \\pong : a, b, U64 -> U64
        \\pong = |x, y, n| if n == 0 { 0 } else { 1 + ping(y, x, n - 1) }
    ;
    try checkTypesModuleDefs(source, &.{
        .{ .def = "ping", .expected = "a, b, U64 -> U64" },
        .{ .def = "pong", .expected = "a, b, U64 -> U64" },
    });
}

test "check type - annotated mutual recursion - variables that line up are accepted" {
    const source =
        \\Tree(a) := [Leaf(a), Node(List(Tree(a)))]
        \\count_tree : Tree(a) -> U64
        \\count_tree = |tree| match tree {
        \\    Tree.Leaf(_) => 1
        \\    Tree.Node(children) => count_children(children)
        \\}
        \\count_children : List(Tree(a)) -> U64
        \\count_children = |children| {
        \\    var $total = 0
        \\    for child in children {
        \\        $total = $total + count_tree(child)
        \\    }
        \\    $total
        \\}
    ;
    try checkTypesModuleDefs(source, &.{
        .{ .def = "count_tree", .expected = "Tree(a) -> U64" },
        .{ .def = "count_children", .expected = "List(Tree(a)) -> U64" },
    });
}

test "check type - a generic function using another at a larger type without recursion is accepted" {
    const source =
        \\wrap_len : a -> U64
        \\wrap_len = |x| List.len([x])
    ;
    try checkTypesModule(source, .{ .pass = .{ .def = "wrap_len" } }, "a -> U64");
}

test "check type - polymorphic recursion at a growing type through a local helper rejected" {
    // The growing use is in an unannotated local function that the
    // annotated definition calls, so the cycle passes through the helper.
    const source =
        \\depth : a, U64 -> U64
        \\depth = |x, n| {
        \\    wrap = |y| depth([y], n - 1)
        \\    if n == 0 { 0 } else { 1 + wrap(x) }
        \\}
    ;
    try checkTypesModule(source, .fail, "Polymorphic Recursion");
}

test "check type - polymorphic recursion at a body-local type whose context is the recursion's variable rejected" {
    // `Local`'s method names `a`, so `Local`'s identity includes `a`: the
    // recursive use is at `Local` wrapping `a`, the next level at `Local`
    // wrapping that, and so on without end.
    const source =
        \\describe : a, U64 -> U64
        \\describe = |x, n| {
        \\    Local := [L].{
        \\        size : Local -> U64
        \\        size = |_| {
        \\            empty : List(a)
        \\            empty = []
        \\            List.len(empty)
        \\        }
        \\    }
        \\    _ignored = x
        \\    if n == 0 { 0 } else { describe(Local.L, n - 1) }
        \\}
    ;
    try checkTypesModule(source, .fail, "Polymorphic Recursion");
}

test "check type - polymorphic recursion at a context-free body-local type allowed" {
    // `Local` names no enclosing type variable, so it is one type at every
    // level and the recursion reaches finitely many types.
    const source =
        \\describe : a, U64 -> U64
        \\describe = |x, n| {
        \\    Local := [L].{
        \\        size : Local -> U64
        \\        size = |_| 0
        \\    }
        \\    _ignored = x
        \\    if n == 0 { 0 } else { describe(Local.L, n - 1) }
        \\}
    ;
    try checkTypesModuleDefs(source, &.{
        .{ .def = "describe", .expected = "a, U64 -> U64" },
    });
}

test "check type - recursion at an alias of the definition's own variable is accepted" {
    // `Same(a)` is `a`, so the recursive use passes `a` along unchanged.
    const source =
        \\Same(x) : x
        \\depth : a, U64 -> U64
        \\depth = |x, n| {
        \\    y : Same(a)
        \\    y = x
        \\    if n == 0 { 0 } else { 1 + depth(y, n - 1) }
        \\}
    ;
    try checkTypesModuleDefs(source, &.{
        .{ .def = "depth", .expected = "a, U64 -> U64" },
    });
}

test "check type - recursion at an alias whose backing ignores its argument is accepted" {
    // `Phantom(a)` is `U64`, a closed type, so the recursion reaches one
    // further instantiation and stays there.
    const source =
        \\Phantom(x) : U64
        \\depth : a, U64 -> U64
        \\depth = |x, n| {
        \\    y : Phantom(a)
        \\    y = 5
        \\    _ignored = x
        \\    if n == 0 { 0 } else { 1 + depth(y, n - 1) }
        \\}
    ;
    try checkTypesModuleDefs(source, &.{
        .{ .def = "depth", .expected = "a, U64 -> U64" },
    });
}

test "check type - recursion at an alias that drops another variable is accepted" {
    // `First(a, b)` is `a`: `b` names no part of the type, so nothing flows
    // from `b` into `a`.
    const source =
        \\First(x, y) : x
        \\depth : a, b, U64 -> U64
        \\depth = |x, y, n| {
        \\    z : First(a, b)
        \\    z = x
        \\    if n == 0 { 0 } else { 1 + depth(z, y, n - 1) }
        \\}
    ;
    try checkTypesModuleDefs(source, &.{
        .{ .def = "depth", .expected = "a, b, U64 -> U64" },
    });
}

test "check type - polymorphic recursion at an alias whose backing grows is rejected" {
    const source =
        \\Wrap(x) : List(x)
        \\depth : a, U64 -> U64
        \\depth = |x, n| {
        \\    y : Wrap(a)
        \\    y = [x]
        \\    if n == 0 { 0 } else { 1 + depth(y, n - 1) }
        \\}
    ;
    try checkTypesModule(source, .fail, "Polymorphic Recursion");
}

test "check type - polymorphic recursion at a structure around an alias of the variable is rejected" {
    const source =
        \\Same(x) : x
        \\depth : a, U64 -> U64
        \\depth = |x, n| {
        \\    y : List(Same(a))
        \\    y = [x]
        \\    if n == 0 { 0 } else { 1 + depth(y, n - 1) }
        \\}
    ;
    try checkTypesModule(source, .fail, "Polymorphic Recursion");
}

test "check type - variables swapped through an alias are rejected" {
    // `First(b, a)` is `b`, so the recursive use passes `y` as `a` and `x`
    // as `b`.
    const source =
        \\First(x, y) : x
        \\swap : a, b, U64 -> U64
        \\swap = |x, y, n| {
        \\    z : First(b, a)
        \\    z = y
        \\    if n == 0 { 0 } else { 1 + swap(z, x, n - 1) }
        \\}
    ;
    try checkTypesModule(source, .fail, "Polymorphic Recursion");
}

test "check type - polymorphic recursion through a literal requirement is rejected" {
    // The recursive use instantiates `a` at `Poly(a)`, so the literal would
    // need conversions at `Poly(U8)`, `Poly(Poly(U8))`, and so on, as deep as
    // a runtime argument says.
    const source =
        \\Poly(a) := [Val(a), Quoted(Str)].{
        \\    from_quote : Str -> Try(Poly(a), [BadQuotedBytes(Str)])
        \\    from_quote = |text| {
        \\        dbg text
        \\        Ok(Quoted(text))
        \\    }
        \\    is_eq : Poly(a), Poly(a) -> Bool
        \\    is_eq = |left, right| match (left, right) {
        \\        (Quoted(x), Quoted(y)) => x == y
        \\        _ => Bool.False
        \\    }
        \\}
        \\walk : U64, a -> U64 where [a.from_quote : Str -> Try(a, [BadQuotedBytes(Str)]), a.is_eq : a, a -> Bool]
        \\walk = |remaining, value| {
        \\    if remaining == 0 {
        \\        0
        \\    } else {
        \\        matched = match value {
        \\            "low" => 1
        \\            _ => 0
        \\        }
        \\        matched + walk(remaining - 1, Poly.Val(value))
        \\    }
        \\}
        \\entry = |remaining| walk(remaining, Poly.Val(0.U8))
    ;
    try checkTypesModule(source, .fail, "Polymorphic Recursion");
}

test "check type - issue 11740 custom literal requirements in polymorphic recursion at a concrete type" {
    // An annotated recursive edge instantiates a at Poly(U8), a different
    // type than the caller's own a. The literal's conversion requirement
    // follows the recursive use to Poly(U8).
    const source =
        \\Poly(a) := [Val(a), Quoted(Str)].{
        \\    from_quote : Str -> Try(Poly(a), [BadQuotedBytes(Str)])
        \\    from_quote = |text| {
        \\        dbg text
        \\        Ok(Quoted(text))
        \\    }
        \\    is_eq : Poly(a), Poly(a) -> Bool
        \\    is_eq = |left, right| match (left, right) {
        \\        (Quoted(x), Quoted(y)) => x == y
        \\        _ => Bool.False
        \\    }
        \\}
        \\walk : U64, a -> U64 where [a.from_quote : Str -> Try(a, [BadQuotedBytes(Str)]), a.is_eq : a, a -> Bool]
        \\walk = |remaining, value| {
        \\    if remaining == 0 {
        \\        0
        \\    } else {
        \\        matched = match value {
        \\            "low" => 1
        \\            _ => 0
        \\        }
        \\        matched + walk(remaining - 1, Poly.Val(0.U8))
        \\    }
        \\}
        \\entry = |remaining| walk(remaining, Poly.Val(0.U8))
    ;
    try checkTypesModule(source, .{ .pass = .{ .def = "entry" } }, "U64 -> U64");
}

test "check type - mutually recursive functions - inner let-def lambda inside cycle participant is generalized" {
    // Inner let-def lambda should generalize normally even while the
    // enclosing binding group's own generalization waits for the group
    // boundary.
    const source =
        \\f = |n| {
        \\    id = |x| x
        \\    _unused = id("hello")
        \\    if n <= 0.U64 { 0.U64 } else { id(g(n - 1.U64)) }
        \\}
        \\g = |n| if n <= 0.U64 { 0.U64 } else { f(n - 1.U64) }
    ;
    // If id weren't generalized, using it at both Str and U64 would fail.
    try checkTypesModuleDefs(
        source,
        &.{
            .{ .def = "f", .expected = "U64 -> U64" },
            .{ .def = "g", .expected = "U64 -> U64" },
        },
    );
}

// repros //

test "check type - zulip repro" {
    const source =
        \\main! = |_args| {
        \\    rec = create_record()
        \\    use_record(rec)
        \\}
        \\create_record = || {
        \\    foo_val : Str
        \\    foo_val = "bar"
        \\    {foo: foo_val}
        \\}
        \\use_record = |rec| {
        \\    Str.is_empty(rec.blah)
        \\}
    ;
    // The `Str` annotation on `foo_val` pins `create_record`'s return to the
    // concrete `{ foo: Str }`, so the zero-arg thunk is no longer polymorphic
    // (thunks are allowed to generalize, but here nothing is left open). Only the
    // argument mismatch—`rec` lacks the `blah` field `use_record` needs—fires.
    try checkTypesModule(source, .{ .fail_with_all = &.{
        \\**Type Mismatch**
        \\The first argument being passed to this function has the wrong type.
        \\```roc
        \\    use_record(rec)
        \\```
        \\               ^^^
        \\
        \\This argument has the type:
        \\
        \\    { foo: Str }
        \\
        \\But `use_record` needs the first argument to be:
        \\
        \\    { blah: Str, .. }
        \\
        \\**Hint:** This record is missing the field: `blah`
        \\
        \\
    } }, "");
}

// polarity //

test "check type - polarity - output is inferred as open" {
    const source =
        \\mk_my_tag = || MyTag
    ;
    try checkTypesModuleDefs(
        source,
        &.{
            .{ .def = "mk_my_tag", .expected = "() -> [MyTag]" },
        },
    );
}

// polarity: annotated tag unions //

test "check type - polarity - annotated output union is implicitly open for callers" {
    // An extensionless tag union in an output position is open at every
    // instantiation: each caller may use the result at a wider union, and
    // two callers may widen it differently.
    const source =
        \\parse : Str -> [Fail]
        \\parse = |_| Fail
        \\
        \\a : Str -> [Fail, Other]
        \\a = |s| parse(s)
        \\
        \\b : Str -> [Fail, Third]
        \\b = |s| parse(s)
    ;
    try checkTypesModuleDefs(source, &.{
        .{ .def = "parse", .expected = "Str -> [Fail]" },
        .{ .def = "a", .expected = "Str -> [Fail, Other]" },
        .{ .def = "b", .expected = "Str -> [Fail, Third]" },
    });
}

test "check type - polarity - body may not extend the annotated output union" {
    // The annotation bounds the definition: only callers widen the row.
    const source =
        \\parse : Str -> [Fail]
        \\parse = |input| if Str.is_empty(input) Empty else Fail
    ;
    try checkTypesModule(source, .fail_with,
        \\**Type Mismatch**
        \\This expression produces the tag `Empty` but the annotated tag union does not list it.
        \\```roc
        \\parse = |input| if Str.is_empty(input) Empty else Fail
        \\```
        \\                                       ^^^^^
        \\
        \\It has the type:
        \\
        \\    [Empty]
        \\
        \\But the annotation says it should be:
        \\
        \\    [Fail]
        \\
        \\A tag union in an output position is open for the callers of this definition, which may use the result at a wider union, but the annotation still bounds the definition itself: it may only produce the tags the annotation lists.
        \\
        \\
    );
}

test "check type - polarity - a definition producing an unlisted tag keeps its annotated type" {
    // The relation that would add `OtherErr` is refused where the body
    // produces it, so the definition's type is the annotation's, matching
    // the predeclared scheme that method dispatch instantiates (issue 11923).
    const source =
        \\Format := [Default].{
        \\    parse_u8 : Format, {} -> Try(U8, [Bad])
        \\    parse_u8 = |_, _| Err(OtherErr)
        \\}
    ;
    var test_env = try TestEnv.init("Test", source);
    defer test_env.deinit();
    try test_env.assertOneTypeError("Type Mismatch");
    try test_env.assertDefTypeOptions("Test.Format.parse_u8", "Format, {} -> Try(U8, [Bad])", .{ .allow_type_errors = true });
}

test "check type - polarity - an annotated local keeps its enclosing definition's bound" {
    // `r`'s weak bound ends with its own body, but `r`'s row shares a class
    // with the row `run` bounds, so `run`'s bound still refuses `C`.
    const source =
        \\run : ({} -> [A, B]) -> U64
        \\run = |fn| {
        \\    r : [A, B]
        \\    r = fn({})
        \\    n = match fn({}) {
        \\        A => 1
        \\        B => 2
        \\        C => 3
        \\    }
        \\    match r {
        \\        A => n
        \\        B => n + 1
        \\    }
        \\}
    ;
    var test_env = try TestEnv.init("Test", source);
    defer test_env.deinit();
    try test_env.assertOneTypeError("Type Mismatch");
}

test "check type - polarity - a pattern matching an unlisted tag on a bounded value" {
    // `pick` returns `r`, so `r`'s row is the row `pick`'s annotation bounds.
    const source =
        \\run = |flag| {
        \\    r = if flag A else B
        \\    pick : {} -> [A, B]
        \\    pick = |_| r
        \\    n = match r {
        \\        A => 1.U64
        \\        B => 2
        \\        C => 3
        \\    }
        \\    (pick({}), n)
        \\}
    ;
    var test_env = try TestEnv.init("Test", source);
    defer test_env.deinit();
    try test_env.assertOneTypeErrorMsg(
        \\**Type Mismatch**
        \\This pattern matches the tag `C` on a value an annotated definition produces, but that definition's annotated tag union does not list it.
        \\```roc
        \\        C => 3
        \\```
        \\        ^
        \\
        \\It has the type:
        \\
        \\    [C]
        \\
        \\But the annotation says it should be:
        \\
        \\    [A, B]
        \\
        \\A tag union in an output position is open for the callers of this definition, which may use the result at a wider union, but the annotation still bounds the definition itself: it may only produce the tags the annotation lists.
        \\**Hint:** Maybe `C` should be `B`?
        \\
        \\
    );
}

test "check type - polarity - body may produce a subset of the annotated output union" {
    const source =
        \\parse : Str -> [Empty, Fail]
        \\parse = |_| Fail
    ;
    try checkTypesModule(source, .{ .pass = .last_def }, "Str -> [Empty, Fail]");
}

test "check type - polarity - body may not widen through a callee either" {
    // `helper`'s result is open at the call, but `wrap`'s own annotation
    // still bounds what `wrap` produces.
    const source =
        \\helper : Str -> [Fail, Empty]
        \\helper = |_| Fail
        \\
        \\wrap : Str -> [Fail]
        \\wrap = |s| helper(s)
    ;
    try checkTypesModule(source, .fail_first, "Type Mismatch");
}

test "check type - polarity - closed value closes the output row" {
    // A value from a closed source (here an input-position parameter) flows
    // into the output row and closes it: the definition checks, and its
    // published row is closed.
    const source =
        \\id : [A, B] -> [A, B]
        \\id = |x| x
    ;
    try checkTypesModule(source, .{ .pass = .last_def }, "[A, B] -> [A, B]");
}

test "check type - polarity - a caller widens a forwarded closed output row" {
    // `id`'s body forwards its closed input, which closes the result row its
    // annotation leaves open; a call still uses the result at a wider union
    // (design.md "Row Subsumption").
    const source =
        \\id : [A, B] -> [A, B]
        \\id = |x| x
        \\
        \\wider : [A, B] -> [A, B, C]
        \\wider = |x| id(x)
    ;
    var test_env = try TestEnv.init("Test", source);
    defer test_env.deinit();
    try test_env.assertNoErrors();
}

test "check type - polarity - forwarded output row may be widened by its own recursive call" {
    // A recursive call instantiates the annotation's predeclared scheme, whose
    // result row is open. The body forwards its closed parameter into that
    // result through a widening copy (design.md "Row Subsumption"), so the
    // scheme the body publishes has the same open row and the call may widen
    // its own copy, exactly as it may for a body that constructs its result.
    const source =
        \\f : [A] -> [A]
        \\f = |a| if a == A a else {
        \\    _x = [f(a), B]
        \\    a
        \\}
    ;
    try checkTypesModule(source, .{ .pass = .last_def }, "[A] -> [A]");
}

test "check type - polarity - forwarded output row may be widened by a recursive call after an early return" {
    const source =
        \\f : [A] -> [A]
        \\f = |a| {
        \\    if a != A { return a }
        \\    _x = [f(a), B]
        \\    a
        \\}
    ;
    try checkTypesModule(source, .{ .pass = .last_def }, "[A] -> [A]");
}

test "check type - polarity - forwarded output row may be widened by a recursive group member" {
    const source =
        \\f : [A] -> [A]
        \\f = |a| if a == A a else g(a)
        \\
        \\g : [A] -> [A]
        \\g = |a| {
        \\    _x = [f(a), B]
        \\    a
        \\}
    ;
    try checkTypesModule(source, .{ .pass = .last_def }, "[A] -> [A]");
}

test "check type - polarity - forwarded output row may be widened by an annotated local's recursive call" {
    const source =
        \\main = {
        \\    f : [A] -> [A]
        \\    f = |a| if a == A a else {
        \\        _x = [f(a), B]
        \\        a
        \\    }
        \\    f(A)
        \\}
    ;
    try checkTypesModule(source, .{ .pass = .last_def }, "[A]");
}

test "check type - polarity - open output row may be widened by its own recursive call" {
    // The body constructs its result, so the row stays open in the published
    // scheme and the recursive call may widen its own copy.
    const source =
        \\f : [A] -> [A]
        \\f = |a| if a == A A else {
        \\    _x = [f(a), B]
        \\    A
        \\}
    ;
    try checkTypesModule(source, .{ .pass = .last_def }, "[A] -> [A]");
}

test "check type - polarity - closed output row may be used unwidened by its own recursive call" {
    const source =
        \\f : [A] -> [A]
        \\f = |a| if a == A a else {
        \\    _x = [f(a), A]
        \\    a
        \\}
    ;
    try checkTypesModule(source, .{ .pass = .last_def }, "[A] -> [A]");
}

test "check type - polarity - annotated input union stays closed" {
    const source =
        \\handle : [Known] -> Str
        \\handle = |_| "ok"
        \\
        \\bad = handle(Unknown)
    ;
    try checkTypesModule(source, .fail, "Type Mismatch");
}

test "check type - polarity - a callback's argument is an output of the function receiving it" {
    // `use` produces the `[A]` it passes to the callback, so a callback that
    // accepts more tags is still a valid argument.
    const source =
        \\use : ([A] -> Str) -> Str
        \\use = |callback| callback(A)
        \\
        \\accepts_more : [A, B] -> Str
        \\accepts_more = |_| "ok"
        \\
        \\result = use(accepts_more)
    ;
    try checkTypesModule(source, .{ .pass = .{ .def = "result" } }, "Str");
}

test "check type - polarity - a callback's opened argument still bounds the body" {
    const source =
        \\use : ([A] -> Str) -> Str
        \\use = |callback| callback(B)
    ;
    try checkTypesModule(source, .fail, "Type Mismatch");
}

test "check type - polarity - a callback's result is an input of the function receiving it" {
    // `run` consumes the callback's result, so a callback producing a tag
    // the annotation does not list is rejected even though the body ignores
    // the callback.
    const source =
        \\run : (Str -> [Done]) -> Str
        \\run = |_callback| "done"
        \\
        \\produces_more : Str -> [Done, Extra]
        \\produces_more = |_| Extra
        \\
        \\result = run(produces_more)
    ;
    try checkTypesModule(source, .fail, "Type Mismatch");
}

test "check type - polarity - a callback's callback result is an output again" {
    // Two function argument positions down, `[Done]` is produced by `drive`
    // itself (it is the result of the callback `drive` hands to `step`), so a
    // `step` that accepts a callback producing more tags is accepted.
    const source =
        \\drive : ((Str -> [Done]) -> Str) -> Str
        \\drive = |step| step(|_| Done)
        \\
        \\step_more : (Str -> [Done, Extra]) -> Str
        \\step_more = |_| "ok"
        \\
        \\result = drive(step_more)
    ;
    try checkTypesModule(source, .{ .pass = .{ .def = "result" } }, "Str");
}

test "check type - polarity - a forwarded callback result stays closed for callers" {
    // https://github.com/roc-lang/roc/issues/12132
    // The callback's result is consumed by `f`, so the caller's callback may
    // not return a tag the annotation does not list, even though `f` forwards
    // that result to its own (open) output.
    const source =
        \\f : (U64 -> [Before, After]) -> [Before, After]
        \\f = |g| g(1)
        \\
        \\result = f(|_| Oops)
    ;
    try checkTypesModule(source, .fail, "Type Mismatch");
}

test "check type - polarity - a builtin's callback result stays closed for callers" {
    // https://github.com/roc-lang/roc/issues/12132
    // `List.sort_with` consumes its comparator's `[Before, Same, After]`.
    const source =
        \\sorted = [3, 1, 2].sort_with(|a, b| if a < b LT else if a == b EQ else GT)
    ;
    try checkTypesModule(source, .fail, "Type Mismatch");
}

// These fixtures ignore the annotated parameter. No body operation unifies any
// row or leaf beneath it, so the graph records annotation generation itself.
test "check type - polarity - alias and direct annotation graphs agree at both use positions" {
    const declarations =
        \\Consumer : [E] -> Str
        \\Producer(a) : Str -> a
        \\Identity(a) : a
        \\Nested(a) : Producer(a)
        \\Pair : ((Str -> [E]), [F])
        \\ReversedPair : ([F], (Str -> [E]))
        \\Fields : { callback : Str -> [E], tag : [F] }
        \\ReversedFields : { before : [F], callback : Str -> [E] }
        \\Shared(a) : ((a -> [E(a)]), (Str -> [F(a)]))
        \\Wrapped : [Wrap(Str -> [E])]
        \\Handler(a) : a -> Str
        \\LiteralProducer : Producer([E])
        \\LiteralConsumer : Handler([E])
        \\MyResult(a) : Try(a, [MyError])
        \\ResultFn : Str -> MyResult(Str)
        \\N(a) := { produce : Str -> a }
        \\NominalAlias : N([E])
        \\Many(a,b,c,d,e,f,g,h,i) : (a,b,c,d,e,f,g,h,(i -> Str))
        \\Twice : ([E] -> Str) -> Str
    ;
    // Whether each written row opens when the type is an argument of the
    // annotated function. Every row here has one polarity, so the same type
    // as the function's result opens exactly the other rows.
    const Case = struct { alias: []const u8, direct: []const u8, open_as_input: []const bool };
    const cases = [_]Case{
        .{ .alias = "Consumer", .direct = "([E] -> Str)", .open_as_input = &.{true} },
        .{ .alias = "Producer([E])", .direct = "(Str -> [E])", .open_as_input = &.{false} },
        .{ .alias = "Identity([E])", .direct = "[E]", .open_as_input = &.{false} },
        .{ .alias = "Nested([E])", .direct = "(Str -> [E])", .open_as_input = &.{false} },
        .{ .alias = "Identity(Producer([E]))", .direct = "(Str -> [E])", .open_as_input = &.{false} },
        .{ .alias = "(Producer([E]), Producer([E]))", .direct = "((Str -> [E]), (Str -> [E]))", .open_as_input = &.{ false, false } },
        .{ .alias = "Wrapped", .direct = "[Wrap(Str -> [E])]", .open_as_input = &.{ false, false } },
        .{ .alias = "LiteralProducer", .direct = "(Str -> [E])", .open_as_input = &.{false} },
        .{ .alias = "LiteralConsumer", .direct = "([E] -> Str)", .open_as_input = &.{true} },
        .{ .alias = "MyResult(Str)", .direct = "Try(Str, [MyError])", .open_as_input = &.{false} },
        .{ .alias = "Many({},{},{},{},{},{},{},{},[E])", .direct = "({},{},{},{},{},{},{},{},([E] -> Str))", .open_as_input = &.{true} },
        .{ .alias = "(NominalAlias,[F])", .direct = "(N([E]),[F])", .open_as_input = &.{ false, false } },
        .{ .alias = "NominalAlias", .direct = "N([E])", .open_as_input = &.{false} },
        .{ .alias = "ResultFn", .direct = "(Str -> Try(Str, [MyError]))", .open_as_input = &.{false} },
        .{ .alias = "Pair", .direct = "((Str -> [E]), [F])", .open_as_input = &.{ false, false } },
        .{ .alias = "ReversedPair", .direct = "([F], (Str -> [E]))", .open_as_input = &.{ false, false } },
        .{ .alias = "Fields", .direct = "{ callback : Str -> [E], tag : [F] }", .open_as_input = &.{ false, false } },
        .{ .alias = "ReversedFields", .direct = "{ before : [F], callback : Str -> [E] }", .open_as_input = &.{ false, false } },
        .{ .alias = "Shared(a)", .direct = "((a -> [E(a)]), (Str -> [F(a)]))", .open_as_input = &.{ false, false } },
        .{ .alias = "Twice", .direct = "(([E] -> Str) -> Str)", .open_as_input = &.{false} },
        .{ .alias = "Handler(Producer([E]))", .direct = "((Str -> [E]) -> Str)", .open_as_input = &.{true} },
    };
    for (cases) |case| {
        inline for ([_]bool{ true, false }) |as_input| {
            const template = comptime if (as_input)
                "{s}\ndirect : {s} -> Str\ndirect = |_| crash \"unused\"\naliased : {s} -> Str\naliased = |_| crash \"unused\"\n"
            else
                "{s}\ndirect : Str -> {s}\ndirect = |_| crash \"unused\"\naliased : Str -> {s}\naliased = |_| crash \"unused\"\n";
            const source = try std.fmt.allocPrint(testing.allocator, template, .{ declarations, case.direct, case.alias });
            defer testing.allocator.free(source);
            var env = try TestEnv.init("FunctionPolarity", source);
            defer env.deinit();
            try env.assertNoErrors();
            var expected: [4]bool = undefined;
            for (case.open_as_input, 0..) |open, index| expected[index] = open == as_input;
            var direct: PolarityTestGraph = .{};
            defer direct.deinit();
            var aliased: PolarityTestGraph = .{};
            defer aliased.deinit();
            try direct.collectDef(&env, "direct");
            try aliased.collectDef(&env, "aliased");
            try testing.expectEqualSlices(bool, expected[0..case.open_as_input.len], direct.open.items);
            try testing.expectEqualSlices(bool, expected[0..case.open_as_input.len], aliased.open.items);
            // Compare actual structure, extension content, and repeated-variable
            // sharing, with only transparent alias wrappers and fresh IDs erased.
            try testing.expectEqualSlices(u64, direct.nodes.items, aliased.nodes.items);
        }
    }
}

test "check type - polarity - a formal inside and outside a function result shares its row" {
    // Both occurrences stand at the reference's own polarity, and unlike two
    // separately written [E] literals they have exactly one extension: closed
    // at input uses and open at output uses.
    for ([_][]const u8{ "(a, (Str -> a))", "((Str -> a), a)" }) |backing| {
        for ([_]bool{ false, true }) |output| {
            const annotation = if (output) "Str -> Mixed([E])" else "Mixed([E]) -> Str";
            const source = try std.fmt.allocPrint(
                testing.allocator,
                "Mixed(a) : {s}\nvalue : {s}\nvalue = |_| crash \"unused\"\n",
                .{ backing, annotation },
            );
            defer testing.allocator.free(source);
            var env = try TestEnv.init("MixedFormalPolarity", source);
            defer env.deinit();
            try env.assertNoErrors();
            var graph: PolarityTestGraph = .{};
            defer graph.deinit();
            try graph.collectDef(&env, "value");
            try testing.expectEqualSlices(bool, &.{ output, output }, graph.open.items);
            try testing.expectEqual(@as(usize, 2), graph.row_extensions.items.len);
            try testing.expectEqual(graph.row_extensions.items[0], graph.row_extensions.items[1]);
        }
    }
}

const PolarityTestGraph = struct {
    const Error = std.mem.Allocator.Error || error{ TestUnexpectedResult, TestExpectedEqual };

    include_alias_arguments: bool = false,
    nodes: std.ArrayList(u64) = .empty,
    leaves: std.ArrayList(types.Var) = .empty,
    open: std.ArrayList(bool) = .empty,
    row_extensions: std.ArrayList(types.Var) = .empty,

    fn deinit(self: *PolarityTestGraph) void {
        self.nodes.deinit(testing.allocator);
        self.leaves.deinit(testing.allocator);
        self.open.deinit(testing.allocator);
        self.row_extensions.deinit(testing.allocator);
    }

    fn add(self: *PolarityTestGraph, value: u64) std.mem.Allocator.Error!void {
        try self.nodes.append(testing.allocator, value);
    }

    fn collectDef(self: *PolarityTestGraph, env: *TestEnv, name: []const u8) Error!void {
        for (env.module_env.store.sliceDefs(env.module_env.all_defs)) |idx| {
            const def = env.module_env.store.getDef(idx);
            const pattern = env.module_env.store.getPattern(def.pattern);
            if (pattern != .assign) continue;
            if (!std.mem.eql(u8, name, env.module_env.getIdentStoreConst().getText(pattern.assign.ident))) continue;
            return self.collect(&env.module_env.types, ModuleEnv.varFrom(idx));
        }
        return error.TestUnexpectedResult;
    }

    fn collect(self: *PolarityTestGraph, store: *const types.Store, variable: types.Var) Error!void {
        const resolved = store.resolveVar(variable);
        const content = resolved.desc.content;
        if (content == .alias) {
            if (self.include_alias_arguments) {
                for (store.sliceAliasArgs(content.alias)) |arg| try self.collect(store, arg);
            }
            return self.collect(store, store.getAliasBackingVar(content.alias));
        }
        try self.add(@backingInt(std.meta.activeTag(content)));
        switch (content) {
            .flex, .rigid => {
                var index: usize = 0;
                while (index < self.leaves.items.len and self.leaves.items[index] != resolved.var_) : (index += 1) {}
                if (index == self.leaves.items.len) try self.leaves.append(testing.allocator, resolved.var_);
                try self.add(index);
                if (content == .flex) {
                    try testing.expectEqual(@as(usize, 0), content.flex.constraints.len());
                } else {
                    try self.add(content.rigid.name.idx);
                }
            },
            .structure => |structure| {
                try self.add(@backingInt(std.meta.activeTag(structure)));
                switch (structure) {
                    .fn_pure, .fn_effectful, .fn_unbound => |func| {
                        try self.add(func.args.count);
                        for (store.sliceVars(func.args)) |arg| try self.collect(store, arg);
                        try self.collect(store, func.ret);
                        try self.add(func.effect_deps.count);
                        for (store.sliceVars(func.effect_deps)) |dep| try self.collect(store, dep);
                    },
                    .tuple => |tuple| {
                        try self.add(tuple.elems.count);
                        for (store.sliceVars(tuple.elems)) |elem| try self.collect(store, elem);
                    },
                    .record => |record| {
                        try self.add(record.fields.count);
                        for (0..record.fields.count) |i| {
                            const field = store.getRecordFieldAt(record.fields, @intCast(i));
                            try self.add(field.name.idx);
                            try self.collect(store, field.presence.typeVar());
                        }
                        try self.collect(store, record.ext);
                    },
                    .tag_union => |union_| {
                        const ext = store.resolveVar(union_.ext).desc.content;
                        try testing.expect(ext == .flex or (ext == .structure and ext.structure == .empty_tag_union));
                        try self.open.append(testing.allocator, ext == .flex);
                        try self.row_extensions.append(testing.allocator, store.resolveVar(union_.ext).var_);
                        try self.add(union_.tags.count);
                        for (0..union_.tags.count) |i| {
                            const tag = store.getTagAt(union_.tags, @intCast(i));
                            try self.add(tag.name.idx);
                            try self.add(tag.args.count);
                            for (store.sliceVars(tag.args)) |arg| try self.collect(store, arg);
                        }
                        try self.collect(store, union_.ext);
                    },
                    .nominal_type => |nominal| {
                        try self.add(nominal.ident.ident_idx.idx);
                        const args = types.Store.getNominalArgsRange(nominal);
                        try self.add(args.count);
                        for (store.sliceVars(args)) |arg| try self.collect(store, arg);
                    },
                    .empty_record, .empty_tag_union => {},
                }
            },
            .alias, .field_presence, .err => return error.TestUnexpectedResult,
        }
    }
};

test "check type - polarity - alias defers openness to use-site polarity" {
    // `Errs` is written closed. In an output position it is implicitly open
    // for callers (the body is still bounded); in an input position it stays
    // closed. The single expected error is the input-position one.
    const source =
        \\Errs : [E1, E2]
        \\
        \\produce : Str -> Errs
        \\produce = |_| E1
        \\
        \\widened : Str -> [E1, E2, E3]
        \\widened = |s| produce(s)
        \\
        \\consume : Errs -> Str
        \\consume = |_| "ok"
        \\
        \\bad = consume(E3)
    ;
    try checkTypesModule(source, .fail, "Type Mismatch");
}

test "check type - polarity - alias in output position still bounds the body" {
    const source =
        \\Errs : [E1, E2]
        \\
        \\produce : Str -> Errs
        \\produce = |_| E3
    ;
    try checkTypesModule(source, .fail_first, "Type Mismatch");
}

test "check type - polarity - alias reference closes a row the declaration puts in an input position" {
    // The regression this pins: `Handler(e) : e -> Str` puts `e` in an INPUT
    // position, so `Handler([A, B])` written as an output must generate
    // `[A, B]` closed, exactly like the `[A, B] -> Str` it stands for. The
    // reference's own polarity used to reach the argument unchanged, which
    // opened the row and left the annotation unenforced: `process(C)` checked.
    //
    // The body deliberately ignores its parameter. Any body that USES the
    // parameter closes the row on its own and hides the bug.
    const source =
        \\Handler(e) : e -> Str
        \\
        \\process : Handler([A, B])
        \\process = |_tag| "x"
        \\
        \\bad = process(C)
    ;
    try checkTypesModule(source, .fail, "Type Mismatch");
}

test "check type - polarity - the same row written directly is closed" {
    // The control for the test above, and the whole point of it: the alias
    // spelling and the direct spelling are the same type, so they must check
    // the same way. This half was always correct.
    const source =
        \\process : [A, B] -> Str
        \\process = |_tag| "x"
        \\
        \\bad = process(C)
    ;
    try checkTypesModule(source, .fail, "Type Mismatch");
}

test "check type - polarity - alias reference flips a callback's input position" {
    // `Handler([A, B])` in an argument position is a callback `run` passes
    // `[A, B]` to, so the row is an output of `run`, exactly as the direct
    // spelling `([A, B] -> Str) -> Str` is.
    const source =
        \\Handler(e) : e -> Str
        \\
        \\run : Handler([A, B]) -> Str
        \\run = |_h| "ran"
        \\
        \\wide : [A, B, C] -> Str
        \\wide = |_tag| "w"
        \\
        \\out = run(wide)
    ;
    try checkTypesModule(source, .{ .pass = .{ .def = "out" } }, "Str");
}

test "check type - polarity - alias reference still opens a row the declaration puts in an output position" {
    // The feature itself, through the same walk: `Producer(e) : Str -> e`
    // holds `e` in its result, so the applied row is an output independently
    // and stays open for callers.
    const source =
        \\Producer(e) : Str -> e
        \\
        \\produce : Producer([A, B])
        \\produce = |_| A
        \\
        \\consume : [A, B, C] -> Str
        \\consume = |_| "x"
        \\
        \\out = consume(produce("s"))
    ;
    try checkTypesModule(source, .{ .pass = .{ .def = "out" } }, "Str");
}

test "check type - polarity - a formal in both positions is closed" {
    // One variable cannot be open on the output side and closed on the input
    // side, so an invariant formal's argument is generated closed whatever the
    // reference's own polarity is: the output use may not widen it either.
    const source =
        \\Both(e) : { to : e -> Str, from : Str -> e }
        \\
        \\pair : Both([A, B])
        \\pair = { to: |_tag| "x", from: |_| A }
        \\
        \\bad = {
        \\    { to, from: _ } = pair
        \\    to(C)
        \\}
    ;
    try checkTypesModule(source, .fail, "Type Mismatch");
}

// polarity: variance across a module boundary //
//
// The walk reads variance out of the referenced declaration's own annotation,
// and an imported declaration's annotation lives in another module's CIR with
// its formal names interned in another ident store. Its variance is therefore
// UNKNOWN, and unknown is treated as INVARIANT: the argument is generated
// closed whatever the reference's own polarity is. Guessing covariance (which
// is what inheriting the reference's polarity amounts to) un-enforced the
// annotation across the boundary: an imported contravariant or invariant
// alias opened a row the local spelling closes. The four tests below pin both
// sides of that boundary, which previously had assertions on neither.

test "check type - polarity - imported contravariant alias closes the applied row" {
    // The cross-module half of "alias reference closes a row the declaration
    // puts in an input position": `Handler(e) : e -> Str` is contravariant in
    // `e`, and the import must close `[A, B]` exactly as the local spelling
    // does. Accepted before this rule; a Type Mismatch now.
    const source_lib =
        \\module [Handler]
        \\
        \\Handler(e) : e -> Str
    ;
    var lib_env = try TestEnv.init("Lib", source_lib);
    defer lib_env.deinit();

    const source_main =
        \\import Lib
        \\
        \\process : Lib.Handler([A, B])
        \\process = |_tag| "x"
        \\
        \\bad = process(C)
    ;
    var main_env = try TestEnv.initWithImport("Main", source_main, "Lib", &lib_env);
    defer main_env.deinit();
    try main_env.assertOneTypeError("Type Mismatch");
}

test "check type - polarity - imported invariant alias closes the applied row" {
    // The cross-module half of "a formal in both positions is closed".
    // `Both(e)` names `e` in an input position and an output one, so the
    // applied row is closed; the import reaches the same answer by not knowing
    // the variance at all. Accepted before this rule; a Type Mismatch now.
    const source_lib =
        \\module [Both]
        \\
        \\Both(e) : { to : e -> Str, from : Str -> e }
    ;
    var lib_env = try TestEnv.init("Lib", source_lib);
    defer lib_env.deinit();

    const source_main =
        \\import Lib
        \\
        \\pair : Lib.Both([A, B])
        \\pair = { to: |_tag| "x", from: |_| A }
        \\
        \\bad = {
        \\    { to, from: _ } = pair
        \\    to(C)
        \\}
    ;
    var main_env = try TestEnv.initWithImport("Main", source_main, "Lib", &lib_env);
    defer main_env.deinit();
    try main_env.assertOneTypeError("Type Mismatch");
}

test "check type - polarity - imported covariant alias opens the applied row" {
    // Imported declaration equations preserve exactly the local positions.
    const source_lib =
        \\module [Producer]
        \\
        \\Producer(e) : Str -> e
    ;
    var lib_env = try TestEnv.init("Lib", source_lib);
    defer lib_env.deinit();

    const source_main =
        \\import Lib
        \\
        \\produce : Lib.Producer([A, B])
        \\produce = |_| A
        \\
        \\consume : [A, B, C] -> Str
        \\consume = |_| "x"
        \\
        \\out = consume(produce("s"))
    ;
    var main_env = try TestEnv.initWithImport("Main", source_main, "Lib", &lib_env);
    defer main_env.deinit();
    try main_env.assertNoErrors();
}

test "check type - polarity - an imported formal row stays closed under a function argument" {
    // A nested function establishes its input independently of the formal.
    const source_lib =
        \\module [Producer]
        \\
        \\Producer(e) : Str -> e
    ;
    var lib_env = try TestEnv.init("Lib", source_lib);
    defer lib_env.deinit();

    const source_main =
        \\import Lib
        \\
        \\mk : Lib.Producer([A] -> Str)
        \\mk = |_| |_tag| "x"
        \\
        \\bad = mk("s")(C)
    ;
    var main_env = try TestEnv.initWithImport("Main", source_main, "Lib", &lib_env);
    defer main_env.deinit();
    try main_env.assertOneTypeError("Type Mismatch");
}

test "check type - polarity - a builtin application's row still opens for callers" {
    // The regression guard for the rule above: compiler-owned declarations are
    // KNOWN covariant, not unknown. A `.builtin` application (`List`, `Box`,
    // the numerics) must keep holding its argument covariantly, so a row
    // inside one, in an output position, still opens for callers. If this
    // starts failing, the unknown answer has leaked onto the builtins.
    const source =
        \\produce : Str -> List([A, B])
        \\produce = |_| [A]
        \\
        \\consume : List([A, B, C]) -> Str
        \\consume = |_| "x"
        \\
        \\out = consume(produce("s"))
    ;
    try checkTypesModule(source, .{ .pass = .{ .def = "out" } }, "Str");
}

test "check type - polarity - a builtin Try error row still opens for callers" {
    // The other half of the same guard, and the one with teeth: `Try(ok, err)`
    // is declared in the `Builtin` module, so a written `Try` is an EXTERNAL
    // reference, not a `.builtin` application. Builtin-module declarations are
    // compiler-owned and covariant, so they must be excluded from the unknown
    // answer; treating them as unknown would close every annotated error row
    // in the language.
    const source =
        \\parse : Str -> Try(U8, [Fail])
        \\parse = |_| Err(Fail)
        \\
        \\wider : Str -> Try(U8, [Fail, Other])
        \\wider = |s| parse(s)
    ;
    try checkTypesModule(source, .{ .pass = .{ .def = "wider" } }, "Str -> Try(U8, [Fail, Other])");
}

test "check type - polarity - a formal reached through a nested alias composes through both" {
    // Variance composes across declarations: `Outer(e) : Inner(e)` and
    // `Inner(x) : x -> Str` place `e` in an input position two declarations
    // down, so `Outer([A, B])` written as an output still closes the row.
    const source =
        \\Inner(x) : x -> Str
        \\Outer(e) : Inner(e)
        \\
        \\process : Outer([A, B])
        \\process = |_tag| "x"
        \\
        \\bad = process(C)
    ;
    try checkTypesModule(source, .fail, "Type Mismatch");
}

test "check type - polarity - a nominal declaration's input position closes the applied row too" {
    // A nominal declaration substitutes its formals the same way an alias
    // does, so the walk models it the same way.
    const source =
        \\Consumer(e) := { f : e -> Str }
        \\
        \\make : Consumer([A, B])
        \\make = Consumer.{ f: |_tag| "x" }
        \\
        \\bad = {
        \\    Consumer.{ f } = make
        \\    f(C)
        \\}
    ;
    try checkTypesModule(source, .fail, "Type Mismatch");
}

test "check type - polarity - empty tag union stays closed in output position" {
    // `[]` asserts uninhabitedness (eg `Try(a, [])` needs no `Err` branch);
    // polarity must not open it, so producing any error tag is rejected.
    const source =
        \\never : {} -> Try(U8, [])
        \\never = |{}| Err(Boom)
    ;
    try checkTypesModule(source, .fail, "Type Mismatch");
}

test "check type - polarity - annotated value body is bounded" {
    const source =
        \\e : [Boom]
        \\e = Bang
    ;
    try checkTypesModule(source, .fail_first, "Type Mismatch");
}

test "check type - value rows - an annotated top-level constant's row is quantified" {
    // `e : [Boom]` opens its row implicitly in an output position, and the
    // row carries no requirement, so `e` quantifies it (design.md
    // "Polymorphic Constants"): the `match` reads `e` at `[A, Boom, ..]`, and
    // `A`, which `e` never produces, is unmatchable (design.md "Pattern-Only
    // Tags").
    const source =
        \\e : [Boom]
        \\e = Boom
        \\
        \\describe = match e {
        \\    Boom => "boom"
        \\    A => "a"
        \\    _ => "other"
        \\}
    ;
    try checkTypesModule(source, .fail_first, "Unmatchable Pattern");
}

test "check type - value rows - returning an annotated top-level value widens the function's result" {
    // Flowing into an annotated function's result is not a use of `e` at a
    // wider union: the result relates to a widening copy (design.md "Row
    // Subsumption"), so `use_a`'s result is `[A, Boom]` while `e` stays
    // `[Boom]`.
    const source =
        \\e : [Boom]
        \\e = Boom
        \\
        \\use_a : Str -> [A, Boom]
        \\use_a = |_| e
    ;
    var test_env = try TestEnv.init("Test", source);
    defer test_env.deinit();
    try test_env.assertNoErrors();
    try test_env.assertDefType("e", "[Boom]");
}

test "check type - value rows - an unannotated top-level constant's row is instantiated by each use" {
    // `e`'s row carries no requirement, so `e` quantifies it (design.md
    // "Polymorphic Constants"): the call reads `e` at `[Aa, Boom, ..]` and the
    // `match` at `[Boom, Zed, ..]`, and `e` itself stays `[Boom]`. Nothing
    // produces `Zed`, so its branch is reported as unmatchable (design.md
    // "Pattern-Only Tags").
    const source =
        \\e = Boom
        \\
        \\first : [Aa, Boom, ..] -> Str
        \\first = |tag| match tag {
        \\    Aa => "aa"
        \\    Boom => "boom"
        \\    _ => "other"
        \\}
        \\
        \\second = match e {
        \\    Boom => "boom"
        \\    Zed => "zed"
        \\    _ => "other"
        \\}
        \\
        \\both = "${first(e)} ${second}"
    ;
    var test_env = try TestEnv.init("Test", source);
    defer test_env.deinit();
    try test_env.assertOneTypeWarning("Unmatchable Pattern");
    try test_env.assertDefTypeOptions("e", "[Boom]", .{ .allow_type_errors = true });
}

test "check type - value rows - a constant is used at two different closed unions" {
    // `e`'s row carries no requirement, so each use instantiates it at its
    // own closed union (design.md "Polymorphic Constants").
    const source =
        \\e = Boom
        \\
        \\first : [Boom, Zed] -> Str
        \\first = |_| "first"
        \\
        \\last : [Aa, Boom] -> Str
        \\last = |_| "last"
        \\
        \\both = "${first(e)} ${last(e)}"
    ;
    try checkTypesModule(source, .{ .pass = .last_def }, "Str");
}

test "check type - value rows - an importer instantiates a constant's quantified row" {
    // `e`'s row carries no requirement, so `e` quantifies it (design.md
    // "Polymorphic Constants"): `choice` reads `e` at `[A, Boom, ..]`, `e`
    // stays `[Boom]`, and an importer instantiates it at any wider union.
    const source_lib =
        \\module [e, choice]
        \\
        \\e = Boom
        \\
        \\choice = if Bool.True e else A
    ;
    var lib_env = try TestEnv.init("Lib", source_lib);
    defer lib_env.deinit();
    try std.testing.expectEqual(@as(usize, 0), try lib_env.typeProblemCount());
    try lib_env.assertDefTypeOptions("e", "[Boom]", .{ .allow_type_errors = false, .allow_can_errors = true });

    const source_same =
        \\import Lib
        \\
        \\same : [A, Boom]
        \\same = Lib.e
    ;
    var same_env = try TestEnv.initWithImport("Same", source_same, "Lib", &lib_env);
    defer same_env.deinit();
    try same_env.assertNoErrors();

    const source_wider =
        \\import Lib
        \\
        \\wider : [A, Boom, C]
        \\wider = Lib.e
    ;
    var wider_env = try TestEnv.initWithImport("Wider", source_wider, "Lib", &lib_env);
    defer wider_env.deinit();
    try wider_env.assertNoErrors();
}

test "check type - polarity - a defaulted field use of an annotated constant instantiates its row" {
    // A defaulted record field's default expression is an ordinary USE SITE
    // of `e`. `e : [Boom]` quantifies its implicitly opened row (design.md
    // "Polymorphic Constants"), so a field typed `[A, Boom]` defaults to an
    // instance of it, although that use is checked later than every other
    // use (`checkPendingDefaults` is the first pass of `finalizeTypes`).
    const source =
        \\e : [Boom]
        \\e = Boom
        \\
        \\Cfg := { mode : [A, Boom] ?? e }
    ;
    var test_env = try TestEnv.init("Test", source);
    defer test_env.deinit();
    try test_env.assertNoErrors();
}

test "check type - polarity - a defaulted field use at the annotated width is clean" {
    // Control for the test above: the same program with nothing to widen.
    // Proves the report it guards against was about the use-site widening and
    // not about defaulted fields as such.
    const source =
        \\e : [A, Boom]
        \\e = Boom
        \\
        \\Cfg := { mode : [A, Boom] ?? e }
    ;
    var test_env = try TestEnv.init("Test", source);
    defer test_env.deinit();
    try test_env.assertNoErrors();
}

test "check type - polarity - a thunk's open row is instantiated per use" {
    // A value cannot quantify a row (`..` on a value annotation is rejected),
    // but a thunk's implicitly open output row is instantiated fresh by each
    // call.
    const source =
        \\e : {} -> [Boom]
        \\e = |{}| Boom
        \\
        \\use_a : Str -> [A, Boom]
        \\use_a = |_| e({})
        \\
        \\use_b : Str -> [B, Boom]
        \\use_b = |_| e({})
    ;
    try checkTypesModuleDefs(source, &.{
        .{ .def = "use_a", .expected = "Str -> [A, Boom]" },
        .{ .def = "use_b", .expected = "Str -> [B, Boom]" },
    });
}

test "check type - polarity - where-method return stays closed inside the body" {
    // A where-method signature is a function the constrained code receives,
    // so its return sits in an input position: closed, and matchable
    // exhaustively without a wildcard.
    const source =
        \\describe : a -> Str where [a.status : a -> [Ok(Str), Err(Str)]]
        \\describe = |x| match x.status() {
        \\    Ok(s) => s
        \\    Err(e) => e
        \\}
    ;
    try checkTypesModule(source, .{ .pass = .last_def }, "a -> Str where [a.status : a -> [Err(Str), Ok(Str)]]");
}

test "check type - polarity - where-method argument is closed as written" {
    // A where-method's arguments are inputs: closed as written, for the
    // constrained body (it may only pass listed tags) and for an
    // implementation (it must accept exactly the listed tags).
    const source =
        \\show : a -> Str where [a.render : a, [Compact, Pretty] -> Str]
        \\show = |x| x.render(Compact)
        \\
        \\Doc := [Doc].{
        \\    render : Doc, [Compact, Pretty] -> Str
        \\    render = |_, _| "doc"
        \\}
        \\
        \\out = show(Doc.Doc)
    ;
    try checkTypesModule(source, .{ .pass = .{ .def = "out" } }, "Str");
}

test "check type - polarity - where-method Try result flows through ? into an equal annotated row" {
    // The method's error row is closed (callback reading); `?` re-raises it
    // into `load`'s implicitly open row, which lists exactly those errors,
    // so the row closes and the definition checks.
    const source =
        \\load : a -> Try(Str, [NotFound]) where [a.fetch : a -> Try(Str, [NotFound])]
        \\load = |x| {
        \\    s = x.fetch()?
        \\    Ok(s)
        \\}
    ;
    try checkTypesModule(source, .{ .pass = .last_def }, "a -> Try(Str, [NotFound]) where [a.fetch : a -> Try(Str, [NotFound])]");
}

test "check type - polarity - where-method Try result flows through ? into a wider annotated row" {
    // Each body use instantiates the where-method signature, so the `?`
    // re-raise carries a fresh open row into `load`'s wider annotated row.
    const source =
        \\load : a -> Try(Str, [NotFound, Other]) where [a.fetch : a -> Try(Str, [NotFound])]
        \\load = |x| {
        \\    s = x.fetch()?
        \\    Ok(s)
        \\}
    ;
    try checkTypesModule(source, .{ .pass = .last_def }, "a -> Try(Str, [NotFound, Other]) where [a.fetch : a -> Try(Str, [NotFound])]");
}

test "check type - polarity - where-method result may be widened by the body" {
    const source =
        \\describe : a -> [Ok(Str), Err(Str), Extra] where [a.status : a -> [Ok(Str), Err(Str)]]
        \\describe = |x| x.status()
    ;
    try checkTypesModule(source, .{ .pass = .last_def }, "a -> [Err(Str), Extra, Ok(Str)] where [a.status : a -> [Err(Str), Ok(Str)]]");
}

test "check type - polarity - two uses of a where-method in one body are independent" {
    // One use closes its copy with an exhaustive match; the other widens its
    // copy into the return row. Neither affects the signature.
    const source =
        \\both : a -> [Ok(Str), Err(Str), Extra] where [a.status : a -> [Ok(Str), Err(Str)]]
        \\both = |x| {
        \\    first = match x.status() {
        \\        Ok(s) => s
        \\        Err(e) => e
        \\    }
        \\    if Str.is_empty(first) Extra else x.status()
        \\}
    ;
    try checkTypesModule(source, .{ .pass = .last_def }, "a -> [Err(Str), Extra, Ok(Str)] where [a.status : a -> [Err(Str), Ok(Str)]]");
}

test "check type - polarity - where-method implementation may return a subset" {
    const source =
        \\describe : a -> Str where [a.status : a -> [Ok(Str), Err(Str)]]
        \\describe = |x| match x.status() {
        \\    Ok(s) => s
        \\    Err(e) => e
        \\}
        \\
        \\Job := [Pending].{
        \\    status : Job -> [Ok(Str)]
        \\    status = |_| Ok("pending")
        \\}
        \\
        \\out = describe(Job.Pending)
    ;
    try checkTypesModule(source, .{ .pass = .{ .def = "out" } }, "Str");
}

test "check type - polarity - where-method implementation may not return an unlisted tag" {
    // The obligation closes the signature's row, so an implementation
    // returning `Timeout` is rejected even though the body would have
    // re-raised it: the body's uses closed their own copies.
    const source =
        \\describe : a -> Str where [a.status : a -> [Ok(Str), Err(Str)]]
        \\describe = |x| match x.status() {
        \\    Ok(s) => s
        \\    Err(e) => e
        \\}
        \\
        \\Job := [Pending].{
        \\    status : Job -> [Ok(Str), Err(Str), Timeout]
        \\    status = |_| Timeout
        \\}
        \\
        \\bad = describe(Job.Pending)
    ;
    try checkTypesModule(source, .fail_first, "Type Mismatch");
}

test "check type - polarity - where-method row nested in the result stays closed as written" {
    // Only the positions within the row coercion's reach open per use
    // (design.md "Closed Result Rows At Template Boundaries"): the direct
    // result row and a `Try` result's rows. A row inside a `List` is generated
    // as written, so the body use that widens it is an ordinary mismatch at
    // the use. `Job`'s implementation
    // publishes the closed row—the case the adapter exists for, which it
    // cannot reach here.
    const source =
        \\describe : a -> List([Ok(Str), Err(Str), Extra]) where [a.statuses : a -> List([Ok(Str), Err(Str)])]
        \\describe = |x| x.statuses()
        \\
        \\closed_statuses : List([Ok(Str), Err(Str)])
        \\closed_statuses = [Ok("cv")]
        \\
        \\Job := [Pending].{
        \\    statuses : Job -> List([Ok(Str), Err(Str)])
        \\    statuses = |_| closed_statuses
        \\}
    ;
    // The region is the body use, not the signature and not the obligation.
    try checkTypesModule(source, .fail_with,
        \\**Type Mismatch**
        \\This expression is used in an unexpected way.
        \\```roc
        \\describe = |x| x.statuses()
        \\```
        \\               ^^^^^^^^^^^^
        \\
        \\It has the type:
        \\
        \\    List([Err(Str), Ok(Str)])
        \\
        \\But the annotation says it should be:
        \\
        \\    List([Err(Str), Extra, Ok(Str)])
        \\
        \\
    );
}

test "check type - polarity - alias-referenced row nested in the result stays closed as written" {
    // The same rule through a declaration REFERENCE. An alias declaration body
    // defers EVERY extensionless tag union it writes, at any depth, because the
    // declaration cannot know where its uses will put it. The reference decides
    // that per position: `Statuses` stands in the signature's direct result, so
    // only a marker on that result's own row stays deferred, and the one inside
    // the `List` closes exactly as the inline spelling above closes it.
    //
    // Before the reference walk became position-aware, this program CHECKED and
    // then panicked in `unifyTagRows` during lowering, because the nested row
    // reopened per use, outside the row coercion's reach.
    const source =
        \\Statuses : List([Ok(Str), Err(Str)])
        \\
        \\describe : a -> List([Ok(Str), Err(Str), Extra]) where [a.statuses : a -> Statuses]
        \\describe = |x| x.statuses()
        \\
        \\closed_statuses : Statuses
        \\closed_statuses = [Ok("cv")]
        \\
        \\Job := [Pending].{
        \\    statuses : Job -> Statuses
        \\    statuses = |_| closed_statuses
        \\}
    ;
    // The region is the body use, not the signature and not the obligation; the
    // method's result is reported by the alias name it was written with.
    try checkTypesModule(source, .fail_with,
        \\**Type Mismatch**
        \\This expression is used in an unexpected way.
        \\```roc
        \\describe = |x| x.statuses()
        \\```
        \\               ^^^^^^^^^^^^
        \\
        \\It has the type:
        \\
        \\    Statuses
        \\
        \\But the annotation says it should be:
        \\
        \\    List([Err(Str), Extra, Ok(Str)])
        \\
        \\
    );
}

test "check type - polarity - alias-referenced Try error row is still reachable" {
    // The positive control for the test above: a reference whose declaration
    // body IS a reachable position keeps its marker deferred, so the body use
    // may widen it. `Res` stands in the signature's direct result and its
    // body is a `Try`, whose ERROR argument a use may widen—so the
    // marker on `[NotFound]` survives the reference and `load` may return the
    // wider row.
    const source =
        \\Res : Try(Str, [NotFound])
        \\
        \\load : a -> Try(Str, [NotFound, Other]) where [a.fetch : a -> Res]
        \\load = |x| {
        \\    s = x.fetch()?
        \\    Ok(s)
        \\}
        \\
        \\closed_res : Res
        \\closed_res = Ok("hit")
        \\
        \\Src := [S].{
        \\    fetch : Src -> Res
        \\    fetch = |_| closed_res
        \\}
        \\
        \\out = load(Src.S)
    ;
    try checkTypesModule(source, .{ .pass = .{ .def = "out" } }, "Try(Str, [NotFound, Other])");
}

test "check type - polarity - nested widening is rejected even against an open implementation" {
    // Deliberate narrowing: before the adapter-reach restriction this checked,
    // because the nested row opened per use and the implementation's row was
    // open enough to accept the widened request. The restriction is a
    // generation-time rule about the signature, not a fact about whichever
    // implementation the obligation resolves to, so the body use is rejected
    // here too. The set of accepted positions grows with the coercion
    // generator.
    const source =
        \\describe : a -> List([Ok(Str), Err(Str), Extra]) where [a.statuses : a -> List([Ok(Str), Err(Str)])]
        \\describe = |x| x.statuses()
        \\
        \\Job := [Pending].{
        \\    statuses : Job -> List([Ok(Str), Err(Str)])
        \\    statuses = |_| [Ok("job")]
        \\}
    ;
    try checkTypesModule(source, .fail_with,
        \\**Type Mismatch**
        \\This expression is used in an unexpected way.
        \\```roc
        \\describe = |x| x.statuses()
        \\```
        \\               ^^^^^^^^^^^^
        \\
        \\It has the type:
        \\
        \\    List([Err(Str), Ok(Str)])
        \\
        \\But the annotation says it should be:
        \\
        \\    List([Err(Str), Extra, Ok(Str)])
        \\
        \\
    );
}

test "check type - polarity - a where-method result's closed ok row is not widened into the annotated result" {
    // A where-method's rows in the arguments of `Try` are generated as
    // written, and no coercion reaches an argument of a named type, so
    // `x.m()` does not fit a result whose ok row lists another tag.
    const source =
        \\describe : a -> Try([Some(Str), None], [E1]) where [a.m : a -> Try([Some(Str)], [E1])]
        \\describe = |x| x.m()
    ;
    var test_env = try TestEnv.init("Test", source);
    defer test_env.deinit();
    try test_env.assertOneTypeError("Type Mismatch");
}

test "check type - polarity - a where-method result's closed ok row is rebuilt into the annotated result" {
    // Rebuilding the ok value constructs it at the result's row.
    const source =
        \\describe : a -> Try([Some(Str), None], [E1]) where [a.m : a -> Try([Some(Str)], [E1])]
        \\describe = |x| x.m().map_ok(|Some(s)| Some(s))
        \\
        \\closed_try : Try([Some(Str)], [E1])
        \\closed_try = Ok(Some("cv"))
        \\
        \\Job := [Pending].{
        \\    m : Job -> Try([Some(Str)], [E1])
        \\    m = |_| closed_try
        \\}
    ;
    var test_env = try TestEnv.init("Test", source);
    defer test_env.deinit();
    try test_env.assertNoErrors();
    try test_env.assertDefType("describe", "a -> Try([None, Some(Str)], [E1]) where [a.m : a -> Try([Some(Str)], [E1])]");
}

test "check type - polarity - explicit anonymous ext in a function's output position warns redundant" {
    // A function generalizes regardless of the `..`, and its output union is
    // implicitly open, so the `..` adds nothing.
    const source =
        \\parse : Str -> [Fail, Ok, ..]
        \\parse = |_| Ok
    ;
    try checkTypesModule(source, .{ .pass_with_warnings = .{
        .def = .last_def,
        .warnings = &.{"Redundant Open Tag Union"},
    } }, "Str -> [Fail, Ok]");
}

test "check type - polarity - named ext in output position does not warn" {
    const source =
        \\parse : Str -> [Fail, Ok, ..others]
        \\parse = |_| Ok
    ;
    try checkTypesModule(source, .{ .pass = .last_def }, "Str -> [Fail, Ok, ..others]");
}

test "check type - polarity - explicit anonymous ext on a constant is redundant" {
    // A constant quantifies its implicitly opened output row (design.md
    // "Polymorphic Constants"), so a written `..` adds nothing, as on a
    // function's result.
    const source =
        \\e : [Boom, ..]
        \\e = Boom
    ;
    try checkTypesModule(source, .fail, "Redundant Open Tag Union");
}

test "check type - polarity - explicit anonymous ext in an input position does not warn" {
    const source =
        \\handle : [Known, ..] -> Str
        \\handle = |_| "ok"
    ;
    try checkTypesModule(source, .{ .pass = .last_def }, "[Known, ..] -> Str");
}

test "check type - polarity - constrained body may not pass an unlisted method argument" {
    const source =
        \\show : a -> Str where [a.render : a, [Compact, Pretty] -> Str]
        \\show = |x| x.render(Verbose)
    ;
    try checkTypesModule(source, .fail_first, "Type Mismatch");
}

// polarity: derivation closes implicitly open rows (closeTagRowsForDerivation) //

test "check type - polarity - derived map closes implicitly open payload rows" {
    // `wrap`'s result is open at the call, and so are the two unions inside
    // its payload. A derived map determines the payload exactly, so all of
    // them close before the payload is selected: left open, the two payload
    // rows would read as two type variables and defeat the selection.
    const source =
        \\wrap : Str -> [Found({ color : [Red, Green], size : [Small, Large] }), Missing]
        \\wrap = |_| Missing
        \\
        \\out = wrap("x").map(|found| found.color)
    ;
    try checkTypesModule(source, .{ .pass = .last_def }, "[Found([Green, Red]), Missing]");
}

test "check type - polarity - derived parser accepts an implicitly open Missing row" {
    // The `[Missing]` optional-field convention is written closed; in an
    // output position it is implicitly open, and the derived parser closes
    // it back before judging the field.
    const source =
        \\parse_user : Str -> Try({ name : Str, nick : Try(Str, [Missing]) }, [InvalidJson(Str)])
        \\parse_user = |s| Json.parse(s)
    ;
    try checkTypesModule(source, .{ .pass = .last_def }, "Str -> Try({ name: Str, nick: Try(Str, [Missing]) }, [InvalidJson(Str)])");
}

test "check type - polarity - derived encoder closes an implicitly open Missing row" {
    // The encoder side recognizes the optional-field convention only on an
    // exactly closed `[Missing]`, so the value's implicitly opened row must
    // collapse before the field is judged.
    const source =
        \\user : { name : Str, nick : Try(Str, [Missing]) }
        \\user = { name: "a", nick: Err(Missing) }
        \\
        \\out = Json.to_str(user)
    ;
    try checkTypesModule(source, .{ .pass = .last_def }, "Str");
}

test "check type - polarity - derivation closes a local alias marker used directly" {
    // A block-local alias declaration stores a polarity marker as the ext of
    // its `[Missing]`. `Shape.parser_for` consumes the declaration var
    // without instantiation, so nothing else ever resolves that marker; the
    // derivation closes it (RedirectRule.derivation_marker_ext_closure), and
    // the field is the `Try(_, [Missing])` optional field it was written as.
    const source =
        \\Format := [Default].{
        \\  rename_field : Format, Str -> Str
        \\  rename_field = |_, name| name
        \\
        \\  parse_str : Format, State -> Try({ value : Str, rest : State }, [FormatError])
        \\  parse_str = |_, state|
        \\    match state {
        \\      Present(value) => Ok({ value, rest: Done })
        \\      Done => Err(FormatError)
        \\    }
        \\
        \\  parse_record_start : Format, State -> Try([Counted({ len : U64, rest : State }), Uncounted(State)], [FormatError])
        \\  parse_record_start = |_, state| Ok(Uncounted(state))
        \\
        \\  parse_record_field : Format,
        \\  Encoding.FieldName.FieldNames(_shape),
        \\  State -> Try(
        \\    [
        \\      Field({ field : Encoding.FieldName(_shape), rest : State }),
        \\      TryField({ name : Str, rest : State }),
        \\      TryFieldCaseless({ name : Str, rest : State }),
        \\      Continue(State),
        \\      Done(State),
        \\    ],
        \\    [FormatError],
        \\  )
        \\  parse_record_field = |_, _, state|
        \\    match state {
        \\      Present(_) => Ok(TryField({ name: "name", rest: state }))
        \\      Done => Ok(Done(state))
        \\    }
        \\
        \\  parse_record_after_field : Format, State -> Try([Continue(State), Done(State)], [FormatError])
        \\  parse_record_after_field = |_, state| Ok(Continue(state))
        \\
        \\  skip_record_field : Format, State -> Try(State, [FormatError])
        \\  skip_record_field = |_, _| Ok(Done)
        \\}
        \\
        \\State := [Present(Str), Done]
        \\
        \\main : State -> Try({ name : Try(Str, [Missing]) }, [FormatError])
        \\main = |state| {
        \\  Shape : { name : Try(Str, [Missing]) }
        \\  parse_shape = Shape.parser_for(Format.Default)
        \\  parsed = parse_shape(state)?
        \\  Ok(parsed.value)
        \\}
    ;
    try checkTypesModule(source, .{ .pass = .{ .def = "main" } }, "State -> Try({ name: Try(Str, [Missing]) }, [FormatError])");
}

test "check type - polarity - derived parser closes an implicitly open Dict key union" {
    // The key union sits inside the nominal's args; the walk reaches it
    // there, and the closed unit union is a key-string key.
    const source =
        \\parse_counts : Str -> Try(Dict([Active, Paused], U64), [InvalidJson(Str)])
        \\parse_counts = |s| Json.parse(s)
    ;
    try checkTypesModule(source, .{ .pass = .last_def }, "Str -> Try(Dict([Active, Paused], U64), [InvalidJson(Str)])");
}

test "check type - polarity - derivation leaves a rigid tag-row extension rejected" {
    // Only unbound flex extensions collapse. A named rigid extension may
    // carry tags no parser was checked for, so the derivation stays rejected.
    const source =
        \\parse_open : Str -> Try([Friendly, ..tags], [InvalidJson(Str)])
        \\parse_open = |json| Json.parse(json)
    ;
    try checkTypesModule(source, .fail_first, "Missing Method");
}

test "check type - polarity - derived encoder closes a Missing row reached through an alias marker" {
    // The alias declaration stores a polarity marker as the ext of its
    // `[Missing]`, and instantiating `Shape` for `user`'s annotation resolves
    // that marker to a fresh flex, so the row is open when the encoder
    // derivation reaches it. The encoder recognizes the optional-field
    // convention only on an exactly closed `[Missing]`
    // (missingTryInfoFromNominal), so left open the field is `missing
    // method`; the derivation closes the row first.
    const source =
        \\Shape : { name : Str, nick : Try(Str, [Missing]) }
        \\
        \\user : Shape
        \\user = { name: "a", nick: Err(Missing) }
        \\
        \\out = Json.to_str(user)
    ;
    try checkTypesModule(source, .{ .pass = .last_def }, "Str");
}

test "check type - polarity - derived parser accepts a Missing row reached through an alias marker" {
    // The same alias marker, instantiated for the parser's result type, so
    // the `[Missing]` row is open at the derivation site. This row does not
    // depend on closeTagRowsForDerivation: parser eligibility already
    // accepts an open `[Missing, ..flex]` as the wildcard optional field
    // (unboundTryInfoFromNominal), and pinWildcardOptionalParseField would
    // pin it to `[Missing]` during validation if the walker had not already
    // closed it at constraint resolution. Pinned here for the alias-marker
    // path itself, which is the shape of issue 10121's `Shape`.
    const source =
        \\Shape : { name : Str, nick : Try(Str, [Missing]) }
        \\
        \\parse_user : Str -> Try(Shape, [InvalidJson(Str)])
        \\parse_user = |s| Json.parse(s)
    ;
    try checkTypesModule(source, .{ .pass = .last_def }, "Str -> Try({ name: Str, nick: Try(Str, [Missing]) }, [InvalidJson(Str)])");
}

test "check type - polarity - derived encoder closes a Null row reached through an alias marker" {
    // The nullable-field convention shares the closed-row requirement: the
    // encoder accepts `Try(_, [Null])` only on an exactly closed `[Null]`
    // (nullTryInfoFromNominal), so the alias marker's fresh flex must
    // collapse before the field is judged.
    const source =
        \\Shape : { name : Str, nick : Try(Str, [Null]) }
        \\
        \\user : Shape
        \\user = { name: "a", nick: Err(Null) }
        \\
        \\out = Json.to_str(user)
    ;
    try checkTypesModule(source, .{ .pass = .last_def }, "Str");
}

test "check type - polarity - derived parser closes a Null row reached through an alias marker" {
    // Parser eligibility likewise recognizes `Try(_, [Null])` only on an
    // exactly closed `[Null]`; unlike `[Missing]`, an open `[Null, ..flex]`
    // has no wildcard-optional fallback, so left open the field is `missing
    // method`.
    const source =
        \\Shape : { name : Str, nick : Try(Str, [Null]) }
        \\
        \\parse_user : Str -> Try(Shape, [InvalidJson(Str)])
        \\parse_user = |s| Json.parse(s)
    ;
    try checkTypesModule(source, .{ .pass = .last_def }, "Str -> Try({ name: Str, nick: Try(Str, [Null]) }, [InvalidJson(Str)])");
}

test "check type - polarity - input is inferred as closed" {
    const source =
        \\mk_my_tag = |MyTag as a| a
    ;
    try checkTypesModuleDefs(
        source,
        &.{
            .{ .def = "mk_my_tag", .expected = "[MyTag] -> [MyTag]" },
        },
    );
}

test "check type - wildcard match is inferred as open" {
    const source =
        \\test = |x| {
        \\  match(x) {
        \\    Red => Try.Ok(x)
        \\    _ => Try.Err("Not red")
        \\  }
        \\}
    ;
    try checkTypesModuleDefs(
        source,
        &.{
            .{ .def = "test", .expected = "[Red, ..a] -> Try([Red, ..a], err)\n  where [err.from_quote : Str -> Try(err, [BadQuotedBytes(Str)])]" },
        },
    );
}

test "check type - exhaustive match is inferred as closed" {
    const source =
        \\test = |x| {
        \\  match(x) {
        \\    Red => Try.Ok(x)
        \\  }
        \\}
    ;
    try checkTypesModuleDefs(
        source,
        &.{
            .{ .def = "test", .expected = "[Red] -> Try([Red], _err)" },
        },
    );
}

test "check type - annotation with named open ext prevents closing" {
    // Using a named ext var `..a` links both occurrences to the same rigid,
    // so the annotation unification succeeds and the match cannot close it.
    // A wildcard is needed because the rigid ext means unknown tags could exist.
    const source =
        \\test : [Red, ..a] -> Try([Red, ..a], err)
        \\test = |x| {
        \\  match(x) {
        \\    Red => Try.Ok(x)
        \\    _ => Try.Ok(x)
        \\  }
        \\}
    ;
    try checkTypesModuleDefs(
        source,
        &.{
            .{ .def = "test", .expected = "[Red, ..a] -> Try([Red, ..a], err)" },
        },
    );
}

test "check type - annotation with open ext without wildcard is non-exhaustive" {
    // The annotation says [Red, ..a] so matching only Red without a wildcard
    // is non-exhaustive—unknown tags could exist.
    const source =
        \\test : [Red, ..a] -> Try([Red, ..a], err)
        \\test = |x| {
        \\  match(x) {
        \\    Red => Try.Ok(x)
        \\  }
        \\}
    ;
    try checkTypesModule(source, .fail, "Non Exhaustive Match");
}

test "check type - exhaustive match with nested payload is inferred as closed" {
    const source =
        \\test = |x| {
        \\  match(x) {
        \\    Ok(Red) => "red"
        \\    Ok(Blue) => "blue"
        \\    Err(msg) => msg
        \\  }
        \\}
    ;
    try checkTypesModuleDefs(
        source,
        &.{
            .{ .def = "test", .expected = "[Err(a), Ok([Blue, Red])] -> a\n  where [a.from_quote : Str -> Try(a, [BadQuotedBytes(Str)])]" },
        },
    );
}

test "check type - exhaustive match with nested payload with wildcard is inferred as open" {
    const source =
        \\test = |x| {
        \\  match(x) {
        \\    Ok(Red) => "red"
        \\    Ok(Blue) => "blue"
        \\    Ok(_) => "unknown"
        \\    Err(msg) => msg
        \\  }
        \\}
    ;
    try checkTypesModuleDefs(
        source,
        &.{
            .{ .def = "test", .expected = "[Err(a), Ok([Blue, Red, ..])] -> a\n  where [a.from_quote : Str -> Try(a, [BadQuotedBytes(Str)])]" },
        },
    );
}

test "check type - exhaustive match with multiple tags is inferred as closed" {
    const source =
        \\test = |x| {
        \\  match(x) {
        \\    Red => "red"
        \\    Blue => "blue"
        \\    Green => "green"
        \\  }
        \\}
    ;
    try checkTypesModuleDefs(
        source,
        &.{
            .{ .def = "test", .expected = "[Blue, Green, Red] -> a\n  where [a.from_quote : Str -> Try(a, [BadQuotedBytes(Str)])]" },
        },
    );
}

test "check type - match with underscore binding is inferred as open" {
    const source =
        \\test = |x| {
        \\  match(x) {
        \\    Red => "red"
        \\    _ => "not red"
        \\  }
        \\}
    ;
    try checkTypesModuleDefs(
        source,
        &.{
            .{ .def = "test", .expected = "[Red, ..] -> a where [a.from_quote : Str -> Try(a, [BadQuotedBytes(Str)])]" },
        },
    );
}

test "check type - exhaustive match with deeply nested tags is inferred as closed" {
    const source =
        \\test = |x| {
        \\  match(x) {
        \\    Outer(Inner(Leaf)) => "leaf"
        \\    Outer(Inner(Node)) => "node"
        \\  }
        \\}
    ;
    try checkTypesModuleDefs(
        source,
        &.{
            .{ .def = "test", .expected = "[Outer([Inner([Leaf, Node])])] -> a\n  where [a.from_quote : Str -> Try(a, [BadQuotedBytes(Str)])]" },
        },
    );
}

test "check type - exhaustive match mixed nested closure" {
    // Outer is closed (Ok + Err exhaustive), inner Ok payload is closed (A + B),
    // inner Err payload stays open (variable binding)
    const source =
        \\test = |x| {
        \\  match(x) {
        \\    Ok(A) => "a"
        \\    Ok(B) => "b"
        \\    Err(e) => e
        \\  }
        \\}
    ;
    try checkTypesModuleDefs(
        source,
        &.{
            .{ .def = "test", .expected = "[Err(a), Ok([A, B])] -> a\n  where [a.from_quote : Str -> Try(a, [BadQuotedBytes(Str)])]" },
        },
    );
}

test "check type - exhaustive match with multi-arg tag mixed open closed" {
    const source =
        \\test = |x| {
        \\  match(x) {
        \\    Pair(Red, _y) => "red"
        \\    Pair(Blue, _y) => "blue"
        \\  }
        \\}
    ;
    try checkTypesModuleDefs(
        source,
        &.{
            // First arg: Red, Blue (no wildcard -> closed)
            // Second arg: _y, _y (variable bindings -> open)
            .{ .def = "test", .expected = "[Pair([Blue, Red], _a)] -> b\n  where [b.from_quote : Str -> Try(b, [BadQuotedBytes(Str)])]" },
        },
    );
}

test "check type - exhaustive match nested wildcard keeps inner open" {
    // Inner wildcard means inner tag union stays open, but outer is still closed
    const source =
        \\test = |x| {
        \\  match(x) {
        \\    Wrapper(Red) => "red"
        \\    Wrapper(_) => "other"
        \\  }
        \\}
    ;
    try checkTypesModuleDefs(
        source,
        &.{
            .{ .def = "test", .expected = "[Wrapper([Red, ..])] -> a\n  where [a.from_quote : Str -> Try(a, [BadQuotedBytes(Str)])]" },
        },
    );
}

test "check type - exhaustive match single tag no payload is closed" {
    const source =
        \\test = |x| {
        \\  match(x) {
        \\    Done => "done"
        \\  }
        \\}
    ;
    try checkTypesModuleDefs(
        source,
        &.{
            .{ .def = "test", .expected = "[Done] -> a where [a.from_quote : Str -> Try(a, [BadQuotedBytes(Str)])]" },
        },
    );
}

test "check type - exhaustive match with underscore-as keeps tag union open" {
    // `_ as x` should unwrap to `_` via unwrapAsPatternIdx,
    // triggering the catch-all early return and keeping the union open.
    const source =
        \\test = |x| {
        \\  match(x) {
        \\    Red => Red
        \\    _ as other => other
        \\  }
        \\}
    ;
    try checkTypesModuleDefs(
        source,
        &.{
            .{ .def = "test", .expected = "[Red, ..a] -> [Red, ..a]" },
        },
    );
}

test "check type - exhaustive match closes tag union inside tuple element" {
    // The tag union [Red, Blue] lives inside the first tuple element.
    // Closure must traverse through the tuple pattern to find and close it.
    const source =
        \\test = |x| {
        \\  match(x) {
        \\    (Red, _) => "r"
        \\    (Blue, _) => "b"
        \\  }
        \\}
    ;
    try checkTypesModuleDefs(
        source,
        &.{
            .{ .def = "test", .expected = "([Blue, Red], _field) -> a\n  where [a.from_quote : Str -> Try(a, [BadQuotedBytes(Str)])]" },
        },
    );
}

test "check type - exhaustive match closes tag union inside record field" {
    // The tag union [Active, Inactive] lives inside the record's `status` field.
    // Closure must traverse through the record destructure to find and close it.
    const source =
        \\test = |x| {
        \\  match(x) {
        \\    { status: Active } => "active"
        \\    { status: Inactive } => "inactive"
        \\  }
        \\}
    ;
    try checkTypesModuleDefs(
        source,
        &.{
            .{ .def = "test", .expected = "{ status: [Active, Inactive] } -> a\n  where [a.from_quote : Str -> Try(a, [BadQuotedBytes(Str)])]" },
        },
    );
}

test "check type - wildcard in record field keeps nested tag union open" {
    // Same structure as above but with a wildcard—the traversal through the
    // record finds the wildcard and correctly keeps the tag union open.
    const source =
        \\test = |x| {
        \\  match(x) {
        \\    { status: Active } => "active"
        \\    { status: _ } => "other"
        \\  }
        \\}
    ;
    try checkTypesModuleDefs(
        source,
        &.{
            .{ .def = "test", .expected = "{ status: [Active, ..] } -> a\n  where [a.from_quote : Str -> Try(a, [BadQuotedBytes(Str)])]" },
        },
    );
}

test "check type - exhaustive match closes tag union through tag then tuple" {
    // Path to closure: tag payload (Ok/Err) -> tuple element -> tag union (Red/Blue).
    // Tests that closure traverses tag -> tuple -> tag union correctly.
    const source =
        \\test = |x| {
        \\  match(x) {
        \\    Ok((Red, _a)) => "ok-red"
        \\    Ok((Blue, _a)) => "ok-blue"
        \\    Err(_e) => "err"
        \\  }
        \\}
    ;
    try checkTypesModuleDefs(
        source,
        &.{
            .{ .def = "test", .expected = "[Err(_a), Ok(([Blue, Red], _field))] -> b\n  where [b.from_quote : Str -> Try(b, [BadQuotedBytes(Str)])]" },
        },
    );
}

test "check type - exhaustive match closes tag union through tag then record" {
    // Path to closure: tag payload (Ok/Err) -> record field (status) -> tag union (On/Off).
    // Tests that closure traverses tag -> record -> tag union correctly.
    const source =
        \\test = |x| {
        \\  match(x) {
        \\    Ok({ status: On }) => "ok-on"
        \\    Ok({ status: Off }) => "ok-off"
        \\    Err(_e) => "err"
        \\  }
        \\}
    ;
    try checkTypesModuleDefs(
        source,
        &.{
            .{ .def = "test", .expected = "[Err(_a), Ok({ status: [Off, On] })] -> b\n  where [b.from_quote : Str -> Try(b, [BadQuotedBytes(Str)])]" },
        },
    );
}

test "check type - exhaustive match opens and closes tag unions through tag then record then tuple" {
    // Two record fields inside Ok's payload: `status` is exhaustively matched (On/Off)
    // so it should be closed. Both statuses cover arbitrary speed tags, so
    // the speed position stays open even though one arm names Fast.
    // Tests that closure traverses tag -> record -> field independently per field.
    const source =
        \\test = |x| {
        \\  match(x) {
        \\    Ok({ status: On, mode: (Big, Fast) }) => "ok-on"
        \\    Ok({ status: On, mode: (Big, _) }) => "ok-on-other-speed"
        \\    Ok({ status: Off, mode: (Big, _) }) => "ok-off"
        \\    Err(_e) => "err"
        \\  }
        \\}
    ;
    try checkTypesModuleDefs(
        source,
        &.{
            .{ .def = "test", .expected = "[Err(_a), Ok({ mode: ([Big], [Fast, ..]), status: [Off, On] })] -> b\n  where [b.from_quote : Str -> Try(b, [BadQuotedBytes(Str)])]" },
        },
    );
}

test "check type - exhaustive match closes tag union through tuple then record" {
    // Path: tuple element -> record field -> tag union.
    // First tuple element is a record whose `color` field has an exhaustive tag union.
    const source =
        \\test = |x| {
        \\  match(x) {
        \\    ({ color: Red }, _) => "r"
        \\    ({ color: Blue }, _) => "b"
        \\  }
        \\}
    ;
    try checkTypesModuleDefs(
        source,
        &.{
            .{ .def = "test", .expected = "({ color: [Blue, Red] }, _field) -> a\n  where [a.from_quote : Str -> Try(a, [BadQuotedBytes(Str)])]" },
        },
    );
}

test "check type - exhaustive match closes tag union through record then tuple" {
    // Path: record field -> tuple -> tag union.
    // The record's `pair` field is a tuple, and the tag union inside the first
    // tuple element should be closed.
    const source =
        \\test = |x| {
        \\  match(x) {
        \\    { pair: (On, _) } => "on"
        \\    { pair: (Off, _) } => "off"
        \\  }
        \\}
    ;
    try checkTypesModuleDefs(
        source,
        &.{
            .{ .def = "test", .expected = "{ pair: ([Off, On], _field) } -> a\n  where [a.from_quote : Str -> Try(a, [BadQuotedBytes(Str)])]" },
        },
    );
}

test "check type - exhaustive match with different payload structures per tag" {
    // Ok has a record payload, Err has a plain tag payload.
    // The outer tag union ends up as a chained extension due to different payload types,
    // but the closure logic follows the ext var chain to close all levels.
    const source =
        \\test = |x| {
        \\  match(x) {
        \\    Ok({ level: High }) => "ok-high"
        \\    Ok({ level: Low }) => "ok-low"
        \\    Err(Critical) => "err-crit"
        \\    Err(Warning) => "err-warn"
        \\  }
        \\}
    ;
    try checkTypesModuleDefs(
        source,
        &.{
            .{ .def = "test", .expected = "[Err([Critical, Warning]), Ok({ level: [High, Low] })] -> a\n  where [a.from_quote : Str -> Try(a, [BadQuotedBytes(Str)])]" },
        },
    );
}

test "check type - exhaustive match with different payload structures per tag, mixed" {
    // Ok has a record payload, Err has a plain tag payload.
    // The outer tag union ends up as a chained extension due to different payload types,
    // but the closure logic follows the ext var chain to close all levels.
    const source =
        \\test = |x| {
        \\  match(x) {
        \\    Ok({ level: High }) => "ok-high"
        \\    Ok({ level: _ }) => "ok-low"
        \\    Err(Critical) => "err-crit"
        \\    Err(_) => "err-warn"
        \\  }
        \\}
    ;
    try checkTypesModuleDefs(
        source,
        &.{
            .{ .def = "test", .expected = "[Err([Critical, ..]), Ok({ level: [High, ..] })] -> a\n  where [a.from_quote : Str -> Try(a, [BadQuotedBytes(Str)])]" },
        },
    );
}

test "check type - exhaustive match with different payload structures per tag, mixed, with same branches" {
    // Ok has a record payload, Err has a plain tag payload.
    // The outer tag union ends up as a chained extension due to different payload types,
    // but the closure logic follows the ext var chain to close all levels.
    const source =
        \\test = |x| {
        \\  match(x) {
        \\    Ok({ level: High }) | Ok({ level: _ }) => "ok"
        \\    Err(Critical) | Err(_) => "err"
        \\  }
        \\}
    ;
    try checkTypesModuleDefs(
        source,
        &.{
            .{ .def = "test", .expected = "[Err([Critical, ..]), Ok({ level: [High, ..] })] -> a\n  where [a.from_quote : Str -> Try(a, [BadQuotedBytes(Str)])]" },
        },
    );
}

test "check type - exhaustive match deeply nested 3 levels mixed open closed" {
    // 3 levels of tags: outer closed, one middle branch closed, one middle open
    const source =
        \\test = |x| {
        \\  match(x) {
        \\    L1a(L2a(L3a)) => "aaa"
        \\    L1a(L2a(L3b)) => "aab"
        \\    L1a(L2b(_y)) => "ab"
        \\    L1b => "b"
        \\  }
        \\}
    ;
    try checkTypesModuleDefs(
        source,
        &.{
            // Outer [L1a, L1b]: closed
            // Middle [L2a, L2b]: closed
            // L2a's payload [L3a, L3b]: closed (both listed)
            // L2b's payload _y: open (variable binding)
            .{ .def = "test", .expected = "[L1a([L2a([L3a, L3b]), L2b(_a)]), L1b] -> b\n  where [b.from_quote : Str -> Try(b, [BadQuotedBytes(Str)])]" },
        },
    );
}

test "check type - exhaustive match 4 levels deep all closed" {
    const source =
        \\test = |x| {
        \\  match(x) {
        \\    W(X(Y(Z))) => "wxyz"
        \\  }
        \\}
    ;
    try checkTypesModuleDefs(
        source,
        &.{
            .{ .def = "test", .expected = "[W([X([Y([Z])])])] -> a\n  where [a.from_quote : Str -> Try(a, [BadQuotedBytes(Str)])]" },
        },
    );
}

test "check type - exhaustive match 4 levels deep all but top closed" {
    const source =
        \\test = |x| {
        \\  match(x) {
        \\    W(X(Y(Z))) | W(A) => "wxyz"
        \\  }
        \\}
    ;
    try checkTypesModuleDefs(
        source,
        &.{
            .{ .def = "test", .expected = "[W([A, X([Y([Z])])])] -> a\n  where [a.from_quote : Str -> Try(a, [BadQuotedBytes(Str)])]" },
        },
    );
}

test "check type - exhaustive match same tag name at multiple nesting levels" {
    // "Ok" appears at both level 1 and level 2.
    // The closure logic must not confuse the two—each level filters
    // only the patterns passed to it by the parent.
    const source =
        \\test = |x| {
        \\  match(x) {
        \\    Ok(Ok(A)) => "ok-ok-a"
        \\    Ok(Ok(B)) => "ok-ok-b"
        \\    Ok(Err(C)) => "ok-err-c"
        \\    Ok(Err(D)) => "ok-err-d"
        \\    Err(Ok(E)) => "err-ok-e"
        \\    Err(Err(_)) => "err-err"
        \\  }
        \\}
    ;
    try checkTypesModuleDefs(
        source,
        &.{
            // Outer [Ok, Err]: closed (both listed, no catch-all)
            // Ok's payload [Ok, Err]: closed
            // Ok>Ok payload [A, B]: closed
            // Ok>Err payload [C, D]: closed
            // Err's payload [Ok, Err]: closed
            // Err>Ok payload [E]: closed (only one tag but exhaustive)
            // Err>Err payload _: open (catch-all)
            .{ .def = "test", .expected = "[Err([Err(_a), Ok([E])]), Ok([Err([C, D]), Ok([A, B])])] -> b\n  where [b.from_quote : Str -> Try(b, [BadQuotedBytes(Str)])]" },
        },
    );
}

test "check type - exhaustive match same record field at multiple nesting levels" {
    // Field "a" appears in both outer and inner record destructures.
    // Each level should independently close the tag union in its own "a" field.
    const source =
        \\test = |x| {
        \\  match(x) {
        \\    { a: { a: Red } } => "red"
        \\    { a: { a: Blue } } => "blue"
        \\  }
        \\}
    ;
    try checkTypesModuleDefs(
        source,
        &.{
            // Inner "a" field's tag union [Red, Blue]: closed
            .{ .def = "test", .expected = "{ a: { a: [Blue, Red] } } -> b\n  where [b.from_quote : Str -> Try(b, [BadQuotedBytes(Str)])]" },
        },
    );
}

test "check type - exhaustive match same tuple position at multiple nesting levels" {
    // Position 0 used at both outer and inner tuple levels.
    // Each level independently closes tag unions at its own position.
    // All branches destructure both levels so closure can recurse through.
    const source =
        \\test = |x| {
        \\  match(x) {
        \\    ((Red, On), (A, B)) => "1"
        \\    ((Red, Off), (A, B)) => "2"
        \\    ((Blue, On), (A, B)) => "3"
        \\    ((Blue, Off), (A, B)) => "4"
        \\  }
        \\}
    ;
    try checkTypesModuleDefs(
        source,
        &.{
            // Inner tuple pos 0: [Red, Blue] closed, pos 1: [On, Off] closed
            // Outer tuple pos 1: single-element tuple with [A] closed
            .{ .def = "test", .expected = "(([Blue, Red], [Off, On]), ([A], [B])) -> a\n  where [a.from_quote : Str -> Try(a, [BadQuotedBytes(Str)])]" },
        },
    );
}

test "check type - exhaustive match does not over-close static dispatch return type" {
    // A static dispatch method returns a tag (inferred as open tag union).
    // The caller pattern matches it exhaustively without wildcards.
    // Each call site gets a fresh instantiation, so closing at one site
    // should not affect the type at another. `get` never produces `Blue`, so
    // that branch is reported as unmatchable (design.md "Pattern-Only Tags").
    const source =
        \\Maker := {}.{
        \\  get = |_maker| Red
        \\}
        \\
        \\narrow = {
        \\  val = Maker.get(Maker)
        \\  match val {
        \\    Red => "red"
        \\  }
        \\}
        \\
        \\broad = {
        \\  val = Maker.get(Maker)
        \\  match val {
        \\    Red => "red"
        \\    Blue => "blue"
        \\  }
        \\}
    ;
    var test_env = try TestEnv.init("Test", source);
    defer test_env.deinit();
    try test_env.assertOneTypeWarning("Unmatchable Pattern");
    try test_env.assertDefTypeOptions("Test.Maker.get", "_arg -> [Red]", .{ .allow_type_errors = true });
    try test_env.assertDefTypeOptions("narrow", "Str", .{ .allow_type_errors = true });
    try test_env.assertDefTypeOptions("broad", "Str", .{ .allow_type_errors = true });
}

test "check type - exhaustive match close does not leak through shared variable" {
    // A value is returned from a match AND also used after the match.
    // The match closes the tag union, but the value is the same variable
    // used in both places. This tests that closing at the match site
    // doesn't prevent the value from being used at a broader type.
    const source =
        \\Maker := {}.{
        \\  get = |_maker| Red
        \\}
        \\
        \\test = {
        \\  val = Maker.get(Maker)
        \\  matched = match val {
        \\    Red => "red"
        \\  }
        \\  matched
        \\}
    ;
    try checkTypesModuleDefs(
        source,
        &.{
            .{ .def = "Test.Maker.get", .expected = "_arg -> [Red]" },
            .{ .def = "test", .expected = "Str" },
        },
    );
}

test "check type - exhaustive match close with value reuse after match" {
    // The match condition variable is used both in the match and passed
    // to a function that expects a broader union type.
    //
    // Exhaustively matching `val` without a wildcard closes its tag union
    // to [Red]. When `val` is then passed to `accept_broad` (which expects
    // [Blue, Red]), the closed [Red] can't unify with [Blue, Red].
    // This is the correct Roc semantics (confirmed by the Rust compiler).
    const source =
        \\Maker := {}.{
        \\  get = |_maker| Red
        \\}
        \\
        \\accept_broad = |color| {
        \\  match color {
        \\    Red => "red"
        \\    Blue => "blue"
        \\  }
        \\}
        \\
        \\test = {
        \\  val = Maker.get(Maker)
        \\  _narrow_result = match val {
        \\    Red => "red"
        \\  }
        \\  broad_result = accept_broad(val)
        \\  broad_result
        \\}
    ;
    try checkTypesModule(source, .fail_with,
        \\**Type Mismatch**
        \\The first argument being passed to this function has the wrong type.
        \\```roc
        \\  broad_result = accept_broad(val)
        \\```
        \\                              ^^^
        \\
        \\This argument has the type:
        \\
        \\    [Red]
        \\
        \\But `accept_broad` needs the first argument to be:
        \\
        \\    [Blue, Red]
        \\
        \\This `match` limits the tag union to the tags its branches name, because no branch handles any other tag:
        \\```roc
        \\  _narrow_result = match val {
        \\    Red => "red"
        \\  }
        \\```
        \\
        \\
        \\
    );
}

test "check type - exhaustive match close with value reuse - no static dispatch" {
    // Same closing behavior as above, without static dispatch.
    // Exhaustively matching without a wildcard closes the tag union,
    // preventing it from unifying with a broader type afterward.
    const source =
        \\make = |{}| Red
        \\
        \\accept_broad = |color| {
        \\  match color {
        \\    Red => "red"
        \\    Blue => "blue"
        \\  }
        \\}
        \\
        \\test = {
        \\  val = make({})
        \\  _narrow_result = match val {
        \\    Red => "red"
        \\  }
        \\  broad_result = accept_broad(val)
        \\  broad_result
        \\}
    ;
    try checkTypesModule(source, .fail_with,
        \\**Type Mismatch**
        \\The first argument being passed to this function has the wrong type.
        \\```roc
        \\  broad_result = accept_broad(val)
        \\```
        \\                              ^^^
        \\
        \\This argument has the type:
        \\
        \\    [Red]
        \\
        \\But `accept_broad` needs the first argument to be:
        \\
        \\    [Blue, Red]
        \\
        \\This `match` limits the tag union to the tags its branches name, because no branch handles any other tag:
        \\```roc
        \\  _narrow_result = match val {
        \\    Red => "red"
        \\  }
        \\```
        \\
        \\
        \\
    );
}

test "check type - annotation keeps tag union open despite exhaustive match" {
    // The function annotation declares an open return type [Red].
    // Even though the caller matches exhaustively without a wildcard,
    // the rigid ext var from the annotation prevents closing.
    // Each call site gets an instantiation with the rigid ext var,
    // so the value can still be used at a broader type.
    const source =
        \\make : {} -> [Red]
        \\make = |{}| Red
        \\
        \\accept_broad = |color| {
        \\  match color {
        \\    Red => "red"
        \\    Blue => "blue"
        \\  }
        \\}
        \\
        \\test = {
        \\  val = make({})
        \\  _narrow_result = match val {
        \\    Red => "red"
        \\    _ => "other"
        \\  }
        \\  broad_result = accept_broad(val)
        \\  broad_result
        \\}
    ;
    try checkTypesModuleDefs(
        source,
        &.{
            .{ .def = "make", .expected = "{} -> [Red]" },
            .{ .def = "test", .expected = "Str" },
        },
    );
}

test "check type - annotated open arg not closed by exhaustive match in body" {
    // The function arg is annotated as open [Red, ..].
    // Matching all known tags in the body doesn't close it because
    // the ext var is rigid (from annotation), not flex.
    const source =
        \\test : [Red, ..] -> Str
        \\test = |x| {
        \\  match x {
        \\    Red => "red"
        \\    _ => "other"
        \\  }
        \\}
    ;
    try checkTypesModuleDefs(
        source,
        &.{
            .{ .def = "test", .expected = "[Red, ..] -> Str" },
        },
    );
}

test "check type - annotated open return type preserved after caller exhaustive match" {
    // Static dispatch method annotated with open return type.
    // Caller matches exhaustively then reuses the value—the annotation
    // prevents closing, so the second use at a broader type succeeds.
    const source =
        \\Maker := [Maker].{
        \\  get : Maker -> [Red]
        \\  get = |_maker| Red
        \\}
        \\
        \\accept_broad = |color| {
        \\  match color {
        \\    Red => "red"
        \\    Blue => "blue"
        \\  }
        \\}
        \\
        \\test = {
        \\  val = Maker.get(Maker)
        \\  _narrow_result = match val {
        \\    Red => "red"
        \\    _ => "other"
        \\  }
        \\  broad_result = accept_broad(val)
        \\  broad_result
        \\}
    ;
    try checkTypesModuleDefs(
        source,
        &.{
            .{ .def = "Test.Maker.get", .expected = "Maker -> [Red]" },
            .{ .def = "test", .expected = "Str" },
        },
    );
}

test "check type - annotated open return type still closed by exhaustive match without wildcard" {
    // `make` is annotated as returning [Red] (open), but when instantiated
    // at the call site, the rigid ext var becomes flex. The exhaustive match
    // without a wildcard closes that flex var, so `val` becomes [Red] (closed)
    // and can't unify with [Blue, Red]. Confirmed by Rust compiler.
    const source =
        \\make : {} -> [Red]
        \\make = |{}| Red
        \\
        \\accept_broad = |color| {
        \\  match color {
        \\    Red => "red"
        \\    Blue => "blue"
        \\  }
        \\}
        \\
        \\test = {
        \\  val = make({})
        \\  _narrow_result = match val {
        \\    Red => "red"
        \\  }
        \\  broad_result = accept_broad(val)
        \\  broad_result
        \\}
    ;
    try checkTypesModule(source, .fail_with,
        \\**Type Mismatch**
        \\The first argument being passed to this function has the wrong type.
        \\```roc
        \\  broad_result = accept_broad(val)
        \\```
        \\                              ^^^
        \\
        \\This argument has the type:
        \\
        \\    [Red]
        \\
        \\But `accept_broad` needs the first argument to be:
        \\
        \\    [Blue, Red]
        \\
        \\This `match` limits the tag union to the tags its branches name, because no branch handles any other tag:
        \\```roc
        \\  _narrow_result = match val {
        \\    Red => "red"
        \\  }
        \\```
        \\
        \\
        \\
    );
}

test "check type - annotated open arg not closed even with exhaustive match" {
    // Function arg annotated as [Red, ..] (open). The `..` creates a rigid
    // ext var that the exhaustive match cannot close. The arg stays open as
    // [Red, ..], which still can't unify with [Blue, Red] (closed) because
    // the rigid ext prevents adding Blue.
    // A wildcard is needed in the match because the rigid ext makes it non-exhaustive.
    const source =
        \\accept_broad = |color| {
        \\  match color {
        \\    Red => "red"
        \\    Blue => "blue"
        \\  }
        \\}
        \\
        \\test : [Red, ..] -> Str
        \\test = |x| {
        \\  _narrow_result = match x {
        \\    Red => "red"
        \\    _ => "other"
        \\  }
        \\  accept_broad(x)
        \\}
    ;
    try checkTypesModule(source, .fail_with,
        \\**Type Mismatch**
        \\The first argument being passed to this function has the wrong type.
        \\```roc
        \\  accept_broad(x)
        \\```
        \\               ^
        \\
        \\This argument has the type:
        \\
        \\    [Red, ..]
        \\
        \\But `accept_broad` needs the first argument to be:
        \\
        \\    [Blue, Red]
        \\
        \\**Hint:** This tag union open, but I expected it to be closed.
        \\
        \\
    );
}

test "check type - tag union - a forwarded closed union widens into a named-rigid output row" {
    // The closed input-position arg flows into the result through a widening
    // copy, which relates to the named-rigid extension as any caller's row
    // would (design.md "Row Subsumption").
    const source =
        \\foo : [X, Y] -> [X, Y, ..ext]
        \\foo = |tag| tag
    ;
    try checkTypesModule(source, .{ .pass = .last_def }, "[X, Y] -> [X, Y, ..ext]");
}

test "check type - tag union - ext hints 1" {
    // A closed union (an input-position arg) flowing into a named-rigid open
    // row (another input-position arg of the same function, whose `ext` the
    // body cannot bind): closed where open was expected.
    const source =
        \\foo : [X, Y], [X, Y, ..ext] -> Str
        \\foo = |closed, open| {
        \\    _both = [closed, open]
        \\    "tag"
        \\}
    ;
    try checkTypesModule(source, .fail_with,
        \\**Type Mismatch**
        \\The two elements in this list have incompatible types.
        \\```roc
        \\    _both = [closed, open]
        \\```
        \\                     ^^^^
        \\
        \\The first element has this type:
        \\
        \\    [X, Y]
        \\
        \\However, the second element has this type:
        \\
        \\    [X, Y, ..ext]
        \\
        \\All elements in a list must have compatible types.
        \\__Note:__ You can wrap each element in a tag to make them compatible.
        \\To learn about tags, see <https://www.roc-lang.org/tutorial#tags>
        \\**Hint:** This tag union is closed, but I expected it be extended by `ext`.
        \\
        \\
    );
}

test "check type - tag union - ext hints 2" {
    // An open union (the anonymous `..` on an input-position arg) flowing
    // into a closed union (another function's input-position arg): open
    // where closed was expected.
    const source =
        \\bar : [A, B] -> Str
        \\bar = |_| "tag"
        \\
        \\foo : [A, B, ..] -> Str
        \\foo = |a| bar(a)
    ;
    try checkTypesModule(source, .fail_with,
        \\**Type Mismatch**
        \\The first argument being passed to this function has the wrong type.
        \\```roc
        \\foo = |a| bar(a)
        \\```
        \\              ^
        \\
        \\This argument has the type:
        \\
        \\    [A, B, ..]
        \\
        \\But `bar` needs the first argument to be:
        \\
        \\    [A, B]
        \\
        \\**Hint:** This tag union open, but I expected it to be closed.
        \\
        \\
    );
}

// Userland reproduction of a concrete recursive-constraint static-dispatch
// method that can self-nest.
//
// The explicit constraint dispatches on `a`, not necessarily on its first
// argument. At a = Vec(Leaf), Vec.join has exactly the requested callable
// Vec(Vec(Leaf)), Vec(Leaf) -> Vec(Leaf); its concrete requirement repeats.
test "static dispatch - concrete recursive where-clause reuses the selected binding" {
    const source =
        \\Leaf := [L].{
        \\  join : Vec(Leaf), Leaf -> Leaf
        \\  join = |_v, sep| sep
        \\}
        \\
        \\Vec(a) := [V(List(a))].{
        \\  join : Vec(a), a -> a where [a.join : Vec(a), a -> a]
        \\  join = |_v, sep| sep
        \\}
        \\
        \\leaves : Vec(Leaf)
        \\leaves = Vec.V([Leaf.L])
        \\
        \\ok : Leaf
        \\ok = leaves.join(Leaf.L)
        \\
        \\nested : Vec(Vec(Leaf))
        \\nested = Vec.V([leaves])
        \\
        \\nested_result : Vec(Leaf)
        \\nested_result = nested.join(leaves)
    ;
    var test_env = try TestEnv.init("Test", source);
    defer test_env.deinit();

    try test_env.assertNoErrors();
    try test_env.assertDefType("ok", "Leaf");
    try test_env.assertDefType("nested_result", "Vec(Leaf)");
}

test "static dispatch - deep finite nested requirement chain stays within resource contract" {
    const allocator = testing.allocator;
    var nested_type = try allocator.dupe(u8, "Base");
    defer allocator.free(nested_type);
    for (0..80) |_| {
        const next = try std.fmt.allocPrint(allocator, "Nest({s})", .{nested_type});
        allocator.free(nested_type);
        nested_type = next;
    }

    // `{{` and `}}` are Zig formatting escapes; the generated Roc declarations
    // use ordinary `{}` empty-record backings and `{ ... }` method blocks.
    const source = try std.fmt.allocPrint(allocator,
        \\Base := {{}}.{{
        \\    combine : Base, Base -> Base
        \\    combine = |_, other| other
        \\}}
        \\
        \\Nest(a) := {{}}.{{
        \\    combine : Nest(a), Nest(a) -> Nest(a) where [a.combine : a, a -> a]
        \\    combine = |_, other| other
        \\}}
        \\
        \\drive : {s}, {s} -> {s}
        \\drive = |left, right| left.combine(right)
    , .{ nested_type, nested_type, nested_type });
    defer allocator.free(source);

    var test_env = try TestEnv.init("Test", source);
    defer test_env.deinit();
    try test_env.assertNoErrors();
}

// DEF-ORDER INDEPENDENCE PINS for `finalizeLiteralDefaults` (src/check/Check.zig).
// Hard requirement: top-level def order must NEVER affect whether a program
// type-checks, which types are inferred, or which problems are reported. The
// open-literal worklist is registered in def order, so these tests pin the
// interference-component machinery that makes defaulting reach the same
// outcome regardless of that order.

// `a` and `b` are mutually constrained open literals (`d = b.plus(a)` links
// them; `c = a.plus(u8val)` requires `a` to have `plus` taking a `U8`). `Dec`
// does not satisfy that, so both def orders must reject the program with the
// identical report on `a`, and no report on `b`.
const cross_literal_group_report =
    \\**Missing Method**
    \\This number's type never resolved to a concrete type, so it has no `plus` method.
    \\```roc
    \\a = id(1)
    \\```
    \\       ^
    \\
    \\Its type needs all of these:
    \\
    \\    e where [e.plus : e, U8 -> _ret]
    \\
    \\Giving the number a suffix, using it somewhere that requires a specific type, or annotating it will give it one.
    \\
    \\
;

test "check type - def order independence - cross-literal constraint group (constraining def first)" {
    const source =
        \\id = |x| x
        \\u8val : U8
        \\u8val = 7
        \\a = id(1)
        \\c = a.plus(u8val)
        \\b = id(5)
        \\d = b.plus(a)
    ;
    try checkTypesModule(source, .fail_with, cross_literal_group_report);
}

test "check type - def order independence - cross-literal constraint group (constraining def last)" {
    const source =
        \\id = |x| x
        \\u8val : U8
        \\u8val = 7
        \\b = id(5)
        \\d = b.plus(a)
        \\a = id(1)
        \\c = a.plus(u8val)
    ;
    try checkTypesModule(source, .fail_with, cross_literal_group_report);
}

// An annotation on a method call's result does not decide the call's receiver
// literal: the receiver's requirement is `plus` returning `U8`, which `Dec`
// does not satisfy.
test "check type - annotated method-call return does not decide the receiver literal" {
    const source =
        \\r : U8
        \\r = (5).plus(1)
    ;
    try checkTypesModule(source, .fail_with,
        \\**Missing Method**
        \\This number's type never resolved to a concrete type, so it has no `plus` method.
        \\```roc
        \\r = (5).plus(1)
        \\```
        \\     ^
        \\
        \\Its type needs all of these:
        \\
        \\    a where [a.plus : a, b -> U8]
        \\
        \\Giving the number a suffix, using it somewhere that requires a specific type, or annotating it will give it one.
        \\
        \\
    );
}

// The argument literal lives in its own def, so its worklist registration
// moves with def order. `U8.plus : U8, U8 -> U8` pins it through the
// receiver, and both placements must accept with `one : U8`: the argument
// must not be finalized to Dec ahead of the dispatch that decides it.
test "check type - def order independence - passive literal def before its constraining dispatch" {
    const source =
        \\one = 1
        \\r : U8
        \\r = (5.U8).plus(one)
    ;
    try checkTypesModuleDefs(source, &.{
        .{ .def = "one", .expected = "U8" },
        .{ .def = "r", .expected = "U8" },
    });
}

test "check type - def order independence - passive literal def after its constraining dispatch" {
    const source =
        \\r : U8
        \\r = (5.U8).plus(one)
        \\one = 1
    ;
    try checkTypesModuleDefs(source, &.{
        .{ .def = "one", .expected = "U8" },
        .{ .def = "r", .expected = "U8" },
    });
}

// Heterogeneous multi-driver group: two open literals constrained through
// DIFFERENT methods share a component (`a`'s `plus` mentions `b`). Both
// drivers default to Dec, whose `times : Dec, Dec -> Dec` pins the passive
// literal `3`. Both def orders must accept with identical types.
test "check type - def order independence - heterogeneous multi-driver group (linking def first)" {
    const source =
        \\a = (1).plus(b)
        \\b = (2).times(3)
    ;
    try checkTypesModuleDefs(source, &.{
        .{ .def = "a", .expected = "Dec" },
        .{ .def = "b", .expected = "Dec" },
    });
}

test "check type - def order independence - heterogeneous multi-driver group (linking def last)" {
    const source =
        \\b = (2).times(3)
        \\a = (1).plus(b)
    ;
    try checkTypesModuleDefs(source, &.{
        .{ .def = "a", .expected = "Dec" },
        .{ .def = "b", .expected = "Dec" },
    });
}

// MIXED-KIND multi-driver group: a quote driver and a numeral driver share a
// component. `"x"`'s `concat` signature mentions `b` (the still-flex result of
// `(1).to_str()`), and `1`'s `to_str` signature mentions `b` too, so the two
// drivers interfere. The group policy assigns the quote driver Str and the
// numeral driver Dec, which satisfy the group (`Str.concat` pins `b` to Str;
// `Dec.to_str : Dec -> Str` agrees), so the group commits.
// Both def orders must accept with identical types.
test "check type - def order independence - mixed quote+numeral multi-driver group (quote def first)" {
    const source =
        \\a = "x".concat(b)
        \\b = (1).to_str()
    ;
    try checkTypesModuleDefs(source, &.{
        .{ .def = "a", .expected = "Str" },
        .{ .def = "b", .expected = "Str" },
    });
}

test "check type - def order independence - mixed quote+numeral multi-driver group (quote def last)" {
    const source =
        \\b = (1).to_str()
        \\a = "x".concat(b)
    ;
    try checkTypesModuleDefs(source, &.{
        .{ .def = "a", .expected = "Str" },
        .{ .def = "b", .expected = "Str" },
    });
}

// BOUNDARY GROUP DEFAULTING: the same interference-component machinery must run
// at a def's generalization boundary, not just at module finalize.
// `(5).plus((2).times(3))` puts two DRIVER literals in one component
// (`5`'s `plus` signature reaches the inner dispatch's return—`2`'s constraint
// signature's return). At top level this resolves via `finalizeLiteralDefaults`'
// group policy. Wrapped in a function, the literals are NOT
// signature-reachable, so the BOUNDARY must default them—using the same group
// policy. Exactly one LITERAL DEFAULTED warning:
// `5`'s `plus` signature reaches the def's return type (the leak), while `2`'s
// `times` signature touches nothing signature-reachable (def-local
// default, silent) and `3` is a passive pinned to Dec by the fired signature
// (never warned).
//
// (No within-def STATEMENT-order pair exists for this shape: block locals cannot
// forward-reference, so "linking def first" is not expressible inside a body,
// and each local def generalizes at its own per-statement boundary anyway—a
// literal group never spans local statements.)
test "check type - boundary defaulting - heterogeneous multi-driver group inside a function" {
    const source =
        \\g = |_x| (5).plus((2).times(3))
    ;
    try checkTypesModule(source, .{ .pass_with_warnings = .{
        .def = .last_def,
        .warnings = &.{"Literal Defaulted"},
    } }, "_arg -> Dec");
}

// Top-level analogue of the boundary group test above, pinned here so the pair
// stays in lockstep: wrapping working code in a function must not change its
// outcome (modulo the boundary's leak warning).
test "check type - finalize defaulting - heterogeneous multi-driver group at top level" {
    const source =
        \\top = (5).plus((2).times(3))
    ;
    try checkTypesModule(source, .{ .pass = .last_def }, "Dec");
}

test "issue 12970: returned callback preserves captured method requirements across a where use" {
    var env = try TestEnv.init("Returned",
        \\Returned := [].{
        \\    distinct : List(k) -> U64
        \\        where [k.is_eq : k, k -> Bool, k.to_hash : k, Hasher -> Hasher]
        \\    distinct = |keys| Set.from_list(keys).len()
        \\
        \\    labels : Str -> (List(U64) -> List(Str))
        \\    labels = |prefix| |keys| {
        \\        labelled = |suffix| keys.map(|k| "${prefix}${k.to_str()}${suffix}")
        \\        n = distinct(keys)
        \\        labelled("/${n.to_str()}")
        \\    }
        \\}
        \\
        \\expect Returned.labels("#")([7, 7]) == ["#7/1", "#7/1"]
    );
    defer env.deinit();
    try env.assertNoErrors();
}

test "issue 12970: an unannotated enclosing function stays generic in its receiver's item" {
    var env = try TestEnv.init("NoAnno",
        \\NoAnno := [].{
        \\    distinct : List(k) -> U64
        \\        where [k.is_eq : k, k -> Bool, k.to_hash : k, Hasher -> Hasher]
        \\    distinct = |keys| Set.from_list(keys).len()
        \\
        \\    labels = |prefix, keys| {
        \\        labelled = |suffix| keys.map(|k| "${prefix}${k.to_str()}${suffix}")
        \\        n = distinct(keys)
        \\        labelled("/${n.to_str()}")
        \\    }
        \\}
        \\
        \\expect NoAnno.labels("#", [7.U64, 7]) == ["#7/1", "#7/1"]
        \\expect NoAnno.labels("#", ["a", "b"]) == ["#a/2", "#b/2"]
    );
    defer env.deinit();
    try env.assertNoErrors();
}

test "issue 12970: a local function's variable fixed by its enclosing receiver is monomorphic" {
    var env = try TestEnv.init("Mono",
        \\Mono := [].{
        \\    both = |keys| {
        \\        wrap = |x| keys.append(x)
        \\        n = List.len(keys)
        \\        (wrap(n), wrap("a"))
        \\    }
        \\}
    );
    defer env.deinit();
    try env.assertTypeErrorTitles(&.{"Type Mismatch"});
}

test "issue 12970: a relation on an enclosing item fixes the local function's other variables" {
    var env = try TestEnv.init("Poly",
        \\Poly := [].{
        \\    Thing :: U64.{
        \\        combine : Thing, a -> a
        \\        combine = |_, a| a
        \\    }
        \\
        \\    both = |keys| {
        \\        pair = |d| keys.map(|k| k.combine(d))
        \\        n = List.len(keys)
        \\        (pair(n), pair("a"))
        \\    }
        \\}
    );
    defer env.deinit();
    try env.assertTypeErrorTitles(&.{"Type Mismatch"});
}

test "issue 12978: callback record accepts nominal method props with omitted defaults" {
    var env = try TestEnv.init("Test",
        \\Value :: U64.{
        \\    make : U64 -> Value
        \\    make = |n| Value.(n)
        \\
        \\    read : Value, ReadProps -> U64
        \\    read = |Value.(n), ReadProps.({ max_bytes })| n + max_bytes
        \\}
        \\
        \\ReadProps := { max_bytes : U64 ?? 8 }
        \\Ask : [Bytes(Value), Large(Value)]
        \\
        \\apply : a, { plan : a -> b } -> b
        \\apply = |value, { plan }| plan(value)
        \\
        \\reader : Ask -> List(U64)
        \\reader = |ask| apply(
        \\    ask,
        \\    {
        \\        plan: |a| match a {
        \\            Bytes(f) => [f.read({})]
        \\            Large(f) => [f.read({ max_bytes: 64 })]
        \\        },
        \\    },
        \\)
        \\
        \\expect reader(Bytes(Value.make(1))) == [9]
    );
    defer env.deinit();
    try env.assertNoErrors();
}

// OUTER-ROOTED DISPATCH CHAINS: a dispatch deferred on a flex receiver owned
// by an outer scope is part of the inner definition's explicit type scheme.
// Its literal-bearing callable relation is protected from boundary defaulting
// and copied with every use, so `.get(0)` learns U64 when that use's copied
// `List.get` requirement is discharged.
test "check type - boundary defaulting - literal behind dispatch chain rooted at weak top-level value" {
    const source =
        \\top_str = "a,b,c"
        \\get_first = |_x| top_str.split_on(",").get(0)
    ;
    try checkTypesModule(source, .{ .pass = .last_def }, "_arg -> Try(Str, [OutOfBounds])");
}

// Nested-frame analogue of the test above—no top-level weak value involved.
// The scheme requirement keeps `s` as its shared enclosing receiver while the
// callable relation and its trapped literal are copied per use.
test "check type - boundary defaulting - literal behind dispatch chain rooted in enclosing frame" {
    const source =
        \\outer = |_a| {
        \\    s = "a,b,c"
        \\    inner = |_b| s.split_on(",").get(0)
        \\    inner({})
        \\}
    ;
    try checkTypesModule(source, .{ .pass = .last_def }, "_arg -> Try(Str, [OutOfBounds])");
}

// Guard: explicit scheme requirements must not disturb weak top-level literal
// semantics. A weak literal stays open and a later def's use pins it to exactly
// one type.
test "check type - weak top-level literal pinned by cross-def use" {
    const source =
        \\n = 5
        \\f : U8 -> U8
        \\f = |x| x
        \\use_n = f(n)
    ;
    try checkTypesModule(source, .{ .pass = .last_def }, "U8");
}

// Guard: weak means weak—one concrete type module-wide. The first use pins
// the literal; a second use at another type is a mismatch (the RFC 0010
// number-literal generalization exception was deliberately not adopted).
test "check type - weak top-level literal rejects second use at different type" {
    const source =
        \\n = 5
        \\g : U8 -> U8
        \\g = |x| x
        \\h : I64 -> I64
        \\h = |x| x
        \\a = g(n)
        \\b = h(n)
    ;
    try checkTypesModule(source, .fail, "Type Mismatch");
}

// design.md "Pending Requirement Copies In Literal Defaulting": a use of a
// function that calls a method on a weak top-level literal copies that
// requirement, and the copy counts among the literal's requirements when the
// literal defaults. The copy's own literals wait for the method it selects.
test "issue 13055: method on a weak top-level number used through a function called twice" {
    const source =
        \\weak = 5
        \\f = |g| [weak.to_str().repeat(2)].map(g)
        \\lengths = f(|s| s.count_utf8_bytes())
        \\selves = f(|s| s)
    ;
    try checkTypesModuleDefs(source, &[_]DefAndExpectation{
        .{ .def = "weak", .expected = "Dec" },
        .{ .def = "lengths", .expected = "List(U64)" },
        .{ .def = "selves", .expected = "List(Str)" },
    });
}

test "issue 13055: method on a weak top-level interpolation used through a function called twice" {
    const source =
        \\weak = "a${"x"}b"
        \\f = |g| [weak.repeat(2)].map(g)
        \\lengths = f(|s| s.count_utf8_bytes())
        \\selves = f(|s| s)
    ;
    try checkTypesModuleDefs(source, &[_]DefAndExpectation{
        .{ .def = "weak", .expected = "Str" },
        .{ .def = "lengths", .expected = "List(U64)" },
        .{ .def = "selves", .expected = "List(Str)" },
    });
}

test "issue 13055: one top-level use of a function that calls a method on a weak literal" {
    const source =
        \\f = |{}| weak.to_str().repeat(2)
        \\a = { v: f({}) }
        \\weak = 5
    ;
    try checkTypesModuleDefs(source, &[_]DefAndExpectation{
        .{ .def = "weak", .expected = "Dec" },
        .{ .def = "a", .expected = "{ v: Str }" },
    });
}

test "issue 13055: a weak literal's method requirement copied through a second function" {
    const source =
        \\weak = 5
        \\f = |{}| weak.to_str().repeat(2)
        \\g = |{}| f({})
        \\a = g({})
    ;
    try checkTypesModule(source, .{ .pass = .last_def }, "Str");
}

test "issue 13055: expect uses a function that calls a method on a weak literal" {
    const source =
        \\weak = 5
        \\f = |{}| weak.to_str().repeat(2)
        \\
        \\expect f({}) == "55"
    ;
    try checkTypesModuleDefs(source, &[_]DefAndExpectation{
        .{ .def = "weak", .expected = "Dec" },
    });
}

// A nominal type's method is a generalized function like any other, and a
// method call dispatched to it copies its requirements on the weak literal.
test "issue 13055: a method that calls a method on a weak top-level number, dispatched from another def" {
    const source =
        \\weak = 5
        \\Thing := { n : U8 }.{
        \\    show = |_t| weak.to_str().repeat(2)
        \\    each = |_t, g| [weak.to_str().repeat(2)].map(g)
        \\}
        \\t = Thing.{ n: 1 }
        \\shown = t.show()
        \\lengths = t.each(|s| s.count_utf8_bytes())
        \\selves = t.each(|s| s)
    ;
    try checkTypesModuleDefs(source, &[_]DefAndExpectation{
        .{ .def = "weak", .expected = "Dec" },
        .{ .def = "shown", .expected = "Str" },
        .{ .def = "lengths", .expected = "List(U64)" },
        .{ .def = "selves", .expected = "List(Str)" },
    });
}

test "issue 13055: a method that calls a method on a weak top-level interpolation, dispatched from another def" {
    const source =
        \\x = "q"
        \\weak = "a${x}b"
        \\Thing := { n : U8 }.{
        \\    show = |_t| weak.repeat(2)
        \\    each = |_t, g| [weak.repeat(2)].map(g)
        \\}
        \\t = Thing.{ n: 1 }
        \\shown = t.show()
        \\lengths = t.each(|s| s.count_utf8_bytes())
        \\selves = t.each(|s| s)
    ;
    try checkTypesModuleDefs(source, &[_]DefAndExpectation{
        .{ .def = "weak", .expected = "Str" },
        .{ .def = "shown", .expected = "Str" },
        .{ .def = "lengths", .expected = "List(U64)" },
        .{ .def = "selves", .expected = "List(Str)" },
    });
}

// The copy's argument decides the literal exactly as the direct operation
// `weak + 3.U8` does: the default must satisfy the copy.
test "issue 13055: a use's copied requirement chooses the weak literal's type" {
    const source =
        \\weak = 5
        \\f = |x| weak + x
        \\a = f(3.U8)
    ;
    try checkTypesModuleDefs(source, &[_]DefAndExpectation{
        .{ .def = "weak", .expected = "U8" },
        .{ .def = "a", .expected = "U8" },
    });
}

test "issue 13055: a copied requirement inside a function chooses the weak literal's type" {
    const source =
        \\weak = 5
        \\f = |x| weak + x
        \\g = |{}| f(3.U8)
    ;
    try checkTypesModuleDefs(source, &[_]DefAndExpectation{
        .{ .def = "weak", .expected = "U8" },
        .{ .def = "g", .expected = "{} -> U8" },
    });
}

// Rejected side: weak means one type, so two copies that need different types
// for the literal cannot both be satisfied.
test "issue 13055: copied requirements that need different types for a weak literal are rejected" {
    const source =
        \\weak = 5
        \\f = |x| weak + x
        \\a = f(3.U8)
        \\b = f(3.I64)
    ;
    try checkTypesModule(source, .fail, "Type Mismatch");
}

// Rejected side: no numeric type has the method the copy needs.
test "issue 13055: a copied requirement no default satisfies is rejected" {
    const source =
        \\weak = 5
        \\f = |{}| weak.count_utf8_bytes()
        \\a = f({})
    ;
    try checkTypesModule(source, .fail, "Missing Method");
}

// An `_` in an annotation is inferred, so a function returning a weak literal
// through a `_` result shares the literal's one type, exactly as it does with
// no annotation, and the literal still takes its default.
test "issue 14088: a method requirement on a weak literal read through an inferred result" {
    const source =
        \\one = "a"
        \\show : a -> Str where [a.to_str : a -> Str]
        \\show = |v| v.to_str()
        \\item : {} -> _
        \\item = |_| one
        \\txt = |d| show(item(d))
        \\
        \\expect txt({}) == "a"
    ;
    try checkTypesModuleDefs(source, &[_]DefAndExpectation{
        .{ .def = "one", .expected = "Str" },
        .{ .def = "item", .expected = "{} -> Str" },
        .{ .def = "txt", .expected = "{} -> Str" },
    });
}

test "issue 14088: each branch flowing into an inferred result shares its weak literal" {
    const source =
        \\one = "a"
        \\two = "b"
        \\item : Bool -> _
        \\item = |c| if c one else two
        \\a = item(True).count_utf8_bytes()
    ;
    try checkTypesModuleDefs(source, &[_]DefAndExpectation{
        .{ .def = "one", .expected = "Str" },
        .{ .def = "two", .expected = "Str" },
        .{ .def = "item", .expected = "Bool -> Str" },
    });
}

test "issue 14088: a returned weak literal shares an inferred result" {
    const source =
        \\one = 5
        \\item : Bool -> _
        \\item = |c| {
        \\    if c {
        \\        return one
        \\    }
        \\    one
        \\}
        \\a = item(True) + 1.U8
    ;
    try checkTypesModuleDefs(source, &[_]DefAndExpectation{
        .{ .def = "one", .expected = "U8" },
        .{ .def = "item", .expected = "Bool -> U8" },
    });
}

test "issue 14088: an inferred tag payload shares a weak literal" {
    const source =
        \\one = 5
        \\item : {} -> [A(_)]
        \\item = |_| A(one)
        \\a = match item({}) {
        \\    A(n) => n + 1.U8
        \\}
    ;
    try checkTypesModuleDefs(source, &[_]DefAndExpectation{
        .{ .def = "one", .expected = "U8" },
        .{ .def = "a", .expected = "U8" },
    });
}

test "issue 14088: an inferred constant shares a weak literal" {
    const source =
        \\one = 5
        \\x : _
        \\x = if True one else one
        \\a = x + 1.U8
    ;
    try checkTypesModuleDefs(source, &[_]DefAndExpectation{
        .{ .def = "one", .expected = "U8" },
        .{ .def = "x", .expected = "U8" },
    });
}

// The nested function's result is its enclosing function's own parameter, so
// the enclosing function still decides it, and generalizes over it.
test "issue 14088: an inferred result shares the enclosing function's parameter" {
    const source =
        \\outer = |p| {
        \\    inner : {} -> _
        \\    inner = |_| p
        \\    inner({})
        \\}
    ;
    try checkTypesModule(source, .{ .pass = .last_def }, "a -> a");
}

// The annotation declares the `Try` and its error row and leaves the success
// type to the body, which only the enclosing function knows.
test "issue 14088: a hole inside a declared result belongs to the enclosing function" {
    const source =
        \\outer = |p| {
        \\    inner : {} -> Try(_, [Bad])
        \\    inner = |_| p
        \\    match inner({}) {
        \\        Ok(v) => v
        \\        Err(Bad) => crash "bad"
        \\    }
        \\}
        \\num = outer(Ok(1.U8))
        \\txt = outer(Ok("s"))
    ;
    try checkTypesModuleDefs(source, &[_]DefAndExpectation{
        .{ .def = "outer", .expected = "Try(a, [Bad]) -> a" },
        .{ .def = "num", .expected = "U8" },
        .{ .def = "txt", .expected = "Str" },
    });
}

// The variable belongs to a scope two boundaries out, so the hole stays
// shared through the boundary between them.
test "issue 14088: a hole inside a declared result stays shared through an intermediate function" {
    const source =
        \\outer = |p| {
        \\    mid = |q| {
        \\        inner : {} -> Try(_, [Bad])
        \\        inner = |_| p
        \\        (q, inner({}))
        \\    }
        \\    (_, r) = mid(1.U8)
        \\    (_, s) = mid("z")
        \\    [r, s]
        \\}
        \\num = outer(Ok(1.U8))
    ;
    try checkTypesModuleDefs(source, &[_]DefAndExpectation{
        .{ .def = "outer", .expected = "Try(a, [Bad]) -> List(Try(a, [Bad]))" },
        .{ .def = "num", .expected = "List(Try(U8, [Bad]))" },
    });
}

// The hole's type is `AB` because the body gave it `ab`, and `AB` is also what
// the annotation declares beside it. The declared position still waits for `p`,
// so `p` keeps the narrower row its own function gives it.
test "issue 14088: a declared position of the type a hole was given still waits" {
    const source =
        \\AB : [A, B]
        \\ab : AB
        \\ab = B
        \\only_a : [A] -> U8
        \\only_a = |_| 1
        \\outer = |p| {
        \\    inner : {} -> [T(AB, _)]
        \\    inner = |_| T(p, ab)
        \\    n = only_a(p)
        \\    (match inner({}) {
        \\        T(A, _) => 10.U8
        \\        T(B, _) => 20
        \\    }, n)
        \\}
    ;
    try checkTypesModule(source, .{ .pass = .last_def }, "[A] -> (U8, U8)");
}

// The same function with both positions declared.
test "issue 14088: two declared positions of one type wait" {
    const source =
        \\AB : [A, B]
        \\ab : AB
        \\ab = B
        \\only_a : [A] -> U8
        \\only_a = |_| 1
        \\outer = |p| {
        \\    inner : {} -> [T(AB, AB)]
        \\    inner = |_| T(p, ab)
        \\    n = only_a(p)
        \\    (match inner({}) {
        \\        T(A, _) => 10.U8
        \\        T(B, _) => 20
        \\    }, n)
        \\}
    ;
    try checkTypesModule(source, .{ .pass = .last_def }, "[A] -> (U8, U8)");
}

// `p` stands at the declared position and at the hole, so the hole has the
// declared type.
test "issue 14088: a value at a declared position and at a hole waits" {
    const source =
        \\AB : [A, B]
        \\only_a : [A] -> U8
        \\only_a = |_| 1
        \\outer = |p| {
        \\    inner : {} -> [T(AB, _)]
        \\    inner = |_| T(p, p)
        \\    n = only_a(p)
        \\    (match inner({}) {
        \\        T(A, A) => 10.U8
        \\        T(B, B) => 20
        \\        _ => 30
        \\    }, n)
        \\}
    ;
    try checkTypesModule(source, .{ .pass = .last_def }, "[A] -> (U8, U8)");
}

// The hole's type is built around the declared position's.
test "issue 14088: a hole holding a value from a declared position waits" {
    const source =
        \\AB : [A, B]
        \\only_a : [A] -> U8
        \\only_a = |_| 1
        \\outer = |p| {
        \\    inner : {} -> [T(AB, _)]
        \\    inner = |_| T(p, Wrap(p))
        \\    n = only_a(p)
        \\    (match inner({}) {
        \\        T(A, _) => 10.U8
        \\        T(B, _) => 20
        \\    }, n)
        \\}
    ;
    try checkTypesModule(source, .{ .pass = .last_def }, "[A] -> (U8, U8)");
}

// The declared position is inside an alias the annotation names.
test "issue 14088: a value inside a declared alias and at a hole waits" {
    const source =
        \\AB : [A, B]
        \\only_a : [A] -> U8
        \\only_a = |_| 1
        \\D : [W(AB)]
        \\outer = |p| {
        \\    inner : {} -> [T(D, _)]
        \\    inner = |_| T(W(p), p)
        \\    n = only_a(p)
        \\    (match inner({}) {
        \\        T(W(A), _) => 10.U8
        \\        T(W(B), _) => 20
        \\    }, n)
        \\}
    ;
    try checkTypesModule(source, .{ .pass = .last_def }, "[A] -> (U8, U8)");
}

// Rejected side: the branches of an inferred payload share one type, as they do
// without an annotation, so `p` is an `AB`.
test "issue 14088: branches that fill one hole share its type" {
    const source =
        \\AB : [A, B]
        \\ab : AB
        \\ab = B
        \\only_a : [A] -> U8
        \\only_a = |_| 1
        \\outer = |p, q| {
        \\    inner : {} -> [T(_)]
        \\    inner = |_| if q T(ab) else T(p)
        \\    n = only_a(p)
        \\    (match inner({}) {
        \\        T(A) => 10.U8
        \\        T(B) => 20
        \\    }, n)
        \\}
    ;
    try checkTypesModule(source, .fail, "Type Mismatch");
}

// Rejected side: `a` promises every type, and the body returns `p` as one. The
// branches give the hole the type `a`, so this is the mistake `a -> a` reports.
test "issue 14088: a hole given a declared variable keeps its promise" {
    const source =
        \\outer = |p, c| {
        \\    inner : a -> _
        \\    inner = |x| if c p else x
        \\    inner(p)
        \\}
    ;
    try checkTypesModule(source, .fail, "Type Mismatch");
}

// Rejected side: two results wait for `p`, and the type its own function gives
// it fits neither, which is one mistake and one report.
test "issue 14088: two results waiting for one variable reject it once" {
    const source =
        \\only_a : List([A]) -> U8
        \\only_a = |_| 1
        \\outer = |p| {
        \\    first : {} -> List([A, B])
        \\    first = |_| p
        \\    second : {} -> List([A, B])
        \\    second = |_| p
        \\    n = only_a(p)
        \\    (n, first({}), second({}))
        \\}
    ;
    try checkTypesModule(source, .fail, "Type Mismatch");
}

// Rejected side: a weak literal has one type however it is read.
test "issue 14088: an inferred result does not make a weak literal polymorphic" {
    const source =
        \\one = 5
        \\item : {} -> _
        \\item = |_| one
        \\a = item({}) + 1.U8
        \\b = item({}) + 1.I64
    ;
    try checkTypesModule(source, .fail, "Type Mismatch");
}

test "issue 14088: branches of an inferred result that disagree are rejected" {
    const source =
        \\one = 5
        \\two = "b"
        \\item : Bool -> _
        \\item = |c| if c one else two
    ;
    try checkTypesModule(source, .fail, "Type Mismatch");
}

// PRINCIPALITY. Writing an annotation may only ever NARROW an inferred type,
// never widen it. These two modules differ ONLY in whether the dispatch
// chain's receiver carries an annotation, so every def must infer the same
// type in both.
//
// This states the promise itself rather than the machinery that keeps it, so
// it fails no matter HOW a change breaks it—in particular if a later change
// ever settles an outer-scope receiver before the whole module has been read,
// every def resting on that receiver would silently be decided against a
// guessed type instead of the real one, and this test is what catches it.
//
// The two call sites at different element types are load-bearing: `f`'s
// polymorphism is only observable through them. With one call site, or none,
// both modules agree even when the receiver's chain has collapsed `f` to a
// single module-wide type, and the test proves nothing.
const principality_chain_defs = &[_]DefAndExpectation{
    .{ .def = "f", .expected = "(Str -> b) -> List(b)" },
    .{ .def = "lengths", .expected = "List(U64)" },
    .{ .def = "selves", .expected = "List(Str)" },
};

test "check type - principality - annotated receiver, two call sites" {
    const source =
        \\top_str : Str
        \\top_str = "a,b,c"
        \\f = |g| top_str.split_on(",").map(g)
        \\lengths = f(|s| s.count_utf8_bytes())
        \\selves = f(|s| s)
    ;
    try checkTypesModuleDefs(source, principality_chain_defs);
}

test "check type - principality - inferred receiver, two call sites" {
    const source =
        \\top_str = "a,b,c"
        \\f = |g| top_str.split_on(",").map(g)
        \\lengths = f(|s| s.count_utf8_bytes())
        \\selves = f(|s| s)
    ;
    try checkTypesModuleDefs(source, principality_chain_defs);
}

const principality_enclosing_defs = &[_]DefAndExpectation{
    .{ .def = "outer", .expected = "_arg -> (List(U64), List(Str))" },
    .{ .def = "result", .expected = "(List(U64), List(Str))" },
};

test "check type - principality - annotated enclosing weak receiver, two call sites" {
    const source =
        \\outer = |_unit| {
        \\    weak : Str
        \\    weak = "a,b,c"
        \\    f = |g| weak.split_on(",").map(g)
        \\    lengths = f(|s| s.count_utf8_bytes())
        \\    selves = f(|s| s)
        \\    (lengths, selves)
        \\}
        \\result = outer({})
    ;
    try checkTypesModuleDefs(source, principality_enclosing_defs);
}

test "check type - principality - inferred enclosing weak receiver, two call sites" {
    const source =
        \\outer = |_unit| {
        \\    weak = "a,b,c"
        \\    f = |g| weak.split_on(",").map(g)
        \\    lengths = f(|s| s.count_utf8_bytes())
        \\    selves = f(|s| s)
        \\    (lengths, selves)
        \\}
        \\result = outer({})
    ;
    try checkTypesModuleDefs(source, principality_enclosing_defs);
}

test "check type - principality - inferred enclosing weak receiver, direct calls" {
    const source =
        \\outer = |_unit| {
        \\    weak = "a,b,c"
        \\    lengths = weak.split_on(",").map(|s| s.count_utf8_bytes())
        \\    selves = weak.split_on(",").map(|s| s)
        \\    (lengths, selves)
        \\}
        \\result = outer({})
    ;
    try checkTypesModuleDefs(source, principality_enclosing_defs);
}

test "check type - principality - annotated weak numeric receiver, two call sites" {
    const source =
        \\weak : I64
        \\weak = 5
        \\f = |g| weak.to_str().split_on(",").map(g)
        \\lengths = f(|s| s.count_utf8_bytes())
        \\selves = f(|s| s)
    ;
    try checkTypesModuleDefs(source, principality_chain_defs);
}

test "check type - principality - inferred weak numeric receiver, two call sites" {
    const source =
        \\weak = 5
        \\f = |g| weak.to_str().split_on(",").map(g)
        \\lengths = f(|s| s.count_utf8_bytes())
        \\selves = f(|s| s)
    ;
    try checkTypesModuleDefs(source, principality_chain_defs);
}

const principality_transitive_defs = &[_]DefAndExpectation{
    .{ .def = "base", .expected = "(Str -> b) -> List(b)" },
    .{ .def = "f", .expected = "(Str -> b) -> List(b)" },
    .{ .def = "lengths", .expected = "List(U64)" },
    .{ .def = "selves", .expected = "List(Str)" },
};

test "check type - principality - annotated transitive scheme requirement" {
    const source =
        \\weak : Str
        \\weak = "a,b,c"
        \\base = |g| weak.split_on(",").map(g)
        \\f = |g| base(g)
        \\lengths = f(|s| s.count_utf8_bytes())
        \\selves = f(|s| s)
    ;
    try checkTypesModuleDefs(source, principality_transitive_defs);
}

test "check type - principality - inferred transitive scheme requirement" {
    const source =
        \\weak = "a,b,c"
        \\base = |g| weak.split_on(",").map(g)
        \\f = |g| base(g)
        \\lengths = f(|s| s.count_utf8_bytes())
        \\selves = f(|s| s)
    ;
    try checkTypesModuleDefs(source, principality_transitive_defs);
}

test "check type - principality - repeated transitive helper uses remain independent" {
    const source =
        \\weak = "a,b,c"
        \\base = |g| weak.split_on(",").map(g)
        \\pair = |g| (base(g), base(g))
        \\f = |g| pair(g)
        \\lengths = f(|s| s.count_utf8_bytes())
        \\selves = f(|s| s)
    ;
    try checkTypesModuleDefs(source, &.{
        .{ .def = "base", .expected = "(Str -> b) -> List(b)" },
        .{ .def = "pair", .expected = "(Str -> b) -> (List(b), List(b))" },
        .{ .def = "f", .expected = "(Str -> b) -> (List(b), List(b))" },
        .{ .def = "lengths", .expected = "(List(U64), List(U64))" },
        .{ .def = "selves", .expected = "(List(Str), List(Str))" },
    });
}

test "check type - principality - recursive scheme copies pending requirement per use" {
    const source =
        \\weak = "a,b,c"
        \\f = |g, n|
        \\    if n == 0
        \\        weak.split_on(",").map(g)
        \\    else
        \\        f(g, n - 1)
        \\lengths = f(|s| s.count_utf8_bytes(), 1)
        \\selves = f(|s| s, 1)
    ;
    try checkTypesModuleDefs(source, &.{
        .{ .def = "lengths", .expected = "List(U64)" },
        .{ .def = "selves", .expected = "List(Str)" },
    });
}

test "check type - principality - forward annotated scheme copies pending requirement" {
    const source =
        \\weak = "a,b,c"
        \\forward : (Str -> b), U64 -> List(b)
        \\forward = |g, n| f(g, n)
        \\f : (Str -> b), U64 -> List(b)
        \\f = |g, n|
        \\    if n == 0
        \\        weak.split_on(",").map(g)
        \\    else
        \\        forward(g, n - 1)
        \\lengths = forward(|s| s.count_utf8_bytes(), 1)
        \\selves = forward(|s| s, 1)
    ;
    try checkTypesModuleDefs(source, &.{
        .{ .def = "lengths", .expected = "List(U64)" },
        .{ .def = "selves", .expected = "List(Str)" },
    });
}

test "check type - discharged scheme requirement is not replayed by later uses" {
    const source =
        \\weak = "abc"
        \\f = |_unit| weak.to_i128()
        \\pin : Str
        \\pin = weak
        \\first = f({})
        \\second = f({})
    ;
    try checkTypesModule(source, .fail, "Missing Method");
}

test "check type - shared pending scheme requirement reports once across uses" {
    const source =
        \\weak = "abc"
        \\f = |_unit| weak.to_i128()
        \\first = f({})
        \\second = f({})
        \\third = f({})
    ;
    var test_env = try TestEnv.init("Test", source);
    defer test_env.deinit();
    try testing.expectEqual(@as(usize, 1), try test_env.typeProblemCount());
    try test_env.assertFirstTypeError("Missing Method");
}

test "check type - independent value dispatch sites each receive an ambiguity judgment" {
    const source =
        \\make : {} -> a
        \\make = |_| crash "no value"
        \\weak = make({})
        \\first = weak.to_i128()
        \\second = weak.to_i128()
    ;
    var test_env = try TestEnv.init("Test", source);
    defer test_env.deinit();
    var creation_candidates: usize = 0;
    for (test_env.checker.ambiguity_candidates.items) |candidate| {
        if (candidate.source == .creation) {
            try testing.expect(candidate.judged);
            creation_candidates += 1;
        }
    }
    try testing.expectEqual(@as(usize, 2), creation_candidates);
}

const principality_result_flow_defs = &[_]DefAndExpectation{
    .{ .def = "f", .expected = "(Str -> b) -> [Mapped(List(b))]" },
    .{ .def = "lengths", .expected = "[Mapped(List(U64))]" },
    .{ .def = "selves", .expected = "[Mapped(List(Str))]" },
};

test "check type - principality - annotated requirement result flows into return type" {
    const source =
        \\weak : Str
        \\weak = "a,b,c"
        \\f = |g| Mapped(weak.split_on(",").map(g))
        \\lengths = f(|s| s.count_utf8_bytes())
        \\selves = f(|s| s)
    ;
    try checkTypesModuleDefs(source, principality_result_flow_defs);
}

test "check type - principality - inferred requirement result flows into return type" {
    const source =
        \\weak = "a,b,c"
        \\f = |g| Mapped(weak.split_on(",").map(g))
        \\lengths = f(|s| s.count_utf8_bytes())
        \\selves = f(|s| s)
    ;
    try checkTypesModuleDefs(source, principality_result_flow_defs);
}

test "check type - principality - literal-constrained lambda parameter remains polymorphic" {
    const source =
        \\func = |offset| {
        \\    condition = offset == 1
        \\    f = if condition |x| x + offset else |x| x * 2
        \\    f(10)
        \\}
        \\as_u8 : U8
        \\as_u8 = func(10.U8)
        \\as_i64 : I64
        \\as_i64 = func(10.I64)
    ;
    try checkTypesModuleDefs(source, &.{
        .{ .def = "as_u8", .expected = "U8" },
        .{ .def = "as_i64", .expected = "I64" },
    });
}

test "check type - generalized numeral-constrained lambda accepts integer and fraction uses" {
    const source =
        \\app [main] { pf: platform "platform.roc" }
        \\
        \\num = 42
        \\frac = 4.2
        \\int_add = num + 10
        \\int_multiply = num * 2
        \\float_add = num + 3.14
        \\float_multiply = num * 2.5
        \\double = |x| x * 2
        \\int_doubled = double(5)
        \\float_doubled = double(2.5)
        \\main = |_| int_add + int_multiply
    ;
    var test_env = try TestEnv.init("Test", source);
    defer test_env.deinit();
    try test_env.assertNoErrors();
}

const GeneratedWeakLiteral = enum { quote, numeral };
const GeneratedResultWrapper = enum { direct, record };
const GeneratedAnnotationSite = enum { none, receiver, helper, lengths, selves };

fn generatedPrincipalitySource(
    allocator: std.mem.Allocator,
    weak: GeneratedWeakLiteral,
    wrapper: GeneratedResultWrapper,
    transitive: bool,
    annotation_site: GeneratedAnnotationSite,
    invalid_result: bool,
) std.mem.Allocator.Error![]u8 {
    const receiver_annotation = if (annotation_site == .receiver)
        switch (weak) {
            .quote => "weak : Str\n",
            .numeral => "weak : Dec\n",
        }
    else
        "";
    const weak_literal = switch (weak) {
        .quote => "\"a,b,c\"",
        .numeral => "5",
    };
    const normalized = switch (weak) {
        .quote => "weak",
        .numeral => "weak.to_str()",
    };
    const mapped = try std.fmt.allocPrint(allocator, "{s}.split_on(\",\").map(g)", .{normalized});
    defer allocator.free(mapped);
    const wrapped = switch (wrapper) {
        .direct => try allocator.dupe(u8, mapped),
        .record => try std.fmt.allocPrint(allocator, "{{ value: {s} }}", .{mapped}),
    };
    defer allocator.free(wrapped);

    const base_binding = if (transitive)
        try std.fmt.allocPrint(allocator, "base = |g| {s}\n", .{wrapped})
    else
        try allocator.dupe(u8, "");
    defer allocator.free(base_binding);
    const f_body = if (transitive) "base(g)" else wrapped;

    const helper_type = switch (wrapper) {
        .direct => "(Str -> b) -> List(b)",
        .record => "(Str -> b) -> { value : List(b) }",
    };
    const helper_annotation = if (annotation_site == .helper)
        try std.fmt.allocPrint(allocator, "f : {s}\n", .{helper_type})
    else
        try allocator.dupe(u8, "");
    defer allocator.free(helper_annotation);

    const lengths_type = switch (wrapper) {
        .direct => "List(U64)",
        .record => "{ value : List(U64) }",
    };
    const selves_type = switch (wrapper) {
        .direct => "List(Str)",
        .record => "{ value : List(Str) }",
    };
    const lengths_annotation = if (annotation_site == .lengths)
        try std.fmt.allocPrint(allocator, "lengths : {s}\n", .{lengths_type})
    else
        try allocator.dupe(u8, "");
    defer allocator.free(lengths_annotation);
    const selves_annotation = if (annotation_site == .selves)
        try std.fmt.allocPrint(allocator, "selves : {s}\n", .{selves_type})
    else
        try allocator.dupe(u8, "");
    defer allocator.free(selves_annotation);
    const invalid_binding = if (invalid_result)
        "bad : Str\nbad = lengths\n"
    else
        "";

    return std.fmt.allocPrint(
        allocator,
        "{s}weak = {s}\n{s}{s}f = |g| {s}\n{s}lengths = f(|s| s.count_utf8_bytes())\n{s}selves = f(|s| s)\n{s}",
        .{
            receiver_annotation,
            weak_literal,
            base_binding,
            helper_annotation,
            f_body,
            lengths_annotation,
            selves_annotation,
            invalid_binding,
        },
    );
}

fn expectGeneratedDefTypesEqual(
    allocator: std.mem.Allocator,
    inferred: *TestEnv,
    annotated: *TestEnv,
    transitive: bool,
) TestEnv.TestEnvError!void {
    const names = [_][]const u8{ "weak", "f", "lengths", "selves" };
    for (names) |name| {
        const inferred_type = try inferred.allocDefType(allocator, name);
        defer allocator.free(inferred_type);
        const annotated_type = try annotated.allocDefType(allocator, name);
        defer allocator.free(annotated_type);
        try testing.expectEqualStrings(inferred_type, annotated_type);
    }
    if (transitive) {
        const inferred_type = try inferred.allocDefType(allocator, "base");
        defer allocator.free(inferred_type);
        const annotated_type = try annotated.allocDefType(allocator, "base");
        defer allocator.free(annotated_type);
        try testing.expectEqualStrings(inferred_type, annotated_type);
    }
}

test "check type - generated principality under optional exact annotations" {
    const allocator = testing.allocator;
    // Exercise the complete product of weak literal, result wrapper, and
    // transitive helper exactly once. Each source is still assembled from the
    // selected typed constructs; order is irrelevant because every case gets
    // an independent TestEnv.
    for (0..8) |raw_combination| {
        const combination: u3 = @intCast(raw_combination);
        const weak: GeneratedWeakLiteral = @fromBackingInt(@intCast(combination & 0b001));
        const wrapper: GeneratedResultWrapper = @fromBackingInt(@intCast((combination >> 1) & 0b001));
        const transitive = combination & 0b100 != 0;

        const inferred_source = try generatedPrincipalitySource(
            allocator,
            weak,
            wrapper,
            transitive,
            .none,
            false,
        );
        defer allocator.free(inferred_source);
        var inferred = try TestEnv.init("Test", inferred_source);
        defer inferred.deinit();
        try inferred.assertNoErrors();

        const annotation_sites = [_]GeneratedAnnotationSite{ .receiver, .helper, .lengths, .selves };
        for (annotation_sites) |annotation_site| {
            const annotated_source = try generatedPrincipalitySource(
                allocator,
                weak,
                wrapper,
                transitive,
                annotation_site,
                false,
            );
            defer allocator.free(annotated_source);
            var annotated = try TestEnv.init("Test", annotated_source);
            defer annotated.deinit();
            try annotated.assertNoErrors();
            try expectGeneratedDefTypesEqual(allocator, &inferred, &annotated, transitive);
        }

        // An unrelated bad result stays rejected when the weak receiver gets
        // its exact annotation: adding the annotation cannot unlock the module.
        const rejected_source = try generatedPrincipalitySource(
            allocator,
            weak,
            wrapper,
            transitive,
            .none,
            true,
        );
        defer allocator.free(rejected_source);
        var rejected = try TestEnv.init("Test", rejected_source);
        defer rejected.deinit();
        try testing.expect((try rejected.typeProblemCount()) > 0);

        const rejected_annotated_source = try generatedPrincipalitySource(
            allocator,
            weak,
            wrapper,
            transitive,
            .receiver,
            true,
        );
        defer allocator.free(rejected_annotated_source);
        var rejected_annotated = try TestEnv.init("Test", rejected_annotated_source);
        defer rejected_annotated.deinit();
        try testing.expect((try rejected_annotated.typeProblemCount()) > 0);
    }
}

// PRINCIPALITY. A definition whose generalization boundary resolves a pending
// dispatch target checks every earlier unchecked group inside that boundary,
// sharing the module-wide rank counter with those nested checks. Schemes those
// groups capture belong to their own module-level definitions, so the boundary
// owner's generalization must leave them intact: `lengths`/`selves` must see
// `f`'s pending `split_on`/`map` relation over `weak` no matter which
// definition's boundary caused `f` to be checked. All four defs must infer
// exactly what they infer when `f` is checked outside any other boundary
// (the reordered control below).
const pending_dispatch_boundary_defs = &[_]DefAndExpectation{
    .{ .def = "user", .expected = "_arg -> Str" },
    .{ .def = "f", .expected = "(Str -> b) -> List(b)" },
    .{ .def = "lengths", .expected = "List(U64)" },
    .{ .def = "selves", .expected = "List(Str)" },
};

test "check type - principality - module scheme survives unrelated pending-dispatch boundary" {
    // `user` dispatches to `Thing.tag`, an unannotated method defined later,
    // so `user`'s boundary checks `f`'s group before generalizing. The uses
    // of `f` come after `Thing`, so they replay `f`'s scheme afterward.
    const source =
        \\weak = "a,b,c"
        \\user = |_x| Thing.Val("z").tag()
        \\f = |g| weak.split_on(",").map(g)
        \\Thing := [Val(Str)].{
        \\  tag = |Thing.Val(s)| s
        \\}
        \\lengths = f(|s| s.count_utf8_bytes())
        \\selves = f(|s| s)
    ;
    try checkTypesModuleDefs(source, pending_dispatch_boundary_defs);
}

test "check type - principality - scheme copies made inside unrelated pending-dispatch boundary" {
    // Same module with the uses of `f` ahead of `Thing`, so `user`'s boundary
    // checks `f`, `lengths`, and `selves` while resolving its pending target:
    // the per-use scheme copies themselves are made inside that boundary.
    const source =
        \\weak = "a,b,c"
        \\user = |_x| Thing.Val("z").tag()
        \\f = |g| weak.split_on(",").map(g)
        \\lengths = f(|s| s.count_utf8_bytes())
        \\selves = f(|s| s)
        \\Thing := [Val(Str)].{
        \\  tag = |Thing.Val(s)| s
        \\}
    ;
    try checkTypesModuleDefs(source, pending_dispatch_boundary_defs);
}

test "check type - principality - helper checked ahead of unrelated pending-dispatch boundary" {
    // Control: identical module except `f` sits ahead of `user`, so `f`'s
    // group is already checked when `user`'s boundary resolves its pending
    // target. The two tests above must infer exactly these same types.
    const source =
        \\weak = "a,b,c"
        \\f = |g| weak.split_on(",").map(g)
        \\user = |_x| Thing.Val("z").tag()
        \\Thing := [Val(Str)].{
        \\  tag = |Thing.Val(s)| s
        \\}
        \\lengths = f(|s| s.count_utf8_bytes())
        \\selves = f(|s| s)
    ;
    try checkTypesModuleDefs(source, pending_dispatch_boundary_defs);
}

// PRINCIPALITY. `base` receives its dispatch receiver as an ARGUMENT, so
// `f = |g| base(weak, g)` meets `base`'s where-constraints as attached
// constraints copied during instantiation, and their fresh receiver unifies
// outward with the module-level `weak`. The still-pending relation must enter
// `f`'s scheme exactly as it does when `base` names `weak` directly (the
// "transitive scheme requirement" tests above): these two modules differ only
// in `weak`'s annotation, so every def must infer the same type in both.
const principality_argument_routed_defs = &[_]DefAndExpectation{
    .{ .def = "base", .expected =
    \\c, d -> e
    \\  where [
    \\    c.split_on : c, h -> i,
    \\    h.from_quote : Str -> Try(h, [BadQuotedBytes(Str)]),
    \\    i.map : i, d -> e,
    \\  ]
    },
    .{ .def = "f", .expected = "(Str -> b) -> List(b)" },
    .{ .def = "lengths", .expected = "List(U64)" },
    .{ .def = "selves", .expected = "List(Str)" },
};

test "check type - principality - annotated argument-routed transitive scheme requirement" {
    const source =
        \\weak : Str
        \\weak = "a,b,c"
        \\base = |r, g| r.split_on(",").map(g)
        \\f = |g| base(weak, g)
        \\lengths = f(|s| s.count_utf8_bytes())
        \\selves = f(|s| s)
    ;
    try checkTypesModuleDefs(source, principality_argument_routed_defs);
}

test "check type - principality - inferred argument-routed transitive scheme requirement" {
    const source =
        \\weak = "a,b,c"
        \\base = |r, g| r.split_on(",").map(g)
        \\f = |g| base(weak, g)
        \\lengths = f(|s| s.count_utf8_bytes())
        \\selves = f(|s| s)
    ;
    try checkTypesModuleDefs(source, principality_argument_routed_defs);
}

// SCHEME OWNERSHIP IS CHECK-ORDER INDEPENDENT. A module-level value def's
// dispatch belongs to no definition's scheme, whether the def is checked
// directly by the module driver or from inside another definition's
// generalization boundary (here `use_it`'s boundary checks `mid`'s group
// while resolving its pending dispatch target into `Thing.tag`). No scheme in
// this module carries a requirement, so no use of any def may instantiate
// one: every ambiguity candidate must be a creation-site record. An
// instantiation-sourced candidate would mean `use_it`'s scheme captured
// `mid`'s relation over `n`—a receiver `use_it` does not own—and replayed it
// at each use of `use_it`.
fn expectNoInstantiatedSchemeRequirements(source: []const u8) TestEnv.TestEnvError!void {
    var test_env = try TestEnv.init("Test", source);
    defer test_env.deinit();
    try test_env.assertNoErrors();
    try test_env.assertDefType("mid", "List(Str)");
    var instantiation_candidates: usize = 0;
    for (test_env.checker.ambiguity_candidates.items) |candidate| {
        if (candidate.source == .instantiation) instantiation_candidates += 1;
    }
    try testing.expectEqual(@as(usize, 0), instantiation_candidates);
}

test "check type - lazily checked value def dispatch stays out of enclosing boundary's scheme" {
    try expectNoInstantiatedSchemeRequirements(
        \\n = "a,b,c"
        \\use_it = |_x| Thing.Val("z").tag()
        \\mid = n.split_on(",")
        \\Thing := [Val(Str)].{
        \\  tag = |Thing.Val(s)| s
        \\}
        \\first = use_it({})
        \\second = use_it({})
    );
}

test "check type - value def dispatch checked ahead of boundary stays out of every scheme" {
    // Control: identical module except `mid` sits ahead of `use_it`, so the
    // module driver checks it before any boundary is active.
    try expectNoInstantiatedSchemeRequirements(
        \\n = "a,b,c"
        \\mid = n.split_on(",")
        \\use_it = |_x| Thing.Val("z").tag()
        \\Thing := [Val(Str)].{
        \\  tag = |Thing.Val(s)| s
        \\}
        \\first = use_it({})
        \\second = use_it({})
    );
}

// DERIVED CODEC VALIDATION MUST SHARE OUTER-RANK RECEIVERS. When derived-shape
// validation reaches a local annotated method (here `ItemKind.encoder_for`,
// found through the derived record encoder inside `Json.to_str`), the
// instantiation of that method's scheme must keep body requirements rooted at
// module-level receivers (`weak`'s pending `split_on`/`get` relation)
// connected to those receivers, exactly as scheme replay does at ordinary use
// sites. A disconnected copy strands the `get` index literal on fresh vars
// where it can never meet `List.get`'s `U64` index, so it defaults and the
// module spuriously fails to check.

test "check type - derived codec - annotated encoder_for body with module-level receiver requirement" {
    const source =
        \\weak = "a,b,c"
        \\ItemKind := [Basic, Fancy].{
        \\  encoder_for : encoding -> (ItemKind, state -> Try(state, err))
        \\  encoder_for = |_encoding| {
        \\    parts = weak.split_on(",")
        \\    _ = parts.get(0)
        \\    |_kind, state| Ok(state)
        \\  }
        \\}
        \\out = Json.to_str({ kind: ItemKind.Basic })
    ;
    var test_env = try TestEnv.init("Test", source);
    defer test_env.deinit();
    try test_env.assertNoErrors();
}

test "check type - derived codec - annotated encoder_for body with annotated module-level receiver" {
    // Control: identical module except `weak` is annotated, so the body's
    // `split_on`/`get` dispatches resolve against `Str` right away and no
    // module-level pending relation enters `encoder_for`'s scheme.
    const source =
        \\weak : Str
        \\weak = "a,b,c"
        \\ItemKind := [Basic, Fancy].{
        \\  encoder_for : encoding -> (ItemKind, state -> Try(state, err))
        \\  encoder_for = |_encoding| {
        \\    parts = weak.split_on(",")
        \\    _ = parts.get(0)
        \\    |_kind, state| Ok(state)
        \\  }
        \\}
        \\out = Json.to_str({ kind: ItemKind.Basic })
    ;
    var test_env = try TestEnv.init("Test", source);
    defer test_env.deinit();
    try test_env.assertNoErrors();
}

test "check type - derived codec - generic structural encoder propagates through schemes" {
    const source =
        \\to_json = |a, b| Json.to_str({ a, b })
        \\forward = |a, b| to_json(a, b)
        \\result = forward("hi", {})
        \\tuple_json = |a, b| Json.to_str((a, b))
        \\tuple_result = tuple_json("hi", {})
    ;
    var test_env = try TestEnv.init("Test", source);
    defer test_env.deinit();
    try test_env.assertNoErrors();
}

test "check type - derived codec - generic structural parser specializes at use" {
    const source =
        \\parse_or = |a, b, text| match Json.parse(text) {
        \\  Ok(value) => value
        \\  Err(_) => { a, b }
        \\}
        \\result = parse_or("", {}, "{}")
    ;
    var test_env = try TestEnv.init("Test", source);
    defer test_env.deinit();
    try test_env.assertNoErrors();
}

test "check type - derived codec - value-restricted structural receiver settles from later use" {
    const source =
        \\make_encoder = |_| |a, b| Json.to_str({ a, b })
        \\to_json = make_encoder({})
        \\result = to_json("hi", {})
    ;
    var test_env = try TestEnv.init("Test", source);
    defer test_env.deinit();
    try test_env.assertNoErrors();
}

// Rejecting an interpolation part retires only the failing use. The
// interpolation's result keeps its solved `Str` type, which every other
// expression sharing that type relies on.
test "check type - interpolation part mismatch keeps the result's Str type" {
    var test_env = try TestEnv.init("Test",
        \\y = 5.U8
        \\main = "${y}"
    );
    defer test_env.deinit();
    try test_env.assertHasTypeError("Type Mismatch");
    try test_env.assertDefTypeOptions("main", "Str", .{ .allow_type_errors = true });
}

// An interpolation's value is the `Ok` payload of its conversion, so an
// interpolation whose target is `Try` would need `Try` itself to declare
// `from_interpolation`. It does not: the literal is used where a non-string
// type is needed.
test "check type - dispatch - interpolation cannot target Try" {
    const source =
        \\Url := [Url(Str)].{
        \\    from_interpolation : List(Str) -> Try((Iter(Str) -> Url), [InvalidInterpolation(Str)])
        \\    from_interpolation = |segments| Str.from_interpolation(segments).map_ok(|assemble| |values| Url.Url(assemble(values)))
        \\}
        \\
        \\main = {
        \\    domain = "example"
        \\    url : Try(Url, [InvalidInterpolation(Str)])
        \\    url = "https://${domain}.com"
        \\    url
        \\}
    ;
    var test_env = try TestEnv.init("Test", source);
    defer test_env.deinit();
    try test_env.assertOneTypeError("Type Mismatch");
}

// Bare patterns leave payload equality requirements on the method's scheme.
// At Expr, the recursive payload closes a concrete implementation backedge.
test "check type - dispatch - inferred recursive nominal equality closes a concrete backedge" {
    const source =
        \\Expr := [Leaf(Str), Next(Expr)].{
        \\    is_eq = |self, other|
        \\        match (self, other) {
        \\            (Leaf(left), Leaf(right)) => left == right
        \\            (Next(left), Next(right)) => left == right
        \\            _ => False
        \\        }
        \\}
        \\
        \\make : {} -> Expr
        \\make = |_| Leaf("a")
        \\
        \\main = Leaf("a") == make({})
        \\qualified = Expr.Leaf("a") == make({})
        \\reversed = make({}) == Leaf("a")
        \\different = Expr.Leaf("b") != make({})
        \\method = Expr.Leaf("a").is_eq(make({}))
    ;
    var test_env = try TestEnv.init("Test", source);
    defer test_env.deinit();
    try test_env.assertNoErrors();
}

test "check type - dispatch - a method called on a tag literal is decided against the plain union" {
    // A method call on `Leaf("a")` is a requirement on its open row, and
    // nothing gives that row a nominal type: the row closes as the plain
    // union, whose derived `is_eq` compares it with itself, not with `Expr`.
    const source =
        \\Expr := [Leaf(Str), Next(Expr)].{
        \\    is_eq = |self, other|
        \\        match (self, other) {
        \\            (Leaf(left), Leaf(right)) => left == right
        \\            (Next(left), Next(right)) => left == right
        \\            _ => False
        \\        }
        \\}
        \\
        \\make : {} -> Expr
        \\make = |_| Leaf("a")
        \\
        \\bare_method = Leaf("a").is_eq(make({}))
    ;
    try checkTypesModule(source, .fail, "Type Mismatch");
}

test "check type - recursive equality method using an enclosing value is a capture" {
    var test_env = try TestEnv.init("Test",
        \\compare_with = |expected, value| {
        \\    Expr := [Leaf(Str), Next(Expr)].{
        \\        is_eq = |self, other|
        \\            match (self, other) {
        \\                (Leaf(left), Leaf(right)) => left == expected and right == expected
        \\                (Next(left), Next(right)) => left == right
        \\                _ => False
        \\            }
        \\    }
        \\    Expr.Next(Expr.Leaf(value)) == Expr.Next(Expr.Leaf(value))
        \\}
        \\same = compare_with("a", "a")
        \\different = compare_with("b", "a")
    );
    defer test_env.deinit();
    try test_env.assertTypeErrorTitles(&.{"Method Captures a Local Value"});
}

test "check type - recursive method using an enclosing value is a capture" {
    var test_env = try TestEnv.init("Test",
        \\compare_with = |expected, value| {
        \\    Expr := [Leaf(Str), Next(Expr)].{
        \\        matches = |self|
        \\            match self {
        \\                Next(next) => next.matches()
        \\                Leaf(left) => left == expected
        \\            }
        \\    }
        \\    Expr.Next(Expr.Leaf(value)).matches()
        \\}
        \\same = compare_with("a", "a")
        \\different = compare_with("b", "a")
    );
    defer test_env.deinit();
    try test_env.assertTypeErrorTitles(&.{"Method Captures a Local Value"});
}

test "check type - recursive equality rejects an unsupported captured comparison" {
    var test_env = try TestEnv.init("Test",
        \\compare_with = |expected, value| {
        \\    Expr := [Leaf(Str -> Str), Next(Expr)].{
        \\        is_eq = |self, other|
        \\            match (self, other) {
        \\                (Leaf(left), Leaf(right)) => left == expected and right == expected
        \\                (Next(left), Next(right)) => left == right
        \\                _ => False
        \\            }
        \\    }
        \\    Expr.Next(Expr.Leaf(value)) == Expr.Next(Expr.Leaf(value))
        \\}
        \\result = compare_with(|x| x, |x| x)
    );
    defer test_env.deinit();
    try test_env.assertFirstTypeError("Type Does Not Support Equality");
}

test "check type - recursive equality does not discharge a sibling missing method" {
    var test_env = try TestEnv.init("Test",
        \\Expr := [Leaf(Str -> Str), Next(Expr)].{
        \\  is_eq = |left, right|
        \\    match (left, right) {
        \\      (Next(a), Next(b)) => a == b
        \\      (Leaf(a), Leaf(b)) => a == b
        \\      _ => False
        \\    }
        \\}
        \\main = Expr.Leaf(|x| x) == Expr.Leaf(|x| x)
    );
    defer test_env.deinit();
    try test_env.assertFirstTypeError("Type Does Not Support Equality");
    try expectNoRecursiveDispatchReported(&test_env);
}

test "check type - concrete recursive where-clause still rejects an incompatible method" {
    var test_env = try TestEnv.init("Test",
        \\Leaf := [L].{
        \\  join : Vec(Leaf), Leaf -> Str
        \\  join = |_, _| "wrong result"
        \\}
        \\Vec(a) := [V(List(a))].{
        \\  join : Vec(a), a -> a where [a.join : Vec(a), a -> a]
        \\  join = |_, sep| sep
        \\}
        \\main = Vec.V([Leaf.L]).join(Leaf.L)
    );
    defer test_env.deinit();
    try std.testing.expect(try test_env.typeProblemCount() > 0);
}

// STRICTLY GROWING DISPATCH CHAINS MUST BE REJECTED STRUCTURALLY. Every
// `go` step dispatches `go` again on a receiver wrapped in two more layers of
// `Wrap`, so the chain can never terminate and no two states on it are ever
// equal. The checker must reject the chain as recursive dispatch quickly,
// rather than grinding out the whole deferred-dispatch budget on receivers
// whose printed form grows without bound.
test "check type - dispatch - strictly growing dispatch chain reports recursive dispatch" {
    const source =
        \\Wrap(a) := [W(a)].{
        \\    step : Wrap(a) -> Wrap(Wrap(Wrap(a)))
        \\    step = |w| Wrap.W(Wrap.W(w))
        \\    go = |w| w.step().go()
        \\}
        \\
        \\main = Wrap.W("seed").go()
    ;
    var test_env = try TestEnv.init("Test", source);
    defer test_env.deinit();
    try test_env.assertOneTypeError("Recursive Dispatch");
}

// Each recursive call dispatches on the result of another method call, so the
// receiver of `is_odd`/`is_even` is reachable only through `pred`'s callable.
// Selecting `pred` at the concrete repeated state fixes that receiver, so the
// cycle closes instead of being rejected.
test "check type - dispatch - recursion through another method's result closes" {
    var test_env = try TestEnv.init("Test",
        \\Num := { n : U64 }.{
        \\    pred = |x| Num.{ n: x.n - 1 }
        \\    is_zero = |x| x.n == 0
        \\    is_even = |x| if x.is_zero() Bool.True else x.pred().is_odd()
        \\    is_odd = |x| if x.is_zero() Bool.False else x.pred().is_even()
        \\}
        \\
        \\main = Num.is_even(Num.{ n: 4 })
    );
    defer test_env.deinit();
    try test_env.assertDefType("main", "Bool");
}

// The repeated state's result type is never determined, so the cycle still
// needs inference and is rejected. The rejection poisons only the failing use:
// `pred`'s reusable definition keeps its concrete result type.
test "check type - dispatch - rejected recursive dispatch leaves the shared receiver's definition intact" {
    var test_env = try TestEnv.init("Test",
        \\N := [Z].{
        \\    pred = |_x| N.Z
        \\    f = |x| x.pred().f()
        \\}
        \\
        \\main = N.f(N.Z)
    );
    defer test_env.deinit();
    try expectRecursiveDispatchReported(&test_env);
    try test_env.assertDefTypeOptions("Test.N.pred", "_arg -> N", .{ .allow_type_errors = true });
}

// The variants below pin the divergence detector's coverage of receivers
// unification can still refine, of growth spelled through aliases, and of
// legal programs the growth rule must never reject. Each rejected variant is
// a chain the checker would otherwise re-derive forever, so these tests
// double as termination witnesses.

fn expectRecursiveDispatchReported(test_env: *TestEnv) TestEnv.TestEnvError!void {
    for (test_env.checker.problems.problems.items) |problem| {
        if (problem == .static_dispatch and problem.static_dispatch == .recursive_dispatch) return;
    }
    return error.TestUnexpectedResult;
}

fn expectNoRecursiveDispatchReported(test_env: *TestEnv) TestEnv.TestEnvError!void {
    for (test_env.checker.problems.problems.items) |problem| {
        if (problem == .static_dispatch and problem.static_dispatch == .recursive_dispatch) {
            return error.TestUnexpectedResult;
        }
    }
}

test "check type - dispatch - strictly growing chain over shared weak receiver reports recursive dispatch" {
    // Every hop's receiver is `Wrap^(2n+1)` of the same still-flex var, so no
    // hop is ever settled and no two states are ever digest-equal. The
    // embedding walk must still see each receiver strictly embedding its
    // same-binding ancestors and reject the chain.
    const source =
        \\Wrap(a) := [W(a)].{
        \\    step : Wrap(a) -> Wrap(Wrap(Wrap(a)))
        \\    step = |w| Wrap.W(Wrap.W(w))
        \\    go = |w| w.step().go()
        \\}
        \\
        \\make : {} -> a
        \\make = |_| crash "seed"
        \\main = Wrap.W(make({})).go()
    ;
    var test_env = try TestEnv.init("Test", source);
    defer test_env.deinit();
    try expectRecursiveDispatchReported(&test_env);
}

test "check type - dispatch - insertion growth minting a fresh flex per hop reports recursive dispatch" {
    // `step`'s return nests the receiver's element next to a type variable
    // that is free in the annotation, so every hop mints a fresh flex and
    // wraps the previous receiver's interior one level deeper. No receiver is
    // a structural subterm of any later one—the old spine is re-parenthesized
    // around the insertion—so only embedding (couple or dive past any big-side
    // constructor) can relate the states and stop the chain.
    const source =
        \\Wrap(a) := [W(a)].{
        \\    step : Wrap(a) -> Wrap(Wrap((a, b)))
        \\    step = |_w| crash "unreachable"
        \\    go = |w| w.step().go()
        \\}
        \\
        \\main = Wrap.W("seed").go()
    ;
    var test_env = try TestEnv.init("Test", source);
    defer test_env.deinit();
    try expectRecursiveDispatchReported(&test_env);
}

test "check type - dispatch - non-growing chain minting a fresh flex per hop reports recursive dispatch" {
    // `step` discards the receiver and returns `Wrap^3` of a fresh flex, so
    // every hop after the first has an alpha-equivalent state and the exact
    // repeated-state rule must reject it without any settledness gate.
    const source =
        \\Wrap(a) := [W(a)].{
        \\    step : Wrap(a) -> Wrap(Wrap(Wrap(b)))
        \\    step = |_w| crash "unreachable"
        \\    go = |w| w.step().go()
        \\}
        \\
        \\main = Wrap.W("seed").go()
    ;
    var test_env = try TestEnv.init("Test", source);
    defer test_env.deinit();
    try test_env.assertOneTypeError("Recursive Dispatch");
}

test "check type - dispatch - growth spelled through alias arguments reports recursive dispatch" {
    // The receiver grows only inside the arguments of the `Ph` alias whose
    // backing (`Nom(q)`) never mentions its first parameter. The detector
    // must see growth through alias spelling rather than looping forever on
    // receivers whose backing looks constant.
    const source =
        \\Nom(a) := [N(a)].{
        \\    grow : Ph(p, a) -> Ph(Ph(p, a), a)
        \\    grow = |_| crash "n"
        \\    go = |x| x.grow().go()
        \\}
        \\Ph(p, q) : Nom(q)
        \\seed : Ph({}, Str)
        \\seed = crash "seed"
        \\main = seed.go()
    ;
    var test_env = try TestEnv.init("Test", source);
    defer test_env.deinit();
    try test_env.assertOneTypeError("Recursive Dispatch");
}

test "check type - dispatch - larger argument-supplied receiver on one lineage is not recursive dispatch" {
    // `main`'s call makes `b := Nom(Nom(Base))`, so the `where`-obligation on
    // `b` re-enters `Nom.pick` with a receiver that strictly embeds the first
    // edge's `Nom(Base)`—but the larger receiver arrived from a call-site
    // argument, not from the derivation pumping itself, and the chain
    // terminates at `Base.pick`. A single growth step must stay legal.
    const source =
        \\Base := [B].{
        \\    pick : Base, Base -> Base
        \\    pick = |x, _| x
        \\}
        \\Nom(a) := [N(a)].{
        \\    pick : Nom(a), b -> b where [b.pick : b, Base -> Base]
        \\    pick = |_, y| y
        \\}
        \\seed : Nom(Base)
        \\seed = crash "s"
        \\other : Nom(Nom(Base))
        \\other = crash "o"
        \\main = seed.pick(other)
    ;
    var test_env = try TestEnv.init("Test", source);
    defer test_env.deinit();
    try test_env.assertNoErrors();
}

test "check type - dispatch - phantom alias receiver never matches its bare backing" {
    // Same chain as the bare control above, but the first receiver is spelled
    // through `A(Str, Base)`, an alias whose backing discards its first
    // argument. Discarding the alias arguments would make the receiver
    // compare equal to bare `Nom(Base)` and reject this legal program; the
    // embedding walk must keep the alias identity and its arguments.
    const source =
        \\Base := [B].{
        \\    pick : Base, Base -> Base
        \\    pick = |x, _| x
        \\}
        \\Nom(a) := [N(a)].{
        \\    pick : Nom(a), b -> b where [b.pick : b, Base -> Base]
        \\    pick = |_, y| y
        \\}
        \\A(p, q) : Nom(q)
        \\seed : A(Str, Base)
        \\seed = crash "s"
        \\other : Nom(Nom(Base))
        \\other = crash "o"
        \\main = seed.pick(other)
    ;
    var test_env = try TestEnv.init("Test", source);
    defer test_env.deinit();
    try test_env.assertNoErrors();
}

test "check type - dispatch - unrelated poisoned receivers never manufacture recursive dispatch" {
    // Two dispatches fail legitimately (`not_a_method` on a `List`, `gone` on
    // `Nom`), poisoning their receivers to erroneous content, while the
    // `pick` lineage itself is legal. Erroneous content compares only against
    // its own resolved var, so the poison from the unrelated failures must
    // not make any state on the legal chain repeat or embed an ancestor.
    const source =
        \\Base := [B].{
        \\    pick : Base, Base -> Base
        \\    pick = |x, _| x
        \\}
        \\Nom(a) := [N(a)].{
        \\    pick : Nom(a), b -> b where [b.pick : b, Base -> Base]
        \\    pick = |_, y| y
        \\}
        \\mystery : {} -> q
        \\mystery = |_| crash "m"
        \\weak = mystery({})
        \\lst = [weak]
        \\oops = lst.not_a_method()
        \\seed : Nom(Base)
        \\seed = crash "s"
        \\arg2val = Nom.N(lst)
        \\main = seed.pick(arg2val)
        \\oops2 = seed.gone()
    ;
    var test_env = try TestEnv.init("Test", source);
    defer test_env.deinit();
    try expectNoRecursiveDispatchReported(&test_env);
}

test "check type - dispatch - callable pumping with constant receivers reports recursive dispatch" {
    // Each `pick` requires the other type's `pick` at a callable whose last
    // argument is one `Wrap` deeper than its own, so the obligation chain
    // alternates between the two constant receivers while the required
    // callable grows without bound. No state is ever digest-equal and no
    // receiver ever grows, so only joint state embedding (receiver and
    // callable together) can stop the chain.
    const source =
        \\Wrap(a) := [W(a)]
        \\A := [MkA].{
        \\    pick : A, d, e -> {} where [d.pick : d, A, Wrap(e) -> {}]
        \\    pick = |_, _, _| {}
        \\}
        \\B := [MkB].{
        \\    pick : B, d, e -> {} where [d.pick : d, B, Wrap(e) -> {}]
        \\    pick = |_, _, _| {}
        \\}
        \\a_val = A.MkA
        \\main = a_val.pick(B.MkB, Wrap.W("x"))
    ;
    var test_env = try TestEnv.init("Test", source);
    defer test_env.deinit();
    try expectRecursiveDispatchReported(&test_env);
}

test "check type - dispatch - weak receiver grounded by a later requirement discharge stays legal" {
    // `w`'s receiver is still flex when `h`'s scheme requirement is copied;
    // only the pinned annotation at the bottom grounds it. A finite chain
    // over a weak receiver must resolve cleanly once grounding arrives.
    const source =
        \\T1 := [C1].{
        \\    step : T1 -> T2
        \\    step = |_| T2.C2
        \\}
        \\T2 := [C2]
        \\make : {} -> a where [a.step : a -> b]
        \\make = |_| crash "n"
        \\w = make({})
        \\h = |_u| w.step()
        \\use = h({})
        \\pin : T1
        \\pin = w
    ;
    var test_env = try TestEnv.init("Test", source);
    defer test_env.deinit();
    try test_env.assertNoErrors();
    try test_env.assertDefType("use", "T2");
}

// ANNOTATED DISPATCH TARGETS ALWAYS RESOLVE THROUGH THEIR PREDECLARED SCHEMES.
// Method-syntax dispatch to an annotated method must instantiate that method's
// predeclared scheme at EVERY dispatch site—including a site inside the same
// name-linked binding group whose target member has already been checked but
// whose shared group frame has not generalized yet. Linking such a site
// directly to the target's in-flight def var unifies the two members'
// annotation rigids with each other, so the annotated spelling of a group
// rejects programs its unannotated spelling accepts. The two tests below pin
// the agreement: the annotated group must infer exactly the same types as its
// unannotated twin (the control that follows).

test "check type - mutually recursive static dispatch - annotated name-linked group members instantiate predeclared schemes" {
    const source =
        \\Flip(a) := [Val(a)].{
        \\  fwd : Flip(a), U64 -> a
        \\  fwd = |Flip.Val(x), n| {
        \\    if n == 0.U64 {
        \\      x
        \\    } else if n == 1.U64 {
        \\      Flip.bwd(Flip.Val(x), 0.U64)
        \\    } else {
        \\      Flip.Val(x).bwd(n - 1.U64)
        \\    }
        \\  }
        \\  bwd : Flip(a), U64 -> a
        \\  bwd = |Flip.Val(x), n| {
        \\    if n == 0.U64 {
        \\      x
        \\    } else if n == 1.U64 {
        \\      Flip.fwd(Flip.Val(x), 0.U64)
        \\    } else {
        \\      Flip.Val(x).fwd(n - 1.U64)
        \\    }
        \\  }
        \\}
        \\use = (Flip.Val(1.U64).fwd(2.U64), Flip.Val("hi").bwd(1.U64))
    ;
    try checkTypesModuleDefs(source, &.{
        .{ .def = "Test.Flip.fwd", .expected = "Flip(a), U64 -> a" },
        .{ .def = "Test.Flip.bwd", .expected = "Flip(a), U64 -> a" },
        .{ .def = "use", .expected = "(U64, Str)" },
    });
}

test "check type - mutually recursive static dispatch - unannotated name-linked group control" {
    // Control for the test above: the identical group without annotations.
    // The type-qualified calls put `fwd` and `bwd` in one name-linked binding
    // group; the method-syntax dispatches link monomorphically inside it, and
    // the shared boundary generalizes both members together.
    const source =
        \\Flip(a) := [Val(a)].{
        \\  fwd = |Flip.Val(x), n| {
        \\    if n == 0.U64 {
        \\      x
        \\    } else if n == 1.U64 {
        \\      Flip.bwd(Flip.Val(x), 0.U64)
        \\    } else {
        \\      Flip.Val(x).bwd(n - 1.U64)
        \\    }
        \\  }
        \\  bwd = |Flip.Val(x), n| {
        \\    if n == 0.U64 {
        \\      x
        \\    } else if n == 1.U64 {
        \\      Flip.fwd(Flip.Val(x), 0.U64)
        \\    } else {
        \\      Flip.Val(x).fwd(n - 1.U64)
        \\    }
        \\  }
        \\}
        \\use = (Flip.Val(1.U64).fwd(2.U64), Flip.Val("hi").bwd(1.U64))
    ;
    try checkTypesModuleDefs(source, &.{
        .{ .def = "Test.Flip.fwd", .expected = "Flip(a), U64 -> a" },
        .{ .def = "Test.Flip.bwd", .expected = "Flip(a), U64 -> a" },
        .{ .def = "use", .expected = "(U64, Str)" },
    });
}

test "check type - mutually recursive static dispatch - annotated polymorphic recursion into checked group member" {
    // Polymorphic recursion: `deeper` dispatches `size` on `Poly(U64)`, a
    // DIFFERENT instantiation of the receiver than its own `Poly(a)`. The
    // annotations license this—each method-syntax dispatch to an annotated
    // target must instantiate the target's predeclared scheme, whether or not
    // the target sits in the same name-linked group and has already been
    // checked. (The `Poly.size`/`Poly.deeper` type-qualified calls create the
    // name-graph cycle that makes the two methods one binding group.)
    const source =
        \\Poly(a) := [Val(a)].{
        \\  size : Poly(a), U64 -> U64
        \\  size = |Poly.Val(x), n| {
        \\    if n == 0 {
        \\      0
        \\    } else {
        \\      Poly.deeper(Poly.Val(x), n)
        \\    }
        \\  }
        \\  deeper : Poly(a), U64 -> U64
        \\  deeper = |Poly.Val(x), n| {
        \\    if n == 17 {
        \\      Poly.size(Poly.Val(x), 0)
        \\    } else {
        \\      Poly.Val(n).size(n - 1)
        \\    }
        \\  }
        \\}
        \\use = Poly.Val(1.U64).size(3)
    ;
    try checkTypesModuleDefs(source, &.{
        .{ .def = "Test.Poly.size", .expected = "Poly(a), U64 -> U64" },
        .{ .def = "Test.Poly.deeper", .expected = "Poly(a), U64 -> U64" },
        .{ .def = "use", .expected = "U64" },
    });
}

test "check type - mutually recursive static dispatch - annotated polymorphic recursion at a growing type into checked group member" {
    // `deeper` dispatches `size` on `Poly((a, a))`, and `size` calls back into
    // `deeper` at the same type, so every trip around the cycle doubles the
    // receiver's payload type.
    const source =
        \\Poly(a) := [Val(a)].{
        \\  size : Poly(a), U64 -> U64
        \\  size = |Poly.Val(x), n| {
        \\    if n == 0 {
        \\      0
        \\    } else {
        \\      Poly.deeper(Poly.Val(x), n)
        \\    }
        \\  }
        \\  deeper : Poly(a), U64 -> U64
        \\  deeper = |Poly.Val(x), n| {
        \\    if n == 17 {
        \\      Poly.size(Poly.Val(x), 0)
        \\    } else {
        \\      Poly.Val((x, x)).size(n - 1)
        \\    }
        \\  }
        \\}
        \\use = Poly.Val(1.U64).size(3)
    ;
    try checkTypesModule(source, .fail, "Polymorphic Recursion");
}

test "check type - mutually recursive static dispatch - dispatch-only mutual methods at a growing type" {
    // No name-graph edge links the two methods, so each is its own binding
    // group and `bwd` dispatches to `fwd`'s finished scheme. The cycle still
    // doubles the payload type every time around.
    const source =
        \\Flip(a) := [Val(a)].{
        \\  fwd : Flip(a), U64 -> U64
        \\  fwd = |Flip.Val(x), n| if n == 0 { 0 } else { 1 + Flip.Val((x, x)).bwd(n - 1) }
        \\  bwd : Flip(a), U64 -> U64
        \\  bwd = |Flip.Val(x), n| if n == 0 { 0 } else { 1 + Flip.Val(x).fwd(n - 1) }
        \\}
    ;
    try checkTypesModule(source, .fail, "Polymorphic Recursion");
}

test "check type - static dispatch - self method at a growing type" {
    const source =
        \\Poly(a) := [Val(a)].{
        \\  size : Poly(a), U64 -> U64
        \\  size = |Poly.Val(x), n| if n == 0 { 0 } else { 1 + Poly.Val([x]).size(n - 1) }
        \\}
    ;
    try checkTypesModule(source, .fail, "Polymorphic Recursion");
}

test "check type - mutually recursive static dispatch - annotated dispatch-only mutual methods" {
    // Control: annotated mutual recursion through method syntax alone. With no
    // name-graph edge between them, each method is its own binding group, so
    // every dispatch site sees either a predeclared scheme or a generalized
    // def and instantiates it.
    const source =
        \\Flip(a) := [Val(a)].{
        \\  fwd : Flip(a), U64 -> a
        \\  fwd = |Flip.Val(x), n| {
        \\    if n == 0 {
        \\      x
        \\    } else {
        \\      Flip.Val(x).bwd(n - 1)
        \\    }
        \\  }
        \\  bwd : Flip(a), U64 -> a
        \\  bwd = |Flip.Val(x), n| {
        \\    if n == 0 {
        \\      x
        \\    } else {
        \\      Flip.Val(x).fwd(n - 1)
        \\    }
        \\  }
        \\}
        \\use = (Flip.Val(1.U64).fwd(2.U64), Flip.Val("hi").bwd(1.U64))
    ;
    try checkTypesModuleDefs(source, &.{
        .{ .def = "Test.Flip.fwd", .expected = "Flip(a), U64 -> a" },
        .{ .def = "Test.Flip.bwd", .expected = "Flip(a), U64 -> a" },
        .{ .def = "use", .expected = "(U64, Str)" },
    });
}

// DEF ORDER MUST NOT MOVE A DISPATCH DIAGNOSTIC OFF THE DISPATCH EXPRESSION.
// In this module, `weak`'s pending `combine` relation is genuinely unresolved,
// so exactly three diagnostics are correct in EITHER def order: a Polymorphic
// Value for `weak`, a Polymorphic Value for `shared`, and one Missing Method
// reported at the dispatch expression `weak.combine(shared)` itself. The
// end-of-check residual ambiguity judgment builds ONE shared reachability set
// from every function def's interface (plain walks) and scheme-requirement
// relations (walks that treat the shared receiver as an opaque boundary).
// `weak` is reachable from `g`'s interface through `shared`'s `List` var, so
// the judgment must acquit it regardless of whether `f`'s receiver-excluding
// requirement walk visited that `List` var first. A conviction instead
// replaces `weak`'s own body with a runtime error and lands the Missing
// Method on `make({})`—a definition site that has nothing wrong with it.

fn expectResidualDispatchReportShape(test_env: *TestEnv, expected_dispatch_text: []const u8) TestEnv.TestEnvError!void {
    var polymorphic_value_count: usize = 0;
    var unresolved_dispatcher_count: usize = 0;
    for (test_env.checker.problems.problems.items) |problem| {
        if (problem == .polymorphic_value) {
            polymorphic_value_count += 1;
        } else if (problem == .static_dispatch and problem.static_dispatch == .unresolved_dispatcher) {
            const data = problem.static_dispatch.unresolved_dispatcher;
            unresolved_dispatcher_count += 1;
            const source = test_env.module_env.common.source;
            const region_text = source[data.region.start.offset..data.region.end.offset];
            try testing.expectEqualStrings(expected_dispatch_text, region_text);
        } else {
            return error.TestUnexpectedResult;
        }
    }
    try testing.expectEqual(@as(usize, 2), polymorphic_value_count);
    try testing.expectEqual(@as(usize, 1), unresolved_dispatcher_count);
}

test "check type - def order independence - residual dispatch report with requirement walk first" {
    // `f` (whose scheme carries the `combine` requirement over `weak`) sits
    // ahead of `g` (whose interface reaches `weak` through `shared`), so the
    // residual judgment's excluded-receiver requirement walk visits `shared`'s
    // var before `g`'s plain interface walk does.
    const source =
        \\make : {} -> a where [a.to_str : a -> Str]
        \\make = |_| crash "no value"
        \\weak = make({})
        \\shared = [weak]
        \\f = |_u| weak.combine(shared)
        \\g = |_u| shared
    ;
    var test_env = try TestEnv.init("Test", source);
    defer test_env.deinit();
    try expectResidualDispatchReportShape(&test_env, "weak.combine(shared)");
}

test "check type - def order independence - residual dispatch report with interface walk first" {
    // Control: identical module with `g` ahead of `f`, so `g`'s plain
    // interface walk reaches `weak` before any requirement walk runs.
    const source =
        \\make : {} -> a where [a.to_str : a -> Str]
        \\make = |_| crash "no value"
        \\weak = make({})
        \\shared = [weak]
        \\g = |_u| shared
        \\f = |_u| weak.combine(shared)
    ;
    var test_env = try TestEnv.init("Test", source);
    defer test_env.deinit();
    try expectResidualDispatchReportShape(&test_env, "weak.combine(shared)");
}

// A REJECTED SPECULATIVE DEFAULT TARGET MUST NOT COMMIT TYPES. Validating the
// open literal `5` against its `Dec` specialization target unifies `Dec.plus`
// with the recorded `plus` relation; the annotation pins that relation's
// return to `Str`, so the validation fails and the target is rejected. The
// rejected attempt must leave `weakarg` exactly as it stands without it:
// still `c where [c.wobble : c -> c]`, reported as a Polymorphic Value
// alongside the one Type Mismatch. Keeping the partial unification instead
// silently retypes `weakarg` to `Dec` and swaps its Polymorphic Value report
// for a Missing Method claiming `wobble` is missing on a type the program
// never chose.

fn expectRejectedDefaultTargetProblemShape(test_env: *TestEnv) TestEnv.TestEnvError!void {
    var undetermined_type_count: usize = 0;
    var polymorphic_value_count: usize = 0;
    for (test_env.checker.problems.problems.items) |problem| {
        if (problem == .static_dispatch and problem.static_dispatch == .undetermined_type) {
            undetermined_type_count += 1;
        } else if (problem == .polymorphic_value) {
            polymorphic_value_count += 1;
        } else {
            return error.TestUnexpectedResult;
        }
    }
    try testing.expectEqual(@as(usize, 1), undetermined_type_count);
    try testing.expectEqual(@as(usize, 1), polymorphic_value_count);
}

test "check type - rejected default target leaves merged weak argument polymorphic" {
    const source =
        \\poly : {} -> c where [c.wobble : c -> c]
        \\poly = |_| crash "n"
        \\helper : c, d -> d where [c.wobble : c -> c]
        \\helper = |_x, y| y
        \\weakarg = poly({})
        \\linked = helper(weakarg, 0)
        \\r : Str
        \\r = (5).plus(weakarg)
    ;
    var test_env = try TestEnv.init("Test", source);
    defer test_env.deinit();
    try test_env.assertDefTypeOptions("weakarg", "c where [c.wobble : c -> c]", .{ .allow_type_errors = true });
    try expectRejectedDefaultTargetProblemShape(&test_env);
}

// The same discipline applies to quote literals: `("t")` defaults to Str
// without candidate probing, so `Str.concat` is the first real test of the
// recorded `concat` relation. The annotation pins that relation's return to
// `Dec`, the validation fails, and the failed unify must not keep the partial
// merge that retyped `weakarg` to `Str` on the way to the mismatch.

test "check type - rejected quote default target leaves merged weak argument polymorphic" {
    const source =
        \\poly : {} -> c where [c.wobble : c -> c]
        \\poly = |_| crash "n"
        \\helper : c, d -> d where [c.wobble : c -> c]
        \\helper = |_x, y| y
        \\weakarg = poly({})
        \\linked = helper(weakarg, 0)
        \\r : Dec
        \\r = ("t").concat(weakarg)
    ;
    var test_env = try TestEnv.init("Test", source);
    defer test_env.deinit();
    try test_env.assertDefTypeOptions("weakarg", "c where [c.wobble : c -> c]", .{ .allow_type_errors = true });
    try expectRejectedDefaultTargetProblemShape(&test_env);
}

test "check type - rejected default target leaves unreached weak argument polymorphic" {
    // Control: the same module except the failing `plus` argument is
    // `[weakarg]`, whose `List` shape already conflicts with `Dec`, so the
    // rejected validation never unifies through to `weakarg`. The receiver
    // keeps its polymorphic where-constrained type and both diagnostics land:
    // this is the exact outcome the test above requires when the argument IS
    // reached.
    const source =
        \\poly : {} -> c where [c.wobble : c -> c]
        \\poly = |_| crash "n"
        \\helper : c, d -> d where [c.wobble : c -> c]
        \\helper = |_x, y| y
        \\weakarg = poly({})
        \\linked = helper(weakarg, 0)
        \\r : Str
        \\r = (5).plus([weakarg])
    ;
    var test_env = try TestEnv.init("Test", source);
    defer test_env.deinit();
    try test_env.assertDefTypeOptions("weakarg", "c where [c.wobble : c -> c]", .{ .allow_type_errors = true });
    try expectRejectedDefaultTargetProblemShape(&test_env);
}

// CAP-FREE GENERATIONAL DISCHARGE. Each helper `h<i>` owns an explicit scheme
// requirement over the module-level weak value `w<i>`, and each use
// `w<i+1> = h<i>({})` mints a pending requirement copy whose receiver is
// still flex. Grounding cascades one hop per instantiated-dispatch fixpoint
// round: discharging hop `i` is what grounds hop `i+1`'s receiver, which then
// takes its single deferred-queue transition through the pending index in the
// NEXT round. With 70 hops through 70 DISTINCT nominal schemes, the fixpoint
// must run ~70 generations to quiescence and the module must check cleanly—
// dispatch termination is structural, with no round budget to exhaust.

test "check type - dispatch - cap-free generational discharge across pending scheme requirements" {
    const allocator = testing.allocator;
    const hops = 70;

    var source_builder: std.ArrayList(u8) = .empty;
    defer source_builder.deinit(allocator);

    for (1..hops + 2) |i| {
        if (i < hops + 1) {
            const piece = try std.fmt.allocPrint(allocator,
                \\T{d} := [C{d}].{{
                \\    step : T{d} -> T{d}
                \\    step = |_| T{d}.C{d}
                \\}}
                \\
            , .{ i, i, i, i + 1, i + 1, i + 1 });
            defer allocator.free(piece);
            try source_builder.appendSlice(allocator, piece);
        } else {
            const piece = try std.fmt.allocPrint(allocator,
                \\T{d} := [C{d}]
                \\
            , .{ i, i });
            defer allocator.free(piece);
            try source_builder.appendSlice(allocator, piece);
        }
    }
    try source_builder.appendSlice(allocator,
        \\make : {} -> a where [a.step : a -> b]
        \\make = |_| crash "seed"
        \\w1 = make({})
        \\
    );
    for (1..hops + 1) |i| {
        const piece = try std.fmt.allocPrint(allocator,
            \\h{d} = |_u| w{d}.step()
            \\w{d} = h{d}({{}})
            \\
        , .{ i, i, i + 1, i });
        defer allocator.free(piece);
        try source_builder.appendSlice(allocator, piece);
    }
    const tail = try std.fmt.allocPrint(allocator,
        \\pin : T1
        \\pin = w1
        \\final : T{d}
        \\final = w{d}
        \\
    , .{ hops + 1, hops + 1 });
    defer allocator.free(tail);
    try source_builder.appendSlice(allocator, tail);

    var test_env = try TestEnv.init("Test", source_builder.items);
    defer test_env.deinit();
    try test_env.assertNoErrors();
    // A hop in the middle of the chain proves the cascade really ran: `w35`
    // starts flex and only `h34`'s discharged requirement can ground it.
    try test_env.assertDefType("w35", "T35");
    try test_env.assertDefType("final", "T71");

    // Every hop must have traveled the pending-requirement route: one
    // explicit scheme-requirement copy per use of an `h<i>` helper.
    var scheme_requirement_dispatchers: usize = 0;
    for (test_env.checker.instantiation_dispatchers.items) |dispatcher| {
        if (dispatcher.source == .scheme_requirement) scheme_requirement_dispatchers += 1;
    }
    try testing.expect(scheme_requirement_dispatchers >= hops);
}

// A LITERAL WAITS FOR THE LITERALS WHOSE METHODS REACH IT. A literal defaults
// only once no other open literal's method signatures reach it, so the methods
// those literals' defaults select type it first.

test "check type - a number literal takes the type a defaulted number's method chain gives it" {
    // `5` and `1.5` default to Dec, `to_str` gives Str, and `count_utf8_bytes`
    // gives U64. The `1` and the `0` are the other operand of an operator on
    // that U64, so they are U64 too, not Dec.
    const source =
        \\c = 5.to_str().count_utf8_bytes() + 1
        \\b = 1.5.to_str().count_utf8_bytes() > 0
    ;
    var test_env = try TestEnv.init("Test", source);
    defer test_env.deinit();
    try test_env.assertNoErrors();
    try test_env.assertDefType("c", "U64");
    try test_env.assertDefType("b", "Bool");
}

test "check type - a number literal takes the type an interpolated string's method chain gives it" {
    // The interpolated strings default to Str. `repeat` takes a U64, and
    // `count_utf8_bytes` returns one, so the `3` and the `0` are U64.
    const source =
        \\x = "w"
        \\s = "a${x}b".repeat(3)
        \\f = |a| {
        \\    i = "x${a}"
        \\    i.count_utf8_bytes() > 0
        \\}
    ;
    var test_env = try TestEnv.init("Test", source);
    defer test_env.deinit();
    try test_env.assertNoErrors();
    try test_env.assertDefType("s", "Str");
}

test "check type - a number literal a method chain types rejects a value that type cannot hold" {
    // The `1.5` is the other operand of `+` on the U64 `count_utf8_bytes`
    // returns. It is that U64 rather than a Dec, so its fraction is an error.
    const source =
        \\c = 5.to_str().count_utf8_bytes() + 1.5
    ;
    var test_env = try TestEnv.init("Test", source);
    defer test_env.deinit();
    try testing.expect(try test_env.typeProblemCount() >= 1);
}

test "check type - literals whose methods reach each other default together" {
    // `x`'s `plus` names `y` and `y`'s names `x`, so neither waits for the
    // other and both default to Dec in the same round.
    const source =
        \\x = 1
        \\y = 2
        \\a = x + y
        \\b = y + x
    ;
    var test_env = try TestEnv.init("Test", source);
    defer test_env.deinit();
    try test_env.assertNoErrors();
    try test_env.assertDefType("x", "Dec");
    try test_env.assertDefType("y", "Dec");
    try test_env.assertDefType("a", "Dec");
    try test_env.assertDefType("b", "Dec");
}

test "check type - literals defaulted together report only the one whose default is rejected" {
    // The string literal "az", whose concat obligation Str satisfies, and the
    // number literal 5, whose plus relation is return-pinned to Str so Dec
    // rejects it, reach each other through the concat return var and default
    // in the same round. Only the number literal's default is rejected: the
    // string literal's concat dispatch discharges normally against Str.
    const source =
        \\poly : {} -> a
        \\poly = |_| crash "n"
        \\weakarg = poly({})
        \\r : Str
        \\r = (5).plus("az".concat(weakarg))
    ;
    var test_env = try TestEnv.init("Test", source);
    defer test_env.deinit();
    // Only the rejected number literal is reported: its type was never
    // determined, so it is reported as undetermined rather than as a mismatch
    // against the default it was given.
    var mismatch_count: usize = 0;
    var undetermined_type_count: usize = 0;
    for (test_env.checker.problems.problems.items) |problem| {
        if (problem == .type_mismatch) mismatch_count += 1;
        if (problem == .static_dispatch and problem.static_dispatch == .undetermined_type) undetermined_type_count += 1;
    }
    try testing.expectEqual(@as(usize, 0), mismatch_count);
    try testing.expectEqual(@as(usize, 1), undetermined_type_count);
}

// PENDING-DISPATCH OWNERSHIP IS BY GROUP IDENTITY. A value-def group checked
// inside another definition's generalization boundary shares that boundary's
// rank (a value def generalizes nothing, so no fresh rank frame separates
// them), and its end-of-def dispatch drain re-sees the enclosing frame's
// waiting obligation. The obligation is stamped with the group that created
// it, so the nested value-def frame leaves it waiting instead of recording
// the target as its own pending work; the enclosing boundary then checks the
// target's topological prefix itself. The target method here carries its own
// module-receiver relation, so misattributed resolution would surface as an
// instantiation-sourced candidate or a diverging type.

test "check type - nested value-def boundary leaves enclosing pending-dispatch obligation with its owner" {
    var test_env = try TestEnv.init("Test",
        \\weak = "a,b,c"
        \\user = |_x| Thing.Val("z").tag()
        \\mid = "x".split_on(",")
        \\Thing := [Val(Str)].{
        \\  tag = |Thing.Val(s)| {
        \\    parts = weak.split_on(",")
        \\    _ = parts.get(0)
        \\    s
        \\  }
        \\}
        \\first = user({})
        \\second = user({})
    );
    defer test_env.deinit();
    try test_env.assertNoErrors();
    try test_env.assertDefType("weak", "Str");
    try test_env.assertDefType("mid", "List(Str)");
    try test_env.assertDefType("first", "Str");
    try test_env.assertDefType("second", "Str");
}

test "check type - cascaded value-def group checks keep pending dispatch obligations with their owners" {
    // Two value defs sit between `user` and its dispatch target's group, each
    // with its own dispatch work: `mid1` targets an unchecked unannotated
    // method itself, `mid2` dispatches on a checked receiver. Every obligation
    // must resolve at the boundary of the group that created it.
    var test_env = try TestEnv.init("Test",
        \\n = "a"
        \\user = |_x| Widget.Val("z").size()
        \\mid1 = Gadget.Val("g").poke()
        \\mid2 = n.split_on(",")
        \\Gadget := [Val(Str)].{
        \\  poke = |Gadget.Val(s)| s
        \\}
        \\Widget := [Val(Str)].{
        \\  size = |Widget.Val(s)| s.count_utf8_bytes()
        \\}
        \\out = user({})
    );
    defer test_env.deinit();
    try test_env.assertNoErrors();
    try test_env.assertDefType("user", "_arg -> U64");
    try test_env.assertDefType("mid1", "Str");
    try test_env.assertDefType("mid2", "List(Str)");
    try test_env.assertDefType("out", "U64");
}

// SELF-DISPATCH AND THE DERIVATION GRAPH. A method body that dispatches its
// own method again is type-legal when the state never grows; the derivation
// graph must absorb the re-attached relation without recording a self-edge,
// and the lineage detectors' exact-repeat rule—not the self-edge guard—must
// reject the case where satisfying the dispatch re-enters itself.

test "check type - self-recursive where-clause dispatch is rejected as recursive dispatch" {
    var test_env = try TestEnv.init("Test",
        \\apply = |x| x.step()
        \\Counter := [Val(I64)].{
        \\  step = |c| apply(c)
        \\}
        \\use1 = apply(Counter.Val(1))
    );
    defer test_env.deinit();
    try test_env.assertOneTypeError("Recursive Dispatch");
}

test "check type - dispatch - a chain accumulating constraints on a shared variable closes" {
    // Each hop copies `n + 1`'s `plus` onto the same `n`. Those copies are
    // separate relations, so the state repeats with `n` still unresolved.
    var test_env = try TestEnv.init("Test",
        \\Expr := [Leaf(U64), Next(Expr)].{
        \\    count = |e, n| match e {
        \\        Leaf(_) => n + 1
        \\        Next(inner) => inner.count(n)
        \\    }
        \\}
        \\
        \\main : U64
        \\main = Expr.Next(Expr.Leaf(3)).count(2)
    );
    defer test_env.deinit();
    try test_env.assertNoErrors();
}

test "check type - dispatch - a repeated state over its ancestor's variables closes before they resolve" {
    var test_env = try TestEnv.init("Test",
        \\Expr := [Leaf(U64), Next(Expr)].{
        \\    keep = |e, n| match e {
        \\        Leaf(_) => n
        \\        Next(inner) => inner.keep(n)
        \\    }
        \\}
        \\
        \\main = Expr.Next(Expr.Leaf(3)).keep(2)
    );
    defer test_env.deinit();
    try test_env.assertNoErrors();
}

test "check type - dispatch - a repeated state over a quantified variable closes" {
    var test_env = try TestEnv.init("Test",
        \\Expr := [Leaf(U64), Next(Expr)].{
        \\    keep = |e, n| match e {
        \\        Leaf(_) => n
        \\        Next(inner) => inner.keep(n)
        \\    }
        \\}
        \\
        \\generic = |x| Expr.Next(Expr.Leaf(3)).keep(x)
        \\
        \\a : U64
        \\a = generic(1)
        \\
        \\b : Str
        \\b = generic("b")
    );
    defer test_env.deinit();
    try test_env.assertNoErrors();
}

test "check type - dispatch - mutually recursive methods accumulating constraints close" {
    var test_env = try TestEnv.init("Test",
        \\Expr := [Leaf(U64), Next(Expr)].{
        \\    even = |e, n| match e {
        \\        Leaf(_) => n + 1
        \\        Next(inner) => inner.odd(n)
        \\    }
        \\    odd = |e, n| match e {
        \\        Leaf(_) => n + 2
        \\        Next(inner) => inner.even(n)
        \\    }
        \\}
        \\
        \\main : U64
        \\main = Expr.Next(Expr.Leaf(3)).even(2)
    );
    defer test_env.deinit();
    try test_env.assertNoErrors();
}

test "check type - dispatch - a state repeating only up to renaming waits for its variables" {
    // Each hop's argument is a fresh result variable, which `step`'s own
    // relation fixes once the call's argument is known. `m` also grows `n`'s
    // constraints, so the state differs only by what the key leaves out.
    var test_env = try TestEnv.init("Test",
        \\Wrap := [W(U64)].{
        \\    step = |w| w
        \\}
        \\
        \\Expr := [Leaf(U64), Next(Expr)].{
        \\    count = |e, n, m| match e {
        \\        Leaf(_) => n + 1
        \\        Next(inner) => inner.count(n, m.step())
        \\    }
        \\}
        \\
        \\main : U64
        \\main = Expr.Next(Expr.Leaf(3)).count(2, Wrap.W(1))
    );
    defer test_env.deinit();
    try test_env.assertNoErrors();
}

test "check type - dispatch - a state that grows every hop is still rejected" {
    var test_env = try TestEnv.init("Test",
        \\Expr := [Leaf(U64), Next(Expr)].{
        \\    pump = |e, n| match e {
        \\        Leaf(_) => 0.U64
        \\        Next(inner) => inner.pump(Box.box(n))
        \\    }
        \\}
        \\
        \\main = Expr.Next(Expr.Leaf(3)).pump(1.U64)
    );
    defer test_env.deinit();
    try test_env.assertOneTypeError("Recursive Dispatch");
}

test "check type - self-dispatch method over module receiver closes as recursion" {
    // The receiver is a module-level numeral pinned to `N` by annotation, and
    // the unannotated method re-dispatches the same method on it: satisfying
    // the dispatch re-enters the same binding with the same state, which
    // closes as a recursive call. The method never returns, so its result is
    // quantified, as `loop = |x| loop(x)`'s is. No self-edge ever enters the
    // derivation graph on the way there.
    var test_env = try TestEnv.init("Test",
        \\n = 3
        \\N := [Val(I64)].{
        \\  from_numeral : Numeral -> Try(N, [InvalidNumeral(Str)])
        \\  from_numeral = |_numeral| Ok(N.Val(0))
        \\  poke = |_x| n.poke()
        \\}
        \\pin : N
        \\pin = n
        \\main = N.Val(7).poke()
    );
    defer test_env.deinit();
    try test_env.assertNoErrors();
}

// Instantiation depth pin for the explicit-worklist graph copier
// (src/types/instantiate.zig). Aliases materialize their backing structure
// inline, so chaining alias declarations grows a spine of unique type-store
// nodes multiplicatively: each declaration wraps the previous alias in
// `layers` more `List` levels while keeping its own source nesting (and the
// annotation-evaluation recursion it drives) at `layers`. Evaluating `deep`'s
// annotation then instantiates the final alias's template in ONE copy whose
// depth is at least layers * decls = 9216 unique nodes—deeper than any native
// stack budget for a recursive copier. The copier runs on a heap worklist, so
// this program must check cleanly; a native-stack or depth-bounded copier
// fails this test by crashing or by reporting a phantom infinite-recursion
// error.
test "instantiation - alias-chain spine deeper than any native-stack budget checks cleanly" {
    const allocator = testing.allocator;
    const decls = 9;
    const layers = 1024;

    var source = std.ArrayList(u8).empty;
    defer source.deinit(allocator);
    try source.appendSlice(allocator, "A0(a) : List(a)\n");
    for (1..decls + 1) |k| {
        try source.print(allocator, "A{d}(a) : ", .{k});
        for (0..layers) |_| try source.appendSlice(allocator, "List(");
        try source.print(allocator, "A{d}(a)", .{k - 1});
        for (0..layers) |_| try source.appendSlice(allocator, ")");
        try source.appendSlice(allocator, "\n");
    }
    try source.print(allocator,
        \\
        \\deep : A{d}({{}}) -> {{}}
        \\deep = |_| {{}}
        \\
        \\go : {{}}
        \\go = deep([])
        \\
    , .{decls});

    var test_env = try TestEnv.init("Test", source.items);
    defer test_env.deinit();
    try test_env.assertNoErrors();
}

// Reachability pin for the canonical-key digest walk
// (src/check/canonical_type_keys.zig). Every new dispatch edge digests its
// receiver and its callable, so the digest sees whatever type the receiver
// carries—here an alias-chain spine thousands of nodes deep, materialized
// inline as the nominal receiver's argument. A digest walk that descends on
// the native stack fails this program by crashing rather than by resolving
// the method.
test "check type - dispatch on a deeply nested receiver digests its state key" {
    const allocator = testing.allocator;
    const decls = 3;
    const layers = 1024;

    var source = std.ArrayList(u8).empty;
    defer source.deinit(allocator);
    try source.appendSlice(allocator, "A0(a) : List(a)\n");
    for (1..decls + 1) |k| {
        try source.print(allocator, "A{d}(a) : ", .{k});
        for (0..layers) |_| try source.appendSlice(allocator, "List(");
        try source.print(allocator, "A{d}(a)", .{k - 1});
        for (0..layers) |_| try source.appendSlice(allocator, ")");
        try source.appendSlice(allocator, "\n");
    }
    try source.print(allocator,
        \\
        \\Wrap(a) := [W(a)].{{
        \\  unwrap = |w| w
        \\}}
        \\
        \\deep : Wrap(A{d}({{}})) -> Wrap(A{d}({{}}))
        \\deep = |w| w.unwrap()
        \\
    , .{ decls, decls });

    var test_env = try TestEnv.init("Test", source.items);
    defer test_env.deinit();
    try test_env.assertNoErrors();
}

// Reachability pin for the cross-module graph copy
// (src/check/copy_import.zig). Importing a value pulls its whole type into the
// importing module's store, so the copy sees an alias-chain spine thousands of
// nodes deep. A copy that descends on the native stack fails this program by
// crashing rather than by checking the import.
test "check type - importing a deeply nested value copies its type across modules" {
    const allocator = testing.allocator;
    const decls = 3;
    const layers = 1024;

    var source_a = std.ArrayList(u8).empty;
    defer source_a.deinit(allocator);
    try source_a.appendSlice(allocator, "T0(a) : List(a)\n");
    for (1..decls + 1) |k| {
        try source_a.print(allocator, "T{d}(a) : ", .{k});
        for (0..layers) |_| try source_a.appendSlice(allocator, "List(");
        try source_a.print(allocator, "T{d}(a)", .{k - 1});
        for (0..layers) |_| try source_a.appendSlice(allocator, ")");
        try source_a.appendSlice(allocator, "\n");
    }
    try source_a.print(allocator,
        \\
        \\A := [A].{{
        \\  deep : T{d}({{}})
        \\  deep = []
        \\}}
        \\
    , .{decls});

    var env_a = try TestEnv.init("A", source_a.items);
    defer env_a.deinit();
    try env_a.assertNoErrors();

    var env_b = try TestEnv.initWithImport("B", "import A\n\nuse = A.deep\n", "A", &env_a);
    defer env_b.deinit();
    try env_b.assertNoErrors();
}

// Reachability pin for rank adjustment (src/types/generalize.zig). Rank
// adjustment descends record fields and extensions, so a deeply nested record
// annotation drives it as deep as the annotation nests. A walk that descends
// on the native stack fails this program by crashing rather than by
// generalizing the definition.
test "check type - generalizing a deeply nested record annotation adjusts every rank" {
    const allocator = testing.allocator;
    const decls = 1;
    const layers = 1200;

    var source = std.ArrayList(u8).empty;
    defer source.deinit(allocator);
    try source.appendSlice(allocator, "R0(a) : { f : a }\n");
    for (1..decls + 1) |k| {
        try source.print(allocator, "R{d}(a) : ", .{k});
        for (0..layers) |_| try source.appendSlice(allocator, "{ f : ");
        try source.print(allocator, "R{d}(a)", .{k - 1});
        for (0..layers) |_| try source.appendSlice(allocator, " }");
        try source.appendSlice(allocator, "\n");
    }
    try source.print(allocator,
        \\
        \\deep : R{d}({{}}) -> {{}}
        \\deep = |_| {{}}
        \\
    , .{decls});

    var test_env = try TestEnv.init("Test", source.items);
    defer test_env.deinit();
    try test_env.assertNoErrors();
}

// Depth pin for alias row validation (`validateAliasRowsHelp` and the row
// frames in src/check/Check.zig). Record payloads re-enter the walk per field,
// so a record-shaped alias chain drives it as deep as instantiation goes:
// layers * decls = 9216 nested rows, past the depth bound the checker used to
// carry. Validation runs on a heap worklist covering both the constructor
// spine and the rows, so this program must check cleanly; a walk that exits
// through a natively recursive row validator fails it by crashing.
test "check type - record alias-chain rows validate deeper than the old depth bound" {
    const allocator = testing.allocator;
    const decls = 9;
    const layers = 1024;

    var source = std.ArrayList(u8).empty;
    defer source.deinit(allocator);
    try source.appendSlice(allocator, "R0(a) : { f : a }\n");
    for (1..decls + 1) |k| {
        try source.print(allocator, "R{d}(a) : ", .{k});
        for (0..layers) |_| try source.appendSlice(allocator, "{ f : ");
        try source.print(allocator, "R{d}(a)", .{k - 1});
        for (0..layers) |_| try source.appendSlice(allocator, " }");
        try source.appendSlice(allocator, "\n");
    }
    try source.print(allocator,
        \\
        \\deep : R{d}({{}}) -> {{}}
        \\deep = |_| {{}}
        \\
    , .{decls});

    var test_env = try TestEnv.init("Test", source.items);
    defer test_env.deinit();
    try test_env.assertNoErrors();
}

// Scope pin for alias row duplicate-name checking. A row's duplicate set is
// its own head fields plus its extension chain; the rows reachable through a
// field's TYPE are separate rows and share no names with it. Here `Outer`
// declares `value` after a field whose type reaches `Inner`, which declares
// `value` too, and the tag union repeats the shape with `Same`—both are
// legal. A checker that lets a nested row's names outlive it reports a
// duplicate field, poisons the declaration, and cascades that erroneous type
// into every annotation naming it.
test "check type - a nested row's field names do not collide with the row containing it" {
    const source =
        \\Inner : { name : Str, value : U64 }
        \\Outer : { bindings : List(Inner), value : Str }
        \\InnerTags : [Same, Other(Str)]
        \\OuterTags : [Wrapped(InnerTags), Same]
        \\
        \\use_record : Outer -> Str
        \\use_record = |outer| outer.value
        \\
        \\use_tags : OuterTags -> OuterTags
        \\use_tags = |tags| tags
    ;
    var test_env = try TestEnv.init("Test", source);
    defer test_env.deinit();
    try test_env.assertNoErrors();
}

// Reachability pin for the type renderer (src/types/TypeWriter.zig). The error
// snapshotter renders one string per node it snapshots and `report.zig`
// renders a type for every diagnostic it formats, so a diagnostic about a
// deeply nested type drives the renderer as deep as the type nests. A record
// annotation is the shape that reaches it: an alias renders as its name, so
// only a structural type carries its whole depth into the rendered message.
// The nesting here is what the stages ahead of checking accept—a 5,000-layer
// annotation crashes before checking ever runs—so the renderer's own depth is
// pinned by the unit tests beside it, and this program pins that the whole
// report path, snapshot through render, runs on a type this deep.
test "check type - a deeply nested record annotation reports its mismatch" {
    const allocator = testing.allocator;
    const layers = 1200;

    var source = std.ArrayList(u8).empty;
    defer source.deinit(allocator);
    try source.appendSlice(allocator, "deep : ");
    for (0..layers) |_| try source.appendSlice(allocator, "{ f : ");
    try source.appendSlice(allocator, "{}");
    for (0..layers) |_| try source.appendSlice(allocator, " }");
    try source.appendSlice(allocator, "\ndeep = {}\n");

    var test_env = try TestEnv.init("Test", source.items);
    defer test_env.deinit();
    try test_env.assertOneTypeError("Type Mismatch");
}

test "check type - repeated tag conflict found while generalizing is reported at the value" {
    // The conflict is found while keying `use`'s generalized scheme, before
    // the settled row walk runs, and is still located at `use`.
    const source =
        \\step : U64 -> Try(U64, [StepFailed])
        \\step = |n| if n > 3 { Err(StepFailed) } else { Ok(n) }
        \\
        \\describe : U64 -> Try(U64, [StepFailed(Str)])
        \\describe = |n| if n > 3 { Err(StepFailed("too big")) } else { Ok(n) }
        \\
        \\apply = |f, n| {
        \\    _ = step(n)?
        \\    f(n + 1)
        \\}
        \\
        \\use = |n| apply(describe, n)
    ;
    var test_env = try TestEnv.init("Test", source);
    defer test_env.deinit();
    try test_env.assertOneTypeErrorHighlightsWithin("Conflicting Tag", .{
        .line = 12,
        .start_column = 1,
        .end_column = 4,
    });
}

test "check type - repeated tag conflict found while generalizing a local binding is reported at it" {
    const source =
        \\step : U64 -> Try(U64, [StepFailed])
        \\step = |n| if n > 3 { Err(StepFailed) } else { Ok(n) }
        \\
        \\describe : U64 -> Try(U64, [StepFailed(Str)])
        \\describe = |n| if n > 3 { Err(StepFailed("too big")) } else { Ok(n) }
        \\
        \\apply = |f, n| {
        \\    _ = step(n)?
        \\    f(n + 1)
        \\}
        \\
        \\use = |n| {
        \\    run = |m| apply(describe, m)
        \\    run(n)
        \\}
    ;
    var test_env = try TestEnv.init("Test", source);
    defer test_env.deinit();
    try test_env.assertOneTypeErrorHighlightsWithin("Conflicting Tag", .{
        .line = 13,
        .start_column = 5,
        .end_column = 8,
    });
}

test "check type - repeated tag conflict found while generalizing a recursive group is reported at its member" {
    const source =
        \\step : U64 -> Try(U64, [StepFailed])
        \\step = |n| if n > 3 { Err(StepFailed) } else { Ok(n) }
        \\
        \\describe : U64 -> Try(U64, [StepFailed(Str)])
        \\describe = |n| if n > 3 { Err(StepFailed("too big")) } else { Ok(n) }
        \\
        \\apply = |f, n| {
        \\    _ = step(n)?
        \\    f(n + 1)
        \\}
        \\
        \\use = |n| if n == 0 { apply(describe, n) } else { again(n - 1) }
        \\again = |n| use(n)
    ;
    var test_env = try TestEnv.init("Test", source);
    defer test_env.deinit();
    try test_env.assertOneTypeErrorHighlightsWithin("Conflicting Tag", .{
        .line = 12,
        .start_column = 1,
        .end_column = 4,
    });
}

test "check type - repeated tag conflict found while resolving a method dispatch is reported at the dispatch" {
    const source =
        \\step : U64 -> Try(U64, [StepFailed])
        \\step = |n| if n > 3 { Err(StepFailed) } else { Ok(n) }
        \\
        \\describe : U64 -> Try(U64, [StepFailed(Str)])
        \\describe = |n| if n > 3 { Err(StepFailed("too big")) } else { Ok(n) }
        \\
        \\apply = |f, n| {
        \\    _ = step(n)?
        \\    f(n + 1)
        \\}
        \\
        \\use = |n| apply(describe, n).map_err(|e| e)
    ;
    var test_env = try TestEnv.init("Test", source);
    defer test_env.deinit();
    try test_env.assertOneTypeErrorHighlightsWithin("Conflicting Tag", .{
        .line = 12,
        .start_column = 11,
        .end_column = 44,
    });
}

test "check type - polarity - imported hidden alias rows match direct graphs" {
    const source_lib =
        \\module [Result, Pair, Producer, Deep]
        \\Result(a) : Try(a, [Failure])
        \\Pair : ((Str -> [E]), (Str -> [E]))
        \\Producer(a) : Str -> a
        \\A0(a) : Producer(a)
        \\A1(a) : A0(a)
        \\A2(a) : A1(a)
        \\A3(a) : A2(a)
        \\A4(a) : A3(a)
        \\A5(a) : A4(a)
        \\A6(a) : A5(a)
        \\A7(a) : A6(a)
        \\A8(a) : A7(a)
        \\A9(a) : A8(a)
        \\Deep(a) : A9(a)
    ;
    var lib = try TestEnv.init("PolarityLib", source_lib);
    defer lib.deinit();
    const Case = struct { alias: []const u8, direct: []const u8 };
    for ([_]Case{
        .{ .alias = "PolarityLib.Result(Str)", .direct = "Try(Str, [Failure])" },
        .{ .alias = "PolarityLib.Pair", .direct = "((Str -> [E]), (Str -> [E]))" },
        .{ .alias = "PolarityLib.Deep([E])", .direct = "(Str -> [E])" },
        .{ .alias = "PolarityLib.Producer([E])", .direct = "(Str -> [E])" },
    }) |case| {
        const source = try std.fmt.allocPrint(testing.allocator, "import PolarityLib\ndirect : {s} -> Str\ndirect = |_| \"ok\"\naliased : {s} -> Str\naliased = |_| \"ok\"\n", .{ case.direct, case.alias });
        defer testing.allocator.free(source);
        var env = try TestEnv.initWithImport("PolarityMain", source, "PolarityLib", &lib);
        defer env.deinit();
        try env.assertNoErrors();
        var direct: PolarityTestGraph = .{};
        defer direct.deinit();
        var aliased: PolarityTestGraph = .{};
        defer aliased.deinit();
        try direct.collectDef(&env, "direct");
        try aliased.collectDef(&env, "aliased");
        try testing.expectEqualSlices(u64, direct.nodes.items, aliased.nodes.items);
        try testing.expectEqualSlices(bool, direct.open.items, aliased.open.items);
        if (aliased.row_extensions.items.len == 2) {
            try testing.expect(aliased.row_extensions.items[0] != aliased.row_extensions.items[1]);
        }
    }
}

test "check type - polarity - nominal declarations close direct and alias rows" {
    const source =
        \\Rows : [E]
        \\Function : Str -> Rows
        \\Direct := [E]
        \\Aliased := Rows
        \\DirectFunction := Str -> [E]
        \\AliasedFunction := Function
    ;
    var env = try TestEnv.init("NominalPolarity", source);
    defer env.deinit();
    try env.assertNoErrors();
    var count: usize = 0;
    for (env.module_env.store.sliceStatements(env.module_env.all_statements)) |statement| {
        if (env.module_env.store.getStatement(statement) != .s_nominal_decl) continue;
        const index = env.module_env.types.lookupNominalDeclByKey(env.module_env.selfModuleIdentity(), @backingInt(statement)).?;
        var graph: PolarityTestGraph = .{};
        defer graph.deinit();
        try graph.collect(&env.module_env.types, env.module_env.types.getNominalDecl(index).backing);
        try testing.expectEqualSlices(bool, &.{false}, graph.open.items);
        count += 1;
    }
    try testing.expectEqual(@as(usize, 4), count);
}

test "check type - declaration body - bare parameterized alias has too few args" {
    var env = try TestEnv.init("BareAliasInNominal",
        \\Pair(a) : (a, a)
        \\
        \\Thing :: { p : Pair }
    );
    defer env.deinit();
    try env.assertOneTypeError("Too Few Args");
    try env.assertNominalDeclValidity("Thing", false);
}

test "check type - declaration body - bare parameterized nominal has too few args" {
    var env = try TestEnv.init("BareNominalInNominal",
        \\Box2(a) :: { v : a }
        \\
        \\Thing :: [T(Box2)]
    );
    defer env.deinit();
    try env.assertOneTypeError("Too Few Args");
    try env.assertNominalDeclValidity("Thing", false);
}

test "check type - declaration body - bare parameterized alias inside an alias application has too few args" {
    var env = try TestEnv.init("BareAliasInAlias",
        \\Pair(a) : (a, a)
        \\
        \\Pairs : List(Pair)
    );
    defer env.deinit();
    try env.assertOneTypeError("Too Few Args");
}

test "check type - declaration body - bare re-export of a parameterized type has too few args" {
    var env = try TestEnv.init("BareReexportInNominal",
        \\Pair(a) : (a, a)
        \\
        \\LocalPair : Pair
        \\
        \\Thing :: { p : LocalPair }
    );
    defer env.deinit();
    try env.assertOneTypeError("Too Few Args");
    try env.assertNominalDeclValidity("Thing", false);
}

test "check type - declaration body - bare imported parameterized alias has too few args" {
    var lib = try TestEnv.init("BareLib",
        \\BareLib := [].{ Pair(a) : (a, a) }
    );
    defer lib.deinit();
    try lib.assertNoErrors();
    var env = try TestEnv.initWithImport("BareMain",
        \\import BareLib
        \\
        \\Thing :: { p : BareLib.Pair }
    , "BareLib", &lib);
    defer env.deinit();
    try env.assertOneTypeError("Too Few Args");
    try env.assertNominalDeclValidity("Thing", false);
}

test "check type - declaration body - an alias may re-export a parameterized type" {
    var env = try TestEnv.init("Reexport",
        \\Pair(a) : (a, a)
        \\
        \\LocalPair : Pair
        \\ParenPair : (Pair)
        \\Applied : Pair(U8)
        \\
        \\Thing :: { p : Applied }
        \\
        \\x : Pair
        \\x = (1, 2)
    );
    defer env.deinit();
    try env.assertNoErrors();
    try env.assertNominalDeclValidity("Thing", true);
}

test "check type - polarity - wrapped shared hidden row joins all occurrences" {
    for ([_][]const u8{ "((Str -> a), a)", "(a, (Str -> a))" }) |body| {
        for ([_]bool{ false, true }) |output| {
            const annotation = if (output) "Str -> Wrapped" else "Wrapped -> Str";
            const source = try std.fmt.allocPrint(testing.allocator, "Mixed(a) : {s}\nWrapped : Mixed([E])\nvalue : {s}\nvalue = |_| crash \"unused\"\n", .{ body, annotation });
            defer testing.allocator.free(source);
            var env = try TestEnv.init("WrappedSharedPolarity", source);
            defer env.deinit();
            try env.assertNoErrors();
            var graph: PolarityTestGraph = .{};
            defer graph.deinit();
            try graph.collectDef(&env, "value");
            try testing.expectEqualSlices(bool, &.{ output, output }, graph.open.items);
            try testing.expectEqual(graph.row_extensions.items[0], graph.row_extensions.items[1]);
        }
    }
}

test "check type - polarity - phantom alias actual retains source argument policy" {
    const source =
        \\Phantom(a) : {}
        \\Wrapped : Phantom([E])
        \\value : Wrapped -> Str
        \\value = |_| "ok"
    ;
    try checkTypesModule(source, .{ .pass = .last_def }, "Wrapped -> Str");
}

test "check type - polarity - an invariant formal's argument is closed at every depth" {
    // `e` stands on both sides of `Both` and `N`, so the `[A]` nested in the
    // argument does too, even one function argument position further in,
    // whether the row is written at the reference or deferred through an
    // alias body.
    const cases = [_]struct { annotation: []const u8, rows: usize }{
        .{ .annotation = "Both([A] -> Str)", .rows = 2 },
        .{ .annotation = "N([A] -> Str)", .rows = 1 },
        .{ .annotation = "ViaNominal", .rows = 1 },
        .{ .annotation = "ViaAlias", .rows = 2 },
    };
    for (cases) |case| {
        for ([_]bool{ false, true }) |output| {
            const signature = if (output)
                try std.fmt.allocPrint(testing.allocator, "Str -> {s}", .{case.annotation})
            else
                try std.fmt.allocPrint(testing.allocator, "{s} -> Str", .{case.annotation});
            defer testing.allocator.free(signature);
            const source = try std.fmt.allocPrint(testing.allocator,
                \\Both(e) : e -> e
                \\N(e) := {{ f : e -> e }}
                \\ViaNominal : N([A] -> Str)
                \\ViaAlias : Both([A] -> Str)
                \\value : {s}
                \\value = |_| crash "unused"
            , .{signature});
            defer testing.allocator.free(source);
            var env = try TestEnv.init("InvariantPolarity", source);
            defer env.deinit();
            try env.assertNoErrors();
            var graph: PolarityTestGraph = .{};
            defer graph.deinit();
            try graph.collectDef(&env, "value");
            const closed = [_]bool{ false, false };
            try testing.expectEqualSlices(bool, closed[0..case.rows], graph.open.items);
        }
    }
}

test "check type - polarity - retained phantom arguments flip through function positions" {
    // `Chain([E])` is an argument of the annotated function, so `[E]` opens
    // exactly where the retained backing puts it in a function argument.
    const cases = [_]struct { backing: []const u8, output: bool }{
        .{ .backing = "Str -> a", .output = false },
        .{ .backing = "a -> Str", .output = true },
        .{ .backing = "a", .output = false },
    };
    for (cases) |case| {
        const source = try std.fmt.allocPrint(testing.allocator,
            \\Phantom(a) : {{}}
            \\Outer(a) : Phantom({s})
            \\Chain(a) : Outer(a)
            \\Wrapped : Chain([E])
            \\value : Chain([E]) -> Str
            \\value = |_| "ok"
            \\wrapped : Wrapped -> Str
            \\wrapped = |_| "ok"
        , .{case.backing});
        defer testing.allocator.free(source);
        var env = try TestEnv.init("PhantomPositions", source);
        defer env.deinit();
        try env.assertNoErrors();
        // Alias backing erasure alone would see no rows. Inspect the retained
        // source actual at every wrapper and its copy inside Phantom's argument.
        for ([_][]const u8{ "value", "wrapped" }) |name| {
            // The wrapped spelling also exercises hidden-marker choices, which
            // must agree with source-formal position analysis.
            var graph: PolarityTestGraph = .{ .include_alias_arguments = true };
            defer graph.deinit();
            try graph.collectDef(&env, name);
            try testing.expectEqualSlices(bool, &.{ case.output, case.output, case.output }, graph.open.items);
            try testing.expectEqual(graph.row_extensions.items[0], graph.row_extensions.items[1]);
            try testing.expectEqual(graph.row_extensions.items[1], graph.row_extensions.items[2]);
        }
    }
}

test "check type - polarity - retained phantom callback result is generated closed for consumers" {
    // `use` consumes the retained callback's result, so every spelling
    // generates `[E]` closed, exactly as a direct `(Str -> [E]) -> Str` does.
    // Aliases are transparent, so acceptance alone cannot observe a phantom
    // row; the generated graph can.
    const cases = [_]struct { annotation: []const u8, rows: usize }{
        .{ .annotation = "Outer([E])", .rows = 2 },
        .{ .annotation = "Phantom(Str -> [E])", .rows = 1 },
        .{ .annotation = "Chain([E])", .rows = 3 },
    };
    for (cases) |case| {
        const source = try std.fmt.allocPrint(testing.allocator,
            \\Phantom(a) : {{}}
            \\Outer(a) : Phantom(Str -> a)
            \\Chain(a) : Outer(a)
            \\use : {s} -> Str
            \\use = |_| "ok"
        , .{case.annotation});
        defer testing.allocator.free(source);
        var env = try TestEnv.init("PhantomCallback", source);
        defer env.deinit();
        try env.assertNoErrors();
        var graph: PolarityTestGraph = .{ .include_alias_arguments = true };
        defer graph.deinit();
        try graph.collectDef(&env, "use");
        const closed = [_]bool{ false, false, false };
        try testing.expectEqualSlices(bool, closed[0..case.rows], graph.open.items);
    }
}

test "check type - polarity - recursive retained formals preserve exact position transfers" {
    // `Loop(...)` is an argument of the annotated function. A formal carried
    // only through its own recursion never occurs, so like an unused formal
    // its argument keeps the reference's (input) position; an occurrence
    // composes through every recursive reference on the way to it.
    const Case = struct { recursive: []const u8, extra: []const u8 = "", argument: []const u8 = "a", direct_argument: []const u8 = "[E]", open: bool };
    const cases = [_]Case{
        .{ .recursive = "[Next(Loop(a))]", .open = false },
        .{ .recursive = "[Next(Loop(a))]", .argument = "Str -> a", .direct_argument = "Str -> [E]", .open = false },
        .{ .recursive = "[Next(Str -> Loop(a))]", .open = false },
        .{ .recursive = "[Next(Loop(a) -> Str)]", .open = false },
        .{ .recursive = "[Next((Loop(a), (Str -> Loop(a))))]", .open = false },
        .{ .recursive = "[Next(Producer(Loop(a)))]", .open = false },
        .{ .recursive = "[Next(Other(a))]", .extra = "Other(a) := [Next(Str -> Loop(a))]", .open = false },
        .{ .recursive = "[Next(Other(a) -> Str)]", .extra = "Other(a) := [Next(Str -> Loop(a))]", .open = false },
        .{ .recursive = "[Next(Input(Out(a)))]", .extra = "Out(a) : Str -> Loop(a)", .open = false },
        .{ .recursive = "[Next(Str -> Pass(a))]", .extra = "Pass(a) : Loop(a)", .open = false },
        .{ .recursive = "[Next(Loop(a)), Leaf(a -> Str)]", .open = true },
        .{ .recursive = "[Next(Loop(a)), Leaf(a -> Str)]", .argument = "Str -> a", .direct_argument = "Str -> [E]", .open = true },
        .{ .recursive = "[Next(Str -> Loop(a)), Leaf(a -> Str)]", .open = true },
        .{ .recursive = "[Next(Loop(a) -> Str), Leaf(a)]", .open = false },
        .{ .recursive = "[Next(Loop(a) -> Str), Leaf(a -> Str)]", .open = false },
        .{ .recursive = "[Next(Input(Out(a))), Leaf(Input(a))]", .extra = "Out(a) : Str -> Loop(a)", .open = false },
        .{ .recursive = "[Next(Other(a)), Leaf(a)]", .extra = "Other(a) := [Next(Loop(a) -> Str)]", .open = false },
    };
    for (cases) |case| {
        const source = try std.fmt.allocPrint(testing.allocator,
            \\Producer(a) : Str -> a
            \\Input(a) : a -> Str
            \\Loop(a) := {s}
            \\{s}
            \\Outer(a) : Loop({s})
            \\Chain(a) : Outer(a)
            \\Wrapped : Chain([E])
            \\direct : Loop({s}) -> Str
            \\direct = |_| "ok"
            \\outer : Outer([E]) -> Str
            \\outer = |_| "ok"
            \\chain : Chain([E]) -> Str
            \\chain = |_| "ok"
            \\wrapped : Wrapped -> Str
            \\wrapped = |_| "ok"
        , .{ case.recursive, case.extra, case.argument, case.direct_argument });
        defer testing.allocator.free(source);
        var env = try TestEnv.init("RecursivePositions", source);
        defer env.deinit();
        try env.assertNoErrors();
        var direct: PolarityTestGraph = .{};
        defer direct.deinit();
        try direct.collectDef(&env, "direct");
        try testing.expectEqualSlices(bool, &.{case.open}, direct.open.items);
        for ([_][]const u8{ "outer", "chain", "wrapped" }) |name| {
            var aliased: PolarityTestGraph = .{};
            defer aliased.deinit();
            try aliased.collectDef(&env, name);
            try testing.expectEqualSlices(bool, &.{case.open}, aliased.open.items);
            try testing.expectEqualSlices(u64, direct.nodes.items, aliased.nodes.items);
        }
    }
}

test "check type - polarity - nonrecurring formal keeps its exact output position" {
    const source =
        \\A(a, b) := [Next(B(a, b) -> Str)]
        \\B(a, b) := [Again(A(a, Str)), Value(Str -> b)]
        \\Outer(a, b) : A(a, b)
        \\Chain(a, b) : Outer(a, b)
        \\Wrapped : Chain([E], [F])
        \\direct : A([E], [F]) -> Str
        \\direct = |_| "ok"
        \\outer : Outer([E], [F]) -> Str
        \\outer = |_| "ok"
        \\chain : Chain([E], [F]) -> Str
        \\chain = |_| "ok"
        \\wrapped : Wrapped -> Str
        \\wrapped = |_| "ok"
    ;
    var env = try TestEnv.init("SeparateFormalPositions", source);
    defer env.deinit();
    try env.assertNoErrors();
    var direct: PolarityTestGraph = .{};
    defer direct.deinit();
    try direct.collectDef(&env, "direct");
    try testing.expectEqualSlices(bool, &.{ false, true }, direct.open.items);
    for ([_][]const u8{ "outer", "chain", "wrapped" }) |name| {
        var aliased: PolarityTestGraph = .{};
        defer aliased.deinit();
        try aliased.collectDef(&env, name);
        try testing.expectEqualSlices(u64, direct.nodes.items, aliased.nodes.items);
    }
}

test "check type - polarity - imported alias method result keeps adapter reach" {
    const library =
        \\module [Res, Method]
        \\Res(e) : Try(Str, e)
        \\Method(a) : a -> Res([NotFound])
    ;
    var lib = try TestEnv.init("RowLib", library);
    defer lib.deinit();
    for ([_][]const u8{ "a -> RowLib.Res([NotFound])", "RowLib.Method(a)" }) |signature| {
        const source = try std.fmt.allocPrint(testing.allocator, "import RowLib\nload : a -> Try(Str, [NotFound, Other]) where [a.fetch : {s}]\nload = |x| {{\n    s = x.fetch()?\n    Ok(s)\n}}\n", .{signature});
        defer testing.allocator.free(source);
        var env = try TestEnv.initWithImport("RowMain", source, "RowLib", &lib);
        defer env.deinit();
        try env.assertNoErrors();
    }
}

test "check type - polarity - hidden alias rows do not change source arity" {
    const source =
        \\Result(a) : Try(a, [Failure])
        \\bad : Result(Str, Str)
        \\bad = Ok("x")
    ;
    try checkTypesModule(source, .fail_first, "Too Many Args");
}

test "check type - row subsumption - a call widens a forwarded closed result row" {
    // `forward` and `construct` carry the same signature; `forward`'s body
    // forwards its closed input into the result. A call of either may use the
    // result at a wider union (design.md "Row Subsumption").
    const source =
        \\forward : [A, B] -> [A, B]
        \\forward = |x| x
        \\
        \\construct : [A, B] -> [A, B]
        \\construct = |x| match x {
        \\    A => A
        \\    B => B
        \\}
        \\
        \\describe : [A, B, C] -> Str
        \\describe = |_| "x"
        \\
        \\out = (describe(forward(B)), describe(construct(B)))
    ;
    var test_env = try TestEnv.init("Test", source);
    defer test_env.deinit();
    try test_env.assertNoErrors();
}

test "issue 13297: a bounded output cannot forward an arbitrary input row" {
    var env = try TestEnv.init("Test",
        \\forward : [B, ..] -> [B]
        \\forward = |x| x
    );
    defer env.deinit();
    try env.assertOneTypeError("Type Mismatch");
}

test "issue 13297: try propagation cannot forward an arbitrary input row into a bounded error" {
    var env = try TestEnv.init("Test",
        \\forward : Try(U64, [E, ..]) -> Try(U64, [E])
        \\forward = |t| {
        \\    v = t?
        \\    Ok(v)
        \\}
    );
    defer env.deinit();
    try env.assertOneTypeError("Type Mismatch");
}

test "check type - row subsumption - a forwarder's input row stays closed" {
    // Re-opening the forwarded result must not re-open the input row it is
    // one class with: a call at a tag the input does not list is rejected.
    const source =
        \\forward : [A, B] -> [A, B]
        \\forward = |x| x
        \\
        \\out = forward(C)
    ;
    var test_env = try TestEnv.init("Test", source);
    defer test_env.deinit();
    try test_env.assertOneTypeError("Type Mismatch");
}

test "check type - row subsumption - a closed branch in result position widens into the annotated result" {
    // A branch of an `if` or `match` in result position relates to the
    // annotated result through a widening copy, exactly as a body that is the
    // value itself does (design.md "Row Subsumption"), whichever branch
    // comes first.
    const source =
        \\else_branch : [B, C], Bool -> [A, B, C]
        \\else_branch = |v, first| if first { A } else { v }
        \\
        \\then_branch : [B, C], Bool -> [A, B, C]
        \\then_branch = |v, first| if first { v } else { A }
        \\
        \\match_branch : [B, C], Bool -> [A, B, C]
        \\match_branch = |v, first| match first {
        \\    True => A
        \\    False => v
        \\}
    ;
    var test_env = try TestEnv.init("Test", source);
    defer test_env.deinit();
    try test_env.assertNoErrors();
}

test "check type - row subsumption - a closed branch in result position may not produce a tag the annotation omits" {
    // The widening copy re-opens only the branch's own closed row, so a
    // branch whose row holds a tag the annotated result does not list is
    // still rejected.
    const source =
        \\pick : [B, C], Bool -> [A, B]
        \\pick = |v, first| if first { A } else { v }
    ;
    var test_env = try TestEnv.init("Test", source);
    defer test_env.deinit();
    try test_env.assertOneTypeError("Type Mismatch");
}

test "check type - row subsumption - an importer's call widens a forwarded closed result row" {
    const source_lib =
        \\module [forward]
        \\
        \\forward : [A, B] -> [A, B]
        \\forward = |x| x
    ;
    var lib_env = try TestEnv.init("Lib", source_lib);
    defer lib_env.deinit();
    try std.testing.expectEqual(@as(usize, 0), try lib_env.typeProblemCount());

    const source_main =
        \\import Lib
        \\
        \\describe : [A, B, C] -> Str
        \\describe = |_| "x"
        \\
        \\out = describe(Lib.forward(B))
    ;
    var main_env = try TestEnv.initWithImport("Main", source_main, "Lib", &lib_env);
    defer main_env.deinit();
    try main_env.assertNoErrors();
}

test "check type - row subsumption - a method call widens a forwarded closed result row" {
    // repro for https://github.com/roc-lang/roc/issues/12262
    // `position` forwards a closed error row out of a nominal field. A method
    // call `reader.position()?` widens its result exactly like the qualified
    // call `Reader.position(reader)?` does (design.md "Row Subsumption").
    const source =
        \\Reader := { pos : Try(U64, [ReadErr(Str)]) }.{
        \\    position : Reader -> Try(U64, [ReadErr(Str)])
        \\    position = |reader| reader.pos
        \\}
        \\
        \\direct : Reader, Bool -> Try(U64, [ReadErr(Str), Other])
        \\direct = |reader, fail| {
        \\    if fail {
        \\        return Err(Other)
        \\    }
        \\    n = Reader.position(reader)?
        \\    Ok(n)
        \\}
        \\
        \\method : Reader, Bool -> Try(U64, [ReadErr(Str), Other])
        \\method = |reader, fail| {
        \\    if fail {
        \\        return Err(Other)
        \\    }
        \\    n = reader.position()?
        \\    Ok(n)
        \\}
    ;
    var test_env = try TestEnv.init("Test", source);
    defer test_env.deinit();
    try test_env.assertNoErrors();
}

// Methods on open rows (design.md "Methods On Open Rows")

const open_row_tagged_decls =
    \\Tagged := { id : U64 }.{
    \\    is_eq : Tagged, Tagged -> Bool
    \\    is_eq = |_, _| Bool.True
    \\
    \\    foo : Tagged, Tagged -> Bool
    \\    foo = |_, _| Bool.True
    \\}
    \\
    \\Plain := { id : U64 }
    \\
    \\one : Tagged
    \\one = { id: 1 }
    \\
    \\two : Tagged
    \\two = { id: 2 }
    \\
    \\p1 : Plain
    \\p1 = { id: 1 }
    \\
    \\p2 : Plain
    \\p2 = { id: 2 }
    \\
    \\same = |l, r| {
    \\    _ = l.id + r.id
    \\    l == r
    \\}
    \\
    \\read_foo = |l, r| {
    \\    _ = l.id + r.id
    \\    l.foo(r)
    \\}
    \\
    \\is_red = |c| c == Red
    \\
;

test "methods on open rows - the requirement is written on the row variable for the whole value" {
    try checkTypesModuleDefs(open_row_tagged_decls, &.{
        .{ .def = "same", .expected =
        \\{ id: a, ..b }, { id: a, ..b } -> Bool
        \\  where [a.plus : a, a -> a
        \\     , b.is_eq : b, b -> Bool]
        },
        .{ .def = "read_foo", .expected =
        \\{ id: a, ..b }, { id: a, ..d } -> e
        \\  where [a.plus : a, a -> a
        \\     , b.foo : b, { id: a, ..d } -> e]
        },
        .{ .def = "is_red", .expected =
        \\[Red, ..a] -> Bool where [a.is_eq : a, a -> Bool]
        },
    });
}

test "methods on open rows - a captured callback result can gain tags after local function generalization" {
    var test_env = try TestEnv.init("Test",
        \\check = |field| {
        \\    on = |p| field(p) == On
        \\    match field({}) {
        \\        Unset => on({})
        \\        _ => False
        \\    }
        \\}
    );
    defer test_env.deinit();
    try test_env.assertNoErrors();
}

test "methods on open rows - a captured record's method is selected by its enclosing binding" {
    var test_env = try TestEnv.init("Test",
        \\Named := { name : Str }.{
        \\    ok : Named -> Bool
        \\    ok = |_| True
        \\}
        \\check = |get| {
        \\    ask = |p| {
        \\        r = get(p)
        \\        _ = r.name
        \\        r.ok()
        \\    }
        \\    named : Named
        \\    named = get({})
        \\    (ask({}), named.name)
        \\}
    );
    defer test_env.deinit();
    try test_env.assertNoErrors();
}

test "methods on open rows - an escaped row's equality requirement rejects a function payload at the call" {
    var test_env = try TestEnv.init("Test",
        \\check = |field| {
        \\    on = |p| field(p) == On
        \\    match field({}) {
        \\        Unset => on({})
        \\        _ => False
        \\    }
        \\}
        \\bad = check(|_| Fn(|x| x))
    );
    defer test_env.deinit();
    try test_env.assertOneTypeErrorHighlightsWithin("Type Does Not Support Equality", .{
        .line = 8,
        .start_column = 7,
        .end_column = 12,
    });
}

test "methods on open rows - each call answers the requirement with the type it supplies" {
    const source = open_row_tagged_decls ++
        \\a = same(one, two)
        \\b = same({ id: 1 }, { id: 2 })
        \\foo_result = read_foo(one, two)
        \\d = is_red(Green)
        \\e = is_red(Other("x"))
        \\generic_foo = |x, y| x.foo(y)
        \\f = generic_foo(one, two)
        \\list_eq = |xs, ys| {
        \\    _ = List.map(xs, |x| x.id)
        \\    xs == ys
        \\}
        \\g = list_eq([one], [two])
        \\h = list_eq([{ id: 1 }], [{ id: 2 }])
        \\i = is_red(Wrapped(one))
        \\anno_eq : { id : U64, ..r }, { id : U64, ..r } -> Bool where [r.is_eq : r, r -> Bool]
        \\anno_eq = |l, r| l == r
        \\j = anno_eq(one, two)
        \\k = anno_eq({ id: 1 }, { id: 2 })
        \\anno_foo : { id : U64, ..r }, { id : U64, ..r } -> Bool where [r.foo : r, r -> Bool]
        \\anno_foo = |l, r| l.foo(r)
        \\m = anno_foo(one, two)
        \\later = |l, r| {
        \\    result = l == r
        \\    _ = l.id + r.id
        \\    result
        \\}
        \\n = later(one, two)
    ;
    var test_env = try TestEnv.init("Test", source);
    defer test_env.deinit();
    try test_env.assertNoErrors();
}

test "methods on open rows - a nominal type without the method is rejected at the call" {
    try checkTypesModule(open_row_tagged_decls ++
        \\a = same(p1, p2)
    , .fail_with,
        \\**Missing Method**
        \\The value before this `==` operator has a type that doesn't have a `is_eq` method.
        \\```roc
        \\a = same(p1, p2)
        \\```
        \\    ^^^^^^^^^^^^
        \\
        \\The value's type, which does not have a method named `is_eq`, is:
        \\
        \\    Plain
        \\
        \\**Hint:** The `==` operator calls a method named `is_eq` on the value preceding it, passing the value after the operator as the one argument.
        \\
        \\This use needs that because of this code in the definition it uses:
        \\```roc
        \\    l == r
        \\```
        \\    ^^^^^^
        \\
        \\
        \\
    );
}

test "methods on open rows - a plain record without the method is rejected at the call" {
    try checkTypesModule(open_row_tagged_decls ++
        \\a = read_foo({ id: 1 }, { id: 2 })
    , .fail_with,
        \\**Missing Method**
        \\This use needs the `foo` method, but the type being used doesn't have that method.
        \\```roc
        \\a = read_foo({ id: 1 }, { id: 2 })
        \\```
        \\    ^^^^^^^^
        \\
        \\The value's type, which does not have a method named `foo`, is:
        \\
        \\    { id: b }
        \\      where [
        \\        b.from_numeral : Numeral -> Try(b, [InvalidNumeral(Str)]),
        \\        b.plus : b, b -> b,
        \\      ]
        \\
        \\This use needs that because of this code in the definition it uses:
        \\```roc
        \\    l.foo(r)
        \\```
        \\    ^^^^^^^^
        \\
        \\
        \\
    );
}

test "methods on open rows - a function field is rejected at the call" {
    try checkTypesModule(open_row_tagged_decls ++
        \\a = same({ id: 1, f: |x| x }, { id: 1, f: |x| x })
    , .fail_with,
        \\**Type Does Not Support Equality**
        \\This expression is doing an equality check on a type that doesn't support equality.
        \\```roc
        \\a = same({ id: 1, f: |x| x }, { id: 1, f: |x| x })
        \\```
        \\    ^^^^
        \\
        \\The type is:
        \\
        \\    { f: b -> b, id: d }
        \\      where [
        \\        d.from_numeral : Numeral -> Try(d, [InvalidNumeral(Str)]),
        \\        d.plus : d, d -> d,
        \\      ]
        \\
        \\This record does not support equality because these fields have types that don't support **is_eq**:
        \\
        \\    **f**: _b -> b_
        \\        Function equality is not supported.
        \\**Hint:** Anonymous records only have an **is_eq** method if all of their fields have **is_eq** methods.
        \\
        \\
        \\
    );
}

test "methods on open rows - a function payload is rejected at the call" {
    try checkTypesModule(open_row_tagged_decls ++
        \\a = is_red(Fn(|x| x))
    , .fail_with,
        \\**Type Does Not Support Equality**
        \\This expression is doing an equality check on a type that doesn't support equality.
        \\```roc
        \\a = is_red(Fn(|x| x))
        \\```
        \\    ^^^^^^
        \\
        \\The type is:
        \\
        \\    [Fn(b -> b), Red]
        \\
        \\This tag union does not support equality because these tags have payload types that don't support **is_eq**:
        \\
        \\    **Fn** (_b -> b_)
        \\        Function equality is not supported.
        \\**Hint:** Tag unions only have an **is_eq** method if all of their payload types have **is_eq** methods.
        \\
        \\
        \\
    );
}

test "methods on open rows - a call inside a function body is decided at that call" {
    try checkTypesModule(open_row_tagged_decls ++
        \\check = |_| is_red(Fn(|x| x))
    , .fail_with,
        \\**Type Does Not Support Equality**
        \\This expression is doing an equality check on a type that doesn't support equality.
        \\```roc
        \\check = |_| is_red(Fn(|x| x))
        \\```
        \\            ^^^^^^
        \\
        \\The type is:
        \\
        \\    [Fn(a -> a), Red]
        \\
        \\This tag union does not support equality because these tags have payload types that don't support **is_eq**:
        \\
        \\    **Fn** (_a -> a_)
        \\        Function equality is not supported.
        \\**Hint:** Tag unions only have an **is_eq** method if all of their payload types have **is_eq** methods.
        \\
        \\
        \\
    );
}

const nested_component_decls =
    \\W(a) := [V(U64)].{
    \\    is_eq : W(List(U8)), W(List(U8)) -> Bool
    \\    is_eq = |_, _| True
    \\}
    \\
    \\same = |l, r| l == r
    \\
    \\
;

/// Comparing `operand`, which holds `w`, uses `W`'s `is_eq`, so `check`
/// returns a `W(List(U8))`.
fn expectNestedComparisonFixesParameter(comptime operand: []const u8) TestEnv.TestEnvError!void {
    try checkTypesModuleDefs(nested_component_decls ++
        \\check = |_| {
        \\    w = W.V(1)
        \\
    ++ "    _ = " ++ operand ++
        \\
        \\    w
        \\}
    , &.{.{ .def = "check", .expected = "_arg -> W(List(U8))" }});
}

test "issue 14379 - comparing a tag in a tag uses the payload's is_eq" {
    try expectNestedComparisonFixesParameter("same(R(Ok(w)), R(Ok(W.V(2))))");
}

test "issue 14379 - comparing a tag in two tags uses the payload's is_eq" {
    try expectNestedComparisonFixesParameter("same(P(R(Ok(w))), P(R(Ok(W.V(2)))))");
}

test "issue 14379 - comparing a record in a tag uses the payload's is_eq" {
    try expectNestedComparisonFixesParameter("same(Ok({ a: w }), Ok({ a: W.V(2) }))");
}

test "issue 14379 - comparing a tag in a record in a tag uses the payload's is_eq" {
    try expectNestedComparisonFixesParameter("same(R({ a: Ok(w) }), R({ a: Ok(W.V(2)) }))");
}

test "issue 14379 - comparing a tag in a list in a tag uses the payload's is_eq" {
    try expectNestedComparisonFixesParameter("same(R([Ok(w)]), R([Ok(W.V(2))]))");
}

test "issue 14379 - comparing an operator on a tag in a tag uses the payload's is_eq" {
    try expectNestedComparisonFixesParameter("R(Ok(w)) == R(Ok(W.V(2)))");
}

test "issue 14379 - an expect comparing a custom literal in a tag uses the literal's is_eq" {
    var test_env = try TestEnv.init("Test",
        \\Sig(a) := [Const(Str)].{
        \\    from_quote : Str -> Try(Sig(a), [BadQuotedBytes(Str)])
        \\    from_quote = |raw| Ok(Const(raw))
        \\
        \\    is_eq : Sig(List(U8)), Sig(List(U8)) -> Bool
        \\    is_eq = |_, _| True
        \\
        \\    id : Sig(a) -> Sig(a)
        \\    id = |sig| sig
        \\}
        \\
        \\same = |l, r| l == r
        \\
        \\expect same(Ok(Sig.id("x")), Ok(Sig.id("y")))
    );
    defer test_env.deinit();
    try test_env.assertNoErrors();
}

test "issue 14379 - hashing a tag in a tag uses the payload's to_hash" {
    try checkTypesModuleDefs(
        \\H(a) := [V(U64)].{
        \\    is_eq : H(a), H(a) -> Bool
        \\    is_eq = |_, _| True
        \\
        \\    to_hash : H(List(U8)), Hasher -> Hasher
        \\    to_hash = |_, hasher| hasher
        \\}
        \\
        \\check = |_| {
        \\    h = H.V(1)
        \\    _ = Set.from_list([R(Ok(h))])
        \\    h
        \\}
    , &.{.{ .def = "check", .expected = "_arg -> H(List(U8))" }});
}

/// `W(U64)` has no `is_eq`: `W`'s takes a `W(List(U8))`.
fn expectNestedComparisonRejected(comptime use: []const u8) TestEnv.TestEnvError!void {
    var test_env = try TestEnv.init("Test", nested_component_decls ++
        \\w : W(U64)
        \\w = W.V(1)
        \\
        \\
    ++ use);
    defer test_env.deinit();
    try test_env.assertOneTypeError("Type Mismatch");
}

test "issue 14379 - a function comparing a tag in a tag whose payload's is_eq does not accept it is rejected" {
    try expectNestedComparisonRejected("check = |_| same(R(Ok(w)), R(Ok(w)))");
}

test "issue 14379 - an operator on a tag in a tag whose payload's is_eq does not accept it is rejected" {
    try expectNestedComparisonRejected("check = |_| R(Ok(w)) == R(Ok(w))");
}

test "issue 14379 - an expect comparing a tag in a tag whose payload's is_eq does not accept it is rejected" {
    try expectNestedComparisonRejected("expect same(R(Ok(w)), R(Ok(w)))");
}

test "issue 14379 - a top-level value comparing a tag in a tag whose payload's is_eq does not accept it is rejected" {
    try expectNestedComparisonRejected("y = same(R(Ok(w)), R(Ok(w)))");
}

// An `expect` body is no definition, so its open rows are decided when the
// module finishes. What their comparisons state counts for every judgment made
// there, as it does for the same comparison in a function.

/// `use` compares a value whose `is_eq` needs a method that needs itself again
/// at a type nothing ever determines.
fn expectNestedComparisonRepeatsDispatch(comptime use: []const u8) TestEnv.TestEnvError!void {
    var test_env = try TestEnv.init("Test",
        \\Wrap(a) := [Q(a)].{
        \\    step : Wrap(a) -> Wrap(b)
        \\    step = |_| crash "unreachable"
        \\    go = |w| w.step().go()
        \\    is_eq = |l, _| l.go()
        \\}
        \\
        \\same = |l, r| l == r
        \\
        \\
    ++ use);
    defer test_env.deinit();
    try test_env.assertOneTypeError("Recursive Dispatch");
}

test "issue 14379 - a function comparing a tag whose payload's is_eq repeats a dispatch is rejected" {
    try expectNestedComparisonRepeatsDispatch("check = |_| same(R(Ok(Wrap.Q(\"x\"))), R(Ok(Wrap.Q(\"y\"))))");
}

test "issue 14379 - an expect comparing a tag whose payload's is_eq repeats a dispatch is rejected" {
    try expectNestedComparisonRepeatsDispatch("expect same(Ok(Wrap.Q(\"x\")), Ok(Wrap.Q(\"y\")))");
    try expectNestedComparisonRepeatsDispatch("expect same(R(Ok(Wrap.Q(\"x\"))), R(Ok(Wrap.Q(\"y\"))))");
}

test "issue 14379 - an expect encoding a value whose encoder needs a method that repeats a dispatch is rejected" {
    inline for (.{ "{s}", "[{s}]", "{{ f: {s} }}", "T({s})", "{{ f: [{{ g: {s} }}] }}" }) |shape| {
        try expectNestedComparisonRepeatsDispatch(
            \\V(a) := [N(U64)].{
            \\    of : a -> V(a)
            \\    of = |_| V.N(1)
            \\
            \\    encoder_for : encoding -> (V(a), state -> Try(state, err))
            \\        where [a.is_eq : a, a -> Bool]
            \\    encoder_for = |_encoding| |_, state| Ok(state)
            \\}
            \\
            \\
        ++ "expect Json.to_str(" ++ std.fmt.comptimePrint(shape, .{"V.of(R(Ok(Wrap.Q(\"x\"))))"}) ++ ") == \"\"");
    }
}

test "issue 14379 - an expect comparing a tag in a tag whose payload's is_eq makes an infinite type is rejected" {
    var test_env = try TestEnv.init("Test",
        \\W(a, b) := [V(U64)].{
        \\    is_eq : W(a, List(a)), W(a, List(a)) -> Bool
        \\    is_eq = |_, _| True
        \\
        \\    twin : {} -> W(a, a)
        \\    twin = |_| W.V(1)
        \\}
        \\
        \\same = |l, r| l == r
        \\
        \\expect {
        \\    w = W.twin({})
        \\    same(R(Ok(w)), R(Ok(w)))
        \\}
    );
    defer test_env.deinit();
    try test_env.assertOneTypeError("Infinite Type");
}

test "issue 14379 - an expect accesses a tuple whose type a nested comparison fixes" {
    var test_env = try TestEnv.init("Test",
        \\W(a) := [V(U64)].{
        \\    is_eq : W((Str, Str)), W((Str, Str)) -> Bool
        \\    is_eq = |_, _| True
        \\
        \\    payload : W(a) -> a
        \\    payload = |_| crash "no payload"
        \\}
        \\
        \\same = |l, r| l == r
        \\
        \\expect {
        \\    w = W.V(1)
        \\    equal = same(R(Ok(w)), R(Ok(w)))
        \\    equal and W.payload(w).0 == "x"
        \\}
    );
    defer test_env.deinit();
    try test_env.assertNoErrors();
}

/// A comparison `equal` and a use of `W.payload(w)` in one body: `W`'s custom
/// `is_eq`, called on a `w` the comparison nests, is all that says the payload
/// is a `payload_type`.
fn nestedComparisonFixesPayload(comptime payload_type: []const u8, comptime header: []const u8, comptime equal: []const u8, comptime use: []const u8) []const u8 {
    return "W(a) := [V(U64)].{\n" ++
        "    is_eq : W(" ++ payload_type ++ "), W(" ++ payload_type ++ ") -> Bool\n" ++
        "    is_eq = |_, _| True\n\n" ++
        "    payload : W(a) -> a\n" ++
        "    payload = |_| crash \"no payload\"\n" ++
        "}\n\n" ++
        "same = |l, r| l == r\n\n" ++
        header ++ "\n" ++
        "    w = W.V(1)\n" ++
        "    equal = " ++ equal ++ "\n" ++
        "    used = " ++ use ++ "\n" ++
        "    equal and used\n" ++
        "}";
}

const nested_comparisons = [_][]const u8{
    "R(Ok(w)) == R(Ok(w))",
    "same(R(Ok(w)), R(Ok(w)))",
    "[R(w)] == [R(w)]",
    "{ a: w } == { a: w }",
    "{ a: R([w]) } == { a: R([w]) }",
    "R([A], [R2([B], w)]) == R([A], [R2([B], w)])",
    "R(1, S(2, w)) == R(1, S(2, w))",
};

/// Each call has a stack frame of its own, so a test that checks many programs
/// needs no more stack than one that checks a single program.
fn assertChecksClean(source: []const u8) TestEnv.TestEnvError!void {
    var test_env = try TestEnv.init("Test", source);
    defer test_env.deinit();
    try test_env.assertNoErrors();
}

test "issue 14379 - a nested comparison fixes a type before anything inside it is decided" {
    const uses = [_][2][]const u8{
        .{ "[X, Y]", "W.payload(w) == X" },
        .{ "[X, Y]", "[W.payload(w)] == [X]" },
        .{ "U8", "W.payload(w) == 5" },
        .{ "U8", "N(W.payload(w)) == N(5)" },
        .{ "[N(U8), M]", "W.payload(w) == N(5)" },
        .{ "{ x : U8, y : Str }", "W.payload(w).x == 5" },
        .{ "([X, Y], U8)", "W.payload(w).0 == X" },
        .{ "([X, Y], U8)", "W.payload(w).1 == 5" },
        .{ "Try(Str, [NotFound, Other])", "W.payload(w) == Err(NotFound)" },
    };
    inline for (.{ "check = |_| {", "expect {" }) |header| {
        inline for (nested_comparisons) |equal| {
            inline for (uses) |use| {
                try assertChecksClean(nestedComparisonFixesPayload(use[0], header, equal, use[1]));
            }
        }
    }
}

test "issue 14379 - a type that contains itself also reports the method it lacks, wherever it is used" {
    inline for (.{
        "g = f(S(A))",
        "g = |_| {\n    _y = f(S(A))\n    1\n}",
        "expect {\n    y = f(S(A))\n    y == y\n}",
    }) |use| {
        var test_env = try TestEnv.init("Test", "f = |n| {\n    _x = if n.foo() { S(n) } else { n }\n    n\n}\n\n" ++ use);
        defer test_env.deinit();
        try test_env.assertTypeErrorTitles(&.{ "Missing Method", "Anonymous Recursion", "Anonymous Recursion" });
    }
}

test "issue 14379 - a literal a nested comparison types must fit that type" {
    inline for (.{ "check = |_| {", "expect {" }) |header| {
        inline for (nested_comparisons) |equal| {
            var test_env = try TestEnv.init("Test", nestedComparisonFixesPayload("U8", header, equal, "W.payload(w) == 300"));
            defer test_env.deinit();
            try test_env.assertOneTypeError("Invalid Number");
        }
    }
}

test "issue 14379 - a comparison on a literal's result waits for the literal's type" {
    inline for (.{ "check = |_| {", "expect {" }) |header| {
        inline for (.{
            "300.to_i8_try() == Err(OutOfRange)",
            "same(300.to_i8_try(), Err(OutOfRange))",
            "R(300.to_i8_try()) == R(Err(OutOfRange))",
            "300.to_i8_try().map_err(|e| R(e)) == Err(R(OutOfRange))",
            "R(W.payload(w).to_i8_try()) == R(Err(OutOfRange))",
        }) |use| {
            var test_env = try TestEnv.init("Test", nestedComparisonFixesPayload("U8", header, "R(Ok(w)) == R(Ok(w))", use));
            defer test_env.deinit();
            try test_env.assertNoErrors();
        }
    }
}

test "issue 14379 - comparisons nested side by side are decided from the outside in" {
    inline for (.{ "check = |_| {", "expect {" }) |header| {
        // `v`'s type is known only once the comparison of `w` is decided, and
        // the comparison of `v` is then all that types `v`'s own payload.
        inline for (.{
            "{ v = W.payload(w)\n R([v]) == R([v]) and V.payload(v) == X }",
            "{ v = W.payload(w)\n V.payload(v) == X and R([v]) == R([v]) }",
        }) |use| {
            const source = "V(a) := [E(U64)].{\n" ++
                "    is_eq : V([X, Y]), V([X, Y]) -> Bool\n" ++
                "    is_eq = |_, _| True\n\n" ++
                "    payload : V(a) -> a\n" ++
                "    payload = |_| crash \"no payload\"\n" ++
                "}\n\n" ++
                "W(a) := [W2(U64)].{\n" ++
                "    is_eq : W(V(b)), W(V(b)) -> Bool\n" ++
                "    is_eq = |_, _| True\n\n" ++
                "    payload : W(a) -> a\n" ++
                "    payload = |_| crash \"no payload\"\n" ++
                "}\n\n" ++
                header ++ "\n" ++
                "    w = W.W2(1)\n" ++
                "    equal = R(Ok(w)) == R(Ok(w))\n" ++
                "    used = " ++ use ++ "\n" ++
                "    equal and used\n" ++
                "}";
            var test_env = try TestEnv.init("Test", source);
            defer test_env.deinit();
            try test_env.assertNoErrors();
        }
    }
}

test "issue 14379 - rows that no longer reach each other are not decided together" {
    // Until `R(w) == R(w)` fixes `k` to a `K`, `y` and `z` reach each other
    // through `k.foo`. After that only `z` reaches `y`, and the `is_eq` of the
    // `V` in it says what else `y` can be.
    const comparisons = [_][]const u8{ "    _ = y == y\n", "    _ = z == B(k)\n", "    _ = R(w) == R(w)\n" };
    inline for (.{ .{ 0, 1, 2 }, .{ 0, 2, 1 }, .{ 1, 0, 2 }, .{ 1, 2, 0 }, .{ 2, 0, 1 }, .{ 2, 1, 0 } }) |order| {
        inline for (.{ "check = |_| {\n", "expect {\n" }) |opening| {
            const source = try std.mem.concat(testing.allocator, u8, &.{
                \\K := [K(U64)].{
                \\    is_eq : K, K -> Bool
                \\    is_eq = |_, _| True
                \\
                \\    foo : K, c -> [B(K), D(V(c))]
                \\    foo = |_, _| D(V.V(1))
                \\}
                \\
                \\V(c) := [V(U64)].{
                \\    is_eq : V([A(K), E]), V([A(K), E]) -> Bool
                \\    is_eq = |_, _| True
                \\}
                \\
                \\W(a) := [W(U64)].{
                \\    is_eq : W(K), W(K) -> Bool
                \\    is_eq = |_, _| True
                \\
                \\    payload : W(a) -> a
                \\    payload = |_| crash "no payload"
                \\}
                \\
                \\
                ,
                opening,
                "    w = W.W(1)\n    k = W.payload(w)\n    y = A(k)\n    z = k.foo(y)\n",
                comparisons[order[0]],
                comparisons[order[1]],
                comparisons[order[2]],
                "    True\n}\n",
            });
            defer testing.allocator.free(source);
            var test_env = try TestEnv.init("Test", source);
            defer test_env.deinit();
            try test_env.assertNoErrors();
        }
    }
}

test "issue 14379 - a rejected comparison shows what its literals' defaults determine" {
    inline for (.{ "check = |_| {", "expect {" }) |header| {
        inline for (.{
            .{ "R(1.to_str(), |x| x) == R(1.to_str(), |x| x)", "[R(Str, " },
            // A default itself is shown as the program wrote the literal.
            .{ "R(1, |x| x) == R(1, |x| x)", "[R(a, b -> b)] where [a.from_numeral" },
            .{ "R(Ok({ id: 1, f: |x| x })) == R(Ok({ id: 1, f: |x| x }))", "[R([Ok({ f: a -> a, id: b })])]" },
            .{ "same(R(\"a\", |x| x), R(\"a\", |x| x))", "[R(Str, " },
        }) |case| {
            var test_env = try TestEnv.init("Test", "same = |l, r| l == r\n\n" ++ header ++ "\n    " ++ case[0] ++ "\n}");
            defer test_env.deinit();
            try test_env.assertOneTypeProblemMsgContains("Type Does Not Support Equality", case[1]);
        }
    }
}

test "issue 14379 - a method missing from a value in an expect shows what its literals' defaults determine" {
    inline for (.{
        .{ "{ id: 1.to_str() }.foo()", "{ id: Str }" },
        .{ "R({ id: 1.to_str() }).foo()", "[R({ id: Str })]" },
        // A default itself is shown as the program wrote the literal.
        .{ "{ id: 1 }.foo()", "{ id: a } where [a.from_numeral" },
        .{ "R({ id: 1 }).foo()", "[R({ id: a })] where [a.from_numeral" },
    }) |case| {
        var test_env = try TestEnv.init("Test", "expect " ++ case[0]);
        defer test_env.deinit();
        try test_env.assertOneTypeProblemMsgContains("Missing Method", case[1]);
    }
}

test "issue 14379 - a literal a decided comparison's is_eq passes on takes its default before a row it determines is decided" {
    // Choosing `W.is_eq` copies its `5`, whose default gives `get` its result
    // and so says which tags the other comparison's value can have.
    inline for (.{ "check = |_| ", "expect " }) |opening| {
        inline for (.{
            "[Foo(w)] == [Foo(w)] or [R({s})] == [R(w.get().{s}(w.get()))]",
            "[R({s})] == [R(w.get().{s}(w.get()))] or [Foo(w)] == [Foo(w)]",
            "[Foo(w)] == [Foo(w)] or [R([S([T({s})])])] == [R([S([T(w.get().{s}(w.get()))])])]",
            "v = W.of({{}})\n    [Foo(v)] == [Foo(v)] or [R([S(w)])] == [R([S(w)])] or [R([S([T({s})])])] == [R([S([T(w.get().{s}(w.get()))])])]",
            "[Foo(w)] == [Foo(w)] or {s} == w.get().{s}(w.get())",
            // The other literal is still to be defaulted when a decision
            // copies the `5`.
            "[Foo(w)] == [Foo(w)] or [R({s})] == [R(w.get().{s}(w.get()))] or 2 == 3",
        }) |comparisons| {
            const declarations =
                \\W(a) := [V(U64)].{
                \\    of : {} -> W(a)
                \\    of = |_| W.V(1)
                \\    holds : W(a), a -> Bool
                \\    holds = |_, _| True
                \\    get : W(a) -> a
                \\    get = |_| crash "no value"
                \\    is_eq = |l, _| l.holds(5)
                \\}
                \\
            ++ opening ++ "{\n    w = W.of({})\n    ";
            {
                var test_env = try TestEnv.init("Test", declarations ++ std.fmt.comptimePrint(comparisons, .{ "Before", "order_relative_to" }) ++ "\n}");
                defer test_env.deinit();
                try test_env.assertNoErrors();
            }
            {
                var test_env = try TestEnv.init("Test", declarations ++ std.fmt.comptimePrint(comparisons, .{ "LT", "compare" }) ++ "\n}");
                defer test_env.deinit();
                try test_env.assertOneTypeError("Missing Method");
            }
        }
    }
}

test "issue 14379 - a literal a derived codec's method passes on takes its default before a row it determines is decided" {
    // Encoding `e` copies the `5`, which nothing outside the definition can
    // give a type.
    inline for (.{ .{ "check = |_| ", "" }, .{ "check = |_| (|_| ", ")({})" }, .{ "expect ", "" } }) |around| {
        inline for (.{
            "Json.to_str({{ f: e }}) == \"\" or [R({s})] == [R(e.get().{s}(e.get()))]",
            "[R({s})] == [R(e.get().{s}(e.get()))] or Json.to_str([{{ g: e }}]) == \"\"",
        }) |comparisons| {
            const declarations =
                \\E(a) := [V(U64)].{
                \\    of : {} -> E(a)
                \\    of = |_| E.V(1)
                \\    put : E(a), a -> Bool
                \\    put = |_, _| True
                \\    get : E(a) -> a
                \\    get = |_| crash "no value"
                \\    encoder_for = |_encoding| {
                \\        |v, state| if v.put(5) { Ok(state) } else { Ok(state) }
                \\    }
                \\}
                \\
            ++ around[0] ++ "{\n    e = E.of({})\n    ";
            const closing = "\n}" ++ around[1];
            {
                var test_env = try TestEnv.init("Test", declarations ++ std.fmt.comptimePrint(comparisons, .{ "Before", "order_relative_to" }) ++ closing);
                defer test_env.deinit();
                try test_env.assertNoErrors();
            }
            {
                var test_env = try TestEnv.init("Test", declarations ++ std.fmt.comptimePrint(comparisons, .{ "LT", "compare" }) ++ closing);
                defer test_env.deinit();
                try test_env.assertOneTypeError("Missing Method");
            }
        }
    }
}

test "issue 14379 - an operator on lists nested in tags rejects a function at any depth" {
    inline for (.{ "T([{s}])", "T([U([{s}])])", "T([U([V([{s}])])])" }) |shape| {
        const value = std.fmt.comptimePrint(shape, .{"|x| x + 1"});
        var test_env = try TestEnv.init("Test", "check = |_| " ++ value ++ " == " ++ value);
        defer test_env.deinit();
        try test_env.assertOneTypeError("Type Does Not Support Equality");
    }
}

/// How a nested comparison's checking grows: the classes its walks visit, the
/// work of keying its dispatch states, and the type variables it makes.
const NestedComparisonWork = struct {
    visits: usize,
    keying: u64,
    vars: u64,

    /// A `#` in any of these is the level's number.
    const Shape = struct {
        declarations: []const u8 = "",
        /// Lines each level adds before the comparison and after it.
        before: []const u8 = "",
        after: []const u8 = "",
        opening: []const u8,
        closing: []const u8,
        leaf: []const u8 = "\"x\"",
        /// A second value to compare in the same comparison, nested alike
        /// around this leaf.
        second_leaf: ?[]const u8 = null,
        /// Whether each level opens with a tag of its own.
        tagged: bool = true,
    };

    fn of(shape: Shape, depth: usize) (std.mem.Allocator.Error || error{TestUnexpectedResult})!NestedComparisonWork {
        const gpa = testing.allocator;
        var value: std.ArrayListUnmanaged(u8) = .empty;
        defer value.deinit(gpa);
        if (shape.second_leaf) |second| {
            try value.append(gpa, '(');
            try appendNested(&value, shape, depth, shape.leaf);
            try value.appendSlice(gpa, ", ");
            try appendNested(&value, shape, depth, second);
            try value.append(gpa, ')');
        } else try appendNested(&value, shape, depth, shape.leaf);
        var before: std.ArrayListUnmanaged(u8) = .empty;
        defer before.deinit(gpa);
        var after: std.ArrayListUnmanaged(u8) = .empty;
        defer after.deinit(gpa);
        for (0..depth) |level| {
            try appendAtLevel(&before, shape.before, level);
            try appendAtLevel(&after, shape.after, level);
        }
        const source = try std.fmt.allocPrint(gpa,
            \\{s}
            \\same = |a, b| a == b
            \\
            \\compare = |x| {{
            \\{s}
            \\    _ = same({s}, {s})
            \\{s}
            \\    x
            \\}}
        , .{ shape.declarations, before.items, value.items, value.items, after.items });
        defer gpa.free(source);
        var test_env = TestEnv.init("Test", source) catch return error.TestUnexpectedResult;
        defer test_env.deinit();
        test_env.assertNoErrors() catch return error.TestUnexpectedResult;
        return .{
            .visits = test_env.checker.test_comparison_walk_visits,
            .keying = test_env.checker.canonical_key_writer.state_digester.engine.work +
                test_env.checker.canonical_key_writer.mode_digester.engine.work,
            .vars = test_env.checker.types.len(),
        };
    }

    fn appendNested(out: *std.ArrayListUnmanaged(u8), shape: Shape, depth: usize, leaf: []const u8) std.mem.Allocator.Error!void {
        for (0..depth) |level| {
            if (shape.tagged) try out.print(testing.allocator, "T{d}", .{level});
            try appendAtLevel(out, shape.opening, level);
        }
        try out.appendSlice(testing.allocator, leaf);
        for (0..depth) |_| try out.appendSlice(testing.allocator, shape.closing);
    }

    fn appendAtLevel(out: *std.ArrayListUnmanaged(u8), text: []const u8, level: usize) std.mem.Allocator.Error!void {
        for (text) |char| {
            if (char == '#') {
                try out.print(testing.allocator, "{d}", .{level});
            } else {
                try out.append(testing.allocator, char);
            }
        }
    }

    /// Doubling the depth added at most two and a quarter times what the
    /// doubling before it did. Linear growth adds twice as much, and any part
    /// that grows with the square of the depth adds four times.
    fn expectLinear(shape: Shape) (std.mem.Allocator.Error || error{ TestUnexpectedResult, TestExpectedEqual })!void {
        const shallow = try of(shape, 16);
        const middle = try of(shape, 32);
        const deep = try of(shape, 64);
        inline for (.{ "visits", "keying", "vars" }) |field| {
            const first = @field(middle, field) -| @field(shallow, field);
            const second = @field(deep, field) -| @field(middle, field);
            errdefer std.debug.print("{s} at depth 16, 32, 64: {d} {d} {d}\n", .{ field, @field(shallow, field), @field(middle, field), @field(deep, field) });
            try testing.expect(4 * second <= 9 * first);
        }
    }
};

test "comparing nested tags with a second value at each level checks work linear in their depth" {
    inline for (.{ "([A#], ", "([{ f#: A, g: B }], ", "([A#([B(\"s\")])], ", "([A(#)], " }) |opening| {
        try NestedComparisonWork.expectLinear(.{ .opening = opening, .closing = ")" });
    }
}

test "comparing nested tags that each fix a type a later value has checks work linear in their depth" {
    inline for (.{
        .{ "W([X, Y]), W([X, Y])", "    _ = W.payload(w#) == X\n" },
        .{ "W([X([Y, Z])]), W([X([Y, Z])])", "    _ = W.payload(w#) == X(Y)\n" },
        .{ "W(U8), W(U8)", "    _ = W.payload(w#) == 5\n" },
        .{ "W((U8, U8)), W((U8, U8))", "    _ = W.payload(w#).0 == 5\n" },
    }) |case| {
        try NestedComparisonWork.expectLinear(.{
            .declarations = "W(a) := [V(U64)].{\n    is_eq : " ++ case[0] ++ " -> Bool\n    is_eq = |_, _| True\n\n    payload : W(a) -> a\n    payload = |_| crash \"no payload\"\n}\n",
            .before = "    w# = W.V(#)\n",
            .after = case[1],
            .opening = "(w#, ",
            .closing = ")",
        });
    }
}

test "comparing nested tags that each make two later rows one checks work linear in their depth" {
    try NestedComparisonWork.expectLinear(.{
        .declarations =
        \\W(a, b) := [V(U64)].{
        \\    is_eq : W(a, a), W(a, a) -> Bool
        \\    is_eq = |_, _| True
        \\
        \\    first : W(a, b) -> a
        \\    first = |_| crash "no payload"
        \\
        \\    second : W(a, b) -> b
        \\    second = |_| crash "no payload"
        \\}
        ,
        .before = "    w# = W.V(#)\n",
        .after = "    _ = W.first(w#) == X\n    _ = W.second(w#) == Y\n",
        .opening = "(w#, ",
        .closing = ")",
    });
}

/// The classes walked to check `count` comparisons in one function of a value
/// that holds a record `depth` tuples deep.
fn sharedComparisonVisits(count: usize, depth: usize) (std.mem.Allocator.Error || error{TestUnexpectedResult})!usize {
    const gpa = testing.allocator;
    var source: std.ArrayListUnmanaged(u8) = .empty;
    defer source.deinit(gpa);
    try source.appendSlice(gpa, "f = |_| {\n    v0 = { a: \"x\" }\n");
    for (0..depth) |level| try source.print(gpa, "    v{d} = (v{d}, \"s\")\n", .{ level + 1, level });
    try source.appendSlice(gpa, "    [\n");
    for (0..count) |_| try source.print(gpa, "        v{d} == v{d},\n", .{ depth, depth });
    try source.appendSlice(gpa, "    ]\n}\n");
    var test_env = TestEnv.init("Test", source.items) catch return error.TestUnexpectedResult;
    defer test_env.deinit();
    test_env.assertNoErrors() catch return error.TestUnexpectedResult;
    return test_env.checker.test_comparison_walk_visits;
}

test "comparisons that wait on one nested record each walk to it once" {
    const by_depth = [_]usize{ try sharedComparisonVisits(8, 16), try sharedComparisonVisits(8, 32), try sharedComparisonVisits(8, 64) };
    const by_count = [_]usize{ try sharedComparisonVisits(16, 8), try sharedComparisonVisits(32, 8), try sharedComparisonVisits(64, 8) };
    errdefer std.debug.print("visits at depths 16, 32, 64: {any}; for 16, 32, 64 comparisons: {any}\n", .{ by_depth, by_count });
    for ([_][3]usize{ by_depth, by_count }) |visits| {
        try testing.expect(visits[2] - visits[1] <= 3 * (visits[1] - visits[0]));
    }
}

/// The classes read to find what may still be determined while checking
/// `count` definitions that each encode a record, hold a literal and compare a
/// row.
fn undeterminedVisits(count: usize) (std.mem.Allocator.Error || error{TestUnexpectedResult})!usize {
    const gpa = testing.allocator;
    var source: std.ArrayListUnmanaged(u8) = .empty;
    defer source.deinit(gpa);
    for (0..count) |index| {
        try source.print(gpa, "f{d} = |x| {{\n    n = 3\n    Json.to_str({{ a{d}: [1.U8] }}) == \"\" and [A(1.U8)] == [A(x)] and n > 2\n}}\n", .{ index, index });
    }
    var test_env = TestEnv.init("Test", source.items) catch return error.TestUnexpectedResult;
    defer test_env.deinit();
    test_env.assertNoErrors() catch return error.TestUnexpectedResult;
    return test_env.checker.test_undetermined_visits;
}

test "a definition reads only its own codecs to find what may still be determined" {
    const few = try undeterminedVisits(8);
    try testing.expect(few != 0);
    try testing.expectEqual(4 * few, try undeterminedVisits(32));
}

test "comparing nested tags checks work linear in their depth" {
    try NestedComparisonWork.expectLinear(.{ .opening = "(", .closing = ")" });
}

test "comparing nested tags of records checks work linear in their depth" {
    try NestedComparisonWork.expectLinear(.{ .opening = "({ f: ", .closing = " })" });
}

test "comparing nested tags of tuples checks work linear in their depth" {
    try NestedComparisonWork.expectLinear(.{ .opening = "((1, ", .closing = "))" });
}

test "comparing nested tags of lists checks work linear in their depth" {
    try NestedComparisonWork.expectLinear(.{ .opening = "([", .closing = "])" });
}

test "comparing nested applications of a derived nominal checks work linear in their depth" {
    inline for (.{ .{ "(N.V(", "))" }, .{ "(M.R({ f: ", " }))" } }) |level| {
        inline for (.{ true, false }) |tagged| {
            try NestedComparisonWork.expectLinear(.{
                .declarations =
                \\N(a) := [V(a)].{
                \\    is_eq : _
                \\}
                \\M(a) := [R({ f : a })].{
                \\    is_eq : _
                \\}
                ,
                .opening = level[0],
                .closing = level[1],
                .tagged = tagged,
            });
        }
    }
}

/// `L` and `K` dispatch the components of their backings, so each nested
/// application is looked up among the ones already derived. `K`'s argument
/// must be made the same type as another by a method of its own.
const nested_dispatching_applications =
    \\P(a) := [Q(U64)].{
    \\    is_eq : P(a), P(a) -> Bool
    \\    is_eq = |_, _| True
    \\}
    \\L(a) := [V(List(a))].{
    \\    is_eq : _
    \\}
    \\K(a) := [V(a, P(a))].{
    \\    is_eq : _
    \\}
;

test "comparing nested applications whose components dispatch checks work linear in their depth" {
    inline for (.{ .{ "(L.V([", "]))" }, .{ "(K.V(", ", P.Q(1)))" }, .{ "(K.V((x, ", "), P.Q(1)))" } }) |level| {
        inline for (.{ true, false }) |tagged| {
            try NestedComparisonWork.expectLinear(.{
                .declarations = nested_dispatching_applications,
                .opening = level[0],
                .closing = level[1],
                .tagged = tagged,
            });
        }
    }
}

test "comparing two chains of nested applications that differ only at the bottom checks work linear in their depth" {
    try NestedComparisonWork.expectLinear(.{
        .declarations = nested_dispatching_applications,
        .opening = "L.V([",
        .closing = "])",
        .leaf = "\"x\"",
        .second_leaf = "1.U8",
        .tagged = false,
    });
}

test "comparing nested tags of a type parameter checks work linear in their depth" {
    try NestedComparisonWork.expectLinear(.{ .opening = "(x, ", .closing = ")" });
}

test "comparing nested lists checks work linear in their depth" {
    try NestedComparisonWork.expectLinear(.{ .opening = "[", .closing = "]", .tagged = false });
}

test "comparing nested lists of records checks work linear in their depth" {
    try NestedComparisonWork.expectLinear(.{ .opening = "{ f: [", .closing = "] }", .tagged = false });
}

test "methods on open rows - an annotated row variable carries only its where clause" {
    try checkTypesModule(
        \\anno_foo : { id : U64, ..r }, { id : U64, ..r } -> Bool
        \\anno_foo = |l, r| l.foo(r)
    , .fail_with,
        \\**Missing Method**
        \\This `foo` method can't be called on this value, because its type is a record with `..r` in it.
        \\```roc
        \\anno_foo = |l, r| l.foo(r)
        \\```
        \\                    ^^^
        \\
        \\The value's type is:
        \\
        \\    { id: U64, ..r }
        \\
        \\The `..r` means a caller can pass any type that has these fields, such as a nominal type, and it doesn't necessarily have a `foo` method.
        \\
        \\**Hint:** Require `foo` on `r` in the type annotation's `where` clause.
        \\
        \\
    );
}

test "methods on open rows - a record a function compared cannot become a nominal type" {
    try checkTypesModule(open_row_tagged_decls ++
        \\eq_only = |a, b| {
        \\    left = { id: a }
        \\    right = { id: b }
        \\    (left == right, (left, right))
        \\}
        \\pair : (Tagged, Tagged)
        \\pair = eq_only(1, 2).1
    , .fail_with,
        \\**Type Mismatch**
        \\This expression is used in an unexpected way.
        \\```roc
        \\pair = eq_only(1, 2).1
        \\```
        \\       ^^^^^^^^^^^^^^^
        \\
        \\It has the type:
        \\
        \\    ({ id: d }, { id: d })
        \\      where [
        \\        d.from_numeral : Numeral -> Try(d, [InvalidNumeral(Str)]),
        \\        d.is_eq : d, d -> Bool,
        \\      ]
        \\
        \\But the annotation says it should be:
        \\
        \\    (Tagged, Tagged)
        \\
        \\The function that built this record compared or hashed it as a plain record, so it can't become `Tagged`.
        \\
        \\**Hint:** If you want `Tagged`, you can write `Tagged.{ ... }` instead of `{ ... }` where this record is built, so the function compares it as `Tagged`. You can also give the function that builds it a type annotation that says it's `Tagged`.
        \\
        \\
    );
}

test "methods on open rows - a row variable joining a built record leaves it plain" {
    try checkTypesModule(open_row_tagged_decls ++
        \\keep_eq = |r, n| {
        \\    other = if n == 0 r else { id: n }
        \\    (r == other, other)
        \\}
        \\kept = keep_eq(one, 2)
    , .fail_with,
        \\**Type Mismatch**
        \\The first argument being passed to this function has the wrong type.
        \\```roc
        \\kept = keep_eq(one, 2)
        \\```
        \\               ^^^
        \\
        \\This argument has the type:
        \\
        \\    Tagged
        \\
        \\But `keep_eq` needs the first argument to be:
        \\
        \\    { id: a }
        \\      where [
        \\        a.from_numeral : Numeral -> Try(a, [InvalidNumeral(Str)]),
        \\        a.is_eq : a, a -> Bool,
        \\      ]
        \\
        \\The function that built this record compared or hashed it as a plain record, so it can't become `Tagged`.
        \\
        \\**Hint:** If you want `Tagged`, you can write `Tagged.{ ... }` instead of `{ ... }` where this record is built, so the function compares it as `Tagged`. You can also give the function that builds it a type annotation that says it's `Tagged`.
        \\
        \\
    );
}

test "methods on open rows - an annotation decides a built record before it is compared" {
    const source = open_row_tagged_decls ++
        \\make_pair : U64, U64 -> (Bool, Tagged)
        \\make_pair = |a, b| {
        \\    left = { id: a }
        \\    right = { id: b }
        \\    (left == right, left)
        \\}
    ;
    var test_env = try TestEnv.init("Test", source);
    defer test_env.deinit();
    try test_env.assertNoErrors();
}

test "methods on open rows - a held method a bounded result row cannot supply is a missing method" {
    var test_env = try TestEnv.init("Test",
        \\g : U64 -> [T]
        \\g = |n| if n == 0 1 + 2 else T
    );
    defer test_env.deinit();
    try test_env.assertTypeErrorTitles(&.{ "Type Mismatch", "Missing Method" });
}

test "methods on open rows - a held comparison joining a bounded result row is the plain union's" {
    var test_env = try TestEnv.init("Test",
        \\g : U64 -> [T, U]
        \\g = |n| {
        \\    v = if n == 0 T else U
        \\    if v == T v else U
        \\}
    );
    defer test_env.deinit();
    try test_env.assertNoErrors();
}

test "issue 14495: a single pattern in parentheses is just that pattern" {
    try checkTypesModuleDefs(
        \\param = |(x)| Str.concat(x, "")
        \\nested = |((x, (y)))| (Str.concat(x, ""), Str.concat(y, ""))
        \\branch = |item| match item {
        \\    One(("" as x)) => x
        \\    One((x)) => Str.concat(x, "")
        \\}
        \\assigned = {
        \\    (x) = "text"
        \\    x
        \\}
    , &.{
        .{ .def = "param", .expected = "Str -> Str" },
        .{ .def = "nested", .expected = "(Str, Str) -> (Str, Str)" },
        .{ .def = "branch", .expected = "[One(Str)] -> Str" },
        .{ .def = "assigned", .expected = "Str" },
    });
}
