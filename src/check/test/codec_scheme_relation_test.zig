//! A generated-codec relation that reaches a definition's quantified variables
//! is a template its uses copy: finalization validates it on a private
//! instance, so the definition's scheme is exactly what its uses instantiated,
//! and every use owns its own state and error row (design.md "Parked Codec
//! Relations Validate A Private Instance").
const std = @import("std");
const can = @import("can");
const ModuleEnv = can.ModuleEnv;

const TestEnv = @import("TestEnv.zig");

const prelude =
    \\
    \\Format := [Default].{
    \\    parse_u64 : Format, U64 -> Try({ value : U64, rest : U64 }, [Negative])
    \\    parse_u64 = |_, _state| Err(Negative)
    \\
    \\    encode_u64 : U64, U64 -> Try(U64, [Overflow])
    \\    encode_u64 = |value, state| Ok(state + value)
    \\}
    \\
    \\Wide : [Negative, Reset(Str)]
    \\
    \\any_parser = |_| U64.parser_for(Format.Default)
    \\
;

test "an unannotated parser definition keeps its state and error row quantified" {
    var env = try TestEnv.init("Test", prelude);
    defer env.deinit();
    try env.assertNoErrors();
    try env.assertDefType("any_parser", "_arg -> (a -> Try({ rest: a, value: U64 }, _b))");
}

test "an unannotated encoder definition keeps its state and error row quantified" {
    var env = try TestEnv.init("Test", prelude ++
        \\any_encoder = |_| U64.encoder_for(Format.Default)
    );
    defer env.deinit();
    try env.assertNoErrors();
    try env.assertDefType("any_encoder", "_arg -> (U64, a -> Try(a, _b))");
}

test "a definition forwarding a parser keeps the forwarded relation quantified" {
    var env = try TestEnv.init("Test", prelude ++
        \\forwarding = |x| any_parser(x)
    );
    defer env.deinit();
    try env.assertNoErrors();
    try env.assertDefType("forwarding", "_arg -> (a -> Try({ rest: a, value: U64 }, _b))");
}

test "two calls cannot change one format's parser error type" {
    var env = try TestEnv.init("Test", prelude ++
        \\both = |{}| {
        \\    narrow : U64 -> Try({ value : U64, rest : U64 }, [Negative])
        \\    narrow = any_parser({})
        \\    wide : U64 -> Try({ value : U64, rest : U64 }, Wide)
        \\    wide = any_parser({})
        \\    (narrow, wide)
        \\}
    );
    defer env.deinit();
    try env.assertOneTypeError("Parser Error Type Mismatch");
}

test "each use validates its own state against the format" {
    var env = try TestEnv.init("Test", prelude ++
        \\parse_text : Str -> Try({ value : U64, rest : Str }, [Negative])
        \\parse_text = any_parser({})
    );
    defer env.deinit();
    try env.assertOneTypeError("Type Mismatch");
}

test "each use validates its own error row against the format" {
    var env = try TestEnv.init("Test", prelude ++
        \\other = |{}| {
        \\    parse : U64 -> Try({ value : U64, rest : U64 }, [Other])
        \\    parse = any_parser({})
        \\    match parse(7) {
        \\        Ok(_) => "ok"
        \\        Err(Other) => "other"
        \\    }
        \\}
    );
    defer env.deinit();
    try env.assertOneTypeError("Parser Error Type Mismatch");
}

test "a relation no type can satisfy is reported without any use" {
    var env = try TestEnv.init("Test",
        \\
        \\Empty := [Default].{}
        \\
        \\any_parser = |_| U64.parser_for(Empty.Default)
    );
    defer env.deinit();
    try env.assertOneTypeError("Missing Method");
}

test "a body cannot deliver an annotation's rigid state" {
    var env = try TestEnv.init("Test", prelude ++
        \\promised : {} -> (s -> Try({ value : U64, rest : s }, [Negative]))
        \\promised = |_| U64.parser_for(Format.Default)
    );
    defer env.deinit();
    try env.assertOneTypeError("Type Mismatch");
}

test "a body cannot deliver an annotation's rigid error row" {
    var env = try TestEnv.init("Test", prelude ++
        \\promised : {} -> (U64 -> Try({ value : U64, rest : U64 }, e))
        \\promised = |_| U64.parser_for(Format.Default)
    );
    defer env.deinit();
    try env.assertOneTypeError("Parser Error Type Mismatch");
}

test "a relation reaching a polymorphic constant determines only its own instance" {
    // `seeds`'s item type carries no requirement, so `seeds` quantifies it
    // (design.md "Polymorphic Constants") and the relation decides the
    // instance `parse_seed` reads.
    var env = try TestEnv.init("Test", prelude ++
        \\seeds = []
        \\
        \\first : List(item) -> item
        \\first = |_| crash "first"
        \\
        \\parse_seed = |_| U64.parser_for(Format.Default)(first(seeds))
    );
    defer env.deinit();
    try env.assertNoErrors();
    try env.assertDefType("seeds", "List(_a)");
}

test "a relation whose state is known validates at its boundary" {
    var env = try TestEnv.init("Test", prelude ++
        \\known = |state| {
        \\    typed : U64
        \\    typed = state
        \\    U64.parser_for(Format.Default)(typed)
        \\}
    );
    defer env.deinit();
    try env.assertNoErrors();
    try env.assertDefType("known", "U64 -> Try({ rest: U64, value: U64 }, [Negative])");
}

test "a local nothing calls still relates the enclosing variable it captures" {
    var env = try TestEnv.init("Test", prelude ++
        \\unused_local = |state| {
        \\    _local = |_| U64.parser_for(Format.Default)(state)
        \\    1
        \\}
        \\
        \\at_text = unused_local("text")
    );
    defer env.deinit();
    try env.assertOneTypeError("Type Mismatch");
}

test "a local read but never called still relates the enclosing variable it captures" {
    var env = try TestEnv.init("Test", prelude ++
        \\read_local = |state| {
        \\    local = |_| U64.parser_for(Format.Default)(state)
        \\    _ = local
        \\    1
        \\}
        \\
        \\at_text = read_local("text")
    );
    defer env.deinit();
    try env.assertOneTypeError("Type Mismatch");
}

test "a local nothing calls accepts the enclosing variable at the format's state" {
    var env = try TestEnv.init("Test", prelude ++
        \\unused_local = |state| {
        \\    _local = |_| U64.parser_for(Format.Default)(state)
        \\    1
        \\}
        \\
        \\at_state = |{}| {
        \\    state : U64
        \\    state = 3
        \\    unused_local(state)
        \\}
    );
    defer env.deinit();
    try env.assertNoErrors();
}

const forwarding_prelude =
    \\
    \\Fields := [Default].{
    \\    rename_field : Fields, Str -> Str
    \\    rename_field = |_, name| name
    \\
    \\    encode_record = |state, _, write_fields| write_fields(state, |field_state, _name, write_value| write_value(field_state))
    \\
    \\    encode_str : Str, s -> Try(s, []) where [s.add : s, Str -> s]
    \\    encode_str = |value, state| Ok(state.add(value))
    \\}
    \\
    \\Log := [Log(Str)].{
    \\    add : Log, Str -> Log
    \\    add = |log, _| log
    \\}
    \\
    \\encode : v, s -> Try(s, []) where [v.encoder_for : Fields -> (v, s -> Try(s, []))]
    \\encode = |v, st| {
    \\    V : v
    \\    V.encoder_for(Fields.Default)(v, st)
    \\}
    \\
    \\unused_encoder = |start| {
    \\    _inner = |_| encode({ z: "k" }, start)
    \\    3.U64
    \\}
    \\
    \\nested_unused_encoder = |start| {
    \\    middle : b -> U64 where [b.encoder_for : Fields -> (b, Log -> Try(Log, []))]
    \\    middle = |y| {
    \\        _inner = |_| encode({ y, z: "k" }, start)
    \\        3
    \\    }
    \\    middle("a")
    \\}
    \\
;

test "a local nothing calls relates the enclosing variable through a helper's requirement" {
    var accepted = try TestEnv.init("Test", forwarding_prelude ++
        \\main = unused_encoder(Log.Log("s"))
    );
    defer accepted.deinit();
    try accepted.assertNoErrors();

    var rejected = try TestEnv.init("Test", forwarding_prelude ++
        \\main = unused_encoder(5.U64)
    );
    defer rejected.deinit();
    try rejected.assertOneTypeError("Missing Method");
}

test "a local nothing calls relates an enclosing variable around an annotated function" {
    var accepted = try TestEnv.init("Test", forwarding_prelude ++
        \\main = nested_unused_encoder(Log.Log("s"))
    );
    defer accepted.deinit();
    try accepted.assertNoErrors();

    var rejected = try TestEnv.init("Test", forwarding_prelude ++
        \\main = nested_unused_encoder(5.U64)
    );
    defer rejected.deinit();
    // `y`'s declared encoder writes a `Log`, not the `U64`. `z` needs the
    // `U64` to have `add` in `middle` itself and again in its one use.
    try rejected.assertTypeErrorTitles(&.{ "Missing Method", "Missing Method", "Missing Method" });
}

const inferred_input =
    \\describe = |x| {
    \\    middle = |y| encode({ x, y }, Log.Log("s"))
    \\    match middle(Str.concat("m", "n")) { Ok(_) => 3.U64 }
    \\}
    \\
;

test "a local whose input is inferred relates the enclosing variable at each of its uses" {
    var accepted = try TestEnv.init("Test", forwarding_prelude ++ inferred_input ++
        \\main = describe("x")
    );
    defer accepted.deinit();
    try accepted.assertNoErrors();

    var rejected = try TestEnv.init("Test", forwarding_prelude ++ inferred_input ++
        \\main = describe(5.U64)
    );
    defer rejected.deinit();
    try rejected.assertOneTypeError("Missing Method");
}

/// The codec requirements of the definition `name` that its uses only validate,
/// and those they supply evidence for.
const Requirements = struct { validation_only: usize = 0, evidence: usize = 0 };

fn requirementsOf(env: *const TestEnv, name: []const u8) error{TestUnexpectedResult}!Requirements {
    const module_env = env.module_env;
    const pattern = for (module_env.store.sliceDefs(module_env.all_defs)) |def_idx| {
        const pattern = module_env.store.getDef(def_idx).pattern;
        const ident = module_env.store.getPattern(pattern).assign.ident;
        if (std.mem.eql(u8, module_env.getIdent(ident), name)) break pattern;
    } else return error.TestUnexpectedResult;
    var found: Requirements = .{};
    for (module_env.bindingSchemeCodecRequirementsForNode(ModuleEnv.nodeIdxFrom(pattern))) |requirement| {
        if (requirement.validation_only != 0) found.validation_only += 1 else found.evidence += 1;
    }
    return found;
}

test "an enclosing scheme takes evidence only for the relation a use hands on" {
    var env = try TestEnv.init("Test", prelude ++
        \\unused_local = |state| {
        \\    _local = |_| U64.parser_for(Format.Default)(state)
        \\    1
        \\}
        \\
        \\used_local = |state| {
        \\    local = |_| U64.parser_for(Format.Default)(state)
        \\    local({})
        \\}
    );
    defer env.deinit();
    try env.assertNoErrors();
    try std.testing.expectEqual(Requirements{ .validation_only = 1, .evidence = 0 }, try requirementsOf(&env, "unused_local"));
    try std.testing.expectEqual(Requirements{ .validation_only = 1, .evidence = 1 }, try requirementsOf(&env, "used_local"));
}

const recursive_locals =
    \\ping = |n, state| {
    \\    _local = |_| U64.parser_for(Format.Default)(state)
    \\    if n == 0 0.U64 else pong(n - 1, state)
    \\}
    \\
    \\pong = |n, state| ping(n, state) + 1
    \\
    \\tick = |n, state| {
    \\    local = |_| U64.parser_for(Format.Default)(state)
    \\    if n == 0 local({}) else tock(n - 1, state)
    \\}
    \\
    \\tock = |n, state| tick(n, state)
    \\
;

test "recursive definitions share evidence only for a relation one of them reads" {
    var env = try TestEnv.init("Test", prelude ++ recursive_locals);
    defer env.deinit();
    try env.assertNoErrors();
    for ([_][]const u8{ "ping", "pong" }) |name| {
        const found = try requirementsOf(&env, name);
        try std.testing.expectEqual(0, found.evidence);
        try std.testing.expect(found.validation_only > 0);
    }
    for ([_][]const u8{ "tick", "tock" }) |name| {
        try std.testing.expect((try requirementsOf(&env, name)).evidence > 0);
    }
}

test "a use of a recursive definition validates a relation only another member holds" {
    var env = try TestEnv.init("Test", prelude ++ recursive_locals ++
        \\main = pong(2.U64, "text")
    );
    defer env.deinit();
    try env.assertOneTypeError("Type Mismatch");
}

test "a local function that calls the recursive one around it needs no context for a relation uses only validate" {
    var env = try TestEnv.init("Test", prelude ++
        \\host = |seed| {
        \\    spin = |n, states| {
        \\        _local = |_| match states {
        \\            [state, ..] => Ok(U64.parser_for(Format.Default)(state))
        \\            [] => Err(NoState)
        \\        }
        \\        again = |m| spin(m - 1, []) + 1
        \\        if n == 0 0.U64 else again(n)
        \\    }
        \\    spin(3.U64, [seed])
        \\}
    );
    defer env.deinit();
    try env.assertNoErrors();
    // `spin` and `again`. `_local` captures `states`.
    try std.testing.expectEqual(@as(usize, 2), env.checker.promotedLocalProcedures().len);
}
