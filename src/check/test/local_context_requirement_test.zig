//! Tests for the requirements a type declared in a function body inherits from
//! that function's `where` clause: each use of the function checks them at its
//! own types and reports a failure once (design.md "Body-Local Type Context").

const TestEnv = @import("./TestEnv.zig");

test "a use whose type has the required method is accepted" {
    const source =
        \\Thing := [Thing(Str)].{
        \\    label : () -> Str
        \\    label = || "label"
        \\}
        \\
        \\describe : a -> (Str -> Try(Str, [])) where [a.label : () -> Str]
        \\describe = |_x| {
        \\    Local := [Default].{
        \\        rename_field : Local, Str -> Str
        \\        rename_field = |_, name| name
        \\
        \\        encode_record_start = |state, _| Ok({ container: {}, rest: state })
        \\
        \\        encode_record_field = |_, state, _name| Ok({ container: {}, rest: state })
        \\
        \\        encode_record_end = |_, state| Ok(state)
        \\
        \\        encode_str = |value, state| {
        \\            Outer : a
        \\            Ok(Str.concat(Str.concat(state, value), Outer.label()))
        \\        }
        \\    }
        \\
        \\    encode : v, Str -> Try(Str, []) where [v.encoder_for : Local -> (v, Str -> Try(Str, []))]
        \\    encode = |v, st| {
        \\        V : v
        \\        V.encoder_for(Local.Default)(v, st)
        \\    }
        \\
        \\    |st| encode({ name: "hi" }, st)
        \\}
        \\
        \\x = describe(Thing.Thing("t"))
    ;
    var test_env = try TestEnv.init("Test", source);
    defer test_env.deinit();
    try test_env.assertNoErrors();
}

test "a generic caller hands its own requirement on" {
    const source =
        \\Thing := [Thing(Str)].{
        \\    label : () -> Str
        \\    label = || "label"
        \\}
        \\
        \\describe : a -> (Str -> Try(Str, [])) where [a.label : () -> Str]
        \\describe = |_x| {
        \\    Local := [Default].{
        \\        rename_field : Local, Str -> Str
        \\        rename_field = |_, name| name
        \\
        \\        encode_record_start = |state, _| Ok({ container: {}, rest: state })
        \\
        \\        encode_record_field = |_, state, _name| Ok({ container: {}, rest: state })
        \\
        \\        encode_record_end = |_, state| Ok(state)
        \\
        \\        encode_str = |value, state| {
        \\            Outer : a
        \\            Ok(Str.concat(Str.concat(state, value), Outer.label()))
        \\        }
        \\    }
        \\
        \\    encode : v, Str -> Try(Str, []) where [v.encoder_for : Local -> (v, Str -> Try(Str, []))]
        \\    encode = |v, st| {
        \\        V : v
        \\        V.encoder_for(Local.Default)(v, st)
        \\    }
        \\
        \\    |st| encode({ name: "hi" }, st)
        \\}
        \\
        \\via : b -> (Str -> Try(Str, [])) where [b.label : () -> Str]
        \\via = |b| describe(b)
        \\
        \\x = via(Thing.Thing("t"))
    ;
    var test_env = try TestEnv.init("Test", source);
    defer test_env.deinit();
    try test_env.assertNoErrors();
}

test "a use whose type lacks the required method is reported once" {
    const source =
        \\Thing := [Thing(Str)].{
        \\    label : () -> Str
        \\    label = || "label"
        \\}
        \\
        \\describe : a -> (Str -> Try(Str, [])) where [a.label : () -> Str]
        \\describe = |_x| {
        \\    Local := [Default].{
        \\        rename_field : Local, Str -> Str
        \\        rename_field = |_, name| name
        \\
        \\        encode_record_start = |state, _| Ok({ container: {}, rest: state })
        \\
        \\        encode_record_field = |_, state, _name| Ok({ container: {}, rest: state })
        \\
        \\        encode_record_end = |_, state| Ok(state)
        \\
        \\        encode_str = |value, state| {
        \\            Outer : a
        \\            Ok(Str.concat(Str.concat(state, value), Outer.label()))
        \\        }
        \\    }
        \\
        \\    encode : v, Str -> Try(Str, []) where [v.encoder_for : Local -> (v, Str -> Try(Str, []))]
        \\    encode = |v, st| {
        \\        V : v
        \\        V.encoder_for(Local.Default)(v, st)
        \\    }
        \\
        \\    |st| encode({ name: "hi" }, st)
        \\}
        \\
        \\x = describe(1.U64)
    ;
    var test_env = try TestEnv.init("Test", source);
    defer test_env.deinit();
    try test_env.assertOneTypeError("Missing Method");
}

test "a literal argument lacking the required method is reported once" {
    const source =
        \\Thing := [Thing(Str)].{
        \\    label : () -> Str
        \\    label = || "label"
        \\}
        \\
        \\describe : a -> (Str -> Try(Str, [])) where [a.label : () -> Str]
        \\describe = |_x| {
        \\    Local := [Default].{
        \\        rename_field : Local, Str -> Str
        \\        rename_field = |_, name| name
        \\
        \\        encode_record_start = |state, _| Ok({ container: {}, rest: state })
        \\
        \\        encode_record_field = |_, state, _name| Ok({ container: {}, rest: state })
        \\
        \\        encode_record_end = |_, state| Ok(state)
        \\
        \\        encode_str = |value, state| {
        \\            Outer : a
        \\            Ok(Str.concat(Str.concat(state, value), Outer.label()))
        \\        }
        \\    }
        \\
        \\    encode : v, Str -> Try(Str, []) where [v.encoder_for : Local -> (v, Str -> Try(Str, []))]
        \\    encode = |v, st| {
        \\        V : v
        \\        V.encoder_for(Local.Default)(v, st)
        \\    }
        \\
        \\    |st| encode({ name: "hi" }, st)
        \\}
        \\
        \\x = describe(1)
    ;
    var test_env = try TestEnv.init("Test", source);
    defer test_env.deinit();
    try test_env.assertOneTypeError("Missing Method");
}

test "only the rejected use of two is reported" {
    const source =
        \\Thing := [Thing(Str)].{
        \\    label : () -> Str
        \\    label = || "label"
        \\}
        \\
        \\describe : a -> (Str -> Try(Str, [])) where [a.label : () -> Str]
        \\describe = |_x| {
        \\    Local := [Default].{
        \\        rename_field : Local, Str -> Str
        \\        rename_field = |_, name| name
        \\
        \\        encode_record_start = |state, _| Ok({ container: {}, rest: state })
        \\
        \\        encode_record_field = |_, state, _name| Ok({ container: {}, rest: state })
        \\
        \\        encode_record_end = |_, state| Ok(state)
        \\
        \\        encode_str = |value, state| {
        \\            Outer : a
        \\            Ok(Str.concat(Str.concat(state, value), Outer.label()))
        \\        }
        \\    }
        \\
        \\    encode : v, Str -> Try(Str, []) where [v.encoder_for : Local -> (v, Str -> Try(Str, []))]
        \\    encode = |v, st| {
        \\        V : v
        \\        V.encoder_for(Local.Default)(v, st)
        \\    }
        \\
        \\    |st| encode({ name: "hi" }, st)
        \\}
        \\
        \\x = describe(Thing.Thing("t"))
        \\
        \\y = describe(2.U64)
    ;
    var test_env = try TestEnv.init("Test", source);
    defer test_env.deinit();
    try test_env.assertOneTypeError("Missing Method");
}

test "only the missing one of two required methods is reported" {
    const source =
        \\Thing := [Thing(Str)].{
        \\    label : () -> Str
        \\    label = || "label"
        \\}
        \\
        \\describe : a -> (Str -> Try(Str, [])) where [a.label : () -> Str, a.nope : () -> Str]
        \\describe = |_x| {
        \\    Local := [Default].{
        \\        rename_field : Local, Str -> Str
        \\        rename_field = |_, name| name
        \\
        \\        encode_record_start = |state, _| Ok({ container: {}, rest: state })
        \\
        \\        encode_record_field = |_, state, _name| Ok({ container: {}, rest: state })
        \\
        \\        encode_record_end = |_, state| Ok(state)
        \\
        \\        encode_str = |value, state| {
        \\            Outer : a
        \\            Ok(Str.concat(Str.concat(state, value), Str.concat(Outer.label(), Outer.nope())))
        \\        }
        \\    }
        \\
        \\    encode : v, Str -> Try(Str, []) where [v.encoder_for : Local -> (v, Str -> Try(Str, []))]
        \\    encode = |v, st| {
        \\        V : v
        \\        V.encoder_for(Local.Default)(v, st)
        \\    }
        \\
        \\    |st| encode({ name: "hi" }, st)
        \\}
        \\
        \\x = describe(Thing.Thing("t"))
    ;
    var test_env = try TestEnv.init("Test", source);
    defer test_env.deinit();
    try test_env.assertOneTypeError("Missing Method");
}

test "a required method of another type is reported once" {
    const source =
        \\Thing := [Thing(Str)].{
        \\    label : () -> Str
        \\    label = || "label"
        \\}
        \\
        \\describe : a -> (Str -> Try(Str, [])) where [a.label : () -> U64]
        \\describe = |_x| {
        \\    Local := [Default].{
        \\        rename_field : Local, Str -> Str
        \\        rename_field = |_, name| name
        \\
        \\        encode_record_start = |state, _| Ok({ container: {}, rest: state })
        \\
        \\        encode_record_field = |_, state, _name| Ok({ container: {}, rest: state })
        \\
        \\        encode_record_end = |_, state| Ok(state)
        \\
        \\        encode_str = |value, state| {
        \\            Outer : a
        \\            Ok(Str.concat(Str.concat(state, value), Outer.label().to_str()))
        \\        }
        \\    }
        \\
        \\    encode : v, Str -> Try(Str, []) where [v.encoder_for : Local -> (v, Str -> Try(Str, []))]
        \\    encode = |v, st| {
        \\        V : v
        \\        V.encoder_for(Local.Default)(v, st)
        \\    }
        \\
        \\    |st| encode({ name: "hi" }, st)
        \\}
        \\
        \\x = describe(Thing.Thing("t"))
    ;
    var test_env = try TestEnv.init("Test", source);
    defer test_env.deinit();
    try test_env.assertOneTypeError("Type Mismatch");
}
