//! What each compiler-derived method of a top-level type needs from its
//! callers, as the checked module records it (design.md "Derived Method
//! Needs").

const std = @import("std");
const TestEnv = @import("TestEnv.zig");

const testing = std.testing;

/// Each recorded entry as its method's name, its needs' kinds and method
/// names, and the type holding the parameters and then every type the needs
/// name.
fn expectNeeds(source: []const u8, expected: []const u8) TestEnv.TestEnvError!void {
    var env = try TestEnv.initRecordingDerivedNeeds("Test", source);
    defer env.deinit();
    try env.assertNoErrors();
    const module_env = env.module_env;
    const idents = module_env.getIdentStoreConst();

    var out: std.ArrayListUnmanaged(u8) = .empty;
    defer out.deinit(testing.allocator);
    for (module_env.derived_method_needs.items()) |entry| {
        const pattern = module_env.store.getPattern(module_env.store.getDef(entry.def()).pattern);
        try out.print(testing.allocator, "{s}", .{idents.getText(pattern.assign.ident)});
        if (!entry.isAvailable()) {
            try out.appendSlice(testing.allocator, ": unavailable\n");
            continue;
        }
        try out.print(testing.allocator, " {d}", .{entry.parameters_len});
        for (module_env.derivedMethodNeedItems(entry)) |need| {
            try out.print(testing.allocator, " {s}", .{@tagName(need.kind())});
            switch (need.kind()) {
                .method, .dict_key, .format => try out.print(testing.allocator, ".{s}", .{idents.getText(need.method())}),
                .payload, .payload_row => {},
            }
        }
        try env.type_writer.write(entry.rootVar(), .one_line);
        try out.print(testing.allocator, ": {s}\n", .{env.type_writer.get()});
    }
    try testing.expectEqualStrings(expected, out.items);
}

test "a derived is_eq needs is_eq of a parameter its type does not store, as comparing a value does" {
    try expectNeeds(
        \\Test :: [].{
        \\    Tagged(a) :: { name : Str }.{
        \\        is_eq : _
        \\    }
        \\}
    ,
        \\Test.Tagged.is_eq 1 method.is_eq: a, a, (a, a -> Bool) -> {}
        \\
    );
}

test "a derived is_eq needs is_eq of a parameter its type stores" {
    try expectNeeds(
        \\Test :: [].{
        \\    Tagged(a) :: { name : Str, extra : List(a) }.{
        \\        is_eq : _
        \\    }
        \\}
    ,
        \\Test.Tagged.is_eq 1 method.is_eq method.is_eq: item, item, (item, item -> Bool), item, (item, item -> Bool) -> {}
        \\
    );
}

test "a derived encoder_for needs what a stored type's own encoder_for needs" {
    try expectNeeds(
        \\Test :: [].{
        \\    Inner(b) :: { b : b }.{
        \\        encoder_for : encoding -> (Inner(b), state -> Try(state, err))
        \\            where [encoding.encode_str : Str, state -> Try(state, err), b.weird : b -> Str]
        \\        encoder_for = |_encoding| {
        \\            Encoding : encoding
        \\            |inner, state| Encoding.encode_str(inner.b.weird(), state)
        \\        }
        \\    }
        \\
        \\    Outer(a) :: Box(Inner(a)).{
        \\        encoder_for : _
        \\    }
        \\}
    ,
        \\Test.Outer.encoder_for 4 method.weird method.encode_str: b, encoding, state, err, b, (b -> Str), encoding, (Str, state -> Try(state, err)) -> {}
        \\
    );
}

test "a derived is_eq needs what a stored type's own is_eq needs" {
    try expectNeeds(
        \\Test :: [].{
        \\    Inner(b) :: { b : b }.{
        \\        is_eq : Inner(b), Inner(b) -> Bool where [b.weird : b -> Str]
        \\        is_eq = |x, y| x.b.weird() == y.b.weird()
        \\    }
        \\
        \\    Outer(a) :: { inner : Inner(a) }.{
        \\        is_eq : _
        \\    }
        \\}
    ,
        \\Test.Outer.is_eq 1 method.weird method.is_eq: b, b, (b -> Str), b, (b, b -> Bool) -> {}
        \\
    );
}

test "a derived to_hash needs to_hash of a parameter its type stores" {
    try expectNeeds(
        \\Test :: [].{
        \\    Tagged(a) :: { extra : a }.{
        \\        to_hash : _
        \\    }
        \\}
    ,
        \\Test.Tagged.to_hash 1 method.to_hash: a, a, (a, Hasher -> Hasher) -> {}
        \\
    );
}

test "a derived encoder_for needs the codec of a parameter its type stores" {
    try expectNeeds(
        \\Test :: [].{
        \\    Tagged(a) :: { name : Str, extra : a }.{
        \\        encoder_for : _
        \\    }
        \\}
    ,
        \\Test.Tagged.encoder_for 4 format.encode_record format.rename_field format.encode_str method.encoder_for: a, b, c, d, b, b, b, a, (b -> (a, c -> Try(c, d))) -> {}
        \\
    );
}

test "a derived encoder_for needs only format methods when its type stores no parameter" {
    try expectNeeds(
        \\Test :: [].{
        \\    Tagged(a) :: { name : Str }.{
        \\        encoder_for : _
        \\    }
        \\}
    ,
        \\Test.Tagged.encoder_for 4 format.encode_record format.rename_field format.encode_str: _a, b, _arg, _arg2, b, b, b -> {}
        \\
    );
}

test "a derived encoder_for needs the key codec of a dict's keys" {
    try expectNeeds(
        \\Test :: [].{
        \\    Counts(k) :: { counts : Dict(k, U64) }.{
        \\        encoder_for : _
        \\    }
        \\}
    ,
        \\Test.Counts.encoder_for 4 format.encode_record format.rename_field format.encode_dict dict_key.encoder_for format.encode_u64: k, a, b, c, a, a, a, k, (a -> (k, b -> Try(b, c))), a -> {}
        \\
    );
}

test "a derived encoder_for that stores a custom codec for one format fixes the format" {
    try expectNeeds(
        \\Test :: [].{
        \\    Shout :: [Shout].{
        \\        encode_str : Str, List(U8) -> Try(List(U8), [])
        \\        encode_str = |_, state| Ok(state)
        \\    }
        \\
        \\    Loud :: { text : Str }.{
        \\        encoder_for : Shout -> (Loud, List(U8) -> Try(List(U8), []))
        \\        encoder_for = |_| |_, state| Ok(state)
        \\    }
        \\
        \\    Message(a) :: Box(Loud).{
        \\        encoder_for : _
        \\    }
        \\}
    ,
        \\Test.Message.encoder_for 4: _a, Test.Shout, List(U8), [] -> {}
        \\
    );
}

test "a derived codec needs the codec of an open row its type stores" {
    try expectNeeds(
        \\Test :: [].{
        \\    Tags(others) :: [Known, ..others].{
        \\        encoder_for : _
        \\    }
        \\
        \\    Fields(others) :: { known : Str, ..others }.{
        \\        parser_for : _
        \\    }
        \\}
    ,
        \\Test.Tags.encoder_for 4 format.encode_tag method.encoder_for: others, a, b, c, a, others, (a -> (others, b -> Try(b, c))) -> {}
        \\Test.Fields.parser_for 4 format.parse_record_start format.parse_record_field format.parse_record_after_field format.skip_record_field format.rename_field format.missing_field format.parse_str method.parser_for: others, a, b, c, a, a, a, a, a, a, a, others, (a -> (b -> Try({ rest: b, value: others }, c))) -> {}
        \\
    );
}

test "a derived parser_for needs is_eq and to_hash of a set's items" {
    try expectNeeds(
        \\Test :: [].{
        \\    Unique(a) :: { items : Set(a) }.{
        \\        parser_for : _
        \\    }
        \\}
    ,
        \\Test.Unique.parser_for 4 format.parse_record_start format.parse_record_field format.parse_record_after_field format.skip_record_field format.rename_field format.missing_field format.parse_list_start format.parse_list_next format.parse_list_after_item method.is_eq method.to_hash method.parser_for: a, b, c, d, b, b, b, b, b, b, b, b, b, a, (a, a -> Bool), a, (a, Hasher -> Hasher), a, (b -> (c -> Try({ rest: c, value: a }, d))) -> {}
        \\
    );
}

test "a derived parser_for needs is_eq and to_hash of what a set's records hold" {
    try expectNeeds(
        \\Test :: [].{
        \\    Unique(a) :: { items : Set({ x : a }) }.{
        \\        parser_for : _
        \\    }
        \\}
    ,
        \\Test.Unique.parser_for 4 format.parse_record_start format.parse_record_field format.parse_record_after_field format.skip_record_field format.rename_field format.missing_field format.parse_list_start format.parse_list_next format.parse_list_after_item method.is_eq method.parser_for method.to_hash: a, b, c, d, b, b, b, b, b, b, b, b, b, a, (a, a -> Bool), a, (b -> (c -> Try({ rest: c, value: a }, d))), a, (a, Hasher -> Hasher) -> {}
        \\
    );
}

test "a derived codec no caller can satisfy is unavailable" {
    try expectNeeds(
        \\Test :: [].{
        \\    Shout :: [Shout].{
        \\        encode_str : Str, List(U8) -> Try(List(U8), [])
        \\        encode_str = |_, state| Ok(state)
        \\    }
        \\
        \\    Loud :: { text : Str }.{
        \\        encoder_for : Shout -> (Loud, List(U8) -> Try(List(U8), []))
        \\        encoder_for = |_| |_, state| Ok(state)
        \\    }
        \\
        \\    Pair :: { text : Str, loud : Loud }.{
        \\        encoder_for : _
        \\    }
        \\
        \\    Job :: { name : Str, run : Str -> Str }.{
        \\        encoder_for : _
        \\    }
        \\}
    ,
        \\Test.Pair.encoder_for: unavailable
        \\Test.Job.encoder_for: unavailable
        \\
    );
}

test "a derived map records the payloads it chooses among" {
    try expectNeeds(
        \\Test :: [].{
        \\    Slot(a) :: [Full(a), Named(Str), Empty].{
        \\        map : _
        \\    }
        \\}
    ,
        \\Test.Slot.map 1 payload payload: a, a, Str -> {}
        \\
    );
}

test "a method derived in a function body records no needs" {
    try expectNeeds(
        \\Test :: [].{
        \\    run : {} -> Bool
        \\    run = |_| {
        \\        Local :: { name : Str }.{
        \\            is_eq : _
        \\        }
        \\        Local.{ name: "a" } == Local.{ name: "a" }
        \\    }
        \\}
    , "");
}

test "a module that is not asked for its derived methods' needs records none" {
    var env = try TestEnv.init("Test",
        \\Test :: [].{
        \\    Tagged(a) :: { extra : a }.{
        \\        is_eq : _
        \\    }
        \\}
    );
    defer env.deinit();
    try env.assertNoErrors();
    try testing.expectEqual(0, env.module_env.derived_method_needs.items().len);
}
