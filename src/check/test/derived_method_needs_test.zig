//! What each compiler-derived method of a top-level type needs from its
//! callers, as the checked module records it (design.md "Derived Method
//! Needs").

const std = @import("std");
const can = @import("can");
const TestEnv = @import("TestEnv.zig");

const ModuleEnv = can.ModuleEnv;
const testing = std.testing;

/// Each recorded entry as its method's name, its needs' kinds and method
/// names, and the type holding the parameters and then every type the needs
/// name.
fn expectNeeds(source: []const u8, expected: []const u8) anyerror!void {
    var env = try TestEnv.init("Test", source);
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

test "a derived is_eq needs nothing of a parameter its type does not store" {
    try expectNeeds(
        \\Test :: [].{
        \\    Tagged(a) :: { name : Str }.{
        \\        is_eq : _
        \\    }
        \\}
    , "");
}

test "a derived is_eq needs is_eq of a parameter its type stores" {
    try expectNeeds(
        \\Test :: [].{
        \\    Tagged(a) :: { name : Str, extra : List(a) }.{
        \\        is_eq : _
        \\    }
        \\}
    , "");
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
    , "");
}

test "a derived to_hash needs to_hash of a parameter its type stores" {
    try expectNeeds(
        \\Test :: [].{
        \\    Tagged(a) :: { extra : a }.{
        \\        to_hash : _
        \\    }
        \\}
    , "");
}

test "a derived encoder_for needs the codec of a parameter its type stores" {
    try expectNeeds(
        \\Test :: [].{
        \\    Tagged(a) :: { name : Str, extra : a }.{
        \\        encoder_for : _
        \\    }
        \\}
    , "");
}

test "a derived encoder_for needs only format methods when its type stores no parameter" {
    try expectNeeds(
        \\Test :: [].{
        \\    Tagged(a) :: { name : Str }.{
        \\        encoder_for : _
        \\    }
        \\}
    , "");
}

test "a derived encoder_for needs the key codec of a dict's keys" {
    try expectNeeds(
        \\Test :: [].{
        \\    Counts(k) :: { counts : Dict(k, U64) }.{
        \\        encoder_for : _
        \\    }
        \\}
    , "");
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
        \\    Message(a) :: { first : a, loud : Loud }.{
        \\        encoder_for : _
        \\    }
        \\}
    , "");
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
    , "");
}

test "a derived parser_for needs is_eq and to_hash of a set's items" {
    try expectNeeds(
        \\Test :: [].{
        \\    Unique(a) :: { items : Set(a) }.{
        \\        parser_for : _
        \\    }
        \\}
    , "");
}

test "a derived codec no caller can satisfy is unavailable" {
    try expectNeeds(
        \\Test :: [].{
        \\    Job :: { name : Str, run : Str -> Str }.{
        \\        encoder_for : _
        \\    }
        \\}
    , "");
}

test "a derived map records the payloads it chooses among" {
    try expectNeeds(
        \\Test :: [].{
        \\    Slot(a) :: [Full(a), Named(Str), Empty].{
        \\        map : _
        \\    }
        \\}
    , "");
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
