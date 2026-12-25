//! A where clause is part of the type its annotation generates, so an
//! annotation whose where clause names a type with no spelling declares no
//! type, and nothing is related to it.

const std = @import("std");
const TestEnv = @import("TestEnv.zig");

test "a where clause naming an internal builtin type makes the annotation erroneous" {
    var env = try TestEnv.init("Test",
        \\stamp : r -> Str where [r.encoder_for : Encoding.JsonEncoding -> {}]
        \\stamp = |_| "ok"
        \\
        \\used = stamp({})
    );
    defer env.deinit();
    try env.assertOneCanError("Internal Builtin Type");
    try std.testing.expectEqual(@as(usize, 0), try env.typeProblemCount());
}

test "a use of a local function with an erroneous annotation reports nothing more" {
    var env = try TestEnv.init("Test",
        \\used = {
        \\    f : a, Nope -> {} where [a.m : a -> {}]
        \\    f = |_, _| {}
        \\    f({ x: 1.U64 }, 2.U64)
        \\}
    );
    defer env.deinit();
    try env.assertOneCanError("Undeclared Type");
    try std.testing.expectEqual(@as(usize, 0), try env.typeProblemCount());
}

test "a local function with an erroneous annotation calling itself reports nothing more" {
    var env = try TestEnv.init("Test",
        \\used = {
        \\    f : a, Nope -> {} where [a.m : a -> {}]
        \\    f = |_, y| f({ x: 1.U64 }, y)
        \\    f
        \\}
    );
    defer env.deinit();
    try env.assertOneCanError("Undeclared Type");
    try std.testing.expectEqual(@as(usize, 0), try env.typeProblemCount());
}
