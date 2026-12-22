//! Regression tests for https://github.com/roc-lang/roc/issues/13653: derived
//! encoders and structural equality over tag unions and records with 255 or
//! more tags or fields lower through post-check Monotype under the specializing
//! (`--opt=speed`) strategy. Monotype steps those derivations once per tag or
//! field, so each test has enough of them to exceed an 8-bit step count.

const std = @import("std");
const expectLowersToLir = @import("lower_to_lir_harness.zig").expectLowersToLir;

fn bigEncodedUnionSource(allocator: std.mem.Allocator, tag_count: usize) std.mem.Allocator.Error![]u8 {
    var source: std.ArrayList(u8) = .empty;
    errdefer source.deinit(allocator);
    try source.appendSlice(allocator, "Big := [\n");
    for (1..tag_count + 1) |i| {
        try source.print(allocator, "    T{d},\n", .{i});
    }
    try source.appendSlice(allocator, "].{\n    encoder_for : _\n}\n\n");
    try source.print(allocator,
        \\pick : Str -> Big
        \\pick = |s| if s == "a" T1 else T{d}
        \\
        \\main! = |_args| {{
        \\    echo!(Json.to_str(pick("b")))
        \\    Ok({{}})
        \\}}
        \\
    , .{tag_count});
    return source.toOwnedSlice(allocator);
}

test "issue 13653: a 255-tag union deriving encoder_for lowers" {
    const source = try bigEncodedUnionSource(std.testing.allocator, 255);
    defer std.testing.allocator.free(source);
    try expectLowersToLir(source);
}

test "issue 13653: a 256-tag union deriving encoder_for lowers" {
    const source = try bigEncodedUnionSource(std.testing.allocator, 256);
    defer std.testing.allocator.free(source);
    try expectLowersToLir(source);
}

fn bigRecordSource(allocator: std.mem.Allocator, field_count: usize, comptime use: []const u8) std.mem.Allocator.Error![]u8 {
    var source: std.ArrayList(u8) = .empty;
    errdefer source.deinit(allocator);
    try source.appendSlice(allocator, "big : Str -> { ");
    for (1..field_count + 1) |i| {
        try source.print(allocator, "f{d} : Str, ", .{i});
    }
    try source.appendSlice(allocator, "}\nbig = |s| { ");
    for (1..field_count + 1) |i| {
        try source.print(allocator, "f{d}: s, ", .{i});
    }
    try source.appendSlice(allocator, "}\n\n" ++ use);
    return source.toOwnedSlice(allocator);
}

test "issue 13653: a 256-field record encodes" {
    const source = try bigRecordSource(std.testing.allocator, 256,
        \\main! = |_args| {
        \\    echo!(Json.to_str(big("b")))
        \\    Ok({})
        \\}
        \\
    );
    defer std.testing.allocator.free(source);
    try expectLowersToLir(source);
}

test "issue 13653: a 256-field record compares for equality" {
    const source = try bigRecordSource(std.testing.allocator, 256,
        \\main! = |_args| {
        \\    echo!(if big("a") == big("b") "same" else "different")
        \\    Ok({})
        \\}
        \\
    );
    defer std.testing.allocator.free(source);
    try expectLowersToLir(source);
}
