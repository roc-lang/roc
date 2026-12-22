//! Tests for the captures canonicalization adds to a top-level `expect`
//! (design.md "Expect Failure Diagrams").

const std = @import("std");
const testing = std.testing;

const parse = @import("parse");
const Can = @import("../Can.zig");
const ModuleEnv = @import("../ModuleEnv.zig");
const BuiltinTestContext = @import("BuiltinTestContext.zig").BuiltinTestContext;
const CoreCtx = @import("ctx").CoreCtx;

/// How many capture records of each kind a module has.
const Captures = struct {
    value: usize = 0,
    region: usize = 0,
    try_site: usize = 0,
    root_site: usize = 0,
};

/// One captured value: the source its column hangs from.
const Anchor = struct { kind: ModuleEnv.ExpectCapture.Kind, text: []const u8 };

const CaptureTestError = std.mem.Allocator.Error || error{ TestExpectedEqual, TestUnexpectedResult };

fn expectCaptures(source: []const u8, expected: Captures, expected_anchors: []const Anchor) CaptureTestError!void {
    return expectCapturesWhen(.every, source, expected, expected_anchors);
}

fn expectCapturesWhen(expect_diagrams: ModuleEnv.ExpectDiagrams, source: []const u8, expected: Captures, expected_anchors: []const Anchor) CaptureTestError!void {
    const allocator = testing.allocator;

    var builtin_ctx = try BuiltinTestContext.init(allocator);
    defer builtin_ctx.deinit();

    var env = try ModuleEnv.init(allocator, source);
    defer env.deinit();
    try env.initCIRFields("Test");

    const ast = try parse.file(allocator, &env.common);
    defer ast.deinit();
    try testing.expectEqual(@as(usize, 0), ast.parse_diagnostics.items.len);

    const roc_ctx = CoreCtx.testing(allocator, allocator);
    var context = builtin_ctx.canInitContext();
    context.expect_diagrams = expect_diagrams;
    var can = try Can.initModule(roc_ctx, &env, ast, context);
    defer can.deinit();
    try can.canonicalizeFile();

    var found = Captures{};
    var anchor_index: usize = 0;
    var previous_node: u32 = 0;
    for (env.expect_captures.items()) |capture| {
        try testing.expect(capture.node_idx > previous_node);
        previous_node = capture.node_idx;
        switch (capture.kindOf()) {
            .value => found.value += 1,
            .region => found.region += 1,
            .try_site => found.try_site += 1,
            .root_site => found.root_site += 1,
            .slot_decl => continue,
        }
        if (expected_anchors.len == 0) continue;
        try testing.expect(anchor_index < expected_anchors.len);
        try testing.expectEqual(expected_anchors[anchor_index].kind, capture.kindOf());
        try testing.expectEqualStrings(expected_anchors[anchor_index].text, source[capture.anchor_start..capture.anchor_end]);
        anchor_index += 1;
    }
    try testing.expectEqual(expected, found);
    try testing.expectEqual(expected_anchors.len, anchor_index);
}

test "each intermediate value is captured at the name or operator that made it" {
    try expectCaptures(
        \\foo = [1]
        \\
        \\expect foo.len() == List.len(foo) + 1
    , .{ .value = 6, .root_site = 1 }, &.{
        .{ .kind = .value, .text = "foo" },
        .{ .kind = .value, .text = "len" },
        .{ .kind = .value, .text = "foo" },
        .{ .kind = .value, .text = "len" },
        .{ .kind = .value, .text = "+" },
        .{ .kind = .value, .text = "==" },
        .{ .kind = .root_site, .text = "foo.len() == List.len(foo) + 1" },
    });
}

test "a pipeline step is captured at the function after the arrow" {
    try expectCaptures(
        \\foo = " a "
        \\
        \\expect foo |> Str.trim() == "a"
    , .{ .value = 3, .root_site = 1 }, &.{
        .{ .kind = .value, .text = "foo" },
        .{ .kind = .value, .text = "trim" },
        .{ .kind = .value, .text = "==" },
        .{ .kind = .root_site, .text = "foo |> Str.trim() == \"a\"" },
    });
}

test "literals and lambdas are not captured, and a collection is only when something in it is" {
    try expectCaptures(
        \\foo = 1
        \\
        \\expect [1, 2].map(|x| x + foo) == [2, foo]
    , .{ .value = 4, .root_site = 1 }, &.{
        .{ .kind = .value, .text = "map" },
        .{ .kind = .value, .text = "foo" },
        .{ .kind = .value, .text = "[" },
        .{ .kind = .value, .text = "==" },
        .{ .kind = .root_site, .text = "[1, 2].map(|x| x + foo) == [2, foo]" },
    });
}

test "an expect made only of literals is left as written" {
    try expectCaptures(
        \\expect True
        \\
        \\expect "a"
    , .{}, &.{});
}

test "code that runs conditionally records the region that may not run" {
    try expectCaptures(
        \\a = True
        \\b = False
        \\
        \\expect a and b
    , .{ .value = 3, .region = 1, .root_site = 1 }, &.{
        .{ .kind = .value, .text = "a" },
        .{ .kind = .value, .text = "b" },
        .{ .kind = .region, .text = "b" },
        .{ .kind = .value, .text = "and" },
        .{ .kind = .root_site, .text = "a and b" },
    });
}

test "only the final expression of a block is captured" {
    try expectCaptures(
        \\foo = [1]
        \\
        \\expect {
        \\    n = foo.len() + 1
        \\    n == 2
        \\}
    , .{ .value = 2, .root_site = 1 }, &.{
        .{ .kind = .value, .text = "n" },
        .{ .kind = .value, .text = "==" },
        .{ .kind = .root_site, .text = "n == 2" },
    });
}

test "a final if captures its condition and each branch, not itself" {
    try expectCaptures(
        \\a = True
        \\
        \\expect if a a else !a
    , .{ .value = 4, .region = 2, .root_site = 1 }, &.{});
}

test "a try suffix reports captures only inside the final expression" {
    try expectCaptures(
        \\foo = Ok(1)
        \\
        \\expect {
        \\    n = foo?
        \\    n == foo?
        \\}
    , .{ .value = 3, .try_site = 1, .root_site = 1 }, &.{
        .{ .kind = .value, .text = "n" },
        .{ .kind = .value, .text = "foo" },
        .{ .kind = .try_site, .text = "foo?" },
        .{ .kind = .value, .text = "==" },
        .{ .kind = .root_site, .text = "n == foo?" },
    });
}

test "an inline expect has no captures" {
    try expectCaptures(
        \\f = |x| {
        \\    expect x == 1
        \\    x
        \\}
    , .{}, &.{});
}

test "a module that diagrams only effectful expects leaves a pure expect as written" {
    try expectCapturesWhen(.effectful,
        \\foo = 1
        \\
        \\expect foo == 1
    , .{}, &.{});
}

test "a module that diagrams only effectful expects captures the values of an effectful one" {
    try expectCapturesWhen(.effectful,
        \\foo = 1
        \\
        \\expect! foo == 1
    , .{ .value = 2, .root_site = 1 }, &.{
        .{ .kind = .value, .text = "foo" },
        .{ .kind = .value, .text = "==" },
        .{ .kind = .root_site, .text = "foo == 1" },
    });
}
