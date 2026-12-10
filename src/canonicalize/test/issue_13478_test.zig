//! Regression test for https://github.com/roc-lang/roc/issues/13478.
//!
//! A lambda parameter inside a type's `.{ }` block that has the same name as a
//! top-level definition shadows that definition, and the shadowing must be
//! reported whether the top-level definition is written before or after the
//! type.

const std = @import("std");
const parse = @import("parse");
const Can = @import("../Can.zig");
const ModuleEnv = @import("../ModuleEnv.zig");
const BuiltinTestContext = @import("BuiltinTestContext.zig").BuiltinTestContext;
const CoreCtx = @import("ctx").CoreCtx;

/// Canonicalizes `source` and counts the shadowing warnings reported for `name`.
fn countShadowingWarnings(source: []const u8, name: []const u8) std.mem.Allocator.Error!usize {
    const allocator = std.testing.allocator;
    var builtin_ctx = try BuiltinTestContext.init(allocator);
    defer builtin_ctx.deinit();

    var env = try ModuleEnv.init(allocator, source);
    defer env.deinit();
    try env.initCIRFields("Test");

    const ast = try parse.file(allocator, &env.common);
    defer ast.deinit();

    const roc_ctx = CoreCtx.testing(allocator, allocator);
    var can = try Can.initModule(roc_ctx, &env, ast, builtin_ctx.canInitContext());
    defer can.deinit();
    try can.canonicalizeFile();

    const diagnostics = try env.getDiagnostics();
    defer allocator.free(diagnostics);
    var shadowing_warnings: usize = 0;
    for (diagnostics) |diag| {
        if (diag != .shadowing_warning) continue;
        if (std.mem.eql(u8, env.getIdent(diag.shadowing_warning.ident), name)) shadowing_warnings += 1;
    }
    return shadowing_warnings;
}

test "issue 13478: a block member's parameter shadowing a later top-level definition is reported" {
    const source =
        \\Shadow :: [].{
        \\    twice = |count| count * 2
        \\}
        \\
        \\count = 5
        \\
        \\expect Shadow.twice(count) == 10
    ;
    try std.testing.expectEqual(@as(usize, 1), try countShadowingWarnings(source, "count"));
}

test "issue 13478: a block member's parameter shadowing an earlier top-level definition is reported" {
    const source =
        \\count = 5
        \\
        \\Shadow :: [].{
        \\    twice = |count| count * 2
        \\}
        \\
        \\expect Shadow.twice(count) == 10
    ;
    try std.testing.expectEqual(@as(usize, 1), try countShadowingWarnings(source, "count"));
}

test "issue 13478: a top-level function's parameter shadowing a later top-level definition is reported" {
    const source =
        \\twice = |count| count * 2
        \\
        \\count = 5
        \\
        \\expect twice(count) == 10
    ;
    try std.testing.expectEqual(@as(usize, 1), try countShadowingWarnings(source, "count"));
}

test "issue 13478: a shadowed later top-level definition is reported at its own name, not at an earlier reference to it" {
    const source =
        \\five = |_| count
        \\
        \\twice = |count| count * 2
        \\
        \\count = 5
        \\
        \\expect twice(five({})) == 10
    ;
    const allocator = std.testing.allocator;
    var builtin_ctx = try BuiltinTestContext.init(allocator);
    defer builtin_ctx.deinit();

    var env = try ModuleEnv.init(allocator, source);
    defer env.deinit();
    try env.initCIRFields("Test");

    const ast = try parse.file(allocator, &env.common);
    defer ast.deinit();

    const roc_ctx = CoreCtx.testing(allocator, allocator);
    var can = try Can.initModule(roc_ctx, &env, ast, builtin_ctx.canInitContext());
    defer can.deinit();
    try can.canonicalizeFile();

    const diagnostics = try env.getDiagnostics();
    defer allocator.free(diagnostics);
    const definition_start: u32 = @intCast(std.mem.indexOf(u8, source, "count = 5").?);
    var found = false;
    for (diagnostics) |diag| {
        if (diag != .shadowing_warning) continue;
        try std.testing.expectEqualStrings("count", env.getIdent(diag.shadowing_warning.ident));
        try std.testing.expectEqual(definition_start, diag.shadowing_warning.original_region.start.offset);
        found = true;
    }
    try std.testing.expect(found);
}

test "issue 13478: a parameter does not shadow a block-local definition written after it" {
    const source =
        \\result = {
        \\    twice = |count| count * 2
        \\    count = 5
        \\    twice(count)
        \\}
        \\
        \\expect result == 10
    ;
    try std.testing.expectEqual(@as(usize, 0), try countShadowingWarnings(source, "count"));
}
