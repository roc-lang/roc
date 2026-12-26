//! Regression tests for names bound by a string pattern nested in a top-level
//! destructure.
//! repro for https://github.com/roc-lang/roc/issues/14862
//!
//! Top-level declarations can be used in any order, so a use of such a name
//! ahead of the destructure must resolve to the string pattern's capture, the
//! same way a use of any other destructured name does.

const std = @import("std");
const parse = @import("parse");
const Can = @import("../Can.zig");
const CIR = @import("../CIR.zig");
const ModuleEnv = @import("../ModuleEnv.zig");
const BuiltinTestContext = @import("BuiltinTestContext.zig").BuiltinTestContext;
const CoreCtx = @import("ctx").CoreCtx;

const testing = std.testing;

const ForwardUseTestError = std.mem.Allocator.Error || error{
    TestExpectedDefNotFound,
    TestExpectedEqual,
    TestUnexpectedPattern,
    TestUseHasNoDefinition,
};

/// Whether `target` is `pattern_idx` or one of the patterns nested in it.
fn patternContains(env: *const ModuleEnv, pattern_idx: CIR.Pattern.Idx, target: CIR.Pattern.Idx) error{TestUnexpectedPattern}!bool {
    if (pattern_idx == target) return true;
    switch (env.store.getPattern(pattern_idx)) {
        .assign, .underscore => {},
        .record_destructure => |record| for (env.store.sliceRecordDestructs(record.destructs)) |destruct_idx| {
            if (try patternContains(env, env.store.getRecordDestruct(destruct_idx).kind.toPatternIdx(), target)) return true;
        },
        .tuple => |tuple| for (env.store.slicePatterns(tuple.patterns)) |element_idx| {
            if (try patternContains(env, element_idx, target)) return true;
        },
        .str_interpolation => |str| for (0..str.steps.span.len) |offset| {
            const capture = env.store.getStrPatternStep(str.steps, @intCast(offset)).capture orelse continue;
            if (try patternContains(env, capture, target)) return true;
        },
        .var_assign,
        .as,
        .applied_tag,
        .nominal,
        .nominal_external,
        .deferred_import_ref,
        .list,
        .num_literal,
        .small_dec_literal,
        .dec_literal,
        .frac_f32_literal,
        .frac_f64_literal,
        .num_from_numeral_literal,
        .str_literal,
        .runtime_error,
        => return error.TestUnexpectedPattern,
    }
    return false;
}

/// Expect `source` to canonicalize without diagnostics, with the lookup that
/// is the body of `x` resolving to a `b` that another definition binds.
fn expectUseResolvesToDestructuredName(source: []const u8) ForwardUseTestError!void {
    const allocator = testing.allocator;
    var builtin_ctx = try BuiltinTestContext.init(allocator);
    defer builtin_ctx.deinit();

    var env = try ModuleEnv.init(allocator, source);
    defer env.deinit();
    try env.initCIRFields("Test");

    const ast = try parse.file(allocator, &env.common);
    defer ast.deinit();
    try testing.expectEqual(@as(usize, 0), ast.tokenize_diagnostics.items.len);
    try testing.expectEqual(@as(usize, 0), ast.parse_diagnostics.items.len);

    const roc_ctx = CoreCtx.testing(allocator, allocator);
    var can = try Can.initModule(roc_ctx, &env, ast, builtin_ctx.canInitContext());
    defer can.deinit();
    try can.canonicalizeFile();
    try can.validateForChecking();

    const diagnostics = try env.getDiagnostics();
    defer allocator.free(diagnostics);
    for (diagnostics) |diagnostic| {
        std.debug.print("unexpected diagnostic: {s}", .{@tagName(diagnostic)});
        if (diagnostic == .ident_not_in_scope) {
            std.debug.print(" `{s}`", .{env.getIdentText(diagnostic.ident_not_in_scope.ident)});
        }
        std.debug.print("\n", .{});
    }
    try testing.expectEqual(@as(usize, 0), diagnostics.len);

    const defs = env.store.sliceDefs(env.all_defs);
    const used = for (defs) |def_idx| {
        const def = env.store.getDef(def_idx);
        const pattern = env.store.getPattern(def.pattern);
        if (pattern != .assign or !std.mem.eql(u8, env.getIdentText(pattern.assign.ident), "x")) continue;
        const expr = env.store.getExpr(def.expr);
        try testing.expectEqualStrings("e_lookup_local", @tagName(expr));
        break expr.e_lookup_local.pattern_idx;
    } else return error.TestExpectedDefNotFound;

    const used_pattern = env.store.getPattern(used);
    try testing.expectEqualStrings("assign", @tagName(used_pattern));
    try testing.expectEqualStrings("b", env.getIdentText(used_pattern.assign.ident));

    for (defs) |def_idx| {
        if (try patternContains(&env, env.store.getDef(def_idx).pattern, used)) return;
    }
    return error.TestUseHasNoDefinition;
}

test "issue 14862: string pattern capture in a top-level record destructure is usable ahead of it" {
    try expectUseResolvesToDestructuredName(
        \\Test := [].{}
        \\
        \\x = b
        \\{ a: "p${b}" } = { a: "pq" }
    );
}

test "issue 14862: string pattern capture in a top-level tuple destructure is usable ahead of it" {
    try expectUseResolvesToDestructuredName(
        \\Test := [].{}
        \\
        \\x = b
        \\("p${b}", _) = ("pq", 1)
    );
}

test "issue 14862: string pattern capture in a top-level destructure is usable after it" {
    try expectUseResolvesToDestructuredName(
        \\Test := [].{}
        \\
        \\{ a: "p${b}" } = { a: "pq" }
        \\x = b
    );
}

test "issue 14862: plain name in a top-level destructure is usable ahead of it" {
    try expectUseResolvesToDestructuredName(
        \\Test := [].{}
        \\
        \\x = b
        \\{ a: b } = { a: "pq" }
    );
}
