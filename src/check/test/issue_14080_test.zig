//! Regression tests for https://github.com/roc-lang/roc/issues/14080.
//!
//! A type nested in an associated block (`B.I`) and a top-level type with the
//! same bare name (`I`) are separate declarations, including when an earlier
//! annotation refers to the top-level one before its declaration. The nested
//! type's name shadows the top-level one, which is each program's only report.

const std = @import("std");
const TestEnv = @import("./TestEnv.zig");

const testing = std.testing;

test "issue 14080: a nested nominal keeps its own backing type when a same-named top-level nominal is forward referenced" {
    const source =
        \\Test := [A]
        \\
        \\x : I
        \\x = I.Bar
        \\
        \\B := [].{
        \\    I := [Foo]
        \\}
        \\
        \\y : B.I
        \\y = B.I.Foo
        \\
        \\I := [Bar]
    ;
    var test_env = try TestEnv.init("Test", source);
    defer test_env.deinit();
    try test_env.assertOnlyTypesShadowed(&.{.{ .name = "I", .line = 7, .original_line = 13 }});
}

test "issue 14080: a nested nominal and a forward-referenced top-level nominal are separate statements" {
    const source =
        \\e : U
        \\e = U.A
        \\B := [].{
        \\    U := []
        \\}
        \\U := [A].{
        \\    x : {}
        \\    x = {}
        \\}
    ;
    var test_env = try TestEnv.init("Test", source);
    defer test_env.deinit();
    try test_env.assertOnlyTypesShadowed(&.{.{ .name = "U", .line = 4, .original_line = 6 }});

    // `B`, `B.U` and `U` each have exactly one statement of their own.
    const env = test_env.module_env;
    const statements = env.store.sliceStatements(env.all_statements);
    var nominal_count: usize = 0;
    for (statements, 0..) |statement, index| {
        if (env.store.getStatement(statement) != .s_nominal_decl) continue;
        nominal_count += 1;
        for (statements[0..index]) |earlier| {
            if (earlier == statement) {
                std.debug.print("two nominal declarations share statement {d}\n", .{@backingInt(statement)});
                return error.TestUnexpectedResult;
            }
        }
    }
    try testing.expectEqual(@as(usize, 3), nominal_count);
}

test "issue 14080: a nested nominal and a forward-referenced top-level nominal can define the same method" {
    const source =
        \\Test := [A]
        \\
        \\x : I
        \\x = I.Bar
        \\
        \\B := [].{
        \\    I := [Foo].{
        \\        g = 0
        \\    }
        \\}
        \\
        \\I := [Bar].{
        \\    g = 0
        \\}
    ;
    var test_env = try TestEnv.init("Test", source);
    defer test_env.deinit();
    try test_env.assertOnlyTypesShadowed(&.{.{ .name = "I", .line = 7, .original_line = 12 }});
}

test "issue 14080: a nested alias can share its name with a forward-referenced top-level nominal" {
    const source =
        \\Test := [A]
        \\
        \\x : I
        \\x = I.Bar
        \\
        \\B := [].{
        \\    I : [Foo]
        \\}
        \\
        \\I := [Bar]
    ;
    var test_env = try TestEnv.init("Test", source);
    defer test_env.deinit();
    try test_env.assertOnlyTypesShadowed(&.{.{ .name = "I", .line = 7, .original_line = 10 }});
}
