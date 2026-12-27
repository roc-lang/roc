//! Regression test for https://github.com/roc-lang/roc/issues/14416.
//! `Str.inspect` finds a type's `to_inspect` by its name, so a call to it is a
//! use of that method with no editable name token. Renaming `to_inspect` in a
//! document with such a call must be refused, because the edited program would
//! compile but print something else.

const std = @import("std");
const lsp = @import("lsp");
const SyntaxChecker = lsp.syntax.SyntaxChecker;
const integration_spec = @import("integration_spec.zig");
const test_env = @import("integration_env.zig");

/// Issue 14416 integration specs exported to the LSP harness.
pub const specs = [_]integration_spec.Spec{
    .{ .name = "issue 14416: rename refuses to_inspect when Str.inspect uses it", .run = renameRefusesInspectedMethod },
};

const source =
    "Temp := { deg : I64 }.{\n" ++
    "\tto_inspect : Temp -> Str\n" ++
    "\tto_inspect = |t| \"${t.deg.to_str()} degrees\"\n" ++
    "}\n" ++
    "\n" ++
    "main! : List(Str) => Try({}, _)\n" ++
    "main! = |_| {\n" ++
    "\techo!(Str.inspect(Temp.{ deg: 38 }))\n" ++
    "\tOk({})\n" ++
    "}\n";

fn renameRefusesInspectedMethod() integration_spec.SpecError!void {
    const allocator = test_env.allocator;
    var tmp = test_env.tmpDir(.{});
    defer tmp.cleanup();

    try tmp.dir.writeFile(test_env.io, .{ .sub_path = "main.roc", .data = source });
    const root_path = try tmp.dir.realPathFileAlloc(test_env.io, ".", allocator);
    defer allocator.free(root_path);
    const file_path = try tmp.dir.realPathFileAlloc(test_env.io, "main.roc", allocator);
    defer allocator.free(file_path);
    const uri = try lsp.uri.pathToUri(allocator, file_path);
    defer allocator.free(uri);

    var checker = SyntaxChecker.init(allocator, test_env.io, .{}, null);
    test_env.configureChecker(&checker, root_path);
    defer checker.deinit();

    const publish_sets = try checker.check(uri, source, root_path, null);
    defer {
        for (publish_sets) |*set| set.deinit(allocator);
        allocator.free(publish_sets);
    }
    var diagnostic_count: usize = 0;
    for (publish_sets) |set| {
        diagnostic_count += set.diagnostics.len;
        for (set.diagnostics) |diagnostic| std.debug.print("\n{s}\n", .{diagnostic.message});
    }
    try std.testing.expectEqual(@as(usize, 0), diagnostic_count);

    // The definition's name on the third line, after its leading tab.
    const outcome = (try checker.getRenameEditsAtPosition(uri, source, 2, 1, "show")) orelse {
        std.debug.print("rename had no checked document to answer from\n", .{});
        return error.TestUnexpectedResult;
    };
    switch (outcome) {
        .edits => |result| {
            defer result.deinit(allocator);
            std.debug.print("expected the rename of `{s}` to be refused, but it produced {d} edits\n", .{ result.old_name, result.regions.len });
            return error.TestUnexpectedResult;
        },
        .rejected => |reason| switch (reason) {
            .ambiguous_method, .changes_resolution => {},
            .not_a_local_binding, .bad_new_name, .name_already_in_scope, .scope_unavailable, .declaration_not_isolated, .required_by_platform => {
                std.debug.print("rename refused for an unrelated reason: {any}\n", .{reason});
                return error.TestUnexpectedResult;
            },
        },
    }
}
