//! Regression tests for https://github.com/roc-lang/roc/issues/14448.
//! `List.contains` needs its element type's `is_eq`, so renaming `is_eq` in a
//! document that relies on it produces a program with a missing method. The
//! rename must be refused whether or not the document already has an unrelated
//! warning.

const std = @import("std");
const lsp = @import("lsp");
const SyntaxChecker = lsp.syntax.SyntaxChecker;
const integration_spec = @import("integration_spec.zig");
const test_env = @import("integration_env.zig");

/// Issue 14448 integration specs exported to the LSP harness.
pub const specs = [_]integration_spec.Spec{
    .{ .name = "issue 14448: rename refuses a required is_eq in a document without warnings", .run = renameWithoutWarning },
    .{ .name = "issue 14448: rename refuses a required is_eq in a document with an unrelated warning", .run = renameWithWarning },
};

const declarations =
    "Money := [Cents].{\n" ++
    "\tis_eq : Money, Money -> Bool\n" ++
    "\tis_eq = |_, _| True\n" ++
    "}\n" ++
    "\n" ++
    "expect [Money.Cents].contains(Cents)\n" ++
    "\n";

const source_without_warning = declarations ++
    "main! = |_| {\n" ++
    "\tOk({})\n" ++
    "}\n";

const source_with_warning = declarations ++
    "main! = |_| {\n" ++
    "\tunused = \"x\"\n" ++
    "\tOk({})\n" ++
    "}\n";

fn renameWithoutWarning() integration_spec.SpecError!void {
    try expectRenameRefused(source_without_warning, 0);
}

fn renameWithWarning() integration_spec.SpecError!void {
    try expectRenameRefused(source_with_warning, 1);
}

fn expectRenameRefused(source: []const u8, expected_warnings: usize) integration_spec.SpecError!void {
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

    // The document starts out with no errors, only the expected warnings.
    const publish_sets = try checker.check(uri, source, root_path, null);
    defer {
        for (publish_sets) |*set| set.deinit(allocator);
        allocator.free(publish_sets);
    }
    var warning_count: usize = 0;
    for (publish_sets) |set| {
        for (set.diagnostics) |diagnostic| {
            if (diagnostic.severity != 2) {
                std.debug.print("\nunexpected non-warning diagnostic: {s}\n", .{diagnostic.message});
                return error.TestUnexpectedResult;
            }
            warning_count += 1;
        }
    }
    try std.testing.expectEqual(expected_warnings, warning_count);

    // The definition's name on the third line, after its leading tab.
    const outcome = (try checker.getRenameEditsAtPosition(uri, source, 2, 1, "same")) orelse {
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
