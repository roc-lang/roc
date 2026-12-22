//! A missing import is a diagnostic on the import that names it, beside the
//! module's other diagnostics.

const std = @import("std");
const lsp = @import("lsp");
const SyntaxChecker = lsp.syntax.SyntaxChecker;
const uri_util = lsp.uri;
const integration_spec = @import("integration_spec.zig");
const test_env = @import("integration_env.zig");

/// Missing import integration specs exported to the LSP harness.
pub const specs = [_]integration_spec.Spec{
    .{ .name = "missing import: diagnosed at the import beside the module's other errors, until the file exists", .run = diagnosedAtTheImport },
};

fn freePublishSets(allocator: std.mem.Allocator, publish_sets: []lsp.diagnostics.PublishDiagnostics) void {
    for (publish_sets) |*set| set.deinit(allocator);
    allocator.free(publish_sets);
}

fn diagnosedAtTheImport() integration_spec.SpecError!void {
    const allocator = test_env.allocator;
    var tmp = test_env.tmpDir(.{});
    defer tmp.cleanup();
    const root = try tmp.dir.realPathFileAlloc(test_env.io, ".", allocator);
    defer allocator.free(root);

    const source =
        \\User := [].{
        \\    number : U64
        \\    number = "text"
        \\
        \\    used = Missing.value
        \\}
        \\import Missing
    ;
    try tmp.dir.writeFile(test_env.io, .{ .sub_path = "User.roc", .data = source });
    const user_path = try std.fs.path.join(allocator, &.{ root, "User.roc" });
    defer allocator.free(user_path);
    const user_uri = try uri_util.pathToUri(allocator, user_path);
    defer allocator.free(user_uri);

    var checker = SyntaxChecker.init(allocator, test_env.io, .{}, null);
    test_env.configureChecker(&checker, root);
    defer checker.deinit();

    // The document is open with its text, and then the module it imports is
    // created.
    for ([_]bool{ false, true }) |exists| {
        if (exists) try tmp.dir.writeFile(test_env.io, .{ .sub_path = "Missing.roc", .data = "Missing := [].{\n    value = {}\n}\n" });

        const publish_sets = try checker.check(user_uri, source, root, null);
        defer freePublishSets(allocator, publish_sets);

        var missing: usize = 0;
        var others: usize = 0;
        for (publish_sets) |set| {
            for (set.diagnostics) |diagnostic| {
                try std.testing.expectEqualStrings(user_uri, set.uri);
                if (std.mem.find(u8, diagnostic.message, "was not found") != null) {
                    missing += 1;
                    try std.testing.expectEqual(@as(u32, 6), diagnostic.range.start.line);
                    try std.testing.expectEqual(@as(u32, 0), diagnostic.range.start.character);
                    try std.testing.expectEqual(@as(u32, 6), diagnostic.range.end.line);
                } else others += 1;
            }
        }
        try std.testing.expectEqual(@as(usize, if (exists) 0 else 1), missing);
        try std.testing.expectEqual(@as(usize, 1), others);
    }
}
