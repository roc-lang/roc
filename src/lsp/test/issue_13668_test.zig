//! Regression tests for https://github.com/roc-lang/roc/issues/13668.
//! Completion after an imported module qualifier offers that module's exposed values.

const std = @import("std");
const lsp = @import("lsp");
const SyntaxChecker = lsp.syntax.SyntaxChecker;
const integration_spec = @import("integration_spec.zig");
const test_env = @import("integration_env.zig");

/// Issue 13668 integration specs exported to the LSP harness.
pub const specs = [_]integration_spec.Spec{
    .{ .name = "issue 13668: completion after an imported module qualifier offers exposed values", .run = importedModuleExposedValues },
    .{ .name = "issue 13668: completion after a package-qualified import's default alias offers exposed values", .run = packageQualifiedModuleExposedValues },
};

fn hasCompletionLabel(items: []const lsp.handlers.completion.CompletionItem, label: []const u8) bool {
    for (items) |item| {
        if (std.mem.eql(u8, item.label, label)) return true;
    }
    return false;
}

fn importedModuleExposedValues() integration_spec.SpecError!void {
    const allocator = test_env.allocator;
    var tmp = test_env.tmpDir(.{});
    defer tmp.cleanup();

    const helper_source =
        \\module [helper_value, helper_function]
        \\
        \\helper_value = 42
        \\helper_function = |x| x
    ;
    try tmp.dir.writeFile(test_env.io, .{ .sub_path = "Helper.roc", .data = helper_source });

    const main_source = try std.fmt.allocPrint(allocator,
        \\app [process_string] {{ pf: platform "{s}" }}
        \\
        \\import Helper
        \\
        \\process_string : Str -> Str
        \\process_string = |input|
        \\    Helper.helper_function(input)
    , .{test_env.tmp_dir_platform_path});
    defer allocator.free(main_source);
    try tmp.dir.writeFile(test_env.io, .{ .sub_path = "main.roc", .data = main_source });

    const file_path = try tmp.dir.realPathFileAlloc(test_env.io, "main.roc", allocator);
    defer allocator.free(file_path);
    const uri = try lsp.uri.pathToUri(allocator, file_path);
    defer allocator.free(uri);

    var checker = SyntaxChecker.init(allocator, test_env.io, .{}, null);
    test_env.configureChecker(&checker, std.fs.path.dirname(file_path) orelse file_path);
    defer checker.deinit();

    const maybe_result = try checker.getCompletionsAtPosition(uri, main_source, 6, 11);
    const result = maybe_result orelse return error.MissingCompletionItems;
    defer result.deinit();

    try std.testing.expect(hasCompletionLabel(result.items, "helper_value"));
    try std.testing.expect(hasCompletionLabel(result.items, "helper_function"));
}

fn packageQualifiedModuleExposedValues() integration_spec.SpecError!void {
    const allocator = test_env.allocator;
    var tmp = test_env.tmpDir(.{});
    defer tmp.cleanup();

    try tmp.dir.createDirPath(test_env.io, "pkg");
    try tmp.dir.writeFile(test_env.io, .{ .sub_path = "pkg/main.roc", .data = "package [Thing] {}\n" });
    try tmp.dir.writeFile(test_env.io, .{ .sub_path = "pkg/Thing.roc", .data = "module [new]\n\nnew : Str -> Str\nnew = |x| x\n" });

    const main_source = try std.fmt.allocPrint(allocator,
        \\app [process_string] {{ pkg: "./pkg/main.roc", pf: platform "{s}" }}
        \\
        \\import pkg.Thing
        \\
        \\process_string : Str -> Str
        \\process_string = |input|
        \\    Thing.new(input)
    , .{test_env.tmp_dir_platform_path});
    defer allocator.free(main_source);
    try tmp.dir.writeFile(test_env.io, .{ .sub_path = "main.roc", .data = main_source });

    const file_path = try tmp.dir.realPathFileAlloc(test_env.io, "main.roc", allocator);
    defer allocator.free(file_path);
    const uri = try lsp.uri.pathToUri(allocator, file_path);
    defer allocator.free(uri);

    var checker = SyntaxChecker.init(allocator, test_env.io, .{}, null);
    test_env.configureChecker(&checker, std.fs.path.dirname(file_path) orelse file_path);
    defer checker.deinit();

    const maybe_result = try checker.getCompletionsAtPosition(uri, main_source, 6, 10);
    const result = maybe_result orelse return error.MissingCompletionItems;
    defer result.deinit();

    try std.testing.expect(hasCompletionLabel(result.items, "new"));
}
