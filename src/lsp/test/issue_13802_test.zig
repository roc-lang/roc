//! Regression tests for https://github.com/roc-lang/roc/issues/13802.
//! A module in a subdirectory may import a module from its parent directory
//! with `import ../Name` while that parent directory is still inside the
//! package, as `roc check` accepts. The LSP must publish no diagnostics for
//! such a project, whether the open document is the main module or the
//! nested module. An import that does climb above the workspace folder is
//! still rejected, at the import's own location.

const std = @import("std");
const lsp = @import("lsp");
const SyntaxChecker = lsp.syntax.SyntaxChecker;
const integration_spec = @import("integration_spec.zig");
const test_env = @import("integration_env.zig");

/// Issue 13802 integration specs exported to the LSP harness.
pub const specs = [_]integration_spec.Spec{
    .{ .name = "issue 13802: the main module importing a nested module has no diagnostics", .run = mainModuleHasNoDiagnostics },
    .{ .name = "issue 13802: a nested module importing its parent directory has no diagnostics", .run = nestedModuleHasNoDiagnostics },
    .{ .name = "issue 13802: an import above the workspace folder is reported at the import", .run = escapeAboveWorkspaceIsReportedAtImport },
};

const main_source =
    \\import Sound/Noise
    \\
    \\Main :: {}.{
    \\    value = Noise.value
    \\}
    \\
;

const bits_source =
    \\Bits :: {}.{
    \\    one = True
    \\}
    \\
;

const noise_source =
    \\import ../Bits
    \\
    \\Noise :: {}.{
    \\    value = Bits.one
    \\}
    \\
;

fn mainModuleHasNoDiagnostics() integration_spec.SpecError!void {
    try expectNoDiagnostics("Main.roc", main_source);
}

fn nestedModuleHasNoDiagnostics() integration_spec.SpecError!void {
    try expectNoDiagnostics("Sound/Noise.roc", noise_source);
}

/// Write the issue's project into a fresh directory, open `open_path` in it
/// with that directory as the workspace root, and expect no diagnostics.
fn expectNoDiagnostics(open_path: []const u8, open_source: []const u8) integration_spec.SpecError!void {
    const allocator = test_env.allocator;
    var tmp = test_env.tmpDir(.{});
    defer tmp.cleanup();

    try tmp.dir.createDirPath(test_env.io, "Sound");
    try tmp.dir.writeFile(test_env.io, .{ .sub_path = "Main.roc", .data = main_source });
    try tmp.dir.writeFile(test_env.io, .{ .sub_path = "Bits.roc", .data = bits_source });
    try tmp.dir.writeFile(test_env.io, .{ .sub_path = "Sound/Noise.roc", .data = noise_source });

    const root_path = try tmp.dir.realPathFileAlloc(test_env.io, ".", allocator);
    defer allocator.free(root_path);
    const file_path = try tmp.dir.realPathFileAlloc(test_env.io, open_path, allocator);
    defer allocator.free(file_path);
    const uri = try lsp.uri.pathToUri(allocator, file_path);
    defer allocator.free(uri);

    var checker = SyntaxChecker.init(allocator, test_env.io, .{}, null);
    test_env.configureChecker(&checker, root_path);
    defer checker.deinit();

    const result = try checker.check(uri, open_source, root_path, null);
    defer {
        for (result) |*publish| publish.deinit(allocator);
        allocator.free(result);
    }

    var problem_count: usize = 0;
    for (result) |publish| {
        for (publish.diagnostics) |diagnostic| {
            problem_count += 1;
            std.debug.print("\n{s}: {s}\n", .{ publish.uri, diagnostic.message });
        }
    }
    try std.testing.expectEqual(@as(usize, 0), problem_count);
}

fn escapeAboveWorkspaceIsReportedAtImport() integration_spec.SpecError!void {
    const allocator = test_env.allocator;
    var tmp = test_env.tmpDir(.{});
    defer tmp.cleanup();

    const escaping_source =
        \\
        \\import ../../Outside
        \\
        \\Noise :: {}.{
        \\    value = 1
        \\}
        \\
    ;
    try tmp.dir.createDirPath(test_env.io, "Sound");
    try tmp.dir.writeFile(test_env.io, .{ .sub_path = "Sound/Noise.roc", .data = escaping_source });

    const root_path = try tmp.dir.realPathFileAlloc(test_env.io, ".", allocator);
    defer allocator.free(root_path);
    const file_path = try tmp.dir.realPathFileAlloc(test_env.io, "Sound/Noise.roc", allocator);
    defer allocator.free(file_path);
    const uri = try lsp.uri.pathToUri(allocator, file_path);
    defer allocator.free(uri);

    var checker = SyntaxChecker.init(allocator, test_env.io, .{}, null);
    test_env.configureChecker(&checker, root_path);
    defer checker.deinit();

    const result = try checker.check(uri, escaping_source, root_path, null);
    defer {
        for (result) |*publish| publish.deinit(allocator);
        allocator.free(result);
    }

    var escape_count: usize = 0;
    for (result) |publish| {
        for (publish.diagnostics) |diagnostic| {
            if (std.mem.find(u8, diagnostic.message, "traverses above") == null) continue;
            escape_count += 1;
            try std.testing.expectEqualStrings(uri, publish.uri);
            try std.testing.expectEqual(@as(u32, 1), diagnostic.range.start.line);
            try std.testing.expectEqual(@as(u32, 0), diagnostic.range.start.character);
        }
    }
    try std.testing.expectEqual(@as(usize, 1), escape_count);
}
