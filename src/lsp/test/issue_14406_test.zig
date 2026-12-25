//! Regression tests for https://github.com/roc-lang/roc/issues/14406.
//!
//! A type variable that a `where` clause constrains is written without a
//! leading underscore, because `where` accepts only a plain lowercase name.
//! That holds even when the variable occurs once before the `where`, or takes
//! its name from a signature that spells it with an underscore. So the type
//! shown by an inlay hint or a hover, written above its definition as an
//! annotation, compiles.

const std = @import("std");
const lsp = @import("lsp");
const SyntaxChecker = lsp.syntax.SyntaxChecker;
const integration_spec = @import("integration_spec.zig");
const test_env = @import("integration_env.zig");

/// Issue 14406 integration specs exported to the LSP harness.
pub const specs = [_]integration_spec.Spec{
    .{ .name = "issue 14406: accepting the hint for a function with a constrained builtin type variable compiles", .run = builtinHint },
    .{ .name = "issue 14406: accepting the hint for a function with a constrained underscored type variable compiles", .run = underscoredHint },
    .{ .name = "issue 14406: the hover type of a function with a constrained builtin type variable compiles", .run = builtinHover },
    .{ .name = "issue 14406: the hover type of a function with a constrained underscored type variable compiles", .run = underscoredHover },
};

const builtin_source =
    \\uniq = |list| Set.from_list(list).len()
    \\
    \\expect uniq([1.U8, 1]) == 1
    \\
    \\main! : List(Str) => Try({}, _)
    \\main! = |_| Ok({})
    \\
;

const underscored_source =
    \\label = |x| {
    \\    _ = keep(x)
    \\    x.to_str()
    \\}
    \\
    \\keep : _any -> U8
    \\keep = |_| 1
    \\
    \\expect label(1.U8) == "1"
    \\
    \\main! : List(Str) => Try({}, _)
    \\main! = |_| Ok({})
    \\
;

fn builtinHint() integration_spec.SpecError!void {
    try expectHintCompiles(builtin_source, "uniq");
}

fn underscoredHint() integration_spec.SpecError!void {
    try expectHintCompiles(underscored_source, "label");
}

fn builtinHover() integration_spec.SpecError!void {
    try expectHoverCompiles(builtin_source, "uniq");
}

fn underscoredHover() integration_spec.SpecError!void {
    try expectHoverCompiles(underscored_source, "label");
}

/// Accept the inlay hint for `name`, which `source` defines on its first
/// line, and expect the resulting program to have no errors.
fn expectHintCompiles(source: []const u8, name: []const u8) integration_spec.SpecError!void {
    const allocator = test_env.allocator;
    var fixture: Fixture = undefined;
    try fixture.init(source);
    defer fixture.deinit();
    try fixture.expectNoErrors(source);

    const result = try fixture.checker.getInlayHints(fixture.uri, source, 0, 0) orelse
        return error.MissingResult;
    defer result.deinit(allocator);

    const edit = for (result.hints) |hint| {
        if (hint.line == 0 and hint.character == name.len) break hint.edit orelse return error.MissingResult;
    } else {
        std.debug.print("no inlay hint for '{s}'\n", .{name});
        return error.TestUnexpectedResult;
    };
    try std.testing.expectEqual(@as(u32, 0), edit.range.start_line);

    const annotated = try std.mem.concat(allocator, u8, &.{ edit.new_text, source });
    defer allocator.free(annotated);
    try fixture.expectNoErrors(annotated);
}

/// Hover inside `name`, which `source` defines on its first line, and expect
/// the program to have no errors once annotated with the type shown.
fn expectHoverCompiles(source: []const u8, name: []const u8) integration_spec.SpecError!void {
    const allocator = test_env.allocator;
    var fixture: Fixture = undefined;
    try fixture.init(source);
    defer fixture.deinit();
    try fixture.expectNoErrors(source);

    const hover = try fixture.checker.getTypeAtPosition(fixture.uri, source, 0, 1) orelse
        return error.MissingHoverResult;
    defer allocator.free(hover.type_str);

    const prefix = "```roc\n";
    const suffix = "\n```";
    try std.testing.expect(std.mem.startsWith(u8, hover.type_str, prefix));
    try std.testing.expect(std.mem.endsWith(u8, hover.type_str, suffix));
    const shown_type = hover.type_str[prefix.len .. hover.type_str.len - suffix.len];

    const annotated = try std.mem.concat(allocator, u8, &.{ name, " : ", shown_type, "\n", source });
    defer allocator.free(annotated);
    try fixture.expectNoErrors(annotated);
}

/// One program in its own temporary directory, with a checker to query it.
const Fixture = struct {
    tmp: test_env.TmpDir,
    dir_path: [:0]u8,
    uri: []u8,
    checker: SyntaxChecker,

    fn init(fixture: *Fixture, source: []const u8) integration_spec.SpecError!void {
        const allocator = test_env.allocator;
        fixture.tmp = test_env.tmpDir(.{});
        errdefer fixture.tmp.cleanup();
        try fixture.tmp.dir.writeFile(test_env.io, .{ .sub_path = "main.roc", .data = source });
        fixture.dir_path = try fixture.tmp.dir.realPathFileAlloc(test_env.io, ".", allocator);
        errdefer allocator.free(fixture.dir_path);
        const file_path = try fixture.tmp.dir.realPathFileAlloc(test_env.io, "main.roc", allocator);
        defer allocator.free(file_path);
        fixture.uri = try lsp.uri.pathToUri(allocator, file_path);
        fixture.checker = SyntaxChecker.init(allocator, test_env.io, .{}, null);
        test_env.configureChecker(&fixture.checker, fixture.dir_path);
    }

    fn deinit(fixture: *Fixture) void {
        const allocator = test_env.allocator;
        fixture.checker.deinit();
        allocator.free(fixture.uri);
        allocator.free(fixture.dir_path);
        fixture.tmp.cleanup();
    }

    /// Check `text` as the open document's contents, and expect no errors.
    fn expectNoErrors(fixture: *Fixture, text: []const u8) integration_spec.SpecError!void {
        const allocator = test_env.allocator;
        const publish_sets = try fixture.checker.check(fixture.uri, text, fixture.dir_path, null);
        defer {
            for (publish_sets) |*publish| publish.deinit(allocator);
            allocator.free(publish_sets);
        }

        const error_severity: u32 = 1;
        var errors: usize = 0;
        for (publish_sets) |publish| {
            for (publish.diagnostics) |diagnostic| {
                if (diagnostic.severity != error_severity) continue;
                if (errors == 0) std.debug.print("\nexpected no errors in:\n{s}\n", .{text});
                std.debug.print("{s}\n", .{diagnostic.message});
                errors += 1;
            }
        }
        try std.testing.expectEqual(@as(usize, 0), errors);
    }
};
