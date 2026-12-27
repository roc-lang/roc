//! Regression tests for https://github.com/roc-lang/roc/issues/14407.
//!
//! The annotation an inlay hint inserts for a local value names a type
//! variable of the enclosing function's annotation without repeating that
//! function's `where` clause. Where the enclosing function has no annotation,
//! no name refers to its type variables, so the hint has no edit, or has one
//! that still compiles.

const std = @import("std");
const lsp = @import("lsp");
const SyntaxChecker = lsp.syntax.SyntaxChecker;
const integration_spec = @import("integration_spec.zig");
const test_env = @import("integration_env.zig");

/// Issue 14407 integration specs exported to the LSP harness.
pub const specs = [_]integration_spec.Spec{
    .{ .name = "issue 14407: accepting the hint for a local value in an annotated function compiles", .run = annotatedFunction },
    .{ .name = "issue 14407: accepting the hint for a local value in an unannotated function compiles", .run = unannotatedFunction },
};

const annotated_source =
    "show : a -> Str where [a.to_str : a -> Str]\n" ++
    "show = |x| {\n" ++
    "\ty = x\n" ++
    "\ty.to_str()\n" ++
    "}\n" ++
    "\n" ++
    "expect show(1.U8) == \"1\"\n" ++
    "\n" ++
    "main! : List(Str) => Try({}, _)\n" ++
    "main! = |_| Ok({})\n";

const unannotated_source =
    "same = |a, b| {\n" ++
    "\tn = 1\n" ++
    "\tif a == n b else a\n" ++
    "}\n" ++
    "\n" ++
    "expect same(1.U8, 2) == 2\n" ++
    "\n" ++
    "main! : List(Str) => Try({}, _)\n" ++
    "main! = |_| Ok({})\n";

fn annotatedFunction() integration_spec.SpecError!void {
    const allocator = test_env.allocator;
    // The type of `y` is the `a` that the annotation of `show` introduces.
    const accepted = try acceptHint(annotated_source, 2, "\ty".len) orelse return error.MissingResult;
    defer allocator.free(accepted);
    try expectNoErrors(accepted);
    try std.testing.expect(std.mem.find(u8, accepted, "\n\ty : a\n\ty = x\n") != null);
}

fn unannotatedFunction() integration_spec.SpecError!void {
    // A hint without an edit cannot break the program.
    const accepted = try acceptHint(unannotated_source, 1, "\tn".len) orelse return;
    defer test_env.allocator.free(accepted);
    try expectNoErrors(accepted);
}

/// Request the inlay hints of line `line` of `source`, and return the program
/// that results from applying the edit of the hint at `character`, or null if
/// that hint has no edit.
fn acceptHint(source: []const u8, line: u32, character: u32) integration_spec.SpecError!?[]u8 {
    const allocator = test_env.allocator;
    try expectNoErrors(source);

    var fixture: Fixture = undefined;
    try fixture.init(source);
    defer fixture.deinit();

    const result = try fixture.checker.getInlayHints(fixture.uri, source, line, line) orelse
        return error.MissingResult;
    defer result.deinit(allocator);

    const hint = for (result.hints) |hint| {
        if (hint.line == line and hint.character == character) break hint;
    } else {
        std.debug.print("no inlay hint at {d}:{d}\n", .{ line, character });
        return error.TestUnexpectedResult;
    };
    const edit = hint.edit orelse return null;

    const start = try offsetAt(source, edit.range.start_line, edit.range.start_col);
    const end = try offsetAt(source, edit.range.end_line, edit.range.end_col);
    return try std.mem.concat(allocator, u8, &.{ source[0..start], edit.new_text, source[end..] });
}

/// The byte offset of a zero-based position in the ASCII text `source`.
fn offsetAt(source: []const u8, line: u32, character: u32) integration_spec.SpecError!usize {
    var offset: usize = 0;
    for (0..line) |_| {
        offset = (std.mem.findScalarPos(u8, source, offset, '\n') orelse return error.TestUnexpectedResult) + 1;
    }
    return offset + character;
}

/// Check `source` as an open document, and expect no errors.
fn expectNoErrors(source: []const u8) integration_spec.SpecError!void {
    const allocator = test_env.allocator;
    var fixture: Fixture = undefined;
    try fixture.init(source);
    defer fixture.deinit();

    const publish_sets = try fixture.checker.check(fixture.uri, source, fixture.dir_path, null);
    defer {
        for (publish_sets) |*publish| publish.deinit(allocator);
        allocator.free(publish_sets);
    }

    const error_severity: u32 = 1;
    var errors: usize = 0;
    for (publish_sets) |publish| {
        for (publish.diagnostics) |diagnostic| {
            if (diagnostic.severity != error_severity) continue;
            if (errors == 0) std.debug.print("\nexpected no errors in:\n{s}\n", .{source});
            std.debug.print("{s}\n", .{diagnostic.message});
            errors += 1;
        }
    }
    try std.testing.expectEqual(@as(usize, 0), errors);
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
};
