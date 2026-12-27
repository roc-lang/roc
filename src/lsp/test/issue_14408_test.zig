//! Regression tests for https://github.com/roc-lang/roc/issues/14408.
//!
//! The annotation an inlay hint inserts only uses names that refer to the
//! inferred types in the scope it is inserted into. Where a type has no such
//! name, the annotation leaves it to inference or the hint has no edit. So
//! accepting a hint never adds an error to a program.

const std = @import("std");
const lsp = @import("lsp");
const SyntaxChecker = lsp.syntax.SyntaxChecker;
const integration_spec = @import("integration_spec.zig");
const test_env = @import("integration_env.zig");

/// Issue 14408 integration specs exported to the LSP harness.
pub const specs = [_]integration_spec.Spec{
    .{ .name = "issue 14408: accepting a hint whose type mentions a builtin's internal type compiles", .run = internalBuiltinType },
    .{ .name = "issue 14408: accepting a hint whose type is declared inside the function compiles", .run = functionLocalType },
    .{ .name = "issue 14408: accepting a hint whose type is imported under another name compiles", .run = renamedImport },
    .{ .name = "issue 14408: accepting a hint whose type is shadowed by a local type compiles", .run = shadowedBuiltinType },
};

const main_source =
    "\n" ++
    "main! : List(Str) => Try({}, _)\n" ++
    "main! = |_| Ok({})\n";

const internal_builtin_source =
    "parse_any = |text| Json.parse(text)\n" ++
    "\n" ++
    "expect parse_any(\"1\") == Ok(1.U8)\n" ++
    main_source;

const function_local_source =
    "outer = |_| {\n" ++
    "\tCounter := { n : U8 }\n" ++
    "\tCounter.{ n: 1 }\n" ++
    "}\n" ++
    main_source;

const renamed_import_source =
    "import Shape as Form\n" ++
    "\n" ++
    "square = |n| Form.make(n)\n" ++
    main_source;

/// The module that `renamed_import_source` imports.
const shape_source =
    "Shape := { width : U8 }.{\n" ++
    "\tmake : U8 -> Shape\n" ++
    "\tmake = |width| { width: width }\n" ++
    "}\n";

/// `takes_dec` is annotated outside the scope of the local `Dec`, so its
/// argument is the builtin `Dec`, and so is `third`. An annotation that gives
/// `third` the local `Dec`, which is `F64`, is a type mismatch.
const shadowed_builtin_source =
    "takes_dec : Dec -> Dec\n" ++
    "takes_dec = |d| d\n" ++
    "\n" ++
    "third_of_one = |_| {\n" ++
    "\tDec : F64\n" ++
    "\thalf : Dec\n" ++
    "\thalf = 0.5\n" ++
    "\tthird = 1 / 3\n" ++
    "\t(half, takes_dec(third))\n" ++
    "}\n" ++
    main_source;

fn internalBuiltinType() integration_spec.SpecError!void {
    try expectHintCompiles(internal_builtin_source, 0, "parse_any".len);
}

fn functionLocalType() integration_spec.SpecError!void {
    try expectHintCompiles(function_local_source, 0, "outer".len);
}

fn renamedImport() integration_spec.SpecError!void {
    try expectHintCompiles(renamed_import_source, 2, "square".len);
}

fn shadowedBuiltinType() integration_spec.SpecError!void {
    try expectHintCompiles(shadowed_builtin_source, 7, "\tthird".len);
}

/// Accept the hint at `line` and `character` of `source`, and expect the
/// resulting program to have no errors.
fn expectHintCompiles(source: []const u8, line: u32, character: u32) integration_spec.SpecError!void {
    // A hint without an edit cannot break the program.
    const accepted = try acceptHint(source, line, character) orelse return;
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

/// One program in its own temporary directory, next to `Shape.roc`, with a checker to query it.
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
        try fixture.tmp.dir.writeFile(test_env.io, .{ .sub_path = "Shape.roc", .data = shape_source });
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
