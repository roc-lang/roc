//! Regression tests for https://github.com/roc-lang/roc/issues/13783.
//!
//! Completion and document symbols report the same kind for a type
//! declaration: a type alias, a nominal type and an opaque nominal type are
//! each a `Struct`, and a where alias is an `Interface`. No type declaration
//! is reported as a `Class`, since Roc has no classes. That holds for types
//! completed after a dot too: types nested in a type, and builtin types.

const std = @import("std");
const lsp = @import("lsp");
const SyntaxChecker = lsp.syntax.SyntaxChecker;
const CompletionItemKind = lsp.handlers.completion.CompletionItemKind;
const SymbolKind = lsp.handlers.document_symbol.SymbolKind;
const integration_spec = @import("integration_spec.zig");
const test_env = @import("integration_env.zig");

/// Issue 13783 integration specs exported to the LSP harness.
pub const specs = [_]integration_spec.Spec{
    .{ .name = "issue 13783: completion kinds of type declarations", .run = completionKinds },
    .{ .name = "issue 13783: document symbol kinds of type declarations", .run = documentSymbolKinds },
    .{ .name = "issue 13783: completion kinds of nested types", .run = nestedCompletionKinds },
};

const source_template =
    \\app [main] {{ pf: platform "{s}" }}
    \\
    \\Alias : {{ name : Str }}
    \\
    \\Nominal := [Red, Green]
    \\
    \\Opaque :: [Hidden]
    \\
    \\a.Showable : where [a.to_str : a -> Str]
    \\
    \\main = {s}
    \\
;

/// The line of `main = ` and the column just after it, where completion
/// is requested when `main` has no body yet.
const completion_line: u32 = 10;
const completion_character: u32 = 7;

const Expected = struct {
    name: []const u8,
    completion: CompletionItemKind,
    symbol: SymbolKind,
};

const expected_kinds = [_]Expected{
    .{ .name = "Alias", .completion = .@"struct", .symbol = .@"struct" },
    .{ .name = "Nominal", .completion = .@"struct", .symbol = .@"struct" },
    .{ .name = "Opaque", .completion = .@"struct", .symbol = .@"struct" },
    .{ .name = "Showable", .completion = .interface, .symbol = .interface },
};

const Fixture = struct {
    tmp: test_env.TmpDir,
    source: []u8,
    file_path: [:0]u8,
    uri: []u8,
    checker: SyntaxChecker,

    fn init(fixture: *Fixture, main_body: []const u8) integration_spec.SpecError!void {
        const allocator = test_env.allocator;
        fixture.tmp = test_env.tmpDir(.{});
        errdefer fixture.tmp.cleanup();
        fixture.source = try std.fmt.allocPrint(allocator, source_template, .{ test_env.tmp_dir_platform_path, main_body });
        errdefer allocator.free(fixture.source);
        try fixture.tmp.dir.writeFile(test_env.io, .{ .sub_path = "main.roc", .data = fixture.source });
        fixture.file_path = try fixture.tmp.dir.realPathFileAlloc(test_env.io, "main.roc", allocator);
        errdefer allocator.free(fixture.file_path);
        fixture.uri = try lsp.uri.pathToUri(allocator, fixture.file_path);
        errdefer allocator.free(fixture.uri);
        fixture.checker = SyntaxChecker.init(allocator, test_env.io, .{}, null);
        test_env.configureChecker(&fixture.checker, std.fs.path.dirname(fixture.file_path) orelse fixture.file_path);
    }

    fn deinit(fixture: *Fixture) void {
        const allocator = test_env.allocator;
        fixture.checker.deinit();
        allocator.free(fixture.uri);
        allocator.free(fixture.file_path);
        allocator.free(fixture.source);
        fixture.tmp.cleanup();
    }
};

fn completionKinds() integration_spec.SpecError!void {
    var fixture: Fixture = undefined;
    try fixture.init("");
    defer fixture.deinit();

    const result = try fixture.checker.getCompletionsAtPosition(fixture.uri, fixture.source, completion_line, completion_character) orelse
        return error.MissingCompletionItems;
    defer result.deinit();

    var mismatches: usize = 0;
    for (expected_kinds) |expected| {
        const item = for (result.items) |item| {
            if (std.mem.eql(u8, item.label, expected.name)) break item;
        } else {
            std.debug.print("no completion item for '{s}'\n", .{expected.name});
            return error.TestUnexpectedResult;
        };
        const actual: ?CompletionItemKind = if (item.kind) |kind| @fromBackingInt(@intCast(kind)) else null;
        if (actual != expected.completion) {
            std.debug.print("completion kind of '{s}': expected {t}, got {?t}\n", .{ expected.name, expected.completion, actual });
            mismatches += 1;
        }
    }
    if (mismatches != 0) return error.TestExpectedEqual;
}

fn documentSymbolKinds() integration_spec.SpecError!void {
    var fixture: Fixture = undefined;
    try fixture.init("\"hi\"");
    defer fixture.deinit();

    const allocator = test_env.allocator;
    const symbols = try fixture.checker.getDocumentSymbols(allocator, fixture.uri, fixture.source);
    defer {
        for (symbols) |sym| allocator.free(sym.name);
        allocator.free(symbols);
    }

    var mismatches: usize = 0;
    for (expected_kinds) |expected| {
        const symbol = for (symbols) |symbol| {
            if (std.mem.eql(u8, symbol.name, expected.name)) break symbol;
        } else {
            std.debug.print("no document symbol for '{s}'\n", .{expected.name});
            return error.TestUnexpectedResult;
        };
        if (symbol.kind != expected.symbol) {
            std.debug.print("document symbol kind of '{s}': expected {t}, got {t}\n", .{ expected.name, expected.symbol, symbol.kind });
            mismatches += 1;
        }
    }
    if (mismatches != 0) return error.TestExpectedEqual;
}

const nested_source_template =
    \\app [main] {{ pf: platform "{s}" }}
    \\
    \\Outer := [A].{{
    \\    Inner := [B].{{
    \\        x = 1
    \\    }}
    \\    Deep := [C].{{
    \\        Deeper := [D]
    \\    }}
    \\    Pair : (U64, U64)
    \\}}
    \\
    \\main = {s}
    \\
;

/// Completes `main_body` at its end and checks each expected item's kind.
fn expectNestedCompletionKinds(main_body: []const u8, expected: []const struct { []const u8, CompletionItemKind }) integration_spec.SpecError!void {
    const allocator = test_env.allocator;
    var tmp = test_env.tmpDir(.{});
    defer tmp.cleanup();
    const source = try std.fmt.allocPrint(allocator, nested_source_template, .{ test_env.tmp_dir_platform_path, main_body });
    defer allocator.free(source);
    try tmp.dir.writeFile(test_env.io, .{ .sub_path = "main.roc", .data = source });
    const file_path = try tmp.dir.realPathFileAlloc(test_env.io, "main.roc", allocator);
    defer allocator.free(file_path);
    const uri = try lsp.uri.pathToUri(allocator, file_path);
    defer allocator.free(uri);
    var checker = SyntaxChecker.init(allocator, test_env.io, .{}, null);
    defer checker.deinit();
    test_env.configureChecker(&checker, std.fs.path.dirname(file_path) orelse file_path);

    const main_line: u32 = 12;
    const result = try checker.getCompletionsAtPosition(uri, source, main_line, @intCast("main = ".len + main_body.len)) orelse
        return error.MissingCompletionItems;
    defer result.deinit();

    var mismatches: usize = 0;
    for (expected) |entry| {
        const name, const kind = entry;
        const item = for (result.items) |item| {
            if (std.mem.eql(u8, item.label, name)) break item;
        } else {
            std.debug.print("{s}: no completion item for '{s}'\n", .{ main_body, name });
            return error.TestUnexpectedResult;
        };
        const actual: ?CompletionItemKind = if (item.kind) |k| @fromBackingInt(@intCast(k)) else null;
        if (actual != kind) {
            std.debug.print("{s}: completion kind of '{s}': expected {t}, got {?t}\n", .{ main_body, name, kind, actual });
            mismatches += 1;
        }
    }
    if (mismatches != 0) return error.TestExpectedEqual;
}

fn nestedCompletionKinds() integration_spec.SpecError!void {
    try expectNestedCompletionKinds("Outer.", &.{
        .{ "Inner", .@"struct" },
        .{ "Deep", .@"struct" },
        .{ "Pair", .@"struct" },
    });
    // `Deeper` has no members of its own, so only its declaration names it.
    try expectNestedCompletionKinds("Outer.Deep.", &.{
        .{ "Deeper", .@"struct" },
    });
    try expectNestedCompletionKinds("Str.", &.{
        .{ "Utf8Problem", .@"struct" },
    });
}
