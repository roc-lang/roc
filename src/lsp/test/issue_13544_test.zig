//! Regression tests for the LSP offset and UTF-16 bugs
//! (https://github.com/roc-lang/roc/issues/13544).
//!
//! The compiler rewrites CRLF line breaks to LF before it records any source
//! region, so every answer about a CRLF document must convert between LSP
//! positions and those regions through the LF text: a CRLF document gets the
//! same symbols, semantic tokens and completions as the LF document it
//! normalizes to. A method call on an imported type resolves the method in the
//! module that declares the type, for hover and for completion alike.

const std = @import("std");
const lsp = @import("lsp");
const SyntaxChecker = lsp.syntax.SyntaxChecker;
const uri_util = lsp.uri;
const server_module = lsp.server;
const helpers = @import("helpers.zig");
const integration_spec = @import("integration_spec.zig");
const test_env = @import("integration_env.zig");

/// Issue 13544 integration specs exported to the LSP harness.
pub const specs = [_]integration_spec.Spec{
    .{ .name = "issue 13544: document symbols of a CRLF document match its LF form", .run = crlfDocumentSymbolsMatchLf },
    .{ .name = "issue 13544: checked semantic tokens of a CRLF document match its LF form", .run = crlfSemanticTokensMatchLf },
    .{ .name = "issue 13544: completion in a CRLF document sees the block's locals", .run = crlfCompletionSeesBlockLocals },
    .{ .name = "issue 13544: hover on a method of an imported type shows the method's type", .run = hoverOnImportedMethodShowsItsType },
    .{ .name = "issue 13544: completion after a dot lists the methods of an imported type", .run = completionListsImportedTypeMethods },
};

/// A program whose later lines hold definitions and a block local, so that
/// a position counted in CRLF bytes lands well past the one it names.
const crlf_source_template =
    \\app [process_string] {{ pf: platform "{s}" }}
    \\
    \\# one
    \\# two
    \\# three
    \\# four
    \\# five
    \\# six
    \\
    \\Shade := [Light, Dark]
    \\
    \\greeting = "hi"
    \\
    \\process_string = |input| {{
    \\    long_local_name = Str.concat(input, greeting)
    \\    long_local_name
    \\}}
    \\
;

/// `shout` is declared on line 3 of `Greeting.roc`; the app calls it on line 4.
const imported_source_template =
    \\app [process_string] {{ pf: platform "{s}" }}
    \\
    \\import Greeting
    \\
    \\process_string = |input| Greeting.make(input).shout()
    \\
;

/// A local of the imported type `Greeting`, whose method is called on line 6.
const imported_local_source_template =
    \\app [process_string] {{ pf: platform "{s}" }}
    \\
    \\import Greeting
    \\
    \\process_string = |input| {{
    \\    greeting = Greeting.make(input)
    \\    greeting.shout()
    \\}}
    \\
;

const greeting_source =
    \\Greeting := Str.{
    \\    make : Str -> Greeting
    \\    make = |str| Greeting.(str)
    \\    shout : Greeting -> Str
    \\    shout = |Greeting.(str)| Str.with_ascii_uppercased(str)
    \\}
    \\
;

const Sibling = struct {
    name: []const u8,
    source: []const u8,
};

/// One checked app document, with any sibling modules it imports.
const Fixture = struct {
    tmp: test_env.TmpDir,
    source: []u8,
    file_path: [:0]u8,
    file_uri: []u8,
    checker: SyntaxChecker,

    /// `template` formatted with the platform path, with every line break
    /// written as `line_break`.
    fn init(fixture: *Fixture, comptime template: []const u8, line_break: []const u8, siblings: []const Sibling) integration_spec.SpecError!void {
        const allocator = test_env.allocator;
        fixture.tmp = test_env.tmpDir(.{});
        errdefer fixture.tmp.cleanup();

        for (siblings) |sibling| {
            try fixture.tmp.dir.writeFile(test_env.io, .{ .sub_path = sibling.name, .data = sibling.source });
        }

        const lf_source = try std.fmt.allocPrint(allocator, template, .{test_env.tmp_dir_platform_path});
        defer allocator.free(lf_source);
        fixture.source = try std.mem.replaceOwned(u8, allocator, lf_source, "\n", line_break);
        errdefer allocator.free(fixture.source);

        try fixture.tmp.dir.writeFile(test_env.io, .{ .sub_path = "main.roc", .data = fixture.source });
        fixture.file_path = try fixture.tmp.dir.realPathFileAlloc(test_env.io, "main.roc", allocator);
        errdefer allocator.free(fixture.file_path);
        fixture.file_uri = try uri_util.pathToUri(allocator, fixture.file_path);
        errdefer allocator.free(fixture.file_uri);

        fixture.checker = SyntaxChecker.init(allocator, test_env.io, .{}, null);
        errdefer fixture.checker.deinit();
        fixture.checker.cache_config.cache_dir = std.fs.path.dirname(fixture.file_path) orelse fixture.file_path;

        const publish_sets = try fixture.checker.check(fixture.file_uri, fixture.source, null, null);
        defer {
            for (publish_sets) |*set| set.deinit(allocator);
            allocator.free(publish_sets);
        }
        var problem_count: usize = 0;
        for (publish_sets) |set| {
            problem_count += set.diagnostics.len;
            for (set.diagnostics) |diagnostic| std.debug.print("\n{s}\n", .{diagnostic.message});
        }
        try std.testing.expectEqual(@as(usize, 0), problem_count);
    }

    fn deinit(fixture: *Fixture) void {
        const allocator = test_env.allocator;
        fixture.checker.deinit();
        allocator.free(fixture.file_uri);
        allocator.free(fixture.file_path);
        allocator.free(fixture.source);
        fixture.tmp.cleanup();
    }

    /// Whether completion at `line`:`character` offers `label`.
    fn completionOffers(fixture: *Fixture, text: []const u8, line: u32, character: u32, label: []const u8) integration_spec.SpecError!bool {
        const result = try fixture.checker.getCompletionsAtPosition(fixture.file_uri, text, line, character) orelse return false;
        defer result.deinit();
        for (result.items) |item| {
            if (std.mem.eql(u8, item.label, label)) return true;
        }
        return false;
    }
};

fn crlfDocumentSymbolsMatchLf() integration_spec.SpecError!void {
    const allocator = test_env.allocator;

    var lf: Fixture = undefined;
    try lf.init(crlf_source_template, "\n", &.{});
    defer lf.deinit();
    var crlf: Fixture = undefined;
    try crlf.init(crlf_source_template, "\r\n", &.{});
    defer crlf.deinit();

    const lf_symbols = try lf.checker.getDocumentSymbols(allocator, lf.file_uri, lf.source);
    defer {
        for (lf_symbols) |*symbol| allocator.free(symbol.name);
        allocator.free(lf_symbols);
    }
    const crlf_symbols = try crlf.checker.getDocumentSymbols(allocator, crlf.file_uri, crlf.source);
    defer {
        for (crlf_symbols) |*symbol| allocator.free(symbol.name);
        allocator.free(crlf_symbols);
    }

    try std.testing.expect(lf_symbols.len > 0);
    try std.testing.expectEqual(lf_symbols.len, crlf_symbols.len);
    for (lf_symbols, crlf_symbols) |lf_symbol, crlf_symbol| {
        try std.testing.expectEqualStrings(lf_symbol.name, crlf_symbol.name);
        try std.testing.expectEqual(lf_symbol.location.range, crlf_symbol.location.range);
    }
}

fn crlfSemanticTokensMatchLf() integration_spec.SpecError!void {
    const allocator = test_env.allocator;

    const lf_tokens = try semanticTokensResponse(crlf_source_template, "\n");
    defer allocator.free(lf_tokens);
    const crlf_tokens = try semanticTokensResponse(crlf_source_template, "\r\n");
    defer allocator.free(crlf_tokens);

    try std.testing.expectEqualStrings(lf_tokens, crlf_tokens);
}

/// The body of the server's answer to a full semantic tokens request for
/// `template` written with `line_break`, after the document was checked.
fn semanticTokensResponse(comptime template: []const u8, line_break: []const u8) integration_spec.SpecError![]u8 {
    const allocator = test_env.allocator;
    var tmp = test_env.tmpDir(.{});
    defer tmp.cleanup();

    const lf_source = try std.fmt.allocPrint(allocator, template, .{test_env.tmp_dir_platform_path});
    defer allocator.free(lf_source);
    const source = try std.mem.replaceOwned(u8, allocator, lf_source, "\n", line_break);
    defer allocator.free(source);

    try tmp.dir.writeFile(test_env.io, .{ .sub_path = "main.roc", .data = source });
    const file_path = try tmp.dir.realPathFileAlloc(test_env.io, "main.roc", allocator);
    defer allocator.free(file_path);
    const file_uri = try uri_util.pathToUri(allocator, file_path);
    defer allocator.free(file_uri);
    const tmp_path = std.fs.path.dirname(file_path) orelse file_path;

    const open_body = try std.fmt.allocPrint(allocator,
        \\{{"jsonrpc":"2.0","method":"textDocument/didOpen","params":{{"textDocument":{{"uri":"{s}","version":1,"text":{f}}}}}}}
    , .{ file_uri, std.json.fmt(source, .{}) });
    defer allocator.free(open_body);
    const tokens_body = try std.fmt.allocPrint(allocator,
        \\{{"jsonrpc":"2.0","id":2,"method":"textDocument/semanticTokens/full","params":{{"textDocument":{{"uri":"{s}"}}}}}}
    , .{file_uri});
    defer allocator.free(tokens_body);

    const input = try helpers.framedInput(allocator, &.{
        \\{"jsonrpc":"2.0","id":1,"method":"initialize","params":{"processId":1,"rootUri":null,"clientInfo":{"name":"test"},"capabilities":{}}}
        ,
        \\{"jsonrpc":"2.0","method":"initialized","params":{}}
        ,
        open_body,
        tokens_body,
        \\{"jsonrpc":"2.0","id":3,"method":"shutdown"}
        ,
        \\{"jsonrpc":"2.0","method":"exit"}
        ,
    });
    defer allocator.free(input);

    const reader_stream: std.Io.Reader = .fixed(input);
    const writer_buffer = try allocator.alloc(u8, 1 << 20);
    defer allocator.free(writer_buffer);
    const writer_stream: std.Io.Writer = .fixed(writer_buffer);

    var server = try server_module.Server(std.Io.Reader, std.Io.Writer).init(allocator, test_env.io, reader_stream, writer_stream, null, .{});
    test_env.configureChecker(&server.syntax_checker, tmp_path);
    defer server.deinit();
    try server.run();

    const responses = try helpers.collectResponsesWithIo(allocator, test_env.io, writer_buffer[0..server.transport.writer.end]);
    defer helpers.freeResponses(allocator, responses);

    for (responses) |body| {
        if (std.mem.find(u8, body, "\"id\":2") != null) return try allocator.dupe(u8, body);
    }
    return error.TestUnexpectedResult;
}

fn crlfCompletionSeesBlockLocals() integration_spec.SpecError!void {
    var lf: Fixture = undefined;
    try lf.init(crlf_source_template, "\n", &.{});
    defer lf.deinit();
    var crlf: Fixture = undefined;
    try crlf.init(crlf_source_template, "\r\n", &.{});
    defer crlf.deinit();

    // After `long_local_name` on line 15 (zero-based), the block's last line.
    try std.testing.expect(try lf.completionOffers(lf.source, 15, 19, "long_local_name"));
    try std.testing.expect(try crlf.completionOffers(crlf.source, 15, 19, "long_local_name"));
}

fn hoverOnImportedMethodShowsItsType() integration_spec.SpecError!void {
    var fixture: Fixture = undefined;
    try fixture.init(imported_source_template, "\n", &.{.{ .name = "Greeting.roc", .source = greeting_source }});
    defer fixture.deinit();

    // Inside `shout` in `Greeting.make(input).shout()` on line 4.
    const result = try fixture.checker.getTypeAtPosition(fixture.file_uri, fixture.source, 4, 48) orelse {
        std.debug.print("\nhover returned null at 4:48\n", .{});
        return error.TestUnexpectedResult;
    };
    defer test_env.allocator.free(result.type_str);
    if (std.mem.find(u8, result.type_str, "Greeting -> Str") == null) {
        std.debug.print("\nhover at 4:48 was:\n{s}\nexpected the method type `Greeting -> Str`\n", .{result.type_str});
        return error.TestUnexpectedResult;
    }
}

fn completionListsImportedTypeMethods() integration_spec.SpecError!void {
    var fixture: Fixture = undefined;
    try fixture.init(imported_local_source_template, "\n", &.{.{ .name = "Greeting.roc", .source = greeting_source }});
    defer fixture.deinit();

    const incomplete = try std.mem.replaceOwned(u8, test_env.allocator, fixture.source, "greeting.shout()", "greeting.");
    defer test_env.allocator.free(incomplete);

    // Right after the dot in `greeting.` on line 6.
    try std.testing.expect(try fixture.completionOffers(incomplete, 6, 13, "shout"));
}
