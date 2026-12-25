//! Regression tests for https://github.com/roc-lang/roc/issues/10597.
//! The main file that owns a module file is the nearest one: in each folder
//! from the module's own upward, a file the client listed in the `mainFiles`
//! initialization option, or otherwise `main.roc`. A platform module whose
//! annotation-only declarations are listed in the owning platform's `hosted`
//! map then has no diagnostics.

const std = @import("std");
const lsp = @import("lsp");
const helpers = @import("helpers.zig");
const integration_spec = @import("integration_spec.zig");
const test_env = @import("integration_env.zig");

/// Issue 10597 integration specs exported to the LSP harness.
pub const specs = [_]integration_spec.Spec{
    .{ .name = "issue 10597: a hosted child module of a selected non-main.roc platform entrypoint has no diagnostics", .run = hostedChildOfSelectedEntrypointHasNoDiagnostics },
    .{ .name = "issue 10597: a listed main file is used instead of a main.roc in its folder", .run = listedMainFileWinsInItsFolder },
    .{ .name = "issue 10597: a listed main file owns only its folder and the folders below it", .run = listedMainFileOwnsOnlyItsFolder },
    .{ .name = "issue 10597: a main.roc nearer than a listed main file owns the module", .run = nearerMainRocWins },
    .{ .name = "issue 10597: the nearest main.roc owns a module, not the workspace's", .run = nearestMainRocWins },
    .{ .name = "issue 10597: a module outside the workspace belongs to its own main.roc", .run = moduleOutsideWorkspaceUsesItsMainRoc },
    .{ .name = "issue 10597: the client is shown each problem with mainFiles and its other entries are used", .run = mainFilesProblemsAreShown },
    .{ .name = "issue 10597: a mainFiles that is not a list is shown to the client", .run = mainFilesThatIsNotAListIsShown },
    .{ .name = "issue 10597: an absent or null mainFiles shows nothing", .run = absentMainFilesShowsNothing },
};

const platform_source =
    \\platform ""
    \\    requires {
    \\        main! : () => {}
    \\    }
    \\    exposes [Stdout]
    \\    packages {}
    \\    provides { "roc_main": main_for_host! }
    \\    hosted { "roc_stdout_line": Stdout.line! }
    \\    targets: {
    \\        inputs_dir: "targets/",
    \\        x64mac: { inputs: [app] },
    \\        arm64mac: { inputs: [app] },
    \\        x64glibc: { inputs: [app] },
    \\        x64musl: { inputs: [app] },
    \\        arm64musl: { inputs: [app] },
    \\        x64win: { inputs: [app] },
    \\        arm64win: { inputs: [app] },
    \\    }
    \\
    \\import Stdout
    \\
    \\main_for_host! : () => {}
    \\main_for_host! = main!
    \\
;

const stdout_source =
    \\Stdout := [].{
    \\    line! : Str => {}
    \\}
    \\
;

const app_source =
    \\app [main!] { pf: platform "./platform/main.roc" }
    \\
    \\import pf.Stdout
    \\
    \\main! = || Stdout.line!("hi")
    \\
;

const helper_source =
    \\Helper := [].{
    \\    greeting : Str
    \\    greeting = "hi"
    \\}
    \\
;

const no_implementation_message = "This declaration has a type annotation but no implementation.";

const File = struct { path: []const u8, text: []const u8 };

/// The first line of each message the client received, each ending in a newline.
const Received = struct {
    shown: []u8,
    diagnostics: []u8,

    fn deinit(self: Received) void {
        test_env.allocator.free(self.shown);
        test_env.allocator.free(self.diagnostics);
    }
};

/// Write `files`, start a server on the folder `workspace` with
/// `initialization_options`, open `document`, and return what the server sent.
fn openDocument(
    files: []const File,
    workspace: []const u8,
    initialization_options: []const u8,
    document: []const u8,
) integration_spec.SpecError!Received {
    const allocator = test_env.allocator;
    var tmp = test_env.tmpDir(.{});
    defer tmp.cleanup();

    var document_text: []const u8 = "";
    for (files) |file| {
        if (std.fs.path.dirname(file.path)) |dir| try tmp.dir.createDirPath(test_env.io, dir);
        try tmp.dir.writeFile(test_env.io, .{ .sub_path = file.path, .data = file.text });
        if (std.mem.eql(u8, file.path, document)) document_text = file.text;
    }

    const root_path = try tmp.dir.realPathFileAlloc(test_env.io, workspace, allocator);
    defer allocator.free(root_path);
    const root_uri = try helpers.uriFromPath(allocator, root_path);
    defer allocator.free(root_uri);
    const document_path = try tmp.dir.realPathFileAlloc(test_env.io, document, allocator);
    defer allocator.free(document_path);
    const document_uri = try helpers.uriFromPath(allocator, document_path);
    defer allocator.free(document_uri);

    const initialize = try std.fmt.allocPrint(allocator,
        \\{{"jsonrpc":"2.0","id":1,"method":"initialize","params":{{"processId":1,"rootUri":"{s}","capabilities":{{}},"initializationOptions":{s}}}}}
    , .{ root_uri, initialization_options });
    defer allocator.free(initialize);
    const did_open = try std.fmt.allocPrint(allocator,
        \\{{"jsonrpc":"2.0","method":"textDocument/didOpen","params":{{"textDocument":{{"uri":"{s}","languageId":"roc","version":1,"text":{f}}}}}}}
    , .{ document_uri, std.json.fmt(document_text, .{}) });
    defer allocator.free(did_open);

    // The input ends after the open, which checks the document. Shutting down
    // instead would drop that scheduled check.
    const input = try helpers.framedInput(allocator, &.{
        initialize,
        \\{"jsonrpc":"2.0","method":"initialized","params":{}}
        ,
        did_open,
    });
    defer allocator.free(input);

    const reader: std.Io.Reader = .fixed(input);
    var output: [16384]u8 = undefined;
    const writer: std.Io.Writer = .fixed(&output);
    var server = try lsp.server.Server(std.Io.Reader, std.Io.Writer).init(allocator, test_env.io, reader, writer, null, .{});
    test_env.configureChecker(&server.syntax_checker, root_path);
    defer server.deinit();
    try server.run();

    const responses = try helpers.collectResponsesWithIo(allocator, test_env.io, output[0..server.transport.writer.end]);
    defer helpers.freeResponses(allocator, responses);

    var shown: std.ArrayList(u8) = .empty;
    errdefer shown.deinit(allocator);
    var diagnostics: std.ArrayList(u8) = .empty;
    errdefer diagnostics.deinit(allocator);
    var published_for_document = false;
    for (responses, 0..) |response, index| {
        var parsed = try std.json.parseFromSlice(std.json.Value, allocator, response, .{});
        defer parsed.deinit();
        const method = parsed.value.object.get("method") orelse {
            // Nothing precedes the response to `initialize`.
            try std.testing.expectEqual(@as(usize, 0), index);
            continue;
        };
        const params = parsed.value.object.get("params") orelse return error.TestUnexpectedResult;
        if (std.mem.eql(u8, method.string, "window/showMessage")) {
            const kind = params.object.get("type") orelse return error.TestUnexpectedResult;
            try std.testing.expectEqual(@as(i64, 2), kind.integer);
            try appendMessage(&shown, params);
            continue;
        }
        try std.testing.expectEqualStrings("textDocument/publishDiagnostics", method.string);
        const uri = params.object.get("uri") orelse return error.TestUnexpectedResult;
        if (std.mem.eql(u8, uri.string, document_uri)) published_for_document = true;
        const published = params.object.get("diagnostics") orelse return error.TestUnexpectedResult;
        for (published.array.items) |diagnostic| try appendMessage(&diagnostics, diagnostic);
    }
    try std.testing.expect(published_for_document);

    const shown_text = try shown.toOwnedSlice(allocator);
    errdefer allocator.free(shown_text);
    return .{ .shown = shown_text, .diagnostics = try diagnostics.toOwnedSlice(allocator) };
}

fn appendMessage(list: *std.ArrayList(u8), value: std.json.Value) integration_spec.SpecError!void {
    const message = value.object.get("message") orelse return error.TestUnexpectedResult;
    const line_end = std.mem.findScalar(u8, message.string, '\n') orelse message.string.len;
    try list.appendSlice(test_env.allocator, message.string[0..line_end]);
    try list.append(test_env.allocator, '\n');
}

fn expectReceived(
    files: []const File,
    workspace: []const u8,
    initialization_options: []const u8,
    document: []const u8,
    expected_shown: []const u8,
    expected_diagnostics: []const u8,
) integration_spec.SpecError!void {
    const received = try openDocument(files, workspace, initialization_options, document);
    defer received.deinit();
    try std.testing.expectEqualStrings(expected_shown, received.shown);
    try std.testing.expectEqualStrings(expected_diagnostics, received.diagnostics);
}

fn hostedChildOfSelectedEntrypointHasNoDiagnostics() integration_spec.SpecError!void {
    const files = [_]File{
        .{ .path = "platform/main-default.roc", .text = platform_source },
        .{ .path = "platform/Stdout.roc", .text = stdout_source },
    };
    try expectReceived(&files, ".", "{}", "platform/Stdout.roc", "", no_implementation_message ++ "\n");
    try expectReceived(&files, ".",
        \\{"mainFiles":["platform/main-default.roc"]}
    , "platform/Stdout.roc", "", "");
}

fn listedMainFileWinsInItsFolder() integration_spec.SpecError!void {
    const files = [_]File{
        .{ .path = "platform/main.roc", .text = "package [Stdout] {}" },
        .{ .path = "platform/main-default.roc", .text = platform_source },
        .{ .path = "platform/Stdout.roc", .text = stdout_source },
    };
    try expectReceived(&files, ".", "{}", "platform/Stdout.roc", "", no_implementation_message ++ "\n");
    try expectReceived(&files, ".",
        \\{"mainFiles":["platform/main-default.roc"]}
    , "platform/Stdout.roc", "", "");
}

fn listedMainFileOwnsOnlyItsFolder() integration_spec.SpecError!void {
    const files = [_]File{
        .{ .path = "platform/main-default.roc", .text = platform_source },
        .{ .path = "platform/Stdout.roc", .text = stdout_source },
        .{ .path = "examples/Helper.roc", .text = helper_source },
        .{ .path = "examples/Stdout.roc", .text = stdout_source },
    };
    const options =
        \\{"mainFiles":["platform/main-default.roc"]}
    ;
    try expectReceived(&files, ".", options, "examples/Helper.roc", "", "");
    try expectReceived(&files, ".", options, "examples/Stdout.roc", "", no_implementation_message ++ "\n");

    const nested = [_]File{
        .{ .path = "platform/main-default.roc", .text = platform_source },
        .{ .path = "platform/Stdout.roc", .text = stdout_source },
        .{ .path = "platform/Internal/Raw.roc", .text = "import /Stdout\n\nRaw := [].{\n    say! = |text| Stdout.line!(text)\n}\n" },
    };
    try expectReceived(&nested, ".", options, "platform/Internal/Raw.roc", "", "");
}

fn nearerMainRocWins() integration_spec.SpecError!void {
    try expectReceived(&.{
        .{ .path = "main-package.roc", .text = "package [] {}" },
        .{ .path = "platform/main.roc", .text = platform_source },
        .{ .path = "platform/Stdout.roc", .text = stdout_source },
    }, ".",
        \\{"mainFiles":["main-package.roc"]}
    , "platform/Stdout.roc", "", "");
}

fn nearestMainRocWins() integration_spec.SpecError!void {
    try expectReceived(&.{
        .{ .path = "main.roc", .text = app_source },
        .{ .path = "platform/main.roc", .text = platform_source },
        .{ .path = "platform/Stdout.roc", .text = stdout_source },
    }, ".", "{}", "platform/Stdout.roc", "", "");
}

fn moduleOutsideWorkspaceUsesItsMainRoc() integration_spec.SpecError!void {
    try expectReceived(&.{
        .{ .path = "workspace/main.roc", .text = "package [] {}" },
        .{ .path = "elsewhere/main.roc", .text = platform_source },
        .{ .path = "elsewhere/Stdout.roc", .text = stdout_source },
    }, "workspace", "{}", "elsewhere/Stdout.roc", "", "");
}

fn mainFilesProblemsAreShown() integration_spec.SpecError!void {
    try expectReceived(&.{
        .{ .path = "platform/main-default.roc", .text = platform_source },
        .{ .path = "platform/main-wayland.roc", .text = "package [Stdout] {}" },
        .{ .path = "platform/Stdout.roc", .text = stdout_source },
        .{ .path = "folder.roc/Unrelated.roc", .text = helper_source },
    }, ".",
        \\{"mainFiles":["platform/main-defualt.roc","platform/main-default.roc",5,"platform/main-wayland.roc","missing/main-default.roc","README.md","folder.roc"]}
    , "platform/Stdout.roc",
        \\mainFiles: platform/main-defualt.roc does not exist.
        \\mainFiles: platform/main-default.roc and platform/main-wayland.roc are in the same folder. List only one of them.
        \\mainFiles: missing/main-default.roc does not exist.
        \\mainFiles must be a list of paths to .roc files.
        \\
    , "");
}

fn mainFilesThatIsNotAListIsShown() integration_spec.SpecError!void {
    const files = [_]File{
        .{ .path = "platform/main-default.roc", .text = platform_source },
        .{ .path = "platform/Stdout.roc", .text = stdout_source },
    };
    for ([_][]const u8{
        \\{"mainFiles":"platform/main-default.roc"}
        ,
        \\{"mainFiles":{"platform":"main-default.roc"}}
        ,
        \\{"mainFiles":true}
        ,
    }) |options| {
        try expectReceived(&files, ".", options, "platform/Stdout.roc", "mainFiles must be a list of paths to .roc files.\n", no_implementation_message ++ "\n");
    }
}

fn absentMainFilesShowsNothing() integration_spec.SpecError!void {
    const files = [_]File{.{ .path = "Helper.roc", .text = helper_source }};
    for ([_][]const u8{
        "null",
        "{}",
        \\{"mainFiles":null}
        ,
        \\{"mainFiles":[]}
        ,
    }) |options| {
        try expectReceived(&files, ".", options, "Helper.roc", "", "");
    }
}
