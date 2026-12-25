//! Regression test for https://github.com/roc-lang/roc/issues/10597.
//! A platform entrypoint may have a name other than `main.roc`. The client
//! selects it for the workspace with the `main` initialization option, a path
//! relative to `rootUri`, which gives the language server the same main-file
//! context as `roc check --main`. A child module whose annotation-only
//! declarations are listed in that entrypoint's `hosted` map then has no
//! diagnostics.

const std = @import("std");
const lsp = @import("lsp");
const helpers = @import("helpers.zig");
const integration_spec = @import("integration_spec.zig");
const test_env = @import("integration_env.zig");

/// Issue 10597 integration specs exported to the LSP harness.
pub const specs = [_]integration_spec.Spec{
    .{ .name = "issue 10597: a hosted child module of a selected non-main.roc platform entrypoint has no diagnostics", .run = hostedChildOfSelectedEntrypointHasNoDiagnostics },
};

const entrypoint = "platform/main-default.roc";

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

fn hostedChildOfSelectedEntrypointHasNoDiagnostics() integration_spec.SpecError!void {
    const allocator = test_env.allocator;
    var tmp = test_env.tmpDir(.{});
    defer tmp.cleanup();

    try tmp.dir.createDirPath(test_env.io, "platform");
    try tmp.dir.writeFile(test_env.io, .{ .sub_path = entrypoint, .data = platform_source });
    try tmp.dir.writeFile(test_env.io, .{ .sub_path = "platform/Stdout.roc", .data = stdout_source });

    const root_path = try tmp.dir.realPathFileAlloc(test_env.io, ".", allocator);
    defer allocator.free(root_path);
    const root_uri = try helpers.uriFromPath(allocator, root_path);
    defer allocator.free(root_uri);
    const stdout_path = try tmp.dir.realPathFileAlloc(test_env.io, "platform/Stdout.roc", allocator);
    defer allocator.free(stdout_path);
    const stdout_uri = try helpers.uriFromPath(allocator, stdout_path);
    defer allocator.free(stdout_uri);

    const initialize = try std.fmt.allocPrint(allocator,
        \\{{"jsonrpc":"2.0","id":1,"method":"initialize","params":{{"processId":1,"rootUri":"{s}","capabilities":{{}},"initializationOptions":{{"main":"{s}"}}}}}}
    , .{ root_uri, entrypoint });
    defer allocator.free(initialize);
    const did_open = try std.fmt.allocPrint(allocator,
        \\{{"jsonrpc":"2.0","method":"textDocument/didOpen","params":{{"textDocument":{{"uri":"{s}","languageId":"roc","version":1,"text":{f}}}}}}}
    , .{ stdout_uri, std.json.fmt(@as([]const u8, stdout_source), .{}) });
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

    var published_for_stdout = false;
    var problem_count: usize = 0;
    for (responses) |response| {
        var parsed = try std.json.parseFromSlice(std.json.Value, allocator, response, .{});
        defer parsed.deinit();
        const method = parsed.value.object.get("method") orelse continue;
        if (!std.mem.eql(u8, method.string, "textDocument/publishDiagnostics")) continue;

        const params = parsed.value.object.get("params") orelse return error.TestUnexpectedResult;
        const uri = params.object.get("uri") orelse return error.TestUnexpectedResult;
        const diagnostics = params.object.get("diagnostics") orelse return error.TestUnexpectedResult;
        if (std.mem.eql(u8, uri.string, stdout_uri)) published_for_stdout = true;
        for (diagnostics.array.items) |diagnostic| {
            problem_count += 1;
            const message = diagnostic.object.get("message") orelse return error.TestUnexpectedResult;
            std.debug.print("\n{s}: {s}\n", .{ uri.string, message.string });
        }
    }
    try std.testing.expect(published_for_stdout);
    try std.testing.expectEqual(@as(usize, 0), problem_count);
}
