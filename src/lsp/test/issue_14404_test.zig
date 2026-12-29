//! Regression tests for https://github.com/roc-lang/roc/issues/14404.
//!
//! Accepting an inlay hint, or running the "Annotate" code action, keeps a
//! program that compiles compiling. That includes functions whose inferred
//! result is a tag union that their uses turn into a `Try` or a `Bool`: the
//! inserted annotation must still allow those uses, or the editor must offer
//! no edit.

const std = @import("std");
const lsp = @import("lsp");
const compile = @import("compile");
const roc_target = @import("roc_target");
const SyntaxChecker = lsp.syntax.SyntaxChecker;
const BuildEnv = compile.BuildEnv;
const integration_spec = @import("integration_spec.zig");
const test_env = @import("integration_env.zig");

/// Issue 14404 integration specs exported to the LSP harness.
pub const specs = [_]integration_spec.Spec{
    .{ .name = "issue 14404: accepting the hint for main! keeps the program compiling", .run = mainHint },
    .{ .name = "issue 14404: accepting the hint for a function used with ? keeps the program compiling", .run = tryHint },
    .{ .name = "issue 14404: accepting the hint for a function used as a condition keeps the program compiling", .run = boolHint },
    .{ .name = "issue 14404: annotating main! with a code action keeps the program compiling", .run = mainCodeAction },
};

/// The programs under test have no header, so they run on the default platform.
/// `roc check` compiles such a program with this wiring above it, which names
/// the platform and binds `echo!`.
const default_app_wiring =
    \\app [main!] { pf: platform "./platform/main.roc" }
    \\
    \\import pf.Echo
    \\
    \\echo! = |msg| Echo.line!(msg)
    \\
    \\
;

/// Requires the same type of `main!` as the default platform does.
const platform_source =
    \\platform ""
    \\    requires {} { main! : List(Str) => Try(_, [Exit(I8), ..]) }
    \\    exposes [Echo]
    \\    packages {}
    \\    provides { "roc_main": main_for_host! }
    \\    hosted { "roc_echo_line": Echo.line! }
    \\
    \\import Echo
    \\
    \\main_for_host! : List(Str) => I8
    \\main_for_host! = |args| match main!(args) {
    \\    Ok(_) => 0
    \\    Err(Exit(code)) => code
    \\    Err(_) => 1
    \\}
    \\
;

const echo_source =
    \\Echo := [].{
    \\    line! : Str => {}
    \\}
    \\
;

const main_source =
    \\main! = |_| {
    \\    echo!("hi")
    \\    Ok({})
    \\}
    \\
;

const try_source =
    \\step = |n| if n > 10.U8 Err(Big) else Ok(n)
    \\
    \\both = |n| {
    \\    m = step(n)?
    \\    if m == 3 { Err(Three) } else { Ok(m) }
    \\}
    \\
    \\expect both(4) == Ok(4)
    \\
    \\main! : List(Str) => Try({}, _)
    \\main! = |_| Ok({})
    \\
;

const bool_source =
    \\is_zero = |n| if n == 0.U8 True else False
    \\
    \\expect if is_zero(0) { True } else { False }
    \\
    \\main! : List(Str) => Try({}, _)
    \\main! = |_| Ok({})
    \\
;

fn mainHint() integration_spec.SpecError!void {
    try expectHintKeepsProgramCompiling(main_source, "main!");
}

fn tryHint() integration_spec.SpecError!void {
    try expectHintKeepsProgramCompiling(try_source, "step");
}

fn boolHint() integration_spec.SpecError!void {
    try expectHintKeepsProgramCompiling(bool_source, "is_zero");
}

fn mainCodeAction() integration_spec.SpecError!void {
    const allocator = test_env.allocator;
    var program: Program = undefined;
    try program.init(main_source);
    defer program.deinit();
    try program.expectCompiles();

    var checker = SyntaxChecker.init(allocator, test_env.io, .{}, null);
    defer checker.deinit();
    test_env.configureChecker(&checker, program.dir_path);

    const line = try definitionLine(main_source, "main!");
    const result = try checker.getCodeActions(program.uri, main_source, line, 0, line, 0) orelse
        return error.MissingResult;
    defer result.deinit(allocator);

    for (result.actions) |action| {
        if (!std.mem.startsWith(u8, action.title, "Annotate 'main!'")) continue;
        try expectInsertionKeepsProgramCompiling(main_source, action.range.start_line, action.new_text);
    }
}

/// Request the inlay hints of `source`, and expect that applying the edit of
/// the hint for the top-level `name` leaves a program that compiles.
fn expectHintKeepsProgramCompiling(source: []const u8, name: []const u8) integration_spec.SpecError!void {
    const allocator = test_env.allocator;
    var program: Program = undefined;
    try program.init(source);
    defer program.deinit();
    try program.expectCompiles();

    var checker = SyntaxChecker.init(allocator, test_env.io, .{}, null);
    defer checker.deinit();
    test_env.configureChecker(&checker, program.dir_path);

    const line = try definitionLine(source, name);
    const result = try checker.getInlayHints(program.uri, source, line, line) orelse
        return error.MissingResult;
    defer result.deinit(allocator);

    const hint = for (result.hints) |hint| {
        if (hint.line == line and hint.character == name.len) break hint;
    } else {
        std.debug.print("no inlay hint for '{s}'\n", .{name});
        return error.TestUnexpectedResult;
    };

    // A hint without an edit cannot break the program.
    const edit = hint.edit orelse return;
    try expectInsertionKeepsProgramCompiling(source, edit.range.start_line, edit.new_text);
}

/// The zero-based line of `source` that starts with `name = `.
fn definitionLine(source: []const u8, name: []const u8) integration_spec.SpecError!u32 {
    var lines = std.mem.splitScalar(u8, source, '\n');
    var line: u32 = 0;
    while (lines.next()) |text| : (line += 1) {
        if (std.mem.startsWith(u8, text, name) and std.mem.startsWith(u8, text[name.len..], " = ")) return line;
    }
    return error.TestUnexpectedResult;
}

/// Insert `new_text` at the start of line `line` of `source`, and expect the
/// resulting program to compile.
fn expectInsertionKeepsProgramCompiling(source: []const u8, line: u32, new_text: []const u8) integration_spec.SpecError!void {
    var offset: usize = 0;
    for (0..line) |_| {
        offset = (std.mem.findScalarPos(u8, source, offset, '\n') orelse return error.TestUnexpectedResult) + 1;
    }
    const annotated = try std.mem.concat(test_env.allocator, u8, &.{ source[0..offset], new_text, source[offset..] });
    defer test_env.allocator.free(annotated);

    var program: Program = undefined;
    try program.init(annotated);
    defer program.deinit();
    try program.expectCompiles();
}

/// One headerless program, written to its own temporary directory as
/// `main.roc`, next to `app.roc`, the same program with its platform wired in.
const Program = struct {
    tmp: test_env.TmpDir,
    source: []const u8,
    dir_path: [:0]u8,
    app_path: [:0]u8,
    uri: []u8,

    fn init(program: *Program, source: []const u8) integration_spec.SpecError!void {
        const allocator = test_env.allocator;
        program.source = source;
        program.tmp = test_env.tmpDir(.{});
        errdefer program.tmp.cleanup();
        try program.tmp.dir.writeFile(test_env.io, .{ .sub_path = "main.roc", .data = source });
        const app_source = try std.mem.concat(allocator, u8, &.{ default_app_wiring, source });
        defer allocator.free(app_source);
        try program.tmp.dir.writeFile(test_env.io, .{ .sub_path = "app.roc", .data = app_source });
        try program.tmp.dir.createDirPath(test_env.io, "platform");
        try program.tmp.dir.writeFile(test_env.io, .{ .sub_path = "platform/main.roc", .data = platform_source });
        try program.tmp.dir.writeFile(test_env.io, .{ .sub_path = "platform/Echo.roc", .data = echo_source });
        program.dir_path = try program.tmp.dir.realPathFileAlloc(test_env.io, ".", allocator);
        errdefer allocator.free(program.dir_path);
        program.app_path = try program.tmp.dir.realPathFileAlloc(test_env.io, "app.roc", allocator);
        errdefer allocator.free(program.app_path);
        const main_path = try program.tmp.dir.realPathFileAlloc(test_env.io, "main.roc", allocator);
        defer allocator.free(main_path);
        program.uri = try lsp.uri.pathToUri(allocator, main_path);
    }

    fn deinit(program: *Program) void {
        const allocator = test_env.allocator;
        allocator.free(program.uri);
        allocator.free(program.app_path);
        allocator.free(program.dir_path);
        program.tmp.cleanup();
    }

    /// Compile the program with its platform, as `roc check` does, and expect
    /// no errors. `SyntaxChecker.check` would not do here: it does not relate
    /// a headerless program's `main!` to the type the platform requires.
    fn expectCompiles(program: *const Program) integration_spec.SpecError!void {
        const allocator = test_env.allocator;
        var build_env = try BuildEnv.init(allocator, .single_threaded, 1, roc_target.RocTarget.detectNative(), program.dir_path, test_env.io, .lss);
        defer build_env.deinit();
        build_env.build(program.app_path) catch |err| {
            std.debug.print("build failed with {t}:\n{s}\n", .{ err, program.source });
            return error.TestUnexpectedResult;
        };

        const drained = try build_env.drainReports();
        defer build_env.freeDrainedReports(drained);

        var errors: usize = 0;
        for (drained) |module_reports| {
            for (module_reports.reports) |*report| {
                if (report.severity == .warning) continue;
                if (errors == 0) std.debug.print("expected no errors in:\n{s}\n", .{program.source});
                var rendered: std.Io.Writer.Allocating = .init(allocator);
                defer rendered.deinit();
                report.render(&rendered.writer, .markdown) catch return error.OutOfMemory;
                std.debug.print("{s}\n", .{rendered.written()});
                errors += 1;
            }
        }
        try std.testing.expectEqual(@as(usize, 0), errors);
    }
};
