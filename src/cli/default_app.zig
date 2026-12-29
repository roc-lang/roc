//! Staging for Roc files that run on the built-in Echo platform.
//!
//! Two kinds of file get that platform: a headerless file with a `main!`
//! declaration, and an `app` header that names no platform. Both are compiled
//! as an app rooted at a staged copy that names the Echo platform placed
//! beside it, so the rest of the pipeline sees an ordinary app.
//!
//! The staged copy keeps the user's source byte-for-byte after the wiring the
//! staging adds, and never adds or removes a line inside it, so a diagnostic's
//! line number in the staged copy maps back to the user's file by subtracting
//! `header_lines` and its byte offset by subtracting `header_len`.

const std = @import("std");
const base = @import("base");
const parse = @import("parse");
const check = @import("check");

const Allocator = std.mem.Allocator;
const Report = @import("reporting").Report;

/// Echo's only requirement is `main!`. A direct lambda whose argument binds
/// nothing, or whose binder has no resolved uses (including in nested
/// closures), accepts the empty list in place of the process arguments.
/// A computed callable receives the full ABI, as does a pattern match:
/// matching the list itself can observe it without referencing a binder.
pub fn ignoresProcessArgs(platform: *const check.CheckedArtifact.Module, app: *const check.CheckedArtifact.Module) bool {
    const requirements = platform.platform_required_bindings.bindings.items();
    if (platform.platform_required_bindings.checked_error_requires.items().len != 0) return false;
    std.debug.assert(requirements.len == 1);
    const required = switch (requirements[0].value_use) {
        .procedure_value => |value| value.procedure.binding.platform_required,
        .const_value => return false,
    };
    std.debug.assert(required.artifact.eql(app.key.digest()));
    const binding = app.top_level_procedure_bindings.get(required.procedure_binding);
    const template = switch (binding.body) {
        .direct_template => |direct| direct.template.checked,
        .callable_eval_template, .checked_error => return false,
    };
    const root = switch (app.checked_procedure_templates.get(template.template).body) {
        .checked_body => |expr| expr,
        .unimplemented => return false,
        .entry_wrapper, .intrinsic_wrapper => unreachable, // Echo requires a direct app procedure here, not a value entry wrapper or a builtin intrinsic
    };
    const bodies = app.bodies();
    const args = switch (bodies.exprData(root)) {
        .lambda => |lambda| lambda.args,
        .closure => |closure| bodies.exprDataOf(closure.lambda, .lambda).args,
        .hosted_lambda, .runtime_error, .anno_only, .ellipsis => return false,
        .numeral, .str, .str_segment, .bytes_literal, .list, .empty_list, .tuple, .record, .empty_record, .tag, .nominal, .zero_argument_tag => return false,
        .lookup_local, .lookup_external, .lookup_required, .field_access, .tuple_access => return false,
        .match_, .if_, .block, .crash, .dbg, .expect_err, .expect, .break_, .return_, .for_ => return false,
        .call, .binop, .unary_minus, .dispatch_call, .interpolation, .structural_eq, .structural_hash, .method_eq, .type_dispatch_call, .run_low_level => return false,
    };
    std.debug.assert(args.len == 1);
    const param = args[0];
    switch (bodies.patternDataKind(param)) {
        .underscore => return true,
        .assign => {
            var refs = app.resolved_value_refs.iterator();
            while (refs.next()) |record| {
                if (record.ref == .local_param and record.ref.local_param.binder == param) return false;
            }
            return true;
        },
        .as, .applied_tag, .nominal, .record_destructure, .list, .tuple, .numeral_literal, .str_literal, .str_interpolation, .runtime_error => return false,
    }
}

/// The shorthand the staged app uses for the Echo platform. A platform-less
/// app header may already use this name for a package of its own, in which
/// case `stage` picks the next free `pf2`, `pf3`, ... instead.
const preferred_platform_alias = "pf";

/// Where the staged app finds the Echo platform, relative to the staged app
/// itself. Keeping this relative keeps a staged app's source identical from
/// run to run, which is what lets the checked-module cache hit across runs
/// however the staging directory is chosen.
pub const platform_dir_name = ".roc_echo_platform";
const platform_main_spec = "./" ++ platform_dir_name ++ "/main.roc";

/// The wiring prepended to a headerless file: the app header naming the Echo
/// platform, and `echo!` bound to the platform's hosted function.
const headerless_wiring =
    "app [main!] { " ++ preferred_platform_alias ++ ": platform \"" ++ platform_main_spec ++ "\" }\n\n" ++
    "import " ++ preferred_platform_alias ++ ".Echo\n\n" ++
    "echo! = |msg| Echo.line!(msg)\n\n";

/// Which shape of source was staged.
pub const Kind = enum {
    /// A file with no header at all and a `main!` declaration.
    headerless,
    /// An `app` header that names packages but no platform.
    platformless_app,
};

/// Whether the caller needs an application entrypoint. Checking also accepts
/// type modules; running and building must reject non-app roots before
/// platform setup.
pub const Purpose = enum { checking, running, building };

/// Preparation either supplies default-platform wiring, leaves an explicit
/// app/plain module unchanged, or reports why the root cannot be prepared.
/// Reports own their source excerpts and outlive the temporary parser state.
pub const Result = union(enum) {
    unmodified,
    staged: Staged,
    invalid: std.ArrayList(Report),

    pub fn deinit(self: *Result, gpa: Allocator) void {
        switch (self.*) {
            .unmodified => {},
            .staged => |*staged| staged.deinit(gpa),
            .invalid => |*reports| {
                for (reports.items) |*report| report.deinit();
                reports.deinit(gpa);
            },
        }
        self.* = undefined;
    }
};

/// A staged default app: what the compiler compiles, plus what it takes to
/// map its diagnostics back to the file the user wrote.
pub const Staged = struct {
    kind: Kind,
    /// The user's source with line endings normalized. Owned.
    original_source: []const u8,
    /// The source the compiler compiles. Owned.
    synthetic_source: []const u8,
    /// Bytes the staging inserted before the user's body.
    header_len: usize,
    /// Lines the staging inserted before the user's body.
    header_lines: u32,

    pub fn deinit(self: *Staged, gpa: Allocator) void {
        gpa.free(self.original_source);
        gpa.free(self.synthetic_source);
        self.* = undefined;
    }
};

/// Errors staging can produce. Invalid source is returned as reports.
pub const Error = Allocator.Error;

/// Parse the root once to validate its requested use and prepare default-app
/// wiring. `source_dir` anchors relative package paths; `source_path` is the
/// user's filename for diagnostics. The result owns its buffers and reports.
pub fn stage(
    gpa: Allocator,
    source_dir: []const u8,
    source: []const u8,
    purpose: Purpose,
    source_path: []const u8,
) Error!Result {
    const normalized = try base.source_utils.normalizeLineEndingsAlloc(gpa, source);
    const original_source = normalized.data;
    var source_transferred = false;
    defer if (normalized.allocated and !source_transferred) gpa.free(original_source);

    var env = try base.CommonEnv.init(gpa, original_source);
    defer env.deinit(gpa);

    const ast = try parse.file(gpa, &env);
    defer ast.deinit();

    if (ast.hasErrors()) {
        // Check's normal discovery path reports these against the original file.
        if (purpose == .checking) return .unmodified;

        try env.calcLineStarts(gpa);
        var result: Result = .{ .invalid = .empty };
        errdefer result.deinit(gpa);
        try check.module_reports.appendSyntax(gpa, &result.invalid, ast, &env, source_path);
        return result;
    }

    switch (ast.rootAppKind()) {
        .explicit_platform => return .unmodified,
        .non_app => {
            if (purpose == .checking) return .unmodified;

            try env.calcLineStarts(gpa);
            var result: Result = .{ .invalid = .empty };
            errdefer result.deinit(gpa);
            try result.invalid.ensureTotalCapacity(gpa, 1);
            result.invalid.appendAssumeCapacity(try notAnAppReport(gpa, ast, &env, purpose, source_path));
            return result;
        },
        .default_platform => {},
    }

    // Only a staged app needs to retain the source beyond this call. Plain
    // modules, explicit-platform apps, and diagnostics can borrow it to parse.
    const owned_source = if (normalized.allocated) original_source else try gpa.dupe(u8, original_source);
    errdefer if (!normalized.allocated) gpa.free(owned_source);
    const header = ast.store.getHeader(ast.store.getFile().header);
    const staged: Staged = switch (header) {
        .type_module, .default_app => .{
            .kind = .headerless,
            .original_source = owned_source,
            .synthetic_source = try std.mem.concat(gpa, u8, &.{ headerless_wiring, original_source }),
            .header_len = headerless_wiring.len,
            .header_lines = countNewlines(headerless_wiring),
        },
        .app => |app| try stagePlatformlessApp(gpa, source_dir, owned_source, ast, app),
        .module, .package, .platform, .hosted, .malformed => unreachable, // rootAppKind classifies these headers as non_app, handled above
    };
    source_transferred = true;
    return .{ .staged = staged };
}

/// Explain why a root that is not an app cannot be run or built. A root with a
/// header shows that header, since the header is what makes it something other
/// than an app. A headerless root lacks a `main!` function, and nothing in its
/// text is the problem, so its report is about the file as a whole.
fn notAnAppReport(
    gpa: Allocator,
    ast: *parse.AST,
    env: *const base.CommonEnv,
    purpose: Purpose,
    source_path: []const u8,
) Error!Report {
    const headline, const alternative = switch (purpose) {
        .running => .{ "This file cannot be run because it is not an app or a default app.", "run the file that imports it instead." },
        .building => .{ "This file cannot be built because it is not an app or a default app.", "build the file that imports it instead." },
        .checking => unreachable, // stage returns .unmodified for a checked non-app before reporting
    };

    var report = try Report.init(gpa, "Execution Requires App Or Default App", headline, .runtime_error, .build);
    errdefer report.deinit();

    const header = ast.store.getHeader(ast.store.getFile().header);
    const keyword: ?[]const u8 = switch (header) {
        .type_module => null,
        .module => "module",
        .package => "package",
        .platform => "platform",
        .hosted => "hosted",
        .app, .default_app, .malformed => unreachable, // stage reports only non_app roots without parse errors, and a malformed header is a parse error
    };

    if (keyword) |kw| {
        const region = ast.tokenizedRegionToRegion(header.to_tokenized_region());
        try report.document.addSourceRegion(env.calcRegionInfo(region), .error_highlight, source_path, env.source, env.line_starts.items());
        try report.document.addLineBreak();
        try report.document.addReflowingText("It has a ");
        try report.document.addInlineCode(kw);
        try report.document.addReflowingText(" header instead of an ");
        try report.document.addInlineCode("app");
        try report.document.addReflowingText(" header.");
        try report.document.addLineBreaks(2);
        try report.document.addReflowingText("To make it an app, replace that header with an ");
        try report.document.addInlineCode("app");
        try report.document.addReflowingText(" header that names a platform:");
        try report.document.addLineBreaks(2);
        try report.document.addCodeBlock("app [main!] { pf: platform \"...\" }");
        try report.document.addLineBreaks(2);
    } else {
        try report.document.addReflowingText("It has no ");
        try report.document.addInlineCode("app");
        try report.document.addReflowingText(" header and no ");
        try report.document.addInlineCode("main!");
        try report.document.addReflowingText(" function.");
        try report.document.addLineBreaks(2);
        try report.document.addReflowingText("To make it a default app, add a ");
        try report.document.addInlineCode("main!");
        try report.document.addReflowingText(" function that takes 1 argument:");
        try report.document.addLineBreaks(2);
        try report.document.addCodeBlock("main! = |arg| { ... }");
        try report.document.addLineBreaks(2);
        try report.document.addReflowingText("Or, to make it an app for a specific platform, add an ");
        try report.document.addInlineCode("app");
        try report.document.addReflowingText(" header at the top of the file:");
        try report.document.addLineBreaks(2);
        try report.document.addCodeBlock("app [main!] { pf: platform \"...\" }");
        try report.document.addLineBreaks(2);
        try report.setFile(source_path);
    }

    try report.document.addReflowingText("If this file is meant to be imported by other files, ");
    try report.document.addReflowingText(alternative);
    try report.document.addLineBreak();
    return report;
}

/// Build the staged source for an app header that names no platform: the
/// user's source with the Echo platform spliced into its packages record and
/// the `echo!` binding appended.
///
/// The splice goes after the record's last entry, and the binding after the
/// last byte of the user's source, so every entry the user wrote keeps the
/// line and column they wrote it at, and every byte of the body moves by the
/// same amount.
fn stagePlatformlessApp(
    gpa: Allocator,
    source_dir: []const u8,
    original_source: []const u8,
    ast: *const parse.AST,
    app: @FieldType(parse.AST.Header, "app"),
) Error!Staged {
    const packages = ast.store.getCollection(app.packages);
    const fields = ast.store.recordFieldSlice(.{ .span = packages.span });

    var alias_buf: [preferred_platform_alias.len + 20]u8 = undefined;
    const alias = try platformAlias(ast, packages, &alias_buf);

    // Where the platform entry goes: after the last entry of the record, or
    // just past the opening `{` when the record has none.
    const splice_at: usize = if (fields.len == 0)
        ast.tokens.resolve(packages.region.start).end.offset
    else
        ast.tokens.resolve(ast.store.getRecordField(fields[fields.len - 1]).region.end - 1).end.offset;

    var synthetic = std.ArrayList(u8).empty;
    errdefer synthetic.deinit(gpa);

    // Copy the header, rewriting every relative package path to an absolute
    // one: the staged copy sits in a staging directory, so a path written
    // relative to the user's file would otherwise resolve there.
    var copied_through: usize = 0;
    for (fields) |field_idx| {
        // The compiler version pin shares the record with the dependencies
        // but is not one of them.
        if (app.roc_version) |roc_version_idx| {
            if (field_idx == roc_version_idx) continue;
        }

        const field = ast.store.getRecordField(field_idx);
        const value = field.value.asSupplied() orelse continue;
        const spec_token = ast.store.singleStringPartToken(value) orelse continue;
        const spec_region = ast.tokens.resolve(spec_token);
        const spec = original_source[spec_region.start.offset..spec_region.end.offset];
        if (isUrlLike(spec) or std.fs.path.isAbsolute(spec)) continue;

        const absolute = try std.fs.path.resolve(gpa, &.{ source_dir, spec });
        defer gpa.free(absolute);

        try synthetic.appendSlice(gpa, original_source[copied_through..spec_region.start.offset]);
        try appendDependencySource(gpa, &synthetic, absolute);
        copied_through = spec_region.end.offset;
    }
    try synthetic.appendSlice(gpa, original_source[copied_through..splice_at]);

    // Rewriting a path can shorten the header. Padding the platform entry
    // back out keeps the staged body at or past the offset the user's body is
    // at, which is what lets one number map a body offset back.
    if (synthetic.items.len < splice_at) {
        try synthetic.appendNTimes(gpa, ' ', splice_at - synthetic.items.len);
    }

    if (fields.len == 0) {
        try synthetic.print(gpa, " {s}: platform \"{s}\"", .{ alias, platform_main_spec });
    } else {
        try synthetic.print(gpa, ", {s}: platform \"{s}\"", .{ alias, platform_main_spec });
    }
    const header_len = synthetic.items.len - splice_at;

    try synthetic.appendSlice(gpa, original_source[splice_at..]);
    try synthetic.print(gpa, "\n\nimport {s}.Echo\n\necho! = |msg| Echo.line!(msg)\n", .{alias});

    return .{
        .kind = .platformless_app,
        .original_source = original_source,
        .synthetic_source = try synthetic.toOwnedSlice(gpa),
        .header_len = header_len,
        .header_lines = 0,
    };
}

/// The shorthand to give the Echo platform in a staged app: the preferred one,
/// or the first numbered variant of it that the header does not already use
/// for a package of its own.
fn platformAlias(
    ast: *const parse.AST,
    packages: parse.AST.Collection,
    buf: []u8,
) Allocator.Error![]const u8 {
    var suffix: usize = 1;
    while (true) : (suffix += 1) {
        const candidate = if (suffix == 1)
            preferred_platform_alias
        else
            std.fmt.bufPrint(buf, "{s}{d}", .{ preferred_platform_alias, suffix }) catch unreachable; // the caller's buffer holds the alias plus 20 digits, the most a usize prints

        var taken = false;
        for (ast.store.recordFieldSlice(.{ .span = packages.span })) |field_idx| {
            const field = ast.store.getRecordField(field_idx);
            if (std.mem.eql(u8, ast.resolve(field.name), candidate)) {
                taken = true;
                break;
            }
        }
        if (!taken) return candidate;
    }
}

/// Append an absolute path as the body of a dependency source. Dependency
/// sources are read exactly as written, without escape sequences, so the
/// path's separators are written as `/`, which every host accepts.
fn appendDependencySource(gpa: Allocator, out: *std.ArrayList(u8), path: []const u8) Allocator.Error!void {
    try out.ensureUnusedCapacity(gpa, path.len);
    for (path) |byte| out.appendAssumeCapacity(if (byte == '\\') '/' else byte);
}

/// Whether a package spec names a URL rather than a path. Mirrors the rule the
/// package resolver applies to the same spec text.
fn isUrlLike(spec: []const u8) bool {
    return std.mem.find(u8, spec, "://") != null;
}

/// Count the newlines in `text`.
fn countNewlines(text: []const u8) u32 {
    var count: u32 = 0;
    for (text) |c| {
        if (c == '\n') count += 1;
    }
    return count;
}

const testing = std.testing;

test "stage: a headerless file with main! gets the echo platform header" {
    var staged = (try stage(testing.allocator, "/tmp", "main! = |_| echo!(\"hi\")\n", .checking, "test.roc")).staged;
    defer staged.deinit(testing.allocator);

    try testing.expectEqual(Kind.headerless, staged.kind);
    try testing.expect(std.mem.startsWith(u8, staged.synthetic_source, headerless_wiring));
    try testing.expectEqual(headerless_wiring.len, staged.header_len);
}

test "stage: a file with no main! is not a default app" {
    try testing.expect(try stage(testing.allocator, "/tmp", "x = 1\n", .checking, "test.roc") == .unmodified);
}

test "stage: an app header naming a platform is not a default app" {
    const source =
        \\app [main!] { pf: platform "../basic-cli/main.roc" }
        \\
        \\main! = |_| Ok({})
        \\
    ;
    try testing.expect(try stage(testing.allocator, "/tmp", source, .checking, "test.roc") == .unmodified);
}

test "stage: a platform-less app header gets the echo platform and keeps its packages" {
    const source =
        \\app [main!] {
        \\    unicode: "https://example.com/unicode.tar.zst",
        \\}
        \\
        \\import unicode.Grapheme
        \\
        \\main! = |_| {
        \\    echo!("hi")
        \\    Ok({})
        \\}
        \\
    ;
    var staged = (try stage(testing.allocator, "/tmp", source, .checking, "test.roc")).staged;
    defer staged.deinit(testing.allocator);

    try testing.expectEqual(Kind.platformless_app, staged.kind);
    try testing.expect(std.mem.startsWith(
        u8,
        staged.synthetic_source,
        "app [main!] {\n    unicode: \"https://example.com/unicode.tar.zst\", pf: platform \"" ++ platform_main_spec ++ "\",\n}",
    ));
    // The echo! binding is appended.
    try testing.expect(std.mem.endsWith(u8, staged.synthetic_source, "import pf.Echo\n\necho! = |msg| Echo.line!(msg)\n"));

    // Every line of the user's source stays on the line the user wrote it on:
    // the only lines the staging adds are the appended `echo!` binding's.
    try testing.expectEqual(@as(u32, 0), staged.header_lines);
    try testing.expectEqual(countNewlines(source) + 5, countNewlines(staged.synthetic_source));
}

test "stage: a relative package path is rewritten for the staging directory" {
    const source =
        \\app [main!] { helper: "./helper/main.roc" }
        \\
        \\main! = |_| Ok({})
        \\
    ;
    var staged = (try stage(testing.allocator, "/home/user/proj", source, .checking, "test.roc")).staged;
    defer staged.deinit(testing.allocator);

    const expected_path = try std.fs.path.resolve(testing.allocator, &.{ "/home/user/proj", "helper/main.roc" });
    defer testing.allocator.free(expected_path);

    var expected_literal = std.ArrayList(u8).empty;
    defer expected_literal.deinit(testing.allocator);
    try expected_literal.appendSlice(testing.allocator, "helper: \"");
    try appendDependencySource(testing.allocator, &expected_literal, expected_path);
    try expected_literal.append(testing.allocator, '"');

    try testing.expect(std.mem.find(u8, staged.synthetic_source, expected_literal.items) != null);
    // Dependency sources carry no escape sequences, whatever the host's
    // path separator.
    try testing.expect(std.mem.findScalar(u8, expected_literal.items, '\\') == null);
}

test "stage: the platform alias avoids a package that already uses it" {
    const source =
        \\app [main!] { pf: "https://example.com/pf.tar.zst" }
        \\
        \\main! = |_| Ok({})
        \\
    ;
    var staged = (try stage(testing.allocator, "/tmp", source, .checking, "test.roc")).staged;
    defer staged.deinit(testing.allocator);

    try testing.expect(std.mem.startsWith(u8, staged.synthetic_source, "app [main!] { pf: \"https://example.com/pf.tar.zst\", pf2: platform "));
    try testing.expect(std.mem.endsWith(u8, staged.synthetic_source, "import pf2.Echo\n\necho! = |msg| Echo.line!(msg)\n"));
}

test "stage: execution rejects non-app roots without inventing platform wiring" {
    const sources = [_][]const u8{
        "",
        "# main! in a comment is not an entrypoint\n",
        "main = |_| Ok({})\n",
        "main = |_| Ok({})\r\n",
        "main! : List(Str) => Try({}, [Exit(I32)])\n",
        "Foo := [A, B]\n",
        "module [foo]\nfoo = 1\n",
        "foo = |_| {\n    main! = |_| Ok({})\n    main!\n}\n",
    };
    for (sources) |source| {
        var result = try stage(testing.allocator, "/tmp", source, .running, "Foo.roc");
        defer result.deinit(testing.allocator);
        try testing.expect(result == .invalid);
        try testing.expectEqual(@as(usize, 1), result.invalid.items.len);
        try testing.expectEqualStrings("Execution Requires App Or Default App", result.invalid.items[0].title);

        var checked = try stage(testing.allocator, "/tmp", source, .checking, "Foo.roc");
        defer checked.deinit(testing.allocator);
        try testing.expect(checked == .unmodified);
    }
}

test "stage: a headerless non-app root is reported about the whole file" {
    const sources = [_][]const u8{
        "",
        "\n\n# only a comment\n",
        "x = 1\n\ny = 2\n",
        "Foo := [A, B]\n",
    };
    for (sources) |source| {
        for ([_]Purpose{ .running, .building }) |purpose| {
            var result = try stage(testing.allocator, "/tmp", source, purpose, "Foo.roc");
            defer result.deinit(testing.allocator);
            const report = result.invalid.items[0];
            try testing.expectEqualStrings("Foo.roc", report.file.?);
            try testing.expectEqual(@as(?base.RegionInfo, null), report.getRegionInfo());
        }
    }
}

test "stage: a non-app root with a header is reported at that header" {
    const source = "# comment\nmodule [foo]\n\nfoo = 1\n";
    var result = try stage(testing.allocator, "/tmp", source, .building, "Foo.roc");
    defer result.deinit(testing.allocator);
    const report = result.invalid.items[0];
    try testing.expectEqual(@as(?[]const u8, null), report.file);
    const region = report.getRegionInfo().?;
    try testing.expectEqual(@as(u32, 2), region.start_line_idx);
    try testing.expectEqual(@as(u32, 2), region.end_line_idx);
}

test "stage: normalized default apps own their source after parsing" {
    var result = try stage(testing.allocator, "/tmp", "main! = |_| Ok({})\r\n", .running, "main.roc");
    defer result.deinit(testing.allocator);
    try testing.expect(result == .staged);
    try testing.expectEqualStrings("main! = |_| Ok({})\n", result.staged.original_source);
    try testing.expect(std.mem.endsWith(u8, result.staged.synthetic_source, result.staged.original_source));
}

test "stage: syntax errors are reported directly against the original root" {
    const sources = [_][]const u8{
        "main! = |_| {\n",
        "app [main!] { pf: platform }\nmain! = |_| Ok({})\n",
        "main! = |_| \"unclosed\n",
    };
    for (sources) |source| {
        var result = try stage(testing.allocator, "/tmp", source, .running, "original.roc");
        defer result.deinit(testing.allocator);
        try testing.expect(result == .invalid);
        try testing.expect(result.invalid.items.len > 0);
        for (result.invalid.items) |report| {
            try testing.expect(!std.mem.eql(u8, report.title, "Execution Requires App Or Default App"));
            for (report.document.elements.items) |element| {
                if (element == .source_code_region) {
                    try testing.expectEqualStrings("original.roc", element.source_code_region.filename.?);
                }
            }
        }
    }
}

test "stage: entrypoint arity and type remain checking responsibilities" {
    const sources = [_][]const u8{
        "main! = |_| Ok({})\n",
        "main! : List(Str) => Try({}, [Exit(I32)])\nmain! = |_| Ok({})\n",
        "main! = || Ok({})\n",
        "main! = 123\n",
    };
    for (sources) |source| {
        var result = try stage(testing.allocator, "/tmp", source, .running, "main.roc");
        defer result.deinit(testing.allocator);
        try testing.expect(result == .staged);
        try testing.expectEqual(Kind.headerless, result.staged.kind);
        try testing.expectEqualStrings(source, result.staged.original_source);
    }
}
