//! Completion answers from the current build of the document, including when
//! that build has errors.
//!
//! Each spec opens a document that was never built without errors: the access
//! being completed is itself unfinished, and most of the documents carry an
//! unrelated type error as well. The receiver's type comes from the checked
//! data of that same build.
//!
//! The `issue` specs check which kinds of names are offered where: values in
//! scope for an expression, types for a type, and tags and members after a dot.

const std = @import("std");
const lsp = @import("lsp");
const SyntaxChecker = lsp.syntax.SyntaxChecker;
const uri_util = lsp.uri;
const integration_spec = @import("integration_spec.zig");
const test_env = @import("integration_env.zig");

/// Completion specs exported to the LSP harness.
pub const specs = [_]integration_spec.Spec{
    .{ .name = "completion in an erroneous build: plain variable receiver", .run = plainVariableReceiver },
    .{ .name = "completion in an erroneous build: variable defined only in the current text", .run = variableDefinedOnlyInCurrentText },
    .{ .name = "completion in an erroneous build: chained call", .run = chainedCall },
    .{ .name = "completion in an erroneous build: module-qualified call chain", .run = moduleQualifiedCallChain },
    .{ .name = "completion in an erroneous build: nested record fields", .run = nestedRecordFields },
    .{ .name = "completion in an erroneous build: partly typed field name", .run = partlyTypedFieldName },
    .{ .name = "completion in an erroneous build: unfinished access inside a call", .run = unfinishedAccessInsideCall },
    .{ .name = "completion in an erroneous build: erroneous receiver offers nothing", .run = erroneousReceiverOffersNothing },
    .{ .name = "completion in an erroneous build: receiver types follow the current text", .run = receiverTypesFollowCurrentText },
    .{ .name = "issue 14412: a parameter at the end of a function body", .run = parameterAtEndOfBody },
    .{ .name = "issue 14412: a parameter at the end of a lambda argument", .run = parameterAtEndOfLambdaArgument },
    .{ .name = "issue 14412: a match binding at the end of its branch", .run = bindingAtEndOfBranch },
    .{ .name = "issue 14412: a match binding after an operator at the end of its branch", .run = bindingAfterOperatorAtEndOfBranch },
    .{ .name = "issue 14413: the value of a record field is an expression", .run = recordFieldValue },
    .{ .name = "issue 14413: the record after `..` is an expression", .run = recordUpdateBase },
    .{ .name = "issue 14413: an optional access offers the receiver's fields", .run = optionalFieldAccess },
    .{ .name = "issue 14413: every name in an annotation is a type", .run = namesInAnnotation },
    .{ .name = "a name is offered before any of it is typed", .run = namesBeforeTyping },
    .{ .name = "a match binding is offered in its branch's guard", .run = bindingInGuard },
    .{ .name = "a tag union type is offered the module's tags", .run = tagsInUnionType },
    .{ .name = "an opaque builtin type offers no tags", .run = opaqueBuiltinTags },
    .{ .name = "issue 14414: `Bool.` and `Try.` offer their tags", .run = builtinTags },
};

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

/// One app document and the checker serving it.
const Fixture = struct {
    tmp: test_env.TmpDir,
    file_path: [:0]u8,
    file_uri: []u8,
    checker: SyntaxChecker,
    source: ?[]u8 = null,

    fn init(fixture: *Fixture, siblings: []const Sibling) integration_spec.SpecError!void {
        const allocator = test_env.allocator;
        fixture.tmp = test_env.tmpDir(.{});
        errdefer fixture.tmp.cleanup();

        for (siblings) |sibling| {
            try fixture.tmp.dir.writeFile(test_env.io, .{ .sub_path = sibling.name, .data = sibling.source });
        }

        try fixture.tmp.dir.writeFile(test_env.io, .{ .sub_path = "main.roc", .data = "" });
        fixture.file_path = try fixture.tmp.dir.realPathFileAlloc(test_env.io, "main.roc", allocator);
        errdefer allocator.free(fixture.file_path);
        fixture.file_uri = try uri_util.pathToUri(allocator, fixture.file_path);
        errdefer allocator.free(fixture.file_uri);

        fixture.checker = SyntaxChecker.init(allocator, test_env.io, .{}, null);
        fixture.checker.cache_config.cache_dir = std.fs.path.dirname(fixture.file_path) orelse fixture.file_path;
        fixture.source = null;
    }

    fn deinit(fixture: *Fixture) void {
        const allocator = test_env.allocator;
        fixture.checker.deinit();
        if (fixture.source) |source| allocator.free(source);
        allocator.free(fixture.file_uri);
        allocator.free(fixture.file_path);
        fixture.tmp.cleanup();
    }

    /// Make `template`, formatted with the platform path, the document's
    /// text, as an edit does, and check it. Returns how many error
    /// diagnostics the check published for the document.
    fn edit(fixture: *Fixture, comptime template: []const u8) integration_spec.SpecError!usize {
        const allocator = test_env.allocator;
        if (fixture.source) |source| allocator.free(source);
        fixture.source = null;
        fixture.source = try std.fmt.allocPrint(allocator, template, .{test_env.tmp_dir_platform_path});

        const publish_sets = try fixture.checker.check(fixture.file_uri, fixture.source.?, null, null);
        defer {
            for (publish_sets) |*set| set.deinit(allocator);
            allocator.free(publish_sets);
        }
        var errors: usize = 0;
        for (publish_sets) |set| {
            if (!std.mem.eql(u8, set.uri, fixture.file_uri)) continue;
            for (set.diagnostics) |diagnostic| {
                if (diagnostic.severity == 1) errors += 1;
            }
        }
        return errors;
    }

    /// The labels completion offers with the cursor right after the only
    /// occurrence of `needle` in the document.
    fn labelsAfter(fixture: *Fixture, needle: []const u8) integration_spec.SpecError![][]u8 {
        const allocator = test_env.allocator;
        const source = fixture.source.?;
        const start = std.mem.find(u8, source, needle) orelse return error.TestUnexpectedResult;
        try std.testing.expect(std.mem.findPos(u8, source, start + 1, needle) == null);
        const cursor = start + needle.len;

        var line: u32 = 0;
        var line_start: usize = 0;
        for (source[0..cursor], 0..) |byte, index| {
            if (byte != '\n') continue;
            line += 1;
            line_start = index + 1;
        }
        // The documents are ASCII, so a byte column is a UTF-16 column.
        const character: u32 = @intCast(cursor - line_start);

        var labels: std.ArrayList([]u8) = .empty;
        errdefer freeLabels(labels.items);
        errdefer labels.deinit(allocator);
        const result = try fixture.checker.getCompletionsAtPosition(fixture.file_uri, source, line, character) orelse
            return labels.toOwnedSlice(allocator);
        defer result.deinit();
        for (result.items) |item| {
            const label = try allocator.dupe(u8, item.label);
            errdefer allocator.free(label);
            try labels.append(allocator, label);
        }
        return labels.toOwnedSlice(allocator);
    }
};

fn freeLabels(labels: [][]u8) void {
    for (labels) |label| test_env.allocator.free(label);
}

fn freeLabelList(labels: [][]u8) void {
    freeLabels(labels);
    test_env.allocator.free(labels);
}

fn hasLabel(labels: []const []u8, wanted: []const u8) bool {
    for (labels) |label| {
        if (std.mem.eql(u8, label, wanted)) return true;
    }
    return false;
}

fn expectLabels(labels: []const []u8, wanted: []const []const u8) integration_spec.SpecError!void {
    for (wanted) |label| {
        if (hasLabel(labels, label)) continue;
        std.debug.print("\nexpected completion `{s}`; completion offered {d} items:\n", .{ label, labels.len });
        for (labels) |offered| std.debug.print("  {s}\n", .{offered});
        return error.TestUnexpectedResult;
    }
}

fn expectNoLabels(labels: []const []u8, unwanted: []const []const u8) integration_spec.SpecError!void {
    for (unwanted) |label| {
        if (!hasLabel(labels, label)) continue;
        std.debug.print("\ncompletion offered `{s}`, which does not belong there\n", .{label});
        return error.TestUnexpectedResult;
    }
}

fn plainVariableReceiver() integration_spec.SpecError!void {
    var fixture: Fixture = undefined;
    try fixture.init(&.{});
    defer fixture.deinit();

    try std.testing.expect(try fixture.edit(
        \\app [process_string] {{ pf: platform "{s}" }}
        \\
        \\wrong : U64
        \\wrong = "not a number"
        \\
        \\process_string = |input| {{
        \\    person = {{ name: input, age: 42 }}
        \\    chosen = person.
        \\    chosen
        \\}}
        \\
    ) != 0);

    const labels = try fixture.labelsAfter("chosen = person.");
    defer freeLabelList(labels);
    try expectLabels(labels, &.{ "name", "age" });
}

fn variableDefinedOnlyInCurrentText() integration_spec.SpecError!void {
    var fixture: Fixture = undefined;
    try fixture.init(&.{});
    defer fixture.deinit();

    try std.testing.expectEqual(@as(usize, 0), try fixture.edit(
        \\app [process_string] {{ pf: platform "{s}" }}
        \\
        \\process_string = |input| input
        \\
    ));

    try std.testing.expect(try fixture.edit(
        \\app [process_string] {{ pf: platform "{s}" }}
        \\
        \\process_string = |input| {{
        \\    fresh = {{ alpha: input, beta: 1 }}
        \\    fresh.
        \\}}
        \\
    ) != 0);

    const labels = try fixture.labelsAfter("    fresh.");
    defer freeLabelList(labels);
    try expectLabels(labels, &.{ "alpha", "beta" });
}

fn chainedCall() integration_spec.SpecError!void {
    var fixture: Fixture = undefined;
    try fixture.init(&.{});
    defer fixture.deinit();

    try std.testing.expect(try fixture.edit(
        \\app [process_string] {{ pf: platform "{s}" }}
        \\
        \\wrap = |text| {{ inner: {{ label: text, count: 3 }} }}
        \\
        \\process_string = |input| {{
        \\    picked = wrap(input).inner.
        \\    picked
        \\}}
        \\
    ) != 0);

    const labels = try fixture.labelsAfter("wrap(input).inner.");
    defer freeLabelList(labels);
    try expectLabels(labels, &.{ "label", "count" });
}

fn moduleQualifiedCallChain() integration_spec.SpecError!void {
    var fixture: Fixture = undefined;
    try fixture.init(&.{.{ .name = "Greeting.roc", .source = greeting_source }});
    defer fixture.deinit();

    try std.testing.expectEqual(@as(usize, 0), try fixture.edit(
        \\app [process_string] {{ pf: platform "{s}" }}
        \\
        \\import Greeting
        \\
        \\process_string = |input| Greeting.make(input).shout()
        \\
    ));

    try std.testing.expect(try fixture.edit(
        \\app [process_string] {{ pf: platform "{s}" }}
        \\
        \\import Greeting
        \\
        \\process_string = |input| Greeting.make(input).
        \\
    ) != 0);

    const labels = try fixture.labelsAfter("Greeting.make(input).");
    defer freeLabelList(labels);
    try expectLabels(labels, &.{"shout"});
}

fn nestedRecordFields() integration_spec.SpecError!void {
    var fixture: Fixture = undefined;
    try fixture.init(&.{});
    defer fixture.deinit();

    try std.testing.expect(try fixture.edit(
        \\app [process_string] {{ pf: platform "{s}" }}
        \\
        \\settings = {{ window: {{ width: 800, height: 600 }}, title: "roc" }}
        \\
        \\wrong : U64
        \\wrong = "not a number"
        \\
        \\process_string = |input| {{
        \\    size = settings.window.
        \\    input
        \\}}
        \\
    ) != 0);

    const labels = try fixture.labelsAfter("settings.window.");
    defer freeLabelList(labels);
    try expectLabels(labels, &.{ "width", "height" });
    try expectNoLabels(labels, &.{ "window", "title" });
}

fn partlyTypedFieldName() integration_spec.SpecError!void {
    var fixture: Fixture = undefined;
    try fixture.init(&.{});
    defer fixture.deinit();

    try std.testing.expect(try fixture.edit(
        \\app [process_string] {{ pf: platform "{s}" }}
        \\
        \\process_string = |input| {{
        \\    person = {{ name: input, age: 42 }}
        \\    person.na
        \\}}
        \\
    ) != 0);

    const labels = try fixture.labelsAfter("    person.na");
    defer freeLabelList(labels);
    try expectLabels(labels, &.{ "name", "age" });
}

fn unfinishedAccessInsideCall() integration_spec.SpecError!void {
    var fixture: Fixture = undefined;
    try fixture.init(&.{});
    defer fixture.deinit();

    try std.testing.expect(try fixture.edit(
        \\app [process_string] {{ pf: platform "{s}" }}
        \\
        \\process_string = |input| {{
        \\    person = {{ name: input, age: 42 }}
        \\    Str.concat(person., "!")
        \\}}
        \\
    ) != 0);

    const labels = try fixture.labelsAfter("Str.concat(person.");
    defer freeLabelList(labels);
    try expectLabels(labels, &.{ "name", "age" });
}

fn erroneousReceiverOffersNothing() integration_spec.SpecError!void {
    var fixture: Fixture = undefined;
    try fixture.init(&.{});
    defer fixture.deinit();

    try std.testing.expect(try fixture.edit(
        \\app [process_string] {{ pf: platform "{s}" }}
        \\
        \\process_string = |input| {{
        \\    missing = name_that_is_not_defined(input)
        \\    first = missing.
        \\    second = other_missing_name.
        \\    third = name_that_is_not_defined(input).
        \\    input
        \\}}
        \\
    ) != 0);

    for ([_][]const u8{ "first = missing.", "second = other_missing_name.", "third = name_that_is_not_defined(input)." }) |needle| {
        const labels = try fixture.labelsAfter(needle);
        defer freeLabelList(labels);
        if (labels.len != 0) {
            std.debug.print("\ncompletion after `{s}` offered {d} items, the first `{s}`\n", .{ needle, labels.len, labels[0] });
            return error.TestUnexpectedResult;
        }
    }
}

fn receiverTypesFollowCurrentText() integration_spec.SpecError!void {
    var fixture: Fixture = undefined;
    try fixture.init(&.{});
    defer fixture.deinit();

    try std.testing.expectEqual(@as(usize, 0), try fixture.edit(
        \\app [process_string] {{ pf: platform "{s}" }}
        \\
        \\process_string = |input| {{
        \\    thing = {{ before: input }}
        \\    thing.before
        \\}}
        \\
    ));

    try std.testing.expect(try fixture.edit(
        \\app [process_string] {{ pf: platform "{s}" }}
        \\
        \\process_string = |input| {{
        \\    thing = {{ after: input }}
        \\    thing.
        \\}}
        \\
    ) != 0);

    const labels = try fixture.labelsAfter("    thing.");
    defer freeLabelList(labels);
    try expectLabels(labels, &.{"after"});
    try expectNoLabels(labels, &.{"before"});
}

/// Expect completion right after `needle`, in an app whose body is `body`, to
/// offer every label in `wanted` and none in `unwanted`.
fn expectCompletion(
    comptime body: []const u8,
    needle: []const u8,
    wanted: []const []const u8,
    unwanted: []const []const u8,
) integration_spec.SpecError!void {
    var fixture: Fixture = undefined;
    try fixture.init(&.{});
    defer fixture.deinit();

    _ = try fixture.edit("app [f] {{ pf: platform \"{s}\" }}\n\n" ++ body ++ "\n");
    const labels = try fixture.labelsAfter(needle);
    defer freeLabelList(labels);
    try expectLabels(labels, wanted);
    try expectNoLabels(labels, unwanted);
}

// https://github.com/roc-lang/roc/issues/14412

fn parameterAtEndOfBody() integration_spec.SpecError!void {
    try expectCompletion("f = |name| n", "|name| n", &.{"name"}, &.{});
}

fn parameterAtEndOfLambdaArgument() integration_spec.SpecError!void {
    try expectCompletion("f = |list| list.map(|item| i)", "|item| i", &.{ "item", "list" }, &.{});
}

fn bindingAtEndOfBranch() integration_spec.SpecError!void {
    try expectCompletion(
        \\f = |result| match result {{
        \\    Ok(value) => v
        \\    Err(_) => 0
        \\}}
    , "=> v", &.{"value"}, &.{});
}

fn bindingAfterOperatorAtEndOfBranch() integration_spec.SpecError!void {
    try expectCompletion(
        \\f = |result| match result {{
        \\    Ok(value) => value + v
        \\    Err(_) => 0
        \\}}
    , "+ v", &.{"value"}, &.{});
}

// https://github.com/roc-lang/roc/issues/14413

fn recordFieldValue() integration_spec.SpecError!void {
    try expectCompletion("f = |name| {{ title: n }}", "title: n", &.{"name"}, &.{});
}

fn recordUpdateBase() integration_spec.SpecError!void {
    try expectCompletion("f = |point| {{ ..p, x: 1 }}", "..p", &.{"point"}, &.{});
}

fn optionalFieldAccess() integration_spec.SpecError!void {
    try expectCompletion(
        \\f : {{ title : Str, size ?: U64 }} -> U64
        \\f = |p| p.?s ?? 1
    , "p.?s", &.{"size"}, &.{ "f", "Str" });
}

fn namesInAnnotation() integration_spec.SpecError!void {
    const cases = .{
        .{ "{{ title : S }} -> Str", "title : S" },
        .{ "Str -> S", "-> S" },
        .{ "List(S) -> Str", "List(S" },
        .{ "Str, S -> Str", "Str, S" },
    };
    inline for (cases) |case| {
        try expectCompletion(
            "size = 1\n\nf : " ++ case[0] ++ "\nf = |name| name",
            case[1],
            &.{"Str"},
            &.{ "size", "f", "Ok" },
        );
    }
}

// https://github.com/roc-lang/roc/issues/14414

fn builtinTags() integration_spec.SpecError!void {
    try expectCompletion("f = Bool.", "Bool.", &.{ "not", "True", "False" }, &.{});
    try expectCompletion("f = Try.", "Try.", &.{ "map_ok", "Ok", "Err" }, &.{});
}

fn opaqueBuiltinTags() integration_spec.SpecError!void {
    try expectCompletion("f = Str.", "Str.", &.{"concat"}, &.{"ProvidedByCompiler"});
}

// Positions next to the ones above

fn namesBeforeTyping() integration_spec.SpecError!void {
    try expectCompletion("f = |name| ", "|name| ", &.{"name"}, &.{});
    try expectCompletion("f = |name| {{ title: }}", "title:", &.{"name"}, &.{});
    try expectCompletion(
        \\f = |result| match result {{
        \\    Ok(value) => value + 
        \\    Err(_) => 0
        \\}}
    , "value + ", &.{"value"}, &.{});
}

fn bindingInGuard() integration_spec.SpecError!void {
    try expectCompletion(
        \\f = |result| match result {{
        \\    Ok(value) if v => value
        \\    _ => 0
        \\}}
    , "if v", &.{"value"}, &.{});
}

fn tagsInUnionType() integration_spec.SpecError!void {
    try expectCompletion(
        \\f : Str -> [Missing, T]
        \\f = |name| if name == "" Missing else TooLong
    , "Missing, T", &.{"TooLong"}, &.{ "f", "Str" });
}
