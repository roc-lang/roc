//! Which renames the language server accepts once it has checked what the
//! edited document would mean. A rename that changes the program's meaning is
//! refused, and problems the document already has refuse nothing by themselves.

const std = @import("std");
const lsp = @import("lsp");
const SyntaxChecker = lsp.syntax.SyntaxChecker;
const integration_spec = @import("integration_spec.zig");
const test_env = @import("integration_env.zig");

/// Rename safety integration specs exported to the LSP harness.
pub const specs = [_]integration_spec.Spec{
    .{ .name = "rename safety: refuses a method the name to_inspect", .run = methodBecomesInspectOverride },
    .{ .name = "rename safety: refuses to_inspect when nothing in the document inspects", .run = uninspectedOverride },
    .{ .name = "rename safety: accepts a to_inspect that inspection cannot use", .run = ineligibleToInspect },
    .{ .name = "rename safety: accepts a harmless rename in a document with errors", .run = harmlessWithErrors },
    .{ .name = "rename safety: refuses a new error in a document with errors", .run = newErrorBesideExistingError },
    .{ .name = "rename safety: accepts gaining and losing a dollar prefix", .run = dollarPrefix },
    .{ .name = "rename safety: accepts a rename that ends a shadowing conflict", .run = endsShadowing },
    .{ .name = "rename safety: refuses a top-level name that captures an imported one", .run = topLevelCapturesImport },
};

const Expected = enum { accepted, refused };

fn methodBecomesInspectOverride() integration_spec.SpecError!void {
    try expectRename(.refused,
        \\Temp := { deg : I64 }.{
        \\    show : Temp -> Str
        \\    show = |t| "${t.deg.to_str()} degrees"
        \\}
        \\
        \\text = Str.inspect(Temp.{ deg: 38 })
        \\
        \\main! = |_| {
        \\    echo!(text)
        \\    Ok({})
        \\}
        \\
    , "show :", "show", "to_inspect");
}

fn uninspectedOverride() integration_spec.SpecError!void {
    try expectRename(.refused,
        \\Temp := { deg : I64 }.{
        \\    to_inspect : Temp -> Str
        \\    to_inspect = |t| "${t.deg.to_str()} degrees"
        \\}
        \\
        \\main! = |_| Ok({})
        \\
    , "to_inspect :", "to_inspect", "show");
}

fn ineligibleToInspect() integration_spec.SpecError!void {
    try expectRename(.accepted,
        \\Temp := { deg : I64 }.{
        \\    to_inspect : Temp, Str -> Str
        \\    to_inspect = |t, unit| "${t.deg.to_str()} ${unit}"
        \\}
        \\
        \\main! = |_| {
        \\    dbg Temp.{ deg: 38 }
        \\    Ok({})
        \\}
        \\
    , "to_inspect :", "to_inspect", "show");
}

const with_errors =
    \\Money := [Cents].{
    \\    is_eq : Money, Money -> Bool
    \\    is_eq = |_, _| True
    \\
    \\    twice : U64 -> U64
    \\    twice = |n| n + n
    \\}
    \\
    \\broken : Str
    \\broken = Money.twice(Money.twice("é".count_utf8_bytes()))
    \\
    \\expect [Money.Cents].contains(Cents)
    \\
    \\main! = |_| Ok({})
    \\
;

fn harmlessWithErrors() integration_spec.SpecError!void {
    // The error in `broken` is on a line the rename edits, and moves with it.
    try expectRename(.accepted, with_errors, "twice :", "twice", "double_it");
    try expectRename(.accepted, with_errors, "n| n", "n", "number");
}

fn newErrorBesideExistingError() integration_spec.SpecError!void {
    try expectRename(.refused, with_errors, "is_eq :", "is_eq", "same");
}

fn dollarPrefix() integration_spec.SpecError!void {
    const source =
        \\sum : U64 -> U64
        \\sum = |value| {
        \\    var $total = value
        \\    $total = $total + 1
        \\    $total
        \\}
        \\
        \\main! = |_| Ok({})
        \\
    ;
    try expectRename(.accepted, source, "value|", "value", "$value");
    try expectRename(.accepted, source, "$total = value", "$total", "total");
}

fn endsShadowing() integration_spec.SpecError!void {
    const source =
        \\first : U64 -> U64
        \\first = |count| match count {
        \\    next => next + 1
        \\}
        \\
        \\next : U64
        \\next = 1
        \\
        \\main! = |_| {
        \\    echo!((first(1) + next).to_str())
        \\    Ok({})
        \\}
        \\
    ;
    try expectRename(.accepted, source, "next =>", "next", "following");
    try expectRename(.accepted, source, "next :", "next", "following");
}

fn topLevelCapturesImport() integration_spec.SpecError!void {
    try expectRename(.refused,
        \\import Lib exposing [size]
        \\
        \\total : U8
        \\total = 1
        \\
        \\both : U8
        \\both = total + size
        \\
        \\main! = |_| {
        \\    echo!(both.to_str())
        \\    Ok({})
        \\}
        \\
    , "total :", "total", "size");
}

/// Rename the binding written `old_name` at the start of `declaration`.
fn expectRename(expected: Expected, source: []const u8, declaration: []const u8, old_name: []const u8, new_name: []const u8) integration_spec.SpecError!void {
    const allocator = test_env.allocator;
    var tmp = test_env.tmpDir(.{});
    defer tmp.cleanup();
    try tmp.dir.writeFile(test_env.io, .{ .sub_path = "main.roc", .data = source });
    try tmp.dir.writeFile(test_env.io, .{ .sub_path = "Lib.roc", .data =
        \\Lib :: [].{
        \\    size : U8
        \\    size = 10
        \\}
        \\
    });
    const root_path = try tmp.dir.realPathFileAlloc(test_env.io, ".", allocator);
    defer allocator.free(root_path);
    const file_path = try tmp.dir.realPathFileAlloc(test_env.io, "main.roc", allocator);
    defer allocator.free(file_path);
    const uri = try lsp.uri.pathToUri(allocator, file_path);
    defer allocator.free(uri);

    var checker = SyntaxChecker.init(allocator, test_env.io, .{}, null);
    test_env.configureChecker(&checker, root_path);
    defer checker.deinit();

    const offset = std.mem.find(u8, source, declaration) orelse return error.TestUnexpectedResult;
    const before = source[0..offset];
    const line_start = if (std.mem.findScalarLast(u8, before, '\n')) |newline| newline + 1 else 0;
    const outcome = (try checker.getRenameEditsAtPosition(
        uri,
        source,
        @intCast(std.mem.count(u8, before, "\n")),
        @intCast(offset - line_start),
        new_name,
    )) orelse return error.TestUnexpectedResult;

    errdefer std.debug.print("rename of `{s}` to `{s}` should have been {t}, but got {any}\n", .{ old_name, new_name, expected, outcome });
    switch (outcome) {
        .edits => |result| {
            defer result.deinit(allocator);
            try std.testing.expectEqualStrings(old_name, result.old_name);
            try std.testing.expectEqual(Expected.accepted, expected);
        },
        .rejected => |reason| {
            try std.testing.expectEqual(Expected.refused, expected);
            switch (reason) {
                .ambiguous_method, .changes_resolution, .name_already_in_scope => {},
                .not_a_local_binding, .bad_new_name, .scope_unavailable, .declaration_not_isolated, .required_by_platform => return error.TestUnexpectedResult,
            }
        },
    }
}
