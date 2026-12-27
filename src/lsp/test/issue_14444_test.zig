//! Regression tests for https://github.com/roc-lang/roc/issues/14444.
//! A rename must be refused when the new name is already visible where the
//! renamed binding is used, because the edited program would compile but
//! compute something else. That covers names bound by a `match` pattern and
//! used in its guard, members of the enclosing type, and imported names.
//! Completion must likewise offer a pattern's names inside its guard.

const std = @import("std");
const lsp = @import("lsp");
const SyntaxChecker = lsp.syntax.SyntaxChecker;
const integration_spec = @import("integration_spec.zig");
const test_env = @import("integration_env.zig");

/// Issue 14444 integration specs exported to the LSP harness.
pub const specs = [_]integration_spec.Spec{
    .{ .name = "issue 14444: rename refuses a pattern name captured by a lambda in the guard", .run = renamePatternNameUsedInGuard },
    .{ .name = "issue 14444: rename refuses a guard lambda argument that captures a pattern name", .run = renameLambdaArgumentInGuard },
    .{ .name = "issue 14444: rename refuses the name of a member of the enclosing type", .run = renameToTypeMember },
    .{ .name = "issue 14444: rename refuses the name of an imported value", .run = renameToImportedName },
    .{ .name = "issue 14444: completion offers a pattern name in its guard", .run = completePatternNameInGuard },
};

const guard_source =
    "over : U8 -> U8\n" ++
    "over = |arg| match arg {\n" ++
    "\tlimit if [1, 9].any(|n| n > limit) => limit\n" ++
    "\t_ => 0\n" ++
    "}\n" ++
    "\n" ++
    "expect over(3) == 3\n" ++
    "\n" ++
    "main! = |_| Ok({})\n";

const member_source =
    "Shop := [].{\n" ++
    "\trate : U8\n" ++
    "\trate = 10\n" ++
    "\n" ++
    "\ttotal : U8 -> U8\n" ++
    "\ttotal = |price| price + rate\n" ++
    "}\n" ++
    "\n" ++
    "main! = |_| {\n" ++
    "\techo!(Shop.total(1).to_str())\n" ++
    "\tOk({})\n" ++
    "}\n";

const import_source =
    "import Lib exposing [size]\n" ++
    "\n" ++
    "total : U8 -> U8\n" ++
    "total = |price| price + size\n" ++
    "\n" ++
    "main! = |_| {\n" ++
    "\techo!(total(1).to_str())\n" ++
    "\tOk({})\n" ++
    "}\n";

const lib_source =
    "Lib :: [].{\n" ++
    "\tsize : U8\n" ++
    "\tsize = 10\n" ++
    "}\n";

const completion_source =
    "over : U8 -> U8\n" ++
    "over = |arg| match arg {\n" ++
    "\tlimit if lim > 3 => limit\n" ++
    "\t_ => 0\n" ++
    "}\n" ++
    "\n" ++
    "main! = |_| Ok({})\n";

const Fixture = struct {
    tmp: test_env.TmpDir,
    root_path: [:0]u8,
    file_path: [:0]u8,
    uri: []u8,
    checker: SyntaxChecker,

    fn init(self: *Fixture, source: []const u8) integration_spec.SpecError!void {
        const allocator = test_env.allocator;
        self.tmp = test_env.tmpDir(.{});
        errdefer self.tmp.cleanup();
        try self.tmp.dir.writeFile(test_env.io, .{ .sub_path = "main.roc", .data = source });
        try self.tmp.dir.writeFile(test_env.io, .{ .sub_path = "Lib.roc", .data = lib_source });
        self.root_path = try self.tmp.dir.realPathFileAlloc(test_env.io, ".", allocator);
        errdefer allocator.free(self.root_path);
        self.file_path = try self.tmp.dir.realPathFileAlloc(test_env.io, "main.roc", allocator);
        errdefer allocator.free(self.file_path);
        self.uri = try lsp.uri.pathToUri(allocator, self.file_path);
        self.checker = SyntaxChecker.init(allocator, test_env.io, .{}, null);
        test_env.configureChecker(&self.checker, self.root_path);
    }

    fn deinit(self: *Fixture) void {
        self.checker.deinit();
        test_env.allocator.free(self.uri);
        test_env.allocator.free(self.file_path);
        test_env.allocator.free(self.root_path);
        self.tmp.cleanup();
    }

    fn expectNoDiagnostics(self: *Fixture, source: []const u8) integration_spec.SpecError!void {
        const publish_sets = try self.checker.check(self.uri, source, self.root_path, null);
        defer {
            for (publish_sets) |*set| set.deinit(test_env.allocator);
            test_env.allocator.free(publish_sets);
        }
        var diagnostic_count: usize = 0;
        for (publish_sets) |set| {
            diagnostic_count += set.diagnostics.len;
            for (set.diagnostics) |diagnostic| std.debug.print("\n{s}\n", .{diagnostic.message});
        }
        try std.testing.expectEqual(@as(usize, 0), diagnostic_count);
    }
};

const Position = struct { line: u32, character: u32 };

/// The position of `offset` in an ASCII document, where a byte column is a
/// UTF-16 column.
fn positionAt(source: []const u8, offset: usize) Position {
    const before = source[0..offset];
    const line_start = if (std.mem.findScalarLast(u8, before, '\n')) |newline| newline + 1 else 0;
    return .{
        .line = @intCast(std.mem.count(u8, before, "\n")),
        .character = @intCast(offset - line_start),
    };
}

fn renamePatternNameUsedInGuard() integration_spec.SpecError!void {
    try expectOnlyFreeNameAccepted(guard_source, "limit if", "limit", "n", 3);
}

fn renameLambdaArgumentInGuard() integration_spec.SpecError!void {
    try expectOnlyFreeNameAccepted(guard_source, "n| n >", "n", "limit", 2);
}

fn renameToTypeMember() integration_spec.SpecError!void {
    try expectOnlyFreeNameAccepted(member_source, "price| price", "price", "rate", 2);
}

fn renameToImportedName() integration_spec.SpecError!void {
    try expectOnlyFreeNameAccepted(import_source, "price| price", "price", "size", 2);
}

/// Rename the binding `old_name` declared at the start of `declaration`. An
/// unused name must be accepted and edit every occurrence, and `taken_name`
/// must be refused because it is already visible there.
fn expectOnlyFreeNameAccepted(
    source: []const u8,
    declaration: []const u8,
    old_name: []const u8,
    taken_name: []const u8,
    occurrence_count: usize,
) integration_spec.SpecError!void {
    var fixture: Fixture = undefined;
    try fixture.init(source);
    defer fixture.deinit();
    try fixture.expectNoDiagnostics(source);

    const position = positionAt(source, std.mem.find(u8, source, declaration) orelse return error.TestUnexpectedResult);

    const accepted = (try fixture.checker.getRenameEditsAtPosition(fixture.uri, source, position.line, position.character, "unused_name")) orelse
        return error.TestUnexpectedResult;
    switch (accepted) {
        .edits => |result| {
            defer result.deinit(test_env.allocator);
            try std.testing.expectEqualStrings(old_name, result.old_name);
            try std.testing.expectEqual(occurrence_count, result.regions.len);
        },
        .rejected => |reason| {
            std.debug.print("rename of `{s}` to an unused name was refused: {any}\n", .{ old_name, reason });
            return error.TestUnexpectedResult;
        },
    }

    const refused = (try fixture.checker.getRenameEditsAtPosition(fixture.uri, source, position.line, position.character, taken_name)) orelse
        return error.TestUnexpectedResult;
    switch (refused) {
        .edits => |result| {
            defer result.deinit(test_env.allocator);
            std.debug.print("expected the rename of `{s}` to `{s}` to be refused, but it produced {d} edits\n", .{ old_name, taken_name, result.regions.len });
            return error.TestUnexpectedResult;
        },
        .rejected => |reason| switch (reason) {
            .name_already_in_scope, .changes_resolution => {},
            .not_a_local_binding, .bad_new_name, .scope_unavailable, .declaration_not_isolated, .required_by_platform, .ambiguous_method => {
                std.debug.print("rename refused for an unrelated reason: {any}\n", .{reason});
                return error.TestUnexpectedResult;
            },
        },
    }
}

fn completePatternNameInGuard() integration_spec.SpecError!void {
    var fixture: Fixture = undefined;
    try fixture.init(completion_source);
    defer fixture.deinit();

    const guard = "limit if lim";
    const guard_start = std.mem.find(u8, completion_source, guard) orelse return error.TestUnexpectedResult;
    const position = positionAt(completion_source, guard_start + guard.len);
    const result = (try fixture.checker.getCompletionsAtPosition(fixture.uri, completion_source, position.line, position.character)) orelse
        return error.MissingCompletionItems;
    defer result.deinit();

    var offers_argument = false;
    var offers_pattern_name = false;
    for (result.items) |item| {
        if (std.mem.eql(u8, item.label, "arg")) offers_argument = true;
        if (std.mem.eql(u8, item.label, "limit")) offers_pattern_name = true;
    }
    if (!offers_argument) {
        std.debug.print("completion in the guard did not offer the function argument `arg`\n", .{});
        return error.TestUnexpectedResult;
    }
    if (!offers_pattern_name) {
        std.debug.print("completion in the guard offered `arg` but not the pattern name `limit`\n", .{});
        return error.TestUnexpectedResult;
    }
}
