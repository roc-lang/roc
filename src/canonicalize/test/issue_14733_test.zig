//! Regression test for a name bound twice in one pattern, where one of the
//! binders is a string pattern capture.
//! repro for https://github.com/roc-lang/roc/issues/14733
//!
//! `("${size}.txt", size)` must report "Duplicate Name In Pattern", exactly as
//! `(size, size)` does.

const std = @import("std");
const TestEnv = @import("./TestEnv.zig");

const testing = std.testing;

const DuplicateBinderTestError = std.mem.Allocator.Error || error{TestExpectedEqual};

fn expectOneDuplicateBinder(source: []const u8, name: []const u8) DuplicateBinderTestError!void {
    var test_env = try TestEnv.init(source);
    defer test_env.deinit();

    _ = try test_env.canonicalizeExpr();

    const diagnostics = try test_env.getDiagnostics();
    defer testing.allocator.free(diagnostics);

    var duplicate_count: usize = 0;
    for (diagnostics) |diag| {
        if (diag != .duplicate_pattern_binder) continue;
        duplicate_count += 1;
        try testing.expectEqualStrings(
            name,
            test_env.module_env.getIdent(diag.duplicate_pattern_binder.ident),
        );

        var report = try test_env.module_env.diagnosticToReport(
            diag,
            testing.allocator,
            test_env.module_env.module_name,
        );
        defer report.deinit();
        try testing.expectEqualStrings("Duplicate Name In Pattern", report.title);
    }

    if (duplicate_count != 1) {
        std.debug.print("expected 1 duplicate_pattern_binder diagnostic, found {d}; all diagnostics:", .{duplicate_count});
        for (diagnostics) |diag| std.debug.print(" {s}", .{@tagName(diag)});
        std.debug.print("\nsource:\n{s}\n", .{source});
    }
    try testing.expectEqual(@as(usize, 1), duplicate_count);
}

test "issue 14733: plain binders with the same name are a duplicate" {
    try expectOneDuplicateBinder(
        \\|file| match file {
        \\    (size, size) => size
        \\    _ => "another file"
        \\}
    , "size");
}

test "issue 14733: string capture followed by a binder with the same name is a duplicate" {
    try expectOneDuplicateBinder(
        \\|file| match file {
        \\    ("${size}.txt", size) => "text of ${size.to_str()} bytes"
        \\    _ => "another file"
        \\}
    , "size");
}

test "issue 14733: binder followed by a string capture with the same name is a duplicate" {
    try expectOneDuplicateBinder(
        \\|file| match file {
        \\    (size, "${size}.txt") => "text of ${size.to_str()} bytes"
        \\    _ => "another file"
        \\}
    , "size");
}
