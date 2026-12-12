//! Regression test for the unused-variable warning on a punned record
//! destructure field.
//! repro for https://github.com/roc-lang/roc/issues/13553
//!
//! In `|{ x, y }| y`, `x` is unused. The warning must not suggest renaming it
//! to `_x`: `{ _x, y }` is not a valid record pattern (and would name a
//! different field), so following that advice produces a parse error.

const std = @import("std");
const TestEnv = @import("./TestEnv.zig");

const testing = std.testing;

test "issue 13553: unused punned record field is not told to rename to _x" {
    const source = "|{ x, y }| y";

    var test_env = try TestEnv.init(source);
    defer test_env.deinit();

    _ = try test_env.canonicalizeExpr();

    const diagnostics = try test_env.getDiagnostics();
    defer testing.allocator.free(diagnostics);

    var unused_count: usize = 0;
    for (diagnostics) |diag| {
        if (diag != .unused_variable) continue;
        unused_count += 1;

        var report = try test_env.module_env.diagnosticToReport(
            diag,
            testing.allocator,
            test_env.module_env.module_name,
        );
        defer report.deinit();

        var rendered: std.Io.Writer.Allocating = .init(testing.allocator);
        defer rendered.deinit();
        try report.render(&rendered.writer, .markdown);

        if (std.mem.find(u8, rendered.written(), "`_x`") != null) {
            std.debug.print("report for punned field `x` suggests the invalid record pattern field `_x`:\n{s}\n", .{rendered.written()});
            return error.TestInvalidUnderscoreSuggestion;
        }
    }
    try testing.expectEqual(@as(usize, 1), unused_count);
}
