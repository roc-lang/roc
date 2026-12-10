//! Regression test for the name-not-in-scope diagnostic suggesting a close
//! in-scope name.
//! repro for https://github.com/roc-lang/roc/issues/13600
//!
//! `upp` is one edit away from the in-scope local `up`, so the report for
//! `upp` must suggest `up`.

const std = @import("std");
const TestEnv = @import("./TestEnv.zig");

const testing = std.testing;

test "issue 13600: name not in scope suggests a close in-scope local" {
    const source =
        \\{
        \\    up = True
        \\    _color = if upp { "green" } else { "red" }
        \\    {}
        \\}
    ;

    var test_env = try TestEnv.init(source);
    defer test_env.deinit();

    _ = try test_env.canonicalizeExpr();

    const diagnostics = try test_env.getDiagnostics();
    defer testing.allocator.free(diagnostics);

    var not_in_scope_count: usize = 0;
    for (diagnostics) |diag| {
        if (diag != .ident_not_in_scope) continue;
        not_in_scope_count += 1;

        var report = try test_env.module_env.diagnosticToReport(
            diag,
            testing.allocator,
            test_env.module_env.module_name,
        );
        defer report.deinit();
        try testing.expectEqualStrings("Name Not In Scope", report.title);

        var rendered: std.Io.Writer.Allocating = .init(testing.allocator);
        defer rendered.deinit();
        try report.render(&rendered.writer, .markdown);

        // The headline names `upp`; the suggestion must name `up` on its own.
        if (std.mem.indexOf(u8, rendered.written(), "`up`") == null) {
            std.debug.print("report for `upp` does not suggest `up`:\n{s}\n", .{rendered.written()});
            return error.TestExpectedSuggestion;
        }
    }
    try testing.expectEqual(@as(usize, 1), not_in_scope_count);
}
