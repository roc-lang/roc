//! Regression test for https://github.com/roc-lang/roc/issues/13751.
//!
//! `T1(b) := { r6 : U8, ..b }` uses its formal `b` as a record row
//! extension, so every argument given for `b` must be able to extend a
//! record. `U8` cannot, so the application `T1(U8)` is ill-kinded and the
//! program must be rejected with an error rather than checking cleanly.

const std = @import("std");
const TestEnv = @import("./TestEnv.zig");

test "issue 13751: a non-record argument for a nominal's record row formal is rejected" {
    const source =
        \\T1(b) := { r6 : U8, ..b }
        \\
        \\f : T1(U8) -> U8
        \\f = |_| 0
    ;
    var test_env = try TestEnv.init("Test", source);
    defer test_env.deinit();

    const diagnostics = try test_env.module_env.getDiagnostics();
    defer test_env.gpa.free(diagnostics);
    var can_errors: usize = 0;
    for (diagnostics) |d| {
        var report = try test_env.module_env.diagnosticToReport(d, test_env.gpa, test_env.module_env.module_name);
        defer report.deinit();
        can_errors += @intFromBool(report.severity.isError());
    }

    const type_errors = try test_env.typeProblemCount();
    if (can_errors + type_errors == 0) {
        std.debug.print("expected `T1(U8)` to be rejected, but checking reported {d} canonicalization errors and {d} type errors\n", .{ can_errors, type_errors });
        return error.TestUnexpectedResult;
    }
}
