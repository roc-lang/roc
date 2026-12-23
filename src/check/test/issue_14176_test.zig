//! Regression test for https://github.com/roc-lang/roc/issues/14176.
//!
//! An unannotated method whose branches return `Ok(Str)` and `Err(Str)`
//! satisfies a `where` requirement for `[Ok(Str), Err(Str)]` at every use, and
//! checking the repeated uses completes without errors.
const std = @import("std");
const TestEnv = @import("TestEnv.zig");

test "issue 14176: repeated uses of a method returning an inferred tag union check cleanly" {
    const source =
        \\Job := [Pending, Failed].{
        \\    status = |job| match job {
        \\        Pending => Ok("cv")
        \\        Failed => Err("broken")
        \\    }
        \\}
        \\
        \\g : b -> Bool where [b.status : b -> [Ok(Str), Err(Str)]]
        \\g = |_| True
        \\
        \\h : b -> Bool where [b.status : b -> [Ok(Str), Err(Str)]]
        \\h = |_| g(Job.Pending)
        \\
        \\main = (h(Job.Pending), h(Job.Failed))
    ;
    var env = try TestEnv.init("Test", source);
    defer env.deinit();
    try env.assertDefType("main", "(Bool, Bool)");
}

test "issue 14176: a replayed imported method that matches its receiver checks cleanly" {
    const job_source =
        \\Job := [Pending, Failed].{
        \\    status = |job| match job {
        \\        Pending => Ok("cv")
        \\        Failed => Err("broken")
        \\    }
        \\}
    ;
    var job_env = try TestEnv.init("Job", job_source);
    defer job_env.deinit();
    const source =
        \\import Job
        \\
        \\g : b -> Bool where [b.status : b -> [Ok(Str), Err(Str)]]
        \\g = |_| True
        \\
        \\h : b -> Bool where [b.status : b -> [Ok(Str), Err(Str)]]
        \\h = |_| g(Job.Pending)
        \\
        \\main = (h(Job.Pending), h(Job.Failed))
    ;
    var env = try TestEnv.initWithImport("Test", source, "Job", &job_env);
    defer env.deinit();
    try env.assertDefType("main", "(Bool, Bool)");
    try std.testing.expect(env.checker.dispatch_replayed_edges.items.len >= 1);
}

test "issue 14176: a replayed method that takes its receiver's record apart checks cleanly" {
    const source =
        \\Point := { x : U64, y : U64 }.{
        \\    status = |{ x, y }| if x == y Ok("cv") else Err("broken")
        \\}
        \\
        \\point : Point
        \\point = { x: 1, y: 2 }
        \\
        \\g : b -> Bool where [b.status : b -> [Ok(Str), Err(Str)]]
        \\g = |_| True
        \\
        \\h : b -> Bool where [b.status : b -> [Ok(Str), Err(Str)]]
        \\h = |_| g(point)
        \\
        \\main = (h(point), h(point))
    ;
    var env = try TestEnv.init("Test", source);
    defer env.deinit();
    try env.assertDefType("main", "(Bool, Bool)");
    try std.testing.expect(env.checker.dispatch_replayed_edges.items.len >= 1);
}
