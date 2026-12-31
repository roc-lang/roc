//! Repro for https://github.com/roc-lang/roc/issues/15293
//!
//! Checking many unannotated recursive functions must take work that grows no
//! faster than the module: generalizing one function looks at that function's
//! own variables and waiting method calls, not at every other function's.
//! Count the variables and waiting calls the checker looks at, not time.

const std = @import("std");
const TestEnv = @import("TestEnv.zig");

const Recursion = enum {
    /// Each function calls itself.
    direct,
    /// Each function inspects a type whose `to_inspect` calls the function.
    through_to_inspect,
};

const Work = struct {
    /// Variables looked at while collecting what a type reaches.
    reachable_vars: usize,
    /// Waiting method calls looked at by dispatch drains.
    waiting_calls: usize,
};

/// The work checking `count` copies of a recursive function and its caller
/// does, with a `main` that calls every copy.
fn checkingWork(recursion: Recursion, count: usize) TestEnv.TestEnvError!Work {
    var source = std.Io.Writer.Allocating.init(std.testing.allocator);
    defer source.deinit();
    const w = &source.writer;
    for (0..count) |i| switch (recursion) {
        .direct => try w.print(
            \\show{0d} = |n, v| if (n == 0) v else show{0d}(0, "a")
            \\
            \\call{0d} = |k| show{0d}(k, "b")
            \\
            \\
        , .{i}),
        .through_to_inspect => try w.print(
            \\Local{0d} := [L(U8)].{{
            \\    to_inspect = |_| show{0d}(0, "s{0d}")
            \\}}
            \\
            \\show{0d} = |n, v| if (n == 0) v else Str.inspect({{ l: Local{0d}.L(1), n: 1.U8 }})
            \\
            \\call{0d} = |k| show{0d}(k, "t")
            \\
            \\
        , .{i}),
    };
    try w.writeAll("main = |_| [\n");
    for (0..count) |i| try w.print("    call{d}(1.U64),\n", .{i});
    try w.writeAll("]\n");

    var env = try TestEnv.init("Test", source.written());
    defer env.deinit();
    try env.assertNoErrors();
    return .{
        .reachable_vars = env.checker.test_reachable_var_visits,
        .waiting_calls = env.checker.test_waiting_call_visits,
    };
}

fn expectLinearWork(recursion: Recursion) TestEnv.TestEnvError!void {
    var work: [3]Work = undefined;
    for ([_]usize{ 40, 80, 160 }, &work) |count, *measured| measured.* = try checkingWork(recursion, count);

    // Each step doubles the module, so the second increase of linear work is
    // about twice the first, and that of quadratic work about four times.
    var linear = true;
    inline for (@typeInfo(Work).@"struct".field_names) |name| {
        const small = @field(work[0], name);
        const medium = @field(work[1], name);
        const large = @field(work[2], name);
        // Allow 2.5 times.
        if (2 * (large -| medium) > 5 * (medium -| small)) {
            std.debug.print("{t}: {s} looked at for 40, 80, 160 functions: {d}, {d}, {d}\n", .{ recursion, name, small, medium, large });
            linear = false;
        }
    }
    try std.testing.expect(linear);
}

test "issue 15293: checking directly recursive unannotated functions takes linear work" {
    try expectLinearWork(.direct);
}

test "issue 15293: checking functions recursive through to_inspect takes linear work" {
    try expectLinearWork(.through_to_inspect);
}
