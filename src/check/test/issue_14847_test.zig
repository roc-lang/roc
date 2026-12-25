//! repro for https://github.com/roc-lang/roc/issues/14847
//! Methods without annotations that all call each other on the same value
//! must check in work that grows with the calls the source makes, not with
//! the number of paths through those calls. Measures the solver's method
//! requirements, not time.

const std = @import("std");
const TestEnv = @import("TestEnv.zig");

/// The method requirements checking stores and reads for `method_count`
/// unannotated methods that each call every other one, and one use of the
/// first.
fn requirementWork(method_count: usize) TestEnv.TestEnvError!usize {
    var source = std.Io.Writer.Allocating.init(std.testing.allocator);
    defer source.deinit();
    const w = &source.writer;
    try w.writeAll("T := [T].{\n");
    for (0..method_count) |method| {
        try w.print("    m{d} = |t, n| if n == 0 0 else ", .{method});
        var separator: []const u8 = "";
        for (0..method_count) |callee| {
            if (callee == method) continue;
            try w.print("{s}t.m{d}(n - 1)", .{ separator, callee });
            separator = " + ";
        }
        try w.writeAll("\n");
    }
    try w.writeAll("}\n\nresult : U64\nresult = T.T.m0(2)\n");

    // The store stays open, so it counts every requirement checking made,
    // including those sealing would drop.
    var env = try TestEnv.initOpen("Test", source.written());
    defer env.deinit();
    try env.assertNoErrors();
    const stored: usize = @intCast(env.checker.types.static_dispatch_constraints.len());
    return stored + env.checker.unify_scratch.test_constraint_reads;
}

/// Each method calls every other one, and each of those calls can relate one
/// requirement per method.
fn expectedScale(method_count: usize) usize {
    return method_count * (method_count - 1) * method_count;
}

test "issue 14847: unannotated methods that all call each other check in work proportional to their calls" {
    const small = try requirementWork(4);
    const large = try requirementWork(6);
    // Allow twice the growth of the calls and the requirements they relate.
    const limit = 2 * small * expectedScale(6) / expectedScale(4);
    if (large > limit) {
        std.debug.print("requirement work: 4 methods: {d}; 6 methods: {d} (limit {d})\n", .{ small, large, limit });
    }
    try std.testing.expect(large <= limit);
}
