//! Regression test for https://github.com/roc-lang/roc/issues/13412.
//!
//! Lambda-set instance discovery places each occurrence of a binding group
//! into one of the group's instances. Here `apply` is instantiated once per
//! handler, and each handler gives it a distinct instance: the same wrapper
//! lambda, capturing a different handler. Placing those occurrences must
//! not compare each one against every instance found before it, so the
//! number of whole-occurrence comparisons grows linearly with the handlers.
const std = @import("std");
const lir = @import("lir");
const harness = @import("lower_to_lir_harness.zig");

fn comparisons(handlers: usize) harness.LowerToLirHarnessError!usize {
    const gpa = std.testing.allocator;
    var source: std.ArrayList(u8) = .empty;
    defer source.deinit(gpa);
    try source.appendSlice(gpa,
        \\wrap : (U64 -> U64) -> (U64 -> U64)
        \\wrap = |f| |x| f(x)
        \\
        \\apply : (U64 -> U64) -> U64
        \\apply = |g| g(1)
        \\
        \\main! = |_args| {
        \\
    );
    for (0..handlers) |index| try source.print(gpa, "    total{d} = apply(wrap(|x| x + {d}))\n", .{ index, index });
    try source.appendSlice(gpa, "    echo!((0");
    for (0..handlers) |index| try source.print(gpa, " + total{d}", .{index});
    try source.appendSlice(gpa, ").to_str())\n    Ok({})\n}\n");

    var metrics: lir.CheckedPipeline.WorkMetrics = .{};
    try harness.expectLowersToLirWithOptions(source.items, .{ .work_metrics_out = &metrics });
    return metrics.lambda_instance_comparisons;
}

test "issue 13412: lambda-set instance discovery compares occurrences linearly" {
    const at_16 = try comparisons(16);
    const at_32 = try comparisons(32);
    const at_64 = try comparisons(64);

    const first_stretch = at_32 - at_16;
    const second_stretch = at_64 - at_32;
    if (second_stretch > first_stretch * 5 / 2) {
        std.debug.print(
            "lambda-set instance discovery made {d}, {d} and {d} occurrence comparisons for 16, 32 and 64 handlers\n",
            .{ at_16, at_32, at_64 },
        );
        return error.InstanceComparisonsGrewSuperlinearly;
    }
}

const depth = 10_000;
const small_stack_size = 8 * 1024 * 1024;

fn lowerOnSmallStack(source: []const u8, result: *harness.LowerToLirHarnessError!void) void {
    result.* = harness.expectLowersToLir(source);
}

test "issue 13412: occurrences differing only deep inside their types are told apart on a small stack" {
    // `keep` is instantiated twice at record types nested `depth` deep,
    // whose innermost fields hold the same wrapper lambda capturing
    // different handlers. Every level is a node of `keep`'s scheme, so
    // keying, comparing and telling apart the two occurrences, which share
    // a key and differ only in that capture, each meet `depth` levels.
    const gpa = std.testing.allocator;
    var source: std.ArrayList(u8) = .empty;
    defer source.deinit(gpa);
    try source.appendSlice(gpa, "wrap = |f| |x| f(x)\n\nkeep = |r| r\n\nmain! = |args| {\n");
    for ([_][]const u8{ "wrap(|x| x + List.len(args))", "wrap(|x| x * List.len(args))" }, 0..) |leaf, index| {
        try source.print(gpa, "    _kept{d} = keep(", .{index});
        for (0..depth) |_| try source.appendSlice(gpa, "{ a: ");
        try source.appendSlice(gpa, leaf);
        for (0..depth) |_| try source.appendSlice(gpa, " }");
        try source.appendSlice(gpa, ")\n");
    }
    try source.appendSlice(gpa, "    Ok({})\n}\n");

    var result: harness.LowerToLirHarnessError!void = {};
    const thread = try std.Thread.spawn(.{ .stack_size = small_stack_size }, lowerOnSmallStack, .{ source.items, &result });
    thread.join();
    try result;
}

test "issue 13412: occurrences sort into the instances comparing every earlier instance finds" {
    // Instance discovery checks its classes against that full scan in test
    // builds. Here equal occurrences recur, occurrences differ in the
    // lambda, in what it captures, and in how many lambdas a set holds, and
    // several share a key.
    try harness.expectLowersToLir(
        \\wrap = |f| |x| f(x)
        \\
        \\apply = |g| g(1)
        \\
        \\main! = |args| {
        \\    n = List.len(args)
        \\    m = n + 1
        \\    inc = |x| x + 1
        \\    add_n = |x| x + n
        \\    add_m = |x| x + m
        \\    either = if n > 2 inc else add_n
        \\    other = if n > 3 add_m else add_n
        \\    a = apply(wrap(inc))
        \\    b = apply(wrap(add_n))
        \\    c = apply(wrap(inc))
        \\    d = apply(wrap(either))
        \\    e = apply(wrap(other))
        \\    f = apply(wrap(add_n))
        \\    g = apply(wrap(either))
        \\    h = apply(wrap(wrap(inc)))
        \\    i = apply(wrap(wrap(add_m)))
        \\    j = apply(wrap(wrap(inc)))
        \\    k = apply(inc)
        \\    l = apply(add_n)
        \\    echo!((a + b + c + d + e + f + g + h + i + j + k + l).to_str())
        \\    Ok({})
        \\}
    );
}
