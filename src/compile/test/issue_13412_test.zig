//! Regression test for https://github.com/roc-lang/roc/issues/13412.
//!
//! Lambda-set instance discovery places each occurrence of a binding group
//! into one of the group's instances. Here `apply` is instantiated once per
//! handler, and each handler gives it a distinct instance: the same wrapper
//! lambda, capturing a different handler. Placing those occurrences must
//! not compare each one against every instance found before it, so what
//! discovery numbers to tell them apart grows linearly with the handlers.
const std = @import("std");
const lir = @import("lir");
const harness = @import("lower_to_lir_harness.zig");

fn numberedTerms(handlers: usize) harness.LowerToLirHarnessError!usize {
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
    return metrics.lambda_instance_terms;
}

test "issue 13412: lambda-set instance discovery tells occurrences apart in linear work" {
    const at_16 = try numberedTerms(16);
    const at_32 = try numberedTerms(32);
    const at_64 = try numberedTerms(64);

    const first_stretch = at_32 - at_16;
    const second_stretch = at_64 - at_32;
    if (second_stretch > first_stretch * 5 / 2) {
        std.debug.print(
            "lambda-set instance discovery numbered {d}, {d} and {d} terms for 16, 32 and 64 handlers\n",
            .{ at_16, at_32, at_64 },
        );
        return error.InstanceWorkGrewSuperlinearly;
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
    // keying and numbering the two occurrences, which share a key and differ
    // only in that capture, each meet `depth` levels.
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

const distinct_occurrences =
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
    \\    d = apply(wrap(either))
    \\    e = apply(wrap(other))
    \\    h = apply(wrap(wrap(inc)))
    \\    i = apply(wrap(wrap(add_m)))
    \\    k = apply(inc)
    \\    l = apply(add_n)
    \\
;

fn instances(rest: []const u8) harness.LowerToLirHarnessError!usize {
    const gpa = std.testing.allocator;
    const source = try std.mem.concat(gpa, u8, &.{ distinct_occurrences, rest });
    defer gpa.free(source);
    var metrics: lir.CheckedPipeline.WorkMetrics = .{};
    try harness.expectLowersToLirWithOptions(source, .{ .work_metrics_out = &metrics });
    return metrics.lambda_instances;
}

test "issue 13412: equal occurrences that share a key are one instance, and unequal ones are not" {
    // The occurrences differ in the lambda, in what it captures, and in how
    // many lambdas a set holds, and several share a key.
    const distinct = try instances(
        \\    echo!((a + b + d + e + h + i + k + l).to_str())
        \\    Ok({})
        \\}
    );
    // Each of these repeats an occurrence above.
    const repeated = try instances(
        \\    c = apply(wrap(inc))
        \\    f = apply(wrap(add_n))
        \\    g = apply(wrap(either))
        \\    j = apply(wrap(wrap(inc)))
        \\    echo!((a + b + d + e + h + i + k + l + c + f + g + j).to_str())
        \\    Ok({})
        \\}
    );
    try std.testing.expectEqual(distinct, repeated);
    // This one differs from every occurrence above only two wrappers deep.
    const another = try instances(
        \\    o = apply(wrap(wrap(add_n)))
        \\    echo!((a + b + d + e + h + i + k + l + o).to_str())
        \\    Ok({})
        \\}
    );
    try std.testing.expect(another > distinct);
}
