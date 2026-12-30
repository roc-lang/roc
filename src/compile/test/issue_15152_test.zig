//! Regression test for https://github.com/roc-lang/roc/issues/15152.
//!
//! Certifying a function that defaults many optional fields, one after another,
//! must take work polynomial in the number of fields.

const std = @import("std");
const builtin = @import("builtin");
const lir = @import("lir");
const harness = @import("lower_to_lir_harness.zig");

const testing = std.testing;

/// An app whose `fill` gives each of `field_count` optional list fields a
/// default with `??`.
fn defaultedFieldsApp(gpa: std.mem.Allocator, field_count: usize) (std.mem.Allocator.Error || std.Io.Writer.Error)![]u8 {
    var source: std.Io.Writer.Allocating = .init(gpa);
    errdefer source.deinit();
    const writer = &source.writer;
    try writer.writeAll("Loose : {");
    for (0..field_count) |index| try writer.print(" f{d} : Try(List(Str), [Missing]),", .{index});
    try writer.writeAll(" }\n\nfill : Loose -> {");
    for (0..field_count) |index| try writer.print(" f{d} : List(Str),", .{index});
    try writer.writeAll(" }\nfill = |r| {");
    for (0..field_count) |index| try writer.print(" f{d}: r.f{d} ?? [],", .{ index, index });
    try writer.writeAll(
        \\ }
        \\
        \\main! = |args| {
        \\    given = if args.len() > 5 { Ok(args) } else { Err(Missing) }
        \\    full = fill({
    );
    for (0..field_count) |index| try writer.print(" f{d}: given,", .{index});
    try writer.writeAll(" })\n    echo!((full.f0.len()");
    for (1..field_count) |index| try writer.print(" + full.f{d}.len()", .{index});
    try writer.writeAll(
        \\).to_str())
        \\    Ok({})
        \\}
        \\
    );
    return source.toOwnedSlice();
}

fn defaultedFieldsArcWork(field_count: usize, opts: harness.LirLoweringOptions) (harness.LowerToLirHarnessError || std.Io.Writer.Error)!u64 {
    const gpa = testing.allocator;
    const source = try defaultedFieldsApp(gpa, field_count);
    defer gpa.free(source);

    // The delta over the process-global counter is meaningful because the test
    // runner executes tests in one thread; nothing else certifies between the
    // two reads.
    const before = lir.ArcCertify.balance_queries_certified;
    try harness.expectLowersToLirWithOptions(source, opts);
    return lir.ArcCertify.balance_queries_certified - before;
}

/// An app whose loop gives each of `field_count` records from outside the loop
/// a default with `??`.
fn defaultedInLoopApp(gpa: std.mem.Allocator, field_count: usize) (std.mem.Allocator.Error || std.Io.Writer.Error)![]u8 {
    var source: std.Io.Writer.Allocating = .init(gpa);
    errdefer source.deinit();
    const writer = &source.writer;
    try writer.writeAll("pick : List(Str)");
    for (0..field_count) |_| try writer.writeAll(", { v : Try(List(Str), [Missing]) }");
    try writer.writeAll(" -> U64\npick = |items");
    for (0..field_count) |index| try writer.print(", r{d}", .{index});
    try writer.writeAll("| {\n    var $total = 0\n    for item in items {\n");
    for (0..field_count) |index| try writer.print("        a{d} = r{d}.v ?? [item]\n", .{ index, index });
    try writer.writeAll("        $total = $total");
    for (0..field_count) |index| try writer.print(" + a{d}.len()", .{index});
    try writer.writeAll(
        \\
        \\    }
        \\    $total
        \\}
        \\
        \\main! = |args| {
        \\    given = if args.len() > 5 { Ok(args) } else { Err(Missing) }
        \\    echo!(pick(args
    );
    for (0..field_count) |_| try writer.writeAll(", { v: given }");
    try writer.writeAll(
        \\).to_str())
        \\    Ok({})
        \\}
        \\
    );
    return source.toOwnedSlice();
}

fn defaultedInLoopArcWork(field_count: usize, opts: harness.LirLoweringOptions) (harness.LowerToLirHarnessError || std.Io.Writer.Error)!u64 {
    const gpa = testing.allocator;
    const source = try defaultedInLoopApp(gpa, field_count);
    defer gpa.free(source);
    const before = lir.ArcCertify.balance_queries_certified;
    try harness.expectLowersToLirWithOptions(source, opts);
    return lir.ArcCertify.balance_queries_certified - before;
}

test "issue 15152: ARC certification work stays polynomial in the number of defaulted optional fields" {
    // The pipeline certifies its ARC output, and so moves this counter, only
    // in debug builds.
    if (builtin.mode != .debug) return;

    const configs = [_]struct { name: []const u8, opts: harness.LirLoweringOptions }{
        .{ .name = "dev", .opts = .{ .dev_lir = true } },
        .{ .name = "optimized", .opts = .{ .optimized_lir = true } },
    };
    for (configs) |config| {
        const narrow = try defaultedFieldsArcWork(6, config.opts);
        const wide = try defaultedFieldsArcWork(12, config.opts);

        try testing.expect(narrow > 0);
        // Twice the fields is twice the code, each part of which may do work
        // proportional to the fields in scope. An 8x bound leaves room for
        // that quadratic work and rejects states that double with every
        // field, which would multiply the work by at least 64.
        if (wide > narrow * 8) {
            std.debug.print(
                "{s} ARC certification work grew exponentially: {d} ownership-balance queries at 6 defaulted fields, {d} at 12\n",
                .{ config.name, narrow, wide },
            );
            return error.ArcCertificationWorkGrewExponentially;
        }
    }
}

test "issue 15152: ARC certification work stays polynomial in the records a loop body defaults fields of" {
    if (builtin.mode != .debug) return;

    for ([_]harness.LirLoweringOptions{ .{ .dev_lir = true }, .{ .optimized_lir = true } }) |opts| {
        const narrow = try defaultedInLoopArcWork(6, opts);
        const wide = try defaultedInLoopArcWork(12, opts);
        try testing.expect(narrow > 0);
        // Each join tracks the records defaulted so far, so doubling them may
        // take up to cubic work. States that double with every record would
        // multiply the work by at least 64.
        if (wide > narrow * 16) {
            std.debug.print("ARC certification work grew from {d} to {d} ownership-balance queries\n", .{ narrow, wide });
            return error.ArcCertificationWorkGrewExponentially;
        }
    }
}
