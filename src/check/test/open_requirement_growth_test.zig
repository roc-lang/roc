//! Literals and operators on types nothing has decided yet should cost the
//! same however many of them a module has. Measure how many waiting literals
//! and requirements checking reads, not time.

const std = @import("std");
const TestEnv = @import("TestEnv.zig");

const Shape = enum { constants, constants_decided_later, operators_on_one_value, literal_sum };

fn openRequirementReads(shape: Shape, count: usize) TestEnv.TestEnvError!usize {
    var source = std.Io.Writer.Allocating.init(std.testing.allocator);
    defer source.deinit();
    const w = &source.writer;
    switch (shape) {
        .constants => for (0..count) |i| try w.print("n{d} = {d}\ns{d} = \"{d}\"\n", .{ i, i, i, i }),
        .constants_decided_later => {
            for (0..count) |i| try w.print("n{d} = {d}\n", .{ i, i });
            for (0..count) |i| try w.print("u{d} : U64\nu{d} = n{d}\n", .{ i, i, i });
        },
        .operators_on_one_value => {
            try w.writeAll("total = |a, b| a");
            for (0..count) |_| try w.writeAll(" + b");
            try w.writeAll("\n");
        },
        .literal_sum => {
            try w.writeAll("total = 0");
            for (0..count) |i| try w.print(" + {d}", .{i});
            try w.writeAll("\n");
        },
    }

    var env = try TestEnv.init("Test", source.written());
    defer env.deinit();
    try env.assertNoErrors();
    return env.checker.test_open_requirement_reads;
}

fn expectLinearReads(shape: Shape) TestEnv.TestEnvError!void {
    const small = try openRequirementReads(shape, 64);
    const large = try openRequirementReads(shape, 256);
    if (large > 8 * small) std.debug.print("{t}: 64: {d}; 256: {d}\n", .{ shape, small, large });
    try std.testing.expect(large <= 8 * small);
}

test "open requirement growth: constants that take their default" {
    try expectLinearReads(.constants);
}

test "open requirement growth: constants whose types later uses decide" {
    try expectLinearReads(.constants_decided_later);
}

test "open requirement growth: many operators on one undecided type" {
    try expectLinearReads(.operators_on_one_value);
}

test "open requirement growth: a long sum of number literals" {
    try expectLinearReads(.literal_sum);
}
