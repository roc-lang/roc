//! Scaling regressions for the checked strict-demand analysis
//! (`DependencyGraph.buildCheckedDependencyGraph`).
//! repro for https://github.com/roc-lang/roc/issues/13520
//!
//! Both programs are valid Roc. The work the analysis does on them must grow
//! no faster than the programs themselves:
//!
//! - Nesting a higher-order call `apply(apply(...(leaf)...))` D levels deep
//!   must not re-walk the innermost argument once per path through the
//!   nesting. The leaf holds one call of an imported function, and every
//!   walk of that call asks the caller-supplied `ForeignCallees.invokes`
//!   about it, so counting those questions counts the leaf's walks exactly.
//! - Propagating function values through a chain of N value definitions that
//!   each read the next must not re-expand every definition's demand on every
//!   pass of a fixpoint over the whole module. Each definition here calls a
//!   local function, so each expansion of its demand makes allocator calls,
//!   and counting the analysis's allocator calls counts those expansions.
//! - A chain of N value definitions that each read the next, hold a function
//!   value, and call a function value they do not name must not gather, in
//!   each definition, every function value held below it. Each gathered value
//!   takes a set entry, so counting the bytes the analysis requests counts
//!   those entries.
//! - N value definitions that each call function values they read out of the
//!   last of N values, each of which holds a function value of its own and
//!   everything the two before it hold, must share what they gather. So must
//!   N value definitions that each call the first of a chain of N functions,
//!   each reading a value of its own.

const std = @import("std");
const can = @import("can");
const TestEnv = @import("./TestEnv.zig");

const DependencyGraph = can.DependencyGraph;

/// Forwards to `child`, counting every allocation, resize and remap request
/// and the bytes it allocates.
const CountingAllocator = struct {
    child: std.mem.Allocator,
    calls: usize = 0,
    bytes: usize = 0,

    fn allocator(self: *CountingAllocator) std.mem.Allocator {
        return .{ .ptr = self, .vtable = &.{ .alloc = alloc, .resize = resize, .remap = remap, .free = free } };
    }

    fn alloc(ctx: *anyopaque, len: usize, alignment: std.mem.Alignment, ret_addr: usize) ?[*]u8 {
        const self: *CountingAllocator = @ptrCast(@alignCast(ctx));
        self.calls += 1;
        self.bytes += len;
        return self.child.rawAlloc(len, alignment, ret_addr);
    }

    fn resize(ctx: *anyopaque, memory: []u8, alignment: std.mem.Alignment, new_len: usize, ret_addr: usize) bool {
        const self: *CountingAllocator = @ptrCast(@alignCast(ctx));
        self.calls += 1;
        return self.child.rawResize(memory, alignment, new_len, ret_addr);
    }

    fn remap(ctx: *anyopaque, memory: []u8, alignment: std.mem.Alignment, new_len: usize, ret_addr: usize) ?[*]u8 {
        const self: *CountingAllocator = @ptrCast(@alignCast(ctx));
        self.calls += 1;
        return self.child.rawRemap(memory, alignment, new_len, ret_addr);
    }

    fn free(ctx: *anyopaque, memory: []u8, alignment: std.mem.Alignment, ret_addr: usize) void {
        const self: *CountingAllocator = @ptrCast(@alignCast(ctx));
        self.child.rawFree(memory, alignment, ret_addr);
    }
};

const Measurement = struct {
    /// Questions asked of `ForeignCallees.invokes`.
    foreign_queries: usize,
    /// Allocator calls made by the analysis.
    allocator_calls: usize,
    /// Bytes the analysis allocated.
    allocated_bytes: usize,
};

fn countForeignQuery(context: *const anyopaque, _: DependencyGraph.ForeignCallee) std.mem.Allocator.Error!bool {
    const queries: *usize = @ptrCast(@alignCast(@constCast(context)));
    queries.* += 1;
    return false;
}

/// Check `source`, then run the checked strict-demand analysis over it again
/// with counting inputs.
fn measure(source: []const u8) TestEnv.TestEnvError!Measurement {
    var env = try TestEnv.init("Test", source);
    defer env.deinit();
    try env.assertNoErrors();

    var counting = CountingAllocator{ .child = std.testing.allocator };
    var foreign_queries: usize = 0;
    var demand = try DependencyGraph.buildCheckedDependencyGraph(
        env.module_env,
        env.module_env.all_defs,
        &.{},
        .{ .context = &foreign_queries, .invokes = countForeignQuery },
        counting.allocator(),
    );
    demand.deinit(counting.allocator());
    return .{ .foreign_queries = foreign_queries, .allocator_calls = counting.calls, .allocated_bytes = counting.bytes };
}

/// `x = apply(apply(...(leaf)...))`, `depth` calls deep, where `apply` calls
/// its argument and returns it, and the leaf makes one imported call.
fn nestedApplySource(gpa: std.mem.Allocator, depth: usize) (std.Io.Writer.Error || std.mem.Allocator.Error)![]u8 {
    var out: std.Io.Writer.Allocating = .init(gpa);
    errdefer out.deinit();
    const w = &out.writer;
    try w.writeAll(
        \\apply = |f| {
        \\    _ = f(0.U64)
        \\    f
        \\}
        \\x =
    );
    for (0..depth) |_| try w.writeAll("apply(");
    try w.writeAll("if Str.is_empty(\"\") |n| n else |n| n");
    for (0..depth) |_| try w.writeAll(")");
    try w.writeAll("\n");
    return out.toOwnedSlice();
}

/// `v0 = if pred(0) v1 else [f0]`, ..., `v{n-1} = [f{n-1}]`: each value
/// reads the next one in source order and holds the function values it does.
fn valueChainSource(gpa: std.mem.Allocator, n: usize) (std.Io.Writer.Error || std.mem.Allocator.Error)![]u8 {
    var out: std.Io.Writer.Allocating = .init(gpa);
    errdefer out.deinit();
    const w = &out.writer;
    try w.writeAll("pred = |_| True\n");
    for (0..n) |i| try w.print("f{d} = |x| x\n", .{i});
    for (0..n) |i| {
        if (i + 1 == n) {
            try w.print("v{d} = [f{d}]\n", .{ i, i });
        } else {
            try w.print("v{d} = if pred(0.U64) v{d} else [f{d}]\n", .{ i, i + 1, i });
        }
    }
    return out.toOwnedSlice();
}

/// `v0 = (if pred(0) f0 else g)(v1)`, ..., `v{n-1} = 0`: each value calls a
/// computed function value on the next value in source order.
fn invokingChainSource(gpa: std.mem.Allocator, n: usize) (std.Io.Writer.Error || std.mem.Allocator.Error)![]u8 {
    var out: std.Io.Writer.Allocating = .init(gpa);
    errdefer out.deinit();
    const w = &out.writer;
    try w.writeAll("pred = |_| True\ng = |x| x\n");
    for (0..n) |i| try w.print("f{d} = |x| x\n", .{i});
    for (0..n) |i| {
        if (i + 1 == n) {
            try w.print("v{d} = 0.U64\n", .{i});
        } else {
            try w.print("v{d} = (if pred(0.U64) f{d} else g)(v{d})\n", .{ i, i, i + 1 });
        }
    }
    return out.toOwnedSlice();
}

test "issue 13520: nested higher-order calls walk the innermost argument a bounded number of times" {
    const gpa = std.testing.allocator;
    var queries: [2]usize = undefined;
    for ([_]usize{ 8, 16 }, &queries) |depth, *count| {
        const source = try nestedApplySource(gpa, depth);
        defer gpa.free(source);
        count.* = (try measure(source)).foreign_queries;
    }
    // Doubling the nesting depth at most doubles the walks of the one
    // imported call in the leaf.
    if (queries[1] > 2 * queries[0]) {
        std.debug.print(
            "leaf's imported call walked {d} times at depth 8 and {d} times at depth 16\n",
            .{ queries[0], queries[1] },
        );
        return error.TestExpectedLinearGrowth;
    }
}

test "issue 13520: function values propagate through a value chain in linear work" {
    const gpa = std.testing.allocator;
    var calls: [3]usize = undefined;
    for ([_]usize{ 20, 40, 80 }, &calls) |n, *count| {
        const source = try valueChainSource(gpa, n);
        defer gpa.free(source);
        count.* = (try measure(source)).allocator_calls;
    }
    // Each step doubles the program, so linear work grows by about the same
    // amount each step; the second increase may be at most twice the first.
    const first_increase = calls[1] - calls[0];
    const second_increase = calls[2] - calls[1];
    if (second_increase > 2 * first_increase) {
        std.debug.print(
            "allocator calls for chains of 20, 40, 80 values: {d}, {d}, {d}\n",
            .{ calls[0], calls[1], calls[2] },
        );
        return error.TestExpectedLinearGrowth;
    }
}

/// `n` values that only store function values, each holding its own and what
/// the two before it hold, and `n` values that each call a function value read
/// out of the last one.
fn sharedHoldersSource(gpa: std.mem.Allocator, n: usize) (std.Io.Writer.Error || std.mem.Allocator.Error)![]u8 {
    var out: std.Io.Writer.Allocating = .init(gpa);
    errdefer out.deinit();
    const w = &out.writer;
    try w.writeAll("pred = |_| True\n");
    for (0..n) |i| try w.print("c{d} = {d}.U64\nf{d} = |x| x + c{d}\n", .{ i, i, i, i });
    for (0..n) |i| {
        if (i < 2) {
            try w.print("h{d} = {{ own: f{d}, near: f{d}, far: f{d} }}\n", .{ i, i, i, i });
        } else {
            try w.print("h{d} = {{ own: f{d}, near: h{d}.own, far: h{d}.far }}\n", .{ i, i, i - 1, i - 2 });
        }
    }
    for (0..n) |i| try w.print("v{d} = (if pred(0.U64) h{d}.near else h{d}.far)(0.U64)\n", .{ i, n - 1, n - 1 });
    return out.toOwnedSlice();
}

/// `f0 = |x| f1(x) + c0`, ..., and `n` values that each call `f0`.
fn sharedCallChainSource(gpa: std.mem.Allocator, n: usize) (std.Io.Writer.Error || std.mem.Allocator.Error)![]u8 {
    var out: std.Io.Writer.Allocating = .init(gpa);
    errdefer out.deinit();
    const w = &out.writer;
    for (0..n) |i| {
        try w.print("c{d} = {d}.U64\n", .{ i, i });
        if (i + 1 == n) {
            try w.print("f{d} = |x| x + c{d}\n", .{ i, i });
        } else {
            try w.print("f{d} = |x| f{d}(x) + c{d}\n", .{ i, i + 1, i });
        }
    }
    for (0..n) |i| try w.print("v{d} = f0({d}.U64)\n", .{ i, i });
    return out.toOwnedSlice();
}

test "issue 15089: a chain of values that invoke function values takes linear work" {
    try expectLinearBytes(invokingChainSource);
}

test "issue 15089: values that invoke what the same values hold share the work" {
    try expectLinearBytes(sharedHoldersSource);
}

test "issue 15089: values that call the same functions share the work" {
    try expectLinearBytes(sharedCallChainSource);
}

fn expectLinearBytes(sourceOf: *const fn (std.mem.Allocator, usize) (std.Io.Writer.Error || std.mem.Allocator.Error)![]u8) (TestEnv.TestEnvError || std.Io.Writer.Error || error{TestExpectedLinearGrowth})!void {
    const gpa = std.testing.allocator;
    var bytes: [3]usize = undefined;
    for ([_]usize{ 100, 200, 400 }, &bytes) |n, *count| {
        const source = try sourceOf(gpa, n);
        defer gpa.free(source);
        count.* = (try measure(source)).allocated_bytes;
    }
    // Each step doubles the program, so linear work doubles the increase and
    // quadratic work quadruples it.
    const first_increase = bytes[1] - bytes[0];
    const second_increase = bytes[2] - bytes[1];
    if (second_increase > 3 * first_increase) {
        std.debug.print(
            "bytes allocated for 100, 200, 400 values: {d}, {d}, {d}\n",
            .{ bytes[0], bytes[1], bytes[2] },
        );
        return error.TestExpectedLinearGrowth;
    }
}
