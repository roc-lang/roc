//! repro for https://github.com/roc-lang/roc/issues/13776
//! A value with an infinite type through `List`, matched against three
//! string-literal patterns, must check in bounded work and report the
//! infinite type, the same as the two-pattern match does. Measures bytes
//! allocated while checking, not time.

const std = @import("std");
const TestEnv = @import("TestEnv.zig");

/// Allocator that refuses every allocation once `budget` total bytes have
/// been requested, so unbounded growth fails the test instead of running
/// forever.
const BudgetAllocator = struct {
    inner: std.mem.Allocator,
    requested: usize = 0,
    budget: usize,

    fn allocator(self: *BudgetAllocator) std.mem.Allocator {
        return .{ .ptr = self, .vtable = &.{ .alloc = alloc, .resize = resize, .remap = remap, .free = free } };
    }

    fn charge(self: *BudgetAllocator, len: usize) bool {
        if (self.requested + len > self.budget) return false;
        self.requested += len;
        return true;
    }

    fn alloc(ctx: *anyopaque, len: usize, alignment: std.mem.Alignment, ra: usize) ?[*]u8 {
        const self: *BudgetAllocator = @ptrCast(@alignCast(ctx));
        if (!self.charge(len)) return null;
        return self.inner.rawAlloc(len, alignment, ra);
    }

    fn resize(ctx: *anyopaque, memory: []u8, alignment: std.mem.Alignment, new_len: usize, ra: usize) bool {
        const self: *BudgetAllocator = @ptrCast(@alignCast(ctx));
        if (new_len > memory.len and !self.charge(new_len - memory.len)) return false;
        return self.inner.rawResize(memory, alignment, new_len, ra);
    }

    fn remap(ctx: *anyopaque, memory: []u8, alignment: std.mem.Alignment, new_len: usize, ra: usize) ?[*]u8 {
        const self: *BudgetAllocator = @ptrCast(@alignCast(ctx));
        if (new_len > memory.len and !self.charge(new_len - memory.len)) return null;
        return self.inner.rawRemap(memory, alignment, new_len, ra);
    }

    fn free(ctx: *anyopaque, memory: []u8, alignment: std.mem.Alignment, ra: usize) void {
        const self: *BudgetAllocator = @ptrCast(@alignCast(ctx));
        self.inner.rawFree(memory, alignment, ra);
    }
};

const two_patterns =
    \\v1 = "x"
    \\v0 = [v1, [v1]]
    \\v2 = match v1 {
    \\    "a" => 0
    \\    "b" => 0
    \\}
;

const three_patterns =
    \\v1 = "x"
    \\v0 = [v1, [v1]]
    \\v2 = match v1 {
    \\    "a" => 0
    \\    "b" => 0
    \\    "c" => 0
    \\}
;

fn hasInfiniteRecursion(env: *const TestEnv) bool {
    for (env.checker.problems.problems.items) |problem| {
        if (problem == .infinite_recursion) return true;
    }
    return false;
}

test "issue 13776: string-literal match on an infinite List type checks in bounded work" {
    var baseline = BudgetAllocator{ .inner = std.testing.allocator, .budget = std.math.maxInt(usize) };
    const baseline_bytes = blk: {
        var env = try TestEnv.initWithAllocator(baseline.allocator(), "Test", two_patterns);
        defer env.deinit();
        try std.testing.expect(hasInfiniteRecursion(&env));
        break :blk baseline.requested;
    };

    // One more string pattern adds a bounded amount of checking work; ten
    // times the two-pattern program's allocations is far more than it needs.
    var budgeted = BudgetAllocator{ .inner = std.testing.allocator, .budget = 10 * baseline_bytes };
    var env = TestEnv.initWithAllocator(budgeted.allocator(), "Test", three_patterns) catch |err| {
        std.debug.print("checking three string patterns exceeded {d} bytes (two patterns: {d})\n", .{ budgeted.budget, baseline_bytes });
        return err;
    };
    defer env.deinit();
    try std.testing.expect(hasInfiniteRecursion(&env));
}
