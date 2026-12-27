//! Regression tests for https://github.com/roc-lang/roc/issues/14365.
//!
//! When each local function uses the one before it twice, or its type contains
//! the previous function's type twice, the number of paths through the program
//! doubles with every level while the program and its type graph grow by a
//! constant amount. Lowering must cost in proportion to the program and its
//! type graph, not the number of paths. Each test covers one walk that must
//! visit shared parts once, by lowering a program at three evenly spaced depths
//! and requiring an exact count of the work to grow about evenly. Boxy's type
//! conversion has its own test beside it (`src/postcheck/boxy/types.zig`).
const std = @import("std");
const postcheck = @import("postcheck");
const harness = @import("lower_to_lir_harness.zig");

const TestError = std.Io.Writer.Error || harness.LowerToLirHarnessError || error{
    LoweringWorkGrewSuperlinearly,
};

const depths = [3]usize{ 8, 12, 16 };

/// Fail when the work grows by more between the last two depths than twice
/// what it grew between the first two. Even steps in depth make linear growth
/// even, and a walk of every path grows sixteenfold.
fn expectLinear(label: []const u8, work: [3]u64) TestError!void {
    try std.testing.expect(work[1] > work[0]);
    try std.testing.expect(work[2] > work[1]);
    const first_stretch = work[1] - work[0];
    const second_stretch = work[2] - work[1];
    if (second_stretch > first_stretch * 2) {
        std.debug.print("{s}: {d}, {d} and {d} at {d}, {d} and {d} levels\n", .{
            label, work[0], work[1], work[2], depths[0], depths[1], depths[2],
        });
        return error.LoweringWorkGrewSuperlinearly;
    }
}

/// Each local function is used once, and its type holds the type of the one
/// before it twice.
fn writeDoublingTypes(writer: *std.Io.Writer, levels: usize) std.Io.Writer.Error!void {
    try writer.writeAll(
        \\dup = |f| (f, f)
        \\
        \\deep = |a, b| {
        \\    x0 = || (a, b)
        \\
    );
    for (1..levels + 1) |level| try writer.print("    x{d} = || dup(x{d})\n", .{ level, level - 1 });
    try writer.print("    x{d}\n}}\n\nwalk = |f| {{\n    (g0, _) = f()\n", .{levels});
    for (1..levels) |level| try writer.print("    (g{d}, _) = g{d}()\n", .{ level, level - 1 });
    try writer.print("    g{d}()\n}}\n", .{levels - 1});
    try writer.writeAll(
        \\
        \\main! = |args| {
        \\    (count, text) = walk(deep(args.len(), "a"))
        \\    echo!(count.to_str())
        \\    echo!(text)
        \\    Ok({})
        \\}
        \\
    );
}

/// Each local function uses the one before it twice, and every local function
/// has the same type.
fn writeDoublingUses(writer: *std.Io.Writer, levels: usize) std.Io.Writer.Error!void {
    try writer.writeAll(
        \\deep = |a| {
        \\    x0 = |use| if use a else a
        \\
    );
    for (1..levels + 1) |level| try writer.print(
        "    x{d} = |use| if use x{d}(Bool.False) else x{d}(Bool.False)\n",
        .{ level, level - 1, level - 1 },
    );
    try writer.print("    x{d}(Bool.False)\n}}\n", .{levels});
    try writer.writeAll(
        \\
        \\main! = |args| {
        \\    echo!(deep(args.len()).to_str())
        \\    echo!(deep("a"))
        \\    Ok({})
        \\}
        \\
    );
}

/// Sums the bytes requested through it.
const CountingAllocator = struct {
    child: std.mem.Allocator,
    requested_bytes: std.atomic.Value(u64) = .init(0),

    fn allocator(self: *CountingAllocator) std.mem.Allocator {
        return .{ .ptr = self, .vtable = &.{ .alloc = alloc, .resize = resize, .remap = remap, .free = free } };
    }

    fn count(self: *CountingAllocator, old_len: usize, new_len: usize) void {
        if (new_len > old_len) _ = self.requested_bytes.fetchAdd(new_len - old_len, .monotonic);
    }

    fn alloc(ctx: *anyopaque, len: usize, alignment: std.mem.Alignment, ret_addr: usize) ?[*]u8 {
        const self: *CountingAllocator = @ptrCast(@alignCast(ctx));
        const ptr = self.child.rawAlloc(len, alignment, ret_addr) orelse return null;
        self.count(0, len);
        return ptr;
    }

    fn resize(ctx: *anyopaque, memory: []u8, alignment: std.mem.Alignment, new_len: usize, ret_addr: usize) bool {
        const self: *CountingAllocator = @ptrCast(@alignCast(ctx));
        if (!self.child.rawResize(memory, alignment, new_len, ret_addr)) return false;
        self.count(memory.len, new_len);
        return true;
    }

    fn remap(ctx: *anyopaque, memory: []u8, alignment: std.mem.Alignment, new_len: usize, ret_addr: usize) ?[*]u8 {
        const self: *CountingAllocator = @ptrCast(@alignCast(ctx));
        const ptr = self.child.rawRemap(memory, alignment, new_len, ret_addr) orelse return null;
        self.count(memory.len, new_len);
        return ptr;
    }

    fn free(ctx: *anyopaque, memory: []u8, alignment: std.mem.Alignment, ret_addr: usize) void {
        const self: *CountingAllocator = @ptrCast(@alignCast(ctx));
        self.child.rawFree(memory, alignment, ret_addr);
    }
};

test "issue 14365: lambda-set solving a type that holds a shared type twice per level grows linearly" {
    var requested: [3]u64 = undefined;
    for (depths, &requested) |levels, *bytes| {
        var app: std.Io.Writer.Allocating = .init(std.testing.allocator);
        defer app.deinit();
        try writeDoublingTypes(&app.writer, levels);
        var counting: CountingAllocator = .{ .child = std.testing.allocator };
        try harness.expectLowersToLirWithOptions(app.written(), .{
            .specialization_strategy = .lss,
            .allocator = counting.allocator(),
        });
        bytes.* = counting.requested_bytes.load(.monotonic);
    }
    try expectLinear("bytes requested lowering doubling types under lss", requested);
}

test "issue 14365: monotype relates a local function used twice per level once per function" {
    var contexts: [3]u64 = undefined;
    for (depths, &contexts) |levels, *count| {
        var app: std.Io.Writer.Allocating = .init(std.testing.allocator);
        defer app.deinit();
        try writeDoublingUses(&app.writer, levels);
        var diagnostics: postcheck.Monotype.Lower.Diagnostics = .{};
        try harness.expectLowersToLirWithOptions(app.written(), .{
            .monotype_only = true,
            .monotype_diagnostics_out = &diagnostics,
        });
        count.* = diagnostics.body.body_contexts_created;
    }
    try expectLinear("body contexts created for doubling uses", contexts);
}

/// Each local function uses the one before it at two number literals, so each
/// use's type is an open variable of its own.
fn writeDoublingLiteralUses(writer: *std.Io.Writer, levels: usize) std.Io.Writer.Error!void {
    try writer.writeAll(
        \\deep = |a| {
        \\    x0 = |_| a
        \\
    );
    for (1..levels + 1) |level| try writer.print(
        "    x{d} = |n| if Bool.True x{d}(1) else x{d}(2)\n",
        .{ level, level - 1, level - 1 },
    );
    try writer.print("    x{d}(3)\n}}\n", .{levels});
    try writer.writeAll(
        \\
        \\main! = |args| {
        \\    echo!(deep(args.len()).to_str())
        \\    echo!(deep("a"))
        \\    Ok({})
        \\}
        \\
    );
}

test "issue 14365: monotype relates a local function used at two open types per level once per function" {
    var contexts: [3]u64 = undefined;
    for (depths, &contexts) |levels, *count| {
        var app: std.Io.Writer.Allocating = .init(std.testing.allocator);
        defer app.deinit();
        try writeDoublingLiteralUses(&app.writer, levels);
        var diagnostics: postcheck.Monotype.Lower.Diagnostics = .{};
        try harness.expectLowersToLirWithOptions(app.written(), .{
            .monotype_only = true,
            .monotype_diagnostics_out = &diagnostics,
        });
        count.* = diagnostics.body.body_contexts_created;
    }
    try expectLinear("body contexts created for doubling literal uses", contexts);
}

/// `pick` declares `next` and `again`, and `again` uses `next`. A literal of
/// `next` has the type of `pick`'s `count`, so converting it reads `pick`'s
/// scope from `next`'s, though `next` was reached through `again`'s.
const literal_through_siblings =
    \\pick = |value, count| {
    \\    next = |inner| if count == 0 inner else value
    \\    again = |inner| next(inner)
    \\    again(value)
    \\}
    \\
    \\main! = |args| {
    \\    echo!(pick("done", args.len()))
    \\    Ok({})
    \\}
    \\
;

/// `literal_through_siblings` with the literal in a top-level function that
/// `next` reaches through a local alias.
const literal_through_sibling_alias =
    \\is_zero = |n| n == 0
    \\
    \\pick = |value, count| {
    \\    zero = is_zero
    \\    next = |inner| if zero(count) inner else value
    \\    again = |inner| next(inner)
    \\    again(value)
    \\}
    \\
    \\main! = |args| {
    \\    echo!(pick("done", args.len()))
    \\    Ok({})
    \\}
    \\
;

/// `literal_through_siblings` with each sibling nested one scope deeper than
/// the scope whose variable the literal has the type of.
const literal_through_nested_siblings =
    \\pick = |value, count| {
    \\    middle = |other| {
    \\        next = |inner| if count == 0 inner else other
    \\        again = |inner| next(inner)
    \\        last = |inner| if count == 1 again(inner) else next(inner)
    \\        last(other)
    \\    }
    \\    outer = |inner| middle(inner)
    \\    outer(value)
    \\}
    \\
    \\main! = |args| {
    \\    echo!(pick("done", args.len()))
    \\    Ok({})
    \\}
    \\
;

test "issue 14365: a literal reached through sibling local functions converts in the scope declaring them" {
    for ([_][]const u8{ literal_through_siblings, literal_through_sibling_alias, literal_through_nested_siblings }) |app| {
        try harness.expectLowersToLirWithOptions(app, .{ .specialization_strategy = .lss });
        try harness.expectLowersToLirWithOptions(app, .{ .specialization_strategy = .boxy });
    }
}
