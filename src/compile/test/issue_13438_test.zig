//! Regression test for https://github.com/roc-lang/roc/issues/13438.
//!
//! In a chain of polymorphic hooks where each link passes an open numeral
//! literal to a hook and then calls the previous link, every link's literal
//! is converted through one literal-chain frame per link still above it.
//! Composing those frames' dictionaries must not retain memory beyond what
//! the chain itself holds: the memory lowering holds at its peak must grow
//! no faster than the chain's length, not with its cube.
const std = @import("std");
const harness = @import("lower_to_lir_harness.zig");

fn app(comptime links: usize) []const u8 {
    comptime var source: []const u8 =
        \\Worker := [].{
        \\    start! = |hooks| Worker.h
    ++ std.fmt.comptimePrint("{d}", .{links}) ++
        \\!(hooks)
        \\
        \\    h1! = |hooks| {
        \\        info! = hooks.log.info!
        \\        info!(1)
        \\    }
        \\
    ;
    comptime var link: usize = 2;
    inline while (link <= links) : (link += 1) {
        source = source ++ std.fmt.comptimePrint(
            \\    h{d}! = |hooks| {{
            \\        info! = hooks.log.info!
            \\        info!({d})
            \\        Worker.h{d}!(hooks)
            \\    }}
            \\
            \\
        , .{ link, link, link - 1 });
    }
    return source ++
        \\}
        \\
        \\main! = |_args| {
        \\    Worker.start!({ log: { info!: |m| echo!(m.to_str()) } })
        \\    Ok({})
        \\}
    ;
}

/// Wraps an allocator and records the most bytes it held live at once.
const PeakAllocator = struct {
    child: std.mem.Allocator,
    live: std.atomic.Value(usize) = .init(0),
    peak: std.atomic.Value(usize) = .init(0),

    fn allocator(self: *PeakAllocator) std.mem.Allocator {
        return .{ .ptr = self, .vtable = &.{ .alloc = alloc, .resize = resize, .remap = remap, .free = free } };
    }

    fn grow(self: *PeakAllocator, old_len: usize, new_len: usize) void {
        if (new_len < old_len) {
            _ = self.live.fetchSub(old_len - new_len, .monotonic);
            return;
        }
        const live = self.live.fetchAdd(new_len - old_len, .monotonic) + (new_len - old_len);
        _ = self.peak.fetchMax(live, .monotonic);
    }

    fn alloc(ctx: *anyopaque, len: usize, alignment: std.mem.Alignment, ret_addr: usize) ?[*]u8 {
        const self: *PeakAllocator = @ptrCast(@alignCast(ctx));
        const ptr = self.child.rawAlloc(len, alignment, ret_addr) orelse return null;
        self.grow(0, len);
        return ptr;
    }

    fn resize(ctx: *anyopaque, memory: []u8, alignment: std.mem.Alignment, new_len: usize, ret_addr: usize) bool {
        const self: *PeakAllocator = @ptrCast(@alignCast(ctx));
        if (!self.child.rawResize(memory, alignment, new_len, ret_addr)) return false;
        self.grow(memory.len, new_len);
        return true;
    }

    fn remap(ctx: *anyopaque, memory: []u8, alignment: std.mem.Alignment, new_len: usize, ret_addr: usize) ?[*]u8 {
        const self: *PeakAllocator = @ptrCast(@alignCast(ctx));
        const ptr = self.child.rawRemap(memory, alignment, new_len, ret_addr) orelse return null;
        self.grow(memory.len, new_len);
        return ptr;
    }

    fn free(ctx: *anyopaque, memory: []u8, alignment: std.mem.Alignment, ret_addr: usize) void {
        const self: *PeakAllocator = @ptrCast(@alignCast(ctx));
        self.child.rawFree(memory, alignment, ret_addr);
        self.grow(memory.len, 0);
    }
};

fn peakBytes(app_body: []const u8) harness.LowerToLirHarnessError!usize {
    var peak: PeakAllocator = .{ .child = std.testing.allocator };
    try harness.expectLowersToLirWithOptions(app_body, .{ .allocator = peak.allocator() });
    return peak.peak.load(.monotonic);
}

test "issue 13438: a hook chain passing open literals holds memory proportional to its length" {
    const at_20 = try peakBytes(comptime app(20));
    const at_40 = try peakBytes(comptime app(40));
    const at_80 = try peakBytes(comptime app(80));

    // Doubling the chain may at most double the memory lowering holds.
    if (at_40 > at_20 * 2 or at_80 > at_40 * 2) {
        std.debug.print(
            "lowering held at most {d}, {d} and {d} bytes at 20, 40 and 80 links\n",
            .{ at_20, at_40, at_80 },
        );
        return error.LoweringMemoryGrewSuperlinearly;
    }
}
