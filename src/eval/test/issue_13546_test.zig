//! Regression coverage for the per-worker inline-expect counters of
//! `runUnitImageBoolRootModules`.
//!
//! A worker runs one root at a time, and a root counts into at most one
//! module's expect sites, so each worker needs counters for one module's
//! sites only. The memory an extra worker costs must therefore not depend on
//! how many modules the batch runs.

const std = @import("std");
const Inspected = @import("../inspected.zig");

const Allocator = std.mem.Allocator;

/// Sums the bytes requested through it, from any thread.
const CountingAllocator = struct {
    child: Allocator,
    requested_bytes: std.atomic.Value(usize) = std.atomic.Value(usize).init(0),

    fn allocator(self: *CountingAllocator) Allocator {
        return .{ .ptr = self, .vtable = &.{
            .alloc = alloc,
            .resize = resize,
            .remap = remap,
            .free = free,
        } };
    }

    fn alloc(raw: *anyopaque, len: usize, alignment: std.mem.Alignment, ret_addr: usize) ?[*]u8 {
        const self: *CountingAllocator = @ptrCast(@alignCast(raw));
        const result = self.child.rawAlloc(len, alignment, ret_addr) orelse return null;
        _ = self.requested_bytes.fetchAdd(len, .monotonic);
        return result;
    }

    fn resize(raw: *anyopaque, memory: []u8, alignment: std.mem.Alignment, new_len: usize, ret_addr: usize) bool {
        const self: *CountingAllocator = @ptrCast(@alignCast(raw));
        if (!self.child.rawResize(memory, alignment, new_len, ret_addr)) return false;
        if (new_len > memory.len) _ = self.requested_bytes.fetchAdd(new_len - memory.len, .monotonic);
        return true;
    }

    fn remap(raw: *anyopaque, memory: []u8, alignment: std.mem.Alignment, new_len: usize, ret_addr: usize) ?[*]u8 {
        const self: *CountingAllocator = @ptrCast(@alignCast(raw));
        const result = self.child.rawRemap(memory, alignment, new_len, ret_addr) orelse return null;
        if (new_len > memory.len) _ = self.requested_bytes.fetchAdd(new_len - memory.len, .monotonic);
        return result;
    }

    fn free(raw: *anyopaque, memory: []u8, alignment: std.mem.Alignment, ret_addr: usize) void {
        const self: *CountingAllocator = @ptrCast(@alignCast(raw));
        self.child.rawFree(memory, alignment, ret_addr);
    }
};

fn passingRoot(ret: [*]u8, _: ?*anyopaque) callconv(.c) void {
    ret[0] = 1;
}

const expect_sites_per_module: usize = 256;

/// Bytes `runUnitImageBoolRootModules` requests for `module_count` modules of
/// one passing root each, run on `worker_count` workers.
fn requestedBytes(module_count: usize, worker_count: usize) (Inspected.Error || error{ TestExpectedEqual, TestUnexpectedResult })!usize {
    var counting = CountingAllocator{ .child = std.testing.allocator };
    const gpa = counting.allocator();

    const roots = [_]Inspected.UnitImageBoolRoot{.{ .entry = &passingRoot }};
    const modules = try std.testing.allocator.alloc(Inspected.UnitImageBoolRootModule, module_count);
    defer std.testing.allocator.free(modules);
    for (modules) |*module| module.* = .{ .roots = roots[0..] };

    var batch = try Inspected.runUnitImageBoolRootModules(gpa, modules, expect_sites_per_module, null, worker_count);
    defer batch.deinit(gpa);

    try std.testing.expectEqual(module_count, batch.results.len);
    for (batch.results) |result| {
        try std.testing.expect(result.outcome == .passed and result.outcome.passed);
    }
    return counting.requested_bytes.load(.monotonic);
}

test "issue 13546: per-worker expect counters do not scale with the module count" {
    // Going from 2 to 4 workers adds two workers' worth of state. That cost
    // must be the same whether the batch runs 4 modules or 16.
    const few_modules_extra = (try requestedBytes(4, 4)) - (try requestedBytes(4, 2));
    const many_modules_extra = (try requestedBytes(16, 4)) - (try requestedBytes(16, 2));
    try std.testing.expectEqual(few_modules_extra, many_modules_extra);
}
