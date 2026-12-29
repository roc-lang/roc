//! A host with a runtime input, no indirect calls, and a trap-only crash
//! handler. Unlike test/wasm/platform, it cannot observe a crash message.

const std = @import("std");
const host_alloc = @import("host_alloc");

extern fn roc_main(u64) callconv(.c) u64;

export fn run(seed: u64) u64 {
    return roc_main(seed);
}

var heap: [65536]u8 align(16) = undefined;
var storage: std.heap.FixedBufferAllocator = .init(&heap);

fn alloc(len: usize, alignment: usize) callconv(.c) *anyopaque {
    return host_alloc.alloc(storage.allocator(), len, alignment) orelse @trap();
}

fn dealloc(ptr: *anyopaque, alignment: usize) callconv(.c) void {
    host_alloc.dealloc(storage.allocator(), ptr, alignment);
}

fn realloc(ptr: *anyopaque, len: usize, alignment: usize) callconv(.c) *anyopaque {
    return host_alloc.realloc(storage.allocator(), ptr, len, alignment) orelse @trap();
}

fn ignore(_: [*]const u8, _: usize) callconv(.c) void {}

fn crash(_: [*]const u8, _: usize) callconv(.c) void {
    @trap();
}

comptime {
    host_alloc.exportRuntimeFns(.{
        .alloc = &alloc,
        .dealloc = &dealloc,
        .realloc = &realloc,
        .dbg = &ignore,
        .expect_failed = &ignore,
        .crashed = &crash,
    });
}
