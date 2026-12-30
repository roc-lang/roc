//! A wasm platform host that implements the platform's hosted function with an
//! import from the embedder. It defines every runtime symbol a Roc app needs,
//! so that import is the only one a linked module can hold, and only when the
//! module keeps code that calls the hosted function.

const std = @import("std");

const host_alloc = @import("host_alloc");
var heap: [1024 * 1024]u8 align(16) = undefined;
var allocator: std.heap.FixedBufferAllocator = .init(&heap);

fn hostAlloc(length: usize, alignment: usize) callconv(.c) *anyopaque {
    return host_alloc.alloc(allocator.allocator(), length, alignment) orelse @trap();
}

fn hostDealloc(ptr: *anyopaque, alignment: usize) callconv(.c) void {
    host_alloc.dealloc(allocator.allocator(), ptr, alignment);
}

fn hostRealloc(ptr: *anyopaque, new_length: usize, alignment: usize) callconv(.c) *anyopaque {
    return host_alloc.realloc(allocator.allocator(), ptr, new_length, alignment) orelse @trap();
}

comptime {
    host_alloc.exportRuntimeFns(.{
        .alloc = &hostAlloc,
        .dealloc = &hostDealloc,
        .realloc = &hostRealloc,
        .dbg = &hostDbg,
        .expect_failed = &hostExpectFailed,
        .crashed = &hostCrashed,
    });
}

fn hostDbg(_: [*]const u8, _: usize) callconv(.c) void {}

fn hostExpectFailed(_: [*]const u8, _: usize) callconv(.c) void {}

fn hostCrashed(_: [*]const u8, _: usize) callconv(.c) void {
    @trap();
}

extern "env" fn js_effect(x: u64) u64;

export fn roc_effect(x: u64) callconv(.c) u64 {
    return js_effect(x);
}

extern fn roc_fire(handler: u64, n: u64) callconv(.c) u64;

export fn fire(handler: u64, n: u64) callconv(.c) u64 {
    return roc_fire(handler, n);
}
