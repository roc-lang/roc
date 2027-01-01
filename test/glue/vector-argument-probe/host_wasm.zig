const backing = std.heap.wasm_allocator;
const std = @import("std");
const host_alloc = @import("host_alloc");
const shim_symbols = @import("shim_symbols");
const abi = @import("roc_platform_abi.zig");

var failure_count: usize = 0;
var report: [512]u8 = @as([512]u8, @splat(0));
var report_len: usize = 0;
var alloc_count: usize = 0;
var dealloc_count: usize = 0;

fn fail(comptime message: []const u8) void {
    if (failure_count == 0) {
        const text = "FAIL vector-argument-probe ZigGlue wasm32: " ++ message;
        @memcpy(report[0..text.len], text);
        report_len = text.len;
    }
    failure_count += 1;
}

fn finishPass() void {
    const message = "PASS glue-runtime vector-argument-probe ZigGlue wasm32";
    @memcpy(report[0..message.len], message);
    report_len = message.len;
}

/// `roc_alloc` and `roc_realloc` must not return to Roc without an
/// allocation, so an allocation failure traps.
fn allocationFailed() noreturn {
    @trap();
}

fn allocRaw(length: usize, alignment: usize) *anyopaque {
    if (alignment == 0 or (alignment & (alignment - 1)) != 0) {
        fail("invalid allocation alignment");
        allocationFailed();
    }
    const ptr = host_alloc.alloc(backing, length, alignment) orelse allocationFailed();
    alloc_count += 1;
    return ptr;
}

fn deallocRaw(ptr: ?*anyopaque, alignment: usize) void {
    const p = ptr orelse return;
    host_alloc.dealloc(backing, p, alignment);
    dealloc_count += 1;
}

fn reallocRaw(ptr: ?*anyopaque, length: usize, alignment: usize) *anyopaque {
    const old = ptr orelse return allocRaw(length, alignment);
    const answer = host_alloc.realloc(backing, old, length, alignment) orelse allocationFailed();
    alloc_count += 1;
    dealloc_count += 1;
    return answer;
}

fn roc_alloc(length: usize, alignment: usize) callconv(.c) *anyopaque {
    return allocRaw(length, alignment);
}
fn roc_dealloc(ptr: ?*anyopaque, alignment: usize) callconv(.c) void {
    deallocRaw(ptr, alignment);
}
fn roc_realloc(ptr: ?*anyopaque, new_length: usize, alignment: usize) callconv(.c) *anyopaque {
    return reallocRaw(ptr, new_length, alignment);
}
fn roc_dbg(_: [*]const u8, _: usize) callconv(.c) void {}
fn roc_expect_failed(_: [*]const u8, _: usize) callconv(.c) void {
    fail("roc_expect_failed");
}
fn roc_crashed(_: [*]const u8, _: usize) callconv(.c) void {
    fail("roc_crashed");
}

export fn roc_probe_roundtrip_u8x16(arg0: abi.RocU8x16) callconv(.c) abi.RocU8x16 {
    return arg0;
}
export fn roc_probe_roundtrip_i8x16(arg0: abi.RocI8x16) callconv(.c) abi.RocI8x16 {
    return arg0;
}
export fn roc_probe_roundtrip_u16x8(arg0: abi.RocU16x8) callconv(.c) abi.RocU16x8 {
    return arg0;
}
export fn roc_probe_roundtrip_i16x8(arg0: abi.RocI16x8) callconv(.c) abi.RocI16x8 {
    return arg0;
}
export fn roc_probe_roundtrip_u32x4(arg0: abi.RocU32x4) callconv(.c) abi.RocU32x4 {
    return arg0;
}
export fn roc_probe_roundtrip_i32x4(arg0: abi.RocI32x4) callconv(.c) abi.RocI32x4 {
    return arg0;
}
export fn roc_probe_roundtrip_u64x2(arg0: abi.RocU64x2) callconv(.c) abi.RocU64x2 {
    return arg0;
}
export fn roc_probe_roundtrip_i64x2(arg0: abi.RocI64x2) callconv(.c) abi.RocI64x2 {
    return arg0;
}

export fn roc_probe_exhaust_registers(
    arg0: i64,
    arg1: i64,
    arg2: i64,
    arg3: i64,
    arg4: i64,
    arg5: i64,
    arg6: f64,
    arg7: f64,
    arg8: f64,
    arg9: f64,
    arg10: f64,
    arg11: f64,
    arg12: f64,
    arg13: f64,
    arg14: abi.RocU8x16,
) callconv(.c) abi.RocU8x16 {
    _ = .{ arg0, arg1, arg2, arg3, arg4, arg5, arg6, arg7, arg8, arg9, arg10, arg11, arg12, arg13 };
    return arg14;
}

fn sameBytes(lhs: anytype, rhs: @TypeOf(lhs)) bool {
    const lhs_bytes: [*]const u8 = @ptrCast(&lhs);
    const rhs_bytes: [*]const u8 = @ptrCast(&rhs);
    for (0..@sizeOf(@TypeOf(lhs))) |i| if (lhs_bytes[i] != rhs_bytes[i]) return false;
    return true;
}

fn checkProvidedAbi() void {
    const bits: u128 = 0x0ffeedfccbbaa9988776655443322110;
    const u8x16: abi.RocU8x16 = @bitCast(bits);
    const i8x16: abi.RocI8x16 = @bitCast(bits);
    const u16x8: abi.RocU16x8 = @bitCast(bits);
    const i16x8: abi.RocI16x8 = @bitCast(bits);
    const u32x4: abi.RocU32x4 = @bitCast(bits);
    const i32x4: abi.RocI32x4 = @bitCast(bits);
    const u64x2: abi.RocU64x2 = @bitCast(bits);
    const i64x2: abi.RocI64x2 = @bitCast(bits);

    if (!sameBytes(abi.roc_provide_u8x16(u8x16), u8x16)) fail("provided U8x16 mismatch");
    if (!sameBytes(abi.roc_provide_i8x16(i8x16), i8x16)) fail("provided I8x16 mismatch");
    if (!sameBytes(abi.roc_provide_u16x8(u16x8), u16x8)) fail("provided U16x8 mismatch");
    if (!sameBytes(abi.roc_provide_i16x8(i16x8), i16x8)) fail("provided I16x8 mismatch");
    if (!sameBytes(abi.roc_provide_u32x4(u32x4), u32x4)) fail("provided U32x4 mismatch");
    if (!sameBytes(abi.roc_provide_i32x4(i32x4), i32x4)) fail("provided I32x4 mismatch");
    if (!sameBytes(abi.roc_provide_u64x2(u64x2), u64x2)) fail("provided U64x2 mismatch");
    if (!sameBytes(abi.roc_provide_i64x2(i64x2), i64x2)) fail("provided I64x2 mismatch");

    const exhausted = abi.roc_provide_exhaust_registers(1, 2, 3, 4, 5, 6, 0.5, 1.5, 2.5, 3.5, 4.5, 5.5, 6.5, 7.5, u8x16);
    if (!sameBytes(exhausted, u8x16)) fail("provided exhausted-register vector mismatch");
}

export fn wasm_main() [*]const u8 {
    failure_count = 0;
    report_len = 0;
    abi.roc_main();
    checkProvidedAbi();
    if (failure_count == 0) finishPass();
    return &report;
}

export fn wasm_result_len() usize {
    return report_len;
}

export fn wasm_alloc_count() usize {
    return alloc_count;
}

export fn wasm_dealloc_count() usize {
    return dealloc_count;
}

comptime {
    shim_symbols.exportRuntimeFns(.{
        .alloc = &roc_alloc,
        .dealloc = &roc_dealloc,
        .realloc = &roc_realloc,
        .dbg = &roc_dbg,
        .expect_failed = &roc_expect_failed,
        .crashed = &roc_crashed,
    }, .default);
}
