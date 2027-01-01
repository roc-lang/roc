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
        const text = "FAIL scalar-layout-probe ZigGlue wasm32: " ++ message;
        @memcpy(report[0..text.len], text);
        report_len = text.len;
    }
    failure_count += 1;
}

fn finishPass() void {
    const message = "PASS glue-runtime scalar-layout-probe ZigGlue wasm32";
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

export fn roc_probe_roundtrip(arg0: abi.ProbeLayoutProbe) callconv(.c) abi.ProbeLayoutProbe {
    return arg0;
}

export fn roc_probe_roundtrip_zero_sized_wrapper(arg0: abi.ProbeZeroSizedWrapper) callconv(.c) abi.ProbeZeroSizedWrapper {
    return .{ .only = arg0.only + 1.0 };
}

export fn roc_probe_spill_float_hfa(
    arg0: f64,
    arg1: f64,
    arg2: f64,
    arg3: f64,
    arg4: f64,
    arg5: f64,
    arg6: f64,
    arg7: abi.ProbeNestedFloatHfa,
) callconv(.c) abi.ProbeNestedFloatHfa {
    _ = .{ arg0, arg1, arg2, arg3, arg4, arg5, arg6 };
    return arg7;
}

export fn roc_probe_spill_integer_pair(
    arg0: i64,
    arg1: i64,
    arg2: i64,
    arg3: i64,
    arg4: i64,
    arg5: i64,
    arg6: i64,
    arg7: abi.ProbeIntegerPair,
) callconv(.c) abi.ProbeIntegerPair {
    _ = .{ arg0, arg1, arg2, arg3, arg4, arg5, arg6 };
    return arg7;
}

export fn roc_probe_align_i128(_: i64, value: i128) callconv(.c) i128 {
    return value;
}

export fn roc_probe_spill_i128(arg0: i64, arg1: i64, arg2: i64, arg3: i64, arg4: i64, value: i128) callconv(.c) i128 {
    _ = .{ arg0, arg1, arg2, arg3, arg4 };
    return value;
}

export fn roc_probe_compact_stack(
    arg0: i64,
    arg1: i64,
    arg2: i64,
    arg3: i64,
    arg4: i64,
    arg5: i64,
    arg6: i64,
    arg7: i64,
    tiny: u8,
    short: u16,
    word: u32,
) callconv(.c) u64 {
    _ = .{ arg0, arg1, arg2, arg3, arg4, arg5, arg6, arg7 };
    return @as(u64, tiny) + short + word;
}

fn sameBytes(lhs: anytype, rhs: @TypeOf(lhs)) bool {
    const lhs_bytes: [*]const u8 = @ptrCast(&lhs);
    const rhs_bytes: [*]const u8 = @ptrCast(&rhs);
    for (0..@sizeOf(@TypeOf(lhs))) |i| if (lhs_bytes[i] != rhs_bytes[i]) return false;
    return true;
}

fn checkProvidedAbi() void {
    const zero_sized: abi.ProbeZeroSizedWrapper = .{ .only = 6.5 };
    if (abi.roc_provide_zero_sized_wrapper(zero_sized).only != 7.5) fail("provided zero-sized wrapper mismatch");

    const nested_hfa: abi.ProbeNestedFloatHfa = .{ .wrapped = 12.5, .raw = -7.25 };
    const nested_hfa_back = abi.roc_provide_spill_float_hfa(0.5, 1.5, 2.5, 3.5, 4.5, 5.5, 6.5, nested_hfa);
    if (!sameBytes(nested_hfa_back, nested_hfa)) fail("provided spilled HFA mismatch");

    const pair: abi.ProbeIntegerPair = .{ .first = -0x102030405060708, .second = 0x8877665544332211 };
    const pair_back = abi.roc_provide_spill_integer_pair(1, 2, 3, 4, 5, 6, 7, pair);
    if (!sameBytes(pair_back, pair)) fail("provided spilled integer pair mismatch");

    const wide_i128: i128 = 0x00112233445566778899aabbccddeeff;
    if (abi.roc_provide_align_i128(9, wide_i128) != wide_i128) fail("provided aligned i128 mismatch");
    if (abi.roc_provide_spill_i128(1, 2, 3, 4, 5, wide_i128) != wide_i128) fail("provided spilled i128 mismatch");
    const compact = abi.roc_provide_compact_stack(1, 2, 3, 4, 5, 6, 7, 8, 0x12, 0x3456, 0x789abcde);
    if (compact != 0x12 + 0x3456 + 0x789abcde) fail("provided compact stack mismatch");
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
