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
        const text = "FAIL layout-probe ZigGlue wasm32: " ++ message;
        @memcpy(report[0..text.len], text);
        report_len = text.len;
    }
    failure_count += 1;
}

fn finishPass() void {
    const message = "PASS glue-runtime layout-probe ZigGlue wasm32";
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

export fn roc_probe_roundtrip_vector_record(arg0: abi.ProbeVectorRecord) callconv(.c) abi.ProbeVectorRecord {
    return arg0;
}
export fn roc_probe_roundtrip_vector_quad(arg0: abi.ProbeVectorQuad) callconv(.c) abi.ProbeVectorQuad {
    return arg0;
}
export fn roc_probe_roundtrip_vector_hva(arg0: abi.ProbeVectorHva) callconv(.c) abi.ProbeVectorHva {
    return arg0;
}
export fn roc_probe_roundtrip_vector_wrapper(arg0: abi.ProbeVectorWrapper) callconv(.c) abi.ProbeVectorWrapper {
    return arg0;
}
export fn roc_probe_roundtrip_vector_tag(arg0: abi.ProbeVectorTag) callconv(.c) abi.ProbeVectorTag {
    return arg0;
}
export fn roc_probe_roundtrip_vector_tuple(arg0: abi.ProbeRoundtrip_vector_tupleArgs) callconv(.c) abi.__AnonStruct_fbe9eaebfd8c38fd {
    return .{ ._1 = arg0._1, ._2 = arg0._2, ._0 = arg0._0 };
}

export fn roc_probe_spill_vector_hva(
    arg0: abi.RocU8x16,
    arg1: abi.RocU8x16,
    arg2: abi.RocU8x16,
    arg3: abi.RocU8x16,
    arg4: abi.RocU8x16,
    arg5: abi.RocU8x16,
    arg6: abi.RocU8x16,
    arg7: abi.ProbeNestedVectorHva,
) callconv(.c) abi.ProbeNestedVectorHva {
    _ = .{ arg0, arg1, arg2, arg3, arg4, arg5, arg6 };
    return arg7;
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
    const i16x8: abi.RocI16x8 = @bitCast(bits);
    const u32x4: abi.RocU32x4 = @bitCast(bits);
    const i32x4: abi.RocI32x4 = @bitCast(bits);
    const i64x2: abi.RocI64x2 = @bitCast(bits);

    const wrapper: abi.ProbeVectorWrapper = .{ .only = u8x16 };
    if (!sameBytes(abi.roc_provide_vector_wrapper(wrapper), wrapper)) fail("provided vector wrapper mismatch");

    const record: abi.ProbeVectorRecord = .{ .bytes = u8x16, .words = i32x4, .before = 0x1020304050607080, .after = 0xa0b0c0d0 };
    if (!sameBytes(abi.roc_provide_vector_record(record), record)) fail("provided vector record mismatch");

    const quad: abi.ProbeVectorQuad = .{ .a = u8x16, .b = i16x8, .c = u32x4, .d = i64x2 };
    if (!sameBytes(abi.roc_provide_vector_quad(quad), quad)) fail("provided vector quad mismatch");

    const hva: abi.ProbeVectorHva = .{ .a = u8x16, .b = u8x16, .c = u8x16, .d = u8x16 };
    if (!sameBytes(abi.roc_provide_vector_hva(hva), hva)) fail("provided vector HVA mismatch");

    const tuple: abi.__AnonStruct_fbe9eaebfd8c38fd = .{ ._1 = u8x16, ._2 = i16x8, ._0 = 0x1020304050607080 };
    if (!sameBytes(abi.roc_provide_vector_tuple(tuple), tuple)) fail("provided vector tuple mismatch");

    const tag = abi.roc_make_vector_tag();
    const tag_back = abi.roc_provide_vector_tag(tag);
    // Compare the active fields; union and payload padding carry no value.
    if (tag_back.tag != .Pair) {
        fail("provided vector tag discriminant mismatch");
    } else {
        const payload = tag_back.payload_pair();
        if (payload._0 != 0x1020304050607080 or
            @as(u128, @bitCast(payload._1)) != 0x00112233445566778899aabbccddeeff)
        {
            fail("provided vector tag payload mismatch");
        }
    }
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
