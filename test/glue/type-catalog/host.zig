const shim_io = @import("shim_io");
pub const std_options = shim_io.std_options_static_archive;
pub const std_options_elf_debug_info_search_paths = shim_io.elfDebugInfoSearchPaths;
pub const std_options_debug_io = shim_io.io();
pub const std_options_debug_threaded_io = null;
const backing = std.heap.c_allocator;
const host_alloc = @import("host_alloc");
const shim_symbols = @import("shim_symbols");
const std = @import("std");
const abi = @import("roc_platform_abi.zig");

extern fn write(fd: c_int, buf: [*]const u8, count: usize) callconv(.c) isize;

var failure_count: usize = 0;
var report: [512]u8 = @as([512]u8, @splat(0));
var report_len: usize = 0;
var alloc_count: usize = 0;
var dealloc_count: usize = 0;

/// An allocation's address and the alignment it was made with.
const LiveAllocation = struct { ptr: usize, alignment: usize };
/// Every live allocation. A deallocation must name one exactly: freeing
/// another address, or with another alignment, would corrupt the heap without
/// always crashing, so such a free is reported and not made.
var live_allocations: [256]LiveAllocation = undefined;
var live_count: usize = 0;

fn trackAllocation(ptr: *anyopaque, alignment: usize) void {
    if (live_count == live_allocations.len) {
        writeStderr("too many live allocations to track\n");
        std.process.abort();
    }
    live_allocations[live_count] = .{ .ptr = @intFromPtr(ptr), .alignment = alignment };
    live_count += 1;
}

/// Stop tracking the allocation at `ptr`, and say whether it is one with
/// `alignment` that may be freed. A bad free is recorded as a failure.
fn untrackAllocation(ptr: *anyopaque, alignment: usize) bool {
    for (live_allocations[0..live_count], 0..) |live, index| {
        if (live.ptr == @intFromPtr(ptr)) {
            if (live.alignment != alignment) {
                fail("freed with alignment {} an allocation made with {}", .{ alignment, live.alignment });
                return false;
            }
            live_allocations[index] = live_allocations[live_count - 1];
            live_count -= 1;
            return true;
        }
    }
    fail("freed an address that was never allocated", .{});
    return false;
}

fn fail(comptime fmt: []const u8, args: anytype) void {
    if (failure_count == 0) {
        const text = std.fmt.bufPrint(&report, "FAIL type-catalog ZigGlue: " ++ fmt, args) catch "FAIL type-catalog ZigGlue: report overflow";
        report_len = text.len;
    }
    failure_count += 1;
}

fn writeStderr(bytes: []const u8) void {
    if (bytes.len != 0) _ = write(2, bytes.ptr, bytes.len);
}

fn stderrPrint(comptime fmt: []const u8, args: anytype) void {
    var buffer: [512]u8 = undefined;
    const text = std.fmt.bufPrint(&buffer, fmt, args) catch "stderr format overflow\n";
    writeStderr(text);
}

/// `roc_alloc` and `roc_realloc` must not return to Roc without an
/// allocation, so an allocation failure ends the program.
fn allocationFailed() noreturn {
    writeStderr("allocation failed\n");
    std.process.abort();
}

fn allocRaw(length: usize, alignment: usize) *anyopaque {
    const ptr = host_alloc.alloc(backing, length, alignment) orelse allocationFailed();
    trackAllocation(ptr, alignment);
    alloc_count += 1;
    return ptr;
}

fn deallocRaw(ptr: ?*anyopaque, alignment: usize) void {
    const p = ptr orelse return;
    if (!untrackAllocation(p, alignment)) return;
    host_alloc.dealloc(backing, p, alignment);
    dealloc_count += 1;
}

fn reallocRaw(ptr: ?*anyopaque, length: usize, alignment: usize) *anyopaque {
    const old = ptr orelse return allocRaw(length, alignment);
    if (!untrackAllocation(old, alignment)) return allocRaw(length, alignment);
    const answer = host_alloc.realloc(backing, old, length, alignment) orelse allocationFailed();
    trackAllocation(answer, alignment);
    alloc_count += 1;
    dealloc_count += 1;
    return answer;
}

fn hostAlloc(_: *abi.RocHost, length: usize, alignment: usize) callconv(.c) *anyopaque {
    return allocRaw(length, alignment);
}

fn hostDealloc(_: *abi.RocHost, ptr: *anyopaque, alignment: usize) callconv(.c) void {
    deallocRaw(ptr, alignment);
}

fn hostRealloc(_: *abi.RocHost, ptr: *anyopaque, new_length: usize, alignment: usize) callconv(.c) *anyopaque {
    return reallocRaw(ptr, new_length, alignment);
}

fn hostDbg(_: *abi.RocHost, bytes: [*]const u8, len: usize) callconv(.c) void {
    writeStderr(bytes[0..len]);
    writeStderr("\n");
}

fn hostExpectFailed(_: *abi.RocHost, _: [*]const u8, _: usize) callconv(.c) void {
    fail("roc_expect_failed", .{});
}

fn hostCrashed(_: *abi.RocHost, _: [*]const u8, _: usize) callconv(.c) void {
    fail("roc_crashed", .{});
}

var roc_host = abi.RocHost{
    .env = @ptrCast(&failure_count),
    .roc_alloc = &hostAlloc,
    .roc_dealloc = &hostDealloc,
    .roc_realloc = &hostRealloc,
    .roc_dbg = &hostDbg,
    .roc_expect_failed = &hostExpectFailed,
    .roc_crashed = &hostCrashed,
};

fn roc_alloc(length: usize, alignment: usize) callconv(.c) *anyopaque {
    return allocRaw(length, alignment);
}

fn roc_dealloc(ptr: ?*anyopaque, alignment: usize) callconv(.c) void {
    deallocRaw(ptr, alignment);
}

fn roc_realloc(ptr: ?*anyopaque, new_length: usize, alignment: usize) callconv(.c) *anyopaque {
    return reallocRaw(ptr, new_length, alignment);
}

fn roc_dbg(bytes: [*]const u8, len: usize) callconv(.c) void {
    writeStderr(bytes[0..len]);
    writeStderr("\n");
}

fn roc_expect_failed(_: [*]const u8, _: usize) callconv(.c) void {
    fail("roc_expect_failed", .{});
}

fn roc_crashed(_: [*]const u8, _: usize) callconv(.c) void {
    fail("roc_crashed", .{});
}

export fn roc_catalog_roundtrip(arg0: abi.EmptyOrPairOrPayloadOrRecursive) callconv(.c) abi.EmptyOrPairOrPayloadOrRecursive {
    return arg0;
}

export fn roc_catalog_single_no_payload() callconv(.c) void {}

export fn roc_catalog_single_payload_roundtrip(arg0: abi.CatalogPayload) callconv(.c) abi.CatalogPayload {
    return arg0;
}

export fn roc_catalog_multi_payload_roundtrip(arg0: abi.Stepped) callconv(.c) abi.Stepped {
    if (arg0._0 != 21 or arg0._1.len() != 3) fail("multi-payload argument mismatch", .{});
    var result = arg0;
    result._0 += 1;
    return result;
}

fn expectStr(str: *const abi.RocStr, expected: []const u8, label: []const u8) void {
    if (!std.mem.eql(u8, str.asSlice(), expected)) {
        fail("{s} mismatch", .{label});
    }
}

fn runContract() void {
    const point = abi.roc_point();
    if (point.x != -17 or point.y != 42) fail("point mismatch", .{});

    const structural = abi.roc_structural();
    if (structural.count != 19) fail("structural count mismatch", .{});
    expectStr(&structural.name, "catalog", "structural name");
    if (structural.nested.byte != 7 or structural.nested.flag != true) {
        fail("structural nested mismatch", .{});
    }

    const result_a = abi.roc_result_a();
    if (result_a.tag != .Ok) fail("A.Result tag mismatch", .{});
    var a_payload = result_a.payload_ok();
    expectStr(&a_payload, "alpha", "A.Result payload");

    const result_b = abi.roc_result_b();
    if (result_b.tag != .Err) fail("B.Result tag mismatch", .{});
    const b_payload = result_b.payload_err();
    if (b_payload.code != 5) fail("B.Result code mismatch", .{});
    expectStr(&b_payload.message, "bravo", "B.Result message");

    const dec = abi.RocDec{ .num = 1_250_000_000_000_000_000 };
    if (abi.roc_dec(dec).num != dec.num) fail("Dec identity mismatch", .{});
    if (abi.roc_i128(-123456789) != -123456789) fail("I128 identity mismatch", .{});
    if (abi.roc_u128(123456789) != 123456789) fail("U128 identity mismatch", .{});

    // 128-bit values are 16-aligned: releasing the list and the box must free
    // the allocations Roc made, at the alignment Roc made them with.
    const deallocs_before_wide = dealloc_count;
    const wide_list = abi.roc_wide_list(-1);
    if (!std.mem.eql(i128, wide_list.items(), &.{ -1, 2, -3 })) fail("I128 list mismatch", .{});
    wide_list.decref(&roc_host);
    const wide_box = abi.roc_wide_box(-7);
    if (wide_box.* != -7) fail("I128 box mismatch", .{});
    abi.RocBoxSpineRelease(*i128, i128).release(wide_box, &roc_host);
    if (dealloc_count != deallocs_before_wide + 2) fail("I128 list and box were not freed", .{});
    const wide_record = abi.roc_wide_record();
    if (wide_record.byte != 7 or wide_record.wide != -5 or wide_record.count != 9) fail("wide record mismatch", .{});

    const stepped = abi.roc_multi_payload();
    if (stepped._0 != 22) fail("multi-payload first payload mismatch", .{});
    if (!std.mem.eql(u64, stepped._1.items(), &.{ 3, 5, 8 })) fail("multi-payload second payload mismatch", .{});

    const zero_sized: abi.CatalogZeroSizedWrapper = .{ .only = 6.5 };
    if (abi.roc_zero_sized_wrapper(zero_sized).only != 7.5) fail("zero-sized wrapper mismatch", .{});

    result_a.decref(&roc_host);
    result_b.decref(&roc_host);
    structural.decref(&roc_host);
    stepped.decref(&roc_host);
}

export fn main(argc: c_int, argv: [*][*:0]u8) callconv(.c) c_int {
    _ = .{ argc, argv };
    runContract();
    if (failure_count != 0) {
        const message = if (report_len == 0) "FAIL type-catalog ZigGlue: unknown failure" else report[0..report_len];
        stderrPrint("{s}\nalloc={} dealloc={}\n", .{ message, alloc_count, dealloc_count });
        return 1;
    }
    stderrPrint("PASS glue-runtime type-catalog ZigGlue native alloc={} dealloc={}\n", .{ alloc_count, dealloc_count });
    return 0;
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
