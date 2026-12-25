const shim_io = @import("shim_io");
pub const std_options = shim_io.std_options_static_archive;
pub const std_options_elf_debug_info_search_paths = shim_io.elfDebugInfoSearchPaths;
pub const std_options_debug_io = shim_io.io();
pub const std_options_debug_threaded_io = null;
const backing = std.heap.c_allocator;
const host_alloc = @import("host_alloc");
const shim_symbols = @import("shim_symbols");
const std = @import("std");
const builtin = @import("builtin");
const abi = @import("roc_platform_abi.zig");

extern fn write(fd: c_int, buf: [*]const u8, count: usize) callconv(.c) isize;
extern fn _write(fd: c_int, buf: [*]const u8, count: c_uint) callconv(.c) c_int;

var failure_count: usize = 0;
var report: [512]u8 = @as([512]u8, @splat(0));
var report_len: usize = 0;
var alloc_count: usize = 0;
var dealloc_count: usize = 0;

fn fail(comptime fmt: []const u8, args: anytype) void {
    if (failure_count == 0) {
        const text = std.fmt.bufPrint(&report, "FAIL dec-alignment-probe ZigGlue: " ++ fmt, args) catch "FAIL dec-alignment-probe ZigGlue: report overflow";
        report_len = text.len;
    }
    failure_count += 1;
}

fn writeStderr(bytes: []const u8) void {
    if (bytes.len == 0) return;
    if (comptime builtin.os.tag == .windows) {
        _ = _write(2, bytes.ptr, @intCast(bytes.len));
    } else {
        _ = write(2, bytes.ptr, bytes.len);
    }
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

fn roc_dbg(bytes: [*]const u8, len: usize) callconv(.c) void {
    writeStderr(bytes[0..len]);
    writeStderr("\n");
}

fn roc_expect_failed(_: [*]const u8, _: usize) callconv(.c) void {
    fail("roc_expect_failed", .{});
}

fn roc_crashed(bytes: [*]const u8, len: usize) callconv(.c) void {
    writeStderr(bytes[0..len]);
    writeStderr("\n");
    std.process.exit(1);
}

export fn roc_probe_spill_dec(arg0: i64, arg1: i64, arg2: i64, arg3: i64, arg4: i64, value: abi.RocDec) callconv(.c) abi.RocDec {
    _ = .{ arg0, arg1, arg2, arg3, arg4 };
    return value;
}

fn checkProvidedAbi() void {
    const wide_dec: abi.RocDec = .{ .num = 0x0123456789abcdeffedcba9876543210 };
    if (abi.roc_provide_spill_dec(1, 2, 3, 4, 5, wide_dec).num != wide_dec.num) fail("provided spilled Dec mismatch", .{});
}

fn runContract() c_int {
    abi.roc_main();
    checkProvidedAbi();
    if (failure_count != 0) {
        const message = if (report_len == 0) "FAIL dec-alignment-probe ZigGlue: unknown failure" else report[0..report_len];
        writeStderr(message);
        writeStderr("\n");
        return 1;
    }
    stderrPrint("PASS glue-runtime dec-alignment-probe ZigGlue native alloc={} dealloc={}\n", .{ alloc_count, dealloc_count });
    return 0;
}

export fn main(argc: c_int, argv: [*][*:0]u8) callconv(.c) c_int {
    _ = .{ argc, argv };
    return runContract();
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
