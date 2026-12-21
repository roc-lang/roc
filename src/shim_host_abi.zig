//! Shared symbol-ABI bridge used by shim archives.
//!
//! The generated platform shim defines the hosted dispatch table. Each concrete
//! shim root exports `roc_shim_get_ops` and delegates here to build the RocOps
//! value over host-provided runtime symbols.

const std = @import("std");
const builtin = @import("builtin");
const builtins = @import("builtins");
const roc_args = @import("roc_args");

const Allocator = std.mem.Allocator;
const RocOps = builtins.host_abi.RocOps;
const RocList = builtins.list.RocList;
const RocStr = builtins.str.RocStr;

const extern_host = builtins.host_abi.extern_host;
const shim_symbols = builtins.shim_symbols;

/// The shims' panic handler. Freestanding Linux has no TLS startup, including
/// the TLS used by Zig's default panic handler. Its fatal errors use the
/// existing host crash ABI.
pub const panic = std.debug.FullPanic(if (builtin.os.tag == .linux and !builtin.link_libc)
    panicThroughHost
else
    std.debug.defaultPanic);

fn panicThroughHost(message: []const u8, _: ?usize) noreturn {
    extern_host.roc_crashed(message.ptr, message.len);
    @trap();
}

/// Hosted dispatch table defined by the generated platform shim module, in
/// hosted-section order.
const roc_shim_hosted_fns: *const [*]const builtins.host_abi.HostedFn =
    @extern(*const [*]const builtins.host_abi.HostedFn, .{ .name = shim_symbols.roc_shim_hosted_fns });
const roc_shim_hosted_count: *const usize =
    @extern(*const usize, .{ .name = shim_symbols.roc_shim_hosted_count });
/// The hosted symbols' names, parallel to the dispatch table, null where the
/// program references no hosted function at that index.
const roc_shim_hosted_names: [*]const ?[*:0]const u8 =
    @extern([*]const ?[*:0]const u8, .{ .name = shim_symbols.roc_shim_hosted_names });

/// The C-ABI entries of the object-cache objects linked into this
/// executable, and their names, defined by the generated platform shim.
const roc_shim_package_fns: [*]const *const anyopaque =
    @extern([*]const *const anyopaque, .{ .name = shim_symbols.roc_shim_package_fns });
const roc_shim_package_names: [*]const [*:0]const u8 =
    @extern([*]const [*:0]const u8, .{ .name = shim_symbols.roc_shim_package_names });
const roc_shim_package_count: *const usize =
    @extern(*const usize, .{ .name = shim_symbols.roc_shim_package_count });

/// The linked object-cache entries, parallel to `packageNames`.
pub fn packageFns() []const *const anyopaque {
    return roc_shim_package_fns[0..roc_shim_package_count.*];
}

/// The names of `packageFns`.
pub fn packageNames() []const [*:0]const u8 {
    return roc_shim_package_names[0..roc_shim_package_count.*];
}

/// The hosted dispatch table, in hosted-section order.
pub fn hostedFns() []const builtins.host_abi.HostedFn {
    return roc_shim_hosted_fns.*[0..roc_shim_hosted_count.*];
}

/// The hosted symbol names, parallel to `hostedFns`.
pub fn hostedNames() []const ?[*:0]const u8 {
    return roc_shim_hosted_names[0..roc_shim_hosted_count.*];
}

fn shimAlloc(_: *RocOps, length: usize, alignment: usize) callconv(.c) *anyopaque {
    return extern_host.roc_alloc(length, alignment);
}

fn shimDealloc(_: *RocOps, ptr: *anyopaque, alignment: usize) callconv(.c) void {
    extern_host.roc_dealloc(ptr, alignment);
}

fn shimRealloc(_: *RocOps, ptr: *anyopaque, new_length: usize, alignment: usize) callconv(.c) *anyopaque {
    return extern_host.roc_realloc(ptr, new_length, alignment);
}

fn shimDbg(_: *RocOps, bytes: [*]const u8, len: usize) callconv(.c) void {
    extern_host.roc_dbg(bytes, len);
}

var inline_expect_failed = false;

/// Report a failed inline `expect` to the host and remember it for the
/// default run's exit status. Compiled images reach `roc_expect_failed`
/// through this forwarder so the shim observes every failure.
pub fn recordExpectFailed(bytes: [*]const u8, len: usize) callconv(.c) void {
    inline_expect_failed = true;
    extern_host.roc_expect_failed(bytes, len);
}

fn shimExpectFailed(_: *RocOps, bytes: [*]const u8, len: usize) callconv(.c) void {
    recordExpectFailed(bytes, len);
}

fn shimCrashed(_: *RocOps, bytes: [*]const u8, len: usize) callconv(.c) void {
    extern_host.roc_crashed(bytes, len);
    @trap();
}

var shim_ops: RocOps = undefined;
var shim_ops_initialized = false;

/// Return the process-global RocOps value backed by host runtime symbols.
pub fn getOps() *RocOps {
    if (!shim_ops_initialized) {
        shim_ops = .{
            .env = @ptrCast(&shim_ops),
            .roc_alloc = shimAlloc,
            .roc_dealloc = shimDealloc,
            .roc_realloc = shimRealloc,
            .roc_dbg = shimDbg,
            .roc_expect_failed = shimExpectFailed,
            .roc_crashed = shimCrashed,
            .hosted_fns = .{
                .count = @intCast(roc_shim_hosted_count.*),
                .fns = @constCast(roc_shim_hosted_fns.*),
            },
        };
        shim_ops_initialized = true;
    }
    return &shim_ops;
}

/// Send what Roc code reports through the process-global RocOps to
/// `diagnostics` instead of the host's runtime symbols.
pub fn redirectDiagnostics(diagnostics: builtins.in_process_host.SymbolDiagnostics) void {
    const ops = getOps();
    ops.roc_dbg = diagnostics.dbg;
    ops.roc_expect_failed = diagnostics.expect_failed;
    ops.roc_crashed = diagnostics.crashed;
}

/// Return the RocOps value as an opaque pointer for the C ABI export.
pub fn getOpsOpaque() *anyopaque {
    return @ptrCast(getOps());
}

/// Clear the default-run inline expect status before entering Roc code.
pub fn resetInlineExpectFailed() void {
    inline_expect_failed = false;
}

/// Return and clear whether the current default-run invocation failed an inline
/// expect through this shim's RocOps.
pub fn takeInlineExpectFailed() bool {
    const failed = inline_expect_failed;
    inline_expect_failed = false;
    return failed;
}

/// Build the default platform's `List(Str)` CLI argument value.
pub fn buildDefaultRunCliArgs(app_args: []const [*:0]const u8, gpa: Allocator) Allocator.Error!RocList {
    if (app_args.len == 0) return RocList.empty();

    const ops = getOps();
    const roc_strs = try gpa.alloc(RocStr, app_args.len);
    defer gpa.free(roc_strs);

    for (app_args, 0..) |arg_z, index| {
        const arg = std.mem.span(arg_z);
        const sanitized = try sanitizeUtf8(arg, gpa);
        defer if (sanitized.ptr != arg.ptr) gpa.free(sanitized);
        roc_strs[index] = RocStr.fromSlice(sanitized, ops);
    }

    return RocList.fromSlice(RocStr, roc_strs, true, ops);
}

fn sanitizeUtf8(input: []const u8, gpa: Allocator) Allocator.Error![]const u8 {
    return roc_args.sanitizeUtf8(input, gpa);
}
