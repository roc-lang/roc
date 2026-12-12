//! Echo platform module for headerless Roc app modules.
//!
//! Provides the echo! hosted function and utilities for building CLI arguments
//! as Roc types. This module exists as a separate build module to break the
//! dependency cycle: main.zig → builtins → host_abi → @import("root") → main.zig.

const std = @import("std");
const builtin = @import("builtin");
const builtins = @import("builtins");
const roc_args = @import("roc_args");

/// Shared MinGW runtime inventory and default-platform link inputs.
pub const mingw_runtime = @import("mingw_runtime.zig");
pub const msvc_runtime = @import("msvc_runtime.zig");

const is_wasm = builtin.target.cpu.arch == .wasm32;

pub const host_abi = builtins.host_abi;
pub const RocStr = builtins.str.RocStr;
pub const RocList = builtins.list.RocList;

/// Embedded source for the echo platform's Echo.roc module (hosted line! function).
pub const echo_module_source = @embedFile("platform/Echo.roc");

/// The default platform of every native command: `roc check`, `roc run`, and
/// `roc build` read this one header, so a program's checked modules and
/// compile-time values are the same for all of them. A process entrypoint
/// outside Roc (a default-platform runtime, a C runtime, or the `roc run`
/// host) passes the arguments here and exits with the status this returns.
pub const platform_main_source =
    \\platform ""
    \\    requires {} { main! : List(Str) => Try(_, [Exit(I8), ..]) }
    \\    exposes [Echo]
    \\    packages {}
++ "\n    provides { \"" ++ builtins.shim_symbols.roc_default_start_main ++ "\": main_for_host! }" ++
    "\n    hosted { \"" ++ builtins.shim_symbols.roc_default_echo_line ++ "\": Echo.line! }\n" ++
    \\    targets: {
    \\        inputs_dir: "targets/",
    \\        x64musl: { inputs: [app] },
    \\        arm64musl: { inputs: [app] },
    \\        x64glibc: { inputs: [app] },
    \\        arm64glibc: { inputs: [app] },
    \\        x64v1musl: { inputs: [app] },
    \\        arm64v1musl: { inputs: [app] },
    \\        x64v1glibc: { inputs: [app] },
    \\        arm64v1glibc: { inputs: [app] },
    \\        x64freebsd: { inputs: [app] },
    \\        x64netbsd: { inputs: [app] },
    \\        x64v1freebsd: { inputs: [app] },
    \\        x64v1netbsd: { inputs: [app] },
    \\        x64mac: { inputs: [app] },
    \\        arm64mac: { inputs: [app] },
++ "\n        x64win: { inputs: " ++ msvc_runtime.executable_inputs ++ " }," ++ "\n        x64mingw: { inputs: " ++ mingw_runtime.executable_inputs ++ " },\n" ++
    "        arm64win: { inputs: " ++ msvc_runtime.executable_inputs ++ " }," ++ "\n        arm64mingw: { inputs: " ++ mingw_runtime.executable_inputs ++ " },\n" ++
    \\        x64openbsd: { inputs: [app] },
    \\        x64v1mac: { inputs: [app] },
++ "\n        x64v1win: { inputs: " ++ msvc_runtime.executable_inputs ++ " }," ++ "\n        x64v1mingw: { inputs: " ++ mingw_runtime.executable_inputs ++ " },\n" ++
    "        arm64v1win: { inputs: " ++ msvc_runtime.executable_inputs ++ " }," ++ "\n        arm64v1mingw: { inputs: " ++ mingw_runtime.executable_inputs ++ " },\n" ++
    \\        x64v1openbsd: { inputs: [app] },
    \\    }
    \\
    \\import Echo
    \\
    \\main_for_host! : List(Str) => I32
    \\main_for_host! = |args|
    \\    match main!(args) {
    \\        Ok(_) => 0
    \\        Err(Exit(code)) => I8.to_i32(code)
    \\        Err(other) => {
    \\            Echo.line!("Program exited with error: ${Str.inspect(other)}\n")
    \\            1
    \\        }
    \\    }
    \\
;

/// Build-only default platform for hostless wasm output. Without a platform
/// host object there is no process entrypoint or stdout, so wasm default apps
/// compile to an archive that a host can link and satisfy.
pub const build_wasm_archive_platform_main_source =
    \\platform ""
    \\    requires {} { main! : List(Str) => Try(_, [Exit(I8), ..]) }
    \\    exposes [Echo]
    \\    packages {}
    \\    provides { "main": main_for_host! }
++ "\n    hosted { \"" ++ builtins.shim_symbols.roc_default_echo_line ++ "\": Echo.line! }\n" ++
    \\    targets: {
    \\        inputs_dir: "targets/",
    \\        wasm32: { inputs: [app], output: Archive },
    \\        wasm32v1: { inputs: [app], output: Archive },
    \\    }
    \\
    \\import Echo
    \\
    \\main_for_host! : {} => I32
    \\main_for_host! = |_args|
    \\    match main!([]) {
    \\        Ok(_) => 0
    \\        Err(Exit(code)) => I8.to_i32(code)
    \\        Err(_) => 1
    \\    }
    \\
;

/// Echo platform environment, passed as RocOps.env.
/// On WASM the std_io field is unused (undefined); on native it holds the
/// std.Io obtained from the process init or the global single-threaded I/O.
pub const EchoEnv = struct {
    std_io: std.Io,
    /// Set to true the first time roc_expect_failed is invoked. Allows the
    /// host to exit with a non-zero status after running the program.
    inline_expect_failed: bool = false,
};

/// The RocOps the echo platform's hosted functions use for refcounting and
/// reaching the EchoEnv. Hosted functions have natural C ABIs with no ops
/// parameter, so the runner stores its RocOps here before running any Roc code.
pub var g_roc_ops: ?*host_abi.RocOps = null;

/// Echo host function: reads a RocStr arg and writes it unchanged to stdout.
/// Ownership of `roc_str` transfers to this host function—the RC insertion
/// pass emits zero RC ops for hosted-call args (see test in `src/lir/arc.zig`
/// "RC hosted call transfers unused refcounted arg to host", and the test
/// platform host in `test/fx/platform/host.zig` which decrefs every RocStr
/// arg). Without this decref every `echo!` call leaks one heap RocStr.
pub fn echoHostedFn(str: RocStr) callconv(.c) void {
    const ops = g_roc_ops.?;
    var owned = str;
    defer owned.decref(ops);

    const message = owned.asSlice();

    if (comptime is_wasm) {
        const js = struct {
            extern "env" fn js_echo(ptr: [*]const u8, len: usize) void;
        };
        js.js_echo(message.ptr, message.len);
    } else {
        const env: *EchoEnv = @ptrCast(@alignCast(ops.env));
        const stdout_file: std.Io.File = .stdout();
        stdout_file.writeStreamingAll(env.std_io, message) catch |err| handleStdoutError(err);
    }
    // Returns {} (ZST)—no bytes to write to ret_bytes
}

/// wasm uniform-ABI entry for `Echo.line!`. On wasm32 the interpreter cannot
/// synthesize a dynamic-signature C call (see `host_trampoline.available`), so
/// it invokes hosted functions through a uniform `(args_buf, ret_buf)` ABI. The
/// interpreter packs `line!`'s single `Str` argument at offset 0 of `args` and
/// expects no return value, so this reads the RocStr back out and forwards to
/// `echoHostedFn`, which owns and decrefs it exactly as on native.
pub fn echoHostedFnWasm(args: [*]u8, _: [*]u8) callconv(.c) void {
    const str: *const RocStr = @ptrCast(@alignCast(args));
    echoHostedFn(str.*);
}

/// The hosted function pointer the echo platform registers for `Echo.line!`,
/// selected for the current target's hosted-call ABI: the natural-C-ABI
/// `echoHostedFn` on architectures with a register-image trampoline, or the
/// uniform-ABI `echoHostedFnWasm` shim where one is unavailable (wasm).
pub fn echoLineHostedFn() host_abi.HostedFn {
    return if (comptime is_wasm)
        host_abi.hostedFn(&echoHostedFnWasm)
    else
        host_abi.hostedFn(&echoHostedFn);
}

/// Handle stdout write errors: exit cleanly on broken pipe (standard
/// Unix behavior), crash on other errors.
fn handleStdoutError(err: std.Io.File.Writer.Error) noreturn {
    if (comptime is_wasm) {
        @trap();
    } else {
        switch (err) {
            error.BrokenPipe => std.process.exit(0),
            error.AccessDenied,
            error.Canceled,
            error.DeviceBusy,
            error.DiskQuota,
            error.FileBusy,
            error.FileTooBig,
            error.InputOutput,
            error.LockViolation,
            error.NoDevice,
            error.NoSpaceLeft,
            error.NotOpenForWriting,
            error.PermissionDenied,
            error.SystemResources,
            error.Unexpected,
            error.WouldBlock,
            => {
                std.debug.print("echo!: stdout write failed: {}\n", .{err});
                std.process.exit(1);
            },
        }
    }
}

/// Create a minimal RocOps struct for default_app execution.
pub fn makeDefaultRocOps(env: *EchoEnv, hosted_fns: []host_abi.HostedFn) host_abi.RocOps {
    const fns = struct {
        const alloc = if (is_wasm) std.heap.wasm_allocator else std.heap.smp_allocator;

        /// Each block starts with a prefix that ends in the payload's length,
        /// so realloc and dealloc can recover the block's size. The prefix is
        /// a whole multiple of the alignment, so the payload after it keeps
        /// the block's alignment.
        fn prefixLen(alignment: usize) usize {
            return @max(alignment, @sizeOf(usize));
        }

        fn blockAlignment(alignment: usize) std.mem.Alignment {
            return std.mem.Alignment.fromByteUnits(prefixLen(alignment));
        }

        fn lengthSlot(payload: [*]u8) *usize {
            return @ptrCast(@alignCast(payload - @sizeOf(usize)));
        }

        fn outOfMemory(comptime context: []const u8) noreturn {
            if (comptime is_wasm) @trap() else {
                std.debug.print(context ++ " failed: OOM\n", .{});
                std.process.exit(1);
            }
        }

        /// Allocate a block for a payload of `length` bytes, recording `length`
        /// in its prefix.
        fn allocBlock(length: usize, alignment: usize, comptime context: []const u8) [*]u8 {
            const prefix = prefixLen(alignment);
            // `length` is Roc-controlled and can be anywhere up to `maxInt(usize)`.
            const total = std.math.add(usize, prefix, length) catch outOfMemory(context);
            const raw = alloc.rawAlloc(total, blockAlignment(alignment), @returnAddress()) orelse outOfMemory(context);
            const payload = raw + prefix;
            lengthSlot(payload).* = length;
            return payload;
        }

        fn freeBlock(payload: [*]u8, alignment: usize) void {
            const prefix = prefixLen(alignment);
            const length = lengthSlot(payload).*;
            alloc.rawFree((payload - prefix)[0 .. prefix + length], blockAlignment(alignment), @returnAddress());
        }

        fn rocAlloc(_: *host_abi.RocOps, length: usize, alignment: usize) callconv(.c) *anyopaque {
            return @ptrCast(allocBlock(length, alignment, "roc_alloc"));
        }

        fn rocDealloc(_: *host_abi.RocOps, ptr: *anyopaque, alignment: usize) callconv(.c) void {
            freeBlock(@ptrCast(ptr), alignment);
        }

        fn rocRealloc(_: *host_abi.RocOps, ptr: *anyopaque, new_length: usize, alignment: usize) callconv(.c) *anyopaque {
            const old_payload: [*]u8 = @ptrCast(ptr);
            const old_length = lengthSlot(old_payload).*;
            const new_payload = allocBlock(new_length, alignment, "roc_realloc");
            const copy_len = @min(old_length, new_length);
            @memcpy(new_payload[0..copy_len], old_payload[0..copy_len]);
            freeBlock(old_payload, alignment);
            return @ptrCast(new_payload);
        }

        fn rocDbg(ops: *host_abi.RocOps, bytes: [*]const u8, len: usize) callconv(.c) void {
            if (comptime is_wasm) {
                // No-op on wasm—no stderr available
            } else {
                const echo_env: *EchoEnv = @ptrCast(@alignCast(ops.env));
                const msg = bytes[0..len];
                const stderr_file: std.Io.File = .stderr();
                stderr_file.writeStreamingAll(echo_env.std_io, "[dbg] ") catch {};
                stderr_file.writeStreamingAll(echo_env.std_io, msg) catch {};
                stderr_file.writeStreamingAll(echo_env.std_io, "\n") catch {};
            }
        }
        fn rocExpectFailed(ops: *host_abi.RocOps, bytes: [*]const u8, len: usize) callconv(.c) void {
            const echo_env_for_flag: *EchoEnv = @ptrCast(@alignCast(ops.env));
            echo_env_for_flag.inline_expect_failed = true;
            if (comptime is_wasm) {
                // No-op on wasm—no stderr available
            } else {
                const echo_env: *EchoEnv = @ptrCast(@alignCast(ops.env));
                const msg = bytes[0..len];
                const stderr_file: std.Io.File = .stderr();
                stderr_file.writeStreamingAll(echo_env.std_io, "Expect failed: ") catch {};
                stderr_file.writeStreamingAll(echo_env.std_io, msg) catch {};
                stderr_file.writeStreamingAll(echo_env.std_io, "\n") catch {};
            }
        }
        fn rocCrashed(ops: *host_abi.RocOps, bytes: [*]const u8, len: usize) callconv(.c) void {
            if (comptime is_wasm) {
                @trap();
            } else {
                const echo_env: *EchoEnv = @ptrCast(@alignCast(ops.env));
                const msg = bytes[0..len];
                const stderr_file: std.Io.File = .stderr();
                stderr_file.writeStreamingAll(echo_env.std_io, "Roc application crashed with this message:\n\n\t") catch {};
                stderr_file.writeStreamingAll(echo_env.std_io, msg) catch {};
                stderr_file.writeStreamingAll(echo_env.std_io, "\n\n") catch {};
                std.process.exit(1);
            }
        }
    };

    return .{
        .env = @ptrCast(env),
        .roc_alloc = &fns.rocAlloc,
        .roc_dealloc = &fns.rocDealloc,
        .roc_realloc = &fns.rocRealloc,
        .roc_dbg = &fns.rocDbg,
        .roc_expect_failed = &fns.rocExpectFailed,
        .roc_crashed = &fns.rocCrashed,
        .hosted_fns = .{ .count = @intCast(hosted_fns.len), .fns = hosted_fns.ptr },
    };
}

/// Build a RocList of RocStr from CLI argument slices.
/// Each argument is sanitized to valid UTF-8.
pub fn buildCliArgs(app_args: []const []const u8, roc_ops: *host_abi.RocOps) std.mem.Allocator.Error!RocList {
    if (comptime is_wasm) return RocList.empty();
    if (app_args.len == 0) return RocList.empty();

    const allocator = std.heap.smp_allocator;
    const roc_strs = try allocator.alloc(RocStr, app_args.len);
    defer allocator.free(roc_strs);

    for (app_args, 0..) |arg, i| {
        const sanitized = try sanitizeUtf8(arg, allocator);
        roc_strs[i] = RocStr.fromSlice(sanitized, roc_ops);
        // fromSlice copied the bytes into Roc memory, so the host scratch is done.
        if (sanitized.ptr != arg.ptr) allocator.free(sanitized);
    }

    return RocList.fromSlice(RocStr, roc_strs, true, roc_ops);
}

/// Sanitize a byte slice to valid UTF-8, replacing invalid bytes with U+FFFD.
/// Returns the input slice unchanged if it's already valid UTF-8.
fn sanitizeUtf8(input: []const u8, allocator: std.mem.Allocator) std.mem.Allocator.Error![]const u8 {
    return roc_args.sanitizeUtf8(input, allocator);
}

const testing = std.testing;
const test_allocator = std.testing.allocator;

test "sanitizeUtf8: valid ASCII passes through unchanged" {
    const input = "hello world";
    const result = try sanitizeUtf8(input, test_allocator);
    try testing.expectEqualStrings("hello world", result);
    // Should return the original slice (no allocation)
    try testing.expectEqual(input.ptr, result.ptr);
}

test "sanitizeUtf8: valid multibyte UTF-8 passes through unchanged" {
    const input = "na\xc3\xafve \xe2\x9c\x93"; // "naïve ✓"
    const result = try sanitizeUtf8(input, test_allocator);
    try testing.expectEqualStrings(input, result);
    try testing.expectEqual(input.ptr, result.ptr);
}

test "sanitizeUtf8: single invalid byte becomes replacement char" {
    const result = try sanitizeUtf8("\xff", test_allocator);
    defer test_allocator.free(result);
    try testing.expectEqualStrings("\xef\xbf\xbd", result); // U+FFFD
}

test "sanitizeUtf8: invalid byte surrounded by valid ASCII" {
    const result = try sanitizeUtf8("a\xffb", test_allocator);
    defer test_allocator.free(result);
    try testing.expectEqualStrings("a\xef\xbf\xbdb", result);
}

test "sanitizeUtf8: truncated 2-byte sequence" {
    // 0xC3 starts a 2-byte sequence but there's no continuation byte
    const result = try sanitizeUtf8("a\xc3", test_allocator);
    defer test_allocator.free(result);
    try testing.expectEqualStrings("a\xef\xbf\xbd", result);
}

test "sanitizeUtf8: truncated 3-byte sequence" {
    // 0xE2 starts a 3-byte sequence but only one continuation follows
    const result = try sanitizeUtf8("\xe2\x9c", test_allocator);
    defer test_allocator.free(result);
    // Each byte of the truncated sequence is replaced individually
    try testing.expectEqualStrings("\xef\xbf\xbd\xef\xbf\xbd", result);
}

test "sanitizeUtf8: multiple consecutive invalid bytes" {
    const result = try sanitizeUtf8("\xff\xfe\xfd", test_allocator);
    defer test_allocator.free(result);
    // Each invalid byte gets its own replacement char
    try testing.expectEqualStrings("\xef\xbf\xbd\xef\xbf\xbd\xef\xbf\xbd", result);
}

test "sanitizeUtf8: empty input" {
    const input: []const u8 = "";
    const result = try sanitizeUtf8(input, test_allocator);
    try testing.expectEqual(@as(usize, 0), result.len);
}

test "default RocOps allocations keep the requested alignment through realloc" {
    var echo_env: EchoEnv = .{ .std_io = undefined };
    var ops = makeDefaultRocOps(&echo_env, &.{});

    for ([_]usize{ 1, 2, 4, 8, 16, 32 }) |alignment| {
        const first: [*]u8 = @ptrCast(ops.roc_alloc(&ops, 24, alignment));
        try testing.expectEqual(@as(usize, 0), @intFromPtr(first) % alignment);
        for (0..24) |i| first[i] = @intCast(i);

        const grown: [*]u8 = @ptrCast(ops.roc_realloc(&ops, first, 100, alignment));
        try testing.expectEqual(@as(usize, 0), @intFromPtr(grown) % alignment);
        for (0..24) |i| try testing.expectEqual(@as(u8, @intCast(i)), grown[i]);

        ops.roc_dealloc(&ops, grown, alignment);
    }
}
