//! Freestanding FreeBSD and NetBSD runtime for the build-only default app platform.
//!
//! The runtime owns process startup, relocating the static PIE itself, and
//! reaches the kernel directly, so default apps for these targets can be
//! cross-linked without a BSD libc or sysroot.

const std = @import("std");
const builtin = @import("builtin");
const default_platform_options = @import("default_platform_options");

const RocStr = @import("roc_str_view").RocStr;
const RocList = @import("roc_str_view").RocList;
const roc_args = @import("roc_args");
const shim_symbols = @import("shim_symbols");
const static_pie = @import("static_pie");
const page_heap = @import("page_heap.zig");
const runtime_shared = @import("runtime_shared.zig");
const SourceFrame = runtime_shared.SourceFrame;

pub const panic = std.debug.no_panic;

const stdout_fd: usize = 1;
const stderr_fd: usize = 2;

const BsdOs = enum { freebsd, netbsd };
const bsd_os: BsdOs = if (builtin.os.tag == .freebsd)
    .freebsd
else if (builtin.os.tag == .netbsd)
    .netbsd
else
    @compileError("default platform BSD runtime must be built for FreeBSD or NetBSD");

const syscall_number = switch (bsd_os) {
    .freebsd => struct {
        const exit: usize = 1;
        const write: usize = 4;
    },
    .netbsd => struct {
        const exit: usize = 1;
        const write: usize = 4;
    },
};

const roc_default_start_main: *const fn (RocList) callconv(.c) i32 =
    @extern(*const fn (RocList) callconv(.c) i32, .{ .name = shim_symbols.roc_default_start_main });

comptime {
    @export(&runtimeInit, .{ .name = shim_symbols.roc_default_runtime_init });
    @export(&rocDbg, .{ .name = shim_symbols.roc_dbg });
    @export(&rocExpectFailed, .{ .name = shim_symbols.roc_expect_failed });
    @export(&rocCrashed, .{ .name = shim_symbols.roc_crashed });
    @export(&rocDefaultCrashedWithFrames, .{ .name = shim_symbols.roc_default_crashed_with_frames });
    @export(&defaultEchoLine, .{ .name = shim_symbols.roc_default_echo_line });
    @export(&defaultExit, .{ .name = shim_symbols.roc_default_exit });
    @export(&rocAlloc, .{ .name = shim_symbols.roc_alloc });
    @export(&rocRealloc, .{ .name = shim_symbols.roc_realloc });
    @export(&rocDealloc, .{ .name = shim_symbols.roc_dealloc });

    if (default_platform_options.include_process_entrypoint) {
        if (builtin.cpu.arch != .x86_64) {
            @compileError("unsupported default-platform BSD architecture");
        }
        @export(&bsdStartX86_64, .{ .name = "_start" });
        @export(&bsdStartMain, .{ .name = "roc_default_bsd_start_main", .visibility = .hidden });
    }

    switch (bsd_os) {
        .freebsd => asm (
            \\.section .note.tag,"a",@note
            \\.p2align 2
            \\.long 8
            \\.long 4
            \\.long 1
            \\.asciz "FreeBSD"
            \\.p2align 2
            \\.long 1200000
            \\.section .note.GNU-stack,"",@progbits
        ),
        .netbsd => asm (
            \\.section .note.netbsd.ident,"a",@note
            \\.p2align 2
            \\.long 7
            \\.long 4
            \\.long 1
            \\.ascii "NetBSD"
            \\.byte 0, 0
            \\.long 800000000
            \\.section .note.GNU-stack,"",@progbits
        ),
    }
}

/// Set when an inline `expect` fails. A failed inline expect reports and lets
/// the program continue; process exit turns an otherwise-successful status
/// into 1, matching the other default-platform runtimes.
var inline_expect_failed: bool = false;

fn bsdRelocate(argc: usize, argv: [*][*:0]u8) callconv(.c) void {
    @disableInstrumentation();
    static_pie.relocate(argc, argv);
}

fn bsdStartMain(argc: usize, argv: [*][*:0]u8) callconv(.c) noreturn {
    @disableInstrumentation();
    // No program interpreter applies the executable's relative relocations,
    // so they must be applied before anything reads a stored pointer.
    bsdRelocate(argc, argv);
    runtimeInit();
    const args = roc_args.fromPosixArgv(argc, argv, &rocAlloc) orelse {
        writeLiteral(stderr_fd, "Unable to allocate command-line arguments\n");
        exitFailure();
    };
    const status = roc_default_start_main(args);
    if (status == 0 and inline_expect_failed) rawExit(1);
    rawExit(@intCast(status));
}

/// The register holding the address of the kernel's initial process stack
/// (argc, then the argv, envp and auxiliary vectors) at process entry.
/// FreeBSD passes that address in %rdi and sets %rsp to
/// `((stack - 8) & ~0xF) + 8`, which is 8 bytes below argc whenever the
/// stack address is a multiple of 16. NetBSD passes it in %rsp.
const initial_stack_register = switch (bsd_os) {
    .freebsd => "rdi",
    .netbsd => "rsp",
};

fn bsdStartX86_64() callconv(.naked) noreturn {
    asm volatile ("movq %%" ++ initial_stack_register ++ ", %%rbx\n" ++
            \\andq $-16, %%rsp
            \\movq (%%rbx), %%rdi
            \\leaq 8(%%rbx), %%rsi
            \\call roc_default_bsd_start_main
            \\ud2
    );
}

fn runtimeInit() callconv(.c) void {}

fn rocDbg(bytes: [*]const u8, len: usize) callconv(.c) void {
    writeLiteral(stderr_fd, "[dbg] ");
    writeAll(stderr_fd, bytes[0..len]);
    writeLiteral(stderr_fd, "\n");
}

fn rocExpectFailed(bytes: [*]const u8, len: usize) callconv(.c) void {
    inline_expect_failed = true;
    writeLiteral(stderr_fd, "Expect failed: ");
    writeAll(stderr_fd, bytes[0..len]);
    writeLiteral(stderr_fd, "\n");
}

fn rocCrashed(bytes: [*]const u8, len: usize) callconv(.c) noreturn {
    writeCrashMessage(bytes[0..len]);
    exitFailure();
}

fn rocDefaultCrashedWithFrames(
    bytes: [*]const u8,
    len: usize,
    source_frames: [*]const SourceFrame,
    source_frame_count: usize,
) callconv(.c) noreturn {
    writeCrashMessage(bytes[0..len]);
    if (source_frame_count != 0) {
        writeLiteral(stderr_fd, "Backtrace:\n");
        for (source_frames[0..source_frame_count]) |frame| {
            writeLiteral(stderr_fd, "  ");
            writeAll(stderr_fd, frame.name_ptr[0..frame.name_len]);
            if (frame.file_len != 0) {
                writeLiteral(stderr_fd, " ");
                writeAll(stderr_fd, frame.file_ptr[0..frame.file_len]);
                if (frame.line != 0) {
                    writeLiteral(stderr_fd, ":");
                    writeUnsigned(stderr_fd, frame.line);
                    if (frame.column != 0) {
                        writeLiteral(stderr_fd, ":");
                        writeUnsigned(stderr_fd, frame.column);
                    }
                }
            }
            writeLiteral(stderr_fd, "\n");
        }
    }
    exitFailure();
}

fn writeCrashMessage(bytes: []const u8) void {
    writeLiteral(stderr_fd, "Roc application crashed with this message:\n\n\t");
    writeAll(stderr_fd, bytes);
    writeLiteral(stderr_fd, "\n\n");
}

fn defaultEchoLine(str: RocStr) callconv(.c) void {
    var owned = str;
    writeAll(stdout_fd, owned.asSlice());
    owned.decref(rocDealloc);
}

fn defaultExit(code: u8) callconv(.c) noreturn {
    if (code == 0 and inline_expect_failed) rawExit(1);
    rawExit(code);
}

/// `roc_alloc` and `roc_realloc` never return null, so allocation failure
/// crashes the program instead.
fn outOfMemory() noreturn {
    const message = "out of memory";
    rocCrashed(message.ptr, message.len);
}

fn rocAlloc(length: usize, alignment: usize) callconv(.c) *anyopaque {
    return @ptrCast(page_heap.alloc(length, alignment) orelse outOfMemory());
}

fn rocRealloc(ptr: *anyopaque, new_length: usize, alignment: usize) callconv(.c) *anyopaque {
    return @ptrCast(page_heap.realloc(@ptrCast(ptr), new_length, alignment) orelse outOfMemory());
}

fn rocDealloc(ptr: *anyopaque, _: usize) callconv(.c) void {
    page_heap.free(@ptrCast(ptr));
}

// Besides `%rax`, an x86-64 `syscall` changes `%rcx` and `%r11`, and on
// FreeBSD it zeroes `%r8`-`%r10` while on NetBSD it returns a second value in
// `%rdx`. Both report failure in the carry flag, which Zig's inline assembly
// always clobbers.
fn rawSyscall1(number: usize, arg1: usize) usize {
    return asm volatile (
        \\syscall
        \\jnc 1f
        \\negq %%rax
        \\1:
        : [ret] "={rax}" (-> usize),
        : [number] "{rax}" (number),
          [arg1] "{rdi}" (arg1),
        : .{ .rcx = true, .rdx = true, .r8 = true, .r9 = true, .r10 = true, .r11 = true, .memory = true });
}

fn rawSyscall3(number: usize, arg1: usize, arg2: usize, arg3: usize) usize {
    var rdx: usize = undefined;
    const ret = asm volatile (
        \\syscall
        \\jnc 1f
        \\negq %%rax
        \\1:
        : [ret] "={rax}" (-> usize),
          [rdx] "={rdx}" (rdx),
        : [number] "{rax}" (number),
          [arg1] "{rdi}" (arg1),
          [arg2] "{rsi}" (arg2),
          [arg3] "{rdx}" (arg3),
        : .{ .rcx = true, .r8 = true, .r9 = true, .r10 = true, .r11 = true, .memory = true });
    return ret;
}

fn rawExit(code: usize) noreturn {
    _ = rawSyscall1(syscall_number.exit, code);
    unreachable; // the exit syscall terminates the process instead of returning
}

fn isSyscallError(value: usize) bool {
    return @as(isize, @bitCast(value)) < 0;
}

fn writeLiteral(fd: usize, comptime text: []const u8) void {
    writeAll(fd, text);
}

fn writeAll(fd: usize, bytes: []const u8) void {
    var remaining = bytes;
    while (remaining.len != 0) {
        const result = rawSyscall3(syscall_number.write, fd, @intFromPtr(remaining.ptr), remaining.len);
        if (isSyscallError(result) or result == 0) return;
        remaining = remaining[result..];
    }
}

fn writeUnsigned(fd: usize, value: anytype) void {
    var buf: [20]u8 = undefined;
    writeAll(fd, runtime_shared.formatUnsigned(&buf, @intCast(value)));
}

fn exitFailure() noreturn {
    rawExit(1);
}
