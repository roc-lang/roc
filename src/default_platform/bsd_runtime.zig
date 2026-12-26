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
const raw_pages = @import("raw_pages");
const roc_args = @import("roc_args");
const shim_symbols = @import("shim_symbols");
const static_pie = @import("static_pie");
const runtime_shared = @import("runtime_shared.zig");
const SourceFrame = runtime_shared.SourceFrame;
const normalizedAlignment = runtime_shared.normalizedAlignment;
const alignForward = runtime_shared.alignForward;

pub const panic = std.debug.no_panic;

/// Every Roc allocation is preceded by two words: the distance back to the
/// start of its heap block, and the heap block's length.
const allocation_header_words = 2;
const allocation_header_size = allocation_header_words * @sizeOf(usize);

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
        const poll: usize = 209;
    },
    .netbsd => struct {
        const exit: usize = 1;
        const write: usize = 4;
        const poll: usize = 209;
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
        writeStderr("Unable to allocate command-line arguments\n");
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
    writeStderr("[dbg] ");
    writeStderr(bytes[0..len]);
    writeStderr("\n");
}

fn rocExpectFailed(bytes: [*]const u8, len: usize) callconv(.c) void {
    inline_expect_failed = true;
    writeStderr("Expect failed: ");
    writeStderr(bytes[0..len]);
    writeStderr("\n");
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
        writeStderr("Backtrace:\n");
        for (source_frames[0..source_frame_count]) |frame| {
            writeStderr("  ");
            writeStderr(frame.name_ptr[0..frame.name_len]);
            if (frame.file_len != 0) {
                writeStderr(" ");
                writeStderr(frame.file_ptr[0..frame.file_len]);
                if (frame.line != 0) {
                    writeStderr(":");
                    writeStderrUnsigned(frame.line);
                    if (frame.column != 0) {
                        writeStderr(":");
                        writeStderrUnsigned(frame.column);
                    }
                }
            }
            writeStderr("\n");
        }
    }
    exitFailure();
}

fn writeCrashMessage(bytes: []const u8) void {
    writeStderr("Roc application crashed with this message:\n\n\t");
    writeStderr(bytes);
    writeStderr("\n\n");
}

fn defaultEchoLine(str: RocStr) callconv(.c) void {
    var owned = str;
    output.echo(owned.asSlice());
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
    const byte_alignment = normalizedAlignment(alignment);
    const prefix = alignForward(allocation_header_size, byte_alignment);
    // A length whose header prefix overflows `usize` cannot be allocated.
    const raw_len = std.math.add(usize, prefix, length) catch outOfMemory();
    const raw = heapAlloc(raw_len) orelse outOfMemory();
    const user = raw + prefix;
    storeAllocationHeader(user, prefix, raw_len);
    return @ptrCast(user);
}

fn rocRealloc(ptr: *anyopaque, new_length: usize, alignment: usize) callconv(.c) *anyopaque {
    const old_user: [*]u8 = @ptrCast(ptr);
    const prefix = allocationHeaderValue(old_user, 0);
    const old_raw_len = allocationHeaderValue(old_user, 1);
    const new_raw_len = std.math.add(usize, prefix, new_length) catch outOfMemory();
    if (heapResizeInPlace(old_raw_len, new_raw_len)) {
        allocationHeaderPtr(old_user, 1).* = new_raw_len;
        return ptr;
    }

    const new_ptr = rocAlloc(new_length, alignment);
    const new_user: [*]u8 = @ptrCast(new_ptr);
    const copy_len = @min(old_raw_len - prefix, new_length);
    @memcpy(new_user[0..copy_len], old_user[0..copy_len]);
    rocDealloc(ptr, alignment);
    return new_ptr;
}

fn rocDealloc(ptr: *anyopaque, _: usize) callconv(.c) void {
    const user: [*]u8 = @ptrCast(ptr);
    const prefix = allocationHeaderValue(user, 0);
    const raw_len = allocationHeaderValue(user, 1);
    heapFree(user - prefix, raw_len);
}

// Heap blocks up to `max_slot_size` bytes come from power-of-two slots carved
// out of `heap_chunk_size` chunks, and each slot size keeps a free list so a
// freed slot is reused without a syscall. Chunks are page-aligned and every
// slot sits at a multiple of its own size within its chunk, so a slot is
// aligned to its size up to the page size; a block's length already covers its
// alignment, so the slot that holds it is aligned enough. Larger blocks map
// their own pages.
const heap_chunk_size: usize = 64 * 1024;
const min_slot_shift = 4;
const max_slot_shift = 15;
const max_slot_size: usize = 1 << max_slot_shift;
const slot_class_count = max_slot_shift - min_slot_shift + 1;

var slot_free_lists: [slot_class_count]?[*]u8 = @splat(null);
var slot_bump_next: [slot_class_count]usize = @splat(0);
var slot_bump_end: [slot_class_count]usize = @splat(0);

fn slotClass(raw_len: usize) usize {
    const shift = @max(min_slot_shift, std.math.log2_int_ceil(usize, raw_len));
    return shift - min_slot_shift;
}

fn slotSize(class: usize) usize {
    return @as(usize, 1) << @intCast(class + min_slot_shift);
}

fn slotFreeListNext(slot: [*]u8) *?[*]u8 {
    return @ptrCast(@alignCast(slot));
}

fn heapAlloc(raw_len: usize) ?[*]u8 {
    if (raw_len > max_slot_size) return raw_pages.map(raw_len);
    const class = slotClass(raw_len);
    if (slot_free_lists[class]) |slot| {
        slot_free_lists[class] = slotFreeListNext(slot).*;
        return slot;
    }
    if (slot_bump_next[class] == slot_bump_end[class]) {
        const chunk = raw_pages.map(heap_chunk_size) orelse return null;
        slot_bump_next[class] = @intFromPtr(chunk);
        slot_bump_end[class] = @intFromPtr(chunk) + heap_chunk_size;
    }
    const slot: [*]u8 = @ptrFromInt(slot_bump_next[class]);
    slot_bump_next[class] += slotSize(class);
    return slot;
}

fn heapResizeInPlace(old_raw_len: usize, new_raw_len: usize) bool {
    if (old_raw_len > max_slot_size or new_raw_len > max_slot_size) return false;
    return slotClass(old_raw_len) == slotClass(new_raw_len);
}

fn heapFree(raw: [*]u8, raw_len: usize) void {
    if (raw_len > max_slot_size) {
        raw_pages.unmap(raw, raw_len);
        return;
    }
    const class = slotClass(raw_len);
    slotFreeListNext(raw).* = slot_free_lists[class];
    slot_free_lists[class] = raw;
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

const output = runtime_shared.Output(struct {
    pub const Errno = std.c.E;

    pub fn write(fd: i32, bytes: []const u8) runtime_shared.WriteResult(Errno) {
        const result = rawSyscall3(syscall_number.write, @intCast(fd), @intFromPtr(bytes.ptr), bytes.len);
        if (isSyscallError(result)) return .{ .failed = @fromBackingInt(@intCast(0 -% result)) };
        return .{ .written = result };
    }

    pub fn waitWritable(fd: i32) void {
        var fds = [_]std.c.pollfd{.{ .fd = fd, .events = std.c.POLL.OUT, .revents = 0 }};
        const no_timeout: usize = @bitCast(@as(isize, -1));
        // The next write reports whatever keeps `fd` from becoming writable.
        _ = rawSyscall3(syscall_number.poll, @intFromPtr(&fds), fds.len, no_timeout);
    }

    pub fn exit(code: u8) noreturn {
        rawExit(code);
    }
});
const writeStderr = output.writeStderr;

fn writeStderrUnsigned(value: anytype) void {
    var buf: [20]u8 = undefined;
    writeStderr(runtime_shared.formatUnsigned(&buf, @intCast(value)));
}

fn exitFailure() noreturn {
    rawExit(1);
}

fn storeAllocationHeader(user: [*]u8, prefix: usize, raw_len: usize) void {
    allocationHeaderPtr(user, 0).* = prefix;
    allocationHeaderPtr(user, 1).* = raw_len;
}

fn allocationHeaderValue(user: [*]u8, index: usize) usize {
    return allocationHeaderPtr(user, index).*;
}

fn allocationHeaderPtr(user: [*]u8, index: usize) *usize {
    const byte_offset = (allocation_header_words - index) * @sizeOf(usize);
    return @ptrCast(@alignCast(user - byte_offset));
}
