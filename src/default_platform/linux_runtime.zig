//! Libc-free Linux runtime for compiler-owned platforms.
//!
//! This provides raw syscall-based stdout/stderr, allocation, crash reporting,
//! and fatal-signal reporting without linking libc.

const std = @import("std");
const builtin = @import("builtin");
const default_platform_options = @import("default_platform_options");
const linux = std.os.linux;

/// The runtime is single-threaded and links no libc, so nothing else in the
/// process moves the program break.
const heap: std.mem.Allocator = .{ .ptr = undefined, .vtable = &std.heap.BrkAllocator.vtable };

const memory_fault = @import("memory_fault");
const RocStr = @import("roc_str_view").RocStr;
const roc_args = @import("roc_args");
const RocList = @import("roc_str_view").RocList;
const shim_io = @import("shim_io");
const shim_symbols = @import("shim_symbols");
const static_pie = @import("static_pie");
const arm32_floor_check = @import("arm32_floor_check");
const runtime_shared = @import("runtime_shared.zig");
const SourceFrame = runtime_shared.SourceFrame;
const normalizedAlignment = runtime_shared.normalizedAlignment;
const alignForward = runtime_shared.alignForward;

pub const panic = std.debug.no_panic;

/// Sets `page_size_max`, as every root built for the target does
/// (`shim_io.page_size_max`).
pub const std_options: std.Options = .{
    .page_size_max = shim_io.page_size_max,
};

const stdout_fd: i32 = 1;
const stderr_fd: i32 = 2;
const ansi_function_name = "\x1b[94m";
const ansi_reset = "\x1b[0m";
/// Every Roc allocation is preceded by three words: the distance back to the
/// start of the heap block, the heap block's length, and its log2 alignment.
const allocation_header_words = 3;
const allocation_header_size = allocation_header_words * @sizeOf(usize);
const alt_signal_stack_size: usize = 64 * 1024;
const max_backtrace_frames = 64;

const BacktraceEntry = extern struct {
    start: usize,
    end: usize,
    name_ptr: [*]const u8,
    name_len: usize,
    file_ptr: [*]const u8,
    file_len: usize,
    line: u32,
    column: u32,
};

const roc_default_backtrace_table = @extern(*const [*]const BacktraceEntry, .{
    .name = shim_symbols.roc_default_backtrace_table,
    .linkage = .weak,
});
const roc_default_backtrace_count = @extern(*const usize, .{
    .name = shim_symbols.roc_default_backtrace_count,
    .linkage = .weak,
});

const roc_default_start_main: *const fn (RocList) callconv(.c) i32 =
    @extern(*const fn (RocList) callconv(.c) i32, .{ .name = shim_symbols.roc_default_start_main });

comptime {
    if (builtin.os.tag != .linux) {
        @compileError("default platform Linux runtime must be built for Linux");
    }

    @export(&linuxRelocate, .{ .name = shim_symbols.roc_default_linux_relocate, .visibility = .hidden });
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
        switch (linux_arch) {
            .x86_64 => {
                @export(&linuxStartX86_64, .{ .name = "_start" });
                @export(&linuxStartMain, .{ .name = "roc_default_linux_start_main", .visibility = .hidden });
            },
            .aarch64 => {
                @export(&linuxStartAarch64, .{ .name = "_start" });
                @export(&linuxStartMain, .{ .name = "roc_default_linux_start_main", .visibility = .hidden });
            },
            .arm => {
                @export(&linuxStartArm, .{ .name = "_start" });
                @export(&linuxStartMain, .{ .name = "roc_default_linux_start_main", .visibility = .hidden });
            },
            .unsupported => @compileError("unsupported default-platform Linux architecture"),
        }
    }
}

/// Set when an inline `expect` fails. A failed inline expect reports and lets
/// the program continue; `roc_default_exit` turns an otherwise-successful exit
/// into status 1, matching the interpreter's default-app behavior.
var inline_expect_failed: bool = false;

/// The architectures this runtime has process-entry and backtrace code for.
const LinuxArch = enum { x86_64, aarch64, arm, unsupported };

const linux_arch: LinuxArch = switch (builtin.cpu.arch) {
    .x86_64 => .x86_64,
    .aarch64 => .aarch64,
    .arm => .arm,
    .alpha,
    .amdgcn,
    .arc,
    .arceb,
    .armeb,
    .aarch64_be,
    .avr,
    .bpfeb,
    .bpfel,
    .csky,
    .hexagon,
    .hppa,
    .hppa64,
    .kalimba,
    .kvx,
    .lanai,
    .loongarch32,
    .loongarch64,
    .m68k,
    .microblaze,
    .microblazeel,
    .mips,
    .mipsel,
    .mips64,
    .mips64el,
    .msp430,
    .nvptx,
    .nvptx64,
    .or1k,
    .powerpc,
    .powerpcle,
    .powerpc64,
    .powerpc64le,
    .propeller,
    .riscv32,
    .riscv32be,
    .riscv64,
    .riscv64be,
    .s390x,
    .sh,
    .sheb,
    .sparc,
    .sparc64,
    .spirv32,
    .spirv64,
    .thumb,
    .thumbeb,
    .ve,
    .wasm32,
    .wasm64,
    .x86_16,
    .x86,
    .xcore,
    .xtensa,
    .xtensaeb,
    .ez80,
    .m88k,
    .spork8,
    => .unsupported,
};

fn linuxRelocate(argc: usize, argv: [*][*:0]u8) callconv(.c) void {
    @disableInstrumentation();
    static_pie.relocate(argc, argv);
}

fn linuxStartMain(argc: usize, argv: [*][*:0]u8) callconv(.c) noreturn {
    @disableInstrumentation();
    linuxRelocate(argc, argv);
    runtimeInit();
    const args = roc_args.fromPosixArgv(argc, argv, &rocAlloc) orelse {
        writeLiteral(stderr_fd, "Unable to allocate command-line arguments\n");
        exitFailure();
    };
    const status = roc_default_start_main(args);
    if (status == 0 and inline_expect_failed) linux.exit_group(1);
    linux.exit_group(status);
}

fn linuxStartX86_64() callconv(.naked) noreturn {
    asm volatile (
        \\movq %%rsp, %%rbx
        \\andq $-16, %%rsp
        \\movq (%%rbx), %%rdi
        \\leaq 8(%%rbx), %%rsi
        \\call roc_default_linux_start_main
        \\ud2
    );
}

fn linuxStartAarch64() callconv(.naked) noreturn {
    asm volatile (
        \\mov x19, sp
        \\ldr x0, [x19]
        \\add x1, x19, #8
        \\bl roc_default_linux_start_main
        \\brk #0
    );
}

/// Checks the CPU floor first, since the rest is built for it. Then realigns
/// the stack to 16 bytes, as the x86_64 entry does: the alignment every arm32
/// frame Roc generates keeps.
fn linuxStartArm() callconv(.naked) noreturn {
    asm volatile (arm32_floor_check.checkAsm(.app) ++
            \\mov r4, sp
            \\bic sp, sp, #15
            \\ldr r0, [r4]
            \\add r1, r4, #4
            \\bl roc_default_linux_start_main
            \\udf #0
    );
}

fn runtimeInit() callconv(.c) void {
    installSignalHandlers();
}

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
    writeLiteral(stderr_fd, "Roc application crashed with this message:\n\n\t");
    writeAll(stderr_fd, bytes[0..len]);
    writeLiteral(stderr_fd, "\n\n");
    printBacktrace(@returnAddress(), @frameAddress());
    exitFailure();
}

fn rocDefaultCrashedWithFrames(
    bytes: [*]const u8,
    len: usize,
    source_frames: [*]const SourceFrame,
    source_frame_count: usize,
) callconv(.c) noreturn {
    writeLiteral(stderr_fd, "Roc application crashed with this message:\n\n\t");
    writeAll(stderr_fd, bytes[0..len]);
    writeLiteral(stderr_fd, "\n\n");
    printBacktraceWithSourceFrames(source_frames[0..source_frame_count], @returnAddress(), @frameAddress());
    exitFailure();
}

fn defaultEchoLine(str: RocStr) callconv(.c) void {
    var owned = str;
    const message = owned.asSlice();
    writeAll(stdout_fd, message);
    owned.decref(rocDealloc);
}

fn defaultExit(code: u8) callconv(.c) noreturn {
    if (code == 0 and inline_expect_failed) linux.exit_group(1);
    linux.exit_group(code);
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
    // Allocator alignment is a base-2 exponent. Compute it directly so x86
    // baseline builds use BSR, without LLVM's REP-prefixed BSF encoding.
    std.debug.assert(std.math.isPowerOfTwo(byte_alignment));
    const raw_alignment: std.mem.Alignment = @fromBackingInt(@intCast(std.math.log2_int(usize, byte_alignment)));
    const raw = heap.rawAlloc(raw_len, raw_alignment, @returnAddress()) orelse outOfMemory();
    const user = raw + prefix;
    storeAllocationHeader(user, prefix, raw_len, raw_alignment);
    return @ptrCast(user);
}

fn rocRealloc(ptr: *anyopaque, new_length: usize, alignment: usize) callconv(.c) *anyopaque {
    const old_user: [*]u8 = @ptrCast(ptr);
    const prefix = allocationHeaderValue(old_user, 0);
    const old_raw_len = allocationHeaderValue(old_user, 1);
    const raw_alignment: std.mem.Alignment = @fromBackingInt(@intCast(allocationHeaderValue(old_user, 2)));
    const new_raw_len = std.math.add(usize, prefix, new_length) catch outOfMemory();
    const old_raw = (old_user - prefix)[0..old_raw_len];
    if (heap.rawResize(old_raw, raw_alignment, new_raw_len, @returnAddress())) {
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
    const raw_alignment: std.mem.Alignment = @fromBackingInt(@intCast(allocationHeaderValue(user, 2)));
    heap.rawFree((user - prefix)[0..raw_len], raw_alignment, @returnAddress());
}

fn installSignalHandlers() void {
    const stack_addr = linux.mmap(
        null,
        alt_signal_stack_size,
        .{ .READ = true, .WRITE = true },
        .{ .TYPE = .PRIVATE, .ANONYMOUS = true, .STACK = true },
        -1,
        0,
    );
    if (linux.errno(stack_addr) != .SUCCESS) {
        writeLiteral(stderr_fd, "Roc runtime failed to allocate signal stack\n");
        exitFailure();
    }

    const stack: linux.stack_t = .{
        .sp = @ptrFromInt(stack_addr),
        .flags = 0,
        .size = alt_signal_stack_size,
    };
    if (linux.errno(linux.sigaltstack(&stack, null)) != .SUCCESS) {
        writeLiteral(stderr_fd, "Roc runtime failed to install signal stack\n");
        exitFailure();
    }

    installSignal(.SEGV);
    installSignal(.BUS);
    installSignal(.ILL);
    installSignal(.FPE);
    installSignal(.ABRT);
    installSignal(.TRAP);
}

fn installSignal(sig: linux.SIG) void {
    var action: linux.Sigaction = .{
        .handler = .{ .sigaction = signalHandler },
        .mask = linux.sigemptyset(),
        .flags = linux.SA.SIGINFO | linux.SA.ONSTACK,
    };
    if (linux.errno(linux.sigaction(sig, &action, null)) != .SUCCESS) {
        writeLiteral(stderr_fd, "Roc runtime failed to install signal handler\n");
        exitFailure();
    }
}

fn signalHandler(sig: linux.SIG, info: *const linux.siginfo_t, ctx: ?*anyopaque) callconv(.c) void {
    const interrupted = interruptedRegisters(ctx);

    if (sig == .SEGV) {
        const fault_addr = @intFromPtr(info.fields.sigfault.addr);
        // The kernel grows this thread's stack on demand and stops at a limit
        // that depends on the process's resource limits and neighbouring
        // mappings. Without libc there is no exact stack range to report, so
        // the fault is classified by its distance from the interrupted stack
        // pointer alone.
        const stack_pointer: ?usize = if (interrupted) |registers| registers.stack_pointer else null;
        switch (memory_fault.classifyFault(fault_addr, stack_pointer, null)) {
            .stack_overflow => writeLiteral(stderr_fd, runtime_shared.stack_overflow_message),
            .access_violation => {
                var address_buf: [2 + 2 * @sizeOf(usize)]u8 = undefined;
                writeLiteral(stderr_fd, "Roc process terminated by a segmentation fault at address ");
                writeAll(stderr_fd, memory_fault.formatHex(fault_addr, &address_buf));
                writeLiteral(stderr_fd, "\n\n");
            },
        }
    } else {
        writeLiteral(stderr_fd, "Roc process terminated by signal ");
        writeUnsigned(stderr_fd, @backingInt(sig));
        writeLiteral(stderr_fd, "\n\n");
    }

    if (interrupted) |registers| {
        printBacktrace(registers.instruction_pointer, registers.frame_pointer);
    }

    exitFailure();
}

/// The registers of the code a signal interrupted.
const InterruptedRegisters = struct {
    instruction_pointer: usize,
    frame_pointer: usize,
    stack_pointer: usize,
};

fn interruptedRegisters(ctx: ?*anyopaque) ?InterruptedRegisters {
    const context_ptr = ctx orelse return null;
    switch (linux_arch) {
        .x86_64 => {
            const context: *const X86_64UContext = @ptrCast(@alignCast(context_ptr));
            return .{
                .instruction_pointer = @bitCast(context.mcontext.gregs[REG_RIP]),
                .frame_pointer = @bitCast(context.mcontext.gregs[REG_RBP]),
                .stack_pointer = @bitCast(context.mcontext.gregs[REG_RSP]),
            };
        },
        .aarch64 => {
            const context: *const Aarch64UContext = @ptrCast(@alignCast(context_ptr));
            return .{
                .instruction_pointer = @intCast(context.mcontext.pc),
                .frame_pointer = @intCast(context.mcontext.regs[29]),
                .stack_pointer = @intCast(context.mcontext.sp),
            };
        },
        .arm => {
            const context: *const ArmUContext = @ptrCast(@alignCast(context_ptr));
            return .{
                .instruction_pointer = context.mcontext.pc,
                .frame_pointer = context.mcontext.fp,
                .stack_pointer = context.mcontext.sp,
            };
        },
        .unsupported => return null,
    }
}

const REG_RBP = 10;
const REG_RSP = 15;
const REG_RIP = 16;

const X86_64MContext = extern struct {
    gregs: [23]i64,
    fpregs: usize,
    reserved1: [8]u64,
};

const X86_64UContext = extern struct {
    flags: u64,
    link: ?*anyopaque,
    stack: linux.stack_t,
    mcontext: X86_64MContext,
    sigmask: linux.sigset_t,
};

const Aarch64MContext = extern struct {
    fault_address: u64 align(16),
    regs: [30]u64,
    lr: u64,
    sp: u64,
    pc: u64,
};

const Aarch64UContext = extern struct {
    flags: usize,
    link: ?*anyopaque,
    stack: linux.stack_t,
    sigmask: linux.sigset_t,
    unused: [120]u8,
    mcontext: Aarch64MContext,
};

/// `struct sigcontext` in the kernel's arch/arm/include/uapi/asm/sigcontext.h.
const ArmMContext = extern struct {
    trap_no: u32,
    error_code: u32,
    oldmask: u32,
    regs: [11]u32,
    fp: u32,
    ip: u32,
    sp: u32,
    lr: u32,
    pc: u32,
    cpsr: u32,
    fault_address: u32,
};

const ArmUContext = extern struct {
    flags: u32,
    link: ?*anyopaque,
    stack: linux.stack_t,
    mcontext: ArmMContext,
};

const Frame = extern struct {
    previous: ?*const Frame,
    return_address: usize,
};

const BacktraceTable = struct {
    entries: [*]const BacktraceEntry,
    count: usize,
};

fn printBacktrace(first_ip: usize, first_frame_addr: usize) void {
    if (!hasMappedBacktraceFrame(first_ip, first_frame_addr)) return;

    writeLiteral(stderr_fd, "Backtrace:\n");
    printMappedBacktraceFrames(first_ip, first_frame_addr);
}

fn printBacktraceWithSourceFrames(source_frames: []const SourceFrame, first_ip: usize, first_frame_addr: usize) void {
    if (source_frames.len == 0) {
        printBacktrace(first_ip, first_frame_addr);
        return;
    }

    writeLiteral(stderr_fd, "Backtrace:\n");
    for (source_frames) |frame| printSourceFrame(frame);
    printMappedBacktraceFrames(first_ip, first_frame_addr);
}

fn printSourceFrame(frame: SourceFrame) void {
    writeLiteral(stderr_fd, "  ");
    writeLiteral(stderr_fd, ansi_function_name);
    writeAll(stderr_fd, frame.name_ptr[0..frame.name_len]);
    writeLiteral(stderr_fd, ansi_reset);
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

fn printMappedBacktraceFrames(first_ip: usize, first_frame_addr: usize) void {
    // Walking the frame chain reads whatever the frame pointers lead to, which
    // is worth doing only when there is a table to name what it finds.
    if (backtraceTable() == null) return;

    printMappedInstructionPointer(first_ip);
    var frame_addr = firstFrameFromAddress(first_frame_addr);
    var frames: usize = 0;
    while (frame_addr) |frame| : (frames += 1) {
        if (frames >= max_backtrace_frames) break;
        const return_address = frame.return_address;
        if (return_address == 0) break;
        printMappedInstructionPointer(return_address);

        const next = frame.previous orelse break;
        const current_addr = @intFromPtr(frame);
        const next_addr = @intFromPtr(next);
        if (next_addr <= current_addr) break;
        if (next_addr - current_addr > 1024 * 1024) break;
        if ((next_addr & (@alignOf(Frame) - 1)) != 0) break;
        frame_addr = next;
    }
}

fn hasMappedBacktraceFrame(first_ip: usize, first_frame_addr: usize) bool {
    if (backtraceTable() == null) return false;
    if (lookupBacktraceEntry(first_ip) != null) return true;
    var frame_addr = firstFrameFromAddress(first_frame_addr);
    var frames: usize = 0;
    while (frame_addr) |frame| : (frames += 1) {
        if (frames >= max_backtrace_frames) break;
        const return_address = frame.return_address;
        if (return_address == 0) break;
        if (lookupBacktraceEntry(return_address) != null) return true;

        const next = frame.previous orelse break;
        const current_addr = @intFromPtr(frame);
        const next_addr = @intFromPtr(next);
        if (next_addr <= current_addr) break;
        if (next_addr - current_addr > 1024 * 1024) break;
        if ((next_addr & (@alignOf(Frame) - 1)) != 0) break;
        frame_addr = next;
    }
    return false;
}

fn firstFrameFromAddress(frame_addr: usize) ?*const Frame {
    if (frame_addr == 0) return null;
    if ((frame_addr & (@alignOf(Frame) - 1)) != 0) return null;
    return @ptrFromInt(frame_addr);
}

fn printMappedInstructionPointer(ip: usize) void {
    if (lookupBacktraceEntry(ip)) |entry| {
        writeLiteral(stderr_fd, "  ");
        writeLiteral(stderr_fd, ansi_function_name);
        writeAll(stderr_fd, entry.name_ptr[0..entry.name_len]);
        writeLiteral(stderr_fd, ansi_reset);
        if (entry.file_len != 0) {
            writeLiteral(stderr_fd, " ");
            writeAll(stderr_fd, entry.file_ptr[0..entry.file_len]);
            if (entry.line != 0) {
                writeLiteral(stderr_fd, ":");
                writeUnsigned(stderr_fd, entry.line);
                if (entry.column != 0) {
                    writeLiteral(stderr_fd, ":");
                    writeUnsigned(stderr_fd, entry.column);
                }
            }
        }
        writeLiteral(stderr_fd, "\n");
    }
}

/// Read a weak symbol's address, which is null when nothing defines it.
///
/// The address passes through an empty inline-asm block before it is tested,
/// because the optimizer otherwise treats the address of a global as non-null,
/// deletes the test, and leaves a load from address zero behind for every
/// build whose backend defines no such symbol.
inline fn weakSymbol(comptime Pointer: type, symbol: ?Pointer) ?Pointer {
    var address: usize = if (symbol) |pointer| @intFromPtr(pointer) else 0;
    asm volatile (""
        : [address] "+r" (address),
    );
    if (address == 0) return null;
    return @ptrFromInt(address);
}

/// The table naming the address ranges of the code a backend generated, or
/// null when this build's backend emitted none. Only a backend that emits one
/// defines these symbols; the dev backend emits none, and then no address can
/// be named.
fn backtraceTable() ?BacktraceTable {
    const count_ptr = weakSymbol(*const usize, roc_default_backtrace_count) orelse return null;
    const table_ptr = weakSymbol(*const [*]const BacktraceEntry, roc_default_backtrace_table) orelse return null;
    return .{ .entries = table_ptr.*, .count = count_ptr.* };
}

fn lookupBacktraceEntry(ip: usize) ?BacktraceEntry {
    const loaded = backtraceTable() orelse return null;
    const count = loaded.count;
    const table = loaded.entries;

    var best: ?BacktraceEntry = null;
    var i: usize = 0;
    while (i < count) : (i += 1) {
        const entry = table[i];
        if (ip < entry.start) continue;
        if (entry.end != 0 and ip >= entry.end) continue;
        if (best == null or entry.start > best.?.start) {
            best = entry;
        }
    }
    return best;
}

fn storeAllocationHeader(user: [*]u8, prefix: usize, raw_len: usize, raw_alignment: std.mem.Alignment) void {
    allocationHeaderPtr(user, 0).* = prefix;
    allocationHeaderPtr(user, 1).* = raw_len;
    allocationHeaderPtr(user, 2).* = @backingInt(raw_alignment);
}

fn allocationHeaderValue(user: [*]u8, index: usize) usize {
    return allocationHeaderPtr(user, index).*;
}

fn allocationHeaderPtr(user: [*]u8, index: usize) *usize {
    const byte_offset = (allocation_header_words - index) * @sizeOf(usize);
    return @ptrCast(@alignCast(user - byte_offset));
}

fn writeLiteral(fd: i32, comptime text: []const u8) void {
    writeAll(fd, text);
}

fn writeAll(fd: i32, bytes: []const u8) void {
    var remaining = bytes;
    while (remaining.len != 0) {
        const written = linux.write(fd, remaining.ptr, remaining.len);
        if (linux.errno(written) != .SUCCESS) return;
        remaining = remaining[written..];
    }
}

fn writeUnsigned(fd: i32, value: anytype) void {
    var buf: [20]u8 = undefined;
    writeAll(fd, runtime_shared.formatUnsigned(&buf, @intCast(value)));
}

fn exitFailure() noreturn {
    linux.exit_group(1);
}
