//! Process signal handling for hosts that want crash messages.
//!
//! This module is not part of Roc builtins. Hosts may opt into it explicitly,
//! and the compiler uses it for its own process. Generated Roc code does not
//! install or call this module.

const std = @import("std");
const builtin = @import("builtin");
const memory_fault = @import("memory_fault.zig");

const StackBounds = memory_fault.StackBounds;

const supports_posix_signals = switch (builtin.os.tag) {
    .linux,
    .macos,
    .ios,
    .tvos,
    .watchos,
    .visionos,
    .freebsd,
    .dragonfly,
    .netbsd,
    .openbsd,
    => true,
    .wiiu,
    .@"switch",
    .gba,
    .psx,
    .tios,
    .ashetos,
    .freestanding,
    .other,
    .contiki,
    .fuchsia,
    .hermit,
    .managarm,
    .haiku,
    .hurd,
    .illumos,
    .plan9,
    .rtems,
    .serenity,
    .windows,
    .driverkit,
    .maccatalyst,
    .uefi,
    .@"3ds",
    .ps3,
    .ps4,
    .ps5,
    .psp,
    .vita,
    .emscripten,
    .wasi,
    .amdhsa,
    .amdpal,
    .cuda,
    .mesa3d,
    .nvcl,
    .opencl,
    .opengl,
    .vulkan,
    => false,
};

const supports_windows_exceptions = builtin.os.tag == .windows;
const posix = if (supports_posix_signals) std.posix else undefined;

const DWORD = u32;
const LONG = i32;
const ULONG_PTR = usize;
const PVOID = ?*anyopaque;
const HANDLE = ?*anyopaque;
const BOOL = i32;

const EXCEPTION_STACK_OVERFLOW: DWORD = 0xC00000FD;
const EXCEPTION_ACCESS_VIOLATION: DWORD = 0xC0000005;
const EXCEPTION_INT_DIVIDE_BY_ZERO: DWORD = 0xC0000094;
const EXCEPTION_INT_OVERFLOW: DWORD = 0xC0000095;
const EXCEPTION_CONTINUE_SEARCH: LONG = 0;

const EXCEPTION_RECORD = extern struct {
    ExceptionCode: DWORD,
    ExceptionFlags: DWORD,
    ExceptionRecord: ?*EXCEPTION_RECORD,
    ExceptionAddress: PVOID,
    NumberParameters: DWORD,
    ExceptionInformation: [15]ULONG_PTR,
};

const CONTEXT = extern struct {
    data: [1232]u8,
};

const EXCEPTION_POINTERS = extern struct {
    ExceptionRecord: *EXCEPTION_RECORD,
    ContextRecord: *CONTEXT,
};

const LPTOP_LEVEL_EXCEPTION_FILTER = ?*const fn (*EXCEPTION_POINTERS) callconv(.winapi) LONG;
const PVECTORED_EXCEPTION_HANDLER = ?*const fn (*EXCEPTION_POINTERS) callconv(.winapi) LONG;

extern "kernel32" fn SetUnhandledExceptionFilter(lpTopLevelExceptionFilter: LPTOP_LEVEL_EXCEPTION_FILTER) callconv(.winapi) LPTOP_LEVEL_EXCEPTION_FILTER;
extern "kernel32" fn AddVectoredExceptionHandler(First: c_uint, Handler: PVECTORED_EXCEPTION_HANDLER) callconv(.winapi) PVOID;
extern "kernel32" fn SetThreadStackGuarantee(StackSizeInBytes: *ULONG) callconv(.winapi) BOOL;
extern "kernel32" fn GetStdHandle(nStdHandle: DWORD) callconv(.winapi) HANDLE;
extern "kernel32" fn WriteFile(hFile: HANDLE, lpBuffer: [*]const u8, nNumberOfBytesToWrite: DWORD, lpNumberOfBytesWritten: ?*DWORD, lpOverlapped: ?*anyopaque) callconv(.winapi) BOOL;
extern "kernel32" fn ExitProcess(uExitCode: c_uint) callconv(.winapi) noreturn;
extern "kernel32" fn TerminateProcess(hProcess: HANDLE, uExitCode: c_uint) callconv(.winapi) BOOL;
extern "kernel32" fn GetCurrentProcess() callconv(.winapi) HANDLE;

const ULONG = c_ulong;

const ALT_STACK_SIZE = 64 * 1024;

threadlocal var thread_stack_bounds: ?StackBounds = null;
// sigaltstack accepts byte-aligned storage. The escape path aligns the actual
// landing address; do not promise over-alignment for Darwin's TLS allocation,
// which would let optimization erase that required stack-pointer alignment.
threadlocal var thread_alt_stack_storage: [ALT_STACK_SIZE]u8 = undefined;
threadlocal var current_thread_installed = false;

// zig 0.16 moved the blocking Thread.Mutex behind std.Io; for this
// process-wide install guard we use the io-free std.atomic.Mutex (tryLock spin).
var install_mutex: if (supports_posix_signals or supports_windows_exceptions) std.atomic.Mutex else void =
    if (supports_posix_signals or supports_windows_exceptions) .unlocked else {};
// Windows only: its vectored/unhandled filters chain, so registering them more
// than once would stack duplicates. POSIX actions replace rather than chain, so
// they are re-asserted on every install (see installPosixProcessHandlers).
var process_handlers_installed = false;

// Written under `install_mutex` and read by the fault handlers, which can run
// on any thread at any moment, so every access is atomic.
var stack_overflow_callback: ?StackOverflowCallback = null;
var access_violation_callback: ?AccessViolationCallback = null;
var arithmetic_error_callback: ?ArithmeticErrorCallback = null;

fn storeCallbacks(callbacks: Callbacks) void {
    @atomicStore(?StackOverflowCallback, &stack_overflow_callback, callbacks.stack_overflow, .release);
    @atomicStore(?AccessViolationCallback, &access_violation_callback, callbacks.access_violation, .release);
    @atomicStore(?ArithmeticErrorCallback, &arithmetic_error_callback, callbacks.arithmetic_error, .release);
}

fn stackOverflowCallback() ?StackOverflowCallback {
    return @atomicLoad(?StackOverflowCallback, &stack_overflow_callback, .acquire);
}

fn accessViolationCallback() ?AccessViolationCallback {
    return @atomicLoad(?AccessViolationCallback, &access_violation_callback, .acquire);
}

fn arithmeticErrorCallback() ?ArithmeticErrorCallback {
    return @atomicLoad(?ArithmeticErrorCallback, &arithmetic_error_callback, .acquire);
}

/// End the process from a POSIX fault handler. Uses `_exit`, never libc
/// `exit`: the fault may have interrupted code holding the locks that
/// exit-time cleanup (atexit handlers, stdio flushing, C++ static
/// destructors such as LLVM's) takes, and none of that is async-signal-safe.
pub fn exitFromFaultHandler(code: u8) noreturn {
    std.c._exit(code);
}

/// The longjmp value a stack-overflow escape delivers to a crash boundary's
/// setjmp, distinguishing a caught overflow from an ordinary Roc `crash`
/// (which longjmps with 1).
pub const stack_overflow_longjmp_value: c_int = 2;

/// A registered escape route out of a stack overflow on the current thread.
/// The fault handler unblocks the fault signals and then calls `escape`,
/// which must transfer control away (longjmp to a crash boundary) and never
/// return.
pub const StackOverflowRecovery = struct {
    context: *anyopaque,
    /// Runs on the fault path, before any escape. May only read live stack
    /// records and immutable metadata, and write preallocated result storage.
    capture: ?*const fn (*anyopaque, FaultFrame) void = null,
    escape: *const fn (*anyopaque) noreturn,
};

threadlocal var stack_overflow_recovery: ?*const StackOverflowRecovery = null;

/// The interrupted frame pointer and the lowest readable address on that
/// stack. Reserving a frame can put SP below the usable stack.
pub const FaultFrame = struct {
    fp: usize,
    low: usize,
};

fn faultFrame(cpu: anytype) ?FaultFrame {
    const sp: usize = if (comptime builtin.cpu.arch == .x86_64)
        @intCast(cpu.gprs.get(.rsp))
    else if (comptime builtin.cpu.arch == .aarch64)
        @intCast(cpu.sp)
    else if (comptime builtin.cpu.arch == .arm)
        cpu.r[13]
    else
        return null;
    const stack_low = if (comptime builtin.os.tag == .windows)
        @intFromPtr(std.os.windows.teb().NtTib.StackLimit)
    else
        (thread_stack_bounds orelse return null).low;
    return .{ .fp = cpu.getFp(), .low = @max(sp, stack_low) };
}

fn posixFaultFrame(context: ?*anyopaque) ?FaultFrame {
    if (comptime std.debug.cpu_context.Native == noreturn) return null;
    const cpu = std.debug.cpu_context.fromPosixSignalContext(context) orelse return null;
    return faultFrame(cpu);
}

/// Install `recovery` as the current thread's stack-overflow escape route and
/// return the previously installed one so nested boundaries can restore it.
/// While no recovery is installed, a stack overflow terminates the process
/// through the installed stack-overflow callback.
pub fn setStackOverflowRecovery(recovery: ?*const StackOverflowRecovery) ?*const StackOverflowRecovery {
    const previous = stack_overflow_recovery;
    stack_overflow_recovery = recovery;
    return previous;
}

/// Return control flow to normal after a caught stack overflow, on the thread
/// that overflowed. On Windows the spent guard page must be re-armed or the
/// next overflow on this thread would be an unrecoverable access violation;
/// POSIX guard pages are permanent PROT_NONE mappings and need no re-arming.
pub fn restoreStackGuardAfterOverflow() void {
    if (comptime supports_windows_exceptions) {
        const crt = struct {
            extern "c" fn _resetstkoflw() c_int;
        };
        _ = crt._resetstkoflw();
    }
}

fn takeStackOverflowRecovery() ?*const StackOverflowRecovery {
    const recovery = stack_overflow_recovery orelse return null;
    // One-shot: the boundary that registered this route restores the previous
    // route in its deinit; clearing here keeps a fault inside the escape path
    // itself from looping back into the handler forever.
    stack_overflow_recovery = null;
    return recovery;
}

const is_darwin = builtin.os.tag.isDarwin();

/// Layouts mirroring the darwin signal frame (see the macOS `_mcontext.h` and
/// `_ucontext.h` headers). Only the fields the escape path rewrites are named.
const DarwinMcontext = if (builtin.cpu.arch == .aarch64) extern struct {
    far: u64 align(16),
    esr: u64,
    x: [30]u64,
    lr: u64,
    sp: u64,
    pc: u64,
} else if (builtin.cpu.arch == .x86_64) extern struct {
    trapno: u16,
    cpu: u16,
    err: u32,
    faultvaddr: u64,
    rax: u64,
    rbx: u64,
    rcx: u64,
    rdx: u64,
    rdi: u64,
    rsi: u64,
    rbp: u64,
    rsp: u64,
    r8: u64,
    r9: u64,
    r10: u64,
    r11: u64,
    r12: u64,
    r13: u64,
    r14: u64,
    r15: u64,
    rip: u64,
} else void;

const DarwinUcontext = extern struct {
    onstack: i32,
    sigmask: if (supports_posix_signals) std.c.sigset_t else u32,
    stack: if (supports_posix_signals) std.c.stack_t else usize,
    link: ?*anyopaque,
    mcsize: u64,
    mcontext: *DarwinMcontext,
};

threadlocal var pending_escape_recovery: ?*const StackOverflowRecovery = null;

fn escapeTrampoline() callconv(.c) noreturn {
    const recovery = pending_escape_recovery orelse exitFromFaultHandler(134);
    pending_escape_recovery = null;
    recovery.escape(recovery.context);
}

/// On darwin, a longjmp straight out of a signal handler leaves this thread's
/// signal mask and alternate-stack state stuck, so escape by rewriting the
/// interrupted thread state instead: the handler returns normally, sigreturn
/// restores the mask and clears the alternate-stack flag, and execution
/// resumes at `escapeTrampoline` on the (now idle) alternate stack memory,
/// which longjmps from an ordinary context. Returns false when the signal
/// context is unavailable so the caller can fall through to process exit.
fn redirectDarwinContextToEscape(context: ?*anyopaque, recovery: *const StackOverflowRecovery) bool {
    if (comptime !is_darwin or DarwinMcontext == void) return false;
    const raw_context = context orelse return false;
    const uc: *DarwinUcontext = @ptrCast(@alignCast(raw_context));
    pending_escape_recovery = recovery;
    const landing_top = @intFromPtr(&thread_alt_stack_storage) + ALT_STACK_SIZE;
    if (comptime builtin.cpu.arch == .aarch64) {
        uc.mcontext.pc = @intFromPtr(&escapeTrampoline);
        uc.mcontext.sp = landing_top & ~@as(usize, 0xf);
        uc.mcontext.lr = 0;
        return true;
    } else if (comptime builtin.cpu.arch == .x86_64) {
        uc.mcontext.rip = @intFromPtr(&escapeTrampoline);
        // Land as if a call had just pushed a return address, the stack
        // alignment every x86_64 function prologue assumes.
        uc.mcontext.rsp = (landing_top & ~@as(usize, 0xf)) - 8;
        return true;
    } else {
        return false;
    }
}

/// The id of the thread writing a crash report, or 0 while no thread is.
var crash_reporter: std.atomic.Value(std.Thread.Id) = .init(0);

/// Claim the crash report for the calling thread, which then writes the
/// report and ends the process. Returns only to the claiming thread. A fault
/// in the report itself ends the process at once with `exit_code`, the code
/// the report would have exited with. A thread that faults while another
/// thread is reporting (every worker of a parallel link hits the same bad
/// mapping at once) sleeps until that thread ends the process, so the report
/// is neither interleaved nor cut short, and no thread runs the reporting
/// code on top of another's run of it.
fn claimCrashReport(exit_code: u8) void {
    const me = std.Thread.getCurrentId();
    const reporter = crash_reporter.cmpxchgStrong(0, me, .acq_rel, .acquire) orelse return;
    if (reporter == me) exitFromFaultHandler(exit_code);
    while (true) {
        const forever: std.c.timespec = .{ .sec = std.math.maxInt(i32), .nsec = 0 };
        _ = std.c.nanosleep(&forever, null);
    }
}

fn unblockFaultSignals() void {
    if (comptime !supports_posix_signals) return;
    var set = posix.sigemptyset();
    posix.sigaddset(&set, posix.SIG.SEGV);
    posix.sigaddset(&set, posix.SIG.BUS);
    posix.sigprocmask(posix.SIG.UNBLOCK, &set, null);
}

/// Called when the handler identifies a stack overflow.
pub const StackOverflowCallback = *const fn () noreturn;
/// Called when the handler identifies a non-stack memory access violation.
/// Targets with debug unwind support receive the interrupted CPU context.
pub const AccessViolationContext = if (std.debug.cpu_context.Native == noreturn)
    void
else
    ?std.debug.CpuContextPtr;
/// Called with the fault address and optional interrupted CPU context.
pub const AccessViolationCallback = *const fn (fault_addr: usize, context: AccessViolationContext) noreturn;
/// Called when the handler identifies an arithmetic exception.
pub const ArithmeticErrorCallback = *const fn () noreturn;

/// Crash callbacks used by process-wide handlers.
pub const Callbacks = struct {
    stack_overflow: StackOverflowCallback,
    access_violation: AccessViolationCallback,
    arithmetic_error: ArithmeticErrorCallback,
};

fn stackPointerFromSignalContext(context: ?*anyopaque) ?usize {
    if (comptime is_darwin) {
        if (comptime DarwinMcontext == void) return null;
        const raw_context = context orelse return null;
        const uc: *const DarwinUcontext = @ptrCast(@alignCast(raw_context));
        if (comptime builtin.cpu.arch == .aarch64) {
            return @intCast(uc.mcontext.sp);
        } else if (comptime builtin.cpu.arch == .x86_64) {
            return @intCast(uc.mcontext.rsp);
        } else {
            return null;
        }
    }
    // zig 0.16 no longer exposes posix.ucontext_t / posix.REG, so for Linux we
    // read the faulting stack pointer from a locally-declared ucontext layout
    // (the kernel signal-frame ABI). For other arches/OSes we return null and
    // memory_fault.classifyFault falls back to the faulting address (guard-page check).
    if (comptime builtin.os.tag != .linux) return null;
    const raw_context = context orelse return null;
    switch (comptime builtin.cpu.arch) {
        .x86_64 => {
            // Linux x86_64 ucontext_t / mcontext_t; RSP is gregs[15] (REG_RSP).
            const stack_t = extern struct { ss_sp: ?*anyopaque, ss_flags: i32, ss_size: usize };
            const mcontext_t = extern struct { gregs: [23]u64, fpregs: ?*anyopaque, reserved1: [8]u64 };
            const ucontext_t = extern struct {
                uc_flags: u64,
                uc_link: ?*anyopaque,
                uc_stack: stack_t,
                uc_mcontext: mcontext_t,
            };
            // The kernel's byte offsets of uc_mcontext and of the saved stack pointer.
            comptime {
                std.debug.assert(@offsetOf(ucontext_t, "uc_mcontext") == 40);
                std.debug.assert(@offsetOf(ucontext_t, "uc_mcontext") + @offsetOf(mcontext_t, "gregs") + 15 * @sizeOf(u64) == 160);
            }
            const uc: *const ucontext_t = @ptrCast(@alignCast(raw_context));
            return @intCast(uc.uc_mcontext.gregs[15]);
        },
        .aarch64 => {
            // Linux aarch64 ucontext_t; uc_sigmask precedes uc_mcontext, which
            // holds fault_address, regs[31], then sp.
            //
            // uc_mcontext (the kernel's struct sigcontext) is 16-byte aligned:
            // its trailing FP/SIMD __reserved area is __aligned__(16). That
            // alignment inserts 8 bytes of padding after the 1024-bit uc_sigmask,
            // so uc_mcontext must be modeled as a 16-aligned struct rather than
            // flattened—otherwise every field shifts 8 bytes early and `sp`
            // lands on regs[30] (the link register). The trailing 16-aligned
            // reserved field reproduces that alignment (mirrors std's mcontext_t).
            const stack_t = extern struct { ss_sp: ?*anyopaque, ss_flags: i32, ss_size: usize };
            const mcontext_t = extern struct {
                fault_address: u64,
                regs: [31]u64,
                sp: u64,
                pc: u64,
                pstate: u64,
                reserved: [256 * 16]u8 align(16),
            };
            const ucontext_t = extern struct {
                uc_flags: u64,
                uc_link: ?*anyopaque,
                uc_stack: stack_t,
                uc_sigmask: [16]u64,
                uc_mcontext: mcontext_t,
            };
            // The kernel's byte offsets of uc_mcontext and of the saved stack pointer.
            comptime {
                std.debug.assert(@offsetOf(ucontext_t, "uc_mcontext") == 176);
                std.debug.assert(@offsetOf(ucontext_t, "uc_mcontext") + @offsetOf(mcontext_t, "sp") == 432);
            }
            const uc: *const ucontext_t = @ptrCast(@alignCast(raw_context));
            return @intCast(uc.uc_mcontext.sp);
        },
        .arm => {
            // Linux arm ucontext_t; uc_mcontext (the kernel's struct
            // sigcontext) follows uc_stack directly, and uc_sigmask comes
            // after it.
            const stack_t = extern struct { ss_sp: ?*anyopaque, ss_flags: i32, ss_size: usize };
            const mcontext_t = extern struct {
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
            const ucontext_t = extern struct {
                uc_flags: u32,
                uc_link: ?*anyopaque,
                uc_stack: stack_t,
                uc_mcontext: mcontext_t,
            };
            // The kernel's byte offsets of uc_mcontext and of the saved stack pointer.
            comptime {
                std.debug.assert(@offsetOf(ucontext_t, "uc_mcontext") == 20);
                std.debug.assert(@offsetOf(ucontext_t, "uc_mcontext") + @offsetOf(mcontext_t, "sp") == 84);
            }
            const uc: *const ucontext_t = @ptrCast(@alignCast(raw_context));
            return @intCast(uc.uc_mcontext.sp);
        },
        .ez80,
        .m88k,
        .spork8,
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
        => return null,
    }
}

/// Install crash handling for the current thread.
///
/// POSIX signal actions are process-wide, but the alternate signal stack and
/// stack bounds are per-thread. Call this from each thread before it runs work
/// that should produce Roc's crash messages.
pub fn installForCurrentThread(callbacks: Callbacks) bool {
    if (comptime supports_windows_exceptions) {
        return installWindows(callbacks);
    }

    if (comptime !supports_posix_signals) {
        return false;
    }

    if (!current_thread_installed) {
        const bounds = queryCurrentThreadStackBounds() orelse return false;
        thread_stack_bounds = bounds;
        // Touch the escape slot now so its thread-local storage is fully
        // materialized before a signal handler ever reads or writes it.
        pending_escape_recovery = null;

        var alt_stack = posix.stack_t{
            .sp = &thread_alt_stack_storage,
            .flags = 0,
            .size = ALT_STACK_SIZE,
        };
        posix.sigaltstack(&alt_stack, null) catch return false;

        current_thread_installed = true;
    }

    return installPosixProcessHandlers(callbacks);
}

/// Return the installed current-thread stack bounds for unit tests.
pub fn currentThreadStackBoundsForTest() ?StackBounds {
    return thread_stack_bounds;
}

/// Make `bounds` the stack the fault handler classifies the current thread's
/// faults against, and return the bounds it replaces. A thread that switches
/// to another stack passes that stack's bounds while it runs there and
/// restores the returned bounds when it switches back.
pub fn swapCurrentThreadStackBounds(bounds: ?StackBounds) ?StackBounds {
    const previous = thread_stack_bounds;
    thread_stack_bounds = bounds;
    return previous;
}

fn installPosixProcessHandlers(callbacks: Callbacks) bool {
    while (!install_mutex.tryLock()) {}
    defer install_mutex.unlock();

    storeCallbacks(callbacks);

    // Reassert the actions on every call instead of installing them once.
    // Signal dispositions are process-wide, and LLVM claims SIGSEGV/SIGBUS for
    // itself (Support/Unix/Signals.inc `RegisterHandlers`) the first time
    // codegen asks it to clean a file up on a crash, which happens after this
    // process installed its own. LLVM registers with SA_RESETHAND, so once a
    // Roc stack overflow reaches its handler the kernel has already reset the
    // disposition to SIG_DFL; a second thread faulting inside that window
    // takes the whole process down with an unhandled SIGBUS and no report.
    // Callers reach this immediately before running Roc code (each parallel
    // test worker calls it as it starts), so re-asserting here keeps this
    // process's handlers authoritative for the code that needs them.

    const segv_action = posix.Sigaction{
        .handler = .{ .sigaction = handleSegvSignal },
        .mask = posix.sigemptyset(),
        .flags = posix.SA.SIGINFO | posix.SA.ONSTACK,
    };

    posix.sigaction(posix.SIG.SEGV, &segv_action, null);
    posix.sigaction(posix.SIG.BUS, &segv_action, null);

    const fpe_action = posix.Sigaction{
        .handler = .{ .sigaction = handleFpeSignal },
        .mask = posix.sigemptyset(),
        .flags = posix.SA.SIGINFO | posix.SA.ONSTACK,
    };

    posix.sigaction(posix.SIG.FPE, &fpe_action, null);

    return true;
}

/// Per-thread (and per-fiber) guarantee reserved so EXCEPTION_STACK_OVERFLOW
/// can dispatch. Without this, an overflow on a worker thread takes the
/// process down before any handler runs—the OS only reserves a guarantee for
/// the main thread. 32 KB is well below the default 1 MB stack and large
/// enough to host our minimal handler frame.
pub const windows_stack_guarantee: ULONG = 32 * 1024;

fn installWindows(callbacks: Callbacks) bool {
    while (!install_mutex.tryLock()) {}
    defer install_mutex.unlock();

    storeCallbacks(callbacks);

    if (!process_handlers_installed) {
        // Vectored handlers get first-chance dispatch and run even when
        // SetUnhandledExceptionFilter is preempted (e.g. by a debugger or
        // CRT-installed filter). Keep the legacy filter as a backstop.
        _ = AddVectoredExceptionHandler(1, handleExceptionWindows);
        _ = SetUnhandledExceptionFilter(handleExceptionWindows);
        process_handlers_installed = true;
    }

    if (!current_thread_installed) {
        var guarantee: ULONG = windows_stack_guarantee;
        _ = SetThreadStackGuarantee(&guarantee);
        current_thread_installed = true;
    }
    return true;
}

fn handleExceptionWindows(exception_info: *EXCEPTION_POINTERS) callconv(.winapi) LONG {
    const exception_code = exception_info.ExceptionRecord.ExceptionCode;

    const is_stack_overflow = exception_code == EXCEPTION_STACK_OVERFLOW;
    const is_access_violation = exception_code == EXCEPTION_ACCESS_VIOLATION;
    const is_arithmetic_error =
        exception_code == EXCEPTION_INT_DIVIDE_BY_ZERO or exception_code == EXCEPTION_INT_OVERFLOW;

    if (!is_stack_overflow and !is_access_violation and !is_arithmetic_error) {
        return EXCEPTION_CONTINUE_SEARCH;
    }

    if (is_stack_overflow) {
        if (takeStackOverflowRecovery()) |recovery| {
            if (comptime std.debug.cpu_context.Native != noreturn) if (recovery.capture) |capture| {
                if (faultFrame(std.debug.cpu_context.fromWindowsContext(@ptrCast(@alignCast(exception_info.ContextRecord))))) |frame|
                    capture(recovery.context, frame);
            };
            recovery.escape(recovery.context);
        }
        if (stackOverflowCallback()) |callback| callback();
        _ = TerminateProcess(GetCurrentProcess(), 134);
        @trap();
    }

    if (is_arithmetic_error) {
        if (arithmeticErrorCallback()) |callback| callback();
        ExitProcess(136);
    }

    if (accessViolationCallback()) |callback| {
        const fault_addr = exception_info.ExceptionRecord.ExceptionInformation[1];
        if (comptime AccessViolationContext == void) {
            callback(fault_addr, {});
        } else {
            callback(fault_addr, null);
        }
    }
    ExitProcess(139);
}

fn handleSegvSignal(_: posix.SIG, info: *const posix.siginfo_t, context: ?*anyopaque) callconv(.c) void {
    const fault_addr = getFaultAddress(info);
    const stack_pointer = stackPointerFromSignalContext(context);

    switch (memory_fault.classifyFault(fault_addr, stack_pointer, thread_stack_bounds)) {
        .stack_overflow => {
            if (takeStackOverflowRecovery()) |recovery| {
                if (recovery.capture) |capture| {
                    if (posixFaultFrame(context)) |frame| capture(recovery.context, frame);
                }
                if (comptime is_darwin) {
                    if (redirectDarwinContextToEscape(context, recovery)) return;
                }
                // The kernel blocked SIGSEGV/SIGBUS for the duration of this
                // handler; the escape longjmps out instead of returning, so
                // unblock them here or the next fault on this thread would
                // kill the process outright.
                unblockFaultSignals();
                recovery.escape(recovery.context);
            }
            claimCrashReport(134);
            if (stackOverflowCallback()) |callback| callback();
            exitFromFaultHandler(134);
        },
        .access_violation => {
            claimCrashReport(139);
            if (accessViolationCallback()) |callback| {
                if (comptime AccessViolationContext == void) {
                    callback(fault_addr, {});
                } else {
                    var cpu_context = std.debug.cpu_context.fromPosixSignalContext(context);
                    callback(fault_addr, if (cpu_context) |*ctx| ctx else null);
                }
            }
            exitFromFaultHandler(139);
        },
    }
}

fn handleFpeSignal(_: posix.SIG, _: *const posix.siginfo_t, _: ?*anyopaque) callconv(.c) void {
    claimCrashReport(136);
    if (arithmeticErrorCallback()) |callback| callback();
    exitFromFaultHandler(136);
}

fn getFaultAddress(info: *const posix.siginfo_t) usize {
    if (comptime builtin.os.tag == .linux) {
        return @intFromPtr(info.fields.sigfault.addr);
    } else if (comptime builtin.os.tag == .macos or
        builtin.os.tag == .ios or
        builtin.os.tag == .tvos or
        builtin.os.tag == .watchos or
        builtin.os.tag == .visionos or
        builtin.os.tag == .freebsd or
        builtin.os.tag == .dragonfly)
    {
        return @intFromPtr(info.addr);
    } else if (comptime builtin.os.tag == .openbsd) {
        return @intFromPtr(info.data.fault.addr);
    } else if (comptime builtin.os.tag == .netbsd) {
        return @intFromPtr(info.info.reason.fault.addr);
    } else {
        return 0;
    }
}

fn queryCurrentThreadStackBounds() ?StackBounds {
    if (comptime builtin.os.tag == .macos or
        builtin.os.tag == .ios or
        builtin.os.tag == .tvos or
        builtin.os.tag == .watchos or
        builtin.os.tag == .visionos)
    {
        const darwin = struct {
            extern "c" fn pthread_get_stackaddr_np(thread: std.c.pthread_t) ?*anyopaque;
            extern "c" fn pthread_get_stacksize_np(thread: std.c.pthread_t) usize;
        };

        const high_ptr = darwin.pthread_get_stackaddr_np(std.c.pthread_self()) orelse return null;
        const high = @intFromPtr(high_ptr);
        const size = darwin.pthread_get_stacksize_np(std.c.pthread_self());
        if (size == 0 or high <= size) return null;

        return StackBounds.init(high - size, high, std.heap.pageSize(), null, null);
    }

    if (comptime builtin.os.tag == .linux) {
        const linux = struct {
            extern "c" fn pthread_getattr_np(thread: std.c.pthread_t, attr: *std.c.pthread_attr_t) c_int;
            extern "c" fn pthread_attr_getstack(attr: *const std.c.pthread_attr_t, stackaddr: *?*anyopaque, stacksize: *usize) c_int;
            extern "c" fn pthread_attr_getguardsize(attr: *const std.c.pthread_attr_t, guardsize: *usize) c_int;
        };

        var attr: std.c.pthread_attr_t = undefined;
        if (std.c.pthread_attr_init(&attr) != .SUCCESS) return null;
        defer _ = std.c.pthread_attr_destroy(&attr);

        if (linux.pthread_getattr_np(std.c.pthread_self(), &attr) != 0) return null;

        var stack_addr: ?*anyopaque = null;
        var stack_size: usize = 0;
        if (linux.pthread_attr_getstack(&attr, &stack_addr, &stack_size) != 0) return null;

        const low_ptr = stack_addr orelse return null;
        const low = @intFromPtr(low_ptr);
        if (stack_size == 0) return null;

        var guard_size: usize = 0;
        const has_guard = linux.pthread_attr_getguardsize(&attr, &guard_size) == 0 and guard_size > 0 and low >= guard_size;
        const guard_low: ?usize = if (has_guard) low - guard_size else null;
        const guard_high: ?usize = if (has_guard) low else null;

        return StackBounds.init(low, low + stack_size, std.heap.pageSize(), guard_low, guard_high);
    }

    return null;
}

test "installForCurrentThread reasserts handlers another library replaced" {
    // Regression test: LLVM's Support/Unix/Signals.inc claims SIGSEGV/SIGBUS
    // for itself during codegen, with SA_RESETHAND. When that registration
    // stood, a Roc stack overflow in an optimized `roc test` run reached a
    // SIG_DFL disposition and killed the process outright ("Process crashed
    // with signal .BUS") instead of being reported as the test's failure.
    // Installing must therefore reassert this process's actions, not skip the
    // work because some earlier call already installed them.
    if (comptime !supports_posix_signals) return error.SkipZigTest;

    const callbacks = Callbacks{
        .stack_overflow = struct {
            fn callback() noreturn {
                std.process.exit(134);
            }
        }.callback,
        .access_violation = struct {
            fn callback(_: usize, _: AccessViolationContext) noreturn {
                std.process.exit(139);
            }
        }.callback,
        .arithmetic_error = struct {
            fn callback() noreturn {
                std.process.exit(136);
            }
        }.callback,
    };

    try std.testing.expect(installForCurrentThread(callbacks));

    // Stand in for LLVM's registration, flags included.
    const intruder = posix.Sigaction{
        .handler = .{ .sigaction = struct {
            fn handler(_: posix.SIG, _: *const posix.siginfo_t, _: ?*anyopaque) callconv(.c) void {}
        }.handler },
        .mask = posix.sigemptyset(),
        .flags = posix.SA.SIGINFO | posix.SA.ONSTACK | posix.SA.RESETHAND | posix.SA.NODEFER,
    };
    for ([_]posix.SIG{ posix.SIG.SEGV, posix.SIG.BUS, posix.SIG.FPE }) |sig| {
        posix.sigaction(sig, &intruder, null);
    }

    try std.testing.expect(installForCurrentThread(callbacks));

    for ([_]posix.SIG{ posix.SIG.SEGV, posix.SIG.BUS }) |sig| {
        var current: posix.Sigaction = undefined;
        posix.sigaction(sig, null, &current);
        try std.testing.expectEqual(
            @intFromPtr(&handleSegvSignal),
            @intFromPtr(current.handler.sigaction),
        );
    }

    var fpe: posix.Sigaction = undefined;
    posix.sigaction(posix.SIG.FPE, null, &fpe);
    try std.testing.expectEqual(@intFromPtr(&handleFpeSignal), @intFromPtr(fpe.handler.sigaction));
}

test "installForCurrentThread records current stack bounds" {
    if (comptime !supports_posix_signals and !supports_windows_exceptions) {
        return error.SkipZigTest;
    }

    const callbacks = Callbacks{
        .stack_overflow = struct {
            fn callback() noreturn {
                std.process.exit(134);
            }
        }.callback,
        .access_violation = struct {
            fn callback(_: usize, _: AccessViolationContext) noreturn {
                std.process.exit(139);
            }
        }.callback,
        .arithmetic_error = struct {
            fn callback() noreturn {
                std.process.exit(136);
            }
        }.callback,
    };

    try std.testing.expect(installForCurrentThread(callbacks));

    if (comptime supports_posix_signals) {
        const bounds = currentThreadStackBoundsForTest() orelse return error.TestUnexpectedResult;
        try std.testing.expect(bounds.low < bounds.high);
    }
}

test "a fault's frame is known on every CPU that runs generated code natively" {
    if (comptime !supports_posix_signals) return error.SkipZigTest;
    const arch = builtin.cpu.arch;
    if (comptime arch != .x86_64 and arch != .aarch64 and arch != .arm) return error.SkipZigTest;

    const bounds = currentThreadStackBoundsForTest() orelse return error.TestUnexpectedResult;
    const cpu = std.debug.cpu_context.Native.current();
    const frame = faultFrame(cpu) orelse return error.NoFaultFrame;
    try std.testing.expect(frame.low >= bounds.low and frame.low < bounds.high);
    try std.testing.expect(frame.fp >= frame.low and frame.fp < bounds.high);
}
