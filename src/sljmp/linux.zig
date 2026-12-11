//! Linux implementation of setjmp/longjmp using naked functions.

const std = @import("std");
const builtin = @import("builtin");

const Impl = if (builtin.cpu.arch == .x86_64)
    X86_64
else if (builtin.cpu.arch == .aarch64)
    AArch64
else if (builtin.cpu.arch == .arm)
    Arm
else
    @compileError("Unsupported Linux architecture for setjmp/longjmp");

/// Architecture-specific buffer that stores the machine state for setjmp/longjmp.
pub const JmpBuf = Impl.JmpBuf;

/// Saves the current execution context in `env` and returns 0 on the initial call.
pub inline fn setjmp(env: *JmpBuf) c_int {
    return Impl.setjmp(env);
}

/// Restores `env` and resumes as if `setjmp` returned `val`, or 1 when `val` is 0.
pub inline fn longjmp(env: *JmpBuf, val: c_int) noreturn {
    Impl.longjmp(env, val);
}

const X86_64 = struct {
    const Self = @This();

    /// Linux x86_64 SysV state: RBX, RBP, R12-R15, RSP, RIP.
    pub const JmpBuf = [8]u64;

    fn setjmpImpl() callconv(.naked) void {
        asm volatile (
            \\movq %%rbx, 0x00(%%rdi)
            \\movq %%rbp, 0x08(%%rdi)
            \\movq %%r12, 0x10(%%rdi)
            \\movq %%r13, 0x18(%%rdi)
            \\movq %%r14, 0x20(%%rdi)
            \\movq %%r15, 0x28(%%rdi)
            \\leaq 0x08(%%rsp), %%rdx
            \\movq %%rdx, 0x30(%%rdi)
            \\movq (%%rsp), %%rdx
            \\movq %%rdx, 0x38(%%rdi)
            \\xorl %%eax, %%eax
            \\ret
        );
    }

    fn longjmpImpl() callconv(.naked) void {
        asm volatile (
            \\movl %%esi, %%eax
            \\testl %%eax, %%eax
            \\jnz 1f
            \\movl $1, %%eax
            \\1:
            \\movq 0x00(%%rdi), %%rbx
            \\movq 0x08(%%rdi), %%rbp
            \\movq 0x10(%%rdi), %%r12
            \\movq 0x18(%%rdi), %%r13
            \\movq 0x20(%%rdi), %%r14
            \\movq 0x28(%%rdi), %%r15
            \\movq 0x30(%%rdi), %%rsp
            \\jmpq *0x38(%%rdi)
        );
    }

    const setjmpFn: *const fn (*Self.JmpBuf) callconv(.c) c_int = @ptrCast(&setjmpImpl);
    const longjmpFn: *const fn (*Self.JmpBuf, c_int) callconv(.c) noreturn = @ptrCast(&longjmpImpl);

    pub inline fn setjmp(env: *Self.JmpBuf) c_int {
        return setjmpFn(env);
    }

    pub inline fn longjmp(env: *Self.JmpBuf, val: c_int) noreturn {
        longjmpFn(env, val);
    }
};

const AArch64 = struct {
    const Self = @This();

    /// Linux AArch64 state: X19-X30, SP, and D8-D15.
    pub const JmpBuf = [22]u64;

    fn setjmpImpl() callconv(.naked) void {
        asm volatile (
            \\stp x19, x20, [x0, #0]
            \\stp x21, x22, [x0, #16]
            \\stp x23, x24, [x0, #32]
            \\stp x25, x26, [x0, #48]
            \\stp x27, x28, [x0, #64]
            \\stp x29, x30, [x0, #80]
            \\mov x2, sp
            \\str x2, [x0, #104]
            \\stp d8, d9, [x0, #112]
            \\stp d10, d11, [x0, #128]
            \\stp d12, d13, [x0, #144]
            \\stp d14, d15, [x0, #160]
            \\mov w0, #0
            \\ret
        );
    }

    fn longjmpImpl() callconv(.naked) void {
        asm volatile (
            \\cmp w1, #0
            \\csinc w1, w1, wzr, ne
            \\ldp x19, x20, [x0, #0]
            \\ldp x21, x22, [x0, #16]
            \\ldp x23, x24, [x0, #32]
            \\ldp x25, x26, [x0, #48]
            \\ldp x27, x28, [x0, #64]
            \\ldp x29, x30, [x0, #80]
            \\ldr x2, [x0, #104]
            \\mov sp, x2
            \\ldp d8, d9, [x0, #112]
            \\ldp d10, d11, [x0, #128]
            \\ldp d12, d13, [x0, #144]
            \\ldp d14, d15, [x0, #160]
            \\mov w0, w1
            \\ret
        );
    }

    const setjmpFn: *const fn (*Self.JmpBuf) callconv(.c) c_int = @ptrCast(&setjmpImpl);
    const longjmpFn: *const fn (*Self.JmpBuf, c_int) callconv(.c) noreturn = @ptrCast(&longjmpImpl);

    pub inline fn setjmp(env: *Self.JmpBuf) c_int {
        return setjmpFn(env);
    }

    pub inline fn longjmp(env: *Self.JmpBuf, val: c_int) noreturn {
        longjmpFn(env, val);
    }
};

const Arm = struct {
    const Self = @This();

    /// Linux AAPCS32 hard-float state: R4-R11, SP and LR, then D8-D15.
    pub const JmpBuf = [26]u32;

    fn setjmpImpl() callconv(.naked) void {
        // SP in an STM/LDM register list is deprecated in ARM state, so it
        // goes through R12, which a call may change anyway.
        asm volatile (
            \\mov r12, sp
            \\stmia r0!, {r4-r11, r12, lr}
            \\vstmia r0, {d8-d15}
            \\mov r0, #0
            \\bx lr
        );
    }

    fn longjmpImpl() callconv(.naked) void {
        asm volatile (
            \\movs r2, r1
            \\moveq r2, #1
            \\ldmia r0!, {r4-r11, r12, lr}
            \\vldmia r0, {d8-d15}
            \\mov sp, r12
            \\mov r0, r2
            \\bx lr
        );
    }

    const setjmpFn: *const fn (*Self.JmpBuf) callconv(.c) c_int = @ptrCast(&setjmpImpl);
    const longjmpFn: *const fn (*Self.JmpBuf, c_int) callconv(.c) noreturn = @ptrCast(&longjmpImpl);

    pub inline fn setjmp(env: *Self.JmpBuf) c_int {
        return setjmpFn(env);
    }

    pub inline fn longjmp(env: *Self.JmpBuf, val: c_int) noreturn {
        longjmpFn(env, val);
    }

    /// Test helper: puts known values in r4-r11 and d8-d15, calls
    /// `setjmp_fn(env)`, sets those registers to zero and calls
    /// `longjmp_fn(env, 1)`, then returns a mask of what came back wrong
    /// (bit 0: setjmp's second return value, bits 4-11: r4-r11, bits 16-31:
    /// the low and high words of d8-d15). Its own callee-saved registers are
    /// saved and restored around all of it.
    fn checkRestoreImpl() callconv(.naked) void {
        // r0 = env, r1 = setjmp_fn, r2 = longjmp_fn. Ten pushed words and
        // eight pushed D registers keep sp 8-byte aligned, as does the
        // 8-byte area holding env and longjmp_fn.
        asm volatile (
            \\push {r4-r12, lr}
            \\vpush {d8-d15}
            \\sub sp, sp, #8
            \\str r0, [sp]
            \\str r2, [sp, #4]
            \\.irp n, 4, 5, 6, 7, 8, 9, 10, 11
            \\movw r\n, #\n
            \\movt r\n, #0xc0de
            \\.endr
            \\.irp n, 8, 9, 10, 11, 12, 13, 14, 15
            \\movw r2, #\n
            \\movt r2, #0xd000
            \\movw r3, #\n
            \\movt r3, #0xd100
            \\vmov d\n, r2, r3
            \\.endr
            \\blx r1
            \\cmp r0, #0
            \\bne 1f
            \\mov r2, #0
            \\mov r3, #0
            \\.irp n, 4, 5, 6, 7, 8, 9, 10, 11
            \\mov r\n, #0
            \\.endr
            \\.irp n, 8, 9, 10, 11, 12, 13, 14, 15
            \\vmov d\n, r2, r3
            \\.endr
            \\ldr r0, [sp]
            \\mov r1, #1
            \\ldr r12, [sp, #4]
            \\blx r12
            \\1:
            \\mov r1, #0
            \\cmp r0, #1
            \\orrne r1, r1, #1
            \\.irp n, 4, 5, 6, 7, 8, 9, 10, 11
            \\movw r2, #\n
            \\movt r2, #0xc0de
            \\cmp r\n, r2
            \\orrne r1, r1, #(1 << \n)
            \\.endr
            \\.irp n, 8, 9, 10, 11, 12, 13, 14, 15
            \\vmov r2, r3, d\n
            \\movw r12, #\n
            \\movt r12, #0xd000
            \\cmp r2, r12
            \\orrne r1, r1, #(1 << (\n + 8))
            \\movw r12, #\n
            \\movt r12, #0xd100
            \\cmp r3, r12
            \\orrne r1, r1, #(1 << (\n + 16))
            \\.endr
            \\mov r0, r1
            \\add sp, sp, #8
            \\vpop {d8-d15}
            \\pop {r4-r12, pc}
        );
    }

    const checkRestore: *const fn (*Self.JmpBuf, @TypeOf(setjmpFn), @TypeOf(longjmpFn)) callconv(.c) u32 = @ptrCast(&checkRestoreImpl);
};

test "setjmp returns 0 on first call" {
    var buf: JmpBuf = undefined;
    const result = setjmp(&buf);
    try std.testing.expectEqual(@as(c_int, 0), result);
}

test "setjmp/longjmp basic functionality" {
    var buf: JmpBuf = undefined;
    var longjmp_called = false;

    const result = setjmp(&buf);
    if (result == 0) {
        longjmp(&buf, 42);
    } else {
        longjmp_called = true;
        try std.testing.expectEqual(@as(c_int, 42), result);
    }

    try std.testing.expect(longjmp_called);
}

test "longjmp with value 0 returns 1" {
    var buf: JmpBuf = undefined;

    const result = setjmp(&buf);
    if (result == 0) {
        longjmp(&buf, 0);
    } else {
        try std.testing.expectEqual(@as(c_int, 1), result);
    }
}

/// Fills a frame at each level of a recursion, then jumps back to `env` from
/// the deepest one. The floats live in memory, so they only fill frames; the
/// arm-only test "longjmp restores the callee-saved registers setjmp saved"
/// checks that d8-d15 come back.
noinline fn clobberAndJump(env: *JmpBuf, depth: u32) void {
    var floats: [8]f64 = undefined;
    for (&floats, 0..) |*f, i| f.* = @floatFromInt(depth * 100 + i);
    std.mem.doNotOptimizeAway(&floats);
    if (depth == 0) longjmp(env, 7);
    clobberAndJump(env, depth - 1);
    std.mem.doNotOptimizeAway(&floats);
}

test "longjmp out of nested calls returns to setjmp with its frame intact" {
    var buf: JmpBuf = undefined;
    // Read back after the jump, so the stack pointer must be restored.
    var kept_int: u32 = 0x1234_5678;
    std.mem.doNotOptimizeAway(&kept_int);
    const result = setjmp(&buf);
    if (result == 0) {
        clobberAndJump(&buf, 5);
        return error.TestUnexpectedResult;
    }
    try std.testing.expectEqual(@as(c_int, 7), result);
    try std.testing.expectEqual(@as(u32, 0x1234_5678), kept_int);
}

test "longjmp restores the callee-saved registers setjmp saved" {
    if (comptime builtin.cpu.arch != .arm) return error.SkipZigTest;
    var buf: JmpBuf = undefined;
    try std.testing.expectEqual(@as(u32, 0), Arm.checkRestore(&buf, Arm.setjmpFn, Arm.longjmpFn));
}
