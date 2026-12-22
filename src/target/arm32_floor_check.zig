//! The startup check that an arm32 Linux process runs on the CPU floor:
//! ARMv7-A with VFPv3 and NEON (see design.md, "arm32 CPU Floor Check").
//!
//! It runs first in the process, before anything compiled for the floor, so a
//! CPU below it gets a message and exit status 1 instead of SIGILL. It uses
//! only ARMv4T A32 instructions and PC-relative data, because it runs before
//! static-PIE relocation and must run on ARMv6 too.

const std = @import("std");

/// The ELF entry symbol of an arm32 Linux `roc`, set by build.zig. It runs the
/// check and then libc's `_start`.
pub const roc_entry_symbol = "roc_arm32_entry";

/// Which program the message names.
pub const Program = enum { roc, app };

/// The first two lines of the message, which name the program.
fn heading(program: Program) []const u8 {
    return switch (program) {
        .roc =>
        \\Error: this CPU can't run roc.
        \\This build of roc needs an ARMv7-A CPU with VFPv3 and NEON.
        \\
        ,
        .app =>
        \\Error: this CPU can't run this program.
        \\It was built for an ARMv7-A CPU with VFPv3 and NEON.
        \\
        ,
    };
}

const no_neon = "This CPU has no NEON.\n";
const neither = "This CPU has neither VFPv3 nor NEON.\n";
const no_vfpv3 = "This CPU has no VFPv3.\n";
const raspberry_pi = "Every Raspberry Pi has such a CPU, except the Pi 1, Zero and Zero W.\n";

/// The `AT_HWCAP` bits the floor needs. VFPD32 is not one: NEON implies all
/// 32 double registers, and a 64-bit kernel, such as a Raspberry Pi 5's, does
/// not report VFPD32 to a 32-bit process.
const hwcap_neon = std.os.linux.HWCAP.NEON;
const hwcap_vfpv3 = std.os.linux.HWCAP.VFPv3;

/// A32 assembly that reads `AT_HWCAP` from the initial stack and, if the CPU
/// lacks VFPv3 or NEON, writes the message to stderr and exits with status 1.
/// Otherwise it continues after its last line with sp and r0 unchanged and
/// r1 to r3 overwritten. It must be the first code the process runs.
pub fn checkAsm(comptime program: Program) []const u8 {
    return std.fmt.comptimePrint(
        // The stack holds argc, argv and a null, envp and a null, then the
        // auxiliary vector's (type, value) pairs up to an AT_NULL type. A
        // missing AT_HWCAP means no bits.
        \\ldr r1, [sp]
        \\add r1, sp, r1, lsl #2
        \\add r1, r1, #8
        \\.Larm32_floor_envp:
        \\ldr r2, [r1], #4
        \\cmp r2, #0
        \\bne .Larm32_floor_envp
        \\mov r3, #0
        \\.Larm32_floor_auxv:
        \\ldr r2, [r1], #8
        \\cmp r2, #0
        \\beq .Larm32_floor_test
        \\cmp r2, #{[at_hwcap]d}
        \\bne .Larm32_floor_auxv
        \\ldr r3, [r1, #-4]
        \\.Larm32_floor_test:
        \\and r3, r3, #{[both]d}
        \\cmp r3, #{[both]d}
        \\beq .Larm32_floor_ok
        \\adr r1, .Larm32_floor_heading
        \\mov r2, #{[heading_len]d}
        \\bl .Larm32_floor_write
        \\tst r3, #{[vfpv3]d}
        \\adrne r1, .Larm32_floor_no_neon
        \\movne r2, #{[no_neon_len]d}
        \\bne .Larm32_floor_reason
        \\tst r3, #{[neon]d}
        \\adreq r1, .Larm32_floor_neither
        \\moveq r2, #{[neither_len]d}
        \\adrne r1, .Larm32_floor_no_vfpv3
        \\movne r2, #{[no_vfpv3_len]d}
        \\.Larm32_floor_reason:
        \\bl .Larm32_floor_write
        \\adr r1, .Larm32_floor_raspberry_pi
        \\mov r2, #{[raspberry_pi_len]d}
        \\bl .Larm32_floor_write
        \\mov r0, #1
        \\mov r7, #248
        \\svc #0
        \\.Larm32_floor_write:
        \\mov r0, #2
        \\mov r7, #4
        \\svc #0
        \\bx lr
        \\.Larm32_floor_heading:
        \\.ascii "{[heading]f}"
        \\.Larm32_floor_no_neon:
        \\.ascii "{[no_neon]f}"
        \\.Larm32_floor_neither:
        \\.ascii "{[neither]f}"
        \\.Larm32_floor_no_vfpv3:
        \\.ascii "{[no_vfpv3]f}"
        \\.Larm32_floor_raspberry_pi:
        \\.ascii "{[raspberry_pi]f}"
        \\.balign 4
        \\.Larm32_floor_ok:
        \\
    , .{
        .at_hwcap = std.elf.AT.HWCAP,
        .both = hwcap_neon | hwcap_vfpv3,
        .neon = hwcap_neon,
        .vfpv3 = hwcap_vfpv3,
        .heading = std.zig.fmtString(heading(program)),
        .heading_len = heading(program).len,
        .no_neon = std.zig.fmtString(no_neon),
        .no_neon_len = no_neon.len,
        .neither = std.zig.fmtString(neither),
        .neither_len = neither.len,
        .no_vfpv3 = std.zig.fmtString(no_vfpv3),
        .no_vfpv3_len = no_vfpv3.len,
        .raspberry_pi = std.zig.fmtString(raspberry_pi),
        .raspberry_pi_len = raspberry_pi.len,
    });
}

/// `roc`'s ELF entry on arm32 Linux: the check, then libc's `_start`. It
/// branches through a PC-relative word, which needs no run-time relocation
/// and reaches a Thumb `_start` too.
pub fn rocEntry() callconv(.naked) noreturn {
    asm volatile (checkAsm(.roc) ++
            \\ldr r12, .Larm32_floor_start
            \\add r12, pc, r12
            \\bx r12
            \\.Larm32_floor_start:
            \\.word _start - .
    );
}
