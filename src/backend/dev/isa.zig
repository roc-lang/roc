//! The instruction sets the dev backend emits, and the rule for choosing
//! between them.

const std = @import("std");
const builtin = @import("builtin");
const roc_target = @import("roc_target");
const layout = @import("layout");
const RocTarget = roc_target.RocTarget;

/// The instruction set a dev-backend component is instantiated for. Every
/// instruction-set choice in the shared driver (`LirCodeGen`, `FrameBuilder`,
/// `CallingConvention`) is an exhaustive `switch` on this, never `isa == .x`:
/// adding an instruction set then makes each choice a compile error until it
/// has an answer for the new one.
pub const Isa = enum {
    x86_64,
    aarch64,
    /// 32-bit ARM (A32, ARMv7-A with VFPv3-D32), little-endian.
    arm32,
};

/// The instruction set that `target` compiles to in the dev backend, or null
/// when the dev backend has no code generator for it. Both emitters write
/// little-endian code, so big-endian aarch64 is null with the other
/// architectures.
pub fn isaOfOrNull(target: RocTarget) ?Isa {
    return isaOfCpuArch(target.toCpuArch());
}

/// The instruction set of the machine this compiler runs on, when the
/// compiler runs the code it generates there, or null. Read from the CPU
/// architecture itself, not from `RocTarget.detectNative`, which maps an
/// unknown architecture to an x64 target. An arm32 compiler runs none of
/// its code yet: the code generators that run inside the compiler
/// (compile-time evaluation, eval, glue) do not mark the procedures that
/// hold a vector (`vector_procs`), which arm32 compiles to traps.
pub const host: ?Isa = if (isaOfCpuArch(builtin.cpu.arch)) |isa| switch (isa) {
    .x86_64, .aarch64 => isa,
    .arm32 => null,
} else null;

fn isaOfCpuArch(arch: std.Target.Cpu.Arch) ?Isa {
    return switch (roc_target.classifyCpuArch(arch)) {
        .x86_64 => .x86_64,
        .aarch64 => .aarch64,
        .arm => .arm32,
        .aarch64_be, .wasm32, .other => null,
    };
}

/// The instruction set that `target` compiles to in the dev backend. A target
/// without one is a compile error.
pub fn isaOf(comptime target: RocTarget) Isa {
    return comptime isaOfOrNull(target) orelse
        @compileError("the dev backend has no code generator for " ++ @tagName(target));
}

/// What a dev-backend code generator is instantiated for: its instruction set
/// and the calling convention of the code it emits. The generator reads
/// nothing else about its target at compile time, so every `RocTarget` with
/// the same `Abi` shares one instantiation and gets the same machine code;
/// what differs between those targets (object format, symbol names, CPU
/// level) is runtime data the generator's callers pass in.
pub const Abi = enum {
    x86_64_sysv,
    x86_64_windows,
    /// AAPCS64, on every operating system that is neither Apple's nor Windows.
    aarch64_aapcs,
    aarch64_apple,
    aarch64_windows,
    /// AAPCS32 with the VFP variant (hard-float), as on arm-linux-*eabihf.
    arm32_aapcs_vfp,

    pub fn isa(self: Abi) Isa {
        return switch (self) {
            .x86_64_sysv, .x86_64_windows => .x86_64,
            .aarch64_aapcs, .aarch64_apple, .aarch64_windows => .aarch64,
            .arm32_aapcs_vfp => .arm32,
        };
    }

    /// The number of bits in one word of the code this ABI emits: a pointer,
    /// a length, a size, an address.
    pub fn ptrBitWidth(self: Abi) u16 {
        return switch (self) {
            .x86_64_sysv, .x86_64_windows, .aarch64_aapcs, .aarch64_apple, .aarch64_windows => 64,
            .arm32_aapcs_vfp => 32,
        };
    }

    pub fn isWindows(self: Abi) bool {
        return switch (self) {
            .x86_64_windows, .aarch64_windows => true,
            .x86_64_sysv, .aarch64_aapcs, .aarch64_apple, .arm32_aapcs_vfp => false,
        };
    }

    /// Whether the generated code carries AArch64 Branch Target
    /// Identification landing pads (`RocTarget.usesBranchTargetIdentification`):
    /// AAPCS64 code is ELF code, the only kind whose loaders honor BTI.
    pub fn usesBranchTargetIdentification(self: Abi) bool {
        return switch (self) {
            .aarch64_aapcs => true,
            .x86_64_sysv, .x86_64_windows, .aarch64_apple, .aarch64_windows, .arm32_aapcs_vfp => false,
        };
    }

    /// The C ABI the generated code calls and is called through.
    pub fn cAbi(self: Abi) layout.abi.Target {
        return switch (self) {
            .x86_64_sysv => .x86_64_sysv,
            .x86_64_windows => .x86_64_windows,
            .aarch64_aapcs => .aarch64,
            .aarch64_apple => .aarch64_macho,
            .aarch64_windows => .aarch64_windows,
            .arm32_aapcs_vfp => .arm32,
        };
    }
};

/// The code generator instantiation that compiles `target`, or null when the
/// dev backend has none for it.
pub fn abiOfOrNull(target: RocTarget) ?Abi {
    return switch (isaOfOrNull(target) orelse return null) {
        .x86_64 => if (target.isWindows()) .x86_64_windows else .x86_64_sysv,
        .aarch64 => switch (layout.abi.aarch64Target(target.toOsTag())) {
            .aarch64 => .aarch64_aapcs,
            .aarch64_macho => .aarch64_apple,
            .aarch64_windows => .aarch64_windows,
            .x86_64_sysv, .x86_64_windows, .arm32, .wasm32, .wasm32v1, .wasm64 => unreachable, // aarch64Target returns only AArch64 ABIs
        },
        .arm32 => .arm32_aapcs_vfp,
    };
}

/// The code generator instantiation that compiles `target`. A target without
/// one is a compile error.
pub fn abiOf(comptime target: RocTarget) Abi {
    return comptime abiOfOrNull(target) orelse
        @compileError("the dev backend has no code generator for " ++ @tagName(target));
}

test "isaOfOrNull gives x64 targets x86_64, arm64 targets aarch64, arm32 targets arm32, others none" {
    // The target names are an independent record of each target's
    // architecture, so this does not restate isaOfOrNull's own switch.
    inline for (@typeInfo(RocTarget).@"enum".field_names) |name| {
        const expected: ?Isa = if (comptime std.mem.startsWith(u8, name, "x64"))
            .x86_64
        else if (comptime std.mem.startsWith(u8, name, "arm64"))
            .aarch64
        else if (comptime std.mem.startsWith(u8, name, "arm32"))
            .arm32
        else
            null;
        try std.testing.expectEqual(expected, isaOfOrNull(@field(RocTarget, name)));
    }
}

test "an ABI uses BTI exactly when every target it compiles does" {
    inline for (@typeInfo(RocTarget).@"enum".field_names) |name| {
        const target = @field(RocTarget, name);
        if (abiOfOrNull(target)) |abi| {
            try std.testing.expectEqual(target.usesBranchTargetIdentification(), abi.usesBranchTargetIdentification());
        }
    }
}

test "isaOf maps the native RocTargets" {
    try std.testing.expectEqual(Isa.x86_64, comptime isaOf(.x64musl));
    try std.testing.expectEqual(Isa.x86_64, comptime isaOf(.x64v1win));
    try std.testing.expectEqual(Isa.aarch64, comptime isaOf(.arm64mac));
}

test "abiOfOrNull agrees with each target's instruction set, Windows-ness and C ABI" {
    inline for (@typeInfo(RocTarget).@"enum".field_names) |name| {
        const target = @field(RocTarget, name);
        if (abiOfOrNull(target)) |abi| {
            try std.testing.expectEqual(isaOfOrNull(target).?, abi.isa());
            try std.testing.expectEqual(target.isWindows(), abi.isWindows());
            const c_abi: layout.abi.Target = switch (abi.isa()) {
                .x86_64 => if (target.isWindows()) .x86_64_windows else .x86_64_sysv,
                .aarch64 => layout.abi.aarch64Target(target.toOsTag()),
                .arm32 => .arm32,
            };
            try std.testing.expectEqual(c_abi, abi.cAbi());
        } else {
            try std.testing.expectEqual(@as(?Isa, null), isaOfOrNull(target));
        }
    }
}

test "the arm32 ABI's C ABI is AAPCS32" {
    try std.testing.expectEqual(layout.abi.Target.arm32, Abi.arm32_aapcs_vfp.cAbi());
}

test "arm32 targets compile with the AAPCS32 VFP generator, and an arm32 host runs none of its code" {
    try std.testing.expectEqual(Abi.arm32_aapcs_vfp, comptime abiOf(.arm32musl));
    try std.testing.expectEqual(Abi.arm32_aapcs_vfp, comptime abiOf(.arm32linux));
    if (comptime roc_target.classifyCpuArch(builtin.cpu.arch) == .arm) try std.testing.expectEqual(@as(?Isa, null), host);
}

test "abiOf maps the native RocTargets" {
    try std.testing.expectEqual(Abi.x86_64_sysv, comptime abiOf(.x64musl));
    try std.testing.expectEqual(Abi.x86_64_sysv, comptime abiOf(.x64mac));
    try std.testing.expectEqual(Abi.x86_64_windows, comptime abiOf(.x64v1win));
    try std.testing.expectEqual(Abi.x86_64_windows, comptime abiOf(.x64mingw));
    try std.testing.expectEqual(Abi.aarch64_apple, comptime abiOf(.arm64mac));
    try std.testing.expectEqual(Abi.aarch64_aapcs, comptime abiOf(.arm64linux));
    try std.testing.expectEqual(Abi.aarch64_windows, comptime abiOf(.arm64win));
}
