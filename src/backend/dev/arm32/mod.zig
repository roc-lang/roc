//! arm32 (32-bit ARM, A32) architecture support for the dev backend.
//!
//! This module provides arm32-specific:
//! - Register definitions (GeneralReg, the banked S/D/Q float file)
//! - Instruction encoding (Emit)
//! - Register roles (Call - AAPCS32 VFP)

const std = @import("std");

pub const GeneralReg = @import("Registers.zig").GeneralReg;
pub const FloatReg = @import("Registers.zig").FloatReg;
pub const SReg = @import("Registers.zig").SReg;
pub const DReg = @import("Registers.zig").DReg;
pub const QReg = @import("Registers.zig").QReg;
pub const RegisterWidth = @import("Registers.zig").RegisterWidth;

/// ABI-parameterized Emit function. Use Emit(abi) to get a specialized type.
pub const Emit = @import("Emit.zig").Emit;
pub const Condition = @import("Emit.zig").Condition;
pub const ModImm = @import("Emit.zig").ModImm;
pub const DataOp = @import("Emit.zig").DataOp;
pub const ShiftKind = @import("Emit.zig").ShiftKind;
pub const Operand2 = @import("Emit.zig").Operand2;
pub const MemForm = @import("Emit.zig").MemForm;
pub const NeonSize = @import("Emit.zig").NeonSize;
pub const NeonThreeSame = @import("Emit.zig").NeonThreeSame;
pub const NeonThreeDiff = @import("Emit.zig").NeonThreeDiff;
pub const NeonNarrow = @import("Emit.zig").NeonNarrow;
pub const fitsImmediate = @import("Emit.zig").fitsImmediate;
pub const emitAddImm = @import("Emit.zig").emitAddImm;
pub const reachable = @import("Emit.zig").reachable;

/// The AAPCS32 registers and the roles the dev backend gives them.
pub const Call = @import("Call.zig");

/// The most code bytes whose branches and calls all reach (design.md
/// "arm32 Limits"). `b` and `bl` reach -32 MiB to +32 MiB - 4 from their
/// own address + 8. The farthest backward branch, from the last word of
/// the code to its first, spans the code's size + 4 bytes, so the code may
/// be at most 32 MiB - 4. In a linked program, branches to the host and to
/// linked builtins go through the linker, which can add range thunks, so
/// they set no limit. Code spliced into the compiler's own process is
/// linked by `HostSplice.link`, which adds no range thunks: the code calls
/// the compiler's functions through stubs placed after it, which `link`
/// checks are in reach, so such code can be refused a little under this
/// limit.
pub const code_limit: usize = (32 << 20) - 4;

/// Emit type for arm32 Linux (AAPCS32, VFP variant), musl or glibc
pub const LinuxEmit = Emit(.arm32_aapcs_vfp);

/// ABI-parameterized CodeGen function. Use CodeGen(abi) to get a specialized type.
pub const CodeGen = @import("CodeGen.zig").CodeGen;

/// Where a call in arm32 code ends up, for tests.
pub const callTarget = @import("CodeGen.zig").callTarget;

/// The generated encoding tests, pulled in by this module's test.
const encoding_oracle_tests = @import("encoding_oracle_tests.zig");

/// CodeGen type for arm32 Linux (AAPCS32, VFP variant), musl or glibc
pub const LinuxCodeGen = CodeGen(.arm32_aapcs_vfp);

test "arm32 module imports" {
    std.testing.refAllDecls(@This());
    std.testing.refAllDecls(LinuxEmit);
    std.testing.refAllDecls(LinuxCodeGen);
    std.testing.refAllDecls(encoding_oracle_tests);
}
