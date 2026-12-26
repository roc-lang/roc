//! Compile the generated Zig for a platform whose calls Zig 0.17 passes off
//! the C ABI on 32-bit Arm, next to near misses it passes correctly. There
//! the generated file refuses the affected hosted functions unless the root
//! lists them in `roc_hosted_outside_zig`, and refuses an affected provided
//! function only where Zig refers to it.
//! `compile_error_hosted.zig` and `compile_error_provided.zig` pin the two
//! refusals.

/// This compile-only object has no host runtime; safety failures trap on every target.
pub const panic = @import("std").debug.no_panic;

const builtin = @import("builtin");
const abi = @import("glue_abi");

/// The hosted functions Zig 0.17 cannot implement on 32-bit Arm. A real host
/// writes them in C; this compile-only object implements no hosted function.
pub const roc_hosted_outside_zig = .{ "roc_greet", "roc_then_u32", "roc_padded", "roc_large", "roc_i128_after_floats" };

comptime {
    // The near misses stay plain extern declarations on every target.
    for (.{ abi.roc_flat, abi.roc_named_only, abi.roc_wide, abi.roc_boxed, abi.roc_four_then_named, abi.roc_named_first, abi.roc_large_only, abi.roc_dec_after_floats, abi.roc_i128_after_u32 }) |function| {
        if (@typeInfo(@TypeOf(function)) != .@"fn") @compileError("an unaffected symbol must stay an extern function");
    }
    // Platform symbols named like something the generated file could declare.
    for (.{ abi.info, abi.name, abi.root, abi.symbol }) |function| {
        if (@TypeOf(function) != fn (u64) callconv(.c) u64) @compileError("a platform symbol must keep its name and signature");
    }
    // On every other target an affected provided symbol is an extern function too.
    if (!builtin.cpu.arch.isArm() and @typeInfo(@TypeOf(abi.roc_named_result)) != .@"fn")
        @compileError("an affected provided symbol must stay an extern function where Zig passes it correctly");
}
