//! Zig module for the roc builtins
const std = @import("std");

pub const builtin_registry = @import("builtin_registry.zig");
pub const compiler_rt_128 = @import("compiler_rt_128.zig");
pub const decimal_parse = @import("decimal_parse.zig");
pub const native_runtime_libcalls = @import("native_runtime_libcalls.zig");
pub const host_abi = @import("host_abi.zig");
pub const in_process_host = @import("in_process_host.zig");
pub const shim_symbols = @import("shim_symbols.zig");
pub const dec = @import("dec.zig");
pub const crypto = @import("crypto.zig");
pub const stack_guard = @import("stack_guard.zig");
pub const sha256 = @import("sha256.zig");
pub const dev_wrappers = @import("dev_wrappers.zig");
pub const erased_callable = @import("erased_callable.zig");
/// Monomorphic indirect calls and pending erased tail calls.
pub const native_callable = @import("native_callable.zig");
pub const float_bits = @import("float_bits.zig");
pub const float_math_f32 = @import("float_math/f32.zig");
pub const float_math_f64 = @import("float_math/f64.zig");
pub const hash = @import("hash.zig");
pub const list = @import("list.zig");
pub const linux_static_pie = @import("linux_static_pie.zig");
pub const num = @import("num.zig");
pub const numeric_conversions = @import("numeric_conversions.zig");
pub const rc_callback_abi = @import("rc_callback_abi.zig");
/// Deterministic scoped bump-arena allocator for non-escaping LIR allocations.
pub const scoped_arena = @import("scoped_arena.zig");
pub const simd = @import("simd.zig");
pub const str = @import("str.zig");
pub const delimiter = @import("delimiter.zig");
/// UTF-8 validation kernels and the CPU features that select them.
pub const utf8 = @import("utf8.zig");
pub const utils = @import("utils.zig");

test "builtins tests" {
    std.testing.refAllDecls(@import("atomic_rc_test.zig"));
    std.testing.refAllDecls(@import("drop_queue_test.zig"));
    std.testing.refAllDecls(@import("builtin_registry.zig"));
    std.testing.refAllDecls(@import("crypto.zig"));
    std.testing.refAllDecls(@import("blake3_iterative.zig"));
    std.testing.refAllDecls(@import("dec.zig"));
    std.testing.refAllDecls(@import("decimal_parse.zig"));
    std.testing.refAllDecls(@import("dev_wrappers.zig"));
    std.testing.refAllDecls(@import("erased_callable.zig"));
    std.testing.refAllDecls(@import("native_callable.zig"));
    std.testing.refAllDecls(@import("float_bits.zig"));
    std.testing.refAllDecls(@import("float_math/f32.zig"));
    std.testing.refAllDecls(@import("float_math/f64.zig"));
    std.testing.refAllDecls(@import("float_math/ieee.zig"));
    std.testing.refAllDecls(@import("float_math/tan.zig"));
    std.testing.refAllDecls(@import("hash.zig"));
    std.testing.refAllDecls(@import("host_abi.zig"));
    std.testing.refAllDecls(@import("in_process_host.zig"));
    std.testing.refAllDecls(@import("shim_symbols.zig"));
    std.testing.refAllDecls(@import("list.zig"));
    std.testing.refAllDecls(@import("native_runtime_libcalls.zig"));
    std.testing.refAllDecls(@import("num.zig"));
    std.testing.refAllDecls(@import("numeric_conversions.zig"));
    std.testing.refAllDecls(@import("rc_callback_abi.zig"));
    std.testing.refAllDecls(@import("scoped_arena.zig"));
    std.testing.refAllDecls(@import("sha256.zig"));
    std.testing.refAllDecls(@import("simd.zig"));
    std.testing.refAllDecls(@import("str.zig"));
    std.testing.refAllDecls(delimiter);
    std.testing.refAllDecls(@import("utf8.zig"));
    std.testing.refAllDecls(@import("utils.zig"));
}
