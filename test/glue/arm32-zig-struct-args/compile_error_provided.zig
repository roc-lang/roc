//! Must not compile for 32-bit Arm: it refers to a provided function whose
//! argument Zig 0.17 would pass in the wrong registers there.

pub const panic = @import("std").debug.no_panic;

const abi = @import("glue_abi");

pub const roc_hosted_outside_zig = .{ "roc_greet", "roc_then_u32", "roc_padded", "roc_large", "roc_i128_after_floats" };

comptime {
    _ = abi.roc_named_result;
}
