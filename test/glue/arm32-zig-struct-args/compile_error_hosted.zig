//! Must not compile for 32-bit Arm: the root does not list the affected
//! hosted functions in `roc_hosted_outside_zig`, so the generated file
//! refuses the first of them.

pub const panic = @import("std").debug.no_panic;

const abi = @import("glue_abi");

comptime {
    _ = abi;
}
