//! Build-time choices for the retargetable LLVM builtin bitcode, independent
//! of the compiler's own build mode and of the dev backend's objects.

const builtin = @import("builtin");

/// Only the 64-bit payload is compiled as wasm64. The 32-bit payload shares
/// its compile target with ordinary wasm objects, so its root marks it.
pub const enabled = builtin.cpu.arch == .wasm64 or
    (@hasDecl(@import("root"), "roc_llvm_payload") and @import("root").roc_llvm_payload);

/// Only linked `--opt=size` programs use these payloads.
pub const compact = enabled and builtin.mode == .small;
