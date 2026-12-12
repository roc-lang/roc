//! Evaluation module for the Roc compiler.
//!
//! Provides interpreter-based evaluation support.

const std = @import("std");
const builtin = @import("builtin");
const backend = @import("backend");
const llvm_compile = @import("llvm_compile");

/// Backend-neutral execution contract for inspect-wrapped LIR roots.
pub const InspectedRun = @import("inspected_run.zig");
/// Backends available for evaluating Roc code.
pub const EvalBackend = InspectedRun.Backend;

/// Whether a backend can run in this compiler build on this host.
pub fn backendAvailable(backend_kind: EvalBackend) bool {
    if (builtin.target.os.tag == .freestanding and backend_kind != .wasm) return false;
    return switch (backend_kind) {
        .interpreter => true,
        // Hosted builds run wasm programs under bytebox, which reserves a
        // module's whole linear memory up front. Roc's wasm modules declare
        // no memory maximum, so that is wasm32's full 4 GiB, which a 32-bit
        // process cannot hold (bytebox reports
        // `Uninstantiable64BitLimitsOn32BitArch`). Freestanding builds do not
        // use bytebox.
        .wasm => builtin.target.os.tag == .freestanding or @sizeOf(usize) >= 8,
        .dev => backend.host_lir_codegen_available,
        .llvm => llvmRunsInProcessOn(builtin.target.os.tag, builtin.target.cpu.arch, builtin.target.ptrBitWidth()),
    };
}

/// Whether a host with this OS, architecture and pointer width can compile
/// procedures with LLVM and run them in this process: it needs LLVM, which
/// freestanding builds lack, and the LLVM backend must compile procedures for
/// it (`MonoLlvmCodeGen.compilesProceduresFor`).
fn llvmRunsInProcessOn(os_tag: std.Target.Os.Tag, arch: std.Target.Cpu.Arch, ptr_bit_width: u16) bool {
    return os_tag != .freestanding and llvm_compile.MonoLlvmCodeGen.compilesProceduresFor(arch, ptr_bit_width);
}

test "the wasm backend is available on hosted builds only when usize is 64-bit" {
    if (builtin.target.os.tag == .freestanding) return error.SkipZigTest;
    if (@sizeOf(usize) == 4) {
        try std.testing.expect(!backendAvailable(.wasm));
    } else {
        try std.testing.expect(backendAvailable(.wasm));
    }
}

test "LLVM runs in process on hosted 64-bit hosts, not on 32-bit or freestanding ones" {
    const cases = [_]struct { os_tag: std.Target.Os.Tag, arch: std.Target.Cpu.Arch, ptr_bit_width: u16, runs: bool }{
        .{ .os_tag = .linux, .arch = .arm, .ptr_bit_width = 32, .runs = false },
        .{ .os_tag = .linux, .arch = .x86, .ptr_bit_width = 32, .runs = false },
        .{ .os_tag = .linux, .arch = .x86_64, .ptr_bit_width = 64, .runs = true },
        .{ .os_tag = .macos, .arch = .aarch64, .ptr_bit_width = 64, .runs = true },
        .{ .os_tag = .freestanding, .arch = .wasm32, .ptr_bit_width = 32, .runs = false },
    };
    for (cases) |case| {
        try std.testing.expectEqual(case.runs, llvmRunsInProcessOn(case.os_tag, case.arch, case.ptr_bit_width));
    }
}

/// Executable memory for running generated code (re-exported from backend module)
pub const ExecutableMemory = backend.ExecutableMemory;
/// Shared dynamic-library loader for LLVM-generated libraries.
pub const object_image = @import("object_image.zig");
/// Layout module (re-exported for result type information)
pub const layout = @import("layout");
/// Utilities for loading compiled builtin modules
pub const builtin_static = @import("can").BuiltinStatic;
/// Centralized loading and management of builtin modules
pub const BuiltinModules = @import("BuiltinModules.zig").BuiltinModules;
/// Checked-artifact compile-time evaluation finalizer
pub const CompileTimeFinalization = @import("compile_time_finalization.zig");
pub const checked_root_graph = @import("checked_root_graph.zig");
/// Compiler-owned RocOps environment for compile-time evaluation
pub const CompilerHost = @import("compiler_host.zig");
/// Dev-backend RocOps environment for native compile-time evaluation
pub const CompileTimeHost = @import("compile_time_host.zig");
/// Stores compile-time interpreter results in ConstStore
pub const ConstStoreWriter = @import("const_store_writer.zig");
pub const NativeRootExport = @import("native_root_export.zig");
pub const FrozenRootTranscode = @import("frozen_root_transcode.zig");
/// Owned relocated immutable graph and callable registry for runtime interpretation.
pub const InterpreterStaticData = @import("interpreter_static_data.zig").InterpreterStaticData;
pub const buildStaticDataForWidth = @import("static_data").buildStaticDataForWidth;
pub const deinitStaticData = @import("static_data").deinitStaticData;

/// Concrete runtime value for the interpreter
pub const value = @import("value.zig");
pub const Value = value.Value;
const real_interpreter = @import("interpreter.zig");
/// LIR expression interpreter
pub const interpreter = if (builtin.target.os.tag == .freestanding) struct {
    pub const Interpreter = struct {
        pub const EvalRequest = struct {
            proc_id: @import("lir").LirProcSpecId,
            arg_layouts: []const @import("layout").Idx = &.{},
            ret_layout: ?@import("layout").Idx = null,
            arg_ptr: ?*anyopaque = null,
            ret_ptr: ?*anyopaque = null,
        };

        pub const EvalResult = union(enum) {
            value: @import("value.zig").Value,
        };

        pub fn init(
            _: std.mem.Allocator,
            _: *const @import("lir").LirStore,
            _: *const @import("layout").Store,
            _: *const @import("builtins").host_abi.RocOps,
        ) error{BackendUnavailable}!@This() {
            return error.BackendUnavailable;
        }

        pub fn deinit(_: *@This()) void {}

        pub fn eval(_: *@This(), _: EvalRequest) error{BackendUnavailable}!EvalResult {
            return error.BackendUnavailable;
        }
    };
} else real_interpreter;
pub const Interpreter = interpreter.Interpreter;
pub const LirInterpreter = real_interpreter.Interpreter;
/// RocOps host used by compiler-owned inspected evaluation.
pub const RuntimeHost = @import("runtime_host.zig");
/// Compatibility name retained for evaluator tests.
pub const RuntimeHostEnv = RuntimeHost;
/// Bytebox runner for wasm modules.
pub const wasm_runner = if (builtin.target.os.tag == .freestanding) struct {
    pub const EvalError = error{WasmExecFailed};
    pub const RunWasmStrResult = struct {
        output: []u8,
        allocation_count: u32,
    };
} else @import("wasm_runner.zig");
/// Checked-module compilation and inspected evaluation support.
pub const Inspected = @import("inspected.zig");
/// Compatibility name retained for evaluator tests.
pub const test_helpers = Inspected;
/// Debug-only conformance check between `RcEffect` rows and builtin behavior.
pub const rc_conformance = @import("rc_conformance.zig");

test "eval tests" {
    std.testing.refAllDecls(@import("checked_root_graph.zig"));
    std.testing.refAllDecls(@This());
    std.testing.refAllDecls(@import("vendor_relocatable_loader"));
    std.testing.refAllDecls(@import("BuiltinModules.zig"));
    std.testing.refAllDecls(@import("crash_boundary.zig"));
    std.testing.refAllDecls(@import("value.zig"));
    std.testing.refAllDecls(@import("value_stack.zig"));
    std.testing.refAllDecls(@import("interpreter.zig"));
    std.testing.refAllDecls(@import("host_trampoline.zig"));
    std.testing.refAllDecls(@import("compile_time_finalization.zig"));
    std.testing.refAllDecls(@import("compiler_host.zig"));
    std.testing.refAllDecls(@import("compile_time_host.zig"));
    std.testing.refAllDecls(@import("const_store_writer.zig"));
    std.testing.refAllDecls(@import("native_root_export.zig"));
    std.testing.refAllDecls(@import("frozen_root_transcode.zig"));
    std.testing.refAllDecls(@import("frozen_graph.zig"));
    std.testing.refAllDecls(@import("inspected_run.zig"));
    std.testing.refAllDecls(@import("rc_conformance.zig"));
    std.testing.refAllDecls(@import("inspected.zig"));
    std.testing.refAllDecls(@import("test/host_trampoline_assembly_test.zig"));
    std.testing.refAllDecls(@import("runtime_host.zig"));
    std.testing.refAllDecls(@import("test/boxy_dyn_lir_test.zig"));
    std.testing.refAllDecls(@import("test/wasm_runner_bounds_test.zig"));
    std.testing.refAllDecls(@import("test/issue_13546_test.zig"));
    std.testing.refAllDecls(@import("test/issue_14057_test.zig"));
    std.testing.refAllDecls(@import("test/boxy_adapt_invariant_test.zig"));
}
