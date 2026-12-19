//! LLVM-based compilation infrastructure for Roc

const std = @import("std");
const builtin = @import("builtin");
const target = @import("target.zig");
const reporting = @import("reporting");
const builtins = @import("builtins");
const base = @import("base");
const builtin_registry = builtins.builtin_registry;
const BuiltinFn = builtin_registry.BuiltinFn;

const Allocator = std.mem.Allocator;

const is_windows = builtin.target.os.tag == .windows;

var stderr_file_writer: std.Io.File.Writer = .{
    .io = std.Io.Threaded.global_single_threaded.io(),
    .interface = std.Io.File.Writer.initInterface(&.{}),
    .file = if (is_windows) undefined else std.Io.File.stderr(),
    .mode = .streaming,
};

fn stderrWriter() *std.Io.Writer {
    if (is_windows) stderr_file_writer.file = std.Io.File.stderr();
    return &stderr_file_writer.interface;
}

/// Renders a builder failure report to stderr.
fn renderReportToStderr(report: *reporting.Report, config: reporting.ReportingConfig) void {
    reporting.renderReportToTerminal(
        report,
        stderrWriter(),
        reporting.ColorUtils.getPaletteForConfig(config),
        config,
    ) catch {};
}

/// Appends the `LLVM error: <message>` line to a builder failure report.
fn addLlvmErrorLine(report: *reporting.Report, llvm_message: []const u8) Allocator.Error!void {
    try report.document.addText("LLVM error: ");
    try report.document.addAnnotated(llvm_message, .error_highlight);
    try report.document.addLineBreak();
}

/// Set to true locally to have the LLVM backend also write the optimized IR for
/// each object into the current directory. Always committed as false.
const dump_llvm_artifacts = false;

/// Optimization policy requested for LLVM code generation.
pub const OptimizationLevel = enum {
    size, // --opt size (optimize for binary size)
    speed, // --opt speed (aggressive performance optimizations)

    fn toLLVMCodeGenLevel(self: OptimizationLevel) c_int {
        return switch (self) {
            .size => LLVMCodeGenLevelDefault,
            .speed => LLVMCodeGenLevelAggressive,
        };
    }

    fn toLLVMIRLevel(self: OptimizationLevel) ZigLLVMIROptimizationLevel {
        return switch (self) {
            .size => .oz,
            .speed => .o3,
        };
    }
};

/// How the builtin bitcode merged into an app module is built.
pub const LinkedBuiltins = struct {
    /// Builtins reach the host via extern symbols (the symbol ABI).
    host_call_extern: bool,
    /// The SHA-256 rounds the target's CPU features select
    /// (`builtins.sha256.Rounds.forCpu` of the CPU that `cpu` and `features`
    /// name). The 64-bit builtin payload links the compression function built
    /// for them.
    sha256_rounds: builtins.sha256.Rounds,
    /// The UTF-8 validation kernel the target's CPU features select
    /// (`builtins.utf8.Kernel.forCpu` of the CPU that `cpu` and `features`
    /// name). The 64-bit builtin payload links the validation function built
    /// for it.
    utf8_kernel: builtins.utf8.Kernel,
    /// Link the stack-checked builtins, for a wasm platform that reserves low
    /// memory (`builtins.stack_guard`).
    stack_checked: bool = false,
};

/// How many stores LLVM's code generator may expand an `llvm.memcpy`,
/// `llvm.memmove` or `llvm.memset` with a constant length into before it
/// emits the target's bulk instruction or a library call instead.
pub const MemoryIntrinsicStores = enum {
    /// The target's own limits.
    target_default,
    /// One store. A size-optimized wasm module with bulk memory uses this:
    /// `memory.copy` or `memory.fill` with a constant length encodes in about
    /// as many bytes as one load/store pair and in fewer than any longer
    /// sequence, while LLVM's WebAssembly limits for size expand up to four.
    single,

    /// The limit for a compile at `optimization` for `std_target`, the target
    /// whose CPU and features the compile names.
    pub fn forCompile(optimization: OptimizationLevel, std_target: std.Target) MemoryIntrinsicStores {
        return switch (optimization) {
            .speed => .target_default,
            .size => if (std_target.cpu.arch.isWasm() and std_target.cpu.has(.wasm, .bulk_memory_opt)) .single else .target_default,
        };
    }

    /// The value LLVM's `max-store-memcpy`, `max-store-memmove` and
    /// `max-store-memset` options take, where 0 means the target's limits.
    fn llvmOptionValue(self: MemoryIntrinsicStores) c_uint {
        return switch (self) {
            .target_default => 0,
            .single => 1,
        };
    }
};

/// Configuration for compiling LLVM bitcode to object files
pub const CompileConfig = struct {
    input_path: []const u8,
    output_path: []const u8,
    optimization: OptimizationLevel,
    target: target.RocTarget,
    report_config: reporting.ReportingConfig,
    memory_intrinsic_stores: MemoryIntrinsicStores,
    cpu: []const u8 = "",
    features: []const u8 = "",
    debug: bool = false, // Enable debug info generation in output
    fuzz: bool = false, // Enable libFuzzer-compatible sanitizer coverage
    link_builtins: ?LinkedBuiltins = null, // The builtin bitcode to merge into the app module, if any
    pic: bool = false, // Position-independent code (required for shared library output)
    no_target_libcalls: bool = false,
    lower_memory_intrinsics_to_loops: bool = false,
    /// Link the target's private runtime (src/builtins/llvm_private_runtime.zig),
    /// so every routine LLVM's code generator calls binds to a definition
    /// internal to the object. A target `llvmPrivateRuntimeTarget` names no
    /// runtime for composes its support elsewhere.
    private_runtime: bool = false,
    /// When non-null, LLVM times each pass and code generation stage, and its
    /// report is written here.
    time_report: ?*TimeReport = null,
    /// Above 1, code generation of a large module splits across this many
    /// threads, writing `output_path` and then `extra_output_paths` in order.
    /// `objects_written` receives how many of those paths hold objects.
    codegen_threads: u32 = 1,
    extra_output_paths: []const [:0]const u8 = &.{},
    objects_written: ?*usize = null,
};

/// Receives LLVM's per-pass timing report from `compileBitcodeToObject`.
pub const TimeReport = struct {
    /// Allocates `text`, which the caller owns.
    allocator: Allocator,
    text: []u8 = "",
};

fn sanitizerCoverageOptions(enabled: bool) ZigLLVMCoverageOptions {
    var options = std.mem.zeroes(ZigLLVMCoverageOptions);
    if (enabled) {
        options.CoverageType = .ZigLLVMCoverageType_Edge;
        options.IndirectCalls = true;
        options.TraceCmp = true;
        options.Inline8bitCounters = true;
        options.PCTable = true;
        options.StackDepth = true;
    } else {
        options.CoverageType = .ZigLLVMCoverageType_None;
    }
    return options;
}

// Check if LLVM is available at compile time
const llvm_available = if (@import("builtin").is_test) false else @import("config").llvm;

// LLVM ABI Types
const ZigLLVMABIType = enum(c_int) {
    ZigLLVMABITypeDefault = 0,
    ZigLLVMABITypeSoft,
    ZigLLVMABITypeHard,
};

const ZigLLVMCoverageType = enum(c_int) {
    ZigLLVMCoverageType_None = 0,
    ZigLLVMCoverageType_Function,
    ZigLLVMCoverageType_BB,
    ZigLLVMCoverageType_Edge,
};

const ZigLLVMCoverageOptions = extern struct {
    CoverageType: ZigLLVMCoverageType,
    IndirectCalls: bool,
    TraceBB: bool,
    TraceCmp: bool,
    TraceDiv: bool,
    TraceGep: bool,
    Use8bitCounters: bool,
    TracePC: bool,
    TracePCGuard: bool,
    Inline8bitCounters: bool,
    InlineBoolFlag: bool,
    PCTable: bool,
    NoPrune: bool,
    StackDepth: bool,
    TraceLoads: bool,
    TraceStores: bool,
    CollectControlFlow: bool,
};

const ZigLLVMThinOrFullLTOPhase = enum(c_int) {
    ZigLLVMThinOrFullLTOPhase_None,
    ZigLLVMThinOrFullLTOPhase_ThinPreLink,
    ZigLLVMThinOrFullLTOPhase_ThinkPostLink,
    ZigLLVMThinOrFullLTOPhase_FullPreLink,
    ZigLLVMThinOrFullLTOPhase_FullPostLink,
};

const ZigLLVMIROptimizationLevel = enum(c_int) {
    oz = 0,
    o3 = 1,
};

const ZigLLVMEmitOptions = extern struct {
    is_debug: bool,
    ir_opt_level: ZigLLVMIROptimizationLevel,
    time_report_out: ?*?[*:0]u8,
    tsan: bool,
    sancov: bool,
    lto: ZigLLVMThinOrFullLTOPhase,
    allow_fast_isel: bool,
    allow_machine_outliner: bool,
    asm_filename: ?[*:0]const u8,
    bin_filename: ?[*:0]const u8,
    llvm_ir_filename: ?[*:0]const u8,
    bitcode_filename: ?[*:0]const u8,
    coverage: ZigLLVMCoverageOptions,
    no_target_libcalls: bool,
    lower_memory_intrinsics_to_loops: bool,
    /// See `ZigLLVMEmitOptions` in zig_llvm.h: with `codegen_threads` above 1,
    /// code generation of a large module may write extra objects.
    extra_bin_filenames: ?[*]const [*:0]const u8 = null,
    extra_bin_filename_count: c_uint = 0,
    codegen_threads: c_uint = 1,
    bin_files_written: ?*c_uint = null,
};

// LLVM Code Generation Optimization Levels
const LLVMCodeGenLevelDefault: c_int = 2;
const LLVMCodeGenLevelAggressive: c_int = 3;

// LLVM Relocation Models
const LLVMRelocDefault: c_int = 0;
const LLVMRelocPIC: c_int = 2;

// LLVM Code Models
const LLVMCodeModelDefault: c_int = 0;

// External C functions from zig_llvm.cpp and LLVM C API - only available when LLVM is enabled
const llvm_externs = if (llvm_available) struct {
    extern fn ZigLLVMWriteImportLibrary(
        def_path: [*:0]const u8,
        coff_machine: c_uint,
        output_lib_path: [*:0]const u8,
        kill_at: bool,
    ) bool;
    extern fn ZigLLVMWriteArchiveFlattened(
        archive_name: [*:0]const u8,
        file_names: [*]const [*:0]const u8,
        file_name_count: usize,
        archive_kind: c_int,
    ) bool;
    extern fn ZigLLVMTargetMachineEmitToFile(
        targ_machine_ref: ?*anyopaque,
        module_ref: ?*anyopaque,
        error_message: *[*:0]u8,
        options: *const ZigLLVMEmitOptions,
    ) bool;
    extern fn ZigLLVMCreateTargetMachine(
        target_ref: ?*anyopaque,
        triple: [*:0]const u8,
        cpu: [*:0]const u8,
        features: [*:0]const u8,
        level: c_int, // LLVMCodeGenOptLevel
        reloc: c_int, // LLVMRelocMode
        code_model: c_int, // LLVMCodeModel
        function_sections: bool,
        data_sections: bool,
        float_abi: ZigLLVMABIType,
        abi_name: ?[*:0]const u8,
        emulated_tls: bool,
    ) ?*anyopaque;
    extern fn ZigLLVMSetMemoryIntrinsicStoreLimit(limit: c_uint) void;

    // LLVM wrapper functions
    extern fn ZigLLVMInitializeAllTargets() void;

    // LLVM C API functions
    extern fn LLVMGetDefaultTargetTriple() [*:0]u8;
    extern fn LLVMGetTargetFromTriple(triple: [*:0]const u8, target: *?*anyopaque, error_message: *[*:0]u8) c_int;
    extern fn LLVMDisposeMessage(message: [*:0]u8) void;
    extern fn LLVMCreateMemoryBufferWithContentsOfFile(path: [*:0]const u8, out_mem_buf: *?*anyopaque, out_message: *[*:0]u8) c_int;
    extern fn LLVMParseBitcode(mem_buf: ?*anyopaque, out_module: *?*anyopaque, out_message: *[*:0]u8) c_int;
    extern fn LLVMDisposeMemoryBuffer(mem_buf: ?*anyopaque) void;
    extern fn LLVMDisposeModule(module: ?*anyopaque) void;
    extern fn LLVMDisposeTargetMachine(target_machine: ?*anyopaque) void;
    extern fn LLVMSetTarget(module: ?*anyopaque, triple: [*:0]const u8) void;
    // Functions for linking builtin bitcode into the app module so the optimizer
    // can inline builtin calls (e.g. list_append_unsafe) instead of leaving them
    // as opaque external calls.
    extern fn LLVMCreateMemoryBufferWithMemoryRange(data: [*]const u8, len: usize, name: [*:0]const u8, requires_null_terminator: c_int) ?*anyopaque;
    extern fn LLVMParseBitcode2(mem_buf: ?*anyopaque, out_module: *?*anyopaque) c_int;
    extern fn LLVMLinkModules2(dest: ?*anyopaque, src: ?*anyopaque) c_int;
    extern fn LLVMGetFirstFunction(module: ?*anyopaque) ?*anyopaque;
    extern fn LLVMGetNextFunction(fn_val: ?*anyopaque) ?*anyopaque;
    extern fn LLVMGetFirstGlobal(module: ?*anyopaque) ?*anyopaque;
    extern fn LLVMGetNextGlobal(global: ?*anyopaque) ?*anyopaque;
    extern fn LLVMGetNamedGlobal(module: ?*anyopaque, name: [*:0]const u8) ?*anyopaque;
    extern fn LLVMDeleteGlobal(global: ?*anyopaque) void;
    extern fn LLVMGetValueName2(val: ?*anyopaque, len: *usize) [*]const u8;
    extern fn LLVMIsDeclaration(global: ?*anyopaque) c_int;
    extern fn LLVMSetLinkage(global: ?*anyopaque, linkage: c_int) void;
    extern fn LLVMGetDataLayoutStr(module: ?*anyopaque) [*:0]const u8;
    extern fn LLVMSetDataLayout(module: ?*anyopaque, data_layout: [*:0]const u8) void;
    // @export wrappers are GlobalAliases (clean name -> dev_wrappers.* function).
    // The inliner runs before LLVM resolves aliases, so we resolve them ourselves
    // (replace uses with the aliasee) before optimization so calls become direct.
    extern fn LLVMGetFirstGlobalAlias(module: ?*anyopaque) ?*anyopaque;
    extern fn LLVMGetNextGlobalAlias(alias: ?*anyopaque) ?*anyopaque;
    extern fn LLVMAliasGetAliasee(alias: ?*anyopaque) ?*anyopaque;
    extern fn LLVMReplaceAllUsesWith(old_val: ?*anyopaque, new_val: ?*anyopaque) void;
    // The builtins were compiled with explicit target-cpu/target-features; the app
    // functions have none, and the inliner refuses to inline a callee whose features
    // aren't a subset of the caller's. Strip them (the target machine still pins the
    // CPU/features at codegen) so the builtins become inlinable.
    extern fn LLVMRemoveStringAttributeAtIndex(fn_val: ?*anyopaque, idx: c_uint, name: [*]const u8, len: c_uint) void;
    extern fn LLVMGetEnumAttributeKindForName(name: [*]const u8, len: usize) c_uint;
    extern fn LLVMCreateEnumAttribute(ctx: ?*anyopaque, kind: c_uint, value: u64) ?*anyopaque;
    extern fn LLVMGetModuleContext(module: ?*anyopaque) ?*anyopaque;
    extern fn LLVMAddAttributeAtIndex(fn_val: ?*anyopaque, idx: c_uint, attr: ?*anyopaque) void;
    extern fn LLVMGetNamedFunction(module: ?*anyopaque, name: [*:0]const u8) ?*anyopaque;
    extern fn ZigLLVMRunGlobalDCE(module: ?*anyopaque) void;
    // The private runtime's routines are kept through `llvm.compiler.used`.
    extern fn LLVMGetNamedGlobalAlias(module: ?*anyopaque, name: [*]const u8, len: usize) ?*anyopaque;
    extern fn LLVMAddGlobal(module: ?*anyopaque, ty: ?*anyopaque, name: [*:0]const u8) ?*anyopaque;
    extern fn LLVMPointerTypeInContext(ctx: ?*anyopaque, address_space: c_uint) ?*anyopaque;
    extern fn LLVMArrayType2(element_type: ?*anyopaque, count: u64) ?*anyopaque;
    extern fn LLVMConstArray2(element_type: ?*anyopaque, values: [*]const ?*anyopaque, len: u64) ?*anyopaque;
    extern fn LLVMSetInitializer(global: ?*anyopaque, value: ?*anyopaque) void;
    extern fn LLVMSetSection(global: ?*anyopaque, section: [*:0]const u8) void;
} else struct {};

/// Embedded builtin bitcode. Stubbed out when LLVM is unavailable.
const llvm_embedded = if (llvm_available) @import("llvm_embedded") else struct {
    pub const has_32bit: bool = true;
    pub const has_64bit: bool = true;
    pub const has_x86: bool = true;
    pub const has_aarch64: bool = true;
    pub const has_wasm: bool = true;
    pub const builtins_bc: []const u8 = "";
    pub const builtins32_bc: []const u8 = "";
    pub const builtins64_bc: []const u8 = "";
    pub const builtins32_core_bc: []const u8 = "";
    pub const builtins64_core_bc: []const u8 = "";
    pub const builtins32_extern_bc: []const u8 = "";
    pub const builtins64_extern_bc: []const u8 = "";
    pub const builtins32_core_extern_bc: []const u8 = "";
    pub const builtins64_core_extern_bc: []const u8 = "";
    pub const builtins32_extern_stack_checked_bc: []const u8 = "";
    pub const builtins32_core_extern_stack_checked_bc: []const u8 = "";
    pub const sha256_portable_bc: []const u8 = "";
    pub const sha256_x86_sha_bc: []const u8 = "";
    pub const sha256_aarch64_sha2_bc: []const u8 = "";
    pub const utf8_dfa_bc: []const u8 = "";
    pub const utf8_x86_ssse3_bc: []const u8 = "";
    pub const utf8_aarch64_neon_bc: []const u8 = "";
    pub const utf8_dfa32_bc: []const u8 = "";
    pub const utf8_wasm_simd128_bc: []const u8 = "";
};

const llvm_private_runtimes = if (llvm_available) @import("llvm_private_runtimes") else struct {
    pub const PrivateRuntime = struct { target: target.RocTarget, bitcode: []const u8 };
    pub const private_runtimes = [_]PrivateRuntime{};
};

const core_builtin_roots = builtin_registry.core_root_symbols;

fn isBuiltinRoot(name: []const u8) bool {
    return std.mem.startsWith(u8, name, builtin_registry.symbol_prefix) or std.mem.startsWith(u8, name, "roc__num_");
}

fn canUseCoreBuiltins(app_decls: *const std.StringHashMap(void)) bool {
    var roots = app_decls.keyIterator();
    while (roots.next()) |root| {
        if (isBuiltinRoot(root.*) and !core_builtin_roots.has(root.*)) return false;
    }
    return true;
}

fn selectBuiltinBitcode(ptr_width: u16, app_decls: *const std.StringHashMap(void), host_call_extern: bool, stack_checked: bool) []const u8 {
    const use_core = canUseCoreBuiltins(app_decls);
    if (stack_checked) {
        if (ptr_width != 32 or !host_call_extern) {
            base.invariant("LLVM builtins invariant violated: stack-checked builtins requested for {d}-bit {s} output", .{ ptr_width, if (host_call_extern) "symbol-ABI" else "RocOps-ABI" });
        }
        if (comptime !llvm_embedded.has_32bit) unreachable; // host-only build rejects non-host targets before LLVM codegen
        return if (use_core) llvm_embedded.builtins32_core_extern_stack_checked_bc else llvm_embedded.builtins32_extern_stack_checked_bc;
    }
    if (host_call_extern) {
        return switch (ptr_width) {
            32 => if (comptime llvm_embedded.has_32bit) (if (use_core) llvm_embedded.builtins32_core_extern_bc else llvm_embedded.builtins32_extern_bc) else unreachable, // host-only build rejects non-host targets before LLVM codegen
            64 => if (comptime llvm_embedded.has_64bit) (if (use_core) llvm_embedded.builtins64_core_extern_bc else llvm_embedded.builtins64_extern_bc) else unreachable, // host-only build rejects non-host targets before LLVM codegen
            else => "",
        };
    }
    return switch (ptr_width) {
        32 => if (comptime llvm_embedded.has_32bit) (if (use_core) llvm_embedded.builtins32_core_bc else llvm_embedded.builtins32_bc) else unreachable, // host-only build rejects non-host targets before LLVM codegen
        64 => if (comptime llvm_embedded.has_64bit) (if (use_core) llvm_embedded.builtins64_core_bc else llvm_embedded.builtins64_bc) else unreachable, // host-only build rejects non-host targets before LLVM codegen
        else => "",
    };
}

/// The payload defining the 64-bit builtin bitcode's SHA-256 compression for
/// `rounds`. The 32-bit payload carries its portable rounds inline, since no
/// 32-bit target has SHA-256 instructions Roc uses.
fn selectSha256RoundsBitcode(ptr_width: u16, rounds: builtins.sha256.Rounds) ?[]const u8 {
    return switch (ptr_width) {
        64 => if (comptime llvm_embedded.has_64bit) switch (rounds) {
            .portable => llvm_embedded.sha256_portable_bc,
            .x86_sha => if (comptime llvm_embedded.has_x86) llvm_embedded.sha256_x86_sha_bc else unreachable, // host-only build rejects non-host targets before LLVM codegen
            .aarch64_sha2 => if (comptime llvm_embedded.has_aarch64) llvm_embedded.sha256_aarch64_sha2_bc else unreachable, // host-only build rejects non-host targets before LLVM codegen
        } else unreachable, // host-only build rejects non-host targets before LLVM codegen
        else => null,
    };
}

/// The payload defining the builtin bitcode's UTF-8 validation for `kernel`
/// at `ptr_width`.
fn selectUtf8KernelBitcode(ptr_width: u16, kernel: builtins.utf8.Kernel) ?[]const u8 {
    return switch (ptr_width) {
        64 => if (comptime llvm_embedded.has_64bit) switch (kernel) {
            .dfa => llvm_embedded.utf8_dfa_bc,
            .x86_ssse3 => if (comptime llvm_embedded.has_x86) llvm_embedded.utf8_x86_ssse3_bc else unreachable, // host-only build rejects non-host targets before LLVM codegen
            .aarch64_neon => if (comptime llvm_embedded.has_aarch64) llvm_embedded.utf8_aarch64_neon_bc else unreachable, // host-only build rejects non-host targets before LLVM codegen
            .wasm_simd128 => unreachable, // no 64-bit target has the wasm instruction set
        } else unreachable, // host-only build rejects non-host targets before LLVM codegen
        32 => if (comptime llvm_embedded.has_32bit) switch (kernel) {
            .dfa => llvm_embedded.utf8_dfa32_bc,
            .wasm_simd128 => if (comptime llvm_embedded.has_wasm) llvm_embedded.utf8_wasm_simd128_bc else unreachable, // host-only build rejects non-host targets before LLVM codegen
            .x86_ssse3, .aarch64_neon => unreachable, // no 32-bit target has these instruction sets
        } else unreachable, // host-only build rejects non-host targets before LLVM codegen
        else => null,
    };
}

test "core builtin roots include common LLVM declarations" {
    const common_roots = [_][:0]const u8{
        BuiltinFn.int_to_str.symbolName(),
        BuiltinFn.int_from_str.symbolName(),
        BuiltinFn.list_concat.symbolName(),
        BuiltinFn.list_incref_single_thread.symbolName(),
        BuiltinFn.list_decref_with_single_thread.symbolName(),
        BuiltinFn.incref_data_ptr_single_thread.symbolName(),
        BuiltinFn.decref_data_ptr_single_thread.symbolName(),
        BuiltinFn.box_decref_with_single_thread.symbolName(),
        BuiltinFn.erased_callable_decref_single_thread.symbolName(),
    };
    for (common_roots) |root| {
        try std.testing.expect(core_builtin_roots.has(root));
    }

    // The overflow helpers are roots in every payload.
    for (builtin_registry.overflow_root_symbols) |root| {
        try std.testing.expect(core_builtin_roots.has(root));
    }

    // `.full`-only wrappers are absent from the core payload, so they are not
    // valid core roots.
    try std.testing.expect(!core_builtin_roots.has(BuiltinFn.dec_sqrt.symbolName()));
    try std.testing.expect(!core_builtin_roots.has(BuiltinFn.hot_reload_enter.symbolName()));
}

/// LLVM-C linkage value for `internal`: a local definition, never an exported
/// symbol, and discarded by global DCE when unused.
const LLVMInternalLinkage: c_int = 8;
const LLVMAppendingLinkage: c_int = 7;

/// LLVM-C attribute index for function-level attributes (`~0U`).
const LLVMAttributeFunctionIndex: c_uint = 0xFFFFFFFF;

/// LLVM-C attribute index for return-value attributes.
const LLVMAttributeReturnIndex: c_uint = 0;

// LLVM archive kinds (object::Archive::Kind)
const LLVMArchiveKindGNU: c_int = 0;
const LLVMArchiveKindDarwin: c_int = 3;

/// Write the COFF import library `output_path` from the module definition
/// at `def_path`, for a DLL of the `machine` COFF machine type.
pub fn writeImportLibrary(
    gpa: Allocator,
    def_path: []const u8,
    machine: u16,
    output_path: []const u8,
) error{ OutOfMemory, ImportLibraryWriteFailed, LLVMNotAvailable }!void {
    if (comptime !llvm_available) {
        return error.LLVMNotAvailable;
    }
    const def_z = try gpa.dupeSentinel(u8, def_path, 0);
    defer gpa.free(def_z);
    const output_z = try gpa.dupeSentinel(u8, output_path, 0);
    defer gpa.free(output_z);
    if (llvm_externs.ZigLLVMWriteImportLibrary(def_z.ptr, machine, output_z.ptr, false)) {
        return error.ImportLibraryWriteFailed;
    }
}

/// Write a static archive containing the given input files. Inputs that are
/// themselves archives are flattened into the output, so the result never
/// nests archives. The archive gets a normal symbol table, so linkers can
/// resolve members lazily.
pub fn writeStaticArchive(
    gpa: Allocator,
    output_path: []const u8,
    input_paths: []const []const u8,
    roc_target: target.RocTarget,
) error{ OutOfMemory, ArchiveWriteFailed, LLVMNotAvailable }!void {
    if (comptime !llvm_available) {
        return error.LLVMNotAvailable;
    }
    const externs = llvm_externs;

    var arena_state = std.heap.ArenaAllocator.init(gpa);
    defer arena_state.deinit();
    const arena = arena_state.allocator();

    const output_z = try arena.dupeSentinel(u8, output_path, 0);
    const names = try arena.alloc([*:0]const u8, input_paths.len);
    for (input_paths, 0..) |path, i| {
        names[i] = try arena.dupeSentinel(u8, path, 0);
    }

    const kind: c_int = if (roc_target.toOsTag() == .macos) LLVMArchiveKindDarwin else LLVMArchiveKindGNU;

    if (externs.ZigLLVMWriteArchiveFlattened(output_z.ptr, names.ptr, names.len, kind)) {
        return error.ArchiveWriteFailed;
    }
}

/// The embedded private runtime bitcode `runtime_target` names.
fn privateRuntimeBitcode(runtime_target: target.RocTarget) []const u8 {
    for (llvm_private_runtimes.private_runtimes) |runtime| {
        if (runtime.target == runtime_target) return runtime.bitcode;
    }
    unreachable; // build.zig embeds a runtime for every target available in this build that llvmPrivateRuntimeTarget names
}

fn isPrivateRuntimeRoutine(name: []const u8) bool {
    for (builtins.shim_symbols.llvm_private_runtime_set) |routine| {
        if (std.mem.eql(u8, name, routine)) return true;
    }
    return false;
}

/// Parse bitcode embedded in this executable into a new module. The memory
/// buffer only views `bitcode`, and parsing materializes the whole module, so
/// the buffer is disposed of before returning.
fn parseEmbeddedBitcode(bitcode: []const u8, name: [*:0]const u8, out_module: *?*anyopaque) bool {
    const externs = llvm_externs;
    const buffer = externs.LLVMCreateMemoryBufferWithMemoryRange(bitcode.ptr, bitcode.len, name, 0);
    defer externs.LLVMDisposeMemoryBuffer(buffer);
    return externs.LLVMParseBitcode2(buffer, out_module) == 0;
}

/// Link the private runtime into `module` and give each routine of
/// `shim_symbols.llvm_private_runtime_set` it defines internal linkage, kept
/// through `llvm.compiler.used`. LLVM's code generator introduces its calls to
/// these routines after optimization; listing them there keeps the
/// definitions until then, without retaining them in a final link that
/// references none of them, so each call the code generator emits binds to
/// the object's own definition. Everything else in the runtime is internal
/// before linking and remains only where a routine uses it.
fn linkPrivateRuntime(module: ?*anyopaque, bitcode: []const u8, target_triple_z: [*:0]const u8) bool {
    const externs = llvm_externs;
    var runtime_module: ?*anyopaque = null;
    if (!parseEmbeddedBitcode(bitcode, "roc-llvm-private-runtime-bc", &runtime_module)) return false;
    externs.LLVMSetTarget(runtime_module, target_triple_z);
    externs.LLVMSetDataLayout(runtime_module, externs.LLVMGetDataLayoutStr(module));
    if (externs.LLVMGetNamedGlobal(runtime_module, "llvm.used")) |used| externs.LLVMDeleteGlobal(used);
    if (externs.LLVMGetNamedGlobal(runtime_module, "llvm.compiler.used")) |compiler_used| externs.LLVMDeleteGlobal(compiler_used);

    var func = externs.LLVMGetFirstFunction(runtime_module);
    while (func) |fv| : (func = externs.LLVMGetNextFunction(fv)) {
        if (externs.LLVMIsDeclaration(fv) != 0) continue;
        // The runtime is compiled for the lowest CPU its target names; the
        // target machine supplies the CPU this object is built for.
        externs.LLVMRemoveStringAttributeAtIndex(fv, LLVMAttributeFunctionIndex, "target-features", "target-features".len);
        externs.LLVMRemoveStringAttributeAtIndex(fv, LLVMAttributeFunctionIndex, "target-cpu", "target-cpu".len);
        if (!isPrivateRuntimeRoutine(valueName(fv))) externs.LLVMSetLinkage(fv, LLVMInternalLinkage);
    }
    var global = externs.LLVMGetFirstGlobal(runtime_module);
    while (global) |gv| : (global = externs.LLVMGetNextGlobal(gv)) {
        if (externs.LLVMIsDeclaration(gv) != 0) continue;
        if (!isPrivateRuntimeRoutine(valueName(gv))) externs.LLVMSetLinkage(gv, LLVMInternalLinkage);
    }
    var alias = externs.LLVMGetFirstGlobalAlias(runtime_module);
    while (alias) |av| : (alias = externs.LLVMGetNextGlobalAlias(av)) {
        if (!isPrivateRuntimeRoutine(valueName(av))) externs.LLVMSetLinkage(av, LLVMInternalLinkage);
    }
    externs.ZigLLVMRunGlobalDCE(runtime_module);

    // Linking resolves the module's declarations of these routines to the
    // runtime's definitions and destroys runtime_module.
    if (externs.LLVMLinkModules2(module, runtime_module) != 0) return false;

    std.debug.assert(externs.LLVMGetNamedGlobal(module, "llvm.compiler.used") == null);
    var kept: [builtins.shim_symbols.llvm_private_runtime_set.len]?*anyopaque = undefined;
    var kept_len: usize = 0;
    for (builtins.shim_symbols.llvm_private_runtime_set) |routine| {
        const definition = externs.LLVMGetNamedFunction(module, routine.ptr) orelse
            externs.LLVMGetNamedGlobal(module, routine.ptr) orelse
            externs.LLVMGetNamedGlobalAlias(module, routine.ptr, routine.len) orelse
            continue;
        if (externs.LLVMIsDeclaration(definition) != 0) continue;
        externs.LLVMSetLinkage(definition, LLVMInternalLinkage);
        kept[kept_len] = definition;
        kept_len += 1;
    }
    if (kept_len == 0) return true;

    const ptr_type = externs.LLVMPointerTypeInContext(externs.LLVMGetModuleContext(module), 0);
    const used = externs.LLVMAddGlobal(module, externs.LLVMArrayType2(ptr_type, kept_len), "llvm.compiler.used");
    externs.LLVMSetLinkage(used, LLVMAppendingLinkage);
    externs.LLVMSetSection(used, "llvm.metadata");
    externs.LLVMSetInitializer(used, externs.LLVMConstArray2(ptr_type, &kept, kept_len));
    return true;
}

fn valueName(value: ?*anyopaque) []const u8 {
    var name_len: usize = 0;
    const name_ptr = llvm_externs.LLVMGetValueName2(value, &name_len);
    return name_ptr[0..name_len];
}

/// Initialize LLVM targets (must be called once before using LLVM)
pub fn initializeLLVM() void {
    if (comptime !llvm_available) {
        return;
    }
    const externs = llvm_externs;
    externs.ZigLLVMInitializeAllTargets();
}

/// Compile LLVM bitcode file to object file
pub fn compileBitcodeToObject(gpa: Allocator, std_io: std.Io, config: CompileConfig) (Allocator.Error || error{LLVMNotAvailable})!bool {
    if (comptime !llvm_available) {
        try renderLLVMNotAvailableError(gpa, config.report_config);
        return error.LLVMNotAvailable;
    }

    const externs = llvm_externs;

    std.log.debug("Starting bitcode to object compilation", .{});
    std.log.debug("Input: {s} -> Output: {s}", .{ config.input_path, config.output_path });
    std.log.debug("Target: {} ({s})", .{ config.target, config.target.toTriple() });
    std.log.debug("Optimization: {}", .{config.optimization});
    std.log.debug("CPU: '{s}', Features: '{s}'", .{ config.cpu, config.features });

    // Verify input file exists
    std.Io.Dir.cwd().access(std_io, config.input_path, .{}) catch |err| {
        try renderFileNotAccessibleError(gpa, config.input_path, err, config.report_config);
        return false;
    };

    // 1. Initialize LLVM targets
    std.log.debug("Initializing LLVM targets...", .{});
    initializeLLVM();
    std.log.debug("LLVM targets initialized successfully", .{});

    // 2. Load bitcode file
    std.log.debug("Loading bitcode file: {s}", .{config.input_path});
    var mem_buf: ?*anyopaque = null;
    var error_message: [*:0]u8 = undefined;

    const bitcode_path_z = try gpa.dupeSentinel(u8, config.input_path, 0);
    defer gpa.free(bitcode_path_z);

    if (externs.LLVMCreateMemoryBufferWithContentsOfFile(bitcode_path_z.ptr, &mem_buf, &error_message) != 0) {
        try renderLLVMError(gpa, "Bitcode Load Error", "Failed to load bitcode file.", std.mem.span(error_message), config.report_config);
        externs.LLVMDisposeMessage(error_message);
        return false;
    }
    defer if (mem_buf) |buf| externs.LLVMDisposeMemoryBuffer(buf);
    std.log.debug("Bitcode file loaded successfully", .{});

    // 3. Parse bitcode into module
    std.log.debug("Parsing bitcode into LLVM module...", .{});
    var module: ?*anyopaque = null;
    if (externs.LLVMParseBitcode(mem_buf, &module, &error_message) != 0) {
        try renderLLVMError(gpa, "Bitcode Parse Error", "Failed to parse bitcode.", std.mem.span(error_message), config.report_config);
        externs.LLVMDisposeMessage(error_message);
        return false;
    }
    defer if (module) |mod| externs.LLVMDisposeModule(mod);
    std.log.debug("Bitcode parsed successfully", .{});

    // 4. Get target triple and set it on the module
    const target_triple = config.target.toTriple();
    const target_triple_z = try gpa.dupeSentinel(u8, target_triple, 0);
    defer gpa.free(target_triple_z);

    std.log.debug("Setting target triple on module: {s}", .{target_triple});
    externs.LLVMSetTarget(module, target_triple_z.ptr);
    std.log.debug("Target triple set successfully", .{});

    // LLVM builds link builtin bitcode before optimization and emit the used
    // builtin definitions from the merged app object. There is no roc_builtins.o
    // in LLVM final links, so builtin definitions remain real definitions (not
    // available_externally). Builtin aliases and definitions are internalized
    // after app references are resolved so LLVM and the final linker can remove
    // unused builtin code.
    if (config.link_builtins) |linked_builtins| {
        var app_defs = std.StringHashMap(void).init(gpa);
        defer {
            var keys = app_defs.keyIterator();
            while (keys.next()) |k| gpa.free(k.*);
            app_defs.deinit();
        }

        var app_decls = std.StringHashMap(void).init(gpa);
        defer {
            var keys = app_decls.keyIterator();
            while (keys.next()) |k| gpa.free(k.*);
            app_decls.deinit();
        }

        var pre_func = externs.LLVMGetFirstFunction(module);
        while (pre_func) |fv| : (pre_func = externs.LLVMGetNextFunction(fv)) {
            var name_len: usize = 0;
            const name_ptr = externs.LLVMGetValueName2(fv, &name_len);
            const name_slice = name_ptr[0..name_len];
            const name = try gpa.dupe(u8, name_slice);
            errdefer gpa.free(name);
            if (externs.LLVMIsDeclaration(fv) != 0) {
                try app_decls.put(name, {});
            } else {
                try app_defs.put(name, {});
            }
        }

        var pre_global = externs.LLVMGetFirstGlobal(module);
        while (pre_global) |gv| : (pre_global = externs.LLVMGetNextGlobal(gv)) {
            var name_len: usize = 0;
            const name_ptr = externs.LLVMGetValueName2(gv, &name_len);
            const name_slice = name_ptr[0..name_len];
            const name = try gpa.dupe(u8, name_slice);
            errdefer gpa.free(name);
            if (externs.LLVMIsDeclaration(gv) != 0) {
                try app_decls.put(name, {});
            } else {
                try app_defs.put(name, {});
            }
        }

        var pre_alias = externs.LLVMGetFirstGlobalAlias(module);
        while (pre_alias) |av| : (pre_alias = externs.LLVMGetNextGlobalAlias(av)) {
            var name_len: usize = 0;
            const name_ptr = externs.LLVMGetValueName2(av, &name_len);
            const name = try gpa.dupe(u8, name_ptr[0..name_len]);
            errdefer gpa.free(name);
            try app_defs.put(name, {});
        }

        const builtins_bc = selectBuiltinBitcode(config.target.ptrBitWidth(), &app_decls, linked_builtins.host_call_extern, linked_builtins.stack_checked);
        if (builtins_bc.len == 0) {
            std.log.err("No embedded builtin bitcode for {d}-bit target pointers", .{config.target.ptrBitWidth()});
            return false;
        }

        var builtins_module: ?*anyopaque = null;
        // Every exit before builtins_module is linked into module disposes of
        // it; linking destroys it, so linking clears this.
        defer if (builtins_module) |unlinked| externs.LLVMDisposeModule(unlinked);
        if (parseEmbeddedBitcode(builtins_bc, "roc-builtins-bc", &builtins_module)) {
            externs.LLVMSetTarget(builtins_module, target_triple_z.ptr);
            externs.LLVMSetDataLayout(builtins_module, externs.LLVMGetDataLayoutStr(module));
            if (selectSha256RoundsBitcode(config.target.ptrBitWidth(), linked_builtins.sha256_rounds)) |rounds_bc| {
                var rounds_module: ?*anyopaque = null;
                if (!parseEmbeddedBitcode(rounds_bc, "roc-sha256-rounds-bc", &rounds_module)) {
                    std.log.err("Failed to parse SHA-256 rounds bitcode", .{});
                    return false;
                }
                externs.LLVMSetTarget(rounds_module, target_triple_z.ptr);
                externs.LLVMSetDataLayout(rounds_module, externs.LLVMGetDataLayoutStr(module));
                // Linking destroys rounds_module; its definition then prunes
                // and merges with the rest of the builtins.
                if (externs.LLVMLinkModules2(builtins_module, rounds_module) != 0) {
                    std.log.err("Failed to link SHA-256 rounds bitcode into builtin bitcode", .{});
                    return false;
                }
            }
            if (selectUtf8KernelBitcode(config.target.ptrBitWidth(), linked_builtins.utf8_kernel)) |kernel_bc| {
                var kernel_module: ?*anyopaque = null;
                if (!parseEmbeddedBitcode(kernel_bc, "roc-utf8-kernel-bc", &kernel_module)) {
                    std.log.err("Failed to parse UTF-8 kernel bitcode", .{});
                    return false;
                }
                externs.LLVMSetTarget(kernel_module, target_triple_z.ptr);
                externs.LLVMSetDataLayout(kernel_module, externs.LLVMGetDataLayoutStr(module));
                // Linking destroys kernel_module; its definition then prunes
                // and merges with the rest of the builtins.
                if (externs.LLVMLinkModules2(builtins_module, kernel_module) != 0) {
                    std.log.err("Failed to link UTF-8 kernel bitcode into builtin bitcode", .{});
                    return false;
                }
            }
            if (externs.LLVMGetNamedGlobal(builtins_module, "llvm.used")) |used| {
                externs.LLVMDeleteGlobal(used);
            }
            if (externs.LLVMGetNamedGlobal(builtins_module, "llvm.compiler.used")) |compiler_used| {
                externs.LLVMDeleteGlobal(compiler_used);
            }

            var builtin_alias = externs.LLVMGetFirstGlobalAlias(builtins_module);
            while (builtin_alias) |a| : (builtin_alias = externs.LLVMGetNextGlobalAlias(a)) {
                var name_len: usize = 0;
                const name_ptr = externs.LLVMGetValueName2(a, &name_len);
                if (!app_decls.contains(name_ptr[0..name_len])) {
                    externs.LLVMSetLinkage(a, LLVMInternalLinkage);
                }
            }

            const inlinehint_kind = externs.LLVMGetEnumAttributeKindForName("inlinehint", "inlinehint".len);
            const inlinehint_attr = externs.LLVMCreateEnumAttribute(externs.LLVMGetModuleContext(builtins_module), inlinehint_kind, 0);
            const alwaysinline_kind = externs.LLVMGetEnumAttributeKindForName("alwaysinline", "alwaysinline".len);
            const alwaysinline_attr = externs.LLVMCreateEnumAttribute(externs.LLVMGetModuleContext(builtins_module), alwaysinline_kind, 0);
            var builtin_func = externs.LLVMGetFirstFunction(builtins_module);
            while (builtin_func) |fv| : (builtin_func = externs.LLVMGetNextFunction(fv)) {
                if (externs.LLVMIsDeclaration(fv) != 0) continue;
                externs.LLVMRemoveStringAttributeAtIndex(fv, LLVMAttributeFunctionIndex, "target-features", "target-features".len);
                externs.LLVMRemoveStringAttributeAtIndex(fv, LLVMAttributeFunctionIndex, "target-cpu", "target-cpu".len);

                var name_len: usize = 0;
                const name_ptr = externs.LLVMGetValueName2(fv, &name_len);
                const name = name_ptr[0..name_len];
                switch (linkedBuiltinInlining(name, config.optimization)) {
                    .always => externs.LLVMAddAttributeAtIndex(fv, LLVMAttributeFunctionIndex, alwaysinline_attr),
                    .hint => externs.LLVMAddAttributeAtIndex(fv, LLVMAttributeFunctionIndex, inlinehint_attr),
                    .cost_model => {},
                }

                if (!app_decls.contains(name)) {
                    externs.LLVMSetLinkage(fv, LLVMInternalLinkage);
                }
            }

            var builtin_global = externs.LLVMGetFirstGlobal(builtins_module);
            while (builtin_global) |gv| : (builtin_global = externs.LLVMGetNextGlobal(gv)) {
                if (externs.LLVMIsDeclaration(gv) != 0) continue;
                var name_len: usize = 0;
                const name_ptr = externs.LLVMGetValueName2(gv, &name_len);
                if (!app_decls.contains(name_ptr[0..name_len])) {
                    externs.LLVMSetLinkage(gv, LLVMInternalLinkage);
                }
            }

            externs.ZigLLVMRunGlobalDCE(builtins_module);
            const link_failed = externs.LLVMLinkModules2(module, builtins_module) != 0;
            builtins_module = null;
            if (!link_failed) {
                // Resolve @export aliases (clean builtin name -> dev_wrappers.* fn)
                // so calls target the real function directly and can be inlined.
                var alias = externs.LLVMGetFirstGlobalAlias(module);
                while (alias) |a| : (alias = externs.LLVMGetNextGlobalAlias(a)) {
                    var name_len: usize = 0;
                    const name_ptr = externs.LLVMGetValueName2(a, &name_len);
                    if (app_defs.contains(name_ptr[0..name_len])) continue;
                    if (externs.LLVMAliasGetAliasee(a)) |aliasee| {
                        externs.LLVMReplaceAllUsesWith(a, aliasee);
                    }
                    externs.LLVMSetLinkage(a, LLVMInternalLinkage);
                }

                var post_func = externs.LLVMGetFirstFunction(module);
                while (post_func) |fv| : (post_func = externs.LLVMGetNextFunction(fv)) {
                    if (externs.LLVMIsDeclaration(fv) != 0) continue;
                    var name_len: usize = 0;
                    const name_ptr = externs.LLVMGetValueName2(fv, &name_len);
                    if (!app_defs.contains(name_ptr[0..name_len])) {
                        // Strip target-cpu/target-features so the inliner considers
                        // the builtin compatible with the app functions. The target
                        // machine still controls CPU/features at codegen.
                        externs.LLVMRemoveStringAttributeAtIndex(fv, LLVMAttributeFunctionIndex, "target-features", "target-features".len);
                        externs.LLVMRemoveStringAttributeAtIndex(fv, LLVMAttributeFunctionIndex, "target-cpu", "target-cpu".len);
                        externs.LLVMSetLinkage(fv, LLVMInternalLinkage);
                    }
                }

                var post_global = externs.LLVMGetFirstGlobal(module);
                while (post_global) |gv| : (post_global = externs.LLVMGetNextGlobal(gv)) {
                    if (externs.LLVMIsDeclaration(gv) != 0) continue;
                    var name_len: usize = 0;
                    const name_ptr = externs.LLVMGetValueName2(gv, &name_len);
                    if (!app_defs.contains(name_ptr[0..name_len])) {
                        externs.LLVMSetLinkage(gv, LLVMInternalLinkage);
                    }
                }

                // The host ABI guarantees `roc_alloc` and `roc_realloc` never
                // return null, which the builtins' Zig declarations cannot
                // tell LLVM on their own.
                const nonnull_kind = externs.LLVMGetEnumAttributeKindForName("nonnull", "nonnull".len);
                const nonnull_attr = externs.LLVMCreateEnumAttribute(externs.LLVMGetModuleContext(module), nonnull_kind, 0);
                for ([_][*:0]const u8{ builtins.shim_symbols.roc_alloc, builtins.shim_symbols.roc_realloc }) |symbol| {
                    if (externs.LLVMGetNamedFunction(module, symbol)) |fv| {
                        externs.LLVMAddAttributeAtIndex(fv, LLVMAttributeReturnIndex, nonnull_attr);
                    }
                }
                externs.ZigLLVMRunGlobalDCE(module);
            } else {
                std.log.err("Failed to link builtin bitcode into app module", .{});
                return false;
            }
        } else {
            std.log.err("Failed to parse builtin bitcode", .{});
            return false;
        }
    }

    if (config.private_runtime) {
        if (config.target.llvmPrivateRuntimeTarget()) |runtime_target| {
            if (!linkPrivateRuntime(module, privateRuntimeBitcode(runtime_target), target_triple_z.ptr)) {
                std.log.err("Failed to link the LLVM private runtime for {s}", .{@tagName(runtime_target)});
                return false;
            }
        }
    }

    // A size build optimizes every function the module defines for size:
    // the emitted procedures, their wrappers and helpers, the linked
    // builtins and the private runtime. `optsize` and `minsize` are per
    // function, not per pipeline: without them the `Oz` pipeline's inliner
    // and loop passes keep their speed thresholds inside every function.
    if (config.optimization == .size) {
        const context = externs.LLVMGetModuleContext(module);
        const optsize_attr = externs.LLVMCreateEnumAttribute(context, externs.LLVMGetEnumAttributeKindForName("optsize", "optsize".len), 0);
        const minsize_attr = externs.LLVMCreateEnumAttribute(context, externs.LLVMGetEnumAttributeKindForName("minsize", "minsize".len), 0);
        var defined = externs.LLVMGetFirstFunction(module);
        while (defined) |fv| : (defined = externs.LLVMGetNextFunction(fv)) {
            if (externs.LLVMIsDeclaration(fv) != 0) continue;
            externs.LLVMAddAttributeAtIndex(fv, LLVMAttributeFunctionIndex, optsize_attr);
            externs.LLVMAddAttributeAtIndex(fv, LLVMAttributeFunctionIndex, minsize_attr);
        }
    }

    // 5. Create target
    std.log.debug("Getting LLVM target for triple: {s}", .{target_triple});
    var llvm_target: ?*anyopaque = null;
    if (externs.LLVMGetTargetFromTriple(target_triple_z.ptr, &llvm_target, &error_message) != 0) {
        try renderTargetError(gpa, target_triple, std.mem.span(error_message), config.report_config);
        externs.LLVMDisposeMessage(error_message);
        return false;
    }
    std.log.debug("LLVM target obtained successfully", .{});

    // 6. Create target machine
    const cpu_z = try gpa.dupeSentinel(u8, config.cpu, 0);
    defer gpa.free(cpu_z);
    const features_z = try gpa.dupeSentinel(u8, config.features, 0);
    defer gpa.free(features_z);

    std.log.debug("Creating target machine with CPU='{s}', Features='{s}'", .{ config.cpu, config.features });
    const target_machine = externs.ZigLLVMCreateTargetMachine(
        llvm_target,
        target_triple_z.ptr,
        cpu_z.ptr,
        features_z.ptr,
        config.optimization.toLLVMCodeGenLevel(),
        if (config.pic) LLVMRelocPIC else LLVMRelocDefault,
        LLVMCodeModelDefault,
        true, // function_sections
        true, // data_sections
        .ZigLLVMABITypeDefault, // float_abi
        null, // abi_name
        false, // emulated_tls
    );
    if (target_machine == null) {
        try renderTargetMachineError(gpa, target_triple, config.cpu, config.features, config.report_config);
        return false;
    }
    defer externs.LLVMDisposeTargetMachine(target_machine);
    std.log.debug("Target machine created successfully", .{});

    // 7. Prepare output path
    const object_path_z = try gpa.dupeSentinel(u8, config.output_path, 0);
    defer gpa.free(object_path_z);

    // 8. Emit object file
    std.log.debug("Emitting object file to: {s}", .{config.output_path});
    var emit_error_message: [*:0]u8 = undefined;

    const coverage_options = sanitizerCoverageOptions(config.fuzz);

    // Flip `dump_llvm_artifacts` to true while working on the compiler to get
    // the optimized LLVM IR for each object written into the current directory
    // as `<object name>.ll`. Reading it is the only way to tell whether a given
    // instruction sequence was decided in the middle end or during instruction
    // selection -- final disassembly alone leaves you guessing which stage is
    // responsible.
    //
    // It lands in the current directory rather than beside the object because
    // objects are built inside a temporary directory that is deleted when the
    // build finishes, which would take the dump with it.
    //
    // Only the IR is emitted, not assembly: asking this entry point for both an
    // object file and a .s runs code generation over the module twice, which
    // fails with duplicate symbol definitions.
    //
    // This is deliberately a constant rather than a CLI flag: it is a tool for
    // people changing code generation, not a supported output format, and
    // wiring it to a flag would mean committing to its behavior.
    const ir_path_z: ?[:0]u8 = if (dump_llvm_artifacts)
        try std.fmt.allocPrintSentinel(gpa, "{s}.ll", .{std.fs.path.basename(config.output_path)}, 0)
    else
        null;
    defer if (ir_path_z) |p| gpa.free(p);

    // The glue `malloc`s the report and hands ownership to us on success.
    var llvm_time_report: ?[*:0]u8 = null;

    const extra_bin_filenames = try gpa.alloc([*:0]const u8, config.extra_output_paths.len);
    defer gpa.free(extra_bin_filenames);
    for (extra_bin_filenames, config.extra_output_paths) |*c_path, path| c_path.* = path.ptr;
    var bin_files_written: c_uint = 0;

    const emit_options = ZigLLVMEmitOptions{
        // App object debug output is controlled by the user's --debug flag.
        .is_debug = config.debug,
        .ir_opt_level = config.optimization.toLLVMIRLevel(),
        .time_report_out = if (config.time_report != null) &llvm_time_report else null,
        .tsan = false,
        .sancov = config.fuzz,
        .lto = .ZigLLVMThinOrFullLTOPhase_None,
        .allow_fast_isel = false,
        .allow_machine_outliner = true,
        .asm_filename = null,
        .bin_filename = object_path_z.ptr,
        .llvm_ir_filename = if (ir_path_z) |p| p.ptr else null,
        .bitcode_filename = null,
        .coverage = coverage_options,
        .no_target_libcalls = config.no_target_libcalls,
        .lower_memory_intrinsics_to_loops = config.lower_memory_intrinsics_to_loops,
        .extra_bin_filenames = extra_bin_filenames.ptr,
        .extra_bin_filename_count = @intCast(extra_bin_filenames.len),
        .codegen_threads = config.codegen_threads,
        .bin_files_written = &bin_files_written,
    };

    // LLVM keeps this limit in process-wide options that code generation
    // reads, so every compile sets it, to its own value, before it emits.
    externs.ZigLLVMSetMemoryIntrinsicStoreLimit(config.memory_intrinsic_stores.llvmOptionValue());
    const emit_result = externs.ZigLLVMTargetMachineEmitToFile(
        target_machine,
        module,
        &emit_error_message,
        &emit_options,
    );

    if (emit_result) {
        try renderEmitError(gpa, config.output_path, std.mem.span(emit_error_message), config.report_config);
        externs.LLVMDisposeMessage(emit_error_message);
        return false;
    }

    if (config.time_report) |report| {
        // The glue leaves the report null on success only when its `malloc` failed.
        const llvm_text = llvm_time_report orelse return error.OutOfMemory;
        defer externs.LLVMDisposeMessage(llvm_text);
        report.text = try report.allocator.dupe(u8, std.mem.span(llvm_text));
    }

    if (config.objects_written) |written| written.* = bin_files_written;
    std.log.debug("Successfully compiled bitcode to object file: {s}", .{config.output_path});
    return true;
}

const LinkedBuiltinInlining = enum { always, hint, cost_model };

const pinned_inline_suffixes = [_][]const u8{
    "roc_builtins_list_append_unsafe",
    "roc_builtins_list_append_range_within_unsafe",
    "roc_builtins_list_slack_unique",
    "roc_builtins_list_replace",
    "roc_builtins_list_owned_unique",
    "roc_builtins_str_concat",
};

const unhinted_suffixes = [_][]const u8{
    "roc_builtins_str_from_parts",
};

/// In a speed build, hot list and string builtins sit right at the
/// inliner's default threshold once a caller grows: nudge every
/// linked builtin with inlinehint so a large decode loop keeps its
/// append and copy helpers inline, matching how the emitted procs
/// are declared. A size build gives no hint: every function in the
/// module is marked `minsize`, and LLVM's size cost model
/// decides each call on the callee's size alone.
///
/// The hint is only a cost-model bonus, and the inliner still
/// declines these helpers once a caller crosses its size budget --
/// at which point a hot loop's straight-line appends degrade into
/// out-of-line calls exactly where staying inline matters most.
/// The unchecked leaf helpers behind that failure are pinned with
/// alwaysinline in every mode: they are tiny and non-recursive, so
/// inlining them is right at any caller size.
/// The str concat wrapper is pinned for the same reason: its small-into-
/// small path is a few word operations that only pay off in registers
/// at the call site, and every other case is already a call to its
/// noinline out-of-line half. The str append wrapper, which generated
/// renderings join their pieces with, is not pinned: it is only the
/// call to that out-of-line half, so it gets the hint like any other
/// linked builtin, and a copy of it at a site is a call for a call.
///
/// The interpolation builtin gets no hint: its whole body (summing
/// the part lengths, choosing a small or heap result, and copying
/// each part with its own small-or-heap branch) is the work, so a
/// copy at each interpolation site saves only a call next to that
/// allocation and those copies while repeating every branch. A
/// function building many interpolated strings would otherwise hold
/// one copy per string, and LLVM passes that walk the dominator
/// chain at each instruction take time quadratic in how many there
/// are. Without the hint, LLVM's cost model decides each site on
/// its own.
fn linkedBuiltinInlining(name: []const u8, optimization: OptimizationLevel) LinkedBuiltinInlining {
    for (pinned_inline_suffixes) |suffix| {
        if (std.mem.endsWith(u8, name, suffix)) return .always;
    }
    if (optimization == .size) return .cost_model;
    for (unhinted_suffixes) |suffix| {
        if (std.mem.endsWith(u8, name, suffix)) return .cost_model;
    }
    return .hint;
}

test "linked builtin inlining keeps interpolation to the cost model and hints the rest" {
    try std.testing.expectEqual(LinkedBuiltinInlining.cost_model, linkedBuiltinInlining("dev_wrappers.roc_builtins_str_from_parts", .speed));
    try std.testing.expectEqual(LinkedBuiltinInlining.always, linkedBuiltinInlining("dev_wrappers.roc_builtins_str_concat", .speed));
    try std.testing.expectEqual(LinkedBuiltinInlining.always, linkedBuiltinInlining("dev_wrappers.roc_builtins_str_concat", .size));
    try std.testing.expectEqual(LinkedBuiltinInlining.hint, linkedBuiltinInlining("dev_wrappers.roc_builtins_str_append", .speed));
    try std.testing.expectEqual(LinkedBuiltinInlining.cost_model, linkedBuiltinInlining("dev_wrappers.roc_builtins_str_append", .size));
}

test "LLVM optimization option mapping" {
    try std.testing.expectEqual(LLVMCodeGenLevelDefault, OptimizationLevel.size.toLLVMCodeGenLevel());
    try std.testing.expectEqual(LLVMCodeGenLevelAggressive, OptimizationLevel.speed.toLLVMCodeGenLevel());
    try std.testing.expectEqual(ZigLLVMIROptimizationLevel.oz, OptimizationLevel.size.toLLVMIRLevel());
    try std.testing.expectEqual(ZigLLVMIROptimizationLevel.o3, OptimizationLevel.speed.toLLVMIRLevel());
}

test "libFuzzer sanitizer coverage options" {
    const disabled = sanitizerCoverageOptions(false);
    try std.testing.expectEqual(ZigLLVMCoverageType.ZigLLVMCoverageType_None, disabled.CoverageType);
    try std.testing.expect(!disabled.TraceCmp);
    try std.testing.expect(!disabled.IndirectCalls);
    try std.testing.expect(!disabled.Inline8bitCounters);
    try std.testing.expect(!disabled.PCTable);
    try std.testing.expect(!disabled.StackDepth);

    const enabled = sanitizerCoverageOptions(true);
    try std.testing.expectEqual(ZigLLVMCoverageType.ZigLLVMCoverageType_Edge, enabled.CoverageType);
    try std.testing.expect(enabled.IndirectCalls);
    try std.testing.expect(enabled.TraceCmp);
    try std.testing.expect(enabled.Inline8bitCounters);
    try std.testing.expect(enabled.PCTable);
    try std.testing.expect(enabled.StackDepth);
}

/// Check if LLVM is available
pub fn isLLVMAvailable() bool {
    return llvm_available;
}

// --- Error Reporting Helpers ---

fn renderLLVMNotAvailableError(allocator: Allocator, config: reporting.ReportingConfig) Allocator.Error!void {
    var report = try reporting.Report.init(allocator, "LLVM Not Available", "LLVM is not available at compile time.", .fatal, .build);
    defer report.deinit();

    try report.document.addLineBreak();
    try report.document.addText("This binary was built without LLVM support.");
    try report.document.addLineBreak();
    try report.document.addText("To use this feature, rebuild roc with LLVM enabled.");
    try report.document.addLineBreak();

    renderReportToStderr(&report, config);
}

fn renderFileNotAccessibleError(
    allocator: Allocator,
    path: []const u8,
    err: std.Io.Dir.AccessError,
    config: reporting.ReportingConfig,
) Allocator.Error!void {
    var report = try reporting.Report.init(allocator, "File Not Accessible", "Input bitcode file does not exist or is not accessible.", .fatal, .build);
    defer report.deinit();

    try report.document.addLineBreak();
    try report.document.addText("    ");
    try report.document.addAnnotated(path, .path);
    try report.document.addLineBreaks(2);
    try report.document.addText("Error: ");
    try report.document.addAnnotated(@errorName(err), .error_highlight);
    try report.document.addLineBreak();

    renderReportToStderr(&report, config);
}

fn renderLLVMError(
    allocator: Allocator,
    title: []const u8,
    message: []const u8,
    llvm_message: []const u8,
    config: reporting.ReportingConfig,
) Allocator.Error!void {
    var report = try reporting.Report.init(allocator, title, message, .fatal, .build);
    defer report.deinit();

    try report.document.addLineBreak();
    try addLlvmErrorLine(&report, llvm_message);

    renderReportToStderr(&report, config);
}

fn renderTargetError(
    allocator: Allocator,
    triple: []const u8,
    llvm_message: []const u8,
    config: reporting.ReportingConfig,
) Allocator.Error!void {
    var report = try reporting.Report.init(allocator, "Invalid Target", "Failed to get LLVM target for triple.", .fatal, .build);
    defer report.deinit();

    try report.document.addLineBreak();
    try report.document.addText("    ");
    try report.document.addAnnotated(triple, .emphasized);
    try report.document.addLineBreaks(2);
    try addLlvmErrorLine(&report, llvm_message);

    renderReportToStderr(&report, config);
}

fn renderTargetMachineError(
    allocator: Allocator,
    triple: []const u8,
    cpu: []const u8,
    features: []const u8,
    config: reporting.ReportingConfig,
) Allocator.Error!void {
    var report = try reporting.Report.init(allocator, "Target Machine Error", "Failed to create LLVM target machine with configuration.", .fatal, .build);
    defer report.deinit();

    try report.document.addLineBreak();
    try report.document.addText("    Triple:   ");
    try report.document.addAnnotated(triple, .emphasized);
    try report.document.addLineBreak();
    try report.document.addText("    CPU:      ");
    if (cpu.len > 0) {
        try report.document.addAnnotated(cpu, .emphasized);
    } else {
        try report.document.addText("(default)");
    }
    try report.document.addLineBreak();
    try report.document.addText("    Features: ");
    if (features.len > 0) {
        try report.document.addAnnotated(features, .emphasized);
    } else {
        try report.document.addText("(default)");
    }
    try report.document.addLineBreaks(2);
    try report.document.addText("This may indicate an unsupported target configuration.");
    try report.document.addLineBreak();

    renderReportToStderr(&report, config);
}

fn renderEmitError(
    allocator: Allocator,
    output_path: []const u8,
    llvm_message: []const u8,
    config: reporting.ReportingConfig,
) Allocator.Error!void {
    var report = try reporting.Report.init(allocator, "Object File Emit Error", "Failed to emit object file.", .fatal, .build);
    defer report.deinit();

    try report.document.addLineBreak();
    try report.document.addText("    Output: ");
    try report.document.addAnnotated(output_path, .path);
    try report.document.addLineBreaks(2);
    try addLlvmErrorLine(&report, llvm_message);

    renderReportToStderr(&report, config);
}
