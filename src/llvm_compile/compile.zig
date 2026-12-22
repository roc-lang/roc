//! LLVM Native Compilation Module
//!
//! This module compiles LLVM bitcode to native artifacts. It handles:
//! 1. Parse bitcode into an LLVM module
//! 2. Merge builtin functions into the module
//! 3. Compile to a native object file
//!
//! The evaluator compiles to a relocatable object whose bytes the compiler's
//! own loader (`vendor_relocatable_loader`) places, relocates, and binds to
//! the compiler's host symbols in-process.

const std = @import("std");
const builtin = @import("builtin");
const build_options = @import("build_options");
const dev_diagnostics = @import("base").dev_diagnostics;
const bindings = @import("vendor_llvm_compile_bindings");
const llvm_embedded = @import("llvm_embedded");
const builtins = @import("builtins");
const builtin_registry = builtins.builtin_registry;

const Allocator = std.mem.Allocator;

const HostOs = enum {
    windows,
    macos,
    elf,
    other,
};

const host_os: HostOs = switch (builtin.os.tag) {
    .windows => .windows,
    .macos => .macos,
    .linux, .freebsd, .openbsd, .netbsd => .elf,
    .freestanding,
    .other,
    .contiki,
    .fuchsia,
    .hermit,
    .managarm,
    .haiku,
    .hurd,
    .illumos,
    .plan9,
    .rtems,
    .serenity,
    .driverkit,
    .dragonfly,
    .ios,
    .maccatalyst,
    .tvos,
    .visionos,
    .watchos,
    .uefi,
    .wiiu,
    .@"switch",
    .gba,
    .psx,
    .tios,
    .ashetos,
    .@"3ds",
    .ps3,
    .ps4,
    .ps5,
    .psp,
    .vita,
    .emscripten,
    .wasi,
    .amdhsa,
    .amdpal,
    .cuda,
    .mesa3d,
    .nvcl,
    .opencl,
    .opengl,
    .vulkan,
    => .other,
};

// Platform-specific i128 ABI Handling
//
// When calling into separately compiled Zig builtins (e.g., Dec operations),
// the i128 type may be represented differently depending on the platform:
//
//   - Windows:     <2 x i64> vector type (MSVC doesn't support native i128)
//   - macOS ARM64: [2 x i64] array type (ARM64 ABI convention)
//   - Other:       Native i128 type
//
// These helpers handle the conversion between platform-specific representations
// and native i128/u128 types.

/// Represents an i128 value in the platform-specific ABI format.
/// On most platforms this is just i128, but Windows uses a 2xi64 vector
/// and macOS ARM64 uses a 2xi64 array.
pub const I128Arg = switch (host_os) {
    .windows => extern struct { lo: u64, hi: u64 },
    .macos => if (builtin.cpu.arch == .aarch64)
        extern struct { lo: u64, hi: u64 }
    else
        i128,
    .elf, .other => i128,
};

/// Convert a platform-specific i128 representation to native i128.
/// Used when receiving i128 return values from separately compiled Zig builtins.
pub fn normalizeI128Return(arg: I128Arg) i128 {
    return switch (host_os) {
        .windows => @as(i128, arg.hi) << 64 | @as(i128, arg.lo),
        .macos => if (builtin.cpu.arch == .aarch64)
            @as(i128, arg.hi) << 64 | @as(i128, arg.lo)
        else
            arg,
        .elf, .other => arg,
    };
}

/// Convert a native i128 to the platform-specific representation.
/// Used when passing i128 arguments to separately compiled Zig builtins.
pub fn prepareI128Arg(value: i128) I128Arg {
    return switch (host_os) {
        .windows => .{
            .lo = @truncate(@as(u128, @bitCast(value))),
            .hi = @truncate(@as(u128, @bitCast(value)) >> 64),
        },
        .macos => if (builtin.cpu.arch == .aarch64) .{
            .lo = @truncate(@as(u128, @bitCast(value))),
            .hi = @truncate(@as(u128, @bitCast(value)) >> 64),
        } else value,
        .elf, .other => value,
    };
}

/// Convert a platform-specific u128 representation to native u128.
/// Used when receiving u128 return values from separately compiled Zig builtins.
pub fn normalizeU128Return(arg: I128Arg) u128 {
    return @bitCast(normalizeI128Return(arg));
}

/// Convert a native u128 to the platform-specific representation.
/// Used when passing u128 arguments to separately compiled Zig builtins.
pub fn prepareU128Arg(value: u128) I128Arg {
    return prepareI128Arg(@bitCast(value));
}

/// Errors that can occur during LLVM compilation.
pub const Error = error{
    OutOfMemory,
    BitcodeParseError,
    ModuleLinkFailed,
    /// No bitcode modules were handed to the emitter.
    NoBitcodeModules,
    /// LLVM does not recognise the target triple the module asked for.
    UnsupportedLlvmTriple,
    /// No embedded builtin bitcode matches the target's pointer width.
    MissingBuiltinBitcode,
    /// The merged module failed LLVM's own verifier.
    LlvmModuleVerificationFailed,
    /// LLVM could not write the object file.
    LlvmObjectEmitFailed,
    LinkFailed,
};

/// Carries the text LLVM produces for a failure back to the caller, so a
/// diagnostic that only LLVM can phrase reaches the user instead of being
/// disposed with the error. `message` is owned by `allocator` once set.
pub const Diagnostic = struct {
    allocator: Allocator,
    message: ?[]u8 = null,

    pub fn init(allocator: Allocator) Diagnostic {
        return .{ .allocator = allocator };
    }

    pub fn deinit(self: *Diagnostic) void {
        if (self.message) |message| self.allocator.free(message);
        self.message = null;
    }

    /// Records `text`, replacing any message already held. Allocation failure
    /// leaves the diagnostic empty: the error it accompanies still propagates,
    /// and the caller reports the error on its own when there is no text.
    fn record(self: *Diagnostic, text: [*:0]const u8) void {
        const owned = self.allocator.dupe(u8, std.mem.span(text)) catch return;
        if (self.message) |message| self.allocator.free(message);
        self.message = owned;
    }
};

/// Records `text` on `diagnostic` when the caller asked for one.
fn recordDiagnostic(diagnostic: ?*Diagnostic, text: [*:0]const u8) void {
    if (diagnostic) |d| d.record(text);
}

/// Options for controlling LLVM compilation behavior.
pub const CompileOptions = struct {
    /// Whether to place each function in its own section.
    /// Set to false for JIT mode (single .text section is simpler).
    function_sections: bool = true,
    /// Optimization level for LLVM IR and target-machine code generation.
    optimization: bindings.IrOptimizationLevel = .O3,
    /// Whether to include debug information in the generated object.
    debug: bool = false,
    /// Relocation model to use when emitting the object file.
    reloc_mode: bindings.RelocMode = .Default,
    /// Whether to use the module's native target triple instead of LLVM's default.
    use_module_target_triple: bool = false,
    /// LLVM CPU name for target-machine code generation. Empty means LLVM's target default.
    cpu: [:0]const u8 = "",
    /// LLVM feature string for target-machine code generation. Empty means LLVM's target default.
    features: [:0]const u8 = "",
    /// Target pointer width in bits. Used to select the matching embedded
    /// builtin bitcode payload before retargeting the merged LLVM module.
    target_ptr_width_bits: u8,
    /// The SHA-256 rounds the target machine's CPU features select
    /// (`builtins.sha256.Rounds.forCpu` of the CPU that `cpu` and `features`
    /// name). The 64-bit builtin payload links the compression function built
    /// for them.
    sha256_rounds: builtins.sha256.Rounds,
    /// The UTF-8 validation kernel the target machine's CPU features select
    /// (`builtins.utf8.Kernel.forCpu` of the CPU that `cpu` and `features`
    /// name). The 64-bit builtin payload links the validation function built
    /// for it.
    utf8_kernel: builtins.utf8.Kernel,
    /// Treat the target as freestanding for LLVM object emission: optimization
    /// cannot assume target library functions.
    no_target_libcalls: bool = false,
    /// Lower LLVM memory intrinsics to explicit loops before codegen. Callers set
    /// this for targets that cannot use libcalls or native memory operations.
    lower_memory_intrinsics_to_loops: bool = false,
    /// Receives LLVM's own text for the failures that produce some. Callers
    /// that render diagnostics pass one; callers that only propagate the error
    /// leave it null.
    diagnostic: ?*Diagnostic = null,
};

fn valueName(value: *bindings.Value) []const u8 {
    var name_len: usize = 0;
    const name_ptr = value.getName(&name_len);
    return name_ptr[0..name_len];
}

fn recordValueName(allocator: Allocator, defs: *std.StringHashMap(void), value: *bindings.Value) Error!void {
    const name = valueName(value);
    if (defs.contains(name)) return;

    const owned_name = allocator.dupe(u8, name) catch return Error.OutOfMemory;
    errdefer allocator.free(owned_name);
    defs.put(owned_name, {}) catch return Error.OutOfMemory;
}

fn recordModuleDefinitions(allocator: Allocator, module: *bindings.Module, defs: *std.StringHashMap(void)) Error!void {
    var func = module.getFirstFunction();
    while (func) |value| : (func = value.getNextFunction()) {
        if (value.isDeclaration().toBool()) continue;
        try recordValueName(allocator, defs, value);
    }

    var global = module.getFirstGlobal();
    while (global) |value| : (global = value.getNextGlobal()) {
        if (value.isDeclaration().toBool()) continue;
        try recordValueName(allocator, defs, value);
    }

    var alias = module.getFirstGlobalAlias();
    while (alias) |value| : (alias = value.getNextGlobalAlias()) {
        try recordValueName(allocator, defs, value);
    }
}

fn recordModuleDeclarations(allocator: Allocator, module: *bindings.Module, decls: *std.StringHashMap(void)) Error!void {
    var func = module.getFirstFunction();
    while (func) |value| : (func = value.getNextFunction()) {
        if (!value.isDeclaration().toBool()) continue;
        try recordValueName(allocator, decls, value);
    }

    var global = module.getFirstGlobal();
    while (global) |value| : (global = value.getNextGlobal()) {
        if (!value.isDeclaration().toBool()) continue;
        try recordValueName(allocator, decls, value);
    }
}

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

fn selectBuiltinBitcode(ptr_width: u8, app_decls: *const std.StringHashMap(void)) []const u8 {
    const use_core = canUseCoreBuiltins(app_decls);
    return switch (ptr_width) {
        32 => if (comptime llvm_embedded.has_32bit) (if (use_core) llvm_embedded.builtins32_core_bc else llvm_embedded.builtins32_bc) else unreachable, // host-only build rejects non-host targets before LLVM codegen
        64 => if (comptime llvm_embedded.has_64bit) (if (use_core) llvm_embedded.builtins64_core_bc else llvm_embedded.builtins64_bc) else unreachable, // host-only build rejects non-host targets before LLVM codegen
        else => "",
    };
}

/// The payload defining the 64-bit builtin bitcode's SHA-256 compression for
/// `rounds`. The 32-bit payload carries its portable rounds inline, since no
/// 32-bit target has SHA-256 instructions Roc uses.
fn selectSha256RoundsBitcode(ptr_width: u8, rounds: builtins.sha256.Rounds) ?[]const u8 {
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
fn selectUtf8KernelBitcode(ptr_width: u8, kernel: builtins.utf8.Kernel) ?[]const u8 {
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

/// Parses `bitcode` and links it into `builtin_module` under `triple`.
fn linkBuiltinPayload(
    context: *bindings.Context,
    builtin_module: *bindings.Module,
    triple: [*:0]const u8,
    bitcode: []const u8,
    name: [*:0]const u8,
) Error!void {
    const mem_buf = bindings.MemoryBuffer.createMemoryBufferWithMemoryRange(
        bitcode.ptr,
        bitcode.len,
        name,
        bindings.Bool.False,
    );
    var payload_module: *bindings.Module = undefined;
    if (context.parseBitcodeInContext2(mem_buf, &payload_module).toBool()) {
        mem_buf.dispose();
        return Error.BitcodeParseError;
    }
    payload_module.setTargetTriple(triple);
    payload_module.setDataLayout(builtin_module.getDataLayout());
    // Linking destroys payload_module; its definitions then prune and merge
    // with the rest of the builtins.
    if (builtin_module.link(payload_module).toBool()) {
        return Error.ModuleLinkFailed;
    }
}

fn removeFunctionTargetAttrs(func: *bindings.Value) void {
    func.removeStringAttributeAtIndex(
        bindings.attribute_function_index,
        "target-features",
        "target-features".len,
    );
    func.removeStringAttributeAtIndex(
        bindings.attribute_function_index,
        "target-cpu",
        "target-cpu".len,
    );
}

fn cleanMergedBuiltinDefinitions(module: *bindings.Module, app_defs: *const std.StringHashMap(void)) void {
    var alias = module.getFirstGlobalAlias();
    while (alias) |value| : (alias = value.getNextGlobalAlias()) {
        if (app_defs.contains(valueName(value))) continue;
        if (value.aliasGetAliasee()) |aliasee| {
            value.replaceAllUsesWith(aliasee);
        }
        value.setLinkage(bindings.internal_linkage);
    }

    var func = module.getFirstFunction();
    while (func) |value| : (func = value.getNextFunction()) {
        if (value.isDeclaration().toBool()) continue;
        if (app_defs.contains(valueName(value))) continue;
        removeFunctionTargetAttrs(value);
        value.setLinkage(bindings.internal_linkage);
    }

    var global = module.getFirstGlobal();
    while (global) |value| : (global = value.getNextGlobal()) {
        if (value.isDeclaration().toBool()) continue;
        if (app_defs.contains(valueName(value))) continue;
        value.setLinkage(bindings.internal_linkage);
    }
}

/// `LLVMProtectedVisibility`: the symbol stays exported so the harness can look
/// up entry points, but is non-preemptible, so intra-image references compile to
/// direct PC-relative accesses instead of GOT/PLT slots needing a runtime
/// relocation.
const llvm_protected_visibility: c_int = 2;

/// Make every definition in the merged module non-preemptible so the in-process
/// loader never has to resolve an intra-image GOT/PLT slot. Declarations
/// (external references) are left untouched.
fn markDefinitionsDsoLocal(module: *bindings.Module) void {
    var func = module.getFirstFunction();
    while (func) |value| : (func = value.getNextFunction()) {
        if (value.isDeclaration().toBool()) continue;
        if (isLocallyLinked(value)) continue;
        value.setVisibility(llvm_protected_visibility);
    }

    var global = module.getFirstGlobal();
    while (global) |value| : (global = value.getNextGlobal()) {
        if (value.isDeclaration().toBool()) continue;
        if (isLocallyLinked(value)) continue;
        value.setVisibility(llvm_protected_visibility);
    }

    var alias = module.getFirstGlobalAlias();
    while (alias) |value| : (alias = value.getNextGlobalAlias()) {
        if (isLocallyLinked(value)) continue;
        value.setVisibility(llvm_protected_visibility);
    }
}

fn isLocallyLinked(value: *bindings.Value) bool {
    const linkage = value.getLinkage();
    return linkage == bindings.internal_linkage or linkage == bindings.private_linkage;
}

fn removeBuiltinUsedRoots(module: *bindings.Module) void {
    if (module.getNamedGlobal("llvm.used")) |used| {
        used.deleteGlobal();
    }
    if (module.getNamedGlobal("llvm.compiler.used")) |compiler_used| {
        compiler_used.deleteGlobal();
    }
}

fn pruneBuiltinModule(module: *bindings.Module, app_decls: *const std.StringHashMap(void)) void {
    removeBuiltinUsedRoots(module);

    var alias = module.getFirstGlobalAlias();
    while (alias) |value| : (alias = value.getNextGlobalAlias()) {
        if (!app_decls.contains(valueName(value))) {
            value.setLinkage(bindings.internal_linkage);
        }
    }

    var func = module.getFirstFunction();
    while (func) |value| : (func = value.getNextFunction()) {
        if (value.isDeclaration().toBool()) continue;
        removeFunctionTargetAttrs(value);
        if (!app_decls.contains(valueName(value))) {
            value.setLinkage(bindings.internal_linkage);
        }
    }

    var global = module.getFirstGlobal();
    while (global) |value| : (global = value.getNextGlobal()) {
        if (value.isDeclaration().toBool()) continue;
        if (!app_decls.contains(valueName(value))) {
            value.setLinkage(bindings.internal_linkage);
        }
    }
}

fn parseBitcodeModule(
    context: *bindings.Context,
    bitcode: []const u32,
    name: [*:0]const u8,
) Error!*bindings.Module {
    // Convert u32 slice to u8 slice for the bindings
    const bitcode_bytes: []const u8 = @as([*]const u8, @ptrCast(bitcode.ptr))[0 .. bitcode.len * 4];

    const mem_buf = bindings.MemoryBuffer.createMemoryBufferWithMemoryRange(
        bitcode_bytes.ptr,
        bitcode_bytes.len,
        name,
        bindings.Bool.False,
    );

    var module: *bindings.Module = undefined;
    if (context.parseBitcodeInContext2(mem_buf, &module).toBool()) {
        mem_buf.dispose();
        return Error.BitcodeParseError;
    }
    // Note: mem_buf is consumed by parseBitcodeInContext2
    return module;
}

/// Link the modules, merge in the builtins, and compile the result to an
/// object file held in memory. The returned bytes are owned by `allocator`.
fn emitMergedBitcodeModulesToObject(
    allocator: Allocator,
    io: std.Io,
    bitcodes: []const []const u32,
    options: CompileOptions,
) Error![]u8 {
    if (bitcodes.len == 0) return Error.NoBitcodeModules;

    if (comptime build_options.llvm_keep_bitcode.len != 0) {
        if (bitcodes.len == 1) {
            const bitcode_bytes: []const u8 = @as([*]const u8, @ptrCast(bitcodes[0].ptr))[0 .. bitcodes[0].len * 4];
            std.Io.Dir.cwd().writeFile(io, .{
                .sub_path = build_options.llvm_keep_bitcode,
                .data = bitcode_bytes,
            }) catch {};
        }
    }

    // Initialize all targets
    bindings.initializeAllTargets();

    // Create LLVM context
    const context = bindings.Context.create();
    defer context.dispose();

    var module = try parseBitcodeModule(context, bitcodes[0], "roc_bitcode_0");
    defer module.dispose();

    for (bitcodes[1..], 1..) |bitcode, index| {
        var name_buf: [64]u8 = undefined;
        const name = std.mem.printSentinel(&name_buf, "roc_bitcode_{d}", .{index}, 0) catch return Error.OutOfMemory;
        const next_module = try parseBitcodeModule(context, bitcode, name.ptr);
        if (module.link(next_module).toBool()) {
            return Error.ModuleLinkFailed;
        }
        // Note: next_module is now invalid - do NOT dispose it.
    }

    const triple, const dispose_triple = blk: {
        if (options.use_module_target_triple) {
            break :blk .{ module.getTargetTriple(), false };
        }

        break :blk .{ bindings.GetDefaultTargetTriple(), true };
    };
    defer if (dispose_triple) bindings.disposeMessage(triple);
    if (!options.use_module_target_triple) {
        module.setTargetTriple(triple);
    }

    // Get target from triple
    var target: *bindings.Target = undefined;
    var target_error: [*:0]const u8 = undefined;
    if (bindings.Target.getFromTriple(triple, &target, &target_error).toBool()) {
        recordDiagnostic(options.diagnostic, target_error);
        bindings.disposeMessage(target_error);
        return Error.UnsupportedLlvmTriple;
    }

    // Create target machine
    const target_machine = bindings.TargetMachine.create(
        target,
        triple,
        if (options.cpu.len == 0) null else options.cpu.ptr,
        if (options.features.len == 0) null else options.features.ptr,
        options.optimization.toCodeGenOptLevel(),
        options.reloc_mode,
        .Default, // code model
        options.function_sections, // function_sections
        options.function_sections, // data_sections: match function_sections
        .Default, // float_abi
        null, // abi_name
        false, // emulated_tls
    );
    defer target_machine.dispose();

    var app_defs = std.StringHashMap(void).init(allocator);
    defer {
        var keys = app_defs.keyIterator();
        while (keys.next()) |key| allocator.free(key.*);
        app_defs.deinit();
    }
    try recordModuleDefinitions(allocator, module, &app_defs);

    var app_decls = std.StringHashMap(void).init(allocator);
    defer {
        var keys = app_decls.keyIterator();
        while (keys.next()) |key| allocator.free(key.*);
        app_decls.deinit();
    }
    try recordModuleDeclarations(allocator, module, &app_decls);

    // Load and merge builtin bitcode into the user module. Builtin definitions
    // remain real definitions so LLVM can inline and optimize them with the app.
    {
        const builtin_bitcode = selectBuiltinBitcode(options.target_ptr_width_bits, &app_decls);
        if (builtin_bitcode.len == 0) return Error.MissingBuiltinBitcode;
        const builtin_mem_buf = bindings.MemoryBuffer.createMemoryBufferWithMemoryRange(
            builtin_bitcode.ptr,
            builtin_bitcode.len,
            "roc_builtins",
            bindings.Bool.False,
        );

        var builtin_module: *bindings.Module = undefined;
        if (context.parseBitcodeInContext2(builtin_mem_buf, &builtin_module).toBool()) {
            builtin_mem_buf.dispose();
            return Error.BitcodeParseError;
        }
        // Note: builtin_mem_buf is consumed by parseBitcodeInContext2

        // Set the builtin module's target triple and data layout to match the user module.
        builtin_module.setTargetTriple(triple);
        const module_data_layout = module.getDataLayout();
        if (std.mem.len(module_data_layout) == 0) {
            module.setDataLayout(builtin_module.getDataLayout());
        } else {
            builtin_module.setDataLayout(module_data_layout);
        }

        if (selectSha256RoundsBitcode(options.target_ptr_width_bits, options.sha256_rounds)) |rounds_bitcode| {
            try linkBuiltinPayload(context, builtin_module, triple, rounds_bitcode, "roc_sha256_rounds");
        }
        if (selectUtf8KernelBitcode(options.target_ptr_width_bits, options.utf8_kernel)) |kernel_bitcode| {
            try linkBuiltinPayload(context, builtin_module, triple, kernel_bitcode, "roc_utf8_kernel");
        }
        pruneBuiltinModule(builtin_module, &app_decls);
        bindings.runGlobalDCE(builtin_module);

        // Link builtins into user module (destroys builtin_module on success)
        if (module.link(builtin_module).toBool()) {
            return Error.ModuleLinkFailed;
        }
        // Note: builtin_module is now invalid - do NOT dispose it

        cleanMergedBuiltinDefinitions(module, &app_defs);
        bindings.runGlobalDCE(module);
    }

    // This object is loaded in-process by a relocation-free loader (Zig's
    // `ElfDynLib` in a static, no-libc roc binary applies no relocations; the
    // dev backend's object reader handles only a fixed set). Every definition in
    // the merged module lives in this same image, so mark them `dso_local` to
    // make intra-image references direct (PC-relative) instead of routing through
    // a GOT/PLT slot that would need a runtime relocation and otherwise stay null.
    markDefinitionsDsoLocal(module);

    var verify_error: [*:0]const u8 = undefined;
    if (module.verify(.ReturnStatus, &verify_error).toBool()) {
        recordDiagnostic(options.diagnostic, verify_error);
        bindings.disposeMessage(verify_error);
        return Error.LlvmModuleVerificationFailed;
    }

    // Set up emit options
    const default_coverage = bindings.TargetMachine.EmitOptions.Coverage{
        .CoverageType = .None,
        .IndirectCalls = false,
        .TraceBB = false,
        .TraceCmp = false,
        .TraceDiv = false,
        .TraceGep = false,
        .Use8bitCounters = false,
        .TracePC = false,
        .TracePCGuard = false,
        .Inline8bitCounters = false,
        .InlineBoolFlag = false,
        .PCTable = false,
        .NoPrune = false,
        .StackDepth = false,
        .TraceLoads = false,
        .TraceStores = false,
        .CollectControlFlow = false,
    };

    const emit_options = bindings.TargetMachine.EmitOptions{
        .is_debug = options.debug,
        .ir_opt_level = options.optimization,
        .time_report_out = null,
        .tsan = false,
        .sancov = false,
        .lto = .None,
        .allow_fast_isel = false,
        .allow_machine_outliner = true,
        .asm_filename = null,
        .bin_filename = null,
        .llvm_ir_filename = null,
        .bitcode_filename = null,
        .coverage = default_coverage,
        .no_target_libcalls = options.no_target_libcalls,
        .lower_memory_intrinsics_to_loops = options.lower_memory_intrinsics_to_loops,
    };

    // In-process objects are for the host, which keeps LLVM's own memory
    // intrinsic expansion limits. They are process-wide options that another
    // compile in this process may have set, so every compile sets them.
    bindings.setMemoryIntrinsicStoreLimit(bindings.memory_intrinsic_target_default);
    var emit_error: [*:0]const u8 = undefined;
    var object_ptr: [*]u8 = undefined;
    var object_len: usize = 0;
    if (target_machine.emitObjectToMemory(module, &emit_error, &emit_options, &object_ptr, &object_len)) {
        recordDiagnostic(options.diagnostic, emit_error);
        bindings.disposeMessage(emit_error);
        return Error.LlvmObjectEmitFailed;
    }
    defer bindings.TargetMachine.freeEmittedObject(object_ptr);

    return allocator.dupe(u8, object_ptr[0..object_len]);
}

/// Compile LLVM bitcode modules to one relocatable native object the
/// compiler loads in-process, and return its bytes. The modules are linked
/// together before the Roc builtins are merged, so the object holds one
/// copy of the builtin definitions and imports only the host's symbols,
/// which the relocatable loader binds when it loads the object.
pub fn compileBitcodeModulesToObject(allocator: Allocator, io: std.Io, bitcodes: []const []const u32, options: CompileOptions) Error![]u8 {
    var pic_options = options;
    pic_options.reloc_mode = .PIC;
    pic_options.use_module_target_triple = true;
    pic_options.no_target_libcalls = switch (host_os) {
        .macos, .windows => false,
        .elf, .other => true,
    };
    pic_options.lower_memory_intrinsics_to_loops = pic_options.no_target_libcalls;

    const object_bytes = try emitMergedBitcodeModulesToObject(allocator, io, bitcodes, pic_options);
    if (dev_diagnostics.get(.test_llvm_object_compile_count_file)) |path| recordInProcessCompileForTest(allocator, io, path);

    if (comptime build_options.llvm_keep_object.len != 0) {
        std.Io.Dir.cwd().writeFile(io, .{
            .sub_path = build_options.llvm_keep_object,
            .data = object_bytes,
        }) catch {};
    }

    return object_bytes;
}

/// Append one record to `path`, the file `ROC_TEST_LLVM_OBJECT_COMPILE_COUNT_FILE`
/// names, so a test can count how many in-process objects a run compiled.
/// Only compilers that read developer diagnostics call it.
fn recordInProcessCompileForTest(allocator: Allocator, io: std.Io, path: []const u8) void {
    const existing_owned = std.Io.Dir.cwd().readFileAlloc(io, path, allocator, .limited(1024 * 1024)) catch |err| switch (err) {
        error.FileNotFound => null,
        error.AccessDenied,
        error.AntivirusInterference,
        error.BadPathName,
        error.Canceled,
        error.ConnectionResetByPeer,
        error.DeviceBusy,
        error.FileBusy,
        error.FileLocksUnsupported,
        error.FileTooBig,
        error.InputOutput,
        error.IsDir,
        error.LockViolation,
        error.NameTooLong,
        error.NetworkNotFound,
        error.NoDevice,
        error.NoSpaceLeft,
        error.NotDir,
        error.NotOpenForReading,
        error.OutOfMemory,
        error.PathAlreadyExists,
        error.PermissionDenied,
        error.PipeBusy,
        error.ProcessFdQuotaExceeded,
        error.ReadOnlyFileSystem,
        error.SocketUnconnected,
        error.StreamTooLong,
        error.SymLinkLoop,
        error.SystemFdQuotaExceeded,
        error.SystemResources,
        error.Unexpected,
        error.WouldBlock,
        => return,
    };
    defer if (existing_owned) |bytes| allocator.free(bytes);
    const existing = existing_owned orelse "";

    var contents = std.ArrayList(u8).empty;
    defer contents.deinit(allocator);
    contents.appendSlice(allocator, existing) catch return;
    contents.appendSlice(allocator, "1\n") catch return;

    std.Io.Dir.cwd().writeFile(io, .{ .sub_path = path, .data = contents.items }) catch {};
}
