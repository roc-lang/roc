/*
 * Copyright (c) 2015 Andrew Kelley
 *
 * This file is part of zig, which is MIT licensed.
 * See http://opensource.org/licenses/MIT
 */

#ifndef ZIG_ZIG_LLVM_HPP
#define ZIG_ZIG_LLVM_HPP

#include <stdbool.h>
#include <stddef.h>
#include <llvm-c/Core.h>
#include <llvm-c/Analysis.h>
#include <llvm-c/Target.h>
#include <llvm-c/TargetMachine.h>

#ifdef __cplusplus
#define ZIG_EXTERN_C extern "C"
#else
#define ZIG_EXTERN_C
#endif

// ATTENTION: If you modify this file, be sure to update the corresponding
// extern function declarations in the self-hosted compiler.

// synchronize with llvm/include/Transforms/Instrumentation.h::SanitizerCoverageOptions::Type
// synchronize with codegen/llvm/bindings.zig::TargetMachine::EmitOptions::Coverage::Type
enum ZigLLVMCoverageType {
    ZigLLVMCoverageType_None = 0,
    ZigLLVMCoverageType_Function,
    ZigLLVMCoverageType_BB,
    ZigLLVMCoverageType_Edge
};

struct ZigLLVMCoverageOptions {
    ZigLLVMCoverageType CoverageType;
    bool IndirectCalls;
    bool TraceBB;
    bool TraceCmp;
    bool TraceDiv;
    bool TraceGep;
    bool Use8bitCounters;
    bool TracePC;
    bool TracePCGuard;
    bool Inline8bitCounters;
    bool InlineBoolFlag;
    bool PCTable;
    bool NoPrune;
    bool StackDepth;
    bool TraceLoads;
    bool TraceStores;
    bool CollectControlFlow;
};

// synchronize with llvm/include/Pass.h::ThinOrFullLTOPhase
// synchronize with codegen/llvm/bindings.zig::EmitOptions::LtoPhase
enum ZigLLVMThinOrFullLTOPhase {
    ZigLLVMThinOrFullLTOPhase_None,
    ZigLLVMThinOrFullLTOPhase_ThinPreLink,
    ZigLLVMThinOrFullLTOPhase_ThinkPostLink,
    ZigLLVMThinOrFullLTOPhase_FullPreLink,
    ZigLLVMThinOrFullLTOPhase_FullPostLink,
};

enum ZigLLVMIROptimizationLevel {
    ZigLLVMIROptimizationLevel_Oz = 0,
    ZigLLVMIROptimizationLevel_O3,
    ZigLLVMIROptimizationLevel_O0,
};

struct ZigLLVMEmitOptions {
    bool is_debug;
    ZigLLVMIROptimizationLevel ir_opt_level;
    // If not null, and `ZigLLVMTargetMachineEmitToFile` returns `false` indicating success, this
    // `char *` will be populated with a `malloc`-allocated string containing the serialized (as
    // JSON) time report data. The caller is responsible for freeing that memory.
    char **time_report_out;
    bool tsan;
    bool sancov;
    ZigLLVMThinOrFullLTOPhase lto;
    bool allow_fast_isel;
    bool allow_machine_outliner;
    const char *asm_filename;
    const char *bin_filename;
    const char *llvm_ir_filename;
    const char *bitcode_filename;
    ZigLLVMCoverageOptions coverage;
    bool no_target_libcalls;
    bool lower_memory_intrinsics_to_loops;
    // When `codegen_threads` is above 1, `ZigLLVMTargetMachineEmitToFile` may
    // split code generation of a large module into as many as
    // `extra_bin_filename_count + 1` objects, compiled on up to
    // `codegen_threads` threads. The first object goes to `bin_filename` and
    // the rest to `extra_bin_filenames` in order; `*bin_files_written`, when
    // not null, receives how many objects were written. Splitting never
    // happens with LTO, debug info, a time report or any other output.
    const char *const *extra_bin_filenames;
    unsigned extra_bin_filename_count;
    unsigned codegen_threads;
    unsigned *bin_files_written;
};

// synchronize with llvm/include/Object/Archive.h::Object::Archive::Kind
// synchronize with codegen/llvm/bindings.zig::ArchiveKind
enum ZigLLVMArchiveKind {
    ZigLLVMArchiveKind_GNU,
    ZigLLVMArchiveKind_GNU64,
    ZigLLVMArchiveKind_BSD,
    ZigLLVMArchiveKind_DARWIN,
    ZigLLVMArchiveKind_DARWIN64,
    ZigLLVMArchiveKind_COFF,
    ZigLLVMArchiveKind_AIXBIG,
};

// synchronize with llvm/include/Target/TargetOptions.h::FloatABI::ABIType
// synchronize with codegen/llvm/bindings.zig::TargetMachine::FloatABI
enum ZigLLVMFloatABI {
    ZigLLVMFloatABI_Default, // Target-specific (either soft or hard depending on triple, etc).
    ZigLLVMFloatABI_Soft,    // Soft float.
    ZigLLVMFloatABI_Hard     // Hard float.
};

ZIG_EXTERN_C bool ZigLLVMTargetMachineEmitToFile(LLVMTargetMachineRef targ_machine_ref, LLVMModuleRef module_ref,
    char **error_message, const ZigLLVMEmitOptions *options);

// Like `ZigLLVMTargetMachineEmitToFile`, but writes the object file into a buffer stored in
// `*out_bytes` (length in `*out_len`) instead of `options->bin_filename`, which is ignored. On
// success the caller owns the buffer and releases it with `ZigLLVMFreeEmittedObject`.
ZIG_EXTERN_C bool ZigLLVMTargetMachineEmitObjectToMemory(LLVMTargetMachineRef targ_machine_ref, LLVMModuleRef module_ref,
    char **error_message, const ZigLLVMEmitOptions *options, char **out_bytes, size_t *out_len);

ZIG_EXTERN_C void ZigLLVMFreeEmittedObject(char *bytes);

ZIG_EXTERN_C void ZigLLVMRunGlobalDCE(LLVMModuleRef module_ref);

ZIG_EXTERN_C bool ZigLLVMWasmDefinesTrap(const char *bytes, size_t len, const char *name);
ZIG_EXTERN_C void ZigLLVMInlineTrapCalls(LLVMModuleRef module_ref, const char *name);

/// Give every function `module_ref` defines a BTI landing pad wherever an
/// indirect branch can enter it, and mark the module's object as using BTI.
ZIG_EXTERN_C void ZigLLVMEnableBranchTargetEnforcement(LLVMModuleRef module_ref);

ZIG_EXTERN_C LLVMTargetMachineRef ZigLLVMCreateTargetMachine(LLVMTargetRef T, const char *Triple,
    const char *CPU, const char *Features, LLVMCodeGenOptLevel Level, LLVMRelocMode Reloc,
    LLVMCodeModel CodeModel, bool function_sections, bool data_sections, ZigLLVMFloatABI float_abi,
    const char *abi_name, bool emulated_tls);

ZIG_EXTERN_C void ZigLLVMSetOptBisectLimit(LLVMContextRef context_ref, int limit);

ZIG_EXTERN_C void ZigLLVMEnableBrokenDebugInfoCheck(LLVMContextRef context_ref);
ZIG_EXTERN_C bool ZigLLVMGetBrokenDebugInfo(LLVMContextRef context_ref);

ZIG_EXTERN_C void ZigLLVMInitializeAllTargets();

ZIG_EXTERN_C void ZigLLVMParseCommandLineOptions(size_t argc, const char *const *argv);

/// Set the most stores LLVM's code generator expands an llvm.memcpy,
/// llvm.memmove or llvm.memset into, for both size and speed; 0 restores the
/// target's own limits. The setting is process-wide and read during code
/// generation, so a compile sets it before it emits.
ZIG_EXTERN_C void ZigLLVMSetMemoryIntrinsicStoreLimit(unsigned limit);

ZIG_EXTERN_C bool ZigLLDLinkCOFF(int argc, const char **argv, bool can_exit_early, bool disable_output, const char **diagnostics, size_t *diagnostics_len);
ZIG_EXTERN_C bool ZigLLDLinkELF(int argc, const char **argv, bool can_exit_early, bool disable_output, const char **diagnostics, size_t *diagnostics_len);
ZIG_EXTERN_C bool ZigLLDLinkMachO(int argc, const char **argv, bool can_exit_early, bool disable_output, const char **diagnostics, size_t *diagnostics_len);
ZIG_EXTERN_C bool ZigLLDLinkWasm(int argc, const char **argv, bool can_exit_early, bool disable_output, const char **diagnostics, size_t *diagnostics_len);
// Releases the diagnostics one of the ZigLLDLink* entry points returned.
ZIG_EXTERN_C void ZigLLDFreeDiagnostics(const char *diagnostics);

ZIG_EXTERN_C bool ZigLLVMWriteArchive(const char *archive_name, const char **file_names, size_t file_name_count,
    ZigLLVMArchiveKind archive_kind);

ZIG_EXTERN_C bool ZigLLVMWriteArchiveFlattened(const char *archive_name, const char **file_names,
    size_t file_name_count, ZigLLVMArchiveKind archive_kind);

ZIG_EXTERN_C bool ZigLLVMWriteImportLibrary(const char *def_path, unsigned int coff_machine,
    const char *output_lib_path, bool kill_at);

#endif
