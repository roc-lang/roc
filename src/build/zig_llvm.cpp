// Adapted from the Zig compiler at https://codeberg.org/ziglang/zig and licensed under the MIT license. Thanks, Zig team!


/*
 * The point of this file is to contain all the LLVM C++ API interaction so that:
 * 1. The compile time of other files is kept under control.
 * 2. Provide a C interface to the LLVM functions we need for self-hosting purposes.
 * 3. Prevent C++ from infecting the rest of the project.
 */

#include "zig_llvm.h"

#if __GNUC__ >= 9
#pragma GCC diagnostic push
#pragma GCC diagnostic ignored "-Winit-list-lifetime"
#endif

#include <llvm/ADT/SetVector.h>
#include <llvm/ADT/SmallVector.h>
#include <llvm/Analysis/AliasAnalysis.h>
#include <llvm/Analysis/TargetLibraryInfo.h>
#include <llvm/Analysis/TargetTransformInfo.h>
#include <llvm/Bitcode/BitcodeWriter.h>
#include <llvm/IR/DiagnosticInfo.h>
#include <llvm/IR/InlineAsm.h>
#include <llvm/IR/InstIterator.h>
#include <llvm/IR/Instructions.h>
#include <llvm/IR/IntrinsicInst.h>
#include <llvm/IR/LegacyPassManager.h>
#include <llvm/IR/Module.h>
#include <llvm/IR/OptBisect.h>
#include <llvm/IR/PassManager.h>
#include <llvm/IR/Verifier.h>
#include <llvm/InitializePasses.h>
#include <llvm/Linker/Linker.h>
#include <llvm/MC/TargetRegistry.h>
#include <llvm/Passes/OptimizationLevel.h>
#include <llvm/Passes/PassBuilder.h>
#include <llvm/Transforms/Vectorize/LoopVectorize.h>
#include <llvm/Transforms/Vectorize/SLPVectorizer.h>
#include <llvm/Transforms/Scalar/LoopUnrollPass.h>
#include <llvm/Transforms/Scalar/SROA.h>
#include <llvm/Transforms/Scalar/SimplifyCFG.h>
#include <llvm/Transforms/InstCombine/InstCombine.h>
#include <llvm/Passes/StandardInstrumentations.h>
#include <llvm/Object/Archive.h>
#include <llvm/Object/ArchiveWriter.h>
#include <llvm/Object/COFF.h>
#include <llvm/Object/COFFImportFile.h>
#include <llvm/Object/COFFModuleDefinition.h>
#include <llvm/PassRegistry.h>
#include <llvm/BinaryFormat/Magic.h>
#include <llvm/Support/CommandLine.h>
#include <llvm/Support/ErrorHandling.h>
#include <llvm/Support/FileSystem.h>
#include <llvm/Support/Path.h>
#include <llvm/Support/Process.h>
#include <llvm/Support/TimeProfiler.h>
#include <llvm/Support/Timer.h>
#include <llvm/Support/raw_ostream.h>
#include <cstdlib>
#include <cstring>
#include <string>
#include <vector>
#include <llvm/Target/TargetMachine.h>
#include <llvm/Target/TargetOptions.h>
#include <llvm/Target/CodeGenCWrappers.h>
#include <llvm/Transforms/IPO.h>
#include <llvm/Transforms/IPO/AlwaysInliner.h>
#include <llvm/Transforms/IPO/GlobalDCE.h>
#include <llvm/Transforms/IPO/GlobalOpt.h>
#include <llvm/Transforms/IPO/MergeFunctions.h>
#include <llvm/Transforms/Instrumentation/ThreadSanitizer.h>
#include <llvm/Transforms/Instrumentation/SanitizerCoverage.h>
#include <llvm/Transforms/Scalar.h>
#include <llvm/Transforms/Utils.h>
#include <llvm/Transforms/Utils/AddDiscriminators.h>
#include <llvm/Transforms/Utils/CanonicalizeAliases.h>
#include <llvm/Transforms/Utils/Cloning.h>
#include <llvm/Transforms/Utils/LowerMemIntrinsics.h>
#include <llvm/Transforms/Utils/ModuleUtils.h>
#include <llvm/Transforms/Utils/NameAnonGlobals.h>
#include <llvm/Transforms/Utils/SplitModule.h>
#include <llvm/Bitcode/BitcodeReader.h>
#include <llvm/Support/xxhash.h>
#include <atomic>
#include <thread>

#include <lld/Common/CommonLinkerContext.h>
#include <lld/Common/Driver.h>

#if __GNUC__ >= 9
#pragma GCC diagnostic pop
#endif

#include <new>
#include <utility>

#include <stdlib.h>

using namespace llvm;

#ifndef NDEBUG
static const bool assertions_on = true;
#else
static const bool assertions_on = false;
#endif

static OptimizationLevel toLLVMOptimizationLevel(ZigLLVMIROptimizationLevel level) {
    switch (level) {
        case ZigLLVMIROptimizationLevel_Oz:
            return OptimizationLevel::Oz;
        case ZigLLVMIROptimizationLevel_O3:
            return OptimizationLevel::O3;
        case ZigLLVMIROptimizationLevel_O0:
            return OptimizationLevel::O0;
    }

    llvm_unreachable("invalid LLVM IR optimization level");
}

namespace {
struct LowerMemoryIntrinsicsPass : PassInfoMixin<LowerMemoryIntrinsicsPass> {
    TargetIRAnalysis target_ir_analysis;

    explicit LowerMemoryIntrinsicsPass(TargetIRAnalysis target_ir_analysis)
        : target_ir_analysis(std::move(target_ir_analysis)) {}

    PreservedAnalyses run(Function &function, FunctionAnalysisManager &function_am) {
        SmallVector<Instruction *, 16> intrinsics;

        for (BasicBlock &block : function) {
            for (Instruction &instruction : block) {
                if (isa<MemCpyInst>(&instruction) ||
                    isa<MemMoveInst>(&instruction) ||
                    isa<MemSetInst>(&instruction) ||
                    isa<MemSetPatternInst>(&instruction)) {
                    intrinsics.push_back(&instruction);
                }
            }
        }

        if (intrinsics.empty()) {
            return PreservedAnalyses::all();
        }

        TargetTransformInfo tti = target_ir_analysis.run(function, function_am);
        bool changed = false;

        for (Instruction *instruction : intrinsics) {
            if (auto *memcpy = dyn_cast<MemCpyInst>(instruction)) {
                expandMemCpyAsLoop(memcpy, tti);
                instruction->eraseFromParent();
                changed = true;
            } else if (auto *memmove = dyn_cast<MemMoveInst>(instruction)) {
                if (expandMemMoveAsLoop(memmove, tti)) {
                    instruction->eraseFromParent();
                    changed = true;
                }
            } else if (auto *memset = dyn_cast<MemSetInst>(instruction)) {
                expandMemSetAsLoop(memset);
                instruction->eraseFromParent();
                changed = true;
            } else if (auto *memset_pattern = dyn_cast<MemSetPatternInst>(instruction)) {
                expandMemSetPatternAsLoop(memset_pattern);
                instruction->eraseFromParent();
                changed = true;
            }
        }

        return changed ? PreservedAnalyses::none() : PreservedAnalyses::all();
    }
};
} // end anonymous namespace

LLVMTargetMachineRef ZigLLVMCreateTargetMachine(LLVMTargetRef T, const char *Triple,
    const char *CPU, const char *Features, LLVMCodeGenOptLevel Level, LLVMRelocMode Reloc,
    LLVMCodeModel CodeModel, bool function_sections, bool data_sections, ZigLLVMFloatABI float_abi,
    const char *abi_name, bool emulated_tls)
{
    std::optional<Reloc::Model> RM;
    switch (Reloc){
        case LLVMRelocStatic:
            RM = Reloc::Static;
            break;
        case LLVMRelocPIC:
            RM = Reloc::PIC_;
            break;
        case LLVMRelocDynamicNoPic:
            RM = Reloc::DynamicNoPIC;
            break;
        case LLVMRelocROPI:
            RM = Reloc::ROPI;
            break;
        case LLVMRelocRWPI:
            RM = Reloc::RWPI;
            break;
        case LLVMRelocROPI_RWPI:
            RM = Reloc::ROPI_RWPI;
            break;
        default:
            break;
    }

    bool JIT;
    std::optional<CodeModel::Model> CM = unwrap(CodeModel, JIT);

    CodeGenOptLevel OL;
    switch (Level) {
        case LLVMCodeGenLevelNone:
            OL = CodeGenOptLevel::None;
            break;
        case LLVMCodeGenLevelLess:
            OL = CodeGenOptLevel::Less;
            break;
        case LLVMCodeGenLevelAggressive:
            OL = CodeGenOptLevel::Aggressive;
            break;
        default:
            OL = CodeGenOptLevel::Default;
            break;
    }

    TargetOptions opt;

    opt.UseInitArray = true;
    opt.FunctionSections = function_sections;
    opt.DataSections = data_sections;
    switch (float_abi) {
        case ZigLLVMFloatABI_Default:
            opt.FloatABIType = FloatABI::Default;
            break;
        case ZigLLVMFloatABI_Soft:
            opt.FloatABIType = FloatABI::Soft;
            break;
        case ZigLLVMFloatABI_Hard:
            opt.FloatABIType = FloatABI::Hard;
            break;
    }

    if (abi_name != nullptr) {
        opt.MCOptions.ABIName = abi_name;
    }

    if (emulated_tls) {
        opt.EmulatedTLS = true;
    }

    TargetMachine *TM = reinterpret_cast<Target*>(T)->createTargetMachine(llvm::Triple(Triple), CPU, Features, opt, RM, CM,
            OL, JIT);
    return reinterpret_cast<LLVMTargetMachineRef>(TM);
}

namespace {
// Path of the time-trace report to write. Empty disables time tracing; a
// developer who wants a trace sets a path here and rebuilds the compiler.
constexpr const char *kTimeTraceFile = "";
// Minimum duration, in milliseconds, of an event recorded in the time trace.
constexpr unsigned kTimeTraceGranularityMs = 500U;

// LLVM's time profiler can provide a hierarchy view of the time spent
// in each component. It generates JSON report in Chrome's "Trace Event"
// format. So the report can be easily visualized by the Chrome browser.
struct TimeTracerRAII {
  // Granularity in ms
  unsigned TimeTraceGranularity;
  StringRef TimeTraceFile, OutputFilename;
  bool EnableTimeTrace;

  TimeTracerRAII(StringRef ProgramName, StringRef OF)
    : TimeTraceGranularity(kTimeTraceGranularityMs),
      TimeTraceFile(kTimeTraceFile),
      OutputFilename(OF),
      EnableTimeTrace(!TimeTraceFile.empty()) {
    if (EnableTimeTrace) {
      llvm::timeTraceProfilerInitialize(TimeTraceGranularity, ProgramName);
    }
  }

  ~TimeTracerRAII() {
    if (EnableTimeTrace) {
      if (auto E = llvm::timeTraceProfilerWrite(TimeTraceFile, OutputFilename)) {
        handleAllErrors(std::move(E), [&](const StringError &SE) {
          errs() << SE.getMessage() << "\n";
        });
        return;
      }
      timeTraceProfilerCleanup();
    }
  }
};
} // end anonymous namespace

static SanitizerCoverageOptions getSanCovOptions(ZigLLVMCoverageOptions z) {
    SanitizerCoverageOptions o;
    o.CoverageType = (SanitizerCoverageOptions::Type)z.CoverageType;
    o.IndirectCalls = z.IndirectCalls;
    o.TraceBB = z.TraceBB;
    o.TraceCmp = z.TraceCmp;
    o.TraceDiv = z.TraceDiv;
    o.TraceGep = z.TraceGep;
    o.Use8bitCounters = z.Use8bitCounters;
    o.TracePC = z.TracePC;
    o.TracePCGuard = z.TracePCGuard;
    o.Inline8bitCounters = z.Inline8bitCounters;
    o.InlineBoolFlag = z.InlineBoolFlag;
    o.PCTable = z.PCTable;
    o.NoPrune = z.NoPrune;
    o.StackDepth = z.StackDepth;
    o.TraceLoads = z.TraceLoads;
    o.TraceStores = z.TraceStores;
    o.CollectControlFlow = z.CollectControlFlow;
    return o;
}

ZIG_EXTERN_C void ZigLLVMEnableBranchTargetEnforcement(LLVMModuleRef module_ref) {
    Module &llvm_module = *unwrap(module_ref);
    // Code generation places landing pads by each function's attribute and
    // writes the object's GNU property note from the module flag. Each needs
    // the other: a module flag without the attributes would mark an object
    // whose functions have no landing pads as protected.
    for (Function &function : llvm_module) {
        if (function.isDeclaration()) continue;
        function.addFnAttr("branch-target-enforcement");
    }
    llvm_module.setModuleFlag(Module::Min, "branch-target-enforcement", 1u);
}

ZIG_EXTERN_C void ZigLLVMRunGlobalDCE(LLVMModuleRef module_ref) {
    Module &llvm_module = *unwrap(module_ref);

    PipelineTuningOptions pipeline_opts;
    PassBuilder pass_builder(nullptr, pipeline_opts, std::nullopt, nullptr);
    ModuleAnalysisManager module_am;
    pass_builder.registerModuleAnalyses(module_am);

    ModulePassManager module_pm;
    module_pm.addPass(GlobalDCEPass());
    module_pm.run(llvm_module, module_am);
}

static bool openEmitFile(const char *filename, std::unique_ptr<raw_fd_ostream> &dest, char **error_message) {
    if (!filename) return false;
    std::error_code EC;
    dest.reset(new(std::nothrow) raw_fd_ostream(filename, EC, sys::fs::OF_None));
    if (EC) {
        *error_message = strdup((const char *)StringRef(EC.message()).bytes_begin());
        return true;
    }
    return false;
}

// A large module splits across threads: once every step that needs the whole
// module has run, it is cut into partitions with LLVM's SplitModule, and each
// partition is optimized and compiled to its own object, in its own
// LLVMContext, by a pool of worker threads. The partitions link back together
// as ordinary objects.
//
// A partition holds roughly this many IR instructions at least, so a small
// module, whose code generation is quick anyway, is not split at all.
static constexpr uint64_t min_instructions_per_partition = 20000;

static unsigned codegenPartitionCount(const Module &module, unsigned max_partitions) {
    if (max_partitions <= 1) return 1;
    // SplitModule cannot give a local defined in module-level inline asm to
    // every partition that uses it.
    if (!module.getModuleInlineAsm().empty()) return 1;
    uint64_t instructions = 0;
    for (const Function &function : module) {
        if (!function.isDeclaration()) instructions += function.getInstructionCount();
    }
    const uint64_t by_size = instructions / min_instructions_per_partition;
    if (by_size <= 1) return 1;
    return by_size < max_partitions ? static_cast<unsigned>(by_size) : max_partitions;
}

// SplitModule gives every local symbol external linkage and hidden visibility,
// so a partition can reach the locals another partition defines. Hidden symbols
// still bind across every object in a static link, so a promoted local could
// collide with a symbol of the same name in the host (a private compiler-rt
// routine, for example). Rename each local first with the `.llvm.<hash>` suffix
// ThinLTO gives the locals it promotes, which symbolizers already recognize.
static void renameLocalsForSplit(Module &module) {
    // The suffix hashes the names the module defines for the linker, which
    // keeps the output reproducible: the module identifier is a temp path.
    uint64_t hash = 0;
    for (const GlobalValue &value : module.global_values()) {
        if (!value.isDeclaration() && !value.hasLocalLinkage() && value.hasName()) {
            hash = xxh3_64bits(value.getName()) ^ (hash * 31);
        }
    }
    const std::string suffix = ".llvm." + std::to_string(hash & 0xffffffffffff);
    auto rename = [&](GlobalValue &value) {
        if (!value.hasLocalLinkage()) return;
        if (value.hasName() && value.getName().starts_with("llvm.")) return;
        const std::string base = value.hasName() ? value.getName().str() : std::string("roc.cg.unnamed");
        value.setName(base + suffix);
    };
    for (Function &function : module) rename(function);
    for (GlobalVariable &global : module.globals()) rename(global);
    for (GlobalAlias &alias : module.aliases()) rename(alias);
    for (GlobalIFunc &ifunc : module.ifuncs()) rename(ifunc);
}

// The definitions every partition carries a private copy of: the routines
// `llvm.compiler.used` keeps, and everything their definitions refer to. The
// code generator calls those routines by name, so a call it introduces binds
// inside the object only when the object defines the routine under that name.
struct SharedDefinitions {
    // A module defining each of them with external linkage; empty when the
    // module being split keeps nothing.
    SmallString<0> bitcode;
    // The routines `llvm.compiler.used` names.
    std::vector<std::string> kept;
    // Every definition in `bitcode`, `kept` included.
    std::vector<std::string> all;
};

// Moves the definitions described above out of `module`, which is left
// declaring the ones it refers to, and renames every other local for the split.
static SharedDefinitions takeSharedDefinitions(Module &module) {
    SharedDefinitions result;
    SmallVector<GlobalValue *, 32> kept;
    collectUsedGlobalVariables(module, kept, /*CompilerUsed=*/true);
    if (GlobalVariable *used = module.getGlobalVariable("llvm.compiler.used")) used->eraseFromParent();

    SetVector<GlobalValue *> shared(kept.begin(), kept.end());
    for (size_t i = 0; i < shared.size(); i++) {
        SmallVector<const Value *, 32> operands;
        SmallPtrSet<const Value *, 32> seen;
        auto visit = [&](const Value *value) {
            if (isa<Constant>(value) && seen.insert(value).second) operands.push_back(value);
        };
        if (auto *function = dyn_cast<Function>(shared[i])) {
            for (const Use &use : function->operands()) visit(use.get());
            for (Instruction &instruction : instructions(function))
                for (const Use &use : instruction.operands()) visit(use.get());
        } else {
            for (const Use &use : shared[i]->operands()) visit(use.get());
        }
        while (!operands.empty()) {
            const Value *value = operands.pop_back_val();
            if (auto *global = dyn_cast<GlobalValue>(value)) {
                if (!global->isDeclaration()) shared.insert(const_cast<GlobalValue *>(global));
            } else {
                for (const Use &use : cast<Constant>(value)->operands()) visit(use.get());
            }
        }
    }

    std::vector<std::string> kept_names;
    for (GlobalValue *value : kept) kept_names.push_back(value->getName().str());
    renameLocalsForSplit(module);
    // The code generator knows the kept routines by their own names.
    for (size_t i = 0; i < kept.size(); i++) kept[i]->setName(kept_names[i]);
    if (shared.empty()) return result;

    for (GlobalValue *value : shared) {
        result.all.push_back(value->getName().str());
        value->setLinkage(GlobalValue::ExternalLinkage);
        if (auto *object = dyn_cast<GlobalObject>(value)) object->setComdat(nullptr);
    }
    result.kept = std::move(kept_names);

    ValueToValueMapTy value_map;
    std::unique_ptr<Module> definitions = CloneModule(module, value_map, [&](const GlobalValue *value) {
        return shared.contains(const_cast<GlobalValue *>(value));
    });
    for (Function &function : make_early_inc_range(*definitions))
        if (function.isDeclaration() && function.use_empty()) function.eraseFromParent();
    for (GlobalVariable &global : make_early_inc_range(definitions->globals()))
        if (global.isDeclaration() && global.use_empty()) global.eraseFromParent();
    raw_svector_ostream stream(result.bitcode);
    WriteBitcodeToFile(*definitions, stream);

    for (GlobalValue *value : shared) {
        if (auto *function = dyn_cast<Function>(value)) {
            function->deleteBody();
        } else if (auto *global = dyn_cast<GlobalVariable>(value)) {
            global->setInitializer(nullptr);
        } else {
            // A declaration is never an alias, so an equivalent one replaces it.
            GlobalObject *declaration;
            if (auto *type = dyn_cast<FunctionType>(value->getValueType())) {
                declaration = Function::Create(type, GlobalValue::ExternalLinkage, value->getAddressSpace(), "", &module);
            } else {
                declaration = new GlobalVariable(module, value->getValueType(), /*isConstant=*/false,
                    GlobalValue::ExternalLinkage, nullptr, "", nullptr, GlobalValue::NotThreadLocal,
                    value->getAddressSpace());
            }
            declaration->takeName(value);
            value->replaceAllUsesWith(declaration);
            value->eraseFromParent();
        }
    }
    return result;
}

// Gives `partition` its own private copy of the shared definitions.
static bool addSharedDefinitions(Module &partition, const SharedDefinitions &shared, std::string &error) {
    if (shared.bitcode.empty()) return false;
    auto definitions = parseBitcodeFile(
        MemoryBufferRef(StringRef(shared.bitcode.data(), shared.bitcode.size()), "roc_codegen_shared"),
        partition.getContext());
    if (!definitions) {
        error = toString(definitions.takeError());
        return true;
    }
    if (Linker::linkModules(partition, std::move(*definitions))) {
        error = "failed to link the private runtime into a code generation partition";
        return true;
    }
    for (const std::string &name : shared.all) partition.getNamedValue(name)->setLinkage(GlobalValue::InternalLinkage);
    SmallVector<GlobalValue *, 32> kept;
    for (const std::string &name : shared.kept) kept.push_back(partition.getNamedValue(name));
    appendToCompilerUsed(partition, kept);
    return false;
}

// One module's optimizer: LLVM's pass builder and analyses for `module`,
// configured for an emit call.
//
// The optimization pipeline runs in two halves. Simplification needs the whole
// module: it holds every interprocedural step, inlining above all. What
// follows (vectorization, unrolling and the cleanup around them) works on one
// function at a time, so a split module runs that half per partition.
class ModuleOptimizer {
    TargetMachine &target_machine;
    Module &module;
    const ZigLLVMEmitOptions &options;
    const OptimizationLevel level;
    const bool unroll_loops;
    PipelineTuningOptions tuning;
    TargetLibraryInfoImpl library_info;
    PassBuilder pass_builder;
    LoopAnalysisManager loop_am;
    FunctionAnalysisManager function_am;
    CGSCCAnalysisManager cgscc_am;
    ModuleAnalysisManager module_am;

    static PipelineTuningOptions tuningFor(const ZigLLVMEmitOptions &options) {
        PipelineTuningOptions tuning;
        // Loop unrolling is scheduled explicitly rather than by the pipeline: full
        // unrolling keeps its place in the simplification pipeline (see the loop
        // optimizer callback below), while runtime unrolling runs after the second
        // vectorization attempt. The pipeline's own runtime unroll would run before
        // that attempt, and a loop the vectorizer first sees already unrolled is
        // vectorized as interleaved strided groups, spending a shuffle sequence
        // per vector on a loop whose iterations are plain lane arithmetic.
        tuning.LoopUnrolling = false;
        tuning.SLPVectorization = !options.is_debug;
        tuning.LoopVectorization = false; // https://github.com/llvm/llvm-project/issues/186922
        tuning.LoopInterleaving = !options.is_debug;
        tuning.MergeFunctions = !options.is_debug;
        return tuning;
    }

public:
    ModuleOptimizer(TargetMachine &target_machine, Module &module, const ZigLLVMEmitOptions &options,
        PassInstrumentationCallbacks *instrumentation)
        : target_machine(target_machine), module(module), options(options),
          level(toLLVMOptimizationLevel(options.ir_opt_level)), unroll_loops(!options.is_debug),
          tuning(tuningFor(options)), library_info(Triple(module.getTargetTriple())),
          pass_builder(&target_machine, tuning, std::nullopt, instrumentation)
    {
        // Register the AA manager first so that our version is the one used
        function_am.registerPass([&] {
          return pass_builder.buildDefaultAAPipeline();
        });

        if (options.no_target_libcalls) {
            library_info.disableAllFunctions();
        }
        // Compiled Roc code may call only the C routines its own private runtime
        // or its provider defines (`shim_symbols.llvm_private_runtime_set`,
        // `c_memory_set` and `c_math_set`). Darwin's pattern fills are not among
        // them: neither the private runtime, the freestanding default platform,
        // nor the compiler's in-process loader defines them.
        library_info.setUnavailable(LibFunc_memset_pattern4);
        library_info.setUnavailable(LibFunc_memset_pattern8);
        library_info.setUnavailable(LibFunc_memset_pattern16);
        function_am.registerPass([&] { return TargetLibraryAnalysis(library_info); });

        // Initialize the AnalysisManagers
        pass_builder.registerModuleAnalyses(module_am);
        pass_builder.registerCGSCCAnalyses(cgscc_am);
        pass_builder.registerFunctionAnalyses(function_am);
        pass_builder.registerLoopAnalyses(loop_am);
        pass_builder.crossRegisterProxies(loop_am, function_am, cgscc_am, module_am);

        pass_builder.registerPipelineStartEPCallback([](ModulePassManager &module_pm, OptimizationLevel) {
            // Verify the input
            if (assertions_on) {
                module_pm.addPass(VerifierPass());
            }

            module_pm.addPass(createModuleToFunctionPassAdaptor(AddDiscriminatorsPass()));
        });

        // `LoopUnrolling = false` limits the simplification pipeline's full unroll
        // to loops whose metadata forces it. This callback runs immediately before
        // that pass, so adding an unrestricted full unroll here restores it at the
        // same position.
        pass_builder.registerLoopOptimizerEndEPCallback([this](LoopPassManager &loop_pm, OptimizationLevel level) {
            if (unroll_loops) {
                loop_pm.addPass(LoopFullUnrollPass(level.getSpeedupLevel(), /*OnlyWhenForced=*/false, tuning.ForgetAllSCEVInLoopUnroll));
            }
        });

        pass_builder.registerOptimizerEarlyEPCallback([this](ModulePassManager &module_pm, OptimizationLevel, ThinOrFullLTOPhase) {
            if (this->options.is_debug) {
                // Code coverage instrumentation.
                if (this->options.sancov) {
                    module_pm.addPass(SanitizerCoveragePass(getSanCovOptions(this->options.coverage)));
                }

                // Thread sanitizer
                if (this->options.tsan) {
                    module_pm.addPass(ModuleThreadSanitizerPass());
                    module_pm.addPass(createModuleToFunctionPassAdaptor(ThreadSanitizerPass()));
                }
            }
        });

        pass_builder.registerOptimizerLastEPCallback([this](ModulePassManager &module_pm, OptimizationLevel, ThinOrFullLTOPhase) {
            if (!this->options.is_debug) {
                // Thread sanitizer
                if (this->options.tsan) {
                    module_pm.addPass(ModuleThreadSanitizerPass());
                    module_pm.addPass(createModuleToFunctionPassAdaptor(ThreadSanitizerPass()));
                }
            }

            // Verify the output
            if (assertions_on) {
                module_pm.addPass(VerifierPass());
            }
        });
    }

    // Runs the half of the pipeline that needs the whole module.
    void simplify() {
        ModulePassManager module_pm;
        if (level == OptimizationLevel::O0) {
            module_pm = pass_builder.buildO0DefaultPipeline(level, static_cast<ThinOrFullLTOPhase>(options.lto));
        } else if (options.lto) {
            module_pm = pass_builder.buildLTOPreLinkDefaultPipeline(level);
        } else {
            pass_builder.invokePipelineStartEPCallbacks(module_pm, level);
            module_pm.addPass(pass_builder.buildModuleSimplificationPipeline(level, ThinOrFullLTOPhase::None));
        }
        module_pm.run(module, module_am);
    }

    // Runs the interprocedural steps that open the second half, before a split
    // hides one partition's definitions from another.
    void prepareSplit() {
        ModulePassManager module_pm;
        module_pm.addPass(GlobalOptPass());
        module_pm.addPass(GlobalDCEPass());
        module_pm.addPass(MergeFunctionsPass());
        module_pm.run(module, module_am);
    }

    // Runs the other half. Returns whether it failed, with the reason in `error`.
    bool optimize(std::string &error) {
        if (level != OptimizationLevel::O0 && !options.lto) {
            ModulePassManager module_pm = pass_builder.buildModuleOptimizationPipeline(level, ThinOrFullLTOPhase::None);
            module_pm.run(module, module_am);
        }

        // A second vectorization attempt. Roc emits list bounds and uniqueness
        // checks as ordinary calls, so a loop that will end up as pure lane
        // arithmetic still holds a call when the pipeline's vectorizer runs, and
        // only the later passes that prove the check redundant leave it in a
        // shape a vectorizer would take. Running one after those passes catches
        // the loops the first attempt could not see.
        if (level != OptimizationLevel::O0) {
            FunctionPassManager revectorize_pm;
            revectorize_pm.addPass(LoopVectorizePass());
            revectorize_pm.addPass(SLPVectorizerPass());
            revectorize_pm.addPass(InstCombinePass());
            revectorize_pm.addPass(SimplifyCFGPass());
            // Runtime unrolling follows vectorization, as in LLVM's default
            // pipeline, with the cleanup that pipeline runs after it.
            if (unroll_loops) {
                revectorize_pm.addPass(LoopUnrollPass(LoopUnrollOptions(level.getSpeedupLevel(), /*OnlyWhenForced=*/false, tuning.ForgetAllSCEVInLoopUnroll)));
                revectorize_pm.addPass(SROAPass(SROAOptions::PreserveCFG));
                revectorize_pm.addPass(InstCombinePass());
                revectorize_pm.addPass(SimplifyCFGPass());
            }
            runOnFunctions(revectorize_pm);
        }

        if (options.lower_memory_intrinsics_to_loops) {
            FunctionPassManager lower_mem_pm;
            lower_mem_pm.addPass(LowerMemoryIntrinsicsPass(target_machine.getTargetIRAnalysis()));
            runOnFunctions(lower_mem_pm);

            if (assertions_on) {
                raw_string_ostream verify_stream(error);
                if (verifyModule(module, &verify_stream)) return true;
            }
        }

        // Code coverage instrumentation for non-debug builds runs after the late
        // vectorization and unrolling pass so coverage counters and trace calls do
        // not block vectorization or get duplicated by unrolling. Debug builds
        // instrument early via OptimizerEarlyEPCallback.
        if (!options.is_debug && options.sancov) {
            module_am.invalidate(module, PreservedAnalyses::none());
            ModulePassManager sancov_pm;
            sancov_pm.addPass(SanitizerCoveragePass(getSanCovOptions(options.coverage)));
            if (assertions_on) {
                sancov_pm.addPass(VerifierPass());
            }
            sancov_pm.run(module, module_am);
        }
        return false;
    }

private:
    void runOnFunctions(FunctionPassManager &function_pm) {
        for (Function &function : module) {
            if (!function.isDeclaration()) {
                function_pm.run(function, function_am);
            }
        }
    }
};

// Splits `module`, which has been simplified, into `partitions` objects, and
// optimizes and compiles them on up to `threads` threads. Partition 0 is
// written to `dest_bin` and partition i to `extra_bin_filenames[i - 1]`.
static bool emitPartitionedObjects(TargetMachine &target_machine, Module &module, unsigned partitions,
    unsigned threads, const ZigLLVMEmitOptions &options, PassInstrumentationCallbacks *instrumentation,
    raw_pwrite_stream &dest_bin, char **error_message)
{
    const SharedDefinitions shared = takeSharedDefinitions(module);

    // Each partition shares the module's context, so it is serialized here and
    // parsed into a fresh context on whichever worker compiles it.
    std::vector<SmallString<0>> bitcodes;
    bitcodes.reserve(partitions);
    SplitModule(module, partitions, [&](std::unique_ptr<Module> part) {
        SmallString<0> bitcode;
        raw_svector_ostream stream(bitcode);
        WriteBitcodeToFile(*part, stream);
        bitcodes.push_back(std::move(bitcode));
    }, /*PreserveLocals=*/false, /*RoundRobin=*/false);

    std::vector<SmallVector<char, 0>> objects(bitcodes.size());
    std::vector<std::string> errors(bitcodes.size());
    std::atomic<size_t> next_partition{0};
    auto work = [&] {
        for (size_t i = next_partition++; i < bitcodes.size(); i = next_partition++) {
            LLVMContext context;
            auto parsed = parseBitcodeFile(
                MemoryBufferRef(StringRef(bitcodes[i].data(), bitcodes[i].size()), "roc_codegen_partition"), context);
            if (!parsed) {
                errors[i] = toString(parsed.takeError());
                continue;
            }
            bitcodes[i] = SmallString<0>();
            Module &partition = **parsed;
            if (addSharedDefinitions(partition, shared, errors[i])) continue;
            std::unique_ptr<TargetMachine> machine(target_machine.getTarget().createTargetMachine(
                target_machine.getTargetTriple(), target_machine.getTargetCPU(),
                target_machine.getTargetFeatureString(), target_machine.Options,
                target_machine.getRelocationModel(), target_machine.getCodeModel(),
                target_machine.getOptLevel()));
            machine->setO0WantsFastISel(target_machine.getO0WantsFastISel());
            {
                ModuleOptimizer optimizer(*machine, partition, options, instrumentation);
                if (optimizer.optimize(errors[i])) continue;
            }
            raw_svector_ostream stream(objects[i]);
            legacy::PassManager pass_manager;
            pass_manager.add(createTargetTransformInfoWrapperPass(machine->getTargetIRAnalysis()));
            if (machine->addPassesToEmitFile(pass_manager, stream, nullptr, CodeGenFileType::ObjectFile)) {
                errors[i] = "TargetMachine can't emit an object file";
                continue;
            }
            pass_manager.run(partition);
        }
    };
    const unsigned worker_count = threads < partitions ? threads : partitions;
    std::vector<std::thread> workers;
    for (unsigned t = 1; t < worker_count; t++) workers.emplace_back(work);
    work();
    for (auto &worker : workers) worker.join();

    for (auto &error : errors) {
        if (!error.empty()) {
            *error_message = strdup(error.c_str());
            return true;
        }
    }

    dest_bin.write(objects[0].data(), objects[0].size());
    for (size_t i = 1; i < objects.size(); i++) {
        std::unique_ptr<raw_fd_ostream> file;
        if (openEmitFile(options.extra_bin_filenames[i - 1], file, error_message)) return true;
        file->write(objects[i].data(), objects[i].size());
        file->close();
        if (file->has_error()) {
            *error_message = strdup(file->error().message().c_str());
            file->clear_error();
            return true;
        }
    }
    return false;
}

// Runs the optimization and code generation pipeline, writing the object (or
// LTO bitcode) to `dest_bin` when it is non-null. The assembly and bitcode
// outputs named in `options` are written to their files.
static bool emitWithBinStream(LLVMTargetMachineRef targ_machine_ref, LLVMModuleRef module_ref,
    char **error_message, const ZigLLVMEmitOptions *options, raw_pwrite_stream *dest_bin,
    const char *time_trace_name, bool allow_partitions)
{
    TimePassesIsEnabled = options->time_report_out != nullptr;

    std::unique_ptr<raw_fd_ostream> dest_asm, dest_bitcode;
    if (openEmitFile(options->asm_filename, dest_asm, error_message)) return true;
    if (openEmitFile(options->bitcode_filename, dest_bitcode, error_message)) return true;

    auto PID = sys::Process::getProcessId();
    std::string ProcName = "zig-";
    ProcName += std::to_string(PID);
    TimeTracerRAII TimeTracer(ProcName, time_trace_name);

    TargetMachine &target_machine = *reinterpret_cast<TargetMachine*>(targ_machine_ref);

    if (options->allow_fast_isel) {
        target_machine.setO0WantsFastISel(true);
    } else {
        target_machine.setFastISel(false);
    }

    if (!options->allow_machine_outliner) {
        target_machine.setMachineOutliner(false);
    }

    Module &llvm_module = *unwrap(module_ref);

    // A module splits only for a plain object: the other outputs and debug
    // info all assume one module and one code generation run.
    const unsigned max_partitions = (allow_partitions && dest_bin && !options->lto && !dest_asm &&
        !dest_bitcode && options->llvm_ir_filename == nullptr && !options->is_debug && !options->sancov)
        ? options->extra_bin_filename_count + 1 : 1;

    // Instrumentations
    PassInstrumentationCallbacks instr_callbacks;
    StandardInstrumentations std_instrumentations(llvm_module.getContext(), false);
    std_instrumentations.registerCallbacks(instr_callbacks);

    ModuleOptimizer optimizer(target_machine, llvm_module, *options, &instr_callbacks);
    optimizer.simplify();

    // The number of partitions decides the bytes of the output, so it follows
    // from the module alone, never from how many threads compile it or from
    // whether they are being timed.
    const unsigned partitions = codegenPartitionCount(llvm_module, max_partitions);
    if (partitions > 1) {
        optimizer.prepareSplit();
        // LLVM's pass timers belong to the whole process, so a timed build runs
        // its partitions one after another.
        const bool timed = options->time_report_out != nullptr;
        if (emitPartitionedObjects(target_machine, llvm_module, partitions, timed ? 1 : options->codegen_threads,
                *options, timed ? &instr_callbacks : nullptr, *dest_bin, error_message)) {
            return true;
        }
    } else {
        std::string error;
        if (optimizer.optimize(error)) {
            *error_message = strdup(error.c_str());
            return true;
        }

        // Unfortunately we don't have new PM for code generation
        legacy::PassManager codegen_pm;
        codegen_pm.add(
          createTargetTransformInfoWrapperPass(target_machine.getTargetIRAnalysis()));

        if (dest_bin && !options->lto) {
            if (target_machine.addPassesToEmitFile(codegen_pm, *dest_bin, nullptr, CodeGenFileType::ObjectFile)) {
                *error_message = strdup("TargetMachine can't emit an object file");
                return true;
            }
        }
        if (dest_asm) {
            if (target_machine.addPassesToEmitFile(codegen_pm, *dest_asm, nullptr, CodeGenFileType::AssemblyFile)) {
                *error_message = strdup("TargetMachine can't emit an assembly file");
                return true;
            }
        }
        codegen_pm.run(llvm_module);
    }
    if (options->bin_files_written != nullptr) {
        *options->bin_files_written = dest_bin ? partitions : 0;
    }

    if (options->llvm_ir_filename) {
        if (LLVMPrintModuleToFile(module_ref, options->llvm_ir_filename, error_message)) {
            return true;
        }
    }

    if (dest_bin && options->lto) {
        WriteBitcodeToFile(llvm_module, *dest_bin);
    }
    if (dest_bitcode) {
        WriteBitcodeToFile(llvm_module, *dest_bitcode);
    }

    // This must only happen once we know we've succeeded and will be returning `false`, because
    // this code `malloc`s memory which will become owned by the caller (in Zig code).
    if (options->time_report_out != nullptr) {
        std::string out_str;
        auto os = raw_string_ostream(out_str);
        TimerGroup::printAll(os);
        TimerGroup::clearAll();
        // On allocation failure the report stays null, which the caller reports as out of memory.
        auto c_str = (char *)malloc(out_str.length() + 1);
        if (c_str != nullptr) {
            strcpy(c_str, out_str.c_str());
        }
        *options->time_report_out = c_str;
    }
    return false;
}

ZIG_EXTERN_C bool ZigLLVMTargetMachineEmitToFile(LLVMTargetMachineRef targ_machine_ref, LLVMModuleRef module_ref,
    char **error_message, const ZigLLVMEmitOptions *options)
{
    std::unique_ptr<raw_fd_ostream> dest_bin;
    if (openEmitFile(options->bin_filename, dest_bin, error_message)) return true;
    return emitWithBinStream(targ_machine_ref, module_ref, error_message, options, dest_bin.get(),
        options->bin_filename ? options->bin_filename : options->asm_filename, /*allow_partitions=*/true);
}

ZIG_EXTERN_C bool ZigLLVMTargetMachineEmitObjectToMemory(LLVMTargetMachineRef targ_machine_ref, LLVMModuleRef module_ref,
    char **error_message, const ZigLLVMEmitOptions *options, char **out_bytes, size_t *out_len)
{
    SmallVector<char, 0> object_buf;
    raw_svector_ostream dest_bin(object_buf);
    if (emitWithBinStream(targ_machine_ref, module_ref, error_message, options, &dest_bin, "<memory>", /*allow_partitions=*/false)) {
        return true;
    }

    char *bytes = (char *)malloc(object_buf.size() > 0 ? object_buf.size() : 1);
    if (bytes == nullptr) {
        *error_message = strdup("out of memory copying the emitted object");
        return true;
    }
    memcpy(bytes, object_buf.data(), object_buf.size());
    *out_bytes = bytes;
    *out_len = object_buf.size();
    return false;
}

ZIG_EXTERN_C void ZigLLVMFreeEmittedObject(char *bytes) {
    free(bytes);
}

void ZigLLVMSetOptBisectLimit(LLVMContextRef context_ref, int limit) {
    static OptBisect opt_bisect;
    opt_bisect.setIntervals({0, limit});
    unwrap(context_ref)->setOptPassGate(opt_bisect);
}

struct ZigDiagnosticHandler : public DiagnosticHandler {
bool BrokenDebugInfo;
    ZigDiagnosticHandler() : BrokenDebugInfo(false) {}
    bool handleDiagnostics(const DiagnosticInfo &DI) override {
        // This dyn_cast should be casting to DiagnosticInfoIgnoringInvalidDebugMetadata
        // but DiagnosticInfoIgnoringInvalidDebugMetadata is treated as DiagnosticInfoDebugMetadataVersion
        // because of a bug in LLVM (see https://github.com/ziglang/zig/issues/19161).
        // After this is fixed add an additional check for DiagnosticInfoIgnoringInvalidDebugMetadata
        // but don't remove the current one as both indicate that debug info is broken.
        if (auto *Remark = dyn_cast<DiagnosticInfoDebugMetadataVersion>(&DI)) {
            BrokenDebugInfo = true;
        }
        return false;
    }
};

void ZigLLVMEnableBrokenDebugInfoCheck(LLVMContextRef context_ref) {
    unwrap(context_ref)->setDiagnosticHandler(std::make_unique<ZigDiagnosticHandler>());
}

bool ZigLLVMGetBrokenDebugInfo(LLVMContextRef context_ref) {
    return ((const ZigDiagnosticHandler*)
        unwrap(context_ref)->getDiagHandlerPtr())->BrokenDebugInfo;
}

void ZigLLVMParseCommandLineOptions(size_t argc, const char *const *argv) {
    cl::ParseCommandLineOptions(argc, argv);
}

void ZigLLVMSetMemoryIntrinsicStoreLimit(unsigned limit) {
    // LLVM's code generator reads these options each time it decides whether
    // to expand an llvm.memcpy, llvm.memmove or llvm.memset into loads and
    // stores, and a value of 0 means the target's own limits.
    auto &options = cl::getRegisteredOptions();
    for (const char *name : {"max-store-memcpy", "max-store-memmove", "max-store-memset"}) {
        auto entry = options.find(name);
        if (entry == options.end())
            llvm_unreachable("LLVM registers the memory intrinsic store limit options");
        *static_cast<cl::opt<unsigned> *>(entry->second) = limit;
    }
}

// Initialize all LLVM targets for compilation
void ZigLLVMInitializeAllTargets() {
    LLVMInitializeAllTargetInfos();
    LLVMInitializeAllTargets();
    LLVMInitializeAllTargetMCs();
    LLVMInitializeAllAsmParsers();
    LLVMInitializeAllAsmPrinters();
}

bool ZigLLVMWriteImportLibrary(const char *def_path, unsigned int coff_machine,
    const char *output_lib_path, bool kill_at)
{
    COFF::MachineTypes machine = static_cast<COFF::MachineTypes>(coff_machine);

    auto bufOrErr = MemoryBuffer::getFile(def_path);
    if (!bufOrErr) {
        return false;
    }

    MemoryBuffer& buf = *bufOrErr.get();
    Expected<object::COFFModuleDefinition> def =
        object::parseCOFFModuleDefinition(buf, machine, /* MingwDef */ true);

    if (!def) {
        return true;
    }

    // The exports-juggling code below is ripped from LLVM's DlltoolDriver.cpp

    // If ExtName is set (if the "ExtName = Name" syntax was used), overwrite
    // Name with ExtName and clear ExtName. When only creating an import
    // library and not linking, the internal name is irrelevant. This avoids
    // cases where writeImportLibrary tries to transplant decoration from
    // symbol decoration onto ExtName.
    for (object::COFFShortExport& E : def->Exports) {
        if (!E.ExtName.empty()) {
            E.Name = E.ExtName;
            E.ExtName.clear();
        }
    }

    if (kill_at) {
        for (object::COFFShortExport& E : def->Exports) {
            if (!E.ImportName.empty() || (!E.Name.empty() && E.Name[0] == '?'))
                continue;
            if (machine == COFF::IMAGE_FILE_MACHINE_I386) {
                // By making sure E.SymbolName != E.Name for decorated symbols,
                // writeImportLibrary writes these symbols with the type
                // IMPORT_NAME_UNDECORATE.
                E.SymbolName = E.Name;
            }
            // Trim off the trailing decoration. Symbols will always have a
            // starting prefix here (either _ for cdecl/stdcall, @ for fastcall
            // or ? for C++ functions). Vectorcall functions won't have any
            // fixed prefix, but the function base name will still be at least
            // one char.
            E.Name = E.Name.substr(0, E.Name.find('@', 1));
        }
    }

    return static_cast<bool>(
        object::writeImportLibrary(def->OutputFile, output_lib_path,
                                   def->Exports, machine, /* MinGW */ true));
}

// Like ZigLLVMWriteArchive, but inputs that are themselves archives are
// flattened: their members are added to the output archive directly, so the
// result never contains nested archives. The archive is written straight to
// `archive_name`, so a failure can leave an incomplete file there.
bool ZigLLVMWriteArchiveFlattened(const char *archive_name, const char **file_names,
    size_t file_name_count, ZigLLVMArchiveKind archive_kind)
{
    std::vector<std::unique_ptr<MemoryBuffer>> live_buffers;
    std::vector<std::unique_ptr<object::Archive>> live_archives;
    std::vector<NewArchiveMember> new_members;
    for (size_t i = 0; i < file_name_count; i += 1) {
        ErrorOr<std::unique_ptr<MemoryBuffer>> buf_or =
            MemoryBuffer::getFile(file_names[i], /*IsText=*/false, /*RequiresNullTerminator=*/false);
        if (!buf_or) return true;
        std::unique_ptr<MemoryBuffer> buf = std::move(*buf_or);
        if (identify_magic(buf->getBuffer()) == file_magic::archive) {
            Error archive_err = Error::success();
            auto archive = std::make_unique<object::Archive>(buf->getMemBufferRef(), archive_err);
            if (archive_err) {
                consumeError(std::move(archive_err));
                return true;
            }
            Error iter_err = Error::success();
            for (const object::Archive::Child &child : archive->children(iter_err)) {
                Expected<NewArchiveMember> member =
                    NewArchiveMember::getOldMember(child, /*Deterministic=*/true);
                if (!member) {
                    consumeError(member.takeError());
                    return true;
                }
                // Members reference data inside buf; keep it alive until writeArchive.
                new_members.push_back(std::move(*member));
            }
            if (iter_err) {
                consumeError(std::move(iter_err));
                return true;
            }
            live_archives.push_back(std::move(archive));
            live_buffers.push_back(std::move(buf));
        } else {
            Expected<NewArchiveMember> member =
                NewArchiveMember::getFile(file_names[i], /*Deterministic=*/true);
            if (!member) {
                consumeError(member.takeError());
                return true;
            }
            member->MemberName = sys::path::filename(file_names[i]);
            new_members.push_back(std::move(*member));
        }
    }
    // `writeArchive` would name a temporary file after `archive_name`, which
    // changes the directories in it that have a '%' in their names. Opening
    // the file here keeps its name exactly as the caller gave it.
    std::error_code open_err;
    raw_fd_ostream out(archive_name, open_err, sys::fs::OF_None);
    if (open_err) return true;
    Error err = writeArchiveToStream(out, new_members,
        SymtabWritingMode::NormalSymtab, static_cast<object::Archive::Kind>(archive_kind),
        /*Deterministic=*/true, /*Thin=*/false);
    out.close();
    const bool write_failed = out.has_error();
    out.clear_error();

    if (err) {
        consumeError(std::move(err));
        return true;
    }
    return write_failed;
}

bool ZigLLVMWriteArchive(const char *archive_name, const char **file_names, size_t file_name_count,
    ZigLLVMArchiveKind archive_kind)
{
    SmallVector<NewArchiveMember, 4> new_members;
    for (size_t i = 0; i < file_name_count; i += 1) {
        Expected<NewArchiveMember> new_member = NewArchiveMember::getFile(file_names[i], true);
        Error err = new_member.takeError();
        if (err) {
            consumeError(std::move(err));
            return true;
        }
        new_members.push_back(std::move(*new_member));
    }
    Error err = writeArchive(archive_name, new_members,
        SymtabWritingMode::NormalSymtab, static_cast<object::Archive::Kind>(archive_kind), true, false, nullptr);

    if (err) {
        consumeError(std::move(err));
        return true;
    }
    return false;
}

// The header file in LLD 16 exposed these functions. As of 17 they are only
// exposed via a macro ("LLD_HAS_DRIVER") which I have copied and pasted the
// body of here so that you don't have to wonder what it is doing.
namespace lld {
    namespace coff {
        bool link(llvm::ArrayRef<const char *> args, llvm::raw_ostream &stdoutOS,
                llvm::raw_ostream &stderrOS, bool exitEarly, bool disableOutput);
    }
    namespace elf {
        bool link(llvm::ArrayRef<const char *> args, llvm::raw_ostream &stdoutOS,
                llvm::raw_ostream &stderrOS, bool exitEarly, bool disableOutput);
    }
    namespace macho {
        bool link(llvm::ArrayRef<const char *> args, llvm::raw_ostream &stdoutOS,
                llvm::raw_ostream &stderrOS, bool exitEarly, bool disableOutput);
    }
    namespace wasm {
        bool link(llvm::ArrayRef<const char *> args, llvm::raw_ostream &stdoutOS,
                llvm::raw_ostream &stderrOS, bool exitEarly, bool disableOutput);
    }
}

// Runs one LLD frontend in process. LLD writes its diagnostics (errors and
// warnings alike) to the stream it is handed, and the Zig side wants them as
// data rather than as text that already went to the process's stderr: it
// prints them itself and reads the undefined symbols out of them. The copy is
// released with ZigLLDFreeDiagnostics.
static bool runLldDriver(lld::Driver driver, int argc, const char **argv,
                         bool can_exit_early, bool disable_output,
                         const char **diagnostics, size_t *diagnostics_len) {
    std::vector<const char *> args(argv, argv + argc);
    std::string captured;
    llvm::raw_string_ostream diagnostics_stream(captured);

    // A frontend link allocates the CommonLinkerContext that unsafeLldMain
    // normally destroys. Roc invokes the frontend directly, so release it here
    // before another in-process link can observe the previous driver's state.
    const bool success = driver(args, llvm::outs(), diagnostics_stream, can_exit_early, disable_output);
    lld::CommonLinkerContext::destroy();
    diagnostics_stream.flush();

    char *copy = static_cast<char *>(malloc(captured.size() + 1));
    if (copy == nullptr) {
        *diagnostics = nullptr;
        *diagnostics_len = 0;
        return success;
    }
    memcpy(copy, captured.data(), captured.size());
    copy[captured.size()] = 0;
    *diagnostics = copy;
    *diagnostics_len = captured.size();
    return success;
}

void ZigLLDFreeDiagnostics(const char *diagnostics) {
    free(const_cast<char *>(diagnostics));
}

bool ZigLLDLinkCOFF(int argc, const char **argv, bool can_exit_early, bool disable_output,
                    const char **diagnostics, size_t *diagnostics_len) {
    return runLldDriver(&lld::coff::link, argc, argv, can_exit_early, disable_output, diagnostics, diagnostics_len);
}

bool ZigLLDLinkELF(int argc, const char **argv, bool can_exit_early, bool disable_output,
                   const char **diagnostics, size_t *diagnostics_len) {
    return runLldDriver(&lld::elf::link, argc, argv, can_exit_early, disable_output, diagnostics, diagnostics_len);
}

bool ZigLLDLinkMachO(int argc, const char **argv, bool can_exit_early, bool disable_output,
                     const char **diagnostics, size_t *diagnostics_len) {
    return runLldDriver(&lld::macho::link, argc, argv, can_exit_early, disable_output, diagnostics, diagnostics_len);
}

bool ZigLLDLinkWasm(int argc, const char **argv, bool can_exit_early, bool disable_output,
                    const char **diagnostics, size_t *diagnostics_len) {
    return runLldDriver(&lld::wasm::link, argc, argv, can_exit_early, disable_output, diagnostics, diagnostics_len);
}

static_assert((FloatABI::ABIType)ZigLLVMFloatABI_Default == FloatABI::ABIType::Default, "");
static_assert((FloatABI::ABIType)ZigLLVMFloatABI_Soft == FloatABI::ABIType::Soft, "");
static_assert((FloatABI::ABIType)ZigLLVMFloatABI_Hard == FloatABI::ABIType::Hard, "");

static_assert((object::Archive::Kind)ZigLLVMArchiveKind_GNU == object::Archive::Kind::K_GNU, "");
static_assert((object::Archive::Kind)ZigLLVMArchiveKind_GNU64 == object::Archive::Kind::K_GNU64, "");
static_assert((object::Archive::Kind)ZigLLVMArchiveKind_BSD == object::Archive::Kind::K_BSD, "");
static_assert((object::Archive::Kind)ZigLLVMArchiveKind_DARWIN == object::Archive::Kind::K_DARWIN, "");
static_assert((object::Archive::Kind)ZigLLVMArchiveKind_DARWIN64 == object::Archive::Kind::K_DARWIN64, "");
static_assert((object::Archive::Kind)ZigLLVMArchiveKind_COFF == object::Archive::Kind::K_COFF, "");
static_assert((object::Archive::Kind)ZigLLVMArchiveKind_AIXBIG == object::Archive::Kind::K_AIXBIG, "");
