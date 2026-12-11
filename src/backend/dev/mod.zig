//! Development backends for the Roc compiler.
//!
//! These backends generate native machine code directly without LLVM,
//! enabling fast compilation for development workflows.
//!
//! Supported architectures:
//! - x86_64: Linux (System V ABI), macOS (System V ABI), Windows (Fastcall)
//! - aarch64: Linux and macOS (AAPCS64)
//! - arm32: Linux (AAPCS32 VFP hard-float)

const std = @import("std");
const builtin = @import("builtin");
const base = @import("base");
const boxy_runtime = @import("boxy_runtime");
const RocTarget = @import("roc_target").RocTarget;

pub const x86_64 = @import("x86_64/mod.zig");
pub const aarch64 = @import("aarch64/mod.zig");
pub const arm32 = @import("arm32/mod.zig");
pub const object = @import("object/mod.zig");
/// The instruction sets the dev backend emits.
pub const isa = @import("isa.zig");
/// The shared driver's register widths, named by kind of value.
pub const widths = @import("widths.zig");
const relocation_mod = @import("Relocation.zig");
pub const Relocation = relocation_mod.Relocation;
pub const applyRelocations = relocation_mod.applyRelocations;
pub const applyRelocationsWithContext = relocation_mod.applyRelocationsWithContext;
pub const expect_site_base_symbol = relocation_mod.expect_site_base_symbol;
pub const SymbolResolver = relocation_mod.SymbolResolver;
pub const SymbolResolverContext = relocation_mod.SymbolResolverContext;
pub const ValueStorage = @import("ValueStorage.zig");
pub const ObjectWriter = @import("ObjectWriter.zig");
pub const Dwarf = @import("Dwarf.zig");

/// Executable memory for running generated code. Uses OS-specific APIs not available on freestanding.
pub const ExecutableMemory = if (builtin.os.tag == .freestanding)
    void
else
    @import("ExecutableMemory.zig").ExecutableMemory;
/// Publishes newly written machine code to instruction fetch before it runs.
pub const instruction_cache = @import("instruction_cache.zig");

// LirCodeGen - LIR-based code generator parameterized by RocTarget
pub const LirCodeGenMod = @import("LirCodeGen.zig");

/// Pre-instantiated LirCodeGen for the host platform (the machine running the compiler)
pub const HostLirCodeGen = LirCodeGenMod.HostLirCodeGen;

/// Whether the direct dev backend can generate code for the host architecture.
pub const host_lir_codegen_available = LirCodeGenMod.host_lir_codegen_available;

/// Object file compiler for generating object files from Mono IR.
/// Supports cross-compilation to any RocTarget.
/// Only available on non-freestanding targets (uses std.fs)
pub const ObjectFileCompiler = if (builtin.os.tag == .freestanding) void else @import("ObjectFileCompiler.zig").ObjectFileCompiler;
/// The source locations and failure meanings of an object's code.
pub const CodeLocations = @import("CodeLocations.zig");
/// Per-region machine-code excerpts and their reassembly.
pub const CodeExcerpt = @import("CodeExcerpt.zig");
/// Declared compatibility of relocatable native dev procedures.
/// Shared native procedure task driver and same-program retained excerpts.
pub const NativeProcCompiler = @import("NativeProcCompiler.zig");
/// Links native code and data in the compile-time evaluator's image.
pub const HostSplice = if (builtin.os.tag == .freestanding) void else @import("HostSplice.zig").HostSplice;
/// On-disk form of one module's pack of excerpts.
pub const UnitPieces = @import("UnitPieces.zig");
/// One unit's machine code laid out for a fast dev link.
pub const UnitImage = @import("UnitImage.zig");

comptime {
    // A unit image reads the pool names static data writes, without
    // importing it (`UnitImage` builds on `std` alone).
    std.debug.assert(std.mem.eql(u8, UnitImage.pool_symbol_prefix, @import("lir").Program.pool_image_symbol_prefix));
}
/// The perf map of the functions the compiler places in its own process.
pub const PerfMap = @import("PerfMap.zig");
/// Loads a unit image into this process: every 64-bit x86 or ARM host the
/// compiler runs on, whose own instruction set its native unit images hold.
pub const UnitImageLoader = if (loader_host) @import("UnitImageLoader.zig") else void;
const loader_host = (builtin.cpu.arch == .x86_64 or builtin.cpu.arch == .aarch64) and imageOs(builtin.os.tag);

/// The operating systems whose executables unit images serve: those with
/// an ELF, Mach-O or COFF fast dev link.
pub fn imageOs(os: std.Target.Os.Tag) bool {
    return os == .linux or os == .macos or os == .windows or os == .freebsd or os == .openbsd or os == .netbsd;
}
pub const Composition = @import("Composition.zig");
pub const Entrypoint = if (builtin.os.tag == .freestanding) void else @import("ObjectFileCompiler.zig").Entrypoint;
pub const StaticDataExport = @import("StaticDataExport.zig").StaticDataExport;
pub const StaticDataRelocation = @import("StaticDataExport.zig").StaticDataRelocation;
pub const StaticDataImage = @import("StaticDataImage.zig").StaticDataImage;
pub const StaticDataImageFunctionResolver = @import("StaticDataImage.zig").FunctionResolver;
pub const StaticDataImageError = @import("StaticDataImage.zig").Error;
pub const StaticStringData = @import("StaticStringData.zig");
pub const RunImage = @import("RunImage.zig");
/// Registration of loaded code's call frame information with the process's
/// DWARF unwinder, for the machine-code shim.
pub const FrameRegistration = @import("FrameRegistration.zig");
pub const procSymbolName = @import("StaticDataExport.zig").procSymbolName;
pub const atomicRcHelperSymbolName = @import("StaticDataExport.zig").atomicRcHelperSymbolName;
pub const collectRequiredRcHelpers = @import("StaticDataExport.zig").collectRequiredRcHelpers;
pub const collectReferencedProcs = @import("StaticDataExport.zig").collectReferencedProcs;
pub const CompilationResult = if (builtin.os.tag == .freestanding) void else @import("ObjectFileCompiler.zig").CompilationResult;
pub const CompilationError = if (builtin.os.tag == .freestanding) void else @import("ObjectFileCompiler.zig").CompilationError;
/// The most code bytes an arm32 program, or one unit of it, may hold.
pub const arm32_code_limit = arm32.code_limit;
pub const writeFileWindowsAvSafe = @import("ObjectFileCompiler.zig").writeFileWindowsAvSafe;

/// The bytes a native dev program's erased callables reserve before their
/// captures for a hot-reload session, in `target`'s memory, whose pointers
/// may be narrower than the compiler's.
pub fn hotReloadCapturePrefix(target: RocTarget) u32 {
    // The tags match, but the types differ: `boxy_runtime` does not depend on
    // `base`, so its `PointerWidth` is its own enum, not `TargetUsize`.
    return boxy_runtime.desc.hotReloadCapturePrefixSize(switch (base.target.TargetUsize.fromPtrBitWidth(target.ptrBitWidth())) {
        .u32 => .u32,
        .u64 => .u64,
    });
}

test "a hot-reload capture prefix is sized by the target's pointers" {
    try std.testing.expectEqual(@as(u32, 16), hotReloadCapturePrefix(.arm32musl));
    try std.testing.expectEqual(@as(u32, 32), hotReloadCapturePrefix(.x64musl));
}

test "backend module imports" {
    std.testing.refAllDecls(@This());
    std.testing.refAllDecls(@import("CallingConvention.zig"));
    std.testing.refAllDecls(@import("FrameBuilder.zig"));
    std.testing.refAllDecls(@import("instruction_cache.zig"));
}
