//! Zig wrapper for LLD (LLVM Linker) functionality.
//! Provides a high-level interface for linking object files into executables.
//! Supports ELF, COFF, MachO, and WebAssembly targets.

const std = @import("std");
const Allocator = std.mem.Allocator;
const builtin = @import("builtin");
const base = @import("base");
const collections = @import("collections");
const build_options = @import("build_options");
const embedded_lld = @import("embedded_lld");
const stack_probe = embedded_lld.stack_probe;
const AdHocResign = @import("macho/AdHocResign.zig");
const DwarfSplice = @import("macho/DwarfSplice.zig");
const backend = @import("backend");
const roc_target = @import("roc_target");
const shim_symbols = @import("builtins").shim_symbols;
const lir = @import("lir");
const RocTarget = roc_target.RocTarget;
const cli_ctx = @import("CliCtx.zig");
const CliCtx = cli_ctx.CliCtx;
const Io = cli_ctx.Io;
const link_artifacts = @import("link_artifacts.zig");

/// Suppress embedded LLD warnings by default. Build the compiler with
/// `-Dlinker-warnings=true` to surface all LLD diagnostics (including ignored
/// flags that lld only reports as warnings).
const suppress_linker_warnings = !build_options.linker_warnings;

/// The embedded LLD entrypoints are only linked into LLVM-enabled CLI builds.
const llvm_available = if (@import("builtin").is_test) false else @import("config").llvm;
const binaryen_available = if (@import("builtin").is_test) false else @import("config").binaryen;
const host_only_targets = if (@import("builtin").is_test) false else @import("config").host_only;

/// The libSystem stub (src/cli/darwin) every Mach-O link without a platform
/// sysroot links against. Test builds and non-macOS host-only builds embed an empty file.
const libsystem_tbd = if (builtin.is_test or (host_only_targets and builtin.target.os.tag != .macos))
    ""
else
    @import("embedded_assets").file("darwin/libSystem.tbd");
const libsystem_tbd_digest = if (builtin.is_test or (host_only_targets and builtin.target.os.tag != .macos)) blk: {
    @setEvalBranchQuota(20_000);
    break :blk link_artifacts.Identity.of("").digest;
} else @import("embedded_digests").darwin_libsystem_tbd_blake3;

const RocBinaryenOptimizeConfig = extern struct {
    optimize_level: c_int,
    shrink_level: c_int,
    /// Null selects Binaryen's default pipeline; otherwise run exactly this list.
    passes: ?[*]const [*:0]const u8,
    pass_count: c_uint,
    zero_filled_memory: u8,
    debug_info: u8,
    strip_debug: u8,
    strip_producers: u8,
    strip_target_features: u8,
    optimize_stack_ir: u8,
    webassembly_1_0: u8,
    validate: u8,
};

const RocBinaryenBuffer = extern struct {
    ptr: ?[*]u8,
    len: usize,
};

const binaryen_externs = if (binaryen_available) struct {
    extern fn RocBinaryenOptimizeWasm(
        input: [*]const u8,
        input_len: usize,
        config: RocBinaryenOptimizeConfig,
        output: *RocBinaryenBuffer,
    ) c_int;
    extern fn RocBinaryenFree(ptr: ?*anyopaque) void;
} else struct {};

/// Supported target formats for linking
pub const TargetFormat = embedded_lld.Format;

/// Target ABI for runtime-configurable linking
pub const TargetAbi = enum {
    musl,
    gnu,
    msvc,
    mingw,
    /// No C runtime, startup objects, or program interpreter.
    freestanding,

    /// Convert from RocTarget to TargetAbi
    pub fn fromRocTarget(target: RocTarget) TargetAbi {
        if (target.windowsAbi()) |windows_abi| {
            return switch (windows_abi) {
                .msvc => .msvc,
                .mingw => .mingw,
            };
        }
        return if (target.isStatic()) .musl else .gnu;
    }
};

/// What kind of artifact the linker produces.
pub const OutputKind = enum {
    /// Executable binary.
    exe,
    /// Shared/dynamic library (.so, .dylib, .dll).
    shared_lib,
};

/// Binaryen optimization mode requested for WebAssembly output.
pub const WasmOptimizeMode = enum {
    none,
    size,
    speed,
};

/// Default WASM stack size: 8MB
pub const DEFAULT_WASM_STACK_SIZE: u64 = 8 * 1024 * 1024;

const wasm_address_space = roc_target.wasm_memory.address_space;
const wasm_page_size = roc_target.wasm_memory.page_size;

/// Where a linked wasm module's stack sits relative to its static data.
pub const WasmStackLayout = union(enum) {
    /// The stack occupies the lowest addresses, so an overflow wraps the
    /// stack pointer below 0 and traps on its first write.
    stack_first,
    /// The host owns every address below the payload; static data starts
    /// there and the stack sits above it, so generated code checks the stack
    /// bounds wherever the stack can grow without limit.
    data_first: u32,
};

/// The layout a platform's `global_base` selects: the stack can occupy
/// address 0 only when the host reserves none of the low addresses.
pub fn wasmStackLayout(global_base: ?u32) WasmStackLayout {
    const reserved = global_base orelse return .stack_first;
    if (reserved == 0) base.invariant("wasm link invariant violated: a zero global_base passed target configuration", .{});
    return .{ .data_first = reserved };
}

/// The largest maximum memory a stack-first module may declare. A stack
/// pointer that wraps below 0 lands at most `stack_size` bytes below 4 GiB, so
/// memory must never reach those addresses for the first write to trap.
pub fn stackFirstMaximumMemory(stack_size: u64) u64 {
    const usable = wasm_address_space - @min(stack_size, wasm_address_space);
    return usable - usable % wasm_page_size;
}

/// The maximum memory a linked wasm module declares: the platform's, or the
/// largest its layout allows. Every module declares one, so a program that
/// does not fit is a reported error rather than a 4 GiB memory, whose end no
/// 32-bit pointer holds.
pub fn declaredMaximumMemory(stack_layout: WasmStackLayout, configured: ?u64, stack_size: u64) u64 {
    return configured orelse switch (stack_layout) {
        .stack_first => stackFirstMaximumMemory(stack_size),
        .data_first => roc_target.wasm_memory.limit,
    };
}

/// The names a linked wasm module exports so its host can tell a stack
/// overflow from any other trap: a trap that leaves the stack pointer outside
/// `[__stack_low + 128, __stack_high]` overflowed the stack. WebAssembly 1.0
/// cannot export a mutable global, so there the stack pointer is read and
/// reset through functions the compiler defines instead.
pub fn wasmStackExports(cpu_level: roc_target.CpuLevel) []const []const u8 {
    return switch (cpu_level) {
        .v1 => &.{ "__stack_low", "__stack_high", shim_symbols.roc_wasm_stack_pointer, shim_symbols.roc_wasm_set_stack_pointer },
        .default => &.{ "__stack_pointer", "__stack_low", "__stack_high" },
    };
}

/// Sequential wall times, not summed LLD worker time.
pub const Timing = struct {
    arguments_ns: u64 = 0,
    lld_ns: u64 = 0,
    finalization_ns: u64 = 0,
};

fn now(io: std.Io) i128 {
    return std.Io.Timestamp.now(io, .awake).nanoseconds;
}

/// Configuration for the linker, specifying target format, ABI, paths, and linking options.
pub const LinkConfig = struct {
    timing: ?*Timing = null,
    immutable_objects: ?*@import("link_artifacts.zig").Objects = null,
    /// Target format to use for linking
    target_format: TargetFormat = TargetFormat.detectFromSystem(),

    /// Target ABI - determines the C runtime and platform linker strategy.
    target_abi: ?TargetAbi = null, // null means detect from system

    /// Target OS tag - for cross-compilation support
    target_os: ?std.Target.Os.Tag = null, // null means detect from system

    /// Target CPU architecture - for cross-compilation support
    target_arch: ?std.Target.Cpu.Arch = null, // null means detect from system

    /// Output executable path
    output_path: []const u8,

    /// Kind of artifact to produce (executable or shared library)
    output_kind: OutputKind = .exe,

    /// Defaults to PIE for ELF executables. An explicit value is for
    /// internal artifact construction/tests; platforms cannot disable PIE.
    /// Static links require platform-owned self-relocating startup.
    elf_pie: ?bool = null,

    /// Final ELF artifacts only. Debug builds and prelinks need their symbols.
    strip_elf: bool = false,
    /// The Linux host guarantees a file-backed writable segment even when
    /// the app contributes only zero-fill data.
    file_backed_linux_data: bool = false,

    /// Link platform archives lazily (no whole-archive wrapping). Symbol-ABI
    /// links resolve host code by symbol reference, so only reachable archive
    /// members are included and section GC can strip unused host code. Links
    /// against vtable-ABI hosts keep whole-archive wrapping, since nothing
    /// references the host's exports by symbol.
    lazy_platform_archives: bool = false,

    /// Input object files to link
    object_files: []const []const u8,

    /// Platform-provided files to link before object files (e.g., Scrt1.o, crti.o, host.o)
    platform_files_pre: []const []const u8 = &.{},

    /// Platform-provided files to link after object files (e.g., crtn.o)
    platform_files_post: []const []const u8 = &.{},

    /// Additional linker flags
    extra_args: []const []const u8 = &.{},

    /// Symbols that must remain live even under section garbage collection.
    force_undefined_symbols: []const []const u8 = &.{},

    /// Host-declared symbols to force-include and place in the shared library's
    /// export table. Only consulted for shared-library output. Generalizes the
    /// wasm `--export` model to native formats so a Roc-built shared library
    /// exports the host's public API on every target rather than relying on the
    /// platform linker's implicit default-visibility auto-export (which COFF
    /// does not do).
    export_symbols: []const []const u8 = &.{},

    /// Whether to allow LLD to exit early on errors
    can_exit_early: bool = false,

    /// Whether to disable linker output
    disable_output: bool = false,

    /// Initial memory size for WASM targets (bytes). This is the amount of linear memory
    /// available to the WASM module at runtime. Must be a multiple of 64KB (WASM page size).
    /// Null lets wasm-ld size memory itself from the data segments plus the stack.
    wasm_initial_memory: ?u64 = null,

    /// Maximum memory size for WASM targets (bytes), when the runtime contract needs one.
    wasm_maximum_memory: ?u64 = null,

    /// Where a link that fails because wasm-ld found a configured memory
    /// size too small for the program says which size and what it needs.
    /// Such a link fails with `LinkFailed`.
    wasm_memory_problem: ?*?WasmMemoryProblem = null,

    /// Stack size for WASM targets (bytes). This is the amount of memory reserved for the
    /// call stack within the WASM linear memory. Must be a multiple of 16 (stack alignment).
    wasm_stack_size: u64 = DEFAULT_WASM_STACK_SIZE,

    /// Whether the final WASM module imports `env.memory` instead of defining memory.
    wasm_import_memory: bool = false,

    /// Whether the final WASM memory is guaranteed to start zero-filled.
    wasm_zero_filled_memory: bool = false,

    /// Whether to preserve debug information when optimizing linked wasm output.
    wasm_debug_info: bool = false,

    /// Whether to run Binaryen over linked wasm output.
    wasm_optimize: WasmOptimizeMode = .none,

    /// The selected Wasm CPU contract whose instruction features Binaryen may
    /// preserve or introduce while optimizing the linked module.
    wasm_cpu_level: roc_target.CpuLevel = .default,

    /// The first address the Roc program may use in a freestanding WASM link.
    /// Every address below it belongs to the host, so the stack cannot occupy
    /// address 0 and static data starts here instead. Null means the program
    /// owns all of linear memory.
    wasm_global_base: ?u32 = null,

    /// Function exports from the platform host object that are part of the
    /// final wasm module's host-visible ABI.
    wasm_exports: []const []const u8 = &.{},

    /// Platform files directory (absolute path). Used to find platform-bundled sysroots.
    /// For example, if this is "/path/to/platform/targets", the linker will look for
    /// "/path/to/platform/targets/macos-sysroot" when linking for macOS.
    platform_files_dir: ?[]const u8 = null,

    /// Per-build scratch directory for linker-generated intermediate object files
    /// (e.g. the Windows stack_probe.obj). When multiple `roc build` processes
    /// run in parallel against the same exe_dir they would otherwise collide on
    /// a shared filename. When null, the linker falls back to the directory
    /// containing the running `roc` executable.
    scratch_dir: ?[]const u8 = null,

    /// Object file whose `__DWARF` sections get spliced into the linked
    /// macOS executable after linking, making it self-contained for
    /// debuggers. Also suppresses the stabs debug map and reserves load
    /// command space for the extra segment.
    macho_dwarf_object: ?[]const u8 = null,
};

/// Writes a link input `roc` embeds where this link can read it, and returns
/// its path: the build's immutable objects when it has them, else the
/// per-build scratch dir, so parallel `roc build` invocations never race on one
/// file (a truncated write from one linker can corrupt what another is reading).
fn embeddedLinkInput(ctx: *CliCtx, config: LinkConfig, bytes: []const u8, digest: [32]u8, filename: []const u8) LinkError![]const u8 {
    if (config.immutable_objects) |objects| {
        return objects.materializeKnown(bytes, .{ .digest = digest, .size = bytes.len }) catch LinkError.LinkFailed;
    }
    const dir = config.scratch_dir orelse (std.process.executableDirPathAlloc(ctx.io.std_io, ctx.arena) catch return LinkError.OutOfMemory);
    const path = std.fs.path.join(ctx.arena, &.{ dir, filename }) catch return LinkError.OutOfMemory;
    backend.writeFileWindowsAvSafe(ctx.io.std_io, path, bytes) catch return LinkError.OutOfMemory;
    return path;
}

fn appendForceUndefinedSymbol(
    ctx: *CliCtx,
    args: *std.array_list.Managed([]const u8),
    target_os: std.Target.Os.Tag,
    symbol: []const u8,
) LinkError!void {
    switch (roc_target.classifyOs(target_os)) {
        .macos => {
            try args.append("-u");
            const prefixed = std.fmt.allocPrint(ctx.arena, "_{s}", .{symbol}) catch return LinkError.OutOfMemory;
            try args.append(prefixed);
        },
        .windows => {
            const include_arg = std.fmt.allocPrint(ctx.arena, "/include:{s}", .{symbol}) catch return LinkError.OutOfMemory;
            try args.append(include_arg);
        },
        .linux, .freebsd, .openbsd, .netbsd, .other => {
            const undefined_arg = std.fmt.allocPrint(ctx.arena, "--undefined={s}", .{symbol}) catch return LinkError.OutOfMemory;
            try args.append(undefined_arg);
        },
    }
}

/// Emit the flags that both force-include `symbol` and place it in the shared
/// library's export table, in each linker's spelling. Force-inclusion matters
/// because an outward export is typically unreferenced by the rest of the link
/// (the loader resolves it at runtime), so lazy archive members holding it
/// would otherwise be dropped.
fn appendExportSymbol(
    ctx: *CliCtx,
    args: *std.array_list.Managed([]const u8),
    target_os: std.Target.Os.Tag,
    symbol: []const u8,
) LinkError!void {
    switch (roc_target.classifyOs(target_os)) {
        .macos => {
            const prefixed = std.fmt.allocPrint(ctx.arena, "_{s}", .{symbol}) catch return LinkError.OutOfMemory;
            try args.append("-exported_symbol");
            try args.append(prefixed);
            try args.append("-u");
            try args.append(prefixed);
        },
        .windows => {
            // `/export:` adds the symbol to the export table and as an undefined,
            // which pulls its archive member and roots it against `/opt:ref`.
            const export_arg = std.fmt.allocPrint(ctx.arena, "/export:{s}", .{symbol}) catch return LinkError.OutOfMemory;
            try args.append(export_arg);
        },
        .linux, .freebsd, .openbsd, .netbsd, .other => {
            const export_arg = std.fmt.allocPrint(ctx.arena, "--export-dynamic-symbol={s}", .{symbol}) catch return LinkError.OutOfMemory;
            const undefined_arg = std.fmt.allocPrint(ctx.arena, "--undefined={s}", .{symbol}) catch return LinkError.OutOfMemory;
            try args.append(export_arg);
            try args.append(undefined_arg);
        },
    }
}

fn appendSharedLibraryExports(
    ctx: *CliCtx,
    args: *std.array_list.Managed([]const u8),
    target_os: std.Target.Os.Tag,
    target_format: TargetFormat,
    output_kind: OutputKind,
    export_symbols: []const []const u8,
) LinkError!void {
    if (output_kind != .shared_lib or target_format == .wasm) return;

    for (export_symbols) |symbol| {
        try appendExportSymbol(ctx, args, target_os, symbol);
    }
}

/// Errors that can occur during linking
pub const LinkError = error{
    LinkFailed,
    /// The link needed symbols in the compiler's own namespace that nothing
    /// defined: a compiler bug, recorded as a CLI problem by `link` itself.
    UndefinedCompilerSymbols,
    OutOfMemory,
    InvalidArguments,
    LLVMNotAvailable,
    /// The output's path has a folder LLD cannot write into (`percentFolder`).
    PercentInOutputFolder,
};

/// The folder in the path of an output of LLD, or of an LLVM import library,
/// that keeps it from being written: the last one with a `%` in its name, or
/// null when none has one.
///
/// LLVM writes such an output to a temporary file beside it. To name that
/// file, it replaces every `%` in the whole path with a random digit, so a
/// `%` in a folder's name leads to a folder that does not exist.
pub fn percentFolder(output_path: []const u8) ?[]const u8 {
    const folder = std.fs.path.dirname(output_path) orelse return null;
    var end = (std.mem.findScalarLast(u8, folder, '%') orelse return null) + 1;
    while (end < folder.len and !std.fs.path.isSep(folder[end])) end += 1;
    return folder[0..end];
}

test "percentFolder finds the last folder with a percent sign, never the file" {
    try std.testing.expectEqual(@as(?[]const u8, null), percentFolder("app"));
    try std.testing.expectEqual(@as(?[]const u8, null), percentFolder("a%b"));
    try std.testing.expectEqual(@as(?[]const u8, null), percentFolder("out/a%b"));
    try std.testing.expectEqualStrings("p%c", percentFolder("p%c/app").?);
    try std.testing.expectEqualStrings("/home/h%2Fx", percentFolder("/home/h%2Fx/.cache/roc/app").?);
    try std.testing.expectEqualStrings("/a%b/c%d", percentFolder("/a%b/c%d/e/app").?);
}

/// The text LLD's frontends put before the name of a symbol nothing defines.
const undefined_symbol_marker = "undefined symbol: ";

/// The names in the compiler's symbol namespace that `diagnostics` reports as
/// undefined, in first-mention order without repeats. Mach-O names carry the
/// platform's leading underscore, which is stripped so the report names the
/// symbol the compiler spelled.
fn undefinedCompilerSymbols(arena: std.mem.Allocator, diagnostics: []const u8) std.mem.Allocator.Error![]const []const u8 {
    var symbols = std.array_list.Managed([]const u8).init(arena);
    var lines = std.mem.splitScalar(u8, diagnostics, '\n');
    while (lines.next()) |line| {
        const marker_at = std.mem.find(u8, line, undefined_symbol_marker) orelse continue;
        const rest = line[marker_at + undefined_symbol_marker.len ..];
        const end = std.mem.findAny(u8, rest, " \t\r") orelse rest.len;
        var name = rest[0..end];
        if (std.mem.startsWith(u8, name, "_")) name = name[1..];
        if (!std.mem.startsWith(u8, name, lir.Program.compiler_symbol_namespace)) continue;
        var seen = false;
        for (symbols.items) |existing| {
            if (std.mem.eql(u8, existing, name)) seen = true;
        }
        // The diagnostics are released with the link; the report outlives it.
        if (!seen) try symbols.append(try arena.dupe(u8, name));
    }
    return symbols.items;
}

test "undefined compiler symbols are read from every LLD frontend's wording and host symbols are not" {
    const diagnostics =
        "ld.lld: error: undefined symbol: roc__sv0a1b\n" ++
        ">>> referenced by roc_app_x64musl.o:(roc__sv0a1b__address)\n" ++
        "ld64.lld: error: undefined symbol: _roc__p9f8e\n" ++
        ">>> referenced by _main\n" ++
        "lld-link: error: undefined symbol: roc__h77\n" ++
        "wasm-ld: error: roc_app.o: undefined symbol: roc__sv0a1b\n" ++
        "ld.lld: error: undefined symbol: roc_alloc\n" ++
        "ld.lld: error: undefined symbol: _roc_fx_stdout_line\n" ++
        "ld.lld: warning: something else\n";
    var arena = std.heap.ArenaAllocator.init(std.testing.allocator);
    defer arena.deinit();
    const symbols = try undefinedCompilerSymbols(arena.allocator(), diagnostics);
    try std.testing.expectEqual(@as(usize, 3), symbols.len);
    try std.testing.expectEqualStrings("roc__sv0a1b", symbols[0]);
    try std.testing.expectEqualStrings("roc__p9f8e", symbols[1]);
    try std.testing.expectEqualStrings("roc__h77", symbols[2]);
    try std.testing.expectEqual(@as(usize, 0), (try undefinedCompilerSymbols(arena.allocator(), "ld.lld: error: cannot open crt1.o\n")).len);
}

/// A configured memory size wasm-ld found too small for the program.
pub const WasmMemoryProblem = struct {
    what: enum { initial_memory_too_small, maximum_memory_too_small },
    /// The size the program needs, in bytes.
    needed: u64,
};

/// The memory size wasm-ld's diagnostics say the program does not fit, if any.
///
/// Only the linker lays the program out, so only it knows the size the
/// program needs. Reading that size from its diagnostic lets a wasm-ld link
/// report a memory configuration exactly as a composed link does.
fn wasmMemoryProblem(diagnostics: []const u8) ?WasmMemoryProblem {
    var lines = std.mem.splitScalar(u8, diagnostics, '\n');
    while (lines.next()) |line| {
        inline for (.{
            .{ ": error: initial memory too small, ", .initial_memory_too_small },
            .{ ": error: maximum memory too small, ", .maximum_memory_too_small },
        }) |wording| {
            if (std.mem.find(u8, line, wording[0])) |marker_at| {
                const rest = line[marker_at + wording[0].len ..];
                const end = std.mem.findScalar(u8, rest, ' ') orelse rest.len;
                if (std.fmt.parseInt(u64, rest[0..end], 10)) |needed| {
                    return .{ .what = wording[1], .needed = needed };
                } else |_| {}
            }
        }
    }
    return null;
}

test "wasm-ld's memory diagnostics are read into the size the program needs" {
    const initial = wasmMemoryProblem("wasm-ld: warning: something else\nwasm-ld: error: initial memory too small, 8388608 bytes needed\n").?;
    try std.testing.expectEqual(.initial_memory_too_small, initial.what);
    try std.testing.expectEqual(@as(u64, 8388608), initial.needed);
    const maximum = wasmMemoryProblem("wasm-ld: error: maximum memory too small, 131072 bytes needed\n").?;
    try std.testing.expectEqual(.maximum_memory_too_small, maximum.what);
    try std.testing.expectEqual(@as(u64, 131072), maximum.needed);
    try std.testing.expectEqual(@as(?WasmMemoryProblem, null), wasmMemoryProblem("wasm-ld: error: roc_app.o: undefined symbol: roc_alloc\n"));
    try std.testing.expectEqual(@as(?WasmMemoryProblem, null), wasmMemoryProblem(""));
}

/// Prints the diagnostics of a link `run` made and classifies a failed one.
///
/// A compiler bug is normally caught by a debug-only assertion: release builds
/// trust the compiler's invariants rather than pay to re-check them. An
/// undefined symbol in the compiler's own namespace is such a bug too (nothing
/// but the compiler defines a `roc__` name), but the linker has already done
/// the work of finding and describing it, so one scan of its diagnostics per
/// link is the entire cost of telling the user whose bug this is and where to
/// report it. That is worth paying in release builds.
pub fn report(ctx: *CliCtx, target_format: TargetFormat, outcome: embedded_lld.Outcome, wasm_memory_problem: ?*?WasmMemoryProblem) LinkError!void {
    ctx.io.stderr().writeAll(outcome.diagnostics) catch {};
    if (outcome.succeeded) return;
    if (wasm_memory_problem) |problem| {
        problem.* = wasmMemoryProblem(outcome.diagnostics);
        if (problem.* != null) return LinkError.LinkFailed;
    }
    const symbols = try undefinedCompilerSymbols(ctx.arena, outcome.diagnostics);
    if (symbols.len == 0) return LinkError.LinkFailed;
    ctx.addProblemIgnoreError(.{ .undefined_compiler_symbols = .{
        .symbols = symbols,
        .target_format = @tagName(target_format),
    } });
    return LinkError.UndefinedCompilerSymbols;
}

const PatchMachoStackSizeError = std.Io.File.OpenError || std.Io.File.ReadPositionalError || std.Io.File.WritePositionalError || error{
    NotMacho64,
    UnexpectedEof,
};

/// Find a platform-provided sysroot for macOS cross-compilation.
/// Looks for 'macos-sysroot' directory in the platform's files directory.
/// For example, if platform_files_dir is "/path/to/platform/targets",
/// this looks for "/path/to/platform/targets/macos-sysroot/".
fn findPlatformSysroot(allocator: std.mem.Allocator, std_io: std.Io, platform_files_dir: ?[]const u8) std.mem.Allocator.Error!?[]const u8 {
    const files_dir = platform_files_dir orelse return null;

    // Look for macos-sysroot in the platform files directory
    const sysroot_path = try std.fs.path.join(allocator, &.{ files_dir, "macos-sysroot" });
    errdefer allocator.free(sysroot_path);

    // Verify it exists and has the expected structure (usr/lib/libSystem.tbd)
    const lib_path = try std.fs.path.join(allocator, &.{ sysroot_path, "usr", "lib", "libSystem.tbd" });
    defer allocator.free(lib_path);
    std.Io.Dir.cwd().access(std_io, lib_path, .{}) catch {
        allocator.free(sysroot_path);
        return null;
    };

    std.log.info("Using platform-provided macOS sysroot: {s}", .{sysroot_path});
    return sysroot_path;
}

/// Discover frameworks in a directory and link the stub of each.
/// This allows platforms to control their framework dependencies by choosing
/// which frameworks to bundle in their sysroot.
/// Only links frameworks that have a .tbd file (skips header-only frameworks).
/// Each stub is passed by its path rather than by `-framework` and its name:
/// the name is the platform's directory name, which LLD could read as a
/// response file or an option, and a path can always be given literally.
fn discoverAndLinkFrameworks(allocator: std.mem.Allocator, std_io: std.Io, args: *std.array_list.Managed([]const u8), frameworks_dir: []const u8) LinkError!void {
    var dir = std.Io.Dir.cwd().openDir(std_io, frameworks_dir, .{ .iterate = true }) catch {
        // No frameworks directory - that's fine, just skip
        return;
    };
    defer dir.close(std_io);

    var iter = dir.iterate();
    while (iter.next(std_io) catch return) |entry| {
        if (entry.kind != .directory) continue;

        // Framework directories end with .framework
        if (std.mem.endsWith(u8, entry.name, ".framework")) {
            // Extract framework name (remove .framework suffix)
            const fw_name = entry.name[0 .. entry.name.len - ".framework".len];

            // Check if framework has a TBD file (skip header-only frameworks)
            // TBD can be at X.framework/X.tbd or X.framework/Versions/Current/X.tbd
            const tbd_name = std.fmt.allocPrint(allocator, "{s}.tbd", .{fw_name}) catch return LinkError.OutOfMemory;
            const tbd_path1 = std.fs.path.join(allocator, &.{ frameworks_dir, entry.name, tbd_name }) catch return LinkError.OutOfMemory;
            const tbd_path2 = std.fs.path.join(allocator, &.{ frameworks_dir, entry.name, "Versions", "Current", tbd_name }) catch return LinkError.OutOfMemory;

            const tbd_path = if (std.Io.Dir.cwd().access(std_io, tbd_path1, .{})) tbd_path1 else |_| if (std.Io.Dir.cwd().access(std_io, tbd_path2, .{})) tbd_path2 else |_| continue; // Skip frameworks without TBD files

            try args.append(try lldPath(allocator, tbd_path));
        }
    }
}

/// `path` as an LLD argument that names that file and nothing else. LLD
/// expands any argument starting with `@` as a response file, wherever it
/// appears, and reads a positional argument starting with `-` as an option,
/// so a path starting with either is given relative to `.` instead.
fn lldPath(arena: std.mem.Allocator, path: []const u8) LinkError![]const u8 {
    if (path.len == 0 or (path[0] != '@' and path[0] != '-')) return path;
    return std.fmt.allocPrint(arena, "." ++ std.fs.path.sep_str ++ "{s}", .{path}) catch LinkError.OutOfMemory;
}

/// Every LLD argument roc builds is one roc means literally: no response
/// file is ever passed, so none starts with `@`.
fn assertNoResponseFiles(args: []const []const u8) void {
    if (!std.debug.runtime_safety) return;
    for (args) |arg| {
        if (arg.len != 0 and arg[0] == '@') base.invariant("LLD argument {s} would be expanded as a response file", .{arg});
    }
}

fn isStaticArchive(std_io: std.Io, path: []const u8) LinkError!bool {
    var file = std.Io.Dir.cwd().openFile(std_io, path, .{ .mode = .read_only }) catch return LinkError.InvalidArguments;
    defer file.close(std_io);

    var magic: [8]u8 = undefined;
    const n = file.readPositionalAll(std_io, &magic, 0) catch return LinkError.InvalidArguments;
    return n == magic.len and
        (std.mem.eql(u8, magic[0..], "!<arch>\n") or
            std.mem.eql(u8, magic[0..], "!<thin>\n"));
}

fn appendPlatformFile(
    ctx: *CliCtx,
    args: *std.array_list.Managed([]const u8),
    platform_file: []const u8,
    is_macos: bool,
    is_windows: bool,
) LinkError!void {
    if (is_windows) {
        const whole_arg = std.fmt.allocPrint(ctx.arena, "/wholearchive:{s}", .{platform_file}) catch return LinkError.OutOfMemory;
        try args.append(whole_arg);
    } else if (is_macos and try isStaticArchive(ctx.io.std_io, platform_file)) {
        try args.append("-force_load");
        try args.append(try lldPath(ctx.arena, platform_file));
    } else {
        try args.append(try lldPath(ctx.arena, platform_file));
    }
}

/// The C runtime ABI a Windows link targets: the configured one, or the
/// host's own when the caller left it unset.
fn windowsLinkAbi(config: LinkConfig) LinkError!TargetAbi {
    if (config.target_abi) |abi| return abi;
    if (builtin.target.os.tag != .windows) return LinkError.InvalidArguments;
    return switch (roc_target.windowsAbiFromStd(builtin.target.abi) orelse return LinkError.InvalidArguments) {
        .msvc => TargetAbi.msvc,
        .mingw => TargetAbi.mingw,
    };
}

/// Build the linker command arguments for the given configuration.
/// Returns the args array that would be passed to LLD.
pub fn buildLinkArgs(ctx: *CliCtx, config: LinkConfig) LinkError!std.array_list.Managed([]const u8) {
    // Use arena allocator for all temporary allocations
    // Pre-allocate capacity to avoid reallocations (typical command has 20-40 args)
    var args = std.array_list.Managed([]const u8).initCapacity(ctx.arena, 64) catch return LinkError.OutOfMemory;

    // Add platform-specific linker name and arguments
    // Use target OS if provided, otherwise fall back to host OS
    const target_os = config.target_os orelse builtin.target.os.tag;
    const target_arch = config.target_arch orelse builtin.target.cpu.arch;
    const is_shared_lib = config.output_kind == .shared_lib;
    const output_path = try lldPath(ctx.arena, config.output_path);
    const target_is_elf = switch (roc_target.classifyOs(target_os)) {
        .linux, .freebsd, .openbsd, .netbsd => true,
        .macos, .windows, .other => false,
    };
    const elf_pie = config.elf_pie orelse (target_is_elf and !is_shared_lib);
    std.debug.assert(!elf_pie or (!is_shared_lib and target_is_elf));

    switch (target_os) {
        .macos => {
            // Add linker name for macOS
            try args.append("ld64.lld");

            if (is_shared_lib) {
                try args.append("-dylib");
            } else {
                try args.append("-pie");
            }

            // Add output argument
            try args.append("-o");
            try args.append(output_path);

            // Suppress LLD warnings
            if (suppress_linker_warnings) {
                try args.append("-w");
            }
            // For dylibs, dead-strip roots are the exported symbols instead of the entrypoint.
            try args.append("-dead_strip");

            // Add architecture flag
            try args.append("-arch");
            try args.append(roc_target.machoArchName(target_arch) catch return LinkError.LinkFailed);

            // Roc rewrites the ad-hoc code signature after patching Mach-O
            // load commands. Suppress lld's content-derived LC_UUID so the
            // final executable bytes do not depend on lld's pre-patch view of
            // the output, which includes the output basename in the signature.
            try args.append("-no_uuid");

            // Add platform version metadata required by Mach-O links.
            try args.append("-platform_version");
            try args.append("macos");
            try args.append(roc_target.macos_deployment.linker_version);
            try args.append(roc_target.macos_deployment.linker_version);

            if (config.macho_dwarf_object != null) {
                // The post-link DWARF splice adds a __DWARF load command, so
                // reserve header space for it, and suppress the stabs debug
                // map since the spliced DWARF replaces it.
                try args.append("-headerpad");
                try args.append("0x2000");
                try args.append("-S");
            }

            // A platform-provided sysroot (for cross-compilation with bundled
            // frameworks) wins. Without one, link roc's own libSystem stub and
            // nothing from the standard search paths, on any host.
            const platform_sysroot = try findPlatformSysroot(ctx.arena, ctx.io.std_io, config.platform_files_dir);
            if (platform_sysroot) |sysroot| {
                try args.append("-syslibroot");
                try args.append(try lldPath(ctx.arena, sysroot));

                // Add framework search path to help linker resolve framework dependencies
                const fw_path = std.fs.path.join(ctx.arena, &.{ sysroot, "System", "Library", "Frameworks" }) catch return LinkError.OutOfMemory;
                try args.append("-F");
                try args.append(try lldPath(ctx.arena, fw_path));

                // Add library path for libobjc and other usr/lib dependencies
                const lib_path = std.fs.path.join(ctx.arena, &.{ sysroot, "usr", "lib" }) catch return LinkError.OutOfMemory;
                try args.append("-L");
                try args.append(try lldPath(ctx.arena, lib_path));

                // Auto-discover and link all frameworks bundled in the platform sysroot.
                // This keeps the compiler generic - platforms explicitly control their
                // dependencies by choosing which frameworks to bundle in their sysroot.
                try discoverAndLinkFrameworks(ctx.arena, ctx.io.std_io, &args, fw_path);
                try args.append("-lSystem");
            } else {
                try args.append("-Z");
                try args.append(try lldPath(ctx.arena, try embeddedLinkInput(ctx, config, libsystem_tbd, libsystem_tbd_digest, "libSystem.tbd")));
            }

            // ELF resolves an undefined weak reference to null; Mach-O needs
            // each one the executable leaves undefined named explicitly.
            for (shim_symbols.in_process_recorder_set) |symbol| {
                try args.append("-U");
                try args.append(std.fmt.allocPrint(ctx.arena, "_{s}", .{symbol}) catch return LinkError.OutOfMemory);
            }

            // Link C++ standard library if Tracy is enabled
            if (build_options.enable_tracy) {
                try args.append("-lc++");
            }
        },
        .linux => {
            // Add linker name for Linux
            try args.append("ld.lld");

            // Add output argument
            try args.append("-o");
            try args.append(output_path);

            // Prevent hidden linker behaviour -- only explicit platfor mdependencies
            try args.append("-nostdlib");
            // Remove unused sections to reduce binary size
            try args.append("--gc-sections");
            // Stamp a build id so stripped copies of the binary can be
            // matched back to their debug info.
            try args.append("--build-id");
            // Index the call frame information (`.eh_frame_hdr`, found by
            // its `PT_GNU_EH_FRAME` program header), which unwinders walking
            // the loaded objects look up a return address in.
            try args.append("--eh-frame-hdr");
            if (elf_pie) {
                std.debug.assert(!is_shared_lib);
                try args.append("-pie");
                try args.append("-z");
                try args.append("text");
            }
            // Rosetta rejects a zero-file-size LOAD starting mid-page
            // (#9571). With file-backed .data we can pack the two writable
            // segments in the file while still isolating executable pages.
            if (target_arch == .x86_64 and !is_shared_lib) {
                try args.append("-z");
                try args.append(if (config.file_backed_linux_data) "separate-code" else "separate-loadable-segments");
            }
            // Suppress linker warnings
            if (suppress_linker_warnings) {
                try args.append("-w");
            }
            // Verbose linker for debugging (uncomment as needed)
            // try args.append("--verbose");
            // try args.append("--print-map");
            // try args.append("--error-limit=0");

            // Determine target ABI
            const target_abi = config.target_abi orelse if (builtin.target.abi == .musl) TargetAbi.musl else TargetAbi.gnu;

            switch (target_abi) {
                .musl, .freestanding => {
                    if (is_shared_lib) {
                        // -static and -shared are mutually exclusive; a shared library
                        // is inherently a dynamic artifact even on musl targets.
                        try args.append("-shared");
                    } else {
                        // Static musl linking
                        try args.append("-static");
                    }
                },
                .gnu => {
                    if (is_shared_lib) {
                        // Shared libraries have no program interpreter; the loading
                        // process's dynamic linker resolves them.
                        try args.append("-shared");
                    } else
                    // Cross-compiling callers pass -dynamic-linker via extra_args.
                    if (config.extra_args.len == 0) {
                        try args.append("-dynamic-linker");
                        try args.append(roc_target.glibcProgramInterpreter(target_arch) orelse
                            return LinkError.LinkFailed);
                    }
                },
                .msvc, .mingw => return LinkError.InvalidArguments,
            }

            // Link C++ standard library if Tracy is enabled
            if (build_options.enable_tracy) {
                try args.append("-lstdc++");
            }
        },
        .windows => {
            // Add linker name for Windows COFF
            try args.append("lld-link");

            // Keep both ASLR and the loader's base-relocation table explicit.
            try args.append("/dynamicbase");
            try args.append("/fixed:no");
            if (target_arch == .x86_64 or target_arch == .aarch64) {
                try args.append("/highentropyva");
            }

            const target_abi = try windowsLinkAbi(config);

            switch (target_abi) {
                .msvc => {
                    // The startup object, C runtime, and import libraries are
                    // explicit platform inputs, exactly as on MinGW. Nothing is
                    // discovered on the machine running the link, and
                    // `/defaultlib` directives embedded in inputs are ignored.
                    try args.append("/nodefaultlib");
                },
                .mingw => {
                    // MinGW mode changes LLD's archive and symbol semantics to
                    // match GNU Windows toolchains. Runtime and import libraries
                    // remain explicit platform inputs.
                    try args.append("-lldmingw");
                    try args.append("/nodefaultlib");
                    try args.append("/alternatename:__image_base__=__ImageBase");
                    // LLD's MinGW-mode DLL entry is `_DllMainCRTStartup`, while
                    // mingw-w64's dllcrt2 defines `DllMainCRTStartup`. Alias
                    // them the way `zig cc -shared` does.
                    try args.append("/alternatename:_DllMainCRTStartup=DllMainCRTStartup");
                },
                .musl, .gnu, .freestanding => return LinkError.InvalidArguments,
            }

            // Add output argument using Windows style
            const out_arg = try std.fmt.allocPrint(ctx.arena, "/out:{s}", .{config.output_path});
            try args.append(out_arg);

            if (is_shared_lib) {
                try args.append("/dll");
            } else {
                // Add subsystem flag (console by default)
                try args.append("/subsystem:console");
            }
            try args.append("/opt:ref");
            // Roc objects carry DWARF (not CodeView); this keeps the .debug_*
            // sections in the PE for gdb/lldb instead of dropping them.
            try args.append("/debug:dwarf");
            // Derive PE timestamps from content so build time cannot change bytes.
            try args.append("/Brepro");

            // Add machine type based on target architecture
            if (target_arch == .x86) {
                try args.append("/machine:x86");
            } else if (target_arch == .aarch64) {
                try args.append("/machine:arm64");
            } else {
                try args.append("/machine:x64");
            }

            // Set stack size to 64 MiB. Windows default is 1 MiB. Zig 0.16 codegen
            // produces bigger frames (e.g. std.fs PathSpace buffers ~64 KiB each) than
            // 0.15, and recursion-heavy Roc programs blow past 16 MiB before the
            // platform host's overflow handler can run. Match eval-test-runner.exe
            // and roc.exe. (The loading process owns the stack for DLLs.)
            if (!is_shared_lib) {
                try args.append("/stack:67108864");
            }

            // Suppress warnings using Windows style
            try args.append("/ignore:4217"); // Ignore locally defined symbol imported warnings
            try args.append("/ignore:4049"); // Ignore locally defined symbol imported warnings

            // Link the prebuilt stack probe object for ___chkstk_ms.
            // This is needed when linking Zig-compiled code (like platform hosts) that uses
            // the MinGW ABI, which requires ___chkstk_ms for functions with large stack frames.
            if (target_arch == .x86_64) {
                try args.append(try lldPath(ctx.arena, try embeddedLinkInput(ctx, config, &stack_probe.object, stack_probe.digest, "stack_probe.obj")));
            }
        },
        .freebsd, .openbsd, .netbsd => {
            try args.append("ld.lld");

            try args.append("-o");
            try args.append(output_path);

            // Prevent hidden linker behaviour -- only explicit platform dependencies
            try args.append("-nostdlib");
            // Remove unused sections to reduce binary size
            try args.append("--gc-sections");
            // Stamp a build id so stripped copies of the binary can be
            // matched back to their debug info.
            try args.append("--build-id");
            // Index the call frame information (`.eh_frame_hdr`, found by
            // its `PT_GNU_EH_FRAME` program header), which unwinders walking
            // the loaded objects look up a return address in.
            try args.append("--eh-frame-hdr");
            // Match what each BSD's own toolchain produces: relocations
            // resolved eagerly at load and their section mapped read-only
            // afterwards.
            try args.append("-z");
            try args.append("relro");
            try args.append("-z");
            try args.append("now");
            if (elf_pie) {
                std.debug.assert(!is_shared_lib);
                try args.append("-pie");
                try args.append("-z");
                try args.append("text");
            }
            // On CPUs that support it, OpenBSD kills a process whose indirect
            // call or jump lands anywhere but an `endbr64` (or `bti`)
            // instruction. Neither Roc's code generators nor the Zig-compiled
            // objects it links mark their branch targets, so executables opt
            // out with PT_OPENBSD_NOBTCFI.
            if (target_os == .openbsd and !is_shared_lib) {
                try args.append("-z");
                try args.append("nobtcfi");
            }
            // Suppress linker warnings
            if (suppress_linker_warnings) {
                try args.append("-w");
            }

            if (is_shared_lib) {
                // Shared libraries have no program interpreter; the loading
                // process's dynamic linker resolves them.
                try args.append("-shared");
            } else if (config.target_abi == .freestanding) {
                try args.append("-static");
            } else {
                const interpreter = roc_target.bsdProgramInterpreter(target_os) orelse
                    return LinkError.LinkFailed;
                try args.append("-dynamic-linker");
                try args.append(interpreter);
            }
        },
        .freestanding => {
            // WebAssembly linker (wasm-ld) for freestanding wasm32 target
            try args.append("wasm-ld");

            // Add output argument
            try args.append("-o");
            try args.append(output_path);

            // Don't look for _start or _main entry point - we export specific functions
            try args.append("--no-entry");

            // Remove unused sections. The compiler passes explicit host-object
            // exports below so they remain live roots.
            try args.append("--gc-sections");

            // Preserve genuine undefined functions as host imports while
            // retaining LLD's default errors for all other unresolved symbols.
            // In particular, --allow-undefined also implies
            // --unresolved-symbols=ignore-all, which would silently discard a
            // platform header's --export when no definition has that name.
            try args.append("--import-undefined");

            // A non-debug final module exposes only its Import and Export
            // sections. Compiler-owned local names have no runtime purpose and
            // must not make implementation details observable in name/linking
            // metadata (also keeps output independent of its filename).
            if (!config.wasm_debug_info) {
                try args.append("--strip-all");
            }

            if (config.wasm_import_memory) {
                try args.append("--import-memory");
            }

            // Set initial memory size when one was configured. Must be a
            // multiple of 64KB (WASM page size). Without the flag wasm-ld
            // sizes memory itself from the data segments plus the stack.
            if (config.wasm_initial_memory) |initial_memory| {
                const initial_memory_str = std.fmt.allocPrint(ctx.arena, "--initial-memory={d}", .{initial_memory}) catch return LinkError.OutOfMemory;
                try args.append(initial_memory_str);
            }

            const stack_layout = wasmStackLayout(config.wasm_global_base);
            const maximum_memory = declaredMaximumMemory(stack_layout, config.wasm_maximum_memory, config.wasm_stack_size);
            const maximum_memory_str = std.fmt.allocPrint(ctx.arena, "--max-memory={d}", .{maximum_memory}) catch return LinkError.OutOfMemory;
            try args.append(maximum_memory_str);

            switch (stack_layout) {
                // The stack occupies the lowest addresses and grows down
                // toward 0, with static data and the heap above it. An
                // overflow wraps the stack pointer below 0 and the first write
                // traps out of bounds, so detecting it costs nothing at
                // runtime. The cap on maximum memory keeps the addresses a
                // wrapped stack pointer reaches outside memory.
                .stack_first => {
                    try args.append("--stack-first");
                    if (maximum_memory > stackFirstMaximumMemory(config.wasm_stack_size)) {
                        base.invariant("wasm link invariant violated: maximum memory {d} lets a wrapped stack pointer address memory", .{maximum_memory});
                    }
                },
                // The host owns every address below the global base, so
                // static data starts there and the stack sits above it.
                // Generated code checks the stack bounds wherever the stack
                // can grow without limit.
                .data_first => |global_base| {
                    try args.append("--no-stack-first");
                    const global_base_str = std.fmt.allocPrint(ctx.arena, "--global-base={d}", .{global_base}) catch return LinkError.OutOfMemory;
                    try args.append(global_base_str);
                },
            }

            // Hosts read the stack bounds and the stack pointer after a trap
            // to tell a stack overflow from any other trap, and reset the
            // stack pointer before calling in again.
            for (wasmStackExports(config.wasm_cpu_level)) |export_name| {
                const export_arg = std.fmt.allocPrint(ctx.arena, "--export={s}", .{export_name}) catch return LinkError.OutOfMemory;
                try args.append(export_arg);
            }

            // Set stack size (configurable, default 8MB)
            // Must be a multiple of 16 (stack alignment)
            const stack_size_str = std.fmt.allocPrint(ctx.arena, "stack-size={d}", .{config.wasm_stack_size}) catch return LinkError.OutOfMemory;
            try args.append("-z");
            try args.append(stack_size_str);

            for (config.wasm_exports) |export_name| {
                const export_arg = std.fmt.allocPrint(ctx.arena, "--export={s}", .{export_name}) catch return LinkError.OutOfMemory;
                try args.append(export_arg);
            }
        },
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
        .dragonfly,
        .driverkit,
        .ios,
        .maccatalyst,
        .tvos,
        .visionos,
        .watchos,
        .uefi,
        .@"3ds",
        .wiiu,
        .@"switch",
        .gba,
        .psx,
        .tios,
        .ashetos,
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
        => {
            // Generic ELF linker
            try args.append("ld.lld");

            if (is_shared_lib) {
                try args.append("-shared");
            }

            // Add output argument
            try args.append("-o");
            try args.append(output_path);

            // Suppress LLD warnings
            if (suppress_linker_warnings) {
                try args.append("-w");
            }
            try args.append("--gc-sections");
        },
    }

    if (target_is_elf and config.strip_elf) try args.append("--strip-all");

    for (config.force_undefined_symbols) |symbol| {
        try appendForceUndefinedSymbol(ctx, &args, target_os, symbol);
    }

    // Force-include and export the host's declared exports from a shared
    // library. (wasm shared output uses --export via config.wasm_exports.)
    try appendSharedLibraryExports(ctx, &args, target_os, config.target_format, config.output_kind, config.export_symbols);

    // For WASM targets, wrap platform files in --whole-archive to include all symbols
    // This ensures host exports (init, handleEvent, update) aren't stripped even when
    // not referenced by other code
    const is_wasm = config.target_format == .wasm;
    const is_macos = target_os == .macos;
    const is_windows = target_os == .windows;
    if (is_wasm and config.platform_files_pre.len > 0 and !config.lazy_platform_archives) {
        try args.append("--whole-archive");
    }

    // Add platform-provided files that come before object files.
    // Static platform archives need all members included so host-exported
    // functions like init, handleEvent, and update are retained.
    if (config.platform_files_pre.len > 0) {
        if (!is_macos and !is_windows and !config.lazy_platform_archives) {
            // ELF targets use --whole-archive
            try args.append("--whole-archive");
        }
        for (config.platform_files_pre) |platform_file| {
            if (config.lazy_platform_archives) {
                try args.append(try lldPath(ctx.arena, platform_file));
            } else {
                try appendPlatformFile(ctx, &args, platform_file, is_macos, is_windows);
            }
        }
        if (!is_macos and !is_windows and !config.lazy_platform_archives) {
            try args.append("--no-whole-archive");
        }
    }

    // Add object files (Roc shim libraries - don't need --whole-archive)
    for (config.object_files) |obj_file| {
        try args.append(try lldPath(ctx.arena, obj_file));
    }

    // Add platform-provided files that come after object files
    // Also use --whole-archive in case there are static libs here too
    //
    // Not on Windows: a Windows platform lists its C runtime and import
    // libraries after `app`, and whole-archive loading would force every member
    // of the runtime and of each import library, which define overlapping
    // symbols (`__NULL_IMPORT_DESCRIPTOR`, the delay-load helpers, ...). Host
    // archives that need full inclusion come before `app`.
    const lazy_post = config.lazy_platform_archives or is_windows;
    if (config.platform_files_post.len > 0) {
        if (!is_macos and !is_windows and !config.lazy_platform_archives) {
            try args.append("--whole-archive");
        }
        for (config.platform_files_post) |platform_file| {
            if (lazy_post) {
                try args.append(try lldPath(ctx.arena, platform_file));
            } else {
                try appendPlatformFile(ctx, &args, platform_file, is_macos, is_windows);
            }
        }
        if (!is_macos and !is_windows and !config.lazy_platform_archives) {
            try args.append("--no-whole-archive");
        }
    }

    // Add any extra arguments
    for (config.extra_args) |extra_arg| {
        try args.append(extra_arg);
    }

    return args;
}

/// Link object files into an executable using LLD, reporting the linker's
/// messages.
pub fn link(ctx: *CliCtx, config: LinkConfig) LinkError!void {
    const outcome = try run(ctx, config);
    defer ctx.gpa.free(outcome.diagnostics);
    try report(ctx, config.target_format, outcome, config.wasm_memory_problem);

    if (config.target_format == .wasm and config.wasm_optimize != .none and !config.disable_output) {
        const optimize_start = now(ctx.io.std_io);
        defer if (config.timing) |timing| {
            timing.finalization_ns += @intCast(now(ctx.io.std_io) - optimize_start);
        };
        optimizeWasmOutput(ctx, config) catch |err| {
            std.log.warn("Failed to optimize wasm output {s}: {}", .{ config.output_path, err });
            return LinkError.LinkFailed;
        };
    }
}

/// Run LLD and complete the file it wrote, without reporting anything: the
/// outcome carries the linker's messages for `report`. It reads only the
/// allocators and the I/O of `ctx`, so a thread with a context of its own
/// can run it. The caller frees the outcome's diagnostics.
pub fn run(ctx: *CliCtx, config: LinkConfig) LinkError!embedded_lld.Outcome {
    // Check if LLVM is available at compile time
    if (comptime !llvm_available) {
        return LinkError.LLVMNotAvailable;
    }

    if (percentFolder(config.output_path) != null) return LinkError.PercentInOutputFolder;

    const arguments_start = now(ctx.io.std_io);
    const args = try buildLinkArgs(ctx, config);
    if (config.timing) |timing| timing.arguments_ns += @intCast(now(ctx.io.std_io) - arguments_start);

    // Debug: Print the linker command
    std.log.debug("Linker command:", .{});
    for (args.items) |arg| {
        std.log.debug("  {s}", .{arg});
    }

    assertNoResponseFiles(args.items);
    const lld_start = now(ctx.io.std_io);
    const outcome = try embedded_lld.link(ctx.gpa, config.target_format, args.items, .{
        .can_exit_early = config.can_exit_early,
        .disable_output = config.disable_output,
    });
    if (config.timing) |timing| timing.lld_ns += @intCast(now(ctx.io.std_io) - lld_start);
    const finalization_start = now(ctx.io.std_io);
    defer if (config.timing) |timing| {
        timing.finalization_ns += @intCast(now(ctx.io.std_io) - finalization_start);
    };
    if (outcome.succeeded and config.target_format == .macho and config.output_kind == .exe) completeMachoExecutable(ctx, config);
    return outcome;
}

/// On macOS, ld64.lld does not write LC_MAIN.stacksize from a `-stack_size`
/// arg (zig's own MachO linker does, but we link via the LLVM ld64.lld C
/// API). Patch it ourselves so the main thread gets 64 MiB instead of the
/// 8 MiB default. The host's embedded interpreter shim recurses one Zig
/// frame per Roc call (max_call_depth = 1024), and with Zig 0.16 frame
/// sizes 1024 frames overflows 8 MiB before the interpreter's depth check
/// can crash cleanly. Matches /stack:67108864 used for Windows above.
fn completeMachoExecutable(ctx: *CliCtx, config: LinkConfig) void {
    patchMachoStackSize(config.output_path, 64 * 1024 * 1024, ctx.io.std_io) catch |err| {
        std.log.warn("Failed to patch LC_MAIN stacksize for {s}: {}", .{ config.output_path, err });
    };
    if (config.macho_dwarf_object) |dwarf_object| {
        DwarfSplice.spliceDwarf(ctx.gpa, ctx.io.std_io, config.output_path, dwarf_object) catch |err| {
            std.log.warn("Failed to splice DWARF into {s}: {}", .{ config.output_path, err });
        };
    }
    // Patching invalidated the ad-hoc code signature ld64.lld wrote; on
    // macOS 14+ the kernel SIGKILLs (137) binaries with bad signatures,
    // so rewrite the signature in place.
    AdHocResign.resign(ctx.io.std_io, ctx.gpa, ctx.arena, config.output_path) catch |err| {
        std.log.warn("Failed to re-sign {s} after stacksize patch: {}", .{ config.output_path, err });
    };
}

/// How `linkWasmObjectsRelocatable` composes its inputs.
pub const RelocatableWasmOptions = struct {
    /// Include every member of an input archive, as the final link of a
    /// platform's inputs does.
    whole_archive: bool = false,
    /// Leave out debug information.
    strip_debug: bool = false,
};

/// Compose Wasm objects into one relocatable object: the compiler-owned
/// objects of a program, which are sealed right after and before the result
/// reaches a platform link; or, for a fast dev link, either the compiler's
/// support objects or a platform's host inputs alone, each converted to an
/// image (`wasm_host_image.zig`).
pub fn linkWasmObjectsRelocatable(
    ctx: *CliCtx,
    output_path: []const u8,
    input_paths: []const []const u8,
    options: RelocatableWasmOptions,
) LinkError!void {
    if (comptime !llvm_available) return LinkError.LLVMNotAvailable;
    if (percentFolder(output_path) != null) return LinkError.PercentInOutputFolder;

    var args = std.array_list.Managed([]const u8).initCapacity(ctx.arena, input_paths.len + 7) catch
        return LinkError.OutOfMemory;
    try args.append("wasm-ld");
    try args.append("-r");
    if (options.strip_debug) try args.append("--strip-debug");
    try args.append("-o");
    try args.append(try lldPath(ctx.arena, output_path));
    if (options.whole_archive) try args.append("--whole-archive");
    for (input_paths) |input_path| try args.append(try lldPath(ctx.arena, input_path));
    if (options.whole_archive) try args.append("--no-whole-archive");

    assertNoResponseFiles(args.items);

    const outcome = try embedded_lld.link(ctx.gpa, .wasm, args.items, .{
        .can_exit_early = false,
        .disable_output = false,
    });
    defer ctx.gpa.free(outcome.diagnostics);
    try report(ctx, .wasm, outcome, null);
}

fn binaryenStatusName(status: c_int) []const u8 {
    return switch (status) {
        1 => "invalid arguments",
        2 => "read failed",
        3 => "validation failed",
        4 => "write failed",
        else => "unknown error",
    };
}

// LLVM has already optimized the app and builtins. These passes clean up
// final wasm instructions, table calls, duplicate functions, and data after
// linking. Do not use the default pipeline for speed builds: even level zero
// runs local coalescing, and the optimizing inliner can run it again.
const wasm_speed_passes = [_][*:0]const u8{
    "directize",
    "remove-unused-brs",
    "optimize-instructions",
    "dce",
    "vacuum",
    "duplicate-function-elimination",
    "remove-unused-module-elements",
    "memory-packing",
};

fn binaryenConfig(config: LinkConfig) RocBinaryenOptimizeConfig {
    const Levels = struct {
        optimize: c_int,
        shrink: c_int,
    };
    const levels: Levels = switch (config.wasm_optimize) {
        .none => unreachable, // link calls optimizeWasmOutput only when wasm_optimize is not .none
        .size => .{ .optimize = 2, .shrink = 2 },
        .speed => .{ .optimize = 3, .shrink = 0 },
    };
    const final_size = config.wasm_optimize == .size and !config.wasm_debug_info;
    return .{
        .optimize_level = levels.optimize,
        .shrink_level = levels.shrink,
        .passes = if (config.wasm_optimize == .speed) &wasm_speed_passes else null,
        .pass_count = if (config.wasm_optimize == .speed) wasm_speed_passes.len else 0,
        .zero_filled_memory = @intFromBool(config.wasm_zero_filled_memory),
        .debug_info = @intFromBool(config.wasm_debug_info),
        .strip_debug = @intFromBool(!config.wasm_debug_info),
        .strip_producers = 1,
        .strip_target_features = @intFromBool(final_size),
        .optimize_stack_ir = @intFromBool(final_size),
        .webassembly_1_0 = @intFromBool(config.wasm_cpu_level == .v1),
        .validate = 1,
    };
}

fn optimizeWasmOutput(ctx: *CliCtx, config: LinkConfig) LinkError!void {
    if (comptime !binaryen_available) {
        // This roc build has no bundled Binaryen (a system-LLVM or custom-LLVM
        // build, where the roc-bootstrap tarball's libbinaryen.a is absent), so
        // the optimization step is skipped and the already-written wasm at
        // config.output_path is kept unoptimized. Because binaryen_available is
        // a comptime build option, in normal builds this whole branch—warning
        // string included—is compile-time eliminated and costs nothing.
        std.log.warn("Skipping wasm optimization for {s}: this roc build has no bundled Binaryen (system-LLVM or custom-LLVM build), so the wasm output is left unoptimized.", .{config.output_path});
        return;
    }

    const bytes = std.Io.Dir.cwd().readFileAlloc(ctx.io.std_io, config.output_path, ctx.gpa, .limited(std.math.maxInt(u32))) catch |err| switch (base.read_file_failure.kind(err)) {
        .out_of_memory => return LinkError.OutOfMemory,
        .file_not_found, .other => return LinkError.LinkFailed,
    };
    defer ctx.gpa.free(bytes);

    var output = RocBinaryenBuffer{ .ptr = null, .len = 0 };
    const status = binaryen_externs.RocBinaryenOptimizeWasm(
        bytes.ptr,
        bytes.len,
        binaryenConfig(config),
        &output,
    );
    defer if (output.ptr) |ptr| binaryen_externs.RocBinaryenFree(@ptrCast(ptr));

    if (status != 0) {
        std.log.err("Binaryen failed for {s}: {s}", .{ config.output_path, binaryenStatusName(status) });
        return LinkError.LinkFailed;
    }

    const output_ptr = output.ptr orelse return LinkError.LinkFailed;
    const output_bytes = output_ptr[0..output.len];
    backend.writeFileWindowsAvSafe(ctx.io.std_io, config.output_path, output_bytes) catch return LinkError.LinkFailed;
}

const macho = std.macho;

/// Patch a freshly-linked macOS executable's LC_MAIN stacksize field. See the
/// callsite in `link` for why this is needed.
fn patchMachoStackSize(path: []const u8, stacksize: u64, io: std.Io) PatchMachoStackSizeError!void {
    var file = try std.Io.Dir.cwd().openFile(io, path, .{ .mode = .read_write });
    defer file.close(io);

    var header: macho.mach_header_64 = undefined;
    const header_n = try file.readPositionalAll(io, std.mem.asBytes(&header), 0);
    if (header_n != @sizeOf(macho.mach_header_64)) return error.UnexpectedEof;
    if (header.magic != macho.MH_MAGIC_64) return error.NotMacho64;

    var offset: u64 = @sizeOf(macho.mach_header_64);
    var i: u32 = 0;
    while (i < header.ncmds) : (i += 1) {
        var lc: macho.load_command = undefined;
        const lc_n = try file.readPositionalAll(io, std.mem.asBytes(&lc), offset);
        if (lc_n != @sizeOf(macho.load_command)) return error.UnexpectedEof;
        if (lc.cmd == .MAIN) {
            // entry_point_command layout: cmd (u32) + cmdsize (u32) + entryoff (u64) + stacksize (u64).
            const stacksize_offset = offset + 16;
            try file.writePositionalAll(io, std.mem.asBytes(&stacksize), stacksize_offset);
            return;
        }
        offset += lc.cmdsize;
    }
    // No LC_MAIN—leave as-is (e.g. dylibs or unusual layouts).
}

fn findArg(args: []const []const u8, needle: []const u8) ?usize {
    for (args, 0..) |arg, i| {
        if (std.mem.eql(u8, arg, needle)) return i;
    }
    return null;
}

/// Whether `args` contains an argument starting with `prefix`, for the linker
/// options that are spelled as a single `--flag=value` argument.
fn findArgWithPrefix(args: []const []const u8, prefix: []const u8) ?usize {
    for (args, 0..) |arg, i| {
        if (std.mem.startsWith(u8, arg, prefix)) return i;
    }
    return null;
}

/// Whether `args` contains `flag` immediately followed by `value`, for the
/// linker options that are spelled as two separate arguments.
fn hasArgPair(args: []const []const u8, flag: []const u8, value: []const u8) bool {
    if (args.len == 0) return false;
    for (args[0 .. args.len - 1], 0..) |arg, i| {
        if (std.mem.eql(u8, arg, flag) and std.mem.eql(u8, args[i + 1], value)) return true;
    }
    return false;
}

test "only non-debug size wasm optimizes StackIR and strips target features" {
    const size = binaryenConfig(.{ .output_path = "out.wasm", .object_files = &.{}, .wasm_optimize = .size });
    try std.testing.expectEqual(@as(u8, 1), size.strip_target_features);
    try std.testing.expectEqual(@as(u8, 1), size.optimize_stack_ir);

    const size_debug = binaryenConfig(.{ .output_path = "out.wasm", .object_files = &.{}, .wasm_optimize = .size, .wasm_debug_info = true });
    try std.testing.expectEqual(@as(u8, 0), size_debug.strip_target_features);
    try std.testing.expectEqual(@as(u8, 0), size_debug.optimize_stack_ir);

    const speed = binaryenConfig(.{ .output_path = "out.wasm", .object_files = &.{}, .wasm_optimize = .speed });
    try std.testing.expectEqual(@as(u8, 0), speed.strip_target_features);
    try std.testing.expectEqual(@as(u8, 0), speed.optimize_stack_ir);
    try std.testing.expectEqual(@as(u8, 0), speed.webassembly_1_0);

    const v1 = binaryenConfig(.{ .output_path = "out.wasm", .object_files = &.{}, .wasm_optimize = .speed, .wasm_cpu_level = .v1 });
    try std.testing.expectEqual(@as(u8, 1), v1.webassembly_1_0);
}

test "wasm initial memory reaches wasm-ld only when configured" {
    var arena_instance = collections.SingleThreadArena.init(std.testing.allocator);
    defer arena_instance.deinit();

    var io = Io.create(std.testing.io);
    var ctx = CliCtx.init(std.testing.allocator, arena_instance.allocator(), &io, .build);
    ctx.initIo();
    defer ctx.deinit();

    // Unconfigured: no --initial-memory at all, so wasm-ld sizes memory
    // itself from the data segments plus the stack.
    const auto_config = LinkConfig{
        .target_format = .wasm,
        .target_os = .freestanding,
        .target_arch = .wasm32,
        .output_path = "test_output.wasm",
        .object_files = &.{"app.o"},
    };
    const auto_args = try buildLinkArgs(&ctx, auto_config);
    try std.testing.expectEqual(@as(?usize, null), findArgWithPrefix(auto_args.items, "--initial-memory="));

    // Configured: the exact value reaches wasm-ld.
    const sized_config = LinkConfig{
        .target_format = .wasm,
        .target_os = .freestanding,
        .target_arch = .wasm32,
        .output_path = "test_output.wasm",
        .object_files = &.{"app.o"},
        .wasm_initial_memory = 1114112,
    };
    const sized_args = try buildLinkArgs(&ctx, sized_config);
    const idx = findArgWithPrefix(sized_args.items, "--initial-memory=") orelse return error.MissingInitialMemory;
    try std.testing.expectEqualStrings("--initial-memory=1114112", sized_args.items[idx]);
}

test "every wasm link declares a maximum memory below 4 GiB" {
    var arena_instance = collections.SingleThreadArena.init(std.testing.allocator);
    defer arena_instance.deinit();

    var io = Io.create(std.testing.io);
    var ctx = CliCtx.init(std.testing.allocator, arena_instance.allocator(), &io, .build);
    ctx.initIo();
    defer ctx.deinit();

    const cases = [_]struct { global_base: ?u32, maximum: ?u64, expected: []const u8 }{
        .{ .global_base = null, .maximum = null, .expected = "--max-memory=4286578688" },
        .{ .global_base = null, .maximum = 16777216, .expected = "--max-memory=16777216" },
        .{ .global_base = 1024, .maximum = null, .expected = "--max-memory=4294901760" },
        .{ .global_base = 1024, .maximum = 16777216, .expected = "--max-memory=16777216" },
    };
    for (cases) |case| {
        const args = try buildLinkArgs(&ctx, .{
            .target_format = .wasm,
            .target_os = .freestanding,
            .target_arch = .wasm32,
            .output_path = "test_output.wasm",
            .object_files = &.{"app.o"},
            .wasm_global_base = case.global_base,
            .wasm_maximum_memory = case.maximum,
        });
        const at = findArgWithPrefix(args.items, "--max-memory=") orelse return error.MissingMaximumMemory;
        try std.testing.expectEqualStrings(case.expected, args.items[at]);
        try std.testing.expectEqual(@as(?usize, null), findArgWithPrefix(args.items[at + 1 ..], "--max-memory="));
    }
}

test "wasm links import undefined functions without ignoring missing exports" {
    var arena_instance = collections.SingleThreadArena.init(std.testing.allocator);
    defer arena_instance.deinit();

    var io = Io.create(std.testing.io);
    var ctx = CliCtx.init(std.testing.allocator, arena_instance.allocator(), &io, .build);
    ctx.initIo();
    defer ctx.deinit();

    const config = LinkConfig{
        .target_format = .wasm,
        .target_os = .freestanding,
        .target_arch = .wasm32,
        .output_path = "test_output.wasm",
        .object_files = &.{"app.o"},
        .wasm_exports = &.{"run"},
    };
    const args = try buildLinkArgs(&ctx, config);

    _ = findArg(args.items, "--import-undefined") orelse return error.MissingImportUndefined;
    try std.testing.expectEqual(@as(?usize, null), findArg(args.items, "--allow-undefined"));
    _ = findArg(args.items, "--export=run") orelse return error.MissingExport;
}

test "force undefined symbols use target linker spelling" {
    var arena_instance = collections.SingleThreadArena.init(std.testing.allocator);
    defer arena_instance.deinit();

    var io = Io.create(std.testing.io);
    var ctx = CliCtx.init(std.testing.allocator, arena_instance.allocator(), &io, .build);
    ctx.initIo();
    defer ctx.deinit();

    const mac_config = LinkConfig{
        .target_format = .macho,
        .target_os = .macos,
        .target_arch = .x86_64,
        .output_path = "test_output",
        .object_files = &.{"app.o"},
        .force_undefined_symbols = &.{"roc__answer"},
    };
    const mac_args = try buildLinkArgs(&ctx, mac_config);
    const mac_u_idx = findArg(mac_args.items, "-u") orelse return error.MissingForceUndefined;
    try std.testing.expect(mac_u_idx + 1 < mac_args.items.len);
    try std.testing.expectEqualStrings("_roc__answer", mac_args.items[mac_u_idx + 1]);

    const linux_config = LinkConfig{
        .target_format = .elf,
        .target_abi = .musl,
        .target_os = .linux,
        .target_arch = .x86_64,
        .output_path = "test_output",
        .object_files = &.{"app.o"},
        .force_undefined_symbols = &.{"roc__answer"},
    };
    const linux_args = try buildLinkArgs(&ctx, linux_config);
    _ = findArg(linux_args.items, "--undefined=roc__answer") orelse return error.MissingForceUndefined;
}

test "Linux executable links default to PIE without changing shared libraries" {
    var arena = collections.SingleThreadArena.init(std.testing.allocator);
    defer arena.deinit();
    var io = Io.create(std.testing.io);
    var ctx = CliCtx.init(std.testing.allocator, arena.allocator(), &io, .build);
    ctx.initIo();
    defer ctx.deinit();
    for ([_]std.Target.Cpu.Arch{ .x86_64, .aarch64, .arm }) |arch| {
        for ([_]TargetAbi{ .musl, .gnu }) |abi| {
            var config = LinkConfig{
                .target_format = .elf,
                .target_os = .linux,
                .target_arch = arch,
                .target_abi = abi,
                .output_path = "program",
                .object_files = &.{"app.o"},
            };
            const executable = try buildLinkArgs(&ctx, config);
            try std.testing.expect(findArg(executable.items, "-pie") != null);
            try std.testing.expect(findArg(executable.items, "text") != null);
            try std.testing.expectEqual(abi == .musl, findArg(executable.items, "-static") != null);
            try std.testing.expectEqual(abi == .gnu, findArg(executable.items, "-dynamic-linker") != null);
            config.output_kind = .shared_lib;
            const shared = try buildLinkArgs(&ctx, config);
            try std.testing.expect(findArg(shared.items, "-shared") != null);
            try std.testing.expect(findArg(shared.items, "-pie") == null);
        }
    }
}

test "macOS and Windows links explicitly enable address randomization" {
    var arena = collections.SingleThreadArena.init(std.testing.allocator);
    defer arena.deinit();
    var io = Io.create(std.testing.io);
    var ctx = CliCtx.init(std.testing.allocator, arena.allocator(), &io, .build);
    ctx.initIo();
    defer ctx.deinit();
    for ([_]std.Target.Cpu.Arch{ .x86_64, .aarch64 }) |arch| {
        for ([_]OutputKind{ .exe, .shared_lib }) |kind| {
            const mac = try buildLinkArgs(&ctx, .{
                .target_format = .macho,
                .target_os = .macos,
                .target_arch = arch,
                .output_kind = kind,
                .output_path = "program",
                .object_files = &.{"app.o"},
            });
            try std.testing.expectEqual(kind == .exe, findArg(mac.items, "-pie") != null);
            for ([_]TargetAbi{ .msvc, .mingw }) |abi| {
                const windows = try buildLinkArgs(&ctx, .{
                    .target_format = .coff,
                    .target_os = .windows,
                    .target_arch = arch,
                    .target_abi = abi,
                    .output_kind = kind,
                    .output_path = "program.exe",
                    .object_files = &.{"app.obj"},
                });
                try std.testing.expect(findArg(windows.items, "/dynamicbase") != null);
                try std.testing.expect(findArg(windows.items, "/highentropyva") != null);
                try std.testing.expect(findArg(windows.items, "/fixed:no") != null);
            }
        }
    }
}

test "Windows runtime ABI is carried from RocTarget into the linker" {
    try std.testing.expectEqual(TargetAbi.msvc, TargetAbi.fromRocTarget(.x64win));
    try std.testing.expectEqual(TargetAbi.msvc, TargetAbi.fromRocTarget(.arm64v1win));
    try std.testing.expectEqual(TargetAbi.mingw, TargetAbi.fromRocTarget(.x64mingw));
    try std.testing.expectEqual(TargetAbi.mingw, TargetAbi.fromRocTarget(.arm64v1mingw));
}

test "MinGW linking uses explicit platform runtime inputs without MSVC defaults" {
    var arena_instance = collections.SingleThreadArena.init(std.testing.allocator);
    defer arena_instance.deinit();

    var io = Io.create(std.testing.io);
    var ctx = CliCtx.init(std.testing.allocator, arena_instance.allocator(), &io, .build);
    ctx.initIo();
    defer ctx.deinit();

    const config = LinkConfig{
        .target_format = .coff,
        .target_abi = .mingw,
        .target_os = .windows,
        .target_arch = .aarch64,
        .output_path = "app.exe",
        .object_files = &.{"roc_app.obj"},
        .platform_files_pre = &.{ "crt2.obj", "libhost.a" },
        .platform_files_post = &.{ "libmingw32.a", "libkernel32.a" },
        .lazy_platform_archives = true,
    };

    const args = try buildLinkArgs(&ctx, config);

    try std.testing.expectEqualStrings("lld-link", args.items[0]);
    _ = findArg(args.items, "-lldmingw") orelse return error.MissingMinGWMode;
    _ = findArg(args.items, "/nodefaultlib") orelse return error.MissingNoDefaultLib;
    _ = findArg(args.items, "/alternatename:__image_base__=__ImageBase") orelse return error.MissingImageBaseAlias;
    _ = findArg(args.items, "/alternatename:_DllMainCRTStartup=DllMainCRTStartup") orelse return error.MissingDllEntryAlias;
    _ = findArg(args.items, "/machine:arm64") orelse return error.MissingMachine;
    _ = findArg(args.items, "crt2.obj") orelse return error.MissingPlatformInput;
    _ = findArg(args.items, "libhost.a") orelse return error.MissingPlatformInput;
    _ = findArg(args.items, "roc_app.obj") orelse return error.MissingAppObject;
    _ = findArg(args.items, "libmingw32.a") orelse return error.MissingPlatformInput;
    _ = findArg(args.items, "libkernel32.a") orelse return error.MissingPlatformInput;

    for (args.items) |arg| {
        try std.testing.expect(!std.mem.startsWith(u8, arg, "/libpath:"));
        try std.testing.expect(!std.mem.startsWith(u8, arg, "/defaultlib:"));
    }
}

test "MSVC linking uses explicit platform runtime inputs and discovers nothing" {
    var arena_instance = collections.SingleThreadArena.init(std.testing.allocator);
    defer arena_instance.deinit();

    var io = Io.create(std.testing.io);
    var ctx = CliCtx.init(std.testing.allocator, arena_instance.allocator(), &io, .build);
    ctx.initIo();
    defer ctx.deinit();

    // aarch64 from any host: an MSVC link that consulted the machine it runs
    // on could not build these arguments without that target's SDK installed.
    const config = LinkConfig{
        .target_format = .coff,
        .target_abi = .msvc,
        .target_os = .windows,
        .target_arch = .aarch64,
        .output_path = "app.exe",
        .object_files = &.{"roc_app.obj"},
        .platform_files_pre = &.{"host.lib"},
        .platform_files_post = &.{ "msvc_startup.lib", "kernel32.lib" },
        .lazy_platform_archives = true,
    };

    const args = try buildLinkArgs(&ctx, config);

    try std.testing.expectEqualStrings("lld-link", args.items[0]);
    _ = findArg(args.items, "/nodefaultlib") orelse return error.MissingNoDefaultLib;
    _ = findArg(args.items, "/machine:arm64") orelse return error.MissingMachine;
    _ = findArg(args.items, "host.lib") orelse return error.MissingPlatformInput;
    _ = findArg(args.items, "roc_app.obj") orelse return error.MissingAppObject;
    _ = findArg(args.items, "msvc_startup.lib") orelse return error.MissingPlatformInput;
    _ = findArg(args.items, "kernel32.lib") orelse return error.MissingPlatformInput;

    for (args.items) |arg| {
        try std.testing.expect(!std.mem.eql(u8, arg, "-lldmingw"));
        try std.testing.expect(!std.mem.startsWith(u8, arg, "/libpath:"));
        try std.testing.expect(!std.mem.startsWith(u8, arg, "/defaultlib:"));
        try std.testing.expect(!std.mem.startsWith(u8, arg, "/entry:"));
    }
}

test "MSVC links wrap only pre-app platform archives when not lazy" {
    var arena_instance = collections.SingleThreadArena.init(std.testing.allocator);
    defer arena_instance.deinit();

    var io = Io.create(std.testing.io);
    var ctx = CliCtx.init(std.testing.allocator, arena_instance.allocator(), &io, .build);
    ctx.initIo();
    defer ctx.deinit();

    // As on MinGW: the host archive needs every member, but the runtime and
    // import libraries listed after `app` must stay lazy.
    const config = LinkConfig{
        .target_format = .coff,
        .target_abi = .msvc,
        .target_os = .windows,
        .target_arch = .x86_64,
        .output_path = "app.exe",
        .object_files = &.{"roc_app.obj"},
        .platform_files_pre = &.{"host.lib"},
        .platform_files_post = &.{ "msvc_startup.lib", "kernel32.lib" },
        .lazy_platform_archives = false,
    };

    const args = try buildLinkArgs(&ctx, config);

    _ = findArg(args.items, "/wholearchive:host.lib") orelse return error.MissingHostWholeArchive;
    _ = findArg(args.items, "msvc_startup.lib") orelse return error.MissingPlatformInput;
    _ = findArg(args.items, "kernel32.lib") orelse return error.MissingPlatformInput;
    for (args.items) |arg| {
        try std.testing.expect(!std.mem.eql(u8, arg, "/wholearchive:msvc_startup.lib"));
        try std.testing.expect(!std.mem.eql(u8, arg, "/wholearchive:kernel32.lib"));
    }
}

test "mingw links wrap only pre-app platform archives when not lazy" {
    var arena_instance = collections.SingleThreadArena.init(std.testing.allocator);
    defer arena_instance.deinit();

    var io = Io.create(std.testing.io);
    var ctx = CliCtx.init(std.testing.allocator, arena_instance.allocator(), &io, .build);
    ctx.initIo();
    defer ctx.deinit();

    // A vtable-ABI link needs the whole host archive, but the C runtime and
    // import libraries a MinGW platform lists after `app` must stay lazy:
    // whole-archive loading them pulls every member and their overlapping
    // definitions collide.
    const config = LinkConfig{
        .target_format = .coff,
        .target_abi = .mingw,
        .target_os = .windows,
        .target_arch = .x86_64,
        .output_path = "app.exe",
        .object_files = &.{"roc_app.obj"},
        .platform_files_pre = &.{ "crt2.obj", "host.lib" },
        .platform_files_post = &.{ "libmingw32.lib", "kernel32.lib" },
        .lazy_platform_archives = false,
    };

    const args = try buildLinkArgs(&ctx, config);

    _ = findArg(args.items, "/wholearchive:host.lib") orelse return error.MissingHostWholeArchive;
    _ = findArg(args.items, "libmingw32.lib") orelse return error.MissingPlatformInput;
    _ = findArg(args.items, "kernel32.lib") orelse return error.MissingPlatformInput;
    for (args.items) |arg| {
        try std.testing.expect(!std.mem.eql(u8, arg, "/wholearchive:libmingw32.lib"));
        try std.testing.expect(!std.mem.eql(u8, arg, "/wholearchive:kernel32.lib"));
    }
}

test "shared library exports use target linker spelling" {
    var arena_instance = collections.SingleThreadArena.init(std.testing.allocator);
    defer arena_instance.deinit();

    var io = Io.create(std.testing.io);
    var ctx = CliCtx.init(std.testing.allocator, arena_instance.allocator(), &io, .build);
    ctx.initIo();
    defer ctx.deinit();

    // Windows: /export: both exports and force-includes.
    var win_args = std.array_list.Managed([]const u8).init(ctx.arena);
    try appendSharedLibraryExports(&ctx, &win_args, .windows, .coff, .shared_lib, &.{"roc_run_app"});
    _ = findArg(win_args.items, "/export:roc_run_app") orelse return error.MissingExport;

    // macOS: -exported_symbol + -u, both underscore-prefixed.
    var mac_args = std.array_list.Managed([]const u8).init(ctx.arena);
    try appendSharedLibraryExports(&ctx, &mac_args, .macos, .macho, .shared_lib, &.{"roc_run_app"});
    const mac_exp_idx = findArg(mac_args.items, "-exported_symbol") orelse return error.MissingExport;
    try std.testing.expect(mac_exp_idx + 1 < mac_args.items.len);
    try std.testing.expectEqualStrings("_roc_run_app", mac_args.items[mac_exp_idx + 1]);

    // ELF: --export-dynamic-symbol + --undefined to root and pull the member.
    var linux_args = std.array_list.Managed([]const u8).init(ctx.arena);
    try appendSharedLibraryExports(&ctx, &linux_args, .linux, .elf, .shared_lib, &.{"roc_run_app"});
    _ = findArg(linux_args.items, "--export-dynamic-symbol=roc_run_app") orelse return error.MissingExport;
    _ = findArg(linux_args.items, "--undefined=roc_run_app") orelse return error.MissingExport;

    // Exports must not leak into a non-shared (exe) link.
    var exe_args = std.array_list.Managed([]const u8).init(ctx.arena);
    try appendSharedLibraryExports(&ctx, &exe_args, .windows, .coff, .exe, &.{"roc_run_app"});
    try std.testing.expectEqual(@as(?usize, null), findArg(exe_args.items, "/export:roc_run_app"));
}

test "macOS platform archives use scoped force_load" {
    var tmp = std.testing.tmpDir(.{});
    defer tmp.cleanup();

    var archive_file = try tmp.dir.createFile(std.testing.io, "libhost.a", .{});
    defer archive_file.close(std.testing.io);
    try archive_file.writeStreamingAll(std.testing.io, "!<arch>\n");

    const archive_path = try tmp.dir.realPathFileAlloc(std.testing.io, "libhost.a", std.testing.allocator);
    defer std.testing.allocator.free(archive_path);
    const scratch_dir = try tmp.dir.realPathFileAlloc(std.testing.io, ".", std.testing.allocator);
    defer std.testing.allocator.free(scratch_dir);

    var arena_instance = collections.SingleThreadArena.init(std.testing.allocator);
    defer arena_instance.deinit();

    var io = Io.create(std.testing.io);
    var ctx = CliCtx.init(std.testing.allocator, arena_instance.allocator(), &io, .build);
    ctx.initIo();
    defer ctx.deinit();

    const config = LinkConfig{
        .target_format = .macho,
        .target_os = .macos,
        .target_arch = .x86_64,
        .output_path = "test_output",
        .object_files = &.{"libroc_interpreter_shim.a"},
        .platform_files_pre = &.{archive_path},
        .scratch_dir = scratch_dir,
    };

    const args = try buildLinkArgs(&ctx, config);

    try std.testing.expectEqual(@as(?usize, null), findArg(args.items, "-all_load"));
    const force_idx = findArg(args.items, "-force_load") orelse return error.MissingForceLoad;
    try std.testing.expect(force_idx + 1 < args.items.len);
    try std.testing.expectEqualStrings(archive_path, args.items[force_idx + 1]);
}

test "paths starting with @ or - reach LLD as paths" {
    var tmp = std.testing.tmpDir(.{});
    defer tmp.cleanup();

    // A platform sysroot bundling frameworks whose names LLD would otherwise
    // read as a response file and as an option.
    for ([_][]const u8{ "@evil", "-evil" }) |name| {
        var buf: [128]u8 = undefined;
        const tbd = try std.fmt.bufPrint(&buf, "macos-sysroot/System/Library/Frameworks/{s}.framework/{s}.tbd", .{ name, name });
        try tmp.dir.createDirPath(std.testing.io, std.fs.path.dirname(tbd).?);
        try tmp.dir.writeFile(std.testing.io, .{ .sub_path = tbd, .data = "" });
    }
    try tmp.dir.createDirPath(std.testing.io, "macos-sysroot/usr/lib");
    try tmp.dir.writeFile(std.testing.io, .{ .sub_path = "macos-sysroot/usr/lib/libSystem.tbd", .data = "" });
    const files_dir = try tmp.dir.realPathFileAlloc(std.testing.io, ".", std.testing.allocator);
    defer std.testing.allocator.free(files_dir);

    var arena_instance = collections.SingleThreadArena.init(std.testing.allocator);
    defer arena_instance.deinit();

    var io = Io.create(std.testing.io);
    var ctx = CliCtx.init(std.testing.allocator, arena_instance.allocator(), &io, .build);
    ctx.initIo();
    defer ctx.deinit();

    const args = try buildLinkArgs(&ctx, .{
        .target_format = .macho,
        .target_os = .macos,
        .target_arch = .x86_64,
        .output_path = "@out",
        .object_files = &.{"-app.o"},
        .platform_files_dir = files_dir,
    });

    for (args.items) |arg| {
        try std.testing.expect(arg.len == 0 or arg[0] != '@');
    }
    try std.testing.expect(findArg(args.items, "-framework") == null);
    const sep = std.fs.path.sep_str;
    const out_idx = findArg(args.items, "-o") orelse return error.MissingOutput;
    try std.testing.expectEqualStrings("." ++ sep ++ "@out", args.items[out_idx + 1]);
    _ = findArg(args.items, "." ++ sep ++ "-app.o") orelse return error.MissingObject;
    for ([_][]const u8{ "@evil", "-evil" }) |name| {
        const tbd = try std.fmt.allocPrint(ctx.arena, "{s}" ++ sep ++ "macos-sysroot" ++ sep ++ "System" ++ sep ++ "Library" ++ sep ++ "Frameworks" ++ sep ++ "{s}.framework" ++ sep ++ "{s}.tbd", .{ files_dir, name, name });
        _ = findArg(args.items, tbd) orelse return error.MissingFramework;
    }
}

test "macOS non-archive platform files are passed directly" {
    var tmp = std.testing.tmpDir(.{});
    defer tmp.cleanup();

    var object_file = try tmp.dir.createFile(std.testing.io, "host.o", .{});
    defer object_file.close(std.testing.io);
    try object_file.writeStreamingAll(std.testing.io, "mach-o!!");

    const object_path = try tmp.dir.realPathFileAlloc(std.testing.io, "host.o", std.testing.allocator);
    defer std.testing.allocator.free(object_path);
    const scratch_dir = try tmp.dir.realPathFileAlloc(std.testing.io, ".", std.testing.allocator);
    defer std.testing.allocator.free(scratch_dir);

    var arena_instance = collections.SingleThreadArena.init(std.testing.allocator);
    defer arena_instance.deinit();

    var io = Io.create(std.testing.io);
    var ctx = CliCtx.init(std.testing.allocator, arena_instance.allocator(), &io, .build);
    ctx.initIo();
    defer ctx.deinit();

    const config = LinkConfig{
        .target_format = .macho,
        .target_os = .macos,
        .target_arch = .x86_64,
        .output_path = "test_output",
        .object_files = &.{"libroc_interpreter_shim.a"},
        .platform_files_pre = &.{object_path},
        .scratch_dir = scratch_dir,
    };

    const args = try buildLinkArgs(&ctx, config);

    try std.testing.expectEqual(@as(?usize, null), findArg(args.items, "-all_load"));
    try std.testing.expectEqual(@as(?usize, null), findArg(args.items, "-force_load"));
    _ = findArg(args.items, object_path) orelse return error.MissingObjectFile;
}

test "macOS executables leave the in-process recorders undefined" {
    var tmp = std.testing.tmpDir(.{});
    defer tmp.cleanup();
    const scratch_dir = try tmp.dir.realPathFileAlloc(std.testing.io, ".", std.testing.allocator);
    defer std.testing.allocator.free(scratch_dir);

    var arena_instance = collections.SingleThreadArena.init(std.testing.allocator);
    defer arena_instance.deinit();

    var io = Io.create(std.testing.io);
    var ctx = CliCtx.init(std.testing.allocator, arena_instance.allocator(), &io, .build);
    ctx.initIo();
    defer ctx.deinit();

    const config = LinkConfig{
        .target_format = .macho,
        .target_os = .macos,
        .target_arch = .aarch64,
        .output_path = "test_output",
        .object_files = &.{"app.o"},
        .scratch_dir = scratch_dir,
    };

    const args = try buildLinkArgs(&ctx, config);

    for (shim_symbols.in_process_recorder_set) |symbol| {
        const mangled = try std.fmt.allocPrint(arena_instance.allocator(), "_{s}", .{symbol});
        const at = findArg(args.items, mangled) orelse return error.MissingUndefinedRecorder;
        try std.testing.expect(at > 0);
        try std.testing.expectEqualStrings("-U", args.items[at - 1]);
    }
}

test "macOS links without a platform sysroot use roc's own libSystem stub and no search paths" {
    var tmp = std.testing.tmpDir(.{});
    defer tmp.cleanup();
    const scratch_dir = try tmp.dir.realPathFileAlloc(std.testing.io, ".", std.testing.allocator);
    defer std.testing.allocator.free(scratch_dir);

    var arena_instance = collections.SingleThreadArena.init(std.testing.allocator);
    defer arena_instance.deinit();

    var io = Io.create(std.testing.io);
    var ctx = CliCtx.init(std.testing.allocator, arena_instance.allocator(), &io, .build);
    ctx.initIo();
    defer ctx.deinit();

    const config = LinkConfig{
        .target_format = .macho,
        .target_os = .macos,
        .target_arch = .aarch64,
        .output_path = "test_output",
        .object_files = &.{"app.o"},
        .scratch_dir = scratch_dir,
    };

    const args = try buildLinkArgs(&ctx, config);

    // Nothing names a directory on the machine that built `roc`.
    try std.testing.expectEqual(@as(?usize, null), findArg(args.items, "-syslibroot"));
    try std.testing.expectEqual(@as(?usize, null), findArg(args.items, "-lSystem"));
    _ = findArg(args.items, "-Z") orelse return error.MissingNoStandardSearchPaths;
    const stub_path = try std.fs.path.join(arena_instance.allocator(), &.{ scratch_dir, "libSystem.tbd" });
    _ = findArg(args.items, stub_path) orelse return error.MissingLibSystemStub;
    const written = try tmp.dir.readFileAlloc(std.testing.io, "libSystem.tbd", std.testing.allocator, .unlimited);
    defer std.testing.allocator.free(written);
    try std.testing.expectEqualStrings(libsystem_tbd, written);
}

test "native glibc executables name the canonical program interpreter" {
    const cases = [_]struct { arch: std.Target.Cpu.Arch, interpreter: []const u8 }{
        .{ .arch = .x86_64, .interpreter = "/lib64/ld-linux-x86-64.so.2" },
        .{ .arch = .aarch64, .interpreter = "/lib/ld-linux-aarch64.so.1" },
    };

    for (cases) |case| {
        var arena_instance = collections.SingleThreadArena.init(std.testing.allocator);
        defer arena_instance.deinit();

        var io = Io.create(std.testing.io);
        var ctx = CliCtx.init(std.testing.allocator, arena_instance.allocator(), &io, .build);
        ctx.initIo();
        defer ctx.deinit();

        const config = LinkConfig{
            .target_format = .elf,
            .target_os = .linux,
            .target_abi = .gnu,
            .target_arch = case.arch,
            .output_path = "test_output",
            .object_files = &.{"libroc_interpreter_shim.a"},
        };

        const args = try buildLinkArgs(&ctx, config);

        try std.testing.expectEqualStrings("ld.lld", args.items[0]);
        const linker_idx = findArg(args.items, "-dynamic-linker") orelse return error.MissingDynamicLinker;
        try std.testing.expect(linker_idx + 1 < args.items.len);
        try std.testing.expectEqualStrings(case.interpreter, args.items[linker_idx + 1]);
    }
}

test "x86-64 Linux protects zero-fill segments unless the host guarantees file-backed data" {
    // repro for https://github.com/roc-lang/roc/issues/9571
    const abis = [_]TargetAbi{ .musl, .gnu };

    for (abis) |abi| {
        var arena_instance = collections.SingleThreadArena.init(std.testing.allocator);
        defer arena_instance.deinit();

        var io = Io.create(std.testing.io);
        var ctx = CliCtx.init(std.testing.allocator, arena_instance.allocator(), &io, .build);
        ctx.initIo();
        defer ctx.deinit();

        const config = LinkConfig{
            .target_format = .elf,
            .target_os = .linux,
            .target_abi = abi,
            .target_arch = .x86_64,
            .output_path = "test_output",
            .object_files = &.{"libroc_interpreter_shim.a"},
        };

        const args = try buildLinkArgs(&ctx, config);

        const z_idx = findArg(args.items, "separate-loadable-segments") orelse return error.MissingSeparateLoadableSegments;
        try std.testing.expectEqualStrings("-z", args.items[z_idx - 1]);
        try std.testing.expect(findArg(args.items, "--strip-all") == null);

        var compact = config;
        compact.file_backed_linux_data = true;
        compact.strip_elf = true;
        const size = try buildLinkArgs(&ctx, compact);
        try std.testing.expect(findArg(size.items, "separate-loadable-segments") == null);
        try std.testing.expect(findArg(size.items, "separate-code") != null);
        try std.testing.expect(findArg(size.items, "--strip-all") != null);
        try std.testing.expect(findArg(size.items, "--eh-frame-hdr") != null);
        try std.testing.expect(findArg(size.items, "--build-id") != null);
        try std.testing.expect(findArg(size.items, "-pie") != null);
        try std.testing.expect(findArg(size.items, "norelro") == null);
    }
}

test "BSD executables name their OS program interpreter" {
    const cases = [_]struct { os: std.Target.Os.Tag, interpreter: []const u8 }{
        .{ .os = .freebsd, .interpreter = "/libexec/ld-elf.so.1" },
        .{ .os = .openbsd, .interpreter = "/usr/libexec/ld.so" },
        .{ .os = .netbsd, .interpreter = "/usr/libexec/ld.elf_so" },
    };

    for (cases) |case| {
        var arena_instance = collections.SingleThreadArena.init(std.testing.allocator);
        defer arena_instance.deinit();

        var io = Io.create(std.testing.io);
        var ctx = CliCtx.init(std.testing.allocator, arena_instance.allocator(), &io, .build);
        ctx.initIo();
        defer ctx.deinit();

        const config = LinkConfig{
            .target_format = .elf,
            .target_os = case.os,
            .target_arch = .x86_64,
            .output_path = "test_output",
            .object_files = &.{"libroc_interpreter_shim.a"},
        };

        const args = try buildLinkArgs(&ctx, config);

        try std.testing.expectEqualStrings("ld.lld", args.items[0]);
        const linker_idx = findArg(args.items, "-dynamic-linker") orelse return error.MissingDynamicLinker;
        try std.testing.expect(linker_idx + 1 < args.items.len);
        try std.testing.expectEqualStrings(case.interpreter, args.items[linker_idx + 1]);

        try std.testing.expect(hasArgPair(args.items, "-z", "relro"));
        try std.testing.expect(hasArgPair(args.items, "-z", "now"));
    }
}

test "BSD shared libraries have no program interpreter" {
    var arena_instance = collections.SingleThreadArena.init(std.testing.allocator);
    defer arena_instance.deinit();

    var io = Io.create(std.testing.io);
    var ctx = CliCtx.init(std.testing.allocator, arena_instance.allocator(), &io, .build);
    ctx.initIo();
    defer ctx.deinit();

    const config = LinkConfig{
        .target_format = .elf,
        .target_os = .openbsd,
        .target_arch = .x86_64,
        .output_path = "test_output",
        .output_kind = .shared_lib,
        .object_files = &.{"libroc_interpreter_shim.a"},
    };

    const args = try buildLinkArgs(&ctx, config);

    _ = findArg(args.items, "-shared") orelse return error.MissingSharedFlag;
    try std.testing.expectEqual(@as(?usize, null), findArg(args.items, "-dynamic-linker"));
}

test "only OpenBSD executables opt out of branch target enforcement" {
    const cases = [_]struct { os: std.Target.Os.Tag, output_kind: OutputKind, nobtcfi: bool }{
        .{ .os = .openbsd, .output_kind = .exe, .nobtcfi = true },
        .{ .os = .openbsd, .output_kind = .shared_lib, .nobtcfi = false },
        .{ .os = .freebsd, .output_kind = .exe, .nobtcfi = false },
        .{ .os = .netbsd, .output_kind = .exe, .nobtcfi = false },
    };

    for (cases) |case| {
        var arena_instance = collections.SingleThreadArena.init(std.testing.allocator);
        defer arena_instance.deinit();

        var io = Io.create(std.testing.io);
        var ctx = CliCtx.init(std.testing.allocator, arena_instance.allocator(), &io, .build);
        ctx.initIo();
        defer ctx.deinit();

        const config = LinkConfig{
            .target_format = .elf,
            .target_os = case.os,
            .target_arch = .x86_64,
            .output_path = "test_output",
            .output_kind = case.output_kind,
            .object_files = &.{"libroc_interpreter_shim.a"},
        };

        const args = try buildLinkArgs(&ctx, config);

        try std.testing.expectEqual(case.nobtcfi, hasArgPair(args.items, "-z", "nobtcfi"));
    }
}

test "freestanding BSD executables have no program interpreter" {
    const cases = [_]std.Target.Os.Tag{ .freebsd, .netbsd };

    for (cases) |target_os| {
        var arena_instance = collections.SingleThreadArena.init(std.testing.allocator);
        defer arena_instance.deinit();

        var io = Io.create(std.testing.io);
        var ctx = CliCtx.init(std.testing.allocator, arena_instance.allocator(), &io, .build);
        ctx.initIo();
        defer ctx.deinit();

        const config = LinkConfig{
            .target_format = .elf,
            .target_abi = .freestanding,
            .target_os = target_os,
            .target_arch = .x86_64,
            .output_path = "test_output",
            .object_files = &.{"roc_default_platform.o"},
        };

        const args = try buildLinkArgs(&ctx, config);

        _ = findArg(args.items, "-static") orelse return error.MissingStaticFlag;
        try std.testing.expectEqual(@as(?usize, null), findArg(args.items, "-dynamic-linker"));
    }
}

test "link error when LLVM not available" {
    if (comptime !llvm_available) {
        var io = Io.create(std.testing.io);
        var ctx = CliCtx.init(std.testing.allocator, std.testing.allocator, &io, .build);
        ctx.initIo();
        defer ctx.deinit();

        const config = LinkConfig{
            .output_path = "test_output",
            .object_files = &.{ "file1.o", "file2.o" },
        };

        const result = link(&ctx, config);
        try std.testing.expectError(LinkError.LLVMNotAvailable, result);
    }
}
