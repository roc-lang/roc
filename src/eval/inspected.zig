//! Checked-module compilation and inspected evaluation support.

const std = @import("std");
const base = @import("base");
const can = @import("can");
const check = @import("check");
const builtin = @import("builtin");
const build_options = @import("build_options");
const parse = @import("parse");
const builtins = @import("builtins");
const backend = @import("backend");
const collections = @import("collections");
const compiled_builtins = @import("compiled_builtins");
const lir = @import("lir");
const roc_target = @import("roc_target");
const reporting = @import("reporting");

const builtin_static = can.BuiltinStatic;
const CompileTimeFinalization = @import("compile_time_finalization.zig");
const Interpreter = @import("interpreter.zig").Interpreter;
const RuntimeHostEnv = @import("runtime_host.zig");
const object_image = @import("object_image.zig");
const InspectedRun = @import("inspected_run.zig");

const Allocator = std.mem.Allocator;
const CoreCtx = @import("ctx").CoreCtx;
const Can = can.Can;
const Check = check.Check;
const CIR = can.CIR;
const ModuleEnv = can.ModuleEnv;
const HostLirCodeGen = backend.HostLirCodeGen;
const ExecutableMemory = backend.ExecutableMemory;
const LayoutStore = @import("layout").Store;
const LayoutIdx = @import("layout").Idx;
const LirProcSpecId = lir.LirProcSpecId;
const LirImage = lir.LirImage;

/// Failures while compiling or executing an inspected root.
pub const Error = Allocator.Error || lir.CheckedPipeline.LowerResourceError || std.Thread.SpawnError || std.DynLib.Error || std.Io.File.OpenError || std.Io.File.Reader.Error || std.Io.File.Writer.Error || std.Io.File.StatError || std.Io.File.ReadPositionalError || std.Io.Writer.Error || check.CheckedArtifact.CompileTimeFinalizer.Error || error{
    InvalidUtf8,
    LlvmBackendUnavailable,
    DevBackendUnavailable,
    WasmExecFailed,
    TypeCheckError,
    ParseError,
    CorruptEmbeddedBuiltins,
    Crash,
    RuntimeError,
    DivisionByZero,
    ExpectErr,
    EvaluationFailed,
    EntrypointNotFound,
    InvalidLirImage,
    UnsupportedLirImageVersion,
    Internal,
    UnsupportedTarget,
    UnsupportedPlatform,
    UnwindRegistrationFailed,
    PageSizeQueryFailed,
    CreateFileMappingFailed,
    OpenFileMappingFailed,
    MapViewOfFileFailed,
    TempFileOpenFailed,
    TempFileUnlinkFailed,
    ShmOpenFailed,
    ShmUnlinkFailed,
    MemfdCreateFailed,
    FtruncateFailed,
    MmapFailed,
    EmptyCode,
    VirtualAllocFailed,
    MprotectFailed,
    VirtualProtectFailed,
    FlushInstructionCacheFailed,
    InvalidHandle,
    CompilationFailed,
    NoBitcodeModules,
    UnsupportedLlvmTriple,
    MissingBuiltinBitcode,
    LlvmModuleVerificationFailed,
    LlvmObjectEmitFailed,
    BitcodeParseError,
    ModuleLinkFailed,
    LinkFailed,
    UnsupportedLowLevel,
    UnsupportedHostedFunction,
    InvalidHostedFunctionSignature,
    TestExpectedEqual,
    TestUnexpectedResult,
};

/// Compatibility name retained for evaluator tests while production callers use `Error`.
pub const TestHelperError = Error;

/// Captures an eval backend's string output and host allocation count.
pub const EvalRunResult = struct {
    output: []u8,
    allocation_count: u32,
};
const SharedMemoryAllocator = if (builtin.target.os.tag == .freestanding) struct {
    base_ptr: [*]align(1) u8,
    buffer: []align(collections.max_roc_alignment.toByteUnits()) u8,
    fixed_buffer: std.heap.FixedBufferAllocator,
    page_size: usize,

    fn getSystemPageSize() Error!usize {
        return 64 * 1024;
    }

    fn create(_: anytype, size: usize, page_size: usize) Error!@This() {
        const aligned_size = std.mem.alignForward(usize, size, page_size);
        const buffer = try std.heap.wasm_allocator.alignedAlloc(
            u8,
            collections.max_roc_alignment,
            aligned_size,
        );
        errdefer std.heap.wasm_allocator.free(buffer);

        return .{
            .base_ptr = @ptrCast(buffer.ptr),
            .buffer = buffer,
            .fixed_buffer = std.heap.FixedBufferAllocator.init(buffer),
            .page_size = page_size,
        };
    }

    fn createWithMinSize(_: std.Io, preferred_size: usize, _: usize, page_size: usize) Error!@This() {
        return create({}, preferred_size, page_size);
    }

    fn deinit(self: *@This(), _: Allocator) void {
        std.heap.wasm_allocator.free(self.buffer);
    }

    fn allocator(self: *@This()) Allocator {
        return self.fixed_buffer.allocator();
    }

    pub fn getUsedSize(self: *const @This()) usize {
        return self.fixed_buffer.end_index;
    }

    fn getAvailableSize(self: *const @This()) usize {
        return self.buffer.len - self.fixed_buffer.end_index;
    }

    fn updateHeader(_: *@This()) void {}
} else @import("ipc").SharedMemoryAllocator;

/// Monotonic stage timer (std.time.Timer was removed in Zig 0.16).
const StageTimer = if (builtin.target.os.tag == .freestanding) struct {
    fn start() Error!@This() {
        return .{};
    }

    fn read(_: *@This()) u64 {
        return 0;
    }
} else struct {
    start_ns: u64,

    fn start() error{}!@This() {
        return .{ .start_ns = readNs() };
    }

    fn read(self: *@This()) u64 {
        return readNs() - self.start_ns;
    }

    fn readNs() u64 {
        if (builtin.os.tag == .windows) {
            const k32 = struct {
                extern "kernel32" fn QueryPerformanceCounter(*i64) callconv(.winapi) std.os.windows.BOOL;
                extern "kernel32" fn QueryPerformanceFrequency(*i64) callconv(.winapi) std.os.windows.BOOL;
            };
            var counter: i64 = undefined;
            var freq: i64 = undefined;
            _ = k32.QueryPerformanceCounter(&counter);
            _ = k32.QueryPerformanceFrequency(&freq);
            // Use i128 to avoid overflow on the multiplication; QPC counter * 1e9
            // exceeds i64 within ~30 minutes of uptime on a typical 10MHz QPF.
            return @intCast(@divTrunc(@as(i128, counter) * 1_000_000_000, @as(i128, freq)));
        }
        if (builtin.os.tag == .linux) {
            var ts: std.os.linux.timespec = undefined;
            _ = std.os.linux.clock_gettime(.MONOTONIC, &ts);
            return @as(u64, @intCast(ts.sec)) * 1_000_000_000 + @as(u64, @intCast(ts.nsec));
        }
        var ts: std.c.timespec = undefined;
        _ = std.c.clock_gettime(.MONOTONIC, &ts);
        return @as(u64, @intCast(ts.sec)) * 1_000_000_000 + @as(u64, @intCast(ts.nsec));
    }
};

/// Whether the source is a standalone expression or a full module.
pub const SourceKind = enum {
    expr,
    module,
};

/// A named module with its source text, used to supply additional imports.
pub const ModuleSource = struct {
    name: []const u8,
    source: []const u8,
};

const AvailableImport = struct {
    name: []const u8,
    env: *const ModuleEnv,
    statement_idx: ?CIR.Statement.Idx,
};

/// Statement index of an imported type module's main type declaration, mirroring
/// the package driver's `computeSiblingStatementIdx`. Qualified member lookups
/// (`Mod.member(...)`) into a type module resolve through the type declaration's
/// exposed node; regular modules store members under plain names and need no
/// statement index. Without this, the canonicalizer falls back to the unqualified
/// lookup path and a type module's exposed functions cannot be called by import
/// qualification.
fn importStatementIdx(env: *const ModuleEnv, module_name: []const u8) ?CIR.Statement.Idx {
    switch (env.module_kind) {
        .type_module => {},
        .default_app, .app, .package, .platform, .hosted, .module, .malformed => return null,
    }
    const type_ident = env.common.findIdent(module_name) orelse return null;
    const type_node_idx = env.getExposedTypeNodeIndexById(type_ident) orelse return null;
    return @fromBackingInt(@intCast(type_node_idx));
}

const ModuleValidation = enum {
    roc_check,
    checked_artifact,
};

/// Compiler stage outputs (parse, canonicalize, typecheck) for a single module.
pub const CheckedModule = struct {
    module_env: *ModuleEnv,
    parse_ast: *parse.AST,
    can: *Can,
    checker: *Check,
    imported_envs: []*const ModuleEnv,
    auto_imported_types: *std.AutoHashMap(base.Ident.Idx, Can.AutoImportedType),
    owned_source: ?[]u8 = null,
    published_owns_module_env: bool = false,
    parse_ns: u64 = 0,
    canonicalize_ns: u64 = 0,
    typecheck_ns: u64 = 0,
};

/// Groups a checked module with its builtin and extra modules for problem reporting.
pub const ProblemResources = struct {
    main: CheckedModule,
    /// Locally-loaded Builtin; null when the caller supplied a pre-published
    /// Builtin via `parseAndCheckProgramForProblemsWithBuiltin` and retains
    /// ownership of the borrowed env.
    builtin_module: ?builtin_static.BuiltinModuleView,
    extra_modules: []CheckedModule,

    pub fn deinit(self: *ProblemResources, allocator: Allocator) void {
        cleanupCheckedModule(allocator, self.main);
        for (self.extra_modules) |module| cleanupCheckedModule(allocator, module);
        allocator.free(self.extra_modules);
        if (self.builtin_module) |*lm| lm.deinit();
    }
};

/// Reference to a pre-published Builtin module artifact. When passed into
/// `parseAndCanonicalize…WithBuiltin` / `compileInspected…WithBuiltin`, the
/// callee will not re-publish the Builtin and will not deinit `artifact`—
/// the caller retains ownership.
pub const PrePublishedBuiltin = struct {
    env: *const ModuleEnv,
    indices: CIR.BuiltinIndices,
    artifact: *check.CheckedArtifact.CheckedModuleArtifact,
};

/// Fully parsed, canonicalized, and type-checked module ready for LIR lowering.
pub const ParsedResources = struct {
    module_env: *ModuleEnv,
    parse_ast: *parse.AST,
    can: *Can,
    checker: *Check,
    checked_artifact: check.CheckedArtifact.CheckedModuleArtifact,
    import_artifacts: []check.CheckedArtifact.CheckedModuleArtifact,
    /// Locally-loaded Builtin; null when a pre-published Builtin was supplied
    /// and ownership stays with the caller.
    builtin_module: ?builtin_static.BuiltinModuleView,
    /// Borrowed Builtin artifact when the caller pre-published it. Used during
    /// lowering to build import views; never deinit'd here.
    borrowed_builtin_artifact: ?*check.CheckedArtifact.CheckedModuleArtifact = null,
    builtin_indices: CIR.BuiltinIndices,
    imported_envs: []*const ModuleEnv,
    auto_imported_types: *std.AutoHashMap(base.Ident.Idx, Can.AutoImportedType),
    extra_modules: []CheckedModule,
    parse_ns: u64 = 0,
    canonicalize_ns: u64 = 0,
    typecheck_ns: u64 = 0,

    pub fn deinit(self: *ParsedResources, allocator: Allocator) void {
        for (self.extra_modules) |module| cleanupCheckedModule(allocator, module);
        allocator.free(self.extra_modules);
        self.checker.deinit();
        self.can.deinit();
        self.parse_ast.deinit();
        self.checked_artifact.deinit(allocator);
        for (self.import_artifacts) |*artifact| artifact.deinit(allocator);
        allocator.free(self.import_artifacts);
        allocator.free(self.imported_envs);
        self.auto_imported_types.deinit();
        allocator.destroy(self.auto_imported_types);
        allocator.destroy(self.checker);
        allocator.destroy(self.can);
    }
};

// Per-test shared-memory reservation. Eval tests are small—most need a few
// MB at most. The huge values that follow are mostly to ensure the runtime
// image can grow if a test happens to construct large data; they are
// reservations, not commitments. On Windows the reservation cost matters for
// throughput because every parallel worker reserves its own region: keeping
// it modest (1 GB) lets MapViewOfFile complete quickly and lets us scale to
// many workers without tripping system address-space accounting. The full
// SIMD differential module needs more than 256 MB of LIR image space, so 1 GB
// is also the smallest power-of-two reservation that covers the exhaustive
// compiler test corpus with useful headroom.
//
// If the OS rejects the preferred reservation (e.g. aarch64 Linux with
// CONFIG_ARM64_VA_BITS=39—default on 64-bit Raspberry Pi OS—caps user
// VA at ~256 GiB), the allocator halves down to `EVAL_SHARED_MEMORY_MIN_SIZE`.
const EVAL_SHARED_MEMORY_SIZE: usize = if (builtin.target.os.tag == .freestanding)
    8 * 1024 * 1024
else if (build_options.has_shared_memory_size)
    configuredSharedMemorySize()
else if (@sizeOf(usize) < 8)
    256 * 1024 * 1024
else if (builtin.os.tag == .macos)
    8 * 1024 * 1024 * 1024
else if (builtin.os.tag == .windows)
    1024 * 1024 * 1024
else
    2 * 1024 * 1024 * 1024 * 1024;

// Floor for the retry loop. Eval tests place only finalized LIR into this
// image, but the exhaustive SIMD module needs more than 256 MB, so every
// 64-bit target retains the same tested 1 GB minimum as Windows. The
// allocator clamps this down to `EVAL_SHARED_MEMORY_SIZE` for 32-bit and
// freestanding targets whose preferred reservation is smaller.
const EVAL_SHARED_MEMORY_MIN_SIZE: usize = 1024 * 1024 * 1024;

fn configuredSharedMemorySize() usize {
    return comptime std.math.cast(usize, build_options.shared_memory_size) orelse
        @compileError("-Dshared-memory-size does not fit in usize for this target");
}

/// LIR image stored in shared memory, ready for an eval backend to execute.
pub const LirImageProgram = struct {
    shm: SharedMemoryAllocator,
    image_header: *LirImage.Header,
    view: LirImage.ProgramView,

    /// First explicit LIR root for eval helpers. The root set was selected by
    /// checked-artifact publication and lowering; runtime evaluators must not
    /// rediscover roots from compiler data.
    pub fn mainProc(self: *const LirImageProgram) LirProcSpecId {
        if (self.view.root_procs.len == 0) {
            base.invariant("eval LIR image invariant violated: no root procedures", .{});
        }
        return self.view.root_procs[0];
    }

    pub fn deinit(self: *LirImageProgram, allocator: Allocator) void {
        self.view.deinit();
        self.shm.deinit(allocator);
    }
};

/// Type alias for LirImageProgram.
pub const LoweredProgram = LirImageProgram;

/// Describes a single boolean-returning proc used as a test root.
pub const BoolRoot = struct {
    symbol_name: [:0]const u8,
    proc: LirProcSpecId,
    arg_layouts: []const LayoutIdx,
    ret_layout: LayoutIdx,
};

/// Frozen value exports and slot count required by an inspected runtime.
pub const RuntimeStaticData = struct {
    exports: []const backend.StaticDataExport = &.{},
    value_count: usize = 0,
};

/// A group of bool-returning test roots that share one lowered LIR module.
pub const BoolRootModule = struct {
    store: *const lir.LirStore,
    layouts: *const LayoutStore,
    /// Bytes the program's erased callables reserve before their captures
    /// (`LirProgram.Result.erased_capture_prefix`).
    erased_capture_prefix: u32,
    roots: []const BoolRoot,
    expect_site_count: usize = 0,
    static_data: RuntimeStaticData = .{},
};

/// Options for compiling native test procedures with the shared executor.
pub const DevTestOptions = struct {
    executor: ?base.post_check_task_executor.Executor = null,
    /// Enable the optimizing `MachIR` native codegen pipeline (`--opt=native`).
    optimize_native: bool = false,
};

/// Timings for JIT-compiling and running boolean test roots with the dev backend.
pub const DevBoolRootTimingSnapshot = struct {
    lir_statements: u64 = 0,
    emitted_procedures: u64 = 0,
    emitted_entrypoints: u64 = 0,
    emitted_code_bytes: u64 = 0,
    static_strings_ns: u64 = 0,
    codegen_setup_ns: u64 = 0,
    procedure_codegen_ns: u64 = 0,
    entrypoint_codegen_ns: u64 = 0,
    executable_memory_ns: u64 = 0,
    root_execution_ns: u64 = 0,
    procedures_emitted: u64 = 0,
    mach_ir_procedures: u64 = 0,
    root_codegen_count: u64 = 0,
    root_execution_count: u64 = 0,
};

/// Mutable timing collector for one dev-backend boolean-root evaluation batch.
pub const DevBoolRootTiming = struct {
    std_io: std.Io,
    snapshot_value: DevBoolRootTimingSnapshot = .{},

    const Phase = enum {
        static_strings,
        codegen_setup,
        procedure_codegen,
        entrypoint_codegen,
        executable_memory,
        root_execution,
    };

    pub fn init(std_io: std.Io) DevBoolRootTiming {
        return .{ .std_io = std_io };
    }

    pub fn snapshot(self: *const DevBoolRootTiming) DevBoolRootTimingSnapshot {
        return self.snapshot_value;
    }

    fn start(self: *const DevBoolRootTiming) i96 {
        return std.Io.Timestamp.now(self.std_io, .awake).nanoseconds;
    }

    fn finish(self: *DevBoolRootTiming, started_ns: i96, phase: Phase) void {
        const finished_ns = std.Io.Timestamp.now(self.std_io, .awake).nanoseconds;
        const elapsed_ns: u64 = @intCast(@max(0, finished_ns - started_ns));
        switch (phase) {
            .static_strings => self.snapshot_value.static_strings_ns += elapsed_ns,
            .codegen_setup => self.snapshot_value.codegen_setup_ns += elapsed_ns,
            .procedure_codegen => self.snapshot_value.procedure_codegen_ns += elapsed_ns,
            .entrypoint_codegen => self.snapshot_value.entrypoint_codegen_ns += elapsed_ns,
            .executable_memory => self.snapshot_value.executable_memory_ns += elapsed_ns,
            .root_execution => self.snapshot_value.root_execution_ns += elapsed_ns,
        }
    }
};

/// Per-call state passed to optimized test entrypoints.
/// A host event observed while evaluating a bool-returning test root.
pub const BoolRootEvent = union(enum) {
    dbg: []const u8,
    expect_failed: []const u8,
    crashed: []const u8,
};

/// Outcome of evaluating a bool-returning test root: passed (bool), crashed
/// (message), failed because a `?` operator evaluated an Err inside the
/// expect (message plus the source region of the `?` expression), or stopped
/// at code checking rejected, whose problem checking already reported.
pub const BoolRootEvalOutcome = union(enum) {
    passed: bool,
    crashed: []const u8,
    expect_err: ExpectErrFailure,
    checked_error,
};

/// Complete result for one bool-returning test root. `events` is a structured,
/// pre-render transcript captured from the root-local RocOps environment.
pub const BoolRootEvalResult = struct {
    outcome: BoolRootEvalOutcome,
    events: []BoolRootEvent,
    /// Sparse source-site observations owned by this invocation.
    expect_observations: []ExpectObservation = &.{},
};

/// The uncombined counts contributed by one root to an inline expect site.
pub const ExpectObservation = struct {
    site: u32,
    counts: ExpectCounts,
};

/// Aggregate executions of one dense LIR expect site.
pub const ExpectCounts = struct {
    passed: u64 = 0,
    failed: u64 = 0,
};

/// Results and lock-free merged expect observations for one execution batch.
pub const BoolRootEvalBatch = struct {
    results: []BoolRootEvalResult,
    expect_counts: []ExpectCounts,

    pub fn deinit(self: *BoolRootEvalBatch, allocator: Allocator) void {
        deinitBoolRootEvalResults(allocator, self.results);
        allocator.free(self.expect_counts);
        self.* = undefined;
    }
};

/// Callback invoked when a bool-root worker has produced its final result.
pub const BoolRootCompletionCallback = struct {
    context: *anyopaque,
    complete: *const fn (*anyopaque, usize, *const BoolRootEvalResult) void,
};

/// Borrowed host event payload forwarded from a bool-root worker.
pub const BoolRootEventView = RuntimeHostEnv.HostEventView;

/// Callback invoked when a bool-root worker records a host transcript event.
pub const BoolRootEventCallback = struct {
    context: *anyopaque,
    notify: *const fn (*anyopaque, usize, BoolRootEventView) void,
};

const RuntimeHostEventForwarder = struct {
    callback: BoolRootEventCallback,
    call_index: usize,
};

fn forwardRuntimeHostEvent(context: *anyopaque, event: RuntimeHostEnv.HostEventView) void {
    const forwarder: *RuntimeHostEventForwarder = @ptrCast(@alignCast(context));
    forwarder.callback.notify(forwarder.callback.context, forwarder.call_index, event);
}

/// Failure detail for a `?` operator that evaluated an Err inside a
/// top-level expect: the runtime-built message and the byte offsets of the
/// `?` expression in the failing module's source.
pub const ExpectErrFailure = struct {
    message: []const u8,
    region_start: u32,
    region_end: u32,
};

/// LLVM optimization level for test compilation.
pub const LlvmTestOpt = enum {
    size,
    speed,
};

fn deinitBoolRootEvent(allocator: Allocator, event: BoolRootEvent) void {
    switch (event) {
        inline .dbg, .expect_failed, .crashed => |message| allocator.free(message),
    }
}

fn deinitBoolRootEvents(allocator: Allocator, events: []BoolRootEvent) void {
    for (events) |event| deinitBoolRootEvent(allocator, event);
    if (events.len > 0) allocator.free(events);
}

fn deinitBoolRootEvalOutcome(allocator: Allocator, outcome: BoolRootEvalOutcome) void {
    switch (outcome) {
        .passed, .checked_error => {},
        .crashed => |message| allocator.free(message),
        .expect_err => |failure| allocator.free(failure.message),
    }
}

fn deinitBoolRootEvalResult(allocator: Allocator, result: BoolRootEvalResult) void {
    deinitBoolRootEvalOutcome(allocator, result.outcome);
    deinitBoolRootEvents(allocator, result.events);
    allocator.free(result.expect_observations);
}

/// Free all crash messages, transcript events, and the results slice.
pub fn deinitBoolRootEvalResults(allocator: Allocator, results: []BoolRootEvalResult) void {
    for (results) |result| deinitBoolRootEvalResult(allocator, result);
    allocator.free(results);
}

/// Parsed resources plus native and wasm LIR lowerings.
pub const CompiledProgram = struct {
    resources: ParsedResources,
    lowered: LoweredProgram,
    /// Null when the caller asked for no wasm lowering.
    wasm_lowered: ?LoweredProgram,

    pub fn deinit(self: *CompiledProgram, allocator: Allocator) void {
        if (self.wasm_lowered) |*wasm_lowered| wasm_lowered.deinit(allocator);
        self.lowered.deinit(allocator);
        cleanupParseAndCanonical(allocator, self.resources);
    }
};

/// Parsed resources plus a single-target LIR lowering.
pub const CompiledTargetProgram = struct {
    resources: ParsedResources,
    lowered: LoweredProgram,

    pub fn deinit(self: *CompiledTargetProgram, allocator: Allocator) void {
        self.lowered.deinit(allocator);
        cleanupParseAndCanonical(allocator, self.resources);
    }
};

/// How a parsed program selects the roots it checks and publishes.
pub const ProgramRoots = enum {
    /// One runtime eval root over the unwrapped source.
    eval,
    /// One runtime eval root over the inspect-wrapped source.
    inspected,
    /// One compile-time REPL root.
    comptime_repl,
    /// Only the roots the checker selects on its own.
    published_only,

    fn inspectWrap(self: ProgramRoots) bool {
        return switch (self) {
            .inspected => true,
            .eval, .comptime_repl, .published_only => false,
        };
    }
};

/// Whether publishing routes compile-time evaluation problems into the
/// checker's problem store.
pub const ComptimeProblemReporting = enum {
    ignore_comptime_problems,
    report_comptime_problems,
};

/// Options for `parseProgram`.
pub const ParseOptions = struct {
    /// Waits on the published modules' key slots.
    io: std.Io,
    roots: ProgramRoots = .eval,
    /// A Builtin artifact the caller already published and keeps owning.
    pre_published_builtin: ?PrePublishedBuiltin = null,
    problem_reporting: ComptimeProblemReporting = .ignore_comptime_problems,
    /// Inspect the main module before evaluation replaces its pending
    /// constant templates with stored values. Imports are still finalized.
    evaluation_phase: @FieldType(check.CheckedArtifact.PublishInputs, "evaluation_phase") = .immediate,
    /// The strategy whose evaluator completes the compile-time roots of the
    /// program and of every import published with it
    /// (`CompileTimeFinalization.Options.strategy`). The harness's runtime
    /// programs lower under `.lss` unless a caller asks otherwise, so its
    /// publication does too; a caller with no runtime consumer names `.boxy`.
    strategy: base.SpecializationStrategy = .lss,
    /// Receives the compile-time events of the program's own roots.
    event_callback: ?CompileTimeFinalization.EventCallback = null,
    /// Filesystem access for `import "path" as x : Str`/`: List(U8)`
    /// statements; the REPL passes its real `CoreCtx`.
    roc_ctx: ?CoreCtx = null,
};

/// Same as `parseProgram` with published-roots-only selection, reusing a
/// Builtin artifact the caller has already published. `strategy`'s
/// evaluator completes the program's compile-time roots.
pub fn parseAndCanonicalizeProgramPublishedRootsWithBuiltin(
    allocator: Allocator,
    io: std.Io,
    source_kind: SourceKind,
    source: []const u8,
    imports: []const ModuleSource,
    pre_published_builtin: PrePublishedBuiltin,
    roc_ctx: ?CoreCtx,
    strategy: base.SpecializationStrategy,
) Error!ParsedResources {
    return parseProgram(allocator, source_kind, source, imports, .{
        .io = io,
        .roots = .published_only,
        .pre_published_builtin = pre_published_builtin,
        .strategy = strategy,
        .roc_ctx = roc_ctx,
    });
}

/// Parse and type-check a program, returning resources for problem reporting.
/// With `pre_published_builtin`, the returned `ProblemResources` borrows the
/// builtin env (its `builtin_module` is null) and never deinits it.
pub fn parseAndCheckProgramForProblems(
    allocator: Allocator,
    source_kind: SourceKind,
    source: []const u8,
    imports: []const ModuleSource,
    pre_published_builtin: ?PrePublishedBuiltin,
) Error!ProblemResources {
    return checkProgram(allocator, source_kind, source, imports, problemRoots(source_kind), pre_published_builtin, null);
}

/// A problem check gives an expression its runtime eval root.
fn problemRoots(source_kind: SourceKind) ProgramRoots {
    return switch (source_kind) {
        .expr => .eval,
        .module => .published_only,
    };
}

/// Parse and type-check the imports and then the main module, resolving their
/// imports against each other and Builtin.
fn checkProgram(
    allocator: Allocator,
    source_kind: SourceKind,
    source: []const u8,
    imports: []const ModuleSource,
    roots: ProgramRoots,
    pre_published_builtin: ?PrePublishedBuiltin,
    roc_ctx: ?CoreCtx,
) Error!ProblemResources {
    const builtin_indices: CIR.BuiltinIndices = if (pre_published_builtin) |ppb|
        ppb.indices
    else
        compiled_builtins.builtinIndices(CIR);

    var loaded_builtin: ?builtin_static.BuiltinModuleView = if (pre_published_builtin == null)
        try builtin_static.moduleView(
            allocator,
            compiled_builtins.builtin_bin[0..],
            "Builtin",
            compiled_builtins.builtin_source,
        )
    else
        null;
    errdefer if (loaded_builtin) |*lm| lm.deinit();

    const builtin_env: *const ModuleEnv = if (pre_published_builtin) |ppb|
        ppb.env
    else
        loaded_builtin.?.env;

    var extra_modules = std.ArrayList(CheckedModule).empty;
    errdefer {
        for (extra_modules.items) |extra| cleanupCheckedModule(allocator, extra);
        extra_modules.deinit(allocator);
    }

    // Each module sees the modules checked before it, so one list grows as
    // modules are checked.
    var available_imports = try std.ArrayList(AvailableImport).initCapacity(allocator, imports.len);
    defer available_imports.deinit(allocator);
    for (imports) |import_module| {
        const checked = try parseCheckModule(
            allocator,
            import_module.name,
            .module,
            import_module.source,
            false,
            true,
            .checked_artifact,
            &.{},
            builtin_env,
            builtin_indices,
            available_imports.items,
            roc_ctx,
        );
        try extra_modules.append(allocator, checked);
        available_imports.appendAssumeCapacity(availableImport(checked));
    }

    const main_imports = available_imports.items;

    var executable_root_storage: [1]ExecutableRootInput = undefined;
    var executable_roots: []const ExecutableRootInput = &.{};
    switch (roots) {
        .eval, .inspected, .comptime_repl => {
            executable_root_storage[0] = .{
                .name = evalRootName(source_kind, roots.inspectWrap()),
                .evaluation = switch (roots) {
                    .comptime_repl => .compile_time,
                    .eval, .inspected, .published_only => .runtime,
                },
            };
            executable_roots = executable_root_storage[0..];
        },
        .published_only => {},
    }

    const main_checked = try parseCheckModule(
        allocator,
        "Test",
        source_kind,
        source,
        roots.inspectWrap(),
        false,
        .checked_artifact,
        executable_roots,
        builtin_env,
        builtin_indices,
        main_imports,
        roc_ctx,
    );
    errdefer cleanupCheckedModule(allocator, main_checked);

    var all_module_envs = try allocator.alloc(*ModuleEnv, extra_modules.items.len + 2);
    defer allocator.free(all_module_envs);
    all_module_envs[0] = main_checked.module_env;
    all_module_envs[1] = @constCast(builtin_env);
    for (extra_modules.items, 0..) |extra, i| {
        all_module_envs[i + 2] = extra.module_env;
    }
    resolveImportsByModuleIndex(all_module_envs);

    return .{
        .main = main_checked,
        .builtin_module = loaded_builtin,
        .extra_modules = try extra_modules.toOwnedSlice(allocator),
    };
}

fn availableImport(module: CheckedModule) AvailableImport {
    return .{
        .name = module.module_env.module_name,
        .env = module.module_env,
        .statement_idx = importStatementIdx(module.module_env, module.module_env.module_name),
    };
}

/// Lowering options the allocation-counting eval tests compile with.
pub const allocation_test_lower_options: LowerToLirOptions = .{
    .inline_mode = .wrappers,
    .tag_reachability = true,
    .prove_ranges = true,
};

/// Parse, canonicalize, type-check, and lower to native and wasm LIR. The
/// program is published under the strategy it is lowered under.
pub fn compileProgram(
    allocator: Allocator,
    io: std.Io,
    source_kind: SourceKind,
    source: []const u8,
    imports: []const ModuleSource,
    options: LowerToLirOptions,
) Error!CompiledProgram {
    var resources = try parseProgram(allocator, source_kind, source, imports, .{ .io = io, .strategy = options.specialization_strategy });
    errdefer cleanupParseAndCanonical(allocator, resources);

    const lowered = try lowerParsedProgramToLirWithOptions(allocator, io, &resources, .native, options);
    errdefer {
        var owned = lowered;
        owned.deinit(allocator);
    }

    const wasm_lowered = try lowerParsedProgramToLirWithOptions(allocator, io, &resources, .u32, options);
    errdefer {
        var owned = wasm_lowered;
        owned.deinit(allocator);
    }

    return .{
        .resources = resources,
        .lowered = lowered,
        .wasm_lowered = wasm_lowered,
    };
}

/// Compile one explicit evaluation root, reusing a pre-published Builtin
/// artifact owned by the caller instead of loading it from the embedded
/// builtin blob on every call.
pub fn compileProgramForTargetWithBuiltin(
    allocator: Allocator,
    io: std.Io,
    source_kind: SourceKind,
    source: []const u8,
    imports: []const ModuleSource,
    target_usize: base.target.TargetUsize,
    pre_published_builtin: PrePublishedBuiltin,
) Error!CompiledTargetProgram {
    return compileForTarget(allocator, io, source_kind, source, imports, target_usize, .{
        .io = io,
        .pre_published_builtin = pre_published_builtin,
    });
}

/// Compile one explicit evaluation root for `target_usize`. The program is
/// published and lowered under `parse_options.strategy`, so every value its
/// runtime program restores is stored in that strategy's representation.
pub fn compileForTarget(
    allocator: Allocator,
    io: std.Io,
    source_kind: SourceKind,
    source: []const u8,
    imports: []const ModuleSource,
    target_usize: base.target.TargetUsize,
    parse_options: ParseOptions,
) Error!CompiledTargetProgram {
    var resources = try parseProgram(allocator, source_kind, source, imports, parse_options);
    errdefer cleanupParseAndCanonical(allocator, resources);

    // If checking rejected the explicit evaluation root, publication leaves
    // it out of the runtime root table; diagnose the checked program before
    // post-check lowering rather than invoking a pipeline that requires at
    // least one explicit root.
    if (try parsedResourcesHaveErrorDiagnostics(allocator, &resources)) {
        return error.TypeCheckError;
    }

    const lowered = try lowerParsedProgramToLirWithOptions(allocator, io, &resources, target_usize, .{
        .specialization_strategy = parse_options.strategy,
    });
    errdefer {
        var owned = lowered;
        owned.deinit(allocator);
    }

    return .{
        .resources = resources,
        .lowered = lowered,
    };
}

/// Whether a compile also lowers the program for the 32-bit wasm target.
pub const WasmLowering = enum { lower, skip };

/// Options for `compileInspectedProgramWithOptions`.
pub const InspectedCompileOptions = struct {
    /// A Builtin artifact the caller already published and keeps owning.
    pre_published_builtin: ?PrePublishedBuiltin = null,
    /// Filesystem access for file imports; the REPL passes its real `CoreCtx`.
    roc_ctx: ?CoreCtx = null,
    /// The strategy the program is published and lowered under.
    specialization_strategy: base.SpecializationStrategy = .lss,
    wasm: WasmLowering = .lower,
    /// Whether to run scoped-arena lowering (`lir/arena_lower.zig`) on the lowered LIR.
    enable_scoped_arenas: bool = false,
    /// Whether to run value-range analysis (`lir/range_prove.zig`).
    prove_ranges: bool = false,
    /// Post-check LIR inlining mode (`.wrappers_and_small` matches `--opt=native`).
    inline_mode: lir.CheckedPipeline.InlineMode = .none,
    /// Whether to run loop interchange (`lir/loop_interchange.zig`).
    enable_loop_interchange: bool = false,
    /// Whether to run 128-bit SIMD loop vectorization (`lir/loop_vectorize.zig`).
    enable_loop_vectorize: bool = false,
    /// Whether to run `SinkPure` before ARC (matches `--opt=native`/`--opt=speed`).
    sink_pure: bool = false,
    /// Enable the remaining `--opt=native` LIR flags (`tag_reachability`, `thread_confined_rc`,
    /// `immortal_string_literals`, `spec_constr_clone_inlining = .all_calls`, `inline_expects = .omit`).
    native_opt_flags: bool = false,
};

/// Compile a program with inspect wrapping so the main proc returns a Str.
pub fn compileInspectedProgram(
    allocator: Allocator,
    io: std.Io,
    source_kind: SourceKind,
    source: []const u8,
    imports: []const ModuleSource,
) Error!CompiledProgram {
    return compileInspectedProgramWithOptions(allocator, io, source_kind, source, imports, .{});
}

/// Same as `compileInspectedProgram` but reuses a pre-published Builtin
/// artifact owned by the caller. `roc_ctx` supplies filesystem access for file
/// imports (the REPL passes its real `CoreCtx`); pass `null` otherwise.
pub fn compileInspectedProgramWithBuiltin(
    allocator: Allocator,
    io: std.Io,
    source_kind: SourceKind,
    source: []const u8,
    imports: []const ModuleSource,
    pre_published_builtin: ?PrePublishedBuiltin,
    roc_ctx: ?CoreCtx,
) Error!CompiledProgram {
    return compileInspectedProgramWithOptions(allocator, io, source_kind, source, imports, .{
        .pre_published_builtin = pre_published_builtin,
        .roc_ctx = roc_ctx,
    });
}

/// Compile a program with inspect wrapping and lower it for native and,
/// unless `options.wasm` skips it, wasm evaluation.
pub fn compileInspectedProgramWithOptions(
    allocator: Allocator,
    io: std.Io,
    source_kind: SourceKind,
    source: []const u8,
    imports: []const ModuleSource,
    options: InspectedCompileOptions,
) Error!CompiledProgram {
    const resources = try parseProgram(allocator, source_kind, source, imports, .{
        .io = io,
        .roots = .inspected,
        .pre_published_builtin = options.pre_published_builtin,
        .strategy = options.specialization_strategy,
        .roc_ctx = options.roc_ctx,
    });
    return lowerInspected(
        allocator,
        io,
        resources,
        options.specialization_strategy,
        options.wasm,
        options.enable_scoped_arenas,
        options.prove_ranges,
        options.inline_mode,
        options.enable_loop_interchange,
        options.enable_loop_vectorize,
        options.sink_pure,
        options.native_opt_flags,
    );
}

/// Parse, check, and publish an inspect-wrapped program without lowering it.
pub fn parseAndCanonicalizeInspectedProgram(
    allocator: Allocator,
    io: std.Io,
    source_kind: SourceKind,
    source: []const u8,
    imports: []const ModuleSource,
) Error!ParsedResources {
    return parseProgram(allocator, source_kind, source, imports, .{ .io = io, .roots = .inspected });
}

/// Same as `parseAndCanonicalizeInspectedProgram` but reuses a pre-published
/// Builtin artifact owned by the caller.
pub fn parseAndCanonicalizeInspectedProgramWithBuiltin(
    allocator: Allocator,
    io: std.Io,
    source_kind: SourceKind,
    source: []const u8,
    imports: []const ModuleSource,
    pre_published_builtin: ?PrePublishedBuiltin,
    roc_ctx: ?CoreCtx,
) Error!ParsedResources {
    return parseProgram(allocator, source_kind, source, imports, .{
        .io = io,
        .roots = .inspected,
        .pre_published_builtin = pre_published_builtin,
        .roc_ctx = roc_ctx,
    });
}

/// Lower already-published inspect-wrapped resources for native and wasm
/// evaluation under `.lss`, the strategy `parseAndCanonicalizeInspectedProgram`
/// publishes them under. This function takes ownership of `resources`,
/// including when lowering returns an error.
pub fn lowerInspectedProgram(
    allocator: Allocator,
    io: std.Io,
    resources: ParsedResources,
) Error!CompiledProgram {
    return lowerInspected(allocator, io, resources, .lss, .lower, false, false, .none, false, false, false, false);
}

fn lowerInspected(
    allocator: Allocator,
    io: std.Io,
    resources: ParsedResources,
    specialization_strategy: base.SpecializationStrategy,
    wasm: WasmLowering,
    enable_scoped_arenas: bool,
    prove_ranges: bool,
    inline_mode: lir.CheckedPipeline.InlineMode,
    enable_loop_interchange: bool,
    enable_loop_vectorize: bool,
    sink_pure: bool,
    native_opt_flags: bool,
) Error!CompiledProgram {
    var owned_resources = resources;
    errdefer cleanupParseAndCanonical(allocator, owned_resources);

    const lowered = try lowerParsedProgramToLirWithOptions(allocator, io, &owned_resources, .native, .{
        .specialization_strategy = specialization_strategy,
        .enable_scoped_arenas = enable_scoped_arenas,
        .prove_ranges = prove_ranges,
        .inline_mode = inline_mode,
        .enable_loop_interchange = enable_loop_interchange,
        .enable_loop_vectorize = enable_loop_vectorize,
        .sink_pure = sink_pure,
        .native_opt_flags = native_opt_flags,
    });
    errdefer {
        var owned = lowered;
        owned.deinit(allocator);
    }

    const wasm_lowered: ?LoweredProgram = switch (wasm) {
        .lower => try lowerParsedProgramToLirWithOptions(allocator, io, &owned_resources, .u32, .{
            .specialization_strategy = specialization_strategy,
            .enable_scoped_arenas = enable_scoped_arenas,
            .prove_ranges = prove_ranges,
            .inline_mode = inline_mode,
            .enable_loop_interchange = enable_loop_interchange,
            .enable_loop_vectorize = enable_loop_vectorize,
            .sink_pure = sink_pure,
            .native_opt_flags = native_opt_flags,
        }),
        .skip => null,
    };
    errdefer if (wasm_lowered) |lowered_wasm| {
        var owned = lowered_wasm;
        owned.deinit(allocator);
    };

    return .{
        .resources = owned_resources,
        .lowered = lowered,
        .wasm_lowered = wasm_lowered,
    };
}

/// Compile an inspect-wrapped program for a specific target pointer size.
pub fn compileInspectedProgramForTarget(
    allocator: Allocator,
    io: std.Io,
    source_kind: SourceKind,
    source: []const u8,
    imports: []const ModuleSource,
    target_usize: base.target.TargetUsize,
) Error!CompiledTargetProgram {
    return compileInspectedProgramForTargetWithBuiltin(allocator, io, source_kind, source, imports, target_usize, null, null, .lss);
}

/// Same as `compileInspectedProgramForTarget` but reuses a pre-published
/// Builtin artifact owned by the caller. `roc_ctx` supplies filesystem access
/// for file imports (the REPL passes its real `CoreCtx`); pass `null` otherwise.
pub fn compileInspectedProgramForTargetWithBuiltin(
    allocator: Allocator,
    io: std.Io,
    source_kind: SourceKind,
    source: []const u8,
    imports: []const ModuleSource,
    target_usize: base.target.TargetUsize,
    pre_published_builtin: ?PrePublishedBuiltin,
    roc_ctx: ?CoreCtx,
    specialization_strategy: base.SpecializationStrategy,
) Error!CompiledTargetProgram {
    return compileForTarget(allocator, io, source_kind, source, imports, target_usize, .{
        .io = io,
        .roots = .inspected,
        .pre_published_builtin = pre_published_builtin,
        .strategy = specialization_strategy,
        .roc_ctx = roc_ctx,
    });
}

/// Free all resources held by a ParsedResources value.
pub fn cleanupParseAndCanonical(allocator: Allocator, resources: ParsedResources) void {
    var owned = resources;
    owned.deinit(allocator);
}

/// Whether publishing a program for compile-time evaluation reported problems.
pub const ComptimePublishOutcome = enum { no_problems, comptime_problems };

/// Publish a program with compile-time evaluation problems routed into the
/// checker's problem store, reporting whether any were found. The runtime eval
/// pipeline intentionally publishes without a problem store so that crashes
/// reachable from compile-time roots still compile and crash at runtime; this
/// entry point exists for tests that assert on the compile-time diagnostics
/// instead.
pub fn publishProgramForComptimeProblems(
    allocator: Allocator,
    io: std.Io,
    source_kind: SourceKind,
    source: []const u8,
    imports: []const ModuleSource,
    pre_published_builtin: ?PrePublishedBuiltin,
) Error!ComptimePublishOutcome {
    const resources = try parseProgram(allocator, source_kind, source, imports, .{
        .io = io,
        .roots = .published_only,
        .pre_published_builtin = pre_published_builtin,
        .problem_reporting = .report_comptime_problems,
    });
    defer cleanupParseAndCanonical(allocator, resources);

    if (resources.checker.problems.problems.items.len != 0) {
        return .comptime_problems;
    }
    for (resources.extra_modules) |module| {
        if (module.checker.problems.problems.items.len != 0) {
            return .comptime_problems;
        }
    }
    return .no_problems;
}

/// The top-level expects of one program: each expect's source region, in
/// source order, and the dev backend's result for it at the same index.
pub const TopLevelExpectRun = struct {
    regions: []base.Region,
    batch: BoolRootEvalBatch,

    pub fn deinit(self: *TopLevelExpectRun, allocator: Allocator) void {
        allocator.free(self.regions);
        self.batch.deinit(allocator);
        self.* = undefined;
    }
};

/// Lower a program's top-level expects as test roots and evaluate them with
/// `devEvalBoolRootModule`, the evaluator `roc test` uses by default. Like
/// `roc test`, the roots carry test-plan metadata, so inline expects they
/// reach are observed and counted in `batch.expect_counts`.
pub fn devEvalTopLevelExpects(
    allocator: Allocator,
    io: std.Io,
    source: []const u8,
    imports: []const ModuleSource,
    pre_published_builtin: ?PrePublishedBuiltin,
) Error!TopLevelExpectRun {
    const resources = try parseProgram(allocator, .module, source, imports, .{
        .io = io,
        .roots = .published_only,
        .pre_published_builtin = pre_published_builtin,
    });
    defer cleanupParseAndCanonical(allocator, resources);

    var requests = std.ArrayList(check.CheckedArtifact.RootRequest).empty;
    defer requests.deinit(allocator);
    var test_plan = std.ArrayList(lir.CheckedPipeline.RootTestPlanMetadata).empty;
    defer test_plan.deinit(allocator);
    for (resources.checked_artifact.root_requests.requests.items()) |request| {
        if (request.kind != .test_expect) continue;
        const index: u32 = @intCast(requests.items.len);
        try requests.append(allocator, request);
        try test_plan.append(allocator, .{
            .request_index = index,
            .root_order = request.order,
            .result_index = index,
            .module_index = 0,
            .root_index = index,
        });
    }

    const import_views = try parsedImportViews(allocator, &resources);
    defer allocator.free(import_views);
    const modules: lir.CheckedPipeline.CheckedModuleSet = .{
        .root = check.CheckedArtifact.loweringView(&resources.checked_artifact),
        .imports = import_views,
    };
    var lowered = try lir.CheckedPipeline.lowerCheckedModulesToLir(
        allocator,
        modules,
        .{ .requests = requests.items, .test_plan_metadata = test_plan.items },
        lowerToLirTarget(base.target.TargetUsize.native, .{}),
    );
    defer lowered.deinit();
    const static_data = try @import("static_data").buildStaticDataForWidth(allocator, .{
        .root = modules.root,
        .imports = modules.imports,
    }, &lowered, lowered.target_usize, .{});
    if (lowered.frozen_static_data) |*previous| previous.deinit();
    lowered.frozen_static_data = .{ .allocator = allocator, .exports = static_data };

    const root_procs = lowered.lir_result.root_procs.items;
    const root_metadata = lowered.lir_result.root_metadata.items;
    std.debug.assert(root_procs.len == requests.items.len and root_metadata.len == requests.items.len);

    const roots = try allocator.alloc(BoolRoot, root_procs.len);
    var roots_len: usize = 0;
    defer {
        for (roots[0..roots_len]) |root| {
            allocator.free(root.symbol_name);
            allocator.free(root.arg_layouts);
        }
        allocator.free(roots);
    }
    const regions = try allocator.alloc(base.Region, root_procs.len);
    errdefer allocator.free(regions);
    for (root_procs, root_metadata, requests.items, 0..) |root_proc, metadata, request, index| {
        std.debug.assert(metadata.kind == .test_expect and metadata.order == request.order);
        regions[index] = switch (request.source) {
            .statement => |statement| resources.module_env.store.getStatementRegion(statement),
            .def, .expr, .required_binding, .hoisted, .literal, .literal_argument => {
                base.invariant("eval helper invariant violated: test root was not published from an expect statement", .{});
            },
        };
        const arg_layouts = try InspectedRun.mainProcArgLayouts(allocator, &lowered.lir_result.store, root_proc);
        errdefer allocator.free(arg_layouts);
        const symbol_name = try std.fmt.allocPrintSentinel(allocator, "roc_test_expect_{d}", .{index}, 0);
        roots[index] = .{
            .symbol_name = symbol_name,
            .proc = root_proc,
            .arg_layouts = arg_layouts,
            .ret_layout = lowered.lir_result.store.getProcSpecImmediate(root_proc).ret_layout,
        };
        roots_len += 1;
    }

    const batch = try devEvalBoolRootModule(allocator, .{
        .store = &lowered.lir_result.store,
        .layouts = &lowered.lir_result.layouts,
        .erased_capture_prefix = lowered.lir_result.erased_capture_prefix,
        .roots = roots,
        .expect_site_count = lowered.lir_result.expect_sites.items.len,
        .static_data = .{
            .exports = lowered.frozen_static_data.?.exports,
            .value_count = lowered.lir_result.static_data_values.items.len,
        },
    }, null, 1);
    return .{ .regions = regions, .batch = batch };
}

/// Publish a program for an interactive compile-time evaluation while retaining
/// the exact checked resources that own both its diagnostics and finalized
/// `ConstStore` values. Unlike the runtime inspected-program helpers, this does
/// not publish or lower an executable root. `strategy`'s evaluator completes
/// the program's compile-time roots, the interactive root among them.
pub fn publishProgramKeepingReportedComptimeProblemsWithBuiltinAndContext(
    allocator: Allocator,
    io: std.Io,
    source_kind: SourceKind,
    source: []const u8,
    imports: []const ModuleSource,
    pre_published_builtin: PrePublishedBuiltin,
    roc_ctx: ?CoreCtx,
    strategy: base.SpecializationStrategy,
    event_callback: ?CompileTimeFinalization.EventCallback,
) Error!ParsedResources {
    return parseProgram(allocator, source_kind, source, imports, .{
        .io = io,
        .roots = .comptime_repl,
        .pre_published_builtin = pre_published_builtin,
        .problem_reporting = .report_comptime_problems,
        .strategy = strategy,
        .event_callback = event_callback,
        .roc_ctx = roc_ctx,
    });
}

/// Return the finalized string value of the explicitly published compile-time
/// REPL root. The returned bytes borrow from `resources`.
pub fn finalizedComptimeReplStr(resources: *const ParsedResources) Error![]const u8 {
    for (resources.checked_artifact.compile_time_roots.roots.items()) |root| {
        if (root.kind != .repl_expr) continue;

        var node = switch (root.payload) {
            .const_node => |const_node| const_node,
            .pending, .unevaluated, .fn_value, .discarded, .expect, .runtime => return error.Internal,
        };
        while (true) {
            switch (resources.checked_artifact.const_store.get(node)) {
                // The root is the inspected `Str`, whose image is its descriptor.
                .image => |image| return resources.checked_artifact.const_store.image(image).strAt(0),
                .nominal => |nominal| node = nominal.backing,
                .boxy_fn,
                .pending,
                .list,
                .box,
                .tuple,
                .record,
                .crash,
                .checked_error,
                .tag,
                .fn_value,
                => return error.Internal,
            }
        }
    }

    return error.EntrypointNotFound;
}

const ExecutableRootInput = struct {
    name: []const u8,
    evaluation: enum { runtime, compile_time },
};

/// Parse, canonicalize, type-check, and publish a program and its imports.
pub fn parseProgram(
    allocator: Allocator,
    source_kind: SourceKind,
    source: []const u8,
    imports: []const ModuleSource,
    options: ParseOptions,
) Error!ParsedResources {
    const pre_published_builtin = options.pre_published_builtin;
    var checked = try checkProgram(allocator, source_kind, source, imports, options.roots, pre_published_builtin, options.roc_ctx);
    // Tracks whether the loaded Builtin view's env-wrapper ownership has
    // transferred to an import artifact (`publishImportArtifacts`). Once
    // transferred, the errdefer must not deinit the view.
    var builtin_module_owned_by_artifact = false;
    errdefer {
        if (builtin_module_owned_by_artifact) checked.builtin_module = null;
        checked.deinit(allocator);
    }
    const main_checked = &checked.main;
    const builtin_indices: CIR.BuiltinIndices = if (pre_published_builtin) |ppb|
        ppb.indices
    else
        compiled_builtins.builtinIndices(CIR);
    const builtin_env: *const ModuleEnv = if (pre_published_builtin) |ppb|
        ppb.env
    else
        checked.builtin_module.?.env;

    var source_modules = try allocator.alloc(check.TypedCIR.Modules.SourceModule, checked.extra_modules.len + 2);
    defer allocator.free(source_modules);
    source_modules[0] = .{ .precompiled = main_checked.module_env };
    source_modules[1] = .{ .precompiled = @constCast(builtin_env) };
    for (checked.extra_modules, 0..) |extra, i| {
        source_modules[i + 2] = .{ .precompiled = extra.module_env };
    }

    var typed_cir_modules = try check.TypedCIR.Modules.init(allocator, source_modules);
    defer typed_cir_modules.deinit();
    // One strategy completes every module published here, so each module
    // holds the representation its readers' evaluator restores.
    const import_ctfe_options: CompileTimeFinalization.Options = .{ .strategy = options.strategy };
    const ctfe_options: CompileTimeFinalization.Options = .{
        .strategy = options.strategy,
        .event_callback = options.event_callback,
    };
    const hoisted_roots: check.CheckedArtifact.HoistedRootSelection = switch (options.roots) {
        .eval, .inspected, .comptime_repl => .top_level,
        .published_only => .selected,
    };
    const import_artifacts = try publishImportArtifacts(
        allocator,
        options.io,
        &typed_cir_modules,
        if (checked.builtin_module) |*lm| lm else null,
        checked.extra_modules,
        &builtin_module_owned_by_artifact,
        pre_published_builtin,
        hoisted_roots,
        options.problem_reporting,
        &import_ctfe_options,
    );
    errdefer {
        for (import_artifacts) |*artifact| artifact.deinit(allocator);
        allocator.free(import_artifacts);
    }

    const publish_imports = try publishImportKeysWithBuiltin(allocator, import_artifacts, pre_published_builtin);
    defer allocator.free(publish_imports);
    const available_artifacts = try importedViewsFromPublishImports(allocator, publish_imports);
    defer allocator.free(available_artifacts);

    var explicit_root_storage: [1]check.CheckedArtifact.ExplicitRootRequestInput = undefined;
    var explicit_roots: []const check.CheckedArtifact.ExplicitRootRequestInput = &.{};
    switch (options.roots) {
        .eval, .inspected => {
            const root_name = evalRootName(source_kind, options.roots.inspectWrap());
            const root_def_idx = main_checked.can.explicitRootDefByName(root_name) orelse base.invariant("eval helper invariant violated: explicit eval root `{s}` was not found", .{root_name});
            explicit_root_storage[0] = .{
                .kind = .dev_expr,
                .source = .{ .def = root_def_idx },
                .abi = .roc,
                .exposure = .private,
            };
            explicit_roots = explicit_root_storage[0..];
        },
        .comptime_repl => {
            const root_name = evalRootName(source_kind, false);
            const root_def_idx = main_checked.can.explicitRootDefByName(root_name) orelse base.invariant("eval helper invariant violated: compile-time REPL root `{s}` was not found", .{root_name});
            const root_def = main_checked.module_env.store.getDef(root_def_idx);
            if (main_checked.module_env.store.exprKind(root_def.expr) != .e_runtime_error) {
                const body_expr = main_checked.checker.compileTimeExecutableRootBody(root_def_idx) orelse base.invariant("eval helper invariant violated: compile-time REPL root body was not recorded", .{});
                explicit_root_storage[0] = .{
                    .kind = .repl_expr,
                    .source = .{ .expr = body_expr },
                    .abi = .compile_time,
                    .exposure = .private,
                };
                explicit_roots = explicit_root_storage[0..];
            }
        },
        .published_only => {},
    }

    var checked_artifact = try check.CheckedArtifact.publishFromTypedModule(
        allocator,
        &typed_cir_modules,
        0,
        .{
            .module_env_storage = .{ .checked_source = main_checked.module_env },
            // Builtin is the first import, borrowed or published first.
            .builtin_artifact = .{ .imported = publish_imports[0].key.digest() },
            .io = options.io,
            .imports = publish_imports,
            .available_artifacts = available_artifacts,
            .explicit_roots = explicit_roots,
            .hoisted_roots = hoisted_roots,
            .compile_time_finalizer = CompileTimeFinalization.finalizerWithOptions(&ctfe_options),
            .evaluation_phase = options.evaluation_phase,
            .problem_store = switch (options.problem_reporting) {
                .ignore_comptime_problems => null,
                .report_comptime_problems => &main_checked.checker.problems,
            },
        },
    );
    errdefer checked_artifact.deinit(allocator);
    main_checked.published_owns_module_env = true;
    main_checked.owned_source = null;

    return .{
        .module_env = main_checked.module_env,
        .parse_ast = main_checked.parse_ast,
        .can = main_checked.can,
        .checker = main_checked.checker,
        .checked_artifact = checked_artifact,
        .import_artifacts = import_artifacts,
        .builtin_module = checked.builtin_module,
        .borrowed_builtin_artifact = if (pre_published_builtin) |ppb| ppb.artifact else null,
        .builtin_indices = builtin_indices,
        .imported_envs = main_checked.imported_envs,
        .auto_imported_types = main_checked.auto_imported_types,
        .extra_modules = checked.extra_modules,
        .parse_ns = main_checked.parse_ns,
        .canonicalize_ns = main_checked.canonicalize_ns,
        .typecheck_ns = main_checked.typecheck_ns,
    };
}

/// Run parse, canonicalize, and typecheck for a single named module.
///
/// `roc_ctx` supplies the filesystem access canonicalization needs for `import
/// "path" as x : Str`/`: List(U8)` statements. Pass a real `CoreCtx` (as the
/// REPL does, built at the CLI entrypoint) to read imported files; pass `null`
/// for tests that never import a file, in which case any file read panics via
/// the testing ctx as a guardrail.
pub fn parseCheckModule(
    allocator: Allocator,
    module_name: []const u8,
    source_kind: SourceKind,
    source: []const u8,
    inspect_wrap: bool,
    hosted_transform: bool,
    validation: ModuleValidation,
    executable_roots: []const ExecutableRootInput,
    builtin_module_env: *const ModuleEnv,
    builtin_indices: CIR.BuiltinIndices,
    available_imports: []const AvailableImport,
    roc_ctx: ?CoreCtx,
) Error!CheckedModule {
    const owned_source = try makeModuleSource(allocator, source_kind, source, inspect_wrap, available_imports);
    errdefer allocator.free(owned_source);

    const module_env = try allocator.create(ModuleEnv);
    errdefer allocator.destroy(module_env);
    module_env.* = try ModuleEnv.init(allocator, owned_source);
    errdefer module_env.deinit();
    module_env.common.source = owned_source;
    module_env.module_name = module_name;
    try module_env.common.calcLineStarts(module_env.gpa);

    var parse_elapsed: u64 = 0;
    var parse_timer = try StageTimer.start();
    const parse_ast = try parse.file(allocator, &module_env.common);
    parse_elapsed = parse_timer.read();
    errdefer {
        parse_ast.deinit();
    }
    if (parse_ast.tokenize_diagnostics.items.len > 0 or parse_ast.parse_diagnostics.items.len > 0) {
        return error.ParseError;
    }

    try module_env.initCIRFields(module_name);
    const builtin_ctx: Check.BuiltinContext = .{
        .bool_stmt = builtin_indices.bool_type,
        .try_stmt = builtin_indices.try_type,
        .str_stmt = builtin_indices.str_type,
        .builtin_module = builtin_module_env,
        .builtin_indices = builtin_indices,
    };

    var imported_modules = std.AutoHashMap(base.Ident.Idx, Can.AutoImportedType).init(allocator);
    defer imported_modules.deinit();
    for (available_imports) |available| {
        const import_ident = try module_env.insertIdent(base.Ident.for_text(available.name));
        const qualified_ident = try module_env.insertIdent(base.Ident.for_text(available.name));
        try imported_modules.put(import_ident, .{
            .env = available.env,
            .statement_idx = available.statement_idx,
            .qualified_type_ident = qualified_ident,
            .import_identity = .{ .module = import_ident },
        });
    }

    const czer = try allocator.create(Can);
    errdefer allocator.destroy(czer);
    const canon_ctx = roc_ctx orelse CoreCtx.testing(allocator, allocator);
    czer.* = try Can.initModule(canon_ctx, module_env, parse_ast, .{
        .builtin_types = .{
            .builtin_module_env = builtin_module_env,
            .builtin_indices = builtin_indices,
        },
        .is_entry_module = true,
    });
    errdefer czer.deinit();

    var can_timer = try StageTimer.start();
    try czer.canonicalizeFile();
    switch (validation) {
        .roc_check => try czer.validateForChecking(),
        .checked_artifact => try czer.validateForExplicitRoots(),
    }
    if (hosted_transform) {
        try can.HostedCompiler.replaceAnnoOnlyWithHosted(module_env);
    }
    const can_elapsed = can_timer.read();

    const auto_imported_types = try allocator.create(std.AutoHashMap(base.Ident.Idx, Can.AutoImportedType));
    errdefer allocator.destroy(auto_imported_types);
    auto_imported_types.* = std.AutoHashMap(base.Ident.Idx, Can.AutoImportedType).init(allocator);
    errdefer auto_imported_types.deinit();
    try Can.populateModuleEnvs(auto_imported_types, module_env, builtin_module_env, builtin_indices);

    const imported_envs_len: usize = if (available_imports.len == 0 and source_kind == .expr) 1 else available_imports.len + 2;
    const imported_envs = try allocator.alloc(*const ModuleEnv, imported_envs_len);
    errdefer allocator.free(imported_envs);
    if (available_imports.len == 0 and source_kind == .expr) {
        imported_envs[0] = builtin_module_env;
    } else {
        imported_envs[0] = module_env;
        imported_envs[1] = builtin_module_env;
        for (available_imports, 0..) |available, i| {
            imported_envs[i + 2] = available.env;
        }
    }
    try can.resolveDeferredFileImports(module_env, .{ .read = .{ .ctx = canon_ctx } });
    resolveImportsConst(module_env, imported_envs);
    try can.resolveDeferredImports(module_env, .{
        .imports = .{ .resolved_store = imported_envs },
    });

    const checker = try allocator.create(Check);
    errdefer allocator.destroy(checker);
    checker.* = try Check.init(
        allocator,
        &module_env.types,
        module_env,
        imported_envs,
        auto_imported_types,
        builtin_ctx,
    );
    checker.fixupTypeWriter();
    for (executable_roots) |root| {
        const root_def_idx = czer.explicitRootDefByName(root.name) orelse base.invariant("eval helper invariant violated: explicit executable root `{s}` was not found", .{root.name});
        switch (root.evaluation) {
            .runtime => try checker.addExecutableRootDef(root_def_idx),
            .compile_time => {
                const body = zeroArgRootBody(module_env, root_def_idx);
                try checker.addCompileTimeExecutableRootDef(root_def_idx, body.lambda, body.body);
            },
        }
    }
    errdefer checker.deinit();
    var check_timer = try StageTimer.start();
    try checker.checkFile();
    const check_elapsed = check_timer.read();

    return .{
        .module_env = module_env,
        .parse_ast = parse_ast,
        .can = czer,
        .checker = checker,
        .imported_envs = imported_envs,
        .auto_imported_types = auto_imported_types,
        .owned_source = owned_source,
        .parse_ns = parse_elapsed,
        .canonicalize_ns = can_elapsed,
        .typecheck_ns = check_elapsed,
    };
}

/// Options for lowering checked modules to LIR.
pub const LowerToLirOptions = struct {
    inline_expects: lir.CheckedPipeline.InlineExpectMode = .run,
    /// The strategy the program is lowered under, which is the strategy its
    /// modules were published under (`ParseOptions.strategy`).
    specialization_strategy: base.SpecializationStrategy = .lss,
    inline_mode: lir.CheckedPipeline.InlineMode = .none,
    tag_reachability: bool = false,
    prove_ranges: bool = false,
    enable_loop_interchange: bool = false,
    enable_loop_vectorize: bool = false,
    enable_scoped_arenas: bool = false,
    sink_pure: bool = false,
    native_opt_flags: bool = false,
    /// Match optimized builds so every backend exercises the in-place
    /// List.map and List.update paths; the copy paths are still covered by
    /// shared-list, slice, and layout-mismatch cases.
    list_in_place_map: bool = true,
};

fn lowerParsedProgramToLirWithOptions(
    allocator: Allocator,
    io: std.Io,
    resources: *ParsedResources,
    target_usize: base.target.TargetUsize,
    options: LowerToLirOptions,
) Error!LoweredProgram {
    const import_views = try parsedImportViews(allocator, resources);
    defer allocator.free(import_views);
    return lowerCheckedRootWithViews(allocator, io, &resources.checked_artifact, import_views, target_usize, options);
}

/// Views of every module a parsed program imports, the borrowed Builtin first.
fn parsedImportViews(
    allocator: Allocator,
    resources: *const ParsedResources,
) Allocator.Error![]check.CheckedArtifact.ImportedModuleView {
    const borrowed_count: usize = if (resources.borrowed_builtin_artifact == null) 0 else 1;
    const import_views = try allocator.alloc(check.CheckedArtifact.ImportedModuleView, resources.import_artifacts.len + borrowed_count);
    if (resources.borrowed_builtin_artifact) |borrowed| {
        import_views[0] = check.CheckedArtifact.importedView(borrowed);
    }
    for (resources.import_artifacts, 0..) |*module, i| {
        import_views[i + borrowed_count] = check.CheckedArtifact.importedView(module);
    }
    return import_views;
}

fn lowerToLirTarget(target_usize: base.target.TargetUsize, options: LowerToLirOptions) lir.CheckedPipeline.TargetConfig {
    return .{
        .target_usize = target_usize,
        .specialization_strategy = options.specialization_strategy,
        .inline_mode = options.inline_mode,
        .list_in_place_map = options.list_in_place_map,
        .inline_expects = if (options.native_opt_flags) .omit else options.inline_expects,
        .tag_reachability = options.tag_reachability or options.native_opt_flags,
        .prove_ranges = options.prove_ranges,
        .prove_uniqueness = options.native_opt_flags,
        .enable_loop_interchange = options.enable_loop_interchange,
        .enable_loop_vectorize = options.enable_loop_vectorize,
        .enable_scoped_arenas = options.enable_scoped_arenas,
        .sink_pure = options.sink_pure or options.native_opt_flags,
        .specialize_arc_modes = options.native_opt_flags,
        .spec_constr_clone_inlining = if (options.native_opt_flags) .all_calls else lir.CheckedPipeline.dev_spec_constr_clone_inlining,
        .thread_confined_rc = options.native_opt_flags,
        .immortal_string_literals = options.native_opt_flags,
    };
}

/// Lower already-published checked modules to a LIR image, under the strategy
/// the caller published them under (`options.specialization_strategy`).
pub fn lowerCheckedModuleSetToLir(
    allocator: Allocator,
    io: std.Io,
    root_module: *const check.CheckedArtifact.CheckedModuleArtifact,
    import_modules: []const check.CheckedArtifact.CheckedModuleArtifact,
    target_usize: base.target.TargetUsize,
    options: LowerToLirOptions,
) Error!LoweredProgram {
    const import_views = try allocator.alloc(check.CheckedArtifact.ImportedModuleView, import_modules.len);
    defer allocator.free(import_views);
    for (import_modules, 0..) |*module, i| {
        import_views[i] = check.CheckedArtifact.importedView(module);
    }
    return lowerCheckedRootWithViews(allocator, io, root_module, import_views, target_usize, options);
}

fn lowerCheckedRootWithViews(
    allocator: Allocator,
    io: std.Io,
    root_module: *const check.CheckedArtifact.CheckedModuleArtifact,
    import_views: []const check.CheckedArtifact.ImportedModuleView,
    target_usize: base.target.TargetUsize,
    options: LowerToLirOptions,
) Error!LoweredProgram {
    const page_size = try SharedMemoryAllocator.getSystemPageSize();
    var shm = try SharedMemoryAllocator.createWithMinSize(io, EVAL_SHARED_MEMORY_SIZE, EVAL_SHARED_MEMORY_MIN_SIZE, page_size);
    errdefer shm.deinit(allocator);

    const shm_allocator = shm.allocator();
    const image_header = try shm_allocator.create(LirImage.Header);

    const modules: lir.CheckedPipeline.CheckedModuleSet = .{
        .root = check.CheckedArtifact.loweringView(root_module),
        .imports = import_views,
    };
    const roots: lir.CheckedPipeline.RootRequestSet = .{ .requests = root_module.root_requests.runtime_requests.items() };
    const target = lowerToLirTarget(target_usize, options);
    // The modules were published under the strategy they are lowered under,
    // so every value the program restores, a function value included, is
    // stored in that strategy's representation.
    var lowered = switch (target.specialization_strategy) {
        .lss => try lir.CheckedPipeline.lowerCheckedModulesToLir(allocator, modules, roots, target),
        .boxy => try CompileTimeFinalization.lowerBoxyRuntime(allocator, modules, roots, target),
    };
    defer lowered.deinit();

    const image_data = try @import("static_data").buildStaticDataForWidth(allocator, .{
        .root = check.CheckedArtifact.loweringView(root_module),
        .imports = import_views,
    }, &lowered, target_usize, .{});
    defer @import("static_data").deinitStaticData(allocator, image_data);

    const copied = try LirImage.copyProgramWithStaticDataIntoBuffer(
        shm_allocator,
        shm.base_ptr,
        shm.getUsedSize() + shm.getAvailableSize(),
        .mapped,
        &lowered.lir_result,
        &.{},
        image_data,
    );
    try copied.fillHeader(image_header, shm.getUsedSize());
    shm.updateHeader();

    const view = try LirImage.viewMappedImage(image_header, shm.base_ptr, shm.getUsedSize(), lowered.target_usize);
    return .{
        .shm = shm,
        .image_header = image_header,
        .view = view,
    };
}

fn evalRootName(source_kind: SourceKind, inspect_wrap: bool) []const u8 {
    return switch (source_kind) {
        .expr => "main",
        .module => if (inspect_wrap) "codex_test_inspect_main" else "main",
    };
}

const ZeroArgRootBody = struct {
    lambda: CIR.Expr.Idx,
    body: CIR.Expr.Idx,
};

fn zeroArgRootInvariant(message: []const u8) noreturn {
    base.invariant("eval helper invariant violated: {s}", .{message});
}

fn zeroArgRootBody(module_env: *const ModuleEnv, def_idx: CIR.Def.Idx) ZeroArgRootBody {
    const def = module_env.store.getDef(def_idx);
    const lambda_idx = switch (module_env.store.exprKind(def.expr)) {
        .e_closure => module_env.store.exprView(def.expr).e_closure.get(.lambda_idx),
        .e_lambda => def.expr,
        .e_num,
        .e_frac_f32,
        .e_frac_f64,
        .e_dec,
        .e_dec_small,
        .e_num_from_numeral,
        .e_typed_int,
        .e_typed_frac,
        .e_typed_num_from_numeral,
        .e_str_segment,
        .e_str,
        .e_bytes_literal,
        .e_lookup_local,
        .e_lookup_external,
        .e_lookup_associated_local,
        .e_lookup_associated,
        .e_lookup_associated_resolved,
        .e_lookup_required,
        .e_list,
        .e_empty_list,
        .e_tuple,
        .e_match,
        .e_if,
        .e_call,
        .e_record,
        .e_empty_record,
        .e_block,
        .e_tag,
        .e_nominal,
        .e_nominal_external,
        .e_zero_argument_tag,
        .e_binop,
        .e_unary_minus,
        .e_field_access,
        .e_method_call,
        .e_dispatch_call,
        .e_interpolation,
        .e_structural_eq,
        .e_structural_hash,
        .e_method_eq,
        .e_type_method_call,
        .e_type_dispatch_call,
        .e_tuple_access,
        .e_runtime_error,
        .e_crash,
        .e_dbg,
        .e_expect_err,
        .e_expect,
        .e_ellipsis,
        .e_anno_only,
        .e_derived_method,
        .e_return,
        .e_break,
        .e_for,
        .e_hosted_lambda,
        .e_run_low_level,
        => zeroArgRootInvariant("compile-time REPL root was not a lambda"),
        .e_deferred_import_ref => base.invariant("compiler invariant violated: deferred import reference reached a stage that runs after import resolution", .{}),
    };
    const lambda = switch (module_env.store.exprKind(lambda_idx)) {
        .e_lambda => module_env.store.exprView(lambda_idx).e_lambda.decode(),
        .e_num,
        .e_frac_f32,
        .e_frac_f64,
        .e_dec,
        .e_dec_small,
        .e_num_from_numeral,
        .e_typed_int,
        .e_typed_frac,
        .e_typed_num_from_numeral,
        .e_str_segment,
        .e_str,
        .e_bytes_literal,
        .e_lookup_local,
        .e_lookup_external,
        .e_lookup_associated_local,
        .e_lookup_associated,
        .e_lookup_associated_resolved,
        .e_lookup_required,
        .e_list,
        .e_empty_list,
        .e_tuple,
        .e_match,
        .e_if,
        .e_call,
        .e_record,
        .e_empty_record,
        .e_block,
        .e_tag,
        .e_nominal,
        .e_nominal_external,
        .e_zero_argument_tag,
        .e_closure,
        .e_binop,
        .e_unary_minus,
        .e_field_access,
        .e_method_call,
        .e_dispatch_call,
        .e_interpolation,
        .e_structural_eq,
        .e_structural_hash,
        .e_method_eq,
        .e_type_method_call,
        .e_type_dispatch_call,
        .e_tuple_access,
        .e_runtime_error,
        .e_crash,
        .e_dbg,
        .e_expect_err,
        .e_expect,
        .e_ellipsis,
        .e_anno_only,
        .e_derived_method,
        .e_return,
        .e_break,
        .e_for,
        .e_hosted_lambda,
        .e_run_low_level,
        => zeroArgRootInvariant("compile-time REPL closure did not contain a lambda"),
        .e_deferred_import_ref => base.invariant("compiler invariant violated: deferred import reference reached a stage that runs after import resolution", .{}),
    };
    if (lambda.args.span.len != 0) {
        base.invariant("eval helper invariant violated: compile-time REPL root had parameters", .{});
    }
    return .{ .lambda = lambda_idx, .body = lambda.body };
}

fn publishImportArtifacts(
    allocator: Allocator,
    io: std.Io,
    typed_cir_modules: *const check.TypedCIR.Modules,
    builtin_module: ?*builtin_static.BuiltinModuleView,
    extra_modules: []CheckedModule,
    builtin_module_owned_by_artifact: *bool,
    pre_published_builtin: ?PrePublishedBuiltin,
    hoisted_roots: check.CheckedArtifact.HoistedRootSelection,
    problem_reporting: ComptimeProblemReporting,
    ctfe_options: *const CompileTimeFinalization.Options,
) Error![]check.CheckedArtifact.CheckedModuleArtifact {
    const extra_module_count = extra_modules.len;
    var artifacts = std.ArrayList(check.CheckedArtifact.CheckedModuleArtifact).empty;
    errdefer {
        for (artifacts.items) |*artifact| artifact.deinit(allocator);
        artifacts.deinit(allocator);
    }
    // Reserve the final size up front so `artifacts` never reallocates while we
    // publish. The `view` we store for each artifact in `published_keys` aliases
    // the artifact's in-list storage; if the backing array moved, those views
    // would dangle and later modules would read another module's identity.
    const builtin_in_artifacts: usize = if (pre_published_builtin == null) 1 else 0;
    try artifacts.ensureTotalCapacityPrecise(allocator, extra_module_count + builtin_in_artifacts);

    var published_keys = std.ArrayList(check.CheckedArtifact.PublishImportArtifact).empty;
    defer published_keys.deinit(allocator);

    if (pre_published_builtin) |ppb| {
        try published_keys.append(allocator, .{
            .module_idx = 1,
            .key = ppb.artifact.key,
            .view = check.CheckedArtifact.importedView(ppb.artifact),
        });
    } else {
        const builtin_artifact = try check.CheckedArtifact.publishFromTypedModule(
            allocator,
            typed_cir_modules,
            1,
            .{
                .module_env_storage = .{ .static_builtin = builtin_module.?.env },
                .builtin_artifact = .this_module,
                .hoisted_roots = .none,
                .io = io,
                .compile_time_finalizer = CompileTimeFinalization.finalizerWithOptions(ctfe_options),
            },
        );
        builtin_module_owned_by_artifact.* = true;
        // Move into stable storage first, then build the view from that pointer.
        // On failure the artifact is owned by `artifacts` and freed by errdefer.
        artifacts.appendAssumeCapacity(builtin_artifact);
        const builtin_ptr = &artifacts.items[artifacts.items.len - 1];
        try published_keys.append(allocator, .{
            .module_idx = 1,
            .key = builtin_ptr.key,
            .view = check.CheckedArtifact.importedView(builtin_ptr),
        });
    }

    if (extra_module_count == 0) return try artifacts.toOwnedSlice(allocator);

    const published_extra = try allocator.alloc(bool, extra_module_count);
    defer allocator.free(published_extra);
    @memset(published_extra, false);

    var remaining = extra_module_count;
    while (remaining != 0) {
        var made_progress = false;

        for (0..extra_module_count) |extra_i| {
            if (published_extra[extra_i]) continue;

            const module_idx: u32 = @intCast(extra_i + 2);
            if (!directImportsArePublished(typed_cir_modules.module(module_idx), published_keys.items)) continue;

            const available_artifacts = try importedViewsFromPublishImports(allocator, published_keys.items);
            defer allocator.free(available_artifacts);

            const artifact = try check.CheckedArtifact.publishFromTypedModule(
                allocator,
                typed_cir_modules,
                module_idx,
                .{
                    .module_env_storage = .{ .checked_source = extra_modules[extra_i].module_env },
                    // Builtin is published or borrowed before any other module.
                    .builtin_artifact = .{ .imported = published_keys.items[0].key.digest() },
                    .io = io,
                    .imports = published_keys.items,
                    .available_artifacts = available_artifacts,
                    .hoisted_roots = hoisted_roots,
                    .compile_time_finalizer = CompileTimeFinalization.finalizerWithOptions(ctfe_options),
                    .problem_store = switch (problem_reporting) {
                        .ignore_comptime_problems => null,
                        .report_comptime_problems => &extra_modules[extra_i].checker.problems,
                    },
                },
            );
            extra_modules[extra_i].published_owns_module_env = true;
            extra_modules[extra_i].owned_source = null;

            // Move into stable storage first, then build the view from that
            // pointer so it cannot dangle when later modules are published.
            artifacts.appendAssumeCapacity(artifact);
            const artifact_ptr = &artifacts.items[artifacts.items.len - 1];
            try published_keys.append(allocator, .{
                .module_idx = module_idx,
                .key = artifact_ptr.key,
                .view = check.CheckedArtifact.importedView(artifact_ptr),
            });

            published_extra[extra_i] = true;
            remaining -= 1;
            made_progress = true;
        }

        if (!made_progress) {
            base.invariant("eval helper invariant violated: import artifact publication graph is cyclic or incomplete", .{});
        }
    }

    return try artifacts.toOwnedSlice(allocator);
}

fn importedViewsFromPublishImports(
    allocator: Allocator,
    imports: []const check.CheckedArtifact.PublishImportArtifact,
) Error![]check.CheckedArtifact.ImportedModuleView {
    const views = try allocator.alloc(check.CheckedArtifact.ImportedModuleView, imports.len);
    for (imports, 0..) |import, i| {
        views[i] = import.view;
    }
    return views;
}

fn directImportsArePublished(
    module: check.TypedCIR.Module,
    published: []const check.CheckedArtifact.PublishImportArtifact,
) bool {
    const module_env = module.moduleEnvConst();
    for (module_env.imports.imports.items(), 0..) |_, i| {
        const import_idx: CIR.Import.Idx = @fromBackingInt(@intCast(@as(u32, @intCast(i))));
        const resolved_module_idx = module.resolvedImportModule(import_idx) orelse continue;
        var found = false;
        for (published) |artifact| {
            if (artifact.module_idx == resolved_module_idx) {
                found = true;
                break;
            }
        }
        if (!found) return false;
    }
    return true;
}

fn publishImportKeysWithBuiltin(
    allocator: Allocator,
    artifacts: []const check.CheckedArtifact.CheckedModuleArtifact,
    pre_published_builtin: ?PrePublishedBuiltin,
) Error![]check.CheckedArtifact.PublishImportArtifact {
    const borrowed_builtin_count: usize = if (pre_published_builtin == null) 0 else 1;
    const imports = try allocator.alloc(check.CheckedArtifact.PublishImportArtifact, artifacts.len + borrowed_builtin_count);
    if (pre_published_builtin) |ppb| {
        imports[0] = .{
            .module_idx = 1,
            .key = ppb.artifact.key,
            .view = check.CheckedArtifact.importedView(ppb.artifact),
        };
    }
    for (artifacts, 0..) |artifact, i| {
        imports[i + borrowed_builtin_count] = .{
            .module_idx = artifact.module_identity.module_idx,
            .key = artifact.key,
            .view = check.CheckedArtifact.importedView(&artifacts[i]),
        };
    }
    return imports;
}

/// Render diagnostics (tokenize, parse, canonicalize, type-check) for a source as a
/// terminal-formatted string. Use this on `error.TypeCheckError` to produce the same
/// nice messages the file-based path prints.
pub fn renderProblems(
    allocator: Allocator,
    source_kind: SourceKind,
    source: []const u8,
) Error![]u8 {
    return try renderProblemsWithConfig(allocator, source_kind, source, reporting.ReportingConfig.initColorTerminal());
}

/// Renders diagnostics for the given source using the provided reporting configuration.
pub fn renderProblemsWithConfig(
    allocator: Allocator,
    source_kind: SourceKind,
    source: []const u8,
    config: reporting.ReportingConfig,
) Error![]u8 {
    return try renderProblemsWithConfigAndImports(allocator, source_kind, source, &.{}, config, null);
}

/// Like `renderProblemsWithConfig` but type-checks against the supplied imported
/// modules so a source containing `import` statements does not hit unresolved
/// imports while rendering problems.
///
/// `roc_ctx` supplies filesystem access for `import "path" as x : Str`/`:
/// List(U8)` statements so re-canonicalizing to render diagnostics can read the
/// file again; the REPL passes its real `CoreCtx`. Pass `null` when no file
/// imports are involved.
/// Whether any diagnostic across the parsed program's modules is
/// error-severity. Severity lives on the rendered report (the same
/// classification `Coordinator.hasUserErrors` uses), so each diagnostic
/// builds its report to ask; info and warning reports never count.
pub fn parsedResourcesHaveErrorDiagnostics(
    allocator: Allocator,
    parsed: *const ParsedResources,
) Allocator.Error!bool {
    if (try moduleDiagnosticsHaveErrors(allocator, parsed.module_env, parsed.checker)) return true;
    for (parsed.extra_modules) |*module| {
        if (try moduleDiagnosticsHaveErrors(allocator, module.module_env, module.checker)) return true;
    }
    return false;
}

fn moduleDiagnosticsHaveErrors(
    allocator: Allocator,
    module_env: *ModuleEnv,
    checker: *Check,
) Allocator.Error!bool {
    var reports: std.ArrayList(reporting.Report) = .empty;
    defer check.module_reports.deinit(allocator, &reports);
    try check.module_reports.appendCanonicalize(allocator, &reports, module_env, 0, "repl");
    try check.module_reports.appendTypes(allocator, &reports, module_env, checker, "repl", &.{}, null);
    for (reports.items) |report| {
        if (report.severity.isError()) return true;
    }
    return false;
}

/// Render the diagnostics already produced in parsed resources. This preserves
/// the exact checking inputs that produced them, including explicit executable
/// roots, instead of re-parsing under a different root request.
pub fn renderParsedResourcesProblemsWithConfig(
    allocator: Allocator,
    parsed: *const ParsedResources,
    config: reporting.ReportingConfig,
) Error![]u8 {
    const main: CheckedModule = .{
        .module_env = parsed.module_env,
        .parse_ast = parsed.parse_ast,
        .can = parsed.can,
        .checker = parsed.checker,
        .imported_envs = parsed.imported_envs,
        .auto_imported_types = parsed.auto_imported_types,
    };
    return renderCheckedModuleProblemsWithConfig(allocator, &main, "repl", config);
}

/// Render reported problems for a source string checked with explicit import modules.
pub fn renderProblemsWithConfigAndImports(
    allocator: Allocator,
    source_kind: SourceKind,
    source: []const u8,
    imports: []const ModuleSource,
    config: reporting.ReportingConfig,
    roc_ctx: ?CoreCtx,
) Error![]u8 {
    var resources = try checkProgram(allocator, source_kind, source, imports, problemRoots(source_kind), null, roc_ctx);
    defer resources.deinit(allocator);

    return try renderCheckedModuleProblemsWithConfig(allocator, &resources.main, "repl", config);
}

fn renderCheckedModuleProblemsWithConfig(
    allocator: Allocator,
    main: *const CheckedModule,
    filename: []const u8,
    config: reporting.ReportingConfig,
) Error![]u8 {
    var reports: std.ArrayList(reporting.Report) = .empty;
    defer check.module_reports.deinit(allocator, &reports);
    try check.module_reports.appendModule(allocator, &reports, main.parse_ast, main.module_env, main.checker, filename, &.{});

    var out: std.Io.Writer.Allocating = .init(allocator);
    errdefer out.deinit();
    for (reports.items) |report| {
        try reporting.renderReportWithConfig(&report, &out.writer, config);
    }
    const raw = try out.toOwnedSlice();
    return reporting.trimOwnedTrailingLineBreaks(allocator, raw);
}

fn cleanupCheckedModule(allocator: Allocator, module: CheckedModule) void {
    module.checker.deinit();
    module.can.deinit();
    module.parse_ast.deinit();
    allocator.free(module.imported_envs);
    module.auto_imported_types.deinit();
    allocator.destroy(module.auto_imported_types);
    if (!module.published_owns_module_env) {
        module.module_env.deinit();
        if (module.owned_source) |owned_source| allocator.free(owned_source);
        allocator.destroy(module.module_env);
    }
    allocator.destroy(module.checker);
    allocator.destroy(module.can);
}

fn makeModuleSource(
    allocator: Allocator,
    source_kind: SourceKind,
    source: []const u8,
    inspect_wrap: bool,
    available_imports: []const AvailableImport,
) Error![]u8 {
    const body = switch (source_kind) {
        .expr => if (inspect_wrap)
            try std.fmt.allocPrint(allocator, "main = || Str.inspect(({s}))", .{source})
        else
            try std.fmt.allocPrint(allocator, "main = || ({s})", .{source}),
        .module => if (inspect_wrap)
            try std.fmt.allocPrint(allocator, "{s}\n\ncodex_test_inspect_main = || Str.inspect(({{ roc_eval_main: main }}).roc_eval_main)\n", .{source})
        else
            try allocator.dupe(u8, source),
    };
    // An expression test writes no header, so the modules the test supplies
    // reach it through `import` statements this wrapper writes for it.
    if (source_kind != .expr or available_imports.len == 0) return body;
    defer allocator.free(body);

    var wrapped = std.ArrayList(u8).empty;
    errdefer wrapped.deinit(allocator);
    for (available_imports) |available| {
        try wrapped.appendSlice(allocator, "import ");
        try wrapped.appendSlice(allocator, available.name);
        try wrapped.append(allocator, '\n');
    }
    try wrapped.append(allocator, '\n');
    try wrapped.appendSlice(allocator, body);
    return wrapped.toOwnedSlice(allocator);
}

fn resolveImportsByModuleIndex(module_envs: []const *ModuleEnv) void {
    for (module_envs) |module_env| {
        module_env.imports.clearResolvedModules();
        for (module_env.imports.imports.items(), 0..) |str_idx, i| {
            const import_name = module_env.getString(str_idx);
            const import_idx: CIR.Import.Idx = @fromBackingInt(@intCast(i));
            if (CIR.Import.isCompilerBuiltinImportName(import_name)) {
                for (module_envs, 0..) |candidate_env, module_idx| {
                    if (candidate_env.module_role == .builtin) {
                        module_env.imports.setResolvedModule(import_idx, @intCast(module_idx));
                        break;
                    }
                }
                continue;
            }
            for (module_envs, 0..) |candidate_env, module_idx| {
                if (candidate_env.module_role == .builtin) continue;
                if (base.Ident.textEql(candidate_env.module_name, import_name)) {
                    module_env.imports.setResolvedModule(import_idx, @intCast(module_idx));
                    break;
                }
            }
        }
    }
}

fn resolveImportsConst(module_env: *ModuleEnv, imported_envs: []const *const ModuleEnv) void {
    module_env.imports.clearResolvedModules();
    for (module_env.imports.imports.items(), 0..) |str_idx, i| {
        const import_name = module_env.getString(str_idx);
        const import_idx: CIR.Import.Idx = @fromBackingInt(@intCast(i));
        if (CIR.Import.isCompilerBuiltinImportName(import_name)) {
            for (imported_envs, 0..) |candidate_env, module_idx| {
                if (candidate_env.module_role == .builtin) {
                    module_env.imports.setResolvedModule(import_idx, @intCast(module_idx));
                    break;
                }
            }
            continue;
        }
        for (imported_envs, 0..) |candidate_env, module_idx| {
            if (candidate_env.module_role == .builtin) continue;
            if (base.Ident.textEql(candidate_env.module_name, import_name)) {
                module_env.imports.setResolvedModule(import_idx, @intCast(module_idx));
                break;
            }
        }
    }
}

/// Return the layout indices for the main proc's arguments.
pub fn mainProcArgLayouts(allocator: Allocator, lowered: *const LoweredProgram) Error![]LayoutIdx {
    return InspectedRun.mainProcArgLayouts(allocator, &lowered.view.store, lowered.mainProc());
}

/// Zeroed entrypoint arg buffer using layout info from a lowered program.
pub fn zeroedEntrypointArgBuffer(
    allocator: Allocator,
    lowered: *const LoweredProgram,
    arg_layouts: []const LayoutIdx,
) Error!?[]align(collections.max_roc_alignment.toByteUnits()) u8 {
    return InspectedRun.zeroedEntrypointArgBuffer(allocator, &lowered.view.layouts, arg_layouts);
}

fn boolRootRetBuffer(
    allocator: Allocator,
    layouts: *const LayoutStore,
    ret_layout: LayoutIdx,
) Error![]align(collections.max_roc_alignment.toByteUnits()) u8 {
    const size_align = layouts.layoutSizeAlign(layouts.getLayout(ret_layout));
    const ret_buf = try allocator.alignedAlloc(u8, collections.max_roc_alignment, @max(size_align.size, 1));
    @memset(ret_buf, 0);
    return ret_buf;
}

fn copyRuntimeCrashMessage(allocator: Allocator, runtime_env: *const RuntimeHostEnv) Error![]const u8 {
    return switch (runtime_env.crashState()) {
        .did_not_crash => try allocator.dupe(u8, "Roc crashed"),
        .crashed => |msg| try allocator.dupe(u8, msg),
    };
}

fn deinitPartialBoolRootEvalResults(allocator: Allocator, results: []BoolRootEvalResult, len: usize) void {
    for (results[0..len]) |result| deinitBoolRootEvalResult(allocator, result);
    allocator.free(results);
}

fn copyRuntimeHostEvents(allocator: Allocator, runtime_env: *const RuntimeHostEnv) Error![]BoolRootEvent {
    var snapshot = try runtime_env.snapshot(allocator);
    defer snapshot.deinit(allocator);

    if (snapshot.events.len == 0) return &.{};

    const events = try allocator.alloc(BoolRootEvent, snapshot.events.len);
    var events_len: usize = 0;
    errdefer {
        for (events[0..events_len]) |event| deinitBoolRootEvent(allocator, event);
        allocator.free(events);
    }

    for (snapshot.events, 0..) |event, index| {
        events[index] = switch (event) {
            .dbg => |message| .{ .dbg = try allocator.dupe(u8, message) },
            .expect_failed => |message| .{ .expect_failed = try allocator.dupe(u8, message) },
            .crashed => |message| .{ .crashed = try allocator.dupe(u8, message) },
            .effect => base.invariant("eval helper invariant violated: a bool root recorded a hosted effect event", .{}),
        };
        events_len += 1;
    }

    return events;
}

/// Execute an explicit root module and its completed immutable value graph.
pub fn devEvalBoolRootModule(allocator: Allocator, module: BoolRootModule, timing: ?*DevBoolRootTiming, max_workers: ?usize) Error!BoolRootEvalBatch {
    return devEvalSharedBoolRootModules(allocator, &.{module}, timing, max_workers);
}

/// Compile one explicitly shared program once, retaining module observation partitions.
pub fn devEvalSharedBoolRootModules(allocator: Allocator, modules: []const BoolRootModule, timing: ?*DevBoolRootTiming, max_workers: ?usize) Error!BoolRootEvalBatch {
    return devEvalSharedBoolRootModulesWithOptions(allocator, modules, timing, max_workers, null);
}

/// The specialized native consumer; null retains the interpreter helpers' and
/// Boxy caller's in-process emission contract.
pub fn devEvalSharedBoolRootModulesWithOptions(allocator: Allocator, modules: []const BoolRootModule, timing: ?*DevBoolRootTiming, max_workers: ?usize, artifacts: ?DevTestOptions) Error!BoolRootEvalBatch {
    try validateSharedBoolRootModules(modules);
    const module = modules[0];
    const store = module.store;
    const layouts = module.layouts;
    var root_count: usize = 0;
    var expect_site_count: usize = 0;
    for (modules) |partition| {
        root_count = std.math.add(usize, root_count, partition.roots.len) catch return error.OutOfMemory;
        expect_site_count = std.math.add(usize, expect_site_count, partition.expect_site_count) catch return error.OutOfMemory;
    }
    const roots = try allocator.alloc(BoolRoot, root_count);
    defer allocator.free(roots);
    var root_cursor: usize = 0;
    for (modules) |partition| {
        @memcpy(roots[root_cursor..][0..partition.roots.len], partition.roots);
        root_cursor += partition.roots.len;
    }
    if (comptime !backend.host_lir_codegen_available) {
        return error.DevBackendUnavailable;
    } else {
        if (roots.len == 0) return .{
            .results = try allocator.alloc(BoolRootEvalResult, 0),
            .expect_counts = try allocator.alloc(ExpectCounts, 0),
        };

        const static_strings_started_ns = if (timing) |timings| timings.start() else 0;
        var static_strings = try backend.StaticStringData.build(
            allocator,
            store,
            backend.dev.LirCodeGenMod.host_lir_codegen_target,
        );
        defer static_strings.deinit();
        if (timing) |timings| timings.finish(static_strings_started_ns, .static_strings);

        var static_layout = backend.StaticDataImage.Layout.plan(allocator, module.static_data.exports, .{}) catch |err| switch (err) {
            error.OutOfMemory => return error.OutOfMemory,
            else => zeroArgRootInvariant("invalid frozen data graph for dev test roots"),
        };
        var layout_owned = true;
        defer if (layout_owned) static_layout.deinit(allocator);
        var static_image: ?backend.StaticDataImage = null;
        defer if (static_image) |*image| image.deinit();
        var static_addresses: ?[]usize = null;
        defer if (static_addresses) |addresses| allocator.free(addresses);
        if (artifacts == null) {
            static_image = backend.StaticDataImage.init(allocator, module.static_data.exports) catch |err| switch (err) {
                error.OutOfMemory => return error.OutOfMemory,
                else => zeroArgRootInvariant("invalid frozen data graph for dev test roots"),
            };
            static_addresses = static_image.?.lirValueAddresses(allocator, module.static_data.value_count) catch |err| switch (err) {
                error.OutOfMemory => return error.OutOfMemory,
                else => zeroArgRootInvariant("dev test graph omitted an explicit static value slot"),
            };
        }

        const codegen_setup_started_ns = if (timing) |timings| timings.start() else 0;
        var codegen = try HostLirCodeGen.initWithCapturePrefix(
            allocator,
            store,
            layouts,
            static_strings.view(),
            module.erased_capture_prefix,
            roc_target.host_cpu.level(),
        );
        defer codegen.deinit();
        if (artifacts) |options| {
            codegen.generation_mode = .object_file;
            codegen.optimize_native = options.optimize_native;
            try codegen.setStaticDataSymbols(module.static_data.exports);
        } else codegen.setNativeStaticData(static_addresses.?);
        var splice = backend.dev.HostSplice.init(allocator);
        defer splice.deinit();
        if (artifacts != null) splice.reserveStaticData(&static_layout);
        if (timing) |timings| timings.finish(codegen_setup_started_ns, .codegen_setup);

        const procedure_codegen_started_ns = if (timing) |timings| timings.start() else 0;
        var demand = std.ArrayList(LirProcSpecId).empty;
        defer demand.deinit(allocator);
        for (store.getProcSpecs(), 0..) |proc, index| {
            // Finalization has already materialized these initializers as
            // frozen data; their bodies are not runtime procedure demand.
            if (proc.is_static_initializer) continue;
            try demand.append(allocator, @fromBackingInt(@intCast(index)));
        }
        const static_rc_helpers = try backend.collectRequiredRcHelpers(allocator, module.static_data.exports);
        defer allocator.free(static_rc_helpers);
        var retained: ?backend.dev.NativeProcCompiler.Retained = null;
        defer if (retained) |*owned| owned.deinit();
        if (artifacts) |options| {
            var metrics: backend.dev.NativeProcCompiler.Metrics = .{};
            retained = try backend.dev.NativeProcCompiler.run(HostLirCodeGen, allocator, &codegen, demand.items, .{
                .target = backend.dev.LirCodeGenMod.host_lir_codegen_target,
                .executor = options.executor,
                .static_helpers = static_rc_helpers,
                .constant_exports = module.static_data.exports,
                .metrics_out = &metrics,
            });
            base.dev_diagnostics.countTestWork(.native_test_procedures, metrics.procedures_emitted);
            const carried = try retained.?.dataItems(allocator);
            defer allocator.free(carried);
            try splice.addDataItems(carried);
            if (timing) |timings| {
                timings.snapshot_value.procedures_emitted += metrics.procedures_emitted;
                timings.snapshot_value.mach_ir_procedures += metrics.mach_ir_procedures;
            }
        } else {
            base.dev_diagnostics.countTestWork(.native_test_procedures, demand.items.len);
            try codegen.compileAllProcSpecs(store.getProcSpecs());
            try codegen.compileStaticDataRcHelpers(static_rc_helpers);
        }
        if (timing) |timings| {
            timings.snapshot_value.lir_statements += store.getCFStmts().len;
            for (demand.items) |id| if (codegen.compiledProcSymbol(id) != null) {
                timings.snapshot_value.emitted_procedures += 1;
            };
            timings.finish(procedure_codegen_started_ns, .procedure_codegen);
        }
        codegen.generation_mode = .native_execution;

        const entry_offsets = try allocator.alloc(usize, roots.len);
        defer allocator.free(entry_offsets);

        const entrypoint_codegen_started_ns = if (timing) |timings| timings.start() else 0;
        for (roots, 0..) |root, i| {
            const entrypoint = try codegen.generateEntrypointWrapper(
                root.symbol_name,
                root.proc,
                root.arg_layouts,
                root.ret_layout,
            );
            entry_offsets[i] = entrypoint.offset;
        }
        if (timing) |timings| {
            timings.finish(entrypoint_codegen_started_ns, .entrypoint_codegen);
            timings.snapshot_value.root_codegen_count += roots.len;
        }

        const executable_memory_started_ns = if (timing) |timings| timings.start() else 0;
        if (artifacts != null) try splice.generateHostedStubs(&codegen);
        try codegen.finishImage();
        if (timing) |timings| {
            timings.snapshot_value.emitted_entrypoints += roots.len;
            timings.snapshot_value.emitted_code_bytes += codegen.getGeneratedCode().len;
        }
        var executable = if (artifacts != null) splice.link(&codegen) catch |err| switch (err) {
            error.OutOfMemory => return error.OutOfMemory,
            error.MappingFailed => return error.MmapFailed,
            error.UnresolvedSymbol => zeroArgRootInvariant("admitted native test code names an unavailable symbol"),
            error.InvalidRelocation => zeroArgRootInvariant("admitted native test code has an invalid relocation"),
        } else try ExecutableMemory.initWithEntryOffsetAndUnwindInfo(
            codegen.getGeneratedCode(),
            0,
            codegen.getUnwindFunctions(),
        );
        if (timing) |timings| timings.finish(executable_memory_started_ns, .executable_memory);
        defer {
            const executable_deinit_started_ns = if (timing) |timings| timings.start() else 0;
            executable.deinit();
            if (timing) |timings| timings.finish(executable_deinit_started_ns, .executable_memory);
        }

        if (artifacts != null) {
            layout_owned = false;
            static_image = static_layout.place(allocator, splice.staticDataMemory(&executable)) catch |err| switch (err) {
                error.OutOfMemory => return error.OutOfMemory,
                else => zeroArgRootInvariant("invalid frozen data placement for native tests"),
            };
        }
        const Resolver = struct {
            codegen: *const HostLirCodeGen,
            executable: *const ExecutableMemory,
            fn resolve(raw: ?*anyopaque, relocation: backend.StaticDataRelocation) ?usize {
                const self: *@This() = @ptrCast(@alignCast(raw.?));
                const base_address = @intFromPtr(self.executable.codePtr());
                if (relocation.rc_helper) |helper| return base_address + (self.codegen.compiledStaticDataRcHelperOffset(helper) orelse return null);
                const proc = relocation.procedure.get() orelse return null;
                return base_address + (self.codegen.compiledProcSymbol(proc) orelse return null).code_start;
            }
        };
        var resolver = Resolver{ .codegen = &codegen, .executable = &executable };
        static_image.?.resolveFunctionRelocations(.{ .context = &resolver, .resolve = Resolver.resolve }) catch |err| switch (err) {
            error.OutOfMemory => return error.OutOfMemory,
            else => zeroArgRootInvariant("dev test graph omitted a callable procedure"),
        };

        const calls = try allocator.alloc(BoolRootCall, roots.len);
        defer allocator.free(calls);
        var call_cursor: usize = 0;
        var expect_site_base: usize = 0;
        for (modules) |partition| {
            for (partition.roots) |root| {
                const i = call_cursor;
                call_cursor += 1;
                calls[i] = .{
                    .shape = .{ .layouts = layouts, .arg_layouts = root.arg_layouts, .ret_layout = root.ret_layout },
                    .target = .{ .dev = .{ .executable = &executable, .entry_offset = entry_offsets[i] } },
                    .expect_site_count = partition.expect_site_count,
                    .expect_site_base = expect_site_base,
                };
            }
            expect_site_base += partition.expect_site_count;
        }

        const root_execution_started_ns = if (timing) |timings| timings.start() else 0;
        const batch = runBoolRootCalls(allocator, calls, max_workers, null, null);
        if (timing) |timings| {
            timings.finish(root_execution_started_ns, .root_execution);
            if (batch) |_| {
                timings.snapshot_value.root_execution_count += calls.len;
            } else |_| {}
        }
        return batch;
    }
}

fn llvmCompileOptions(allocator: Allocator, target_usize: base.target.TargetUsize, opt: LlvmTestOpt) Error!InspectedRun.OwnedLlvmCompileOptions {
    const llvm_compile = @import("llvm_compile");
    return InspectedRun.llvmCompileOptions(allocator, target_usize, switch (opt) {
        .size => llvm_compile.bindings.IrOptimizationLevel.Oz,
        .speed => llvm_compile.bindings.IrOptimizationLevel.O3,
    });
}

fn callBoolRoot(
    allocator: Allocator,
    shape: ?BoolRootShape,
    target: BoolRootCallTarget,
    call_index: usize,
    event_callback: ?BoolRootEventCallback,
    expect_passed: []u64,
    expect_failed: []u64,
) Error!BoolRootEvalResult {
    base.dev_diagnostics.countTestWork(.test_root_execution, 1);
    var runtime_env = RuntimeHostEnv.init(allocator);
    defer runtime_env.deinit();
    if (base.dev_diagnostics.isSet(.profile_allocations)) runtime_env.beginAllocationProfile(@frameAddress());
    defer runtime_env.dumpAllocationProfile(call_index);
    defer if (base.dev_diagnostics.available) {
        if (base.dev_diagnostics.isSet(.test_command_work)) {
            std.debug.print("test-alloc root={d} calls={d} bytes={d}\n", .{ call_index, runtime_env.allocationCallCount(), runtime_env.requested_bytes });
        }
    };
    var event_forwarder: RuntimeHostEventForwarder = undefined;
    if (event_callback) |callback| {
        event_forwarder = .{
            .callback = callback,
            .call_index = call_index,
        };
        runtime_env.setEventCallback(.{
            .context = &event_forwarder,
            .notify = &forwardRuntimeHostEvent,
        });
    }
    runtime_env.resetObservation();
    runtime_env.resetAllocationTracker();
    runtime_env.setExpectCounters(expect_passed, expect_failed);

    const arg_buffer = if (shape) |frame| try InspectedRun.zeroedEntrypointArgBuffer(allocator, frame.layouts, frame.arg_layouts) else null;
    defer if (arg_buffer) |buf| allocator.free(buf);

    const ret_buf = if (shape) |frame| try boolRootRetBuffer(allocator, frame.layouts, frame.ret_layout) else try zeroedBoolBuffer(allocator);
    defer allocator.free(ret_buf);

    // Both backends record a crash at code checking rejected through the
    // in-process host; clear any stale record first.
    _ = builtins.in_process_host.takeCheckedErrorReached();
    var crash_boundary = runtime_env.enterCrashBoundary();
    defer crash_boundary.deinit();
    const entered = builtins.in_process_host.enter(runtime_env.get_ops(), RuntimeHostEnv.rocExpectObserved);
    defer builtins.in_process_host.leave(entered);
    var root_call: BoolRootEntryCall = .{
        .target = target,
        .ret = ret_buf.ptr,
        .args = if (arg_buffer) |buf| @ptrCast(buf.ptr) else null,
    };
    _ = try crash_boundary.run(BoolRootEntryCall, &root_call, BoolRootEntryCall.call);

    const outcome: BoolRootEvalOutcome = switch (runtime_env.crashState()) {
        .did_not_crash => .{ .passed = ret_buf[0] != 0 },
        .crashed => blk: {
            // Both backends record a crash at code checking rejected through
            // the in-process host's `roc_checked_error_reached`.
            if (builtins.in_process_host.takeCheckedErrorReached()) break :blk .checked_error;
            // Both backends record the `?` region through the in-process
            // host's `roc_expect_err_region` before crashing.
            const expect_err_region: ?struct { start: u32, end: u32 } = if (builtins.in_process_host.takeExpectErrRegion()) |region|
                .{ .start = region.start, .end = region.end }
            else
                null;
            if (expect_err_region) |region| {
                break :blk .{ .expect_err = .{
                    .message = try copyRuntimeCrashMessage(allocator, &runtime_env),
                    .region_start = region.start,
                    .region_end = region.end,
                } };
            }
            break :blk .{ .crashed = try copyRuntimeCrashMessage(allocator, &runtime_env) };
        },
    };
    errdefer deinitBoolRootEvalOutcome(allocator, outcome);
    const events = try copyRuntimeHostEvents(allocator, &runtime_env);
    return .{
        .outcome = outcome,
        .events = events,
    };
}

const LlvmBoolRootEntryFn = *const fn ([*]u8, ?*anyopaque) callconv(.c) void;

/// An entrypoint wrapper inside a dev-backend executable mapping.
const DevBoolRootEntry = struct {
    executable: *const ExecutableMemory,
    entry_offset: usize,
};

/// How the generated machine code for one bool-returning test root is invoked.
const BoolRootCallTarget = union(enum) {
    /// A symbol in an object produced by the LLVM backend and loaded in-process.
    llvm: LlvmBoolRootEntryFn,
    dev: DevBoolRootEntry,
    /// A test root's wrapper exported by a test unit's image loaded
    /// in-process (`UnitImageBoolRoot`).
    unit_image: UnitImageBoolRootEntryFn,
};

/// One test root's entry, called on the evaluation stack.
const BoolRootEntryCall = struct {
    target: BoolRootCallTarget,
    ret: [*]u8,
    args: ?*anyopaque,

    fn call(self: *BoolRootEntryCall) void {
        switch (self.target) {
            .llvm => |entry| entry(self.ret, self.args),
            .dev => |entry| {
                // Dev-JIT code records the `?` region through the in-process
                // host's `roc_expect_err_region`; clear any stale value first.
                _ = builtins.in_process_host.takeExpectErrRegion();
                entry.executable.callRocABIAt(entry.entry_offset, @ptrCast(self.ret), self.args);
            },
            .unit_image => |entry| {
                // Unit-image code records the `?` region like Dev-JIT code.
                _ = builtins.in_process_host.takeExpectErrRegion();
                entry(self.ret, self.args);
            },
        }
    }
};

/// What sizes a root's argument and result buffers.
const BoolRootShape = struct {
    layouts: *const LayoutStore,
    arg_layouts: []const LayoutIdx,
    ret_layout: LayoutIdx,
};

const BoolRootCall = struct {
    /// Null for a root of a unit image, which takes no arguments and
    /// returns a `Bool`.
    shape: ?BoolRootShape,
    target: BoolRootCallTarget,
    expect_site_base: usize = 0,
    expect_site_count: usize = 0,
};

/// The `(ret_ptr, args_ptr)` wrapper a test unit exports for a test root.
pub const UnitImageBoolRootEntryFn = *const fn ([*]u8, ?*anyopaque) callconv(.c) void;

/// One test root of a loaded test unit's image.
pub const UnitImageBoolRoot = struct {
    entry: UnitImageBoolRootEntryFn,
};

/// The roots of one planned module, run from loaded test units' images.
/// Every partition counts into its own copy of the program's sites.
pub const UnitImageBoolRootModule = struct {
    roots: []const UnitImageBoolRoot,
};

/// Run test roots exported by test units' images that the caller loaded
/// in-process (design.md "Unit-Image Test Execution"). `expect_site_count`
/// is the number of program-wide expect sites: every loaded image's sites,
/// each image's starting at the base its `roc__expect_site_base` binds to.
/// Each module partition counts into its own copy of them, as
/// `devEvalSharedBoolRootModules` partitions a shared program's.
pub fn runUnitImageBoolRootModules(allocator: Allocator, modules: []const UnitImageBoolRootModule, expect_site_count: usize, timing: ?*DevBoolRootTiming, max_workers: ?usize) Error!BoolRootEvalBatch {
    var root_count: usize = 0;
    for (modules) |module| root_count += module.roots.len;
    const calls = try allocator.alloc(BoolRootCall, root_count);
    defer allocator.free(calls);
    var cursor: usize = 0;
    var expect_site_base: usize = 0;
    for (modules) |module| {
        for (module.roots) |root| {
            calls[cursor] = .{
                .shape = null,
                .target = .{ .unit_image = root.entry },
                .expect_site_base = expect_site_base,
                .expect_site_count = expect_site_count,
            };
            cursor += 1;
        }
        expect_site_base = std.math.add(usize, expect_site_base, expect_site_count) catch return error.OutOfMemory;
    }
    const started_ns = if (timing) |timings| timings.start() else 0;
    const batch = runBoolRootCalls(allocator, calls, max_workers, null, null);
    if (timing) |timings| {
        timings.finish(started_ns, .root_execution);
        if (batch) |_| {
            timings.snapshot_value.root_execution_count += calls.len;
        } else |_| {}
    }
    return batch;
}

/// A zeroed buffer for a `Bool` result.
fn zeroedBoolBuffer(allocator: Allocator) Error![]align(collections.max_roc_alignment.toByteUnits()) u8 {
    const ret_buf = try allocator.alignedAlloc(u8, collections.max_roc_alignment, 1);
    ret_buf[0] = 0;
    return ret_buf;
}

const BoolRootWorkerState = struct {
    allocator: Allocator,
    calls: []const BoolRootCall,
    next_call: std.atomic.Value(usize),
    results: []?BoolRootEvalResult,
    errors: []?Error,
    completion_callback: ?BoolRootCompletionCallback,
    event_callback: ?BoolRootEventCallback,
    worker_expect_stride: usize,
    worker_expect_passed: []u64,
    worker_expect_failed: []u64,
};

const BoolRootWorkerArgs = struct {
    state: *BoolRootWorkerState,
    worker_index: usize,
};

fn boolRootWorker(args: *BoolRootWorkerArgs) void {
    const state = args.state;
    // This thread runs compiled Roc code: give it the per-thread alternate
    // signal stack and stack bounds the fault handler needs to classify a
    // stack overflow in a test and longjmp back to the crash boundary.
    // Without this, the handler would run on the just-overflowed stack.
    _ = base.stack_overflow.installForCurrentThread();
    while (true) {
        const index = state.next_call.fetchAdd(1, .monotonic);
        if (index >= state.calls.len) break;

        const call = state.calls[index];
        const worker_start = args.worker_index * state.worker_expect_stride;
        const expect_start = worker_start + call.expect_site_base;
        const expect_end = expect_start + call.expect_site_count;
        state.results[index] = callBoolRoot(
            state.allocator,
            call.shape,
            call.target,
            index,
            state.event_callback,
            state.worker_expect_passed[expect_start..expect_end],
            state.worker_expect_failed[expect_start..expect_end],
        ) catch |err| {
            state.errors[index] = err;
            return;
        };
        var observations = std.ArrayList(ExpectObservation).empty;
        defer observations.deinit(state.allocator);
        for (0..call.expect_site_count) |site| {
            const passed = &state.worker_expect_passed[expect_start + site];
            const failed = &state.worker_expect_failed[expect_start + site];
            if (passed.* != 0 or failed.* != 0) {
                observations.append(state.allocator, .{ .site = @intCast(site), .counts = .{ .passed = passed.*, .failed = failed.* } }) catch |err| {
                    state.errors[index] = err;
                    return;
                };
                passed.* = 0;
                failed.* = 0;
            }
        }
        state.results[index].?.expect_observations = observations.toOwnedSlice(state.allocator) catch |err| {
            state.errors[index] = err;
            return;
        };
        if (state.completion_callback) |callback| {
            callback.complete(callback.context, index, &state.results[index].?);
        }
    }
}

fn deinitBoolRootEvalSlots(allocator: Allocator, slots: []?BoolRootEvalResult) void {
    for (slots) |*slot| {
        if (slot.*) |result| {
            deinitBoolRootEvalResult(allocator, result);
            slot.* = null;
        }
    }
}

fn optimizedTestWorkerCount(root_count: usize, max_workers: ?usize) usize {
    if (root_count <= 1 or builtin.single_threaded) return 1;
    const requested = max_workers orelse (std.Thread.getCpuCount() catch 1);
    return @min(@max(requested, 1), root_count);
}

fn runBoolRootCalls(
    allocator: Allocator,
    calls: []const BoolRootCall,
    max_workers: ?usize,
    completion_callback: ?BoolRootCompletionCallback,
    event_callback: ?BoolRootEventCallback,
) Error!BoolRootEvalBatch {
    const slots = try allocator.alloc(?BoolRootEvalResult, calls.len);
    defer allocator.free(slots);
    for (slots) |*slot| slot.* = null;
    errdefer deinitBoolRootEvalSlots(allocator, slots);

    const errors = try allocator.alloc(?Error, calls.len);
    defer allocator.free(errors);
    for (errors) |*slot| slot.* = null;

    const worker_count = optimizedTestWorkerCount(calls.len, max_workers);
    var total_expect_sites: usize = 0;
    for (calls) |call| {
        const call_end = std.math.add(usize, call.expect_site_base, call.expect_site_count) catch return error.OutOfMemory;
        total_expect_sites = @max(total_expect_sites, call_end);
    }
    const cache_line_words = std.atomic.cache_line / @sizeOf(u64);
    const worker_expect_stride = std.mem.alignForward(usize, total_expect_sites, cache_line_words);
    const worker_counter_len = std.math.mul(usize, worker_count, worker_expect_stride) catch return error.OutOfMemory;
    const worker_expect_passed = try allocator.alignedAlloc(
        u64,
        std.mem.Alignment.fromByteUnits(std.atomic.cache_line),
        worker_counter_len,
    );
    defer allocator.free(worker_expect_passed);
    @memset(worker_expect_passed, 0);
    const worker_expect_failed = try allocator.alignedAlloc(
        u64,
        std.mem.Alignment.fromByteUnits(std.atomic.cache_line),
        worker_counter_len,
    );
    defer allocator.free(worker_expect_failed);
    @memset(worker_expect_failed, 0);

    var state = BoolRootWorkerState{
        .allocator = allocator,
        .calls = calls,
        .next_call = std.atomic.Value(usize).init(0),
        .results = slots,
        .errors = errors,
        .completion_callback = completion_callback,
        .event_callback = event_callback,
        .worker_expect_stride = worker_expect_stride,
        .worker_expect_passed = worker_expect_passed,
        .worker_expect_failed = worker_expect_failed,
    };

    const worker_args = try allocator.alloc(BoolRootWorkerArgs, worker_count);
    defer allocator.free(worker_args);
    for (worker_args, 0..) |*args, worker_index| args.* = .{ .state = &state, .worker_index = worker_index };
    if (worker_count == 1) {
        boolRootWorker(&worker_args[0]);
    } else {
        const threads = try allocator.alloc(std.Thread, worker_count);
        defer allocator.free(threads);

        var spawned: usize = 0;
        var spawn_error: ?std.Thread.SpawnError = null;
        while (spawned < worker_count) : (spawned += 1) {
            threads[spawned] = std.Thread.spawn(.{ .stack_size = base.stack_budget.spawnStackSize() }, boolRootWorker, .{&worker_args[spawned]}) catch |err| {
                spawn_error = err;
                break;
            };
        }
        for (threads[0..spawned]) |thread| {
            thread.join();
        }
        if (spawn_error) |err| return err;
    }

    const results = try allocator.alloc(BoolRootEvalResult, calls.len);
    var result_len: usize = 0;
    errdefer deinitPartialBoolRootEvalResults(allocator, results, result_len);

    for (slots, errors) |*slot, maybe_error| {
        if (maybe_error) |err| return err;
        const result = slot.* orelse return error.Internal;
        results[result_len] = result;
        slot.* = null;
        result_len += 1;
    }

    const expect_counts = try allocator.alloc(ExpectCounts, total_expect_sites);
    @memset(expect_counts, .{});
    for (calls, results) |call, result| {
        for (result.expect_observations) |observation| {
            const counts = &expect_counts[call.expect_site_base + observation.site];
            counts.passed +|= observation.counts.passed;
            counts.failed +|= observation.counts.failed;
        }
    }

    return .{ .results = results, .expect_counts = expect_counts };
}

/// Compile and run one LIR module while aggregating its inline expects.
pub fn llvmEvalBoolRootsWithExpectSites(
    allocator: Allocator,
    store: *const lir.LirStore,
    layouts: *const LayoutStore,
    erased_capture_prefix: u32,
    roots: []const BoolRoot,
    expect_site_count: usize,
    opt: LlvmTestOpt,
) Error!BoolRootEvalBatch {
    const modules = [_]BoolRootModule{.{
        .store = store,
        .layouts = layouts,
        .erased_capture_prefix = erased_capture_prefix,
        .roots = roots,
        .expect_site_count = expect_site_count,
    }};
    return llvmEvalBoolRootModules(allocator, modules[0..], opt, .{});
}

/// All root partitions belong to one declared LIR program. Compile its union
/// once while retaining independent per-module inline-expect counters.
pub fn llvmEvalSharedBoolRootModules(
    allocator: Allocator,
    modules: []const BoolRootModule,
    opt: LlvmTestOpt,
    max_workers: ?usize,
    completion_callback: ?BoolRootCompletionCallback,
    event_callback: ?BoolRootEventCallback,
) Error!BoolRootEvalBatch {
    return llvmEvalBoolRootModules(allocator, modules, opt, .{
        .max_workers = max_workers,
        .completion_callback = completion_callback,
        .event_callback = event_callback,
        .ownership = .shared,
    });
}

fn validateSharedBoolRootModules(modules: []const BoolRootModule) Error!void {
    if (modules.len == 0) return error.Internal;
    const program = modules[0];
    for (modules[1..]) |module| {
        if (module.store != program.store or module.layouts != program.layouts or
            module.erased_capture_prefix != program.erased_capture_prefix or
            !std.meta.eql(module.static_data, program.static_data))
            return error.Internal;
    }
}

/// Options for `llvmEvalBoolRootModules`.
pub const LlvmBoolRootRunOptions = struct {
    max_workers: ?usize = null,
    completion_callback: ?BoolRootCompletionCallback = null,
    event_callback: ?BoolRootEventCallback = null,
    /// `.shared` when every module partitions the roots of one LIR program,
    /// which is then compiled once; `.independent` compiles each module.
    ownership: enum { independent, shared } = .independent,
};

/// Compile bool-returning test roots from lowered LIR modules via the LLVM
/// backend, load them as one in-process object, and run roots in parallel.
pub fn llvmEvalBoolRootModules(
    allocator: Allocator,
    modules: []const BoolRootModule,
    opt: LlvmTestOpt,
    options: LlvmBoolRootRunOptions,
) Error!BoolRootEvalBatch {
    const ownership = options.ownership;
    if (@import("builtin").target.os.tag == .freestanding) return error.LlvmBackendUnavailable;
    if (modules.len == 0) return error.LlvmBackendUnavailable;
    if (ownership == .shared) try validateSharedBoolRootModules(modules);
    const program_count = if (ownership == .shared) 1 else modules.len;
    const programs = modules[0..program_count];

    const llvm_compile = @import("llvm_compile");

    const static_data = @import("static_data");
    const images = try allocator.alloc(backend.StaticDataImage, program_count);
    defer allocator.free(images);
    const addresses = try allocator.alloc([]usize, program_count);
    defer allocator.free(addresses);
    var image_count: usize = 0;
    defer for (images[0..image_count], addresses[0..image_count]) |*image, values| {
        allocator.free(values);
        image.deinit();
    };
    for (programs, 0..) |module, index| {
        images[index] = backend.StaticDataImage.init(allocator, module.static_data.exports) catch |err| switch (err) {
            error.OutOfMemory => return error.OutOfMemory,
            else => return error.Internal,
        };
        addresses[index] = images[index].lirValueAddresses(allocator, module.static_data.value_count) catch |err| {
            images[index].deinit();
            return switch (err) {
                error.OutOfMemory => error.OutOfMemory,
                else => error.Internal,
            };
        };
        image_count += 1;
    }

    var bitcodes = try allocator.alloc(llvm_compile.MonoLlvmCodeGen.GenerateResult, program_count);
    var bitcode_len: usize = 0;
    defer {
        for (bitcodes[0..bitcode_len]) |*bitcode| {
            bitcode.deinit();
        }
        allocator.free(bitcodes);
    }

    var bitcode_slices = try allocator.alloc([]const u32, program_count);
    defer allocator.free(bitcode_slices);

    var total_roots: usize = 0;
    for (modules) |module| {
        total_roots += module.roots.len;
    }

    for (programs, 0..) |module, module_index| {
        var codegen = llvm_compile.MonoLlvmCodeGen.init(allocator, module.store);
        codegen.layout_store = module.layouts;
        codegen.static_data_addresses = addresses[module_index];
        codegen.proc_symbol_mode = .lir_symbol;
        const symbol_prefix = try std.fmt.allocPrint(allocator, "roc_test_module_{d}_", .{module_index});
        defer allocator.free(symbol_prefix);
        codegen.static_symbol_prefix = symbol_prefix;
        const static_procs = try static_data.collectReferencedProcs(allocator, module.static_data.exports);
        defer allocator.free(static_procs);
        const static_helpers = try static_data.collectRequiredRcHelpers(allocator, module.static_data.exports);
        defer allocator.free(static_helpers);
        codegen.static_data_procs = static_procs;
        codegen.static_data_rc_helpers = static_helpers;
        defer codegen.deinit();

        const partitions = if (ownership == .shared) modules else programs[module_index..][0..1];
        const entrypoint_count = if (ownership == .shared) total_roots else module.roots.len;
        const entrypoints = try allocator.alloc(llvm_compile.MonoLlvmCodeGen.Entrypoint, entrypoint_count);
        defer allocator.free(entrypoints);
        var entrypoint_index: usize = 0;
        for (partitions) |partition| for (partition.roots) |root| {
            entrypoints[entrypoint_index] = .{
                .symbol_name = root.symbol_name,
                .proc = root.proc,
                .arg_layouts = root.arg_layouts,
                .ret_layout = root.ret_layout,
            };
            entrypoint_index += 1;
        };

        const module_name = try std.fmt.allocPrint(allocator, "roc_test_module_{d}", .{module_index});
        defer allocator.free(module_name);
        bitcodes[bitcode_len] = try codegen.generateEntrypointModule(module_name, entrypoints);
        bitcode_slices[bitcode_len] = bitcodes[bitcode_len].bitcode;
        bitcode_len += 1;
    }

    var compile_options = try llvmCompileOptions(allocator, modules[0].layouts.targetUsize(), opt);
    defer compile_options.deinit(allocator);
    const object_bytes = try llvm_compile.compileBitcodeModulesToObject(
        allocator,
        std.Options.debug_io,
        bitcode_slices,
        compile_options.options,
    );
    defer allocator.free(object_bytes);

    var lib = object_image.load(allocator, object_bytes) catch |err| switch (err) {
        error.OutOfMemory => return error.OutOfMemory,
        error.UnsupportedObject,
        error.MalformedObject,
        error.UnsupportedRelocation,
        error.UndefinedSymbol,
        error.RelocationOutOfRange,
        error.MappingFailed,
        => return error.LlvmBackendUnavailable,
    };
    defer lib.deinit();

    // The library supplies the exact callable and drop-helper symbols named
    // by each module's frozen graph. Relocate before any root can execute.
    for (programs, images, 0..) |module, *image, module_index| {
        var functions = std.StringHashMap(usize).init(allocator);
        defer functions.deinit();
        for (module.static_data.exports) |data_export| for (data_export.relocations) |relocation| {
            if (relocation.kind != .function_pointer) continue;
            const name = try std.fmt.allocPrintSentinel(allocator, "roc_test_module_{d}_{s}", .{ module_index, relocation.target_symbol_name }, 0);
            defer allocator.free(name);
            const address = lib.lookup(*const anyopaque, name) orelse return error.LlvmBackendUnavailable;
            try functions.put(relocation.target_symbol_name, @intFromPtr(address));
        };
        const Resolver = struct {
            fn resolve(raw: ?*anyopaque, relocation: backend.StaticDataRelocation) ?usize {
                const map: *const std.StringHashMap(usize) = @ptrCast(@alignCast(raw.?));
                return map.get(relocation.target_symbol_name);
            }
        };
        image.resolveFunctionRelocations(.{ .context = &functions, .resolve = Resolver.resolve }) catch |err| switch (err) {
            error.OutOfMemory => return error.OutOfMemory,
            else => return error.Internal,
        };
    }

    const calls = try allocator.alloc(BoolRootCall, total_roots);
    defer allocator.free(calls);
    var call_index: usize = 0;
    var expect_site_base: usize = 0;
    for (modules) |module| {
        for (module.roots) |root| {
            calls[call_index] = .{
                .shape = .{ .layouts = module.layouts, .arg_layouts = root.arg_layouts, .ret_layout = root.ret_layout },
                .target = .{ .llvm = lib.lookup(LlvmBoolRootEntryFn, root.symbol_name) orelse return error.LlvmBackendUnavailable },
                .expect_site_base = expect_site_base,
                .expect_site_count = module.expect_site_count,
            };
            call_index += 1;
        }
        expect_site_base += module.expect_site_count;
    }

    return runBoolRootCalls(allocator, calls, options.max_workers, options.completion_callback, options.event_callback);
}

fn legacyInspectedRun(allocator: Allocator, comptime backend_kind: InspectedRun.Backend, lowered: *const LoweredProgram) Error!EvalRunResult {
    const result = try inspectedRunResult(allocator, backend_kind, lowered);
    result.deinitEvents(allocator);
    return switch (result.outcome) {
        .returned => |output| .{
            .output = output,
            .allocation_count = result.allocation_count,
        },
        .crashed => |message| {
            allocator.free(message);
            return error.Crash;
        },
    };
}

/// Execute an inspect-wrapped program, returning its semantic outcome and the
/// host events it produced in order.
pub fn inspectedRunResult(allocator: Allocator, comptime backend_kind: InspectedRun.Backend, lowered: *const LoweredProgram) Error!InspectedRun.Result {
    return try InspectedRun.run(allocator, backend_kind, .{
        .store = &lowered.view.store,
        .layouts = &lowered.view.layouts,
        // An image's program reserves no capture prefix; writing the image
        // checks that.
        .erased_capture_prefix = 0,
        .main_proc = lowered.mainProc(),
        .static_data = lowered.view.static_data,
        .static_data_value_count = lowered.view.static_data_value_count,
    }, switch (backend_kind) {
        .interpreter => .reject,
        .dev, .wasm, .llvm => {},
    });
}

/// Evaluate a lowered program via the LIR interpreter and return the output string.
pub fn lirInterpreterInspectedStr(allocator: Allocator, lowered: *const LoweredProgram) Error![]u8 {
    const result = try lirInterpreterStrWithStats(allocator, lowered);
    return result.output;
}

/// Evaluate via the LIR interpreter, returning output string and allocation count.
pub fn lirInterpreterStrWithStats(allocator: Allocator, lowered: *const LoweredProgram) Error!EvalRunResult {
    return legacyInspectedRun(allocator, .interpreter, lowered);
}

/// Abort classification for a differential interpreter run.
pub const InterpreterAbortKind = enum { crash, runtime_error, expect_err };

/// Abort record for a differential interpreter run.
pub const InterpreterAbort = struct {
    kind: InterpreterAbortKind,
    message: ?[]u8,
};

/// Final outcome of a differential interpreter run.
pub const InterpreterOutcome = union(enum) {
    output: []u8,
    aborted: InterpreterAbort,
};

/// Interpreter run transcript for differential harnesses: final outcome plus
/// host-observable events in execution order. All slices are owned by the
/// caller's allocator.
pub const InterpreterTranscript = struct {
    outcome: InterpreterOutcome,
    dbg_events: [][]u8,
    expect_failures: [][]u8,

    pub fn deinit(self: *InterpreterTranscript, allocator: Allocator) void {
        switch (self.outcome) {
            .output => |bytes| allocator.free(bytes),
            .aborted => |aborted| if (aborted.message) |msg| allocator.free(msg),
        }
        for (self.dbg_events) |bytes| allocator.free(bytes);
        allocator.free(self.dbg_events);
        for (self.expect_failures) |bytes| allocator.free(bytes);
        allocator.free(self.expect_failures);
    }
};

/// Evaluate via the LIR interpreter, returning the full transcript a
/// differential harness compares against an independent execution.
pub fn lirInterpreterTranscript(allocator: Allocator, lowered: *const LoweredProgram) Error!InterpreterTranscript {
    var runtime_env = RuntimeHostEnv.init(allocator);
    defer runtime_env.deinit();

    var static_data = try @import("interpreter_static_data.zig").InterpreterStaticData.init(allocator, lowered.view.static_data, lowered.view.static_data_value_count);
    defer static_data.deinit();
    var static_strings = try Interpreter.buildStaticStrings(allocator, &lowered.view.store);
    defer static_strings.deinit();

    var interp = try Interpreter.init(
        allocator,
        &lowered.view.store,
        &lowered.view.layouts,
        static_strings.view(),
        runtime_env.get_ops(),
    );
    defer interp.deinit();
    static_data.install(&interp);
    static_data.ownByInterpreter(&interp);

    const arg_layouts = try mainProcArgLayouts(allocator, lowered);
    defer allocator.free(arg_layouts);

    var outcome: InterpreterOutcome = undefined;
    var outcome_owned = true;
    errdefer if (outcome_owned) switch (outcome) {
        .output => |bytes| allocator.free(bytes),
        .aborted => |aborted| if (aborted.message) |msg| allocator.free(msg),
    };
    if (interp.eval(.{ .proc_id = lowered.mainProc(), .arg_layouts = arg_layouts })) |result| {
        const ret_layout = lowered.view.store.getProcSpecImmediate(lowered.mainProc()).ret_layout;
        outcome = .{ .output = try InspectedRun.copyReturnedRocStr(
            allocator,
            &lowered.view.layouts,
            ret_layout,
            result.value.ptr,
            null,
        ) };
    } else |err| switch (err) {
        error.OutOfMemory => return error.OutOfMemory,
        error.Crash => outcome = .{ .aborted = .{ .kind = .crash, .message = try allocator.dupe(u8, interp.getCrashMessage()) } },
        error.DivisionByZero => outcome = .{ .aborted = .{ .kind = .crash, .message = null } },
        error.RuntimeError => outcome = .{ .aborted = .{ .kind = .runtime_error, .message = null } },
        error.ExpectErr => {
            const message: ?[]u8 = if (interp.getExpectErrMessage()) |msg|
                try allocator.dupe(u8, msg)
            else
                null;
            outcome = .{ .aborted = .{ .kind = .expect_err, .message = message } };
        },
        error.UnsupportedHostedFunction, error.InvalidHostedFunctionSignature => base.invariant("eval helper invariant violated: interpreter transcript evaluation reported {s}", .{@errorName(err)}),
    }

    var dbg_list = std.ArrayList([]u8).empty;
    errdefer {
        for (dbg_list.items) |bytes| allocator.free(bytes);
        dbg_list.deinit(allocator);
    }
    var expect_list = std.ArrayList([]u8).empty;
    errdefer {
        for (expect_list.items) |bytes| allocator.free(bytes);
        expect_list.deinit(allocator);
    }
    for (runtime_env.events.items) |event| switch (event) {
        .dbg => |bytes| try dbg_list.append(allocator, try allocator.dupe(u8, bytes)),
        .expect_failed => |bytes| try expect_list.append(allocator, try allocator.dupe(u8, bytes)),
        .crashed => {},
        .effect => base.invariant("eval helper invariant violated: interpreter transcript recorded a hosted effect event", .{}),
    };

    const dbg_events = try dbg_list.toOwnedSlice(allocator);
    errdefer {
        for (dbg_events) |bytes| allocator.free(bytes);
        allocator.free(dbg_events);
    }
    const expect_failures = try expect_list.toOwnedSlice(allocator);
    outcome_owned = false;
    return .{
        .outcome = outcome,
        .dbg_events = dbg_events,
        .expect_failures = expect_failures,
    };
}

/// Evaluate a lowered program via the dev JIT backend and return the output string.
pub fn devEvaluatorInspectedStr(allocator: Allocator, lowered: *const LoweredProgram) Error![]u8 {
    const result = try devEvaluatorStrWithStats(allocator, lowered);
    return result.output;
}

/// Evaluate via the dev JIT backend, returning output string and allocation count.
pub fn devEvaluatorStrWithStats(allocator: Allocator, lowered: *const LoweredProgram) Error!EvalRunResult {
    return legacyInspectedRun(allocator, .dev, lowered);
}

/// Evaluate a lowered program via the LLVM backend and return the output string.
pub fn llvmEvaluatorInspectedStr(allocator: Allocator, lowered: *const LoweredProgram) Error![]u8 {
    const result = try legacyInspectedRun(allocator, .llvm, lowered);
    return result.output;
}

/// Evaluate a lowered program via the wasm backend and return the output string.
pub fn wasmEvaluatorInspectedStr(allocator: Allocator, lowered: *const LoweredProgram) Error![]u8 {
    const result = try wasmEvaluatorStrWithStats(allocator, lowered);
    return result.output;
}

/// Evaluate via the wasm backend, returning output string and allocation count.
pub fn wasmEvaluatorStrWithStats(allocator: Allocator, lowered: *const LoweredProgram) Error!EvalRunResult {
    return legacyInspectedRun(allocator, .wasm, lowered);
}

/// The wasm module the wasm backend runs for `lowered`, with its bodies
/// generated on `executor`. The caller owns the returned bytes.
pub fn wasmModuleBytes(allocator: Allocator, lowered: *const LoweredProgram, executor: ?base.post_check_task_executor.Executor) Error![]u8 {
    var program = wasmProgram(lowered);
    program.post_check_executor = executor;
    const result = InspectedRun.generateWasmModule(allocator, program, .default) catch |err| return switch (err) {
        error.OutOfMemory => error.OutOfMemory,
        error.Internal, error.WasmExecFailed => error.Internal,
    };
    return result.wasm_bytes;
}

fn wasmProgram(lowered: *const LoweredProgram) InspectedRun.Program {
    return .{
        .store = &lowered.view.store,
        .layouts = &lowered.view.layouts,
        // An image's program reserves no capture prefix; writing the image
        // checks that.
        .erased_capture_prefix = 0,
        .main_proc = lowered.mainProc(),
        .static_data = lowered.view.static_data,
        .static_data_value_count = lowered.view.static_data_value_count,
    };
}

/// Evaluate via the wasm backend at `cpu_level`.
pub fn wasmRunAt(allocator: Allocator, lowered: *const LoweredProgram, cpu_level: roc_target.CpuLevel) Error!EvalRunResult {
    const result = try InspectedRun.runWasmAt(allocator, wasmProgram(lowered), cpu_level);
    result.deinitEvents(allocator);
    return switch (result.outcome) {
        .returned => |output| .{
            .output = output,
            .allocation_count = result.allocation_count,
        },
        .crashed => |message| {
            allocator.free(message);
            return error.Crash;
        },
    };
}

test "devEvalSharedBoolRootModulesWithOptions engages MachIR iff optimize_native is set" {
    if (comptime !backend.host_lir_codegen_available) return error.SkipZigTest;

    const allocator = std.testing.allocator;
    var store = lir.LirStore.init(allocator);
    defer store.deinit();
    var layouts = try LayoutStore.init(allocator, .u64);
    defer layouts.deinit();

    // Build a minimal `.roc` procedure returning `Bool` (`true`).
    const result_local = try store.addLocal(.{ .layout_idx = .bool });
    const ret_stmt = try store.addCFStmt(.{ .ret = .{ .value = result_local } }, .test_fixture);
    const body_stmt = try store.addCFStmt(.{ .assign_literal = .{
        .target = result_local,
        .value = .{ .i64_literal = .{ .value = 1, .layout_idx = .bool } },
        .next = ret_stmt,
    } }, .test_fixture);
    const empty_args = try store.addLocalSpan(&.{});
    const proc_id = try store.addProcSpec(.{
        .name = store.freshSyntheticSymbol(),
        .identity = lir.LIR.ProcIdentity.forTest(1),
        .args = empty_args,
        .body = .some(body_stmt),
        .ret_layout = .bool,
        .abi = .roc,
    }, .none);

    const roots = [_]BoolRoot{.{
        .symbol_name = "roc_test_opt_native_root",
        .proc = proc_id,
        .arg_layouts = &.{},
        .ret_layout = .bool,
    }};
    const module = BoolRootModule{
        .store = &store,
        .layouts = &layouts,
        .erased_capture_prefix = 0,
        .roots = &roots,
    };

    var dev_timing = DevBoolRootTiming.init(std.testing.io);
    var dev_batch = try devEvalSharedBoolRootModulesWithOptions(allocator, &.{module}, &dev_timing, 1, .{ .optimize_native = false });
    defer dev_batch.deinit(allocator);
    try std.testing.expectEqual(@as(usize, 1), dev_batch.results.len);
    try std.testing.expectEqual(BoolRootEvalOutcome{ .passed = true }, dev_batch.results[0].outcome);
    try std.testing.expectEqual(@as(u64, 0), dev_timing.snapshot().mach_ir_procedures);

    var native_timing = DevBoolRootTiming.init(std.testing.io);
    var native_batch = try devEvalSharedBoolRootModulesWithOptions(allocator, &.{module}, &native_timing, 1, .{ .optimize_native = true });
    defer native_batch.deinit(allocator);
    try std.testing.expectEqual(@as(usize, 1), native_batch.results.len);
    try std.testing.expectEqual(BoolRootEvalOutcome{ .passed = true }, native_batch.results[0].outcome);
    try std.testing.expect(native_timing.snapshot().mach_ir_procedures > 0);
}

test "Stage 1B.2: real Roc scoped-arena program matches across interpreter, dev, wasm, and llvm with zero leaks" {
    const allocator = std.testing.allocator;
    const io = std.testing.io;

    const expr_source =
        \\{
        \\    Tree := [Leaf, Node(Tree, Tree)]
        \\
        \\    make_tree : U64 -> Tree
        \\    make_tree = |depth| {
        \\        if depth == 0 {
        \\            Tree.Leaf
        \\        } else {
        \\            Tree.Node(make_tree(depth - 1), make_tree(depth - 1))
        \\        }
        \\    }
        \\
        \\    check_tree : Tree -> U64
        \\    check_tree = |tree| match tree {
        \\        Leaf => 1
        \\        Node(l, r) => 1 + check_tree(l) + check_tree(r)
        \\    }
        \\
        \\    run_trees : U64, U64 -> U64
        \\    run_trees = |iters, depth| {
        \\        var $acc = 0.U64
        \\        var $i = 0.U64
        \\        while $i < iters {
        \\            t = make_tree(depth)
        \\            $acc = $acc + check_tree(t)
        \\            $i = $i + 1
        \\        }
        \\        $acc
        \\    }
        \\
        \\    local_scratch : U64 -> U64
        \\    local_scratch = |n| {
        \\        b = Box.box(n + 5)
        \\        xs = [1.U64, 2.U64, 3.U64, n]
        \\        buf : List(U64)
        \\        buf = List.with_capacity(64)
        \\        s = Str.with_capacity(64)
        \\        Box.unbox(b) + List.len(xs) + List.len(buf) + Str.count_utf8_bytes(s)
        \\    }
        \\
        \\    iters = {
        \\        dbg 8.U64
        \\        8.U64
        \\    }
        \\    depth = {
        \\        dbg 5.U64
        \\        5.U64
        \\    }
        \\    n = {
        \\        dbg 10.U64
        \\        10.U64
        \\    }
        \\    run_trees(iters, depth) + local_scratch(n)
        \\}
    ;

    var baseline = try compileInspectedProgramWithOptions(allocator, io, .expr, expr_source, &.{}, .{
        .enable_scoped_arenas = false,
        .wasm = .skip,
    });
    defer baseline.deinit(allocator);
    try std.testing.expect(!try parsedResourcesHaveErrorDiagnostics(allocator, &baseline.resources));

    var arena_prog = try compileInspectedProgramWithOptions(allocator, io, .expr, expr_source, &.{}, .{
        .enable_scoped_arenas = true,
        .wasm = .lower,
    });
    defer arena_prog.deinit(allocator);
    try std.testing.expect(!try parsedResourcesHaveErrorDiagnostics(allocator, &arena_prog.resources));

    var saw_arena_stmt = false;
    var saw_non_heap_alloc = false;
    const arena_store = &arena_prog.lowered.view.store;
    for (0..arena_store.cfStmtCount()) |idx| {
        const stmt = arena_store.getCFStmt(@fromBackingInt(@as(u32, @intCast(idx))));
        if (stmt == .arena_enter or stmt == .arena_exit) {
            saw_arena_stmt = true;
        } else if (stmt == .assign_low_level) {
            if (arena_store.stmtRowOrDefault(stmt.assign_low_level.extra).alloc_storage != .heap) {
                saw_non_heap_alloc = true;
            }
        } else if (stmt == .assign_list) {
            if (stmt.assign_list.storage != .heap) saw_non_heap_alloc = true;
        }
    }
    try std.testing.expect(saw_arena_stmt);
    try std.testing.expect(saw_non_heap_alloc);

    const runProgram = struct {
        fn exec(
            alloc: Allocator,
            comptime backend_kind: InspectedRun.Backend,
            lowered: *const LoweredProgram,
        ) (Error || error{TestUnexpectedResult})![]u8 {
            const program: InspectedRun.Program = .{
                .store = &lowered.view.store,
                .layouts = &lowered.view.layouts,
                .erased_capture_prefix = 0,
                .main_proc = lowered.mainProc(),
                .static_data = lowered.view.static_data,
                .static_data_value_count = lowered.view.static_data_value_count,
            };
            var res = try InspectedRun.run(alloc, backend_kind, program, if (backend_kind == .interpreter) .reject else {});
            defer res.deinit(alloc);
            return switch (res.outcome) {
                .returned => |bytes| try alloc.dupe(u8, bytes),
                .crashed => return error.TestUnexpectedResult,
            };
        }
    }.exec;

    const expected = try runProgram(allocator, .interpreter, &baseline.lowered);
    defer allocator.free(expected);
    try std.testing.expectEqualStrings("523", expected);

    // Interpreter
    {
        const actual = try runProgram(allocator, .interpreter, &arena_prog.lowered);
        defer allocator.free(actual);
        try std.testing.expectEqualStrings(expected, actual);
    }
    // Dev
    if (backend.host_lir_codegen_available) {
        const actual = try runProgram(allocator, .dev, &arena_prog.lowered);
        defer allocator.free(actual);
        try std.testing.expectEqualStrings(expected, actual);
    }
    // Wasm (live Bytebox execution with real wasm32_builtins!)
    {
        const actual = try runProgram(allocator, .wasm, &arena_prog.wasm_lowered.?);
        defer allocator.free(actual);
        try std.testing.expectEqualStrings(expected, actual);
    }
    // LLVM (live compiled dylib linked with real LLVM bitcode!)
    if (builtin.target.os.tag != .freestanding) {
        const actual = try runProgram(allocator, .llvm, &arena_prog.lowered);
        defer allocator.free(actual);
        try std.testing.expectEqualStrings(expected, actual);
    }
}

test "Stage 1B.4: TRMC binary_trees promotes make_tree and read-only check_tree across all backends" {
    const allocator = std.testing.allocator;
    const io = std.testing.io;

    // Pure recursive ADT benchmark shape (no scratch containers): tests TRMC pointer ops,
    // immortal `.static_data` Leaf, long-lived proc-scoped tree + inner loop-reset trees,
    // and read-only RC-elided `check_tree` specialization end-to-end.
    const expr_source =
        \\{
        \\    Tree := [Leaf, Node(Tree, U64, Tree)]
        \\
        \\    make_tree : U64, U64 -> Tree
        \\    make_tree = |depth, item| {
        \\        if depth == 0 {
        \\            Tree.Leaf
        \\        } else {
        \\            Tree.Node(make_tree(depth - 1, item), item, make_tree(depth - 1, item + 1))
        \\        }
        \\    }
        \\
        \\    check_tree : Tree -> U64
        \\    check_tree = |tree| match tree {
        \\        Leaf => 1
        \\        Node(l, item, r) => item + check_tree(l) + check_tree(r)
        \\    }
        \\
        \\    run_bench : U64, U64 -> U64
        \\    run_bench = |iters, depth| {
        \\        long_lived = make_tree(depth, 1)
        \\        var $acc = 0.U64
        \\        var $i = 0.U64
        \\        while $i < iters {
        \\            t = make_tree(depth, $i + 1)
        \\            $acc = $acc + check_tree(t)
        \\            $i = $i + 1
        \\        }
        \\        $acc + check_tree(long_lived)
        \\    }
        \\
        \\    iters = {
        \\        dbg 6.U64
        \\        6.U64
        \\    }
        \\    depth = {
        \\        dbg 5.U64
        \\        5.U64
        \\    }
        \\    run_bench(iters, depth)
        \\}
    ;

    var baseline = try compileInspectedProgramWithOptions(allocator, io, .expr, expr_source, &.{}, .{
        .enable_scoped_arenas = false,
        .wasm = .skip,
    });
    defer baseline.deinit(allocator);
    try std.testing.expect(!try parsedResourcesHaveErrorDiagnostics(allocator, &baseline.resources));

    var arena_prog = try compileInspectedProgramWithOptions(allocator, io, .expr, expr_source, &.{}, .{
        .enable_scoped_arenas = true,
        .wasm = .lower,
    });
    defer arena_prog.deinit(allocator);
    try std.testing.expect(!try parsedResourcesHaveErrorDiagnostics(allocator, &arena_prog.resources));

    const arena_store = &arena_prog.lowered.view.store;
    var saw_caller_arena_proc = false;
    var saw_pass_arena_call = false;
    var saw_loop_reset = false;
    var saw_readonly_clone = false;
    for (0..arena_store.procSpecCount()) |pi| {
        const pid: lir.LIR.LirProcSpecId = @fromBackingInt(@as(u32, @intCast(pi)));
        const spec = arena_store.getProcSpec(pid);
        const info = arena_store.procArenaInfo(pid);
        if (info.takes_caller_arena) saw_caller_arena_proc = true;
        if (!info.takes_caller_arena and info.mark_count == 0 and spec.body.get() != null) {
            var walk = try lir.BodyClone.ReachableStmts.initWithAllocator(arena_store, spec.body.get().?, allocator);
            defer walk.deinit();
            var has_rc = false;
            var has_unbox = false;
            while (try walk.next()) |sid| {
                switch (arena_store.getCFStmt(sid)) {
                    .incref, .decref, .decref_if_initialized, .free => has_rc = true,
                    .assign_low_level => |ll| {
                        if (ll.op == .box_unbox_borrowed) has_unbox = true;
                    },
                    .init_uninitialized, .assign_ref, .assign_literal, .assign_call, .assign_call_erased, .assign_packed_erased_fn, .assign_list, .assign_struct, .assign_tag, .store_struct, .store_tag, .set_local, .debug, .expect, .expect_err, .runtime_error, .comptime_exhaustiveness_failed, .arena_enter, .arena_exit, .switch_stmt, .switch_initialized_payload, .str_match, .str_match_set, .join, .jump, .ret, .crash, .dyn => {},
                }
            }
            if (has_unbox and !has_rc) saw_readonly_clone = true;
        }
    }
    for (0..arena_store.cfStmtCount()) |idx| {
        const stmt = arena_store.getCFStmt(@fromBackingInt(@as(u32, @intCast(idx))));
        switch (stmt) {
            .assign_call => |ac| {
                if (arena_store.stmtRowOrDefault(ac.extra).pass_arena) saw_pass_arena_call = true;
            },
            .arena_exit => |ax| {
                if (ax.mode == .reset_retaining_first_slab) saw_loop_reset = true;
            },
            .init_uninitialized, .assign_ref, .assign_literal, .assign_call_erased, .assign_packed_erased_fn, .assign_low_level, .assign_list, .assign_struct, .assign_tag, .store_struct, .store_tag, .set_local, .debug, .expect, .expect_err, .runtime_error, .comptime_exhaustiveness_failed, .incref, .decref, .decref_if_initialized, .free, .arena_enter, .switch_stmt, .switch_initialized_payload, .str_match, .str_match_set, .join, .jump, .ret, .crash, .dyn => {},
        }
    }
    try std.testing.expect(saw_caller_arena_proc);
    try std.testing.expect(saw_pass_arena_call);
    try std.testing.expect(saw_loop_reset);
    try std.testing.expect(saw_readonly_clone);

    const runProgram = struct {
        fn exec(
            alloc: Allocator,
            comptime backend_kind: InspectedRun.Backend,
            lowered: *const LoweredProgram,
        ) (Error || error{TestUnexpectedResult})![]u8 {
            const program: InspectedRun.Program = .{
                .store = &lowered.view.store,
                .layouts = &lowered.view.layouts,
                .erased_capture_prefix = 0,
                .main_proc = lowered.mainProc(),
                .static_data = lowered.view.static_data,
                .static_data_value_count = lowered.view.static_data_value_count,
            };
            var res = try InspectedRun.run(alloc, backend_kind, program, if (backend_kind == .interpreter) .reject else {});
            defer res.deinit(alloc);
            return switch (res.outcome) {
                .returned => |bytes| try alloc.dupe(u8, bytes),
                .crashed => return error.TestUnexpectedResult,
            };
        }
    }.exec;

    const expected = try runProgram(allocator, .interpreter, &baseline.lowered);
    defer allocator.free(expected);

    // Interpreter
    {
        const actual = try runProgram(allocator, .interpreter, &arena_prog.lowered);
        defer allocator.free(actual);
        try std.testing.expectEqualStrings(expected, actual);
    }
    // Dev
    if (backend.host_lir_codegen_available) {
        const actual = try runProgram(allocator, .dev, &arena_prog.lowered);
        defer allocator.free(actual);
        try std.testing.expectEqualStrings(expected, actual);
    }
    // Wasm
    {
        const actual = try runProgram(allocator, .wasm, &arena_prog.wasm_lowered.?);
        defer allocator.free(actual);
        try std.testing.expectEqualStrings(expected, actual);
    }
    // LLVM
    if (builtin.target.os.tag != .freestanding) {
        const actual = try runProgram(allocator, .llvm, &arena_prog.lowered);
        defer allocator.free(actual);
        try std.testing.expectEqualStrings(expected, actual);
    }
}

test "Stage 2B.1a: real Roc U64 checked_add sum and U32 in-place map auto-vectorize and match across all backends" {
    const allocator = std.testing.allocator;
    const io = std.testing.io;

    const expr_source =
        \\{
        \\    sum_u64 : List(U64) -> U64
        \\    sum_u64 = |xs| {
        \\        var $total = 0.U64
        \\        var $rep = 0.U64
        \\        while $rep < 3 {
        \\            var $j = 0.U64
        \\            len = List.len(xs)
        \\            while $j < len {
        \\                v = match List.get(xs, $j) { Ok(x) => x, Err(_) => 0 }
        \\                $total = $total + v
        \\                $j = $j + 1
        \\            }
        \\            $rep = $rep + 1
        \\        }
        \\        $total
        \\    }
        \\
        \\    map_u32 : List(U32) -> U32
        \\    map_u32 = |xs| {
        \\        var $ys = xs
        \\        var $j = 0.U64
        \\        len = List.len($ys)
        \\        while $j < len {
        \\            v = match List.get($ys, $j) { Ok(x) => x, Err(_) => 0.U32 }
        \\            $ys = match List.set($ys, $j, v.times_wrap(3.U32).plus_wrap(7.U32)) { Ok(nx) => nx, Err(_) => $ys }
        \\            $j = $j + 1
        \\        }
        \\        var $acc = 0.U32
        \\        var $k = 0.U64
        \\        len2 = List.len($ys)
        \\        while $k < len2 {
        \\            v = match List.get($ys, $k) { Ok(x) => x, Err(_) => 0.U32 }
        \\            $acc = $acc.plus_wrap(v)
        \\            $k = $k + 1
        \\        }
        \\        $acc
        \\    }
        \\
        \\    n = {
        \\        dbg 35.U64
        \\        35.U64
        \\    }
        \\    var $xs64 = List.with_capacity(n)
        \\    var $xs32 = List.with_capacity(n)
        \\    var $i = 0.U64
        \\    while $i < n {
        \\        $xs64 = List.append($xs64, ($i * 7 + 3) % 1024)
        \\        $xs32 = List.append($xs32, (($i * 11 + 5) % 997).to_u32_wrap())
        \\        $i = $i + 1
        \\    }
        \\    sum_u64($xs64) + map_u32($xs32).to_u64()
        \\}
    ;

    var baseline = try compileInspectedProgramWithOptions(allocator, io, .expr, expr_source, &.{}, .{
        .prove_ranges = true,
        .inline_mode = .wrappers_and_small,
        .enable_loop_interchange = false,
        .enable_loop_vectorize = false,
        .wasm = .skip,
    });
    defer baseline.deinit(allocator);
    try std.testing.expect(!try parsedResourcesHaveErrorDiagnostics(allocator, &baseline.resources));

    var vec_prog = try compileInspectedProgramWithOptions(allocator, io, .expr, expr_source, &.{}, .{
        .prove_ranges = true,
        .inline_mode = .wrappers_and_small,
        .enable_loop_interchange = true,
        .enable_loop_vectorize = true,
        .enable_scoped_arenas = true,
        .sink_pure = true,
        .native_opt_flags = true,
        .wasm = .lower,
    });
    defer vec_prog.deinit(allocator);
    try std.testing.expect(!try parsedResourcesHaveErrorDiagnostics(allocator, &vec_prog.resources));

    const vec_store = &vec_prog.lowered.view.store;
    var saw_simd_load = false;
    var saw_simd_gt = false;
    var saw_simd_bitmask = false;
    var saw_simd_store_in_place = false;
    for (0..vec_store.cfStmtCount()) |idx| {
        const stmt = vec_store.getCFStmt(@fromBackingInt(@as(u32, @intCast(idx))));
        if (stmt == .assign_low_level) {
            const op = stmt.assign_low_level.op;
            if (op == .simd_load_16_unchecked) {
                saw_simd_load = true;
            } else if (op == .simd_gt_lanes) {
                saw_simd_gt = true;
            } else if (op == .simd_bitmask) {
                saw_simd_bitmask = true;
            } else if (op == .simd_store_16_in_place_unchecked) {
                saw_simd_store_in_place = true;
            }
        }
    }
    try std.testing.expect(saw_simd_load);
    try std.testing.expect(saw_simd_gt);
    try std.testing.expect(saw_simd_bitmask);
    try std.testing.expect(saw_simd_store_in_place);

    const runProgram = struct {
        fn exec(
            alloc: Allocator,
            comptime backend_kind: InspectedRun.Backend,
            lowered: *const LoweredProgram,
        ) (Error || error{TestUnexpectedResult})![]u8 {
            const program: InspectedRun.Program = .{
                .store = &lowered.view.store,
                .layouts = &lowered.view.layouts,
                .erased_capture_prefix = 0,
                .main_proc = lowered.mainProc(),
                .static_data = lowered.view.static_data,
                .static_data_value_count = lowered.view.static_data_value_count,
            };
            var res = try InspectedRun.run(alloc, backend_kind, program, if (backend_kind == .interpreter) .reject else {});
            defer res.deinit(alloc);
            return switch (res.outcome) {
                .returned => |bytes| try alloc.dupe(u8, bytes),
                .crashed => return error.TestUnexpectedResult,
            };
        }
    }.exec;

    const expected = try runProgram(allocator, .interpreter, &baseline.lowered);
    defer allocator.free(expected);

    // Interpreter
    {
        const actual = try runProgram(allocator, .interpreter, &vec_prog.lowered);
        defer allocator.free(actual);
        try std.testing.expectEqualStrings(expected, actual);
    }
    // Dev
    if (backend.host_lir_codegen_available) {
        const actual = try runProgram(allocator, .dev, &vec_prog.lowered);
        defer allocator.free(actual);
        try std.testing.expectEqualStrings(expected, actual);
    }
    // Wasm (live Bytebox)
    {
        const actual = try runProgram(allocator, .wasm, &vec_prog.wasm_lowered.?);
        defer allocator.free(actual);
        try std.testing.expectEqualStrings(expected, actual);
    }
    // LLVM (live compiled dylib)
    if (builtin.target.os.tag != .freestanding) {
        const actual = try runProgram(allocator, .llvm, &vec_prog.lowered);
        defer allocator.free(actual);
        try std.testing.expectEqualStrings(expected, actual);
    }

    // Also verify guarded unsigned U64 checked_add overflow triggers exact crash replay
    // on all live backends when the vectorized loop detects a lane wrap.
    const ovf_source =
        \\{
        \\    sum_u64 : List(U64) -> U64
        \\    sum_u64 = |xs| {
        \\        var $total = 0.U64
        \\        var $rep = 0.U64
        \\        while $rep < 3 {
        \\            var $j = 0.U64
        \\            len = List.len(xs)
        \\            while $j < len {
        \\                v = match List.get(xs, $j) { Ok(x) => x, Err(_) => 0 }
        \\                $total = $total + v
        \\                $j = $j + 1
        \\            }
        \\            $rep = $rep + 1
        \\        }
        \\        $total
        \\    }
        \\    n = {
        \\        dbg 8.U64
        \\        8.U64
        \\    }
        \\    var $xs = List.with_capacity(n)
        \\    var $i = 0.U64
        \\    while $i < n {
        \\        $xs = List.append($xs, 10000000000000000000.U64)
        \\        $i = $i + 1
        \\    }
        \\    sum_u64($xs)
        \\}
    ;
    var ovf_prog = try compileInspectedProgramWithOptions(allocator, io, .expr, ovf_source, &.{}, .{
        .prove_ranges = true,
        .inline_mode = .wrappers_and_small,
        .enable_loop_interchange = true,
        .enable_loop_vectorize = true,
        .enable_scoped_arenas = true,
        .sink_pure = true,
        .native_opt_flags = true,
        .wasm = .lower,
    });
    defer ovf_prog.deinit(allocator);
    try std.testing.expect(!try parsedResourcesHaveErrorDiagnostics(allocator, &ovf_prog.resources));
    {
        const ovf_store = &ovf_prog.lowered.view.store;
        var ovf_saw_simd_load = false;
        var ovf_saw_simd_gt = false;
        for (0..ovf_store.cfStmtCount()) |idx| {
            const stmt = ovf_store.getCFStmt(@fromBackingInt(@as(u32, @intCast(idx))));
            if (stmt == .assign_low_level) {
                if (stmt.assign_low_level.op == .simd_load_16_unchecked) ovf_saw_simd_load = true;
                if (stmt.assign_low_level.op == .simd_gt_lanes) ovf_saw_simd_gt = true;
            }
        }
        try std.testing.expect(ovf_saw_simd_load);
        try std.testing.expect(ovf_saw_simd_gt);
    }

    const expectCrash = struct {
        fn check(alloc: Allocator, comptime backend_kind: InspectedRun.Backend, lowered: *const LoweredProgram) (Error || error{TestUnexpectedResult})!void {
            const program: InspectedRun.Program = .{
                .store = &lowered.view.store,
                .layouts = &lowered.view.layouts,
                .erased_capture_prefix = 0,
                .main_proc = lowered.mainProc(),
                .static_data = lowered.view.static_data,
                .static_data_value_count = lowered.view.static_data_value_count,
            };
            var res = try InspectedRun.run(alloc, backend_kind, program, if (backend_kind == .interpreter) .reject else {});
            defer res.deinit(alloc);
            try std.testing.expect(res.outcome == .crashed);
        }
    }.check;

    try expectCrash(allocator, .interpreter, &ovf_prog.lowered);
    if (backend.host_lir_codegen_available) {
        try expectCrash(allocator, .dev, &ovf_prog.lowered);
    }
    try expectCrash(allocator, .wasm, &ovf_prog.wasm_lowered.?);
    if (builtin.target.os.tag != .freestanding) {
        try expectCrash(allocator, .llvm, &ovf_prog.lowered);
    }
}

test "Stage 2B.1a: list_sum_200m exact --opt=native pipeline auto-vectorizes" {
    const allocator = std.testing.allocator;
    const io = std.testing.io;

    const expr_source =
        \\{
        \\    run = |input| {
        \\        n = 35.U64 + Str.count_utf8_bytes(input)
        \\        var $xs = List.with_capacity(n)
        \\        var $i = 0.U64
        \\        while $i < n {
        \\            $xs = List.append($xs, ($i * 7 + 3) % 1024)
        \\            $i = $i + 1
        \\        }
        \\        var $total = 0.U64
        \\        var $rep = 0.U64
        \\        while $rep < 3 {
        \\            var $j = 0.U64
        \\            len = List.len($xs)
        \\            while $j < len {
        \\                v = match List.get($xs, $j) { Ok(x) => x, Err(_) => 0 }
        \\                $total = $total + v
        \\                $j = $j + 1
        \\            }
        \\            $rep = $rep + 1
        \\        }
        \\        $total
        \\    }
        \\    s = {
        \\        dbg "ab"
        \\        "ab"
        \\    }
        \\    run(s)
        \\}
    ;
    var prog = try compileInspectedProgramWithOptions(allocator, io, .expr, expr_source, &.{}, .{
        .prove_ranges = true,
        .inline_mode = .wrappers_and_small,
        .enable_loop_interchange = true,
        .enable_loop_vectorize = true,
        .enable_scoped_arenas = true,
        .sink_pure = true,
        .native_opt_flags = true,
        .wasm = .skip,
    });
    defer prog.deinit(allocator);
    try std.testing.expect(!try parsedResourcesHaveErrorDiagnostics(allocator, &prog.resources));

    const store = &prog.lowered.view.store;
    var saw_simd_load = false;
    var saw_simd_gt = false;
    for (0..store.cfStmtCount()) |idx| {
        const stmt = store.getCFStmt(@fromBackingInt(@as(u32, @intCast(idx))));
        if (stmt == .assign_low_level) {
            if (stmt.assign_low_level.op == .simd_load_16_unchecked) saw_simd_load = true;
            if (stmt.assign_low_level.op == .simd_gt_lanes) saw_simd_gt = true;
        }
    }
    try std.testing.expect(saw_simd_load);
    try std.testing.expect(saw_simd_gt);
}

test "Stage 2B.1b: real Roc F64 and F32 elementwise maps auto-vectorize and float reductions stay scalar" {
    const allocator = std.testing.allocator;
    const io = std.testing.io;

    const expr_source =
        \\{
        \\    map_f64 : List(F64) -> F64
        \\    map_f64 = |xs| {
        \\        var $ys = xs
        \\        var $j = 0.U64
        \\        len = List.len($ys)
        \\        while $j < len {
        \\            v = match List.get($ys, $j) { Ok(x) => x, Err(_) => 0.0.F64 }
        \\            out = F64.abs(F64.negate(v * 2.5.F64 + 1.25.F64) - 0.5.F64) / 2.0.F64
        \\            $ys = match List.set($ys, $j, out) { Ok(nx) => nx, Err(_) => $ys }
        \\            $j = $j + 1
        \\        }
        \\        var $acc = 0.0.F64
        \\        var $k = 0.U64
        \\        len2 = List.len($ys)
        \\        while $k < len2 {
        \\            v = match List.get($ys, $k) { Ok(x) => x, Err(_) => 0.0.F64 }
        \\            $acc = $acc + v
        \\            $k = $k + 1
        \\        }
        \\        $acc
        \\    }
        \\
        \\    map_f32 : List(F32) -> F32
        \\    map_f32 = |xs| {
        \\        var $ys = xs
        \\        var $j = 0.U64
        \\        len = List.len($ys)
        \\        while $j < len {
        \\            v = match List.get($ys, $j) { Ok(x) => x, Err(_) => 0.0.F32 }
        \\            out = F32.abs(F32.negate(v * 1.5.F32 - 0.75.F32) + 2.0.F32) / 4.0.F32
        \\            $ys = match List.set($ys, $j, out) { Ok(nx) => nx, Err(_) => $ys }
        \\            $j = $j + 1
        \\        }
        \\        var $acc = 0.0.F32
        \\        var $k = 0.U64
        \\        len2 = List.len($ys)
        \\        while $k < len2 {
        \\            v = match List.get($ys, $k) { Ok(x) => x, Err(_) => 0.0.F32 }
        \\            $acc = $acc + v
        \\            $k = $k + 1
        \\        }
        \\        $acc
        \\    }
        \\
        \\    n = {
        \\        dbg 19.U64
        \\        19.U64
        \\    }
        \\    var $xs64 = List.with_capacity(n)
        \\    var $xs32 = List.with_capacity(n)
        \\    var $i = 0.U64
        \\    while $i < n {
        \\        s = $i.to_f64() - 9.0.F64
        \\        $xs64 = List.append($xs64, s * 0.5.F64)
        \\        $xs32 = List.append($xs32, ($i.to_f32() - 7.0.F32) * 0.25.F32)
        \\        $i = $i + 1
        \\    }
        \\    map_f64($xs64) + map_f32($xs32).to_f64()
        \\}
    ;

    var baseline = try compileInspectedProgramWithOptions(allocator, io, .expr, expr_source, &.{}, .{
        .prove_ranges = true,
        .inline_mode = .wrappers_and_small,
        .enable_loop_interchange = false,
        .enable_loop_vectorize = false,
        .native_opt_flags = true,
        .wasm = .skip,
    });
    defer baseline.deinit(allocator);
    try std.testing.expect(!try parsedResourcesHaveErrorDiagnostics(allocator, &baseline.resources));

    var vec_prog = try compileInspectedProgramWithOptions(allocator, io, .expr, expr_source, &.{}, .{
        .prove_ranges = true,
        .inline_mode = .wrappers_and_small,
        .enable_loop_interchange = true,
        .enable_loop_vectorize = true,
        .enable_scoped_arenas = true,
        .sink_pure = true,
        .native_opt_flags = true,
        .wasm = .lower,
    });
    defer vec_prog.deinit(allocator);
    try std.testing.expect(!try parsedResourcesHaveErrorDiagnostics(allocator, &vec_prog.resources));

    const vec_store = &vec_prog.lowered.view.store;
    var saw_simd_load = false;
    var saw_simd_store = false;
    var saw_fadd = false;
    var saw_fsub = false;
    var saw_fmul = false;
    var saw_fdiv = false;
    var saw_fneg = false;
    var saw_fabs = false;
    for (0..vec_store.cfStmtCount()) |idx| {
        const stmt = vec_store.getCFStmt(@fromBackingInt(@as(u32, @intCast(idx))));
        if (stmt == .assign_low_level) {
            const op = stmt.assign_low_level.op;
            if (op == .simd_load_16_unchecked) {
                saw_simd_load = true;
            } else if (op == .simd_store_16_in_place_unchecked) {
                saw_simd_store = true;
            } else if (op == .simd_fadd) {
                saw_fadd = true;
            } else if (op == .simd_fsub) {
                saw_fsub = true;
            } else if (op == .simd_fmul) {
                saw_fmul = true;
            } else if (op == .simd_fdiv) {
                saw_fdiv = true;
            } else if (op == .simd_fneg) {
                saw_fneg = true;
            } else if (op == .simd_fabs) {
                saw_fabs = true;
            }
        }
    }
    try std.testing.expect(saw_simd_load);
    try std.testing.expect(saw_simd_store);
    try std.testing.expect(saw_fadd);
    try std.testing.expect(saw_fsub);
    try std.testing.expect(saw_fmul);
    try std.testing.expect(saw_fdiv);
    try std.testing.expect(saw_fneg);
    try std.testing.expect(saw_fabs);

    const runProgram = struct {
        fn exec(
            alloc: Allocator,
            comptime backend_kind: InspectedRun.Backend,
            lowered: *const LoweredProgram,
        ) (Error || error{TestUnexpectedResult})![]u8 {
            const program: InspectedRun.Program = .{
                .store = &lowered.view.store,
                .layouts = &lowered.view.layouts,
                .erased_capture_prefix = 0,
                .main_proc = lowered.mainProc(),
                .static_data = lowered.view.static_data,
                .static_data_value_count = lowered.view.static_data_value_count,
            };
            var res = try InspectedRun.run(alloc, backend_kind, program, if (backend_kind == .interpreter) .reject else {});
            defer res.deinit(alloc);
            return switch (res.outcome) {
                .returned => |bytes| try alloc.dupe(u8, bytes),
                .crashed => return error.TestUnexpectedResult,
            };
        }
    }.exec;

    const expected = try runProgram(allocator, .interpreter, &baseline.lowered);
    defer allocator.free(expected);

    {
        const actual = try runProgram(allocator, .interpreter, &vec_prog.lowered);
        defer allocator.free(actual);
        try std.testing.expectEqualStrings(expected, actual);
    }
    if (backend.host_lir_codegen_available) {
        const actual = try runProgram(allocator, .dev, &vec_prog.lowered);
        defer allocator.free(actual);
        try std.testing.expectEqualStrings(expected, actual);
    }
    {
        const actual = try runProgram(allocator, .wasm, &vec_prog.wasm_lowered.?);
        defer allocator.free(actual);
        try std.testing.expectEqualStrings(expected, actual);
    }
    if (builtin.target.os.tag != .freestanding) {
        const actual = try runProgram(allocator, .llvm, &vec_prog.lowered);
        defer allocator.free(actual);
        try std.testing.expectEqualStrings(expected, actual);
    }

    // Float reduction alone must NOT auto-vectorize (IEEE-754 non-associativity).
    const red_source =
        \\{
        \\    n = {
        \\        dbg 19.U64
        \\        19.U64
        \\    }
        \\    var $xs = List.with_capacity(n)
        \\    var $i = 0.U64
        \\    while $i < n {
        \\        $xs = List.append($xs, $i.to_f64() * 0.125.F64)
        \\        $i = $i + 1
        \\    }
        \\    var $acc = 0.0.F64
        \\    var $j = 0.U64
        \\    len = List.len($xs)
        \\    while $j < len {
        \\        v = match List.get($xs, $j) { Ok(x) => x, Err(_) => 0.0.F64 }
        \\        $acc = $acc + v
        \\        $j = $j + 1
        \\    }
        \\    $acc
        \\}
    ;
    var red_prog = try compileInspectedProgramWithOptions(allocator, io, .expr, red_source, &.{}, .{
        .prove_ranges = true,
        .inline_mode = .wrappers_and_small,
        .enable_loop_interchange = true,
        .enable_loop_vectorize = true,
        .enable_scoped_arenas = true,
        .sink_pure = true,
        .native_opt_flags = true,
        .wasm = .skip,
    });
    defer red_prog.deinit(allocator);
    try std.testing.expect(!try parsedResourcesHaveErrorDiagnostics(allocator, &red_prog.resources));
    const red_store = &red_prog.lowered.view.store;
    for (0..red_store.cfStmtCount()) |idx| {
        const stmt = red_store.getCFStmt(@fromBackingInt(@as(u32, @intCast(idx))));
        if (stmt == .assign_low_level) {
            try std.testing.expect(stmt.assign_low_level.op != .simd_load_16_unchecked);
            try std.testing.expect(stmt.assign_low_level.op != .simd_fadd);
        }
    }
}

test "Stage 2B.1c: real Roc 2D affine F64 i-k-j matmul auto-vectorizes and matches across all backends" {
    const allocator = std.testing.allocator;
    const io = std.testing.io;

    const expr_source =
        \\{
        \\    matmul_ikj : List(F64), List(F64), U64 -> F64
        \\    matmul_ikj = |a, b, n| {
        \\        nn = n * n
        \\        var $c = List.repeat(0.0.F64, nn)
        \\        var $i = 0.U64
        \\        while $i < n {
        \\            row_c = $i * n
        \\            var $k = 0.U64
        \\            while $k < n {
        \\                a_ik = match List.get(a, row_c + $k) { Ok(v) => v, Err(_) => 0.0.F64 }
        \\                row_b = $k * n
        \\                if row_c + n <= List.len($c) and row_b + n <= List.len(b) {
        \\                    var $j = 0.U64
        \\                    while $j < n {
        \\                        cv = match List.get($c, row_c + $j) { Ok(v) => v, Err(_) => 0.0.F64 }
        \\                        bv = match List.get(b, row_b + $j) { Ok(v) => v, Err(_) => 0.0.F64 }
        \\                        $c = match List.set($c, row_c + $j, cv + a_ik * bv) { Ok(nc) => nc, Err(_) => $c }
        \\                        $j = $j + 1
        \\                    }
        \\                }
        \\                $k = $k + 1
        \\            }
        \\            $i = $i + 1
        \\        }
        \\        var $acc = 0.0.F64
        \\        var $m = 0.U64
        \\        len_c = List.len($c)
        \\        while $m < len_c {
        \\            v = match List.get($c, $m) { Ok(x) => x, Err(_) => 0.0.F64 }
        \\            $acc = $acc + v
        \\            $m = $m + 1
        \\        }
        \\        $acc
        \\    }
        \\
        \\    n = {
        \\        dbg 7.U64
        \\        7.U64
        \\    }
        \\    nn = n * n
        \\    var $a = List.with_capacity(nn)
        \\    var $b = List.with_capacity(nn)
        \\    var $t = 0.U64
        \\    while $t < nn {
        \\        $a = List.append($a, ($t.to_f64() - 11.0.F64) * 0.25.F64)
        \\        $b = List.append($b, ($t.to_f64() - 17.0.F64) * 0.125.F64)
        \\        $t = $t + 1
        \\    }
        \\    matmul_ikj($a, $b, n)
        \\}
    ;

    var baseline = try compileInspectedProgramWithOptions(allocator, io, .expr, expr_source, &.{}, .{
        .prove_ranges = true,
        .inline_mode = .wrappers_and_small,
        .enable_loop_interchange = false,
        .enable_loop_vectorize = false,
        .native_opt_flags = true,
        .wasm = .skip,
    });
    defer baseline.deinit(allocator);
    try std.testing.expect(!try parsedResourcesHaveErrorDiagnostics(allocator, &baseline.resources));

    var vec_prog = try compileInspectedProgramWithOptions(allocator, io, .expr, expr_source, &.{}, .{
        .prove_ranges = true,
        .inline_mode = .wrappers_and_small,
        .enable_loop_interchange = true,
        .enable_loop_vectorize = true,
        .enable_scoped_arenas = true,
        .sink_pure = true,
        .native_opt_flags = true,
        .wasm = .lower,
    });
    defer vec_prog.deinit(allocator);
    try std.testing.expect(!try parsedResourcesHaveErrorDiagnostics(allocator, &vec_prog.resources));

    const vec_store = &vec_prog.lowered.view.store;
    var saw_simd_load = false;
    var saw_simd_store = false;
    var saw_fmul = false;
    var saw_fadd = false;
    for (0..vec_store.cfStmtCount()) |idx| {
        const stmt = vec_store.getCFStmt(@fromBackingInt(@as(u32, @intCast(idx))));
        if (stmt == .assign_low_level) {
            const op = stmt.assign_low_level.op;
            if (op == .simd_load_16_unchecked) {
                saw_simd_load = true;
            } else if (op == .simd_store_16_in_place_unchecked) {
                saw_simd_store = true;
            } else if (op == .simd_fmul) {
                saw_fmul = true;
            } else if (op == .simd_fadd) {
                saw_fadd = true;
            }
        }
    }
    try std.testing.expect(saw_simd_load);
    try std.testing.expect(saw_simd_store);
    try std.testing.expect(saw_fmul);
    try std.testing.expect(saw_fadd);

    const runProgram = struct {
        fn exec(
            alloc: Allocator,
            comptime backend_kind: InspectedRun.Backend,
            lowered: *const LoweredProgram,
        ) (Error || error{TestUnexpectedResult})![]u8 {
            const program: InspectedRun.Program = .{
                .store = &lowered.view.store,
                .layouts = &lowered.view.layouts,
                .erased_capture_prefix = 0,
                .main_proc = lowered.mainProc(),
                .static_data = lowered.view.static_data,
                .static_data_value_count = lowered.view.static_data_value_count,
            };
            var res = try InspectedRun.run(alloc, backend_kind, program, if (backend_kind == .interpreter) .reject else {});
            defer res.deinit(alloc);
            return switch (res.outcome) {
                .returned => |bytes| try alloc.dupe(u8, bytes),
                .crashed => return error.TestUnexpectedResult,
            };
        }
    }.exec;

    const expected = try runProgram(allocator, .interpreter, &baseline.lowered);
    defer allocator.free(expected);

    {
        const actual = try runProgram(allocator, .interpreter, &vec_prog.lowered);
        defer allocator.free(actual);
        try std.testing.expectEqualStrings(expected, actual);
    }
    if (backend.host_lir_codegen_available) {
        const actual = try runProgram(allocator, .dev, &vec_prog.lowered);
        defer allocator.free(actual);
        try std.testing.expectEqualStrings(expected, actual);
    }
    {
        const actual = try runProgram(allocator, .wasm, &vec_prog.wasm_lowered.?);
        defer allocator.free(actual);
        try std.testing.expectEqualStrings(expected, actual);
    }
    if (builtin.target.os.tag != .freestanding) {
        const actual = try runProgram(allocator, .llvm, &vec_prog.lowered);
        defer allocator.free(actual);
        try std.testing.expectEqualStrings(expected, actual);
    }
}

test "ListFusion preserves exact first-crash message across interpreter, dev, wasm, and llvm" {
    const allocator = std.testing.allocator;
    const io = std.testing.io;

    const Case = struct {
        source: []const u8,
        expected_substr: []const u8,
    };

    const cases = [_]Case{
        // Stage 1 (map) crashes at index 1 while Stage 2 (fold) overflows at index 0 ->
        // MUST report Stage 1's "map_boom", NOT Stage 2's integer overflow!
        .{
            .source =
            \\main = {
            \\    var $hi = 9_000_000_000_000_000_000.I64
            \\    xs = [1.I64, 2]
            \\    mapped = List.map(xs, |x| if x == 2 { crash "map_boom" } else { x + $hi })
            \\    List.fold(mapped, $hi, |acc, x| acc + x)
            \\}
            ,
            .expected_substr = "map_boom",
        },
        // 3-stage pipeline: Stage 0 (keep_if) crashes at index 2, Stage 1 (map) crashes at index 1,
        // Stage 2 (fold) crashes at index 0 -> MUST report Stage 0's "keep_if_boom"!
        .{
            .source =
            \\main = {
            \\    var $lim = 2.I64
            \\    xs = [0.I64, 1, $lim]
            \\    kept = List.keep_if(xs, |x| if x == 2 { crash "keep_if_boom" } else { True })
            \\    mapped = List.map(kept, |x| if x == 1 { crash "map_boom" } else { x })
            \\    List.fold(mapped, 0.I64, |acc, x| if x == 0 { crash "fold_boom" } else { acc + x })
            \\}
            ,
            .expected_substr = "keep_if_boom",
        },
        // Non-local fold init crash MUST NOT preempt earlier producer crash!
        .{
            .source =
            \\main = {
            \\    var $k = 1.I64
            \\    xs = [$k, 2]
            \\    mapped = List.map(xs, |x| if x > 0 { crash "map_first" } else { x })
            \\    List.fold(mapped, if $k > 0 { crash "init_second" } else { 0.I64 }, |acc, x| acc + x)
            \\}
            ,
            .expected_substr = "map_first",
        },
        // Arithmetic overflow ordering: Stage 1 (map) multiplies and overflows at idx 1,
        // while Stage 2 (fold) adds and overflows at idx 0 -> MUST report multiplication overflow!
        .{
            .source =
            \\main = {
            \\    var $hi = 9_000_000_000_000_000_000.I64
            \\    xs = [1.I64, $hi]
            \\    mapped = List.map(xs, |x| x * 2)
            \\    List.fold(mapped, $hi, |acc, x| acc + x)
            \\}
            ,
            .expected_substr = "multiplication",
        },
        // M1: keep_oks crashes at idx 1 while fold crashes at idx 0 -> MUST report keep_oks crash!
        .{
            .source =
            \\main = {
            \\    var $k = 1.I64
            \\    xs = [$k, 2]
            \\    oks = List.keep_oks(xs, |x| if x == 2 { crash "keep_oks_boom" } else { Ok(x) })
            \\    List.fold(oks, 0.I64, |acc, x| if x == 1 { crash "fold_boom" } else { acc + x })
            \\}
            ,
            .expected_substr = "keep_oks_boom",
        },
        // M1: keep_if |> map_with_index |> fold — cold_drain must thread the exact filtered index!
        // Elements kept are [2 (idx=0), 4 (idx=1), 6 (idx=2)]; map_with_index crashes iff idx == 2!
        .{
            .source =
            \\main = {
            \\    var $k = 2.I64
            \\    xs = [1.I64, $k, 3, 4, 5, 6]
            \\    kept = List.keep_if(xs, |x| x % 2 == 0)
            \\    indexed = List.map_with_index(kept, |x, i| if i == 2 { crash "mwi_idx2_boom" } else { x })
            \\    List.fold(indexed, 0.I64, |acc, x| if x == 2 { crash "fold_boom" } else { acc + x })
            \\}
            ,
            .expected_substr = "mwi_idx2_boom",
        },
        // M1: integer List.sum overflow after trapping map -> MUST report earlier map crash first!
        .{
            .source =
            \\main = {
            \\    var $hi = 9_000_000_000_000_000_000.I64
            \\    xs = [$hi, $hi, 3]
            \\    mapped = List.map(xs, |x| if x == 3 { crash "map_before_sum" } else { x })
            \\    List.sum(mapped)
            \\}
            ,
            .expected_substr = "map_before_sum",
        },
        // M1: short-circuit find_first after trapping keep_if MUST NOT skip later keep_if crash!
        .{
            .source =
            \\main = {
            \\    var $k = 2.I64
            \\    xs = [$k, 99]
            \\    kept = List.keep_if(xs, |x| if x == 99 { crash "keep_before_find" } else { True })
            \\    List.find_first(kept, |x| x == 2)
            \\}
            ,
            .expected_substr = "keep_before_find",
        },
        // M2: join_map |> map |> fold — Drain loop A must finish current inner list before fold crashes!
        .{
            .source =
            \\main = {
            \\    var $a = 1.I64
            \\    gs = [[$a, 2], [3, 4]]
            \\    flat = List.join_map(gs, |g| g)
            \\    mapped = List.map(flat, |x| if x == 2 { crash "jm_inner_drain_boom" } else { x })
            \\    List.fold(mapped, 0.I64, |acc, x| if x == 1 { crash "jm_fold_boom" } else { acc + x })
            \\}
            ,
            .expected_substr = "jm_inner_drain_boom",
        },
        // M2: join_map |> map_with_index |> fold — Drain loop A updates counter for Drain loop B across outer boundary!
        // Flattened items: [10 (idx=0), 20 (idx=1)] then [30 (idx=2), 40 (idx=3)] -> crashes iff idx == 3!
        .{
            .source =
            \\main = {
            \\    var $a = 10.I64
            \\    gs = [[$a, 20], [30, 40]]
            \\    flat = List.join_map(gs, |g| g)
            \\    indexed = List.map_with_index(flat, |x, i| if i == 3 { crash "jm_mwi_idx3_boom" } else { x })
            \\    List.fold(indexed, 0.I64, |acc, x| if x == 10 { crash "jm_fold_boom" } else { acc + x })
            \\}
            ,
            .expected_substr = "jm_mwi_idx3_boom",
        },
        // M2: keep_if (may trap) |> take_first(1) |> fold — MUST NOT early-break and skip later keep_if crash!
        .{
            .source =
            \\main = {
            \\    var $a = 1.I64
            \\    xs = [$a, 2, 99]
            \\    kept = List.keep_if(xs, |x| if x == 99 { crash "keep_before_take" } else { True })
            \\    taken = List.take_first(kept, 1)
            \\    List.fold(taken, 0.I64, |acc, x| acc + x)
            \\}
            ,
            .expected_substr = "keep_before_take",
        },
        // M2: List.repeat root |> map_with_index |> fold — cold_drain over repeat root preserves earlier stage crash!
        .{
            .source =
            \\main = {
            \\    var $v = 7.I64
            \\    rep = List.repeat($v, 4)
            \\    indexed = List.map_with_index(rep, |x, i| if i == 2 { crash "repeat_mwi_boom" } else { x })
            \\    List.fold(indexed, 0.I64, |acc, x| if x == 7 { crash "repeat_fold_boom" } else { acc + x })
            \\}
            ,
            .expected_substr = "repeat_mwi_boom",
        },
        // M3: map (trapping) |> Str.join_with(crashing_sep) — map must crash before non-local separator!
        .{
            .source =
            \\main = {
            \\    var $a = 1.I64
            \\    xs = [$a, 2]
            \\    mapped = List.map(xs, |x| if x == 2 { crash "map_before_join_sep" } else { "ok" })
            \\    Str.join_with(mapped, if $a == 1 { crash "join_sep_boom" } else { "," })
            \\}
            ,
            .expected_substr = "map_before_join_sep",
        },
        // M3: keep_if (idx 1 traps) |> map (idx 0 traps) |> Str.join_with — keep_if idx 1 must crash before map idx 0!
        .{
            .source =
            \\main = {
            \\    var $a = 1.I64
            \\    xs = [$a, 2]
            \\    kept = List.keep_if(xs, |x| if x == 2 { crash "keep_before_map_join" } else { True })
            \\    mapped = List.map(kept, |x| if x == 1 { crash "map_before_join" } else { "x" })
            \\    Str.join_with(mapped, ",")
            \\}
            ,
            .expected_substr = "keep_before_map_join",
        },
        // M4: keep_if (idx 1 traps) |> map_try (idx 0 returns Err) — keep_if must crash before early Err!
        .{
            .source =
            \\main = {
            \\    var $a = 1.I64
            \\    xs = [$a, 2]
            \\    kept = List.keep_if(xs, |x| if x == 2 { crash "keep_before_map_try" } else { True })
            \\    List.map_try(kept, |x| if x == 1 { Err(Bad) } else { Ok(x) })
            \\}
            ,
            .expected_substr = "keep_before_map_try",
        },
        // M4: keep_if (idx 1 traps) |> fold_try (idx 0 returns Err) — keep_if must crash before early Err!
        .{
            .source =
            \\main = {
            \\    var $a = 1.I64
            \\    xs = [$a, 2]
            \\    kept = List.keep_if(xs, |x| if x == 2 { crash "keep_before_fold_try" } else { True })
            \\    List.fold_try(kept, 0.I64, |acc, x| if x == 1 { Err(Bad) } else { Ok(acc + x) })
            \\}
            ,
            .expected_substr = "keep_before_fold_try",
        },
        // M4: map (trapping) |> fold_try(crashing_init) — map must crash before non-local init!
        .{
            .source =
            \\main = {
            \\    var $a = 1.I64
            \\    xs = [$a, 2]
            \\    mapped = List.map(xs, |x| if x == 2 { crash "map_before_fold_try_init" } else { x })
            \\    List.fold_try(mapped, if $a == 1 { crash "fold_try_init_boom" } else { 0.I64 }, |acc, x| Ok(acc + x))
            \\}
            ,
            .expected_substr = "map_before_fold_try_init",
        },
    };

    const expectCrashMsg = struct {
        fn check(
            alloc: Allocator,
            comptime backend_kind: InspectedRun.Backend,
            lowered: *const LoweredProgram,
            expected_substr: []const u8,
        ) (Error || error{TestUnexpectedResult})!void {
            const program: InspectedRun.Program = .{
                .store = &lowered.view.store,
                .layouts = &lowered.view.layouts,
                .erased_capture_prefix = 0,
                .main_proc = lowered.mainProc(),
                .static_data = lowered.view.static_data,
                .static_data_value_count = lowered.view.static_data_value_count,
            };
            var res = try InspectedRun.run(alloc, backend_kind, program, if (backend_kind == .interpreter) .reject else {});
            defer res.deinit(alloc);
            switch (res.outcome) {
                .crashed => |msg| {
                    if (std.mem.find(u8, msg, expected_substr) == null) {
                        std.debug.print("expected crash containing '{s}', got '{s}'\n", .{ expected_substr, msg });
                        return error.TestUnexpectedResult;
                    }
                },
                .returned => return error.TestUnexpectedResult,
            }
        }
    }.check;

    for (cases) |c| {
        var compiled = try compileInspectedProgram(allocator, io, .module, c.source, &.{});
        defer compiled.deinit(allocator);
        try expectCrashMsg(allocator, .interpreter, &compiled.lowered, c.expected_substr);
        if (backend.host_lir_codegen_available) {
            try expectCrashMsg(allocator, .dev, &compiled.lowered, c.expected_substr);
        }
        try expectCrashMsg(allocator, .wasm, &compiled.wasm_lowered.?, c.expected_substr);
        if (builtin.target.os.tag != .freestanding) {
            try expectCrashMsg(allocator, .llvm, &compiled.lowered, c.expected_substr);
        }
    }
}
