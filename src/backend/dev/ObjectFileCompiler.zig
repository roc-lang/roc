//! Object File Compiler for Roc Dev Backend
//!
//! This module orchestrates the compilation of Roc code to native object files
//! using the dev backend. It generates ABI-compliant entrypoint wrappers that
//! can be linked with platform hosts.
//!
//! Supports cross-compilation to any supported RocTarget, not just the host.
//!
//! The compilation pipeline:
//! ```
//! Roc Source → checked modules → post-check IRs → LIR → Machine Code → Object File
//! ```

const std = @import("std");
const invariant = @import("base").invariant;
const dev_diagnostics = @import("base").dev_diagnostics;
const builtin = @import("builtin");
const abiOf = @import("isa.zig").abiOf;
const abiOfOrNull = @import("isa.zig").abiOfOrNull;
const Allocator = std.mem.Allocator;

const layout = @import("layout");
const lir = @import("lir");
const CoreCtx = @import("ctx").CoreCtx;
const LirStore = lir.LirStore;
const LirProcSpec = lir.LirProcSpec;
const RocTarget = @import("roc_target").RocTarget;
const Dwarf = @import("Dwarf.zig");

const ObjectWriter = @import("ObjectWriter.zig");
const LirCodeGenMod = @import("LirCodeGen.zig");
const CodeExcerpt = @import("CodeExcerpt.zig");
const CodeLocations = @import("CodeLocations.zig");
const NativeProcCompiler = @import("NativeProcCompiler.zig");
const Executor = @import("base").post_check_task_executor.Executor;
const static_data_export = @import("StaticDataExport.zig");
const collections = @import("collections");
const SymbolTable = @import("SymbolTable.zig");
const IndexedRelocation = @import("Relocation.zig").IndexedRelocation;
const StaticStringData = @import("StaticStringData.zig");
const UnitPieces = @import("UnitPieces.zig");
const UnitImage = @import("UnitImage.zig");
const Composition = @import("Composition.zig");
const vector_procs_mod = @import("vector_procs.zig");
const eh_frame_mod = @import("object/eh_frame.zig");
const TargetUsize = @import("base").target.TargetUsize;

/// Information about an entrypoint to compile
pub const Entrypoint = struct {
    /// The exported symbol name (e.g., "roc__main")
    symbol_name: []const u8,
    /// The synthetic LIR proc to invoke for this entrypoint
    proc: lir.LirProcSpecId,
    /// Layouts of the arguments
    arg_layouts: []const layout.Idx,
    /// Layout of the return value
    ret_layout: layout.Idx,
};

pub const StaticDataExport = static_data_export.StaticDataExport;
pub const StaticDataRelocation = static_data_export.StaticDataRelocation;

/// Result of compilation
pub const CompilationResult = struct {
    /// The generated object file bytes
    object_bytes: []const u8,
    /// Allocator used - caller must free object_bytes with this
    allocator: Allocator,
    /// The compiled program lifted into excerpts, when the compile ran in
    /// capture mode on a target whose excerpts can be extracted.
    excerpts: ?CodeExcerpt.Set = null,
    /// The object's encoded `CodeLocations`, when the compile captured them.
    code_locations: []const u8 = &.{},
    /// The unit image a composition built in place of an object
    /// (`ComposeOptions.unit_image`), owned by the caller once taken.
    image: []align(UnitImage.alignment.toByteUnits()) u8 = &.{},

    pub fn deinit(self: *CompilationResult) void {
        self.allocator.free(self.object_bytes);
        self.allocator.free(self.code_locations);
        self.allocator.free(self.image);
        if (self.excerpts) |*set| set.deinit();
    }
};

/// What a composition keeps and how it names what it keeps.
pub const ComposeOptions = struct {
    enable_default_platform_runtime: bool = false,
    /// The procedures the composition starts its walk from, beside every
    /// entrypoint wrapper and host-visible constant. Null makes every
    /// procedure a root.
    roots: ?[]const lir.ProcIdentity = null,
    /// Per unit, parallel to the inputs: the procedures the checked program
    /// reaches in it, which the composition resolves in parallel first
    /// (`Composition.Options.seeds`).
    seeds: []const []const lir.ProcIdentity = &.{},
    /// Give every procedure a global symbol, as an image the compiler loads
    /// into its own process looks procedures up by name.
    global_procs: bool = false,
    capture_code_locations: bool = false,
    /// Build the composition's unit image (`UnitImage`) in place of its
    /// relocatable object: the image `UnitImage.build` would read from the
    /// object, built from the object's contents with no object encoded.
    unit_image: bool = false,
    /// With `unit_image`, also encode the object, read the image back from
    /// it with `UnitImage.build`, and require the two images to be
    /// identical. `ROC_DEV_UNIT_IMAGE_ROUNDTRIP` turns this on for every
    /// unit image a diagnostics-enabled compiler builds.
    check_unit_image: bool = false,
};

/// The code references a composition patched in place, as offsets in its
/// text section.
const PatchedRefs = struct {
    edges: std.ArrayList(UnitImage.CodeEdge) = .empty,
    /// Where each datum starts in the object's read-only data
    /// (`UnitImage.SymbolAtoms.data_starts`).
    data_starts: std.ArrayList(u64) = .empty,
    /// Where each veneer and stub that placement put between procedures
    /// starts in the text (`UnitImage.SymbolAtoms.stub_starts`).
    stub_starts: std.ArrayList(u64) = .empty,
    /// The stored images the kept code names, which the image leaves to the
    /// constant pool and imports (`UnitImage.BuildOptions.pool_names`), in
    /// name order.
    pool_names: std.ArrayList([]const u8) = .empty,
    /// Whether some excerpt also has symbolic references, which the
    /// assembly resolves without reporting them here.
    incomplete: bool = false,

    pub fn deinit(self: *PatchedRefs, allocator: Allocator) void {
        self.edges.deinit(allocator);
        self.data_starts.deinit(allocator);
        self.stub_starts.deinit(allocator);
        self.pool_names.deinit(allocator);
    }

    /// Add the fields of a reference in the procedure at [start, end). A
    /// veneer outside it is one placement gave the reference.
    fn appendReference(self: *PatchedRefs, allocator: Allocator, edges: []const UnitImage.CodeEdge, start: usize, end: usize) Allocator.Error!void {
        try self.edges.appendSlice(allocator, edges);
        if (edges.len == 2 and (edges[0].target < start or edges[0].target >= end)) try self.stub_starts.append(allocator, edges[0].target);
    }

    fn atoms(self: *const PatchedRefs) @FieldType(UnitImage.BuildOptions, "atoms") {
        return if (self.incomplete) .whole else .{ .symbols = .{
            .edges = self.edges.items,
            .data_starts = self.data_starts.items,
            .stub_starts = self.stub_starts.items,
        } };
    }
};

/// Errors that can occur during compilation
pub const CompilationError = error{
    OutOfMemory,
    NoEntrypoints,
    CodeGenerationFailed,
    ObjectGenerationFailed,
    UnsupportedTarget,
    /// The program reaches a procedure that holds a SIMD vector, on a
    /// target with no SIMD code yet (arm32, `CodeExcerpt.Excerpt.holds_vector`).
    UnsupportedSimd,
    /// The program's code, or one unit's, is larger than the target's
    /// branches reach (`arm32_code_limit`).
    CodeTooLarge,
};

/// The most code bytes an arm32 program, or one unit of it, may hold.
pub const arm32_code_limit = @import("arm32/mod.zig").code_limit;

/// Refuse an arm32 program that reaches a procedure holding a SIMD vector.
/// `excerpts` are the code the program's roots reach, composed or compiled
/// whole.
fn checkArm32Vectors(excerpts: []const CodeExcerpt.Excerpt) CompilationError!void {
    for (excerpts) |excerpt| {
        if (excerpt.holds_vector) return CompilationError.UnsupportedSimd;
    }
}

/// Refuse arm32 code, before any of its branches is patched, that is
/// larger than its branches reach. `excerpts` are the code kept, which
/// assembly lays end to end with no padding between them on arm32.
fn checkArm32Size(excerpts: []const CodeExcerpt.Excerpt) CompilationError!void {
    var code_size: usize = 0;
    for (excerpts) |excerpt| code_size += excerpt.code.len;
    if (code_size > arm32_code_limit) return CompilationError.CodeTooLarge;
}

/// Refuse arm32 code that, with its entrypoint wrappers added after the
/// code already checked, is larger than its branches reach. `code_size` is
/// the code generator's offset after the last wrapper. Each wrapper's own
/// call is checked as it is encoded (`LirCodeGen.EntrypointError`).
fn checkArm32Wrapped(comptime CodeGen: type, code_size: usize) CompilationError!void {
    switch (comptime CodeGen.code_abi.isa()) {
        .arm32 => if (code_size > arm32_code_limit) return CompilationError.CodeTooLarge,
        .aarch64, .x86_64 => {},
    }
}

/// The procedures of `proc_specs` that hold a vector (`vector_procs.find`),
/// which every arm32 code generator of the program compiles to traps and
/// marks in its excerpts.
/// Empty off arm32, whose code generators never read it.
fn findVectorProcs(
    comptime CodeGen: type,
    allocator: Allocator,
    lir_store: *const LirStore,
    layout_store: *const layout.Store,
    proc_specs: []const LirProcSpec,
) CompilationError!std.DynamicBitSetUnmanaged {
    return switch (comptime CodeGen.code_abi.isa()) {
        .arm32 => vector_procs_mod.find(allocator, lir_store, layout_store, proc_specs) catch return CompilationError.OutOfMemory,
        .aarch64, .x86_64 => .{},
    };
}

/// Object file compiler that generates object files from LIR.
/// Supports compilation to any RocTarget via runtime-to-comptime dispatch.
pub const ObjectFileCompiler = struct {
    allocator: Allocator,
    enable_default_platform_runtime: bool = false,
    /// Bytes the program's erased callables reserve before their captures
    /// (`LirProgram.Result.erased_capture_prefix`); nonzero when its code
    /// supports a hot-reload session.
    erased_capture_prefix: u32 = 0,
    timing: ?*Timing = null,
    post_check_executor: ?Executor = null,
    /// Borrowed excerpts from this exact LIR program, never an executable image.
    reuse_same_program: ?*const NativeProcCompiler.Retained = null,
    /// Emit every procedure as a global symbol and emit the object even
    /// without host entrypoints, for callers inspecting all compiled excerpts.
    capture_all_procedures: bool = false,
    /// The object is one unit of a multi-object link: it binds what its
    /// module exports, which may be nothing at all, and is emitted either
    /// way.
    link_unit: bool = false,
    /// Lift the compiled program into excerpts and keep them in
    /// `captured_excerpts` after `compileToObjectFileAndWrite`.
    capture_excerpts: bool = false,
    captured_excerpts: ?CodeExcerpt.Set = null,
    /// Keep the object's `CodeLocations` in the result, for an object a
    /// compile-time program may run.
    capture_code_locations: bool = false,
    /// Encode the object file and its debug sections. A pack written only
    /// as excerpts leaves this off, and its result's `object_bytes` is
    /// empty.
    emit_object: bool = true,
    /// Compile entrypoint wrappers to the `(ret_ptr, args_ptr)` convention
    /// the machine-code shim calls, for the root unit of a dev run image,
    /// rather than to the natural C ABI an executable's host calls.
    internal_entrypoints: bool = false,
    /// Emit each expect site's id relative to `expect_site_base_symbol`,
    /// for a test unit (`LirCodeGen.relocatable_expect_sites`).
    relocatable_expect_sites: bool = false,

    pub const TimingSnapshot = struct {
        backend_setup_ns: u64 = 0,
        /// Native excerpt emission, including its RC-helper closure.
        procedure_instructions_ns: u64 = 0,
        /// Kept for snapshot consumers; helpers are timed with procedures.
        rc_helper_instructions_ns: u64 = 0,
        entrypoint_instructions_ns: u64 = 0,
        symbol_relocations_ns: u64 = 0,
        dwarf_ns: u64 = 0,
        object_encoding_ns: u64 = 0,
        file_io_ns: u64 = 0,
        native_emission: NativeProcCompiler.Metrics = .{},
        /// Detailed steps, recorded only when `Timing.detail` is set.
        /// Native procedure emission (`NativeProcCompiler.Timing`).
        native_setup_ns: u64 = 0,
        native_runs_ns: u64 = 0,
        native_idle_ns: u64 = 0,
        native_worker_setup_ns: u64 = 0,
        native_emit_ns: u64 = 0,
        native_extract_ns: u64 = 0,
        native_commit_ns: u64 = 0,
        native_resolve_ns: u64 = 0,
        stmt_histogram: LirCodeGenMod.StmtHistogram = .{},
        /// Lifting a unit's code into pieces: finishing the image, the data
        /// catalog, piece extraction, content naming, and the host-visible
        /// data closure.
        finish_image_ns: u64 = 0,
        catalog_ns: u64 = 0,
        piece_extraction_ns: u64 = 0,
        content_naming_ns: u64 = 0,
        piece_data_ns: u64 = 0,
        /// Building a unit's image from its composition's object contents.
        unit_image_ns: u64 = 0,
        /// Bytes of the composed objects and unit images built.
        object_bytes: u64 = 0,
        image_bytes: u64 = 0,
    };

    pub const Timing = struct {
        std_io: std.Io,
        snapshot_value: TimingSnapshot = .{},
        /// Record the detailed steps as well as the phases.
        detail: bool = false,

        const Phase = enum {
            backend_setup,
            procedure_instructions,
            entrypoint_instructions,
            symbol_relocations,
            dwarf,
            object_encoding,
            file_io,
        };

        pub fn init(std_io: std.Io) Timing {
            return .{ .std_io = std_io };
        }

        pub fn snapshot(self: *const Timing) TimingSnapshot {
            return self.snapshot_value;
        }

        fn start(self: *const Timing) i96 {
            return std.Io.Timestamp.now(self.std_io, .awake).nanoseconds;
        }

        /// A native emission timing when detail is recorded.
        fn nativeTiming(timing: ?*Timing) ?NativeProcCompiler.Timing {
            const active = timing orelse return null;
            return if (active.detail) .{ .std_io = active.std_io } else null;
        }

        fn addNative(timing: ?*Timing, native: ?NativeProcCompiler.Timing) void {
            const active = timing orelse return;
            const measured = native orelse return;
            const value = &active.snapshot_value;
            value.native_setup_ns +|= measured.setup_ns;
            value.native_runs_ns +|= measured.runs_ns;
            value.native_idle_ns +|= measured.capacity_ns -| (measured.worker_setup_ns +| measured.emit_ns +| measured.extract_ns);
            value.native_worker_setup_ns +|= measured.worker_setup_ns;
            value.native_emit_ns +|= measured.emit_ns;
            value.native_extract_ns +|= measured.extract_ns;
            value.native_commit_ns +|= measured.commit_ns;
            value.native_resolve_ns +|= measured.resolve_ns;
            value.stmt_histogram.add(&measured.histogram);
        }

        /// The start of a detailed step: a clock reading, or zero when no
        /// detail is recorded.
        fn startDetail(timing: ?*Timing) i96 {
            const active = timing orelse return 0;
            return if (active.detail) active.start() else 0;
        }

        /// Add the time since `started_ns` to the detailed step `field` and
        /// return the current time.
        fn lapDetail(timing: ?*Timing, started_ns: i96, comptime field: []const u8) i96 {
            const active = timing orelse return 0;
            if (!active.detail) return 0;
            const now = active.start();
            @field(active.snapshot_value, field) +|= @intCast(@max(0, now - started_ns));
            return now;
        }

        fn finish(self: *Timing, started_ns: i96, phase: Phase) void {
            const finished_ns = std.Io.Timestamp.now(self.std_io, .awake).nanoseconds;
            const elapsed_ns: u64 = @intCast(@max(0, finished_ns - started_ns));
            switch (phase) {
                .backend_setup => self.snapshot_value.backend_setup_ns += elapsed_ns,
                .procedure_instructions => self.snapshot_value.procedure_instructions_ns += elapsed_ns,
                .entrypoint_instructions => self.snapshot_value.entrypoint_instructions_ns += elapsed_ns,
                .symbol_relocations => self.snapshot_value.symbol_relocations_ns += elapsed_ns,
                .dwarf => self.snapshot_value.dwarf_ns += elapsed_ns,
                .object_encoding => self.snapshot_value.object_encoding_ns += elapsed_ns,
                .file_io => self.snapshot_value.file_io_ns += elapsed_ns,
            }
        }
    };

    pub fn init(allocator: Allocator) ObjectFileCompiler {
        return .{ .allocator = allocator };
    }

    /// Capture all procedure excerpts: every procedure is a global symbol and the
    /// object is emitted even though no host entrypoint requests it.
    pub fn initForExcerpts(allocator: Allocator) ObjectFileCompiler {
        return .{ .allocator = allocator, .capture_all_procedures = true };
    }

    /// Compile LIR to a native object file for the given RocTarget.
    ///
    /// Dispatches at runtime to the correct compile-time LirCodeGen
    /// instantiation for the requested target. Works for both native and
    /// cross-compilation—the caller just passes the desired target.
    ///
    /// Returns CompilationError.UnsupportedTarget for wasm32 targets.
    pub fn compileToObjectFile(
        self: *ObjectFileCompiler,
        lir_store: *const LirStore,
        layout_store: *const layout.Store,
        entrypoints: []const Entrypoint,
        static_data_exports: []const StaticDataExport,
        proc_specs: []const LirProcSpec,
        target: RocTarget,
    ) CompilationError!CompilationResult {
        return crossCompileDispatch(self.allocator, lir_store, layout_store, entrypoints, static_data_exports, proc_specs, target, self.enable_default_platform_runtime, self.erased_capture_prefix, self.timing, self.capture_all_procedures, self.link_unit, self.capture_excerpts, self.capture_code_locations, self.emit_object, self.post_check_executor, self.reuse_same_program);
    }

    /// Compile to an object file and write it to a path.
    /// Compile `proc_specs` to a unit's pieces (design.md "Unit Pieces And
    /// Whole-Program Dead Code"): every procedure, helper and entrypoint
    /// wrapper lifted out of the unit's code as its own excerpt, with the
    /// constants it names under their content names. No object is encoded.
    /// The pieces take `static_data_exports`, allocated by `self.allocator`
    /// (`static_data.buildStaticData`), even on failure: their constants
    /// share those exports' payload bytes rather than copying them. The
    /// pieces keep the exports alive at least as long as themselves, so a
    /// caller may still read them while it holds the pieces, but never
    /// frees them.
    pub fn compileToPieces(
        self: *ObjectFileCompiler,
        lir_store: *const LirStore,
        layout_store: *const layout.Store,
        entrypoints: []const Entrypoint,
        static_data_exports: []StaticDataExport,
        proc_specs: []const LirProcSpec,
        target: RocTarget,
    ) CompilationError!UnitPieces.Pieces {
        const exports = try UnitExports.keep(self.allocator, lir_store, target, static_data_exports);
        defer exports.keeper.release();
        switch (abiOfOrNull(target) orelse return CompilationError.UnsupportedTarget) {
            inline .x86_64_sysv, .x86_64_windows, .aarch64_aapcs, .aarch64_apple, .aarch64_windows, .arm32_aapcs_vfp => |abi| return compilePiecesWithCodeGen(
                LirCodeGenMod.LirCodeGen(abi),
                self.allocator,
                lir_store,
                layout_store,
                entrypoints,
                exports,
                proc_specs,
                target,
                self.enable_default_platform_runtime,
                self.erased_capture_prefix,
                self.timing,
                self.post_check_executor,
                self.internal_entrypoints,
                self.relocatable_expect_sites,
            ),
        }
    }

    /// Compose the pieces of a program's units into one relocatable object
    /// holding only what `options.roots` reach (design.md "Unit Pieces And
    /// Whole-Program Dead Code").
    pub fn composeObject(
        self: *ObjectFileCompiler,
        inputs: []const *const UnitPieces.Pieces,
        target: RocTarget,
        options: ComposeOptions,
    ) CompilationError!CompilationResult {
        switch (abiOfOrNull(target) orelse return CompilationError.UnsupportedTarget) {
            inline .x86_64_sysv, .x86_64_windows, .aarch64_aapcs, .aarch64_apple, .aarch64_windows, .arm32_aapcs_vfp => |abi| return composeWithCodeGen(LirCodeGenMod.LirCodeGen(abi), self.allocator, inputs, target, options, self.timing, self.post_check_executor),
        }
    }

    /// Which pieces of a unit its image keeps.
    pub const ImageRoots = enum {
        /// A library unit: every procedure, since any importer may call it.
        every_procedure,
        /// The root unit, which no other unit imports: only what its
        /// entrypoint wrappers and host-visible constants reach.
        entrypoints,
    };

    /// Build the unit image (`UnitImage`) of one unit's pieces for a Linux
    /// x86_64 target: the pieces composed on their own, keeping what `roots`
    /// selects with what it reaches, every entrypoint wrapper and every
    /// host-visible constant, and every procedure given a global symbol so
    /// other units' references to it resolve by name; then lifted from the
    /// composed relocatable object.
    pub fn buildUnitImage(
        self: *ObjectFileCompiler,
        pieces: *const UnitPieces.Pieces,
        target: RocTarget,
        roots: ImageRoots,
        /// Receives the image's code locations (`CodeLocations`, over offsets
        /// from the start of its text), owned by the caller, when non-null.
        code_locations: ?*[]const u8,
    ) CompilationError![]align(UnitImage.alignment.toByteUnits()) u8 {
        std.debug.assert(target.toCpuArch() == .x86_64 or target.toCpuArch() == .aarch64);
        std.debug.assert(@import("mod.zig").imageOs(target.toOsTag()));
        var composed = try self.composeObject(&.{pieces}, target, .{
            .roots = switch (roots) {
                .every_procedure => null,
                .entrypoints => &.{},
            },
            .global_procs = true,
            .capture_code_locations = code_locations != null,
            .unit_image = true,
        });
        defer composed.deinit();
        if (code_locations) |out| {
            out.* = composed.code_locations;
            composed.code_locations = &.{};
        }
        const image = composed.image;
        composed.image = &.{};
        if (self.timing) |timing| if (timing.detail) {
            timing.snapshot_value.image_bytes +|= image.len;
        };
        return image;
    }

    pub fn compileToObjectFileAndWrite(
        self: *ObjectFileCompiler,
        lir_store: *const LirStore,
        layout_store: *const layout.Store,
        entrypoints: []const Entrypoint,
        static_data_exports: []const StaticDataExport,
        proc_specs: []const LirProcSpec,
        target: RocTarget,
        output_path: []const u8,
        roc_ctx: CoreCtx,
    ) CompilationError!void {
        var result = try self.compileToObjectFile(
            lir_store,
            layout_store,
            entrypoints,
            static_data_exports,
            proc_specs,
            target,
        );
        defer result.deinit();
        if (self.capture_excerpts) {
            if (self.captured_excerpts) |*previous| previous.deinit();
            self.captured_excerpts = result.excerpts;
            result.excerpts = null;
        }

        // Write to file. Use the AV-safe wrapper so a transient AccessDenied
        // from a Windows filter driver holding the just-created file open is
        // retried rather than failing the build.
        const file_io_started_ns = if (self.timing) |timing| timing.start() else 0;
        writeFileWindowsAvSafe(roc_ctx.std_io, output_path, result.object_bytes) catch |err| {
            std.log.err("failed to write object file {s}: {}", .{ output_path, err });
            return CompilationError.ObjectGenerationFailed;
        };
        if (self.timing) |timing| timing.finish(file_io_started_ns, .file_io);
    }

    /// Emit a data-only object from already materialized readonly exports.
    pub fn compileStaticDataObject(
        self: *ObjectFileCompiler,
        static_data_exports: []const StaticDataExport,
        target: RocTarget,
    ) CompilationError!CompilationResult {
        return compileStaticDataObjectBytes(self.allocator, static_data_exports, target);
    }

    /// Emit a data-only object and write it to a path.
    pub fn compileStaticDataObjectAndWrite(
        self: *ObjectFileCompiler,
        static_data_exports: []const StaticDataExport,
        target: RocTarget,
        output_path: []const u8,
        roc_ctx: CoreCtx,
    ) CompilationError!void {
        var result = try self.compileStaticDataObject(static_data_exports, target);
        defer result.deinit();

        writeFileWindowsAvSafe(roc_ctx.std_io, output_path, result.object_bytes) catch |err| {
            std.log.err("failed to write static data object file {s}: {}", .{ output_path, err });
            return CompilationError.ObjectGenerationFailed;
        };
    }
};

/// On Windows, filter drivers (Defender, EDR agents) can transiently hold a
/// just-created file open and return AccessDenied on a follow-up write from a
/// sibling process. Retry a few times with exponential backoff. Other OSes
/// pass through to a single writeFile call.
pub fn writeFileWindowsAvSafe(io: std.Io, sub_path: []const u8, data: []const u8) std.Io.Dir.WriteFileError!void {
    if (comptime builtin.os.tag != .windows) {
        return CoreCtx.writeFileCwd(io, sub_path, data);
    }
    var attempt: u32 = 0;
    const max_attempts: u32 = 6;
    while (true) : (attempt += 1) {
        CoreCtx.writeFileCwd(io, sub_path, data) catch |err| switch (err) {
            error.AccessDenied => {
                if (attempt + 1 >= max_attempts) return err;
                const delay_ms: u32 = @intCast(@as(u64, 10) * (@as(u64, 1) << @intCast(attempt)));
                std.Io.sleep(io, std.Io.Duration.fromMilliseconds(@intCast(delay_ms)), .awake) catch {};
                continue;
            },
            else => return err,
        };
        return;
    }
}

/// Generic compilation function parameterized by code generator type.
fn compileWithCodeGen(
    comptime CodeGen: type,
    allocator: Allocator,
    lir_store: *const LirStore,
    layout_store: *const layout.Store,
    entrypoints: []const Entrypoint,
    static_data_exports: []const StaticDataExport,
    proc_specs: []const LirProcSpec,
    target: RocTarget,
    enable_default_platform_runtime: bool,
    erased_capture_prefix: u32,
    timing: ?*ObjectFileCompiler.Timing,
    capture_all_procedures: bool,
    link_unit: bool,
    capture_excerpts: bool,
    capture_code_locations: bool,
    emit_object: bool,
    executor: ?Executor,
    reuse_same_program: ?*const NativeProcCompiler.Retained,
) CompilationError!CompilationResult {
    const exports_procs = for (proc_specs) |proc| {
        if (proc.exported) break true;
    } else false;
    if (!capture_all_procedures and !link_unit and entrypoints.len == 0 and static_data_exports.len == 0 and !exports_procs) {
        return CompilationError.NoEntrypoints;
    }

    const backend_setup_started_ns = if (timing) |timings| timings.start() else 0;
    var static_strings = StaticStringData.build(allocator, lir_store, target) catch {
        return CompilationError.OutOfMemory;
    };
    defer static_strings.deinit();

    // Initialize the code generator
    var codegen = CodeGen.initWithCapturePrefix(
        allocator,
        lir_store,
        layout_store,
        static_strings.view(),
        erased_capture_prefix,
        target.cpuLevel(),
    ) catch return CompilationError.OutOfMemory;
    defer codegen.deinit();

    // Set object file mode to generate relocatable symbol references instead of direct pointers
    codegen.generation_mode = .object_file;
    codegen.setStaticDataSymbols(static_data_exports) catch return CompilationError.OutOfMemory;
    codegen.enable_default_platform_runtime = enable_default_platform_runtime;
    var vector_procs = try findVectorProcs(CodeGen, allocator, lir_store, layout_store, proc_specs);
    defer vector_procs.deinit(allocator);
    codegen.vector_procs = &vector_procs;

    const static_rc_helpers = static_data_export.collectRequiredRcHelpers(allocator, static_data_exports) catch {
        return CompilationError.OutOfMemory;
    };
    defer allocator.free(static_rc_helpers);
    if (timing) |timings| timings.finish(backend_setup_started_ns, .backend_setup);

    // Native emission includes the transitive RC-helper closure. Do not time
    // or compile static-export helpers a second time.
    const procedure_instructions_started_ns = if (timing) |timings| timings.start() else 0;
    var demand = std.ArrayList(lir.LIR.LirProcSpecId).empty;
    defer demand.deinit(allocator);
    for (proc_specs, 0..) |proc, index| {
        // A procedure another object of the link defines is a symbol here,
        // never code (`LIR.LirProcSpec.linked`).
        if (proc.is_static_initializer or proc.linked or (proc.external)) continue;
        demand.append(allocator, @fromBackingInt(@intCast(index))) catch return CompilationError.OutOfMemory;
    }
    var native_metrics: NativeProcCompiler.Metrics = .{};
    var native_timing = ObjectFileCompiler.Timing.nativeTiming(timing);
    var retained = try NativeProcCompiler.run(CodeGen, allocator, &codegen, demand.items, .{
        .target = target,
        .executor = executor,
        .reuse_same_program = reuse_same_program,
        .metrics_out = &native_metrics,
        .timing = if (native_timing) |*native| native else null,
        .static_helpers = static_rc_helpers,
        .constant_exports = static_data_exports,
    });
    ObjectFileCompiler.Timing.addNative(timing, native_timing);
    // Excerpt data remains borrowed by the destination until object encoding
    // and optional excerpt capture have finished.
    defer retained.deinit();
    const native_data = retained.dataItems(allocator) catch return CompilationError.OutOfMemory;
    defer allocator.free(native_data);
    if (timing) |timings| timings.snapshot_value.native_emission.add(native_metrics);
    if (timing) |timings| timings.finish(procedure_instructions_started_ns, .procedure_instructions);

    // Lay the program's code out canonically, so that whether each procedure
    // was compiled serially or in parallel, its emission order changes
    // nothing in the object (design.md
    // "Deterministic Dev Images"). The code generated so far is lifted into
    // excerpts and placed again, in arranged order and under canonical
    // names, into the code generator the object is encoded from.
    var symbol_relocations_started_ns = if (timing) |timings| timings.start() else 0;
    codegen.finishImage() catch return CompilationError.OutOfMemory;
    var catalog = CodeExcerpt.PreparedData.init(allocator, static_strings.exports, static_data_exports, .copy, native_data) catch return CompilationError.OutOfMemory;
    defer catalog.deinit();
    var staged = CodeExcerpt.extractCataloged(CodeGen, allocator, &codegen, proc_specs, layout_store, &catalog) catch |err| switch (err) {
        error.OutOfMemory => return CompilationError.OutOfMemory,
        error.NestedCodeRegion, error.UncoveredCode, error.DanglingReference, error.UnsupportedRelocation => invariant("arranged image extraction failed: {s}", .{@errorName(err)}),
    };
    defer staged.deinit();
    var host_visible = std.ArrayList(CodeExcerpt.DataItem).empty;
    defer host_visible.deinit(allocator);
    // The constants the host names. Only these bind globally: the rest of
    // the host-visible data is reached from them by relocation within this
    // object, and a content-named datum another object of the link also
    // carries must not clash with it.
    var exported_roots = std.StringHashMap(void).init(allocator);
    defer exported_roots.deinit();
    {
        var roots = std.ArrayList([]const u8).empty;
        defer roots.deinit(allocator);
        for (static_data_exports) |data_export| {
            if (!data_export.is_exported) continue;
            roots.append(allocator, data_export.symbol_name) catch return CompilationError.OutOfMemory;
            exported_roots.put(data_export.symbol_name, {}) catch return CompilationError.OutOfMemory;
        }
        CodeExcerpt.dataClosure(allocator, &catalog, roots.items, &host_visible) catch |err| switch (err) {
            error.OutOfMemory => return CompilationError.OutOfMemory,
            error.DanglingReference => invariant("a host-visible constant names a constant the program does not define", .{}),
        };
    }
    // Each refcount helper static data names, by the excerpt name of its
    // code, and the global name static data relocates to it by.
    var static_helper_names = std.StringHashMap(layout.RcHelperKey).init(allocator);
    defer {
        var names = static_helper_names.keyIterator();
        while (names.next()) |name| allocator.free(name.*);
        static_helper_names.deinit();
    }
    var helper_aliases = std.StringHashMap([]const u8).init(allocator);
    defer {
        var aliases = helper_aliases.keyIterator();
        while (aliases.next()) |alias| allocator.free(alias.*);
        helper_aliases.deinit();
    }
    for (static_rc_helpers) |helper_key| {
        const name = LirCodeGenMod.compiledRcHelperSymbolName(allocator, layout_store, LirCodeGenMod.staticDataRcHelperKey(helper_key, CodeGen.code_abi)) catch return CompilationError.OutOfMemory;
        const gop = static_helper_names.getOrPut(name) catch {
            allocator.free(name);
            return CompilationError.OutOfMemory;
        };
        if (gop.found_existing) {
            allocator.free(name);
            continue;
        }
        gop.value_ptr.* = helper_key;
        const alias = static_data_export.atomicRcHelperSymbolName(allocator, layout_store, helper_key) catch return CompilationError.OutOfMemory;
        helper_aliases.put(alias, gop.key_ptr.*) catch {
            allocator.free(alias);
            return CompilationError.OutOfMemory;
        };
    }
    // A linked program's image holds the code its roots reach, however its
    // procedures were emitted; excerpt capture retains every procedure.
    var reachable: ?CodeExcerpt.Set = null;
    defer if (reachable) |*retained_set| retained_set.deinit();
    if (!capture_all_procedures) {
        // The code the program's roots reach: its entrypoints', and that of
        // every procedure it defines for other objects of its link.
        var root_procs = std.ArrayList(lir.ProcIdentity).empty;
        defer root_procs.deinit(allocator);
        for (entrypoints) |entrypoint| root_procs.append(allocator, proc_specs[@backingInt(entrypoint.proc)].identity) catch return CompilationError.OutOfMemory;
        for (proc_specs) |proc| {
            if (proc.exported) root_procs.append(allocator, proc.identity) catch return CompilationError.OutOfMemory;
        }
        var root_data = std.ArrayList([]const u8).empty;
        defer root_data.deinit(allocator);
        for (host_visible.items) |item| root_data.append(allocator, item.name) catch return CompilationError.OutOfMemory;
        reachable = CodeExcerpt.retainReachable(allocator, &staged, &catalog, .{
            .procs = root_procs.items,
            .data = root_data.items,
            .helper_aliases = &helper_aliases,
        }) catch return CompilationError.OutOfMemory;
    }
    var canonical = CodeExcerpt.arrange(allocator, if (reachable) |*retained_set| retained_set else &staged, host_visible.items) catch return CompilationError.OutOfMemory;
    defer canonical.deinit();
    switch (comptime CodeGen.code_abi.isa()) {
        .arm32 => {
            // Only a program is refused for a vector: capturing every
            // procedure keeps each one, as a library unit's pieces do. The
            // size limit holds either way, since `final` patches the calls
            // between whatever it keeps.
            if (reachable != null) try checkArm32Vectors(canonical.set.excerpts);
            try checkArm32Size(canonical.set.excerpts);
        },
        .aarch64, .x86_64 => {},
    }

    var final = CodeGen.initWithCapturePrefix(
        allocator,
        lir_store,
        layout_store,
        static_strings.view(),
        erased_capture_prefix,
        target.cpuLevel(),
    ) catch return CompilationError.OutOfMemory;
    defer final.deinit();
    final.generation_mode = .object_file;
    final.enable_default_platform_runtime = enable_default_platform_runtime;
    final.vector_procs = &vector_procs;

    var procs_by_identity = std.AutoHashMap(lir.ProcIdentity, lir.LIR.LirProcSpecId).init(allocator);
    defer procs_by_identity.deinit();
    for (proc_specs, 0..) |proc, index| {
        if (proc.is_static_initializer or proc.linked) continue;
        procs_by_identity.put(proc.identity, @fromBackingInt(@intCast(@as(u32, @intCast(index))))) catch return CompilationError.OutOfMemory;
    }
    var helper_keys = CodeExcerpt.HelperKeys.init(allocator);
    defer {
        var names = helper_keys.keyIterator();
        while (names.next()) |name| allocator.free(name.*);
        helper_keys.deinit();
    }
    {
        const compiled_helpers = codegen.compiledRcHelpers(allocator) catch return CompilationError.OutOfMemory;
        defer allocator.free(compiled_helpers);
        for (compiled_helpers) |helper| {
            const name = LirCodeGenMod.compiledRcHelperSymbolName(allocator, layout_store, helper.key) catch return CompilationError.OutOfMemory;
            const gop = helper_keys.getOrPut(name) catch {
                allocator.free(name);
                return CompilationError.OutOfMemory;
            };
            if (gop.found_existing) {
                allocator.free(name);
                continue;
            }
            gop.value_ptr.* = helper.key;
        }
    }
    var assembled = CodeExcerpt.assembleArranged(CodeGen, allocator, &final, &canonical.set, &procs_by_identity, &helper_keys) catch return CompilationError.OutOfMemory;
    defer assembled.deinit(allocator);
    const starts = assembled.starts;

    var symbols = std.ArrayList(SymbolDefinition).empty;
    defer symbols.deinit(allocator);

    var rodata: Rodata = .{};
    defer rodata.deinit(allocator);

    var rodata_relocations = std.ArrayList(ObjectWriter.IndexedDataRelocation).empty;
    defer rodata_relocations.deinit(allocator);
    var zero_fill_size: u64 = 0;

    var owned_proc_symbol_names = std.ArrayList([]u8).empty;
    defer {
        for (owned_proc_symbol_names.items) |name| allocator.free(name);
        owned_proc_symbol_names.deinit(allocator);
    }

    var dwarf_procs = std.ArrayList(Dwarf.ProcEntry).empty;
    defer dwarf_procs.deinit(allocator);

    {
        // Every constant the code names, and every host-visible constant
        // with every constant it names, in name order.
        const data_exports = allocator.alloc(static_data_export.StaticDataExport, canonical.data.len) catch return CompilationError.OutOfMemory;
        defer allocator.free(data_exports);
        var data_relocations = std.ArrayList([]static_data_export.StaticDataRelocation).empty;
        defer {
            for (data_relocations.items) |relocations| allocator.free(relocations);
            data_relocations.deinit(allocator);
        }
        for (canonical.data, data_exports) |datum, *out| {
            const item = datum.item;
            const relocations = allocator.alloc(static_data_export.StaticDataRelocation, item.relocations.len) catch return CompilationError.OutOfMemory;
            data_relocations.append(allocator, relocations) catch {
                allocator.free(relocations);
                return CompilationError.OutOfMemory;
            };
            for (item.relocations, relocations) |relocation, *relocation_out| relocation_out.* = .{
                .offset = relocation.offset,
                .target_symbol_name = relocation.name,
                .target = .named,
                .addend = relocation.addend,
                .kind = if (relocation.function) .function_pointer else .address,
            };
            const exported = datum.host_visible and exported_roots.contains(item.name);
            out.* = .{
                .symbol_name = item.name,
                .bytes = item.bytes,
                .symbol_offset = item.symbol_offset,
                .alignment = item.alignment,
                .is_global = exported,
                .is_exported = exported,
                .relocations = relocations,
            };
        }
        try appendStaticDataExports(allocator, &final.codegen.symbols, data_exports, &rodata, &zero_fill_size, &rodata_relocations, &symbols, null);
    }

    {
        var seen_proc_symbol_names = std.StringHashMap(void).init(allocator);
        defer seen_proc_symbol_names.deinit();
        for (canonical.set.excerpts, starts) |excerpt, start| switch (excerpt.kind) {
            .proc => |identity| {
                const frame = excerpt.frame orelse invariant("a procedure excerpt had no frame", .{});
                const symbol_name = static_data_export.procSymbolName(allocator, identity) catch return CompilationError.OutOfMemory;
                owned_proc_symbol_names.append(allocator, symbol_name) catch {
                    allocator.free(symbol_name);
                    return CompilationError.OutOfMemory;
                };
                if ((seen_proc_symbol_names.getOrPut(symbol_name) catch return CompilationError.OutOfMemory).found_existing) {
                    invariant("ObjectFileCompiler invariant violated: two procedures share the symbol {s}", .{symbol_name});
                }
                // A procedure the program defines for other objects of its
                // link (`LIR.LirProcSpec.exported`) binds globally.
                const exported = if (procs_by_identity.get(identity)) |proc_id| proc_specs[@backingInt(proc_id)].exported else false;
                appendDefinition(allocator, &final.codegen.symbols, &symbols, .{
                    .name = symbol_name,
                    .offset = start,
                    .size = excerpt.code.len,
                    .is_global = capture_all_procedures or exported,
                    .is_function = true,
                    .is_external = false,
                    .section = .text,
                    .prologue_size = frame.prologue_size,
                    .stack_alloc = frame.stack_alloc,
                    .frame_size = frame.frame_size,
                    .callee_saved_mask = frame.callee_saved_mask,
                    .epilogue_offset = frame.epilogue_offset,
                    .uses_frame_pointer = frame.uses_frame_pointer,
                }) catch return CompilationError.OutOfMemory;
                dwarf_procs.append(allocator, .{
                    .name = if (excerpt.name.len != 0) excerpt.name else symbol_name,
                    .code_start = start,
                    .code_size = excerpt.code.len,
                    .loc = excerpt.loc,
                }) catch return CompilationError.OutOfMemory;
            },
            .rc_helper => |name| {
                // A helper compiled inline after a procedure body gets a
                // local symbol and a debug entry of its own, so a frame
                // inside one is named rather than attributed to whichever
                // procedure precedes it.
                const frame = excerpt.frame orelse continue;
                const static_helper = static_helper_names.get(name);
                const symbol_name = if (static_helper) |helper_key|
                    static_data_export.atomicRcHelperSymbolName(allocator, layout_store, helper_key) catch return CompilationError.OutOfMemory
                else
                    allocator.dupe(u8, name) catch return CompilationError.OutOfMemory;
                owned_proc_symbol_names.append(allocator, symbol_name) catch {
                    allocator.free(symbol_name);
                    return CompilationError.OutOfMemory;
                };
                appendDefinition(allocator, &final.codegen.symbols, &symbols, .{
                    .name = symbol_name,
                    .offset = start + excerpt.entry,
                    .size = excerpt.code.len - excerpt.entry,
                    .is_global = static_helper != null,
                    .is_function = true,
                    .is_external = false,
                    .is_hidden = static_helper != null,
                    .section = .text,
                    .prologue_size = frame.prologue_size,
                    .stack_alloc = frame.stack_alloc,
                    .frame_size = frame.frame_size,
                    .callee_saved_mask = frame.callee_saved_mask,
                    .epilogue_offset = frame.epilogue_offset,
                    .uses_frame_pointer = frame.uses_frame_pointer,
                }) catch return CompilationError.OutOfMemory;
                if (static_helper == null) dwarf_procs.append(allocator, .{
                    .name = symbol_name,
                    .code_start = start + excerpt.entry,
                    .code_size = excerpt.code.len - excerpt.entry,
                    .loc = .none,
                }) catch return CompilationError.OutOfMemory;
            },
            .entrypoint, .message_pool_run, .branch_island => {},
        };
    }
    if (timing) |timings| timings.finish(symbol_relocations_started_ns, .symbol_relocations);

    // Generate entrypoint wrappers
    const entrypoint_instructions_started_ns = if (timing) |timings| timings.start() else 0;
    for (entrypoints) |entrypoint| {
        const export_info = try final.generateEntrypointWrapper(
            entrypoint.symbol_name,
            entrypoint.proc,
            entrypoint.arg_layouts,
            entrypoint.ret_layout,
        );

        appendDefinition(allocator, &final.codegen.symbols, &symbols, .{
            .name = entrypoint.symbol_name,
            .offset = export_info.offset,
            .size = export_info.size,
            .is_global = true,
            .is_function = true,
            .is_external = false,
            .section = .text,
            // Unwind metadata for Windows object files.
            .prologue_size = export_info.prologue_size,
            .stack_alloc = export_info.stack_alloc,
            .frame_size = export_info.frame_size,
            .callee_saved_mask = export_info.callee_saved_mask,
            .epilogue_offset = export_info.epilogue_offset,
            .uses_frame_pointer = export_info.uses_frame_pointer,
        }) catch {
            return CompilationError.OutOfMemory;
        };
    }
    try checkArm32Wrapped(CodeGen, final.codegen.currentOffset());
    if (timing) |timings| timings.finish(entrypoint_instructions_started_ns, .entrypoint_instructions);

    // Get generated code and relocations
    symbol_relocations_started_ns = if (timing) |timings| timings.start() else 0;
    final.finishImage() catch return CompilationError.OutOfMemory;
    // `ROC_DEV_EXCERPT_ROUNDTRIP` makes every object compile also assemble the
    // program from its own procedure excerpts and panic if the result differs.
    if (dev_diagnostics.isSet(.dev_excerpt_roundtrip)) {
        var fresh = CodeGen.initWithCapturePrefix(
            allocator,
            lir_store,
            layout_store,
            static_strings.view(),
            erased_capture_prefix,
            target.cpuLevel(),
        ) catch return CompilationError.OutOfMemory;
        defer fresh.deinit();
        fresh.generation_mode = .object_file;
        fresh.setStaticDataSymbols(static_data_exports) catch return CompilationError.OutOfMemory;
        fresh.enable_default_platform_runtime = enable_default_platform_runtime;
        fresh.vector_procs = &vector_procs;
        CodeExcerpt.verifyRoundTrip(CodeGen, allocator, &final, &fresh, proc_specs, layout_store, static_strings.exports) catch |err| switch (err) {
            error.OutOfMemory => return CompilationError.OutOfMemory,
            error.NestedCodeRegion,
            error.UncoveredCode,
            error.DanglingReference,
            error.UnsupportedRelocation,
            error.UnknownProcIdentity,
            error.UnknownRcHelper,
            error.RoundTripMismatch,
            => invariant("dev excerpt round trip failed: {s}", .{@errorName(err)}),
        };
    }
    const code = final.getGeneratedCode();
    const relocations = final.getRelocations();

    var resolved = try resolveObjectSymbols(allocator, &final.codegen.symbols, symbols.items, relocations);
    defer resolved.deinit(allocator);
    if (timing) |timings| timings.finish(symbol_relocations_started_ns, .symbol_relocations);

    const object_bytes: []const u8 = if (emit_object)
        try encodeObject(allocator, lir_store, target, &final, code, rodata.bytes(), zero_fill_size, resolved.symbols, relocations, rodata_relocations.items, dwarf_procs.items, timing)
    else
        &.{};
    errdefer allocator.free(object_bytes);

    var excerpts: ?CodeExcerpt.Set = null;
    if (capture_all_procedures or capture_excerpts) {
        const canonical_data = allocator.alloc(CodeExcerpt.DataItem, canonical.data.len) catch return CompilationError.OutOfMemory;
        defer allocator.free(canonical_data);
        for (canonical.data, canonical_data) |datum, *item| item.* = datum.item;
        excerpts = CodeExcerpt.extract(CodeGen, allocator, &final, proc_specs, layout_store, &.{}, &.{}, canonical_data) catch |err| switch (err) {
            error.OutOfMemory => return CompilationError.OutOfMemory,
            error.NestedCodeRegion, error.UncoveredCode, error.DanglingReference, error.UnsupportedRelocation => invariant("native excerpt extraction failed: {s}", .{@errorName(err)}),
        };
    }

    errdefer if (excerpts) |*set| set.deinit();
    return CompilationResult{
        .object_bytes = object_bytes,
        .allocator = allocator,
        .excerpts = excerpts,
        .code_locations = if (capture_code_locations) try encodeCodeLocations(allocator, lir_store, &final) else &.{},
    };
}

/// The `CodeLocations` of a finished code generator's code.
fn encodeCodeLocations(allocator: Allocator, lir_store: *const LirStore, codegen: anytype) Allocator.Error![]const u8 {
    const code_regions = codegen.codeRegions();
    const regions = try allocator.alloc(CodeLocations.CodeRange, code_regions.len);
    defer allocator.free(regions);
    for (code_regions, regions) |source, *region| region.* = .{ .start = @intCast(source.start), .end = @intCast(source.end) };
    const line_entries = codegen.getLineEntries();
    const lines = try allocator.alloc(CodeLocations.Line, line_entries.len);
    defer allocator.free(lines);
    for (line_entries, lines) |source, *line| line.* = .{ .offset = source.offset, .loc = source.loc, .region = source.region };
    const failure_sites = codegen.getFailureSites();
    const sites = try allocator.alloc(CodeLocations.Site, failure_sites.len);
    defer allocator.free(sites);
    for (failure_sites, sites) |source, *site| site.* = .{ .offset = source.offset, .meaning = source.meaning };
    const files = try allocator.alloc(@import("base").SourceFileEntry, lir_store.sourceFileCount());
    defer allocator.free(files);
    for (files, 0..) |*file, index| file.* = .{
        .name = lir_store.sourceFileName(@intCast(index)),
        .qualified_name = lir_store.sourceFileQualifiedName(@intCast(index)),
        .module_identity = lir_store.sourceFileModuleIdentity(@intCast(index)),
    };
    return try CodeLocations.encode(allocator, .{ .regions = regions, .lines = lines, .sites = sites, .files = files });
}

/// Encode the compiled program as an object file with DWARF line tables
/// built from the line entries recorded during code generation.
fn encodeObject(
    allocator: Allocator,
    lir_store: *const LirStore,
    target: RocTarget,
    codegen: anytype,
    code: []const u8,
    rodata: UnitImage.PiecedBytes,
    zero_fill_size: u64,
    symbols: []const ObjectWriter.Symbol,
    relocations: []const IndexedRelocation,
    rodata_relocations: []const ObjectWriter.IndexedDataRelocation,
    dwarf_procs: []const Dwarf.ProcEntry,
    timing: ?*ObjectFileCompiler.Timing,
) CompilationError![]const u8 {
    var dwarf_sections = try buildDwarf(allocator, lir_store, target, codegen, code, dwarf_procs, timing);
    defer dwarf_sections.deinit(allocator);
    return encodeObjectWithDwarf(allocator, target, codegen, code, rodata, zero_fill_size, symbols, relocations, rodata_relocations, &dwarf_sections, timing);
}

/// Encode the compiled program as an object file carrying `dwarf_sections`.
fn encodeObjectWithDwarf(
    allocator: Allocator,
    target: RocTarget,
    codegen: anytype,
    code: []const u8,
    rodata: UnitImage.PiecedBytes,
    zero_fill_size: u64,
    symbols: []const ObjectWriter.Symbol,
    relocations: []const IndexedRelocation,
    rodata_relocations: []const ObjectWriter.IndexedDataRelocation,
    dwarf_sections: *const Dwarf.Sections,
    timing: ?*ObjectFileCompiler.Timing,
) CompilationError![]const u8 {
    const object_encoding_started_ns = if (timing) |timings| timings.start() else 0;
    var output = std.ArrayList(u8).empty;
    errdefer output.deinit(allocator);

    ObjectWriter.generateIndexedObjectFileWithDebug(
        allocator,
        target,
        code,
        rodata,
        zero_fill_size,
        symbols,
        relocations,
        rodata_relocations,
        .{ .functions = codegen.getUnwindFunctions(), .marks = codegen.getUnwindMarks() },
        .of(target),
        .{
            .line = dwarf_sections.debug_line,
            .abbrev = dwarf_sections.debug_abbrev,
            .info = dwarf_sections.debug_info,
            .line_relocs = dwarf_sections.line_relocs,
            .info_relocs = dwarf_sections.info_relocs,
        },
        &output,
    ) catch |err| switch (err) {
        error.OutOfMemory => return CompilationError.OutOfMemory,
        error.UnsupportedTarget => return CompilationError.UnsupportedTarget,
    };

    const object_bytes = output.toOwnedSlice(allocator) catch return CompilationError.OutOfMemory;
    if (timing) |timings| timings.finish(object_encoding_started_ns, .object_encoding);
    return object_bytes;
}

/// The debug sections of a finished code generator's code.
fn buildDwarf(
    allocator: Allocator,
    lir_store: *const LirStore,
    target: RocTarget,
    codegen: anytype,
    code: []const u8,
    dwarf_procs: []const Dwarf.ProcEntry,
    timing: ?*ObjectFileCompiler.Timing,
) CompilationError!Dwarf.Sections {
    const dwarf_started_ns = if (timing) |timings| timings.start() else 0;
    const source_file_names = allocator.alloc([]const u8, lir_store.sourceFileCount()) catch {
        return CompilationError.OutOfMemory;
    };
    defer allocator.free(source_file_names);
    for (source_file_names, 0..) |*name, i| {
        name.* = lir_store.sourceFileName(@intCast(i));
    }
    const dwarf_sections = Dwarf.build(
        allocator,
        "roc dev",
        switch (TargetUsize.fromPtrBitWidth(target.ptrBitWidth())) {
            .u32 => .four,
            .u64 => .eight,
        },
        source_file_names,
        codegen.getLineEntries(),
        dwarf_procs,
        code.len,
    ) catch return CompilationError.OutOfMemory;
    if (timing) |timings| timings.finish(dwarf_started_ns, .dwarf);
    return dwarf_sections;
}

/// The unit image of a finished composition: its object's contents in the
/// form `UnitImage` reads an object into (`ObjectWriter.indexedImageObject`),
/// built with the code references its assembly patched in place.
fn buildCompositionImage(
    allocator: Allocator,
    target: RocTarget,
    codegen: anytype,
    code: []const u8,
    rodata: UnitImage.PiecedBytes,
    zero_fill_size: u64,
    symbols: []const ObjectWriter.Symbol,
    relocations: []const IndexedRelocation,
    rodata_relocations: []const ObjectWriter.IndexedDataRelocation,
    dwarf_sections: *const Dwarf.Sections,
    patched: *const PatchedRefs,
    timing: ?*ObjectFileCompiler.Timing,
) CompilationError![]align(UnitImage.alignment.toByteUnits()) u8 {
    const image_started = ObjectFileCompiler.Timing.startDetail(timing);
    defer _ = ObjectFileCompiler.Timing.lapDetail(timing, image_started, "unit_image_ns");
    var arena_state = std.heap.ArenaAllocator.init(allocator);
    defer arena_state.deinit();
    const object = ObjectWriter.indexedImageObject(arena_state.allocator(), target, code, rodata, zero_fill_size, symbols, relocations, rodata_relocations, .{ .functions = codegen.getUnwindFunctions(), .marks = codegen.getUnwindMarks() }, .of(target), .{
        .line = dwarf_sections.debug_line,
        .abbrev = dwarf_sections.debug_abbrev,
        .info = dwarf_sections.debug_info,
        .line_relocs = dwarf_sections.line_relocs,
        .info_relocs = dwarf_sections.info_relocs,
    }, true) catch |err| switch (err) {
        error.OutOfMemory => return CompilationError.OutOfMemory,
        error.UnsupportedTarget => return CompilationError.UnsupportedTarget,
        error.InvalidObject,
        error.UnsupportedSection,
        error.UnsupportedSymbol,
        error.UnsupportedRelocation,
        error.DuplicateDefinition,
        error.RelocationOutOfRange,
        error.ImageTooLarge,
        => invariant("the dev backend's object for a unit is not convertible into a unit image: {s}", .{@errorName(err)}),
    };
    return UnitImage.buildObjects(allocator, &.{object}, .{
        .keep_debug = true,
        // Code reached only through references the image cannot see keeps
        // the whole image together.
        .atoms = patched.atoms(),
        .pool_names = patched.pool_names.items,
        .debug_pieces = dwarf_sections.pieces(),
    }) catch |err| switch (err) {
        error.OutOfMemory => return CompilationError.OutOfMemory,
        error.InvalidObject,
        error.UnsupportedSection,
        error.UnsupportedSymbol,
        error.UnsupportedRelocation,
        error.DuplicateDefinition,
        error.RelocationOutOfRange,
        error.ImageTooLarge,
        => invariant("the dev backend's object for a unit is not convertible into a unit image: {s}", .{@errorName(err)}),
    };
}

const SymbolDefinition = struct {
    id: SymbolTable.Id,
    symbol: ObjectWriter.Symbol,
};

fn appendDefinition(
    allocator: Allocator,
    table: *SymbolTable.Table,
    definitions: *std.ArrayList(SymbolDefinition),
    symbol: ObjectWriter.Symbol,
) Allocator.Error!void {
    const id = try table.internEmitted(allocator, symbol.name);
    try definitions.append(allocator, .{ .id = id, .symbol = symbol });
}

/// Final symbol metadata is indexed by the IDs assigned during code generation.
const ResolvedObjectSymbols = struct {
    symbols: []ObjectWriter.Symbol,

    fn deinit(self: *ResolvedObjectSymbols, allocator: Allocator) void {
        allocator.free(self.symbols);
    }
};

fn resolveObjectSymbols(
    allocator: Allocator,
    table: *SymbolTable.Table,
    definitions: []const SymbolDefinition,
    relocations: []const IndexedRelocation,
) CompilationError!ResolvedObjectSymbols {
    const symbols = allocator.alloc(ObjectWriter.Symbol, table.names.items.len) catch return CompilationError.OutOfMemory;
    for (table.names.items, symbols) |name, *symbol| symbol.* = .{
        .name = name,
        .offset = 0,
        .size = 0,
        .is_global = false,
        .is_function = false,
        .is_external = true,
        .section = .undef,
    };
    for (relocations) |relocation| switch (relocation) {
        .linked_function => |function| {
            symbols[@backingInt(function.symbol)].is_function = true;
        },
        .linked_data, .local_data, .retired => {},
    };
    for (definitions) |definition| {
        const symbol = &symbols[@backingInt(definition.id)];
        std.debug.assert(symbol.is_external);
        symbol.* = definition.symbol;
    }
    for (table.required_definitions.items) |id| {
        std.debug.assert(!symbols[@backingInt(id)].is_external);
    }
    return .{ .symbols = symbols };
}

/// An object's read-only data as its writer is given it: each export a
/// piece at its aligned offset, borrowed from the export, so the data is
/// copied once, into what the writer writes.
const Rodata = struct {
    len: usize = 0,
    pieces: std.ArrayList(UnitImage.SectionPiece) = .empty,

    fn deinit(self: *Rodata, allocator: Allocator) void {
        self.pieces.deinit(allocator);
    }

    fn bytes(self: *const Rodata) UnitImage.PiecedBytes {
        return .{ .len = self.len, .pieces = self.pieces.items };
    }
};

fn appendStaticDataExports(
    allocator: Allocator,
    table: *SymbolTable.Table,
    exports: []const StaticDataExport,
    rodata: *Rodata,
    zero_fill_size: *u64,
    relocations: *std.ArrayList(ObjectWriter.IndexedDataRelocation),
    symbols: *std.ArrayList(SymbolDefinition),
    /// Receives the read-only data offset where each stored datum starts,
    /// when non-null.
    data_starts: ?*std.ArrayList(u64),
) CompilationError!void {
    const data_symbols = allocator.alloc(SymbolTable.Id, exports.len) catch return CompilationError.OutOfMemory;
    defer allocator.free(data_symbols);
    for (exports, data_symbols) |data_export, *id| id.* = table.internEmitted(allocator, data_export.symbol_name) catch return CompilationError.OutOfMemory;
    var functions = collections.DenseMap(lir.LIR.LirProcSpecId, SymbolTable.Id).init(allocator);
    defer functions.deinit();
    var helpers = std.AutoHashMap(layout.RcHelperKey, SymbolTable.Id).init(allocator);
    defer helpers.deinit();
    for (exports, data_symbols) |data_export, definition_id| {
        const start = rodata.len;
        try appendStaticDataExport(allocator, data_export, definition_id, rodata, zero_fill_size, symbols);
        // A zero-fill export has no relocations, so this offset is only ever
        // used for exports placed in readonly data.
        const aligned_offset = std.mem.alignForward(usize, start, @intCast(data_export.alignment));
        if (data_starts) |starts| if (!isZeroFillExport(data_export)) starts.append(allocator, aligned_offset) catch return CompilationError.OutOfMemory;
        // A data symbol named by the relocation before is the symbol it
        // interned: a list of copies of one value names it once per item.
        var previous_data: ?struct { name: []const u8, id: SymbolTable.Id } = null;
        for (data_export.relocations) |relocation| {
            const id = switch (relocation.target) {
                .data_symbol => |target| data_symbols[@backingInt(target)],
                .named => blk: {
                    if (relocation.procedure.get()) |proc| {
                        if (functions.get(proc)) |id| break :blk id;
                        const id = table.internEmitted(allocator, relocation.target_symbol_name) catch return CompilationError.OutOfMemory;
                        functions.put(proc, id) catch return CompilationError.OutOfMemory;
                        break :blk id;
                    }
                    if (relocation.rc_helper) |helper| {
                        if (helpers.get(helper)) |id| break :blk id;
                        const id = table.internEmitted(allocator, relocation.target_symbol_name) catch return CompilationError.OutOfMemory;
                        helpers.put(helper, id) catch return CompilationError.OutOfMemory;
                        break :blk id;
                    }
                    if (previous_data) |previous| if (std.mem.eql(u8, previous.name, relocation.target_symbol_name)) break :blk previous.id;
                    const id = table.internEmitted(allocator, relocation.target_symbol_name) catch return CompilationError.OutOfMemory;
                    previous_data = .{ .name = relocation.target_symbol_name, .id = id };
                    break :blk id;
                },
            };
            relocations.append(allocator, .{
                .offset = @as(u64, @intCast(aligned_offset)) + relocation.offset,
                .symbol = id,
                .addend = relocation.addend,
            }) catch return CompilationError.OutOfMemory;
        }
    }
}

/// Whether an export is stored as zero-fill: bytes that are all zero and stay
/// zero after linking, which excludes anything a relocation writes into.
pub fn isZeroFillExport(data_export: StaticDataExport) bool {
    if (data_export.bytes.len == 0 or data_export.relocations.len != 0) return false;
    return std.mem.allEqual(u8, data_export.bytes, 0);
}

fn appendStaticDataExport(
    allocator: Allocator,
    data_export: StaticDataExport,
    id: SymbolTable.Id,
    rodata: *Rodata,
    zero_fill_size: *u64,
    static_data_symbols: *std.ArrayList(SymbolDefinition),
) CompilationError!void {
    const alignment = @as(usize, @intCast(data_export.alignment));
    const symbol_offset: usize = @intCast(data_export.symbol_offset);
    if (builtin.mode == .debug and symbol_offset > data_export.bytes.len) {
        invariant(
            "ObjectFileCompiler invariant violated: static data symbol offset {d} exceeds byte length {d}",
            .{ data_export.symbol_offset, data_export.bytes.len },
        );
    }
    if (isZeroFillExport(data_export)) {
        // The object declares the extent and stores none of the zeros.
        const zero_fill_offset = std.mem.alignForward(u64, zero_fill_size.*, alignment);
        zero_fill_size.* = zero_fill_offset + data_export.bytes.len;
        static_data_symbols.append(allocator, .{ .id = id, .symbol = .{
            .name = data_export.symbol_name,
            .offset = zero_fill_offset + symbol_offset,
            .size = data_export.bytes.len - symbol_offset,
            .is_global = data_export.is_global,
            .is_function = false,
            .is_external = false,
            .is_hidden = !data_export.is_exported,
            .section = .zero_fill,
        } }) catch {
            return CompilationError.OutOfMemory;
        };
        return;
    }
    const aligned_offset = std.mem.alignForward(usize, rodata.len, alignment);
    rodata.pieces.append(allocator, .{ .offset = aligned_offset, .bytes = data_export.bytes }) catch {
        return CompilationError.OutOfMemory;
    };
    rodata.len = aligned_offset + data_export.bytes.len;

    static_data_symbols.append(allocator, .{ .id = id, .symbol = .{
        .name = data_export.symbol_name,
        .offset = aligned_offset + symbol_offset,
        .size = data_export.bytes.len - symbol_offset,
        .is_global = data_export.is_global,
        .is_function = false,
        .is_external = false,
        .is_hidden = !data_export.is_exported,
        .section = .rodata,
    } }) catch {
        return CompilationError.OutOfMemory;
    };
}

fn compileStaticDataObjectBytes(
    allocator: Allocator,
    static_data_exports: []const StaticDataExport,
    target: RocTarget,
) CompilationError!CompilationResult {
    if (static_data_exports.len == 0) {
        return CompilationError.NoEntrypoints;
    }

    var table: SymbolTable.Table = .{};
    defer table.deinit(allocator);

    var symbols = std.ArrayList(SymbolDefinition).empty;
    defer symbols.deinit(allocator);

    var rodata: Rodata = .{};
    defer rodata.deinit(allocator);

    var rodata_relocations = std.ArrayList(ObjectWriter.IndexedDataRelocation).empty;
    defer rodata_relocations.deinit(allocator);
    var zero_fill_size: u64 = 0;

    try appendStaticDataExports(allocator, &table, static_data_exports, &rodata, &zero_fill_size, &rodata_relocations, &symbols, null);

    // This object is linked separately from generated code. LLVM constant
    // expressions can reference any backing named by a frozen relocation,
    // including allocations private to the program. Give those definitions
    // cross-object binding while retaining their explicit hidden visibility.
    // Combined code/data objects keep the materializer's local bindings.
    for (symbols.items) |*definition| definition.symbol.is_global = true;

    var resolved = try resolveObjectSymbols(allocator, &table, symbols.items, &.{});
    defer resolved.deinit(allocator);

    var output = std.ArrayList(u8).empty;
    errdefer output.deinit(allocator);

    ObjectWriter.generateIndexedObjectFileWithDebug(
        allocator,
        target,
        &.{},
        rodata.bytes(),
        zero_fill_size,
        resolved.symbols,
        &.{},
        rodata_relocations.items,
        .{},
        // No code: nothing to branch to.
        .of(target),
        null,
        &output,
    ) catch |err| switch (err) {
        error.OutOfMemory => return CompilationError.OutOfMemory,
        error.UnsupportedTarget => return CompilationError.UnsupportedTarget,
    };

    return .{
        .object_bytes = output.toOwnedSlice(allocator) catch return CompilationError.OutOfMemory,
        .allocator = allocator,
    };
}

/// A unit's literal backings and frozen constants, which the data catalogs
/// of its pieces borrow payload bytes from: their keeper (`CodeExcerpt.
/// DataOwner.initKeeper`) frees them when the last catalog retaining it goes.
const UnitExports = struct {
    allocator: Allocator,
    literal_backings: StaticStringData.Table,
    constants: []StaticDataExport,
    keeper: *CodeExcerpt.DataOwner,

    /// Keep `constants`, which the result owns even on failure, with the
    /// literal backings of `lir_store`. The caller holds the keeper's first
    /// reference.
    fn keep(allocator: Allocator, lir_store: *const LirStore, target: RocTarget, constants: []StaticDataExport) CompilationError!*UnitExports {
        errdefer static_data_export.deinitStaticData(allocator, constants);
        const self = allocator.create(UnitExports) catch return CompilationError.OutOfMemory;
        errdefer allocator.destroy(self);
        var literal_backings = StaticStringData.build(allocator, lir_store, target) catch return CompilationError.OutOfMemory;
        errdefer literal_backings.deinit();
        self.* = .{ .allocator = allocator, .literal_backings = literal_backings, .constants = constants, .keeper = undefined };
        self.keeper = CodeExcerpt.DataOwner.initKeeper(allocator, .{ .context = self, .release = release }) catch return CompilationError.OutOfMemory;
        return self;
    }

    fn release(context: *anyopaque) void {
        const self: *UnitExports = @ptrCast(@alignCast(context));
        self.literal_backings.deinit();
        static_data_export.deinitStaticData(self.allocator, self.constants);
        self.allocator.destroy(self);
    }
};

/// Runtime-to-comptime dispatch for compilation.
/// Uses inline for over RocTarget enum fields to select the correct LirCodeGen instantiation.
///
/// Only default-CPU targets are instantiated. A `v1` target compiles through
/// its default twin's instantiation and carries its CPU level as a runtime
/// field, so the baseline targets cost no extra monomorphizations: they select
/// different instruction sequences, not a different code generator.
fn compilePiecesWithCodeGen(
    comptime CodeGen: type,
    allocator: Allocator,
    lir_store: *const LirStore,
    layout_store: *const layout.Store,
    entrypoints: []const Entrypoint,
    exports: *const UnitExports,
    proc_specs: []const LirProcSpec,
    target: RocTarget,
    enable_default_platform_runtime: bool,
    erased_capture_prefix: u32,
    timing: ?*ObjectFileCompiler.Timing,
    executor: ?Executor,
    internal_entrypoints: bool,
    relocatable_expect_sites: bool,
) CompilationError!UnitPieces.Pieces {
    const backend_setup_started_ns = if (timing) |timings| timings.start() else 0;
    const static_data_exports = exports.constants;
    // Every catalog of the unit borrows the payload bytes of its literal
    // backings and constants, which the keeper holds as long as any of them.
    const borrowed: CodeExcerpt.PreparedData.ExportPayload = .{ .borrow = exports.keeper };
    var codegen = CodeGen.initWithCapturePrefix(
        allocator,
        lir_store,
        layout_store,
        exports.literal_backings.view(),
        erased_capture_prefix,
        target.cpuLevel(),
    ) catch return CompilationError.OutOfMemory;
    defer codegen.deinit();
    codegen.generation_mode = .object_file;
    codegen.setStaticDataSymbols(static_data_exports) catch return CompilationError.OutOfMemory;
    codegen.enable_default_platform_runtime = enable_default_platform_runtime;
    codegen.relocatable_expect_sites = relocatable_expect_sites;
    var vector_procs = try findVectorProcs(CodeGen, allocator, lir_store, layout_store, proc_specs);
    defer vector_procs.deinit(allocator);
    codegen.vector_procs = &vector_procs;
    const static_rc_helpers = static_data_export.collectRequiredRcHelpers(allocator, static_data_exports) catch return CompilationError.OutOfMemory;
    defer allocator.free(static_rc_helpers);
    if (timing) |timings| timings.finish(backend_setup_started_ns, .backend_setup);
    const procedure_instructions_started_ns = if (timing) |timings| timings.start() else 0;
    var demand = std.ArrayList(lir.LIR.LirProcSpecId).empty;
    defer demand.deinit(allocator);
    for (proc_specs, 0..) |proc, index| {
        if (proc.is_static_initializer or proc.linked or (proc.external)) continue;
        demand.append(allocator, @fromBackingInt(@intCast(index))) catch return CompilationError.OutOfMemory;
    }
    var native_metrics: NativeProcCompiler.Metrics = .{};
    var native_timing = ObjectFileCompiler.Timing.nativeTiming(timing);
    var retained = try NativeProcCompiler.run(CodeGen, allocator, &codegen, demand.items, .{
        .target = target,
        .executor = executor,
        .metrics_out = &native_metrics,
        .timing = if (native_timing) |*native| native else null,
        .static_helpers = static_rc_helpers,
        .constant_exports = static_data_exports,
        .export_payload = borrowed,
    });
    ObjectFileCompiler.Timing.addNative(timing, native_timing);
    defer retained.deinit();
    if (timing) |timings| timings.snapshot_value.native_emission.add(native_metrics);
    if (timing) |timings| timings.finish(procedure_instructions_started_ns, .procedure_instructions);
    // Entrypoint wrappers join the unit's image here, so they are lifted
    // out as pieces named by their symbols.
    const entrypoint_instructions_started_ns = if (timing) |timings| timings.start() else 0;
    if (internal_entrypoints) codegen.generation_mode = .shim_execution;
    for (entrypoints) |entrypoint| {
        _ = try codegen.generateEntrypointWrapper(entrypoint.symbol_name, entrypoint.proc, entrypoint.arg_layouts, entrypoint.ret_layout);
    }
    codegen.generation_mode = .object_file;
    try checkArm32Wrapped(CodeGen, codegen.codegen.currentOffset());
    if (timing) |timings| timings.finish(entrypoint_instructions_started_ns, .entrypoint_instructions);
    const extraction_started_ns = if (timing) |timings| timings.start() else 0;
    var detail_started = ObjectFileCompiler.Timing.startDetail(timing);
    codegen.finishImage() catch return CompilationError.OutOfMemory;
    detail_started = ObjectFileCompiler.Timing.lapDetail(timing, detail_started, "finish_image_ns");
    var catalog = CodeExcerpt.PreparedData.init(allocator, exports.literal_backings.exports, static_data_exports, borrowed, &.{}) catch return CompilationError.OutOfMemory;
    defer catalog.deinit();
    detail_started = ObjectFileCompiler.Timing.lapDetail(timing, detail_started, "catalog_ns");
    var staged = CodeExcerpt.extractCataloged(CodeGen, allocator, &codegen, proc_specs, layout_store, &catalog) catch |err| switch (err) {
        error.OutOfMemory => return CompilationError.OutOfMemory,
        error.NestedCodeRegion, error.UncoveredCode, error.DanglingReference, error.UnsupportedRelocation => invariant("unit piece extraction failed: {s}", .{@errorName(err)}),
    };
    defer staged.deinit();
    detail_started = ObjectFileCompiler.Timing.lapDetail(timing, detail_started, "piece_extraction_ns");
    // The unit's constants under their content names, so pieces of
    // different units can meet in one program.
    var arena = collections.SingleThreadArena.init(allocator);
    errdefer arena.deinit();
    const a = arena.allocator();
    var distinct_data = CodeExcerpt.DistinctData{ .arena = a };
    var named = CodeExcerpt.combineUnit(allocator, &staged, &distinct_data) catch return CompilationError.OutOfMemory;
    errdefer named.deinit();
    detail_started = ObjectFileCompiler.Timing.lapDetail(timing, detail_started, "content_naming_ns");
    var host_visible = std.ArrayList(CodeExcerpt.DataItem).empty;
    defer host_visible.deinit(allocator);
    {
        var roots = std.ArrayList([]const u8).empty;
        defer roots.deinit(allocator);
        for (static_data_exports) |data_export| {
            if (data_export.is_exported) roots.append(allocator, data_export.symbol_name) catch return CompilationError.OutOfMemory;
        }
        CodeExcerpt.dataClosure(allocator, &catalog, roots.items, &host_visible) catch |err| switch (err) {
            error.OutOfMemory => return CompilationError.OutOfMemory,
            error.DanglingReference => invariant("a host-visible constant names a constant the program does not define", .{}),
        };
    }
    // The closure is named by content, as the code's constants are, so a
    // host-visible constant and the code's copy of it are one constant when
    // the units compose.
    var exported_names = CodeExcerpt.ContentNames.initItems(allocator, host_visible.items) catch return CompilationError.OutOfMemory;
    defer exported_names.deinit();
    distinct_data.collect(&exported_names) catch return CompilationError.OutOfMemory;
    const exported_data = a.alloc(CodeExcerpt.DataItem, host_visible.items.len) catch return CompilationError.OutOfMemory;
    for (host_visible.items, exported_data) |item, *owned| owned.* = CodeExcerpt.renamedData(a, item, &exported_names) catch return CompilationError.OutOfMemory;
    const helper_aliases = a.alloc(UnitPieces.HelperAlias, static_rc_helpers.len) catch return CompilationError.OutOfMemory;
    for (static_rc_helpers, helper_aliases) |helper_key, *alias| {
        alias.* = .{
            .helper = LirCodeGenMod.compiledRcHelperSymbolName(a, layout_store, LirCodeGenMod.staticDataRcHelperKey(helper_key, CodeGen.code_abi)) catch return CompilationError.OutOfMemory,
            .alias = static_data_export.atomicRcHelperSymbolName(a, layout_store, helper_key) catch return CompilationError.OutOfMemory,
        };
    }
    const source_files = a.alloc(UnitPieces.SourceFile, named.source_files.len) catch return CompilationError.OutOfMemory;
    for (named.source_files, source_files, 0..) |identity, *file, index| {
        std.debug.assert(std.mem.eql(u8, &identity, &lir_store.sourceFileModuleIdentity(@intCast(index))));
        file.* = .{
            .name = a.dupe(u8, lir_store.sourceFileName(@intCast(index))) catch return CompilationError.OutOfMemory,
            .qualified_name = a.dupe(u8, lir_store.sourceFileQualifiedName(@intCast(index))) catch return CompilationError.OutOfMemory,
            .identity = identity,
        };
    }
    const distinct_names = distinct_data.toOwnedSlice() catch return CompilationError.OutOfMemory;
    // The host-visible constants share the catalog's payload bytes, so the
    // pieces retain its owner, and they retain the exports' keeper, which
    // keeps the exports alive for the caller as long as the pieces
    // (`compileToPieces`); nothing fallible follows.
    const data_owners = CodeExcerpt.retainPayloadOwners(a, exported_data, exports.keeper) catch return CompilationError.OutOfMemory;
    _ = ObjectFileCompiler.Timing.lapDetail(timing, detail_started, "piece_data_ns");
    if (timing) |timings| timings.finish(extraction_started_ns, .symbol_relocations);
    return .{
        .arena = arena,
        .set = named,
        .erased_capture_prefix = erased_capture_prefix,
        .source_files = source_files,
        .exported_data = exported_data,
        .data_owners = data_owners,
        .helper_aliases = helper_aliases,
        .distinct_data = distinct_names,
    };
}

fn composeWithCodeGen(
    comptime CodeGen: type,
    allocator: Allocator,
    inputs: []const *const UnitPieces.Pieces,
    target: RocTarget,
    options: ComposeOptions,
    timing: ?*ObjectFileCompiler.Timing,
    executor: ?Executor,
) CompilationError!CompilationResult {
    const symbol_relocations_started_ns = if (timing) |timings| timings.start() else 0;
    // The object is a function of the units, not of the order they arrive
    // in: the units are taken in the order of their source-file tables, and
    // the host-visible constants in name order.
    const ordered = allocator.alloc(*const UnitPieces.Pieces, inputs.len) catch return CompilationError.OutOfMemory;
    defer allocator.free(ordered);
    @memcpy(ordered, inputs);
    std.mem.sort(*const UnitPieces.Pieces, ordered, {}, struct {
        fn lessThan(_: void, a: *const UnitPieces.Pieces, b: *const UnitPieces.Pieces) bool {
            const common = @min(a.set.source_files.len, b.set.source_files.len);
            for (a.set.source_files[0..common], b.set.source_files[0..common]) |left, right| {
                switch (std.mem.order(u8, &left, &right)) {
                    .lt => return true,
                    .gt => return false,
                    .eq => {},
                }
            }
            return a.set.source_files.len < b.set.source_files.len;
        }
    }.lessThan);
    const sets = allocator.alloc(*const CodeExcerpt.Set, ordered.len) catch return CompilationError.OutOfMemory;
    defer allocator.free(sets);
    for (ordered, sets) |pieces, *set| set.* = &pieces.set;
    const erased_capture_prefix: u32 = if (inputs.len == 0) 0 else inputs[0].erased_capture_prefix;
    for (inputs) |pieces| {
        if (pieces.erased_capture_prefix != erased_capture_prefix) invariant("composed units were generated for different capture prefixes", .{});
    }
    var host_visible = std.ArrayList(CodeExcerpt.DataItem).empty;
    defer host_visible.deinit(allocator);
    var exported_roots = std.StringHashMap(void).init(allocator);
    defer exported_roots.deinit();
    {
        var seen = std.StringHashMap(void).init(allocator);
        defer seen.deinit();
        for (ordered) |pieces| for (pieces.exported_data) |item| {
            if ((seen.getOrPut(item.name) catch return CompilationError.OutOfMemory).found_existing) continue;
            host_visible.append(allocator, item) catch return CompilationError.OutOfMemory;
            if (!item.program_local_name) exported_roots.put(item.name, {}) catch return CompilationError.OutOfMemory;
        };
        std.mem.sort(CodeExcerpt.DataItem, host_visible.items, {}, struct {
            fn lessThan(_: void, a: CodeExcerpt.DataItem, b: CodeExcerpt.DataItem) bool {
                return std.mem.lessThan(u8, a.name, b.name);
            }
        }.lessThan);
    }
    // Static data reaches refcount helpers under their atomic aliases.
    var helper_aliases = std.StringHashMap([]const u8).init(allocator);
    defer helper_aliases.deinit();
    var alias_of_helper = std.StringHashMap([]const u8).init(allocator);
    defer alias_of_helper.deinit();
    for (inputs) |pieces| for (pieces.helper_aliases) |alias| {
        helper_aliases.put(alias.alias, alias.helper) catch return CompilationError.OutOfMemory;
        alias_of_helper.put(alias.helper, alias.alias) catch return CompilationError.OutOfMemory;
    };
    var root_data = std.ArrayList([]const u8).empty;
    defer root_data.deinit(allocator);
    for (host_visible.items) |item| root_data.append(allocator, item.name) catch return CompilationError.OutOfMemory;
    var canonical = Composition.compose(allocator, sets, host_visible.items, &helper_aliases, .{
        .every_proc = options.roots == null,
        .procs = options.roots orelse &.{},
        .data = root_data.items,
        .entrypoints = true,
    }, .{ .seeds = options.seeds, .executor = executor }) catch return CompilationError.OutOfMemory;
    defer canonical.deinit();
    switch (comptime CodeGen.code_abi.isa()) {
        .arm32 => {
            // Composing every procedure keeps each one, as a library unit's
            // pieces do, so only a program with roots is refused for a
            // vector. Entrypoint wrappers are excerpts here, so the size
            // counts them.
            if (options.roots != null) try checkArm32Vectors(canonical.set.excerpts);
            try checkArm32Size(canonical.set.excerpts);
        },
        .aarch64, .x86_64 => {},
    }
    // The source-file table of the kept code, named from the units that
    // index it.
    const files = allocator.alloc(@import("base").SourceFileEntry, canonical.set.source_files.len) catch return CompilationError.OutOfMemory;
    defer allocator.free(files);
    for (canonical.set.source_files, files) |identity, *file| {
        file.* = named: {
            for (inputs) |pieces| for (pieces.source_files) |source| {
                if (std.mem.eql(u8, &source.identity, &identity)) break :named .{ .name = source.name, .qualified_name = source.qualified_name, .module_identity = identity };
            };
            invariant("a composed source file belongs to no unit", .{});
        };
    }
    var store = LirStore.init(allocator);
    defer store.deinit();
    store.setSourceFiles(files) catch return CompilationError.OutOfMemory;
    var layouts = layout.Store.init(allocator, TargetUsize.fromPtrBitWidth(target.ptrBitWidth())) catch return CompilationError.OutOfMemory;
    defer layouts.deinit();
    var static_strings = StaticStringData.build(allocator, &store, target) catch return CompilationError.OutOfMemory;
    defer static_strings.deinit();
    var final = CodeGen.initWithCapturePrefix(
        allocator,
        &store,
        &layouts,
        static_strings.view(),
        erased_capture_prefix,
        target.cpuLevel(),
    ) catch return CompilationError.OutOfMemory;
    defer final.deinit();
    final.generation_mode = .object_file;
    final.enable_default_platform_runtime = options.enable_default_platform_runtime;
    var procs_by_identity = std.AutoHashMap(lir.ProcIdentity, lir.LIR.LirProcSpecId).init(allocator);
    defer procs_by_identity.deinit();
    var helper_keys = CodeExcerpt.HelperKeys.init(allocator);
    defer helper_keys.deinit();
    var assembled = CodeExcerpt.assembleArranged(CodeGen, allocator, &final, &canonical.set, &procs_by_identity, &helper_keys) catch return CompilationError.OutOfMemory;
    defer assembled.deinit(allocator);
    const starts = assembled.starts;
    // A unit image needs every code reference the assembly patched in place
    // rather than emitting a relocation for (an excerpt's references to
    // other excerpts of the object) to know what each piece of code reaches.
    var patched_refs: PatchedRefs = .{};
    defer patched_refs.deinit(allocator);
    if (options.unit_image) {
        const patched = &patched_refs;
        for (canonical.set.excerpts, starts) |excerpt, start| {
            if (excerpt.symbolic_refs.len != 0) patched.incomplete = true;
            for (excerpt.refs) |ref| {
                const edges = final.codeRefEdges(start + ref.site, switch (ref.form) {
                    .call => .call,
                    .addr => .addr,
                    .jump => .jump,
                }, starts[ref.target] + ref.delta);
                patched.appendReference(allocator, edges.slice(), start, start + excerpt.code.len) catch return CompilationError.OutOfMemory;
            }
        }
        for (assembled.bound_calls) |call| {
            const edges = final.codeRefEdges(call.site, .call, starts[call.target] + canonical.set.excerpts[call.target].entry);
            const start = starts[call.source];
            patched.appendReference(allocator, edges.slice(), start, start + canonical.set.excerpts[call.source].code.len) catch return CompilationError.OutOfMemory;
        }
    }
    var symbols = std.ArrayList(SymbolDefinition).empty;
    defer symbols.deinit(allocator);
    var rodata: Rodata = .{};
    defer rodata.deinit(allocator);
    var rodata_relocations = std.ArrayList(ObjectWriter.IndexedDataRelocation).empty;
    defer rodata_relocations.deinit(allocator);
    var zero_fill_size: u64 = 0;
    var owned_symbol_names = std.ArrayList([]u8).empty;
    defer {
        for (owned_symbol_names.items) |name| allocator.free(name);
        owned_symbol_names.deinit(allocator);
    }
    var dwarf_procs = std.ArrayList(Dwarf.ProcEntry).empty;
    defer dwarf_procs.deinit(allocator);
    {
        // A unit image leaves the stored images its code names to the
        // constant pool: it defines none of them and imports each by name
        // (design.md "Constant Pool").
        var data_exports = std.ArrayList(static_data_export.StaticDataExport).initCapacity(allocator, canonical.data.len) catch return CompilationError.OutOfMemory;
        defer data_exports.deinit(allocator);
        var data_relocations = std.ArrayList([]static_data_export.StaticDataRelocation).empty;
        defer {
            for (data_relocations.items) |relocations| allocator.free(relocations);
            data_relocations.deinit(allocator);
        }
        for (canonical.data) |datum| {
            const item = datum.item;
            if (options.unit_image and item.pool_image) {
                patched_refs.pool_names.append(allocator, item.name) catch return CompilationError.OutOfMemory;
                continue;
            }
            const out = data_exports.addOneAssumeCapacity();
            const relocations = allocator.alloc(static_data_export.StaticDataRelocation, item.relocations.len) catch return CompilationError.OutOfMemory;
            data_relocations.append(allocator, relocations) catch {
                allocator.free(relocations);
                return CompilationError.OutOfMemory;
            };
            for (item.relocations, relocations) |relocation, *relocation_out| relocation_out.* = .{
                .offset = relocation.offset,
                .target_symbol_name = relocation.name,
                .target = .named,
                .addend = relocation.addend,
                .kind = if (relocation.function) .function_pointer else .address,
            };
            const exported = datum.host_visible and exported_roots.contains(item.name);
            out.* = .{
                .symbol_name = item.name,
                .bytes = item.bytes,
                .symbol_offset = item.symbol_offset,
                .alignment = item.alignment,
                .is_global = exported,
                .is_exported = exported,
                .relocations = relocations,
            };
        }
        try appendStaticDataExports(allocator, &final.codegen.symbols, data_exports.items, &rodata, &zero_fill_size, &rodata_relocations, &symbols, if (options.unit_image) &patched_refs.data_starts else null);
    }
    for (canonical.set.excerpts, starts) |excerpt, start| switch (excerpt.kind) {
        .proc => |identity| {
            const frame = excerpt.frame orelse invariant("a procedure excerpt had no frame", .{});
            const symbol_name = static_data_export.procSymbolName(allocator, identity) catch return CompilationError.OutOfMemory;
            owned_symbol_names.append(allocator, symbol_name) catch {
                allocator.free(symbol_name);
                return CompilationError.OutOfMemory;
            };
            appendDefinition(allocator, &final.codegen.symbols, &symbols, .{
                .name = symbol_name,
                .offset = start,
                .size = excerpt.code.len,
                .is_global = options.global_procs,
                .is_function = true,
                .is_external = false,
                .section = .text,
                .prologue_size = frame.prologue_size,
                .stack_alloc = frame.stack_alloc,
                .frame_size = frame.frame_size,
                .callee_saved_mask = frame.callee_saved_mask,
                .epilogue_offset = frame.epilogue_offset,
                .uses_frame_pointer = frame.uses_frame_pointer,
            }) catch return CompilationError.OutOfMemory;
            dwarf_procs.append(allocator, .{
                .name = if (excerpt.name.len != 0) excerpt.name else symbol_name,
                .code_start = start,
                .code_size = excerpt.code.len,
                .loc = excerpt.loc,
            }) catch return CompilationError.OutOfMemory;
        },
        .rc_helper => |name| {
            const frame = excerpt.frame orelse continue;
            const alias = alias_of_helper.get(name);
            const symbol_name = allocator.dupe(u8, alias orelse name) catch return CompilationError.OutOfMemory;
            owned_symbol_names.append(allocator, symbol_name) catch {
                allocator.free(symbol_name);
                return CompilationError.OutOfMemory;
            };
            appendDefinition(allocator, &final.codegen.symbols, &symbols, .{
                .name = symbol_name,
                .offset = start + excerpt.entry,
                .size = excerpt.code.len - excerpt.entry,
                .is_global = alias != null,
                .is_function = true,
                .is_external = false,
                .is_hidden = alias != null,
                .section = .text,
                .prologue_size = frame.prologue_size,
                .stack_alloc = frame.stack_alloc,
                .frame_size = frame.frame_size,
                .callee_saved_mask = frame.callee_saved_mask,
                .epilogue_offset = frame.epilogue_offset,
                .uses_frame_pointer = frame.uses_frame_pointer,
            }) catch return CompilationError.OutOfMemory;
            if (alias == null) dwarf_procs.append(allocator, .{
                .name = symbol_name,
                .code_start = start + excerpt.entry,
                .code_size = excerpt.code.len - excerpt.entry,
                .loc = .none,
            }) catch return CompilationError.OutOfMemory;
        },
        .entrypoint => |name| {
            const frame = excerpt.frame orelse invariant("an entrypoint excerpt had no frame", .{});
            appendDefinition(allocator, &final.codegen.symbols, &symbols, .{
                .name = name,
                .offset = start,
                .size = excerpt.code.len,
                .is_global = true,
                .is_function = true,
                .is_external = false,
                .section = .text,
                .prologue_size = frame.prologue_size,
                .stack_alloc = frame.stack_alloc,
                .frame_size = frame.frame_size,
                .callee_saved_mask = frame.callee_saved_mask,
                .epilogue_offset = frame.epilogue_offset,
                .uses_frame_pointer = frame.uses_frame_pointer,
            }) catch return CompilationError.OutOfMemory;
            dwarf_procs.append(allocator, .{ .name = name, .code_start = start, .code_size = excerpt.code.len, .loc = .none }) catch return CompilationError.OutOfMemory;
        },
        .message_pool_run, .branch_island => {},
    };
    final.finishImage() catch return CompilationError.OutOfMemory;
    if (options.unit_image) final.appendPlacedStubs(allocator, &patched_refs.edges, &patched_refs.stub_starts) catch return CompilationError.OutOfMemory;
    const code = final.getGeneratedCode();
    const relocations = final.getRelocations();
    var resolved = try resolveObjectSymbols(allocator, &final.codegen.symbols, symbols.items, relocations);
    defer resolved.deinit(allocator);
    if (timing) |timings| timings.finish(symbol_relocations_started_ns, .symbol_relocations);
    if (options.unit_image) {
        var dwarf_sections = try buildDwarf(allocator, &store, target, &final, code, dwarf_procs.items, timing);
        defer dwarf_sections.deinit(allocator);
        const image = try buildCompositionImage(allocator, target, &final, code, rodata.bytes(), zero_fill_size, resolved.symbols, relocations, rodata_relocations.items, &dwarf_sections, &patched_refs, timing);
        errdefer allocator.free(image);
        if (options.check_unit_image or dev_diagnostics.isSet(.dev_unit_image_roundtrip)) {
            const object_bytes = try encodeObjectWithDwarf(allocator, target, &final, code, rodata.bytes(), zero_fill_size, resolved.symbols, relocations, rodata_relocations.items, &dwarf_sections, null);
            defer allocator.free(object_bytes);
            const read_back = UnitImage.build(allocator, &.{object_bytes}, .{
                .keep_debug = true,
                .atoms = patched_refs.atoms(),
                .pool_names = patched_refs.pool_names.items,
                .debug_pieces = dwarf_sections.pieces(),
            }) catch |err| switch (err) {
                error.OutOfMemory => return CompilationError.OutOfMemory,
                error.InvalidObject,
                error.UnsupportedSection,
                error.UnsupportedSymbol,
                error.UnsupportedRelocation,
                error.DuplicateDefinition,
                error.RelocationOutOfRange,
                error.ImageTooLarge,
                => invariant("the dev backend's object for a unit is not convertible into a unit image: {s}", .{@errorName(err)}),
            };
            defer allocator.free(read_back);
            if (!std.mem.eql(u8, image, read_back)) invariant("a unit image built from its object's contents differs from the image read back from the encoded object ({d} and {d} bytes)", .{ image.len, read_back.len });
        }
        return CompilationResult{
            .object_bytes = &.{},
            .allocator = allocator,
            .image = image,
            .code_locations = if (options.capture_code_locations) try encodeCodeLocations(allocator, &store, &final) else &.{},
        };
    }
    const object_bytes = try encodeObject(allocator, &store, target, &final, code, rodata.bytes(), zero_fill_size, resolved.symbols, relocations, rodata_relocations.items, dwarf_procs.items, timing);
    errdefer allocator.free(object_bytes);
    return CompilationResult{
        .object_bytes = object_bytes,
        .allocator = allocator,
        .code_locations = if (options.capture_code_locations) try encodeCodeLocations(allocator, &store, &final) else &.{},
    };
}

fn crossCompileDispatch(
    allocator: Allocator,
    lir_store: *const LirStore,
    layout_store: *const layout.Store,
    entrypoints: []const Entrypoint,
    static_data_exports: []const StaticDataExport,
    proc_specs: []const LirProcSpec,
    target: RocTarget,
    enable_default_platform_runtime: bool,
    erased_capture_prefix: u32,
    timing: ?*ObjectFileCompiler.Timing,
    capture_all_procedures: bool,
    link_unit: bool,
    capture_excerpts: bool,
    capture_code_locations: bool,
    emit_object: bool,
    executor: ?Executor,
    reuse_same_program: ?*const NativeProcCompiler.Retained,
) CompilationError!CompilationResult {
    switch (abiOfOrNull(target) orelse return CompilationError.UnsupportedTarget) {
        inline .x86_64_sysv, .x86_64_windows, .aarch64_aapcs, .aarch64_apple, .aarch64_windows, .arm32_aapcs_vfp => |abi| return compileWithCodeGen(
            LirCodeGenMod.LirCodeGen(abi),
            allocator,
            lir_store,
            layout_store,
            entrypoints,
            static_data_exports,
            proc_specs,
            target,
            enable_default_platform_runtime,
            erased_capture_prefix,
            timing,
            capture_all_procedures,
            link_unit,
            capture_excerpts,
            capture_code_locations,
            emit_object,
            executor,
            reuse_same_program,
        ),
    }
}

// Tests

test "ObjectFileCompiler initialization" {
    const allocator = std.testing.allocator;
    const compiler = ObjectFileCompiler.init(allocator);
    try std.testing.expectEqual(allocator, compiler.allocator);
    try std.testing.expect(compiler.post_check_executor == null);
    try std.testing.expect(compiler.reuse_same_program == null);
}

test "ObjectFileCompiler emits a link unit that defines nothing and refuses an empty program" {
    const allocator = std.testing.allocator;
    var store = LirStore.init(allocator);
    defer store.deinit();
    var layouts = try layout.Store.init(allocator, @import("base").target.TargetUsize.native);
    defer layouts.deinit();

    var compiler = ObjectFileCompiler.init(allocator);
    try std.testing.expectError(CompilationError.NoEntrypoints, compiler.compileToObjectFile(&store, &layouts, &.{}, &.{}, &.{}, .arm64linux));

    compiler.link_unit = true;
    var result = try compiler.compileToObjectFile(&store, &layouts, &.{}, &.{}, &.{}, .arm64linux);
    defer result.deinit();
    try std.testing.expect(std.mem.startsWith(u8, result.object_bytes, "\x7fELF"));
}

test "ObjectFileCompiler native emission skips static initializers and captures excerpts" {
    const allocator = std.testing.allocator;
    var store = LirStore.init(allocator);
    defer store.deinit();
    var layouts = try layout.Store.init(allocator, @import("base").target.TargetUsize.native);
    defer layouts.deinit();
    const result_local = try store.addLocal(.{ .layout_idx = .i64 });
    const ret = try store.addCFStmt(.{ .ret = .{ .value = result_local } }, .test_fixture);
    const body = try store.addCFStmt(.{ .assign_literal = .{
        .target = result_local,
        .value = .{ .i64_literal = .{ .value = 42, .layout_idx = .i64 } },
        .next = ret,
    } }, .test_fixture);
    _ = try store.addProcSpec(.{
        .name = store.freshSyntheticSymbol(),
        .identity = lir.LIR.ProcIdentity.forTest(1),
        .args = lir.LIR.LocalSpan.empty(),
        .body = .some(body),
        .ret_layout = .i64,
    }, .none);
    _ = try store.addProcSpec(.{
        .name = store.freshSyntheticSymbol(),
        .identity = lir.LIR.ProcIdentity.forTest(2),
        .args = lir.LIR.LocalSpan.empty(),
        .body = .some(body),
        .ret_layout = .i64,
        .is_static_initializer = true,
    }, .none);

    var timing = ObjectFileCompiler.Timing.init(std.testing.io);
    var compiler = ObjectFileCompiler.initForExcerpts(allocator);
    compiler.timing = &timing;
    const targets = [_]RocTarget{ .x64linux, .arm64linux, .x64v1linux, .arm64v1linux, .x64v1musl, .arm64v1musl };
    for (targets) |target| {
        var result = try compiler.compileToObjectFile(
            &store,
            &layouts,
            &.{},
            &.{},
            store.getProcSpecs(),
            target,
        );
        defer result.deinit();
        try std.testing.expect(std.mem.startsWith(u8, result.object_bytes, "\x7fELF"));
        try std.testing.expect(result.excerpts != null);
        try std.testing.expect(result.excerpts.?.excerpts.len > 0);
    }
    const snapshot = timing.snapshot();
    try std.testing.expectEqual(@as(u64, targets.len), snapshot.native_emission.procedures_emitted);
    try std.testing.expectEqual(@as(u64, 0), snapshot.native_emission.procedures_reused);
    try std.testing.expectEqual(@as(u64, 0), snapshot.rc_helper_instructions_ns);
}

test "issue 12943: a procedure's source name survives unit pieces and composition" {
    const allocator = std.testing.allocator;
    const encoded = encoded: {
        var store = LirStore.init(allocator);
        defer store.deinit();
        var layouts = try layout.Store.init(allocator, @import("base").target.TargetUsize.native);
        defer layouts.deinit();
        const result_local = try store.addLocal(.{ .layout_idx = .i64 });
        const ret = try store.addCFStmt(.{ .ret = .{ .value = result_local } }, .test_fixture);
        const body = try store.addCFStmt(.{ .assign_literal = .{
            .target = result_local,
            .value = .{ .i64_literal = .{ .value = 42, .layout_idx = .i64 } },
            .next = ret,
        } }, .test_fixture);
        const named = try store.addProcSpec(.{
            .name = store.freshSyntheticSymbol(),
            .identity = lir.LIR.ProcIdentity.forTest(1),
            .args = lir.LIR.LocalSpan.empty(),
            .body = .some(body),
            .ret_layout = .i64,
        }, .none);
        try store.setProcDebugName(named, "App.answer");

        var compiler = ObjectFileCompiler.init(allocator);
        var pieces = try compiler.compileToPieces(&store, &layouts, &.{}, &.{}, store.getProcSpecs(), .x64linux);
        defer pieces.deinit();
        // The name has to outlive the LIR it came from: the pieces are what
        // a later build reads back from the cache.
        break :encoded try UnitPieces.encode(allocator, &pieces);
    };
    defer allocator.free(encoded);

    var pieces = try UnitPieces.decode(allocator, encoded);
    defer pieces.deinit();
    var compiler = ObjectFileCompiler.init(allocator);
    var composed = try compiler.composeObject(&.{&pieces}, .x64linux, .{ .roots = null });
    defer composed.deinit();

    const debug_info = try ObjectWriter.elfSectionData(composed.object_bytes, ".debug_info");
    try std.testing.expect(std.mem.find(u8, debug_info, "App.answer\x00") != null);
}

// repro for https://github.com/roc-lang/roc/issues/14423
//
// GDB and addr2line show a subprogram's linkage name in place of its source
// name, so a procedure with a source name is described by that name alone. The
// symbol table is what connects its code to its `roc__p{hash}` symbol.
test "issue 14423: debug info describes a named procedure without its hash symbol" {
    const allocator = std.testing.allocator;
    var store = LirStore.init(allocator);
    defer store.deinit();
    var layouts = try layout.Store.init(allocator, .u64);
    defer layouts.deinit();
    try store.setSourceFiles(&.{.{ .name = "main", .qualified_name = "main", .module_identity = @splat(0) }});
    const result_local = try store.addLocal(.{ .layout_idx = .i64 });
    const ret = try store.addCFStmt(.{ .ret = .{ .value = result_local } }, .test_fixture);
    const body = try store.addCFStmt(.{ .assign_literal = .{
        .target = result_local,
        .value = .{ .i64_literal = .{ .value = 42, .layout_idx = .i64 } },
        .next = ret,
    } }, .test_fixture);
    // One procedure with a source location and one without.
    const names = [_][]const u8{ "outer", "helper" };
    const locs = [_]@import("base").SourceLoc{ .{ .file = .some(0), .line = 8, .column = 1 }, .none };
    var symbols: [names.len][lir.ProcIdentity.symbol_name_len]u8 = undefined;
    for (names, locs, &symbols, 1..) |name, loc, *symbol, identity| {
        const proc = try store.addProcSpec(.{
            .name = store.freshSyntheticSymbol(),
            .identity = lir.LIR.ProcIdentity.forTest(@intCast(identity)),
            .args = lir.LIR.LocalSpan.empty(),
            .body = .some(body),
            .ret_layout = .i64,
        }, loc);
        try store.setProcDebugName(proc, name);
        _ = store.getProcSpec(proc).identity.writeSymbolName(symbol);
    }

    // An object emitted directly, and one composed from unit pieces.
    var every_procedure = ObjectFileCompiler.initForExcerpts(allocator);
    var direct = try every_procedure.compileToObjectFile(&store, &layouts, &.{}, &.{}, store.getProcSpecs(), .x64linux);
    defer direct.deinit();
    var compiler = ObjectFileCompiler.init(allocator);
    var pieces = try compiler.compileToPieces(&store, &layouts, &.{}, &.{}, store.getProcSpecs(), .x64linux);
    defer pieces.deinit();
    var composed = try compiler.composeObject(&.{&pieces}, .x64linux, .{ .roots = null });
    defer composed.deinit();

    for ([_][]const u8{ direct.object_bytes, composed.object_bytes }) |object| {
        const debug_info = try ObjectWriter.elfSectionData(object, ".debug_info");
        const symbol_names = try ObjectWriter.elfSectionData(object, ".strtab");
        for (names, &symbols) |name, *symbol| {
            try std.testing.expect(std.mem.find(u8, debug_info, name) != null);
            try std.testing.expect(std.mem.find(u8, symbol_names, symbol) != null);
            try std.testing.expectEqual(@as(?usize, null), std.mem.find(u8, debug_info, symbol));
        }
    }
}

test "ObjectFileCompiler runtime static-root excerpts own only reachable canonical data" {
    const allocator = std.testing.allocator;
    const text = "immutable runtime data survives its producer";
    const identity = lir.ProcIdentity.forTest(717);
    // The native target joins the fixed ones only where native LIR codegen exists.
    const native_targets = if (LirCodeGenMod.host_lir_codegen_available) .{comptime RocTarget.detectNative()} else .{};
    inline for (.{ RocTarget.x64linux, RocTarget.arm64linux } ++ native_targets) |target| {
        var result = producer: {
            var arena = collections.SingleThreadArena.init(allocator);
            defer arena.deinit();
            const a = arena.allocator();
            var store = LirStore.init(a);
            defer store.deinit();
            var layouts = try layout.Store.init(a, .u64);
            defer layouts.deinit();
            const local = try store.addLocal(.{ .layout_idx = .str });
            const ret = try store.addCFStmt(.{ .ret = .{ .value = local } }, .test_fixture);
            const body = try store.addCFStmt(.{ .assign_literal = .{
                .target = local,
                .value = .{ .static_data = .{ .id = @fromBackingInt(@intCast(7)) } },
                .next = ret,
            } }, .test_fixture);
            _ = try store.addProcSpec(.{
                .name = store.freshSyntheticSymbol(),
                .identity = identity,
                .args = .empty(),
                .body = .some(body),
                .ret_layout = .str,
            }, .none);
            const descriptor = try a.alloc(u8, 24);
            @memset(descriptor, 0);
            std.mem.writeInt(u64, descriptor[8..16], text.len << 1, .little);
            std.mem.writeInt(u64, descriptor[16..24], text.len, .little);
            const backing = try a.alloc(u8, 16 + text.len);
            @memset(backing[0..16], 0);
            @memcpy(backing[16..], text);
            const exports = try a.alloc(StaticDataExport, 3);
            const relocation = try a.alloc(StaticDataRelocation, 1);
            relocation[0] = .{
                .offset = 0,
                .target_symbol_name = try a.dupe(u8, "roc__d7_1"),
                .target = .{ .data_symbol = @fromBackingInt(@intCast(1)) },
                .addend = 8,
            };
            exports[0] = .{
                .symbol_name = try a.dupe(u8, "roc__d7"),
                .value_id = @fromBackingInt(@intCast(7)),
                .bytes = descriptor,
                .alignment = 8,
                .is_exported = false,
                .relocations = relocation,
            };
            exports[1] = .{
                .symbol_name = try a.dupe(u8, "roc__d7_1"),
                .bytes = backing,
                .symbol_offset = 8,
                .alignment = 8,
                .is_exported = false,
            };
            exports[2] = .{
                .symbol_name = try a.dupe(u8, "roc__d8"),
                .bytes = try a.dupe(u8, "must not travel in the excerpts"),
                .alignment = 1,
                .is_exported = false,
            };
            var compiler = ObjectFileCompiler.initForExcerpts(allocator);
            break :producer try compiler.compileToObjectFile(&store, &layouts, &.{}, exports, store.getProcSpecs(), target);
        };
        // No source descriptor, backing, symbol names, LIR or layout owners remain.
        var owned = try CodeExcerpt.copySet(allocator, &result.excerpts.?);
        defer owned.deinit();
        result.deinit();
        try std.testing.expectEqual(@as(usize, 1), owned.excerpts.len);
        const excerpt = owned.excerpts[0];
        var collector = CodeExcerpt.DataCollector{ .allocator = allocator };
        defer collector.deinit();
        try collector.add(excerpt);
        try std.testing.expectEqual(@as(usize, 2), collector.items.items.len);
        for (collector.items.items) |item| {
            try std.testing.expect(std.mem.startsWith(u8, item.name, CodeExcerpt.content_data_prefix));
            try std.testing.expect(!std.mem.eql(u8, item.name, "roc__d7"));
            try std.testing.expect(!std.mem.eql(u8, item.name, "roc__d7_1"));
            for (item.relocations) |relocation| {
                try std.testing.expect(!relocation.external);
                try std.testing.expect(std.mem.startsWith(u8, relocation.name, CodeExcerpt.content_data_prefix));
            }
        }
        var data_references: usize = 0;
        for (excerpt.relocations) |relocation| {
            if (relocation.kind != .data) continue;
            data_references += 1;
            try std.testing.expect(std.mem.startsWith(u8, relocation.name, CodeExcerpt.content_data_prefix));
        }
        try std.testing.expect(data_references > 0);
        // A different consumer has neither the procedure ordinal nor any static table.
        var store = LirStore.init(allocator);
        defer store.deinit();
        // The consumer has the module versions the excerpts came from.
        const files = try allocator.alloc(@import("base").SourceFileEntry, owned.source_files.len);
        defer allocator.free(files);
        for (files, owned.source_files) |*file, module_identity| file.* = .{ .name = "module", .qualified_name = "module", .module_identity = module_identity };
        try store.setSourceFiles(files);
        var layouts = try layout.Store.init(allocator, .u64);
        defer layouts.deinit();
        const CG = LirCodeGenMod.LirCodeGen(abiOf(target));
        var receiver = try CG.init(allocator, &store, &layouts, .{}, .default);
        defer receiver.deinit();
        var procs = std.AutoHashMap(lir.ProcIdentity, lir.LIR.LirProcSpecId).init(allocator);
        defer procs.deinit();
        var placed = std.AutoHashMap(u32, usize).init(allocator);
        defer placed.deinit();
        var data = std.ArrayList(CodeExcerpt.DataItem).empty;
        defer data.deinit(allocator);
        try CodeExcerpt.splice(CG, allocator, &receiver, &owned, &.{0}, &procs, &placed, &data);
        try receiver.finishImage();
        if (comptime target == RocTarget.detectNative()) {
            var splice = @import("HostSplice.zig").HostSplice.init(allocator);
            defer splice.deinit();
            try splice.addDataItems(data.items);
            var executable = try splice.link(&receiver);
            defer executable.deinit();
            const builtins = @import("builtins");
            var host = builtins.utils.TestEnv.init(allocator);
            defer host.deinit();
            const saved_host = builtins.in_process_host.enter(host.getOps(), null);
            defer builtins.in_process_host.leave(saved_host);
            var output: [3]usize = @splat(0);
            executable.callRocABIAt(placed.get(0).? + excerpt.entry, @ptrCast(&output), null);
            try std.testing.expectEqual(text.len, output[2]);
            const value: [*]const u8 = @ptrFromInt(output[0]);
            try std.testing.expectEqualStrings(text, value[0..output[2]]);
        }
    }
}

test "every procedure and refcount helper in a unit image has call frame information" {
    const allocator = std.testing.allocator;
    const eh_frame = @import("object/eh_frame.zig");
    var store = LirStore.init(allocator);
    defer store.deinit();
    var layouts = try layout.Store.init(allocator, .u64);
    defer layouts.deinit();
    // Dropping a list of strings takes an unnamed helper that drops each
    // element.
    const list_str = try layouts.insertList(.str);
    const list = try store.addLocal(.{ .layout_idx = list_str });
    const result = try store.addLocal(.{ .layout_idx = .i64 });
    const ret = try store.addCFStmt(.{ .ret = .{ .value = result } }, .test_fixture);
    const answer = try store.addCFStmt(.{ .assign_literal = .{
        .target = result,
        .value = .{ .i64_literal = .{ .value = 42, .layout_idx = .i64 } },
        .next = ret,
    } }, .test_fixture);
    const drop = try store.addCFStmt(.{ .decref = .{
        .value = list,
        .rc = try store.addRcHelperRef(lir.LIR.RcHelper.fromConcrete(.{ .op = .decref, .layout_idx = list_str })),
        .next = answer,
    } }, .test_fixture);
    _ = try store.addProcSpec(.{
        .name = store.freshSyntheticSymbol(),
        .identity = lir.LIR.ProcIdentity.forTest(1),
        .args = try store.addLocalSpan(&.{list}),
        .body = .some(drop),
        .ret_layout = .i64,
    }, .none);

    for ([_]RocTarget{ .x64linux, .arm64linux, .x64mac, .arm64mac }) |target| {
        var compiler = ObjectFileCompiler.init(allocator);
        var pieces = try compiler.compileToPieces(&store, &layouts, &.{}, &.{}, store.getProcSpecs(), target);
        defer pieces.deinit();
        var functions: usize = 0;
        var helpers: usize = 0;
        for (pieces.set.excerpts) |excerpt| switch (excerpt.kind) {
            .proc, .rc_helper, .entrypoint => {
                // Every function carries the frame its unwind rows come from.
                try std.testing.expect(excerpt.frame != null);
                functions += 1;
                if (excerpt.kind == .rc_helper) helpers += 1;
            },
            .message_pool_run, .branch_island => {},
        };
        try std.testing.expect(helpers >= 1);

        const image = try compiler.buildUnitImage(&pieces, target, .every_procedure, null);
        defer allocator.free(image);
        const view = try UnitImage.View.init(image);
        const records = view.ehFrame();
        const isa: eh_frame.Isa = if (target.toCpuArch() == .aarch64) .aarch64 else .x86_64;
        var starts: std.ArrayList([2]u64) = .empty;
        defer starts.deinit(allocator);
        var it: eh_frame.Iterator = .{ .bytes = records };
        while (try it.next()) |record| switch (record.kind) {
            .cie => {},
            .fde => |fde| {
                // The FDE's address is a site into the block.
                const start: u64 = for (view.sites()) |site| {
                    if (@as(UnitImage.Region, @fromBackingInt(site.region)) != .eh_frame) continue;
                    if (site.offset != fde.pc_begin.offset) continue;
                    try std.testing.expectEqual(UnitImage.Region.block, @as(UnitImage.Region, @fromBackingInt(site.target_region)));
                    break @intCast(site.addend);
                } else return error.TestUnexpectedResult;
                try starts.append(allocator, .{ start, start + fde.pc_range });
                // At its first instruction a function's frame is the call's.
                const entry = try eh_frame.rowAt(records, fde, 0);
                try std.testing.expectEqual(@as(u64, isa.sp()), entry.cfa_reg);
                switch (isa) {
                    .x86_64 => {
                        try std.testing.expectEqual(@as(i64, 8), entry.cfa_offset);
                        try std.testing.expectEqual(eh_frame.Rule{ .at_cfa = -8 }, entry.regs[isa.returnAddressColumn()]);
                    },
                    .aarch64 => {
                        try std.testing.expectEqual(@as(i64, 0), entry.cfa_offset);
                        try std.testing.expectEqual(eh_frame.Rule.same, entry.regs[isa.returnAddressColumn()]);
                    },
                    .arm32 => unreachable, // arm32 has no unit images
                }
            },
        };
        // One FDE per function, none overlapping another.
        try std.testing.expectEqual(functions, starts.items.len);
        std.mem.sort([2]u64, starts.items, {}, struct {
            fn lessThan(_: void, a: [2]u64, b: [2]u64) bool {
                return a[0] < b[0];
            }
        }.lessThan);
        for (starts.items[0 .. starts.items.len - 1], starts.items[1..]) |a, b| try std.testing.expect(a[1] <= b[0]);
    }
}

test "every function in an arm32 object has call frame information" {
    const allocator = std.testing.allocator;
    var store = LirStore.init(allocator);
    defer store.deinit();
    var layouts = try layout.Store.init(allocator, .u32);
    defer layouts.deinit();
    // Dropping a list of strings takes a helper that drops each element.
    const list_str = try layouts.insertList(.str);
    const list = try store.addLocal(.{ .layout_idx = list_str });
    const result = try store.addLocal(.{ .layout_idx = .i64 });
    const ret = try store.addCFStmt(.{ .ret = .{ .value = result } }, .test_fixture);
    const answer = try store.addCFStmt(.{ .assign_literal = .{
        .target = result,
        .value = .{ .i64_literal = .{ .value = 42, .layout_idx = .i64 } },
        .next = ret,
    } }, .test_fixture);
    const drop = try store.addCFStmt(.{ .decref = .{
        .value = list,
        .rc = try store.addRcHelperRef(lir.LIR.RcHelper.fromConcrete(.{ .op = .decref, .layout_idx = list_str })),
        .next = answer,
    } }, .test_fixture);
    const proc = try store.addProcSpec(.{
        .name = store.freshSyntheticSymbol(),
        .identity = lir.LIR.ProcIdentity.forTest(1),
        .args = try store.addLocalSpan(&.{list}),
        .body = .some(drop),
        .ret_layout = .i64,
    }, .none);
    const entrypoints = [_]Entrypoint{.{ .symbol_name = "roc__main", .proc = proc, .arg_layouts = &.{list_str}, .ret_layout = .i64 }};

    var compiler = ObjectFileCompiler.init(allocator);
    var pieces = try compiler.compileToPieces(&store, &layouts, &entrypoints, &.{}, store.getProcSpecs(), .arm32musl);
    defer pieces.deinit();
    // The entrypoint reaches every function, so the object keeps them all.
    var functions: usize = 0;
    for (pieces.set.excerpts) |excerpt| switch (excerpt.kind) {
        .proc, .rc_helper, .entrypoint => functions += 1,
        .message_pool_run, .branch_island => {},
    };
    try std.testing.expect(functions >= 3);

    var built = try compiler.compileToObjectFile(&store, &layouts, &entrypoints, &.{}, store.getProcSpecs(), .arm32musl);
    defer built.deinit();
    const Elf = std.elf.Elf32;
    const object = built.object_bytes;
    const ehdr = std.mem.bytesToValue(Elf.Ehdr, object[0..@sizeOf(Elf.Ehdr)]);
    const sections = std.mem.bytesAsSlice(Elf.Shdr, object[ehdr.shoff..][0 .. ehdr.shnum * @sizeOf(Elf.Shdr)]);
    const names = object[sections[ehdr.shstrndx].offset..];
    var found: [2]?[]const u8 = @splat(null);
    for ([_][]const u8{ ".eh_frame", ".rel.eh_frame" }, &found) |wanted, *contents| {
        for (sections) |section| {
            if (std.mem.eql(u8, std.mem.sliceTo(names[section.name..], 0), wanted)) contents.* = object[section.offset..][0..section.size];
        }
    }
    const records = found[0].?;
    const relocs = std.mem.bytesAsSlice(Elf.Rel, found[1].?);

    // One FDE per function, none overlapping another, each with the one
    // relocation that places it.
    try std.testing.expectEqual(functions, relocs.len);
    var fdes: usize = 0;
    var covered: u64 = 0;
    var it: eh_frame_mod.Iterator = .{ .bytes = records };
    while (try it.next()) |record| switch (record.kind) {
        .cie => {},
        .fde => |fde| {
            const reloc = for (relocs) |reloc| {
                if (reloc.offset == fde.pc_begin.offset) break reloc;
            } else return error.TestUnexpectedResult;
            try std.testing.expectEqual(3, reloc.info.type); // R_ARM_REL32
            // REL keeps the function's offset in the field itself.
            const start = std.mem.readInt(u32, records[fde.pc_begin.offset..][0..4], .little);
            try std.testing.expect(start >= covered);
            covered = start + fde.pc_range;
            const entry = try eh_frame_mod.rowAt(records, fde, 0);
            try std.testing.expectEqual(@as(u64, eh_frame_mod.Isa.arm32.sp()), entry.cfa_reg);
            try std.testing.expectEqual(@as(i64, 0), entry.cfa_offset);
            try std.testing.expectEqual(eh_frame_mod.Rule.same, entry.regs[eh_frame_mod.Isa.arm32.returnAddressColumn()]);
            // After `push {fp, lr}` the two are saved.
            const pushed = try eh_frame_mod.rowAt(records, fde, 4);
            try std.testing.expect(pushed.regs[eh_frame_mod.Isa.arm32.returnAddressColumn()] != .same);
            fdes += 1;
        },
    };
    try std.testing.expectEqual(functions, fdes);
}

test "an arm32 program that reaches a procedure holding a vector, or has too much code, is refused" {
    const code = try std.testing.allocator.alloc(u8, arm32_code_limit + 4);
    defer std.testing.allocator.free(code);
    const plain: CodeExcerpt.Excerpt = .{ .kind = .message_pool_run, .code = &.{}, .entry = 0, .frame = null, .refs = &.{}, .relocations = &.{}, .data = &.{} };
    var first = plain;
    var second = plain;

    // At the limit, split over two excerpts: every branch reaches.
    first.code = code[0 .. arm32_code_limit - 8];
    second.code = code[0..8];
    try checkArm32Size(&.{ first, second });
    try checkArm32Vectors(&.{ first, second });
    // One word more.
    second.code = code[0..12];
    try std.testing.expectError(CompilationError.CodeTooLarge, checkArm32Size(&.{ first, second }));

    // A procedure holding a vector, however small the program.
    first.code = code[0..4];
    second.code = code[0..4];
    second.kind = .{ .proc = lir.ProcIdentity.forTest(3) };
    second.holds_vector = true;
    try std.testing.expectError(CompilationError.UnsupportedSimd, checkArm32Vectors(&.{ first, second }));
    try checkArm32Size(&.{ first, second });

    // Code after the checked excerpts, such as entrypoint wrappers, counts
    // toward the same limit.
    const Arm32 = LirCodeGenMod.LirCodeGen(.arm32_aapcs_vfp);
    try checkArm32Wrapped(Arm32, arm32_code_limit);
    try std.testing.expectError(CompilationError.CodeTooLarge, checkArm32Wrapped(Arm32, arm32_code_limit + 4));
    try checkArm32Wrapped(LirCodeGenMod.LirCodeGen(.x86_64_sysv), arm32_code_limit + 4);
}

test "an arm32 program is refused when it reaches a procedure holding a vector, and built when it does not" {
    const allocator = std.testing.allocator;
    var store = LirStore.init(allocator);
    defer store.deinit();
    var layouts = try layout.Store.init(allocator, .u32);
    defer layouts.deinit();
    const result_local = try store.addLocal(.{ .layout_idx = .i64 });
    const ret = try store.addCFStmt(.{ .ret = .{ .value = result_local } }, .test_fixture);
    const body = try store.addCFStmt(.{ .assign_literal = .{
        .target = result_local,
        .value = .{ .i64_literal = .{ .value = 42, .layout_idx = .i64 } },
        .next = ret,
    } }, .test_fixture);
    const answer = try store.addProcSpec(.{
        .name = store.freshSyntheticSymbol(),
        .identity = lir.LIR.ProcIdentity.forTest(1),
        .args = lir.LIR.LocalSpan.empty(),
        .frame_locals = try store.addLocalSpan(&.{result_local}),
        .body = .some(body),
        .ret_layout = .i64,
    }, .none);
    // Its body is never compiled: the procedure is a trap.
    const vector_local = try store.addLocal(.{ .layout_idx = .u8x16 });
    const uses_vector = try store.addProcSpec(.{
        .name = store.freshSyntheticSymbol(),
        .identity = lir.LIR.ProcIdentity.forTest(2),
        .args = lir.LIR.LocalSpan.empty(),
        .frame_locals = try store.addLocalSpan(&.{vector_local}),
        .body = .none,
        .ret_layout = .i64,
    }, .none);

    for ([_]lir.LirProcSpecId{ answer, uses_vector }) |root| {
        const entrypoints = [_]Entrypoint{.{ .symbol_name = "roc__main", .proc = root, .arg_layouts = &.{}, .ret_layout = .i64 }};
        const refused = root == uses_vector;

        // The whole-program compile keeps only what the entrypoint reaches.
        var compiler = ObjectFileCompiler.init(allocator);
        if (compiler.compileToObjectFile(&store, &layouts, &entrypoints, &.{}, store.getProcSpecs(), .arm32musl)) |result| {
            var built = result;
            defer built.deinit();
            try std.testing.expect(!refused);
            try std.testing.expect(std.mem.startsWith(u8, built.object_bytes, "\x7fELF"));
        } else |err| {
            try std.testing.expect(refused);
            try std.testing.expectEqual(CompilationError.UnsupportedSimd, err);
        }

        // The unit's pieces hold both procedures; composition refuses only
        // a program that keeps the trap.
        var pieces = try compiler.compileToPieces(&store, &layouts, &entrypoints, &.{}, store.getProcSpecs(), .arm32musl);
        defer pieces.deinit();
        if (compiler.composeObject(&.{&pieces}, .arm32musl, .{ .roots = &.{} })) |result| {
            var composed = result;
            defer composed.deinit();
            try std.testing.expect(!refused);
            try std.testing.expect(std.mem.startsWith(u8, composed.object_bytes, "\x7fELF"));
        } else |err| {
            try std.testing.expect(refused);
            try std.testing.expectEqual(CompilationError.UnsupportedSimd, err);
        }
    }
}
