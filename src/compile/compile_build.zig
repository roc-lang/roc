//! The state for an in-progress build. ("Builds" include `roc check` as well as `roc build`.)
//!
//! Modules are built in parallel unless targeting WebAssembly, which doesn't support threads.
//!
//! Errors are reported as soon as they're encountered, with the only exception being that
//! there is some buffering to make their output order determined by the dependency graph
//! rather than by parallelism races. In other words, if you build the same set of source files
//! repeatedly, you should always see the same errors be reported in the same order - but you
//! shouldn't have to wait until the end of the build to start seeing them appear.

const backend = @import("backend");
const std = @import("std");
const parse = @import("parse");
const base = @import("base");
const can = @import("can");
const builtin = @import("builtin");
const build_options = @import("build_options");
const compiler_identity = @import("compiler_identity");
const reporting = @import("reporting");
const eval = @import("eval");
const check = @import("check");
const lir = @import("lir");
const unbundle = if (is_freestanding) struct {} else @import("unbundle");
const CoreCtx = @import("ctx").CoreCtx;

/// Runtime demand fixed before post-check finalization. Explicit plans may be
/// declared from prepared checked modules after the frontend completes.
pub const RuntimeLoweringConfig = struct {
    /// Roots with cached runtime outcomes still owe literal-conversion checking.
    compile_time_discovery_roots: lir.CheckedPipeline.RootRequestSet = .{},
    explicit_roots: ?lir.CheckedPipeline.RootRequestSet = null,
    root_module: ?*const check.CheckedArtifact.CheckedModuleArtifact = null,
    target: lir.CheckedPipeline.TargetConfig,
    include_provided_data_exports: bool = false,
    include_internal_static_data: bool = false,
};

/// The underlying system I/O type, derived from CoreCtx to avoid
/// referencing the raw Zig I/O type directly (which is banned in core modules).
const Report = reporting.Report;
const BuiltinModules = eval.BuiltinModules;
const compile_package = @import("compile_package.zig");
const Mode = compile_package.Mode;
const Allocator = std.mem.Allocator;

/// The set of errors that can occur during a build (including `roc check`).
pub const BuildError = Allocator.Error || std.Thread.SpawnError || error{ ExpectedPlatformString, FileNotFound, AccessDenied, StreamTooLong, IoError, InvalidNullByteInPath, PathOutsideWorkspace, UnsupportedHeader, Internal, DownloadFailed, FileError, InvalidUrl, NoCacheDir, NoPackageSource, UnsupportedBuiltinAnnotationOnly, BuiltinLowLevelAnnotationMustBeFunction, LowLevelOperationsNotFound, InvalidDependency, MissingFilesDirectory, MissingTargetFile, InvalidTargetConfiguration };
/// Errors that can occur while initializing build inputs.
pub const InitError = Allocator.Error || BuiltinModules.InitError;
/// Errors that can occur while compiling discovered modules.
pub const CompileDiscoveredError = coordinator_mod.CoordinatorError || BuildError || compile_package.PublishError || error{ UnsupportedBuiltinAnnotationOnly, BuiltinLowLevelAnnotationMustBeFunction, LowLevelOperationsNotFound };
/// Errors that can occur while building a root module.
pub const BuildRootError = BuildError || CompileDiscoveredError;
/// Errors that can occur while building with an explicit main module.
pub const BuildWithMainError = BuildError || CompileDiscoveredError;

const ModuleEnv = can.ModuleEnv;
const CIR = can.CIR;
const Can = can.Can;
const SemanticModuleData = compile_package.SemanticModuleData;
const CheckedModuleData = compile_package.CheckedModuleData;
const ModuleTimingInfo = compile_package.TimingInfo;
const CacheManager = @import("cache_manager.zig").CacheManager;
const package_source = @import("package_source.zig");
const compiler_platforms = @import("compiler_platforms.zig");
const package_resolution = @import("package_resolution.zig");
const cache_config = @import("cache_config.zig");
const package_identity = @import("package_identity.zig");
const watch_inputs = @import("watch_inputs.zig");
const module_discovery = @import("module_discovery.zig");

// Actor model components
const boxy_interface = @import("boxy_interface.zig");
const coordinator_mod = @import("coordinator.zig");
const Coordinator = coordinator_mod.Coordinator;
const ExpectDiagramDemand = coordinator_mod.ExpectDiagramDemand;
const DiscoveredParse = @import("messages.zig").DiscoveredParse;
const roc_target = @import("roc_target");
const targets_config_mod = @import("targets_config.zig");

// Compile-time flag for build tracing - enabled via `zig build -Dtrace-build`
const trace_build = if (@hasDecl(build_options, "trace_build")) build_options.trace_build else false;

// Threading features aren't available when targeting WebAssembly,
// so we disable them at comptime to prevent builds from failing.
const threading = @import("threading.zig");
const is_freestanding = threading.is_freestanding;

const Mutex = threading.Mutex;
const ThreadCondition = threading.Condition;

/// Native fetchUrl implementation that downloads a tar.zst bundle via HTTP
/// and extracts it into the destination directory. Used by the CLI to wire up
/// real download support through the Filesystem vtable.
pub const nativeFetchUrl: ?*const fn (?*anyopaque, std.Io, Allocator, []const u8, []const u8, ?u64) CoreCtx.FetchUrlError!u64 = if (!is_freestanding)
    &nativeFetchUrlImpl
else
    null;

fn nativeFetchUrlImpl(_: ?*anyopaque, std_io: std.Io, allocator: Allocator, url: []const u8, dest_path: []const u8, max_expanded_bytes: ?u64) CoreCtx.FetchUrlError!u64 {
    var alloc = allocator;
    return unbundle.download.downloadAndExtract(&alloc, std_io, url, dest_path, .{
        .max_expanded_bytes = max_expanded_bytes,
    }) catch |err| switch (err) {
        error.ExpandedSizeLimitExceeded => error.ExpandedSizeLimitExceeded,
        error.OutOfMemory => error.OutOfMemory,
        error.AmbiguousVersion,
        error.ChecksumFailure,
        error.DecompressionFailed,
        error.DictionaryIdFlagUnsupported,
        error.DirectoryCreateFailed,
        error.EndOfStream,
        error.FileCreateFailed,
        error.FileError,
        error.FileTooLarge,
        error.FileWriteFailed,
        error.HashMismatch,
        error.HttpError,
        error.InvalidFilename,
        error.InvalidHash,
        error.InvalidPath,
        error.InvalidProxyUrl,
        error.InvalidTarHeader,
        error.InvalidUrl,
        error.InvalidVersion,
        error.LocalhostWasNotLoopback,
        error.MalformedBlock,
        error.MalformedFrame,
        error.NetworkError,
        error.NoDataExtracted,
        error.NoHashInUrl,
        error.ReadFailed,
        error.UnexpectedEndOfStream,
        error.WriteFailed,
        => error.DownloadFailed,
    };
}

fn freeSlice(gpa: Allocator, s: []u8) void {
    gpa.free(s);
}

fn freeConstSlice(gpa: Allocator, s: []const u8) void {
    gpa.free(@constCast(s));
}

/// The roc cache directory for downloaded packages:
/// - Linux/macOS: ~/.cache/roc/packages/ (respects XDG_CACHE_HOME if set)
/// - Windows: %LOCALAPPDATA%\roc\packages\
pub fn packagesCacheDir(fs: CoreCtx, allocator: Allocator) error{ OutOfMemory, NoCacheDir, RelativeXdgCacheHome }![]const u8 {
    if (try cache_config.xdgCacheHome(fs, allocator)) |xdg_cache| {
        defer allocator.free(xdg_cache);
        return std.fs.path.join(allocator, &.{ xdg_cache, "roc", "packages" });
    }
    if (comptime builtin.os.tag == .windows) {
        if (try cache_config.nonEmptyEnvVar(fs, allocator, "LOCALAPPDATA")) |local_app_data| {
            defer allocator.free(local_app_data);
            return std.fs.path.join(allocator, &.{ local_app_data, "roc", "packages" });
        }
    }
    if (try cache_config.nonEmptyEnvVar(fs, allocator, "HOME")) |home| {
        defer allocator.free(home);
        return std.fs.path.join(allocator, &.{ home, ".cache", "roc", "packages" });
    }
    return error.NoCacheDir;
}

// Rooted path + normalization helper
const PathUtils = struct {
    fn isWithinRoot(candidate: []const u8, roots: []const []const u8) bool {
        for (roots) |root| {
            if (!std.mem.startsWith(u8, candidate, root)) continue;
            // Only match whole path segments so root "/x/app" does not capture
            // sibling "/x/app-secrets". An exact match counts, as does a match
            // where the next character (or the root's own trailing char) is a
            // path separator.
            if (candidate.len == root.len) return true;
            if (std.fs.path.isSep(candidate[root.len])) return true;
            if (root.len > 0 and std.fs.path.isSep(root[root.len - 1])) return true;
        }
        return false;
    }
};

/// Controls which post-check publication work runs after ordinary checking has completed.
pub const PostCheckPublicationMode = enum {
    /// Evaluate checked roots without preparing executable platform relations.
    none,
    /// Publish the relation-bearing platform root once at finalization,
    /// including when checked source contains explicit runtime-error nodes.
    executable_artifacts,
};

// BuildEnv: workspace-level orchestrator for multi-package builds with local-only shorthands.
//
// Responsibilities:
// - Parse headers of app/package/platform modules (local paths only)
// - Build a package graph with shorthand alias maps
// - Enforce one explicit graph-wide platform selection; no package may depend on apps
// - Coordinate all per-package and per-module build state
// - Aggregate reports deterministically across the workspace (depth then module name)
// - Keep ModuleEnv hermetic: the Coordinator passes each phase explicit dependency state
//
// This module is designed to be integrated at the compile layer to avoid base<->compile circular dependencies.
/// Main workspace-level build orchestrator that coordinates multiple packages
pub const BuildEnv = struct {
    gpa: Allocator,
    mode: Mode,
    max_threads: usize,
    target: roc_target.RocTarget,
    /// Cache namespace passed to Coordinator.init; embedders may override it.
    compiler_version: []const u8,
    /// Human release/nightly version used only for source header pin warnings.
    /// Inspection tools leave it null and do not acquire Git metadata inputs.
    source_pin_version: ?[]const u8 = null,

    // Workspace roots for sandboxing (absolute, canonical)
    workspace_roots: std.array_list.Managed([]const u8),

    // Map of package identity -> Package
    packages: std.StringHashMapUnmanaged(Package) = .{},
    /// Borrowed key in `packages` for the resolver-selected platform.
    selected_platform_package_name: ?[]const u8 = null,
    // Ordered sink over all packages (thread-safe, deterministic emission)
    sink: OrderedSink,

    // Actor model coordinator (owns all mutable compilation state)
    coordinator: ?*Coordinator = null,
    runtime_lowering: ?RuntimeLoweringConfig = null,
    /// The strategy whose compile-time evaluator completes every module's
    /// compile-time roots (`Coordinator.specialization_strategy`).
    specialization_strategy: base.SpecializationStrategy,
    debug_observer: ?eval.CompileTimeFinalization.DebugObserver = null,
    /// Instrumentation only (`Coordinator.compile_time_program_observer`).
    compile_time_program_observer: ?eval.CompileTimeFinalization.CompileTimeProgramObserver = null,
    /// Instrumentation only; never participates in checked or object identity.
    detailed_monotype_diagnostics: bool = false,
    /// The lowering of the module objects a `.boxy` compile-time evaluation
    /// links against.
    boxy_object_lowering: ?@import("coordinator.zig").BoxyObjectLowering = null,
    /// `Coordinator.platform_checked_observer`.
    platform_checked_observer: ?@import("coordinator.zig").PlatformCheckedObserver = null,
    /// Leave `finishCheckedProgram` to the caller of `compileDiscovered`, so
    /// it can declare a test plan from prepared artifacts first, or time and
    /// sample finishing the checked program as a phase of its own.
    defer_post_check: bool = false,
    // Cache manager for compiled modules
    cache_manager: ?*CacheManager = null,
    /// See `recordBoxyObjects`.
    boxy_objects_restored: u32 = 0,
    boxy_objects_built: u32 = 0,
    /// See `recordWasmUnits`.
    wasm_units_restored: u32 = 0,
    wasm_units_built: u32 = 0,
    // I/O abstraction for all OS operations (filesystem, stdio, env vars, etc.)
    filesystem: CoreCtx,
    // Explicit working directory for resolving relative paths
    cwd: []const u8,
    /// Whether to retain exact source byte states for watch-mode refreshes.
    track_watch_inputs: bool = false,
    /// Local package-header inputs recorded in consumption order across
    /// discovery, resolution, and materialization when `track_watch_inputs` is
    /// set. Entries survive failed discovery so repair inputs stay watched.
    /// Immutable URL roots never appear here.
    resolution_inputs: std.ArrayList(watch_inputs.Input) = .empty,
    /// Deterministic boundary after resolver consumption, before materialization.
    after_resolution: ?struct {
        ctx: *anyopaque,
        call: *const fn (*anyopaque) Allocator.Error!void,
    } = null,
    /// Set by an embedder that abandons builds whose result it no longer
    /// needs (the LSP, when a newer edit arrives). Compilation reads it
    /// between units of work and fails with `error.Canceled` once it is set;
    /// a canceled build environment is only ever deinitialized.
    cancel_request: ?*const std.atomic.Value(bool) = null,

    /// Whether `compileDiscovered` validates that the selected platform target's
    /// declared link files exist before type checking.
    validate_target_files_for_selected_target: bool = false,
    /// Collect fine-grained compile-time lowering timings and counters.
    detailed_lowering_timing: bool = false,

    /// Controls which checked-artifact publication work runs after ordinary
    /// checking has completed.
    ///
    /// Checking is not complete until the platform/app relation output completes,
    /// so `roc check` and `roc build` both finalize the relation-bearing platform
    /// root once (`.executable_artifacts`): finalization builds the platform/app
    /// relation and publishes the platform root, which also resolves the platform
    /// target config constants both flows depend on. `.none` still evaluates compile-time roots
    /// for diagnostic-only embeddings, but does not prepare executable relations.
    post_check_publication_mode: PostCheckPublicationMode = .executable_artifacts,

    /// Whether executable artifacts were published for this build. User
    /// diagnostics do not change this: checked recovery nodes remain valid
    /// lowering input and crash only if execution reaches them. A build whose
    /// app root never finished checking (for example because it depends on a
    /// module whose source was rejected) has no program to publish.
    executable_artifacts_finalized: bool = false,

    /// Post-canonicalization validation of the module this build was pointed
    /// at when that module is the package root. `roc test` sets
    /// `.explicit_roots` because it runs the file's top-level `expect`s, which
    /// are compile-time roots in their own right: a headerless file that is
    /// neither a type module nor a default app is a plain module there rather
    /// than a file missing its `main!`. A separate entry module below an
    /// owning `main.roc` always takes `.explicit_roots`, and that `main.roc`
    /// takes ordinary `.checking` validation.
    entry_validation: Can.Validation = .checking,

    /// The modules this build diagrams every top-level `expect` of.
    expect_diagram_demand: ExpectDiagramDemand = .effectful,

    /// Whether the root package's modules record what their derived methods
    /// need (design.md "Derived Method Needs").
    record_derived_needs: bool = false,

    /// The first of the modules this build started from, when it started
    /// from the ones it diagrams rather than from its root file.
    diagram_start: ?struct { package: []const u8, module_id: @import("messages.zig").ModuleId } = null,

    /// Whether a separate entry module below an owning `main.roc` is the only
    /// checking root. When set, the owning `main.roc` and the selected
    /// platform contribute only their headers, which dependency discovery
    /// already read: they supply the entry's package aliases and public
    /// modules, but neither is parsed into a module or checked, so the build
    /// checks exactly the entry module's import closure. `roc test` sets this
    /// so that testing a module runs that module's `expect`s and the ones its
    /// imports reach, just as testing an app does.
    entry_closure_only: bool = false,

    /// Optional source directory used to resolve imports from the root module.
    root_source_dir_override: ?[]const u8 = null,
    /// The directory the root header's relative package and platform paths
    /// are resolved against, when it is not the root file's own directory.
    root_dependency_dir_override: ?[]const u8 = null,
    diagnostic_observer: ?struct {
        context: *anyopaque,
        record: *const fn (*anyopaque, *const reporting.Report) Allocator.Error!void,
    } = null,

    /// Source mapping for a root the CLI wrote around the user's text: a
    /// headerless default app's synthetic root, or a REPL session's program.
    /// These slices are borrowed from CLI-owned storage
    /// that outlives this BuildEnv.
    synthetic_root_original_path: ?[]const u8 = null,
    synthetic_root_original_source: ?[]const u8 = null,
    synthetic_root_header_len: usize = 0,
    synthetic_root_header_lines: u32 = 0,
    synthetic_root_identity: bool = false,
    synthetic_root_platform_identity: bool = false,
    /// The user's file when the root is a staged copy of it, so crash reports
    /// name the user's file. Borrowed like the source mapping above.
    staged_entry_user_path: ?[]const u8 = null,

    /// The bundle URL the root itself came from, when the build was launched
    /// from a URL or installed source. The URL—never the extracted path—
    /// is then the root's package identity, so direct-URL use and installed
    /// use of the same URL share one identity, and moving the extracted
    /// directory cannot change it.
    root_url: ?package_source.UrlSource = null,

    /// The bundle URL an explicitly supplied `--main` came from. Promoted to
    /// `root_url` if and only if that main file becomes the discovery root
    /// (see `buildResolvingMain`), since root identity must follow whichever
    /// file actually roots the build.
    main_url: ?package_source.UrlSource = null,

    /// A source root the caller selected for discovery roots that no
    /// `main.roc` owns, such as an editor's workspace folder. A module file
    /// inside it that carries no packages and has no owning `main.roc` is
    /// built as a module of the package whose source root is this directory,
    /// so its imports resolve exactly as they do from a module this directory
    /// roots. Null means such a file roots its own directory. Borrowed.
    workspace_source_root: ?[]const u8 = null,

    /// Size limits applied during package version resolution.
    resolution_config: package_resolution.Config = .{},

    /// Identity -> note for packages compiled against a dependency version
    /// they did not declare; attached to error output from those packages.
    version_notes: std.StringHashMapUnmanaged([]const u8) = .{},

    /// The hash-addressed package cache directory used by resolution. Set
    /// before `build` to override the default location (used by tests);
    /// otherwise populated from the environment on first resolution.
    package_cache_dir: ?[]const u8 = null,

    /// Optional root for materialized compiler-owned platform sources.
    compiler_owned_source_dir: ?[]const u8 = null,

    // Builtin modules (Bool, Try, Str) shared across all packages (heap-allocated to prevent moves)
    builtin_modules: *BuiltinModules,
    owns_builtin_modules: bool,

    // Discovery state (populated by discoverDependencies, consumed by compileDiscovered)
    discovered_root_abs: ?[]const u8 = null,
    discovered_root_dir: ?[]const u8 = null,
    discovered_pkg_name: ?[]const u8 = null,
    entry_module_abs: ?[]const u8 = null,
    /// Package-root-relative logical path of `entry_module_abs`: its module
    /// identity, derived once when the entry is set.
    entry_module_logical_path: ?[]const u8 = null,

    /// Source files dependency discovery read and parsed in full that the
    /// coordinator compiles as modules: the discovery root, a separate entry
    /// module, and the selected platform's root. `compileDiscovered` hands
    /// each to its module's parse task, so these files are read and parsed
    /// once per build.
    discovered_root_parse: ?DiscoveredParse = null,
    /// Whether the held root parse's syntax errors were reported because the
    /// build stopped before the root's parse task, which reports them.
    discovered_root_syntax_reported: bool = false,
    discovered_entry_parse: ?DiscoveredParse = null,
    discovered_platform_parse: ?DiscoveredParse = null,

    pub fn init(gpa: Allocator, mode: Mode, max_threads: usize, target: roc_target.RocTarget, cwd: []const u8, std_io: std.Io, specialization_strategy: base.SpecializationStrategy) InitError!BuildEnv {
        // Allocate builtin modules on heap to prevent moves that would invalidate internal pointers
        const builtin_modules = try gpa.create(BuiltinModules);
        errdefer gpa.destroy(builtin_modules);

        builtin_modules.* = try BuiltinModules.init(gpa, std_io);
        errdefer builtin_modules.deinit();

        return initWithBuiltinModules(gpa, mode, max_threads, target, cwd, std_io, builtin_modules, true, specialization_strategy);
    }

    pub fn initBorrowingBuiltinModules(
        gpa: Allocator,
        mode: Mode,
        max_threads: usize,
        target: roc_target.RocTarget,
        cwd: []const u8,
        std_io: std.Io,
        builtin_modules: *BuiltinModules,
        specialization_strategy: base.SpecializationStrategy,
    ) BuildEnv {
        return initWithBuiltinModules(gpa, mode, max_threads, target, cwd, std_io, builtin_modules, false, specialization_strategy);
    }

    fn initWithBuiltinModules(
        gpa: Allocator,
        mode: Mode,
        max_threads: usize,
        target: roc_target.RocTarget,
        cwd: []const u8,
        std_io: std.Io,
        builtin_modules: *BuiltinModules,
        owns_builtin_modules: bool,
        specialization_strategy: base.SpecializationStrategy,
    ) BuildEnv {
        var env = BuildEnv{
            .gpa = gpa,
            .mode = mode,
            .max_threads = max_threads,
            .target = target,
            .compiler_version = compiler_identity.compatibilityId(),
            .cwd = cwd,
            .workspace_roots = std.array_list.Managed([]const u8).init(gpa),
            .sink = OrderedSink.init(gpa),
            .builtin_modules = builtin_modules,
            .owns_builtin_modules = owns_builtin_modules,
            .filesystem = CoreCtx.default(gpa, gpa, std_io),
            .specialization_strategy = specialization_strategy,
        };

        // On native targets, enable HTTP downloads for URL packages.
        // On freestanding (WASM), fetchUrl remains the default stub (returns error.Unsupported).
        if (nativeFetchUrl) |fetch_fn| {
            env.filesystem.vtable.fetchUrl = fetch_fn;
        }
        // Note: `filesystem.vtable` is a value type so this mutation is safe.

        return env;
    }

    pub fn deinit(self: *BuildEnv) void {
        for (self.resolution_inputs.items) |input| self.gpa.free(input.path);
        self.resolution_inputs.deinit(self.gpa);
        if (comptime trace_build) {
            std.debug.print("[DEINIT] BuildEnv.deinit starting\n", .{});
        }

        {
            var note_it = self.version_notes.iterator();
            while (note_it.next()) |entry| {
                self.gpa.free(@constCast(entry.key_ptr.*));
                self.gpa.free(@constCast(entry.value_ptr.*));
            }
            self.version_notes.deinit(self.gpa);
        }

        if (self.package_cache_dir) |dir| self.gpa.free(@constCast(dir));
        if (self.compiler_owned_source_dir) |dir| self.gpa.free(@constCast(dir));

        if (self.root_url) |*url| url.deinit(self.gpa);
        if (self.main_url) |*url| url.deinit(self.gpa);

        // The coordinator borrows builtin modules through shutdown and its
        // teardown diagnostics, so release it before the builtin owner.
        if (self.coordinator) |coord| {
            coord.deinit();
            self.gpa.destroy(coord);
        }
        if (comptime trace_build) {
            std.debug.print("[DEINIT] coordinator done\n", .{});
        }

        // Borrowed builtins outlive this BuildEnv and are released by their owner.
        if (self.owns_builtin_modules) {
            self.builtin_modules.deinit();
            self.gpa.destroy(self.builtin_modules);
        }
        if (comptime trace_build) {
            std.debug.print("[DEINIT] builtin_modules done\n", .{});
        }

        // Deinit cache manager if present
        if (self.cache_manager) |cm| {
            cm.deinit();
            self.gpa.destroy(cm);
        }

        // Free discovery state
        if (self.discovered_root_abs) |ra| self.gpa.free(ra);
        if (self.discovered_root_dir) |rd| self.gpa.free(rd);
        if (self.entry_module_abs) |entry| self.gpa.free(@constCast(entry));
        if (self.entry_module_logical_path) |logical| self.gpa.free(@constCast(logical));
        replaceDiscoveredParse(&self.discovered_root_parse, null);
        replaceDiscoveredParse(&self.discovered_entry_parse, null);
        replaceDiscoveredParse(&self.discovered_platform_parse, null);
        // discovered_pkg_name is borrowed from the packages map key.

        if (comptime trace_build) {
            std.debug.print("[DEINIT] coordinator done, deinitializing packages...\n", .{});
        }

        // Deinit packages
        var pit = self.packages.iterator();
        while (pit.next()) |e| {
            var p = e.value_ptr.*;
            p.deinit(self.gpa);
            freeConstSlice(self.gpa, e.key_ptr.*);
        }
        self.packages.deinit(self.gpa);

        // Deinit roots and free the duplicated strings
        for (self.workspace_roots.items) |root| {
            self.gpa.free(root);
        }
        self.workspace_roots.deinit();

        self.sink.deinit();
    }

    /// Set the cache manager for this build environment
    pub fn setCacheManager(self: *BuildEnv, cache_manager: *CacheManager) void {
        self.cache_manager = cache_manager;
    }

    /// Create and attach the standard checked-module cache manager, owned by
    /// this BuildEnv (destroyed in deinit). Call before compilation starts so
    /// the Coordinator is constructed with it. Skipping cache attachment is
    /// an explicit `--no-cache` decision, never a default.
    pub fn enableDefaultCacheManager(self: *BuildEnv, verbose: bool) Allocator.Error!void {
        std.debug.assert(self.coordinator == null);
        std.debug.assert(self.cache_manager == null);
        const manager = try self.gpa.create(CacheManager);
        manager.* = CacheManager.init(self.gpa, .{
            .enabled = true,
            .verbose = verbose,
            .roc_ctx = self.filesystem,
        }, self.filesystem);
        self.cache_manager = manager;
    }

    pub fn getPlatformTargetsConfig(self: *const BuildEnv) ?targets_config_mod.TargetsConfig {
        const name = self.selected_platform_package_name orelse return null;
        const platform = self.packages.get(name) orelse return null;
        std.debug.assert(platform.kind == .platform);
        return platform.targets_config;
    }

    /// The linker symbols the selected platform's header names: its
    /// `provides` section's and its `hosted` section's, in header order.
    /// Null when no platform is selected.
    pub fn getPlatformLinkSymbols(self: *const BuildEnv) ?struct { provides: []const ProvidesEntry, hosted: []const []const u8 } {
        const name = self.selected_platform_package_name orelse return null;
        const platform = self.packages.get(name) orelse return null;
        std.debug.assert(platform.kind == .platform);
        return .{ .provides = platform.provides_entries.items, .hosted = platform.hosted_symbols.items };
    }

    /// Get the root_file of the platform package, if any.
    pub fn getPlatformRootFile(self: *const BuildEnv) ?[]const u8 {
        const name = self.selected_platform_package_name orelse return null;
        const platform = self.packages.get(name) orelse return null;
        std.debug.assert(platform.kind == .platform);
        return platform.root_file;
    }

    /// The verified content hash of the selected platform's bundle, or null
    /// when the platform is not a downloaded bundle. The platform's directory
    /// in the package cache is content-addressed by this hash, so it
    /// identifies every file in that directory.
    pub fn getPlatformBundleHash(self: *const BuildEnv) ?[]const u8 {
        const name = self.selected_platform_package_name orelse return null;
        const platform = self.packages.get(name) orelse return null;
        std.debug.assert(platform.kind == .platform);
        const url = platform.url orelse return null;
        return url.hash;
    }

    /// Set the target for this build environment.
    /// Must be called before compileDiscovered() if target needs to change after discovery.
    pub fn setTarget(self: *BuildEnv, target: roc_target.RocTarget) void {
        self.target = target;
    }

    pub fn setValidateTargetFilesForSelectedTarget(self: *BuildEnv, enabled: bool) void {
        self.validate_target_files_for_selected_target = enabled;
    }

    pub fn setDetailedLoweringTiming(self: *BuildEnv, enabled: bool) void {
        if (self.coordinator) |coordinator| coordinator.setDetailedLoweringTiming(enabled);
        self.detailed_lowering_timing = enabled;
    }

    pub fn setFinalizeExecutableArtifacts(self: *BuildEnv, enabled: bool) void {
        self.post_check_publication_mode = if (enabled) .executable_artifacts else .none;
    }

    pub fn setPostCheckPublicationMode(self: *BuildEnv, mode: PostCheckPublicationMode) void {
        self.post_check_publication_mode = mode;
    }

    pub fn setEntryValidation(self: *BuildEnv, validation: Can.Validation) void {
        self.entry_validation = validation;
    }

    pub fn setExpectDiagramDemand(self: *BuildEnv, demand: ExpectDiagramDemand) void {
        self.expect_diagram_demand = demand;
    }

    pub fn setRecordDerivedNeeds(self: *BuildEnv, enabled: bool) void {
        self.record_derived_needs = enabled;
    }

    pub fn setEntryClosureOnly(self: *BuildEnv, enabled: bool) void {
        self.entry_closure_only = enabled;
    }

    pub fn setRootSourceDirOverride(self: *BuildEnv, source_dir: []const u8) void {
        self.root_source_dir_override = source_dir;
    }

    /// Resolve the root header's relative package and platform paths against
    /// `dependency_dir` instead of the directory holding the root file. The
    /// build borrows `dependency_dir`.
    pub fn setRootDependencyDirOverride(self: *BuildEnv, dependency_dir: []const u8) void {
        self.root_dependency_dir_override = dependency_dir;
    }

    fn applyRootDependencyDirOverride(self: *BuildEnv, header_info: *HeaderInfo) BuildError!void {
        const dependency_dir = self.root_dependency_dir_override orelse return;
        const absolute = try self.makeAbsolute(dependency_dir);
        self.gpa.free(header_info.resolver_root.root_dir);
        header_info.resolver_root.root_dir = absolute;
    }

    pub fn setSyntheticRootSourceMapping(
        self: *BuildEnv,
        original_path: []const u8,
        original_source: []const u8,
        header_len: usize,
    ) void {
        self.synthetic_root_original_path = original_path;
        self.synthetic_root_original_source = original_source;
        self.setStagedEntryUserPath(original_path);
        self.synthetic_root_header_len = header_len;
        self.synthetic_root_header_lines = 0;
        self.setSyntheticRootPackageIdentity();
        self.setSyntheticRootPlatformPackageIdentity();
    }

    pub fn setSyntheticRootSourceMappingWithLineOffset(
        self: *BuildEnv,
        original_path: []const u8,
        original_source: []const u8,
        header_len: usize,
        header_lines: u32,
    ) void {
        self.setSyntheticRootSourceMapping(original_path, original_source, header_len);
        self.synthetic_root_header_lines = header_lines;
    }

    /// Report problems in the root's text from byte `shown_offset` on, which
    /// is `shown_source` and follows `lines_before` lines, under `shown_name`
    /// with lines counted from there. The root keeps its own package
    /// identity. The build borrows both slices.
    pub fn setRootReportSourceMapping(
        self: *BuildEnv,
        shown_name: []const u8,
        shown_source: []const u8,
        shown_offset: usize,
        lines_before: u32,
    ) void {
        self.synthetic_root_original_path = shown_name;
        self.synthetic_root_original_source = shown_source;
        self.synthetic_root_header_len = shown_offset;
        self.synthetic_root_header_lines = lines_before;
    }

    /// How the synthetic root's lines map to the user's file. The staging
    /// keeps the user's source byte-for-byte after its header, so whatever
    /// follows it is appended wiring.
    fn syntheticRootSourceMap(self: *const BuildEnv) base.StagedSourceMap {
        const original = self.synthetic_root_original_source orelse
            return .{ .header_lines = self.synthetic_root_header_lines, .footer_start = base.StagedSourceMap.no_footer };
        return .{
            .header_lines = self.synthetic_root_header_lines,
            .footer_start = @intCast(self.synthetic_root_header_len + original.len),
        };
    }

    /// Declare that the root is a staged copy of the user's file at
    /// `user_path`; see the `staged_entry_user_path` field.
    pub fn setStagedEntryUserPath(self: *BuildEnv, user_path: []const u8) void {
        self.staged_entry_user_path = user_path;
    }

    pub fn setSyntheticRootPackageIdentity(self: *BuildEnv) void {
        self.synthetic_root_identity = true;
    }

    pub fn setSyntheticRootPlatformPackageIdentity(self: *BuildEnv) void {
        self.synthetic_root_platform_identity = true;
    }

    /// Declare that the root being compiled came from this bundle URL; see
    /// the `root_url` field. The URL must carry a valid trailing content
    /// hash, matching what download validation already enforced.
    pub fn setRootUrl(self: *BuildEnv, url: []const u8) error{ OutOfMemory, InvalidUrl }!void {
        const parsed = base.url.parseUrlPath(url) catch return error.InvalidUrl;
        if (self.root_url) |*existing| {
            existing.deinit(self.gpa);
            // Cleared before the fallible init so a failure cannot leave a
            // dangling pointer for deinit to double-free.
            self.root_url = null;
        }
        self.root_url = try package_source.UrlSource.init(self.gpa, .{ .url = url, .url_id = parsed.url_id, .hash = parsed.hash });
    }

    /// Declare that an explicitly supplied `--main` came from this bundle
    /// URL; see the `main_url` field.
    pub fn setMainUrl(self: *BuildEnv, url: []const u8) error{ OutOfMemory, InvalidUrl }!void {
        const parsed = base.url.parseUrlPath(url) catch return error.InvalidUrl;
        if (self.main_url) |*existing| {
            existing.deinit(self.gpa);
            self.main_url = null;
        }
        self.main_url = try package_source.UrlSource.init(self.gpa, .{ .url = url, .url_id = parsed.url_id, .hash = parsed.hash });
    }

    pub fn setWatchInputTracking(self: *BuildEnv, enabled: bool) void {
        self.track_watch_inputs = enabled;
        if (self.coordinator) |coord| coord.setWatchInputTracking(enabled);
    }

    // Build the workspace starting from an app root file path.
    // Assumptions:
    // - All header-declared paths are local filesystem paths (no URLs).
    // - Shorthand aliases uniquely identify packages within this workspace.
    //
    // Uses the actor model coordinator for both single-threaded and multi-threaded modes.
    // The coordinator uses message passing to eliminate race conditions.
    pub fn build(self: *BuildEnv, root_file: []const u8) BuildRootError!void {
        try self.discoverDependencies(root_file);
        try self.compileDiscovered();
    }

    pub fn buildWithMain(self: *BuildEnv, root_file: []const u8, main_file: []const u8) BuildWithMainError!void {
        try self.discoverWithMain(root_file, main_file);
        try self.compileDiscovered();
    }

    /// Phase 1 of `buildWithMain`: resolve dependencies from `main_file` and
    /// make `root_file` the entry module. Follow with `compileDiscovered()`.
    pub fn discoverWithMain(self: *BuildEnv, root_file: []const u8, main_file: []const u8) BuildError!void {
        try self.discoverDependencies(main_file);
        try self.setDiscoveredEntryModule(root_file);
    }

    /// Walk `start_dir` and its parents for a file named `main.roc`.
    /// Returns an owned absolute path the caller must free, or null if none exists.
    pub fn findOwningMainRoc(gpa: Allocator, filesystem: CoreCtx, start_dir: []const u8) Allocator.Error!?[]u8 {
        var current = try std.fs.path.resolve(gpa, &.{start_dir});
        errdefer gpa.free(current);

        while (true) {
            const candidate = try std.fs.path.join(gpa, &.{ current, "main.roc" });
            defer gpa.free(candidate);

            if (try isMainRocIn(gpa, filesystem, current, candidate)) {
                const abs = try std.fs.path.resolve(gpa, &.{candidate});
                gpa.free(current);
                return abs;
            }

            const parent = std.fs.path.dirname(current) orelse {
                gpa.free(current);
                return null;
            };
            if (parent.len == 0 or std.mem.eql(u8, parent, current)) {
                gpa.free(current);
                return null;
            }
            const next = try gpa.dupe(u8, parent);
            gpa.free(current);
            current = next;
        }
    }

    /// Whether `candidate`, the path `dir`/`main.roc`, names a file that
    /// owns `dir` as its package's `main.roc`.
    pub fn isMainRocIn(gpa: Allocator, filesystem: CoreCtx, dir: []const u8, candidate: []const u8) Allocator.Error!bool {
        return filesystem.fileExists(candidate) and try isExactlyMainRoc(gpa, filesystem, dir, candidate);
    }

    /// A case-insensitive filesystem also reports `Main.roc` as `main.roc`.
    /// Only an entry spelled exactly `main.roc` owns its directory.
    fn isExactlyMainRoc(gpa: Allocator, filesystem: CoreCtx, dir: []const u8, candidate: []const u8) Allocator.Error!bool {
        const canonical = filesystem.canonicalize(candidate, gpa) catch |err| switch (err) {
            error.OutOfMemory => return error.OutOfMemory,
            // A file whose stored spelling cannot be read, such as a virtual
            // file, answers only to the name it was asked for.
            error.FileNotFound, error.AccessDenied, error.IoError => return true,
        };
        defer gpa.free(canonical);
        if (std.mem.eql(u8, std.fs.path.basename(canonical), "main.roc")) return true;
        // A symlink canonicalizes to its target's name; the entry itself decides.
        const entries = filesystem.listDirTop(dir, gpa) catch |err| switch (err) {
            error.OutOfMemory => return error.OutOfMemory,
            error.FileNotFound, error.AccessDenied, error.IoError => return false,
        };
        defer {
            for (entries) |entry| gpa.free(entry.path);
            gpa.free(entries);
        }
        for (entries) |entry| {
            if (std.mem.eql(u8, std.fs.path.basename(entry.path), "main.roc")) return true;
        }
        return false;
    }

    /// Set or clear the request that cancels this environment's builds (see
    /// `cancel_request`).
    pub fn setCancelRequest(self: *BuildEnv, request: ?*const std.atomic.Value(bool)) void {
        self.cancel_request = request;
        if (self.coordinator) |coord| coord.cancel_request = request;
    }

    /// Build `root_file`, using package aliases from an owning app/package/platform
    /// `main.roc` when the checked file is a child module.
    ///
    /// A root file that carries its own packages (app/default_app/package/platform)
    /// always uses its own header, regardless of `preferred_main`: `preferred_main`
    /// exists to supply package aliases for files that declare none of their own
    /// (module/type_module/hosted), not to override a root's own dependency graph.
    ///
    /// `preferred_main` (e.g. LSP workspace `{root}/main.roc` or CLI `--main`) wins
    /// when set and different from `root_file`. Otherwise module/type_module/hosted
    /// roots walk ancestor directories for `main.roc` (same convention as #6538).
    pub fn buildResolvingMain(self: *BuildEnv, root_file: []const u8, preferred_main: ?[]const u8) BuildWithMainError!void {
        try self.discoverResolvingMain(root_file, preferred_main);
        try self.compileDiscovered();
    }

    /// Phase 1 of `buildResolvingMain`: choose the discovery root and resolve
    /// its dependencies (downloading any uncached packages). Follow with
    /// `compileDiscovered()`.
    pub fn discoverResolvingMain(self: *BuildEnv, root_file: []const u8, preferred_main: ?[]const u8) BuildError!void {
        const root_abs = try self.makeAbsolute(root_file);
        defer self.gpa.free(root_abs);

        // A root that cannot be read is reported by whichever discovery below
        // reads it.
        var root_parse: ?DiscoveredParse = blk: {
            const source_read = self.readSourceFile(root_abs) catch |err| switch (err) {
                error.OutOfMemory => return error.OutOfMemory,
                error.FileNotFound, error.AccessDenied, error.StreamTooLong, error.IoError => break :blk null,
            };
            break :blk try self.parseSource(root_abs, source_read);
        };
        defer if (root_parse) |parsed| parsed.deinit();

        const kind = if (root_parse) |parsed| try headerPackageKind(self.gpa, parsed.ast) else null;
        const carries_packages = kind == .app or kind == .default_app or kind == .package or kind == .platform;
        if (carries_packages) {
            try self.discoverDependenciesParsed(root_file, takeDiscoveredParse(&root_parse));
            return;
        }

        if (preferred_main) |main_path| {
            const main_abs = try self.makeAbsolute(main_path);
            defer self.gpa.free(main_abs);
            if (std.mem.eql(u8, root_abs, main_abs)) {
                try self.discoverDependenciesParsed(root_file, takeDiscoveredParse(&root_parse));
            } else {
                // The main file is the discovery root here, so its bundle
                // provenance—not the checked file's—is the root identity.
                if (self.main_url) |*main_url| {
                    if (self.root_url) |*existing| {
                        existing.deinit(self.gpa);
                        self.root_url = null;
                    }
                    self.root_url = try package_source.UrlSource.init(self.gpa, main_url.view());
                }
                try self.discoverWithMain(root_file, main_path);
                replaceDiscoveredParse(&self.discovered_entry_parse, takeDiscoveredParse(&root_parse));
            }
            return;
        }

        const start_dir = std.fs.path.dirname(root_abs) orelse ".";
        if (try findOwningMainRoc(self.gpa, self.filesystem, start_dir)) |main_abs| {
            defer self.gpa.free(main_abs);
            if (!std.mem.eql(u8, root_abs, main_abs)) {
                try self.discoverWithMain(root_file, main_abs);
                replaceDiscoveredParse(&self.discovered_entry_parse, takeDiscoveredParse(&root_parse));
                return;
            }
        }

        if (self.workspace_source_root) |workspace_root| {
            const source_root = try self.makeAbsolute(workspace_root);
            defer self.gpa.free(source_root);
            if (try module_discovery.sourceFileLogicalPath(self.gpa, source_root, root_abs)) |logical_path| {
                self.gpa.free(logical_path);
                try self.discoverDependenciesInSourceRoot(root_file, takeDiscoveredParse(&root_parse), source_root);
                try self.setDiscoveredEntryModule(root_file);
                return;
            }
        }

        try self.discoverDependenciesParsed(root_file, takeDiscoveredParse(&root_parse));
    }

    /// The package kind a parsed file's header declares, or null when the
    /// header has syntax errors.
    fn headerPackageKind(gpa: Allocator, ast: *const parse.AST) Allocator.Error!?PackageKind {
        if (ast.hasErrors() and !try parse.fileHeaderIsUsable(gpa, ast)) {
            return null;
        }

        const file = ast.store.getFile();
        const header = ast.store.getHeader(file.header);
        return switch (header) {
            .app => if (ast.rootAppKind() == .default_platform) .default_app else .app,
            .package => .package,
            .platform => .platform,
            .module => .module,
            .hosted => .hosted,
            .type_module => if (ast.rootAppKind() == .default_platform) .default_app else .type_module,
            .default_app => .default_app,
            .malformed => null,
        };
    }

    fn takeDiscoveredParse(slot: *?DiscoveredParse) ?DiscoveredParse {
        const taken = slot.*;
        slot.* = null;
        return taken;
    }

    fn replaceDiscoveredParse(slot: *?DiscoveredParse, parsed: ?DiscoveredParse) void {
        if (slot.*) |old| old.deinit();
        slot.* = parsed;
    }

    fn setDiscoveredEntryModule(self: *BuildEnv, root_file: []const u8) BuildError!void {
        const pkg_name = self.discovered_pkg_name orelse return error.Internal;
        const root_pkg = self.packages.get(pkg_name) orelse return error.Internal;
        const root_abs = try self.makeAbsolute(root_file);
        errdefer self.gpa.free(root_abs);

        // The entry's identity must be the same logical path an import of it
        // resolves to, so it is taken relative to the source root that the
        // coordinator resolves this package's imports against.
        const source_root_override = if (self.root_source_dir_override) |source_dir|
            try self.makeAbsolute(source_dir)
        else
            null;
        defer if (source_root_override) |source_root| self.gpa.free(source_root);
        const source_root = source_root_override orelse root_pkg.root_dir;

        const logical_path = (try module_discovery.sourceFileLogicalPath(self.gpa, source_root, root_abs)) orelse {
            try self.emitEntryOutsidePackageReport(root_abs, root_pkg.root_file, source_root);
            try self.makeWorkspaceReportsDrainable();
            return error.PathOutsideWorkspace;
        };

        if (self.entry_module_abs) |old| self.gpa.free(@constCast(old));
        if (self.entry_module_logical_path) |old| self.gpa.free(@constCast(old));
        self.entry_module_abs = root_abs;
        self.entry_module_logical_path = logical_path;
    }

    fn emitEntryOutsidePackageReport(
        self: *BuildEnv,
        entry_abs: []const u8,
        package_root_file: []const u8,
        source_root: []const u8,
    ) Allocator.Error!void {
        var report = try Report.init(
            self.gpa,
            "Module Outside Package",
            "This module is not inside the source directory of the package that supplies its dependencies.",
            .runtime_error,
            .build,
        );
        errdefer report.deinit();
        try report.document.addText("Module: ");
        try report.document.addAnnotated(entry_abs, .path);
        try report.document.addLineBreak();
        try report.document.addText("Package: ");
        try report.document.addAnnotated(package_root_file, .path);
        try report.document.addLineBreak();
        try report.document.addText("Source directory: ");
        try report.document.addAnnotated(source_root, .path);
        try report.document.addLineBreaks(2);
        try report.document.addText("The checked module must be inside the selected package's source directory.");

        try self.sink.emitReport("workspace", "root", report);
    }

    /// Initialize the actor model coordinator.
    /// This must be called before compileDiscovered().
    pub fn initCoordinator(self: *BuildEnv) Allocator.Error!void {
        if (self.coordinator != null) return; // Already initialized

        // Propagate std_io to the ordered sink for its mutex operations
        self.sink.std_io = self.filesystem.std_io;

        const coord = try self.gpa.create(Coordinator);
        errdefer self.gpa.destroy(coord);
        coord.* = try Coordinator.init(
            self.gpa,
            self.mode,
            self.max_threads,
            self.target,
            self.builtin_modules,
            self.compiler_version,
            self.cache_manager,
            self.filesystem,
            self.specialization_strategy,
        );
        coord.source_pin_version = self.source_pin_version;
        if (self.staged_entry_user_path) |user_path| {
            if (self.discovered_root_abs) |staged_path| coord.staged_entry = .{
                .staged_path = staged_path,
                .user_path = user_path,
                .source_map = self.syntheticRootSourceMap(),
            };
        }
        // Enable hosted transform for platform modules - converts e_anno_only to e_hosted_lambda
        // This is required for roc build so that hosted functions can be called at runtime
        coord.enable_hosted_transform = true;
        coord.setWatchInputTracking(self.track_watch_inputs);
        coord.expect_diagram_demand = self.expect_diagram_demand;
        coord.record_derived_needs = self.record_derived_needs;
        coord.cancel_request = self.cancel_request;
        coord.runtime_lowering = self.runtime_lowering;
        coord.debug_observer = self.debug_observer;
        coord.compile_time_program_observer = self.compile_time_program_observer;
        coord.platform_checked_observer = self.platform_checked_observer;
        coord.setDetailedLoweringTiming(self.detailed_lowering_timing);
        coord.boxy_object_lowering = self.boxy_object_lowering;
        if (self.detailed_monotype_diagnostics) {
            coord.ctfe_timing.lowering.enableDetail();
            coord.detailed_publication_timing = true;
        }
        self.coordinator = coord;
    }

    /// Show `observer` the platform's root module as soon as it is checked.
    pub fn observePlatformChecked(self: *BuildEnv, observer: @import("coordinator.zig").PlatformCheckedObserver) void {
        if (self.coordinator) |coordinator| coordinator.platform_checked_observer = observer;
        self.platform_checked_observer = observer;
    }

    pub fn setRuntimeLowering(self: *BuildEnv, config: RuntimeLoweringConfig) void {
        if (self.coordinator) |coordinator| {
            std.debug.assert(coordinator.program_session == null);
            coordinator.runtime_lowering = config;
        }
        self.runtime_lowering = config;
    }

    /// A configured runtime consumer must consume the checked program's exact
    /// retained lowering session rather than begin another specialization pass.
    pub fn runtimeProgramSession(self: *BuildEnv) ?*eval.CompileTimeFinalization.ProgramSession {
        if (self.runtime_lowering == null) return null;
        const coordinator = self.coordinator orelse
            base.invariant("build env invariant violated: runtime lowering is configured before coordinator initialization", .{});
        if (coordinator.program_session) |*session| return session;
        base.invariant("build env invariant violated: runtime lowering is configured but the checked program retained no program session", .{});
    }

    /// The programs compile-time evaluation lowered and completed, while
    /// its program session retains them.
    pub fn compileTimeStages(self: *BuildEnv) ?*const eval.CompileTimeFinalization.CompletedStages {
        const coordinator = self.coordinator orelse return null;
        const session = if (coordinator.program_session) |*session| session else return null;
        return if (session.completed) |*completed| completed else null;
    }

    /// Reuse compilation workers for post-check lowering after checking finishes.
    ///
    /// Embeddings without a coordinator retain sequential post-check lowering.
    pub fn postCheckExecutor(self: *BuildEnv) ?base.post_check_task_executor.Executor {
        const coordinator = self.coordinator orelse return null;
        return coordinator.postCheckExecutor();
    }

    /// Register a directory as a workspace root, skipping it if an existing root
    /// already contains it. The root is stored resolved, the form every sandbox
    /// check resolves its candidate path into before comparing bytes, so the
    /// spelling a caller found the directory under (a cache root taken from the
    /// environment, say) never decides whether a path is inside it.
    fn addWorkspaceRoot(self: *BuildEnv, dir: []const u8) Allocator.Error!void {
        const resolved = try std.fs.path.resolve(self.gpa, &.{dir});
        errdefer self.gpa.free(resolved);
        if (PathUtils.isWithinRoot(resolved, self.workspace_roots.items)) {
            self.gpa.free(resolved);
            return;
        }
        try self.workspace_roots.append(resolved);
    }

    /// Phase 1: Parse headers, create package entries, extract TargetsConfig, and populate
    /// shorthands. Does NOT init the Coordinator, allowing the caller to inspect
    /// discovered state (e.g., TargetsConfig) and change the target before compilation.
    pub fn discoverDependencies(self: *BuildEnv, root_file: []const u8) BuildError!void {
        try self.discoverDependenciesParsed(root_file, null);
    }

    /// `discoverDependencies` for a root that may already be parsed; this
    /// takes ownership of `root_parse`.
    fn discoverDependenciesParsed(self: *BuildEnv, root_file: []const u8, root_parse: ?DiscoveredParse) BuildError!void {
        try self.discoverDependenciesInSourceRoot(root_file, root_parse, null);
    }

    /// `discoverDependenciesParsed` whose root package's source root is
    /// `source_root` (an absolute directory containing `root_file`), or the
    /// root file's own directory when null.
    fn discoverDependenciesInSourceRoot(
        self: *BuildEnv,
        root_file: []const u8,
        root_parse: ?DiscoveredParse,
        source_root: ?[]const u8,
    ) BuildError!void {
        var unused_root_parse = root_parse;
        defer if (unused_root_parse) |parsed| parsed.deinit();

        const root_abs = try self.makeAbsolute(root_file);
        // Store immediately so deinit() frees on any subsequent error
        self.discovered_root_abs = root_abs;
        const root_dir = if (source_root) |dir|
            try std.fs.path.resolve(self.gpa, &.{dir})
        else if (std.fs.path.dirname(root_abs)) |d|
            try std.fs.path.resolve(self.gpa, &.{d})
        else
            try self.gpa.dupe(u8, ".");
        self.discovered_root_dir = root_dir;

        try self.addWorkspaceRoot(root_dir);

        const root_provenance = self.discoveryRootProvenance();
        var header_info = if (takeDiscoveredParse(&unused_root_parse)) |parsed| blk: {
            self.observeHeaderInput(root_provenance, parsed.path, parsed.source_file_state) catch |err| {
                parsed.deinit();
                return err;
            };
            break :blk try self.headerInfo(parsed);
        } else try self.parseHeaderDeps(root_abs, root_provenance);
        defer header_info.deinit(self.gpa);
        try self.applyRootDependencyDirOverride(&header_info);
        replaceDiscoveredParse(&self.discovered_root_parse, takeDiscoveredParse(&header_info.parsed));

        // Absolute platform specs are rejected for every command, matching the
        // run path, so a project cannot pass `roc check` and then fail on its
        // first `roc run`.
        for (header_info.resolver_root.deps) |dep| {
            if (dep.is_platform and std.fs.path.isAbsolute(dep.spec)) {
                try self.emitAbsolutePlatformPathReport(dep.spec);
                try self.makeWorkspaceReportsDrainable();
                return error.InvalidDependency;
            }
        }

        // Every header kind names a module this build can root at: apps and
        // default apps produce programs, and the rest are compiled for their own
        // definitions and `expect`s. A file whose header parsed into none of them
        // already failed in `parseHeaderDeps`.

        // Create package entry keyed by stable package identity. Real roots use
        // their canonical path; URL-launched roots use their bundle URL because
        // the extracted directory is a storage detail; synthetic default-app
        // roots keep the explicit synthetic identity because their temporary
        // paths are ephemeral.
        const root_identity = try package_identity.packageIdentityFor(
            self.gpa,
            self.filesystem,
            if (self.synthetic_root_identity)
                .synthetic_app
            else if (self.root_url) |*root_url|
                .{ .url = root_url.url }
            else
                .{ .local_path = root_abs },
        );
        defer self.gpa.free(root_identity);

        const key_pkg = try self.gpa.dupe(u8, root_identity);
        const pkg_root_file = try self.gpa.dupe(u8, root_abs);
        const pkg_root_dir = try self.gpa.dupe(u8, root_dir);

        try self.packages.put(self.gpa, key_pkg, .{
            .name = try self.gpa.dupe(u8, root_identity),
            .kind = header_info.kind,
            .root_file = pkg_root_file,
            .root_file_state = header_info.source_file_state,
            .root_dir = pkg_root_dir,
            .url = if (self.root_url) |*root_url| try package_source.UrlSource.init(self.gpa, root_url.view()) else null,
        });
        self.discovered_pkg_name = key_pkg;

        // Transfer provides entries from header to package for app or platform roots.
        // For platforms, also transfer targets_config.
        if (header_info.kind == .platform or header_info.kind == .app or header_info.kind == .default_app) {
            if (self.packages.getPtr(key_pkg)) |pkg| {
                pkg.provides_entries = header_info.provides_entries;
                header_info.provides_entries = .empty; // Prevent double-free in deinit
                pkg.hosted_symbols = header_info.hosted_symbols;
                header_info.hosted_symbols = .empty; // Prevent double-free in deinit
                pkg.targets_config = header_info.targets_config;
                header_info.targets_config = null; // Prevent double-free in deinit
            }
        }
        if (header_info.kind == .package or header_info.kind == .platform) {
            if (self.packages.getPtr(key_pkg)) |pkg| {
                self.moveHeaderPublicSurfaceToPackage(pkg, &header_info);
            }
        }

        // Resolve the full dependency graph (downloads plus version solving),
        // then materialize the resolved packages and their shorthands.
        if (header_info.kind == .app or header_info.kind == .default_app or header_info.kind == .package or header_info.kind == .platform) {
            try self.resolveAndMaterialize(key_pkg, header_info.resolver_root);
        }
    }

    /// Resolve the dependency graph rooted at `root_file` (downloading any
    /// uncached bundles so their headers can be read) without compiling,
    /// materializing packages, or touching any source file. Resolution
    /// diagnostics are emitted as workspace reports and surface as
    /// `error.InvalidDependency`, exactly as a build would report them.
    pub fn resolveDependencyGraph(self: *BuildEnv, root_file: []const u8) BuildError!package_resolution.Resolved {
        const root_abs = try self.makeAbsolute(root_file);
        self.discovered_root_abs = root_abs;
        const root_dir = if (std.fs.path.dirname(root_abs)) |d| try std.fs.path.resolve(self.gpa, &.{d}) else try self.gpa.dupe(u8, ".");
        self.discovered_root_dir = root_dir;

        var header_info = try self.parseHeaderDeps(root_abs, self.discoveryRootProvenance());
        defer header_info.deinit(self.gpa);
        try self.applyRootDependencyDirOverride(&header_info);

        try self.ensurePackageCacheDir();
        var ctx_fetcher = self.resolutionFetcher();
        var resolver = package_resolution.Resolver.init(self.gpa, ctx_fetcher.fetcher(), self.resolution_config);
        defer resolver.deinit();
        if (self.root_url) |*root_url| resolver.setRootUrl(root_url.url);

        return resolver.resolveScannedRoot(header_info.resolver_root) catch |err| switch (err) {
            error.OutOfMemory => return error.OutOfMemory,
            error.ResolutionFailed => {
                try self.emitResolutionFailure(&resolver);
                return error.InvalidDependency;
            },
        };
    }

    /// Phase 2: Initialize the Coordinator, create coordinator packages from the
    /// discovered BuildEnv packages, and run compilation to completion.
    /// Must be called after discoverDependencies().
    pub fn compileDiscovered(self: *BuildEnv) CompileDiscoveredError!void {
        const pkg_name = self.discovered_pkg_name orelse unreachable; // Must call discoverDependencies() first

        if (self.validate_target_files_for_selected_target) {
            try self.validateDiscoveredPlatformTargetFilesForCurrentTarget();
        }

        // Initialize coordinator if not already done
        try self.initCoordinator();
        const coord = self.coordinator.?;

        // Look up the root file from the package entry (already stored by discoverDependencies)
        const root_pkg = self.packages.get(pkg_name) orelse unreachable; // Must call discoverDependencies() first
        const pkg_root_file = root_pkg.root_file;

        // Create coordinator packages mirroring BuildEnv packages
        // Skip .module kind packages - these are platform-exposed modules (e.g., Stdout)
        // that were incorrectly registered as packages. They should be modules within
        // the platform package, not separate packages.
        if (comptime trace_build) {
            std.debug.print("[BUILD] Creating coordinator packages from {} BuildEnv packages:\n", .{self.packages.count()});
        }
        var test_owned_packages = try self.collectTestOwnedPackages(self.gpa);
        defer test_owned_packages.deinit(self.gpa);
        var pkg_it = self.packages.iterator();
        while (pkg_it.next()) |entry| {
            const pkg = entry.value_ptr.*;

            // Skip module-type packages - they're platform-exposed modules, not real packages
            // BUT don't skip the main package we're building, even if it's a module
            const is_main_pkg = std.mem.eql(u8, entry.key_ptr.*, pkg_name);
            if (!is_main_pkg and (pkg.kind == .module or pkg.kind == .type_module)) {
                if (comptime trace_build) {
                    std.debug.print("[BUILD]   Skipping module-as-package: {s}\n", .{entry.key_ptr.*});
                }
                continue;
            }

            if (comptime trace_build) {
                std.debug.print("[BUILD]   Package: {s} root_dir={s} kind={}\n", .{ entry.key_ptr.*, pkg.root_dir, pkg.kind });
            }
            const coord_pkg = if (pkg.url) |url|
                try coord.ensurePackageWithUrl(entry.key_ptr.*, pkg.root_dir, url.view())
            else
                try coord.ensurePackage(entry.key_ptr.*, pkg.root_dir);
            coord_pkg.module_role = if (test_owned_packages.contains(entry.key_ptr.*)) .user else .dependency;
            try coord_pkg.setRootFile(self.gpa, pkg.root_file);
            for (pkg.public_surface.modules.items) |public_module| {
                try coord_pkg.addPublicModule(
                    self.gpa,
                    public_module.name,
                    public_module.target,
                    public_module.nested_type,
                );
            }
            try coord_pkg.finishPublicModules(self.gpa);

            // The coordinator gates the hosted transform (and app-root artifact
            // lookups) on knowing which package is the app; app modules must
            // never have annotation-only defs rewritten into hosted lambdas,
            // and app-less builds (platform/package/module roots) record that
            // explicitly so every module takes the transform.
            if (is_main_pkg) {
                coord.markRootPackage(coord_pkg.name);
                if (pkg.kind == .app or pkg.kind == .default_app) {
                    coord.markAppPackage(coord_pkg.name);
                } else {
                    coord.markNoAppPackage();
                }
            }

            // Copy shorthands to coordinator package
            // Only copy shorthands that map to real packages, not module-as-package entries
            var sh_it = pkg.shorthands.iterator();
            while (sh_it.next()) |sh_entry| {
                const target_name = sh_entry.value_ptr.name;
                // Check if the target is a real package or a module-as-package
                if (self.packages.get(target_name)) |target_pkg| {
                    if (target_pkg.kind == .module or target_pkg.kind == .type_module) {
                        if (comptime trace_build) {
                            std.debug.print("[BUILD]     Skipping shorthand to module: {s} -> {s}\n", .{ sh_entry.key_ptr.*, target_name });
                        }
                        continue;
                    }
                }

                if (comptime trace_build) {
                    std.debug.print("[BUILD]     Shorthand: {s} -> {s}\n", .{ sh_entry.key_ptr.*, target_name });
                }
                try coord_pkg.shorthands.put(
                    try self.gpa.dupe(u8, sh_entry.key_ptr.*),
                    try self.gpa.dupe(u8, target_name),
                );
            }
        }

        // Queue root module in coordinator
        const coord_pkg = coord.getPackage(pkg_name).?;
        // When an owning `main.roc` supplied the packages, the file the build
        // was pointed at is a separate entry module and owns the entry
        // validation; the `main.roc` root is validated as an ordinary module.
        const has_separate_entry = if (self.entry_module_abs) |entry_file|
            !std.mem.eql(u8, entry_file, pkg_root_file)
        else
            false;
        // Under `entry_closure_only`, the owning `main.roc` and the selected
        // platform supply packages only: neither becomes a module, and the
        // entry module is its package's root, exactly as when it is built
        // without an owning `main.roc`.
        const entry_is_only_root = has_separate_entry and self.entry_closure_only;
        const diagram_starts = self.diagramStarts(pkg_root_file);
        // Resolve the selected header's slots as their owning modules finish.
        // This neither checks nor adds the platform root to a module test.
        if (self.selected_platform_package_name) |platform_name| {
            coord.markPlatformPackage(platform_name);
            // A specialized compilation never schedules Boxy library units.
            // Its hosted calls use the checked platform, not a library plan.
            if (self.specialization_strategy == .boxy) {
                const parsed = if (std.mem.eql(u8, platform_name, pkg_name)) self.discovered_root_parse else self.discovered_platform_parse;
                if (parsed) |platform| coord.hosted_header = try @import("hosted_header.zig").Plan.init(self.gpa, platform.ast);
            }
        }
        if (entry_is_only_root or diagram_starts != null) {
            replaceDiscoveredParse(&self.discovered_root_parse, null);
        } else {
            // A root whose package source root is not its own directory (see
            // `workspace_source_root`) was set as the entry with its logical
            // path, which is its module identity there.
            const module_name = if (self.entry_module_abs != null and !has_separate_entry)
                self.entry_module_logical_path.?
            else
                base.module_path.getModuleName(pkg_root_file);
            const root_id = try coord_pkg.ensureModule(self.gpa, module_name, pkg_root_file);
            coord_pkg.modules.items[root_id].validation = if (has_separate_entry) .checking else self.entry_validation;
            if (self.root_source_dir_override) |source_dir| {
                coord_pkg.modules.items[root_id].source_dir_override = try self.gpa.dupe(u8, source_dir);
            }
            if (self.packages.get(pkg_name)) |queued_root_pkg| {
                if (queued_root_pkg.kind == .platform) {
                    coord_pkg.modules.items[root_id].explicit_root_ident_names = try self.targetConfigRootIdentNames(queued_root_pkg.targets_config);
                }
            }
            coord_pkg.modules.items[root_id].depth = 0;
            coord_pkg.root_module_id = root_id;
            coord_pkg.remaining_modules += 1;
            coord.total_remaining += 1;
        }

        // Start workers (for multi-threaded mode)
        try coord.start();

        // Queue initial parse task
        if (coord_pkg.root_module_id) |root_id| {
            if (takeDiscoveredParse(&self.discovered_root_parse)) |parsed| {
                try coord.enqueueDiscoveredParseTask(pkg_name, root_id, parsed);
            } else {
                try coord.enqueueParseTask(pkg_name, root_id);
            }
        }

        if (diagram_starts) |modules| try self.enqueueDiagramStarts(coord, modules);

        if (self.entry_module_abs) |entry_file| {
            if (has_separate_entry and diagram_starts == null) {
                const entry_module_name = self.entry_module_logical_path orelse return error.Internal;
                const entry_id = try coord_pkg.ensureModule(self.gpa, entry_module_name, entry_file);
                const entry_module = &coord_pkg.modules.items[entry_id];
                entry_module.validation = .explicit_roots;
                if (entry_is_only_root) coord_pkg.root_module_id = entry_id;
                // Unless this file is its package's root, the build's root is
                // the `main.roc` that supplied the packages, so the
                // coordinator would otherwise take this
                // file—the one the compiler was actually pointed at—for a
                // module reached through imports, and withhold `default_app`
                // from it. See `Coordinator.markTargetedModule`.
                coord.markTargetedModule(coord_pkg.name, entry_id);
                if (entry_module.phase == .Parse) {
                    entry_module.depth = 0;
                    coord_pkg.remaining_modules += 1;
                    coord.total_remaining += 1;
                    if (takeDiscoveredParse(&self.discovered_entry_parse)) |parsed| {
                        try coord.enqueueDiscoveredParseTask(pkg_name, entry_id, parsed);
                    } else {
                        try coord.enqueueParseTask(pkg_name, entry_id);
                    }
                }
            }
        }

        // Queue exactly the platform selected by dependency resolution.
        if (self.selected_platform_package_name) |platform_name| {
            const pf_pkg = self.packages.get(platform_name) orelse return error.Internal;
            std.debug.assert(pf_pkg.kind == .platform);
            if (coord.getPackage(platform_name)) |platform_coord_pkg| {
                // A selected platform that is itself the build root was
                // already queued above; marking it is sufficient here.
                if (!entry_is_only_root and diagram_starts == null and !std.mem.eql(u8, platform_name, pkg_name)) {
                    const plat_module_name = base.module_path.getModuleName(pf_pkg.root_file);
                    const plat_root_id = try platform_coord_pkg.ensureModule(self.gpa, plat_module_name, pf_pkg.root_file);
                    if (platform_coord_pkg.modules.items[plat_root_id].phase == .Parse) {
                        platform_coord_pkg.modules.items[plat_root_id].explicit_root_ident_names = try self.targetConfigRootIdentNames(pf_pkg.targets_config);
                        platform_coord_pkg.modules.items[plat_root_id].depth = 1;
                        platform_coord_pkg.root_module_id = plat_root_id;
                        platform_coord_pkg.remaining_modules += 1;
                        coord.total_remaining += 1;
                        if (takeDiscoveredParse(&self.discovered_platform_parse)) |parsed| {
                            try coord.enqueueDiscoveredParseTask(platform_name, plat_root_id, parsed);
                        } else {
                            try coord.enqueueParseTask(platform_name, plat_root_id);
                        }
                        if (comptime trace_build) {
                            std.debug.print("[BUILD] Queued platform root module: {s} in package {s}\n", .{ plat_module_name, platform_name });
                        }
                    }
                }
            }
        }

        // A discovered parse whose module was not queued above belongs to a
        // module this coordinator already compiled.
        replaceDiscoveredParse(&self.discovered_entry_parse, null);
        replaceDiscoveredParse(&self.discovered_platform_parse, null);

        // Run coordinator loop. On failure, still move whatever reports have
        // accumulated into the ordered sink so callers can drain and render
        // them before propagating the error.
        self.executable_artifacts_finalized = false;
        coord.coordinatorLoop() catch |err| {
            self.emitAccumulatedReportsForError();
            return err;
        };
        if (self.defer_post_check) return;
        try self.finishCheckedProgram();
    }

    /// The modules this build starts from in place of its root file: the ones
    /// it diagrams, unless they include a file the build starts from anyway:
    /// its root file, which imports the others, or its platform's, which
    /// needs the root file to supply what it requires. A package whose source
    /// root the caller chose resolves its imports through its root module, so
    /// a build of one starts there.
    fn diagramStarts(self: *const BuildEnv, pkg_root_file: []const u8) ?*const ExpectDiagramDemand.Modules {
        const modules = switch (self.expect_diagram_demand) {
            .effectful, .every => return null,
            .modules => |modules| modules,
        };
        if (self.root_source_dir_override != null) return null;
        if (modules.contains(self.entry_module_abs orelse pkg_root_file)) return null;
        if (self.selected_platform_package_name) |platform_name| {
            const platform = self.packages.get(platform_name) orelse
                base.invariant("build env invariant violated: the selected platform names no package", .{});
            if (modules.contains(platform.root_file)) return null;
        }
        return modules;
    }

    /// Queue each of `modules` as the build of the root file that reached it
    /// did: an ordinary module of its package.
    fn enqueueDiagramStarts(self: *BuildEnv, coord: *Coordinator, modules: *const ExpectDiagramDemand.Modules) CompileDiscoveredError!void {
        for (modules.keys(), modules.values()) |path, start| {
            // A package whose definition changed since that build may be gone.
            const pkg = coord.getPackage(start.package) orelse return error.FileNotFound;
            const module_id = try pkg.ensureModule(self.gpa, start.name, path);
            const module = &pkg.modules.items[module_id];
            module.depth = 0;
            pkg.remaining_modules += 1;
            coord.total_remaining += 1;
            if (self.diagram_start == null) self.diagram_start = .{ .package = pkg.name, .module_id = module_id };
            try coord.enqueueParseTask(pkg.name, module_id);
        }
    }

    pub fn finishCheckedProgram(self: *BuildEnv) CompileDiscoveredError!void {
        const coord = self.coordinator orelse
            base.invariant("build env invariant violated: checked program finished before coordinator initialization", .{});
        const test_modules = try self.collectProgramTestModules(self.gpa, coord);
        defer self.gpa.free(test_modules);
        coord.program_test_modules = test_modules;
        defer coord.program_test_modules = &.{};
        coord.finishCheckedProgram(self.post_check_publication_mode) catch |err| {
            self.emitAccumulatedReportsForError();
            return err;
        };
        self.executable_artifacts_finalized = coord.hasCheckedProgram();

        try self.resolvePlatformTargetConfigConstants();
        try self.reportEffectfulExpectsWithoutIsolatedHost(coord);

        try self.emitCoordinatorReports();

        // Deterministic emission
        try self.emitDeterministic();

        if (comptime trace_build) {
            std.debug.print("[BUILD] compileDiscovered complete\n", .{});
        }
    }

    fn targetConfigRootIdentNames(
        self: *BuildEnv,
        maybe_targets_config: ?targets_config_mod.TargetsConfig,
    ) Allocator.Error![]const []const u8 {
        var names = std.ArrayList([]const u8).empty;
        errdefer {
            for (names.items) |name| self.gpa.free(name);
            names.deinit(self.gpa);
        }

        const targets_config = maybe_targets_config orelse return try names.toOwnedSlice(self.gpa);
        var seen = std.StringHashMapUnmanaged(void){};
        defer seen.deinit(self.gpa);

        try self.appendTargetConfigRootIdentNames(&names, &seen, targets_config.targets);

        return try names.toOwnedSlice(self.gpa);
    }

    fn appendTargetConfigRootIdentNames(
        self: *BuildEnv,
        names: *std.ArrayList([]const u8),
        seen: *std.StringHashMapUnmanaged(void),
        specs: []const targets_config_mod.TargetLinkSpec,
    ) Allocator.Error!void {
        for (specs) |spec| {
            const wasm = spec.wasm orelse continue;
            try self.appendTargetConfigRootIdentName(names, seen, wasm.import_memory_ident);
            try self.appendTargetConfigRootIdentName(names, seen, wasm.minimum_memory_ident);
            try self.appendTargetConfigRootIdentName(names, seen, wasm.maximum_memory_ident);
            try self.appendTargetConfigRootIdentName(names, seen, wasm.initial_stack_size_ident);
            try self.appendTargetConfigRootIdentName(names, seen, wasm.global_base_ident);
        }
    }

    fn appendTargetConfigRootIdentName(
        self: *BuildEnv,
        names: *std.ArrayList([]const u8),
        seen: *std.StringHashMapUnmanaged(void),
        maybe_ident: ?[]const u8,
    ) Allocator.Error!void {
        const ident = maybe_ident orelse return;
        const entry = try seen.getOrPut(self.gpa, ident);
        if (entry.found_existing) return;
        entry.value_ptr.* = {};
        errdefer _ = seen.remove(ident);
        const owned = try self.gpa.dupe(u8, ident);
        errdefer self.gpa.free(owned);
        try names.append(self.gpa, owned);
    }

    const PackageKind = enum { app, package, platform, module, hosted, type_module, default_app };

    /// A mapping from a Roc identifier to an FFI symbol name, extracted from
    /// a platform's `provides { "roc_ffi_symbol": roc_ident }` clause.
    pub const ProvidesEntry = struct {
        roc_ident: []const u8,
        ffi_symbol: []const u8,
    };

    const PublicSurface = module_discovery.PublicSurface;

    const PackageRef = struct {
        name: []const u8, // Package name (alias in workspace)
        root_file: []const u8, // Absolute path to root module of the package
    };

    const Package = struct {
        name: []u8,
        kind: PackageKind,
        root_file: []u8,
        root_file_state: ?watch_inputs.State,
        root_dir: []u8,
        url: ?package_source.UrlSource = null,
        shorthands: std.StringHashMapUnmanaged(PackageRef) = .{},
        /// Source-local public declarations from a package or platform header.
        public_surface: PublicSurface = .{},
        provides_entries: std.ArrayListUnmanaged(ProvidesEntry) = .empty,
        /// The symbol strings of a platform header's `hosted` section.
        hosted_symbols: std.ArrayListUnmanaged([]const u8) = .empty,
        targets_config: ?targets_config_mod.TargetsConfig = null,

        fn deinit(self: *Package, gpa: Allocator) void {
            if (self.url) |*url| url.deinit(gpa);
            if (self.targets_config) |tc| tc.deinit(gpa);
            self.public_surface.deinit(gpa);
            for (self.provides_entries.items) |entry| {
                freeConstSlice(gpa, entry.roc_ident);
                freeConstSlice(gpa, entry.ffi_symbol);
            }
            self.provides_entries.deinit(gpa);
            for (self.hosted_symbols.items) |symbol| freeConstSlice(gpa, symbol);
            self.hosted_symbols.deinit(gpa);
            var it = self.shorthands.iterator();
            while (it.next()) |e| {
                freeConstSlice(gpa, e.key_ptr.*);
                freeConstSlice(gpa, e.value_ptr.name);
                freeConstSlice(gpa, e.value_ptr.root_file);
            }
            self.shorthands.deinit(gpa);
            freeSlice(gpa, self.name);
            freeSlice(gpa, self.root_file);
            freeSlice(gpa, self.root_dir);
        }
    };

    const HeaderInfo = struct {
        kind: PackageKind,
        source_file_state: ?watch_inputs.State,
        /// Source-local public declarations from a package or platform header.
        public_surface: PublicSurface = .{},
        resolver_root: package_resolution.FetchedPackage,
        /// Platform provides entries (roc_ident -> ffi_symbol mapping)
        provides_entries: std.ArrayListUnmanaged(ProvidesEntry) = .empty,
        /// The symbol strings of a platform header's `hosted` section.
        hosted_symbols: std.ArrayListUnmanaged([]const u8) = .empty,
        /// Targets configuration extracted from platform header
        targets_config: ?targets_config_mod.TargetsConfig = null,
        /// The file this header was read from, parsed in full.
        parsed: ?DiscoveredParse = null,

        fn deinit(self: *HeaderInfo, gpa: Allocator) void {
            if (self.parsed) |parsed| parsed.deinit();
            if (self.targets_config) |tc| tc.deinit(gpa);
            self.resolver_root.deinit(gpa);
            self.public_surface.deinit(gpa);
            for (self.provides_entries.items) |entry| {
                freeConstSlice(gpa, entry.roc_ident);
                freeConstSlice(gpa, entry.ffi_symbol);
            }
            self.provides_entries.deinit(gpa);
            for (self.hosted_symbols.items) |symbol| freeConstSlice(gpa, symbol);
            self.hosted_symbols.deinit(gpa);
        }
    };

    fn clearPackagePublicSurface(self: *BuildEnv, pkg: *Package) void {
        pkg.public_surface.deinit(self.gpa);
        pkg.public_surface = .{};
    }

    fn moveHeaderPublicSurfaceToPackage(self: *BuildEnv, pkg: *Package, header_info: *HeaderInfo) void {
        self.clearPackagePublicSurface(pkg);
        pkg.public_surface = header_info.public_surface;
        header_info.public_surface = .{};
    }

    fn setPackagePublicModules(self: *BuildEnv, pkg: *Package, exposes: package_resolution.Exposes) (Allocator.Error || error{PathOutsideWorkspace})!void {
        const modules = switch (exposes) {
            .modules => |modules| modules,
            .escapes_package_root => return error.PathOutsideWorkspace,
        };
        var surface: PublicSurface = .{};
        errdefer surface.deinit(self.gpa);
        try surface.modules.ensureTotalCapacityPrecise(self.gpa, modules.len);
        for (modules) |module| {
            const name = try self.gpa.dupe(u8, module.name);
            errdefer self.gpa.free(name);
            const target = try self.gpa.dupe(u8, module.target);
            errdefer self.gpa.free(target);
            const nested_type = if (module.nested_type) |nested| try self.gpa.dupe(u8, nested) else null;
            surface.modules.appendAssumeCapacity(.{ .name = name, .target = target, .nested_type = nested_type });
        }
        self.clearPackagePublicSurface(pkg);
        pkg.public_surface = surface;
    }

    fn setHeaderPublicSurface(
        self: *BuildEnv,
        info: *HeaderInfo,
        ast: *const parse.AST,
        exposes: parse.AST.Collection.Idx,
        kind: module_discovery.PublicSurfaceKind,
    ) (Allocator.Error || error{PathOutsideWorkspace})!void {
        var surface = module_discovery.extractPublicSurface(ast, exposes, kind, self.gpa) catch |err| switch (err) {
            error.ImportEscapesPackageRoot => return error.PathOutsideWorkspace,
            error.OutOfMemory => return error.OutOfMemory,
        };
        errdefer surface.deinit(self.gpa);
        info.public_surface.deinit(self.gpa);
        info.public_surface = surface;
    }

    /// Distinguishes mutable local headers, which watch mode records, from
    /// immutable URL package roots.
    const HeaderProvenance = enum { local, url };

    /// Classifies the discovery root as `.url` when `root_url` names an
    /// immutable URL bundle, and `.local` otherwise.
    fn discoveryRootProvenance(self: *const BuildEnv) HeaderProvenance {
        return if (self.root_url == null) .local else .url;
    }

    /// Record a local header read's consumed state before header validation can
    /// fail, keeping the repair input on discovery failure.
    fn observeHeaderInput(self: *BuildEnv, provenance: HeaderProvenance, path: []const u8, state: ?watch_inputs.State) Allocator.Error!void {
        if (!self.track_watch_inputs) return;
        switch (provenance) {
            .url => return,
            .local => {},
        }
        const consumed = state orelse
            base.invariant("build env invariant violated: tracked local header read has no file state: {s}", .{path});
        try observeResolutionInput(self, path, consumed);
    }

    /// Read and parse `file_path` in full, then read its header. A file that
    /// cannot be read is reported here. Records a local file's consumed state
    /// before reporting read errors or validating the header.
    fn parseHeaderDeps(self: *BuildEnv, file_path: []const u8, provenance: HeaderProvenance) BuildError!HeaderInfo {
        const file_abs = try std.fs.path.resolve(self.gpa, &.{file_path});
        defer self.gpa.free(file_abs);
        const source_read = self.readSourceFile(file_abs) catch |err| {
            switch (err) {
                error.OutOfMemory => {},
                error.FileNotFound => try self.observeHeaderInput(provenance, file_abs, .missing),
                error.AccessDenied, error.IoError, error.StreamTooLong => try self.observeHeaderInput(provenance, file_abs, .unreadable),
            }
            const report = blk: switch (err) {
                error.FileNotFound => {
                    var report = try Report.initWithPath(self.gpa, "File Not Found", "I could not find the file ", file_abs, ".", .fatal, .build);
                    try report.document.addText("Make sure the file exists and you do not have any typos in its name or path.");
                    break :blk report;
                },

                error.AccessDenied,
                error.IoError,
                error.OutOfMemory,
                error.StreamTooLong,
                => {
                    var other_report = try Report.initWithPath(self.gpa, "Could Not Read File", "I could not read the file ", file_abs, ".", .fatal, .build);
                    try other_report.document.addText("I did get the following error: ");
                    try other_report.addErrorMessage(@errorName(err));
                    try other_report.document.addText("Make sure the file can be read.");
                    break :blk other_report;
                },
            };
            try self.sink.emitReport("main", file_abs, report);
            try self.sink.buildOrder(&[_][]const u8{"main"}, &[_][]const u8{file_abs}, &[_]u32{0});
            self.sink.tryEmit();
            return err;
        };
        const parsed = try self.parseSource(file_abs, source_read);
        self.observeHeaderInput(provenance, file_abs, parsed.source_file_state) catch |err| {
            parsed.deinit();
            return err;
        };
        return try self.headerInfo(parsed);
    }

    /// Read the kind and dependencies from the header of `parsed`, which the
    /// returned info takes ownership of.
    ///
    /// Only syntax errors in the header stop this. Syntax errors after it are
    /// reported, along with everything later stages find, when the
    /// coordinator compiles the file.
    fn headerInfo(self: *BuildEnv, parsed: DiscoveredParse) BuildError!HeaderInfo {
        errdefer parsed.deinit();
        const file_abs = parsed.path;
        const ast = parsed.ast;

        if (ast.hasErrors() and !try parse.fileHeaderIsUsable(self.gpa, ast)) {
            // The header names no kind or dependencies to build from, so the
            // file's syntax errors are the build's only reports.
            // Use placeholder package name since we haven't determined it yet
            const pkg_name = "main";
            const module_name = file_abs;

            for (ast.tokenize_diagnostics.items) |diagnostic| {
                const report = try ast.tokenizeDiagnosticToReport(diagnostic, self.gpa, file_abs);
                try self.sink.emitReport(pkg_name, module_name, report);
            }
            for (ast.parse_diagnostics.items) |diagnostic| {
                const report = try ast.parseDiagnosticToReport(&parsed.module_env.common, diagnostic, self.gpa, file_abs);
                try self.sink.emitReport(pkg_name, module_name, report);
            }

            // Build the order so drainReports can find these reports
            try self.sink.buildOrder(&[_][]const u8{pkg_name}, &[_][]const u8{module_name}, &[_]u32{0});

            // Emit ready entries (marks them as emitted so they can be drained)
            self.sink.tryEmit();

            return error.UnsupportedHeader;
        }

        const file = ast.store.getFile();
        const header = ast.store.getHeader(file.header);

        const resolver_root = try package_resolution.scanParsedHeader(self.gpa, file_abs, ast, header);
        var info = HeaderInfo{
            .kind = .package,
            .source_file_state = parsed.source_file_state,
            .resolver_root = resolver_root,
        };
        errdefer info.deinit(self.gpa);

        switch (header) {
            .app => {
                // An app that names no platform gets the built-in Echo
                // platform, which is what a default app is.
                info.kind = if (ast.rootAppKind() == .default_platform) .default_app else .app;
            },
            .package => |p| {
                info.kind = .package;
                try self.setHeaderPublicSurface(&info, ast, p.exposes, .package);
            },
            .platform => |p| {
                info.kind = .platform;
                try self.setHeaderPublicSurface(&info, ast, p.exposes, .platform);

                // Extract provides entries (roc_ident -> linker symbol mapping)
                for (ast.store.symbolMapEntrySlice(p.provides)) |entry_idx| {
                    const entry = ast.store.getSymbolMapEntry(entry_idx);
                    const roc_ident = ast.resolve(entry.func);
                    const ffi_symbol = ast.resolve(entry.symbol);
                    try info.provides_entries.append(self.gpa, .{
                        .roc_ident = try self.gpa.dupe(u8, roc_ident),
                        .ffi_symbol = try self.gpa.dupe(u8, ffi_symbol),
                    });
                }

                for (ast.store.symbolMapEntrySlice(p.hosted)) |entry_idx| {
                    const entry = ast.store.getSymbolMapEntry(entry_idx);
                    try info.hosted_symbols.append(self.gpa, try self.gpa.dupe(u8, ast.resolve(entry.symbol)));
                }

                // Extract targets config from the platform AST
                var config_diagnostic: targets_config_mod.TargetsConfigDiagnostic = undefined;
                info.targets_config = targets_config_mod.TargetsConfig.fromAST(self.gpa, ast, &config_diagnostic) catch |err| switch (err) {
                    error.OutOfMemory => return error.OutOfMemory,
                    error.InvalidTargetConfig => {
                        const pkg_name = "main";
                        const report = try config_diagnostic.toReport(self.gpa, &parsed.module_env.common, file_abs);
                        try self.sink.emitReport(pkg_name, file_abs, report);
                        try self.sink.buildOrder(&[_][]const u8{pkg_name}, &[_][]const u8{file_abs}, &[_]u32{0});
                        self.sink.tryEmit();
                        return error.UnsupportedHeader;
                    },
                };
            },
            .module => {
                info.kind = .module;
                // Module headers don't have package dependencies, just exports/imports
                // We'll handle imports during the module build process
            },
            .hosted => {
                info.kind = .hosted;
                // Hosted headers are like modules but for platform-specific code
            },
            .type_module => {
                // Check if file has a main! function, making it a default app
                info.kind = if (ast.rootAppKind() == .default_platform) .default_app else .type_module;
            },
            .default_app => {
                info.kind = .default_app;
                // Default app headers are for REPL-style execution
            },
            .malformed => return error.UnsupportedHeader,
        }

        info.parsed = parsed;
        return info;
    }

    /// Parse `source_read`, which this takes ownership of, read from
    /// `file_abs`, exactly as the coordinator's parse task would, so that task
    /// can take the result over.
    fn parseSource(self: *BuildEnv, file_abs: []const u8, source_read: SourceRead) Allocator.Error!DiscoveredParse {
        const allocator = Coordinator.workerAllocatorFor(self.gpa, self.mode);
        errdefer allocator.free(source_read.source);
        const path = try allocator.dupe(u8, file_abs);
        errdefer allocator.free(path);
        const env = try allocator.create(ModuleEnv);
        errdefer allocator.destroy(env);
        env.* = try ModuleEnv.initWithSourceDigest(allocator, source_read.source, source_read.digest);
        errdefer env.deinit();
        try env.initCIRFields(base.module_path.getModuleName(path));
        try env.common.calcLineStarts(allocator);
        const ast = try parse.file(allocator, &env.common);
        return .{
            .path = path,
            .module_env = env,
            .ast = ast,
            .source_file_state = source_read.file_state,
        };
    }

    fn makeAbsolute(self: *BuildEnv, path: []const u8) Allocator.Error![]u8 {
        if (std.fs.path.isAbsolute(path)) return try std.fs.path.resolve(self.gpa, &.{path});
        return try std.fs.path.resolve(self.gpa, &.{ self.cwd, path });
    }

    const SourceRead = struct {
        /// The file's bytes with line endings normalized.
        source: []u8,
        /// The digest of `source`. The env parsed from this read carries it,
        /// so the coordinator's parse task and package resolution never hash
        /// the text again.
        digest: base.SourceDigest,
        file_state: ?watch_inputs.State,
    };

    /// Read a source file with the allocator the coordinator's workers use for
    /// module sources, so its parse can be handed to the coordinator. The
    /// source is digested here, once.
    fn readSourceFile(self: *BuildEnv, path: []const u8) (Allocator.Error || error{ FileNotFound, AccessDenied, StreamTooLong, IoError })!SourceRead {
        const allocator = Coordinator.workerAllocatorFor(self.gpa, self.mode);
        const data = self.filesystem.readFile(path, allocator) catch |err| switch (err) {
            error.FileNotFound => return error.FileNotFound,
            error.AccessDenied => return error.AccessDenied,
            error.StreamTooLong => return error.StreamTooLong,
            error.IoError => return error.IoError,
            error.OutOfMemory => return error.OutOfMemory,
        };
        // Normalize line endings (CRLF -> LF) for consistent cross-platform behavior.
        const digested = base.source_utils.normalizeAndDigest(allocator, data, self.track_watch_inputs) catch |err| {
            allocator.free(data);
            return err;
        };

        return .{
            .source = digested.source,
            .digest = digested.digest,
            .file_state = if (digested.file_digest) |file_digest| watch_inputs.fileState(file_digest) else null,
        };
    }

    fn currentFileWatchState(self: *BuildEnv, path: []const u8) Allocator.Error!watch_inputs.State {
        const data = self.filesystem.readFile(path, self.gpa) catch |err| switch (err) {
            error.FileNotFound => return .missing,
            error.AccessDenied, error.StreamTooLong, error.IoError => return .unreadable,
            error.OutOfMemory => return error.OutOfMemory,
        };
        defer self.gpa.free(data);

        return watch_inputs.fileState(base.SourceDigest.of(data));
    }

    /// Cross-platform environment variable lookup.
    /// Uses the filesystem vtable which works on both POSIX, Windows, and wasm
    /// (unlike std.posix.getenv which only works on POSIX systems).
    fn logicalModuleToPath(self: *BuildEnv, root_dir: []const u8, logical_name: []const u8) (Allocator.Error || error{PathOutsideWorkspace})![]const u8 {
        // `std.fs.path.join` of `root_dir` and the logical name's non-empty
        // segments, then the extension, built in one buffer. Every segment
        // adds at most its length plus one separator, so the capacity holds
        // the whole path.
        var with_ext = std.ArrayList(u8).empty;
        defer with_ext.deinit(self.gpa);
        try with_ext.ensureTotalCapacityPrecise(self.gpa, root_dir.len + logical_name.len + 1 + ".roc".len);
        with_ext.appendSliceAssumeCapacity(root_dir);
        var parts = std.mem.splitScalar(u8, logical_name, '/');
        while (parts.next()) |part| {
            if (part.len == 0) continue;
            if (with_ext.items.len == 0) {
                with_ext.appendSliceAssumeCapacity(part);
                continue;
            }
            const prev_sep = std.fs.path.isSep(with_ext.items[with_ext.items.len - 1]);
            const this_sep = std.fs.path.isSep(part[0]);
            if (!prev_sep and !this_sep) with_ext.appendAssumeCapacity(std.fs.path.sep);
            with_ext.appendSliceAssumeCapacity(if (prev_sep and this_sep) part[1..] else part);
        }
        with_ext.appendSliceAssumeCapacity(".roc");

        // Canonicalize and sandbox
        const canon = try std.fs.path.resolve(self.gpa, &.{with_ext.items});
        // Enforce sandbox for dotted resolution: must be within the current package root (first workspace root).
        // If multiple roots are registered, we still require the resolved path to match at least one.
        if (!PathUtils.isWithinRoot(canon, self.workspace_roots.items)) {
            self.gpa.free(canon);
            return error.PathOutsideWorkspace;
        }
        return canon;
    }

    fn ensurePackage(
        self: *BuildEnv,
        name: []const u8,
        kind: PackageKind,
        root_file_abs: []const u8,
        root_file_state: ?watch_inputs.State,
        url: ?package_source.UrlSourceView,
    ) (Allocator.Error || error{PathOutsideWorkspace})!void {
        if (self.packages.getPtr(name)) |pkg| {
            if (pkg.url == null) {
                if (url) |url_view| {
                    pkg.url = try package_source.UrlSource.init(self.gpa, url_view);
                }
            }
            return;
        }

        const dir_raw = std.fs.path.dirname(root_file_abs) orelse ".";
        const dir = try std.fs.path.resolve(self.gpa, &.{dir_raw});
        const name_owned = try self.gpa.dupe(u8, name);
        const key_owned = try self.gpa.dupe(u8, name);
        const file_owned = try std.fs.path.resolve(self.gpa, &.{root_file_abs});
        var package_inserted = false;
        errdefer if (!package_inserted) {
            self.gpa.free(dir);
            self.gpa.free(name_owned);
            self.gpa.free(key_owned);
            self.gpa.free(file_owned);
        };
        // Package roots must be inside one of the explicitly discovered workspace roots.
        if (!PathUtils.isWithinRoot(file_owned, self.workspace_roots.items)) {
            return error.PathOutsideWorkspace;
        }

        var package_url = if (url) |url_view| try package_source.UrlSource.init(self.gpa, url_view) else null;
        errdefer if (package_url) |*url_source| url_source.deinit(self.gpa);

        try self.packages.put(self.gpa, key_owned, .{
            .name = name_owned,
            .kind = kind,
            .root_file = file_owned,
            .root_file_state = root_file_state,
            .root_dir = dir,
            .url = package_url,
        });
        package_inserted = true;
        package_url = null;
    }

    fn putPackageShorthand(self: *BuildEnv, pack: *Package, alias: []const u8, target_name: []const u8, root_file: []const u8) Allocator.Error![]const u8 {
        const key = try self.gpa.dupe(u8, alias);
        errdefer self.gpa.free(key);

        const name = try self.gpa.dupe(u8, target_name);
        errdefer self.gpa.free(name);

        const root_file_owned = try self.gpa.dupe(u8, root_file);
        errdefer self.gpa.free(root_file_owned);

        if (pack.shorthands.fetchRemove(key)) |old_entry| {
            freeConstSlice(self.gpa, old_entry.key);
            freeConstSlice(self.gpa, old_entry.value.name);
            freeConstSlice(self.gpa, old_entry.value.root_file);
        }
        try pack.shorthands.put(self.gpa, key, .{
            .name = name,
            .root_file = root_file_owned,
        });

        return name;
    }

    /// Run global package version resolution from the discovered root, then
    /// materialize the resolved graph: create a BuildEnv package per resolved
    /// package (named by its unique identity - full URL or absolute path),
    /// wire every package's shorthand aliases to the packages its specs
    /// resolved to, and transfer platform metadata.
    /// Without a cache directory, resolution still works for graphs with
    /// no URL dependencies; URL specs report a download failure.
    fn ensurePackageCacheDir(self: *BuildEnv) Allocator.Error!void {
        if (self.package_cache_dir == null) {
            self.package_cache_dir = packagesCacheDir(self.filesystem, self.gpa) catch |err| switch (err) {
                error.OutOfMemory => return error.OutOfMemory,
                error.NoCacheDir, error.RelativeXdgCacheHome => null,
            };
        }
    }

    fn observeResolutionInput(ctx: *anyopaque, path: []const u8, state: watch_inputs.State) Allocator.Error!void {
        const self: *BuildEnv = @ptrCast(@alignCast(ctx));
        const owned = try self.gpa.dupe(u8, path);
        errdefer self.gpa.free(owned);
        try self.resolution_inputs.append(self.gpa, .{ .path = owned, .state = state });
    }

    fn resolutionFetcher(self: *BuildEnv) package_resolution.CtxFetcher {
        return .{
            .fs = self.filesystem,
            .gpa = self.gpa,
            .cache_packages_dir = self.package_cache_dir,
            .compiler_owned_source_dir = self.compiler_owned_source_dir,
            .input_observer = if (self.track_watch_inputs) .{ .ctx = self, .observe = observeResolutionInput } else null,
        };
    }

    fn emitResolutionFailure(self: *BuildEnv, resolver: *package_resolution.Resolver) Allocator.Error!void {
        for (resolver.diagnostics.items) |*diagnostic| {
            if (diagnostic.takeLocated()) |located| {
                var report = located;
                errdefer report.deinit();
                try self.sink.emitReport("workspace", "root", report);
            } else {
                try self.emitWorkspaceReport(diagnostic.title, diagnostic.message);
            }
        }
        // The build aborts here, so nothing else will order the reports above.
        try self.makeWorkspaceReportsDrainable();
    }

    fn resolveAndMaterialize(
        self: *BuildEnv,
        root_pkg_name: []const u8,
        scanned_root: package_resolution.FetchedPackage,
    ) BuildError!void {
        try self.ensurePackageCacheDir();
        var ctx_fetcher = self.resolutionFetcher();
        var resolver = package_resolution.Resolver.init(self.gpa, ctx_fetcher.fetcher(), self.resolution_config);
        defer resolver.deinit();
        if (self.root_url) |*root_url| resolver.setRootUrl(root_url.url);

        var resolved = resolver.resolveScannedRoot(scanned_root) catch |err| switch (err) {
            error.OutOfMemory => return error.OutOfMemory,
            error.ResolutionFailed => {
                try self.emitResolutionFailure(&resolver);
                return error.InvalidDependency;
            },
        };
        defer resolved.deinit();

        if (self.after_resolution) |hook| try hook.call(hook.ctx);
        try self.materializeResolved(root_pkg_name, &resolved);
    }

    fn resolvedInputState(self: *BuildEnv, path: []const u8) watch_inputs.State {
        for (self.resolution_inputs.items) |input| {
            if (std.mem.eql(u8, input.path, path)) return input.state;
        }
        base.invariant("build env invariant violated: resolved local header has no consumed input state: {s}", .{path});
    }

    fn materializeResolved(self: *BuildEnv, root_pkg_name: []const u8, resolved: *const package_resolution.Resolved) BuildError!void {
        const resolved_packages = resolved.packages;

        // Workspace roots must include every resolved package directory
        // before the sandbox checks in ensurePackage run.
        for (resolved_packages[1..]) |package| {
            try self.addWorkspaceRoot(package.root_dir);
        }

        var package_keys = try package_identity.buildPackageKeys(self.gpa, self.filesystem, resolved, .{
            .synthetic_root = self.synthetic_root_identity,
            .synthetic_platform = self.synthetic_root_platform_identity,
        });
        defer package_keys.deinit();
        if (!std.mem.eql(u8, package_keys.identity(package_resolution.Resolved.root_index), root_pkg_name)) {
            return error.Internal;
        }

        for (resolved_packages[1..], 1..) |package, i| {
            const kind: PackageKind = switch (package.kind) {
                .app => .app,
                .package => .package,
                .platform => .platform,
                .module => .module,
            };
            const url_view: ?package_source.UrlSourceView = if (package.url) |url| .{
                .url = url.url,
                .url_id = url.url_id,
                .hash = url.hash,
            } else null;
            const root_file_state: ?watch_inputs.State = if (self.track_watch_inputs)
                if (url_view == null)
                    self.resolvedInputState(package.root_file)
                else
                    // Resolution records the root digest of every URL package.
                    .{ .hash = package.root_source_hash.? }
            else
                null;
            try self.ensurePackage(package_keys.identity(i), kind, package.root_file, root_file_state, url_view);
        }

        self.selected_platform_package_name = if (resolved.selected_platform_index) |index| blk: {
            const entry = self.packages.getEntry(package_keys.identity(index)) orelse return error.Internal;
            break :blk entry.key_ptr.*;
        } else null;

        // Wire every package's shorthand aliases.
        for (resolved_packages, 0..) |package, i| {
            for (package.deps) |dep| {
                const pack = self.packages.getPtr(package_keys.identity(i)) orelse return error.Internal;
                _ = try self.putPackageShorthand(pack, dep.alias, package_keys.identity(dep.target), resolved_packages[dep.target].root_file);
            }
        }

        // Transfer each dependency package's public-name-to-source-target map.
        // Resolution recorded every package's; platform headers additionally
        // provide target metadata and expose modules directly to their root
        // application, so each platform is parsed here.
        for (resolved_packages, 0..) |package, i| {
            if (i == package_resolution.Resolved.root_index) continue;
            switch (package.kind) {
                .package => {
                    const child_pkg = self.packages.getPtr(package_keys.identity(i)) orelse base.invariant("every resolved package was registered above", .{});
                    const exposes = package.exposes orelse base.invariant("resolution records the exposes of every package dependency", .{});
                    try self.setPackagePublicModules(child_pkg, exposes);
                    continue;
                },
                .platform => {},
                .app, .module => continue,
            }

            var child_info = try self.parseHeaderDeps(package.root_file, if (package.url == null) .local else .url);
            defer child_info.deinit(self.gpa);
            if (resolved.selected_platform_index == @as(u32, @intCast(i))) {
                replaceDiscoveredParse(&self.discovered_platform_parse, takeDiscoveredParse(&child_info.parsed));
            }

            if (self.packages.getPtr(package_keys.identity(i))) |child_pkg| {
                if (package.kind == .platform and child_pkg.provides_entries.items.len == 0) {
                    child_pkg.provides_entries = child_info.provides_entries;
                    child_info.provides_entries = .empty; // Prevent double-free in deinit
                    child_pkg.hosted_symbols = child_info.hosted_symbols;
                    child_info.hosted_symbols = .empty; // Prevent double-free in deinit
                }
                if (package.kind == .platform and child_pkg.targets_config == null) {
                    child_pkg.targets_config = child_info.targets_config;
                    child_info.targets_config = null; // Prevent double-free in deinit
                }
            }

            if (package.kind == .platform) {
                // Find the root's platform alias for this package (if any).
                for (resolved_packages[package_resolution.Resolved.root_index].deps) |root_dep| {
                    if (!root_dep.is_platform) continue;
                    if (root_dep.target != i) continue;
                    try self.registerPlatformExposes(root_pkg_name, root_dep.alias, package.root_dir, &child_info);
                }
            }

            if (self.packages.getPtr(package_keys.identity(i))) |child_pkg| {
                self.moveHeaderPublicSurfaceToPackage(child_pkg, &child_info);
            }
        }

        // Record notes for packages whose declared dependency versions were
        // bumped by solving, so errors inside them can explain the bump.
        const bump_notes = try package_resolution.versionBumpNotes(resolved, package_keys.identities, self.gpa);
        defer self.gpa.free(bump_notes);
        for (bump_notes) |note| {
            const gop = try self.version_notes.getOrPut(self.gpa, note.package_identity);
            if (gop.found_existing) {
                // One note per package is enough; keep the first.
                self.gpa.free(@constCast(note.package_identity));
                self.gpa.free(@constCast(note.message));
            } else {
                gop.value_ptr.* = note.message;
            }
        }
    }

    /// Register a platform's exposed modules (e.g. Stdout, Stderr) as
    /// importable modules on the root app. This is necessary for URL
    /// platforms, whose directories live in the cache.
    fn registerPlatformExposes(
        self: *BuildEnv,
        root_pkg_name: []const u8,
        _: []const u8,
        platform_dir: []const u8,
        child_info: *const HeaderInfo,
    ) BuildError!void {
        for (child_info.public_surface.modules.items) |public_module| {
            const module_name = public_module.name;
            const module_path = try self.logicalModuleToPath(platform_dir, public_module.target);
            defer self.gpa.free(module_path);

            // Register this module as a package
            // Only allocate if package doesn't exist (ensurePackage makes its own copy)
            if (!self.packages.contains(module_name)) {
                const root_file_state: ?watch_inputs.State = if (self.track_watch_inputs)
                    try self.currentFileWatchState(module_path)
                else
                    null;
                try self.ensurePackage(module_name, .module, module_path, root_file_state, null);
            }

            const pack = self.packages.getPtr(root_pkg_name) orelse return error.Internal;

            // Also add to app's shorthands so imports resolve correctly
            _ = try self.putPackageShorthand(pack, module_name, module_name, module_path);
        }
    }

    /// Move Coordinator reports into the deterministic output sink while
    /// leaving all semantic ownership in the Coordinator.
    fn emitCoordinatorReports(self: *BuildEnv) Allocator.Error!void {
        const coord = self.coordinator orelse return;
        var pkg_it = coord.packages.iterator();
        while (pkg_it.next()) |entry| {
            const pkg = entry.value_ptr.*;
            for (pkg.modules.items) |*mod| {
                for (mod.reports.items) |report| {
                    try self.sink.emitReport(pkg.name, mod.name, report);
                }
                mod.reports.clearRetainingCapacity();
            }
        }
    }

    /// Move accumulated Coordinator reports into the ordered sink so callers
    /// can still drain and render them after a hard compilation error.
    /// Emission problems are ignored here - the original error propagates.
    fn emitAccumulatedReportsForError(self: *BuildEnv) void {
        self.emitCoordinatorReports() catch return;
        self.emitDeterministic() catch return;
    }

    fn emitWorkspaceReport(self: *BuildEnv, title: []const u8, msg: []const u8) Allocator.Error!void {
        const rep = try Report.init(self.gpa, title, msg, .runtime_error, .build);
        // Route through OrderedSink with a stable fully-qualified identity so it participates in ordering.
        // We use "workspace:root" as the fq module identity.
        try self.sink.emitReport("workspace", "root", rep);
    }

    /// Order the reports of a build that stops before compiling, so they can
    /// be drained. The root's syntax errors, which its parse task would have
    /// reported, come first, ahead of what stopped the build.
    fn makeWorkspaceReportsDrainable(self: *BuildEnv) Allocator.Error!void {
        if (self.discovered_root_parse) |*parsed| {
            if (parsed.ast.hasErrors()) {
                if (!self.discovered_root_syntax_reported) {
                    try self.emitSyntaxReports("main", parsed);
                    self.discovered_root_syntax_reported = true;
                }
                try self.sink.buildOrder(&[_][]const u8{ "main", "workspace" }, &[_][]const u8{ parsed.path, "root" }, &[_]u32{ 0, 0 });
                self.sink.tryEmit();
                return;
            }
        }
        try self.sink.buildOrder(&[_][]const u8{"workspace"}, &[_][]const u8{"root"}, &[_]u32{0});
        self.sink.tryEmit();
    }

    /// Report the syntax errors of a file dependency discovery parsed, filed
    /// under `pkg_name` and the file's own path.
    fn emitSyntaxReports(self: *BuildEnv, pkg_name: []const u8, parsed: *const DiscoveredParse) Allocator.Error!void {
        const ast = parsed.ast;
        for (ast.tokenize_diagnostics.items) |diagnostic| {
            const report = try ast.tokenizeDiagnosticToReport(diagnostic, self.gpa, parsed.path);
            try self.sink.emitReport(pkg_name, parsed.path, report);
        }
        for (ast.parse_diagnostics.items) |diagnostic| {
            const report = try ast.parseDiagnosticToReport(&parsed.module_env.common, diagnostic, self.gpa, parsed.path);
            try self.sink.emitReport(pkg_name, parsed.path, report);
        }
    }

    /// Emit the same "Absolute Platform Path" report the CLI run path produces
    /// (see `validatePlatformSpec` in `src/cli/main.zig`), so `check` and `build`
    /// reject absolute platform specs with an identical diagnostic.
    fn emitAbsolutePlatformPathReport(self: *BuildEnv, platform_spec: []const u8) Allocator.Error!void {
        var report = try Report.init(
            self.gpa,
            "Absolute Platform Path",
            "Absolute paths are not allowed for platform specifications.",
            .runtime_error,
            .source,
        );
        errdefer report.deinit();
        try report.document.addText("    ");
        try report.document.addAnnotated(platform_spec, .inline_code);
        try report.document.addLineBreaks(2);
        try report.document.addText("Tip: Use a relative path like ");
        try report.document.addAnnotated("../path/to/platform", .emphasized);
        try report.document.addText(" or a URL.");
        try self.sink.emitReport("workspace", "root", report);
    }

    fn validateDiscoveredPlatformTargetFiles(
        self: *BuildEnv,
        platform_source_path: []const u8,
        platform_dir: []const u8,
        maybe_targets_config: ?targets_config_mod.TargetsConfig,
    ) BuildError!void {
        const targets_config = maybe_targets_config orelse return;
        const validation = try targets_config.validateDeclaredTargetFilesExist(self.gpa, self.filesystem, platform_dir, self.target);
        defer validation.deinit(self.gpa);

        if (!validation.hasErrors()) return;

        for (validation.issues) |issue| {
            switch (issue) {
                .missing_inputs_directory => |info| try self.emitMissingTargetInputsDirectoryReport(platform_source_path, info),
                .missing_target_file => |info| try self.emitMissingTargetFileReport(platform_source_path, info),
            }
        }

        try self.makeWorkspaceReportsDrainable();
        if (validation.hasMissingInputsDirectory()) {
            return error.MissingFilesDirectory;
        }
        return error.MissingTargetFile;
    }

    /// Report every file the selected platform's isolated-effects link
    /// `spec` declares that does not exist.
    pub fn validateIsolatedTargetFiles(self: *BuildEnv, spec: targets_config_mod.TargetLinkSpec) BuildError!void {
        const name = self.selected_platform_package_name orelse return;
        const platform = self.packages.get(name) orelse return;
        const targets_config = platform.targets_config orelse return;
        const validation = try targets_config.validateLinkSpecFilesExist(self.gpa, self.filesystem, platform.root_dir, spec);
        defer validation.deinit(self.gpa);
        if (!validation.hasErrors()) return;

        for (validation.issues) |issue| {
            switch (issue) {
                .missing_inputs_directory => |info| try self.emitMissingTargetInputsDirectoryReport(platform.root_file, info),
                .missing_target_file => |info| try self.emitMissingTargetFileReport(platform.root_file, info),
            }
        }
        try self.makeWorkspaceReportsDrainable();
        if (validation.hasMissingInputsDirectory()) return error.MissingFilesDirectory;
        return error.MissingTargetFile;
    }

    pub fn validateDiscoveredPlatformTargetFilesForCurrentTarget(self: *BuildEnv) BuildError!void {
        var pkg_it = self.packages.iterator();
        while (pkg_it.next()) |entry| {
            const pkg = entry.value_ptr;
            if (pkg.kind != .platform) continue;
            try self.validateDiscoveredPlatformTargetFiles(pkg.root_file, pkg.root_dir, pkg.targets_config);
        }
    }

    fn emitMissingTargetInputsDirectoryReport(
        self: *BuildEnv,
        platform_source_path: []const u8,
        info: anytype,
    ) Allocator.Error!void {
        const headline = try std.fmt.allocPrint(
            self.gpa,
            "The platform targets configuration uses inputs directory `{s}`, but that directory does not exist.",
            .{info.inputs_dir},
        );
        defer self.gpa.free(headline);

        var report = try Report.init(self.gpa, "Missing Files Directory", headline, .runtime_error, .build);
        try report.document.addText("Platform: ");
        try report.document.addAnnotated(platform_source_path, .path);
        try report.document.addLineBreak();
        try report.document.addText("Expected directory: ");
        try report.document.addAnnotated(info.expected_path, .path);
        try report.document.addLineBreaks(2);
        try report.document.addText("Create this directory or update the platform `targets` section. Builds cannot proceed until declared target inputs exist.");

        try self.sink.emitReport("workspace", "root", report);
    }

    fn emitMissingTargetFileReport(
        self: *BuildEnv,
        platform_source_path: []const u8,
        info: anytype,
    ) Allocator.Error!void {
        const headline = try std.fmt.allocPrint(
            self.gpa,
            "The platform targets configuration declares `{s}` for {s}, but that file does not exist.",
            .{ info.file_path, @tagName(info.target) },
        );
        defer self.gpa.free(headline);

        var report = try Report.init(self.gpa, "Missing Target File", headline, .runtime_error, .build);
        try report.document.addText("Platform: ");
        try report.document.addAnnotated(platform_source_path, .path);
        try report.document.addLineBreak();
        try report.document.addText("Target output: ");
        try report.document.addAnnotated(@tagName(info.output), .emphasized);
        try report.document.addLineBreak();
        try report.document.addText("Expected file: ");
        try report.document.addAnnotated(info.expected_full_path, .path);
        try report.document.addLineBreaks(2);
        try report.document.addText("The selected target's platform entry lists this file. Add the file or remove it from that target config before building.");

        try self.sink.emitReport("workspace", "root", report);
    }

    /// Resolve the platform's target configuration fields that name
    /// top-level values. A field that does not resolve to a usable constant is
    /// reported and stops the build: linking without it would silently drop
    /// what the platform asked for.
    fn resolvePlatformTargetConfigConstants(self: *BuildEnv) (Allocator.Error || error{InvalidTargetConfiguration})!void {
        const semantic = self.getPlatformSemanticData() orelse return;
        const checked_module = semantic.checked_artifact orelse return;

        var pkg_it = self.packages.iterator();
        while (pkg_it.next()) |entry| {
            if (entry.value_ptr.kind != .platform) continue;
            const targets_config = entry.value_ptr.targets_config orelse continue;
            var diagnostic: targets_config_mod.TargetConfigResolveDiagnostic = undefined;
            targets_config.resolveCheckedConstants(self.gpa, checked_module, &diagnostic) catch |err| switch (err) {
                error.TargetConfigInvalid => {
                    try self.emitTargetConfigResolveError(diagnostic);
                    try self.makeWorkspaceReportsDrainable();
                    return error.InvalidTargetConfiguration;
                },
            };
        }
    }

    fn emitTargetConfigResolveError(
        self: *BuildEnv,
        diagnostic: targets_config_mod.TargetConfigResolveDiagnostic,
    ) Allocator.Error!void {
        const msg = try std.fmt.allocPrint(
            self.gpa,
            "The target configuration field `{s}` for {s}.{s} uses identifier `{s}`, but it {s}.",
            .{
                diagnostic.field_name,
                @tagName(diagnostic.target),
                @tagName(diagnostic.output),
                diagnostic.ident_name,
                diagnostic.reason.message(),
            },
        );
        defer self.gpa.free(msg);
        try self.emitWorkspaceReport("Invalid Target Configuration", msg);
    }

    // Compute global deterministic emission of accumulated reports:
    // sort by (min dependency depth from root app, then package and module names).
    fn emitDeterministic(self: *BuildEnv) Allocator.Error!void {
        // Build arrays of package names, module names, and depths
        var pkg_names = std.ArrayList([]const u8).empty;
        defer pkg_names.deinit(self.gpa);
        var module_names = std.ArrayList([]const u8).empty;
        defer module_names.deinit(self.gpa);
        var depths = std.ArrayList(u32).empty;
        defer depths.deinit(self.gpa);

        const coord = self.coordinator orelse return;
        var pkg_it = coord.packages.iterator();
        while (pkg_it.next()) |entry| {
            const pkg = entry.value_ptr.*;
            for (pkg.modules.items) |*mod| {
                try pkg_names.append(self.gpa, pkg.name);
                try module_names.append(self.gpa, mod.name);
                try depths.append(self.gpa, mod.depth);
            }
        }

        // Build the deterministic order
        try self.sink.buildOrder(pkg_names.items, module_names.items, depths.items);

        // Now that order is built, mark ready reports as emitted so they can be drained
        self.sink.lock.lockUncancelable(self.filesystem.std_io);
        defer self.sink.lock.unlock(self.filesystem.std_io);
        // Mark entries without reports as emitted BEFORE calling tryEmitLocked
        // so they don't block other entries from being emitted.
        for (self.sink.entries.items) |*e| {
            if (e.reports.items.len == 0) {
                e.ready = true;
                e.emitted = true;
            }
        }
        self.sink.tryEmitLocked();
    }

    fn moduleToPath(self: *BuildEnv, pkg_name: []const u8, module_name: []const u8) (Allocator.Error || error{ InvalidPackageName, PathOutsideWorkspace })![]const u8 {
        if (self.packages.get(pkg_name)) |pkg| {
            return try self.logicalModuleToPath(pkg.root_dir, module_name);
        }
        return error.InvalidPackageName;
    }

    fn syntheticRootDisplayPath(self: *BuildEnv, path: []const u8) ?[]const u8 {
        const original_path = self.synthetic_root_original_path orelse return null;
        const root_path = self.discovered_root_abs orelse return null;
        if (!std.mem.eql(u8, path, root_path)) return null;
        return original_path;
    }

    fn remapSyntheticRootSourceRegion(
        self: *BuildEnv,
        document: *reporting.Document,
        region: *reporting.SourceCodeDisplayRegion,
        original_line_starts: []const u32,
    ) Allocator.Error!void {
        const original_path = self.synthetic_root_original_path orelse return;
        const original_source = self.synthetic_root_original_source orelse return;
        const filename = region.filename orelse return;
        if (self.syntheticRootDisplayPath(filename) == null) return;

        const header_lines = self.synthetic_root_header_lines;
        if (region.start_line <= header_lines or region.end_line <= header_lines) return;

        const original_start_line = region.start_line - header_lines;
        const original_end_line = region.end_line - header_lines;
        // A region past the last line of the user's source points at wiring
        // the staging appended, which is not the user's code; that region
        // keeps its own text and only its file name maps back.
        if (original_line_starts.len == 0 or original_end_line > original_line_starts.len) {
            region.filename = try document.ownString(original_path);
            return;
        }

        const region_info = base.RegionInfo{
            .start_line_idx = original_start_line - 1,
            .start_col_idx = region.start_column - 1,
            .end_line_idx = original_end_line - 1,
            .end_col_idx = region.end_column - 1,
        };

        const line_text = try document.ownString(region_info.calculateLineText(original_source, original_line_starts));
        const owned_filename = try document.ownString(original_path);

        region.line_text = line_text;
        region.filename = owned_filename;
        region.start_line = original_start_line;
        region.end_line = original_end_line;
    }

    fn remapSyntheticRootDocumentElement(
        self: *BuildEnv,
        document: *reporting.Document,
        element: *reporting.DocumentElement,
        original_line_starts: []const u32,
    ) Allocator.Error!void {
        switch (element.*) {
            .source_code_region => |*region| try self.remapSyntheticRootSourceRegion(document, region, original_line_starts),
            .source_code_with_underlines => |*underlines| {
                const old_start_line = underlines.display_region.start_line;
                try self.remapSyntheticRootSourceRegion(document, &underlines.display_region, original_line_starts);
                const header_lines = self.synthetic_root_header_lines;
                if (header_lines == 0 or old_start_line <= header_lines) return;
                for (underlines.underline_regions) |*underline| {
                    if (underline.start_line > header_lines) {
                        underline.start_line -= header_lines;
                    }
                    if (underline.end_line > header_lines) {
                        underline.end_line -= header_lines;
                    }
                }
            },
            .source_location => |*location| {
                const original_path = self.synthetic_root_original_path orelse return;
                const filename = location.filename orelse return;
                if (self.syntheticRootDisplayPath(filename) == null) return;

                const header_lines = self.synthetic_root_header_lines;
                if (header_lines > 0 and location.line <= header_lines) return;

                location.filename = try document.ownString(original_path);
                if (location.line > header_lines) location.line -= header_lines;
            },
            .text,
            .annotated,
            .line_break,
            .indent,
            .space,
            .horizontal_rule,
            .annotation_start,
            .annotation_end,
            .raw,
            .reflowing_text,
            .link,
            .vertical_stack,
            .horizontal_concat,
            .source_code_multi_region,
            => {},
        }
    }

    /// Point `report` at the synthetic root's original source, whose lines
    /// start at `original_line_starts`.
    fn remapSyntheticRootReport(self: *BuildEnv, report: *Report, original_line_starts: []const u32) Allocator.Error!void {
        if (report.file) |file| {
            if (self.syntheticRootDisplayPath(file)) |original_path| try report.setFile(original_path);
        }

        for (report.document.elements.items) |*element| {
            try self.remapSyntheticRootDocumentElement(&report.document, element, original_line_starts);
        }
    }

    pub const DrainedModuleReports = struct {
        abs_path: []const u8,
        reports: []Report,
    };

    pub fn drainReports(self: *BuildEnv) Allocator.Error![]DrainedModuleReports {
        const drained = try self.sink.drainEmitted(self.gpa);
        defer self.gpa.free(drained);

        var noted_pkgs = std.StringHashMapUnmanaged(void){};
        defer noted_pkgs.deinit(self.gpa);

        // The lines of a synthetic root's original source, which every report
        // is remapped to.
        var original_line_starts = if (self.synthetic_root_original_path != null and drained.len != 0)
            if (self.synthetic_root_original_source) |source| try base.RegionInfo.findLineStarts(self.gpa, source) else null
        else
            null;
        defer if (original_line_starts) |*line_starts| line_starts.deinit(self.gpa);

        var out = try self.gpa.alloc(DrainedModuleReports, drained.len);
        var i: usize = 0;
        while (i < drained.len) : (i += 1) {
            var path = self.moduleToPath(drained[i].pkg_name, drained[i].module_name) catch |err| switch (err) {
                error.OutOfMemory => return error.OutOfMemory,
                error.InvalidPackageName, error.PathOutsideWorkspace => try self.gpa.dupe(u8, ""),
            };

            if (self.syntheticRootDisplayPath(path)) |display_path| {
                self.gpa.free(path);
                path = try self.gpa.dupe(u8, display_path);
            }

            // When a package that was compiled against a bumped dependency
            // version has errors, attach its version note to the first error
            // (once per package) so the reader knows the bump may be the cause.
            if (self.version_notes.get(drained[i].pkg_name)) |note| {
                if (!noted_pkgs.contains(drained[i].pkg_name)) {
                    for (drained[i].reports) |*report| {
                        if (!report.severity.isError()) continue;
                        try noted_pkgs.put(self.gpa, drained[i].pkg_name, {});
                        const owned = try report.addOwnedString(note);
                        try report.addNote(owned);
                        break;
                    }
                }
            }

            if (original_line_starts) |line_starts| {
                for (drained[i].reports) |*report| try self.remapSyntheticRootReport(report, line_starts.items());
            }

            out[i] = .{
                .abs_path = path,
                .reports = drained[i].reports,
            };
        }
        return out;
    }

    /// Free memory allocated by drainReports.
    /// This frees the abs_path strings, deinits each report, frees the reports slices, and frees the outer slice.
    /// Safe to call with empty slices from catch handlers.
    pub fn freeDrainedReports(self: *BuildEnv, drained: []const DrainedModuleReports) void {
        // Skip if this is an empty slice (could be compile-time constant from catch handler)
        if (drained.len == 0) return;
        for (drained) |mod| {
            self.gpa.free(mod.abs_path);
            // Deinit each report and free the reports slice
            for (mod.reports) |*report| {
                @constCast(report).deinit();
            }
            self.gpa.free(mod.reports);
        }
        // Cast to non-const for freeing (safe since we allocated this ourselves)
        self.gpa.free(@constCast(drained));
    }

    /// Free memory from drainReports when reports ownership is transferred elsewhere.
    /// Only frees abs_path strings and outer slice, NOT the reports (caller now owns them).
    pub fn freeDrainedReportsPathsOnly(self: *BuildEnv, drained: []const DrainedModuleReports) void {
        if (drained.len == 0) return;
        for (drained) |mod| {
            self.gpa.free(mod.abs_path);
        }
        self.gpa.free(@constCast(drained));
    }

    /// Get accumulated timing information from the active coordinator.
    pub fn getTimingInfo(self: *BuildEnv) ModuleTimingInfo {
        const coord = self.coordinator orelse return .{};
        return coord.getTimingInfo();
    }

    /// Build statistics collected during compilation
    pub const BuildStats = struct {
        /// Total modules processed (cached + compiled)
        modules_total: u32 = 0,
        /// Modules loaded from cache
        cache_hits: u32 = 0,
        /// Modules that needed compilation (cache misses)
        cache_misses: u32 = 0,

        /// Modules whose canonicalization output was loaded from the
        /// canonicalized-module cache instead of being parsed and canonicalized.
        canonicalized_cache_hits: u32 = 0,
        /// Modules this build parsed and canonicalized.
        canonicalized_cache_misses: u32 = 0,
        /// Canonicalized-module cache entries this build wrote.
        canonicalized_cache_stores: u32 = 0,

        /// Objects of a `.boxy` build restored from the per-module Boxy
        /// object cache, and lowered and compiled by this build.
        boxy_objects_restored: u32 = 0,
        boxy_objects_built: u32 = 0,
        /// Wasm units (a wasm link's own units, beside the native objects
        /// compile-time evaluation runs) restored and built by this build.
        wasm_units_restored: u32 = 0,
        wasm_units_built: u32 = 0,

        /// Number of modules that were compiled (not cached)
        modules_compiled: u32 = 0,
        /// Producer interface constructions, with no inference hidden in hashing.
        checking_interfaces_built: u32 = 0,
        /// Module compile time tracking (for non-cached modules)
        /// Time is for full module compilation: parse -> canonicalize -> type-check
        module_time_min_ns: u64 = std.math.maxInt(u64),
        module_time_max_ns: u64 = 0,
        module_time_sum_ns: u64 = 0,
    };

    /// Get build statistics from the coordinator
    pub fn getBuildStats(self: *BuildEnv) BuildStats {
        var stats: BuildStats = if (self.coordinator) |coord| coord.getBuildStats() else .{};
        stats.boxy_objects_restored = self.boxy_objects_restored;
        stats.boxy_objects_built = self.boxy_objects_built;
        stats.wasm_units_restored = self.wasm_units_restored;
        stats.wasm_units_built = self.wasm_units_built;
        return stats;
    }

    /// `artifact`'s object with the cache key `key`, when this compilation's
    /// compile-time evaluation built or restored it: its bytes, its hosted
    /// symbols, and whether it was restored.
    pub fn boxyObjectWithKey(self: *BuildEnv, artifact: *const check.CheckedArtifact.CheckedModuleArtifact, key: @import("boxy_object_cache.zig").Key) ?BoxyKnownObject {
        const coordinator = self.coordinator orelse return null;
        const objects = &(coordinator.boxy_objects orelse return null);
        const known = objects.objectWithKey(artifact, key) orelse return null;
        return .{ .pieces = objects.piecesOf(artifact), .image = objects.imageOf(artifact), .hosted_symbols = known.object.?.hosted_symbols, .restored = known.restored };
    }

    /// Record in `digests` the exports of `artifact`'s object, which this
    /// compilation's compile-time evaluation built or restored.
    pub fn boxyAdoptExports(self: *BuildEnv, digests: *boxy_interface.Digests, artifact: *const check.CheckedArtifact.CheckedModuleArtifact) Allocator.Error!void {
        const coordinator = self.coordinator orelse return;
        const objects = &(coordinator.boxy_objects orelse return);
        try digests.adoptExports(&objects.digests, artifact);
    }

    /// Transfer the calling contracts of objects already prepared by CTFE
    /// before the consumer compiles its own units against those objects.
    pub fn boxyAdoptInterfaces(self: *BuildEnv, interfaces: *eval.CompileTimeFinalization.ExportInterfaces) Allocator.Error!void {
        const coordinator = self.coordinator orelse return;
        const objects = &(coordinator.boxy_objects orelse return);
        try interfaces.copyFrom(objects.interfaces);
    }

    pub const BoxyKnownObject = struct {
        /// The object's pieces, when it was recorded with them: on a host
        /// that loads pieces for compile-time evaluation, or for a link
        /// that composes them (`BoxyObjectLowering.link_reads_pieces`).
        pieces: ?*const backend.dev.UnitPieces.Pieces,
        /// The object's unit image, owned by the compilation, for a target
        /// that `boxy_unit.producesImage`.
        image: ?@import("boxy_unit.zig").Image,
        hosted_symbols: []const []const u8,
        restored: bool,
    };

    /// Count the objects a `.boxy` build restored from and filed in the
    /// per-module Boxy object cache (`BuildStats`).
    pub fn recordBoxyObjects(self: *BuildEnv, restored: u32, built: u32) void {
        self.boxy_objects_restored += restored;
        self.boxy_objects_built += built;
    }

    /// Count the wasm units a wasm build restored from and filed in the
    /// per-module Boxy object cache (`BuildStats`).
    pub fn recordWasmUnits(self: *BuildEnv, restored: u32, built: u32) void {
        self.wasm_units_restored += restored;
        self.wasm_units_built += built;
    }

    pub fn freeWatchInputStates(self: *BuildEnv, inputs: []const watch_inputs.Input) void {
        watch_inputs.deinit(self.gpa, inputs);
    }

    fn appendWatchInputState(
        self: *BuildEnv,
        inputs: *std.ArrayList(watch_inputs.Input),
        seen: *std.StringHashMapUnmanaged(void),
        path: []const u8,
        state: watch_inputs.State,
    ) Allocator.Error!void {
        if (seen.contains(path)) {
            for (inputs.items) |input| {
                if (std.mem.eql(u8, input.path, path) and std.meta.eql(input.state, state)) return;
            }
        }
        const owned = try self.gpa.dupe(u8, path);
        errdefer self.gpa.free(owned);
        try inputs.append(self.gpa, .{ .path = owned, .state = state });
        errdefer _ = inputs.pop();
        try seen.put(self.gpa, owned, {});
    }

    fn appendFileDependencyWatchInputStates(
        self: *BuildEnv,
        inputs: *std.ArrayList(watch_inputs.Input),
        seen: *std.StringHashMapUnmanaged(void),
        source_dir: []const u8,
        env: *const ModuleEnv,
    ) Allocator.Error!void {
        for (env.file_dependencies.items()) |dep| {
            const relative_path = env.fileDependencyRelativePath(dep);
            const full_path = try std.fs.path.resolve(self.gpa, &.{ source_dir, relative_path });
            defer self.gpa.free(full_path);
            const state: watch_inputs.State = switch (dep.state) {
                .present => .{ .hash = dep.content_hash },
                .missing => .missing,
                .unreadable => .unreadable,
                .pending => base.invariant("build env invariant violated: file dependency {s} is still pending after canonicalization read it", .{relative_path}),
            };
            try self.appendWatchInputState(inputs, seen, full_path, state);
        }
    }

    /// Collect exact filesystem inputs read by the current build, paired with
    /// the state consumed by compilation. Returned paths are owned by the
    /// BuildEnv allocator and must be released with `freeWatchInputStates`.
    pub fn collectWatchInputStates(self: *BuildEnv) Allocator.Error![]const watch_inputs.Input {
        if (!self.track_watch_inputs) {
            base.invariant("build env invariant violated: collectWatchInputStates called without watch input tracking enabled", .{});
        }

        var inputs = std.ArrayList(watch_inputs.Input).empty;
        errdefer {
            for (inputs.items) |input| self.gpa.free(input.path);
            inputs.deinit(self.gpa);
        }
        var seen = std.StringHashMapUnmanaged(void){};
        defer seen.deinit(self.gpa);

        for (self.resolution_inputs.items) |input| {
            try self.appendWatchInputState(&inputs, &seen, input.path, input.state);
        }

        var build_pkg_it = self.packages.iterator();
        while (build_pkg_it.next()) |entry| {
            const pkg = entry.value_ptr.*;
            if (pkg.url != null) continue;
            const state = pkg.root_file_state orelse
                base.invariant("build env invariant violated: build package {s} has root_file without root_file_state", .{entry.key_ptr.*});
            try self.appendWatchInputState(&inputs, &seen, pkg.root_file, state);
        }

        if (self.coordinator) |coord| {
            var pkg_it = coord.packages.iterator();
            while (pkg_it.next()) |entry| {
                const pkg = entry.value_ptr.*;
                if (pkg.url != null) continue;
                for (pkg.modules.items) |*mod| {
                    switch (mod.source_input_consumption) {
                        .pending => continue,
                        .consumed => {},
                    }
                    const state = mod.source_file_state orelse
                        base.invariant("build env invariant violated: coordinator module {s} has no source_file_state", .{mod.name});
                    try self.appendWatchInputState(&inputs, &seen, mod.path, state);
                    const module_env = mod.moduleEnv() orelse continue;
                    try self.appendFileDependencyWatchInputStates(&inputs, &seen, mod.canonicalSourceDir(), module_env);
                }
                for (pkg.missing_import_sources.items) |path| {
                    try self.appendWatchInputState(&inputs, &seen, path, .missing);
                }
            }
        }

        return inputs.toOwnedSlice(self.gpa);
    }

    /// Complete-command admission needs fetched sources too. Preserve repeated
    /// reads: if a source changed between discovery and checking, validation
    /// must reject publication rather than select one of the observed states.
    pub fn collectConsumedInputStates(self: *BuildEnv, allocator: Allocator) Allocator.Error![]const watch_inputs.Input {
        std.debug.assert(self.track_watch_inputs);
        var inputs = std.ArrayList(watch_inputs.Input).empty;
        errdefer {
            for (inputs.items) |input| allocator.free(input.path);
            inputs.deinit(allocator);
        }
        const Owned = struct {
            fn append(gpa: Allocator, out: *std.ArrayList(watch_inputs.Input), path: []const u8, state: watch_inputs.State) Allocator.Error!void {
                const owned = try gpa.dupe(u8, path);
                errdefer gpa.free(owned);
                try out.append(gpa, .{ .path = owned, .state = state });
            }
        };
        var packages = self.packages.valueIterator();
        while (packages.next()) |pkg| {
            try Owned.append(allocator, &inputs, pkg.root_file, pkg.root_file_state.?);
        }
        if (self.coordinator) |coord| {
            var coordinator_packages = coord.packages.valueIterator();
            while (coordinator_packages.next()) |pkg| {
                for (pkg.*.modules.items) |*mod| {
                    try Owned.append(allocator, &inputs, mod.path, mod.source_file_state.?);
                    if (mod.moduleEnv()) |env| for (env.file_dependencies.items()) |dep| {
                        const path = try std.fs.path.resolve(allocator, &.{ mod.canonicalSourceDir(), env.fileDependencyRelativePath(dep) });
                        defer allocator.free(path);
                        const state: watch_inputs.State = switch (dep.state) {
                            .present => .{ .hash = dep.content_hash },
                            .missing => .missing,
                            .unreadable => .unreadable,
                            .pending => base.invariant("completed command has a pending imported file", .{}),
                        };
                        try Owned.append(allocator, &inputs, path, state);
                    };
                }
                for (pkg.*.missing_import_sources.items) |path| try Owned.append(allocator, &inputs, path, .missing);
            }
        }
        return inputs.toOwnedSlice(allocator);
    }

    pub fn hasCompiledModules(self: *BuildEnv) bool {
        const coord = self.coordinator orelse return false;
        var pkg_it = coord.packages.iterator();
        while (pkg_it.next()) |entry| {
            if (entry.value_ptr.*.modules.items.len > 0) return true;
        }
        return false;
    }

    fn isPathInDir(path: []const u8, dir: []const u8) bool {
        if (dir.len == 0) return false;
        if (!std.mem.startsWith(u8, path, dir)) return false;
        if (path.len == dir.len) return true;
        if (std.fs.path.isSep(path[dir.len])) return true;
        return std.fs.path.isSep(dir[dir.len - 1]);
    }

    pub fn findPackageForModulePath(self: *BuildEnv, path: []const u8) ?*coordinator_mod.PackageState {
        const coord = self.coordinator orelse return null;

        // 1. Pass 1: exact module or root_file membership across all packages
        var pkg_it = coord.packages.iterator();
        while (pkg_it.next()) |entry| {
            const pkg = entry.value_ptr.*;
            for (pkg.modules.items) |*mod| {
                if (std.mem.eql(u8, mod.path, path)) return pkg;
            }
            if (pkg.root_file) |rf| {
                if (std.mem.eql(u8, rf, path)) return pkg;
            }
        }

        // 2. Pass 2: find the package with the longest matching root_dir that contains `path`
        // on a directory boundary. This deterministically selects the most specific package when
        // package root directories nest or overlap (e.g. app workspace root vs child package root).
        var best_pkg: ?*coordinator_mod.PackageState = null;
        var longest_dir_len: usize = 0;

        pkg_it = coord.packages.iterator();
        while (pkg_it.next()) |entry| {
            const pkg = entry.value_ptr.*;
            if (pkg.root_dir.len > longest_dir_len and isPathInDir(path, pkg.root_dir)) {
                best_pkg = pkg;
                longest_dir_len = pkg.root_dir.len;
            }
        }

        return best_pkg;
    }

    pub fn findModuleByQualifiedNameInPackage(
        self: *BuildEnv,
        importing_pkg_opt: ?*coordinator_mod.PackageState,
        qualified_name: []const u8,
    ) ?*coordinator_mod.ModuleState {
        const coord = self.coordinator orelse return null;
        const importing_pkg = importing_pkg_opt orelse return null;

        if (std.mem.find(u8, qualified_name, ".")) |dot_pos| {
            const pkg_alias = qualified_name[0..dot_pos];
            const mod_name = qualified_name[dot_pos + 1 ..];

            // 1. If pkg_alias is defined in the importing package's shorthands,
            // resolve it strictly in the target package. If the target package or module
            // cannot be found, return null immediately without falling through to other namespaces.
            if (importing_pkg.shorthands.get(pkg_alias)) |target_pkg_name| {
                const target_pkg = coord.packages.get(target_pkg_name) orelse return null;
                if (target_pkg.getPublicModuleTarget(mod_name)) |public_target| {
                    if (target_pkg.getModuleId(public_target.logicalModule())) |id| {
                        return target_pkg.getModule(id);
                    }
                }
                if (target_pkg.getPublicModuleId(mod_name) orelse target_pkg.getModuleId(mod_name)) |id| {
                    return target_pkg.getModule(id);
                }
                return null;
            }

            // 2. If pkg_alias is not a package shorthand, the qualifier must be part of a
            // hierarchical module defined within the importing package itself (e.g. `Foo.Bar`).
            if (importing_pkg.getModuleId(qualified_name) orelse importing_pkg.getPublicModuleId(qualified_name)) |id| {
                return importing_pkg.getModule(id);
            }

            return null;
        }

        return self.findModuleByNameInPackage(importing_pkg_opt, qualified_name);
    }

    pub fn findModuleByNameInPackage(
        _: *BuildEnv,
        importing_pkg_opt: ?*coordinator_mod.PackageState,
        module_name: []const u8,
    ) ?*coordinator_mod.ModuleState {
        const importing_pkg = importing_pkg_opt orelse return null;
        if (importing_pkg.getModuleId(module_name) orelse importing_pkg.getPublicModuleId(module_name)) |id| {
            return importing_pkg.getModule(id);
        }
        return null;
    }

    pub fn findModuleByName(self: *BuildEnv, module_name: []const u8) ?*coordinator_mod.ModuleState {
        return self.findModuleByNameInPackage(null, module_name);
    }

    /// The environment that the import named `import_name` of the module at
    /// `importer_path` was type-checked against.
    pub fn importedModuleEnv(self: *BuildEnv, importer_path: []const u8, import_name: []const u8) ?*ModuleEnv {
        const coord = self.coordinator orelse return null;
        var pkg_it = coord.packages.iterator();
        while (pkg_it.next()) |entry| {
            const pkg = entry.value_ptr.*;
            for (pkg.modules.items) |*mod| {
                if (std.mem.eql(u8, mod.path, importer_path)) return coord.importedModuleEnv(pkg, mod, import_name);
            }
        }
        return null;
    }

    /// What the module at `importer_path` imports as `import_name`.
    pub fn importedTarget(self: *BuildEnv, importer_path: []const u8, import_name: []const u8) ?can.ImportResolution.ResolvedImport.Available {
        const coord = self.coordinator orelse return null;
        var packages = coord.packages.valueIterator();
        while (packages.next()) |pkg| {
            for (pkg.*.modules.items) |*mod| {
                if (std.mem.eql(u8, mod.path, importer_path)) return coord.importedTarget(pkg.*, mod, import_name);
            }
        }
        return null;
    }

    pub fn findModuleByPath(self: *BuildEnv, path: []const u8) ?*coordinator_mod.ModuleState {
        const coord = self.coordinator orelse return null;
        var pkg_it = coord.packages.iterator();
        while (pkg_it.next()) |entry| {
            const pkg = entry.value_ptr.*;
            for (pkg.modules.items) |*mod| {
                if (std.mem.eql(u8, mod.path, path)) return mod;
            }
        }
        return null;
    }

    pub fn rootModule(self: *BuildEnv, package_name: []const u8) ?*coordinator_mod.ModuleState {
        const coord = self.coordinator orelse return null;
        const pkg = coord.packages.get(package_name) orelse return null;
        const root_id = pkg.root_module_id orelse return null;
        return pkg.getModule(root_id);
    }

    /// How the build reached the package a module belongs to. `roc test` runs
    /// the `expect`s the developer wrote and skips the ones that arrived with
    /// a dependency, so the origin has to travel alongside each module.
    pub const PackageOrigin = enum {
        /// The package the `roc test` source argument explicitly selected,
        /// including a bundle URL or installed shorthand.
        root,
        /// A dependency the root reaches through filesystem paths alone.
        local_path_dependency,
        /// Downloaded from a URL, or reached only by way of a fetched package.
        fetched,
        /// Embedded in the compiler, such as the default platform.
        compiler_owned,
    };

    /// Information about a compiled module, ready for serialization.
    /// All pointers reference data owned by the BuildEnv/Coordinator.
    pub const CompiledModuleInfo = struct {
        /// Module name (e.g., "Main", "Stdout")
        name: []const u8,
        /// Source file path for reporting and CLI diagnostics.
        path: []const u8,
        /// Paired semantic data retained after type checking
        semantic: SemanticModuleData,
        /// Source code of the module
        source: []const u8,
        /// Package name this module belongs to
        package_name: []const u8,
        /// How the build reached this module's package.
        package_origin: PackageOrigin,
        /// True if this is the platform's main.roc
        is_platform_main: bool,
        /// True if this is the app module
        is_app: bool,
        /// True if this is a platform sibling module (e.g., Stdout, Stderr)
        is_platform_sibling: bool,
        /// Dependency depth from root, or `ModuleState.unreached_depth`
        depth: u32,
        /// Platform provides entries (only populated for platform main modules)
        provides_entries: []const ProvidesEntry = &.{},
    };

    /// Compact borrowed view used only by public docs and API extraction.
    /// General compiled-module consumers do not pay for this routing metadata.
    pub const PublicModuleInfo = struct {
        name: []const u8,
        path: []const u8,
        checked: CheckedModuleData,
        package_name: []const u8,
        /// Root-owned names to retain when extracting documentation.
        docs_exposed_names: ?[]const []const u8 = null,
        /// Exact type declaration represented by this public module view.
        /// This is transient post-build routing data, not retained per CIR node.
        public_type_decl: ?CIR.Statement.Idx = null,
        /// Declaration order within the owning package's public surface.
        public_order: u32 = 0,
    };

    /// Get all compiled modules from the Coordinator (after build completes).
    /// Returns modules in arbitrary order - use getModulesInSerializationOrder() for sorted order.
    /// The alias the root package uses for `pkg_name`, if any. Packages are
    /// named internally by their unique identity (full URL or absolute path);
    /// user-facing output like docs should show the root's alias instead.
    pub fn rootAliasForPackage(self: *BuildEnv, pkg_name: []const u8) ?[]const u8 {
        const root_name = self.discovered_pkg_name orelse return null;
        const root_pkg = self.packages.getPtr(root_name) orelse return null;
        var it = root_pkg.shorthands.iterator();
        while (it.next()) |entry| {
            if (std.mem.eql(u8, entry.value_ptr.name, pkg_name)) {
                return entry.key_ptr.*;
            }
        }
        return null;
    }

    /// User-facing display name for `pkg_name`: the alias the root package
    /// uses for it when one exists, the root's role label ("app" or "module")
    /// for the root package itself, and otherwise the internal identity.
    /// Identity strings (full URLs, canonical paths) are cache and nominal
    /// keys, not presentation; docs and other user output go through this.
    pub fn displayNameForPackage(self: *BuildEnv, pkg_name: []const u8) []const u8 {
        if (self.rootAliasForPackage(pkg_name)) |alias| return alias;
        if (self.discovered_pkg_name) |root_name| {
            if (std.mem.eql(u8, root_name, pkg_name)) {
                if (self.packages.getPtr(root_name)) |root_pkg| {
                    return switch (root_pkg.kind) {
                        .app, .default_app => "app",
                        .package, .platform, .module, .hosted, .type_module => "module",
                    };
                }
            }
        }
        return pkg_name;
    }

    pub fn rootIsPackage(self: *const BuildEnv) bool {
        const root_name = self.discovered_pkg_name orelse return false;
        const root_pkg = self.packages.get(root_name) orelse return false;
        return root_pkg.kind == .package;
    }

    /// Whether a module belongs in a bundle of this build's root package.
    /// URL dependencies are excluded: consumers resolve them from the URLs
    /// in the header, and their files live in the local package cache. The
    /// cache-directory check also excludes path dependencies that live
    /// inside an extracted bundle.
    pub fn isBundleableModule(self: *BuildEnv, pkg_name: []const u8, module_path: []const u8) bool {
        // Compiler-owned platforms are embedded in every compiler; their
        // materialized sources live outside the bundle root and must never
        // be bundled.
        if (compiler_platforms.fromIdentity(pkg_name) != null) return false;
        if (self.packages.getPtr(pkg_name)) |pkg| {
            if (pkg.url != null) return false;
        }
        if (self.package_cache_dir) |cache_dir| {
            if (PathUtils.isWithinRoot(module_path, &.{cache_dir})) return false;
        }
        return true;
    }

    /// The explicitly requested root package and the dependencies it reaches
    /// through filesystem paths alone, keyed by package identity. Keys borrow
    /// the names stored in `self.packages`.
    ///
    /// The requested root is included even when its identity is a bundle URL.
    /// After that root, the walk stops at every downloaded package and every
    /// compiler-owned platform, because a path dependency declared inside a
    /// fetched dependency arrived by download too and must not inherit the
    /// root's ownership.
    /// The checked modules whose `expect`s are the developer's own tests,
    /// exactly the modules `roc test` runs, ordered by package and module
    /// name so every command evaluates their test roots in one order.
    fn collectProgramTestModules(
        self: *BuildEnv,
        allocator: Allocator,
        coord: *Coordinator,
    ) Allocator.Error![]check.CheckedArtifact.CheckedModuleArtifactKey {
        var test_owned_packages = try self.collectTestOwnedPackages(allocator);
        defer test_owned_packages.deinit(allocator);

        const Entry = struct { package: []const u8, module: []const u8, key: check.CheckedArtifact.CheckedModuleArtifactKey };
        var entries = std.ArrayList(Entry).empty;
        defer entries.deinit(allocator);
        var pkg_it = coord.packages.iterator();
        while (pkg_it.next()) |entry| {
            if (!test_owned_packages.contains(entry.key_ptr.*)) continue;
            for (entry.value_ptr.*.modules.items) |*mod| {
                const artifact = mod.checkedArtifact() orelse continue;
                try entries.append(allocator, .{ .package = entry.key_ptr.*, .module = mod.name, .key = artifact.key });
            }
        }
        std.mem.sort(Entry, entries.items, {}, struct {
            fn lessThan(_: void, a: Entry, b: Entry) bool {
                const package_order = std.mem.order(u8, a.package, b.package);
                if (package_order != .eq) return package_order == .lt;
                return std.mem.lessThan(u8, a.module, b.module);
            }
        }.lessThan);
        const keys = try allocator.alloc(check.CheckedArtifact.CheckedModuleArtifactKey, entries.items.len);
        for (entries.items, keys) |entry, *key| key.* = entry.key;
        return keys;
    }

    /// Report every `expect!` `roc test` would run when the selected platform
    /// declares no isolated-effects link for any target, since nothing could
    /// ever run it (design.md "Isolated Effects").
    fn reportEffectfulExpectsWithoutIsolatedHost(self: *BuildEnv, coord: *Coordinator) Allocator.Error!void {
        const platform_name = self.selected_platform_package_name orelse return;
        // The default platform's host is the compiler's own, and the compiler
        // links it for isolated effects on every target that runs it.
        if (self.synthetic_root_platform_identity) return;
        const platform = self.packages.get(platform_name) orelse return;
        if (platform.targets_config) |config| {
            if (config.supportsIsolatedEffects()) return;
        }

        var test_owned_packages = try self.collectTestOwnedPackages(self.gpa);
        defer test_owned_packages.deinit(self.gpa);
        var pkg_it = coord.packages.iterator();
        while (pkg_it.next()) |entry| {
            if (!test_owned_packages.contains(entry.key_ptr.*)) continue;
            for (entry.value_ptr.*.modules.items) |*mod| {
                const artifact = mod.checkedArtifact() orelse continue;
                const env = artifact.moduleEnv();
                var effectful_expects = artifact.root_requests.effectfulExpectRequests().iterator();
                while (effectful_expects.next()) |root| {
                    const statement = switch (root.source) {
                        .statement => |statement| statement,
                        .def, .expr, .required_binding, .hoisted, .literal, .literal_argument => base.invariant(
                            "build env invariant violated: an expect! root was not published from an expect statement",
                            .{},
                        ),
                    };
                    var report = try Report.init(
                        self.gpa,
                        "Platform Cannot Run Effectful Expects",
                        "This expect! can never run, because this app's platform has no isolated-effects host.",
                        .runtime_error,
                        .source,
                    );
                    errdefer report.deinit();
                    const owned_path = try report.addOwnedString(mod.path);
                    try report.document.addSourceRegion(
                        env.calcRegionInfo(env.store.getStatementRegion(statement)),
                        .error_highlight,
                        owned_path,
                        env.getSourceAll(),
                        env.getLineStartsAll(),
                    );
                    try report.document.addLineBreak();
                    try report.document.addReflowingText("roc test runs each expect! in a process linked with a host the platform builds for that purpose. This platform declares none: its ");
                    try report.document.addInlineCode("targets");
                    try report.document.addReflowingText(" section has neither an ");
                    try report.document.addInlineCode("isolated");
                    try report.document.addReflowingText(" entry nor a target with ");
                    try report.document.addInlineCode("isolated_inputs");
                    try report.document.addReflowingText(".");
                    try report.document.addLineBreaks(2);
                    try report.document.addText("Platform: ");
                    const owned_platform = try report.addOwnedString(platform.root_file);
                    try report.document.addAnnotated(owned_platform, .path);
                    report.lacks_isolated_effects_host = .{
                        .platform_path = owned_platform,
                        .expect_offset = env.store.getStatementRegion(statement).start.offset,
                    };
                    try report.document.addLineBreaks(2);
                    try report.document.addReflowingText("Use a plain expect for anything that performs no effects, or use a platform that supports isolated effects.");
                    try mod.reports.append(self.gpa, report);
                }
            }
        }
    }

    fn collectTestOwnedPackages(
        self: *BuildEnv,
        allocator: Allocator,
    ) Allocator.Error!std.StringHashMapUnmanaged(void) {
        var reached: std.StringHashMapUnmanaged(void) = .{};
        errdefer reached.deinit(allocator);

        const root_name = self.discovered_pkg_name orelse return reached;
        if (compiler_platforms.fromIdentity(root_name) != null) return reached;

        var frontier: std.ArrayList([]const u8) = .empty;
        defer frontier.deinit(allocator);

        try reached.put(allocator, root_name, {});
        try frontier.append(allocator, root_name);

        var next: usize = 0;
        while (next < frontier.items.len) : (next += 1) {
            const pkg = self.packages.getPtr(frontier.items[next]) orelse continue;
            var shorthand_it = pkg.shorthands.iterator();
            while (shorthand_it.next()) |shorthand| {
                const target = shorthand.value_ptr.name;
                if (reached.contains(target)) continue;
                if (!self.isLocalPathPackage(target)) continue;
                const key = (self.packages.getKeyPtr(target) orelse continue).*;
                try reached.put(allocator, key, {});
                try frontier.append(allocator, key);
            }
        }

        return reached;
    }

    /// Whether this package's own source is a filesystem path the developer
    /// could edit, ignoring how the build arrived at it.
    fn isLocalPathPackage(self: *BuildEnv, name: []const u8) bool {
        if (compiler_platforms.fromIdentity(name) != null) return false;
        const pkg = self.packages.getPtr(name) orelse return false;
        return pkg.url == null;
    }

    pub fn getCompiledModules(self: *BuildEnv, allocator: Allocator) Allocator.Error![]CompiledModuleInfo {
        const coord = self.coordinator orelse {
            base.invariant("build env invariant violated: compiled modules requested before coordinator initialization", .{});
        };

        var modules = std.ArrayList(CompiledModuleInfo).empty;
        errdefer modules.deinit(allocator);

        var test_owned_packages = try self.collectTestOwnedPackages(allocator);
        defer test_owned_packages.deinit(allocator);
        const root_name = self.discovered_pkg_name;

        var pkg_it = coord.packages.iterator();
        while (pkg_it.next()) |entry| {
            const pkg_name = entry.key_ptr.*;
            const coord_pkg = entry.value_ptr.*;

            // Determine package kind
            const pkg_ptr = self.packages.getPtr(pkg_name);
            const is_platform_pkg = pkg_ptr != null and pkg_ptr.?.kind == .platform;
            const is_app_pkg = pkg_ptr != null and (pkg_ptr.?.kind == .app or pkg_ptr.?.kind == .default_app);
            const package_origin: PackageOrigin = if (compiler_platforms.fromIdentity(pkg_name) != null)
                .compiler_owned
            else if (root_name != null and std.mem.eql(u8, pkg_name, root_name.?))
                .root
            else if (test_owned_packages.contains(pkg_name))
                .local_path_dependency
            else
                .fetched;

            for (coord_pkg.modules.items, 0..) |*mod, mod_idx| {
                const semantic = mod.semanticData() orelse continue;
                const is_root = if (coord_pkg.root_module_id) |root_id| @as(usize, root_id) == mod_idx else false;
                const is_platform_main = is_platform_pkg and is_root;
                const is_platform_sibling = is_platform_pkg and !is_root;
                const is_app = is_app_pkg and is_root;

                try modules.append(allocator, .{
                    .name = mod.name,
                    .path = mod.path,
                    .semantic = semantic,
                    .source = semantic.env.common.source,
                    .package_name = pkg_name,
                    .package_origin = package_origin,
                    .is_platform_main = is_platform_main,
                    .is_app = is_app,
                    .is_platform_sibling = is_platform_sibling,
                    .depth = mod.depth,
                    .provides_entries = if (is_platform_main or is_app)
                        if (pkg_ptr) |p| p.provides_entries.items else &.{}
                    else
                        &.{},
                });
            }
        }

        return modules.toOwnedSlice(allocator);
    }

    /// Resolve the root package or platform's explicit public module list to
    /// completed compiler outputs. Dependency modules are deliberately absent.
    /// Callers query only builds without error reports, in which every module
    /// completed successfully.
    pub fn getPublicRootModules(self: *BuildEnv, allocator: Allocator) Allocator.Error![]PublicModuleInfo {
        const root_name = self.discovered_pkg_name orelse {
            base.invariant("build env invariant violated: public modules requested before dependency discovery", .{});
        };
        const root_pkg = self.packages.getPtr(root_name) orelse {
            base.invariant("build env invariant violated: public-module root package is unavailable", .{});
        };
        if (root_pkg.kind != .package and root_pkg.kind != .platform) {
            base.invariant("build env invariant violated: public modules requested for a non-package root", .{});
        }
        const coord = self.coordinator orelse {
            base.invariant("build env invariant violated: public modules requested before coordinator initialization", .{});
        };
        const root_coord_pkg = coord.packages.get(root_name) orelse {
            base.invariant("build env invariant violated: public-module root coordinator package is unavailable", .{});
        };

        var public_modules = std.ArrayList(PublicModuleInfo).empty;
        errdefer public_modules.deinit(allocator);

        for (root_pkg.public_surface.modules.items, 0..) |public_module, public_index| {
            const module_name = public_module.name;
            const public_target = root_coord_pkg.getPublicModuleTarget(module_name) orelse {
                base.invariant(
                    "build env invariant violated: public module '{s}' has no source target",
                    .{module_name},
                );
            };
            const module_id = root_coord_pkg.getPublicModuleId(module_name) orelse {
                base.invariant(
                    "build env invariant violated: public module '{s}' was not compiled",
                    .{module_name},
                );
            };
            const module_state = root_coord_pkg.getModule(module_id).?;
            const module_data = module_state.checkedModule() orelse {
                base.invariant(
                    "build env invariant violated: public module '{s}' did not complete successfully",
                    .{module_name},
                );
            };
            const public_type_decl: ?CIR.Statement.Idx = switch (public_target.selection) {
                .type_decl => |statement| statement,
                .whole_module => null,
                // The header's own diagnostic reports it; no type is public.
                .missing_nested_type => continue,
                .unresolved_nested_type => base.invariant(
                    "build env invariant violated: public module '{s}' has an unresolved nested type",
                    .{module_name},
                ),
            };
            try public_modules.append(allocator, .{
                .name = module_name,
                .path = module_state.path,
                .checked = module_data,
                .package_name = root_name,
                .public_order = @intCast(public_index),
                .public_type_decl = public_type_decl,
            });
        }

        return public_modules.toOwnedSlice(allocator);
    }

    /// Return every successfully compiled public module view in the resolved
    /// package graph. Consumers use the public spelling here instead of
    /// exposing private source-module names; type views additionally carry
    /// their exact root.
    pub fn getCompiledPublicModules(self: *BuildEnv, allocator: Allocator) Allocator.Error![]PublicModuleInfo {
        const coord = self.coordinator orelse {
            base.invariant("build env invariant violated: public modules requested before coordinator initialization", .{});
        };

        var public_modules = std.ArrayList(PublicModuleInfo).empty;
        errdefer public_modules.deinit(allocator);

        var packages = self.packages.iterator();
        while (packages.next()) |package_entry| {
            const package_name = package_entry.key_ptr.*;
            const package = package_entry.value_ptr;
            const coord_package = coord.packages.get(package_name) orelse continue;

            for (package.public_surface.modules.items, 0..) |public_module, public_index| {
                const module_id = coord_package.getPublicModuleId(public_module.name) orelse continue;
                const module_state = coord_package.getModule(module_id) orelse continue;
                const checked = module_state.checkedModule() orelse continue;
                const public_target = coord_package.getPublicModuleTarget(public_module.name) orelse unreachable; // getPublicModuleId above found this name in the same public surface
                const source_decl: ?CIR.Statement.Idx = switch (public_target.selection) {
                    .type_decl => |statement| statement,
                    .whole_module => null,
                    .missing_nested_type => continue,
                    .unresolved_nested_type => base.invariant(
                        "build env invariant violated: compiled public module '{s}' has an unresolved nested type",
                        .{public_module.name},
                    ),
                };
                try public_modules.append(allocator, .{
                    .name = public_module.name,
                    .path = module_state.path,
                    .checked = checked,
                    .package_name = package_name,
                    .public_type_decl = source_decl,
                    .public_order = @intCast(public_index),
                });
            }
        }

        return public_modules.toOwnedSlice(allocator);
    }

    /// Every checked module of the root package, public or not.
    pub fn getRootPackageModuleEnvs(self: *BuildEnv, allocator: Allocator) Allocator.Error![]*const ModuleEnv {
        const root_name = self.discovered_pkg_name orelse {
            base.invariant("build env invariant violated: root package modules requested before dependency discovery", .{});
        };
        const coord = self.coordinator orelse {
            base.invariant("build env invariant violated: root package modules requested before coordinator initialization", .{});
        };
        const root_coord_pkg = coord.packages.get(root_name) orelse {
            base.invariant("build env invariant violated: root coordinator package is unavailable", .{});
        };

        var envs = std.ArrayList(*const ModuleEnv).empty;
        errdefer envs.deinit(allocator);
        for (root_coord_pkg.modules.items) |*module_state| {
            const checked = module_state.checkedModule() orelse continue;
            try envs.append(allocator, checked.env);
        }
        return envs.toOwnedSlice(allocator);
    }

    /// Return the compiled modules that belong in generated documentation.
    /// Package roots use their public modules. Platform roots additionally use
    /// their root module when the header exposes root-owned names. Callers
    /// query only builds without error reports, in which every module
    /// completed successfully.
    pub fn getDocumentationModules(self: *BuildEnv, allocator: Allocator) Allocator.Error![]PublicModuleInfo {
        const root_name = self.discovered_pkg_name orelse {
            base.invariant("build env invariant violated: documentation requested before dependency discovery", .{});
        };
        const root_pkg = self.packages.getPtr(root_name) orelse {
            base.invariant("build env invariant violated: documentation root package is unavailable", .{});
        };

        if (root_pkg.kind == .package) {
            return self.getPublicRootModules(allocator);
        }

        if (root_pkg.kind == .platform) {
            const public_modules = try self.getPublicRootModules(allocator);
            defer allocator.free(public_modules);

            var docs_modules = try std.ArrayList(PublicModuleInfo).initCapacity(
                allocator,
                public_modules.len + @intFromBool(root_pkg.public_surface.root_names.items.len > 0),
            );
            errdefer docs_modules.deinit(allocator);
            docs_modules.appendSliceAssumeCapacity(public_modules);

            if (root_pkg.public_surface.root_names.items.len > 0) {
                const root_module = self.rootModule(root_name) orelse {
                    base.invariant("build env invariant violated: platform documentation root module is unavailable", .{});
                };
                const root_data = root_module.checkedModule() orelse {
                    base.invariant("build env invariant violated: platform documentation root module did not complete successfully", .{});
                };
                docs_modules.appendAssumeCapacity(.{
                    .name = root_module.name,
                    .path = root_module.path,
                    .checked = root_data,
                    .package_name = root_name,
                    .docs_exposed_names = root_pkg.public_surface.root_names.items,
                });
            }

            return docs_modules.toOwnedSlice(allocator);
        }

        const coord = self.coordinator orelse {
            base.invariant("build env invariant violated: documentation requested before coordinator initialization", .{});
        };
        const root_coord_pkg = coord.packages.get(root_name) orelse {
            base.invariant("build env invariant violated: documentation root coordinator package is unavailable", .{});
        };
        const public_modules = try self.getCompiledPublicModules(allocator);
        defer allocator.free(public_modules);

        var docs_modules = std.ArrayList(PublicModuleInfo).empty;
        errdefer docs_modules.deinit(allocator);

        // The root's own compiled modules are its documentation surface.
        for (root_coord_pkg.modules.items) |*mod| {
            const checked = mod.checkedModule() orelse continue;
            switch (checked.env.module_kind) {
                .package, .platform => continue,
                .type_module, .default_app, .app, .hosted, .module, .malformed => {},
            }
            try docs_modules.append(allocator, .{
                .name = mod.name,
                .path = mod.path,
                .checked = checked,
                .package_name = root_name,
            });
        }

        // Dependencies contribute only explicit public views. Their private
        // source module names and transitive implementation helpers stay out.
        for (public_modules) |mod| {
            if (std.mem.eql(u8, mod.package_name, root_name)) continue;
            try docs_modules.append(allocator, mod);
        }

        return docs_modules.toOwnedSlice(allocator);
    }

    /// Get modules in serialization order: platform siblings → platform main → app siblings → app.
    /// This order ensures dependencies are serialized before dependents.
    pub fn getModulesInSerializationOrder(self: *BuildEnv, allocator: Allocator) Allocator.Error![]CompiledModuleInfo {
        const all_modules = try self.getCompiledModules(allocator);
        errdefer allocator.free(all_modules);

        if (all_modules.len == 0) return all_modules;

        // Separate into categories
        var platform_siblings = std.ArrayList(CompiledModuleInfo).empty;
        defer platform_siblings.deinit(allocator);
        var platform_main: ?CompiledModuleInfo = null;
        var app_siblings = std.ArrayList(CompiledModuleInfo).empty;
        defer app_siblings.deinit(allocator);
        var app_main: ?CompiledModuleInfo = null;

        for (all_modules) |mod| {
            if (mod.is_platform_sibling) {
                try platform_siblings.append(allocator, mod);
            } else if (mod.is_platform_main) {
                platform_main = mod;
            } else if (mod.is_app) {
                app_main = mod;
            } else {
                // App sibling module
                try app_siblings.append(allocator, mod);
            }
        }

        // Sort platform siblings by depth then name
        const SortContext = struct {
            pub fn lessThan(_: void, a: CompiledModuleInfo, b: CompiledModuleInfo) bool {
                if (a.depth != b.depth) return a.depth < b.depth;
                return std.mem.order(u8, a.name, b.name) == .lt;
            }
        };
        std.mem.sort(CompiledModuleInfo, platform_siblings.items, {}, SortContext.lessThan);
        std.mem.sort(CompiledModuleInfo, app_siblings.items, {}, SortContext.lessThan);

        // Build result in order: platform siblings → platform main → app siblings → app
        var result = std.ArrayList(CompiledModuleInfo).empty;
        errdefer result.deinit(allocator);

        for (platform_siblings.items) |mod| {
            try result.append(allocator, mod);
        }
        if (platform_main) |mod| {
            try result.append(allocator, mod);
        }
        for (app_siblings.items) |mod| {
            try result.append(allocator, mod);
        }
        if (app_main) |mod| {
            try result.append(allocator, mod);
        }

        allocator.free(all_modules);
        return result.toOwnedSlice(allocator);
    }

    /// Get the root semantic data for the app package (convenience method).
    pub fn getAppSemanticData(self: *BuildEnv) ?SemanticModuleData {
        const root_name = self.discovered_pkg_name orelse return null;
        const root_pkg = self.packages.get(root_name) orelse return null;
        if (root_pkg.kind != .app and root_pkg.kind != .default_app) return null;
        const coord = self.coordinator orelse return null;
        const pkg = coord.packages.get(root_name) orelse return null;
        const root_id = pkg.root_module_id orelse return null;
        const root = pkg.getModule(root_id) orelse return null;
        return root.semanticData();
    }

    /// The checked artifact of the module the build started from: its root
    /// package's root module, whatever kind of module it is, or the first of
    /// the modules it diagrams (`diagram_start`).
    pub fn rootModuleCheckedArtifact(self: *BuildEnv) ?*const check.CheckedArtifact.CheckedModuleArtifact {
        const root_name = self.discovered_pkg_name orelse return null;
        const coord = self.coordinator orelse return null;
        if (self.diagram_start) |start| {
            const module = coord.packages.get(start.package).?.getModule(start.module_id) orelse return null;
            return (module.semanticData() orelse return null).checked_artifact;
        }
        const pkg = coord.packages.get(root_name) orelse return null;
        const root_id = pkg.root_module_id orelse return null;
        const root = pkg.getModule(root_id) orelse return null;
        const semantic = root.semanticData() orelse return null;
        return semantic.checked_artifact;
    }

    /// Get the root semantic data for the platform package (convenience method).
    pub fn getPlatformSemanticData(self: *BuildEnv) ?SemanticModuleData {
        const platform_name = self.selected_platform_package_name orelse return null;
        const coord = self.coordinator orelse return null;
        const pkg = coord.packages.get(platform_name) orelse return null;
        const root_id = pkg.root_module_id orelse return null;
        const root = pkg.getModule(root_id) orelse return null;
        return root.semanticData();
    }

    pub fn getExecutableRootSemanticData(self: *BuildEnv) ?SemanticModuleData {
        if (self.getPlatformSemanticData()) |platform| {
            if (platform.checked_artifact) |artifact| {
                if (artifact.checking_context_identity.platform_app_relation != null or
                    artifact.root_requests.requests.items().len > 0 or
                    artifact.provided_exports.exports.items().len > 0)
                {
                    return platform;
                }
            }
        }
        return self.getAppSemanticData();
    }

    pub fn executableRootCheckedArtifact(self: *BuildEnv) *const check.CheckedArtifact.CheckedModuleArtifact {
        const semantic = self.getExecutableRootSemanticData() orelse
            base.invariant("build env invariant violated: executable root semantic data is missing", .{});
        return semantic.checked_artifact orelse
            base.invariant("build env invariant violated: executable root has no checked artifact", .{});
    }

    /// Every checked artifact `root_artifact` can lower against, other than
    /// itself and the builtin module: its lowering-visible modules in order.
    pub fn collectVisibleArtifacts(
        self: *const BuildEnv,
        allocator: Allocator,
        root_artifact: *const check.CheckedArtifact.CheckedModuleArtifact,
    ) Allocator.Error![]const *const check.CheckedArtifact.CheckedModuleArtifact {
        var artifacts = std.ArrayList(*const check.CheckedArtifact.CheckedModuleArtifact).empty;
        errdefer artifacts.deinit(allocator);
        const builtin_artifact = &self.builtin_modules.checked_artifact;
        for (root_artifact.lowering_visibility.module_ids.items()) |key| {
            if (checkedArtifactKeysEqual(key, root_artifact.key.digest())) continue;
            if (checkedArtifactKeysEqual(key, builtin_artifact.key.digest())) continue;
            const artifact = self.artifactByKey(key) orelse continue;
            try artifacts.append(allocator, artifact);
        }
        return artifacts.toOwnedSlice(allocator);
    }

    /// Register the constant store of every checked module of this build
    /// with `index` (`Coordinator.registerConstStores`).
    pub fn registerConstStores(self: *BuildEnv, index: *check.ConstStore.ImageIndex) Allocator.Error!void {
        try self.builtCoordinator().registerConstStores(index);
    }

    /// The digests of every checked module of this build, its link.
    pub fn boxyLinkDigests(self: *BuildEnv) Allocator.Error!boxy_interface.Digests {
        return self.builtCoordinator().boxyLinkDigests();
    }

    /// The modules whose units `artifact`'s unit waits for
    /// (`Coordinator.unitDependencyKeys`). The caller owns the result.
    pub fn unitDependencyKeys(
        self: *BuildEnv,
        allocator: Allocator,
        artifact: *const check.CheckedArtifact.CheckedModuleArtifact,
    ) Allocator.Error![]const [32]u8 {
        return self.builtCoordinator().unitDependencyKeys(allocator, artifact);
    }

    /// Collect published checked artifacts available to post-check lowering.
    pub fn collectImportedArtifactViews(
        self: *BuildEnv,
        allocator: Allocator,
        root_artifact: *const check.CheckedArtifact.CheckedModuleArtifact,
    ) Allocator.Error![]check.CheckedArtifact.ImportedModuleView {
        return self.builtCoordinator().collectImportedArtifactViews(allocator, root_artifact);
    }

    /// Collect the app artifacts a platform root's required bindings name.
    pub fn collectRelationArtifactViews(
        self: *BuildEnv,
        allocator: Allocator,
        root_artifact: *const check.CheckedArtifact.CheckedModuleArtifact,
    ) Allocator.Error![]check.CheckedArtifact.ImportedModuleView {
        return self.builtCoordinator().collectRelationArtifactViews(allocator, root_artifact);
    }

    fn builtCoordinator(self: *BuildEnv) *Coordinator {
        return self.coordinator orelse
            base.invariant("build env invariant violated: artifact views requested before a build", .{});
    }

    fn checkedArtifactKeysEqual(
        a: check.CheckedArtifact.ModuleId,
        b: check.CheckedArtifact.ModuleId,
    ) bool {
        return a.eql(b);
    }

    fn artifactByKey(
        self: *const BuildEnv,
        key: check.CheckedArtifact.ModuleId,
    ) ?*const check.CheckedArtifact.CheckedModuleArtifact {
        const coord = self.coordinator orelse return null;
        return coord.checkedArtifactByKey(key);
    }

    /// Drain reports and render them to a writer. Returns error/warning counts.
    /// Replaces the repeated drain → iterate → render boilerplate pattern.
    pub fn renderDiagnostics(
        self: *BuildEnv,
        writer: anytype,
        config: reporting.ReportingConfig,
    ) Allocator.Error!RenderDiagnosticsResult {
        const drained = try self.drainReports();
        defer self.freeDrainedReports(drained);

        var total_error_count: usize = 0;
        var total_warning_count: usize = 0;
        const palette = reporting.ColorUtils.getPaletteForConfig(config);

        for (drained) |mod| {
            for (mod.reports) |*report| {
                if (self.diagnostic_observer) |observer| try observer.record(observer.context, report);
                if (report.severity.isError()) total_error_count += 1 else total_warning_count += 1;
                reporting.renderReportToTerminal(report, writer, palette, config) catch {};
            }
        }

        return .{
            .errors = total_error_count,
            .warnings = total_warning_count,
        };
    }

    /// Render one warning for each `dbg` that remains in an optimized build.
    /// Optimized builds intentionally keep `dbg` so users can debug performance
    /// problems, but release artifacts should make those call sites visible.
    pub fn renderOptimizedDbgWarnings(
        self: *BuildEnv,
        writer: anytype,
        opt_name: []const u8,
        debug_opt_name: []const u8,
        config: reporting.ReportingConfig,
    ) Allocator.Error!usize {
        const modules = try self.getCompiledModules(self.gpa);
        defer self.gpa.free(modules);

        var total: usize = 0;
        for (modules) |mod| {
            // A module that never finished checking (for example, a dependent
            // of a module whose source was rejected) is not part of any built
            // artifact, and its canonical tree still holds unresolved import
            // references.
            if (mod.semantic.checked_artifact == null) continue;
            var regions = std.ArrayList(base.Region).empty;
            defer regions.deinit(self.gpa);

            try collectDbgRegionsInModule(self.gpa, mod.semantic.env, &regions);
            for (regions.items) |region| {
                try self.renderOptimizedDbgWarning(writer, mod.semantic.env, mod.path, opt_name, debug_opt_name, region, config);
                total += 1;
            }
        }
        return total;
    }

    fn renderOptimizedDbgWarning(
        self: *BuildEnv,
        writer: anytype,
        env: *const ModuleEnv,
        path: []const u8,
        opt_name: []const u8,
        debug_opt_name: []const u8,
        region: base.Region,
        config: reporting.ReportingConfig,
    ) Allocator.Error!void {
        var report = try Report.init(self.gpa, "`dbg` in Optimized Build", "", .warning, .source);
        defer report.deinit();

        try report.headline.addReflowingText("This optimized build was compiled from a ");
        try report.headline.addInlineCode("dbg");
        try report.headline.addReflowingText(" statement.");

        try self.addOptimizedDbgSourceRegion(&report, env, path, region);

        try report.document.addLineBreak();
        try report.document.addReflowingText("Builds with ");
        const opt_arg = try std.fmt.allocPrint(self.gpa, "--opt={s}", .{opt_name});
        defer self.gpa.free(opt_arg);
        const owned_opt_arg = try report.addOwnedString(opt_arg);
        try report.document.addInlineCode(owned_opt_arg);
        try report.document.addReflowingText(" keep ");
        try report.document.addInlineCode("dbg");
        try report.document.addReflowingText(" output, but ");
        try report.document.addInlineCode("dbg");
        try report.document.addReflowingText(" is intended for debugging.");

        try report.document.addLineBreak();
        try report.document.addLineBreak();
        try report.document.addReflowingText("To build for debugging, use ");
        const debug_opt_arg = try std.fmt.allocPrint(self.gpa, "--opt={s}", .{debug_opt_name});
        defer self.gpa.free(debug_opt_arg);
        const owned_debug_opt_arg = try report.addOwnedString(debug_opt_arg);
        try report.document.addInlineCode(owned_debug_opt_arg);
        try report.document.addReflowingText(".");

        const palette = reporting.ColorUtils.getPaletteForConfig(config);
        reporting.renderReportToTerminal(&report, writer, palette, config) catch {};
    }

    fn addOptimizedDbgSourceRegion(
        self: *BuildEnv,
        report: *Report,
        env: *const ModuleEnv,
        path: []const u8,
        region: base.Region,
    ) Allocator.Error!void {
        if (self.synthetic_root_original_path) |original_path| {
            if (self.synthetic_root_original_source) |original_source| {
                if (self.discovered_root_abs) |root_path| {
                    const header_len: u32 = @intCast(self.synthetic_root_header_len);
                    if (std.mem.eql(u8, path, root_path) and region.start.offset >= header_len and region.end.offset >= header_len) {
                        var line_starts = try base.RegionInfo.findLineStarts(self.gpa, original_source);
                        defer line_starts.deinit(self.gpa);

                        const mapped_region = base.Region.from_raw_offsets(
                            region.start.offset - header_len,
                            region.end.offset - header_len,
                        );
                        const region_info = base.RegionInfo.position(
                            original_source,
                            line_starts.items(),
                            mapped_region.start.offset,
                            mapped_region.end.offset,
                        ) catch |err| base.invariant(
                            "build env invariant violated: a staged root region past its synthetic header does not map into the original source: {s}",
                            .{@errorName(err)},
                        );

                        const owned_path = try report.addOwnedString(original_path);
                        try report.document.addSourceRegion(
                            region_info,
                            .warning_highlight,
                            owned_path,
                            original_source,
                            line_starts.items(),
                        );
                        return;
                    }
                }
            }
        }

        const owned_path = try report.addOwnedString(path);
        try report.document.addSourceRegion(
            env.calcRegionInfo(region),
            .warning_highlight,
            owned_path,
            env.getSourceAll(),
            env.getLineStartsAll(),
        );
    }

    fn collectDbgRegionsInModule(
        allocator: Allocator,
        env: *const ModuleEnv,
        regions: *std.ArrayList(base.Region),
    ) Allocator.Error!void {
        for (env.store.sliceDefs(env.all_defs)) |def_idx| {
            const def = env.store.getDef(def_idx);
            try collectDbgRegionsInExpr(allocator, env, regions, def.expr);
        }

        var offset: usize = 0;
        while (offset < env.all_statements.span.len) : (offset += 1) {
            try collectDbgRegionsInStatement(allocator, env, regions, env.store.statementAt(env.all_statements, offset));
        }
    }

    fn collectDbgRegionsInStatement(
        allocator: Allocator,
        env: *const ModuleEnv,
        regions: *std.ArrayList(base.Region),
        statement_idx: CIR.Statement.Idx,
    ) Allocator.Error!void {
        switch (env.store.statementKind(statement_idx)) {
            inline .s_decl, .s_var, .s_reassign, .s_expr => |kind| try collectDbgRegionsInExpr(allocator, env, regions, @field(env.store.statementView(statement_idx), @tagName(kind)).get(.expr)),
            .s_expect => {},
            .s_dbg => {
                const stmt = env.store.statementView(statement_idx).s_dbg.decode();
                try regions.append(allocator, env.store.getStatementRegion(statement_idx));
                try collectDbgRegionsInExpr(allocator, env, regions, stmt.expr);
            },
            .s_for => {
                const stmt = env.store.statementView(statement_idx).s_for.decode();
                try collectDbgRegionsInExpr(allocator, env, regions, stmt.expr);
                try collectDbgRegionsInExpr(allocator, env, regions, stmt.body);
            },
            inline .s_while, .s_infinite_loop, .s_breakable_loop => |kind| {
                const stmt = @field(env.store.statementView(statement_idx), @tagName(kind)).decode();
                try collectDbgRegionsInExpr(allocator, env, regions, stmt.cond);
                try collectDbgRegionsInExpr(allocator, env, regions, stmt.body);
            },
            .s_return => try collectDbgRegionsInExpr(allocator, env, regions, env.store.statementView(statement_idx).s_return.get(.expr)),
            .s_crash,
            .s_var_uninitialized,
            .s_break,
            .s_continue,
            .s_import,
            .s_alias_decl,
            .s_nominal_decl,
            .s_where_alias_decl,
            .s_type_anno,
            .s_type_var_alias,
            .s_runtime_error,
            => {},
        }
    }

    fn collectDbgRegionsInExprSpan(
        allocator: Allocator,
        env: *const ModuleEnv,
        regions: *std.ArrayList(base.Region),
        span: CIR.Expr.Span,
    ) Allocator.Error!void {
        for (env.store.sliceExpr(span)) |expr_idx| {
            try collectDbgRegionsInExpr(allocator, env, regions, expr_idx);
        }
    }

    fn collectDbgRegionsInExpr(
        allocator: Allocator,
        env: *const ModuleEnv,
        regions: *std.ArrayList(base.Region),
        expr_idx: CIR.Expr.Idx,
    ) Allocator.Error!void {
        switch (env.store.exprKind(expr_idx)) {
            .e_str => try collectDbgRegionsInExprSpan(allocator, env, regions, env.store.exprView(expr_idx).e_str.get(.span)),
            .e_list => try collectDbgRegionsInExprSpan(allocator, env, regions, env.store.exprView(expr_idx).e_list.get(.elems)),
            .e_tuple => try collectDbgRegionsInExprSpan(allocator, env, regions, env.store.exprView(expr_idx).e_tuple.get(.elems)),
            .e_record => {
                const record = env.store.exprView(expr_idx).e_record.decode();
                if (record.ext) |ext| try collectDbgRegionsInExpr(allocator, env, regions, ext);
                for (env.store.sliceRecordFields(record.fields)) |field_idx| {
                    try collectDbgRegionsInExpr(allocator, env, regions, env.store.getRecordField(field_idx).value);
                }
            },
            .e_block => {
                const block = env.store.exprView(expr_idx).e_block.decode();
                var offset: usize = 0;
                while (offset < block.stmts.span.len) : (offset += 1) {
                    try collectDbgRegionsInStatement(allocator, env, regions, env.store.statementAt(block.stmts, offset));
                }
                try collectDbgRegionsInExpr(allocator, env, regions, block.final_expr);
            },
            .e_if => {
                const if_expr = env.store.exprView(expr_idx).e_if.decode();
                for (env.store.sliceIfBranches(if_expr.branches)) |branch_idx| {
                    const branch = env.store.getIfBranch(branch_idx);
                    try collectDbgRegionsInExpr(allocator, env, regions, branch.cond);
                    try collectDbgRegionsInExpr(allocator, env, regions, branch.body);
                }
                try collectDbgRegionsInExpr(allocator, env, regions, if_expr.final_else);
            },
            .e_match => {
                const match_expr = env.store.exprView(expr_idx).e_match.decode();
                try collectDbgRegionsInExpr(allocator, env, regions, match_expr.cond);
                for (env.store.sliceMatchBranches(match_expr.branches)) |branch_idx| {
                    const branch = env.store.getMatchBranch(branch_idx);
                    if (branch.guard) |guard| try collectDbgRegionsInExpr(allocator, env, regions, guard);
                    try collectDbgRegionsInExpr(allocator, env, regions, branch.value);
                }
            },
            .e_call => {
                const call = env.store.exprView(expr_idx).e_call.decode();
                try collectDbgRegionsInExpr(allocator, env, regions, call.func);
                try collectDbgRegionsInExprSpan(allocator, env, regions, call.args);
            },
            .e_lambda => try collectDbgRegionsInExpr(allocator, env, regions, env.store.exprView(expr_idx).e_lambda.get(.body)),
            .e_closure => try collectDbgRegionsInExpr(allocator, env, regions, env.store.exprView(expr_idx).e_closure.get(.lambda_idx)),
            .e_nominal => try collectDbgRegionsInExpr(allocator, env, regions, env.store.exprView(expr_idx).e_nominal.get(.backing_expr)),
            .e_nominal_external => try collectDbgRegionsInExpr(allocator, env, regions, env.store.exprView(expr_idx).e_nominal_external.get(.backing_expr)),
            .e_binop => {
                const binop = env.store.exprView(expr_idx).e_binop.decode();
                try collectDbgRegionsInExpr(allocator, env, regions, binop.lhs);
                try collectDbgRegionsInExpr(allocator, env, regions, binop.rhs);
            },
            .e_unary_minus => try collectDbgRegionsInExpr(allocator, env, regions, env.store.exprView(expr_idx).e_unary_minus.get(.expr)),
            .e_field_access => try collectDbgRegionsInExpr(allocator, env, regions, env.store.exprView(expr_idx).e_field_access.get(.receiver)),
            inline .e_method_call, .e_dispatch_call => |kind| {
                const call = @field(env.store.exprView(expr_idx), @tagName(kind)).decode();
                try collectDbgRegionsInExpr(allocator, env, regions, call.receiver);
                try collectDbgRegionsInExprSpan(allocator, env, regions, call.args);
            },
            .e_interpolation => {
                const interpolation = env.store.exprView(expr_idx).e_interpolation.decode();
                try collectDbgRegionsInExpr(allocator, env, regions, interpolation.first);
                try collectDbgRegionsInExprSpan(allocator, env, regions, interpolation.parts);
            },
            .e_structural_eq => {
                const eq = env.store.exprView(expr_idx).e_structural_eq.decode();
                try collectDbgRegionsInExpr(allocator, env, regions, eq.lhs);
                try collectDbgRegionsInExpr(allocator, env, regions, eq.rhs);
            },
            .e_structural_hash => {
                const hash = env.store.exprView(expr_idx).e_structural_hash.decode();
                try collectDbgRegionsInExpr(allocator, env, regions, hash.value);
                try collectDbgRegionsInExpr(allocator, env, regions, hash.hasher);
            },
            .e_method_eq => {
                const eq = env.store.exprView(expr_idx).e_method_eq.decode();
                try collectDbgRegionsInExpr(allocator, env, regions, eq.lhs);
                try collectDbgRegionsInExpr(allocator, env, regions, eq.rhs);
            },
            .e_type_method_call => try collectDbgRegionsInExprSpan(allocator, env, regions, env.store.exprView(expr_idx).e_type_method_call.get(.args)),
            .e_type_dispatch_call => try collectDbgRegionsInExprSpan(allocator, env, regions, env.store.exprView(expr_idx).e_type_dispatch_call.get(.args)),
            .e_tuple_access => try collectDbgRegionsInExpr(allocator, env, regions, env.store.exprView(expr_idx).e_tuple_access.get(.tuple)),
            .e_dbg => {
                const dbg = env.store.exprView(expr_idx).e_dbg.decode();
                try regions.append(allocator, env.store.getExprRegion(expr_idx));
                try collectDbgRegionsInExpr(allocator, env, regions, dbg.expr);
            },
            .e_expect_err => try collectDbgRegionsInExpr(allocator, env, regions, env.store.exprView(expr_idx).e_expect_err.get(.expr)),
            .e_expect => {},
            .e_return => try collectDbgRegionsInExpr(allocator, env, regions, env.store.exprView(expr_idx).e_return.get(.expr)),
            .e_for => {
                const for_expr = env.store.exprView(expr_idx).e_for.decode();
                try collectDbgRegionsInExpr(allocator, env, regions, for_expr.expr);
                try collectDbgRegionsInExpr(allocator, env, regions, for_expr.body);
            },
            .e_run_low_level => try collectDbgRegionsInExprSpan(allocator, env, regions, env.store.exprView(expr_idx).e_run_low_level.get(.args)),
            .e_tag => try collectDbgRegionsInExprSpan(allocator, env, regions, env.store.exprView(expr_idx).e_tag.get(.args)),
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
            .e_bytes_literal,
            .e_lookup_local,
            .e_lookup_external,
            .e_lookup_associated_local,
            .e_lookup_associated,
            .e_lookup_associated_resolved,
            .e_lookup_required,
            .e_empty_list,
            .e_empty_record,
            .e_zero_argument_tag,
            .e_runtime_error,
            .e_crash,
            .e_ellipsis,
            .e_anno_only,
            .e_derived_method,
            .e_break,
            .e_continue,
            .e_hosted_lambda,
            => {},
            .e_deferred_import_ref => base.invariant("compiler invariant violated: deferred import reference reached a stage that runs after import resolution", .{}),
        }
    }

    pub const RenderDiagnosticsResult = struct {
        errors: usize,
        warnings: usize,
    };
};

test "ROC-12252 early source failure exports consumed inputs without pending modules" {
    const testing = std.testing;
    const allocator = testing.allocator;
    var tmp = testing.tmpDir(.{});
    defer tmp.cleanup();
    const cwd = try tmp.dir.realPathFileAlloc(testing.io, ".", allocator);
    defer allocator.free(cwd);
    const missing_path = try std.fs.path.join(allocator, &.{ cwd, "Missing.roc" });
    defer allocator.free(missing_path);
    const pending_path = try std.fs.path.join(allocator, &.{ cwd, "Pending.roc" });
    defer allocator.free(pending_path);
    var env = try BuildEnv.init(allocator, .single_threaded, 1, roc_target.RocTarget.detectNative(), cwd, testing.io, .lss);
    defer env.deinit();
    env.setWatchInputTracking(true);
    const coord = try allocator.create(Coordinator);
    coord.* = try Coordinator.init(allocator, .single_threaded, 1, roc_target.RocTarget.detectNative(), env.builtin_modules, build_options.compiler_compatibility_id, null, env.filesystem, .lss);
    env.coordinator = coord;
    coord.setWatchInputTracking(true);
    const pkg = try coord.ensurePackage("pkg", cwd);
    const missing = try pkg.ensureModule(allocator, "Missing", missing_path);
    const pending = try pkg.ensureModule(allocator, "Pending", pending_path);
    pkg.remaining_modules = 2;
    coord.total_remaining = 2;
    try coord.enqueueParseTask(pkg.name, missing);
    try coord.enqueueParseTask(pkg.name, pending);
    try coord.start();
    try testing.expectError(error.FileNotFound, coord.coordinatorLoop());
    try testing.expectEqual(.consumed, pkg.getModule(missing).?.source_input_consumption);
    try testing.expectEqual(.pending, pkg.getModule(pending).?.source_input_consumption);
    const inputs = try env.collectWatchInputStates();
    defer env.freeWatchInputStates(inputs);
    try testing.expectEqual(@as(usize, 1), inputs.len);
    try testing.expectEqualStrings(missing_path, inputs[0].path);
    try testing.expect(inputs[0].state == .missing);
}

test "ROC-12252 local resolution failure exports repair inputs" {
    const testing = std.testing;
    const allocator = testing.allocator;
    var tmp = testing.tmpDir(.{});
    defer tmp.cleanup();
    const cwd = try tmp.dir.realPathFileAlloc(testing.io, ".", allocator);
    defer allocator.free(cwd);
    const main = try std.fs.path.join(allocator, &.{ cwd, "main.roc" });
    defer allocator.free(main);
    const dep = try std.fs.path.join(allocator, &.{ cwd, "missing", "main.roc" });
    defer allocator.free(dep);
    try tmp.dir.writeFile(testing.io, .{ .sub_path = "main.roc", .data = "package [] { dep: \"./missing/main.roc\" }\n" });
    var env = try BuildEnv.init(allocator, .single_threaded, 1, roc_target.RocTarget.detectNative(), cwd, testing.io, .lss);
    defer env.deinit();
    env.setWatchInputTracking(true);
    try testing.expectError(error.InvalidDependency, env.discoverDependencies(main));
    const inputs = try env.collectWatchInputStates();
    defer env.freeWatchInputStates(inputs);
    for (inputs) |input| {
        if (std.mem.eql(u8, input.path, dep)) {
            try testing.expect(input.state == .missing);
            return;
        }
    }
    return error.MissingRepairInput;
}

test "ROC-12252 invalid local package and platform export raw repair states" {
    const testing = std.testing;
    const allocator = testing.allocator;
    inline for (.{ "", "platform " }) |modifier| {
        var tmp = testing.tmpDir(.{});
        defer tmp.cleanup();
        const cwd = try tmp.dir.realPathFileAlloc(testing.io, ".", allocator);
        defer allocator.free(cwd);
        const main = try std.fs.path.join(allocator, &.{ cwd, "main.roc" });
        defer allocator.free(main);
        const dep = try std.fs.path.join(allocator, &.{ cwd, "dep.roc" });
        defer allocator.free(dep);
        const source = "package [] { dep: " ++ modifier ++ "\"./dep.roc\" }\n";
        const invalid = "package [\r\n";
        try tmp.dir.writeFile(testing.io, .{ .sub_path = "main.roc", .data = source });
        try tmp.dir.writeFile(testing.io, .{ .sub_path = "dep.roc", .data = invalid });
        var env = try BuildEnv.init(allocator, .single_threaded, 1, roc_target.RocTarget.detectNative(), cwd, testing.io, .lss);
        defer env.deinit();
        env.setWatchInputTracking(true);
        try testing.expectError(error.InvalidDependency, env.discoverDependencies(main));
        const inputs = try env.collectWatchInputStates();
        defer env.freeWatchInputStates(inputs);
        var found = false;
        for (inputs) |input| {
            if (std.mem.eql(u8, input.path, dep)) {
                try testing.expect(std.meta.eql(input.state, watch_inputs.fileState(base.SourceDigest.of(invalid))));
                found = true;
            }
        }
        try testing.expect(found);
    }
}

test "ROC-12252 resolved header mutation preserves consumed provenance" {
    const testing = std.testing;
    const allocator = testing.allocator;
    var tmp = testing.tmpDir(.{});
    defer tmp.cleanup();
    const cwd = try tmp.dir.realPathFileAlloc(testing.io, ".", allocator);
    defer allocator.free(cwd);
    const main = try std.fs.path.join(allocator, &.{ cwd, "main.roc" });
    defer allocator.free(main);
    const dep = try std.fs.path.join(allocator, &.{ cwd, "dep.roc" });
    defer allocator.free(dep);
    const before = "package [] {}\r\n";
    const after = "package [] {}\n";
    try tmp.dir.writeFile(testing.io, .{ .sub_path = "main.roc", .data = "package [] { dep: \"./dep.roc\" }\n" });
    try tmp.dir.writeFile(testing.io, .{ .sub_path = "dep.roc", .data = before });
    const Mutation = struct {
        dir: std.Io.Dir,
        called: bool = false,
        fn call(ctx: *anyopaque) Allocator.Error!void {
            const self: *@This() = @ptrCast(@alignCast(ctx));
            self.dir.writeFile(testing.io, .{ .sub_path = "dep.roc", .data = after }) catch return;
            self.called = true;
        }
    };
    var mutation = Mutation{ .dir = tmp.dir };
    var env = try BuildEnv.init(allocator, .single_threaded, 1, roc_target.RocTarget.detectNative(), cwd, testing.io, .lss);
    defer env.deinit();
    env.setWatchInputTracking(true);
    env.after_resolution = .{ .ctx = &mutation, .call = Mutation.call };
    try env.discoverDependencies(main);
    try testing.expect(mutation.called);
    const inputs = try env.collectWatchInputStates();
    defer env.freeWatchInputStates(inputs);
    var saw_before = false;
    var saw_after = false;
    for (inputs) |input| {
        if (!std.mem.eql(u8, input.path, dep)) continue;
        saw_before = saw_before or std.meta.eql(input.state, watch_inputs.fileState(base.SourceDigest.of(before)));
        saw_after = saw_after or std.meta.eql(input.state, watch_inputs.fileState(base.SourceDigest.of(after)));
    }
    try testing.expect(saw_before);
    try testing.expect(saw_after);
}

fn expectRecordedWatchInput(env: *BuildEnv, path: []const u8, expected: watch_inputs.State) !void {
    const inputs = try env.collectWatchInputStates();
    defer env.freeWatchInputStates(inputs);
    for (inputs) |input| {
        if (std.mem.eql(u8, input.path, path) and std.meta.eql(input.state, expected)) return;
    }
    return error.MissingRepairInput;
}

test "ROC-12252 selected owner with invalid header retains consumed state" {
    const testing = std.testing;
    const allocator = testing.allocator;
    var tmp = testing.tmpDir(.{});
    defer tmp.cleanup();
    const cwd = try tmp.dir.realPathFileAlloc(testing.io, ".", allocator);
    defer allocator.free(cwd);
    const main = try std.fs.path.join(allocator, &.{ cwd, "main.roc" });
    defer allocator.free(main);
    const helper = try std.fs.path.join(allocator, &.{ cwd, "Helper.roc" });
    defer allocator.free(helper);
    const broken = "package [\r\n";
    try tmp.dir.writeFile(testing.io, .{ .sub_path = "main.roc", .data = broken });
    try tmp.dir.writeFile(testing.io, .{ .sub_path = "Helper.roc", .data = "module [x]\nx = 1\n" });
    // Cover both ancestor-walk discovery and an explicit preferred main.
    for ([_]?[]const u8{ null, main }) |preferred| {
        var env = try BuildEnv.init(allocator, .single_threaded, 1, roc_target.RocTarget.detectNative(), cwd, testing.io, .lss);
        defer env.deinit();
        env.setWatchInputTracking(true);
        try testing.expectError(error.UnsupportedHeader, env.discoverResolvingMain(helper, preferred));
        try expectRecordedWatchInput(&env, main, watch_inputs.fileState(base.SourceDigest.of(broken)));
    }
}

test "ROC-12252 missing preferred owner records missing state" {
    const testing = std.testing;
    const allocator = testing.allocator;
    var tmp = testing.tmpDir(.{});
    defer tmp.cleanup();
    const cwd = try tmp.dir.realPathFileAlloc(testing.io, ".", allocator);
    defer allocator.free(cwd);
    const main = try std.fs.path.join(allocator, &.{ cwd, "main.roc" });
    defer allocator.free(main);
    const helper = try std.fs.path.join(allocator, &.{ cwd, "Helper.roc" });
    defer allocator.free(helper);
    try tmp.dir.writeFile(testing.io, .{ .sub_path = "Helper.roc", .data = "module [x]\nx = 1\n" });
    var env = try BuildEnv.init(allocator, .single_threaded, 1, roc_target.RocTarget.detectNative(), cwd, testing.io, .lss);
    defer env.deinit();
    env.setWatchInputTracking(true);
    try testing.expectError(error.FileNotFound, env.discoverResolvingMain(helper, main));
    try expectRecordedWatchInput(&env, main, .missing);
}

test "ROC-12252 rejected absolute platform path retains root consumed state" {
    const testing = std.testing;
    const allocator = testing.allocator;
    var tmp = testing.tmpDir(.{});
    defer tmp.cleanup();
    const cwd = try tmp.dir.realPathFileAlloc(testing.io, ".", allocator);
    defer allocator.free(cwd);
    const main = try std.fs.path.join(allocator, &.{ cwd, "main.roc" });
    defer allocator.free(main);
    const source = "app [main] { pf: platform \"/abs/platform.roc\" }\nmain = 1\n";
    try tmp.dir.writeFile(testing.io, .{ .sub_path = "main.roc", .data = source });
    var env = try BuildEnv.init(allocator, .single_threaded, 1, roc_target.RocTarget.detectNative(), cwd, testing.io, .lss);
    defer env.deinit();
    env.setWatchInputTracking(true);
    try testing.expectError(error.InvalidDependency, env.discoverDependencies(main));
    try expectRecordedWatchInput(&env, main, watch_inputs.fileState(base.SourceDigest.of(source)));
}

test "ROC-12252 materialization header failure retains both consumed states" {
    const testing = std.testing;
    const allocator = testing.allocator;
    var tmp = testing.tmpDir(.{});
    defer tmp.cleanup();
    const cwd = try tmp.dir.realPathFileAlloc(testing.io, ".", allocator);
    defer allocator.free(cwd);
    const main = try std.fs.path.join(allocator, &.{ cwd, "main.roc" });
    defer allocator.free(main);
    const dep = try std.fs.path.join(allocator, &.{ cwd, "dep.roc" });
    defer allocator.free(dep);
    const valid = "package [] {}\n";
    const invalid = "package [\n";
    try tmp.dir.writeFile(testing.io, .{ .sub_path = "main.roc", .data = "package [] { dep: \"./dep.roc\" }\n" });
    try tmp.dir.writeFile(testing.io, .{ .sub_path = "dep.roc", .data = valid });
    const Mutation = struct {
        dir: std.Io.Dir,
        data: ?[]const u8,
        failed: bool = false,
        fn call(ctx: *anyopaque) Allocator.Error!void {
            const self: *@This() = @ptrCast(@alignCast(ctx));
            if (self.data) |data| {
                self.dir.writeFile(testing.io, .{ .sub_path = "dep.roc", .data = data }) catch {
                    self.failed = true;
                };
            } else {
                self.dir.deleteFile(testing.io, "dep.roc") catch {
                    self.failed = true;
                };
            }
        }
    };
    // Mutate or delete `dep.roc` after resolution so materialization rereads a
    // broken or missing header.
    for ([_]?[]const u8{ invalid, null }) |replacement| {
        try tmp.dir.writeFile(testing.io, .{ .sub_path = "dep.roc", .data = valid });
        var mutation = Mutation{ .dir = tmp.dir, .data = replacement };
        var env = try BuildEnv.init(allocator, .single_threaded, 1, roc_target.RocTarget.detectNative(), cwd, testing.io, .lss);
        defer env.deinit();
        env.setWatchInputTracking(true);
        env.after_resolution = .{ .ctx = &mutation, .call = Mutation.call };
        const result = env.discoverDependencies(main);
        try testing.expect(!mutation.failed);
        if (replacement) |_| {
            try testing.expectError(error.UnsupportedHeader, result);
            try expectRecordedWatchInput(&env, dep, watch_inputs.fileState(base.SourceDigest.of(invalid)));
        } else {
            try testing.expectError(error.FileNotFound, result);
            try expectRecordedWatchInput(&env, dep, .missing);
        }
        try expectRecordedWatchInput(&env, dep, watch_inputs.fileState(base.SourceDigest.of(valid)));
    }
}

test "ROC-12252 negative workspace-owner probe records no watch input" {
    const testing = std.testing;
    const allocator = testing.allocator;
    var tmp = testing.tmpDir(.{});
    defer tmp.cleanup();
    try tmp.dir.createDir(testing.io, "sub", .default_dir);
    const sub = try tmp.dir.realPathFileAlloc(testing.io, "sub", allocator);
    defer allocator.free(sub);
    const helper = try std.fs.path.join(allocator, &.{ sub, "Helper.roc" });
    defer allocator.free(helper);
    try tmp.dir.writeFile(testing.io, .{ .sub_path = "sub/Helper.roc", .data = "module [x]\nx = 1\n" });
    var env = try BuildEnv.init(allocator, .single_threaded, 1, roc_target.RocTarget.detectNative(), sub, testing.io, .lss);
    defer env.deinit();
    env.setWatchInputTracking(true);
    try env.discoverResolvingMain(helper, null);
    const inputs = try env.collectWatchInputStates();
    defer env.freeWatchInputStates(inputs);
    for (inputs) |input| {
        try testing.expect(std.mem.eql(u8, std.fs.path.basename(input.path), "Helper.roc"));
    }
}

test "ROC-12252 untracked dependency resolution records no local root inputs" {
    const testing = std.testing;
    const allocator = testing.allocator;
    var tmp = testing.tmpDir(.{});
    defer tmp.cleanup();
    const cwd = try tmp.dir.realPathFileAlloc(testing.io, ".", allocator);
    defer allocator.free(cwd);
    const main = try std.fs.path.join(allocator, &.{ cwd, "main.roc" });
    defer allocator.free(main);
    try tmp.dir.writeFile(testing.io, .{ .sub_path = "main.roc", .data = "package [] { dep: \"./dep.roc\" }\n" });
    try tmp.dir.writeFile(testing.io, .{ .sub_path = "dep.roc", .data = "package [] {}\r\n" });
    var env = try BuildEnv.init(allocator, .single_threaded, 1, roc_target.RocTarget.detectNative(), cwd, testing.io, .lss);
    defer env.deinit();
    try env.discoverDependencies(main);
    try testing.expectEqual(@as(usize, 0), env.resolution_inputs.items.len);
}

test "ROC-12252 conflicting consumed states are retained" {
    const testing = std.testing;
    var env = try BuildEnv.init(testing.allocator, .single_threaded, 1, roc_target.RocTarget.detectNative(), "/", testing.io, .lss);
    defer env.deinit();
    env.setWatchInputTracking(true);
    const before = watch_inputs.fileState(base.SourceDigest.of("before\r\n"));
    const after = watch_inputs.fileState(base.SourceDigest.of("after\n"));
    try BuildEnv.observeResolutionInput(&env, "/pkg/main.roc", before);
    try BuildEnv.observeResolutionInput(&env, "/pkg/main.roc", after);
    try BuildEnv.observeResolutionInput(&env, "/pkg/main.roc", before);
    const inputs = try env.collectWatchInputStates();
    defer env.freeWatchInputStates(inputs);
    try testing.expectEqual(@as(usize, 2), inputs.len);
    try testing.expect(std.meta.eql(before, inputs[0].state));
    try testing.expect(std.meta.eql(after, inputs[1].state));
}

test "BuildEnv coordinator initialization releases every failed allocation" {
    var builtins = try BuiltinModules.init(std.testing.allocator, std.testing.io);
    defer builtins.deinit();
    try std.testing.checkAllAllocationFailures(std.testing.allocator, struct {
        fn run(allocator: Allocator, borrowed: *BuiltinModules) Allocator.Error!void {
            var env = BuildEnv.initBorrowingBuiltinModules(allocator, .single_threaded, 1, roc_target.RocTarget.detectNative(), ".", std.testing.io, borrowed, .lss);
            defer env.deinit();
            try env.initCoordinator();
        }
    }.run, .{&builtins});
}

test "hosted library slots agree with the checked platform for aliased nested targets" {
    const gpa = std.testing.allocator;
    const io = std.testing.io;
    var tmp = std.testing.tmpDir(.{});
    defer tmp.cleanup();
    try tmp.dir.createDir(io, "platform", .default_dir);
    try tmp.dir.writeFile(io, .{ .sub_path = "app.roc", .data =
        \\app [main!] { pf: platform "./platform/main.roc" }
        \\main! = || {}
    });
    try tmp.dir.writeFile(io, .{ .sub_path = "platform/Device.roc", .data =
        \\Device := [].{
        \\    number = |_| 42
        \\    Port := [].{
        \\        read! : {} => U8
        \\    }
        \\    write! : U8 => {}
        \\}
    });
    const app = try tmp.dir.realPathFileAlloc(io, "app.roc", gpa);
    defer gpa.free(app);
    try tmp.dir.writeFile(io, .{ .sub_path = "Probe.roc", .data =
        \\import pf.Device
        \\expect Device.number({}) == 42
    });
    const probe = try tmp.dir.realPathFileAlloc(io, "Probe.roc", gpa);
    defer gpa.free(probe);
    const cwd = std.fs.path.dirname(app).?;
    var builtins = try BuiltinModules.init(gpa, io);
    defer builtins.deinit();

    const read = "\"roc_in\": Driver.Port.read!";
    const write = "\"roc_out\": Driver.write!";
    for ([_][]const u8{ read ++ ", " ++ write, write ++ ", " ++ read }, 0..) |entries, pass| {
        const platform = try std.fmt.allocPrint(gpa,
            \\platform ""
            \\    requires {{ main! : () => {{}} }}
            \\    exposes [Driver as Device]
            \\    packages {{}}
            \\    provides {{ "roc_main": entry! }}
            \\    hosted {{ {s} }}
            \\
            \\import Device as Driver
            \\entry! = main!
        , .{entries});
        defer gpa.free(platform);
        try tmp.dir.writeFile(io, .{ .sub_path = "platform/main.roc", .data = platform });
        var env = BuildEnv.initBorrowingBuiltinModules(gpa, .single_threaded, 1, roc_target.RocTarget.detectNative(), cwd, io, &builtins, .boxy);
        defer env.deinit();
        try env.discoverDependencies(app);
        try env.compileDiscovered();
        const coord = env.coordinator.?;
        try std.testing.expect(!coord.hasUserErrors());
        const pkg = coord.getPackage(env.selected_platform_package_name.?).?;
        const device = pkg.getModule(pkg.getModuleId("Device").?).?.checkedArtifact().?;
        const checked_platform = env.getPlatformSemanticData().?.checked_artifact.?;
        var arena = std.heap.ArenaAllocator.init(gpa);
        defer arena.deinit();
        const expected = try @import("boxy_unit.zig").checkedHostedBindings(arena.allocator(), device, check.CheckedArtifact.importedView(checked_platform));
        var module_env = BuildEnv.initBorrowingBuiltinModules(gpa, .single_threaded, 1, roc_target.RocTarget.detectNative(), cwd, io, &builtins, .boxy);
        defer module_env.deinit();
        module_env.setEntryClosureOnly(true);
        try module_env.buildResolvingMain(probe, app);
        const module_coord = module_env.coordinator.?;
        try std.testing.expect(!module_coord.hasUserErrors());
        try std.testing.expect(module_env.getPlatformSemanticData() == null);
        const module_pkg = module_coord.getPackage(module_env.selected_platform_package_name.?).?;
        const module_device = module_pkg.getModule(module_pkg.getModuleId("Device").?).?.checkedArtifact().?;
        const actual = (try module_coord.libraryHostedBindings(module_device, arena.allocator())).?;
        try std.testing.expectEqual(@as(usize, 2), expected.len);
        try std.testing.expectEqual(expected.len, actual.len);
        for (expected, actual, 0..) |canonical, slot, index| {
            try std.testing.expectEqualStrings(if (pass == index) "roc_in" else "roc_out", slot.symbol);
            try std.testing.expectEqual(index, slot.dispatch_index);
            try std.testing.expectEqualDeep(canonical, slot);
        }
    }
}

test "BuildEnv collectWatchInputStates includes package root state" {
    const testing = std.testing;
    const allocator = testing.allocator;

    const cwd = try std.fs.path.resolve(allocator, &.{"."});
    defer allocator.free(cwd);

    var env = try BuildEnv.init(
        allocator,
        .single_threaded,
        1,
        roc_target.RocTarget.detectNative(),
        cwd,
        testing.io,
        .lss,
    );
    defer env.deinit();
    env.setWatchInputTracking(true);

    const root_hash = @as([32]u8, @splat(7));
    const key = try allocator.dupe(u8, "pkg");
    errdefer allocator.free(key);

    try env.packages.put(allocator, key, .{
        .name = try allocator.dupe(u8, "pkg"),
        .kind = .package,
        .root_file = try allocator.dupe(u8, "/test/pkg/main.roc"),
        .root_file_state = .{ .hash = root_hash },
        .root_dir = try allocator.dupe(u8, "/test/pkg"),
    });

    const inputs = try env.collectWatchInputStates();
    defer env.freeWatchInputStates(inputs);

    try testing.expectEqual(@as(usize, 1), inputs.len);
    try testing.expectEqualStrings("/test/pkg/main.roc", inputs[0].path);
    switch (inputs[0].state) {
        .hash => |hash| try testing.expectEqualSlices(u8, &root_hash, &hash),
        .missing, .unreadable => try testing.expect(false),
    }
}

test "BuildEnv collectWatchInputStates resolves file dependencies from module source dir override" {
    const testing = std.testing;
    const allocator = testing.allocator;

    var tmp = testing.tmpDir(.{});
    defer tmp.cleanup();

    const tmp_root = try tmp.dir.realPathFileAlloc(testing.io, ".", allocator);
    defer allocator.free(tmp_root);

    try tmp.dir.createDir(testing.io, "real-src", .default_dir);
    try tmp.dir.createDir(testing.io, "generated", .default_dir);

    const real_src_dir = try std.fs.path.join(allocator, &.{ tmp_root, "real-src" });
    defer allocator.free(real_src_dir);
    const generated_dir = try std.fs.path.join(allocator, &.{ tmp_root, "generated" });
    defer allocator.free(generated_dir);
    const generated_app_path = try std.fs.path.join(allocator, &.{ generated_dir, "app.roc" });
    defer allocator.free(generated_app_path);
    const expected_file_dep_path = try std.fs.path.resolve(allocator, &.{ real_src_dir, "data.txt" });
    defer allocator.free(expected_file_dep_path);

    var env = try BuildEnv.init(
        allocator,
        .single_threaded,
        1,
        roc_target.RocTarget.detectNative(),
        tmp_root,
        testing.io,
        .lss,
    );
    defer env.deinit();
    env.setWatchInputTracking(true);

    const package_key = try allocator.dupe(u8, "pkg");
    try env.packages.put(allocator, package_key, .{
        .name = try allocator.dupe(u8, "pkg"),
        .kind = .package,
        .root_file = try allocator.dupe(u8, generated_app_path),
        .root_file_state = .{ .hash = @as([32]u8, @splat(1)) },
        .root_dir = try allocator.dupe(u8, generated_dir),
    });

    const coord = try allocator.create(Coordinator);
    coord.* = try Coordinator.init(
        allocator,
        .single_threaded,
        1,
        roc_target.RocTarget.detectNative(),
        env.builtin_modules,
        compiler_identity.compatibilityId(),
        null,
        env.filesystem,
        .lss,
    );
    coord.setWatchInputTracking(true);
    env.coordinator = coord;

    const coord_pkg = try coord.ensurePackage("pkg", generated_dir);
    const coord_module_id = try coord_pkg.ensureModule(allocator, "App", generated_app_path);
    const coord_mod = &coord_pkg.modules.items[coord_module_id];
    coord_mod.source_dir_override = try allocator.dupe(u8, real_src_dir);
    coord_mod.source_input_consumption = .consumed;
    coord_mod.source_file_state = .{ .hash = @as([32]u8, @splat(2)) };
    try testing.expectEqualStrings(real_src_dir, coord_mod.canonicalSourceDir());

    const source = try allocator.dupe(u8, "main = 1\n");
    const module_env = try allocator.create(ModuleEnv);
    module_env.* = try ModuleEnv.init(allocator, source);
    try module_env.initCIRFields("App");
    const dep_idx = try module_env.recordFileDependency("data.txt", 0, 0);
    const dep_hash = @as([32]u8, @splat(3));
    module_env.setFileDependencyContentHash(dep_idx, dep_hash);
    coord_mod.semantic = .{ .module_env = module_env, .checked_artifact = null };

    const inputs = try env.collectWatchInputStates();
    defer env.freeWatchInputStates(inputs);

    var found_file_dep = false;
    for (inputs) |input| {
        if (!std.mem.eql(u8, input.path, expected_file_dep_path)) continue;
        found_file_dep = true;
        switch (input.state) {
            .hash => |hash| try testing.expectEqualSlices(u8, &dep_hash, &hash),
            .missing, .unreadable => try testing.expect(false),
        }
    }
    try testing.expect(found_file_dep);
}

test "BuildEnv header watch state hashes raw CRLF source bytes" {
    const testing = std.testing;
    const allocator = testing.allocator;

    var tmp = testing.tmpDir(.{});
    defer tmp.cleanup();

    const tmp_root = try tmp.dir.realPathFileAlloc(testing.io, ".", allocator);
    defer allocator.free(tmp_root);

    const source = "main = 1\r\n";
    try tmp.dir.writeFile(testing.io, .{ .sub_path = "main.roc", .data = source });

    const main_path = try std.fs.path.join(allocator, &.{ tmp_root, "main.roc" });
    defer allocator.free(main_path);

    var env = try BuildEnv.init(
        allocator,
        .single_threaded,
        1,
        roc_target.RocTarget.detectNative(),
        tmp_root,
        testing.io,
        .lss,
    );
    defer env.deinit();
    env.setWatchInputTracking(true);

    var header_info = try env.parseHeaderDeps(main_path, .local);
    defer header_info.deinit(allocator);

    const expected_hash = base.SourceDigest.of(source).bytes;
    switch (header_info.source_file_state orelse return error.ExpectedWatchInputState) {
        .hash => |hash| try testing.expectEqualSlices(u8, &expected_hash, &hash),
        .missing, .unreadable => try testing.expect(false),
    }
}

// OrderedSink buffers reports and emits them in a deterministic global order.
// - Sorting key: (min dependency depth from root app, then package and module names for internal sorting only)
// - Reporting: per-module report aggregation; file paths are provided by BuildEnv at sink time
/// OrderedSink provides deterministic, ordered emission of module reports across
/// the entire workspace. It ensures that reports are always emitted in a consistent
/// order based on (depth, module_name) regardless of the actual completion order.
///
/// Key design principles:
/// - Modules can complete in any order (due to parallelism)
/// - Reports are buffered until they can be emitted in the correct order
/// - Once a module's reports are drained, they cannot be modified
/// - Supports both streaming (during build) and batch (end of build) draining
///
/// Thread safety: All public methods are thread-safe via internal locking.
pub const OrderedSink = struct {
    const ModuleKey = struct {
        pkg: []const u8,
        module: []const u8,
    };

    const ModuleKeyContext = struct {
        // Bucket selector only; `eql` compares both names, so a collision on
        // these package-controlled names costs a probe.
        pub fn hash(_: @This(), key: ModuleKey) u64 {
            var h = std.hash.Wyhash.init(0);
            h.update(key.pkg);
            h.update(key.module);
            return h.final();
        }

        pub fn eql(_: @This(), a: ModuleKey, b: ModuleKey) bool {
            return std.mem.eql(u8, a.pkg, b.pkg) and std.mem.eql(u8, a.module, b.module);
        }
    };
    const Entry = struct {
        pkg_name: []const u8, // borrowed from BuildEnv.packages
        module_name: []const u8, // borrowed from Coordinator module state
        depth: u32, // min dependency depth, or `ModuleState.unreached_depth`
        reports: std.array_list.Managed(Report), // zero or more reports for this module
        ready: bool,
        emitted: bool,
    };

    gpa: Allocator,
    std_io: std.Io,
    lock: Mutex = Mutex.init,
    cond: ThreadCondition = ThreadCondition.init,

    // Ordered buffer and index
    entries: std.array_list.Managed(Entry),
    // Precomputed global order - indices into entries array
    order: std.array_list.Managed(usize),
    // Map (pkg, module) -> index in entries
    index: std.HashMap(ModuleKey, usize, ModuleKeyContext, 80),
    // Drain cursor into order[] for emitted entries
    // INVARIANT: drain_cursor tracks the position in order[] up to which all modules
    // have been emitted. Modules at order[0..drain_cursor] are guaranteed to be emitted.
    // Once a module is drained, its reports cannot be modified - any reports added after
    // draining will not be seen by subsequent drain operations. This ensures deterministic
    // ordering but means modules must complete all reporting before being marked as ready.
    drain_cursor: usize = 0,

    // Lifecycle
    pub fn init(gpa: Allocator) OrderedSink {
        return .{
            .gpa = gpa,
            .std_io = undefined,
            .entries = std.array_list.Managed(Entry).init(gpa),
            .order = std.array_list.Managed(usize).init(gpa),
            .index = std.HashMap(ModuleKey, usize, ModuleKeyContext, 80).init(gpa),
        };
    }

    pub fn deinit(self: *OrderedSink) void {
        // Free entries
        for (self.entries.items) |*e| {
            // pkg_name and module_name are borrowed, don't free
            // Deinit all reports for this module
            for (e.reports.items) |*rep| {
                rep.deinit();
            }
            e.reports.deinit();
        }
        self.entries.deinit();
        self.order.deinit();
        self.index.deinit();
    }

    // Build deterministic order once: caller provides package names, module names, and depths
    pub fn buildOrder(self: *OrderedSink, pkg_names: []const []const u8, module_names: []const []const u8, depths: []const u32) Allocator.Error!void {
        if (comptime trace_build) {
            std.debug.print("[SINK] buildOrder: {} modules\n", .{pkg_names.len});
        }
        try self.order.ensureTotalCapacity(pkg_names.len);
        try self.entries.ensureTotalCapacity(pkg_names.len);
        try self.index.ensureTotalCapacity(@as(u32, @intCast(pkg_names.len)));

        // Refresh order; allow pre-registered entries (from early emits) and update their metadata
        self.order.items.len = 0;

        var i: usize = 0;
        while (i < pkg_names.len) : (i += 1) {
            if (comptime trace_build) {
                std.debug.print("[SINK] buildOrder: checking pkg=\"{s}\" module=\"{s}\" depth={}\n", .{ pkg_names[i], module_names[i], depths[i] });
            }
            const key = ModuleKey{ .pkg = pkg_names[i], .module = module_names[i] };
            var entry_index: usize = undefined;
            if (self.index.get(key)) |idx| {
                if (comptime trace_build) {
                    std.debug.print("[SINK] buildOrder: found entry at idx={}, ready={} depth={}\n", .{ idx, self.entries.items[idx].ready, depths[i] });
                }
                entry_index = idx;
                // Update depth
                self.entries.items[entry_index].depth = depths[i];
            } else {
                // New entry
                entry_index = self.entries.items.len;
                const reports_list = std.array_list.Managed(Report).init(self.gpa);
                try self.entries.append(.{
                    .pkg_name = pkg_names[i],
                    .module_name = module_names[i],
                    .depth = depths[i],
                    .reports = reports_list,
                    .ready = false,
                    .emitted = false,
                });
                try self.index.put(key, entry_index);
            }
            // Add index to order
            try self.order.append(entry_index);
        }

        // Sort order array by (depth, name) via a simple stable sort (normalize case on Windows)
        const self_ptr = self;
        std.sort.block(usize, self.order.items, self_ptr, struct {
            fn lessIgnoreCase(a: []const u8, b: []const u8) bool {
                var idx: usize = 0;
                const min_len = if (a.len < b.len) a.len else b.len;
                while (idx < min_len) : (idx += 1) {
                    const ca = std.ascii.toLower(a[idx]);
                    const cb = std.ascii.toLower(b[idx]);
                    if (ca < cb) return true;
                    if (ca > cb) return false;
                }
                return a.len < b.len;
            }

            fn lt(ctx: *OrderedSink, a_idx: usize, b_idx: usize) bool {
                const ea = ctx.entries.items[a_idx];
                const eb = ctx.entries.items[b_idx];
                if (ea.depth != eb.depth) {
                    return ea.depth < eb.depth;
                }
                // Case-insensitive compare to be safe on Windows-like filesystems
                // First compare packages
                const pkg_cmp = lessIgnoreCase(ea.pkg_name, eb.pkg_name);
                if (pkg_cmp != lessIgnoreCase(eb.pkg_name, ea.pkg_name)) {
                    return pkg_cmp;
                }
                // Then compare modules
                return lessIgnoreCase(ea.module_name, eb.module_name);
            }
        }.lt);
    }

    // Emit with package and module names
    pub fn emitReport(self: *OrderedSink, pkg_name: []const u8, module_name: []const u8, report: Report) Allocator.Error!void {
        self.lock.lockUncancelable(self.std_io);
        defer self.lock.unlock(self.std_io);

        if (comptime trace_build) {
            std.debug.print("[SINK] emitReport: pkg=\"{s}\" module=\"{s}\" title=\"{s}\"\n", .{ pkg_name, module_name, report.title });
        }

        // Lookup entry; auto-register if needed so we can buffer before order is built
        const key = ModuleKey{ .pkg = pkg_name, .module = module_name };
        var entry_index: usize = undefined;
        if (self.index.get(key)) |idx| {
            if (comptime trace_build) {
                std.debug.print("[SINK] emitReport: found existing entry at idx={}\n", .{idx});
            }
            entry_index = idx;
        } else {
            entry_index = self.entries.items.len;
            const reports_list = std.array_list.Managed(Report).init(self.gpa);
            try self.entries.append(.{
                .pkg_name = pkg_name,
                .module_name = module_name,
                .depth = coordinator_mod.ModuleState.unreached_depth,
                .reports = reports_list,
                .ready = false,
                .emitted = false,
            });
            try self.index.put(key, entry_index);
            // Note: do not append to order here; buildOrder will populate and sort later
        }

        // Record report; take ownership by appending to per-module list
        try self.entries.items[entry_index].reports.append(report);
        self.entries.items[entry_index].ready = true;

        // Attempt ordered emission only if order has been built
        if (self.order.items.len > 0) self.tryEmitLocked();
    }

    // Attempt to emit entries in order prefix while next entries are ready (with locking).
    pub fn tryEmit(self: *OrderedSink) void {
        self.lock.lockUncancelable(self.std_io);
        defer self.lock.unlock(self.std_io);
        self.tryEmitLocked();
    }

    // Attempt to emit entries in order prefix while next entries are ready.
    fn tryEmitLocked(self: *OrderedSink) void {
        if (comptime trace_build) {
            std.debug.print("[SINK] tryEmitLocked: order.len={}\n", .{self.order.items.len});
        }
        var i: usize = 0;
        while (i < self.order.items.len) : (i += 1) {
            const entry_idx = self.order.items[i];
            const e = &self.entries.items[entry_idx];

            if (comptime trace_build) {
                std.debug.print("[SINK] tryEmitLocked: i={} entry_idx={} pkg={s} mod={s} ready={} emitted={}\n", .{ i, entry_idx, e.pkg_name, e.module_name, e.ready, e.emitted });
            }

            // Prefix gating: stop at first entry that is not yet ready and not yet emitted
            if (!e.ready and !e.emitted) {
                if (comptime trace_build) {
                    std.debug.print("[SINK] tryEmitLocked: breaking at i={} (not ready and not emitted)\n", .{i});
                }
                break;
            }

            // Skip already-emitted entries
            if (e.emitted) continue;

            // Emit this ready entry
            if (comptime trace_build) {
                std.debug.print("[SINK] tryEmitLocked: marking i={} as emitted\n", .{i});
            }
            e.emitted = true;
        }
        if (comptime trace_build) {
            std.debug.print("[SINK] tryEmitLocked: done, processed {} entries\n", .{i});
        }
    }
    pub const Drained = struct {
        pkg_name: []const u8,
        module_name: []const u8,
        reports: []Report,
    };

    pub fn drainEmitted(self: *OrderedSink, gpa: Allocator) Allocator.Error![]Drained {
        self.lock.lockUncancelable(self.std_io);
        defer self.lock.unlock(self.std_io);

        // Identify contiguous emitted prefix starting from current drain cursor
        var i: usize = self.drain_cursor;
        while (i < self.order.items.len) : (i += 1) {
            const entry_idx = self.order.items[i];
            const e = &self.entries.items[entry_idx];
            if (!e.emitted) break;
        }

        // Count only entries with reports (skip empty entries)
        var reports_count: usize = 0;
        {
            var k: usize = self.drain_cursor;
            while (k < i) : (k += 1) {
                const entry_idx = self.order.items[k];
                const e = &self.entries.items[entry_idx];
                if (e.reports.items.len > 0) {
                    reports_count += 1;
                }
            }
        }

        if (reports_count == 0) {
            self.drain_cursor = i;
            return try gpa.alloc(Drained, 0);
        }

        var out = try gpa.alloc(Drained, reports_count);
        var j: usize = 0;
        var k: usize = self.drain_cursor;
        while (k < i) : (k += 1) {
            const entry_idx = self.order.items[k];
            const e = &self.entries.items[entry_idx];

            // Skip entries with no reports
            if (e.reports.items.len == 0) {
                e.ready = false;
                e.emitted = false;
                continue;
            }

            // Move reports out; reset readiness for potential future appends
            const reps = e.reports.toOwnedSlice() catch {
                // Back out partially allocated results on failure
                var m: usize = 0;
                while (m < j) : (m += 1) {
                    for (out[m].reports) |*r| r.deinit();
                    gpa.free(out[m].reports);
                }
                gpa.free(out);
                return error.OutOfMemory;
            };

            out[j] = .{
                .pkg_name = e.pkg_name,
                .module_name = e.module_name,
                .reports = reps,
            };
            j += 1;

            // Reinitialize the reports ArrayList since toOwnedSlice() moved ownership
            e.reports = std.array_list.Managed(Report).init(self.gpa);
            e.ready = false;
            e.emitted = false;
        }

        self.drain_cursor = i;
        return out;
    }
};

test "issue 9737: logicalModuleToPath frees its scratch path exactly once on the PathOutsideWorkspace error path" {
    const gpa = std.testing.allocator;

    // logicalModuleToPath only reads `gpa` and `workspace_roots`, so a minimal BuildEnv
    // with just those fields set is enough to exercise it.
    var env: BuildEnv = undefined;
    env.gpa = gpa;
    env.workspace_roots = std.array_list.Managed([]const u8).init(gpa);
    defer env.workspace_roots.deinit();

    // No workspace roots are registered, so the resolved "<root>/Mod.roc" is
    // outside the workspace and logicalModuleToPath takes its error path. On that path
    // it must free its `with_ext` scratch allocation exactly once; freeing it a
    // second time is a double free that the testing allocator detects.
    try std.testing.expectError(error.PathOutsideWorkspace, env.logicalModuleToPath("/tmp/roc-issue-9737", "Mod"));
}

test "issue 12374: a workspace root keeps paths inside it however its directory was spelled" {
    const gpa = std.testing.allocator;

    // addWorkspaceRoot and logicalModuleToPath only read `gpa` and
    // `workspace_roots`, so a minimal BuildEnv with just those fields set is
    // enough to exercise them.
    var env: BuildEnv = undefined;
    env.gpa = gpa;
    env.workspace_roots = std.array_list.Managed([]const u8).init(gpa);
    defer {
        for (env.workspace_roots.items) |root| gpa.free(root);
        env.workspace_roots.deinit();
    }

    // A URL package's directory is registered as the cache root was spelled in
    // the environment joined with its hash. A doubled separator (or, on
    // Windows, a `/` inside a `\` path) is the same directory, and the
    // resolved module path inside it must count as inside the workspace.
    try env.addWorkspaceRoot("/roc-issue-12374//packages/hash");
    try std.testing.expectEqual(@as(usize, 1), env.workspace_roots.items.len);

    const module_path = try env.logicalModuleToPath("/roc-issue-12374/packages/hash", "Mod");
    defer gpa.free(module_path);
    const expected = try std.fs.path.resolve(gpa, &.{"/roc-issue-12374/packages/hash/Mod.roc"});
    defer gpa.free(expected);
    try std.testing.expectEqualStrings(expected, module_path);

    // Registering the same directory under another spelling adds nothing.
    try env.addWorkspaceRoot("/roc-issue-12374/packages//hash/");
    try std.testing.expectEqual(@as(usize, 1), env.workspace_roots.items.len);
}

// Regression test for https://github.com/roc-lang/roc/issues/11714
// `roc check` and `roc build` must reject an absolute platform path with the
// same report `roc run` produces.
test "discoverDependencies rejects absolute platform spec with Absolute Platform Path report" {
    const testing = std.testing;
    const allocator = testing.allocator;

    var tmp = testing.tmpDir(.{});
    defer tmp.cleanup();

    const tmp_root = try tmp.dir.realPathFileAlloc(testing.io, ".", allocator);
    defer allocator.free(tmp_root);

    // The platform file never needs to exist: discovery aborts before
    // resolution reads it.
    const platform_spec = try std.fs.path.join(allocator, &.{ tmp_root, "pf", "main.roc" });
    defer allocator.free(platform_spec);

    // Dependency sources are written without escape sequences, so a Windows
    // path is written with forward slashes, which Windows also accepts.
    const platform_spec_literal = try allocator.dupe(u8, platform_spec);
    defer allocator.free(platform_spec_literal);
    std.mem.replaceScalar(u8, platform_spec_literal, '\\', '/');

    const app_source = try std.fmt.allocPrint(
        allocator,
        "app [main!] {{ pf: platform \"{s}\" }}\n\nmain! = || {{}}\n",
        .{platform_spec_literal},
    );
    defer allocator.free(app_source);
    try tmp.dir.writeFile(testing.io, .{ .sub_path = "app.roc", .data = app_source });

    const app_path = try std.fs.path.join(allocator, &.{ tmp_root, "app.roc" });
    defer allocator.free(app_path);

    var env = try BuildEnv.init(
        allocator,
        .single_threaded,
        1,
        roc_target.RocTarget.detectNative(),
        tmp_root,
        testing.io,
        .lss,
    );
    defer env.deinit();

    try testing.expectError(error.InvalidDependency, env.discoverDependencies(app_path));

    const drained = try env.drainReports();
    defer env.freeDrainedReports(drained);

    var found = false;
    for (drained) |mod| {
        for (mod.reports) |report| {
            if (std.mem.eql(u8, report.title, "Absolute Platform Path")) {
                try testing.expectEqual(reporting.Severity.runtime_error, report.severity);
                found = true;
            }
        }
    }
    try testing.expect(found);
}

test "findPackageForModulePath deterministically selects nested package over outer package root_dir" {
    const gpa = std.testing.allocator;

    var coord: coordinator_mod.Coordinator = undefined;
    coord.packages = std.StringHashMap(*coordinator_mod.PackageState).init(gpa);
    defer coord.packages.deinit();
    coord.app_package_name = null;

    var pkg_app = coordinator_mod.PackageState.init(gpa, try gpa.dupe(u8, "app"), try gpa.dupe(u8, "/workspace"), null);
    defer pkg_app.deinit(gpa);
    var pkg_b = coordinator_mod.PackageState.init(gpa, try gpa.dupe(u8, "pkg_b"), try gpa.dupe(u8, "/workspace/pkg_b"), null);
    defer pkg_b.deinit(gpa);

    try coord.packages.put("app", &pkg_app);
    try coord.packages.put("pkg_b", &pkg_b);

    var env: BuildEnv = undefined;
    env.gpa = gpa;
    env.coordinator = &coord;
    env.discovered_pkg_name = null;

    // Exact nested file matches the more specific package, not the outer workspace package
    const nested_pkg = env.findPackageForModulePath("/workspace/pkg_b/ModB.roc");
    try std.testing.expect(nested_pkg != null);
    try std.testing.expectEqualStrings("pkg_b", nested_pkg.?.name);

    // Top-level workspace file matches the outer package
    const app_pkg = env.findPackageForModulePath("/workspace/Main.roc");
    try std.testing.expect(app_pkg != null);
    try std.testing.expectEqualStrings("app", app_pkg.?.name);

    // Partial directory name match on same prefix (e.g. /workspace/pkg_bad vs /workspace/pkg_b) matches /workspace, not pkg_b
    const sibling_pkg = env.findPackageForModulePath("/workspace/pkg_bad/Mod.roc");
    try std.testing.expect(sibling_pkg != null);
    try std.testing.expectEqualStrings("app", sibling_pkg.?.name);

    // Unowned document path returns null (never guesses or falls back to root/app package)
    env.discovered_pkg_name = "app";
    coord.app_package_name = "app";
    const unowned_pkg = env.findPackageForModulePath("/unrelated/path/Doc.roc");
    try std.testing.expect(unowned_pkg == null);
}

test "findModuleByQualifiedNameInPackage strictly preserves shorthand identity and does not cross namespaces" {
    const gpa = std.testing.allocator;

    var coord: coordinator_mod.Coordinator = undefined;
    coord.packages = std.StringHashMap(*coordinator_mod.PackageState).init(gpa);
    defer coord.packages.deinit();
    coord.app_package_name = null;

    var pkg_app = coordinator_mod.PackageState.init(gpa, try gpa.dupe(u8, "app"), try gpa.dupe(u8, "/workspace"), null);
    defer pkg_app.deinit(gpa);
    var pkg_dep = coordinator_mod.PackageState.init(gpa, try gpa.dupe(u8, "dep_pkg"), try gpa.dupe(u8, "/workspace/dep"), null);
    defer pkg_dep.deinit(gpa);

    // App has shorthand "dep" -> "dep_pkg"
    try pkg_app.shorthands.put(try gpa.dupe(u8, "dep"), try gpa.dupe(u8, "dep_pkg"));

    // App also has a hierarchical module named "dep.Missing"
    _ = try pkg_app.ensureModule(gpa, "dep.Missing", "/workspace/dep_Missing.roc");

    // dep_pkg has module "RealModule" (but not "Missing")
    _ = try pkg_dep.ensureModule(gpa, "RealModule", "/workspace/dep/RealModule.roc");

    try coord.packages.put("app", &pkg_app);
    try coord.packages.put("dep_pkg", &pkg_dep);

    var env: BuildEnv = undefined;
    env.gpa = gpa;
    env.coordinator = &coord;
    env.discovered_pkg_name = null;

    // 1. Dotted name with declared shorthand resolves in target package
    const mod_res = env.findModuleByQualifiedNameInPackage(&pkg_app, "dep.RealModule");
    try std.testing.expect(mod_res != null);
    try std.testing.expectEqualStrings("RealModule", mod_res.?.name);

    // 2. Dotted name with declared shorthand where target package misses module does NOT fall through to hierarchical module "dep.Missing"
    const missing_res = env.findModuleByQualifiedNameInPackage(&pkg_app, "dep.Missing");
    try std.testing.expect(missing_res == null);

    // 3. Dotted name with undeclared qualifier does NOT resolve against foreign canonical packages
    var pkg_other = coordinator_mod.PackageState.init(gpa, try gpa.dupe(u8, "foreign"), try gpa.dupe(u8, "/workspace/foreign"), null);
    defer pkg_other.deinit(gpa);
    _ = try pkg_other.ensureModule(gpa, "Mod", "/workspace/foreign/Mod.roc");
    try coord.packages.put("foreign", &pkg_other);

    const foreign_res = env.findModuleByQualifiedNameInPackage(&pkg_app, "foreign.Mod");
    try std.testing.expect(foreign_res == null);

    // 4. Null importing package context returns null (never guesses or falls back to root/app package)
    env.discovered_pkg_name = "app";
    coord.app_package_name = "app";
    const null_pkg_res = env.findModuleByQualifiedNameInPackage(null, "dep.RealModule");
    try std.testing.expect(null_pkg_res == null);
}

/// Environment for the empty-variable cache tests: every cache variable is
/// set but empty, except HOME.
fn emptyCacheEnvVar(_: ?*anyopaque, _: std.Io, key: []const u8, allocator: Allocator) CoreCtx.GetEnvVarError![]u8 {
    if (std.mem.eql(u8, key, "HOME")) return allocator.dupe(u8, "/home/user");
    return allocator.dupe(u8, "");
}

test "packagesCacheDir treats empty environment variables as unset" {
    if (comptime builtin.os.tag == .windows) return error.SkipZigTest;
    var arena = std.heap.ArenaAllocator.init(std.testing.allocator);
    defer arena.deinit();
    var ctx = CoreCtx.testing(std.testing.allocator, arena.allocator());
    ctx.vtable.getEnvVar = &emptyCacheEnvVar;
    const dir = try packagesCacheDir(ctx, arena.allocator());
    try std.testing.expectEqualStrings("/home/user/.cache/roc/packages", dir);
}

/// Environment for the relative-path cache test: `XDG_CACHE_HOME` is relative
/// and HOME names a usable directory.
fn relativeXdgEnvVar(_: ?*anyopaque, _: std.Io, key: []const u8, allocator: Allocator) CoreCtx.GetEnvVarError![]u8 {
    if (std.mem.eql(u8, key, "HOME")) return allocator.dupe(u8, "/home/user");
    if (std.mem.eql(u8, key, cache_config.xdg_cache_home_env_var)) return allocator.dupe(u8, "relcache");
    return error.EnvironmentVariableMissing;
}

test "packagesCacheDir rejects a relative XDG_CACHE_HOME" {
    var ctx = CoreCtx.testing(std.testing.allocator, std.testing.allocator);
    ctx.vtable.getEnvVar = &relativeXdgEnvVar;
    try std.testing.expectError(error.RelativeXdgCacheHome, packagesCacheDir(ctx, std.testing.allocator));
}
