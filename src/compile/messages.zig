//! Message types for the actor-based compilation model.
//!
//! This module defines the messages passed between the coordinator and worker threads.
//! The actor model eliminates races by design:
//! - Workers receive immutable inputs via tasks
//! - Workers send results back via a channel
//! - Only the coordinator mutates state

const std = @import("std");
const base = @import("base");
const can = @import("can");
const check = @import("check");
const parse = @import("parse");
const reporting = @import("reporting");
const watch_inputs = @import("watch_inputs.zig");

const ModuleEnv = can.ModuleEnv;
const CheckedArtifact = check.CheckedArtifact;
const Report = reporting.Report;
const AST = parse.AST;
const Allocator = std.mem.Allocator;

/// Module identifier - index into the modules list
pub const ModuleId = u32;

/// Information about a discovered local import during canonicalization
pub const DiscoveredLocalImport = struct {
    /// Exact source target used by canonicalization (e.g. "../Shared/Foo").
    import_name: []const u8,
    /// The single outcome lexical resolution selected for this import.
    target: Target,
    /// Source span of the import, for reports about it.
    region: base.Region,

    /// Lexical import resolution produces exactly one of these per import, so
    /// the coordinator never re-derives a rejected target from an absent entry.
    pub const Target = union(enum) {
        /// The import named a target inside this package's source root.
        resolved: Resolved,
        /// The import escaped the package source root. The parse worker already
        /// owns the user-facing report; the coordinator records the import as a
        /// rejected edge so canonicalization binds it as missing.
        rejected,
    };

    pub const Resolved = struct {
        /// Package-root-relative logical module path (e.g. "Shared/Foo").
        module_name: []const u8,
        /// The resolved filesystem path
        path: []const u8,
    };
};

/// Information about a discovered external import during canonicalization
pub const DiscoveredExternalImport = struct {
    /// The qualified import name (e.g., "pf.Stdout")
    import_name: []const u8,
    /// Source span of the import, for reports about it.
    region: base.Region,
};

/// The outcome import resolution selected for one import identity, passed into
/// canonicalization. Canonicalization consumes this outcome directly instead of
/// inferring a missing import from an absent entry: a package-qualified import
/// is resolved by the coordinator, so only the coordinator can say whether it
/// was accepted or rejected.
/// One import of a module being canonicalized or drained, with the outcome
/// import resolution selected for it. This is `can`'s own import-resolution
/// input type: the coordinator builds these once and the drain consumes them.
pub const CanonicalizeImport = can.ImportResolution.ResolvedImport;

/// A module source file that dependency discovery already read and parsed in
/// full, handed to that module's parse task so each such file is read and
/// parsed once per build.
///
/// Everything here is allocated with the allocator the coordinator's workers
/// use for module environments, so the parse task takes ownership exactly as if
/// it had produced these itself. The environment borrows its source, and its
/// display module name borrows `path`, until the parse task takes them over.
pub const DiscoveredParse = struct {
    /// Absolute path the source was read from; the module's coordinator path.
    path: []u8,
    module_env: *ModuleEnv,
    ast: *AST,
    source_file_state: ?watch_inputs.State,

    /// Free the parse, including the source it was read from.
    pub fn deinit(self: DiscoveredParse) void {
        const source = self.module_env.common.source;
        const allocator = self.releaseKeepingSource();
        if (source.len > 0) allocator.free(@constCast(source));
    }

    /// Free everything but the source, which the caller has taken over, and
    /// return the allocator that owns it.
    pub fn releaseKeepingSource(self: DiscoveredParse) Allocator {
        const allocator = self.module_env.gpa;
        self.ast.deinit();
        self.module_env.deinit();
        allocator.destroy(self.module_env);
        allocator.free(self.path);
        return allocator;
    }
};

/// Task to parse a module source file
pub const ParseTask = struct {
    /// Package this module belongs to
    package_name: []const u8,
    /// Module identifier within the package
    module_id: ModuleId,
    /// Human-readable module name
    module_name: []const u8,
    /// Filesystem path to the .roc file
    path: []const u8,
    /// Source-relative import base directory. Distinct from `dirname(path)` when
    /// the module is staged elsewhere (e.g. a default app written to a temp dir),
    /// so sibling imports resolve against the user's original directory.
    source_dir: []const u8,
    /// Package source root used for leading `/` and parent-bound checks.
    package_root: []const u8,
    /// Compiler role for this source module
    module_role: ModuleEnv.ModuleRole,
    /// Dependency depth from root, or `ModuleState.unreached_depth`
    depth: u32,
    /// Post-canonicalization validation this module receives. A
    /// canonicalization input, so the parse task's cache probe keys on it.
    validation: can.Can.Validation,
    /// Which top-level `expect`s record their intermediate values. A
    /// canonicalization input, so the parse task's cache probe keys on it.
    expect_diagrams: ModuleEnv.ExpectDiagrams,
    /// Whether checking records what the module's derived methods need. The
    /// canonicalized module carries it, so the parse task's cache probe keys
    /// on it.
    derived_needs_recording: ModuleEnv.DerivedNeedsRecording,
    /// True only for the module the compiler was pointed at. A
    /// canonicalization input, so the parse task's cache probe keys on it.
    /// See `Can.ModuleInitContext.is_entry_module`.
    is_entry_module: bool,
    /// This module's source as dependency discovery already parsed it, which
    /// the task owns and uses in place of reading and parsing `path`.
    discovered: ?DiscoveredParse = null,
};

/// Task to canonicalize a parsed module
pub const CanonicalizeTask = struct {
    /// Package this module belongs to
    package_name: []const u8,
    /// Module identifier within the package
    module_id: ModuleId,
    /// Human-readable module name
    module_name: []const u8,
    /// Filesystem path (for diagnostics)
    path: []const u8,
    /// Source-relative base directory this module's `import "path" as name`
    /// file imports resolve against.
    source_dir: []const u8,
    /// Dependency depth, or `ModuleState.unreached_depth`
    depth: u32,
    /// Module environment borrowed from the coordinator
    module_env: *ModuleEnv,
    /// Cached AST from parsing (ownership transferred)
    cached_ast: *AST,
    /// Post-canonicalization validation this module receives.
    validation: can.Can.Validation,
    /// Which top-level `expect`s record their intermediate values.
    expect_diagrams: ModuleEnv.ExpectDiagrams,
    /// Whether checking records what the module's derived methods need.
    derived_needs_recording: ModuleEnv.DerivedNeedsRecording,
    /// True only for the module the compiler was pointed at. Gates the
    /// `default_app` classification, and with it the synthetic `echo!` hosted
    /// lambda, so a module inside a package cannot reach the host by defining
    /// `main!`. See `Can.ModuleInitContext.is_entry_module`.
    is_entry_module: bool,
    /// The canonicalized-module cache key the parse task computed and missed
    /// on. The entry this task stores is written under exactly that key, so a
    /// store can never disagree with the probe that preceded it.
    canonicalized_cache_key: [32]u8,
};

/// Task to type-check a canonicalized module
pub const TypeCheckTask = struct {
    typing_context: ?*@import("checked_cache_entry.zig").Context = null,
    /// Package this module belongs to
    package_name: []const u8,
    /// Module identifier within the package
    module_id: ModuleId,
    /// Human-readable module name
    module_name: []const u8,
    /// Filesystem path (for diagnostics)
    path: []const u8,
    /// Module environment borrowed from the coordinator
    module_env: *ModuleEnv,
    /// Imported module environments (read-only pointers to completed modules)
    imported_envs: []const *ModuleEnv,
    /// The modules in reach of the check, borrowed from the coordinator's
    /// module state.
    owner_envs: []const *const ModuleEnv,
    /// Which part of the check the task does.
    part: union(enum) {
        /// All of it: every import is completely checked.
        whole,
        /// Everything that reads imports only through their interfaces.
        bodies,
        /// What `bodies` left, once every import is completely checked. The
        /// task owns the check.
        finish: *@import("compile_package.zig").ModuleCheck,
    } = .whole,
    /// Each import's resolution outcome, which `can`'s import-resolution drain
    /// consumes to settle this module's deferred references before checking.
    deferred_imports: []const CanonicalizeImport,
    /// For a package or platform root, the public names its header exposes
    /// whose selected nested type the selected module does not define.
    missing_public_types: []const []const u8 = &.{},
    /// Published checked artifact keys for direct imports, keyed by typed-CIR module index
    imported_artifacts: []const CheckedArtifact.PublishImportArtifact,
    /// Published checked artifacts currently available for exact-key lookup during checking finalization
    available_artifacts: []const CheckedArtifact.ImportedModuleView,
    /// Platform requirement surface for app-root checking, carrying both the
    /// checker's input and the cache-identity component so the two can never
    /// be set independently.
    platform_requirements: ?PlatformRequirementSurface = null,
    /// Additional checked roots requested by package-level metadata.
    explicit_roots: []const CheckedArtifact.ExplicitRootRequestInput,
    /// How this module's compile-time roots are established. Decides whether
    /// an app root's entrypoint contract with its platform is enforced, and
    /// participates in the checked-artifact cache identity.
    validation: can.Can.Validation = .checking,
};

/// The platform root's requirement surface, borrowed from its completed
/// type check: the checked platform ModuleEnv (stable once the module is
/// Done), the cache-identity context derived from its published artifact,
/// and the platform path for diagnostics. The coordinator's stored surface
/// borrows all data; a worker-task copy additionally borrows its task-owned
/// owner-module slice, which the worker frees after checking.
pub const PlatformRequirementSurface = struct {
    env: *const ModuleEnv,
    /// Exact owner closure of the platform root whose requirement types are
    /// copied into the app. Populated on the worker-task copy of the surface.
    owner_modules: []const *const ModuleEnv = &.{},
    context: CheckedArtifact.PlatformRequirementContextKey,
    path: []const u8,

    pub fn checkerInput(self: *const PlatformRequirementSurface) check.Check.PlatformRequirementInput {
        return .{
            .env = self.env,
            .owner_modules = self.owner_modules,
            .path = self.path,
        };
    }
};

/// Task sent to workers - contains ALL inputs needed for the operation
pub const WorkerTask = union(enum) {
    /// Parse a source file into an AST
    parse: ParseTask,
    /// Canonicalize a parsed module into CIR
    canonicalize: CanonicalizeTask,
    /// Type-check a canonicalized module
    type_check: TypeCheckTask,
    /// A token of a post-check session with a task queued: the worker
    /// taking it runs a task of that session, if one is still queued, and
    /// delivers the completion to the session itself.
    post_check: *anyopaque,
};

/// Result of successfully parsing a module
pub const ParsedResult = struct {
    /// Package this module belongs to
    package_name: []const u8,
    /// Module identifier
    module_id: ModuleId,
    /// Module name
    module_name: []const u8,
    /// Path to the module file
    path: []const u8,
    /// Raw source file state consumed before line-ending normalization, when requested.
    source_file_state: ?watch_inputs.State,
    /// The parsed module environment (ownership returned to coordinator)
    module_env: *ModuleEnv,
    /// Cached AST for reuse in canonicalization (ownership returned)
    cached_ast: *AST,
    /// Discovered local imports (within the same package)
    discovered_local_imports: std.ArrayList(DiscoveredLocalImport),
    /// Discovered external imports (cross-package qualified imports)
    discovered_external_imports: std.ArrayList(DiscoveredExternalImport),
    /// Any reports generated during parsing
    reports: std.ArrayList(Report),
    /// Timing: nanoseconds spent parsing
    parse_ns: u64,
    /// The entry-module flag the parse task keyed its cache probe on. The
    /// canonicalize task receives exactly this value, so the key an entry is
    /// stored under and the flag canonicalization consumed always agree.
    is_entry_module: bool,
    /// The canonicalized-module cache key this module's source missed on.
    canonicalized_cache_key: [32]u8,
};

/// A module's source text, borrowed from the environment that owns it.
pub const SourceText = struct {
    text: []const u8,
    line_starts: []const u32,

    pub fn of(common: *const base.CommonEnv) SourceText {
        return .{ .text = common.source, .line_starts = common.line_starts.items() };
    }
};

/// The parse stage of a canonicalized-module cache hit: the reports and
/// discovered imports the entry's parse-stage record holds. The parse task
/// delivers it as soon as the record is read, before it relocates the
/// environment, so the coordinator registers the module's imports (and
/// schedules their parses) while the environment is still loading. The
/// coordinator handles it exactly like the reports and imports of a parse
/// result, and the task's own result follows it: a `canonicalized_cached`
/// result.
pub const CachedParseResult = struct {
    /// Package this module belongs to
    package_name: []const u8,
    /// Module identifier
    module_id: ModuleId,
    /// Module name
    module_name: []const u8,
    /// Discovered local imports (within the same package)
    discovered_local_imports: std.ArrayList(DiscoveredLocalImport),
    /// Discovered external imports (cross-package qualified imports)
    discovered_external_imports: std.ArrayList(DiscoveredExternalImport),
    /// The reports the parse stage produced, rendered from the entry's
    /// recorded tokenizer and parser diagnostics, then its rejected imports.
    reports: std.ArrayList(Report),
    /// Pre-normalization file state from the parse task's source read when the
    /// build tracks watch inputs. The coordinator registers imports from this
    /// message, so the module counts as consumed even if the build aborts
    /// before `canonicalized_cached` arrives.
    source_file_state: ?watch_inputs.State,
    /// The module's source, for reports about its imports. The task's own
    /// result owns the memory: the environment of a `canonicalized_cached`
    /// result, or the `UnfinishedLoad` of a `worker_oom` one. That result is
    /// always handled after this one.
    source: SourceText,
};

/// Result of a canonicalized-module cache hit: the parse task loaded this
/// module's canonicalization output instead of parsing and canonicalizing it.
/// Its `cached_parse` result came first; this one carries what a
/// canonicalized result would.
pub const CanonicalizedCachedResult = struct {
    /// Declared, readable header pin; validation version is a build input.
    has_source_version_pin: bool = false,
    /// Package this module belongs to
    package_name: []const u8,
    /// Module identifier
    module_id: ModuleId,
    /// Module name
    module_name: []const u8,
    /// Path to the module file
    path: []const u8,
    /// Raw source file state consumed before line-ending normalization, when requested.
    source_file_state: ?watch_inputs.State,
    /// The canonicalized module environment loaded from the cache (ownership returned)
    module_env: *ModuleEnv,
    /// The reports canonicalization produced, rendered from the loaded
    /// environment's own diagnostics.
    canonicalize_reports: std.ArrayList(Report),
};

/// Result of successfully canonicalizing a module
pub const CanonicalizedResult = struct {
    /// Declared, readable header pin; validation version is a build input.
    has_source_version_pin: bool = false,
    /// Package this module belongs to
    package_name: []const u8,
    /// Module identifier
    module_id: ModuleId,
    /// Module name
    module_name: []const u8,
    /// Path to the module file
    path: []const u8,
    /// The canonicalized module environment (ownership returned)
    module_env: *ModuleEnv,
    /// Discovered local imports (within the same package)
    discovered_local_imports: std.ArrayList(DiscoveredLocalImport),
    /// Discovered external imports (cross-package qualified imports)
    discovered_external_imports: std.ArrayList(DiscoveredExternalImport),
    /// Any reports generated during canonicalization
    reports: std.ArrayList(Report),
    /// Timing: nanoseconds spent canonicalizing
    canonicalize_ns: u64,
    /// Timing: nanoseconds spent on diagnostics
    canonicalize_diagnostics_ns: u64,
};

/// Worker-owned checked-module output transferred to the coordinator.
pub const TypeCheckedPublication = CheckedArtifact.CheckedModuleArtifact;

/// Result of successfully type-checking a module.
/// User diagnostics do not alter this outcome: import metadata is prepared
/// now or retained until platform/app relation construction. Selected roots
/// are evaluated when the coordinator finishes the checked program.
pub const OwnedSemanticModuleData = struct {
    typing_metadata: ?@import("checked_cache_entry.zig").Metadata = null,
    typing_reused: bool = false,
    /// The coordinator retains this input until it accepts the publication.
    module_env: *ModuleEnv,
    publication: TypeCheckedPublication,
    publication_owned: bool = true,
    pending_evaluation: ?*PendingEvaluationState = null,

    pub fn deinit(self: *OwnedSemanticModuleData) void {
        if (self.typing_metadata) |metadata| metadata.deinit(self.module_env.gpa);
        self.typing_metadata = null;
        if (self.pending_evaluation) |state| state.deinit();
        self.pending_evaluation = null;
        if (!self.publication_owned) return;
        self.publication.deinitRetainingModuleEnv(self.publication.canonical_names.allocator);
    }
};

/// A module being checked has published its interface, so its importers can
/// start. Its own check goes on.
pub const InterfaceReadyResult = struct {
    package_name: []const u8,
    module_id: ModuleId,
    module_name: []const u8,
};

/// A module's check up to what waits for its imports to be completely checked.
pub const BodiesCheckedResult = struct {
    package_name: []const u8,
    module_id: ModuleId,
    module_name: []const u8,
    /// Owned by the result until the coordinator takes it.
    module_check: ?*@import("compile_package.zig").ModuleCheck,
};

/// Result of successfully type-checking a module
pub const TypeCheckedResult = struct {
    /// Package this module belongs to
    package_name: []const u8,
    /// Module identifier
    module_id: ModuleId,
    /// Module name
    module_name: []const u8,
    /// Path to the module file
    path: []const u8,
    /// The type-checked semantic module data (ownership returned)
    semantic: *OwnedSemanticModuleData,
    /// Any reports generated during type checking
    reports: std.ArrayList(Report),
    checking_work: @import("compile_package.zig").CheckingWork = .{},
    /// Checking, restoration and publication time, excluding local CTFE.
    type_check_ns: u64,
    /// Timing: nanoseconds spent on diagnostics
    check_diagnostics_ns: u64,
};

/// Diagnostic ownership retained between checking and post-frontend evaluation.
pub const PendingEvaluationState = struct {
    allocator: Allocator,
    problems: check.problem.Store,
    import_mapping: @import("types").import_mapping.ImportMapping,
    imported_envs: []const *ModuleEnv,
    reported_problem_count: usize,
    /// How many of `problems` checking reported, and the snapshots and regions
    /// they render with, for the module's checked cache entry. Its problem
    /// columns are unused: the entry takes them from `problems`.
    checking: check.CheckedReports = .{},
    /// Owns `checking`'s columns when this compilation captured them; a
    /// reopened module borrows them from the entry it was loaded from.
    checking_arena: ?*@import("base").SingleThreadArena = null,

    pub fn deinit(self: *PendingEvaluationState) void {
        self.problems.deinit();
        self.import_mapping.deinit();
        self.allocator.free(self.imported_envs);
        if (self.checking_arena) |arena| {
            arena.deinit();
            self.allocator.destroy(arena);
        }
        self.allocator.destroy(self);
    }
};

/// Operational failures are returned to the coordinator, never module outcomes.
pub const SourceReadError = error{ AccessDenied, FileNotFound, IoError, StreamTooLong };
/// Errors which abort the compilation operation rather than a source module.
pub const WorkerOperationError = SourceReadError || @import("compile_package.zig").TypeCheckModuleError;
/// Allocation-free failure data returned through the worker result channel.
pub const WorkerOperationFailure = struct {
    package_name: []const u8,
    module_id: ModuleId,
    module_name: []const u8,
    /// The producer records the stage and exact error; reporting does not infer it.
    cause: union(enum) {
        read_source: SourceReadError,
        type_check: @import("compile_package.zig").TypeCheckModuleError,
    },
    source_file_state: ?watch_inputs.State = null,
};

/// Result when a worker stage ran out of memory. Carries just enough identity
/// to report which module was being processed; the coordinator turns this into
/// `error.OutOfMemory` and aborts the whole compilation rather than letting the
/// failure masquerade as an ordinary stage failure.
pub const WorkerOom = struct {
    /// Package this module belongs to
    package_name: []const u8,
    /// Module identifier
    module_id: ModuleId,
    /// Module name
    module_name: []const u8,
    /// Set when the task had already delivered a `cached_parse` result, which
    /// borrows this memory.
    unfinished_load: ?UnfinishedLoad = null,
};

/// The memory of a canonicalized-module cache hit whose environment could not
/// be completed.
pub const UnfinishedLoad = struct {
    /// Allocated everything here.
    allocator: Allocator,
    source: []const u8,
    entry: Entry,

    pub const Entry = union(enum) {
        /// The loaded cache entry, which no environment owns.
        bytes: ModuleEnv.LoadedEntry,
        /// The environment that owns the loaded cache entry.
        env: *ModuleEnv,
    };

    pub fn deinit(self: UnfinishedLoad) void {
        switch (self.entry) {
            .bytes => |entry| entry.release(entry.bytes, self.allocator),
            .env => |env| {
                env.deinit();
                self.allocator.destroy(env);
            },
        }
        if (self.source.len > 0) self.allocator.free(self.source);
    }
};

/// Result sent from workers - contains ALL outputs from the operation
pub const WorkerResult = union(enum) {
    /// Module was successfully parsed
    parsed: ParsedResult,
    /// The parse stage of a canonicalized-module cache hit, delivered before
    /// the task's own result
    cached_parse: CachedParseResult,
    /// Module was successfully canonicalized
    canonicalized: CanonicalizedResult,
    /// Module's canonicalization output was loaded from the canonicalized cache
    canonicalized_cached: CanonicalizedCachedResult,
    /// A module's importers can start, delivered while its check goes on
    interface_ready: InterfaceReadyResult,
    /// Module was checked except for what waits for its imports
    bodies_checked: BodiesCheckedResult,
    /// Module was successfully type-checked
    type_checked: TypeCheckedResult,
    /// A worker could not complete the compilation operation.
    operation_failed: WorkerOperationFailure,
    /// A worker stage ran out of memory
    worker_oom: WorkerOom,
    /// Something the frontend loop reacts to happened outside a task's
    /// result: a task of the module-object scheduler's session finished, or
    /// a worker ran out of memory (`Coordinator.worker_oom`). It carries
    /// nothing.
    wake,

    /// Release a result that shutdown prevented the coordinator from accepting.
    /// Parsed environments have no coordinator owner yet; later stages borrow
    /// the module's environment, and only their output allocations are released.
    pub fn discard(self: *WorkerResult, gpa: Allocator) void {
        switch (self.*) {
            .parsed => |r| {
                r.cached_ast.deinit();
                var storage: CheckedArtifact.ModuleEnvStorage = .{ .checked_source = r.module_env };
                storage.deinit();
            },
            .canonicalized_cached => |r| {
                var storage: CheckedArtifact.ModuleEnvStorage = .{ .checked_source = r.module_env };
                storage.deinit();
            },
            .cached_parse, .canonicalized, .interface_ready, .bodies_checked, .type_checked, .operation_failed, .worker_oom, .wake => {},
        }
        self.deinit(gpa);
    }

    /// Free any owned memory in the result
    pub fn deinit(self: *WorkerResult, gpa: Allocator) void {
        switch (self.*) {
            inline .parsed, .cached_parse, .canonicalized => |*r| {
                for (r.discovered_local_imports.items) |imp| {
                    gpa.free(imp.import_name);
                    switch (imp.target) {
                        .resolved => |resolved| {
                            gpa.free(resolved.module_name);
                            gpa.free(resolved.path);
                        },
                        .rejected => {},
                    }
                }
                r.discovered_local_imports.deinit(gpa);
                for (r.discovered_external_imports.items) |imp| {
                    gpa.free(imp.import_name);
                }
                r.discovered_external_imports.deinit(gpa);
                for (r.reports.items) |*rep| rep.deinit();
                r.reports.deinit(gpa);
            },
            .canonicalized_cached => |*r| {
                for (r.canonicalize_reports.items) |*rep| rep.deinit();
                r.canonicalize_reports.deinit(gpa);
            },
            .type_checked => |*r| {
                r.semantic.deinit();
                gpa.destroy(r.semantic);
                for (r.reports.items) |*rep| rep.deinit();
                r.reports.deinit(gpa);
            },
            .interface_ready => {},
            .bodies_checked => |*r| if (r.module_check) |module_check| module_check.abandon(),
            .operation_failed => {},
            .worker_oom => |r| if (r.unfinished_load) |load| load.deinit(),
            .wake => {},
        }
    }
};

// Compile-time size assertions to catch unexpected growth of message types.
// These types are copied between threads, so keeping them small is important
// for performance. If you need to add fields that would exceed these limits,
// consider using pointers instead.
comptime {
    // Operational errors must fit inside an existing successful result so
    // abort support never increases the payload copied for every worker task.
    if (@sizeOf(WorkerOperationFailure) > @sizeOf(ParsedResult) or
        @alignOf(WorkerOperationFailure) > @alignOf(ParsedResult))
    {
        @compileError("operational failure must not enlarge worker results");
    }
    const max_message_size = 512;
    if (@sizeOf(WorkerTask) > max_message_size) {
        @compileError("WorkerTask too large for efficient thread-safe copy");
    }
    if (@sizeOf(WorkerResult) > max_message_size) {
        @compileError("WorkerResult too large for efficient thread-safe copy");
    }
}
