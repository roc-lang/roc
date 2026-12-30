//! Stateless canonicalization, checking, and checked-artifact publication
//! operations used by the compilation coordinator and snapshot tooling.

const std = @import("std");
const base = @import("base");
const parse = @import("parse");
const can = @import("can");
const check = @import("check");
const eval = @import("eval");
const compiled_builtins = @import("compiled_builtins");

const Check = check.Check;
const CheckedArtifact = check.CheckedArtifact;
const CheckedModules = check.TypedCIR.Modules;
const Can = can.Can;
const ModuleEnv = can.ModuleEnv;
const AST = parse.AST;

/// Completed frontend work, counted at its execution sites independently of clocks.
pub const CheckingWork = struct {
    fresh_checks: u64 = 0,
    typing_hits: u64 = 0,
    artifact_hits: u64 = 0,
    publications: u64 = 0,
    /// checkFile includes checking-interface publication and sealing.
    fresh_check_ns: u64 = 0,
    /// Checked-artifact publication; the coordinator subtracts local CTFE.
    publication_ns: u64 = 0,
    /// Each publication step's time, recorded only under detailed timing.
    publication_steps: CheckedArtifact.PublicationTiming = .{},

    pub fn add(self: *CheckingWork, other: CheckingWork) void {
        inline for (@typeInfo(CheckingWork).@"struct".field_names) |field| {
            if (comptime std.mem.eql(u8, field, "publication_steps")) {
                self.publication_steps.add(other.publication_steps);
            } else {
                @field(self, field) += @field(other, field);
            }
        }
    }
};

const CheckingTimer = struct {
    const freestanding = @import("builtin").os.tag == .freestanding;
    started: if (freestanding) void else std.Io.Timestamp,

    fn start(io: std.Io) CheckingTimer {
        return .{ .started = if (freestanding) {} else std.Io.Timestamp.now(io, .awake) };
    }

    fn read(self: CheckingTimer, io: std.Io) u64 {
        if (comptime freestanding) return 0;
        return @intCast(@max(0, self.started.untilNow(io, .awake).nanoseconds));
    }
};
/// Deserialize BuiltinIndices from the binary data generated at build time
/// Timing information for different phases
pub const TimingInfo = struct {
    tokenize_parse_ns: u64 = 0,
    canonicalize_ns: u64 = 0,
    canonicalize_diagnostics_ns: u64 = 0,
    type_checking_ns: u64 = 0,
    checking_work: CheckingWork = .{},
    check_diagnostics_ns: u64 = 0,
    /// Compile-time evaluation run inside individual module checks, summed
    /// across the worker threads that ran those checks.
    module_compile_time_evaluation_ns: u64 = 0,
    /// Wall time of whole-program finalization, which runs after every module
    /// has been checked.
    program_finalization_ns: u64 = 0,
    /// Compile-time evaluation and shared lowering performed by whole-program
    /// finalization.
    compile_time_evaluation: eval.CompileTimeFinalization.TimingSnapshot = .{},
    /// Deterministic lowering and emission counters from all compile-time
    /// evaluation, whether run inside module checks or program finalization.
    compile_time_counters: eval.CompileTimeFinalization.TimingSnapshot = .{},
    /// The modules whose type checking took longest.
    slowest_type_checks: SlowestTypeChecks = .{},
};

/// One module's type-checking time: checking and checked-artifact
/// publication, excluding compile-time evaluation run inside the check.
/// The name is stored inline because the timing outlives the coordinator.
pub const ModuleTypeCheckTiming = struct {
    pub const max_name_len = 256;

    name_buf: [max_name_len]u8 = undefined,
    name_len: u16 = 0,
    /// Bytes of `name_buf` holding the package label.
    package_len: u16 = 0,
    ns: u64,

    /// `package.Module`, cut to `max_name_len` bytes.
    pub fn init(package: []const u8, module: []const u8, ns: u64) ModuleTypeCheckTiming {
        var result: ModuleTypeCheckTiming = .{ .ns = ns };
        const written = std.fmt.bufPrint(&result.name_buf, "{s}.{s}", .{ package, module }) catch |err| switch (err) {
            error.NoSpaceLeft => result.name_buf[0..],
        };
        result.name_len = @intCast(written.len);
        result.package_len = @intCast(@min(package.len, written.len));
        return result;
    }

    pub fn name(self: *const ModuleTypeCheckTiming) []const u8 {
        return self.name_buf[0..self.name_len];
    }

    /// The package label: a shorthand, or the identity of a package that has
    /// none, which for a local package is its path.
    pub fn packageLabel(self: *const ModuleTypeCheckTiming) []const u8 {
        return self.name_buf[0..self.package_len];
    }

    /// The module name, after the package label and its `.` separator.
    pub fn moduleName(self: *const ModuleTypeCheckTiming) []const u8 {
        return self.name_buf[@min(self.package_len + 1, self.name_len)..self.name_len];
    }
};

/// The `capacity` slowest module type checks, slowest first. Ties keep the
/// module that was offered first.
pub const SlowestTypeChecks = struct {
    pub const capacity = 10;

    items: [capacity]ModuleTypeCheckTiming = undefined,
    len: usize = 0,

    pub fn offer(self: *SlowestTypeChecks, package: []const u8, module: []const u8, ns: u64) void {
        var index = self.len;
        while (index > 0 and self.items[index - 1].ns < ns) index -= 1;
        if (index == capacity) return;
        const last = @min(self.len, capacity - 1);
        var shift = last;
        while (shift > index) : (shift -= 1) self.items[shift] = self.items[shift - 1];
        self.items[index] = .init(package, module, ns);
        self.len = last + 1;
    }

    pub fn slice(self: *const SlowestTypeChecks) []const ModuleTypeCheckTiming {
        return self.items[0..self.len];
    }
};

test "SlowestTypeChecks keeps the slowest modules in descending order" {
    var slowest: SlowestTypeChecks = .{};
    var ns: u64 = 0;
    while (ns < 2 * SlowestTypeChecks.capacity) : (ns += 1) {
        // Interleave fast and slow modules so insertion order is not sorted.
        const value = if (ns % 2 == 0) ns else 100 + ns;
        slowest.offer("pkg", "Mod", value);
    }
    const items = slowest.slice();
    try std.testing.expectEqual(@as(usize, SlowestTypeChecks.capacity), items.len);
    try std.testing.expectEqual(@as(u64, 119), items[0].ns);
    for (items[1..], items[0 .. items.len - 1]) |current, previous| {
        try std.testing.expect(current.ns <= previous.ns);
    }
    try std.testing.expectEqual(@as(u64, 101), items[items.len - 1].ns);
    try std.testing.expectEqualStrings("pkg.Mod", items[0].name());
}
const Allocator = std.mem.Allocator;

const CoreCtx = @import("ctx").CoreCtx;

/// Errors that can occur while publishing compile-time finalization results.
pub const PublishError = CheckedArtifact.CompileTimeFinalizer.Error;
/// Errors that can occur while type-checking a module.
pub const TypeCheckModuleError = Allocator.Error || PublishError || error{Internal};

/// Build CTFE finalization options from the package compiler context, for a
/// compilation whose compile-time roots `strategy`'s evaluator completes.
pub fn compileTimeFinalizationOptions(
    max_threads: usize,
    roc_ctx: *CoreCtx,
    timing: ?*eval.CompileTimeFinalization.Timing,
    strategy: base.SpecializationStrategy,
) eval.CompileTimeFinalization.Options {
    return .{
        .strategy = strategy,
        .max_threads = max_threads,
        .std_io = roc_ctx.std_io,
        .timing = timing,
        .stderr = .{
            .context = @ptrCast(roc_ctx),
            .write = writeCtfeStderr,
        },
    };
}

fn writeCtfeStderr(raw: ?*anyopaque, bytes: []const u8) void {
    const roc_ctx: *CoreCtx = @ptrCast(@alignCast(raw.?));
    roc_ctx.writeStderr(bytes) catch {};
}

// FileProvider was removed in favour of the unified Io abstraction (src/io/Io.zig).
// Callers that previously used FileProvider now use Io.readFile / Io.fileExists directly.

/// Build execution mode
pub const Mode = enum { single_threaded, multi_threaded };

/// Semantic facts retained for a checked module.
pub const SemanticModuleData = struct {
    env: *ModuleEnv,
    checked_artifact: ?*const CheckedArtifact.CheckedModuleArtifact,
};

/// Output of a module that completed successfully, which always includes its
/// checked artifact.
pub const CheckedModuleData = struct {
    env: *ModuleEnv,
    checked_artifact: *const CheckedArtifact.CheckedModuleArtifact,
};

const checked_cache_entry = @import("checked_cache_entry.zig");

/// Owned output from type checking before the coordinator takes publication.
pub const TypeCheckOutput = struct {
    checking_work: CheckingWork = .{},
    typing_metadata: ?checked_cache_entry.Metadata = null,
    typing_reused: bool = false,
    checker: Check,
    publication: CheckedArtifact.CheckedModuleArtifact,
    publication_owned: bool = true,

    pub fn deinit(self: *TypeCheckOutput) void {
        if (self.typing_metadata) |metadata| metadata.deinit(self.publication.canonical_names.allocator);
        if (self.publication_owned) self.publication.deinit(self.publication.canonical_names.allocator);
        self.checker.deinit();
    }

    pub fn takeCheckedArtifact(self: *TypeCheckOutput) CheckedArtifact.CheckedModuleArtifact {
        std.debug.assert(self.publication_owned);
        self.publication_owned = false;
        return self.publication;
    }
};

/// Owned output from checking a platform's requires surface.
pub const PlatformRequirementsCheckOutput = struct {
    checker: Check,

    pub fn deinit(self: *PlatformRequirementsCheckOutput) void {
        self.checker.deinit();
    }
};

/// Public `ArtifactPublicationInputs` declaration.
pub const ArtifactPublicationInputs = struct {
    builtin_artifact: CheckedArtifact.BuiltinArtifact,
    available_artifacts: []const CheckedArtifact.ImportedModuleView = &.{},
    relation_artifacts: []const CheckedArtifact.ImportedModuleView = &.{},
    platform_requirement_context: ?CheckedArtifact.PlatformRequirementContextKey = null,
    platform_app_relation: ?CheckedArtifact.PlatformAppRelation = null,
    explicit_roots: []const CheckedArtifact.ExplicitRootRequestInput = &.{},
    problem_store: ?*check.problem.Store = null,
    /// Waits on the published module's key slots.
    io: std.Io,
    ctfe_options: eval.CompileTimeFinalization.Options,
    evaluation_phase: @FieldType(CheckedArtifact.PublishInputs, "evaluation_phase") = .immediate,
    /// How this module's compile-time roots were established. Part of the
    /// checked-artifact cache identity. See `Can.Validation`.
    validation: Can.Validation = .checking,
    /// Receives each publication step's time under detailed timing.
    timing: ?*CheckedArtifact.PublicationTiming = null,
};

fn importedArtifactsCoverImportedEnvs(
    imported_envs: []const *ModuleEnv,
    imported_artifacts: []const CheckedArtifact.PublishImportArtifact,
) bool {
    for (imported_envs, 0..) |_, module_idx| {
        var found = false;
        for (imported_artifacts) |artifact| {
            if (artifact.module_idx == module_idx) {
                found = true;
                break;
            }
        }
        if (!found) return false;
    }
    return true;
}

/// For each module that has published its interface, the modules that
/// interface's types and aliases name, without the module itself.
pub const InterfaceOwners = struct {
    by_module: std.AutoHashMapUnmanaged(*const ModuleEnv, []const *const ModuleEnv) = .empty,

    pub fn deinit(self: *InterfaceOwners, allocator: Allocator) void {
        var lists = self.by_module.valueIterator();
        while (lists.next()) |named| allocator.free(named.*);
        self.by_module.deinit(allocator);
    }

    /// Record `env`, which was checked with `scope` in reach.
    pub fn record(self: *InterfaceOwners, allocator: Allocator, env: *const ModuleEnv, scope: []const *const ModuleEnv) Allocator.Error!void {
        const entry = try self.by_module.getOrPut(allocator, env);
        if (entry.found_existing) return;
        errdefer _ = self.by_module.remove(env);
        var reachable = std.AutoHashMap(base.ModuleIdentity.Hash, *const ModuleEnv).init(allocator);
        defer reachable.deinit();
        for (scope) |owner| {
            const known = try reachable.getOrPut(owner.contentIdentityHash().?.*);
            if (!known.found_existing) known.value_ptr.* = owner;
        }
        const interface = env.checking_dependency.interface.?;
        var named = std.ArrayList(*const ModuleEnv).empty;
        errdefer named.deinit(allocator);
        for (0..interface.identities.count()) |index| {
            const hash = interface.identityHash(@fromBackingInt(@intCast(index)));
            if (base.ModuleIdentity.eql(hash, env.contentIdentityHash().?)) continue;
            try named.append(allocator, reachable.get(hash.*) orelse
                base.invariant("module '{s}' published a type of a module it was not checked with", .{env.module_name}));
        }
        entry.value_ptr.* = try named.toOwnedSlice(allocator);
    }
};

/// The modules a module is checked with: its imports, and every module that
/// owns a type it can reach through them.
pub fn buildCheckOwnerEnvs(
    allocator: Allocator,
    imported_envs: []const *ModuleEnv,
    owners: *const InterfaceOwners,
    platform_requirements: ?Check.PlatformRequirementInput,
) Allocator.Error![]const *const ModuleEnv {
    var owner_envs = std.ArrayList(*const ModuleEnv).empty;
    errdefer owner_envs.deinit(allocator);

    for (imported_envs) |env| {
        try appendCheckOwnerEnvIfMissing(allocator, &owner_envs, env);
    }

    if (platform_requirements) |requirements| {
        try appendCheckOwnerEnvIfMissing(allocator, &owner_envs, requirements.env);
        for (requirements.owner_modules) |owner_env| {
            try appendCheckOwnerEnvIfMissing(allocator, &owner_envs, owner_env);
        }
    }

    var pending = std.ArrayList(*const ModuleEnv).empty;
    defer pending.deinit(allocator);
    var seen = std.AutoHashMap(*const ModuleEnv, void).init(allocator);
    defer seen.deinit();
    var next_import = imported_envs.len;
    while (next_import > 0) {
        next_import -= 1;
        try pending.append(allocator, imported_envs[next_import]);
    }
    while (pending.pop()) |env| {
        if (env.module_role == .builtin or (try seen.getOrPut(env)).found_existing) continue;
        const named = owners.by_module.get(env) orelse
            base.invariant("module '{s}' is imported before its interface is published", .{env.module_name});
        var next = named.len;
        while (next > 0) {
            next -= 1;
            try pending.append(allocator, named[next]);
        }
        for (named) |owner| try appendCheckOwnerEnvIfMissing(allocator, &owner_envs, owner);
    }

    return try owner_envs.toOwnedSlice(allocator);
}

fn appendCheckOwnerEnvIfMissing(
    allocator: Allocator,
    owner_envs: *std.ArrayList(*const ModuleEnv),
    module_env: *const ModuleEnv,
) Allocator.Error!void {
    for (owner_envs.items) |existing| {
        if (moduleEnvIdentitiesMatch(existing, module_env)) return;
    }
    try owner_envs.append(allocator, module_env);
}

/// Two owner envs are duplicates exactly when their deep content identities
/// match: byte-identical transitive module content is interchangeable as a
/// type owner. No name text participates.
fn moduleEnvIdentitiesMatch(a: *const ModuleEnv, b: *const ModuleEnv) bool {
    if (@intFromPtr(a) == @intFromPtr(b)) return true;
    const a_hash = a.contentIdentityHash() orelse return false;
    const b_hash = b.contentIdentityHash() orelse return false;
    return base.ModuleIdentity.eql(a_hash, b_hash);
}

/// Whether snapshot-tool canonicalization performs checking validation.
pub const SnapshotValidationMode = enum {
    none,
    checking,
};

/// Combined canonicalization and type checking function for snapshot tool
/// This ensures the SAME module_envs map is used for both phases
/// Snapshot-only type inspection must not publish post-check lowering input.
/// Checked-artifact publication owns compile-time evaluation for real builds.
/// IMPORTANT: The returned checker holds a pointer to module_envs_out, so caller must keep
/// module_envs_out alive until they're done using the checker (e.g., for type printing)
pub fn canonicalizeAndTypeCheckModule(
    roc_ctx: CoreCtx,
    gpa: Allocator,
    env: *ModuleEnv,
    parse_ast: *AST,
    builtin_module_env: *const ModuleEnv,
    builtin_indices: can.CIR.BuiltinIndices,
    imported_envs: []const *ModuleEnv,
    module_envs_out: *std.AutoHashMap(base.Ident.Idx, Can.AutoImportedType),
    source_dir: ?[]const u8,
    validation_mode: SnapshotValidationMode,
) Allocator.Error!Check {
    // Canonicalize
    var czer = try Can.initModule(roc_ctx, env, parse_ast, .{
        .builtin_types = .{
            .builtin_module_env = builtin_module_env,
            .builtin_indices = builtin_indices,
        },
        .is_entry_module = true,
    });
    try czer.canonicalizeFile();
    switch (validation_mode) {
        .none => {},
        .checking => try czer.validateForChecking(),
    }
    czer.deinit();

    // File imports depend on no other module, so they are read as soon as
    // canonicalization has recorded them.
    try can.resolveDeferredFileImports(env, .{ .read = .{ .ctx = roc_ctx, .source_dir = source_dir } });

    env.imports.clearResolvedModules();
    try env.imports.resolveImportsByExactModuleName(env, imported_envs);
    env.imports.markUnresolvedImportsFailedBeforeChecking();
    try can.resolveDeferredImports(env, .{
        .imports = .{ .resolved_store = imported_envs },
    });

    // Type check using the SAME module_envs_map
    const module_builtin_ctx: Check.BuiltinContext = .{
        .bool_stmt = builtin_indices.bool_type,
        .try_stmt = builtin_indices.try_type,
        .str_stmt = builtin_indices.str_type,
        .builtin_module = builtin_module_env,
        .builtin_indices = builtin_indices,
    };

    var checker = try Check.init(
        gpa,
        &env.types,
        env,
        imported_envs,
        module_envs_out,
        module_builtin_ctx,
    );
    checker.fixupTypeWriter();
    errdefer checker.deinit();

    try checker.checkFile();

    _ = try checker.problems.flushAllPendingStaticExhaustiveness();

    return checker;
}

/// Canonicalize one module of a package.
///
/// Canonicalization is a pure function of the module's own source, so this
/// reads no other module's environment: every reference through an import is
/// deferred to `can`'s import-resolution drain, which the type-check task runs
/// once the imports have completed.
pub fn canonicalizeModuleWithSiblings(
    roc_ctx: CoreCtx,
    env: *ModuleEnv,
    parse_ast: *AST,
    builtin_module_env: *const ModuleEnv,
    builtin_indices: can.CIR.BuiltinIndices,
    validation: Can.Validation,
    expect_diagrams: ModuleEnv.ExpectDiagrams,
    derived_needs_recording: ModuleEnv.DerivedNeedsRecording,
    is_entry_module: bool,
    source_pin_version: ?[]const u8,
) Allocator.Error!void {
    var czer = try Can.initModule(roc_ctx, env, parse_ast, .{
        .builtin_types = .{
            .builtin_module_env = builtin_module_env,
            .builtin_indices = builtin_indices,
        },
        .compiler_version = source_pin_version,
        .validation = validation,
        .expect_diagrams = expect_diagrams,
        .derived_needs_recording = derived_needs_recording,
        .is_entry_module = is_entry_module,
    });
    try czer.canonicalizeFile();
    try czer.runValidation();
    czer.deinit();
}

/// One module's check, which can stop between its bodies and its finish until
/// every module it imports is completely checked (design.md "Publishing An
/// Interface Early"). It never moves: its checker refers to it.
pub const ModuleCheck = struct {
    allocator: Allocator,
    env: *ModuleEnv,
    imported_envs: []const *ModuleEnv,
    checker: Check,
    module_envs: std.AutoHashMap(base.Ident.Idx, Can.AutoImportedType),
    /// How many diagnostics the module had before its imports were resolved,
    /// all of them already reported.
    reported_diagnostics: u32,
    work: CheckingWork = .{},
    typing_reused: bool = false,
    /// Time spent on it so far, over every task that worked on it.
    elapsed_ns: u64 = 0,

    pub const Inputs = struct {
        env: *ModuleEnv,
        builtin_module_env: *const ModuleEnv,
        /// Kept until the check is destroyed.
        imported_envs: []const *ModuleEnv,
        /// The modules in reach (`buildCheckOwnerEnvs`), kept until then too.
        owner_envs: []const *const ModuleEnv,
        platform_requirements: ?Check.PlatformRequirementInput,
        validation: Can.Validation,
        deferred_imports: can.ImportResolution.Imports,
        missing_public_types: []const []const u8,
        typing_context: ?*checked_cache_entry.Context,
        /// Told when the module's importers can start.
        interface_ready: ?InterfaceReady = null,
    };

    pub const InterfaceReady = struct {
        context: *anyopaque,
        notify: *const fn (*anyopaque) Allocator.Error!void,
    };

    /// Resolve a module's references into its imports, then check everything
    /// that reads imports only through their interfaces. The module is
    /// consumed from the coordinator's environment only by
    /// `finishModuleCheck`.
    pub fn start(allocator: Allocator, io: std.Io, inputs: Inputs) TypeCheckModuleError!*ModuleCheck {
        const env = inputs.env;
        const builtin_indices = compiled_builtins.builtinIndices(can.CIR);
        const reported_diagnostics = env.diagnosticCount();

        // Resolve this module's deferred references into its imports before
        // any checking reads them. The checked-module cache has already been
        // probed and missed.
        try can.resolveDeferredImports(env, .{
            .imports = inputs.deferred_imports,
            .reachable_envs = inputs.owner_envs,
            .missing_public_types = inputs.missing_public_types,
        });
        const restored = if (inputs.typing_context) |context| try checked_cache_entry.restoreTyping(context, env) else null;

        const self = try allocator.create(ModuleCheck);
        errdefer allocator.destroy(self);
        self.* = .{
            .allocator = allocator,
            .env = env,
            .imported_envs = inputs.imported_envs,
            .checker = undefined, // initialized below, at its final address
            .module_envs = std.AutoHashMap(base.Ident.Idx, Can.AutoImportedType).init(allocator),
            .reported_diagnostics = reported_diagnostics,
        };
        errdefer self.module_envs.deinit();
        self.checker = try Check.initWithOwnerModules(
            allocator,
            &env.types,
            env,
            inputs.imported_envs,
            inputs.owner_envs,
            &self.module_envs,
            .{
                .bool_stmt = builtin_indices.bool_type,
                .try_stmt = builtin_indices.try_type,
                .str_stmt = builtin_indices.str_type,
                .builtin_module = inputs.builtin_module_env,
                .builtin_indices = builtin_indices,
            },
        );
        errdefer self.checker.deinit();
        self.checker.platform_requirements = inputs.platform_requirements;
        self.checker.validation = inputs.validation;
        self.checker.fixupTypeWriter();

        if (restored) |metadata| {
            try metadata.install(&self.checker, &inputs.typing_context.?.scope);
            try env.types.seal();
            self.work.typing_hits += 1;
            self.typing_reused = true;
        } else {
            const timer = CheckingTimer.start(io);
            if (try self.checker.checkInterface()) {
                if (inputs.interface_ready) |observer| try observer.notify(observer.context);
            }
            try self.checker.checkBodies(false);
            self.work.fresh_check_ns = timer.read(io);
            self.work.fresh_checks += 1;
        }
        return self;
    }

    /// Destroy a check that will not finish, and the import list it holds.
    pub fn abandon(self: *ModuleCheck) void {
        self.allocator.free(self.imported_envs);
        self.destroy();
    }

    pub fn destroy(self: *ModuleCheck) void {
        self.checker.deinit();
        self.destroyShell();
    }

    /// Release everything but the checker, which has moved out.
    fn destroyShell(self: *ModuleCheck) void {
        self.module_envs.deinit();
        self.allocator.destroy(self);
    }
};

/// Finish a module's check and publish its checked artifact, once every module
/// it imports is completely checked. Consumes `module_check` on success.
/// `artifact_alloc` owns the published checked artifact.
pub fn finishModuleCheck(
    module_check: *ModuleCheck,
    artifact_alloc: Allocator,
    builtin_artifact: CheckedArtifact.ModuleId,
    imported_artifacts: []const CheckedArtifact.PublishImportArtifact,
    available_artifacts: []const CheckedArtifact.ImportedModuleView,
    platform_requirement_context: ?CheckedArtifact.PlatformRequirementContextKey,
    explicit_roots: []const CheckedArtifact.ExplicitRootRequestInput,
    validation: Can.Validation,
    io: std.Io,
    ctfe_options: eval.CompileTimeFinalization.Options,
    typing_context: ?*checked_cache_entry.Context,
    detailed_publication_timing: bool,
) TypeCheckModuleError!TypeCheckOutput {
    const env = module_check.env;
    const imported_envs = module_check.imported_envs;
    const checker = &module_check.checker;
    if (!module_check.typing_reused) {
        const timer = CheckingTimer.start(io);
        try checker.finishFile();
        module_check.work.fresh_check_ns += timer.read(io);
    }

    const typing_metadata = if (typing_context) |context|
        try checked_cache_entry.captureMetadata(artifact_alloc, checker, &context.scope)
    else
        null;
    errdefer if (typing_metadata) |metadata| metadata.deinit(artifact_alloc);

    if (!importedArtifactsCoverImportedEnvs(imported_envs, imported_artifacts)) {
        base.invariant("compile.finishModuleCheck received an imported module environment without its checked artifact", .{});
    }

    const publication_timer = CheckingTimer.start(io);
    const checked_artifact = try publishCheckedArtifactFromCheckedModule(
        artifact_alloc,
        env,
        imported_envs,
        imported_artifacts,
        .{
            .builtin_artifact = .{ .imported = builtin_artifact },
            .platform_requirement_context = platform_requirement_context,
            .platform_app_relation = null,
            .explicit_roots = explicit_roots,
            .available_artifacts = available_artifacts,
            .problem_store = &checker.problems,
            .io = io,
            .ctfe_options = ctfe_options,
            .evaluation_phase = .post_frontend,
            .validation = validation,
            .timing = if (detailed_publication_timing) &module_check.work.publication_steps else null,
        },
    );
    module_check.work.publication_ns = publication_timer.read(io);
    module_check.work.publications += 1;

    const output = TypeCheckOutput{
        .checking_work = module_check.work,
        .checker = checker.*,
        .publication = checked_artifact,
        .typing_metadata = typing_metadata,
        .typing_reused = module_check.typing_reused,
    };
    module_check.destroyShell();
    return output;
}

/// Publish a checked artifact whose module environment is owned by checked source.
pub fn publishCheckedArtifactFromCheckedModule(
    gpa: Allocator,
    env: *ModuleEnv,
    imported_envs: []const *ModuleEnv,
    imported_artifacts: []const CheckedArtifact.PublishImportArtifact,
    publication: ArtifactPublicationInputs,
) PublishError!CheckedArtifact.CheckedModuleArtifact {
    if (std.debug.runtime_safety and !env.types.isSealed()) {
        base.invariant("a checked artifact was published from a module whose type store checking never sealed", .{});
    }
    return publishCheckedArtifactFromCheckedModuleWithStorage(
        gpa,
        env,
        .{ .checked_source = env },
        imported_envs,
        imported_artifacts,
        publication,
    );
}

/// Publish a checked artifact with an explicit module-environment storage owner.
pub fn publishCheckedArtifactFromCheckedModuleWithStorage(
    gpa: Allocator,
    env: *ModuleEnv,
    module_env_storage: CheckedArtifact.ModuleEnvStorage,
    imported_envs: []const *ModuleEnv,
    imported_artifacts: []const CheckedArtifact.PublishImportArtifact,
    publication: ArtifactPublicationInputs,
) PublishError!CheckedArtifact.CheckedModuleArtifact {
    var clock = CheckedArtifact.PublicationClock.start(publication.io, publication.timing);
    var typed = try CheckedModules.initForRootModule(gpa, env, imported_envs);
    defer typed.modules.deinit();
    clock.lap(.typed_modules);
    return publishFromPrebuiltModules(gpa, &typed.modules, typed.module_idx, module_env_storage, imported_artifacts, publication);
}

/// Publish from an already-built `Modules` graph. The cache-key probe builds the
/// root graph to compute the key; on a miss the same graph is reused here instead of
/// rebuilding it (the build runs `prepareRuntimeEnv` over every env, so rebuilding is
/// real, redundant work).
pub fn publishFromPrebuiltModules(
    gpa: Allocator,
    modules: *const CheckedModules,
    module_idx: u32,
    module_env_storage: CheckedArtifact.ModuleEnvStorage,
    imported_artifacts: []const CheckedArtifact.PublishImportArtifact,
    publication: ArtifactPublicationInputs,
) PublishError!CheckedArtifact.CheckedModuleArtifact {
    var ctfe_options = publication.ctfe_options;
    return try CheckedArtifact.publishFromTypedModule(
        gpa,
        modules,
        module_idx,
        .{
            .module_env_storage = module_env_storage,
            .builtin_artifact = publication.builtin_artifact,
            .io = publication.io,
            .imports = imported_artifacts,
            .available_artifacts = publication.available_artifacts,
            .relation_artifacts = publication.relation_artifacts,
            .platform_requirement_context = publication.platform_requirement_context,
            .platform_app_relation = publication.platform_app_relation,
            .explicit_roots = publication.explicit_roots,
            .compile_time_finalizer = eval.CompileTimeFinalization.finalizerWithOptions(&ctfe_options),
            .evaluation_phase = publication.evaluation_phase,
            .problem_store = publication.problem_store,
            .validation = publication.validation,
            .timing = publication.timing,
        },
    );
}
