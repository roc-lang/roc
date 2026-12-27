//! Compile-time evaluation finalization.
//!
//! This module is intentionally only the checking finalizer boundary.
//! Compile-time values must be stored through the checked `ConstStore` path
//! produced by the post-check pipeline.

const std = @import("std");
const builtin = @import("builtin");
const base = @import("base");
const backend = @import("backend");
const object_image = @import("object_image.zig");
const builtins = @import("builtins");
const can = @import("can");
const check = @import("check");
const collections = @import("collections");
const lir = @import("lir");
const roc_target = @import("roc_target");

const Allocator = std.mem.Allocator;
const checked = check.CheckedArtifact;
const canonical = check.CanonicalNames;
const CompilerHost = @import("compiler_host.zig");
const ConstStoreWriter = @import("const_store_writer.zig");
const NativeRootExport = @import("native_root_export.zig");
const FrozenRootTranscode = @import("frozen_root_transcode.zig");
const CompileTimeHost = @import("compile_time_host.zig");
const checked_root_graph = @import("checked_root_graph.zig");
const Value = @import("value.zig").Value;
const interpreter_mod = @import("interpreter.zig");
const interpreter_static_data = @import("interpreter_static_data.zig");
const static_data_exports = @import("static_data");
const Interpreter = interpreter_mod.Interpreter;
const ExpectFailure = interpreter_mod.ExpectFailure;
pub const FinalizeError = checked.CompileTimeFinalizer.Error;
pub const RuntimeMaterializationError = lir.CheckedPipeline.LowerResourceError || FinalizeError;
const LirProgram = lir.Program;
const NativeProcCompiler = backend.dev.NativeProcCompiler;

/// Borrowed compile-time `dbg` observation delivered while finalized roots are
/// replayed in deterministic request order.
pub const EventView = union(enum) {
    dbg: []const u8,
};

/// Borrowed callback used to forward structured compile-time events to a
/// caller such as the REPL without routing them through stderr.
pub const EventCallback = struct {
    context: *anyopaque,
    notify: *const fn (*anyopaque, EventView) void,
};

/// Observes the ordered semantic debug payloads emitted by finalization.
/// Unlike REPL events this includes every root, including cached observations.
pub const DebugObserver = struct {
    context: *anyopaque,
    observe: *const fn (*anyopaque, []const u8) Allocator.Error!void,
};

/// Reads each compile-time program once it is lowered, before it runs: each
/// `.boxy` program and each stage of a Solved program's evaluation.
/// Instrumentation that measures the programs compile-time evaluation
/// builds. A program can be lowered on any thread of the post-check
/// executor, so `observe` synchronizes whatever it shares.
pub const CompileTimeProgramObserver = struct {
    context: *anyopaque,
    observe: *const fn (*anyopaque, *const lir.Program.Result) Allocator.Error!void,
};

/// Runtime options for compile-time finalization.
pub const Options = struct {
    pub const StderrWriter = struct {
        context: ?*anyopaque = null,
        write: *const fn (?*anyopaque, []const u8) void = noop,

        fn noop(_: ?*anyopaque, _: []const u8) void {}

        fn writeAll(self: StderrWriter, bytes: []const u8) void {
            self.write(self.context, bytes);
        }
    };

    /// Runtime outcomes already supplied by the caller. Only their literal
    /// conversion obligations may specialize; these roots never execute.
    discovery_roots: lir.CheckedPipeline.RootRequestSet = .{},
    /// Validate every compile-time root, as an explicit test run does. Such a
    /// program lowers its compile-time roots on demand (design.md
    /// "Demand-Driven Compile-Time Evaluation").
    validate_every_comptime_root: bool = false,
    max_threads: usize = 0,
    /// Borrow the coordinator's workers after all frontend tasks have finished.
    /// Standalone finalizers without a coordinator lower on their calling thread.
    post_check_executor: ?base.post_check_task_executor.Executor = null,
    stderr: ?StderrWriter = null,
    event_callback: ?EventCallback = null,
    debug_observer: ?DebugObserver = null,
    compile_time_program_observer: ?CompileTimeProgramObserver = null,
    debug_events: ?*DebugEvents = null,
    /// Artifact copies store results independently; shared slots publish once.
    publish_shared_slots: bool = true,
    /// A coordinator may persist an early dependency batch, then replay all
    /// stored and new observations together with the complete program.
    defer_debug_replay: bool = false,
    /// Completed checked artifacts contribute stored observations, without
    /// evaluating their roots again. Borrowed only for finalization.
    cached_debug_modules: []const *const checked.CheckedModuleArtifact = &.{},
    std_io: ?std.Io = null,
    slow_root_threshold_ns: u64 = 3 * std.time.ns_per_s,
    slow_root_period_ns: u64 = std.time.ns_per_s,
    /// The slow-root reporter of the evaluation session, which
    /// `finalizeProgram` and `finalizeProgramBoxy` install.
    dev_progress: ?*DevProgressReporter = null,
    timing: ?*Timing = null,
    /// Retain each stage's native excerpts for in-memory consumers.
    keep_artifacts: bool = false,
    /// The evaluator for pending compile-time values: `.lss` specializes a
    /// Solved program and evaluates it in dependency-ordered stages; `.boxy`
    /// lowers Boxy programs (design.md "Compile-Time Evaluation Strategy").
    /// Every producer names its strategy, including commands without a
    /// runtime consumer. Value-form roots need no evaluator; literal argument
    /// and interpolation conversion roots retain their Boxy validation path.
    strategy: base.SpecializationStrategy,
    /// Produce both strategies' representations, including literal argument
    /// roots under `.lss` (design.md "Literal Arguments").
    /// Set for an artifact no later compilation reopens, the baked Builtin,
    /// which must be complete for either strategy's programs.
    complete_baked_module: bool = false,
    /// The cached module objects a `.boxy` evaluation links a module's
    /// compile-time program against (`BoxyObjectSource`), when this
    /// compilation has a cache to keep them in.
    boxy_objects: ?BoxyObjectSource = null,
    /// The loaded objects a native program links against.
    boxy_linked_images: ?*BoxyLinkedImages = null,
    /// A program of `ModuleEvaluation.startFunctions`: a root reading a value not yet
    /// complete stays pending for its next program.
    function_roots: bool = false,
    /// Where a compile-time failure is reported when the source it names
    /// belongs to a checked module this finalization does not complete: a
    /// literal in a module whose checking finished in an earlier compilation,
    /// reached through a specialization this program makes.
    unfinalized_reports: ?UnfinalizedReports = null,
    /// While a group of roots that read each other evaluates, a member whose
    /// evaluation failed by reading a member not yet evaluated is neither
    /// reported nor completed, so the group can run it again.
    retry: ?*CycleRetry = null,
    /// Set by an embedder that abandons the compilation. Finalization reads
    /// it between its phases and between evaluation levels, and fails with
    /// `error.Canceled` once it is set.
    cancel_request: ?*const std.atomic.Value(bool) = null,
    /// The producer of the roots checking marked for the checked-value
    /// writer (`CompileTimeRoot.completion`). Only a test hands them to the
    /// evaluator, to compare the two producers' values (design.md
    /// "Value-Form Roots").
    value_form_roots: ValueFormRoots = .write,
    /// The evaluation this compilation ran while checking continued, whose
    /// observations a `.boxy` program evaluation replays and persists with
    /// its own.
    early_evaluation: ?*EarlyEvaluation = null,
    /// Held while a program stores its roots' results, when programs of
    /// several modules run at once (`EarlyEvaluation.RunTask`): storing
    /// writes report stores and observations other modules' programs
    /// reach too.
    store_lock: ?*std.Io.Mutex = null,

    /// Which producer completes value-form roots.
    pub const ValueFormRoots = enum {
        /// The checked-value writer (`completeValueFormRoots`).
        write,
        /// The evaluator, as if checking had marked no root. Tests only.
        evaluate,
    };

    fn checkCancelRequest(self: Options) error{Canceled}!void {
        const request = self.cancel_request orelse return;
        if (request.load(.acquire)) return error.Canceled;
    }
};

/// The compile-time roots an evaluation runs in batches, where a root that
/// read one not yet complete runs again (design.md "Dependency-Ordered
/// Compile-Time Evaluation").
const CycleRetry = struct {
    const Key = StaticSlotEnvironment.ProducerOriginKey;

    allocator: Allocator,
    members: []const Key,
    /// The members `complete` was told of, by position.
    completed: std.DynamicBitSetUnmanaged,
    /// The members not in `completed`, once a failure has asked for them.
    incomplete: ?std.AutoHashMapUnmanaged(Key, void) = null,

    /// `members` outlive the retry.
    fn init(allocator: Allocator, members: []const Key) Allocator.Error!CycleRetry {
        return .{ .allocator = allocator, .members = members, .completed = try .initEmpty(allocator, members.len) };
    }

    fn deinit(self: *CycleRetry) void {
        self.completed.deinit(self.allocator);
        if (self.incomplete) |*incomplete| incomplete.deinit(self.allocator);
    }

    /// The member at `position` completed in a batch that has finished, so
    /// the batches after it read its value.
    fn complete(self: *CycleRetry, position: usize) void {
        self.completed.set(position);
        if (self.incomplete) |*incomplete| _ = incomplete.remove(self.members[position]);
    }

    /// Whether a failure with `meaning` read a member no finished batch
    /// completed.
    fn holds(self: *CycleRetry, meaning: ?lir.LIR.FailureMeaning) Allocator.Error!bool {
        const value = switch (meaning orelse return false) {
            .failed_value => |value| value,
            .checked_error, .literal_rejection, .exhaustiveness => return false,
        };
        if (self.incomplete == null) {
            var incomplete: std.AutoHashMapUnmanaged(Key, void) = .empty;
            errdefer incomplete.deinit(self.allocator);
            try incomplete.ensureTotalCapacity(self.allocator, @intCast(self.members.len - self.completed.count()));
            for (self.members, 0..) |member, position| {
                if (!self.completed.isSet(position)) incomplete.putAssumeCapacity(member, {});
            }
            self.incomplete = incomplete;
        }
        return self.incomplete.?.contains(.{ .module = value.module, .producer = value.producer });
    }
};

test "function roots run by the groups that read each other, each as soon as its reads complete" {
    const allocator = std.testing.allocator;
    const Read = checked_root_graph.Read;
    // 1 and 2 read each other, and 1 reads 0; 3 reads 2; 5 reads 4. Root 6
    // is outside the list, and reads 0 through its wrapper: so does 4.
    const graph: checked_root_graph.Graph = .{ .deps = &.{
        &.{},
        &.{ Read{ .producer = 0 }, Read{ .producer = 2 } },
        &.{Read{ .producer = 1 }},
        &.{Read{ .producer = 2 }},
        &.{Read{ .producer = 6, .through_wrapper = true }},
        &.{Read{ .producer = 4 }},
        &.{Read{ .producer = 0 }},
    } };
    const Completion = struct {
        done: [7]bool = @splat(false),

        fn isDone(self: *const @This(), member: u32) bool {
            return self.done[member];
        }

        /// Run the next stage, which holds `expected` and completes `completed`.
        fn stage(self: *@This(), function_roots: *FunctionRoots, expected: []const u32, completed: []const u32) (Allocator.Error || error{TestExpectedEqual})!FunctionRoots.Outcome {
            try std.testing.expectEqualSlices(u32, expected, try function_roots.startStage(std.testing.allocator));
            for (completed) |member| self.done[member] = true;
            return function_roots.finishStage(std.testing.allocator, self);
        }
    };
    {
        var completion: Completion = .{};
        var function_roots = try FunctionRoots.init(allocator, &graph, &.{ 0, 1, 2, 3, 4, 5 });
        defer function_roots.deinit(allocator);
        try std.testing.expectEqual(.progressing, try completion.stage(&function_roots, &.{0}, &.{0}));
        // Only the member that failed by reading the other runs again.
        try std.testing.expectEqual(.progressing, try completion.stage(&function_roots, &.{ 1, 2, 4 }, &.{ 2, 4 }));
        try std.testing.expectEqual(.progressing, try completion.stage(&function_roots, &.{ 1, 5 }, &.{ 1, 5 }));
        try std.testing.expectEqual(.complete, try completion.stage(&function_roots, &.{3}, &.{3}));
    }
    {
        // A group no program completes a root of runs again once nothing else
        // can, and then what is left fails together.
        var completion: Completion = .{};
        var function_roots = try FunctionRoots.init(allocator, &graph, &.{ 0, 1, 2, 3, 4, 5 });
        defer function_roots.deinit(allocator);
        try std.testing.expectEqual(.progressing, try completion.stage(&function_roots, &.{0}, &.{0}));
        try std.testing.expectEqual(.progressing, try completion.stage(&function_roots, &.{ 1, 2, 4 }, &.{4}));
        try std.testing.expectEqual(.progressing, try completion.stage(&function_roots, &.{5}, &.{5}));
        try std.testing.expectEqual(.failing, try completion.stage(&function_roots, &.{ 1, 2 }, &.{}));
        try std.testing.expectEqualSlices(u32, &.{ 1, 2, 3 }, try function_roots.startFailures(allocator));
    }
    {
        var completion: Completion = .{};
        var function_roots = try FunctionRoots.init(allocator, &graph, &.{ 0, 3 });
        defer function_roots.deinit(allocator);
        try std.testing.expectEqual(.failing, try completion.stage(&function_roots, &.{ 0, 3 }, &.{}));
    }
}

test "a retry holds a member until a finished batch completes it" {
    const allocator = std.testing.allocator;
    const Key = CycleRetry.Key;
    const members = [_]Key{
        .{ .module = @splat(1), .producer = .{ .checked = @fromBackingInt(@as(u32, 4)) } },
        .{ .module = @splat(1), .producer = .{ .checked = @fromBackingInt(@as(u32, 5)) } },
        .{ .module = @splat(2), .producer = .{ .checked = @fromBackingInt(@as(u32, 5)) } },
    };
    var retry = try CycleRetry.init(allocator, &members);
    defer retry.deinit();
    const Case = struct {
        fn holds(of: *CycleRetry, member: Key) Allocator.Error!bool {
            return of.holds(.{ .failed_value = .{ .module = member.module, .producer = member.producer } });
        }
    };
    retry.complete(0);
    try std.testing.expect(!try Case.holds(&retry, members[0]));
    try std.testing.expect(try Case.holds(&retry, members[1]));
    retry.complete(1);
    try std.testing.expect(!try Case.holds(&retry, members[1]));
    try std.testing.expect(try Case.holds(&retry, members[2]));
    try std.testing.expect(!try retry.holds(null));
}

/// The report destination of a checked module this finalization does not
/// complete: one whose finalization completed in an earlier compilation, or
/// the builtin module.
pub const UnfinalizedReports = struct {
    context: *anyopaque,
    module: *const fn (context: *anyopaque, key: checked.ModuleId) Allocator.Error!ReportDestination,
};

/// A checked module's source, and the store its reports go to.
pub const ReportDestination = struct {
    module: *const checked.CheckedModuleArtifact,
    problem_store: ?*check.problem.Store,
};

const DebugEvents = struct {
    const Event = struct {
        module: checked.ModuleId,
        root: checked.ComptimeRootId,
        sequence: usize,
        is_repl: bool,
        message: []const u8,
        /// Observed by this compilation's evaluation, rather than replayed
        /// from a root an earlier compilation evaluated.
        fresh: bool = true,
    };
    const EventRoot = struct { module: [32]u8, root: checked.ComptimeRootId };
    allocator: Allocator,
    events: std.ArrayList(Event) = .empty,
    /// A newly produced representation replaces this root's previous
    /// observations; replay must not append both copies of the same dbg.
    fresh_roots: std.AutoHashMapUnmanaged(EventRoot, void) = .empty,

    fn deinit(self: *DebugEvents) void {
        for (self.events.items) |event| self.allocator.free(event.message);
        self.events.deinit(self.allocator);
        self.fresh_roots.deinit(self.allocator);
    }

    fn append(self: *DebugEvents, module: checked.ModuleId, root: checked.CompileTimeRoot, message: []const u8) Allocator.Error!void {
        return self.appendEvent(module, root, message, true);
    }

    fn appendEvent(self: *DebugEvents, module: checked.ModuleId, root: checked.CompileTimeRoot, message: []const u8, fresh: bool) Allocator.Error!void {
        const owned = try self.allocator.dupe(u8, message);
        errdefer self.allocator.free(owned);
        if (fresh) try self.fresh_roots.ensureUnusedCapacity(self.allocator, 1);
        try self.events.append(self.allocator, .{ .module = module, .root = root.id, .sequence = self.events.items.len, .is_repl = root.kind == .repl_expr, .message = owned, .fresh = fresh });
        if (fresh) self.fresh_roots.putAssumeCapacity(.{ .module = module.bytes, .root = root.id }, {});
    }

    /// Take every observation of `other`, after this one's, in its order.
    fn adopt(self: *DebugEvents, other: *DebugEvents) Allocator.Error!void {
        try self.events.ensureUnusedCapacity(self.allocator, other.events.items.len);
        try self.fresh_roots.ensureUnusedCapacity(self.allocator, other.fresh_roots.count());
        const base_sequence = self.events.items.len;
        for (other.events.items) |event| {
            var moved = event;
            moved.sequence = base_sequence + event.sequence;
            self.events.appendAssumeCapacity(moved);
        }
        var roots = other.fresh_roots.keyIterator();
        while (roots.next()) |root| self.fresh_roots.putAssumeCapacity(root.*, {});
        other.events.clearRetainingCapacity();
        other.fresh_roots.clearRetainingCapacity();
    }

    fn lessThan(_: void, a: Event, b: Event) bool {
        const order = std.mem.order(u8, &a.module.bytes, &b.module.bytes);
        if (order != .eq) return order == .lt;
        if (a.root != b.root) return @backingInt(a.root) < @backingInt(b.root);
        return a.sequence < b.sequence;
    }

    /// Replay the observations an earlier compilation stored for the roots
    /// this compilation demands: every root, or, for a demand-driven
    /// compilation, the stored roots its program demands.
    fn appendStored(self: *DebugEvents, module: *const checked.CheckedModuleArtifact) Allocator.Error!void {
        for (module.compile_time_debug.entries.items()) |entry| {
            if (self.fresh_roots.contains(.{ .module = module.key.digest().bytes, .root = entry.root })) continue;
            try self.appendEvent(module.key.digest(), module.compile_time_roots.root(entry.root), module.compile_time_debug.message(entry), false);
        }
    }

    fn appendCached(self: *DebugEvents, modules: []const *const checked.CheckedModuleArtifact) Allocator.Error!void {
        for (modules) |module| try self.appendStored(module);
    }

    /// Store each finalized module's observations: those it already held
    /// for roots an earlier compilation evaluated, and this compilation's.
    fn persist(self: *DebugEvents, modules: []const ProgramModule) Allocator.Error!void {
        std.mem.sort(Event, self.events.items, {}, lessThan);
        var inputs = std.ArrayList(checked.CompileTimeDebugStore.Input).empty;
        defer inputs.deinit(self.allocator);
        for (modules) |entry| {
            inputs.clearRetainingCapacity();
            const previous = entry.module.compile_time_debug;
            for (previous.entries.items()) |stored| {
                if (self.fresh_roots.contains(.{ .module = entry.module.key.digest().bytes, .root = stored.root })) continue;
                try inputs.append(self.allocator, .{ .root = stored.root, .message = previous.message(stored) });
            }
            for (self.events.items) |event| {
                if (event.fresh and entry.module.key.digest().eql(event.module)) try inputs.append(self.allocator, .{ .root = event.root, .message = event.message });
            }
            std.mem.sort(checked.CompileTimeDebugStore.Input, inputs.items, {}, struct {
                fn lessThan(_: void, a: checked.CompileTimeDebugStore.Input, b: checked.CompileTimeDebugStore.Input) bool {
                    return @backingInt(a.root) < @backingInt(b.root);
                }
            }.lessThan);
            // The artifact owns these bytes for cache publication and replay.
            const artifact_allocator = entry.module.evaluationAllocator();
            const stored = try checked.CompileTimeDebugStore.init(artifact_allocator, inputs.items);
            if (entry.module.freesReplacedEvaluationColumns()) entry.module.compile_time_debug.deinit(artifact_allocator);
            entry.module.compile_time_debug = stored;
        }
    }

    fn replay(self: *DebugEvents, options: Options) Allocator.Error!void {
        std.mem.sort(Event, self.events.items, {}, lessThan);
        for (self.events.items) |event| try emitDebugMessage(self.allocator, options, event.is_repl, event.message);
    }
};

/// A position in one finalization's prepared modules.
const ModulePosition = enum(u32) { _ };
const ModulePositionColumn = collections.OptionalIndexColumn(ModulePosition);
/// A position in `ModuleEvaluations.items`.
const EvaluationPosition = enum(u32) { _ };
const EvaluationColumn = collections.OptionalIndexColumn(EvaluationPosition);
/// A root producer's ordinal in a finalization's root plan.
const RootOrdinal = enum(u32) { _ };
const RootOrdinalColumn = collections.OptionalIndexColumn(RootOrdinal);
/// A position in one lowered program's root or literal plans.
const ProgramPlanIndex = enum(u32) { _ };
/// The plans one lowered program has, by the position of the producer each is
/// for. It holds the producers of one level, not the whole finalization's.
const ProgramPlans = collections.DenseMap(u32, ProgramPlanIndex);
const SlotSymbolColumn = collections.OptionalIndexColumn(static_data_exports.StaticDataSymbolId);
/// A position in a module's pending roots.
/// A position in a module's compile-time request stream.
const RequestPosition = enum(u32) { _ };
const RequestPositionColumn = collections.OptionalIndexColumn(RequestPosition);
/// A position in the materialized static-data exports.
const ExportPosition = enum(u32) { _ };
const ExportPositionColumn = collections.OptionalIndexColumn(ExportPosition);
/// A position in the value-form roots that read other constants.
const ReaderPosition = enum(u32) { _ };
const ReaderPositionColumn = collections.OptionalIndexColumn(ReaderPosition);

/// A prepared module and its checking-owned diagnostic destination.
pub const ProgramModule = struct {
    module: *checked.CheckedModuleArtifact,
    problem_store: ?*check.problem.Store,
};

/// Module identities `ModuleOwners.init` examines, counted in tests only.
threadlocal var test_owner_probes: usize = 0;
/// Roots `ModuleEvaluations.init` examines, counted in tests only.
threadlocal var test_evaluation_root_visits: usize = 0;

/// Resolution from one lowered program's dense checked-module ids to the
/// modules this finalization owns.
///
/// A lowered program contains procedures and compile-time sites from every
/// checked module of its lowering input, so a row's module-local checked ids
/// belong to whichever module the producer recorded on that row. Building this
/// once turns every later owner question into a direct array index.
const ModuleOwners = struct {
    modules: []const ProgramModule,
    /// Position in `modules` per `LIR.LoweringModuleId`, or null when the
    /// lowering carried a checked module this finalization does not complete.
    positions: ModulePositionColumn,
    /// Independently owned artifacts with the same checked identity.
    next_alias: ModulePositionColumn,
    /// Site observations apply once to every artifact of the declared owner.
    report_sites: bool = true,
    /// The lowering's module table, by `LIR.LoweringModuleId`.
    lowering_modules: []const checked.ModuleId,
    unfinalized: ?UnfinalizedReports = null,
    /// The failures of this program's literal roots, when it has any.
    literal_failures: ?*LiteralRootFailures = null,

    /// The report destinations of source owned by one lowering module.
    /// Every report made through them is a literal's, which the program's
    /// literal roots decide again in every compilation, so each marks its
    /// store's `unreproducible_reports`.
    const ReportTargets = struct {
        owners: *const ModuleOwners,
        next: ?u32,
        unfinalized: ?ReportDestination,

        fn nextTarget(self: *ReportTargets) ?ReportDestination {
            const target = self.take() orelse return null;
            if (target.problem_store) |store| store.unreproducible_reports = true;
            return target;
        }

        fn take(self: *ReportTargets) ?ReportDestination {
            if (self.unfinalized) |target| {
                self.unfinalized = null;
                return target;
            }
            const index = self.next orelse return null;
            self.next = self.owners.nextAlias(index);
            const owner = self.owners.modules[index];
            return .{ .module = owner.module, .problem_store = owner.problem_store };
        }
    };

    fn init(
        allocator: Allocator,
        lowering_modules: []const checked.ModuleId,
        modules: []const ProgramModule,
    ) Allocator.Error!ModuleOwners {
        var positions = try ModulePositionColumn.initFilled(allocator, lowering_modules.len);
        errdefer positions.deinit(allocator);
        var next_alias = try ModulePositionColumn.initFilled(allocator, modules.len);
        errdefer next_alias.deinit(allocator);
        // The artifacts of each identity the lowering names, chained in
        // module order.
        const Chain = struct { first: ?u32 = null, last: ?u32 = null };
        var chains = std.AutoHashMapUnmanaged([32]u8, Chain).empty;
        defer chains.deinit(allocator);
        try chains.ensureTotalCapacity(allocator, @intCast(lowering_modules.len));
        for (lowering_modules) |key| {
            if (builtin.is_test) test_owner_probes += 1;
            const entry = chains.getOrPutAssumeCapacity(key.bytes);
            if (!entry.found_existing) entry.value_ptr.* = .{};
        }
        for (modules, 0..) |entry, index| {
            if (builtin.is_test) test_owner_probes += 1;
            const chain = chains.getPtr(entry.module.key.digest().bytes) orelse continue;
            if (chain.last) |prior| {
                next_alias.set(prior, @fromBackingInt(@as(u32, @intCast(index))));
            } else {
                chain.first = @intCast(index);
            }
            chain.last = @intCast(index);
        }
        for (lowering_modules, 0..) |key, lowering_index| {
            if (builtin.is_test) test_owner_probes += 1;
            const first = chains.get(key.bytes).?.first orelse continue;
            positions.set(lowering_index, @fromBackingInt(first));
        }
        return .{ .modules = modules, .positions = positions, .next_alias = next_alias, .lowering_modules = lowering_modules };
    }

    fn deinit(self: *ModuleOwners, allocator: Allocator) void {
        self.next_alias.deinit(allocator);
        self.positions.deinit(allocator);
    }

    /// The next artifact sharing the checked identity of the artifact at
    /// `index`, or null at the end of the chain.
    fn nextAlias(self: *const ModuleOwners, index: usize) ?u32 {
        return if (self.next_alias.get(index)) |next| @backingInt(next) else null;
    }

    fn position(self: *const ModuleOwners, id: lir.LIR.LoweringModuleId) ?u32 {
        const raw = @backingInt(id);
        if (raw >= self.positions.len()) {
            finalizationInvariant("lowered row named a checked module outside the lowering's module table");
        }
        return if (self.positions.get(raw)) |position_id| @backingInt(position_id) else null;
    }

    fn get(self: *const ModuleOwners, id: lir.LIR.LoweringModuleId) ?ProgramModule {
        const index = self.position(id) orelse return null;
        return self.modules[index];
    }

    /// Every artifact this finalization completes for lowering module `id`,
    /// or, for a module whose finalization completed earlier, its report
    /// destination.
    fn reportTargets(self: *const ModuleOwners, id: lir.LIR.LoweringModuleId) Allocator.Error!ReportTargets {
        if (self.position(id)) |first| return .{ .owners = self, .next = first, .unfinalized = null };
        const reports = self.unfinalized orelse
            finalizationInvariant("compile-time failure named a checked module this finalization neither completes nor reports for");
        return .{ .owners = self, .next = null, .unfinalized = try reports.module(reports.context, self.lowering_modules[@backingInt(id)]) };
    }
};

/// Retains the compilation's compile-time results, and the specialized
/// program its runtime consumer continues, across checking completion.
/// Diagnostic destinations are consumed during finalizeProgram.
pub const ProgramSession = struct {
    allocator: Allocator,
    modules: lir.CheckedPipeline.CheckedModuleSet,
    runtime_requests: []const checked.RootRequest,
    runtime_roots: lir.CheckedPipeline.RootRequestSet,
    runtime_target: ?lir.CheckedPipeline.TargetConfig,
    /// The programs compile-time evaluation ran in, holding every completed
    /// value the runtime consumer reads. Null when this compilation evaluated
    /// nothing.
    completed: ?CompletedStages,
    /// The stages the runtime consumer reads completed values from.
    runtime_stages: RuntimeStages = .evaluation,
    /// The Solved program the runtime consumer continues, when its Solved
    /// policy is compile-time evaluation's.
    runtime_prepared: ?lir.CheckedPipeline.PreparedSolved,
    /// The position of each runtime request in the specialized program's root
    /// plan.
    runtime_positions: []u32,

    /// Where a runtime consumer reads completed values from.
    pub const RuntimeStages = union(enum) {
        /// `completed`: this compilation evaluated no compile-time root its
        /// program demands, so the program its evaluation specialized is
        /// the program a compilation finding every value stored specializes.
        evaluation,
        /// The program was specialized again once its evaluation had
        /// completed, reading every completed compile-time root from its
        /// module's store; these are the stages of that specialization's
        /// literal roots, or null when it registered none.
        respecialized: ?CompletedStages,
    };

    pub fn deinit(self: *ProgramSession) void {
        if (self.completed) |*completed| completed.deinit();
        switch (self.runtime_stages) {
            .evaluation => {},
            .respecialized => |*stages| if (stages.*) |*owned| owned.deinit(),
        }
        if (self.runtime_prepared) |*prepared| prepared.deinit();
        self.allocator.free(self.runtime_positions);
        self.allocator.free(self.modules.root.relation_modules);
        self.allocator.free(self.modules.imports);
        deinitRootRequests(self.allocator, self.runtime_roots);
        self.* = undefined;
    }

    pub fn takeRuntime(
        self: *ProgramSession,
        allocator: Allocator,
        roots: lir.CheckedPipeline.RootRequestSet,
        requested_target: lir.CheckedPipeline.TargetConfig,
    ) RuntimeMaterializationError!lir.CheckedPipeline.LoweredProgram {
        base.dev_diagnostics.countTestWork(.runtime_lir, 1);
        const configured = self.runtime_target orelse finalizationInvariant("check-only session has no runtime consumer");
        // The consumer policy was declared before lowering the shared program.
        const target = requested_target;
        inline for (comptime std.meta.tags(std.meta.FieldEnum(lir.CheckedPipeline.TargetConfig))) |field| {
            if (comptime field == .timing or
                field == .work_metrics or
                field == .post_check_executor or
                field == .solved_lir_parallel_metrics_out or
                field == .lifted_expr_count_out or
                field == .completed_scalar_values)
            {
                continue;
            }
            if (!std.meta.eql(@field(configured, @tagName(field)), @field(target, @tagName(field))))
                finalizationInvariant("runtime policy differs from the compilation's declared consumer");
        }
        inline for (@typeInfo(lir.CheckedPipeline.RootRequestSet).@"struct".field_names, @typeInfo(lir.CheckedPipeline.RootRequestSet).@"struct".field_types) |field_name, field_type| {
            const expected = @field(self.runtime_roots, field_name);
            const actual = @field(roots, field_name);
            if (@typeInfo(field_type) == .pointer) {
                if (expected.len != actual.len) finalizationInvariant("runtime request differs from the declared consumer");
                for (expected, actual) |a, b| {
                    if (!std.meta.eql(a, b)) finalizationInvariant("runtime root metadata differs from the declared consumer");
                }
            } else if (expected != actual) finalizationInvariant("runtime request policy differs from the declared consumer");
        }
        self.runtime_target = null;
        if (target.specialization_strategy == .boxy) return lowerBoxyRuntime(allocator, self.modules, roots, target);
        if (self.runtime_prepared) |prepared| {
            self.runtime_prepared = null;
            var owned = prepared;
            lir.CheckedPipeline.requireHostedProceduresBound(self.modules, target) catch |err| {
                owned.deinit();
                return err;
            };
            return self.continueRuntimeConsumer(owned, target);
        }
        // A compilation with no program roots specialized nothing: it lowers
        // the checked modules itself, reading every compile-time value
        // from the modules' constant stores.
        return lir.CheckedPipeline.lowerCheckedModulesToLir(allocator, self.modules, roots, target);
    }

    /// Lower the runtime consumer's own share of the specialized program,
    /// under its own target and LIR policy, reading every compile-time value
    /// from the completed evaluation. The specialized program has no consumer
    /// after this one, so lowering releases it.
    fn continueRuntimeConsumer(
        self: *ProgramSession,
        prepared: lir.CheckedPipeline.PreparedSolved,
        target: lir.CheckedPipeline.TargetConfig,
    ) lir.CheckedPipeline.LowerResourceError!lir.CheckedPipeline.LoweredProgram {
        var owned = prepared;
        var owned_live = true;
        errdefer if (owned_live) owned.deinit();
        const consumer_roots: lir.CheckedPipeline.ConsumerRoots = .{ .roots = self.runtime_positions, .literal_roots = .none };
        const runtime_source: ?*CompletedStages = switch (self.runtime_stages) {
            .evaluation => if (self.completed) |*completed| completed else null,
            .respecialized => |*stages| if (stages.*) |*respecialized| respecialized else null,
        };
        const source = runtime_source orelse {
            // Nothing was evaluated, so the program reads no compile-time
            // value slot.
            owned_live = false;
            return lir.CheckedPipeline.lowerFinalConsumerToLir(owned, .{
                .roots = consumer_roots,
                .target_usize = target.target_usize,
                .erased_capture_prefix = target.erased_capture_prefix,
                .inline_expects = target.inline_expects,
                .observers = lir.CheckedPipeline.Observers.fromTarget(target),
                .lir_policy = lir.CheckedPipeline.LirPolicy.fromTarget(target),
            });
        };
        // Every compile-time producer has completed, so its scalar values
        // lower as literals here. The completed values are transcoded after
        // target LIR generation and before reachability compacts the target
        // tables.
        source.pending.clearRetainingCapacity();
        owned_live = false;
        var lowered = try lir.CheckedPipeline.lowerFinalConsumerToLir(owned, .{
            .roots = consumer_roots,
            .target_usize = target.target_usize,
            .erased_capture_prefix = target.erased_capture_prefix,
            .inline_expects = target.inline_expects,
            .completed_scalar_values = &source.scalar_values,
            .completed_erased_members = &source.erased_members,
            .frozen_materializer = .{
                .context = source,
                .materialize = CompletedStages.materializeStage,
            },
            .observers = lir.CheckedPipeline.Observers.fromTarget(target),
            .lir_policy = lir.CheckedPipeline.LirPolicy.fromTarget(target),
        });
        errdefer lowered.deinit();
        if (lowered.lir_result.root_procs.items.len != self.runtime_positions.len)
            finalizationInvariant("runtime consumer lowering changed the requested root count");
        try lir.CheckedPipeline.adoptReachableCompletedComptimeValues(&lowered);
        return lowered;
    }
};

/// The programs a staged evaluation ran its levels in, with the values they
/// completed: where each later level, and a runtime consumer continuing the
/// same Solved program, reads completed values from.
pub const CompletedStages = struct {
    allocator: Allocator,
    /// Every stage's program, in evaluation order. Each is boxed, so the
    /// pointers evaluation keeps stay valid as stages are added.
    stages: std.ArrayList(*lir.CheckedPipeline.LoweredProgram) = .empty,
    /// Per stage, the frozen export of each of its slots.
    stage_symbols: std.ArrayList(SlotSymbolColumn) = .empty,
    /// The stage and slot holding each completed producer's value and
    /// failure record.
    sources: std.AutoHashMapUnmanaged(SlotKey, StageSlot) = .empty,
    /// The completed successful values that lower as constructions.
    scalar_values: lir.CheckedPipeline.CompletedScalarValues,
    /// The erased callables the stages' completed values hold.
    erased_members: lir.CheckedPipeline.CompletedErasedMembers = .{},
    /// The producers of the stage being lowered, whose slots it evaluates.
    pending: std.AutoHashMapUnmanaged(ProducerSlotKey, void) = .empty,
    /// Each producer's level, and the level of the stage being lowered.
    /// A stage reserves, without filling, the slots of producers a later
    /// level evaluates (`evaluatesLater`).
    levels: std.AutoHashMapUnmanaged(ProducerSlotKey, u32) = .empty,
    level: u32 = 0,
    /// Native excerpts retained from each evaluation stage.
    excerpts: std.ArrayList(backend.dev.CodeExcerpt.Set) = .empty,

    const ComptimeRootOwner = @typeInfo(@FieldType(LirProgram.StaticDataValue, "compile_time_root")).optional.child;
    const SlotKey = struct {
        module: checked.ModuleId,
        root: lir.LIR.ComptimeProducer,
        role: std.meta.Tag(@FieldType(ComptimeRootOwner, "role")),
    };
    const ProducerSlotKey = struct {
        module: checked.ModuleId,
        root: lir.LIR.ComptimeProducer,
    };
    const StageSlot = struct { stage: u32, slot: u32 };

    fn init(allocator: Allocator) CompletedStages {
        return .{ .allocator = allocator, .scalar_values = lir.CheckedPipeline.CompletedScalarValues.initEmpty(allocator) };
    }

    pub fn deinit(self: *CompletedStages) void {
        for (self.stages.items) |stage| {
            stage.deinit();
            self.allocator.destroy(stage);
        }
        self.stages.deinit(self.allocator);
        for (self.stage_symbols.items) |*symbols| symbols.deinit(self.allocator);
        self.stage_symbols.deinit(self.allocator);
        self.sources.deinit(self.allocator);
        self.scalar_values.deinit(self.allocator);
        self.erased_members.deinit(self.allocator);
        self.pending.deinit(self.allocator);
        self.levels.deinit(self.allocator);
        for (self.excerpts.items) |*set| set.deinit();
        self.excerpts.deinit(self.allocator);
        self.* = undefined;
    }

    /// The stages' code as one excerpt set, one copy of each procedure.
    pub fn combinedExcerpts(self: *const CompletedStages, allocator: Allocator) Allocator.Error!backend.dev.CodeExcerpt.Set {
        const sets = try allocator.alloc(*const backend.dev.CodeExcerpt.Set, self.excerpts.items.len);
        defer allocator.free(sets);
        for (self.excerpts.items, sets) |*set, *ptr| ptr.* = set;
        return backend.dev.CodeExcerpt.combineDistinct(allocator, sets);
    }

    /// The stages' programs, in evaluation order. Each one's code was
    /// released when its level finished; its completed values and their
    /// representation metadata remain.
    pub fn programs(self: *const CompletedStages) []const *const lir.CheckedPipeline.LoweredProgram {
        return self.stages.items;
    }

    /// Lower the next stage: the producers `stage_producers` name, reading
    /// every value an earlier stage completed.
    fn lowerStage(
        self: *CompletedStages,
        prepared: *lir.CheckedPipeline.PreparedSolved,
        consumer: lir.CheckedPipeline.Consumer,
        stage_producers: []const usize,
        producers: Producers,
        lowering_modules: []const checked.ModuleId,
    ) FinalizeError!*lir.CheckedPipeline.LoweredProgram {
        self.pending.clearRetainingCapacity();
        for (stage_producers) |ordinal| try self.pending.put(self.allocator, producerSlotKey(producers, lowering_modules, ordinal), {});
        var stage_consumer = consumer;
        stage_consumer.completed_scalar_values = &self.scalar_values;
        stage_consumer.completed_erased_members = &self.erased_members;
        stage_consumer.frozen_materializer = .{ .context = self, .materialize = materializeStage };
        const stage = try self.allocator.create(lir.CheckedPipeline.LoweredProgram);
        errdefer self.allocator.destroy(stage);
        stage.* = lir.CheckedPipeline.lowerConsumerToLir(prepared, stage_consumer) catch |err| switch (err) {
            error.OutOfMemory => return error.OutOfMemory,
            error.HostedFunctionNotBound => finalizationInvariant("compile-time evaluation required every hosted procedure to be bound"),
        };
        errdefer stage.deinit();
        try self.stages.append(self.allocator, stage);
        return stage;
    }

    /// Record the values the last stage completed: those of the producers
    /// it was lowered for.
    fn finishStage(self: *CompletedStages) Allocator.Error!void {
        const stage_index: u32 = @intCast(self.stages.items.len - 1);
        const stage = self.stages.items[stage_index];
        const frozen = if (stage.frozen_static_data) |*frozen| frozen else finalizationInvariant("compile-time stage froze no completed values");
        var symbols = try SlotSymbolColumn.initFilled(self.allocator, stage.lir_result.static_data_values.items.len);
        errdefer symbols.deinit(self.allocator);
        for (frozen.exports, 0..) |item, symbol| {
            const slot = item.value_id orelse continue;
            symbols.set(@backingInt(slot), @fromBackingInt(@as(u32, @intCast(symbol))));
        }
        try self.stage_symbols.append(self.allocator, symbols);
        for (stage.lir_result.static_data_values.items, 0..) |entry, ordinal| {
            if (entry.representation_of != null) continue;
            const root = entry.compile_time_root orelse continue;
            if (!self.pending.contains(.{ .module = root.module, .root = root.root })) continue;
            const gop = try self.sources.getOrPut(self.allocator, .{ .module = root.module, .root = root.root, .role = std.meta.activeTag(root.role) });
            if (gop.found_existing) finalizationInvariant("checked root has ambiguous source value slots");
            gop.value_ptr.* = .{ .stage = stage_index, .slot = @intCast(ordinal) };
        }
        try self.scalar_values.add(self.allocator, &stage.lir_result, frozen, .{ .context = self, .admits = admitsPending });
        try self.erased_members.add(self.allocator, &stage.lir_result, frozen);
        self.pending.clearRetainingCapacity();
    }

    fn admitsPending(context: *const anyopaque, module: checked.ModuleId, root: lir.LIR.ComptimeProducer) bool {
        const self: *const CompletedStages = @ptrCast(@alignCast(context));
        return self.pending.contains(.{ .module = module, .root = root });
    }

    fn producerSlotKey(producers: Producers, lowering_modules: []const checked.ModuleId, ordinal: usize) ProducerSlotKey {
        if (ordinal < producers.roots.len) {
            const root = producers.roots[ordinal];
            return .{ .module = lowering_modules[@backingInt(root.owner)], .root = .{ .checked = root.request.compile_time_root.get().? } };
        }
        const index = ordinal - producers.roots.len;
        return .{ .module = producers.literals[index].module, .root = .{ .literal = @fromBackingInt(@intCast(index)) } };
    }

    /// The source of a completed value's slot.
    fn find(self: *const CompletedStages, module: checked.ModuleId, root: lir.LIR.ComptimeProducer, role: std.meta.Tag(@FieldType(ComptimeRootOwner, "role"))) ?SlotSource {
        const found = self.sources.get(.{ .module = module, .root = root, .role = role }) orelse return null;
        return .{
            .program = self.stages.items[found.stage],
            .symbols = self.stage_symbols.items[found.stage].view(),
            .slot = found.slot,
        };
    }

    /// Whether the stage being lowered evaluates `module`'s `root` itself.
    fn evaluatesHere(self: *const CompletedStages, module: checked.ModuleId, root: lir.LIR.ComptimeProducer) bool {
        return self.pending.contains(.{ .module = module, .root = root });
    }

    /// Whether a level after the stage being lowered evaluates `module`'s
    /// `root`. The stage's code reads such a root only from a function it
    /// compiles without running: a function value it creates as an erased
    /// callable's member. Code the stage may run reads only roots of
    /// earlier levels or its own (design.md "Dependency-Ordered
    /// Compile-Time Evaluation").
    fn evaluatesLater(self: *const CompletedStages, module: checked.ModuleId, root: lir.LIR.ComptimeProducer) bool {
        const level = self.levels.get(.{ .module = module, .root = root }) orelse return false;
        return level > self.level;
    }

    fn materializeStage(allocator: Allocator, context: *anyopaque, target: *LirProgram.Result) Allocator.Error!LirProgram.FrozenStaticData {
        const self: *CompletedStages = @ptrCast(@alignCast(context));
        return transcodeCompletedSlots(allocator, self, target);
    }
};

/// One completed value's slot in the program that froze it.
const SlotSource = struct {
    program: *const lir.CheckedPipeline.LoweredProgram,
    /// That program's frozen export of each of its slots.
    symbols: SlotSymbolColumn.View,
    slot: u32,
};

/// The completed values of one evaluated program, every one of its slots a
/// source.
const ProgramSlots = struct {
    program: *const lir.CheckedPipeline.LoweredProgram,
    symbols: SlotSymbolColumn,
    slots: std.AutoHashMapUnmanaged(CompletedStages.SlotKey, u32) = .empty,

    fn init(allocator: Allocator, program: *const lir.CheckedPipeline.LoweredProgram) Allocator.Error!ProgramSlots {
        const frozen = program.frozen_static_data orelse finalizationInvariant("host program omitted its completed frozen values");
        var symbols = try SlotSymbolColumn.initFilled(allocator, program.lir_result.static_data_values.items.len);
        errdefer symbols.deinit(allocator);
        for (frozen.exports, 0..) |item, symbol| {
            const slot = item.value_id orelse continue;
            symbols.set(@backingInt(slot), @fromBackingInt(@as(u32, @intCast(symbol))));
        }
        var result = ProgramSlots{ .program = program, .symbols = symbols };
        errdefer result.slots.deinit(allocator);
        for (program.lir_result.static_data_values.items, 0..) |entry, ordinal| {
            if (entry.representation_of != null) continue;
            const root = entry.compile_time_root orelse continue;
            const gop = try result.slots.getOrPut(allocator, .{ .module = root.module, .root = root.root, .role = std.meta.activeTag(root.role) });
            if (gop.found_existing) finalizationInvariant("checked root has ambiguous source value slots");
            gop.value_ptr.* = @intCast(ordinal);
        }
        return result;
    }

    fn deinit(self: *ProgramSlots, allocator: Allocator) void {
        self.symbols.deinit(allocator);
        self.slots.deinit(allocator);
    }

    fn find(self: *const ProgramSlots, module: checked.ModuleId, root: lir.LIR.ComptimeProducer, role: std.meta.Tag(@FieldType(CompletedStages.ComptimeRootOwner, "role"))) ?SlotSource {
        const slot = self.slots.get(.{ .module = module, .root = root, .role = role }) orelse return null;
        return .{ .program = self.program, .symbols = self.symbols.view(), .slot = slot };
    }

    fn evaluatesHere(_: *const ProgramSlots, _: checked.ModuleId, _: lir.LIR.ComptimeProducer) bool {
        return false;
    }

    fn evaluatesLater(_: *const ProgramSlots, _: checked.ModuleId, _: lir.LIR.ComptimeProducer) bool {
        return false;
    }
};

/// Freeze each of `target`'s compile-time value slots that `sources` holds
/// a completed value for, matched by owner module and producer identity.
/// Target representation comes exclusively from the paired slot plans. A
/// slot `sources` holds no value for is one the target evaluates itself, or
/// one a later level evaluates, which only code the target never runs reads
/// and which the target reserves uninitialized.
fn transcodeCompletedSlots(
    allocator: Allocator,
    sources: anytype,
    target: *LirProgram.Result,
) Allocator.Error!LirProgram.FrozenStaticData {
    var exports = std.ArrayList(static_data_exports.StaticDataExport).empty;
    errdefer {
        for (exports.items) |item| {
            allocator.free(item.symbol_name);
            allocator.free(item.bytes);
            for (item.relocations) |relocation| if (relocation.owns_target_symbol_name) allocator.free(relocation.target_symbol_name);
            allocator.free(item.relocations);
        }
        exports.deinit(allocator);
    }
    for (target.static_data_values.items, 0..) |target_entry, index| {
        const target_root = target_entry.compile_time_root orelse continue;
        const target_slot: lir.LIR.StaticDataId = @fromBackingInt(@intCast(index));
        const source = sources.find(target_root.module, target_root.root, std.meta.activeTag(target_root.role)) orelse {
            if (sources.evaluatesHere(target_root.module, target_root.root)) continue;
            if (!sources.evaluatesLater(target_root.module, target_root.root)) finalizationInvariant("target slot has no corresponding host root");
            const reserved = try uninitializedSlot(allocator, target, target_slot);
            appendFrozenGraph(allocator, &exports, reserved) catch |err| {
                static_data_exports.deinitStaticData(allocator, reserved);
                return err;
            };
            allocator.free(reserved);
            continue;
        };
        const source_result = &source.program.lir_result;
        const frozen = source.program.frozen_static_data.?;
        const source_entry = source_result.static_data_values.items[source.slot];
        const source_symbol = frozenSlotSymbol(source.symbols, @fromBackingInt(source.slot));
        const failed = if (target_root.role == .value) block: {
            const failure_slot = source_entry.compile_time_root.?.role.value.failure_slot;
            const failure_entry = source_result.static_data_values.items[@backingInt(failure_slot)];
            const failure_symbol = frozenSlotSymbol(source.symbols, failure_slot);
            const failure_export = frozen.exports[@backingInt(failure_symbol)];
            const offset = failure_entry.compile_time_root.?.role.failure_message.failed_offset;
            break :block failure_export.bytes[failure_export.symbol_offset + offset] != 0;
        } else false;
        const converted = if (target_root.role == .failure_message)
            try FrozenRootTranscode.transcodeFailure(allocator, source_result, source_entry, frozen.exports, source_symbol, target, target_slot)
        else if (failed)
            try uninitializedSlot(allocator, target, target_slot)
        else
            try FrozenRootTranscode.transcodeValueSlot(allocator, source_result, source_entry, frozen.exports, source_symbol, target, target_slot);
        appendFrozenGraph(allocator, &exports, converted) catch |err| {
            static_data_exports.deinitStaticData(allocator, converted);
            return err;
        };
        allocator.free(converted);
    }
    // Roots evaluated separately freeze their equal backings separately.
    return .{ .allocator = allocator, .exports = try static_data_exports.mergeIdenticalNodes(allocator, try exports.toOwnedSlice(allocator)) };
}

fn frozenSlotSymbol(symbols: SlotSymbolColumn.View, slot: lir.LIR.StaticDataId) static_data_exports.StaticDataSymbolId {
    return symbols.get(@backingInt(slot)) orelse finalizationInvariant("completed frozen graph omitted a declared slot");
}

/// Failed values have no representation to convert, and their explicit guard
/// owns the failure; a later level's values do not exist yet, and no code
/// that runs reads them. Either way, reserve the destination slot without
/// inspecting its bytes.
fn uninitializedSlot(allocator: Allocator, program: *const LirProgram.Result, slot: lir.LIR.StaticDataId) Allocator.Error![]static_data_exports.StaticDataExport {
    const entry = program.static_data_values.items[@backingInt(slot)];
    const size_align = program.layouts.layoutSizeAlign(program.layouts.getLayout(entry.layout_idx));
    const name = try LirProgram.staticDataSymbolName(allocator, slot);
    errdefer allocator.free(name);
    const bytes = try allocator.alloc(u8, size_align.size);
    errdefer allocator.free(bytes);
    @memset(bytes, 0);
    const exports = try allocator.alloc(static_data_exports.StaticDataExport, 1);
    exports[0] = .{ .symbol_name = name, .value_id = slot, .bytes = bytes, .alignment = @intCast(size_align.alignment.toByteUnits()), .is_exported = false };
    return exports;
}

fn appendFrozenGraph(allocator: Allocator, destination: *std.ArrayList(static_data_exports.StaticDataExport), graph: []static_data_exports.StaticDataExport) Allocator.Error!void {
    try destination.ensureUnusedCapacity(allocator, graph.len);
    const start = destination.items.len;
    for (graph) |*item| for (@constCast(item.relocations)) |*relocation| {
        if (relocation.target == .data_symbol) relocation.target.data_symbol = @fromBackingInt(@intCast(start + @backingInt(relocation.target.data_symbol)));
    };
    destination.appendSliceAssumeCapacity(graph);
}

fn cloneRootRequests(allocator: Allocator, roots: lir.CheckedPipeline.RootRequestSet) Allocator.Error!lir.CheckedPipeline.RootRequestSet {
    var owned = lir.CheckedPipeline.RootRequestSet{
        .include_provided_data_exports = roots.include_provided_data_exports,
        .include_internal_static_data = roots.include_internal_static_data,
    };
    errdefer deinitRootRequests(allocator, owned);
    inline for (@typeInfo(lir.CheckedPipeline.RootRequestSet).@"struct".field_names, @typeInfo(lir.CheckedPipeline.RootRequestSet).@"struct".field_types) |field_name, field_type| {
        if (@typeInfo(field_type) == .pointer) {
            @field(owned, field_name) = try allocator.dupe(@typeInfo(field_type).pointer.child, @field(roots, field_name));
        }
    }
    return owned;
}

fn deinitRootRequests(allocator: Allocator, roots: lir.CheckedPipeline.RootRequestSet) void {
    inline for (@typeInfo(lir.CheckedPipeline.RootRequestSet).@"struct".field_names, @typeInfo(lir.CheckedPipeline.RootRequestSet).@"struct".field_types) |field_name, field_type| {
        if (@typeInfo(field_type) == .pointer) allocator.free(@field(roots, field_name));
    }
}

/// The Solved policy compile-time evaluation specializes under when no
/// runtime program shares its specialization, as in `roc check`: a dev
/// build's, so the code it compiles and caches is what a dev build of the
/// same program compiles.
const check_solved_policy = lir.CheckedPipeline.SolvedPolicy.fromTarget(.{
    .inline_mode = lir.CheckedPipeline.dev_inline_mode,
    .spec_constr_clone_inlining = lir.CheckedPipeline.dev_spec_constr_clone_inlining,
});

/// The target compile-time evaluation lowers under. Its Solved policy is
/// that of the program being built, so evaluation runs inside that program's
/// one specialization; inlining and SpecConstr preserve meaning and every
/// function keeps its declared captures (design.md "Stored Function Capture
/// Contract"), so every command evaluates the same roots to the same values
/// and reports. Every other setting is fixed: evaluation runs on the host,
/// runs expects, and hoists every literal conversion.
fn compileTimeTarget(options: Options, solved_policy: lir.CheckedPipeline.SolvedPolicy) lir.CheckedPipeline.TargetConfig {
    var target: lir.CheckedPipeline.TargetConfig = .{
        .target_usize = base.target.TargetUsize.native,
        .specialization_strategy = .lss,
        .checked_module_state = .checking_finalization,
        .comptime_value_reads = true,
        .literal_roots = true,
        .inline_expects = .run,
        // Every LIR setting is a dev build's, so compile-time code is the
        // code a dev build compiles: the rewrites that only speed up the
        // produced program stay off, and tag-case fusion, which bounds list
        // copying, stays on.
        .consume_dead_boxes = true,
        .zero_dict_seed = true,
        // Native dev code always supports a hot-reload session, so its erased
        // callables reserve the hot-reload prefix; an interpreted evaluation
        // reserves none.
        .erased_capture_prefix = if (compilerHostMustUseInterpreterForCtfe()) 0 else builtins.erased_callable.hot_reload_capture_prefix_size,
        .reuse_boxes = false,
        .reads_branch_expectations = false,
        // Specialization records procedure names for every consumer of the
        // program; a runtime consumer's diagnostics read them.
        .site_code_keys = true,
        .owned_proc_signatures = true,
        .post_check_executor = options.post_check_executor,
        .timing = if (options.timing) |timing| &timing.lowering else null,
    };
    solved_policy.applyTo(&target);
    return target;
}

/// Complete checked values in the caller's dependency order, using the
/// released frontend workers.
///
/// Compile-time evaluation specializes the modules' compile-time roots
/// together with `program_roots`, the runtime roots the checked program
/// itself declares, and evaluates the compile-time roots and every literal
/// root that specialization registers, under `compileTimeTarget`. Neither the
/// roots nor the policy depend on the command, so every command that checks
/// a program performs the same evaluation. A runtime consumer
/// (`runtime_roots`, whose requests must be `program_roots`' requests in the
/// same order; see `runtimeRootPositions`) continues that specialization when
/// it evaluated nothing but literal roots of the program roots, and otherwise
/// a specialization of the program roots alone, made after evaluation from
/// the completed values (`planRoots`).
pub fn finalizeProgram(
    allocator: Allocator,
    modules: []const ProgramModule,
    lowering_modules: lir.CheckedPipeline.CheckedModuleSet,
    unfiltered_program_roots: lir.CheckedPipeline.RootRequestSet,
    runtime_roots: lir.CheckedPipeline.RootRequestSet,
    runtime_target: ?lir.CheckedPipeline.TargetConfig,
    unfiltered_options: Options,
) FinalizeError!ProgramSession {
    if (unfiltered_options.dev_progress != null)
        return finalizeReportedProgram(allocator, modules, lowering_modules, unfiltered_program_roots, runtime_roots, runtime_target, unfiltered_options);
    var progress = DevProgressReporter.init(unfiltered_options);
    defer progress.deinit();
    var session_options = unfiltered_options;
    session_options.dev_progress = &progress;
    return finalizeReportedProgram(allocator, modules, lowering_modules, unfiltered_program_roots, runtime_roots, runtime_target, session_options);
}

/// `finalizeProgram` in a session whose progress reporter exists.
fn finalizeReportedProgram(
    allocator: Allocator,
    modules: []const ProgramModule,
    lowering_modules: lir.CheckedPipeline.CheckedModuleSet,
    unfiltered_program_roots: lir.CheckedPipeline.RootRequestSet,
    runtime_roots: lir.CheckedPipeline.RootRequestSet,
    runtime_target: ?lir.CheckedPipeline.TargetConfig,
    unfiltered_options: Options,
) FinalizeError!ProgramSession {
    const total_started_ns = if (unfiltered_options.timing) |timing| timing.start() else 0;
    defer if (unfiltered_options.timing) |timing| timing.finish(total_started_ns, .total);
    if (unfiltered_program_roots.source_modules.len != 0 and unfiltered_program_roots.source_modules.len != unfiltered_program_roots.requests.len)
        finalizationInvariant("program roots omitted their checked owners");
    if (unfiltered_options.strategy == .boxy) return finalizeReportedProgramBoxy(allocator, modules, lowering_modules, unfiltered_program_roots, runtime_roots, runtime_target, unfiltered_options);
    // A literal argument root is the `.boxy` evaluator's: a Solved program
    // neither specializes nor discovers through it, and the `.boxy`
    // evaluator evaluates it here as under `.boxy` (design.md "Literal
    // Arguments").
    const program_roots = try solvedRootRequests(allocator, modules, lowering_modules.root.module.key.digest(), unfiltered_program_roots);
    defer freeSolvedRootRequests(allocator, program_roots, unfiltered_program_roots);
    var options = unfiltered_options;
    options.discovery_roots = try solvedRootRequests(allocator, modules, lowering_modules.root.module.key.digest(), unfiltered_options.discovery_roots);
    defer freeSolvedRootRequests(allocator, options.discovery_roots, unfiltered_options.discovery_roots);
    var debug_events = DebugEvents{ .allocator = allocator };
    defer debug_events.deinit();

    const lss_runtime = if (runtime_target) |target| target.specialization_strategy == .lss else false;
    const demand_driven = options.validate_every_comptime_root;
    const owned_imports = try allocator.dupe(checked.ImportedModuleView, lowering_modules.imports);
    errdefer allocator.free(owned_imports);
    const owned_relations = try allocator.dupe(checked.ImportedModuleView, lowering_modules.root.relation_modules);
    errdefer allocator.free(owned_relations);
    const owned_runtime_roots = try cloneRootRequests(allocator, runtime_roots);
    errdefer deinitRootRequests(allocator, owned_runtime_roots);

    // Values requiring execution all use the selected strategy. Literal
    // argument validation follows once the Solved program's values exist.
    try completeValueFormRoots(allocator, modules, lowering_modules, null, options);
    var plan = try planRoots(allocator, modules, lowering_modules, program_roots, options.discovery_roots, lss_runtime, options.timing);
    defer plan.deinit(allocator);
    var evaluated_literals: LiteralRootIdentities = .empty;
    defer evaluated_literals.deinit(allocator);
    const verify_literals = builtin.mode == .debug and lss_runtime and !plan.continued;
    var specialized = try specializeAndEvaluate(allocator, modules, lowering_modules, program_roots, &plan, runtime_target, options, &debug_events, demand_driven, if (verify_literals) .{ .record = &evaluated_literals } else .none);
    errdefer specialized.deinit();
    try evaluateBoxyValidationRoots(allocator, modules, lowering_modules, options, &debug_events);
    var runtime_stages: ProgramSession.RuntimeStages = .evaluation;
    errdefer switch (runtime_stages) {
        .evaluation => {},
        .respecialized => |*stages| if (stages.*) |*owned| owned.deinit(),
    };
    var runtime_prepared: ?lir.CheckedPipeline.PreparedSolved = specialized.prepared;
    specialized.prepared = null;
    errdefer if (runtime_prepared) |*prepared| prepared.deinit();
    if (lss_runtime and !plan.continued) {
        // Every compile-time root this program demands has completed and is
        // stored in its module, which is where a compilation finding the
        // modules in the checked cache reads it from. The runtime consumer
        // must not depend on which of the two this compilation is, so it
        // continues a program specialized from the stored values, exactly as
        // such a compilation specializes it: every read of a completed value
        // restores the value as a constant. Only the literal roots that
        // specialization registers evaluate again; their outcomes were
        // reported when the evaluation above ran them, which debug builds
        // verify (`LiteralRootCheck`). The discovery roots that evaluation
        // specialized contribute no runtime entrypoint.
        const quiet_modules = try allocator.alloc(ProgramModule, modules.len);
        defer allocator.free(quiet_modules);
        for (modules, quiet_modules) |entry, *quiet| quiet.* = .{ .module = entry.module, .problem_store = null };
        var quiet_unfinalized: QuietUnfinalizedReports = .{ .inner = options.unfinalized_reports };
        var quiet_options = options;
        quiet_options.stderr = null;
        quiet_options.debug_observer = null;
        quiet_options.event_callback = null;
        quiet_options.keep_artifacts = false;
        quiet_options.unfinalized_reports = if (options.unfinalized_reports != null) quiet_unfinalized.reports() else null;
        var quiet_events = DebugEvents{ .allocator = allocator };
        defer quiet_events.deinit();
        if (options.timing) |timing| timing.respecialization_passes.add(1);
        base.dev_diagnostics.countTestWork(.second_specialization, 1);
        var runtime_plan = try planRoots(allocator, quiet_modules, lowering_modules, program_roots, .{}, lss_runtime, options.timing);
        defer runtime_plan.deinit(allocator);
        if (!runtime_plan.continued)
            finalizationInvariant("a runtime program specialized after its evaluation completed demanded a compile-time root again");
        var respecialized = try specializeAndEvaluate(
            allocator,
            quiet_modules,
            lowering_modules,
            program_roots,
            &runtime_plan,
            runtime_target,
            quiet_options,
            &quiet_events,
            demand_driven,
            if (verify_literals) .{ .verify = &evaluated_literals } else .none,
        );
        runtime_prepared = respecialized.prepared;
        respecialized.prepared = null;
        runtime_stages = .{ .respecialized = respecialized.completed };
        respecialized.completed = null;
    }
    sealUndemandedRoots(modules);
    const runtime_positions = try runtimeRootPositions(allocator, program_roots, runtime_roots, lss_runtime);
    var positions_owned = true;
    errdefer if (positions_owned) allocator.free(runtime_positions);
    // Observations replay in sorted order once every root has evaluated.
    try debug_events.appendCached(options.cached_debug_modules);
    for (modules) |entry| try debug_events.appendStored(entry.module);
    try debug_events.persist(modules);
    if (!options.defer_debug_replay) try debug_events.replay(options);
    var retained_root = lowering_modules.root;
    retained_root.relation_modules = owned_relations;
    positions_owned = false;
    const completed = specialized.completed;
    specialized.completed = null;
    return .{
        .allocator = allocator,
        .modules = .{ .root = retained_root, .imports = owned_imports },
        .runtime_requests = owned_runtime_roots.requests,
        .runtime_roots = owned_runtime_roots,
        .runtime_target = runtime_target,
        .completed = completed,
        .runtime_stages = runtime_stages,
        .runtime_prepared = runtime_prepared,
        .runtime_positions = runtime_positions,
    };
}

/// Complete Boxy-only literal argument and interpolation validation after
/// the Solved program, including any pending dependencies it did not demand
/// (design.md "Literal Arguments").
fn evaluateBoxyValidationRoots(
    allocator: Allocator,
    modules: []const ProgramModule,
    lowering_modules: lir.CheckedPipeline.CheckedModuleSet,
    options: Options,
    debug_events: *DebugEvents,
) FinalizeError!void {
    // The pending roots of the first artifact of each checked identity;
    // another artifact of the same identity repeats its results.
    var pending = std.ArrayList(checked_root_graph.Root).empty;
    defer pending.deinit(allocator);
    var any_literal = false;
    var canonical_modules = std.AutoHashMapUnmanaged([32]u8, void).empty;
    defer canonical_modules.deinit(allocator);
    for (modules, 0..) |entry, index| {
        const entry_key = try canonical_modules.getOrPut(allocator, entry.module.key.digest().bytes);
        if (entry_key.found_existing) continue;
        for (entry.module.root_requests.compile_time_schedule.items()) |request_order| {
            const request = entry.module.root_requests.requests.items()[request_order];
            const root_id = compileTimeRootForRequest(entry.module, request);
            const root = entry.module.compile_time_roots.root(root_id);
            if (root.payload != .pending) continue;
            if (root.isBoxyEvaluated()) any_literal = true;
            try pending.append(allocator, .{ .module = @intCast(index), .root = root_id, .request = request });
        }
    }
    if (!any_literal) return;

    const artifacts = try allocator.alloc(*checked.CheckedModuleArtifact, modules.len);
    defer allocator.free(artifacts);
    for (modules, artifacts) |entry, *artifact| artifact.* = entry.module;
    var graph = try checked_root_graph.build(allocator, artifacts, pending.items);
    defer graph.deinit(allocator);
    const chosen = try allocator.alloc(bool, pending.items.len);
    defer allocator.free(chosen);
    var work = std.ArrayList(u32).empty;
    defer work.deinit(allocator);
    for (pending.items, chosen, 0..) |root, *flag, ordinal| {
        flag.* = artifacts[root.module].compile_time_roots.root(root.root).isBoxyEvaluated();
        if (flag.*) try work.append(allocator, @intCast(ordinal));
    }
    while (work.pop()) |ordinal| for (graph.deps[ordinal]) |read| {
        const dep = read.producer;
        if (chosen[dep]) continue;
        chosen[dep] = true;
        try work.append(allocator, dep);
    };
    var selected = std.ArrayList(checked_root_graph.Root).empty;
    defer selected.deinit(allocator);
    for (pending.items, chosen) |root, flag| if (flag) try selected.append(allocator, root);
    if (selected.items.len == 0) return;
    var function_types: checked_root_graph.FunctionTypeMemo = .{};
    defer function_types.deinit(allocator);
    try evaluateRootsBoxy(allocator, modules, lowering_modules, selected.items, options, debug_events, &function_types);
    for (modules) |entry| {
        if (entry.problem_store) |store| try finishPendingExhaustiveness(entry.module, store);
    }
}

/// Report destinations for a specialization whose literal roots an earlier
/// evaluation of the same program already reported: each destination's
/// module, with no store to report to.
const QuietUnfinalizedReports = struct {
    inner: ?UnfinalizedReports,

    fn reports(self: *QuietUnfinalizedReports) UnfinalizedReports {
        return .{ .context = self, .module = module };
    }

    fn module(context: *anyopaque, key: checked.ModuleId) Allocator.Error!ReportDestination {
        const self: *QuietUnfinalizedReports = @ptrCast(@alignCast(context));
        const inner = self.inner orelse finalizationInvariant("a quiet report destination wrapped no destination");
        var destination = try inner.module(inner.context, key);
        destination.problem_store = null;
        return destination;
    }
};

/// The literal roots a specialization registered, each by its definition's
/// content identity: one literal converted at one type.
const LiteralRootIdentities = std.AutoHashMapUnmanaged([32]u8, void);

/// What a specialization does with the identities of the literal roots it
/// registers. A runtime program specialized after its evaluation completed
/// reports no literal root outcome, so it must register only literal roots
/// that evaluation registered, and so reported: debug builds record the
/// evaluation's and verify the runtime program's against them.
const LiteralRootCheck = union(enum) {
    none,
    record: *LiteralRootIdentities,
    verify: *const LiteralRootIdentities,
};

/// What one specialization of a program and the evaluation of its
/// compile-time producers leave: the stages that evaluated them, the Solved
/// program a runtime consumer continues when it shares this one, and how
/// many compile-time roots the program published ahead of its program roots.
const SpecializedProgram = struct {
    completed: ?CompletedStages = null,
    prepared: ?lir.CheckedPipeline.PreparedSolved = null,
    compile_time_root_count: usize = 0,

    fn deinit(self: *SpecializedProgram) void {
        if (self.completed) |*stages| stages.deinit();
        if (self.prepared) |*prepared| prepared.deinit();
        self.* = .{};
    }
};

/// The roots one specialization starts from: the modules' pending
/// compile-time roots, then the program roots an LSS runtime consumer
/// continues, then the discovery roots that can register a literal root.
const RootPlan = struct {
    requests: std.ArrayList(checked.RootRequest) = .empty,
    source_modules: std.ArrayList(checked.ModuleId) = .empty,
    /// The pending compile-time roots, which lead `requests`.
    requested_root_count: usize = 0,
    /// Where the discovery roots start in `requests`.
    discovery_start: usize = 0,
    /// Whether an LSS runtime consumer continues this specialization: the
    /// program roots are specialized in full, ahead of `discovery_start`.
    continued: bool = false,
    literal_demand: ?lir.CheckedPipeline.LiteralDemand.LiteralDemand = null,

    fn deinit(self: *RootPlan, allocator: Allocator) void {
        self.requests.deinit(allocator);
        self.source_modules.deinit(allocator);
        if (self.literal_demand) |*literal| literal.deinit();
        self.* = .{};
    }

    fn appendSelected(
        self: *RootPlan,
        allocator: Allocator,
        root_module: checked.ModuleId,
        roots: lir.CheckedPipeline.RootRequestSet,
        selected: []const usize,
    ) Allocator.Error!void {
        for (selected) |index| {
            try self.requests.append(allocator, roots.requests[index]);
            try self.source_modules.append(allocator, if (roots.source_modules.len == 0) root_module else roots.source_modules[index]);
        }
    }
};

/// Plan the specialization that evaluates the modules' pending compile-time
/// roots and every literal root its program roots and `discovery_roots`
/// register.
///
/// An LSS runtime consumer continues this specialization only when it
/// evaluates no compile-time root and specializes no discovery root. A
/// completed compile-time value restores as a constant in the runtime program
/// (design.md "Runtime Programs Read Stored Values"), and a discovery root
/// does not belong to the runtime program, yet its closures would join the
/// lambda sets the runtime program shares with it. Otherwise this is the
/// specialization `roc check` makes: the program roots are discovery roots
/// too, and the runtime consumer continues a specialization of its own.
fn planRoots(
    allocator: Allocator,
    modules: []const ProgramModule,
    lowering_modules: lir.CheckedPipeline.CheckedModuleSet,
    program_roots: lir.CheckedPipeline.RootRequestSet,
    discovery_roots: lir.CheckedPipeline.RootRequestSet,
    lss_runtime: bool,
    timing: ?*Timing,
) Allocator.Error!RootPlan {
    var plan = RootPlan{};
    errdefer plan.deinit(allocator);
    for (modules) |entry| {
        for (entry.module.root_requests.compile_time_schedule.items()) |request_order| {
            const request = entry.module.root_requests.requests.items()[request_order];
            // A reopened artifact's roots that an earlier compilation
            // evaluated are read from its store like any other module's.
            const root_id = compileTimeRootForRequest(entry.module, request);
            if (!entry.module.compile_time_roots.root(root_id).needsEvaluation(.lss)) continue;
            // A literal argument root and an interpolation conversion root
            // are the `.boxy` evaluator's, which evaluates them beside this
            // program (design.md "Literal Arguments").
            if (entry.module.compile_time_roots.root(root_id).isBoxyEvaluated()) continue;
            try plan.requests.append(allocator, request);
            try plan.source_modules.append(allocator, entry.module.key.digest());
        }
    }
    plan.requested_root_count = plan.requests.items.len;

    const root_module = lowering_modules.root.module.key.digest();
    const checked_modules: lir.CheckedPipeline.LiteralDemand.CheckedModules = .{ .root = lowering_modules.root, .imports = lowering_modules.imports };
    var selected_discovery = std.ArrayList(usize).empty;
    defer selected_discovery.deinit(allocator);
    if (discovery_roots.requests.len != 0) {
        try computeLiteralDemand(allocator, modules, checked_modules, &plan);
        try lir.CheckedPipeline.LiteralDemand.selectDiscoveryRoots(allocator, &plan.literal_demand.?, checked_modules, discovery_roots.requests, discovery_roots.source_modules, &selected_discovery);
    }
    plan.continued = lss_runtime and plan.requested_root_count == 0 and selected_discovery.items.len == 0;

    var candidate_count = discovery_roots.requests.len;
    if (plan.continued) {
        try plan.requests.appendSlice(allocator, program_roots.requests);
        if (program_roots.source_modules.len == 0) {
            try plan.source_modules.appendNTimes(allocator, root_module, program_roots.requests.len);
        } else {
            try plan.source_modules.appendSlice(allocator, program_roots.source_modules);
        }
    }
    plan.discovery_start = plan.requests.items.len;
    if (!plan.continued and program_roots.requests.len != 0) {
        // Without a runtime consumer to continue this specialization, the
        // program roots are discovery roots: compile-time evaluation
        // specializes a runtime body only where it can register a literal
        // root, and lowers none of them for execution (design.md
        // "Demand-Driven Compile-Time Specialization").
        candidate_count += program_roots.requests.len;
        if (plan.literal_demand == null) try computeLiteralDemand(allocator, modules, checked_modules, &plan);
        var selected_program = std.ArrayList(usize).empty;
        defer selected_program.deinit(allocator);
        try lir.CheckedPipeline.LiteralDemand.selectDiscoveryRoots(allocator, &plan.literal_demand.?, checked_modules, program_roots.requests, program_roots.source_modules, &selected_program);
        try plan.appendSelected(allocator, root_module, program_roots, selected_program.items);
    }
    try plan.appendSelected(allocator, root_module, discovery_roots, selected_discovery.items);
    if (plan.literal_demand) |literal| if (timing) |owned_timing| {
        const counters = literal.counters;
        owned_timing.lowering.addDemand(.{
            .program_roots = candidate_count,
            .discovery_roots = plan.requests.items.len - plan.discovery_start,
            .modules = counters.modules,
            .templates = counters.templates,
            .source_templates = counters.source_templates,
            .reaching_templates = counters.reaching_templates,
            .custom_literal_types = counters.custom_literal_types,
        });
    };
    return plan;
}

fn computeLiteralDemand(
    allocator: Allocator,
    modules: []const ProgramModule,
    checked_modules: lir.CheckedPipeline.LiteralDemand.CheckedModules,
    plan: *RootPlan,
) Allocator.Error!void {
    var declared = std.AutoHashMapUnmanaged(lir.CheckedPipeline.LiteralDemand.DeclaredRoot, void).empty;
    defer declared.deinit(allocator);
    for (modules) |entry| {
        for (entry.module.root_requests.compile_time_schedule.items()) |request_order| {
            const request = entry.module.root_requests.requests.items()[request_order];
            try declared.put(allocator, .{ .module = entry.module.key.digest(), .root = compileTimeRootForRequest(entry.module, request) }, {});
        }
    }
    plan.literal_demand = try lir.CheckedPipeline.LiteralDemand.compute(allocator, checked_modules, &declared);
}

/// Specialize the roots `plan` names, and evaluate its compile-time roots
/// and every literal root the specialization registers (see
/// `finalizeProgram`).
fn specializeAndEvaluate(
    allocator: Allocator,
    modules: []const ProgramModule,
    lowering_modules: lir.CheckedPipeline.CheckedModuleSet,
    program_roots: lir.CheckedPipeline.RootRequestSet,
    plan: *RootPlan,
    runtime_target: ?lir.CheckedPipeline.TargetConfig,
    options: Options,
    debug_events: *DebugEvents,
    demand_driven: bool,
    literal_check: LiteralRootCheck,
) FinalizeError!SpecializedProgram {
    const requests = &plan.requests;
    const source_modules = &plan.source_modules;
    const requested_root_count = plan.requested_root_count;
    const continued = plan.continued;

    var result = SpecializedProgram{};
    errdefer result.deinit();
    if (requests.items.len == 0) {
        for (modules) |entry| {
            if (entry.problem_store) |store| try finishPendingExhaustiveness(entry.module, store);
            try entry.module.const_store.verifyComplete();
        }
        return result;
    }
    // The compile-time roots the specialized program publishes, ahead of its
    // program roots: every requested one, or, for a demand-driven program,
    // the ones it demands.
    var demand: ?lir.CheckedPipeline.ComptimeDemand = null;
    defer if (demand) |*owned| owned.deinit();
    var published = PublishedRequests{};
    defer published.deinit(allocator);

    var union_roots = program_roots;
    union_roots.requests = requests.items;
    union_roots.source_modules = source_modules.items;
    // The Monotype producer translates these positions through its selected
    // compile-time prefix before a runtime consumer reads them.
    const union_test_metadata = try allocator.dupe(@typeInfo(@TypeOf(program_roots.test_plan_metadata)).pointer.child, if (continued) program_roots.test_plan_metadata else &.{});
    defer allocator.free(union_test_metadata);
    for (union_test_metadata) |*metadata| metadata.request_index += @intCast(requested_root_count);
    union_roots.test_plan_metadata = union_test_metadata;
    if (!continued) {
        // Discovery roots materialize nothing for a runtime consumer.
        union_roots.include_provided_data_exports = false;
        union_roots.include_internal_static_data = false;
        union_roots.layout_requests = &.{};
        union_roots.static_data_requests = &.{};
    }
    if (plan.literal_demand) |*literal| {
        union_roots.discovery_start = plan.discovery_start;
        union_roots.literal_demand = literal;
    }
    // An LSS runtime consumer continues this specialization, so it is
    // made under the runtime's Solved policy.
    const solved_policy = if (continued) lir.CheckedPipeline.SolvedPolicy.fromTarget(runtime_target.?) else check_solved_policy;
    var host_target = compileTimeTarget(options, solved_policy);
    host_target.demand_driven_comptime_roots = demand_driven;
    host_target.validate_every_comptime_root = options.validate_every_comptime_root;
    const host_lir_policy = lir.CheckedPipeline.LirPolicy.fromTarget(host_target);
    if (runtime_target) |target| {
        host_target.work_metrics = target.work_metrics;
    }
    try options.checkCancelRequest();
    if (options.timing) |timing| timing.specialization_passes.add(1);
    var monotype = lir.CheckedPipeline.prepareCheckedModulesMonotype(allocator, lowering_modules, union_roots, host_target) catch |err| switch (err) {
        error.OutOfMemory => return error.OutOfMemory,
        error.HostedFunctionNotBound => finalizationInvariant("compile-time evaluation required every hosted procedure to be bound"),
    };
    var monotype_owned = true;
    errdefer if (monotype_owned) monotype.deinit();
    switch (literal_check) {
        .none => {},
        .record => |evaluated| {
            var identities = monotype.program.literalRootIdentities();
            while (identities.next()) |identity| try evaluated.put(allocator, identity.bytes, {});
        },
        .verify => |evaluated| {
            var identities = monotype.program.literalRootIdentities();
            while (identities.next()) |identity| {
                if (!evaluated.contains(identity.bytes))
                    finalizationInvariant("a runtime program specialized after its evaluation completed registered a literal root that evaluation did not");
            }
        },
    }
    demand = monotype.takeComptimeDemand();
    const compile_time_root_count = demand.?.root_reads.len;
    result.compile_time_root_count = compile_time_root_count;
    if (!demand_driven and compile_time_root_count != requested_root_count)
        finalizationInvariant("compile-time evaluation published a different count of compile-time roots than it requested");
    if (options.timing) |timing| timing.recordRoots(demand.?);
    try published.init(allocator, modules, monotype.program.rootsView()[0..compile_time_root_count], monotype.program.view().lowering_modules);
    // An LSS runtime consumer continues this Solved program.
    const shares_solved = continued;
    // Function values this program evaluates are stored, and a stored
    // function holds its declared captures. A program with compile-time
    // roots is never a runtime program: `finalizeProgram` specializes the
    // runtime program again, without them.
    monotype.program.retains_declared_captures = compile_time_root_count != 0;
    monotype_owned = false;
    var prepared = try lir.CheckedPipeline.prepareMonotypeToSolved(monotype);
    var prepared_owned = true;
    errdefer if (prepared_owned) prepared.deinit();

    if (compile_time_root_count != 0 or prepared.literalRootCount() != 0) {
        try options.checkCancelRequest();
        // The compile-time roots are published first, so compile-time
        // evaluation's own share of the root plan is the positions before
        // the program roots; its literal roots join it.
        var evaluation_options = options;
        evaluation_options.debug_events = debug_events;
        result.completed = try evaluateStaged(allocator, modules, &published, lowering_modules, &prepared, .{
            .target_usize = host_target.target_usize,
            .erased_capture_prefix = host_target.erased_capture_prefix,
            .inline_expects = host_target.inline_expects,
            .observers = lir.CheckedPipeline.Observers.fromTarget(host_target),
            .lir_policy = host_lir_policy,
        }, compile_time_root_count, evaluation_options);
    } else {
        for (modules) |entry| {
            if (entry.problem_store) |store| try finishPendingExhaustiveness(entry.module, store);
            try entry.module.const_store.verifyComplete();
        }
    }
    prepared_owned = false;
    if (shares_solved) {
        result.prepared = prepared;
    } else {
        prepared.deinit();
    }
    try recordEvaluatedRootReads(allocator, modules, &published, demand.?);
    return result;
}

/// The export interfaces a `.boxy` module unit compiles its calls against.
pub const ExportInterfaces = lir.CheckedPipeline.BoxyExportInterfaces;
/// The names the modules of one link give their workers and nominal types.
pub const ModuleNames = lir.CheckedPipeline.BoxyModuleNames;

/// How a cached module's code reaches this process for compile-time
/// evaluation. A host whose module units carry unit images
/// (`compile.boxy_unit.producesImage`: Linux x86_64, macOS arm64, Windows
/// x86_64 or arm64) loads each unit's
/// image as the cache holds it; every other host composes the unit's pieces
/// into a relocatable object and loads that.
pub const BoxyObjectCode = enum { image, pieces };

/// The form this host loads module objects in.
pub const boxy_object_code: BoxyObjectCode = if (backend.dev.UnitImageLoader != void) .image else .pieces;

/// One imported module's object, loaded into the compiler's process.
pub const BoxyObject = struct {
    /// The module's checked key.
    module: [32]u8,
    /// The module's code, in the form this host loads (`boxy_object_code`):
    /// its unit image, or its pieces, which the evaluator composes into the
    /// object it loads (design.md "Unit Pieces And Whole-Program Dead Code").
    code: union(BoxyObjectCode) {
        image: BoxyImage,
        pieces: *const backend.dev.UnitPieces.Pieces,
    },
    hosted_symbols: []const []const u8,
};

/// A module's unit image and its code locations, both kept alive by the
/// evaluation's object source.
pub const BoxyImage = struct {
    bytes: []align(backend.dev.UnitImage.alignment.toByteUnits()) const u8,
    /// `backend.dev.CodeLocations` over offsets from the start of the
    /// image's text.
    code_locations: []const u8,
    /// `lir.CheckedPipeline.BoxyFunctionMetadata` of the function values the
    /// image's code and data make.
    function_metadata: []const u8,
};

/// A module's imports as objects, and as the views its unit lowers against.
pub const BoxyObjectSet = struct {
    /// Every transitive import's object, each before those of its importers.
    objects: []const BoxyObject,
    views: []const checked.ImportedModuleView,
};

/// Where a `.boxy` evaluation gets the objects of a module's imports, and
/// the executor session it builds the modules' compile-time programs on,
/// alongside the objects' units. Every function runs on the evaluating
/// thread.
pub const BoxyObjectSource = struct {
    context: *anyopaque,
    /// Whether the imports' objects are available, or an import is known
    /// to have none. Asks for the ones not yet asked for.
    ready: *const fn (context: *anyopaque, module: *const checked.CheckedModuleArtifact) FinalizeError!bool,
    /// The objects of `module`'s import closure, which `ready` reported
    /// known. Null when an import has no standalone object in this compilation.
    objects: *const fn (context: *anyopaque, module: *const checked.CheckedModuleArtifact) FinalizeError!?BoxyObjectSet,
    /// Every compile-time root of `module` is complete, so its object can
    /// be built: the evaluation of a module importing it may need it.
    completed: *const fn (context: *anyopaque, module: *const checked.CheckedModuleArtifact) FinalizeError!void,
    /// Build `program` on the session, as soon as it has a worker for it.
    submit: *const fn (context: *anyopaque, program: base.post_check_task_executor.Task) FinalizeError!void,
    /// A completion of a submitted task, if one has finished.
    takeCompletion: *const fn (context: *anyopaque) FinalizeError!?base.post_check_task_executor.Completion,
    /// Wait for the next task of the session, a unit or a submitted one, to
    /// finish. False when none is running: nothing the evaluation waits for
    /// will happen.
    progress: *const fn (context: *anyopaque) FinalizeError!bool,
    /// Abort this evaluation after an error: discard unsubmitted programs and
    /// join submitted work before the evaluator frees its borrowed inputs.
    /// Its bookkeeping allocates nothing; it executes no roots and publishes
    /// no results while accepted preparation tasks finish.
    abort: *const fn (context: *anyopaque, reason: FinalizeError) void,
    interfaces: *ExportInterfaces,
    names: *const ModuleNames,
    /// The lowering the objects were compiled under, which a program calling
    /// into them shares.
    target: lir.CheckedPipeline.TargetConfig,
};

/// Whether a `.boxy` evaluation that links module objects runs a program of
/// `module`'s roots against its imports' objects, and so asks its object
/// source for them (`BoxyObjectSource.ready`): the module has a root still to
/// evaluate under `.boxy` that the checked-value writer does not complete
/// (`completeValueFormRoots`), and no platform requirements
/// (`ModuleEvaluation.links`). A module's checked data decides it, so the
/// objects can be asked for as soon as the module is checked.
pub fn evaluationLinksImportObjects(module: *const checked.CheckedModuleArtifact, value_form_roots: Options.ValueFormRoots) bool {
    if (module.platform_type_inputs.requirements.items().len != 0) return false;
    for (module.root_requests.compile_time_schedule.items()) |request_order| {
        const request = module.root_requests.requests.items()[request_order];
        const root = module.compile_time_roots.root(compileTimeRootForRequest(module, request));
        if (!root.needsEvaluation(.boxy)) continue;
        if (value_form_roots == .write and root.completion == .write_value) continue;
        return true;
    }
    return false;
}

/// The imported objects a `.boxy` evaluation has loaded into this process,
/// each once, which a module's compile-time program calls by symbol. Each
/// object's `CodeLocations` say where a failure in its code happened, exactly
/// as a whole program's own line table does. The evaluating thread loads
/// objects; program-building workers load the demanded images. Registration,
/// loading, symbol lookup and reset use `mutex`.
const BoxyLinkedImages = struct {
    allocator: Allocator,
    mutex: std.atomic.Mutex = .unlocked,
    images: std.ArrayList(LoadedObject) = .empty,
    /// Each image's code, in `images` order.
    code: std.ArrayList([]const u8) = .empty,
    /// Each image's locations, in `images` order: borrowed from a unit
    /// image, owned for a composed object.
    locations: std.ArrayList(backend.dev.CodeLocations) = .empty,
    /// What every loaded unit image exports, by name. A procedure two units
    /// define binds to the first registered provider, regardless of the
    /// workers' load order. Names borrow the images' bytes, which
    /// the evaluation's object source keeps for the compilation.
    exports: switch (boxy_object_code) {
        .image => std.StringHashMapUnmanaged(ImageLoader.Binding),
        .pieces => void,
    } = switch (boxy_object_code) {
        .image => .empty,
        .pieces => {},
    },
    loaded: std.AutoHashMapUnmanaged([32]u8, void) = .empty,
    hosted: std.StringHashMapUnmanaged(usize) = .empty,
    registered: std.AutoHashMapUnmanaged([32]u8, void) = .empty,
    candidates: std.ArrayList(Candidate) = .empty,
    providers: std.StringHashMapUnmanaged(usize) = .empty,
    /// The registered unit images' function metadata, by module.
    function_metadata: std.AutoHashMapUnmanaged([32]u8, []const u8) = .empty,
    /// The index of each unit's function metadata a stored function value
    /// has named, by module.
    function_indexes: std.AutoHashMapUnmanaged([32]u8, *FunctionIndex) = .empty,
    /// What the function metadata of each image a program storing function
    /// values selected describes, by loaded address.
    origins: std.AutoHashMapUnmanaged(usize, Origin) = .empty,
    /// The constant stores of the modules whose objects are registered, by
    /// image digest, and the stored images the loaded images' pool imports
    /// name, placed once each (design.md "Constant Pool").
    pool_index: ?check.ConstStore.ImageIndex = null,
    pool: switch (boxy_object_code) {
        .image => ?ImageLoader.Pool,
        .pieces => void,
    } = switch (boxy_object_code) {
        .image => null,
        .pieces => {},
    },

    /// The unit a loaded address belongs to, and what is there: a procedure,
    /// or a type table or capture-record descriptor by its ordinal in the
    /// unit's metadata.
    const Origin = struct { owner: [32]u8, what: union(enum) { function: lir.LIR.ProcIdentity, data: u32 } };

    const FunctionIndex = lir.CheckedPipeline.BoxyFunctionMetadata.MetadataIndex;

    const Candidate = struct {
        object: BoxyImage,
        module: [32]u8,
        view: backend.dev.UnitImage.View,
        dependencies: []const usize,
        loaded_index: ?usize = null,
        /// Whether `origins` holds what the image's metadata describes.
        origins_indexed: bool = false,
    };

    /// Owned by one program. Neither array changes when other workers load
    /// images, and every image reachable through code or data is included.
    const Selection = struct {
        indices: []const usize = &.{},
        images: []const Image = &.{},

        const Image = struct { code: []const u8, locations: backend.dev.CodeLocations };

        fn codeAt(self: Selection, address: usize) ?struct { locations: backend.dev.CodeLocations, offset: u32 } {
            for (self.images) |image| {
                const start = @intFromPtr(image.code.ptr);
                if (address >= start and address - start < image.code.len)
                    return .{ .locations = image.locations, .offset = @intCast(address - start) };
            }
            return null;
        }

        fn deinit(self: Selection, allocator: Allocator) void {
            allocator.free(self.indices);
            allocator.free(self.images);
        }
    };

    const ImageLoader = backend.dev.UnitImageLoader;
    const LoadedObject = switch (boxy_object_code) {
        .image => ImageLoader.Loaded,
        .pieces => object_image.Image,
    };

    fn deinit(self: *BoxyLinkedImages) void {
        if (comptime !compilerHostMustUseInterpreterForCtfe()) for (self.images.items) |*image| switch (boxy_object_code) {
            .image => image.unload(),
            .pieces => image.deinit(),
        };
        switch (boxy_object_code) {
            .image => if (self.pool) |*pool| pool.deinit(),
            .pieces => {},
        }
        if (self.pool_index) |*index| index.deinit();
        self.images.deinit(self.allocator);
        self.code.deinit(self.allocator);
        switch (boxy_object_code) {
            .image => self.exports.deinit(self.allocator),
            .pieces => for (self.locations.items) |locations| self.allocator.free(locations.bytes),
        }
        self.locations.deinit(self.allocator);
        self.loaded.deinit(self.allocator);
        var names = self.hosted.keyIterator();
        while (names.next()) |name| self.allocator.free(name.*);
        self.hosted.deinit(self.allocator);
        self.registered.deinit(self.allocator);
        for (self.candidates.items) |candidate| self.allocator.free(candidate.dependencies);
        self.candidates.deinit(self.allocator);
        self.providers.deinit(self.allocator);
        self.function_metadata.deinit(self.allocator);
        var indexes = self.function_indexes.valueIterator();
        while (indexes.next()) |index| {
            index.*.deinit(self.allocator);
            self.allocator.destroy(index.*);
        }
        self.function_indexes.deinit(self.allocator);
        self.origins.deinit(self.allocator);
    }

    fn lock(self: *BoxyLinkedImages) void {
        while (!self.mutex.tryLock()) std.atomic.spinLoopHint();
    }

    /// Register the constant stores of `views`, the modules whose objects a
    /// program links against, where the loaded images' pool imports are
    /// found.
    fn addStores(self: *BoxyLinkedImages, views: []const checked.ImportedModuleView) FinalizeError!void {
        if (comptime boxy_object_code == .pieces) return;
        self.lock();
        defer self.mutex.unlock();
        if (self.pool_index == null) self.pool_index = .init(self.allocator);
        for (views) |view| try self.pool_index.?.addStore(view.const_store);
    }

    /// The stored image whose digest is `digest`, under the lock a load
    /// holds.
    fn findPoolImage(context: *anyopaque, digest: [32]u8) error{OutOfMemory}!?backend.dev.UnitImage.PoolImage {
        const self: *BoxyLinkedImages = @ptrCast(@alignCast(context));
        const index = if (self.pool_index) |*registered| registered else return null;
        const image = try index.find(digest) orelse return null;
        return .{ .bytes = image.bytes, .pointers = image.pointers, .alignment = image.alignment };
    }

    /// Register imports-first producer records without mapping executable
    /// memory. Provider choice is independent of which worker requests it.
    fn prepare(self: *BoxyLinkedImages, objects: []const BoxyObject, timing: ?*Timing) FinalizeError!void {
        if (comptime boxy_object_code == .pieces) return self.load(objects, timing);
        self.lock();
        defer self.mutex.unlock();
        for (objects) |object| {
            if (self.registered.contains(object.module)) continue;
            for (object.hosted_symbols) |symbol| {
                if (self.hosted.contains(symbol)) continue;
                const owned = try self.allocator.dupe(u8, symbol);
                errdefer self.allocator.free(owned);
                try self.hosted.put(self.allocator, owned, self.candidates.items.len);
            }
            const view = backend.dev.UnitImage.View.init(object.code.image.bytes) catch finalizationInvariant("an admitted unit image does not read");
            var dependencies = std.AutoArrayHashMapUnmanaged(usize, void).empty;
            defer dependencies.deinit(self.allocator);
            for (view.imports()) |import| {
                // A stored image is the constant pool's, not an object's.
                if (import.flags & backend.dev.UnitImage.import_pool != 0) continue;
                const name = view.name(import.name);
                if (backend.dev.HostSplice.hostFunction(name) != null) continue;
                if (self.providers.get(name)) |provider| {
                    try dependencies.put(self.allocator, provider, {});
                } else if (!self.hosted.contains(name) and import.flags & backend.dev.UnitImage.symbol_weak == 0) {
                    finalizationInvariantFmt("an imports-first CTFE image imports {s} before its provider", .{name});
                }
            }
            const owned_dependencies = try self.allocator.dupe(usize, dependencies.keys());
            self.candidates.append(self.allocator, .{ .object = object.code.image, .view = view, .dependencies = owned_dependencies, .module = object.module }) catch |err| {
                self.allocator.free(owned_dependencies);
                return err;
            };
            try self.function_metadata.put(self.allocator, object.module, object.code.image.function_metadata);
            const index = self.candidates.items.len - 1;
            const symbols = view.symbols();
            for (view.exports()) |export_index| {
                const entry = try self.providers.getOrPut(self.allocator, view.name(symbols[export_index].name));
                if (!entry.found_existing) entry.value_ptr.* = index;
            }
            try self.registered.put(self.allocator, object.module, {});
        }
    }

    /// Load whole images in producer order, following every image import,
    /// including data and callback references. No atom layout is rewritten.
    /// `stores_functions` says whether the program stores function values,
    /// whose code and data the selected images hold.
    fn select(self: *BoxyLinkedImages, allocator: Allocator, names: []const []const u8, stores_functions: bool, timing: ?*Timing) FinalizeError!Selection {
        self.lock();
        defer self.mutex.unlock();
        if (comptime boxy_object_code == .pieces) {
            const selected = try allocator.alloc(Selection.Image, self.code.items.len);
            for (selected, self.code.items, self.locations.items) |*image, code, locations|
                image.* = .{ .code = code, .locations = locations };
            return .{ .images = selected };
        }
        var needed = std.AutoArrayHashMapUnmanaged(usize, void).empty;
        defer needed.deinit(allocator);
        for (names) |name| if (self.providers.get(name)) |index| {
            try needed.put(allocator, index, {});
        };
        var cursor: usize = 0;
        while (cursor < needed.count()) : (cursor += 1) {
            const index = needed.keys()[cursor];
            for (self.candidates.items[index].dependencies) |dependency| try needed.put(allocator, dependency, {});
        }
        // The producer supplied imports-first objects, so their registered
        // indices are a topological order. Sorting needs no graph recovery.
        const indices = try allocator.dupe(usize, needed.keys());
        errdefer allocator.free(indices);
        std.mem.sort(usize, indices, {}, std.sort.asc(usize));
        const selected = try allocator.alloc(Selection.Image, needed.count());
        errdefer allocator.free(selected);
        var newly_loaded: usize = 0;
        for (indices, selected) |*loaded_index, *image| {
            const index = loaded_index.*;
            const candidate = &self.candidates.items[index];
            if (candidate.loaded_index == null) {
                try self.images.ensureUnusedCapacity(self.allocator, 1);
                try self.code.ensureUnusedCapacity(self.allocator, 1);
                try self.locations.ensureUnusedCapacity(self.allocator, 1);
                try self.loadImage(candidate, index, timing);
                candidate.loaded_index = self.images.items.len - 1;
                newly_loaded += 1;
            }
            if (stores_functions and !candidate.origins_indexed) {
                try self.indexOrigins(candidate);
                candidate.origins_indexed = true;
            }
            loaded_index.* = candidate.loaded_index.?;
            image.* = .{ .code = self.code.items[loaded_index.*], .locations = self.locations.items[loaded_index.*] };
        }
        if (base.dev_diagnostics.isSet(.trace_boxy_work)) std.debug.print("boxy-work: CTFE images: {d} available, {d} reached, {d} newly loaded\n", .{ self.candidates.items.len, indices.len, newly_loaded });
        Timing.addCount(timing, .images_selected, indices.len);
        Timing.addCount(timing, .images_loaded, newly_loaded);
        return .{ .indices = indices, .images = selected };
    }

    fn load(self: *BoxyLinkedImages, objects: []const BoxyObject, timing: ?*Timing) FinalizeError!void {
        self.lock();
        defer self.mutex.unlock();
        for (objects) |object| {
            if ((try self.loaded.getOrPut(self.allocator, object.module)).found_existing) continue;
            for (object.hosted_symbols) |symbol| {
                if (self.hosted.contains(symbol)) continue;
                const owned = try self.allocator.dupe(u8, symbol);
                errdefer self.allocator.free(owned);
                try self.hosted.put(self.allocator, owned, self.images.items.len);
            }
            try self.images.ensureUnusedCapacity(self.allocator, 1);
            try self.code.ensureUnusedCapacity(self.allocator, 1);
            try self.locations.ensureUnusedCapacity(self.allocator, 1);
            switch (boxy_object_code) {
                .image => unreachable, // image hosts register and select instead
                .pieces => try self.loadPieces(object.code.pieces, timing),
            }
        }
    }

    /// Load a unit image as the cache holds it. It holds every procedure of
    /// its unit: a module's roots may call any export, and each procedure is
    /// found by its symbol.
    fn loadImage(self: *BoxyLinkedImages, candidate: *const Candidate, provider: usize, timing: ?*Timing) FinalizeError!void {
        const load_started_ns = if (timing) |active| nowNs(active.std_io) else 0;
        const object = candidate.object;
        // The image and its code locations were read when their cache
        // entry was admitted, or built by this compilation; a library
        // unit's entry always files code locations.
        std.debug.assert(object.code_locations.len != 0);
        const view = candidate.view;
        var diagnostic: ImageLoader.Diagnostic = .{};
        var binding_context = ImportContext{ .images = self, .provider = provider };
        if (self.pool == null) self.pool = .{ .gpa = self.allocator, .source = .{ .context = self, .find = findPoolImage } };
        var image = ImageLoader.load(self.allocator, view, .{ .context = &binding_context, .resolve = resolveImport, .pool = &self.pool.? }, &diagnostic) catch |err| switch (err) {
            error.OutOfMemory => return error.OutOfMemory,
            error.FlushInstructionCacheFailed => return error.FlushInstructionCacheFailed,
            error.UndefinedImport => finalizationInvariantFmt("a cached Boxy module's image imports {s}, which nothing loaded defines", .{diagnostic.name}),
            error.SiteOutOfRange => finalizationInvariantFmt("a cached Boxy module's image has a reference to '{s}' out of its field's reach", .{diagnostic.name}),
        };
        errdefer image.unload();
        (backend.dev.CodeLocations{ .bytes = object.code_locations }).dumpAllocationMap(@intFromPtr(image.text().ptr));
        const symbols = view.symbols();
        try self.exports.ensureUnusedCapacity(self.allocator, @intCast(view.exports().len));
        for (view.exports()) |index| {
            const symbol = symbols[index];
            if (self.providers.get(view.name(symbol.name)).? != provider) continue;
            const entry = self.exports.getOrPutAssumeCapacity(view.name(symbol.name));
            if (entry.found_existing) continue;
            entry.value_ptr.* = .{ .address = image.symbolAddress(symbol), .function = symbol.type == @backingInt(backend.dev.UnitImage.SymbolType.func) };
        }
        self.images.appendAssumeCapacity(image);
        self.code.appendAssumeCapacity(image.text());
        self.locations.appendAssumeCapacity(.{ .bytes = object.code_locations });
        if (timing) |active| active.finishUnitStep(load_started_ns, &active.unit_load_ns);
    }

    /// Record what `candidate`'s metadata describes in its loaded image, under
    /// `select`'s lock.
    fn indexOrigins(self: *BoxyLinkedImages, candidate: *const Candidate) Allocator.Error!void {
        const image = &self.images.items[candidate.loaded_index.?];
        const symbols = candidate.view.symbols();
        // The unit's build encoded the metadata from this image's symbols, and
        // a debug compiler checked a restored entry's.
        const metadata = lir.CheckedPipeline.BoxyFunctionMetadata.MetadataView.init(candidate.object.function_metadata) catch finalizationInvariant("an admitted unit's function metadata does not read");
        const owner = candidate.module;
        try self.origins.ensureUnusedCapacity(self.allocator, metadata.function_count + metadata.table_count + metadata.record_count);
        var functions = metadata.functions();
        while (functions.next()) |function| {
            self.origins.putAssumeCapacity(image.symbolAddress(symbols[function.symbol]), .{ .owner = owner, .what = .{ .function = function.identity } });
        }
        for ([_]@TypeOf(metadata.tableSymbols()){ metadata.tableSymbols(), metadata.recordSymbols() }) |data| {
            var data_symbols = data;
            var ordinal: u32 = 0;
            while (data_symbols.next()) |symbol| : (ordinal += 1) {
                self.origins.putAssumeCapacity(image.symbolAddress(symbols[symbol]), .{ .owner = owner, .what = .{ .data = ordinal } });
            }
        }
    }

    fn metadataFor(raw: *anyopaque, owner: [32]u8) Allocator.Error!*const FunctionIndex {
        const self: *BoxyLinkedImages = @ptrCast(@alignCast(raw));
        self.lock();
        defer self.mutex.unlock();
        if (self.function_indexes.get(owner)) |known| return known;
        const metadata = self.function_metadata.get(owner) orelse finalizationInvariant("a loaded unit has no function metadata");
        const index = try self.allocator.create(FunctionIndex);
        errdefer self.allocator.destroy(index);
        index.* = try FunctionIndex.init(self.allocator, metadata);
        errdefer index.deinit(self.allocator);
        try self.function_indexes.put(self.allocator, owner, index);
        return index;
    }

    fn originAt(self: *BoxyLinkedImages, address: usize) ?Origin {
        self.lock();
        defer self.mutex.unlock();
        return self.origins.get(address);
    }

    fn dataAt(raw: *anyopaque, address: usize) ?lir.CheckedPipeline.BoxyFunctionMetadata.MetadataSource.DataOrigin {
        const self: *BoxyLinkedImages = @ptrCast(@alignCast(raw));
        const origin = self.originAt(address) orelse return null;
        return switch (origin.what) {
            .data => |ordinal| .{ .owner = origin.owner, .ordinal = ordinal },
            .function => finalizationInvariant("a function value's type table is at a procedure's address"),
        };
    }

    /// Compose a unit's pieces into an object and load it. The object holds
    /// every piece of the unit: a module's roots may call any export, and
    /// each procedure is found by its symbol.
    fn loadPieces(self: *BoxyLinkedImages, pieces: *const backend.dev.UnitPieces.Pieces, timing: ?*Timing) FinalizeError!void {
        const compose_started_ns = if (timing) |active| nowNs(active.std_io) else 0;
        var compiler = backend.ObjectFileCompiler.init(self.allocator);
        var composed = compiler.composeObject(&.{pieces}, backend.dev.LirCodeGenMod.host_lir_codegen_target, .{
            .global_procs = true,
            .capture_code_locations = true,
        }) catch |err| switch (err) {
            error.OutOfMemory => return error.OutOfMemory,
            else => finalizationInvariantFmt("a cached Boxy module's pieces would not compose: {s}", .{@errorName(err)}),
        };
        defer composed.deinit();
        if (timing) |active| active.finishUnitStep(compose_started_ns, &active.unit_compose_ns);
        const load_started_ns = if (timing) |active| nowNs(active.std_io) else 0;
        var image = object_image.Image.load(self.allocator, composed.object_bytes, .{ .context = self, .resolve = resolve }) catch |err| switch (err) {
            error.OutOfMemory => return error.OutOfMemory,
            else => finalizationInvariantFmt("a cached Boxy module object would not load: {s}", .{@errorName(err)}),
        };
        errdefer image.deinit();
        const locations = try self.allocator.dupe(u8, composed.code_locations);
        self.images.appendAssumeCapacity(image);
        self.code.appendAssumeCapacity(image.code);
        self.locations.appendAssumeCapacity(.{ .bytes = locations });
        if (timing) |active| active.finishUnitStep(load_started_ns, &active.unit_load_ns);
    }

    /// The address an object's or a program's reference to `name` binds to.
    fn lookup(self: *BoxyLinkedImages, name: []const u8) ?usize {
        self.lock();
        defer self.mutex.unlock();
        return self.lookupLocked(name);
    }

    fn lookupLocked(self: *const BoxyLinkedImages, name: []const u8) ?usize {
        switch (boxy_object_code) {
            .image => return if (self.exports.get(name)) |binding| binding.address else null,
            .pieces => {
                for (self.images.items) |*image| if (image.lookupAddress(name)) |address| return address;
                return null;
            },
        }
    }

    /// Bind a reference of an object being loaded, under `load`'s lock.
    fn resolve(context: ?*anyopaque, name: []const u8) ?usize {
        const self: *BoxyLinkedImages = @ptrCast(@alignCast(context.?));
        if (backend.dev.HostSplice.hostFunction(name)) |address| return address;
        if (self.lookupLocked(name)) |address| return address;
        if (self.hosted.contains(name)) return @intFromPtr(&hostedCallAtCompileTime);
        return null;
    }

    const ImportContext = struct { images: *BoxyLinkedImages, provider: usize };

    /// Bind only providers present when this imports-first image was
    /// registered. A weak import with no provider must not start binding to
    /// an unrelated later image merely because another worker loaded it.
    fn resolveImport(context: *anyopaque, name: []const u8) ?ImageLoader.Binding {
        const binding: *const ImportContext = @ptrCast(@alignCast(context));
        const self = binding.images;
        if (backend.dev.HostSplice.hostFunction(name)) |address| return .{ .address = address, .function = true };
        if (self.providers.get(name)) |provider| {
            if (provider < binding.provider) return self.exports.get(name) orelse finalizationInvariant("a demanded image's provider was not loaded first");
        }
        if (self.hosted.get(name)) |registered_at| {
            if (registered_at <= binding.provider) return .{ .address = @intFromPtr(&hostedCallAtCompileTime), .function = true };
        }
        return null;
    }

    fn external(context: *const anyopaque, name: []const u8) ?usize {
        const self: *BoxyLinkedImages = @ptrCast(@alignCast(@constCast(context)));
        return self.lookup(name);
    }

    fn hostedCallAtCompileTime() callconv(.c) noreturn {
        finalizationInvariant("compile-time code called a hosted function");
    }
};

/// The target a `.boxy` compile-time evaluator lowers a module's roots under:
/// every setting is a dev build's, so compile-time code is the code a
/// `--specialize=no` dev build compiles, and each lowering is marked as the
/// evaluator's (`TargetConfig.boxy_compile_time`).
fn boxyCompileTimeTarget(options: Options) lir.CheckedPipeline.TargetConfig {
    return .{
        .target_usize = base.target.TargetUsize.native,
        .specialization_strategy = .boxy,
        .boxy_compile_time = true,
        .checked_module_state = .checking_finalization,
        .inline_expects = .run,
        .list_in_place_map = true,
        .reads_branch_expectations = false,
        .erased_capture_prefix = if (compilerHostMustUseInterpreterForCtfe()) 0 else builtins.erased_callable.hot_reload_capture_prefix_size,
        .post_check_executor = options.post_check_executor,
        .timing = if (options.timing) |timing| &timing.lowering else null,
    };
}

/// The target of a module's compile-time program linked against `source`'s
/// objects: their lowering, so the two call each other, as a module unit
/// that lowers only what its roots reach.
fn boxyLinkedCompileTimeTarget(source: BoxyObjectSource, options: Options) lir.CheckedPipeline.TargetConfig {
    var target = source.target;
    target.boxy_compile_time = true;
    target.boxy_unit = .{ .imports = source.interfaces, .root = false, .names = source.names };
    target.checked_module_state = .checking_finalization;
    target.post_check_executor = options.post_check_executor;
    target.timing = if (options.timing) |timing| &timing.lowering else null;
    return target;
}

/// The scheduler of a graph whose producers are all distinct.
const IdentityScheduler = struct {
    fn canonical(_: IdentityScheduler, ordinal: usize) usize {
        return ordinal;
    }
};

/// Complete the modules' pending compile-time roots with the `.boxy`
/// compile-time evaluator (design.md "Compile-Time Evaluation Strategy"):
/// each module's roots are lowered as one `.boxy` program whose roots read
/// each other through compile-time value slots and read earlier modules'
/// values from their constant stores, and run in the order the values they
/// read give them, from the checked modules alone (`checked_root_graph`).
/// A root whose value holds a function runs in a Boxy program that retains
/// the producer metadata needed to store its captures and type descriptors.
/// Those programs and their dependencies are prepared on the same scheduler;
/// their completed values are stored before the module's ordinary program.
///
/// The runtime consumer of a `.boxy` program lowers from the checked
/// modules once every root is stored, so the session carries no specialized
/// program and no completed stages.
fn finalizeProgramBoxy(
    allocator: Allocator,
    modules: []const ProgramModule,
    lowering_modules: lir.CheckedPipeline.CheckedModuleSet,
    program_roots: lir.CheckedPipeline.RootRequestSet,
    runtime_roots: lir.CheckedPipeline.RootRequestSet,
    runtime_target: ?lir.CheckedPipeline.TargetConfig,
    options: Options,
) FinalizeError!ProgramSession {
    if (options.dev_progress != null)
        return finalizeReportedProgramBoxy(allocator, modules, lowering_modules, program_roots, runtime_roots, runtime_target, options);
    var progress = DevProgressReporter.init(options);
    defer progress.deinit();
    var session_options = options;
    session_options.dev_progress = &progress;
    return finalizeReportedProgramBoxy(allocator, modules, lowering_modules, program_roots, runtime_roots, runtime_target, session_options);
}

/// `finalizeProgramBoxy` in a session whose progress reporter exists.
fn finalizeReportedProgramBoxy(
    allocator: Allocator,
    modules: []const ProgramModule,
    lowering_modules: lir.CheckedPipeline.CheckedModuleSet,
    program_roots: lir.CheckedPipeline.RootRequestSet,
    runtime_roots: lir.CheckedPipeline.RootRequestSet,
    runtime_target: ?lir.CheckedPipeline.TargetConfig,
    options: Options,
) FinalizeError!ProgramSession {
    var debug_events = DebugEvents{ .allocator = allocator };
    defer debug_events.deinit();
    if (options.early_evaluation) |early| try debug_events.adopt(&early.debug_events);
    const owned_imports = try allocator.dupe(checked.ImportedModuleView, lowering_modules.imports);
    errdefer allocator.free(owned_imports);
    const owned_relations = try allocator.dupe(checked.ImportedModuleView, lowering_modules.root.relation_modules);
    errdefer allocator.free(owned_relations);
    const owned_runtime_roots = try cloneRootRequests(allocator, runtime_roots);
    errdefer deinitRootRequests(allocator, owned_runtime_roots);

    // Every module whose program runs against its imports' objects asks for
    // them first, so the units not yet built build while this thread
    // completes the value-form roots and prepares the root graph.
    if (options.boxy_objects) |source| for (modules) |entry| {
        if (evaluationLinksImportObjects(entry.module, options.value_form_roots)) _ = try source.ready(source.context, entry.module);
    };
    try completeValueFormRoots(allocator, modules, lowering_modules, null, options);
    // The pending roots of the first artifact of each checked identity;
    // another artifact of the same identity repeats its results.
    var roots = std.ArrayList(checked_root_graph.Root).empty;
    defer roots.deinit(allocator);
    var canonical_modules = std.AutoHashMapUnmanaged([32]u8, void).empty;
    defer canonical_modules.deinit(allocator);
    for (modules, 0..) |entry, index| {
        const entry_key = try canonical_modules.getOrPut(allocator, entry.module.key.digest().bytes);
        if (entry_key.found_existing) continue;
        for (entry.module.root_requests.compile_time_schedule.items()) |request_order| {
            const request = entry.module.root_requests.requests.items()[request_order];
            const root_id = compileTimeRootForRequest(entry.module, request);
            if (!entry.module.compile_time_roots.root(root_id).needsEvaluation(.boxy)) continue;
            try roots.append(allocator, .{ .module = @intCast(index), .root = root_id, .request = request });
        }
    }

    var function_types: checked_root_graph.FunctionTypeMemo = .{};
    defer function_types.deinit(allocator);
    try evaluateRootsBoxy(allocator, modules, lowering_modules, roots.items, options, &debug_events, &function_types);
    // Every root is complete: a runtime program restores each value from
    // its module's store, and every literal of a generic body converts
    // through its literal argument (design.md "Literal Arguments").
    for (modules) |entry| {
        if (entry.problem_store) |store| try finishPendingExhaustiveness(entry.module, store);
        try entry.module.const_store.verifyComplete();
    }
    const runtime_positions = try runtimeRootPositions(allocator, program_roots, runtime_roots, false);
    var positions_owned = true;
    errdefer if (positions_owned) allocator.free(runtime_positions);
    try debug_events.appendCached(options.cached_debug_modules);
    for (modules) |entry| try debug_events.appendStored(entry.module);
    try debug_events.persist(modules);
    if (!options.defer_debug_replay) try debug_events.replay(options);
    var retained_root = lowering_modules.root;
    retained_root.relation_modules = owned_relations;
    positions_owned = false;
    return .{
        .allocator = allocator,
        .modules = .{ .root = retained_root, .imports = owned_imports },
        .runtime_requests = owned_runtime_roots.requests,
        .runtime_roots = owned_runtime_roots,
        .runtime_target = runtime_target,
        .completed = null,
        .runtime_stages = .evaluation,
        .runtime_prepared = null,
        .runtime_positions = runtime_positions,
    };
}

/// Complete every pending value-form root of `modules` with the checked-value
/// writer (design.md "Value-Form Roots"): store its value from its checked
/// expression, and from the stored values of the constants it reads, by the
/// plan, layout and stored type the `.boxy` evaluator would store it by
/// (`BoxyValueSchema`). Such a root reads only roots the writer completes, so
/// it completes before any root an evaluator runs, and none of them waits
/// for it. The roots of a module it reads complete before it: the module's
/// own, because the writer completes the roots that read other constants
/// after the rest, each after the ones it reads, and an imported module's,
/// because the writer completes a module after its imports.
/// It completes pending value-form roots before either evaluator runs.
/// Every artifact of one checked identity owns its own store, so each
/// completes its own roots.
fn completeValueFormRoots(
    allocator: Allocator,
    modules: []const ProgramModule,
    lowering_modules: lir.CheckedPipeline.CheckedModuleSet,
    /// A schema holding `lowering_modules` already, which the caller keeps;
    /// otherwise one is made for them when a root needs it.
    shared_schema: ?*lir.CheckedPipeline.BoxyValueSchema,
    options: Options,
) FinalizeError!void {
    switch (options.value_form_roots) {
        .write => {},
        .evaluate => {
            if (!builtin.is_test) finalizationInvariant("a compilation outside the tests handed value-form roots to the evaluator");
            return;
        },
    }
    const started = Timing.startStep(options.timing);
    defer Timing.finishStep(options.timing, started, .value_form_roots);
    var writing = ValueFormWriting{
        .allocator = allocator,
        .lowering_modules = lowering_modules,
        .shared_schema = shared_schema,
        .options = options,
    };
    defer writing.deinit();
    for (modules, 0..) |entry, index| {
        const module = entry.module;
        var module_writing = ValueFormModuleWriting{ .writing = &writing, .module = module };
        defer module_writing.deinit();
        // The roots reading nothing, then those reading other constants, in
        // an order that completes each after the roots of this module it
        // reads.
        var readers = std.ArrayList(checked.RootRequest).empty;
        defer readers.deinit(allocator);
        for (module.root_requests.compile_time_schedule.items()) |request_order| {
            const request = module.root_requests.requests.items()[request_order];
            const root = module.compile_time_roots.root(compileTimeRootForRequest(module, request));
            if (!valueFormRootPending(root, options.strategy)) continue;
            if (root.reads_constants) {
                try readers.append(allocator, request);
                continue;
            }
            try module_writing.write(request);
        }
        if (readers.items.len != 0) {
            const order = try valueFormReaderOrder(allocator, module, readers.items);
            defer allocator.free(order);
            for (order) |position| try module_writing.write(readers.items[position]);
        }
        // A module whose every root is now complete can have its object
        // built; its importers' programs may be waiting for it. The first
        // artifact of a checked identity speaks for the others.
        if (module_writing.writer == null) continue;
        const source = options.boxy_objects orelse continue;
        if (module.hasUnevaluatedRequests(.boxy)) continue;
        const first = for (modules[0..index]) |earlier| {
            if (earlier.module.key.digest().eql(module.key.digest())) break false;
        } else true;
        if (first) try source.completed(source.context, module);
    }
    if (options.timing) |timing| timing.roots_completed_directly.add(writing.completed);
}

/// Whether the checked-value writer still completes `root` under `strategy`
/// (`completeValueFormRoots`).
fn valueFormRootPending(root: checked.CompileTimeRoot, strategy: base.SpecializationStrategy) bool {
    if (root.completion != .write_value) return false;
    return switch (strategy) {
        .boxy => root.needsEvaluation(.boxy),
        .lss => root.payload == .pending,
    };
}

/// The schema `completeValueFormRoots` writes by, made when a root first
/// needs it unless the caller holds one, and the count of roots written.
const ValueFormWriting = struct {
    allocator: Allocator,
    lowering_modules: lir.CheckedPipeline.CheckedModuleSet,
    shared_schema: ?*lir.CheckedPipeline.BoxyValueSchema,
    options: Options,
    schema: ?lir.CheckedPipeline.BoxyValueSchema = null,
    completed: u64 = 0,

    fn deinit(self: *ValueFormWriting) void {
        if (self.schema) |*owned| owned.deinit();
    }

    fn activeSchema(self: *ValueFormWriting) Allocator.Error!*lir.CheckedPipeline.BoxyValueSchema {
        if (self.shared_schema) |shared| return shared;
        if (self.schema == null) {
            const schema_started = Timing.startStep(self.options.timing);
            self.schema = try lir.CheckedPipeline.BoxyValueSchema.init(self.allocator, self.lowering_modules, boxyCompileTimeTarget(self.options).target_usize);
            Timing.finishStep(self.options.timing, schema_started, .value_form_schema);
        }
        return &self.schema.?;
    }
};

/// The checked-value writer of one module's value-form roots, made when the
/// module's first root is written.
const ValueFormModuleWriting = struct {
    writing: *ValueFormWriting,
    module: *checked.CheckedModuleArtifact,
    writer: ?ConstStoreWriter.Writer = null,

    fn deinit(self: *ValueFormModuleWriting) void {
        if (self.writer) |*owned| owned.deinit();
    }

    /// Store the value-form root `request` asks for and complete it.
    fn write(self: *ValueFormModuleWriting, request: checked.RootRequest) FinalizeError!void {
        const module = self.module;
        const options = self.writing.options;
        const root_id = compileTimeRootForRequest(module, request);
        const root = module.compile_time_roots.root(root_id);
        const schema = try self.writing.activeSchema();
        if (self.writer == null) self.writer = ConstStoreWriter.Writer.initChecked(self.writing.allocator, module, .{
            .bodies = module.bodies(),
            .schema = schema,
        });
        const writer = &self.writer.?;
        const root_schema_started = Timing.startStep(options.timing);
        const root_schema = try schema.root(module.key.digest(), request);
        Timing.finishStep(options.timing, root_schema_started, .value_form_root_schemas);
        const root_type = try writer.storeType(root_schema.ret_type);
        const payload: checked.CompileTimeRootPayload = .{ .const_node = try writer.storeCheckedRoot(root_schema.plan, root_schema.ret_layout, root_type, root.rootExpr(), root.reads_constants) };
        module.compile_time_roots.fillPayload(root_id, payload);
        finishConstRoot(module, root, payload, root_type);
        self.writing.completed += 1;
        if (Timing.detailOf(options.timing)) |timing| timing.roots_by_kind[@backingInt(root.kind)].add(1);
    }
};

/// An order of `readers`, value-form roots of `module` that read other
/// constants, as positions in `readers`, that puts each after every root of
/// `readers` it reads. Publication hands a root reading constants to the
/// writer only when no cycle of reads reaches it.
fn valueFormReaderOrder(allocator: Allocator, module: *const checked.CheckedModuleArtifact, readers: []const checked.RootRequest) Allocator.Error![]u32 {
    const bodies = module.bodies();
    const digest = module.key.digest();
    // Each reader's position, by root.
    var reader_positions = try ReaderPositionColumn.initFilled(allocator, module.compile_time_roots.roots.items().len);
    defer reader_positions.deinit(allocator);
    for (readers, 0..) |request, position| reader_positions.set(@backingInt(compileTimeRootForRequest(module, request)), @fromBackingInt(@intCast(position)));
    // The readers each reader reads, as a run of `reads` per reader.
    var reads = std.ArrayList(u32).empty;
    defer reads.deinit(allocator);
    const runs = try allocator.alloc(struct { start: u32, len: u32 }, readers.len);
    defer allocator.free(runs);
    var stack = std.ArrayList(can.CIR.Expr.Idx).empty;
    defer stack.deinit(allocator);
    var lookups = std.ArrayList(can.CIR.Expr.Idx).empty;
    defer lookups.deinit(allocator);
    for (readers, runs) |request, *run| {
        const root = module.compile_time_roots.root(compileTimeRootForRequest(module, request));
        lookups.clearRetainingCapacity();
        try checked.appendValueFormConstReads(allocator, &bodies, root.rootExpr(), &stack, &lookups);
        run.* = .{ .start = @intCast(reads.items.len), .len = 0 };
        for (lookups.items) |lookup| {
            const const_ref = bodies.constLookupRef(lookup) orelse finalizationInvariant("a value-form root reads a lookup that names no constant");
            if (!const_ref.artifact.eql(digest)) continue;
            const read_root = switch (const_ref.owner) {
                .top_level_binding => |top_level| module.compile_time_roots.lookupIdByPattern(top_level.pattern) orelse finalizationInvariant("a constant a value-form root reads has no compile-time root"),
                .hoisted_root => |hoisted| hoisted.root,
            };
            const read_position = reader_positions.get(@backingInt(read_root)) orelse continue;
            try reads.append(allocator, @backingInt(read_position));
            run.len += 1;
        }
    }
    // Depth-first, each reader after the readers it reads.
    const State = enum(u8) { fresh, entered, placed };
    const states = try allocator.alloc(State, readers.len);
    defer allocator.free(states);
    @memset(states, .fresh);
    const order = try allocator.alloc(u32, readers.len);
    errdefer allocator.free(order);
    var placed: usize = 0;
    var pending = std.ArrayList(u32).empty;
    defer pending.deinit(allocator);
    for (0..readers.len) |start| {
        if (states[start] != .fresh) continue;
        try pending.append(allocator, @intCast(start));
        while (pending.items.len != 0) {
            const position = pending.items[pending.items.len - 1];
            switch (states[position]) {
                .placed => _ = pending.pop(),
                .fresh => {
                    states[position] = .entered;
                    const run = runs[position];
                    for (reads.items[run.start..][0..run.len]) |read| switch (states[read]) {
                        .fresh => try pending.append(allocator, read),
                        .placed => {},
                        .entered => finalizationInvariant("value-form roots read each other in a cycle"),
                    };
                },
                .entered => {
                    _ = pending.pop();
                    states[position] = .placed;
                    order[placed] = position;
                    placed += 1;
                },
            }
        }
    }
    if (builtin.mode == .debug) std.debug.assert(placed == readers.len);
    return order;
}

/// Evaluate the pending roots `roots` with the `.boxy` evaluator: each
/// module's roots as one `.boxy` program (`ModuleEvaluation`), lowered and
/// compiled once every value its roots read is complete and, where it links
/// against its imports' objects, once those exist, and run on this thread.
/// A root reads only values of its own module and of modules already
/// complete, so the programs of modules that read nothing of each other are
/// built at the same time: each on a worker of the object scheduler's
/// session (`BoxyObjectSource.submit`), alongside the objects' units, or on
/// this thread when the evaluation has no scheduler.
fn evaluateRootsBoxy(
    allocator: Allocator,
    modules: []const ProgramModule,
    lowering_modules: lir.CheckedPipeline.CheckedModuleSet,
    roots: []const checked_root_graph.Root,
    options: Options,
    debug_events: *DebugEvents,
    function_types: *checked_root_graph.FunctionTypeMemo,
) FinalizeError!void {
    if (roots.len == 0) return;
    if (options.timing) |timing| timing.recordBoxyRoots(roots.len);
    var evaluation_options = options;
    evaluation_options.debug_events = debug_events;
    // A module's program reads each root it completes from the root's
    // compile-time value slot (`markRootSlotsUnfilled`).
    evaluation_options.publish_shared_slots = true;
    evaluation_options.keep_artifacts = false;
    evaluation_options.retry = null;

    const artifacts = try allocator.alloc(*checked.CheckedModuleArtifact, modules.len);
    defer allocator.free(artifacts);
    for (modules, artifacts) |entry, *artifact| artifact.* = entry.module;
    const states = try allocator.alloc(RootCompletionState, modules.len);
    var states_initialized: usize = 0;
    defer {
        for (states[0..states_initialized]) |*state| state.deinit();
        allocator.free(states);
    }
    for (modules, states) |entry, *state| {
        state.* = try RootCompletionState.initScheduled(allocator, entry.module);
        states_initialized += 1;
    }

    if (Timing.detailOf(options.timing)) |timing| recordRootKinds(timing, artifacts, roots);
    const graph_step_started = Timing.startStep(options.timing);
    const graph_started = if (base.dev_diagnostics.isSet(.trace_boxy_work)) (if (options.timing) |timing| nowNs(timing.std_io) else 0) else 0;
    var graph = try checked_root_graph.build(allocator, artifacts, roots);
    const graph_finished = if (base.dev_diagnostics.isSet(.trace_boxy_work)) (if (options.timing) |timing| nowNs(timing.std_io) else 0) else 0;
    Timing.finishStep(options.timing, graph_step_started, .root_graph);
    defer graph.deinit(allocator);
    const specialized = try allocator.alloc(bool, roots.len);
    defer allocator.free(specialized);
    if (base.dev_diagnostics.isSet(.trace_boxy_work)) {
        for (roots, 0..) |root, ordinal| {
            const artifact = modules[root.module].module;
            const compile_time_root = artifact.compile_time_roots.root(root.root);
            var label = try devRootLabel(allocator, artifact, compile_time_root);
            defer label.deinit(allocator);
            std.debug.print("boxy-work: pending root {d} {s} {s} #{d}: {s} (deps {any})\n", .{ ordinal, artifact.moduleEnvConst().module_name, @tagName(compile_time_root.kind), @backingInt(root.root), label.snippet, graph.deps[ordinal] });
        }
    }
    // A literal argument root and an interpolation conversion root are the
    // `.boxy` evaluator's whatever their value: one holding a function is
    // validated and discarded (design.md "Literal Arguments").
    const classification_step_started = Timing.startStep(options.timing);
    const classification_started = if (base.dev_diagnostics.isSet(.trace_boxy_work)) (if (options.timing) |timing| nowNs(timing.std_io) else 0) else 0;
    for (roots, specialized) |root, *flag| {
        flag.* = functionClassified(artifacts[root.module].compile_time_roots.root(root.root)) and
            try checked_root_graph.rootHoldsFunction(allocator, function_types, artifacts, lowering_modules, root);
    }
    Timing.finishStep(options.timing, classification_step_started, .root_classification);
    if (base.dev_diagnostics.isSet(.trace_boxy_work)) if (options.timing) |timing| {
        std.debug.print("boxy-work: root preparation roots={d} graph_ns={d} classification_ns={d}\n", .{ roots.len, graph_finished - graph_started, nowNs(timing.std_io) - classification_started });
    };
    // The images the evaluation during checking loaded stay loaded for the
    // programs that follow it (`EarlyEvaluation.resetImages`).
    var own_images = BoxyLinkedImages{ .allocator = allocator };
    defer own_images.deinit();
    const images = if (options.early_evaluation) |early| &early.images else &own_images;
    // A compilation that links module objects compiles each module's code
    // once, in its object, so each module's roots run as a program of their
    // own against its imports' objects. Without objects, a module's program
    // would lower everything its roots reach, so every root runs in one
    // program, which lowers and compiles each procedure once.
    var evaluations = if (options.boxy_objects != null)
        try ModuleEvaluations.init(allocator, modules, roots, &graph)
    else
        try ModuleEvaluations.initOne(allocator, modules, roots);
    defer evaluations.deinit();
    const source = options.boxy_objects;
    const Shared = ModuleEvaluation.Shared;
    const shared: Shared = .{
        .modules = modules,
        .lowering_modules = lowering_modules,
        .states = states,
        .roots = roots,
        .graph = &graph,
        .specialized = specialized,
        .options = evaluation_options,
        .images = images,
    };
    evaluations.run(shared) catch |err| {
        if (source) |objects| objects.abort(objects.context, err);
        return err;
    };
}

/// The `.boxy` evaluations a compilation that links module objects starts
/// while checking continues (design.md "Evaluation During Checking"). The
/// coordinator hands it each module whose evaluation is the one the program
/// evaluation would run: a module whose import closure is checked and has
/// every compile-time root complete, with the modules of that closure still
/// to be committed, whose report stores its program can reach. Accepting a
/// module completes its value-form roots and prepares exactly what
/// `evaluateRootsBoxy` prepares for it; its program then lowers once its
/// imports' objects are known and runs on the evaluating thread between the
/// coordinator's other work (`step`). When checking completes, `finish` runs
/// every module whose program has started to completion; a module whose
/// program has not started is left to the program evaluation, which finds
/// its value-form roots complete and evaluates the rest exactly as it would
/// have. The program evaluation adopts the observations made here
/// (`Options.early_evaluation`). Heap-allocated, since the options it runs
/// under point into it.
pub const EarlyEvaluation = struct {
    allocator: Allocator,
    options: Options,
    debug_events: DebugEvents,
    progress: DevProgressReporter,
    images: BoxyLinkedImages,
    function_types: checked_root_graph.FunctionTypeMemo = .{},
    /// The value schema of every module taken so far, once one has a
    /// value-form root.
    schema: ?lir.CheckedPipeline.BoxyValueSchema = null,
    /// Every accepted module with roots for the evaluator, in acceptance
    /// order.
    modules: std.ArrayList(*Module) = .empty,
    /// Held while a program stores its roots' results
    /// (`Options.store_lock`), so the programs of several modules can run
    /// at once.
    store_lock: std.Io.Mutex = .init,
    /// Modules completed since `takeCompleted` last took them.
    completed: std.ArrayList(*const checked.CheckedModuleArtifact) = .empty,

    /// One accepted module's evaluation: the data `evaluateRootsBoxy`
    /// prepares, for the module and the modules of its import closure still
    /// to be committed.
    const Module = struct {
        /// The accepted module first, then the closure's modules.
        program_modules: []ProgramModule,
        imports: []const checked.ImportedModuleView,
        roots: []checked_root_graph.Root,
        graph: checked_root_graph.Graph,
        states: []RootCompletionState,
        specialized: []bool,
        evaluations: ModuleEvaluations,
        /// Whether its program, or a stage of it, was submitted.
        started: bool = false,
        /// Whether `takeCompleted` handed it out.
        reported: bool = false,
        /// The run of its built program, while one is out.
        run: RunTask = .{},

        fn evaluation(self: *Module) *ModuleEvaluation {
            return &self.evaluations.items[0];
        }

        fn done(self: *const Module) bool {
            return self.evaluations.remaining == 0;
        }

        fn shared(self: *Module, early: *EarlyEvaluation) ModuleEvaluation.Shared {
            return .{
                .modules = self.program_modules,
                .lowering_modules = .{ .root = checked.loweringViewWithRelations(self.program_modules[0].module, &.{}), .imports = self.imports },
                .states = self.states,
                .roots = self.roots,
                .graph = &self.graph,
                .specialized = self.specialized,
                .options = early.options,
                .images = &early.images,
            };
        }

        fn destroy(self: *Module, allocator: Allocator) void {
            self.evaluations.deinit();
            allocator.free(self.specialized);
            for (self.states) |*state| state.deinit();
            allocator.free(self.states);
            self.graph.deinit(allocator);
            allocator.free(self.roots);
            allocator.free(self.imports);
            allocator.free(self.program_modules);
            allocator.destroy(self);
        }
    };

    /// An evaluation under `options`, which name the object source the
    /// programs link against.
    pub fn create(allocator: Allocator, options: Options) Allocator.Error!*EarlyEvaluation {
        if (options.boxy_objects == null) finalizationInvariant("an evaluation during checking was started without module objects");
        const self = try allocator.create(EarlyEvaluation);
        self.* = .{
            .allocator = allocator,
            .options = options,
            .debug_events = .{ .allocator = allocator },
            .progress = undefined,
            .images = .{ .allocator = allocator },
        };
        self.options.strategy = .boxy;
        self.options.debug_events = &self.debug_events;
        self.options.publish_shared_slots = true;
        self.options.keep_artifacts = false;
        self.options.retry = null;
        self.progress = DevProgressReporter.init(self.options);
        self.options.dev_progress = &self.progress;
        self.options.store_lock = &self.store_lock;
        return self;
    }

    /// Unload every image the evaluation loaded: the objects were rebuilt
    /// under the link's names (`BoxyObjectSource`), which the loaded ones do
    /// not export. No program is out once checking completed.
    pub fn resetImages(self: *EarlyEvaluation) void {
        std.debug.assert(!self.running());
        self.images.deinit();
        self.images = .{ .allocator = self.allocator };
    }

    pub fn destroy(self: *EarlyEvaluation) void {
        const allocator = self.allocator;
        for (self.modules.items) |module| module.destroy(allocator);
        self.modules.deinit(allocator);
        self.completed.deinit(allocator);
        self.function_types.deinit(allocator);
        if (self.schema) |*schema| schema.deinit();
        self.images.deinit();
        self.progress.deinit();
        self.debug_events.deinit();
        allocator.destroy(self);
    }

    /// Accept `program_modules[0]`, whose import closure is checked with
    /// every root complete; `program_modules` continues with the closure's
    /// modules still to be committed, and `imports` holds the views of the
    /// modules its lowering sees. Whether every root of the module is
    /// complete once it returns; otherwise `takeCompleted` names it once
    /// they are, or the program evaluation completes them.
    pub fn accept(self: *EarlyEvaluation, program_modules: []const ProgramModule, imports: []const checked.ImportedModuleView) FinalizeError!bool {
        const allocator = self.allocator;
        const options = self.options;
        const module = program_modules[0].module;
        const lowering: lir.CheckedPipeline.CheckedModuleSet = .{ .root = checked.loweringViewWithRelations(module, &.{}), .imports = imports };
        // One schema serves every module taken: each module adds the modules
        // its lowering sees.
        const schema: ?*lir.CheckedPipeline.BoxyValueSchema = if (options.value_form_roots == .write and hasPendingValueFormRoot(module)) schema: {
            const schema_started = Timing.startStep(options.timing);
            defer Timing.finishStep(options.timing, schema_started, .value_form_schema);
            if (self.schema) |*existing| {
                try existing.addModules(&.{checked.importedView(module)});
                try existing.addModules(imports);
            } else {
                self.schema = try lir.CheckedPipeline.BoxyValueSchema.init(allocator, lowering, boxyCompileTimeTarget(options).target_usize);
            }
            break :schema &self.schema.?;
        } else null;
        try completeValueFormRoots(allocator, program_modules[0..1], lowering, schema, options);
        // The closure's modules are complete before anything runs, as in
        // `ModuleEvaluations.run`.
        const source = options.boxy_objects.?;
        for (program_modules[1..]) |program_module| try source.completed(source.context, program_module.module);
        var roots = std.ArrayList(checked_root_graph.Root).empty;
        defer roots.deinit(allocator);
        for (module.root_requests.compile_time_schedule.items()) |request_order| {
            const request = module.root_requests.requests.items()[request_order];
            const root_id = compileTimeRootForRequest(module, request);
            if (!module.compile_time_roots.root(root_id).needsEvaluation(.boxy)) continue;
            try roots.append(allocator, .{ .module = 0, .root = root_id, .request = request });
        }
        if (roots.items.len == 0) return true;

        const artifacts = try allocator.alloc(*checked.CheckedModuleArtifact, program_modules.len);
        defer allocator.free(artifacts);
        for (program_modules, artifacts) |program_module, *artifact| artifact.* = program_module.module;
        const specialized = try allocator.alloc(bool, roots.items.len);
        errdefer allocator.free(specialized);
        const classification_started = Timing.startStep(options.timing);
        for (roots.items, specialized) |root, *flag| {
            flag.* = functionClassified(artifacts[root.module].compile_time_roots.root(root.root)) and
                try checked_root_graph.rootHoldsFunction(allocator, &self.function_types, artifacts, lowering, root);
        }
        Timing.finishStep(options.timing, classification_started, .root_classification);
        // A host that composes pieces lowers a module's function-value
        // stages against the program's whole module set
        // (`ModuleEvaluation.startFunctions`), which only the program
        // evaluation has.
        if (boxy_object_code == .pieces) for (specialized) |holds_function| {
            if (!holds_function) continue;
            allocator.free(specialized);
            return false;
        };
        if (options.timing) |timing| timing.recordBoxyRoots(roots.items.len);

        const entry = try allocator.create(Module);
        errdefer allocator.destroy(entry);
        const owned_modules = try allocator.dupe(ProgramModule, program_modules);
        errdefer allocator.free(owned_modules);
        const owned_imports = try allocator.dupe(checked.ImportedModuleView, imports);
        errdefer allocator.free(owned_imports);
        const owned_roots = try roots.toOwnedSlice(allocator);
        errdefer allocator.free(owned_roots);
        const states = try allocator.alloc(RootCompletionState, owned_modules.len);
        var states_initialized: usize = 0;
        errdefer {
            for (states[0..states_initialized]) |*state| state.deinit();
            allocator.free(states);
        }
        for (owned_modules, states) |program_module, *state| {
            state.* = try RootCompletionState.initScheduled(allocator, program_module.module);
            states_initialized += 1;
        }
        if (Timing.detailOf(options.timing)) |timing| recordRootKinds(timing, artifacts, owned_roots);
        const graph_started = Timing.startStep(options.timing);
        var graph = try checked_root_graph.build(allocator, artifacts, owned_roots);
        Timing.finishStep(options.timing, graph_started, .root_graph);
        errdefer graph.deinit(allocator);
        var evaluations = try ModuleEvaluations.init(allocator, owned_modules, owned_roots, &graph);
        errdefer evaluations.deinit();
        try self.modules.ensureUnusedCapacity(allocator, 1);
        entry.* = .{
            .program_modules = owned_modules,
            .imports = owned_imports,
            .roots = owned_roots,
            .graph = graph,
            .states = states,
            .specialized = specialized,
            .evaluations = evaluations,
        };
        self.modules.appendAssumeCapacity(entry);
        return false;
    }

    /// Start the programs whose imports' objects are known, and run each
    /// built program as a task (`RunTask`), without waiting. Whether
    /// anything happened.
    pub fn step(self: *EarlyEvaluation) FinalizeError!bool {
        return self.advance(false) catch |err| {
            const source = self.options.boxy_objects.?;
            source.abort(source.context, err);
            return err;
        };
    }

    /// Whether a started program is still to finish.
    pub fn running(self: *const EarlyEvaluation) bool {
        for (self.modules.items) |module| {
            if (module.started and !module.done()) return true;
        }
        return false;
    }

    /// The modules whose every root completed since the last call, in the
    /// order they completed. The caller owns the list.
    pub fn takeCompleted(self: *EarlyEvaluation) Allocator.Error![]*const checked.CheckedModuleArtifact {
        return self.completed.toOwnedSlice(self.allocator);
    }

    /// Run every module whose program has started to completion. A module
    /// whose program has not started is left to the program evaluation.
    pub fn finish(self: *EarlyEvaluation) FinalizeError!void {
        const source = self.options.boxy_objects.?;
        while (self.running()) {
            if (self.advance(true) catch |err| {
                source.abort(source.context, err);
                return err;
            }) continue;
            const wait_started = Timing.startStep(self.options.timing);
            const progressed = source.progress(source.context) catch |err| {
                source.abort(source.context, err);
                return err;
            };
            Timing.finishStep(self.options.timing, wait_started, .scheduler_wait);
            if (!progressed) finalizationInvariant("a compile-time program started during checking waits for a build no task runs");
        }
    }

    fn advance(self: *EarlyEvaluation, only_started: bool) FinalizeError!bool {
        try self.options.checkCancelRequest();
        const source = self.options.boxy_objects.?;
        var progressed = false;
        for (self.modules.items) |module| {
            if (module.done() or (only_started and !module.started)) continue;
            const evaluation = module.evaluation();
            if (evaluation.state != .waiting) continue;
            const shared = module.shared(self);
            if (!try evaluation.canLower(shared)) continue;
            module.started = true;
            try evaluation.start(shared, &module.evaluations);
            try self.noteDone(module);
            progressed = true;
        }
        while (try source.takeCompletion(source.context)) |completion| {
            progressed = true;
            for (self.modules.items) |module| {
                const evaluation = module.evaluation();
                if (completion.id == @intFromPtr(&module.run)) {
                    defer evaluation.releaseBuild();
                    if (module.run.failure) |err| return err;
                    try evaluation.advanceStage(module.shared(self), &module.evaluations);
                    try self.noteDone(module);
                    break;
                }
                if (completion.id == @intFromPtr(evaluation.build)) {
                    module.run = .{ .early = self, .module = module };
                    try source.submit(source.context, .{ .id = @intFromPtr(&module.run), .context = &module.run, .run = RunTask.run });
                    break;
                }
            } else finalizationInvariant("a compile-time task finished that no evaluation during checking started");
        }
        return progressed;
    }

    fn noteDone(self: *EarlyEvaluation, module: *Module) Allocator.Error!void {
        if (!module.done() or module.reported) return;
        module.reported = true;
        try self.completed.append(self.allocator, module.program_modules[0].module);
    }

    /// The run of one built program, as a task of the object scheduler's
    /// session, so its roots run on the workers alongside checking, unit
    /// builds and other modules' runs. A run writes its own module's store,
    /// which nothing else reads or writes until its module completes, and
    /// stores its results under `store_lock`: storing writes the report
    /// stores and observations its program reaches, which another module's
    /// run can reach too. The evaluating thread reads none of these while
    /// runs are out, and moves the module to its next stage once its run
    /// completes.
    const RunTask = struct {
        early: ?*EarlyEvaluation = null,
        module: ?*Module = null,
        failure: ?FinalizeError = null,

        fn run(context: *anyopaque, _: base.post_check_task_executor.Worker) ?*anyopaque {
            const self: *RunTask = @ptrCast(@alignCast(context));
            const module = self.module.?;
            module.evaluation().runStage(module.shared(self.early.?), self.early.?.allocator) catch |err| {
                self.failure = err;
            };
            return null;
        }
    };
};

/// Whether `module` has a value-form root still to complete under `.boxy`
/// (`completeValueFormRoots`).
fn hasPendingValueFormRoot(module: *const checked.CheckedModuleArtifact) bool {
    for (module.root_requests.compile_time_schedule.items()) |request_order| {
        const request = module.root_requests.requests.items()[request_order];
        const root = module.compile_time_roots.root(compileTimeRootForRequest(module, request));
        if (root.completion == .write_value and root.needsEvaluation(.boxy)) return true;
    }
    return false;
}

/// Count the evaluated `roots` by kind, for detailed timing output.
fn recordRootKinds(timing: *Timing, artifacts: []const *checked.CheckedModuleArtifact, roots: []const checked_root_graph.Root) void {
    for (roots) |root| {
        timing.roots_by_kind[@backingInt(artifacts[root.module].compile_time_roots.root(root.root).kind)].add(1);
    }
}

/// The evaluation of each module with pending roots.
const ModuleEvaluations = struct {
    allocator: Allocator,
    items: []ModuleEvaluation,
    /// Each module's evaluation, by position in the modules.
    of_module: EvaluationColumn,
    /// Evaluations not yet complete.
    remaining: usize,

    fn init(allocator: Allocator, modules: []const ProgramModule, roots: []const checked_root_graph.Root, graph: *const checked_root_graph.Graph) FinalizeError!ModuleEvaluations {
        var of_module = try EvaluationColumn.initFilled(allocator, modules.len);
        errdefer of_module.deinit(allocator);
        var count: usize = 0;
        for (roots) |root| {
            if (of_module.isPresent(root.module)) continue;
            of_module.set(root.module, @fromBackingInt(@as(u32, @intCast(count))));
            count += 1;
        }
        const items = try allocator.alloc(ModuleEvaluation, count);
        var modules_initialized: usize = 0;
        // Items are filled by module order, not necessarily by position in
        // the evaluation array. Only release rows that actually own slices.
        errdefer {
            for (0..modules_initialized) |module| {
                if (of_module.get(module)) |pos| items[@backingInt(pos)].deinit(allocator);
            }
            allocator.free(items);
        }
        var members = std.ArrayList(u32).empty;
        defer members.deinit(allocator);
        var reads = std.ArrayList(u32).empty;
        defer reads.deinit(allocator);
        // Whether the evaluation being built already reads each other one.
        // Only its `reads` are set, and they are cleared after it.
        const read = try allocator.alloc(bool, count);
        defer allocator.free(read);
        @memset(read, false);
        // The roots grouped by evaluation, ascending within each: those of
        // evaluation `e` are `by_evaluation[starts[e]..starts[e + 1]]`.
        const starts = try allocator.alloc(u32, count + 1);
        defer allocator.free(starts);
        @memset(starts, 0);
        for (roots) |root| starts[@backingInt(of_module.get(root.module).?) + 1] += 1;
        for (1..starts.len) |position| starts[position] += starts[position - 1];
        const by_evaluation = try allocator.alloc(u32, roots.len);
        defer allocator.free(by_evaluation);
        const next = try allocator.dupe(u32, starts[0..count]);
        defer allocator.free(next);
        for (roots, 0..) |root, ordinal| {
            const position = @backingInt(of_module.get(root.module).?);
            by_evaluation[next[position]] = @intCast(ordinal);
            next[position] += 1;
        }
        for (modules, 0..) |_, module_index| {
            const position: u32 = @backingInt(of_module.get(module_index) orelse continue);
            members.clearRetainingCapacity();
            reads.clearRetainingCapacity();
            for (by_evaluation[starts[position]..starts[position + 1]]) |ordinal| {
                if (builtin.is_test) test_evaluation_root_visits += 1;
                try members.append(allocator, ordinal);
                // Every module waits for its immediate producers, which
                // themselves wait for theirs before they can complete.
                for (graph.deps[ordinal]) |edge| {
                    const other: u32 = @backingInt(of_module.get(roots[edge.producer].module).?);
                    if (other == position or read[other]) continue;
                    read[other] = true;
                    try reads.append(allocator, other);
                }
            }
            const owned = try allocator.dupe(u32, members.items);
            errdefer allocator.free(owned);
            items[position] = .{
                .index = position,
                .module = @intCast(module_index),
                .members = owned,
                .reads = try allocator.dupe(u32, reads.items),
            };
            modules_initialized = module_index + 1;
            for (reads.items) |other| read[other] = false;
        }
        return .{ .allocator = allocator, .items = items, .of_module = of_module, .remaining = count };
    }

    /// One evaluation of every root of `roots`, whatever its module.
    fn initOne(allocator: Allocator, modules: []const ProgramModule, roots: []const checked_root_graph.Root) FinalizeError!ModuleEvaluations {
        var of_module = try EvaluationColumn.initFilled(allocator, modules.len);
        errdefer of_module.deinit(allocator);
        for (roots) |root| of_module.set(root.module, @fromBackingInt(@as(u32, 0)));
        const items = try allocator.alloc(ModuleEvaluation, 1);
        errdefer allocator.free(items);
        const members = try allocator.alloc(u32, roots.len);
        errdefer allocator.free(members);
        for (members, 0..) |*member, ordinal| member.* = @intCast(ordinal);
        items[0] = .{
            .index = 0,
            .module = roots[0].module,
            .members = members,
            .reads = try allocator.alloc(u32, 0),
        };
        return .{ .allocator = allocator, .items = items, .of_module = of_module, .remaining = 1 };
    }

    fn deinit(self: *ModuleEvaluations) void {
        for (self.items) |*item| item.deinit(self.allocator);
        self.allocator.free(self.items);
        self.of_module.deinit(self.allocator);
    }

    /// Whether every evaluation `evaluation`'s roots read a value of is
    /// done.
    fn readsDone(self: *const ModuleEvaluations, evaluation: *const ModuleEvaluation) bool {
        for (evaluation.reads) |other| if (self.items[other].state != .done) return false;
        return true;
    }

    /// Keep publication on this thread while every ready preparation uses
    /// the shared worker session. Errors are joined by the caller before it
    /// releases the graph, states, and image set this loop lends to tasks.
    fn run(self: *ModuleEvaluations, shared: ModuleEvaluation.Shared) FinalizeError!void {
        const options = shared.options;
        const source = options.boxy_objects;
        // A module with no pending root is complete before anything runs.
        for (shared.modules, 0..) |entry, module_index| {
            if (self.of_module.isPresent(module_index)) continue;
            if (source) |objects| try objects.completed(objects.context, entry.module);
        }
        while (self.remaining != 0) {
            try options.checkCancelRequest();
            var progressed = false;
            for (self.items) |*evaluation| {
                if (evaluation.state != .waiting or !self.readsDone(evaluation)) continue;
                if (!try evaluation.canLower(shared)) continue;
                try evaluation.start(shared, self);
                progressed = true;
            }
            while (try self.takeBuilt(source)) |evaluation| {
                try evaluation.run(shared, self);
                progressed = true;
            }
            if (progressed or self.remaining == 0) continue;
            // Every program not yet started waits for a build in progress: a
            // program whose values its roots read, or an object of its import
            // closure.
            const objects = source orelse finalizationInvariant("a module's compile-time program waits with no scheduler to wait on");
            const wait_started = Timing.startStep(options.timing);
            const progressed_build = try objects.progress(objects.context);
            Timing.finishStep(options.timing, wait_started, .scheduler_wait);
            if (!progressed_build) finalizationInvariant("a module's compile-time program waits for an import no unit builds");
        }
    }

    /// An evaluation whose program is built, taken off the scheduler's
    /// completions.
    fn takeBuilt(self: *ModuleEvaluations, source: ?BoxyObjectSource) FinalizeError!?*ModuleEvaluation {
        const objects = source orelse return null;
        const completion = try objects.takeCompletion(objects.context) orelse return null;
        const build: *ProgramBuild = @ptrFromInt(completion.id);
        const evaluation = &self.items[build.evaluation];
        std.debug.assert(evaluation.state == .building and evaluation.build == build);
        return evaluation;
    }
};

test "module root dependencies release partial evaluations in request order on OOM" {
    const Case = struct {
        fn run(allocator: Allocator) FinalizeError!void {
            const modules: [2]ProgramModule = undefined; // init uses only their positions
            var roots: [2]checked_root_graph.Root = undefined;
            roots[0].module = 1;
            roots[1].module = 0;
            const graph: checked_root_graph.Graph = .{ .deps = &.{ &.{.{ .producer = 1 }}, &.{} } };
            var evaluations = try ModuleEvaluations.init(allocator, &modules, &roots, &graph);
            defer evaluations.deinit();
        }
    };
    try std.testing.checkAllAllocationFailures(std.testing.allocator, Case.run, .{});
}

/// The pending roots of one module, or of every module in a compilation
/// that links no module objects (`evaluateRootsBoxy`), through the steps of
/// their evaluation. The roots whose values hold function values run first,
/// with every pending root of the evaluation they read, as programs that keep what
/// storing a function value takes (`startFunctions`). Every root still
/// pending is then lowered as one `.boxy` program (`ProgramBuild`), whose roots read
/// each other through compile-time value slots (`Program.rootValueSlot`),
/// and evaluated in the levels the values they read give them
/// (`ProducerGroups`). A root that read a value not yet complete stays
/// pending and runs again (`BoxyBatches.repeat`).
const ModuleEvaluation = struct {
    /// Position in the evaluations.
    index: u32,
    /// Position in the modules: the module whose roots the evaluation
    /// holds, or the module of its first root when it holds every module's.
    module: u32,
    /// The evaluation's pending roots: positions in the roots, ascending.
    members: []const u32,
    /// The evaluations whose roots' values the module's roots read.
    reads: []const u32,
    state: enum { waiting, building, done } = .waiting,
    build: ?*ProgramBuild = null,
    /// A function-containing value cannot be read until its recipe is stored.
    /// Its batches therefore finish before the ordinary program is submitted.
    phase: enum { classify, functions, function_failures, ordinary } = .classify,
    /// The roots of the function-value batches, once classified.
    function_roots: ?FunctionRoots = null,
    /// The modules a program linked against its imports' objects lowers, and
    /// the ones a program that lowers everything its roots reach does, once a
    /// program of either kind starts.
    linked_modules: ?LoweredModules = null,
    whole_modules: ?LoweredModules = null,

    const Shared = struct {
        modules: []const ProgramModule,
        lowering_modules: lir.CheckedPipeline.CheckedModuleSet,
        states: []RootCompletionState,
        roots: []const checked_root_graph.Root,
        graph: *const checked_root_graph.Graph,
        specialized: []const bool,
        options: Options,
        images: *BoxyLinkedImages,

        /// Whether the root at position `member` is complete.
        fn isDone(shared: Shared, member: u32) bool {
            const root = shared.roots[member];
            return shared.states[root.module].isDone(root.root);
        }
    };

    fn deinit(self: *ModuleEvaluation, allocator: Allocator) void {
        if (self.build) |build| build.destroy();
        if (self.function_roots) |*function_roots| function_roots.deinit(allocator);
        if (self.linked_modules) |*modules| modules.deinit(allocator);
        if (self.whole_modules) |*modules| modules.deinit(allocator);
        allocator.free(self.members);
        allocator.free(self.reads);
    }

    fn artifact(self: *const ModuleEvaluation, shared: Shared) *checked.CheckedModuleArtifact {
        return shared.modules[self.module].module;
    }

    /// Whether the module's program runs against its imports' objects.
    fn links(self: *const ModuleEvaluation, shared: Shared) bool {
        return shared.options.boxy_objects != null and self.artifact(shared).platform_type_inputs.requirements.items().len == 0;
    }

    /// Whether the module's program can be lowered: its imports' objects
    /// are known, when it runs against them.
    fn canLower(self: *const ModuleEvaluation, shared: Shared) FinalizeError!bool {
        if (self.linked_modules != null or self.whole_modules != null or !self.links(shared)) return true;
        const source = shared.options.boxy_objects.?;
        return source.ready(source.context, self.artifact(shared));
    }

    /// Submit exactly one preparation stage. Its completion stores results on
    /// the evaluating thread before another stage of this module can start.
    fn start(self: *ModuleEvaluation, shared: Shared, evaluations: *ModuleEvaluations) FinalizeError!void {
        std.debug.assert(self.state == .waiting and self.build == null);
        if (self.phase == .classify) try self.classify(evaluations, shared);
        switch (self.phase) {
            .classify => unreachable, // classify above advances the phase before a preparation stage is submitted
            .functions, .function_failures => try self.startFunctions(shared, evaluations),
            .ordinary => try self.startOrdinary(shared, evaluations),
        }
    }

    /// Preserve the checked dependency closure and its deterministic root order
    /// across asynchronously built function-value batches.
    fn classify(self: *ModuleEvaluation, evaluations: *const ModuleEvaluations, shared: Shared) Allocator.Error!void {
        const allocator = evaluations.allocator;
        const module = self.artifact(shared);
        const roots = shared.roots;
        var chosen = std.AutoHashMapUnmanaged(u32, void).empty;
        defer chosen.deinit(allocator);
        var solved = std.ArrayList(u32).empty;
        defer solved.deinit(allocator);
        var work = std.ArrayList(u32).empty;
        defer work.deinit(allocator);
        for (self.members) |member| {
            if (!shared.specialized[member]) continue;
            try chosen.put(allocator, member, {});
            try work.append(allocator, member);
        }
        var projection: checked_root_graph.Projection = .{};
        defer projection.deinit(allocator);
        while (work.pop()) |member| {
            try solved.append(allocator, member);
            projection.start(shared.graph, member);
            while (projection.next()) |read| {
                const dep = read.producer;
                // A root another evaluation owns completed before this one
                // started (`ModuleEvaluations.readsDone`).
                if (@backingInt(evaluations.of_module.get(roots[dep].module).?) != self.index) {
                    if (!shared.states[roots[dep].module].isDone(roots[dep].root)) finalizationInvariant("a compile-time root reads a value of a module evaluated after its own");
                    continue;
                }
                // A literal argument root and an interpolation conversion root
                // are the `.boxy` evaluator's whatever reads them (design.md
                // "Literal Arguments").
                if (chosen.contains(dep)) continue;
                if (!functionClassified(shared.modules[roots[dep].module].module.compile_time_roots.root(roots[dep].root))) {
                    try projection.omit(allocator, shared.graph, read);
                    continue;
                }
                try chosen.put(allocator, dep, {});
                try work.append(allocator, dep);
            }
        }
        if (solved.items.len == 0) {
            self.phase = .ordinary;
            return;
        }
        std.sort.pdq(u32, solved.items, {}, std.sort.asc(u32));
        if (base.dev_diagnostics.isSet(.trace_boxy_work)) std.debug.print("boxy-work: function roots {any} of {s}\n", .{ solved.items, module.moduleEnvConst().module_name });
        self.function_roots = try FunctionRoots.init(allocator, shared.graph, solved.items);
        self.phase = .functions;
    }

    fn startOrdinary(self: *ModuleEvaluation, shared: Shared, evaluations: *ModuleEvaluations) FinalizeError!void {
        const allocator = evaluations.allocator;
        const roots = shared.roots;
        var pending = std.ArrayList(u32).empty;
        defer pending.deinit(allocator);
        for (self.members) |member| {
            if (shared.states[roots[member].module].isDone(roots[member].root)) continue;
            try pending.append(allocator, member);
        }
        if (pending.items.len == 0) return self.finish(shared, evaluations);
        const modules = try self.loweredModules(shared, comptime !compilerHostMustUseInterpreterForCtfe());
        try self.submit(shared, evaluations, pending.items, modules, false);
    }

    /// The modules the evaluation's programs lower: its imports as objects
    /// where `can_link` and the module links them, and otherwise every module
    /// its roots reach.
    fn loweredModules(self: *ModuleEvaluation, shared: Shared, comptime can_link: bool) FinalizeError!*LoweredModules {
        if (can_link and self.links(shared)) {
            if (self.linked_modules) |*modules| return modules;
            const source = shared.options.boxy_objects.?;
            const module = self.artifact(shared);
            if (try linkObjects(shared, source, module)) |set| {
                var options = shared.options;
                options.boxy_linked_images = shared.images;
                self.linked_modules = .{
                    .lowering_modules = .{ .root = checked.loweringViewWithRelations(module, &.{}), .imports = set.views },
                    .target = boxyLinkedCompileTimeTarget(source, shared.options),
                    .options = options,
                };
                return &self.linked_modules.?;
            }
        }
        if (self.whole_modules == null) self.whole_modules = .{
            .lowering_modules = shared.lowering_modules,
            .target = boxyCompileTimeTarget(shared.options),
            .options = shared.options,
        };
        return &self.whole_modules.?;
    }

    /// The objects of `module`'s import closure, registered for its programs
    /// to link against, or null when an import has none.
    fn linkObjects(shared: Shared, source: BoxyObjectSource, module: *const checked.CheckedModuleArtifact) FinalizeError!?BoxyObjectSet {
        const set = try source.objects(source.context, module) orelse return null;
        const registration_started = Timing.startStep(shared.options.timing);
        try shared.images.addStores(set.views);
        try shared.images.prepare(set.objects, shared.options.timing);
        Timing.finishStep(shared.options.timing, registration_started, .image_registration);
        return set;
    }

    /// Function-valued roots and their pending dependencies keep the same retry
    /// policy as ordinary evaluation. When no group of them can progress, the
    /// rest get one final failure-reporting program, whose failure
    /// observations are not discarded.
    fn startFunctions(self: *ModuleEvaluation, shared: Shared, evaluations: *ModuleEvaluations) FinalizeError!void {
        const function_roots = &self.function_roots.?;
        const pending = switch (self.phase) {
            .functions => try function_roots.startStage(evaluations.allocator),
            .function_failures => try function_roots.startFailures(evaluations.allocator),
            .classify, .ordinary => unreachable, // start submits function roots in the two function phases alone
        };
        const modules = try self.loweredModules(shared, comptime !compilerHostMustUseInterpreterForCtfe() and boxy_object_code == .image);
        try self.submit(shared, evaluations, pending, modules, true);
    }

    /// Every kind of preparation uses the same scheduler. In particular,
    /// preparing one module's function recipes does not prevent independent
    /// modules from submitting their ready programs.
    fn submit(
        self: *ModuleEvaluation,
        shared: Shared,
        evaluations: *ModuleEvaluations,
        members: []const u32,
        modules: *LoweredModules,
        /// Whether the roots hold function values, or are read by one that
        /// does.
        functions: bool,
    ) FinalizeError!void {
        const allocator = evaluations.allocator;
        try noteProgram(allocator, shared, members);
        Timing.addCount(shared.options.timing, if (functions) .function_programs else .programs, 1);
        const pending = try allocator.dupe(u32, members);
        const build = build: {
            errdefer allocator.free(pending);
            break :build try ProgramBuild.create(allocator, self, shared, pending, modules, functions);
        };
        self.build = build;
        self.state = .building;
        const source = shared.options.boxy_objects orelse {
            build.complete();
            return self.run(shared, evaluations);
        };
        try source.submit(source.context, .{ .id = @intFromPtr(build), .context = build, .run = ProgramBuild.run });
    }

    /// Run one completed stage on the evaluating thread. Publishing values
    /// and observations never races another stage's publication.
    fn run(self: *ModuleEvaluation, shared: Shared, evaluations: *ModuleEvaluations) FinalizeError!void {
        defer self.releaseBuild();
        try self.runStage(shared, evaluations.allocator);
        try self.advanceStage(shared, evaluations);
    }

    /// Run the built stage's program and store its roots' values: the part
    /// of `run` whose time grows with what the roots compute. It writes the
    /// module's store and the report stores of the modules its program
    /// lowers, and reads nothing another stage writes.
    fn runStage(self: *ModuleEvaluation, shared: Shared, allocator: Allocator) FinalizeError!void {
        const run_started = Timing.startStep(shared.options.timing);
        try runBuilt(allocator, shared, self.build.?);
        Timing.finishStep(shared.options.timing, run_started, .program_run);
    }

    fn releaseBuild(self: *ModuleEvaluation) void {
        self.build.?.destroy();
        self.build = null;
    }

    /// Move to the next stage once a stage ran: the part of `run` that
    /// tells the object source a module completed.
    fn advanceStage(self: *ModuleEvaluation, shared: Shared, evaluations: *ModuleEvaluations) FinalizeError!void {
        switch (self.phase) {
            .classify => unreachable, // only a preparation stage submitted by start can complete here
            .ordinary => return self.finish(shared, evaluations),
            .function_failures => self.phase = .ordinary,
            .functions => self.phase = switch (try self.function_roots.?.finishStage(evaluations.allocator, shared)) {
                .complete => .ordinary,
                .progressing => .functions,
                .failing => .function_failures,
            },
        }
        self.state = .waiting;
    }

    /// Count a program of `pending` for the timings and trace its roots.
    fn noteProgram(allocator: Allocator, shared: Shared, pending: []const u32) Allocator.Error!void {
        if (shared.options.timing) |timing| timing.specialization_passes.add(1);
        if (!base.dev_diagnostics.isSet(.trace_boxy_work)) return;
        const first_module = shared.roots[pending[0]].module;
        const one_module = for (pending) |member| {
            if (shared.roots[member].module != first_module) break false;
        } else true;
        if (one_module) {
            std.debug.print("boxy-work: compile-time program of {s}: {d} roots\n", .{ shared.modules[first_module].module.moduleEnvConst().module_name, pending.len });
        } else {
            std.debug.print("boxy-work: compile-time program of several modules: {d} roots\n", .{pending.len});
        }
        for (pending) |member| {
            const module = shared.modules[shared.roots[member].module].module;
            const compile_time_root = module.compile_time_roots.root(shared.roots[member].root);
            var label = try devRootLabel(allocator, module, compile_time_root);
            defer label.deinit(allocator);
            std.debug.print("boxy-work:   root {s} #{d}: {s}\n", .{ @tagName(compile_time_root.kind), @backingInt(shared.roots[member].root), label.snippet });
        }
    }

    /// Run the program `build` built and store its roots' values.
    fn runBuilt(allocator: Allocator, shared: Shared, build: *ProgramBuild) FinalizeError!void {
        switch (build.outcome) {
            .pending => finalizationInvariant("a module's compile-time program was run before it was built"),
            .failed => return build.failure,
            .built => {},
        }
        const roots = shared.roots;
        const pending = build.pending;
        const options = build.run_options;
        const program = build.program.?.ptr();
        const lowered = &build.lowered.?;
        const owners = &build.modules.owners.?;
        const groups = &build.groups.?;
        const const_roots = lowered.lir_result.const_roots.items;
        const keys = try allocator.alloc(CycleRetry.Key, pending.len);
        defer allocator.free(keys);
        for (pending, keys) |member, *key| {
            const root = roots[member];
            key.* = .{ .module = shared.modules[root.module].module.key.digest().bytes, .producer = .{ .checked = root.root } };
        }
        var retry = try CycleRetry.init(allocator, keys);
        defer retry.deinit();
        const batches: BoxyBatches = .{
            .allocator = allocator,
            .modules = shared.modules,
            .states = shared.states,
            .roots = roots,
            .pending = pending,
            .options = options,
            .lowered = lowered,
            .const_roots = const_roots,
            .owners = owners,
        };
        var batch = std.ArrayList(u32).empty;
        defer batch.deinit(allocator);
        for (0..groups.level_count) |level| {
            try options.checkCancelRequest();
            batch.clearRetainingCapacity();
            for (groups.atLevel(level)) |group| {
                for (groups.membersOf(group)) |local| try batch.append(allocator, @intCast(local));
            }
            std.sort.pdq(u32, batch.items, {}, std.sort.asc(u32));
            if (batch.items.len == 0) continue;
            Timing.addCount(options.timing, .batches, 1);
            try batches.run(batch.items, program, &retry);
            // The values of a program storing function values have no slots,
            // so a root that read another root of it, complete or not, waits
            // for its next program.
            if (options.function_roots) continue;
            for (batch.items) |local| if (batches.done(local)) retry.complete(local);
            // A member of a group that reads itself may have read one that
            // completed after it, so the group finishes before the roots
            // reading it run.
            for (groups.atLevel(level)) |group| {
                if (!group.cyclic) continue;
                batch.clearRetainingCapacity();
                for (groups.membersOf(group)) |local| if (!batches.done(@intCast(local))) try batch.append(allocator, @intCast(local));
                if (batch.items.len != group.len) try batches.repeat(&batch, program, &retry);
            }
        }
        if (options.function_roots) return;
        // The levels order the roots by the reads checking records. A root
        // that read a value no checked reference names (a method a
        // dictionary selects at runtime) stayed pending, and runs again now.
        batch.clearRetainingCapacity();
        for (0..pending.len) |local| if (!batches.done(@intCast(local))) try batch.append(allocator, @intCast(local));
        if (batch.items.len == 0) return;
        Timing.addCount(options.timing, .retry_passes, 1);
        try batches.repeat(&batch, program, &retry);
        // No root left can complete, so each fails as it reads.
        if (batch.items.len != 0) try batches.run(batch.items, program, null);
    }

    /// Every root of the module is complete.
    fn finish(self: *ModuleEvaluation, shared: Shared, evaluations: *ModuleEvaluations) FinalizeError!void {
        self.state = .done;
        evaluations.remaining -= 1;
        if (shared.options.boxy_objects) |source| try source.completed(source.context, self.artifact(shared));
    }
};

/// The lowering and compilation of one module's pending roots as one
/// `.boxy` program, as a task of the object scheduler's session. The task
/// reads the checked modules and the loaded objects' symbols, and writes
/// nothing another thread reads: the evaluating thread runs the program
/// once it is built (`ModuleEvaluation.run`).
const ProgramBuild = struct {
    allocator: Allocator,
    /// Position in the evaluations.
    evaluation: u32,
    program_modules: []const ProgramModule,
    /// The modules the program lowers, which the evaluation's other programs
    /// of them share.
    modules: *LoweredModules,
    roots: []const checked_root_graph.Root,
    graph: *const checked_root_graph.Graph,
    /// The roots the program evaluates: positions in `roots`, ascending.
    pending: []const u32,
    /// Whether the roots hold function values, or are read by one that does.
    functions: bool,
    /// The options the program runs under.
    run_options: Options,
    outcome: enum { pending, failed, built } = .pending,
    failure: FinalizeError = undefined,
    /// The program's roots in the levels the values they read give them.
    groups: ?ProducerGroups = null,
    /// The program's lowering, which `program` points into.
    lowered: ?lir.CheckedPipeline.LoweredProgram = null,
    program: ?EvaluationProgram(ProgramPtr) = null,

    const ProgramPtr = if (compilerHostMustUseInterpreterForCtfe()) *InterpreterProgram else *DevProgram;

    fn create(
        allocator: Allocator,
        evaluation: *const ModuleEvaluation,
        shared: ModuleEvaluation.Shared,
        pending: []const u32,
        modules: *LoweredModules,
        functions: bool,
    ) Allocator.Error!*ProgramBuild {
        const self = try allocator.create(ProgramBuild);
        var run_options = modules.options;
        // A failure-reporting program's roots fail as they read.
        run_options.function_roots = functions and evaluation.phase == .functions;
        self.* = .{
            .allocator = allocator,
            .evaluation = evaluation.index,
            .program_modules = shared.modules,
            .modules = modules,
            .roots = shared.roots,
            .graph = shared.graph,
            .pending = pending,
            .functions = functions,
            .run_options = run_options,
        };
        return self;
    }

    fn destroy(self: *ProgramBuild) void {
        if (self.program) |*program| program.deinit();
        if (self.lowered) |*lowered| lowered.deinit();
        if (self.groups) |*groups| groups.deinit(self.allocator);
        self.allocator.free(self.pending);
        self.allocator.destroy(self);
    }

    fn run(context: *anyopaque, _: base.post_check_task_executor.Worker) ?*anyopaque {
        const self: *ProgramBuild = @ptrCast(@alignCast(context));
        self.complete();
        return null;
    }

    /// Lower and compile the program.
    fn complete(self: *ProgramBuild) void {
        std.debug.assert(self.outcome == .pending);
        if (self.build()) {
            self.outcome = .built;
        } else |err| {
            self.failure = err;
            self.outcome = .failed;
        }
    }

    fn build(self: *ProgramBuild) FinalizeError!void {
        const options = self.run_options;
        const build_started = Timing.startStep(options.timing);
        defer Timing.finishStep(options.timing, build_started, .program_build);
        const allocator = self.allocator;
        const roots = self.roots;
        const pending = self.pending;
        {
            var reads = try PendingReads.init(allocator, self.graph, pending);
            defer reads.deinit();
            self.groups = try ProducerGroups.build(allocator, IdentityScheduler{}, reads.rows);
        }

        const requests = try allocator.alloc(checked.RootRequest, pending.len);
        defer allocator.free(requests);
        const source_modules = try allocator.alloc(checked.ModuleId, pending.len);
        defer allocator.free(source_modules);
        for (pending, requests, source_modules) |member, *request, *source| {
            request.* = roots[member].request;
            source.* = self.program_modules[roots[member].module].module.key.digest();
        }
        const modules = self.modules;
        var target = modules.target;
        target.boxy_stored_functions = self.functions;
        target.boxy_shared_modules = &modules.set;
        const lowering_started = Timing.startStep(options.timing);
        self.lowered = try lowerFinalizationModulesToLir(allocator, modules.lowering_modules, .{ .requests = requests, .source_modules = source_modules }, target);
        Timing.finishStep(options.timing, lowering_started, .program_lowering);
        const lowered = &self.lowered.?;
        if (lowered.lir_result.const_roots.items.len != pending.len) finalizationInvariant("the Boxy evaluator's lowering published a different count of compile-time roots than it was asked for");
        if (options.compile_time_program_observer) |observer| try observer.observe(observer.context, &lowered.lir_result);
        if (modules.owners == null) {
            modules.owners = try ModuleOwners.init(allocator, lowered.lir_result.loweringModules(), self.program_modules);
            modules.owners.?.unfinalized = options.unfinalized_reports;
        }
        self.program = try initEvaluationProgram(ProgramPtr, allocator, modules.lowering_modules, lowered, options);
        try markRootSlotsUnfilled(self.program.?.ptr(), lowered);
    }
};

/// The modules the programs of one evaluation lower, with what those programs
/// read about the modules alone: the first program makes it, and each later
/// one reads it, so a program's setup costs what its own roots reach.
const LoweredModules = struct {
    lowering_modules: lir.CheckedPipeline.CheckedModuleSet,
    /// The target each program lowers under, but for what its roots decide.
    target: lir.CheckedPipeline.TargetConfig,
    options: Options,
    set: ?*lir.CheckedPipeline.BoxyModuleSet = null,
    /// The report owners of the modules each program's rows name, which
    /// every program of the set names by the same ids.
    owners: ?ModuleOwners = null,

    fn deinit(self: *LoweredModules, allocator: Allocator) void {
        if (self.owners) |*owners| owners.deinit(allocator);
        if (self.set) |set| set.destroy();
    }
};

/// The reads of each of a list of roots within the list: each row holds
/// positions in the list.
const PendingReads = struct {
    arena: std.heap.ArenaAllocator,
    rows: []const []const u32,

    /// The reads of `pending`, distinct positions in the graph's roots.
    fn init(allocator: Allocator, graph: *const checked_root_graph.Graph, pending: []const u32) Allocator.Error!PendingReads {
        var arena = std.heap.ArenaAllocator.init(allocator);
        errdefer arena.deinit();
        var positions = std.AutoHashMapUnmanaged(u32, u32).empty;
        defer positions.deinit(allocator);
        try positions.ensureTotalCapacity(allocator, @intCast(pending.len));
        for (pending, 0..) |member, position| positions.putAssumeCapacity(member, @intCast(position));
        const rows = try arena.allocator().alloc([]const u32, pending.len);
        var projection: checked_root_graph.Projection = .{};
        defer projection.deinit(allocator);
        var row = std.ArrayList(u32).empty;
        defer row.deinit(allocator);
        for (pending, rows) |member, *out| {
            row.clearRetainingCapacity();
            projection.start(graph, member);
            while (projection.next()) |read| {
                if (positions.get(read.producer)) |position| {
                    try row.append(allocator, position);
                } else try projection.omit(allocator, graph, read);
            }
            // Distinct omitted wrappers can reach the same local producer.
            // A row needing no expansion was already sorted and unique.
            if (projection.expanded.count() != 0) {
                std.sort.pdq(u32, row.items, {}, std.sort.asc(u32));
                var unique: usize = 0;
                for (row.items) |read| {
                    if (unique != 0 and row.items[unique - 1] == read) continue;
                    row.items[unique] = read;
                    unique += 1;
                }
                row.shrinkRetainingCapacity(unique);
            }
            out.* = try arena.allocator().dupe(u32, row.items);
        }
        return .{ .arena = arena, .rows = rows };
    }

    fn deinit(self: *PendingReads) void {
        self.arena.deinit();
    }
};

/// The order an evaluation's function-holding roots, and the pending roots
/// they read, run in. Each stage is one program: every group of roots that
/// read each other whose reads outside the group are complete.
const FunctionRoots = struct {
    /// Positions in the evaluation's roots, ascending.
    members: []const u32,
    groups: ProducerGroups,
    states: []Group,
    /// The groups reading each group, once per read: `Group.readers`.
    readers: []u32,
    /// The groups the next stage runs.
    ready: std.ArrayList(u32) = .empty,
    /// The groups whose last program completed none of their roots. Each
    /// runs again once every other group that can complete has, since a value
    /// no checked reference names may have been what it waited for.
    stuck: std.ArrayList(u32) = .empty,
    /// The groups of the stage in progress.
    running: std.ArrayList(u32) = .empty,
    /// The roots of the stage in progress.
    stage: std.ArrayList(u32) = .empty,
    incomplete_groups: usize,
    /// Whether a root completed since `stuck` last ran.
    progressed: bool = false,

    const Group = struct {
        /// The roots not yet complete.
        incomplete: u32,
        /// The reads of groups not yet complete.
        waits: u32 = 0,
        /// The groups reading this one: `FunctionRoots.readers` from here to
        /// the next group's start.
        readers: u32 = 0,
    };

    const Outcome = enum { complete, progressing, failing };

    fn init(allocator: Allocator, graph: *const checked_root_graph.Graph, pending: []const u32) Allocator.Error!FunctionRoots {
        var reads = try PendingReads.init(allocator, graph, pending);
        defer reads.deinit();
        const members = try allocator.dupe(u32, pending);
        errdefer allocator.free(members);
        var groups = try ProducerGroups.build(allocator, IdentityScheduler{}, reads.rows);
        errdefer groups.deinit(allocator);
        const count = groups.groups.items.len;
        const group_of = try allocator.alloc(u32, members.len);
        defer allocator.free(group_of);
        // One more than the groups, so each group's readers end where the
        // next group's start.
        const states = try allocator.alloc(Group, count + 1);
        errdefer allocator.free(states);
        states[count] = .{ .incomplete = 0 };
        for (groups.groups.items, states[0..count], 0..) |group, *state, index| {
            state.* = .{ .incomplete = group.len };
            for (groups.membersOf(group)) |member| group_of[member] = @intCast(index);
        }
        for (reads.rows, group_of) |row, reader| for (row) |read| {
            if (group_of[read] == reader) continue;
            states[reader].waits += 1;
            states[group_of[read] + 1].readers += 1;
        };
        for (states[1..], states[0..count]) |*state, previous| state.readers += previous.readers;
        const readers = try allocator.alloc(u32, states[count].readers);
        errdefer allocator.free(readers);
        const next = try allocator.alloc(u32, count);
        defer allocator.free(next);
        for (next, states[0..count]) |*slot, state| slot.* = state.readers;
        for (reads.rows, group_of) |row, reader| for (row) |read| {
            const group = group_of[read];
            if (group == reader) continue;
            readers[next[group]] = reader;
            next[group] += 1;
        };
        var ready = std.ArrayList(u32).empty;
        errdefer ready.deinit(allocator);
        for (states[0..count], 0..) |state, index| if (state.waits == 0) try ready.append(allocator, @intCast(index));
        return .{ .members = members, .groups = groups, .states = states, .readers = readers, .ready = ready, .incomplete_groups = count };
    }

    fn deinit(self: *FunctionRoots, allocator: Allocator) void {
        self.stage.deinit(allocator);
        self.running.deinit(allocator);
        self.stuck.deinit(allocator);
        self.ready.deinit(allocator);
        allocator.free(self.readers);
        allocator.free(self.states);
        self.groups.deinit(allocator);
        allocator.free(self.members);
    }

    /// The roots of the next stage: positions in the evaluation's roots,
    /// ascending.
    fn startStage(self: *FunctionRoots, allocator: Allocator) Allocator.Error![]const u32 {
        const source = if (self.ready.items.len != 0) &self.ready else blk: {
            self.progressed = false;
            break :blk &self.stuck;
        };
        std.debug.assert(source.items.len != 0);
        const finished = self.running;
        self.running = source.*;
        source.* = finished;
        source.clearRetainingCapacity();
        self.stage.clearRetainingCapacity();
        for (self.running.items) |index| try self.addGroup(allocator, index);
        std.sort.pdq(u32, self.stage.items, {}, std.sort.asc(u32));
        return self.stage.items;
    }

    fn addGroup(self: *FunctionRoots, allocator: Allocator, index: u32) Allocator.Error!void {
        const group = self.groups.groups.items[index];
        for (self.groups.membersOf(group)[0..self.states[index].incomplete]) |member| try self.stage.append(allocator, self.members[member]);
    }

    /// Every root no stage could complete.
    fn startFailures(self: *FunctionRoots, allocator: Allocator) Allocator.Error![]const u32 {
        self.stage.clearRetainingCapacity();
        for (self.states[0..self.groups.groups.items.len], 0..) |state, index| if (state.incomplete != 0) try self.addGroup(allocator, @intCast(index));
        std.sort.pdq(u32, self.stage.items, {}, std.sort.asc(u32));
        return self.stage.items;
    }

    /// Take the stage's completed roots, making ready each group whose reads
    /// they were the last of.
    fn finishStage(self: *FunctionRoots, allocator: Allocator, completion: anytype) Allocator.Error!Outcome {
        for (self.running.items) |index| {
            const group = self.groups.groups.items[index];
            const members = self.groups.member_list.items[group.start..][0..group.len];
            // The group's incomplete roots stay first among its members.
            const state = &self.states[index];
            var kept: u32 = 0;
            for (members[0..state.incomplete]) |*member| {
                if (completion.isDone(self.members[member.*])) continue;
                const incomplete = member.*;
                member.* = members[kept];
                members[kept] = incomplete;
                kept += 1;
            }
            const completed = state.incomplete - kept;
            state.incomplete = kept;
            if (completed == 0) {
                try self.stuck.append(allocator, index);
                continue;
            }
            self.progressed = true;
            if (kept != 0) {
                try self.ready.append(allocator, index);
                continue;
            }
            self.incomplete_groups -= 1;
            for (self.readers[state.readers..self.states[index + 1].readers]) |reader| {
                self.states[reader].waits -= 1;
                if (self.states[reader].waits == 0) try self.ready.append(allocator, reader);
            }
        }
        if (self.incomplete_groups == 0) return .complete;
        return if (self.ready.items.len != 0 or self.progressed) .progressing else .failing;
    }
};

/// Mark every compile-time value slot of a `.boxy` program failed with the
/// failure a read of a value not yet evaluated reports: a root reading
/// another the program has not completed fails as the recursion that
/// evaluating it in place would end in, and the evaluator reruns it once
/// the value completes (`CycleRetry`). Completing a root publishes its
/// value and clears the mark (`publishRoot`).
fn markRootSlotsUnfilled(program: anytype, lowered: *lir.CheckedPipeline.LoweredProgram) FinalizeError!void {
    const result = &lowered.lir_result;
    for (result.static_data_values.items) |entry| {
        const root = entry.compile_time_root orelse continue;
        if (root.role != .value) continue;
        const owner = result.loweringModuleId(root.module) orelse finalizationInvariant("a compile-time value slot names a module its program does not lower");
        if (builtin.mode == .debug) {
            const evaluated = for (result.const_roots.items) |plan| {
                const root_id = plan.request.compile_time_root.get() orelse continue;
                if (plan.owner == owner and root.root.eql(.{ .checked = root_id })) break true;
            } else false;
            if (!evaluated) finalizationInvariant("a compile-time program reads the slot of a root it does not evaluate");
        }
        const failure: SlotFailure = .{ .message = base.stack_overflow.program_message, .kind = .crash };
        if (@TypeOf(program) == *DevProgram) {
            try program.publishFailure(lowered, owner, root.root, failure);
        } else {
            try program.slotEnvironment().publishFailure(lowered, owner, root.root, failure, .{ .resolve = InterpreterProgram.resolveFunction });
        }
    }
}

/// The roots of a built `.boxy` program, run in batches.
const BoxyBatches = struct {
    allocator: Allocator,
    modules: []const ProgramModule,
    states: []RootCompletionState,
    roots: []const checked_root_graph.Root,
    /// The program's roots: positions in `roots`.
    pending: []const u32,
    options: Options,
    lowered: *lir.CheckedPipeline.LoweredProgram,
    const_roots: []const LirProgram.ConstRootPlan,
    owners: *ModuleOwners,

    /// Whether the root at position `local` of `pending` is complete.
    fn done(self: *const BoxyBatches, local: u32) bool {
        const root = self.roots[self.pending[local]];
        return self.states[root.module].isDone(root.root);
    }

    /// Run the roots `batch` (positions in `pending`) and store their values,
    /// each module's roots together. `retry` leaves a root that read a member
    /// of it not yet evaluated to run again.
    fn run(self: *const BoxyBatches, batch: []const u32, program: anytype, retry: ?*CycleRetry) FinalizeError!void {
        const allocator = self.allocator;
        var by_module = std.AutoArrayHashMapUnmanaged(u32, std.ArrayList(u32)).empty;
        defer {
            for (by_module.values()) |*locals| locals.deinit(allocator);
            by_module.deinit(allocator);
        }
        for (batch) |local| {
            const entry = try by_module.getOrPut(allocator, self.roots[self.pending[local]].module);
            if (!entry.found_existing) entry.value_ptr.* = .empty;
            try entry.value_ptr.append(allocator, local);
        }
        for (by_module.keys(), by_module.values()) |module, locals| try self.runModule(module, locals.items, program, retry);
    }

    /// `run` for roots of one module.
    fn runModule(self: *const BoxyBatches, module_index: u32, batch: []const u32, program: anytype, retry: ?*CycleRetry) FinalizeError!void {
        const allocator = self.allocator;
        const owners = self.owners;
        const entry = self.modules[module_index];
        const state = &self.states[module_index];
        var stage_options = self.options;
        stage_options.retry = retry;
        const requests = try allocator.alloc(checked.RootRequest, batch.len);
        defer allocator.free(requests);
        const root_ids = try allocator.alloc(checked.ComptimeRootId, batch.len);
        defer allocator.free(root_ids);
        const plans = try allocator.alloc(LirProgram.ConstRootPlan, batch.len);
        defer allocator.free(plans);
        for (batch, requests, root_ids, plans) |local, *request, *root_id, *plan| {
            const root = self.roots[self.pending[local]];
            request.* = root.request;
            root_id.* = root.root;
            plan.* = self.const_roots[local];
        }
        _ = try evalProgramRoots(allocator, entry.module, requests, root_ids, state, entry.problem_store, owners, stage_options, self.lowered, plans, program);
        // Every other artifact of the module's checked identity repeats each
        // root that completed; it owns its own store and diagnostics, while
        // site observations apply once.
        var alias = owners.nextAlias(module_index);
        while (alias) |alias_index| : (alias = owners.nextAlias(alias_index)) {
            const alias_entry = self.modules[alias_index];
            const alias_state = &self.states[alias_index];
            var alias_options = stage_options;
            alias_options.retry = null;
            const previous_report_sites = owners.report_sites;
            owners.report_sites = false;
            defer owners.report_sites = previous_report_sites;
            const alias_requests = alias_entry.module.root_requests.compileTimeRequests();
            for (root_ids, plans) |id, plan| {
                if (!state.isDone(id)) continue;
                const request_index = alias_state.requestIndexForRoot(id);
                _ = try evalProgramRoots(allocator, alias_entry.module, &.{alias_requests.at(request_index)}, alias_state.request_root_ids[request_index..][0..1], alias_state, alias_entry.problem_store, owners, alias_options, self.lowered, &.{plan}, program);
            }
        }
    }

    /// Run the roots `remaining` again for as long as each run completes one
    /// of them: a read of another such root fails as the recursion evaluating
    /// it in place would end in (its slot is unfilled), so a root that failed
    /// only by such a read runs again once another completes. Leaves the
    /// roots no run could complete.
    fn repeat(self: *const BoxyBatches, remaining: *std.ArrayList(u32), program: anytype, retry: *CycleRetry) FinalizeError!void {
        while (remaining.items.len != 0) {
            try self.run(remaining.items, program, retry);
            var kept: usize = 0;
            for (remaining.items) |local| {
                if (self.done(local)) {
                    retry.complete(local);
                    continue;
                }
                remaining.items[kept] = local;
                kept += 1;
            }
            const progressed = kept != remaining.items.len;
            remaining.shrinkRetainingCapacity(kept);
            if (!progressed) return;
        }
    }
};

/// The compile-time requests each finalized module's roots publish, in
/// request order: all of them, or the ones a demand-driven program demands.
const PublishedRequests = struct {
    by_module: [][]checked.RootRequest = &.{},

    fn init(
        self: *PublishedRequests,
        allocator: Allocator,
        modules: []const ProgramModule,
        roots: []const lir.CheckedPipeline.MonotypeRoot,
        lowering_modules: []const checked.ModuleId,
    ) Allocator.Error!void {
        const Key = struct { module: [32]u8, root: checked.ComptimeRootId };
        var demanded = std.AutoHashMapUnmanaged(Key, void).empty;
        defer demanded.deinit(allocator);
        for (roots) |root| {
            const id = root.request.compile_time_root.get() orelse finalizationInvariant("published compile-time root lacked its checked root identity");
            try demanded.put(allocator, .{ .module = lowering_modules[@backingInt(root.owner)].bytes, .root = id }, {});
        }
        self.by_module = try allocator.alloc([]checked.RootRequest, modules.len);
        @memset(self.by_module, &.{});
        for (modules, self.by_module) |entry, *slot| {
            var list = std.ArrayList(checked.RootRequest).empty;
            errdefer list.deinit(allocator);
            for (entry.module.root_requests.compile_time_schedule.items()) |request_order| {
                const request = entry.module.root_requests.requests.items()[request_order];
                if (demanded.contains(.{ .module = entry.module.key.bytes, .root = compileTimeRootForRequest(entry.module, request) }))
                    try list.append(allocator, request);
            }
            slot.* = try list.toOwnedSlice(allocator);
        }
    }

    fn deinit(self: *PublishedRequests, allocator: Allocator) void {
        for (self.by_module) |requests| allocator.free(requests);
        allocator.free(self.by_module);
        self.* = .{};
    }
};

/// Record, for every root this compilation evaluated, the checked roots its
/// body reads, beside the reads earlier compilations recorded for roots they
/// evaluated.
fn recordEvaluatedRootReads(
    allocator: Allocator,
    modules: []const ProgramModule,
    published: *const PublishedRequests,
    demand: lir.CheckedPipeline.ComptimeDemand,
) Allocator.Error!void {
    var refs = std.ArrayList(checked.CompileTimeRootReadTable.Ref).empty;
    defer refs.deinit(allocator);
    var inputs = std.ArrayList(checked.CompileTimeRootReadTable.Input).empty;
    defer inputs.deinit(allocator);
    var ranges = std.ArrayList(struct { start: usize, len: usize }).empty;
    defer ranges.deinit(allocator);
    var position: usize = 0;
    for (modules, published.by_module) |entry, requests| {
        refs.clearRetainingCapacity();
        inputs.clearRetainingCapacity();
        ranges.clearRetainingCapacity();
        for (requests) |_| {
            const start = refs.items.len;
            for (demand.rootReads(position)) |read| try refs.append(allocator, .{ .module = read.module.bytes, .root = read.root });
            try ranges.append(allocator, .{ .start = start, .len = refs.items.len - start });
            position += 1;
        }
        for (requests, ranges.items) |request, range| {
            try inputs.append(allocator, .{ .root = compileTimeRootForRequest(entry.module, request), .reads = refs.items[range.start..][0..range.len] });
        }
        if (inputs.items.len == 0) continue;
        const merged = try checked.CompileTimeRootReadTable.merge(
            entry.module.evaluationAllocator(),
            entry.module.compile_time_root_reads,
            entry.module.compile_time_roots.roots.items().len,
            inputs.items,
        );
        if (entry.module.freesReplacedEvaluationColumns()) entry.module.compile_time_root_reads.deinit(entry.module.evaluationAllocator());
        entry.module.compile_time_root_reads = merged;
    }
    if (position != demand.root_reads.len) finalizationInvariant("published compile-time roots did not match the finalized modules' demanded requests");
}

/// The requests of `set` without the literal argument roots of the program's
/// modules, which a Solved program never specializes. The requests and their
/// owners are owned copies when any was left out (`freeSolvedRootRequests`).
fn solvedRootRequests(
    allocator: Allocator,
    modules: []const ProgramModule,
    root_key: checked.ModuleId,
    set: lir.CheckedPipeline.RootRequestSet,
) Allocator.Error!lir.CheckedPipeline.RootRequestSet {
    var any_literal = false;
    for (set.requests, 0..) |request, index| {
        if (isLiteralArgumentRequest(modules, root_key, set, request, index)) any_literal = true;
    }
    if (!any_literal) return set;
    var requests = std.ArrayList(checked.RootRequest).empty;
    errdefer requests.deinit(allocator);
    var source_modules = std.ArrayList(checked.ModuleId).empty;
    errdefer source_modules.deinit(allocator);
    for (set.requests, 0..) |request, index| {
        if (isLiteralArgumentRequest(modules, root_key, set, request, index)) continue;
        try requests.append(allocator, request);
        if (set.source_modules.len != 0) try source_modules.append(allocator, set.source_modules[index]);
    }
    var filtered = set;
    filtered.requests = try requests.toOwnedSlice(allocator);
    filtered.source_modules = try source_modules.toOwnedSlice(allocator);
    return filtered;
}

fn freeSolvedRootRequests(allocator: Allocator, filtered: lir.CheckedPipeline.RootRequestSet, original: lir.CheckedPipeline.RootRequestSet) void {
    if (filtered.requests.ptr == original.requests.ptr) return;
    allocator.free(filtered.requests);
    allocator.free(filtered.source_modules);
}

/// Whether request `index` of `set` names a literal argument root of one of
/// the program's modules.
fn isLiteralArgumentRequest(
    modules: []const ProgramModule,
    root_key: checked.ModuleId,
    set: lir.CheckedPipeline.RootRequestSet,
    request: checked.RootRequest,
    index: usize,
) bool {
    const root_id = request.compile_time_root.get() orelse return false;
    const owner = if (set.source_modules.len == 0) root_key else set.source_modules[index];
    for (modules) |entry| {
        if (!entry.module.key.digest().eql(owner)) continue;
        return entry.module.compile_time_roots.root(root_id).isBoxyEvaluated();
    }
    return false;
}

/// A requested root nothing demanded stays unevaluated: the explicit state a
/// later compilation that demands it evaluates it from.
fn sealUndemandedRoots(modules: []const ProgramModule) void {
    for (modules) |entry| {
        for (entry.module.root_requests.compile_time_schedule.items()) |request_order| {
            const request = entry.module.root_requests.requests.items()[request_order];
            const root = compileTimeRootForRequest(entry.module, request);
            if (entry.module.compile_time_roots.root(root).payload == .pending) {
                entry.module.compile_time_roots.fillPayload(root, .unevaluated);
            }
        }
    }
}

/// Lower a `.boxy` runtime program whose modules finished checking outside a
/// program session.
pub fn lowerBoxyRuntime(
    allocator: Allocator,
    modules: lir.CheckedPipeline.CheckedModuleSet,
    roots: lir.CheckedPipeline.RootRequestSet,
    target: lir.CheckedPipeline.TargetConfig,
) RuntimeMaterializationError!lir.CheckedPipeline.LoweredProgram {
    std.debug.assert(target.specialization_strategy == .boxy);
    try lir.CheckedPipeline.requireHostedProceduresBound(modules, target);
    var prepared = try lir.CheckedPipeline.prepareBoxyCheckedModules(allocator, modules, roots, target);
    defer prepared.deinit();
    return prepared.lower(target);
}

/// Where each runtime request sits in the specialized program's root plan.
/// A runtime consumer continues a specialization whose plan evaluates no
/// compile-time root and leads with every program root, in order
/// (`planRoots`), and its requests are those program roots in the same
/// order, so request `i` is root `i`.
/// Positions are never recovered by comparing requests: two modules with
/// identical content share one checked artifact, so their roots are equal
/// requests that still belong to distinct test-plan entries.
fn runtimeRootPositions(
    allocator: Allocator,
    program_roots: lir.CheckedPipeline.RootRequestSet,
    runtime_roots: lir.CheckedPipeline.RootRequestSet,
    lss_runtime: bool,
) Allocator.Error![]u32 {
    if (!lss_runtime) return try allocator.alloc(u32, 0);
    if (runtime_roots.include_provided_data_exports and !program_roots.include_provided_data_exports)
        finalizationInvariant("runtime consumer materializes provided data exports the program roots omit");
    if (runtime_roots.include_internal_static_data and !program_roots.include_internal_static_data)
        finalizationInvariant("runtime consumer materializes internal static data the program roots omit");
    if (!std.meta.eql(runtime_roots.layout_requests, program_roots.layout_requests) and runtime_roots.layout_requests.len != 0)
        finalizationInvariant("runtime consumer requested layouts the program roots omit");
    if (!std.meta.eql(runtime_roots.static_data_requests, program_roots.static_data_requests) and runtime_roots.static_data_requests.len != 0)
        finalizationInvariant("runtime consumer requested static data the program roots omit");
    if (runtime_roots.requests.len != program_roots.requests.len)
        finalizationInvariant("runtime consumer's requests differ from the program roots compile-time evaluation specialized");
    if (std.debug.runtime_safety) {
        for (runtime_roots.requests, program_roots.requests) |request, program_request| {
            if (!std.meta.eql(program_request, request))
                finalizationInvariant("runtime consumer's requests differ from the program roots compile-time evaluation specialized");
        }
    }
    const positions = try allocator.alloc(u32, runtime_roots.requests.len);
    for (positions, 0..) |*position, index| position.* = @intCast(index);
    return positions;
}

/// The program one stage evaluates in, native or interpreted.
fn EvaluationProgram(comptime ProgramPtr: type) type {
    return struct {
        storage: if (ProgramPtr == *DevProgram) DevProgram else *InterpreterProgram,

        fn ptr(self: *@This()) ProgramPtr {
            return if (ProgramPtr == *DevProgram) &self.storage else self.storage;
        }

        fn deinit(self: *@This()) void {
            if (ProgramPtr == *DevProgram) self.storage.deinit() else self.storage.deinit();
        }
    };
}

fn initEvaluationProgram(
    comptime ProgramPtr: type,
    allocator: Allocator,
    lowering_modules: lir.CheckedPipeline.CheckedModuleSet,
    lowered: *lir.CheckedPipeline.LoweredProgram,
    options: Options,
) FinalizeError!EvaluationProgram(ProgramPtr) {
    if (ProgramPtr == *InterpreterProgram) return .{ .storage = try InterpreterProgram.init(allocator, lowering_modules, lowered, options) };
    var native = try DevProgram.init(allocator, lowering_modules, lowered, options);
    if (native.extraction) |*kept| native.codegen.static_strings = kept.static_strings.view();
    return .{ .storage = native };
}

/// What a staged evaluation lowers each stage under: the consumer settings
/// every stage shares.
const StageConsumer = struct {
    target_usize: base.target.TargetUsize,
    erased_capture_prefix: u32,
    inline_expects: lir.CheckedPipeline.InlineExpectMode,
    observers: lir.CheckedPipeline.Observers,
    lir_policy: lir.CheckedPipeline.LirPolicy,
};

/// Evaluate the compile-time producers of a Solved program in dependency
/// order, lowering each level's code only once every value it reads exists
/// (design.md "Dependency-Ordered Compile-Time Evaluation"). Each level is
/// lowered as a consumer of the Solved program that reads the completed
/// values of the levels before it the way a build reads them: folded where
/// they fold, read from their slots otherwise, and guarded only where they
/// failed.
fn evaluateStaged(
    allocator: Allocator,
    modules: []const ProgramModule,
    published: *const PublishedRequests,
    lowering_modules: lir.CheckedPipeline.CheckedModuleSet,
    prepared: *lir.CheckedPipeline.PreparedSolved,
    consumer: StageConsumer,
    compile_time_root_count: usize,
    options: Options,
) FinalizeError!CompletedStages {
    const lifted = &prepared.program.lifted;
    const plan_roots = lifted.rootsView()[0..compile_time_root_count];
    const roots = try allocator.alloc(ProducerRoot, plan_roots.len);
    defer allocator.free(roots);
    for (plan_roots, roots) |root, *producer| producer.* = .{ .owner = root.owner, .request = root.request };
    const literal_roots = lifted.literalRootsView();
    const literals = try allocator.alloc(ProducerLiteral, literal_roots.len);
    defer allocator.free(literals);
    for (literal_roots, literals) |root, *literal| literal.* = .{ .module = root.module, .site = root.site };
    const producers: Producers = .{ .roots = roots, .literals = literals };

    var graph = try prepared.producerGraph(allocator, compile_time_root_count);
    defer graph.deinit(allocator);

    const ProgramPtr = if (comptime compilerHostMustUseInterpreterForCtfe()) *InterpreterProgram else *DevProgram;
    var evaluation: Evaluation(ProgramPtr) = undefined;
    try evaluation.init(allocator, modules, published, lifted.loweringModules(), producers, options);
    defer evaluation.deinit();
    var groups = try ProducerGroups.build(allocator, &evaluation, graph.deps);
    defer groups.deinit(allocator);

    // The roots whose completed values the program reads, so each one's
    // stage declares the slot its value is frozen into.
    const ReadKey = struct { module: [32]u8, root: checked.ComptimeRootId };
    var read_roots = std.AutoHashMap(ReadKey, @FieldType(lir.CheckedPipeline.CompletedValueRequest, "value")).init(allocator);
    defer read_roots.deinit();
    for (prepared.comptimeValueReads()) |read| switch (read.root) {
        .checked => |id| try read_roots.put(.{ .module = read.module.bytes, .root = id }, read),
        .literal => finalizationInvariant("producer recorded a read of a literal root as checked module demand"),
    };

    var completed = CompletedStages.init(allocator);
    errdefer completed.deinit();
    for (groups.groups.items) |group| for (groups.membersOf(group)) |ordinal| {
        const gop = try completed.levels.getOrPut(allocator, CompletedStages.producerSlotKey(producers, lifted.loweringModules(), ordinal));
        gop.value_ptr.* = if (gop.found_existing) @min(gop.value_ptr.*, group.level) else group.level;
    };
    var stage_roots = std.ArrayList(u32).empty;
    defer stage_roots.deinit(allocator);
    var stage_literals = std.ArrayList(lir.LIR.LiteralRootId).empty;
    defer stage_literals.deinit(allocator);
    var completed_values = std.ArrayList(lir.CheckedPipeline.CompletedValueRequest).empty;
    defer completed_values.deinit(allocator);
    var stage_producers = std.ArrayList(usize).empty;
    defer stage_producers.deinit(allocator);
    // Where each failed producer failed. A later stage reading a failed
    // value reports the failure there, so each stage's program takes the
    // origins the stages before it published and adds its own while it runs.
    var failure_origins = std.AutoHashMapUnmanaged(StaticSlotEnvironment.ProducerOriginKey, lir.LIR.ComptimeFailureOrigin).empty;
    defer failure_origins.deinit(allocator);
    for (0..groups.level_count) |level| {
        try options.checkCancelRequest();
        stage_roots.clearRetainingCapacity();
        stage_literals.clearRetainingCapacity();
        completed_values.clearRetainingCapacity();
        stage_producers.clearRetainingCapacity();
        for (groups.atLevel(level)) |group| try stage_producers.appendSlice(allocator, groups.membersOf(group));
        std.sort.pdq(usize, stage_producers.items, {}, std.sort.asc(usize));
        completed.level = @intCast(level);
        for (stage_producers.items) |ordinal| {
            if (ordinal < roots.len) {
                try stage_roots.append(allocator, @intCast(ordinal));
                const root = roots[ordinal];
                const module = lifted.loweringModules()[@backingInt(root.owner)];
                if (read_roots.get(.{ .module = module.bytes, .root = root.request.compile_time_root.get().? })) |read| {
                    try completed_values.append(allocator, .{ .root = @intCast(ordinal), .value = read });
                }
            } else {
                try stage_literals.append(allocator, @fromBackingInt(@intCast(ordinal - roots.len)));
            }
        }
        const stage = try completed.lowerStage(prepared, .{
            .roots = .{
                .roots = stage_roots.items,
                .completed_values = completed_values.items,
                .layout_requests = false,
                .runtime_schema_requests = false,
                .literal_roots = .{ .only = stage_literals.items },
            },
            .target_usize = consumer.target_usize,
            .erased_capture_prefix = consumer.erased_capture_prefix,
            .inline_expects = consumer.inline_expects,
            .observers = consumer.observers,
            .lir_policy = consumer.lir_policy,
        }, stage_producers.items, producers, lifted.loweringModules());
        if (stage.lir_result.root_procs.items.len != stage_roots.items.len)
            finalizationInvariant("compile-time stage lowering changed its requested root count");
        if (options.compile_time_program_observer) |observer| try observer.observe(observer.context, &stage.lir_result);
        var program_storage = try initEvaluationProgram(ProgramPtr, allocator, lowering_modules, stage, options);
        defer program_storage.deinit();
        const program = program_storage.ptr();
        const slots = if (ProgramPtr == *DevProgram) &program.slots else program.slotEnvironment();
        slots.producer_origins = failure_origins;
        failure_origins = .empty;
        try evaluation.enterStage(stage, program, stage_roots.items);
        try evaluation.evaluateLevel(&groups, level);
        failure_origins = slots.producer_origins;
        slots.producer_origins = .empty;
        // The stage's image holds the values it read and the ones it
        // completed.
        const frozen = try program.freezeCompleted();
        if (stage.frozen_static_data) |*read| read.deinit();
        stage.frozen_static_data = frozen;
        if (ProgramPtr == *DevProgram and options.keep_artifacts) {
            var set = try program.extractExcerpts(stage);
            errdefer set.deinit();
            try completed.excerpts.append(allocator, set);
        }
        try completed.finishStage();
        // Later levels and a runtime consumer read only the level's completed
        // values and their representation metadata, never its procedures.
        stage.releaseCode();
    }
    try evaluation.finish();
    return completed;
}

/// A compile-time root a finalization evaluates, at its position in the
/// root plan.
const ProducerRoot = struct {
    owner: lir.LIR.LoweringModuleId,
    request: checked.RootRequest,
};

/// A literal root a finalization evaluates, at its id.
const ProducerLiteral = struct {
    module: checked.ModuleId,
    site: lir.LIR.LiteralRejectionSite,
};

/// The producers one finalization evaluates: its compile-time roots in root
/// plan order as producers `0..roots.len`, then its literal roots in id
/// order.
const Producers = struct {
    roots: []const ProducerRoot,
    literals: []const ProducerLiteral,

    fn count(self: Producers) usize {
        return self.roots.len + self.literals.len;
    }
};

/// Evaluates compile-time producers in dependency order (design.md
/// "Dependency-Ordered Compile-Time Evaluation"): every producer runs once
/// each producer its code reads has finished, and the producers of one level
/// of the dependency graph run together. Each level runs in a program
/// `enterStage` names; what evaluation learns about the producers, their
/// completion and their failures, outlives every one of those programs.
fn Evaluation(comptime ProgramPtr: type) type {
    return struct {
        const Self = @This();
        const State = struct {
            completion: RootCompletionState,
            /// The first producer naming each of this module's compile-time
            /// roots, by root id.
            ordinals: RootOrdinalColumn,
        };
        const Root = struct { module: usize, request: usize };

        allocator: Allocator,
        modules: []const ProgramModule,
        published: *const PublishedRequests,
        options: Options,
        owners: ModuleOwners,
        producers: Producers,
        states: []State,
        /// Every compile-time root producer's module and request.
        roots: []Root,
        /// Which literal roots have completed.
        literal_done: []bool,
        literal_failures: LiteralRootFailures,
        /// The program each literal root ran in, which its failure is
        /// reported against once every producer has run.
        literal_programs: []?*lir.CheckedPipeline.LoweredProgram,

        /// The program the current level runs in.
        lowered: *lir.CheckedPipeline.LoweredProgram = undefined,
        program: ProgramPtr = undefined,
        /// The current program's plan of each producer it evaluates.
        root_plans: ProgramPlans,
        literal_plans: ProgramPlans,

        fn init(
            self: *Self,
            allocator: Allocator,
            modules: []const ProgramModule,
            published: *const PublishedRequests,
            lowering_modules: []const checked.ModuleId,
            producers: Producers,
            options: Options,
        ) FinalizeError!void {
            var owners = try ModuleOwners.init(allocator, lowering_modules, modules);
            errdefer owners.deinit(allocator);
            owners.unfinalized = options.unfinalized_reports;
            const states = try allocator.alloc(State, modules.len);
            var initialized: usize = 0;
            errdefer {
                for (states[0..initialized]) |*state| {
                    state.completion.deinit();
                    state.ordinals.deinit(allocator);
                }
                allocator.free(states);
            }
            for (modules, states, published.by_module) |entry, *state, requests| {
                var completion = try RootCompletionState.init(allocator, entry.module, requests);
                errdefer completion.deinit();
                state.* = .{
                    .completion = completion,
                    .ordinals = try RootOrdinalColumn.initFilled(allocator, entry.module.compile_time_roots.roots.items().len),
                };
                initialized += 1;
            }
            const roots = try allocator.alloc(Root, producers.roots.len);
            errdefer allocator.free(roots);
            // The root plan records each root's owner and checked root id, so
            // the order is read out of the plan itself. Nothing here infers a
            // module from a root's position in the concatenated requests.
            for (producers.roots, roots, 0..) |producer, *root, ordinal| {
                const module_index = owners.position(producer.owner) orelse
                    finalizationInvariant("compile-time root named a checked module this finalization does not complete");
                const root_id = producer.request.compile_time_root.get() orelse
                    finalizationInvariant("compile-time root request reached finalization without its checked root identity");
                const state = &states[module_index];
                root.* = .{ .module = module_index, .request = state.completion.requestIndexForRoot(root_id) };
                if (state.ordinals.get(@backingInt(root_id))) |existing_ordinal| {
                    const existing: usize = @backingInt(existing_ordinal);
                    if (owners.nextAlias(module_index) == null) {
                        finalizationInvariant("root plan named one compile-time root twice");
                    }
                    // Shared identity permits repeated requests, never
                    // conflicting requests for the same root.
                    if (!std.meta.eql(producer.request, producers.roots[existing].request)) {
                        finalizationInvariant("root plan named conflicting requests for one compile-time root");
                    }
                } else {
                    var alias: ?u32 = module_index;
                    while (alias) |index| : (alias = owners.nextAlias(index)) {
                        _ = states[index].completion.requestIndexForRoot(root_id);
                        states[index].ordinals.set(@backingInt(root_id), @fromBackingInt(@as(u32, @intCast(ordinal))));
                    }
                }
            }
            for (states) |*state| {
                for (state.completion.request_root_ids) |id| {
                    if (!state.ordinals.isPresent(@backingInt(id))) {
                        finalizationInvariant("root plan omitted a requested compile-time root");
                    }
                }
            }
            const literal_done = try allocator.alloc(bool, producers.literals.len);
            errdefer allocator.free(literal_done);
            @memset(literal_done, false);
            var literal_failures = try LiteralRootFailures.init(allocator, producers.literals.len);
            errdefer literal_failures.deinit(allocator);
            const literal_programs = try allocator.alloc(?*lir.CheckedPipeline.LoweredProgram, producers.literals.len);
            @memset(literal_programs, null);
            self.* = .{
                .allocator = allocator,
                .modules = modules,
                .published = published,
                .options = options,
                .owners = owners,
                .producers = producers,
                .states = states,
                .roots = roots,
                .literal_done = literal_done,
                .literal_failures = literal_failures,
                .literal_programs = literal_programs,
                .root_plans = ProgramPlans.init(allocator),
                .literal_plans = ProgramPlans.init(allocator),
            };
            self.owners.literal_failures = &self.literal_failures;
        }

        fn deinit(self: *Self) void {
            for (self.states) |*state| {
                state.completion.deinit();
                state.ordinals.deinit(self.allocator);
            }
            self.allocator.free(self.states);
            self.allocator.free(self.roots);
            self.allocator.free(self.literal_done);
            self.literal_failures.deinit(self.allocator);
            self.allocator.free(self.literal_programs);
            self.root_plans.deinit();
            self.literal_plans.deinit();
            self.owners.deinit(self.allocator);
        }

        /// Run the next levels in `lowered`, whose compile-time root plans
        /// are those of `root_ordinals`, in order, and whose literal root
        /// plans name their producers by id.
        fn enterStage(self: *Self, lowered: *lir.CheckedPipeline.LoweredProgram, program: ProgramPtr, root_ordinals: []const u32) FinalizeError!void {
            self.lowered = lowered;
            self.program = program;
            self.root_plans.clearRetainingCapacity();
            self.literal_plans.clearRetainingCapacity();
            const const_roots = lowered.lir_result.const_roots.items;
            if (const_roots.len != root_ordinals.len) finalizationInvariant("lowered program published a different count of compile-time roots than it was asked for");
            for (const_roots, root_ordinals, 0..) |plan, ordinal, index| {
                const producer = self.producers.roots[ordinal];
                if (plan.owner != producer.owner or !std.meta.eql(plan.request, producer.request))
                    finalizationInvariant("lowered program changed a compile-time root's plan");
                try self.root_plans.put(ordinal, @fromBackingInt(@as(u32, @intCast(index))));
            }
            for (lowered.lir_result.literal_roots.items, 0..) |plan, index| {
                const raw = @backingInt(plan.id);
                const entry = try self.literal_plans.getOrPut(raw);
                if (raw >= self.producers.literals.len or entry.found_existing)
                    finalizationInvariant("lowered program published a literal root outside its producers");
                entry.value_ptr.* = @fromBackingInt(@as(u32, @intCast(index)));
                self.literal_programs[raw] = lowered;
            }
            if (builtin.mode != .debug) return;
            // Every compile-time value slot is some producer's.
            for (lowered.lir_result.static_data_values.items) |slot| {
                const root = slot.compile_time_root orelse continue;
                _ = self.producerOfSlot(root.module, root.root);
            }
        }

        /// The producer of every value of `module`'s `producer`.
        fn producerOfSlot(self: *const Self, module: checked.ModuleId, producer: lir.LIR.ComptimeProducer) usize {
            switch (producer) {
                .literal => |id| {
                    if (@backingInt(id) >= self.producers.literals.len) finalizationInvariant("compile-time slot names a literal root no producer evaluates");
                    return self.producers.roots.len + @backingInt(id);
                },
                .checked => |id| {
                    for (self.modules, self.states) |entry, state| {
                        if (!entry.module.key.digest().eql(module)) continue;
                        return @backingInt(state.ordinals.get(@backingInt(id)) orelse continue);
                    }
                    finalizationInvariant("compile-time slot has no declared producer");
                },
            }
        }

        fn rootId(self: *const Self, ordinal: usize) checked.ComptimeRootId {
            const root = self.roots[ordinal];
            return self.states[root.module].completion.request_root_ids[root.request];
        }

        /// The ordinal evaluation names a producer by: the first one for its
        /// checked identity.
        fn canonical(self: *const Self, ordinal: usize) usize {
            if (ordinal >= self.roots.len) return ordinal;
            return @backingInt(self.states[self.roots[ordinal].module].ordinals.get(@backingInt(self.rootId(ordinal))).?);
        }

        fn rootPlan(self: *const Self, ordinal: usize) LirProgram.ConstRootPlan {
            const index = self.root_plans.get(@intCast(ordinal)) orelse finalizationInvariant("a compile-time root ran in a program that does not lower it");
            return self.lowered.lir_result.const_roots.items[@backingInt(index)];
        }

        fn literalPlan(self: *const Self, index: usize) LirProgram.LiteralRootPlan {
            const plan = self.literal_plans.get(@intCast(index)) orelse finalizationInvariant("a literal root ran in a program that does not lower it");
            return self.lowered.lir_result.literal_roots.items[@backingInt(plan)];
        }

        /// Run every group of `level`: those that read no member of their
        /// own together, then each that does.
        fn evaluateLevel(self: *Self, groups: *const ProducerGroups, level: usize) FinalizeError!void {
            var batch = std.ArrayList(usize).empty;
            defer batch.deinit(self.allocator);
            for (groups.atLevel(level)) |group| {
                if (group.cyclic) continue;
                try batch.appendSlice(self.allocator, groups.membersOf(group));
            }
            try self.evaluateBatch(batch.items);
            for (groups.atLevel(level)) |group| {
                if (!group.cyclic) continue;
                try self.evaluateCycle(groups.membersOf(group));
            }
        }

        /// Evaluate independent producers together: each module's checked
        /// roots in one run, then each literal root.
        fn evaluateBatch(self: *Self, producers: []const usize) FinalizeError!void {
            const allocator = self.allocator;
            var requests = std.ArrayList(checked.RootRequest).empty;
            defer requests.deinit(allocator);
            var root_ids = std.ArrayList(checked.ComptimeRootId).empty;
            defer root_ids.deinit(allocator);
            var plans = std.ArrayList(LirProgram.ConstRootPlan).empty;
            defer plans.deinit(allocator);
            // The batch's checked roots by module, each module's in batch
            // order, and the modules in ascending order.
            const BatchRoot = struct {
                module: usize,
                position: usize,
                ordinal: usize,

                fn lessThan(_: void, a: @This(), b: @This()) bool {
                    return if (a.module != b.module) a.module < b.module else a.position < b.position;
                }
            };
            var batch_roots = std.ArrayList(BatchRoot).empty;
            defer batch_roots.deinit(allocator);
            for (producers, 0..) |ordinal, position| {
                if (ordinal >= self.roots.len) continue;
                try batch_roots.append(allocator, .{ .module = self.roots[ordinal].module, .position = position, .ordinal = ordinal });
            }
            std.sort.pdq(BatchRoot, batch_roots.items, {}, BatchRoot.lessThan);
            var run_start: usize = 0;
            while (run_start < batch_roots.items.len) {
                const module_index = batch_roots.items[run_start].module;
                var run_end = run_start;
                while (run_end < batch_roots.items.len and batch_roots.items[run_end].module == module_index) : (run_end += 1) {}
                requests.clearRetainingCapacity();
                root_ids.clearRetainingCapacity();
                plans.clearRetainingCapacity();
                for (batch_roots.items[run_start..run_end]) |batch_root| {
                    const ordinal = batch_root.ordinal;
                    try requests.append(allocator, self.published.by_module[module_index][self.roots[ordinal].request]);
                    try root_ids.append(allocator, self.rootId(ordinal));
                    try plans.append(allocator, self.rootPlan(ordinal));
                }
                try self.evaluateModuleRoots(module_index, requests.items, root_ids.items, plans.items);
                run_start = run_end;
            }
            for (producers) |ordinal| {
                if (ordinal < self.roots.len) continue;
                const index = ordinal - self.roots.len;
                if (try evalLiteralRoot(allocator, &self.owners, self.options, self.lowered, self.literalPlan(index), self.program)) self.literal_done[index] = true;
            }
        }

        /// Run one module's roots, then repeat each root that completed for
        /// every other artifact sharing its checked identity.
        fn evaluateModuleRoots(
            self: *Self,
            module_index: usize,
            requests: []const checked.RootRequest,
            root_ids: []const checked.ComptimeRootId,
            plans: []const LirProgram.ConstRootPlan,
        ) FinalizeError!void {
            const entry = self.modules[module_index];
            const state = &self.states[module_index];
            {
                const previous_report_sites = self.owners.report_sites;
                defer self.owners.report_sites = previous_report_sites;
                _ = try evalProgramRoots(self.allocator, entry.module, requests, root_ids, &state.completion, entry.problem_store, &self.owners, self.options, self.lowered, plans, self.program);
            }
            var alias: ?u32 = self.owners.nextAlias(module_index);
            while (alias) |index| : (alias = self.owners.nextAlias(index)) {
                const alias_entry = self.modules[index];
                const alias_state = &self.states[index];
                const alias_requests = self.published.by_module[index];
                // Each artifact owns its ConstStore and diagnostics, but debug
                // observations persist and replay once per checked identity.
                var alias_events = DebugEvents{ .allocator = self.allocator };
                defer alias_events.deinit();
                var evaluation_options = self.options;
                evaluation_options.debug_events = &alias_events;
                evaluation_options.publish_shared_slots = false;
                evaluation_options.retry = null;
                const previous_report_sites = self.owners.report_sites;
                self.owners.report_sites = false;
                defer self.owners.report_sites = previous_report_sites;
                for (root_ids, plans) |id, plan| {
                    // A root its own module left for its group to run again
                    // is repeated once it completes.
                    if (!state.completion.isDone(id)) continue;
                    const request_index = alias_state.completion.requestIndexForRoot(id);
                    _ = try evalProgramRoots(self.allocator, alias_entry.module, alias_requests[request_index..][0..1], alias_state.completion.request_root_ids[request_index..][0..1], &alias_state.completion, alias_entry.problem_store, &self.owners, evaluation_options, self.lowered, &.{plan}, self.program);
                }
            }
        }

        /// Evaluate a group of roots that read each other. Only hoisted
        /// roots can form one, since checking rejects every cycle among
        /// named values. Reading a member while the group evaluates is a
        /// read of a value that needs itself: evaluating the hoisted
        /// expression in place would recurse forever, so every member
        /// starts out failed with the stack overflow that recursion ends
        /// in. Each pass runs the members not yet completed; a member that
        /// failed only by reading one of those is run again once another
        /// completes, and when a pass completes none, the rest fail as
        /// they read.
        fn evaluateCycle(self: *Self, members: []const usize) FinalizeError!void {
            const allocator = self.allocator;
            if (@import("builtin").mode == .debug) {
                for (members) |ordinal| {
                    if (ordinal >= self.roots.len) continue;
                    const entry = self.modules[self.roots[ordinal].module];
                    if (entry.module.compile_time_roots.root(self.rootId(ordinal)).kind != .hoisted_constant)
                        finalizationInvariant("a cycle among compile-time roots included a root checking did not hoist");
                }
            }
            const keys = try allocator.alloc(CycleRetry.Key, members.len);
            defer allocator.free(keys);
            for (members, keys) |ordinal, *key| key.* = self.producerKey(ordinal);
            var retry = try CycleRetry.init(allocator, keys);
            defer retry.deinit();
            // The members not yet completed, as positions in `members`, and
            // the same members as ordinals.
            var pending = std.ArrayList(usize).empty;
            defer pending.deinit(allocator);
            var batch = std.ArrayList(usize).empty;
            defer batch.deinit(allocator);
            for (members, 0..) |ordinal, position| {
                try self.publishPendingFailure(ordinal);
                try pending.append(allocator, position);
                try batch.append(allocator, ordinal);
            }
            const saved = self.options;
            defer self.options = saved;
            while (pending.items.len != 0) {
                self.options.retry = &retry;
                try self.evaluateBatch(batch.items);
                var kept: usize = 0;
                for (pending.items) |position| {
                    if (self.done(members[position])) {
                        retry.complete(position);
                        continue;
                    }
                    pending.items[kept] = position;
                    batch.items[kept] = members[position];
                    kept += 1;
                }
                if (kept == pending.items.len) {
                    self.options = saved;
                    try self.evaluateBatch(batch.items);
                    return;
                }
                pending.shrinkRetainingCapacity(kept);
                batch.shrinkRetainingCapacity(kept);
            }
        }

        fn done(self: *const Self, ordinal: usize) bool {
            if (ordinal >= self.roots.len) return self.literal_done[ordinal - self.roots.len];
            return self.states[self.roots[ordinal].module].completion.isDone(self.rootId(ordinal));
        }

        fn producerKey(self: *const Self, ordinal: usize) StaticSlotEnvironment.ProducerOriginKey {
            if (ordinal < self.roots.len) {
                const owner = self.producers.roots[ordinal].owner;
                return .{ .module = self.owners.lowering_modules[@backingInt(owner)].bytes, .producer = .{ .checked = self.rootId(ordinal) } };
            }
            const index = ordinal - self.roots.len;
            return .{ .module = self.producers.literals[index].module.bytes, .producer = .{ .literal = @fromBackingInt(@intCast(index)) } };
        }

        fn publishPendingFailure(self: *Self, ordinal: usize) FinalizeError!void {
            const owner, const producer: lir.LIR.ComptimeProducer = if (ordinal < self.roots.len)
                .{ self.producers.roots[ordinal].owner, .{ .checked = self.rootId(ordinal) } }
            else blk: {
                const index = ordinal - self.roots.len;
                break :blk .{ self.producers.literals[index].site.owner, .{ .literal = @fromBackingInt(@intCast(index)) } };
            };
            const failure: SlotFailure = .{ .message = @import("crash_boundary.zig").STACK_OVERFLOW_MESSAGE, .kind = .crash };
            if (ProgramPtr == *DevProgram) {
                try self.program.publishFailure(self.lowered, owner, producer, failure);
            } else {
                try self.program.slotEnvironment().publishFailure(self.lowered, owner, producer, failure, .{ .resolve = InterpreterProgram.resolveFunction });
                self.program.refreshCallableMetadata();
            }
        }

        /// Report what only every producer having run decides: each literal
        /// root failure no checked root embeds, and the exhaustiveness
        /// problems evaluation left pending.
        fn finish(self: *Self) FinalizeError!void {
            for (self.literal_failures.records, self.literal_failures.embedded, self.literal_programs, 0..) |maybe_record, embedded, program, index| {
                const entry = maybe_record orelse continue;
                if (embedded) continue;
                switch (entry) {
                    .own => |own| {
                        const lowered = program orelse finalizationInvariant("a literal root failed without running");
                        try reportLiteralRootFailure(&self.owners, lowered, lowered.lir_result.literal_roots.items[self.literalPlanIn(lowered, index)], own.borrow(self.literal_failures.messages.items));
                    },
                    .literal, .checked => {},
                }
            }
            for (self.modules) |entry| {
                if (entry.problem_store) |store| try finishPendingExhaustiveness(entry.module, store);
                try entry.module.const_store.verifyComplete();
            }
        }

        fn literalPlanIn(_: *const Self, lowered: *const lir.CheckedPipeline.LoweredProgram, index: usize) usize {
            for (lowered.lir_result.literal_roots.items, 0..) |plan, position| {
                if (@backingInt(plan.id) == index) return position;
            }
            finalizationInvariant("a literal root's program does not lower it");
        }
    };
}

/// Producers grouped into strongly connected groups of the dependency graph,
/// with each group's level.
const ProducerGroups = struct {
    const Group = struct {
        start: u32,
        len: u32,
        level: u32,
        /// The group reads itself: several members, or one reading itself.
        cyclic: bool,
    };

    /// The groups, by level; within a level, each after every group before it
    /// in the graph walk.
    groups: std.ArrayList(Group) = .empty,
    member_list: std.ArrayList(usize) = .empty,
    /// Where each level's groups start in `groups`, then their count.
    level_starts: []u32 = &.{},
    level_count: usize = 0,

    fn atLevel(self: *const ProducerGroups, level: usize) []const Group {
        return self.groups.items[self.level_starts[level]..self.level_starts[level + 1]];
    }

    fn membersOf(self: *const ProducerGroups, group: Group) []const usize {
        return self.member_list.items[group.start..][0..group.len];
    }

    fn deinit(self: *ProducerGroups, allocator: Allocator) void {
        self.groups.deinit(allocator);
        self.member_list.deinit(allocator);
        allocator.free(self.level_starts);
    }

    /// Order the groups the graph walk emitted by level.
    fn orderByLevel(self: *ProducerGroups, allocator: Allocator) Allocator.Error!void {
        const starts = try allocator.alloc(u32, self.level_count + 1);
        self.level_starts = starts;
        @memset(starts, 0);
        for (self.groups.items) |group| starts[group.level + 1] += 1;
        for (1..starts.len) |level| starts[level] += starts[level - 1];
        const next = try allocator.dupe(u32, starts[0..self.level_count]);
        defer allocator.free(next);
        const walked = try allocator.dupe(Group, self.groups.items);
        defer allocator.free(walked);
        for (walked) |group| {
            self.groups.items[next[group.level]] = group;
            next[group.level] += 1;
        }
    }

    /// Tarjan's algorithm over canonical producers, whose walk emits each
    /// group after every group it reads.
    fn build(allocator: Allocator, scheduler: anytype, deps_of: []const []const u32) Allocator.Error!ProducerGroups {
        const count = deps_of.len;
        var result = ProducerGroups{};
        errdefer result.deinit(allocator);
        // Visit indices are issued from one, so zero marks an unvisited node.
        const unvisited: u32 = 0;
        const index = try allocator.alloc(u32, count);
        defer allocator.free(index);
        @memset(index, unvisited);
        const low = try allocator.alloc(u32, count);
        defer allocator.free(low);
        // A group reads only its own members and earlier groups, so every
        // read finds a group already assigned.
        var group_of = try collections.WriteFirstSlice(u32).init(allocator, count);
        defer group_of.deinit(allocator);
        const on_stack = try allocator.alloc(bool, count);
        defer allocator.free(on_stack);
        @memset(on_stack, false);
        var stack = std.ArrayList(usize).empty;
        defer stack.deinit(allocator);
        const Frame = struct { node: usize, next: usize };
        var frames = std.ArrayList(Frame).empty;
        defer frames.deinit(allocator);
        var next_index: u32 = 1;
        for (0..count) |start| {
            if (scheduler.canonical(start) != start) continue;
            if (index[start] != unvisited) continue;
            index[start] = next_index;
            low[start] = next_index;
            next_index += 1;
            try stack.append(allocator, start);
            on_stack[start] = true;
            try frames.append(allocator, .{ .node = start, .next = 0 });
            while (frames.items.len != 0) {
                const frame = &frames.items[frames.items.len - 1];
                const node = frame.node;
                const deps = deps_of[node];
                if (frame.next < deps.len) {
                    const dep = scheduler.canonical(deps[frame.next]);
                    frame.next += 1;
                    if (index[dep] == unvisited) {
                        index[dep] = next_index;
                        low[dep] = next_index;
                        next_index += 1;
                        try stack.append(allocator, dep);
                        on_stack[dep] = true;
                        try frames.append(allocator, .{ .node = dep, .next = 0 });
                    } else if (on_stack[dep]) {
                        low[node] = @min(low[node], index[dep]);
                    }
                    continue;
                }
                _ = frames.pop();
                if (frames.items.len != 0) {
                    const parent = frames.items[frames.items.len - 1].node;
                    low[parent] = @min(low[parent], low[node]);
                }
                if (low[node] != index[node]) continue;
                const group_id: u32 = @intCast(result.groups.items.len);
                const member_start: u32 = @intCast(result.member_list.items.len);
                var level: u32 = 0;
                var reads_itself = false;
                while (true) {
                    const member = stack.pop().?;
                    on_stack[member] = false;
                    group_of.set(member, group_id);
                    try result.member_list.append(allocator, member);
                    if (member == node) break;
                }
                const members = result.member_list.items[member_start..];
                // Members in ascending order keep each batch in request order.
                std.sort.pdq(usize, members, {}, std.sort.asc(usize));
                for (members) |member| {
                    for (deps_of[member]) |raw_dep| {
                        const dep = scheduler.canonical(raw_dep);
                        const dep_group = group_of.get(dep);
                        if (dep_group == group_id) {
                            reads_itself = true;
                        } else {
                            level = @max(level, result.groups.items[dep_group].level + 1);
                        }
                    }
                }
                try result.groups.append(allocator, .{
                    .start = member_start,
                    .len = @intCast(members.len),
                    .level = level,
                    .cyclic = reads_itself,
                });
                result.level_count = @max(result.level_count, level + 1);
            }
        }
        try result.orderByLevel(allocator);
        return result;
    }
};

/// Thread-safe timing totals accumulated across compile-time root batches.
pub const Timing = struct {
    std_io: std.Io,
    lowering: lir.CheckedPipeline.Timing,
    total_ns: TimingCounter = .{},
    static_data_ns: TimingCounter = .{},
    code_generation_ns: TimingCounter = .{},
    execution_ns: TimingCounter = .{},
    store_results_ns: TimingCounter = .{},
    /// Composing a module object's pieces into an object to load, and
    /// loading a module object into this process (`BoxyLinkedImages`).
    unit_compose_ns: TimingCounter = .{},
    unit_load_ns: TimingCounter = .{},
    specialization_passes: TimingCounter = .{},
    respecialization_passes: TimingCounter = .{},
    /// Compile-time roots a Solved program declared, and how many of them it
    /// published for evaluation, plus every root the `.boxy` evaluator
    /// evaluated, which it both declares and evaluates.
    roots_declared: TimingCounter = .{},
    roots_evaluated: TimingCounter = .{},
    /// Roots the checked-value writer completed, which no evaluator ran
    /// (design.md "Value-Form Roots").
    roots_completed_directly: TimingCounter = .{},
    native_emission_mutex: std.atomic.Mutex = .unlocked,
    native_emission: NativeProcCompiler.Metrics = .{},
    /// Detailed step durations and work counts (`Step`, `Count`), recorded
    /// only when the lowering timing is detailed (`detail`).
    steps_ns: [step_count]TimingCounter = @splat(.{}),
    counts: [count_count]TimingCounter = @splat(.{}),
    roots_by_kind: [root_kind_count]TimingCounter = @splat(.{}),

    /// A step of compile-time evaluation that detailed timing itemizes.
    pub const Step = enum {
        /// Writing the value-form roots from their checked expressions.
        value_form_roots,
        /// Within `value_form_roots`: creating the schema program.
        value_form_schema,
        /// Within `value_form_roots`: each root's plan, layout and stored
        /// type from its result type, summed.
        value_form_root_schemas,
        /// `checked_root_graph.build` over the pending roots.
        root_graph,
        /// Whether each pending root's value holds a function.
        root_classification,
        /// The evaluating thread waiting for a program or object build.
        scheduler_wait,
        /// Registering the imports' objects a program links against.
        image_registration,
        /// A program's whole build on a worker, summed over programs.
        program_build,
        /// The lowering, LIR passes, and ARC of a program, summed.
        program_lowering,
        /// Generating a program's procedures' native code, summed.
        procedure_codegen,
        /// Generating the programs' per-root native entry wrappers, summed.
        entry_wrappers,
        /// Selecting and loading the import images a program's code reaches.
        image_selection,
        /// Linking a program's code into executable memory with its imports.
        host_splice,
        /// Placing a program's static data and resolving its relocations.
        static_placement,
        /// Running the built programs on the evaluating thread, summed.
        program_run,
        /// Preparing each batch's root jobs before running them.
        root_job_setup,
        /// The object cache keys of every module unit, summed over lanes.
        unit_keys,
        /// Waiting for every module unit to finish after evaluation.
        units_wait,
        /// Committing each evaluated module's results.
        module_commit,
        /// Writing the checked modules to the cache after evaluation.
        cache_writes,
    };

    /// A deterministic work count of compile-time evaluation.
    pub const Count = enum {
        /// Programs evaluating ordinary roots.
        programs,
        /// Programs evaluating roots whose values hold functions.
        function_programs,
        /// Dependency levels run, each one batch of roots.
        batches,
        /// Passes rerunning roots that read a value not yet complete.
        retry_passes,
        /// Module units restored from the object cache.
        units_restored,
        /// Module units lowered and compiled.
        units_built,
        /// Import images a program's code reached.
        images_selected,
        /// Import images loaded into this process.
        images_loaded,
        /// Threads spawned to report slow roots.
        progress_threads,
    };

    /// The number of `Step` members.
    pub const step_count = @typeInfo(Step).@"enum".field_names.len;
    /// The number of `Count` members.
    pub const count_count = @typeInfo(Count).@"enum".field_names.len;
    /// The number of compile-time root kinds.
    pub const root_kind_count = @typeInfo(checked.CompileTimeRootKind).@"enum".field_names.len;

    /// Whether detailed steps and counts are recorded.
    pub fn detail(self: *const Timing) bool {
        return self.lowering.detailed;
    }

    /// `timing` when it records detailed steps.
    pub fn detailOf(timing: ?*Timing) ?*Timing {
        const active = timing orelse return null;
        return if (active.detail()) active else null;
    }

    /// The start of a detailed step: a clock reading, or zero when
    /// `timing` records no detail.
    pub fn startStep(timing: ?*Timing) i64 {
        const active = detailOf(timing) orelse return 0;
        return nowNs(active.std_io);
    }

    /// Add the time since `started_ns` to `step` when `timing` records
    /// detail.
    pub fn finishStep(timing: ?*Timing, started_ns: i64, step: Step) void {
        const active = detailOf(timing) orelse return;
        active.steps_ns[@backingInt(step)].add(@intCast(@max(0, nowNs(active.std_io) - started_ns)));
    }

    /// Add `amount` to `count` when `timing` records detail.
    pub fn addCount(timing: ?*Timing, count: Count, amount: u64) void {
        const active = detailOf(timing) orelse return;
        active.counts[@backingInt(count)].add(amount);
    }

    pub fn init(std_io: std.Io) Timing {
        return .{
            .std_io = std_io,
            .lowering = lir.CheckedPipeline.Timing.init(std_io),
        };
    }

    pub fn snapshot(self: *const Timing) TimingSnapshot {
        const mutable = @constCast(self);
        while (!mutable.native_emission_mutex.tryLock()) std.atomic.spinLoopHint();
        defer mutable.native_emission_mutex.unlock();
        return .{
            .total_ns = self.total_ns.load(),
            .lowering = self.lowering.snapshot(),
            .static_data_ns = self.static_data_ns.load(),
            .code_generation_ns = self.code_generation_ns.load(),
            .execution_ns = self.execution_ns.load(),
            .store_results_ns = self.store_results_ns.load(),
            .unit_compose_ns = self.unit_compose_ns.load(),
            .unit_load_ns = self.unit_load_ns.load(),
            .specialization_passes = self.specialization_passes.load(),
            .respecialization_passes = self.respecialization_passes.load(),
            .roots_declared = self.roots_declared.load(),
            .roots_evaluated = self.roots_evaluated.load(),
            .roots_completed_directly = self.roots_completed_directly.load(),
            .native_emission = self.native_emission,
            .steps_ns = loadAll(step_count, &self.steps_ns),
            .counts = loadAll(count_count, &self.counts),
            .roots_by_kind = loadAll(root_kind_count, &self.roots_by_kind),
        };
    }

    fn loadAll(comptime n: usize, counters: *const [n]TimingCounter) [n]u64 {
        var values: [n]u64 = undefined;
        for (counters, &values) |*counter, *value| value.* = counter.load();
        return values;
    }

    fn addNativeEmission(self: *Timing, metrics: NativeProcCompiler.Metrics) void {
        while (!self.native_emission_mutex.tryLock()) std.atomic.spinLoopHint();
        defer self.native_emission_mutex.unlock();
        self.native_emission.add(metrics);
    }

    pub fn addSnapshot(self: *Timing, snapshot_value: TimingSnapshot) void {
        self.addNativeEmission(snapshot_value.native_emission);
        self.lowering.addSnapshot(snapshot_value.lowering);
        self.total_ns.add(snapshot_value.total_ns);
        self.static_data_ns.add(snapshot_value.static_data_ns);
        self.code_generation_ns.add(snapshot_value.code_generation_ns);
        self.execution_ns.add(snapshot_value.execution_ns);
        self.store_results_ns.add(snapshot_value.store_results_ns);
        self.unit_compose_ns.add(snapshot_value.unit_compose_ns);
        self.unit_load_ns.add(snapshot_value.unit_load_ns);
        self.specialization_passes.add(snapshot_value.specialization_passes);
        self.respecialization_passes.add(snapshot_value.respecialization_passes);
        self.roots_declared.add(snapshot_value.roots_declared);
        self.roots_evaluated.add(snapshot_value.roots_evaluated);
        self.roots_completed_directly.add(snapshot_value.roots_completed_directly);
        for (&self.steps_ns, snapshot_value.steps_ns) |*counter, value| counter.add(value);
        for (&self.counts, snapshot_value.counts) |*counter, value| counter.add(value);
        for (&self.roots_by_kind, snapshot_value.roots_by_kind) |*counter, value| counter.add(value);
    }

    fn start(self: *Timing) i64 {
        return nowNs(self.std_io);
    }

    fn recordRoots(self: *Timing, demand: lir.CheckedPipeline.ComptimeDemand) void {
        self.roots_declared.add(demand.declared_root_count);
        self.roots_evaluated.add(demand.root_reads.len);
    }

    /// The `.boxy` evaluator evaluates every root it is handed.
    fn recordBoxyRoots(self: *Timing, count: usize) void {
        self.roots_declared.add(count);
        self.roots_evaluated.add(count);
    }

    fn finishExecution(self: *Timing, started_ns: i64) void {
        const elapsed: u64 = @intCast(@max(0, nowNs(self.std_io) - started_ns));
        self.execution_ns.add(elapsed);
    }

    /// Add the time since `started_ns` to `counter`, one of the module
    /// object loading steps.
    fn finishUnitStep(self: *Timing, started_ns: i64, counter: *TimingCounter) void {
        counter.add(@intCast(@max(0, nowNs(self.std_io) - started_ns)));
    }

    fn finish(self: *Timing, started_ns: i64, phase: TimingPhase) void {
        const elapsed_ns: u64 = @intCast(@max(0, nowNs(self.std_io) - started_ns));
        switch (phase) {
            .total => self.total_ns.add(elapsed_ns),
            .static_data => self.static_data_ns.add(elapsed_ns),
            .code_generation => self.code_generation_ns.add(elapsed_ns),
            .execution => self.execution_ns.add(elapsed_ns),
            .store_results => self.store_results_ns.add(elapsed_ns),
        }
    }
};

const TimingCounter = base.ConcurrentU64;

/// Immutable compile-time finalization timings for progress reporting.
pub const TimingSnapshot = struct {
    total_ns: u64 = 0,
    /// Preserve phase and worker identities when runtime reuses this program.
    lowering: lir.CheckedPipeline.TimingSnapshot = .{},
    static_data_ns: u64 = 0,
    code_generation_ns: u64 = 0,
    execution_ns: u64 = 0,
    store_results_ns: u64 = 0,
    unit_compose_ns: u64 = 0,
    unit_load_ns: u64 = 0,
    specialization_passes: u64 = 0,
    respecialization_passes: u64 = 0,
    roots_declared: u64 = 0,
    roots_evaluated: u64 = 0,
    roots_completed_directly: u64 = 0,
    native_emission: NativeProcCompiler.Metrics = .{},
    steps_ns: [Timing.step_count]u64 = @splat(0),
    counts: [Timing.count_count]u64 = @splat(0),
    roots_by_kind: [Timing.root_kind_count]u64 = @splat(0),

    /// The recorded duration of `which`.
    pub fn step(self: TimingSnapshot, which: Timing.Step) u64 {
        return self.steps_ns[@backingInt(which)];
    }

    /// The recorded value of `which`.
    pub fn count(self: TimingSnapshot, which: Timing.Count) u64 {
        return self.counts[@backingInt(which)];
    }
};

test "shared lowering timing preserves full snapshots through aggregation" {
    var lowering: lir.CheckedPipeline.TimingSnapshot = .{};
    inline for (@typeInfo(lir.CheckedPipeline.TimingSnapshot).@"struct".field_names, 0..) |field_name, i| {
        if (@FieldType(lir.CheckedPipeline.TimingSnapshot, field_name) == u64) @field(lowering, field_name) = i + 1;
    }
    lowering.monotype_parallel.specialization_tasks_submitted = 11;
    lowering.monotype_parallel.peak_worker_lanes_used = 4;
    lowering.solved_lir_parallel.tasks_committed = 13;
    lowering.lir_pass_parallel.tasks_committed = 17;
    lowering.arc_parallel.planning_tasks_committed = 19;
    lowering.arc_parallel.uniqueness.component_runs = 23;
    lowering.monotype_diagnostics.specialization.template_requests = 23;
    const input: TimingSnapshot = .{
        .total_ns = 101,
        .lowering = lowering,
        .static_data_ns = 103,
        .code_generation_ns = 107,
        .execution_ns = 109,
        .store_results_ns = 113,
        .unit_compose_ns = 117,
        .unit_load_ns = 119,
        .native_emission = .{ .tasks_submitted = 3, .procedures_emitted = 5, .procedures_reused = 7, .peak_inflight_fragments = 2 },
    };
    var first = Timing.init(std.testing.io);
    first.addSnapshot(input);
    var second = Timing.init(std.testing.io);
    second.addSnapshot(first.snapshot());
    try std.testing.expectEqualDeep(input, second.snapshot());

    second.addSnapshot(input);
    var expected_lowering = lir.CheckedPipeline.Timing.init(std.testing.io);
    expected_lowering.addSnapshot(lowering);
    expected_lowering.addSnapshot(lowering);
    const result = second.snapshot();
    try std.testing.expectEqualDeep(expected_lowering.snapshot(), result.lowering);
    try std.testing.expectEqual(@as(u64, 202), result.total_ns);
    try std.testing.expectEqual(@as(u64, 6), result.native_emission.tasks_submitted);
    try std.testing.expectEqual(@as(u64, 10), result.native_emission.procedures_emitted);
    try std.testing.expectEqual(@as(u64, 14), result.native_emission.procedures_reused);
    try std.testing.expectEqual(@as(u64, 2), result.native_emission.peak_inflight_fragments);
    try std.testing.expectEqualDeep(TimingSnapshot{}, Timing.init(std.testing.io).snapshot());
}

const TimingPhase = enum {
    total,
    static_data,
    code_generation,
    execution,
    store_results,
};

/// Return the checking finalizer that evaluates compile-time roots under the
/// caller's CTFE options, which name the evaluation strategy.
pub fn finalizerWithOptions(options: *const Options) checked.CompileTimeFinalizer {
    return .{
        .context = @ptrCast(@constCast(options)),
        .finalize = finalize,
    };
}

fn finalize(
    context: ?*anyopaque,
    allocator: Allocator,
    module: *checked.CheckedModuleArtifact,
    imports: []const checked.PublishImportArtifact,
    available_modules: []const checked.ImportedModuleView,
    relation_modules: []const checked.ImportedModuleView,
    problem_store: ?*check.problem.Store,
) FinalizeError!void {
    const raw_options = context orelse finalizationInvariant("the checking finalizer was installed without its options");
    const options = @as(*const Options, @ptrCast(@alignCast(raw_options))).*;
    const request_count = module.root_requests.compile_time_schedule.items().len;
    const total_started_ns = if (request_count != 0) if (options.timing) |timing| timing.start() else 0 else 0;
    if (request_count != 0) {
        const lowering_imports = try finalizationImports(allocator, &checked.importedView(module), imports, available_modules);
        defer allocator.free(lowering_imports);

        if (options.strategy == .boxy) {
            try finalizeBoxyModule(allocator, module, lowering_imports, relation_modules, problem_store, options);
            if (options.timing) |timing| timing.finish(total_started_ns, .total);
            return;
        }

        try finalizeSolvedModule(allocator, module, lowering_imports, relation_modules, problem_store, options);
        // The baked Builtin is never reopened by a consumer. Its producer
        // must finish the Boxy capture graphs as well as the LSS payloads.
        if (options.complete_baked_module and module.hasUnevaluatedRequests(.boxy)) {
            var boxy_options = options;
            boxy_options.strategy = .boxy;
            boxy_options.complete_baked_module = false;
            try finalizeBoxyModule(allocator, module, lowering_imports, relation_modules, problem_store, boxy_options);
        }
    }

    if (problem_store) |store| {
        try finishPendingExhaustiveness(module, store);
    }

    try module.const_store.verifyComplete();
    if (request_count != 0) {
        if (options.timing) |timing| timing.finish(total_started_ns, .total);
    }
}

/// Complete one module's roots under `.lss` as a program of that module
/// alone (design.md "Compile-Time Evaluation Under `.lss`").
/// The module's imports are already complete.
fn finalizeSolvedModule(
    allocator: Allocator,
    module: *checked.CheckedModuleArtifact,
    imports: []const checked.ImportedModuleView,
    relations: []const checked.ImportedModuleView,
    problem_store: ?*check.problem.Store,
    options: Options,
) FinalizeError!void {
    var session = try finalizeProgram(allocator, &.{.{ .module = module, .problem_store = problem_store }}, .{
        .root = checked.loweringViewWithRelations(module, relations),
        .imports = imports,
    }, .{ .requests = &.{} }, .{ .requests = &.{} }, null, options);
    defer session.deinit();
}

fn finalizeBoxyModule(
    allocator: Allocator,
    module: *checked.CheckedModuleArtifact,
    imports: []const checked.ImportedModuleView,
    relations: []const checked.ImportedModuleView,
    problem_store: ?*check.problem.Store,
    options: Options,
) FinalizeError!void {
    var session = try finalizeProgramBoxy(allocator, &.{.{ .module = module, .problem_store = problem_store }}, .{
        .root = checked.loweringViewWithRelations(module, relations),
        .imports = imports,
    }, .{ .requests = &.{} }, .{ .requests = &.{} }, null, options);
    defer session.deinit();
}

const RootStatus = enum {
    pending,
    done,
};

const RootCompletionState = struct {
    allocator: Allocator,
    module: *checked.CheckedModuleArtifact,
    statuses: []RootStatus,
    request_root_ids: []checked.ComptimeRootId,
    /// Position in `request_root_ids` per compile-time root id, or
    /// absent when this module requests no evaluation of that root.
    request_index_by_root: RequestPositionColumn,

    /// The completion state of `requests`, a subset of `module`'s
    /// compile-time requests.
    fn init(
        allocator: Allocator,
        module: *checked.CheckedModuleArtifact,
        requests: []const checked.RootRequest,
    ) Allocator.Error!RootCompletionState {
        var state = try initEmpty(allocator, module, requests.len);
        for (requests, 0..) |request, i| state.recordRequest(i, request);
        return state;
    }

    /// The completion state of all of `module`'s compile-time requests.
    fn initScheduled(
        allocator: Allocator,
        module: *checked.CheckedModuleArtifact,
    ) Allocator.Error!RootCompletionState {
        const requests = module.root_requests.compileTimeRequests();
        var state = try initEmpty(allocator, module, requests.len());
        for (0..requests.len()) |i| state.recordRequest(i, requests.at(i));
        return state;
    }

    fn initEmpty(
        allocator: Allocator,
        module: *checked.CheckedModuleArtifact,
        request_count: usize,
    ) Allocator.Error!RootCompletionState {
        const statuses = try allocator.alloc(RootStatus, module.compile_time_roots.roots.items().len);
        errdefer allocator.free(statuses);
        @memset(statuses, .pending);

        const request_root_ids = try allocator.alloc(checked.ComptimeRootId, request_count);
        errdefer allocator.free(request_root_ids);
        const request_index_by_root = try RequestPositionColumn.initFilled(allocator, module.compile_time_roots.roots.items().len);

        return .{
            .allocator = allocator,
            .module = module,
            .statuses = statuses,
            .request_root_ids = request_root_ids,
            .request_index_by_root = request_index_by_root,
        };
    }

    /// Record `request` as the `index`th request.
    fn recordRequest(self: *RootCompletionState, index: usize, request: checked.RootRequest) void {
        const root_id = compileTimeRootForRequest(self.module, request);
        const raw = @backingInt(root_id);
        if (self.request_index_by_root.get(raw) != null) {
            finalizationInvariant("compile-time root was requested more than once");
        }
        self.request_root_ids[index] = root_id;
        self.request_index_by_root.set(raw, @fromBackingInt(@as(u32, @intCast(index))));
    }

    /// Position of a compile-time root in this module's request stream. The
    /// producer records the owner and root id on each lowered root plan, so
    /// finalization asks the owner for the position instead of assuming the
    /// plan appears at the same offset the request did.
    fn requestIndexForRoot(self: *const RootCompletionState, root_id: checked.ComptimeRootId) usize {
        const raw = @backingInt(root_id);
        if (raw >= self.request_index_by_root.len()) {
            finalizationInvariant("compile-time root id is outside its declared owner's root table");
        }
        const index = self.request_index_by_root.get(raw) orelse
            finalizationInvariant("lowered compile-time root was not requested by its declared owner");
        return @backingInt(index);
    }

    fn deinit(self: *RootCompletionState) void {
        const allocator = self.allocator;
        self.request_index_by_root.deinit(allocator);
        allocator.free(self.request_root_ids);
        allocator.free(self.statuses);
        self.* = undefined;
    }

    fn isDone(self: *const RootCompletionState, root_id: checked.ComptimeRootId) bool {
        return self.statuses[@backingInt(root_id)] == .done;
    }

    fn markDone(self: *RootCompletionState, root_id: checked.ComptimeRootId) void {
        self.statuses[@backingInt(root_id)] = .done;
    }
};

/// A writer storing the values `lowered`'s roots evaluate to into `module`,
/// reading the function values among them through `resolver`, the running
/// evaluator's own.
fn rootWriter(
    allocator: Allocator,
    module: *checked.CheckedModuleArtifact,
    lowered: *lir.CheckedPipeline.LoweredProgram,
    resolver: ConstStoreWriter.ErasedCallableResolver,
) ConstStoreWriter.Writer {
    var writer = ConstStoreWriter.Writer.init(allocator, module, &lowered.lir_result);
    writer.setErasedCallableResolver(resolver);
    if (lowered.boxy_functions) |retained| {
        writer.setBoxyFunctions(.{ .retained = retained, .result = &lowered.lir_result, .store_module = module.key.digest() });
    }
    return writer;
}

fn evalInterpreterProgramRoots(
    allocator: Allocator,
    module: *checked.CheckedModuleArtifact,
    requests: []const checked.RootRequest,
    root_ids: []const checked.ComptimeRootId,
    state: *RootCompletionState,
    problem_store: ?*check.problem.Store,
    owners: *const ModuleOwners,
    options: Options,
    lowered: *lir.CheckedPipeline.LoweredProgram,
    const_roots: []const LirProgram.ConstRootPlan,
    shared_program: *InterpreterProgram,
) FinalizeError!bool {
    const program = try shared_program.fork(lowered);
    defer program.deinit();
    const interpreter = &program.interpreter;
    const host = &program.host;
    program.timing_io = if (options.timing) |timing| timing.std_io else null;
    var writer = rootWriter(allocator, module, lowered, .{ .context = program, .resolve = InterpreterProgram.resolveStoredCallable });
    defer writer.deinit();

    const execution_started_ns = if (options.timing) |timing| timing.start() else 0;
    var had_problem = false;
    if (const_roots.len != requests.len) {
        finalizationInvariant("LIR lowering returned a different number of compile-time roots than requested");
    }
    for (const_roots, 0..) |root, i| {
        if (!std.meta.eql(root.request, requests[i])) {
            finalizationInvariant("LIR lowering changed compile-time root request order");
        }
        const root_id = root_ids[i];
        const compile_time_root = module.compile_time_roots.root(root_id);
        host.clearDebugMessages();
        var succeeded = false;
        var failed_message: ?[]const u8 = null;
        const payload: checked.CompileTimeRootPayload = blk: {
            if (root.request.kind == .compile_time_constant and problem_store == null) {
                const eval_result = interpreter.eval(.{
                    .proc_id = root.proc,
                    .ret_layout = root.ret_layout,
                }) catch |err| failure: {
                    break :failure switch (err) {
                        error.OutOfMemory => return error.OutOfMemory,
                        error.RuntimeError, error.DivisionByZero => {
                            const message = interpreter.getRuntimeErrorMessage() orelse "compile-time evaluation failed";
                            failed_message = message;
                            break :blk try unreportedFailedRootPayload(module, compile_time_root, message, .crash);
                        },
                        error.Crash => {
                            const message = interpreter.getCrashMessage();
                            const meaning = interpreterFailedAt(&lowered.lir_result, interpreter, program.slotEnvironment()).meaning;
                            if (options.retry) |retry| if (try retry.holds(meaning)) continue;
                            failed_message = message;
                            break :blk try unreportedFailedRootPayload(module, compile_time_root, message, RootFailure.of(meaning));
                        },
                        error.UnsupportedHostedFunction => finalizationInvariant("compile-time constant reached an unsupported hosted function"),
                        error.InvalidHostedFunctionSignature => finalizationInvariant("compile-time constant reached an invalid hosted function signature"),
                        error.ExpectErr => unreachable, // expect_err statements occur only in top-level expect test roots, not compile-time constant roots
                    };
                };
                defer interpreter.dropValue(eval_result.value, root.ret_layout);
                const stored = try storeRootValue(&writer, root, compile_time_root, eval_result.value);
                if (options.publish_shared_slots) try program.publishRoot(lowered, root.owner, .{ .checked = root_id }, root.shape(), eval_result.value, storedAtRootLayout(module, root, &lowered.lir_result, stored));
                succeeded = true;
                break :blk stored;
            }

            const eval_result = try evalCompileTimeRoot(interpreter, problem_store, owners, root.owner, module, compile_time_root, &lowered.lir_result, program.slotEnvironment(), root.proc, root.ret_layout, options.retry);
            switch (eval_result) {
                .retry => continue,
                .value => |value| {
                    defer interpreter.dropValue(value.value, root.ret_layout);
                    const stored = try storeRootValue(&writer, root, compile_time_root, value.value);
                    if (options.publish_shared_slots) try program.publishRoot(lowered, root.owner, .{ .checked = root_id }, root.shape(), value.value, storedAtRootLayout(module, root, &lowered.lir_result, stored));
                    succeeded = true;
                    break :blk stored;
                },
                .failed => |failed| {
                    failed_message = failed.message;
                    break :blk failed.payload;
                },
            }
        };

        if (!succeeded and options.publish_shared_slots) {
            const message = failed_message orelse finalizationInvariant("failed interpreter root omitted its explicit failure message");
            const failed_at = interpreterFailedAt(&lowered.lir_result, interpreter, program.slotEnvironment());
            try program.slotEnvironment().publishFailureOrigin(root.owner, .{ .checked = root_id }, .{ .loc = failed_at.loc, .region = failed_at.region }, &lowered.lir_result);
            try program.slotEnvironment().publishFailure(lowered, root.owner, .{ .checked = root_id }, .{ .message = message, .kind = RootFailure.ofPayload(module, payload) }, .{ .resolve = InterpreterProgram.resolveFunction });
            program.refreshCallableMetadata();
        }

        if (try reportCompileTimeExpectFailures(
            problem_store,
            module,
            compile_time_root,
            &lowered.lir_result.store,
            interpreter.getExpectFailures(),
        )) had_problem = true;
        try reportInterpreterDebugMessages(
            allocator,
            options,
            module.key.digest(),
            compile_time_root,
            host.debugMessages(),
        );

        try completeRoot(module, &writer, state, root, root_id, compile_time_root, payload);
    }
    if (options.timing) |timing| timing.finishExecution(execution_started_ns);

    return had_problem;
}

/// The failed literal roots of one lowered program, by id.
///
/// A literal root belongs to no checked module, so nothing retains its
/// failure between compilations except the checked results that embed it. A
/// checked root that fails by reading a failed literal root reports that
/// failure in its own module, which keeps that module from being cached
/// clean; a literal root no checked root embeds reports in its literal's
/// module once finalization is done.
const LiteralRootFailures = struct {
    records: []?Record,
    embedded: []bool,
    messages: std.ArrayList(u8) = .empty,

    const Record = union(enum) {
        own: OwnedFailure,
        literal: lir.LIR.LiteralRootId,
        checked,
    };

    /// Offsets survive message-buffer growth; no evaluator-owned slice escapes.
    const OwnedFailure = struct {
        kind: ?lir.LIR.LiteralRejectionKind,
        message_start: usize,
        message_len: usize,
        meaning: ?lir.LIR.FailureMeaning,
        region: ?base.Region,
        loc: ?base.SourceLoc,

        fn borrow(self: OwnedFailure, messages: []const u8) LiteralRootFailure {
            return .{
                .message = messages[self.message_start..][0..self.message_len],
                .meaning = self.meaning,
                .region = self.region,
                .loc = self.loc,
            };
        }
    };

    /// What the failure consists of.
    const Cause = union(enum) {
        rejection: lir.LIR.LiteralRejectionKind,
        crash,
        /// The conversion read another literal root's failed value.
        literal: lir.LIR.LiteralRootId,
        /// The conversion read a checked root's failed value, which that
        /// root reports.
        checked,
    };

    fn init(allocator: Allocator, count: usize) Allocator.Error!LiteralRootFailures {
        const records = try allocator.alloc(?Record, count);
        errdefer allocator.free(records);
        @memset(records, null);
        const embedded = try allocator.alloc(bool, count);
        @memset(embedded, false);
        return .{ .records = records, .embedded = embedded };
    }

    fn deinit(self: *LiteralRootFailures, allocator: Allocator) void {
        self.messages.deinit(allocator);
        allocator.free(self.records);
        allocator.free(self.embedded);
    }

    fn record(self: *LiteralRootFailures, allocator: Allocator, id: lir.LIR.LiteralRootId, cause: Cause, failure: LiteralRootFailure) Allocator.Error!void {
        const destination = &self.records[@backingInt(id)];
        std.debug.assert(destination.* == null);
        destination.* = switch (cause) {
            .literal => |read| .{ .literal = read },
            .checked => .checked,
            .rejection, .crash => blk: {
                const start = self.messages.items.len;
                try self.messages.appendSlice(allocator, failure.message);
                break :blk .{ .own = .{
                    .kind = if (cause == .rejection) cause.rejection else null,
                    .message_start = start,
                    .message_len = failure.message.len,
                    .meaning = failure.meaning,
                    .region = failure.region,
                    .loc = failure.loc,
                } };
            },
        };
    }

    /// The literal root whose own failure `id`'s failure is, or null when
    /// it is a checked root's.
    fn source(self: *const LiteralRootFailures, id: lir.LIR.LiteralRootId) ?lir.LIR.LiteralRootId {
        var current = id;
        while (true) {
            const entry = self.records[@backingInt(current)] orelse
                finalizationInvariant("a failed literal root value was read before its root failed");
            switch (entry) {
                .own => return current,
                .literal => |read| current = read,
                .checked => return null,
            }
        }
    }
};

test "literal root failures own messages across evaluator teardown and buffer growth" {
    try std.testing.checkAllAllocationFailures(std.testing.allocator, testLiteralRootFailureOwnership, .{});
}

test "literal root failures leave no record when retaining a message runs out of memory" {
    const allocator = std.testing.allocator;
    var failures = try LiteralRootFailures.init(allocator, 1);
    defer failures.deinit(allocator);
    var failing = std.testing.FailingAllocator.init(allocator, .{ .fail_index = 0 });
    const failure = LiteralRootFailure{ .message = "rejected", .meaning = null, .region = null, .loc = null };
    for (failures.records, 0..) |_, index| {
        const id: lir.LIR.LiteralRootId = @fromBackingInt(@intCast(index));
        try std.testing.expectError(error.OutOfMemory, failures.record(failing.allocator(), id, .crash, failure));
        try std.testing.expect(failures.records[0] == null);
        try std.testing.expectEqual(@as(usize, 0), failures.messages.items.len);
        try failures.record(allocator, id, .crash, failure);
        try std.testing.expectEqualStrings("rejected", failures.records[0].?.own.borrow(failures.messages.items).message);
    }
}

fn testLiteralRootFailureOwnership(allocator: Allocator) (Allocator.Error || error{ TestUnexpectedResult, TestExpectedEqual })!void {
    var failures = try LiteralRootFailures.init(allocator, 6);
    defer failures.deinit(allocator);
    var root_ids: [6]lir.LIR.LiteralRootId = undefined;
    for (failures.records, 0..) |_, index| root_ids[index] = @fromBackingInt(@intCast(index));
    try std.testing.expectEqual(@as(usize, 0), failures.messages.capacity);

    const expected = "this message is long enough to live on the heap";
    var temporary: [expected.len]u8 = undefined;
    @memcpy(&temporary, expected);
    const failure = LiteralRootFailure{
        .message = &temporary,
        .meaning = .checked_error,
        .region = base.Region.from_raw_offsets(3, 8),
        .loc = .{ .file = .some(2), .line = 4, .column = 5 },
    };
    try failures.record(allocator, root_ids[0], .{ .rejection = .quote }, failure);
    // Deterministically invalidate the evaluator's bytes without reading freed memory.
    @memset(&temporary, 'x');
    try std.testing.expectEqualStrings(expected, failures.records[0].?.own.borrow(failures.messages.items).message);

    const previous_capacity = failures.messages.capacity;
    const later_message = try allocator.alloc(u8, previous_capacity + 1);
    defer allocator.free(later_message);
    @memset(later_message, 'y');
    var later = failure;
    later.message = later_message;
    try failures.record(allocator, root_ids[1], .crash, later);
    @memset(later_message, 'z');
    try std.testing.expect(failures.messages.capacity > previous_capacity);
    const retained = failures.records[0].?.own.borrow(failures.messages.items);
    try std.testing.expectEqualStrings(expected, retained.message);
    try std.testing.expectEqualDeep(failure.meaning, retained.meaning);
    try std.testing.expectEqualDeep(failure.region, retained.region);
    try std.testing.expectEqualDeep(failure.loc, retained.loc);
    try std.testing.expectEqual(lir.LIR.LiteralRejectionKind.quote, failures.records[0].?.own.kind.?);
    try std.testing.expectEqual(@as(?lir.LIR.LiteralRejectionKind, null), failures.records[1].?.own.kind);
    for (failures.records[1].?.own.borrow(failures.messages.items).message) |byte| try std.testing.expectEqual(@as(u8, 'y'), byte);

    const retained_len = failures.messages.items.len;
    later.message = "";
    try failures.record(allocator, root_ids[2], .{ .rejection = .numeral }, later);
    try std.testing.expectEqualStrings("", failures.records[2].?.own.borrow(failures.messages.items).message);
    try std.testing.expectEqual(lir.LIR.LiteralRejectionKind.numeral, failures.records[2].?.own.kind.?);
    try failures.record(allocator, root_ids[3], .{ .literal = root_ids[0] }, failure);
    try failures.record(allocator, root_ids[4], .{ .literal = root_ids[3] }, failure);
    try failures.record(allocator, root_ids[5], .checked, failure);
    try std.testing.expectEqual(retained_len, failures.messages.items.len);
    try std.testing.expectEqual(@as(?lir.LIR.LiteralRootId, root_ids[0]), failures.source(root_ids[4]));
    try std.testing.expectEqual(@as(?lir.LIR.LiteralRootId, null), failures.source(root_ids[5]));
}

const GuardProducerSlot = struct {
    module: lir.LIR.LoweringModuleId,
    root: lir.LIR.ComptimeProducer,
};

/// The producer whose failed value a failure read.
fn guardProducerSlot(lir_result: *const lir.Program.Result, meaning: ?lir.LIR.FailureMeaning) ?GuardProducerSlot {
    return switch (meaning orelse return null) {
        .failed_value => |value| .{ .module = loweredModuleOfKey(lir_result, value.module), .root = value.producer },
        .checked_error, .literal_rejection, .exhaustiveness => null,
    };
}

fn moduleKeyBytesEqual(a: [32]u8, b: [32]u8) bool {
    return base.byte_encoding.digestsEql(&a, &b);
}

/// The lowering id of the checked module a program lowered whose artifact key
/// is `key`.
fn loweredModuleOfKey(lir_result: *const lir.Program.Result, key: [32]u8) lir.LIR.LoweringModuleId {
    return lir_result.loweringModuleId(.{ .bytes = key }) orelse
        finalizationInvariant("a failure named a module its program does not lower");
}

/// Whether a checked root's failure was reported by that root. A guarded
/// hoisted root reports none: its failure leaves the original expression to
/// runtime, so a root that reads its failed value reports the crash itself.
fn checkedProducerReportedFailure(
    owners: *const ModuleOwners,
    module: lir.LIR.LoweringModuleId,
    root_id: checked.ComptimeRootId,
) bool {
    const owner = owners.get(module) orelse
        finalizationInvariant("value guard producer belonged to a module this finalization does not complete");
    return !owner.module.compile_time_roots.root(root_id).guarded;
}

/// What a checked root's failure reports in its own module.
const EmbeddedReport = enum {
    /// The root reported the failure it embeds.
    reported,
    /// The failure is another checked root's, which reports it.
    reported_elsewhere,
    /// The root's failure is its own crash.
    none,
};

/// Report, in a checked root's own module, a failure its result embeds: a
/// literal its evaluation rejected, or the failure of a literal root it read.
/// The report stays with the result that embeds it, so the module cannot be
/// cached clean while its result holds the failure; source outside the
/// module is named as the failure's origin.
fn reportEmbeddedFailure(
    maybe_problem_store: ?*check.problem.Store,
    module: *const checked.CheckedModuleArtifact,
    root_source: RootSource,
    owners: *const ModuleOwners,
    lir_result: *const lir.Program.Result,
    failed_at: FailedAt,
    message: []const u8,
) FinalizeError!EmbeddedReport {
    // Code checking rejected owns its diagnostic; reaching it discards the
    // root's result without reporting the problem a second time.
    if (failedAtCheckedError(failed_at.meaning)) return .reported_elsewhere;
    const Embedded = struct { kind: ?lir.LIR.LiteralRejectionKind, message: []const u8, region: ?base.Region, loc: ?base.SourceLoc };
    const embedded: Embedded = if (guardProducerSlot(lir_result, failed_at.meaning)) |producer| switch (producer.root) {
        .checked => |producer_root| {
            if (checkedProducerReportedFailure(owners, producer.module, producer_root)) return .reported_elsewhere;
            return .none;
        },
        .literal => |read| blk: {
            const failures = owners.literal_failures orelse
                finalizationInvariant("a literal root guard was read in a program without literal roots");
            const source = failures.source(read) orelse return .reported_elsewhere;
            failures.embedded[@backingInt(source)] = true;
            const own = failures.records[@backingInt(source)].?.own;
            const failure = own.borrow(failures.messages.items);
            break :blk .{
                .kind = own.kind,
                .message = failure.message,
                .region = failure.region,
                .loc = failure.loc,
            };
        },
    } else if (failedLiteralRejection(lir_result, failed_at.meaning)) |site| {
        // A rejected literal of the root's own module is reported at the
        // literal, wherever its conversion ran (design.md "Literal
        // Arguments"). A literal of another module is reported at the root,
        // naming the literal as the origin: the root's result holds the
        // failure, so the report stays with that result, which a later
        // compilation restores without converting the literal again.
        if (!moduleKeyBytesEqual(failed_at.meaning.?.literal_rejection.module, module.key.digest().bytes)) {
            return try reportForeignLiteralRejection(maybe_problem_store, module, root_source.body, owners, site, message);
        }
        if (!owners.report_sites) return .reported_elsewhere;
        try reportLiteralRejection(owners, site, message);
        return .reported;
    } else return .none;
    const store = maybe_problem_store orelse return .reported_elsewhere;
    // The literal root's failure is decided again by every compilation that
    // makes the root, not by this module alone.
    store.unreproducible_reports = true;
    const site = comptimeFailureSiteFromLoc(module, &lir_result.store, root_source, embedded.region, embedded.loc);
    if (embedded.kind) |kind| {
        if (literalRejectionReported(store, kind, site.region)) return .reported;
        const message_idx = try store.putExtraString(embedded.message);
        const origin = try comptimeFailureOrigin(store, site);
        switch (kind) {
            .numeral => _ = try store.appendProblem(.{ .comptime_invalid_numeral = .{ .message = message_idx, .region = site.region, .origin = origin } }),
            .quote => _ = try store.appendProblem(.{ .comptime_invalid_quote = .{ .message = message_idx, .region = site.region, .origin = origin } }),
            .interpolation => _ = try store.appendProblem(.{ .comptime_invalid_interpolation = .{ .message = message_idx, .region = site.region, .origin = origin } }),
        }
    } else {
        const message_idx = try store.putExtraString(embedded.message);
        _ = try store.appendProblem(.{ .comptime_crash = .{
            .message = message_idx,
            .region = site.definitionRegion(),
            .failure_region = site.failureRegion(),
            .origin = try comptimeFailureOrigin(store, site),
        } });
    }
    return .reported;
}

/// Report, in a checked root's own module, the rejection of a literal of
/// another module that the root's evaluation converted: at the root, naming
/// the literal as the failure's origin.
fn reportForeignLiteralRejection(
    maybe_problem_store: ?*check.problem.Store,
    module: *const checked.CheckedModuleArtifact,
    root_region: base.Region,
    owners: *const ModuleOwners,
    site: lir.LIR.LiteralRejectionSite,
    message: []const u8,
) FinalizeError!EmbeddedReport {
    const store = maybe_problem_store orelse return .reported_elsewhere;
    // The literal's module only locates the literal; the report is made in
    // the root's module, whose result restores it, so taking the target marks
    // no store's reports unreproducible.
    var targets = try owners.reportTargets(site.owner);
    const literal_module = (targets.take() orelse finalizationInvariant("a rejected literal's module has no checked module data")).module;
    const literal_env = literal_module.moduleEnvConst();
    const info = literal_env.calcRegionInfo(literalSourceRegion(literal_module, site.node));
    const env = module.moduleEnvConst();
    const bare_name_collides = if (env.common.idents.lookup(base.Ident.for_text(literal_env.module_name))) |display_ident|
        display_ident.eql(env.display_module_name_idx)
    else
        false;
    const failure_site: ComptimeFailureSite = .{ .region = root_region, .root = .single(root_region), .foreign = .{
        .module_name = if (bare_name_collides) literal_env.qualifiedModuleName() else literal_env.module_name,
        .qualified = bare_name_collides,
        .line = info.start_line_idx + 1,
        .column = info.start_col_idx + 1,
    } };
    if (literalRejectionReported(store, site.kind, failure_site.region)) return .reported;
    const message_idx = try store.putExtraString(message);
    const origin = try comptimeFailureOrigin(store, failure_site);
    switch (site.kind) {
        .numeral => _ = try store.appendProblem(.{ .comptime_invalid_numeral = .{ .message = message_idx, .region = failure_site.region, .origin = origin } }),
        .quote => _ = try store.appendProblem(.{ .comptime_invalid_quote = .{ .message = message_idx, .region = failure_site.region, .origin = origin } }),
        .interpolation => _ = try store.appendProblem(.{ .comptime_invalid_interpolation = .{ .message = message_idx, .region = failure_site.region, .origin = origin } }),
    }
    return .reported;
}

/// How evaluating a literal root failed.
const LiteralRootFailure = struct {
    message: []const u8,
    /// What failing where the evaluation stopped means.
    meaning: ?lir.LIR.FailureMeaning,
    region: ?base.Region,
    loc: ?base.SourceLoc,
};

/// Where a compile-time evaluation failed: the statement it stopped at, as
/// its source position and what failing there means
/// (`LirStore.failureMeaning`).
const FailedAt = struct {
    meaning: ?lir.LIR.FailureMeaning = null,
    region: ?base.Region = null,
    loc: ?base.SourceLoc = null,
};

/// Where an interpreter's evaluation failed.
fn interpreterFailedAt(lir_result: *const lir.Program.Result, interpreter: *const Interpreter, slots: *const StaticSlotEnvironment) FailedAt {
    const meaning = if (interpreter.getFailedCrashStmt()) |stmt| lir_result.store.failureMeaning(stmt) else null;
    return slots.withProducerOrigin(.{
        .meaning = if (meaning) |known| lir_result.meaningByCheckedKey(known) else null,
        .region = interpreter.getFailedCheckedRegion(),
        .loc = interpreter.getFailedSourceLoc(),
    });
}

fn evalLiteralRoot(
    allocator: Allocator,
    owners: *const ModuleOwners,
    options: Options,
    lowered: *lir.CheckedPipeline.LoweredProgram,
    plan: LirProgram.LiteralRootPlan,
    program: anytype,
) FinalizeError!bool {
    if (@TypeOf(program) == *DevProgram) return evalDevLiteralRoot(allocator, owners, options, lowered, plan, program);
    if (@TypeOf(program) == *InterpreterProgram) return evalInterpreterLiteralRoot(allocator, owners, options, lowered, plan, program);
    @compileError("compile-time evaluation owner must be explicit native or interpreter program");
}

fn evalInterpreterLiteralRoot(
    allocator: Allocator,
    owners: *const ModuleOwners,
    options: Options,
    lowered: *lir.CheckedPipeline.LoweredProgram,
    plan: LirProgram.LiteralRootPlan,
    shared_program: *InterpreterProgram,
) FinalizeError!bool {
    const program = try shared_program.acquireFork(lowered);
    defer shared_program.releaseFork(program);
    program.timing_io = if (options.timing) |timing| timing.std_io else null;
    const interpreter = &program.interpreter;
    const producer: lir.LIR.ComptimeProducer = .{ .literal = plan.id };
    const failure: ?LiteralRootFailure = evaluated: {
        const result = interpreter.eval(.{ .proc_id = plan.proc, .ret_layout = plan.ret_layout }) catch |err| {
            const message = switch (err) {
                error.OutOfMemory => return error.OutOfMemory,
                error.RuntimeError, error.DivisionByZero => interpreter.getRuntimeErrorMessage() orelse "compile-time evaluation failed",
                error.Crash => interpreter.getCrashMessage(),
                error.UnsupportedHostedFunction => finalizationInvariant("literal root reached an unsupported hosted function"),
                error.InvalidHostedFunctionSignature => finalizationInvariant("literal root reached an invalid hosted function signature"),
                error.ExpectErr => unreachable, // expect_err statements occur only in top-level expect test roots, not literal roots
            };
            const failed_at = interpreterFailedAt(&lowered.lir_result, interpreter, program.slotEnvironment());
            break :evaluated .{
                .message = message,
                .meaning = failed_at.meaning,
                .region = failed_at.region,
                .loc = failed_at.loc,
            };
        };
        defer interpreter.dropValue(result.value, plan.ret_layout);
        if (options.publish_shared_slots) try program.publishRoot(lowered, plan.site.owner, producer, plan.shape(), result.value, null);
        break :evaluated null;
    };
    // A failure that read a member of its group not yet evaluated
    // (`Options.retry`) leaves the root for the group to run again.
    if (failure) |failed| if (options.retry) |retry| if (try retry.holds(failed.meaning)) return false;
    for (program.host.debugMessages()) |message| try emitDebugMessage(allocator, options, false, message);
    for (interpreter.getExpectFailures()) |expect_failure| {
        try reportLiteralRootExpectFailure(owners, lowered, plan, expect_failure.message, expect_failure.region, expect_failure.loc);
    }
    const failed = failure orelse return true;
    try recordLiteralRootFailure(allocator, owners, lowered, plan, failed);
    if (options.publish_shared_slots) {
        try program.slotEnvironment().publishFailureOrigin(plan.site.owner, producer, .{ .loc = failed.loc, .region = failed.region }, &lowered.lir_result);
        try program.slotEnvironment().publishFailure(lowered, plan.site.owner, producer, .{ .message = failed.message, .kind = .crash }, .{ .resolve = InterpreterProgram.resolveFunction });
        program.refreshCallableMetadata();
    }
    return true;
}

fn evalDevLiteralRoot(
    allocator: Allocator,
    owners: *const ModuleOwners,
    options: Options,
    lowered: *lir.CheckedPipeline.LoweredProgram,
    plan: LirProgram.LiteralRootPlan,
    native: *DevProgram,
) FinalizeError!bool {
    const host_allocator = native.root_allocator.allocator();
    const entry_offset = native.entry_offsets.get(plan.proc) orelse
        finalizationInvariant("native program omitted a literal root entry wrapper");
    const size_align = lowered.lir_result.layouts.layoutSizeAlign(lowered.lir_result.layouts.getLayout(plan.ret_layout));
    const ret_buf = try allocator.alignedAlloc(u8, collections.max_roc_alignment, @max(size_align.size, 1));
    defer allocator.free(ret_buf);
    @memset(ret_buf, 0);
    var host = CompileTimeHost.init(host_allocator);
    defer host.deinit();
    host.code = native.failureCodeView();
    host.timing_io = if (options.timing) |timing| timing.std_io else null;

    host.resetForRun();
    var root_call: DevRootCall = .{ .host = &host, .executable = &native.executable, .entry_offset = entry_offset, .ret = ret_buf.ptr };
    var crash_boundary = host.enterCrashBoundary();
    const entered = builtins.in_process_host.enter(host.ops(), null);
    const ran = crash_boundary.run(DevRootCall, &root_call, DevRootCall.call);
    builtins.in_process_host.leave(entered);
    crash_boundary.deinit();
    _ = try ran;

    const producer: lir.LIR.ComptimeProducer = .{ .literal = plan.id };
    const failure: ?LiteralRootFailure = switch (host.termination) {
        .returned => null,
        .crashed => crashed: {
            const failed_at = native.failedAt(host.failure);
            break :crashed .{ .message = host.crashMessage() orelse "Roc crashed", .meaning = failed_at.meaning, .region = failed_at.region, .loc = failed_at.loc };
        },
        .host_oom => return error.OutOfMemory,
    };
    // A failure that read a member of its group not yet evaluated
    // (`Options.retry`) leaves the root for the group to run again.
    if (failure) |failed| if (options.retry) |retry| if (try retry.holds(failed.meaning)) return false;
    for (host.events.items) |event| switch (event) {
        .dbg => |message| try emitDebugMessage(allocator, options, false, message),
        .expect_failed => |expect_failure| {
            const failed_at = native.failedAt(expect_failure.point);
            try reportLiteralRootExpectFailure(owners, lowered, plan, expect_failure.message, failed_at.region, failed_at.loc);
        },
        .crashed => {},
    };
    const failed = failure orelse {
        if (options.publish_shared_slots) try native.publishRoot(lowered, plan.site.owner, producer, plan.shape(), .{ .ptr = ret_buf.ptr }, null);
        if (options.publish_shared_slots) try native.publishFailure(lowered, plan.site.owner, producer, null);
        return true;
    };
    try recordLiteralRootFailure(allocator, owners, lowered, plan, failed);
    if (options.publish_shared_slots) {
        try native.slots.publishFailureOrigin(plan.site.owner, producer, .{ .loc = failed.loc, .region = failed.region }, &lowered.lir_result);
        try native.publishFailure(lowered, plan.site.owner, producer, .{ .message = failed.message, .kind = .crash });
    }
    return true;
}

fn recordLiteralRootFailure(
    allocator: Allocator,
    owners: *const ModuleOwners,
    lowered: *const lir.CheckedPipeline.LoweredProgram,
    plan: LirProgram.LiteralRootPlan,
    failure: LiteralRootFailure,
) Allocator.Error!void {
    const failures = owners.literal_failures orelse
        finalizationInvariant("a literal root failed in a finalization that records no literal root failures");
    const cause: LiteralRootFailures.Cause = if (guardProducerSlot(&lowered.lir_result, failure.meaning)) |producer| switch (producer.root) {
        .literal => |read| .{ .literal = read },
        .checked => |producer_root| if (checkedProducerReportedFailure(owners, producer.module, producer_root)) .checked else .crash,
    } else if (failedLiteralRejection(&lowered.lir_result, failure.meaning)) |site|
        .{ .rejection = site.kind }
    else
        .crash;
    try failures.record(allocator, plan.id, cause, failure);
}

/// Report a failed literal root that no checked root embeds, in its literal's
/// module: a rejection reports the rejected literal, and any other failure is
/// a crash of the conversion, reported at the literal.
fn reportLiteralRootFailure(
    owners: *const ModuleOwners,
    lowered: *const lir.CheckedPipeline.LoweredProgram,
    plan: LirProgram.LiteralRootPlan,
    failure: LiteralRootFailure,
) FinalizeError!void {
    if (!owners.report_sites) return;
    if (failedLiteralRejection(&lowered.lir_result, failure.meaning)) |site| {
        return reportLiteralRejection(owners, site, failure.message);
    }
    var targets = try owners.reportTargets(plan.site.owner);
    while (targets.nextTarget()) |owner| {
        const store = owner.problem_store orelse continue;
        const literal_region = literalSourceRegion(owner.module, plan.site.node);
        const site = comptimeFailureSiteFromLoc(owner.module, &lowered.lir_result.store, .single(literal_region), failure.region, failure.loc);
        const message_idx = try store.putExtraString(failure.message);
        _ = try store.appendProblem(.{ .comptime_crash = .{
            .message = message_idx,
            .region = site.definitionRegion(),
            .failure_region = site.failureRegion(),
            .origin = try comptimeFailureOrigin(store, site),
        } });
    }
}

fn reportLiteralRootExpectFailure(
    owners: *const ModuleOwners,
    lowered: *const lir.CheckedPipeline.LoweredProgram,
    plan: LirProgram.LiteralRootPlan,
    message: []const u8,
    region: ?base.Region,
    loc: ?base.SourceLoc,
) FinalizeError!void {
    var targets = try owners.reportTargets(plan.site.owner);
    while (targets.nextTarget()) |owner| {
        const store = owner.problem_store orelse continue;
        const literal_region = literalSourceRegion(owner.module, plan.site.node);
        const site = comptimeFailureSiteFromLoc(owner.module, &lowered.lir_result.store, .single(literal_region), region, loc);
        const message_idx = try store.putExtraString(message);
        _ = try store.appendProblem(.{ .comptime_expect_failed = .{
            .message = message_idx,
            .region = site.definitionRegion(),
            .failure_region = site.failureRegion(),
            .origin = try comptimeFailureOrigin(store, site),
        } });
    }
}

/// Compile-time evaluation runs natively only where this compiler has a
/// native code generator for its own host and can execute what it emits; on
/// any other host (freestanding, wasm32, 32-bit ARM or x86) the interpreter
/// evaluates at the host's width, and a target of another width receives the
/// completed values re-encoded at its own layouts.
pub fn compilerHostMustUseInterpreterForCtfe() bool {
    return builtin.target.os.tag == .freestanding or !backend.host_lir_codegen_available;
}

const DevRootProgressState = enum(u8) {
    pending,
    running,
    done,
};

const ProgressMillis = usize;

const DevRootResult = enum {
    pending,
    success,
    crashed,
    host_oom,
};

/// Every use of `child` behind one lock, for an allocator several threads
/// share that is not thread-safe itself.
const ThreadSafeAllocator = struct {
    child: Allocator,
    mutex: std.atomic.Mutex = .unlocked,

    fn init(child: Allocator) ThreadSafeAllocator {
        return .{ .child = child };
    }

    fn allocator(self: *ThreadSafeAllocator) Allocator {
        return .{
            .ptr = self,
            .vtable = &.{
                .alloc = alloc,
                .resize = resize,
                .remap = remap,
                .free = free,
            },
        };
    }

    fn lock(self: *ThreadSafeAllocator) void {
        while (!self.mutex.tryLock()) {
            std.atomic.spinLoopHint();
        }
    }

    fn unlock(self: *ThreadSafeAllocator) void {
        self.mutex.unlock();
    }

    fn alloc(ctx: *anyopaque, len: usize, alignment: std.mem.Alignment, ret_addr: usize) ?[*]u8 {
        const self: *ThreadSafeAllocator = @ptrCast(@alignCast(ctx));
        self.lock();
        defer self.unlock();
        return self.child.rawAlloc(len, alignment, ret_addr);
    }

    fn resize(ctx: *anyopaque, memory: []u8, alignment: std.mem.Alignment, new_len: usize, ret_addr: usize) bool {
        const self: *ThreadSafeAllocator = @ptrCast(@alignCast(ctx));
        self.lock();
        defer self.unlock();
        return self.child.rawResize(memory, alignment, new_len, ret_addr);
    }

    fn remap(ctx: *anyopaque, memory: []u8, alignment: std.mem.Alignment, new_len: usize, ret_addr: usize) ?[*]u8 {
        const self: *ThreadSafeAllocator = @ptrCast(@alignCast(ctx));
        self.lock();
        defer self.unlock();
        return self.child.rawRemap(memory, alignment, new_len, ret_addr);
    }

    fn free(ctx: *anyopaque, memory: []u8, alignment: std.mem.Alignment, ret_addr: usize) void {
        const self: *ThreadSafeAllocator = @ptrCast(@alignCast(ctx));
        self.lock();
        defer self.unlock();
        self.child.rawFree(memory, alignment, ret_addr);
    }
};

const DevRootLabel = struct {
    module_name: []const u8,
    snippet: []u8,
    line: u32,
    column: u32,

    fn deinit(self: *DevRootLabel, allocator: Allocator) void {
        allocator.free(self.snippet);
    }
};

const DevRootJob = struct {
    root: LirProgram.ConstRootPlan,
    root_id: checked.ComptimeRootId,
    compile_time_root: checked.CompileTimeRoot,
    entry_offset: usize,
    ret_buf: []align(collections.max_roc_alignment.toByteUnits()) u8,
    host: CompileTimeHost,
    result: DevRootResult = .pending,
    progress: std.atomic.Value(u8) = std.atomic.Value(u8).init(@backingInt(DevRootProgressState.pending)),
    start_ms: std.atomic.Value(ProgressMillis) = std.atomic.Value(ProgressMillis).init(0),
    last_progress_ms: std.atomic.Value(ProgressMillis) = std.atomic.Value(ProgressMillis).init(0),
    /// The root's module, which the progress line names.
    module: *const checked.CheckedModuleArtifact,

    fn deinit(self: *DevRootJob, allocator: Allocator) void {
        self.host.deinit();
        allocator.free(self.ret_buf);
    }
};

const DevRunContext = struct {
    program: *const DevProgram,
    jobs: []DevRootJob,
    std_io: ?std.Io,
    progress_reporter: ?*DevProgressReporter,
    had_oom: std.atomic.Value(bool) = std.atomic.Value(bool).init(false),
};

const DevProgressThread = if (base.parallel.is_freestanding) struct {} else std.Thread;

/// Prints a progress line for each root that runs long. One reporter serves
/// an evaluation session: its thread starts with the first batch of roots
/// and watches each batch's jobs while that batch runs.
const DevProgressReporter = struct {
    options: Options,
    /// The running batches, most recent first: one per program running its
    /// roots, which can be several at once (`EarlyEvaluation.RunTask`). The
    /// reporter thread reads them only while holding `mutex`.
    batches: ?*Batch = null,
    mutex: std.Io.Mutex = .init,
    stop: std.atomic.Value(bool) = std.atomic.Value(bool).init(false),
    wake_epoch: std.atomic.Value(u32) = std.atomic.Value(u32).init(0),
    thread: ?DevProgressThread = null,

    fn init(options: Options) DevProgressReporter {
        return .{ .options = options };
    }

    fn deinit(self: *DevProgressReporter) void {
        self.finish();
        self.* = undefined;
    }

    /// One running batch's jobs, owned by the program running them.
    const Batch = struct {
        jobs: []DevRootJob,
        next: ?*Batch = null,
        watched: bool = false,
    };

    /// Watch `batch`'s jobs until `endBatch`, starting the thread on the
    /// first batch. Returns whether the reporter watches them.
    fn beginBatch(self: *DevProgressReporter, batch: *Batch) std.Thread.SpawnError!bool {
        if (comptime base.parallel.is_freestanding) return false;
        if (self.options.stderr == null) return false;
        if (self.options.std_io == null) return false;
        if (batch.jobs.len == 0) return false;
        if (self.options.slow_root_threshold_ns == 0) return false;
        if (self.options.slow_root_period_ns == 0) return false;
        self.lock();
        defer self.unlock();
        if (self.thread == null) {
            self.thread = try std.Thread.spawn(.{}, progressThreadMain, .{self});
            Timing.addCount(self.options.timing, .progress_threads, 1);
        }
        batch.next = self.batches;
        batch.watched = true;
        self.batches = batch;
        return true;
    }

    /// Stop watching `batch`'s jobs before they are freed.
    fn endBatch(self: *DevProgressReporter, batch: *Batch) void {
        // Only the batch's own program sets `watched`.
        if (!batch.watched) return;
        self.lock();
        defer self.unlock();
        batch.watched = false;
        var link = &self.batches;
        while (link.*) |current| : (link = &current.next) {
            if (current == batch) {
                link.* = current.next;
                return;
            }
        }
    }

    fn finish(self: *DevProgressReporter) void {
        if (comptime base.parallel.is_freestanding) return;
        const thread = self.thread orelse return;
        self.stop.store(true, .release);
        self.wake();
        thread.join();
        self.thread = null;
    }

    /// Only a reporter with an `std_io` watches jobs (`beginBatch`), so every
    /// caller has one.
    fn lock(self: *DevProgressReporter) void {
        self.mutex.lockUncancelable(self.options.std_io.?);
    }

    fn unlock(self: *DevProgressReporter) void {
        self.mutex.unlock(self.options.std_io.?);
    }

    fn rootStarted(self: *DevProgressReporter) void {
        if (comptime base.parallel.is_freestanding) return;
        if (self.thread == null) return;
        self.wake();
    }

    fn wake(self: *DevProgressReporter) void {
        const io = self.options.std_io orelse return;
        _ = self.wake_epoch.fetchAdd(1, .acq_rel);
        std.Io.futexWake(io, u32, &self.wake_epoch.raw, 1);
    }

    fn progressThreadMain(self: *DevProgressReporter) void {
        const io = self.options.std_io orelse return;
        while (!self.stop.load(.acquire)) {
            const epoch = self.wake_epoch.load(.acquire);
            const now = nowMs(io);
            self.lock();
            self.reportDue(now);
            const next_wait_ms = self.nextWaitMs(now);
            self.unlock();
            if (self.stop.load(.acquire)) break;
            if (next_wait_ms) |wait_ms| {
                if (wait_ms == 0) continue;
                self.waitForWake(io, epoch, .{ .duration = .{
                    .raw = std.Io.Duration.fromMilliseconds(std.math.cast(i64, wait_ms) orelse std.math.maxInt(i64)),
                    .clock = .awake,
                } });
            } else {
                self.waitForWake(io, epoch, .none);
            }
        }
    }

    fn waitForWake(self: *DevProgressReporter, io: std.Io, epoch: u32, timeout: std.Io.Timeout) void {
        std.Io.futexWaitTimeout(io, u32, &self.wake_epoch.raw, epoch, timeout) catch {};
    }

    fn reportDue(self: *DevProgressReporter, now: ProgressMillis) void {
        const stderr = self.options.stderr orelse return;
        const threshold = progressDurationMs(self.options.slow_root_threshold_ns);
        const period = progressDurationMs(self.options.slow_root_period_ns);
        const spinner = spinnerByte(now / 250);

        var batch = self.batches;
        while (batch) |current| : (batch = current.next) for (current.jobs) |*job| {
            const progress: DevRootProgressState = @fromBackingInt(@intCast(job.progress.load(.acquire)));
            if (progress != .running) continue;
            const started_at = job.start_ms.load(.acquire);
            const elapsed_since_start = elapsedMs(now, started_at) orelse continue;
            if (elapsed_since_start < threshold) continue;
            const last = job.last_progress_ms.load(.acquire);
            if (last != 0) {
                const elapsed_since_last = elapsedMs(now, last) orelse continue;
                if (elapsed_since_last < period) continue;
            }
            if (job.last_progress_ms.cmpxchgStrong(last, now, .acq_rel, .acquire) != null) continue;
            const elapsed_s = elapsed_since_start / std.time.ms_per_s;
            var line_buf: [4096]u8 = undefined;
            const line = progressLine(&line_buf, spinner, job.module, job.compile_time_root, @intCast(elapsed_s)) catch return;
            stderr.writeAll(line);
        };
    }

    fn nextWaitMs(self: *DevProgressReporter, now: ProgressMillis) ?ProgressMillis {
        const threshold = progressDurationMs(self.options.slow_root_threshold_ns);
        const period = progressDurationMs(self.options.slow_root_period_ns);
        var next: ?ProgressMillis = null;

        var batch = self.batches;
        while (batch) |current| : (batch = current.next) for (current.jobs) |*job| {
            const progress: DevRootProgressState = @fromBackingInt(@intCast(job.progress.load(.acquire)));
            if (progress != .running) continue;
            const started_at = job.start_ms.load(.acquire);
            if (started_at == 0) continue;
            const wait = blk: {
                const threshold_wait = msUntilElapsed(now, started_at, threshold);
                if (threshold_wait != 0) break :blk threshold_wait;
                const last = job.last_progress_ms.load(.acquire);
                if (last == 0) break :blk 0;
                break :blk msUntilElapsed(now, last, period);
            };
            if (next == null or wait < next.?) next = wait;
        };

        return next;
    }

    /// The progress line of a root, located and quoted from its module's
    /// source only when it is printed.
    fn progressLine(
        buf: []u8,
        spinner: u8,
        module: *const checked.CheckedModuleArtifact,
        root: checked.CompileTimeRoot,
        elapsed_s: u64,
    ) std.fmt.BufPrintError![]u8 {
        const location = devRootLocation(module, root);
        const snippet = truncatedSnippetParts(location.line_text, dev_root_snippet_max_bytes);
        return std.fmt.bufPrint(
            buf,
            "{c} Evaluating `{s}{s}` at compile time in {s}:{d}:{d} ({d}s)\n",
            .{
                spinner,
                snippet.prefix,
                snippet.suffix,
                location.module_name,
                location.line,
                location.column,
                elapsed_s,
            },
        );
    }
};

const CompletedNativeRoot = struct {
    exports: []static_data_exports.StaticDataExport,
    image: backend.StaticDataImage,

    fn deinit(self: *CompletedNativeRoot, allocator: Allocator) void {
        self.image.deinit();
        static_data_exports.deinitStaticData(allocator, self.exports);
    }
};

fn resolveInterpreterCallable(data_ptr: [*]u8) NativeRootExport.CallableResolution {
    const callable = Interpreter.interpretedCallable(data_ptr) orelse finalizationInvariant("interpreter result omitted its explicit callable ABI");
    return .{ .proc = callable.proc, .capture_ptr = callable.capture_ptr };
}

/// Owns one native compilation shared by dependency-ordered root batches.
/// Stable owner: interpreter-created callable contexts retain its address.
const InterpreterProgram = struct {
    timing_io: ?std.Io = null,
    allocator: Allocator,
    slots: StaticSlotEnvironment,
    shared_slots: ?*StaticSlotEnvironment = null,
    host: CompilerHost,
    /// Literal backings owned by the root program and borrowed by its forks,
    /// so published values may reference them for the whole finalization.
    static_strings: Interpreter.StaticStrings.Table,
    interpreter: Interpreter,
    /// Owner named by the callable headers of every image this program's
    /// slot environment installs: its static callables run on `interpreter`.
    callable_owner: Interpreter.StaticCallableOwner = .unbound,
    /// Forks share the root program's slot environment, so the root writes
    /// every image's callable headers and owns their callables.
    shared_callable_owner: ?*InterpreterProgram = null,
    callable_images: usize = 0,
    base_callables_ready: bool = false,
    /// Forks of this root program that finished an evaluation, kept with
    /// their interpreter's warmed stacks and caches for the next one. A fork
    /// in use is never here.
    idle_forks: std.ArrayListUnmanaged(*InterpreterProgram) = .empty,
    /// Forks handed out by `acquireFork` and not yet released.
    active_forks: usize = 0,

    fn init(allocator: Allocator, modules: lir.CheckedPipeline.CheckedModuleSet, lowered: *lir.CheckedPipeline.LoweredProgram, options: Options) FinalizeError!*InterpreterProgram {
        const self = try allocator.create(InterpreterProgram);
        errdefer allocator.destroy(self);
        self.allocator = allocator;
        self.timing_io = null;
        self.shared_slots = null;
        self.callable_owner = .unbound;
        self.shared_callable_owner = null;
        self.callable_images = 0;
        self.base_callables_ready = false;
        self.idle_forks = .empty;
        self.active_forks = 0;
        const started = if (options.timing) |timing| timing.start() else 0;
        self.slots = try StaticSlotEnvironment.init(allocator, modules, lowered, roc_target.RocTarget.detectNative(), interpreter_static_data.image_options);
        errdefer self.slots.deinit();
        self.host = CompilerHost.init(allocator);
        errdefer self.host.deinit();
        self.static_strings = try Interpreter.buildStaticStrings(allocator, &lowered.lir_result.store);
        errdefer self.static_strings.deinit();
        self.interpreter = try Interpreter.init(allocator, &lowered.lir_result.store, &lowered.lir_result.layouts, self.static_strings.view(), self.host.ops());
        errdefer self.interpreter.deinit();
        self.host.bindInterpreter(&self.interpreter);
        self.callable_owner = .forInterpreter(&self.interpreter);
        self.slots.image.resolveFunctionRelocations(.{ .resolve = resolveFunction }) catch |err| switch (err) {
            error.OutOfMemory => return error.OutOfMemory,
            else => finalizationInvariant("interpreter image omitted a callable procedure"),
        };
        self.refreshCallableMetadata();
        if (options.timing) |timing| timing.finish(started, .static_data);
        return self;
    }

    fn slotEnvironment(self: *InterpreterProgram) *StaticSlotEnvironment {
        return self.shared_slots orelse &self.slots;
    }

    fn freezeCompleted(self: *InterpreterProgram) Allocator.Error!LirProgram.FrozenStaticData {
        return self.slotEnvironment().freezeCompleted();
    }

    /// A fork keeps its own frames, host events, and temporary values while
    /// sharing the root program's slots.
    fn fork(self: *InterpreterProgram, lowered: *lir.CheckedPipeline.LoweredProgram) FinalizeError!*InterpreterProgram {
        const allocator = self.allocator;
        const child = try allocator.create(InterpreterProgram);
        errdefer allocator.destroy(child);
        child.* = .{
            .allocator = allocator,
            .slots = undefined,
            .shared_slots = self.slotEnvironment(),
            .shared_callable_owner = self.shared_callable_owner orelse self,
            .host = CompilerHost.init(allocator),
            .static_strings = undefined,
            .interpreter = undefined,
        };
        errdefer child.host.deinit();
        child.interpreter = try Interpreter.init(allocator, &lowered.lir_result.store, &lowered.lir_result.layouts, self.interpreter.static_strings, child.host.ops());
        errdefer child.interpreter.deinit();
        child.host.bindInterpreter(&child.interpreter);
        child.refreshCallableMetadata();
        return child;
    }

    /// A fork for one evaluation, reusing an idle one when there is one.
    /// `releaseFork` returns it.
    fn acquireFork(self: *InterpreterProgram, lowered: *lir.CheckedPipeline.LoweredProgram) FinalizeError!*InterpreterProgram {
        const owner = self.shared_callable_owner orelse self;
        // Reserve the slot `releaseFork` pushes into, so releasing never fails.
        try owner.idle_forks.ensureTotalCapacity(owner.allocator, owner.idle_forks.items.len + owner.active_forks + 1);
        const child = if (owner.idle_forks.pop()) |idle| reused: {
            if (builtin.mode == .debug) {
                std.debug.assert(idle.interpreter.store == &lowered.lir_result.store);
                std.debug.assert(idle.shared_slots == self.slotEnvironment());
            }
            idle.refreshCallableMetadata();
            break :reused idle;
        } else try self.fork(lowered);
        owner.active_forks += 1;
        return child;
    }

    /// Return a fork from `acquireFork`, discarding everything its evaluation
    /// left behind.
    fn releaseFork(self: *InterpreterProgram, child: *InterpreterProgram) void {
        const owner = self.shared_callable_owner orelse self;
        if (builtin.mode == .debug) std.debug.assert(owner.active_forks > 0);
        owner.active_forks -= 1;
        child.host.reset();
        child.interpreter.resetBetweenEvaluations();
        child.timing_io = null;
        owner.idle_forks.appendAssumeCapacity(child);
    }

    const resolveFunction = interpreter_static_data.resolveFunction;

    fn resolveCallable(_: ?*anyopaque, data_ptr: [*]u8) (Allocator.Error || error{RuntimeError})!NativeRootExport.CallableResolution {
        return resolveInterpreterCallable(data_ptr);
    }

    fn resolveStoredCallable(raw: ?*anyopaque, data_ptr: [*]u8) (Allocator.Error || error{RuntimeError})!ConstStoreWriter.ErasedCallableResolution {
        const callable = try resolveCallable(raw, data_ptr);
        return .{ .proc = callable.proc, .capture_ptr = callable.capture_ptr };
    }

    fn refreshCallableMetadata(self: *InterpreterProgram) void {
        const owner = self.shared_callable_owner orelse self;
        const slots = owner.slotEnvironment();
        if (!owner.base_callables_ready) {
            interpreter_static_data.writeCallableHeaders(slots.materialized, &slots.image, &owner.callable_owner);
            owner.base_callables_ready = true;
        }
        while (owner.callable_images < slots.completed_roots.items.len) : (owner.callable_images += 1) {
            const root = &slots.completed_roots.items[owner.callable_images];
            interpreter_static_data.writeCallableHeaders(root.exports, &root.image, &owner.callable_owner);
        }
        self.interpreter.setStaticData(slots.addresses);
    }

    fn publishRoot(self: *InterpreterProgram, lowered: *lir.CheckedPipeline.LoweredProgram, module: lir.LIR.LoweringModuleId, producer: lir.LIR.ComptimeProducer, shape: LirProgram.RootShape, value: @import("value.zig").Value, stored: ?check.ConstStore.ConstImageView) FinalizeError!void {
        try self.slotEnvironment().publishRoot(lowered, module, producer, shape, value, stored, .{ .context = self, .resolve = resolveCallable }, .{ .resolve = resolveFunction });
        try self.slotEnvironment().publishFailure(lowered, module, producer, null, .{ .resolve = resolveFunction });
        self.refreshCallableMetadata();
    }

    fn deinit(self: *InterpreterProgram) void {
        const allocator = self.allocator;
        for (self.idle_forks.items) |child| child.deinit();
        self.idle_forks.deinit(allocator);
        self.interpreter.deinit();
        self.host.deinit();
        if (self.shared_slots == null) {
            self.slots.deinit();
            self.static_strings.deinit();
        }
        allocator.destroy(self);
    }
};

/// Session-local reverse links from declared producers to all their slots.
/// Module and root ids are the existing lowering identities, including every
/// representation of a checked root. No source identities are reconstructed.
/// Only producers with a slot in the program have a head, so the links cost
/// what the program declares, not what the finalization evaluates.
const PublicationSlots = struct {
    checked_heads: std.AutoHashMapUnmanaged(CheckedProducer, lir.LIR.StaticDataId) = .empty,
    literal_heads: collections.DenseMap(lir.LIR.LiteralRootId, lir.LIR.StaticDataId),
    next: collections.OptionalIndexColumn(lir.LIR.StaticDataId),

    const CheckedProducer = struct {
        owner: lir.LIR.LoweringModuleId,
        root: checked.ComptimeRootId,
    };

    fn init(allocator: Allocator, result: *const LirProgram.Result) Allocator.Error!PublicationSlots {
        var self = PublicationSlots{
            .literal_heads = .init(allocator),
            .next = try collections.OptionalIndexColumn(lir.LIR.StaticDataId).initFilled(allocator, result.static_data_values.items.len),
        };
        errdefer self.deinit(allocator);
        for (result.static_data_values.items, 0..) |entry, index| {
            const root = entry.compile_time_root orelse continue;
            const slot: lir.LIR.StaticDataId = @fromBackingInt(@intCast(index));
            const previous: ?lir.LIR.StaticDataId = switch (root.root) {
                .literal => |id| blk: {
                    const head = try self.literal_heads.getOrPut(id);
                    defer head.value_ptr.* = slot;
                    break :blk if (head.found_existing) head.value_ptr.* else null;
                },
                .checked => |id| blk: {
                    const owner = result.loweringModuleId(root.module) orelse
                        finalizationInvariant("compile-time slot has no declared module");
                    const head = try self.checked_heads.fetchPut(allocator, .{ .owner = owner, .root = id }, slot);
                    break :blk if (head) |prior| prior.value else null;
                },
            };
            if (previous) |head| self.next.set(index, head);
        }
        return self;
    }

    fn first(self: *const PublicationSlots, owner: lir.LIR.LoweringModuleId, producer: lir.LIR.ComptimeProducer) ?lir.LIR.StaticDataId {
        return switch (producer) {
            .literal => |id| self.literal_heads.get(id),
            .checked => |id| self.checked_heads.get(.{ .owner = owner, .root = id }),
        };
    }

    fn deinit(self: *PublicationSlots, allocator: Allocator) void {
        self.checked_heads.deinit(allocator);
        self.literal_heads.deinit();
        self.next.deinit(allocator);
    }
};

test "publication slots preserve module identity and every root representation" {
    try testPublicationSlots(std.testing.allocator);
    try std.testing.checkAllAllocationFailures(std.testing.allocator, testPublicationSlots, .{});
}

fn testPublicationSlots(allocator: Allocator) (Allocator.Error || error{TestExpectedEqual})!void {
    var result = try LirProgram.Result.init(allocator, .native);
    defer result.deinit();
    var keys = [_]checked.ModuleId{ .{}, .{} };
    keys[1].bytes[0] = 1;
    try result.appendLoweringModules(&keys);
    const first_module = result.loweringModuleId(keys[0]).?;
    const second_module = result.loweringModuleId(keys[1]).?;
    const literal_id: lir.LIR.LiteralRootId = @fromBackingInt(@intCast(5));
    const producers = [_]lir.LIR.ComptimeProducer{
        .{ .checked = @fromBackingInt(@intCast(7)) },
        .{ .checked = @fromBackingInt(@intCast(7)) },
        .{ .checked = @fromBackingInt(@intCast(7)) },
        .{ .literal = literal_id },
    };
    const modules = [_]usize{ 0, 1, 0, 1 };
    // The append loop fills every slot ID before the assertions read them.
    var slots: [producers.len]lir.LIR.StaticDataId = undefined;
    for (producers, modules, &slots) |producer, module, *slot| {
        slot.* = @fromBackingInt(@intCast(result.static_data_values.items.len));
        try result.static_data_values.append(allocator, .{
            .initializer = .none,
            .layout_idx = .u8,
            .compile_time_root = .{
                .module = keys[module],
                .root = producer,
                .const_locator = null,
                // Reverse links consume only module and producer identity, never the role.
                .role = undefined,
            },
        });
    }
    var publication = try PublicationSlots.init(allocator, &result);
    defer publication.deinit(allocator);
    const slot = lir.LIR.StaticDataId;
    try std.testing.expectEqual(@as(?slot, slots[2]), publication.first(first_module, producers[0]));
    try std.testing.expectEqual(@as(?slot, slots[0]), publication.next.get(@backingInt(slots[2])));
    try std.testing.expectEqual(@as(?slot, null), publication.next.get(@backingInt(slots[0])));
    try std.testing.expectEqual(@as(?slot, slots[1]), publication.first(second_module, producers[1]));
    try std.testing.expectEqual(@as(?slot, null), publication.next.get(@backingInt(slots[1])));
    try std.testing.expectEqual(@as(?slot, slots[3]), publication.first(second_module, producers[3]));
    try std.testing.expectEqual(@as(?slot, null), publication.first(first_module, .{ .checked = @fromBackingInt(@intCast(6)) }));
    try std.testing.expectEqual(@as(?slot, null), publication.first(first_module, .{ .checked = @fromBackingInt(@intCast(8)) }));
}

/// Shared immutable-slot publication owner for native and interpreter sessions.
const StaticSlotEnvironment = struct {
    allocator: Allocator,
    materialized: []static_data_exports.StaticDataExport,
    image: backend.StaticDataImage,
    addresses: []usize,
    completed_roots: std.ArrayList(CompletedNativeRoot) = .empty,
    /// Layout of every image this environment builds, chosen by its evaluator.
    image_options: backend.StaticDataImage.Options = .{},
    publication: PublicationSlots,
    export_positions: ExportPositionColumn,
    /// Where each failed producer failed. A read of its failed value that
    /// reports the failure reports it there.
    producer_origins: std.AutoHashMapUnmanaged(ProducerOriginKey, lir.LIR.ComptimeFailureOrigin) = .empty,

    const ProducerOriginKey = struct {
        module: [32]u8,
        producer: lir.LIR.ComptimeProducer,
    };

    fn init(allocator: Allocator, modules: lir.CheckedPipeline.CheckedModuleSet, lowered: *lir.CheckedPipeline.LoweredProgram, target: roc_target.RocTarget, image_options: backend.StaticDataImage.Options) FinalizeError!StaticSlotEnvironment {
        const materialized_static_data = try materialize(allocator, modules, lowered, target);
        const static_data_image = backend.StaticDataImage.initWithOptions(allocator, materialized_static_data, image_options) catch |err| {
            static_data_exports.deinitStaticData(allocator, materialized_static_data);
            return staticImageError(err);
        };
        return initInImage(allocator, lowered, materialized_static_data, static_data_image, image_options);
    }

    /// The program's static data, with every compile-time value slot this
    /// program evaluates zeroed.
    fn materialize(allocator: Allocator, modules: lir.CheckedPipeline.CheckedModuleSet, lowered: *lir.CheckedPipeline.LoweredProgram, target: roc_target.RocTarget) FinalizeError![]static_data_exports.StaticDataExport {
        return static_data_exports.buildStaticData(
            allocator,
            .{
                .root = modules.root,
                .imports = modules.imports,
            },
            lowered,
            target,
            .{ .prepare_compile_time_slots = true },
        ) catch |err| switch (err) {
            error.OutOfMemory => return error.OutOfMemory,
            error.UnsupportedTarget => return error.UnsupportedPlatform,
        };
    }

    fn staticImageError(err: backend.StaticDataImageError) Allocator.Error {
        return switch (err) {
            error.OutOfMemory => error.OutOfMemory,
            error.DuplicateStaticDataSymbol,
            error.InvalidStaticDataAlignment,
            error.InvalidStaticDataRelocation,
            error.MissingStaticDataSymbol,
            error.UnresolvedStaticFunction,
            => finalizationInvariant("invalid native static-data image during compile-time finalization"),
        };
    }

    /// The environment of `materialized_static_data`, built into
    /// `static_data_image`. Takes ownership of both, on success and failure.
    fn initInImage(
        allocator: Allocator,
        lowered: *lir.CheckedPipeline.LoweredProgram,
        materialized_static_data: []static_data_exports.StaticDataExport,
        image: backend.StaticDataImage,
        image_options: backend.StaticDataImage.Options,
    ) FinalizeError!StaticSlotEnvironment {
        errdefer static_data_exports.deinitStaticData(allocator, materialized_static_data);
        var static_data_image = image;
        errdefer static_data_image.deinit();

        const native_static_data = static_data_image.lirValueAddresses(
            allocator,
            lowered.lir_result.static_data_values.items.len,
        ) catch |err| switch (err) {
            error.OutOfMemory => return error.OutOfMemory,
            error.DuplicateStaticDataSymbol,
            error.InvalidStaticDataAlignment,
            error.InvalidStaticDataRelocation,
            error.MissingStaticDataSymbol,
            error.UnresolvedStaticFunction,
            => finalizationInvariant("materialized compile-time static data omitted an LIR static-data symbol"),
        };
        errdefer allocator.free(native_static_data);
        var publication = try PublicationSlots.init(allocator, &lowered.lir_result);
        errdefer publication.deinit(allocator);
        var export_positions = try exportPositions(allocator, materialized_static_data, native_static_data.len);
        errdefer export_positions.deinit(allocator);
        return .{ .allocator = allocator, .materialized = materialized_static_data, .image = static_data_image, .addresses = native_static_data, .image_options = image_options, .publication = publication, .export_positions = export_positions };
    }

    fn exportPositions(allocator: Allocator, exports: []const static_data_exports.StaticDataExport, count: usize) Allocator.Error!ExportPositionColumn {
        var positions = try ExportPositionColumn.initFilled(allocator, count);
        for (exports, 0..) |entry, index| if (entry.value_id) |slot| {
            positions.set(@backingInt(slot), @fromBackingInt(@as(u32, @intCast(index))));
        };
        return positions;
    }

    fn publishRoot(
        self: *StaticSlotEnvironment,
        lowered: *lir.CheckedPipeline.LoweredProgram,
        module: lir.LIR.LoweringModuleId,
        producer: lir.LIR.ComptimeProducer,
        plan: LirProgram.RootShape,
        value: @import("value.zig").Value,
        /// The image the value was stored as, when it is at the root's
        /// layout (`storedAtRootLayout`).
        stored: ?check.ConstStore.ConstImageView,
        callables: NativeRootExport.CallableResolver,
        functions: backend.StaticDataImageFunctionResolver,
    ) FinalizeError!void {
        var next = self.publication.first(module, producer);
        while (next) |slot| {
            const index = @backingInt(slot);
            next = self.publication.next.get(index);
            const entry = lowered.lir_result.static_data_values.items[index];
            const root = entry.compile_time_root.?;
            if (root.role != .value) continue;
            // The slot may hold a pointer to the value rather than the value:
            // a constant folded into a recursive tag's payload lands in a
            // pointer slot, while the root's own procedure returns the union
            // unboxed. Both describe the same value, and the freezer emits the
            // payload as its own node with a relocation into the slot.
            //
            // A value stored as an image at the root's layout is the image's
            // block, which a slot of that layout reads as it is.
            const destination_layout = entry.layout_idx;
            const exports = if (root.role.value.plan == plan.plan)
                if (stored != null and destination_layout == plan.ret_layout)
                    try NativeRootExport.slotFromImage(self.allocator, &lowered.lir_result, slot, destination_layout, stored.?)
                else
                    try NativeRootExport.freezeRootIntoSlot(self.allocator, &lowered.lir_result, slot, plan, value, callables, destination_layout)
            else converted: {
                // This slot's checked use requires a different representation.
                // Convert the completed data by its explicit pair of plans;
                // no Roc instructions rerun its construction at the read.
                if (entry.representation_of == null) finalizationInvariant("a root's alternate representation has no canonical source");
                const source = if (stored) |image|
                    try NativeRootExport.slotFromImage(self.allocator, &lowered.lir_result, slot, plan.ret_layout, image)
                else
                    try NativeRootExport.freezeRootIntoSlot(self.allocator, &lowered.lir_result, slot, plan, value, callables, plan.ret_layout);
                defer static_data_exports.deinitStaticData(self.allocator, source);
                var source_entry = entry;
                source_entry.layout_idx = plan.ret_layout;
                source_entry.representation_of = null;
                source_entry.compile_time_root.?.role.value.plan = plan.plan;
                const source_symbol: static_data_exports.StaticDataSymbolId = for (source, 0..) |source_export, source_index| {
                    if (source_export.value_id == slot) break @fromBackingInt(@intCast(source_index));
                } else finalizationInvariant("the frozen root graph has no export for its value slot");
                break :converted try FrozenRootTranscode.transcodeValueSlot(self.allocator, &lowered.lir_result, source_entry, source, source_symbol, &lowered.lir_result, slot);
            };
            try self.installExports(lowered, slot, exports, functions);
            try lir.ComptimeValueGuards.completeSuccessfulSlot(&lowered.lir_result, slot);
        }
    }

    /// Takes ownership of the frozen graph on success and failure.
    fn installExports(
        self: *StaticSlotEnvironment,
        lowered: *const lir.CheckedPipeline.LoweredProgram,
        slot: lir.LIR.StaticDataId,
        exports: []static_data_exports.StaticDataExport,
        functions: backend.StaticDataImageFunctionResolver,
    ) FinalizeError!void {
        errdefer static_data_exports.deinitStaticData(self.allocator, exports);
        var image = backend.StaticDataImage.initWithOptions(self.allocator, exports, self.image_options) catch |err| switch (err) {
            error.OutOfMemory => return error.OutOfMemory,
            else => finalizationInvariant("evaluated root export contains an invalid relocation"),
        };
        errdefer image.deinit();
        image.resolveFunctionRelocations(functions) catch |err| switch (err) {
            error.OutOfMemory => return error.OutOfMemory,
            else => finalizationInvariant("evaluated root export omitted an emitted function"),
        };
        const source = image.symbolAddress(exports[0].symbol_name) orelse finalizationInvariant("evaluated root export omitted its root symbol");
        const index = @backingInt(slot);
        const value_layout = lowered.lir_result.static_data_values.items[index].layout_idx;
        const size = lowered.lir_result.layouts.layoutSize(lowered.lir_result.layouts.getLayout(value_layout));
        const destination: [*]u8 = @ptrFromInt(self.addresses[index]);
        @memcpy(destination[0..size], @as([*]const u8, @ptrFromInt(source))[0..size]);
        try self.completed_roots.append(self.allocator, .{ .exports = exports, .image = image });
    }

    fn publishFailureOrigin(self: *StaticSlotEnvironment, module: lir.LIR.LoweringModuleId, producer: lir.LIR.ComptimeProducer, origin: lir.LIR.ComptimeFailureOrigin, lir_result: *const lir.Program.Result) Allocator.Error!void {
        try self.producer_origins.put(self.allocator, .{ .module = lir_result.loweringModules()[@backingInt(module)].bytes, .producer = producer }, origin);
    }

    /// `failed_at`, located where its producer failed when it is a read of a
    /// failed value whose producer published its origin.
    fn withProducerOrigin(self: *const StaticSlotEnvironment, failed_at: FailedAt) FailedAt {
        const value = switch (failed_at.meaning orelse return failed_at) {
            .failed_value => |value| value,
            .checked_error, .literal_rejection, .exhaustiveness => return failed_at,
        };
        const origin = self.producer_origins.get(.{ .module = value.module, .producer = value.producer }) orelse return failed_at;
        return .{ .meaning = failed_at.meaning, .region = origin.region, .loc = origin.loc };
    }

    fn publishFailure(
        self: *StaticSlotEnvironment,
        lowered: *const lir.CheckedPipeline.LoweredProgram,
        module: lir.LIR.LoweringModuleId,
        producer: lir.LIR.ComptimeProducer,
        failure: ?SlotFailure,
        functions: backend.StaticDataImageFunctionResolver,
    ) FinalizeError!void {
        const allocator = self.allocator;
        var next = self.publication.first(module, producer);
        while (next) |slot| {
            const index = @backingInt(slot);
            next = self.publication.next.get(index);
            const entry = lowered.lir_result.static_data_values.items[index];
            const root = entry.compile_time_root.?;
            if (root.role != .failure_message) continue;
            const metadata = root.role.failure_message;
            const size_align = lowered.lir_result.layouts.layoutSizeAlign(lowered.lir_result.layouts.getLayout(entry.layout_idx));
            const text = if (failure) |failed| failed.message else "";
            const large = !builtins.str.RocStr.fitsInSmallStr(text.len);
            const exports = try allocator.alloc(static_data_exports.StaticDataExport, if (large) 2 else 1);
            var count: usize = 0;
            var owned = true;
            errdefer if (owned) {
                for (exports[0..count]) |item| {
                    allocator.free(item.symbol_name);
                    allocator.free(item.bytes);
                    allocator.free(item.relocations);
                }
                allocator.free(exports);
            };
            const name = try LirProgram.staticDataSymbolName(allocator, slot);
            const bytes = allocator.alloc(u8, size_align.size) catch |err| {
                allocator.free(name);
                return err;
            };
            @memset(bytes, 0);
            exports[0] = .{ .symbol_name = name, .value_id = slot, .bytes = bytes, .alignment = @intCast(size_align.alignment.toByteUnits()), .is_exported = false };
            count = 1;
            bytes[metadata.failed_offset] = @backingInt(if (failure) |failed| failed.kind.recordKind() else lir.Program.ComptimeFailureKind.none);
            if (large) {
                const backing_name = try LirProgram.staticDataNodeSymbolName(allocator, @backingInt(slot), 1);
                const backing = allocator.alloc(u8, @sizeOf(usize) + text.len) catch |err| {
                    allocator.free(backing_name);
                    return err;
                };
                @memset(backing[0..@sizeOf(usize)], 0);
                @memcpy(backing[@sizeOf(usize)..], text);
                exports[1] = .{ .symbol_name = backing_name, .bytes = backing, .symbol_offset = @sizeOf(usize), .alignment = @alignOf(usize), .is_exported = false };
                count = 2;
                const relocations = try allocator.alloc(static_data_exports.StaticDataRelocation, 1);
                relocations[0] = .{ .offset = metadata.message_offset, .target_symbol_name = backing_name, .target = .{ .data_symbol = @fromBackingInt(@intCast(1)) } };
                exports[0].relocations = relocations;
                std.mem.writeInt(usize, bytes[metadata.message_offset + @offsetOf(builtins.str.RocStr, "length") ..][0..@sizeOf(usize)], text.len, builtin.cpu.arch.endian());
                std.mem.writeInt(usize, bytes[metadata.message_offset + @offsetOf(builtins.str.RocStr, "capacity_or_alloc_ptr") ..][0..@sizeOf(usize)], builtins.str.RocStr.encodeCapacity(text.len), builtin.cpu.arch.endian());
            } else {
                var str = builtins.str.RocStr.fromSliceSmall(text);
                @memcpy(bytes[metadata.message_offset..][0..@sizeOf(builtins.str.RocStr)], std.mem.asBytes(&str));
            }
            // Ownership transfers before installExports, including its error path.
            owned = false;
            try self.installExports(lowered, slot, exports, functions);
        }
    }

    fn freezeCompleted(self: *StaticSlotEnvironment) Allocator.Error!LirProgram.FrozenStaticData {
        var all = std.ArrayList(static_data_exports.StaticDataExport).empty;
        errdefer {
            for (all.items) |item| {
                self.allocator.free(item.symbol_name);
                self.allocator.free(item.bytes);
                for (item.relocations) |relocation| if (relocation.owns_target_symbol_name) self.allocator.free(relocation.target_symbol_name);
                self.allocator.free(item.relocations);
            }
            all.deinit(self.allocator);
        }
        var total = self.materialized.len;
        for (self.completed_roots.items) |root| total += root.exports.len - 1;
        try all.ensureTotalCapacity(self.allocator, total);
        const initial = try static_data_exports.cloneStaticData(self.allocator, self.materialized);
        defer self.allocator.free(initial);
        all.appendSliceAssumeCapacity(initial);
        for (self.completed_roots.items) |completed| {
            const cloned = try static_data_exports.cloneStaticData(self.allocator, completed.exports);
            defer self.allocator.free(cloned);
            const slot = cloned[0].value_id.?;
            const index: usize = @backingInt(self.export_positions.get(@backingInt(slot)) orelse finalizationInvariant("completed root had no allocated value slot"));
            const nested_start = all.items.len;
            for (cloned) |*item| for (@constCast(item.relocations)) |*relocation| {
                if (relocation.target == .data_symbol) {
                    const local = @backingInt(relocation.target.data_symbol);
                    relocation.target.data_symbol = @fromBackingInt(@intCast(if (local == 0) index else nested_start + local - 1));
                }
            };
            const old = all.items[index];
            self.allocator.free(old.symbol_name);
            self.allocator.free(old.bytes);
            for (old.relocations) |relocation| if (relocation.owns_target_symbol_name) self.allocator.free(relocation.target_symbol_name);
            self.allocator.free(old.relocations);
            all.items[index] = cloned[0];
            all.appendSliceAssumeCapacity(cloned[1..]);
        }
        return .{ .allocator = self.allocator, .exports = try static_data_exports.mergeIdenticalNodes(self.allocator, try all.toOwnedSlice(self.allocator)) };
    }

    fn deinit(self: *StaticSlotEnvironment) void {
        for (self.completed_roots.items) |*root| root.deinit(self.allocator);
        self.completed_roots.deinit(self.allocator);
        self.producer_origins.deinit(self.allocator);
        self.publication.deinit(self.allocator);
        self.export_positions.deinit(self.allocator);
        self.allocator.free(self.addresses);
        self.image.deinit();
        static_data_exports.deinitStaticData(self.allocator, self.materialized);
        self.* = undefined;
    }
};

/// Collect the current evaluation's reachable procedures, excluding linked units.
fn evaluationDemand(allocator: Allocator, result: *LirProgram.Result, roots: []const lir.LIR.LirProcSpecId, materialized: []LirProgram.StaticDataExport) Allocator.Error![]lir.LIR.LirProcSpecId {
    const proc_specs = result.store.getProcSpecs();
    // A worker another object defines is reached by symbol
    // (`LIR.LirProcSpec.linked`); nothing compiles it here.
    const demand = try lir.ReachableProcs.collectProcDemand(allocator, result, roots, materialized);
    var kept: usize = 0;
    for (demand) |proc_id| {
        if (proc_specs[@backingInt(proc_id)].linked) continue;
        demand[kept] = proc_id;
        kept += 1;
    }
    if (kept == demand.len) return demand;
    const trimmed = try allocator.dupe(lir.LIR.LirProcSpecId, demand[0..kept]);
    allocator.free(demand);
    return trimmed;
}

const DevProgram = struct {
    allocator: Allocator,
    slots: StaticSlotEnvironment,
    codegen: backend.HostLirCodeGen,
    /// Native data and symbols linked into the evaluation image.
    splice: backend.dev.HostSplice,
    executable: backend.ExecutableMemory,
    entry_offsets: collections.DenseMap(lir.LIR.LirProcSpecId, usize),
    /// What building the image read that only extracting its excerpts
    /// (`extractExcerpts`) reads again. A program built without
    /// `Options.keep_artifacts` frees it, with the code generator's copy of
    /// the code and the splice's carried data, as soon as the image is
    /// linked, rather than holding it while its roots run.
    extraction: ?Extraction,
    /// The bytes the program's erased callables reserve before their
    /// captures (`LirProgram.Result.erased_capture_prefix`).
    capture_prefix: u32,
    /// `allocator` as the program's running code reaches it. Its roots run
    /// on several threads at once, where their compile-time hosts
    /// allocate, so every such allocation takes this one
    /// lock and `allocator` need not be thread-safe.
    root_allocator: *ThreadSafeAllocator,
    /// The objects a linked program's code calls into.
    linked_images: ?*BoxyLinkedImages,
    image_selection: BoxyLinkedImages.Selection,
    /// The compiled procedure at each code address, once a function value
    /// has been read (`procedureAt`). Procedures sharing one address are
    /// listed as the first of them.
    procedures_by_address: ?std.AutoHashMapUnmanaged(usize, lir.LIR.LirProcSpecId) = null,
    /// The program's LIR, whose source file table locations index.
    lir_store: *const lir.LirStore,
    /// The program's lowering, whose module table reads the modules failure
    /// meanings name (`lir.Program.Result.meaningByCheckedKey`).
    lir_result: *const lir.Program.Result,

    const Extraction = struct {
        /// The string literals the procedures were compiled against.
        static_strings: backend.StaticStringData.Table,
        /// The compiled procedures' fragments, which the splice's carried
        /// data borrows.
        fragments: NativeProcCompiler.Retained,
    };

    fn init(allocator: Allocator, modules: lir.CheckedPipeline.CheckedModuleSet, lowered: *lir.CheckedPipeline.LoweredProgram, options: Options) FinalizeError!DevProgram {
        const static_data_started_ns = if (options.timing) |timing| timing.start() else 0;
        var static_strings = try backend.StaticStringData.build(allocator, &lowered.lir_result.store, backend.dev.LirCodeGenMod.host_lir_codegen_target);
        errdefer static_strings.deinit();

        // The program's static data is placed in the image, after its code,
        // where the code reaches it as object code reaches data.
        const materialized = try StaticSlotEnvironment.materialize(allocator, modules, lowered, backend.dev.LirCodeGenMod.host_lir_codegen_target);
        var materialized_owned = true;
        errdefer if (materialized_owned) static_data_exports.deinitStaticData(allocator, materialized);
        var static_layout = backend.StaticDataImage.Layout.plan(allocator, materialized, .{}) catch |err| return StaticSlotEnvironment.staticImageError(err);
        var layout_owned = true;
        errdefer if (layout_owned) static_layout.deinit(allocator);
        if (options.timing) |timing| timing.finish(static_data_started_ns, .static_data);

        const code_generation_started_ns = if (options.timing) |timing| timing.start() else 0;
        // Compile-time code runs in this process, so it is generated for the CPU
        // of the machine compiling, not for the CPU the program is compiled for.
        var codegen = try backend.HostLirCodeGen.initWithCapturePrefix(
            allocator,
            &lowered.lir_result.store,
            &lowered.lir_result.layouts,
            static_strings.view(),
            lowered.lir_result.erased_capture_prefix,
            roc_target.host_cpu.level(),
        );
        errdefer codegen.deinit();
        // A dev object program's procedures compile exactly as a dev build's
        // object code does, so the code evaluation runs is the code a build
        // links; this image links it into the compiler's own process.
        codegen.generation_mode = .object_file;
        try codegen.setStaticDataSymbols(materialized);
        const const_root_count = lowered.lir_result.const_roots.items.len;
        const evaluation_roots = try allocator.alloc(lir.LIR.LirProcSpecId, const_root_count + lowered.lir_result.literal_roots.items.len);
        defer allocator.free(evaluation_roots);
        for (lowered.lir_result.const_roots.items, evaluation_roots[0..const_root_count]) |root, *proc| proc.* = root.proc;
        for (lowered.lir_result.literal_roots.items, evaluation_roots[const_root_count..]) |root, *proc| proc.* = root.proc;
        const evaluation_demand = try evaluationDemand(allocator, &lowered.lir_result, evaluation_roots, materialized);
        defer allocator.free(evaluation_demand);
        var splice = backend.dev.HostSplice.init(allocator);
        errdefer splice.deinit();
        splice.reserveStaticData(&static_layout);
        if (options.boxy_linked_images) |images| splice.external = .{ .context = images, .resolve = BoxyLinkedImages.external };
        const static_rc_helpers = try static_data_exports.collectEvaluationRcHelpers(allocator, materialized, lowered.lir_result.erased_fns.items);
        defer allocator.free(static_rc_helpers);
        const procedures_started = Timing.startStep(options.timing);
        var artifacts = try compileProcedures(allocator, &codegen, evaluation_demand, static_rc_helpers, options);
        Timing.finishStep(options.timing, procedures_started, .procedure_codegen);
        errdefer artifacts.deinit();
        // Prepared fragments own their carried strings. The splice borrows
        // those bytes until image placement completes.
        const carried_data = try artifacts.dataItems(allocator);
        defer allocator.free(carried_data);
        try splice.addDataItems(carried_data);

        // The evaluator calls each root through its own in-process entry
        // wrapper.
        codegen.generation_mode = .native_execution;

        const entry_wrappers_started = Timing.startStep(options.timing);
        var entry_offsets = collections.DenseMap(lir.LIR.LirProcSpecId, usize).init(allocator);
        errdefer entry_offsets.deinit();
        for (lowered.lir_result.const_roots.items, 0..) |root, index| {
            if (entry_offsets.get(root.proc) != null) continue;
            var name_buf: [64]u8 = undefined;
            const symbol_name = std.fmt.bufPrint(&name_buf, "roc_ctfe_root_{d}", .{index}) catch unreachable; // a 14-byte prefix plus at most 20 usize digits fits in 64 bytes
            const entrypoint = try codegen.generateEntrypointWrapper(symbol_name, root.proc, &.{}, root.ret_layout);
            try entry_offsets.put(root.proc, entrypoint.offset);
        }
        for (lowered.lir_result.literal_roots.items, 0..) |root, index| {
            if (entry_offsets.get(root.proc) != null) continue;
            var name_buf: [64]u8 = undefined;
            const symbol_name = std.fmt.bufPrint(&name_buf, "roc_ctfe_literal_root_{d}", .{index}) catch unreachable; // a 22-byte prefix plus at most 20 usize digits fits in 64 bytes
            const entrypoint = try codegen.generateEntrypointWrapper(symbol_name, root.proc, &.{}, root.ret_layout);
            try entry_offsets.put(root.proc, entrypoint.offset);
        }
        Timing.finishStep(options.timing, entry_wrappers_started, .entry_wrappers);
        const image_selection_started = Timing.startStep(options.timing);
        var image_selection: BoxyLinkedImages.Selection = .{};
        errdefer image_selection.deinit(allocator);
        if (options.boxy_linked_images) |images| {
            const references = try splice.externalReferences(&codegen, materialized);
            defer allocator.free(references);
            image_selection = try images.select(allocator, references, lowered.boxy_functions != null, options.timing);
        }
        Timing.finishStep(options.timing, image_selection_started, .image_selection);
        const splice_started = Timing.startStep(options.timing);
        try splice.generateHostedStubs(&codegen);
        try codegen.finishImage();
        var executable = splice.link(&codegen) catch |err| switch (err) {
            error.OutOfMemory => return error.OutOfMemory,
            error.MappingFailed => return error.MmapFailed,
            error.UnresolvedSymbol => spliceInvariant(&splice, "compile-time code names a symbol the compile-time evaluator cannot bind"),
            error.InvalidRelocation => spliceInvariant(&splice, "compile-time code carries a relocation the compile-time evaluator cannot patch"),
        };
        errdefer executable.deinit();
        Timing.finishStep(options.timing, splice_started, .host_splice);
        const placement_started = Timing.startStep(options.timing);
        layout_owned = false;
        const static_image = static_layout.place(allocator, splice.staticDataMemory(&executable)) catch |err| return StaticSlotEnvironment.staticImageError(err);
        materialized_owned = false;
        var slots = try StaticSlotEnvironment.initInImage(allocator, lowered, materialized, static_image, .{});
        errdefer slots.deinit();

        const StaticFunctionResolver = struct {
            codegen: *const backend.HostLirCodeGen,
            executable: *const backend.ExecutableMemory,
            images: ?*BoxyLinkedImages,

            fn resolve(raw: ?*anyopaque, relocation: backend.StaticDataRelocation) ?usize {
                const self: *@This() = @ptrCast(@alignCast(raw.?));
                if (relocation.rc_helper) |helper| {
                    const offset = self.codegen.compiledStaticDataRcHelperOffset(helper) orelse return null;
                    return @intFromPtr(self.executable.codePtr() + offset);
                }
                if (relocation.callable_capture_offset == .none) return null;
                const proc_id = relocation.procedure.get() orelse return null;
                if (self.codegen.compiledProcSymbol(proc_id)) |compiled| return @intFromPtr(self.executable.codePtr() + compiled.code_start);
                // A worker another object defines.
                const images = self.images orelse return null;
                return images.lookup(relocation.target_symbol_name);
            }
        };
        var static_function_resolver = StaticFunctionResolver{
            .codegen = &codegen,
            .executable = &executable,
            .images = options.boxy_linked_images,
        };
        slots.image.resolveFunctionRelocations(.{
            .context = @ptrCast(&static_function_resolver),
            .resolve = StaticFunctionResolver.resolve,
        }) catch |err| switch (err) {
            error.OutOfMemory => return error.OutOfMemory,
            error.DuplicateStaticDataSymbol,
            error.InvalidStaticDataAlignment,
            error.InvalidStaticDataRelocation,
            error.MissingStaticDataSymbol,
            error.UnresolvedStaticFunction,
            => finalizationInvariant("compile-time static data referenced an unresolved generated function"),
        };
        Timing.finishStep(options.timing, placement_started, .static_placement);
        if (options.timing) |timing| timing.finish(code_generation_started_ns, .code_generation);

        const root_allocator = try allocator.create(ThreadSafeAllocator);
        errdefer allocator.destroy(root_allocator);
        root_allocator.* = ThreadSafeAllocator.init(allocator);

        // The linked image holds its own copy of the code and carried data.
        var extraction: ?Extraction = .{ .static_strings = static_strings, .fragments = artifacts };
        if (!options.keep_artifacts) {
            codegen.releaseLinkedCode();
            codegen.static_strings = .{};
            splice.releaseCarriedData();
            artifacts.deinit();
            static_strings.deinit();
            extraction = null;
        }

        return .{
            .allocator = allocator,
            .slots = slots,
            .codegen = codegen,
            .splice = splice,
            .executable = executable,
            .entry_offsets = entry_offsets,
            .extraction = extraction,
            .capture_prefix = lowered.lir_result.erased_capture_prefix,
            .root_allocator = root_allocator,
            .linked_images = options.boxy_linked_images,
            .image_selection = image_selection,
            .lir_store = &lowered.lir_result.store,
            .lir_result = &lowered.lir_result,
        };
    }

    fn compileProcedures(allocator: Allocator, codegen: *backend.HostLirCodeGen, demand: []const lir.LIR.LirProcSpecId, static_helpers: []const @import("layout").RcHelperKey, options: Options) Allocator.Error!NativeProcCompiler.Retained {
        var metrics: NativeProcCompiler.Metrics = .{};
        const artifacts = try NativeProcCompiler.run(backend.HostLirCodeGen, allocator, codegen, demand, .{
            .target = backend.dev.LirCodeGenMod.host_lir_codegen_target,
            .executor = options.post_check_executor,
            .static_helpers = static_helpers,
            .metrics_out = &metrics,
        });
        if (options.timing) |timing| timing.addNativeEmission(metrics);
        return artifacts;
    }

    /// The program's own procedure whose code starts at `address`.
    fn procedureAt(self: *DevProgram, address: usize) Allocator.Error!?lir.LIR.LirProcSpecId {
        if (self.procedures_by_address == null) {
            const base_address = @intFromPtr(self.executable.codePtr());
            var procedures: std.AutoHashMapUnmanaged(usize, lir.LIR.LirProcSpecId) = .empty;
            errdefer procedures.deinit(self.allocator);
            for (self.codegen.store.getProcSpecs(), 0..) |_, index| {
                const proc: lir.LIR.LirProcSpecId = @fromBackingInt(@intCast(index));
                const symbol = self.codegen.compiledProcSymbol(proc) orelse continue;
                const entry = try procedures.getOrPut(self.allocator, base_address + symbol.code_start);
                if (!entry.found_existing) entry.value_ptr.* = proc;
            }
            self.procedures_by_address = procedures;
        }
        return self.procedures_by_address.?.get(address);
    }

    /// Where the captures of the callable at `data_ptr` start: after the
    /// program's capture prefix.
    fn capturesOf(self: *const DevProgram, data_ptr: [*]u8) [*]u8 {
        return builtins.erased_callable.capturePtr(data_ptr) + self.capture_prefix;
    }

    fn resolveCallable(raw: ?*anyopaque, data_ptr: [*]u8) (Allocator.Error || error{RuntimeError})!NativeRootExport.CallableResolution {
        const self: *DevProgram = @ptrCast(@alignCast(raw.?));
        const proc = try self.procedureAt(@intFromPtr(builtins.erased_callable.payloadPtr(data_ptr).callable_fn_ptr)) orelse
            finalizationInvariant("native callable omitted its emitted procedure identity");
        return .{ .proc = proc, .capture_ptr = self.capturesOf(data_ptr) };
    }

    /// The function value at `data_ptr` as its constant stores it: one of the
    /// program's procedures, or a worker an object it links defines.
    fn resolveStoredCallable(raw: ?*anyopaque, data_ptr: [*]u8) (Allocator.Error || error{RuntimeError})!ConstStoreWriter.ErasedCallableResolution {
        const self: *DevProgram = @ptrCast(@alignCast(raw.?));
        const address = @intFromPtr(builtins.erased_callable.payloadPtr(data_ptr).callable_fn_ptr);
        if (try self.procedureAt(address)) |proc| return .{ .proc = proc, .capture_ptr = self.capturesOf(data_ptr) };
        if (self.linked_images) |images| if (images.originAt(address)) |origin| switch (origin.what) {
            .function => |identity| return .{
                .external = .{ .owner = origin.owner, .identity = identity },
                .capture_ptr = self.capturesOf(data_ptr),
            },
            .data => finalizationInvariant("a function value's code is at a type table's address"),
        };
        finalizationInvariant("dev backend erased callable result did not map to a compiled proc");
    }

    fn resolveFrozenFunction(raw: ?*anyopaque, relocation: backend.StaticDataRelocation) ?usize {
        const self: *DevProgram = @ptrCast(@alignCast(raw.?));
        const base_address = @intFromPtr(self.executable.codePtr());
        if (relocation.rc_helper) |helper| return base_address + (self.codegen.compiledStaticDataRcHelperOffset(helper) orelse return null);
        const proc = relocation.procedure.get() orelse return null;
        return base_address + (self.codegen.compiledProcSymbol(proc) orelse return null).code_start;
    }

    fn publishRoot(self: *DevProgram, lowered: *lir.CheckedPipeline.LoweredProgram, module: lir.LIR.LoweringModuleId, producer: lir.LIR.ComptimeProducer, shape: LirProgram.RootShape, value: @import("value.zig").Value, stored: ?check.ConstStore.ConstImageView) FinalizeError!void {
        try self.slots.publishRoot(lowered, module, producer, shape, value, stored, .{ .context = self, .resolve = resolveCallable }, .{ .context = self, .resolve = resolveFrozenFunction });
    }
    fn publishFailure(self: *DevProgram, lowered: *const lir.CheckedPipeline.LoweredProgram, module: lir.LIR.LoweringModuleId, producer: lir.LIR.ComptimeProducer, failure: ?SlotFailure) FinalizeError!void {
        try self.slots.publishFailure(lowered, module, producer, failure, .{ .context = self, .resolve = resolveFrozenFunction });
    }
    fn failureCodeView(self: *const DevProgram) CompileTimeHost.CodeView {
        return .{ .context = self, .classify = classifyCall };
    }

    /// Signal-safe: both line tables and the selected images are immutable
    /// for this run. File identity translation is deferred until reporting.
    fn classifyCall(raw: *const anyopaque, return_address: usize) CompileTimeHost.CallLocation {
        const self: *const DevProgram = @ptrCast(@alignCast(raw));
        if (return_address == 0) return .outside;
        const address = return_address - 1;
        const code = self.executable.generatedCode();
        const start = @intFromPtr(code.ptr);
        if (address >= start and address - start < code.len) {
            const line = self.codegen.lineEntryAt(address - start) orelse return .generated;
            return if (line.loc.hasLocation() and !line.region.isEmpty()) .source else .generated;
        }
        const image = self.image_selection.codeAt(address) orelse return .outside;
        const line = image.locations.lineEntryAt(image.offset) orelse return .generated;
        return if (line.loc.hasLocation() and !line.region.isEmpty()) .source else .generated;
    }

    /// Where a failure the host located in this program's generated code
    /// or a loaded object's happened. It is reported at the innermost
    /// statement with a source region among those of the generated calls
    /// enclosing it, with the meaning of the call it came out of.
    fn failedAt(self: *const DevProgram, point: ?CompileTimeHost.FailurePoint) FailedAt {
        const known = point orelse return .{};
        var failed_at = FailedAt{};
        if (known.innermost) |address| {
            if (self.failureMeaningAt(address)) |meaning| failed_at.meaning = self.lir_result.meaningByCheckedKey(meaning);
        }
        const statement = if (known.source) |address| self.statementAt(address - 1) else null;
        if (statement) |line| {
            failed_at.region = line.region;
            failed_at.loc = line.loc;
        }
        return self.slots.withProducerOrigin(failed_at);
    }

    fn failureMeaningAt(self: *const DevProgram, return_address: usize) ?lir.LIR.FailureMeaning {
        if (self.image_selection.codeAt(return_address - 1)) |at| return at.locations.failureMeaningAt(at.offset + 1);
        return self.codegen.failureMeaningAt(return_address - @intFromPtr(self.executable.codePtr()));
    }

    /// The statement whose code holds `address`, its location in terms of
    /// this program's source file table.
    fn statementAt(self: *const DevProgram, address: usize) ?backend.dev.LirCodeGenMod.LineEntry {
        if (self.image_selection.codeAt(address)) |at| {
            const line = at.locations.lineEntryAt(at.offset) orelse return null;
            if (line.region.isEmpty() or !line.loc.hasLocation()) return null;
            const identity = at.locations.sourceFile(line.loc.fileIndex()).module_identity;
            var loc = line.loc;
            loc.file = .some(self.sourceFileOf(identity));
            return .{ .offset = line.offset, .loc = loc, .region = line.region };
        }
        const line = self.codegen.lineEntryAt(address - @intFromPtr(self.executable.codePtr())) orelse return null;
        if (line.region.isEmpty() or !line.loc.hasLocation()) return null;
        return line;
    }

    /// This program's source file table entry of a module that has an object
    /// it runs: such a program has a view of every one.
    fn sourceFileOf(self: *const DevProgram, identity: [32]u8) u32 {
        for (0..self.lir_store.sourceFileCount()) |file| {
            if (base.byte_encoding.digestsEql(&self.lir_store.sourceFileModuleIdentity(@intCast(file)), &identity)) return @intCast(file);
        }
        finalizationInvariant("a loaded object's module is not in its program's source file table");
    }

    fn freezeCompleted(self: *DevProgram) Allocator.Error!LirProgram.FrozenStaticData {
        return self.slots.freezeCompleted();
    }

    /// The image's native excerpts, carrying the completed
    /// values it reads. Its procedures are a dev build's object code, so a
    /// build splices them as its own.
    fn extractExcerpts(self: *DevProgram, lowered: *const lir.CheckedPipeline.LoweredProgram) Allocator.Error!backend.dev.CodeExcerpt.Set {
        const kept = &self.extraction.?; // only a program built with `keep_artifacts` is extracted
        const frozen = lowered.frozen_static_data orelse finalizationInvariant("compile-time stage froze no completed values");
        return backend.dev.CodeExcerpt.extract(
            backend.HostLirCodeGen,
            self.allocator,
            &self.codegen,
            lowered.lir_result.store.getProcSpecs(),
            &lowered.lir_result.layouts,
            kept.static_strings.exports,
            frozen.exports,
            self.splice.data.items,
        ) catch |err| switch (err) {
            error.OutOfMemory => return error.OutOfMemory,
            error.NestedCodeRegion, error.UncoveredCode, error.DanglingReference, error.UnsupportedRelocation => finalizationInvariant("compile-time image could not be lifted into artifacts"),
        };
    }

    fn deinit(self: *DevProgram) void {
        self.image_selection.deinit(self.allocator);
        self.allocator.destroy(self.root_allocator);
        self.entry_offsets.deinit();
        if (self.procedures_by_address) |*procedures| procedures.deinit(self.allocator);
        self.executable.deinit();
        self.splice.deinit();
        self.codegen.deinit();
        if (self.extraction) |*kept| kept.fragments.deinit();
        self.slots.deinit();
        if (self.extraction) |*kept| kept.static_strings.deinit();
        self.* = undefined;
    }
};

/// Execute borrowed LIR; the compilation owner retains the lowered program.
fn evalProgramRoots(
    allocator: Allocator,
    module: *checked.CheckedModuleArtifact,
    requests: []const checked.RootRequest,
    root_ids: []const checked.ComptimeRootId,
    state: *RootCompletionState,
    problem_store: ?*check.problem.Store,
    owners: *const ModuleOwners,
    options: Options,
    lowered: *lir.CheckedPipeline.LoweredProgram,
    const_roots: []const LirProgram.ConstRootPlan,
    program: anytype,
) FinalizeError!bool {
    if (@TypeOf(program) == *DevProgram) return evalDevProgramRoots(allocator, module, requests, root_ids, state, problem_store, owners, options, lowered, const_roots, program);
    if (@TypeOf(program) == *InterpreterProgram) return evalInterpreterProgramRoots(allocator, module, requests, root_ids, state, problem_store, owners, options, lowered, const_roots, program);
    @compileError("compile-time evaluation owner must be explicit native or interpreter program");
}

fn evalDevProgramRoots(
    allocator: Allocator,
    module: *checked.CheckedModuleArtifact,
    requests: []const checked.RootRequest,
    root_ids: []const checked.ComptimeRootId,
    state: *RootCompletionState,
    problem_store: ?*check.problem.Store,
    owners: *const ModuleOwners,
    options: Options,
    lowered: *lir.CheckedPipeline.LoweredProgram,
    const_roots: []const LirProgram.ConstRootPlan,
    native: *DevProgram,
) FinalizeError!bool {
    const host_allocator = native.root_allocator.allocator();

    const job_setup_started = Timing.startStep(options.timing);
    var jobs = try allocator.alloc(DevRootJob, const_roots.len);
    var jobs_len: usize = 0;
    {
        errdefer {
            for (jobs[0..jobs_len]) |*job| job.deinit(allocator);
            allocator.free(jobs);
        }

        for (const_roots, 0..) |root, i| {
            if (!std.meta.eql(root.request, requests[i])) {
                finalizationInvariant("LIR lowering changed compile-time root request order");
            }

            const entry_offset = native.entry_offsets.get(root.proc) orelse
                finalizationInvariant("native program omitted a requested compile-time entry wrapper");

            const size_align = lowered.lir_result.layouts.layoutSizeAlign(lowered.lir_result.layouts.getLayout(root.ret_layout));
            const ret_buf = try allocator.alignedAlloc(u8, collections.max_roc_alignment, @max(size_align.size, 1));
            errdefer allocator.free(ret_buf);
            @memset(ret_buf, 0);

            const root_id = root_ids[i];
            const compile_time_root = module.compile_time_roots.root(root_id);

            jobs[i] = .{
                .root = root,
                .root_id = root_id,
                .compile_time_root = compile_time_root,
                .entry_offset = entry_offset,
                .ret_buf = ret_buf,
                .host = CompileTimeHost.init(host_allocator),
                .module = module,
            };
            jobs[i].host.code = native.failureCodeView();
            jobs[i].host.timing_io = if (options.timing) |timing| timing.std_io else null;
            jobs_len += 1;
        }
    }
    Timing.finishStep(options.timing, job_setup_started, .root_job_setup);
    defer {
        for (jobs[0..jobs_len]) |*job| job.deinit(allocator);
        allocator.free(jobs);
    }

    const execution_started_ns = if (options.timing) |timing| timing.start() else 0;
    const progress = options.dev_progress orelse finalizationInvariant("compile-time evaluation ran roots outside a session's progress reporter");
    var batch: DevProgressReporter.Batch = .{ .jobs = jobs[0..jobs_len] };
    const watched = try progress.beginBatch(&batch);
    defer progress.endBatch(&batch);
    var run_context = DevRunContext{
        .program = native,
        .jobs = jobs[0..jobs_len],
        .std_io = options.std_io,
        .progress_reporter = if (watched) progress else null,
    };
    const max_threads = if (options.max_threads == 0)
        0
    else
        @max(options.max_threads, 1);
    if (max_threads == 1) {
        for (0..jobs_len) |index| devRootWorker(host_allocator, &run_context, index);
    } else if (options.post_check_executor) |executor| {
        // The coordinator's persistent lanes run the batch, so no threads are
        // spawned per batch.
        const RootTask = struct {
            context: *DevRunContext,
            host_allocator: Allocator,
            index: usize,
            fn run(ptr: *anyopaque, _: base.post_check_task_executor.Worker) ?*anyopaque {
                const self: *@This() = @ptrCast(@alignCast(ptr));
                devRootWorker(self.host_allocator, self.context, self.index);
                return null;
            }
        };
        const root_tasks = try allocator.alloc(RootTask, jobs_len);
        defer allocator.free(root_tasks);
        const tasks = try allocator.alloc(base.post_check_task_executor.Task, jobs_len);
        defer allocator.free(tasks);
        const completions = try allocator.alloc(base.post_check_task_executor.Completion, jobs_len);
        defer allocator.free(completions);
        for (root_tasks, tasks, 0..) |*root_task, *task, index| {
            root_task.* = .{ .context = &run_context, .host_allocator = host_allocator, .index = index };
            task.* = .{ .id = index, .context = root_task, .run = RootTask.run };
        }
        try executor.run(tasks, completions);
    } else {
        try base.parallel.process(
            DevRunContext,
            &run_context,
            devRootWorker,
            host_allocator,
            jobs_len,
            .{
                .max_threads = max_threads,
                .use_per_thread_arenas = false,
            },
        );
    }
    progress.endBatch(&batch);
    if (options.timing) |timing| {
        timing.finishExecution(execution_started_ns);
    }

    if (run_context.had_oom.load(.acquire)) return error.OutOfMemory;

    if (options.store_lock) |lock| lock.lockUncancelable(options.std_io.?);
    defer if (options.store_lock) |lock| lock.unlock(options.std_io.?);
    const store_results_started_ns = if (options.timing) |timing| timing.start() else 0;
    if (lowered.boxy_functions) |retained| {
        if (native.linked_images) |images| retained.metadata = .{ .context = images, .get = BoxyLinkedImages.metadataFor, .dataAt = BoxyLinkedImages.dataAt };
    }
    var writer = rootWriter(allocator, module, lowered, .{ .context = native, .resolve = DevProgram.resolveStoredCallable });
    defer writer.deinit();

    var had_problem = false;
    for (jobs[0..jobs_len]) |*job| {
        if (options.retry) |retry| {
            if (job.result == .crashed and try retry.holds(native.failedAt(job.host.failure).meaning)) continue;
        }
        const payload: checked.CompileTimeRootPayload = switch (job.result) {
            .pending => finalizationInvariant("dev backend compile-time root was not evaluated"),
            .host_oom => return error.OutOfMemory,
            .crashed => crashed: {
                const message = job.host.crashMessage() orelse "Roc crashed";
                const failed_at = native.failedAt(job.host.failure);
                if (exhaustivenessFailure(failed_at.meaning)) |failure| break :crashed try devComptimeExhaustivenessRootPayload(
                    problem_store,
                    owners,
                    job.root.owner,
                    module,
                    job.compile_time_root,
                    &lowered.lir_result,
                    job.root.proc,
                    failure,
                    message,
                    job.root.request,
                    &had_problem,
                );
                break :crashed try devCrashedRootPayload(
                    problem_store,
                    module,
                    job.compile_time_root,
                    job.root.request,
                    message,
                    failed_at,
                    owners,
                    &lowered.lir_result,
                    &had_problem,
                );
            },
            .success => try storeRootValue(&writer, job.root, job.compile_time_root, .{ .ptr = job.ret_buf.ptr }),
        };

        const failure_message: ?[]const u8 = switch (job.result) {
            .success => null,
            .crashed => job.host.crashMessage() orelse "Roc crashed",
            .pending, .host_oom => unreachable, // the payload switch above rejected or returned for these results
        };
        // A function value has no slot form: a reader of this root runs
        // again once its value is stored (`ModuleEvaluation.startFunctions`).
        const publishes = options.publish_shared_slots and (failure_message != null or (try writer.planFunctionStrategy(job.root.plan)) != .boxy);
        if (publishes and failure_message == null) try native.publishRoot(lowered, job.root.owner, .{ .checked = job.root_id }, job.root.shape(), .{ .ptr = job.ret_buf.ptr }, storedAtRootLayout(module, job.root, &lowered.lir_result, payload));
        if (options.publish_shared_slots and failure_message != null) {
            const failed_at = native.failedAt(job.host.failure);
            try native.slots.publishFailureOrigin(job.root.owner, .{ .checked = job.root_id }, .{ .loc = failed_at.loc, .region = failed_at.region }, &lowered.lir_result);
        }
        if (publishes) try native.publishFailure(lowered, job.root.owner, .{ .checked = job.root_id }, if (failure_message) |message| .{ .message = message, .kind = RootFailure.ofPayload(module, payload) } else null);

        if (try reportDevHostEvents(allocator, options, problem_store, module, job.compile_time_root, native, &lowered.lir_result.store, job.host.events.items)) {
            had_problem = true;
        }

        try completeRoot(module, &writer, state, job.root, job.root_id, job.compile_time_root, payload);
    }
    if (options.timing) |timing| timing.finish(store_results_started_ns, .store_results);

    return had_problem;
}

/// One compile-time root's entry wrapper, called on the evaluation stack.
const DevRootCall = struct {
    host: *CompileTimeHost,
    executable: *const backend.ExecutableMemory,
    entry_offset: usize,
    ret: [*]u8,

    fn call(self: *DevRootCall) void {
        // Failure points are walked from the failing frame up to this one,
        // which is the generated code's entry on the evaluation stack.
        self.host.entry_frame = @frameAddress();
        self.executable.callRocABIAt(self.entry_offset, @ptrCast(self.ret), null);
    }
};

fn devRootWorker(_: Allocator, context: *DevRunContext, item_id: usize) void {
    base.dev_diagnostics.countTestWork(.ctfe_execution, 1);
    const job = &context.jobs[item_id];
    job.host.resetForRun();
    job.start_ms.store(if (context.std_io) |io| nowMs(io) else 0, .release);
    job.last_progress_ms.store(0, .release);
    job.progress.store(@backingInt(DevRootProgressState.running), .release);
    if (context.progress_reporter) |progress| progress.rootStarted();

    var root_call: DevRootCall = .{ .host = &job.host, .executable = &context.program.executable, .entry_offset = job.entry_offset, .ret = job.ret_buf.ptr };
    var crash_boundary = job.host.enterCrashBoundary();
    const entered = builtins.in_process_host.enter(job.host.ops(), null);
    const ran = crash_boundary.run(DevRootCall, &root_call, DevRootCall.call);
    builtins.in_process_host.leave(entered);
    crash_boundary.deinit();

    job.result = if (ran) |_| switch (job.host.termination) {
        .returned => .success,
        .crashed => .crashed,
        .host_oom => blk: {
            context.had_oom.store(true, .release);
            break :blk .host_oom;
        },
    } else |err| switch (err) {
        error.OutOfMemory => blk: {
            context.had_oom.store(true, .release);
            break :blk .host_oom;
        },
    };
    job.progress.store(@backingInt(DevRootProgressState.done), .release);
}

fn nowNs(io: std.Io) i64 {
    return @intCast(@max(0, std.Io.Timestamp.now(io, .awake).nanoseconds));
}

fn nowMs(io: std.Io) ProgressMillis {
    const ns: u64 = @intCast(nowNs(io));
    return @truncate(ns / std.time.ns_per_ms);
}

fn elapsedMs(now: ProgressMillis, since: ProgressMillis) ?ProgressMillis {
    if (since == 0 or now < since) return null;
    return now - since;
}

fn msUntilElapsed(now: ProgressMillis, since: ProgressMillis, target: ProgressMillis) ProgressMillis {
    if (since == 0) return target;
    if (now < since) return saturatingAddMs(since - now, target);
    const elapsed = now - since;
    return if (elapsed < target) target - elapsed else 0;
}

fn saturatingAddMs(a: ProgressMillis, b: ProgressMillis) ProgressMillis {
    return std.math.add(ProgressMillis, a, b) catch std.math.maxInt(ProgressMillis);
}

fn progressDurationMs(ns: u64) ProgressMillis {
    const ms = ns / std.time.ns_per_ms;
    return @intCast(@min(ms, std.math.maxInt(ProgressMillis)));
}

fn spinnerByte(tick: usize) u8 {
    const frames = "|/-\\";
    return frames[tick % frames.len];
}

const dev_root_snippet_max_bytes = 96;

/// Where a compile-time root's source starts, and the text of that line.
const DevRootLocation = struct {
    module_name: []const u8,
    line_text: []const u8,
    line: u32,
    column: u32,
};

fn devRootLocation(module: *const checked.CheckedModuleArtifact, root: checked.CompileTimeRoot) DevRootLocation {
    const env = module.moduleEnvConst();
    const region = devRootSourceRegion(module, root);
    const info = env.calcRegionInfo(region);
    const source = env.getSourceAll();
    const line_starts = env.getLineStartsAll();
    // A staged default app's roots are the user's code, so name the user's line.
    const user_line_idx = if (env.staged_source_map) |map|
        map.userLineIdx(info.start_line_idx, region.start.offset) orelse info.start_line_idx
    else
        info.start_line_idx;
    return .{
        .module_name = env.module_name,
        .line_text = base.RegionInfo.getLineText(source, line_starts, info.start_line_idx, info.start_line_idx),
        .line = user_line_idx + 1,
        .column = info.start_col_idx + 1,
    };
}

fn devRootLabel(
    allocator: Allocator,
    module: *const checked.CheckedModuleArtifact,
    root: checked.CompileTimeRoot,
) Allocator.Error!DevRootLabel {
    const location = devRootLocation(module, root);
    return .{
        .module_name = location.module_name,
        .snippet = try truncateSnippet(allocator, location.line_text, dev_root_snippet_max_bytes),
        .line = location.line,
        .column = location.column,
    };
}

fn devRootSourceRegion(
    module: *const checked.CheckedModuleArtifact,
    root: checked.CompileTimeRoot,
) base.Region {
    const env = module.moduleEnvConst();
    return switch (root.source) {
        .def => |def_idx| blk: {
            const def = env.store.getDef(def_idx);
            break :blk env.store.getPatternRegion(def.pattern);
        },
        .expr => |expr_idx| env.store.getExprRegion(expr_idx),
        .statement => |stmt_idx| env.store.getStatementRegion(stmt_idx),
        .hoisted => |hoisted| env.store.getExprRegion(hoisted.expr),
        .literal => |literal| literalSourceRegion(module, literal.node()),
        .literal_argument => |owner| env.store.getExprRegion(owner),
        .required_binding => rootBodySourceRegion(module, root),
    };
}

/// The source region of a compile-time root's body: its expression's; for a
/// literal conversion root, its literal's; for a literal argument root, its
/// edge owner's; or, for a hoisted pattern root,
/// its binding pattern's when the root rejects that binder, and otherwise the
/// pattern's it matches.
fn rootBodySourceRegion(
    module: *const checked.CheckedModuleArtifact,
    root: checked.CompileTimeRoot,
) base.Region {
    const store = &module.moduleEnvConst().store;
    if (root.literalNode()) |literal| return literalSourceRegion(module, literal.node());
    if (root.source == .literal_argument) return store.getExprRegion(root.source.literal_argument);
    const body = root.hoisted_body orelse return store.getExprRegion(root.rootExpr());
    return switch (body) {
        .expr, .valueless_binding => store.getExprRegion(root.rootExpr()),
        .pattern_error => store.getPatternRegion(root.pattern.get() orelse finalizationInvariant("pattern-error hoisted root had no binding pattern")),
        .pattern_extraction => |extraction| store.getPatternRegion(extraction.scrutinee_pattern),
        .pattern_validation => |validation| store.getPatternRegion(validation.scrutinee_pattern),
    };
}

/// The source a compile-time root evaluates, in its module.
const RootSource = struct {
    /// The root's `rootBodySourceRegion`, where a failure without a place in
    /// this module's source is reported.
    body: base.Region,
    /// The expression the root evaluates. For a hoisted pattern root this is
    /// the expression its pattern matches, which lies outside `body`.
    evaluated: base.Region,

    fn of(module: *const checked.CheckedModuleArtifact, root: checked.CompileTimeRoot) RootSource {
        const body = rootBodySourceRegion(module, root);
        const hoisted_body = root.hoisted_body orelse return .single(body);
        return switch (hoisted_body) {
            .expr, .valueless_binding, .pattern_error => .single(body),
            .pattern_extraction, .pattern_validation => .{
                .body = body,
                .evaluated = module.moduleEnvConst().store.getExprRegion(root.rootExpr()),
            },
        };
    }

    /// A root whose whole source is `region`.
    fn single(region: base.Region) RootSource {
        return .{ .body = region, .evaluated = region };
    }

    fn contains(self: RootSource, region: base.Region) bool {
        return regionWithin(region, self.body) or regionWithin(region, self.evaluated);
    }
};

/// The source region of a literal's CIR node: an expression, or a custom
/// literal pattern.
fn literalSourceRegion(module: *const checked.CheckedModuleArtifact, node: u32) base.Region {
    return module.moduleEnvConst().store.getNodeRegion(@fromBackingInt(node));
}

fn truncateSnippet(allocator: Allocator, bytes: []const u8, max_bytes: usize) Allocator.Error![]u8 {
    const parts = truncatedSnippetParts(bytes, max_bytes);
    return try std.fmt.allocPrint(allocator, "{s}{s}", .{ parts.prefix, parts.suffix });
}

/// `bytes` cut to at most `max_bytes`, as a prefix of it and the ellipsis
/// that marks a cut.
fn truncatedSnippetParts(bytes: []const u8, max_bytes: usize) struct { prefix: []const u8, suffix: []const u8 } {
    const ellipsis = "…";
    if (bytes.len <= max_bytes) return .{ .prefix = bytes, .suffix = "" };
    if (max_bytes <= ellipsis.len) return .{ .prefix = "", .suffix = ellipsis };
    return .{ .prefix = bytes[0..validUtf8PrefixLen(bytes, max_bytes - ellipsis.len)], .suffix = ellipsis };
}

fn validUtf8PrefixLen(bytes: []const u8, max_bytes: usize) usize {
    var end = @min(bytes.len, max_bytes);
    while (end > 0 and !std.unicode.utf8ValidateSlice(bytes[0..end])) {
        end -= 1;
    }
    return end;
}

fn devComptimeExhaustivenessRootPayload(
    problem_store: ?*check.problem.Store,
    owners: *const ModuleOwners,
    root_owner: lir.LIR.LoweringModuleId,
    module: *checked.CheckedModuleArtifact,
    root: checked.CompileTimeRoot,
    lir_result: *const lir.Program.Result,
    root_proc: lir.LIR.LirProcSpecId,
    failure: ExhaustivenessFailure,
    message: []const u8,
    request: checked.RootRequest,
    had_problem: *bool,
) FinalizeError!checked.CompileTimeRootPayload {
    if (request.kind == .compile_time_constant and problem_store == null) {
        return try unreportedFailedRootPayload(module, root, message, .crash);
    }

    _ = problem_store orelse {
        finalizationInvariant("compile-time root reached an empirical exhaustiveness failure without a checking problem store");
    };
    try appendCompileTimeExhaustivenessProblem(owners, root_owner, root, lir_result, root_proc, failure);
    had_problem.* = true;
    return try failedRootPayload(module, root, message, .crash);
}

fn devCrashedRootPayload(
    problem_store: ?*check.problem.Store,
    module: *checked.CheckedModuleArtifact,
    root: checked.CompileTimeRoot,
    request: checked.RootRequest,
    message: []const u8,
    failed_at: FailedAt,
    owners: *const ModuleOwners,
    lir_result: *const lir.Program.Result,
    had_problem: *bool,
) FinalizeError!checked.CompileTimeRootPayload {
    const lir_store = &lir_result.store;
    const root_source = RootSource.of(module, root);
    switch (try reportEmbeddedFailure(problem_store, module, root_source, owners, lir_result, failed_at, message)) {
        .reported => {
            had_problem.* = true;
            return try failedRootPayload(module, root, message, RootFailure.of(failed_at.meaning));
        },
        .reported_elsewhere => return try failedRootPayload(module, root, message, RootFailure.of(failed_at.meaning)),
        .none => {},
    }
    if (root.guarded) return try failedRootPayload(module, root, message, RootFailure.of(failed_at.meaning));
    if (request.kind == .compile_time_constant and problem_store == null) {
        return try unreportedFailedRootPayload(module, root, message, .crash);
    }
    const store = problem_store orelse {
        finalizationInvariant("compile-time root crashed without a checking problem store");
    };
    const message_idx = try store.putExtraString(message);
    const site = comptimeFailureSiteFromLoc(module, lir_store, root_source, failed_at.region, failed_at.loc);
    _ = try store.appendProblem(.{ .comptime_crash = .{
        .message = message_idx,
        .region = site.definitionRegion(),
        .failure_region = site.failureRegion(),
        .origin = try comptimeFailureOrigin(store, site),
    } });
    had_problem.* = true;
    return try failedRootPayload(module, root, message, RootFailure.of(failed_at.meaning));
}

fn reportDevHostEvents(
    allocator: Allocator,
    options: Options,
    maybe_problem_store: ?*check.problem.Store,
    module: *const checked.CheckedModuleArtifact,
    root: checked.CompileTimeRoot,
    native: *const DevProgram,
    lir_store: *const lir.LirStore,
    events: []const CompileTimeHost.HostEvent,
) FinalizeError!bool {
    var had_problem = false;
    if (!reportsObservations(root)) return false;
    const root_source = RootSource.of(module, root);
    for (events) |event| {
        switch (event) {
            .dbg => |msg| try reportDebugMessage(allocator, options, module.key.digest(), root, msg),
            .expect_failed => |failure| if (maybe_problem_store) |store| {
                const message_idx = try store.putExtraString(failure.message);
                const failed_at = native.failedAt(failure.point);
                const site = comptimeFailureSiteFromLoc(
                    module,
                    lir_store,
                    root_source,
                    failed_at.region,
                    failed_at.loc,
                );
                _ = try store.appendProblem(.{ .comptime_expect_failed = .{
                    .message = message_idx,
                    .region = site.definitionRegion(),
                    .failure_region = site.failureRegion(),
                    .origin = try comptimeFailureOrigin(store, site),
                } });
                had_problem = true;
            },
            .crashed => {},
        }
    }
    return had_problem;
}

fn reportInterpreterDebugMessages(
    allocator: Allocator,
    options: Options,
    module: checked.ModuleId,
    root: checked.CompileTimeRoot,
    messages: []const []const u8,
) Allocator.Error!void {
    if (!reportsObservations(root)) return;
    for (messages) |msg| try reportDebugMessage(allocator, options, module, root, msg);
}

/// Whether a root's evaluation reports its `dbg` output and `expect`
/// failures: every root's but a polymorphic constant's instance other than
/// its canonical one, which alone reports what the constant's body observes
/// (design.md "Polymorphic Constants").
fn reportsObservations(root: checked.CompileTimeRoot) bool {
    const argument = root.literal_argument orelse return true;
    return argument.site.kind != .constant_instance or argument.canonical;
}

fn reportDebugMessage(allocator: Allocator, options: Options, module: checked.ModuleId, root: checked.CompileTimeRoot, message: []const u8) Allocator.Error!void {
    if (options.debug_events) |events| return events.append(module, root, message);
    try emitDebugMessage(allocator, options, root.kind == .repl_expr, message);
}

fn emitDebugMessage(allocator: Allocator, options: Options, is_repl: bool, message: []const u8) Allocator.Error!void {
    if (options.debug_observer) |observer| try observer.observe(observer.context, message);
    if (is_repl) {
        if (options.event_callback) |callback| callback.notify(callback.context, .{ .dbg = message });
    }
    if (options.stderr) |writer| {
        const line = try std.fmt.allocPrint(allocator, "[dbg] {s}\n", .{message});
        defer allocator.free(line);
        writer.writeAll(line);
    }
}

/// Whether a root failed at code checking rejected and already reported.
pub fn failedAtCheckedError(meaning: ?lir.LIR.FailureMeaning) bool {
    return if (meaning) |known| known == .checked_error else false;
}

/// The literal a root's failing crash rejected, when that crash is a literal
/// conversion rejecting its literal.
fn failedLiteralRejection(lir_result: *const lir.Program.Result, meaning: ?lir.LIR.FailureMeaning) ?lir.LIR.LiteralRejectionSite {
    return switch (meaning orelse return null) {
        .literal_rejection => |literal| .{
            .owner = loweredModuleOfKey(lir_result, literal.module),
            .node = literal.node,
            .kind = literal.kind,
        },
        .checked_error, .failed_value, .exhaustiveness => null,
    };
}

/// Report a rejected literal at the literal itself, in its own module, once
/// per literal: the report of a literal root whose failure no checked root
/// embeds.
fn reportLiteralRejection(
    owners: *const ModuleOwners,
    site: lir.LIR.LiteralRejectionSite,
    message: []const u8,
) FinalizeError!void {
    if (!owners.report_sites) return;
    var targets = try owners.reportTargets(site.owner);
    while (targets.nextTarget()) |owner| {
        const store = owner.problem_store orelse continue;
        const region = literalSourceRegion(owner.module, site.node);
        if (literalRejectionReported(store, site.kind, region)) continue;
        const failure_site = comptimeFailureSiteFrom(owner.module, .single(region), null, null, null);
        const message_idx = try store.putExtraString(message);
        switch (site.kind) {
            .numeral => _ = try store.appendProblem(.{ .comptime_invalid_numeral = .{
                .message = message_idx,
                .region = failure_site.region,
                .origin = try comptimeFailureOrigin(store, failure_site),
            } }),
            .quote => _ = try store.appendProblem(.{ .comptime_invalid_quote = .{
                .message = message_idx,
                .region = failure_site.region,
                .origin = try comptimeFailureOrigin(store, failure_site),
            } }),
            .interpolation => _ = try store.appendProblem(.{ .comptime_invalid_interpolation = .{
                .message = message_idx,
                .region = failure_site.region,
                .origin = try comptimeFailureOrigin(store, failure_site),
            } }),
        }
    }
}

/// Whether a store already reports this literal's rejection.
fn literalRejectionReported(store: *const check.problem.Store, kind: lir.LIR.LiteralRejectionKind, region: base.Region) bool {
    for (store.problems.items) |problem| {
        const reported_region = switch (kind) {
            .numeral => if (problem == .comptime_invalid_numeral) problem.comptime_invalid_numeral.region else continue,
            .quote => if (problem == .comptime_invalid_quote) problem.comptime_invalid_quote.region else continue,
            .interpolation => if (problem == .comptime_invalid_interpolation) problem.comptime_invalid_interpolation.region else continue,
        };
        if (regionsEqual(reported_region, region)) return true;
    }
    return false;
}

/// The payload of a failed root in an evaluation that collects no diagnostics.
fn unreportedFailedRootPayload(
    module: *checked.CheckedModuleArtifact,
    root: checked.CompileTimeRoot,
    message: []const u8,
    failure: RootFailure,
) Allocator.Error!checked.CompileTimeRootPayload {
    if (root.guarded) return .runtime;
    return switch (root.kind) {
        // The validated destructure stays in the runtime body, where it fails
        // the same way when reached, since no diagnostic reported it here.
        .hoisted_validation => .runtime,
        .constant,
        .hoisted_constant,
        .callable_binding,
        .expect,
        .numeral_conversion,
        .quote_conversion,
        .interpolation_conversion,
        .repl_expr,
        .literal_argument,
        => .{ .const_node = try appendFailureConst(module, message, failure) },
    };
}

fn appendCrashConst(
    module: *checked.CheckedModuleArtifact,
    message: []const u8,
) Allocator.Error!checked.ConstNodeId {
    return try module.const_store.append(.{ .crash = try module.const_store.addBlobData(message) });
}

fn appendCheckedErrorConst(
    module: *checked.CheckedModuleArtifact,
    message: []const u8,
) Allocator.Error!checked.ConstNodeId {
    return try module.const_store.append(.{ .checked_error = try module.const_store.addBlobData(message) });
}

fn reportCompileTimeExpectFailures(
    maybe_problem_store: ?*check.problem.Store,
    module: *const checked.CheckedModuleArtifact,
    root: checked.CompileTimeRoot,
    lir_store: *const lir.LirStore,
    failures: []const ExpectFailure,
) FinalizeError!bool {
    if (failures.len == 0) return false;
    if (!reportsObservations(root)) return false;
    const problem_store = maybe_problem_store orelse return false;
    const root_source = RootSource.of(module, root);
    for (failures) |failure| {
        const message_idx = try problem_store.putExtraString(failure.message);
        const site = comptimeFailureSiteFromLoc(
            module,
            lir_store,
            root_source,
            failure.region,
            failure.loc,
        );
        _ = try problem_store.appendProblem(.{ .comptime_expect_failed = .{
            .message = message_idx,
            .region = site.definitionRegion(),
            .failure_region = site.failureRegion(),
            .origin = try comptimeFailureOrigin(problem_store, site),
        } });
    }
    return true;
}

const CompileTimeEvalResult = union(enum) {
    value: Interpreter.EvalResult,
    failed: struct { payload: checked.CompileTimeRootPayload, message: []const u8 },
    /// The evaluation failed by reading a member of its group not yet
    /// evaluated (`Options.retry`), so it reports and completes nothing.
    retry,
};

fn evalCompileTimeRoot(
    interpreter: *Interpreter,
    problem_store: ?*check.problem.Store,
    owners: *const ModuleOwners,
    root_owner: lir.LIR.LoweringModuleId,
    module: *checked.CheckedModuleArtifact,
    root: checked.CompileTimeRoot,
    lir_result: *const lir.Program.Result,
    slots: *const StaticSlotEnvironment,
    proc: lir.LIR.LirProcSpecId,
    ret_layout: @import("layout").Idx,
    retry: ?*CycleRetry,
) FinalizeError!CompileTimeEvalResult {
    const result = interpreter.eval(.{
        .proc_id = proc,
        .ret_layout = ret_layout,
    }) catch |err| failure: {
        break :failure switch (err) {
            error.OutOfMemory => return error.OutOfMemory,
            error.RuntimeError => {
                const message = interpreter.getRuntimeErrorMessage() orelse "compile-time evaluation failed";
                return .{ .failed = .{ .message = message, .payload = try reportCompileTimeCrash(problem_store, module, root, interpreterFailedAt(lir_result, interpreter, slots), owners, lir_result, message) } };
            },
            error.DivisionByZero => {
                const message = interpreter.getRuntimeErrorMessage() orelse "Division by zero";
                return .{ .failed = .{ .message = message, .payload = try reportCompileTimeCrash(problem_store, module, root, interpreterFailedAt(lir_result, interpreter, slots), owners, lir_result, message) } };
            },
            error.Crash => {
                const message = interpreter.getCrashMessage();
                const failed_at = interpreterFailedAt(lir_result, interpreter, slots);
                if (retry) |group| if (try group.holds(failed_at.meaning)) return .retry;
                if (exhaustivenessFailure(failed_at.meaning)) |failure| {
                    return .{ .failed = .{ .message = message, .payload = try reportCompileTimeExhaustiveness(problem_store, owners, root_owner, module, root, lir_result, failure, proc) } };
                }
                return .{ .failed = .{ .message = message, .payload = try reportCompileTimeCrash(problem_store, module, root, failed_at, owners, lir_result, message) } };
            },
            error.ExpectErr => finalizationInvariant("compile-time root reached an expect_err statement"),
            error.UnsupportedHostedFunction => finalizationInvariant("compile-time root reached an unsupported hosted function"),
            error.InvalidHostedFunctionSignature => finalizationInvariant("compile-time root reached an invalid hosted function signature"),
        };
    };
    return .{ .value = result };
}

fn reportCompileTimeExhaustiveness(
    maybe_problem_store: ?*check.problem.Store,
    owners: *const ModuleOwners,
    root_owner: lir.LIR.LoweringModuleId,
    module: *checked.CheckedModuleArtifact,
    root: checked.CompileTimeRoot,
    lir_result: *const lir.Program.Result,
    failure: ExhaustivenessFailure,
    root_proc: lir.LIR.LirProcSpecId,
) FinalizeError!checked.CompileTimeRootPayload {
    _ = maybe_problem_store orelse {
        finalizationInvariant("compile-time root reached an empirical exhaustiveness failure without a checking problem store");
    };
    try appendCompileTimeExhaustivenessProblem(owners, root_owner, root, lir_result, root_proc, failure);
    return try failedRootPayload(module, root, "compile-time exhaustiveness failure", .crash);
}

/// Whether evaluation may decide a site's pending static diagnostic. `root_id`
/// is the running compile-time root when that root belongs to `module`, and
/// null otherwise: a root of another module cannot name this module's root
/// ids, so it can never be the root a site's validation was explicitly
/// delegated to. Any root the site's policy names may decide it: each of
/// them evaluates the site.
fn comptimeSiteMayResolvePending(
    module: *const checked.CheckedModuleArtifact,
    root_id: ?checked.ComptimeRootId,
    checked_site: checked.CheckedExhaustivenessSiteId,
) bool {
    const site = module.exhaustiveness_sites.get(checked_site);
    if (site.requires_pairing) return false;
    return switch (site.policy) {
        .compile_time_replaced_by_roots => |span| {
            const id = root_id orelse return false;
            for (module.exhaustiveness_sites.replacingRoots(span)) |replacing| {
                if (replacing == id) return true;
            }
            return false;
        },
        .compile_time_only => true,
        .runtime_reachable,
        .not_pending,
        => false,
    };
}

fn appendCompileTimeExhaustivenessProblem(
    owners: *const ModuleOwners,
    root_owner: lir.LIR.LoweringModuleId,
    root: checked.CompileTimeRoot,
    lir_result: *const lir.Program.Result,
    root_proc: lir.LIR.LirProcSpecId,
    failure: ExhaustivenessFailure,
) Allocator.Error!void {
    if (!owners.report_sites) return;
    const checked_site = failure.checked_site orelse {
        finalizationInvariant("empirical exhaustiveness failure had no checked site id");
    };
    const site_owner = loweredModuleOfKey(lir_result, failure.module);
    var alias: ?u32 = owners.position(site_owner) orelse
        finalizationInvariant("empirical exhaustiveness failure named a checked module this finalization does not complete");
    discardUnreachedRootComptimeSites(owners, lir_result, root_proc, site_owner, checked_site);
    while (alias) |index| : (alias = owners.nextAlias(index)) {
        const owner = owners.modules[index];
        const problem_store = owner.problem_store orelse {
            finalizationInvariant("compile-time root reached an empirical exhaustiveness failure without a checking problem store");
        };
        const owning_root: ?checked.ComptimeRootId = if (site_owner == root_owner) root.id else null;
        if (site_owner != root_owner) problem_store.unreproducible_reports = true;
        if (!comptimeSiteMayResolvePending(owner.module, owning_root, checked_site)) {
            const site_record = owner.module.exhaustiveness_sites.get(checked_site);
            if (!site_record.requires_pairing) switch (site_record.policy) {
                .runtime_reachable => {},
                .not_pending,
                .compile_time_only,
                .compile_time_replaced_by_roots,
                => finalizationInvariant("compile-time exhaustiveness failure had an impossible site policy"),
            };
        }
        // More than one root can evaluate one site: each instance root of a
        // polymorphic constant runs the constant's body, each pattern root
        // of a destructure runs its right-hand side and pattern, and a root
        // may hold another root's destructure. The
        // first failure reports the site; the diagnostic stays pending, marked
        // reported, so each later root's identical failure matches it
        // without reporting it again. `finishPendingExhaustiveness` drops it.
        const matched = try problem_store.appendEmpiricalExhaustivenessFailureRetaining(checked_site, true);
        if (!matched) {
            finalizationInvariant("empirical exhaustiveness failure had no pending static diagnostic");
        }
    }
}

fn discardUnreachedRootComptimeSites(
    owners: *const ModuleOwners,
    lir_result: *const lir.Program.Result,
    root_proc: lir.LIR.LirProcSpecId,
    failed_owner: lir.LIR.LoweringModuleId,
    failed_checked_site: checked.CheckedExhaustivenessSiteId,
) void {
    for (lir_result.comptime_sites.items) |root_site| {
        if (root_site.proc != root_proc) continue;
        const checked_site = root_site.checked_site.get() orelse continue;
        if (root_site.owner == failed_owner and checked_site == failed_checked_site) continue;
        var alias = owners.position(root_site.owner);
        while (alias) |index| : (alias = owners.nextAlias(index)) {
            const owner = owners.modules[index];
            const problem_store = owner.problem_store orelse continue;
            const site = owner.module.exhaustiveness_sites.get(checked_site);
            if (site.requires_pairing) continue;
            switch (site.policy) {
                .compile_time_replaced_by_roots,
                .compile_time_only,
                => problem_store.discardPendingStaticExhaustiveness(checked_site),
                .runtime_reachable,
                .not_pending,
                => {},
            }
        }
    }
}

/// Complete only diagnostics whose checked evaluation context is available.
/// A generic platform carries the remaining recipes into its cache entry.
///
/// A site a compile-time root replaced is decided by that root's outcome:
/// evaluation ran the site's code, so it reports the site exactly when it
/// reached a missing case, unless the root is a guarded root that failed and
/// left its original expression to runtime, which decides the site
/// statically again, exactly as if the root had not been selected. Every
/// other site is decided by its checking mode. A match that misses the tags a
/// non-exhaustive nominal type does not list is reported whatever evaluation
/// found: no value decides those tags, which are missing because the type may
/// gain them.
pub fn finishPendingExhaustiveness(module: *const checked.CheckedModuleArtifact, store: *check.problem.Store) Allocator.Error!void {
    var retained: usize = 0;
    for (store.pending_static_exhaustiveness.items) |pending| {
        if (pending.reported) continue;
        const site = if (pending.site) |id| module.exhaustiveness_sites.get(id) else null;
        if (site != null and site.?.requires_pairing) {
            store.pending_static_exhaustiveness.items[retained] = pending;
            retained += 1;
            continue;
        }
        const decided_statically = if (site) |checked_site| switch (checked_site.policy) {
            // The first replacing root replaces the site's source occurrence.
            .compile_time_replaced_by_roots => |span| switch (module.compile_time_roots.root(module.exhaustiveness_sites.replacingRoots(span)[0]).payload) {
                .runtime => true,
                .const_node, .fn_value, .discarded, .expect => false,
                // A root this compilation never evaluated ran none of the
                // site's code.
                .pending, .unevaluated => pending.mode == .static,
            },
            // Runtime code can reach the site with any value of its type.
            .runtime_reachable => true,
            .compile_time_only, .not_pending => pending.mode == .static,
        } else pending.mode == .static;
        if (decided_statically or pending.missesUnlistedTags()) _ = try store.appendProblem(pending.problem);
    }
    store.pending_static_exhaustiveness.items.len = retained;
}

fn reportCompileTimeCrash(
    maybe_problem_store: ?*check.problem.Store,
    module: *checked.CheckedModuleArtifact,
    root: checked.CompileTimeRoot,
    failed_at: FailedAt,
    owners: *const ModuleOwners,
    lir_result: *const lir.Program.Result,
    message: []const u8,
) FinalizeError!checked.CompileTimeRootPayload {
    const root_source = RootSource.of(module, root);
    switch (try reportEmbeddedFailure(maybe_problem_store, module, root_source, owners, lir_result, failed_at, message)) {
        .reported, .reported_elsewhere => return try failedRootPayload(module, root, message, RootFailure.of(failed_at.meaning)),
        .none => {},
    }
    if (root.guarded) return try failedRootPayload(module, root, message, RootFailure.of(failed_at.meaning));
    const problem_store = maybe_problem_store orelse {
        finalizationInvariant("compile-time root crashed without a checking problem store");
    };
    const message_idx = try problem_store.putExtraString(message);
    const site = comptimeFailureSiteFromLoc(module, &lir_result.store, root_source, failed_at.region, failed_at.loc);
    _ = try problem_store.appendProblem(.{ .comptime_crash = .{
        .message = message_idx,
        .region = site.definitionRegion(),
        .failure_region = site.failureRegion(),
        .origin = try comptimeFailureOrigin(problem_store, site),
    } });
    return try failedRootPayload(module, root, message, RootFailure.of(failed_at.meaning));
}

/// The checked site whose exhaustiveness a failure is the empirical failure
/// of.
const ExhaustivenessFailure = @FieldType(lir.LIR.FailureMeaning, "exhaustiveness");

fn exhaustivenessFailure(meaning: ?lir.LIR.FailureMeaning) ?ExhaustivenessFailure {
    return switch (meaning orelse return null) {
        .exhaustiveness => |failure| failure,
        .checked_error, .literal_rejection, .failed_value => null,
    };
}

fn failedRootPayload(
    module: *checked.CheckedModuleArtifact,
    root: checked.CompileTimeRoot,
    message: []const u8,
    failure: RootFailure,
) Allocator.Error!checked.CompileTimeRootPayload {
    if (root.guarded) return .runtime;
    return switch (root.kind) {
        .expect => .expect,
        .hoisted_validation => .discarded,
        .constant,
        .hoisted_constant,
        .callable_binding,
        .numeral_conversion,
        .quote_conversion,
        .interpolation_conversion,
        .repl_expr,
        .literal_argument,
        => .{ .const_node = try appendFailureConst(module, message, failure) },
    };
}

/// A compile-time root's failure as its failure record carries it.
const SlotFailure = struct {
    message: []const u8,
    kind: RootFailure,
};

/// Whether a root's evaluation failed at code checking rejected, which keeps
/// that fact in the value it stores for the root and in its failure record.
const RootFailure = enum {
    crash,
    checked_error,

    fn of(meaning: ?lir.LIR.FailureMeaning) RootFailure {
        return if (failedAtCheckedError(meaning)) .checked_error else .crash;
    }

    /// The failure a failed root's stored payload records.
    fn ofPayload(module: *const checked.CheckedModuleArtifact, payload: checked.CompileTimeRootPayload) RootFailure {
        return switch (payload) {
            .const_node => |node| switch (module.const_store.get(node)) {
                .checked_error => .checked_error,
                .image, .pending, .list, .box, .tuple, .record, .crash, .tag, .nominal, .fn_value, .boxy_fn => .crash,
            },
            .pending, .unevaluated, .fn_value, .discarded, .expect, .runtime => .crash,
        };
    }

    fn recordKind(self: RootFailure) lir.Program.ComptimeFailureKind {
        return switch (self) {
            .crash => .crash,
            .checked_error => .checked_error,
        };
    }
};

fn appendFailureConst(
    module: *checked.CheckedModuleArtifact,
    message: []const u8,
    failure: RootFailure,
) Allocator.Error!checked.ConstNodeId {
    return switch (failure) {
        .crash => try appendCrashConst(module, message),
        .checked_error => try appendCheckedErrorConst(module, message),
    };
}

const ComptimeFailureSite = struct {
    /// A region in the finalized module's source: the failed statement when
    /// it belongs to this module, otherwise the consuming compile-time root.
    region: base.Region,
    /// The source of the consuming compile-time root: the definition whose
    /// evaluation failed.
    root: RootSource,
    /// The failed statement's declaring module when it is not the finalized
    /// module (source inlined across modules, e.g. a `??` field default
    /// materialized per specialization).
    foreign: ?struct {
        module_name: []const u8,
        /// Whether `module_name` is the declaring module's package-qualified
        /// name, which is workspace information.
        qualified: bool,
        line: u32,
        column: u32,
    },

    /// The region a crash or failed expect report leads with: the failed
    /// statement when it lies inside the definition's source, otherwise the
    /// definition.
    fn definitionRegion(self: ComptimeFailureSite) base.Region {
        return if (self.failureRegion() == null) self.region else self.root.evaluated;
    }

    /// The failed statement's region when it is in this module but outside
    /// the definition's source (in a helper function the definition called),
    /// which the report shows after the definition.
    fn failureRegion(self: ComptimeFailureSite) ?base.Region {
        if (self.foreign != null) return null;
        if (self.root.contains(self.region)) return null;
        return self.region;
    }
};

/// Resolve a compile-time failure's report site from the failed LIR
/// statement's explicit source stamp. The lowerer records each statement's
/// declaring module in the LIR source-file table, so a failed region is only
/// rendered against this module's source when it actually belongs to this
/// module; a foreign region (source inlined across modules, e.g. a `??`
/// field default materialized per specialization) is reported by its
/// declaring module's name and resolved position, with the consuming root as
/// the local region.
///
/// Module identity is the module's content identity, never a name: two
/// packages may both contain a `Utils`, and matching by bare name would render
/// the foreign module's byte offsets against this module's source. The
/// rendered origin stays human-readable: the bare display name, or the
/// qualified name when the bare name coincides with the finalized module's and
/// would not identify the declaring module.
/// Whether source file `file` is `module`'s: an object names its modules'
/// files as its link names them (`ModuleNames`), a whole program by content.
fn fileIsModule(file: base.SourceFileEntry, module: *const checked.CheckedModuleArtifact) bool {
    if (base.byte_encoding.digestsEql(&file.module_identity, &module.module_identity.stable_hash)) return true;
    return base.byte_encoding.digestsEql(&file.module_identity, &ModuleNames.stableName(&checked.importedView(module)));
}

fn comptimeFailureSiteFrom(
    module: *const checked.CheckedModuleArtifact,
    root: RootSource,
    failed_region: ?base.Region,
    failed_loc: ?base.SourceLoc,
    failed_file: ?base.SourceFileEntry,
) ComptimeFailureSite {
    const loc = failed_loc orelse return .{ .region = root.body, .root = root, .foreign = null };
    const file = failed_file orelse return .{ .region = root.body, .root = root, .foreign = null };
    const env = module.moduleEnvConst();
    if (fileIsModule(file, module)) return .{ .region = failed_region orelse root.body, .root = root, .foreign = null };
    const bare_name_collides = if (env.common.idents.lookup(base.Ident.for_text(file.name))) |display_ident|
        display_ident.eql(env.display_module_name_idx)
    else
        false;
    return .{ .region = root.body, .root = root, .foreign = .{
        .module_name = if (bare_name_collides) file.qualified_name else file.name,
        .qualified = bare_name_collides,
        .line = loc.line,
        .column = loc.column,
    } };
}

/// `comptimeFailureSiteFrom` with the failed statement's file entry resolved
/// through the LIR store's source-file table.
fn comptimeFailureSiteFromLoc(
    module: *const checked.CheckedModuleArtifact,
    lir_store: *const lir.LirStore,
    root: RootSource,
    failed_region: ?base.Region,
    failed_loc: ?base.SourceLoc,
) ComptimeFailureSite {
    const failed_file: ?base.SourceFileEntry = if (failed_loc) |loc|
        (if (loc.hasLocation()) .{
            .name = lir_store.sourceFileName(loc.fileIndex()),
            .qualified_name = lir_store.sourceFileQualifiedName(loc.fileIndex()),
            .module_identity = lir_store.sourceFileModuleIdentity(loc.fileIndex()),
        } else null)
    else
        null;
    return comptimeFailureSiteFrom(module, root, failed_region, failed_loc, failed_file);
}

fn comptimeFailureOrigin(
    problem_store: *check.problem.Store,
    site: ComptimeFailureSite,
) Allocator.Error!?check.problem.types.ComptimeOrigin {
    const foreign = site.foreign orelse return null;
    if (foreign.qualified) problem_store.unreproducible_reports = true;
    return .{
        .module_name = try problem_store.putExtraString(foreign.module_name),
        .line = foreign.line,
        .column = foreign.column,
    };
}

fn finalizationImports(
    allocator: Allocator,
    root: *const checked.ImportedModuleView,
    imports: []const checked.PublishImportArtifact,
    available_modules: []const checked.ImportedModuleView,
) Allocator.Error![]checked.ImportedModuleView {
    var out = std.ArrayList(checked.ImportedModuleView).empty;
    errdefer out.deinit(allocator);

    for (imports) |*import| {
        try appendUniqueImport(allocator, root, &out, &import.view);
    }
    for (available_modules) |*module| {
        try appendUniqueImport(allocator, root, &out, module);
    }

    return try out.toOwnedSlice(allocator);
}

fn appendUniqueImport(
    allocator: Allocator,
    root: *const checked.ImportedModuleView,
    out: *std.ArrayList(checked.ImportedModuleView),
    module: *const checked.ImportedModuleView,
) Allocator.Error!void {
    if (sameModuleIdentity(root, module)) return;
    for (out.items) |*existing| {
        if (sameModuleIdentity(existing, module)) return;
    }
    try out.append(allocator, module.*);
}

fn sameModuleIdentity(a: *const checked.ImportedModuleView, b: *const checked.ImportedModuleView) bool {
    return std.meta.eql(a.module_identity.stable_hash, b.module_identity.stable_hash);
}

/// Whether `inner` lies entirely inside `outer`.
fn regionWithin(inner: base.Region, outer: base.Region) bool {
    return outer.start.offset <= inner.start.offset and inner.end.offset <= outer.end.offset;
}

fn regionsEqual(a: base.Region, b: base.Region) bool {
    return a.start.offset == b.start.offset and a.end.offset == b.end.offset;
}

fn compileTimeRootForRequest(
    module: *const checked.CheckedModuleArtifact,
    request: checked.RootRequest,
) checked.ComptimeRootId {
    const root_id = request.compile_time_root.get() orelse {
        finalizationInvariant("compile-time request had no exact checked root identity");
    };
    const raw = @backingInt(root_id);
    if (raw >= module.compile_time_roots.roots.items().len) {
        finalizationInvariant("compile-time request root identity was outside the checked root table");
    }
    const root = module.compile_time_roots.roots.items()[raw];
    const kind_matches = switch (request.kind) {
        .compile_time_constant => root.kind == .constant or root.kind == .hoisted_constant or root.kind == .hoisted_validation or root.kind == .numeral_conversion or root.kind == .quote_conversion or root.kind == .interpolation_conversion or root.kind == .literal_argument,
        .compile_time_callable => root.kind == .callable_binding,
        .repl_expr => root.kind == .repl_expr,
        .runtime_entrypoint,
        .provided_export,
        .platform_required_binding,
        .hosted_export,
        .test_expect,
        .test_expect_effectful,
        .dev_expr,
        => finalizationInvariant("non compile-time request reached compile-time root lookup"),
    };
    if (root.id != root_id or !kind_matches or !rootSourceEql(root.source, request.source)) {
        finalizationInvariant("compile-time request identity did not match its checked root");
    }

    return root_id;
}

/// Whether a root may hold a function value, so that it runs in a program
/// that stores function values: every root but a literal argument root that
/// is no polymorphic constant's instance and an interpolation conversion
/// root, which hold none (design.md "Literal Arguments"). A polymorphic
/// constant's instance is stored whatever it holds (design.md "Polymorphic
/// Constants").
fn functionClassified(root: checked.CompileTimeRoot) bool {
    return !root.isBoxyEvaluated();
}

/// Store an evaluated root's value; a hoisted validation keeps no value,
/// nor does a validate-only root (design.md "Literal Arguments").
fn storeRootValue(
    writer: *ConstStoreWriter.Writer,
    root: LirProgram.ConstRootPlan,
    compile_time_root: checked.CompileTimeRoot,
    value: @import("value.zig").Value,
) ConstStoreWriter.Error!checked.CompileTimeRootPayload {
    if (compile_time_root.kind == .hoisted_validation) return .discarded;
    if (compile_time_root.validateOnly()) return .discarded;
    return writer.storeRoot(root, value);
}

/// The image `payload` stores root `root`'s value as, when the image is the
/// value at the root's layout in `program`: a value that is data alone, stored
/// at the shape it was evaluated at (`ConstRootPlan.stored`), by an
/// evaluation at the 64-bit width images are written at.
fn storedAtRootLayout(
    module: *const checked.CheckedModuleArtifact,
    root: LirProgram.ConstRootPlan,
    program: *const LirProgram.Result,
    payload: checked.CompileTimeRootPayload,
) ?check.ConstStore.ConstImageView {
    if (root.stored != null or program.layouts.targetUsize() != .u64) return null;
    const node = switch (payload) {
        .const_node => |node| node,
        // A function, an expectation, or a value not stored has no image.
        .pending, .unevaluated, .fn_value, .discarded, .expect, .runtime => return null,
    };
    const image = module.const_store.imageOf(node) orelse return null;
    return module.const_store.image(image);
}

/// Record a root's final payload and stored type and mark it done.
fn completeRoot(
    module: *checked.CheckedModuleArtifact,
    writer: *ConstStoreWriter.Writer,
    state: *RootCompletionState,
    root: LirProgram.ConstRootPlan,
    root_id: checked.ComptimeRootId,
    compile_time_root: checked.CompileTimeRoot,
    payload: checked.CompileTimeRootPayload,
) ConstStoreWriter.Error!void {
    const function_strategy = if (payload == .const_node or payload == .fn_value) try writer.planFunctionStrategy(root.plan) else null;
    if (payload == .const_node and function_strategy == .boxy) {
        // Finish all fallible work before publishing either completion marker.
        const stored: checked.StoredConstTemplate = .{ .node = payload.const_node, .root = root_id, .root_type = try writer.storeRootType(root) };
        const previous = module.compile_time_roots.root(root_id).payload;
        if (previous == .pending or previous == .unevaluated) module.compile_time_roots.fillPayload(root_id, .unevaluated);
        module.compile_time_roots.fillBoxyValue(root_id, stored);
        state.markDone(root_id);
        return;
    }
    const stored_root_type = switch (compile_time_root.kind) {
        .constant, .hoisted_constant => try writer.storeRootType(root),
        .hoisted_validation,
        .callable_binding,
        .expect,
        .numeral_conversion,
        .quote_conversion,
        .interpolation_conversion,
        .repl_expr,
        .literal_argument,
        => null,
    };
    module.compile_time_roots.fillPayload(root_id, payload);
    module.compile_time_roots.roots.items()[@backingInt(root_id)].lss_value_has_functions = function_strategy == .lss and switch (payload) {
        .fn_value => true,
        .const_node => |node| switch (module.const_store.get(node)) {
            .image, .crash, .checked_error => false,
            .pending => unreachable, // A completed root's stored node is fully published.
            .list, .box, .tuple, .record, .tag, .nominal, .fn_value, .boxy_fn => true,
        },
        .pending, .unevaluated, .discarded, .expect, .runtime => false,
    };
    finishConstRoot(module, compile_time_root, payload, stored_root_type);
    state.markDone(root_id);
}

/// Record a completed constant root's stored value in its const templates.
pub fn finishConstRoot(
    module: *checked.CheckedModuleArtifact,
    root: checked.CompileTimeRoot,
    payload: checked.CompileTimeRootPayload,
    root_type: ?check.ConstStore.ConstTypeId,
) void {
    if (root.kind == .repl_expr) {
        if (payload != .const_node) {
            finalizationInvariant("compile-time REPL root finalized with non-constant payload");
        }
        return;
    }
    if (root.kind != .constant and root.kind != .hoisted_constant) return;
    const node = switch (payload) {
        .const_node => |id| id,
        // Runtime lowering evaluates the original expression; no stored
        // constant exists for it.
        .runtime => return,
        .pending,
        .unevaluated,
        .fn_value,
        .discarded,
        .expect,
        => finalizationInvariant("constant root finalized with non-constant payload"),
    };
    const const_ref = switch (root.kind) {
        .constant => blk: {
            const def_idx = switch (root.source) {
                .def => |def| def,
                .expr, .statement, .required_binding, .hoisted, .literal, .literal_argument => finalizationInvariant("constant root source was not a top-level definition"),
            };
            const top_level = module.top_level_values.lookupByDef(def_idx) orelse
                finalizationInvariant("constant root had no top-level value");
            break :blk switch (top_level.value) {
                .const_ref => |ref| ref,
                .procedure_binding => finalizationInvariant("constant root top-level value was not a constant"),
            };
        },
        .hoisted_constant => blk: {
            const hoisted = module.hoisted_constants.lookupByRoot(root.id) orelse
                finalizationInvariant("hoisted constant root had no hoisted const entry");
            break :blk hoisted.const_ref;
        },
        .hoisted_validation,
        .callable_binding,
        .expect,
        .numeral_conversion,
        .quote_conversion,
        .interpolation_conversion,
        .repl_expr,
        .literal_argument,
        => unreachable, // finishConstRoot returned above for every kind other than constant and hoisted_constant
    };
    const stored = checked.StoredConstTemplate{
        .node = node,
        .root = root.id,
        .root_type = root_type orelse finalizationInvariant("constant root finalized without exact Monotype representation evidence"),
    };
    module.const_templates.fillStoredConst(const_ref, stored);
    if (root.kind == .constant) {
        // A constant root's source is its top-level definition (checked above).
        module.exported_const_templates.fillStoredConst(root.source.def, const_ref, stored);
    }
}

fn rootSourceEql(a: checked.RootSource, b: checked.RootSource) bool {
    if (std.meta.activeTag(a) != std.meta.activeTag(b)) return false;
    return switch (a) {
        .def => |left| left == b.def,
        .expr => |left| left == b.expr,
        .statement => |left| left == b.statement,
        .required_binding => |left| left == b.required_binding,
        .hoisted => |left| left.index == b.hoisted.index and left.expr == b.hoisted.expr,
        .literal => |left| std.meta.eql(left, b.literal),
        .literal_argument => |left| left == b.literal_argument,
    };
}

/// Lower a module that is still being checked.
///
/// `lowerCheckedModulesToLir` binds hosted declarations against a platform
/// header's hosted section only once the module holding that section finished
/// checking, so the unbound-declaration rejection cannot reach compile-time
/// finalization.
fn lowerFinalizationModulesToLir(
    allocator: Allocator,
    modules: lir.CheckedPipeline.CheckedModuleSet,
    roots: lir.CheckedPipeline.RootRequestSet,
    target: lir.CheckedPipeline.TargetConfig,
) Allocator.Error!lir.CheckedPipeline.LoweredProgram {
    return lir.CheckedPipeline.lowerCheckedModulesToLir(allocator, modules, roots, target) catch |err| switch (err) {
        error.OutOfMemory => error.OutOfMemory,
        error.HostedFunctionNotBound => finalizationInvariant(
            "compile-time finalization lowering rejected a hosted declaration the platform header did not bind",
        ),
    };
}

/// A splice invariant failure names the symbol the link stopped at.
fn spliceInvariant(splice: *const backend.dev.HostSplice, comptime message: []const u8) noreturn {
    if (@import("builtin").mode == .debug) {
        base.invariant("compile-time finalization invariant violated: {s}: {s}", .{ message, splice.unresolved orelse "" });
    }
    finalizationInvariant(message);
}

fn finalizationInvariant(comptime message: []const u8) noreturn {
    base.invariant("compile-time finalization invariant violated: {s}", .{message});
}

fn finalizationInvariantFmt(comptime message: []const u8, args: anytype) noreturn {
    base.invariant("compile-time finalization invariant violated: " ++ message, args);
}

test "module owners resolve a lowered program's module ids to their finalized modules" {
    const allocator = std.testing.allocator;
    var program = try LirProgram.Result.init(allocator, .u64);
    defer program.deinit();

    var keys: [3]checked.ModuleId = .{ .{}, .{}, .{} };
    keys[0].bytes[0] = 1;
    keys[1].bytes[0] = 2;
    keys[2].bytes[0] = 3;
    try program.appendLoweringModules(&keys);

    // Finalization completes a subset of the lowering's modules, in an order
    // of its own. Only `key` is read, so the rest of each artifact stays out
    // of this test.
    var artifacts: [3]checked.CheckedModuleArtifact = undefined;
    artifacts[0].key = .{ .bytes = keys[2].bytes };
    artifacts[1].key = .{ .bytes = keys[0].bytes };
    artifacts[2].key = .{ .bytes = keys[2].bytes };
    const modules = [_]ProgramModule{
        .{ .module = &artifacts[0], .problem_store = null },
        .{ .module = &artifacts[1], .problem_store = null },
        .{ .module = &artifacts[2], .problem_store = null },
    };

    var owners = try ModuleOwners.init(allocator, program.loweringModules(), &modules);
    defer owners.deinit(allocator);
    try std.testing.expectEqual(@as(?u32, 1), owners.position(.first));
    try std.testing.expectEqual(@as(?u32, null), owners.position(@fromBackingInt(@intCast(1))));
    try std.testing.expectEqual(@as(?u32, 0), owners.position(@fromBackingInt(@intCast(2))));
    try std.testing.expect(owners.get(@fromBackingInt(@intCast(1))) == null);
    try std.testing.expectEqual(&artifacts[0], owners.get(@fromBackingInt(@intCast(2))).?.module);
    try std.testing.expectEqual(&artifacts[1], owners.get(.first).?.module);
    try std.testing.expectEqual(@as(?u32, 2), owners.nextAlias(0));
    try std.testing.expectEqual(@as(?u32, null), owners.nextAlias(1));
    try std.testing.expectEqual(@as(?u32, null), owners.nextAlias(2));
}

/// Module identities `ModuleOwners.init` examines for `count` modules that a
/// lowering carries and this finalization completes.
fn ownerProbes(count: usize) (Allocator.Error || error{TestExpectedEqual})!usize {
    const allocator = std.testing.allocator;
    const keys = try allocator.alloc(checked.ModuleId, count);
    defer allocator.free(keys);
    const artifacts = try allocator.alloc(checked.CheckedModuleArtifact, count);
    defer allocator.free(artifacts);
    const modules = try allocator.alloc(ProgramModule, count);
    defer allocator.free(modules);
    for (keys, artifacts, modules, 0..) |*key, *artifact, *module, index| {
        key.* = .{};
        std.mem.writeInt(u32, key.bytes[0..4], @intCast(index + 1), .little);
        // Only `key` is read, so the rest of each artifact stays out of this test.
        artifact.key = .{ .bytes = key.bytes };
        module.* = .{ .module = artifact, .problem_store = null };
    }
    std.mem.reverse(ProgramModule, modules);
    test_owner_probes = 0;
    var owners = try ModuleOwners.init(allocator, keys, modules);
    defer owners.deinit(allocator);
    for (0..count) |index| {
        try std.testing.expectEqual(@as(?u32, @intCast(count - 1 - index)), owners.position(@fromBackingInt(@intCast(index))));
    }
    return test_owner_probes;
}

test "module owners examine each module identity a constant number of times" {
    const small = try ownerProbes(16);
    try std.testing.expectEqual(2 * small, try ownerProbes(32));
    try std.testing.expectEqual(4 * small, try ownerProbes(64));
}

/// Roots `ModuleEvaluations.init` examines for `count` modules of one root each.
fn evaluationRootVisits(count: usize) (FinalizeError || error{TestExpectedEqual})!usize {
    const allocator = std.testing.allocator;
    const modules = try allocator.alloc(ProgramModule, count);
    defer allocator.free(modules); // init uses only their positions
    const roots = try allocator.alloc(checked_root_graph.Root, count);
    defer allocator.free(roots);
    const deps = try allocator.alloc([]const checked_root_graph.Read, count);
    defer allocator.free(deps);
    for (roots, deps, 0..) |*root, *dep, index| {
        root.module = @intCast(count - 1 - index);
        dep.* = &.{};
    }
    const graph: checked_root_graph.Graph = .{ .deps = deps };
    test_evaluation_root_visits = 0;
    var evaluations = try ModuleEvaluations.init(allocator, modules, roots, &graph);
    defer evaluations.deinit();
    try std.testing.expectEqual(count, evaluations.items.len);
    for (evaluations.items) |item| {
        try std.testing.expectEqual(@as(usize, 1), item.members.len);
        try std.testing.expectEqual(item.module, roots[item.members[0]].module);
    }
    return test_evaluation_root_visits;
}

test "module evaluations examine each root a constant number of times" {
    const small = try evaluationRootVisits(16);
    try std.testing.expectEqual(2 * small, try evaluationRootVisits(32));
    try std.testing.expectEqual(4 * small, try evaluationRootVisits(64));
}

test "compile-time progress elapsed rejects unset and future timestamps" {
    try std.testing.expectEqual(@as(?ProgressMillis, null), elapsedMs(10, 0));
    try std.testing.expectEqual(@as(?ProgressMillis, null), elapsedMs(10, 11));
    try std.testing.expectEqual(@as(?ProgressMillis, 7), elapsedMs(18, 11));
}

test "compile-time progress wait avoids timestamp wraparound" {
    try std.testing.expectEqual(@as(ProgressMillis, 3007), msUntilElapsed(10, 17, 3000));
    try std.testing.expectEqual(@as(ProgressMillis, 2500), msUntilElapsed(500, 0, 2500));
    try std.testing.expectEqual(@as(ProgressMillis, 4), msUntilElapsed(16, 10, 10));
    try std.testing.expectEqual(@as(ProgressMillis, 0), msUntilElapsed(20, 10, 10));
    try std.testing.expectEqual(std.math.maxInt(ProgressMillis), msUntilElapsed(0, std.math.maxInt(ProgressMillis), 1));
}

test "compile-time finalization declarations are referenced" {
    std.testing.refAllDecls(@This());
}

/// A whole image with a callable returning 42, mutable zero-fill and,
/// optionally, a data pointer to another image's callable, in the host's
/// own instruction set and object format. No executable instruction
/// references that import: demand must follow the data relocation.
fn ctfeSelectionTestImage(allocator: Allocator, name: []const u8, pointer: []const u8, imported: ?[]const u8, weak: bool) backend.dev.UnitImage.BuildError![]align(16) u8 {
    const Image = backend.dev.UnitImage;
    // mov w0, #42; ret, or mov eax, 42; ret.
    const arm64_text = [_]u8{ 0x40, 0x05, 0x80, 0x52, 0xc0, 0x03, 0x5f, 0xd6 };
    const x86_64_text = [_]u8{ 0xb8, 42, 0, 0, 0, 0xc3, 0x90, 0x90 };
    const text: []const u8 = if (builtin.cpu.arch == .aarch64) &arm64_text else &x86_64_text;
    const object = if (builtin.os.tag == .macos) macho: {
        const name_z = try std.fmt.allocPrint(allocator, "_{s}", .{name});
        defer allocator.free(name_z);
        const pointer_z = try std.fmt.allocPrint(allocator, "_{s}", .{pointer});
        defer allocator.free(pointer_z);
        const imported_z = try std.fmt.allocPrint(allocator, "_{s}", .{imported orelse name});
        defer allocator.free(imported_z);
        const symbols = [_]Image.TestMachObject.TestSymbol{
            .{ .name = name_z, .section = 1, .value = 0, .external = true },
            .{ .name = pointer_z, .section = 2, .value = 0, .external = true },
            .{ .name = imported_z, .section = 0, .external = true, .weak_ref = weak },
        };
        // `ARM64_RELOC_UNSIGNED` or `X86_64_RELOC_UNSIGNED`, an 8-byte pointer.
        const relocations = [_]Image.TestMachObject.TestRelocation{.{ .section = 2, .offset = 0, .symbol = 3, .type = 0, .pcrel = false, .length = 3 }};
        const encode = if (builtin.cpu.arch == .aarch64) Image.TestMachObject.encode else Image.TestMachObject.encodeX86_64;
        break :macho try encode(allocator, &.{
            .{ .segname = "__TEXT", .sectname = "__text", .bytes = text, .flags = 0x8000_0000 },
            .{ .segname = "__DATA", .sectname = "__data", .bytes = &@as([8]u8, @splat(0)), .@"align" = 3 },
            .{ .segname = "__DATA", .sectname = "__bss", .size = 8, .@"align" = 3, .flags = 1 },
        }, symbols[0..if (imported != null) 3 else 2], if (imported != null) &relocations else &.{});
    } else if (builtin.os.tag == .windows) coff: {
        // A weak reference is a weak external whose tag is undefined too.
        const symbols = [_]Image.TestCoffObject.TestSymbol{
            .{ .name = name, .section = 1, .value = 0, .function = true },
            .{ .name = pointer, .section = 2, .value = 0 },
            if (weak) .{ .name = imported orelse name, .section = 0, .class = .weak_external, .tag = 3 } else .{ .name = imported orelse name, .section = 0 },
            .{ .name = ".weak.default", .section = 0 },
        };
        const count: usize = if (imported == null) 2 else if (weak) 4 else 3;
        // `IMAGE_REL_AMD64_ADDR64` or `IMAGE_REL_ARM64_ADDR64`.
        const relocations = [_]Image.TestCoffObject.TestRelocation{.{ .section = 2, .offset = 0, .symbol = 2, .type = if (builtin.cpu.arch == .aarch64) 0x000e else 0x0001 }};
        break :coff try Image.TestCoffObject.encode(allocator, if (builtin.cpu.arch == .aarch64) 0xaa64 else 0x8664, &.{
            .{ .name = ".text", .bytes = text, .characteristics = 0x6050_0020 },
            .{ .name = ".data", .bytes = &@as([8]u8, @splat(0)), .characteristics = 0xc040_0040 },
            .{ .name = ".bss", .size = 8, .characteristics = 0xc050_0080 },
        }, symbols[0..count], if (imported != null) &relocations else &.{});
    } else elf: {
        const symbols = [_]Image.TestObject.TestSymbol{
            .{ .name = name, .section = 1, .size = 6, .global = true, .func = true },
            .{ .name = pointer, .section = 2, .size = 8, .global = true },
            .{ .name = imported orelse name, .section = 0, .global = true, .func = true, .weak = weak },
        };
        // `R_AARCH64_ABS64` or `R_X86_64_64`.
        const relocations = [_]Image.TestObject.TestRelocation{.{ .section = 2, .offset = 0, .symbol = 3, .type = if (builtin.cpu.arch == .aarch64) 257 else 1, .addend = 0 }};
        const encode = if (builtin.cpu.arch == .aarch64) Image.TestObject.encodeAarch64 else Image.TestObject.encode;
        break :elf try encode(allocator, &.{
            .{ .name = ".text", .flags = 6, .bytes = text },
            .{ .name = ".data", .flags = 3, .bytes = &@as([8]u8, @splat(0)), .addralign = 8 },
            .{ .name = ".bss", .type = 8, .flags = 3, .size = 8, .addralign = 8 },
        }, symbols[0..if (imported != null) 3 else 2], if (imported != null) &relocations else &.{});
    };
    defer allocator.free(object);
    return Image.build(allocator, &.{object}, .{ .keep_debug = false, .atoms = .whole });
}

/// The images `ctfeSelectionTest` selects among. They are built before the
/// test runs so an allocation-failure sweep covers only the selection's own
/// allocations: building an image allocates through an arena, whose growth
/// depends on whether the backing allocator extends a block in place.
const CtfeSelectionImages = struct {
    leaf: []align(16) u8,
    middle: []align(16) u8,
    unused: []align(16) u8,

    fn init(allocator: Allocator) backend.dev.UnitImage.BuildError!CtfeSelectionImages {
        const leaf = try ctfeSelectionTestImage(allocator, "leaf", "leaf_pointer", null, false);
        errdefer allocator.free(leaf);
        const middle = try ctfeSelectionTestImage(allocator, "middle", "callback", "leaf", false);
        errdefer allocator.free(middle);
        const unused = try ctfeSelectionTestImage(allocator, "unused", "unused_pointer", null, false);
        return .{ .leaf = leaf, .middle = middle, .unused = unused };
    }

    fn deinit(self: CtfeSelectionImages, allocator: Allocator) void {
        allocator.free(self.leaf);
        allocator.free(self.middle);
        allocator.free(self.unused);
    }
};

fn ctfeSelectionTest(allocator: Allocator, built: CtfeSelectionImages) (FinalizeError || error{ TestExpectedEqual, TestUnexpectedResult })!void {
    const leaf = built.leaf;
    const middle = built.middle;
    const unused = built.unused;
    var images = BoxyLinkedImages{ .allocator = allocator };
    defer images.deinit();
    const objects = [_]BoxyObject{
        .{ .module = @splat(1), .code = .{ .image = .{ .bytes = leaf, .code_locations = &.{0}, .function_metadata = &.{} } }, .hosted_symbols = &.{} },
        .{ .module = @splat(2), .code = .{ .image = .{ .bytes = middle, .code_locations = &.{0}, .function_metadata = &.{} } }, .hosted_symbols = &.{} },
        .{ .module = @splat(3), .code = .{ .image = .{ .bytes = unused, .code_locations = &.{0}, .function_metadata = &.{} } }, .hosted_symbols = &.{} },
    };
    try images.prepare(&objects, null);
    try images.prepare(&objects, null);
    try std.testing.expectEqual(@as(usize, 3), images.candidates.items.len);
    try std.testing.expectEqual(@as(usize, 0), images.images.items.len);
    const first = try images.select(allocator, &.{"callback"}, false, null);
    defer first.deinit(allocator);
    try std.testing.expectEqual(@as(usize, 2), first.indices.len);
    try std.testing.expectEqual(@as(usize, 2), images.images.items.len);
    try std.testing.expect(images.lookup("unused") == null);
    const Fn = *const fn () callconv(.c) i32;
    const callback: *const Fn = @ptrFromInt(images.lookup("callback").?);
    try std.testing.expectEqual(@as(i32, 42), callback.*());
    const second = try images.select(allocator, &.{"unused"}, false, null);
    defer second.deinit(allocator);
    // Growing the shared arrays must not invalidate the first program's ranges.
    try std.testing.expectEqual(@as(usize, 2), first.images.len);
    const leaf_location = first.codeAt(images.lookup("leaf").?) orelse return error.TestUnexpectedResult;
    try std.testing.expectEqualSlices(u8, objects[0].code.image.code_locations, leaf_location.locations.bytes);
    try std.testing.expect(first.codeAt(images.lookup("unused").?) == null);
    try std.testing.expectEqual(@as(i32, 42), callback.*());
    const again = try images.select(allocator, &.{"callback"}, false, null);
    defer again.deinit(allocator);
    try std.testing.expectEqualSlices(usize, first.indices, again.indices);
    try std.testing.expectEqual(@as(usize, 3), images.images.items.len);
}

test "CTFE image demand follows data callbacks" {
    if (comptime boxy_object_code != .image) return error.SkipZigTest;
    const built = try CtfeSelectionImages.init(std.testing.allocator);
    defer built.deinit(std.testing.allocator);
    try ctfeSelectionTest(std.testing.allocator, built);
}

test "CTFE image demand releases partial registrations and mappings on allocation failure" {
    if (comptime boxy_object_code != .image) return error.SkipZigTest;
    const built = try CtfeSelectionImages.init(std.testing.allocator);
    defer built.deinit(std.testing.allocator);
    try std.testing.checkAllAllocationFailures(std.testing.allocator, ctfeSelectionTest, .{built});
}

test "CTFE image demand keeps registration bindings independent of load order" {
    if (comptime boxy_object_code != .image) return error.SkipZigTest;
    const allocator = std.testing.allocator;
    const weak = try ctfeSelectionTestImage(allocator, "weak_root", "weak_pointer", "shared", true);
    defer allocator.free(weak);
    const first = try ctfeSelectionTestImage(allocator, "shared", "first_pointer", null, false);
    defer allocator.free(first);
    const second = try ctfeSelectionTestImage(allocator, "shared", "second_pointer", null, false);
    defer allocator.free(second);
    var images = BoxyLinkedImages{ .allocator = allocator };
    defer images.deinit();
    try images.prepare(&.{
        .{ .module = @splat(1), .code = .{ .image = .{ .bytes = weak, .code_locations = &.{0}, .function_metadata = &.{} } }, .hosted_symbols = &.{} },
        .{ .module = @splat(2), .code = .{ .image = .{ .bytes = first, .code_locations = &.{0}, .function_metadata = &.{} } }, .hosted_symbols = &.{} },
        .{ .module = @splat(3), .code = .{ .image = .{ .bytes = second, .code_locations = &.{0}, .function_metadata = &.{} } }, .hosted_symbols = &.{} },
    }, null);
    const later = try images.select(allocator, &.{"second_pointer"}, false, null);
    defer later.deinit(allocator);
    try std.testing.expect(images.lookup("shared") == null);
    const earlier = try images.select(allocator, &.{"shared"}, false, null);
    defer earlier.deinit(allocator);
    const expected = images.images.items[images.candidates.items[1].loaded_index.?].regionAddress(.block);
    try std.testing.expectEqual(expected, images.lookup("shared").?);
    const weak_selection = try images.select(allocator, &.{"weak_pointer"}, false, null);
    defer weak_selection.deinit(allocator);
    try std.testing.expectEqual(@as(usize, 1), weak_selection.indices.len);
    const pointer: *const usize = @ptrFromInt(images.lookup("weak_pointer").?);
    try std.testing.expectEqual(@as(usize, 0), pointer.*);
}

test "CTFE native emission uses worker callbacks and retains reusable code without its image" {
    if (comptime !backend.host_lir_codegen_available) return error.SkipZigTest;
    const allocator = std.testing.allocator;
    const tasks = base.post_check_task_executor;
    const ExecutorFixture = struct {
        lane: tasks.LaneState,
        completions: std.ArrayList(tasks.Completion) = .empty,
        callbacks: usize = 0,

        fn begin(context: *anyopaque) std.mem.Allocator.Error!*anyopaque {
            return context;
        }
        fn end(_: *anyopaque, _: *anyopaque) void {}
        fn submit(raw: *anyopaque, _: *anyopaque, task: tasks.Task) Allocator.Error!void {
            const self: *@This() = @ptrCast(@alignCast(raw));
            var scratch = base.SingleThreadArena.init(std.testing.allocator);
            defer scratch.deinit();
            self.callbacks += 1;
            const value = task.run(task.context, .{
                .id = 0,
                .allocator = std.testing.allocator,
                .scratch = scratch.allocator(),
                .lane_state = &self.lane,
            });
            try self.completions.append(std.testing.allocator, .{ .id = task.id, .worker_id = 0, .value = value });
        }
        fn receive(raw: *anyopaque, _: *anyopaque) tasks.Completion {
            const self: *@This() = @ptrCast(@alignCast(raw));
            return self.completions.orderedRemove(0);
        }
        fn tryReceive(_: *anyopaque, _: *anyopaque) ?tasks.Completion {
            return null;
        }
        fn executor(self: *@This()) tasks.Executor {
            return .{ .context = self, .worker_count = 1, .lane_count = 1, .beginFn = begin, .submitFn = submit, .receiveFn = receive, .tryReceiveFn = tryReceive, .endFn = end };
        }
    };
    var program = try LirProgram.Result.init(allocator, .native);
    defer program.deinit();
    const answer = try program.store.addLocal(.{ .layout_idx = .u64 });
    const ret = try program.store.addCFStmt(.{ .ret = .{ .value = answer } }, .test_fixture);
    const body = try program.store.addCFStmt(.{ .assign_literal = .{ .target = answer, .value = .{ .i64_literal = .{ .value = 42, .layout_idx = .u64 } }, .next = ret } }, .test_fixture);
    const proc = try program.store.addProcSpec(.{
        .name = .fromRaw(0),
        .identity = lir.LIR.ProcIdentity.forTest(901),
        .args = .empty(),
        .frame_locals = try program.store.addLocalSpan(&.{answer}),
        .body = .some(body),
        .ret_layout = .u64,
    }, .none);
    var timing = Timing.init(std.testing.io);
    var retained = block: {
        var executor = ExecutorFixture{ .lane = tasks.LaneState.init(allocator) };
        defer executor.lane.deinit();
        defer executor.completions.deinit(allocator);
        var strings = try backend.StaticStringData.build(allocator, &program.store, backend.dev.LirCodeGenMod.host_lir_codegen_target);
        defer strings.deinit();
        var codegen = try backend.HostLirCodeGen.init(allocator, &program.store, &program.layouts, strings.view(), roc_target.host_cpu.level());
        defer codegen.deinit();
        var artifacts = try DevProgram.compileProcedures(allocator, &codegen, &.{proc}, &.{}, .{ .strategy = .lss, .post_check_executor = executor.executor(), .timing = &timing });
        errdefer artifacts.deinit();
        try std.testing.expect(executor.callbacks > 0);
        try std.testing.expect(timing.snapshot().native_emission.procedures_emitted > 0);
        const entry = try codegen.generateEntrypointWrapper("ctfe_retained_leaf", proc, &.{}, .u64);
        try codegen.finishImage();
        var image = try backend.ExecutableMemory.initWithEntryOffset(codegen.getGeneratedCode(), 0);
        defer image.deinit();
        var result: u64 = 0;
        image.callRocABIAt(entry.offset, @ptrCast(&result), null);
        try std.testing.expectEqual(@as(u64, 42), result);
        break :block artifacts;
    };
    defer retained.deinit();
    // Every producer workspace, string table, and executable mapping is dead.
    // Only the same LIR domain and independently owned artifacts remain.
    for (0..2) |iteration| {
        if (iteration == 1) program.store.getProcSpecPtr(proc).native_code_revision += 1;
        var strings = try backend.StaticStringData.build(allocator, &program.store, backend.dev.LirCodeGenMod.host_lir_codegen_target);
        defer strings.deinit();
        var codegen = try backend.HostLirCodeGen.init(allocator, &program.store, &program.layouts, strings.view(), roc_target.host_cpu.level());
        defer codegen.deinit();
        var metrics: NativeProcCompiler.Metrics = .{};
        var runtime_artifacts = try NativeProcCompiler.run(backend.HostLirCodeGen, allocator, &codegen, &.{proc}, .{
            .target = backend.dev.LirCodeGenMod.host_lir_codegen_target,
            .reuse_same_program = &retained,
            .metrics_out = &metrics,
        });
        defer runtime_artifacts.deinit();
        if (iteration == 0) {
            try std.testing.expectEqual(@as(u64, 1), metrics.procedures_reused);
            try std.testing.expectEqual(@as(u64, 0), metrics.procedures_emitted);
        } else {
            try std.testing.expectEqual(@as(u64, 0), metrics.procedures_reused);
            try std.testing.expectEqual(@as(u64, 1), metrics.procedures_emitted);
            try std.testing.expectEqual(@as(u64, 1), metrics.rejected_revision);
        }
        const entry = try codegen.generateEntrypointWrapper("runtime_retained_leaf", proc, &.{}, .u64);
        try codegen.finishImage();
        var image = try backend.ExecutableMemory.initWithEntryOffset(codegen.getGeneratedCode(), 0);
        defer image.deinit();
        var result: u64 = 0;
        image.callRocABIAt(entry.offset, @ptrCast(&result), null);
        try std.testing.expectEqual(@as(u64, 42), result);
    }
}

test "shared compile-time debug replay sorts module root and event identities" {
    const allocator = std.testing.allocator;
    var events = DebugEvents{ .allocator = allocator };
    defer events.deinit();
    const inputs = [_]struct { module: u8, root: u32, message: []const u8 }{
        .{ .module = 2, .root = 0, .message = "last" },
        .{ .module = 1, .root = 1, .message = "second" },
        .{ .module = 1, .root = 0, .message = "first" },
        .{ .module = 1, .root = 1, .message = "third" },
    };
    for (inputs, 0..) |input, index| {
        const message = try allocator.dupe(u8, input.message);
        errdefer allocator.free(message);
        try events.events.append(allocator, .{ .module = .{ .bytes = @as([32]u8, @splat(input.module)) }, .root = @fromBackingInt(@intCast(input.root)), .sequence = index, .is_repl = false, .message = message });
    }
    const Output = struct {
        bytes: [128]u8 = undefined,
        len: usize = 0,
        fn write(raw: ?*anyopaque, message: []const u8) void {
            const self: *@This() = @ptrCast(@alignCast(raw.?));
            @memcpy(self.bytes[self.len..][0..message.len], message);
            self.len += message.len;
        }
    };
    var output = Output{};
    try events.replay(.{ .strategy = .lss, .stderr = .{ .context = &output, .write = Output.write } });
    try std.testing.expectEqualStrings("[dbg] first\n[dbg] second\n[dbg] third\n[dbg] last\n", output.bytes[0..output.len]);
}

test "completed frozen graphs rebase independent nested symbols" {
    const allocator = std.testing.allocator;
    var arena = base.SingleThreadArena.init(allocator);
    defer arena.deinit();
    const temporary = arena.allocator();
    const first = try static_data_exports.cloneStaticData(temporary, &.{
        .{ .symbol_name = "root_a", .bytes = &.{ 0, 0, 0, 0 }, .alignment = 4, .relocations = &.{.{ .offset = 0, .target_symbol_name = "backing_a", .target = .{ .data_symbol = @fromBackingInt(@intCast(1)) } }} },
        .{ .symbol_name = "backing_a", .bytes = "a", .alignment = 1 },
    });
    const second = try static_data_exports.cloneStaticData(temporary, &.{
        .{ .symbol_name = "root_b", .bytes = &.{ 0, 0, 0, 0 }, .alignment = 4, .relocations = &.{.{ .offset = 0, .target_symbol_name = "backing_b", .target = .{ .data_symbol = @fromBackingInt(@intCast(1)) } }} },
        .{ .symbol_name = "backing_b", .bytes = "b", .alignment = 1 },
    });
    var destination = std.ArrayList(static_data_exports.StaticDataExport).empty;
    defer destination.deinit(allocator);
    try appendFrozenGraph(allocator, &destination, first);
    try appendFrozenGraph(allocator, &destination, second);
    const owned = try static_data_exports.cloneStaticData(allocator, destination.items);
    defer static_data_exports.deinitStaticData(allocator, owned);
    try std.testing.expectEqual(@as(u32, 1), @backingInt(owned[0].relocations[0].target.data_symbol));
    try std.testing.expectEqual(@as(u32, 3), @backingInt(owned[2].relocations[0].target.data_symbol));
    try std.testing.expectEqualStrings("backing_a", owned[0].relocations[0].target_symbol_name);
    try std.testing.expectEqualStrings("backing_b", owned[2].relocations[0].target_symbol_name);
}

test "shared interpreter slots publish dependent strings and distinguish empty failures" {
    for ([_]?[]const u8{ null, "", "a failure message longer than the inline string representation" }) |failure| {
        try testInterpreterSlot(failure);
    }
}

fn testInterpreterSlot(failure_message: ?[]const u8) (FinalizeError || Interpreter.Error || error{ TestExpectedEqual, TestUnexpectedResult, TestExpectedError, TestUnexpectedError, DuplicateStaticDataSymbol, InvalidStaticDataAlignment, InvalidStaticDataRelocation, MissingStaticDataSymbol, UnresolvedStaticFunction })!void {
    const allocator = std.testing.allocator;
    var lowered = lir.CheckedPipeline.LoweredProgram{
        .lir_result = try LirProgram.Result.init(allocator, .native),
        .main_proc = null,
        .target_usize = .native,
        .runtime_value_schemas = lir.CheckedPipeline.RuntimeValueSchemaStore.init(allocator),
    };
    defer lowered.deinit();
    const result = &lowered.lir_result;
    const module_key: checked.ModuleId = .{};
    try result.appendLoweringModules(&.{module_key});
    const module_id = result.loweringModuleId(module_key).?;
    var checked_roots = std.ArrayList(checked.CompileTimeRoot).empty;
    defer checked_roots.deinit(allocator);
    const root_id: checked.ComptimeRootId = @fromBackingInt(@intCast(checked_roots.items.len));
    // This execution fixture consumes only root identity, never checked syntax.
    try checked_roots.append(allocator, .{ .id = root_id, .module_idx = 0, .kind = .constant, .source = undefined, .pattern = .none, .expr = undefined, .checked_type = undefined, .request_eligibility = .eligible, .payload = .pending });
    const failure_layout = try result.layouts.putStructFields(&.{ .{ .index = 0, .layout = .u8 }, .{ .index = 1, .layout = .str } });
    const struct_idx = result.layouts.getLayout(failure_layout).getStruct().idx;
    const failed_offset = result.layouts.getStructFieldOffsetByOriginalIndex(struct_idx, 0);
    const message_offset = result.layouts.getStructFieldOffsetByOriginalIndex(struct_idx, 1);
    const failure_slot: lir.LIR.StaticDataId = @fromBackingInt(@intCast(result.static_data_values.items.len));
    try result.static_data_values.append(allocator, .{
        .initializer = .none,
        .layout_idx = failure_layout,
        .compile_time_root = .{ .module = module_key, .root = .{ .checked = root_id }, .const_locator = null, .role = .{ .failure_message = .{
            .failed_field = 0,
            .message_field = 1,
            .failed_offset = failed_offset,
            .message_offset = message_offset,
        } } },
    });
    const value_plan: LirProgram.ConstPlanId = @fromBackingInt(@intCast(result.const_plans.items.len));
    try result.const_plans.append(allocator, .str);
    const value_slot: lir.LIR.StaticDataId = @fromBackingInt(@intCast(result.static_data_values.items.len));
    try result.static_data_values.append(allocator, .{
        .initializer = .none,
        .layout_idx = .str,
        .compile_time_root = .{ .module = module_key, .root = .{ .checked = root_id }, .const_locator = null, .role = .{ .value = .{ .failure_slot = failure_slot, .plan = value_plan } } },
    });
    const text = "a dependent root borrows this frozen string after its producer is dropped";
    const source_local = try result.store.addLocal(.{ .layout_idx = .str });
    const source_ret = try result.store.addCFStmt(.{ .ret = .{ .value = source_local } }, .test_fixture);
    const source_body = try result.store.addCFStmt(.{ .assign_literal = .{
        .target = source_local,
        .value = .{ .str_literal = .{ .backing = try result.store.insertString(text), .offset = 0, .len = text.len } },
        .next = source_ret,
    } }, .test_fixture);
    const source_proc = try result.store.addProcSpec(.{ .name = .fromRaw(0), .identity = lir.LIR.ProcIdentity.forTest(3), .args = .empty(), .frame_locals = try result.store.addLocalSpan(&.{source_local}), .body = .some(source_body), .ret_layout = .str }, .none);
    const consumer_local = try result.store.addLocal(.{ .layout_idx = .str });
    const consumer_ret = try result.store.addCFStmt(.{ .ret = .{ .value = consumer_local } }, .test_fixture);
    const live_int = try result.store.addLocal(.{ .layout_idx = .u64 });
    const live_float = try result.store.addLocal(.{ .layout_idx = .f64 });
    const expected_int = try result.store.addLocal(.{ .layout_idx = .u64 });
    const expected_float = try result.store.addLocal(.{ .layout_idx = .f64 });
    const equal_int = try result.store.addLocal(.{ .layout_idx = .bool });
    const equal_float = try result.store.addLocal(.{ .layout_idx = .bool });
    const crash_text = "suspended consumer locals changed";
    const corrupt = try result.store.addCFStmt(.{ .crash = .{ .msg = .{ .literal = try result.store.insertString(crash_text) } } }, .test_fixture);
    const float_branch = try result.store.addCFStmt(.{ .switch_stmt = .{ .cond = equal_float, .branches = try result.store.addCFSwitchBranches(&.{.{ .value = 1, .body = consumer_ret }}), .default_branch = corrupt } }, .test_fixture);
    const float_compare = try result.store.addCFStmt(.{ .assign_low_level = .{ .target = equal_float, .op = .num_is_eq, .rc_effect = try result.store.addRcEffect(.{}), .args = try result.store.addLocalSpan(&.{ live_float, expected_float }), .next = float_branch } }, .test_fixture);
    const int_branch = try result.store.addCFStmt(.{ .switch_stmt = .{ .cond = equal_int, .branches = try result.store.addCFSwitchBranches(&.{.{ .value = 1, .body = float_compare }}), .default_branch = corrupt } }, .test_fixture);
    const int_compare = try result.store.addCFStmt(.{ .assign_low_level = .{ .target = equal_int, .op = .num_is_eq, .rc_effect = try result.store.addRcEffect(.{}), .args = try result.store.addLocalSpan(&.{ live_int, expected_int }), .next = int_branch } }, .test_fixture);
    const expected_float_stmt = try result.store.addCFStmt(.{ .assign_literal = .{ .target = expected_float, .value = .{ .f64_literal = 13.25 }, .next = int_compare } }, .test_fixture);
    const expected_int_stmt = try result.store.addCFStmt(.{ .assign_literal = .{ .target = expected_int, .value = .{ .i64_literal = .{ .value = 12345, .layout_idx = .u64 } }, .next = expected_float_stmt } }, .test_fixture);
    const consumer_load = try result.store.addCFStmt(.{ .assign_literal = .{ .target = consumer_local, .value = .{ .static_data = .{ .id = value_slot } }, .next = expected_int_stmt } }, .test_fixture);
    const input_int = try result.store.addLocal(.{ .layout_idx = .u64 });
    const addend_int = try result.store.addLocal(.{ .layout_idx = .u64 });
    const input_float = try result.store.addLocal(.{ .layout_idx = .f64 });
    const addend_float = try result.store.addLocal(.{ .layout_idx = .f64 });
    const live_float_stmt = try result.store.addCFStmt(.{ .assign_low_level = .{ .target = live_float, .op = .num_float_add, .rc_effect = try result.store.addRcEffect(.{}), .args = try result.store.addLocalSpan(&.{ input_float, addend_float }), .next = consumer_load } }, .test_fixture);
    const live_int_stmt = try result.store.addCFStmt(.{ .assign_low_level = .{ .target = live_int, .op = .num_int_add_wrap, .rc_effect = try result.store.addRcEffect(.{}), .args = try result.store.addLocalSpan(&.{ input_int, addend_int }), .next = live_float_stmt } }, .test_fixture);
    const float_addend_stmt = try result.store.addCFStmt(.{ .assign_literal = .{ .target = addend_float, .value = .{ .f64_literal = 3.25 }, .next = live_int_stmt } }, .test_fixture);
    const float_input_stmt = try result.store.addCFStmt(.{ .assign_literal = .{ .target = input_float, .value = .{ .f64_literal = 10.0 }, .next = float_addend_stmt } }, .test_fixture);
    const int_addend_stmt = try result.store.addCFStmt(.{ .assign_literal = .{ .target = addend_int, .value = .{ .i64_literal = .{ .value = 345, .layout_idx = .u64 } }, .next = float_input_stmt } }, .test_fixture);
    const consumer_body = try result.store.addCFStmt(.{ .assign_literal = .{ .target = input_int, .value = .{ .i64_literal = .{ .value = 12000, .layout_idx = .u64 } }, .next = int_addend_stmt } }, .test_fixture);
    const consumer_proc = try result.store.addProcSpec(.{ .name = .fromRaw(1), .identity = lir.LIR.ProcIdentity.forTest(2), .args = .empty(), .frame_locals = try result.store.addLocalSpan(&.{ consumer_local, live_int, live_float, expected_int, expected_float, equal_int, equal_float, input_int, addend_int, input_float, addend_float }), .body = .some(consumer_body), .ret_layout = .str }, .none);
    try lir.ComptimeValueGuards.insert(allocator, result, null);

    const failure_size = result.layouts.layoutSize(result.layouts.getLayout(failure_layout));
    const zeros = try allocator.alloc(u8, failure_size);
    defer allocator.free(zeros);
    @memset(zeros, 0);
    const failure_name = try LirProgram.staticDataSymbolName(allocator, failure_slot);
    defer allocator.free(failure_name);
    const value_name = try LirProgram.staticDataSymbolName(allocator, value_slot);
    defer allocator.free(value_name);
    const materialized = try static_data_exports.cloneStaticData(allocator, &.{
        .{ .symbol_name = failure_name, .value_id = failure_slot, .bytes = zeros, .alignment = @alignOf(usize) },
        .{ .symbol_name = value_name, .value_id = value_slot, .bytes = zeros[0..@sizeOf(builtins.str.RocStr)], .alignment = @alignOf(usize) },
    });
    var image = try backend.StaticDataImage.init(allocator, materialized);
    const addresses = try image.lirValueAddresses(allocator, 2);
    const owner = try allocator.create(InterpreterProgram);
    owner.allocator = allocator;
    owner.shared_slots = null;
    owner.timing_io = null;
    owner.slots = .{ .allocator = allocator, .materialized = materialized, .image = image, .addresses = addresses, .publication = try PublicationSlots.init(allocator, result), .export_positions = try StaticSlotEnvironment.exportPositions(allocator, materialized, addresses.len) };
    owner.host = CompilerHost.init(allocator);
    owner.shared_callable_owner = null;
    owner.callable_images = 0;
    owner.base_callables_ready = false;
    owner.idle_forks = .empty;
    owner.active_forks = 0;
    owner.static_strings = try Interpreter.buildStaticStrings(allocator, &result.store);
    owner.interpreter = try Interpreter.init(allocator, &result.store, &result.layouts, owner.static_strings.view(), owner.host.ops());
    owner.host.bindInterpreter(&owner.interpreter);
    owner.callable_owner = .forInterpreter(&owner.interpreter);
    defer owner.deinit();
    owner.refreshCallableMetadata();
    if (failure_message) |message| {
        try owner.slots.publishFailure(&lowered, module_id, .{ .checked = root_id }, .{ .message = message, .kind = .crash }, .{ .resolve = InterpreterProgram.resolveFunction });
        const bytes: [*]const u8 = @ptrFromInt(addresses[0]);
        try std.testing.expectEqual(@as(u8, 1), bytes[failed_offset]);
        const stored: *const builtins.str.RocStr = @ptrCast(@alignCast(bytes + message_offset));
        try std.testing.expectEqualStrings(message, stored.asSlice());
        try std.testing.expectError(error.Crash, owner.interpreter.eval(.{ .proc_id = consumer_proc, .ret_layout = .str }));
        try std.testing.expectEqualStrings(message, owner.interpreter.getCrashMessage());
    } else {
        const value = try owner.interpreter.eval(.{ .proc_id = source_proc, .ret_layout = .str });
        try owner.publishRoot(&lowered, module_id, .{ .checked = root_id }, .{
            .ret_layout = .str,
            .plan = value_plan,
        }, value.value, null);
        owner.interpreter.dropValue(value.value, .str);
        const dependent = try owner.interpreter.eval(.{ .proc_id = consumer_proc, .ret_layout = .str });
        defer owner.interpreter.dropValue(dependent.value, .str);
        const stored: *const builtins.str.RocStr = @ptrCast(@alignCast(dependent.value.ptr));
        try std.testing.expectEqualStrings(text, stored.asSlice());
        const bytes: [*]const u8 = @ptrFromInt(addresses[0]);
        try std.testing.expectEqual(@as(u8, 0), bytes[failed_offset]);
    }
}

// Runtime-only fixture: checked syntax/type/template fields are never consumed;
// their undefined values distinguish them from the explicit runtime IDs below.
test "shared frozen erased callables execute on interpreter dev and LLVM" {
    const allocator = std.testing.allocator;
    var program = try LirProgram.Result.init(allocator, .native);
    defer program.deinit();
    const erased_layout = try program.layouts.insertErasedCallable();
    const closure_slot: lir.LIR.StaticDataId = @fromBackingInt(@intCast(program.static_data_values.items.len));
    try program.static_data_values.append(allocator, .{ .initializer = .none, .layout_idx = erased_layout });
    const capture_arg = try program.store.addLocal(.{ .layout_idx = .opaque_ptr });
    const reuse_arg = try program.store.addLocal(.{ .layout_idx = erased_layout });
    const answer = try program.store.addLocal(.{ .layout_idx = .bool });
    const worker_ret = try program.store.addCFStmt(.{ .ret = .{ .value = answer } }, .test_fixture);
    const worker_body = try program.store.addCFStmt(.{ .assign_literal = .{ .target = answer, .value = .{ .i64_literal = .{ .value = 1, .layout_idx = .bool } }, .next = worker_ret } }, .test_fixture);
    const arg_plan = try program.store.internErasedCallArgsPlan(&program.layouts, &.{});
    const worker = try program.store.addProcSpec(.{
        .name = .fromRaw(55),
        .identity = lir.LIR.ProcIdentity.forTest(2),
        .abi = .erased_callable,
        .args = try program.store.addLocalSpan(&.{ capture_arg, reuse_arg }),
        .erased_capture_arg = .of(capture_arg),
        .erased_reuse_arg = .of(reuse_arg),
        .erased_call_args = .of(arg_plan),
        .frame_locals = try program.store.addLocalSpan(&.{ capture_arg, reuse_arg, answer }),
        .body = .some(worker_body),
        .ret_layout = .bool,
    }, .none);
    const closure = try program.store.addLocal(.{ .layout_idx = erased_layout });
    const call_result = try program.store.addLocal(.{ .layout_idx = .bool });
    const caller_ret = try program.store.addCFStmt(.{ .ret = .{ .value = call_result } }, .test_fixture);
    const call = try program.store.addCFStmt(.{ .assign_call_erased = .{
        .target = call_result,
        .data = try program.store.addStmtRow(lir.LIR.ErasedCallData, .{
            .closure = closure,
            .args = .empty(),
            .arg_plan = arg_plan,
        }),
        .next = caller_ret,
    } }, .test_fixture);
    const caller_body = try program.store.addCFStmt(.{ .assign_literal = .{ .target = closure, .value = .{ .static_data = .{ .id = closure_slot } }, .next = call } }, .test_fixture);
    const caller = try program.store.addProcSpec(.{ .name = .fromRaw(56), .identity = lir.LIR.ProcIdentity.forTest(1), .args = .empty(), .frame_locals = try program.store.addLocalSpan(&.{ closure, call_result }), .body = .some(caller_body), .ret_layout = .bool }, .none);
    const closure_plan: LirProgram.ConstPlanId = @fromBackingInt(@intCast(program.const_plans.items.len));
    const erased_set: LirProgram.ErasedFnsId = @fromBackingInt(@intCast(program.erased_fns.items.len));
    try program.const_plans.append(allocator, .{ .erased_fn = erased_set });
    const capture_plan: LirProgram.ConstPlanId = @fromBackingInt(@intCast(program.const_plans.items.len));
    try program.const_plans.append(allocator, .str);
    const captures = try allocator.dupe(LirProgram.CaptureSlot, &.{.{ .id = undefined, .kind = .lexical, .slot = 0, .ty = undefined, .plan = capture_plan, .storage = .value }});
    const entries = try allocator.dupe(LirProgram.ErasedFn, &.{.{
        .entry = worker,
        .capture_layout = .str,
        .template = .{ .fn_def = undefined, .source_fn_ty = undefined, .source_fn_key = undefined },
        .captures = captures,
        .on_drop = .{ .rc_helper = .{ .op = .host_drop, .layout_idx = .str } },
    }});
    try program.erased_fns.append(allocator, .{ .layout = erased_layout, .entries = entries });
    const slot_name = try LirProgram.staticDataSymbolName(allocator, closure_slot);
    defer allocator.free(slot_name);
    const proc_name = try static_data_exports.procSymbolName(allocator, program.store.getProcSpecImmediate(worker).identity);
    defer allocator.free(proc_name);
    const word = @sizeOf(usize);
    var payload_bytes: [4 * word + @sizeOf(builtins.str.RocStr)]u8 = @splat(0);
    const capture_str = builtins.str.RocStr.fromSliceSmall("capture");
    @memcpy(payload_bytes[4 * word ..], std.mem.asBytes(&capture_str));
    const drop_name = try static_data_exports.atomicRcHelperSymbolName(allocator, &program.layouts, .{ .op = .host_drop, .layout_idx = .str });
    defer allocator.free(drop_name);
    const exports = try static_data_exports.cloneStaticData(allocator, &.{
        .{ .symbol_name = slot_name, .value_id = closure_slot, .bytes = &(@as([word]u8, @splat(0))), .alignment = @alignOf(usize), .relocations = &.{.{ .offset = 0, .target_symbol_name = "closure_payload", .target = .{ .data_symbol = @fromBackingInt(@intCast(1)) }, .addend = 2 * word }} },
        .{ .symbol_name = "closure_payload", .bytes = &payload_bytes, .alignment = builtins.erased_callable.payload_alignment, .relocations = &.{ .{ .offset = 2 * word, .target_symbol_name = proc_name, .kind = .function_pointer, .procedure = .some(worker), .callable_capture_offset = .some(builtins.erased_callable.capture_offset) }, .{ .offset = 3 * word, .target_symbol_name = drop_name, .kind = .function_pointer, .rc_helper = .{ .op = .host_drop, .layout_idx = .str } } } },
    });
    defer static_data_exports.deinitStaticData(allocator, exports);
    const StaticInterpreterData = @import("interpreter_static_data.zig").InterpreterStaticData;
    var data = try StaticInterpreterData.init(allocator, exports, 1);
    defer data.deinit();
    var host = CompilerHost.init(allocator);
    defer host.deinit();
    var static_strings = try Interpreter.buildStaticStrings(allocator, &program.store);
    defer static_strings.deinit();
    var interpreter = try Interpreter.init(allocator, &program.store, &program.layouts, static_strings.view(), host.ops());
    defer interpreter.deinit();
    host.bindInterpreter(&interpreter);
    data.install(&interpreter);
    data.ownByInterpreter(&interpreter);
    const first = try interpreter.eval(.{ .proc_id = caller, .ret_layout = .bool });
    try std.testing.expectEqual(@as(u8, 1), first.value.read(u8));
    const root_value = @import("value.zig").Value{ .ptr = @ptrFromInt(data.addresses[0]) };
    const payload_ptr: [*]u8 = @ptrFromInt(root_value.read(usize));
    // A caller of the erased-callable ABI passes its own RocOps, which tell the
    // callable nothing about the interpreter that owns it.
    var foreign_host = CompilerHost.init(allocator);
    defer foreign_host.deinit();
    foreign_host.bindInterpreter(&interpreter);
    const payload = builtins.erased_callable.payloadPtr(payload_ptr);
    var direct_answer: u8 = 0;
    var out_desc: ?*const anyopaque = null;
    payload.callable_fn_ptr(foreign_host.ops(), @ptrCast(&direct_answer), null, builtins.erased_callable.capturePtr(payload_ptr), null, &out_desc);
    try std.testing.expectEqual(@as(u8, 1), direct_answer);
    const Resolver = struct {
        fn resolve(_: ?*anyopaque, ptr: [*]u8) (Allocator.Error || error{RuntimeError})!NativeRootExport.CallableResolution {
            const value = Interpreter.interpretedCallable(ptr).?;
            return .{ .proc = value.proc, .capture_ptr = value.capture_ptr };
        }
    };
    const copied = try NativeRootExport.freezeRoot(allocator, &program, closure_slot, .{
        .root_order = 0,
        .owner = .first,
        .request = .{ .order = 0, .module_idx = 0, .kind = .compile_time_constant, .source = undefined, .checked_type = undefined, .abi = .compile_time, .exposure = .private },
        .proc = caller,
        .ret_layout = erased_layout,
        .ret_type = undefined,
        .plan = closure_plan,
    }, root_value, .{ .context = &interpreter, .resolve = Resolver.resolve });
    defer static_data_exports.deinitStaticData(allocator, copied);
    var copied_data = try StaticInterpreterData.init(allocator, copied, 1);
    defer copied_data.deinit();
    copied_data.install(&interpreter);
    copied_data.ownByInterpreter(&interpreter);
    const second = try interpreter.eval(.{ .proc_id = caller, .ret_layout = .bool });
    try std.testing.expectEqual(@as(u8, 1), second.value.read(u8));
    // Execute only the mapped graph and its image-local procedure identities.
    // This is the same installation boundary used by interpreter shims.
    const image_bytes = try allocator.alignedAlloc(u8, collections.max_roc_alignment, 1024 * 1024);
    defer allocator.free(image_bytes);
    var fba = std.heap.FixedBufferAllocator.init(image_bytes);
    const header = try fba.allocator().create(lir.LirImage.Header);
    const image_program = try lir.LirImage.copyProgramWithStaticDataIntoBuffer(fba.allocator(), image_bytes.ptr, image_bytes.len, .mapped, &program, &.{.{ .ordinal = 0, .root_proc = caller }}, copied);
    try image_program.fillHeader(header, fba.end_index);
    var view = try lir.LirImage.viewMappedImageWithAllocator(header, image_bytes.ptr, fba.end_index, .native, allocator);
    defer view.deinit();
    var mapped_data = try StaticInterpreterData.init(allocator, view.static_data, view.static_data_value_count);
    defer mapped_data.deinit();
    var mapped_static_strings = try Interpreter.buildStaticStrings(allocator, &view.store);
    defer mapped_static_strings.deinit();
    var mapped_interpreter = try Interpreter.init(allocator, &view.store, &view.layouts, mapped_static_strings.view(), host.ops());
    defer mapped_interpreter.deinit();
    host.bindInterpreter(&mapped_interpreter);
    mapped_data.install(&mapped_interpreter);
    mapped_data.ownByInterpreter(&mapped_interpreter);
    var mapped_answer: u8 = 0;
    _ = try mapped_interpreter.runEntrypoint(&view, 0, null, @ptrCast(&mapped_answer));
    try std.testing.expectEqual(@as(u8, 1), mapped_answer);

    const Inspected = @import("inspected.zig");
    const roots = [_]Inspected.BoolRoot{.{ .symbol_name = "test_frozen_erased", .proc = caller, .arg_layouts = &.{}, .ret_layout = .bool }};
    const module = Inspected.BoolRootModule{ .store = &program.store, .layouts = &program.layouts, .erased_capture_prefix = program.erased_capture_prefix, .roots = &roots, .static_data = .{ .exports = copied, .value_count = 1 } };
    if (comptime backend.host_lir_codegen_available) {
        var dev_result = try Inspected.devEvalBoolRootModule(allocator, module, null, 1);
        defer dev_result.deinit(allocator);
        try std.testing.expect(dev_result.results[0].outcome.passed);
    }
    if (comptime builtin.os.tag != .freestanding) {
        const llvm_batch = try Inspected.llvmEvalBoolRootModules(allocator, &.{module}, .speed, .{});
        defer allocator.free(llvm_batch.expect_counts);
        defer Inspected.deinitBoolRootEvalResults(allocator, llvm_batch.results);
        try std.testing.expect(llvm_batch.results[0].outcome.passed);
    }
    // Exercise the inspected-run ownership path with procedure and drop-helper
    // relocations, then return a separate frozen string through its Str ABI.
    const result_slot: lir.LIR.StaticDataId = @fromBackingInt(@intCast(program.static_data_values.items.len));
    try program.static_data_values.append(allocator, .{ .initializer = .none, .layout_idx = .str });
    const inspected_closure = try program.store.addLocal(.{ .layout_idx = erased_layout });
    const inspected_bool = try program.store.addLocal(.{ .layout_idx = .bool });
    const inspected_str = try program.store.addLocal(.{ .layout_idx = .str });
    const inspected_ret = try program.store.addCFStmt(.{ .ret = .{ .value = inspected_str } }, .test_fixture);
    const inspected_load = try program.store.addCFStmt(.{ .assign_literal = .{ .target = inspected_str, .value = .{ .static_data = .{ .id = result_slot } }, .next = inspected_ret } }, .test_fixture);
    const inspected_call = try program.store.addCFStmt(.{ .assign_call_erased = .{
        .target = inspected_bool,
        .data = try program.store.addStmtRow(lir.LIR.ErasedCallData, .{
            .closure = inspected_closure,
            .args = .empty(),
            .arg_plan = arg_plan,
        }),
        .next = inspected_load,
    } }, .test_fixture);
    const inspected_body = try program.store.addCFStmt(.{ .assign_literal = .{ .target = inspected_closure, .value = .{ .static_data = .{ .id = closure_slot } }, .next = inspected_call } }, .test_fixture);
    const inspected_root = try program.store.addProcSpec(.{ .name = .fromRaw(57), .identity = lir.LIR.ProcIdentity.forTest(1), .args = .empty(), .frame_locals = try program.store.addLocalSpan(&.{ inspected_closure, inspected_bool, inspected_str }), .body = .some(inspected_body), .ret_layout = .str }, .none);
    const result_name = try LirProgram.staticDataSymbolName(allocator, result_slot);
    defer allocator.free(result_name);
    const result_str = builtins.str.RocStr.fromSliceSmall("relocated");
    const inspected_exports = try allocator.alloc(LirProgram.StaticDataExport, copied.len + 1);
    defer allocator.free(inspected_exports);
    @memcpy(inspected_exports[0..copied.len], copied);
    inspected_exports[copied.len] = .{ .symbol_name = result_name, .value_id = result_slot, .bytes = std.mem.asBytes(&result_str), .alignment = @alignOf(usize), .relocations = &.{} };
    const InspectedRun = @import("inspected_run.zig");
    inline for (.{ InspectedRun.Backend.interpreter, .dev, .llvm }) |kind| {
        if (comptime kind == .dev and !backend.host_lir_codegen_available) continue;
        if (comptime kind != .interpreter and builtin.os.tag == .freestanding) continue;
        const result = try InspectedRun.run(allocator, kind, .{ .store = &program.store, .layouts = &program.layouts, .erased_capture_prefix = program.erased_capture_prefix, .main_proc = inspected_root, .static_data = inspected_exports, .static_data_value_count = 2 }, if (kind == .interpreter) .reject else {});
        defer result.deinit(allocator);
        try std.testing.expect(result.outcome == .returned);
        try std.testing.expectEqualStrings("relocated", result.outcome.returned);
    }
}

// Each backend receives bytes encoded for its explicit pointer width. The root
// has no initializer: execution must consume the supplied frozen slot.
test "inspected runners consume frozen string slots on every backend" {
    const InspectedRun = @import("inspected_run.zig");
    const allocator = std.testing.allocator;
    inline for (.{ InspectedRun.Backend.interpreter, .dev, .wasm, .llvm }) |kind| {
        if (comptime kind == .dev and !backend.host_lir_codegen_available) continue;
        if (comptime kind != .interpreter and builtin.os.tag == .freestanding) continue;
        const width: base.target.TargetUsize = if (kind == .wasm) .u32 else .native;
        var program = try LirProgram.Result.init(allocator, width);
        defer program.deinit();
        const slot: lir.LIR.StaticDataId = @fromBackingInt(@intCast(program.static_data_values.items.len));
        try program.static_data_values.append(allocator, .{ .initializer = .none, .layout_idx = .str });
        const value = try program.store.addLocal(.{ .layout_idx = .str });
        const ret = try program.store.addCFStmt(.{ .ret = .{ .value = value } }, .test_fixture);
        const body = try program.store.addCFStmt(.{ .assign_literal = .{ .target = value, .value = .{ .static_data = .{ .id = slot } }, .next = ret } }, .test_fixture);
        const root = try program.store.addProcSpec(.{ .name = .fromRaw(101), .identity = lir.LIR.ProcIdentity.forTest(1), .args = .empty(), .frame_locals = try program.store.addLocalSpan(&.{value}), .body = .some(body), .ret_layout = .str }, .none);
        const name = try LirProgram.staticDataSymbolName(allocator, slot);
        defer allocator.free(name);
        const bytes = try allocator.alloc(u8, 3 * width.size());
        defer allocator.free(bytes);
        @memset(bytes, 0);
        @memcpy(bytes[0..6], "frozen");
        bytes[bytes.len - 1] = 0x80 | 6;
        const exports = [_]LirProgram.StaticDataExport{.{ .symbol_name = name, .value_id = slot, .bytes = bytes, .alignment = width.size(), .relocations = &.{} }};
        const result = try InspectedRun.run(allocator, kind, .{ .store = &program.store, .layouts = &program.layouts, .erased_capture_prefix = program.erased_capture_prefix, .main_proc = root, .static_data = &exports, .static_data_value_count = 1 }, if (kind == .interpreter) .reject else {});
        defer result.deinit(allocator);
        try std.testing.expect(result.outcome == .returned);
        try std.testing.expectEqualStrings("frozen", result.outcome.returned);
    }
}

// No target has a float remainder instruction, so the object LLVM compiles
// calls the C math library for one, and the in-process loader has to bind that
// call. Each operand is derived from the root's argument, which only exists
// when the root runs, so the remainder cannot be folded away before then.
test "LLVM test roots run a float remainder in process" {
    if (comptime builtin.os.tag == .freestanding) return error.SkipZigTest;
    const Inspected = @import("inspected.zig");
    const allocator = std.testing.allocator;
    var program = try LirProgram.Result.init(allocator, .native);
    defer program.deinit();
    const store = &program.store;

    var roots: [2]Inspected.BoolRoot = undefined;
    inline for (.{ lir.LIR.LiteralValue{ .f64_literal = 7.5 }, lir.LIR.LiteralValue{ .f32_literal = 7.5 } }, 0..) |dividend_literal, index| {
        const wide = index == 0;
        const float_layout: @FieldType(Inspected.BoolRoot, "ret_layout") = if (wide) .f64 else .f32;
        const offset = try store.addLocal(.{ .layout_idx = float_layout });
        const dividend_base = try store.addLocal(.{ .layout_idx = float_layout });
        const dividend = try store.addLocal(.{ .layout_idx = float_layout });
        const divisor_base = try store.addLocal(.{ .layout_idx = float_layout });
        const divisor = try store.addLocal(.{ .layout_idx = float_layout });
        const remainder = try store.addLocal(.{ .layout_idx = float_layout });
        const expected = try store.addLocal(.{ .layout_idx = float_layout });
        const matches = try store.addLocal(.{ .layout_idx = .bool });

        const ret = try store.addCFStmt(.{ .ret = .{ .value = matches } }, .test_fixture);
        const compare = try store.addLowLevelStmt(matches, .num_is_eq, &.{ remainder, expected }, ret, .test_fixture);
        const expect_literal = try store.addCFStmt(.{ .assign_literal = .{
            .target = expected,
            .value = if (wide) .{ .f64_literal = 1.5 } else .{ .f32_literal = 1.5 },
            .next = compare,
        } }, .test_fixture);
        const rem = try store.addLowLevelStmt(remainder, .num_rem_by, &.{ dividend, divisor }, expect_literal, .test_fixture);
        const add_divisor = try store.addLowLevelStmt(divisor, .num_float_add, &.{ offset, divisor_base }, rem, .test_fixture);
        const divisor_literal = try store.addCFStmt(.{ .assign_literal = .{
            .target = divisor_base,
            .value = if (wide) .{ .f64_literal = 2.0 } else .{ .f32_literal = 2.0 },
            .next = add_divisor,
        } }, .test_fixture);
        const add_dividend = try store.addLowLevelStmt(dividend, .num_float_add, &.{ offset, dividend_base }, divisor_literal, .test_fixture);
        const body = try store.addCFStmt(.{ .assign_literal = .{
            .target = dividend_base,
            .value = dividend_literal,
            .next = add_dividend,
        } }, .test_fixture);
        const proc = try store.addProcSpec(.{
            .name = .fromRaw(201 + index),
            .identity = lir.LIR.ProcIdentity.forTest(@intCast(index + 1)),
            .args = try store.addLocalSpan(&.{offset}),
            .frame_locals = try store.addLocalSpan(&.{ offset, dividend_base, dividend, divisor_base, divisor, remainder, expected, matches }),
            .body = .some(body),
            .ret_layout = .bool,
        }, .none);
        roots[index] = .{
            .symbol_name = if (wide) "test_float_rem_f64" else "test_float_rem_f32",
            .proc = proc,
            .arg_layouts = if (wide) &.{.f64} else &.{.f32},
            .ret_layout = .bool,
        };
    }

    const module = Inspected.BoolRootModule{ .store = &program.store, .layouts = &program.layouts, .erased_capture_prefix = program.erased_capture_prefix, .roots = &roots };
    inline for (.{ Inspected.LlvmTestOpt.size, Inspected.LlvmTestOpt.speed }) |opt| {
        const batch = try Inspected.llvmEvalBoolRootModules(allocator, &.{module}, opt, .{});
        defer allocator.free(batch.expect_counts);
        const results = batch.results;
        defer Inspected.deinitBoolRootEvalResults(allocator, results);
        try std.testing.expectEqual(roots.len, results.len);
        for (results) |result| {
            try std.testing.expect(result.outcome == .passed);
            try std.testing.expect(result.outcome.passed);
        }
    }
}
