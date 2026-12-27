//! Shared test harness: compile an app and lower it all the way to LIR,
//! asserting no checker errors and no ARC borrow-certifier violation. The
//! certifier runs inside `lowerCheckedModulesToLir` and panics on any
//! violation, so returning normally is the assertion.

const std = @import("std");
const base = @import("base");
const compiler_identity = @import("compiler_identity");
const check = @import("check");
const collections = @import("collections");
const eval = @import("eval");
const layout = @import("layout");
const lir = @import("lir");
const postcheck = @import("postcheck");
const roc_target = @import("roc_target");
const static_materialization = @import("static_data");

const Coordinator = @import("../coordinator.zig").Coordinator;
const CoreCtx = @import("ctx").CoreCtx;

const ReverseCompletionExecutor = struct {
    inner: base.post_check_task_executor.Executor,
    completion_buffer: []base.post_check_task_executor.Completion,
    inner_session: ?base.post_check_task_executor.Session = null,
    inner_outstanding: usize = 0,
    buffered_len: usize = 0,

    fn begin(context: *anyopaque) std.mem.Allocator.Error!*anyopaque {
        const self: *ReverseCompletionExecutor = @ptrCast(@alignCast(context));
        std.debug.assert(self.inner_session == null);
        std.debug.assert(self.completion_buffer.len >= self.inner.worker_count);
        self.inner_session = try self.inner.begin();
        self.inner_outstanding = 0;
        self.buffered_len = 0;
        return context;
    }

    fn submit(
        context: *anyopaque,
        _: *anyopaque,
        task: base.post_check_task_executor.Task,
    ) std.mem.Allocator.Error!void {
        const self: *ReverseCompletionExecutor = @ptrCast(@alignCast(context));
        if (self.inner_session) |*session| {
            try session.submit(task);
            self.inner_outstanding += 1;
        } else {
            @panic("reverse post-check executor submitted outside a session");
        }
    }

    fn receive(context: *anyopaque, _: *anyopaque) base.post_check_task_executor.Completion {
        const self: *ReverseCompletionExecutor = @ptrCast(@alignCast(context));
        if (self.buffered_len == 0) {
            if (self.inner_session) |*session| {
                std.debug.assert(self.inner_outstanding > 0);
                std.debug.assert(self.inner_outstanding <= self.completion_buffer.len);
                while (self.inner_outstanding > 0) {
                    self.completion_buffer[self.buffered_len] = session.receive();
                    self.buffered_len += 1;
                    self.inner_outstanding -= 1;
                }
            } else {
                @panic("reverse post-check executor received outside a session");
            }
        }

        self.buffered_len -= 1;
        return self.completion_buffer[self.buffered_len];
    }

    fn tryReceive(_: *anyopaque, _: *anyopaque) ?base.post_check_task_executor.Completion {
        return null;
    }

    fn end(context: *anyopaque, _: *anyopaque) void {
        const self: *ReverseCompletionExecutor = @ptrCast(@alignCast(context));
        std.debug.assert(self.buffered_len == 0);
        std.debug.assert(self.inner_outstanding == 0);
        if (self.inner_session) |*session| {
            session.end();
        } else {
            @panic("reverse post-check executor ended outside a session");
        }
        self.inner_session = null;
    }

    fn executor(self: *ReverseCompletionExecutor) base.post_check_task_executor.Executor {
        return .{
            .context = self,
            .worker_count = self.inner.worker_count,
            .lane_count = self.inner.lane_count,
            .beginFn = ReverseCompletionExecutor.begin,
            .submitFn = ReverseCompletionExecutor.submit,
            .receiveFn = ReverseCompletionExecutor.receive,
            .tryReceiveFn = ReverseCompletionExecutor.tryReceive,
            .endFn = ReverseCompletionExecutor.end,
        };
    }
};

var shared_test_builtins: ?eval.BuiltinModules = null;
var shared_test_builtins_mutex: std.Io.Mutex = .init;

fn sharedBuiltinModules() eval.BuiltinModules.InitError!*eval.BuiltinModules {
    shared_test_builtins_mutex.lockUncancelable(std.testing.io);
    defer shared_test_builtins_mutex.unlock(std.testing.io);

    if (shared_test_builtins == null) {
        shared_test_builtins = try eval.BuiltinModules.init(std.heap.page_allocator, std.testing.io);
    }

    return &shared_test_builtins.?;
}

/// Error set shared by LIR-lowering harness helpers and focused inspectors.
pub const LowerToLirHarnessError = std.mem.Allocator.Error ||
    static_materialization.MaterializationError ||
    lir.CheckedPipeline.LowerResourceError ||
    std.Io.Dir.CreateDirPathError ||
    std.Io.Dir.RealPathFileAllocError ||
    std.Io.Dir.WriteFileError ||
    Coordinator.AppDiscoveryError ||
    check.CheckedArtifact.CompileTimeFinalizer.Error ||
    eval.BuiltinModules.InitError ||
    std.Thread.SpawnError ||
    error{
        BuiltinLowLevelAnnotationMustBeFunction,
        DownloadFailed,
        ExpectedPlatformString,
        FileError,
        FileNotFound,
        Internal,
        InvalidDependency,
        InvalidNullByteInPath,
        InvalidUrl,
        LowLevelOperationsNotFound,
        NoCacheDir,
        NoPackageSource,
        PathOutsideWorkspace,
        TestExpectedEqual,
        TestUnexpectedResult,
        UnsupportedBuiltinAnnotationOnly,
        UnsupportedHeader,
        UnsupportedTarget,
        WriteFailed,
        Issue806UnsafeLargeStackStructAssign,
        Issue806UnsafeLargeStackTagAssign,
        Issue806UnsafeLargeStackSetLocalCopy,
        Issue806UnsafeLargeStackCallReturn,
        Issue806UnsafeLargeStackCallArgument,
        Issue806UnsafeLargeStackReturn,
        Issue806UnsafeLargeStackJoinParam,
        Issue806UnsafeLargeStackPatternPayload,
        Issue806MissingStackProbe,
    };

/// Callback type for tests that inspect the lowered LIR store directly.
pub const LirInspectFn = *const fn (
    store: *const lir.LirStore,
    layouts: *const layout.Store,
) LowerToLirHarnessError!void;

/// Callback type for tests that inspect the whole lowered program, which
/// take the lowering result rather than the store and layout store.
pub const LoweredInspectFn = *const fn (
    lowered: *const lir.CheckedPipeline.LoweredProgram,
) LowerToLirHarnessError!void;

/// Options controlling how the harness lowers an app to LIR.
pub const LirLoweringOptions = struct {
    /// Inspect target-independent specialization before consumer lowering.
    prepared_inspect: ?*const fn (*const lir.CheckedPipeline.PreparedMonotype) LowerToLirHarnessError!void = null,
    shared_comptime_reads: bool = false,

    specialization_strategy: base.SpecializationStrategy = .lss,
    /// Number of coordinator workers available to post-check lowering.
    /// The default retains the harness's existing single-threaded behavior.
    specialization_workers: usize = 1,
    /// Controlled executors exercise scheduling without wall-clock assumptions.
    post_check_executor_override: ?base.post_check_task_executor.Executor = null,
    /// Add a second platform-required procedure so root lowering has a parallel
    /// batch rather than only the ordinary single-entrypoint workload.
    parallel_procedure_root_fixture: bool = false,
    /// Require four app procedures that each call a distinct capture-free direct
    /// callee, so their worker-discovered callees form a second body-shard wave.
    prepared_direct_call_root_fixture: bool = false,
    target_usize: base.target.TargetUsize = base.target.TargetUsize.native,
    inline_mode: lir.CheckedPipeline.InlineMode = .none,
    spec_constr_clone_inlining: lir.CheckedPipeline.SpecConstrCloneInlining = .all_calls,
    spec_constr_call_pattern_copies: lir.CheckedPipeline.SpecConstrCallPatternCopies = .beside_original,
    consume_dead_boxes: bool = false,
    /// Restore eligible stored constants as internal readonly static values,
    /// the way a linked output does.
    include_internal_static_data: bool = false,
    list_in_place_map: bool = false,
    /// Run the LIR passes optimized builds (`--opt=speed`, `--opt=size`)
    /// enable: ARC mode specialization, scoped GVN, pure sinking, tag
    /// reachability, thread-confined counts and immortal string literals.
    optimized_lir: bool = false,
    /// Use the LIR settings particular to `--opt=dev`: ownership signatures
    /// independent of caller demand, stable site code keys and a zero `Dict`
    /// seed, without uniqueness proofs, box reuse or branch expectations.
    dev_lir: bool = false,
    /// Include backend symbol identities, which the compact LIR printer omits.
    dump_proc_identities: bool = false,
    prove_ranges: bool = false,
    /// Receives the pipeline's deterministic producer-side work counts, the
    /// range prover's among them.
    work_metrics_out: ?*lir.CheckedPipeline.WorkMetrics = null,
    allow_user_errors: bool = false,
    /// Require a report with this title once checking finishes. A rejected
    /// program uses this to pin that it reports its diagnostic and still
    /// lowers to a checked crash.
    expected_report_title: ?[]const u8 = null,
    /// With `expected_report_title`, require exactly this many reports with
    /// that title, rather than at least one.
    expected_report_count: ?usize = null,
    /// Receives everything the compile writes to stderr, such as compile-time
    /// `dbg` output, in place of the test process's stderr.
    stderr_out: ?*std.Io.Writer.Allocating = null,
    /// Receives the expression count of the lifted program handed to lambda-set
    /// solving, for tests that assert on post-check program growth.
    lifted_expr_count_out: ?*usize = null,
    /// Receives the complete checked-to-LIR timing snapshot after lowering.
    timing_out: ?*lir.CheckedPipeline.TimingSnapshot = null,
    /// Collect deterministic Monotype body diagnostics with the timing snapshot.
    detailed_monotype_diagnostics: bool = false,
    /// Receives deterministic solved-LIR body-shard task counts.
    solved_lir_parallel_metrics_out: ?*lir.CheckedPipeline.SolvedLirParallelMetrics = null,
    /// Receives deterministic task and rewrite counts for procedure-local passes.
    lir_pass_parallel_metrics_out: ?*lir.CheckedPipeline.LirPassParallelMetrics = null,
    /// Receives ARC task counts and schedule-independent variant-wave accounting.
    arc_parallel_metrics_out: ?*lir.CheckedPipeline.ArcParallelMetrics = null,
    /// Receives staged SpecConstr work counts, including serial shard work.
    spec_constr_parallel_metrics_out: ?*lir.CheckedPipeline.SpecConstrParallelMetrics = null,
    /// Drain each active post-check group and report it in reverse arrival order.
    reverse_post_check_completions: bool = false,
    /// Stop after Monotype lowering. Focused postcheck regressions use this
    /// boundary when later LIR passes are outside the behavior under test.
    monotype_only: bool = false,
    /// Receives deterministic Monotype work counters. This is independent of
    /// elapsed-time measurement and is available at the `monotype_only` boundary.
    monotype_diagnostics_out: ?*postcheck.Monotype.Lower.Diagnostics = null,
    /// Let Monotype replay completed interface summaries.
    replay_interface_summaries: bool = true,
    /// The allocator checking and lowering run on, for tests that measure
    /// the memory lowering holds. Null uses `std.testing.allocator`.
    allocator: ?std.mem.Allocator = null,
    /// Modules beside the app, each imported by name ahead of the app's body.
    modules: []const AppModule = &.{},
};

/// A module of an app: its name, and the source of the file `<name>.roc`.
pub const AppModule = struct { name: []const u8, source: []const u8 };

/// Lower an app whose body is `app_body` (everything after the platform header
/// and the echo wiring) to LIR. Reaching the end without a panic means the
/// program checked cleanly and passed ARC certification.
pub fn expectLowersToLir(app_body: []const u8) LowerToLirHarnessError!void {
    try runToLir(app_body, null, .{}, null);
}

/// Lower an app whose body is `app_body` to LIR with explicit lowering
/// options. Reaching the end without a panic means the program checked cleanly
/// and passed ARC certification.
pub fn expectLowersToLirWithOptions(app_body: []const u8, opts: LirLoweringOptions) LowerToLirHarnessError!void {
    try runToLir(app_body, null, opts, null);
}

/// Lower an app at `app_path` to LIR. Reaching the end without a panic means
/// the app checked cleanly and passed ARC certification.
pub fn expectAppPathLowersToLir(app_path: []const u8) LowerToLirHarnessError!void {
    try lowerAppPathToLir(std.testing.allocator, app_path, null, .{}, null, null);
}

/// Lower an app at `app_path` to LIR with explicit lowering options. Reaching
/// the end without a panic is the assertion, so `allow_user_errors` programs
/// use this to pin that a rejected app still lowers to a checked crash.
pub fn expectAppPathLowersToLirWithOptions(app_path: []const u8, opts: LirLoweringOptions) LowerToLirHarnessError!void {
    try lowerAppPathToLir(std.testing.allocator, app_path, null, opts, null, null);
}

/// Lower an app at `app_path` through Monotype specialization, without running
/// later LIR transforms or ARC insertion.
pub fn expectAppPathLowersToMonotype(app_path: []const u8) LowerToLirHarnessError!void {
    try lowerAppPathToLir(std.testing.allocator, app_path, null, .{ .monotype_only = true }, null, null);
}

/// Lower an app at `app_path` to LIR, then run a focused invariant check
/// against the actual lowered store and layout store.
pub fn expectAppPathLirInspection(app_path: []const u8, inspect: LirInspectFn) LowerToLirHarnessError!void {
    try lowerAppPathToLir(std.testing.allocator, app_path, null, .{}, inspect, null);
}

/// The checked modules a lowered or prepared inspection's program was lowered
/// from. Set only while such an inspection runs.
threadlocal var inspected_modules: ?lir.CheckedPipeline.CheckedModuleSet = null;

/// The static data a lowered program's interpreter reads (Boxy descriptors,
/// dictionaries, and name table, completed compile-time values, and static
/// callables), built as every real pipeline builds its image's static data,
/// or null for a program that has none. Called from a lowered or prepared
/// inspection. The caller installs it on its interpreter and deinitializes it
/// after the interpreter.
pub fn interpreterStaticData(lowered: *const lir.CheckedPipeline.LoweredProgram) std.mem.Allocator.Error!?eval.InterpreterStaticData {
    const exports = try staticDataExports(lowered);
    defer freeStaticDataExports(exports);
    if (exports.len == 0) return null;
    return try eval.InterpreterStaticData.init(std.testing.allocator, exports, lowered.lir_result.static_data_values.items.len);
}

/// The frozen exports of a lowered program's readonly object, built as
/// every real pipeline builds them. Called from a lowered or prepared
/// inspection; free them with `freeStaticDataExports`.
pub fn staticDataExports(lowered: *const lir.CheckedPipeline.LoweredProgram) std.mem.Allocator.Error![]lir.Program.StaticDataExport {
    const modules = inspected_modules orelse
        base.invariant("staticDataExports is called only from a lowered or prepared inspection", .{});
    return static_materialization.buildStaticDataForWidth(std.testing.allocator, .{
        .root = modules.root,
        .imports = modules.imports,
    }, lowered, lowered.target_usize, .{}) catch |err| switch (err) {
        error.OutOfMemory => return error.OutOfMemory,
        error.UnsupportedTarget => base.invariant("a harness program's own pointer width has no static data layout", .{}),
    };
}

/// Frees exports returned by `staticDataExports`.
pub fn freeStaticDataExports(exports: []lir.Program.StaticDataExport) void {
    static_materialization.deinitStaticData(std.testing.allocator, exports);
}

/// Lower an app at `app_path` to LIR with explicit lowering options, then run
/// a focused invariant check against the whole lowered program, for tests that
/// drive a backend over the result.
pub fn runAppPathLoweredInspection(
    app_path: []const u8,
    opts: LirLoweringOptions,
    inspect: LoweredInspectFn,
) LowerToLirHarnessError!void {
    try lowerAppPathToLir(std.testing.allocator, app_path, null, opts, null, inspect);
}

/// Lower an app at `app_path` to LIR with explicit lowering options, then run
/// a focused invariant check against the actual lowered store and layout store.
pub fn runAppPathLirInspection(app_path: []const u8, opts: LirLoweringOptions, inspect: LirInspectFn) LowerToLirHarnessError!void {
    try lowerAppPathToLir(std.testing.allocator, app_path, null, opts, inspect, null);
}

/// Lower an app whose body is `app_body` to LIR with explicit lowering
/// options, then run a focused check against the whole lowered program, for
/// tests that drive a backend over the result.
pub fn runLoweredInspection(app_body: []const u8, opts: LirLoweringOptions, inspect: LoweredInspectFn) LowerToLirHarnessError!void {
    try runToLirInspected(app_body, null, opts, null, inspect);
}

const AppRunError = std.mem.Allocator.Error || eval.LirInterpreter.Error ||
    eval.RuntimeHostEnv.LeakError || error{ TestUnexpectedResult, TestExpectedEqual };

/// What an app may leave allocated when it exits.
const Leaks = enum {
    none,
    /// A recursive value holds the slot it is read from (design.md
    /// `recursive_value`), and reference counting frees no such cycle.
    recursive_value,
};

/// Run the app's `main!` in the LIR interpreter, expecting it to exit zero and
/// to leave allocated no more than `leaks` allows.
fn runApp(lowered: *const lir.CheckedPipeline.LoweredProgram, leaks: Leaks) AppRunError!void {
    var host = eval.RuntimeHostEnv.init(std.testing.allocator);
    defer host.deinit();
    const program = &lowered.lir_result;
    var static_data = try interpreterStaticData(lowered);
    defer if (static_data) |*data| data.deinit();
    var static_strings = try eval.LirInterpreter.buildStaticStrings(std.testing.allocator, &program.store);
    defer static_strings.deinit();
    var interpreter = try eval.LirInterpreter.init(
        std.testing.allocator,
        &program.store,
        &program.layouts,
        static_strings.view(),
        host.get_ops(),
    );
    defer interpreter.deinit();
    if (static_data) |*data| {
        data.install(&interpreter);
        data.ownByInterpreter(&interpreter);
    }
    const root_id = program.root_procs.items[0];
    const root = program.store.getProcSpec(root_id);
    const args = program.store.getLocalSpan(root.args);
    const arg_layout = program.store.getLocal(lir.LirStore.GuardedList.at(args, 0)).layout_idx;
    // A zeroed RocList is the empty args list.
    var empty_args = [_]usize{ 0, 0, 0 };
    var exit_code: i8 = -1;
    _ = try interpreter.eval(.{
        .proc_id = root_id,
        .arg_layouts = &.{arg_layout},
        .ret_layout = root.ret_layout,
        .arg_ptr = @ptrCast(&empty_args),
        .ret_ptr = @ptrCast(&exit_code),
    });
    try std.testing.expectEqual(@as(i8, 0), exit_code);
    switch (leaks) {
        .none => try host.checkForLeaks(),
        .recursive_value => {},
    }
}

fn expectAppRuns(comptime leaks: Leaks) LoweredInspectFn {
    return struct {
        fn run(lowered: *const lir.CheckedPipeline.LoweredProgram) LowerToLirHarnessError!void {
            runApp(lowered, leaks) catch |err| {
                std.log.err("app run failed: {s}", .{@errorName(err)});
                return error.TestUnexpectedResult;
            };
        }
    }.run;
}

/// Lower the app under each specialization strategy and run it, expecting it to
/// exit zero and to leak nothing.
pub fn expectAppSucceedsUnderEveryStrategy(app_body: []const u8) LowerToLirHarnessError!void {
    try expectAppWithModulesSucceedsUnderEveryStrategy(app_body, &.{});
}

/// `expectAppSucceedsUnderEveryStrategy`, for an app that imports modules of
/// its own.
pub fn expectAppWithModulesSucceedsUnderEveryStrategy(app_body: []const u8, modules: []const AppModule) LowerToLirHarnessError!void {
    for (std.enums.values(base.SpecializationStrategy)) |strategy| {
        try runLoweredInspection(app_body, .{ .specialization_strategy = strategy, .modules = modules }, expectAppRuns(.none));
    }
}

/// `expectAppSucceedsUnderEveryStrategy`, for an app that builds a recursive
/// value.
pub fn expectRecursiveValueAppSucceedsUnderEveryStrategy(app_body: []const u8) LowerToLirHarnessError!void {
    for (std.enums.values(base.SpecializationStrategy)) |strategy| {
        try runLoweredInspection(app_body, .{ .specialization_strategy = strategy }, expectAppRuns(.recursive_value));
    }
}

/// Lower an app whose body is `app_body` to LIR, then run a focused invariant
/// check against the actual lowered store and layout store.
pub fn expectLirInspection(app_body: []const u8, inspect: LirInspectFn) LowerToLirHarnessError!void {
    try runToLir(app_body, null, .{}, inspect);
}

/// Lower an app whose body is `app_body` to LIR with explicit lowering
/// options, then run a focused invariant check against the actual lowered
/// store and layout store.
pub fn expectLirInspectionWithOptions(app_body: []const u8, opts: LirLoweringOptions, inspect: LirInspectFn) LowerToLirHarnessError!void {
    try runToLir(app_body, null, opts, inspect);
}

/// Lower `app_body` twice and assert the two LIR dumps are byte-identical, so
/// a regression that made lowering (e.g. capture order) depend on iteration or
/// scheduling order would fail here rather than silently.
pub fn expectDeterministicLir(app_body: []const u8) LowerToLirHarnessError!void {
    const gpa = std.testing.allocator;
    const cap = 1 << 22;
    const buf_a = try gpa.alloc(u8, cap);
    defer gpa.free(buf_a);
    const buf_b = try gpa.alloc(u8, cap);
    defer gpa.free(buf_b);
    var writer_a = std.Io.Writer.fixed(buf_a);
    var writer_b = std.Io.Writer.fixed(buf_b);
    try runToLir(app_body, &writer_a, .{}, null);
    try runToLir(app_body, &writer_b, .{}, null);
    try std.testing.expectEqualStrings(writer_a.buffered(), writer_b.buffered());
}

/// Lower `app_body` with one, two, and four post-check workers, comparing
/// each complete LIR dump with the single-worker result. Run each parallel
/// configuration twice so this checks both worker-count independence and
/// repeated scheduling independence without relying on timing.
pub fn expectSpecializationParallelismDeterministicLir(app_body: []const u8) LowerToLirHarnessError!void {
    try expectPostCheckParallelismDeterministicLir(app_body, false);
}

/// Lower an app with two independent platform-required procedure roots and
/// compare complete LIR output across one, two, and four post-check workers.
pub fn expectProcedureRootParallelismDeterministicLir(app_body: []const u8) LowerToLirHarnessError!void {
    try expectPostCheckParallelismDeterministicLir(app_body, true);
}

/// Forms whose admission must be demonstrated by worker commits, not serial fallback.
pub const RuntimeWorkerFeature = enum {
    erased,
    capturing,
    indirect_call,
    match,
    literal,
    loop,
    return_reuse,
};

/// Accept real platform fixtures as well as the synthetic echo-platform body.
pub const RuntimeWorkerFixture = union(enum) {
    app_path: []const u8,
    app_body: []const u8,
};

/// Compare complete LIR across serial, two/four workers, and reversed completion
/// delivery. Every parallel run must actually commit each requested body form.
pub fn expectRuntimeWorkerParallelismDeterministicLir(
    fixture: RuntimeWorkerFixture,
    options: LirLoweringOptions,
    comptime features: []const RuntimeWorkerFeature,
    inspect: ?LirInspectFn,
) LowerToLirHarnessError!void {
    const gpa = std.testing.allocator;
    var reference = std.Io.Writer.Allocating.init(gpa);
    defer reference.deinit();
    var serial_metrics: lir.CheckedPipeline.SolvedLirParallelMetrics = .{};
    var opts = options;
    opts.specialization_workers = 1;
    opts.reverse_post_check_completions = false;
    opts.solved_lir_parallel_metrics_out = &serial_metrics;
    switch (fixture) {
        .app_path => |path| try lowerAppPathToLir(gpa, path, &reference.writer, opts, inspect, null),
        .app_body => |body| try runToLir(body, &reference.writer, opts, inspect),
    }
    try std.testing.expectEqual(@as(u64, 0), serial_metrics.tasks_submitted);
    try std.testing.expectEqual(@as(u64, 0), serial_metrics.tasks_committed);

    for ([_]usize{ 2, 4 }) |workers| {
        for ([_]bool{ false, true }) |reverse| {
            var candidate = std.Io.Writer.Allocating.init(gpa);
            defer candidate.deinit();
            var metrics: lir.CheckedPipeline.SolvedLirParallelMetrics = .{};
            opts.specialization_workers = workers;
            opts.reverse_post_check_completions = reverse;
            opts.solved_lir_parallel_metrics_out = &metrics;
            switch (fixture) {
                .app_path => |path| try lowerAppPathToLir(gpa, path, &candidate.writer, opts, inspect, null),
                .app_body => |body| try runToLir(body, &candidate.writer, opts, inspect),
            }
            try std.testing.expectEqualStrings(reference.written(), candidate.written());
            try std.testing.expect(metrics.tasks_submitted > 0);
            try std.testing.expectEqual(metrics.tasks_submitted, metrics.tasks_committed);
            inline for (features) |feature| {
                const field = "worker_" ++ @tagName(feature) ++ "_tasks_committed";
                if (@field(metrics, field) == 0) {
                    std.debug.print("No {s} worker commits with {d} workers (reversed: {})\n", .{
                        @tagName(feature), workers, reverse,
                    });
                }
                try std.testing.expect(@field(metrics, field) > 0);
            }
        }
    }
}

/// Compare full output and deterministic rewrite accounting using real coordinator
/// workers. Required phases must change bodies, not merely admit no-op tasks.
pub fn expectLirPassParallelismDeterministicLir(
    fixture: RuntimeWorkerFixture,
    options: LirLoweringOptions,
    comptime phases: []const lir.CheckedPipeline.LirPassPhase,
) LowerToLirHarnessError!void {
    const gpa = std.testing.allocator;
    var reference = std.Io.Writer.Allocating.init(gpa);
    defer reference.deinit();
    var metrics: lir.CheckedPipeline.LirPassParallelMetrics = .{
        .tasks_submitted = 91,
        .tasks_committed = 92,
        .prepared_statement_rows = 93,
        .appended_statements = 94,
        .peak_retained_shards = 95,
        .committed_by_phase = @splat(96),
        .changed_by_phase = @splat(97),
    };
    var opts = options;
    opts.specialization_workers = 1;
    opts.reverse_post_check_completions = false;
    opts.lir_pass_parallel_metrics_out = &metrics;
    switch (fixture) {
        .app_path => |path| try lowerAppPathToLir(gpa, path, &reference.writer, opts, null, null),
        .app_body => |body| try runToLir(body, &reference.writer, opts, null),
    }
    try std.testing.expectEqualDeep(lir.CheckedPipeline.LirPassParallelMetrics{}, metrics);
    var expected_metrics: ?lir.CheckedPipeline.LirPassParallelMetrics = null;
    for ([_]usize{ 2, 4 }) |workers| {
        for ([_]bool{ false, true }) |reverse| {
            var candidate = std.Io.Writer.Allocating.init(gpa);
            defer candidate.deinit();
            opts.specialization_workers = workers;
            opts.reverse_post_check_completions = reverse;
            switch (fixture) {
                .app_path => |path| try lowerAppPathToLir(gpa, path, &candidate.writer, opts, null, null),
                .app_body => |body| try runToLir(body, &candidate.writer, opts, null),
            }
            try std.testing.expectEqualStrings(reference.written(), candidate.written());
            try std.testing.expect(metrics.tasks_submitted > 0);
            try std.testing.expectEqual(metrics.tasks_submitted, metrics.tasks_committed);
            try std.testing.expect(metrics.prepared_statement_rows > 0);
            var committed: u64 = 0;
            for (metrics.committed_by_phase, metrics.changed_by_phase) |count, changed| {
                committed += count;
                try std.testing.expect(changed <= count);
            }
            // A task runs every phase of its segment, so each committed task
            // counts under at least one phase.
            try std.testing.expect(committed >= metrics.tasks_committed);
            inline for (phases) |phase| {
                if (metrics.changed_by_phase[@backingInt(phase)] == 0) {
                    std.debug.print("No {s} LIR rewrites with {d} workers (reversed: {})\n", .{
                        @tagName(phase), workers, reverse,
                    });
                    std.debug.print("{s}\n", .{reference.written()});
                }
                try std.testing.expect(metrics.changed_by_phase[@backingInt(phase)] > 0);
            }
            if (expected_metrics) |expected| {
                try std.testing.expectEqualDeep(expected, metrics);
            } else {
                expected_metrics = metrics;
            }
        }
    }
}

/// Compare full LIR and symbol identities across staged SpecConstr schedules.
/// A serial run uses the same shard boundary and must do the same useful work;
/// only executor task counts differ. Poisoned counters pin the public reset.
pub fn expectSpecConstrParallelismDeterministicLir(
    app_body: []const u8,
    options: LirLoweringOptions,
    comptime phases: []const lir.CheckedPipeline.SpecConstrPhase,
) LowerToLirHarnessError!void {
    const Metrics = lir.CheckedPipeline.SpecConstrParallelMetrics;
    const seeded: Metrics = .{
        .tasks_submitted = 91,
        .tasks_committed = 92,
        .patterns_recorded = 93,
        .patterns_admitted = 94,
        .bodies_committed = 95,
        .expressions_committed = 96,
        .peak_retained_shards = 97,
        .committed_by_phase = @splat(98),
        .changed_by_phase = @splat(99),
    };
    const gpa = std.testing.allocator;
    var reference = std.Io.Writer.Allocating.init(gpa);
    defer reference.deinit();
    var serial: Metrics = .{};
    var timing: lir.CheckedPipeline.TimingSnapshot = .{};
    var opts = options;
    opts.specialization_workers = 1;
    opts.post_check_executor_override = null;
    opts.reverse_post_check_completions = false;
    opts.dump_proc_identities = true;
    opts.spec_constr_parallel_metrics_out = &serial;
    opts.timing_out = &timing;
    try runToLir(app_body, &reference.writer, opts, null);
    try std.testing.expectEqualDeep(serial, timing.spec_constr_parallel);
    try std.testing.expectEqual(@as(u64, 0), serial.tasks_submitted);
    try std.testing.expectEqual(@as(u64, 0), serial.tasks_committed);
    try std.testing.expectEqual([2]u64{ 0, 0 }, serial.committed_by_phase);
    try std.testing.expect(serial.peak_retained_shards > 0);
    try std.testing.expect(serial.peak_retained_shards <= 32);
    if (options.inline_mode == .none) {
        try std.testing.expectEqual(@as(u64, 0), serial.patterns_recorded);
        try std.testing.expectEqual(@as(u64, 0), serial.patterns_admitted);
        inline for (.{ .discovery, .unused_loop_results }) |phase| {
            const typed_phase: lir.CheckedPipeline.SpecConstrPhase = phase;
            try std.testing.expectEqual(@as(u64, 0), serial.changed_by_phase[@backingInt(typed_phase)]);
        }
    }
    inline for (phases) |phase| {
        if (serial.changed_by_phase[@backingInt(phase)] == 0) {
            std.debug.print("No useful {s} SpecConstr work in serial fixture\n", .{@tagName(phase)});
        }
        try std.testing.expect(serial.changed_by_phase[@backingInt(phase)] > 0);
        if (phase == .discovery) {
            try std.testing.expect(serial.patterns_admitted > 0);
            try std.testing.expect(serial.patterns_recorded >= serial.patterns_admitted);
        } else {
            try std.testing.expect(serial.bodies_committed > 0);
            try std.testing.expect(serial.expressions_committed > 0);
        }
    }

    var metrics = seeded;
    opts.spec_constr_parallel_metrics_out = &metrics;
    try runToLir(app_body, null, opts, null);
    try std.testing.expectEqualDeep(serial, metrics);
    try std.testing.expectEqualDeep(metrics, timing.spec_constr_parallel);

    var expected_parallel: ?Metrics = null;
    for ([_]usize{ 2, 4 }) |workers| {
        for ([_]bool{ false, true }) |reverse| {
            var candidate = std.Io.Writer.Allocating.init(gpa);
            defer candidate.deinit();
            metrics = seeded;
            opts.specialization_workers = workers;
            opts.reverse_post_check_completions = reverse;
            try runToLir(app_body, &candidate.writer, opts, null);
            try std.testing.expectEqualStrings(reference.written(), candidate.written());
            try std.testing.expectEqualDeep(metrics, timing.spec_constr_parallel);
            try std.testing.expect(metrics.tasks_submitted > 0);
            try std.testing.expectEqual(metrics.tasks_submitted, metrics.tasks_committed);
            var committed: u64 = 0;
            for (metrics.committed_by_phase) |count| committed += count;
            try std.testing.expectEqual(metrics.tasks_committed, committed);
            inline for (phases) |phase| {
                try std.testing.expect(metrics.committed_by_phase[@backingInt(phase)] > 0);
                try std.testing.expect(metrics.changed_by_phase[@backingInt(phase)] > 0);
            }
            // Common work includes inline shard execution. Compare every common
            // field rather than allowing scheduling to change admission or IDs.
            var common = metrics;
            common.tasks_submitted = 0;
            common.tasks_committed = 0;
            common.committed_by_phase = @splat(0);
            try std.testing.expectEqualDeep(serial, common);
            if (expected_parallel) |expected| {
                try std.testing.expectEqualDeep(expected, metrics);
            } else {
                expected_parallel = metrics;
            }
        }
    }
}

/// Compare every ARC-inserted procedure, including synthetic variant identities,
/// across real worker schedules. The pipeline's borrow certifier checks every run.
pub fn expectArcParallelismDeterministicLir(
    fixture: RuntimeWorkerFixture,
    options: LirLoweringOptions,
    require_variants: bool,
) LowerToLirHarnessError!void {
    const gpa = std.testing.allocator;
    var reference = std.Io.Writer.Allocating.init(gpa);
    defer reference.deinit();
    var serial_metrics: lir.CheckedPipeline.ArcParallelMetrics = .{};
    var opts = options;
    opts.specialization_workers = 1;
    opts.reverse_post_check_completions = false;
    opts.dump_proc_identities = true;
    opts.arc_parallel_metrics_out = &serial_metrics;
    switch (fixture) {
        .app_path => |path| try lowerAppPathToLir(gpa, path, &reference.writer, opts, null, null),
        .app_body => |body| try runToLir(body, &reference.writer, opts, null),
    }
    inline for (.{ "dismantle", "source", "planning", "emission" }) |phase| {
        try std.testing.expectEqual(@as(u64, 0), @field(serial_metrics, phase ++ "_tasks_submitted"));
        try std.testing.expectEqual(@as(u64, 0), @field(serial_metrics, phase ++ "_tasks_committed"));
    }
    try std.testing.expect(serial_metrics.waves > 0);
    if (require_variants) try std.testing.expect(serial_metrics.variants_reserved > 0);
    try std.testing.expectEqual(@as(u64, 0), serial_metrics.uniqueness.task_submitted);
    try std.testing.expectEqual(@as(u64, 0), serial_metrics.uniqueness.task_committed);
    try std.testing.expect(serial_metrics.uniqueness.settlements > 0);
    try std.testing.expect(serial_metrics.uniqueness.component_runs > 0);

    // A fresh serial lowering must overwrite every caller-provided metric,
    // including the common algorithm's nonzero wave and variant counters.
    var metrics: lir.CheckedPipeline.ArcParallelMetrics = .{
        .dismantle_tasks_submitted = 89,
        .dismantle_tasks_committed = 90,
        .source_tasks_submitted = 91,
        .source_tasks_committed = 92,
        .planning_tasks_submitted = 93,
        .planning_tasks_committed = 94,
        .emission_tasks_submitted = 95,
        .emission_tasks_committed = 96,
        .waves = 97,
        .variants_reserved = 98,
        .uniqueness = .{
            .settlements = 101,
            .components = 102,
            .component_runs = 103,
            .task_submitted = 104,
            .task_committed = 105,
            .signature_waves = 106,
            .signature_changes = 107,
            .statement_visits = 108,
            .local_visits = 109,
        },
    };
    opts.arc_parallel_metrics_out = &metrics;
    switch (fixture) {
        .app_path => |path| try lowerAppPathToLir(gpa, path, null, opts, null, null),
        .app_body => |body| try runToLir(body, null, opts, null),
    }
    try std.testing.expectEqualDeep(serial_metrics, metrics);

    var expected_metrics: ?lir.CheckedPipeline.ArcParallelMetrics = null;
    for ([_]usize{ 2, 4 }) |workers| {
        for ([_]bool{ false, true }) |reverse| {
            var candidate = std.Io.Writer.Allocating.init(gpa);
            defer candidate.deinit();
            opts.specialization_workers = workers;
            opts.reverse_post_check_completions = reverse;
            switch (fixture) {
                .app_path => |path| try lowerAppPathToLir(gpa, path, &candidate.writer, opts, null, null),
                .app_body => |body| try runToLir(body, &candidate.writer, opts, null),
            }
            try std.testing.expectEqualStrings(reference.written(), candidate.written());
            inline for (.{ "dismantle", "source", "planning", "emission" }) |phase| {
                try std.testing.expect(@field(metrics, phase ++ "_tasks_submitted") > 0);
                try std.testing.expectEqual(
                    @field(metrics, phase ++ "_tasks_submitted"),
                    @field(metrics, phase ++ "_tasks_committed"),
                );
            }
            try std.testing.expectEqual(serial_metrics.waves, metrics.waves);
            try std.testing.expectEqual(serial_metrics.variants_reserved, metrics.variants_reserved);
            try std.testing.expect(metrics.uniqueness.task_submitted > 0);
            try std.testing.expectEqual(metrics.uniqueness.task_submitted, metrics.uniqueness.task_committed);
            inline for (.{ "settlements", "components", "component_runs", "signature_waves", "signature_changes", "statement_visits", "local_visits" }) |counter| {
                try std.testing.expectEqual(@field(serial_metrics.uniqueness, counter), @field(metrics.uniqueness, counter));
            }
            if (expected_metrics) |expected| {
                try std.testing.expectEqualDeep(expected, metrics);
            } else {
                expected_metrics = metrics;
            }
        }
    }
}

/// Four independent, finite capture-free direct calls. Each required procedure
/// discovers its distinct direct callee, making a later worker wave
/// observable without depending on execution timing.
pub const prepared_finite_capture_free_direct_call_fixture =
    \\leaf_a : I64 -> I64
    \\leaf_a = |value| value
    \\
    \\leaf_b : I64 -> I64
    \\leaf_b = |value| value
    \\
    \\leaf_c : I64 -> I64
    \\leaf_c = |value| value
    \\
    \\leaf_d : I64 -> I64
    \\leaf_d = |value| value
    \\
    \\auxiliary_a! = |value| leaf_a(value)
    \\
    \\auxiliary_b! = |value| leaf_b(value)
    \\
    \\auxiliary_c! = |value| leaf_c(value)
    \\
    \\auxiliary_d! = |value| leaf_d(value)
    \\
    \\main! = |_args| {
    \\    Ok({})
    \\}
;

/// Assert that prepared finite capture-free direct calls lower identically
/// serially, in two and four worker lanes, and when worker completions are
/// reported in reversed groups. The direct callees discovered by the first
/// eligible epoch form later work; every submitted shard commits without a retry.
pub fn expectPreparedFiniteCaptureFreeDirectCallsParallelismDeterministicLir() LowerToLirHarnessError!void {
    const gpa = std.testing.allocator;
    const cap = 1 << 22;
    const max_retained_specialization_shards_per_lane = postcheck.Monotype.Lower.parallel_spec_jobs_per_lane;
    const reference = try gpa.alloc(u8, cap);
    defer gpa.free(reference);
    var reference_writer = std.Io.Writer.fixed(reference);
    var serial_metrics: lir.CheckedPipeline.SolvedLirParallelMetrics = .{
        .task_waves = 11,
        .tasks_submitted = 22,
        .tasks_committed = 33,
    };
    var serial_timing: lir.CheckedPipeline.TimingSnapshot = .{};
    try runToLir(prepared_finite_capture_free_direct_call_fixture, &reference_writer, .{
        .specialization_workers = 1,
        .prepared_direct_call_root_fixture = true,
        .solved_lir_parallel_metrics_out = &serial_metrics,
        .timing_out = &serial_timing,
    }, null);
    try std.testing.expectEqual(@as(u64, 0), serial_metrics.task_waves);
    try std.testing.expectEqual(@as(u64, 0), serial_metrics.tasks_submitted);
    try std.testing.expectEqual(@as(u64, 0), serial_metrics.tasks_committed);
    try std.testing.expectEqual(@as(u64, 0), serial_metrics.workspace_initializations);
    try std.testing.expectEqual(@as(u64, 0), serial_metrics.workspace_reuses);
    const serial_parallel = serial_timing.monotype_parallel;
    try std.testing.expectEqual(@as(u64, 0), serial_parallel.root_tasks_submitted);
    try std.testing.expectEqual(@as(u64, 0), serial_parallel.root_tasks_committed);
    try std.testing.expectEqual(@as(u64, 0), serial_parallel.specialization_tasks_submitted);
    try std.testing.expectEqual(@as(u64, 0), serial_parallel.specialization_tasks_committed);
    try std.testing.expectEqual(@as(u64, 0), serial_parallel.task_waves);
    try std.testing.expectEqual(@as(u64, 0), serial_parallel.within_lowering_lane_reuse_tasks);

    for ([_]struct {
        specialization_workers: usize,
        solved_lir_task_waves: u64,
        monotype_task_waves: u64,
    }{
        .{ .specialization_workers = 2, .solved_lir_task_waves = 8, .monotype_task_waves = 4 },
        .{ .specialization_workers = 4, .solved_lir_task_waves = 5, .monotype_task_waves = 3 },
    }) |case| {
        for ([_]bool{ false, true }) |reverse_post_check_completions| {
            const candidate = try gpa.alloc(u8, cap);
            defer gpa.free(candidate);
            var candidate_writer = std.Io.Writer.fixed(candidate);
            var metrics: lir.CheckedPipeline.SolvedLirParallelMetrics = .{};
            var timing: lir.CheckedPipeline.TimingSnapshot = .{};
            try runToLir(prepared_finite_capture_free_direct_call_fixture, &candidate_writer, .{
                .specialization_workers = case.specialization_workers,
                .prepared_direct_call_root_fixture = true,
                .reverse_post_check_completions = reverse_post_check_completions,
                .solved_lir_parallel_metrics_out = &metrics,
                .timing_out = &timing,
            }, null);

            try std.testing.expectEqualStrings(reference_writer.buffered(), candidate_writer.buffered());
            try std.testing.expectEqual(case.solved_lir_task_waves, metrics.task_waves);
            try std.testing.expectEqual(@as(u64, 16), metrics.tasks_submitted);
            try std.testing.expectEqual(@as(u64, 16), metrics.tasks_committed);
            try std.testing.expectEqual(
                metrics.tasks_submitted,
                metrics.workspace_initializations + metrics.workspace_reuses,
            );
            try std.testing.expect(metrics.workspace_initializations > 0);
            try std.testing.expect(metrics.workspace_reuses > 0);

            const parallel = timing.monotype_parallel;
            try std.testing.expectEqual(@as(u64, 5), parallel.root_tasks_submitted);
            try std.testing.expectEqual(parallel.root_tasks_submitted, parallel.root_tasks_committed);
            try std.testing.expectEqual(@as(u64, 11), parallel.specialization_tasks_submitted);
            try std.testing.expect(
                parallel.specialization_tasks_submitted > parallel.peak_worker_lanes_available,
            );
            try std.testing.expectEqual(
                parallel.specialization_tasks_submitted,
                parallel.specialization_tasks_committed,
            );
            try std.testing.expectEqual(@as(u64, 0), parallel.specialization_tasks_discarded_ready);
            // Eleven specializations, the template root's own body among
            // them, drain in one stream after the fixed root batches,
            // independently of available lane count.
            try std.testing.expectEqual(case.monotype_task_waves, parallel.task_waves);
            try std.testing.expect(parallel.within_lowering_lane_reuse_tasks > 0);
            try std.testing.expect(parallel.peak_specialization_jobs_pending > 0);
            try std.testing.expect(parallel.peak_specialization_shards_retained > 0);
            try std.testing.expect(
                parallel.peak_specialization_shards_retained <=
                    max_retained_specialization_shards_per_lane * case.specialization_workers,
            );
            try std.testing.expect(
                parallel.peak_specialization_shards_retained <=
                    parallel.peak_specialization_jobs_pending,
            );
        }
    }
}

/// Assert that worker-created string and inline-scope metadata commits in
/// deterministic order without replaying a Solved-LIR body serially.
pub fn expectSolvedLirWorkerMetadataParallelismDeterministicLir() LowerToLirHarnessError!void {
    const gpa = std.testing.allocator;
    const cap = 1 << 22;
    const reference = try gpa.alloc(u8, cap);
    defer gpa.free(reference);
    var reference_writer = std.Io.Writer.fixed(reference);
    try runToLir(prepared_finite_capture_free_direct_call_fixture, &reference_writer, .{
        .specialization_workers = 1,
        .prepared_direct_call_root_fixture = true,
        .inline_mode = .wrappers,
    }, null);

    for ([_]usize{ 2, 4 }) |specialization_workers| {
        for ([_]bool{ false, true }) |reverse_post_check_completions| {
            const candidate = try gpa.alloc(u8, cap);
            defer gpa.free(candidate);
            var candidate_writer = std.Io.Writer.fixed(candidate);
            var metrics: lir.CheckedPipeline.SolvedLirParallelMetrics = .{};
            try runToLir(prepared_finite_capture_free_direct_call_fixture, &candidate_writer, .{
                .specialization_workers = specialization_workers,
                .prepared_direct_call_root_fixture = true,
                .inline_mode = .wrappers,
                .reverse_post_check_completions = reverse_post_check_completions,
                .solved_lir_parallel_metrics_out = &metrics,
            }, null);

            try std.testing.expectEqualStrings(reference_writer.buffered(), candidate_writer.buffered());
            try std.testing.expect(metrics.tasks_submitted > 0);
            try std.testing.expectEqual(metrics.tasks_submitted, metrics.tasks_committed);
            try std.testing.expect(metrics.worker_string_entries_committed > 0);
            try std.testing.expect(metrics.worker_inline_scopes_committed > 0);
        }
    }
}

/// Assert that finite capturing function bodies lower on workers without
/// changing output or commit order.
pub fn expectSolvedLirCapturingBodyParallelismDeterministicLir() LowerToLirHarnessError!void {
    const app_body =
        \\make_a = |captured| |_ignored| captured
        \\make_b = |captured| |_ignored| captured
        \\make_c = |captured| |_ignored| captured
        \\make_d = |captured| |_ignored| captured
        \\
        \\main! : List(Str) => Try({}, [Exit(I8), ..])
        \\main! = |_args| {
        \\    a = make_a(1.I64)
        \\    b = make_b(2.I64)
        \\    c = make_c(3.I64)
        \\    d = make_d(4.I64)
        \\    total = a(0) + b(0) + c(0) + d(0)
        \\    if total == 10 { Ok({}) } else { Err(Exit(1)) }
        \\}
    ;
    const gpa = std.testing.allocator;
    const cap = 1 << 22;
    const reference = try gpa.alloc(u8, cap);
    defer gpa.free(reference);
    var reference_writer = std.Io.Writer.fixed(reference);
    try runToLir(app_body, &reference_writer, .{ .specialization_workers = 1 }, null);

    for ([_]usize{ 2, 4 }) |specialization_workers| {
        for ([_]bool{ false, true }) |reverse_post_check_completions| {
            const candidate = try gpa.alloc(u8, cap);
            defer gpa.free(candidate);
            var candidate_writer = std.Io.Writer.fixed(candidate);
            var metrics: lir.CheckedPipeline.SolvedLirParallelMetrics = .{};
            try runToLir(app_body, &candidate_writer, .{
                .specialization_workers = specialization_workers,
                .reverse_post_check_completions = reverse_post_check_completions,
                .solved_lir_parallel_metrics_out = &metrics,
            }, null);

            try std.testing.expectEqualStrings(reference_writer.buffered(), candidate_writer.buffered());
            try std.testing.expect(metrics.tasks_submitted > 0);
            try std.testing.expectEqual(metrics.tasks_submitted, metrics.tasks_committed);
            try std.testing.expect(metrics.worker_capturing_tasks_committed > 0);
        }
    }
}

/// Lower `app_body`, whose generalized functions have further lambda-set
/// instances, serially and with two and four workers in both completion
/// orders, and compare the complete LIR. Every parallel run must commit a
/// further instance's body on a worker, so the worker preparation of syntax
/// read under an instance is exercised.
pub fn expectSolvedLirInstanceParallelismDeterministicLir(app_body: []const u8) LowerToLirHarnessError!void {
    const gpa = std.testing.allocator;
    const cap = 1 << 22;
    const reference = try gpa.alloc(u8, cap);
    defer gpa.free(reference);
    var reference_writer = std.Io.Writer.fixed(reference);
    try runToLir(app_body, &reference_writer, .{ .specialization_workers = 1 }, null);

    for ([_]usize{ 2, 4 }) |specialization_workers| {
        for ([_]bool{ false, true }) |reverse_post_check_completions| {
            const candidate = try gpa.alloc(u8, cap);
            defer gpa.free(candidate);
            var candidate_writer = std.Io.Writer.fixed(candidate);
            var metrics: lir.CheckedPipeline.SolvedLirParallelMetrics = .{};
            try runToLir(app_body, &candidate_writer, .{
                .specialization_workers = specialization_workers,
                .reverse_post_check_completions = reverse_post_check_completions,
                .solved_lir_parallel_metrics_out = &metrics,
            }, null);

            try std.testing.expectEqualStrings(reference_writer.buffered(), candidate_writer.buffered());
            try std.testing.expectEqual(metrics.tasks_submitted, metrics.tasks_committed);
            try std.testing.expect(metrics.worker_instance_tasks_committed > 0);
        }
    }
}

fn expectNamedWorkerLocalCommitted(
    store: *const lir.LirStore,
    _: *const layout.Store,
) LowerToLirHarnessError!void {
    var matching_names: usize = 0;
    for (0..store.localCount()) |index| {
        const name = store.localName(@fromBackingInt(@intCast(@as(u32, @intCast(index))))) orelse continue;
        if (std.mem.eql(u8, name, "named_local")) matching_names += 1;
    }
    try std.testing.expectEqual(@as(usize, 1), matching_names);
}

fn expectPostCheckParallelismDeterministicLir(
    app_body: []const u8,
    parallel_procedure_root_fixture: bool,
) LowerToLirHarnessError!void {
    const gpa = std.testing.allocator;
    const cap = 1 << 22;
    const reference = try gpa.alloc(u8, cap);
    defer gpa.free(reference);
    var reference_writer = std.Io.Writer.fixed(reference);
    try runToLir(app_body, &reference_writer, .{
        .specialization_workers = 1,
        .parallel_procedure_root_fixture = parallel_procedure_root_fixture,
    }, null);

    for ([_]usize{ 2, 4 }) |specialization_workers| {
        for (0..2) |attempt| {
            const candidate = try gpa.alloc(u8, cap);
            defer gpa.free(candidate);
            var candidate_writer = std.Io.Writer.fixed(candidate);
            var timing: lir.CheckedPipeline.TimingSnapshot = .{};
            var solved_lir_parallel: lir.CheckedPipeline.SolvedLirParallelMetrics = .{};
            try runToLir(app_body, &candidate_writer, .{
                .specialization_workers = specialization_workers,
                .parallel_procedure_root_fixture = parallel_procedure_root_fixture,
                .timing_out = &timing,
                .solved_lir_parallel_metrics_out = &solved_lir_parallel,
                .reverse_post_check_completions = attempt == 1,
            }, if (parallel_procedure_root_fixture) expectNamedWorkerLocalCommitted else null);
            try std.testing.expectEqualStrings(reference_writer.buffered(), candidate_writer.buffered());
            if (parallel_procedure_root_fixture) {
                const parallel = timing.monotype_parallel;
                try std.testing.expectEqual(@as(u64, 2), parallel.root_tasks_submitted);
                try std.testing.expectEqual(@as(u64, 2), parallel.root_tasks_committed);
                try std.testing.expectEqual(
                    @as(u64, @intCast(specialization_workers + 1)),
                    parallel.peak_worker_lanes_available,
                );
                try std.testing.expect(parallel.peak_worker_lanes_used > 0);
                try std.testing.expect(parallel.peak_worker_lanes_used <= parallel.peak_worker_lanes_available);
                try std.testing.expect(solved_lir_parallel.task_waves > 0);
                try std.testing.expect(solved_lir_parallel.tasks_submitted >= 2);
                try std.testing.expect(solved_lir_parallel.tasks_committed > 0);
                try std.testing.expectEqual(
                    solved_lir_parallel.tasks_submitted,
                    solved_lir_parallel.tasks_committed,
                );
            }
        }
    }
}

/// Lower `app_body` for both pointer widths (with in-place `List.map` reuse
/// enabled) and assert the two LIR dumps are byte-identical. This guards that
/// lowering produces a target-independent op stream—the property that lets a
/// single lowered LIR image be cached across 32-bit and 64-bit targets. A
/// regression that reintroduced a pointer-width-dependent lowering decision
/// (for example, baking the `list_map_can_reuse` interchangeability check for
/// one width instead of carrying both) would make the dumps diverge and fail
/// here.
pub fn expectTargetIndependentLir(app_body: []const u8) LowerToLirHarnessError!void {
    const gpa = std.testing.allocator;
    const cap = 1 << 22;
    const buf_a = try gpa.alloc(u8, cap);
    defer gpa.free(buf_a);
    const buf_b = try gpa.alloc(u8, cap);
    defer gpa.free(buf_b);
    var writer_a = std.Io.Writer.fixed(buf_a);
    var writer_b = std.Io.Writer.fixed(buf_b);
    try runToLir(app_body, &writer_a, .{ .target_usize = .u32, .list_in_place_map = true }, null);
    try runToLir(app_body, &writer_b, .{ .target_usize = .u64, .list_in_place_map = true }, null);
    try std.testing.expectEqualStrings(writer_a.buffered(), writer_b.buffered());
}

/// Lower `app_body` with and without replaying completed interface summaries
/// and assert both runs produce the same specialization identities and
/// byte-identical LIR. A replay instantiates the summary's open cells as fresh
/// unresolved cells carrying their recorded defaults, so the live graph a
/// body's lowering reads cannot depend on whether a callee's summary was
/// already completed. The replaying run must actually hit a summary, and the
/// other must expand every request.
pub fn expectInterfaceSummaryReplayFaithfulLir(app_body: []const u8) LowerToLirHarnessError!void {
    var replayed: postcheck.Monotype.Lower.Diagnostics = .{};
    try expectInterfaceSummaryReplayFaithful(AppBodyLowering{ .app_body = app_body }, &replayed);
}

/// `expectInterfaceSummaryReplayFaithfulLir`, also reporting the replaying
/// run's Monotype work counters in `replayed`.
pub fn expectInterfaceSummaryReplayFaithfulLirWithDiagnostics(
    app_body: []const u8,
    replayed: *postcheck.Monotype.Lower.Diagnostics,
) LowerToLirHarnessError!void {
    try expectInterfaceSummaryReplayFaithful(AppBodyLowering{ .app_body = app_body }, replayed);
}

/// `expectInterfaceSummaryReplayFaithfulLirWithDiagnostics` for the app at
/// `app_path`.
pub fn expectAppPathInterfaceSummaryReplayFaithfulLirWithDiagnostics(
    app_path: []const u8,
    replayed: *postcheck.Monotype.Lower.Diagnostics,
) LowerToLirHarnessError!void {
    try expectInterfaceSummaryReplayFaithful(AppPathLowering{ .app_path = app_path }, replayed);
}

const AppBodyLowering = struct {
    app_body: []const u8,

    fn run(self: AppBodyLowering, dump: ?*std.Io.Writer, opts: LirLoweringOptions) LowerToLirHarnessError!void {
        try runToLir(self.app_body, dump, opts, null);
    }
};

const AppPathLowering = struct {
    app_path: []const u8,

    fn run(self: AppPathLowering, dump: ?*std.Io.Writer, opts: LirLoweringOptions) LowerToLirHarnessError!void {
        try lowerAppPathToLir(std.testing.allocator, self.app_path, dump, opts, null, null);
    }
};

fn expectInterfaceSummaryReplayFaithful(
    lowering: anytype,
    replayed: *postcheck.Monotype.Lower.Diagnostics,
) LowerToLirHarnessError!void {
    var expanded: postcheck.Monotype.Lower.Diagnostics = .{};
    try lowering.run(null, .{ .monotype_only = true, .monotype_diagnostics_out = replayed });
    try lowering.run(null, .{
        .monotype_only = true,
        .monotype_diagnostics_out = &expanded,
        .replay_interface_summaries = false,
    });
    try std.testing.expect(replayed.specialization.interface_summary_hits > 0);
    try std.testing.expectEqual(@as(u64, 0), expanded.specialization.interface_summary_hits);

    const gpa = std.testing.allocator;
    const cap = 1 << 22;
    const buf_a = try gpa.alloc(u8, cap);
    defer gpa.free(buf_a);
    const buf_b = try gpa.alloc(u8, cap);
    defer gpa.free(buf_b);
    var writer_a = std.Io.Writer.fixed(buf_a);
    var writer_b = std.Io.Writer.fixed(buf_b);
    try lowering.run(&writer_a, .{ .dump_proc_identities = true });
    try lowering.run(&writer_b, .{
        .dump_proc_identities = true,
        .replay_interface_summaries = false,
    });
    try std.testing.expectEqualStrings(writer_a.buffered(), writer_b.buffered());
}

fn runToLir(
    app_body: []const u8,
    dump: ?*std.Io.Writer,
    opts: LirLoweringOptions,
    inspect: ?LirInspectFn,
) LowerToLirHarnessError!void {
    try runToLirInspected(app_body, dump, opts, inspect, null);
}

fn runToLirInspected(
    app_body: []const u8,
    dump: ?*std.Io.Writer,
    opts: LirLoweringOptions,
    inspect: ?LirInspectFn,
    inspect_lowered: ?LoweredInspectFn,
) LowerToLirHarnessError!void {
    const gpa = std.testing.allocator;
    var tmp_dir = std.testing.tmpDir(.{});
    defer tmp_dir.cleanup();

    try tmp_dir.dir.createDirPath(std.testing.io, ".roc_echo_platform");
    const app_exports = if (opts.prepared_direct_call_root_fixture)
        "main!, auxiliary_a!, auxiliary_b!, auxiliary_c!, auxiliary_d!"
    else if (opts.parallel_procedure_root_fixture)
        "main!, auxiliary!"
    else
        "main!";
    const auxiliary_source = if (opts.parallel_procedure_root_fixture)
        "\nauxiliary! = |arg| {\n    named_local = arg\n    named_local\n}\n"
    else
        "";
    var module_imports: std.ArrayList(u8) = .empty;
    defer module_imports.deinit(gpa);
    for (opts.modules) |module| {
        const file_name = try std.fmt.allocPrint(gpa, "{s}.roc", .{module.name});
        defer gpa.free(file_name);
        try tmp_dir.dir.writeFile(std.testing.io, .{ .sub_path = file_name, .data = module.source });
        try module_imports.appendSlice(gpa, "import ");
        try module_imports.appendSlice(gpa, module.name);
        try module_imports.append(gpa, '\n');
    }
    const synthetic_source = try std.fmt.allocPrint(
        gpa,
        "app [{s}] {{ pf: platform \"./.roc_echo_platform/main.roc\" }}\n\n" ++
            "import pf.Echo\n{s}\n" ++
            "echo! = |msg| Echo.line!(msg)\n\n" ++
            "{s}\n" ++
            "{s}",
        .{ app_exports, module_imports.items, auxiliary_source, app_body },
    );
    defer gpa.free(synthetic_source);
    try tmp_dir.dir.writeFile(std.testing.io, .{
        .sub_path = "main.roc",
        .data = synthetic_source,
    });
    const platform_source: []const u8 = if (opts.prepared_direct_call_root_fixture)
        \\platform ""
        \\    requires {} {
        \\        main! : List(Str) => Try({}, [Exit(I8), ..]),
        \\        auxiliary_a! : I64 => I64,
        \\        auxiliary_b! : I64 => I64,
        \\        auxiliary_c! : I64 => I64,
        \\        auxiliary_d! : I64 => I64,
        \\    }
        \\    exposes [Echo]
        \\    packages {}
        \\    provides { "roc_main": main_for_host! }
        \\    hosted { "roc_echo_line": Echo.line! }
        \\
        \\import Echo
        \\
        \\main_for_host! : List(Str) => I8
        \\main_for_host! = |args| {
        \\    _a = auxiliary_a!(0)
        \\    _b = auxiliary_b!(0)
        \\    _c = auxiliary_c!(0)
        \\    _d = auxiliary_d!(0)
        \\    match main!(args) {
        \\        Ok({}) => 0
        \\        Err(Exit(code)) => code
        \\        Err(other) => {
        \\            Echo.line!("Program exited with error: ${Str.inspect(other)}")
        \\            1
        \\        }
        \\    }
        \\}
    else if (opts.parallel_procedure_root_fixture)
        \\platform ""
        \\    requires {} {
        \\        main! : List(Str) => Try({}, [Exit(I8), ..]),
        \\        auxiliary! : I64 => I64,
        \\    }
        \\    exposes [Echo]
        \\    packages {}
        \\    provides { "roc_main": main_for_host! }
        \\    hosted { "roc_echo_line": Echo.line! }
        \\
        \\import Echo
        \\
        \\main_for_host! : List(Str) => I8
        \\main_for_host! = |args| {
        \\    _auxiliary_result = auxiliary!(0)
        \\    match main!(args) {
        \\        Ok({}) => 0
        \\        Err(Exit(code)) => code
        \\        Err(other) => {
        \\            Echo.line!("Program exited with error: ${Str.inspect(other)}")
        \\            1
        \\        }
        \\    }
        \\}
    else
        \\platform ""
        \\    requires {} { main! : List(Str) => Try({}, [Exit(I8), ..]) }
        \\    exposes [Echo]
        \\    packages {}
        \\    provides { "roc_main": main_for_host! }
        \\    hosted { "roc_echo_line": Echo.line! }
        \\
        \\import Echo
        \\
        \\main_for_host! : List(Str) => I8
        \\main_for_host! = |args|
        \\    match main!(args) {
        \\        Ok({}) => 0
        \\        Err(Exit(code)) => code
        \\        Err(other) => {
        \\            Echo.line!("Program exited with error: ${Str.inspect(other)}")
        \\            1
        \\        }
        \\    }
    ;
    try tmp_dir.dir.writeFile(std.testing.io, .{
        .sub_path = ".roc_echo_platform/main.roc",
        .data = platform_source,
    });
    try tmp_dir.dir.writeFile(std.testing.io, .{
        .sub_path = ".roc_echo_platform/Echo.roc",
        .data =
        \\Echo := [].{
        \\    line! : Str => {}
        \\}
        ,
    });
    const app_path = try tmp_dir.dir.realPathFileAlloc(std.testing.io, "main.roc", gpa);
    defer gpa.free(app_path);

    try lowerAppPathToLir(opts.allocator orelse gpa, app_path, dump, opts, inspect, inspect_lowered);
}

/// Keep structural and executable inspections on the same lowering policy.
fn loweringTarget(opts: LirLoweringOptions) lir.CheckedPipeline.TargetConfig {
    return .{
        .comptime_value_reads = opts.shared_comptime_reads,
        .specialization_strategy = opts.specialization_strategy,
        .target_usize = opts.target_usize,
        .inline_mode = opts.inline_mode,
        .spec_constr_clone_inlining = opts.spec_constr_clone_inlining,
        .spec_constr_call_pattern_copies = opts.spec_constr_call_pattern_copies,
        .prove_uniqueness = !opts.dev_lir,
        .specialize_arc_modes = opts.optimized_lir,
        .owned_proc_signatures = opts.dev_lir,
        .site_code_keys = opts.dev_lir,
        .zero_dict_seed = opts.dev_lir,
        .reuse_boxes = !opts.dev_lir,
        .reads_branch_expectations = !opts.dev_lir,
        .scoped_gvn = opts.optimized_lir,
        .sink_pure = opts.optimized_lir,
        .tag_reachability = opts.optimized_lir,
        .thread_confined_rc = opts.optimized_lir,
        .immortal_string_literals = opts.optimized_lir,
        .consume_dead_boxes = opts.consume_dead_boxes,
        .list_in_place_map = opts.list_in_place_map,
        .prove_ranges = opts.prove_ranges,
        .work_metrics = opts.work_metrics_out,
        .replay_interface_summaries = .{ .value = opts.replay_interface_summaries },
        .lifted_expr_count_out = opts.lifted_expr_count_out,
        .solved_lir_parallel_metrics_out = opts.solved_lir_parallel_metrics_out,
        .lir_pass_parallel_metrics_out = opts.lir_pass_parallel_metrics_out,
        .arc_parallel_metrics_out = opts.arc_parallel_metrics_out,
        .spec_constr_parallel_metrics_out = opts.spec_constr_parallel_metrics_out,
    };
}

/// `CoreCtx.VTable.writeStderr` for a context whose `ctx` is the
/// `LirLoweringOptions.stderr_out` writer.
fn captureStderr(raw: ?*anyopaque, _: std.Io, data: []const u8) CoreCtx.StdioError!void {
    const out: *std.Io.Writer.Allocating = @ptrCast(@alignCast(raw.?));
    out.writer.writeAll(data) catch return error.IoError;
}

fn lowerAppPathToLir(
    gpa: std.mem.Allocator,
    app_path: []const u8,
    dump: ?*std.Io.Writer,
    opts: LirLoweringOptions,
    inspect: ?LirInspectFn,
    inspect_lowered: ?LoweredInspectFn,
) LowerToLirHarnessError!void {
    var arena_impl = collections.SingleThreadArena.init(gpa);
    defer arena_impl.deinit();
    const arena = arena_impl.allocator();

    const builtin_modules = try sharedBuiltinModules();

    var roc_ctx = CoreCtx.default(gpa, arena, std.testing.io);
    if (opts.stderr_out) |out| {
        roc_ctx.ctx = out;
        roc_ctx.vtable.writeStderr = captureStderr;
    }

    var coord = try Coordinator.init(
        gpa,
        if (opts.specialization_workers > 1) .multi_threaded else .single_threaded,
        opts.specialization_workers,
        roc_target.RocTarget.detectNative(),
        builtin_modules,
        compiler_identity.compiler_compatibility_id,
        null,
        roc_ctx,
        opts.specialization_strategy,
    );
    defer coord.deinit();
    coord.enable_hosted_transform = true;

    try coord.start();
    try coord.discoverAppFromPath(arena, .{ .entry_path = app_path });
    try coord.coordinatorLoop();
    if (!opts.allow_user_errors and coord.hasUserErrors()) {
        var reports = coord.iterReports();
        while (reports.next()) |entry| {
            var rendered = std.Io.Writer.Allocating.init(gpa);
            defer rendered.deinit();
            try entry.report.render(&rendered.writer, .markdown);
            std.debug.print("{s}\n", .{rendered.written()});
        }
    }
    if (!opts.allow_user_errors) {
        try std.testing.expect(!coord.hasUserErrors());
    }

    try coord.finishCheckedProgram(.executable_artifacts);
    if (!opts.allow_user_errors) {
        try std.testing.expect(!coord.hasUserErrors());
    }
    if (opts.expected_report_title) |title| {
        var found: usize = 0;
        var reports = coord.iterReports();
        while (reports.next()) |entry| {
            if (std.mem.eql(u8, entry.report.title, title)) found += 1;
        }
        if (opts.expected_report_count) |count| {
            try std.testing.expectEqual(count, found);
        } else {
            try std.testing.expect(found != 0);
        }
    } else std.debug.assert(opts.expected_report_count == null);

    const root = coord.executableRootCheckedArtifact();
    const imports = try coord.collectImportedArtifactViews(arena, root);
    const relations = try coord.collectRelationArtifactViews(arena, root);

    // These scheduler fixtures explicitly exercise checked procedure-use roots;
    // ordinary host compilation selects only provided exports.
    const lir_roots = if (opts.parallel_procedure_root_fixture or opts.prepared_direct_call_root_fixture)
        try root.root_requests.runtimeRequests().toOwnedSlice(gpa)
    else
        try lir.CheckedPipeline.selectPlatformEntrypointRoots(gpa, root.root_requests.runtimeRequests());
    defer gpa.free(lir_roots);
    if (opts.parallel_procedure_root_fixture) {
        var procedure_use_roots: usize = 0;
        for (lir_roots) |request| {
            if (request.procedure_use != null) procedure_use_roots += 1;
        }
        try std.testing.expectEqual(@as(usize, 2), procedure_use_roots);
    }

    if (opts.monotype_only) {
        var diagnostics: postcheck.Monotype.Lower.Diagnostics = .{};
        const modules: postcheck.Common.CheckedModules = .{
            .root = check.CheckedArtifact.loweringViewWithRelations(root, relations),
            .imports = imports,
        };
        try modules.demandBodyIndexes();
        var mono = try postcheck.Monotype.Lower.run(
            gpa,
            modules,
            .{ .requests = lir_roots },
            .{
                .diagnostics = if (opts.monotype_diagnostics_out != null) &diagnostics else null,
                .replay_interface_summaries = .{ .value = opts.replay_interface_summaries },
            },
        );
        mono.deinit();
        if (opts.monotype_diagnostics_out) |out| out.* = diagnostics;
        return;
    }

    var timing = lir.CheckedPipeline.Timing.init(std.testing.io);
    if (opts.detailed_monotype_diagnostics) timing.enableDetail();
    const coordinator_executor = if (opts.specialization_workers > 1)
        coord.postCheckExecutor()
    else
        null;
    const reverse_completion_buffer: []base.post_check_task_executor.Completion = if (coordinator_executor != null and opts.reverse_post_check_completions)
        try gpa.alloc(base.post_check_task_executor.Completion, coordinator_executor.?.worker_count)
    else
        &.{};
    defer if (reverse_completion_buffer.len != 0) gpa.free(reverse_completion_buffer);
    var reverse_executor = if (coordinator_executor) |executor|
        ReverseCompletionExecutor{
            .inner = executor,
            .completion_buffer = reverse_completion_buffer,
        }
    else
        undefined;
    const post_check_executor = if (opts.post_check_executor_override) |executor| executor else if (coordinator_executor) |executor|
        if (opts.reverse_post_check_completions) reverse_executor.executor() else executor
    else
        null;
    const lower_modules: lir.CheckedPipeline.CheckedModuleSet = .{
        .root = check.CheckedArtifact.loweringViewWithRelations(root, relations),
        .imports = imports,
    };
    const lower_roots: lir.CheckedPipeline.RootRequestSet = .{
        .requests = lir_roots,
        .include_internal_static_data = opts.include_internal_static_data,
    };
    var lower_target = loweringTarget(opts);
    lower_target.completed_scalar_values = if (coord.program_session) |*session|
        if (session.completed) |*completed| &completed.scalar_values else null
    else
        null;
    lower_target.post_check_executor = post_check_executor;
    lower_target.timing = if (opts.timing_out != null) &timing else null;
    if (opts.prepared_inspect) |prepared_inspect| {
        var prepared = try lir.CheckedPipeline.prepareCheckedModulesMonotype(gpa, lower_modules, lower_roots, lower_target);
        defer prepared.deinit();
        inspected_modules = lower_modules;
        defer inspected_modules = null;
        try prepared_inspect(&prepared);
        return;
    }
    var lowered = try lir.CheckedPipeline.lowerCheckedModulesToLir(gpa, lower_modules, lower_roots, lower_target);
    defer lowered.deinit();
    if (inspect_lowered != null or lowered.lir_result.static_data_values.items.len != 0) {
        // Executing a lowered program, or reading its static values, requires
        // the same complete readonly image that a linked program receives.
        const exports = try static_materialization.buildStaticDataForWidth(gpa, .{
            .root = lower_modules.root,
            .imports = lower_modules.imports,
        }, &lowered, opts.target_usize, .{});
        if (lowered.frozen_static_data) |*frozen| frozen.deinit();
        lowered.frozen_static_data = .{ .allocator = gpa, .exports = exports };
    }
    if (opts.timing_out) |timing_out| timing_out.* = timing.snapshot();

    if (dump) |writer| {
        const store = &lowered.lir_result.store;
        const layouts = &lowered.lir_result.layouts;
        for (0..store.getProcSpecs().len) |index| {
            if (opts.dump_proc_identities) {
                const proc_id: lir.LIR.LirProcSpecId = @fromBackingInt(@intCast(@as(u32, @intCast(index))));
                const proc = store.getProcSpec(proc_id);
                try writer.print("identity={x} symbol={d} debug_name={s} borrowed_params={x} ret_borrowed={} ret_lenders={x}\n", .{
                    &proc.identity.bytes,
                    proc.name.raw(),
                    store.procDebugName(proc_id) orelse "<synthetic>",
                    proc.rc_borrowed_params,
                    proc.rc_ret_borrowed,
                    proc.rc_ret_lenders,
                });
            }
            try lir.DebugPrint.writeProc(gpa, store, layouts, @fromBackingInt(@intCast(@as(u32, @intCast(index)))), writer);
        }
    }

    if (inspect) |inspect_fn| {
        try inspect_fn(&lowered.lir_result.store, &lowered.lir_result.layouts);
    }

    if (inspect_lowered) |inspect_fn| {
        inspected_modules = lower_modules;
        defer inspected_modules = null;
        try inspect_fn(&lowered);
    }
}
