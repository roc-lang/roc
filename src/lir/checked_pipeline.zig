//! Public checked-module-to-LIR lowering API.
//!
//! This is the only public lowering entrance after checking. It consumes
//! complete checked modules, explicit root requests, and target configuration.
//! It returns LIR or resource failure.

const std = @import("std");
const collections = @import("collections");
const builtin = @import("builtin");
const base = @import("base");
const check = @import("check");
const core = @import("lir_core");

const Arc = @import("arc.zig");
const ArenaLower = @import("arena_lower.zig");
const LoopInterchange = @import("loop_interchange.zig");
const LoopVectorize = @import("loop_vectorize.zig");
const ImmortalLocals = @import("immortal_locals.zig");
const TailDrive = @import("tail_drive.zig");
const FrameCallables = @import("frame_callables.zig");
const ProcPasses = @import("proc_passes.zig");
const RangeProve = @import("range_prove.zig");
const ReturnSlot = @import("return_slot.zig");
const ErasedOwner = @import("erased_owner.zig");
const StrAppend = @import("str_append.zig");

/// Completed compile-time scalar roots a forked continuation lowers as literals.
pub const CompletedScalarValues = postcheck.ComptimeScalarValues.CompletedScalarValues;
/// The erased callables completed compile-time values hold, which a
/// continuation compiles whether or not its own code creates them.
pub const CompletedErasedMembers = postcheck.CompletedErasedMembers;
/// Which runtime specializations compile-time evaluation must lower.
pub const LiteralDemand = postcheck.LiteralDemand;
const TagReachability = @import("tag_reachability.zig");
const ScopedGvn = @import("scoped_gvn.zig");
const SinkPure = @import("sink_pure.zig");
const ReachableProcs = @import("reachable_procs.zig");
const DebugPrint = @import("debug_print.zig");
const PassDump = @import("pass_dump.zig");
const LIR = core.LIR;
const CheckedArithmetic = core.CheckedArithmetic;
const LirImage = @import("lir_image.zig");
const LirProgram = core.Program;
const postcheck = @import("postcheck");

const Allocator = std.mem.Allocator;
const checked = check.CheckedModule;

/// Committed ordinary-data layouts for checked source ABI requests.
pub const CheckedAbiLayouts = struct {
    allocator: Allocator,
    lowered: LoweredProgram,
    roots: []const @import("layout").Idx,

    /// The layout store every root layout belongs to.
    pub fn layouts(self: *CheckedAbiLayouts) *@import("layout").Store {
        return &self.lowered.lir_result.layouts;
    }

    pub fn deinit(self: *CheckedAbiLayouts) void {
        self.allocator.free(self.roots);
        self.lowered.deinit();
    }
};

/// Resolve public data layouts for checked source ABI requests. Requests and
/// results have the same order and share one layout store. Every ABI fact a
/// caller reads is an explicit width query, so `target_usize` only sizes the
/// store.
pub fn resolveCheckedAbiLayouts(
    allocator: Allocator,
    modules: CheckedModuleSet,
    requests: []const checked.CheckedTypeId,
    target_usize: base.target.TargetUsize,
) LowerResourceError!CheckedAbiLayouts {
    var lowered = try lowerCheckedModulesToLir(
        allocator,
        modules,
        .{ .layout_requests = requests },
        .{ .target_usize = target_usize, .specialization_strategy = .lss, .layout_request_const_plans = false },
    );
    errdefer lowered.deinit();
    const roots = try allocator.alloc(@import("layout").Idx, requests.len);
    errdefer allocator.free(roots);
    for (requests, roots) |request, *root| {
        root.* = for (lowered.lir_result.requested_layouts.items) |served| {
            if (served.checked_type == request) break served.layout_idx;
        } else checkedPipelineInvariant("lowering served no layout for a requested checked ABI type");
    }
    return .{ .allocator = allocator, .lowered = lowered, .roots = roots };
}

/// The export interfaces a `.boxy` module unit compiles its calls against.
pub const BoxyExportInterfaces = postcheck.Boxy.Lower.ExportInterfaces;
/// The identity a `.boxy` unit's object defines a module's template worker under.
pub const boxyTemplateWorkerIdentity = postcheck.Boxy.Lower.templateWorkerIdentity;
/// What reading a `.boxy` program's function values takes after lowering.
pub const BoxyStoredFunctions = postcheck.Boxy.StoredFn.Retained;
pub const BoxyFunctionMetadata = postcheck.Boxy.StoredFn;
/// The constant schema of the roots the checked-value writer completes.
pub const BoxyValueSchema = postcheck.Boxy.ValueSchema;
/// The names the modules of one link give their workers and nominal types.
pub const BoxyModuleNames = postcheck.Boxy.Types.ModuleNames;

/// The host boundary of a `.boxy` platform entrypoint: the layouts its
/// arguments and result are committed at and the named schemas they reach,
/// for a caller that runs the entrypoint from unit images without lowering
/// its program (design.md "Unit-Image Glue Execution").
pub const BoxyEntrypointBoundary = struct {
    schema: postcheck.Boxy.EntrypointSchema,
    runtime_value_schemas: RuntimeValueSchemaStore,

    /// The boundary of the entrypoint `request` asks for, a root of the root
    /// module of `modules`.
    pub fn init(allocator: Allocator, modules: CheckedModuleSet, request: checked.RootRequest, target_usize: base.target.TargetUsize) Allocator.Error!BoxyEntrypointBoundary {
        var schema = try postcheck.Boxy.EntrypointSchema.init(allocator, modules, request, target_usize);
        const named = schema.named;
        schema.named = postcheck.SolvedLirLower.RuntimeSchemaStore.init(allocator);
        return .{ .schema = schema, .runtime_value_schemas = convertRuntimeSchemas(allocator, named) };
    }

    pub fn deinit(self: *BoxyEntrypointBoundary) void {
        self.runtime_value_schemas.deinit();
        self.schema.deinit();
        self.* = undefined;
    }

    /// The store every layout of the boundary is committed in.
    pub fn layouts(self: *const BoxyEntrypointBoundary) *const @import("layout").Store {
        return self.schema.layouts();
    }

    /// The layout of each argument, in order.
    pub fn argLayouts(self: *const BoxyEntrypointBoundary) []const @import("layout").Idx {
        return self.schema.arg_layouts;
    }

    /// The layout of the result.
    pub fn retLayout(self: *const BoxyEntrypointBoundary) @import("layout").Idx {
        return self.schema.ret_layout;
    }
};

/// Resource failure while lowering checked modules to LIR, plus the one
/// checked input this entrance rejects outright: see
/// `requireHostedProceduresBound`.
pub const LowerResourceError = Allocator.Error || HostedBindingError;

/// A hosted declaration the platform header's hosted section never named. The
/// compile that produced it already carries checking's report of the missing
/// entry, so callers stop rather than adding a message of their own.
pub const HostedBindingError = error{HostedFunctionNotBound};
/// An explicit checked constant requested for target static-data materialization.
pub const StaticDataRequest = postcheck.Common.StaticDataRequest;

pub const SpecializationStrategy = base.SpecializationStrategy;

/// Root checked module plus the checked imports visible to post-check lowering.
pub const CheckedModuleSet = postcheck.Common.CheckedModules;

/// Root requests that determine which checked definitions become LIR roots.
pub const RootRequestSet = struct {
    requests: []const checked.RootRequest = &.{},
    /// Checked module owning each request type; empty for root-module requests.
    source_modules: []const checked.ModuleId = &.{},
    layout_requests: []const checked.CheckedTypeId = &.{},
    /// Explicit checked constants to restore as readonly target data.
    static_data_requests: []const postcheck.Common.StaticDataRequest = &.{},
    /// Request layouts and materialization roots for host-visible provided data.
    include_provided_data_exports: bool = false,
    /// Restore eligible stored constants as internal readonly static values.
    include_internal_static_data: bool = false,
    test_plan_metadata: []const postcheck.Common.RootTestPlanMetadata = &.{},
    /// The requests from this position on are discovery roots; see
    /// `postcheck.Common.RootRequests.discovery_start`.
    discovery_start: ?usize = null,
    literal_demand: ?*const postcheck.LiteralDemand.LiteralDemand = null,
};

/// Deterministic task counts for parallel solved-LIR body lowering.
pub const SolvedLirParallelMetrics = postcheck.SolvedLirLower.ParallelMetrics;

/// Exact staged SpecConstr work, independent of worker completion order.
pub const SpecConstrParallelMetrics = postcheck.MonotypeLifted.SpecConstr.ParallelMetrics;
pub const SpecConstrPhase = postcheck.MonotypeLifted.SpecConstr.Phase;

/// Deterministic worker counters for procedure-local LIR optimization phases.
pub const LirPassParallelMetrics = ProcPasses.ParallelMetrics;
/// ARC worker task counts and deterministic serial-or-parallel work totals.
pub const ArcParallelMetrics = Arc.ParallelMetrics;
/// Procedure-local optimization phases, in pipeline order.
pub const LirPassPhase = ProcPasses.Phase;

/// Producer-side work counts, independent of elapsed time and output size.
pub const WorkMetrics = struct {
    monotype_runs: u32 = 0,
    solved_runs: u32 = 0,
    lir_continuations: u32 = 0,
    /// What the range prover's work on the lowered procedures cost.
    range_prove: RangeProve.WorkStats = .{},
};

/// Dev keeps standalone procedures eligible for reuse in other programs.
/// Compile-time evaluation uses the same source-independent policy.
pub const dev_inline_mode: InlineMode = .procedures;

/// SpecConstr's clone-inlining scope for dev builds and compile-time
/// evaluation.
pub const dev_spec_constr_clone_inlining: SpecConstrCloneInlining = .no_calls;

/// Target settings and checked module state for the checked-to-LIR pipeline.
pub const TargetConfig = struct {
    work_metrics: ?*WorkMetrics = null,
    target_usize: base.target.TargetUsize = base.target.TargetUsize.native,
    /// Bytes the consumer's erased callable values reserve at the start of
    /// their captures (`LirProgram.Result.erased_capture_prefix`).
    erased_capture_prefix: u32 = 0,
    specialization_strategy: SpecializationStrategy = .lss,
    /// The consumer's actual code provider, declared before producer lowering.
    /// Reuse checking workers for generic post-check tasks when available.
    post_check_executor: ?base.post_check_task_executor.Executor = null,
    checked_module_state: CheckedModuleState = .complete,
    /// The compilation session supplies evaluated root slots for these reads.
    comptime_value_reads: bool = false,
    /// With `comptime_value_reads`, the program lowers and publishes only the
    /// compile-time roots it demands (design.md "Demand-Driven Compile-Time
    /// Evaluation").
    demand_driven_comptime_roots: bool = false,
    /// Validate every compile-time root, as an explicit test run does.
    validate_every_comptime_root: bool = false,
    /// For `.boxy`: the module whose object this lowering emits, with every
    /// other module's worker an imported symbol (design.md "Per-Module
    /// Output"); null lowers everything the roots reach as one program.
    boxy_unit: ?postcheck.Boxy.Lower.ModuleUnit = null,
    /// A `.boxy` lowering of a compile-time evaluator's roots
    /// (`postcheck.Boxy.Lower.Input.compile_time`).
    boxy_compile_time: bool = false,
    /// With `boxy_compile_time`, the roots hold function values
    /// (`postcheck.Boxy.Lower.Input.stored_functions`).
    boxy_stored_functions: bool = false,
    /// Content identity of a compiler-only module unit's function/type metadata.
    boxy_function_unit: ?[32]u8 = null,
    /// The compilation session evaluates the program's literal roots.
    literal_roots: bool = false,
    inline_mode: InlineMode = .none,
    /// Optional ARC mode specialization belongs to the consumer's optimization
    /// policy, independently of whether source wrappers are inlined.
    specialize_arc_modes: bool = false,
    /// ARC's static uniqueness proofs. They only remove runtime refcount
    /// checks, so optimized consumers enable them and the rest keep the
    /// checks and skip the analysis.
    prove_uniqueness: bool = false,
    /// Drop the retains and releases of string literals, which are image
    /// data. They only ever decide to do nothing at runtime, so optimized
    /// consumers drop them and the rest keep them and skip the analysis.
    immortal_string_literals: bool = false,
    /// Direct-call inlining scope for SpecConstr's value-aware clones.
    /// Optimized builds use `.all_calls`; dev builds use `.no_calls`
    /// so post-check time and emitted program size stay bounded. Consulted
    /// only when `inline_mode` is not `.none`, since that is what gates
    /// SpecConstr itself.
    spec_constr_clone_inlining: SpecConstrCloneInlining = .all_calls,
    inline_expects: InlineExpectMode = .run,
    /// Whether ARC may consume a dead Box lender while unboxing.
    consume_dead_boxes: bool = false,
    /// Lower non-escaping allocations to stack slots and LIFO scoped bump arenas
    /// after ARC, specializing pure returning callees and eliding RC on promoted
    /// components. Kept false until backend lowering lands in Stage 1B.2.
    enable_scoped_arenas: bool = false,
    /// Lower `Dict`'s pseudo-random seed to zero. The seed decides only bucket
    /// placement, never anything a program observes, so it changes only
    /// hash-flooding resistance; dev builds and compile-time evaluation lower
    /// it to zero so their code is identical, and optimized builds, which are
    /// what get deployed, keep the runtime seed.
    zero_dict_seed: bool = false,
    /// Allow `List.map` and `List.update` to reuse a unique input list's
    /// allocation. Map additionally requires interchangeable input and output
    /// element layouts. Optimized builds enable this; dev builds and
    /// compile-time evaluation leave it off so the in-place branches are
    /// dropped during lowering.
    list_in_place_map: bool = false,
    /// Record each platform entrypoint's host boundary digest in its root
    /// metadata. Only consumers that compare host interfaces across hot
    /// reload generations ask for it.
    host_boundary_digests: bool = false,
    /// Give site-named procedures stable code identities across consumers.
    site_code_keys: bool = false,
    /// Keep the dev procedure ownership ABI independent of caller demand.
    /// Optimized consumers leave this off and infer their base signatures.
    owned_proc_signatures: bool = false,
    /// Thread slack counters through loop-carried append-only lists so the
    /// per-element ownership and capacity checks amortize. Always on outside
    /// tests; shape-comparison tests turn it off because promotion
    /// intentionally changes the loop skeleton of qualifying sides.
    promote_loop_appends: base.TestSwitch(true) = .{},
    /// Let Monotype replay completed interface summaries. Always on outside
    /// tests; tests turn it off to expand every interface request freshly,
    /// which must lower the same program.
    replay_interface_summaries: base.TestSwitch(true) = .{},
    /// Route each literal tag edge straight to the arm that matches it:
    /// tag-case fusion and known-tag jump threading. Every runtime
    /// optimization level runs them, as it does TRMC and loop append
    /// promotion, because they bound list copying rather than shave constant
    /// factors: while a tag's match is not resolved on its edge, a value the
    /// other arms keep is live across the producer, so a list the producer
    /// appends to is copied once per loop iteration.
    fuse_tag_cases: bool = true,
    /// Box reuse exists only to make the produced program faster, so
    /// `--opt=dev` skips it, since it trades program speed for compile speed.
    reuse_boxes: bool = true,
    /// Let ARC prove allocations the host can never touch and give them
    /// single-threaded count updates. Optimized builds enable this; dev
    /// builds, compile-time evaluation, and the interpreter use only atomic
    /// count updates.
    thread_confined_rc: bool = false,
    /// Build ConstStore materialization plans for requested layouts.
    /// Disable this only for consumers that read requested layout metadata and
    /// never materialize requested-layout values.
    layout_request_const_plans: bool = true,
    /// Delete LIR switch edges whose tag discriminants are unreachable. This
    /// is enabled for optimized builds and kept off for dev and compile-time
    /// evaluation.
    tag_reachability: bool = false,
    /// Run pre-ARC scoped GVN, copy propagation, aggregate beta-reduction,
    /// constant/branch-dominance switch folding, and dead pure-def cleanup.
    /// Enabled for optimized builds (`--opt=speed`, `--opt=size`) and kept off
    /// for dev and compile-time evaluation.
    scoped_gvn: bool = false,
    /// Sink `PureTotal` statements into the single switch arm that consumes
    /// them before ARC. Enabled for optimized builds and kept off for dev and
    /// compile-time evaluation.
    sink_pure: bool = false,
    /// The consumer reads the cold-default marks of switches on `bool_likely`
    /// conditions, so the `branch_expectation` pass runs. Only the LLVM
    /// backend reads them; dev builds, the interpreter and compile-time
    /// evaluation turn this off.
    reads_branch_expectations: bool = true,
    /// Elide checks proven always-safe by unsigned value-range analysis. This
    /// is enabled for optimized builds and kept off for dev and compile-time
    /// evaluation.
    prove_ranges: bool = false,
    /// Interchange profitable 2-3 level perfect counted loop nests after
    /// post-ARC scalar specialization and before `ArenaLower`.
    enable_loop_interchange: bool = false,
    /// Vectorize proven in-bounds contiguous counted loops into 128-bit SIMD
    /// after post-ARC scalar specialization and before `ArenaLower`.
    enable_loop_vectorize: bool = false,
    /// Optional deterministic task counts for solved-LIR body-shard lowering.
    solved_lir_parallel_metrics_out: ?*SolvedLirParallelMetrics = null,
    /// Per-run staged specialization counters; SpecConstr owns resetting them.
    spec_constr_parallel_metrics_out: ?*SpecConstrParallelMetrics = null,
    /// Reset once before the LIR pass pipeline, then accumulated across phases.
    lir_pass_parallel_metrics_out: ?*LirPassParallelMetrics = null,
    /// Per-run ARC counters; ARC insertion owns resetting this output.
    arc_parallel_metrics_out: ?*ArcParallelMetrics = null,
    /// Receives the expression count of the lifted program handed to lambda-set
    /// solving. Every later post-check stage walks that program in full, so the
    /// count is the size measure a growth regression shows up in.
    lifted_expr_count_out: ?*usize = null,
    /// Completed compile-time scalar roots for a continuation lowered after
    /// the host program completed; the lowerer emits them as literals so the
    /// LIR passes see the constants instead of slot reads.
    completed_scalar_values: ?*const CompletedScalarValues = null,
    /// Optional timing accumulator for the checked-to-LIR pipeline.
    timing: ?*Timing = null,
};

/// Counts of the demand-driven compile-time specialization decisions
/// (design.md "Demand-Driven Compile-Time Specialization").
pub const DemandMetrics = struct {
    /// Runtime roots of the program, offered to discovery.
    program_roots: u64 = 0,
    /// Runtime roots specialized for discovery.
    discovery_roots: u64 = 0,
    /// Checked modules the literal-demand analysis read.
    modules: u64 = 0,
    /// Procedure templates the literal-demand analysis read.
    templates: u64 = 0,
    /// Templates whose own checked data can contribute to a literal root.
    source_templates: u64 = 0,
    /// Templates whose specializations can register a literal root.
    reaching_templates: u64 = 0,
    /// Nominal types with their own literal conversion.
    custom_literal_types: u64 = 0,
    /// Monotype counters; see `postcheck.Monotype.Lower.DemandCounters`.
    monotype: postcheck.Monotype.Lower.DemandCounters = .{},

    pub fn add(self: *DemandMetrics, other: DemandMetrics) void {
        inline for (@typeInfo(DemandMetrics).@"struct".field_names) |name| {
            if (comptime std.mem.eql(u8, name, "monotype")) {
                inline for (@typeInfo(postcheck.Monotype.Lower.DemandCounters).@"struct".field_names) |inner| {
                    @field(self.monotype, inner) += @field(other.monotype, inner);
                }
            } else {
                @field(self, name) += @field(other, name);
            }
        }
    }
};

/// Thread-safe timing totals for the checked-to-LIR pipeline.
pub const Timing = struct {
    std_io: std.Io,
    demand_mutex: std.Io.Mutex = .init,
    demand: DemandMetrics = .{},
    detailed: bool = false,
    monotype_diagnostics_mutex: std.Io.Mutex = .init,
    monotype_diagnostics: postcheck.Monotype.Lower.Diagnostics = .{},
    solved_lir_parallel_mutex: std.Io.Mutex = .init,
    solved_lir_parallel: SolvedLirParallelMetrics = .{},
    spec_constr_parallel_mutex: std.Io.Mutex = .init,
    spec_constr_parallel: SpecConstrParallelMetrics = .{},
    lir_pass_parallel_mutex: std.Io.Mutex = .init,
    lir_pass_parallel: LirPassParallelMetrics = .{},
    arc_parallel_mutex: std.Io.Mutex = .init,
    arc_parallel: ArcParallelMetrics = .{},
    monotype_ns: TimingCounter = .{},
    monotype_setup_ns: TimingCounter = .{},
    monotype_procedure_specialization_ns: TimingCounter = .{},
    monotype_procedure_root_wrapper_ns: TimingCounter = .{},
    monotype_procedure_lookup_reservation_ns: TimingCounter = .{},
    monotype_procedure_dispatch_evidence_ns: TimingCounter = .{},
    monotype_procedure_body_graph_setup_ns: TimingCounter = .{},
    monotype_procedure_body_lowering_ns: TimingCounter = .{},
    monotype_procedure_body_type_graph_ns: TimingCounter = .{},
    monotype_procedure_body_call_dispatch_ns: TimingCounter = .{},
    monotype_procedure_body_draft_ir_ns: TimingCounter = .{},
    monotype_procedure_body_reachability_ns: TimingCounter = .{},
    monotype_procedure_body_source_mapping_ns: TimingCounter = .{},
    monotype_procedure_body_local_proc_context_ns: TimingCounter = .{},
    monotype_procedure_body_finalization_ns: TimingCounter = .{},
    monotype_procedure_completion_ns: TimingCounter = .{},
    monotype_procedure_parallel_wait_ns: TimingCounter = .{},
    monotype_layout_requests_ns: TimingCounter = .{},
    monotype_static_data_requests_ns: TimingCounter = .{},
    monotype_finalization_ns: TimingCounter = .{},
    monotype_parallel_worker_work_ns: TimingCounter = .{},
    monotype_parallel_coordinator_post_batch_work_ns: TimingCounter = .{},
    monotype_parallel_root_tasks_submitted: TimingCounter = .{},
    monotype_parallel_root_tasks_committed: TimingCounter = .{},
    monotype_parallel_specialization_tasks_submitted: TimingCounter = .{},
    monotype_parallel_specialization_tasks_committed: TimingCounter = .{},
    monotype_parallel_specialization_tasks_discarded_ready: TimingCounter = .{},
    monotype_parallel_task_waves: TimingCounter = .{},
    monotype_parallel_peak_worker_lanes_available: TimingCounter = .{},
    monotype_parallel_peak_worker_lanes_used: TimingCounter = .{},
    monotype_parallel_within_lowering_lane_reuse_tasks: TimingCounter = .{},
    monotype_parallel_peak_specialization_jobs_pending: TimingCounter = .{},
    monotype_parallel_peak_specialization_shards_retained: TimingCounter = .{},
    lift_ns: TimingCounter = .{},
    spec_constr_ns: TimingCounter = .{},
    lambda_solve_ns: TimingCounter = .{},
    inline_plan_ns: TimingCounter = .{},
    lir_gen_ns: TimingCounter = .{},
    boxy_lowering_ns: TimingCounter = .{},
    boxy_unit_codegen_ns: TimingCounter = .{},
    boxy_unit_cache_ns: TimingCounter = .{},
    boxy_unit_restore_ns: TimingCounter = .{},
    lir_passes_ns: TimingCounter = .{},
    arc_ns: TimingCounter = .{},
    /// Detailed Boxy lowering steps and work counts (`BoxyTiming`).
    boxy_steps_ns: [BoxyTiming.step_count]TimingCounter = @splat(.{}),
    boxy_workers_by_kind: [BoxyTiming.worker_kind_count]TimingCounter = @splat(.{}),
    boxy_tables_filled: TimingCounter = .{},
    /// Detailed module unit steps, summed over units (`UnitStep`).
    unit_steps_ns: [unit_step_count]TimingCounter = @splat(.{}),
    units_mutex: std.Io.Mutex = .init,
    /// The slowest module units, and the Builtin module's unit.
    units: UnitRecords = .{},
    /// Detailed LIR pass steps outside the procedure-local phases.
    pass_steps_ns: [pass_step_count]TimingCounter = @splat(.{}),
    /// Detailed procedure-local phase measures, by `ProcPassMeasure` and
    /// phase.
    proc_passes: [proc_pass_measure_count][ProcPasses.phase_count]TimingCounter = @splat(@splat(.{})),
    /// Detailed ARC insertion steps (`ArcTiming.Step`).
    arc_steps_ns: [ArcTiming.step_count]TimingCounter = @splat(.{}),
    /// Detailed steps of the specializing stages (`LssStep`).
    lss_steps_ns: [lss_step_count]TimingCounter = @splat(.{}),
    /// Detailed native code generation steps and counts of module units.
    codegen_steps_ns: [codegen_step_count]TimingCounter = @splat(.{}),
    codegen_counts: [codegen_count_count]TimingCounter = @splat(.{}),
    /// Code bytes and statements emitted, by LIR statement kind.
    stmt_bytes: [stmt_kind_count]TimingCounter = @splat(.{}),
    stmt_counts: [stmt_kind_count]TimingCounter = @splat(.{}),

    pub fn init(std_io: std.Io) Timing {
        return .{ .std_io = std_io };
    }

    /// Enable fine-grained timing: per-node Monotype body timing and every
    /// detailed step and work count a stage records. This is opt-in because
    /// timestamping interleaved work has measurable overhead.
    pub fn enableDetail(self: *Timing) void {
        self.detailed = true;
    }

    /// `timing` when it records detailed steps.
    pub fn detailOf(timing: ?*Timing) ?*Timing {
        const active = timing orelse return null;
        return if (active.detailed) active else null;
    }

    /// A clock reading for a detailed step, or zero when `timing` records
    /// no detail.
    pub fn startDetail(timing: ?*Timing) i64 {
        const active = detailOf(timing) orelse return 0;
        return active.start();
    }

    /// The nanoseconds since `started_ns`, which `startDetail` read.
    pub fn elapsedSince(self: *const Timing, started_ns: i64) u64 {
        return @intCast(@max(0, timingNowNs(self.std_io) - started_ns));
    }

    /// Add the time since `started_ns` to unit step `step` when `timing`
    /// records detail.
    pub fn finishUnitStep(timing: ?*Timing, started_ns: i64, step: UnitStep) void {
        const active = detailOf(timing) orelse return;
        active.unit_steps_ns[@backingInt(step)].add(active.elapsedSince(started_ns));
    }

    /// Add the time since `started_ns` to codegen step `step` when `timing`
    /// records detail.
    pub fn finishCodegenStep(timing: ?*Timing, started_ns: i64, step: CodegenStep) void {
        const active = detailOf(timing) orelse return;
        active.codegen_steps_ns[@backingInt(step)].add(active.elapsedSince(started_ns));
    }

    /// Fold one lowering's procedure-local phase measures.
    pub fn addProcPasses(self: *Timing, passes: *const ProcPasses.Timing) void {
        const columns = [proc_pass_measure_count]*const [ProcPasses.phase_count]u64{
            &passes.wall_ns,     &passes.prepare_ns,        &passes.rewrite_ns, &passes.worker_ns,
            &passes.capacity_ns, &passes.segment_worker_ns, &passes.commit_ns,  &passes.visited,
            &passes.changed,
        };
        for (&self.proc_passes, columns) |*row, values| {
            for (row, values) |*counter, value| counter.add(value);
        }
    }

    /// Add `amount` to codegen count `count` when `timing` records detail.
    pub fn addCodegenCount(timing: ?*Timing, count: CodegenCount, amount: u64) void {
        const active = detailOf(timing) orelse return;
        active.codegen_counts[@backingInt(count)].add(amount);
    }

    /// Fold one ARC insertion's detailed steps.
    pub fn addArc(self: *Timing, arc: *const ArcTiming) void {
        addCounters(ArcTiming.step_count, &self.arc_steps_ns, arc.steps_ns);
    }

    /// Fold one Boxy lowering's detailed steps and counts.
    pub fn addBoxy(self: *Timing, boxy: *const BoxyTiming) void {
        for (&self.boxy_steps_ns, boxy.steps_ns) |*counter, value| counter.add(value);
        for (&self.boxy_workers_by_kind, boxy.workers_by_kind) |*counter, value| counter.add(value);
        self.boxy_tables_filled.add(boxy.tables_filled);
    }

    /// Keep `record` if it is among the slowest units or is the Builtin
    /// module's unit.
    pub fn addUnitRecord(self: *Timing, record: UnitRecord) void {
        self.units_mutex.lockUncancelable(self.std_io);
        defer self.units_mutex.unlock(self.std_io);
        self.units.add(record);
    }

    fn unitsSnapshot(self: *const Timing) UnitRecords {
        const mutable = @constCast(self);
        mutable.units_mutex.lockUncancelable(self.std_io);
        defer mutable.units_mutex.unlock(self.std_io);
        return self.units;
    }

    pub fn snapshot(self: *const Timing) TimingSnapshot {
        const diagnostics = self.monotypeDiagnosticsSnapshot();
        return .{
            .monotype_ns = self.monotype_ns.load(),
            .monotype_setup_ns = self.monotype_setup_ns.load(),
            .monotype_procedure_specialization_ns = self.monotype_procedure_specialization_ns.load(),
            .monotype_procedure_root_wrapper_ns = self.monotype_procedure_root_wrapper_ns.load(),
            .monotype_procedure_lookup_reservation_ns = self.monotype_procedure_lookup_reservation_ns.load(),
            .monotype_procedure_dispatch_evidence_ns = self.monotype_procedure_dispatch_evidence_ns.load(),
            .monotype_procedure_body_graph_setup_ns = self.monotype_procedure_body_graph_setup_ns.load(),
            .monotype_procedure_body_lowering_ns = self.monotype_procedure_body_lowering_ns.load(),
            .monotype_procedure_body_type_graph_ns = self.monotype_procedure_body_type_graph_ns.load(),
            .monotype_procedure_body_call_dispatch_ns = self.monotype_procedure_body_call_dispatch_ns.load(),
            .monotype_procedure_body_draft_ir_ns = self.monotype_procedure_body_draft_ir_ns.load(),
            .monotype_procedure_body_reachability_ns = self.monotype_procedure_body_reachability_ns.load(),
            .monotype_procedure_body_source_mapping_ns = self.monotype_procedure_body_source_mapping_ns.load(),
            .monotype_procedure_body_local_proc_context_ns = self.monotype_procedure_body_local_proc_context_ns.load(),
            .monotype_procedure_body_finalization_ns = self.monotype_procedure_body_finalization_ns.load(),
            .monotype_procedure_completion_ns = self.monotype_procedure_completion_ns.load(),
            .monotype_procedure_parallel_wait_ns = self.monotype_procedure_parallel_wait_ns.load(),
            .monotype_layout_requests_ns = self.monotype_layout_requests_ns.load(),
            .monotype_static_data_requests_ns = self.monotype_static_data_requests_ns.load(),
            .monotype_finalization_ns = self.monotype_finalization_ns.load(),
            .monotype_parallel = .{
                .worker_work_ns = self.monotype_parallel_worker_work_ns.load(),
                .coordinator_post_batch_work_ns = self.monotype_parallel_coordinator_post_batch_work_ns.load(),
                .root_tasks_submitted = self.monotype_parallel_root_tasks_submitted.load(),
                .root_tasks_committed = self.monotype_parallel_root_tasks_committed.load(),
                .specialization_tasks_submitted = self.monotype_parallel_specialization_tasks_submitted.load(),
                .specialization_tasks_committed = self.monotype_parallel_specialization_tasks_committed.load(),
                .specialization_tasks_discarded_ready = self.monotype_parallel_specialization_tasks_discarded_ready.load(),
                .task_waves = self.monotype_parallel_task_waves.load(),
                .peak_worker_lanes_available = self.monotype_parallel_peak_worker_lanes_available.load(),
                .peak_worker_lanes_used = self.monotype_parallel_peak_worker_lanes_used.load(),
                .within_lowering_lane_reuse_tasks = self.monotype_parallel_within_lowering_lane_reuse_tasks.load(),
                .peak_specialization_jobs_pending = self.monotype_parallel_peak_specialization_jobs_pending.load(),
                .peak_specialization_shards_retained = self.monotype_parallel_peak_specialization_shards_retained.load(),
            },
            .lift_ns = self.lift_ns.load(),
            .spec_constr_ns = self.spec_constr_ns.load(),
            .lambda_solve_ns = self.lambda_solve_ns.load(),
            .inline_plan_ns = self.inline_plan_ns.load(),
            .lir_gen_ns = self.lir_gen_ns.load(),
            .boxy_lowering_ns = self.boxy_lowering_ns.load(),
            .boxy_unit_codegen_ns = self.boxy_unit_codegen_ns.load(),
            .boxy_unit_cache_ns = self.boxy_unit_cache_ns.load(),
            .boxy_unit_restore_ns = self.boxy_unit_restore_ns.load(),
            .lir_passes_ns = self.lir_passes_ns.load(),
            .arc_ns = self.arc_ns.load(),
            .monotype_diagnostics = diagnostics,
            .solved_lir_parallel = self.solvedLirParallelSnapshot(),
            .spec_constr_parallel = self.specConstrParallelSnapshot(),
            .lir_pass_parallel = self.lirPassParallelSnapshot(),
            .arc_parallel = self.arcParallelSnapshot(),
            .demand = self.demandSnapshot(),
            .boxy_steps_ns = loadCounters(BoxyTiming.step_count, &self.boxy_steps_ns),
            .boxy_workers_by_kind = loadCounters(BoxyTiming.worker_kind_count, &self.boxy_workers_by_kind),
            .boxy_tables_filled = self.boxy_tables_filled.load(),
            .unit_steps_ns = loadCounters(unit_step_count, &self.unit_steps_ns),
            .units = self.unitsSnapshot(),
            .pass_steps_ns = loadCounters(pass_step_count, &self.pass_steps_ns),
            .arc_steps_ns = loadCounters(ArcTiming.step_count, &self.arc_steps_ns),
            .lss_steps_ns = loadCounters(lss_step_count, &self.lss_steps_ns),
            .codegen_steps_ns = loadCounters(codegen_step_count, &self.codegen_steps_ns),
            .codegen_counts = loadCounters(codegen_count_count, &self.codegen_counts),
            .stmt_bytes = loadCounters(stmt_kind_count, &self.stmt_bytes),
            .stmt_counts = loadCounters(stmt_kind_count, &self.stmt_counts),
            .proc_passes = proc_passes: {
                var values: [proc_pass_measure_count][ProcPasses.phase_count]u64 = undefined;
                for (&self.proc_passes, &values) |*row, *out| out.* = loadCounters(ProcPasses.phase_count, row);
                break :proc_passes values;
            },
        };
    }

    fn demandSnapshot(self: *const Timing) DemandMetrics {
        const mutable = @constCast(self);
        mutable.demand_mutex.lockUncancelable(self.std_io);
        defer mutable.demand_mutex.unlock(self.std_io);
        return self.demand;
    }

    pub fn addDemand(self: *Timing, metrics: DemandMetrics) void {
        self.demand_mutex.lockUncancelable(self.std_io);
        defer self.demand_mutex.unlock(self.std_io);
        self.demand.add(metrics);
    }

    pub fn addSnapshot(self: *Timing, snapshot_value: TimingSnapshot) void {
        self.monotype_ns.add(snapshot_value.monotype_ns);
        self.monotype_setup_ns.add(snapshot_value.monotype_setup_ns);
        self.monotype_procedure_specialization_ns.add(snapshot_value.monotype_procedure_specialization_ns);
        self.monotype_procedure_root_wrapper_ns.add(snapshot_value.monotype_procedure_root_wrapper_ns);
        self.monotype_procedure_lookup_reservation_ns.add(snapshot_value.monotype_procedure_lookup_reservation_ns);
        self.monotype_procedure_dispatch_evidence_ns.add(snapshot_value.monotype_procedure_dispatch_evidence_ns);
        self.monotype_procedure_body_graph_setup_ns.add(snapshot_value.monotype_procedure_body_graph_setup_ns);
        self.monotype_procedure_body_lowering_ns.add(snapshot_value.monotype_procedure_body_lowering_ns);
        self.monotype_procedure_body_type_graph_ns.add(snapshot_value.monotype_procedure_body_type_graph_ns);
        self.monotype_procedure_body_call_dispatch_ns.add(snapshot_value.monotype_procedure_body_call_dispatch_ns);
        self.monotype_procedure_body_draft_ir_ns.add(snapshot_value.monotype_procedure_body_draft_ir_ns);
        self.monotype_procedure_body_reachability_ns.add(snapshot_value.monotype_procedure_body_reachability_ns);
        self.monotype_procedure_body_source_mapping_ns.add(snapshot_value.monotype_procedure_body_source_mapping_ns);
        self.monotype_procedure_body_local_proc_context_ns.add(snapshot_value.monotype_procedure_body_local_proc_context_ns);
        self.monotype_procedure_body_finalization_ns.add(snapshot_value.monotype_procedure_body_finalization_ns);
        self.monotype_procedure_completion_ns.add(snapshot_value.monotype_procedure_completion_ns);
        self.monotype_procedure_parallel_wait_ns.add(snapshot_value.monotype_procedure_parallel_wait_ns);
        self.monotype_layout_requests_ns.add(snapshot_value.monotype_layout_requests_ns);
        self.monotype_static_data_requests_ns.add(snapshot_value.monotype_static_data_requests_ns);
        self.monotype_finalization_ns.add(snapshot_value.monotype_finalization_ns);
        self.addMonotypeParallel(snapshot_value.monotype_parallel);
        self.addSolvedLirParallel(snapshot_value.solved_lir_parallel);
        self.addSpecConstrParallel(snapshot_value.spec_constr_parallel);
        self.addLirPassParallel(snapshot_value.lir_pass_parallel);
        self.addArcParallel(snapshot_value.arc_parallel);
        self.addDemand(snapshot_value.demand);
        self.lift_ns.add(snapshot_value.lift_ns);
        self.spec_constr_ns.add(snapshot_value.spec_constr_ns);
        self.lambda_solve_ns.add(snapshot_value.lambda_solve_ns);
        self.inline_plan_ns.add(snapshot_value.inline_plan_ns);
        self.lir_gen_ns.add(snapshot_value.lir_gen_ns);
        self.boxy_lowering_ns.add(snapshot_value.boxy_lowering_ns);
        self.boxy_unit_codegen_ns.add(snapshot_value.boxy_unit_codegen_ns);
        self.boxy_unit_cache_ns.add(snapshot_value.boxy_unit_cache_ns);
        self.boxy_unit_restore_ns.add(snapshot_value.boxy_unit_restore_ns);
        self.lir_passes_ns.add(snapshot_value.lir_passes_ns);
        self.arc_ns.add(snapshot_value.arc_ns);
        self.addMonotypeDiagnostics(snapshot_value.monotype_diagnostics);
        addCounters(BoxyTiming.step_count, &self.boxy_steps_ns, snapshot_value.boxy_steps_ns);
        addCounters(BoxyTiming.worker_kind_count, &self.boxy_workers_by_kind, snapshot_value.boxy_workers_by_kind);
        self.boxy_tables_filled.add(snapshot_value.boxy_tables_filled);
        addCounters(unit_step_count, &self.unit_steps_ns, snapshot_value.unit_steps_ns);
        addCounters(pass_step_count, &self.pass_steps_ns, snapshot_value.pass_steps_ns);
        addCounters(ArcTiming.step_count, &self.arc_steps_ns, snapshot_value.arc_steps_ns);
        addCounters(lss_step_count, &self.lss_steps_ns, snapshot_value.lss_steps_ns);
        addCounters(codegen_step_count, &self.codegen_steps_ns, snapshot_value.codegen_steps_ns);
        addCounters(codegen_count_count, &self.codegen_counts, snapshot_value.codegen_counts);
        addCounters(stmt_kind_count, &self.stmt_bytes, snapshot_value.stmt_bytes);
        addCounters(stmt_kind_count, &self.stmt_counts, snapshot_value.stmt_counts);
        for (&self.proc_passes, snapshot_value.proc_passes) |*row, values| addCounters(ProcPasses.phase_count, row, values);
        for (snapshot_value.units.slowest[0..snapshot_value.units.len]) |record| self.addUnitRecord(record);
        if (snapshot_value.units.builtin) |record| self.addUnitRecord(record);
    }

    fn start(self: *const Timing) i64 {
        return timingNowNs(self.std_io);
    }

    fn finish(self: *Timing, started_ns: i64, phase: TimingPhase) void {
        const finished_ns = timingNowNs(self.std_io);
        const elapsed_ns: u64 = @intCast(@max(0, finished_ns - started_ns));
        switch (phase) {
            .monotype => self.monotype_ns.add(elapsed_ns),
            .lift => self.lift_ns.add(elapsed_ns),
            .spec_constr => self.spec_constr_ns.add(elapsed_ns),
            .lambda_solve => self.lambda_solve_ns.add(elapsed_ns),
            .inline_plan => self.inline_plan_ns.add(elapsed_ns),
            .lir_gen => self.lir_gen_ns.add(elapsed_ns),
            .boxy_lowering => self.boxy_lowering_ns.add(elapsed_ns),
            .boxy_unit_codegen => self.boxy_unit_codegen_ns.add(elapsed_ns),
            .boxy_unit_cache => self.boxy_unit_cache_ns.add(elapsed_ns),
            .boxy_unit_restore => self.boxy_unit_restore_ns.add(elapsed_ns),
            .lir_passes => self.lir_passes_ns.add(elapsed_ns),
            .arc => self.arc_ns.add(elapsed_ns),
        }
    }

    fn addMonotypeSnapshot(self: *Timing, snapshot_value: postcheck.Monotype.Lower.TimingSnapshot) void {
        self.monotype_setup_ns.add(snapshot_value.setup_ns);
        self.monotype_procedure_specialization_ns.add(snapshot_value.procedure_specialization_ns);
        self.monotype_procedure_root_wrapper_ns.add(snapshot_value.procedure_root_wrapper_ns);
        self.monotype_procedure_lookup_reservation_ns.add(snapshot_value.procedure_lookup_reservation_ns);
        self.monotype_procedure_dispatch_evidence_ns.add(snapshot_value.procedure_dispatch_evidence_ns);
        self.monotype_procedure_body_graph_setup_ns.add(snapshot_value.procedure_body_graph_setup_ns);
        self.monotype_procedure_body_lowering_ns.add(snapshot_value.procedure_body_lowering_ns);
        self.monotype_procedure_body_type_graph_ns.add(snapshot_value.procedure_body_type_graph_ns);
        self.monotype_procedure_body_call_dispatch_ns.add(snapshot_value.procedure_body_call_dispatch_ns);
        self.monotype_procedure_body_draft_ir_ns.add(snapshot_value.procedure_body_draft_ir_ns);
        self.monotype_procedure_body_reachability_ns.add(snapshot_value.procedure_body_reachability_ns);
        self.monotype_procedure_body_source_mapping_ns.add(snapshot_value.procedure_body_source_mapping_ns);
        self.monotype_procedure_body_local_proc_context_ns.add(snapshot_value.procedure_body_local_proc_context_ns);
        self.monotype_procedure_body_finalization_ns.add(snapshot_value.procedure_body_finalization_ns);
        self.monotype_procedure_completion_ns.add(snapshot_value.procedure_completion_ns);
        self.monotype_procedure_parallel_wait_ns.add(snapshot_value.procedure_parallel_wait_ns);
        self.monotype_layout_requests_ns.add(snapshot_value.layout_requests_ns);
        self.monotype_static_data_requests_ns.add(snapshot_value.static_data_requests_ns);
        self.monotype_finalization_ns.add(snapshot_value.finalization_ns);
        self.addMonotypeParallel(snapshot_value.parallel);
    }

    fn addMonotypeParallel(self: *Timing, parallel: postcheck.Monotype.Lower.ParallelMetricsSnapshot) void {
        self.monotype_parallel_worker_work_ns.add(parallel.worker_work_ns);
        self.monotype_parallel_coordinator_post_batch_work_ns.add(parallel.coordinator_post_batch_work_ns);
        self.monotype_parallel_root_tasks_submitted.add(parallel.root_tasks_submitted);
        self.monotype_parallel_root_tasks_committed.add(parallel.root_tasks_committed);
        self.monotype_parallel_specialization_tasks_submitted.add(parallel.specialization_tasks_submitted);
        self.monotype_parallel_specialization_tasks_committed.add(parallel.specialization_tasks_committed);
        self.monotype_parallel_specialization_tasks_discarded_ready.add(parallel.specialization_tasks_discarded_ready);
        self.monotype_parallel_task_waves.add(parallel.task_waves);
        self.monotype_parallel_peak_worker_lanes_available.max(parallel.peak_worker_lanes_available);
        self.monotype_parallel_peak_worker_lanes_used.max(parallel.peak_worker_lanes_used);
        self.monotype_parallel_within_lowering_lane_reuse_tasks.add(parallel.within_lowering_lane_reuse_tasks);
        self.monotype_parallel_peak_specialization_jobs_pending.max(parallel.peak_specialization_jobs_pending);
        self.monotype_parallel_peak_specialization_shards_retained.max(parallel.peak_specialization_shards_retained);
    }

    fn addSolvedLirParallel(self: *Timing, parallel: SolvedLirParallelMetrics) void {
        self.solved_lir_parallel_mutex.lockUncancelable(self.std_io);
        defer self.solved_lir_parallel_mutex.unlock(self.std_io);
        // All Solved-LIR metrics count completed work, not peaks or durations.
        inline for (@typeInfo(SolvedLirParallelMetrics).@"struct".field_names) |field_name| {
            @field(self.solved_lir_parallel, field_name) +|= @field(parallel, field_name);
        }
    }

    fn solvedLirParallelSnapshot(self: *const Timing) SolvedLirParallelMetrics {
        const mutable = @constCast(self);
        mutable.solved_lir_parallel_mutex.lockUncancelable(self.std_io);
        defer mutable.solved_lir_parallel_mutex.unlock(self.std_io);
        return self.solved_lir_parallel;
    }

    fn addSpecConstrParallel(self: *Timing, parallel: SpecConstrParallelMetrics) void {
        self.spec_constr_parallel_mutex.lockUncancelable(self.std_io);
        defer self.spec_constr_parallel_mutex.unlock(self.std_io);
        self.spec_constr_parallel.add(parallel);
    }

    fn specConstrParallelSnapshot(self: *const Timing) SpecConstrParallelMetrics {
        const mutable = @constCast(self);
        mutable.spec_constr_parallel_mutex.lockUncancelable(self.std_io);
        defer mutable.spec_constr_parallel_mutex.unlock(self.std_io);
        return self.spec_constr_parallel;
    }

    fn addLirPassParallel(self: *Timing, parallel: LirPassParallelMetrics) void {
        self.lir_pass_parallel_mutex.lockUncancelable(self.std_io);
        defer self.lir_pass_parallel_mutex.unlock(self.std_io);
        self.lir_pass_parallel.add(parallel);
    }

    fn lirPassParallelSnapshot(self: *const Timing) LirPassParallelMetrics {
        const mutable = @constCast(self);
        mutable.lir_pass_parallel_mutex.lockUncancelable(self.std_io);
        defer mutable.lir_pass_parallel_mutex.unlock(self.std_io);
        return self.lir_pass_parallel;
    }

    fn addArcParallel(self: *Timing, parallel: ArcParallelMetrics) void {
        self.arc_parallel_mutex.lockUncancelable(self.std_io);
        defer self.arc_parallel_mutex.unlock(self.std_io);
        self.arc_parallel.add(parallel);
    }

    fn arcParallelSnapshot(self: *const Timing) ArcParallelMetrics {
        const mutable = @constCast(self);
        mutable.arc_parallel_mutex.lockUncancelable(self.std_io);
        defer mutable.arc_parallel_mutex.unlock(self.std_io);
        return self.arc_parallel;
    }

    fn addMonotypeDiagnostics(self: *Timing, diagnostics: postcheck.Monotype.Lower.Diagnostics) void {
        self.monotype_diagnostics_mutex.lockUncancelable(self.std_io);
        defer self.monotype_diagnostics_mutex.unlock(self.std_io);
        self.monotype_diagnostics.add(diagnostics);
    }

    fn monotypeDiagnosticsSnapshot(self: *const Timing) postcheck.Monotype.Lower.Diagnostics {
        const mutable = @constCast(self);
        mutable.monotype_diagnostics_mutex.lockUncancelable(self.std_io);
        defer mutable.monotype_diagnostics_mutex.unlock(self.std_io);
        return self.monotype_diagnostics;
    }
};

const TimingCounter = base.ConcurrentU64;

fn loadCounters(comptime n: usize, counters: *const [n]TimingCounter) [n]u64 {
    var values: [n]u64 = undefined;
    for (counters, &values) |*counter, *value| value.* = counter.load();
    return values;
}

fn addCounters(comptime n: usize, counters: *[n]TimingCounter, values: [n]u64) void {
    for (counters, values) |*counter, value| counter.add(value);
}

/// Detailed timing of one Boxy lowering.
pub const BoxyTiming = postcheck.Boxy.Lower.Timing;

/// Detailed timing of the procedure-local LIR phases of one lowering.
pub const ProcPassTiming = ProcPasses.Timing;

/// Detailed timing of one ARC insertion.
pub const ArcTiming = Arc.Timing;

/// A step of a module unit's native code generation that detailed timing
/// itemizes, summed over units.
pub const CodegenStep = enum {
    backend_setup,
    /// Indexing the unit's data and procedures before the first run.
    procedure_setup,
    /// Elapsed time of the ordered runs that compile and append procedures.
    procedure_runs,
    /// Worker code generator setup, summed over lanes.
    procedure_worker_setup,
    /// Stack planning and instruction emission, summed over lanes.
    procedure_emit,
    /// Fragment extraction, summed over lanes.
    procedure_extract,
    /// Worker capacity over the runs that no procedure used.
    procedure_idle,
    /// Appending fragments to the unit's code, in order.
    procedure_commit,
    /// Resolving the unit's symbolic references.
    procedure_resolve,
    entrypoints,
    /// Finishing the unit's code before lifting it into pieces.
    finish_image,
    /// The data catalog pieces are extracted against.
    catalog,
    piece_extraction,
    content_naming,
    /// Host-visible data, helper aliases, and source files of the pieces.
    piece_data,
    /// Composing the pieces into an object for the unit image.
    composition,
    dwarf,
    /// Encoding a relocatable object; a unit image is built from its
    /// composition's object contents with no object encoded.
    object_encoding,
    /// Building the unit image from its composition's object contents.
    unit_image,
    /// Encoding the pieces of a unit whose entry holds them.
    pieces_encoding,
};

/// The number of `CodegenStep` members.
pub const codegen_step_count = @typeInfo(CodegenStep).@"enum".field_names.len;

/// A step of the specializing (`.lss`) stages that detailed timing
/// itemizes.
pub const LssStep = enum {
    /// Lambda-set solving's analysis solve, which finds row-joined types.
    lambda_analysis_solve,
    lambda_solver_setup,
    /// The real lambda-set solve and its finishing passes.
    lambda_solve,
};

/// The number of `LssStep` members.
pub const lss_step_count = @typeInfo(LssStep).@"enum".field_names.len;

/// A byte or item count of module units' native code generation.
pub const CodegenCount = enum {
    procedures_emitted,
    helpers_emitted,
    code_bytes_emitted,
    object_bytes,
    image_bytes,
    pieces_bytes,
    cache_entry_bytes,
};

/// The number of `CodegenCount` members.
pub const codegen_count_count = @typeInfo(CodegenCount).@"enum".field_names.len;

/// The number of LIR statement kinds.
pub const stmt_kind_count = @typeInfo(std.meta.Tag(LIR.CFStmt)).@"enum".field_names.len;

/// A whole-program step of the LIR passes, or of the work after ARC, that
/// detailed timing itemizes.
pub const PassStep = enum {
    /// Resolving `.boxy` erased calls' ownership sources.
    erased_owner,
    loop_interchange,
    loop_vectorize,
    return_slot,
    str_append,
    tag_reachability,
    /// Dropping procedures and data nothing references, before ARC.
    reachable_procs_before_arc,
    /// Pre-ARC scoped GVN, beta-reduction, switch folding, and dead-code cleanup.
    scoped_gvn,
    /// Sinking `PureTotal` chains into single switch arms before ARC.
    sink_pure,
    /// Solving which function parameters never outlive their call, and
    /// building the callables passed only to them in their frames.
    frame_callables,
    tail_drive,
    /// Dropping procedures and data nothing references, after ARC.
    reachable_procs_after_arc,
    immortal_locals,
    comptime_value_guards,
    /// Post-ARC scoped-arena lowering, callee specialization, and RC elision.
    arena_lower,
    /// LIR dumps and censuses, which developer diagnostics enable.
    lir_diagnostics,
};

/// The number of `PassStep` members.
pub const pass_step_count = @typeInfo(PassStep).@"enum".field_names.len;

/// A per-phase measure of the procedure-local LIR phases
/// (`ProcPasses.Timing`).
pub const ProcPassMeasure = enum { wall, prepare, rewrite, worker, capacity, segment_worker, commit, visited, changed };

/// The number of `ProcPassMeasure` members.
pub const proc_pass_measure_count = @typeInfo(ProcPassMeasure).@"enum".field_names.len;

/// A detailed LIR pass step in progress; records nothing when `timing`
/// records no detail.
pub const PassStepScope = struct {
    timing: ?*Timing,
    started_ns: i64,
    step: PassStep,

    /// Start `step`, reading the clock only when `timing` records detail.
    pub fn begin(timing: ?*Timing, step: PassStep) PassStepScope {
        const active = Timing.detailOf(timing) orelse return .{ .timing = null, .started_ns = 0, .step = step };
        return .{ .timing = active, .started_ns = active.start(), .step = step };
    }

    /// Record the step's duration. Idempotent.
    pub fn end(self: *PassStepScope) void {
        const active = self.timing orelse return;
        active.pass_steps_ns[@backingInt(self.step)].add(active.elapsedSince(self.started_ns));
        self.timing = null;
    }
};

/// A step of one module unit that detailed timing itemizes (design.md
/// "Caching Under `.boxy`").
pub const UnitStep = enum {
    /// Digesting the unit's inputs and computing its object cache key.
    key,
    /// Reading and decoding the unit's object from the object cache.
    restore,
    /// Boxy lowering of the unit.
    lower,
    /// LIR passes over the unit.
    lir_passes,
    /// ARC insertion into the unit.
    arc,
    /// Building the unit's static data exports.
    static_data,
    /// Native or wasm code generation of the unit's procedures.
    codegen,
    /// Building the unit image from its code pieces.
    image,
    /// The unit's export records and their digest.
    export_records,
    /// Encoding the unit's pieces and cache entry.
    encode,
    /// Writing the encoded entry to the object cache.
    cache_write,
    /// Between the unit's offer and the last of its imports' objects
    /// becoming known.
    import_wait,
    /// Between the unit's imports being known and a worker starting it.
    queue_wait,
};

/// The number of `UnitStep` members.
pub const unit_step_count = @typeInfo(UnitStep).@"enum".field_names.len;

/// One module unit's detailed step durations.
pub const UnitRecord = struct {
    name_bytes: [48]u8 = undefined,
    name_len: u8 = 0,
    restored: bool = false,
    steps_ns: [unit_step_count]u64 = @splat(0),

    /// A record of the unit of `module_name`, with no steps yet.
    pub fn init(module_name: []const u8, restored: bool) UnitRecord {
        var record: UnitRecord = .{ .restored = restored };
        record.name_len = @intCast(@min(module_name.len, record.name_bytes.len));
        @memcpy(record.name_bytes[0..record.name_len], module_name[0..record.name_len]);
        return record;
    }

    /// The unit's module name.
    pub fn name(self: *const UnitRecord) []const u8 {
        return self.name_bytes[0..self.name_len];
    }

    /// The unit's own work, excluding the time it waited for its imports.
    pub fn workNs(self: *const UnitRecord) u64 {
        var total: u64 = 0;
        for (self.steps_ns, 0..) |value, index| {
            if (index == @backingInt(UnitStep.import_wait) or index == @backingInt(UnitStep.queue_wait)) continue;
            total +|= value;
        }
        return total;
    }
};

/// The slowest module units by their own work, slowest first, and the
/// Builtin module's unit, which every compilation has.
pub const UnitRecords = struct {
    /// How many of the slowest units are kept.
    pub const capacity = 10;

    slowest: [capacity]UnitRecord = undefined,
    len: u8 = 0,
    builtin: ?UnitRecord = null,

    /// Keep `record` among the slowest, or fold it into the Builtin record.
    pub fn add(self: *UnitRecords, record: UnitRecord) void {
        if (std.mem.eql(u8, record.name(), "Builtin")) {
            if (self.builtin) |*kept| {
                for (&kept.steps_ns, record.steps_ns) |*total, value| total.* +|= value;
            } else self.builtin = record;
            return;
        }
        const work = record.workNs();
        var position: usize = self.len;
        while (position > 0 and self.slowest[position - 1].workNs() < work) position -= 1;
        if (position >= capacity) return;
        const kept = @min(@as(usize, self.len), capacity - 1);
        var index = kept;
        while (index > position) : (index -= 1) self.slowest[index] = self.slowest[index - 1];
        self.slowest[position] = record;
        self.len = @intCast(kept + 1);
    }

    /// Whether every recorded unit's steps are zero.
    pub fn isEmpty(self: *const UnitRecords) bool {
        return self.len == 0 and self.builtin == null;
    }
};

/// Immutable checked-to-LIR timings for progress reporting.
pub const TimingSnapshot = struct {
    monotype_ns: u64 = 0,
    monotype_setup_ns: u64 = 0,
    monotype_procedure_specialization_ns: u64 = 0,
    monotype_procedure_root_wrapper_ns: u64 = 0,
    monotype_procedure_lookup_reservation_ns: u64 = 0,
    monotype_procedure_dispatch_evidence_ns: u64 = 0,
    monotype_procedure_body_graph_setup_ns: u64 = 0,
    monotype_procedure_body_lowering_ns: u64 = 0,
    monotype_procedure_body_type_graph_ns: u64 = 0,
    monotype_procedure_body_call_dispatch_ns: u64 = 0,
    monotype_procedure_body_draft_ir_ns: u64 = 0,
    monotype_procedure_body_reachability_ns: u64 = 0,
    monotype_procedure_body_source_mapping_ns: u64 = 0,
    monotype_procedure_body_local_proc_context_ns: u64 = 0,
    monotype_procedure_body_finalization_ns: u64 = 0,
    monotype_procedure_completion_ns: u64 = 0,
    monotype_procedure_parallel_wait_ns: u64 = 0,
    monotype_layout_requests_ns: u64 = 0,
    monotype_static_data_requests_ns: u64 = 0,
    monotype_finalization_ns: u64 = 0,
    monotype_parallel: postcheck.Monotype.Lower.ParallelMetricsSnapshot = .{},
    solved_lir_parallel: SolvedLirParallelMetrics = .{},
    spec_constr_parallel: SpecConstrParallelMetrics = .{},
    lir_pass_parallel: LirPassParallelMetrics = .{},
    arc_parallel: ArcParallelMetrics = .{},
    lift_ns: u64 = 0,
    spec_constr_ns: u64 = 0,
    lambda_solve_ns: u64 = 0,
    inline_plan_ns: u64 = 0,
    lir_gen_ns: u64 = 0,
    boxy_lowering_ns: u64 = 0,
    boxy_unit_codegen_ns: u64 = 0,
    boxy_unit_cache_ns: u64 = 0,
    boxy_unit_restore_ns: u64 = 0,
    lir_passes_ns: u64 = 0,
    arc_ns: u64 = 0,
    monotype_diagnostics: postcheck.Monotype.Lower.Diagnostics = .{},
    demand: DemandMetrics = .{},
    boxy_steps_ns: [BoxyTiming.step_count]u64 = @splat(0),
    boxy_workers_by_kind: [BoxyTiming.worker_kind_count]u64 = @splat(0),
    boxy_tables_filled: u64 = 0,
    unit_steps_ns: [unit_step_count]u64 = @splat(0),
    units: UnitRecords = .{},
    pass_steps_ns: [pass_step_count]u64 = @splat(0),
    proc_passes: [proc_pass_measure_count][ProcPasses.phase_count]u64 = @splat(@splat(0)),
    arc_steps_ns: [ArcTiming.step_count]u64 = @splat(0),
    lss_steps_ns: [lss_step_count]u64 = @splat(0),
    codegen_steps_ns: [codegen_step_count]u64 = @splat(0),
    codegen_counts: [codegen_count_count]u64 = @splat(0),
    stmt_bytes: [stmt_kind_count]u64 = @splat(0),
    stmt_counts: [stmt_kind_count]u64 = @splat(0),

    /// The recorded `measure` of procedure-local phase `phase`.
    pub fn procPass(self: *const TimingSnapshot, measure: ProcPassMeasure, phase: LirPassPhase) u64 {
        return self.proc_passes[@backingInt(measure)][@backingInt(phase)];
    }
};

/// A post-check stage `--timings` itemizes on its own line.
pub const TimingPhase = enum {
    monotype,
    lift,
    spec_constr,
    lambda_solve,
    inline_plan,
    lir_gen,
    boxy_lowering,
    /// Native code generation of a module unit's object (`compile.boxy_unit`).
    boxy_unit_codegen,
    /// Encoding and filing a module unit's object in the object cache.
    boxy_unit_cache,
    /// Reading a module unit's object from the object cache, decoding its
    /// pieces when the caller wants them.
    boxy_unit_restore,
    lir_passes,
    arc,
};

/// One post-check stage in progress: records the stage for crash reports and,
/// when timing is enabled, its duration. `end` is idempotent so a stage can end
/// explicitly and still be covered by a `defer` on error paths.
pub const PipelineStageScope = struct {
    timing: ?*Timing = null,
    started_ns: i64 = 0,
    phase: TimingPhase,
    ice: ?base.ice_context.Guard,

    pub fn begin(timing: ?*Timing, phase: TimingPhase) PipelineStageScope {
        const ice = base.ice_context.enter(.{ .phase = .post_check, .stage = @tagName(phase) });
        const active = timing orelse return .{ .phase = phase, .ice = ice };
        return .{
            .timing = active,
            .started_ns = active.start(),
            .phase = phase,
            .ice = ice,
        };
    }

    pub fn end(self: *PipelineStageScope) void {
        if (self.ice) |ice| {
            ice.leave();
            self.ice = null;
        }
        const timing = self.timing orelse return;
        timing.finish(self.started_ns, self.phase);
        self.timing = null;
    }
};

fn timingNowNs(std_io: std.Io) i64 {
    return @intCast(@max(0, std.Io.Timestamp.now(std_io, .awake).nanoseconds));
}

test "pipeline timing aggregates Solved-LIR counters with saturation and fresh reset" {
    var timing = Timing.init(std.testing.io);
    var first: SolvedLirParallelMetrics = .{};
    inline for (@typeInfo(SolvedLirParallelMetrics).@"struct".field_names, 0..) |field_name, i| {
        @field(first, field_name) = i + 1;
    }
    timing.addSolvedLirParallel(first);
    var aggregate = Timing.init(std.testing.io);
    aggregate.addSnapshot(timing.snapshot());
    aggregate.addSnapshot(timing.snapshot());
    const doubled = aggregate.snapshot();
    inline for (@typeInfo(SolvedLirParallelMetrics).@"struct".field_names, 0..) |field_name, i| {
        try std.testing.expectEqual(@as(u64, 2 * (i + 1)), @field(doubled.solved_lir_parallel, field_name));
        @field(first, field_name) = std.math.maxInt(u64);
    }
    aggregate.addSolvedLirParallel(first);
    const saturated = aggregate.snapshot();
    inline for (@typeInfo(SolvedLirParallelMetrics).@"struct".field_names) |field_name| {
        try std.testing.expectEqual(std.math.maxInt(u64), @field(saturated.solved_lir_parallel, field_name));
    }
    try std.testing.expectEqual(@as(u64, 0), saturated.lir_gen_ns);
    aggregate = Timing.init(std.testing.io);
    try std.testing.expectEqualDeep(SolvedLirParallelMetrics{}, aggregate.snapshot().solved_lir_parallel);
}

test "pipeline timing preserves explicit Solved-LIR metrics output" {
    var timing = Timing.init(std.testing.io);
    var local: SolvedLirParallelMetrics = .{};
    var explicit: SolvedLirParallelMetrics = .{ .tasks_submitted = 99 };
    try std.testing.expect(solvedLirMetricsOutput(.{}, &local) == null);
    try std.testing.expect(solvedLirMetricsOutput(.{ .timing = &timing }, &local).? == &local);
    try std.testing.expect(solvedLirMetricsOutput(.{ .solved_lir_parallel_metrics_out = &explicit }, &local).? == &explicit);
    const output = solvedLirMetricsOutput(.{
        .timing = &timing,
        .solved_lir_parallel_metrics_out = &explicit,
    }, &local).?;
    try std.testing.expect(output == &explicit);
    try std.testing.expectEqual(@as(u64, 99), explicit.tasks_submitted);
    // Simulate the lowerer's per-run reset and completed output.
    output.* = .{ .tasks_submitted = 3, .tasks_committed = 3 };
    timing.addSolvedLirParallel(output.*);
    try std.testing.expectEqualDeep(explicit, timing.snapshot().solved_lir_parallel);
    try std.testing.expectEqual(@as(u64, 3), explicit.tasks_submitted);
    try std.testing.expectEqualDeep(SolvedLirParallelMetrics{}, local);
}

test "pipeline timing aggregates SpecConstr totals and preserves peaks" {
    var timing = Timing.init(std.testing.io);
    var first: SpecConstrParallelMetrics = .{
        .tasks_submitted = 3,
        .tasks_committed = 3,
        .patterns_recorded = 5,
        .patterns_admitted = 2,
        .bodies_committed = 4,
        .expressions_committed = 30,
        .peak_retained_shards = 2,
        .committed_by_phase = .{ 1, 2 },
        .changed_by_phase = .{ 1, 1 },
    };
    timing.addSpecConstrParallel(first);
    var aggregate = Timing.init(std.testing.io);
    aggregate.addSnapshot(timing.snapshot());
    aggregate.addSnapshot(timing.snapshot());
    const doubled = aggregate.snapshot().spec_constr_parallel;
    inline for (@typeInfo(SpecConstrParallelMetrics).@"struct".field_names) |field_name| {
        if (comptime std.mem.eql(u8, field_name, "peak_retained_shards")) {
            try std.testing.expectEqual(@field(first, field_name), @field(doubled, field_name));
        } else if (@FieldType(SpecConstrParallelMetrics, field_name) == u64) {
            try std.testing.expectEqual(2 * @field(first, field_name), @field(doubled, field_name));
        } else {
            for (@field(first, field_name), @field(doubled, field_name)) |value, total| {
                try std.testing.expectEqual(2 * value, total);
            }
        }
        if (@FieldType(SpecConstrParallelMetrics, field_name) == u64) {
            @field(first, field_name) = std.math.maxInt(u64);
        } else {
            @memset(&@field(first, field_name), std.math.maxInt(u64));
        }
    }
    aggregate.addSpecConstrParallel(first);
    aggregate.addSpecConstrParallel(first);
    try std.testing.expectEqualDeep(first, aggregate.snapshot().spec_constr_parallel);
    try std.testing.expectEqual(@as(u64, 0), aggregate.snapshot().spec_constr_ns);
    aggregate = Timing.init(std.testing.io);
    try std.testing.expectEqualDeep(SpecConstrParallelMetrics{}, aggregate.snapshot().spec_constr_parallel);
}

test "pipeline timing preserves explicit SpecConstr metrics output" {
    var timing = Timing.init(std.testing.io);
    var local: SpecConstrParallelMetrics = .{};
    var explicit: SpecConstrParallelMetrics = .{ .tasks_submitted = 99 };
    try std.testing.expect(specConstrMetricsOutput(.{}, &local) == null);
    try std.testing.expect(specConstrMetricsOutput(.{ .timing = &timing }, &local).? == &local);
    try std.testing.expect(specConstrMetricsOutput(.{ .spec_constr_parallel_metrics_out = &explicit }, &local).? == &explicit);
    const output = specConstrMetricsOutput(.{
        .timing = &timing,
        .spec_constr_parallel_metrics_out = &explicit,
    }, &local).?;
    try std.testing.expect(output == &explicit);
    try std.testing.expectEqual(@as(u64, 99), explicit.tasks_submitted);
    // The pass owns resetting its output; aggregation only observes it.
    output.* = .{ .tasks_submitted = 3, .tasks_committed = 3 };
    timing.addSpecConstrParallel(output.*);
    try std.testing.expectEqualDeep(explicit, timing.snapshot().spec_constr_parallel);
    try std.testing.expectEqualDeep(SpecConstrParallelMetrics{}, local);
}

test "pipeline timing aggregates ARC counters with saturation and fresh reset" {
    var timing = Timing.init(std.testing.io);
    var first: ArcParallelMetrics = .{};
    inline for (@typeInfo(ArcParallelMetrics).@"struct".field_names, 0..) |field_name, i| {
        if (@FieldType(ArcParallelMetrics, field_name) == u64) @field(first, field_name) = i + 1;
    }
    inline for (@typeInfo(Arc.UniquenessMetrics).@"struct".field_names, 0..) |field_name, i| @field(first.uniqueness, field_name) = i + 1;
    timing.addArcParallel(first);
    var aggregate = Timing.init(std.testing.io);
    aggregate.addSnapshot(timing.snapshot());
    aggregate.addSnapshot(timing.snapshot());
    const doubled = aggregate.snapshot();
    inline for (@typeInfo(ArcParallelMetrics).@"struct".field_names, 0..) |field_name, i| {
        if (@FieldType(ArcParallelMetrics, field_name) == u64) {
            try std.testing.expectEqual(@as(u64, 2 * (i + 1)), @field(doubled.arc_parallel, field_name));
            @field(first, field_name) = std.math.maxInt(u64);
        }
    }
    inline for (@typeInfo(Arc.UniquenessMetrics).@"struct".field_names, 0..) |field_name, i| {
        try std.testing.expectEqual(@as(u64, 2 * (i + 1)), @field(doubled.arc_parallel.uniqueness, field_name));
        @field(first.uniqueness, field_name) = std.math.maxInt(u64);
    }
    aggregate.addArcParallel(first);
    const saturated = aggregate.snapshot();
    inline for (@typeInfo(ArcParallelMetrics).@"struct".field_names) |field_name| {
        if (@FieldType(ArcParallelMetrics, field_name) == u64) try std.testing.expectEqual(std.math.maxInt(u64), @field(saturated.arc_parallel, field_name));
    }
    inline for (@typeInfo(Arc.UniquenessMetrics).@"struct".field_names) |field_name| try std.testing.expectEqual(std.math.maxInt(u64), @field(saturated.arc_parallel.uniqueness, field_name));
    try std.testing.expectEqual(@as(u64, 0), saturated.arc_ns);
    aggregate = Timing.init(std.testing.io);
    try std.testing.expectEqualDeep(ArcParallelMetrics{}, aggregate.snapshot().arc_parallel);
}

test "pipeline timing preserves explicit ARC metrics output" {
    var timing = Timing.init(std.testing.io);
    var local: ArcParallelMetrics = .{};
    var explicit: ArcParallelMetrics = .{ .source_tasks_submitted = 99 };
    try std.testing.expect(arcMetricsOutput(.{}, &local) == null);
    try std.testing.expect(arcMetricsOutput(.{ .timing = &timing }, &local).? == &local);
    try std.testing.expect(arcMetricsOutput(.{ .arc_parallel_metrics_out = &explicit }, &local).? == &explicit);
    const output = arcMetricsOutput(.{
        .timing = &timing,
        .arc_parallel_metrics_out = &explicit,
    }, &local).?;
    try std.testing.expect(output == &explicit);
    try std.testing.expectEqual(@as(u64, 99), explicit.source_tasks_submitted);
    // Simulate insertion's sole per-run reset and completed output.
    output.* = .{ .source_tasks_submitted = 3, .source_tasks_committed = 3, .waves = 1, .variants_reserved = 2 };
    timing.addArcParallel(output.*);
    try std.testing.expectEqualDeep(explicit, timing.snapshot().arc_parallel);
    try std.testing.expectEqual(@as(u64, 3), explicit.source_tasks_submitted);
    try std.testing.expectEqualDeep(ArcParallelMetrics{}, local);
}

test "pipeline timing aggregates LIR pass totals and preserves peaks" {
    var timing = Timing.init(std.testing.io);
    const counters: LirPassParallelMetrics = .{
        .tasks_submitted = 15,
        .tasks_committed = 15,
        .prepared_statement_rows = 100,
        .appended_statements = 30,
        .peak_retained_shards = 7,
        .committed_by_phase = @splat(3),
        .changed_by_phase = @splat(1),
    };
    timing.addLirPassParallel(counters);
    timing.addSnapshot(.{ .lir_pass_parallel = counters });
    const result = timing.snapshot().lir_pass_parallel;
    try std.testing.expectEqual(@as(u64, 30), result.tasks_committed);
    try std.testing.expectEqual(@as(u64, 7), result.peak_retained_shards);
    try std.testing.expectEqual(@as(u64, 200), result.prepared_statement_rows);
    try std.testing.expectEqual(@as(u64, 60), result.appended_statements);
    try std.testing.expectEqualDeep(@as(@TypeOf(result.committed_by_phase), @splat(6)), result.committed_by_phase);
    try std.testing.expectEqualDeep(@as(@TypeOf(result.changed_by_phase), @splat(2)), result.changed_by_phase);
    timing.addLirPassParallel(.{ .tasks_committed = std.math.maxInt(u64), .changed_by_phase = @splat(std.math.maxInt(u64)) });
    const saturated = timing.snapshot().lir_pass_parallel;
    try std.testing.expectEqual(std.math.maxInt(u64), saturated.tasks_committed);
    for (saturated.changed_by_phase) |count| try std.testing.expectEqual(std.math.maxInt(u64), count);
}

test "pipeline timing aggregates Monotype diagnostics" {
    var timing = Timing.init(std.testing.io);
    var first: postcheck.Monotype.Lower.Diagnostics = .{};
    first.specialization.template_requests = 3;
    first.graph.nodes_created = 5;
    first.body.call_expressions = 7;
    timing.addMonotypeDiagnostics(first);

    var second: postcheck.Monotype.Lower.Diagnostics = .{};
    second.specialization.template_requests = 11;
    second.graph.nodes_created = 13;
    second.body.call_expressions = 17;
    timing.addMonotypeDiagnostics(second);

    const diagnostics = timing.snapshot().monotype_diagnostics;
    try std.testing.expectEqual(@as(u64, 14), diagnostics.specialization.template_requests);
    try std.testing.expectEqual(@as(u64, 18), diagnostics.graph.nodes_created);
    try std.testing.expectEqual(@as(u64, 24), diagnostics.body.call_expressions);
}

test "pipeline timing keeps aggregate Monotype worker work separate from wall time" {
    var timing = Timing.init(std.testing.io);
    timing.monotype_ns.add(97);
    timing.addMonotypeParallel(.{
        .worker_work_ns = 11,
        .coordinator_post_batch_work_ns = 12,
        .root_tasks_submitted = 13,
        .root_tasks_committed = 14,
        .specialization_tasks_submitted = 16,
        .specialization_tasks_committed = 17,
        .specialization_tasks_discarded_ready = 19,
        .task_waves = 20,
        .peak_worker_lanes_available = 4,
        .peak_worker_lanes_used = 3,
        .within_lowering_lane_reuse_tasks = 21,
        .peak_specialization_jobs_pending = 22,
        .peak_specialization_shards_retained = 23,
    });
    timing.addMonotypeParallel(.{
        .worker_work_ns = 31,
        .coordinator_post_batch_work_ns = 32,
        .root_tasks_submitted = 33,
        .root_tasks_committed = 34,
        .specialization_tasks_submitted = 36,
        .specialization_tasks_committed = 37,
        .specialization_tasks_discarded_ready = 39,
        .task_waves = 40,
        .peak_worker_lanes_available = 8,
        .peak_worker_lanes_used = 5,
        .within_lowering_lane_reuse_tasks = 41,
        .peak_specialization_jobs_pending = 42,
        .peak_specialization_shards_retained = 43,
    });

    const snapshot_value = timing.snapshot();
    const parallel = snapshot_value.monotype_parallel;
    try std.testing.expectEqual(@as(u64, 97), snapshot_value.monotype_ns);
    try std.testing.expectEqual(@as(u64, 42), parallel.worker_work_ns);
    try std.testing.expectEqual(@as(u64, 44), parallel.coordinator_post_batch_work_ns);
    try std.testing.expectEqual(@as(u64, 46), parallel.root_tasks_submitted);
    try std.testing.expectEqual(@as(u64, 48), parallel.root_tasks_committed);
    try std.testing.expectEqual(@as(u64, 52), parallel.specialization_tasks_submitted);
    try std.testing.expectEqual(@as(u64, 54), parallel.specialization_tasks_committed);
    try std.testing.expectEqual(@as(u64, 58), parallel.specialization_tasks_discarded_ready);
    try std.testing.expectEqual(@as(u64, 60), parallel.task_waves);
    try std.testing.expectEqual(@as(u64, 8), parallel.peak_worker_lanes_available);
    try std.testing.expectEqual(@as(u64, 5), parallel.peak_worker_lanes_used);
    try std.testing.expectEqual(@as(u64, 62), parallel.within_lowering_lane_reuse_tasks);
    try std.testing.expectEqual(@as(u64, 42), parallel.peak_specialization_jobs_pending);
    try std.testing.expectEqual(@as(u64, 43), parallel.peak_specialization_shards_retained);
}

/// Whether the root checked module is complete or inside checking finalization.
pub const CheckedModuleState = enum {
    complete,
    checking_finalization,
};

pub const RuntimeRecordFieldSchema = postcheck.SolvedLirLower.RuntimeRecordFieldSchema;
pub const RuntimeRecordSchema = postcheck.SolvedLirLower.RuntimeRecordSchema;
pub const RuntimeTagSchema = postcheck.SolvedLirLower.RuntimeTagSchema;
pub const RuntimeTagUnionSchema = postcheck.SolvedLirLower.RuntimeTagUnionSchema;
pub const InlineMode = postcheck.SolvedInline.Mode;
pub const SpecConstrCloneInlining = postcheck.MonotypeLifted.SpecConstr.CloneInlining;
pub const InlineExpectMode = postcheck.SolvedLirLower.InlineExpectMode;

/// One consumer's explicit share of a shared producer program: the producer
/// root positions it is responsible for, and whether it materializes the
/// producer's layout, static-data and runtime-schema requests.
pub const ConsumerRoots = postcheck.SolvedLirLower.RootManifest;

/// One evaluated root a consumer asks to have materialized into its program.
pub const CompletedValueRequest = postcheck.SolvedLirLower.CompletedValueRequest;

/// Command-level test-plan metadata keyed by producer root position.
pub const RootTestPlanMetadata = postcheck.Common.RootTestPlanMetadata;

/// Live destinations that belong to a lowering invocation rather than to the
/// producer it continues. Preparation captures semantics; these carry results
/// and workers back to whoever asked for this continuation.
pub const Observers = struct {
    work_metrics: ?*WorkMetrics = null,
    timing: ?*Timing = null,
    post_check_executor: ?base.post_check_task_executor.Executor = null,
    solved_lir_parallel_metrics_out: ?*SolvedLirParallelMetrics = null,
    lir_pass_parallel_metrics_out: ?*LirPassParallelMetrics = null,
    arc_parallel_metrics_out: ?*ArcParallelMetrics = null,
    lifted_expr_count_out: ?*usize = null,

    pub fn fromTarget(target: TargetConfig) Observers {
        var observers = Observers{};
        inline for (@typeInfo(Observers).@"struct".field_names) |field_name| {
            @field(observers, field_name) = @field(target, field_name);
        }
        return observers;
    }

    fn applyTo(self: *const Observers, target: *TargetConfig) void {
        inline for (@typeInfo(Observers).@"struct".field_names) |field_name| {
            @field(target, field_name) = @field(self, field_name);
        }
    }
};

/// The settings a program's Solved stage is prepared under: the inlining
/// and SpecConstr decisions made before any consumer lowers LIR. Consumers
/// share one Solved program only when they share these.
pub const SolvedPolicy = struct {
    inline_mode: InlineMode,
    spec_constr_clone_inlining: SpecConstrCloneInlining,

    pub fn fromTarget(target: TargetConfig) SolvedPolicy {
        var policy: SolvedPolicy = undefined;
        inline for (@typeInfo(SolvedPolicy).@"struct".field_names) |field_name| {
            @field(policy, field_name) = @field(target, field_name);
        }
        return policy;
    }

    pub fn applyTo(self: SolvedPolicy, target: *TargetConfig) void {
        inline for (@typeInfo(SolvedPolicy).@"struct".field_names) |field_name| {
            @field(target, field_name) = @field(self, field_name);
        }
    }
};

/// The settings one consumer's LIR generation, procedure passes and ARC run
/// under. A consumer continuing a shared Solved program brings its own.
pub const LirPolicy = struct {
    specialize_arc_modes: bool,
    prove_uniqueness: bool,
    immortal_string_literals: bool,
    consume_dead_boxes: bool,
    zero_dict_seed: bool,
    list_in_place_map: bool,
    host_boundary_digests: bool,
    site_code_keys: bool,
    owned_proc_signatures: bool,
    promote_loop_appends: base.TestSwitch(true),
    fuse_tag_cases: bool,
    reuse_boxes: bool,
    thread_confined_rc: bool,
    layout_request_const_plans: bool,
    tag_reachability: bool,
    scoped_gvn: bool,
    sink_pure: bool,
    reads_branch_expectations: bool,
    prove_ranges: bool,
    enable_loop_interchange: bool,
    enable_loop_vectorize: bool,
    enable_scoped_arenas: bool,

    pub fn fromTarget(target: TargetConfig) LirPolicy {
        var policy: LirPolicy = undefined;
        inline for (@typeInfo(LirPolicy).@"struct".field_names) |field_name| {
            @field(policy, field_name) = @field(target, field_name);
        }
        return policy;
    }

    fn applyTo(self: LirPolicy, target: *TargetConfig) void {
        inline for (@typeInfo(LirPolicy).@"struct".field_names) |field_name| {
            @field(target, field_name) = @field(self, field_name);
        }
    }
};

/// One consumer continuation of a prepared solved program. Everything not
/// named here is the producer's captured decision and cannot be changed by a
/// consumer: preparation already lowered specializations under it.
pub const Consumer = struct {
    roots: ConsumerRoots,
    /// Target pointer width this continuation commits layouts for.
    target_usize: base.target.TargetUsize,
    /// Bytes this consumer's erased callable values reserve at the start of
    /// their captures (`LirProgram.Result.erased_capture_prefix`).
    erased_capture_prefix: u32 = 0,
    /// Whether this consumer runs or omits inline expects.
    inline_expects: InlineExpectMode,
    /// Completed compile-time scalar roots this consumer reads as literals.
    completed_scalar_values: ?*const CompletedScalarValues = null,
    /// The erased callables held by the completed values this consumer reads.
    completed_erased_members: ?*const CompletedErasedMembers = null,
    /// Completed values produced by an earlier consumer, materialized in this
    /// consumer's representation after LIR generation and before reachability.
    /// The materializer receives the un-compacted target program so callable
    /// identities can resolve against its complete representation tables.
    frozen_materializer: ?FrozenMaterializer = null,
    observers: Observers = .{},
    /// This consumer's own LIR-stage settings, when they differ from the
    /// ones the shared program was prepared under.
    lir_policy: ?LirPolicy = null,
};

/// Materializes completed values into a program's frozen static data. Guard
/// insertion reads each value's outcome from that image, so only reads of a
/// failed value are guarded.
pub const FrozenMaterializer = struct {
    context: *anyopaque,
    materialize: *const fn (Allocator, *anyopaque, *LirProgram.Result) Allocator.Error!LirProgram.FrozenStaticData,
};

/// Runtime record and tag-union schemas needed by dev tooling.
pub const RuntimeValueSchemaStore = struct {
    allocator: Allocator,
    records: std.ArrayList(RuntimeRecordSchema),
    tag_unions: std.ArrayList(RuntimeTagUnionSchema),

    pub fn init(allocator: Allocator) RuntimeValueSchemaStore {
        return .{
            .allocator = allocator,
            .records = .empty,
            .tag_unions = .empty,
        };
    }

    pub fn deinit(self: *RuntimeValueSchemaStore) void {
        for (self.records.items) |schema| {
            for (schema.fields) |field| self.allocator.free(field.name);
            self.allocator.free(schema.fields);
            self.allocator.free(schema.type_name);
        }
        for (self.tag_unions.items) |schema| {
            for (schema.tags) |tag| self.allocator.free(tag.name);
            self.allocator.free(schema.tags);
            self.allocator.free(schema.type_name);
        }
        self.tag_unions.deinit(self.allocator);
        self.records.deinit(self.allocator);
        self.* = RuntimeValueSchemaStore.init(self.allocator);
    }

    pub fn record(self: *const RuntimeValueSchemaStore, type_name: []const u8) RuntimeRecordSchema {
        for (self.records.items) |schema| {
            if (std.mem.eql(u8, schema.type_name, type_name)) return schema;
        }
        base.invariant("runtime schema invariant violated: missing record schema for {s}", .{type_name});
    }

    pub fn tagUnion(self: *const RuntimeValueSchemaStore, type_name: []const u8) RuntimeTagUnionSchema {
        for (self.tag_unions.items) |schema| {
            if (std.mem.eql(u8, schema.type_name, type_name)) return schema;
        }
        base.invariant("runtime schema invariant violated: missing tag union schema for {s}", .{type_name});
    }
};

/// Select the runtime roots by the producer-recorded positions in the shared
/// request list. One program serves both consumers when their target width and
/// expect mode agree, so this is how the runtime consumer takes its roots out
/// of the program the compile-time roots were evaluated in.
pub fn retainRuntimeRoots(lowered: *LoweredProgram, root_indices: []const u32) Allocator.Error!void {
    const allocator = lowered.lir_result.store.allocator;
    const result = &lowered.lir_result;
    var procs = try std.ArrayList(core.LIR.LirProcSpecId).initCapacity(allocator, root_indices.len);
    errdefer procs.deinit(allocator);
    var metadata = try std.ArrayList(@import("lir_core").RootMetadata.RootMetadata).initCapacity(allocator, root_indices.len);
    errdefer metadata.deinit(allocator);
    for (root_indices) |index| {
        if (index >= result.root_procs.items.len or index >= result.root_metadata.items.len) checkedPipelineInvariant("runtime root position exceeds shared root plan");
        procs.appendAssumeCapacity(result.root_procs.items[index]);
        metadata.appendAssumeCapacity(result.root_metadata.items[index]);
    }
    result.root_procs.deinit(allocator);
    result.root_metadata.deinit(allocator);
    result.root_procs = procs;
    result.root_metadata = metadata;
    procs = .empty;
    metadata = .empty;
    result.const_roots.clearRetainingCapacity();
    result.literal_roots.clearRetainingCapacity();
    try completeComptimeValueSlots(lowered);
}

/// Adopt completed values whose frozen graph already participated in this
/// consumer's reachability pass. This is the separate-target continuation;
/// rerunning compaction here would repeat work after ARC and cannot discover
/// any new procedure edge.
pub fn adoptReachableCompletedComptimeValues(lowered: *LoweredProgram) Allocator.Error!void {
    if (lowered.lir_result.const_roots.items.len != 0 or lowered.lir_result.literal_roots.items.len != 0) checkedPipelineInvariant("runtime consumer lowered a compile-time root");
    if (lowered.frozen_static_data == null) checkedPipelineInvariant("runtime consumer has no completed compile-time values to adopt");
    const result = &lowered.lir_result;
    result.comptime_value_guards.clearRetainingCapacity();
    for (result.static_data_values.items) |*value| value.first_comptime_guard = .none;
    for (lowered.frozen_static_data.?.exports) |item| {
        if (item.value_id) |id| result.static_data_values.items[@backingInt(id)].initializer = .none;
    }
    for (result.static_data_values.items) |*value| value.compile_time_root = null;
}

/// The completed frozen bytes are now each compile-time value's definition, so
/// the slot keeps no initializer and no compile-time root identity, and the
/// program's procedures are compacted against the frozen graph's own
/// references. Completion has already rewritten successful failure guards;
/// remaining guard CFG belongs to failed roots and remains ordinary runtime LIR.
fn completeComptimeValueSlots(lowered: *LoweredProgram) Allocator.Error!void {
    const result = &lowered.lir_result;
    result.comptime_value_guards.clearRetainingCapacity();
    for (result.static_data_values.items) |*value| value.first_comptime_guard = .none;
    if (lowered.frozen_static_data) |*frozen| {
        for (frozen.exports) |item| {
            if (item.value_id) |id| result.static_data_values.items[@backingInt(id)].initializer = .none;
        }
        for (result.static_data_values.items) |*value| value.compile_time_root = null;
        try ReachableProcs.runWithFrozen(result, frozen);
    } else {
        try ReachableProcs.run(result);
    }
    lowered.main_proc = if (result.root_procs.items.len == 0) null else result.root_procs.items[0];
}

/// Fully lowered LIR program plus root and runtime schema metadata.
pub const LoweredProgram = struct {
    lir_result: LirProgram.Result,
    main_proc: ?LIR.LirProcSpecId,
    target_usize: base.target.TargetUsize,
    runtime_value_schemas: RuntimeValueSchemaStore,
    frozen_static_data: ?LirProgram.FrozenStaticData = null,
    /// See `TargetConfig.boxy_stored_functions`.
    boxy_functions: ?*postcheck.Boxy.StoredFn.Retained = null,

    pub fn deinit(self: *LoweredProgram) void {
        if (self.boxy_functions) |retained| retained.deinit();
        if (self.frozen_static_data) |*data| data.deinit();
        self.runtime_value_schemas.deinit();
        self.lir_result.deinit();
    }

    /// Release this program's procedure bodies, keeping its completed values,
    /// their representation metadata, and its procedure inventory. A
    /// compile-time program whose values have been read is only that metadata
    /// from then on; see `LirStore.releaseCode`.
    pub fn releaseCode(self: *LoweredProgram) void {
        self.lir_result.store.releaseCode();
    }

    /// Host compilation selects only provided roots before lowering. Their
    /// emitted order is the common symbol/procedure/dispatch-ordinal mapping.
    pub fn platformEntrypoints(
        self: *const LoweredProgram,
        allocator: Allocator,
    ) Allocator.Error![]LirImage.PlatformEntrypoint {
        const root_procs = self.lir_result.root_procs.items;
        const root_metadata = self.lir_result.root_metadata.items;
        std.debug.assert(root_procs.len == root_metadata.len);

        const entrypoints = try allocator.alloc(LirImage.PlatformEntrypoint, root_procs.len);
        for (root_procs, root_metadata, entrypoints, 0..) |root_proc, metadata, *entrypoint, ordinal| {
            std.debug.assert(metadata.kind == .provided_export);
            std.debug.assert(metadata.abi == .platform and metadata.exposure == .exported);
            entrypoint.* = .{ .ordinal = @intCast(ordinal), .root_proc = root_proc };
        }
        return entrypoints;
    }

    /// Own the symbol strings: run images outlive their checked modules.
    pub fn platformEntrypointNames(
        self: *const LoweredProgram,
        allocator: Allocator,
        root_module: *const checked.Module,
    ) Allocator.Error![]const []const u8 {
        const root_metadata = self.lir_result.root_metadata.items;
        const names = try allocator.alloc([]const u8, root_metadata.len);
        var initialized: usize = 0;
        errdefer {
            for (names[0..initialized]) |name| allocator.free(name);
            allocator.free(names);
        }

        for (root_metadata, names) |metadata, *name| {
            std.debug.assert(metadata.kind == .provided_export);
            std.debug.assert(metadata.abi == .platform and metadata.exposure == .exported);
            const root = root_module.lookupRootRequestByOrder(metadata.order) orelse
                checkedPipelineInvariant("platform entrypoint root metadata has no checked root request");
            const symbol = root_module.providedEntrypointName(root) orelse
                checkedPipelineInvariant("platform entrypoint root metadata has no checked export declaration");
            name.* = try allocator.dupe(u8, symbol);
            initialized += 1;
        }
        return names;
    }
};

/// Owns the specialization result and its continuation configuration. Checked
/// module storage and pointer-valued TargetConfig outputs must outlive this value.
/// Target options are captured here: resuming cannot silently change the meaning
/// of specializations already lowered under those options.
pub const PreparedMonotype = struct {
    allocator: Allocator,
    program: postcheck.Monotype.Ast.Program,
    target: TargetConfig,
    root_count: usize,
    test_plan_metadata: []postcheck.Common.RootTestPlanMetadata,
    /// What a shared program demands of compile-time evaluation; null for a
    /// program that reads no compile-time root slots. The compile-time
    /// consumer takes it before the program continues to Solved.
    comptime_demand: ?ComptimeDemand = null,

    /// Take ownership of the program's compile-time demand.
    pub fn takeComptimeDemand(self: *PreparedMonotype) ComptimeDemand {
        const demand = self.comptime_demand orelse checkedPipelineInvariant("Monotype program recorded no compile-time demand");
        self.comptime_demand = null;
        return demand;
    }

    /// A shared program preserves both expect semantics explicitly. A program
    /// specialized for one mode cannot acquire the missing continuation later.
    pub fn forkForConsumer(self: *const PreparedMonotype, target_usize: base.target.TargetUsize, inline_expects: InlineExpectMode) Allocator.Error!PreparedMonotype {
        if (!self.target.comptime_value_reads and inline_expects != self.target.inline_expects) {
            checkedPipelineInvariant("changing expect mode requires shared Monotype lowering");
        }
        var program = try self.program.cloneFrozen(self.allocator);
        errdefer program.deinit();
        const metadata = try self.allocator.dupe(postcheck.Common.RootTestPlanMetadata, self.test_plan_metadata);
        var target = self.target;
        target.target_usize = target_usize;
        target.inline_expects = inline_expects;
        return .{
            .allocator = self.allocator,
            .program = program,
            .target = target,
            .root_count = self.root_count,
            .test_plan_metadata = metadata,
        };
    }

    pub fn deinit(self: *PreparedMonotype) void {
        self.program.deinit();
        self.allocator.free(self.test_plan_metadata);
        if (self.comptime_demand) |*demand| demand.deinit();
        self.* = undefined;
    }
};

/// See `postcheck.Monotype.Lower.ComptimeDemand`.
pub const ComptimeDemand = postcheck.Monotype.Lower.ComptimeDemand;
/// See `PreparedSolved.producerGraph`.
pub const ComptimeRootGraph = postcheck.ComptimeRootGraph;
/// See `postcheck.Common.ComptimeRootRead`.
pub const ComptimeRootRead = postcheck.Common.ComptimeRootRead;
/// A root of a prepared Monotype program.
pub const MonotypeRoot = postcheck.Monotype.Ast.Root;
/// Source identity of a literal demand, before the producer is released.
pub const MonotypeLiteralRoot = postcheck.Monotype.Ast.LiteralRoot;

/// Lower checked modules and explicit roots directly into an ARC-ready LIR program.
pub fn lowerCheckedModulesToLir(
    allocator: Allocator,
    modules: CheckedModuleSet,
    roots: RootRequestSet,
    target: TargetConfig,
) LowerResourceError!LoweredProgram {
    if (target.specialization_strategy == .lss) {
        return lowerPreparedMonotypeToLir(try prepareCheckedModulesMonotype(allocator, modules, roots, target));
    }
    // Lowered outside a program session, nothing evaluated its literals.
    var prepared = try prepareBoxyCheckedModules(allocator, modules, roots, target);
    defer prepared.deinit();
    return prepared.lower(target);
}

/// Lower the complete explicit root set once, retaining ownership at the
/// Monotype boundary. Boxy has no Monotype stage and uses the direct entrance.
pub fn prepareCheckedModulesMonotype(
    allocator: Allocator,
    modules: CheckedModuleSet,
    roots: RootRequestSet,
    target: TargetConfig,
) LowerResourceError!PreparedMonotype {
    if (target.specialization_strategy != .lss) checkedPipelineInvariant("Monotype preparation requires LSS");
    try modules.demandBodyIndexes();
    try verifyCheckedBoundary(modules, target);
    try requireHostedProceduresBound(modules, target);

    const layout_requests = try collectLayoutRequests(allocator, modules.root.module, roots.layout_requests, roots.include_provided_data_exports);
    defer allocator.free(layout_requests);
    const static_data_requests = try collectStaticDataRequests(
        allocator,
        modules.root.module,
        roots.static_data_requests,
        roots.include_provided_data_exports,
    );
    defer allocator.free(static_data_requests);

    const test_plan_metadata = try allocator.dupe(postcheck.Common.RootTestPlanMetadata, roots.test_plan_metadata);
    errdefer allocator.free(test_plan_metadata);
    var comptime_demand: ComptimeDemand = .{ .allocator = allocator };
    errdefer comptime_demand.deinit();
    var monotype_scope = PipelineStageScope.begin(target.timing, .monotype);
    defer monotype_scope.end();
    var monotype_timing: ?postcheck.Monotype.Lower.Timing = if (target.timing) |timing|
        postcheck.Monotype.Lower.Timing.init(timing.std_io)
    else
        null;
    var monotype_diagnostics: ?postcheck.Monotype.Lower.Diagnostics = if (target.timing) |timing|
        if (timing.detailed) .{} else null
    else
        null;
    if (monotype_timing) |*detail| {
        detail.body_work_timing_enabled = target.timing.?.detailed;
    }
    var demand_counters: postcheck.Monotype.Lower.DemandCounters = .{};
    const mono = monotype: {
        defer {
            monotype_scope.end();
            if (target.timing) |timing| {
                if (monotype_timing) |*detail| timing.addMonotypeSnapshot(detail.snapshot());
                if (monotype_diagnostics) |diagnostics| timing.addMonotypeDiagnostics(diagnostics);
                timing.addDemand(.{ .monotype = demand_counters });
            }
        }
        base.dev_diagnostics.countTestWork(.specialization, 1);
        if (target.work_metrics) |metrics| metrics.monotype_runs += 1;
        break :monotype try postcheck.Monotype.Lower.run(
            allocator,
            modules,
            rootRequests(roots, layout_requests, static_data_requests),
            .{
                .post_check_executor = target.post_check_executor,
                .comptime_value_reads = target.comptime_value_reads,
                .demand_driven_comptime_roots = target.demand_driven_comptime_roots,
                .validate_every_comptime_root = target.validate_every_comptime_root,
                .comptime_demand_out = if (target.comptime_value_reads) &comptime_demand else null,
                .literal_roots = target.literal_roots,
                .replay_interface_summaries = target.replay_interface_summaries,
                .target_usize = target.target_usize,
                .inline_expects = if (target.comptime_value_reads) .shared else switch (target.inline_expects) {
                    .run => .run,
                    .omit => .omit,
                },
                .timing = if (monotype_timing) |*timing| timing else null,
                .diagnostics = if (monotype_diagnostics) |*diagnostics| diagnostics else null,
                .demand_counters_out = &demand_counters,
            },
        );
    };
    if (SpecCensus.enabled()) try SpecCensus.runMonotype(allocator, modules, &mono);
    // A demand-driven program publishes only the compile-time roots it
    // demands; every other program publishes one root per request.
    const root_count = mono.rootsView().len;
    if (!target.demand_driven_comptime_roots and root_count != roots.requests.len) {
        checkedPipelineInvariant("Monotype lowering published a root count different from its requests");
    }
    if (target.demand_driven_comptime_roots) {
        // Only compile-time requests are removed, all from the prefix. Test
        // reporting retains its original source/result identity while its
        // execution position follows the producer's selected root prefix.
        const omitted: u32 = @intCast(roots.requests.len - root_count);
        for (test_plan_metadata) |*metadata| metadata.request_index -= omitted;
    }
    return .{
        .allocator = allocator,
        .program = mono,
        .target = target,
        .root_count = root_count,
        .test_plan_metadata = test_plan_metadata,
        .comptime_demand = if (target.comptime_value_reads) comptime_demand else null,
    };
}

/// Consumes the prepared program on success and failure. No specialization
/// lowering is repeated, and all continuation options come from preparation.
pub fn prepareMonotypeToSolved(prepared: PreparedMonotype) Allocator.Error!PreparedSolved {
    const allocator = prepared.allocator;
    const target = prepared.target;
    if (target.work_metrics) |metrics| metrics.solved_runs += 1;
    errdefer allocator.free(prepared.test_plan_metadata);
    // Only a compile-time consumer reads the demand, and it takes it first.
    if (prepared.comptime_demand) |demand| {
        var unread = demand;
        unread.deinit();
    }
    var mono = prepared.program;
    var mono_owned = true;
    errdefer if (mono_owned) mono.deinit();

    var lift_timing_scope = PipelineStageScope.begin(target.timing, .lift);
    defer lift_timing_scope.end();

    // Each post-check transform consumes its input even when it returns an
    // error. Transfer ownership before entering the transform so its cleanup
    // and this function's cleanup can never both deinitialize the same IR.
    const mono_input = mono;
    mono_owned = false;
    mono = undefined;
    var lifted = try postcheck.MonotypeLifted.Lift.run(allocator, mono_input);
    var lifted_owned = true;
    errdefer if (lifted_owned) lifted.deinit();
    lift_timing_scope.end();
    const lifted_export_number = try postcheck.MonotypeLifted.IrExport.exportLifted(allocator, &lifted, .after_lift, null);

    var local_spec_constr_metrics: SpecConstrParallelMetrics = .{};
    const spec_constr_metrics = specConstrMetricsOutput(target, &local_spec_constr_metrics);
    const spec_constr_options: postcheck.MonotypeLifted.SpecConstr.Options = .{
        .executor = target.post_check_executor,
        .metrics_out = spec_constr_metrics,
    };
    var procedure_usage = if (target.inline_mode != .none and target.inline_mode != .procedures) blk: {
        var spec_constr_timing_scope = PipelineStageScope.begin(target.timing, .spec_constr);
        defer spec_constr_timing_scope.end();
        const usage = if (postcheck.MonotypeLifted.ListFusion.hasCandidateCombinators(&lifted)) fuse_blk: {
            var pass1_metrics: SpecConstrParallelMetrics = .{};
            var pass1_options = spec_constr_options;
            pass1_options.hold_builtin_list_ops = true;
            pass1_options.metrics_out = if (spec_constr_metrics != null) &pass1_metrics else null;
            var pass1_usage = try postcheck.MonotypeLifted.SpecConstr.runAndCollectProcedureUsageWithOptions(allocator, &lifted, target.spec_constr_clone_inlining, pass1_options);
            pass1_usage.deinit();
            const fn_count_after_pass1: u32 = @intCast(lifted.fnCount());
            _ = try postcheck.MonotypeLifted.ListFusion.run(allocator, &lifted);
            var pass2_options = spec_constr_options;
            pass2_options.freeze_existing_workers_below = fn_count_after_pass1;
            const pass2_usage = try postcheck.MonotypeLifted.SpecConstr.runAndCollectProcedureUsageWithOptions(allocator, &lifted, target.spec_constr_clone_inlining, pass2_options);
            if (spec_constr_metrics) |metrics| metrics.add(pass1_metrics);
            break :fuse_blk pass2_usage;
        } else try postcheck.MonotypeLifted.SpecConstr.runAndCollectProcedureUsageWithOptions(allocator, &lifted, target.spec_constr_clone_inlining, spec_constr_options);
        spec_constr_timing_scope.end();
        break :blk usage;
    } else postcheck.MonotypeLifted.SpecConstr.OwnedProcedureUsage.empty(allocator);
    defer procedure_usage.deinit();
    if (target.timing) |timing| timing.addSpecConstrParallel(spec_constr_metrics.?.*);
    _ = try postcheck.MonotypeLifted.IrExport.exportLifted(allocator, &lifted, .after_spec_constr, lifted_export_number);

    const lifted_expr_count = lifted.exprCount();
    if (target.lifted_expr_count_out) |slot| slot.* = lifted_expr_count;
    if (SpecCensus.enabled()) SpecCensus.runLifted(&lifted);

    var lambda_solve_timing_scope = PipelineStageScope.begin(target.timing, .lambda_solve);
    defer lambda_solve_timing_scope.end();
    const lifted_input = lifted;
    lifted_owned = false;
    lifted = undefined;
    var solve_detail: ?postcheck.LambdaSolved.Solve.Timing = if (Timing.detailOf(target.timing)) |timing| .{ .std_io = timing.std_io } else null;
    var solved = try postcheck.LambdaSolved.Solve.runTimed(allocator, lifted_input, if (solve_detail) |*detail| detail else null);
    if (solve_detail) |detail| {
        const timing = target.timing.?;
        timing.lss_steps_ns[@backingInt(LssStep.lambda_analysis_solve)].add(detail.analysis_ns);
        timing.lss_steps_ns[@backingInt(LssStep.lambda_solver_setup)].add(detail.setup_ns);
        timing.lss_steps_ns[@backingInt(LssStep.lambda_solve)].add(detail.solve_ns);
    }
    errdefer solved.deinit();
    lambda_solve_timing_scope.end();

    var inline_plan_timing_scope = PipelineStageScope.begin(target.timing, .inline_plan);
    defer inline_plan_timing_scope.end();
    // Inline decisions are made per function at each instance of its group.
    const spec_usage = try postcheck.LambdaSolved.Instances.procedureUsage(allocator, &solved, procedure_usage.items);
    defer allocator.free(spec_usage);
    const inline_plan = try postcheck.SolvedInline.analyze(allocator, target.inline_mode, spec_usage, &solved);
    inline_plan_timing_scope.end();

    return .{
        .allocator = allocator,
        .program = solved,
        .inline_plan = inline_plan,
        .target = target,
        .root_count = prepared.root_count,
        .test_plan_metadata = prepared.test_plan_metadata,
        .lifted_expr_count = lifted_expr_count,
    };
}

/// Owns one solved producer identity domain and its consumer continuation data.
pub const PreparedSolved = struct {
    allocator: Allocator,
    program: postcheck.LambdaSolved.Ast.Program,
    inline_plan: postcheck.SolvedInline.OwnedPlan,
    target: TargetConfig,
    root_count: usize,
    test_plan_metadata: []postcheck.Common.RootTestPlanMetadata,
    lifted_expr_count: usize,

    /// The evaluated roots this producer program records reads of. Whoever
    /// materializes completed values materializes these and no others.
    pub fn comptimeValueReads(self: *const PreparedSolved) []const postcheck.Common.ComptimeValueRoot {
        return self.program.lifted.comptimeValueReadsView();
    }

    /// How many literal roots the producer registered.
    pub fn literalRootCount(self: *const PreparedSolved) usize {
        return self.program.lifted.literalRootsView().len;
    }

    /// The producers each compile-time producer's evaluation reads: the
    /// program's first `root_count` roots, which are compile-time roots, as
    /// producers `0..root_count`, then its literal roots in id order.
    pub fn producerGraph(self: *const PreparedSolved, allocator: Allocator, root_count: usize) Allocator.Error!postcheck.ComptimeRootGraph.Graph {
        const lifted = &self.program.lifted;
        const roots = lifted.rootsView();
        const literal_roots = lifted.literalRootsView();
        const lowering_modules = lifted.loweringModules();
        const producers = try allocator.alloc(postcheck.ComptimeRootGraph.Producer, root_count + literal_roots.len);
        defer allocator.free(producers);
        for (roots[0..root_count], producers[0..root_count]) |root, *producer| producer.* = .{
            .fn_id = root.fn_id,
            .module = lowering_modules[@backingInt(root.owner)],
            .root = .{ .checked = root.request.compile_time_root.get() orelse checkedPipelineInvariant("compile-time root reached producer ordering without its checked root identity") },
        };
        for (literal_roots, producers[root_count..], 0..) |root, *producer, index| producer.* = .{
            .fn_id = root.fn_id,
            .module = root.module,
            .root = .{ .literal = @fromBackingInt(@intCast(index)) },
        };
        return postcheck.ComptimeRootGraph.build(allocator, lifted, producers);
    }

    /// Release the retained solved program and its owned continuation metadata.
    pub fn deinit(self: *PreparedSolved) void {
        self.program.deinit();
        self.inline_plan.deinit();
        self.allocator.free(self.test_plan_metadata);
        self.* = undefined;
    }
};

/// Preserve the immediate lowering API while sharing the solved preparation path.
pub fn lowerPreparedMonotypeToLir(prepared: PreparedMonotype) LowerResourceError!LoweredProgram {
    return lowerPreparedSolvedToLir(try prepareMonotypeToSolved(prepared));
}

/// Consume a solved owner into one LIR continuation over its whole program.
pub fn lowerPreparedSolvedToLir(prepared: PreparedSolved) LowerResourceError!LoweredProgram {
    // Naming the whole root plan allocates nothing, so ownership of the
    // prepared program transfers with no step in between that could fail.
    return lowerFinalConsumerToLir(prepared, .{
        .roots = .{},
        .target_usize = prepared.target.target_usize,
        .erased_capture_prefix = prepared.target.erased_capture_prefix,
        .inline_expects = prepared.target.inline_expects,
        .completed_scalar_values = prepared.target.completed_scalar_values,
        .observers = Observers.fromTarget(prepared.target),
    });
}

/// Lower one consumer's share of a shared solved producer program.
///
/// The producer program is borrowed, not copied: its specialization,
/// lambda-solving and inline decisions are one immutable identity domain that
/// every consumer reads. A consumer names the producer roots it is
/// responsible for, and demand discovery starts from those alone, so no
/// consumer generates code for another's roots. Use this only while a later
/// consumer still needs the producer; the last one should release it.
pub fn lowerConsumerToLir(prepared: *PreparedSolved, consumer: Consumer) LowerResourceError!LoweredProgram {
    var generated = try generateConsumerLir(prepared, consumer);
    errdefer generated.output.deinit();
    var frozen = if (consumer.frozen_materializer) |materializer|
        try materializer.materialize(prepared.allocator, materializer.context, &generated.output.lir_result)
    else
        null;
    errdefer if (frozen) |*data| data.deinit();
    return finishLoweredOutput(prepared.allocator, consumerRootCount(prepared.*, consumer), generated.target, &generated.output, &frozen);
}

/// Lower the producer program's last consumer, and release the producer as
/// soon as LIR generation stops reading it.
///
/// Nothing after LIR generation consults the producer, and the procedure
/// passes, ARC and the emitted program are where a continuation's footprint
/// peaks, so holding the specialized program across them would hold two large
/// programs at once for no reader.
pub fn lowerFinalConsumerToLir(prepared: PreparedSolved, consumer: Consumer) LowerResourceError!LoweredProgram {
    var owned = prepared;
    var owned_live = true;
    errdefer if (owned_live) owned.deinit();
    var generated = try generateConsumerLir(&owned, consumer);
    errdefer generated.output.deinit();
    const allocator = owned.allocator;
    const root_count = consumerRootCount(owned, consumer);
    const target = generated.target;
    var frozen = if (consumer.frozen_materializer) |materializer|
        try materializer.materialize(allocator, materializer.context, &generated.output.lir_result)
    else
        null;
    errdefer if (frozen) |*data| data.deinit();
    owned_live = false;
    owned.deinit();
    const lowered = try finishLoweredOutput(allocator, root_count, target, &generated.output, &frozen);
    return lowered;
}

/// How many roots this consumer lowers: its own share, or the producer's
/// whole root plan when it named no share.
fn consumerRootCount(prepared: PreparedSolved, consumer: Consumer) usize {
    return if (consumer.roots.roots) |positions| positions.len else prepared.root_count;
}

/// One consumer's generated LIR, before the procedure passes and ARC, plus
/// the resolved target the rest of that continuation runs under.
const GeneratedConsumerLir = struct {
    output: postcheck.SolvedLirLower.Output,
    target: TargetConfig,
};

fn generateConsumerLir(prepared: *PreparedSolved, consumer: Consumer) LowerResourceError!GeneratedConsumerLir {
    const allocator = prepared.allocator;
    var target = prepared.target;
    target.target_usize = consumer.target_usize;
    target.erased_capture_prefix = consumer.erased_capture_prefix;
    target.inline_expects = consumer.inline_expects;
    target.completed_scalar_values = consumer.completed_scalar_values;
    consumer.observers.applyTo(&target);
    if (consumer.lir_policy) |policy| policy.applyTo(&target);
    if (!prepared.target.comptime_value_reads and consumer.inline_expects != prepared.target.inline_expects) {
        checkedPipelineInvariant("changing expect mode requires shared Monotype lowering");
    }
    if (consumer.roots.roots) |positions| {
        for (positions) |position| {
            if (position >= prepared.root_count) checkedPipelineInvariant("consumer root manifest named a position outside the producer's root plan");
        }
    }
    if (target.work_metrics) |metrics| metrics.lir_continuations += 1;
    if (target.lifted_expr_count_out) |slot| slot.* = prepared.lifted_expr_count;
    var lir_gen_timing_scope = PipelineStageScope.begin(target.timing, .lir_gen);
    defer lir_gen_timing_scope.end();
    var local_parallel_metrics: SolvedLirParallelMetrics = .{};
    const parallel_metrics = solvedLirMetricsOutput(target, &local_parallel_metrics);
    var lowered = try postcheck.SolvedLirLower.runBorrowed(allocator, target.target_usize, &prepared.program, .{
        .root_manifest = consumer.roots,
        .site_code_keys = target.site_code_keys,
        .owned_proc_signatures = target.owned_proc_signatures,
        .inline_plan = prepared.inline_plan.view(),
        .post_check_executor = target.post_check_executor,
        .inline_expects = target.inline_expects,
        .list_in_place_map = target.list_in_place_map,
        .dict_seed_mode = if (target.zero_dict_seed) .comptime_zero else .runtime,
        .host_boundary_digests = target.host_boundary_digests,
        .layout_request_const_plans = target.layout_request_const_plans,
        .test_plan_metadata = prepared.test_plan_metadata,
        .parallel_metrics = parallel_metrics,
        .completed_scalar_values = target.completed_scalar_values,
        .completed_erased_members = consumer.completed_erased_members,
        .erased_capture_prefix = target.erased_capture_prefix,
    });
    if (target.timing) |timing| timing.addSolvedLirParallel(parallel_metrics.?.*);
    lir_gen_timing_scope.end();
    lowered.lir_result.erased_capture_prefix = target.erased_capture_prefix;
    errdefer lowered.deinit();

    return .{ .output = lowered, .target = target };
}

/// The lowerer owns resetting its per-run output. Prefer the caller's slot so
/// collecting aggregate timings neither resets nor overwrites it a second time.
fn solvedLirMetricsOutput(target: TargetConfig, local: *SolvedLirParallelMetrics) ?*SolvedLirParallelMetrics {
    return target.solved_lir_parallel_metrics_out orelse
        if (target.timing != null) local else null;
}

/// SpecConstr alone resets per-run counters, including caller-owned output.
fn specConstrMetricsOutput(target: TargetConfig, local: *SpecConstrParallelMetrics) ?*SpecConstrParallelMetrics {
    return target.spec_constr_parallel_metrics_out orelse
        if (target.timing != null) local else null;
}

/// ARC insertion alone resets per-run counters, including caller-owned output.
fn arcMetricsOutput(target: TargetConfig, local: *ArcParallelMetrics) ?*ArcParallelMetrics {
    return target.arc_parallel_metrics_out orelse
        if (target.timing != null) local else null;
}

fn runProcedurePass(
    allocator: Allocator,
    result: *LirProgram.Result,
    target: TargetConfig,
    phase: ProcPasses.Phase,
    timing: ?*ProcPasses.Timing,
) Allocator.Error!void {
    try runProcedureSegmentFiltered(allocator, result, target, &.{phase}, timing, null, null);
}

fn runProcedurePassFiltered(
    allocator: Allocator,
    result: *LirProgram.Result,
    target: TargetConfig,
    phase: ProcPasses.Phase,
    timing: ?*ProcPasses.Timing,
    only_procs: []const LIR.LirProcSpecId,
) Allocator.Error!void {
    try runProcedureSegmentFiltered(allocator, result, target, &.{phase}, timing, null, only_procs);
}

fn runProcedureSegment(
    allocator: Allocator,
    result: *LirProgram.Result,
    target: TargetConfig,
    phases: []const ProcPasses.Phase,
    timing: ?*ProcPasses.Timing,
    guarded_reads: ?*const std.DynamicBitSetUnmanaged,
) Allocator.Error!void {
    try runProcedureSegmentFiltered(allocator, result, target, phases, timing, guarded_reads, null);
}

fn runProcedureSegmentFiltered(
    allocator: Allocator,
    result: *LirProgram.Result,
    target: TargetConfig,
    phases: []const ProcPasses.Phase,
    timing: ?*ProcPasses.Timing,
    guarded_reads: ?*const std.DynamicBitSetUnmanaged,
    only_procs: ?[]const LIR.LirProcSpecId,
) Allocator.Error!void {
    if (phases.len == 0) return;
    try ProcPasses.runSegmentTimedFiltered(
        allocator,
        &result.store,
        &result.layouts,
        phases,
        target.post_check_executor,
        target.lir_pass_parallel_metrics_out,
        timing,
        if (target.work_metrics) |metrics| &metrics.range_prove else null,
        guarded_reads,
        only_procs,
    );
}

/// Fusible procedure-local phases gathered into one segment until a phase
/// that cannot share its procedures' tasks, or a whole-program step, comes
/// next (`ProcPasses.fusible`).
const PendingSegment = struct {
    phases: [ProcPasses.phase_count]ProcPasses.Phase = undefined,
    len: usize = 0,

    fn add(self: *PendingSegment, phase: ProcPasses.Phase) void {
        std.debug.assert(ProcPasses.fusible(phase));
        self.phases[self.len] = phase;
        self.len += 1;
    }

    fn flush(self: *PendingSegment, allocator: Allocator, result: *LirProgram.Result, target: TargetConfig, timing: ?*ProcPasses.Timing) Allocator.Error!void {
        return self.flushGuarded(allocator, result, target, timing, null);
    }

    /// Flush a segment whose `prune_join_params` phase keeps the reads of
    /// `guarded_reads` (`ProcPasses.runSegmentTimed`).
    fn flushGuarded(self: *PendingSegment, allocator: Allocator, result: *LirProgram.Result, target: TargetConfig, timing: ?*ProcPasses.Timing, guarded_reads: ?*const std.DynamicBitSetUnmanaged) Allocator.Error!void {
        const len = self.len;
        self.len = 0;
        try runProcedureSegment(allocator, result, target, self.phases[0..len], timing, guarded_reads);
    }
};

fn finishLoweredOutput(
    allocator: Allocator,
    root_count: usize,
    target: TargetConfig,
    lowered: anytype,
    frozen: *?LirProgram.FrozenStaticData,
) LowerResourceError!LoweredProgram {
    verifyArithmeticBoundary(&lowered.lir_result.store);
    PassDump.beginRun();
    PassDump.program(&lowered.lir_result, "lowered");
    var lir_passes_timing_scope = PipelineStageScope.begin(target.timing, .lir_passes);
    defer lir_passes_timing_scope.end();
    var local_pass_metrics: LirPassParallelMetrics = .{};
    var pass_target = target;
    pass_target.lir_pass_parallel_metrics_out = target.lir_pass_parallel_metrics_out orelse
        if (target.timing != null) &local_pass_metrics else null;
    if (pass_target.lir_pass_parallel_metrics_out) |metrics| metrics.* = .{};
    defer if (target.timing) |timing| {
        if (pass_target.lir_pass_parallel_metrics_out) |metrics| timing.addLirPassParallel(metrics.*);
    };

    var proc_pass_detail: ?ProcPasses.Timing = if (Timing.detailOf(target.timing)) |timing| .{ .std_io = timing.std_io } else null;
    defer if (proc_pass_detail) |*detail| target.timing.?.addProcPasses(detail);
    const pass_timing: ?*ProcPasses.Timing = if (proc_pass_detail) |*detail| detail else null;
    // Consecutive fusible phases share one task per procedure
    // (`PendingSegment`); each other phase ends the segment before it.
    var segment: PendingSegment = .{};
    // Branch expectations are read off the lowered switches before any
    // rewrite reshapes them.
    if (target.reads_branch_expectations) segment.add(.branch_expectation);
    // TRMC/TCE must rewrite recursive procs before ARC insertion: it deletes
    // calls and changes allocation sites, and ARC panics on pre-existing RC
    // statements (see src/lir/trmc.zig).
    segment.add(.trmc);
    // Every strategy and inline mode produces tag-valued joins whose body
    // matches the tag at once: the checked wrappers substituted at their call
    // sites in `.wrappers`, whose `Try` results the caller matches
    // immediately, every inlined call that returns a tag, and a flag loop's
    // merge join under either strategy, whose header switches on the flag.
    if (target.fuse_tag_cases) {
        try segment.flush(allocator, &lowered.lir_result, pass_target, pass_timing);
        PassDump.program(&lowered.lir_result, "after_trmc_segment");
        try runProcedurePass(allocator, &lowered.lir_result, pass_target, .tag_fusion, pass_timing);
        PassDump.program(&lowered.lir_result, "after_tag_fusion");
    }
    // Every mode: a join parameter nothing reads still keeps its written
    // value alive past any consuming call on the entry path. Scalarization
    // first gives each variable carried out of a construct with its result
    // its own parameter, so pruning can remove it.
    segment.add(.scalarize);
    segment.add(.prune_join_params);
    {
        // A read of a compile-time value whose evaluation can fail is guarded
        // after ARC, so pruning keeps it even when nothing reads its value.
        // The slots are a function of the program's static data alone, which
        // no phase of the segment changes.
        var guarded_reads = try @import("comptime_value_guards.zig").guardedSlots(allocator, &lowered.lir_result, if (frozen.*) |*data| data else null);
        defer if (guarded_reads) |*set| set.deinit(allocator);
        // Loop append promotion reads the bodies of the procedures a loop
        // calls, so it runs after every procedure's earlier phases committed.
        try segment.flushGuarded(allocator, &lowered.lir_result, pass_target, pass_timing, if (guarded_reads) |*set| set else null);
        PassDump.program(&lowered.lir_result, "after_scalarize_prune");
    }
    if (target.promote_loop_appends.enabled()) {
        try runProcedurePass(allocator, &lowered.lir_result, pass_target, .loop_append, pass_timing);
        PassDump.program(&lowered.lir_result, "after_loop_append");
    }
    if (target.prove_ranges) {
        if (target.inline_mode == .wrappers_and_small) {
            const PureGvnLicm = @import("pure_gvn_licm.zig");
            // Fold constant integer expressions (e.g. `(32 - 15).to_u8_wrap() -> 17`)
            // in place without allocating new CFStmts so body chunks stay valid.
            _ = try PureGvnLicm.foldConstantsInPlace(&lowered.lir_result.store, allocator);
            // Under `--opt=native`, inline small leaf helpers BEFORE the single parallel
            // `RangeProve` pass (recording body chunks & merging shapes per modified caller),
            // then run parallel tag-fusion/scalarize/prune ONLY on those modified callers so
            // `RangeProve` and `computeProcSummaries` each run exactly once in parallel!
            var inlined_callers = std.ArrayList(LIR.LirProcSpecId).empty;
            defer inlined_callers.deinit(allocator);
            const inlined_count = try PureGvnLicm.inlineLeafProcs(&lowered.lir_result.store, allocator, &inlined_callers);
            if (inlined_count > 0) {
                if (target.fuse_tag_cases) {
                    try runProcedurePassFiltered(allocator, &lowered.lir_result, pass_target, .tag_fusion, pass_timing, inlined_callers.items);
                }
                var guarded_reads = try @import("comptime_value_guards.zig").guardedSlots(allocator, &lowered.lir_result, if (frozen.*) |*data| data else null);
                defer if (guarded_reads) |*set| set.deinit(allocator);
                try runProcedureSegmentFiltered(
                    allocator,
                    &lowered.lir_result,
                    pass_target,
                    &.{ .scalarize, .prune_join_params },
                    pass_timing,
                    if (guarded_reads) |*set| set else null,
                    inlined_callers.items,
                );
            }
        }
        try runProcedurePass(allocator, &lowered.lir_result, pass_target, .range, pass_timing);
        PassDump.program(&lowered.lir_result, "after_range");
    }
    if (target.reuse_boxes) {
        try runProcedurePass(allocator, &lowered.lir_result, pass_target, .box_reuse, pass_timing);
        PassDump.program(&lowered.lir_result, "after_box_reuse");
    }
    if (target.prove_ranges and target.inline_mode == .wrappers_and_small) {
        const PureGvnLicm = @import("pure_gvn_licm.zig");
        try PureGvnLicm.runAllProcsParallel(&lowered.lir_result.store, &lowered.lir_result.layouts, allocator, target.post_check_executor);
    }
    // No pre-ARC procedure-local rewrite runs after this, and the steps below append
    // and replace rows without recording body chunks.
    lowered.lir_result.store.releaseBodyChunks();
    var return_slot_scope = PassStepScope.begin(target.timing, .return_slot);
    try ReturnSlot.run(&lowered.lir_result.store, &lowered.lir_result.layouts);
    return_slot_scope.end();
    PassDump.program(&lowered.lir_result, "after_return_slot");
    var str_append_scope = PassStepScope.begin(target.timing, .str_append);
    try StrAppend.run(&lowered.lir_result.store, &lowered.lir_result.layouts);
    str_append_scope.end();
    PassDump.program(&lowered.lir_result, "after_str_append");
    if (target.tag_reachability) {
        var tag_reachability_scope = PassStepScope.begin(target.timing, .tag_reachability);
        try TagReachability.run(&lowered.lir_result);
        tag_reachability_scope.end();
        PassDump.program(&lowered.lir_result, "after_tag_reachability");
    }
    var reachable_scope = PassStepScope.begin(target.timing, .reachable_procs_before_arc);
    if (frozen.*) |*data| {
        try ReachableProcs.runWithFrozen(&lowered.lir_result, data);
    } else {
        try ReachableProcs.run(&lowered.lir_result);
    }
    reachable_scope.end();
    if (target.scoped_gvn) {
        var scoped_gvn_scope = PassStepScope.begin(target.timing, .scoped_gvn);
        var guarded_reads = try @import("comptime_value_guards.zig").guardedSlots(allocator, &lowered.lir_result, if (frozen.*) |*data| data else null);
        defer if (guarded_reads) |*set| set.deinit(allocator);
        _ = try ScopedGvn.run(allocator, &lowered.lir_result.store, &lowered.lir_result.layouts, if (guarded_reads) |*set| set else null);
        scoped_gvn_scope.end();
    }
    if (target.sink_pure) {
        var sink_pure_scope = PassStepScope.begin(target.timing, .sink_pure);
        var guarded_reads = try @import("comptime_value_guards.zig").guardedSlots(allocator, &lowered.lir_result, if (frozen.*) |*data| data else null);
        defer if (guarded_reads) |*set| set.deinit(allocator);
        _ = try SinkPure.run(allocator, &lowered.lir_result.store, if (guarded_reads) |*set| set else null);
        sink_pure_scope.end();
    }
    // Every erased call names the allocation root its closure's unit belongs
    // to, reached through the representation-transparent aliases of the
    // final body: rewrites above (inlining, join forwarding and pruning) can
    // change those aliases, so the roots are resolved once they have all run
    // (design.md "Destination-Passing Results and Allocation Reuse").
    var erased_owner_scope = PassStepScope.begin(target.timing, .erased_owner);
    {
        const store = &lowered.lir_result.store;
        var scratch = ErasedOwner.Scratch.init(allocator);
        defer scratch.deinit();
        for (0..store.procSpecCount()) |index| {
            const proc_id: LIR.LirProcSpecId = @fromBackingInt(@intCast(index));
            try ErasedOwner.resolveProcReuseSources(&scratch, store, &lowered.lir_result.layouts, proc_id);
        }
    }
    erased_owner_scope.end();
    lir_passes_timing_scope.end();

    var arc_timing_scope = PipelineStageScope.begin(target.timing, .arc);
    defer arc_timing_scope.end();
    var local_arc_metrics: ArcParallelMetrics = .{};
    const arc_metrics = arcMetricsOutput(target, &local_arc_metrics);
    var arc_detail: ?ArcTiming = if (Timing.detailOf(target.timing)) |timing| .{ .std_io = timing.std_io } else null;
    var arc_roots = std.ArrayList(LIR.LirProcSpecId).empty;
    defer arc_roots.deinit(allocator);
    try arc_roots.appendSlice(allocator, lowered.lir_result.root_procs.items);
    // A unit's exported workers are not ARC roots: ARC solves each one's
    // ownership signature from its body, the unit's object records it in the
    // export interface its importers compile against (design.md "Per-Module
    // Output"), and a root's signature would instead be pinned to the
    // all-owned convention.
    // The procedures something other than Roc code or the erased-call runtime
    // enters (design.md "Deferred Erased Calls"): the roots, and every procedure frozen
    // data holds the address of. A unit's exported workers are not among
    // them: only Roc code in other units calls them, compiled against the
    // `may_leave_pending` their export interface carries.
    var entered_from_outside = std.ArrayList(LIR.LirProcSpecId).empty;
    defer entered_from_outside.deinit(allocator);
    try entered_from_outside.appendSlice(allocator, lowered.lir_result.root_procs.items);
    if (frozen.*) |data| {
        var seen = try allocator.alloc(bool, lowered.lir_result.store.procSpecCount());
        defer allocator.free(seen);
        @memset(seen, false);
        for (arc_roots.items) |proc| seen[@backingInt(proc)] = true;
        for (data.exports) |export_| for (export_.relocations) |relocation| {
            const proc = relocation.procedure.get() orelse continue;
            try entered_from_outside.append(allocator, proc);
            if (seen[@backingInt(proc)]) continue;
            seen[@backingInt(proc)] = true;
            try arc_roots.append(allocator, proc);
        };
    }
    const store_allocator = lowered.lir_result.store.allocator;
    var published_variants = std.ArrayList(Arc.PublishedOutcomeVariant).empty;
    defer published_variants.deinit(store_allocator);
    const arc_result = try Arc.insert(&lowered.lir_result.store, &lowered.lir_result.layouts, .{
        .roots = arc_roots.items,
        .specialize = target.specialize_arc_modes,
        .prove_uniqueness = target.prove_uniqueness,
        .consume_dead_boxes = target.consume_dead_boxes,
        .thread_confined_rc = target.thread_confined_rc,
        .post_check_executor = if (target.post_check_executor) |*executor| executor else null,
        .metrics_out = arc_metrics,
        .timing = if (arc_detail) |*detail| detail else null,
        .published_variants_out = &published_variants,
    });
    // The only procedures ARC exports are the outcome-restitution variants
    // it publishes (design.md "Outcome-Conditioned Argument Restitution").
    // A variant's export record is importer-visible exactly when its
    // worker's is: an importer demands the variant only through a call of
    // the worker, which it makes only of a visible worker.
    if (published_variants.items.len != 0) {
        const result = &lowered.lir_result;
        try result.boxy_exports.ensureUnusedCapacity(result.store.allocator, @intCast(published_variants.items.len));
        for (published_variants.items) |published| {
            try result.exported_procs.append(result.store.allocator, published.variant);
            const worker_export = result.boxy_exports.get(result.store.getProcSpecImmediate(published.worker).identity) orelse
                checkedPipelineInvariant("an exported worker publishing an outcome variant has no export record of its unit");
            result.boxy_exports.putAssumeCapacity(result.store.getProcSpecImmediate(published.variant).identity, .{ .visible = worker_export.visible });
        }
    }
    if (target.timing) |timing| timing.addArcParallel(arc_metrics.?.*);
    if (arc_detail) |*detail| target.timing.?.addArc(detail);
    arc_timing_scope.end();

    // Which function parameters never outlive their call, and the callables
    // built in their caller's frame for them (design.md "Frame Callables").
    // Both read the deferred and frame-replacing calls ARC emitted, after
    // the certifier checked ARC's placement, and run before tail drive
    // stamps where pending calls run; a frame callable's capture release
    // is a reference-count statement, which a handed-up call may precede.
    if (target.specialization_strategy == .boxy) {
        var frame_scope = PassStepScope.begin(target.timing, .frame_callables);
        defer frame_scope.end();
        const pairs = try allocator.alloc(FrameCallables.PublishedPair, published_variants.items.len);
        defer allocator.free(pairs);
        for (published_variants.items, pairs) |published, *pair| pair.* = .{ .worker = published.worker, .variant = published.variant };
        try FrameCallables.solveParams(allocator, &lowered.lir_result.store, &lowered.lir_result.layouts, pairs);
        _ = try FrameCallables.markFrames(allocator, &lowered.lir_result.store, &lowered.lir_result.layouts);
    }

    var tail_drive_scope = PassStepScope.begin(target.timing, .tail_drive);
    try TailDrive.run(allocator, &lowered.lir_result.store, &.{entered_from_outside.items}, arc_result.deferred_erased_calls);
    tail_drive_scope.end();

    // Retain only procedures and data referenced after ARC.
    var reachable_after_scope = PassStepScope.begin(target.timing, .reachable_procs_after_arc);
    if (frozen.*) |*data| {
        try ReachableProcs.runWithFrozen(&lowered.lir_result, data);
    } else {
        try ReachableProcs.run(&lowered.lir_result);
    }
    reachable_after_scope.end();

    // After the certifier has checked ARC's ledger, so that what it verified
    // is the placement ARC produced.
    var immortal_scope = PassStepScope.begin(target.timing, .immortal_locals);
    _ = try ImmortalLocals.elide(allocator, &lowered.lir_result.store, if (target.immortal_string_literals) .static_data_and_strings else .static_data);
    immortal_scope.end();

    // Unified post-ARC scalar optimization pipeline: folds ARC-proven
    // `list_owned_unique(unique=0x1)` -> `1`, specializes remaining non-unique
    // non-RC scalar `list_set` sites (Z3 #121), scalarizes pure struct joins,
    // normalizes tiny tail joins, hoists `list_get_unsafe` field extracts, and
    // cleans up dead pure scalars in one per-procedure pass. Never touches any
    // RC statement or refcounted local.
    if (target.prove_ranges and target.prove_uniqueness and target.inline_mode == .wrappers_and_small) {
        const PureGvnLicm = @import("pure_gvn_licm.zig");
        _ = try PureGvnLicm.runPostArcScalarPipelineParallel(&lowered.lir_result.store, &lowered.lir_result.layouts, allocator, target.post_check_executor);
    }

    // Loop interchange and SIMD auto-vectorization run after post-ARC scalar
    // specialization so unique-unswitched `list_set_in_place_unsafe` loops and
    // scalarized pure loops are exposed directly. Both passes only touch pure
    // primitive-element loops with zero RC statements and preserve linear list
    // ownership verbatim.
    if (target.enable_loop_interchange) {
        var interchange_scope = PassStepScope.begin(target.timing, .loop_interchange);
        var plan = try LoopInterchange.analyzeProgram(allocator, &lowered.lir_result.store, &lowered.lir_result.layouts);
        defer plan.deinit(allocator);
        if (plan.candidates.len > 0) {
            if (builtin.mode == .debug) {
                LoopInterchange.verifyPlan(allocator, &lowered.lir_result.store, &lowered.lir_result.layouts, &plan) catch |err| switch (err) {
                    error.OutOfMemory => return error.OutOfMemory,
                    error.AliasingOrHazardViolation,
                    error.DuplicateOrOverlappingCandidate,
                    error.FloatReductionForbidden,
                    error.InvalidBodyStatement,
                    error.InvalidConditionStmt,
                    error.InvalidHeaderSwitch,
                    error.InvalidInductionStep,
                    error.InvalidIvParam,
                    error.InvalidJoinStmt,
                    error.InvalidProcBody,
                    error.InvalidReductionOp,
                    error.LiveOutLoopLocal,
                    error.NonAffineOrNonInjectiveAccess,
                    error.NonRectangularBounds,
                    error.NonSingleEntryOrBackedge,
                    error.NotPerfectNest,
                    error.PlanMetadataMismatch,
                    error.UnprofitableInterchange,
                    => checkedPipelineInvariant("loop interchange certifier rejected plan"),
                };
            }
            _ = try LoopInterchange.rewritePlan(allocator, &lowered.lir_result.store, &plan);
        }
        interchange_scope.end();
    }
    if (target.enable_loop_vectorize) {
        var vectorize_scope = PassStepScope.begin(target.timing, .loop_vectorize);
        var plan = try LoopVectorize.analyzeProgram(allocator, &lowered.lir_result.store, &lowered.lir_result.layouts);
        defer plan.deinit(allocator);
        if (plan.candidates.len > 0) {
            if (builtin.mode == .debug) {
                LoopVectorize.verifyPlan(allocator, &lowered.lir_result.store, &lowered.lir_result.layouts, &plan) catch |err| switch (err) {
                    error.OutOfMemory => return error.OutOfMemory,
                    error.DuplicateCandidate,
                    error.InvalidProcBody,
                    error.InvalidJoinStmt,
                    error.InvalidIvParam,
                    error.InvalidConditionStmt,
                    error.InvalidHeaderSwitch,
                    error.NonSingleEntryOrBackedge,
                    error.InvalidInductionStep,
                    error.InvalidBodyStatement,
                    error.NonContiguousAccess,
                    error.AliasingOrHazardViolation,
                    error.InvalidReductionOp,
                    error.FloatReductionForbidden,
                    error.SignedCheckedReductionForbidden,
                    error.LiveOutBodyLocal,
                    error.UnprovenBounds,
                    error.ElemKindOrLaneMismatch,
                    error.InvalidRewriteEligibility,
                    error.PlanMetadataMismatch,
                    => checkedPipelineInvariant("loop vectorize certifier rejected plan"),
                };
            }
            _ = try LoopVectorize.rewritePlan(allocator, &lowered.lir_result.store, &plan);
        }
        vectorize_scope.end();
    }

    var guards_scope = PassStepScope.begin(target.timing, .comptime_value_guards);
    try @import("comptime_value_guards.zig").insert(allocator, &lowered.lir_result, if (frozen.*) |*data| data else null);
    guards_scope.end();

    if (target.enable_scoped_arenas) {
        var arena_scope = PassStepScope.begin(target.timing, .arena_lower);
        _ = try ArenaLower.run(allocator, &lowered.lir_result.store, &lowered.lir_result.layouts);
        if (builtin.mode == .debug) {
            ArenaLower.verifyLowered(allocator, &lowered.lir_result.store, &lowered.lir_result.layouts) catch |err| switch (err) {
                error.OutOfMemory => return error.OutOfMemory,
                error.InvalidArenaMetadata,
                error.UnbalancedArenaStack,
                error.MergeArenaStackMismatch,
                error.UnclosedArenaAtTerminal,
                error.InvalidArenaDepth,
                error.InvalidDeinitInCallerArenaProc,
                error.InvalidResetAtDepthZero,
                error.DuplicateActiveMarkSlot,
                error.MarkSlotOutOfBounds,
                error.ScopedArenaAllocWithoutActiveArena,
                error.InvalidStackFrameAlloc,
                error.PassArenaAbiMismatch,
                error.CallerArenaProcEscapedAsValue,
                error.PromotedComponentHasRemainingRc,
                error.PromotedComponentHeapTainted,
                error.PromotedComponentEscapes,
                error.PromotedValueLiveAcrossArenaReset,
                error.NonAnalyzableProcMutated,
                => checkedPipelineInvariant("post-ARC scoped arena certifier rejected lowered LIR"),
            };
        }
        arena_scope.end();
    }

    var diagnostics_scope = PassStepScope.begin(target.timing, .lir_diagnostics);
    try LirDump.run(&lowered.lir_result);
    if (SpecCensus.enabled()) try SpecCensus.runLir(allocator, &lowered.lir_result);
    ProcCensus.run(&lowered.lir_result, target.specialization_strategy);
    diagnostics_scope.end();

    if (root_count != 0 and lowered.lir_result.root_procs.items.len == 0) {
        checkedPipelineInvariant("explicit root set produced no LIR roots");
    }

    const main_proc: ?LIR.LirProcSpecId = if (lowered.lir_result.root_procs.items.len == 0)
        null
    else
        lowered.lir_result.root_procs.items[0];
    const runtime_value_schemas = convertRuntimeSchemas(allocator, lowered.runtime_schemas);
    lowered.runtime_schemas = postcheck.SolvedLirLower.RuntimeSchemaStore.init(allocator);
    errdefer runtime_value_schemas.deinit();

    const lir_result = lowered.lir_result;
    lowered.lir_result = undefined;

    return .{
        .lir_result = lir_result,
        .main_proc = main_proc,
        .target_usize = target.target_usize,
        .runtime_value_schemas = runtime_value_schemas,
        .frozen_static_data = frozen.*,
    };
}

/// The values compile-time evaluation converted a `.boxy` program's
/// instance-dependent literals to (design.md "Literal Tables").
/// The checked inputs of one `.boxy` lowering, validated once before any
/// lowering begins (design.md "`.boxy` Runtime Lowering").
pub const PreparedBoxy = struct {
    allocator: Allocator,
    modules: CheckedModuleSet,
    roots: RootRequestSet,
    layout_requests: []const checked.CheckedTypeId,
    static_data_requests: []const postcheck.Common.StaticDataRequest,

    pub fn deinit(self: *PreparedBoxy) void {
        self.allocator.free(self.layout_requests);
        self.allocator.free(self.static_data_requests);
        self.* = undefined;
    }

    pub fn lower(self: *const PreparedBoxy, target: TargetConfig) LowerResourceError!LoweredProgram {
        std.debug.assert(target.specialization_strategy == .boxy);
        const allocator = self.allocator;
        var boxy_timing_scope = PipelineStageScope.begin(target.timing, .boxy_lowering);
        var boxy_detail: ?BoxyTiming = if (Timing.detailOf(target.timing)) |timing| .{ .std_io = timing.std_io } else null;
        var output = try postcheck.Boxy.run(allocator, .{
            .modules = self.modules,
            .roots = rootRequests(self.roots, self.layout_requests, self.static_data_requests),
            .target_usize = target.target_usize,
            .inline_expects = switch (target.inline_expects) {
                .run => .run,
                .omit => .omit,
            },
            .list_in_place_map = target.list_in_place_map,
            .host_boundary_digests = target.host_boundary_digests,
            .compile_time = target.boxy_compile_time,
            .stored_functions = target.boxy_stored_functions,
            .function_unit = target.boxy_function_unit,
            .unit = if (target.boxy_unit) |unit| .{ .module = unit } else .program,
            .timing = if (boxy_detail) |*detail| detail else null,
        });
        boxy_timing_scope.end();
        if (boxy_detail) |*detail| target.timing.?.addBoxy(detail);
        try LirDump.run(&output.lir_result);
        var lowered: struct {
            lir_result: LirProgram.Result,
            runtime_schemas: postcheck.SolvedLirLower.RuntimeSchemaStore,
        } = .{
            .lir_result = output.lir_result,
            .runtime_schemas = output.runtime_schemas,
        };
        defer lowered.runtime_schemas.deinit();
        var frozen: ?LirProgram.FrozenStaticData = .{ .allocator = allocator, .exports = output.static_data };
        const retained = output.retained;
        errdefer if (retained) |kept| kept.deinit();
        output = undefined;
        var program = try finishLoweredOutput(allocator, self.roots.requests.len, target, &lowered, &frozen);
        program.boxy_functions = retained;
        return program;
    }
};

/// Validate the checked boundary for a `.boxy` build and collect its requests,
/// before any lowering.
pub fn prepareBoxyCheckedModules(
    allocator: Allocator,
    modules: CheckedModuleSet,
    roots: RootRequestSet,
    target: TargetConfig,
) LowerResourceError!PreparedBoxy {
    std.debug.assert(target.specialization_strategy == .boxy);
    try verifyCheckedBoundary(modules, target);
    try requireHostedProceduresBound(modules, target);
    const layout_requests = try collectLayoutRequests(allocator, modules.root.module, roots.layout_requests, roots.include_provided_data_exports);
    errdefer allocator.free(layout_requests);
    const static_data_requests = try collectStaticDataRequests(allocator, modules.root.module, roots.static_data_requests, roots.include_provided_data_exports);
    errdefer allocator.free(static_data_requests);
    return .{
        .allocator = allocator,
        .modules = modules,
        .roots = roots,
        .layout_requests = layout_requests,
        .static_data_requests = static_data_requests,
    };
}

/// Source-policy arithmetic is resolved to a concrete family member during
/// lowering, so none of it may survive into LIR. The proven members cannot be
/// checked here: lowering mints them for the builtin module's private
/// `plus_infallible` and `minus_infallible`, and LIR carries no provenance
/// that would tell those apart from a pass that minted one it should not have.
fn verifyArithmeticBoundary(store: *const core.LirStore) void {
    if (builtin.mode != .debug) return;
    for (store.getCFStmts()) |stmt| {
        if (stmt != .assign_low_level) continue;
        if (CheckedArithmetic.isSourcePolicyOp(stmt.assign_low_level.op)) {
            checkedPipelineInvariant("source-policy arithmetic operation reached LIR");
        }
    }
}

fn verifyCheckedBoundary(modules: CheckedModuleSet, target: TargetConfig) Allocator.Error!void {
    if (builtin.mode != .debug) return;
    switch (target.checked_module_state) {
        .complete => try modules.root.module.verifyComplete(),
        .checking_finalization => modules.root.module.verifyReadyForCompileTimeLowering(),
    }
}

/// Reject a checked program whose platform header left one of its hosted
/// declarations out of the hosted section.
///
/// The section is the complete list of functions the host supplies, and it is
/// what gives each one its external symbol and its host dispatch slot. A
/// declaration the section never names has neither, so a call to it has no
/// symbol to reach and lowering has nothing to emit. Checking reports that
/// declaration against the section it is missing from, so the compile has
/// already failed by the time lowering starts; this stops it there instead of
/// lowering a call that names no host function.
///
/// A platform module publishes its bindings when its checked artifact is
/// published, so a module still being checked has none to bind against and
/// this reads nothing into their absence.
/// A complete program binds every hosted procedure its modules declare.
pub fn requireHostedProceduresBound(
    modules: CheckedModuleSet,
    target: TargetConfig,
) HostedBindingError!void {
    switch (target.checked_module_state) {
        .complete => {},
        .checking_finalization => return,
    }

    const root_view = checked.importedView(modules.root.module);
    const bindings = platformHostedBindings(&root_view, modules) orelse return;

    if (!hostedProceduresBound(&root_view, bindings)) return error.HostedFunctionNotBound;
    for (modules.imports) |*imported| {
        if (!hostedProceduresBound(imported, bindings)) return error.HostedFunctionNotBound;
    }
    for (modules.root.relation_modules) |*relation| {
        if (!hostedProceduresBound(relation, bindings)) return error.HostedFunctionNotBound;
    }
}

/// The hosted bindings of the one platform module visible to this lowering, or
/// null when no platform module is in scope and so no section binds anything.
fn platformHostedBindings(
    root_view: *const checked.ImportedModuleView,
    modules: CheckedModuleSet,
) ?[]const checked.HostedBinding {
    if (root_view.module_identity.kind == .platform) return root_view.hosted_bindings.bindings.items();
    for (modules.imports) |imported| {
        if (imported.module_identity.kind == .platform) return imported.hosted_bindings.bindings.items();
    }
    for (modules.root.relation_modules) |relation| {
        if (relation.module_identity.kind == .platform) return relation.hosted_bindings.bindings.items();
    }
    return null;
}

fn hostedProceduresBound(
    view: *const checked.ImportedModuleView,
    bindings: []const checked.HostedBinding,
) bool {
    for (view.hosted_procs.procs.items()) |proc| {
        var bound = false;
        for (bindings) |binding| {
            if (!std.mem.eql(u8, &binding.target_checked_module.bytes, &view.key.bytes)) continue;
            if (binding.target_def != proc.def_idx) continue;
            bound = true;
            break;
        }
        if (!bound) return false;
    }
    return true;
}

fn rootRequests(
    roots: RootRequestSet,
    layout_requests: []const checked.CheckedTypeId,
    static_data_requests: []const postcheck.Common.StaticDataRequest,
) postcheck.Common.RootRequests {
    return .{
        .requests = roots.requests,
        .source_modules = roots.source_modules,
        .layout_requests = layout_requests,
        .static_data_requests = static_data_requests,
        .test_plan_metadata = roots.test_plan_metadata,
        .discovery_start = roots.discovery_start,
        .literal_demand = roots.literal_demand,
    };
}

fn collectLayoutRequests(
    allocator: Allocator,
    _: *const checked.Module,
    explicit: []const checked.CheckedTypeId,
    _: bool,
) Allocator.Error![]checked.CheckedTypeId {
    var requests = std.ArrayList(checked.CheckedTypeId).empty;
    errdefer requests.deinit(allocator);

    try requests.appendSlice(allocator, explicit);
    return try requests.toOwnedSlice(allocator);
}

/// Select ABI roots for native object/archive/shared-library outputs.
pub fn selectPlatformExportRoots(
    allocator: Allocator,
    requests: []const checked.RootRequest,
) Allocator.Error![]checked.RootRequest {
    var selected = std.ArrayList(checked.RootRequest).empty;
    errdefer selected.deinit(allocator);

    for (requests) |request| {
        if (request.kind != .provided_export) continue;
        try selected.append(allocator, request);
    }

    return try selected.toOwnedSlice(allocator);
}

/// Host shims and linked outputs have the same checked export roots.
pub const selectPlatformEntrypointRoots = selectPlatformExportRoots;

fn collectStaticDataRequests(
    allocator: Allocator,
    root: *const checked.Module,
    explicit: []const postcheck.Common.StaticDataRequest,
    include_provided: bool,
) Allocator.Error![]postcheck.Common.StaticDataRequest {
    var requests = std.ArrayList(postcheck.Common.StaticDataRequest).empty;
    errdefer requests.deinit(allocator);

    try requests.appendSlice(allocator, explicit);

    if (!include_provided) return try requests.toOwnedSlice(allocator);

    for (root.provided_exports.exports.items()) |provided| {
        switch (provided) {
            .data => |data| {
                try requests.append(allocator, .{
                    .const_locator = data.const_ref,
                    .checked_type = data.checked_type,
                });
            },
            .procedure, .checked_error => {},
        }
    }

    return try requests.toOwnedSlice(allocator);
}

fn convertRuntimeSchemas(
    allocator: Allocator,
    input: postcheck.SolvedLirLower.RuntimeSchemaStore,
) RuntimeValueSchemaStore {
    return .{
        .allocator = allocator,
        .records = input.records,
        .tag_unions = input.tag_unions,
    };
}

fn checkedPipelineInvariant(comptime message: []const u8) noreturn {
    base.invariant("checked pipeline invariant violated: {s}", .{message});
}

test "LIR ownership policy survives shared consumer continuation without a cache" {
    for ([_]bool{ false, true }) |owned| {
        const producer: TargetConfig = .{ .owned_proc_signatures = owned };
        const policy = LirPolicy.fromTarget(producer);
        var consumer: TargetConfig = .{ .owned_proc_signatures = !owned };
        policy.applyTo(&consumer);
        try std.testing.expectEqual(owned, consumer.owned_proc_signatures);
    }
}

test "checked pipeline declarations are referenced" {
    std.testing.refAllDecls(@This());
}

/// Print the final LIR of every procedure whose debug name contains
/// `ROC_LIR_DUMP`, for reading what the passes actually produced. Selected at
/// compile time, so a compiler that does not read developer diagnostics
/// carries none of it.
const LirDump = if (!base.dev_diagnostics.available) struct {
    fn filter() ?[]const u8 {
        return null;
    }

    fn run(_: *const LirProgram.Result) Allocator.Error!void {}
} else struct {
    fn filter() ?[]const u8 {
        return base.dev_diagnostics.get(.lir_dump);
    }

    fn run(result: *const LirProgram.Result) Allocator.Error!void {
        const name_filter = filter() orelse return;
        const store = &result.store;
        const layouts = &result.layouts;
        for (0..store.procSpecCount()) |index| {
            const proc_id: LIR.LirProcSpecId = @fromBackingInt(@intCast(@as(u32, @intCast(index))));
            const name = store.procDebugName(proc_id);
            if (name_filter.len != 0) {
                const named = name orelse continue;
                if (std.mem.find(u8, named, name_filter) == null) continue;
            }
            var buffer: std.Io.Writer.Allocating = .init(store.allocator);
            defer buffer.deinit();
            DebugPrint.writeProc(store.allocator, store, layouts, proc_id, &buffer.writer) catch |err| switch (err) {
                error.OutOfMemory, error.WriteFailed => return error.OutOfMemory,
            };
            const proc = store.getProcSpecImmediate(proc_id);
            const fingerprint = DebugPrint.procFingerprint(store.allocator, store, layouts, proc_id) catch |err| switch (err) {
                error.OutOfMemory, error.WriteFailed => return error.OutOfMemory,
            };
            std.debug.print("=== LIR {s} (p{d}, identity={x}, fingerprint={x:0>16}, borrowed={x}, ret_borrowed={}, unique={}) ===\n{s}\n", .{ name orelse "<unnamed>", index, proc.identity.bytes, fingerprint, proc.rc_borrowed_params, proc.rc_ret_borrowed, proc.rc_ret_unique, buffer.written() });
        }
    }
};

test "runtime extraction consumes producer root positions and preserves their order" {
    const allocator = std.testing.allocator;
    var lowered = LoweredProgram{
        .lir_result = try LirProgram.Result.init(allocator, base.target.TargetUsize.native),
        .main_proc = null,
        .target_usize = base.target.TargetUsize.native,
        .runtime_value_schemas = RuntimeValueSchemaStore.init(allocator),
    };
    defer lowered.deinit();
    const local = try lowered.lir_result.store.addLocal(.{ .layout_idx = .zst });
    const ret = try lowered.lir_result.store.addCFStmt(.{ .ret = .{ .value = local } }, .test_fixture);
    for (0..3) |index| {
        const proc = try lowered.lir_result.store.addProcSpec(.{
            .name = lowered.lir_result.store.freshSyntheticSymbol(),
            .identity = LIR.ProcIdentity.forTest(1),
            .args = .empty(),
            .body = .some(ret),
            .ret_layout = .zst,
        }, .none);
        try lowered.lir_result.root_procs.append(allocator, proc);
        try lowered.lir_result.root_metadata.append(allocator, .{
            .order = @intCast(index),
            .kind = if (index == 0) .compile_time_constant else .runtime_entrypoint,
            .abi = .roc,
            .exposure = .private,
        });
    }
    try retainRuntimeRoots(&lowered, &.{ 2, 1 });
    try std.testing.expectEqual(@as(usize, 2), lowered.lir_result.store.procSpecCount());
    try std.testing.expectEqual(@as(u32, 2), lowered.lir_result.root_metadata.items[0].order);
    try std.testing.expectEqual(@as(u32, 1), lowered.lir_result.root_metadata.items[1].order);
    try std.testing.expectEqual(@as(u32, 1), @backingInt(lowered.lir_result.root_procs.items[0]));
    try std.testing.expectEqual(@as(u32, 0), @backingInt(lowered.lir_result.root_procs.items[1]));
    try std.testing.expectEqual(lowered.lir_result.root_procs.items[0], lowered.main_proc.?);
}

test "adopting completed compile-time values drops their initializers and identity" {
    const allocator = std.testing.allocator;
    var lowered = LoweredProgram{
        .lir_result = try LirProgram.Result.init(allocator, base.target.TargetUsize.native),
        .main_proc = null,
        .target_usize = base.target.TargetUsize.native,
        .runtime_value_schemas = RuntimeValueSchemaStore.init(allocator),
    };
    defer lowered.deinit();
    const local = try lowered.lir_result.store.addLocal(.{ .layout_idx = .zst });
    const ret = try lowered.lir_result.store.addCFStmt(.{ .ret = .{ .value = local } }, .test_fixture);
    var procs: [2]LIR.LirProcSpecId = undefined;
    for (&procs, 0..) |*proc, index| {
        proc.* = try lowered.lir_result.store.addProcSpec(.{
            .name = lowered.lir_result.store.freshSyntheticSymbol(),
            .identity = LIR.ProcIdentity.forTest(@intCast(index + 1)),
            .args = .empty(),
            .body = .some(ret),
            .ret_layout = .zst,
        }, .none);
    }
    // One runtime root, and one slot whose value the evaluation completed:
    // its initializer is the only reference to the second procedure.
    try lowered.lir_result.root_procs.append(allocator, procs[0]);
    try lowered.lir_result.root_metadata.append(allocator, .{
        .order = 0,
        .kind = .runtime_entrypoint,
        .abi = .roc,
        .exposure = .private,
    });
    const completed_slot: LIR.StaticDataId = @fromBackingInt(@intCast(lowered.lir_result.static_data_values.items.len));
    try lowered.lir_result.static_data_values.append(allocator, .{
        .initializer = .some(procs[1]),
        .layout_idx = .zst,
        .compile_time_root = .{
            .module = .{ .bytes = @splat(0) },
            .root = undefined, // Adoption reads the slot's initializer and role, never its checked-root identity.
            .const_locator = null,
            .role = .{ .failure_message = .{ .failed_field = 0, .message_field = 1, .failed_offset = 0, .message_offset = 0 } },
        },
    });
    const exports = try allocator.alloc(LirProgram.StaticDataExport, 1);
    exports[0] = .{
        .symbol_name = try allocator.dupe(u8, "roc__completed"),
        .value_id = completed_slot,
        .bytes = try allocator.alloc(u8, 0),
        .alignment = 1,
        .relocations = try allocator.alloc(LirProgram.StaticDataRelocation, 0),
    };
    lowered.frozen_static_data = .{ .allocator = allocator, .exports = exports };

    try completeComptimeValueSlots(&lowered);

    const slot = lowered.lir_result.static_data_values.items[0];
    try std.testing.expectEqual(@as(?LIR.LirProcSpecId, null), slot.initializer.get());
    try std.testing.expect(slot.compile_time_root == null);
    try std.testing.expectEqual(@as(usize, 1), lowered.lir_result.store.procSpecCount());
    try std.testing.expectEqual(@as(usize, 1), lowered.lir_result.root_procs.items.len);
    try std.testing.expectEqual(lowered.lir_result.root_procs.items[0], lowered.main_proc.?);
}

/// Specialization census diagnostic, enabled by setting `ROC_SPEC_CENSUS` in
/// the environment. Prints one tab-separated line per checked module, per
/// Monotype specialization record, and per final LIR procedure to stderr, so
/// the shape of a program's specialization set can be measured offline. Each
/// specialization line carries its callable kind, module kind and name,
/// procedure base and template ordinals, callable name, whether the declared
/// source type has type variables, whether the request type contains a
/// function type or an erased callable, and the request and solved type
/// digests. Never enabled by default; it only reads the finished stores, and a
/// compiler built without developer diagnostics carries none of it.
/// Print the procedures of every lowered LIR program (`ROC_PROC_CENSUS`):
/// one `proc-census: program` line per program, numbered in lowering order,
/// then one `proc-census:   proc` line per procedure with its debug name, so
/// procedures one compilation compiles in more than one program can be
/// counted. Selected at compile time, so a compiler that does not read
/// developer diagnostics carries none of it.
const ProcCensus = if (!base.dev_diagnostics.available) struct {
    fn enabled() bool {
        return false;
    }

    fn run(_: *const LirProgram.Result, _: SpecializationStrategy) void {}
} else struct {
    var programs: std.atomic.Value(u32) = .init(0);

    fn enabled() bool {
        return base.dev_diagnostics.isSet(.proc_census);
    }

    fn run(result: *const LirProgram.Result, strategy: SpecializationStrategy) void {
        if (!enabled()) return;
        const store = &result.store;
        const program = programs.fetchAdd(1, .monotonic);
        var with_body: usize = 0;
        for (0..store.procSpecCount()) |index| {
            if (store.getProcSpecImmediate(@fromBackingInt(@intCast(index))).body != .none) with_body += 1;
        }
        std.debug.print("proc-census: program {d} ({s}): {d} procedures, {d} roots\n", .{ program, @tagName(strategy), with_body, result.root_procs.items.len });
        for (0..store.procSpecCount()) |index| {
            const proc_id: LIR.LirProcSpecId = @fromBackingInt(@intCast(index));
            if (store.getProcSpecImmediate(proc_id).body == .none) continue;
            std.debug.print("proc-census:   {d} {s}\n", .{ program, store.procDebugName(proc_id) orelse "?" });
        }
    }
};

const SpecCensus = if (!base.dev_diagnostics.available) struct {
    fn enabled() bool {
        return false;
    }
    fn runMonotype(_: Allocator, _: CheckedModuleSet, _: *const postcheck.Monotype.Ast.Program) Allocator.Error!void {}
    fn runLifted(_: *const postcheck.MonotypeLifted.Ast.Program) void {}
    fn runLir(_: Allocator, _: *const LirProgram.Result) Allocator.Error!void {}
} else struct {
    const MonoAst = postcheck.Monotype.Ast;
    const MonoType = postcheck.Monotype.Type;

    fn enabled() bool {
        return base.dev_diagnostics.isSet(.spec_census);
    }

    fn runLifted(lifted: *const postcheck.MonotypeLifted.Ast.Program) void {
        std.debug.print("CENSUS_LIFTED\t{d}\t{d}\n", .{ lifted.fnCount(), lifted.exprCount() });
        // Bodies are appended in lowering order, so consecutive body ids
        // bound each function's expression count from above.
        for (0..lifted.fnCount()) |index| {
            const lifted_fn = lifted.getFn(@fromBackingInt(@intCast(@as(u32, @intCast(index)))));
            const body: usize = switch (lifted_fn.body) {
                .roc => |body| @backingInt(body),
                .hosted => 0,
            };
            const name = if (lifted.procDebugName(lifted_fn.symbol)) |id| lifted.names.exportNameText(id) else "?";
            std.debug.print("CENSUS_LIFTED_FN\t{d}\t{d}\t{s}\n", .{ index, body, name });
        }
    }

    const ModuleEnvPtr = @TypeOf(@as(*const checked.CheckedModuleArtifact, undefined).moduleEnvConst());

    const ModuleInfo = struct {
        key: [32]u8,
        name: []const u8,
        kind: []const u8,
        names: *const check.CheckedNames.NameStore,
        types: checked.CheckedTypeStoreView,
        templates: *const checked.CheckedProcedureTemplateTable,
        env: ModuleEnvPtr,
    };

    fn defName(info: *const ModuleInfo, proc_base: u32) []const u8 {
        const key = info.names.procBase(@fromBackingInt(@intCast(proc_base)));
        if (key.export_name.get()) |export_name| return info.names.exportNameText(export_name);
        const def_idx = key.source_def_idx.get() orelse return "?";
        const def = info.env.store.getDef(@fromBackingInt(@intCast(def_idx)));
        return switch (info.env.store.patternKind(def.pattern)) {
            inline .assign, .var_assign => |kind| info.env.getIdent(@field(info.env.store.patternView(def.pattern), @tagName(kind)).get(.ident)),
            .as,
            .applied_tag,
            .nominal,
            .nominal_external,
            .record_destructure,
            .list,
            .tuple,
            .num_literal,
            .small_dec_literal,
            .dec_literal,
            .frac_f32_literal,
            .frac_f64_literal,
            .num_from_numeral_literal,
            .str_literal,
            .str_interpolation,
            .underscore,
            .runtime_error,
            => "?pat",
            .deferred_import_ref => checkedPipelineInvariant("deferred import reference pattern reached LIR lowering"),
        };
    }

    fn collectModules(allocator: Allocator, modules: CheckedModuleSet) Allocator.Error![]ModuleInfo {
        var list = std.ArrayList(ModuleInfo).empty;
        errdefer list.deinit(allocator);
        const root = modules.root.module;
        try list.append(allocator, .{
            .key = root.key.bytes,
            .name = root.canonical_names.moduleNameText(root.module_identity.display_module_name),
            .kind = @tagName(root.module_identity.kind),
            .names = &root.canonical_names,
            .types = root.typesView(),
            .templates = &root.checked_procedure_templates,
            .env = root.moduleEnvConst(),
        });
        for (modules.imports) |imported| {
            try list.append(allocator, .{
                .key = imported.key.bytes,
                .name = imported.canonical_names.moduleNameText(imported.module_identity.display_module_name),
                .kind = @tagName(imported.module_identity.kind),
                .names = imported.canonical_names,
                .types = imported.checked_types,
                .templates = imported.checked_procedure_templates,
                .env = imported.module_env,
            });
        }
        for (modules.root.relation_modules) |relation| {
            try list.append(allocator, .{
                .key = relation.key.bytes,
                .name = relation.canonical_names.moduleNameText(relation.module_identity.display_module_name),
                .kind = @tagName(relation.module_identity.kind),
                .names = relation.canonical_names,
                .types = relation.checked_types,
                .templates = relation.checked_procedure_templates,
                .env = relation.module_env,
            });
        }
        return list.toOwnedSlice(allocator);
    }

    fn findModule(infos: []const ModuleInfo, key: [32]u8) ?*const ModuleInfo {
        for (infos) |*info| {
            if (std.mem.eql(u8, &info.key, &key)) return info;
        }
        return null;
    }

    fn checkedTypeHasVariable(allocator: Allocator, types: *const checked.CheckedTypeStoreView, root: checked.CheckedTypeId) Allocator.Error!bool {
        var visited = collections.DenseMap(checked.CheckedTypeId, void).init(allocator);
        defer visited.deinit();
        var stack = std.ArrayList(checked.CheckedTypeId).empty;
        defer stack.deinit(allocator);
        try stack.append(allocator, root);
        while (stack.pop()) |ty| {
            const gop = try visited.getOrPut(ty);
            if (gop.found_existing) continue;
            switch (types.payload(ty)) {
                .pending, .field_kind, .err, .empty_record, .empty_tag_union => {},
                .flex, .rigid => return true,
                .alias => |alias| {
                    try stack.append(allocator, alias.backing);
                    try stack.appendSlice(allocator, alias.args);
                },
                .record => |record| {
                    for (0..record.fields.len()) |field_index| {
                        const field = record.fields.get(field_index);
                        try stack.append(allocator, field.ty);
                    }
                    try stack.append(allocator, record.ext);
                },
                .tuple => |elems| try stack.appendSlice(allocator, elems),
                .nominal => |nominal| try stack.appendSlice(allocator, nominal.args),
                .function => |func| {
                    try stack.appendSlice(allocator, func.args);
                    try stack.append(allocator, func.ret);
                },
                .tag_union => |tag_union| {
                    for (0..tag_union.tags.len()) |tag_index| {
                        const tag = tag_union.tags.get(tag_index);
                        try stack.appendSlice(allocator, tag.args);
                    }
                    try stack.append(allocator, tag_union.ext);
                },
            }
        }
        return false;
    }

    const RequestShape = struct {
        has_fn: bool = false,
        has_erased: bool = false,
        /// A bare first-order function-typed parameter (a call-only
        /// candidate for demand-based specialization).
        fn_bare_param: bool = false,
        /// A function type anywhere in the result.
        fn_in_return: bool = false,
        /// A function type nested inside a data type of a parameter.
        fn_nested_in_data: bool = false,
        /// A bare function-typed parameter whose own signature mentions a
        /// function type.
        fn_higher_order: bool = false,

        fn classes(self: RequestShape) [4]u8 {
            return .{
                if (self.fn_bare_param) 'P' else '-',
                if (self.fn_in_return) 'R' else '-',
                if (self.fn_nested_in_data) 'D' else '-',
                if (self.fn_higher_order) 'H' else '-',
            };
        }
    };

    fn typeMentionsFn(allocator: Allocator, types: MonoType.Store.View, root: MonoType.TypeId) Allocator.Error!bool {
        var visited = collections.DenseMap(MonoType.TypeId, void).init(allocator);
        defer visited.deinit();
        var stack = std.ArrayList(MonoType.TypeId).empty;
        defer stack.deinit(allocator);
        try stack.append(allocator, root);
        while (stack.pop()) |ty| {
            const gop = try visited.getOrPut(ty);
            if (gop.found_existing) continue;
            switch (types.get(ty)) {
                .primitive, .zst, .hole => {},
                .erased, .func => return true,
                .named => |named| {
                    try stack.appendSlice(allocator, types.span(named.args));
                    if (named.backing.get()) |backing| try stack.append(allocator, backing.ty);
                },
                .record => |span| for (types.fieldSpan(span)) |field| try stack.append(allocator, field.ty),
                .tuple => |span| try stack.appendSlice(allocator, types.span(span)),
                .tag_union => |span| for (types.tagSpan(span)) |tag| try stack.appendSlice(allocator, types.span(tag.payloads)),
                .list, .box => |elem| try stack.append(allocator, elem),
            }
        }
        return false;
    }

    fn classifyRequestShape(allocator: Allocator, types: MonoType.Store.View, root: MonoType.TypeId, shape: *RequestShape) Allocator.Error!void {
        const func = switch (types.get(root)) {
            .func => |func| func,
            .primitive, .zst, .hole, .erased, .named, .record, .tuple, .tag_union, .list, .box => return,
        };
        for (types.span(func.args)) |arg| {
            switch (types.get(arg)) {
                .func => |inner| {
                    var higher = false;
                    for (types.span(inner.args)) |inner_arg| {
                        if (try typeMentionsFn(allocator, types, inner_arg)) higher = true;
                    }
                    if (try typeMentionsFn(allocator, types, inner.ret)) higher = true;
                    if (higher) shape.fn_higher_order = true else shape.fn_bare_param = true;
                },
                .erased => shape.fn_bare_param = true,
                .primitive, .zst, .hole, .named, .record, .tuple, .tag_union, .list, .box => {
                    if (try typeMentionsFn(allocator, types, arg)) shape.fn_nested_in_data = true;
                },
            }
        }
        if (try typeMentionsFn(allocator, types, func.ret)) shape.fn_in_return = true;
    }

    fn requestShape(allocator: Allocator, types: MonoType.Store.View, root: MonoType.TypeId) Allocator.Error!RequestShape {
        var shape: RequestShape = .{};
        var visited = collections.DenseMap(MonoType.TypeId, void).init(allocator);
        defer visited.deinit();
        var stack = std.ArrayList(MonoType.TypeId).empty;
        defer stack.deinit(allocator);
        switch (types.get(root)) {
            .func => |func| {
                try stack.appendSlice(allocator, types.span(func.args));
                try stack.append(allocator, func.ret);
            },
            .primitive,
            .zst,
            .hole,
            .erased,
            .named,
            .record,
            .tuple,
            .tag_union,
            .list,
            .box,
            => try stack.append(allocator, root),
        }
        while (stack.pop()) |ty| {
            const gop = try visited.getOrPut(ty);
            if (gop.found_existing) continue;
            switch (types.get(ty)) {
                .primitive, .zst, .hole => {},
                .erased => shape.has_erased = true,
                .func => |func| {
                    shape.has_fn = true;
                    try stack.appendSlice(allocator, types.span(func.args));
                    try stack.append(allocator, func.ret);
                },
                .named => |named| {
                    try stack.appendSlice(allocator, types.span(named.args));
                    if (named.backing.get()) |backing| try stack.append(allocator, backing.ty);
                },
                .record => |span| for (types.fieldSpan(span)) |field| try stack.append(allocator, field.ty),
                .tuple => |span| try stack.appendSlice(allocator, types.span(span)),
                .tag_union => |span| for (types.tagSpan(span)) |tag| try stack.appendSlice(allocator, types.span(tag.payloads)),
                .list, .box => |elem| try stack.append(allocator, elem),
            }
        }
        try classifyRequestShape(allocator, types, root, &shape);
        return shape;
    }

    /// Render a Monotype type as text for the census, depth-limited.
    fn renderType(w: *std.Io.Writer, allocator: Allocator, mono: *const MonoAst.Program, types: MonoType.Store.View, ty: MonoType.TypeId, depth: u32) std.Io.Writer.Error!void {
        if (depth > 6) {
            try w.writeAll("…");
            return;
        }
        switch (types.get(ty)) {
            .primitive => |p| try w.writeAll(@tagName(p)),
            .zst => try w.writeAll("zst"),
            .hole => try w.writeAll("hole"),
            .erased => try w.writeAll("erased"),
            .func => |func| {
                try w.writeAll("(");
                for (types.span(func.args), 0..) |arg, i| {
                    if (i != 0) try w.writeAll(", ");
                    try renderType(w, allocator, mono, types, arg, depth + 1);
                }
                try w.writeAll(" -> ");
                try renderType(w, allocator, mono, types, func.ret, depth + 1);
                try w.writeAll(")");
            },
            .named => |named| {
                try w.print("{s}#{x}", .{ mono.names.typeNameText(named.def.type_name), mono.names.moduleIdentityBytes(named.def.module)[0..3] });
                if (named.def.source_decl.get()) |decl| try w.print("@{d}", .{decl});
                try w.print("/{s}", .{@tagName(named.kind)});
                const args = types.span(named.args);
                if (args.len != 0) {
                    try w.writeAll("<");
                    for (args, 0..) |arg, i| {
                        if (i != 0) try w.writeAll(", ");
                        try renderType(w, allocator, mono, types, arg, depth + 1);
                    }
                    try w.writeAll(">");
                }
                if (named.backing.get()) |backing| {
                    try w.writeAll("{");
                    try renderType(w, allocator, mono, types, backing.ty, depth + 1);
                    try w.writeAll("}");
                }
            },
            .record => |span| {
                try w.writeAll("{");
                for (types.fieldSpan(span), 0..) |field, i| {
                    if (i != 0) try w.writeAll(", ");
                    try w.print("{s}: ", .{mono.names.recordFieldLabelText(field.name)});
                    try renderType(w, allocator, mono, types, field.ty, depth + 1);
                }
                try w.writeAll("}");
            },
            .tuple => |span| {
                try w.writeAll("(");
                for (types.span(span), 0..) |item, i| {
                    if (i != 0) try w.writeAll(", ");
                    try renderType(w, allocator, mono, types, item, depth + 1);
                }
                try w.writeAll(")");
            },
            .tag_union => |span| {
                try w.writeAll("[");
                for (types.tagSpan(span), 0..) |tag, i| {
                    if (i != 0) try w.writeAll(", ");
                    try w.writeAll(mono.names.tagLabelText(tag.name));
                    const payloads = types.span(tag.payloads);
                    if (payloads.len != 0) {
                        try w.writeAll("(");
                        for (payloads, 0..) |payload, j| {
                            if (j != 0) try w.writeAll(", ");
                            try renderType(w, allocator, mono, types, payload, depth + 1);
                        }
                        try w.writeAll(")");
                    }
                }
                try w.writeAll("]");
            },
            .list => |elem| {
                try w.writeAll("List(");
                try renderType(w, allocator, mono, types, elem, depth + 1);
                try w.writeAll(")");
            },
            .box => |elem| {
                try w.writeAll("Box(");
                try renderType(w, allocator, mono, types, elem, depth + 1);
                try w.writeAll(")");
            },
        }
    }

    fn runMonotype(allocator: Allocator, modules: CheckedModuleSet, mono: *const MonoAst.Program) Allocator.Error!void {
        const infos = try collectModules(allocator, modules);
        defer allocator.free(infos);
        for (infos) |info| {
            std.debug.print("CENSUS_MODULE\t{s}\t{s}\t{s}\n", .{ info.kind, info.name, std.fmt.bytesToHex(info.key, .lower)[0..16] });
        }
        const view = mono.view();
        for (view.specs, 0..) |spec, index| {
            var callable_kind: []const u8 = "generated";
            var callable_kind_is_template = false;
            var module_key: ?[32]u8 = null;
            var proc_base: u32 = 0;
            var sub: u32 = 0;
            switch (spec.identity.callable) {
                .proc_template => |template| {
                    callable_kind = "template";
                    callable_kind_is_template = true;
                    module_key = template.module.bytes;
                    proc_base = template.proc_base;
                    sub = template.template;
                },
                .nested_site => |nested| {
                    callable_kind = "nested";
                    module_key = nested.module.bytes;
                    proc_base = nested.owner_proc_base;
                    sub = nested.site;
                },
                .hosted => callable_kind = "hosted",
                .generated => callable_kind = "generated",
            }
            var module_kind: []const u8 = "?";
            var module_name: []const u8 = "?";
            var callable_name: []const u8 = "?";
            var poly: u8 = 2;
            if (module_key) |key| {
                if (findModule(infos, key)) |info| {
                    module_kind = info.kind;
                    module_name = info.name;
                    callable_name = defName(info, proc_base);
                    if (callable_kind_is_template and sub < info.templates.templates.items().len) {
                        const source_fn_ty = info.templates.templates.items()[sub].checked_fn_root;
                        if (info.types.containsId(source_fn_ty)) {
                            poly = if (try checkedTypeHasVariable(allocator, &info.types, source_fn_ty)) 1 else 0;
                        }
                    }
                }
            }
            const shape = try requestShape(allocator, view.types, spec.identity.request_fn_ty);
            var rendered: std.Io.Writer.Allocating = .init(allocator);
            defer rendered.deinit();
            renderType(&rendered.writer, allocator, mono, view.types, spec.identity.request_fn_ty, 0) catch return error.OutOfMemory;
            const req_hex = std.fmt.bytesToHex(spec.identity.request_fn_ty_digest.bytes, .lower);
            const solved_hex = std.fmt.bytesToHex(spec.solved_fn_ty_digest.bytes, .lower);
            std.debug.print("CENSUS_SPEC\t{d}\t{s}\t{s}\t{s}\t{d}\t{d}\t{s}\t{d}\t{d}\t{d}\t{s}\t{s}\t{s}\t{s}\n", .{
                index,
                callable_kind,
                module_kind,
                module_name,
                proc_base,
                sub,
                callable_name,
                poly,
                @intFromBool(shape.has_fn),
                @intFromBool(shape.has_erased),
                req_hex[0..16],
                solved_hex[0..16],
                @tagName(spec.status),
                &shape.classes(),
            });
            std.debug.print("CENSUS_REQ\t{s}\t{s}\t{s}\n", .{ callable_name, req_hex[0..16], rendered.written() });
        }
    }

    fn runLir(allocator: Allocator, result: *const LirProgram.Result) Allocator.Error!void {
        std.debug.print("CENSUS_STATIC\t{d}\t{d}\n", .{ result.static_data_values.items.len, result.const_plans.items.len });
        const store = &result.store;
        for (0..store.procSpecCount()) |index| {
            const proc_id: LIR.LirProcSpecId = @fromBackingInt(@intCast(@as(u32, @intCast(index))));
            const spec = store.getProcSpecImmediate(proc_id);
            const name = store.procDebugName(proc_id) orelse "?";
            if (spec.body == .none) {
                std.debug.print("CENSUS_PROC\t{d}\t{s}\t0\t0\t{s}\n", .{ index, name, if (spec.is_static_initializer) "nobody-init" else "nobody" });
                continue;
            }
            var buffer: std.Io.Writer.Allocating = .init(allocator);
            defer buffer.deinit();
            DebugPrint.writeProc(allocator, store, &result.layouts, proc_id, &buffer.writer) catch |err| switch (err) {
                error.OutOfMemory, error.WriteFailed => return error.OutOfMemory,
            };
            const text = buffer.written();
            var lines: usize = 0;
            for (text) |c| {
                if (c == '\n') lines += 1;
            }
            std.debug.print("CENSUS_PROC\t{d}\t{s}\t{d}\t{d}\t{s}\n", .{ index, name, text.len, lines, if (spec.is_static_initializer) "init" else "body" });
            if (lines <= 120) {
                std.debug.print("CENSUS_BODY\t{d}\n{s}\n", .{ index, text });
            }
            if (lines > 20000) {
                var shown: usize = 0;
                var start: usize = 0;
                for (text, 0..) |c, i| {
                    if (c == '\n') {
                        std.debug.print("CENSUS_HEAD\t{d}\t{s}\n", .{ index, text[start..i] });
                        start = i + 1;
                        shown += 1;
                        if (shown >= 80) break;
                    }
                }
            }
        }
    }
};
