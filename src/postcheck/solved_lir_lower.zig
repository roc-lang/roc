//! Direct Lambda Solved IR to LIR lowering.
//!
//! This lowerer keeps the Lambda Mono type and callable/procedure decisions, but
//! does not materialize a Lambda Mono expression, pattern, statement, or local
//! tree in release builds.

const std = @import("std");
const builtin = @import("builtin");
const base = @import("base");
const builtins = @import("builtins");
const can = @import("can");
const check = @import("check");
const collections = @import("collections");
const layout = @import("layout");
const host_boundary = layout.host_boundary_digest;
const Common = @import("common.zig");
const value_rules = @import("value_rules");
const AnyAll = collections.AnyAll;
const ComptimeScalarValues = @import("comptime_scalar_values.zig");
const CompletedErasedMembers = @import("completed_erased_members.zig").CompletedErasedMembers;
const match_tree = @import("match_tree.zig");
const Mono = @import("monotype/ast.zig");
const Lifted = @import("monotype_lifted/ast.zig");
const IrExport = @import("monotype_lifted/ir_export.zig");
const SolvedInline = @import("solved_inline.zig");
const proc_identity = @import("proc_identity.zig");
const Solved = @import("lambda_solved/ast.zig");
const SolvedType = @import("lambda_solved/type.zig");
const Instances = @import("lambda_solved/instances.zig");
const Env = Instances.Env;
const Ref = Instances.Ref;
const SpecFnId = Instances.SpecFnId;
const MonoType = @import("monotype/type.zig");
const Type = @import("lambda_mono/type.zig");
const RecordFields = @import("record_fields.zig");
const lir_core = @import("lir_core");
const LIR = lir_core.LIR;
const LirStore = lir_core.LirStore;
const LirProgram = lir_core.Program;
const RootMetadata = lir_core.RootMetadata.RootMetadata;
const CheckedArithmetic = lir_core.CheckedArithmetic;
const const_store = check.ConstStore;
const GuardedList = collections.GuardedList;
const Allocator = std.mem.Allocator;
const PatternRefutability = can.PatternRefutability;

const runtime_schemas = @import("runtime_schemas.zig");
pub const RuntimeRecordFieldSchema = runtime_schemas.RuntimeRecordFieldSchema;
pub const RuntimeRecordSchema = runtime_schemas.RuntimeRecordSchema;
pub const RuntimeTagSchema = runtime_schemas.RuntimeTagSchema;
pub const RuntimeTagUnionSchema = runtime_schemas.RuntimeTagUnionSchema;
pub const RuntimeSchemaStore = runtime_schemas.RuntimeSchemaStore;

/// LIR result plus runtime schemas emitted by direct LIR lowering.
pub const Output = struct {
    lir_result: LirProgram.Result,
    runtime_schemas: RuntimeSchemaStore,

    pub fn deinit(self: *Output) void {
        self.runtime_schemas.deinit();
        self.lir_result.deinit();
    }
};

/// Whether inline expects should materialize during lowering.
pub const InlineExpectMode = enum {
    run,
    omit,
};

/// Seed source used by the internal Dict implementation.
pub const DictSeedMode = enum {
    runtime,
    comptime_zero,
};

/// One evaluated root a consumer asks to have materialized, named by its
/// position in the producer's root plan and by the checked identity the
/// evaluation records it under.
pub const CompletedValueRequest = struct {
    root: u32,
    value: Common.ComptimeValueRoot,
};

/// One consumer's explicit share of a shared producer program.
///
/// `roots` names positions in the producer's root plan, in this consumer's
/// emitted order; the selected roots keep the producer's request metadata and
/// their position in it, so test-plan metadata and root order stay the
/// producer's. Null names the whole producer root plan in producer order,
/// which needs no list to say so. The manifest is applied before demand
/// discovery, so a consumer lowers exactly the closure of what it names and
/// nothing else.
pub const RootManifest = struct {
    roots: ?[]const u32 = null,
    /// Evaluated roots whose completed values this consumer materializes, by
    /// the producer root position each one names. The evaluation records
    /// each value into the slot its root declares, which is what a later
    /// consumer transcodes into its own representation.
    completed_values: []const CompletedValueRequest = &.{},
    /// Whether this consumer materializes the producer's layout and
    /// static-data requests.
    layout_requests: bool = true,
    /// Whether this consumer emits the producer's runtime value schemas.
    runtime_schema_requests: bool = true,
    /// Which of the producer's literal roots this consumer lowers. Only a
    /// consumer that evaluates compile-time roots runs them.
    literal_roots: LiteralRootShare = .all,
};

/// The producer literal roots one consumer lowers.
pub const LiteralRootShare = union(enum) {
    all,
    none,
    /// These, by producer id, in ascending order.
    only: []const Common.LiteralRootId,
};

/// Configuration for direct solved-to-LIR lowering.
pub const Options = struct {
    /// Give site-named procedures a stable code identity.
    site_code_keys: bool = false,
    /// Non-owning runtime bytes before the entrypoint's typed capture.
    erased_capture_prefix: u32 = 0,
    inline_plan: SolvedInline.Plan = .{},
    /// Reuse checking workers for prepared procedure-body lowering.
    post_check_executor: ?base.post_check_task_executor.Executor = null,
    /// Whether inline `expect` is lowered into runtime statements. Compile-time
    /// finalization and tests leave this enabled; optimized runtime builds omit
    /// inline expects before LIR reaches any backend.
    inline_expects: InlineExpectMode = .run,
    /// Allow `List.map` to reuse a unique input list's allocation for its
    /// output when the input and output element layouts are interchangeable.
    /// When disabled, `list_map_can_reuse` lowers to a constant 0 and the
    /// in-place branch of `List.map` is dropped before it reaches LIR.
    list_in_place_map: bool = false,
    /// Compile-time evaluation must use deterministic seed zero. Runtime
    /// lowering retains the process-randomized seed operation.
    dict_seed_mode: DictSeedMode = .runtime,
    /// Record each platform entrypoint's host boundary digest.
    host_boundary_digests: bool = false,
    /// Build ConstStore materialization plans for requested layouts.
    /// Static-data exports require this; layout-only consumers such as glue do not.
    layout_request_const_plans: bool = true,
    /// Optional command-level test-plan metadata keyed by checked root order.
    test_plan_metadata: []const Common.RootTestPlanMetadata = &.{},
    /// Completed compile-time scalar roots, lowered as literals instead of
    /// slot reads so the LIR passes see the constants. Only a continuation
    /// lowered after the host program completed can supply them.
    completed_scalar_values: ?*const ComptimeScalarValues.CompletedScalarValues = null,
    /// The erased callables the completed values this consumer reads hold.
    /// An erased callable plan compiles a member only when this program
    /// creates it or a completed value holds it.
    completed_erased_members: ?*const CompletedErasedMembers = null,
    /// Optional deterministic task counts for parallel solved-LIR lowering.
    /// `run` resets this destination before doing any work.
    parallel_metrics: ?*ParallelMetrics = null,
    /// This consumer's explicit share of the producer's roots and requests.
    /// `null` lowers the whole producer program.
    root_manifest: ?RootManifest = null,
};

/// Scheduling outcomes for solved-LIR body shards. These counts deliberately
/// exclude elapsed time so tests and diagnostics do not depend on OS scheduling.
/// Serial lowering leaves every field zero. After a successful parallel run,
/// `tasks_submitted == tasks_committed` and
/// `tasks_submitted == workspace_initializations + workspace_reuses`.
pub const ParallelMetrics = struct {
    task_waves: u64 = 0,
    tasks_submitted: u64 = 0,
    tasks_committed: u64 = 0,
    workspace_initializations: u64 = 0,
    workspace_reuses: u64 = 0,
    worker_string_entries_committed: u64 = 0,
    worker_inline_scopes_committed: u64 = 0,
    worker_capturing_tasks_committed: u64 = 0,
    worker_return_reuse_tasks_committed: u64 = 0,
    worker_erased_tasks_committed: u64 = 0,
    worker_indirect_call_tasks_committed: u64 = 0,
    worker_match_tasks_committed: u64 = 0,
    worker_literal_tasks_committed: u64 = 0,
    worker_loop_tasks_committed: u64 = 0,
    /// Bodies of functions lowered at a further lambda-set instance of their
    /// group (design.md "Lambda Set Instances").
    worker_instance_tasks_committed: u64 = 0,
};

/// Lower Lambda Solved directly into LIR, consuming the solved program.
pub fn run(
    allocator: std.mem.Allocator,
    target_usize: base.target.TargetUsize,
    solved: Solved.Program,
    options: Options,
) Common.LowerError!Output {
    var owned = solved;
    defer owned.deinit();
    return runBorrowed(allocator, target_usize, &owned, options);
}

/// Lower one consumer's share of a borrowed solved program.
///
/// The solved program is the producer's identity domain: no consumer changes
/// a decision recorded in it, so several consumers lower from one program
/// without copying it and without re-running any producer stage. The caller
/// owns it and must keep it alive for the whole call. The borrow is mutable
/// only because the producer's type store memoizes the digests read here.
pub fn runBorrowed(
    allocator: std.mem.Allocator,
    target_usize: base.target.TargetUsize,
    solved: *Solved.Program,
    options: Options,
) Common.LowerError!Output {
    if (options.parallel_metrics) |metrics| metrics.* = .{};

    const source_digests = try allocator.alloc(?proc_identity.Identity, solved.lifted.fnCount());
    defer allocator.free(source_digests);
    const layout_keyed_source_digests = try allocator.alloc(?proc_identity.Identity, solved.lifted.fnCount());
    defer allocator.free(layout_keyed_source_digests);
    for (source_digests, layout_keyed_source_digests, 0..) |*digest, *layout_keyed, index| {
        const fn_id: Lifted.FnId = @fromBackingInt(@as(u32, @intCast(index)));
        digest.* = try solved.lifted.fnSourceDigest(fn_id);
        layout_keyed.* = solved.lifted.fnLayoutKeyedSourceDigest(fn_id);
    }

    var lowerer = try Lowerer.init(allocator, target_usize, solved, options);
    errdefer lowerer.deinit();
    var lambda_set_export: IrExport.LambdaSetExport = .{};
    defer lambda_set_export.deinit();
    if (IrExport.LambdaSetExport.enabled()) lowerer.lambda_set_export = &lambda_set_export;
    lowerer.source_digests = source_digests;
    lowerer.layout_keyed_source_digests = layout_keyed_source_digests;

    try lowerer.result.store.setSourceFiles(solved.lifted.sourceFiles());
    try lowerer.result.setLoweringModules(solved.lifted.loweringModules());
    try lowerer.prepareExpectSites();
    try lowerer.indexSourceFns();
    try lowerer.lowerInlineScopes();
    try lowerer.lower();
    try lowerer.bindRoots();
    try lowerer.lowerReachableFns();
    try lowerer.markStableSignatures();
    try lowerer.keepReachedErasedMembers();
    try lowerer.writeRuntimeSchemas();
    lowerer.result.finishExpectSites();
    if (lowerer.lambda_set_export) |sets| try sets.flush(allocator, &solved.lifted);
    verifyNoCaptureFreePacks(&lowerer.result.store);
    return lowerer.finish();
}

/// Every capture-free erased callable is a read of its static callable
/// (`Lowerer.staticCallableRead`); none is packed at runtime.
fn verifyNoCaptureFreePacks(store: *const LirStore) void {
    if (builtin.mode != .debug) return;
    for (store.getCFStmts()) |stmt| {
        if (stmt != .assign_packed_erased_fn) continue;
        if (store.stmtRow(stmt.assign_packed_erased_fn.data).capture == .none) {
            Common.invariant("a capture-free erased callable was packed at runtime instead of read from static data");
        }
    }
}

/// Whether this consumer runs a test: whether a root it lowers carries
/// test-plan metadata. Only a consumer that runs tests observes expects. One
/// that shares a test program's producer for other roots, as compile-time
/// evaluation does, runs them as ordinary expects.
fn consumerRunsTests(
    allocator: std.mem.Allocator,
    produced_root_count: usize,
    options: Options,
) std.mem.Allocator.Error!bool {
    if (options.test_plan_metadata.len == 0) return false;
    const manifest = options.root_manifest orelse return true;
    const selected = manifest.roots orelse return true;
    var tested = try std.DynamicBitSetUnmanaged.initEmpty(allocator, produced_root_count);
    defer tested.deinit(allocator);
    for (options.test_plan_metadata) |metadata| tested.set(metadata.request_index);
    for (selected) |position| {
        if (tested.isSet(position)) return true;
    }
    return false;
}

const CaptureAbi = enum {
    finite,
    erased,
};

const CaptureSpanSource = enum {
    solved,
    own,
};

const CaptureSpanId = struct {
    source: CaptureSpanSource,
    start: u32,
    len: u32,
    /// The instance the captures' types read under.
    env: Env,

    fn fromSolved(span: SolvedType.Span, env: Env) CaptureSpanId {
        return .{ .source = .solved, .start = span.start, .len = span.len, .env = env };
    }

    fn fromOwn(start: u32, len: u32, env: Env) CaptureSpanId {
        return .{ .source = .own, .start = start, .len = len, .env = env };
    }
};

/// A capture span not computed yet, or the span: all zeros is absent.
const OptionalCaptureSpanId = collections.OptionalStruct(CaptureSpanId, "start");

/// Marks a compile-time site column slot whose LIR site is not added yet.
const ComptimeSiteMap = collections.OptionalIndexColumn(LIR.ComptimeSiteId);
const FieldUpdateColumn = collections.OptionalIndexColumn(Lifted.ExprId);

/// A capture span identifies its captures structurally (source, start and
/// length) rather than as a dense index, so it is a hashable key.
const CaptureSpanKey = CaptureSpanId;

const ErasedReturnReuse = union(enum) {
    none,
    erased_callable: ?Type.TypeId,

    fn enabled(self: ErasedReturnReuse) bool {
        return switch (self) {
            .none => false,
            .erased_callable => true,
        };
    }
};

/// Type-derived demand for reusing one erased-callable allocation somewhere
/// in a procedure result. Record and tuple children are simultaneous, while
/// tag variants are alternatives; `.single_slot` therefore means every
/// runtime result contains at most one demanded slot and at least one variant
/// contains exactly one.
const ErasedResultDemand = enum {
    none,
    single_slot,
    ambiguous,
};

/// Ownership provenance recorded at the point where lowering emits a local
/// definition. `.alias` is reserved for representation-transparent edges
/// whose source and target denote the same refcounted allocation.
const ErasedOwnerState = union(enum) {
    pending,
    root,
    alias: LIR.LocalId,
    ambiguous,
};

const ErasedCallOwnerUse = struct {
    stmt: LIR.CFStmtId,
    closure: LIR.LocalId,
};

fn mergeSimultaneousErasedResultDemand(
    lhs: ErasedResultDemand,
    rhs: ErasedResultDemand,
) ErasedResultDemand {
    if (lhs == .ambiguous or rhs == .ambiguous) return .ambiguous;
    if (lhs == .single_slot and rhs == .single_slot) return .ambiguous;
    if (lhs == .single_slot or rhs == .single_slot) return .single_slot;
    return .none;
}

const FnSpec = struct {
    source: Lifted.FnId,
    /// The instance of `source`'s group whose body this specialization
    /// lowers.
    env: Env,
    solved_fn_ty: Ref,
    abi: CaptureAbi,
    captures: CaptureSpanId,
    capture_ty: collections.OptionalId(Type.TypeId),
    /// Optional erased-callable destination threaded through an internal
    /// finite proc. The payload records the capture type already resident in
    /// that destination; `null` means an enabled destination with no captures.
    return_reuse: ErasedReturnReuse,
};

comptime {
    std.debug.assert(@sizeOf(FnSpec) == 52);
}

const FnSpecContext = struct {
    pub fn hash(_: FnSpecContext, spec: FnSpec) u64 {
        var hasher = std.hash.Wyhash.init(0);
        std.hash.autoHash(&hasher, @backingInt(spec.source));
        std.hash.autoHash(&hasher, @backingInt(spec.env));
        std.hash.autoHash(&hasher, @backingInt(spec.solved_fn_ty.ty));
        std.hash.autoHash(&hasher, @backingInt(spec.solved_fn_ty.env));
        std.hash.autoHash(&hasher, spec.abi);
        std.hash.autoHash(&hasher, spec.captures.source);
        std.hash.autoHash(&hasher, spec.captures.start);
        std.hash.autoHash(&hasher, spec.captures.len);
        std.hash.autoHash(&hasher, @backingInt(spec.captures.env));
        std.hash.autoHash(&hasher, @backingInt(spec.capture_ty));
        switch (spec.return_reuse) {
            .none => std.hash.autoHash(&hasher, @as(u8, 0)),
            .erased_callable => |capture_ty| {
                std.hash.autoHash(&hasher, @as(u8, 1));
                std.hash.autoHash(&hasher, capture_ty != null);
                if (capture_ty) |ty| std.hash.autoHash(&hasher, @backingInt(ty));
            },
        }
        return hasher.final();
    }

    pub fn eql(_: FnSpecContext, lhs: FnSpec, rhs: FnSpec) bool {
        return lhs.source == rhs.source and
            lhs.env == rhs.env and
            std.meta.eql(lhs.solved_fn_ty, rhs.solved_fn_ty) and
            lhs.abi == rhs.abi and
            std.meta.eql(lhs.captures, rhs.captures) and
            lhs.capture_ty == rhs.capture_ty and
            std.meta.eql(lhs.return_reuse, rhs.return_reuse);
    }
};

const FnEntry = struct {
    spec: FnSpec,
    symbol: Common.Symbol,
    args: Type.Span,
    ret: Type.TypeId,
    capture_arg_ty: collections.OptionalId(Type.TypeId),
    proc: collections.OptionalId(LIR.LirProcSpecId),
    /// The specialization whose reach-queue entry lowers `proc`'s body.
    /// Specializations that render to one procedure identity share one proc,
    /// and exactly one of them owns its lowering.
    proc_owner: collections.OptionalId(Type.FnId) = .none,
    /// The shared procedure body is queued independently of which exact
    /// specializations are referenced by emitted calls or constant metadata.
    body_queued: bool = false,
    worker_admissible: ?bool = null,
};

comptime {
    std.debug.assert(@sizeOf(FnEntry) == 84);
}

const LoweredFnBody = struct {
    body: LIR.CFStmtId,
    frame_locals: LIR.LocalSpan,
    stack_probe: LIR.StackProbe,
    tail_calls: ?LIR.TailCalls,
    shapes: LIR.ProcShapes,
};

const WorkerBodyFeatures = struct {
    indirect_call: bool = false,
    match_: bool = false,
    literal: bool = false,
    loop: bool = false,
};

const CompletedFnBodyShard = struct {
    allocator: std.mem.Allocator,
    worker_id: usize,
    fn_id: Type.FnId,
    proc: LIR.LirProcSpecId,
    store: LirStore,
    prefix: LirStore.BodyPrefix,
    body: LIR.CFStmtId,
    frame_locals: LIR.LocalSpan,
    stack_probe: LIR.StackProbe,
    tail_calls: ?LIR.TailCalls,
    shapes: LIR.ProcShapes,
    join_point_count: u32,
    features: WorkerBodyFeatures,
    discovered_fns: []Type.FnId,
    folded_map_matches: []Lifted.FoldedMatch,

    fn deinit(self: *CompletedFnBodyShard) void {
        self.allocator.free(self.folded_map_matches);
        self.allocator.free(self.discovered_fns);
        self.store.deinit();
        self.* = undefined;
    }
};

const FnBodyTaskContext = struct {
    coordinator: *Lowerer,
    fn_id: Type.FnId,
    shard: ?CompletedFnBodyShard = null,
    workspace_initialized: bool = false,
    workspace_reused: bool = false,
    failed: bool = false,
    completed: bool = false,
};

const RootEntry = struct {
    fn_id: Type.FnId,
    request: check.CheckedModule.RootRequest,
    /// See `Lifted.Root.owner`.
    owner: Common.LoweringModuleId,
    /// Position of this root in the producer's root plan. A consumer that
    /// lowers a subset keeps the producer's positions, which is what
    /// command-level root metadata is keyed by.
    request_index: u32,
};

/// A literal root this consumer lowers, with its producer id.
const LiteralRootEntry = struct {
    id: Common.LiteralRootId,
    fn_id: Type.FnId,
    module: check.CheckedModule.ModuleId,
    site: Common.LiteralRejectionSite,
};

const LayoutRequest = struct {
    checked_type: check.CheckedModule.CheckedTypeId,
    ty: Type.TypeId,
    initializer: collections.OptionalId(Type.FnId),
    const_locator: ?check.CheckedModule.ConstLocator,
};

comptime {
    if (@sizeOf(usize) == 8) std.debug.assert(@sizeOf(LayoutRequest) == 68);
}

/// A static-data candidate demanded at one lowered type and layout. The
/// same candidate is demanded at a different type under each instance whose
/// representation of it differs (a lambda set's members, for one), and a
/// recursive type is laid out differently at a nested occurrence than at its
/// root, so both are part of the demand.
const StaticInitializerRequest = struct {
    static_data: Common.StaticDataId,
    ty: Type.TypeId,
    layout_idx: layout.Idx,
};

/// Bucket key for a static-data candidate's slots. Representation-equivalent
/// types share a `RepresentationShape`, so a slot that can serve a demand is
/// in the demand's bucket; `representationTypesEquivalent` decides which one
/// does. One layout can serve distinct representations, such as two lambda
/// sets of the same size whose members differ, so a layout alone cannot
/// decide.
const StaticInitializerKey = struct {
    static_data: Common.StaticDataId,
    layout_idx: layout.Idx,
    shape: Lowerer.RepresentationShape,
};

/// The slot holding one static-data candidate at one representation, and
/// the type it was committed at.
const StaticInitializerSlot = struct {
    ty: Type.TypeId,
    slot: LIR.StaticDataId,
};

const ComptimeValueRequest = struct {
    module: check.CheckedModule.ModuleId,
    root: LIR.ComptimeProducer,
    ty: Type.TypeId,
    layout_idx: layout.Idx,
};

/// An evaluated root's producer identity together with the concrete
/// representation it is demanded at. Stage-local type ids are not identity:
/// two of them can denote one concrete type, and one layout can serve
/// distinct types, so neither is what decides whether two demands are the
/// same demand. The structural digest selects the candidate and exact
/// representation equivalence confirms it.
const ComptimeRootKey = struct {
    module: check.CheckedModule.ModuleId,
    root: LIR.ComptimeProducer,
    ty: check.CanonicalNames.TypeDigest,
};

/// The slot holding one root's completed value, and the exact type it was
/// committed at.
const ComptimeRootSlot = struct {
    ty: Type.TypeId,
    slot: LIR.StaticDataId,
};

const StaticInitializerEntry = struct {
    expr: Lifted.ExprId,
    /// The instance the expression's types read under.
    env: Env,
    ty: Type.TypeId,
    proc: LIR.LirProcSpecId,
};

const RuntimeSchemaRequest = struct {
    def: MonoType.TypeDef,
    ty: Type.TypeId,
};

const CaptureSource = union(enum) {
    record: LIR.LocalId,
};

const CaptureBinding = struct {
    source: CaptureSource,
    record_ty: Type.TypeId,
    symbol: Common.Symbol,
    ty: Type.TypeId,
    storage_ty: Type.TypeId,
};

const TypedLiftedLocal = struct {
    local: Lifted.LocalId,
    ty: Type.TypeId,
};

/// A map over a pair key whose `primary` field is a dense id that rarely
/// pairs with more than one value of the key's other fields. The primary id
/// indexes a dense column of chain heads, and each chain threads that id's
/// entries through one shared node list, so a lookup reads a column slot and
/// walks a chain of a few nodes, and clearing is proportional to the live
/// entries.
fn DenseChainMap(comptime Key: type, comptime primary: []const u8, comptime V: type) type {
    return struct {
        const Self = @This();
        const Primary = @FieldType(Key, primary);
        /// The node after this one in its chain, absent at the chain's end.
        const Node = struct { key: Key, value: V, next: collections.OptionalU32 };

        heads: collections.DenseMap(Primary, u32),
        nodes: std.ArrayList(Node) = .empty,

        fn init(allocator: std.mem.Allocator) Self {
            return .{ .heads = collections.DenseMap(Primary, u32).init(allocator) };
        }

        fn deinit(self: *Self) void {
            self.nodes.deinit(self.heads.allocator);
            self.heads.deinit();
        }

        fn clearRetainingCapacity(self: *Self) void {
            self.heads.clearRetainingCapacity();
            self.nodes.clearRetainingCapacity();
        }

        fn find(self: *const Self, key: Key) ?u32 {
            var link: collections.OptionalU32 = .some(self.heads.get(@field(key, primary)) orelse return null);
            while (link.get()) |index| {
                const node = self.nodes.items[index];
                if (std.meta.eql(node.key, key)) return index;
                link = node.next;
            }
            return null;
        }

        fn get(self: *const Self, key: Key) ?V {
            const index = self.find(key) orelse return null;
            return self.nodes.items[index].value;
        }

        fn contains(self: *const Self, key: Key) bool {
            return self.find(key) != null;
        }

        fn put(self: *Self, key: Key, value: V) std.mem.Allocator.Error!void {
            if (self.find(key)) |index| {
                self.nodes.items[index].value = value;
                return;
            }
            // A later entry's `next` stores this index plus one.
            if (std.math.cast(u32, self.nodes.items.len + 1) == null) return error.OutOfMemory;
            try self.nodes.ensureUnusedCapacity(self.heads.allocator, 1);
            const head = try self.heads.getOrPut(@field(key, primary));
            const index: u32 = @intCast(self.nodes.items.len);
            self.nodes.appendAssumeCapacity(.{
                .key = key,
                .value = value,
                .next = if (head.found_existing) .some(head.value_ptr.*) else .none,
            });
            head.value_ptr.* = index;
        }
    };
}

const TypedLocalMap = DenseChainMap(TypedLiftedLocal, "local", LIR.LocalId);

const EquivalentNamedLayout = struct {
    ty: Type.TypeId,
    layout_idx: layout.Idx,
};

/// Non-recursive fields that every representation-equivalent named type shares.
/// Bucketing on these avoids probing unrelated layouts while the existing deep
/// comparison remains the authority for arguments, backings, and recursive types.
const NamedRepresentationKey = struct {
    kind: MonoType.NamedKind,
    named_type_module: [32]u8,
    def_module: Type.names.ModuleIdentityId,
    source_decl: ?u32,
    type_name_if_undeclared: ?Type.names.TypeNameId,
    builtin_owner: ?check.StaticDispatchRegistry.BuiltinOwner,
    args_len: u32,
    has_backing: bool,
    backing_use: ?MonoType.BackingUse,
    backing_authority: ?MonoType.BackingAuthority,
};

/// A named layout bucket: the shallow key plus the type's
/// `RepresentationShape`, which every representation-equivalent type shares.
/// Splitting buckets by shape keeps instantiations of one named type at many
/// different arguments from all scanning each other.
const NamedLayoutBucket = struct {
    named: NamedRepresentationKey,
    shape: Lowerer.RepresentationShape,
};

const NamedLayoutBucketContext = struct {
    pub fn hash(_: NamedLayoutBucketContext, key: NamedLayoutBucket) u64 {
        var hasher = std.hash.Wyhash.init(NamedRepresentationKeyContext.hash(.{}, key.named));
        std.hash.autoHash(&hasher, key.shape);
        return hasher.final();
    }

    pub fn eql(_: NamedLayoutBucketContext, lhs: NamedLayoutBucket, rhs: NamedLayoutBucket) bool {
        return NamedRepresentationKeyContext.eql(.{}, lhs.named, rhs.named) and
            std.meta.eql(lhs.shape, rhs.shape);
    }
};

const NamedRepresentationKeyContext = struct {
    // Bucket selector only: the bucket holds a candidate list and
    // `representationTypesEquivalent` decides reuse, so a collision on these
    // package-controlled module bytes costs a longer scan, never a shared layout.
    pub fn hash(_: NamedRepresentationKeyContext, key: NamedRepresentationKey) u64 {
        var hasher = std.hash.Wyhash.init(0);
        std.hash.autoHash(&hasher, key.kind);
        std.hash.autoHash(&hasher, key.named_type_module);
        std.hash.autoHash(&hasher, key.def_module);
        std.hash.autoHash(&hasher, key.source_decl);
        std.hash.autoHash(&hasher, key.type_name_if_undeclared);
        std.hash.autoHash(&hasher, key.builtin_owner);
        std.hash.autoHash(&hasher, key.args_len);
        std.hash.autoHash(&hasher, key.has_backing);
        std.hash.autoHash(&hasher, key.backing_use);
        std.hash.autoHash(&hasher, key.backing_authority);
        return hasher.final();
    }

    pub fn eql(_: NamedRepresentationKeyContext, lhs: NamedRepresentationKey, rhs: NamedRepresentationKey) bool {
        return lhs.kind == rhs.kind and
            std.mem.eql(u8, &lhs.named_type_module, &rhs.named_type_module) and
            lhs.def_module == rhs.def_module and
            lhs.source_decl == rhs.source_decl and
            lhs.type_name_if_undeclared == rhs.type_name_if_undeclared and
            lhs.builtin_owner == rhs.builtin_owner and
            lhs.args_len == rhs.args_len and
            lhs.has_backing == rhs.has_backing and
            lhs.backing_use == rhs.backing_use and
            lhs.backing_authority == rhs.backing_authority;
    }
};

/// Identity of a packed literal's bytes. A literal viewing a shared
/// allocation is named by its own backing's position in that allocation, so
/// views with distinct backings stay distinct and views of one backing share
/// a conversion; any other literal is named by its id.
const PackedLiteralKey = struct {
    shared_backing: ?[*]const u8,
    literal: ?Mono.StringLiteralId,
    offset: u32,
    byte_len: u32,
    element: layout.Idx,
    len: u32,
};

/// Provenance of the construct a lowering function emits statements for.
/// Every statement-emitting lowering function receives it explicitly from its
/// caller; the store keeps no ambient provenance.
const LowerSite = struct {
    loc: base.SourceLoc,
    region: base.Region,
    inline_scope: LIR.InlineScopeId,
    /// Inline scope under which the lifted inline scopes of nested nodes are
    /// rebased: `.none` in a procedure body, the known-call scope inside an
    /// inlined callee body.
    outer: LIR.InlineScopeId,
    mode: Mode,
    /// The function, at its instance, whose body this construct belongs to:
    /// the procedure being lowered, or the callee of the inlined call around
    /// it. It owns the calls lowered here, which decides whether a
    /// source-single-use callee is inlined (`SolvedInline.Plan.bodyForCall`).
    owner: ?SpecFnId = null,

    const Mode = enum {
        /// Lowering a user-written construct.
        source,
        /// Expanding compiler-derived code (structural equality, hashing)
        /// demanded by the construct at `loc`/`region`.
        derived,
    };

    fn withKind(self: LowerSite, kind: LIR.OriginKind) LIR.StmtOrigin {
        return .{ .loc = self.loc, .region = self.region, .inline_scope = self.inline_scope, .kind = kind };
    }

    /// Origin of a statement that directly lowers this construct.
    fn source(self: LowerSite) LIR.StmtOrigin {
        return self.withKind(switch (self.mode) {
            .source => .source,
            .derived => .derived,
        });
    }

    /// Origin of control-flow or representation glue introduced to realize
    /// this construct.
    fn glue(self: LowerSite) LIR.StmtOrigin {
        return self.withKind(switch (self.mode) {
            .source => .lowering_glue,
            .derived => .derived,
        });
    }

    /// Origin of procedure scaffolding requested by this construct.
    fn scaffold(self: LowerSite) LIR.StmtOrigin {
        return self.withKind(.scaffold);
    }

    /// This site as the requester of derived code.
    fn derived(self: LowerSite) LowerSite {
        var result = self;
        result.mode = .derived;
        return result;
    }
};

/// Access-path expression types, by expression and the instance its body is
/// read under.
const ExprContextTys = struct {
    allocator: std.mem.Allocator,
    global: collections.DenseMap(Lifted.ExprId, Type.TypeId),
    instances: std.AutoHashMapUnmanaged(Key, Type.TypeId) = .empty,

    const Key = struct { expr: Lifted.ExprId, env: Env };

    fn init(allocator: std.mem.Allocator) ExprContextTys {
        return .{ .allocator = allocator, .global = collections.DenseMap(Lifted.ExprId, Type.TypeId).init(allocator) };
    }

    fn deinit(self: *ExprContextTys) void {
        self.global.deinit();
        self.instances.deinit(self.allocator);
    }

    fn get(self: *const ExprContextTys, expr: Lifted.ExprId, env: Env) ?Type.TypeId {
        if (env == .global) return self.global.get(expr);
        return self.instances.get(.{ .expr = expr, .env = env });
    }

    fn put(self: *ExprContextTys, expr: Lifted.ExprId, env: Env, ty: Type.TypeId) std.mem.Allocator.Error!void {
        if (env == .global) return self.global.put(expr, ty);
        try self.instances.put(self.allocator, .{ .expr = expr, .env = env }, ty);
    }
};

const Lowerer = struct {
    /// Where value calls record their callable variants, when
    /// `ROC_LAMBDA_SET_EXPORT` is set. Shared with every body worker.
    lambda_set_export: ?*IrExport.LambdaSetExport = null,
    allocator: std.mem.Allocator,
    solved: *const Solved.Program,
    solved_types: SolvedType.Store.View,
    /// Checked source digest per lifted function, borrowed for the whole
    /// lowering; see `proc_identity.Renderer`.
    source_digests: []const ?proc_identity.Identity = &.{},
    /// `Lifted.Program.fnLayoutKeyedSourceDigest` per lifted function,
    /// borrowed for the whole lowering; see `layoutKeyedIdentity`.
    layout_keyed_source_digests: []const ?proc_identity.Identity = &.{},
    post_check_executor: ?base.post_check_task_executor.Executor,
    types: Type.Store,
    result: LirProgram.Result,
    runtime_schemas: RuntimeSchemaStore,
    /// Each lowered solved type: in the global environment by its root, and
    /// in a further instance by its resolved reference.
    type_map: collections.DenseMap(SolvedType.TypeVarId, Type.TypeId),
    instance_type_map: std.AutoHashMapUnmanaged(Ref, Type.TypeId) = .empty,
    /// The instance the lifted body being lowered reads its types under: the
    /// instance of the function whose body it is, switched around an inlined
    /// callee's body.
    type_env: Env = .global,
    fn_specs: std.ArrayList(FnSpec),
    fn_entries: std.ArrayList(FnEntry),
    fn_spec_map: std.HashMap(FnSpec, Type.FnId, FnSpecContext, std.hash_map.default_max_load_percentage),
    /// The specialization that interned each procedure identity and owns its
    /// body lowering. Distinct Lambda Mono specializations that render the
    /// same identity are the same procedure and share the owner's proc.
    procs_by_identity: std.AutoHashMap(LIR.ProcIdentity, Type.FnId),
    fn_written: std.ArrayList(bool),
    /// Exact specializations demanded by emitted references, independently
    /// of the representative chosen to lower a shared procedure body.
    fn_reachable: std.ArrayList(bool),
    fn_reach_queue: std.ArrayList(Type.FnId),
    inline_plan: SolvedInline.Plan,
    inline_scope_rebases: InlineScopeRebases,
    inline_expects: InlineExpectMode,
    observe_expects: bool,
    list_in_place_map: bool,
    dict_seed_mode: DictSeedMode,
    completed_scalar_values: ?*const ComptimeScalarValues.CompletedScalarValues,
    completed_erased_members: ?*const CompletedErasedMembers,
    host_boundary_digests: bool,
    site_code_keys: bool,
    erased_capture_prefix: u32,
    /// This consumer's explicit share of the producer's roots and requests.
    root_manifest: ?RootManifest,
    /// Drain positions, kept across calls so a second drain resumes.
    fn_queue_index: usize,
    initializer_queue_index: usize,
    layout_request_const_plans: bool,
    /// Match sites whose `list_map_can_reuse` branch `matchStep` resolved statically,
    /// recorded (Debug only) so the Lambda Mono verifier replays them.
    folded_map_matches: std.ArrayList(Lifted.FoldedMatch),
    /// Source functions indexed by their stage-stable symbols.
    source_symbols: std.AutoHashMap(Common.Symbol, Lifted.FnId),
    /// Type digests shared by every procedure identity rendering; see
    /// `proc_identity.Memo`.
    identity_memo: proc_identity.Memo,
    /// Lowered capture record of every capture span seen so far. A capture
    /// record depends only on its captures, so one record serves every
    /// function type that carries the same span.
    capture_types: std.AutoHashMap(CaptureSpanKey, Type.TypeId),
    captures: collections.DenseMap(Lifted.LocalId, CaptureBinding),
    recursive_value_locals: collections.DenseMap(Lifted.LocalId, void),
    recursive_value_capture_ids: collections.DenseMap(check.CheckedModule.CaptureId, void),
    recursive_slot_types: collections.DenseMap(Type.TypeId, Type.TypeId),
    own_captures: std.ArrayList(SolvedType.Capture),
    /// Each lifted function's own capture span, absent until computed. Read
    /// before written, so it starts cleared to absent (zero).
    own_capture_spans: []OptionalCaptureSpanId,
    roots: std.ArrayList(RootEntry),
    literal_roots: std.ArrayList(LiteralRootEntry),
    layout_requests: std.ArrayList(LayoutRequest),
    runtime_schema_requests: std.ArrayList(RuntimeSchemaRequest),
    type_layouts: collections.DenseMap(Type.TypeId, layout.Idx),
    /// Frozen capture views are committed before workers borrow the layout store.
    frozen_capture_layouts: collections.DenseMap(layout.Idx, layout.Idx),
    /// Recursive-graph digest the layout commit settled for each type whose
    /// node was local to its graph. A layout graph reuses a cached child only
    /// through this digest, so the child stays visible to recursion analysis.
    type_layout_digests: collections.DenseMap(Type.TypeId, layout.GraphDigest),
    /// The answers `storesCaptures` has found.
    types_storing_captures: collections.DenseMap(Type.TypeId, bool),
    named_layout_index: std.HashMap(NamedLayoutBucket, std.ArrayList(Type.TypeId), NamedLayoutBucketContext, std.hash_map.default_max_load_percentage),
    /// Each laid-out type's `RepresentationShape`, so a named layout lookup
    /// compares only candidates whose shapes can be equivalent.
    representation_shapes: collections.DenseMap(Type.TypeId, RepresentationShape),
    layout_owner_types: collections.DenseMap(Type.TypeId, Type.TypeId),
    /// The plan of each type stored at its own rows (`planAtOwnRows`).
    const_plan_map: collections.DenseMap(Type.TypeId, LirProgram.ConstPlanId),
    /// The plan of each type stored at the rows a declaration gives it.
    declared_plan_map: std.AutoHashMapUnmanaged(DeclaredTypePair, LirProgram.ConstPlanId) = .empty,
    /// Whether any lowered row holds one label twice.
    has_repeated_label: bool = false,
    /// Whether each type asked about reaches a row holding one label twice.
    /// Asked only once such a row exists.
    repeated_label_reach: collections.DenseMap(Type.TypeId, bool),
    const_type_map: collections.DenseMap(Type.TypeId, const_store.ConstTypeId),
    const_mono_type_map: collections.DenseMap(MonoType.TypeId, const_store.ConstTypeId),
    callable_source_fn_map: collections.DenseMap(Type.TypeId, Ref),
    static_initializer_map: std.AutoHashMap(StaticInitializerRequest, LIR.StaticDataId),
    /// The slots holding each static-data candidate, one per layout and
    /// representation it is demanded at.
    static_initializer_slots: std.AutoHashMap(StaticInitializerKey, std.ArrayList(StaticInitializerSlot)),
    /// The static-data slot holding each capture-free erased callable, by
    /// its procedure: one slot per procedure in the program.
    static_callable_map: collections.DenseMap(LIR.LirProcSpecId, LIR.StaticDataId),
    comptime_value_map: std.AutoHashMap(ComptimeValueRequest, LIR.StaticDataId),
    /// Whether a root-slot read at one type takes its root's slot value
    /// as stored, per (root type, read type) pair.
    comptime_read_shares_root: std.AutoHashMapUnmanaged(ComptimeReadTypes, bool) = .empty,
    comptime_representations: std.AutoHashMapUnmanaged(ComptimeRepresentation, LIR.StaticDataId) = .empty,
    /// The one slot holding each evaluated root's completed value.
    comptime_root_slots: std.AutoHashMap(ComptimeRootKey, ComptimeRootSlot),
    static_initializer_queue: std.ArrayList(StaticInitializerEntry),
    packed_plans: collections.DenseMap(layout.Idx, lir_core.PackedData.Plan),
    /// Each access-path expression's `lowerExprContextTy`, so a chain of
    /// accesses walks each link once. A body worker keeps its own.
    expr_context_tys: ExprContextTys,
    packed_literals: std.AutoHashMap(PackedLiteralKey, LIR.ListLiteral),
    root_requests: Common.RootRequests,
    symbols: Common.SymbolGen,
    local_map: collections.DenseMap(Lifted.LocalId, LIR.LocalId),
    typed_local_map: TypedLocalMap,
    /// Producer-authored initialization condition for every loop-carried
    /// payload cell. This dense index is built once from loop initializers so
    /// enclosing shared continuations can preserve the exact condition even
    /// when their definition precedes the loop in expression order.
    payload_conditions: collections.DenseMap(Lifted.LocalId, PayloadCondition),
    /// Dense lexical index for sparse loop updates. Local ids are globally
    /// unique, so entering and leaving a loop installs and clears its exact
    /// parameters without scanning enclosing parameter spans per jump.
    active_loop_params: collections.DenseMap(Lifted.LocalId, ActiveLoopParam),
    local_types: collections.DenseMap(LIR.LocalId, Type.TypeId),
    /// Each lifted compile-time site's LIR site, once it is lowered.
    comptime_site_map: ComptimeSiteMap,
    next_join_point: u32 = 0,
    loop_stack: std.ArrayList(LoopContext),
    join_stack: std.ArrayList(JoinContext),
    /// The consumer joins of the value-position joins being lowered, innermost
    /// last.
    value_consumers: std.ArrayList(ValueConsumer),
    current_ret_ty: ?Type.TypeId = null,
    /// Where a `return` in the inlined body being lowered delivers its value,
    /// when that body holds one.
    inline_return: ?InlineReturn = null,
    current_proc_locals: ?*ProcLocalSet = null,
    lane_scratch: LaneScratch,
    current_fn: ?Type.FnId = null,
    current_proc: ?LIR.LirProcSpecId = null,
    current_erased_reuse: ?LIR.LocalId = null,
    current_return_target: ?LIR.LocalId = null,
    /// Locals proven during backwards lowering to feed the procedure's one
    /// selected erased-callable result slot. A later lexical producer uses
    /// this explicit provenance to inherit the return destination.
    return_forwarding_locals: collections.DenseMap(LIR.LocalId, void),
    /// Each classified type's `erasedResultDemand`. A demand is read only
    /// between type lowerings, when every type it reaches is complete and
    /// immutable, so an answer never goes stale. A body worker's lane keeps
    /// its own across the bodies it lowers.
    erased_demands: collections.DenseMap(Type.TypeId, ErasedResultDemand),
    /// How many type lowerings are running; see `erased_demands`.
    type_lowering_depth: u32 = 0,
    /// Reused visited sets and layout node maps. A fresh map spanning old and
    /// new type ids would allocate and clear a chunk table for that whole
    /// span on every use.
    type_set_pool: collections.DenseMapPool(Type.TypeId, void),
    layout_node_pool: collections.DenseMapPool(Type.TypeId, layout.GraphNodeId),
    prep_expr_pool: collections.DenseMapPool(Lifted.ExprId, void),
    prep_pattern_pool: collections.DenseMapPool(Lifted.PatId, void),
    prep_statement_pool: collections.DenseMapPool(Lifted.StmtId, void),
    prep_local_pool: collections.DenseMapPool(Lifted.LocalId, void),
    tail_call_scratch: lir_core.TailCallBuilder,
    /// Multiple distinct eager producers can feed one later runtime choice,
    /// but the hidden reuse owner is affine and cannot be offered to all of
    /// them. Keep that candidate group disqualified until every producer has
    /// been crossed during backwards lowering.
    return_forwarding_ambiguous: bool = false,
    /// Loop and recursive-join bodies may execute more than once. The hidden
    /// erased reuse owner is affine, so lexical return forwarding is disabled
    /// anywhere inside a repeatable control region.
    return_forwarding_repeatable_depth: usize = 0,
    /// Immutable coordinator provenance visible to a body worker. Coordinator
    /// lowering keeps this empty and owns every state in `erased_owner_states`.
    erased_owner_state_prefix: []const ErasedOwnerState,
    erased_owner_states: std.ArrayList(ErasedOwnerState),
    erased_call_owner_uses: std.ArrayList(ErasedCallOwnerUse),
    erased_capture_ptr_ty: ?Type.TypeId = null,
    /// The `{ len, start }` record layout a list rest pattern's sublist takes,
    /// which the coordinator creates when it first prepares or lowers a bound
    /// rest pattern (`listRestRangeLayout`).
    list_rest_range_layout: ?layout.Idx = null,
    parallel_metrics: ?*ParallelMetrics = null,
    /// Worker callbacks borrow the coordinator's frozen identity tables while
    /// owning procedure-local scratch and LIR body storage.
    worker_callback: bool = false,
    worker_features: WorkerBodyFeatures = .{},
    prepared_worker_types: collections.DenseMap(Type.TypeId, void),
    prepared_worker_fns: collections.DenseMap(Type.FnId, void),
    worker_discovered_fns: std.ArrayList(Type.FnId),
    /// Persistent scratch is indexed by executor lane, whose callbacks are
    /// exclusive. Escaping body shards never borrow storage from these entries.
    worker_workspaces: []?FnBodyWorkspace,
    /// Immutable lifted backing extents remain alive for the entire lowering.
    /// File imports with the same digest already share one such extent.
    literal_backings: std.AutoHashMapUnmanaged(BackingExtent, base.StringLiteral.Idx) = .empty,

    aggregate_bindings: ?*AggregateBindings = null,

    const BackingExtent = struct { address: usize, len: usize };
    const ProcLocalSet = collections.DenseMap(LIR.LocalId, void);

    /// Scratch one lowering lane reuses across the procedures and
    /// expressions it lowers. Every use is scoped to one procedure or one
    /// task frame and leaves the scratch as it found it.
    const LaneScratch = struct {
        allocator: std.mem.Allocator,
        /// Each lowered procedure's set of the locals it touches.
        proc_locals: collections.DenseMapPool(LIR.LocalId, void),
        /// A procedure's touched locals in id order, while they are written
        /// as its frame span.
        frame_locals: std.ArrayList(LIR.LocalId) = .empty,
        /// The argument positions inlined calls bound directly to caller
        /// locals. A known call's positions occupy one run from the start
        /// its task records until the call finishes, and inner calls stack
        /// their runs above it.
        inline_substitutions: std.ArrayList(bool) = .empty,
        spare_bindings: std.ArrayList(*InlineBindings) = .empty,
        /// Debug builds only: the single-use bodies inlined into the bodies
        /// being lowered, those of the innermost body from
        /// `single_use_inlined_start` on. Each is lowered at most once per
        /// lowering of its owning body (design.md "solved inline plan").
        single_use_inlined: std.ArrayList(SpecFnId) = .empty,
        single_use_inlined_start: usize = 0,
        /// Arenas a finished match or constant query released, kept for the
        /// next one. Each is heap-allocated so an arena's allocator stays
        /// valid while its owning task frame moves.
        spare_arenas: std.ArrayList(*base.SingleThreadArena) = .empty,

        const spare_arena_capacity = 256 * 1024;

        fn init(allocator: std.mem.Allocator) LaneScratch {
            return .{
                .allocator = allocator,
                .proc_locals = collections.DenseMapPool(LIR.LocalId, void).init(allocator),
            };
        }

        fn deinit(self: *LaneScratch) void {
            for (self.spare_bindings.items) |bindings| self.destroyBindings(bindings);
            self.spare_bindings.deinit(self.allocator);
            for (self.spare_arenas.items) |arena| self.destroyArena(arena);
            self.spare_arenas.deinit(self.allocator);
            self.inline_substitutions.deinit(self.allocator);
            self.single_use_inlined.deinit(self.allocator);
            self.frame_locals.deinit(self.allocator);
            self.proc_locals.deinit();
        }

        fn acquireBindings(self: *LaneScratch) Allocator.Error!*InlineBindings {
            if (self.spare_bindings.pop()) |bindings| return bindings;
            const bindings = try self.allocator.create(InlineBindings);
            bindings.* = .{ .locals = .init(self.allocator), .typed = .init(self.allocator) };
            return bindings;
        }

        fn releaseBindings(self: *LaneScratch, bindings: *InlineBindings) void {
            bindings.locals.clearRetainingCapacity();
            bindings.typed.clearRetainingCapacity();
            self.spare_bindings.append(self.allocator, bindings) catch self.destroyBindings(bindings);
        }

        fn destroyBindings(self: *LaneScratch, bindings: *InlineBindings) void {
            bindings.locals.deinit();
            bindings.typed.deinit();
            self.allocator.destroy(bindings);
        }

        /// An empty arena, reusing a released arena's buffers when one is
        /// spare.
        fn acquireArena(self: *LaneScratch) std.mem.Allocator.Error!*base.SingleThreadArena {
            if (self.spare_arenas.pop()) |arena| return arena;
            const arena = try self.allocator.create(base.SingleThreadArena);
            arena.* = base.SingleThreadArena.init(self.allocator);
            return arena;
        }

        /// Empty an arena from `acquireArena` and keep its buffers for the
        /// next one. An arena that grew large is freed instead, as is one the
        /// spare list has no room for.
        fn releaseArena(self: *LaneScratch, arena: *base.SingleThreadArena) void {
            if (arena.queryCapacity() > spare_arena_capacity or !arena.reset(.retain_capacity)) {
                self.destroyArena(arena);
                return;
            }
            self.spare_arenas.append(self.allocator, arena) catch self.destroyArena(arena);
        }

        fn destroyArena(self: *LaneScratch, arena: *base.SingleThreadArena) void {
            arena.deinit();
            self.allocator.destroy(arena);
        }

        /// Debug builds only. Start recording the single-use bodies inlined
        /// into one body's lowering; the result restores the enclosing
        /// body's record in `leaveSingleUseScope`.
        fn enterSingleUseScope(self: *LaneScratch) usize {
            const saved = self.single_use_inlined_start;
            self.single_use_inlined_start = self.single_use_inlined.items.len;
            return saved;
        }

        fn leaveSingleUseScope(self: *LaneScratch, saved: usize) void {
            self.single_use_inlined.shrinkRetainingCapacity(self.single_use_inlined_start);
            self.single_use_inlined_start = saved;
        }

        /// Debug builds only. Record that `fn_id`'s single-use body is being
        /// inlined into the current body's lowering, which must not already
        /// hold it.
        fn noteSingleUseInlined(self: *LaneScratch, fn_id: SpecFnId) std.mem.Allocator.Error!void {
            for (self.single_use_inlined.items[self.single_use_inlined_start..]) |inlined| {
                if (inlined == fn_id) Common.invariant("a single-use inline body was lowered twice in one lowering of its owning body");
            }
            try self.single_use_inlined.append(self.allocator, fn_id);
        }
    };

    const FnBodyWorkspace = struct {
        allocator: std.mem.Allocator,
        inline_scope_rebases: InlineScopeRebases,
        captures: collections.DenseMap(Lifted.LocalId, CaptureBinding),
        local_map: collections.DenseMap(Lifted.LocalId, LIR.LocalId),
        typed_local_map: TypedLocalMap,
        local_types: collections.DenseMap(LIR.LocalId, Type.TypeId),
        active_loop_params: collections.DenseMap(Lifted.LocalId, ActiveLoopParam),
        loop_stack: std.ArrayList(LoopContext),
        join_stack: std.ArrayList(JoinContext),
        value_consumers: std.ArrayList(ValueConsumer),
        return_forwarding_locals: collections.DenseMap(LIR.LocalId, void),
        /// Erased-result demands already classified; see the lowerer's.
        erased_demands: collections.DenseMap(Type.TypeId, ErasedResultDemand),
        tail_call_scratch: lir_core.TailCallBuilder,
        lane_scratch: LaneScratch,
        erased_owner_states: std.ArrayList(ErasedOwnerState),
        erased_call_owner_uses: std.ArrayList(ErasedCallOwnerUse),

        fn init(allocator: std.mem.Allocator) FnBodyWorkspace {
            return .{
                .allocator = allocator,
                .inline_scope_rebases = InlineScopeRebases.init(allocator),
                .captures = collections.DenseMap(Lifted.LocalId, CaptureBinding).init(allocator),
                .local_map = collections.DenseMap(Lifted.LocalId, LIR.LocalId).init(allocator),
                .typed_local_map = TypedLocalMap.init(allocator),
                .local_types = collections.DenseMap(LIR.LocalId, Type.TypeId).init(allocator),
                .active_loop_params = collections.DenseMap(Lifted.LocalId, ActiveLoopParam).init(allocator),
                .loop_stack = .empty,
                .join_stack = .empty,
                .value_consumers = .empty,
                .return_forwarding_locals = collections.DenseMap(LIR.LocalId, void).init(allocator),
                .erased_demands = collections.DenseMap(Type.TypeId, ErasedResultDemand).init(allocator),
                .tail_call_scratch = lir_core.TailCallBuilder.initScratch(allocator),
                .lane_scratch = LaneScratch.init(allocator),
                .erased_owner_states = .empty,
                .erased_call_owner_uses = .empty,
            };
        }

        fn deinit(self: *FnBodyWorkspace) void {
            self.erased_call_owner_uses.deinit(self.allocator);
            self.erased_owner_states.deinit(self.allocator);
            self.return_forwarding_locals.deinit();
            self.erased_demands.deinit();
            self.tail_call_scratch.deinit();
            self.lane_scratch.deinit();
            self.value_consumers.deinit(self.allocator);
            self.join_stack.deinit(self.allocator);
            self.loop_stack.deinit(self.allocator);
            self.active_loop_params.deinit();
            self.local_types.deinit();
            self.typed_local_map.deinit();
            self.local_map.deinit();
            self.captures.deinit();
            self.inline_scope_rebases.deinit();
        }
    };

    const InlineScopeRebaseKey = struct {
        source: Lifted.InlineScopeId,
        outer: LIR.InlineScopeId,
    };

    const InlineScopeRebases = DenseChainMap(InlineScopeRebaseKey, "source", LIR.InlineScopeId);

    const LoopContext = struct {
        join_id: LIR.JoinPointId,
        params: LIR.LocalSpan,
        param_tys: []const Type.TypeId,
        result_target: LIR.LocalId,
        result_ty: Type.TypeId,
        after_loop: LIR.CFStmtId,
    };

    const PayloadCondition = struct {
        condition: Lifted.LocalId,
        mask: u64,
    };

    const JoinContext = struct {
        source_id: Lifted.JoinPointId,
        join_id: LIR.JoinPointId,
        params: LIR.LocalSpan,
        param_tys: []const Type.TypeId,
        /// The join's remainder is being lowered. Its parameters are in scope
        /// only in its body, so no argument of a jump lowered now reads them.
        in_remainder: bool = false,
    };

    /// The join that receives a value-position join's result in `target`.
    /// Its body is the statement that consumes the result, so a path through
    /// the value-position join reaches that statement only by jumping here.
    const ValueConsumer = struct {
        join_id: LIR.JoinPointId,
        target: LIR.LocalId,
    };

    /// Where a value form's branches deliver `target`.
    const ValueJoin = union(enum) {
        /// A join the form declares around its own branches, which write
        /// `target` and jump to it.
        own: LIR.JoinPointId,
        /// A join an enclosing value-position form already declares for the
        /// same target, which the branches write and jump to.
        enclosing: LIR.JoinPointId,
        /// The form's continuation returns `target`, so each branch writes
        /// `target` and returns it, as an early `return` would. No join
        /// stands between a branch and the procedure's caller.
        returns,
    };

    /// The destination of a `return` inside an inlined call's body: the
    /// call's result local and where the call's continuation receives it.
    const InlineReturn = struct {
        target: LIR.LocalId,
        ty: Type.TypeId,
        done: ValueJoin,
        /// Whether the call's result was the enclosing procedure's return
        /// target when the call was entered.
        forwards_return: bool,
        repeatable_depth: usize,
    };

    fn init(
        allocator: std.mem.Allocator,
        target_usize: base.target.TargetUsize,
        solved: *const Solved.Program,
        options: Options,
    ) Common.LowerError!Lowerer {
        // Cached code names a site-named procedure by its code key.
        var payload_conditions = collections.DenseMap(Lifted.LocalId, PayloadCondition).init(allocator);
        errdefer payload_conditions.deinit();
        for (0..solved.lifted.exprCount()) |raw_expr| {
            const expr_id: Lifted.ExprId = @fromBackingInt(@intCast(@as(u32, @intCast(raw_expr))));
            const expr = solved.lifted.getExpr(expr_id);
            if (expr.data != .loop_) continue;
            const loop = expr.data.loop_;
            const params = solved.lifted.typedLocalSpan(loop.params);
            const initial_values = solved.lifted.exprSpan(loop.initial_values);
            if (params.len != initial_values.len) Common.invariant("loop parameter count differed from initializer count while indexing payload conditions");
            for (0..params.len) |index| {
                const initial = solved.lifted.getExpr(GuardedList.at(initial_values, index));
                if (initial.data != .uninitialized_payload) continue;
                const param = GuardedList.at(params, index);
                const condition = initial.data.uninitialized_payload;
                if (builtin.mode == .debug) {
                    const sibling = for (0..params.len) |other| {
                        if (GuardedList.at(params, other).local == condition.condition) break true;
                    } else false;
                    if (!sibling) Common.invariant("uninitialized_payload condition was not a parameter of its own loop");
                }
                const slot = try payload_conditions.getOrPut(param.local);
                if (slot.found_existing and (slot.value_ptr.condition != condition.condition or slot.value_ptr.mask != condition.mask)) {
                    Common.invariant("one loop payload local had conflicting initialization conditions");
                }
                slot.value_ptr.* = .{ .condition = condition.condition, .mask = condition.mask };
            }
        }

        var comptime_site_map = try ComptimeSiteMap.initFilled(allocator, solved.lifted.comptimeSiteCount());
        errdefer comptime_site_map.deinit(allocator);

        const own_capture_spans = try allocator.alloc(OptionalCaptureSpanId, solved.lifted.fnCount());
        errdefer allocator.free(own_capture_spans);
        @memset(own_capture_spans, OptionalCaptureSpanId.none);

        var recursive_value_locals = collections.DenseMap(Lifted.LocalId, void).init(allocator);
        errdefer recursive_value_locals.deinit();
        var recursive_value_capture_ids = collections.DenseMap(check.CheckedModule.CaptureId, void).init(allocator);
        errdefer recursive_value_capture_ids.deinit();
        try Lowerer.collectRecursiveValueLocals(&solved.lifted, &recursive_value_locals, &recursive_value_capture_ids);

        const workspace_count = if (options.post_check_executor) |executor| executor.lane_count else 0;
        const worker_workspaces = try allocator.alloc(?FnBodyWorkspace, workspace_count);
        errdefer allocator.free(worker_workspaces);
        @memset(worker_workspaces, null);

        return .{
            .allocator = allocator,
            .solved = solved,
            .solved_types = solved.types.view(),
            .post_check_executor = options.post_check_executor,
            .types = Type.Store.init(allocator),
            .result = try LirProgram.Result.init(allocator, target_usize),
            .runtime_schemas = RuntimeSchemaStore.init(allocator),
            .type_map = collections.DenseMap(SolvedType.TypeVarId, Type.TypeId).init(allocator),
            .fn_specs = .empty,
            .fn_entries = .empty,
            .fn_spec_map = std.HashMap(FnSpec, Type.FnId, FnSpecContext, std.hash_map.default_max_load_percentage).initContext(allocator, .{}),
            .procs_by_identity = std.AutoHashMap(LIR.ProcIdentity, Type.FnId).init(allocator),
            .fn_written = .empty,
            .fn_reachable = .empty,
            .fn_reach_queue = .empty,
            .inline_plan = options.inline_plan,
            .inline_scope_rebases = InlineScopeRebases.init(allocator),
            .inline_expects = options.inline_expects,
            .observe_expects = try consumerRunsTests(allocator, solved.lifted.rootsView().len, options),
            .list_in_place_map = options.list_in_place_map,
            .dict_seed_mode = options.dict_seed_mode,
            .completed_scalar_values = options.completed_scalar_values,
            .completed_erased_members = options.completed_erased_members,
            .host_boundary_digests = options.host_boundary_digests,
            .site_code_keys = options.site_code_keys,
            .erased_capture_prefix = options.erased_capture_prefix,
            .root_manifest = options.root_manifest,
            .fn_queue_index = 0,
            .initializer_queue_index = 0,
            .layout_request_const_plans = options.layout_request_const_plans,
            .parallel_metrics = options.parallel_metrics,
            .root_requests = .{ .test_plan_metadata = options.test_plan_metadata },
            .folded_map_matches = .empty,
            .source_symbols = std.AutoHashMap(Common.Symbol, Lifted.FnId).init(allocator),
            .identity_memo = proc_identity.Memo.init(allocator),
            .capture_types = std.AutoHashMap(CaptureSpanKey, Type.TypeId).init(allocator),
            .captures = collections.DenseMap(Lifted.LocalId, CaptureBinding).init(allocator),
            .recursive_value_locals = recursive_value_locals,
            .recursive_value_capture_ids = recursive_value_capture_ids,
            .recursive_slot_types = collections.DenseMap(Type.TypeId, Type.TypeId).init(allocator),
            .own_captures = .empty,
            .own_capture_spans = own_capture_spans,
            .roots = .empty,
            .literal_roots = .empty,
            .layout_requests = .empty,
            .runtime_schema_requests = .empty,
            .type_layouts = collections.DenseMap(Type.TypeId, layout.Idx).init(allocator),
            .frozen_capture_layouts = collections.DenseMap(layout.Idx, layout.Idx).init(allocator),
            .type_layout_digests = collections.DenseMap(Type.TypeId, layout.GraphDigest).init(allocator),
            .types_storing_captures = collections.DenseMap(Type.TypeId, bool).init(allocator),
            .named_layout_index = std.HashMap(NamedLayoutBucket, std.ArrayList(Type.TypeId), NamedLayoutBucketContext, std.hash_map.default_max_load_percentage).initContext(allocator, .{}),
            .representation_shapes = collections.DenseMap(Type.TypeId, RepresentationShape).init(allocator),
            .layout_owner_types = collections.DenseMap(Type.TypeId, Type.TypeId).init(allocator),
            .const_plan_map = collections.DenseMap(Type.TypeId, LirProgram.ConstPlanId).init(allocator),
            .repeated_label_reach = collections.DenseMap(Type.TypeId, bool).init(allocator),
            .const_type_map = collections.DenseMap(Type.TypeId, const_store.ConstTypeId).init(allocator),
            .const_mono_type_map = collections.DenseMap(MonoType.TypeId, const_store.ConstTypeId).init(allocator),
            .callable_source_fn_map = collections.DenseMap(Type.TypeId, Ref).init(allocator),
            .static_initializer_map = std.AutoHashMap(StaticInitializerRequest, LIR.StaticDataId).init(allocator),
            .static_initializer_slots = std.AutoHashMap(StaticInitializerKey, std.ArrayList(StaticInitializerSlot)).init(allocator),
            .static_callable_map = collections.DenseMap(LIR.LirProcSpecId, LIR.StaticDataId).init(allocator),
            .comptime_value_map = std.AutoHashMap(ComptimeValueRequest, LIR.StaticDataId).init(allocator),
            .comptime_root_slots = std.AutoHashMap(ComptimeRootKey, ComptimeRootSlot).init(allocator),
            .static_initializer_queue = .empty,
            .packed_plans = collections.DenseMap(layout.Idx, lir_core.PackedData.Plan).init(allocator),
            .expr_context_tys = ExprContextTys.init(allocator),
            .packed_literals = std.AutoHashMap(PackedLiteralKey, LIR.ListLiteral).init(allocator),
            .symbols = .{ .next = solved.lifted.next_symbol },
            .local_map = collections.DenseMap(Lifted.LocalId, LIR.LocalId).init(allocator),
            .typed_local_map = TypedLocalMap.init(allocator),
            .payload_conditions = payload_conditions,
            .active_loop_params = collections.DenseMap(Lifted.LocalId, ActiveLoopParam).init(allocator),
            .local_types = collections.DenseMap(LIR.LocalId, Type.TypeId).init(allocator),
            .comptime_site_map = comptime_site_map,
            .loop_stack = .empty,
            .join_stack = .empty,
            .value_consumers = .empty,
            .return_forwarding_locals = collections.DenseMap(LIR.LocalId, void).init(allocator),
            .erased_demands = collections.DenseMap(Type.TypeId, ErasedResultDemand).init(allocator),
            .type_set_pool = collections.DenseMapPool(Type.TypeId, void).init(allocator),
            .layout_node_pool = collections.DenseMapPool(Type.TypeId, layout.GraphNodeId).init(allocator),
            .prep_expr_pool = collections.DenseMapPool(Lifted.ExprId, void).init(allocator),
            .prep_pattern_pool = collections.DenseMapPool(Lifted.PatId, void).init(allocator),
            .prep_statement_pool = collections.DenseMapPool(Lifted.StmtId, void).init(allocator),
            .prep_local_pool = collections.DenseMapPool(Lifted.LocalId, void).init(allocator),
            .tail_call_scratch = lir_core.TailCallBuilder.initScratch(allocator),
            .lane_scratch = LaneScratch.init(allocator),
            .erased_owner_state_prefix = &.{},
            .erased_owner_states = .empty,
            .erased_call_owner_uses = .empty,
            .prepared_worker_types = collections.DenseMap(Type.TypeId, void).init(allocator),
            .prepared_worker_fns = collections.DenseMap(Type.FnId, void).init(allocator),
            .worker_discovered_fns = .empty,
            .worker_workspaces = worker_workspaces,
        };
    }

    fn deinitPackedPlans(self: *Lowerer) void {
        var plans = self.packed_plans.valueIterator();
        while (plans.next()) |plan| plan.deinit();
        self.packed_plans.deinit();
        self.packed_literals.deinit();
    }

    fn packedListLiteral(self: *Lowerer, literal: Mono.PackedListLiteral, element: layout.Idx) Common.LowerError!LIR.ListLiteral {
        if (literal.element == .u8 and element == .u8) {
            return .{ .bytes = try self.lirStrLiteral(literal.literal), .len = literal.len };
        }
        const source = self.stringLiteral(literal.literal);
        const key = PackedLiteralKey{
            .shared_backing = if (source.shared != null) source.backing.ptr else null,
            .literal = if (source.shared == null) literal.literal else null,
            .offset = source.offset,
            .byte_len = source.len,
            .element = element,
            .len = literal.len,
        };
        if (self.packed_literals.get(key)) |existing| return existing;
        const size_align = self.result.layouts.layoutSizeAlign(self.result.layouts.getLayout(element));
        var converted: ?[]u8 = null;
        defer if (converted) |bytes| self.allocator.free(bytes);
        var backing = source.backing;
        var offset = source.offset;
        var len = source.len;
        if (literal.element == null) {
            if (!self.packed_plans.contains(element)) {
                var plan = try lir_core.PackedData.Plan.init(self.allocator, &self.result.layouts, element);
                errdefer plan.deinit();
                try self.packed_plans.put(element, plan);
            }
            const plan = self.packed_plans.getPtr(element).?;
            if (plan.packed_width != literal.product_width) Common.invariant("packed product encoding disagreed with committed fields");
            if (!plan.isIdentity()) {
                const bytes = try self.allocator.alloc(u8, @as(usize, literal.len) * plan.memory_width);
                converted = bytes;
                plan.decode(bytes, source.text(), literal.len);
                backing = bytes;
                offset = 0;
                len = @intCast(bytes.len);
            }
        }
        if (@as(u64, literal.len) * size_align.size != len) Common.invariant("packed literal length disagreed with committed element layout");
        const alignment: u32 = @intCast(@max(size_align.alignment.toByteUnits(), 1));
        // A literal byte view can be unaligned even when its target storage isn't.
        if (offset % alignment != 0) {
            backing = backing[offset..][0..len];
            offset = 0;
        }
        const result = LIR.ListLiteral{
            .bytes = try self.result.store.insertStringViewAligned(backing, offset, len, alignment),
            .len = literal.len,
        };
        try self.packed_literals.put(key, result);
        return result;
    }

    fn deinitWorkerWorkspaces(self: *Lowerer) void {
        for (self.worker_workspaces) |*workspace| {
            if (workspace.*) |*initialized| initialized.deinit();
        }
        self.allocator.free(self.worker_workspaces);
        self.worker_workspaces = &.{};
    }

    fn deinitLoweringState(self: *Lowerer) void {
        self.deinitWorkerWorkspaces();
        self.literal_backings.deinit(self.allocator);
        self.prepared_worker_types.deinit();
        self.prepared_worker_fns.deinit();
        self.worker_discovered_fns.deinit(self.allocator);
        self.inline_scope_rebases.deinit();
        self.folded_map_matches.deinit(self.allocator);
        self.return_forwarding_locals.deinit();
        self.erased_demands.deinit();
        self.type_set_pool.deinit();
        self.layout_node_pool.deinit();
        self.prep_expr_pool.deinit();
        self.prep_pattern_pool.deinit();
        self.prep_statement_pool.deinit();
        self.prep_local_pool.deinit();
        self.tail_call_scratch.deinit();
        self.lane_scratch.deinit();
        self.erased_call_owner_uses.deinit(self.allocator);
        self.erased_owner_states.deinit(self.allocator);
        self.value_consumers.deinit(self.allocator);
        self.join_stack.deinit(self.allocator);
        self.loop_stack.deinit(self.allocator);
        self.comptime_site_map.deinit(self.allocator);
        self.typed_local_map.deinit();
        self.payload_conditions.deinit();
        self.active_loop_params.deinit();
        self.local_types.deinit();
        self.local_map.deinit();
        self.const_plan_map.deinit();
        self.declared_plan_map.deinit(self.allocator);
        self.declared_plan_map = .empty;
        self.repeated_label_reach.deinit();
        self.const_type_map.deinit();
        self.const_mono_type_map.deinit();
        self.callable_source_fn_map.deinit();
        self.deinitPackedPlans();
        self.static_initializer_queue.deinit(self.allocator);
        self.static_initializer_map.deinit();
        self.deinitStaticInitializerSlots();
        self.static_callable_map.deinit();
        self.comptime_value_map.deinit();
        self.comptime_read_shares_root.deinit(self.allocator);
        self.comptime_representations.deinit(self.allocator);
        self.comptime_root_slots.deinit();
        self.layout_owner_types.deinit();
        self.deinitNamedLayoutIndex();
        self.representation_shapes.deinit();
        self.expr_context_tys.deinit();
        self.type_layouts.deinit();
        self.frozen_capture_layouts.deinit();
        self.type_layout_digests.deinit();
        self.types_storing_captures.deinit();
        self.runtime_schema_requests.deinit(self.allocator);
        self.layout_requests.deinit(self.allocator);
        self.roots.deinit(self.allocator);
        self.literal_roots.deinit(self.allocator);
        self.allocator.free(self.own_capture_spans);
        self.own_captures.deinit(self.allocator);
        self.recursive_slot_types.deinit();
        self.recursive_value_capture_ids.deinit();
        self.recursive_value_locals.deinit();
        self.captures.deinit();
        self.capture_types.deinit();
        self.source_symbols.deinit();
        self.identity_memo.deinit();
        self.fn_reach_queue.deinit(self.allocator);
        self.fn_reachable.deinit(self.allocator);
        self.fn_written.deinit(self.allocator);
        self.fn_spec_map.deinit();
        self.procs_by_identity.deinit();
        self.fn_entries.deinit(self.allocator);
        self.fn_specs.deinit(self.allocator);
        self.type_map.deinit();
        self.instance_type_map.deinit(self.allocator);
        self.instance_type_map = .empty;
        self.types.deinit();
    }

    fn deinit(self: *Lowerer) void {
        self.deinitLoweringState();
        self.runtime_schemas.deinit();
        self.result.deinit();
    }

    /// Mark every procedure with a code key that code without one can call
    /// (`LIR.LirProcSpec.stable_signature`): a member of a lambda set in the
    /// signature of a procedure without a code key, or an app function such
    /// a procedure's code reaches (`Lifted.Program.appCalleesReachedBy`).
    /// These are exactly the procedures a program taking that procedure from
    /// a pack lowers for it, and they follow from the program's types and
    /// source, never from which bodies this program lowered rather than took
    /// from a pack, so every program marks the same procedures. Every
    /// specialization of a marked source function is marked.
    fn markStableSignatures(self: *Lowerer) Common.LowerError!void {
        // Without code keys no procedure is stable.
        if (!self.site_code_keys) return;
        const stable_sources = try self.allocator.alloc(bool, self.solved.lifted.fnCount());
        defer self.allocator.free(stable_sources);
        @memset(stable_sources, false);
        var app_callees = std.ArrayList(Lifted.FnId).empty;
        defer app_callees.deinit(self.allocator);
        var members = std.ArrayList(Type.FnId).empty;
        defer members.deinit(self.allocator);
        for (self.fn_entries.items, self.fn_reachable.items, 0..) |entry, is_reached, index| {
            if (!is_reached) continue;
            const proc = entry.proc.get() orelse Common.invariant("reachable function had no procedure");
            if (self.result.store.getProcSpecImmediate(proc).code_key != null) continue;
            app_callees.clearRetainingCapacity();
            try self.solved.lifted.appCalleesReachedBy(self.fn_specs.items[index].source, &app_callees, self.allocator);
            for (app_callees.items) |callee| stable_sources[@backingInt(callee)] = true;
            members.clearRetainingCapacity();
            const arg_tys = self.types.span(entry.args);
            for (0..arg_tys.len) |arg_index| try self.collectCallableMembers(GuardedList.at(arg_tys, arg_index), &members);
            if (entry.capture_arg_ty.get()) |capture_arg_ty| try self.collectCallableMembers(capture_arg_ty, &members);
            try self.collectCallableMembers(entry.ret, &members);
            for (members.items) |member| stable_sources[@backingInt(self.fn_specs.items[@backingInt(member)].source)] = true;
        }
        for (self.fn_entries.items, 0..) |entry, index| {
            const proc = entry.proc.get() orelse continue;
            if (!stable_sources[@backingInt(self.fn_specs.items[index].source)]) continue;
            const spec = self.result.store.getProcSpecPtr(proc);
            if (spec.code_key != null) spec.stable_signature = true;
        }
    }

    /// Drop each erased callable plan's members that nothing reached: no
    /// code this program runs creates them and no completed value it reads
    /// holds them, so no value of the plan can be one of them.
    fn keepReachedErasedMembers(self: *Lowerer) Allocator.Error!void {
        const reached = try self.allocator.alloc(bool, self.result.store.procSpecCount());
        defer self.allocator.free(reached);
        @memset(reached, false);
        for (self.fn_entries.items, self.fn_reachable.items) |entry, is_reached| {
            if (!is_reached) continue;
            const proc = entry.proc.get() orelse Common.invariant("reachable function had no procedure");
            reached[@backingInt(proc)] = true;
        }
        for (self.result.erased_fns.items) |*set| {
            var kept: usize = 0;
            for (set.entries) |entry| {
                if (reached[@backingInt(entry.entry)]) kept += 1;
            }
            if (kept == set.entries.len) continue;
            const entries = try self.allocator.alloc(LirProgram.ErasedFn, kept);
            var write: usize = 0;
            for (set.entries) |entry| {
                if (reached[@backingInt(entry.entry)]) {
                    entries[write] = entry;
                    write += 1;
                } else freeConstCallableEntry(self.allocator, entry.captures, entry.template.?);
            }
            self.allocator.free(set.entries);
            set.entries = entries;
        }
    }

    fn finish(self: *Lowerer) Output {
        const output = Output{
            .lir_result = self.result,
            .runtime_schemas = self.runtime_schemas,
        };
        self.deinitLoweringState();
        self.result = undefined;
        self.runtime_schemas = RuntimeSchemaStore.init(self.allocator);
        self.local_map = collections.DenseMap(Lifted.LocalId, LIR.LocalId).init(self.allocator);
        self.payload_conditions = collections.DenseMap(Lifted.LocalId, PayloadCondition).init(self.allocator);
        self.active_loop_params = collections.DenseMap(Lifted.LocalId, ActiveLoopParam).init(self.allocator);
        self.own_capture_spans = &.{};
        self.own_captures = .empty;
        self.recursive_slot_types = collections.DenseMap(Type.TypeId, Type.TypeId).init(self.allocator);
        self.recursive_value_capture_ids = collections.DenseMap(check.CheckedModule.CaptureId, void).init(self.allocator);
        self.recursive_value_locals = collections.DenseMap(Lifted.LocalId, void).init(self.allocator);
        self.typed_local_map = TypedLocalMap.init(self.allocator);
        self.local_types = collections.DenseMap(LIR.LocalId, Type.TypeId).init(self.allocator);
        self.static_initializer_queue = .empty;
        self.packed_plans = collections.DenseMap(layout.Idx, lir_core.PackedData.Plan).init(self.allocator);
        self.packed_literals = std.AutoHashMap(PackedLiteralKey, LIR.ListLiteral).init(self.allocator);
        self.static_initializer_map = std.AutoHashMap(StaticInitializerRequest, LIR.StaticDataId).init(self.allocator);
        self.static_initializer_slots = std.AutoHashMap(StaticInitializerKey, std.ArrayList(StaticInitializerSlot)).init(self.allocator);
        self.static_callable_map = collections.DenseMap(LIR.LirProcSpecId, LIR.StaticDataId).init(self.allocator);
        self.comptime_value_map = std.AutoHashMap(ComptimeValueRequest, LIR.StaticDataId).init(self.allocator);
        self.comptime_read_shares_root = .empty;
        self.comptime_representations = .empty;
        self.comptime_root_slots = std.AutoHashMap(ComptimeRootKey, ComptimeRootSlot).init(self.allocator);
        self.comptime_site_map = .{};
        self.loop_stack = .empty;
        self.join_stack = .empty;
        self.value_consumers = .empty;
        self.return_forwarding_locals = collections.DenseMap(LIR.LocalId, void).init(self.allocator);
        self.erased_demands = collections.DenseMap(Type.TypeId, ErasedResultDemand).init(self.allocator);
        self.type_lowering_depth = 0;
        self.type_set_pool = collections.DenseMapPool(Type.TypeId, void).init(self.allocator);
        self.layout_node_pool = collections.DenseMapPool(Type.TypeId, layout.GraphNodeId).init(self.allocator);
        self.prep_expr_pool = collections.DenseMapPool(Lifted.ExprId, void).init(self.allocator);
        self.prep_pattern_pool = collections.DenseMapPool(Lifted.PatId, void).init(self.allocator);
        self.prep_statement_pool = collections.DenseMapPool(Lifted.StmtId, void).init(self.allocator);
        self.prep_local_pool = collections.DenseMapPool(Lifted.LocalId, void).init(self.allocator);
        self.tail_call_scratch = lir_core.TailCallBuilder.initScratch(self.allocator);
        self.lane_scratch = LaneScratch.init(self.allocator);
        self.return_forwarding_ambiguous = false;
        self.return_forwarding_repeatable_depth = 0;
        self.erased_owner_states = .empty;
        self.erased_call_owner_uses = .empty;
        self.folded_map_matches = .empty;
        self.worker_discovered_fns = .empty;
        return output;
    }

    fn lower(self: *Lowerer) Common.LowerError!void {
        const produced_roots = self.solved.lifted.rootsView();
        if (if (self.root_manifest) |manifest| manifest.roots else null) |selected| {
            try self.roots.ensureTotalCapacity(self.allocator, selected.len);
            for (selected) |position| {
                if (position >= produced_roots.len) Common.invariant("consumer root manifest named a position outside the producer's root plan");
                const root = produced_roots[position];
                const fn_id = try self.ensureOwnFnSpec(root.fn_id, .global, .finite);
                try self.roots.append(self.allocator, .{
                    .fn_id = fn_id,
                    .request = root.request,
                    .owner = root.owner,
                    .request_index = position,
                });
            }
        } else {
            try self.roots.ensureTotalCapacity(self.allocator, produced_roots.len);
            for (produced_roots, 0..) |root, position| {
                const fn_id = try self.ensureOwnFnSpec(root.fn_id, .global, .finite);
                try self.roots.append(self.allocator, .{
                    .fn_id = fn_id,
                    .request = root.request,
                    .owner = root.owner,
                    .request_index = @intCast(position),
                });
            }
        }
        const produced_literal_roots = self.solved.lifted.literalRootsView();
        switch (self.literalRootShare()) {
            .none => {},
            .all => {
                try self.literal_roots.ensureTotalCapacity(self.allocator, produced_literal_roots.len);
                for (produced_literal_roots, 0..) |root, index| {
                    try self.appendLiteralRoot(@fromBackingInt(@intCast(index)), root);
                }
            },
            .only => |ids| {
                try self.literal_roots.ensureTotalCapacity(self.allocator, ids.len);
                for (ids) |id| {
                    if (@backingInt(id) >= produced_literal_roots.len) Common.invariant("consumer named a literal root outside the producer's literal roots");
                    try self.appendLiteralRoot(id, produced_literal_roots[@backingInt(id)]);
                }
            },
        }
        for (self.roots.items) |root| _ = try self.markReachableFn(root.fn_id);
        for (self.literal_roots.items) |root| _ = try self.markReachableFn(root.fn_id);

        if (self.lowersLayoutRequests()) try self.lowerLayoutRequests();
        if (self.lowersRuntimeSchemaRequests()) try self.lowerRuntimeSchemaRequests();
    }

    /// Whether this consumer materializes the producer's layout and
    /// static-data requests.
    fn lowersLayoutRequests(self: *const Lowerer) bool {
        const manifest = self.root_manifest orelse return true;
        return manifest.layout_requests;
    }

    /// Whether this consumer emits the producer's runtime value schemas.
    fn lowersRuntimeSchemaRequests(self: *const Lowerer) bool {
        const manifest = self.root_manifest orelse return true;
        return manifest.runtime_schema_requests;
    }

    /// Which of the producer's literal roots this consumer lowers.
    fn literalRootShare(self: *const Lowerer) LiteralRootShare {
        const manifest = self.root_manifest orelse return .all;
        return manifest.literal_roots;
    }

    fn appendLiteralRoot(self: *Lowerer, id: Common.LiteralRootId, root: Lifted.LiteralRoot) Common.LowerError!void {
        self.literal_roots.appendAssumeCapacity(.{
            .id = id,
            .fn_id = try self.ensureOwnFnSpec(root.fn_id, .global, .finite),
            .module = root.module,
            .site = root.site,
        });
    }

    fn lowerLayoutRequests(self: *Lowerer) Common.LowerError!void {
        try self.layout_requests.ensureTotalCapacity(self.allocator, self.solved.layout_requests.items.len);
        for (self.solved.layout_requests.items) |request| {
            try self.layout_requests.append(self.allocator, .{
                .checked_type = request.checked_type,
                .ty = try self.lowerType(.global(request.ty)),
                .initializer = .of(if (request.fn_id) |fn_id| try self.ensureOwnFnSpec(fn_id, .global, .finite) else null),
                .const_locator = request.const_locator,
            });
        }
    }

    fn lowerRuntimeSchemaRequests(self: *Lowerer) Common.LowerError!void {
        try self.runtime_schema_requests.ensureTotalCapacity(self.allocator, self.solved.runtime_schema_requests.items.len);
        for (self.solved.runtime_schema_requests.items) |request| {
            try self.runtime_schema_requests.append(self.allocator, .{
                .def = request.def,
                .ty = try self.lowerType(.global(request.ty)),
            });
        }
    }

    fn lowerInlineScopes(self: *Lowerer) Common.LowerError!void {
        const lifted = self.solved.lifted.view();
        try self.result.store.inline_scopes.ensureTotalCapacity(self.allocator, lifted.inline_scopes.len);
        for (lifted.inline_scopes, 0..) |scope, index| {
            const expected: LIR.InlineScopeId = .fromRow(@intCast(index));
            const actual = try self.result.store.addInlineScope(.{
                .source_identity = self.inlineSourceIdentity(scope.source_symbol),
                .copies_site_code = self.inlineSourceIsSite(scope.source_symbol),
                .source_name = try self.lowerInlineScopeSourceName(scope.source_symbol),
                .source_loc = scope.source_loc,
                .call_site = scope.call_site,
                .parent = lirInlineScopeId(scope.parent),
            });
            if (actual != expected) Common.invariant("LIR inline-scope identities diverged from lifted inline-scope identities");
        }
    }

    /// Identity of the lifted function an inline scope stands for: its
    /// checked source digest, which names the function the same way in every
    /// program.
    fn inlineSourceIdentity(self: *const Lowerer, source_symbol: Common.Symbol) LIR.ProcIdentity {
        var hasher = base.TypeDigestHasher.init();
        hasher.update("roc.proc.inline-source.v1");
        const source = self.source_digests[@backingInt(self.sourceFnForSymbol(source_symbol))] orelse
            Common.invariant("an inline scope named a lifted function without a checked source identity");
        hasher.update(&source);
        return .{ .bytes = hasher.finalResult() };
    }

    /// Whether an inline scope's lifted function names its template by site.
    fn inlineSourceIsSite(self: *const Lowerer, source_symbol: Common.Symbol) bool {
        const template = self.solved.lifted.fnSource(self.sourceFnForSymbol(source_symbol)) orelse return false;
        return template.site_identity != null;
    }

    fn lowerInlineScopeSourceName(
        self: *Lowerer,
        source_symbol: Common.Symbol,
    ) Common.LowerError!base.StringLiteral.Idx {
        const name = self.solved.lifted.procDebugName(source_symbol) orelse
            return base.StringLiteral.Idx.none;
        return try self.result.store.insertString(self.solved.lifted.names.exportNameText(name));
    }

    fn liftedInlineScopeUnder(
        self: *Lowerer,
        source: Lifted.InlineScopeId,
        outer: LIR.InlineScopeId,
    ) Common.LowerError!LIR.InlineScopeId {
        if (source == Lifted.InlineScopeId.none) return outer;
        if (outer == LIR.InlineScopeId.none) return lirInlineScopeId(source);

        // Walk up to the nearest ancestor already rebased under `outer`, or to
        // the root, then rebase the chain back down, root first.
        var chain: std.ArrayList(Lifted.InlineScopeId) = .empty;
        defer chain.deinit(self.allocator);
        var rebased = outer;
        var current = source;
        while (current != Lifted.InlineScopeId.none) {
            if (self.inline_scope_rebases.get(.{ .source = current, .outer = outer })) |existing| {
                rebased = existing;
                break;
            }
            try chain.append(self.allocator, current);
            current = self.solved.lifted.inlineScope(current).parent;
        }
        while (chain.pop()) |scope_id| {
            const source_scope = self.solved.lifted.inlineScope(scope_id);
            rebased = try self.result.store.addInlineScope(.{
                .source_identity = self.inlineSourceIdentity(source_scope.source_symbol),
                .copies_site_code = self.inlineSourceIsSite(source_scope.source_symbol),
                .source_name = try self.lowerInlineScopeSourceName(source_scope.source_symbol),
                .source_loc = source_scope.source_loc,
                .call_site = source_scope.call_site,
                .parent = rebased,
            });
            try self.inline_scope_rebases.put(.{ .source = scope_id, .outer = outer }, rebased);
        }
        return rebased;
    }

    fn addKnownCallInlineScope(
        self: *Lowerer,
        where: LowerSite,
        source_fn_id: Lifted.FnId,
        source_fn: Lifted.Fn,
    ) Common.LowerError!LIR.InlineScopeId {
        return try self.result.store.addInlineScope(.{
            .source_identity = self.inlineSourceIdentity(source_fn.symbol),
            .copies_site_code = self.inlineSourceIsSite(source_fn.symbol),
            .source_name = try self.lowerInlineScopeSourceName(source_fn.symbol),
            .source_loc = self.solved.lifted.fnIdentity(source_fn_id).decl_loc,
            .call_site = where.loc,
            .parent = where.inline_scope,
        });
    }

    /// Site of a procedure body or static-initializer body: the root
    /// expression's own provenance, rebased under no enclosing inline scope.
    fn bodySite(self: *Lowerer, body_expr: Lifted.ExprId) Common.LowerError!LowerSite {
        return .{
            .loc = self.solved.lifted.exprLoc(body_expr),
            .region = self.solved.lifted.exprRegion(body_expr),
            .inline_scope = try self.liftedInlineScopeUnder(self.solved.lifted.exprInlineScope(body_expr), .none),
            .outer = .none,
            .mode = .source,
        };
    }

    /// Site of an expression lowered inside `parent`. An expression the
    /// lifter recorded without a location or region is lowered at its
    /// parent's, which the caller passes explicitly.
    fn exprSite(self: *Lowerer, parent: LowerSite, expr_id: Lifted.ExprId) Common.LowerError!LowerSite {
        const expr_loc = self.solved.lifted.exprLoc(expr_id);
        const expr_region = self.solved.lifted.exprRegion(expr_id);
        return .{
            .loc = if (expr_loc.hasLocation()) expr_loc else parent.loc,
            .region = if (!expr_region.isEmpty()) expr_region else parent.region,
            .inline_scope = try self.liftedInlineScopeUnder(self.solved.lifted.exprInlineScope(expr_id), parent.outer),
            .outer = parent.outer,
            .mode = .source,
            .owner = parent.owner,
        };
    }

    /// Site of a statement lowered inside `parent`; see `exprSite`.
    fn stmtSite(self: *Lowerer, parent: LowerSite, stmt_id: Lifted.StmtId) Common.LowerError!LowerSite {
        const stmt_loc = self.solved.lifted.stmtLoc(stmt_id);
        const stmt_region = self.solved.lifted.stmtRegion(stmt_id);
        return .{
            .loc = if (stmt_loc.hasLocation()) stmt_loc else parent.loc,
            .region = if (!stmt_region.isEmpty()) stmt_region else parent.region,
            .inline_scope = try self.liftedInlineScopeUnder(self.solved.lifted.stmtInlineScope(stmt_id), parent.outer),
            .outer = parent.outer,
            .mode = .source,
            .owner = parent.owner,
        };
    }

    fn indexSourceFns(self: *Lowerer) Common.LowerError!void {
        for (0..self.solved.lifted.fnCount()) |index| {
            const fn_id: Lifted.FnId = @fromBackingInt(@intCast(@as(u32, @intCast(index))));
            const fn_ = self.solved.lifted.getFn(fn_id);
            const result = try self.source_symbols.getOrPut(fn_.symbol);
            if (result.found_existing) Common.invariant("two lifted functions had the same symbol");
            result.value_ptr.* = fn_id;
        }
    }

    fn collectRecursiveValueLocals(
        lifted: *const Lifted.Program,
        locals: *collections.DenseMap(Lifted.LocalId, void),
        capture_ids: *collections.DenseMap(check.CheckedModule.CaptureId, void),
    ) std.mem.Allocator.Error!void {
        for (lifted.stmtsView()) |stmt| {
            if (stmt == .let_ and stmt.let_.recursive) {
                const local = recursiveLetLocal(lifted, stmt.let_.pat);
                try locals.put(local, {});
                if (lifted.getLocal(local).identity.captureId()) |capture_id| try capture_ids.put(capture_id, {});
            }
        }
    }

    /// The local a recursive let statement binds.
    fn recursiveLetLocal(lifted: *const Lifted.Program, pat_id: Lifted.PatId) Lifted.LocalId {
        return switch (lifted.getPat(pat_id).data) {
            .bind => |local| local,
            .wildcard, .as, .record, .tuple, .list, .tag, .nominal, .int_lit, .dec_lit, .frac_f32_lit, .frac_f64_lit, .str_lit, .str_pattern => Common.invariant("recursive Monotype let statement must bind one local directly"),
        };
    }

    fn initFnBodyWorker(
        coordinator: *Lowerer,
        allocator: std.mem.Allocator,
        workspace: *FnBodyWorkspace,
    ) Common.LowerError!Lowerer {
        var store = try coordinator.result.store.cloneForBodyShard(allocator);
        errdefer store.deinit();

        var worker = coordinator.*;
        worker.allocator = allocator;
        worker.post_check_executor = null;
        worker.result.store = store;
        worker.inline_scope_rebases = workspace.inline_scope_rebases;
        worker.folded_map_matches = .empty;
        worker.captures = workspace.captures;
        worker.local_map = workspace.local_map;
        worker.typed_local_map = workspace.typed_local_map;
        worker.local_types = workspace.local_types;
        worker.active_loop_params = workspace.active_loop_params;
        // The worker gate rejects compile-time sites. Existing entries are
        // immutable lookups, and coordinator preflight makes every read total.
        worker.comptime_site_map = coordinator.comptime_site_map;
        worker.next_join_point = 0;
        worker.loop_stack = workspace.loop_stack;
        worker.join_stack = workspace.join_stack;
        worker.value_consumers = workspace.value_consumers;
        worker.current_ret_ty = null;
        worker.inline_return = null;
        worker.current_proc_locals = null;
        worker.current_fn = null;
        worker.current_proc = null;
        worker.current_erased_reuse = null;
        worker.current_return_target = null;
        worker.return_forwarding_locals = workspace.return_forwarding_locals;
        worker.erased_demands = workspace.erased_demands;
        worker.type_lowering_depth = 0;
        // Workers never lay out a type or classify a representation: both
        // read only what coordinator preparation finished.
        worker.type_set_pool = collections.DenseMapPool(Type.TypeId, void).init(workspace.allocator);
        worker.layout_node_pool = collections.DenseMapPool(Type.TypeId, layout.GraphNodeId).init(workspace.allocator);
        worker.prep_expr_pool = collections.DenseMapPool(Lifted.ExprId, void).init(workspace.allocator);
        worker.prep_pattern_pool = collections.DenseMapPool(Lifted.PatId, void).init(workspace.allocator);
        worker.prep_statement_pool = collections.DenseMapPool(Lifted.StmtId, void).init(workspace.allocator);
        worker.prep_local_pool = collections.DenseMapPool(Lifted.LocalId, void).init(workspace.allocator);
        worker.tail_call_scratch = workspace.tail_call_scratch;
        worker.lane_scratch = workspace.lane_scratch;
        worker.return_forwarding_ambiguous = false;
        worker.return_forwarding_repeatable_depth = 0;
        // Packed literal ids name string views in the body shard's own store,
        // which ordered commit relocates. A worker therefore derives its own
        // and never reads or grows the coordinator's cache.
        worker.packed_plans = collections.DenseMap(layout.Idx, lir_core.PackedData.Plan).init(allocator);
        worker.expr_context_tys = ExprContextTys.init(allocator);
        worker.packed_literals = std.AutoHashMap(PackedLiteralKey, LIR.ListLiteral).init(allocator);
        worker.erased_owner_state_prefix = coordinator.erased_owner_states.items;
        worker.erased_owner_states = workspace.erased_owner_states;
        worker.erased_call_owner_uses = workspace.erased_call_owner_uses;
        worker.worker_callback = true;
        worker.worker_features = .{};
        worker.worker_discovered_fns = .empty;
        return worker;
    }

    fn deinitFnBodyWorker(self: *Lowerer, workspace: *FnBodyWorkspace, deinit_store: bool) void {
        self.deinitPackedPlans();
        self.expr_context_tys.deinit();
        self.worker_discovered_fns.deinit(self.allocator);
        self.folded_map_matches.deinit(self.allocator);
        self.inline_scope_rebases.clearRetainingCapacity();
        self.captures.clearRetainingCapacity();
        self.local_map.clearRetainingCapacity();
        self.typed_local_map.clearRetainingCapacity();
        self.local_types.clearRetainingCapacity();
        self.active_loop_params.clearRetainingCapacity();
        self.loop_stack.clearRetainingCapacity();
        self.join_stack.clearRetainingCapacity();
        self.value_consumers.clearRetainingCapacity();
        self.return_forwarding_locals.clearRetainingCapacity();
        self.erased_owner_states.clearRetainingCapacity();
        self.erased_call_owner_uses.clearRetainingCapacity();
        workspace.inline_scope_rebases = self.inline_scope_rebases;
        workspace.captures = self.captures;
        workspace.local_map = self.local_map;
        workspace.typed_local_map = self.typed_local_map;
        workspace.local_types = self.local_types;
        workspace.active_loop_params = self.active_loop_params;
        workspace.loop_stack = self.loop_stack;
        workspace.join_stack = self.join_stack;
        workspace.value_consumers = self.value_consumers;
        workspace.return_forwarding_locals = self.return_forwarding_locals;
        workspace.erased_demands = self.erased_demands;
        workspace.tail_call_scratch = self.tail_call_scratch;
        workspace.lane_scratch = self.lane_scratch;
        workspace.erased_owner_states = self.erased_owner_states;
        workspace.erased_call_owner_uses = self.erased_call_owner_uses;
        if (deinit_store) self.result.store.deinit();
    }

    fn runFnBodyTask(context_opaque: *anyopaque, executor_worker: base.post_check_task_executor.Worker) ?*anyopaque {
        const context: *FnBodyTaskContext = @ptrCast(@alignCast(context_opaque));
        if (executor_worker.id >= context.coordinator.worker_workspaces.len) {
            Common.invariant("Solved-LIR executor worker id exceeded workspace count");
        }
        const workspace_slot = &context.coordinator.worker_workspaces[executor_worker.id];
        if (workspace_slot.* == null) {
            workspace_slot.* = FnBodyWorkspace.init(executor_worker.allocator);
            context.workspace_initialized = true;
        } else {
            if (!std.meta.eql(workspace_slot.*.?.allocator, executor_worker.allocator)) {
                Common.invariant("Solved-LIR executor changed a persistent lane allocator");
            }
            context.workspace_reused = true;
        }
        const workspace = &workspace_slot.*.?;
        var worker = Lowerer.initFnBodyWorker(context.coordinator, executor_worker.allocator, workspace) catch {
            context.failed = true;
            return context;
        };
        var store_owned_by_worker = true;
        defer worker.deinitFnBodyWorker(workspace, store_owned_by_worker);

        const prefix = worker.result.store.captureBodyPrefix();
        const fn_index = @backingInt(context.fn_id);
        const proc = worker.fn_entries.items[fn_index].proc.get() orelse
            Common.invariant("prepared Solved-LIR worker function had no procedure identity");
        const lowered = worker.lowerFnSpec(context.fn_id, worker.fn_specs.items[fn_index]) catch {
            context.failed = true;
            return context;
        };

        _ = worker.result.store.captureBodyShard(prefix) catch |err| switch (err) {
            error.UnsupportedShardMetadata => Common.invariant("prepared Solved-LIR worker emitted coordinator-owned metadata"),
            error.InvalidBodyPrefix => Common.invariant("Solved-LIR worker body prefix became invalid"),
            error.OutOfMemory => {
                context.failed = true;
                return context;
            },
        };

        const body = lowered orelse
            Common.invariant("Solved-LIR worker completed a hosted procedure body");
        const discovered_fns = worker.worker_discovered_fns.toOwnedSlice(executor_worker.allocator) catch {
            context.failed = true;
            return context;
        };
        const folded_map_matches = worker.folded_map_matches.toOwnedSlice(executor_worker.allocator) catch {
            executor_worker.allocator.free(discovered_fns);
            context.failed = true;
            return context;
        };
        const store = worker.result.store;
        worker.result.store = undefined;
        store_owned_by_worker = false;
        context.shard = .{
            .allocator = executor_worker.allocator,
            .worker_id = executor_worker.id,
            .fn_id = context.fn_id,
            .proc = proc,
            .store = store,
            .prefix = prefix,
            .body = body.body,
            .frame_locals = body.frame_locals,
            .stack_probe = body.stack_probe,
            .tail_calls = body.tail_calls,
            .shapes = body.shapes,
            .join_point_count = worker.next_join_point,
            .features = worker.worker_features,
            .discovered_fns = discovered_fns,
            .folded_map_matches = folded_map_matches,
        };
        return context;
    }

    fn lowerReachableFns(self: *Lowerer) Common.LowerError!void {
        var fn_queue_index = self.fn_queue_index;
        var initializer_queue_index = self.initializer_queue_index;
        defer {
            self.fn_queue_index = fn_queue_index;
            self.initializer_queue_index = initializer_queue_index;
        }
        while (fn_queue_index < self.fn_reach_queue.items.len or
            initializer_queue_index < self.static_initializer_queue.items.len)
        {
            while (fn_queue_index < self.fn_reach_queue.items.len) {
                // Prepare the complete currently-reachable epoch before lowering
                // any of its bodies. This keeps coordinator identity allocation
                // independent of worker count and batching.
                const epoch_end = self.fn_reach_queue.items.len;
                for (self.fn_reach_queue.items[fn_queue_index..epoch_end]) |fn_id| {
                    const fn_index = @backingInt(fn_id);
                    if (self.fn_written.items[fn_index]) continue;
                    _ = try self.prepareFnBodyForWorker(fn_id);
                }

                while (fn_queue_index < epoch_end) {
                    const executor = self.post_check_executor;
                    const worker_count = if (executor) |value| value.worker_count else 1;
                    if (executor == null or worker_count <= 1) {
                        const fn_id = self.fn_reach_queue.items[fn_queue_index];
                        fn_queue_index += 1;
                        const fn_index = @backingInt(fn_id);
                        if (self.fn_written.items[fn_index]) continue;
                        _ = try self.lowerFnSpec(fn_id, self.fn_specs.items[fn_index]);
                        continue;
                    }

                    var batch: std.ArrayList(Type.FnId) = .empty;
                    defer batch.deinit(self.allocator);
                    while (fn_queue_index < epoch_end and batch.items.len < worker_count) {
                        const fn_id = self.fn_reach_queue.items[fn_queue_index];
                        const fn_index = @backingInt(fn_id);
                        if (self.fn_written.items[fn_index]) {
                            fn_queue_index += 1;
                            continue;
                        }
                        const source_fn = self.solved.lifted.getFn(self.fn_specs.items[fn_index].source);
                        if (source_fn.body == .hosted) {
                            if (batch.items.len != 0) break;
                            fn_queue_index += 1;
                            _ = try self.lowerFnSpec(fn_id, self.fn_specs.items[fn_index]);
                            continue;
                        }
                        if (!self.canLowerFnBodyOnWorker(fn_id)) {
                            if (batch.items.len != 0) break;
                            fn_queue_index += 1;
                            _ = try self.lowerFnSpec(fn_id, self.fn_specs.items[fn_index]);
                            continue;
                        }
                        try batch.append(self.allocator, fn_id);
                        fn_queue_index += 1;
                    }
                    if (batch.items.len == 0) continue;
                    if (batch.items.len == 1) {
                        const fn_id = batch.items[0];
                        _ = try self.lowerFnSpec(fn_id, self.fn_specs.items[@backingInt(fn_id)]);
                    } else {
                        try self.lowerFnBodyBatch(executor.?, batch.items);
                    }
                }
            }
            if (initializer_queue_index < self.static_initializer_queue.items.len) {
                const initializer = self.static_initializer_queue.items[initializer_queue_index];
                initializer_queue_index += 1;
                try self.lowerStaticInitializer(initializer);
            }
        }
    }

    fn canLowerFnBodyOnWorker(self: *const Lowerer, fn_id: Type.FnId) bool {
        return self.fn_entries.items[@backingInt(fn_id)].worker_admissible orelse
            Common.invariant("Solved-LIR body was dispatched without preflight");
    }

    fn lowerFnBodyBatch(
        self: *Lowerer,
        executor: base.post_check_task_executor.Executor,
        fn_ids: []const Type.FnId,
    ) Common.LowerError!void {
        const contexts = try self.allocator.alloc(FnBodyTaskContext, fn_ids.len);
        defer self.allocator.free(contexts);
        const tasks = try self.allocator.alloc(base.post_check_task_executor.Task, fn_ids.len);
        defer self.allocator.free(tasks);
        const completions = try self.allocator.alloc(base.post_check_task_executor.Completion, fn_ids.len);
        defer self.allocator.free(completions);

        var initialized: usize = 0;
        defer {
            for (contexts[0..initialized]) |*context| {
                if (context.shard) |*shard| shard.deinit();
            }
        }
        for (fn_ids, 0..) |fn_id, index| {
            contexts[index] = .{
                .coordinator = self,
                .fn_id = fn_id,
            };
            initialized += 1;
            tasks[index] = .{
                .id = index,
                .context = &contexts[index],
                .run = Lowerer.runFnBodyTask,
            };
        }

        const coordinator_store_prefix = self.result.store.captureBodyPrefix();
        const coordinator_type_count = self.types.typeCount();
        const coordinator_layout_count = self.result.layouts.layoutCount();
        const coordinator_fn_spec_count = self.fn_specs.items.len;
        const coordinator_reach_queue_count = self.fn_reach_queue.items.len;
        const coordinator_static_queue_count = self.static_initializer_queue.items.len;
        if (self.parallel_metrics) |metrics| {
            metrics.task_waves = metrics.task_waves +| 1;
            metrics.tasks_submitted = metrics.tasks_submitted +| @as(u64, @intCast(fn_ids.len));
        }
        try executor.run(tasks, completions);
        if (!std.meta.eql(coordinator_store_prefix, self.result.store.captureBodyPrefix()) or
            coordinator_type_count != self.types.typeCount() or
            coordinator_layout_count != self.result.layouts.layoutCount() or
            coordinator_fn_spec_count != self.fn_specs.items.len or
            coordinator_reach_queue_count != self.fn_reach_queue.items.len or
            coordinator_static_queue_count != self.static_initializer_queue.items.len)
        {
            Common.invariant("Solved-LIR worker mutated coordinator-owned lowering state");
        }
        for (completions) |completion| {
            if (completion.id >= contexts.len) {
                Common.invariant("Solved-LIR executor returned an unknown task id");
            }
            const context = &contexts[completion.id];
            if (context.completed) {
                Common.invariant("Solved-LIR executor completed one task more than once");
            }
            const returned = completion.value orelse
                Common.invariant("Solved-LIR executor returned a null task context");
            if (returned != @as(*anyopaque, @ptrCast(context))) {
                Common.invariant("Solved-LIR executor returned the wrong task context");
            }
            if (completion.worker_id >= executor.lane_count) {
                Common.invariant("Solved-LIR executor returned an invalid worker id");
            }
            if (context.shard) |shard| {
                if (shard.worker_id != completion.worker_id) {
                    Common.invariant("Solved-LIR executor changed task worker ownership");
                }
            }
            context.completed = true;
        }
        for (contexts) |context| {
            if (!context.completed) Common.invariant("Solved-LIR executor omitted a task completion");
        }
        if (self.parallel_metrics) |metrics| {
            for (contexts) |context| {
                if (context.workspace_initialized) {
                    metrics.workspace_initializations = metrics.workspace_initializations +| 1;
                }
                if (context.workspace_reused) {
                    metrics.workspace_reuses = metrics.workspace_reuses +| 1;
                }
            }
        }

        for (contexts) |context| {
            if (context.failed) return error.OutOfMemory;
        }

        for (contexts) |*context| {
            const shard = if (context.shard) |*value|
                value
            else
                Common.invariant("Solved-LIR executor task produced no result");
            try self.commitFnBodyShard(shard);
            if (self.parallel_metrics) |metrics| {
                metrics.tasks_committed = metrics.tasks_committed +| 1;
            }
        }
        // Workers only record references to coordinator-prepared procedures.
        // Mark those references reachable once every frozen-wave body has
        // committed, preserving task and lexical discovery order.
        for (contexts) |*context| {
            const shard = if (context.shard) |*value|
                value
            else
                Common.invariant("Solved-LIR committed task lost its body shard");
            for (shard.discovered_fns) |fn_id| {
                _ = try self.markReachableFn(fn_id);
            }
        }
    }

    /// Prepare every coordinator-owned identity needed by a worker body, then
    /// certify that body against the worker's lookup-only lowering boundary.
    fn prepareFnBodyForWorker(self: *Lowerer, fn_id: Type.FnId) Common.LowerError!bool {
        if (self.fn_entries.items[@backingInt(fn_id)].worker_admissible) |admissible| return admissible;
        var preparation = try WorkerPreparation.init(self, fn_id);
        defer preparation.deinit();
        const admissible = try preparation.run(fn_id);
        self.fn_entries.items[@backingInt(fn_id)].worker_admissible = admissible;
        return admissible;
    }

    /// Close the representation dependencies of a body without emitting LIR or
    /// making a callee reachable. Syntax edges and type edges have separate
    /// visited sets: recursive callable signatures are finite graphs, not a
    /// reason to stop preparation at an arbitrary depth.
    const WorkerPreparation = struct {
        lowerer: *Lowerer,
        return_reuse: ErasedReturnReuse,
        work: std.ArrayList(Entry) = .empty,
        /// The syntax items read in the global environment, by id.
        exprs: collections.DenseMap(Lifted.ExprId, void),
        patterns: collections.DenseMap(Lifted.PatId, void),
        statements: collections.DenseMap(Lifted.StmtId, void),
        locals: collections.DenseMap(Lifted.LocalId, void),
        /// The syntax items read under a further instance.
        instance_items: std.AutoHashMapUnmanaged(InstanceItem, void) = .empty,
        /// The instance the item being prepared reads its types under.
        env: Env = .global,
        admissible: bool = true,

        const Entry = struct { item: Item, env: Env };

        const InstanceItem = struct { kind: std.meta.Tag(Item), id: u32, env: Env };

        const Item = union(enum) {
            expr: Lifted.ExprId,
            pattern: Lifted.PatId,
            statement: Lifted.StmtId,
            local: Lifted.LocalId,
            ty: Type.TypeId,
            proc: Type.FnId,
        };

        fn init(lowerer: *Lowerer, fn_id: Type.FnId) Common.LowerError!WorkerPreparation {
            const entry = lowerer.fn_entries.items[@backingInt(fn_id)];
            return .{
                .lowerer = lowerer,
                .return_reuse = switch (entry.spec.abi) {
                    .finite => entry.spec.return_reuse,
                    .erased => if (try lowerer.erasedResultDemand(entry.ret) == .single_slot)
                        .{ .erased_callable = entry.spec.capture_ty.get() }
                    else
                        .none,
                },
                .exprs = lowerer.prep_expr_pool.acquire(),
                .patterns = lowerer.prep_pattern_pool.acquire(),
                .statements = lowerer.prep_statement_pool.acquire(),
                .locals = lowerer.prep_local_pool.acquire(),
            };
        }

        fn deinit(self: *WorkerPreparation) void {
            self.work.deinit(self.lowerer.allocator);
            self.instance_items.deinit(self.lowerer.allocator);
            self.lowerer.prep_expr_pool.release(&self.exprs);
            self.lowerer.prep_pattern_pool.release(&self.patterns);
            self.lowerer.prep_statement_pool.release(&self.statements);
            self.lowerer.prep_local_pool.release(&self.locals);
        }

        /// Queue `item`, read under the instance of the item that queues it.
        fn add(self: *WorkerPreparation, item: Item) Common.LowerError!void {
            try self.addAt(item, self.env);
        }

        fn addAt(self: *WorkerPreparation, item: Item, env: Env) Common.LowerError!void {
            try self.work.append(self.lowerer.allocator, .{ .item = item, .env = env });
        }

        /// Whether the syntax item `id` was already prepared under `env`.
        fn seen(self: *WorkerPreparation, comptime kind: std.meta.Tag(Item), id: anytype, env: Env) Common.LowerError!bool {
            if (env == .global) return switch (kind) {
                .expr => (try self.exprs.getOrPut(id)).found_existing,
                .pattern => (try self.patterns.getOrPut(id)).found_existing,
                .statement => (try self.statements.getOrPut(id)).found_existing,
                .local => (try self.locals.getOrPut(id)).found_existing,
                .ty, .proc => comptime unreachable, // only syntax items are read under an instance
            };
            return (try self.instance_items.getOrPut(self.lowerer.allocator, .{ .kind = kind, .id = @backingInt(id), .env = env })).found_existing;
        }

        fn run(self: *WorkerPreparation, fn_id: Type.FnId) Common.LowerError!bool {
            const l = self.lowerer;
            const spec = l.fn_specs.items[@backingInt(fn_id)];
            const source = l.solved.lifted.getFn(spec.source);
            const body = switch (source.body) {
                .roc => |body| body,
                .hosted => return false,
            };
            const saved_env = l.type_env;
            defer l.type_env = saved_env;
            try self.addAt(.{ .proc = fn_id }, spec.env);
            try self.addAt(.{ .expr = body }, spec.env);
            while (self.work.pop()) |work_entry| {
                self.env = work_entry.env;
                l.type_env = work_entry.env;
                switch (work_entry.item) {
                    .expr => |id| {
                        if (try self.seen(.expr, id, work_entry.env)) continue;
                        try self.prepareExpr(id);
                    },
                    .pattern => |id| {
                        if (try self.seen(.pattern, id, work_entry.env)) continue;
                        try self.add(.{ .ty = try l.lowerPatTy(id) });
                        try self.preparePattern(id);
                    },
                    .statement => |id| {
                        if (try self.seen(.statement, id, work_entry.env)) continue;
                        const stmt = l.solved.lifted.getStmt(id);
                        switch (stmt) {
                            .uninitialized => |pattern| try self.add(.{ .pattern = pattern }),
                            .let_ => |let_| {
                                if (let_.comptime_site != .none) self.admissible = false;
                                try self.add(.{ .pattern = let_.pat });
                                try self.add(.{ .expr = let_.value });
                            },
                            .expr, .expect, .dbg => |expr| try self.add(.{ .expr = expr }),
                            .return_ => |ret| try self.add(.{ .expr = ret.value }),
                            .crash, .checked_error => {},
                        }
                    },
                    .local => |id| {
                        if (try self.seen(.local, id, work_entry.env)) continue;
                        const ty = try l.lowerLocalTy(id);
                        try self.add(.{ .ty = ty });
                        if (l.recursive_value_locals.contains(id)) {
                            try self.add(.{ .ty = try l.recursiveSlotTypeOfType(ty) });
                            // Binding the local also names its slot at the
                            // runtime backing; see `rememberRecursiveSlotLocalForType`.
                            const runtime_ty = l.runtimeBackingType(ty);
                            if (runtime_ty != ty) try self.add(.{ .ty = try l.recursiveSlotTypeOfType(runtime_ty) });
                        }
                    },
                    .ty => |ty| {
                        if ((try l.prepared_worker_types.getOrPut(ty)).found_existing) continue;
                        try self.prepareType(ty);
                    },
                    .proc => |proc| {
                        if ((try l.prepared_worker_fns.getOrPut(proc)).found_existing) continue;
                        _ = try l.procPlaceholder(proc);
                        const entry = l.fn_entries.items[@backingInt(proc)];
                        const args = l.types.span(entry.args);
                        for (0..args.len) |index| try self.add(.{ .ty = GuardedList.at(args, index) });
                        try self.add(.{ .ty = entry.ret });
                        if (entry.spec.capture_ty.get()) |ty| {
                            try self.add(.{ .ty = ty });
                            if (entry.spec.abi == .erased) _ = try l.frozenCaptureLayout(try l.layoutOfType(ty));
                        }
                        if (entry.capture_arg_ty.get()) |ty| try self.add(.{ .ty = ty });
                        switch (entry.spec.return_reuse) {
                            .none => {},
                            .erased_callable => |capture_ty| if (capture_ty) |ty| {
                                try self.add(.{ .ty = ty });
                            },
                        }
                    },
                }
            }
            return self.admissible;
        }

        fn prepareExpr(self: *WorkerPreparation, id: Lifted.ExprId) Common.LowerError!void {
            const l = self.lowerer;
            const ty = try l.lowerExprTy(id);
            try self.add(.{ .ty = ty });
            try self.add(.{ .ty = try l.lowerExprContextTy(id) });
            const data = l.solved.lifted.getExpr(id).data;
            const view = l.solved.lifted.view();
            switch (data) {
                .static_data_candidate => |candidate| {
                    if (l.staticDataCandidateIsImmediate(candidate, try l.layoutOfType(ty))) {
                        switch (candidate.value) {
                            .runtime => |runtime| try self.add(.{ .expr = runtime }),
                            .stored => Common.invariant("a stored-list candidate has an immediate layout"),
                        }
                    } else self.admissible = false;
                    return;
                },
                .comptime_value, .comptime_exhaustiveness_failed => {
                    self.admissible = false;
                    return;
                },
                .lambda, .def_ref, .fn_def => Common.invariant("pre-lift expression reached Solved-LIR worker preparation"),
                .let_ => |let_| {
                    if (let_.comptime_site != null) self.admissible = false;
                    try self.add(.{ .pattern = let_.bind });
                    try self.add(.{ .expr = let_.value });
                    try self.add(.{ .expr = let_.rest });
                },
                .match_ => |match_| {
                    if (match_.comptime_site != null) self.admissible = false;
                    try self.add(.{ .expr = match_.scrutinee });
                    for (view.branchSpan(match_.branches)) |branch| {
                        try self.add(.{ .pattern = branch.pat });
                        for (view.stmtSpan(branch.bindings)) |stmt| try self.add(.{ .statement = stmt });
                        if (branch.guard.get()) |guard| try self.add(.{ .expr = guard });
                        try self.add(.{ .expr = branch.body });
                    }
                },
                .call_proc => |call| {
                    const callee = Lifted.directCallee(call).local;
                    const callee_env = Instances.referenceEnv(l.solved, id, callee, l.type_env);
                    const target = try l.ensureOwnFnSpec(callee, callee_env, .finite);
                    try self.prepareCall(target, call.is_cold, .direct);
                    try self.addExprs(call.args);
                    for (view.captureOperandSpan(call.captures)) |capture| try self.add(.{ .expr = capture.value });
                    // A call can be lowered at an inherited destination type,
                    // different from its expression type. Prepare both ABIs
                    // permitted by this body's one affine destination shape;
                    // only lowering's destination-demand proof selects reuse,
                    // and only an emitted call makes the target reachable.
                    if (l.solved.lifted.getFn(callee).body == .roc) {
                        switch (self.return_reuse) {
                            .none => {},
                            .erased_callable => |capture_ty| try self.add(.{
                                .proc = try l.ensureOwnFnSpecWithErasedReturnReuse(callee, callee_env, capture_ty),
                            }),
                        }
                    }
                },
                .call_value => |call| {
                    try self.add(.{ .expr = call.callee });
                    try self.addExprs(call.args);
                    const callee_ty = try l.lowerExprContextTy(call.callee);
                    const content = l.types.get(callee_ty);
                    if (content == .callable) {
                        const variants = l.types.fnVariantSpan(content.callable);
                        for (0..variants.len) |index| {
                            try self.prepareCall(GuardedList.at(variants, index).target, false, .callable_variant);
                        }
                    }
                },
                .local => |local| try self.add(.{ .local = local }),
                .typed_boundary => |boundary| try self.add(.{ .expr = boundary.value }),
                .row_widen => |widen| try self.add(.{ .expr = widen.value }),
                .list, .tuple => |items| try self.addExprs(items),
                .record => |fields| for (view.fieldExprSpan(fields)) |field| {
                    try self.add(.{ .expr = field.value });
                },
                .record_update => |update| {
                    try self.add(.{ .expr = update.base });
                    for (view.fieldExprSpan(update.fields)) |field| try self.add(.{ .expr = field.value });
                },
                .tag => |tag| try self.addExprs(tag.payloads),
                .nominal, .dbg, .expect => |child| try self.add(.{ .expr = child }),
                .fn_ref => |ref| for (view.captureOperandSpan(ref.captures)) |capture| {
                    try self.add(.{ .expr = capture.value });
                },
                .low_level => |call| try self.addExprs(call.args),
                .field_access => |field| try self.add(.{ .expr = field.receiver }),
                .tuple_access => |access| try self.add(.{ .expr = access.tuple }),
                .structural_eq => |eq| {
                    try self.add(.{ .expr = eq.lhs });
                    try self.add(.{ .expr = eq.rhs });
                },
                .structural_hash => |hash| {
                    try self.add(.{ .expr = hash.value });
                    try self.add(.{ .expr = hash.hasher });
                },
                .if_ => |if_| {
                    for (view.ifBranchSpan(if_.branches)) |branch| {
                        try self.add(.{ .expr = branch.cond });
                        try self.add(.{ .expr = branch.body });
                    }
                    try self.add(.{ .expr = if_.final_else });
                },
                .uninitialized_payload => |payload| try self.add(.{ .local = payload.condition }),
                .if_initialized_payload => |if_| {
                    try self.add(.{ .expr = if_.cond });
                    try self.add(.{ .local = if_.payload });
                    try self.add(.{ .expr = if_.initialized });
                    try self.add(.{ .expr = if_.uninitialized });
                },
                .try_sequence => |sequence| {
                    try self.add(.{ .expr = sequence.try_expr });
                    try self.add(.{ .local = sequence.ok_local });
                    try self.add(.{ .expr = sequence.ok_body });
                },
                .try_record_sequence => |sequence| {
                    try self.add(.{ .expr = sequence.try_expr });
                    try self.add(.{ .local = sequence.value_local });
                    try self.add(.{ .local = sequence.rest_local });
                    try self.add(.{ .expr = sequence.ok_body });
                },
                .block => |block| {
                    for (view.stmtSpan(block.statements)) |stmt| try self.add(.{ .statement = stmt });
                    try self.add(.{ .expr = block.final_expr });
                },
                .loop_ => |loop| {
                    try self.addLocals(loop.params);
                    try self.addExprs(loop.initial_values);
                    try self.add(.{ .expr = loop.body });
                },
                .break_ => |value| if (value) |expr| {
                    try self.add(.{ .expr = expr });
                },
                .continue_ => |continue_| try self.addExprs(continue_.values),
                .join_point => |join| {
                    try self.addLocals(join.params);
                    try self.addLocals(join.retained);
                    try self.add(.{ .expr = join.body });
                    try self.add(.{ .expr = join.remainder });
                },
                .jump => |jump| {
                    try self.addExprs(jump.args);
                    try self.addLocals(jump.loop_params);
                    try self.addExprs(jump.loop_values);
                },
                .return_ => |ret| try self.add(.{ .expr = ret.value }),
                .expect_err => |expect_err| try self.add(.{ .expr = expect_err.msg }),
                .literal_rejected => |rejected| try self.add(.{ .expr = rejected.msg }),
                .str_lit => |literal| _ = try l.lirStrLiteral(literal),
                .bytes_lit => |literal| if (literal.element == .u8) {
                    _ = try l.lirStrLiteral(literal.literal);
                },
                .unit,
                .@"unreachable",
                .int_lit,
                .frac_f32_lit,
                .frac_f64_lit,
                .dec_lit,
                .uninitialized,
                .crash,
                .checked_error,
                => {},
            }
        }

        /// How a prepared call reaches its target. Lowering inlines a
        /// capturing target only at a direct call, which supplies each
        /// capture value; a callable variant passes its capture payload.
        const PreparedCallKind = enum { direct, callable_variant };

        fn prepareCall(self: *WorkerPreparation, target: Type.FnId, is_cold: bool, kind: PreparedCallKind) Common.LowerError!void {
            try self.add(.{ .proc = target });
            const spec = self.lowerer.fn_specs.items[@backingInt(target)];
            const captures_allowed = kind == .direct or spec.capture_ty == .none;
            if (spec.abi == .finite and captures_allowed and !is_cold and !spec.return_reuse.enabled()) {
                if (try self.lowerer.inlineBodyForKnownCall(target, null)) |body| try self.addAt(.{ .expr = body }, spec.env);
            }
        }

        fn prepareType(self: *WorkerPreparation, ty: Type.TypeId) Common.LowerError!void {
            const l = self.lowerer;
            _ = try l.layoutOfType(ty);
            // A layout graph may already contain a child's layout without
            // registering the child's TypeId (notably erased captures and
            // nominal storage aliases). Close every representation edge.
            switch (l.types.get(ty)) {
                .primitive, .zst, .hole, .erased_capture_ptr => {},
                .box, .list => |elem| try self.add(.{ .ty = elem }),
                .tuple => |span| {
                    const items = l.types.span(span);
                    for (0..items.len) |index| try self.add(.{ .ty = GuardedList.at(items, index) });
                },
                .record => |span| {
                    const fields = l.types.fieldSpan(span);
                    for (0..fields.len) |index| {
                        const field = GuardedList.at(fields, index);
                        try self.add(.{ .ty = field.ty });
                        if (field.value_ty.get()) |value_ty| try self.add(.{ .ty = value_ty });
                    }
                },
                .capture_record => |span| {
                    const fields = l.types.captureFieldSpan(span);
                    for (0..fields.len) |index| {
                        const field = GuardedList.at(fields, index);
                        try self.add(.{ .ty = field.ty });
                        try self.add(.{ .ty = field.storage_ty });
                    }
                },
                .named => |named| if (named.backing.get()) |backing| {
                    try self.add(.{ .ty = backing.ty });
                },
                .tag_union => |span| {
                    const tags = l.types.tagSpan(span);
                    for (0..tags.len) |index| {
                        const payloads = l.types.span(GuardedList.at(tags, index).payloads);
                        for (0..payloads.len) |payload| try self.add(.{ .ty = GuardedList.at(payloads, payload) });
                    }
                },
                .callable, .erased_fn => {
                    const content = l.types.get(ty);
                    const variants = l.types.fnVariantSpan(if (content == .callable) content.callable else content.erased_fn.members);
                    for (0..variants.len) |index| {
                        const variant = GuardedList.at(variants, index);
                        try self.add(.{ .proc = variant.target });
                        if (variant.capture_ty.get()) |capture_ty| {
                            try self.add(.{ .ty = capture_ty });
                        } else if (content == .erased_fn) {
                            // A worker reads a capture-free member's static
                            // callable; only the coordinator adds static data.
                            _ = try l.staticCallableSlot(try l.procPlaceholder(variant.target), try l.layoutOfType(ty));
                        }
                    }
                    if (l.callable_source_fn_map.get(ty)) |source| {
                        const func = l.solved.types.get(source.ty).func;
                        for (l.solved_types.span(func.args)) |arg| try self.add(.{ .ty = try l.lowerType(.{ .ty = arg, .env = source.env }) });
                        try self.add(.{ .ty = try l.lowerType(.{ .ty = func.ret, .env = source.env }) });
                        if (content == .erased_fn) {
                            const abi = l.erasedAbiFn(source);
                            const abi_func = l.solved.types.get(abi.ty).func;
                            for (l.solved_types.span(abi_func.args)) |arg| try self.add(.{ .ty = try l.lowerType(.{ .ty = arg, .env = abi.env }) });
                            try self.add(.{ .ty = try l.lowerType(.{ .ty = abi_func.ret, .env = abi.env }) });
                        }
                    }
                },
            }
        }

        fn addExprs(self: *WorkerPreparation, span: Lifted.Span(Lifted.ExprId)) Common.LowerError!void {
            for (self.lowerer.solved.lifted.view().exprSpan(span)) |expr| try self.add(.{ .expr = expr });
        }

        fn addLocals(self: *WorkerPreparation, span: Lifted.Span(Lifted.TypedLocal)) Common.LowerError!void {
            for (self.lowerer.solved.lifted.view().typedLocalSpan(span)) |local| try self.add(.{ .local = local.local });
        }

        fn preparePattern(self: *WorkerPreparation, id: Lifted.PatId) Common.LowerError!void {
            const view = self.lowerer.solved.lifted.view();
            switch (self.lowerer.solved.lifted.getPat(id).data) {
                .bind => |local| try self.add(.{ .local = local }),
                .as => |as_| {
                    try self.add(.{ .local = as_.local });
                    try self.add(.{ .pattern = as_.pattern });
                },
                .record => |fields| for (view.recordDestructSpan(fields)) |field| {
                    try self.add(.{ .pattern = field.pattern });
                },
                .tuple => |items| for (view.patSpan(items)) |pattern| {
                    try self.add(.{ .pattern = pattern });
                },
                .list => |list| {
                    for (view.patSpan(list.patterns)) |pattern| try self.add(.{ .pattern = pattern });
                    if (list.rest.get()) |rest| if (rest.pattern.get()) |pattern| {
                        _ = try self.lowerer.listRestRangeLayout();
                        try self.add(.{ .pattern = pattern });
                    };
                },
                .tag => |tag| for (view.patSpan(tag.payloads)) |pattern| {
                    try self.add(.{ .pattern = pattern });
                },
                .nominal => |inner| try self.add(.{ .pattern = inner }),
                .str_pattern => |pattern| {
                    _ = try self.lowerer.lirStrLiteral(pattern.prefix);
                    for (view.strPatternStepSpan(pattern.steps)) |step| {
                        _ = try self.lowerer.lirStrLiteral(step.delimiter);
                        if (step.capture.get()) |capture| try self.add(.{ .pattern = capture });
                    }
                },
                .str_lit => |literal| _ = try self.lowerer.lirStrLiteral(literal),
                .wildcard, .int_lit, .dec_lit, .frac_f32_lit, .frac_f64_lit => {},
            }
        }
    };

    fn commitFnBodyShard(self: *Lowerer, shard: *CompletedFnBodyShard) Common.LowerError!void {
        const body_local_count = shard.store.locals.len();
        const next_join_point = std.math.add(
            u32,
            self.next_join_point,
            shard.join_point_count,
        ) catch Common.invariant("Solved-LIR join point identity overflow");
        if (self.parallel_metrics) |metrics| {
            metrics.worker_string_entries_committed +|= shard.store.bodyOwnedStringCount();
            metrics.worker_inline_scopes_committed +|= shard.store.bodyOwnedInlineScopeCount();
            if (self.fn_specs.items[@backingInt(shard.fn_id)].captures.len != 0) {
                metrics.worker_capturing_tasks_committed +|= 1;
            }
            if (self.fn_specs.items[@backingInt(shard.fn_id)].return_reuse.enabled()) {
                metrics.worker_return_reuse_tasks_committed +|= 1;
            }
            if (self.fn_specs.items[@backingInt(shard.fn_id)].abi == .erased) {
                metrics.worker_erased_tasks_committed +|= 1;
            }
            metrics.worker_indirect_call_tasks_committed +|= @intFromBool(shard.features.indirect_call);
            metrics.worker_match_tasks_committed +|= @intFromBool(shard.features.match_);
            metrics.worker_literal_tasks_committed +|= @intFromBool(shard.features.literal);
            metrics.worker_loop_tasks_committed +|= @intFromBool(shard.features.loop);
            metrics.worker_instance_tasks_committed +|= @intFromBool(self.fn_specs.items[@backingInt(shard.fn_id)].env != .global);
        }
        try self.erased_owner_states.ensureUnusedCapacity(self.allocator, body_local_count);
        const appended = self.result.store.appendBodyShard(
            .{
                .store = &shard.store,
                .prefix = shard.prefix,
            },
            shard.body,
            shard.frame_locals,
            self.next_join_point,
        ) catch |err| switch (err) {
            error.OutOfMemory => return error.OutOfMemory,
            error.UnsupportedShardMetadata => Common.invariant("validated Solved-LIR body shard gained unsupported metadata"),
            error.InvalidBodyPrefix => Common.invariant("validated Solved-LIR body shard lost its frozen prefix"),
        };
        for (0..body_local_count) |_| {
            self.erased_owner_states.appendAssumeCapacity(.pending);
        }
        const proc = self.result.store.getProcSpecPtr(shard.proc);
        proc.body = .some(appended.root orelse
            Common.invariant("Solved-LIR committed a Roc procedure without a body"));
        proc.frame_locals = appended.frame_locals;
        proc.stack_probe = shard.stack_probe;
        proc.shapes = shard.shapes;
        proc.tail_calls = .of(if (shard.tail_calls) |sites|
            appended.relocation.tailCalls(shard.prefix, sites)
        else
            null);
        try self.result.store.addBodyChunk(shard.proc, appended.chunk);
        self.next_join_point = next_join_point;
        try self.folded_map_matches.appendSlice(self.allocator, shard.folded_map_matches);
        self.fn_written.items[@backingInt(shard.fn_id)] = true;
    }

    fn lowerStaticInitializer(self: *Lowerer, initializer: StaticInitializerEntry) Common.LowerError!void {
        self.captures.clearRetainingCapacity();
        self.local_map.clearRetainingCapacity();
        self.typed_local_map.clearRetainingCapacity();
        self.local_types.clearRetainingCapacity();
        self.return_forwarding_locals.clearRetainingCapacity();
        self.return_forwarding_ambiguous = false;
        self.return_forwarding_repeatable_depth = 0;

        const saved_ret_ty = self.current_ret_ty;
        const saved_proc_locals = self.current_proc_locals;
        const saved_current_fn = self.current_fn;
        const saved_current_proc = self.current_proc;
        const saved_env = self.type_env;
        var proc_locals = self.lane_scratch.proc_locals.acquire();
        defer self.lane_scratch.proc_locals.release(&proc_locals);
        const single_use_scope = if (builtin.mode == .debug) self.lane_scratch.enterSingleUseScope() else {};
        defer if (builtin.mode == .debug) self.lane_scratch.leaveSingleUseScope(single_use_scope);
        defer {
            self.current_ret_ty = saved_ret_ty;
            self.current_proc_locals = saved_proc_locals;
            self.current_fn = saved_current_fn;
            self.current_proc = saved_current_proc;
            self.type_env = saved_env;
        }
        self.type_env = initializer.env;

        var aggregates = AggregateBindings.init(self.allocator);
        defer aggregates.deinit();
        const saved_aggregates = self.aggregate_bindings;
        self.aggregate_bindings = &aggregates;
        defer self.aggregate_bindings = saved_aggregates;
        self.current_ret_ty = initializer.ty;
        self.current_proc_locals = &proc_locals;
        self.current_fn = null;
        self.current_proc = initializer.proc;
        // The initializer body is the user expression; its return is procedure
        // scaffolding that carries the initializer expression's provenance.
        const where = try self.bodySite(initializer.expr);

        // A recursive type can have a different representation at a nested
        // occurrence than at its graph root (for example, the occurrence is a
        // box while the root is a tag union). The request already carries that
        // exact layout in the initializer proc; lower directly into it instead
        // of reconstructing the root layout from the logical type.
        const ret_layout = self.result.store.getProcSpecImmediate(initializer.proc).ret_layout;
        const body_mark = self.result.store.bodyMark();
        const ret_local = try self.addLocalForLayout(ret_layout);
        const ret_stmt = try self.result.store.addCFStmt(.{ .ret = .{ .value = ret_local } }, where.scaffold());
        const erased_owner_use_start = self.erased_call_owner_uses.items.len;
        const body = try self.lowerExprIntoAtType(where, ret_local, initializer.expr, initializer.ty, ret_stmt);
        if (self.return_forwarding_repeatable_depth != 0) {
            Common.invariant("static initializer lowering left a repeatable return-forwarding region active");
        }
        try self.resolveErasedCallOwnerUses(erased_owner_use_start);
        const frame_locals = try self.writeFrameLocals(&proc_locals);
        const proc = self.result.store.getProcSpecPtr(initializer.proc);
        proc.body = .some(body);
        proc.shapes = proc.shapes.merged(self.result.store.shapes);
        proc.frame_locals = frame_locals;
        proc.stack_probe = self.stackProbeForProc(proc.args, proc.frame_locals, proc.ret_layout);
        try self.result.store.recordBodyChunk(initializer.proc, body_mark);
    }

    fn lowerFnSpec(self: *Lowerer, fn_id: Type.FnId, spec: FnSpec) Common.LowerError!?LoweredFnBody {
        var aggregates = AggregateBindings.init(self.allocator);
        defer aggregates.deinit();
        const saved_aggregates = self.aggregate_bindings;
        self.aggregate_bindings = &aggregates;
        defer self.aggregate_bindings = saved_aggregates;
        const proc_id = try self.procPlaceholder(fn_id);
        // A body lowered on a worker is a body shard, which its commit
        // records as one chunk; here the body is the rows appended from
        // this mark on.
        const body_mark: ?LirStore.BodyMark = if (self.worker_callback) null else self.result.store.bodyMark();
        // The store accumulates this body's shapes from the statements it
        // appends; a body lowered inside another body keeps its own set.
        const saved_shapes = self.result.store.shapes;
        self.result.store.shapes = .{};
        defer self.result.store.shapes = saved_shapes;
        const entry = self.fn_entries.items[@backingInt(fn_id)];
        const source_fn = self.solved.lifted.getFn(spec.source);
        var lowered_body: ?LoweredFnBody = null;

        self.captures.clearRetainingCapacity();
        self.local_map.clearRetainingCapacity();
        self.typed_local_map.clearRetainingCapacity();
        self.local_types.clearRetainingCapacity();
        self.return_forwarding_locals.clearRetainingCapacity();
        self.return_forwarding_ambiguous = false;
        self.return_forwarding_repeatable_depth = 0;

        // Body lowering appends local spans, so keep proc arguments independent
        // of the guarded span store before any recursive lowering begins.
        const proc_args = try GuardedList.dupe(
            self.allocator,
            LIR.LocalId,
            self.result.store.getLocalSpan(self.result.store.getProcSpecImmediate(proc_id).args),
        );
        defer self.allocator.free(proc_args);
        const saved_env = self.type_env;
        defer self.type_env = saved_env;
        self.type_env = spec.env;
        const solved_fn_ty = spec.solved_fn_ty;
        const fn_content = self.solved.types.get(solved_fn_ty.ty);
        if (fn_content != .func) Common.invariant("direct Lambda Mono function table contains a non-function type");
        const func = fn_content.func;
        const solved_args = self.solved_types.span(func.args);
        const lifted_args = self.solved.lifted.typedLocalSpan(source_fn.args);
        if (solved_args.len != lifted_args.len) Common.invariant("direct Lambda Mono function arity changed after Lambda Solved");
        if (proc_args.len < lifted_args.len) Common.invariant("direct Lambda Mono proc placeholder had too few arguments");

        for (0..lifted_args.len) |i| {
            const arg = GuardedList.at(lifted_args, i);
            const proc_arg = GuardedList.at(proc_args, i);
            const arg_ty = try self.lowerType(.{ .ty = GuardedList.at(solved_args, i), .env = solved_fn_ty.env });
            try self.local_map.put(arg.local, proc_arg);
            try self.typed_local_map.put(.{
                .local = arg.local,
                .ty = arg_ty,
            }, proc_arg);
            try self.local_types.put(proc_arg, arg_ty);
        }

        switch (spec.abi) {
            .finite => {
                const expected_args = lifted_args.len +
                    @as(usize, @intFromBool(spec.capture_ty != .none)) +
                    @as(usize, @intFromBool(spec.return_reuse.enabled()));
                if (proc_args.len != expected_args) Common.invariant("finite proc placeholder had wrong internal arity");
                if (spec.capture_ty.get()) |capture_ty| {
                    try self.bindCaptureRecord(spec.captures, capture_ty, .{ .record = GuardedList.at(proc_args, lifted_args.len) });
                }
            },
            .erased => {
                if (proc_args.len != lifted_args.len + 2) Common.invariant("erased proc placeholder had wrong arity");
            },
        }

        switch (source_fn.body) {
            .roc => |body_expr| {
                const tail_calls = &self.tail_call_scratch;
                tail_calls.reset(proc_id);
                const saved_tail_builder = self.result.store.tail_call_builder;
                self.result.store.tail_call_builder = tail_calls;
                defer self.result.store.tail_call_builder = saved_tail_builder;
                const saved_ret_ty = self.current_ret_ty;
                const saved_proc_locals = self.current_proc_locals;
                const saved_current_fn = self.current_fn;
                const saved_current_proc = self.current_proc;
                const saved_erased_reuse = self.current_erased_reuse;
                var proc_locals = self.lane_scratch.proc_locals.acquire();
                defer self.lane_scratch.proc_locals.release(&proc_locals);
                const single_use_scope = if (builtin.mode == .debug) self.lane_scratch.enterSingleUseScope() else {};
                defer if (builtin.mode == .debug) self.lane_scratch.leaveSingleUseScope(single_use_scope);

                self.current_proc_locals = &proc_locals;
                self.current_ret_ty = entry.ret;
                self.current_fn = fn_id;
                self.current_proc = proc_id;
                self.current_erased_reuse = switch (spec.abi) {
                    .erased => if (try self.erasedResultDemand(entry.ret) == .single_slot)
                        GuardedList.at(proc_args, lifted_args.len + 1)
                    else
                        null,
                    .finite => if (spec.return_reuse.enabled())
                        GuardedList.at(proc_args, lifted_args.len + @as(usize, @intFromBool(spec.capture_ty != .none)))
                    else
                        null,
                };
                defer {
                    self.current_ret_ty = saved_ret_ty;
                    self.current_proc_locals = saved_proc_locals;
                    self.current_fn = saved_current_fn;
                    self.current_proc = saved_current_proc;
                    self.current_erased_reuse = saved_erased_reuse;
                }

                try self.noteLocalSpan(self.result.store.getProcSpecImmediate(proc_id).args);

                // An erased procedure reads its capture record once, at entry,
                // into a record its body reads like any other capture record.
                var capture_record: ?LIR.LocalId = null;
                if (spec.capture_ty.get()) |capture_ty| switch (spec.abi) {
                    .finite => {},
                    .erased => {
                        const record = try self.addTemp(capture_ty);
                        try self.bindCaptureRecord(spec.captures, capture_ty, .{ .record = record });
                        capture_record = record;
                    },
                };

                const erased_owner_use_start = self.erased_call_owner_uses.items.len;
                var where = try self.bodySite(body_expr);
                where.owner = self.solved.instances.specFn(spec.source, spec.env);
                var body = try self.lowerExprReturn(where, body_expr, entry.ret);
                if (self.return_forwarding_repeatable_depth != 0) {
                    Common.invariant("function lowering left a repeatable return-forwarding region active");
                }
                if (capture_record) |record| {
                    body = try self.lowerErasedCaptureLoadInto(
                        where,
                        record,
                        GuardedList.at(proc_args, lifted_args.len),
                        GuardedList.at(proc_args, lifted_args.len + 1),
                        body,
                    );
                }
                try self.resolveErasedCallOwnerUses(erased_owner_use_start);

                const frame_locals = try self.writeFrameLocals(&proc_locals);
                const proc = self.result.store.getProcSpec(proc_id);
                lowered_body = .{
                    .body = body,
                    .frame_locals = frame_locals,
                    .stack_probe = self.stackProbeForProc(proc.args, frame_locals, proc.ret_layout),
                    .tail_calls = try tail_calls.finish(&self.result.store),
                    .shapes = self.result.store.shapes,
                };
                if (!self.worker_callback) {
                    const proc_ptr = self.result.store.getProcSpecPtr(proc_id);
                    proc_ptr.body = .some(body);
                    proc_ptr.frame_locals = frame_locals;
                    proc_ptr.stack_probe = lowered_body.?.stack_probe;
                    proc_ptr.tail_calls = .of(lowered_body.?.tail_calls);
                    proc_ptr.shapes = lowered_body.?.shapes;
                    try self.result.store.recordBodyChunk(proc_id, body_mark.?);
                }
            },
            .hosted => {
                const proc = self.result.store.getProcSpec(proc_id);
                if (proc.hosted.get() == null and !proc.external) {
                    Common.invariant("hosted function reached direct LIR without hosted metadata");
                }
            },
        }

        if (!self.worker_callback) {
            self.fn_written.items[@backingInt(fn_id)] = true;
        }
        return lowered_body;
    }

    fn hostedProcForSource(self: *Lowerer, source: ?Mono.FnTemplate) Common.LowerError!?LIR.HostedProc {
        const template = source orelse return null;
        return try self.hostedProcForTemplate(template);
    }

    fn hostedProcForTemplate(self: *Lowerer, source: Mono.FnTemplate) Common.LowerError!?LIR.HostedProc {
        const hosted = if (source.fn_def == .local_hosted)
            source.fn_def.local_hosted
        else if (source.fn_def == .imported_hosted)
            source.fn_def.imported_hosted
        else
            return null;
        return .{
            .symbol = try self.result.store.insertString(
                self.solved.lifted.names.externalSymbolNameText(hosted.external_symbol_name),
            ),
            .dispatch_index = hosted.dispatch_index,
        };
    }

    /// `fn_id`'s own function type at instance `env`.
    fn ownFnType(self: *const Lowerer, fn_id: Lifted.FnId, env: Env) Ref {
        const solved_fn_ty = self.resolveRef(.{ .ty = self.solved.fn_tys.items[@backingInt(fn_id)], .env = env });
        if (self.solved.types.get(solved_fn_ty.ty) != .func) Common.invariant("direct Lambda Mono function table contains a non-function type");
        return solved_fn_ty;
    }

    fn ensureOwnFnSpec(self: *Lowerer, fn_id: Lifted.FnId, env: Env, abi: CaptureAbi) Common.LowerError!Type.FnId {
        return try self.ensureFnSpec(fn_id, env, self.ownFnType(fn_id, env), abi, try self.ownCaptureSpanForFn(fn_id, env), .none);
    }

    fn ensureOwnFnSpecWithErasedReturnReuse(
        self: *Lowerer,
        fn_id: Lifted.FnId,
        env: Env,
        capture_ty: ?Type.TypeId,
    ) Common.LowerError!Type.FnId {
        return try self.ensureFnSpec(
            fn_id,
            env,
            self.ownFnType(fn_id, env),
            .finite,
            try self.ownCaptureSpanForFn(fn_id, env),
            .{ .erased_callable = capture_ty },
        );
    }

    fn markReachableFn(self: *Lowerer, fn_id: Type.FnId) Common.LowerError!LIR.LirProcSpecId {
        const index = @backingInt(fn_id);
        if (index >= self.fn_entries.items.len) Common.invariant("direct LIR reachability referenced a missing function spec");
        if (self.worker_callback) {
            const proc = self.fn_entries.items[index].proc.get() orelse
                self.missingWorkerPreparation("Solved-LIR worker reached a function without a prepared procedure");
            try self.noteWorkerDiscoveredFn(fn_id);
            return proc;
        }
        const proc = try self.procPlaceholder(fn_id);
        if (self.fn_reachable.items[index]) return proc;
        self.fn_reachable.items[index] = true;
        // Specializations sharing this proc queue its body under the owner,
        // whichever of them an emitted reference reaches first.
        const owner = self.fn_entries.items[index].proc_owner.get() orelse
            Common.invariant("direct LIR proc placeholder had no lowering owner");
        const owner_index = @backingInt(owner);
        if (self.fn_entries.items[owner_index].body_queued) return proc;
        try self.fn_reach_queue.append(self.allocator, owner);
        self.fn_entries.items[owner_index].body_queued = true;
        return proc;
    }

    fn procPlaceholder(self: *Lowerer, fn_id: Type.FnId) Common.LowerError!LIR.LirProcSpecId {
        const index = @backingInt(fn_id);
        if (self.fn_entries.items[index].proc.get()) |existing| return existing;
        if (self.worker_callback) {
            try self.noteWorkerDiscoveredFn(fn_id);
            self.missingWorkerPreparation("Solved-LIR worker requested an unprepared procedure placeholder");
        }
        return try self.finalizeFnProc(fn_id);
    }

    fn noteWorkerDiscoveredFn(self: *Lowerer, fn_id: Type.FnId) Common.LowerError!void {
        if (!self.worker_callback) Common.invariant("coordinator recorded a worker-only reachability discovery");
        for (self.worker_discovered_fns.items) |existing| {
            if (existing == fn_id) return;
        }
        try self.worker_discovered_fns.append(self.allocator, fn_id);
    }

    fn missingWorkerPreparation(self: *const Lowerer, comptime message: []const u8) noreturn {
        if (!self.worker_callback) Common.invariant("coordinator reported missing worker preparation");
        Common.invariant(message);
    }

    fn finalizeFnProc(self: *Lowerer, fn_id: Type.FnId) Common.LowerError!LIR.LirProcSpecId {
        const index = @backingInt(fn_id);
        var entry = self.fn_entries.items[index];
        const spec = entry.spec;
        const source_fn = self.solved.lifted.getFn(spec.source);
        if (spec.return_reuse.enabled()) switch (source_fn.body) {
            .roc => {},
            .hosted => Common.invariant("hosted function acquired an internal erased-return reuse ABI"),
        };
        const arg_tys = self.types.span(entry.args);
        const lifted_args = self.solved.lifted.typedLocalSpan(source_fn.args);
        if (arg_tys.len != lifted_args.len) Common.invariant("direct Lambda Mono function arity changed after Lambda Solved");

        const identity = try self.procIdentity(spec, entry);
        const source_template = self.solved.lifted.fnSource(spec.source);
        const code_key = if (self.site_code_keys) procCodeKey(source_template, identity) else null;
        if (self.procs_by_identity.get(identity)) |owner| {
            // Another specialization interned this procedure. Share its proc;
            // the owner's reach-queue entry lowers the body once, whether the
            // owner or this spec is the first one an emitted reference reaches.
            const existing = self.fn_entries.items[@backingInt(owner)].proc.get() orelse
                Common.invariant("direct LIR proc identity owner had no proc");
            entry.proc = .some(existing);
            entry.proc_owner = .some(owner);
            self.fn_entries.items[index] = entry;
            return existing;
        }

        const arg_count = lifted_args.len + switch (spec.abi) {
            .finite => (if (entry.capture_arg_ty == .none) @as(usize, 0) else 1) +
                @as(usize, @intFromBool(spec.return_reuse.enabled())),
            .erased => 2,
        };
        const arg_locals = try self.allocator.alloc(LIR.LocalId, arg_count);
        defer self.allocator.free(arg_locals);

        for (0..arg_tys.len) |i| {
            const arg_ty = GuardedList.at(arg_tys, i);
            arg_locals[i] = try self.addLocalForLayout(try self.layoutOfType(arg_ty));
        }
        if (entry.capture_arg_ty.get()) |capture_arg_ty| {
            arg_locals[lifted_args.len] = try self.addLocalForLayout(try self.layoutOfType(capture_arg_ty));
        }
        if (spec.abi == .finite and spec.return_reuse.enabled()) {
            const reuse_index = lifted_args.len + @as(usize, @intFromBool(entry.capture_arg_ty != .none));
            arg_locals[reuse_index] = try self.addLocalForLayout(try self.result.layouts.insertErasedCallable());
        }
        if (spec.abi == .erased) {
            if (spec.return_reuse.enabled()) Common.invariant("erased proc carried a second return-reuse specialization");
            arg_locals[lifted_args.len + 1] = try self.addLocalForLayout(try self.result.layouts.insertErasedCallable());
        }

        const proc_loc: base.SourceLoc = switch (source_fn.body) {
            .roc => self.solved.lifted.fnIdentity(spec.source).decl_loc,
            .hosted => base.SourceLoc.none,
        };
        const args_span = try self.result.store.addLocalSpan(arg_locals);
        const ret_layout = try self.layoutOfType(entry.ret);
        const erased_reuse_arg = switch (spec.abi) {
            .erased => arg_locals[lifted_args.len + 1],
            .finite => if (spec.return_reuse.enabled())
                arg_locals[lifted_args.len + @as(usize, @intFromBool(entry.capture_arg_ty != .none))]
            else
                null,
        };
        const proc = try self.result.store.addProcSpec(.{
            .name = lirSymbol(entry.symbol),
            .identity = identity,
            .args = args_span,
            .erased_reuse_arg = .of(erased_reuse_arg),
            .erased_call_args = if (spec.abi == .erased)
                .some(try self.erasedCallArgsPlan(arg_locals[0..lifted_args.len]))
            else
                .none,
            .body = .none,
            .ret_layout = ret_layout,
            .erased_capture_arg = if (spec.abi == .erased) .some(arg_locals[lifted_args.len]) else .none,
            .abi = if (spec.abi == .erased) .erased_callable else .roc,
            .hosted = .of(try self.hostedProcForSource(source_template)),
            .code_key = code_key,
            .stack_probe = self.stackProbeForProc(args_span, LIR.LocalSpan.empty(), ret_layout),
        }, proc_loc);
        if (self.solved.lifted.procDebugName(source_fn.symbol)) |name| {
            try self.result.store.setProcDebugName(proc, self.solved.lifted.names.exportNameText(name));
        }
        try self.procs_by_identity.putNoClobber(identity, fn_id);
        entry.proc = .some(proc);
        entry.proc_owner = .some(fn_id);
        self.fn_entries.items[index] = entry;
        return proc;
    }

    fn sourceFnForSymbol(self: *const Lowerer, symbol: Common.Symbol) Lifted.FnId {
        return self.source_symbols.get(symbol) orelse
            Common.invariant("direct Lambda Mono callable member referenced a missing lifted function symbol");
    }

    fn captureSpan(self: *const Lowerer, span: CaptureSpanId) []const SolvedType.Capture {
        return switch (span.source) {
            .solved => self.solved_types.captureSpan(.{ .start = span.start, .len = span.len }),
            .own => self.own_captures.items[span.start..][0..span.len],
        };
    }

    /// `fn_id`'s own captures, whose types read under instance `env`.
    fn ownCaptureSpanForFn(self: *Lowerer, fn_id: Lifted.FnId, env: Env) std.mem.Allocator.Error!CaptureSpanId {
        var span = try self.ownCaptureSpan(fn_id);
        span.env = env;
        return span;
    }

    /// `fn_id`'s own capture slots, read in the global environment.
    fn ownCaptureSpan(self: *Lowerer, fn_id: Lifted.FnId) std.mem.Allocator.Error!CaptureSpanId {
        const raw_fn = @backingInt(fn_id);
        if (raw_fn >= self.own_capture_spans.len) Common.invariant("own capture span requested for a missing lifted function");
        if (self.own_capture_spans[raw_fn].get()) |existing| return existing;

        const fn_ = self.solved.lifted.getFn(fn_id);
        const capture_locals = self.solved.lifted.typedLocalSpan(fn_.captures);
        if (capture_locals.len == 0) {
            const empty = CaptureSpanId.fromOwn(0, 0, .global);
            self.own_capture_spans[raw_fn] = .some(empty);
            return empty;
        }

        const start: u32 = @intCast(self.own_captures.items.len);
        errdefer self.own_captures.shrinkRetainingCapacity(@intCast(start));

        try self.own_captures.ensureUnusedCapacity(self.allocator, capture_locals.len);
        for (0..capture_locals.len) |index| {
            const capture = GuardedList.at(capture_locals, index);
            const local = self.solved.lifted.getLocal(capture.local);
            self.own_captures.appendAssumeCapacity(.{
                .local = capture.local,
                .symbol = local.symbol,
                .binder = .of(local.identity.binder()),
                .capture_id = .of(local.identity.captureId()),
                .checked_capture_id = .of(local.identity.checkedCaptureId()),
                .capture_kind = local.capture_kind,
                .ty = self.solved.local_tys.items[@backingInt(capture.local)],
            });
        }

        const span = CaptureSpanId.fromOwn(start, @intCast(capture_locals.len), .global);
        self.own_capture_spans[raw_fn] = .some(span);
        return span;
    }

    fn bindCaptureRecord(self: *Lowerer, captures_id: CaptureSpanId, capture_ty: Type.TypeId, source: CaptureSource) Common.LowerError!void {
        const captures = self.captureSpan(captures_id);
        const capture_content = self.types.get(capture_ty);
        if (capture_content != .capture_record) Common.invariant("function capture argument was not a capture record");
        const fields = self.types.captureFieldSpan(capture_content.capture_record);
        if (captures.len != fields.len) Common.invariant("function capture argument arity differed from capture slots");

        for (0..captures.len) |index| {
            const capture = GuardedList.at(captures, index);
            const field = GuardedList.at(fields, index);
            if (capture.capture_id != field.capture_id) {
                Common.invariant("function capture argument fields differed from capture slots");
            }
            try self.captures.put(capture.local, .{
                .source = source,
                .record_ty = capture_ty,
                .symbol = capture.symbol,
                .ty = field.ty,
                .storage_ty = field.storage_ty,
            });
        }
    }

    fn lowerLocalInto(self: *Lowerer, where: LowerSite, target: LIR.LocalId, local: Lifted.LocalId, ty: Type.TypeId, next: LIR.CFStmtId) Common.LowerError!LIR.CFStmtId {
        if (try self.materializeRecordBinding(local)) |source| {
            try self.noteReturnForwardingLocal(target, source.local);
            return try self.assignTypedBoundary(where, target, ty, source.local, source.ty, next);
        }
        if (self.typed_local_map.get(.{ .local = local, .ty = ty })) |source| {
            try self.noteLocal(source);
            try self.noteReturnForwardingLocal(target, source);
            return try self.assignTypedBoundary(where, target, ty, source, ty, next);
        }
        if (self.local_map.get(local)) |source| {
            try self.noteLocal(source);
            // The parameter or inlined argument carries its producer's
            // specialization, not necessarily the type of this body use.
            const source_ty = self.boundLocalType(source);
            try self.noteReturnForwardingLocal(target, source);
            return try self.assignTypedBoundary(where, target, ty, source, source_ty, next);
        }
        // A current lexical binding is authoritative over an enclosing capture.
        // Wrapper inlining installs the callee arguments in `local_map`; nested
        // functions can otherwise resolve those exact locals through their own
        // capture table and incorrectly read the pre-call values.
        if (try self.captureBindingForLocal(local)) |capture| {
            return try self.lowerCaptureBindingInto(where, target, capture, next);
        }
        const source = try self.bindUnboundLocal(local);
        const source_ty = try self.lowerLocalTy(local);
        try self.noteReturnForwardingLocal(target, source);
        return try self.assignTypedBoundary(where, target, ty, source, source_ty, next);
    }

    fn noteReturnForwardingLocal(
        self: *Lowerer,
        target: LIR.LocalId,
        source: LIR.LocalId,
    ) Common.LowerError!void {
        if (self.return_forwarding_repeatable_depth != 0) return;
        if (self.current_return_target != target) return;
        const target_layout = self.result.store.getLocal(target).layout_idx;
        const source_layout = self.result.store.getLocal(source).layout_idx;
        // Equal committed layouts make assignTypedBoundary emit one explicit
        // local alias. Layout similarity alone is not allocation provenance.
        if (target_layout != source_layout) return;
        try self.noteReturnForwardingSource(source);
    }

    fn noteReturnForwardingSource(self: *Lowerer, source: LIR.LocalId) Common.LowerError!void {
        if (self.return_forwarding_repeatable_depth != 0) return;
        const existing_candidates = self.return_forwarding_locals.count();
        const candidate = try self.return_forwarding_locals.getOrPut(source);
        if (!candidate.found_existing) {
            candidate.value_ptr.* = {};
            if (existing_candidates != 0) self.return_forwarding_ambiguous = true;
        }
    }

    fn captureBindingForLocal(self: *Lowerer, local: Lifted.LocalId) Common.LowerError!?CaptureBinding {
        if (self.captures.get(local)) |capture| return capture;

        var found: ?CaptureBinding = null;
        var iterator = self.captures.iterator();
        while (iterator.next()) |entry| {
            if (!self.captureLocalMatchesLocal(local, entry.key_ptr.*)) continue;
            if (!try self.liftedLocalTypesMatch(local, entry.key_ptr.*)) continue;
            if (found != null) Common.invariant("lifted local matched multiple capture bindings");
            found = entry.value_ptr.*;
        }
        return found;
    }

    fn captureLocalMatchesLocal(self: *Lowerer, local_id: Lifted.LocalId, capture_local: Lifted.LocalId) bool {
        if (local_id == capture_local) return true;

        // A body reference and a capture slot name the same captured binding
        // iff they carry the same CaptureId (the exact join key that
        // survives specialization/cloning). This is only used to search a
        // function's own capture set, where CaptureIds are unique.
        const local = self.solved.lifted.getLocal(local_id);
        const capture = self.solved.lifted.getLocal(capture_local);
        return local.identity.captureId() != null and capture.identity.captureId() != null and local.identity.captureId().? == capture.identity.captureId().?;
    }

    /// Whether two lifted locals are aliases of the same lowered binding, used
    /// to collapse locals that spec_constr cloning produced for one value. This
    /// is a general local-identity remap, NOT a capture join: it must match by
    /// the per-binding symbol, because CaptureId is deliberately coarser than a
    /// symbol (a mutable variable's loop-carried instances all share one
    /// captured-binder CaptureId yet are distinct lowered bindings).
    fn aliasedLocalMatches(self: *Lowerer, local_id: Lifted.LocalId, other: Lifted.LocalId) bool {
        if (local_id == other) return true;
        const local = self.solved.lifted.getLocal(local_id);
        const alias = self.solved.lifted.getLocal(other);
        return local.symbol == alias.symbol;
    }

    fn lowerCaptureBindingInto(self: *Lowerer, where: LowerSite, target: LIR.LocalId, capture: CaptureBinding, next: LIR.CFStmtId) Common.LowerError!LIR.CFStmtId {
        const field_index = self.captureFieldIndex(capture.record_ty, capture.symbol);
        if (self.isZstLocal(target)) return try self.assignZst(where, target, next);

        const record_local = switch (capture.source) {
            .record => |local| local,
        };
        return try self.assignTypedRefRead(
            where,
            target,
            capture.ty,
            capture.storage_ty,
            self.localFieldLayout(record_local, field_index),
            LIR.RefOp.field(record_local, field_index),
            next,
        );
    }

    /// Load an erased frame's capture record. Backends read the capture bytes
    /// through `ptr`; `owner` is the frame's reuse argument, the allocation
    /// those bytes live in whenever the caller transferred it. ARC reads the
    /// record out of `owner` as `Box.unbox` reads a payload out of its box:
    /// borrowing while `owner` stays live (a repack of the allocation as the
    /// result), and otherwise taking the captures as `owner` dies at the
    /// load, so the record is an owned container whose fields the body takes.
    fn lowerErasedCaptureLoadInto(
        self: *Lowerer,
        where: LowerSite,
        target: LIR.LocalId,
        ptr: LIR.LocalId,
        owner: LIR.LocalId,
        next: LIR.CFStmtId,
    ) Common.LowerError!LIR.CFStmtId {
        return try self.result.store.addCFStmt(.{ .assign_low_level = .{
            .target = target,
            .op = .erased_capture_load,
            .rc_effect = try self.result.store.addRcEffect(LIR.LowLevel.erased_capture_load.rcEffect()),
            .args = try self.result.store.addLocalSpan(&[_]LIR.LocalId{ ptr, owner }),
            .next = next,
        } }, where.source());
    }

    /// The captures of the member a function reference at `expr_id` builds:
    /// the first member of its callable naming `fn_id` at instance
    /// `fn_env`, which is the member the set keeps for that function.
    fn memberCapturesForExpr(self: *Lowerer, expr_id: Lifted.ExprId, fn_id: Lifted.FnId, fn_env: Env) CaptureSpanId {
        const fn_symbol = self.solved.lifted.getFn(fn_id).symbol;
        const expr_ty = self.resolveRef(self.bodyRef(self.solved.expr_tys.items[@backingInt(expr_id)]));
        const expr_content = self.solved.types.get(expr_ty.ty);
        const callable = if (expr_content == .func)
            self.resolveRef(.{ .ty = expr_content.func.callable, .env = expr_ty.env })
        else if (expr_content == .lambda_set or expr_content == .erased)
            expr_ty
        else
            Common.invariant("function reference expression had no callable Lambda Solved type");
        const callable_content = self.solved.types.get(callable.ty);
        const members = if (callable_content == .lambda_set)
            callable_content.lambda_set
        else if (callable_content == .erased)
            callable_content.erased.members
        else
            Common.invariant("function reference callable slot was unresolved before direct Lambda Mono");
        for (self.solved_types.memberSpan(members)) |member| {
            if (member.lambda != fn_symbol) continue;
            if (Instances.memberEnv(self.solved, member, callable.env) != fn_env) continue;
            return CaptureSpanId.fromSolved(member.captures, callable.env);
        }
        Common.invariant("function reference callable slot did not contain referenced function");
    }

    fn capturesForFn(self: *Lowerer, fn_id: Lifted.FnId, env: Env) std.mem.Allocator.Error!CaptureSpanId {
        return try self.ownCaptureSpanForFn(fn_id, env);
    }

    fn erasedCapturePtrType(self: *Lowerer) Common.LowerError!Type.TypeId {
        if (self.erased_capture_ptr_ty) |ty| return ty;
        const ty = try self.types.add(.erased_capture_ptr);
        self.erased_capture_ptr_ty = ty;
        return ty;
    }

    fn captureFieldStorageType(self: *Lowerer, capture: SolvedType.Capture, env: Env, ty: Type.TypeId) Common.LowerError!Type.TypeId {
        if (!self.captureUsesRecursiveSlotStorage(capture)) return ty;
        return try self.recursiveSlotTypeForStorage(ty, try self.solvedRecursiveSlotStorage(.{ .ty = capture.ty, .env = env }));
    }

    fn captureUsesRecursiveSlotStorage(self: *Lowerer, capture: SolvedType.Capture) bool {
        if (self.recursive_value_locals.contains(capture.local)) return true;
        if (capture.capture_id.get()) |capture_id| {
            if (self.recursive_value_capture_ids.contains(capture_id)) return true;
        }
        if (capture.checked_capture_id.get()) |capture_id| {
            if (self.recursive_value_capture_ids.contains(capture_id)) return true;
        }
        return false;
    }

    fn lowerExprTy(self: *Lowerer, expr_id: Lifted.ExprId) Common.LowerError!Type.TypeId {
        return try self.lowerType(self.bodyRef(self.solved.expr_tys.items[@backingInt(expr_id)]));
    }

    /// A type of the lifted body being lowered.
    fn bodyRef(self: *const Lowerer, ty: SolvedType.TypeVarId) Ref {
        return .{ .ty = ty, .env = self.type_env };
    }

    fn resolveRef(self: *const Lowerer, ref: Ref) Ref {
        return Instances.resolve(self.solved, ref);
    }

    /// The lowered type of a resolved reference, once it is lowered.
    fn loweredType(self: *const Lowerer, resolved: Ref) ?Type.TypeId {
        if (resolved.env == .global) return self.type_map.get(resolved.ty);
        return self.instance_type_map.get(resolved);
    }

    fn putLoweredType(self: *Lowerer, resolved: Ref, ty: Type.TypeId) Common.LowerError!void {
        if (resolved.env == .global) return self.type_map.put(resolved.ty, ty);
        try self.instance_type_map.put(self.allocator, resolved, ty);
    }

    /// The type an expression is read at: an access path's type follows the
    /// path from its root's type. The path is walked iteratively, from its
    /// innermost link whose type is already known.
    fn lowerExprContextTy(self: *Lowerer, expr_id: Lifted.ExprId) Common.LowerError!Type.TypeId {
        var path: std.ArrayList(Lifted.ExprId) = .empty;
        defer path.deinit(self.allocator);
        var root = expr_id;
        var known: ?Type.TypeId = null;
        while (true) {
            if (self.expr_context_tys.get(root, self.type_env)) |ty| {
                known = ty;
                break;
            }
            switch (self.solved.lifted.getExpr(root).data) {
                .field_access => |field| {
                    try path.append(self.allocator, root);
                    root = field.receiver;
                },
                .tuple_access => |access| {
                    try path.append(self.allocator, root);
                    root = access.tuple;
                },
                .local, .unit, .@"unreachable", .int_lit, .frac_f32_lit, .frac_f64_lit, .dec_lit, .str_lit, .bytes_lit, .static_data_candidate, .comptime_value, .typed_boundary, .row_widen, .list, .tuple, .record, .record_update, .tag, .nominal, .let_, .lambda, .def_ref, .fn_def, .fn_ref, .call_value, .call_proc, .low_level, .structural_eq, .structural_hash, .match_, .if_, .uninitialized, .uninitialized_payload, .if_initialized_payload, .try_sequence, .try_record_sequence, .block, .loop_, .break_, .continue_, .join_point, .jump, .return_, .crash, .checked_error, .comptime_exhaustiveness_failed, .dbg, .expect_err, .expect, .literal_rejected => break,
            }
        }
        var ty = known orelse try self.lowerExprTy(root);
        var index = path.items.len;
        while (index > 0) {
            index -= 1;
            switch (self.solved.lifted.getExpr(path.items[index]).data) {
                .field_access => |field| {
                    const segments = self.solved.lifted.fieldAccessSegmentSpan(field.segments);
                    if (segments.len == 0) Common.invariant("field access path had no segments");
                    for (0..segments.len) |segment_index| {
                        const segment = GuardedList.at(segments, segment_index);
                        ty = self.recordFieldType(ty, segment.field);
                    }
                },
                .tuple_access => |access| {
                    const items = self.tupleItemTypes(ty);
                    if (access.elem_index >= items.len) Common.invariant("tuple access index exceeded tuple type");
                    ty = GuardedList.at(items, @intCast(access.elem_index));
                },
                .local, .unit, .@"unreachable", .int_lit, .frac_f32_lit, .frac_f64_lit, .dec_lit, .str_lit, .bytes_lit, .static_data_candidate, .comptime_value, .typed_boundary, .row_widen, .list, .tuple, .record, .record_update, .tag, .nominal, .let_, .lambda, .def_ref, .fn_def, .fn_ref, .call_value, .call_proc, .low_level, .structural_eq, .structural_hash, .match_, .if_, .uninitialized, .uninitialized_payload, .if_initialized_payload, .try_sequence, .try_record_sequence, .block, .loop_, .break_, .continue_, .join_point, .jump, .return_, .crash, .checked_error, .comptime_exhaustiveness_failed, .dbg, .expect_err, .expect, .literal_rejected => unreachable, // path holds only the field and tuple accesses collected above
            }
            try self.expr_context_tys.put(path.items[index], self.type_env, ty);
        }
        return ty;
    }

    fn lowerPatTy(self: *Lowerer, pat_id: Lifted.PatId) Common.LowerError!Type.TypeId {
        return try self.lowerType(self.bodyRef(self.solved.pat_tys.items[@backingInt(pat_id)]));
    }

    fn lowerLocalTy(self: *Lowerer, local: Lifted.LocalId) Common.LowerError!Type.TypeId {
        return try self.lowerType(self.bodyRef(self.solved.local_tys.items[@backingInt(local)]));
    }

    // Type lowering //
    //
    // Lowering a Lambda Solved type lowers its component types, the capture
    // records its callables close over, and the function specializations its
    // lambda sets name. Every such computation reserves its result before
    // lowering its components, so recursive references see the reservation,
    // and suspends as a `TypeFrame` on one heap-backed stack while a
    // component lowers, so type nesting never becomes native call depth.

    const TypeTask = union(enum) {
        /// `lowerType`
        type_var: TypeVarTask,
        /// `ensureFnSpec`
        fn_spec: FnSpecTask,
        /// `captureRecordType`
        capture_record: CaptureRecordTask,
        /// A function type's members.
        members: MembersTask,
        /// A nominal's members in declared order.
        declared_order: DeclaredOrderTask,
    };

    const TypeResult = union(enum) {
        ty: Type.TypeId,
        fn_id: Type.FnId,
        span: Type.Span,
    };

    const TypeStep = union(enum) {
        call: TypeTask,
        ret: TypeResult,
    };

    const TypeFrame = struct {
        cursor: u8 = 0,
        index: usize = 0,
        task: TypeTask,
    };

    const TypeVarTask = struct {
        var_id: Ref,
        root: Ref = undefined,
        reserved: Type.TypeId = undefined,
        tys: std.ArrayList(Type.TypeId) = .empty,
        fields: std.ArrayList(Type.Field) = .empty,
        tags: std.ArrayList(Type.Tag) = .empty,
        /// The tag whose payloads are lowering, and where they start in `tys`.
        tag_payloads_start: usize = 0,
        field_ty: Type.TypeId = undefined,
        args: Type.Span = undefined,
        backing: Type.TypeId = undefined,
    };

    const FnSpecTask = struct {
        source: Lifted.FnId,
        env: Env,
        solved_fn_ty: Ref,
        abi: CaptureAbi,
        captures: CaptureSpanId,
        return_reuse: ErasedReturnReuse,
        spec: FnSpec = undefined,
        fn_id: Type.FnId = undefined,
        symbol: Common.Symbol = undefined,
        arg_tys: std.ArrayList(Type.TypeId) = .empty,
    };

    const CaptureRecordTask = struct {
        captures: CaptureSpanId,
        ty: Type.TypeId = undefined,
        fields: std.ArrayList(Type.CaptureField) = .empty,
    };

    const MembersTask = struct {
        members: SolvedType.Span,
        /// The instance the set is read under.
        env: Env,
        abi: CaptureAbi,
        /// The function type every member is specialized at; null lowers
        /// each member at its own function type.
        solved_fn_ty: ?Ref,
        /// The set's members at their instances, in their lowered order.
        resolved: std.ArrayList(Instances.ResolvedMember) = .empty,
        variants: std.ArrayList(Type.FnVariant) = .empty,
    };

    const DeclaredOrderTask = struct {
        span: SolvedType.Span,
        env: Env,
        lowered: std.ArrayList(Type.DeclaredField) = .empty,
    };

    fn runTypeTasks(self: *Lowerer, root: TypeTask) Common.LowerError!TypeResult {
        self.type_lowering_depth += 1;
        defer self.type_lowering_depth -= 1;
        var frames: std.ArrayList(TypeFrame) = .empty;
        defer frames.deinit(self.allocator);
        errdefer for (frames.items) |*frame| self.releaseTypeFrame(frame);
        try frames.append(self.allocator, .{ .task = root });
        var input: ?TypeResult = null;
        while (true) {
            const frame = &frames.items[frames.items.len - 1];
            switch (try self.stepTypeFrame(frame, input)) {
                .call => |task| {
                    try frames.append(self.allocator, .{ .task = task });
                    input = null;
                },
                .ret => |result| {
                    var finished = frames.pop().?;
                    self.releaseTypeFrame(&finished);
                    if (frames.items.len == 0) return result;
                    input = result;
                },
            }
        }
    }

    fn releaseTypeFrame(self: *Lowerer, frame: *TypeFrame) void {
        switch (frame.task) {
            .type_var => |*task| {
                task.tys.deinit(self.allocator);
                task.fields.deinit(self.allocator);
                task.tags.deinit(self.allocator);
            },
            .fn_spec => |*task| task.arg_tys.deinit(self.allocator),
            .capture_record => |*task| task.fields.deinit(self.allocator),
            .members => |*task| {
                task.resolved.deinit(self.allocator);
                task.variants.deinit(self.allocator);
            },
            .declared_order => |*task| task.lowered.deinit(self.allocator),
        }
    }

    fn stepTypeFrame(self: *Lowerer, frame: *TypeFrame, input: ?TypeResult) Common.LowerError!TypeStep {
        return switch (frame.task) {
            .type_var => |*task| self.stepTypeVar(frame, task, input),
            .fn_spec => |*task| self.stepFnSpec(frame, task, input),
            .capture_record => |*task| self.stepCaptureRecord(frame, task, input),
            .members => |*task| self.stepMembers(frame, task, input),
            .declared_order => |*task| self.stepDeclaredOrder(frame, task, input),
        };
    }

    fn lowerType(self: *Lowerer, solved_ty: Ref) Common.LowerError!Type.TypeId {
        // A type already lowered is its cached type, which is what the task
        // machine's first step returns for it.
        if (self.loweredType(self.resolveRef(solved_ty))) |cached| return cached;
        return (try self.runTypeTasks(.{ .type_var = .{ .var_id = solved_ty } })).ty;
    }

    fn ensureFnSpec(
        self: *Lowerer,
        source: Lifted.FnId,
        env: Env,
        solved_fn_ty: Ref,
        abi: CaptureAbi,
        captures: CaptureSpanId,
        return_reuse: ErasedReturnReuse,
    ) Common.LowerError!Type.FnId {
        return (try self.runTypeTasks(.{ .fn_spec = .{
            .source = source,
            .env = env,
            .solved_fn_ty = solved_fn_ty,
            .abi = abi,
            .captures = captures,
            .return_reuse = return_reuse,
        } })).fn_id;
    }

    fn lowerTypeSpan(self: *Lowerer, items: []const SolvedType.TypeVarId, env: Env) Common.LowerError![]Type.TypeId {
        const lowered = try self.allocator.alloc(Type.TypeId, items.len);
        errdefer self.allocator.free(lowered);
        for (items, 0..) |item, i| lowered[i] = try self.lowerType(.{ .ty = item, .env = env });
        return lowered;
    }

    fn typeVarStep(var_id: SolvedType.TypeVarId, env: Env) TypeStep {
        return .{ .call = .{ .type_var = .{ .var_id = .{ .ty = var_id, .env = env } } } };
    }

    /// Cursor states of a type lowering.
    const TypeVarCursor = enum(u8) {
        start,
        callable,
        children,
        /// A record field's value type, after its type.
        field_value,
        named_backing,
        named_declared_order,
    };

    fn finishTypeVar(self: *Lowerer, task: *TypeVarTask, content: Type.Content) Common.LowerError!TypeStep {
        try self.types.set(task.reserved, content);
        return .{ .ret = .{ .ty = task.reserved } };
    }

    fn stepTypeVar(self: *Lowerer, frame: *TypeFrame, task: *TypeVarTask, input: ?TypeResult) Common.LowerError!TypeStep {
        switch (@as(TypeVarCursor, @fromBackingInt(frame.cursor))) {
            TypeVarCursor.start => {
                task.root = self.resolveRef(task.var_id);
                const root = task.root;
                if (self.loweredType(root)) |cached| return .{ .ret = .{ .ty = cached } };
                if (self.worker_callback) {
                    self.missingWorkerPreparation("Solved-LIR worker referenced an unprepared type");
                }
                const content = self.solved.types.get(root.ty);
                task.reserved = try self.types.add(.zst);
                try self.putLoweredType(root, task.reserved);
                switch (content) {
                    .func => |func| {
                        try self.callable_source_fn_map.put(task.reserved, root);
                        const callable = self.resolveRef(.{ .ty = func.callable, .env = root.env });
                        const callable_content = self.solved.types.get(callable.ty);
                        frame.cursor = @backingInt(TypeVarCursor.callable);
                        if (callable_content == .lambda_set) {
                            return .{ .call = .{ .members = .{ .members = callable_content.lambda_set, .env = callable.env, .abi = .finite, .solved_fn_ty = root } } };
                        } else if (callable_content == .erased) {
                            return .{ .call = .{ .members = .{ .members = callable_content.erased.members, .env = callable.env, .abi = .erased, .solved_fn_ty = self.erasedAbiFn(root) } } };
                        }
                        return Common.invariant("function callable slot was unresolved before direct Lambda Mono");
                    },
                    .link => Common.invariant("direct Lambda Mono type lowering saw an unresolved Lambda Solved link"),
                    .unbound => Common.invariant("direct Lambda Mono type lowering saw an unresolved Lambda Solved type"),
                    .mono => Common.invariant("direct Lambda Mono type lowering saw an unfinalized lazy Monotype leaf"),
                    .image => Common.invariant("direct Lambda Mono type lowering saw an unexpanded delayed image"),
                    .primitive => |primitive| return try self.finishTypeVar(task, .{ .primitive = primitive }),
                    .zst => return try self.finishTypeVar(task, .zst),
                    .hole => return try self.finishTypeVar(task, .hole),
                    .erased => |erased| {
                        frame.cursor = @backingInt(TypeVarCursor.callable);
                        const abi_fn: ?Ref = if (erased.abi_fn) |abi_fn| .{ .ty = abi_fn, .env = root.env } else null;
                        return .{ .call = .{ .members = .{ .members = erased.members, .env = root.env, .abi = .erased, .solved_fn_ty = abi_fn } } };
                    },
                    .lambda_set => |members| {
                        frame.cursor = @backingInt(TypeVarCursor.callable);
                        return .{ .call = .{ .members = .{ .members = members, .env = root.env, .abi = .finite, .solved_fn_ty = null } } };
                    },
                    .list, .box, .tuple, .record, .tag_union, .named => frame.cursor = @backingInt(TypeVarCursor.children),
                }
            },
            TypeVarCursor.callable => {
                const members = input.?.span;
                const content = self.solved.types.get(task.root.ty);
                return try self.finishTypeVar(task, switch (content) {
                    .func => |func| blk: {
                        const callable_content = self.solved.types.get(self.resolveRef(.{ .ty = func.callable, .env = task.root.env }).ty);
                        break :blk if (callable_content == .lambda_set)
                            .{ .callable = members }
                        else
                            .{ .erased_fn = .{
                                .source_fn_ty = callable_content.erased.source_fn_ty,
                                .members = members,
                            } };
                    },
                    .erased => |erased| .{ .erased_fn = .{
                        .source_fn_ty = erased.source_fn_ty,
                        .members = members,
                    } },
                    .lambda_set => .{ .callable = members },
                    .link, .unbound, .primitive, .named, .record, .tuple, .tag_union, .list, .box, .zst, .hole, .mono, .image => unreachable, // TypeVarCursor.callable is set only for func, erased, and lambda_set contents
                });
            },
            TypeVarCursor.children => try self.acceptTypeChild(frame, task, input.?.ty),
            TypeVarCursor.field_value => {
                const field = self.solved_types.fieldSpan(self.solved.types.get(task.root.ty).record)[frame.index];
                try task.fields.append(self.allocator, .{
                    .name = field.name,
                    .ty = task.field_ty,
                    .value_ty = .some(input.?.ty),
                    .default = field.default,
                });
                frame.index += 1;
                frame.cursor = @backingInt(TypeVarCursor.children);
            },
            TypeVarCursor.named_backing => {
                task.backing = input.?.ty;
                const named = self.solved.types.get(task.root.ty).named;
                frame.cursor = @backingInt(TypeVarCursor.named_declared_order);
                return .{ .call = .{ .declared_order = .{ .span = named.declared_order, .env = task.root.env } } };
            },
            TypeVarCursor.named_declared_order => {
                const named = self.solved.types.get(task.root.ty).named;
                return try self.finishTypeVar(task, .{ .named = .{
                    .named_type = named.named_type,
                    .def = named.def,
                    .kind = named.kind,
                    .builtin_owner = named.builtin_owner,
                    .args = task.args,
                    .backing = .of(if (named.backing.get()) |backing| .{
                        .ty = task.backing,
                        .use = backing.use,
                        .authority = backing.authority,
                    } else null),
                    .declared_order = input.?.span,
                } });
            },
        }
        return try self.nextTypeChild(frame, task);
    }

    /// Take the lowered type of the component `nextTypeChild` requested.
    fn acceptTypeChild(self: *Lowerer, frame: *TypeFrame, task: *TypeVarTask, lowered: Type.TypeId) Common.LowerError!void {
        switch (self.solved.types.get(task.root.ty)) {
            .list, .box, .tuple, .named => try task.tys.append(self.allocator, lowered),
            .record => |fields| {
                const field = self.solved_types.fieldSpan(fields)[frame.index];
                if (field.value_ty.get() != null) {
                    task.field_ty = lowered;
                    frame.cursor = @backingInt(TypeVarCursor.field_value);
                    return;
                }
                try task.fields.append(self.allocator, .{
                    .name = field.name,
                    .ty = lowered,
                    .value_ty = .none,
                    .default = field.default,
                });
                frame.index += 1;
            },
            .tag_union => try task.tys.append(self.allocator, lowered),
            .link, .unbound, .primitive, .func, .lambda_set, .erased, .zst, .hole, .mono, .image => unreachable, // TypeVarCursor.children is set only for list, box, tuple, record, tag_union, and named contents
        }
    }

    /// Put a lowered row's variants of one label into one order wherever the
    /// row appears: by label as the row already is, then by the payload types'
    /// digests. A joined row may hold one label at two payload types (design.md
    /// "Row Joins"), and two rows that hold the same variants must lower to one
    /// Lambda Mono type whatever order their joins produced them in. A row
    /// without a repeated label is left as it is.
    fn orderRepeatedLabels(self: *Lowerer, tags: []Type.Tag) Common.LowerError!void {
        var repeated = false;
        for (tags, 0..) |tag, index| {
            if (index > 0 and tags[index - 1].name == tag.name) repeated = true;
        }
        if (!repeated) return;
        self.has_repeated_label = true;
        const Keyed = struct { tag: Type.Tag, digest: [32]u8 };
        const keyed = try self.allocator.alloc(Keyed, tags.len);
        defer self.allocator.free(keyed);
        for (tags, keyed) |tag, *entry| {
            var hasher = base.Sha256.init(.{});
            const payloads = self.types.span(tag.payloads);
            for (0..payloads.len) |payload_index| {
                const digest = try self.types.typeDigest(&self.solved.lifted.names, GuardedList.at(payloads, payload_index));
                hasher.update(&digest.bytes);
            }
            entry.* = .{ .tag = tag, .digest = hasher.finalResult() };
        }
        const name_store = &self.solved.lifted.names;
        std.mem.sort(Keyed, keyed, name_store, struct {
            fn lessThan(names: @TypeOf(name_store), a: Keyed, b: Keyed) bool {
                if (a.tag.name != b.tag.name) return names.tagLabelTextLessThan(a.tag.name, b.tag.name);
                return std.mem.order(u8, &a.digest, &b.digest) == .lt;
            }
        }.lessThan);
        for (tags, keyed) |*tag, entry| tag.* = entry.tag;
    }

    fn nextTypeChild(self: *Lowerer, frame: *TypeFrame, task: *TypeVarTask) Common.LowerError!TypeStep {
        const content = self.solved.types.get(task.root.ty);
        const env = task.root.env;
        if (frame.cursor == @backingInt(TypeVarCursor.field_value)) {
            const field = self.solved_types.fieldSpan(content.record)[frame.index];
            return typeVarStep(field.value_ty.get().?, env);
        }
        switch (content) {
            .list => |elem| {
                if (task.tys.items.len == 0) return typeVarStep(elem, env);
                return try self.finishTypeVar(task, .{ .list = task.tys.items[0] });
            },
            .box => |elem| {
                if (task.tys.items.len == 0) return typeVarStep(elem, env);
                return try self.finishTypeVar(task, .{ .box = task.tys.items[0] });
            },
            .tuple => |items| {
                const solved_items = self.solved_types.span(items);
                if (task.tys.items.len < solved_items.len) return typeVarStep(solved_items[task.tys.items.len], env);
                return try self.finishTypeVar(task, .{ .tuple = try self.types.addSpan(task.tys.items) });
            },
            .record => |fields| {
                const solved_fields = self.solved_types.fieldSpan(fields);
                if (frame.index < solved_fields.len) return typeVarStep(solved_fields[frame.index].ty, env);
                return try self.finishTypeVar(task, .{ .record = try self.types.addFields(task.fields.items) });
            },
            .tag_union => |tags| {
                const solved_tags = self.solved_types.tagSpan(tags);
                while (frame.index < solved_tags.len) {
                    const tag = solved_tags[frame.index];
                    const payloads = self.solved_types.span(tag.payloads);
                    const lowered = task.tys.items.len - task.tag_payloads_start;
                    if (lowered < payloads.len) return typeVarStep(payloads[lowered], env);
                    // The tag's payloads are lowered; its span is added before
                    // the next tag's payloads lower.
                    try task.tags.append(self.allocator, .{
                        .name = tag.name,
                        .checked_name = tag.checked_name,
                        .payloads = try self.types.addSpan(task.tys.items[task.tag_payloads_start..]),
                    });
                    task.tys.shrinkRetainingCapacity(task.tag_payloads_start);
                    frame.index += 1;
                }
                try self.orderRepeatedLabels(task.tags.items);
                return try self.finishTypeVar(task, .{ .tag_union = try self.types.addTags(task.tags.items) });
            },
            .named => |named| {
                const args = self.solved_types.span(named.args);
                if (task.tys.items.len < args.len) return typeVarStep(args[task.tys.items.len], env);
                task.args = try self.types.addSpan(task.tys.items);
                if (named.backing.get()) |backing| {
                    frame.cursor = @backingInt(TypeVarCursor.named_backing);
                    return typeVarStep(backing.ty, env);
                }
                frame.cursor = @backingInt(TypeVarCursor.named_declared_order);
                return .{ .call = .{ .declared_order = .{ .span = named.declared_order, .env = env } } };
            },
            .link, .unbound, .primitive, .func, .lambda_set, .erased, .zst, .hole, .mono, .image => unreachable, // cursor start returns for every content without children
        }
    }

    fn stepFnSpec(self: *Lowerer, frame: *TypeFrame, task: *FnSpecTask, input: ?TypeResult) Common.LowerError!TypeStep {
        switch (frame.cursor) {
            0 => {
                frame.cursor = 1;
                if (self.captureSpan(task.captures).len != 0) {
                    return .{ .call = .{ .capture_record = .{ .captures = task.captures } } };
                }
            },
            1 => {},
            // An argument type.
            2 => try task.arg_tys.append(self.allocator, input.?.ty),
            // The return type.
            else => {
                const ret_ty = input.?.ty;
                const capture_arg_ty = switch (task.spec.abi) {
                    .finite => task.spec.capture_ty.get(),
                    .erased => try self.erasedCapturePtrType(),
                };
                self.fn_entries.items[@backingInt(task.fn_id)] = .{
                    .spec = task.spec,
                    .symbol = task.symbol,
                    .args = try self.types.addSpan(task.arg_tys.items),
                    .ret = ret_ty,
                    .capture_arg_ty = .of(capture_arg_ty),
                    .proc = .none,
                };
                return .{ .ret = .{ .fn_id = task.fn_id } };
            },
        }
        if (frame.cursor == 1) {
            const root_fn_ty = self.resolveRef(task.solved_fn_ty);
            task.spec = FnSpec{
                .source = task.source,
                .env = task.env,
                .solved_fn_ty = root_fn_ty,
                .abi = task.abi,
                .captures = task.captures,
                .capture_ty = .of(if (input) |capture_record| capture_record.ty else null),
                .return_reuse = task.return_reuse,
            };
            if (self.worker_callback) {
                return .{ .ret = .{ .fn_id = self.fn_spec_map.get(task.spec) orelse
                    self.missingWorkerPreparation("Solved-LIR worker referenced an unprepared function specialization") } };
            }

            const result = try self.fn_spec_map.getOrPut(task.spec);
            if (result.found_existing) return .{ .ret = .{ .fn_id = result.value_ptr.* } };

            task.fn_id = @fromBackingInt(@intCast(@as(u32, @intCast(self.fn_specs.items.len))));
            result.value_ptr.* = task.fn_id;
            try self.fn_specs.append(self.allocator, task.spec);
            try self.fn_written.append(self.allocator, false);
            try self.fn_reachable.append(self.allocator, false);
            try self.fn_entries.append(self.allocator, undefined);
            task.symbol = self.symbols.fresh();
            frame.cursor = 2;
        }
        const source_fn = self.solved.lifted.getFn(task.source);
        const fn_env = task.spec.solved_fn_ty.env;
        const fn_content = self.solved.types.get(task.spec.solved_fn_ty.ty);
        if (fn_content != .func) Common.invariant("direct Lambda Mono function table contains a non-function type");
        const func = fn_content.func;
        const solved_args = self.solved_types.span(func.args);
        const lifted_args = self.solved.lifted.typedLocalSpan(source_fn.args);
        if (solved_args.len != lifted_args.len) Common.invariant("direct Lambda Mono function arity changed after Lambda Solved");
        if (task.arg_tys.items.len < solved_args.len) return typeVarStep(solved_args[task.arg_tys.items.len], fn_env);
        frame.cursor = 3;
        return typeVarStep(func.ret, fn_env);
    }

    fn stepCaptureRecord(self: *Lowerer, frame: *TypeFrame, task: *CaptureRecordTask, input: ?TypeResult) Common.LowerError!TypeStep {
        if (frame.cursor == 0) {
            if (self.capture_types.get(task.captures)) |existing| return .{ .ret = .{ .ty = existing } };
            if (self.worker_callback) {
                self.missingWorkerPreparation("Solved-LIR worker referenced an unprepared capture record type");
            }

            // Captures can contain a callable whose lambda set refers back to
            // this capture span. Reserve the record before lowering its fields so
            // that recursive references use the same type and layout commitment.
            task.ty = try self.types.add(.zst);
            try self.capture_types.put(task.captures, task.ty);
            frame.cursor = 1;
        } else {
            const capture = self.captureSpan(task.captures)[task.fields.items.len];
            const capture_ty = input.?.ty;
            try task.fields.append(self.allocator, .{
                .symbol = capture.symbol,
                .binder = capture.binder,
                .capture_id = capture.capture_id,
                .checked_capture_id = capture.checked_capture_id,
                .capture_kind = capture.capture_kind,
                .ty = capture_ty,
                .storage_ty = try self.captureFieldStorageType(capture, task.captures.env, capture_ty),
            });
        }
        const capture_items = self.captureSpan(task.captures);
        if (task.fields.items.len < capture_items.len) return typeVarStep(capture_items[task.fields.items.len].ty, task.captures.env);
        try self.types.set(task.ty, .{ .capture_record = try self.types.addCaptureFields(task.fields.items) });
        return .{ .ret = .{ .ty = task.ty } };
    }

    fn stepMembers(self: *Lowerer, frame: *TypeFrame, task: *MembersTask, input: ?TypeResult) Common.LowerError!TypeStep {
        if (frame.cursor == 0) {
            frame.cursor = 1;
            try Instances.canonicalMembers(self.allocator, self.solved, task.members, task.env, &task.resolved);
        } else {
            const member = task.resolved.items[task.variants.items.len];
            const target = input.?.fn_id;
            try task.variants.append(self.allocator, .{
                .id = undefined,
                .source = member.symbol,
                .target = target,
                .capture_ty = self.fn_entries.items[@backingInt(target)].spec.capture_ty,
            });
        }
        if (task.variants.items.len < task.resolved.items.len) {
            const member = task.resolved.items[task.variants.items.len];
            return .{ .call = .{ .fn_spec = .{
                .source = member.source,
                .env = member.env,
                .solved_fn_ty = task.solved_fn_ty orelse .{ .ty = self.solved.fn_tys.items[@backingInt(member.source)], .env = member.env },
                .abi = task.abi,
                .captures = CaptureSpanId.fromSolved(member.captures, member.captures_env),
                .return_reuse = .none,
            } } };
        }
        return .{ .ret = .{ .span = try self.types.addFnVariants(task.variants.items) } };
    }

    /// Re-materializes a nominal record's declared field order from the Lambda
    /// Solved store into this lowerer's Lambda Mono store. Named entries copy the
    /// shared field-name id; padding entries re-lower their reserved type.
    fn stepDeclaredOrder(self: *Lowerer, frame: *TypeFrame, task: *DeclaredOrderTask, input: ?TypeResult) Common.LowerError!TypeStep {
        const source = self.solved_types.declaredFieldSpan(task.span);
        if (frame.cursor == 0) {
            if (source.len == 0) return .{ .ret = .{ .span = Type.Span.empty() } };
            frame.cursor = 1;
        } else {
            try task.lowered.append(self.allocator, .{ .padding = input.?.ty });
        }
        while (task.lowered.items.len < source.len) {
            switch (source[task.lowered.items.len]) {
                .named => |name| try task.lowered.append(self.allocator, .{ .named = name }),
                .padding => |ty| return typeVarStep(ty, task.env),
            }
        }
        return .{ .ret = .{ .span = try self.types.addDeclaredFields(task.lowered.items) } };
    }

    fn stringLiteralText(self: *const Lowerer, id: Lifted.StringLiteralId) []const u8 {
        return self.stringLiteral(id).text();
    }

    /// The lifted program's rows. Lowering never changes the lifted program,
    /// so these slices stay valid for the whole lowering.
    fn liftedView(self: *const Lowerer) Lifted.ProgramView {
        return self.solved.lifted.view();
    }

    fn stringLiteral(self: *const Lowerer, id: Lifted.StringLiteralId) Mono.StringLiteral {
        return self.solved.lifted.getStringLiteral(id);
    }

    fn lirStrLiteral(self: *Lowerer, id: Lifted.StringLiteralId) Common.LowerError!LIR.StrLiteral {
        if (self.worker_callback and self.parallel_metrics != null) self.worker_features.literal = true;
        const str_lit = self.stringLiteral(id);
        const key: BackingExtent = .{ .address = @intFromPtr(str_lit.backing.ptr), .len = str_lit.backing.len };
        const backing = self.literal_backings.get(key) orelse blk: {
            if (self.worker_callback) Common.invariant("worker literal backing was not prepared");
            const backing = try self.result.store.insertString(str_lit.backing);
            try self.literal_backings.put(self.allocator, key, backing);
            break :blk backing;
        };
        return .{ .backing = backing, .offset = str_lit.offset, .len = str_lit.len };
    }

    fn noteLocal(self: *Lowerer, local: LIR.LocalId) Common.LowerError!void {
        if (self.current_proc_locals) |locals| {
            try locals.put(local, {});
        }
    }

    fn noteLocalSpan(self: *Lowerer, span: LIR.LocalSpan) Common.LowerError!void {
        const locals = self.result.store.getLocalSpan(span);
        for (0..locals.len) |index| {
            const local = GuardedList.at(locals, index);
            try self.noteLocal(local);
        }
    }

    /// The failure terminal of a compile-time site, naming the checked site
    /// it fails.
    fn comptimeExhaustivenessFailed(self: *Lowerer, site: Lifted.ComptimeSiteId) Common.LowerError!LIR.CFStmt {
        _ = try self.lowerComptimeSite(site);
        const source = self.solved.lifted.comptimeSite(site);
        return .{ .comptime_exhaustiveness_failed = .{ .owner = source.owner, .checked_site = source.checked_site.get() } };
    }

    fn lowerComptimeSite(self: *Lowerer, site: Lifted.ComptimeSiteId) Common.LowerError!LIR.ComptimeSiteId {
        const index = @backingInt(site);
        if (self.comptime_site_map.get(index)) |existing| return existing;
        if (self.worker_callback) {
            self.missingWorkerPreparation("Solved-LIR worker referenced an unprepared compile-time site");
        }
        const proc = self.current_proc orelse Common.invariant("compile-time site reached direct LIR lowering outside a proc");
        const source = self.solved.lifted.comptimeSite(site);
        const lowered = try self.result.addComptimeSite(switch (source.kind) {
            .match => .match,
            .destructure => .destructure,
        }, source.owner, source.region, source.checked_site.get(), proc);
        self.comptime_site_map.set(index, lowered);
        return lowered;
    }

    fn prepareExpectSites(self: *Lowerer) Common.LowerError!void {
        if (!self.observe_expects) return;
        for (self.solved.lifted.exprsView(), 0..) |expr, index| {
            if (std.meta.activeTag(expr.data) != .expect) continue;
            const id: Lifted.ExprId = @fromBackingInt(@intCast(@as(u32, @intCast(index))));
            const loc = self.solved.lifted.exprLoc(id);
            if (!loc.hasLocation()) Common.invariant("test-plan expect expression has no source location");
            _ = try self.result.addExpectSite(loc, self.solved.lifted.exprRegion(id));
        }
        for (self.solved.lifted.stmtsView(), 0..) |stmt, index| {
            if (std.meta.activeTag(stmt) != .expect) continue;
            const id: Lifted.StmtId = @fromBackingInt(@intCast(@as(u32, @intCast(index))));
            const loc = self.solved.lifted.stmtLoc(id);
            if (!loc.hasLocation()) Common.invariant("test-plan expect statement has no source location");
            _ = try self.result.addExpectSite(loc, self.solved.lifted.stmtRegion(id));
        }
    }

    fn expectSite(self: *const Lowerer, where: LowerSite) ?LIR.ExpectSiteId {
        if (!self.observe_expects) return null;
        if (self.result.findExpectSite(where.loc, where.region)) |site| return site;
        Common.invariant("test-plan expect has no prepared observation site");
    }

    fn writeFrameLocals(self: *Lowerer, locals: *const ProcLocalSet) Common.LowerError!LIR.LocalSpan {
        const sorted = &self.lane_scratch.frame_locals;
        sorted.clearRetainingCapacity();
        try sorted.ensureTotalCapacity(self.allocator, locals.count());
        var keys = locals.constKeyIterator();
        while (keys.next()) |local| sorted.appendAssumeCapacity(local);
        std.mem.sort(LIR.LocalId, sorted.items, {}, localIdLessThan);
        return try self.result.store.addLocalSpan(sorted.items);
    }

    fn stackProbeForProc(self: *Lowerer, args: LIR.LocalSpan, frame_locals: LIR.LocalSpan, ret_layout: layout.Idx) LIR.StackProbe {
        if (self.result.store.localSpanNeedsStackProbe(&self.result.layouts, args)) return .required;
        if (self.result.store.localSpanNeedsStackProbe(&self.result.layouts, frame_locals)) return .required;
        if (LIR.layoutNeedsStackProbe(&self.result.layouts, ret_layout)) return .required;
        return .default;
    }

    fn localIdLessThan(_: void, a: LIR.LocalId, b: LIR.LocalId) bool {
        return @backingInt(a) < @backingInt(b);
    }

    fn bindRoots(self: *Lowerer) Common.LowerError!void {
        var completed_values = std.AutoHashMap(u32, Common.ComptimeValueRoot).init(self.allocator);
        defer completed_values.deinit();
        if (self.root_manifest) |manifest| {
            try completed_values.ensureTotalCapacity(@intCast(manifest.completed_values.len));
            for (manifest.completed_values) |request| {
                const entry = completed_values.getOrPutAssumeCapacity(request.root);
                if (entry.found_existing) Common.invariant("consumer asked to materialize one root's completed value twice");
                entry.value_ptr.* = request.value;
            }
        }
        for (self.roots.items) |root| {
            const entry = self.fn_entries.items[@backingInt(root.fn_id)];
            const proc = try self.markReachableFn(root.fn_id);
            try self.result.root_procs.append(self.allocator, proc);
            var metadata = RootMetadata.fromCheckedRoot(root.request);
            metadata.test_plan = Common.testPlanMetadataForRoot(self.root_requests, root.request.order, root.request_index);
            if (self.host_boundary_digests and root.request.abi == .platform) {
                metadata.host_boundary_digest = try self.hostBoundaryDigest(entry);
            }
            try self.result.root_metadata.append(self.allocator, metadata);
            if (root.request.abi == .compile_time) {
                const ret_layout = try self.layoutOfType(entry.ret);
                const declared_ret = self.solved.lifted.getFn(self.solved.lifted.rootsView()[root.request_index].fn_id).ret;
                const stored_ty = try self.declaredRootType(entry.ret, declared_ret);
                try self.result.const_roots.append(self.allocator, .{
                    .root_order = root.request.order,
                    .owner = root.owner,
                    .request = root.request,
                    .proc = proc,
                    .ret_layout = ret_layout,
                    .ret_type = try self.constTypeOfType(stored_ty),
                    .plan = try self.constPlanOfType(entry.ret, declared_ret),
                    .stored = if (stored_ty == entry.ret) null else .{
                        .ret_layout = try self.layoutOfType(stored_ty),
                        .plan = try self.constPlanOfType(stored_ty, declared_ret),
                    },
                    .value_slot = if (completed_values.get(root.request_index)) |value_root|
                        try self.comptimeValueSlot(value_root, entry.ret, declared_ret, ret_layout)
                    else
                        null,
                });
            }
        }

        // A literal root keeps its producer id, and its reads and its
        // evaluation meet in one slot.
        for (self.literal_roots.items) |root| {
            const entry = self.fn_entries.items[@backingInt(root.fn_id)];
            const ret_layout = try self.layoutOfType(entry.ret);
            const declared_ret = self.solved.lifted.getFn(entry.spec.source).ret;
            const id = root.id;
            try self.result.literal_roots.append(self.allocator, .{
                .module = root.module,
                .id = id,
                .site = root.site,
                .proc = try self.markReachableFn(root.fn_id),
                .ret_layout = ret_layout,
                .ret_type = try self.constTypeOfType(entry.ret),
                .plan = try self.constPlanOfType(entry.ret, declared_ret),
                .value_slot = try self.comptimeValueSlot(.{ .module = root.module, .root = .{ .literal = id }, .const_locator = null }, entry.ret, declared_ret, ret_layout),
            });
        }

        for (self.layout_requests.items, self.solved.lifted.layoutRequestsView()) |request, declared| {
            const initializer = if (request.initializer.get()) |initializer_fn| blk: {
                const proc = try self.markReachableFn(initializer_fn);
                self.result.store.getProcSpecPtr(proc).is_static_initializer = true;
                break :blk proc;
            } else null;
            try self.result.requested_layouts.append(self.allocator, .{
                .ty = try self.types.typeDigest(&self.solved.lifted.names, request.ty),
                .checked_type = request.checked_type,
                .const_locator = request.const_locator,
                .layout_idx = try self.layoutOfType(request.ty),
                .plan = if (initializer != null)
                    try self.layoutOnlyConstPlan()
                else if (self.layout_request_const_plans)
                    try self.constPlanOfType(request.ty, if (declared.fn_id) |fn_id| self.solved.lifted.getFn(fn_id).ret else declared.ty)
                else
                    try self.layoutOnlyConstPlan(),
                .initializer = .of(initializer),
            });
        }
    }

    /// The host boundary digest of a platform entrypoint taking `entry`'s
    /// arguments and returning its result.
    fn hostBoundaryDigest(self: *Lowerer, entry: FnEntry) Common.LowerError!host_boundary.Digest {
        // Laying out a type may grow the type store, so the arguments are
        // copied out of its span first.
        const arg_tys = try GuardedList.dupe(self.allocator, Type.TypeId, self.types.span(entry.args));
        defer self.allocator.free(arg_tys);
        const values = try self.allocator.alloc(HostBoundaryGraph.Edge, arg_tys.len + 1);
        defer self.allocator.free(values);
        for (values[0..arg_tys.len], arg_tys, 0..) |*value, arg_ty, index| {
            value.* = .{ .node = arg_ty, .position = @intCast(index), .layout = try self.layoutOfType(arg_ty) };
        }
        values[arg_tys.len] = .{ .node = entry.ret, .position = @intCast(arg_tys.len), .layout = try self.layoutOfType(entry.ret) };

        var walk = host_boundary.Walk(Type.TypeId, HostBoundaryGraph, Common.LowerError).init(self.allocator, &self.result.layouts, .{ .lowerer = self });
        defer walk.deinit();
        return try walk.signature(values);
    }

    /// The Lambda Mono types a host boundary digest walks. An erased
    /// callable's ABI is the function type its callable was erased from.
    const HostBoundaryGraph = struct {
        lowerer: *Lowerer,

        const Edge = host_boundary.Edge(Type.TypeId);

        pub fn shape(self: HostBoundaryGraph, ty: Type.TypeId, edges: *std.ArrayList(Edge)) Common.LowerError!host_boundary.Shape(Type.TypeId) {
            const lowerer = self.lowerer;
            const allocator = lowerer.allocator;
            const types = &lowerer.types;
            switch (types.get(ty)) {
                .primitive, .zst, .hole, .erased_capture_ptr => return .leaf,
                .named => |named| {
                    if (named.builtin_owner.get()) |owner| {
                        if (builtinOwnerLayout(owner) != null) return .leaf;
                    }
                    const backing = named.backing.get() orelse Common.invariant("named type without runtime backing reached a host boundary");
                    return .{ .transparent = backing.ty };
                },
                .record => |fields| {
                    const field_span = types.fieldSpan(fields);
                    for (0..field_span.len) |index| {
                        try edges.append(allocator, .{ .node = GuardedList.at(field_span, index).ty, .position = @intCast(index) });
                    }
                },
                .capture_record => |fields| {
                    const field_span = types.captureFieldSpan(fields);
                    for (0..field_span.len) |index| {
                        try edges.append(allocator, .{ .node = GuardedList.at(field_span, index).storage_ty, .position = @intCast(index) });
                    }
                },
                .tuple => |items| {
                    const item_span = types.span(items);
                    for (0..item_span.len) |index| {
                        try edges.append(allocator, .{ .node = GuardedList.at(item_span, index), .position = @intCast(index) });
                    }
                },
                .tag_union => |tags| {
                    // Payloads are numbered across the tags in variant order;
                    // the layout fingerprint fixes each variant's payload count.
                    const tag_span = types.tagSpan(tags);
                    var position: u32 = 0;
                    for (0..tag_span.len) |tag_index| {
                        const payloads = types.span(GuardedList.at(tag_span, tag_index).payloads);
                        for (0..payloads.len) |index| {
                            try edges.append(allocator, .{ .node = GuardedList.at(payloads, index), .position = position });
                            position += 1;
                        }
                    }
                },
                .callable => |variants| {
                    const variant_span = types.fnVariantSpan(variants);
                    for (0..variant_span.len) |index| {
                        if (GuardedList.at(variant_span, index).capture_ty.get()) |capture_ty| {
                            try edges.append(allocator, .{ .node = capture_ty, .position = @intCast(index) });
                        }
                    }
                },
                .list, .box => |elem| try edges.append(allocator, .{ .node = elem, .position = 0 }),
                .erased_fn => {
                    const view_fn_ty = lowerer.callable_source_fn_map.get(ty) orelse
                        Common.invariant("host boundary erased callable lacked its source function type");
                    const abi_fn_ty = lowerer.erasedAbiFn(view_fn_ty);
                    const arg_tys = try lowerer.lowerSolvedFnArgTypes(abi_fn_ty);
                    defer allocator.free(arg_tys);
                    for (arg_tys, 0..) |arg_ty, index| {
                        try edges.append(allocator, .{ .node = arg_ty, .position = @intCast(index), .layout = try lowerer.layoutOfType(arg_ty) });
                    }
                    const ret_ty = try lowerer.lowerSolvedFnRetType(abi_fn_ty);
                    try edges.append(allocator, .{ .node = ret_ty, .position = @intCast(arg_tys.len), .layout = try lowerer.layoutOfType(ret_ty) });
                    return .erased;
                },
            }
            return .container;
        }
    };

    fn layoutOnlyConstPlan(self: *Lowerer) Common.LowerError!LirProgram.ConstPlanId {
        const id: LirProgram.ConstPlanId = @fromBackingInt(@intCast(@as(u32, @intCast(self.result.const_plans.items.len))));
        try self.result.const_plans.append(self.allocator, .layout_only);
        return id;
    }

    /// The plan of a value of program type `ty` whose static type is
    /// `declared_ty`. A joined row may hold one label at two payload types,
    /// and a value inhabits only the variants its static type lists (design.md
    /// "Row Joins"), so such a row's plan lists exactly those, each at its
    /// discriminant in the joined row: a plan names each label once.
    fn constPlanOfType(self: *Lowerer, ty: Type.TypeId, declared_ty: MonoType.TypeId) Common.LowerError!LirProgram.ConstPlanId {
        return (try self.runConstSchema(.{ .plan = .{ .ty = ty, .declared = declared_ty } })).get(.plan);
    }

    /// Whether a value of `root` is stored at the row its type lists: no part
    /// of it is of a row holding one label twice. A callable's captures are
    /// planned at their own static types, so a callable is one such part.
    fn planAtOwnRows(self: *Lowerer, root: Type.TypeId) Common.LowerError!bool {
        if (!self.has_repeated_label) return true;
        if (self.repeated_label_reach.get(root)) |reaches| return !reaches;
        const allocator = self.allocator;
        var visited = collections.DenseMap(Type.TypeId, void).init(allocator);
        defer visited.deinit();
        var pending = std.ArrayList(Type.TypeId).empty;
        defer pending.deinit(allocator);
        try pending.append(allocator, root);
        const reached = reach: while (pending.pop()) |ty| {
            if (self.repeated_label_reach.get(ty)) |reaches| {
                if (reaches) break :reach true;
                continue;
            }
            if ((try visited.getOrPut(ty)).found_existing) continue;
            switch (self.types.get(ty)) {
                .primitive, .zst, .hole, .callable, .erased_fn, .capture_record, .erased_capture_ptr => {},
                .list, .box => |elem| try pending.append(allocator, elem),
                .tuple => |items| try self.appendTypeSpan(&pending, items),
                .record => |fields| for (0..fields.len) |index| try pending.append(allocator, self.types.fieldAt(fields, index).ty),
                .tag_union => |tags| {
                    for (0..tags.len) |index| {
                        const tag = self.types.tagAt(tags, index);
                        if (index > 0 and self.types.tagAt(tags, index - 1).name == tag.name) break :reach true;
                        try self.appendTypeSpan(&pending, tag.payloads);
                    }
                },
                .named => |named| if (named.backing.get()) |backing| try pending.append(allocator, backing.ty),
            }
        } else false;
        if (reached) {
            try self.repeated_label_reach.put(root, true);
        } else {
            // Every type this query reached reaches only types it reached.
            var types = visited.keyIterator();
            while (types.next()) |ty| try self.repeated_label_reach.put(ty.*, false);
        }
        return !reached;
    }

    /// `declared` without the named types around its structure, for a program
    /// type that is that structure itself.
    fn declaredStructure(self: *Lowerer, declared: MonoType.TypeId) MonoType.Content {
        const types = self.solved.lifted.types.view();
        var current = types.get(declared);
        while (current == .named) {
            const backing = current.named.backing.get() orelse Common.invariant("a stored value's declared type hid the structure its program type has");
            current = types.get(backing.ty);
        }
        return current;
    }

    /// The declared type of `named`'s backing where the type itself is
    /// declared as `declared`: the same declaration's backing, or `declared`
    /// when it is the structure `named` wraps.
    fn declaredBacking(self: *Lowerer, named: @FieldType(Type.Content, "named"), declared: MonoType.TypeId) MonoType.TypeId {
        const content = self.solved.lifted.types.view().get(declared);
        if (content != .named or !std.meta.eql(content.named.def, named.def)) return declared;
        const backing = content.named.backing.get() orelse Common.invariant("a stored value's declared type has no backing where its program type has one");
        return backing.ty;
    }

    /// The variant of the joined row `row` that `declared_tag` is. A label is
    /// two variants only where their payloads conflict, so exactly one
    /// variant fits the declared payloads; a label the row holds once is that
    /// variant.
    fn declaredVariantIndex(self: *Lowerer, row: Type.Span, declared_tag: MonoType.Tag) Common.LowerError!u32 {
        var only: ?u32 = null;
        var repeated = false;
        for (0..row.len) |index| {
            if (self.types.tagAt(row, index).name != declared_tag.name) continue;
            repeated = only != null;
            only = @intCast(index);
        }
        if (!repeated) return only orelse Common.invariant("a stored value's declared tag has no variant in its program row");
        var chosen: ?u32 = null;
        for (0..row.len) |index| {
            const program_tag = self.types.tagAt(row, index);
            if (program_tag.name != declared_tag.name) continue;
            if (!try self.fitsDeclaredPayloads(program_tag.payloads, declared_tag.payloads)) continue;
            if (chosen != null) Common.invariant("two variants of one label both fit a stored value's declared payloads");
            chosen = @intCast(index);
        }
        return chosen orelse Common.invariant("no variant of a repeated label fits a stored value's declared payloads");
    }

    fn constTypeOfType(self: *Lowerer, ty: Type.TypeId) Common.LowerError!const_store.ConstTypeId {
        return (try self.runConstSchema(.{ .ty = .{ .ty = ty } })).get(.ty);
    }

    /// A program type paired with the declared Monotype type it was lowered
    /// from.
    const DeclaredTypePair = struct { program: Type.TypeId, declared: MonoType.TypeId };

    /// The type a compile-time root is stored at: `program_ty`, the root's
    /// return in this program, with every tag union brought back to the row
    /// `declared_ty`, the root's lifted Monotype return, declares, and every
    /// named type a join lifted a bare type into brought back to that bare
    /// type. The type a root is stored and cached at is a function of its
    /// declaring module alone (design.md "Row Joins"), while this program's
    /// joins may have widened the root's rows, even to one label at two
    /// payload types, or lifted a record or tag union in them. A value of
    /// the declared row inhabits only its tags, so the stored value is
    /// unchanged, and a program restoring it widens and lifts it to its own
    /// type. Only the parts a join changed are copied. Each walk keeps its
    /// own explicit stack, so type nesting never becomes native call depth.
    fn declaredRootType(self: *Lowerer, program_ty: Type.TypeId, declared_ty: MonoType.TypeId) Common.LowerError!Type.TypeId {
        var walk = DeclaredWalk.init(self.allocator);
        defer walk.deinit();
        return try self.narrowToDeclared(&walk, .{ .program = program_ty, .declared = declared_ty });
    }

    /// The state of one `declaredRootType` walk.
    const DeclaredWalk = struct {
        /// Whether each pair analyzed reaches a row the program widened or a
        /// bare type it lifted.
        widened: std.AutoHashMap(DeclaredTypePair, bool),
        /// Each pair's type at the declared rows, once built. A named
        /// type's entry is its copy from the moment the copy begins, so a
        /// recursive reference reaches it.
        narrowed: std.AutoHashMap(DeclaredTypePair, Type.TypeId),
        /// Pairs whose narrowed type is being built.
        active: std.AutoHashMap(DeclaredTypePair, void),
        /// Scratch for one widening query.
        visited: std.AutoHashMap(DeclaredTypePair, void),
        pending: std.ArrayList(DeclaredTypePair) = .empty,
        children: std.ArrayList(DeclaredTypePair) = .empty,
        /// The narrowing build: open frames, their child pairs, the chosen
        /// variant of each declared tag, and finished children's types.
        frames: std.ArrayList(NarrowFrame) = .empty,
        frame_pairs: std.ArrayList(DeclaredTypePair) = .empty,
        frame_tags: std.ArrayList(Type.Tag) = .empty,
        results: std.ArrayList(Type.TypeId) = .empty,

        fn init(allocator: Allocator) DeclaredWalk {
            return .{
                .widened = std.AutoHashMap(DeclaredTypePair, bool).init(allocator),
                .narrowed = std.AutoHashMap(DeclaredTypePair, Type.TypeId).init(allocator),
                .active = std.AutoHashMap(DeclaredTypePair, void).init(allocator),
                .visited = std.AutoHashMap(DeclaredTypePair, void).init(allocator),
            };
        }

        fn deinit(self: *DeclaredWalk) void {
            const allocator = self.widened.allocator;
            self.widened.deinit();
            self.narrowed.deinit();
            self.active.deinit();
            self.visited.deinit();
            self.pending.deinit(allocator);
            self.children.deinit(allocator);
            self.frames.deinit(allocator);
            self.frame_pairs.deinit(allocator);
            self.frame_tags.deinit(allocator);
            self.results.deinit(allocator);
        }
    };

    /// One pair whose narrowed type waits for its children's.
    const NarrowFrame = struct {
        pair: DeclaredTypePair,
        /// `DeclaredWalk.frame_pairs[children_start..][0..children_len]`.
        children_start: u32,
        children_len: u32,
        next: u32 = 0,
        /// Where this frame's children's types start in `DeclaredWalk.results`.
        results_start: u32,
        /// Where a tag union's chosen variants start in `DeclaredWalk.frame_tags`.
        tags_start: u32,
        /// A named type's copy; null for a named type a join lifted a bare
        /// declared type into, whose one child is its backing.
        copy: ?Type.TypeId = null,
    };

    /// The backing through which a join related the program's `named` to a
    /// declared type that is not named, by the rule of the Lambda Solved
    /// relation that lifted it (`Solver.liftedPairBacking`). Null when the
    /// declared type is named itself, or no lift relates the two.
    fn liftedBacking(named: Type.NamedContent, declared: MonoType.Content) ?Type.TypeId {
        const backing = named.backing.get() orelse return null;
        return switch (declared) {
            .named, .hole => null,
            .record, .tag_union, .zst => switch (backing.use) {
                .inspectable => backing.ty,
                .runtime_layout_only => switch (backing.authority) {
                    .checked_public => backing.ty,
                    .generated_private => null,
                },
            },
            .primitive, .tuple, .list, .box, .func, .erased => switch (backing.use) {
                .inspectable => backing.ty,
                .runtime_layout_only => null,
            },
        };
    }

    /// Whether a pair reaches a tag union whose program row lists a tag its
    /// declaration does not, or a label twice, or a named type its
    /// declaration holds bare.
    fn widenedBeyondDeclared(self: *Lowerer, walk: *DeclaredWalk, start: DeclaredTypePair) Common.LowerError!bool {
        if (walk.widened.get(start)) |known| return known;
        const allocator = self.allocator;
        walk.visited.clearRetainingCapacity();
        walk.pending.clearRetainingCapacity();
        try walk.visited.put(start, {});
        try walk.pending.append(allocator, start);
        while (walk.pending.pop()) |pair| {
            if (walk.widened.get(pair)) |known| {
                if (known) {
                    try walk.widened.put(start, true);
                    return true;
                }
                // Nothing this pair reaches is widened.
                continue;
            }
            walk.children.clearRetainingCapacity();
            if (try self.widenedHere(pair, &walk.children)) {
                try walk.widened.put(start, true);
                return true;
            }
            for (walk.children.items) |child| {
                if ((try walk.visited.getOrPut(child)).found_existing) continue;
                try walk.pending.append(allocator, child);
            }
        }
        // Every pair this query reached reaches only pairs it reached.
        var reached = walk.visited.keyIterator();
        while (reached.next()) |pair| try walk.widened.put(pair.*, false);
        return false;
    }

    /// Whether `pair`'s own row is widened beyond its declaration, or its
    /// own type lifted; appends the pairs beneath it to `children` otherwise.
    fn widenedHere(self: *Lowerer, pair: DeclaredTypePair, children: *std.ArrayList(DeclaredTypePair)) Common.LowerError!bool {
        const allocator = self.allocator;
        const declared_types = self.solved.lifted.types.view();
        const declared = declared_types.get(pair.declared);
        switch (self.types.get(pair.program)) {
            .tag_union => |span| {
                if (declared != .tag_union) return false;
                const declared_tags = declared_types.tagSpan(declared.tag_union);
                if (span.len != declared_tags.len) return true;
                for (declared_tags, 0..) |declared_tag, index| {
                    const tag = self.types.tagAt(span, index);
                    if (tag.name != declared_tag.name) return true;
                    const declared_payloads = declared_types.span(declared_tag.payloads);
                    if (declared_payloads.len != tag.payloads.len) return false;
                    for (declared_payloads, 0..) |declared_payload, payload_index| {
                        try children.append(allocator, .{ .program = self.types.typeAt(tag.payloads, payload_index), .declared = declared_payload });
                    }
                }
                return false;
            },
            .record => |span| {
                if (declared != .record) return false;
                const declared_fields = declared_types.fieldSpan(declared.record);
                if (declared_fields.len != span.len) return false;
                for (declared_fields, 0..) |declared_field, index| {
                    try children.append(allocator, .{ .program = self.types.fieldAt(span, index).ty, .declared = declared_field.ty });
                }
                return false;
            },
            .tuple => |span| {
                if (declared != .tuple) return false;
                const declared_items = declared_types.span(declared.tuple);
                if (declared_items.len != span.len) return false;
                for (declared_items, 0..) |declared_item, index| {
                    try children.append(allocator, .{ .program = self.types.typeAt(span, index), .declared = declared_item });
                }
                return false;
            },
            .list => |elem| {
                if (declared == .list) try children.append(allocator, .{ .program = elem, .declared = declared.list });
                return false;
            },
            .box => |elem| {
                if (declared == .box) try children.append(allocator, .{ .program = elem, .declared = declared.box });
                return false;
            },
            .named => |named| {
                if (declared != .named) return liftedBacking(named, declared) != null;
                const declared_args = declared_types.span(declared.named.args);
                if (declared_args.len != named.args.len) return false;
                for (declared_args, 0..) |declared_arg, index| {
                    try children.append(allocator, .{ .program = self.types.typeAt(named.args, index), .declared = declared_arg });
                }
                const backing = named.backing.get() orelse return false;
                const declared_backing = declared.named.backing.get() orelse return false;
                try children.append(allocator, .{ .program = backing.ty, .declared = declared_backing.ty });
                return false;
            },
            .primitive, .capture_record, .callable, .erased_fn, .erased_capture_ptr, .zst, .hole => return false,
        }
    }

    /// `pair.program` with every widened row and lifted type brought back to
    /// its declaration.
    fn narrowToDeclared(self: *Lowerer, walk: *DeclaredWalk, root: DeclaredTypePair) Common.LowerError!Type.TypeId {
        if (try self.enterNarrow(walk, root)) |done| return done;
        while (walk.frames.items.len != 0) {
            const top = &walk.frames.items[walk.frames.items.len - 1];
            if (top.next < top.children_len) {
                const child = walk.frame_pairs.items[top.children_start + top.next];
                top.next += 1;
                if (try self.enterNarrow(walk, child)) |done| try walk.results.append(self.allocator, done);
                continue;
            }
            const frame = walk.frames.pop().?;
            const built = try self.finishNarrow(walk, frame);
            walk.results.shrinkRetainingCapacity(frame.results_start);
            walk.frame_pairs.shrinkRetainingCapacity(frame.children_start);
            walk.frame_tags.shrinkRetainingCapacity(frame.tags_start);
            _ = walk.active.remove(frame.pair);
            try walk.narrowed.put(frame.pair, built);
            if (walk.frames.items.len == 0) return built;
            try walk.results.append(self.allocator, built);
        }
        unreachable; // enterNarrow pushed a frame, and the loop returns when it pops the last one
    }

    /// `pair`'s narrowed type when it needs no frame, or null after opening
    /// one whose children follow.
    fn enterNarrow(self: *Lowerer, walk: *DeclaredWalk, pair: DeclaredTypePair) Common.LowerError!?Type.TypeId {
        if (walk.narrowed.get(pair)) |done| return done;
        if (!try self.widenedBeyondDeclared(walk, pair)) {
            try walk.narrowed.put(pair, pair.program);
            return pair.program;
        }
        // Types reach themselves only through named types, whose copies
        // are entered before their children.
        if ((try walk.active.getOrPut(pair)).found_existing) Common.invariant("a compile-time root's type reached itself outside a named type");
        const allocator = self.allocator;
        const declared_types = self.solved.lifted.types.view();
        const declared = declared_types.get(pair.declared);
        var frame: NarrowFrame = .{
            .pair = pair,
            .children_start = @intCast(walk.frame_pairs.items.len),
            .children_len = 0,
            .results_start = @intCast(walk.results.items.len),
            .tags_start = @intCast(walk.frame_tags.items.len),
        };
        switch (self.types.get(pair.program)) {
            .tag_union => |span| {
                const declared_tags = switch (declared) {
                    .tag_union => |tags| declared_types.tagSpan(tags),
                    .primitive, .named, .record, .tuple, .list, .box, .func, .erased, .zst, .hole => Common.invariant("a compile-time root's tag union was declared as another kind of type"),
                };
                for (declared_tags) |declared_tag| {
                    const tag = self.types.tagAt(span, try self.declaredVariantIndex(span, declared_tag));
                    try walk.frame_tags.append(allocator, tag);
                    for (declared_types.span(declared_tag.payloads), 0..) |declared_payload, index| {
                        try walk.frame_pairs.append(allocator, .{ .program = self.types.typeAt(tag.payloads, index), .declared = declared_payload });
                    }
                }
            },
            .record => |span| {
                const declared_fields = switch (declared) {
                    .record => |fields| declared_types.fieldSpan(fields),
                    .primitive, .named, .tuple, .tag_union, .list, .box, .func, .erased, .zst, .hole => Common.invariant("a compile-time root's record was declared as another kind of type"),
                };
                if (declared_fields.len != span.len) Common.invariant("a compile-time root's record has other fields than its declaration");
                for (declared_fields, 0..) |declared_field, index| {
                    try walk.frame_pairs.append(allocator, .{ .program = self.types.fieldAt(span, index).ty, .declared = declared_field.ty });
                }
            },
            .tuple => |span| {
                const declared_items = switch (declared) {
                    .tuple => |items| declared_types.span(items),
                    .primitive, .named, .record, .tag_union, .list, .box, .func, .erased, .zst, .hole => Common.invariant("a compile-time root's tuple was declared as another kind of type"),
                };
                if (declared_items.len != span.len) Common.invariant("a compile-time root's tuple has another arity than its declaration");
                for (declared_items, 0..) |declared_item, index| {
                    try walk.frame_pairs.append(allocator, .{ .program = self.types.typeAt(span, index), .declared = declared_item });
                }
            },
            .list => |elem| {
                const declared_elem = switch (declared) {
                    .list => |item| item,
                    .primitive, .named, .record, .tuple, .tag_union, .box, .func, .erased, .zst, .hole => Common.invariant("a compile-time root's list was declared as another kind of type"),
                };
                try walk.frame_pairs.append(allocator, .{ .program = elem, .declared = declared_elem });
            },
            .box => |elem| {
                const declared_elem = switch (declared) {
                    .box => |item| item,
                    .primitive, .named, .record, .tuple, .tag_union, .list, .func, .erased, .zst, .hole => Common.invariant("a compile-time root's box was declared as another kind of type"),
                };
                try walk.frame_pairs.append(allocator, .{ .program = elem, .declared = declared_elem });
            },
            .named => |named| if (liftedBacking(named, declared)) |backing| {
                try walk.frame_pairs.append(allocator, .{ .program = backing, .declared = pair.declared });
            } else {
                const declared_named = switch (declared) {
                    .named => |declared_named| declared_named,
                    .primitive, .record, .tuple, .tag_union, .list, .box, .func, .erased, .zst, .hole => Common.invariant("a compile-time root's named type was declared as another kind of type"),
                };
                // A recursive named type reaches itself again through its
                // backing; that reference is this copy.
                const copy = try self.types.add(.zst);
                try walk.narrowed.put(pair, copy);
                frame.copy = copy;
                const declared_args = declared_types.span(declared_named.args);
                if (declared_args.len != named.args.len) Common.invariant("a compile-time root's named type has other arguments than its declaration");
                for (declared_args, 0..) |declared_arg, index| {
                    try walk.frame_pairs.append(allocator, .{ .program = self.types.typeAt(named.args, index), .declared = declared_arg });
                }
                if (named.backing.get()) |backing| {
                    const declared_backing = declared_named.backing.get() orelse Common.invariant("a compile-time root's named type has a backing its declaration lacks");
                    try walk.frame_pairs.append(allocator, .{ .program = backing.ty, .declared = declared_backing.ty });
                }
            },
            // Callables, erased values, scalars and holes hold no row a join widens
            // at the root's own type, so none is ever widened.
            .primitive, .capture_record, .callable, .erased_fn, .erased_capture_ptr, .zst, .hole => Common.invariant("a compile-time root's leaf type was widened"),
        }
        frame.children_len = @as(u32, @intCast(walk.frame_pairs.items.len)) - frame.children_start;
        try walk.frames.append(allocator, frame);
        return null;
    }

    /// Build a frame's narrowed type from its children's.
    fn finishNarrow(self: *Lowerer, walk: *DeclaredWalk, frame: NarrowFrame) Common.LowerError!Type.TypeId {
        const children = walk.frame_pairs.items[frame.children_start..][0..frame.children_len];
        const results = walk.results.items[frame.results_start..];
        if (results.len != children.len) Common.invariant("a narrowed compile-time root type lost a child's type");
        var changed = false;
        for (children, results) |child, result| changed = changed or result != child.program;
        switch (self.types.get(frame.pair.program)) {
            .tag_union => |span| {
                const chosen = walk.frame_tags.items[frame.tags_start..];
                if (chosen.len != span.len) changed = true;
                if (!changed) return frame.pair.program;
                const kept = try self.allocator.alloc(Type.Tag, chosen.len);
                defer self.allocator.free(kept);
                var next: usize = 0;
                for (chosen, kept) |tag, *out| {
                    const payloads = results[next..][0..tag.payloads.len];
                    const program_payloads = children[next..][0..tag.payloads.len];
                    next += tag.payloads.len;
                    var payloads_changed = false;
                    for (program_payloads, payloads) |program_payload, payload| payloads_changed = payloads_changed or payload != program_payload.program;
                    out.* = .{ .name = tag.name, .checked_name = tag.checked_name, .payloads = if (payloads_changed) try self.types.addSpan(payloads) else tag.payloads };
                }
                return try self.types.add(.{ .tag_union = try self.types.addTags(kept) });
            },
            .record => |span| {
                if (!changed) return frame.pair.program;
                const fields = try self.allocator.alloc(Type.Field, span.len);
                defer self.allocator.free(fields);
                for (fields, results, 0..) |*field, result, index| {
                    field.* = self.types.fieldAt(span, index);
                    field.ty = result;
                }
                return try self.types.add(.{ .record = try self.types.addFields(fields) });
            },
            .tuple => {
                if (!changed) return frame.pair.program;
                return try self.types.add(.{ .tuple = try self.types.addSpan(results) });
            },
            .list => return if (changed) try self.types.add(.{ .list = results[0] }) else frame.pair.program,
            .box => return if (changed) try self.types.add(.{ .box = results[0] }) else frame.pair.program,
            .named => |named| {
                // A lifted type is stored as its backing at the declared type.
                const copy = frame.copy orelse return results[0];
                var narrowed = named;
                narrowed.args = try self.types.addSpan(results[0..named.args.len]);
                if (narrowed.backing.get()) |backing| {
                    var retargeted = backing;
                    retargeted.ty = results[named.args.len];
                    narrowed.backing = .some(retargeted);
                }
                try self.types.set(copy, .{ .named = narrowed });
                return copy;
            },
            .primitive, .capture_record, .callable, .erased_fn, .erased_capture_ptr, .zst, .hole => Common.invariant("a compile-time root's leaf type was widened"),
        }
    }

    /// One requirement of a pair fitting its declaration: it holds when one
    /// of its alternatives does. `FitAlternative`s are spans of pairs that
    /// must all fit.
    const FitRequirement = struct { alternatives_start: u32, alternatives_len: u32 };
    const FitAlternative = struct { pairs_start: u32, pairs_len: u32 };

    /// One pair being checked: every requirement must hold.
    const FitFrame = struct {
        pair: DeclaredTypePair,
        requirements_start: u32,
        requirements_len: u32,
        requirement: u32 = 0,
        alternative: u32 = 0,
        pair_index: u32 = 0,
    };

    /// The state of one fit check.
    const FitWalk = struct {
        /// Each pair's finished answer; a pair still being checked fits as
        /// far as its other parts do.
        answers: std.AutoHashMap(DeclaredTypePair, bool),
        active: std.AutoHashMap(DeclaredTypePair, void),
        frames: std.ArrayList(FitFrame) = .empty,
        requirements: std.ArrayList(FitRequirement) = .empty,
        alternatives: std.ArrayList(FitAlternative) = .empty,
        pairs: std.ArrayList(DeclaredTypePair) = .empty,

        fn deinit(self: *FitWalk) void {
            const allocator = self.answers.allocator;
            self.answers.deinit();
            self.active.deinit();
            self.frames.deinit(allocator);
            self.requirements.deinit(allocator);
            self.alternatives.deinit(allocator);
            self.pairs.deinit(allocator);
        }
    };

    /// Whether a variant's program payloads fit its declared payloads: the
    /// same kinds of type, primitives, record fields, arities and labels,
    /// the checks that keep two variants of one label apart (design.md "Row
    /// Joins").
    fn fitsDeclaredPayloads(self: *Lowerer, program_payloads: Type.Span, declared_payloads: MonoType.Span) Common.LowerError!bool {
        const declared = self.solved.lifted.types.view().span(declared_payloads);
        if (declared.len != program_payloads.len) return false;
        var walk: FitWalk = .{
            .answers = std.AutoHashMap(DeclaredTypePair, bool).init(self.allocator),
            .active = std.AutoHashMap(DeclaredTypePair, void).init(self.allocator),
        };
        defer walk.deinit();
        for (declared, 0..) |declared_payload, index| {
            if (!try self.fitsDeclared(&walk, .{ .program = self.types.typeAt(program_payloads, index), .declared = declared_payload })) return false;
        }
        return true;
    }

    fn fitsDeclared(self: *Lowerer, walk: *FitWalk, root: DeclaredTypePair) Common.LowerError!bool {
        var answer: bool = if (try self.enterFit(walk, root)) |done| return done else undefined;
        while (walk.frames.items.len != 0) {
            const top = &walk.frames.items[walk.frames.items.len - 1];
            const step = self.nextFitPair(walk, top);
            switch (step) {
                .pair => |pair| {
                    if (try self.enterFit(walk, pair)) |done| self.takeFitAnswer(walk, done);
                    continue;
                },
                .done => |fits| answer = fits,
            }
            const frame = walk.frames.pop().?;
            walk.requirements.shrinkRetainingCapacity(frame.requirements_start);
            _ = walk.active.remove(frame.pair);
            try walk.answers.put(frame.pair, answer);
            if (walk.frames.items.len == 0) return answer;
            self.takeFitAnswer(walk, answer);
        }
        unreachable; // enterFit pushed a frame, and the loop returns when it pops the last one
    }

    const FitStep = union(enum) { pair: DeclaredTypePair, done: bool };

    /// The next pair the top frame waits on, or its answer once every
    /// requirement held or one could not.
    fn nextFitPair(_: *Lowerer, walk: *FitWalk, frame: *FitFrame) FitStep {
        while (true) {
            if (frame.requirement == frame.requirements_len) return .{ .done = true };
            const requirement = walk.requirements.items[frame.requirements_start + frame.requirement];
            if (frame.alternative == requirement.alternatives_len) return .{ .done = false };
            const alternative = walk.alternatives.items[requirement.alternatives_start + frame.alternative];
            if (frame.pair_index == alternative.pairs_len) {
                frame.requirement += 1;
                frame.alternative = 0;
                frame.pair_index = 0;
                continue;
            }
            return .{ .pair = walk.pairs.items[alternative.pairs_start + frame.pair_index] };
        }
    }

    /// Advance the top frame past the pair it waited on.
    fn takeFitAnswer(_: *Lowerer, walk: *FitWalk, fits: bool) void {
        const frame = &walk.frames.items[walk.frames.items.len - 1];
        if (fits) {
            frame.pair_index += 1;
        } else {
            frame.alternative += 1;
            frame.pair_index = 0;
        }
    }

    /// `pair`'s answer when it needs no frame, or null after opening one.
    fn enterFit(self: *Lowerer, walk: *FitWalk, pair: DeclaredTypePair) Common.LowerError!?bool {
        if (walk.answers.get(pair)) |known| return known;
        // A pair met again inside itself fits as far as its other parts do.
        if (walk.active.contains(pair)) return true;
        const allocator = self.allocator;
        const declared_types = self.solved.lifted.types.view();
        const declared = declared_types.get(pair.declared);
        const requirements_start: u32 = @intCast(walk.requirements.items.len);
        const Single = struct {
            fn add(w: *FitWalk, a: Allocator, child: DeclaredTypePair) Allocator.Error!void {
                try w.requirements.append(a, .{ .alternatives_start = @intCast(w.alternatives.items.len), .alternatives_len = 1 });
                try w.alternatives.append(a, .{ .pairs_start = @intCast(w.pairs.items.len), .pairs_len = 1 });
                try w.pairs.append(a, child);
            }
        };
        switch (self.types.get(pair.program)) {
            .primitive => |primitive| return declared == .primitive and std.meta.eql(primitive, declared.primitive),
            .record => |span| {
                if (declared != .record) return false;
                const declared_fields = declared_types.fieldSpan(declared.record);
                if (declared_fields.len != span.len) return false;
                for (declared_fields, 0..) |declared_field, index| {
                    const field = self.types.fieldAt(span, index);
                    if (field.name != declared_field.name) {
                        walk.requirements.shrinkRetainingCapacity(requirements_start);
                        return false;
                    }
                    try Single.add(walk, allocator, .{ .program = field.ty, .declared = declared_field.ty });
                }
            },
            .tuple => |span| {
                if (declared != .tuple) return false;
                const declared_items = declared_types.span(declared.tuple);
                if (declared_items.len != span.len) return false;
                for (declared_items, 0..) |declared_item, index| {
                    try Single.add(walk, allocator, .{ .program = self.types.typeAt(span, index), .declared = declared_item });
                }
            },
            .tag_union => |span| {
                if (declared != .tag_union) return false;
                for (declared_types.tagSpan(declared.tag_union)) |declared_tag| {
                    const declared_payloads = declared_types.span(declared_tag.payloads);
                    const alternatives_start: u32 = @intCast(walk.alternatives.items.len);
                    for (0..span.len) |index| {
                        const tag = self.types.tagAt(span, index);
                        if (tag.name != declared_tag.name or tag.payloads.len != declared_payloads.len) continue;
                        try walk.alternatives.append(allocator, .{ .pairs_start = @intCast(walk.pairs.items.len), .pairs_len = @intCast(declared_payloads.len) });
                        for (declared_payloads, 0..) |declared_payload, payload_index| {
                            try walk.pairs.append(allocator, .{ .program = self.types.typeAt(tag.payloads, payload_index), .declared = declared_payload });
                        }
                    }
                    const alternatives_len = @as(u32, @intCast(walk.alternatives.items.len)) - alternatives_start;
                    if (alternatives_len == 0) {
                        walk.requirements.shrinkRetainingCapacity(requirements_start);
                        return false;
                    }
                    try walk.requirements.append(allocator, .{ .alternatives_start = alternatives_start, .alternatives_len = alternatives_len });
                }
            },
            .list => |elem| {
                if (declared != .list) return false;
                try Single.add(walk, allocator, .{ .program = elem, .declared = declared.list });
            },
            .box => |elem| {
                if (declared != .box) return false;
                try Single.add(walk, allocator, .{ .program = elem, .declared = declared.box });
            },
            .named => |named| {
                if (declared != .named) {
                    const backing = liftedBacking(named, declared) orelse return false;
                    try Single.add(walk, allocator, .{ .program = backing, .declared = pair.declared });
                } else {
                    if (!std.meta.eql(named.def, declared.named.def)) return false;
                    const declared_args = declared_types.span(declared.named.args);
                    if (declared_args.len != named.args.len) return false;
                    for (declared_args, 0..) |declared_arg, index| {
                        try Single.add(walk, allocator, .{ .program = self.types.typeAt(named.args, index), .declared = declared_arg });
                    }
                }
            },
            .callable, .erased_fn => return declared == .func or declared == .erased,
            .zst => return switch (declared) {
                .zst => true,
                .record => |fields| fields.len == 0,
                .tuple => |items| items.len == 0,
                .primitive, .named, .tag_union, .list, .box, .func, .erased, .hole => false,
            },
            // A hole equals only itself.
            .hole => return declared == .hole,
            .capture_record, .erased_capture_ptr => return false,
        }
        try walk.active.put(pair, {});
        try walk.frames.append(allocator, .{
            .pair = pair,
            .requirements_start = requirements_start,
            .requirements_len = @as(u32, @intCast(walk.requirements.items.len)) - requirements_start,
        });
        return null;
    }

    // Const schemas //
    //
    // A type's ConstStore plan and type are built from its components' plans
    // and types, and a callable's from its captures'. Each unfinished build
    // waits in a `ConstFrame` on one explicit stack while a component's is
    // built, so type nesting never becomes native call depth. Components
    // are built, and names interned and spans appended, in the order a
    // direct recursive build visited them.

    const ConstTask = union(enum) {
        plan: ConstPlanTask,
        ty: ConstTypeTask,
        fn_set: FnSetTask,
        erased_fns: ErasedFnsTask,
        capture_slots: CaptureSlotsTask,
    };

    const ConstResult = union(enum) {
        plan: LirProgram.ConstPlanId,
        ty: const_store.ConstTypeId,
        fn_set: LirProgram.FnSetId,
        erased_fns: LirProgram.ErasedFnsId,
        /// Owned by the receiver.
        capture_slots: []const LirProgram.CaptureSlot,

        fn get(self: ConstResult, comptime tag: std.meta.Tag(ConstResult)) @FieldType(ConstResult, @tagName(tag)) {
            if (std.meta.activeTag(self) != tag) Common.invariant("ConstStore schema frame received the wrong result kind");
            return @field(self, @tagName(tag));
        }
    };

    const ConstStep = union(enum) {
        call: ConstTask,
        ret: ConstResult,
    };

    fn runConstSchema(self: *Lowerer, root: ConstTask) Common.LowerError!ConstResult {
        var frames: std.ArrayList(ConstTask) = .empty;
        defer frames.deinit(self.allocator);
        errdefer {
            // Reservations nest, so the innermost frame releases first.
            var index = frames.items.len;
            while (index > 0) {
                index -= 1;
                self.releaseConstTask(&frames.items[index]);
            }
        }
        try frames.append(self.allocator, root);
        var input: ?ConstResult = null;
        while (true) {
            const task = &frames.items[frames.items.len - 1];
            const step = try self.stepConstTask(task, input);
            input = null;
            switch (step) {
                .call => |child| try frames.append(self.allocator, child),
                .ret => |result| {
                    _ = frames.pop();
                    if (frames.items.len == 0) return result;
                    input = result;
                },
            }
        }
    }

    fn stepConstTask(self: *Lowerer, task: *ConstTask, input: ?ConstResult) Common.LowerError!ConstStep {
        return switch (task.*) {
            .plan => |*plan| try self.stepConstPlan(plan, input),
            .ty => |*ty| try self.stepConstType(ty, input),
            .fn_set => |*fn_set| try self.stepFnSet(fn_set, input),
            .erased_fns => |*erased_fns| try self.stepErasedFns(erased_fns, input),
            .capture_slots => |*slots| try self.stepCaptureSlots(slots, input),
        };
    }

    /// Free what an unfinished task owns and undo what it reserved.
    fn releaseConstTask(self: *Lowerer, task: *ConstTask) void {
        switch (task.*) {
            .plan => |*plan| {
                if (plan.reserved) |id| {
                    if (plan.declared) |declared| {
                        const pair: DeclaredTypePair = .{ .program = plan.ty, .declared = declared };
                        if (self.declared_plan_map.get(pair) == id) _ = self.declared_plan_map.remove(pair);
                    } else if (self.const_plan_map.get(plan.ty) == id) _ = self.const_plan_map.remove(plan.ty);
                }
                self.allocator.free(plan.plans);
                for (plan.variants[0..plan.variants_initialized]) |variant| {
                    self.allocator.free(variant.name);
                    self.allocator.free(variant.payloads);
                }
                self.allocator.free(plan.variants);
                self.allocator.free(plan.payloads);
                self.allocator.free(plan.variant_name);
            },
            .ty => |*ty| {
                if (ty.reserved) |id| {
                    if (self.const_type_map.get(ty.ty) == id) _ = self.const_type_map.remove(ty.ty);
                }
                ty.ids.deinit(self.allocator);
                ty.args.deinit(self.allocator);
                ty.fields.deinit(self.allocator);
                ty.tags.deinit(self.allocator);
                ty.declared.deinit(self.allocator);
            },
            .fn_set => |*fn_set| {
                for (fn_set.variants[0..fn_set.index]) |variant| freeConstCallableEntry(self.allocator, variant.captures, variant.template);
                self.allocator.free(fn_set.variants);
                self.allocator.free(fn_set.captures);
            },
            .erased_fns => |*erased_fns| {
                for (erased_fns.entries[0..erased_fns.index]) |entry| freeConstCallableEntry(self.allocator, entry.captures, entry.template.?);
                self.allocator.free(erased_fns.entries);
                self.allocator.free(erased_fns.captures);
            },
            .capture_slots => |*slots| self.allocator.free(slots.slots),
        }
    }

    fn freeConstCallableEntry(allocator: Allocator, captures: []const LirProgram.CaptureSlot, template: LirProgram.FnTemplate) void {
        if (captures.len > 0) allocator.free(captures);
        check.ConstStore.freeVector(allocator, template.evidence);
        if (template.evidence_frames.len > 0) allocator.free(template.evidence_frames);
    }

    const ConstPlanTask = struct {
        ty: Type.TypeId,
        /// The value's static type, or null once the task starts for a type
        /// planned at its own rows (`planAtOwnRows`).
        declared: ?MonoType.TypeId,
        /// The plan this task reserved for `ty`.
        reserved: ?LirProgram.ConstPlanId = null,
        started: bool = false,
        index: usize = 0,
        /// A tuple's or record's component plans. Owned.
        plans: []LirProgram.ConstPlanId = &.{},
        /// A tag union's variants. Owned, with the first
        /// `variants_initialized` complete.
        variants: []LirProgram.ConstTagVariant = &.{},
        variants_initialized: usize = 0,
        /// The current variant's name and payload plans. Owned.
        variant_name: []const u8 = &.{},
        payloads: []LirProgram.ConstPlanId = &.{},
        payload_index: usize = 0,
        /// The current variant's index in the type's row, its discriminant.
        variant_index: u32 = 0,
        /// Whether the current variant's name and payloads are allocated.
        variant_started: bool = false,
    };

    fn putConstPlan(self: *Lowerer, task: *const ConstPlanTask, id: LirProgram.ConstPlanId) std.mem.Allocator.Error!void {
        if (task.declared) |declared| {
            try self.declared_plan_map.put(self.allocator, .{ .program = task.ty, .declared = declared }, id);
        } else {
            try self.const_plan_map.put(task.ty, id);
        }
    }

    /// The static type of part `index` of a list, box, tuple or record being
    /// planned, when it is planned at declared rows.
    fn declaredPart(self: *Lowerer, task: *const ConstPlanTask, index: usize) ?MonoType.TypeId {
        const types = self.solved.lifted.types.view();
        return switch (self.declaredStructure(task.declared orelse return null)) {
            .list, .box => |elem| elem,
            .tuple => |items| types.span(items)[index],
            .record => |fields| types.fieldSpan(fields)[index].ty,
            .primitive, .named, .tag_union, .func, .erased, .zst, .hole => Common.invariant("a stored aggregate was declared as another kind of type"),
        };
    }

    /// The tags the static type of a stored tag union lists.
    fn declaredTags(self: *Lowerer, declared: MonoType.TypeId) []const MonoType.Tag {
        return switch (self.declaredStructure(declared)) {
            .tag_union => |tags| self.solved.lifted.types.view().tagSpan(tags),
            .primitive, .named, .record, .tuple, .list, .box, .func, .erased, .zst, .hole => Common.invariant("a stored tag union was declared as another kind of type"),
        };
    }

    fn stepConstPlan(self: *Lowerer, task: *ConstPlanTask, input: ?ConstResult) Common.LowerError!ConstStep {
        const content = self.types.get(task.ty);
        if (!task.started) {
            task.started = true;
            if (self.const_plan_map.get(task.ty)) |existing| return .{ .ret = .{ .plan = existing } };
            if (task.declared) |declared| if (try self.planAtOwnRows(task.ty)) {
                task.declared = null;
            } else if (self.declared_plan_map.get(.{ .program = task.ty, .declared = declared })) |existing| {
                return .{ .ret = .{ .plan = existing } };
            };
            if (content == .named and content.named.kind == .alias) {
                // Aliases are transparent values. Reuse the backing plan so
                // ConstStore never records an alias as a nominal wrapper.
                const backing = content.named.backing.get() orelse Common.invariant("alias without backing reached ConstStore plan output");
                return .{ .call = .{ .plan = .{
                    .ty = backing.ty,
                    .declared = if (task.declared) |declared| self.declaredBacking(content.named, declared) else null,
                } } };
            }

            const id: LirProgram.ConstPlanId = @fromBackingInt(@intCast(@as(u32, @intCast(self.result.const_plans.items.len))));
            try self.result.const_plans.append(self.allocator, .pending);
            try self.putConstPlan(task, id);
            task.reserved = id;
            switch (content) {
                .tuple => |items| task.plans = try self.allocator.alloc(LirProgram.ConstPlanId, items.len),
                .record => |fields| task.plans = try self.allocator.alloc(LirProgram.ConstPlanId, fields.len),
                .tag_union => |tags| task.variants = try self.allocator.alloc(LirProgram.ConstTagVariant, if (task.declared) |declared|
                    self.declaredTags(declared).len
                else
                    tags.len),
                .primitive, .zst, .hole, .list, .box, .named, .callable, .erased_fn, .capture_record, .erased_capture_ptr => {},
            }
        } else if (task.reserved == null) {
            // The alias's backing plan.
            const backing_plan = input.?.get(.plan);
            try self.putConstPlan(task, backing_plan);
            return .{ .ret = .{ .plan = backing_plan } };
        }

        const plan: LirProgram.ConstPlan = switch (content) {
            .primitive => |primitive| switch (primitive) {
                .bool => Common.invariant("primitive Bool reached ConstStore plan output; Bool must be a checked named tag union"),
                .str => .str,
                .u8,
                .i8,
                .u16,
                .i16,
                .u32,
                .i32,
                .u64,
                .i64,
                .u128,
                .i128,
                .f32,
                .f64,
                .dec,
                .u8x16,
                .i8x16,
                .u16x8,
                .i16x8,
                .u32x4,
                .i32x4,
                .u64x2,
                .i64x2,
                => .scalar,
            },
            .zst => .zst,
            .hole => Common.invariant("a demand hole reached a constant plan"),
            .list => |elem| if (input) |elem_plan| .{ .list = elem_plan.get(.plan) } else return .{ .call = .{ .plan = .{ .ty = elem, .declared = self.declaredPart(task, 0) } } },
            .box => |elem| if (input) |elem_plan| .{ .box = elem_plan.get(.plan) } else return .{ .call = .{ .plan = .{ .ty = elem, .declared = self.declaredPart(task, 0) } } },
            .tuple, .record => blk: {
                if (input) |component| {
                    task.plans[task.index] = component.get(.plan);
                    task.index += 1;
                }
                if (task.index < task.plans.len) return .{
                    .call = .{
                        .plan = .{
                            .ty = switch (content) {
                                .tuple => |items| self.types.typeAt(items, task.index),
                                .record => |fields| self.types.fieldAt(fields, task.index).ty,
                                .primitive, .named, .capture_record, .tag_union, .callable, .list, .box, .erased_fn, .erased_capture_ptr, .zst, .hole => unreachable, // this switch is inside the .tuple, .record prong
                            },
                            .declared = self.declaredPart(task, task.index),
                        },
                    },
                };
                const plans = task.plans;
                task.plans = &.{};
                break :blk if (content == .tuple) .{ .tuple = plans } else .{ .record = plans };
            },
            .tag_union => |tags| blk: {
                if (input) |payload| {
                    task.payloads[task.payload_index] = payload.get(.plan);
                    task.payload_index += 1;
                }
                while (task.variants_initialized < task.variants.len) {
                    const declared_tag: ?MonoType.Tag = if (task.declared) |declared| self.declaredTags(declared)[task.variants_initialized] else null;
                    if (!task.variant_started) {
                        task.variant_index = if (declared_tag) |wanted| try self.declaredVariantIndex(tags, wanted) else @intCast(task.variants_initialized);
                    }
                    const tag = self.types.tagAt(tags, task.variant_index);
                    if (!task.variant_started) {
                        task.variant_name = try self.allocator.dupe(u8, self.solved.lifted.names.tagLabelText(tag.name));
                        task.payloads = try self.allocator.alloc(LirProgram.ConstPlanId, tag.payloads.len);
                        task.variant_started = true;
                    }
                    if (task.payload_index < tag.payloads.len) return .{ .call = .{ .plan = .{
                        .ty = self.types.typeAt(tag.payloads, task.payload_index),
                        .declared = if (declared_tag) |wanted| self.solved.lifted.types.view().span(wanted.payloads)[task.payload_index] else null,
                    } } };
                    task.variants[task.variants_initialized] = .{
                        .name = task.variant_name,
                        .checked_name = tag.checked_name,
                        .discriminant = task.variant_index,
                        .payloads = task.payloads,
                    };
                    task.variants_initialized += 1;
                    task.variant_name = &.{};
                    task.payloads = &.{};
                    task.payload_index = 0;
                    task.variant_started = false;
                }
                const variants = task.variants;
                task.variants = &.{};
                task.variants_initialized = 0;
                break :blk .{ .tag_union = variants };
            },
            .named => |named| blk: {
                const backing = named.backing.get() orelse Common.invariant("named type without backing reached ConstStore plan output");
                const backing_plan = input orelse return .{ .call = .{ .plan = .{
                    .ty = backing.ty,
                    .declared = if (task.declared) |declared| self.declaredBacking(named, declared) else null,
                } } };
                break :blk .{ .named = .{
                    .named_type = .{ .module = named.named_type.module },
                    .backing = backing_plan.get(.plan),
                } };
            },
            .callable => |variants| if (input) |fn_set| .{ .fn_value = fn_set.get(.fn_set) } else return .{ .call = .{ .fn_set = .{ .ty = task.ty, .variants_span = variants } } },
            .erased_fn => |erased| if (input) |erased_fns| .{ .erased_fn = erased_fns.get(.erased_fns) } else return .{ .call = .{ .erased_fns = .{ .ty = task.ty, .members = erased.members } } },
            .capture_record => Common.invariant("capture record reached root ConstStore plan output"),
            .erased_capture_ptr => Common.invariant("erased capture pointer reached root ConstStore plan output"),
        };
        const id = task.reserved.?;
        self.result.const_plans.items[@backingInt(id)] = plan;
        task.reserved = null;
        return .{ .ret = .{ .plan = id } };
    }

    const ConstTypeTask = struct {
        ty: Type.TypeId,
        /// The type this task reserved for `ty`.
        reserved: ?const_store.ConstTypeId = null,
        cursor: u8 = 0,
        index: usize = 0,
        /// Component types gathered for the span being built.
        ids: std.ArrayList(const_store.ConstTypeId) = .empty,
        /// A named type's argument types, or a function's.
        args: std.ArrayList(const_store.ConstTypeId) = .empty,
        fields: std.ArrayList(const_store.TypeField) = .empty,
        tags: std.ArrayList(const_store.TypeTag) = .empty,
        declared: std.ArrayList(const_store.TypeDeclaredField) = .empty,
        args_span: @FieldType(@FieldType(const_store.ConstType, "named"), "args") = undefined,
        def: const_store.TypeDef = undefined,
        /// The solved function type a callable's const type is read from.
        solved_fn: ?Ref = null,
    };

    /// Cursor states of a const type build.
    const ConstTypeCursor = enum(u8) {
        start,
        components,
        /// A record field's value type, after its type.
        field_value,
        /// A named type's backing, after its args and declared order.
        named_backing,
        /// A callable's return type, after its args.
        callable_ret,
    };

    fn constTypeStep(ty: Type.TypeId) ConstStep {
        return .{ .call = .{ .ty = .{ .ty = ty } } };
    }

    fn finishConstType(self: *Lowerer, task: *ConstTypeTask, stored: const_store.ConstType) Common.LowerError!ConstStep {
        const id = task.reserved.?;
        try self.result.const_types.fill(id, stored);
        task.reserved = null;
        task.ids.deinit(self.allocator);
        task.args.deinit(self.allocator);
        task.fields.deinit(self.allocator);
        task.tags.deinit(self.allocator);
        task.declared.deinit(self.allocator);
        task.* = .{ .ty = task.ty };
        return .{ .ret = .{ .ty = id } };
    }

    fn stepConstType(self: *Lowerer, task: *ConstTypeTask, input: ?ConstResult) Common.LowerError!ConstStep {
        const allocator = self.allocator;
        const content = self.types.get(task.ty);
        switch (@as(ConstTypeCursor, @fromBackingInt(task.cursor))) {
            ConstTypeCursor.start => {
                if (self.const_type_map.get(task.ty)) |existing| return .{ .ret = .{ .ty = existing } };
                const id = try self.result.const_types.reserve();
                try self.const_type_map.put(task.ty, id);
                task.reserved = id;
                task.cursor = @backingInt(ConstTypeCursor.components);
                switch (content) {
                    .primitive => |primitive| return try self.finishConstType(task, .{ .primitive = constPrimitive(primitive) }),
                    .zst => return try self.finishConstType(task, .zst),
                    .hole => Common.invariant("a demand hole reached a constant type"),
                    .list, .box => |elem| return constTypeStep(elem),
                    // The solved source signature below is the durable authority for
                    // both callable shapes; runtime variant sets are irrelevant here
                    // and may legitimately be empty when every member is unreachable.
                    .callable, .erased_fn => {
                        const solved_fn_ty = self.callable_source_fn_map.get(task.ty) orelse
                            Common.invariant("callable const type lacked its solved source function type");
                        if (self.solved.types.get(solved_fn_ty.ty) != .func) Common.invariant("callable source type was not a function");
                        task.solved_fn = solved_fn_ty;
                    },
                    .capture_record => Common.invariant("capture record reached ConstStore type output as a captured value"),
                    .erased_capture_ptr => Common.invariant("erased capture pointer reached ConstStore type output as a captured value"),
                    .tuple, .record, .tag_union, .named => {},
                }
            },
            ConstTypeCursor.components => {
                const component = input.?.get(.ty);
                switch (content) {
                    .list => return try self.finishConstType(task, .{ .list = component }),
                    .box => return try self.finishConstType(task, .{ .box = component }),
                    .record => |fields| {
                        const field = self.types.fieldAt(fields, task.index);
                        task.fields.items[task.index].ty = component;
                        if (field.value_ty.get()) |value_ty| {
                            task.cursor = @backingInt(ConstTypeCursor.field_value);
                            return constTypeStep(value_ty);
                        }
                        task.fields.items[task.index].value_ty = .none;
                        task.fields.items[task.index].default = .of(try self.constFieldDefault(field.default.get()));
                        task.index += 1;
                    },
                    .named => |named| {
                        if (task.args.items.len < named.args.len) {
                            try task.args.append(allocator, component);
                        } else {
                            task.declared.items[task.index] = .{ .padding = component };
                            task.index += 1;
                        }
                    },
                    .tuple, .tag_union, .callable, .erased_fn => try task.ids.append(allocator, component),
                    .primitive, .zst, .hole, .capture_record, .erased_capture_ptr => unreachable, // cursor start returns for primitive and zst and rejects hole, capture_record, and erased_capture_ptr
                }
            },
            ConstTypeCursor.field_value => {
                const field = self.types.fieldAt(content.record, task.index);
                task.fields.items[task.index].value_ty = .some(input.?.get(.ty));
                task.fields.items[task.index].default = .of(try self.constFieldDefault(field.default.get()));
                task.index += 1;
                task.cursor = @backingInt(ConstTypeCursor.components);
            },
            ConstTypeCursor.named_backing => {
                const named = content.named;
                const backing = named.backing.get().?;
                return try self.finishConstType(task, .{ .named = .{
                    .named_type = .{ .module = named.named_type.module },
                    .def = task.def,
                    .kind = constNamedKind(named.kind),
                    .builtin_owner = named.builtin_owner,
                    .args = task.args_span,
                    .backing = .some(.{
                        .ty = input.?.get(.ty),
                        .use = constBackingUse(backing.use),
                        .authority = constBackingAuthority(backing.authority),
                    }),
                    .declared_order = try self.result.const_types.appendDeclaredFieldSpan(task.declared.items),
                } });
            },
            ConstTypeCursor.callable_ret => {
                // A callable's return type.
                return try self.finishConstType(task, .{ .func = .{
                    .args = task.args_span,
                    .ret = input.?.get(.ty),
                } });
            },
        }

        switch (content) {
            .tuple => |items| {
                if (task.ids.items.len < items.len) return constTypeStep(self.types.typeAt(items, task.ids.items.len));
                return try self.finishConstType(task, .{ .tuple = try self.result.const_types.appendTypeSpan(task.ids.items) });
            },
            .record => |fields| {
                if (task.index < fields.len) {
                    const field = self.types.fieldAt(fields, task.index);
                    try task.fields.append(allocator, .{
                        .name = try self.constRecordFieldName(field.name),
                        .ty = undefined,
                        .value_ty = .none,
                        .default = .none,
                    });
                    return constTypeStep(field.ty);
                }
                return try self.finishConstType(task, .{ .record = try self.result.const_types.appendFieldSpan(task.fields.items) });
            },
            .tag_union => |tags| {
                while (task.index < tags.len) {
                    const tag = self.types.tagAt(tags, task.index);
                    if (task.ids.items.len < tag.payloads.len) return constTypeStep(self.types.typeAt(tag.payloads, task.ids.items.len));
                    try task.tags.append(allocator, .{
                        .name = try self.constTagName(tag.name),
                        .checked_name = try self.constTagName(tag.checked_name),
                        .payloads = try self.result.const_types.appendTypeSpan(task.ids.items),
                    });
                    task.ids.clearRetainingCapacity();
                    task.index += 1;
                }
                return try self.finishConstType(task, .{ .tag_union = try self.result.const_types.appendTagSpan(task.tags.items) });
            },
            .named => |named| {
                if (task.args.items.len < named.args.len) return constTypeStep(self.types.typeAt(named.args, task.args.items.len));
                if (task.declared.items.len == 0 and named.declared_order.len != 0) {
                    try task.declared.resize(allocator, named.declared_order.len);
                }
                while (task.index < named.declared_order.len) {
                    switch (self.types.declaredFieldAt(named.declared_order, task.index)) {
                        .named => |name| {
                            task.declared.items[task.index] = .{ .named = try self.constRecordFieldName(name) };
                            task.index += 1;
                        },
                        .padding => |padding| return constTypeStep(padding),
                    }
                }
                task.def = try self.constTypeDef(named.def);
                task.args_span = try self.result.const_types.appendTypeSpan(task.args.items);
                if (named.backing.get()) |backing| {
                    task.cursor = @backingInt(ConstTypeCursor.named_backing);
                    return constTypeStep(backing.ty);
                }
                return try self.finishConstType(task, .{ .named = .{
                    .named_type = .{ .module = named.named_type.module },
                    .def = task.def,
                    .kind = constNamedKind(named.kind),
                    .builtin_owner = named.builtin_owner,
                    .args = task.args_span,
                    .backing = .none,
                    .declared_order = try self.result.const_types.appendDeclaredFieldSpan(task.declared.items),
                } });
            },
            // A callable's const type is its solved source signature, each
            // part lowered and then converted in order.
            .callable, .erased_fn => {
                const solved_fn = task.solved_fn.?;
                const func = self.solved.types.get(solved_fn.ty).func;
                const source_args = self.solved_types.span(func.args);
                if (task.ids.items.len < source_args.len) return constTypeStep(try self.lowerType(.{ .ty = source_args[task.ids.items.len], .env = solved_fn.env }));
                task.args_span = try self.result.const_types.appendTypeSpan(task.ids.items);
                task.cursor = @backingInt(ConstTypeCursor.callable_ret);
                return constTypeStep(try self.lowerType(.{ .ty = func.ret, .env = solved_fn.env }));
            },
            .primitive, .zst, .hole, .list, .box, .capture_record, .erased_capture_ptr => unreachable, // cursor start returns for primitive, zst, and capture contents, rejects hole, and cursor components returns for list and box
        }
    }

    const FnSetTask = struct {
        ty: Type.TypeId,
        variants_span: Type.Span,
        started: bool = false,
        value_layout: layout.Idx = undefined,
        /// Owned, with the first `index` complete.
        variants: []LirProgram.FnVariant = &.{},
        index: usize = 0,
        /// The current variant's capture slots. Owned.
        captures: []const LirProgram.CaptureSlot = &.{},
    };

    fn stepFnSet(self: *Lowerer, task: *FnSetTask, input: ?ConstResult) Common.LowerError!ConstStep {
        const type_variants = self.types.fnVariantSpan(task.variants_span);
        if (!task.started) {
            task.started = true;
            task.value_layout = try self.layoutOfType(task.ty);
            task.variants = try self.allocator.alloc(LirProgram.FnVariant, type_variants.len);
        }
        var waiting = input == null;
        if (input) |captures| task.captures = captures.get(.capture_slots);
        while (task.index < type_variants.len) {
            const index = task.index;
            const variant = GuardedList.at(type_variants, index);
            if (variant.capture_ty.get()) |capture_ty| {
                if (waiting) return .{ .call = .{ .capture_slots = .{ .ty = capture_ty, .fn_id = variant.target } } };
            }
            task.variants[index] = .{
                .id = @fromBackingInt(@intCast(@as(u32, @intCast(index)))),
                .discriminant = @intCast(index),
                .variant_index = @intCast(index),
                .payload_layout = if (variant.capture_ty.get()) |capture_ty|
                    try self.callablePayloadLayout(task.value_layout, type_variants.len, @intCast(index), capture_ty)
                else
                    .zst,
                .template = try constFnTemplateForFn(self, variant.target),
                .captures = task.captures,
            };
            task.captures = &.{};
            task.index += 1;
            waiting = true;
        }

        const id: LirProgram.FnSetId = @fromBackingInt(@intCast(@as(u32, @intCast(self.result.fn_sets.items.len))));
        try self.result.fn_sets.append(self.allocator, .{
            .layout = task.value_layout,
            .variants = task.variants,
        });
        task.variants = &.{};
        task.index = 0;
        return .{ .ret = .{ .fn_set = id } };
    }

    const ErasedFnsTask = struct {
        ty: Type.TypeId,
        members: Type.Span,
        started: bool = false,
        /// Owned, with the first `index` complete.
        entries: []LirProgram.ErasedFn = &.{},
        index: usize = 0,
        /// The current member's capture slots. Owned.
        captures: []const LirProgram.CaptureSlot = &.{},
    };

    fn stepErasedFns(self: *Lowerer, task: *ErasedFnsTask, input: ?ConstResult) Common.LowerError!ConstStep {
        // A member set proven empty means no value of this callable can exist
        // at runtime; the schema keeps the explicit empty table rather than
        // inventing an entry for code that can never run.
        const members = self.types.fnVariantSpan(task.members);
        if (!task.started) {
            task.started = true;
            task.entries = try self.allocator.alloc(LirProgram.ErasedFn, members.len);
        }
        var waiting = input == null;
        if (input) |captures| task.captures = captures.get(.capture_slots);
        while (task.index < members.len) {
            const member = GuardedList.at(members, task.index);
            if (member.capture_ty.get()) |capture_ty| {
                if (waiting) return .{ .call = .{ .capture_slots = .{ .ty = capture_ty, .fn_id = member.target } } };
            }
            const template = try constFnTemplateForFn(self, member.target);
            errdefer freeConstCallableEntry(self.allocator, &.{}, template);
            // A member the program never creates is named, not compiled: it
            // may read compile-time values this program does not have.
            const held = if (self.completed_erased_members) |completed| completed.contains(template) else false;
            const entry_proc = if (held) try self.markReachableFn(member.target) else try self.procPlaceholder(member.target);
            const capture_layout = if (member.capture_ty.get()) |capture_ty| try self.layoutOfType(capture_ty) else .zst;
            task.entries[task.index] = .{
                .on_drop = self.erasedCallableOnDrop(try self.frozenCaptureLayout(capture_layout)),
                .entry = entry_proc,
                .capture_layout = capture_layout,
                .template = template,
                .captures = task.captures,
            };
            task.captures = &.{};
            task.index += 1;
            waiting = true;
        }

        const id: LirProgram.ErasedFnsId = @fromBackingInt(@intCast(@as(u32, @intCast(self.result.erased_fns.items.len))));
        try self.result.erased_fns.append(self.allocator, .{
            .layout = try self.layoutOfType(task.ty),
            .entries = task.entries,
        });
        task.entries = &.{};
        task.index = 0;
        return .{ .ret = .{ .erased_fns = id } };
    }

    const CaptureSlotsTask = struct {
        ty: Type.TypeId,
        /// The function whose captures these are.
        fn_id: Type.FnId,
        /// Owned until returned.
        slots: []LirProgram.CaptureSlot = &.{},
        index: usize = 0,
        /// The current slot's stored type, once its own plan is built and the
        /// stored type's is next.
        storing: ?Type.TypeId = null,
    };

    fn stepCaptureSlots(self: *Lowerer, task: *CaptureSlotsTask, input: ?ConstResult) Common.LowerError!ConstStep {
        const content = self.types.get(task.ty);
        if (content != .capture_record) Common.invariant("function result capture slot output expected capture record type");
        const fields = self.types.captureFieldSpan(content.capture_record);
        // A capture is stored at its function's own static type for it, as a
        // root is at its declared one: rows this program joined into it are
        // no part of the stored value's type.
        const captures = self.captureSpan(self.fn_specs.items[@backingInt(task.fn_id)].captures);
        if (captures.len != fields.len) Common.invariant("a function's capture record differed from its captures");
        if (input) |result| {
            const slot = &task.slots[task.index];
            if (task.storing) |stored_ty| {
                slot.stored = .{ .ret_layout = try self.layoutOfType(stored_ty), .plan = result.get(.plan) };
                task.storing = null;
            } else {
                slot.plan = result.get(.plan);
                const field_ty = GuardedList.at(fields, task.index).ty;
                const declared_ty = self.solved.lifted.getLocal(captures[task.index].local).ty;
                const stored_ty = try self.declaredRootType(field_ty, declared_ty);
                if (stored_ty != field_ty) {
                    task.storing = stored_ty;
                    return .{ .call = .{ .plan = .{ .ty = stored_ty, .declared = declared_ty } } };
                }
            }
            task.index += 1;
        } else {
            task.slots = try self.allocator.alloc(LirProgram.CaptureSlot, fields.len);
        }
        if (task.index < fields.len) {
            const field = GuardedList.at(fields, task.index);
            const declared_ty = self.solved.lifted.getLocal(captures[task.index].local).ty;
            const checked_capture_id = field.checked_capture_id.get() orelse
                Common.invariant("ConstStore capture field had no checked capture identity");
            task.slots[task.index] = .{
                .id = checked_capture_id,
                .kind = field.capture_kind,
                .slot = @intCast(task.index),
                .ty = try self.constTypeOfMono(declared_ty),
                .plan = undefined,
                .storage = if (field.storage_ty == field.ty) .value else .recursive_box,
            };
            return .{ .call = .{ .plan = .{ .ty = field.ty, .declared = declared_ty } } };
        }
        const slots = task.slots;
        task.slots = &.{};
        return .{ .ret = .{ .capture_slots = slots } };
    }

    /// Identity of the procedure a specialization lowers to. The plain
    /// procedure of a layout-keyed Builtin template is named by its layouts
    /// (`layoutKeyedIdentity`); every other procedure by its solved types.
    fn procIdentity(self: *Lowerer, spec: FnSpec, entry: FnEntry) Common.LowerError!LIR.ProcIdentity {
        if (spec.abi == .finite and self.captureSpan(spec.captures).len == 0 and !spec.return_reuse.enabled()) {
            if (self.layout_keyed_source_digests[@backingInt(spec.source)]) |source_digest| {
                return try self.layoutKeyedIdentity(source_digest, entry.args, entry.ret);
            }
        }
        return try self.specIdentity(spec);
    }

    /// Identity of the plain procedure of a layout-keyed Builtin template
    /// (design.md "Layout-Keyed Builtin Procedures"). Its body is one
    /// allow-listed low-level operation over its parameters, whose lowering
    /// reads only the operand and result layouts, so the template's source
    /// identity together with those layouts' content digests determines the
    /// procedure's code. Specializations whose types differ but commit the
    /// same layouts render one identity and share one procedure.
    fn layoutKeyedIdentity(
        self: *Lowerer,
        source_digest: proc_identity.Identity,
        args: Type.Span,
        ret_ty: Type.TypeId,
    ) Common.LowerError!LIR.ProcIdentity {
        var hasher = base.TypeDigestHasher.init();
        hasher.update("roc.proc.layout-keyed.v1");
        hasher.update(&source_digest);
        const arg_count: u32 = @intCast(self.types.span(args).len);
        hasher.update(&[_]u8{ @truncate(arg_count), @truncate(arg_count >> 8), @truncate(arg_count >> 16), @truncate(arg_count >> 24) });
        for (0..arg_count) |i| {
            const arg_ty = GuardedList.at(self.types.span(args), i);
            hasher.update(&try self.result.layouts.contentDigest(try self.layoutOfType(arg_ty)));
        }
        hasher.update(&try self.result.layouts.contentDigest(try self.layoutOfType(ret_ty)));
        return .{ .bytes = hasher.finalResult() };
    }

    /// Identity of a specialization procedure, from its lifted source and the
    /// solved function type it was specialized at.
    fn specIdentity(self: *Lowerer, spec: FnSpec) std.mem.Allocator.Error!LIR.ProcIdentity {
        const renderer = proc_identity.Renderer{
            .allocator = self.allocator,
            .program = self.solved,
            .names = &self.solved.lifted.names,
            .source_digests = self.source_digests,
            .memo = &self.identity_memo,
        };
        const return_reuse: []const u8 = switch (spec.return_reuse) {
            .none => "no-return-reuse",
            .erased_callable => "erased-return-reuse",
        };
        return .{ .bytes = try renderer.specIdentity(spec.source, spec.solved_fn_ty, self.captureSpan(spec.captures), spec.captures.env, @tagName(spec.abi), return_reuse) };
    }

    /// The code key of a procedure whose identity names its template by site
    /// (`LIR.LirProcSpec.code_key`): the identity with the content key of
    /// the template's module, which every body of the module the procedure
    /// may contain is part of.
    fn procCodeKey(source: ?Mono.FnTemplate, identity: LIR.ProcIdentity) ?[32]u8 {
        const template = source orelse return null;
        _ = template.site_identity orelse return null;
        const module = switch (template.fn_def) {
            .local_template, .imported_template => |owner| owner.artifact,
            .nested => |nested| nested.owner.artifact,
            .local_hosted, .imported_hosted, .checked_generated, .parser_runtime, .encoder_for_runtime => Common.invariant("a function with a site identity had no template"),
        };
        var hasher = base.TypeDigestHasher.init();
        hasher.update("roc.proc.code-key.v1");
        hasher.update(&identity.bytes);
        hasher.update(&module.bytes);
        return hasher.finalResult();
    }

    /// Append every lambda-set member `root` mentions.
    fn collectCallableMembers(self: *Lowerer, root: Type.TypeId, out: *std.ArrayList(Type.FnId)) Common.LowerError!void {
        var visited = collections.DenseMap(Type.TypeId, void).init(self.allocator);
        defer visited.deinit();
        var stack = std.ArrayList(Type.TypeId).empty;
        defer stack.deinit(self.allocator);
        try stack.append(self.allocator, root);
        while (stack.pop()) |ty| {
            if ((try visited.getOrPut(ty)).found_existing) continue;
            switch (self.types.get(ty)) {
                .primitive, .zst, .hole, .erased_capture_ptr, .erased_fn => {},
                .list, .box => |elem| try stack.append(self.allocator, elem),
                .tuple => |span| try self.appendTypeSpan(&stack, span),
                .record => |span| {
                    const fields = self.types.fieldSpan(span);
                    for (0..fields.len) |index| {
                        const field = GuardedList.at(fields, index);
                        try stack.append(self.allocator, field.ty);
                        if (field.value_ty.get()) |value_ty| try stack.append(self.allocator, value_ty);
                    }
                },
                .capture_record => |span| {
                    const fields = self.types.captureFieldSpan(span);
                    for (0..fields.len) |index| try stack.append(self.allocator, GuardedList.at(fields, index).ty);
                },
                .tag_union => |span| {
                    const tags = self.types.tagSpan(span);
                    for (0..tags.len) |index| try self.appendTypeSpan(&stack, GuardedList.at(tags, index).payloads);
                },
                .callable => |span| {
                    const variants = self.types.fnVariantSpan(span);
                    for (0..variants.len) |index| {
                        const variant = GuardedList.at(variants, index);
                        try out.append(self.allocator, variant.target);
                        if (variant.capture_ty.get()) |capture_ty| try stack.append(self.allocator, capture_ty);
                    }
                },
                .named => |named| {
                    try self.appendTypeSpan(&stack, named.args);
                    if (named.backing.get()) |backing| try stack.append(self.allocator, backing.ty);
                },
            }
        }
    }

    /// Identity of a static-initializer procedure. These procedures exist only
    /// so target static-data materialization can run a value's construction;
    /// they are never emitted by a runtime backend, so their identity names
    /// the value's layout and the static-data slot it fills in this program.
    fn staticInitializerIdentity(self: *Lowerer, slot_id: LIR.StaticDataId, layout_idx: layout.Idx) std.mem.Allocator.Error!LIR.ProcIdentity {
        var hasher = base.TypeDigestHasher.init();
        hasher.update("roc.proc.static-initializer.v2");
        hasher.update(&try self.result.layouts.contentDigest(layout_idx));
        const slot: u32 = @backingInt(slot_id);
        hasher.update(&[_]u8{ @truncate(slot), @truncate(slot >> 8), @truncate(slot >> 16), @truncate(slot >> 24) });
        return .{ .bytes = hasher.finalResult() };
    }

    /// The slot holding `candidate` at `ty` in `layout_idx`, created on its
    /// first demand there. A value's bytes follow its layout and its type's
    /// representation, callable members included, so two demands share a slot
    /// exactly when their layouts are the same and their types are equivalent
    /// as representations. `declared_ty` is the candidate's static type.
    fn lirStaticDataFor(
        self: *Lowerer,
        candidate: Mono.StaticDataCandidate,
        ty: Type.TypeId,
        declared_ty: MonoType.TypeId,
        layout_idx: layout.Idx,
    ) Common.LowerError!LIR.StaticDataId {
        const request = StaticInitializerRequest{
            .static_data = candidate.static_data,
            .ty = ty,
            .layout_idx = layout_idx,
        };
        if (self.worker_callback) {
            return self.static_initializer_map.get(request) orelse
                self.missingWorkerPreparation("Solved-LIR worker referenced unprepared static data");
        }
        if (self.static_initializer_map.get(request)) |existing| return existing;
        const bucket = try self.static_initializer_slots.getOrPut(.{
            .static_data = candidate.static_data,
            .layout_idx = layout_idx,
            .shape = try self.representationShape(ty),
        });
        if (!bucket.found_existing) bucket.value_ptr.* = .empty;
        if (bucket.value_ptr.items.len > 0) {
            var visited = std.AutoHashMap(u64, void).init(self.allocator);
            defer visited.deinit();
            for (bucket.value_ptr.items) |existing| {
                visited.clearRetainingCapacity();
                if (!try self.representationTypesEquivalent(ty, existing.ty, &visited)) continue;
                try self.static_initializer_map.put(request, existing.slot);
                return existing.slot;
            }
        }
        const result_id: LIR.StaticDataId = @fromBackingInt(@intCast(@as(u32, @intCast(self.result.static_data_values.items.len))));
        try bucket.value_ptr.append(self.allocator, .{ .ty = ty, .slot = result_id });
        try self.static_initializer_map.put(request, result_id);
        const runtime_expr = switch (candidate.value) {
            .runtime => |runtime| runtime,
            .stored => {
                // Frozen straight from the stored node its request names: no
                // initializer builds it.
                const module: check.CheckedModule.ModuleId, const node: check.CheckedModule.ConstNodeId = switch (self.solved.lifted.static_data_values.get(@backingInt(candidate.static_data))) {
                    .stored => |stored| .{ check.CheckedModule.constModuleId(stored.const_locator), stored.node orelse Common.invariant("a stored list's static data request named no stored node") },
                    .stored_root => |root| .{ root.module, root.node },
                    .stored_image => |image| .{ image.module, image.node },
                    .inline_literal => Common.invariant("a stored list's static data request named a value-form expression"),
                };
                const plan = try self.constPlanOfType(ty, declared_ty);
                std.debug.assert(self.result.static_data_values.items.len == @backingInt(result_id));
                try self.result.static_data_values.append(self.allocator, .{
                    .initializer = .none,
                    .layout_idx = layout_idx,
                    .stored = .{
                        .module = module,
                        .node = node,
                        .plan = plan,
                    },
                });
                return result_id;
            },
        };

        const proc = try self.result.store.addProcSpec(.{
            .name = lirSymbol(self.symbols.fresh()),
            .identity = try self.staticInitializerIdentity(result_id, layout_idx),
            .args = LIR.LocalSpan.empty(),
            .body = .none,
            .ret_layout = layout_idx,
            .abi = .roc,
            .is_static_initializer = true,
        }, self.solved.lifted.exprLoc(runtime_expr));
        std.debug.assert(self.result.static_data_values.items.len == @backingInt(result_id));
        try self.result.static_data_values.append(self.allocator, .{
            .initializer = .some(proc),
            .layout_idx = layout_idx,
            .discriminant = try self.constructedExprDiscriminant(runtime_expr, ty, layout_idx),
        });
        try self.static_initializer_queue.append(self.allocator, .{
            .expr = runtime_expr,
            .env = self.type_env,
            .ty = ty,
            .proc = proc,
        });
        return result_id;
    }

    fn constRecordFieldName(self: *Lowerer, name: check.CheckedNames.RecordFieldNameId) std.mem.Allocator.Error!check.CheckedNames.RecordFieldNameId {
        return self.result.const_type_names.internRecordFieldLabel(self.solved.lifted.names.recordFieldLabelText(name));
    }

    fn constTagName(self: *Lowerer, name: check.CheckedNames.TagNameId) std.mem.Allocator.Error!check.CheckedNames.TagNameId {
        return self.result.const_type_names.internTagLabel(self.solved.lifted.names.tagLabelText(name));
    }

    fn constFieldDefault(self: *Lowerer, default: ?MonoType.FieldDefault) std.mem.Allocator.Error!?const_store.TypeFieldDefault {
        const field_default = default orelse return null;
        return .{
            .module = try self.result.const_type_names.internModuleIdentity(self.solved.lifted.names.moduleIdentityBytes(field_default.module)),
            .expr_node = field_default.expr_node,
        };
    }

    /// The stored form of a Monotype type, whose functions are its source
    /// signatures. Every reachable type is reserved before any is filled, so a
    /// recursive type refers to its own reservation.
    fn constTypeOfMono(self: *Lowerer, root: MonoType.TypeId) std.mem.Allocator.Error!const_store.ConstTypeId {
        var pending = std.ArrayList(MonoType.TypeId).empty;
        defer pending.deinit(self.allocator);
        const root_id = try self.reserveConstMonoType(root, &pending);
        var ids = std.ArrayList(const_store.ConstTypeId).empty;
        defer ids.deinit(self.allocator);
        var fields = std.ArrayList(const_store.TypeField).empty;
        defer fields.deinit(self.allocator);
        var tags = std.ArrayList(const_store.TypeTag).empty;
        defer tags.deinit(self.allocator);
        var declared = std.ArrayList(const_store.TypeDeclaredField).empty;
        defer declared.deinit(self.allocator);
        const types = self.solved.lifted.types.view();
        while (pending.pop()) |ty| {
            const id = self.const_mono_type_map.get(ty) orelse
                Common.invariant("a pending stored type had no reservation");
            ids.clearRetainingCapacity();
            const stored: const_store.ConstType = switch (types.get(ty)) {
                .primitive => |primitive| .{ .primitive = constPrimitive(primitive) },
                .named => |named| blk: {
                    for (types.span(named.args)) |arg| try ids.append(self.allocator, try self.reserveConstMonoType(arg, &pending));
                    declared.clearRetainingCapacity();
                    for (types.declaredFieldSpan(named.declared_order)) |field| {
                        try declared.append(self.allocator, switch (field) {
                            .named => |name| .{ .named = try self.constRecordFieldName(name) },
                            .padding => |padding| .{ .padding = try self.reserveConstMonoType(padding, &pending) },
                        });
                    }
                    break :blk .{ .named = .{
                        .named_type = .{ .module = named.named_type.module },
                        .def = try self.constTypeDef(named.def),
                        .kind = constNamedKind(named.kind),
                        .builtin_owner = named.builtin_owner,
                        .args = try self.result.const_types.appendTypeSpan(ids.items),
                        .backing = .of(if (named.backing.get()) |backing| .{
                            .ty = try self.reserveConstMonoType(backing.ty, &pending),
                            .use = constBackingUse(backing.use),
                            .authority = constBackingAuthority(backing.authority),
                        } else null),
                        .declared_order = try self.result.const_types.appendDeclaredFieldSpan(declared.items),
                    } };
                },
                .record => |span| blk: {
                    fields.clearRetainingCapacity();
                    for (types.fieldSpan(span)) |field| {
                        try fields.append(self.allocator, .{
                            .name = try self.constRecordFieldName(field.name),
                            .ty = try self.reserveConstMonoType(field.ty, &pending),
                            .value_ty = .of(if (field.value_ty.get()) |value_ty| try self.reserveConstMonoType(value_ty, &pending) else null),
                            .default = .of(try self.constFieldDefault(field.default.get())),
                        });
                    }
                    break :blk .{ .record = try self.result.const_types.appendFieldSpan(fields.items) };
                },
                .tuple => |span| blk: {
                    for (types.span(span)) |item| try ids.append(self.allocator, try self.reserveConstMonoType(item, &pending));
                    break :blk .{ .tuple = try self.result.const_types.appendTypeSpan(ids.items) };
                },
                .tag_union => |span| blk: {
                    tags.clearRetainingCapacity();
                    for (types.tagSpan(span)) |tag| {
                        ids.clearRetainingCapacity();
                        for (types.span(tag.payloads)) |payload| try ids.append(self.allocator, try self.reserveConstMonoType(payload, &pending));
                        try tags.append(self.allocator, .{
                            .name = try self.constTagName(tag.name),
                            .checked_name = try self.constTagName(tag.checked_name),
                            .payloads = try self.result.const_types.appendTypeSpan(ids.items),
                        });
                    }
                    break :blk .{ .tag_union = try self.result.const_types.appendTagSpan(tags.items) };
                },
                .list => |elem| .{ .list = try self.reserveConstMonoType(elem, &pending) },
                .box => |elem| .{ .box = try self.reserveConstMonoType(elem, &pending) },
                .func => |func| blk: {
                    for (types.span(func.args)) |arg| try ids.append(self.allocator, try self.reserveConstMonoType(arg, &pending));
                    break :blk .{ .func = .{
                        .args = try self.result.const_types.appendTypeSpan(ids.items),
                        .ret = try self.reserveConstMonoType(func.ret, &pending),
                    } };
                },
                .erased => |digest| .{ .erased = digest },
                // A demand hole's variable has no demanded value, so no
                // position of it holds bytes.
                .zst, .hole => .zst,
            };
            try self.result.const_types.fill(id, stored);
        }
        return root_id;
    }

    fn reserveConstMonoType(
        self: *Lowerer,
        ty: MonoType.TypeId,
        pending: *std.ArrayList(MonoType.TypeId),
    ) std.mem.Allocator.Error!const_store.ConstTypeId {
        if (self.const_mono_type_map.get(ty)) |existing| return existing;
        const id = try self.result.const_types.reserve();
        try self.const_mono_type_map.put(ty, id);
        try pending.append(self.allocator, ty);
        return id;
    }

    fn constTypeDef(self: *Lowerer, def: MonoType.TypeDef) std.mem.Allocator.Error!const_store.TypeDef {
        return .{
            .module = try self.result.const_type_names.internModuleIdentity(self.solved.lifted.names.moduleIdentityBytes(def.module)),
            .type_name = try self.result.const_type_names.internTypeName(self.solved.lifted.names.typeNameText(def.type_name)),
            .source_decl = def.source_decl,
        };
    }

    fn callablePayloadLayout(
        self: *Lowerer,
        value_layout: layout.Idx,
        variant_count: usize,
        variant_index: u32,
        capture_ty: Type.TypeId,
    ) Common.LowerError!layout.Idx {
        const capture_layout = try self.layoutOfType(capture_ty);
        const value_layout_data = self.result.layouts.getLayout(value_layout);
        if (self.result.layouts.isZeroSized(value_layout_data)) {
            if (!self.result.layouts.isZeroSized(self.result.layouts.getLayout(capture_layout))) {
                Common.invariant("callable value layout is zero-sized but capture payload is not");
            }
            return .zst;
        }
        if (value_layout_data.tag == .tag_union) {
            return self.tagUnionPayloadLayout(value_layout, variant_index);
        }
        if (variant_count != 1) {
            Common.invariant("multi-variant callable with captures did not commit a tag-union layout");
        }
        return capture_layout;
    }

    fn fnTemplateForFn(self: *Lowerer, fn_id: Type.FnId) Mono.FnTemplate {
        const raw = @backingInt(fn_id);
        if (raw >= self.fn_entries.items.len) Common.invariant("function result referenced a missing function");
        return self.solved.lifted.fnSource(self.fn_entries.items[raw].spec.source) orelse
            Common.invariant("function result referenced a generated function without checked source identity");
    }

    fn writeRuntimeSchemas(self: *Lowerer) Common.LowerError!void {
        for (self.runtime_schema_requests.items) |request| {
            try self.writeRuntimeSchema(request);
        }
    }

    fn writeRuntimeSchema(self: *Lowerer, request: RuntimeSchemaRequest) Common.LowerError!void {
        const content = self.types.get(request.ty);
        if (content != .named) Common.invariant("runtime schema request did not reference a named Lambda Mono type");
        const named = content.named;
        if (named.def.module != request.def.module or named.def.type_name != request.def.type_name) {
            Common.invariant("runtime schema request named type identity changed before LIR lowering");
        }

        const backing = named.backing.get() orelse Common.invariant("runtime schema request referenced a named type without runtime backing");
        if (backing.use != .inspectable) {
            Common.invariant("runtime schema request referenced a named type whose backing is not inspectable");
        }
        _ = try self.layoutOfType(request.ty);

        const type_name = self.solved.lifted.names.typeNameText(request.def.type_name);
        switch (self.runtimeSchemaShape(backing.ty)) {
            .record => try self.writeRecordSchema(type_name, request.ty),
            .tag_union => try self.writeTagUnionSchema(type_name, request.ty),
        }
    }

    const RuntimeSchemaShape = enum {
        record,
        tag_union,
    };

    fn runtimeSchemaShape(self: *Lowerer, ty: Type.TypeId) RuntimeSchemaShape {
        var current = ty;
        while (true) {
            const content = self.types.get(current);
            if (content == .record) return .record;
            if (content == .tag_union) return .tag_union;
            if (content != .named) Common.invariant("runtime schema request backing was not a record or tag union");
            const backing = content.named.backing.get() orelse Common.invariant("runtime schema request crossed a named type without backing");
            if (backing.use != .inspectable) {
                Common.invariant("runtime schema request crossed a non-inspectable named backing");
            }
            current = backing.ty;
        }
    }

    fn writeRecordSchema(self: *Lowerer, type_name: []const u8, ty: Type.TypeId) Common.LowerError!void {
        const source = self.recordFields(ty);
        const schema_fields = try self.allocator.alloc(RuntimeRecordFieldSchema, source.len);
        errdefer {
            for (schema_fields) |field| self.allocator.free(field.name);
            self.allocator.free(schema_fields);
        }
        for (0..source.len) |index| {
            const field = GuardedList.at(source, index);
            schema_fields[index] = .{
                .name = try self.allocator.dupe(u8, self.solved.lifted.names.recordFieldLabelText(field.name)),
                .logical_index = @intCast(index),
            };
        }
        try self.runtime_schemas.records.append(self.allocator, .{
            .type_name = try self.allocator.dupe(u8, type_name),
            .fields = schema_fields,
        });
    }

    fn writeTagUnionSchema(self: *Lowerer, type_name: []const u8, ty: Type.TypeId) Common.LowerError!void {
        const source = self.tagUnionTags(ty);
        const schema_tags = try self.allocator.alloc(RuntimeTagSchema, source.len);
        errdefer {
            for (schema_tags) |tag| self.allocator.free(tag.name);
            self.allocator.free(schema_tags);
        }
        for (0..source.len) |index| {
            const tag = GuardedList.at(source, index);
            // A tag's discriminant is its position in the union's tag row.
            schema_tags[index] = .{
                .name = try self.allocator.dupe(u8, self.solved.lifted.names.tagLabelText(tag.name)),
                .discriminant = @intCast(index),
            };
        }
        try self.runtime_schemas.tag_unions.append(self.allocator, .{
            .type_name = try self.allocator.dupe(u8, type_name),
            .tags = schema_tags,
        });
    }

    fn lowerExprReturn(self: *Lowerer, where: LowerSite, expr_id: Lifted.ExprId, ret_ty: Type.TypeId) Common.LowerError!LIR.CFStmtId {
        // The proc signature carries the exact context-sensitive layout
        // committed for this specialization. Recursive types can have an
        // unboxed ordinary layout and a boxed recursive-slot layout for the
        // same monomorphic type, so recomputing from `ret_ty` here would lose
        // the explicit ABI choice.
        const proc_id = self.current_proc orelse Common.invariant("return lowering ran without a current procedure");
        const ret_layout = self.result.store.getProcSpecImmediate(proc_id).ret_layout;
        const ret_local = try self.addLocalForLayout(ret_layout);
        try self.local_types.put(ret_local, ret_ty);
        const ret_stmt = try self.result.store.addCFStmt(.{ .ret = .{ .value = ret_local } }, where.glue());
        const saved_return_target = self.current_return_target;
        self.current_return_target = ret_local;
        defer self.current_return_target = saved_return_target;
        return try self.lowerExprIntoAtType(where, ret_local, expr_id, ret_ty, ret_stmt);
    }

    /// The slot holding one evaluated root's completed value, created on its
    /// first demand. A root's value has one representation, so every read of
    /// it and the root's own completed-value materialization share one slot.
    /// `declared_ty` is the root's static type.
    fn comptimeValueSlot(
        self: *Lowerer,
        value_root: Common.ComptimeValueRoot,
        ty: Type.TypeId,
        declared_ty: MonoType.TypeId,
        layout_idx: layout.Idx,
    ) Common.LowerError!LIR.StaticDataId {
        const request = ComptimeValueRequest{
            .module = value_root.module,
            .root = value_root.root,
            .ty = ty,
            .layout_idx = layout_idx,
        };
        if (self.comptime_value_map.get(request)) |existing| return existing;
        if (self.worker_callback) self.missingWorkerPreparation("Solved-LIR worker referenced an unprepared compile-time value");
        const key = ComptimeRootKey{
            .module = value_root.module,
            .root = value_root.root,
            .ty = try self.types.typeDigest(&self.solved.lifted.names, ty),
        };
        if (self.comptime_root_slots.get(key)) |existing| {
            // The digest selects the candidate; equivalence decides. Sharing
            // a slot is sharing a representation, so it happens only when the
            // two types are exactly equivalent as representations, private
            // backings and callable members included.
            var visited = std.AutoHashMap(u64, void).init(self.allocator);
            defer visited.deinit();
            if (!try self.representationTypesEquivalent(ty, existing.ty, &visited)) {
                Common.invariant("one compile-time value digest named two distinct representations");
            }
            // A representation commits one layout, so a second one here would
            // mean the committed layout did not follow from the type.
            if (self.result.static_data_values.items[@backingInt(existing.slot)].layout_idx != layout_idx) {
                Common.invariant("one concrete compile-time value committed two layouts");
            }
            try self.comptime_value_map.put(request, existing.slot);
            return existing.slot;
        }
        const failure_slot = try self.createComptimeFailureMessageSlot(value_root);
        const id: LIR.StaticDataId = @fromBackingInt(@intCast(@as(u32, @intCast(self.result.static_data_values.items.len))));
        try self.result.static_data_values.append(self.allocator, .{
            .initializer = .none,
            .layout_idx = layout_idx,
            .discriminant = self.completedRootDiscriminant(value_root, ty, layout_idx),
            .compile_time_root = .{
                .module = value_root.module,
                .root = value_root.root,
                .const_locator = value_root.const_locator,
                .role = .{ .value = .{ .failure_slot = failure_slot, .plan = try self.constPlanOfType(ty, declared_ty) } },
            },
        });
        try self.comptime_value_map.put(request, id);
        try self.comptime_root_slots.put(key, .{ .ty = ty, .slot = id });
        return id;
    }

    fn createComptimeFailureMessageSlot(self: *Lowerer, root: Common.ComptimeValueRoot) Common.LowerError!LIR.StaticDataId {
        const layout_idx = try self.result.layouts.putStructFields(&.{
            .{ .index = 0, .layout = .u8 },
            .{ .index = 1, .layout = .str },
        });
        const record_layout = self.result.layouts.getLayout(layout_idx);
        const struct_idx = record_layout.getStruct().idx;
        const id: LIR.StaticDataId = @fromBackingInt(@intCast(@as(u32, @intCast(self.result.static_data_values.items.len))));
        try self.result.static_data_values.append(self.allocator, .{
            .initializer = .none,
            .layout_idx = layout_idx,
            .compile_time_root = .{
                .module = root.module,
                .root = root.root,
                .const_locator = null,
                .role = .{ .failure_message = .{
                    .failed_field = 0,
                    .message_field = 1,
                    .failed_offset = self.result.layouts.getStructFieldOffsetByOriginalIndex(struct_idx, 0),
                    .message_offset = self.result.layouts.getStructFieldOffsetByOriginalIndex(struct_idx, 1),
                } },
            },
        });
        return id;
    }

    fn lowerComptimeValueInto(
        self: *Lowerer,
        where: LowerSite,
        target: LIR.LocalId,
        value: Mono.ComptimeValue,
        ty: Type.TypeId,
        next: LIR.CFStmtId,
    ) Common.LowerError!LIR.CFStmtId {
        // A use may require a different layout. The completed
        // data writer converts it once; the read never executes a conversion.
        const root_ty = try self.lowerExprTy(value.initializer);
        const declared_ty = self.solved.lifted.getExpr(value.initializer).ty;
        if (root_ty != ty and !try self.comptimeReadSharesRoot(root_ty, ty)) {
            const root = self.solved.lifted.getComptimeValueRoot(value.root);
            const source_slot = try self.comptimeValueSlot(root, root_ty, declared_ty, try self.layoutOfType(root_ty));
            const slot = try self.comptimeRepresentationSlot(source_slot, ty, declared_ty, self.result.store.getLocal(target).layout_idx, .value);
            return try self.result.store.addCFStmt(.{ .assign_literal = .{
                .target = target,
                .value = try self.staticDataRead(slot),
                .next = next,
            } }, where.source());
        }
        return try self.lowerRootSlotReadInto(where, target, value, root_ty, declared_ty, next);
    }

    const ComptimeRepresentation = struct { source: LIR.StaticDataId, ty: Type.TypeId, layout_idx: layout.Idx, storage: LirProgram.CaptureSlotStorage };

    /// A second representation is explicitly linked to the root's original
    /// producer slot. Source lookup stays unambiguous; failure is shared.
    /// `declared_ty` is the root's static type.
    fn comptimeRepresentationSlot(self: *Lowerer, source: LIR.StaticDataId, ty: Type.TypeId, declared_ty: MonoType.TypeId, layout_idx: layout.Idx, storage: LirProgram.CaptureSlotStorage) Common.LowerError!LIR.StaticDataId {
        const key = ComptimeRepresentation{ .source = source, .ty = ty, .layout_idx = layout_idx, .storage = storage };
        if (self.comptime_representations.get(key)) |slot| return slot;
        if (self.worker_callback) self.missingWorkerPreparation("Solved-LIR worker referenced an unprepared completed representation");
        var root = self.result.static_data_values.items[@backingInt(source)].compile_time_root.?;
        root.role.value.plan = try self.constPlanOfType(ty, declared_ty);
        const slot: LIR.StaticDataId = @fromBackingInt(@intCast(self.result.static_data_values.items.len));
        try self.result.static_data_values.append(self.allocator, .{
            .initializer = .none,
            .layout_idx = layout_idx,
            .discriminant = self.completedRootDiscriminant(.{ .module = root.module, .root = root.root, .const_locator = root.const_locator }, ty, layout_idx),
            .compile_time_root = root,
            .representation_of = .{ .slot = source, .storage = storage },
        });
        try self.comptime_representations.put(self.allocator, key, slot);
        return slot;
    }

    /// The discriminant, at type `ty`, of the tag a completed root holds, when
    /// `layout_idx` stores it as a tag union.
    fn completedRootDiscriminant(self: *Lowerer, root: Common.ComptimeValueRoot, ty: Type.TypeId, layout_idx: layout.Idx) collections.OptionalU32 {
        if (self.result.layouts.getLayout(layout_idx).tag != .tag_union) return .none;
        const values = self.completed_scalar_values orelse return .none;
        const name = values.tagFor(root.module, root.root) orelse return .none;
        const tags = self.tagUnionTags(ty);
        var found: collections.OptionalU32 = .none;
        for (0..tags.len) |index| {
            if (!std.mem.eql(u8, self.solved.lifted.names.tagLabelText(GuardedList.at(tags, index).name), name)) continue;
            // A joined row holding the label at two payload types does not
            // say which of them the value was built at.
            if (found != .none) return .none;
            found = .some(@intCast(index));
        }
        return found;
    }

    /// The discriminant of the tag `expr` constructs at type `ty`, when it is
    /// a construction of one and `layout_idx` stores it as a tag union.
    fn constructedExprDiscriminant(self: *Lowerer, expr: Lifted.ExprId, ty: Type.TypeId, layout_idx: layout.Idx) Common.LowerError!collections.OptionalU32 {
        if (self.result.layouts.getLayout(layout_idx).tag != .tag_union) return .none;
        var current = self.solved.lifted.getExpr(expr).data;
        while (current == .nominal) current = self.solved.lifted.getExpr(current.nominal).data;
        if (current != .tag) return .none;
        return .some(try self.tagIndexForExpr(ty, current.tag.name, self.solved.lifted.exprSpan(current.tag.payloads)));
    }

    /// The value of a read of static data slot `slot`.
    fn staticDataRead(self: *Lowerer, slot: LIR.StaticDataId) Common.LowerError!LIR.LiteralValue {
        return .{ .static_data = .{
            .id = slot,
            .facts = try self.result.store.addOptionalStmtRow(LIR.LiteralExtra, .{
                .discriminant = self.result.static_data_values.items[@backingInt(slot)].discriminant.get(),
            }),
        } };
    }

    const ComptimeReadTypes = struct { root: Type.TypeId, read: Type.TypeId };

    /// Whether a read at `read_ty` takes the slot value of a root typed
    /// `root_ty` as stored: the two are one representation, or they commit
    /// one layout and encode the value identically beneath an outer nominal.
    fn comptimeReadSharesRoot(self: *Lowerer, root_ty: Type.TypeId, read_ty: Type.TypeId) Common.LowerError!bool {
        const key = ComptimeReadTypes{ .root = root_ty, .read = read_ty };
        if (self.comptime_read_shares_root.get(key)) |shares| return shares;
        var visited = std.AutoHashMap(u64, void).init(self.allocator);
        defer visited.deinit();
        var shares = try self.representationTypesEquivalent(root_ty, read_ty, &visited);
        if (!shares and self.layoutsMatch(try self.layoutOfType(root_ty), try self.layoutOfType(read_ty))) {
            visited.clearRetainingCapacity();
            shares = try self.typesEquivalentInMode(.value_encoding, self.runtimeBackingType(read_ty), self.runtimeBackingType(root_ty), &visited);
        }
        try self.comptime_read_shares_root.put(self.allocator, key, shares);
        return shares;
    }

    /// Read a root's slot into `target` at the root's own type, whose static
    /// type is `declared_ty`. The read's proof call is not consulted here.
    fn lowerRootSlotReadInto(
        self: *Lowerer,
        where: LowerSite,
        target: LIR.LocalId,
        value: Mono.ComptimeValue,
        ty: Type.TypeId,
        declared_ty: MonoType.TypeId,
        next: LIR.CFStmtId,
    ) Common.LowerError!LIR.CFStmtId {
        const root = self.solved.lifted.getComptimeValueRoot(value.root);
        const layout_idx = try self.layoutOfType(ty);
        // Recursive storage requires an immutable box around the completed
        // value. Store that representation in its own slot, rather than
        // allocating a new box each time the root is read.
        const destination_layout = self.result.store.getLocal(target).layout_idx;
        if (destination_layout != layout_idx) {
            const destination = self.result.layouts.getLayout(destination_layout);
            if (destination.tag != .box or destination.getIdx() != layout_idx) {
                Common.invariant("a completed root read has no explicit representation conversion");
            }
        }
        const proc_id = self.current_proc orelse Common.invariant("compile-time value lowering ran without a current procedure");
        const is_static_initializer = self.result.store.getProcSpecImmediate(proc_id).is_static_initializer;
        // Completed scalar values can use immediates. Every aggregate
        // reads its immutable slot.
        const runtime_values = if (is_static_initializer)
            null
        else
            self.completed_scalar_values orelse Common.invariant("code reading compile-time values was lowered before evaluation completed them");
        if (destination_layout == layout_idx) if (runtime_values) |values| {
            if (values.literalFor(root.module, root.root, layout_idx)) |literal| {
                return try self.result.store.addCFStmt(.{ .assign_literal = .{
                    .target = target,
                    .value = try literal.toLiteralValue(&self.result.store),
                    .next = next,
                } }, where.source());
            }
            // A string too short for target storage is its literal, as a
            // read restoring the stored string lowers.
            if (layout_idx == .str) if (values.shortStringFor(root.module, root.root)) |bytes| {
                return try self.result.store.addCFStmt(.{ .assign_literal = .{
                    .target = target,
                    .value = .{ .str_literal = try self.result.store.insertStringView(bytes, 0, @intCast(bytes.len)) },
                    .next = next,
                } }, where.source());
            };
        };
        const source_slot = try self.comptimeValueSlot(root, ty, declared_ty, layout_idx);
        const id = if (destination_layout == layout_idx) source_slot else try self.comptimeRepresentationSlot(source_slot, ty, declared_ty, destination_layout, .recursive_box);
        return try self.result.store.addCFStmt(.{ .assign_literal = .{
            .target = target,
            .value = try self.staticDataRead(id),
            .next = next,
        } }, where.source());
    }

    fn noteWorkerExpr(self: *Lowerer, data: Lifted.ExprData) void {
        // A lifted join point is entered again by the jumps in its body, so
        // it lowers to the same back-edge shape as a loop.
        if (data == .loop_ or data == .join_point) self.result.store.shapes.loop = true;
        if (!self.worker_callback or self.parallel_metrics == null) return;
        if (data == .call_value) self.worker_features.indirect_call = true;
        if (data == .match_) self.worker_features.match_ = true;
        if (data == .str_lit or data == .bytes_lit or data == .crash or data == .checked_error) self.worker_features.literal = true;
        if (data == .loop_ or data == .join_point) self.worker_features.loop = true;
    }

    // Expression lowering //
    //
    // An expression lowers backwards: each subexpression is lowered into its
    // local with the statement that follows it as its continuation, and the
    // subexpression's entry statement becomes the continuation of whatever
    // precedes it. Every construct that lowers a subexpression suspends as a
    // `LowerFrame` on one heap-backed stack and resumes with the
    // subexpression's entry statement, so expression nesting depth never
    // becomes native call depth. Frames make the same lowering calls in the
    // same order a direct recursive lowering would, and restore the lowerer
    // state they change when they finish or unwind.

    /// A subexpression lowered into `target` before `next`, at `ty` when the
    /// consumer fixes its type and at the expression's own type otherwise.
    const ExprRequest = struct {
        parent: LowerSite,
        target: LIR.LocalId,
        expr: Lifted.ExprId,
        ty: ?Type.TypeId,
        next: LIR.CFStmtId,
    };

    /// One position of a chain. Positions lower in order, each before the
    /// entry statement of the one lowered ahead of it.
    const ChainItem = union(enum) {
        expr: struct {
            target: LIR.LocalId,
            expr: Lifted.ExprId,
            ty: ?Type.TypeId,
            /// Lowered inside a return-forwarding scope for `target`.
            forwarding: bool = false,
            /// The current return target while this position lowers.
            return_target: ?(?LIR.LocalId) = null,
        },
        stmt: Lifted.StmtId,
    };

    const ChainTask = struct {
        where: LowerSite,
        /// Owned.
        items: []ChainItem,
        current: LIR.CFStmtId,
        forwarding: ?ReturnForwardingScope = null,
        restore_return_target: ?(?LIR.LocalId) = null,
    };

    /// A subexpression lowered while the lowerer's current return target is
    /// changed; the saved target is restored when it finishes.
    const ScopedTask = struct {
        saved_return_target: ?LIR.LocalId,
        restored: bool = false,
        child: ExprRequest,
    };

    const StructExprsTask = struct {
        where: LowerSite,
        target: LIR.LocalId,
        /// Owned.
        items: []Lifted.ExprId,
        /// Owned.
        tys: []Type.TypeId,
        next: LIR.CFStmtId,
        /// Owned. Given up front for a struct nothing needs whole: its items
        /// are lowered into these locals and no struct is built.
        field_locals: []LIR.LocalId = &.{},
        current: LIR.CFStmtId = undefined,
        saved_return_target: ?LIR.LocalId = null,
        demanded_child: ?usize = null,
        restore_return_target: ?(?LIR.LocalId) = null,
    };

    const RecordUpdateTask = struct {
        where: LowerSite,
        target: LIR.LocalId,
        ty: Type.TypeId,
        update: Lifted.RecordUpdate,
        next: LIR.CFStmtId,
        type_fields: []const Type.Field = &.{},
        updates_by_field: FieldUpdateColumn = .{},
        field_locals: []LIR.LocalId = &.{},
        base_ty: Type.TypeId = undefined,
        base_local: LIR.LocalId = undefined,
        target_is_zst: bool = false,
        current: LIR.CFStmtId = undefined,
    };

    const TagPayloadTask = struct {
        where: LowerSite,
        target: LIR.LocalId,
        ty: Type.TypeId,
        variant_index: layout.VariantIndex,
        payloads: Lifted.Span(Lifted.ExprId),
        next: LIR.CFStmtId,
        restore_return_target: ?(?LIR.LocalId) = null,
    };

    const RecordBindingTask = struct {
        where: LowerSite,
        id: usize,
        next: LIR.CFStmtId,
        plan: RecordPlan = undefined,
        shape: RecordShape = undefined,
        current: LIR.CFStmtId = undefined,
        saved_return_target: ?LIR.LocalId = null,
        restore: bool = false,
        forwarding: ?ReturnForwardingScope = null,
    };

    const LetTask = struct {
        where: LowerSite,
        target: LIR.LocalId,
        result_ty: Type.TypeId,
        bind: Lifted.PatId,
        value: Lifted.ExprId,
        rest: Lifted.ExprId,
        comptime_site: ?Lifted.ComptimeSiteId,
        next: LIR.CFStmtId,
        planned: ?RecordBindingRestore = null,
    };

    const DirectBindTask = struct {
        where: LowerSite,
        pat: Lifted.PatId,
        local: Lifted.LocalId,
        value: Lifted.ExprId,
        next: LIR.CFStmtId,
        forwarding: ?ReturnForwardingScope = null,
    };

    const RecursiveLetTask = struct {
        where: LowerSite,
        pat: Lifted.PatId,
        value: Lifted.ExprId,
        next: LIR.CFStmtId,
        /// Reserved when the task starts.
        slot: RecursiveLetSlot = undefined,
    };

    const DirectCallTask = struct {
        where: LowerSite,
        target: LIR.LocalId,
        result_ty: Type.TypeId,
        callee: Lifted.FnId,
        /// The instance of the callee's group the call names.
        callee_env: Env,
        /// Borrowed from the lifted program.
        args: []const Lifted.ExprId,
        /// Borrowed from the lifted program.
        capture_operands: []const Lifted.CaptureOperand,
        is_cold: bool,
        /// See `Mono.CallProc.demand_shaped`.
        demand_shaped: bool = false,
        next: LIR.CFStmtId,
        target_fn: Type.FnId = undefined,
        captures: CaptureSpanId = undefined,
        capture_ty: Type.TypeId = undefined,
        capture_local: LIR.LocalId = undefined,
    };

    const KnownCallTask = struct {
        where: LowerSite,
        target: LIR.LocalId,
        result_ty: Type.TypeId,
        callee: Type.FnId,
        /// Borrowed from the lifted program.
        args: []const Lifted.ExprId,
        capture_arg: ?LIR.LocalId,
        is_cold: bool,
        /// The callee is a demand-shaped specialization, whose parameters
        /// accept the arguments at the call's own types (design.md
        /// "Specialization By Demand").
        demand_shaped: bool = false,
        next: LIR.CFStmtId,
        /// Owned. The capture values of a call the inline plan selected, in
        /// the callee's capture order. They are evaluated before the
        /// arguments, as a capture record would be, and bound to the
        /// callee's capture locals instead of being packed into one.
        capture_values: []Lifted.ExprId = &.{},
        /// The capture record `capture_arg` holds, when the call builds it
        /// itself, next to the call statement. Every operand of such a
        /// record is a plain local read (`operandIsPlainLocalRead`), so
        /// building it after the arguments reads the same values, and the
        /// record is not live across an argument's branching.
        capture_record: ?struct {
            captures: CaptureSpanId,
            /// Borrowed from the lifted program.
            operands: []const Lifted.CaptureOperand,
            ty: Type.TypeId,
        } = null,
        /// Borrowed from the calling value call, which outlives this task.
        /// Empty, or one entry per argument: the local a multi-variant value
        /// call evaluated that argument into ahead of its variant dispatch,
        /// at this callee's parameter type, or null for an argument this
        /// call lowers itself (`operandIsLocalOrLiteral`).
        prelowered: []const ?LIR.LocalId = &.{},
        /// The capture value types, then the argument types.
        arg_tys: []Type.TypeId = &.{},
        lowered: ?LoweredExprLocals = null,
        /// Where the argument positions this call does not lower start in the
        /// lane's `inline_substitutions`: those `prelowered` supplies, and
        /// those an inlined call bound directly to the caller locals they
        /// read.
        substituted_start: ?usize = null,
    };

    const InlineCallTask = struct {
        where: LowerSite,
        target: LIR.LocalId,
        callee: Type.FnId,
        /// Borrowed from the calling known call's lowered arguments, which
        /// outlive this task.
        arg_locals: []const LIR.LocalId,
        /// Borrowed like `arg_locals`. One local per callee capture, in
        /// capture order.
        capture_locals: []const LIR.LocalId,
        body_expr: Lifted.ExprId,
        next: LIR.CFStmtId,
        /// Each emitted copy has its own bindings, including locals
        /// bound by the body itself, not only parameters and captures.
        saved: ?*InlineBindings = null,
        /// The caller's instance, put back once the callee's body is
        /// lowered.
        saved_env: Env = .global,
        /// The join a body holding a `return` delivers the result through.
        done: ?ValueJoin = null,
        consumer_pushed: bool = false,
        /// The return destination this call's body replaced.
        saved_inline_return: ?InlineReturn = null,
    };

    const InlineBindings = struct {
        locals: collections.DenseMap(Lifted.LocalId, LIR.LocalId),
        typed: TypedLocalMap,

        fn swap(self: *InlineBindings, lowerer: *Lowerer) void {
            std.mem.swap(@TypeOf(self.locals), &self.locals, &lowerer.local_map);
            std.mem.swap(TypedLocalMap, &self.typed, &lowerer.typed_local_map);
        }
    };

    const CallableCallTask = struct {
        where: LowerSite,
        target: LIR.LocalId,
        result_ty: Type.TypeId,
        callee_expr: Lifted.ExprId,
        callee_ty: Type.TypeId,
        /// Owned.
        variants: []Type.FnVariant,
        /// Borrowed from the lifted program.
        args: []const Lifted.ExprId,
        next: LIR.CFStmtId,
        callee: LIR.LocalId = undefined,
        done: ValueJoin = undefined,
        /// Each variant's call, indexed by variant. Owned.
        bodies: []LIR.CFStmtId = &.{},
        /// With several variants, the parameter types every variant's target
        /// shares, one per argument. Owned.
        arg_tys: []Type.TypeId = &.{},
        /// With several variants, one entry per argument: the temp the
        /// argument is evaluated into once, ahead of the variant dispatch,
        /// or null for an argument each variant's call lowers itself
        /// (`operandIsLocalOrLiteral`). Owned.
        prelowered: []?LIR.LocalId = &.{},
    };

    const CallableVariantTask = struct {
        where: LowerSite,
        callee: LIR.LocalId,
        variant_index: layout.VariantIndex,
        payload: LIR.LocalId,
        /// The variant target's call, until it is started.
        call: ?KnownCallTask,
    };

    const MatchTask = struct {
        where: LowerSite,
        target: LIR.LocalId,
        result_ty: Type.TypeId,
        scrutinee: Lifted.ExprId,
        next: LIR.CFStmtId,
        /// Some branch falls through to the value join, so the join exists.
        joined: bool = false,
        scrutinee_ty: Type.TypeId = undefined,
        scrutinee_local: LIR.LocalId = undefined,
        /// Owned. The locals of the scrutinee's items, when the match reads
        /// nothing else of a struct its scrutinee would build.
        scrutinee_fields: []LIR.LocalId = &.{},
        done: ValueJoin = undefined,
        /// The match declares `done` and has it on the consumer stack.
        consumer_pushed: bool = false,
        /// Owns the decision tree and its emitter.
        arena: ?*base.SingleThreadArena = null,
        emitter: *match_tree.Compiler(MatchTreeCtx).Emitter = undefined,
    };

    const IfTask = struct {
        where: LowerSite,
        target: LIR.LocalId,
        result_ty: Type.TypeId,
        branches: Lifted.Span(Lifted.IfBranch),
        final_else: Lifted.ExprId,
        next: LIR.CFStmtId,
        /// Some branch falls through to the value join, so the join exists.
        joined: bool = false,
        done: ValueJoin = undefined,
        /// The `if` declares `done` and has it on the consumer stack.
        consumer_pushed: bool = false,
        current: LIR.CFStmtId = undefined,
        body: LIR.CFStmtId = undefined,
    };

    const PayloadSwitchTask = struct {
        where: LowerSite,
        target: LIR.LocalId,
        payload_switch: Lifted.InitializedPayloadSwitch,
        next: LIR.CFStmtId,
        done: ValueJoin = undefined,
        branch_done: LIR.CFStmtId = undefined,
        initialized_body: LIR.CFStmtId = undefined,
    };

    const TrySequenceTask = struct {
        where: LowerSite,
        target: LIR.LocalId,
        out_try_ty: Type.TypeId,
        sequence: Mono.TrySequence,
        next: LIR.CFStmtId,
        input_try_local: LIR.LocalId = undefined,
        ok_variant: layout.VariantIndex = undefined,
        err_variant: layout.VariantIndex = undefined,
        out_err_variant: layout.VariantIndex = undefined,
    };

    const TryRecordSequenceTask = struct {
        where: LowerSite,
        target: LIR.LocalId,
        out_try_ty: Type.TypeId,
        sequence: Mono.TryRecordSequence,
        next: LIR.CFStmtId,
        input_try_local: LIR.LocalId = undefined,
        ok_variant: layout.VariantIndex = undefined,
        err_variant: layout.VariantIndex = undefined,
        out_err_variant: layout.VariantIndex = undefined,
        ok_payload_ty: Type.TypeId = undefined,
    };

    const BlockTask = struct {
        where: LowerSite,
        target: LIR.LocalId,
        result_ty: Type.TypeId,
        stmts: Lifted.Span(Lifted.StmtId),
        final_expr: Lifted.ExprId,
        next: LIR.CFStmtId,
        planned: std.ArrayList(RecordBindingRestore) = .empty,
        current: LIR.CFStmtId = undefined,
    };

    const LoopTask = struct {
        where: LowerSite,
        target: LIR.LocalId,
        result_ty: Type.TypeId,
        params: Lifted.Span(Lifted.TypedLocal),
        initial_values: Lifted.Span(Lifted.ExprId),
        body: Lifted.ExprId,
        next: LIR.CFStmtId,
        saved_return_target: ?LIR.LocalId = null,
        /// The loop's lowerer state is installed and must be removed.
        entered: bool = false,
        active_param_count: usize = 0,
        loop_pushed: bool = false,
        param_tys: []Type.TypeId = &.{},
        param_span: LIR.LocalSpan = undefined,
        maybe_uninitialized_span: LIR.LocalSpan = undefined,
        maybe_uninitialized_conditions_span: LIR.LocalSpan = undefined,
        maybe_uninitialized_condition_masks_span: @FieldType(LIR.JoinExtra, "maybe_uninitialized_condition_masks") = undefined,
        join_id: LIR.JoinPointId = undefined,
        body_stmt: LIR.CFStmtId = undefined,
    };

    const JoinPointTask = struct {
        where: LowerSite,
        target: LIR.LocalId,
        result_ty: Type.TypeId,
        join_point: Lifted.JoinPointExpr,
        next: LIR.CFStmtId,
        saved_return_target: ?LIR.LocalId = null,
        entered: bool = false,
        join_pushed: bool = false,
        param_tys: []Type.TypeId = &.{},
        param_span: LIR.LocalSpan = undefined,
        retained_span: LIR.LocalSpan = undefined,
        maybe_uninitialized_span: LIR.LocalSpan = undefined,
        maybe_uninitialized_conditions_span: LIR.LocalSpan = undefined,
        maybe_uninitialized_condition_masks_span: @FieldType(LIR.JoinExtra, "maybe_uninitialized_condition_masks") = undefined,
        lir_join_id: LIR.JoinPointId = undefined,
        body_stmt: LIR.CFStmtId = undefined,
        /// Where the body and remainder deliver the result, when either does.
        consumer: ?ValueJoin = null,
        consumer_pushed: bool = false,
    };

    const LowerTask = union(enum) {
        expr: ExprRequest,
        stmt: struct { parent: LowerSite, stmt: Lifted.StmtId, next: LIR.CFStmtId },
        chain: ChainTask,
        scoped: ScopedTask,
        struct_exprs: StructExprsTask,
        record_update: RecordUpdateTask,
        tag_payload: TagPayloadTask,
        record_binding: RecordBindingTask,
        let_: LetTask,
        direct_bind: DirectBindTask,
        recursive_let: RecursiveLetTask,
        direct_call: DirectCallTask,
        known_call: KnownCallTask,
        inline_call: InlineCallTask,
        callable_call: CallableCallTask,
        callable_variant: CallableVariantTask,
        match_: MatchTask,
        if_: IfTask,
        payload_switch: PayloadSwitchTask,
        try_sequence: TrySequenceTask,
        try_record_sequence: TryRecordSequenceTask,
        block: BlockTask,
        loop_: LoopTask,
        join_point: JoinPointTask,
    };

    const LowerFrame = struct {
        cursor: u8 = 0,
        index: usize = 0,
        task: LowerTask,
    };

    const LowerStep = union(enum) {
        /// Suspend this frame until `task` returns its entry statement.
        call: LowerTask,
        /// Replace this frame by `task`, whose result is this frame's result.
        tail: LowerTask,
        ret: LIR.CFStmtId,
    };

    fn exprTask(parent: LowerSite, target: LIR.LocalId, expr: Lifted.ExprId, ty: ?Type.TypeId, next: LIR.CFStmtId) LowerTask {
        return .{ .expr = .{ .parent = parent, .target = target, .expr = expr, .ty = ty, .next = next } };
    }

    /// Where a branch computes its value, and the statement that follows
    /// that computation.
    const BranchWrite = struct { target: LIR.LocalId, next: LIR.CFStmtId };

    /// Where one branch of a value join whose parameter is `target` computes
    /// its value, and the statement that follows that computation; `jump` is
    /// the branch's jump to the join. A struct result holding refcounted
    /// fields is computed into a branch-local and written to the parameter by
    /// an explicit `initialize_join_param`, the definition form that lets ARC
    /// take the fields of the dying joined record instead of retaining each
    /// one and releasing the record whole. Any other result is computed
    /// straight into the parameter; one that is an existing value is written
    /// the same explicit way (`assignExisting`).
    fn valueJoinBranchWrite(
        self: *Lowerer,
        where: LowerSite,
        target: LIR.LocalId,
        result_ty: Type.TypeId,
        jump: LIR.CFStmtId,
    ) Common.LowerError!BranchWrite {
        const target_layout = self.result.layouts.getLayout(self.result.store.getLocal(target).layout_idx);
        if (target_layout.tag != .struct_ or !self.result.layouts.layoutContainsRefcounted(target_layout)) {
            return .{ .target = target, .next = jump };
        }
        const branch_value = try self.addTemp(result_ty);
        self.noteErasedOwnerDefinition(target, null);
        const initialize = try self.result.store.addCFStmt(.{ .set_local = .{
            .target = target,
            .value = branch_value,
            .mode = .initialize_join_param,
            .next = jump,
        } }, where.glue());
        return .{ .target = branch_value, .next = initialize };
    }

    /// Lowers one branch of an `if`/`match` whose result goes to `target`.
    /// A branch that falls through jumps to the value join `done`, which
    /// exists exactly when `joined`. A branch that transfers control away
    /// never reaches a continuation, so it is lowered straight into `target`
    /// with the consumer `next` as its unreachable continuation: it gets no
    /// edge into the join and no branch-local write.
    fn valueBranchTask(
        self: *Lowerer,
        where: LowerSite,
        target: LIR.LocalId,
        body: Lifted.ExprId,
        result_ty: Type.TypeId,
        joined: bool,
        done: ValueJoin,
        next: LIR.CFStmtId,
    ) Common.LowerError!LowerTask {
        if (try self.exprDiverges(body)) return exprTask(where, target, body, result_ty, next);
        if (!joined) Common.invariant("a value join branch fell through to a join its lowering did not declare");
        return try self.valueDeliveryTask(where, target, body, result_ty, done);
    }

    /// Lowers `body` into `target` and delivers it through `done`: a jump to
    /// its join, or a return of `target` when the continuation returns it.
    fn valueDeliveryTask(
        self: *Lowerer,
        where: LowerSite,
        target: LIR.LocalId,
        body: Lifted.ExprId,
        result_ty: Type.TypeId,
        done: ValueJoin,
    ) Common.LowerError!LowerTask {
        const branch = try self.valueDeliveryWrite(where, target, result_ty, done);
        return exprTask(where, branch.target, body, result_ty, branch.next);
    }

    /// Where a branch delivering through `done` computes its value, and the
    /// statement that follows that computation: the branch's write of the
    /// join parameter `target` (see `valueJoinBranchWrite`), or a return of
    /// `target` when the continuation returns it.
    fn valueDeliveryWrite(
        self: *Lowerer,
        where: LowerSite,
        target: LIR.LocalId,
        result_ty: Type.TypeId,
        done: ValueJoin,
    ) Common.LowerError!BranchWrite {
        return switch (done) {
            .own, .enclosing => |id| try self.valueJoinBranchWrite(where, target, result_ty, try self.joinJump(where, id)),
            .returns => .{ .target = target, .next = try self.returnOf(where, target) },
        };
    }

    /// The statement a branch of a form delivering through `done` ends with
    /// after writing `target`.
    fn valueArrival(self: *Lowerer, where: LowerSite, done: ValueJoin, target: LIR.LocalId) Common.LowerError!LIR.CFStmtId {
        return switch (done) {
            .own, .enclosing => |id| try self.joinJump(where, id),
            .returns => try self.returnOf(where, target),
        };
    }

    fn returnOf(self: *Lowerer, where: LowerSite, target: LIR.LocalId) Common.LowerError!LIR.CFStmtId {
        return try self.result.store.addCFStmt(.{ .ret = .{ .value = target } }, where.glue());
    }

    /// Where a value form delivers `target` when its continuation is `next`.
    /// A continuation that returns `target` makes each branch return it, so
    /// no branch's value is copied through a join before it is returned. A
    /// continuation that jumps to the consumer of a value-position join for
    /// the same target already is that form's join, so the form's branches
    /// arrive at the consumer themselves. Any other form declares its own
    /// join.
    fn valueJoinFor(self: *Lowerer, next: LIR.CFStmtId, target: LIR.LocalId) ValueJoin {
        const stmt = self.result.store.getCFStmtImmediate(next);
        if (stmt.* == .ret and stmt.ret.value == target) return .returns;
        if (self.enclosingValueJoin(next, target)) |id| return .{ .enclosing = id };
        return .{ .own = self.freshJoinPointId() };
    }

    /// The value join `next` jumps to, when its parameter is `target`.
    fn enclosingValueJoin(self: *const Lowerer, next: LIR.CFStmtId, target: LIR.LocalId) ?LIR.JoinPointId {
        const stmt = self.result.store.getCFStmtImmediate(next);
        if (stmt.* != .jump) return null;
        // Each consumer's join is minted after every consumer below it was
        // pushed, so the stack ascends by join id.
        const wanted = @backingInt(stmt.jump.target);
        const consumers = self.value_consumers.items;
        var low: usize = 0;
        var high: usize = consumers.len;
        while (low < high) {
            const mid = low + (high - low) / 2;
            const found = @backingInt(consumers[mid].join_id);
            if (found == wanted) return if (consumers[mid].target == target) consumers[mid].join_id else null;
            if (found < wanted) low = mid + 1 else high = mid;
        }
        return null;
    }

    /// Wrap `remainder` in the value join a form delivers through, when the
    /// form declares its own.
    fn declareValueJoin(
        self: *Lowerer,
        where: LowerSite,
        done: ValueJoin,
        target: LIR.LocalId,
        next: LIR.CFStmtId,
        remainder: LIR.CFStmtId,
    ) Common.LowerError!LIR.CFStmtId {
        const id = switch (done) {
            .own => |id| id,
            .enclosing, .returns => return remainder,
        };
        return try self.result.store.addCFStmt(.{ .join = .{
            .id = id,
            .params = try self.result.store.addLocalSpan(&[_]LIR.LocalId{target}),
            .body = next,
            .remainder = remainder,
        } }, where.glue());
    }

    /// Make the join a value form declares the consumer its branches see, so a
    /// form that ends a branch arrives at it too. Returns whether the join was
    /// pushed; a join an enclosing form declared is already on the stack, and
    /// a form whose branches return has no join.
    fn enterValueJoin(self: *Lowerer, done: ValueJoin, target: LIR.LocalId) Common.LowerError!bool {
        const id = switch (done) {
            .own => |id| id,
            .enclosing, .returns => return false,
        };
        try self.pushValueConsumer(.{ .join_id = id, .target = target });
        return true;
    }

    fn pushValueConsumer(self: *Lowerer, consumer: ValueConsumer) Common.LowerError!void {
        if (self.value_consumers.getLastOrNull()) |top| {
            if (@backingInt(top.join_id) >= @backingInt(consumer.join_id)) {
                Common.invariant("a value consumer's join was minted before the consumer below it");
            }
        }
        try self.value_consumers.append(self.allocator, consumer);
    }

    /// Remove a value form's join from the consumer stack. Idempotent.
    fn leaveValueJoin(self: *Lowerer, pushed: *bool) void {
        if (pushed.*) _ = self.value_consumers.pop();
        pushed.* = false;
    }

    /// True when `root` never hands a value to its consumer: every path
    /// through it ends in a control transfer (a jump to a join point, a loop
    /// `break` or `continue`, an early return, a crash) or in a block whose
    /// statement chain Monotype's termination relation stopped. Only
    /// Monotype's explicit control forms decide this; every other form
    /// produces a value. The walk follows the control skeleton (block tails,
    /// `let` rests, branch bodies, join point bodies and remainders) and
    /// nothing else, on an explicit stack.
    fn exprDiverges(self: *Lowerer, root: Lifted.ExprId) Common.LowerError!bool {
        const allocator = self.allocator;
        var pending: std.ArrayList(Lifted.ExprId) = .empty;
        defer pending.deinit(allocator);
        try pending.append(allocator, root);
        while (pending.pop()) |expr_id| {
            switch (self.solved.lifted.getExpr(expr_id).data) {
                .jump,
                .return_,
                .break_,
                .continue_,
                .crash,
                .checked_error,
                .expect_err,
                .literal_rejected,
                .comptime_exhaustiveness_failed,
                .@"unreachable",
                => {},
                .block => |block| try pending.append(allocator, block.final_expr),
                .let_ => |let_| try pending.append(allocator, let_.rest),
                .if_ => |if_| {
                    try pending.append(allocator, if_.final_else);
                    const branches = self.solved.lifted.ifBranchSpan(if_.branches);
                    for (0..GuardedList.borrowLen(branches)) |index| {
                        try pending.append(allocator, GuardedList.at(branches, index).body);
                    }
                },
                .match_ => |match_| {
                    const branches = self.solved.lifted.branchSpan(match_.branches);
                    for (0..GuardedList.borrowLen(branches)) |index| {
                        try pending.append(allocator, GuardedList.at(branches, index).body);
                    }
                },
                .join_point => |join_point| {
                    try pending.append(allocator, join_point.body);
                    try pending.append(allocator, join_point.remainder);
                },
                .if_initialized_payload => |payload_switch| {
                    try pending.append(allocator, payload_switch.initialized);
                    try pending.append(allocator, payload_switch.uninitialized);
                },
                // An inline `Err` construction is the sequence's value on
                // the error path; only a shared error continuation jumps.
                .try_sequence => |sequence| {
                    if (sequence.err_target == null) return false;
                    try pending.append(allocator, sequence.ok_body);
                },
                .try_record_sequence => |sequence| {
                    if (sequence.err_target == null) return false;
                    try pending.append(allocator, sequence.ok_body);
                },
                .local,
                .unit,
                .int_lit,
                .frac_f32_lit,
                .frac_f64_lit,
                .dec_lit,
                .str_lit,
                .bytes_lit,
                .static_data_candidate,
                .comptime_value,
                .typed_boundary,
                .row_widen,
                .list,
                .tuple,
                .record,
                .record_update,
                .tag,
                .nominal,
                .lambda,
                .def_ref,
                .fn_def,
                .fn_ref,
                .call_value,
                .call_proc,
                .low_level,
                .field_access,
                .tuple_access,
                .structural_eq,
                .structural_hash,
                .uninitialized,
                .uninitialized_payload,
                .loop_,
                .dbg,
                .expect,
                => return false,
            }
        }
        return true;
    }

    fn lowerExprIntoAtType(
        self: *Lowerer,
        parent: LowerSite,
        target: LIR.LocalId,
        expr_id: Lifted.ExprId,
        ty: Type.TypeId,
        next: LIR.CFStmtId,
    ) Common.LowerError!LIR.CFStmtId {
        return try self.runLowerTasks(exprTask(parent, target, expr_id, ty, next));
    }

    /// Run a lowering to completion on an explicit frame stack.
    fn runLowerTasks(self: *Lowerer, root: LowerTask) Common.LowerError!LIR.CFStmtId {
        var frames: std.ArrayList(LowerFrame) = .empty;
        defer frames.deinit(self.allocator);
        errdefer {
            while (frames.pop()) |frame| {
                var owned = frame;
                self.releaseLowerFrame(&owned);
            }
        }
        try frames.append(self.allocator, .{ .task = root });
        var input: ?LIR.CFStmtId = null;
        while (true) {
            const frame = &frames.items[frames.items.len - 1];
            switch (try self.stepLowerFrame(frame, input)) {
                .call => |task| {
                    try frames.append(self.allocator, .{ .task = task });
                    input = null;
                },
                .tail => |task| {
                    self.releaseLowerFrame(frame);
                    frame.* = .{ .task = task };
                    input = null;
                },
                .ret => |stmt| {
                    var finished = frames.pop().?;
                    self.releaseLowerFrame(&finished);
                    if (frames.items.len == 0) return stmt;
                    input = stmt;
                },
            }
        }
    }

    /// Release what a frame still owns and restore the lowerer state it
    /// still has installed. Idempotent, so a frame that already restored its
    /// state on its normal path is unaffected.
    fn releaseLowerFrame(self: *Lowerer, frame: *LowerFrame) void {
        switch (frame.task) {
            .chain => |*task| {
                if (task.forwarding) |scope| self.leaveReturnForwarding(scope);
                task.forwarding = null;
                if (task.restore_return_target) |saved| self.current_return_target = saved;
                task.restore_return_target = null;
                self.allocator.free(task.items);
                task.items = &.{};
            },
            .scoped => |*task| {
                if (!task.restored) self.current_return_target = task.saved_return_target;
                task.restored = true;
            },
            .struct_exprs => |*task| {
                if (task.restore_return_target) |saved| self.current_return_target = saved;
                task.restore_return_target = null;
                self.allocator.free(task.items);
                task.items = &.{};
                self.allocator.free(task.tys);
                task.tys = &.{};
                self.allocator.free(task.field_locals);
                task.field_locals = &.{};
            },
            .record_update => |*task| {
                self.allocator.free(task.type_fields);
                task.type_fields = &.{};
                task.updates_by_field.deinit(self.allocator);
                self.allocator.free(task.field_locals);
                task.field_locals = &.{};
            },
            .tag_payload => |*task| {
                if (task.restore_return_target) |saved| self.current_return_target = saved;
                task.restore_return_target = null;
            },
            .record_binding => |*task| {
                if (task.forwarding) |scope| self.leaveReturnForwarding(scope);
                task.forwarding = null;
                if (task.restore) self.current_return_target = task.saved_return_target;
                task.restore = false;
            },
            .let_ => |*task| {
                if (task.planned) |binding| self.restoreRecordBinding(binding);
                task.planned = null;
            },
            .direct_bind => |*task| {
                if (task.forwarding) |scope| self.leaveReturnForwarding(scope);
                task.forwarding = null;
            },
            .known_call => |*task| {
                self.allocator.free(task.capture_values);
                task.capture_values = &.{};
                self.allocator.free(task.arg_tys);
                task.arg_tys = &.{};
                if (task.lowered) |lowered| lowered.deinit(self.allocator);
                task.lowered = null;
                if (task.substituted_start) |start| self.lane_scratch.inline_substitutions.shrinkRetainingCapacity(start);
                task.substituted_start = null;
            },
            .inline_call => |*task| self.restoreInlineCallArgs(task),
            .callable_call => |*task| {
                self.allocator.free(task.variants);
                task.variants = &.{};
                self.allocator.free(task.bodies);
                task.bodies = &.{};
                self.allocator.free(task.arg_tys);
                task.arg_tys = &.{};
                self.allocator.free(task.prelowered);
                task.prelowered = &.{};
            },
            .match_ => |*task| {
                if (task.arena) |arena| self.lane_scratch.releaseArena(arena);
                task.arena = null;
                self.leaveValueJoin(&task.consumer_pushed);
                self.allocator.free(task.scrutinee_fields);
                task.scrutinee_fields = &.{};
            },
            .if_ => |*task| self.leaveValueJoin(&task.consumer_pushed),
            .block => |*task| {
                var index = task.planned.items.len;
                while (index != 0) {
                    index -= 1;
                    self.restoreRecordBinding(task.planned.items[index]);
                }
                task.planned.deinit(self.allocator);
                task.planned = .empty;
            },
            .loop_ => |*task| self.leaveLoop(task),
            .join_point => |*task| self.leaveJoinPoint(task),
            .callable_variant => |*task| task.call = null,
            .recursive_let,
            .expr,
            .stmt,
            .payload_switch,
            .try_sequence,
            .try_record_sequence,
            .direct_call,
            => {},
        }
    }

    fn stepLowerFrame(self: *Lowerer, frame: *LowerFrame, input: ?LIR.CFStmtId) Common.LowerError!LowerStep {
        return switch (frame.task) {
            .expr => |request| self.stepExpr(request),
            .stmt => |task| self.stepStmt(task.parent, task.stmt, task.next),
            .chain => |*task| self.stepChain(frame, task, input),
            .scoped => |*task| {
                if (frame.cursor == 0) {
                    frame.cursor = 1;
                    return .{ .call = .{ .expr = task.child } };
                }
                self.current_return_target = task.saved_return_target;
                task.restored = true;
                return .{ .ret = input.? };
            },
            .struct_exprs => |*task| self.stepStructExprs(frame, task, input),
            .record_update => |*task| self.stepRecordUpdate(frame, task, input),
            .tag_payload => |*task| self.stepTagPayload(frame, task, input),
            .record_binding => |*task| self.stepRecordBinding(frame, task, input),
            .let_ => |*task| self.stepLet(frame, task, input),
            .direct_bind => |*task| self.stepDirectBind(frame, task, input),
            .recursive_let => |*task| {
                if (frame.cursor == 0) {
                    frame.cursor = 1;
                    return self.recursiveLetStart(task);
                }
                return .{ .ret = try self.allocateRecursiveLetSlot(task.where, task.slot, input.?) };
            },
            .direct_call => |*task| self.stepDirectCall(frame, task, input),
            .known_call => |*task| self.stepKnownCall(frame, task, input),
            .inline_call => |*task| self.stepInlineCall(frame, task, input),
            .callable_call => |*task| self.stepCallableCall(frame, task, input),
            .callable_variant => |*task| {
                if (frame.cursor == 0) {
                    const call = task.call.?;
                    task.call = null;
                    frame.cursor = 1;
                    return .{ .call = .{ .known_call = call } };
                }
                const call = input.?;
                if (self.isZstLocal(task.payload)) return .{ .ret = try self.assignZst(task.where, task.payload, call) };
                return .{ .ret = try self.addAssignRef(task.where.source(), task.payload, LIR.RefOp.tagPayloadStruct(task.callee, task.variant_index, task.variant_index), call) };
            },
            .match_ => |*task| self.stepMatch(frame, task, input),
            .if_ => |*task| self.stepIf(frame, task, input),
            .payload_switch => |*task| self.stepPayloadSwitch(frame, task, input),
            .try_sequence => |*task| self.stepTrySequence(task, input),
            .try_record_sequence => |*task| self.stepTryRecordSequence(task, input),
            .block => |*task| self.stepBlock(frame, task, input),
            .loop_ => |*task| self.stepLoop(frame, task, input),
            .join_point => |*task| self.stepJoinPoint(frame, task, input),
        };
    }

    fn stepChain(self: *Lowerer, frame: *LowerFrame, task: *ChainTask, input: ?LIR.CFStmtId) Common.LowerError!LowerStep {
        if (frame.cursor == 1) {
            task.current = input.?;
            if (task.forwarding) |scope| self.leaveReturnForwarding(scope);
            task.forwarding = null;
        }
        frame.cursor = 1;
        if (frame.index < task.items.len) {
            const item = task.items[frame.index];
            frame.index += 1;
            switch (item) {
                .expr => |position| {
                    if (position.return_target) |return_target| {
                        if (task.restore_return_target == null) task.restore_return_target = self.current_return_target;
                        self.current_return_target = return_target;
                    }
                    if (position.forwarding) task.forwarding = self.enterReturnForwarding(position.target);
                    return .{ .call = exprTask(task.where, position.target, position.expr, position.ty, task.current) };
                },
                .stmt => |stmt_id| return .{ .call = .{ .stmt = .{ .parent = task.where, .stmt = stmt_id, .next = task.current } } },
            }
        }
        if (task.restore_return_target) |saved| self.current_return_target = saved;
        task.restore_return_target = null;
        return .{ .ret = task.current };
    }

    /// A chain lowering each operand of `lowered` into its temp, plain local
    /// reads nearest their consumer. See `operandIsPlainLocalRead`.
    fn operandChain(
        self: *Lowerer,
        where: LowerSite,
        lowered: LoweredExprLocals,
        tys: ?[]const Type.TypeId,
        tail_item: ?ChainItem,
        next: LIR.CFStmtId,
    ) Common.LowerError!LowerTask {
        return try self.operandChainSkipping(where, lowered, tys, null, tail_item, next);
    }

    /// `operandChain`, skipping the positions an inlined call already bound
    /// to the caller locals they read.
    fn operandChainSkipping(
        self: *Lowerer,
        where: LowerSite,
        lowered: LoweredExprLocals,
        tys: ?[]const Type.TypeId,
        substituted: ?[]const bool,
        tail_item: ?ChainItem,
        next: LIR.CFStmtId,
    ) Common.LowerError!LowerTask {
        if (tys) |types| {
            if (lowered.ids.len != types.len) Common.invariant("typed expression prepend arity differed from local arity");
        }
        if (substituted) |mask| if (mask.len != lowered.ids.len) Common.invariant("inline argument substitution arity differed from local arity");
        var items: std.ArrayList(ChainItem) = .empty;
        errdefer items.deinit(self.allocator);
        for ([_]bool{ true, false }) |plain_reads| {
            var i = lowered.ids.len;
            while (i > 0) {
                i -= 1;
                if (self.operandIsPlainLocalRead(lowered.exprs[i]) != plain_reads) continue;
                if (substituted) |mask| if (mask[i]) continue;
                try items.append(self.allocator, .{ .expr = .{
                    .target = lowered.ids[i],
                    .expr = lowered.exprs[i],
                    .ty = if (tys) |types| types[i] else null,
                } });
            }
        }
        if (tail_item) |item| try items.append(self.allocator, item);
        return .{ .chain = .{ .where = where, .items = try items.toOwnedSlice(self.allocator), .current = next } };
    }

    /// The caller local an inlined parameter can bind directly: a plain read
    /// of a lexical binding whose committed type and layout equal the
    /// parameter's, so lowering the read would emit exactly one local alias.
    /// The inlined body writes only `call_target` among caller locals, so
    /// every other local keeps its value for the whole body.
    fn inlineArgumentLocal(
        self: *Lowerer,
        expr_id: Lifted.ExprId,
        ty: Type.TypeId,
        temp: LIR.LocalId,
        call_target: LIR.LocalId,
    ) Common.LowerError!?LIR.LocalId {
        const data = self.solved.lifted.getExpr(expr_id).data;
        if (data != .local) return null;
        const local = data.local;
        if (self.aggregate_bindings) |aggregates| {
            if (aggregates.bindings.contains(local)) return null;
        }
        const source = if (self.typed_local_map.get(.{ .local = local, .ty = ty })) |typed|
            typed
        else if (self.local_map.get(local)) |plain| blk: {
            if (self.boundLocalType(plain) != ty) return null;
            break :blk plain;
        } else return null;
        if (source == call_target) return null;
        const temp_layout = self.result.store.getLocal(temp).layout_idx;
        const source_layout = self.result.store.getLocal(source).layout_idx;
        if (!self.layoutsMatch(temp_layout, source_layout)) return null;
        try self.noteLocal(source);
        return source;
    }

    /// Chain items lowering each join argument that needs a write into its
    /// temp, last argument first.
    fn appendJoinArgItems(
        self: *Lowerer,
        items: *std.ArrayList(ChainItem),
        lowered: LoweredJoinExprLocals,
        tys: []const Type.TypeId,
    ) Common.LowerError!void {
        if (lowered.ids.len != tys.len) Common.invariant("typed join expression prepend arity differed from local arity");
        var i = lowered.ids.len;
        while (i > 0) {
            i -= 1;
            const target = lowered.ids[i] orelse continue;
            try items.append(self.allocator, .{ .expr = .{ .target = target, .expr = lowered.exprs[i], .ty = tys[i] } });
        }
    }

    fn chainTask(self: *Lowerer, where: LowerSite, items: *std.ArrayList(ChainItem), next: LIR.CFStmtId) Common.LowerError!LowerTask {
        return .{ .chain = .{ .where = where, .items = try items.toOwnedSlice(self.allocator), .current = next } };
    }

    /// Lower one expression request: `lowerExprInto` when the request has no
    /// type, `lowerExprIntoAtType` when it does.
    fn stepExpr(self: *Lowerer, request: ExprRequest) Common.LowerError!LowerStep {
        const ty = request.ty orelse return self.stepExprAtOwnType(request);
        const expr_id = request.expr;
        const target = request.target;
        const next = request.next;
        const expr_data = self.solved.lifted.getExpr(expr_id);
        self.noteWorkerExpr(expr_data.data);
        const where = try self.exprSite(request.parent, expr_id);

        return switch (expr_data.data) {
            .local => |local| .{ .ret = try self.lowerLocalInto(where, target, local, ty, next) },
            .list => |items| try self.listStep(where, target, ty, items, next),
            .tuple => |items| try self.structExprsStep(where, target, self.solved.lifted.exprSpan(items), self.tupleItemTypes(ty), next),
            .record => |fields| try self.recordStep(where, target, ty, fields, next),
            .record_update => |update| .{ .tail = .{ .record_update = .{ .where = where, .target = target, .ty = ty, .update = update, .next = next } } },
            .tag => |tag| .{ .tail = .{ .tag_payload = .{ .where = where, .target = target, .ty = ty, .variant_index = try self.tagIndexForExpr(ty, tag.name, self.solved.lifted.exprSpan(tag.payloads)), .payloads = tag.payloads, .next = next } } },
            .call_proc => |call| try self.directCallStep(where, target, ty, expr_id, Lifted.directCallee(call).local, call, next),
            .fn_ref => |fn_ref| try self.fnRefStep(where, target, expr_id, fn_ref.fn_id, fn_ref.captures, ty, next),
            .nominal => |backing| try self.nominalStep(where, target, ty, backing, next),
            .let_ => |let_| .{ .tail = .{ .let_ = .{
                .where = where,
                .target = target,
                .result_ty = ty,
                .bind = let_.bind,
                .value = let_.value,
                .rest = let_.rest,
                .comptime_site = let_.comptime_site,
                .next = next,
            } } },
            .static_data_candidate => |candidate| try self.staticDataCandidateStep(where, target, candidate, ty, expr_data.ty, next),
            .comptime_value => |value| .{ .ret = try self.lowerComptimeValueInto(where, target, value, ty, next) },
            .typed_boundary => |boundary| try self.typedBoundaryStep(where, target, ty, boundary, next),
            .row_widen => |widen| try self.rowWidenStep(where, target, ty, widen.value, next),
            .field_access => |field| try self.fieldAccessStep(where, target, field.receiver, field.segments, next),
            .call_value => |call| try self.valueCallStep(where, target, ty, call.callee, call.args, next),
            .match_ => |match_| try self.matchStep(where, target, ty, match_.scrutinee, match_.branches, match_.comptime_site, next),
            .if_ => |if_| .{ .tail = .{ .if_ = .{ .where = where, .target = target, .result_ty = ty, .branches = if_.branches, .final_else = if_.final_else, .next = next } } },
            .try_sequence => |sequence| .{ .tail = .{ .try_sequence = .{ .where = where, .target = target, .out_try_ty = ty, .sequence = sequence, .next = next } } },
            .try_record_sequence => |sequence| .{ .tail = .{ .try_record_sequence = .{ .where = where, .target = target, .out_try_ty = ty, .sequence = sequence, .next = next } } },
            .block => |block| .{ .tail = .{ .block = .{ .where = where, .target = target, .result_ty = ty, .stmts = block.statements, .final_expr = block.final_expr, .next = next } } },
            .loop_ => |loop| .{ .tail = .{ .loop_ = .{
                .where = where,
                .target = target,
                .result_ty = ty,
                .params = loop.params,
                .initial_values = loop.initial_values,
                .body = loop.body,
                .next = next,
            } } },
            .join_point => |join_point| .{ .tail = .{ .join_point = .{ .where = where, .target = target, .result_ty = ty, .join_point = join_point, .next = next } } },
            .unit,
            .@"unreachable",
            .int_lit,
            .frac_f32_lit,
            .frac_f64_lit,
            .dec_lit,
            .str_lit,
            .bytes_lit,
            .lambda,
            .def_ref,
            .fn_def,
            .low_level,
            .tuple_access,
            .structural_eq,
            .structural_hash,
            .uninitialized,
            .uninitialized_payload,
            .if_initialized_payload,
            .break_,
            .continue_,
            .jump,
            .return_,
            .crash,
            .checked_error,
            .comptime_exhaustiveness_failed,
            .dbg,
            .expect_err,
            .literal_rejected,
            .expect,
            => .{ .tail = exprTask(where, target, expr_id, null, next) },
        };
    }

    /// `lowerExprInto`: the expression lowered at its own type.
    fn stepExprAtOwnType(self: *Lowerer, request: ExprRequest) Common.LowerError!LowerStep {
        const expr_id = request.expr;
        const target = request.target;
        const next = request.next;
        const expr_data = self.solved.lifted.getExpr(expr_id);
        self.noteWorkerExpr(expr_data.data);
        const expr_ty = try self.lowerExprTy(expr_id);
        const where = try self.exprSite(request.parent, expr_id);
        return switch (expr_data.data) {
            .local => |local| .{ .ret = try self.lowerLocalInto(where, target, local, self.typeOfLocalOr(target, expr_ty), next) },
            .unit => .{ .ret = try self.assignZst(where, target, next) },
            .int_lit => |value| .{ .ret = try self.result.store.addCFStmt(.{ .assign_literal = .{
                .target = target,
                .value = .{ .i128_literal = try self.result.store.addStmtRow(LIR.I128Literal, .{
                    .value = value.toI128(),
                    .layout_idx = self.result.store.getLocal(target).layout_idx,
                }) },
                .next = next,
            } }, where.source()) },
            .frac_f32_lit => |value| .{ .ret = try self.result.store.addCFStmt(.{ .assign_literal = .{
                .target = target,
                .value = .{ .f32_literal = value },
                .next = next,
            } }, where.source()) },
            .frac_f64_lit => |value| .{ .ret = try self.result.store.addCFStmt(.{ .assign_literal = .{
                .target = target,
                .value = .{ .f64_literal = value },
                .next = next,
            } }, where.source()) },
            .dec_lit => |value| .{ .ret = try self.result.store.addCFStmt(.{ .assign_literal = .{
                .target = target,
                .value = .{ .dec_literal = value.num },
                .next = next,
            } }, where.source()) },
            .str_lit => |literal| blk: {
                break :blk .{ .ret = try self.result.store.addCFStmt(.{ .assign_literal = .{
                    .target = target,
                    .value = .{ .str_literal = try self.lirStrLiteral(literal) },
                    .next = next,
                } }, where.source()) };
            },
            .bytes_lit => |literal| .{ .ret = try self.result.store.addCFStmt(.{ .assign_literal = .{
                .target = target,
                .value = .{ .bytes_literal = try self.packedListLiteral(literal, self.localListElemLayout(target)) },
                .next = next,
            } }, where.source()) },
            .@"unreachable" => Common.invariant("unreachable marker escaped its terminated block-final position during direct LIR lowering"),
            .uninitialized => .{ .ret = next },
            // A loop initial value never reaches here: the loop records the
            // slot's initialization condition and writes nothing for it.
            .uninitialized_payload => Common.invariant("uninitialized_payload reached LIR lowering outside a direct loop initial value"),
            .static_data_candidate => |candidate| try self.staticDataCandidateStep(where, target, candidate, expr_ty, expr_data.ty, next),
            .comptime_value => |value| .{ .ret = try self.lowerComptimeValueInto(where, target, value, expr_ty, next) },
            .typed_boundary => |boundary| try self.typedBoundaryStep(where, target, expr_ty, boundary, next),
            // A row coercion lowers its value straight into the destination:
            // Lambda Solved joined the value's rows with this expression's
            // (design.md "Row Joins"), so the two solved types have one
            // representation.
            .row_widen => |widen| try self.rowWidenStep(where, target, expr_ty, widen.value, next),
            .list => |items| try self.listStep(where, target, expr_ty, items, next),
            .tuple => |items| try self.structExprsStep(where, target, self.solved.lifted.exprSpan(items), self.tupleItemTypes(expr_ty), next),
            .record => |fields| try self.recordStep(where, target, expr_ty, fields, next),
            .record_update => |update| .{ .tail = .{ .record_update = .{ .where = where, .target = target, .ty = expr_ty, .update = update, .next = next } } },
            .tag => |tag| .{ .tail = .{ .tag_payload = .{ .where = where, .target = target, .ty = expr_ty, .variant_index = try self.tagIndexForExpr(expr_ty, tag.name, self.solved.lifted.exprSpan(tag.payloads)), .payloads = tag.payloads, .next = next } } },
            .lambda,
            .def_ref,
            .fn_def,
            => Common.invariant("pre-lift function expression reached direct LIR lowering"),
            .fn_ref => |fn_ref| try self.fnRefStep(where, target, expr_id, fn_ref.fn_id, fn_ref.captures, try self.lowerExprTy(expr_id), next),
            .nominal => |backing| try self.nominalStep(where, target, expr_ty, backing, next),
            .let_ => |let_| .{ .tail = .{ .let_ = .{
                .where = where,
                .target = target,
                .result_ty = expr_ty,
                .bind = let_.bind,
                .value = let_.value,
                .rest = let_.rest,
                .comptime_site = let_.comptime_site,
                .next = next,
            } } },
            .call_proc => |call| try self.directCallStep(where, target, expr_ty, expr_id, Lifted.directCallee(call).local, call, next),
            .call_value => |call| try self.valueCallStep(where, target, expr_ty, call.callee, call.args, next),
            .low_level => |call| try self.lowLevelStep(where, target, call.op, call.args, next),
            .field_access => |field| try self.fieldAccessStep(where, target, field.receiver, field.segments, next),
            .tuple_access => |access| try self.tupleAccessStep(where, target, access.tuple, access.elem_index, next),
            .structural_eq => |eq| blk: {
                const lhs_ty = try self.lowerExprTy(eq.lhs);
                const lhs_local = try self.addTemp(lhs_ty);
                const rhs_local = try self.addTemp(try self.lowerExprTy(eq.rhs));
                const current = try self.lowerEqLocalsInto(where.derived(), target, lhs_local, rhs_local, lhs_ty, eq.negated, next);
                break :blk .{ .tail = try self.pairChain(where, rhs_local, eq.rhs, lhs_local, eq.lhs, current) };
            },
            .structural_hash => |h| blk: {
                const value_ty = try self.lowerExprTy(h.value);
                const value_local = try self.addTemp(value_ty);
                const hasher_local = try self.addTemp(try self.lowerExprTy(h.hasher));
                const current = try self.lowerHashLocalsInto(where.derived(), target, value_local, hasher_local, value_ty, next);
                break :blk .{ .tail = try self.pairChain(where, hasher_local, h.hasher, value_local, h.value, current) };
            },
            .match_ => |match_| try self.matchStep(where, target, expr_ty, match_.scrutinee, match_.branches, match_.comptime_site, next),
            .if_ => |if_| .{ .tail = .{ .if_ = .{ .where = where, .target = target, .result_ty = expr_ty, .branches = if_.branches, .final_else = if_.final_else, .next = next } } },
            .if_initialized_payload => |payload_switch| .{ .tail = .{ .payload_switch = .{ .where = where, .target = target, .payload_switch = payload_switch, .next = next } } },
            .try_sequence => |sequence| .{ .tail = .{ .try_sequence = .{ .where = where, .target = target, .out_try_ty = expr_ty, .sequence = sequence, .next = next } } },
            .try_record_sequence => |sequence| .{ .tail = .{ .try_record_sequence = .{ .where = where, .target = target, .out_try_ty = expr_ty, .sequence = sequence, .next = next } } },
            .block => |block| .{ .tail = .{ .block = .{ .where = where, .target = target, .result_ty = expr_ty, .stmts = block.statements, .final_expr = block.final_expr, .next = next } } },
            .loop_ => |loop| .{ .tail = .{ .loop_ = .{
                .where = where,
                .target = target,
                .result_ty = expr_ty,
                .params = loop.params,
                .initial_values = loop.initial_values,
                .body = loop.body,
                .next = next,
            } } },
            .break_ => |value| blk: {
                const loop = self.currentLoop();
                const expr = value orelse break :blk .{ .ret = try self.assignZst(where, loop.result_target, loop.after_loop) };
                break :blk .{ .tail = exprTask(where, loop.result_target, expr, loop.result_ty, loop.after_loop) };
            },
            .continue_ => |continue_| try self.continueStep(where, continue_.values),
            .join_point => |join_point| .{ .tail = .{ .join_point = .{ .where = where, .target = target, .result_ty = expr_ty, .join_point = join_point, .next = next } } },
            .jump => |jump| try self.jumpStep(where, jump),
            .return_ => |ret| try self.returnStep(where, ret),
            .crash => |msg| .{ .ret = try self.result.store.addCFStmt(.{ .crash = .{
                .msg = .{ .literal = try self.result.store.insertString(self.stringLiteralText(msg)) },
            } }, where.source()) },
            .checked_error => |msg| .{ .ret = try self.result.store.addCFStmt(.{ .crash = .{
                .msg = .{ .literal = try self.result.store.insertString(self.stringLiteralText(msg)) },
                .checked_error = true,
            } }, where.source()) },
            .comptime_exhaustiveness_failed => |site| .{ .ret = try self.result.store.addCFStmt(try self.comptimeExhaustivenessFailed(site), where.source()) },
            .dbg => |child| blk: {
                const after_dbg = try self.assignZst(where, target, next);
                const message = try self.addTemp(try self.lowerExprTy(child));
                const debug_stmt = try self.result.store.addCFStmt(.{ .debug = .{ .message = message, .next = after_dbg } }, where.source());
                break :blk .{ .tail = exprTask(where, message, child, null, debug_stmt) };
            },
            .expect_err => |expect_err| blk: {
                const message = try self.addTemp(try self.lowerExprTy(expect_err.msg));
                const expect_err_stmt = try self.result.store.addCFStmt(.{ .expect_err = .{
                    .message = message,
                    .region = expect_err.region,
                } }, where.source());
                break :blk .{ .tail = exprTask(where, message, expect_err.msg, null, expect_err_stmt) };
            },
            .literal_rejected => |rejected| blk: {
                const message = try self.addTemp(try self.lowerExprTy(rejected.msg));
                const crash_stmt = try self.result.store.addCFStmt(.{ .crash = .{
                    .msg = .{ .local = message },
                    .extra = try self.result.store.addStmtRow(LIR.CrashExtra, .{ .literal_rejection = rejected.site }),
                } }, where.source());
                break :blk .{ .tail = exprTask(where, message, rejected.msg, null, crash_stmt) };
            },
            .expect => |child| if (self.inline_expects == .omit)
                .{ .ret = try self.assignZst(where, target, next) }
            else
                try self.expectStmtStep(where, child, try self.assignZst(where, target, next)),
        };
    }

    /// Two operands lowered into their locals, `first` nearest `next`.
    fn pairChain(
        self: *Lowerer,
        where: LowerSite,
        first_target: LIR.LocalId,
        first: Lifted.ExprId,
        second_target: LIR.LocalId,
        second: Lifted.ExprId,
        next: LIR.CFStmtId,
    ) Common.LowerError!LowerTask {
        const items = try self.allocator.alloc(ChainItem, 2);
        items[0] = .{ .expr = .{ .target = first_target, .expr = first, .ty = null } };
        items[1] = .{ .expr = .{ .target = second_target, .expr = second, .ty = null } };
        return .{ .chain = .{ .where = where, .items = items, .current = next } };
    }

    fn expectStmtStep(self: *Lowerer, where: LowerSite, child: Lifted.ExprId, next: LIR.CFStmtId) Common.LowerError!LowerStep {
        const cond = try self.addTemp(try self.lowerExprTy(child));
        const expect_stmt = try self.result.store.addCFStmt(.{ .expect = .{
            .condition = cond,
            .site = self.expectSite(where),
            .next = next,
        } }, where.source());
        return .{ .tail = exprTask(where, cond, child, null, expect_stmt) };
    }

    /// Immediate candidates touch no shared static-data inventory, so the
    /// same rule governs worker admission and actual expression lowering.
    fn staticDataCandidateIsImmediate(self: *Lowerer, candidate: Mono.StaticDataCandidate, layout_idx: layout.Idx) bool {
        // A stored value is frozen from its store, whatever its layout: no
        // expression builds it (design.md "Stored Images").
        switch (candidate.value) {
            .runtime => {},
            .stored => return false,
        }
        const candidate_layout = self.result.layouts.getLayout(layout_idx);
        return switch (candidate_layout.tag) {
            .scalar => candidate_layout.getScalar().tag != .str or !candidate.storage.needsTargetStorage(self.result.layouts.targetUsize()),
            // Bool has the ordinary two-nullary-enum layout, not scalar's
            // tag. Discriminant-only enums have no payload to materialize.
            .tag_union => self.result.layouts.getTagUnionInfo(candidate_layout).discriminant_offset == 0,
            .box, .box_of_zst, .list, .list_of_zst, .struct_, .closure, .erased_callable, .zst, .ptr, .hole, .dynamic => false,
        };
    }

    fn staticDataCandidateStep(
        self: *Lowerer,
        where: LowerSite,
        target: LIR.LocalId,
        candidate: Mono.StaticDataCandidate,
        ty: Type.TypeId,
        declared_ty: MonoType.TypeId,
        next: LIR.CFStmtId,
    ) Common.LowerError!LowerStep {
        const layout_idx = self.result.store.getLocal(target).layout_idx;
        const proc_id = self.current_proc orelse Common.invariant("static data candidate lowering ran without a current procedure");
        const in_initializer = self.result.store.getProcSpecImmediate(proc_id).is_static_initializer;
        const immediate = self.staticDataCandidateIsImmediate(candidate, layout_idx);
        // Scalars, enums and small strings retain their immediate representation
        // (design.md "Compile-Time Evaluation"), so optimizers see the same
        // constants and CTFE/dev consumers emit the same code. Aggregates,
        // including empty or subsequently mutated ones, read finished data.
        if (in_initializer or immediate) switch (candidate.value) {
            .runtime => |runtime| return .{ .tail = exprTask(where, target, runtime, ty, next) },
            .stored => {},
        };
        return .{ .ret = try self.result.store.addCFStmt(.{ .assign_literal = .{
            .target = target,
            .value = try self.staticDataRead(try self.lirStaticDataFor(candidate, ty, declared_ty, layout_idx)),
            .next = next,
        } }, where.source()) };
    }

    fn typedBoundaryStep(
        self: *Lowerer,
        where: LowerSite,
        target: LIR.LocalId,
        target_ty: Type.TypeId,
        boundary: Lifted.TypedBoundary,
        next: LIR.CFStmtId,
    ) Common.LowerError!LowerStep {
        const source_ty = try self.lowerExprContextTy(boundary.value);
        const source = try self.addTemp(source_ty);
        const after_source = try self.assignTypedBoundary(where, target, target_ty, source, source_ty, next);
        return .{ .tail = exprTask(where, source, boundary.value, source_ty, after_source) };
    }

    /// A checked row join (design.md "Row Joins") lowers as its value: Lambda
    /// Solved made the value's rows and the destination's rows one row each,
    /// so the value is already at the destination's type.
    fn rowWidenStep(
        self: *Lowerer,
        where: LowerSite,
        target: LIR.LocalId,
        target_ty: Type.TypeId,
        value: Lifted.ExprId,
        next: LIR.CFStmtId,
    ) Common.LowerError!LowerStep {
        if (builtin.mode == .debug) {
            var equivalent_pairs = std.AutoHashMap(u64, void).init(self.allocator);
            defer equivalent_pairs.deinit();
            if (!try self.typesEquivalentInMode(.value_encoding, target_ty, try self.lowerExprContextTy(value), &equivalent_pairs)) {
                Common.invariant("row join value and destination had different representations");
            }
        }
        return .{ .tail = exprTask(where, target, value, target_ty, next) };
    }

    fn listStep(
        self: *Lowerer,
        where: LowerSite,
        target: LIR.LocalId,
        ty: Type.TypeId,
        span: Lifted.Span(Lifted.ExprId),
        next: LIR.CFStmtId,
    ) Common.LowerError!LowerStep {
        const items = self.solved.lifted.exprSpan(span);
        const elem_locals = try self.allocator.alloc(LIR.LocalId, items.len);
        defer self.allocator.free(elem_locals);

        const elem_ty = self.listElemType(ty);
        const elem_layout = self.localListElemLayout(target);
        for (0..items.len) |i| {
            elem_locals[i] = try self.addLocalForLayout(elem_layout);
            try self.local_types.put(elem_locals[i], elem_ty);
        }

        const current = try self.result.store.addCFStmt(.{ .assign_list = .{
            .target = target,
            .elems = try self.result.store.addLocalSpan(elem_locals),
            .next = next,
        } }, where.source());
        const chain = try self.allocator.alloc(ChainItem, items.len);
        for (chain, 0..) |*item, position| {
            const i = items.len - 1 - position;
            item.* = .{ .expr = .{ .target = elem_locals[i], .expr = GuardedList.at(items, i), .ty = elem_ty } };
        }
        return .{ .tail = .{ .chain = .{ .where = where, .items = chain, .current = current } } };
    }

    fn structExprsStep(
        self: *Lowerer,
        where: LowerSite,
        target: LIR.LocalId,
        items: anytype,
        item_tys: anytype,
        next: LIR.CFStmtId,
    ) Common.LowerError!LowerStep {
        if (items.len != item_tys.len) Common.invariant("struct expression arity differed from target type arity");
        const owned_items = try GuardedList.dupe(self.allocator, Lifted.ExprId, items);
        errdefer self.allocator.free(owned_items);
        const owned_tys = try GuardedList.dupe(self.allocator, Type.TypeId, item_tys);
        return .{ .tail = .{ .struct_exprs = .{ .where = where, .target = target, .items = owned_items, .tys = owned_tys, .next = next } } };
    }

    fn recordStep(
        self: *Lowerer,
        where: LowerSite,
        target: LIR.LocalId,
        ty: Type.TypeId,
        span: Lifted.Span(Lifted.FieldExpr),
        next: LIR.CFStmtId,
    ) Common.LowerError!LowerStep {
        const shape = try self.recordShape(ty);
        const type_fields = shape.fields;
        const expr_fields = self.solved.lifted.fieldExprSpan(span);
        if (expr_fields.len != type_fields.len) Common.invariant("record expression missing field output by Lambda Mono type");
        const ordered = try self.allocator.alloc(Lifted.ExprId, type_fields.len);
        errdefer self.allocator.free(ordered);
        const field_tys = try self.allocator.alloc(Type.TypeId, type_fields.len);

        for (type_fields, 0..) |field, index| field_tys[index] = field.ty;
        for (0..expr_fields.len) |index| {
            const field = GuardedList.at(expr_fields, index);
            const position = shape.indices.get(field.name) orelse Common.invariant("record field missing from committed type");
            ordered[position] = field.value;
        }

        return .{ .tail = .{ .struct_exprs = .{ .where = where, .target = target, .items = ordered, .tys = field_tys, .next = next } } };
    }

    fn stepStructExprs(self: *Lowerer, frame: *LowerFrame, task: *StructExprsTask, input: ?LIR.CFStmtId) Common.LowerError!LowerStep {
        if (frame.cursor == 0 and task.field_locals.len != 0) {
            // Nothing needs the struct, and nothing returns it.
            task.current = task.next;
            task.saved_return_target = self.current_return_target;
            if (task.saved_return_target == task.target) Common.invariant("a returned struct was lowered without being built");
            task.restore_return_target = task.saved_return_target;
            frame.index = task.items.len;
            frame.cursor = 1;
        } else if (frame.cursor == 0) {
            // A boxed target is built in its backing and boxed after; the
            // backing is the return target while it is built.
            while (self.boxBackingLayoutForDirectConstruction(task.target)) |backing_layout| {
                const backing_local = try self.addLocalForLayout(backing_layout);
                const boundary = try self.assignBoxBoundary(task.where, task.target, backing_local, backing_layout, task.next);
                if (task.restore_return_target == null) task.restore_return_target = self.current_return_target;
                if (self.current_return_target == task.target) {
                    self.current_return_target = backing_local;
                }
                task.target = backing_local;
                task.next = boundary;
            }

            task.field_locals = try self.allocator.alloc(LIR.LocalId, task.items.len);
            const target_is_zst = self.isZstLocal(task.target);
            for (0..task.items.len) |i| {
                const field_layout = if (target_is_zst)
                    layout.Idx.zst
                else
                    self.localFieldLayout(task.target, @intCast(i));
                task.field_locals[i] = try self.addLocalForLayout(field_layout);
                try self.local_types.put(task.field_locals[i], task.tys[i]);
            }

            task.current = if (target_is_zst)
                try self.assignZst(task.where, task.target, task.next)
            else
                try self.result.store.addCFStmt(.{ .assign_struct = .{
                    .target = task.target,
                    .fields = try self.result.store.addLocalSpan(task.field_locals),
                    .next = task.next,
                } }, task.where.source());
            task.saved_return_target = self.current_return_target;
            if (task.restore_return_target == null) task.restore_return_target = task.saved_return_target;
            task.demanded_child = if (task.saved_return_target == task.target)
                try self.singleErasedResultChildIndex(task.tys)
            else
                null;
            frame.index = task.items.len;
            frame.cursor = 1;
        } else {
            task.current = input.?;
        }
        if (frame.index > 0) {
            frame.index -= 1;
            const i = frame.index;
            self.current_return_target = if (task.demanded_child != null and task.demanded_child.? == i)
                task.field_locals[i]
            else if (task.saved_return_target == task.target)
                null
            else
                task.saved_return_target;
            return .{ .call = exprTask(task.where, task.field_locals[i], task.items[i], task.tys[i], task.current) };
        }
        if (task.restore_return_target) |saved| self.current_return_target = saved;
        task.restore_return_target = null;
        return .{ .ret = task.current };
    }

    fn stepRecordUpdate(self: *Lowerer, frame: *LowerFrame, task: *RecordUpdateTask, input: ?LIR.CFStmtId) Common.LowerError!LowerStep {
        if (frame.cursor == 0) {
            while (self.boxBackingLayoutForDirectConstruction(task.target)) |backing_layout| {
                const backing_local = try self.addLocalForLayout(backing_layout);
                task.next = try self.assignBoxBoundary(task.where, task.target, backing_local, backing_layout, task.next);
                task.target = backing_local;
            }

            const shape = try self.recordShape(task.ty);
            task.type_fields = try self.allocator.dupe(Type.Field, shape.fields);
            const update_fields = try GuardedList.dupe(self.allocator, Lifted.FieldExpr, self.solved.lifted.fieldExprSpan(task.update.fields));
            defer self.allocator.free(update_fields);
            task.updates_by_field = try FieldUpdateColumn.initFilled(self.allocator, task.type_fields.len);
            for (update_fields) |field| {
                const field_index = shape.indices.get(field.name) orelse Common.invariant("record update field missing from committed type");
                if (task.updates_by_field.isPresent(field_index)) Common.invariant("record update contained the same field more than once");
                task.updates_by_field.set(field_index, field.value);
            }

            task.base_ty = try self.lowerExprContextTy(task.update.base);
            task.base_local = try self.addTemp(task.base_ty);
            task.field_locals = try self.allocator.alloc(LIR.LocalId, task.type_fields.len);
            task.target_is_zst = self.isZstLocal(task.target);
            for (task.type_fields, 0..) |field, index| {
                const field_layout = if (task.target_is_zst)
                    layout.Idx.zst
                else
                    self.localFieldLayout(task.target, @intCast(index));
                task.field_locals[index] = try self.addLocalForLayout(field_layout);
                try self.local_types.put(task.field_locals[index], field.ty);
            }

            task.current = if (task.target_is_zst)
                try self.assignZst(task.where, task.target, task.next)
            else
                try self.result.store.addCFStmt(.{ .assign_struct = .{
                    .target = task.target,
                    .fields = try self.result.store.addLocalSpan(task.field_locals),
                    .next = task.next,
                } }, task.where.source());
            frame.index = task.type_fields.len;
            frame.cursor = 1;
        } else {
            task.current = input.?;
        }
        while (frame.index > 0) {
            frame.index -= 1;
            const index = frame.index;
            if (task.updates_by_field.get(index)) |value| {
                return .{ .call = exprTask(task.where, task.field_locals[index], value, task.type_fields[index].ty, task.current) };
            }
        }

        const source_ty = self.storageTypeOfLocalOr(task.base_local, task.base_ty);
        const source_shape = try self.recordShape(source_ty);
        var index = task.type_fields.len;
        while (index > 0) {
            index -= 1;
            if (task.updates_by_field.isPresent(index)) continue;
            if (task.target_is_zst) {
                task.current = try self.assignZst(task.where, task.field_locals[index], task.current);
                continue;
            }
            const source_index = source_shape.indices.get(task.type_fields[index].name) orelse Common.invariant("record update source omitted a field");
            const source_field_ty = source_shape.fields[source_index].ty;
            task.current = try self.assignTypedRefRead(
                task.where,
                task.field_locals[index],
                task.type_fields[index].ty,
                source_field_ty,
                self.localFieldLayout(task.base_local, source_index),
                LIR.RefOp.field(task.base_local, source_index),
                task.current,
            );
        }

        return .{ .tail = exprTask(task.where, task.base_local, task.update.base, task.base_ty, task.current) };
    }

    fn stepTagPayload(self: *Lowerer, frame: *LowerFrame, task: *TagPayloadTask, input: ?LIR.CFStmtId) Common.LowerError!LowerStep {
        if (frame.cursor == 1) {
            if (task.restore_return_target) |saved| self.current_return_target = saved;
            task.restore_return_target = null;
            return .{ .ret = input.? };
        }
        // A boxed target is built in its backing and boxed after; the
        // backing is the return target while it is built.
        while (self.boxBackingLayoutForDirectConstruction(task.target)) |backing_layout| {
            const backing_local = try self.addLocalForLayout(backing_layout);
            const boundary = try self.assignBoxBoundary(task.where, task.target, backing_local, backing_layout, task.next);
            if (task.restore_return_target == null) task.restore_return_target = self.current_return_target;
            if (self.current_return_target == task.target) {
                self.current_return_target = backing_local;
            }
            task.target = backing_local;
            task.next = boundary;
        }
        const target = task.target;
        const where = task.where;
        const next = task.next;
        const variant_index = task.variant_index;

        const payloads = self.solved.lifted.exprSpan(task.payloads);
        const payload_tys = self.tagPayloadTypesByIndex(task.ty, variant_index);
        if (payloads.len != payload_tys.len) Common.invariant("tag expression payload arity differed from target tag type");
        if (payloads.len == 0) {
            const stmt = if (self.isZstLocal(target))
                try self.assignZst(where, target, next)
            else
                try self.result.store.addCFStmt(.{ .assign_tag = .{
                    .target = target,
                    .variant_index = variant_index,
                    .discriminant = variant_index,
                    .payload = null,
                    .next = next,
                } }, where.source());
            if (task.restore_return_target) |saved| self.current_return_target = saved;
            task.restore_return_target = null;
            return .{ .ret = stmt };
        }

        const target_layout = self.result.store.getLocal(target).layout_idx;
        const payload_local = try self.addLocalForLayout(if (self.isZstLocal(target))
            .zst
        else
            self.tagUnionPayloadLayout(target_layout, variant_index));
        if (self.isZstLocal(target) and !self.isZstLocal(payload_local)) {
            Common.invariant("zero-sized tag layout had a non-zero-sized payload");
        }
        const assign_tag = if (self.isZstLocal(target))
            try self.assignZst(where, target, next)
        else
            try self.result.store.addCFStmt(.{ .assign_tag = .{
                .target = target,
                .variant_index = variant_index,
                .discriminant = variant_index,
                .payload = payload_local,
                .next = next,
            } }, where.source());

        const variant_has_demand = try self.erasedResultDemandForSimultaneousTypes(payload_tys) == .single_slot;
        if (task.restore_return_target == null) task.restore_return_target = self.current_return_target;
        if (self.current_return_target == target) {
            self.current_return_target = if (variant_has_demand) payload_local else null;
        }

        frame.cursor = 1;
        if (payloads.len == 1) {
            return .{ .call = exprTask(where, payload_local, GuardedList.at(payloads, 0), GuardedList.at(payload_tys, 0), assign_tag) };
        }
        const owned_items = try GuardedList.dupe(self.allocator, Lifted.ExprId, payloads);
        errdefer self.allocator.free(owned_items);
        const owned_tys = try GuardedList.dupe(self.allocator, Type.TypeId, payload_tys);
        return .{ .call = .{ .struct_exprs = .{ .where = where, .target = payload_local, .items = owned_items, .tys = owned_tys, .next = assign_tag } } };
    }

    fn nominalStep(self: *Lowerer, where: LowerSite, target: LIR.LocalId, nominal_ty: Type.TypeId, backing: Lifted.ExprId, next: LIR.CFStmtId) Common.LowerError!LowerStep {
        const backing_ty = try self.nominalBackingType(nominal_ty, backing);
        const backing_data = self.solved.lifted.getExpr(backing).data;
        // Constructors do not have a pre-existing runtime representation.
        // Build them directly in the nominal target layout so recursive
        // Box edges come from that producer-owned layout graph instead of
        // constructing an independently rooted backing layout and then
        // recursively converting the completed value.
        if (backing_data == .list or backing_data == .tuple or backing_data == .record or
            backing_data == .record_update or backing_data == .tag)
        {
            return .{ .tail = exprTask(where, target, backing, backing_ty, next) };
        }

        const backing_layout = try self.layoutOfType(backing_ty);
        const backing_local = try self.addLocalForLayout(backing_layout);
        const assign = try self.assignNominalBoundaryAtTypes(where, target, nominal_ty, backing_local, backing_ty, backing_layout, next);
        const saved_return_target = self.current_return_target;
        if (saved_return_target == target and self.result.store.getLocal(target).layout_idx == backing_layout) {
            self.current_return_target = backing_local;
        }
        return .{ .tail = .{ .scoped = .{
            .saved_return_target = saved_return_target,
            .child = .{ .parent = where, .target = backing_local, .expr = backing, .ty = backing_ty, .next = assign },
        } } };
    }

    fn stepLet(self: *Lowerer, frame: *LowerFrame, task: *LetTask, input: ?LIR.CFStmtId) Common.LowerError!LowerStep {
        switch (frame.cursor) {
            0 => {
                task.planned = try self.planRecordBinding(task.bind, task.value);
                frame.cursor = 1;
                return .{ .call = exprTask(task.where, task.target, task.rest, task.result_ty, task.next) };
            },
            1 => {
                const rest = input.?;
                frame.cursor = 2;
                const binding_pat = self.pat(task.bind);
                if (binding_pat.data == .bind) {
                    return .{ .call = .{ .direct_bind = .{
                        .where = task.where,
                        .pat = task.bind,
                        .local = binding_pat.data.bind,
                        .value = task.value,
                        .next = rest,
                    } } };
                }
                const value_local = try self.addTemp(try self.lowerExprTy(task.value));
                const bind = try self.bindPatternOrCrash(task.where, task.bind, value_local, rest, task.comptime_site);
                return .{ .call = exprTask(task.where, value_local, task.value, null, bind) };
            },
            else => {
                if (task.planned) |binding| self.restoreRecordBinding(binding);
                task.planned = null;
                return .{ .ret = input.? };
            },
        }
    }

    fn stepDirectBind(self: *Lowerer, frame: *LowerFrame, task: *DirectBindTask, input: ?LIR.CFStmtId) Common.LowerError!LowerStep {
        if (frame.cursor == 1) {
            if (task.forwarding) |scope| self.leaveReturnForwarding(scope);
            task.forwarding = null;
            return .{ .ret = input.? };
        }
        const planned_id = if (self.aggregate_bindings) |aggregates| aggregates.bindings.get(task.local) else null;
        if (planned_id) |id| {
            if (self.aggregate_bindings.?.plans.items[id].materialized == null) {
                return .{ .tail = .{ .record_binding = .{ .where = task.where, .id = id, .next = task.next } } };
            }
        }
        const bind_ty = try self.lowerPatTy(task.pat);
        const value_local = self.existingLocalForTyped(task.local, bind_ty) orelse try self.addTemp(bind_ty);
        task.forwarding = self.enterReturnForwarding(value_local);
        frame.cursor = 1;
        if (planned_id) |id| return .{ .call = .{ .record_binding = .{ .where = task.where, .id = id, .next = task.next } } };
        return .{ .call = exprTask(task.where, value_local, task.value, self.typeOfLocalOr(value_local, bind_ty), task.next) };
    }

    /// Emit a planned record binding: its materialized struct, then its
    /// evaluated components last to first, then the copied seeds and the
    /// update base.
    fn stepRecordBinding(self: *Lowerer, frame: *LowerFrame, task: *RecordBindingTask, input: ?LIR.CFStmtId) Common.LowerError!LowerStep {
        const aggregates = self.aggregate_bindings.?;
        switch (frame.cursor) {
            0 => {
                task.plan = aggregates.plans.items[task.id];
                task.shape = aggregates.shapes.get(task.plan.ty).?;
                task.current = task.next;
                task.saved_return_target = self.current_return_target;
                task.restore = true;
                if (task.plan.materialized != null and task.plan.materialized == task.saved_return_target and task.plan.producer != .update) {
                    // Forward the explicit unique result-component demand through shared
                    // record versions to the original evaluated component's producer.
                    if (task.shape.return_child) |child| {
                        try self.noteReturnForwardingSource(aggregates.fields.get(task.plan.root, task.shape.fields.len, child));
                    }
                    self.current_return_target = null;
                }
                if (task.plan.materialized) |target| {
                    const components = try self.allocator.alloc(LIR.LocalId, task.shape.fields.len);
                    defer self.allocator.free(components);
                    aggregates.fields.write(task.plan.root, components);
                    try self.readComponentsFromRecord(&task.plan, task.shape, target, components);
                    const operands = try self.result.store.addLocalSpan(components);
                    task.current = try self.result.store.addCFStmt(.{ .assign_struct = .{
                        .target = target,
                        .fields = operands,
                        .next = task.current,
                    } }, task.where.source());
                    if (task.plan.shares_components) {
                        for (components, task.shape.field_refcounted) |component, refcounted| {
                            if (refcounted) try aggregates.noteRead(component, task.current, operands);
                        }
                    }
                }
                frame.index = task.plan.values.len;
                frame.cursor = 1;
            },
            1 => {
                task.current = input.?;
                if (task.forwarding) |scope| self.leaveReturnForwarding(scope);
                task.forwarding = null;
            },
            else => {
                self.current_return_target = task.saved_return_target;
                task.restore = false;
                return .{ .ret = input.? };
            },
        }
        if (frame.index != 0) {
            frame.index -= 1;
            const field = task.plan.values[frame.index];
            task.forwarding = self.enterReturnForwarding(field.local);
            return .{ .call = exprTask(task.where, field.local, field.expr, task.shape.fields[field.index].ty, task.current) };
        }
        if (task.plan.base) |record_base| {
            var index = task.plan.seeds.len;
            while (index != 0) {
                index -= 1;
                const seed = task.plan.seeds[index];
                const forwarding = self.enterReturnForwarding(seed.target);
                defer self.leaveReturnForwarding(forwarding);
                task.current = try self.assignTypedRefRead(task.where, seed.target, seed.target_ty, seed.source_ty, self.localFieldLayout(record_base.local, seed.source_index), LIR.RefOp.field(record_base.local, seed.source_index), task.current);
            }
            frame.cursor = 2;
            return .{ .call = exprTask(task.where, record_base.local, record_base.expr, record_base.ty, task.current) };
        }
        self.current_return_target = task.saved_return_target;
        task.restore = false;
        return .{ .ret = task.current };
    }

    fn recursiveLetStart(self: *Lowerer, task: *RecursiveLetTask) Common.LowerError!LowerStep {
        const value_ty = try self.lowerPatTy(task.pat);
        const value = try self.addTemp(value_ty);
        task.slot = try self.reserveRecursiveLetSlot(recursiveLetLocal(&self.solved.lifted, task.pat), value_ty);
        const store = try self.storeRecursiveLetSlot(task.where, task.slot, value, task.next);
        return .{ .call = exprTask(task.where, value, task.value, value_ty, store) };
    }

    fn fnRefStep(
        self: *Lowerer,
        where: LowerSite,
        target: LIR.LocalId,
        expr_id: Lifted.ExprId,
        fn_id: Lifted.FnId,
        capture_operand_span: Lifted.Span(Lifted.CaptureOperand),
        ty: Type.TypeId,
        next: LIR.CFStmtId,
    ) Common.LowerError!LowerStep {
        const capture_operands = self.solved.lifted.captureOperandSpan(capture_operand_span);
        const fn_env = Instances.referenceEnv(self.solved, expr_id, fn_id, self.type_env);
        const captures = self.memberCapturesForExpr(expr_id, fn_id, fn_env);
        if (self.solved.lifted.typedLocalSpan(self.solved.lifted.getFn(fn_id).captures).len != capture_operands.len) {
            Common.invariant("function reference capture operand count differed from lifted function captures");
        }
        const fn_symbol = self.solved.instances.symbolOf(self.solved, fn_id, fn_env);
        const content = self.types.get(ty);
        if (content == .callable) {
            const variants = self.types.fnVariantSpan(content.callable);
            for (0..variants.len) |variant_index| {
                const variant = GuardedList.at(variants, variant_index);
                if (variant.source != fn_symbol) continue;
                return try self.finiteCallableValueStep(where, target, @intCast(variant_index), captures, capture_operands, variant.capture_ty.get(), next);
            }
            return Common.invariant("finite callable type did not contain referenced function");
        } else if (content == .erased_fn) {
            const variants = self.types.fnVariantSpan(content.erased_fn.members);
            for (0..variants.len) |variant_index| {
                const variant = GuardedList.at(variants, variant_index);
                if (variant.source != fn_symbol) continue;
                return try self.packedErasedFnStep(where, target, variant.target, captures, capture_operands, variant.capture_ty.get(), next);
            }
            return Common.invariant("erased callable type did not contain referenced function");
        } else {
            return Common.invariant("function value lowered to non-callable direct Lambda Mono type");
        }
    }

    fn finiteCallableValueStep(
        self: *Lowerer,
        where: LowerSite,
        callable_target: LIR.LocalId,
        variant_index: u32,
        captures: CaptureSpanId,
        capture_operands: anytype,
        capture_ty: ?Type.TypeId,
        callable_next: LIR.CFStmtId,
    ) Common.LowerError!LowerStep {
        var target = callable_target;
        var next = callable_next;
        while (self.boxBackingLayoutForDirectConstruction(target)) |backing_layout| {
            const backing_local = try self.addLocalForLayout(backing_layout);
            next = try self.assignBoxBoundary(where, target, backing_local, backing_layout, next);
            target = backing_local;
        }

        if (capture_ty) |payload_ty| {
            if (self.captureSpan(captures).len != capture_operands.len) {
                Common.invariant("finite callable capture operand count differed from lifted function captures");
            }
            const payload = try self.addTemp(payload_ty);
            if (self.isZstLocal(target) and !self.isZstLocal(payload)) {
                Common.invariant("zero-sized callable layout had a non-zero-sized payload");
            }
            const assign = if (self.isZstLocal(target))
                try self.assignZst(where, target, next)
            else
                try self.result.store.addCFStmt(.{ .assign_tag = .{
                    .target = target,
                    .variant_index = variant_index,
                    .discriminant = variant_index,
                    .payload = payload,
                    .next = next,
                } }, where.source());
            return .{ .tail = try self.captureRecordTask(where, payload, captures, capture_operands, payload_ty, assign) };
        }
        if (capture_operands.len != 0) Common.invariant("finite callable without capture payload carried capture operands");
        if (self.isZstLocal(target)) return .{ .ret = try self.assignZst(where, target, next) };
        return .{ .ret = try self.result.store.addCFStmt(.{ .assign_tag = .{
            .target = target,
            .variant_index = variant_index,
            .discriminant = variant_index,
            .payload = null,
            .next = next,
        } }, where.source()) };
    }

    fn packedErasedFnStep(
        self: *Lowerer,
        where: LowerSite,
        target: LIR.LocalId,
        fn_id: Type.FnId,
        captures: CaptureSpanId,
        capture_operands: anytype,
        capture_ty: ?Type.TypeId,
        next: LIR.CFStmtId,
    ) Common.LowerError!LowerStep {
        if (self.captureSpan(captures).len != capture_operands.len) {
            Common.invariant("erased callable capture operand count differed from lifted function captures");
        }
        const ty = capture_ty orelse {
            if (capture_operands.len != 0) Common.invariant("erased callable without capture payload carried capture operands");
            return .{ .ret = try self.staticCallableRead(where.source(), target, fn_id, next) };
        };
        const capture = try self.addTemp(ty);
        const capture_layout = self.result.store.getLocal(capture).layout_idx;
        const reuse = try self.erasedCallableReuseForPack(target, capture_layout);
        const assign = try self.result.store.addCFStmt(.{ .assign_packed_erased_fn = .{
            .target = target,
            .data = try self.result.store.addStmtRow(LIR.PackedErasedFnData, .{
                .proc = try self.markReachableFn(fn_id),
                .capture = .of(capture),
                .capture_layout = .of(capture_layout),
                .on_drop = self.erasedCallableOnDrop(capture_layout),
                .on_copy = self.erasedCallableOnDrop(capture_layout).copyCallback(),
                .frozen_capture_layout = .of(try self.frozenCaptureLayout(capture_layout)),
                .reuse = .of(reuse),
            }),
            .next = next,
        } }, where.source());
        return .{ .tail = try self.captureRecordTask(where, capture, captures, capture_operands, ty, assign) };
    }

    /// Read the capture-free erased callable of `fn_id` into `target`: static,
    /// immortal data, never a fresh allocation (design.md "Function Values").
    fn staticCallableRead(
        self: *Lowerer,
        origin: LIR.StmtOrigin,
        target: LIR.LocalId,
        fn_id: Type.FnId,
        next: LIR.CFStmtId,
    ) Common.LowerError!LIR.CFStmtId {
        const slot = try self.staticCallableSlot(try self.markReachableFn(fn_id), self.result.store.getLocal(target).layout_idx);
        return try self.result.store.addCFStmt(.{ .assign_literal = .{
            .target = target,
            .value = .{ .static_data = .{ .id = slot } },
            .next = next,
        } }, origin);
    }

    /// The static-data slot holding the capture-free erased callable of
    /// `proc`, at erased-callable layout `layout_idx`. Every read of one
    /// procedure's callable in the program shares one slot.
    fn staticCallableSlot(self: *Lowerer, proc: LIR.LirProcSpecId, layout_idx: layout.Idx) Common.LowerError!LIR.StaticDataId {
        if (self.worker_callback) {
            const slot = self.static_callable_map.get(proc) orelse
                self.missingWorkerPreparation("Solved-LIR worker referenced an unprepared static callable");
            if (builtin.mode == .debug and self.result.static_data_values.items[@backingInt(slot)].layout_idx != layout_idx) {
                Common.invariant("a static callable was read at a layout other than its slot's");
            }
            return slot;
        }
        const gop = try self.static_callable_map.getOrPut(proc);
        if (gop.found_existing) {
            if (builtin.mode == .debug and self.result.static_data_values.items[@backingInt(gop.value_ptr.*)].layout_idx != layout_idx) {
                Common.invariant("a static callable was read at a layout other than its slot's");
            }
            return gop.value_ptr.*;
        }
        if (builtin.mode == .debug and self.result.layouts.getLayout(layout_idx).tag != .erased_callable) {
            Common.invariant("a static callable's slot was not of erased-callable layout");
        }
        const slot: LIR.StaticDataId = @fromBackingInt(@intCast(self.result.static_data_values.items.len));
        try self.result.static_data_values.append(self.allocator, .{
            .initializer = .none,
            .layout_idx = layout_idx,
            .callable = .some(proc),
        });
        gop.value_ptr.* = slot;
        return slot;
    }

    /// A chain building the capture record `target` from its capture
    /// operands, in ascending CaptureId order.
    fn captureRecordTask(
        self: *Lowerer,
        where: LowerSite,
        target: LIR.LocalId,
        capture_span: CaptureSpanId,
        capture_operands: anytype,
        capture_ty: Type.TypeId,
        next: LIR.CFStmtId,
    ) Common.LowerError!LowerTask {
        const captures = self.captureSpan(capture_span);
        const capture_content = self.types.get(capture_ty);
        if (capture_content != .capture_record) Common.invariant("callable capture payload was not a capture record");
        const fields = self.types.captureFieldSpan(capture_content.capture_record);
        if (captures.len != fields.len) Common.invariant("callable capture payload arity differed from captured locals");
        if (captures.len != capture_operands.len) {
            Common.invariant("function reference capture operand count differed from lifted function captures");
        }

        const field_locals = try self.allocator.alloc(LIR.LocalId, captures.len);
        defer self.allocator.free(field_locals);
        const field_storage_tys = try self.allocator.alloc(Type.TypeId, captures.len);
        defer self.allocator.free(field_storage_tys);

        const target_is_zst = self.isZstLocal(target);
        // Member captures, capture-record fields, and keyed operands are all in
        // ascending CaptureId order, so the join is an exact indexed walk.
        for (0..captures.len) |i| {
            const capture = GuardedList.at(captures, i);
            const field = GuardedList.at(fields, i);
            const operand = GuardedList.at(capture_operands, i);
            if (capture.capture_id != field.capture_id) {
                Common.invariant("callable capture payload fields differed from captured locals");
            }
            const capture_id = capture.capture_id.get() orelse Common.invariant("member capture had no CaptureId");
            if (operand.id != capture_id) Common.invariant("capture operand CaptureId did not match its member capture slot");
            field_storage_tys[i] = field.storage_ty;
            if (target_is_zst) {
                field_locals[i] = try self.addTemp(field.storage_ty);
                continue;
            }
            const field_layout = self.localFieldLayout(target, @intCast(i));
            field_locals[i] = try self.addLocalForLayout(field_layout);
            try self.local_types.put(field_locals[i], field.storage_ty);
        }

        const current = if (target_is_zst)
            try self.assignZst(where, target, next)
        else
            try self.result.store.addCFStmt(.{ .assign_struct = .{
                .target = target,
                .fields = try self.result.store.addLocalSpan(field_locals),
                .next = next,
            } }, where.source());
        const items = try self.allocator.alloc(ChainItem, captures.len);
        for (items, 0..) |*item, position| {
            const i = captures.len - 1 - position;
            item.* = .{ .expr = .{ .target = field_locals[i], .expr = GuardedList.at(capture_operands, i).value, .ty = field_storage_tys[i] } };
        }
        return .{ .chain = .{ .where = where, .items = items, .current = current } };
    }

    fn directCallStep(
        self: *Lowerer,
        where: LowerSite,
        target: LIR.LocalId,
        result_ty: Type.TypeId,
        expr_id: Lifted.ExprId,
        callee: Lifted.FnId,
        call: @FieldType(Lifted.ExprData, "call_proc"),
        next: LIR.CFStmtId,
    ) Common.LowerError!LowerStep {
        const lifted = self.liftedView();
        const args = lifted.exprSpan(call.args);
        const capture_operands = lifted.captureOperandSpan(call.captures);
        return .{ .tail = .{ .direct_call = .{
            .where = where,
            .target = target,
            .result_ty = result_ty,
            .callee = callee,
            .callee_env = Instances.referenceEnv(self.solved, expr_id, callee, self.type_env),
            .args = args,
            .capture_operands = capture_operands,
            .is_cold = call.is_cold,
            .demand_shaped = call.demand_shaped,
            .next = next,
        } } };
    }

    fn stepDirectCall(self: *Lowerer, frame: *LowerFrame, task: *DirectCallTask, input: ?LIR.CFStmtId) Common.LowerError!LowerStep {
        if (frame.cursor == 1) {
            const call = input.?;
            return .{ .tail = try self.captureRecordTask(task.where, task.capture_local, task.captures, task.capture_operands, task.capture_ty, call) };
        }
        const callee = task.callee;
        const callee_is_hosted = switch (self.solved.lifted.getFn(callee).body) {
            .roc => false,
            .hosted => true,
        };
        const return_reuse = if (!callee_is_hosted and
            try self.erasedResultDemand(task.result_ty) == .single_slot and
            self.current_return_target == task.target)
            self.currentErasedReturnReuse()
        else
            ErasedReturnReuse.none;
        task.target_fn = switch (return_reuse) {
            .none => try self.ensureOwnFnSpec(callee, task.callee_env, .finite),
            .erased_callable => |capture_ty| try self.ensureOwnFnSpecWithErasedReturnReuse(callee, task.callee_env, capture_ty),
        };
        task.captures = try self.capturesForFn(callee, task.callee_env);
        const capture_items = self.captureSpan(task.captures);
        const args = task.args;
        if (capture_items.len == 0) {
            if (task.capture_operands.len != 0) Common.invariant("direct call carried capture operands for a capture-free callee");
            return .{ .tail = .{ .known_call = .{
                .where = task.where,
                .target = task.target,
                .result_ty = task.result_ty,
                .callee = task.target_fn,
                .args = args,
                .capture_arg = null,
                .is_cold = task.is_cold,
                .demand_shaped = task.demand_shaped,
                .next = task.next,
            } } };
        }
        if (task.demand_shaped) Common.invariant("a demand-shaped call targeted a capturing procedure");
        if (capture_items.len != task.capture_operands.len) Common.invariant("direct call capture operand count differed from callee capture count");
        if (!task.is_cold and return_reuse == .none) {
            if (try self.inlineBodyForKnownCall(task.target_fn, task.where.owner) != null) {
                const capture_values = try self.allocator.alloc(Lifted.ExprId, capture_items.len);
                errdefer self.allocator.free(capture_values);
                for (capture_items, task.capture_operands, capture_values) |capture, operand, *value| {
                    const capture_id = capture.capture_id.get() orelse Common.invariant("member capture had no CaptureId");
                    if (operand.id != capture_id) Common.invariant("capture operand CaptureId did not match its member capture slot");
                    value.* = operand.value;
                }
                return .{ .tail = .{ .known_call = .{
                    .where = task.where,
                    .target = task.target,
                    .result_ty = task.result_ty,
                    .callee = task.target_fn,
                    .args = args,
                    .capture_arg = null,
                    .is_cold = false,
                    .next = task.next,
                    .capture_values = capture_values,
                } } };
            }
        }
        task.capture_ty = self.fn_entries.items[@backingInt(task.target_fn)].spec.capture_ty.get() orelse
            Common.invariant("capturing direct call target had no capture record type");
        task.capture_local = try self.addTemp(task.capture_ty);
        var plain_captures = true;
        for (task.capture_operands) |operand| {
            if (!self.operandIsPlainLocalRead(operand.value)) plain_captures = false;
        }
        if (plain_captures) {
            return .{ .tail = .{ .known_call = .{
                .where = task.where,
                .target = task.target,
                .result_ty = task.result_ty,
                .callee = task.target_fn,
                .args = args,
                .capture_arg = task.capture_local,
                .is_cold = task.is_cold,
                .next = task.next,
                .capture_record = .{ .captures = task.captures, .operands = task.capture_operands, .ty = task.capture_ty },
            } } };
        }
        frame.cursor = 1;
        return .{ .call = .{ .known_call = .{
            .where = task.where,
            .target = task.target,
            .result_ty = task.result_ty,
            .callee = task.target_fn,
            .args = args,
            .capture_arg = task.capture_local,
            .is_cold = task.is_cold,
            .next = task.next,
        } } };
    }

    /// A demand-shaped call's layouts agree with its callee's: each argument's
    /// layout is accepted at its parameter's, and the result's layout is the
    /// callee's (design.md "Specialization By Demand"). A layout
    /// representative commits exactly the layout of the type it stands for,
    /// so this checks that agreement at every shaped call.
    fn requireDemandShapedCallLayouts(self: *Lowerer, callee: Type.FnId, arg_tys: []const Type.TypeId, result_ty: Type.TypeId) Common.LowerError!void {
        const param_tys = try self.lowerFnSpecArgTypes(callee);
        defer self.allocator.free(param_tys);
        if (param_tys.len != arg_tys.len) Common.invariant("a demand-shaped call's arity differed from its callee's");
        for (arg_tys, param_tys) |arg_ty, param_ty| {
            const arg_layout = try self.layoutOfType(arg_ty);
            const param_layout = try self.layoutOfType(param_ty);
            if (!try self.result.layouts.acceptsAtHoles(self.allocator, arg_layout, param_layout) and !try self.layoutsEquivalent(arg_layout, param_layout)) {
                Common.invariantFmt("a demand-shaped call's argument layout {d} ({s}) was not accepted by its callee's parameter layout {d} ({s})", .{
                    @backingInt(arg_layout),
                    @tagName(self.result.layouts.getLayout(arg_layout).tag),
                    @backingInt(param_layout),
                    @tagName(self.result.layouts.getLayout(param_layout).tag),
                });
            }
        }
        const callee_ret_layout = try self.layoutOfType(self.fn_entries.items[@backingInt(callee)].ret);
        const result_layout = try self.layoutOfType(result_ty);
        if (callee_ret_layout != result_layout and !try self.layoutsEquivalent(callee_ret_layout, result_layout)) {
            Common.invariant("a demand-shaped call's result layout differed from its callee's");
        }
    }

    fn stepKnownCall(self: *Lowerer, frame: *LowerFrame, task: *KnownCallTask, input: ?LIR.CFStmtId) Common.LowerError!LowerStep {
        // Cursor 2: the capture record is built, and the arguments are
        // lowered ahead of it. Cursor 1: the inlined body is lowered, and the
        // arguments it did not bind to caller locals are lowered ahead of it.
        if (frame.cursor != 0) return .{ .tail = try self.knownCallOperandChain(task, input.?) };
        const callee = task.callee;
        const where = task.where;
        const target = task.target;
        const capture_count = task.capture_values.len;
        if (builtin.mode == .debug and task.prelowered.len != 0) {
            if (task.prelowered.len != task.args.len) Common.invariant("a call's pre-lowered argument count differed from its argument count");
            if (task.demand_shaped or capture_count != 0) Common.invariant("a call with pre-lowered arguments was demand-shaped or carried capture values");
        }
        if (task.demand_shaped) {
            // The arguments keep the call's own types; the callee's parameters
            // accept their layouts at its holes.
            task.arg_tys = try self.allocator.alloc(Type.TypeId, task.args.len);
            for (task.args, task.arg_tys) |arg, *ty| ty.* = try self.lowerExprTy(arg);
            task.lowered = try self.lowerExprsToTempsAtTypes(task.args, task.arg_tys);
            if (@import("builtin").mode == .debug) try self.requireDemandShapedCallLayouts(callee, task.arg_tys, task.result_ty);
        } else if (capture_count == 0) {
            task.arg_tys = try self.lowerFnSpecArgTypes(callee);
            if (task.prelowered.len == 0) {
                task.lowered = try self.lowerExprsToTempsAtTypes(task.args, task.arg_tys);
            } else {
                task.lowered = try self.lowerExprsToTempsAtTypesReusing(task.args, task.arg_tys, task.prelowered);
                const substitutions = &self.lane_scratch.inline_substitutions;
                task.substituted_start = substitutions.items.len;
                try substitutions.ensureUnusedCapacity(self.allocator, task.prelowered.len);
                for (task.prelowered) |prelowered| substitutions.appendAssumeCapacity(prelowered != null);
            }
        } else {
            const arg_tys = try self.lowerFnSpecArgTypes(callee);
            defer self.allocator.free(arg_tys);
            const capture_fields = self.capturedFieldsOfSpec(callee);
            if (capture_fields.len != capture_count) Common.invariant("inlined call capture value count differed from callee capture count");
            task.arg_tys = try self.allocator.alloc(Type.TypeId, capture_count + arg_tys.len);
            for (task.arg_tys[0..capture_count], 0..) |*ty, i| ty.* = GuardedList.at(capture_fields, i).ty;
            @memcpy(task.arg_tys[capture_count..], arg_tys);
            const values = try self.allocator.alloc(Lifted.ExprId, capture_count + task.args.len);
            defer self.allocator.free(values);
            @memcpy(values[0..capture_count], task.capture_values);
            @memcpy(values[capture_count..], task.args);
            task.lowered = try self.lowerExprsToTempsAtTypes(values, task.arg_tys);
        }
        const lowered = task.lowered.?;

        const callee_ret_ty = self.fn_entries.items[@backingInt(callee)].ret;
        const callee_ret_layout = try self.layoutOfType(callee_ret_ty);
        const target_layout = self.result.store.getLocal(target).layout_idx;
        const call_target = if (target_layout == callee_ret_layout)
            target
        else
            try self.addTemp(callee_ret_ty);
        const after_call = if (call_target == target)
            task.next
        else
            try self.assignTypedBoundary(where, target, task.result_ty, call_target, callee_ret_ty, task.next);

        const callee_spec = self.fn_entries.items[@backingInt(callee)].spec;
        const has_return_reuse = callee_spec.return_reuse.enabled();
        // Destination-specialized helpers carry an explicit hidden ownership
        // input. The ordinary inline path has no representation for that
        // input, so preserve the specialized call boundary until inlining can
        // model destination demand directly.
        if (task.capture_arg == null and !task.is_cold and !has_return_reuse) {
            if (try self.inlineBodyForKnownCall(callee, task.where.owner)) |body_expr| {
                // An argument that reads a caller local at the parameter's
                // exact type binds the inlined parameter to that local
                // itself. A snapshot temp would be a second name bound before
                // the body's branches, so a caller that keeps the local on
                // one outcome would retain it across every other outcome's
                // consuming use.
                const substitutions = &self.lane_scratch.inline_substitutions;
                if (task.substituted_start == null) {
                    task.substituted_start = substitutions.items.len;
                    try substitutions.appendNTimes(self.allocator, false, lowered.ids.len);
                }
                const substituted = substitutions.items[task.substituted_start.?..][0..lowered.ids.len];
                for (lowered.exprs, task.arg_tys, substituted, 0..) |arg_expr, arg_ty, *bound, i| {
                    if (bound.*) continue;
                    const source = try self.inlineArgumentLocal(arg_expr, arg_ty, lowered.ids[i], call_target) orelse continue;
                    bound.* = true;
                    lowered.ids[i] = source;
                }
                const capture_locals = lowered.ids[0..capture_count];
                const arg_locals = lowered.ids[capture_count..];
                frame.cursor = 1;
                return .{ .call = .{ .inline_call = .{
                    .where = where,
                    .target = call_target,
                    .callee = callee,
                    .arg_locals = arg_locals,
                    .capture_locals = capture_locals,
                    .body_expr = body_expr,
                    .next = after_call,
                } } };
            }
        }
        if (capture_count != 0) Common.invariant("a call with capture values was not inlined");

        const extra_arg_count = @as(usize, @intFromBool(task.capture_arg != null)) +
            @as(usize, @intFromBool(has_return_reuse));
        const call_args = if (extra_arg_count > 0) blk: {
            const values = try self.allocator.alloc(LIR.LocalId, lowered.ids.len + extra_arg_count);
            errdefer self.allocator.free(values);
            @memcpy(values[0..lowered.ids.len], lowered.ids);
            var index = lowered.ids.len;
            if (task.capture_arg) |capture_local| {
                values[index] = capture_local;
                index += 1;
            }
            if (has_return_reuse) {
                values[index] = self.current_erased_reuse orelse
                    Common.invariant("destination-specialized direct call lacked a current erased return destination");
            }
            break :blk values;
        } else lowered.ids;
        defer if (extra_arg_count > 0) self.allocator.free(call_args);
        const current = try self.result.store.addCFStmt(.{ .assign_call = .{
            .target = call_target,
            .proc = try self.markReachableFn(callee),
            .args = try self.result.store.addLocalSpan(call_args),
            .extra = try self.result.store.addOptionalStmtRow(LIR.CallExtra, .{
                .is_cold = task.is_cold,
            }),
            .next = after_call,
        } }, where.source());
        if (task.capture_record) |record| {
            const capture_local = task.capture_arg orelse Common.invariant("a call that builds its capture record had no capture argument");
            frame.cursor = 2;
            return .{ .call = try self.captureRecordTask(where, capture_local, record.captures, record.operands, record.ty, current) };
        }
        return .{ .tail = try self.knownCallOperandChain(task, current) };
    }

    /// The chain lowering a known call's arguments ahead of `next`, skipping
    /// the positions it does not lower (`KnownCallTask.substituted_start`).
    fn knownCallOperandChain(self: *Lowerer, task: *const KnownCallTask, next: LIR.CFStmtId) Common.LowerError!LowerTask {
        const lowered = task.lowered.?;
        const substituted: ?[]const bool = if (task.substituted_start) |start|
            self.lane_scratch.inline_substitutions.items[start..][0..lowered.ids.len]
        else
            null;
        return try self.operandChainSkipping(task.where, lowered, task.arg_tys, substituted, null, next);
    }

    fn stepInlineCall(self: *Lowerer, frame: *LowerFrame, task: *InlineCallTask, input: ?LIR.CFStmtId) Common.LowerError!LowerStep {
        if (frame.cursor == 1) {
            self.restoreInlineCallArgs(task);
            self.type_env = task.saved_env;
            const done = task.done orelse return .{ .ret = input.? };
            self.inline_return = task.saved_inline_return;
            self.leaveValueJoin(&task.consumer_pushed);
            return .{ .ret = try self.declareValueJoin(task.where, done, task.target, task.next, input.?) };
        }
        const spec = self.fn_specs.items[@backingInt(task.callee)];
        if (spec.abi != .finite) Common.invariant("attempted to inline a non-finite function spec");
        const callee_spec_fn = self.solved.instances.specFn(spec.source, spec.env);
        if (builtin.mode == .debug) switch (self.inline_plan.kind(callee_spec_fn)) {
            .single_use, .source_single_use => try self.lane_scratch.noteSingleUseInlined(callee_spec_fn),
            .none, .wrapper => {},
        };

        const source_fn = self.solved.lifted.getFn(spec.source);
        const fn_content = self.solved.types.get(spec.solved_fn_ty.ty);
        if (fn_content != .func) Common.invariant("direct Lambda Mono function table contains a non-function type");
        const func = fn_content.func;
        const solved_args = self.solved_types.span(func.args);
        const lifted_args = self.solved.lifted.typedLocalSpan(source_fn.args);
        if (solved_args.len != lifted_args.len) Common.invariant("direct Lambda Mono function arity changed after Lambda Solved");
        if (task.arg_locals.len != lifted_args.len) Common.invariant("inline call argument count differed from function arity");
        const captures = self.captureSpan(spec.captures);
        if (task.capture_locals.len != captures.len) Common.invariant("inline call capture count differed from function captures");

        const saved = try self.lane_scratch.acquireBindings();
        saved.swap(self);
        task.saved = saved;
        for (0..lifted_args.len) |i| {
            try self.local_map.put(GuardedList.at(lifted_args, i).local, task.arg_locals[i]);
        }
        for (0..captures.len) |i| {
            try self.local_map.put(GuardedList.at(captures, i).local, task.capture_locals[i]);
        }

        // The callee body's lifted inline scopes are rebased under the known
        // call's scope, whose call site is this call.
        var callee_parent = task.where;
        callee_parent.outer = try self.addKnownCallInlineScope(task.where, spec.source, source_fn);
        callee_parent.owner = callee_spec_fn;
        // The callee's body reads its types under the callee's instance.
        task.saved_env = self.type_env;
        self.type_env = spec.env;
        frame.cursor = 1;
        if (!self.inline_plan.bodyReturns(callee_spec_fn)) {
            return .{ .call = exprTask(callee_parent, task.target, task.body_expr, null, task.next) };
        }

        // Every `return` in the body, and the body's own result, arrive at
        // one join in front of the call's continuation.
        const ret_ty = self.fn_entries.items[@backingInt(task.callee)].ret;
        self.noteErasedOwnerAmbiguous(task.target);
        const done = self.valueJoinFor(task.next, task.target);
        task.done = done;
        task.consumer_pushed = try self.enterValueJoin(done, task.target);
        task.saved_inline_return = self.inline_return;
        self.inline_return = .{
            .target = task.target,
            .ty = ret_ty,
            .done = done,
            .forwards_return = self.current_return_target == task.target,
            .repeatable_depth = self.return_forwarding_repeatable_depth,
        };
        return .{ .call = try self.valueBranchTask(callee_parent, task.target, task.body_expr, ret_ty, true, done, task.next) };
    }

    /// No binding created while emitting the callee escapes its body.
    fn restoreInlineCallArgs(self: *Lowerer, task: *InlineCallTask) void {
        const saved = task.saved orelse return;
        saved.swap(self);
        self.lane_scratch.releaseBindings(saved);
        task.saved = null;
    }

    /// The capture record fields of a capturing specialization, in capture
    /// order.
    fn capturedFieldsOfSpec(self: *const Lowerer, fn_id: Type.FnId) @TypeOf(self.types.captureFieldSpan(undefined)) {
        const capture_ty = self.fn_specs.items[@backingInt(fn_id)].capture_ty.get() orelse
            Common.invariant("capturing specialization had no capture record type");
        const content = self.types.get(capture_ty);
        if (content != .capture_record) Common.invariant("function capture argument was not a capture record");
        return self.types.captureFieldSpan(content.capture_record);
    }

    fn valueCallStep(
        self: *Lowerer,
        where: LowerSite,
        target: LIR.LocalId,
        result_ty: Type.TypeId,
        callee_expr: Lifted.ExprId,
        arg_span: Lifted.Span(Lifted.ExprId),
        next: LIR.CFStmtId,
    ) Common.LowerError!LowerStep {
        const callee_ty = try self.lowerExprContextTy(callee_expr);
        const content = self.types.get(callee_ty);
        if (self.lambda_set_export) |sets| try self.recordLambdaSet(sets, callee_expr, content);
        if (content == .callable) {
            self.noteErasedOwnerAmbiguous(target);
            // Branch lowering can lower argument types that append more variants to
            // self.types, so keep this iteration independent of the store backing.
            const variants = try GuardedList.dupe(self.allocator, Type.FnVariant, self.types.fnVariantSpan(content.callable));
            const args = self.liftedView().exprSpan(arg_span);
            return .{ .tail = .{ .callable_call = .{
                .where = where,
                .target = target,
                .result_ty = result_ty,
                .callee_expr = callee_expr,
                .callee_ty = callee_ty,
                .variants = variants,
                .args = args,
                .next = next,
            } } };
        } else if (content == .erased_fn) {
            return try self.erasedValueCallStep(where, target, result_ty, callee_expr, callee_ty, self.solved.lifted.exprSpan(arg_span), next);
        } else {
            return Common.invariant("value call callee had no callable direct Lambda Mono representation");
        }
    }

    fn recordLambdaSet(self: *Lowerer, sets: *IrExport.LambdaSetExport, callee_expr: Lifted.ExprId, content: Type.Content) Common.LowerError!void {
        if (content == .callable) {
            const variants = self.types.fnVariantSpan(content.callable);
            const members = try self.allocator.alloc(Lifted.FnId, variants.len);
            defer self.allocator.free(members);
            for (members, 0..) |*member, index| {
                member.* = self.fn_specs.items[@backingInt(GuardedList.at(variants, index).target)].source;
            }
            try sets.recordFinite(callee_expr, members);
        } else if (content == .erased_fn) {
            try sets.recordErased(callee_expr);
        }
    }

    fn erasedValueCallStep(
        self: *Lowerer,
        where: LowerSite,
        target: LIR.LocalId,
        result_ty: Type.TypeId,
        callee_expr: Lifted.ExprId,
        callee_ty: Type.TypeId,
        arg_exprs: anytype,
        next: LIR.CFStmtId,
    ) Common.LowerError!LowerStep {
        // The erased ABI is the function type the callee's callable was
        // erased from, which may differ from the type the call site views the
        // callee through. Arguments convert to the ABI's argument types, and
        // the ABI's result converts to the call's result type, at explicit
        // typed boundaries.
        const view_fn_ty = self.callable_source_fn_map.get(callee_ty) orelse
            Common.invariant("erased value call lacked source function type");
        const abi_fn_ty = self.erasedAbiFn(view_fn_ty);
        const arg_tys = try self.lowerSolvedFnArgTypes(abi_fn_ty);
        defer self.allocator.free(arg_tys);

        const args = try self.lowerExprsToTempsAtTypes(arg_exprs, arg_tys);
        defer args.deinit(self.allocator);
        const callee = try self.addTemp(callee_ty);
        const abi_ret_ty = try self.lowerSolvedFnRetType(abi_fn_ty);
        const abi_ret_layout = try self.layoutOfType(abi_ret_ty);
        const target_layout = self.result.store.getLocal(target).layout_idx;
        const call_target = if (abi_ret_ty == result_ty and target_layout == abi_ret_layout)
            target
        else
            try self.addTemp(abi_ret_ty);
        const after_call = if (call_target == target)
            next
        else
            try self.assignTypedBoundary(where, target, result_ty, call_target, abi_ret_ty, next);
        const call_stmt = try self.result.store.addCFStmt(.{ .assign_call_erased = .{
            .target = call_target,
            .data = try self.result.store.addStmtRow(LIR.ErasedCallData, .{
                .closure = callee,
                .args = try self.result.store.addLocalSpan(args.ids),
                .arg_plan = try self.erasedCallArgsPlan(args.ids),
                .reuse_source = .some(callee),
                .result_reuse = try self.erasedResultDemand(abi_ret_ty) == .single_slot,
            }),
            .next = after_call,
        } }, where.source());
        try self.erased_call_owner_uses.append(self.allocator, .{
            .stmt = call_stmt,
            .closure = callee,
        });
        return .{ .tail = try self.operandChain(where, args, arg_tys, .{ .expr = .{ .target = callee, .expr = callee_expr, .ty = callee_ty } }, call_stmt) };
    }

    fn stepCallableCall(self: *Lowerer, frame: *LowerFrame, task: *CallableCallTask, input: ?LIR.CFStmtId) Common.LowerError!LowerStep {
        switch (frame.cursor) {
            0 => {
                task.callee = try self.addTemp(task.callee_ty);
                task.done = self.valueJoinFor(task.next, task.target);
                task.bodies = try self.allocator.alloc(LIR.CFStmtId, task.variants.len);
                if (task.variants.len > 1) try self.prelowerCallableCallArgs(task);
                frame.index = task.variants.len;
                frame.cursor = 1;
            },
            1 => task.bodies[frame.index] = input.?,
            else => return .{ .ret = try self.declareValueJoin(task.where, task.done, task.target, task.next, input.?) },
        }
        if (frame.index > 0) {
            frame.index -= 1;
            const variant = task.variants[frame.index];
            const variant_index: layout.VariantIndex = @intCast(frame.index);
            // Each variant's call is a branch delivering through the call's
            // value join, or returning when the call's continuation returns.
            const branch = try self.valueDeliveryWrite(task.where, task.target, task.result_ty, task.done);
            return .{ .call = try self.callableVariantCallTask(task.where, branch.target, task.result_ty, task.callee, variant, variant_index, task.args, task.prelowered, branch.next) };
        }
        frame.cursor = 2;
        const dispatch = try self.callableVariantDispatch(task.where, task.callee, task.bodies);
        // The callee is evaluated first, then each argument that is not a
        // local read or a literal, left to right, into its temp ahead of the
        // dispatch, so every variant's call reads the same values.
        var items: std.ArrayList(ChainItem) = .empty;
        errdefer items.deinit(self.allocator);
        var i = task.prelowered.len;
        while (i > 0) {
            i -= 1;
            const temp = task.prelowered[i] orelse continue;
            try items.append(self.allocator, .{ .expr = .{ .target = temp, .expr = task.args[i], .ty = task.arg_tys[i] } });
        }
        try items.append(self.allocator, .{ .expr = .{ .target = task.callee, .expr = task.callee_expr, .ty = task.callee_ty } });
        return .{ .call = try self.chainTask(task.where, &items, dispatch) };
    }

    /// A call through a callable with several variants evaluates each
    /// argument that is not a local read or a literal once, ahead of the
    /// variant dispatch, rather than in every variant's branch: an argument
    /// lowered in each branch would define its locals, and lower any body
    /// inlined in it, once per variant. A local read or a literal binds
    /// nothing and inlines nothing, so each variant's call lowers it next to
    /// the call; when every argument is one, the dispatch directly follows
    /// the callee's producer, where tag-case fusion selects each variant's
    /// call from the edge that builds the callee.
    ///
    /// Every variant's target is specialized at the callable's own function
    /// type (`MembersTask.solved_fn_ty`), so the variants share their
    /// parameter types, and each argument's temp has the type every
    /// variant's call takes it at.
    fn prelowerCallableCallArgs(self: *Lowerer, task: *CallableCallTask) Common.LowerError!void {
        task.arg_tys = try self.lowerFnSpecArgTypes(task.variants[0].target);
        if (task.arg_tys.len != task.args.len) Common.invariant("a value call's argument count differed from its callee's arity");
        if (builtin.mode == .debug) {
            for (task.variants[1..]) |variant| {
                const variant_arg_tys = try self.lowerFnSpecArgTypes(variant.target);
                defer self.allocator.free(variant_arg_tys);
                if (!std.mem.eql(Type.TypeId, variant_arg_tys, task.arg_tys)) {
                    Common.invariant("the variants of one callable had different parameter types");
                }
            }
        }
        task.prelowered = try self.allocator.alloc(?LIR.LocalId, task.args.len);
        for (task.args, task.arg_tys, task.prelowered) |arg, ty, *temp| {
            temp.* = if (self.operandIsLocalOrLiteral(arg)) null else try self.addTemp(ty);
        }
    }

    /// Whether an operand is a local read or a literal, either possibly
    /// wrapped in nominal types, whose lowering binds no local of the
    /// program and inlines no body.
    fn operandIsLocalOrLiteral(self: *const Lowerer, expr_id: Lifted.ExprId) bool {
        var current = expr_id;
        while (true) switch (self.solved.lifted.getExpr(current).data) {
            .nominal => |backing| current = backing,
            .local, .unit, .int_lit, .frac_f32_lit, .frac_f64_lit, .dec_lit, .str_lit, .bytes_lit => return true,
            .@"unreachable",
            .static_data_candidate,
            .comptime_value,
            .typed_boundary,
            .row_widen,
            .list,
            .tuple,
            .record,
            .record_update,
            .tag,
            .let_,
            .lambda,
            .def_ref,
            .fn_def,
            .fn_ref,
            .call_value,
            .call_proc,
            .low_level,
            .field_access,
            .tuple_access,
            .structural_eq,
            .structural_hash,
            .match_,
            .if_,
            .uninitialized,
            .uninitialized_payload,
            .if_initialized_payload,
            .try_sequence,
            .try_record_sequence,
            .block,
            .loop_,
            .break_,
            .continue_,
            .join_point,
            .jump,
            .return_,
            .crash,
            .checked_error,
            .comptime_exhaustiveness_failed,
            .dbg,
            .expect_err,
            .expect,
            .literal_rejected,
            => return false,
        };
    }

    /// One multiway switch selecting the call of the callee's variant: the
    /// variant's discriminant is its index.
    fn callableVariantDispatch(
        self: *Lowerer,
        where: LowerSite,
        callee: LIR.LocalId,
        bodies: []const LIR.CFStmtId,
    ) Common.LowerError!LIR.CFStmtId {
        // A callable with no variants can never exist, so its call is never
        // reached.
        if (bodies.len == 0) return try self.result.store.addCFStmt(.{ .runtime_error = {} }, where.glue());
        // A ZST or one-variant callable holds its only variant: there is
        // nothing to test.
        if (self.isZstLocal(callee)) {
            if (bodies.len != 1) Common.invariant("zero-sized callable had several variants");
            return bodies[0];
        }
        const callee_layout = self.result.layouts.getLayout(self.result.store.getLocal(callee).layout_idx);
        if (callee_layout.tag == .tag_union and self.result.layouts.getTagUnionInfo(callee_layout).variants.len == 1) {
            if (bodies.len != 1) Common.invariant("one-variant callable layout had several variants");
            return bodies[0];
        }
        const branches = try self.allocator.alloc(LIR.CFSwitchBranch, bodies.len);
        defer self.allocator.free(branches);
        for (branches, bodies, 0..) |*branch, body, variant_index| {
            branch.* = .{ .value = variant_index, .body = body };
        }
        const disc_local = try self.addLocalForLayout(.u32);
        const switch_stmt = try self.result.store.addCFStmt(.{ .switch_stmt = .{
            .cond = disc_local,
            .branches = try self.result.store.addCFSwitchBranches(branches),
            .default_branch = try self.result.store.addCFStmt(.{ .runtime_error = {} }, where.glue()),
            .continuation = null,
        } }, where.glue());
        return try self.addAssignRef(where.glue(), disc_local, LIR.RefOp.discriminant(callee), switch_stmt);
    }

    /// The call of one callable variant: a known call of its target, with
    /// the variant's capture payload read from the callee first.
    fn callableVariantCallTask(
        self: *Lowerer,
        where: LowerSite,
        target: LIR.LocalId,
        result_ty: Type.TypeId,
        callee: LIR.LocalId,
        variant: Type.FnVariant,
        variant_index: layout.VariantIndex,
        arg_exprs: []const Lifted.ExprId,
        prelowered: []const ?LIR.LocalId,
        next: LIR.CFStmtId,
    ) Common.LowerError!LowerTask {
        var call = KnownCallTask{
            .where = where,
            .target = target,
            .result_ty = result_ty,
            .callee = variant.target,
            .args = arg_exprs,
            .capture_arg = null,
            .is_cold = false,
            .next = next,
            .prelowered = prelowered,
        };
        if (variant.capture_ty != .none) {
            const callee_layout = self.result.store.getLocal(callee).layout_idx;
            // A zero-sized callable is its sole member's zero-sized capture.
            // Use the already evaluated callee, not another empty local.
            if (callee_layout == .zst) {
                call.capture_arg = callee;
                return .{ .known_call = call };
            }
            const payload = try self.addLocalForLayout(self.tagUnionPayloadLayout(callee_layout, variant_index));
            call.capture_arg = payload;
            return .{ .callable_variant = .{
                .where = where,
                .callee = callee,
                .variant_index = variant_index,
                .payload = payload,
                .call = call,
            } };
        }
        return .{ .known_call = call };
    }

    fn lowLevelStep(self: *Lowerer, where: LowerSite, target: LIR.LocalId, op: can.CIR.Expr.LowLevel, span: Lifted.Span(Lifted.ExprId), next: LIR.CFStmtId) Common.LowerError!LowerStep {
        var runtime_span = span;
        runtime_span.len -= op.typeOnlyOperands();
        const args = self.solved.lifted.exprSpan(runtime_span);
        if (op == .crash) {
            if (args.len != 1) Common.invariant("crash low-level operation received the wrong number of arguments");
            const lowered = try self.lowerExprsToTemps(args);
            defer lowered.deinit(self.allocator);
            const crash_stmt = try self.result.store.addCFStmt(.{ .crash = .{
                .msg = .{ .local = lowered.ids[0] },
            } }, where.source());
            return .{ .tail = try self.operandChain(where, lowered, null, null, crash_stmt) };
        }
        if (op == .dict_pseudo_seed and self.dict_seed_mode == .comptime_zero) {
            if (args.len != 0) Common.invariant("Dict seed low-level operation received arguments");
            return .{ .ret = try self.result.store.addCFStmt(.{ .assign_literal = .{
                .target = target,
                .value = .{ .i64_literal = .{
                    .value = 0,
                    .layout_idx = self.result.store.getLocal(target).layout_idx,
                } },
                .next = next,
            } }, where.source()) };
        }
        if (op == .box_box or op == .box_unbox) {
            if (args.len != 1) Common.invariant("Box low-level operation reached LIR lowering with the wrong arity");
            const arg = GuardedList.at(args, 0);
            const source_ty = try self.lowerExprTy(arg);
            const source = try self.addTemp(source_ty);
            const source_layout = self.result.store.getLocal(source).layout_idx;
            const saved_return_target = self.current_return_target;
            if (saved_return_target == target and op == .box_box) {
                self.current_return_target = source;
            }
            const assign = self.assignBoxBoundary(where, target, source, source_layout, next) catch |err| {
                self.current_return_target = saved_return_target;
                return err;
            };
            return .{ .tail = .{ .scoped = .{
                .saved_return_target = saved_return_target,
                .child = .{ .parent = where, .target = source, .expr = arg, .ty = null, .next = assign },
            } } };
        }
        if (op == .list_prefetched) {
            // The result is the list itself, so it is an alias of the
            // argument; the hint is a separate statement that borrows it.
            if (args.len != 2) Common.invariant("list_prefetched reached LIR lowering with the wrong arity");
            const lowered = try self.lowerExprsToTemps(args);
            defer lowered.deinit(self.allocator);
            const alias = try self.assignExisting(where, target, .local(lowered.ids[0]), next);
            const hint = try self.result.store.addCFStmt(.{ .assign_low_level = .{
                .target = try self.addLocalForLayout(.zst),
                .op = .list_prefetch,
                .rc_effect = try self.result.store.addRcEffect(LIR.LowLevel.list_prefetch.rcEffect()),
                .args = try self.result.store.addLocalSpan(lowered.ids),
                .next = alias,
            } }, where.source());
            return .{ .tail = try self.operandChain(where, lowered, null, null, hint) };
        }
        if (op == .list_map_can_reuse) {
            var map_output_elem: ?layout.Idx = null;
            const interchangeable = try self.listMapLayoutsInterchangeable(self.solved.lifted.exprSpan(span), &map_output_elem);
            if (!interchangeable.get(.u32) and !interchangeable.get(.u64)) {
                // Reuse is statically impossible (or disabled) on every
                // width, so the runtime uniqueness check never needs to
                // run. The op's arguments are pure local reads, so dropping
                // them is safe.
                return .{ .ret = try self.result.store.addCFStmt(.{ .assign_literal = .{
                    .target = target,
                    .value = .{ .i64_literal = .{
                        .value = 0,
                        .layout_idx = self.result.store.getLocal(target).layout_idx,
                    } },
                    .next = next,
                } }, where.source()) };
            }
            // Reuse is possible on at least one width; carry the per-width
            // bits so codegen forces a constant 0 on any width where the
            // layouts are not interchangeable.
            const lowered = try self.lowerExprsToTemps(args);
            defer lowered.deinit(self.allocator);
            const current = try self.result.store.addCFStmt(.{ .assign_low_level = .{
                .target = target,
                .op = op,
                .rc_effect = try self.result.store.addRcEffect(op.rcEffect()),
                .args = try self.result.store.addLocalSpan(lowered.ids),
                .extra = try self.result.store.addOptionalStmtRow(LIR.LowLevelExtra, .{
                    .interchangeable = interchangeable,
                    .map_output_elem = .of(map_output_elem),
                }),
                .next = next,
            } }, where.source());
            return .{ .tail = try self.operandChain(where, lowered, null, null, current) };
        }
        const lowered = try self.lowerExprsToTemps(args);
        defer lowered.deinit(self.allocator);
        const lowered_op = if (lowered.ids.len > 0)
            CheckedArithmetic.lowerOp(op, self.result.store.getLocal(lowered.ids[0]).layout_idx)
        else
            op;
        const current = try self.result.store.addCFStmt(.{ .assign_low_level = .{
            .target = target,
            .op = lowered_op,
            .rc_effect = try self.result.store.addRcEffect(lowered_op.rcEffect()),
            .args = try self.result.store.addLocalSpan(lowered.ids),
            .next = next,
        } }, where.source());
        return .{ .tail = try self.operandChain(where, lowered, null, null, current) };
    }

    fn fieldAccessStep(
        self: *Lowerer,
        where: LowerSite,
        target: LIR.LocalId,
        receiver: Lifted.ExprId,
        segments_span: Lifted.Span(Lifted.FieldAccessSegment),
        next: LIR.CFStmtId,
    ) Common.LowerError!LowerStep {
        const segments = self.solved.lifted.fieldAccessSegmentSpan(segments_span);
        if (segments.len == 0) Common.invariant("field access path had no segments");

        const receiver_ty = try self.lowerExprContextTy(receiver);
        var source_ty = receiver_ty;
        var first_segment: usize = 0;
        var component: ?LIR.LocalId = null;
        var component_refcounted = false;
        const receiver_data = self.solved.lifted.getExpr(receiver).data;
        if (receiver_data == .local) {
            if (self.aggregate_bindings) |aggregates| {
                if (aggregates.bindings.get(receiver_data.local)) |id| {
                    const plan = aggregates.plans.items[id];
                    if (plan.ty == receiver_ty) {
                        const shape = aggregates.shapes.get(plan.ty).?;
                        const field = shape.indices.get(GuardedList.at(segments, 0).field).?;
                        component = aggregates.fields.get(plan.root, shape.fields.len, field);
                        component_refcounted = shape.field_refcounted[field];
                        source_ty = shape.fields[field].ty;
                        first_segment = 1;
                    }
                }
            }
        }
        const receiver_local = component orelse try self.addTemp(receiver_ty);
        if (first_segment == segments.len) {
            try self.noteReturnForwardingLocal(target, receiver_local);
            const target_ty = self.typeOfLocalOr(target, source_ty);
            if (!component_refcounted) {
                return .{ .ret = try self.assignTypedBoundary(where, target, target_ty, receiver_local, source_ty, next) };
            }
            // Equal layouts take the component as it is; any other target
            // converts a copy of it, so that one statement reads it.
            const component_layout = self.result.store.localLayout(receiver_local);
            const read = if (self.result.store.localLayout(target) == component_layout)
                try self.assignTypedBoundary(where, target, target_ty, receiver_local, source_ty, next)
            else converted: {
                const value = try self.addLocalForLayout(component_layout);
                try self.local_types.put(value, source_ty);
                const convert = try self.assignTypedBoundary(where, target, target_ty, value, source_ty, next);
                break :converted try self.addAssignRef(where.source(), value, LIR.RefOp.local(receiver_local), convert);
            };
            try self.aggregate_bindings.?.noteRead(receiver_local, read, .empty());
            return .{ .ret = read };
        }

        const FieldRead = struct {
            target: LIR.LocalId,
            target_ty: Type.TypeId,
            source: LIR.LocalId,
            source_ty: Type.TypeId,
            source_field_index: u32,
            storage_layout: ?layout.Idx,
        };
        const reads = try self.allocator.alloc(FieldRead, segments.len - first_segment);
        defer self.allocator.free(reads);

        var logical_source_ty = source_ty;
        var source_local = receiver_local;
        for (first_segment..segments.len) |index| {
            const segment = GuardedList.at(segments, index);
            const target_field_index = self.recordFieldIndex(logical_source_ty, segment.field);
            const target_fields = self.recordFields(logical_source_ty);
            const target_field_ty = GuardedList.at(target_fields, @intCast(target_field_index)).ty;
            const destination = if (index + 1 == segments.len)
                target
            else
                try self.addTemp(target_field_ty);

            const storage_source_ty = self.storageTypeOfLocalOr(source_local, logical_source_ty);
            const source_field_index = self.recordFieldIndex(storage_source_ty, segment.field);
            const source_fields = self.recordFields(storage_source_ty);
            const source_field_ty = GuardedList.at(source_fields, @intCast(source_field_index)).ty;
            reads[index - first_segment] = .{
                .target = destination,
                .target_ty = target_field_ty,
                .source = source_local,
                .source_ty = source_field_ty,
                .source_field_index = source_field_index,
                .storage_layout = if (self.isZstLocal(destination))
                    null
                else
                    self.localFieldLayout(source_local, source_field_index),
            };

            source_local = destination;
            logical_source_ty = target_field_ty;
        }

        var current = next;
        var index = reads.len;
        while (index > 0) {
            index -= 1;
            const read = reads[index];
            current = if (read.storage_layout) |storage_layout|
                try self.assignTypedRefRead(
                    where,
                    read.target,
                    read.target_ty,
                    read.source_ty,
                    storage_layout,
                    LIR.RefOp.field(read.source, read.source_field_index),
                    current,
                )
            else
                try self.assignZst(where, read.target, current);
        }
        if (component) |source| {
            // The outermost read is the only one of the component itself; a
            // zero-sized field is written without reading it.
            if (component_refcounted and reads[0].storage_layout != null) {
                try self.aggregate_bindings.?.noteRead(source, current, .empty());
            }
            return .{ .ret = current };
        }
        return .{ .tail = exprTask(where, receiver_local, receiver, receiver_ty, current) };
    }

    fn tupleAccessStep(self: *Lowerer, where: LowerSite, target: LIR.LocalId, tuple: Lifted.ExprId, elem_index: u32, next: LIR.CFStmtId) Common.LowerError!LowerStep {
        const tuple_ty = try self.lowerExprContextTy(tuple);
        const tuple_local = try self.addTemp(tuple_ty);
        const field_index: u32 = @intCast(elem_index);
        const target_item_tys = self.tupleItemTypes(tuple_ty);
        const source_item_tys = self.tupleItemTypes(self.storageTypeOfLocalOr(tuple_local, tuple_ty));
        if (self.isZstLocal(target)) {
            return .{ .tail = exprTask(where, tuple_local, tuple, tuple_ty, try self.assignZst(where, target, next)) };
        }
        const assign = try self.assignTypedRefRead(
            where,
            target,
            GuardedList.at(target_item_tys, elem_index),
            GuardedList.at(source_item_tys, elem_index),
            self.localFieldLayout(tuple_local, field_index),
            LIR.RefOp.field(tuple_local, field_index),
            next,
        );
        return .{ .tail = exprTask(where, tuple_local, tuple, tuple_ty, assign) };
    }

    fn matchStep(
        self: *Lowerer,
        where: LowerSite,
        target: LIR.LocalId,
        result_ty: Type.TypeId,
        scrutinee: Lifted.ExprId,
        branches_span: Lifted.Span(Lifted.Branch),
        comptime_site: ?Lifted.ComptimeSiteId,
        next: LIR.CFStmtId,
    ) Common.LowerError!LowerStep {
        // A match on a layout-resolved low-level (`list_map_can_reuse`,
        // `list_item_size_at_most`) whose answer is known here keeps only the
        // branch that answer selects, so the other branch never reaches LIR
        // and its functions are never demanded. Each fold is recorded as
        // explicit data; the debug Lambda Mono materializer replays the
        // recorded resolutions instead of recomputing them (it runs before
        // layout selection and has no layout store), so the two derivations
        // demand the same set of functions.
        if (self.solved.lifted.layoutResolvedMatch(scrutinee, branches_span)) |site| {
            const args = self.solved.lifted.exprSpan(site.call_args);
            const answer: ?u8 = switch (site.op) {
                .list_map_can_reuse => blk: {
                    // Reuse possible on at least one width keeps the match, so
                    // each backend can decide per the width it is building.
                    const interchangeable = try self.listMapLayoutsInterchangeable(args, null);
                    break :blk if (!interchangeable.get(.u32) and !interchangeable.get(.u64)) 0 else null;
                },
                .list_item_size_at_most => blk: {
                    const answers = (try self.listItemSizeAtMost(args)) orelse break :blk null;
                    break :blk if (answers.get(.u32) == answers.get(.u64)) @intFromBool(answers.get(.u64)) else null;
                },
            };
            if (answer) |value| {
                if (self.solved.lifted.branchForAnswer(branches_span, value)) |body| {
                    if (builtin.mode == .debug) {
                        try self.folded_map_matches.append(self.allocator, .{
                            .scrutinee = scrutinee,
                            .body = body,
                            .answer = value,
                        });
                    }
                    return .{ .tail = exprTask(where, target, body, result_ty, next) };
                }
            }
        }
        self.noteErasedOwnerAmbiguous(target);
        const scrutinee_ty = try self.lowerExprContextTy(scrutinee);
        const scrutinee_local = try self.addTemp(scrutinee_ty);
        const branches = try GuardedList.dupe(self.allocator, Lifted.Branch, self.solved.lifted.branchSpan(branches_span));
        defer self.allocator.free(branches);
        const done = self.valueJoinFor(next, target);
        var joined = false;
        for (branches) |branch| {
            if (try self.exprDiverges(branch.body)) continue;
            joined = true;
            break;
        }

        // Lower the match through the shared decision-tree compiler
        // (src/postcheck/match_tree.zig): one multiway test per tested
        // occurrence, one discriminant/length/field read per position, and
        // branch bodies lowered exactly once.
        const arena_state = try self.lane_scratch.acquireArena();
        errdefer self.lane_scratch.releaseArena(arena_state);
        const arena = arena_state.allocator();

        const shapes = try arena.create(MatchTreeCtx.ShapeInterner);
        shapes.* = .{ .map = .init(arena) };
        var ctx = MatchTreeCtx{
            .l = self,
            .where = where,
            .arena = arena,
            .target = target,
            .result_ty = result_ty,
            .comptime_site = comptime_site,
            .shapes = shapes,
        };

        const MT = match_tree.Compiler(MatchTreeCtx);
        const mt_branches = try arena.alloc(MT.Branch, branches.len);
        for (branches, mt_branches, 0..) |branch, *out, i| {
            out.* = .{
                .pat = branch.pat,
                .bindings = branch.bindings,
                .guard = branch.guard.get(),
                .body = branch.body,
                .branch_index = @intCast(i),
            };
        }
        const built = try MT.build(arena, ctx, scrutinee_ty, mt_branches);
        const scrutinee_fields: []LIR.LocalId = if (try built.readsOnlyFields(arena))
            try self.structItemLocals(scrutinee, scrutinee_ty, scrutinee_local)
        else
            &.{};
        errdefer self.allocator.free(scrutinee_fields);
        ctx.scrutinee = scrutinee_local;
        ctx.scrutinee_fields = scrutinee_fields;
        const emitter = try MT.Emitter.begin(arena, ctx, built, scrutinee_local);
        const consumer_pushed = joined and try self.enterValueJoin(done, target);
        return .{ .tail = .{ .match_ = .{
            .where = where,
            .target = target,
            .result_ty = result_ty,
            .scrutinee = scrutinee,
            .next = next,
            .joined = joined,
            .scrutinee_ty = scrutinee_ty,
            .scrutinee_local = scrutinee_local,
            .scrutinee_fields = scrutinee_fields,
            .done = done,
            .consumer_pushed = consumer_pushed,
            .arena = arena_state,
            .emitter = emitter,
        } } };
    }

    /// Locals for the items of the tuple or record literal `expr`, typed and
    /// laid out as the fields of the struct `target` would hold, or none when
    /// `expr` is no such literal or `target` holds it in a box or not at all.
    /// The caller owns them.
    fn structItemLocals(self: *Lowerer, expr: Lifted.ExprId, ty: Type.TypeId, target: LIR.LocalId) Common.LowerError![]LIR.LocalId {
        const tys: []Type.TypeId = switch (self.solved.lifted.getExpr(expr).data) {
            .tuple => try GuardedList.dupe(self.allocator, Type.TypeId, self.tupleItemTypes(ty)),
            .record => tys: {
                const fields = (try self.recordShape(ty)).fields;
                const tys = try self.allocator.alloc(Type.TypeId, fields.len);
                for (fields, tys) |field, *field_ty| field_ty.* = field.ty;
                break :tys tys;
            },
            .local, .unit, .@"unreachable", .int_lit, .frac_f32_lit, .frac_f64_lit, .dec_lit, .str_lit, .bytes_lit, .static_data_candidate, .comptime_value, .typed_boundary, .row_widen, .list, .record_update, .tag, .nominal, .let_, .lambda, .def_ref, .fn_def, .fn_ref, .call_value, .call_proc, .low_level, .field_access, .tuple_access, .structural_eq, .structural_hash, .match_, .if_, .uninitialized, .uninitialized_payload, .if_initialized_payload, .try_sequence, .try_record_sequence, .block, .loop_, .break_, .continue_, .join_point, .jump, .return_, .crash, .checked_error, .comptime_exhaustiveness_failed, .dbg, .expect_err, .expect, .literal_rejected => return &.{},
        };
        defer self.allocator.free(tys);
        if (self.isZstLocal(target) or self.boxBackingLayoutForDirectConstruction(target) != null) return &.{};
        const locals = try self.allocator.alloc(LIR.LocalId, tys.len);
        errdefer self.allocator.free(locals);
        for (locals, tys, 0..) |*local, item_ty, index| {
            local.* = try self.addLocalForLayout(self.localFieldLayout(target, @intCast(index)));
            try self.local_types.put(local.*, item_ty);
        }
        return locals;
    }

    fn stepMatch(self: *Lowerer, frame: *LowerFrame, task: *MatchTask, input: ?LIR.CFStmtId) Common.LowerError!LowerStep {
        switch (frame.cursor) {
            // Emitting the decision tree; `input` answers its request.
            0 => switch (try task.emitter.advance(input)) {
                .request => |request| switch (request) {
                    .body => |body| return .{ .call = try self.valueBranchTask(task.where, task.target, body, task.result_ty, task.joined, task.done, task.next) },
                    .bindings => |bindings| {
                        const stmts = self.solved.lifted.stmtSpan(bindings.bindings);
                        const items = try self.allocator.alloc(ChainItem, stmts.len);
                        for (items, 0..) |*item, position| item.* = .{ .stmt = GuardedList.at(stmts, stmts.len - 1 - position) };
                        return .{ .call = .{ .chain = .{ .where = task.where, .items = items, .current = bindings.next } } };
                    },
                    .guard => |guard| return .{ .call = exprTask(task.where, guard.cond, guard.guard, null, guard.next) },
                    .literal_guard => Common.invariant("guarded literal pattern reached solved match lowering"),
                },
                .done => |branch_chain| {
                    if (task.arena) |arena| self.lane_scratch.releaseArena(arena);
                    task.arena = null;
                    self.leaveValueJoin(&task.consumer_pushed);
                    frame.cursor = 1;
                    if (task.scrutinee_fields.len != 0) {
                        var step = try self.stepExpr(.{ .parent = task.where, .target = task.scrutinee_local, .expr = task.scrutinee, .ty = task.scrutinee_ty, .next = branch_chain });
                        step.tail.struct_exprs.field_locals = task.scrutinee_fields;
                        task.scrutinee_fields = &.{};
                        return .{ .call = step.tail };
                    }
                    return .{ .call = exprTask(task.where, task.scrutinee_local, task.scrutinee, task.scrutinee_ty, branch_chain) };
                },
            },
            else => {
                if (!task.joined) return .{ .ret = input.? };
                return .{ .ret = try self.declareValueJoin(task.where, task.done, task.target, task.next, input.?) };
            },
        }
    }

    fn stepIf(self: *Lowerer, frame: *LowerFrame, task: *IfTask, input: ?LIR.CFStmtId) Common.LowerError!LowerStep {
        switch (frame.cursor) {
            0 => {
                self.noteErasedOwnerAmbiguous(task.target);
                task.done = self.valueJoinFor(task.next, task.target);
                const branches = self.solved.lifted.ifBranchSpan(task.branches);
                task.joined = !(try self.exprDiverges(task.final_else));
                var index: usize = 0;
                while (!task.joined and index < GuardedList.borrowLen(branches)) : (index += 1) {
                    task.joined = !(try self.exprDiverges(GuardedList.at(branches, index).body));
                }
                frame.index = GuardedList.borrowLen(branches);
                frame.cursor = 1;
                if (task.joined) task.consumer_pushed = try self.enterValueJoin(task.done, task.target);
                return .{ .call = try self.valueBranchTask(task.where, task.target, task.final_else, task.result_ty, task.joined, task.done, task.next) };
            },
            // A lowered branch body; lower its condition before the switch.
            2 => {
                task.body = input.?;
                const branch = GuardedList.at(self.solved.lifted.ifBranchSpan(task.branches), frame.index);
                const cond_local = try self.addTemp(try self.lowerExprTy(branch.cond));
                const switch_stmt = try self.boolSwitchNoContinuation(task.where, cond_local, task.body, task.current);
                frame.cursor = 1;
                return .{ .call = exprTask(task.where, cond_local, branch.cond, null, switch_stmt) };
            },
            else => task.current = input.?,
        }
        if (frame.index > 0) {
            frame.index -= 1;
            const branch = GuardedList.at(self.solved.lifted.ifBranchSpan(task.branches), frame.index);
            frame.cursor = 2;
            return .{ .call = try self.valueBranchTask(task.where, task.target, branch.body, task.result_ty, task.joined, task.done, task.next) };
        }
        self.leaveValueJoin(&task.consumer_pushed);
        if (!task.joined) return .{ .ret = task.current };
        return .{ .ret = try self.declareValueJoin(task.where, task.done, task.target, task.next, task.current) };
    }

    fn stepPayloadSwitch(self: *Lowerer, frame: *LowerFrame, task: *PayloadSwitchTask, input: ?LIR.CFStmtId) Common.LowerError!LowerStep {
        const payload_switch = task.payload_switch;
        const shared = payload_switch.initialized == payload_switch.uninitialized;
        switch (frame.cursor) {
            0 => {
                self.noteErasedOwnerAmbiguous(task.target);
                task.done = self.valueJoinFor(task.next, task.target);
                task.branch_done = try self.valueArrival(task.where, task.done, task.target);
                frame.cursor = 1;
                return .{ .call = exprTask(task.where, task.target, payload_switch.initialized, null, task.branch_done) };
            },
            1 => {
                task.initialized_body = input.?;
                if (!shared) {
                    frame.cursor = 2;
                    return .{ .call = exprTask(task.where, task.target, payload_switch.uninitialized, null, task.branch_done) };
                }
            },
            2 => {},
            else => return .{ .ret = try self.payloadSwitchJoin(task, input.?) },
        }
        const uninitialized_body = if (shared) task.initialized_body else input.?;
        const cond_data = self.solved.lifted.getExpr(payload_switch.cond);
        const cond_local = if (cond_data.data == .local)
            try self.localFor(cond_data.data.local)
        else
            try self.addTemp(try self.lowerExprTy(payload_switch.cond));
        const switch_stmt = try self.result.store.addCFStmt(.{ .switch_initialized_payload = .{
            .cond = cond_local,
            .cond_mask = payload_switch.cond_mask,
            .payload = try self.localFor(payload_switch.payload),
            .uninitialized_is_cold = payload_switch.uninitialized_is_cold,
            .initialized_branch = task.initialized_body,
            .uninitialized_branch = uninitialized_body,
        } }, task.where.glue());
        if (cond_data.data == .local) return .{ .ret = try self.payloadSwitchJoin(task, switch_stmt) };
        frame.cursor = 3;
        return .{ .call = exprTask(task.where, cond_local, payload_switch.cond, null, switch_stmt) };
    }

    fn payloadSwitchJoin(self: *Lowerer, task: *PayloadSwitchTask, remainder: LIR.CFStmtId) Common.LowerError!LIR.CFStmtId {
        return try self.declareValueJoin(task.where, task.done, task.target, task.next, remainder);
    }

    /// The Err branch of a Try sequence without a shared error target: the
    /// Err payload rewrapped in the output Try.
    fn tryErrRewrap(
        self: *Lowerer,
        where: LowerSite,
        target: LIR.LocalId,
        out_try_ty: Type.TypeId,
        input_try_local: LIR.LocalId,
        err_variant: layout.VariantIndex,
        out_err_variant: layout.VariantIndex,
        next: LIR.CFStmtId,
    ) Common.LowerError!LIR.CFStmtId {
        const out_backing_ty = self.runtimeBackingType(out_try_ty);
        const out_backing_layout = try self.layoutOfType(out_backing_ty);
        const out_backing_local = try self.addLocalForLayout(out_backing_layout);
        const boundary = try self.assignNominalBoundary(where, target, out_backing_local, out_backing_layout, next);

        const err_payload_layout = self.tagUnionPayloadLayout(self.result.store.getLocal(input_try_local).layout_idx, err_variant);
        const err_payload_local = try self.addLocalForLayout(err_payload_layout);
        const err_tag = if (self.isZstLocal(out_backing_local))
            try self.assignZst(where, out_backing_local, boundary)
        else
            try self.result.store.addCFStmt(.{ .assign_tag = .{
                .target = out_backing_local,
                .variant_index = out_err_variant,
                .discriminant = out_err_variant,
                .payload = err_payload_local,
                .next = boundary,
            } }, where.source());
        return if (self.isZstLocal(err_payload_local))
            err_tag
        else
            try self.addAssignRef(where.source(), err_payload_local, LIR.RefOp.tagPayloadStruct(input_try_local, err_variant, err_variant), err_tag);
    }

    fn stepTrySequence(self: *Lowerer, task: *TrySequenceTask, input: ?LIR.CFStmtId) Common.LowerError!LowerStep {
        const where = task.where;
        const sequence = task.sequence;
        const ok_body = input orelse {
            self.noteErasedOwnerAmbiguous(task.target);
            const input_try_ty = try self.lowerExprTy(sequence.try_expr);
            task.input_try_local = try self.addTemp(input_try_ty);

            task.ok_variant = self.tagIndexByText(input_try_ty, "Ok");
            task.err_variant = self.tagIndexByText(input_try_ty, "Err");
            task.out_err_variant = self.tagIndexByText(task.out_try_ty, "Err");
            return .{ .call = exprTask(where, task.target, sequence.ok_body, task.out_try_ty, task.next) };
        };
        const ok_payload_local = try self.localFor(sequence.ok_local);
        const ok_start = if (self.isZstLocal(ok_payload_local))
            try self.assignZst(where, ok_payload_local, ok_body)
        else
            try self.addAssignRef(where.source(), ok_payload_local, LIR.RefOp.tagPayloadStruct(task.input_try_local, task.ok_variant, task.ok_variant), ok_body);

        const err_start = if (sequence.err_target) |err_target|
            try self.lowerTryErrJump(where, task.input_try_local, task.err_variant, err_target)
        else
            try self.tryErrRewrap(where, task.target, task.out_try_ty, task.input_try_local, task.err_variant, task.out_err_variant, task.next);

        const switch_stmt = try self.discriminantSwitch(where, task.input_try_local, task.ok_variant, ok_start, err_start, sequence.err_is_cold);
        return .{ .tail = exprTask(where, task.input_try_local, sequence.try_expr, null, switch_stmt) };
    }

    fn stepTryRecordSequence(self: *Lowerer, task: *TryRecordSequenceTask, input: ?LIR.CFStmtId) Common.LowerError!LowerStep {
        const where = task.where;
        const sequence = task.sequence;
        var ok_start = input orelse {
            self.noteErasedOwnerAmbiguous(task.target);
            const input_try_ty = try self.lowerExprTy(sequence.try_expr);
            task.input_try_local = try self.addTemp(input_try_ty);

            task.ok_variant = self.tagIndexByText(input_try_ty, "Ok");
            task.err_variant = self.tagIndexByText(input_try_ty, "Err");
            task.out_err_variant = self.tagIndexByText(task.out_try_ty, "Err");
            task.ok_payload_ty = self.singleTagPayloadTypeByIndex(input_try_ty, task.ok_variant);
            return .{ .call = exprTask(where, task.target, sequence.ok_body, task.out_try_ty, task.next) };
        };
        ok_start = try self.bindTryRecordPayloadField(
            where,
            sequence.rest_local,
            task.input_try_local,
            task.ok_variant,
            task.ok_payload_ty,
            sequence.rest_field,
            ok_start,
        );
        ok_start = try self.bindTryRecordPayloadField(
            where,
            sequence.value_local,
            task.input_try_local,
            task.ok_variant,
            task.ok_payload_ty,
            sequence.value_field,
            ok_start,
        );

        const err_start = if (sequence.err_target) |err_target|
            try self.lowerTryErrJump(where, task.input_try_local, task.err_variant, err_target)
        else
            try self.tryErrRewrap(where, task.target, task.out_try_ty, task.input_try_local, task.err_variant, task.out_err_variant, task.next);

        const switch_stmt = try self.discriminantSwitch(where, task.input_try_local, task.ok_variant, ok_start, err_start, sequence.err_is_cold);
        return .{ .tail = exprTask(where, task.input_try_local, sequence.try_expr, null, switch_stmt) };
    }

    fn stepBlock(self: *Lowerer, frame: *LowerFrame, task: *BlockTask, input: ?LIR.CFStmtId) Common.LowerError!LowerStep {
        const stmts = self.solved.lifted.stmtSpan(task.stmts);
        if (frame.cursor == 0) {
            for (0..stmts.len) |index| {
                const stmt = self.solved.lifted.getStmt(GuardedList.at(stmts, index));
                if (stmt != .let_ or stmt.let_.recursive) continue;
                if (try self.planRecordBinding(stmt.let_.pat, stmt.let_.value)) |binding| {
                    try task.planned.append(self.allocator, binding);
                }
            }
            frame.index = stmts.len;
            frame.cursor = 1;
            if (self.solved.lifted.getExpr(task.final_expr).data == .@"unreachable") {
                if (stmts.len == 0) {
                    Common.invariant("unreachable block-final marker had no preceding terminating statement");
                }
                // Monotype emits this marker only after its checked, explicit
                // statement-termination relation has stopped the block. Its
                // block-final position is the capability to erase it; the
                // generic expression path rejects the marker.
                task.current = task.next;
            } else {
                return .{ .call = exprTask(task.where, task.target, task.final_expr, task.result_ty, task.next) };
            }
        } else {
            task.current = input.?;
        }
        if (frame.index > 0) {
            frame.index -= 1;
            return .{ .call = .{ .stmt = .{ .parent = task.where, .stmt = GuardedList.at(stmts, frame.index), .next = task.current } } };
        }
        var index = task.planned.items.len;
        while (index != 0) {
            index -= 1;
            self.restoreRecordBinding(task.planned.items[index]);
        }
        task.planned.clearRetainingCapacity();
        return .{ .ret = task.current };
    }

    fn stepStmt(self: *Lowerer, parent: LowerSite, stmt_id: Lifted.StmtId, next: LIR.CFStmtId) Common.LowerError!LowerStep {
        const where = try self.stmtSite(parent, stmt_id);
        return switch (self.solved.lifted.getStmt(stmt_id)) {
            .uninitialized => |pat_id| .{ .ret = try self.initUninitializedPattern(where, pat_id, next) },
            .let_ => |let_| blk: {
                if (let_.recursive) {
                    break :blk .{ .tail = .{ .recursive_let = .{ .where = where, .pat = let_.pat, .value = let_.value, .next = next } } };
                }
                const binding_pat = self.pat(let_.pat);
                if (binding_pat.data == .bind) {
                    break :blk .{ .tail = .{ .direct_bind = .{
                        .where = where,
                        .pat = let_.pat,
                        .local = binding_pat.data.bind,
                        .value = let_.value,
                        .next = next,
                    } } };
                }
                const value = try self.addTemp(try self.lowerExprTy(let_.value));
                const bind = try self.bindPatternOrCrash(where, let_.pat, value, next, let_.comptime_site.get());
                break :blk .{ .tail = exprTask(where, value, let_.value, null, bind) };
            },
            .expr => |expr_id| blk: {
                const temp = try self.addTemp(try self.lowerExprTy(expr_id));
                break :blk .{ .tail = exprTask(where, temp, expr_id, null, next) };
            },
            .expect => |expr_id| if (self.inline_expects == .omit) .{ .ret = next } else try self.expectStmtStep(where, expr_id, next),
            .dbg => |expr_id| blk: {
                const temp = try self.addTemp(try self.lowerExprTy(expr_id));
                const debug_stmt = try self.result.store.addCFStmt(.{ .debug = .{ .message = temp, .next = next } }, where.source());
                break :blk .{ .tail = exprTask(where, temp, expr_id, null, debug_stmt) };
            },
            .return_ => |ret| try self.returnStep(where, ret),
            .crash => |msg| .{ .ret = try self.result.store.addCFStmt(.{ .crash = .{
                .msg = .{ .literal = try self.result.store.insertString(self.stringLiteralText(msg)) },
            } }, where.source()) },
            .checked_error => |msg| .{ .ret = try self.result.store.addCFStmt(.{ .crash = .{
                .msg = .{ .literal = try self.result.store.insertString(self.stringLiteralText(msg)) },
                .checked_error = true,
            } }, where.source()) },
        };
    }

    fn returnStep(self: *Lowerer, where: LowerSite, ret: Mono.Return) Common.LowerError!LowerStep {
        if (self.inline_return) |destination| {
            const saved_return_target = self.current_return_target;
            self.current_return_target = if (destination.forwards_return and
                self.return_forwarding_repeatable_depth == destination.repeatable_depth)
                destination.target
            else
                null;
            const delivered = try self.valueDeliveryTask(where, destination.target, ret.value, destination.ty, destination.done);
            return .{ .tail = .{ .scoped = .{
                .saved_return_target = saved_return_target,
                .child = delivered.expr,
            } } };
        }
        const ret_ty = self.current_ret_ty orelse Common.invariant("return expression reached LIR lowering outside a function");
        const ret_local = try self.addTemp(ret_ty);
        const ret_stmt = try self.result.store.addCFStmt(.{ .ret = .{ .value = ret_local } }, where.source());
        const saved_return_target = self.current_return_target;
        self.current_return_target = if (self.return_forwarding_repeatable_depth == 0) ret_local else null;
        return .{ .tail = .{ .scoped = .{
            .saved_return_target = saved_return_target,
            .child = .{ .parent = where, .target = ret_local, .expr = ret.value, .ty = ret_ty, .next = ret_stmt },
        } } };
    }

    fn stepLoop(self: *Lowerer, frame: *LowerFrame, task: *LoopTask, input: ?LIR.CFStmtId) Common.LowerError!LowerStep {
        switch (frame.cursor) {
            0 => {
                self.noteErasedOwnerAmbiguous(task.target);
                task.saved_return_target = self.current_return_target;
                self.current_return_target = null;
                self.return_forwarding_repeatable_depth += 1;
                task.entered = true;
                const params = self.solved.lifted.typedLocalSpan(task.params);
                const initial_values = self.solved.lifted.exprSpan(task.initial_values);
                if (params.len != initial_values.len) Common.invariant("Lambda Mono loop parameter count differs from initial value count");

                const param_locals = try self.allocator.alloc(LIR.LocalId, params.len);
                defer self.allocator.free(param_locals);
                task.param_tys = try self.allocator.alloc(Type.TypeId, params.len);
                for (0..params.len) |i| {
                    const param = GuardedList.at(params, i);
                    task.param_tys[i] = try self.lowerLocalTy(param.local);
                    param_locals[i] = try self.bindLocalForTyped(param.local, task.param_tys[i]);
                }
                task.param_span = try self.result.store.addLocalSpan(param_locals);
                for (0..params.len) |index| {
                    const param = GuardedList.at(params, index);
                    const slot = try self.active_loop_params.getOrPut(param.local);
                    if (slot.found_existing) Common.invariant("one local was active as two loop parameters");
                    slot.value_ptr.* = .{ .local = param_locals[index], .ty = task.param_tys[index] };
                    task.active_param_count += 1;
                }
                var maybe_uninitialized_params: std.ArrayList(LIR.LocalId) = .empty;
                defer maybe_uninitialized_params.deinit(self.allocator);
                var maybe_uninitialized_conditions: std.ArrayList(LIR.LocalId) = .empty;
                defer maybe_uninitialized_conditions.deinit(self.allocator);
                var maybe_uninitialized_condition_masks: std.ArrayList(u64) = .empty;
                defer maybe_uninitialized_condition_masks.deinit(self.allocator);
                for (0..initial_values.len) |i| {
                    const initial = GuardedList.at(initial_values, i);
                    const param_local = param_locals[i];
                    const initial_data = self.solved.lifted.getExpr(initial).data;
                    if (initial_data == .uninitialized_payload) {
                        const payload = initial_data.uninitialized_payload;
                        try maybe_uninitialized_params.append(self.allocator, param_local);
                        try maybe_uninitialized_conditions.append(self.allocator, try self.localFor(payload.condition));
                        try maybe_uninitialized_condition_masks.append(self.allocator, payload.mask);
                    }
                }
                task.maybe_uninitialized_span = try self.result.store.addLocalSpan(maybe_uninitialized_params.items);
                task.maybe_uninitialized_conditions_span = try self.result.store.addLocalSpan(maybe_uninitialized_conditions.items);
                task.maybe_uninitialized_condition_masks_span = try self.result.store.addU64Span(maybe_uninitialized_condition_masks.items);
                task.join_id = self.freshJoinPointId();

                try self.loop_stack.append(self.allocator, .{
                    .join_id = task.join_id,
                    .params = task.param_span,
                    .param_tys = task.param_tys,
                    .result_target = task.target,
                    .result_ty = task.result_ty,
                    .after_loop = task.next,
                });
                task.loop_pushed = true;
                frame.cursor = 1;
                return .{ .call = exprTask(task.where, task.target, task.body, task.result_ty, task.next) };
            },
            1 => {
                task.body_stmt = input.?;
                const initial_values = self.solved.lifted.exprSpan(task.initial_values);
                const jump_args = try self.lowerExprsToJoinTempsAtTypes(task.param_span, task.param_tys, initial_values);
                defer jump_args.deinit(self.allocator);
                var initial_jump = try self.result.store.addCFStmt(.{ .jump = .{
                    .target = task.join_id,
                } }, task.where.glue());
                initial_jump = try self.prependJoinParamInitializers(task.where, task.param_span, jump_args.ids, initial_jump);
                var items: std.ArrayList(ChainItem) = .empty;
                errdefer items.deinit(self.allocator);
                try self.appendJoinArgItems(&items, jump_args, task.param_tys);
                frame.cursor = 2;
                return .{ .call = try self.chainTask(task.where, &items, initial_jump) };
            },
            else => {
                const stmt = try self.result.store.addCFStmt(.{ .join = .{
                    .id = task.join_id,
                    .params = task.param_span,
                    .body = task.body_stmt,
                    .remainder = input.?,
                    .extra = try self.result.store.addOptionalStmtRow(LIR.JoinExtra, .{
                        .maybe_uninitialized_params = task.maybe_uninitialized_span,
                        .maybe_uninitialized_conditions = task.maybe_uninitialized_conditions_span,
                        .maybe_uninitialized_condition_masks = task.maybe_uninitialized_condition_masks_span,
                    }),
                } }, task.where.glue());
                self.leaveLoop(task);
                return .{ .ret = stmt };
            },
        }
    }

    /// Remove the loop's lowerer state. Idempotent.
    fn leaveLoop(self: *Lowerer, task: *LoopTask) void {
        if (task.loop_pushed) _ = self.loop_stack.pop();
        task.loop_pushed = false;
        const params = self.solved.lifted.typedLocalSpan(task.params);
        for (0..task.active_param_count) |index| {
            _ = self.active_loop_params.remove(GuardedList.at(params, index).local);
        }
        task.active_param_count = 0;
        if (task.entered) {
            self.return_forwarding_repeatable_depth -= 1;
            self.current_return_target = task.saved_return_target;
        }
        task.entered = false;
        self.allocator.free(task.param_tys);
        task.param_tys = &.{};
    }

    fn continueStep(self: *Lowerer, where: LowerSite, values_span: Lifted.Span(Lifted.ExprId)) Common.LowerError!LowerStep {
        const loop = self.currentLoop();
        const values = self.solved.lifted.exprSpan(values_span);
        if (self.result.store.getLocalSpan(loop.params).len != values.len) {
            Common.invariant("continue value count differed from loop parameter count during direct LIR lowering");
        }
        const locals = try self.lowerExprsToJoinTempsAtTypes(loop.params, loop.param_tys, values);
        defer locals.deinit(self.allocator);
        var jump = try self.result.store.addCFStmt(.{ .jump = .{
            .target = loop.join_id,
        } }, where.glue());
        jump = try self.prependJoinParamInitializers(where, loop.params, locals.ids, jump);
        var items: std.ArrayList(ChainItem) = .empty;
        errdefer items.deinit(self.allocator);
        try self.appendJoinArgItems(&items, locals, loop.param_tys);
        return .{ .tail = try self.chainTask(where, &items, jump) };
    }

    fn stepJoinPoint(self: *Lowerer, frame: *LowerFrame, task: *JoinPointTask, input: ?LIR.CFStmtId) Common.LowerError!LowerStep {
        switch (frame.cursor) {
            0 => {
                const join_point = task.join_point;
                self.noteErasedOwnerAmbiguous(task.target);
                task.saved_return_target = self.current_return_target;
                self.current_return_target = null;
                self.return_forwarding_repeatable_depth += 1;
                task.entered = true;
                const params = self.solved.lifted.typedLocalSpan(join_point.params);
                const param_locals = try self.allocator.alloc(LIR.LocalId, params.len);
                defer self.allocator.free(param_locals);
                task.param_tys = try self.allocator.alloc(Type.TypeId, params.len);
                for (0..params.len) |index| {
                    const param = GuardedList.at(params, index);
                    task.param_tys[index] = try self.lowerLocalTy(param.local);
                    param_locals[index] = try self.bindLocalForTyped(param.local, task.param_tys[index]);
                }

                task.param_span = try self.result.store.addLocalSpan(param_locals);
                const retained = self.solved.lifted.typedLocalSpan(join_point.retained);
                var retained_locals: std.ArrayList(LIR.LocalId) = .empty;
                defer retained_locals.deinit(self.allocator);
                var maybe_uninitialized_retained: std.ArrayList(LIR.LocalId) = .empty;
                defer maybe_uninitialized_retained.deinit(self.allocator);
                var maybe_uninitialized_conditions: std.ArrayList(LIR.LocalId) = .empty;
                defer maybe_uninitialized_conditions.deinit(self.allocator);
                var maybe_uninitialized_condition_masks: std.ArrayList(u64) = .empty;
                defer maybe_uninitialized_condition_masks.deinit(self.allocator);
                for (0..retained.len) |index| {
                    const retained_local = GuardedList.at(retained, index);
                    const has_lexical_binding = self.local_map.contains(retained_local.local) or
                        self.typed_local_map.contains(.{
                            .local = retained_local.local,
                            .ty = try self.lowerLocalTy(retained_local.local),
                        }) or
                        (try self.mappedLocalForMatchingLocal(retained_local.local)) != null;
                    // A captured value is borrowed from its capture storage rather than
                    // owned by an independent local in this procedure. Its operational
                    // reads keep that storage live; materializing a retained local here
                    // would create an uninitialized alias with no lexical producer.
                    if (!has_lexical_binding and try self.captureBindingForLocal(retained_local.local) != null) continue;
                    const lir_local = try self.localFor(retained_local.local);
                    try retained_locals.append(self.allocator, lir_local);
                    if (self.payload_conditions.get(retained_local.local)) |payload| {
                        try maybe_uninitialized_retained.append(self.allocator, lir_local);
                        try maybe_uninitialized_conditions.append(self.allocator, try self.localFor(payload.condition));
                        try maybe_uninitialized_condition_masks.append(self.allocator, payload.mask);
                    }
                }
                task.retained_span = try self.result.store.addLocalSpan(retained_locals.items);
                task.maybe_uninitialized_span = try self.result.store.addLocalSpan(maybe_uninitialized_retained.items);
                task.maybe_uninitialized_conditions_span = try self.result.store.addLocalSpan(maybe_uninitialized_conditions.items);
                task.maybe_uninitialized_condition_masks_span = try self.result.store.addU64Span(maybe_uninitialized_condition_masks.items);
                task.lir_join_id = self.freshJoinPointId();
                try self.join_stack.append(self.allocator, .{
                    .source_id = join_point.id,
                    .join_id = task.lir_join_id,
                    .params = task.param_span,
                    .param_tys = task.param_tys,
                });
                task.join_pushed = true;
                frame.cursor = 1;
                if (!(try self.exprDiverges(join_point.body)) or !(try self.exprDiverges(join_point.remainder))) {
                    const consumer = self.valueJoinFor(task.next, task.target);
                    task.consumer = consumer;
                    task.consumer_pushed = try self.enterValueJoin(consumer, task.target);
                }
                return .{ .call = try self.joinPointArrivalTask(task, join_point.body) };
            },
            1 => {
                task.body_stmt = input.?;
                frame.cursor = 2;
                const entered = &self.join_stack.items[self.join_stack.items.len - 1];
                if (entered.join_id != task.lir_join_id) Common.invariant("a join point's remainder began with another join innermost");
                entered.in_remainder = true;
                return .{ .call = try self.joinPointArrivalTask(task, task.join_point.remainder) };
            },
            else => {
                const stmt = try self.result.store.addCFStmt(.{ .join = .{
                    .id = task.lir_join_id,
                    .params = task.param_span,
                    .body = task.body_stmt,
                    .remainder = input.?,
                    .extra = try self.result.store.addOptionalStmtRow(LIR.JoinExtra, .{
                        .maybe_uninitialized_params = task.maybe_uninitialized_span,
                        .maybe_uninitialized_conditions = task.maybe_uninitialized_conditions_span,
                        .maybe_uninitialized_condition_masks = task.maybe_uninitialized_condition_masks_span,
                        .retained = task.retained_span,
                    }),
                } }, task.where.glue());
                const consumer = task.consumer;
                const target = task.target;
                const where = task.where;
                const next = task.next;
                self.leaveJoinPoint(task);
                const declared_stmt = if (consumer) |value_join|
                    try self.declareValueJoin(where, value_join, target, next, stmt)
                else
                    stmt;
                return .{ .ret = declared_stmt };
            },
        }
    }

    /// Lower the body or remainder of a value-position join. Each one that
    /// delivers a value jumps to the join's consumer with its own statement, so
    /// a form inside it sees that jump as its continuation and arrives there
    /// too.
    fn joinPointArrivalTask(self: *Lowerer, task: *const JoinPointTask, expr: Lifted.ExprId) Common.LowerError!LowerTask {
        if (try self.exprDiverges(expr)) return exprTask(task.where, task.target, expr, task.result_ty, task.next);
        const consumer = task.consumer orelse Common.invariant("a value-position join delivered a value it declared no consumer for");
        return try self.valueDeliveryTask(task.where, task.target, expr, task.result_ty, consumer);
    }

    /// Remove the join point's lowerer state. Idempotent.
    fn leaveJoinPoint(self: *Lowerer, task: *JoinPointTask) void {
        if (task.consumer_pushed) _ = self.value_consumers.pop();
        task.consumer_pushed = false;
        if (task.join_pushed) _ = self.join_stack.pop();
        task.join_pushed = false;
        if (task.entered) {
            self.return_forwarding_repeatable_depth -= 1;
            self.current_return_target = task.saved_return_target;
        }
        task.entered = false;
        self.allocator.free(task.param_tys);
        task.param_tys = &.{};
    }

    fn jumpStep(self: *Lowerer, where: LowerSite, jump: Lifted.JumpExpr) Common.LowerError!LowerStep {
        const join_point = self.activeJoinPoint(jump.target);
        const args = self.solved.lifted.exprSpan(jump.args);
        if (self.result.store.getLocalSpan(join_point.params).len != args.len) {
            Common.invariant("jump argument count differed from join-point parameter count during direct LIR lowering");
        }

        // A jump from the remainder that supplies one tag union builds it in
        // the parameter itself, the definition form a value join's branches
        // use, so tag-case fusion sees the edge as a producer of the join.
        if (args.len == 1 and join_point.in_remainder and jump.loop_params.len == 0) {
            const param = GuardedList.at(self.result.store.getLocalSpan(join_point.params), 0);
            const param_layout = self.result.layouts.getLayout(self.result.store.getLocal(param).layout_idx);
            const arg = GuardedList.at(args, 0);
            if (param_layout.tag == .tag_union and try self.joinArgNeedsWriteAtType(param, join_point.param_tys[0], arg)) {
                const direct_jump = try self.result.store.addCFStmt(.{ .jump = .{ .target = join_point.join_id } }, where.glue());
                return .{ .tail = exprTask(where, param, arg, join_point.param_tys[0], direct_jump) };
            }
        }

        const locals = try self.lowerExprsToJoinTempsAtTypes(join_point.params, join_point.param_tys, args);
        defer locals.deinit(self.allocator);

        const update_params = self.solved.lifted.typedLocalSpan(jump.loop_params);
        const update_values = self.solved.lifted.exprSpan(jump.loop_values);
        if (update_params.len != update_values.len) {
            Common.invariant("jump loop-update parameter count differed from value count during direct LIR lowering");
        }
        const update_targets = try self.allocator.alloc(LIR.LocalId, update_params.len);
        defer self.allocator.free(update_targets);
        const update_tys = try self.allocator.alloc(Type.TypeId, update_params.len);
        defer self.allocator.free(update_tys);
        for (0..update_params.len) |index| {
            const param = GuardedList.at(update_params, index);
            const active = self.activeLoopParam(param.local);
            update_targets[index] = active.local;
            update_tys[index] = active.ty;
        }
        const update_target_span = try self.result.store.addLocalSpan(update_targets);
        const updates = try self.lowerExprsToJoinTempsAtTypes(update_target_span, update_tys, update_values);
        defer updates.deinit(self.allocator);

        var lir_jump = try self.result.store.addCFStmt(.{ .jump = .{ .target = join_point.join_id } }, where.glue());
        lir_jump = try self.prependJoinParamInitializers(where, join_point.params, locals.ids, lir_jump);
        lir_jump = try self.prependJoinParamInitializers(where, update_target_span, updates.ids, lir_jump);
        var items: std.ArrayList(ChainItem) = .empty;
        errdefer items.deinit(self.allocator);
        try self.appendJoinArgItems(&items, locals, join_point.param_tys);
        try self.appendJoinArgItems(&items, updates, update_tys);
        return .{ .tail = try self.chainTask(where, &items, lir_jump) };
    }

    /// Builder-owned record versions. Components are fresh locals evaluated at
    /// the binding's original position, never expressions evaluated on demand.
    const AggregateBindings = struct {
        allocator: std.mem.Allocator,
        fields: RecordFields.Store,
        bindings: collections.DenseMap(Lifted.LocalId, usize),
        shapes: collections.DenseMap(Type.TypeId, RecordShape),
        plans: std.ArrayList(RecordPlan) = .empty,
        /// Every statement that reads a refcounted component directly, in the
        /// order lowering emitted them.
        reads: std.ArrayList(ComponentRead) = .empty,
        /// Each refcounted component's latest entry in `reads`.
        latest_read: collections.DenseMap(LIR.LocalId, u32),

        fn init(allocator: std.mem.Allocator) AggregateBindings {
            return .{
                .allocator = allocator,
                .fields = .{ .allocator = allocator },
                .latest_read = collections.DenseMap(LIR.LocalId, u32).init(allocator),
                .bindings = collections.DenseMap(Lifted.LocalId, usize).init(allocator),
                .shapes = collections.DenseMap(Type.TypeId, RecordShape).init(allocator),
            };
        }

        fn deinit(self: *AggregateBindings) void {
            for (self.plans.items) |plan| {
                self.allocator.free(plan.values);
                self.allocator.free(plan.seeds);
            }
            self.plans.deinit(self.allocator);
            self.reads.deinit(self.allocator);
            self.latest_read.deinit();
            var shapes = self.shapes.valueIterator();
            while (shapes.next()) |shape| {
                shape.indices.deinit();
                self.allocator.free(shape.fields);
                self.allocator.free(shape.field_layouts);
                self.allocator.free(shape.field_refcounted);
            }
            self.shapes.deinit();
            self.bindings.deinit();
            self.fields.deinit();
        }

        fn noteRead(self: *AggregateBindings, component: LIR.LocalId, stmt: LIR.CFStmtId, built_from: LIR.LocalSpan) Allocator.Error!void {
            const latest = try self.latest_read.getOrPut(component);
            try self.reads.append(self.allocator, .{
                .stmt = stmt,
                .built_from = built_from,
                .previous = if (latest.found_existing) latest.value_ptr.* else null,
            });
            latest.value_ptr.* = @intCast(self.reads.items.len - 1);
        }
    };

    /// A statement that reads one refcounted record component: a copy or a
    /// field read of it, or a struct built from it.
    const ComponentRead = struct {
        /// The statement, or for a struct the first of the reads put in front
        /// of it for its other components.
        stmt: LIR.CFStmtId,
        /// The struct's operands; empty for a copy or field read.
        built_from: LIR.LocalSpan,
        /// The same component's read before this one.
        previous: ?u32,
    };

    const RecordShape = struct {
        fields: []const Type.Field,
        field_layouts: []const layout.Idx,
        field_refcounted: []const bool,
        return_child: ?usize,
        indices: collections.DenseMap(Type.names.RecordFieldNameId, u32),
        layout_idx: layout.Idx,
    };

    const RecordValue = struct {
        index: u32,
        local: LIR.LocalId,
        expr: Lifted.ExprId,

        fn lessThan(_: void, lhs: RecordValue, rhs: RecordValue) bool {
            return lhs.index < rhs.index;
        }
    };

    const RecordSeed = struct {
        target: LIR.LocalId,
        target_ty: Type.TypeId,
        source_ty: Type.TypeId,
        source_index: u32,
    };

    const RecordPlan = struct {
        producer: enum { constructor, update, alias },
        ty: Type.TypeId,
        root: RecordFields.Id,
        values: []const RecordValue,
        seeds: []const RecordSeed,
        base: ?struct { expr: Lifted.ExprId, local: LIR.LocalId, ty: Type.TypeId },
        /// Whether some components come from an earlier record version.
        shares_components: bool,
        /// How many component reads had been lowered when this was planned.
        /// Everything lowered between then and this binding's own statements
        /// runs after the binding, so every later read is one it dominates.
        first_read: usize,
        materialized: ?LIR.LocalId = null,
    };

    const RecordBindingRestore = struct {
        local: Lifted.LocalId,
        previous: ?usize,
    };

    fn recordShape(self: *Lowerer, ty: Type.TypeId) Common.LowerError!RecordShape {
        const aggregates = self.aggregate_bindings.?;
        if (aggregates.shapes.get(ty)) |shape| return shape;
        const fields = try GuardedList.dupe(self.allocator, Type.Field, self.recordFields(ty));
        errdefer self.allocator.free(fields);
        var indices = collections.DenseMap(Type.names.RecordFieldNameId, u32).init(self.allocator);
        errdefer indices.deinit();
        for (fields, 0..) |field, index| try indices.putNoClobber(field.name, @intCast(index));
        const layout_idx = try self.layoutOfType(ty);
        const field_layouts = try self.allocator.alloc(layout.Idx, fields.len);
        errdefer self.allocator.free(field_layouts);
        var record_layout = self.result.layouts.getLayout(layout_idx);
        if (record_layout.tag == .box) record_layout = self.result.layouts.getLayout(record_layout.getIdx());
        if (self.result.layouts.isZeroSized(record_layout)) {
            @memset(field_layouts, .zst);
        } else {
            if (record_layout.tag != .struct_) Common.invariant("record shape expected a committed struct layout");
            const committed = self.result.layouts.getStructInfo(record_layout).fields;
            var named_fields: usize = 0;
            for (0..committed.len) |index| {
                const field = committed.get(@intCast(index));
                if (field.is_padding) continue;
                std.debug.assert(field.index < fields.len);
                field_layouts[field.index] = field.layout;
                named_fields += 1;
            }
            if (named_fields != fields.len) Common.invariant("record layout named field count differed from its type");
        }
        const field_refcounted = try self.allocator.alloc(bool, fields.len);
        errdefer self.allocator.free(field_refcounted);
        for (field_layouts, field_refcounted) |field_layout, *refcounted| {
            refcounted.* = self.result.layouts.layoutContainsRefcounted(self.result.layouts.getLayout(field_layout));
        }
        const field_tys = try self.allocator.alloc(Type.TypeId, fields.len);
        defer self.allocator.free(field_tys);
        for (fields, 0..) |field, index| field_tys[index] = field.ty;
        const shape = RecordShape{
            .fields = fields,
            .field_layouts = field_layouts,
            .field_refcounted = field_refcounted,
            .return_child = try self.singleErasedResultChildIndex(field_tys),
            .indices = indices,
            .layout_idx = layout_idx,
        };
        try aggregates.shapes.put(ty, shape);
        return shape;
    }

    /// Once a record holds its refcounted components, have every later read
    /// of one take it from the record. A read of the component itself would
    /// be a second owner of the value the record holds.
    fn readComponentsFromRecord(self: *Lowerer, plan: *const RecordPlan, shape: RecordShape, record: LIR.LocalId, components: []const LIR.LocalId) Common.LowerError!void {
        const aggregates = self.aggregate_bindings.?;
        if (aggregates.reads.items.len == plan.first_read) return;
        for (components, shape.field_refcounted, 0..) |component, refcounted, index| {
            if (!refcounted) continue;
            const latest = aggregates.latest_read.getPtr(component) orelse continue;
            const read_op = LIR.RefOp.field(record, @intCast(index));
            var remaining: ?u32 = latest.*;
            while (remaining) |id| {
                if (id < plan.first_read) break;
                const read = aggregates.reads.items[id];
                try self.readComponentWith(read, component, read_op);
                remaining = read.previous;
            }
            if (remaining) |id| {
                latest.* = id;
            } else {
                _ = aggregates.latest_read.remove(component);
            }
        }
    }

    /// Make `read`, which names `component`, get that value with `read_op`.
    fn readComponentWith(self: *Lowerer, read: ComponentRead, component: LIR.LocalId, read_op: LIR.RefOp) Common.LowerError!void {
        const store = &self.result.store;
        const origin = store.stmtOrigin(read.stmt);
        var reader = store.getCFStmt(read.stmt);
        const builds_struct = read.built_from.len != 0;
        if (!builds_struct and reader == .assign_ref and reader.assign_ref.op.kind == .local) {
            const target = reader.assign_ref.target;
            self.replaceErasedOwner(target, component, self.erasedOwnerSource(target, read_op));
            reader.assign_ref.op = read_op;
            return try store.replaceCFStmt(read.stmt, reader, origin);
        }
        const value = try self.addLocalForLayout(store.localLayout(component));
        if (builds_struct) {
            // A component keeps its field index in every version sharing it.
            std.debug.assert(GuardedList.at(store.getLocalSpan(read.built_from), read_op.index) == component);
            store.replaceInLocalSpan(read.built_from, read_op.index, value);
        } else if (reader == .set_local) {
            // The write that ends a branch of a value join.
            std.debug.assert(reader.set_local.value == component);
            reader.set_local.value = value;
        } else {
            std.debug.assert(reader.assign_ref.op.source == component);
            reader.assign_ref.op = reader.assign_ref.op.withSource(value);
            self.replaceErasedOwner(reader.assign_ref.target, component, value);
        }
        const next = try store.addCFStmt(reader, origin);
        try store.replaceCFStmt(read.stmt, self.assignRefStmt(value, read_op, next), origin);
    }

    /// Whole-value consumers, including retained join locals, must request the
    /// same definition-site aggregate construction before using an LIR local.
    fn materializeRecordBinding(self: *Lowerer, local: Lifted.LocalId) Common.LowerError!?struct { local: LIR.LocalId, ty: Type.TypeId } {
        const aggregates = self.aggregate_bindings orelse return null;
        const id = aggregates.bindings.get(local) orelse return null;
        const plan = aggregates.plans.items[id];
        const source = plan.materialized orelse blk: {
            const slot = try self.bindLocalForTyped(local, plan.ty);
            aggregates.plans.items[id].materialized = slot;
            break :blk slot;
        };
        try self.noteLocal(source);
        return .{ .local = source, .ty = plan.ty };
    }

    fn restoreRecordBinding(self: *Lowerer, binding: RecordBindingRestore) void {
        const bindings = &self.aggregate_bindings.?.bindings;
        if (binding.previous) |previous| {
            bindings.getPtr(binding.local).?.* = previous;
        } else {
            _ = bindings.remove(binding.local);
        }
    }

    fn planRecordBinding(self: *Lowerer, pat_id: Lifted.PatId, value: Lifted.ExprId) Common.LowerError!?RecordBindingRestore {
        const aggregates = self.aggregate_bindings orelse return null;
        const pattern = self.pat(pat_id);
        if (pattern.data != .bind) return null;
        const local = pattern.data.bind;
        const expr = self.solved.lifted.getExpr(value).data;
        if (expr != .record and expr != .record_update and expr != .local) return null;
        const ty = try self.lowerPatTy(pat_id);
        // Descriptor-governed and recursive boxed representations are ordinary
        // materialized values. These bindings describe by-value records only.
        if (self.result.layouts.getLayout(try self.layoutOfType(ty)).tag != .struct_) return null;
        const runtime_ty = self.runtimeBackingType(ty);
        if (self.types.get(runtime_ty) != .record) return null;
        const shape = try self.recordShape(ty);
        if (shape.fields.len == 0) return null;

        var source_plan: ?RecordPlan = null;
        const base_expr: ?Lifted.ExprId = if (expr == .record_update) expr.record_update.base else null;
        const base_local = if (expr == .local) expr.local else if (base_expr) |record_base| blk: {
            const data = self.solved.lifted.getExpr(record_base).data;
            break :blk if (data == .local) data.local else null;
        } else null;
        if (base_local) |source| {
            if (aggregates.bindings.get(source)) |id| {
                const plan = aggregates.plans.items[id];
                if (plan.ty == ty) source_plan = plan;
            }
        }
        if (expr == .local and source_plan == null) return null;

        var values: std.ArrayList(RecordValue) = .empty;
        defer values.deinit(self.allocator);
        if (expr != .local) {
            const span = if (expr == .record) expr.record else expr.record_update.fields;
            const fields = try GuardedList.dupe(self.allocator, Lifted.FieldExpr, self.solved.lifted.fieldExprSpan(span));
            defer self.allocator.free(fields);
            for (fields) |field| {
                const index = shape.indices.get(field.name) orelse Common.invariant("record field missing from committed type");
                const component = try self.addLocalForLayout(shape.field_layouts[index]);
                try self.local_types.put(component, shape.fields[index].ty);
                try values.append(self.allocator, .{ .index = index, .local = component, .expr = field.value });
            }
            std.mem.sort(RecordValue, values.items, {}, RecordValue.lessThan);
            for (values.items, 0..) |field, index| {
                if (index != 0 and values.items[index - 1].index == field.index) Common.invariant("record field defined twice");
            }
        }

        var seeds: std.ArrayList(RecordSeed) = .empty;
        defer seeds.deinit(self.allocator);
        var record_base: @FieldType(RecordPlan, "base") = null;
        var root: RecordFields.Id = undefined;
        if (source_plan) |source| {
            root = source.root;
            for (values.items) |field| root = try aggregates.fields.update(root, shape.fields.len, field.index, field.local);
        } else {
            const components = try self.allocator.alloc(LIR.LocalId, shape.fields.len);
            defer self.allocator.free(components);
            var source_shape: ?RecordShape = null;
            if (base_expr) |base_value| {
                const base_ty = try self.lowerExprContextTy(base_value);
                record_base = .{ .expr = base_value, .local = try self.addTemp(base_ty), .ty = base_ty };
                source_shape = try self.recordShape(base_ty);
            }
            var changed_index: usize = 0;
            for (shape.fields, 0..) |field, index| {
                if (changed_index < values.items.len and values.items[changed_index].index == index) {
                    components[index] = values.items[changed_index].local;
                    changed_index += 1;
                } else {
                    const source = source_shape orelse Common.invariant("record constructor omitted a field");
                    const source_index = source.indices.get(field.name) orelse Common.invariant("record update source omitted a field");
                    components[index] = try self.addLocalForLayout(shape.field_layouts[index]);
                    try self.local_types.put(components[index], field.ty);
                    try seeds.append(self.allocator, .{
                        .target = components[index],
                        .target_ty = field.ty,
                        .source_ty = source.fields[source_index].ty,
                        .source_index = source_index,
                    });
                }
            }
            root = try aggregates.fields.build(components);
        }
        const owned_values = try values.toOwnedSlice(self.allocator);
        errdefer self.allocator.free(owned_values);
        const owned_seeds = try seeds.toOwnedSlice(self.allocator);
        errdefer self.allocator.free(owned_seeds);
        const id = aggregates.plans.items.len;
        try aggregates.plans.append(self.allocator, .{ .producer = if (expr == .record) .constructor else if (expr == .record_update) .update else .alias, .ty = ty, .root = root, .values = owned_values, .seeds = owned_seeds, .base = record_base, .shares_components = source_plan != null, .first_read = aggregates.reads.items.len });
        errdefer _ = aggregates.plans.pop();
        const previous = aggregates.bindings.get(local);
        try aggregates.bindings.put(local, id);
        return .{ .local = local, .previous = previous };
    }

    fn boxBackingLayoutForDirectConstruction(self: *Lowerer, target: LIR.LocalId) ?layout.Idx {
        const target_layout = self.result.store.getLocal(target).layout_idx;
        const target_content = self.result.layouts.getLayout(target_layout);
        if (target_content.tag == .box) return target_content.getIdx();
        if (target_content.tag == .box_of_zst) return .zst;
        return null;
    }

    fn nominalBackingType(self: *Lowerer, nominal_ty: Type.TypeId, backing: Lifted.ExprId) Common.LowerError!Type.TypeId {
        const content = self.types.get(nominal_ty);
        if (content == .named) return (content.named.backing.get() orelse Common.invariant("nominal expression target had no runtime backing")).ty;
        if (content == .box) return content.box;
        return try self.lowerExprTy(backing);
    }

    fn assignNominalBoundaryAtTypes(
        self: *Lowerer,
        where: LowerSite,
        target: LIR.LocalId,
        nominal_ty: Type.TypeId,
        backing_local: LIR.LocalId,
        backing_ty: Type.TypeId,
        backing_layout: layout.Idx,
        next: LIR.CFStmtId,
    ) Common.LowerError!LIR.CFStmtId {
        const target_layout = self.result.store.getLocal(target).layout_idx;
        if (target_layout == backing_layout) return try self.assignLocal(where, target, backing_local, next);

        const target_content = self.result.layouts.getLayout(target_layout);
        const backing_content = self.result.layouts.getLayout(backing_layout);
        const target_is_box = target_content.tag == .box or target_content.tag == .box_of_zst;
        const backing_is_box = backing_content.tag == .box or backing_content.tag == .box_of_zst;
        if (!target_is_box and !backing_is_box) {
            const nominal_runtime_ty = self.runtimeBackingType(nominal_ty);
            const backing_runtime_ty = self.runtimeBackingType(backing_ty);
            const nominal_runtime = self.types.get(nominal_runtime_ty);
            const backing_runtime = self.types.get(backing_runtime_ty);
            if (nominal_runtime == .record and backing_runtime == .record) {
                return try self.assignRecordBoundary(where, target, nominal_runtime.record, backing_local, backing_runtime.record, next);
            }
            if (nominal_runtime == .tuple and backing_runtime == .tuple) {
                return try self.assignTupleBoundary(where, target, nominal_runtime.tuple, backing_local, backing_runtime.tuple, next);
            }
            if (nominal_runtime == .tag_union and backing_runtime == .tag_union) {
                return try self.assignTagUnionBoundary(where, target, nominal_runtime.tag_union, backing_local, backing_runtime.tag_union, next);
            }
        }

        return try self.assignNominalBoundary(where, target, backing_local, backing_layout, next);
    }

    fn assignNominalBoundary(
        self: *Lowerer,
        where: LowerSite,
        target: LIR.LocalId,
        backing_local: LIR.LocalId,
        backing_layout: layout.Idx,
        next: LIR.CFStmtId,
    ) Common.LowerError!LIR.CFStmtId {
        return (try self.runBoundary(where, .{ .nominal_layout = .{ .target = target, .backing_local = backing_local, .backing_layout = backing_layout, .next = next } })).?;
    }

    fn assignUnaryLowLevel(
        self: *Lowerer,
        where: LowerSite,
        target: LIR.LocalId,
        op: LIR.LowLevel,
        arg: LIR.LocalId,
        next: LIR.CFStmtId,
    ) Common.LowerError!LIR.CFStmtId {
        const args = [_]LIR.LocalId{arg};
        return try self.result.store.addCFStmt(.{ .assign_low_level = .{
            .target = target,
            .op = op,
            .rc_effect = try self.result.store.addRcEffect(op.rcEffect()),
            .args = try self.result.store.addLocalSpan(&args),
            .next = next,
        } }, where.source());
    }

    const ReturnForwardingScope = struct {
        saved_target: ?LIR.LocalId,
        finishes_ambiguous_group: bool,
    };

    fn enterReturnForwarding(self: *Lowerer, value_local: LIR.LocalId) ReturnForwardingScope {
        const is_return_candidate = self.return_forwarding_locals.remove(value_local);
        const forwards_return = is_return_candidate and
            !self.return_forwarding_ambiguous and
            self.return_forwarding_repeatable_depth == 0;
        const finishes_ambiguous_group = is_return_candidate and
            self.return_forwarding_ambiguous and
            self.return_forwarding_locals.count() == 0;
        const saved_return_target = self.current_return_target;
        if (forwards_return) self.current_return_target = value_local;
        return .{ .saved_target = saved_return_target, .finishes_ambiguous_group = finishes_ambiguous_group };
    }

    fn leaveReturnForwarding(self: *Lowerer, scope: ReturnForwardingScope) void {
        self.current_return_target = scope.saved_target;
        if (scope.finishes_ambiguous_group) self.return_forwarding_ambiguous = false;
    }

    /// A recursive local's zero-initialized boxed slot, reserved before its
    /// initializer runs so the initializer's captures can close over it.
    const RecursiveLetSlot = struct {
        ty: Type.TypeId,
        binding: RecursiveLocalBinding,
        payload_layout: layout.Idx,
    };

    fn reserveRecursiveLetSlot(self: *Lowerer, local: Lifted.LocalId, ty: Type.TypeId) Common.LowerError!RecursiveLetSlot {
        const binding = try self.bindRecursiveLocalForTyped(local, ty);
        const target_content = self.result.layouts.getLayout(self.result.store.getLocal(binding.slot).layout_idx);
        // A zero-sized value boxes to `box_of_zst`, which records no payload
        // layout; the value's own layout is the payload its slot stores.
        const payload_layout = switch (target_content.tag) {
            .box => target_content.getIdx(),
            .box_of_zst => try self.layoutOfType(ty),
            .scalar,
            .list,
            .list_of_zst,
            .struct_,
            .closure,
            .erased_callable,
            .zst,
            .hole,
            .tag_union,
            .ptr,
            .dynamic,
            => Common.invariant("recursive Monotype let statement must bind a boxed runtime layout"),
        };
        return .{
            .ty = ty,
            .binding = binding,
            .payload_layout = payload_layout,
        };
    }

    /// Allocate the slot, then continue with `next`.
    fn allocateRecursiveLetSlot(self: *Lowerer, where: LowerSite, slot: RecursiveLetSlot, next: LIR.CFStmtId) Common.LowerError!LIR.CFStmtId {
        return try self.result.store.addCFStmt(.{ .assign_low_level = .{
            .target = slot.binding.slot,
            .op = .box_alloc_zeroed,
            .rc_effect = try self.result.store.addRcEffect(LIR.LowLevel.box_alloc_zeroed.rcEffect()),
            .args = LIR.LocalSpan.empty(),
            .next = next,
        } }, where.source());
    }

    /// Store the initialized `value` into the slot, then continue with `next`.
    /// The store addresses the slot's Box itself, which keeps the slot alive
    /// through the store even when nothing captured it.
    fn storeRecursiveLetSlot(self: *Lowerer, where: LowerSite, slot: RecursiveLetSlot, value: LIR.LocalId, next: LIR.CFStmtId) Common.LowerError!LIR.CFStmtId {
        const value_layout = self.result.store.getLocal(value).layout_idx;
        const payload = if (value_layout == slot.payload_layout)
            value
        else
            try self.addLocalForLayout(slot.payload_layout);
        const unit = try self.addLocalForLayout(.zst);

        var after_store = next;
        if (slot.binding.forward_local) |forward_local| {
            after_store = try self.assignTypedBoundary(
                where,
                forward_local,
                self.typeOfLocalOr(forward_local, slot.ty),
                slot.binding.slot,
                slot.ty,
                after_store,
            );
        }

        const ptr_store_args = [_]LIR.LocalId{ slot.binding.slot, payload };
        var current = try self.result.store.addCFStmt(.{ .assign_low_level = .{
            .target = unit,
            .op = .ptr_store,
            .rc_effect = try self.result.store.addRcEffect(LIR.LowLevel.ptr_store.rcEffect()),
            .args = try self.result.store.addLocalSpan(&ptr_store_args),
            .next = after_store,
        } }, where.source());
        if (payload != value) {
            current = try self.assignBoxBoundary(where, payload, value, value_layout, current);
        }
        return current;
    }

    fn erasedCallableReuseForPack(
        self: *Lowerer,
        target: LIR.LocalId,
        capture_layout: ?layout.Idx,
    ) Common.LowerError!?LIR.LocalId {
        if (!try self.sameErasedCaptureShapeForCurrentProc(capture_layout)) return null;
        if (self.current_return_target != target) return null;
        return self.current_erased_reuse;
    }

    fn erasedCallableOnDrop(self: *Lowerer, capture_layout: ?layout.Idx) LIR.ErasedCallableOnDrop {
        const layout_idx = capture_layout orelse return .none;
        // The payload's `on_drop` slot is a host-facing ABI, so it names the
        // host-shaped adapter rather than the plain decref helper.
        const helper_key = layout.RcHelper{ .op = .host_drop, .layout_idx = layout_idx };
        return if (self.result.layouts.rcHelperPlan(helper_key) == .noop)
            .none
        else
            .{ .rc_helper = helper_key };
    }

    fn frozenCaptureLayout(self: *Lowerer, capture_layout: ?layout.Idx) Allocator.Error!?layout.Idx {
        const original = switch (self.erasedCallableOnDrop(capture_layout)) {
            .none => return null,
            .rc_helper => |helper| helper.layout_idx,
        };
        if (self.erased_capture_prefix == 0) return original;
        if (self.frozen_capture_layouts.get(original)) |frozen| return frozen;
        if (self.worker_callback) self.missingWorkerPreparation("Solved-LIR worker referenced an unprepared frozen capture layout");
        const frozen = try self.result.layouts.putPrefixedCaptureLayout(original, self.erased_capture_prefix);
        try self.frozen_capture_layouts.put(original, frozen);
        return frozen;
    }

    fn sameErasedCaptureShapeForCurrentProc(self: *Lowerer, new_layout: ?layout.Idx) Common.LowerError!bool {
        const fn_id = self.current_fn orelse return false;
        const spec = self.fn_entries.items[@backingInt(fn_id)].spec;
        const old_capture_ty = switch (spec.abi) {
            .erased => spec.capture_ty.get(),
            .finite => switch (spec.return_reuse) {
                .none => return false,
                .erased_callable => |capture_ty| capture_ty,
            },
        };
        const old_layout = if (old_capture_ty) |capture_ty| try self.layoutOfType(capture_ty) else null;
        if (old_layout == null or new_layout == null) return old_layout == null and new_layout == null;
        const old_size_align = self.result.layouts.layoutSizeAlign(self.result.layouts.getLayout(old_layout.?));
        const new_size_align = self.result.layouts.layoutSizeAlign(self.result.layouts.getLayout(new_layout.?));
        return old_size_align.size == new_size_align.size and
            old_size_align.alignment.toByteUnits() == new_size_align.alignment.toByteUnits();
    }

    /// Classify whether a result has one statically selected erased-callable
    /// ownership slot. Aggregate siblings are simultaneous and therefore sum;
    /// tag variants are alternatives and may each select their own single
    /// slot. Lists and recursive paths decline reuse because their runtime
    /// multiplicity is not one statically named slot: a path longer than the
    /// store's type count must revisit a type. Types wait on an explicit
    /// stack, so type nesting never becomes native call depth. A type's
    /// demand is memoized when its walk never exhausted the budget, so it did
    /// not depend on the path that reached the type.
    fn erasedResultDemand(self: *Lowerer, ty: Type.TypeId) Common.LowerError!ErasedResultDemand {
        if (self.type_lowering_depth != 0) {
            Common.invariant("erased result demand read a type that is still being lowered");
        }
        if (self.erased_demands.get(ty)) |known| return known;
        const demand = try self.classifyErasedResultDemand(ty);
        try self.erased_demands.put(ty, demand);
        return demand;
    }

    fn classifyErasedResultDemand(self: *Lowerer, ty: Type.TypeId) Common.LowerError!ErasedResultDemand {
        const Frame = struct {
            ty: Type.TypeId,
            remaining: usize,
            /// The child being classified: a field, item, or payload.
            index: usize = 0,
            tag_index: usize = 0,
            /// The simultaneous demand of the children classified so far.
            sum: ErasedResultDemand = .none,
            any_single_variant: bool = false,
            /// `exhaustions` when this type's walk began.
            exhaustions_before: usize,
        };
        // Most results nest a few types deep, so the stack starts in a
        // buffer on this frame and moves to the heap only past it.
        var stack_first_buffer: [24 * @sizeOf(Frame)]u8 align(@alignOf(usize)) = undefined;
        var stack_first = std.heap.BufferFirstAllocator.init(&stack_first_buffer, self.allocator);
        const frame_allocator = stack_first.allocator();
        var frames: std.ArrayList(Frame) = .empty;
        defer frames.deinit(frame_allocator);
        try frames.ensureTotalCapacityPrecise(frame_allocator, 24);
        var child_ty = ty;
        var child_remaining = self.types.typeCount();
        // How many paths have exhausted the budget so far.
        var exhaustions: usize = 0;
        outer: while (true) {
            var result: ErasedResultDemand = if (self.erased_demands.get(child_ty)) |known| known else if (child_remaining == 0) blk: {
                exhaustions += 1;
                break :blk .ambiguous;
            } else switch (self.types.get(child_ty)) {
                .erased_fn => .single_slot,
                .primitive, .callable, .erased_capture_ptr, .zst, .hole => .none,
                .named => |named| if (named.backing.get()) |backing| {
                    try frames.append(frame_allocator, .{ .ty = child_ty, .remaining = child_remaining, .exhaustions_before = exhaustions });
                    child_ty = backing.ty;
                    child_remaining -= 1;
                    continue :outer;
                } else .none,
                .box, .list => |elem| {
                    try frames.append(frame_allocator, .{ .ty = child_ty, .remaining = child_remaining, .exhaustions_before = exhaustions });
                    child_ty = elem;
                    child_remaining -= 1;
                    continue :outer;
                },
                .record, .capture_record, .tuple, .tag_union => blk: {
                    var frame = Frame{ .ty = child_ty, .remaining = child_remaining, .exhaustions_before = exhaustions };
                    const first = self.erasedDemandChild(&frame.index, &frame.tag_index, &frame.sum, &frame.any_single_variant, child_ty);
                    switch (first) {
                        .child => |next_ty| {
                            try frames.append(frame_allocator, frame);
                            child_ty = next_ty;
                            child_remaining = frame.remaining - 1;
                            continue :outer;
                        },
                        .done => |done| break :blk done,
                    }
                },
            };
            while (frames.items.len != 0) {
                const top = &frames.items[frames.items.len - 1];
                switch (self.types.get(top.ty)) {
                    .named, .box => {},
                    .list => result = switch (result) {
                        .none => .none,
                        .single_slot, .ambiguous => .ambiguous,
                    },
                    .record, .capture_record, .tuple, .tag_union => {
                        top.sum = mergeSimultaneousErasedResultDemand(top.sum, result);
                        top.index += 1;
                        switch (self.erasedDemandChild(&top.index, &top.tag_index, &top.sum, &top.any_single_variant, top.ty)) {
                            .child => |next_ty| {
                                child_ty = next_ty;
                                child_remaining = top.remaining - 1;
                                continue :outer;
                            },
                            .done => |done| result = done,
                        }
                    },
                    .erased_fn, .primitive, .callable, .erased_capture_ptr, .zst, .hole => unreachable, // frames are pushed only for named, box, list, record, capture_record, tuple, and tag_union types
                }
                if (exhaustions == top.exhaustions_before) try self.erased_demands.put(top.ty, result);
                _ = frames.pop();
            }
            return result;
        }
    }

    const ErasedDemandNext = union(enum) {
        child: Type.TypeId,
        done: ErasedResultDemand,
    };

    /// The next child of an aggregate or tag union to classify, or its
    /// demand once decided. `sum` holds the simultaneous demand of the
    /// current variant's or aggregate's children so far.
    fn erasedDemandChild(
        self: *Lowerer,
        index: *usize,
        tag_index: *usize,
        sum: *ErasedResultDemand,
        any_single_variant: *bool,
        ty: Type.TypeId,
    ) ErasedDemandNext {
        if (sum.* == .ambiguous) return .{ .done = .ambiguous };
        switch (self.types.get(ty)) {
            .record => |fields_span| {
                const fields = self.types.fieldSpan(fields_span);
                if (index.* == GuardedList.borrowLen(fields)) return .{ .done = sum.* };
                return .{ .child = GuardedList.at(fields, index.*).ty };
            },
            .capture_record => |fields_span| {
                const fields = self.types.captureFieldSpan(fields_span);
                if (index.* == GuardedList.borrowLen(fields)) return .{ .done = sum.* };
                return .{ .child = GuardedList.at(fields, index.*).storage_ty };
            },
            .tuple => |items_span| {
                const items = self.types.span(items_span);
                if (index.* == GuardedList.borrowLen(items)) return .{ .done = sum.* };
                return .{ .child = GuardedList.at(items, index.*) };
            },
            .tag_union => |tags_span| {
                const tags = self.types.tagSpan(tags_span);
                while (tag_index.* < GuardedList.borrowLen(tags)) {
                    const payloads = self.types.span(GuardedList.at(tags, tag_index.*).payloads);
                    if (index.* < GuardedList.borrowLen(payloads)) return .{ .child = GuardedList.at(payloads, index.*) };
                    // This variant is complete; variants are alternatives.
                    any_single_variant.* = any_single_variant.* or sum.* == .single_slot;
                    sum.* = .none;
                    index.* = 0;
                    tag_index.* += 1;
                }
                return .{ .done = if (any_single_variant.*) .single_slot else .none };
            },
            .erased_fn, .named, .box, .list, .primitive, .callable, .erased_capture_ptr, .zst, .hole => unreachable, // callers pass only record, capture_record, tuple, and tag_union types
        }
    }

    fn erasedResultDemandForSimultaneousTypes(self: *Lowerer, tys: anytype) Common.LowerError!ErasedResultDemand {
        var result: ErasedResultDemand = .none;
        for (0..GuardedList.borrowLen(tys)) |index| {
            result = mergeSimultaneousErasedResultDemand(
                result,
                try self.erasedResultDemand(GuardedList.at(tys, index)),
            );
            if (result == .ambiguous) break;
        }
        return result;
    }

    fn singleErasedResultChildIndex(self: *Lowerer, tys: anytype) Common.LowerError!?usize {
        var selected: ?usize = null;
        for (0..GuardedList.borrowLen(tys)) |index| {
            switch (try self.erasedResultDemand(GuardedList.at(tys, index))) {
                .none => {},
                .single_slot => {
                    if (selected != null) return null;
                    selected = index;
                },
                .ambiguous => return null,
            }
        }
        return selected;
    }

    fn currentErasedReturnReuse(self: *Lowerer) ErasedReturnReuse {
        if (self.current_erased_reuse == null) return .none;
        const fn_id = self.current_fn orelse return .none;
        const spec = self.fn_entries.items[@backingInt(fn_id)].spec;
        return switch (spec.abi) {
            .erased => .{ .erased_callable = spec.capture_ty.get() },
            .finite => spec.return_reuse,
        };
    }

    fn lowerFnSpecArgTypes(self: *Lowerer, callee: Type.FnId) Common.LowerError![]Type.TypeId {
        const spec = self.fn_specs.items[@backingInt(callee)];
        return try self.lowerSolvedFnArgTypes(spec.solved_fn_ty);
    }

    /// `solved_fn_ty` is resolved.
    fn lowerSolvedFnRetType(self: *Lowerer, solved_fn_ty: Ref) Common.LowerError!Type.TypeId {
        const content = self.solved.types.get(solved_fn_ty.ty);
        if (content != .func) Common.invariant("call result lowering saw a non-function source type");
        return try self.lowerType(.{ .ty = content.func.ret, .env = solved_fn_ty.env });
    }

    /// The function type whose argument and result types are the ABI of the
    /// erased callable in `fn_ty`'s callable slot, resolved. An erased
    /// requirement Monotype imported as a bare digest has no recorded
    /// function, so its ABI is `fn_ty` itself. `fn_ty` is resolved.
    fn erasedAbiFn(self: *const Lowerer, fn_ty: Ref) Ref {
        const content = self.solved.types.get(fn_ty.ty);
        if (content != .func) Common.invariant("erased ABI lookup saw a non-function type");
        const callable_ref = self.resolveRef(.{ .ty = content.func.callable, .env = fn_ty.env });
        const callable = self.solved.types.get(callable_ref.ty);
        if (callable != .erased) Common.invariant("erased ABI lookup saw a non-erased callable");
        const abi_fn = callable.erased.abi_fn orelse return fn_ty;
        return self.resolveRef(.{ .ty = abi_fn, .env = callable_ref.env });
    }

    /// `solved_fn_ty` is resolved.
    fn lowerSolvedFnArgTypes(self: *Lowerer, solved_fn_ty: Ref) Common.LowerError![]Type.TypeId {
        const content = self.solved.types.get(solved_fn_ty.ty);
        if (content != .func) Common.invariant("call argument lowering saw a non-function source type");
        const func = content.func;
        return try self.lowerTypeSpan(self.solved_types.span(func.args), solved_fn_ty.env);
    }

    /// The body to inline for a direct call to `callee` lowered in `owner`'s
    /// body. Worker preparation passes no owner, which admits every body the
    /// call could inline.
    fn inlineBodyForKnownCall(self: *Lowerer, callee: Type.FnId, owner: ?SpecFnId) Common.LowerError!?Lifted.ExprId {
        const spec = self.fn_specs.items[@backingInt(callee)];
        const body_expr = self.inline_plan.bodyForCall(self.solved.instances.specFn(spec.source, spec.env), owner) orelse return null;

        if (spec.abi != .finite) Common.invariant("inline plan selected a non-finite function spec");

        return body_expr;
    }

    fn erasedCallArgsPlan(self: *Lowerer, args: []const LIR.LocalId) Common.LowerError!LIR.ErasedCallArgsPlanId {
        const arg_layouts = try self.allocator.alloc(layout.Idx, args.len);
        defer self.allocator.free(arg_layouts);
        for (args, arg_layouts) |arg, *arg_layout| {
            arg_layout.* = self.result.store.getLocal(arg).layout_idx;
        }
        return try self.result.store.internErasedCallArgsPlan(&self.result.layouts, arg_layouts);
    }

    /// Resolve the ownership unit consumed by erased calls from provenance
    /// recorded while their definitions were emitted. This deliberately does
    /// not inspect completed control flow: every followed edge is an explicit
    /// representation-transparent producer edge, and ambiguity declines the
    /// outer-owner optimization in favor of consuming `closure` itself.
    fn resolveErasedCallOwnerUses(self: *Lowerer, start: usize) Allocator.Error!void {
        for (self.erased_call_owner_uses.items[start..]) |use| {
            const call = &self.result.store.getCFStmtPtr(use.stmt).assign_call_erased;
            var data = self.result.store.stmtRow(call.data);
            data.reuse_source = .some(self.resolveErasedOwner(use.closure) orelse use.closure);
            call.data = try self.result.store.addStmtRow(LIR.ErasedCallData, data);
        }
        self.erased_call_owner_uses.shrinkRetainingCapacity(start);
    }

    fn erasedOwnerStateCount(self: *const Lowerer) usize {
        return self.erased_owner_state_prefix.len + self.erased_owner_states.items.len;
    }

    fn erasedOwnerState(self: *const Lowerer, local: LIR.LocalId) ErasedOwnerState {
        const index = @backingInt(local);
        if (index < self.erased_owner_state_prefix.len) return self.erased_owner_state_prefix[index];
        return self.erased_owner_states.items[index - self.erased_owner_state_prefix.len];
    }

    fn erasedOwnerStatePtr(self: *Lowerer, local: LIR.LocalId) *ErasedOwnerState {
        const index = @backingInt(local);
        if (index < self.erased_owner_state_prefix.len) {
            Common.invariant("Solved-LIR worker attempted to mutate coordinator-owned erased provenance");
        }
        return &self.erased_owner_states.items[index - self.erased_owner_state_prefix.len];
    }

    fn resolveErasedOwner(self: *Lowerer, initial: LIR.LocalId) ?LIR.LocalId {
        var current = initial;
        // Local ids form a finite graph. Following at most its node count
        // either reaches a root or proves that the path contains a cycle.
        for (0..self.erasedOwnerStateCount()) |_| {
            switch (self.erasedOwnerState(current)) {
                .pending, .root => {
                    const source_layout = self.result.layouts.getLayout(self.result.store.getLocal(current).layout_idx);
                    return if (self.result.layouts.layoutContainsRefcounted(source_layout)) current else null;
                },
                .alias => |source| current = source,
                .ambiguous => return null,
            }
        }
        return null;
    }

    fn noteErasedOwnerDefinition(self: *Lowerer, target: LIR.LocalId, source: ?LIR.LocalId) void {
        const state = self.erasedOwnerStatePtr(target);
        state.* = switch (state.*) {
            .pending => if (source) |owner| .{ .alias = owner } else .root,
            .root, .alias, .ambiguous => .ambiguous,
        };
    }

    /// Restate the provenance of `target`, whose definition reads `source`
    /// where it read `component`.
    fn replaceErasedOwner(self: *Lowerer, target: LIR.LocalId, component: LIR.LocalId, source: ?LIR.LocalId) void {
        const state = self.erasedOwnerStatePtr(target);
        if (state.* != .alias or state.alias != component) return;
        state.* = if (source) |owner| .{ .alias = owner } else .root;
    }

    fn noteErasedOwnerAmbiguous(self: *Lowerer, target: LIR.LocalId) void {
        self.erasedOwnerStatePtr(target).* = .ambiguous;
    }

    /// The local whose erased-owner state `target` takes when `op` defines it.
    fn erasedOwnerSource(self: *const Lowerer, target: LIR.LocalId, op: LIR.RefOp) ?LIR.LocalId {
        return lir_core.ErasedOwnerEdge.transparentSource(&self.result.store, &self.result.layouts, op, target);
    }

    /// Build an `assign_ref`, recording its target's erased-owner provenance.
    /// Every `assign_ref` this lowerer emits is built here.
    fn assignRefStmt(self: *Lowerer, target: LIR.LocalId, op: LIR.RefOp, next: LIR.CFStmtId) LIR.CFStmt {
        self.noteErasedOwnerDefinition(target, self.erasedOwnerSource(target, op));
        return .{ .assign_ref = .{
            .target = target,
            .op = op,
            .next = next,
        } };
    }

    /// Emit an `assign_ref` built by `assignRefStmt`.
    fn addAssignRef(
        self: *Lowerer,
        origin: LIR.StmtOrigin,
        target: LIR.LocalId,
        op: LIR.RefOp,
        next: LIR.CFStmtId,
    ) Common.LowerError!LIR.CFStmtId {
        return try self.result.store.addCFStmt(self.assignRefStmt(target, op, next), origin);
    }

    /// Whether the list's item layout fits `list_item_size_at_most`'s bound,
    /// per pointer width, when the bound is a literal at this site; null when
    /// it is not, which leaves the operation to run at runtime.
    fn listItemSizeAtMost(self: *Lowerer, args: anytype) Common.LowerError!?layout.WidthValues(bool) {
        if (args.len != 2) Common.invariant("list_item_size_at_most reached LIR lowering with the wrong arity");
        const bound_data = self.solved.lifted.getExpr(GuardedList.at(args, 1)).data;
        if (bound_data != .int_lit) return null;
        const bound: u128 = @intCast(bound_data.int_lit.toI128());
        const list_layout_idx = try self.layoutOfType(try self.lowerExprTy(GuardedList.at(args, 0)));
        return self.result.layouts.listItemSizeAtMost(list_layout_idx, bound);
    }

    /// Compile-time half of the `list_map_can_reuse` decision, computed for
    /// both pointer widths. A width's bit is true when the input and output
    /// element layouts of a `List.map` call are interchangeable in one
    /// allocation on that width—same element stride, same allocation
    /// alignment class, and same refcounted-elements header shape—in which
    /// case the runtime uniqueness check decides at that width. A false bit
    /// means reuse is statically impossible (or the optimization is disabled)
    /// on that width, so the op resolves to a constant 0 there. Both bits are
    /// stored so the lowered op is target-independent: codegen selects the bit
    /// for the width it is building.
    fn listMapLayoutsInterchangeable(self: *Lowerer, args: anytype, output_layout: ?*?layout.Idx) Common.LowerError!layout.WidthValues(bool) {
        const none = layout.WidthValues(bool).both(false, false);
        if (args.len != 2) Common.invariant("list_map_can_reuse reached LIR lowering with the wrong arity");
        if (!self.list_in_place_map) return none;

        const list_layout_idx = try self.layoutOfType(try self.lowerExprTy(GuardedList.at(args, 0)));
        const list_layout = self.result.layouts.getLayout(list_layout_idx);
        if (list_layout.tag != .list) return none;
        const in_elem_idx = self.result.layouts.runtimeRepresentationLayoutIdx(list_layout.getIdx());

        // The type-only output list's item: see design.md "Lambda Solving".
        const output_list = self.result.layouts.getLayout(try self.layoutOfType(try self.lowerExprTy(GuardedList.at(args, 1))));
        if (output_list.tag != .list) return none;
        const out_elem_idx = self.result.layouts.runtimeRepresentationLayoutIdx(output_list.getIdx());
        if (output_layout) |out| out.* = out_elem_idx;

        return layout.WidthValues(bool).both(
            self.result.layouts.listItemsInterchangeableAt(in_elem_idx, out_elem_idx, .u32),
            self.result.layouts.listItemsInterchangeableAt(in_elem_idx, out_elem_idx, .u64),
        );
    }

    /// Feed `value` (of `value_ty`) into `hasher`, writing the resulting Hasher
    /// into `target`. Aggregate types are decomposed in Monotype lowering, so
    /// this only ever sees a scalar/str/zst leaf or a transparent nominal wrapper.
    fn lowerHashLocalsInto(self: *Lowerer, where: LowerSite, target: LIR.LocalId, value: LIR.LocalId, hasher: LIR.LocalId, value_ty: Type.TypeId, next: LIR.CFStmtId) Common.LowerError!LIR.CFStmtId {
        return try HashWalk.lower(.{ .l = self, .where = where }, .{ .target = target, .value = value, .hasher = hasher, .ty = value_ty, .next = next });
    }

    const HashWalk = value_rules.structural.HashLower(HashLowering);

    /// A type with no values, for walker steps Monotype leaves no direct LIR
    /// lowering to reach.
    const Never = enum {};

    /// Solved types as the shared structural-hash walker lowers them.
    const HashLowering = struct {
        l: *Lowerer,
        where: LowerSite,

        pub const Ty = Type.TypeId;
        pub const Local = LIR.LocalId;
        pub const Stmt = LIR.CFStmtId;
        pub const WalkError = Common.LowerError;
        pub const Wrap = Never;
        pub const TagUnion = Never;
        pub const SwitchBranch = LIR.CFSwitchBranch;
        pub const JoinPoint = LIR.JoinPointId;
        pub const PayloadOperand = struct { local: LIR.LocalId, ty: Type.TypeId };

        pub fn allocator(ctx: HashLowering) Allocator {
            return ctx.l.allocator;
        }

        pub fn hashStep(ctx: HashLowering, request: HashWalk.Request) Common.LowerError!HashWalk.Step {
            return switch (ctx.l.types.get(request.ty)) {
                .primitive => |primitive| .{ .done = try ctx.l.lowerPrimitiveHashLocalsInto(ctx.where, request.target, request.value, request.hasher, primitive, request.next) },
                // Hashing a zero-sized value contributes nothing.
                .zst => .nothing,
                .hole => Common.invariant("structural hashing reached a demand hole"),
                .named => |named| .{ .retarget = (named.backing.get() orelse Common.invariant("named hash reached direct LIR without runtime backing")).ty },
                .record,
                .tuple,
                .tag_union,
                .capture_record,
                .list,
                .box,
                .callable,
                .erased_fn,
                .erased_capture_ptr,
                => Common.invariant("aggregate/owned hash reached direct LIR structural hash lowering"),
            };
        }

        pub fn wrapRequest(_: HashLowering, wrap: Never, _: HashWalk.Request) HashWalk.Request {
            switch (wrap) {}
        }

        pub fn unwrap(_: HashLowering, wrap: Never, _: HashWalk.Request, _: LIR.CFStmtId) Common.LowerError!LIR.CFStmtId {
            switch (wrap) {}
        }

        pub fn releaseWrap(_: HashLowering, wrap: Never) void {
            switch (wrap) {}
        }

        pub fn assignLocal(ctx: HashLowering, target: LIR.LocalId, source: LIR.LocalId, next: LIR.CFStmtId) Common.LowerError!LIR.CFStmtId {
            return try ctx.l.assignLocal(ctx.where, target, source, next);
        }

        pub fn hasherLocal(ctx: HashLowering, like: LIR.LocalId) Common.LowerError!LIR.LocalId {
            return try ctx.l.addLocalForLayout(ctx.l.result.store.getLocal(like).layout_idx);
        }

        pub fn componentLocal(ctx: HashLowering, ty: Type.TypeId) Common.LowerError!LIR.LocalId {
            return try ctx.l.addTemp(ty);
        }

        pub fn isZstLocal(ctx: HashLowering, local: LIR.LocalId) bool {
            return ctx.l.isZstLocal(local);
        }

        pub fn readField(ctx: HashLowering, dest: LIR.LocalId, source: LIR.LocalId, field_index: u32, next: LIR.CFStmtId) Common.LowerError!LIR.CFStmtId {
            return try ctx.l.assignRefRead(ctx.where, dest, ctx.l.localFieldLayout(source, field_index), LIR.RefOp.field(source, field_index), next);
        }

        pub fn joinPoint(ctx: HashLowering) LIR.JoinPointId {
            return ctx.l.freshJoinPointId();
        }

        pub fn jump(ctx: HashLowering, id: LIR.JoinPointId) Common.LowerError!LIR.CFStmtId {
            return try ctx.l.joinJump(ctx.where, id);
        }

        pub fn resultJoin(ctx: HashLowering, id: LIR.JoinPointId, target: LIR.LocalId, next: LIR.CFStmtId, body: LIR.CFStmtId) Common.LowerError!LIR.CFStmtId {
            return try ctx.l.result.store.addCFStmt(.{ .join = .{
                .id = id,
                .params = try ctx.l.result.store.addLocalSpan(&[_]LIR.LocalId{target}),
                .body = next,
                .remainder = body,
            } }, ctx.where.glue());
        }

        pub fn discriminantLocal(ctx: HashLowering) Common.LowerError!LIR.LocalId {
            return try ctx.l.addLocalForLayout(.u32);
        }

        pub fn readDiscriminant(ctx: HashLowering, dest: LIR.LocalId, source: LIR.LocalId, next: LIR.CFStmtId) Common.LowerError!LIR.CFStmtId {
            return try ctx.l.addAssignRef(ctx.where.source(), dest, LIR.RefOp.discriminant(source), next);
        }

        pub fn discriminantSwitch(ctx: HashLowering, cond: LIR.LocalId, branches: []const LIR.CFSwitchBranch, default: LIR.CFStmtId) Common.LowerError!LIR.CFStmtId {
            return try ctx.l.discriminantSwitchStmt(ctx.where, cond, branches, default);
        }

        pub fn unreachableDiscriminant(ctx: HashLowering) Common.LowerError!LIR.CFStmtId {
            return try ctx.l.result.store.addCFStmt(.{ .runtime_error = {} }, ctx.where.glue());
        }

        pub fn variantCount(_: HashLowering, tag_union: Never) u32 {
            switch (tag_union) {}
        }

        pub fn payloadCount(_: HashLowering, tag_union: Never, _: u32) u32 {
            switch (tag_union) {}
        }

        pub fn writeVariantIndex(_: HashLowering, _: LIR.LocalId, _: LIR.LocalId, _: u32, _: LIR.CFStmtId) Common.LowerError!LIR.CFStmtId {
            Common.invariant("direct LIR structural hash reached a tag union, which Monotype decomposes");
        }

        pub fn payloadOperand(_: HashLowering, tag_union: Never, _: HashWalk.Request, _: u32, _: u32) Common.LowerError!PayloadOperand {
            switch (tag_union) {}
        }

        pub fn readPayload(_: HashLowering, tag_union: Never, _: HashWalk.Request, _: u32, _: u32, _: PayloadOperand, _: LIR.CFStmtId) Common.LowerError!LIR.CFStmtId {
            switch (tag_union) {}
        }
    };

    fn lowerPrimitiveHashLocalsInto(
        self: *Lowerer,
        where: LowerSite,
        target: LIR.LocalId,
        value: LIR.LocalId,
        hasher: LIR.LocalId,
        primitive: MonoType.Primitive,
        next: LIR.CFStmtId,
    ) Common.LowerError!LIR.CFStmtId {
        const op = Common.hasherWriteOp(primitive);
        const args = [_]LIR.LocalId{ hasher, value };
        return try self.result.store.addCFStmt(.{ .assign_low_level = .{
            .target = target,
            .op = op,
            .rc_effect = try self.result.store.addRcEffect(op.rcEffect()),
            .args = try self.result.store.addLocalSpan(&args),
            .next = next,
        } }, where.source());
    }

    fn lowerTryErrJump(
        self: *Lowerer,
        where: LowerSite,
        input_try_local: LIR.LocalId,
        err_variant: layout.VariantIndex,
        target: Lifted.JoinPointId,
    ) Common.LowerError!LIR.CFStmtId {
        const join_point = self.activeJoinPoint(target);
        const params = self.result.store.getLocalSpan(join_point.params);
        if (params.len != 1 or join_point.param_tys.len != 1) {
            Common.invariant("shared Try error continuation did not have exactly one parameter");
        }

        const err_payload_layout = self.tagUnionPayloadLayout(
            self.result.store.getLocal(input_try_local).layout_idx,
            err_variant,
        );
        const target_local = GuardedList.at(params, 0);
        if (!self.layoutsMatch(self.result.store.getLocal(target_local).layout_idx, err_payload_layout)) {
            Common.invariant("shared Try error continuation parameter layout differed from Err payload layout");
        }
        const err_payload_local = try self.addLocalForLayout(err_payload_layout);
        var jump = try self.result.store.addCFStmt(.{ .jump = .{ .target = join_point.join_id } }, where.glue());
        self.noteErasedOwnerDefinition(target_local, null);
        jump = try self.result.store.addCFStmt(.{ .set_local = .{
            .target = target_local,
            .value = err_payload_local,
            .mode = .initialize_join_param,
            .next = jump,
        } }, where.glue());
        return if (self.isZstLocal(err_payload_local))
            jump
        else
            try self.addAssignRef(where.source(), err_payload_local, LIR.RefOp.tagPayloadStruct(input_try_local, err_variant, err_variant), jump);
    }

    fn bindTryRecordPayloadField(
        self: *Lowerer,
        where: LowerSite,
        local: Mono.LocalId,
        input_try_local: LIR.LocalId,
        ok_variant: layout.VariantIndex,
        ok_payload_ty: Type.TypeId,
        field_name: Type.names.RecordFieldNameId,
        next: LIR.CFStmtId,
    ) Common.LowerError!LIR.CFStmtId {
        const target = try self.localFor(local);
        if (self.isZstLocal(target)) return try self.assignZst(where, target, next);
        const field_index = self.recordFieldIndex(ok_payload_ty, field_name);
        if (try self.payloadView(input_try_local, ok_variant, field_index, next)) |view| {
            const read = try self.addAssignRef(where.source(), target, LIR.RefOp.field(view.local, field_index), view.next);
            return try self.addAssignRef(where.source(), view.local, view.op, read);
        }
        return try self.addAssignRef(where.source(), target, LIR.RefOp.tagPayload(input_try_local, field_index, ok_variant, ok_variant), next);
    }

    /// Initialize every local a pattern binds as uninitialized, in front of
    /// `next`. Subpatterns are initialized last to first, each in front of
    /// the ones after it; pending steps wait on an explicit stack so pattern
    /// nesting never becomes native call depth.
    fn initUninitializedPattern(
        self: *Lowerer,
        where: LowerSite,
        pat_id: Lifted.PatId,
        next: LIR.CFStmtId,
    ) Common.LowerError!LIR.CFStmtId {
        const Step = union(enum) {
            pattern: Lifted.PatId,
            /// An `as` pattern's local, after its inner pattern.
            as_local: struct { local: Lifted.LocalId, ty: Type.TypeId },
        };
        var pending: std.ArrayList(Step) = .empty;
        defer pending.deinit(self.allocator);
        try pending.append(self.allocator, .{ .pattern = pat_id });
        var current = next;
        while (pending.pop()) |step| {
            const pattern = switch (step) {
                .as_local => |as_local| {
                    current = try self.initUninitializedLocal(where, try self.bindLocalForTyped(as_local.local, as_local.ty), current);
                    continue;
                },
                .pattern => |pattern| pattern,
            };
            const pat_data = self.pat(pattern);
            const pat_ty = try self.lowerPatTy(pattern);
            // Children are pushed first to last, so the last is initialized
            // first, directly in front of what follows.
            switch (pat_data.data) {
                .bind => |local| current = try self.initUninitializedLocal(where, try self.bindLocalForTyped(local, pat_ty), current),
                .wildcard,
                .int_lit,
                .dec_lit,
                .frac_f32_lit,
                .frac_f64_lit,
                .str_lit,
                => {},
                .str_pattern => |str| {
                    const steps = self.solved.lifted.strPatternStepSpan(str.steps);
                    for (0..steps.len) |i| {
                        if (GuardedList.at(steps, i).capture.get()) |capture| try pending.append(self.allocator, .{ .pattern = capture });
                    }
                },
                .as => |as| {
                    try pending.append(self.allocator, .{ .as_local = .{ .local = as.local, .ty = pat_ty } });
                    try pending.append(self.allocator, .{ .pattern = as.pattern });
                },
                .record => |fields| {
                    const destructs = self.solved.lifted.recordDestructSpan(fields);
                    for (0..destructs.len) |i| try pending.append(self.allocator, .{ .pattern = GuardedList.at(destructs, i).pattern });
                },
                .tuple => |items| {
                    const pats = self.solved.lifted.patSpan(items);
                    for (0..pats.len) |i| try pending.append(self.allocator, .{ .pattern = GuardedList.at(pats, i) });
                },
                .list => |list| {
                    const pats = self.solved.lifted.patSpan(list.patterns);
                    for (0..pats.len) |i| try pending.append(self.allocator, .{ .pattern = GuardedList.at(pats, i) });
                    if (list.rest.get()) |rest| {
                        if (rest.pattern.get()) |rest_pattern| try pending.append(self.allocator, .{ .pattern = rest_pattern });
                    }
                },
                .tag => |tag| {
                    const payloads = self.solved.lifted.patSpan(tag.payloads);
                    for (0..payloads.len) |i| try pending.append(self.allocator, .{ .pattern = GuardedList.at(payloads, i) });
                },
                .nominal => |inner| try pending.append(self.allocator, .{ .pattern = inner }),
            }
        }
        return current;
    }

    fn initUninitializedLocal(
        self: *Lowerer,
        where: LowerSite,
        target: LIR.LocalId,
        next: LIR.CFStmtId,
    ) Common.LowerError!LIR.CFStmtId {
        if (self.isZstLocal(target)) return next;
        return try self.result.store.addCFStmt(.{ .init_uninitialized = .{
            .target = target,
            .next = next,
        } }, where.source());
    }

    const ActiveLoopParam = struct {
        local: LIR.LocalId,
        ty: Type.TypeId,
    };

    fn activeLoopParam(self: *Lowerer, source: Lifted.LocalId) ActiveLoopParam {
        return self.active_loop_params.get(source) orelse
            Common.invariant("jump loop update named a parameter outside its lexical loop scope");
    }

    const PatternMiss = struct {
        join_id: LIR.JoinPointId,
    };

    /// Accessor/emission context adapting this lowerer to the shared
    /// decision-tree match compiler. Construction methods answer pattern and
    /// type queries; emission methods delegate to the same primitives the
    /// chain used, so the tree and chain produce identical leaf-level LIR.
    const MatchTreeCtx = struct {
        l: *Lowerer,
        /// The match or destructure construct the tree realizes.
        where: LowerSite,
        arena: std.mem.Allocator,
        target: LIR.LocalId,
        result_ty: Type.TypeId,
        comptime_site: ?Lifted.ComptimeSiteId,
        shapes: *ShapeInterner,
        /// The scrutinee, and the locals of its fields where it is never
        /// built.
        scrutinee: ?LIR.LocalId = null,
        scrutinee_fields: []const LIR.LocalId = &.{},

        pub const PatId = Lifted.PatId;
        pub const TypeId = Type.TypeId;
        pub const ExprId = Lifted.ExprId;
        pub const LocalId = Lifted.LocalId;
        pub const BindingSpan = Lifted.Span(Lifted.StmtId);
        pub const LirLocal = LIR.LocalId;
        pub const CFStmtId = LIR.CFStmtId;
        pub const JoinPointId = LIR.JoinPointId;
        pub const StrArm = LIR.StrMatchArm;
        pub const LowerError = Common.LowerError;

        /// One sub-pattern of a destructuring pattern, at its committed index.
        pub const SubPat = struct { index: u32, ty: Type.TypeId, pat: Lifted.PatId };

        /// Assigns dense u32 ids to structurally-distinct string shapes
        /// (prefix, delimiters, end) so equal string arms merge and captures
        /// intern consistently. A `str_lit` is the shape with no steps and an
        /// exact end, which is exactly string equality.
        pub const ShapeInterner = struct {
            map: std.StringHashMap(u32),

            fn internShape(interner: *ShapeInterner, arena: std.mem.Allocator, encoded: []const u8) error{OutOfMemory}!u32 {
                const gop = try interner.map.getOrPut(encoded);
                if (!gop.found_existing) {
                    gop.key_ptr.* = try arena.dupe(u8, encoded);
                    gop.value_ptr.* = @intCast(interner.map.count() - 1);
                }
                return gop.value_ptr.*;
            }
        };

        pub fn patKind(self: *const MatchTreeCtx, pat_id: Lifted.PatId) match_tree.PatKind {
            return switch (self.l.pat(pat_id).data) {
                .bind => .bind,
                .wildcard => .wildcard,
                .as => .as_pattern,
                .record => .record,
                .tuple => .tuple,
                .list => .list,
                .nominal => .nominal,
                .tag => .tag,
                .int_lit => .int_lit,
                .dec_lit => .dec_lit,
                .frac_f32_lit => .frac_f32_lit,
                .frac_f64_lit => .frac_f64_lit,
                .str_lit => .str_lit,
                .str_pattern => .str_pattern,
            };
        }

        pub fn bindLocal(self: *const MatchTreeCtx, pat_id: Lifted.PatId) Lifted.LocalId {
            return self.l.pat(pat_id).data.bind;
        }

        pub fn asInfo(self: *const MatchTreeCtx, pat_id: Lifted.PatId) struct { pattern: Lifted.PatId, local: Lifted.LocalId } {
            const info = self.l.pat(pat_id).data.as;
            return .{ .pattern = info.pattern, .local = info.local };
        }

        pub fn recordDestructCount(self: *const MatchTreeCtx, pat_id: Lifted.PatId) u32 {
            return @intCast(self.l.solved.lifted.recordDestructSpan(self.l.pat(pat_id).data.record).len);
        }

        pub fn recordDestruct(self: *const MatchTreeCtx, pat_id: Lifted.PatId, ty: Type.TypeId, i: u32) Common.LowerError!SubPat {
            const destruct = GuardedList.at(self.l.solved.lifted.recordDestructSpan(self.l.pat(pat_id).data.record), i);
            const index = self.l.recordFieldIndex(ty, destruct.name);
            return .{
                .index = index,
                .ty = GuardedList.at(self.l.recordFields(ty), @as(usize, @intCast(index))).ty,
                .pat = destruct.pattern,
            };
        }

        pub fn tupleItemCount(self: *const MatchTreeCtx, pat_id: Lifted.PatId) u32 {
            return @intCast(self.l.solved.lifted.patSpan(self.l.pat(pat_id).data.tuple).len);
        }

        pub fn tupleItem(self: *const MatchTreeCtx, pat_id: Lifted.PatId, ty: Type.TypeId, i: u32) Common.LowerError!SubPat {
            const items = self.l.solved.lifted.patSpan(self.l.pat(pat_id).data.tuple);
            const item_tys = self.l.tupleItemTypes(ty);
            if (items.len != item_tys.len) Common.invariant("tuple pattern arity differed from target tuple type");
            return .{ .index = i, .ty = GuardedList.at(item_tys, i), .pat = GuardedList.at(items, i) };
        }

        pub fn nominalInner(self: *const MatchTreeCtx, pat_id: Lifted.PatId, ty: Type.TypeId) Common.LowerError!SubPat {
            const inner = self.l.pat(pat_id).data.nominal;
            return .{ .index = 0, .ty = try self.l.nominalPatternBackingType(ty, inner), .pat = inner };
        }

        pub fn tagVariant(self: *const MatchTreeCtx, pat_id: Lifted.PatId, ty: Type.TypeId) Common.LowerError!layout.VariantIndex {
            const tag = self.l.pat(pat_id).data.tag;
            return try self.l.tagIndexForPat(ty, tag.name, self.l.solved.lifted.patSpan(tag.payloads));
        }

        pub fn tagPayloadCount(self: *const MatchTreeCtx, pat_id: Lifted.PatId) u32 {
            return @intCast(self.l.solved.lifted.patSpan(self.l.pat(pat_id).data.tag.payloads).len);
        }

        pub fn tagPayload(self: *const MatchTreeCtx, pat_id: Lifted.PatId, ty: Type.TypeId, i: u32) Common.LowerError!SubPat {
            const tag = self.l.pat(pat_id).data.tag;
            const payloads = self.l.solved.lifted.patSpan(tag.payloads);
            const payload_tys = self.l.tagPayloadTypesByIndex(ty, try self.l.tagIndexForPat(ty, tag.name, payloads));
            if (payloads.len != payload_tys.len) Common.invariant("tag pattern payload arity differed from target tag type");
            return .{ .index = i, .ty = GuardedList.at(payload_tys, i), .pat = GuardedList.at(payloads, i) };
        }

        /// The labels a match over `root` must cover. A joined row may hold one
        /// label at two payload types (design.md "Row Joins"), but the type the
        /// match is written at lists each label once and only its own variant
        /// can reach the match, so the arms are exhaustive once every label
        /// has one.
        pub fn tagVariantCount(self: *const MatchTreeCtx, root: Type.TypeId) ?u32 {
            var ty = root;
            while (true) {
                const content = self.l.types.get(ty);
                if (content == .tag_union) {
                    const tags = self.l.types.tagSpan(content.tag_union);
                    var labels: u32 = 0;
                    for (0..tags.len) |index| {
                        const tag = GuardedList.at(tags, index);
                        if (index > 0 and GuardedList.at(tags, index - 1).name == tag.name) continue;
                        labels += 1;
                    }
                    return labels;
                }
                if (content != .named) return null;
                ty = (content.named.backing.get() orelse return null).ty;
            }
        }

        pub fn callableVariant(_: MatchTreeCtx, _: Lifted.PatId, _: Type.TypeId) u32 {
            Common.invariant("callable pattern reached solved match lowering");
        }

        pub fn callablePayload(_: MatchTreeCtx, _: Lifted.PatId, _: Type.TypeId) Common.LowerError!?SubPat {
            Common.invariant("callable pattern reached solved match lowering");
        }

        pub fn callableVariantCount(_: MatchTreeCtx, _: Type.TypeId) ?u32 {
            return null;
        }

        /// Neutral view of a list pattern's shape.
        pub const ListPatView = struct {
            fixed_count: u32,
            rest: ?struct { index: u32, pattern: ?Lifted.PatId },
        };

        pub fn listView(self: *const MatchTreeCtx, pat_id: Lifted.PatId) ListPatView {
            const list = self.l.pat(pat_id).data.list;
            return .{
                .fixed_count = @intCast(list.patterns.len),
                .rest = if (list.rest.get()) |rest| .{ .index = rest.index, .pattern = rest.pattern.get() } else null,
            };
        }

        pub fn listElemPat(self: *const MatchTreeCtx, pat_id: Lifted.PatId, i: u32) Lifted.PatId {
            return GuardedList.at(self.l.solved.lifted.patSpan(self.l.pat(pat_id).data.list.patterns), i);
        }

        pub fn listElemTy(self: *const MatchTreeCtx, ty: Type.TypeId) Type.TypeId {
            return self.l.listElemType(ty);
        }

        pub fn ctorKey(self: *const MatchTreeCtx, pat_id: Lifted.PatId, ty: Type.TypeId) Common.LowerError!u128 {
            return switch (self.l.pat(pat_id).data) {
                .tag => |tag| try self.l.tagIndexForPat(ty, tag.name, self.l.solved.lifted.patSpan(tag.payloads)),
                .int_lit => |value| @bitCast(value.toI128()),
                .dec_lit => |value| @bitCast(value.num),
                // IEEE `==` behavior: +0.0 and -0.0 are the same
                // constructor; NaN arms never match but stay distinct.
                .frac_f32_lit => |value| @as(u32, @bitCast(if (value == 0.0) @as(f32, 0.0) else value)),
                .frac_f64_lit => |value| @as(u64, @bitCast(if (value == 0.0) @as(f64, 0.0) else value)),
                .str_lit => |lit| try self.strShapeKey(self.l.stringLiteralText(lit), &.{}, .exact),
                .str_pattern => |str| blk: {
                    const steps = try GuardedList.dupe(self.arena, Lifted.StrPatternStep, self.l.solved.lifted.strPatternStepSpan(str.steps));
                    break :blk try self.strShapeKey(self.l.stringLiteralText(str.prefix), steps, str.end);
                },
                .list => |list| list.patterns.len,
                .bind, .wildcard, .as, .record, .tuple, .nominal => Common.invariant("constructor key requested for non-constructor pattern"),
            };
        }

        fn strShapeKey(
            self: *const MatchTreeCtx,
            prefix: []const u8,
            steps: []const Lifted.StrPatternStep,
            end: Lifted.StrPatternEnd,
        ) Common.LowerError!u128 {
            var encoded: std.ArrayList(u8) = .empty;
            const writer = &encoded;
            try appendLenPrefixed(writer, self.arena, prefix);
            for (steps) |step| {
                try appendLenPrefixed(writer, self.arena, self.l.stringLiteralText(step.delimiter));
            }
            try writer.append(self.arena, switch (end) {
                .exact => 0,
                .tail => 1,
            });
            return try self.shapes.internShape(self.arena, encoded.items);
        }

        fn appendLenPrefixed(list: *std.ArrayList(u8), arena: std.mem.Allocator, bytes: []const u8) error{OutOfMemory}!void {
            var len_bytes: [4]u8 = undefined;
            std.mem.writeInt(u32, &len_bytes, @intCast(bytes.len), .little);
            try list.appendSlice(arena, &len_bytes);
            try list.appendSlice(arena, bytes);
        }

        pub fn intSwitchValue(self: *const MatchTreeCtx, pat_id: Lifted.PatId, ty: Type.TypeId) ?u64 {
            const pat_data = self.l.pat(pat_id).data;
            if (pat_data != .int_lit) return null;
            const value: i128 = pat_data.int_lit.toI128();
            // Executors disagree on how a narrow signed condition widens to
            // the u64 the switch compares (the interpreter zero-extends the
            // stored bytes; the dev backend loads sign-extended), so narrow
            // signed layouts may only switch on sign-bit-clear values—for
            // those the two widenings coincide. Everything else keeps the
            // equality-chain lowering.
            const width: u16 = switch (self.intPrimitive(ty) orelse return null) {
                .u8 => 8,
                .u16 => 16,
                .u32 => 32,
                .u64, .i64 => 64,
                .i8 => if (value < 0 or value > std.math.maxInt(i8)) return null else 8,
                .i16 => if (value < 0 or value > std.math.maxInt(i16)) return null else 16,
                .i32 => if (value < 0 or value > std.math.maxInt(i32)) return null else 32,
                // 128-bit integers exceed switch_stmt's condition width; Dec,
                // floats, bool, and str never take this path.
                .u128, .i128, .bool, .str, .f32, .f64, .dec, .u8x16, .i8x16, .u16x8, .i16x8, .u32x4, .i32x4, .u64x2, .i64x2 => return null,
            };
            // Encode as the value's bits zero-extended at layout width—the
            // read every executor performs on an unsigned or sign-bit-clear
            // condition.
            const bits: u128 = @bitCast(value);
            const mask: u128 = if (width == 64) std.math.maxInt(u64) else (@as(u128, 1) << @intCast(width)) - 1;
            return @intCast(bits & mask);
        }

        fn intPrimitive(self: *const MatchTreeCtx, ty: Type.TypeId) ?MonoType.Primitive {
            var current = ty;
            while (true) {
                const content = self.l.types.get(current);
                if (content == .primitive) return content.primitive;
                if (content != .named) return null;
                current = (content.named.backing.get() orelse return null).ty;
            }
        }

        pub fn tagTestKind(_: MatchTreeCtx, _: Type.TypeId) match_tree.TestKind {
            // Solved tag unions commit their variant layout before matching.
            return .tag;
        }

        pub fn recordRest(_: MatchTreeCtx, _: Lifted.PatId, _: Type.TypeId) Common.LowerError!?SubPat {
            // Monotype lowering already removed record-rest binders.
            return null;
        }

        pub fn retype(_: MatchTreeCtx, _: Lifted.PatId, _: Type.TypeId) ?struct { key: u32, ty: Type.TypeId } {
            // A solved pattern matches at the type its scrutinee is lowered at.
            return null;
        }

        pub fn readRecordRest(_: MatchTreeCtx, _: LIR.LocalId, _: Type.TypeId, _: LIR.LocalId, _: Type.TypeId, _: LIR.CFStmtId) Common.LowerError!LIR.CFStmtId {
            Common.invariant("record-rest occurrence reached solved match lowering");
        }

        pub fn readRetype(_: MatchTreeCtx, _: LIR.LocalId, _: Type.TypeId, _: LIR.LocalId, _: Type.TypeId, _: LIR.CFStmtId) Common.LowerError!LIR.CFStmtId {
            Common.invariant("retyped occurrence reached solved match lowering");
        }

        pub fn tagNameTest(_: MatchTreeCtx, _: LIR.LocalId, _: Type.TypeId, _: Lifted.PatId, _: LIR.CFStmtId, _: LIR.CFStmtId) Common.LowerError!LIR.CFStmtId {
            Common.invariant("tag-name test reached solved match lowering");
        }

        pub fn literalGuardTemp(_: MatchTreeCtx, _: Lifted.PatId) Common.LowerError!LIR.LocalId {
            Common.invariant("guarded literal pattern reached solved match lowering");
        }

        pub fn strLitIsSetArm(_: MatchTreeCtx) bool {
            // A str_match arm with no steps and an exact end is byte equality,
            // which is exactly Str equality (see execStrMatchArm).
            return true;
        }

        pub fn strCaptureCount(self: *const MatchTreeCtx, pat_id: Lifted.PatId) u32 {
            const data = self.l.pat(pat_id).data;
            return if (data == .str_pattern)
                @intCast(self.l.solved.lifted.strPatternStepSpan(data.str_pattern.steps).len)
            else
                0;
        }

        pub fn strCapturePat(self: *const MatchTreeCtx, pat_id: Lifted.PatId, i: u32) ?Lifted.PatId {
            const str = self.l.pat(pat_id).data.str_pattern;
            return GuardedList.at(self.l.solved.lifted.strPatternStepSpan(str.steps), i).capture.get();
        }

        pub fn stmtCount(self: *const MatchTreeCtx) usize {
            return self.l.result.store.cf_stmts.len();
        }

        pub fn freshJoinPointId(self: *const MatchTreeCtx) LIR.JoinPointId {
            return self.l.freshJoinPointId();
        }

        pub fn joinJump(self: *const MatchTreeCtx, id: LIR.JoinPointId) Common.LowerError!LIR.CFStmtId {
            return try self.l.joinJump(self.where, id);
        }

        pub fn addExitJoin(self: *const MatchTreeCtx, id: LIR.JoinPointId, body: LIR.CFStmtId, remainder: LIR.CFStmtId) Common.LowerError!LIR.CFStmtId {
            return try self.l.result.store.addCFStmt(.{ .join = .{
                .id = id,
                .params = LIR.LocalSpan.empty(),
                .body = body,
                .remainder = remainder,
            } }, self.where.glue());
        }

        pub fn failTerminal(self: *const MatchTreeCtx) Common.LowerError!LIR.CFStmtId {
            if (self.comptime_site) |site| {
                return try self.l.result.store.addCFStmt(try self.l.comptimeExhaustivenessFailed(site), self.where.glue());
            }
            return try self.l.patternMatchFailed(self.where);
        }

        pub fn lirLocalForOcc(self: *const MatchTreeCtx, _: match_tree.Step, ty: Type.TypeId) Common.LowerError!LIR.LocalId {
            return try self.l.addTemp(ty);
        }

        pub fn lirLocalDiscriminant(self: *const MatchTreeCtx) Common.LowerError!LIR.LocalId {
            return try self.l.addLocalForLayout(.u32);
        }

        pub fn lirLocalU64(self: *const MatchTreeCtx) Common.LowerError!LIR.LocalId {
            return try self.l.addLocalForLayout(.u64);
        }

        pub fn isZstLirLocal(self: *const MatchTreeCtx, local: LIR.LocalId) bool {
            return self.l.isZstLocal(local);
        }

        pub fn defineZst(self: *const MatchTreeCtx, target: LIR.LocalId, next: LIR.CFStmtId) Common.LowerError!LIR.CFStmtId {
            return try self.l.assignZst(self.where, target, next);
        }

        pub fn readDiscriminant(self: *const MatchTreeCtx, disc: LIR.LocalId, source: LIR.LocalId, next: LIR.CFStmtId) Common.LowerError!LIR.CFStmtId {
            return try self.l.addAssignRef(self.where.glue(), disc, LIR.RefOp.discriminant(source), next);
        }

        pub fn readField(self: *const MatchTreeCtx, dest: LIR.LocalId, ty: Type.TypeId, source: LIR.LocalId, index: u32, next: LIR.CFStmtId) Common.LowerError!LIR.CFStmtId {
            if (self.scrutinee_fields.len != 0 and source == self.scrutinee.?) {
                const field = self.scrutinee_fields[index];
                return try self.l.assignTypedRefRead(self.where, dest, ty, ty, self.l.result.store.getLocal(field).layout_idx, LIR.RefOp.local(field), next);
            }
            return try self.l.assignTypedRefRead(
                self.where,
                dest,
                ty,
                ty,
                self.l.localFieldLayout(source, index),
                LIR.RefOp.field(source, index),
                next,
            );
        }

        pub fn readTagPayload(self: *const MatchTreeCtx, dest: LIR.LocalId, ty: Type.TypeId, source: LIR.LocalId, variant: layout.VariantIndex, index: u32, single: bool, next: LIR.CFStmtId) Common.LowerError!LIR.CFStmtId {
            return try self.l.readTagPayload(self.where, dest, ty, source, variant, if (single) null else index, next);
        }

        pub fn readCallablePayload(_: MatchTreeCtx, _: LIR.LocalId, _: Type.TypeId, _: LIR.LocalId, _: u32, _: LIR.CFStmtId) Common.LowerError!LIR.CFStmtId {
            Common.invariant("callable pattern reached solved match lowering");
        }

        pub fn readListLen(self: *const MatchTreeCtx, dest: LIR.LocalId, source: LIR.LocalId, next: LIR.CFStmtId) Common.LowerError!LIR.CFStmtId {
            return try self.l.assignUnaryLowLevel(self.where, dest, .list_len, source, next);
        }

        pub fn readListElemFront(self: *const MatchTreeCtx, dest: LIR.LocalId, source: LIR.LocalId, index: u64, next: LIR.CFStmtId) Common.LowerError!LIR.CFStmtId {
            const index_local = try self.l.addLocalForLayout(.u64);
            const get = try self.l.assignBinaryLowLevel(self.where, dest, .list_get_unsafe, source, index_local, next);
            return try self.l.assignU64Literal(self.where, index_local, @intCast(index), get);
        }

        pub fn readListElemBack(self: *const MatchTreeCtx, dest: LIR.LocalId, source: LIR.LocalId, len_local: LIR.LocalId, back: u64, next: LIR.CFStmtId) Common.LowerError!LIR.CFStmtId {
            const index_local = try self.l.addLocalForLayout(.u64);
            const get = try self.l.assignBinaryLowLevel(self.where, dest, .list_get_unsafe, source, index_local, next);
            return try self.l.lenMinusConst(self.where, index_local, len_local, @intCast(back), get);
        }

        pub fn readListRest(self: *const MatchTreeCtx, dest: LIR.LocalId, source: LIR.LocalId, len_local: LIR.LocalId, front: u64, back: u64, next: LIR.CFStmtId) Common.LowerError!LIR.CFStmtId {
            // rest = sublist(source, { len: len - (front + back), start: front })
            const keep_len = try self.l.addLocalForLayout(.u64);
            const sublist = try self.l.assignListRest(self.where, dest, source, @intCast(front), keep_len, next);
            return try self.l.lenMinusConst(self.where, keep_len, len_local, @intCast(front + back), sublist);
        }

        pub fn readNominalBacking(self: *const MatchTreeCtx, dest: LIR.LocalId, backing_ty: Type.TypeId, source: LIR.LocalId, nominal_ty: Type.TypeId, next: LIR.CFStmtId) Common.LowerError!LIR.CFStmtId {
            const source_layout = self.l.result.store.getLocal(source).layout_idx;
            return try self.l.assignNominalPatternBoundaryAtTypes(self.where, dest, backing_ty, source, nominal_ty, source_layout, next);
        }

        pub fn switchStmt(self: *const MatchTreeCtx, cond: LIR.LocalId, values: []const u64, bodies: []const LIR.CFStmtId, default: LIR.CFStmtId) Common.LowerError!LIR.CFStmtId {
            const branches = try self.arena.alloc(LIR.CFSwitchBranch, values.len);
            for (branches, values, bodies) |*branch, value, body| {
                branch.* = .{ .value = value, .body = body };
            }
            return try self.l.result.store.addCFStmt(.{ .switch_stmt = .{
                .cond = cond,
                .branches = try self.l.result.store.addCFSwitchBranches(branches),
                .default_branch = default,
                .continuation = null,
            } }, self.where.glue());
        }

        pub fn lenGteTest(self: *const MatchTreeCtx, len_local: LIR.LocalId, min: u64, then: LIR.CFStmtId, els: LIR.CFStmtId) Common.LowerError!LIR.CFStmtId {
            const required = try self.l.addLocalForLayout(.u64);
            const cond = try self.l.addLocalForLayout(.bool);
            const length_check = try self.l.boolSwitchNoContinuation(self.where, cond, then, els);
            const compare = try self.l.assignBinaryLowLevel(self.where, cond, .num_is_gte, len_local, required, length_check);
            return try self.l.assignU64Literal(self.where, required, @intCast(min), compare);
        }

        pub fn literalEqTest(self: *const MatchTreeCtx, source: LIR.LocalId, ty: Type.TypeId, pat_id: Lifted.PatId, on_match: LIR.CFStmtId, on_miss: LIR.CFStmtId) Common.LowerError!LIR.CFStmtId {
            const literal: LiteralPattern = switch (self.l.pat(pat_id).data) {
                .int_lit => |value| .{ .int_lit = value },
                .dec_lit => |value| .{ .dec_lit = value },
                .frac_f32_lit => |value| .{ .frac_f32_lit = value },
                .frac_f64_lit => |value| .{ .frac_f64_lit = value },
                .str_lit => |value| .{ .str_lit = value },
                .bind, .wildcard, .as, .record, .tuple, .list, .tag, .nominal, .str_pattern => Common.invariant("equality arm requested for non-literal pattern"),
            };
            const lit_local = try self.l.addTemp(ty);
            const eq_local = try self.l.addLocalForLayout(.bool);
            const branch = try self.l.boolSwitchNoContinuation(self.where, eq_local, on_match, on_miss);
            const compare = try self.l.lowerEqLocalsInto(self.where, eq_local, source, lit_local, ty, false, branch);
            return try self.l.lowerLiteralInto(self.where, lit_local, literal, compare);
        }

        pub fn strArmCaptureLocals(self: *const MatchTreeCtx, pat_id: Lifted.PatId) Common.LowerError![]const ?LIR.LocalId {
            const data = self.l.pat(pat_id).data;
            if (data == .str_lit) return &.{};
            if (data != .str_pattern) Common.invariant("string arm requested for non-string pattern");
            const str = data.str_pattern;
            const steps = self.l.solved.lifted.strPatternStepSpan(str.steps);
            const locals = try self.arena.alloc(?LIR.LocalId, steps.len);
            for (locals, 0..) |*out, i| {
                out.* = if (GuardedList.at(steps, i).capture.get()) |capture| try self.l.addTemp(try self.l.lowerPatTy(capture)) else null;
            }
            return locals;
        }

        pub fn buildStrArm(self: *const MatchTreeCtx, pat_id: Lifted.PatId, capture_locals: []const ?LIR.LocalId, on_match: LIR.CFStmtId) Common.LowerError!LIR.StrMatchArm {
            switch (self.l.pat(pat_id).data) {
                .str_lit => |lit| return .{
                    .prefix = try self.l.lirStrLiteral(lit),
                    .steps = try self.l.result.store.addStrMatchSteps(&.{}),
                    .end = .exact,
                    .on_match = on_match,
                },
                .str_pattern => |str| {
                    const input_steps = self.l.solved.lifted.strPatternStepSpan(str.steps);
                    const lir_steps = try self.arena.alloc(LIR.StrMatchStep, input_steps.len);
                    for (lir_steps, capture_locals, 0..) |*lir_step, capture, i| {
                        lir_step.* = .{
                            .capture = if (capture) |local| .{ .view = local } else .discard,
                            .delimiter = try self.l.lirStrLiteral(GuardedList.at(input_steps, i).delimiter),
                        };
                    }
                    return .{
                        .prefix = try self.l.lirStrLiteral(str.prefix),
                        .steps = try self.l.result.store.addStrMatchSteps(lir_steps),
                        .end = switch (str.end) {
                            .exact => .exact,
                            .tail => .tail,
                        },
                        .on_match = on_match,
                    };
                },
                .bind, .wildcard, .as, .record, .tuple, .list, .tag, .nominal, .int_lit, .dec_lit, .frac_f32_lit, .frac_f64_lit => Common.invariant("string arm requested for non-string pattern"),
            }
        }

        pub fn strMatchSet(self: *const MatchTreeCtx, source: LIR.LocalId, arms: []const LIR.StrMatchArm, on_miss: LIR.CFStmtId) Common.LowerError!LIR.CFStmtId {
            return try self.l.result.store.addCFStmt(.{ .str_match_set = .{
                .source = source,
                .arms = try self.l.result.store.addStrMatchArms(arms),
                .on_miss = on_miss,
            } }, self.where.glue());
        }

        pub fn bindPatternLocal(self: *const MatchTreeCtx, local: Lifted.LocalId, ty: Type.TypeId, source: LIR.LocalId, next: LIR.CFStmtId) Common.LowerError!LIR.CFStmtId {
            return try self.l.bindLocalFromTyped(self.where, local, ty, source, next);
        }

        pub fn guardTemp(self: *const MatchTreeCtx, guard: Lifted.ExprId) Common.LowerError!LIR.LocalId {
            return try self.l.addTemp(try self.l.lowerExprTy(guard));
        }

        pub fn boolSwitch(self: *const MatchTreeCtx, cond: LIR.LocalId, then: LIR.CFStmtId, els: LIR.CFStmtId) Common.LowerError!LIR.CFStmtId {
            return try self.l.boolSwitchNoContinuation(self.where, cond, then, els);
        }
    };

    fn joinJump(self: *Lowerer, where: LowerSite, join_id: LIR.JoinPointId) Common.LowerError!LIR.CFStmtId {
        return try self.result.store.addCFStmt(.{ .jump = .{ .target = join_id } }, where.glue());
    }

    fn patternMissJump(self: *Lowerer, where: LowerSite, miss: ?PatternMiss) Common.LowerError!LIR.CFStmtId {
        const miss_info = miss orelse Common.invariant("refutable pattern lowering had no miss target");
        return try self.result.store.addCFStmt(.{ .jump = .{ .target = miss_info.join_id } }, where.glue());
    }

    const LiftedPatternRefutabilityAdapter = struct {
        pub const PatternId = Lifted.PatId;

        lowerer: *Lowerer,

        pub fn patternClass(self: @This(), pat_id: PatternId) PatternRefutability.PatternClass {
            const pat_data = self.lowerer.pat(pat_id);
            return switch (pat_data.data) {
                .bind,
                .wildcard,
                => .cannot_miss,
                .as,
                .nominal,
                => .child,
                .record => .record,
                .tuple => .sequence,
                .list => .list,
                .tag,
                .int_lit,
                .dec_lit,
                .frac_f32_lit,
                .frac_f64_lit,
                .str_lit,
                .str_pattern,
                => .can_miss,
            };
        }

        pub fn child(self: @This(), pat_id: PatternId) PatternId {
            const pat_data = self.lowerer.pat(pat_id);
            return switch (pat_data.data) {
                .as => |as| as.pattern,
                .nominal => |inner| inner,
                .bind,
                .wildcard,
                .record,
                .tuple,
                .list,
                .tag,
                .int_lit,
                .dec_lit,
                .frac_f32_lit,
                .frac_f64_lit,
                .str_lit,
                .str_pattern,
                => unreachable, // PatternRefutability calls child only after patternClass reports .child
            };
        }

        pub fn sequenceLen(self: @This(), pat_id: PatternId) usize {
            const pat_data = self.lowerer.pat(pat_id);
            const items = pat_data.data.tuple;
            return self.lowerer.solved.lifted.patSpan(items).len;
        }

        pub fn sequenceChild(self: @This(), pat_id: PatternId, index: usize) PatternId {
            const pat_data = self.lowerer.pat(pat_id);
            const items = pat_data.data.tuple;
            return GuardedList.at(self.lowerer.solved.lifted.patSpan(items), index);
        }

        pub fn recordLen(self: @This(), pat_id: PatternId) usize {
            const pat_data = self.lowerer.pat(pat_id);
            const fields = pat_data.data.record;
            return self.lowerer.solved.lifted.recordDestructSpan(fields).len;
        }

        pub fn recordChild(self: @This(), pat_id: PatternId, index: usize) PatternId {
            const pat_data = self.lowerer.pat(pat_id);
            const fields = pat_data.data.record;
            return GuardedList.at(self.lowerer.solved.lifted.recordDestructSpan(fields), index).pattern;
        }

        pub fn listFixedLen(self: @This(), pat_id: PatternId) usize {
            const pat_data = self.lowerer.pat(pat_id);
            const list = pat_data.data.list;
            return list.patterns.len;
        }

        pub fn listHasRest(self: @This(), pat_id: PatternId) bool {
            const pat_data = self.lowerer.pat(pat_id);
            const list = pat_data.data.list;
            return list.rest.get() != null;
        }

        pub fn listRestPattern(self: @This(), pat_id: PatternId) ?PatternId {
            const pat_data = self.lowerer.pat(pat_id);
            const list = pat_data.data.list;
            return list.rest.get().?.pattern.get();
        }
    };

    fn patternCanMiss(self: *Lowerer, pat_id: Lifted.PatId) Allocator.Error!bool {
        return PatternRefutability.canMiss(LiftedPatternRefutabilityAdapter, .{ .lowerer = self }, self.allocator, pat_id);
    }

    fn lowerPatternThen(self: *Lowerer, where: LowerSite, pat_id: Lifted.PatId, source: LIR.LocalId, on_match: LIR.CFStmtId, miss: ?PatternMiss, continuation: LIR.CFStmtId) Common.LowerError!LIR.CFStmtId {
        return try self.lowerPatternThenAtType(where, pat_id, try self.lowerPatTy(pat_id), source, on_match, miss, continuation);
    }

    fn lowerPatternThenAtType(self: *Lowerer, where: LowerSite, pat_id: Lifted.PatId, pat_ty: Type.TypeId, source: LIR.LocalId, on_match: LIR.CFStmtId, miss: ?PatternMiss, continuation: LIR.CFStmtId) Common.LowerError!LIR.CFStmtId {
        return try self.runPatternLowering(where, .{
            .lowering = .test_then,
            .pat = pat_id,
            .ty = pat_ty,
            .source = source,
            .next = on_match,
            .miss = miss,
            .continuation = continuation,
        });
    }

    fn bindPattern(self: *Lowerer, where: LowerSite, pat_id: Lifted.PatId, source: LIR.LocalId, next: LIR.CFStmtId) Common.LowerError!LIR.CFStmtId {
        return try self.bindPatternAtType(where, pat_id, try self.lowerPatTy(pat_id), source, next);
    }

    fn bindPatternAtType(self: *Lowerer, where: LowerSite, pat_id: Lifted.PatId, pat_ty: Type.TypeId, source: LIR.LocalId, next: LIR.CFStmtId) Common.LowerError!LIR.CFStmtId {
        return try self.runPatternLowering(where, .{
            .lowering = .bind,
            .pat = pat_id,
            .ty = pat_ty,
            .source = source,
            .next = next,
        });
    }

    /// How a pattern lowers: testing it, continuing at its `next` on a match
    /// and at its miss otherwise, or binding an irrefutable pattern's locals.
    const PatternLowering = enum { test_then, bind };

    /// A pattern being lowered in front of `next`. A pattern's statements
    /// are built back to front around its subpatterns', and each unfinished
    /// pattern waits on an explicit stack while a subpattern is lowered, so
    /// pattern nesting never becomes native call depth.
    const PatternTask = struct {
        lowering: PatternLowering,
        pat: Lifted.PatId,
        ty: Type.TypeId,
        source: LIR.LocalId,
        /// Where a match continues.
        next: LIR.CFStmtId,
        miss: ?PatternMiss = null,
        continuation: LIR.CFStmtId = undefined,

        cursor: u8 = 0,
        /// The next part, counting down.
        index: usize = 0,
        current: LIR.CFStmtId = undefined,
        source_ty: Type.TypeId = undefined,
        variant_index: layout.VariantIndex = undefined,
        /// The part being lowered: its local, type, and field index.
        part_local: LIR.LocalId = undefined,
        part_ty: Type.TypeId = undefined,
        part_field: u32 = undefined,
        /// A list pattern's length.
        len_local: LIR.LocalId = undefined,
        /// A list pattern's captured rest slice.
        rest_local: LIR.LocalId = undefined,
        source_layout: layout.Idx = undefined,
    };

    const PatternStep = union(enum) {
        call: PatternTask,
        /// Replace the current pattern with another.
        tail: PatternTask,
        ret: LIR.CFStmtId,
    };

    fn runPatternLowering(self: *Lowerer, where: LowerSite, root: PatternTask) Common.LowerError!LIR.CFStmtId {
        var frames: std.ArrayList(PatternTask) = .empty;
        defer frames.deinit(self.allocator);
        try frames.append(self.allocator, root);
        var input: ?LIR.CFStmtId = null;
        while (true) {
            const task = &frames.items[frames.items.len - 1];
            const step = try self.stepPattern(where, task, input);
            input = null;
            switch (step) {
                .call => |child| try frames.append(self.allocator, child),
                .tail => |next_task| task.* = next_task,
                .ret => |stmt| {
                    _ = frames.pop();
                    if (frames.items.len == 0) return stmt;
                    input = stmt;
                },
            }
        }
    }

    /// The same lowering of a subpattern, continuing at `next`.
    fn subpatternTask(task: *const PatternTask, sub_pat: Lifted.PatId, ty: Type.TypeId, source: LIR.LocalId, next: LIR.CFStmtId) PatternTask {
        return .{
            .lowering = task.lowering,
            .pat = sub_pat,
            .ty = ty,
            .source = source,
            .next = next,
            .miss = task.miss,
            .continuation = task.continuation,
        };
    }

    fn stepPattern(self: *Lowerer, where: LowerSite, task: *PatternTask, input: ?LIR.CFStmtId) Common.LowerError!PatternStep {
        const pat_data = self.pat(task.pat).data;
        switch (pat_data) {
            .bind => |local| switch (task.lowering) {
                .bind => return .{ .ret = try self.bindLocalFromTyped(where, local, task.ty, task.source, task.next) },
                .test_then => {
                    task.lowering = .bind;
                    return .{ .tail = task.* };
                },
            },
            .wildcard => return .{ .ret = task.next },
            .as => |as| {
                const inner = input orelse return .{ .call = subpatternTask(task, as.pattern, task.ty, task.source, task.next) };
                return .{ .ret = try self.bindLocalFromTyped(where, as.local, task.ty, task.source, inner) };
            },
            .record, .tuple => return try self.stepStructPattern(where, task, input),
            .tag => |tag| return try self.stepTagPayloadPatterns(where, task, input, tag.name, tag.payloads),
            .list => |list| switch (task.lowering) {
                // Only an irrefutable list pattern reaches binding: `[.. as rest]`
                // binds the whole list (aliasing the source); `[..]` binds nothing.
                .bind => {
                    const rest = list.rest.get() orelse return .{ .ret = task.next };
                    const rest_pattern = rest.pattern.get() orelse return .{ .ret = task.next };
                    task.pat = rest_pattern;
                    return .{ .tail = task.* };
                },
                .test_then => return try self.stepListPattern(where, task, input, list),
            },
            .nominal => |inner| {
                if (input) |matched| {
                    return .{ .ret = try self.assignNominalPatternBoundaryAtTypes(where, task.part_local, task.part_ty, task.source, task.ty, task.source_layout, matched) };
                }
                task.source_layout = self.result.store.getLocal(task.source).layout_idx;
                task.part_ty = try self.nominalPatternBackingType(task.ty, inner);
                task.part_local = try self.addLocalForLayout(try self.layoutOfType(task.part_ty));
                return .{ .call = subpatternTask(task, inner, task.part_ty, task.part_local, task.next) };
            },
            .int_lit, .dec_lit, .frac_f32_lit, .frac_f64_lit, .str_lit, .str_pattern => switch (task.lowering) {
                .bind => return .{ .ret = task.next },
                .test_then => return .{
                    .ret = switch (pat_data) {
                        .int_lit => |value| try self.lowerLiteralPatternThen(where, task.source, task.ty, .{ .int_lit = value }, task.next, task.miss),
                        .dec_lit => |value| try self.lowerLiteralPatternThen(where, task.source, task.ty, .{ .dec_lit = value }, task.next, task.miss),
                        .frac_f32_lit => |value| try self.lowerLiteralPatternThen(where, task.source, task.ty, .{ .frac_f32_lit = value }, task.next, task.miss),
                        .frac_f64_lit => |value| try self.lowerLiteralPatternThen(where, task.source, task.ty, .{ .frac_f64_lit = value }, task.next, task.miss),
                        .str_lit => |value| try self.lowerLiteralPatternThen(where, task.source, task.ty, .{ .str_lit = value }, task.next, task.miss),
                        .str_pattern => |str| try self.lowerStrPatternThen(where, str, task.source, task.next, task.miss),
                        .bind, .wildcard, .as, .record, .tuple, .tag, .list, .nominal => unreachable, // this switch is inside the literal-pattern prong
                    },
                },
            },
        }
    }

    /// A record's or tuple's subpatterns, last to first: each field is read
    /// into a local in front of its subpattern.
    fn stepStructPattern(self: *Lowerer, where: LowerSite, task: *PatternTask, input: ?LIR.CFStmtId) Common.LowerError!PatternStep {
        const pat_data = self.pat(task.pat).data;
        if (input) |lowered| {
            task.current = lowered;
            if (!self.isZstLocal(task.part_local)) {
                task.current = try self.assignTypedRefRead(
                    where,
                    task.part_local,
                    task.part_ty,
                    task.part_ty,
                    self.localFieldLayout(task.source, task.part_field),
                    LIR.RefOp.field(task.source, task.part_field),
                    task.current,
                );
            }
        } else {
            task.current = task.next;
            task.source_ty = self.storageTypeOfLocalOr(task.source, task.ty);
            task.index = switch (pat_data) {
                .record => |span| self.solved.lifted.recordDestructSpan(span).len,
                .tuple => |span| blk: {
                    const items = self.solved.lifted.patSpan(span);
                    if (items.len != self.tupleItemTypes(task.source_ty).len) Common.invariant("tuple pattern arity differed from target tuple type");
                    break :blk items.len;
                },
                .bind, .wildcard, .as, .list, .tag, .nominal, .int_lit, .dec_lit, .frac_f32_lit, .frac_f64_lit, .str_lit, .str_pattern => unreachable, // stepStructPattern is called only for record and tuple patterns
            };
        }
        if (task.index == 0) return .{ .ret = task.current };
        task.index -= 1;
        const i = task.index;
        const child_pat: Lifted.PatId = switch (pat_data) {
            .record => |span| blk: {
                const destruct = GuardedList.at(self.solved.lifted.recordDestructSpan(span), i);
                task.part_field = self.recordFieldIndex(task.source_ty, destruct.name);
                task.part_ty = GuardedList.at(self.recordFields(task.source_ty), @intCast(task.part_field)).ty;
                break :blk destruct.pattern;
            },
            .tuple => |span| blk: {
                task.part_field = @intCast(i);
                task.part_ty = GuardedList.at(self.tupleItemTypes(task.source_ty), i);
                break :blk GuardedList.at(self.solved.lifted.patSpan(span), i);
            },
            .bind, .wildcard, .as, .list, .tag, .nominal, .int_lit, .dec_lit, .frac_f32_lit, .frac_f64_lit, .str_lit, .str_pattern => unreachable, // stepStructPattern is called only for record and tuple patterns
        };
        task.part_local = try self.addTemp(task.part_ty);
        return .{ .call = subpatternTask(task, child_pat, task.part_ty, task.part_local, task.current) };
    }

    /// A tag's payload subpatterns, last to first, each payload read into a
    /// local in front of its subpattern; a tested tag then switches on its
    /// discriminant.
    fn stepTagPayloadPatterns(
        self: *Lowerer,
        where: LowerSite,
        task: *PatternTask,
        input: ?LIR.CFStmtId,
        name: Type.names.TagNameId,
        payload_span: Lifted.Span(Lifted.PatId),
    ) Common.LowerError!PatternStep {
        const payloads = self.solved.lifted.patSpan(payload_span);
        if (input) |lowered| {
            task.current = lowered;
            if (!self.isZstLocal(task.part_local)) {
                const payload_idx: ?u32 = if (payloads.len == 1) null else @as(u32, @intCast(task.index));
                task.current = try self.readTagPayload(where, task.part_local, task.part_ty, task.source, task.variant_index, payload_idx, task.current);
            }
        } else {
            task.current = task.next;
            // A tested tag's payloads read from the storage type of its source;
            // a bound tag's from the storage type of its pattern type.
            const tag_ty = self.storageTypeOfLocalOr(task.source, task.ty);
            task.variant_index = try self.tagIndexForPat(tag_ty, name, payloads);
            task.source_ty = self.storageTypeOfLocalOr(task.source, tag_ty);
            if (payloads.len != self.tagPayloadTypesByIndex(task.source_ty, task.variant_index).len) {
                Common.invariant("tag pattern payload arity differed from target tag type");
            }
            task.index = payloads.len;
        }
        if (task.index == 0) return .{ .ret = switch (task.lowering) {
            .bind => task.current,
            .test_then => try self.discriminantSwitch(where, task.source, task.variant_index, task.current, try self.patternMissJump(where, task.miss), false),
        } };
        task.index -= 1;
        task.part_ty = GuardedList.at(self.tagPayloadTypesByIndex(task.source_ty, task.variant_index), task.index);
        task.part_local = try self.addTemp(task.part_ty);
        return .{ .call = subpatternTask(task, GuardedList.at(payloads, task.index), task.part_ty, task.part_local, task.current) };
    }

    /// Cursor states of a tested list pattern.
    const ListPatternCursor = enum(u8) {
        start,
        /// The captured rest bound.
        rest,
        /// A fixed element's subpattern lowered.
        element,
    };

    /// Lower a list pattern as a sequence of tests that all share a single
    /// `miss` target: a length test, then one extracted-and-matched element per
    /// fixed pattern, then the optional captured rest slice. Because every miss
    /// jumps to the one shared join, the lowered control flow is linear in the
    /// pattern's size rather than duplicating the remainder of the match per
    /// element.
    fn stepListPattern(self: *Lowerer, where: LowerSite, task: *PatternTask, input: ?LIR.CFStmtId, list: Lifted.ListPattern) Common.LowerError!PatternStep {
        const elems = self.solved.lifted.patSpan(list.patterns);
        const elem_ty = self.listElemType(task.ty);
        const fixed_count: i64 = @intCast(elems.len);
        const rest_index: ?u32 = if (list.rest.get()) |rest| rest.index else null;
        switch (@as(ListPatternCursor, @fromBackingInt(task.cursor))) {
            ListPatternCursor.start => {
                if (elems.len == 0) {
                    if (list.rest.get()) |rest| {
                        if (rest.pattern.get()) |rest_pattern| {
                            return .{ .tail = .{ .lowering = .bind, .pat = rest_pattern, .ty = try self.lowerPatTy(rest_pattern), .source = task.source, .next = task.next } };
                        }
                        return .{ .ret = task.next };
                    }
                }

                // The list length is read by the length test, by the indices of fixed
                // elements that match from the back, and by the rest slice. It is
                // assigned once at the head of the chain so every reader sees it.
                task.len_local = try self.addLocalForLayout(.u64);
                task.current = task.next;
                task.index = elems.len;

                // The captured rest binds the slice between the matched front and back
                // elements. `[.. as rest]` with no fixed elements is the whole list and
                // simply aliases the source; a bare `..` binds nothing.
                if (list.rest.get()) |rest| {
                    if (rest.pattern.get()) |rest_pattern| {
                        task.cursor = @backingInt(ListPatternCursor.rest);
                        if (elems.len == 0) {
                            task.rest_local = task.source;
                        } else {
                            task.rest_local = try self.addLocalForLayout(self.result.store.getLocal(task.source).layout_idx);
                        }
                        return .{ .call = .{ .lowering = .bind, .pat = rest_pattern, .ty = task.ty, .source = task.rest_local, .next = task.current } };
                    }
                }
            },
            ListPatternCursor.rest => {
                task.current = input.?;
                if (elems.len != 0) {
                    const rest = list.rest.get().?;
                    // rest = sublist(source, { len: len - fixed_count, start: rest.index })
                    const keep_len = try self.addLocalForLayout(.u64);
                    task.current = try self.assignListRest(where, task.rest_local, task.source, @intCast(rest.index), keep_len, task.current);
                    task.current = try self.lenMinusConst(where, keep_len, task.len_local, fixed_count, task.current);
                }
            },
            ListPatternCursor.element => {
                const i = task.index;
                task.current = input.?;
                const index_local = try self.addLocalForLayout(.u64);
                task.current = try self.assignBinaryLowLevel(where, task.part_local, .list_get_unsafe, task.source, index_local, task.current);
                const matches_from_back = if (rest_index) |ri| i >= ri else false;
                if (matches_from_back) {
                    // Elements after the rest are indexed relative to the end:
                    // len - (fixed_count - i).
                    task.current = try self.lenMinusConst(where, index_local, task.len_local, fixed_count - @as(i64, @intCast(i)), task.current);
                } else {
                    task.current = try self.assignU64Literal(where, index_local, @intCast(i), task.current);
                }
            },
        }

        if (task.index != 0) {
            task.index -= 1;
            task.cursor = @backingInt(ListPatternCursor.element);
            task.part_local = try self.addTemp(elem_ty);
            return .{ .call = subpatternTask(task, GuardedList.at(elems, task.index), elem_ty, task.part_local, task.current) };
        }

        // Length test at the head: an exact match needs `len == fixed_count`; a
        // pattern with a rest needs `len >= fixed_count`.
        const required = try self.addLocalForLayout(.u64);
        const cond = try self.addLocalForLayout(.bool);
        const cmp_op: LIR.LowLevel = if (list.rest.get() == null) .num_is_eq else .num_is_gte;
        const length_check = try self.boolSwitchNoContinuation(where, cond, task.current, try self.patternMissJump(where, task.miss));
        var head = try self.assignBinaryLowLevel(where, cond, cmp_op, task.len_local, required, length_check);
        head = try self.assignU64Literal(where, required, fixed_count, head);
        head = try self.assignUnaryLowLevel(where, task.len_local, .list_len, task.source, head);
        return .{ .ret = head };
    }

    const LiteralPattern = union(enum) {
        int_lit: can.CIR.IntValue,
        dec_lit: builtins.dec.RocDec,
        frac_f32_lit: f32,
        frac_f64_lit: f64,
        str_lit: Lifted.StringLiteralId,
    };

    fn lowerLiteralPatternThen(
        self: *Lowerer,
        where: LowerSite,
        source: LIR.LocalId,
        ty: Type.TypeId,
        literal: LiteralPattern,
        on_match: LIR.CFStmtId,
        miss: ?PatternMiss,
    ) Common.LowerError!LIR.CFStmtId {
        const lit_local = try self.addTemp(ty);
        const eq_local = try self.addLocalForLayout(.bool);
        const switch_stmt = try self.boolSwitchNoContinuation(where, eq_local, on_match, try self.patternMissJump(where, miss));
        const compare = try self.lowerEqLocalsInto(where, eq_local, source, lit_local, ty, false, switch_stmt);
        return try self.lowerLiteralInto(where, lit_local, literal, compare);
    }

    fn lowerLiteralInto(self: *Lowerer, where: LowerSite, target: LIR.LocalId, literal: LiteralPattern, next: LIR.CFStmtId) Common.LowerError!LIR.CFStmtId {
        return switch (literal) {
            .int_lit => |value| try self.result.store.addCFStmt(.{ .assign_literal = .{
                .target = target,
                .value = .{ .i128_literal = try self.result.store.addStmtRow(LIR.I128Literal, .{ .value = value.toI128(), .layout_idx = self.result.store.getLocal(target).layout_idx }) },
                .next = next,
            } }, where.source()),
            .dec_lit => |value| try self.result.store.addCFStmt(.{ .assign_literal = .{
                .target = target,
                .value = .{ .dec_literal = value.num },
                .next = next,
            } }, where.source()),
            .frac_f32_lit => |value| try self.result.store.addCFStmt(.{ .assign_literal = .{
                .target = target,
                .value = .{ .f32_literal = value },
                .next = next,
            } }, where.source()),
            .frac_f64_lit => |value| try self.result.store.addCFStmt(.{ .assign_literal = .{
                .target = target,
                .value = .{ .f64_literal = value },
                .next = next,
            } }, where.source()),
            .str_lit => |value| blk: {
                break :blk try self.result.store.addCFStmt(.{ .assign_literal = .{
                    .target = target,
                    .value = .{ .str_literal = try self.lirStrLiteral(value) },
                    .next = next,
                } }, where.source());
            },
        };
    }

    fn assignU64Literal(self: *Lowerer, where: LowerSite, target: LIR.LocalId, value: i64, next: LIR.CFStmtId) Common.LowerError!LIR.CFStmtId {
        return try self.result.store.addCFStmt(.{ .assign_literal = .{
            .target = target,
            .value = .{ .i64_literal = .{ .value = value, .layout_idx = .u64 } },
            .next = next,
        } }, where.source());
    }

    fn assignBinaryLowLevel(
        self: *Lowerer,
        where: LowerSite,
        target: LIR.LocalId,
        op: LIR.LowLevel,
        lhs: LIR.LocalId,
        rhs: LIR.LocalId,
        next: LIR.CFStmtId,
    ) Common.LowerError!LIR.CFStmtId {
        const args = [_]LIR.LocalId{ lhs, rhs };
        return try self.result.store.addCFStmt(.{ .assign_low_level = .{
            .target = target,
            .op = op,
            .rc_effect = try self.result.store.addRcEffect(op.rcEffect()),
            .args = try self.result.store.addLocalSpan(&args),
            .next = next,
        } }, where.source());
    }

    /// Emit `target = list_sublist(source, { len: len_local, start })`, the
    /// rest of a list pattern: the items after its `start` leading patterns,
    /// `len_local` of them. The `{ len, start }` record is in field-name
    /// order, as `List.sublist` takes it.
    fn assignListRest(self: *Lowerer, where: LowerSite, target: LIR.LocalId, source: LIR.LocalId, start: i64, len_local: LIR.LocalId, next: LIR.CFStmtId) Common.LowerError!LIR.CFStmtId {
        const range = try self.addLocalForLayout(try self.listRestRangeLayout());
        const start_local = try self.addLocalForLayout(.u64);
        const sublist = try self.assignBinaryLowLevel(where, target, .list_sublist, source, range, next);
        const build_range = try self.result.store.addCFStmt(.{ .assign_struct = .{
            .target = range,
            .fields = try self.result.store.addLocalSpan(&.{ len_local, start_local }),
            .next = sublist,
        } }, where.source());
        return try self.assignU64Literal(where, start_local, start, build_range);
    }

    /// The `{ len, start }` record layout of a list rest pattern's sublist.
    /// The coordinator creates it the first time it prepares or lowers a bound
    /// rest pattern; a worker only reads it, since workers never add layouts.
    fn listRestRangeLayout(self: *Lowerer) Common.LowerError!layout.Idx {
        if (self.list_rest_range_layout) |existing| return existing;
        if (self.worker_callback) self.missingWorkerPreparation("Solved-LIR worker referenced an unprepared list rest range layout");
        const created = try self.result.layouts.putStructFields(&.{
            .{ .index = 0, .layout = .u64 },
            .{ .index = 1, .layout = .u64 },
        });
        self.list_rest_range_layout = created;
        return created;
    }

    /// Emit `target = len_local - value` using a fresh u64 literal operand.
    fn lenMinusConst(self: *Lowerer, where: LowerSite, target: LIR.LocalId, len_local: LIR.LocalId, value: i64, next: LIR.CFStmtId) Common.LowerError!LIR.CFStmtId {
        const operand = try self.addLocalForLayout(.u64);
        const subtract = try self.assignBinaryLowLevel(where, target, .num_int_sub_wrap, len_local, operand, next);
        return try self.assignU64Literal(where, operand, value, subtract);
    }

    fn nominalPatternBackingType(
        self: *Lowerer,
        nominal_ty: Type.TypeId,
        inner: Lifted.PatId,
    ) Common.LowerError!Type.TypeId {
        const content = self.types.get(nominal_ty);
        if (content == .named) return (content.named.backing.get() orelse Common.invariant("nominal pattern target had no runtime backing")).ty;
        if (content == .box) return content.box;
        return try self.lowerPatTy(inner);
    }

    fn assignNominalPatternBoundaryAtTypes(
        self: *Lowerer,
        where: LowerSite,
        backing_target: LIR.LocalId,
        backing_ty: Type.TypeId,
        source: LIR.LocalId,
        nominal_ty: Type.TypeId,
        source_layout: layout.Idx,
        next: LIR.CFStmtId,
    ) Common.LowerError!LIR.CFStmtId {
        const backing_layout = self.result.store.getLocal(backing_target).layout_idx;
        if (backing_layout == source_layout) return try self.assignLocal(where, backing_target, source, next);

        const backing_content = self.result.layouts.getLayout(backing_layout);
        const source_content = self.result.layouts.getLayout(source_layout);
        const backing_is_box = backing_content.tag == .box or backing_content.tag == .box_of_zst;
        const source_is_box = source_content.tag == .box or source_content.tag == .box_of_zst;
        if (!backing_is_box and !source_is_box) {
            const backing_runtime_ty = self.runtimeBackingType(backing_ty);
            const nominal_runtime_ty = self.runtimeBackingType(nominal_ty);
            const backing_runtime = self.types.get(backing_runtime_ty);
            const nominal_runtime = self.types.get(nominal_runtime_ty);
            if (backing_runtime == .record and nominal_runtime == .record) {
                return try self.assignRecordBoundary(where, backing_target, backing_runtime.record, source, nominal_runtime.record, next);
            }
            if (backing_runtime == .tuple and nominal_runtime == .tuple) {
                return try self.assignTupleBoundary(where, backing_target, backing_runtime.tuple, source, nominal_runtime.tuple, next);
            }
            if (backing_runtime == .tag_union and nominal_runtime == .tag_union) {
                return try self.assignTagUnionBoundary(where, backing_target, backing_runtime.tag_union, source, nominal_runtime.tag_union, next);
            }
        }

        return try self.assignNominalBoundary(where, backing_target, source, source_layout, next);
    }
    fn lowerStrPatternThen(
        self: *Lowerer,
        where: LowerSite,
        str: Lifted.StrPattern,
        source: LIR.LocalId,
        on_match: LIR.CFStmtId,
        miss: ?PatternMiss,
    ) Common.LowerError!LIR.CFStmtId {
        const arm = try self.lowerStrPatternArm(where, str, on_match);
        return try self.result.store.addCFStmt(.{ .str_match = .{
            .source = source,
            .on_match = arm.on_match,
            .on_miss = try self.patternMissJump(where, miss),
            .data = try self.result.store.addStmtRow(LIR.StrMatchData, .{
                .prefix = arm.prefix,
                .steps = arm.steps,
                .end = arm.end,
            }),
        } }, where.source());
    }

    fn lowerStrPatternArm(
        self: *Lowerer,
        where: LowerSite,
        str: Lifted.StrPattern,
        on_match: LIR.CFStmtId,
    ) Common.LowerError!LIR.StrMatchArm {
        const input_steps = self.solved.lifted.strPatternStepSpan(str.steps);
        const lir_steps = try self.allocator.alloc(LIR.StrMatchStep, input_steps.len);
        defer self.allocator.free(lir_steps);

        for (0..input_steps.len) |index| {
            const input_step = GuardedList.at(input_steps, index);
            const lir_step = &lir_steps[index];
            lir_step.* = .{
                .capture = if (input_step.capture.get()) |capture|
                    .{ .view = try self.addTemp(try self.lowerPatTy(capture)) }
                else
                    .discard,
                .delimiter = try self.lirStrLiteral(input_step.delimiter),
            };
        }

        var match_body = on_match;
        var index = input_steps.len;
        while (index > 0) {
            index -= 1;
            if (GuardedList.at(input_steps, index).capture.get()) |capture| {
                const capture_local = switch (lir_steps[index].capture) {
                    .view => |local| local,
                    .discard => Common.invariant("string-pattern capture step lowered without a capture local"),
                };
                match_body = try self.bindPattern(where, capture, capture_local, match_body);
            }
        }

        return .{
            .prefix = try self.lirStrLiteral(str.prefix),
            .steps = try self.result.store.addStrMatchSteps(lir_steps),
            .end = switch (str.end) {
                .exact => .exact,
                .tail => .tail,
            },
            .on_match = match_body,
        };
    }

    fn bindPatternOrCrash(
        self: *Lowerer,
        where: LowerSite,
        pat_id: Lifted.PatId,
        source: LIR.LocalId,
        next: LIR.CFStmtId,
        comptime_site: ?Lifted.ComptimeSiteId,
    ) Common.LowerError!LIR.CFStmtId {
        if (!try self.patternCanMiss(pat_id)) return try self.bindPattern(where, pat_id, source, next);

        const miss = PatternMiss{ .join_id = self.freshJoinPointId() };
        const crash = if (comptime_site) |site|
            try self.result.store.addCFStmt(try self.comptimeExhaustivenessFailed(site), where.glue())
        else
            try self.patternMatchFailed(where);
        const matched = try self.lowerPatternThen(where, pat_id, source, next, miss, next);
        return try self.result.store.addCFStmt(.{ .join = .{
            .id = miss.join_id,
            .params = LIR.LocalSpan.empty(),
            .body = crash,
            .remainder = matched,
        } }, where.glue());
    }

    /// The terminal of a failed match or destructure with no compile-time
    /// exhaustiveness site: the crash every strategy reports for a value no
    /// pattern matches.
    fn patternMatchFailed(self: *Lowerer, where: LowerSite) Common.LowerError!LIR.CFStmtId {
        return try self.result.store.addCFStmt(.{ .crash = .{
            .msg = .{ .literal = try self.result.store.insertString("pattern match failed") },
        } }, where.glue());
    }

    /// Lower `target = lhs == rhs` (or `!=` when negated) at type `ty`,
    /// continuing at `next`, through the shared structural-equality walker,
    /// whose explicit frame stack keeps type nesting from becoming native
    /// call depth.
    fn lowerEqLocalsInto(self: *Lowerer, where: LowerSite, target: LIR.LocalId, lhs: LIR.LocalId, rhs: LIR.LocalId, ty: Type.TypeId, negated: bool, next: LIR.CFStmtId) Common.LowerError!LIR.CFStmtId {
        return try EqWalk.lower(.{ .l = self, .where = where }, .{ .target = target, .lhs = lhs, .rhs = rhs, .ty = ty, .negated = negated, .next = next });
    }

    const EqWalk = value_rules.structural.EqLower(EqLowering);
    const StructuralComponent = value_rules.structural.Component(Type.TypeId);

    /// Solved types as the shared structural-equality walker lowers them.
    const EqLowering = struct {
        l: *Lowerer,
        where: LowerSite,

        pub const Ty = Type.TypeId;
        pub const Local = LIR.LocalId;
        pub const Stmt = LIR.CFStmtId;
        pub const WalkError = Common.LowerError;
        pub const Wrap = Never;
        pub const TagUnion = Type.Span;
        pub const SwitchBranch = LIR.CFSwitchBranch;
        /// Both ends write the result before the comparison's continuation.
        pub const Outcome = struct { equal: LIR.CFStmtId, unequal: LIR.CFStmtId };
        pub const PayloadOperands = struct { lhs: LIR.LocalId, rhs: LIR.LocalId, ty: Type.TypeId };

        pub fn allocator(ctx: EqLowering) Allocator {
            return ctx.l.allocator;
        }

        pub fn eqStep(ctx: EqLowering, request: EqWalk.Request) Common.LowerError!EqWalk.Step {
            const l = ctx.l;
            return switch (l.types.get(request.ty)) {
                .primitive => |primitive| .{ .done = try l.lowerPrimitiveEqLocalsInto(ctx.where, request.target, request.lhs, request.rhs, primitive, request.negated, request.next) },
                .zst => .always_equal,
                .hole => Common.invariant("structural equality reached a demand hole"),
                .named => |named| .{ .retarget = (named.backing.get() orelse Common.invariant("named equality reached direct LIR without runtime backing")).ty },
                .record => |fields| .{ .components = try ctx.fieldComponents(l.types.fieldSpan(fields)) },
                .capture_record => |fields| .{ .components = try ctx.fieldComponents(l.types.captureFieldSpan(fields)) },
                .tuple => |items| blk: {
                    const item_tys = l.types.span(items);
                    const components = try l.allocator.alloc(StructuralComponent, item_tys.len);
                    for (components, 0..) |*component, index| component.* = .{ .ty = GuardedList.at(item_tys, index), .field_index = @intCast(index) };
                    break :blk .{ .components = components };
                },
                .tag_union => |tags| .{ .tag_union = tags },
                .list, .box, .callable, .erased_fn, .erased_capture_ptr => Common.invariant("non-structural equality reached direct LIR structural equality lowering"),
            };
        }

        /// The components of a record or capture record; `fields` is any
        /// span whose entries carry a `ty`.
        fn fieldComponents(ctx: EqLowering, fields: anytype) Common.LowerError![]const StructuralComponent {
            const components = try ctx.l.allocator.alloc(StructuralComponent, fields.len);
            for (components, 0..) |*component, index| component.* = .{ .ty = GuardedList.at(fields, index).ty, .field_index = @intCast(index) };
            return components;
        }

        pub fn wrapRequest(_: EqLowering, wrap: Never, _: EqWalk.Request) EqWalk.Request {
            switch (wrap) {}
        }

        pub fn unwrap(_: EqLowering, wrap: Never, _: EqWalk.Request, _: LIR.CFStmtId) Common.LowerError!LIR.CFStmtId {
            switch (wrap) {}
        }

        pub fn releaseWrap(_: EqLowering, wrap: Never) void {
            switch (wrap) {}
        }

        pub fn outcome(ctx: EqLowering, request: EqWalk.Request) Common.LowerError!Outcome {
            return .{
                .equal = try ctx.l.assignBool(ctx.where, request.target, !request.negated, request.next),
                .unequal = try ctx.l.assignBool(ctx.where, request.target, request.negated, request.next),
            };
        }

        pub fn finishOutcome(_: EqLowering, _: EqWalk.Request, _: Outcome, body: LIR.CFStmtId) Common.LowerError!LIR.CFStmtId {
            return body;
        }

        pub fn assignBool(ctx: EqLowering, target: LIR.LocalId, value: bool, next: LIR.CFStmtId) Common.LowerError!LIR.CFStmtId {
            return try ctx.l.assignBool(ctx.where, target, value, next);
        }

        pub fn boolLocal(ctx: EqLowering) Common.LowerError!LIR.LocalId {
            return try ctx.l.addLocalForLayout(.bool);
        }

        pub fn componentLocal(ctx: EqLowering, ty: Type.TypeId) Common.LowerError!LIR.LocalId {
            return try ctx.l.addTemp(ty);
        }

        pub fn isZstLocal(ctx: EqLowering, local: LIR.LocalId) bool {
            return ctx.l.isZstLocal(local);
        }

        pub fn readField(ctx: EqLowering, dest: LIR.LocalId, source: LIR.LocalId, field_index: u32, next: LIR.CFStmtId) Common.LowerError!LIR.CFStmtId {
            return try ctx.l.assignRefRead(ctx.where, dest, ctx.l.localFieldLayout(source, field_index), LIR.RefOp.field(source, field_index), next);
        }

        pub fn boolSwitch(ctx: EqLowering, cond: LIR.LocalId, then: LIR.CFStmtId, otherwise: LIR.CFStmtId) Common.LowerError!LIR.CFStmtId {
            return try ctx.l.boolSwitchNoContinuation(ctx.where, cond, then, otherwise);
        }

        pub fn discriminantLocal(ctx: EqLowering) Common.LowerError!LIR.LocalId {
            return try ctx.l.addLocalForLayout(.u32);
        }

        pub fn readDiscriminant(ctx: EqLowering, dest: LIR.LocalId, source: LIR.LocalId, next: LIR.CFStmtId) Common.LowerError!LIR.CFStmtId {
            return try ctx.l.addAssignRef(ctx.where.source(), dest, LIR.RefOp.discriminant(source), next);
        }

        pub fn discriminantsEqual(ctx: EqLowering, target: LIR.LocalId, lhs: LIR.LocalId, rhs: LIR.LocalId, next: LIR.CFStmtId) Common.LowerError!LIR.CFStmtId {
            const eq_op: LIR.LowLevel = .num_is_eq;
            return try ctx.l.result.store.addCFStmt(.{ .assign_low_level = .{
                .target = target,
                .op = eq_op,
                .rc_effect = try ctx.l.result.store.addRcEffect(eq_op.rcEffect()),
                .args = try ctx.l.result.store.addLocalSpan(&[_]LIR.LocalId{ lhs, rhs }),
                .next = next,
            } }, ctx.where.source());
        }

        pub fn discriminantSwitch(ctx: EqLowering, cond: LIR.LocalId, branches: []const LIR.CFSwitchBranch, default: LIR.CFStmtId) Common.LowerError!LIR.CFStmtId {
            return try ctx.l.discriminantSwitchStmt(ctx.where, cond, branches, default);
        }

        pub fn variantCount(ctx: EqLowering, tags: Type.Span) u32 {
            return @intCast(ctx.l.types.tagSpan(tags).len);
        }

        pub fn payloadCount(ctx: EqLowering, tags: Type.Span, variant: u32) u32 {
            return @intCast(ctx.l.types.span(GuardedList.at(ctx.l.types.tagSpan(tags), variant).payloads).len);
        }

        pub fn payloadOperands(ctx: EqLowering, tags: Type.Span, _: EqWalk.Request, variant: u32, index: u32) Common.LowerError!PayloadOperands {
            const ty = GuardedList.at(ctx.l.types.span(GuardedList.at(ctx.l.types.tagSpan(tags), variant).payloads), index);
            return .{ .lhs = try ctx.l.addTemp(ty), .rhs = try ctx.l.addTemp(ty), .ty = ty };
        }

        pub fn readPayloads(ctx: EqLowering, tags: Type.Span, request: EqWalk.Request, variant: u32, index: u32, operands: PayloadOperands, next: LIR.CFStmtId) Common.LowerError!LIR.CFStmtId {
            const payload_count = ctx.payloadCount(tags, variant);
            const payload_idx: ?u32 = if (payload_count == 1) null else index;
            var current = next;
            if (!ctx.l.isZstLocal(operands.rhs)) {
                current = try ctx.l.assignRefRead(ctx.where, operands.rhs, ctx.l.localTagPayloadLayout(request.rhs, variant, payload_idx), tagPayloadRefOp(request.rhs, @intCast(variant), payload_idx), current);
            }
            if (!ctx.l.isZstLocal(operands.lhs)) {
                current = try ctx.l.assignRefRead(ctx.where, operands.lhs, ctx.l.localTagPayloadLayout(request.lhs, variant, payload_idx), tagPayloadRefOp(request.lhs, @intCast(variant), payload_idx), current);
            }
            return current;
        }
    };

    fn tagPayloadRefOp(source: LIR.LocalId, variant_index: layout.VariantIndex, payload_idx: ?u32) LIR.RefOp {
        return if (payload_idx) |index| LIR.RefOp.tagPayload(source, index, variant_index, variant_index) else LIR.RefOp.tagPayloadStruct(source, variant_index, variant_index);
    }

    fn discriminantSwitchStmt(self: *Lowerer, where: LowerSite, cond: LIR.LocalId, branches: []const LIR.CFSwitchBranch, default: LIR.CFStmtId) Common.LowerError!LIR.CFStmtId {
        return try self.result.store.addCFStmt(.{ .switch_stmt = .{
            .cond = cond,
            .branches = try self.result.store.addCFSwitchBranches(branches),
            .default_branch = default,
            .continuation = null,
        } }, where.glue());
    }

    fn lowerPrimitiveEqLocalsInto(
        self: *Lowerer,
        where: LowerSite,
        target: LIR.LocalId,
        lhs: LIR.LocalId,
        rhs: LIR.LocalId,
        primitive: MonoType.Primitive,
        negated: bool,
        next: LIR.CFStmtId,
    ) Common.LowerError!LIR.CFStmtId {
        if (primitive == .bool) {
            return try self.lowerBoolEqLocalsInto(where, target, lhs, rhs, negated, next);
        }

        // SIMD leaves participate in structural equality, but scalar numeric
        // equality operations do not accept vector operands. Compare the full
        // 128-bit representation explicitly so every LIR consumer observes all
        // lanes through the existing U128 equality operation.
        if (primitive == .u8x16 or primitive == .i8x16 or primitive == .u16x8 or primitive == .i16x8 or
            primitive == .u32x4 or primitive == .i32x4 or primitive == .u64x2 or primitive == .i64x2)
        {
            const lhs_bits = try self.addLocalForLayout(.u128);
            const rhs_bits = try self.addLocalForLayout(.u128);
            const compare = try self.lowerPrimitiveEqLocalsInto(where, target, lhs_bits, rhs_bits, .u128, negated, next);
            const lower_rhs = try self.result.store.addCFStmt(.{ .assign_low_level = .{
                .target = rhs_bits,
                .op = .simd_to_u128_bits,
                .rc_effect = try self.result.store.addRcEffect(LIR.LowLevel.simd_to_u128_bits.rcEffect()),
                .args = try self.result.store.addLocalSpan(&[_]LIR.LocalId{rhs}),
                .next = compare,
            } }, where.source());
            return try self.result.store.addCFStmt(.{ .assign_low_level = .{
                .target = lhs_bits,
                .op = .simd_to_u128_bits,
                .rc_effect = try self.result.store.addRcEffect(LIR.LowLevel.simd_to_u128_bits.rcEffect()),
                .args = try self.result.store.addLocalSpan(&[_]LIR.LocalId{lhs}),
                .next = lower_rhs,
            } }, where.source());
        }
        const eq_op: LIR.LowLevel = switch (primitive) {
            .str => .str_is_eq,
            .u8, .i8, .u16, .i16, .u32, .i32, .u64, .i64, .u128, .i128, .f32, .f64, .dec => .num_is_eq,
            .u8x16, .i8x16, .u16x8, .i16x8, .u32x4, .i32x4, .u64x2, .i64x2, .bool => unreachable, // bool returned above, and SIMD vectors returned through the U128 comparison
        };
        const args = [_]LIR.LocalId{ lhs, rhs };
        const not_op: LIR.LowLevel = .bool_not;
        if (!negated) {
            return try self.result.store.addCFStmt(.{ .assign_low_level = .{
                .target = target,
                .op = eq_op,
                .rc_effect = try self.result.store.addRcEffect(eq_op.rcEffect()),
                .args = try self.result.store.addLocalSpan(&args),
                .next = next,
            } }, where.source());
        }
        const raw = try self.addLocalForLayout(.bool);
        const not_stmt = try self.result.store.addCFStmt(.{ .assign_low_level = .{
            .target = target,
            .op = not_op,
            .rc_effect = try self.result.store.addRcEffect(not_op.rcEffect()),
            .args = try self.result.store.addLocalSpan(&[_]LIR.LocalId{raw}),
            .next = next,
        } }, where.source());
        return try self.result.store.addCFStmt(.{ .assign_low_level = .{
            .target = raw,
            .op = eq_op,
            .rc_effect = try self.result.store.addRcEffect(eq_op.rcEffect()),
            .args = try self.result.store.addLocalSpan(&args),
            .next = not_stmt,
        } }, where.source());
    }

    fn lowerBoolEqLocalsInto(self: *Lowerer, where: LowerSite, target: LIR.LocalId, lhs: LIR.LocalId, rhs: LIR.LocalId, negated: bool, next: LIR.CFStmtId) Common.LowerError!LIR.CFStmtId {
        const lhs_disc = try self.addLocalForLayout(.u32);
        const rhs_disc = try self.addLocalForLayout(.u32);
        const compare = try self.lowerPrimitiveEqLocalsInto(where, target, lhs_disc, rhs_disc, .u32, negated, next);
        const read_rhs = try self.addAssignRef(where.source(), rhs_disc, LIR.RefOp.discriminant(rhs), compare);
        return try self.addAssignRef(where.source(), lhs_disc, LIR.RefOp.discriminant(lhs), read_rhs);
    }

    fn assignBool(self: *Lowerer, where: LowerSite, target: LIR.LocalId, value: bool, next: LIR.CFStmtId) Common.LowerError!LIR.CFStmtId {
        if (self.result.store.getLocal(target).layout_idx != .bool) {
            Common.invariant("boolean assignment target was not Bool layout");
        }
        const discriminant = Common.boolDiscriminant(value);
        return try self.result.store.addCFStmt(.{ .assign_tag = .{
            .target = target,
            .variant_index = discriminant,
            .discriminant = discriminant,
            .payload = null,
            .next = next,
        } }, where.source());
    }

    fn boolSwitchNoContinuation(self: *Lowerer, where: LowerSite, cond: LIR.LocalId, true_body: LIR.CFStmtId, false_body: LIR.CFStmtId) Common.LowerError!LIR.CFStmtId {
        const branches = [_]LIR.CFSwitchBranch{.{ .value = Common.bool_true_discriminant, .body = true_body }};
        return try self.result.store.addCFStmt(.{ .switch_stmt = .{
            .cond = cond,
            .branches = try self.result.store.addCFSwitchBranches(&branches),
            .default_branch = false_body,
            .continuation = null,
        } }, where.glue());
    }

    fn discriminantSwitch(
        self: *Lowerer,
        where: LowerSite,
        source: LIR.LocalId,
        discriminant: u32,
        body: LIR.CFStmtId,
        default: LIR.CFStmtId,
        default_is_cold: bool,
    ) Common.LowerError!LIR.CFStmtId {
        if (self.isZstLocal(source)) return body;
        // A union with one variant holds that variant: there is nothing to test.
        const source_layout = self.result.layouts.getLayout(self.result.store.getLocal(source).layout_idx);
        if (source_layout.tag == .tag_union and self.result.layouts.getTagUnionInfo(source_layout).variants.len == 1) {
            if (discriminant != 0) Common.invariant("discriminant switch tested a variant its one-variant union lacks");
            return body;
        }
        const disc_local = try self.addLocalForLayout(.u32);
        const branches = [_]LIR.CFSwitchBranch{.{ .value = discriminant, .body = body }};
        const switch_stmt = try self.result.store.addCFStmt(.{ .switch_stmt = .{
            .cond = disc_local,
            .branches = try self.result.store.addCFSwitchBranches(&branches),
            .default_branch = default,
            .default_is_cold = default_is_cold,
            .continuation = null,
        } }, where.glue());
        return try self.addAssignRef(where.glue(), disc_local, LIR.RefOp.discriminant(source), switch_stmt);
    }

    const LoweredExprLocals = struct {
        exprs: []Lifted.ExprId,
        ids: []LIR.LocalId,

        fn deinit(self: LoweredExprLocals, allocator: std.mem.Allocator) void {
            allocator.free(self.exprs);
            allocator.free(self.ids);
        }
    };

    const LoweredJoinExprLocals = struct {
        exprs: []Lifted.ExprId,
        ids: []?LIR.LocalId,

        fn deinit(self: LoweredJoinExprLocals, allocator: std.mem.Allocator) void {
            allocator.free(self.exprs);
            allocator.free(self.ids);
        }
    };

    fn lowerExprsToTemps(self: *Lowerer, exprs: anytype) Common.LowerError!LoweredExprLocals {
        const owned_exprs = try GuardedList.dupe(self.allocator, Lifted.ExprId, exprs);
        errdefer self.allocator.free(owned_exprs);
        const ids = try self.allocator.alloc(LIR.LocalId, owned_exprs.len);
        errdefer self.allocator.free(ids);
        for (owned_exprs, ids) |expr_id, *id| id.* = try self.addTemp(try self.operandSnapshotType(expr_id));
        return .{ .exprs = owned_exprs, .ids = ids };
    }

    /// Shaping removes item types from a borrowed interface, not from the
    /// caller's value. An operand snapshot may need its own unit if its
    /// source is rebound. Never erase its available element layout.
    fn operandSnapshotType(self: *Lowerer, expr_id: Lifted.ExprId) Common.LowerError!Type.TypeId {
        const ty = try self.lowerExprTy(expr_id);
        const expected = try self.layoutOfType(ty);
        if (!self.result.layouts.layoutHoldsHole(expected)) return ty;
        const data = self.solved.lifted.getExpr(expr_id).data;
        if (data != .local) return ty;
        const bound = self.existingLocalForTyped(data.local, ty) orelse return ty;
        const actual = self.result.store.getLocal(bound).layout_idx;
        if (actual == expected) return ty;
        if (!try self.result.layouts.acceptsAtHoles(self.allocator, actual, expected)) return ty;
        return self.boundLocalType(bound);
    }

    fn lowerExprsToTempsAtTypes(
        self: *Lowerer,
        exprs: anytype,
        tys: []const Type.TypeId,
    ) Common.LowerError!LoweredExprLocals {
        if (exprs.len != tys.len) Common.invariant("typed expression temp arity differed from expression arity");
        const owned_exprs = try GuardedList.dupe(self.allocator, Lifted.ExprId, exprs);
        errdefer self.allocator.free(owned_exprs);
        const ids = try self.allocator.alloc(LIR.LocalId, owned_exprs.len);
        errdefer self.allocator.free(ids);
        for (tys, 0..) |ty, i| ids[i] = try self.addTemp(ty);
        return .{ .exprs = owned_exprs, .ids = ids };
    }

    /// `lowerExprsToTempsAtTypes`, with each position `prelowered` supplies
    /// holding that local instead of a fresh temp.
    fn lowerExprsToTempsAtTypesReusing(
        self: *Lowerer,
        exprs: []const Lifted.ExprId,
        tys: []const Type.TypeId,
        prelowered: []const ?LIR.LocalId,
    ) Common.LowerError!LoweredExprLocals {
        if (exprs.len != tys.len or exprs.len != prelowered.len) Common.invariant("typed expression temp arity differed from expression arity");
        const owned_exprs = try self.allocator.dupe(Lifted.ExprId, exprs);
        errdefer self.allocator.free(owned_exprs);
        const ids = try self.allocator.alloc(LIR.LocalId, owned_exprs.len);
        errdefer self.allocator.free(ids);
        for (tys, prelowered, ids) |ty, local, *id| id.* = local orelse try self.addTemp(ty);
        return .{ .exprs = owned_exprs, .ids = ids };
    }

    fn lowerExprsToJoinTempsAtTypes(
        self: *Lowerer,
        params: LIR.LocalSpan,
        param_tys: []const Type.TypeId,
        exprs: anytype,
    ) Common.LowerError!LoweredJoinExprLocals {
        const param_locals = self.result.store.getLocalSpan(params);
        if (param_locals.len != exprs.len or param_tys.len != exprs.len) {
            Common.invariant("typed LIR join arg arity differed from parameter arity");
        }

        const owned_exprs = try GuardedList.dupe(self.allocator, Lifted.ExprId, exprs);
        errdefer self.allocator.free(owned_exprs);
        const ids = try self.allocator.alloc(?LIR.LocalId, owned_exprs.len);
        errdefer self.allocator.free(ids);
        for (owned_exprs, param_tys, 0..) |expr_id, param_ty, i| {
            ids[i] = if (try self.joinArgNeedsWriteAtType(GuardedList.at(param_locals, i), param_ty, expr_id))
                try self.addTemp(param_ty)
            else
                null;
        }
        return .{ .exprs = owned_exprs, .ids = ids };
    }

    fn joinArgNeedsWriteAtType(self: *Lowerer, param: LIR.LocalId, ty: Type.TypeId, expr_id: Lifted.ExprId) Common.LowerError!bool {
        const data = self.solved.lifted.getExpr(expr_id).data;
        if (data == .@"unreachable") Common.invariant("unreachable marker escaped its terminated block-final position into a direct join argument");
        if (data == .uninitialized or data == .uninitialized_payload) return false;
        if (data == .local) return (self.existingLocalForTyped(data.local, ty) orelse return true) != param;
        return true;
    }

    /// Whether an operand's alias may be emitted after the operands that
    /// follow it have been evaluated. Reading a local is order-independent:
    /// Lifted locals are bound once, and the only thing that rebinds a join
    /// parameter is a jump, which leaves the operand list rather than
    /// returning to it. Placing such an alias next to its consumer instead of
    /// ahead of a later operand's branching keeps its live range from
    /// spanning that branch, which is what otherwise costs the value a
    /// second ownership unit.
    fn operandIsPlainLocalRead(self: *const Lowerer, expr_id: Lifted.ExprId) bool {
        return self.solved.lifted.getExpr(expr_id).data == .local;
    }

    fn prependJoinParamInitializers(
        self: *Lowerer,
        where: LowerSite,
        params: LIR.LocalSpan,
        args: []const ?LIR.LocalId,
        next: LIR.CFStmtId,
    ) Common.LowerError!LIR.CFStmtId {
        const param_locals = self.result.store.getLocalSpan(params);
        if (param_locals.len != args.len) {
            Common.invariant("LIR join parameter initializer arity differed from jump argument arity");
        }

        var current = next;
        var i = args.len;
        while (i > 0) {
            i -= 1;
            const arg = args[i] orelse continue;
            self.noteErasedOwnerDefinition(GuardedList.at(param_locals, i), null);
            current = try self.result.store.addCFStmt(.{ .set_local = .{
                .target = GuardedList.at(param_locals, i),
                .value = arg,
                .mode = .initialize_join_param,
                .next = current,
            } }, where.glue());
        }
        return current;
    }

    fn addTemp(self: *Lowerer, ty: Type.TypeId) Common.LowerError!LIR.LocalId {
        const local = try self.addLocalForLayout(try self.layoutOfType(ty));
        try self.local_types.put(local, ty);
        return local;
    }

    fn addLocalForLayout(self: *Lowerer, layout_idx: layout.Idx) Common.LowerError!LIR.LocalId {
        const local = try self.result.store.addLocal(.{ .layout_idx = layout_idx });
        if (@backingInt(local) != self.erasedOwnerStateCount()) {
            Common.invariant("erased-owner provenance table diverged from the LIR local table");
        }
        try self.erased_owner_states.append(self.allocator, .pending);
        try self.noteLocal(local);
        return local;
    }

    fn typeOfLocalOr(self: *Lowerer, local: LIR.LocalId, fallback: Type.TypeId) Type.TypeId {
        return self.local_types.get(local) orelse fallback;
    }

    fn boundLocalType(self: *Lowerer, local: LIR.LocalId) Type.TypeId {
        return self.local_types.get(local) orelse Common.invariant("a bound value local lacked its producer's type");
    }

    fn setLocalName(self: *Lowerer, lir_local: LIR.LocalId, lifted_local: Lifted.LocalId) Common.LowerError!void {
        const name = self.solved.lifted.localName(lifted_local);
        try self.result.store.setLocalName(lir_local, name);
    }

    fn storageTypeOfLocalOr(self: *Lowerer, local: LIR.LocalId, fallback: Type.TypeId) Type.TypeId {
        const logical_ty = self.typeOfLocalOr(local, fallback);
        return self.layout_owner_types.get(logical_ty) orelse logical_ty;
    }

    fn localFor(self: *Lowerer, local: Lifted.LocalId) Common.LowerError!LIR.LocalId {
        return try self.localForTyped(local, try self.lowerLocalTy(local));
    }

    fn localForTyped(self: *Lowerer, local: Lifted.LocalId, ty: Type.TypeId) Common.LowerError!LIR.LocalId {
        if (try self.materializeRecordBinding(local)) |source| return source.local;
        if (self.typed_local_map.get(.{ .local = local, .ty = ty })) |existing| {
            try self.noteLocal(existing);
            return existing;
        }
        if (self.local_map.get(local)) |existing| {
            try self.noteLocal(existing);
            return existing;
        }
        if (try self.mappedLocalForMatchingLocal(local)) |existing| {
            try self.local_map.put(local, existing);
            try self.noteLocal(existing);
            return existing;
        }
        const lir_local = try self.addTemp(try self.lowerLocalTy(local));
        try self.setLocalName(lir_local, local);
        try self.local_map.put(local, lir_local);
        return lir_local;
    }

    fn bindUnboundLocal(
        self: *Lowerer,
        local: Lifted.LocalId,
    ) Common.LowerError!LIR.LocalId {
        if (self.local_map.contains(local)) Common.invariant("unbound local destination was already bound");
        const ty = try self.lowerLocalTy(local);

        // Recursive values have an explicit slot representation selected before
        // ordinary value lowering. A backwards-built lookup must reserve that
        // slot now so the recursive let later initializes the same local.
        if (self.recursive_value_locals.contains(local)) {
            const binding = try self.bindRecursiveLocalForTyped(local, ty);
            if (binding.forward_local != null) {
                Common.invariant("new recursive local slot unexpectedly required a forward local");
            }
            return binding.slot;
        }

        // LIR chains are built backwards, so a use can precede its producer.
        // Reserve the producer's solved representation; the use's destination
        // may have a different row and is converted at its typed boundary.
        const source = try self.addTemp(ty);
        try self.local_map.put(local, source);
        try self.typed_local_map.put(.{ .local = local, .ty = ty }, source);
        try self.local_types.put(source, ty);
        try self.setLocalName(source, local);
        return source;
    }

    fn mappedLocalForMatchingLocal(self: *Lowerer, local: Lifted.LocalId) Common.LowerError!?LIR.LocalId {
        var found: ?LIR.LocalId = null;
        var iterator = self.local_map.iterator();
        while (iterator.next()) |entry| {
            const other = entry.key_ptr.*;
            const existing = entry.value_ptr.*;
            if (!self.aliasedLocalMatches(local, other)) continue;
            if (!try self.liftedLocalTypesMatch(local, other)) continue;
            if (found) |previous| {
                if (previous != existing) {
                    Common.invariant("lifted local matched multiple lowered local bindings");
                }
            } else {
                found = existing;
            }
        }
        return found;
    }

    fn liftedLocalTypesMatch(self: *Lowerer, left_id: Lifted.LocalId, right_id: Lifted.LocalId) Common.LowerError!bool {
        const left = self.solved.lifted.getLocal(left_id);
        const right = self.solved.lifted.getLocal(right_id);
        return try self.solved.lifted.types.typeEql(&self.solved.lifted.names, left.ty, right.ty);
    }

    fn existingLocalForTyped(self: *Lowerer, local: Lifted.LocalId, ty: Type.TypeId) ?LIR.LocalId {
        if (self.typed_local_map.get(.{ .local = local, .ty = ty })) |existing| return existing;
        return self.local_map.get(local);
    }

    fn bindLocalForTyped(self: *Lowerer, local: Lifted.LocalId, ty: Type.TypeId) Common.LowerError!LIR.LocalId {
        const requested_layout = try self.layoutOfType(ty);
        const declared_layout = try self.layoutOfType(try self.lowerLocalTy(local));
        if (self.local_map.get(local)) |existing| {
            const existing_layout = self.result.store.getLocal(existing).layout_idx;
            if (self.layoutsMatch(existing_layout, requested_layout)) {
                try self.noteLocal(existing);
                return existing;
            }
        } else if (self.layoutsMatch(declared_layout, requested_layout)) {
            const lir_local = try self.addLocalForLayout(requested_layout);
            try self.local_types.put(lir_local, ty);
            try self.setLocalName(lir_local, local);
            try self.local_map.put(local, lir_local);
            return lir_local;
        }

        const typed = TypedLiftedLocal{ .local = local, .ty = ty };
        if (self.typed_local_map.get(typed)) |existing| {
            try self.noteLocal(existing);
            return existing;
        }

        const lir_local = try self.addTemp(ty);
        try self.setLocalName(lir_local, local);
        try self.typed_local_map.put(typed, lir_local);
        return lir_local;
    }

    const RecursiveLocalBinding = struct {
        slot: LIR.LocalId,
        forward_local: ?LIR.LocalId = null,
    };

    fn rememberRecursiveSlotLocalForType(self: *Lowerer, local: Lifted.LocalId, ty: Type.TypeId, slot: LIR.LocalId) Common.LowerError!void {
        try self.typed_local_map.put(.{ .local = local, .ty = ty }, slot);

        const slot_ty = try self.recursiveSlotTypeOfType(ty);
        try self.typed_local_map.put(.{ .local = local, .ty = slot_ty }, slot);

        const runtime_ty = self.runtimeBackingType(ty);
        if (runtime_ty != ty) {
            const runtime_slot_ty = try self.recursiveSlotTypeOfType(runtime_ty);
            try self.typed_local_map.put(.{ .local = local, .ty = runtime_slot_ty }, slot);
        }
    }

    fn bindRecursiveLocalForTyped(self: *Lowerer, local: Lifted.LocalId, ty: Type.TypeId) Common.LowerError!RecursiveLocalBinding {
        const slot_layout = try self.recursiveSlotLayoutOfType(ty);
        const typed = TypedLiftedLocal{ .local = local, .ty = ty };
        if (self.typed_local_map.get(typed)) |existing| {
            const existing_layout = self.result.store.getLocal(existing).layout_idx;
            if (!self.layoutsMatch(existing_layout, slot_layout)) {
                Common.invariant("recursive Monotype local was already bound with a different layout");
            }
            try self.rememberRecursiveSlotLocalForType(local, ty, existing);
            try self.noteLocal(existing);
            return .{ .slot = existing };
        }

        if (self.local_map.get(local)) |existing| {
            const existing_layout = self.result.store.getLocal(existing).layout_idx;
            if (self.layoutsMatch(existing_layout, slot_layout)) {
                try self.rememberRecursiveSlotLocalForType(local, ty, existing);
                try self.noteLocal(existing);
                return .{ .slot = existing };
            }

            const lir_local = try self.addLocalForLayout(slot_layout);
            try self.local_types.put(lir_local, ty);
            try self.setLocalName(lir_local, local);
            try self.rememberRecursiveSlotLocalForType(local, ty, lir_local);
            return .{ .slot = lir_local, .forward_local = existing };
        }

        const lir_local = try self.addLocalForLayout(slot_layout);
        try self.local_types.put(lir_local, ty);
        try self.setLocalName(lir_local, local);
        try self.local_map.put(local, lir_local);
        try self.rememberRecursiveSlotLocalForType(local, ty, lir_local);
        return .{ .slot = lir_local };
    }

    fn bindLocalFromTyped(
        self: *Lowerer,
        where: LowerSite,
        local: Lifted.LocalId,
        source_ty: Type.TypeId,
        source: LIR.LocalId,
        next: LIR.CFStmtId,
    ) Common.LowerError!LIR.CFStmtId {
        if (self.local_map.get(local)) |target| {
            return try self.assignTypedBoundary(where, target, try self.lowerLocalTy(local), source, source_ty, next);
        }

        const target = try self.bindLocalForTyped(local, source_ty);
        return try self.assignTypedBoundary(where, target, source_ty, source, source_ty, next);
    }

    fn layoutsMatch(_: *Lowerer, lhs: layout.Idx, rhs: layout.Idx) bool {
        return lhs == rhs;
    }

    fn layoutsShareRepresentation(self: *Lowerer, lhs: layout.Idx, rhs: layout.Idx) bool {
        if (lhs == rhs) return true;
        return self.result.layouts.getLayout(lhs).eql(self.result.layouts.getLayout(rhs));
    }

    // Boundaries //
    //
    // A boundary converts a value between two representations of one type,
    // building statements back to front in front of `next`. Converting an
    // aggregate converts its parts, so every boundary runs as a
    // `BoundaryFrame` on one explicit stack and a part's conversion is a
    // child frame; type nesting never becomes native call depth. Each frame
    // creates its locals and statements in the order a direct recursive
    // conversion did.

    fn assignTypedBoundary(self: *Lowerer, where: LowerSite, target: LIR.LocalId, target_ty: Type.TypeId, source: LIR.LocalId, source_ty: Type.TypeId, next: LIR.CFStmtId) Common.LowerError!LIR.CFStmtId {
        return (try self.runBoundary(where, .{ .typed = .{ .target = target, .target_ty = target_ty, .source = source, .source_ty = source_ty, .next = next } })).?;
    }

    fn assignBoxBoundary(self: *Lowerer, where: LowerSite, target: LIR.LocalId, source: LIR.LocalId, source_layout: layout.Idx, next: LIR.CFStmtId) Common.LowerError!LIR.CFStmtId {
        return (try self.runBoundary(where, .{ .box = .{ .target = target, .source = source, .source_layout = source_layout, .next = next } })).?;
    }

    fn assignRefRead(self: *Lowerer, where: LowerSite, target: LIR.LocalId, storage_layout: layout.Idx, op: LIR.RefOp, next: LIR.CFStmtId) Common.LowerError!LIR.CFStmtId {
        return (try self.runBoundary(where, .{ .ref_read = .{ .target = target, .storage_layout = storage_layout, .op = op, .next = next } })).?;
    }

    fn assignTypedRefRead(self: *Lowerer, where: LowerSite, target: LIR.LocalId, target_ty: Type.TypeId, source_ty: Type.TypeId, storage_layout: layout.Idx, op: LIR.RefOp, next: LIR.CFStmtId) Common.LowerError!LIR.CFStmtId {
        return (try self.runBoundary(where, .{ .typed_ref_read = .{ .target = target, .target_ty = target_ty, .source_ty = source_ty, .storage_layout = storage_layout, .op = op, .next = next } })).?;
    }

    fn assignRecordBoundary(self: *Lowerer, where: LowerSite, target: LIR.LocalId, target_span: Type.Span, source: LIR.LocalId, source_span: Type.Span, next: LIR.CFStmtId) Common.LowerError!LIR.CFStmtId {
        return (try self.runBoundary(where, .{ .fields = .{ .kind = .record, .target = target, .target_span = target_span, .source = source, .source_span = source_span, .next = next } })).?;
    }

    fn assignTupleBoundary(self: *Lowerer, where: LowerSite, target: LIR.LocalId, target_span: Type.Span, source: LIR.LocalId, source_span: Type.Span, next: LIR.CFStmtId) Common.LowerError!LIR.CFStmtId {
        return (try self.runBoundary(where, .{ .fields = .{ .kind = .tuple, .target = target, .target_span = target_span, .source = source, .source_span = source_span, .next = next } })).?;
    }

    fn assignTagUnionBoundary(self: *Lowerer, where: LowerSite, target: LIR.LocalId, target_span: Type.Span, source: LIR.LocalId, source_span: Type.Span, next: LIR.CFStmtId) Common.LowerError!LIR.CFStmtId {
        return (try self.runBoundary(where, .{ .variants = .{ .kind = .tag_union, .target = target, .target_span = target_span, .source = source, .source_span = source_span, .next = next } })).?;
    }

    /// A conversion between two locals' representations in front of `next`.
    const BoundaryTask = union(enum) {
        /// `assignTypedBoundary`
        typed: TypedConversion,
        /// `assignTypedValueIntoStorage`
        into_storage: TypedConversion,
        /// `assignBoxBoundary`
        box: struct { target: LIR.LocalId, source: LIR.LocalId, source_layout: layout.Idx, next: LIR.CFStmtId },
        /// `assignRefRead`
        ref_read: struct { target: LIR.LocalId, storage_layout: layout.Idx, op: LIR.RefOp, next: LIR.CFStmtId },
        /// `assignTypedRefRead`
        typed_ref_read: struct { target: LIR.LocalId, target_ty: Type.TypeId, source_ty: Type.TypeId, storage_layout: layout.Idx, op: LIR.RefOp, next: LIR.CFStmtId },
        /// A named boundary whose sides are publicly equivalent.
        equivalent_named: TypedConversion,
        /// A record's, tuple's, or capture record's fields.
        fields: SpanConversion,
        /// A tag union's or callable's variants, switching on the source's.
        variants: SpanConversion,
        /// One variant of a tag union, callable, or callable packed as erased.
        variant: VariantConversion,
        /// A tag's payloads into its payload struct.
        tag_payload: struct { target: LIR.LocalId, target_payloads: Type.Span, source: LIR.LocalId, source_payloads: Type.Span, next: LIR.CFStmtId },
        /// Two struct layouts field by field; none when their fields differ.
        struct_layout: struct { target: LIR.LocalId, target_content: layout.Layout, source: LIR.LocalId, source_content: layout.Layout, next: LIR.CFStmtId },
        /// Two equivalent tag-union layouts variant by variant.
        tag_union_layout: struct { target: LIR.LocalId, target_content: layout.Layout, source: LIR.LocalId, source_content: layout.Layout, next: LIR.CFStmtId },
        /// One variant of two equivalent tag-union layouts.
        tag_union_layout_variant: struct { target: LIR.LocalId, target_content: layout.Layout, target_index: layout.VariantIndex, source: LIR.LocalId, source_content: layout.Layout, source_index: layout.VariantIndex, next: LIR.CFStmtId },
        /// `assignNominalBoundary`
        nominal_layout: NominalLayoutConversion,
        /// A list whose elements have another layout, element by element.
        list: ListConversion,
        /// A box whose payload has another layout, through a new box.
        boxed: BoxedConversion,
    };

    const BoxedConversion = struct {
        conversion: TypedConversion,
        target_payload_ty: Type.TypeId,
        source_payload_ty: Type.TypeId,
        source_payload: LIR.LocalId = undefined,
    };

    const ListConversion = struct {
        conversion: TypedConversion,
        target_elem_ty: Type.TypeId,
        source_elem_ty: Type.TypeId,
        /// The converted body's join, and the locals its entry initializes.
        join_id: LIR.JoinPointId = undefined,
        params: LIR.LocalSpan = undefined,
        count: LIR.LocalId = undefined,
        source_elem: LIR.LocalId = undefined,
    };

    const NominalLayoutConversion = struct {
        target: LIR.LocalId,
        backing_local: LIR.LocalId,
        backing_layout: layout.Idx,
        next: LIR.CFStmtId,
    };

    const TypedConversion = struct {
        target: LIR.LocalId,
        target_ty: Type.TypeId,
        source: LIR.LocalId,
        source_ty: Type.TypeId,
        next: LIR.CFStmtId,
    };

    const SpanConversion = struct {
        kind: enum { record, tuple, capture_record, tag_union, callable, callable_to_erased },
        target: LIR.LocalId,
        target_span: Type.Span,
        source: LIR.LocalId,
        source_span: Type.Span,
        next: LIR.CFStmtId,
    };

    const VariantConversion = struct {
        kind: enum { tag, callable, callable_to_erased },
        target: LIR.LocalId,
        target_index: layout.VariantIndex,
        source: LIR.LocalId,
        source_index: layout.VariantIndex,
        /// The variants' tags, for a tag variant.
        target_tag: Type.Tag = undefined,
        source_tag: Type.Tag = undefined,
        /// The variants, for a callable variant.
        target_variant: Type.FnVariant = undefined,
        source_variant: Type.FnVariant = undefined,
        next: LIR.CFStmtId,
    };

    const BoundaryFrame = struct {
        task: BoundaryTask,
        cursor: u8 = 0,
        index: usize = 0,
        current: LIR.CFStmtId = undefined,
        /// Locals a struct conversion fills, or statements a variant switch
        /// selects. Owned.
        locals: []LIR.LocalId = &.{},
        branches: []LIR.CFSwitchBranch = &.{},
        /// Locals the frame threads between its steps.
        first: LIR.LocalId = undefined,
        second: LIR.LocalId = undefined,
        layout_idx: layout.Idx = undefined,
        /// The source field or payload the current part reads.
        source_index: layout.VariantIndex = undefined,
        /// A tag payload conversion's payload types. Owned.
        target_tys: []Type.TypeId = &.{},
        source_tys: []Type.TypeId = &.{},

        fn deinit(frame: *BoundaryFrame, allocator: Allocator) void {
            allocator.free(frame.locals);
            frame.locals = &.{};
            allocator.free(frame.branches);
            frame.branches = &.{};
            allocator.free(frame.target_tys);
            frame.target_tys = &.{};
            allocator.free(frame.source_tys);
            frame.source_tys = &.{};
        }
    };

    const BoundaryStep = union(enum) {
        call: BoundaryTask,
        tail: BoundaryTask,
        /// The frame's statement, or none for a struct or tag-union layout
        /// conversion that does not apply.
        ret: ?LIR.CFStmtId,
    };

    /// A nominal value's backing into the nominal's own layout. Struct and
    /// tag-union layouts convert component by component as child tasks
    /// (cursor 1 and 2); a child that does not apply answers none, and the
    /// next conversion is tried.
    fn stepNominalLayoutBoundary(self: *Lowerer, where: LowerSite, frame: *BoundaryFrame, task: NominalLayoutConversion, input: ?(?LIR.CFStmtId)) Common.LowerError!BoundaryStep {
        const target = task.target;
        const backing_local = task.backing_local;
        const backing_layout = task.backing_layout;
        const next = task.next;
        if (input) |converted| if (converted) |stmt| return .{ .ret = stmt };

        const target_layout = self.result.store.getLocal(target).layout_idx;
        const target_content = self.result.layouts.getLayout(target_layout);
        const backing_content = self.result.layouts.getLayout(backing_layout);
        if (frame.cursor == 0) {
            if (target_layout == backing_layout) return .{ .ret = try self.assignLocal(where, target, backing_local, next) };

            if (target_content.tag == .box and try self.layoutsEquivalent(target_content.getIdx(), backing_layout)) {
                return .{ .ret = try self.assignUnaryLowLevel(where, target, .box_box, backing_local, next) };
            }
            if (target_content.tag == .box_of_zst and self.result.layouts.isZeroSized(backing_content)) {
                return .{ .ret = try self.assignUnaryLowLevel(where, target, .box_box, backing_local, next) };
            }
            if (backing_content.tag == .box and try self.layoutsEquivalent(backing_content.getIdx(), target_layout)) {
                return .{ .ret = try self.assignUnaryLowLevel(where, target, .box_unbox, backing_local, next) };
            }
            if (backing_content.tag == .box_of_zst and self.result.layouts.isZeroSized(target_content)) {
                return .{ .ret = try self.assignUnaryLowLevel(where, target, .box_unbox, backing_local, next) };
            }

            if (self.isZstLocal(target)) {
                if (!self.isZstLocal(backing_local)) {
                    Common.invariant("nominal boundary tried to store non-zero-sized source into zero-sized target");
                }
                return .{ .ret = try self.assignZst(where, target, next) };
            }

            const target_is_box = target_content.tag == .box or target_content.tag == .box_of_zst;
            const backing_is_box = backing_content.tag == .box or backing_content.tag == .box_of_zst;
            const target_is_erased_ptr = target_content.tag == .scalar and target_content.getScalar().tag == .opaque_ptr;
            const backing_is_erased_ptr = backing_content.tag == .scalar and backing_content.getScalar().tag == .opaque_ptr;
            const target_is_list = target_content.tag == .list or target_content.tag == .list_of_zst;
            const backing_is_list = backing_content.tag == .list or backing_content.tag == .list_of_zst;
            const boxing_compatible =
                (target_is_box == backing_is_box) or
                (target_is_box and backing_is_erased_ptr) or
                (backing_is_box and target_is_erased_ptr);
            if ((target_is_box or backing_is_box or target_is_erased_ptr or backing_is_erased_ptr) and boxing_compatible and !target_is_list and !backing_is_list) {
                return .{ .ret = try self.addAssignRef(where.source(), target, LIR.RefOp.nominal(backing_local), next) };
            }

            if (target_content.tag == .struct_ and backing_content.tag == .struct_) {
                frame.cursor = 1;
                return .{ .call = .{ .struct_layout = .{ .target = target, .target_content = target_content, .source = backing_local, .source_content = backing_content, .next = next } } };
            }
        }
        if (frame.cursor < 2 and target_content.tag == .tag_union and backing_content.tag == .tag_union) {
            frame.cursor = 2;
            return .{ .call = .{ .tag_union_layout = .{ .target = target, .target_content = target_content, .source = backing_local, .source_content = backing_content, .next = next } } };
        }
        if (try self.layoutsEquivalent(target_layout, backing_layout)) {
            return .{ .ret = try self.assignLocal(where, target, backing_local, next) };
        }

        base.invariant(
            "postcheck invariant violated: LIR lowering expected nominal layouts to stay on one side of layout boxing, target={d} ({s}) source={d} ({s})",
            .{
                @backingInt(target_layout),
                @tagName(target_content.tag),
                @backingInt(backing_layout),
                @tagName(backing_content.tag),
            },
        );
    }

    fn runBoundary(self: *Lowerer, where: LowerSite, root: BoundaryTask) Common.LowerError!?LIR.CFStmtId {
        var frames: std.ArrayList(BoundaryFrame) = .empty;
        defer {
            for (frames.items) |*frame| frame.deinit(self.allocator);
            frames.deinit(self.allocator);
        }
        try frames.append(self.allocator, .{ .task = root });
        var input: ?(?LIR.CFStmtId) = null;
        while (true) {
            const frame = &frames.items[frames.items.len - 1];
            const step = try self.stepBoundary(where, frame, input);
            input = null;
            switch (step) {
                .call => |task| try frames.append(self.allocator, .{ .task = task }),
                .tail => |task| {
                    frame.deinit(self.allocator);
                    frame.* = .{ .task = task };
                },
                .ret => |stmt| {
                    var finished = frames.pop().?;
                    finished.deinit(self.allocator);
                    if (frames.items.len == 0) return stmt;
                    input = stmt;
                },
            }
        }
    }

    fn stepBoundary(self: *Lowerer, where: LowerSite, frame: *BoundaryFrame, input: ?(?LIR.CFStmtId)) Common.LowerError!BoundaryStep {
        return switch (frame.task) {
            .typed => |task| try self.stepTypedBoundary(where, task),
            .into_storage => |task| try self.stepIntoStorage(where, frame, task, input),
            .box => |task| try self.stepBoxBoundary(where, frame, task, input),
            .ref_read => |task| {
                if (input) |after_read| {
                    const read = after_read.?;
                    if (self.isZstLocal(frame.first)) return .{ .ret = try self.assignZst(where, frame.first, read) };
                    return .{ .ret = try self.addAssignRef(where.source(), frame.first, task.op, read) };
                }
                const target_layout = self.result.store.getLocal(task.target).layout_idx;
                if (target_layout == task.storage_layout) {
                    if (self.isZstLocal(task.target)) return .{ .ret = try self.assignZst(where, task.target, task.next) };
                    return .{ .ret = try self.assignExisting(where, task.target, task.op, task.next) };
                }
                frame.first = try self.addLocalForLayout(task.storage_layout);
                return .{ .call = .{ .box = .{ .target = task.target, .source = frame.first, .source_layout = task.storage_layout, .next = task.next } } };
            },
            .typed_ref_read => |task| {
                if (input) |converted| {
                    return .{ .tail = .{ .ref_read = .{ .target = frame.first, .storage_layout = task.storage_layout, .op = task.op, .next = converted.? } } };
                }
                const target_layout = self.result.store.getLocal(task.target).layout_idx;
                if (self.layoutsShareRepresentation(target_layout, task.storage_layout)) {
                    return .{ .tail = .{ .ref_read = .{ .target = task.target, .storage_layout = task.storage_layout, .op = task.op, .next = task.next } } };
                }
                frame.first = try self.addLocalForLayout(task.storage_layout);
                try self.local_types.put(frame.first, task.source_ty);
                return .{ .call = .{ .typed = .{ .target = task.target, .target_ty = task.target_ty, .source = frame.first, .source_ty = task.source_ty, .next = task.next } } };
            },
            .equivalent_named => |task| {
                const target_backing = self.types.get(task.target_ty).named.backing.get() orelse
                    Common.invariant("equivalent named boundary target had no runtime backing");
                const source_backing = self.types.get(task.source_ty).named.backing.get() orelse
                    Common.invariant("equivalent named boundary source had no runtime backing");
                switch (frame.cursor) {
                    0 => {
                        const target_backing_layout = try self.layoutOfType(target_backing.ty);
                        frame.first = try self.addTemp(target_backing.ty);
                        frame.second = try self.addTemp(source_backing.ty);
                        frame.cursor = 1;
                        return .{ .call = .{ .nominal_layout = .{ .target = task.target, .backing_local = frame.first, .backing_layout = target_backing_layout, .next = task.next } } };
                    },
                    1 => {
                        frame.cursor = 2;
                        return .{ .call = .{ .typed = .{ .target = frame.first, .target_ty = target_backing.ty, .source = frame.second, .source_ty = source_backing.ty, .next = input.?.? } } };
                    },
                    else => return .{ .tail = .{ .nominal_layout = .{ .target = frame.second, .backing_local = task.source, .backing_layout = self.result.store.getLocal(task.source).layout_idx, .next = input.?.? } } },
                }
            },
            .fields => |task| try self.stepFieldsBoundary(where, frame, task, input),
            .variants => |task| try self.stepVariantsBoundary(where, frame, task, input),
            .variant => |task| try self.stepVariantBoundary(where, frame, task, input),
            .tag_payload => |task| try self.stepTagPayloadBoundary(where, frame, task, input),
            .struct_layout => |task| try self.stepStructLayoutBoundary(where, frame, task, input),
            .tag_union_layout => |task| try self.stepTagUnionLayoutBoundary(where, frame, task, input),
            .tag_union_layout_variant => |task| try self.stepTagUnionLayoutVariantBoundary(where, frame, task, input),
            .nominal_layout => |task| try self.stepNominalLayoutBoundary(where, frame, task, input),
            .list => |*task| try self.stepListBoundary(where, task, input),
            .boxed => |*task| try self.stepBoxedBoundary(where, task, input),
        };
    }

    /// Convert a box's payload into a new box of the target's layout.
    fn stepBoxedBoundary(self: *Lowerer, where: LowerSite, task: *BoxedConversion, input: ?(?LIR.CFStmtId)) Common.LowerError!BoundaryStep {
        const conversion = task.conversion;
        if (input == null) {
            task.source_payload = try self.addTemp(task.source_payload_ty);
            const target_payload = try self.addTemp(task.target_payload_ty);
            return .{ .call = .{ .typed = .{
                .target = target_payload,
                .target_ty = task.target_payload_ty,
                .source = task.source_payload,
                .source_ty = task.source_payload_ty,
                .next = try self.assignUnaryLowLevel(where, conversion.target, .box_box, target_payload, conversion.next),
            } } };
        }
        return .{ .ret = try self.assignUnaryLowLevel(where, task.source_payload, .box_unbox, conversion.source, input.?.?) };
    }

    /// Convert a list element by element into a new list of the target's
    /// layout. The body runs as a join that jumps back to itself, as a lowered
    /// loop does, and each element converts through its own typed boundary.
    fn stepListBoundary(self: *Lowerer, where: LowerSite, task: *ListConversion, input: ?(?LIR.CFStmtId)) Common.LowerError!BoundaryStep {
        const conversion = task.conversion;
        if (input == null) {
            const target_layout = self.result.store.getLocal(conversion.target).layout_idx;
            const index = try self.addLocalForLayout(.u64);
            const built = try self.addLocalForLayout(target_layout);
            task.params = try self.result.store.addLocalSpan(&[_]LIR.LocalId{ index, built });
            task.join_id = self.freshJoinPointId();
            task.count = try self.addLocalForLayout(.u64);
            task.source_elem = try self.addTemp(task.source_elem_ty);
            const target_elem = try self.addTemp(task.target_elem_ty);
            const one = try self.addLocalForLayout(.u64);
            const next_index = try self.addLocalForLayout(.u64);
            const next_built = try self.addLocalForLayout(target_layout);

            var repeat = try self.result.store.addCFStmt(.{ .jump = .{ .target = task.join_id } }, where.glue());
            repeat = try self.prependJoinParamInitializers(where, task.params, &[_]?LIR.LocalId{ next_index, next_built }, repeat);
            repeat = try self.assignBinaryLowLevel(where, next_built, .list_append_unsafe, built, target_elem, repeat);
            repeat = try self.assignBinaryLowLevel(where, next_index, .num_int_add_wrap, index, one, repeat);
            repeat = try self.assignU64Literal(where, one, 1, repeat);
            return .{ .call = .{ .typed = .{
                .target = target_elem,
                .target_ty = task.target_elem_ty,
                .source = task.source_elem,
                .source_ty = task.source_elem_ty,
                .next = repeat,
            } } };
        }

        const params = self.result.store.getLocalSpan(task.params);
        const index = GuardedList.at(params, 0);
        const built = GuardedList.at(params, 1);
        const has_elem = try self.addLocalForLayout(.bool);
        const converted = try self.assignBinaryLowLevel(where, task.source_elem, .list_get_unsafe, conversion.source, index, input.?.?);
        const finished = try self.assignLocal(where, conversion.target, built, conversion.next);
        const body = try self.assignBinaryLowLevel(
            where,
            has_elem,
            .num_is_lt,
            index,
            task.count,
            try self.boolSwitchNoContinuation(where, has_elem, converted, finished),
        );

        const zero = try self.addLocalForLayout(.u64);
        const empty = try self.addLocalForLayout(self.result.store.getLocal(conversion.target).layout_idx);
        var entry = try self.result.store.addCFStmt(.{ .jump = .{ .target = task.join_id } }, where.glue());
        entry = try self.prependJoinParamInitializers(where, task.params, &[_]?LIR.LocalId{ zero, empty }, entry);
        entry = try self.assignUnaryLowLevel(where, empty, .list_with_capacity, task.count, entry);
        entry = try self.assignU64Literal(where, zero, 0, entry);
        entry = try self.assignUnaryLowLevel(where, task.count, .list_len, conversion.source, entry);
        self.result.store.shapes.loop = true;
        return .{ .ret = try self.result.store.addCFStmt(.{ .join = .{
            .id = task.join_id,
            .params = task.params,
            .body = body,
            .remainder = entry,
        } }, where.glue()) };
    }

    fn stepTypedBoundary(self: *Lowerer, where: LowerSite, task: TypedConversion) Common.LowerError!BoundaryStep {
        const target = task.target;
        const source = task.source;
        const next = task.next;
        const source_runtime_ty = self.runtimeBackingType(task.source_ty);
        const source_runtime_content = self.types.get(source_runtime_ty);
        // The sealed empty row is uninhabited. A boundary may mention it in
        // an impossible variant such as Err in Try(Str, []), but there is no
        // payload to copy or convert, regardless of its zero-sized layout.
        if (source_runtime_content == .tag_union and source_runtime_content.tag_union.len == 0) {
            return .{ .ret = try self.result.store.addCFStmt(.{ .runtime_error = {} }, where.source()) };
        }
        if (target == source) return .{ .ret = next };
        var equivalent_pairs = std.AutoHashMap(u64, void).init(self.allocator);
        defer equivalent_pairs.deinit();
        if (try self.typesEquivalentInMode(.value_encoding, task.target_ty, task.source_ty, &equivalent_pairs)) {
            if (try self.maybeAssignDirectLayoutBoundary(where, target, source, next)) |stmt| return .{ .ret = stmt };
        }

        const target_runtime_ty = self.runtimeBackingType(task.target_ty);
        if (target_runtime_ty != task.target_ty or source_runtime_ty != task.source_ty) {
            return .{ .tail = .{ .typed = .{ .target = target, .target_ty = target_runtime_ty, .source = source, .source_ty = source_runtime_ty, .next = next } } };
        }

        const target_content = self.types.get(task.target_ty);
        const source_content = self.types.get(task.source_ty);
        if (target_content == .erased_fn and source_content == .callable) {
            return .{ .tail = .{ .variants = .{ .kind = .callable_to_erased, .target = target, .target_span = target_content.erased_fn.members, .source = source, .source_span = source_content.callable, .next = next } } };
        }
        if (target_content == .callable and source_content == .callable) {
            return .{ .tail = .{ .variants = .{ .kind = .callable, .target = target, .target_span = target_content.callable, .source = source, .source_span = source_content.callable, .next = next } } };
        }
        if (target_content == .named and source_content == .named) {
            var visited = std.AutoHashMap(u64, void).init(self.allocator);
            defer visited.deinit();
            if (try self.publicTypesEquivalent(task.target_ty, task.source_ty, &visited)) return .{ .tail = .{ .equivalent_named = task } };
        }
        if (target_content == .capture_record and source_content == .capture_record) {
            return .{ .tail = .{ .fields = .{ .kind = .capture_record, .target = target, .target_span = target_content.capture_record, .source = source, .source_span = source_content.capture_record, .next = next } } };
        }
        if (target_content == .record and source_content == .record) {
            return .{ .tail = .{ .fields = .{ .kind = .record, .target = target, .target_span = target_content.record, .source = source, .source_span = source_content.record, .next = next } } };
        }
        if (target_content == .tuple and source_content == .tuple) {
            return .{ .tail = .{ .fields = .{ .kind = .tuple, .target = target, .target_span = target_content.tuple, .source = source, .source_span = source_content.tuple, .next = next } } };
        }
        if ((target_content == .list and source_content == .list) or (target_content == .box and source_content == .box)) {
            const target_layout = self.result.store.getLocal(target).layout_idx;
            const source_layout = self.result.store.getLocal(source).layout_idx;
            if (!self.layoutsShareRepresentation(target_layout, source_layout) and
                !try self.result.layouts.acceptsAtHoles(self.allocator, source_layout, target_layout) and
                !try self.layoutsEquivalent(target_layout, source_layout))
            {
                // `Box(function)` is the callable itself, so it has no payload
                // to convert: the other side is the slot of a recursive value
                // of that type, which boxes the callable once more.
                if (self.result.layouts.getLayout(target_layout).tag == .erased_callable or
                    self.result.layouts.getLayout(source_layout).tag == .erased_callable)
                {
                    return .{ .tail = .{ .box = .{ .target = target, .source = source, .source_layout = source_layout, .next = next } } };
                }
                return .{ .tail = if (target_content == .list)
                    .{ .list = .{ .conversion = task, .target_elem_ty = target_content.list, .source_elem_ty = source_content.list } }
                else
                    .{ .boxed = .{ .conversion = task, .target_payload_ty = target_content.box, .source_payload_ty = source_content.box } } };
            }
        }
        if (target_content == .tag_union and source_content == .tag_union) {
            return .{ .tail = .{ .variants = .{ .kind = .tag_union, .target = target, .target_span = target_content.tag_union, .source = source, .source_span = source_content.tag_union, .next = next } } };
        }

        return .{ .tail = .{ .box = .{ .target = target, .source = source, .source_layout = self.result.store.getLocal(source).layout_idx, .next = next } } };
    }

    /// Cursor states of a conversion into storage.
    const IntoStorageCursor = enum(u8) {
        start,
        /// The value converted into the target's storage directly.
        converted,
        /// The value boxed into the target's storage.
        boxed,
        /// The source's storage unboxed into its value.
        unboxed,
    };

    fn stepIntoStorage(self: *Lowerer, _: LowerSite, frame: *BoundaryFrame, task: TypedConversion, input: ?(?LIR.CFStmtId)) Common.LowerError!BoundaryStep {
        // `first` holds the source value local, `second` the target value
        // local.
        switch (@as(IntoStorageCursor, @fromBackingInt(frame.cursor))) {
            IntoStorageCursor.start => {
                const source_value_layout = try self.layoutOfType(task.source_ty);
                const source_storage_layout = self.result.store.getLocal(task.source).layout_idx;
                frame.first = if (self.layoutsShareRepresentation(source_storage_layout, source_value_layout))
                    task.source
                else
                    try self.addLocalForLayout(source_value_layout);

                const target_value_layout = try self.layoutOfType(task.target_ty);
                const target_storage_layout = self.result.store.getLocal(task.target).layout_idx;
                if (self.layoutsShareRepresentation(target_storage_layout, target_value_layout)) {
                    frame.cursor = @backingInt(IntoStorageCursor.converted);
                    return .{ .call = .{ .typed = .{ .target = task.target, .target_ty = task.target_ty, .source = frame.first, .source_ty = task.source_ty, .next = task.next } } };
                }
                frame.second = try self.addLocalForLayout(target_value_layout);
                frame.cursor = @backingInt(IntoStorageCursor.boxed);
                return .{ .call = .{ .box = .{ .target = task.target, .source = frame.second, .source_layout = target_value_layout, .next = task.next } } };
            },
            IntoStorageCursor.boxed => {
                frame.cursor = @backingInt(IntoStorageCursor.converted);
                return .{ .call = .{ .typed = .{ .target = frame.second, .target_ty = task.target_ty, .source = frame.first, .source_ty = task.source_ty, .next = input.?.? } } };
            },
            IntoStorageCursor.converted => {
                const current = input.?.?;
                if (frame.first == task.source) return .{ .ret = current };
                frame.cursor = @backingInt(IntoStorageCursor.unboxed);
                return .{ .call = .{ .box = .{ .target = frame.first, .source = task.source, .source_layout = self.result.store.getLocal(task.source).layout_idx, .next = current } } };
            },
            IntoStorageCursor.unboxed => return .{ .ret = input.?.? },
        }
    }

    /// Cursor states of a box boundary.
    const BoxCursor = enum(u8) {
        start,
        /// A struct layout conversion was attempted.
        struct_layout,
        /// A tag-union layout conversion was attempted.
        tag_union_layout,
    };

    fn stepBoxBoundary(self: *Lowerer, where: LowerSite, frame: *BoundaryFrame, task: @FieldType(BoundaryTask, "box"), input: ?(?LIR.CFStmtId)) Common.LowerError!BoundaryStep {
        const target = task.target;
        const source = task.source;
        const next = task.next;
        const target_layout = self.result.store.getLocal(target).layout_idx;
        const target_content = self.result.layouts.getLayout(target_layout);
        const source_content = self.result.layouts.getLayout(task.source_layout);
        switch (@as(BoxCursor, @fromBackingInt(frame.cursor))) {
            BoxCursor.start => {
                if (target_layout == task.source_layout) return .{ .ret = try self.assignLocal(where, target, source, next) };
                // A demand-shaped body reads a list or box of holes only as
                // its header, which the caller's value shares.
                if (try self.result.layouts.acceptsAtHoles(self.allocator, task.source_layout, target_layout)) return .{ .ret = try self.assignLocal(where, target, source, next) };
                if (target_content.eql(source_content)) return .{ .ret = try self.assignLocal(where, target, source, next) };
                if (target_content.tag == .box and try self.layoutsEquivalent(target_content.getIdx(), task.source_layout)) {
                    return .{ .ret = try self.assignUnaryLowLevel(where, target, .box_box, source, next) };
                }
                if (target_content.tag == .box_of_zst and self.result.layouts.isZeroSized(source_content)) {
                    return .{ .ret = try self.assignUnaryLowLevel(where, target, .box_box, source, next) };
                }
                if (source_content.tag == .box and try self.layoutsEquivalent(source_content.getIdx(), target_layout)) {
                    return .{ .ret = try self.assignUnaryLowLevel(where, target, .box_unbox, source, next) };
                }
                if (source_content.tag == .box_of_zst and self.result.layouts.isZeroSized(target_content)) {
                    return .{ .ret = try self.assignUnaryLowLevel(where, target, .box_unbox, source, next) };
                }
                if (target_content.tag == .struct_ and source_content.tag == .struct_) {
                    frame.cursor = @backingInt(BoxCursor.struct_layout);
                    return .{ .call = .{ .struct_layout = .{ .target = target, .target_content = target_content, .source = source, .source_content = source_content, .next = next } } };
                }
            },
            BoxCursor.struct_layout => if (input.?) |converted| return .{ .ret = converted },
            BoxCursor.tag_union_layout => if (input.?) |converted| return .{ .ret = converted },
        }
        if (frame.cursor != @backingInt(BoxCursor.tag_union_layout) and target_content.tag == .tag_union and source_content.tag == .tag_union) {
            frame.cursor = @backingInt(BoxCursor.tag_union_layout);
            return .{ .call = .{ .tag_union_layout = .{ .target = target, .target_content = target_content, .source = source, .source_content = source_content, .next = next } } };
        }

        if (try self.layoutsEquivalent(target_layout, task.source_layout)) return .{ .ret = try self.assignLocal(where, target, source, next) };

        if (self.isZstLocal(target)) {
            if (!self.isZstLocal(source)) {
                Common.invariant("box boundary tried to store non-zero-sized source into zero-sized target");
            }
            return .{ .ret = try self.assignZst(where, target, next) };
        }

        base.invariant(
            "postcheck invariant violated: LIR lowering expected layouts to match or differ by an explicit Box edge, target={d} ({s}) source={d} ({s})",
            .{
                @backingInt(target_layout),
                @tagName(target_content.tag),
                @backingInt(task.source_layout),
                @tagName(source_content.tag),
            },
        );
    }

    /// A record's, tuple's, or capture record's fields, last to first: each
    /// field is converted into the target's field local from a local that
    /// is read from the source in front of the conversion.
    fn stepFieldsBoundary(self: *Lowerer, where: LowerSite, frame: *BoundaryFrame, task: SpanConversion, input: ?(?LIR.CFStmtId)) Common.LowerError!BoundaryStep {
        switch (frame.cursor) {
            // Start: fill the target from one local per field.
            0 => {
                const target_len: usize = switch (task.kind) {
                    .record => self.types.fieldSpan(task.target_span).len,
                    .capture_record => self.types.captureFieldSpan(task.target_span).len,
                    .tuple => self.types.span(task.target_span).len,
                    .tag_union, .callable, .callable_to_erased => unreachable, // fields boundaries are built only for record, tuple, and capture_record kinds
                };
                if (task.kind == .tuple and target_len != self.types.span(task.source_span).len) Common.invariant("tuple boundary saw different arities");
                // A record or tuple whose fields are all zero-sized has a
                // zero-sized layout, and so does any source converting into
                // it: there is no field to convert.
                if (self.isZstLocal(task.target)) {
                    if (!self.isZstLocal(task.source)) {
                        Common.invariant("fields boundary tried to store non-zero-sized source into zero-sized target");
                    }
                    return .{ .ret = try self.assignZst(where, task.target, task.next) };
                }
                frame.locals = try self.allocator.alloc(LIR.LocalId, target_len);
                for (frame.locals, 0..) |*local, i| local.* = try self.addLocalForLayout(self.localFieldLayout(task.target, @intCast(i)));
                frame.current = try self.result.store.addCFStmt(.{ .assign_struct = .{
                    .target = task.target,
                    .fields = try self.result.store.addLocalSpan(frame.locals),
                    .next = task.next,
                } }, where.glue());
                frame.index = target_len;
            },
            // A field converted into its target local; read it from the source.
            1 => {
                frame.cursor = 2;
                return .{ .call = .{ .ref_read = .{
                    .target = frame.first,
                    .storage_layout = frame.layout_idx,
                    .op = .field(task.source, frame.source_index),
                    .next = input.?.?,
                } } };
            },
            // A field read from the source.
            else => frame.current = input.?.?,
        }
        if (frame.index == 0) return .{ .ret = frame.current };
        frame.index -= 1;
        const i = frame.index;
        var source_index: usize = i;
        var target_ty: Type.TypeId = undefined;
        var source_ty: Type.TypeId = undefined;
        switch (task.kind) {
            .record => {
                const target_field = GuardedList.at(self.types.fieldSpan(task.target_span), i);
                const source_fields = self.types.fieldSpan(task.source_span);
                source_index = Lowerer.recordFieldIndexInFields(source_fields, target_field.name);
                target_ty = target_field.ty;
                source_ty = GuardedList.at(source_fields, source_index).ty;
            },
            .capture_record => {
                const target_field = GuardedList.at(self.types.captureFieldSpan(task.target_span), i);
                const source_fields = self.types.captureFieldSpan(task.source_span);
                source_index = Lowerer.captureFieldIndexInFields(source_fields, target_field);
                target_ty = target_field.storage_ty;
                source_ty = GuardedList.at(source_fields, source_index).storage_ty;
            },
            .tuple => {
                target_ty = GuardedList.at(self.types.span(task.target_span), i);
                source_ty = GuardedList.at(self.types.span(task.source_span), i);
            },
            .tag_union, .callable, .callable_to_erased => unreachable, // fields boundaries are built only for record, tuple, and capture_record kinds
        }
        frame.source_index = @intCast(source_index);
        frame.layout_idx = self.localFieldLayout(task.source, frame.source_index);
        frame.first = try self.addLocalForLayout(frame.layout_idx);
        frame.cursor = 1;
        return .{ .call = .{ .into_storage = .{ .target = frame.locals[i], .target_ty = target_ty, .source = frame.first, .source_ty = source_ty, .next = frame.current } } };
    }

    /// A tag union's or callable's variants: each source variant converts in
    /// its own branch of a switch on the source's discriminant. A zero-sized
    /// source has one variant and converts it directly.
    fn stepVariantsBoundary(self: *Lowerer, where: LowerSite, frame: *BoundaryFrame, task: SpanConversion, input: ?(?LIR.CFStmtId)) Common.LowerError!BoundaryStep {
        const source_len: usize = switch (task.kind) {
            .tag_union => self.types.tagSpan(task.source_span).len,
            .callable, .callable_to_erased => self.types.fnVariantSpan(task.source_span).len,
            .record, .tuple, .capture_record => unreachable, // variants boundaries are built only for tag_union, callable, and callable_to_erased kinds
        };
        if (input) |branch| {
            frame.branches[frame.index] = .{ .value = @intCast(frame.index), .body = branch.? };
            frame.index += 1;
        } else {
            switch (task.kind) {
                .tag_union => {
                    if (source_len == 0) Common.invariant("tag union boundary saw an empty source tag union");
                    // Rows that flow together are one row (design.md "Row
                    // Joins"), so a boundary between two tag unions converts
                    // payload representations only: both sides list the same
                    // tags. `variantConversion` finds each source tag in the
                    // target; this pins that the target lists nothing more.
                    if (source_len != self.types.tagSpan(task.target_span).len) {
                        Common.invariant("tag union boundary saw two different tag rows");
                    }
                },
                .callable => {
                    if (source_len != self.types.fnVariantSpan(task.target_span).len) {
                        Common.invariant("callable boundary saw different source and target variant counts");
                    }
                    if (self.isZstLocal(task.source)) return .{ .ret = try self.assignZst(where, task.target, task.next) };
                },
                .callable_to_erased => if (source_len == 0) Common.invariant("callable-to-erased boundary saw an empty source callable set"),
                .record, .tuple, .capture_record => unreachable, // variants boundaries are built only for tag_union, callable, and callable_to_erased kinds
            }
            if (self.isZstLocal(task.source)) {
                switch (task.kind) {
                    .tag_union => if (source_len != 1) Common.invariant("zero-sized source tag union had multiple variants"),
                    .callable_to_erased => if (source_len != 1) Common.invariant("zero-sized callable-to-erased boundary saw multiple source variants"),
                    .callable, .record, .tuple, .capture_record => unreachable, // a zero-sized .callable source returned above, and variants boundaries carry no struct kinds
                }
                return .{ .tail = .{ .variant = self.variantConversion(task, 0) } };
            }
            frame.branches = try self.allocator.alloc(LIR.CFSwitchBranch, source_len);
        }
        if (frame.index < source_len) return .{ .call = .{ .variant = self.variantConversion(task, @intCast(frame.index)) } };

        const disc = try self.addLocalForLayout(.u32);
        const impossible = try self.result.store.addCFStmt(.{ .runtime_error = {} }, where.glue());
        const switch_stmt = try self.result.store.addCFStmt(.{ .switch_stmt = .{
            .cond = disc,
            .branches = try self.result.store.addCFSwitchBranches(frame.branches),
            .default_branch = impossible,
            .default_is_cold = true,
            .continuation = null,
        } }, where.glue());
        return .{ .ret = try self.addAssignRef(where.glue(), disc, LIR.RefOp.discriminant(task.source), switch_stmt) };
    }

    /// The conversion of source variant `source_index` into its target
    /// variant.
    fn variantConversion(self: *Lowerer, task: SpanConversion, source_index: layout.VariantIndex) VariantConversion {
        switch (task.kind) {
            .tag_union => {
                const target_tags = self.types.tagSpan(task.target_span);
                const source_tag = GuardedList.at(self.types.tagSpan(task.source_span), source_index);
                const target_index = tagIndexInTags(target_tags, source_tag);
                return .{
                    .kind = .tag,
                    .target = task.target,
                    .target_index = @intCast(target_index),
                    .source = task.source,
                    .source_index = source_index,
                    .target_tag = GuardedList.at(target_tags, target_index),
                    .source_tag = source_tag,
                    .next = task.next,
                };
            },
            .callable, .callable_to_erased => {
                const target_variants = self.types.fnVariantSpan(task.target_span);
                const source_variant = GuardedList.at(self.types.fnVariantSpan(task.source_span), source_index);
                const target_index = Lowerer.callableVariantIndexBySource(target_variants, source_variant.source);
                return .{
                    .kind = if (task.kind == .callable) .callable else .callable_to_erased,
                    .target = task.target,
                    .target_index = @intCast(target_index),
                    .source = task.source,
                    .source_index = source_index,
                    .target_variant = GuardedList.at(target_variants, target_index),
                    .source_variant = source_variant,
                    .next = task.next,
                };
            },
            .record, .tuple, .capture_record => unreachable, // variants boundaries are built only for tag_union, callable, and callable_to_erased kinds
        }
    }

    /// Cursor states of a variant conversion.
    const VariantCursor = enum(u8) {
        start,
        /// The target was a box whose backing this variant fills first.
        boxed,
        /// The payload converted; read it from the source.
        payload,
    };

    fn stepVariantBoundary(self: *Lowerer, where: LowerSite, frame: *BoundaryFrame, task: VariantConversion, input: ?(?LIR.CFStmtId)) Common.LowerError!BoundaryStep {
        switch (@as(VariantCursor, @fromBackingInt(frame.cursor))) {
            VariantCursor.start => {},
            VariantCursor.boxed => {
                var backing_task = task;
                backing_task.target = frame.first;
                backing_task.next = input.?.?;
                return .{ .tail = .{ .variant = backing_task } };
            },
            VariantCursor.payload => return .{ .tail = .{ .ref_read = .{
                .target = frame.second,
                .storage_layout = frame.layout_idx,
                .op = .tagPayloadStruct(task.source, task.source_index, task.source_index),
                .next = input.?.?,
            } } },
        }
        const target = task.target;
        const next = task.next;
        if (task.kind == .tag) {
            const target_payload_tys = self.types.span(task.target_tag.payloads);
            const source_payload_tys = self.types.span(task.source_tag.payloads);
            if (target_payload_tys.len != source_payload_tys.len) {
                Common.invariant("tag union boundary saw different payload arities");
            }
        }
        if (task.kind != .callable_to_erased) {
            if (self.boxBackingLayoutForDirectConstruction(target)) |backing_layout| {
                frame.first = try self.addLocalForLayout(backing_layout);
                frame.cursor = @backingInt(VariantCursor.boxed);
                return .{ .call = .{ .box = .{ .target = target, .source = frame.first, .source_layout = backing_layout, .next = next } } };
            }
        }

        switch (task.kind) {
            .tag => {
                const target_payload_tys = self.types.span(task.target_tag.payloads);
                if (target_payload_tys.len == 0) {
                    if (self.isZstLocal(target)) return .{ .ret = try self.assignZst(where, target, next) };
                    return .{ .ret = try self.result.store.addCFStmt(.{ .assign_tag = .{
                        .target = target,
                        .variant_index = task.target_index,
                        .discriminant = task.target_index,
                        .payload = null,
                        .next = next,
                    } }, where.glue()) };
                }

                const target_payload_layout = self.localTagPayloadLayout(target, task.target_index, null);
                frame.layout_idx = self.localTagPayloadLayout(task.source, task.source_index, null);
                const target_payload = try self.addLocalForLayout(target_payload_layout);
                frame.second = try self.addLocalForLayout(frame.layout_idx);
                const assign_tag = if (self.isZstLocal(target))
                    try self.assignZst(where, target, next)
                else
                    try self.result.store.addCFStmt(.{ .assign_tag = .{
                        .target = target,
                        .variant_index = task.target_index,
                        .discriminant = task.target_index,
                        .payload = target_payload,
                        .next = next,
                    } }, where.glue());
                frame.cursor = @backingInt(VariantCursor.payload);
                return .{ .call = .{ .tag_payload = .{
                    .target = target_payload,
                    .target_payloads = task.target_tag.payloads,
                    .source = frame.second,
                    .source_payloads = task.source_tag.payloads,
                    .next = assign_tag,
                } } };
            },
            .callable => {
                if (task.target_variant.capture_ty == .none and task.source_variant.capture_ty == .none) {
                    return .{ .ret = try self.result.store.addCFStmt(.{ .assign_tag = .{
                        .target = target,
                        .variant_index = task.target_index,
                        .discriminant = task.target_index,
                        .payload = null,
                        .next = next,
                    } }, where.glue()) };
                }
                const target_capture_ty = task.target_variant.capture_ty.get() orelse
                    Common.invariant("callable boundary target variant dropped a capture payload");
                const source_capture_ty = task.source_variant.capture_ty.get() orelse
                    Common.invariant("callable boundary source variant lacked a capture payload");

                const target_payload_layout = self.localTagPayloadLayout(target, task.target_index, null);
                frame.layout_idx = self.localTagPayloadLayout(task.source, task.source_index, null);
                const target_payload = try self.addLocalForLayout(target_payload_layout);
                frame.second = try self.addLocalForLayout(frame.layout_idx);
                const assign_tag = try self.result.store.addCFStmt(.{ .assign_tag = .{
                    .target = target,
                    .variant_index = task.target_index,
                    .discriminant = task.target_index,
                    .payload = target_payload,
                    .next = next,
                } }, where.glue());
                frame.cursor = @backingInt(VariantCursor.payload);
                return .{ .call = .{ .into_storage = .{ .target = target_payload, .target_ty = target_capture_ty, .source = frame.second, .source_ty = source_capture_ty, .next = assign_tag } } };
            },
            .callable_to_erased => {
                if (task.target_variant.capture_ty == .none and task.source_variant.capture_ty == .none) {
                    return .{ .ret = try self.staticCallableRead(where.glue(), target, task.target_variant.target, next) };
                }
                const target_capture_ty = task.target_variant.capture_ty.get() orelse
                    Common.invariant("callable-to-erased boundary target variant dropped a capture payload");
                const source_capture_ty = task.source_variant.capture_ty.get() orelse
                    Common.invariant("callable-to-erased boundary source variant lacked a capture payload");

                const capture = try self.addTemp(target_capture_ty);
                const capture_layout = self.result.store.getLocal(capture).layout_idx;
                const pack = try self.result.store.addCFStmt(.{ .assign_packed_erased_fn = .{
                    .target = target,
                    .data = try self.result.store.addStmtRow(LIR.PackedErasedFnData, .{
                        .proc = try self.markReachableFn(task.target_variant.target),
                        .capture = .of(capture),
                        .capture_layout = .of(capture_layout),
                        .on_drop = self.erasedCallableOnDrop(capture_layout),
                        .on_copy = self.erasedCallableOnDrop(capture_layout).copyCallback(),
                        .frozen_capture_layout = .of(try self.frozenCaptureLayout(capture_layout)),
                        .reuse = .of(try self.erasedCallableReuseForPack(target, capture_layout)),
                    }),
                    .next = next,
                } }, where.glue());
                if (self.isZstLocal(task.source)) return .{ .ret = try self.assignZst(where, capture, pack) };

                frame.layout_idx = self.localTagPayloadLayout(task.source, task.source_index, null);
                frame.second = try self.addLocalForLayout(frame.layout_idx);
                frame.cursor = @backingInt(VariantCursor.payload);
                return .{ .call = .{ .into_storage = .{ .target = capture, .target_ty = target_capture_ty, .source = frame.second, .source_ty = source_capture_ty, .next = pack } } };
            },
        }
    }

    /// A tag's payloads into its payload local: a single payload converts
    /// directly; several fill the payload struct, last to first, each read
    /// from the source payload struct in front of its conversion.
    fn stepTagPayloadBoundary(self: *Lowerer, where: LowerSite, frame: *BoundaryFrame, task: @FieldType(BoundaryTask, "tag_payload"), input: ?(?LIR.CFStmtId)) Common.LowerError!BoundaryStep {
        switch (frame.cursor) {
            // Start: fill the payload struct from one local per payload.
            0 => {
                frame.target_tys = try GuardedList.dupe(self.allocator, Type.TypeId, self.types.span(task.target_payloads));
                frame.source_tys = try GuardedList.dupe(self.allocator, Type.TypeId, self.types.span(task.source_payloads));
                if (frame.target_tys.len != frame.source_tys.len) Common.invariant("tag payload boundary saw different arities");
                if (frame.target_tys.len == 1) {
                    return .{ .tail = .{ .into_storage = .{ .target = task.target, .target_ty = frame.target_tys[0], .source = task.source, .source_ty = frame.source_tys[0], .next = task.next } } };
                }
                frame.locals = try self.allocator.alloc(LIR.LocalId, frame.target_tys.len);
                for (frame.locals, 0..) |*local, i| {
                    local.* = if (self.isZstLocal(task.target))
                        try self.addLocalForLayout(.zst)
                    else
                        try self.addLocalForLayout(self.localFieldLayout(task.target, @intCast(i)));
                }
                frame.current = if (self.isZstLocal(task.target))
                    try self.assignZst(where, task.target, task.next)
                else
                    try self.result.store.addCFStmt(.{ .assign_struct = .{
                        .target = task.target,
                        .fields = try self.result.store.addLocalSpan(frame.locals),
                        .next = task.next,
                    } }, where.glue());
                frame.index = frame.target_tys.len;
            },
            // A payload converted; read it from the source payload struct.
            1 => {
                frame.cursor = 2;
                return .{ .call = .{ .ref_read = .{
                    .target = frame.first,
                    .storage_layout = frame.layout_idx,
                    .op = .field(task.source, @intCast(frame.index)),
                    .next = input.?.?,
                } } };
            },
            else => frame.current = input.?.?,
        }
        if (frame.index == 0) return .{ .ret = frame.current };
        frame.index -= 1;
        const i = frame.index;
        frame.layout_idx = if (self.isZstLocal(task.source)) layout.Idx.zst else self.localFieldLayout(task.source, @intCast(i));
        frame.first = try self.addLocalForLayout(frame.layout_idx);
        frame.cursor = 1;
        return .{ .call = .{ .into_storage = .{ .target = frame.locals[i], .target_ty = frame.target_tys[i], .source = frame.first, .source_ty = frame.source_tys[i], .next = frame.current } } };
    }

    /// Two struct layouts whose fields correspond one to one by original
    /// index: each target field local is read from its source field, last to
    /// first. None when the fields do not correspond.
    fn stepStructLayoutBoundary(self: *Lowerer, where: LowerSite, frame: *BoundaryFrame, task: @FieldType(BoundaryTask, "struct_layout"), input: ?(?LIR.CFStmtId)) Common.LowerError!BoundaryStep {
        const target_info = self.result.layouts.getStructInfo(task.target_content);
        const source_info = self.result.layouts.getStructInfo(task.source_content);
        if (input) |read| {
            frame.current = read.?;
        } else {
            if (target_info.fields.len != source_info.fields.len) return .{ .ret = null };

            const field_count = target_info.fields.len;
            const filled = try self.allocator.alloc(bool, field_count);
            defer self.allocator.free(filled);
            @memset(filled, false);

            for (0..field_count) |i| {
                const target_field = target_info.fields.get(i);
                if (target_field.is_padding) return .{ .ret = null };
                if (target_field.index >= field_count) return .{ .ret = null };
                if (filled[target_field.index]) return .{ .ret = null };
                filled[target_field.index] = true;
            }
            for (filled) |was_filled| {
                if (!was_filled) return .{ .ret = null };
            }

            frame.locals = try self.allocator.alloc(LIR.LocalId, field_count);
            for (0..field_count) |i| {
                const target_field = target_info.fields.get(i);
                frame.locals[target_field.index] = try self.addLocalForLayout(target_field.layout);
            }

            frame.current = try self.result.store.addCFStmt(.{ .assign_struct = .{
                .target = task.target,
                .fields = try self.result.store.addLocalSpan(frame.locals),
                .next = task.next,
            } }, where.glue());
            frame.index = field_count;
        }
        if (frame.index == 0) return .{ .ret = frame.current };
        frame.index -= 1;
        const target_field = target_info.fields.get(frame.index);
        const source_field = structFieldByOriginalIndex(source_info.fields, target_field.index) orelse return .{ .ret = null };
        if (source_field.is_padding) return .{ .ret = null };
        return .{ .call = .{ .ref_read = .{
            .target = frame.locals[target_field.index],
            .storage_layout = source_field.layout,
            .op = .field(task.source, target_field.index),
            .next = frame.current,
        } } };
    }

    /// Two equivalent tag-union layouts: each source variant converts in its
    /// own branch of a switch on the source's discriminant. None when the
    /// layouts are not equivalent.
    fn stepTagUnionLayoutBoundary(self: *Lowerer, where: LowerSite, frame: *BoundaryFrame, task: @FieldType(BoundaryTask, "tag_union_layout"), input: ?(?LIR.CFStmtId)) Common.LowerError!BoundaryStep {
        const target_info = self.result.layouts.getTagUnionInfo(task.target_content);
        const source_info = self.result.layouts.getTagUnionInfo(task.source_content);
        const variant_count = source_info.variants.len;
        if (input) |branch| {
            frame.branches[frame.index] = .{ .value = @intCast(frame.index), .body = branch.? };
            frame.index += 1;
        } else {
            if (!try self.layoutsEquivalent(
                self.result.store.getLocal(task.target).layout_idx,
                self.result.store.getLocal(task.source).layout_idx,
            )) {
                return .{ .ret = null };
            }
            if (target_info.variants.len != variant_count) return .{ .ret = null };
            if (self.isZstLocal(task.source)) {
                return .{ .tail = .{ .tag_union_layout_variant = .{ .target = task.target, .target_content = task.target_content, .target_index = 0, .source = task.source, .source_content = task.source_content, .source_index = 0, .next = task.next } } };
            }
            frame.branches = try self.allocator.alloc(LIR.CFSwitchBranch, variant_count);
        }
        if (frame.index < variant_count) {
            const variant_index: layout.VariantIndex = @intCast(frame.index);
            return .{ .call = .{ .tag_union_layout_variant = .{ .target = task.target, .target_content = task.target_content, .target_index = variant_index, .source = task.source, .source_content = task.source_content, .source_index = variant_index, .next = task.next } } };
        }

        const disc = try self.addLocalForLayout(.u32);
        const impossible = try self.result.store.addCFStmt(.{ .runtime_error = {} }, where.glue());
        const switch_stmt = try self.result.store.addCFStmt(.{ .switch_stmt = .{
            .cond = disc,
            .branches = try self.result.store.addCFSwitchBranches(frame.branches),
            .default_branch = impossible,
            .default_is_cold = true,
            .continuation = null,
        } }, where.glue());
        return .{ .ret = try self.addAssignRef(where.glue(), disc, LIR.RefOp.discriminant(task.source), switch_stmt) };
    }

    fn stepTagUnionLayoutVariantBoundary(self: *Lowerer, where: LowerSite, frame: *BoundaryFrame, task: @FieldType(BoundaryTask, "tag_union_layout_variant"), input: ?(?LIR.CFStmtId)) Common.LowerError!BoundaryStep {
        if (input) |converted| {
            return .{ .tail = .{ .ref_read = .{
                .target = frame.second,
                .storage_layout = frame.layout_idx,
                .op = .tagPayloadStruct(task.source, task.source_index, task.source_index),
                .next = converted.?,
            } } };
        }
        const target = task.target;
        const next = task.next;
        const target_info = self.result.layouts.getTagUnionInfo(task.target_content);
        const source_info = self.result.layouts.getTagUnionInfo(task.source_content);
        const target_payload_layout = target_info.variants.get(task.target_index).payload_layout;
        const source_payload_layout = source_info.variants.get(task.source_index).payload_layout;
        const target_payload_content = self.result.layouts.getLayout(target_payload_layout);
        const source_payload_content = self.result.layouts.getLayout(source_payload_layout);
        const target_payload_is_zst = self.result.layouts.isZeroSized(target_payload_content);
        const source_payload_is_zst = self.result.layouts.isZeroSized(source_payload_content);
        if (target_payload_is_zst != source_payload_is_zst) {
            Common.invariant("equivalent tag-union layout boundary saw mismatched zero-sized payloads");
        }
        if (target_payload_is_zst) {
            if (self.isZstLocal(target)) return .{ .ret = try self.assignZst(where, target, next) };
            return .{ .ret = try self.result.store.addCFStmt(.{ .assign_tag = .{
                .target = target,
                .variant_index = task.target_index,
                .discriminant = task.target_index,
                .payload = null,
                .next = next,
            } }, where.glue()) };
        }

        const target_payload = try self.addLocalForLayout(target_payload_layout);
        frame.second = try self.addLocalForLayout(source_payload_layout);
        frame.layout_idx = source_payload_layout;
        const assign_tag = if (self.isZstLocal(target))
            try self.assignZst(where, target, next)
        else
            try self.result.store.addCFStmt(.{ .assign_tag = .{
                .target = target,
                .variant_index = task.target_index,
                .discriminant = task.target_index,
                .payload = target_payload,
                .next = next,
            } }, where.glue());
        return .{ .call = .{ .box = .{ .target = target_payload, .source = frame.second, .source_layout = source_payload_layout, .next = assign_tag } } };
    }

    fn structFieldByOriginalIndex(fields: layout.StructField.SafeMultiList.Slice, index: u32) ?layout.StructField {
        for (0..fields.len) |i| {
            const field = fields.get(i);
            if (field.index == index) return field;
        }
        return null;
    }

    /// Whether two layouts are equivalent: the conjunction of every check
    /// their structures reach, stopping at the first that fails. A pair
    /// already compared, or being compared, is assumed equivalent.
    fn layoutsEquivalent(self: *Lowerer, lhs: layout.Idx, rhs: layout.Idx) Common.LowerError!bool {
        var scan = LayoutEquivalenceScan{ .lowerer = self, .visited = std.AutoHashMap(u64, void).init(self.allocator) };
        defer scan.visited.deinit();
        return try LayoutEquivalenceScan.Eval.run(self.allocator, &scan, .{ .pair = .{ .lhs = lhs, .rhs = rhs } });
    }

    const LayoutEquivalenceScan = struct {
        lowerer: *Lowerer,
        visited: std.AutoHashMap(u64, void),

        const Eval = AnyAll.Evaluation(Leaf, LayoutEquivalenceScan);

        /// A pair of layouts to compare, or a check already decided.
        const Leaf = union(enum) {
            pair: struct { lhs: layout.Idx, rhs: layout.Idx },
            decided: bool,
        };

        pub fn enter(scan: *LayoutEquivalenceScan, items: Eval.Items, leaf: Leaf) Allocator.Error!Eval.Expansion {
            const pair = switch (leaf) {
                .decided => |value| return .{ .value = value },
                .pair => |pair| pair,
            };
            if (pair.lhs == pair.rhs) return .{ .value = true };
            const key = (@as(u64, @backingInt(pair.lhs)) << 32) | @as(u64, @backingInt(pair.rhs));
            if (scan.visited.contains(key)) return .{ .value = true };
            try scan.visited.put(key, {});

            const layouts = &scan.lowerer.result.layouts;
            const lhs = layouts.getLayout(pair.lhs);
            const rhs = layouts.getLayout(pair.rhs);
            if (lhs.eql(rhs)) return .{ .value = true };
            if (lhs.tag != rhs.tag) return .{ .value = false };

            switch (lhs.tag) {
                .scalar,
                .erased_callable,
                => return .{ .value = lhs.eql(rhs) },
                .zst,
                .hole,
                .dynamic,
                .box_of_zst,
                .list_of_zst,
                => return .{ .value = true },
                .box,
                .list,
                .ptr,
                => try addPair(items, lhs.getIdx(), rhs.getIdx()),
                .closure => try addPair(items, lhs.getClosure().captures_layout_idx, rhs.getClosure().captures_layout_idx),
                .struct_ => {
                    const lhs_info = layouts.getStructInfo(lhs);
                    const rhs_info = layouts.getStructInfo(rhs);
                    if (lhs_info.alignment != rhs_info.alignment) return .{ .value = false };
                    if (lhs_info.size() != rhs_info.size()) return .{ .value = false };
                    if (lhs_info.fields.len != rhs_info.fields.len) return .{ .value = false };
                    for (0..lhs_info.fields.len) |index| {
                        const lhs_field = lhs_info.fields.get(index);
                        const rhs_field = rhs_info.fields.get(index);
                        if (lhs_field.index != rhs_field.index or lhs_field.is_padding != rhs_field.is_padding) {
                            try items.add(.{ .decided = false });
                            break;
                        }
                        try addPair(items, lhs_field.layout, rhs_field.layout);
                    }
                },
                .tag_union => {
                    const lhs_info = layouts.getTagUnionInfo(lhs);
                    const rhs_info = layouts.getTagUnionInfo(rhs);
                    if (lhs_info.alignment != rhs_info.alignment) return .{ .value = false };
                    if (lhs_info.size() != rhs_info.size()) return .{ .value = false };
                    if (!std.meta.eql(lhs_info.data.discriminant_offset, rhs_info.data.discriminant_offset)) return .{ .value = false };
                    if (lhs_info.data.discriminant_size != rhs_info.data.discriminant_size) return .{ .value = false };
                    if (lhs_info.variants.len != rhs_info.variants.len) return .{ .value = false };
                    for (0..lhs_info.variants.len) |index| {
                        try addPair(items, lhs_info.variants.get(index).payload_layout, rhs_info.variants.get(index).payload_layout);
                    }
                },
            }
            return .{ .group = .all };
        }

        pub fn exit(_: *LayoutEquivalenceScan, _: Leaf, _: ?bool) std.mem.Allocator.Error!void {}

        fn addPair(items: Eval.Items, lhs: layout.Idx, rhs: layout.Idx) Allocator.Error!void {
            try items.add(.{ .pair = .{ .lhs = lhs, .rhs = rhs } });
        }
    };

    fn maybeAssignDirectLayoutBoundary(
        self: *Lowerer,
        where: LowerSite,
        target: LIR.LocalId,
        source: LIR.LocalId,
        next: LIR.CFStmtId,
    ) Common.LowerError!?LIR.CFStmtId {
        const target_layout = self.result.store.getLocal(target).layout_idx;
        const source_layout = self.result.store.getLocal(source).layout_idx;
        if (self.layoutsMatch(target_layout, source_layout)) return try self.assignLocal(where, target, source, next);

        const target_content = self.result.layouts.getLayout(target_layout);
        const source_content = self.result.layouts.getLayout(source_layout);
        if (target_content.tag == .box and try self.layoutsEquivalent(target_content.getIdx(), source_layout)) {
            return try self.assignUnaryLowLevel(where, target, .box_box, source, next);
        }
        if (target_content.tag == .box_of_zst and self.result.layouts.isZeroSized(source_content)) {
            return try self.assignUnaryLowLevel(where, target, .box_box, source, next);
        }
        if (source_content.tag == .box and try self.layoutsEquivalent(source_content.getIdx(), target_layout)) {
            return try self.assignUnaryLowLevel(where, target, .box_unbox, source, next);
        }
        if (source_content.tag == .box_of_zst and self.result.layouts.isZeroSized(target_content)) {
            return try self.assignUnaryLowLevel(where, target, .box_unbox, source, next);
        }
        if (self.isZstLocal(target)) {
            if (!self.isZstLocal(source)) {
                Common.invariant("typed boundary tried to store non-zero-sized source into zero-sized target");
            }
            return try self.assignZst(where, target, next);
        }
        return null;
    }

    fn callableVariantIndexBySource(variants: anytype, source: Common.Symbol) usize {
        for (0..variants.len) |index| {
            const variant = GuardedList.at(variants, index);
            if (variant.source == source) return index;
        }
        Common.invariant("callable boundary target type did not contain source variant");
    }

    /// The position of `needle` in `tags`: the same label and the same payload
    /// types, since a joined row may hold one label at two payload types
    /// (design.md "Row Joins").
    /// The position of `needle` in `tags`. A name identifies a tag within its
    /// row: the two sides of a boundary may store its payloads differently,
    /// which is what the boundary converts.
    fn tagIndexInTags(tags: anytype, needle: Type.Tag) usize {
        for (0..tags.len) |index| {
            const tag = GuardedList.at(tags, index);
            if (tag.name == needle.name and tag.checked_name == needle.checked_name) return index;
        }
        Common.invariant("tag union boundary target type did not contain source tag");
    }

    fn captureFieldIndexInFields(fields: anytype, needle: Type.CaptureField) usize {
        for (0..fields.len) |index| {
            const field = GuardedList.at(fields, index);
            // CaptureId is the exact identity of a capture-record field.
            if (field.capture_id == needle.capture_id) return index;
        }
        Common.invariant("capture record boundary target field was absent from source");
    }

    fn recordFieldIndexInFields(fields: anytype, name: Type.names.RecordFieldNameId) usize {
        for (0..fields.len) |index| {
            const field = GuardedList.at(fields, index);
            if (field.name == name) return index;
        }
        Common.invariant("record boundary target field was absent from source");
    }

    fn assignLocal(self: *Lowerer, where: LowerSite, target: LIR.LocalId, source: LIR.LocalId, next: LIR.CFStmtId) Common.LowerError!LIR.CFStmtId {
        if (self.isZstLocal(target)) {
            if (!self.isZstLocal(source)) {
                Common.invariant("local assignment from non-zero-sized source into zero-sized target");
            }
            return try self.assignZst(where, target, next);
        }
        if (@import("builtin").mode == .debug) {
            const target_layout = self.result.store.getLocal(target).layout_idx;
            const source_layout = self.result.store.getLocal(source).layout_idx;
            // Layout indices identify store entries, so distinct indices can
            // still describe the same representation. Keep the common exact
            // index check as cheap as before, inspect entries only for distinct
            // indices, and only walk layouts for recursive equivalents.
            if (target_layout != source_layout and
                !self.layoutsShareRepresentation(target_layout, source_layout) and
                !try self.layoutsEquivalent(target_layout, source_layout) and
                !try self.result.layouts.acceptsAtHoles(self.allocator, source_layout, target_layout))
            {
                Common.invariant("local assignment representations differed without an explicit boundary");
            }
        }
        return try self.assignExisting(where, target, .local(source), next);
    }

    /// Give `target` an existing value: another local's, or a part of one. A
    /// branch of a value join that ends here writes the join's parameter with
    /// an explicit `initialize_join_param` where the value can hold refcounted
    /// data, which tells ARC which value the branch gives the parameter: it can
    /// then take a list out of a dying record in the branch that gives the list.
    fn assignExisting(self: *Lowerer, where: LowerSite, target: LIR.LocalId, op: LIR.RefOp, next: LIR.CFStmtId) Common.LowerError!LIR.CFStmtId {
        const layout_idx = self.result.store.getLocal(target).layout_idx;
        if (self.enclosingValueJoin(next, target) == null or !self.result.layouts.layoutContainsRefcounted(self.result.layouts.getLayout(layout_idx))) {
            return try self.addAssignRef(where.source(), target, op, next);
        }
        const value = if (op.kind == .local) op.source else try self.addLocalForLayout(layout_idx);
        self.noteErasedOwnerDefinition(target, null);
        const write = try self.result.store.addCFStmt(.{ .set_local = .{
            .target = target,
            .value = value,
            .mode = .initialize_join_param,
            .next = next,
        } }, where.source());
        return if (op.kind == .local) write else try self.addAssignRef(where.source(), value, op, write);
    }

    fn assignZst(self: *Lowerer, where: LowerSite, target: LIR.LocalId, next: LIR.CFStmtId) Common.LowerError!LIR.CFStmtId {
        if (!self.isZstLocal(target)) {
            Common.invariant("zero-sized assignment target was not a zero-sized layout");
        }
        return try self.result.store.addCFStmt(.{ .assign_struct = .{
            .target = target,
            .fields = LIR.LocalSpan.empty(),
            .next = next,
        } }, where.source());
    }

    fn isZstLocal(self: *Lowerer, local: LIR.LocalId) bool {
        const layout_idx = self.result.store.getLocal(local).layout_idx;
        return self.result.layouts.isZeroSized(self.result.layouts.getLayout(layout_idx));
    }

    fn knownLayoutForType(self: *Lowerer, ty: Type.TypeId) ?layout.Idx {
        return self.type_layouts.get(ty);
    }

    fn deinitStaticInitializerSlots(self: *Lowerer) void {
        var buckets = self.static_initializer_slots.valueIterator();
        while (buckets.next()) |bucket| bucket.deinit(self.allocator);
        self.static_initializer_slots.deinit();
    }

    fn deinitNamedLayoutIndex(self: *Lowerer) void {
        var buckets = self.named_layout_index.valueIterator();
        while (buckets.next()) |bucket| bucket.deinit(self.allocator);
        self.named_layout_index.deinit();
    }

    fn namedRepresentationKey(
        named: std.meta.fieldInfo(Type.Content, .named).type,
    ) NamedRepresentationKey {
        const compares_backing_metadata = named.kind != .alias and
            (named.builtin_owner.get() == null or !generatedEvidenceOwnerUsesBacking(named.builtin_owner.get().?));
        const backing = named.backing.get();
        return .{
            .kind = named.kind,
            .named_type_module = named.named_type.module.bytes,
            .def_module = named.def.module,
            .source_decl = named.def.source_decl.get(),
            .type_name_if_undeclared = if (named.def.source_decl.get() == null) named.def.type_name else null,
            .builtin_owner = named.builtin_owner.get(),
            .args_len = named.args.len,
            .has_backing = backing != null,
            .backing_use = if (compares_backing_metadata and backing != null) backing.?.use else null,
            .backing_authority = if (compares_backing_metadata and backing != null) backing.?.authority else null,
        };
    }

    /// The named layout bucket `ty` belongs to, for tests.
    fn namedLayoutCandidatesForTest(self: *Lowerer, ty: Type.TypeId) Common.LowerError!?std.ArrayList(Type.TypeId) {
        return self.named_layout_index.get(.{
            .named = namedRepresentationKey(self.types.get(ty).named),
            .shape = try self.representationShape(ty),
        });
    }

    fn rememberLayoutForType(self: *Lowerer, ty: Type.TypeId, layout_idx: layout.Idx) Common.LowerError!void {
        const existing_layout = self.type_layouts.get(ty);
        if (existing_layout) |existing| std.debug.assert(existing == layout_idx);
        try self.type_layouts.put(ty, layout_idx);
        if (existing_layout != null) return;

        const named = switch (self.types.get(ty)) {
            .named => |named| named,
            .primitive, .record, .capture_record, .tuple, .tag_union, .callable, .list, .box, .erased_fn, .erased_capture_ptr, .zst, .hole => return,
        };
        const gop = try self.named_layout_index.getOrPut(.{
            .named = namedRepresentationKey(named),
            .shape = try self.representationShape(ty),
        });
        if (!gop.found_existing) gop.value_ptr.* = .empty;
        try gop.value_ptr.append(self.allocator, ty);
    }

    /// Which type a recursive value's slot has. A slot is always a `Box`
    /// allocation of its own, reserved before the value exists.
    const RecursiveSlotStorage = enum {
        /// The value is a `Box` with an allocation of its own, whose type the
        /// slot takes.
        value,
        /// The slot is a `Box` of the value.
        boxed,
        /// The value is an erased callable. A `Box` of one is the callable
        /// itself, so the slot is a `Box` of that `Box`.
        boxed_erased_callable,
    };

    /// The slot storage of a value of type `ty`, which may still be lowering.
    /// Agrees with `recursiveSlotStorage` of the lowered type.
    fn solvedRecursiveSlotStorage(self: *Lowerer, ty: Ref) Common.LowerError!RecursiveSlotStorage {
        if (try self.solvedIsErasedCallable(ty)) return .boxed_erased_callable;
        var visited: std.AutoHashMapUnmanaged(Ref, void) = .empty;
        defer visited.deinit(self.allocator);
        var current = ty;
        while (true) {
            const root = self.resolveRef(current);
            if ((try visited.getOrPut(self.allocator, root)).found_existing) return .boxed;

            const content = self.solved.types.get(root.ty);
            if (content == .box) {
                return if (try self.solvedIsErasedCallable(.{ .ty = content.box, .env = root.env })) .boxed else .value;
            }
            if (content != .named) return .boxed;
            const backing = content.named.backing.get() orelse return .boxed;
            current = .{ .ty = backing.ty, .env = root.env };
        }
    }

    /// Whether `ty`, through transparent aliases, lowers to an erased callable.
    fn solvedIsErasedCallable(self: *Lowerer, ty: Ref) Common.LowerError!bool {
        var visited: std.AutoHashMapUnmanaged(Ref, void) = .empty;
        defer visited.deinit(self.allocator);
        var current = ty;
        while (true) {
            const root = self.resolveRef(current);
            if ((try visited.getOrPut(self.allocator, root)).found_existing) Common.invariant("transparent alias chain reached slot selection as a cycle");
            const content = self.solved.types.get(root.ty);
            if (content == .erased) return true;
            if (content == .func) {
                return self.solved.types.get(self.resolveRef(.{ .ty = content.func.callable, .env = root.env }).ty) == .erased;
            }
            if (content != .named or content.named.kind != .alias) return false;
            const backing = content.named.backing.get() orelse Common.invariant("transparent alias reached slot selection without a backing type");
            current = .{ .ty = backing.ty, .env = root.env };
        }
    }

    fn recursiveSlotStorage(self: *Lowerer, ty: Type.TypeId) Common.LowerError!RecursiveSlotStorage {
        if (try self.isErasedCallableValueType(ty)) return .boxed_erased_callable;
        var visited = collections.DenseMap(Type.TypeId, void).init(self.allocator);
        defer visited.deinit();
        var current = ty;
        while (true) {
            if (visited.contains(current)) return .boxed;
            try visited.put(current, {});

            const content = self.types.get(current);
            if (content == .box) return if (try self.isErasedCallableValueType(content.box)) .boxed else .value;
            if (content != .named) return .boxed;
            const backing = content.named.backing.get() orelse return .boxed;
            current = backing.ty;
        }
    }

    /// Whether `ty`, through transparent aliases, is an erased callable.
    fn isErasedCallableValueType(self: *Lowerer, ty: Type.TypeId) Common.LowerError!bool {
        var seen = collections.DenseMap(Type.TypeId, void).init(self.allocator);
        defer seen.deinit();
        var current = ty;
        while (true) {
            if ((try seen.getOrPut(current)).found_existing) Common.invariant("transparent alias chain reached layout lowering as a cycle");
            switch (self.types.get(current)) {
                .erased_fn => return true,
                .named => |named| {
                    if (named.kind != .alias) return false;
                    const backing = named.backing.get() orelse Common.invariant("transparent alias reached layout lowering without a backing type");
                    current = backing.ty;
                },
                .primitive, .record, .capture_record, .tuple, .tag_union, .callable, .list, .box, .erased_capture_ptr, .zst, .hole => return false,
            }
        }
    }

    fn recursiveSlotLayoutOfType(self: *Lowerer, ty: Type.TypeId) Common.LowerError!layout.Idx {
        return try self.layoutOfType(try self.recursiveSlotTypeOfType(ty));
    }

    fn recursiveSlotTypeOfType(self: *Lowerer, ty: Type.TypeId) Common.LowerError!Type.TypeId {
        return try self.recursiveSlotTypeForStorage(ty, try self.recursiveSlotStorage(ty));
    }

    fn recursiveSlotTypeForStorage(self: *Lowerer, ty: Type.TypeId, storage: RecursiveSlotStorage) Common.LowerError!Type.TypeId {
        if (storage == .value) return ty;
        if (self.recursive_slot_types.get(ty)) |existing| return existing;
        if (self.worker_callback) {
            self.missingWorkerPreparation("Solved-LIR worker referenced an unprepared recursive slot type");
        }
        const payload_ty = switch (storage) {
            .value => unreachable, // returned above
            .boxed => ty,
            .boxed_erased_callable => try self.types.add(.{ .box = ty }),
        };
        const slot_ty = try self.types.add(.{ .box = payload_ty });
        try self.recursive_slot_types.put(ty, slot_ty);
        return slot_ty;
    }

    fn knownLayoutForEquivalentNamedType(self: *Lowerer, ty: Type.TypeId) Common.LowerError!?EquivalentNamedLayout {
        const named = switch (self.types.get(ty)) {
            .named => |named| named,
            .primitive, .record, .capture_record, .tuple, .tag_union, .callable, .list, .box, .erased_fn, .erased_capture_ptr, .zst, .hole => return null,
        };
        const candidates = self.named_layout_index.get(.{
            .named = namedRepresentationKey(named),
            .shape = try self.representationShape(ty),
        }) orelse return null;
        var visited = std.AutoHashMap(u64, void).init(self.allocator);
        defer visited.deinit();
        for (candidates.items) |other_ty| {
            if (other_ty == ty) continue;
            visited.clearRetainingCapacity();
            if (try self.representationTypesEquivalent(ty, other_ty, &visited)) {
                const layout_idx = self.type_layouts.get(other_ty) orelse
                    Common.invariant("named layout index referenced a type without a layout");
                return .{ .ty = other_ty, .layout_idx = layout_idx };
            }
        }
        return null;
    }

    /// A summary of a type that representation-equivalent types share. A type
    /// that reaches a cycle unfolds to an infinite tree and so is equivalent
    /// only to other such types; a finite type's hash covers its structure
    /// over exactly the parts `representationTypesEquivalent` compares.
    const RepresentationShape = union(enum) {
        finite: u64,
        cyclic,
    };

    /// One type whose shape is waiting on its components' shapes.
    const RepresentationShapeFrame = struct {
        ty: Type.TypeId,
        children_start: usize,
        next: usize,
    };

    fn representationShape(self: *Lowerer, root: Type.TypeId) Common.LowerError!RepresentationShape {
        if (self.representation_shapes.get(root)) |shape| return shape;
        var children: std.ArrayList(Type.TypeId) = .empty;
        defer children.deinit(self.allocator);
        var frames: std.ArrayList(RepresentationShapeFrame) = .empty;
        defer frames.deinit(self.allocator);
        var on_stack = self.type_set_pool.acquire();
        defer self.type_set_pool.release(&on_stack);
        var reaches_cycle = self.type_set_pool.acquire();
        defer self.type_set_pool.release(&reaches_cycle);

        try self.pushRepresentationShapeFrame(&frames, &children, &on_stack, root);
        while (frames.items.len > 0) {
            const frame = &frames.items[frames.items.len - 1];
            if (frame.next < children.items.len) {
                const child = children.items[frame.next];
                frame.next += 1;
                if (on_stack.contains(child)) {
                    try reaches_cycle.put(frame.ty, {});
                } else if (self.representation_shapes.get(child)) |shape| {
                    if (shape == .cyclic) try reaches_cycle.put(frame.ty, {});
                } else {
                    try self.pushRepresentationShapeFrame(&frames, &children, &on_stack, child);
                }
                continue;
            }
            const finished = frames.pop().?;
            _ = on_stack.remove(finished.ty);
            const shape: RepresentationShape = if (reaches_cycle.contains(finished.ty))
                .cyclic
            else
                .{ .finite = try self.finiteRepresentationShapeHash(finished.ty, children.items[finished.children_start..]) };
            children.shrinkRetainingCapacity(finished.children_start);
            try self.representation_shapes.put(finished.ty, shape);
            if (shape == .cyclic) if (frames.items.len > 0) {
                try reaches_cycle.put(frames.items[frames.items.len - 1].ty, {});
            };
        }
        return self.representation_shapes.get(root).?;
    }

    fn pushRepresentationShapeFrame(
        self: *Lowerer,
        frames: *std.ArrayList(RepresentationShapeFrame),
        children: *std.ArrayList(Type.TypeId),
        on_stack: *collections.DenseMap(Type.TypeId, void),
        ty: Type.TypeId,
    ) Common.LowerError!void {
        try on_stack.put(ty, {});
        const children_start = children.items.len;
        try self.appendRepresentationShapeChildren(children, ty);
        try frames.append(self.allocator, .{ .ty = ty, .children_start = children_start, .next = children_start });
    }

    /// The component types `representationTypesEquivalent` compares, in a
    /// fixed order.
    fn appendRepresentationShapeChildren(self: *Lowerer, children: *std.ArrayList(Type.TypeId), ty: Type.TypeId) Common.LowerError!void {
        switch (self.types.get(ty)) {
            .primitive, .zst, .hole, .erased_capture_ptr => {},
            .list, .box => |elem| try children.append(self.allocator, elem),
            .tuple => |elems| try self.appendTypeSpan(children, elems),
            .record => |fields| {
                const field_span = self.types.fieldSpan(fields);
                for (0..field_span.len) |index| try children.append(self.allocator, GuardedList.at(field_span, index).ty);
            },
            .capture_record => |fields| {
                const field_span = self.types.captureFieldSpan(fields);
                for (0..field_span.len) |index| try children.append(self.allocator, GuardedList.at(field_span, index).ty);
            },
            .tag_union => |tags| {
                const tag_span = self.types.tagSpan(tags);
                for (0..tag_span.len) |index| try self.appendTypeSpan(children, GuardedList.at(tag_span, index).payloads);
            },
            .callable => |variants| try self.appendVariantCaptureTypes(children, variants),
            .erased_fn => |erased| try self.appendVariantCaptureTypes(children, erased.members),
            .named => |named| {
                try self.appendTypeSpan(children, named.args);
                if (named.backing.get()) |backing| try children.append(self.allocator, backing.ty);
            },
        }
    }

    fn appendVariantCaptureTypes(self: *Lowerer, children: *std.ArrayList(Type.TypeId), variants: Type.Span) Common.LowerError!void {
        const variant_span = self.types.fnVariantSpan(variants);
        for (0..variant_span.len) |index| {
            if (GuardedList.at(variant_span, index).capture_ty.get()) |capture_ty| try children.append(self.allocator, capture_ty);
        }
    }

    /// Hash a finite type from its own compared data and its components'
    /// finite shapes, given in `appendRepresentationShapeChildren` order.
    fn finiteRepresentationShapeHash(self: *Lowerer, ty: Type.TypeId, children: []const Type.TypeId) Common.LowerError!u64 {
        var hasher = std.hash.Wyhash.init(0);
        const content = self.types.get(ty);
        std.hash.autoHash(&hasher, std.meta.activeTag(content));
        switch (content) {
            .primitive => |primitive| std.hash.autoHash(&hasher, primitive),
            .zst, .hole, .erased_capture_ptr, .list, .box => {},
            .tuple => |elems| std.hash.autoHash(&hasher, elems.len),
            .record => |fields| {
                const field_span = self.types.fieldSpan(fields);
                std.hash.autoHash(&hasher, field_span.len);
                for (0..field_span.len) |index| std.hash.autoHash(&hasher, GuardedList.at(field_span, index).name);
            },
            .capture_record => |fields| std.hash.autoHash(&hasher, self.types.captureFieldSpan(fields).len),
            .tag_union => |tags| {
                const tag_span = self.types.tagSpan(tags);
                std.hash.autoHash(&hasher, tag_span.len);
                for (0..tag_span.len) |index| {
                    const tag = GuardedList.at(tag_span, index);
                    std.hash.autoHash(&hasher, tag.name);
                    std.hash.autoHash(&hasher, tag.checked_name);
                    std.hash.autoHash(&hasher, tag.payloads.len);
                }
            },
            .callable => |variants| self.hashVariantShapes(&hasher, variants),
            .erased_fn => |erased| {
                hasher.update(erased.source_fn_ty.bytes[0..]);
                self.hashVariantShapes(&hasher, erased.members);
            },
            .named => |named| {
                std.hash.autoHash(&hasher, named.kind);
                std.hash.autoHash(&hasher, named.def.source_decl);
                std.hash.autoHash(&hasher, named.builtin_owner);
                std.hash.autoHash(&hasher, named.args.len);
                std.hash.autoHash(&hasher, named.backing.get() != null);
            },
        }
        for (children) |child| {
            const child_shape = self.representation_shapes.get(child) orelse
                Common.invariant("finite representation shape hashed before its component");
            std.hash.autoHash(&hasher, child_shape.finite);
        }
        return hasher.final();
    }

    fn hashVariantShapes(self: *Lowerer, hasher: *std.hash.Wyhash, variants: Type.Span) void {
        const variant_span = self.types.fnVariantSpan(variants);
        std.hash.autoHash(hasher, variant_span.len);
        for (0..variant_span.len) |index| {
            const variant = GuardedList.at(variant_span, index);
            std.hash.autoHash(hasher, variant.source);
            std.hash.autoHash(hasher, variant.capture_ty != .none);
        }
    }

    /// Public equivalence compares the checked interface of two Lambda Mono
    /// types; nominal backings are private and stay uncompared. Representation
    /// equivalence additionally requires private backings (and so callable
    /// member sets) to match, which is what shared-layout reuse must key on:
    /// a layout's field slots, discriminant space, and dispatch targets are
    /// functions of the representation, not of the public interface.
    const EquivalenceMode = enum { public, representation, value_encoding };

    fn publicTypesEquivalent(
        self: *Lowerer,
        lhs_ty: Type.TypeId,
        rhs_ty: Type.TypeId,
        visited: *std.AutoHashMap(u64, void),
    ) Common.LowerError!bool {
        return try self.typesEquivalentInMode(.public, lhs_ty, rhs_ty, visited);
    }

    fn representationTypesEquivalent(
        self: *Lowerer,
        lhs_ty: Type.TypeId,
        rhs_ty: Type.TypeId,
        visited: *std.AutoHashMap(u64, void),
    ) Common.LowerError!bool {
        return try self.typesEquivalentInMode(.representation, lhs_ty, rhs_ty, visited);
    }

    /// Whether two types are equivalent in `mode`: the conjunction of every
    /// check their structures reach, in order, stopping at the first that
    /// fails. A pair already in `visited` is assumed equivalent.
    fn typesEquivalentInMode(
        self: *Lowerer,
        comptime mode: EquivalenceMode,
        lhs_ty: Type.TypeId,
        rhs_ty: Type.TypeId,
        visited: *std.AutoHashMap(u64, void),
    ) Common.LowerError!bool {
        const Scan = TypeEquivalenceScan(mode);
        var scan = Scan{ .lowerer = self, .visited = visited };
        return try Scan.Eval.run(self.allocator, &scan, .{ .pair = .{ .lhs = lhs_ty, .rhs = rhs_ty } });
    }

    /// One check of a type equivalence: a pair of types to compare, or a
    /// check already decided.
    const EquivalenceLeaf = union(enum) {
        pair: struct { lhs: Type.TypeId, rhs: Type.TypeId },
        decided: bool,
    };

    fn TypeEquivalenceScan(comptime mode: EquivalenceMode) type {
        return struct {
            const Scan = @This();
            const Eval = AnyAll.Evaluation(EquivalenceLeaf, Scan);

            lowerer: *Lowerer,
            visited: *std.AutoHashMap(u64, void),

            pub fn enter(scan: *Scan, items: Eval.Items, leaf: EquivalenceLeaf) Allocator.Error!Eval.Expansion {
                const pair = switch (leaf) {
                    .decided => |value| return .{ .value = value },
                    .pair => |pair| pair,
                };
                const self = scan.lowerer;
                if (pair.lhs == pair.rhs) return .{ .value = true };
                const key = (@as(u64, @backingInt(pair.lhs)) << 32) | @as(u64, @backingInt(pair.rhs));
                if (scan.visited.contains(key)) return .{ .value = true };
                try scan.visited.put(key, {});

                const lhs = self.types.get(pair.lhs);
                const rhs = self.types.get(pair.rhs);
                if (std.meta.activeTag(lhs) != std.meta.activeTag(rhs)) return .{ .value = false };

                switch (lhs) {
                    .primitive => |primitive| return .{ .value = primitive == rhs.primitive },
                    .zst, .hole, .erased_capture_ptr => return .{ .value = true },
                    .list => |elem| try addPair(items, elem, rhs.list),
                    .box => |elem| try addPair(items, elem, rhs.box),
                    .tuple => |elems| if (!try scan.addSpanPairs(items, elems, rhs.tuple)) return .{ .value = false },
                    .record => |fields| {
                        const lhs_fields = self.types.fieldSpan(fields);
                        const rhs_fields = self.types.fieldSpan(rhs.record);
                        if (lhs_fields.len != rhs_fields.len) return .{ .value = false };
                        for (0..lhs_fields.len) |index| {
                            const lhs_field = GuardedList.at(lhs_fields, index);
                            const rhs_field = GuardedList.at(rhs_fields, index);
                            if (lhs_field.name != rhs_field.name) {
                                try items.add(.{ .decided = false });
                                break;
                            }
                            try addPair(items, lhs_field.ty, rhs_field.ty);
                        }
                    },
                    .capture_record => |fields| {
                        const lhs_fields = self.types.captureFieldSpan(fields);
                        const rhs_fields = self.types.captureFieldSpan(rhs.capture_record);
                        if (lhs_fields.len != rhs_fields.len) return .{ .value = false };
                        for (0..lhs_fields.len) |index| {
                            const lhs_field = GuardedList.at(lhs_fields, index);
                            const rhs_field = GuardedList.at(rhs_fields, index);
                            if (!std.meta.eql(lhs_field.capture_id, rhs_field.capture_id)) {
                                try items.add(.{ .decided = false });
                                break;
                            }
                            try addPair(items, lhs_field.ty, rhs_field.ty);
                        }
                    },
                    .tag_union => |tags| {
                        const lhs_tags = self.types.tagSpan(tags);
                        const rhs_tags = self.types.tagSpan(rhs.tag_union);
                        if (lhs_tags.len != rhs_tags.len) return .{ .value = false };
                        for (0..lhs_tags.len) |index| {
                            const lhs_tag = GuardedList.at(lhs_tags, index);
                            const rhs_tag = GuardedList.at(rhs_tags, index);
                            if (lhs_tag.name != rhs_tag.name or lhs_tag.checked_name != rhs_tag.checked_name) {
                                try items.add(.{ .decided = false });
                                break;
                            }
                            if (!try scan.addSpanPairs(items, lhs_tag.payloads, rhs_tag.payloads)) {
                                try items.add(.{ .decided = false });
                                break;
                            }
                        }
                    },
                    .callable => |variants| if (!try scan.addVariantPairs(items, mode != .value_encoding, variants, rhs.callable)) return .{ .value = false },
                    .erased_fn => |erased| {
                        if (!std.mem.eql(u8, erased.source_fn_ty.bytes[0..], rhs.erased_fn.source_fn_ty.bytes[0..])) return .{ .value = false };
                        if (!try scan.addVariantPairs(items, true, erased.members, rhs.erased_fn.members)) return .{ .value = false };
                    },
                    .named => |named| if (!try scan.addNamedPairs(items, named, rhs.named)) return .{ .value = false },
                }
                return .{ .group = .all };
            }

            pub fn exit(_: *Scan, _: EquivalenceLeaf, _: ?bool) std.mem.Allocator.Error!void {}

            fn addPair(items: Eval.Items, lhs: Type.TypeId, rhs: Type.TypeId) Allocator.Error!void {
                try items.add(.{ .pair = .{ .lhs = lhs, .rhs = rhs } });
            }

            /// List the pairs of two type spans; false when their lengths
            /// differ.
            fn addSpanPairs(scan: *Scan, items: Eval.Items, lhs_span: Type.Span, rhs_span: Type.Span) Allocator.Error!bool {
                const lhs = scan.lowerer.types.span(lhs_span);
                const rhs = scan.lowerer.types.span(rhs_span);
                if (lhs.len != rhs.len) return false;
                for (0..lhs.len) |index| try addPair(items, GuardedList.at(lhs, index), GuardedList.at(rhs, index));
                return true;
            }

            /// List the capture pairs of two callable variant spans, with a
            /// failed check where a variant's own identity differs; false
            /// when their lengths differ.
            fn addVariantPairs(scan: *Scan, items: Eval.Items, compare_targets: bool, lhs_span: Type.Span, rhs_span: Type.Span) Allocator.Error!bool {
                const lhs = scan.lowerer.types.fnVariantSpan(lhs_span);
                const rhs = scan.lowerer.types.fnVariantSpan(rhs_span);
                if (lhs.len != rhs.len) return false;
                for (0..lhs.len) |index| {
                    const lhs_variant = GuardedList.at(lhs, index);
                    const rhs_variant = GuardedList.at(rhs, index);
                    // A finite callable stores its variant tag and captures.
                    // The specialization target belongs to its consumer, not
                    // its bytes. Erased entries retain the full comparison
                    // because they store an actual code pointer.
                    if (lhs_variant.source != rhs_variant.source or (compare_targets and lhs_variant.target != rhs_variant.target)) {
                        try items.add(.{ .decided = false });
                        return true;
                    }
                    if (std.meta.eql(lhs_variant.capture_ty, rhs_variant.capture_ty)) continue;
                    if (lhs_variant.capture_ty == .none or rhs_variant.capture_ty == .none) {
                        try items.add(.{ .decided = false });
                        return true;
                    }
                    try addPair(items, lhs_variant.capture_ty.get().?, rhs_variant.capture_ty.get().?);
                }
                return true;
            }

            /// List the checks of two named types after their own identity
            /// checks; false when those fail.
            fn addNamedPairs(
                scan: *Scan,
                items: Eval.Items,
                lhs: std.meta.fieldInfo(Type.Content, .named).type,
                rhs: std.meta.fieldInfo(Type.Content, .named).type,
            ) Allocator.Error!bool {
                const names = scan.lowerer.solved.lifted.names;
                if (lhs.kind != rhs.kind) return false;
                if (!std.mem.eql(u8, lhs.named_type.module.bytes[0..], rhs.named_type.module.bytes[0..])) return false;
                if (!std.mem.eql(u8, names.moduleIdentityBytes(lhs.def.module), names.moduleIdentityBytes(rhs.def.module))) return false;
                if (lhs.def.source_decl != rhs.def.source_decl) return false;
                if (lhs.def.source_decl.get() == null and
                    !std.mem.eql(u8, names.typeNameText(lhs.def.type_name), names.typeNameText(rhs.def.type_name)))
                {
                    return false;
                }
                if (!std.meta.eql(lhs.builtin_owner, rhs.builtin_owner)) return false;
                if (!try scan.addSpanPairs(items, lhs.args, rhs.args)) return false;

                const compares_backing = lhs.kind == .alias or
                    (if (lhs.builtin_owner.get()) |owner| generatedEvidenceOwnerUsesBacking(owner) else false) or
                    mode != .public;
                if (!compares_backing) return true;
                const lhs_backing = lhs.backing.get() orelse {
                    try items.add(.{ .decided = rhs.backing.get() == null });
                    return true;
                };
                const rhs_backing = rhs.backing.get() orelse {
                    try items.add(.{ .decided = false });
                    return true;
                };
                if (lhs.kind != .alias and
                    !(if (lhs.builtin_owner.get()) |owner| generatedEvidenceOwnerUsesBacking(owner) else false) and
                    (lhs_backing.use != rhs_backing.use or lhs_backing.authority != rhs_backing.authority))
                {
                    try items.add(.{ .decided = false });
                    return true;
                }
                try addPair(items, lhs_backing.ty, rhs_backing.ty);
                return true;
            }
        };
    }

    fn generatedEvidenceOwnerUsesBacking(owner: check.StaticDispatchRegistry.BuiltinOwner) bool {
        return owner == .fields or owner == .parse_tag_union_spec;
    }

    fn appendTypeSpan(self: *Lowerer, out: *std.ArrayList(Type.TypeId), span: Type.Span) Common.LowerError!void {
        const values = self.types.span(span);
        for (0..values.len) |index| try out.append(self.allocator, GuardedList.at(values, index));
    }

    fn layoutOfType(self: *Lowerer, ty: Type.TypeId) Common.LowerError!layout.Idx {
        if (self.knownLayoutForType(ty)) |existing| return existing;
        if (self.worker_callback) {
            self.missingWorkerPreparation("Solved-LIR worker referenced an unprepared layout");
        }
        if (try self.knownLayoutForEquivalentNamedType(ty)) |existing| {
            try self.rememberLayoutForType(ty, existing.layout_idx);
            if (self.type_layout_digests.get(existing.ty)) |digest| try self.type_layout_digests.put(ty, digest);
            try self.layout_owner_types.put(ty, existing.ty);
            return existing.layout_idx;
        }

        var graph = layout.Graph{};
        defer graph.deinit(self.allocator);

        var local_nodes = self.layout_node_pool.acquire();
        defer self.layout_node_pool.release(&local_nodes);
        var builder = LayoutGraphBuilder{
            .lowerer = self,
            .graph = &graph,
            .local_nodes = &local_nodes,
        };
        const root = try builder.inputForType(ty);
        var commit = try self.result.layouts.commitGraph(&graph, root);
        defer commit.deinit(self.allocator);

        if (layout.graphInputCommitted(root)) |layout_idx| {
            try self.rememberLayoutForType(ty, layout_idx);
            return layout_idx;
        }

        const node = layout.graphInputLocal(root) orelse Common.invariant("layout graph root was neither committed nor local");
        const local_types = try self.allocator.alloc(Type.TypeId, local_nodes.count());
        defer self.allocator.free(local_types);
        var local_type_iter = local_nodes.keyIterator();
        for (local_types) |*local_ty| {
            local_ty.* = (local_type_iter.next() orelse
                Common.invariant("local layout node map count exceeded its keys")).*;
        }
        // Equivalent named layouts are first-writer-wins, so preserve the dense
        // table's ascending TypeId order rather than DenseMap insertion order.
        std.mem.sort(Type.TypeId, local_types, {}, struct {
            fn lessThan(_: void, lhs: Type.TypeId, rhs: Type.TypeId) bool {
                return @backingInt(lhs) < @backingInt(rhs);
            }
        }.lessThan);
        for (local_types) |local_ty| {
            const mapped_node = local_nodes.get(local_ty) orelse
                Common.invariant("local layout node key had no mapped node");
            try self.rememberLayoutForType(local_ty, commit.value_layouts[@backingInt(mapped_node)]);
            if (commit.digests[@backingInt(mapped_node)]) |digest| {
                if (self.type_layout_digests.get(local_ty)) |existing| {
                    if (!std.mem.eql(u8, &existing, &digest)) Common.invariant("type layout digest changed across layout commits");
                } else {
                    try self.type_layout_digests.put(local_ty, digest);
                }
            }
        }
        return self.knownLayoutForType(ty) orelse commit.value_layouts[@backingInt(node)];
    }

    /// Whether a value of type `root` stores a function's captures inside
    /// itself, reached without following a box, a list or an erased callable.
    fn storesCaptures(self: *Lowerer, root: Type.TypeId) Common.LowerError!bool {
        var pending: std.ArrayList(Type.TypeId) = .empty;
        defer pending.deinit(self.allocator);
        var visited: collections.DenseMap(Type.TypeId, void) = .init(self.allocator);
        defer visited.deinit();
        try pending.append(self.allocator, root);
        while (pending.pop()) |ty| {
            if (self.types_storing_captures.get(ty)) |known| {
                if (!known) continue;
                try self.types_storing_captures.put(root, true);
                return true;
            }
            const content = self.types.get(ty);
            switch (content) {
                .primitive, .list, .box, .erased_fn, .erased_capture_ptr, .zst, .hole => continue,
                .named, .record, .capture_record, .tuple, .tag_union, .callable => {},
            }
            if ((try visited.getOrPut(ty)).found_existing) continue;
            switch (content) {
                .primitive, .list, .box, .erased_fn, .erased_capture_ptr, .zst, .hole => unreachable, // skipped above
                .named => |named| {
                    if (named.builtin_owner.get()) |owner| if (builtinOwnerLayout(owner) != null) continue;
                    const backing = named.backing.get() orelse Common.invariant("named type without runtime backing reached layout selection");
                    try pending.append(self.allocator, backing.ty);
                },
                .record => |fields| {
                    const span = self.types.fieldSpan(fields);
                    for (0..span.len) |index| try pending.append(self.allocator, GuardedList.at(span, index).ty);
                },
                .capture_record => |fields| {
                    const span = self.types.captureFieldSpan(fields);
                    for (0..span.len) |index| try pending.append(self.allocator, GuardedList.at(span, index).storage_ty);
                },
                .tuple => |items| try self.appendTypeSpan(&pending, items),
                .tag_union => |tags| {
                    const span = self.types.tagSpan(tags);
                    for (0..span.len) |index| try self.appendTypeSpan(&pending, GuardedList.at(span, index).payloads);
                },
                .callable => |variants| {
                    const span = self.types.fnVariantSpan(variants);
                    for (0..span.len) |index| {
                        if (GuardedList.at(span, index).capture_ty.get() == null) continue;
                        try self.types_storing_captures.put(root, true);
                        return true;
                    }
                },
            }
        }
        // Nothing `root` reaches stores captures, so no type visited does.
        var visited_types = visited.keyIterator();
        while (visited_types.next()) |ty| try self.types_storing_captures.put(ty.*, false);
        return false;
    }

    const LayoutGraphBuilder = struct {
        lowerer: *Lowerer,
        graph: *layout.Graph,
        local_nodes: *collections.DenseMap(Type.TypeId, layout.GraphNodeId),

        /// The layout graph input for `ty`. A type's input is built from its
        /// component types' inputs; each unfinished input waits in a
        /// `BuildFrame` on an explicit stack while a component's is built,
        /// so type nesting never becomes native call depth. Components are
        /// built, and graph entries reserved and appended, in the order a
        /// direct recursive build visited them.
        fn inputForType(self: *LayoutGraphBuilder, ty: Type.TypeId) Common.LowerError!layout.GraphInput {
            const allocator = self.lowerer.allocator;
            var frames: std.ArrayList(BuildFrame) = .empty;
            defer {
                for (frames.items) |*frame| frame.deinit(allocator);
                frames.deinit(allocator);
            }
            var step = try self.beginInput(ty);
            while (true) {
                switch (step) {
                    .push => |frame| {
                        try frames.append(allocator, frame);
                        step = try self.resumeBuild(&frames.items[frames.items.len - 1], null);
                    },
                    .child => |child_ty| step = try self.beginInput(child_ty),
                    .input => |input| {
                        if (frames.items.len == 0) return input;
                        step = try self.resumeBuild(&frames.items[frames.items.len - 1], .{ .input = input });
                    },
                    .done => |result| {
                        var finished = frames.pop().?;
                        finished.deinit(allocator);
                        if (frames.items.len == 0) return result.input;
                        step = try self.resumeBuild(&frames.items[frames.items.len - 1], result);
                    },
                }
            }
        }

        const BuildResult = union(enum) {
            input: layout.GraphInput,
            fields: layout.GraphFieldSpan,
            refs: layout.GraphInputSpan,
        };

        const BuildStep = union(enum) {
            /// Start a frame and resume it.
            push: BuildFrame,
            /// Build a component type's input for the top frame.
            child: Type.TypeId,
            /// A finished input, delivered to the top frame.
            input: layout.GraphInput,
            /// The top frame finished.
            done: BuildResult,
        };

        /// A graph entry waiting on its components' inputs.
        const BuildFrame = struct {
            kind: union(enum) {
                /// A node reserved for `ty`, filled from its content.
                node: struct { ty: Type.TypeId, node: layout.GraphNodeId },
                /// A declared-order nominal node filled from its fields.
                declared_order: struct { node: layout.GraphNodeId, declared_order: Type.Span, backing: Type.TypeId },
                /// A named type taking its backing's input.
                named_backing: struct { ty: Type.TypeId, backing: Type.TypeId },
                /// A node holding a multi-payload tuple. Its types belong to
                /// the refs frame below.
                payload_tuple: struct { node: layout.GraphNodeId, tys: []const Type.TypeId },
                /// Graph fields for component types. Owned.
                fields: struct { items: []layout.GraphField, tys: []Type.TypeId },
                /// Graph refs, one per tag or callable variant. Owned.
                refs: struct { refs: []layout.GraphInput, payloads: []RefPayload },
            },
            index: usize = 0,

            fn deinit(frame: *BuildFrame, allocator: Allocator) void {
                switch (frame.kind) {
                    .fields => |fields| {
                        allocator.free(fields.items);
                        allocator.free(fields.tys);
                    },
                    .refs => |refs| {
                        allocator.free(refs.refs);
                        for (refs.payloads) |payload| switch (payload) {
                            .tuple => |tys| allocator.free(tys),
                            .zst, .single => {},
                        };
                        allocator.free(refs.payloads);
                    },
                    .node, .declared_order, .named_backing, .payload_tuple => {},
                }
            }
        };

        /// What one tag's or callable variant's ref is built from.
        const RefPayload = union(enum) {
            zst,
            single: Type.TypeId,
            /// Owned.
            tuple: []Type.TypeId,
        };

        fn beginInput(self: *LayoutGraphBuilder, start: Type.TypeId) Common.LowerError!BuildStep {
            const lowerer = self.lowerer;
            const allocator = lowerer.allocator;
            const ty = start;
            if (self.local_nodes.get(ty)) |node| return .{ .input = layout.localGraphInput(node) };

            switch (lowerer.types.get(ty)) {
                .primitive => |primitive| return .{ .input = layout.committedGraphInput(Common.primitiveLayout(primitive)) },
                .zst => return .{ .input = layout.committedGraphInput(.zst) },
                .hole => return .{ .input = layout.committedGraphInput(try lowerer.result.layouts.insertLayout(layout.Layout.hole())) },
                .erased_capture_ptr => return .{ .input = layout.committedGraphInput(.opaque_ptr) },
                .named => |named| if (named.builtin_owner.get()) |owner| {
                    if (builtinOwnerLayout(owner)) |layout_idx| return .{ .input = layout.committedGraphInput(layout_idx) };
                },
                .record, .capture_record, .tuple, .tag_union, .callable, .list, .box, .erased_fn => {},
            }

            // Reuse an already committed child only together with the digest
            // its node settled to. A store-interned layout ref would be an opaque
            // leaf to commitGraph's analysis, hiding recursive paths and
            // changing boxing for an unrolled copy of a committed recursive
            // node; the committed leaf digests exactly like a re-expansion.
            // A type committed without a digest resolved to a store-interned
            // layout ref, which expanding again reproduces directly.
            if (lowerer.knownLayoutForType(ty)) |layout_idx| {
                if (lowerer.type_layout_digests.get(ty)) |digest| {
                    const node = try self.graph.addCommitted(allocator, layout_idx, digest);
                    try self.local_nodes.put(ty, node);
                    return .{ .input = layout.localGraphInput(node) };
                }
            }

            switch (lowerer.types.get(ty)) {
                .named => |named| if (named.backing.get()) |backing| {
                    // An unnamed field explicitly opts a nominal or opaque record
                    // into declared-order layout. Without that marker the named
                    // type reuses its structural backing layout directly.
                    // Reserve the node first so a recursive backing field resolves
                    // to it. The backing row keeps its own structural node: other
                    // nominals and plain records share that row.
                    if (named.kind != .alias and named.declared_order.len != 0 and
                        lowerer.types.get(backing.ty) == .record and
                        self.declaredOrderHasPadding(named.declared_order))
                    {
                        const node = try self.graph.reserveNode(allocator);
                        try self.local_nodes.put(ty, node);
                        return .{ .push = .{ .kind = .{ .declared_order = .{
                            .node = node,
                            .declared_order = named.declared_order,
                            .backing = backing.ty,
                        } } } };
                    }

                    return .{ .push = .{ .kind = .{ .named_backing = .{ .ty = ty, .backing = backing.ty } } } };
                },
                .primitive, .record, .capture_record, .tuple, .tag_union, .callable, .list, .box, .erased_fn, .erased_capture_ptr, .zst, .hole => {},
            }

            const node = try self.graph.reserveNode(allocator);
            try self.local_nodes.put(ty, node);
            return .{ .push = .{ .kind = .{ .node = .{ .ty = ty, .node = node } } } };
        }

        /// Advance the top frame with the result it waited for, or start it
        /// when `result` is null.
        fn resumeBuild(self: *LayoutGraphBuilder, frame: *BuildFrame, result: ?BuildResult) Common.LowerError!BuildStep {
            const allocator = self.lowerer.allocator;
            switch (frame.kind) {
                .declared_order => |declared| {
                    const finished = result orelse return .{ .push = try self.declaredOrderFieldsFrame(declared.declared_order, declared.backing) };
                    self.graph.setNode(declared.node, .{ .struct_ = self.graph.declaredOrder(finished.fields) });
                    return .{ .done = .{ .input = layout.localGraphInput(declared.node) } };
                },
                .named_backing => |named| {
                    const finished = result orelse return .{ .child = named.backing };
                    const backing_input = finished.input;
                    if (layout.graphInputCommitted(backing_input)) |layout_idx| return .{ .done = .{ .input = layout.committedGraphInput(layout_idx) } };
                    if (layout.graphInputLocal(backing_input)) |node| {
                        try self.local_nodes.put(named.ty, node);
                        return .{ .done = .{ .input = layout.localGraphInput(node) } };
                    }
                    Common.invariant("named backing layout input was neither committed nor local");
                },
                .node => |reserved| {
                    const finished = result orelse return try self.beginNodeContent(reserved.ty, reserved.node);
                    self.graph.setNode(reserved.node, self.nodeFromResult(reserved.ty, finished));
                    return .{ .done = .{ .input = layout.localGraphInput(reserved.node) } };
                },
                .payload_tuple => |tuple| {
                    const finished = result orelse return .{ .push = try self.tupleFieldsFrame(tuple.tys) };
                    self.graph.setNode(tuple.node, .{ .struct_ = finished.fields });
                    return .{ .done = .{ .input = layout.localGraphInput(tuple.node) } };
                },
                .fields => |fields| {
                    if (result) |finished| {
                        fields.items[frame.index].child = finished.input;
                        frame.index += 1;
                    }
                    if (frame.index < fields.items.len) return .{ .child = fields.tys[frame.index] };
                    return .{ .done = .{ .fields = try self.graph.appendFields(allocator, fields.items) } };
                },
                .refs => |refs| {
                    if (result) |finished| {
                        refs.refs[frame.index] = finished.input;
                        frame.index += 1;
                    }
                    while (frame.index < refs.refs.len) : (frame.index += 1) {
                        switch (refs.payloads[frame.index]) {
                            .zst => refs.refs[frame.index] = layout.committedGraphInput(.zst),
                            .single => |payload_ty| return .{ .child = payload_ty },
                            .tuple => |tys| {
                                const node = try self.graph.reserveNode(allocator);
                                return .{ .push = .{ .kind = .{ .payload_tuple = .{ .node = node, .tys = tys } } } };
                            },
                        }
                    }
                    return .{ .done = .{ .refs = try self.graph.appendRefs(allocator, refs.refs) } };
                },
            }
        }

        /// Start filling a reserved node from `ty`'s content.
        fn beginNodeContent(self: *LayoutGraphBuilder, ty: Type.TypeId, node: layout.GraphNodeId) Common.LowerError!BuildStep {
            const types = &self.lowerer.types;
            switch (types.get(ty)) {
                .primitive, .zst, .hole, .erased_capture_ptr => unreachable, // beginInput answers primitive, zst, hole, and erased_capture_ptr types without reserving a node
                .named => |named| return .{ .child = (named.backing.get() orelse Common.invariant("named type without runtime backing reached layout selection")).ty },
                .record => |fields| {
                    const field_span = types.fieldSpan(fields);
                    const frame = try self.fieldsFrame(field_span.len);
                    for (frame.kind.fields.tys, 0..) |*field_ty, index| field_ty.* = GuardedList.at(field_span, index).ty;
                    return .{ .push = frame };
                },
                .capture_record => |fields| {
                    const field_span = types.captureFieldSpan(fields);
                    const frame = try self.fieldsFrame(field_span.len);
                    for (frame.kind.fields.tys, 0..) |*field_ty, index| field_ty.* = GuardedList.at(field_span, index).storage_ty;
                    for (frame.kind.fields.items, frame.kind.fields.tys) |*item, field_ty| {
                        item.captures_function = try self.lowerer.storesCaptures(field_ty);
                    }
                    return .{ .push = frame };
                },
                .tuple => |items| {
                    const item_span = types.span(items);
                    const frame = try self.fieldsFrame(item_span.len);
                    for (frame.kind.fields.tys, 0..) |*item_ty, index| item_ty.* = GuardedList.at(item_span, index);
                    return .{ .push = frame };
                },
                .tag_union => |tags| {
                    const tag_span = types.tagSpan(tags);
                    const frame = try self.refsFrame(tag_span.len);
                    for (frame.kind.refs.payloads, 0..) |*payload, index| {
                        const payloads = types.span(GuardedList.at(tag_span, index).payloads);
                        payload.* = switch (payloads.len) {
                            0 => .zst,
                            1 => .{ .single = GuardedList.at(payloads, 0) },
                            else => .{ .tuple = try GuardedList.dupe(self.lowerer.allocator, Type.TypeId, payloads) },
                        };
                    }
                    return .{ .push = frame };
                },
                .callable => |variants| {
                    const variant_span = types.fnVariantSpan(variants);
                    const frame = try self.refsFrame(variant_span.len);
                    for (frame.kind.refs.payloads, 0..) |*payload, index| {
                        payload.* = if (GuardedList.at(variant_span, index).capture_ty.get()) |capture_ty| .{ .single = capture_ty } else .zst;
                    }
                    return .{ .push = frame };
                },
                .list => |elem| return .{ .child = elem },
                .box => |elem| {
                    if (!try self.lowerer.isErasedCallableValueType(elem)) return .{ .child = elem };
                    self.graph.setNode(node, .erased_callable);
                    return .{ .done = .{ .input = layout.localGraphInput(node) } };
                },
                .erased_fn => {
                    self.graph.setNode(node, .erased_callable);
                    return .{ .done = .{ .input = layout.localGraphInput(node) } };
                },
            }
        }

        fn nodeFromResult(self: *LayoutGraphBuilder, ty: Type.TypeId, result: BuildResult) layout.GraphNode {
            return switch (self.lowerer.types.get(ty)) {
                .named => .{ .nominal = result.input },
                .record, .capture_record, .tuple => .{ .struct_ = result.fields },
                .tag_union, .callable => .{ .tag_union = result.refs },
                .list => .{ .list = result.input },
                .box => .{ .box = result.input },
                .primitive, .zst, .hole, .erased_capture_ptr, .erased_fn => unreachable, // beginInput reserves no node for primitive, zst, hole, or erased_capture_ptr, and beginNodeContent finishes erased_fn nodes itself
            };
        }

        /// A fields frame of `len` fields indexed by position, whose types
        /// the caller fills.
        fn fieldsFrame(self: *LayoutGraphBuilder, len: usize) Common.LowerError!BuildFrame {
            const allocator = self.lowerer.allocator;
            const items = try allocator.alloc(layout.GraphField, len);
            errdefer allocator.free(items);
            for (items, 0..) |*item, index| item.* = .{ .index = @intCast(index), .child = undefined };
            return .{ .kind = .{ .fields = .{ .items = items, .tys = try allocator.alloc(Type.TypeId, len) } } };
        }

        fn tupleFieldsFrame(self: *LayoutGraphBuilder, tys: []const Type.TypeId) Common.LowerError!BuildFrame {
            const frame = try self.fieldsFrame(tys.len);
            @memcpy(frame.kind.fields.tys, tys);
            return frame;
        }

        /// A refs frame of `len` refs whose payloads the caller fills.
        fn refsFrame(self: *LayoutGraphBuilder, len: usize) Common.LowerError!BuildFrame {
            const allocator = self.lowerer.allocator;
            const refs = try allocator.alloc(layout.GraphInput, len);
            errdefer allocator.free(refs);
            const payloads = try allocator.alloc(RefPayload, len);
            @memset(payloads, .zst);
            return .{ .kind = .{ .refs = .{ .refs = refs, .payloads = payloads } } };
        }

        fn declaredOrderHasPadding(self: *LayoutGraphBuilder, declared_order: Type.Span) bool {
            const entries = self.lowerer.types.declaredFieldSpan(declared_order);
            for (0..entries.len) |i| {
                if (GuardedList.at(entries, i) == .padding) return true;
            }
            return false;
        }

        /// A fields frame for an opted-in nominal record in declared order
        /// from its explicit declared-order channel. Each named entry maps to the
        /// matching backing field, keeping `.index` = the field's lexicographic
        /// position so name-resolution (which indexes the lexicographic backing
        /// row) and the layout offset map stay consistent. The backing fields no
        /// entry names, which a row extension supplies, follow the entries in
        /// label order. Inconsistent checked metadata is a compiler invariant
        /// failure.
        fn declaredOrderFieldsFrame(
            self: *LayoutGraphBuilder,
            declared_order: Type.Span,
            backing_ty: Type.TypeId,
        ) Common.LowerError!BuildFrame {
            const types = &self.lowerer.types;
            const backing_content = types.get(backing_ty);
            if (backing_content != .record) return Common.invariant("declared-order nominal layout had a non-record backing");
            const backing_fields = types.fieldSpan(backing_content.record);
            const entries = types.declaredFieldSpan(declared_order);

            var named_count: usize = 0;
            for (0..entries.len) |entry_index| {
                const entry = GuardedList.at(entries, entry_index);
                if (entry == .named) named_count += 1;
            }
            if (named_count > backing_fields.len) {
                return Common.invariant("declared-order nominal layout named more fields than its backing has");
            }
            const named = try self.lowerer.allocator.alloc(bool, backing_fields.len);
            defer self.lowerer.allocator.free(named);
            @memset(named, false);

            var frame = try self.fieldsFrame(entries.len + backing_fields.len - named_count);
            errdefer frame.deinit(self.lowerer.allocator);
            const fields = frame.kind.fields;
            // Padding spacers carry an index past every named field so they never
            // collide with a named field's original (lexicographic) index, which
            // is what `getStructFieldOffsetByOriginalIndex` looks up.
            var padding_ordinal: u32 = 0;
            for (0..entries.len) |i| {
                switch (GuardedList.at(entries, i)) {
                    .named => |name| {
                        const idx = for (0..backing_fields.len) |idx| {
                            const field = GuardedList.at(backing_fields, idx);
                            if (field.name == name) {
                                fields.tys[i] = field.ty;
                                break idx;
                            }
                        } else return Common.invariant("declared-order nominal field was absent from its backing record");
                        if (named[idx]) return Common.invariant("declared-order nominal named one field twice");
                        named[idx] = true;
                        fields.items[i] = .{ .index = @intCast(idx), .child = undefined };
                    },
                    .padding => |ty| {
                        const pad_index: u32 = @intCast(backing_fields.len + padding_ordinal);
                        padding_ordinal += 1;
                        fields.tys[i] = ty;
                        fields.items[i] = .{ .index = pad_index, .child = undefined, .is_padding = true };
                    },
                }
            }
            var next = entries.len;
            for (named, 0..) |is_named, idx| {
                if (is_named) continue;
                fields.tys[next] = GuardedList.at(backing_fields, idx).ty;
                fields.items[next] = .{ .index = @intCast(idx), .child = undefined };
                next += 1;
            }
            return frame;
        }
    };

    fn builtinOwnerLayout(owner: check.StaticDispatchRegistry.BuiltinOwner) ?layout.Idx {
        return switch (owner) {
            .bool => .bool,
            .str => .str,
            .u8 => .u8,
            .i8 => .i8,
            .u16 => .u16,
            .i16 => .i16,
            .u32 => .u32,
            .i32 => .i32,
            .u64 => .u64,
            .i64 => .i64,
            .u128 => .u128,
            .i128 => .i128,
            .f32 => .f32,
            .f64 => .f64,
            .dec => .dec,
            .u8x16 => .u8x16,
            .i8x16 => .i8x16,
            .u16x8 => .u16x8,
            .i16x8 => .i16x8,
            .u32x4 => .u32x4,
            .i32x4 => .i32x4,
            .u64x2 => .u64x2,
            .i64x2 => .i64x2,
            .list,
            .box,
            .dict,
            .set,
            .parse_tag_union_spec,
            .fields,
            .field,
            .crypto_sha256_digest,
            .crypto_sha256_hasher,
            .crypto_blake3_digest,
            .crypto_blake3_hasher,
            .iter,
            .stream,
            => null,
        };
    }

    /// The variant of `name` in `ty`'s row whose payload types are
    /// `payload_tys`. A joined row may hold one label at two payload types
    /// (design.md "Row Joins"); a constructor or pattern belongs to one static
    /// type, which lists the label once, and its own payload types pick the
    /// variant. A label the row holds once is that variant.
    fn tagIndexForPayloads(self: *Lowerer, ty: Type.TypeId, name: Type.names.TagNameId, payload_tys: []const Type.TypeId) layout.VariantIndex {
        const tags = self.tagUnionTags(ty);
        var only: ?layout.VariantIndex = null;
        var candidates: u32 = 0;
        for (0..tags.len) |index| {
            const tag = GuardedList.at(tags, index);
            if (tag.name != name) continue;
            candidates += 1;
            only = @intCast(index);
            const payloads = self.types.span(tag.payloads);
            if (payloads.len != payload_tys.len) continue;
            const same = for (0..payloads.len) |payload_index| {
                if (GuardedList.at(payloads, payload_index) != payload_tys[payload_index]) break false;
            } else true;
            if (same) return @intCast(index);
        }
        if (candidates == 1) return only.?;
        Common.invariant("tag operation referenced tag absent from Lambda Mono type");
    }

    /// `tagIndexForPayloads` for a tag expression, whose payload expressions'
    /// types are the variant's.
    fn tagIndexForExpr(self: *Lowerer, ty: Type.TypeId, name: Type.names.TagNameId, payloads: anytype) Common.LowerError!layout.VariantIndex {
        const payload_tys = try self.allocator.alloc(Type.TypeId, payloads.len);
        defer self.allocator.free(payload_tys);
        for (payload_tys, 0..) |*payload_ty, index| payload_ty.* = try self.lowerExprTy(GuardedList.at(payloads, index));
        return self.tagIndexForPayloads(ty, name, payload_tys);
    }

    /// `tagIndexForPayloads` for a tag pattern, whose payload patterns' types
    /// are the variant's.
    fn tagIndexForPat(self: *Lowerer, ty: Type.TypeId, name: Type.names.TagNameId, payloads: anytype) Common.LowerError!layout.VariantIndex {
        const payload_tys = try self.allocator.alloc(Type.TypeId, payloads.len);
        defer self.allocator.free(payload_tys);
        for (payload_tys, 0..) |*payload_ty, index| payload_ty.* = try self.lowerPatTy(GuardedList.at(payloads, index));
        return self.tagIndexForPayloads(ty, name, payload_tys);
    }

    fn tagIndexByText(self: *Lowerer, ty: Type.TypeId, text: []const u8) layout.VariantIndex {
        const tags = self.tagUnionTags(ty);
        for (0..tags.len) |index| {
            const tag = GuardedList.at(tags, index);
            if (std.mem.eql(u8, self.solved.lifted.names.tagLabelText(tag.name), text)) return @intCast(index);
        }
        Common.invariant("tag operation referenced tag text absent from Lambda Mono type");
    }

    fn tagUnionTags(self: *Lowerer, ty: Type.TypeId) Type.StoreSpanBorrow(Type.Tag, "tags") {
        var current = ty;
        while (true) {
            const content = self.types.get(current);
            if (content == .tag_union) return self.types.tagSpan(content.tag_union);
            if (content != .named) Common.invariant("tag operation expected tag-union type");
            const backing = content.named.backing.get() orelse Common.invariant("named tag has no backing");
            current = backing.ty;
        }
    }

    fn tupleItemTypes(self: *Lowerer, ty: Type.TypeId) Type.StoreSpanBorrow(Type.TypeId, "spans") {
        var current = ty;
        while (true) {
            const content = self.types.get(current);
            if (content == .tuple) return self.types.span(content.tuple);
            if (content != .named) Common.invariant("tuple operation expected tuple type");
            const backing = content.named.backing.get() orelse Common.invariant("named tuple has no backing");
            current = backing.ty;
        }
    }

    fn listElemType(self: *Lowerer, ty: Type.TypeId) Type.TypeId {
        var current = ty;
        while (true) {
            const content = self.types.get(current);
            if (content == .list) return content.list;
            if (content != .named) Common.invariant("list operation expected list type");
            const backing = content.named.backing.get() orelse Common.invariant("named list has no backing");
            current = backing.ty;
        }
    }

    fn tagPayloadTypesByIndex(self: *Lowerer, ty: Type.TypeId, variant_index: u32) Type.StoreSpanBorrow(Type.TypeId, "spans") {
        const tags = self.tagUnionTags(ty);
        if (variant_index >= tags.len) Common.invariant("tag operation referenced variant outside Lambda Mono type");
        return self.types.span(GuardedList.at(tags, variant_index).payloads);
    }

    fn singleTagPayloadTypeByIndex(self: *Lowerer, ty: Type.TypeId, variant_index: u32) Type.TypeId {
        const tags = self.tagUnionTags(ty);
        const payloads = self.types.span(GuardedList.at(tags, variant_index).payloads);
        if (payloads.len != 1) Common.invariant("operation expected tag with exactly one payload");
        return GuardedList.at(payloads, 0);
    }

    fn runtimeBackingType(self: *Lowerer, ty: Type.TypeId) Type.TypeId {
        const content = self.types.get(ty);
        return if (content == .named and content.named.backing.get() != null) content.named.backing.get().?.ty else ty;
    }

    fn recordFields(self: *Lowerer, ty: Type.TypeId) Type.StoreSpanBorrow(Type.Field, "fields") {
        var current = ty;
        while (true) {
            const content = self.types.get(current);
            if (content == .record) return self.types.fieldSpan(content.record);
            if (content != .named) Common.invariant("record operation expected record type");
            const backing = content.named.backing.get() orelse Common.invariant("named record has no backing");
            current = backing.ty;
        }
    }

    fn recordFieldType(self: *Lowerer, ty: Type.TypeId, name: Type.names.RecordFieldNameId) Type.TypeId {
        const fields = self.recordFields(ty);
        for (0..fields.len) |index| {
            const field = GuardedList.at(fields, index);
            if (field.name == name) return field.ty;
        }
        Common.invariant("record operation referenced field absent from Lambda Mono type");
    }

    fn recordFieldIndex(self: *Lowerer, ty: Type.TypeId, name: Type.names.RecordFieldNameId) u32 {
        const fields = self.recordFields(ty);
        for (0..fields.len) |index| {
            const field = GuardedList.at(fields, index);
            if (field.name == name) return @intCast(index);
        }
        Common.invariant("record operation referenced field absent from Lambda Mono type");
    }

    fn captureFieldIndex(self: *Lowerer, ty: Type.TypeId, symbol: Common.Symbol) u32 {
        const content = self.types.get(ty);
        if (content != .capture_record) Common.invariant("capture access expected capture record type");
        const fields = self.types.captureFieldSpan(content.capture_record);
        for (0..fields.len) |index| {
            const field = GuardedList.at(fields, index);
            if (field.symbol == symbol) return @intCast(index);
        }
        Common.invariant("capture access referenced symbol absent from capture record");
    }

    fn tagUnionPayloadLayout(self: *Lowerer, tag_union_layout_idx: layout.Idx, variant_index: u32) layout.Idx {
        var tag_union_layout = self.result.layouts.getLayout(tag_union_layout_idx);
        while (tag_union_layout.tag == .box) tag_union_layout = self.result.layouts.getLayout(tag_union_layout.getIdx());
        return switch (tag_union_layout.tag) {
            .tag_union => blk: {
                const data = self.result.layouts.getTagUnionData(tag_union_layout.getTagUnion().idx);
                const variants = self.result.layouts.getTagUnionVariants(data);
                if (variant_index >= variants.len) Common.invariant("tag payload variant exceeded committed tag-union layout");
                break :blk variants.get(@intCast(variant_index)).payload_layout;
            },
            .box => unreachable, // the loop above unwraps every box layout
            .box_of_zst, .zst, .scalar => .zst,
            .list, .list_of_zst, .struct_, .closure, .erased_callable, .ptr, .hole, .dynamic => Common.invariant("tag payload operation expected tag-union layout"),
        };
    }

    fn localFieldLayout(self: *Lowerer, source: LIR.LocalId, field_index: u32) layout.Idx {
        const source_layout_idx = self.result.store.getLocal(source).layout_idx;
        const source_layout = self.result.layouts.getLayout(source_layout_idx);
        const struct_layout_idx = if (source_layout.tag == .box) source_layout.getIdx() else source_layout_idx;
        const struct_layout = self.result.layouts.getLayout(struct_layout_idx);
        if (struct_layout.tag != .struct_) {
            Common.invariant("field read expected a struct layout");
        }
        return self.result.layouts.getStructFieldLayoutByOriginalIndex(struct_layout.getStruct().idx, field_index);
    }

    fn localListElemLayout(self: *Lowerer, source: LIR.LocalId) layout.Idx {
        const list_layout_idx = self.result.store.getLocal(source).layout_idx;
        const list_layout = self.result.layouts.getLayout(list_layout_idx);
        return switch (list_layout.tag) {
            .list => list_layout.getIdx(),
            .list_of_zst => .zst,
            .scalar, .box, .box_of_zst, .struct_, .closure, .erased_callable, .zst, .hole, .tag_union, .ptr, .dynamic => Common.invariant("list expression target was not a list layout"),
        };
    }

    fn localTagPayloadLayout(self: *Lowerer, source: LIR.LocalId, variant_index: u32, payload_idx: ?u32) layout.Idx {
        const payload_layout_idx = self.tagUnionPayloadLayout(self.result.store.getLocal(source).layout_idx, variant_index);
        const index = payload_idx orelse return payload_layout_idx;
        const payload_layout = self.result.layouts.getLayout(payload_layout_idx);
        if (payload_layout.tag == .struct_) {
            return self.result.layouts.getStructFieldLayoutByOriginalIndex(payload_layout.getStruct().idx, index);
        }
        if (index != 0) Common.invariant("tag payload field read indexed a non-struct payload");
        return payload_layout_idx;
    }

    /// Read payload `payload_idx` of `source`'s variant, or its only one, into
    /// `dest`.
    fn readTagPayload(self: *Lowerer, where: LowerSite, dest: LIR.LocalId, ty: Type.TypeId, source: LIR.LocalId, variant_index: layout.VariantIndex, payload_idx: ?u32, next: LIR.CFStmtId) Common.LowerError!LIR.CFStmtId {
        const payload_layout = self.localTagPayloadLayout(source, variant_index, payload_idx);
        if (payload_idx) |index| if (try self.payloadView(source, variant_index, index, next)) |view| {
            const read = try self.assignTypedRefRead(where, dest, ty, ty, payload_layout, LIR.RefOp.field(view.local, index), view.next);
            return try self.addAssignRef(where.source(), view.local, view.op, read);
        };
        return try self.assignTypedRefRead(where, dest, ty, ty, payload_layout, tagPayloadRefOp(source, variant_index, payload_idx), next);
    }

    /// A read of all that a variant of a tag holds.
    const PayloadView = struct {
        local: LIR.LocalId,
        op: LIR.RefOp,
        /// What follows the reads out of `local` that go in front of it.
        next: LIR.CFStmtId,
    };

    /// A view of all that a variant of `source` holds, to read payload
    /// `index` out of. ARC takes a tag union apart through one view of
    /// everything counted in it (design.md "Field Takes From Dying
    /// Aggregates"), so one payload can then leave the union while the rest of
    /// it stays. Where `next` starts with the view another payload is read out
    /// of, both are read out of that one. Null where the payload is read
    /// directly: it holds nothing counted, or it is all the variant holds.
    fn payloadView(self: *Lowerer, source: LIR.LocalId, variant_index: layout.VariantIndex, index: u32, next: LIR.CFStmtId) Common.LowerError!?PayloadView {
        const layouts = &self.result.layouts;
        const held = self.tagUnionPayloadLayout(self.result.store.getLocal(source).layout_idx, variant_index);
        const held_layout = layouts.getLayout(held);
        if (held_layout.tag != .struct_) return null;
        const op = LIR.RefOp.tagPayloadStruct(source, variant_index, variant_index);
        const following = self.result.store.getCFStmtImmediate(next);
        if (following.* == .assign_ref and following.assign_ref.op == op and following.assign_ref.extra == .none) {
            const view = following.assign_ref.target;
            if (self.result.store.getLocal(view).layout_idx == held) return .{ .local = view, .op = op, .next = following.assign_ref.next };
        }
        const payload = layouts.getStructFieldLayoutByOriginalIndex(held_layout.getStruct().idx, index);
        if (!layouts.layoutContainsRefcounted(layouts.getLayout(payload))) return null;
        return .{ .local = try self.addLocalForLayout(held), .op = op, .next = next };
    }

    fn currentLoop(self: *Lowerer) LoopContext {
        if (self.loop_stack.items.len == 0) Common.invariant("loop control expression reached LIR outside a loop");
        return self.loop_stack.items[self.loop_stack.items.len - 1];
    }

    fn activeJoinPoint(self: *Lowerer, id: Lifted.JoinPointId) JoinContext {
        var index = self.join_stack.items.len;
        while (index > 0) {
            index -= 1;
            const join_point = self.join_stack.items[index];
            if (join_point.source_id == id) return join_point;
        }
        Common.invariant("jump expression reached LIR lowering outside its join-point scope");
    }

    fn freshJoinPointId(self: *Lowerer) LIR.JoinPointId {
        const id: LIR.JoinPointId = @fromBackingInt(@intCast(self.next_join_point));
        self.next_join_point += 1;
        return id;
    }

    fn pat(self: *const Lowerer, id: Lifted.PatId) Lifted.Pat {
        return self.solved.lifted.getPat(id);
    }
};

const NameStore = check.CheckedNames.NameStore;

fn constPrimitive(primitive: MonoType.Primitive) const_store.Primitive {
    return std.meta.stringToEnum(const_store.Primitive, @tagName(primitive)) orelse
        Common.invariant("monotype primitive had no ConstStore primitive equivalent");
}

fn constNamedKind(kind: MonoType.NamedKind) const_store.TypeNamedKind {
    return switch (kind) {
        .nominal => .nominal,
        .@"opaque" => .@"opaque",
        .alias => .alias,
    };
}

fn constBackingUse(use: MonoType.BackingUse) const_store.TypeBackingUse {
    return switch (use) {
        .inspectable => .inspectable,
        .runtime_layout_only => .runtime_layout_only,
    };
}

fn constBackingAuthority(authority: MonoType.BackingAuthority) const_store.TypeBackingAuthority {
    return switch (authority) {
        .checked_public => .checked_public,
        .generated_private => .generated_private,
    };
}

fn lirSymbol(symbol: Common.Symbol) LIR.Symbol {
    return LIR.Symbol.fromRaw(@intCast(@backingInt(symbol)));
}

fn lirInlineScopeId(scope: Lifted.InlineScopeId) LIR.InlineScopeId {
    const row = scope.get() orelse return LIR.InlineScopeId.none;
    return .fromRow(@backingInt(row));
}

fn constFnTemplateForFn(self: *Lowerer, fn_id: Type.FnId) std.mem.Allocator.Error!LirProgram.FnTemplate {
    const template = self.fnTemplateForFn(fn_id);
    const spec = self.fn_entries.items[@backingInt(fn_id)].spec;
    requireConstFnEvidenceTopology(template);
    const lifted = self.solved.lifted.view();
    const evidence = try check.ConstStore.dupeVector(self.allocator, lifted.constFnEvidence(template.const_evidence));
    errdefer check.ConstStore.freeVector(self.allocator, evidence);
    const evidence_frames = try self.allocator.dupe(check.ConstStore.ConstFnEvidenceFrame, lifted.const_fn_evidence_frames[template.const_evidence_frames.start..][0..template.const_evidence_frames.len]);
    return .{
        .frozen_fn = .of(if (template.frozen_fn.get()) |id| @backingInt(id) else null),
        .frozen_context = .{
            .abi = switch (spec.abi) {
                .finite => .finite,
                .erased => .erased,
            },
            .source = @backingInt(self.solved.instances.specFn(spec.source, spec.env)),
            .fn_type = @backingInt(spec.solved_fn_ty.ty),
            .fn_type_env = @backingInt(spec.solved_fn_ty.env),
            .captures = switch (spec.captures.source) {
                .own => .{ .own = spec.captures.len },
                .solved => .{ .solved = .{ .start = spec.captures.start, .len = spec.captures.len, .env = @backingInt(spec.captures.env) } },
            },
        },
        .fn_def = constFnDefFromMono(template.fn_def),
        .source_fn_ty = template.source_fn_ty,
        .source_fn_key = template.source_fn_key,
        .owner_fn_ty = .of(if (template.owner_fn_ty.get()) |owner_fn_ty| try self.constTypeOfMono(owner_fn_ty) else null),
        .evidence = evidence,
        .evidence_frames = evidence_frames,
        .evidence_frame_head = template.const_evidence_frame_head,
    };
}

fn requireConstFnEvidenceTopology(template: Mono.FnTemplate) void {
    if (template.const_evidence_frames.len != 0 and template.const_evidence_frame_head != .none) return;
    switch (template.fn_def) {
        .parser_runtime, .encoder_for_runtime => {},
        .nested => Common.invariant("nested callable reached solved LIR without explicit evidence topology"),
        .local_template, .imported_template => Common.invariant("template callable reached solved LIR without explicit evidence topology"),
        .local_hosted, .imported_hosted => Common.invariant("hosted callable reached solved LIR without explicit evidence topology"),
        .checked_generated => Common.invariant("checked-generated callable reached solved LIR without explicit evidence topology"),
    }
}

fn constFnDefFromMono(fn_def: Mono.FnDef) check.ConstStore.FnDef {
    return switch (fn_def) {
        .local_template => |template| .{ .local_template = template },
        .imported_template => |template| .{ .imported_template = template },
        .nested => |nested| .{ .nested = .{
            .owner = nested.owner,
            .site = nested.site,
            .default_root = nested.default_root,
            .context_fn_key = nested.context_fn_key,
            .local_proc_context_digest = nested.local_proc_context_digest,
        } },
        .local_hosted => |hosted| .{ .local_hosted = hosted.template },
        .imported_hosted => |hosted| .{ .imported_hosted = hosted.template },
        .checked_generated => |template| .{ .checked_generated = template },
        .parser_runtime => |runtime| .{ .parser_runtime = .{
            .owner = runtime.owner,
            .expr = runtime.expr,
        } },
        .encoder_for_runtime => |runtime| .{ .encoder_for_runtime = .{
            .owner = runtime.owner,
            .expr = runtime.expr,
        } },
    };
}

fn emptySolvedProgramForTest(allocator: std.mem.Allocator) Solved.Program {
    return Solved.Program.init(allocator, emptyLiftedProgramForTest(allocator));
}

fn emptyLiftedProgramForTest(allocator: std.mem.Allocator) Lifted.Program {
    return Lifted.Program.init(
        allocator,
        NameStore.init(allocator),
        MonoType.Store.init(allocator),
        .empty, // const_fn_evidence
        .empty, // const_fn_evidence_targets
        .empty, // const_fn_evidence_structurals
        .empty, // const_fn_evidence_frames
        .empty, // exprs
        .empty, // pats
        .empty, // stmts
        .empty, // locals
        .empty, // expr_ids
        .empty, // pat_ids
        .empty, // typed_locals
        .empty, // stmt_ids
        .empty, // field_exprs
        .empty, // field_access_segments
        .empty, // fn_def_captures
        .empty, // capture_operands
        .empty, // record_destructs
        .empty, // str_pattern_steps
        .empty, // branches
        .empty, // if_branches
        .empty, // string_literals
        Mono.ProcDebugNameMap.init(allocator),
        .empty, // source_files
        .empty, // expr_locs
        .empty, // expr_regions
        .empty, // stmt_locs
        .empty, // stmt_regions
        .empty, // inline_scopes
        .empty, // expr_inline_scopes
        .empty, // stmt_inline_scopes
        .empty, // local_names
        .empty, // static_data_values
        .empty, // comptime_sites
        0, // next_symbol
    );
}

test "shared procedure scheduling preserves exact specialization demand" {
    const allocator = std.testing.allocator;
    var solved = emptySolvedProgramForTest(allocator);
    defer solved.deinit();

    for ([_]bool{ false, true }) |owner_first| {
        var lowerer = try Lowerer.init(allocator, .u64, &solved, .{});
        defer lowerer.deinit();
        const direct_ty = try lowerer.types.add(.{ .primitive = .u8 });
        const owner: Type.FnId = @fromBackingInt(@intCast(@as(u32, @intCast(lowerer.fn_entries.items.len))));
        const alias: Type.FnId = @fromBackingInt(@intCast(@backingInt(owner) + 1));
        const proc: LIR.LirProcSpecId = @fromBackingInt(@intCast(@as(u32, @intCast(lowerer.result.store.procSpecCount()))));
        const source: Lifted.FnId = @fromBackingInt(@intCast(@as(u32, @intCast(solved.lifted.fnCount()))));

        // Distinct solved signatures have already been assigned the same
        // procedure identity. Only the alias is initially requested when
        // owner_first is false, just as in the nested-hover-grid regression.
        for (0..2) |index| {
            try lowerer.fn_entries.append(allocator, .{
                .spec = .{
                    .source = source,
                    .env = .global,
                    .solved_fn_ty = .global(@fromBackingInt(@intCast(@as(u32, @intCast(index))))),
                    .abi = .finite,
                    .captures = CaptureSpanId.fromOwn(0, 0, .global),
                    .capture_ty = .none,
                    .return_reuse = .none,
                },
                .symbol = lowerer.symbols.fresh(),
                .args = .empty(),
                .ret = direct_ty,
                .capture_arg_ty = .none,
                .proc = .some(proc),
                .proc_owner = .some(owner),
            });
            try lowerer.fn_reachable.append(allocator, false);
        }
        const order = if (owner_first) [_]Type.FnId{ owner, alias } else [_]Type.FnId{ alias, owner };
        for (order) |requested| {
            try std.testing.expectEqual(proc, try lowerer.markReachableFn(requested));
            try std.testing.expectEqual(proc, try lowerer.markReachableFn(requested));
            try std.testing.expectEqualSlices(Type.FnId, &.{owner}, lowerer.fn_reach_queue.items);
        }
        try std.testing.expect(lowerer.fn_reachable.items[@backingInt(owner)]);
        try std.testing.expect(lowerer.fn_reachable.items[@backingInt(alias)]);
    }
}

test "compact comptime root descriptors survive solved teardown and direct LIR lowering" {
    const allocator = std.testing.allocator;
    var lifted = emptyLiftedProgramForTest(allocator);
    var lifted_owned = true;
    defer if (lifted_owned) lifted.deinit();
    const roots = [_]Common.ComptimeValueRoot{
        .{ .module = .{}, .root = .{ .checked = @fromBackingInt(@intCast(91)) }, .const_locator = null },
        .{
            .module = .{ .bytes = @splat(1) },
            .root = .{ .checked = @fromBackingInt(@intCast(91)) },
            .const_locator = .{
                .artifact = .{ .bytes = @splat(1) },
                .owner = .{ .hoisted_root = .{ .module_idx = 7, .root = @fromBackingInt(@intCast(31)) } },
                .template = @fromBackingInt(@intCast(47)),
                .source_scheme = @fromBackingInt(3),
            },
        },
    };
    for (roots) |root| _ = try lifted.addComptimeValueRoot(root);
    const bool_ty = try lifted.types.add(.{ .primitive = .bool });
    const produced = try lifted.addExpr(.{ .ty = bool_ty, .data = .{ .int_lit = .{ .bytes = @bitCast(@as(i128, 1)), .kind = .i128 } } });
    const witness = try lifted.addExpr(.{ .ty = bool_ty, .data = .@"unreachable" });
    const read = try lifted.addExpr(.{ .ty = bool_ty, .data = .{ .comptime_value = .{ .root = @fromBackingInt(@intCast(1)), .initializer = witness } } });
    for ([_]Lifted.ExprId{ produced, read }, 0..) |body, index| {
        const fn_id = try lifted.addFn(.{
            .symbol = @fromBackingInt(@intCast(@as(u32, @intCast(index)))),
            .args = .empty(),
            .captures = .empty(),
            .body = .{ .roc = body },
            .ret = bool_ty,
        });
        try lifted.addRoot(.{
            .fn_id = fn_id,
            .request = .{
                .order = @intCast(index),
                .module_idx = 0,
                .kind = .dev_expr,
                .source = undefined, // Neither solving nor lowering reads a root's checked source.
                .checked_type = undefined, // Neither solving nor lowering reads a root's checked type.
                .abi = .roc,
                .exposure = .private,
            },
            .owner = .first,
        });
    }
    lifted.next_symbol = 2;
    const field = try lifted.names.internRecordFieldLabel("field");
    _ = try lifted.addFieldAccessSegmentSpan(&.{.{ .field = field }});
    {
        const name = try allocator.dupe(u8, "Fixture.roc");
        errdefer allocator.free(name);
        const qualified_name = try allocator.dupe(u8, "Fixture");
        errdefer allocator.free(qualified_name);
        try lifted.source_files.append(allocator, .{ .name = name, .qualified_name = qualified_name, .module_identity = @splat(0) });
    }
    // Derive real function and expression types so the lowered reads carry
    // solved types rather than synthesized ones.
    lifted_owned = false;
    var solved = try @import("lambda_solved/solve.zig").run(allocator, lifted);
    defer solved.deinit();
    {
        var lowerer = try Lowerer.init(allocator, .u64, &solved, .{});
        defer lowerer.deinit();
        const ty = try lowerer.types.add(.{ .primitive = .u8 });
        const target = try lowerer.result.store.addLocal(.{ .layout_idx = .u8 });
        const test_site = LowerSite{
            .loc = base.SourceLoc.none,
            .region = base.Region.zero(),
            .inline_scope = .none,
            .outer = .none,
            .mode = .source,
        };
        const next = try lowerer.result.store.addCFStmt(.{ .runtime_error = {} }, test_site.scaffold());
        // Root-slot initialization is a procedure-owned operation. Runtime
        // consumers may instead use an accessor to a completed construction.
        lowerer.current_proc = try lowerer.result.store.addProcSpec(.{
            .name = lirSymbol(lowerer.symbols.fresh()),
            .identity = LIR.ProcIdentity.forTest(0),
            .args = LIR.LocalSpan.empty(),
            .frame_locals = try lowerer.result.store.addLocalSpan(&.{target}),
            .body = .some(next),
            .ret_layout = .u8,
            .is_static_initializer = true,
        }, .none);
        for (roots, 0..) |root, index| {
            const id: Common.ComptimeValueRootId = @fromBackingInt(@intCast(@as(u32, @intCast(index))));
            // Representation witnesses are not consulted by root-slot lowering.
            _ = try lowerer.lowerRootSlotReadInto(test_site, target, .{ .root = id, .initializer = undefined }, ty, bool_ty, next);
            const slot = lowerer.result.static_data_values.items[index * 2 + 1].compile_time_root.?;
            try std.testing.expectEqualDeep(root.module, slot.module);
            try std.testing.expectEqual(root.root, slot.root);
            try std.testing.expectEqualDeep(root.const_locator, slot.const_locator);
        }
        // A second table entry for the same descriptor must reuse the semantic slot.
        const duplicate = try solved.lifted.addComptimeValueRoot(roots[1]);
        _ = try lowerer.lowerRootSlotReadInto(test_site, target, .{ .root = duplicate, .initializer = undefined }, ty, bool_ty, next);
        try std.testing.expectEqual(@as(usize, 4), lowerer.result.static_data_values.items.len);
        const boxed_layout = try lowerer.result.layouts.insertBox(.u8);
        const boxed_target = try lowerer.result.store.addLocal(.{ .layout_idx = boxed_layout });
        const boxed_read = try lowerer.lowerRootSlotReadInto(test_site, boxed_target, .{ .root = duplicate, .initializer = undefined }, ty, bool_ty, next);
        const literal = lowerer.result.store.getCFStmt(boxed_read).assign_literal;
        try std.testing.expectEqual(next, literal.next);
        const boxed_slot = literal.value.static_data.id;
        try std.testing.expectEqual(boxed_layout, lowerer.result.static_data_values.items[@backingInt(boxed_slot)].layout_idx);
        try std.testing.expectEqual(roots[1].root, lowerer.result.static_data_values.items[@backingInt(boxed_slot)].compile_time_root.?.root);
        _ = try lowerer.lowerRootSlotReadInto(test_site, boxed_target, .{ .root = duplicate, .initializer = undefined }, ty, bool_ty, next);
        try std.testing.expectEqual(@as(usize, 5), lowerer.result.static_data_values.items.len);
        try std.testing.expectEqual(@as(LIR.StaticDataId, @fromBackingInt(3)), lowerer.result.static_data_values.items[@backingInt(boxed_slot)].representation_of.?.slot);
        try std.testing.expectEqual(LirProgram.CaptureSlotStorage.recursive_box, lowerer.result.static_data_values.items[@backingInt(boxed_slot)].representation_of.?.storage);
    }
}

test "layout lowering accepts tag payload alias backed by primitive" {
    const allocator = std.testing.allocator;

    var solved = emptySolvedProgramForTest(allocator);
    defer solved.deinit();

    const module_identity = try solved.lifted.names.internModuleIdentity(&(@as([32]u8, @splat(0xAB))));
    const repro_name = try solved.lifted.names.internTypeName("Repro");
    const alias_name = try solved.lifted.names.internTypeName("Alias");
    const wrap_name = try solved.lifted.names.internTagLabel("Wrap");

    var lowerer = try Lowerer.init(allocator, .u64, &solved, .{});
    defer lowerer.deinit();

    const u32_ty = try lowerer.types.add(.{ .primitive = .u32 });
    const alias_ty = try lowerer.types.add(.{
        .named = .{
            // Layout lowering does not read checked type ids for this synthetic type.
            .named_type = .{ .module = .{} },
            .def = .{ .module = module_identity, .type_name = alias_name },
            .kind = .alias,
            .args = .empty(),
            .backing = .some(.{ .ty = u32_ty, .use = .inspectable }),
        },
    });

    const payloads = try lowerer.types.addSpan(&.{alias_ty});
    const tags = try lowerer.types.addTags(&.{.{
        .name = wrap_name,
        .checked_name = wrap_name,
        .payloads = payloads,
    }});
    const tag_union_ty = try lowerer.types.add(.{ .tag_union = tags });

    const repro_ty = try lowerer.types.add(.{
        .named = .{
            // Layout lowering does not read checked type ids for this synthetic type.
            .named_type = .{ .module = .{} },
            .def = .{ .module = module_identity, .type_name = repro_name },
            .kind = .nominal,
            .args = .empty(),
            .backing = .some(.{ .ty = tag_union_ty, .use = .inspectable }),
        },
    });

    // Regression for #9878: the primitive-backed alias payload lowers to the
    // primitive payload layout instead of requiring a graph node for U32.
    const repro_layout_idx = try lowerer.layoutOfType(repro_ty);
    const repro_layout = lowerer.result.layouts.getLayout(repro_layout_idx);
    try std.testing.expectEqual(layout.LayoutTag.tag_union, repro_layout.tag);

    const tag_union_info = lowerer.result.layouts.getTagUnionInfo(repro_layout);
    try std.testing.expectEqual(@as(usize, 1), tag_union_info.variants.len);
    try std.testing.expectEqual(layout.Idx.u32, tag_union_info.variants.get(0).payload_layout);
}

test "layout lowering sorts a padding-free nominal record structurally" {
    const allocator = std.testing.allocator;

    var solved = emptySolvedProgramForTest(allocator);
    defer solved.deinit();

    const module_identity = try solved.lifted.names.internModuleIdentity(&(@as([32]u8, @splat(0x5A))));
    const state_name = try solved.lifted.names.internTypeName("State");
    const first_name = try solved.lifted.names.internRecordFieldLabel("first");
    const second_name = try solved.lifted.names.internRecordFieldLabel("second");

    var lowerer = try Lowerer.init(allocator, .u64, &solved, .{});
    defer lowerer.deinit();

    const f32_ty = try lowerer.types.add(.{ .primitive = .f32 });
    // The backing row is lexicographic, as every stage stores it: `first` is
    // original field index 0 and `second` is original field index 1.
    const backing_fields = try lowerer.types.addFields(&.{
        .{ .name = first_name, .ty = f32_ty, .default = .none },
        .{ .name = second_name, .ty = f32_ty, .default = .none },
    });
    const backing_ty = try lowerer.types.add(.{ .record = backing_fields });
    // `State := { second : F32, first : F32 }`: declared in reverse
    // alphabetical order, with no unnamed `_` field.
    const declared_order = try lowerer.types.addDeclaredFields(&.{
        .{ .named = second_name },
        .{ .named = first_name },
    });
    const state_ty = try lowerer.types.add(.{
        .named = .{
            // Layout lowering does not read checked type ids for this synthetic type.
            .named_type = .{ .module = .{} },
            .def = .{ .module = module_identity, .type_name = state_name },
            .kind = .nominal,
            .args = .empty(),
            .backing = .some(.{ .ty = backing_ty, .use = .inspectable }),
            .declared_order = declared_order,
        },
    });

    // Repro for https://github.com/roc-lang/roc/issues/10649: a nominal record
    // only opts into declared-order layout by including an unnamed `_` field.
    // Without one it lays out exactly like its structural backing row (sort key
    // descending, then field name ascending), which is also the order `roc glue`
    // reports to platform authors. Both fields are F32, so the sort keys tie and
    // the name order decides: `first` takes offset 0 and `second` offset 4.
    const state_layout_idx = try lowerer.layoutOfType(state_ty);
    const state_layout = lowerer.result.layouts.getLayout(state_layout_idx);
    try std.testing.expectEqual(layout.LayoutTag.struct_, state_layout.tag);

    const struct_idx = state_layout.getStruct().idx;
    try std.testing.expectEqual(@as(u32, 8), lowerer.result.layouts.getStructSize(struct_idx));
    try std.testing.expectEqual(@as(u32, 0), lowerer.result.layouts.getStructFieldOffsetByOriginalIndex(struct_idx, 0));
    try std.testing.expectEqual(@as(u32, 4), lowerer.result.layouts.getStructFieldOffsetByOriginalIndex(struct_idx, 1));
}

test "layout lowering keeps opted-in nominal record declaration order" {
    const allocator = std.testing.allocator;

    var solved = emptySolvedProgramForTest(allocator);
    defer solved.deinit();

    const module_identity = try solved.lifted.names.internModuleIdentity(&(@as([32]u8, @splat(0x5B))));
    const state_name = try solved.lifted.names.internTypeName("State");
    const first_name = try solved.lifted.names.internRecordFieldLabel("first");
    const second_name = try solved.lifted.names.internRecordFieldLabel("second");

    var lowerer = try Lowerer.init(allocator, .u64, &solved, .{});
    defer lowerer.deinit();

    const f32_ty = try lowerer.types.add(.{ .primitive = .f32 });
    const padding_ty = try lowerer.types.add(.zst);
    const backing_fields = try lowerer.types.addFields(&.{
        .{ .name = first_name, .ty = f32_ty, .default = .none },
        .{ .name = second_name, .ty = f32_ty, .default = .none },
    });
    const backing_ty = try lowerer.types.add(.{ .record = backing_fields });
    const declared_order = try lowerer.types.addDeclaredFields(&.{
        .{ .named = second_name },
        .{ .padding = padding_ty },
        .{ .named = first_name },
    });
    const state_ty = try lowerer.types.add(.{
        .named = .{
            .named_type = .{ .module = .{} },
            .def = .{ .module = module_identity, .type_name = state_name },
            .kind = .nominal,
            .args = .empty(),
            .backing = .some(.{ .ty = backing_ty, .use = .inspectable }),
            .declared_order = declared_order,
        },
    });

    const state_layout_idx = try lowerer.layoutOfType(state_ty);
    const struct_idx = lowerer.result.layouts.getLayout(state_layout_idx).getStruct().idx;
    try std.testing.expectEqual(@as(u32, 4), lowerer.result.layouts.getStructFieldOffsetByOriginalIndex(struct_idx, 0));
    try std.testing.expectEqual(@as(u32, 0), lowerer.result.layouts.getStructFieldOffsetByOriginalIndex(struct_idx, 1));
    try std.testing.expectEqual(@as(u32, 8), lowerer.result.layouts.getStructSize(struct_idx));
}

test "a record row keeps its structural layout when a padded nominal backs onto it" {
    const allocator = std.testing.allocator;

    var solved = emptySolvedProgramForTest(allocator);
    defer solved.deinit();

    const module_identity = try solved.lifted.names.internModuleIdentity(&(@as([32]u8, @splat(0x7A))));
    const padded_name = try solved.lifted.names.internTypeName("Padded");
    const a_name = try solved.lifted.names.internRecordFieldLabel("a");
    const z_name = try solved.lifted.names.internRecordFieldLabel("z");

    const u32_ty = try solved.types.add(.{ .primitive = .u32 });
    const padding_ty = try solved.types.add(.{ .primitive = .u32 });
    const backing_fields = try solved.types.addFields(&.{
        .{ .name = a_name, .ty = u32_ty, .default = .none },
        .{ .name = z_name, .ty = u32_ty, .default = .none },
    });
    const backing = try solved.types.add(.{ .record = backing_fields });
    const declared_order = try solved.types.addDeclaredFields(&.{
        .{ .named = z_name },
        .{ .padding = padding_ty },
        .{ .named = a_name },
    });
    const padded = try solved.types.add(.{
        .named = .{
            .named_type = .{ .module = .{} },
            .def = .{ .module = module_identity, .type_name = padded_name },
            .kind = .nominal,
            .args = .empty(),
            .backing = .some(.{ .ty = backing, .use = .inspectable }),
            .declared_order = declared_order,
        },
    });

    var lowerer = try Lowerer.init(allocator, .u64, &solved, .{});
    defer lowerer.deinit();

    // The row lowers first, so nothing about the nominal is known to it, and
    // the nominal lays out its declared order regardless.
    const backing_layout = try lowerer.layoutOfType(try lowerer.lowerType(.global(backing)));
    const padded_layout = try lowerer.layoutOfType(try lowerer.lowerType(.global(padded)));
    try std.testing.expect(padded_layout != backing_layout);
    const backing_idx = lowerer.result.layouts.getLayout(backing_layout).getStruct().idx;
    try std.testing.expectEqual(@as(u32, 8), lowerer.result.layouts.getStructSize(backing_idx));
    const struct_idx = lowerer.result.layouts.getLayout(padded_layout).getStruct().idx;
    try std.testing.expectEqual(@as(u32, 12), lowerer.result.layouts.getStructSize(struct_idx));
    try std.testing.expectEqual(@as(u32, 0), lowerer.result.layouts.getStructFieldOffsetByOriginalIndex(struct_idx, 1));
    try std.testing.expectEqual(@as(u32, 8), lowerer.result.layouts.getStructFieldOffsetByOriginalIndex(struct_idx, 0));
}

test "sparse local layout nodes commit in type id order" {
    const allocator = std.testing.allocator;

    var solved = emptySolvedProgramForTest(allocator);
    defer solved.deinit();

    const module_identity = try solved.lifted.names.internModuleIdentity(&(@as([32]u8, @splat(0xD5))));
    const first_name = try solved.lifted.names.internTypeName("FirstLocal");
    const second_name = try solved.lifted.names.internTypeName("SecondLocal");
    const probe_name = try solved.lifted.names.internTypeName("ProbeLocal");
    const value_name = try solved.lifted.names.internRecordFieldLabel("value");

    var lowerer = try Lowerer.init(allocator, .u64, &solved, .{});
    defer lowerer.deinit();

    const value_ty = try lowerer.types.add(.{ .primitive = .u32 });
    const padding_ty = try lowerer.types.add(.zst);
    const backing_fields = try lowerer.types.addFields(&.{
        .{ .name = value_name, .ty = value_ty, .default = .none },
    });
    const backing_ty = try lowerer.types.add(.{ .record = backing_fields });
    const declared_order = try lowerer.types.addDeclaredFields(&.{
        .{ .named = value_name },
        .{ .padding = padding_ty },
    });
    const first_ty = try lowerer.types.add(.{
        .named = .{
            .named_type = .{ .module = .{} },
            .def = .{ .module = module_identity, .type_name = first_name, .source_decl = .some(42) },
            .kind = .nominal,
            .args = .empty(),
            .backing = .some(.{ .ty = backing_ty, .use = .inspectable }),
            .declared_order = declared_order,
        },
    });
    const second_ty = try lowerer.types.add(.{
        .named = .{
            .named_type = .{ .module = .{} },
            .def = .{ .module = module_identity, .type_name = second_name, .source_decl = .some(42) },
            .kind = .nominal,
            .args = .empty(),
            .backing = .some(.{ .ty = backing_ty, .use = .inspectable }),
            .declared_order = declared_order,
        },
    });

    // Discover the higher TypeId first. Commit still remembers touched types in
    // ascending TypeId order, matching the previous dense-slice traversal.
    const root_items = try lowerer.types.addSpan(&.{ second_ty, first_ty });
    const root_ty = try lowerer.types.add(.{ .tuple = root_items });
    _ = try lowerer.layoutOfType(root_ty);

    const candidates = (try lowerer.namedLayoutCandidatesForTest(first_ty)).?;
    try std.testing.expectEqualSlices(Type.TypeId, &.{ first_ty, second_ty }, candidates.items);
    const first_layout = lowerer.type_layouts.get(first_ty).?;
    try std.testing.expectEqual(first_layout, lowerer.type_layouts.get(second_ty).?);

    const probe_ty = try lowerer.types.add(.{
        .named = .{
            .named_type = .{ .module = .{} },
            .def = .{ .module = module_identity, .type_name = probe_name, .source_decl = .some(42) },
            .kind = .nominal,
            .args = .empty(),
            .backing = .some(.{ .ty = backing_ty, .use = .inspectable }),
            .declared_order = declared_order,
        },
    });
    try std.testing.expectEqual(first_layout, try lowerer.layoutOfType(probe_ty));
    try std.testing.expectEqual(first_ty, lowerer.layout_owner_types.get(probe_ty).?);
}

test "named layout index reuses only representation-equivalent instantiations" {
    const allocator = std.testing.allocator;

    var solved = emptySolvedProgramForTest(allocator);
    defer solved.deinit();

    const module_identity = try solved.lifted.names.internModuleIdentity(&(@as([32]u8, @splat(0xC3))));
    const first_name = try solved.lifted.names.internTypeName("First");
    const equivalent_name = try solved.lifted.names.internTypeName("Equivalent");
    const different_name = try solved.lifted.names.internTypeName("Different");

    var lowerer = try Lowerer.init(allocator, .u64, &solved, .{});
    defer lowerer.deinit();

    const first_u8 = try lowerer.types.add(.{ .primitive = .u8 });
    const equivalent_u8 = try lowerer.types.add(.{ .primitive = .u8 });
    const different_u64 = try lowerer.types.add(.{ .primitive = .u64 });
    const first_args = try lowerer.types.addSpan(&.{first_u8});
    const equivalent_args = try lowerer.types.addSpan(&.{equivalent_u8});
    const different_args = try lowerer.types.addSpan(&.{different_u64});

    const first_ty = try lowerer.types.add(.{
        .named = .{
            .named_type = .{ .module = .{} },
            .def = .{ .module = module_identity, .type_name = first_name, .source_decl = .some(42) },
            .kind = .nominal,
            .args = first_args,
            .backing = .some(.{ .ty = first_u8, .use = .inspectable }),
        },
    });
    const equivalent_ty = try lowerer.types.add(.{
        .named = .{
            .named_type = .{ .module = .{} },
            // A source declaration identifies the type, so display-name text is
            // intentionally absent from the shallow representation key.
            .def = .{ .module = module_identity, .type_name = equivalent_name, .source_decl = .some(42) },
            .kind = .nominal,
            .args = equivalent_args,
            .backing = .some(.{ .ty = equivalent_u8, .use = .inspectable }),
        },
    });
    const different_ty = try lowerer.types.add(.{
        .named = .{
            .named_type = .{ .module = .{} },
            .def = .{ .module = module_identity, .type_name = different_name, .source_decl = .some(42) },
            .kind = .nominal,
            .args = different_args,
            .backing = .some(.{ .ty = different_u64, .use = .inspectable }),
        },
    });

    const first_layout = try lowerer.layoutOfType(first_ty);
    const equivalent_layout = try lowerer.layoutOfType(equivalent_ty);
    try std.testing.expectEqual(first_layout, equivalent_layout);
    try std.testing.expectEqual(first_ty, lowerer.layout_owner_types.get(equivalent_ty).?);

    const different_layout = try lowerer.layoutOfType(different_ty);
    try std.testing.expect(first_layout != different_layout);
    try std.testing.expect(lowerer.layout_owner_types.get(different_ty) == null);

    // All three types share the shallow key, but the distinct U64
    // representation has its own shape and so its own bucket.
    try std.testing.expectEqual(@as(usize, 2), (try lowerer.namedLayoutCandidatesForTest(first_ty)).?.items.len);
    try std.testing.expectEqual(@as(usize, 1), (try lowerer.namedLayoutCandidatesForTest(different_ty)).?.items.len);
}

test "named layout index reuses structurally equivalent recursive types" {
    const allocator = std.testing.allocator;

    var solved = emptySolvedProgramForTest(allocator);
    defer solved.deinit();

    const module_identity = try solved.lifted.names.internModuleIdentity(&(@as([32]u8, @splat(0xD3))));
    const first_name = try solved.lifted.names.internTypeName("FirstRecursive");
    const equivalent_name = try solved.lifted.names.internTypeName("EquivalentRecursive");
    const next_name = try solved.lifted.names.internRecordFieldLabel("next");

    var lowerer = try Lowerer.init(allocator, .u64, &solved, .{});
    defer lowerer.deinit();

    const first_ty = try lowerer.types.add(.zst);
    const equivalent_ty = try lowerer.types.add(.zst);
    const first_box = try lowerer.types.add(.{ .box = first_ty });
    const equivalent_box = try lowerer.types.add(.{ .box = equivalent_ty });
    const first_fields = try lowerer.types.addFields(&.{
        .{ .name = next_name, .ty = first_box, .default = .none },
    });
    const equivalent_fields = try lowerer.types.addFields(&.{
        .{ .name = next_name, .ty = equivalent_box, .default = .none },
    });
    const first_backing = try lowerer.types.add(.{ .record = first_fields });
    const equivalent_backing = try lowerer.types.add(.{ .record = equivalent_fields });

    try lowerer.types.set(first_ty, .{
        .named = .{
            .named_type = .{ .module = .{} },
            .def = .{ .module = module_identity, .type_name = first_name, .source_decl = .some(43) },
            .kind = .nominal,
            .args = .empty(),
            .backing = .some(.{ .ty = first_backing, .use = .inspectable }),
        },
    });
    try lowerer.types.set(equivalent_ty, .{
        .named = .{
            .named_type = .{ .module = .{} },
            .def = .{ .module = module_identity, .type_name = equivalent_name, .source_decl = .some(43) },
            .kind = .nominal,
            .args = .empty(),
            .backing = .some(.{ .ty = equivalent_backing, .use = .inspectable }),
        },
    });

    const first_layout = try lowerer.layoutOfType(first_ty);
    const equivalent_layout = try lowerer.layoutOfType(equivalent_ty);
    try std.testing.expectEqual(first_layout, equivalent_layout);
    try std.testing.expectEqual(first_ty, lowerer.layout_owner_types.get(equivalent_ty).?);

    try std.testing.expectEqual(@as(usize, 2), (try lowerer.namedLayoutCandidatesForTest(first_ty)).?.items.len);
}

test "named layout index applies backing metadata by named type policy" {
    const allocator = std.testing.allocator;

    var solved = emptySolvedProgramForTest(allocator);
    defer solved.deinit();

    const module_identity = try solved.lifted.names.internModuleIdentity(&(@as([32]u8, @splat(0xD4))));
    const type_name = try solved.lifted.names.internTypeName("MetadataPolicy");

    var lowerer = try Lowerer.init(allocator, .u64, &solved, .{});
    defer lowerer.deinit();

    const backing_ty = try lowerer.types.add(.{ .primitive = .u8 });
    const Case = struct {
        kind: MonoType.NamedKind,
        owner: ?check.StaticDispatchRegistry.BuiltinOwner,
        expect_reuse: bool,
    };
    const cases = [_]Case{
        .{ .kind = .nominal, .owner = null, .expect_reuse = false },
        .{ .kind = .alias, .owner = null, .expect_reuse = true },
        .{ .kind = .nominal, .owner = .fields, .expect_reuse = true },
        .{ .kind = .nominal, .owner = .parse_tag_union_spec, .expect_reuse = true },
    };

    var visited = std.AutoHashMap(u64, void).init(allocator);
    defer visited.deinit();

    for (cases, 0..) |case, case_index| {
        const source_decl: u32 = @intCast(100 + case_index);
        const lhs_ty = try lowerer.types.add(.{
            .named = .{
                .named_type = .{ .module = .{} },
                .def = .{ .module = module_identity, .type_name = type_name, .source_decl = .some(source_decl) },
                .kind = case.kind,
                .builtin_owner = .of(case.owner),
                .args = .empty(),
                .backing = .some(.{
                    .ty = backing_ty,
                    .use = .inspectable,
                    .authority = .checked_public,
                }),
            },
        });
        const rhs_ty = try lowerer.types.add(.{
            .named = .{
                .named_type = .{ .module = .{} },
                .def = .{ .module = module_identity, .type_name = type_name, .source_decl = .some(source_decl) },
                .kind = case.kind,
                .builtin_owner = .of(case.owner),
                .args = .empty(),
                .backing = .some(.{
                    .ty = backing_ty,
                    .use = .runtime_layout_only,
                    .authority = .generated_private,
                }),
            },
        });

        const lhs_key = Lowerer.namedRepresentationKey(lowerer.types.get(lhs_ty).named);
        const rhs_key = Lowerer.namedRepresentationKey(lowerer.types.get(rhs_ty).named);
        try std.testing.expectEqual(case.expect_reuse, NamedRepresentationKeyContext.eql(.{}, lhs_key, rhs_key));
        try std.testing.expectEqual(case.expect_reuse, lhs_key.backing_use == null);
        try std.testing.expectEqual(case.expect_reuse, lhs_key.backing_authority == null);
        try std.testing.expectEqual(case.expect_reuse, rhs_key.backing_use == null);
        try std.testing.expectEqual(case.expect_reuse, rhs_key.backing_authority == null);

        visited.clearRetainingCapacity();
        try std.testing.expectEqual(case.expect_reuse, try lowerer.representationTypesEquivalent(lhs_ty, rhs_ty, &visited));

        const lhs_layout = try lowerer.layoutOfType(lhs_ty);
        const rhs_layout = try lowerer.layoutOfType(rhs_ty);
        if (case.expect_reuse) {
            try std.testing.expectEqual(lhs_layout, rhs_layout);
            try std.testing.expectEqual(lhs_ty, lowerer.layout_owner_types.get(rhs_ty).?);
        } else {
            // The physical primitive layout happens to match, but the metadata
            // policy prevents this from being an indexed reuse.
            try std.testing.expectEqual(lhs_layout, rhs_layout);
            try std.testing.expect(lowerer.layout_owner_types.get(rhs_ty) == null);
        }
    }
}

test "direct LIR lower declarations are referenced" {
    std.testing.refAllDecls(@This());
}

test "value encoding preserves tag identities but excludes finite call targets" {
    const allocator = std.testing.allocator;
    var solved = emptySolvedProgramForTest(allocator);
    defer solved.deinit();
    const a = try solved.lifted.names.internTagLabel("A");
    const b = try solved.lifted.names.internTagLabel("B");
    var lowerer = try Lowerer.init(allocator, .u64, &solved, .{});
    defer lowerer.deinit();
    const lhs_members = try lowerer.types.addFnVariants(&.{.{
        .id = undefined,
        .source = @fromBackingInt(@intCast(1)),
        .target = @fromBackingInt(@intCast(2)),
        .capture_ty = .none,
    }});
    const rhs_members = try lowerer.types.addFnVariants(&.{.{
        .id = undefined,
        .source = @fromBackingInt(@intCast(1)),
        .target = @fromBackingInt(@intCast(3)),
        .capture_ty = .none,
    }});
    const lhs = try lowerer.types.add(.{ .callable = lhs_members });
    const rhs = try lowerer.types.add(.{ .callable = rhs_members });
    var visited = std.AutoHashMap(u64, void).init(allocator);
    defer visited.deinit();
    try std.testing.expect(try lowerer.typesEquivalentInMode(.value_encoding, lhs, rhs, &visited));
    visited.clearRetainingCapacity();
    try std.testing.expect(!try lowerer.representationTypesEquivalent(lhs, rhs, &visited));

    const lhs_erased = try lowerer.types.add(.{ .erased_fn = .{ .source_fn_ty = .{}, .members = lhs_members } });
    const rhs_erased = try lowerer.types.add(.{ .erased_fn = .{ .source_fn_ty = .{}, .members = rhs_members } });
    visited.clearRetainingCapacity();
    try std.testing.expect(!try lowerer.typesEquivalentInMode(.value_encoding, lhs_erased, rhs_erased, &visited));

    const tag_a: Type.Tag = .{ .name = a, .checked_name = a, .payloads = .empty() };
    const tag_b: Type.Tag = .{ .name = b, .checked_name = b, .payloads = .empty() };
    const ab = try lowerer.types.add(.{ .tag_union = try lowerer.types.addTags(&.{ tag_a, tag_b }) });
    const ba = try lowerer.types.add(.{ .tag_union = try lowerer.types.addTags(&.{ tag_b, tag_a }) });
    try std.testing.expectEqual(try lowerer.layoutOfType(ab), try lowerer.layoutOfType(ba));
    visited.clearRetainingCapacity();
    try std.testing.expect(!try lowerer.typesEquivalentInMode(.value_encoding, ab, ba, &visited));
}

test "an inlined header-only operand keeps its concrete element layout" {
    const allocator = std.testing.allocator;
    var solved = emptySolvedProgramForTest(allocator);
    defer solved.deinit();
    const hole = try solved.types.add(.hole);
    const header = try solved.types.add(.{ .list = hole });
    const lifted_header = try solved.lifted.types.add(.{ .list = try solved.lifted.types.add(.hole) });
    var symbols: Common.SymbolGen = .{};
    const formal = try solved.lifted.addLocal(symbols.fresh(), lifted_header);
    const read = try solved.lifted.addExpr(.{ .ty = lifted_header, .data = .{ .local = formal } });
    try solved.expr_tys.append(allocator, header);
    var lowerer = try Lowerer.init(allocator, .u64, &solved, .{});
    defer lowerer.deinit();
    const concrete = try lowerer.types.add(.{ .list = try lowerer.types.add(.{ .primitive = .str }) });
    try lowerer.local_map.put(formal, try lowerer.addTemp(concrete));
    const operands = try lowerer.lowerExprsToTemps(&[_]Lifted.ExprId{read});
    defer operands.deinit(allocator);
    try std.testing.expectEqual(try lowerer.layoutOfType(concrete), lowerer.result.store.getLocal(operands.ids[0]).layout_idx);
}

test "a lexical parameter read converts from the argument's bound encoding" {
    const allocator = std.testing.allocator;
    var solved = emptySolvedProgramForTest(allocator);
    defer solved.deinit();
    const a = try solved.lifted.names.internTagLabel("A");
    const b = try solved.lifted.names.internTagLabel("B");
    const declared = try solved.types.add(.{ .tag_union = try solved.types.addTags(&.{
        .{ .name = a, .checked_name = a, .payloads = .empty() },
        .{ .name = b, .checked_name = b, .payloads = .empty() },
    }) });
    const lifted_declared = try solved.lifted.types.add(.{ .tag_union = try solved.lifted.types.addTags(&.{
        .{ .name = a, .checked_name = a, .payloads = .empty() },
        .{ .name = b, .checked_name = b, .payloads = .empty() },
    }) });
    var symbols: Common.SymbolGen = .{};
    const formal = try solved.lifted.addLocal(symbols.fresh(), lifted_declared);
    try solved.local_tys.append(allocator, declared);
    var lowerer = try Lowerer.init(allocator, .u64, &solved, .{});
    defer lowerer.deinit();
    const requested = try lowerer.lowerType(.global(declared));
    const bound = try lowerer.types.add(.{ .tag_union = try lowerer.types.addTags(&.{
        .{ .name = b, .checked_name = b, .payloads = .empty() },
        .{ .name = a, .checked_name = a, .payloads = .empty() },
    }) });
    const argument = try lowerer.addTemp(bound);
    const result = try lowerer.addTemp(requested);
    try lowerer.local_map.put(formal, argument);
    const site = LowerSite{ .loc = .none, .region = base.Region.zero(), .inline_scope = .none, .outer = .none, .mode = .source };
    const ret = try lowerer.result.store.addCFStmt(.{ .ret = .{ .value = result } }, site.scaffold());
    const read = try lowerer.lowerLocalInto(site, result, formal, requested, ret);
    // Equal physical layouts, opposite meanings for each discriminant. A
    // plain copy would silently return the other tag.
    const stmt = lowerer.result.store.getCFStmtImmediate(read);
    try std.testing.expect(stmt.* == .assign_ref and stmt.assign_ref.op.kind == .discriminant);
    try std.testing.expect(lowerer.result.store.getCFStmtImmediate(stmt.assign_ref.next).* == .switch_stmt);
}

test "typed boundaries from empty rows are terminal even with matching layouts" {
    const allocator = std.testing.allocator;
    var solved = emptySolvedProgramForTest(allocator);
    defer solved.deinit();
    var lowerer = try Lowerer.init(allocator, .u64, &solved, .{});
    defer lowerer.deinit();
    const empty = try lowerer.types.add(.{ .tag_union = .empty() });
    const u64_ty = try lowerer.types.add(.{ .primitive = .u64 });
    const source = try lowerer.result.store.addLocal(.{ .layout_idx = .zst });
    const test_site = LowerSite{
        .loc = base.SourceLoc.none,
        .region = base.Region.zero(),
        .inline_scope = .none,
        .outer = .none,
        .mode = .source,
    };
    for ([_]Type.TypeId{ empty, u64_ty }, [_]layout.Idx{ .zst, .u64 }) |target_ty, target_layout| {
        const target = try lowerer.result.store.addLocal(.{ .layout_idx = target_layout });
        const next = try lowerer.result.store.addCFStmt(.{ .ret = .{ .value = target } }, test_site.scaffold());
        const boundary = try lowerer.assignTypedBoundary(test_site, target, target_ty, source, empty, next);
        try std.testing.expect(lowerer.result.store.getCFStmtImmediate(boundary).* == .runtime_error);
    }
}

test "layout lowering preserves recursive slots across cached children (issue 11693)" {
    const allocator = std.testing.allocator;
    for ([_]bool{ false, true }) |unrolled_first| {
        var solved = emptySolvedProgramForTest(allocator);
        defer solved.deinit();
        const first = try solved.lifted.names.internRecordFieldLabel("first");
        const second = try solved.lifted.names.internRecordFieldLabel("second");
        const end = try solved.lifted.names.internTagLabel("End");
        const more = try solved.lifted.names.internTagLabel("More");
        var lowerer = try Lowerer.init(allocator, .u64, &solved, .{});
        defer lowerer.deinit();

        const record = try lowerer.types.add(.zst);
        const tags = try lowerer.types.addTags(&.{
            .{ .name = end, .checked_name = end, .payloads = .empty() },
            .{ .name = more, .checked_name = more, .payloads = try lowerer.types.addSpan(&.{record}) },
        });
        const union_ty = try lowerer.types.add(.{ .tag_union = tags });
        const fields = try lowerer.types.addFields(&.{
            .{ .name = first, .ty = union_ty, .default = .none },
            .{ .name = second, .ty = union_ty, .default = .none },
        });
        try lowerer.types.set(record, .{ .record = fields });
        const unrolled = try lowerer.types.add(.{ .record = fields });

        const first_layout = try lowerer.layoutOfType(if (unrolled_first) unrolled else record);
        const second_layout = try lowerer.layoutOfType(if (unrolled_first) record else unrolled);
        try std.testing.expectEqual(first_layout, second_layout);
        const info = lowerer.result.layouts.getStructInfo(lowerer.result.layouts.getLayout(first_layout));
        try std.testing.expectEqual(@as(usize, 2), info.fields.len);
        for (0..info.fields.len) |i| {
            try std.testing.expectEqual(layout.LayoutTag.box, lowerer.result.layouts.getLayout(info.fields.get(i).layout).tag);
        }
    }
}
