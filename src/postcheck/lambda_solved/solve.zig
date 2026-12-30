//! Lambda solving over lifted Monotype IR.
//!
//! Every lifted function's type is registered once, before any body is
//! solved. Bodies are solved one binding group at a time, callee groups
//! first (`Lifted.BindingGroups`, stored on the output program). A finished
//! group is generalized over the callable slots its function types own
//! (design.md "Lambda Set Generalization"), and every reference to it from a
//! later group instantiates that scheme (`instantiate`); its last step
//! records which instantiations are one instance (`instances.zig`), and LIR
//! lowering lowers each function once per instance. The stage is sound because
//! of these properties, each checked where it is consumed:
//!
//! - References to a monomorphic group, and references inside the group
//!   being solved, unify with the one registered type, so those sites'
//!   lambda sets become their union. A union is a sound over-approximation:
//!   a finite callable value carries the tag of the member it was built
//!   from, and a call dispatches on that tag, never on which call site the
//!   value reached. Lambda sets key members by lambda and instantiation, so
//!   the stage requires every lifted function to have its own symbol
//!   (`verifyDistinctFnSymbols`).
//! - `functionType` is the only producer of new lambda-set members, and it
//!   gives each function one capture span; an instantiation copies each
//!   span once. Every member naming a lambda at one instantiation therefore
//!   carries one span, and a merge never relates two capture lists
//!   (`mergeLambdaSets`).
//! - Merges append members in encounter order so a growing set extends in
//!   place, and `canonicalizeCallableMemberOrder` then sorts every output
//!   set by lambda and instantiation.
//! - Erasure comes from explicit boundaries: hosted and platform function
//!   signatures, layout and runtime-schema requests (including constants the
//!   const store materializes). A `Box` is a
//!   boundary by its type alone: every function a box holds is erased
//!   (`eraseCallablesHeldByBoxes`), whether or not the program boxes a value
//!   of that type, so a closed specialization key determines the solved types
//!   of its procedure in every program. A binding group's hosted signatures
//!   and boxes are erased when the group finishes
//!   (`finishBindingGroup`), and every boundary is walked again once all
//!   groups are solved. Debug builds re-walk every boundary after solving
//!   (`verifyErasedBoundaries`) and require each callable it reaches to be
//!   erased.
//!
//! The solved classes do not depend on the order a group's bodies are
//! visited in (`BodyOrder`). Unification is order-independent, so every shortcut that
//! relates types without unifying their structure must be exact: linking two
//! unexpanded leaves (`leavesExpandAlike`) or a leaf and an instance
//! (`canLinkUntouchedLeafToInstance`) stands for unifying their expansions.
//!
//! Definitions are output in `FnId` order. No consumer reads them in
//! dependency order: Lambda Mono and LIR lowering reach functions only through
//! explicit `FnId` and symbol references.

const std = @import("std");
const diagnostics = @import("base").dev_diagnostics;
const TypeDigestHasher = @import("base").TypeDigestHasher;
const collections = @import("collections");
const can = @import("can");
const check = @import("check");

const Common = @import("../common.zig");
const RowJoins = @import("row_joins.zig");
const Mono = @import("../monotype/ast.zig");
const AnyAll = collections.AnyAll;
const WriteFirstSlice = collections.WriteFirstSlice;
const MonoType = @import("../monotype/type.zig");
const Lifted = @import("../monotype_lifted/ast.zig");
const OwnCaptures = @import("../monotype_lifted/own_captures.zig");
const Ast = @import("ast.zig");
const Type = @import("type.zig");
const Instances = @import("instances.zig");

const Allocator = std.mem.Allocator;
const static_dispatch = check.StaticDispatchRegistry;
const names = check.CheckedNames;

const UninhabitedAnswer = struct {
    epoch: u64,
    uninhabited: bool,
};

const UnifyPair = struct {
    first: Type.TypeVarId,
    second: Type.TypeVarId,

    fn init(lhs: Type.TypeVarId, rhs: Type.TypeVarId) UnifyPair {
        return if (lhs.is_gt(rhs))
            .{ .first = rhs, .second = lhs }
        else
            .{ .first = lhs, .second = rhs };
    }
};

/// Compatibility walks check one visited pair per structural step, so the
/// pair sets hash the two variable ids directly.
const UnifyPairContext = struct {
    pub fn hash(_: UnifyPairContext, pair: UnifyPair) u64 {
        return std.hash.int((@as(u64, @backingInt(pair.first)) << 32) | @backingInt(pair.second));
    }

    pub fn eql(_: UnifyPairContext, a: UnifyPair, b: UnifyPair) bool {
        return a.first == b.first and a.second == b.second;
    }
};

/// The expansion query reads only which Monotypes this scope binds. A new
/// binding invalidates its memo; updating a binding's destination does not.
/// No solved-graph mutation can change the immutable Monotype reachability.
const ArgumentScope = struct {
    bindings: collections.DenseMap(MonoType.TypeId, Type.TypeVarId),
    reads: collections.DenseMap(MonoType.TypeId, bool),

    fn init(allocator: Allocator) ArgumentScope {
        return .{ .bindings = .init(allocator), .reads = .init(allocator) };
    }
    fn deinit(self: *ArgumentScope) void {
        self.bindings.deinit();
        self.reads.deinit();
    }
    fn put(self: *ArgumentScope, ty: MonoType.TypeId, node: Type.TypeVarId) Allocator.Error!void {
        const entry = try self.bindings.getOrPut(ty);
        if (!entry.found_existing) self.reads.clearRetainingCapacity();
        entry.value_ptr.* = node;
    }
    fn get(self: *const ArgumentScope, ty: MonoType.TypeId) ?Type.TypeVarId {
        return self.bindings.get(ty);
    }
    fn contains(self: *const ArgumentScope, ty: MonoType.TypeId) bool {
        return self.bindings.contains(ty);
    }
};

const ExactClonePair = struct { mono: MonoType.TypeId, solved: Type.TypeVarId };
const ExactCloneProofs = @import("../proofs.zig").Cache(ExactClonePair, Type.TypeVarId);

const CompatibilityProofs = @import("../proofs.zig").Cache(UnifyPair, Type.TypeVarId);

const UnifyPairSet = std.HashMap(UnifyPair, void, UnifyPairContext, std.hash_map.default_max_load_percentage);

/// The pairs a unification walk has begun and not yet retired. A pair begun
/// after another retires first, because its retiring frame sits above the
/// other's on the unify stack, so the active pairs form a stack. Each pair's
/// first var heads a chain of the active pairs it begins; retiring pops the
/// stack and restores that head, so no retired pair leaves anything behind.
const ActivePairs = struct {
    /// `next` is the chain's next active pair, absent at the chain's end.
    const Node = struct { pair: UnifyPair, next: collections.OptionalU32 };

    heads: collections.DenseMapUnmanaged(Type.TypeVarId, u32) = .empty,
    nodes: std.ArrayList(Node) = .empty,

    fn deinit(self: *ActivePairs, allocator: Allocator) void {
        self.heads.deinit(allocator);
        self.nodes.deinit(allocator);
    }

    /// Begin `pair`; false when it is already active.
    fn begin(self: *ActivePairs, allocator: Allocator, pair: UnifyPair) Allocator.Error!bool {
        const head: collections.OptionalU32 = .of(self.heads.get(pair.first));
        var cursor = head;
        while (cursor.get()) |node_index| {
            const node = self.nodes.items[node_index];
            if (node.pair.second == pair.second) return false;
            cursor = node.next;
        }
        const index = try collections.nextBiasedId(self.nodes.items.len);
        try self.nodes.ensureUnusedCapacity(allocator, 1);
        try self.heads.put(allocator, pair.first, index);
        self.nodes.appendAssumeCapacity(.{ .pair = pair, .next = head });
        return true;
    }

    /// Retire `pair`, the most recently begun active pair.
    fn retire(self: *ActivePairs, pair: UnifyPair) void {
        const node = self.nodes.pop() orelse unreachable; // pair is the most recently begun active pair, so its node is on top
        std.debug.assert(node.pair.first == pair.first and node.pair.second == pair.second);
        if (node.next.get()) |next| {
            self.heads.getPtr(pair.first).?.* = next;
        } else {
            _ = self.heads.remove(pair.first);
        }
    }
};

/// The links a unification defers until every type it pushed onto the unify
/// stack has been processed. A merged callable or tag union is written when
/// its pair is processed instead, so no merge computed from a pair's contents
/// can be applied after a nested unification has changed those contents.
const UnifyFinishAction = union(enum) {
    none,
    link_rhs_to_lhs: struct {
        lhs: Type.TypeVarId,
        rhs: Type.TypeVarId,
    },
    link_var_to_root: struct {
        var_: Type.TypeVarId,
        target: Type.TypeVarId,
    },
    /// Root-slot relations defer joining tag types until payload lifts are known.
    merge_root_slot_tags: struct {
        lhs: Type.TypeVarId,
        rhs: Type.TypeVarId,
    },
    link_structural_to_lifted_named: struct {
        structural: Type.TypeVarId,
        named: Type.TypeVarId,
    },
};

const UnifyFrame = union(enum) {
    process: struct {
        lhs: Type.TypeVarId,
        rhs: Type.TypeVarId,
        structural_isolated: bool,
    },
    finish: struct {
        pair: UnifyPair,
        action: UnifyFinishAction,
        /// The pair's own `structural_isolated`, kept so a pair whose
        /// endpoint joined another class re-unifies under the same rules.
        structural_isolated: bool,
        /// `Solver.lift_count` when this pair began; a different count at
        /// its finish means a nominal lift lies at or below this pair.
        lifts_before: u32,
    },
    /// Relate generated-private evidence for one public/private pair.
    relate: struct {
        public: Type.TypeVarId,
        private: Type.TypeVarId,
    },
    /// Retire a public/private pair once everything it relates is related.
    relate_exit: UnifyPair,
};

/// A pair of spans whose element-wise unification is deferred until after the
/// enclosing merge has computed the span it writes into the store.
const DeferredSpanPair = struct {
    lhs: Type.Span,
    rhs: Type.Span,
};

/// Invocation-local work, collected only by tests or developer diagnostics.
pub const WorkCounters = struct {
    /// How many times the program's bodies were solved (`solveProgram`).
    body_solves: u64 = 0,
    functions: u64 = 0,
    expansions: u64 = 0,
    clones: u64 = 0,
    unify_pairs: u64 = 0,
    active_cycles: u64 = 0,
    erasure_queries: u64 = 0,
    erasure_cache_hits: u64 = 0,
    erasure_nodes: u64 = 0,
    exact_clone_queries: u64 = 0,
    exact_clone_hits: u64 = 0,
    arg_scope_queries: u64 = 0,
    arg_scope_hits: u64 = 0,
    arg_scope_walk_nodes: u64 = 0,
    compatibility_queries: u64 = 0,
    compatibility_pairs: u64 = 0,
    /// Revisited pairs within a query, from cycles or shared subgraphs.
    compatibility_cycles: u64 = 0,
    compatibility_hits: u64 = 0,
    compatibility_invalidations: u64 = 0,
    compatibility_peak_entries: u64 = 0,
    compatibility_peak_payload_bytes: u64 = 0,
    compatibility_walks: u64 = 0,
    compatibility_changed_nodes: u64 = 0,
    compatibility_invalidation_edges: u64 = 0,
    /// Input member counts of rows offered to merging.
    row_members: u64 = 0,
    lambda_members: u64 = 0,
    lambda_copies: u64 = 0,
    /// Members offered to final ordering, including already ordered spans.
    ordered_members: u64 = 0,
    /// Binding groups whose bodies the solve left unsolved, as first-order
    /// (design.md "First-Order Functions").
    bypassed_groups: u64 = 0,
    /// Binding groups given a nonempty scheme, and their scheme nodes.
    generic_groups: u64 = 0,
    scheme_nodes: u64 = 0,
    /// Groups kept monomorphic: for sharing an expression with another
    /// group's body, for holding a monomorphic root, and for a type or own
    /// lambda an older class holds.
    sharing_groups: u64 = 0,
    root_groups: u64 = 0,
    environment_groups: u64 = 0,
    /// References that instantiated a scheme, and the nodes they copied.
    instantiations: u64 = 0,
    instantiated_nodes: u64 = 0,
};

/// The order in which a solve visits function bodies.
pub const BodyOrder = enum {
    /// One binding group at a time, callee groups first: the pipeline's
    /// order.
    binding_groups,
    /// One binding group at a time, callee groups first, each group's
    /// functions in descending `FnId` order. Generalization needs only
    /// callee groups first, so this solves to the same classes; tests
    /// compare the two.
    binding_groups_reversed,
    /// Ascending `FnId`, without generalization: a monomorphic solve. Its
    /// classes are the ones a solve that never generalizes reaches.
    fn_ids,
};

/// Solve lambda-set relationships in a lifted Monotype program.
pub fn run(
    allocator: Allocator,
    lifted: Lifted.Program,
) Common.LowerError!Ast.Program {
    return runTimed(allocator, lifted, null);
}

/// `run`, visiting function bodies in `order`.
pub fn runInOrder(
    allocator: Allocator,
    lifted: Lifted.Program,
    order: BodyOrder,
) Common.LowerError!Ast.Program {
    return runWith(allocator, lifted, order, null);
}

/// Step durations of one solve, recorded only when a caller asks for
/// detailed timing.
pub const Timing = struct {
    std_io: std.Io,
    /// Finding the row-joined types (`RowJoins.joinedTypes`).
    row_joins_ns: u64 = 0,
    /// Setting up the solver.
    setup_ns: u64 = 0,
    /// The solve and its finishing passes.
    solve_ns: u64 = 0,

    fn now(self: *const Timing) i96 {
        return std.Io.Timestamp.now(self.std_io, .awake).nanoseconds;
    }

    fn lap(self: *const Timing, started: i96, total: *u64) i96 {
        const finished = self.now();
        total.* +|= @intCast(@max(0, finished - started));
        return finished;
    }
};

/// `run`, recording its step durations in `timing` when it is given.
pub fn runTimed(
    allocator: Allocator,
    lifted: Lifted.Program,
    timing: ?*Timing,
) Common.LowerError!Ast.Program {
    return runWith(allocator, lifted, .binding_groups, timing);
}

fn runWith(
    allocator: Allocator,
    lifted: Lifted.Program,
    order: BodyOrder,
    timing: ?*Timing,
) Common.LowerError!Ast.Program {
    // `Ast.Program.init` cannot fail and takes ownership of `lifted`, so
    // `program.deinit()` is the only cleanup a later error needs.
    var program = Ast.Program.init(allocator, lifted);
    errdefer program.deinit();
    try OwnCaptures.run(&program.lifted);
    var masks = try computeReachabilityMasks(allocator, program.lifted.view().types);
    var masks_owned = true;
    errdefer if (masks_owned) masks.deinit(allocator);
    program.binding_groups = try program.lifted.bindingGroupsClassified(allocator, .{
        .contains_callable = &masks.contains_callable,
        .contains_tag_row = &masks.contains_tag_row,
    });
    if (@import("builtin").mode == .debug) try verifyGroupOwnedLocals(allocator, &program.lifted, program.binding_groups);

    var counters: WorkCounters = .{};
    const counted = diagnostics.isSet(.lambda_solve_stats);
    masks_owned = false;
    var solver = try solveProgramWithMasks(allocator, &program, masks, order, if (counted) &counters else null, timing);
    defer solver.deinit();
    try Instances.discover(allocator, &program, solver.imageSource());
    if (counted) {
        var buffer: [2048]u8 = undefined;
        var out = std.Io.Writer.fixed(&buffer);
        out.print("lambda-solve roots={d} literal_roots={d} mono_types={d} solved_types={d}", .{
            solver.lifted.roots.len,       solver.lifted.literal_roots.len,
            solver.lifted.types.types.len, program.types.varCount(),
        }) catch unreachable; // the fixed counter record fits in 2048 bytes
        inline for (@typeInfo(WorkCounters).@"struct".field_names) |field| {
            out.print(" {s}={d}", .{ field, @field(counters, field) }) catch unreachable; // the fixed counter record fits in 2048 bytes
        }
        std.debug.print("{s}\n", .{out.buffered()});
    }

    return program;
}

/// Each local has one type, so only functions of one binding group may name
/// it: a later group relating it would relate a scheme node of the group that
/// generalized it (design.md "Lambda Set Generalization"). Lambda symbols are
/// checked when bodies are solved (`verifyDistinctFnSymbols`).
fn verifyGroupOwnedLocals(allocator: Allocator, lifted: *const Lifted.Program, groups: Lifted.BindingGroups) Allocator.Error!void {
    if (try lifted.localSharedAcrossGroups(allocator, groups)) |shared| {
        Common.invariantFmt("lifted functions {d} and {d} of different binding groups both name local {d}", .{
            @backingInt(shared.first),
            @backingInt(shared.second),
            @backingInt(shared.local),
        });
    }
}

/// The solver holding `program`'s finished solution, with `counters`
/// counting the work of the solve that produced it.
///
/// A callable-free type whose rows no row join can change (design.md "Row
/// Joins") solves to its Monotype's own rows wherever it occurs, so one clone
/// serves all of its occurrences. Which Monotypes a join can change is found
/// from the program's join edges before any body is solved
/// (`RowJoins.joinedTypes`, closed by `closeRowJoinedTypes`), and every body
/// is then solved once with each of those Monotypes cloned per occurrence.
fn solveProgram(allocator: Allocator, program: *Ast.Program, order: BodyOrder, counters: ?*WorkCounters, timing: ?*Timing) Common.LowerError!Solver {
    return try solveProgramWithMasks(allocator, program, try computeReachabilityMasks(allocator, program.lifted.view().types), order, counters, timing);
}

/// `solveProgram` with the program's `ReachabilityMasks`, which the solve
/// takes ownership of.
fn solveProgramWithMasks(allocator: Allocator, program: *Ast.Program, owned_masks: ReachabilityMasks, order: BodyOrder, counters: ?*WorkCounters, timing: ?*Timing) Common.LowerError!Solver {
    var step_started: i96 = if (timing) |active| active.now() else 0;
    var masks = owned_masks;
    var solver = init: {
        var row_joined = joined: {
            errdefer masks.deinit(allocator);
            var row_joined = try RowJoins.joinedTypes(allocator, &program.lifted);
            errdefer row_joined.deinit(allocator);
            try closeRowJoinedTypes(allocator, program, &masks.contains_tag_row, &row_joined);
            break :joined row_joined;
        };
        errdefer row_joined.deinit(allocator);
        if (timing) |active| step_started = active.lap(step_started, &active.row_joins_ns);
        var solver = try Solver.initWithMasks(allocator, program, masks);
        solver.setRowJoined(row_joined);
        break :init solver;
    };
    errdefer solver.deinit();
    solver.body_order = order;
    solver.generalizing = order != .fn_ids;
    solver.counters = counters;
    if (timing) |active| step_started = active.lap(step_started, &active.setup_ns);
    try solver.solve();
    if (timing) |active| _ = active.lap(step_started, &active.solve_ns);
    return solver;
}

/// Keep the row-bearing Monotypes of `found` (`RowJoins.joinedTypes`) and
/// close them over structurally equal Monotypes and over every type
/// containing one, giving the Monotypes whose rows a row join can change.
fn closeRowJoinedTypes(allocator: Allocator, program: *Ast.Program, contains_tag_row: *const std.DynamicBitSetUnmanaged, found: *std.DynamicBitSetUnmanaged) Common.LowerError!void {
    const lifted_types = &program.lifted.types;
    const view = lifted_types.view();
    // Only a row can change under a join; a row-free type is one clone
    // wherever it occurs whatever it meets.
    found.setIntersection(contains_tag_row.*);

    // A structurally equal Monotype under another id is the same type to
    // unification, so it joins exactly where this one does.
    var joined_digests = std.AutoHashMap(names.TypeDigest, void).init(allocator);
    defer joined_digests.deinit();
    var joined = found.iterator(.{});
    while (joined.next()) |index| {
        try joined_digests.put(lifted_types.equalityDigest(&program.lifted.names, @fromBackingInt(@intCast(index))), {});
    }
    var row_types = contains_tag_row.iterator(.{});
    while (row_types.next()) |index| {
        if (found.isSet(index)) continue;
        if (joined_digests.contains(lifted_types.equalityDigest(&program.lifted.names, @fromBackingInt(@intCast(index))))) found.set(index);
    }

    // One clone of a container is one clone of everything inside it.
    var parents = try ParentIndex.build(allocator, view);
    defer parents.deinit(allocator);
    try parents.markAncestors(allocator, found);
}

const Solver = struct {
    counters: ?*WorkCounters = null,
    erased_reachability: collections.DenseMapUnmanaged(Type.TypeVarId, void) = .empty,
    erased_reachability_epoch: u64 = 0,
    /// Scratch and completed proofs owned by the function being solved.
    /// Disjoint queries share certificates until this producer scope ends.
    exact_clone_proofs: ExactCloneProofs = .{},
    exact_clone_work: std.ArrayList(ExactClonePair) = .empty,
    exact_clone_pairs: std.AutoHashMapUnmanaged(ExactClonePair, void) = .empty,
    exact_clone_nodes: collections.DenseMapUnmanaged(MonoType.TypeId, Type.TypeVarId) = .empty,
    exact_clone_dependencies: std.ArrayList(ExactCloneProofs.Dependency) = .empty,
    compatibility_work: std.ArrayList(UnifyPair) = .empty,
    compatibility_visited: UnifyPairSet.Unmanaged = .empty,
    compatibility_proofs: CompatibilityProofs = .{},
    compatibility_dependencies: std.ArrayList(CompatibilityProofs.Dependency) = .empty,
    compatibility_entries: std.ArrayList(CompatibilityProofs.Entry) = .empty,

    allocator: Allocator,
    program: *Ast.Program,
    lifted: Lifted.ProgramView,
    local_tys: WriteFirstSlice(Type.TypeVarId),
    expr_tys: []Type.MaybeTypeVarId,
    pat_tys: []Type.MaybeTypeVarId,
    expr_done: std.DynamicBitSetUnmanaged,
    expr_stack: std.ArrayList(ExprFrame),
    generated_backing_pats: std.DynamicBitSetUnmanaged,
    loop_results: std.ArrayList(Type.TypeVarId),
    loop_params: std.ArrayList(Type.Span),
    join_points: std.ArrayList(ActiveJoinPoint),
    return_contexts: std.ArrayList(ReturnContext),
    /// Child types gathered for one expression's low-level binding; a use
    /// keeps its own suffix, from the length it found to the end.
    span_scratch: std.ArrayList(Type.TypeVarId) = .empty,
    active_unifications: ActivePairs,
    unify_stack: std.ArrayList(UnifyFrame),
    active_private_evidence_relations: ActivePairs,
    /// Per lifted Monotype: whether any `func` or `erased` node is reachable
    /// from it. Clones of callable-free types carry no unbound slots and no
    /// mutable lambda-set state, so one shared clone serves every use, and
    /// lazy-leaf walks skip callable-free leaves without materializing them.
    contains_callable: std.DynamicBitSetUnmanaged,
    /// Per lifted Monotype: whether a structural tag union is reachable from
    /// it. Rows join where values flow (design.md "Row Joins"), so a clone of
    /// such a type whose rows a join can change (`row_joined`) is mutable
    /// state of the uses it was made for, and every use materializes its own;
    /// sharing one clone would join every row of that Monotype across the
    /// program by type identity rather than by flow.
    contains_tag_row: std.DynamicBitSetUnmanaged,
    /// Per lifted Monotype: whether a row join can change a row reachable
    /// from it (`solveProgram`). A callable-free type holding a tag row is
    /// clone-invariant exactly when no row join can change it.
    row_joined: std.DynamicBitSetUnmanaged,
    /// Per binding group: whether this solve leaves its bodies unsolved
    /// (`bypassesGroup`, design.md "First-Order Functions").
    bypassed_groups: std.DynamicBitSetUnmanaged = .{},
    /// Finalization's clone of each lifted Monotype, shared by every
    /// untouched leaf of it.
    shared_clones: collections.DenseMap(MonoType.TypeId, Type.TypeVarId),
    /// The lifted Monotype each lazy leaf var was created for. A var keeps
    /// its entry after it expands or joins another class: a class holding
    /// such a var is an instance of that Monotype.
    leaf_origins: collections.DenseMap(Type.TypeVarId, MonoType.TypeId),
    /// One memo map per clone context: one instance of a cycle or the shared
    /// context, tying each
    /// occurrence of a Monotype in it to one var. A cycle's context is
    /// allocated when a leaf on that cycle first expands outside one.
    leaf_contexts: std.ArrayList(collections.DenseMap(MonoType.TypeId, Type.TypeVarId)),
    /// One map per lazily expanded named type that holds a tag row, from the
    /// Monotype of each positional component it created to that component's
    /// var. A named type's arguments are the types its backing was
    /// instantiated at, so a backing position of an argument's Monotype is
    /// that argument: a row joined through the backing is the argument's row
    /// too (design.md "Row Joins").
    arg_scopes: std.ArrayList(ArgumentScope),
    expansion_arg_reachability: collections.DenseMapUnmanaged(MonoType.TypeId, []MonoType.TypeId) = .empty,
    /// The argument scope a leaf created under a scoped expansion reads its
    /// positional components from.
    leaf_arg_scopes: collections.DenseMap(Type.TypeVarId, u32),
    /// Per lifted Monotype: whether a cycle is reachable from it.
    reaches_cycle: std.DynamicBitSetUnmanaged,
    /// Per lifted Monotype: the cycle it lies on, if any.
    /// One clone context instantiates one cycle: a leaf joins its parent's
    /// context only when both lie on the same cycle (`TypeCloner.existingClone`).
    cycle_components: []collections.OptionalU32,
    /// Pools for the short-lived maps the solver creates per work item (clone
    /// memos, visited sets). Their sparse chunks span the large type ID
    /// domains, so per-item fresh maps would spend most of their time
    /// allocating and zeroing chunks; pooled maps keep chunks across uses.
    solved_set_pool: collections.DenseMapPool(Type.TypeVarId, void),
    solved_position_pool: collections.DenseMapPool(Type.TypeVarId, u32),
    /// Tag positions by name per stored tag row, keyed by the row's start.
    /// Rows are immutable once stored, so an index stays valid for the
    /// solver's lifetime and a row unified against many small rows is
    /// indexed once.
    tag_row_indexes: collections.DenseMapUnmanaged(u32, TagRowIndex),
    tag_row_index_entries: std.ArrayList(TagRowIndex.Entry) = .empty,
    /// Member positions by lambda per stored lambda set (`lambdaSetIndex`).
    lambda_set_indexes: collections.DenseMapUnmanaged(u32, LambdaSetIndex),
    /// Field positions by name per stored record row, keyed by the row's
    /// start, so a record's fields each resolve in logarithmic time.
    record_row_indexes: collections.DenseMapUnmanaged(u32, RecordRowIndex),
    record_row_index_entries: std.ArrayList(RecordRowIndex.Entry) = .empty,
    /// Scratch for one merge at a time. A merge never begins another, so
    /// each is cleared when its merge starts.
    merge_tags: std.ArrayList(Type.Tag) = .empty,
    /// Which right-row tags a merge has paired with a left tag.
    merge_right_paired: std.DynamicBitSetUnmanaged = .{},
    merge_members: std.ArrayList(Type.FnMember) = .empty,
    /// Shared-tag payload spans a merge collects for its caller to unify; a
    /// use keeps its own suffix, from the length it found to the end.
    payload_pairs: std.ArrayList(DeferredSpanPair) = .empty,
    /// The clone context every callable-free lazy leaf expands in. A
    /// callable-free Monotype has no lambda-set state to solve, so all of its
    /// uses can read one clone; giving each use its own would make every
    /// meeting of two uses unify the whole type again.
    shared_leaf_context: ?u32,
    /// The first entry in `program.types.boxes` the next finished binding
    /// group scans: every box written before it was scanned when an earlier
    /// group finished.
    group_erasure_box_start: usize = 0,
    body_order: BodyOrder = .binding_groups,
    /// Whether finished binding groups are generalized: only when bodies
    /// are solved group by group, callee groups first, and not for the
    /// row-join analysis.
    generalizing: bool = false,
    /// The binding group being solved and the function whose body is.
    current_group: ?u32 = null,
    current_fn: Lifted.FnId = undefined,
    /// Per lifted function: whether it is a monomorphic root (a root, a
    /// literal root, a layout request's function, or hosted), whose group
    /// is never generalized.
    mono_root_fns: std.DynamicBitSetUnmanaged = .{},
    /// The first instantiation row made while the current binding group is
    /// solved.
    group_first_row: usize = 0,
    /// Whether `finishSolve` has given every erased callable its final
    /// digest, and every member set its lambda-symbol order: an image expanded
    /// from then on must arrive that way.
    digests_final: bool = false,
    members_ordered: bool = false,
    /// The generalized groups nothing instantiated, whose delayed images
    /// instance discovery expands in place.
    opened_groups: std.DynamicBitSetUnmanaged = .{},
    /// Whether instance discovery is reading images: an image it expands
    /// names a body type read through the rest of a chain by a delayed read
    /// (`delayedRead`).
    discovering: bool = false,
    /// The delayed reads made since instance discovery last consumed them.
    delayed_reads: std.ArrayList(Instances.DelayedRead) = .empty,
    /// Scratch for chain composition.
    chain_scratch: std.ArrayList(Type.InstId) = .empty,
    /// Generalization scratch: the families whose images the scheme walk
    /// has pushed.
    gen_families: collections.DenseMapUnmanaged(Type.InstId, void) = .empty,
    /// Generalization scratch.
    gen_env: collections.DenseMapUnmanaged(Type.TypeVarId, void) = .empty,
    gen_index: collections.DenseMapUnmanaged(Type.TypeVarId, u32) = .empty,
    gen_nodes: std.ArrayList(Type.TypeVarId) = .empty,
    gen_seed: std.ArrayList(bool) = .empty,
    gen_edges: std.ArrayList([2]u32) = .empty,
    gen_stack: std.ArrayList(Type.TypeVarId) = .empty,
    gen_children: std.ArrayList(Type.TypeVarId) = .empty,
    /// The one type every read of a declared compile-time root shares at a
    /// Monotype type other than the root's own, so each such type unifies
    /// with the root's return once however many reads name it.
    comptime_read_tys: std.AutoHashMapUnmanaged(ComptimeReadKey, Type.TypeVarId) = .empty,
    /// Nominal lifts unification has met: a structural type unified with a
    /// nominal whose inspectable backing it matches.
    lift_count: u32 = 0,
    /// Set while a root-slot read unifies with its root's return. A lifted
    /// pair, and every pair containing one, then unifies its components
    /// without joining the two types, so the root keeps the type it owns.
    preserving_lifted_roots: bool = false,
    mono_set_pool: collections.DenseMapPool(MonoType.TypeId, void),
    /// Uninhabitedness of lifted Monotypes whose proof never stopped at a
    /// type already on the walk's path. Such a result is a pure function of
    /// the immutable Monotype, independent of where the walk began.
    mono_uninhabited: collections.DenseMap(MonoType.TypeId, bool),
    /// Path stops seen by the Monotype uninhabitedness walk currently
    /// running; a result is recorded only when its subtree added none.
    mono_uninhabited_path_stops: u32 = 0,
    /// Proven-uninhabited answers for solved variables, valid while the type
    /// store's mutation epoch is unchanged. Answers that depended on a cycle
    /// being cut are provisional and never stored.
    uninhabited_memo: collections.DenseMap(Type.TypeVarId, UninhabitedAnswer),
    /// Types on the current uninhabitedness walk's path, indexed by id.
    uninhabited_path: std.DynamicBitSetUnmanaged = .{},
    mono_uninhabited_path: std.DynamicBitSetUnmanaged = .{},
    clone_map_pool: collections.DenseMapPool(MonoType.TypeId, Type.TypeVarId),
    /// Frame stacks no clone is running on and the lists a finished clone
    /// build leaves behind, kept for their capacity across clones. Each
    /// clone takes its own stack, since a step can begin another clone.
    spare_clone_stacks: std.ArrayList(std.ArrayList(TypeCloner.CloneFrame)) = .empty,
    spare_clone_lists: std.ArrayList(TypeCloner.CloneLists) = .empty,
    /// Stacks the uninhabitedness scans run on, kept between scans.
    solved_uninhabited_scratch: SolvedUninhabitedScan.Eval.Scratch = .{},
    solved_entry_marks: std.ArrayList(SolvedUninhabitedScan.EntryMark) = .empty,
    mono_uninhabited_scratch: MonoUninhabitedScan.Eval.Scratch = .{},
    mono_entry_stops: std.ArrayList(u32) = .empty,

    fn countWork(self: *Solver, comptime field: std.meta.FieldEnum(WorkCounters), amount: usize) void {
        if (comptime @import("builtin").is_test or diagnostics.available) {
            if (self.counters) |counters| @field(counters, @tagName(field)) += amount;
        }
    }

    const FunctionShape = struct {
        args: Type.Span,
        callable: Type.TypeVarId,
        ret: Type.TypeVarId,
    };

    const ReturnContext = struct {
        mono_ret: MonoType.TypeId,
        solved_ret: Type.TypeVarId,
    };

    const ActiveJoinPoint = struct {
        id: Lifted.JoinPointId,
        params: Type.Span,
    };

    fn init(allocator: Allocator, program: *Ast.Program) Allocator.Error!Solver {
        return try initWithMasks(allocator, program, try computeReachabilityMasks(allocator, program.lifted.view().types));
    }

    /// A solver of `program`, taking ownership of `owned_masks`, the
    /// program's `ReachabilityMasks`, even when it fails.
    fn initWithMasks(allocator: Allocator, program: *Ast.Program, owned_masks: ReachabilityMasks) Allocator.Error!Solver {
        var masks = owned_masks;
        errdefer masks.deinit(allocator);
        const lifted = program.lifted.view();

        // `solveBodies` types every local before anything reads one.
        var local_tys = try WriteFirstSlice(Type.TypeVarId).init(allocator, lifted.locals.len);
        errdefer local_tys.deinit(allocator);

        // Read before written and scanned in full by `finishSolve`, so
        // both columns start cleared to absent (zero).
        const expr_tys = try allocator.alloc(Type.MaybeTypeVarId, lifted.exprs.len);
        errdefer allocator.free(expr_tys);
        @memset(expr_tys, .none);

        var expr_done = try std.DynamicBitSetUnmanaged.initEmpty(allocator, lifted.exprs.len);
        errdefer expr_done.deinit(allocator);

        const pat_tys = try allocator.alloc(Type.MaybeTypeVarId, lifted.pats.len);
        errdefer allocator.free(pat_tys);
        @memset(pat_tys, .none);

        var generated_backing_pats = try std.DynamicBitSetUnmanaged.initEmpty(allocator, lifted.pats.len);
        errdefer generated_backing_pats.deinit(allocator);

        const row_joined = try std.DynamicBitSetUnmanaged.initEmpty(allocator, lifted.types.types.len);

        return .{
            .allocator = allocator,
            .program = program,
            .lifted = lifted,
            .local_tys = local_tys,
            .expr_tys = expr_tys,
            .pat_tys = pat_tys,
            .expr_done = expr_done,
            .expr_stack = .empty,
            .generated_backing_pats = generated_backing_pats,
            .loop_results = .empty,
            .loop_params = .empty,
            .join_points = .empty,
            .return_contexts = .empty,
            .active_unifications = .{},
            .unify_stack = .empty,
            .active_private_evidence_relations = .{},
            .contains_callable = masks.contains_callable,
            .contains_tag_row = masks.contains_tag_row,
            .row_joined = row_joined,
            .shared_clones = collections.DenseMap(MonoType.TypeId, Type.TypeVarId).init(allocator),
            .leaf_origins = collections.DenseMap(Type.TypeVarId, MonoType.TypeId).init(allocator),
            .leaf_contexts = .empty,
            .arg_scopes = .empty,
            .leaf_arg_scopes = collections.DenseMap(Type.TypeVarId, u32).init(allocator),
            .reaches_cycle = masks.reaches_cycle,
            .cycle_components = masks.cycle_components,
            .solved_set_pool = collections.DenseMapPool(Type.TypeVarId, void).init(allocator),
            .solved_position_pool = collections.DenseMapPool(Type.TypeVarId, u32).init(allocator),
            .tag_row_indexes = .empty,
            .lambda_set_indexes = .empty,
            .record_row_indexes = .empty,
            .shared_leaf_context = null,
            .mono_set_pool = collections.DenseMapPool(MonoType.TypeId, void).init(allocator),
            .mono_uninhabited = collections.DenseMap(MonoType.TypeId, bool).init(allocator),
            .uninhabited_memo = collections.DenseMap(Type.TypeVarId, UninhabitedAnswer).init(allocator),
            .clone_map_pool = collections.DenseMapPool(MonoType.TypeId, Type.TypeVarId).init(allocator),
        };
    }

    fn deinit(self: *Solver) void {
        self.mono_root_fns.deinit(self.allocator);
        self.chain_scratch.deinit(self.allocator);
        self.delayed_reads.deinit(self.allocator);
        self.opened_groups.deinit(self.allocator);
        self.gen_families.deinit(self.allocator);
        self.gen_env.deinit(self.allocator);
        self.gen_index.deinit(self.allocator);
        self.gen_nodes.deinit(self.allocator);
        self.gen_seed.deinit(self.allocator);
        self.gen_edges.deinit(self.allocator);
        self.gen_stack.deinit(self.allocator);
        self.gen_children.deinit(self.allocator);
        self.erased_reachability.deinit(self.allocator);
        self.exact_clone_proofs.deinit(self.allocator);
        self.exact_clone_work.deinit(self.allocator);
        self.exact_clone_pairs.deinit(self.allocator);
        self.exact_clone_nodes.deinit(self.allocator);
        self.exact_clone_dependencies.deinit(self.allocator);
        self.compatibility_work.deinit(self.allocator);
        self.compatibility_visited.deinit(self.allocator);
        self.compatibility_proofs.deinit(self.allocator);
        self.compatibility_dependencies.deinit(self.allocator);
        self.compatibility_entries.deinit(self.allocator);
        self.tag_row_indexes.deinit(self.allocator);
        self.tag_row_index_entries.deinit(self.allocator);
        var set_indexes = self.lambda_set_indexes.valueIterator();
        while (set_indexes.next()) |set_index| set_index.by_lambda.deinit(self.allocator);
        self.lambda_set_indexes.deinit(self.allocator);
        self.record_row_indexes.deinit(self.allocator);
        self.record_row_index_entries.deinit(self.allocator);
        self.merge_tags.deinit(self.allocator);
        self.merge_right_paired.deinit(self.allocator);
        self.merge_members.deinit(self.allocator);
        self.payload_pairs.deinit(self.allocator);
        self.clone_map_pool.deinit();
        for (self.spare_clone_stacks.items) |*stack| stack.deinit(self.allocator);
        self.spare_clone_stacks.deinit(self.allocator);
        for (self.spare_clone_lists.items) |*lists| lists.deinit(self.allocator);
        self.spare_clone_lists.deinit(self.allocator);
        self.solved_uninhabited_scratch.deinit(self.allocator);
        self.solved_entry_marks.deinit(self.allocator);
        self.mono_uninhabited_scratch.deinit(self.allocator);
        self.mono_entry_stops.deinit(self.allocator);
        self.mono_set_pool.deinit();
        self.mono_uninhabited.deinit();
        self.uninhabited_memo.deinit();
        self.uninhabited_path.deinit(self.allocator);
        self.mono_uninhabited_path.deinit(self.allocator);
        self.solved_position_pool.deinit();
        self.solved_set_pool.deinit();
        for (self.leaf_contexts.items) |*ctx| ctx.deinit();
        self.leaf_contexts.deinit(self.allocator);
        for (self.arg_scopes.items) |*scope| scope.deinit();
        self.arg_scopes.deinit(self.allocator);
        var reachability = self.expansion_arg_reachability.valueIterator();
        while (reachability.next()) |ids| self.allocator.free(ids.*);
        self.expansion_arg_reachability.deinit(self.allocator);
        self.leaf_arg_scopes.deinit();
        self.allocator.free(self.cycle_components);
        self.reaches_cycle.deinit(self.allocator);
        self.shared_clones.deinit();
        self.leaf_origins.deinit();
        self.bypassed_groups.deinit(self.allocator);
        self.row_joined.deinit(self.allocator);
        self.contains_tag_row.deinit(self.allocator);
        self.contains_callable.deinit(self.allocator);
        self.comptime_read_tys.deinit(self.allocator);
        self.active_private_evidence_relations.deinit(self.allocator);
        self.unify_stack.deinit(self.allocator);
        self.active_unifications.deinit(self.allocator);
        self.return_contexts.deinit(self.allocator);
        self.span_scratch.deinit(self.allocator);
        self.join_points.deinit(self.allocator);
        self.loop_params.deinit(self.allocator);
        self.loop_results.deinit(self.allocator);
        self.generated_backing_pats.deinit(self.allocator);
        self.expr_stack.deinit(self.allocator);
        self.expr_done.deinit(self.allocator);
        self.allocator.free(self.pat_tys);
        self.allocator.free(self.expr_tys);
        self.local_tys.deinit(self.allocator);
    }

    /// Take ownership of the Monotypes whose rows a row join can change.
    fn setRowJoined(self: *Solver, row_joined: std.DynamicBitSetUnmanaged) void {
        self.row_joined.deinit(self.allocator);
        self.row_joined = row_joined;
    }

    fn solve(self: *Solver) Allocator.Error!void {
        try self.solveBodies();
        try self.finishSolve();
    }

    /// Relate every function's signature and body.
    fn solveBodies(self: *Solver) Allocator.Error!void {
        if (@import("builtin").mode == .debug) try self.verifyDistinctFnSymbols();

        for (self.lifted.locals, 0..) |local, index| {
            self.local_tys.set(index, try self.lowerTypeFresh(local.ty));
        }

        try self.program.fn_tys.ensureTotalCapacity(self.allocator, self.lifted.fns.len);
        try self.program.defs.ensureTotalCapacity(self.allocator, self.lifted.fns.len);
        try self.initPolymorphism();

        for (self.lifted.fns, 0..) |fn_, fn_index| {
            const fn_ty = try self.functionType(fn_, Ast.Polymorphism.identity(self.program.poly.fn_groups.items[fn_index]));
            try self.program.fn_tys.append(self.allocator, fn_ty);
            try self.program.defs.append(self.allocator, .{
                .symbol = fn_.symbol,
                .ty = fn_ty,
                .body = switch (fn_.body) {
                    .roc => |body| .{ .roc = body },
                    .hosted => .hosted,
                },
            });
        }

        self.countWork(.body_solves, 1);
        self.countWork(.functions, self.lifted.fns.len);
        const groups = self.program.binding_groups;
        if (groups.fns.len != self.lifted.fns.len) Common.invariant("Lambda Solved binding groups did not cover every lifted function");
        try self.findBypassedGroups();
        if (self.body_order == .fn_ids) {
            for (self.lifted.fns, 0..) |fn_, index| {
                if (self.bypassed_groups.isSet(self.program.poly.fn_groups.items[index])) continue;
                try self.solveFn(@fromBackingInt(@intCast(@as(u32, @intCast(index)))), fn_);
            }
            try self.finishBindingGroup(groups.fns);
            return;
        }
        for (0..groups.count()) |group_index| {
            const group = groups.group(group_index);
            self.beginGroup(@intCast(group_index));
            if (self.generalizing) try self.claimFunctionTypes(@intCast(group_index), group);
            if (self.bypassed_groups.isSet(group_index)) {
                // Solving would relate only types that are one shared clone
                // wherever they occur, and give the group an empty scheme;
                // finalization types its bodies (`finishSolve`).
                try self.finishBindingGroup(group);
                continue;
            }
            if (self.body_order == .binding_groups_reversed) {
                var index = group.len;
                while (index > 0) {
                    index -= 1;
                    try self.solveFn(group[index], self.lifted.fns[@backingInt(group[index])]);
                }
            } else for (group) |fn_id| try self.solveFn(fn_id, self.lifted.fns[@backingInt(fn_id)]);
            // Expansion creates types the group's erasure must see.
            if (self.generalizing) try self.prepareGroupSignatures(group);
            try self.finishBindingGroup(group);
            if (self.generalizing) try self.generalizeGroup(@intCast(group_index), group);
        }
        self.current_group = null;
        self.program.types.escape_watch = null;
    }

    /// Decide which binding groups this solve leaves unsolved
    /// (`bypassesGroup`).
    fn findBypassedGroups(self: *Solver) Allocator.Error!void {
        const groups = self.program.binding_groups;
        self.bypassed_groups.deinit(self.allocator);
        self.bypassed_groups = try std.DynamicBitSetUnmanaged.initEmpty(self.allocator, groups.count());
        // Groups taken without `TypeClasses` classify no function.
        if (groups.first_order.bit_length == 0) return;
        for (0..groups.count()) |group_index| {
            if (!self.bypassesGroup(groups.group(group_index))) continue;
            self.bypassed_groups.set(group_index);
            self.countWork(.bypassed_groups, 1);
        }
    }

    /// Whether solving the group of `fns` cannot change any type and gives
    /// it an empty scheme, so its bodies need no solving (design.md
    /// "First-Order Functions"). Each function must be first-order: no
    /// function type in any of its types, so no lambda set, and no `fn_ref`
    /// naming it, so its own lambda set is never read. Every type it has
    /// must also be one shared clone wherever it occurs, which it is when it
    /// holds no tag row a join can change; the row-joined Monotypes are
    /// known before any body is solved (`RowJoins`).
    fn bypassesGroup(self: *Solver, fns: []const Lifted.FnId) bool {
        const groups = self.program.binding_groups;
        for (fns) |fn_id| {
            const raw = @backingInt(fn_id);
            if (!groups.first_order.isSet(raw)) return false;
            if (groups.row_free.isSet(raw)) continue;
            if (self.fnReachesRowJoined(fn_id)) return false;
        }
        return true;
    }

    /// Whether a row-joined Monotype is a type of function `fn_id`: of an
    /// argument, a capture slot, its result, or an expression of its body,
    /// as the walk that found the binding groups recorded them
    /// (`Lifted.BindingGroups.rowTypes`). Row joins mark every Monotype
    /// containing a joined one, so a local or pattern of such a type is the
    /// type of an expression that reads or produces it.
    fn fnReachesRowJoined(self: *Solver, fn_id: Lifted.FnId) bool {
        for (self.program.binding_groups.rowTypes(fn_id)) |ty| {
            if (self.row_joined.isSet(@backingInt(ty))) return true;
        }
        return false;
    }

    /// Apply the erasure requirements a binding group's own types carry once
    /// its bodies are solved: the signatures of its hosted functions, and every
    /// callable a `Box` holds for the boxes written or materialized since the
    /// previous group finished (including pre-allocated leaves and images
    /// expanded in place; for the first group, registration's types too).
    ///
    /// A later group can still bring new callables under one of these
    /// boundaries: a row join adds tags (and their payloads) to a row the
    /// boundary reaches, and a merge adds members (and their captures) to an
    /// erased callable. `finishSolve` therefore walks every boundary again
    /// once all groups are solved, and gives each erased callable the digest
    /// of its function type at the solved rows (`refreshErasedSourceDigests`).
    /// Erasure only grows, so those walks erase exactly what a single walk
    /// after solving would.
    fn finishBindingGroup(self: *Solver, group: []const Lifted.FnId) Allocator.Error!void {
        for (group) |fn_id| {
            if (self.lifted.fns[@backingInt(fn_id)].body == .hosted) {
                try self.markErasedCallablesAtFunctionBoundary(self.program.fn_tys.items[@backingInt(fn_id)]);
            }
        }
        try self.eraseCallablesHeldByBoxes(self.group_erasure_box_start);
        self.group_erasure_box_start = self.program.types.boxes.items.len;
    }

    // Lambda set generalization (design.md "Lambda Set Generalization").

    /// Number the binding groups, give each its identity instantiation, and
    /// find the monomorphic roots.
    fn initPolymorphism(self: *Solver) Allocator.Error!void {
        const poly = &self.program.poly;
        const groups = self.program.binding_groups;
        try poly.fn_groups.resize(self.allocator, self.lifted.fns.len);
        for (0..groups.count()) |group_index| {
            for (groups.group(group_index)) |fn_id| poly.fn_groups.items[@backingInt(fn_id)] = @intCast(group_index);
        }
        try poly.schemes.appendNTimes(self.allocator, .{}, groups.count());
        try poly.instantiations.ensureTotalCapacity(self.allocator, groups.count());
        for (0..groups.count()) |group_index| {
            const identity = Ast.Polymorphism.identity(@intCast(group_index));
            poly.instantiations.appendAssumeCapacity(.{
                .group = @intCast(group_index),
                .context = null,
                .head = identity,
                .len = 0,
                .family = identity,
                .home = @intCast(group_index),
            });
        }
        try poly.scheme_positions.appendNTimes(self.allocator, .empty, groups.count());

        self.mono_root_fns = try std.DynamicBitSetUnmanaged.initEmpty(self.allocator, self.lifted.fns.len);
        for (self.lifted.roots) |root| self.mono_root_fns.set(@backingInt(root.fn_id));
        for (self.lifted.literal_roots) |root| self.mono_root_fns.set(@backingInt(root.fn_id));
        for (self.lifted.layout_requests) |request| if (request.fn_id) |fn_id| self.mono_root_fns.set(@backingInt(fn_id));
        for (self.lifted.fns, 0..) |fn_, index| if (fn_.body == .hosted) self.mono_root_fns.set(index);
    }

    fn groupOwner(group: u32) Type.Owner {
        return Type.first_group_owner + group;
    }

    /// Every type created from here on belongs to `group`, and a link that
    /// joins a class it owns to an older class is recorded.
    fn beginGroup(self: *Solver, group: u32) void {
        self.current_group = group;
        self.group_first_row = self.program.poly.instantiations.items.len;
        self.program.types.current_owner = groupOwner(group);
        if (self.generalizing) {
            self.program.types.escape_watch = groupOwner(group);
            self.program.types.escapes.clearRetainingCapacity();
        }
    }

    /// Give `group` every class its functions' registered types reach that
    /// no group owns yet: a function's type, and through its own lambda set
    /// its capture slots, belong to the function's group. Every later group
    /// relates them as part of its environment, whether or not this group's
    /// solving relates them first. A leaf is claimed unexpanded, so its parts
    /// belong to this group whichever group expands it.
    fn claimFunctionTypes(self: *Solver, group: u32, fns: []const Lifted.FnId) Allocator.Error!void {
        const types = &self.program.types;
        const owner = groupOwner(group);
        self.gen_stack.clearRetainingCapacity();
        self.gen_families.clearRetainingCapacity();
        for (fns) |fn_id| try self.gen_stack.append(self.allocator, self.program.fn_tys.items[@backingInt(fn_id)]);
        while (self.gen_stack.pop()) |next| {
            const root = types.rootCompressed(next);
            if (types.owners.items[@backingInt(root)] != Type.unowned) continue;
            types.owners.items[@backingInt(root)] = owner;
            self.gen_children.clearRetainingCapacity();
            try self.appendGeneralizationChildren(root, .made_images);
            try self.gen_stack.appendSlice(self.allocator, self.gen_children.items);
        }
    }

    /// The type a reference expression gives the function it names: the
    /// function's own type for a function of a monomorphic group or of the
    /// group being solved, and otherwise its image in the reference's
    /// instantiation.
    fn referenceFnType(self: *Solver, expr_id: Lifted.ExprId, fn_id: Lifted.FnId) Allocator.Error!Type.TypeVarId {
        const ty = try self.referenceVarType(expr_id, fn_id, self.program.fn_tys.items[@backingInt(fn_id)]);
        // A function reference's value is the function, so a delayed image
        // of the function's type is an instance of the reference's own
        // Monotype: an untouched leaf of that Monotype joins it without
        // either expanding (`canLinkUntouchedLeafToInstance`).
        const expr = self.lifted.exprs[@backingInt(expr_id)];
        if (expr.data == .fn_ref and self.program.types.get(ty) == .image and !self.leaf_origins.contains(ty)) {
            try self.leaf_origins.put(ty, expr.ty);
        }
        return ty;
    }

    /// `ty`, a type of the function `fn_id`'s group, as the reference
    /// `expr_id` sees it.
    fn referenceVarType(self: *Solver, expr_id: Lifted.ExprId, fn_id: Lifted.FnId, ty: Type.TypeVarId) Allocator.Error!Type.TypeVarId {
        const group = self.program.poly.fn_groups.items[@backingInt(fn_id)];
        const scheme = self.program.poly.schemes.items[group];
        if (!scheme.isGeneric() or self.current_group == group) return ty;
        const inst = try self.instantiation(expr_id, group);
        return try self.imageUnder(ty, inst);
    }

    /// The instantiation of the generalized `group` at the reference
    /// `expr_id`, made the first time the reference is solved.
    fn instantiation(self: *Solver, expr_id: Lifted.ExprId, group: u32) Allocator.Error!Type.InstId {
        const poly = &self.program.poly;
        const entry = try poly.expr_insts.getOrPut(self.allocator, expr_id);
        if (entry.found_existing) return entry.value_ptr.*;
        errdefer _ = poly.expr_insts.remove(expr_id);
        const inst = try self.instantiate(group);
        entry.value_ptr.* = inst;
        return inst;
    }

    /// A new base instantiation of `group`. It copies nothing: each scheme
    /// node's image is made when something first reads it (`imageUnder`),
    /// and expanded when something first reads its shape (`expandImage`).
    fn instantiate(self: *Solver, group: u32) Allocator.Error!Type.InstId {
        const poly = &self.program.poly;
        const inst: Type.InstId = @fromBackingInt(std.math.cast(u32, poly.instantiations.items.len) orelse return error.OutOfMemory);
        try poly.instantiations.append(self.allocator, .{
            .group = group,
            .context = self.current_fn,
            .head = inst,
            .len = 1,
            .family = inst,
            .home = self.current_group orelse poly.fn_groups.items[@backingInt(self.current_fn)],
        });
        self.countWork(.instantiations, 1);
        return inst;
    }

    /// The chain reading the base instantiation `head` through `outer`.
    fn consChain(self: *Solver, head: Type.InstId, outer: Type.InstId) Allocator.Error!Type.InstId {
        const poly = &self.program.poly;
        const entry = try poly.chains.getOrPut(self.allocator, Ast.Polymorphism.pairKey(@backingInt(head), @backingInt(outer)));
        if (entry.found_existing) return entry.value_ptr.*;
        errdefer _ = poly.chains.remove(Ast.Polymorphism.pairKey(@backingInt(head), @backingInt(outer)));
        const head_row = poly.row(head);
        const outer_row = poly.row(outer);
        const chain: Type.InstId = @fromBackingInt(std.math.cast(u32, poly.instantiations.items.len) orelse return error.OutOfMemory);
        const family_rows = poly.row(outer_row.family).family_rows;
        try poly.instantiations.append(self.allocator, .{
            .group = head_row.group,
            .context = outer_row.context,
            .head = head,
            .outer = .some(@backingInt(outer)),
            .len = outer_row.len + 1,
            .family = outer_row.family,
            .home = outer_row.home,
            .next_in_family = family_rows,
        });
        poly.instantiations.items[@backingInt(outer_row.family)].family_rows = @backingInt(chain) + 1;
        entry.value_ptr.* = chain;
        return chain;
    }

    /// The chain holding `inner`'s bases and then `outer`'s: `inner`, an
    /// instantiation living in the types of the group `outer` instantiates,
    /// read through `outer`.
    fn composeChains(self: *Solver, inner: Type.InstId, outer: Type.InstId) Allocator.Error!Type.InstId {
        const poly = &self.program.poly;
        const base = self.chain_scratch.items.len;
        defer self.chain_scratch.shrinkRetainingCapacity(base);
        var current: ?Type.InstId = inner;
        while (current) |next| {
            try self.chain_scratch.append(self.allocator, poly.row(next).head);
            current = poly.outer(next);
        }
        var chain = outer;
        var index = self.chain_scratch.items.len;
        while (index > base) {
            index -= 1;
            chain = try self.consChain(self.chain_scratch.items[index], chain);
        }
        return chain;
    }

    /// The type `ty`, a type of the group `inst` instantiates, read through
    /// `inst`: `ty` itself when it is outside that group's scheme, and
    /// otherwise its image. An image not yet expanded in that group's types
    /// is read through the longer chain, so no reading expands it there. A
    /// proper prefix of the chain under which the node's image was expanded
    /// or related in a generalized group's types is that group's own node
    /// for it, so the rest of the chain reads that node instead.
    pub fn imageUnder(self: *Solver, ty: Type.TypeVarId, inst: Type.InstId) Allocator.Error!Type.TypeVarId {
        var unread: ?Type.InstId = null;
        const result = try self.imageUnderUnread(ty, inst, &unread);
        if (!self.discovering) return result;
        const rest = unread orelse return result;
        // A type outside the scheme of the group `inst` itself instantiates
        // is one every instance of that group shares.
        if (rest == inst) return result;
        if (!self.program.instances.readsUnderInstance(self.program.poly.row(rest).group, result)) return result;
        return try self.delayedRead(result, rest);
    }

    /// The var standing for `ty`, a body type of the group `rest`
    /// instantiates that each of that group's instances reads under its own
    /// environment, read under the instance `rest` is assigned. A type
    /// variable names no instance, so content that instance discovery
    /// expands names such a type by this var, and discovery resolves the var
    /// to the type under that instance (`Instances.DelayedRead`). Solving
    /// never meets one: a chain reaches a body type outside every scheme
    /// only through the bodies discovery reads under their instances.
    fn delayedRead(self: *Solver, ty: Type.TypeVarId, rest: Type.InstId) Allocator.Error!Type.TypeVarId {
        const poly = &self.program.poly;
        const types = &self.program.types;
        const key = Ast.Polymorphism.pairKey(@backingInt(rest), @backingInt(ty));
        if (poly.images.get(key)) |existing| return existing;
        try poly.images.ensureUnusedCapacity(self.allocator, 1);
        try self.delayed_reads.ensureUnusedCapacity(self.allocator, 1);
        const image = try types.add(.{ .image = .{ .inst = rest, .node = ty } });
        types.owners.items[@backingInt(image)] = groupOwner(poly.row(rest).home);
        poly.images.putAssumeCapacity(key, image);
        self.delayed_reads.appendAssumeCapacity(.{ .image = image, .ty = ty, .rest = rest });
        return image;
    }

    /// `imageUnder`, also giving the part of `inst` the result was not read
    /// through: when the result is a type outside the scheme of the group
    /// that part instantiates, it is a type of that group's own, which a
    /// reader reads under that part's instance. Null for an image.
    pub fn imageUnderUnread(self: *Solver, ty: Type.TypeVarId, inst: Type.InstId, unread: *?Type.InstId) Allocator.Error!Type.TypeVarId {
        const poly = &self.program.poly;
        const types = &self.program.types;
        var current_ty = ty;
        var current_inst = inst;
        unread.* = null;
        while (true) {
            const group = poly.row(current_inst).group;
            const root = types.rootCompressed(current_ty);
            var node = root;
            var chain = current_inst;
            switch (types.get(root)) {
                .image => |image| {
                    if (poly.row(image.inst).home != group) {
                        unread.* = current_inst;
                        return root;
                    }
                    node = image.node;
                    chain = try self.composeChains(image.inst, current_inst);
                },
                .link => Common.invariant("Lambda Solved root returned a link"),
                .unbound, .primitive, .named, .record, .tuple, .tag_union, .list, .box, .func, .lambda_set, .erased, .zst, .hole, .mono => {
                    if (!poly.scheme_positions.items[group].contains(root)) {
                        unread.* = current_inst;
                        return root;
                    }
                },
            }
            if (poly.relatedPrefix(node, chain)) |related| {
                current_ty = related.image;
                current_inst = related.rest;
                continue;
            }
            const key = Ast.Polymorphism.pairKey(@backingInt(chain), @backingInt(node));
            if (poly.images.get(key)) |existing| return existing;
            try poly.images.ensureUnusedCapacity(self.allocator, 1);
            try poly.entries.ensureUnusedCapacity(self.allocator, 1);
            // A scheme leaf stands for a fresh clone of its Monotype that
            // nothing else references (`leafStandsAlone`), so its image is
            // another such leaf.
            const image = if (types.get(node) == .mono)
                try self.monoLeaf(types.get(node).mono.id)
            else
                try types.add(.{ .image = .{ .inst = chain, .node = node } });
            const row = &poly.instantiations.items[@backingInt(chain)];
            types.owners.items[@backingInt(image)] = groupOwner(row.home);
            poly.entries.appendAssumeCapacity(.{ .node = node, .image = image, .next = row.last_entry });
            row.last_entry = @intCast(poly.entries.items.len);
            poly.images.putAssumeCapacity(key, image);
            return image;
        }
    }

    /// Give the delayed image at `root` its content: the content of the
    /// scheme node it stands for, with every type that node refers to read
    /// through the image's instantiation.
    pub fn expandImage(self: *Solver, root: Type.TypeVarId) Allocator.Error!Type.Content {
        const types = &self.program.types;
        const image = types.get(root).image;
        if (self.imageIsSealed(image.inst)) Common.invariant("a delayed image was expanded in a generalized group's types after the group finished");
        const generic = types.get(image.node);
        const copied = try self.substituteContent(generic, image.inst);
        try types.set(root, copied);
        self.registerNamedBacking(copied);
        if (self.leaf_origins.get(image.node)) |origin| try self.leaf_origins.put(root, origin);
        self.countWork(.instantiated_nodes, 1);
        // The scheme node's digest is the one solving left it with when its
        // group was generalized; rows its function type reaches may have
        // joined since. The image has its content first, so a function type
        // that reaches the image itself finds it expanded.
        if (self.digests_final and copied == .erased) if (copied.erased.abi_fn) |abi_fn| {
            var refreshed = copied.erased;
            refreshed.source_fn_ty = try self.solvedTypeDigest(abi_fn);
            try types.set(root, .{ .erased = refreshed });
        };
        return types.get(root);
    }

    fn mapSpan(self: *Solver, span: Type.Span, inst: Type.InstId) Allocator.Error!Type.Span {
        if (span.count() == 0) return span;
        const mapped = try self.allocator.alloc(Type.TypeVarId, span.count());
        defer self.allocator.free(mapped);
        for (mapped, 0..) |*slot, index| slot.* = try self.imageUnder(self.program.types.spanItem(span, index), inst);
        return try self.program.types.addSpan(mapped);
    }

    fn substituteContent(self: *Solver, content: Type.Content, inst: Type.InstId) Allocator.Error!Type.Content {
        const types = &self.program.types;
        return switch (content) {
            .link => Common.invariant("a scheme node was not a class root"),
            .unbound, .primitive, .zst, .hole => content,
            .mono => Common.invariant("a delayed image stood for a scheme leaf"),
            .image => Common.invariant("a delayed image stood for another delayed image"),
            .list => |elem| .{ .list = try self.imageUnder(elem, inst) },
            .box => |elem| .{ .box = try self.imageUnder(elem, inst) },
            .tuple => |items| .{ .tuple = try self.mapSpan(items, inst) },
            .record => |fields| blk: {
                const copied = try self.allocator.alloc(Type.Field, fields.count());
                defer self.allocator.free(copied);
                for (copied, 0..) |*field, index| {
                    field.* = types.fieldItem(fields, index);
                    field.ty = try self.imageUnder(field.ty, inst);
                    if (field.value_ty.get()) |value_ty| field.value_ty = .of(try self.imageUnder(value_ty, inst));
                }
                break :blk .{ .record = try types.addFields(copied) };
            },
            .tag_union => |tags| blk: {
                const copied = try self.allocator.alloc(Type.Tag, tags.count());
                defer self.allocator.free(copied);
                for (copied, 0..) |*tag, index| {
                    tag.* = types.tagItem(tags, index);
                    tag.payloads = try self.mapSpan(tag.payloads, inst);
                }
                break :blk .{ .tag_union = try types.addTags(copied) };
            },
            .func => |func| .{ .func = .{
                .args = try self.mapSpan(func.args, inst),
                .callable = try self.imageUnder(func.callable, inst),
                .ret = try self.imageUnder(func.ret, inst),
            } },
            .named => |named| blk: {
                var copied = named;
                copied.args = try self.mapSpan(named.args, inst);
                if (named.backing.get()) |backing| {
                    var mapped = backing;
                    mapped.ty = try self.imageUnder(backing.ty, inst);
                    copied.backing = .some(mapped);
                }
                if (named.declared_order.count() != 0) {
                    const declared = try self.allocator.alloc(Type.DeclaredField, named.declared_order.count());
                    defer self.allocator.free(declared);
                    for (declared, 0..) |*field, index| field.* = switch (types.declaredFieldItem(named.declared_order, index)) {
                        .named => |name| .{ .named = name },
                        .padding => |padding| .{ .padding = try self.imageUnder(padding, inst) },
                    };
                    copied.declared_order = try types.addDeclaredFields(declared);
                }
                break :blk .{ .named = copied };
            },
            .lambda_set => |members| .{ .lambda_set = try self.substituteMembers(members, inst) },
            .erased => |erased| .{ .erased = .{
                .source_fn_ty = erased.source_fn_ty,
                .members = try self.substituteMembers(erased.members, inst),
                .abi_fn = if (erased.abi_fn) |abi_fn| try self.imageUnder(abi_fn, inst) else null,
            } },
        };
    }

    fn substituteMembers(self: *Solver, members: Type.Span, inst: Type.InstId) Allocator.Error!Type.Span {
        if (members.count() == 0) return members;
        const copied = try self.allocator.alloc(Type.FnMember, members.count());
        defer self.allocator.free(copied);
        for (copied, 0..) |*member, index| {
            member.* = self.program.types.memberItem(members, index);
            member.inst = try self.substituteInst(member.inst, inst);
            member.captures = try self.substituteCaptures(member.captures, inst);
        }
        // Once solving has given every member set its order, an image must
        // arrive ordered: reading members through an instantiation changes
        // the instantiations they name.
        if (self.members_ordered) std.mem.sort(Type.FnMember, copied, {}, memberLessThan);
        return try self.program.types.addMembers(copied);
    }

    /// One capture span per original span per instantiation, so every copy
    /// of one member carries one span.
    fn substituteCaptures(self: *Solver, captures: Type.Span, inst: Type.InstId) Allocator.Error!Type.Span {
        if (captures.count() == 0) return captures;
        const poly = &self.program.poly;
        const key = Ast.Polymorphism.pairKey(@backingInt(inst), captures.start);
        if (poly.capture_spans.get(key)) |span| return span;
        const copied = try self.allocator.alloc(Type.Capture, captures.count());
        defer self.allocator.free(copied);
        for (copied, 0..) |*slot, index| {
            slot.* = self.program.types.captureItem(captures, index);
            slot.ty = try self.imageUnder(slot.ty, inst);
        }
        const span = try self.program.types.addCaptures(copied);
        try poly.capture_spans.put(self.allocator, key, span);
        return span;
    }

    /// The instantiation a member read through `inst` names: `inst` for a
    /// lambda of the instantiated group, and the longer chain for an
    /// instantiation living in that group's types.
    fn substituteInst(self: *Solver, member_inst: Type.InstId, inst: Type.InstId) Allocator.Error!Type.InstId {
        const poly = &self.program.poly;
        const group = poly.row(inst).group;
        if (member_inst == Ast.Polymorphism.identity(group)) return inst;
        if (poly.isIdentity(member_inst)) return member_inst;
        if (poly.row(member_inst).home != group) return member_inst;
        return try self.composeChains(member_inst, inst);
    }

    /// Generalize a finished binding group (design.md "Lambda Set
    /// Generalization"). The scheme is every node of the group's function
    /// types that the group owns, that no older class reaches, and that
    /// reaches a callable slot or a scheme leaf. A group with a monomorphic
    /// root, or whose own lambda an older class reaches, keeps an empty
    /// scheme.
    fn generalizeGroup(self: *Solver, group: u32, fns: []const Lifted.FnId) Allocator.Error!void {
        const types = &self.program.types;
        const owner = groupOwner(group);
        types.escape_watch = null;
        // An expression another group's body shares has one type for both
        // bodies, so the other body would relate this group's own nodes.
        if (self.program.binding_groups.shares_exprs[group]) return self.countWork(.sharing_groups, 1);
        for (fns) |fn_id| {
            if (self.mono_root_fns.isSet(@backingInt(fn_id))) return self.countWork(.root_groups, 1);
            // A function type an older class holds is that class's.
            if (Type.ownerOlder(types.ownerOf(self.program.fn_tys.items[@backingInt(fn_id)]), owner)) return self.countWork(.environment_groups, 1);
        }

        // The environment: every class this group owns that an older class
        // reaches. A class joined to an older one is older itself.
        self.gen_env.clearRetainingCapacity();
        self.gen_stack.clearRetainingCapacity();
        // The environment holds no delayed image of this group's: one an
        // older class reaches is expanded here, as is everything it reaches,
        // so every type the environment shares with this group's
        // instantiations exists before the group is generalized.
        for (types.escapes.items) |escaped| {
            const root = types.rootCompressed(escaped);
            if (!try self.expandEnvironmentImage(root, group)) continue;
            self.gen_children.clearRetainingCapacity();
            try self.appendGeneralizationChildren(root, .every_image);
            try self.gen_stack.appendSlice(self.allocator, self.gen_children.items);
        }
        while (self.gen_stack.pop()) |next| {
            const root = types.rootCompressed(next);
            if (Type.ownerOlder(types.owners.items[@backingInt(root)], owner)) continue;
            if ((try self.gen_env.getOrPut(self.allocator, root)).found_existing) continue;
            if (!try self.expandEnvironmentImage(root, group)) continue;
            if (self.namesOwnLambda(root, group)) return self.countWork(.environment_groups, 1);
            for (fns) |fn_id| if (types.rootCompressed(self.program.fn_tys.items[@backingInt(fn_id)]) == root) return self.countWork(.environment_groups, 1);
            self.gen_children.clearRetainingCapacity();
            try self.appendGeneralizationChildren(root, .every_image);
            try self.gen_stack.appendSlice(self.allocator, self.gen_children.items);
        }

        // The group's function types, with every leaf whose expansion ties
        // it to another var expanded, so a copy reproduces those ties. A
        // callable-bearing leaf left unexpanded is a scheme node whose images
        // are fresh leaves.
        self.gen_index.clearRetainingCapacity();
        self.gen_nodes.clearRetainingCapacity();
        self.gen_seed.clearRetainingCapacity();
        self.gen_edges.clearRetainingCapacity();
        self.gen_stack.clearRetainingCapacity();
        self.gen_families.clearRetainingCapacity();
        for (fns) |fn_id| try self.gen_stack.append(self.allocator, self.program.fn_tys.items[@backingInt(fn_id)]);
        // Each stack entry is a child; its parent is pushed as an edge.
        // A root entry has no parent.
        var parents: std.ArrayList(collections.OptionalU32) = .empty;
        defer parents.deinit(self.allocator);
        try parents.appendNTimes(self.allocator, .none, fns.len);
        while (self.gen_stack.pop()) |next| {
            const parent = parents.pop().?.get();
            const root = types.rootCompressed(next);
            if (Type.ownerOlder(types.owners.items[@backingInt(root)], owner)) continue;
            if (self.gen_env.contains(root)) continue;
            const content = types.get(root);
            if (content == .mono) {
                if (self.isCallableFree(content.mono.id)) continue;
                // `prepareGroupSignatures` expanded every other leaf.
                std.debug.assert(try self.leafStandsAlone(root, content.mono));
            }
            const entry = try self.gen_index.getOrPut(self.allocator, root);
            if (entry.found_existing) {
                if (parent) |parent_index| try self.gen_edges.append(self.allocator, .{ parent_index, entry.value_ptr.* });
                continue;
            }
            const index: u32 = @intCast(self.gen_nodes.items.len);
            entry.value_ptr.* = index;
            try self.gen_nodes.append(self.allocator, root);
            types.owners.items[@backingInt(root)] = owner;
            if (parent) |parent_index| try self.gen_edges.append(self.allocator, .{ parent_index, index });
            // A delayed image stands for a scheme node of the group it
            // instantiates, and every scheme node reaches a callable slot.
            const seed = content == .unbound or content == .lambda_set or content == .erased or content == .image or content == .mono;
            try self.gen_seed.append(self.allocator, seed);
            self.gen_children.clearRetainingCapacity();
            try self.appendGeneralizationChildren(root, .made_images);
            for (self.gen_children.items) |child| {
                try self.gen_stack.append(self.allocator, child);
                try parents.append(self.allocator, .some(index));
            }
        }

        // Keep the nodes that reach a seed.
        const count = self.gen_nodes.items.len;
        const reaches = self.gen_seed.items;
        var changed = true;
        while (changed) {
            changed = false;
            for (self.gen_edges.items) |edge| {
                if (reaches[edge[1]] and !reaches[edge[0]]) {
                    reaches[edge[0]] = true;
                    changed = true;
                }
            }
        }

        const poly = &self.program.poly;
        const nodes_start = std.math.cast(u32, poly.scheme_nodes.items.len) orelse return error.OutOfMemory;
        const fn_roots_start = std.math.cast(u32, poly.fn_roots.items.len) orelse return error.OutOfMemory;
        const positions = &poly.scheme_positions.items[group];
        for (fns) |fn_id| {
            const root = types.rootCompressed(self.program.fn_tys.items[@backingInt(fn_id)]);
            const index = self.gen_index.get(root) orelse Common.invariant("a generalized function's type was outside its group's scheme");
            if (!reaches[index]) Common.invariant("a generalized function's type reached no callable slot");
            const entry = try positions.getOrPut(self.allocator, root);
            if (!entry.found_existing) {
                entry.value_ptr.* = @intCast(poly.scheme_nodes.items.len - nodes_start);
                try poly.scheme_nodes.append(self.allocator, root);
            }
            try poly.fn_roots.append(self.allocator, entry.value_ptr.*);
        }
        for (0..count) |index| {
            if (!reaches[index]) continue;
            const root = self.gen_nodes.items[index];
            const entry = try positions.getOrPut(self.allocator, root);
            if (entry.found_existing) continue;
            entry.value_ptr.* = @intCast(poly.scheme_nodes.items.len - nodes_start);
            try poly.scheme_nodes.append(self.allocator, root);
        }
        poly.schemes.items[group] = .{
            .nodes_start = nodes_start,
            .nodes_len = @intCast(poly.scheme_nodes.items.len - nodes_start),
            .fn_roots_start = fn_roots_start,
        };
        self.countWork(.generic_groups, 1);
        self.countWork(.scheme_nodes, poly.scheme_nodes.items.len - nodes_start);
        try self.recordRelatedImages(group);
    }

    /// Expand the delayed image at `root`, which `group`'s environment
    /// reaches. False for an image living in an older group's types, which
    /// holds nothing of `group`'s.
    fn expandEnvironmentImage(self: *Solver, root: Type.TypeVarId, group: u32) Allocator.Error!bool {
        const content = self.program.types.get(root);
        if (content != .image) return true;
        if (self.program.poly.row(content.image.inst).home != group) return false;
        _ = try self.expandImage(root);
        return true;
    }

    /// Record every image living in the newly generalized `group`'s types
    /// that is no longer the delayed image it was made as: it was expanded,
    /// or joined another class. From here on nothing expands or relates an
    /// image in these types, so the record is complete, and a longer chain
    /// reads each recorded node instead of the scheme node it stood for
    /// (`Polymorphism.relatedPrefix`).
    fn recordRelatedImages(self: *Solver, group: u32) Allocator.Error!void {
        const poly = &self.program.poly;
        const types = &self.program.types;
        for (self.group_first_row..poly.instantiations.items.len) |row_index| {
            const row = poly.instantiations.items[row_index];
            if (row.home != group) continue;
            var next = row.last_entry;
            while (next != 0) {
                const entry = poly.entries.items[next - 1];
                next = entry.next;
                const root = types.rootCompressed(entry.image);
                if (root == entry.image and types.get(root) == .image) continue;
                try poly.recordPrefix(self.allocator, entry.node, @fromBackingInt(@as(u32, @intCast(row_index))), entry.image);
            }
        }
    }

    /// Expand every callable-bearing leaf the group's function types reach
    /// whose expansion ties it to another var, since a copy must reproduce
    /// those ties. A leaf that stands alone (`leafStandsAlone`) stays a leaf,
    /// so a type that reaches a function type along many paths costs its
    /// graph, not its paths. This runs before the group's boundaries are
    /// erased, so erasure sees the expanded types. Claim unowned classes
    /// here, even for groups that won't generalize: a monomorphic callee's
    /// signature is part of its callers' environment, not theirs to copy.
    fn prepareGroupSignatures(self: *Solver, fns: []const Lifted.FnId) Allocator.Error!void {
        const types = &self.program.types;
        var visited = self.solved_set_pool.acquire();
        defer self.solved_set_pool.release(&visited);
        self.gen_stack.clearRetainingCapacity();
        self.gen_families.clearRetainingCapacity();
        for (fns) |fn_id| try self.gen_stack.append(self.allocator, self.program.fn_tys.items[@backingInt(fn_id)]);
        while (self.gen_stack.pop()) |next| {
            var root = types.rootCompressed(next);
            // Registration precedes every group. Once this signature is
            // exposed, even a monomorphic group's argument is no longer an
            // unowned variable a later group may claim for its scheme.
            if (types.owners.items[@backingInt(root)] == Type.unowned)
                types.owners.items[@backingInt(root)] = groupOwner(self.current_group.?);
            var content = types.get(root);
            while (content == .mono) {
                if (self.isCallableFree(content.mono.id) or try self.leafStandsAlone(root, content.mono)) break;
                _ = try self.expandMonoRoot(root, content.mono);
                root = types.rootCompressed(root);
                content = types.get(root);
            }
            if (content == .mono) continue;
            if ((try visited.getOrPut(root)).found_existing) continue;
            if (types.owners.items[@backingInt(root)] == Type.unowned) {
                types.owners.items[@backingInt(root)] = types.current_owner;
            }
            self.gen_children.clearRetainingCapacity();
            try self.appendGeneralizationChildren(root, .made_images);
            try self.gen_stack.appendSlice(self.allocator, self.gen_children.items);
        }
    }

    /// Whether the unexpanded leaf at `root` stands for a fresh clone of its
    /// Monotype that nothing else references: it is in no clone context, and
    /// its expansion reads no binding of an argument scope it inherited.
    /// Every such leaf of one Monotype expands to its own copy of one graph.
    fn leafStandsAlone(self: *Solver, root: Type.TypeVarId, leaf: MonoLeaf) Allocator.Error!bool {
        if (leaf.ctx != .none) return false;
        const scope = self.leaf_arg_scopes.get(root) orelse return true;
        return !try self.expansionReadsArgScope(leaf.id, scope);
    }

    /// Whether `root` is a callable naming one of `group`'s own lambdas.
    fn namesOwnLambda(self: *Solver, root: Type.TypeVarId, group: u32) bool {
        const content = self.program.types.get(root);
        const members = if (content == .lambda_set)
            content.lambda_set
        else if (content == .erased)
            content.erased.members
        else
            return false;
        const identity = Ast.Polymorphism.identity(group);
        for (0..members.count()) |index| {
            if (self.program.types.memberItem(members, index).inst == identity) return true;
        }
        return false;
    }

    /// Which images of the instantiations a walk's members and delayed
    /// images name the walk visits.
    const ImageReach = enum {
        /// The images made so far of every instantiation in the family of
        /// one the walk meets. A delayed image and an image never made hold
        /// nothing a walk has not already met another way: each stands for
        /// a scheme node of an already generalized group.
        made_images,
        /// Every image of each instantiation a member names, making those
        /// not made yet.
        every_image,
    };

    /// The vars `root`'s content refers to, including the captures of its
    /// members and the images of the instantiations they name, into
    /// `gen_children`.
    fn appendGeneralizationChildren(self: *Solver, root: Type.TypeVarId, reach: ImageReach) Allocator.Error!void {
        const types = &self.program.types;
        const out = &self.gen_children;
        switch (types.get(root)) {
            .link => Common.invariant("Lambda Solved root returned a link"),
            .unbound, .primitive, .zst, .hole, .mono => {},
            .image => |image| switch (reach) {
                .made_images => try self.appendFamilyImages(image.inst),
                .every_image => Common.invariant("an environment walk met a delayed image unexpanded"),
            },
            .list, .box => |elem| try out.append(self.allocator, elem),
            .tuple => |items| for (0..items.count()) |index| try out.append(self.allocator, types.spanItem(items, index)),
            .record => |fields| for (0..fields.count()) |index| {
                const field = types.fieldItem(fields, index);
                try out.append(self.allocator, field.ty);
                if (field.value_ty.get()) |value_ty| try out.append(self.allocator, value_ty);
            },
            .tag_union => |tags| for (0..tags.count()) |tag_index| {
                const tag = types.tagItem(tags, tag_index);
                for (0..tag.payloads.count()) |index| try out.append(self.allocator, types.spanItem(tag.payloads, index));
            },
            .func => |func| {
                for (0..func.args.count()) |index| try out.append(self.allocator, types.spanItem(func.args, index));
                try out.append(self.allocator, func.callable);
                try out.append(self.allocator, func.ret);
            },
            .named => |named| {
                for (0..named.args.count()) |index| try out.append(self.allocator, types.spanItem(named.args, index));
                if (named.backing.get()) |backing| try out.append(self.allocator, backing.ty);
                for (0..named.declared_order.count()) |index| switch (types.declaredFieldItem(named.declared_order, index)) {
                    .named => {},
                    .padding => |padding| try out.append(self.allocator, padding),
                };
            },
            .lambda_set => |members| try self.appendMemberChildren(members, reach),
            .erased => |erased| {
                try self.appendMemberChildren(erased.members, reach);
                if (erased.abi_fn) |abi_fn| try out.append(self.allocator, abi_fn);
            },
        }
    }

    fn appendMemberChildren(self: *Solver, members: Type.Span, reach: ImageReach) Allocator.Error!void {
        const types = &self.program.types;
        const poly = &self.program.poly;
        for (0..members.count()) |member_index| {
            const member = types.memberItem(members, member_index);
            for (0..member.captures.count()) |index| try self.gen_children.append(self.allocator, types.captureItem(member.captures, index).ty);
            if (poly.isIdentity(member.inst)) continue;
            switch (reach) {
                .made_images => try self.appendFamilyImages(member.inst),
                .every_image => {
                    // An instantiation living in an older group's types has
                    // only images that group owns.
                    const row = poly.row(member.inst);
                    if (self.current_group != row.home) continue;
                    for (poly.schemeNodes(poly.schemes.items[row.group])) |node| {
                        try self.gen_children.append(self.allocator, try self.imageUnder(node, member.inst));
                    }
                },
            }
        }
    }

    /// Every image made so far of every instantiation in `inst`'s family:
    /// the chains sharing its outermost base. What a delayed image or an
    /// image never made reaches, once expanded, is an image of one of them.
    fn appendFamilyImages(self: *Solver, inst: Type.InstId) Allocator.Error!void {
        const poly = &self.program.poly;
        const family = poly.row(inst).family;
        if ((try self.gen_families.getOrPut(self.allocator, family)).found_existing) return;
        var chain: u32 = @backingInt(family) + 1;
        while (chain != 0) {
            const row = poly.instantiations.items[chain - 1];
            var next = row.last_entry;
            while (next != 0) {
                const entry = poly.entries.items[next - 1];
                next = entry.next;
                try self.gen_children.append(self.allocator, entry.image);
            }
            chain = if (chain - 1 == @backingInt(family)) row.family_rows else row.next_in_family;
        }
    }

    /// Seed erasure boundaries, then output and finalize every solved type.
    fn finishSolve(self: *Solver) Allocator.Error!void {
        // Every type created from here on belongs to no binding group.
        self.program.types.current_owner = Type.global_owner;
        // Every group is solved, so the rows a digest reads are final; every
        // callable erased below digests its function type at those rows too.
        try self.refreshErasedSourceDigests();
        self.digests_final = true;
        try self.markAbiBoundaryCallables();

        try self.program.layout_requests.ensureTotalCapacity(self.allocator, self.lifted.layout_requests.len);
        for (self.lifted.layout_requests) |request| {
            const ty = if (request.fn_id) |fn_id|
                self.fnRetType(fn_id)
            else
                try self.monoLeaf(request.ty);
            try self.markErasedCallablesReachedByType(ty);
            try self.program.layout_requests.append(self.allocator, .{
                .checked_type = request.checked_type,
                .ty = ty,
                .fn_id = request.fn_id,
                .const_locator = request.const_locator,
            });
        }

        try self.program.runtime_schema_requests.ensureTotalCapacity(self.allocator, self.lifted.runtime_schema_requests.len);
        for (self.lifted.runtime_schema_requests) |request| {
            const ty = try self.monoLeaf(request.ty);
            try self.markErasedCallablesReachedByType(ty);
            try self.program.runtime_schema_requests.append(self.allocator, .{
                .def = request.def,
                .ty = ty,
            });
        }

        var unreached_leaves = collections.DenseMap(MonoType.TypeId, Type.TypeVarId).init(self.allocator);
        defer unreached_leaves.deinit();

        try self.program.expr_tys.ensureTotalCapacity(self.allocator, self.expr_tys.len);
        for (self.expr_tys, 0..) |maybe_ty, index| {
            const ty = maybe_ty.get() orelse try self.unreachedLeaf(&unreached_leaves, self.lifted.exprs[index].ty);
            try self.program.expr_tys.append(self.allocator, self.program.types.rootCompressed(ty));
        }

        try self.program.pat_tys.ensureTotalCapacity(self.allocator, self.pat_tys.len);
        for (self.pat_tys, 0..) |maybe_ty, index| {
            const ty = maybe_ty.get() orelse try self.unreachedLeaf(&unreached_leaves, self.lifted.pats[index].ty);
            try self.program.pat_tys.append(self.allocator, self.program.types.rootCompressed(ty));
        }

        try self.program.local_tys.ensureTotalCapacity(self.allocator, self.local_tys.len());
        for (0..self.local_tys.len()) |index| {
            try self.program.local_tys.append(self.allocator, self.program.types.rootCompressed(self.local_tys.get(index)));
        }

        for (self.program.layout_requests.items) |*request| {
            request.ty = self.program.types.rootCompressed(request.ty);
        }
        for (self.program.runtime_schema_requests.items) |*request| {
            request.ty = self.program.types.rootCompressed(request.ty);
        }

        try self.expandOpenImages();
        try self.finalizeMonoLeaves();
        try self.eraseCallablesHeldByBoxes(0);
        // After finalization so the materialized clones' callable slots close
        // exactly as their eager counterparts always did.
        try self.closeUnfilledCallableSlots();
        try self.canonicalizeCallableMemberOrder();
        self.members_ordered = true;
        if (@import("builtin").mode == .debug) try self.verifyErasedBoundaries();
    }

    /// Expand every delayed image outside the generalized groups' own types,
    /// and every image those expansions make, so the passes that finish the
    /// solved types see each type a program view can read directly. An
    /// image left in a generalized group's types is read only through an
    /// instance (`instances.zig`).
    fn expandOpenImages(self: *Solver) Allocator.Error!void {
        const types = &self.program.types;
        var index: usize = 0;
        while (index < types.varCount()) : (index += 1) {
            const ty: Type.TypeVarId = @fromBackingInt(@intCast(@as(u32, @intCast(index))));
            const content = types.get(ty);
            if (content != .image or self.imageIsSealed(content.image.inst)) continue;
            _ = try self.expandImage(ty);
        }
    }

    /// What instance discovery asks of the solver once solving has finished
    /// (`Instances.ImageSource`).
    pub fn imageSource(self: *Solver) Instances.ImageSource {
        const Fns = struct {
            fn solver(ctx: *anyopaque) *Solver {
                return @ptrCast(@alignCast(ctx));
            }
            fn imageUnder(ctx: *anyopaque, ty: Type.TypeVarId, inst: Type.InstId, unread: *?Type.InstId) Allocator.Error!Type.TypeVarId {
                return try solver(ctx).imageUnderUnread(ty, inst, unread);
            }
            fn expand(ctx: *anyopaque, root: Type.TypeVarId) Allocator.Error!void {
                _ = try solver(ctx).expandImage(root);
            }
            fn compose(ctx: *anyopaque, inner: Type.InstId, outer: Type.InstId) Allocator.Error!Type.InstId {
                return try solver(ctx).composeChains(inner, outer);
            }
            fn delayedReads(ctx: *anyopaque) *std.ArrayList(Instances.DelayedRead) {
                return &solver(ctx).delayed_reads;
            }
            fn open(ctx: *anyopaque, group: u32) Allocator.Error!void {
                const self_ = solver(ctx);
                if (self_.opened_groups.capacity() == 0) {
                    self_.opened_groups = try std.DynamicBitSetUnmanaged.initEmpty(self_.allocator, self_.program.poly.schemes.items.len);
                }
                self_.opened_groups.set(group);
            }
        };
        self.discovering = true;
        return .{ .ctx = self, .imageUnderFn = Fns.imageUnder, .expandFn = Fns.expand, .composeFn = Fns.compose, .openFn = Fns.open, .delayedReadsFn = Fns.delayedReads };
    }

    /// Give every erased callable that records the function type it was
    /// erased from the digest of that type as solving left it. A binding
    /// group's boundaries are erased when the group finishes, and a later
    /// group's row joins can still widen that function type's rows.
    fn refreshErasedSourceDigests(self: *Solver) Allocator.Error!void {
        for (0..self.program.types.varCount()) |index| {
            const ty: Type.TypeVarId = @fromBackingInt(@intCast(@as(u32, @intCast(index))));
            const content = self.program.types.get(ty);
            if (content != .erased) continue;
            const abi_fn = content.erased.abi_fn orelse continue;
            const digest = try self.solvedTypeDigest(abi_fn);
            if (std.mem.eql(u8, &digest.bytes, &content.erased.source_fn_ty.bytes)) continue;
            var refreshed = content.erased;
            refreshed.source_fn_ty = digest;
            try self.program.types.set(ty, .{ .erased = refreshed });
        }
    }

    /// The type of an expression or pattern that solving never typed, because
    /// no function body reaches it: the lazy leaf of its Monotype that every
    /// such expression and pattern of that Monotype shares. Nothing unifies
    /// one, and `finalizeMonoLeaves` gives every untouched leaf of one
    /// Monotype the same clone, so one leaf stands for all of them.
    fn unreachedLeaf(
        self: *Solver,
        leaves: *collections.DenseMap(MonoType.TypeId, Type.TypeVarId),
        ty: MonoType.TypeId,
    ) Allocator.Error!Type.TypeVarId {
        const entry = try leaves.getOrPut(ty);
        if (!entry.found_existing) entry.value_ptr.* = try self.monoLeaf(ty);
        return entry.value_ptr.*;
    }

    /// Lambda sets key their members by lambda symbol, so two lifted
    /// functions sharing a symbol would silently become one member.
    fn verifyDistinctFnSymbols(self: *Solver) Allocator.Error!void {
        var seen = std.AutoHashMap(Common.Symbol, void).init(self.allocator);
        defer seen.deinit();
        try seen.ensureTotalCapacity(@intCast(self.lifted.fns.len));
        for (self.lifted.fns) |fn_| {
            if (seen.getOrPutAssumeCapacity(fn_.symbol).found_existing) {
                Common.invariant("two lifted functions reached Lambda Solved with the same symbol");
            }
        }
    }

    /// Give every lambda set and erased callable its members in ascending
    /// lambda-symbol order. Merges append members in encounter order so a
    /// growing set extends in place; sorting once here keeps that linear while
    /// giving every member set one member order.
    fn canonicalizeCallableMemberOrder(self: *Solver) Allocator.Error!void {
        var sorted: std.ArrayList(Type.FnMember) = .empty;
        defer sorted.deinit(self.allocator);
        for (0..self.program.types.varCount()) |index| {
            const ty: Type.TypeVarId = @fromBackingInt(@intCast(@as(u32, @intCast(index))));
            switch (self.program.types.get(ty)) {
                .lambda_set => |members| if (try self.canonicalMemberSpan(members, &sorted)) |span| {
                    try self.program.types.set(ty, .{ .lambda_set = span });
                },
                .erased => |erased| if (try self.canonicalMemberSpan(erased.members, &sorted)) |span| {
                    var sorted_erased = erased;
                    sorted_erased.members = span;
                    try self.program.types.set(ty, .{ .erased = sorted_erased });
                },
                .link, .unbound, .primitive, .zst, .hole, .func, .list, .box, .tuple, .record, .tag_union, .named, .mono, .image => {},
            }
        }
    }

    /// `members` sorted by lambda symbol and instantiation in a new span, or
    /// null when it is already sorted. Sets sharing a start are prefixes of
    /// one another, so a set is never sorted in place.
    fn canonicalMemberSpan(self: *Solver, members: Type.Span, sorted: *std.ArrayList(Type.FnMember)) Allocator.Error!?Type.Span {
        self.countWork(.ordered_members, members.count());
        if (members.count() < 2) return null;
        const types = &self.program.types;
        const ascending = for (1..members.count()) |index| {
            if (memberKey(types.memberItem(members, index - 1)) >= memberKey(types.memberItem(members, index))) break false;
        } else true;
        if (ascending) return null;

        sorted.clearRetainingCapacity();
        try sorted.ensureTotalCapacity(self.allocator, members.count());
        for (0..members.count()) |index| sorted.appendAssumeCapacity(types.memberItem(members, index));
        std.mem.sort(Type.FnMember, sorted.items, {}, memberLessThan);
        for (1..sorted.items.len) |index| {
            if (memberKey(sorted.items[index - 1]) == memberKey(sorted.items[index])) Common.invariant("lambda set repeated a member");
        }
        return try types.addMembers(sorted.items);
    }

    fn memberLessThan(_: void, lhs: Type.FnMember, rhs: Type.FnMember) bool {
        return memberKey(lhs) < memberKey(rhs);
    }

    /// Every function value a boundary commits must be erased once solving
    /// ends. The walk is the one `markErasedCallablesReachedByType` makes from
    /// each boundary, so a callable it reaches with a finite lambda set is
    /// one an erasure trigger, leaf expansion, or finalization missed.
    fn verifyErasedBoundaries(self: *Solver) Allocator.Error!void {
        var visited = collections.DenseMap(Type.TypeVarId, void).init(self.allocator);
        defer visited.deinit();
        var pending: std.ArrayList(Type.TypeVarId) = .empty;
        defer pending.deinit(self.allocator);

        for (self.program.layout_requests.items) |request| try pending.append(self.allocator, request.ty);
        for (self.program.runtime_schema_requests.items) |request| try pending.append(self.allocator, request.ty);
        for (self.lifted.fns, 0..) |fn_, index| {
            if (fn_.body == .hosted) try self.appendFunctionBoundary(self.program.fn_tys.items[index], &pending);
        }
        for (self.lifted.roots) |root| switch (root.request.abi) {
            .platform, .hosted => try self.appendFunctionBoundary(self.program.fn_tys.items[@backingInt(root.fn_id)], &pending),
            .roc, .test_expect, .compile_time => {},
        };
        for (0..self.program.types.varCount()) |index| {
            const ty: Type.TypeVarId = @fromBackingInt(@intCast(@as(u32, @intCast(index))));
            const content = self.program.types.get(ty);
            if (content == .box) try pending.append(self.allocator, ty);
        }

        const types = &self.program.types;
        while (pending.pop()) |next| {
            const root = types.rootCompressed(next);
            if ((try visited.getOrPut(root)).found_existing) continue;
            switch (types.get(root)) {
                .mono => |leaf| if (self.contains_callable.isSet(@backingInt(leaf.id))) {
                    Common.invariant("callable-bearing Monotype leaf survived Lambda Solved unexpanded at an erasure boundary");
                },
                .link => Common.invariant("Lambda Solved root returned a link"),
                // A delayed image left in a generalized group's types stands
                // for a scheme node, which its own group's boundaries cover.
                .unbound, .primitive, .zst, .hole, .image => {},
                .erased => |erased| try self.appendCallableCaptureTypes(erased.members, &pending),
                .lambda_set => |members| try self.appendCallableCaptureTypes(members, &pending),
                .func => |func| {
                    if ((try self.resolvedContent(func.callable)) != .erased) {
                        Common.invariant("erasure boundary reached a function value with a finite lambda set");
                    }
                    for (0..func.args.count()) |index| try pending.append(self.allocator, types.spanItem(func.args, index));
                    try pending.append(self.allocator, func.ret);
                },
                .list, .box => |elem| try pending.append(self.allocator, elem),
                .tuple => |items| for (0..items.count()) |index| try pending.append(self.allocator, types.spanItem(items, index)),
                .record => |fields| for (0..fields.count()) |index| {
                    const field = types.fieldItem(fields, index);
                    try pending.append(self.allocator, field.ty);
                    if (field.value_ty.get()) |value_ty| try pending.append(self.allocator, value_ty);
                },
                .tag_union => |tags| for (0..tags.count()) |tag_index| {
                    const tag = types.tagItem(tags, tag_index);
                    for (0..tag.payloads.count()) |payload_index| try pending.append(self.allocator, types.spanItem(tag.payloads, payload_index));
                },
                .named => |named| {
                    for (0..named.args.count()) |index| try pending.append(self.allocator, types.spanItem(named.args, index));
                    if (named.backing.get()) |backing| try pending.append(self.allocator, backing.ty);
                },
            }
        }
    }

    fn appendFunctionBoundary(self: *Solver, fn_ty: Type.TypeVarId, pending: *std.ArrayList(Type.TypeVarId)) Allocator.Error!void {
        const content = self.program.types.get(self.program.types.rootCompressed(fn_ty));
        if (content != .func) Common.invariant("Lambda Solved ABI boundary referenced a non-function");
        for (0..content.func.args.count()) |index| try pending.append(self.allocator, self.program.types.spanItem(content.func.args, index));
        try pending.append(self.allocator, content.func.ret);
    }

    fn functionType(self: *Solver, fn_: Lifted.Fn, inst: Type.InstId) Allocator.Error!Type.TypeVarId {
        const arg_locals = self.lifted.typedLocalSpan(fn_.args);
        const capture_locals = self.lifted.typedLocalSpan(fn_.captures);
        const captures = try self.program.types.addCaptureSlots(capture_locals.len);
        for (capture_locals, captures.slots) |capture, *slot| {
            const local = self.lifted.locals[@backingInt(capture.local)];
            slot.* = .{
                .local = capture.local,
                .symbol = local.symbol,
                .binder = .of(local.identity.binder()),
                .capture_id = .of(local.identity.captureId()),
                .checked_capture_id = .of(local.identity.checkedCaptureId()),
                .capture_kind = local.capture_kind,
                .ty = self.localTy(capture.local),
            };
        }

        const capture_span = captures.span;
        const members = [_]Type.FnMember{.{
            .lambda = fn_.symbol,
            .captures = capture_span,
            .inst = inst,
        }};
        const callable = try self.program.types.add(.{ .lambda_set = try self.program.types.addMembers(&members) });

        if (@import("builtin").mode == .debug) for (arg_locals) |arg| {
            const local = self.lifted.locals[@backingInt(arg.local)];
            if (!try self.sameMonoType(local.ty, arg.ty)) {
                Common.invariant("Lambda Solved function argument type differed from its local type");
            }
        };
        const args = try self.program.types.addSpanSlots(arg_locals.len);
        for (arg_locals, args.slots) |arg, *slot| slot.* = self.localTy(arg.local);

        const fn_ty = try self.program.types.add(.{ .func = .{
            .args = args.span,
            .callable = callable,
            .ret = try self.lowerTypeFresh(fn_.ret),
        } });
        switch (fn_.body) {
            .roc => {},
            .hosted => |vars| try self.relateSignatureVars(fn_ty, self.lifted.signatureVarSteps(vars)),
        }
        return fn_ty;
    }

    /// A hosted function has no body to carry values between its signature's
    /// positions, so its producer lists the positions of each declaration
    /// variable (`Mono.SignatureVarStep`) and they are unified here: a row
    /// join or erasure reaching one reaches every other, as it would through
    /// a body that returned the value it took. Registration runs before any
    /// body is solved, so every position's content still has its Monotype's
    /// children in order, which the child indices count.
    fn relateSignatureVars(self: *Solver, fn_ty: Type.TypeVarId, steps: []const Lifted.SignatureVarStep) Allocator.Error!void {
        if (steps.len == 0) return;
        var class_vars = std.ArrayList(?Type.TypeVarId).empty;
        defer class_vars.deinit(self.allocator);
        var index: usize = 0;
        while (index < steps.len) {
            const class = switch (steps[index]) {
                .occurrence => |class| class,
                .child => Common.invariant("hosted signature variable path began without its occurrence"),
            };
            index += 1;
            var position = fn_ty;
            while (index < steps.len) : (index += 1) {
                switch (steps[index]) {
                    .occurrence => break,
                    .child => |child| position = try self.signatureChild(position, child),
                }
            }
            if (class >= class_vars.items.len) try class_vars.appendNTimes(self.allocator, null, class + 1 - class_vars.items.len);
            if (class_vars.items[class]) |first| {
                try self.unify(first, position);
            } else {
                class_vars.items[class] = position;
            }
        }
    }

    /// The child of `ty` at a `Mono.SignatureVarStep.child` index.
    fn signatureChild(self: *Solver, ty: Type.TypeVarId, index: u32) Allocator.Error!Type.TypeVarId {
        const types = &self.program.types;
        switch (try self.resolvedContent(ty)) {
            .func => |func| {
                if (index < func.args.count()) return types.spanItem(func.args, index);
                if (index == func.args.count()) return func.ret;
            },
            .list, .box => |elem| if (index == 0) return elem,
            .record => |fields| if (index < fields.count()) return types.fieldItem(fields, index).ty,
            .tuple => |items| if (index < items.count()) return types.spanItem(items, index),
            .tag_union => |tags| {
                var remaining = index;
                for (0..tags.count()) |tag_index| {
                    const payloads = types.tagItem(tags, tag_index).payloads;
                    if (remaining < payloads.count()) return types.spanItem(payloads, remaining);
                    remaining -= @intCast(payloads.count());
                }
            },
            .named => |named| if (index < named.args.count()) return types.spanItem(named.args, index),
            .link, .unbound, .primitive, .lambda_set, .erased, .zst, .hole, .mono, .image => {},
        }
        Common.invariant("hosted signature variable path left its function type");
    }

    fn fnRetType(self: *Solver, fn_id: Lifted.FnId) Type.TypeVarId {
        const raw = @backingInt(fn_id);
        if (raw >= self.program.fn_tys.items.len) Common.invariant("Lambda Solved layout request referenced a missing function");
        const fn_ty = self.program.types.rootContentCompressed(self.program.fn_tys.items[raw]);
        if (std.meta.activeTag(fn_ty) != .func) Common.invariant("Lambda Solved layout request referenced a non-function");
        return fn_ty.func.ret;
    }

    fn solveFn(self: *Solver, fn_id: Lifted.FnId, fn_: Lifted.Fn) Allocator.Error!void {
        defer self.compatibility_proofs.clear(self.allocator);
        self.current_fn = fn_id;
        const fn_ty = self.program.fn_tys.items[@backingInt(fn_id)];
        const fn_content = self.program.types.rootContentCompressed(fn_ty);
        if (std.meta.activeTag(fn_content) != .func) Common.invariant("Lambda Solved function table contains a non-function type");
        const func = fn_content.func;

        const arg_locals = self.lifted.typedLocalSpan(fn_.args);
        if (func.args.count() != arg_locals.len) Common.invariant("Lambda Solved function arity changed after registration");
        for (arg_locals, 0..) |arg, i| {
            try self.unify(self.program.types.spanItem(func.args, i), self.localTy(arg.local));
        }

        try self.return_contexts.append(self.allocator, .{
            .mono_ret = fn_.ret,
            .solved_ret = func.ret,
        });
        defer _ = self.return_contexts.pop();

        switch (fn_.body) {
            .roc => |body| {
                _ = try self.expectExpr(body, func.ret);
            },
            .hosted => {},
        }
    }

    /// Host-facing function schemas use the erased callable representation for
    /// every callable value reachable from an argument or result. A hosted
    /// function's signature is first marked when its binding group finishes
    /// (`finishBindingGroup`); this walk runs after every body has unified,
    /// before unresolved callable slots are closed as finite. A root's ABI is
    /// a property of the request naming the function, not of any binding
    /// group, so platform and hosted roots are marked only here.
    fn markAbiBoundaryCallables(self: *Solver) Allocator.Error!void {
        for (self.lifted.fns, 0..) |fn_, index| {
            if (fn_.body != .hosted) continue;
            const fn_id: Lifted.FnId = @fromBackingInt(@intCast(@as(u32, @intCast(index))));
            try self.markErasedCallablesAtFunctionBoundary(self.program.fn_tys.items[@backingInt(fn_id)]);
        }

        for (self.lifted.roots) |root| {
            switch (root.request.abi) {
                .platform, .hosted => {
                    const index = @backingInt(root.fn_id);
                    if (index >= self.program.fn_tys.items.len) {
                        Common.invariant("Lambda Solved ABI root referenced a missing function");
                    }
                    try self.markErasedCallablesAtFunctionBoundary(self.program.fn_tys.items[index]);
                },
                .roc, .test_expect, .compile_time => {},
            }
        }
    }

    fn markErasedCallablesAtFunctionBoundary(self: *Solver, fn_ty: Type.TypeVarId) Allocator.Error!void {
        const content = try self.resolvedContent(fn_ty);
        if (std.meta.activeTag(content) != .func) Common.invariant("Lambda Solved ABI boundary referenced a non-function");
        const func = content.func;
        for (0..func.args.count()) |index| {
            const arg = self.program.types.spanItem(func.args, index);
            try self.markErasedCallablesReachedByType(arg);
        }
        try self.markErasedCallablesReachedByType(func.ret);
    }

    fn closeUnfilledCallableSlots(self: *Solver) Allocator.Error!void {
        self.program.types.compressAllRoots();

        const count = self.program.types.vars.items.len;
        var done = try std.DynamicBitSetUnmanaged.initEmpty(self.allocator, count);
        defer done.deinit(self.allocator);

        var pending: std.ArrayList(Type.TypeVarId) = .empty;
        defer pending.deinit(self.allocator);

        for (0..count) |index| {
            const ty: Type.TypeVarId = @fromBackingInt(@intCast(@as(u32, @intCast(index))));
            if (std.meta.activeTag(self.program.types.get(ty)) != .link) try self.closeCallableSlotsInType(ty, &done, &pending);
        }
    }

    /// Close every unbound callable slot reachable from `ty` to an empty
    /// lambda set, visiting each type not yet `done` once on an explicit
    /// stack.
    fn closeCallableSlotsInType(
        self: *Solver,
        ty: Type.TypeVarId,
        done: *std.DynamicBitSetUnmanaged,
        pending: *std.ArrayList(Type.TypeVarId),
    ) Allocator.Error!void {
        const types = &self.program.types;
        try pending.append(self.allocator, ty);
        while (pending.pop()) |next| {
            const root = types.rootCompressed(next);
            const root_index = @backingInt(root);
            if (done.isSet(root_index)) continue;
            done.set(root_index);

            switch (types.get(root)) {
                // A leaf never materialized its callable slots; finalization's
                // clones create them after this pass, unbound, exactly as the
                // post-solve eager clones always did.
                .mono => {},
                // A delayed image left in a generalized group's types is
                // expanded, if ever, from its scheme node as this pass
                // leaves it.
                .image => {},
                .link => Common.invariant("Lambda Solved root returned a link"),
                .unbound,
                .primitive,
                .zst,
                .hole,
                => {},
                .func => |func| {
                    try self.closeCallableSlot(func.callable, pending);
                    for (0..func.args.count()) |arg_index| try pending.append(self.allocator, types.spanItem(func.args, arg_index));
                    try pending.append(self.allocator, func.ret);
                },
                .list, .box => |elem| try pending.append(self.allocator, elem),
                .tuple => |items| for (0..items.count()) |index| try pending.append(self.allocator, types.spanItem(items, index)),
                .record => |fields| for (0..fields.count()) |index| {
                    const field = types.fieldItem(fields, index);
                    try pending.append(self.allocator, field.ty);
                    if (field.value_ty.get()) |value_ty| try pending.append(self.allocator, value_ty);
                },
                .tag_union => |tags| for (0..tags.count()) |tag_index| {
                    const tag = types.tagItem(tags, tag_index);
                    for (0..tag.payloads.count()) |payload_index| try pending.append(self.allocator, types.spanItem(tag.payloads, payload_index));
                },
                .named => |named| {
                    for (0..named.args.count()) |index| try pending.append(self.allocator, types.spanItem(named.args, index));
                    if (named.backing.get()) |backing| try pending.append(self.allocator, backing.ty);
                },
                .lambda_set => |members| try self.appendCallableCaptureTypes(members, pending),
                .erased => |erased| try self.appendCallableCaptureTypes(erased.members, pending),
            }
        }
    }

    fn closeCallableSlot(
        self: *Solver,
        callable: Type.TypeVarId,
        pending: *std.ArrayList(Type.TypeVarId),
    ) Allocator.Error!void {
        const root = self.program.types.rootCompressed(callable);
        switch (self.program.types.get(root)) {
            .unbound => try self.program.types.set(root, .{ .lambda_set = .empty() }),
            .lambda_set,
            .erased,
            => try pending.append(self.allocator, root),
            .image => {},
            .link,
            .primitive,
            .named,
            .record,
            .tuple,
            .tag_union,
            .list,
            .box,
            .func,
            .zst,
            .hole,
            .mono,
            => Common.invariant("function callable slot resolved to a non-callable type"),
        }
    }

    fn appendCallableCaptureTypes(
        self: *Solver,
        members: Type.Span,
        pending: *std.ArrayList(Type.TypeVarId),
    ) Allocator.Error!void {
        for (0..members.count()) |member_index| {
            const member = self.program.types.memberItem(members, member_index);
            for (0..member.captures.count()) |capture_index| {
                try pending.append(self.allocator, self.program.types.captureItem(member.captures, capture_index).ty);
            }
        }
    }

    /// A suspended expression or statement. Sequential spans retain one cursor,
    /// so their length does not increase either native or continuation depth.
    const ExprFrame = struct {
        node: union(enum) { expr: Lifted.ExprId, stmt: Lifted.StmtId },
        ty: ?Type.TypeVarId = null,
        finish_slot: ?Type.TypeVarId = null,
        cursor: usize = 0,
        branch: usize = 0,
        binding: usize = 0,
        match_phase: enum { bind_pattern, bindings, guard, body, next_branch } = .bind_pattern,
        generated_backing: bool = false,
    };

    const ExprRequest = union(enum) {
        expr: struct {
            id: Lifted.ExprId,
            expected: ?Type.TypeVarId = null,
            generated_backing: bool = false,
        },
        stmt: Lifted.StmtId,
    };

    fn beginExpr(self: *Solver, request: ExprRequest) Allocator.Error!?ExprFrame {
        switch (request) {
            .stmt => |stmt| return .{ .node = .{ .stmt = stmt } },
            .expr => |expr| {
                const slot = if (expr.expected) |expected| try self.expectExprSlot(expr.id, expected) else null;
                const ty = try self.exprSlot(expr.id);
                const index = @backingInt(expr.id);
                if (self.expr_done.isSet(index)) {
                    if (slot) |expected| try self.unify(expected, ty);
                    return null;
                }
                self.expr_done.set(index);
                return .{ .node = .{ .expr = expr.id }, .ty = ty, .finish_slot = slot, .generated_backing = expr.generated_backing };
            },
        }
    }

    fn inferredExpr(self: *Solver, expr: Lifted.ExprId) Type.TypeVarId {
        std.debug.assert(self.expr_done.isSet(@backingInt(expr)));
        return self.program.types.rootCompressed(self.expr_tys[@backingInt(expr)].get().?);
    }

    fn inferExpr(self: *Solver, expr_id: Lifted.ExprId) Allocator.Error!Type.TypeVarId {
        std.debug.assert(self.expr_stack.items.len == 0);
        defer self.expr_stack.clearRetainingCapacity();
        var frame = (try self.beginExpr(.{ .expr = .{ .id = expr_id } })) orelse return self.inferredExpr(expr_id);
        while (true) {
            if (try self.stepExpr(&frame)) |request| {
                if (try self.beginExpr(request)) |child| {
                    try self.expr_stack.append(self.allocator, frame);
                    frame = child;
                }
            } else {
                if (frame.finish_slot) |slot| try self.unify(slot, self.program.types.rootCompressed(frame.ty.?));
                frame = self.expr_stack.pop() orelse break;
            }
        }
        return self.inferredExpr(expr_id);
    }

    /// Resume at the next source-ordered child, after all constraints from the
    /// previous child have been applied. Scope stacks stay live until the
    /// owning expression's last child returns.
    fn stepExpr(self: *Solver, frame: *ExprFrame) Allocator.Error!?ExprRequest {
        const expr_id = switch (frame.node) {
            .expr => |expr| expr,
            .stmt => |stmt_id| {
                const stmt = self.lifted.stmts[@backingInt(stmt_id)];
                if (frame.cursor != 0) {
                    if (stmt == .let_) try self.bindPattern(stmt.let_.pat, self.inferredExpr(stmt.let_.value));
                    if (stmt == .return_) try self.relateReturnedExpr(stmt.return_.value, try self.returnTargetTy(stmt.return_.target));
                    return null;
                }
                frame.cursor = 1;
                switch (stmt) {
                    .uninitialized => |pat| {
                        const pat_ty = try self.lowerTypeFresh(self.lifted.pats[@backingInt(pat)].ty);
                        try self.bindPattern(pat, pat_ty);
                        return null;
                    },
                    .let_ => |let_| return .{ .expr = .{ .id = let_.value } },
                    .expr, .expect, .dbg => |expr| return .{ .expr = .{ .id = expr } },
                    .return_ => |ret| return .{ .expr = .{ .id = ret.value } },
                    .crash, .checked_error => return null,
                }
            },
        };
        const expr = self.lifted.exprs[@backingInt(expr_id)];
        const expected = frame.ty.?;
        const cursor = frame.cursor;
        frame.cursor += 1;

        if (frame.generated_backing) switch (expr.data) {
            .record => |fields| {
                const children = self.lifted.fieldExprSpan(fields);
                return if (cursor < children.len) .{ .expr = .{ .id = children[cursor].value } } else null;
            },
            .record_update => |update| {
                if (cursor == 0) return .{ .expr = .{ .id = update.base } };
                const children = self.lifted.fieldExprSpan(update.fields);
                return if (cursor - 1 < children.len) .{ .expr = .{ .id = children[cursor - 1].value } } else null;
            },
            .tuple, .tag => {
                const children = self.lifted.exprSpan(if (expr.data == .tuple) expr.data.tuple else expr.data.tag.payloads);
                return if (cursor < children.len) .{ .expr = .{ .id = children[cursor] } } else null;
            },
            .comptime_value => |value| {
                return if (cursor == 0) .{ .expr = .{ .id = value.initializer, .generated_backing = true } } else null;
            },
            .nominal => |backing| return if (cursor == 0) .{ .expr = .{ .id = backing, .generated_backing = true } } else null,
            .static_data_candidate => |candidate| switch (candidate.value) {
                .runtime => |runtime| return if (cursor == 0) .{ .expr = .{ .id = runtime, .generated_backing = true } } else null,
                .stored => return null,
            },
            .let_ => |let_| {
                if (cursor == 0) return .{ .expr = .{ .id = let_.value } };
                if (cursor == 1) {
                    try self.bindPattern(let_.bind, self.inferredExpr(let_.value));
                    return .{ .expr = .{ .id = let_.rest, .generated_backing = true } };
                }
                return null;
            },
            .local, .unit, .@"unreachable", .int_lit, .frac_f32_lit, .frac_f64_lit, .dec_lit, .str_lit, .bytes_lit, .typed_boundary, .row_widen, .list, .lambda, .def_ref, .fn_def, .fn_ref, .call_value, .call_proc, .low_level, .field_access, .tuple_access, .structural_eq, .structural_hash, .match_, .if_, .uninitialized, .uninitialized_payload, .if_initialized_payload, .try_sequence, .try_record_sequence, .block, .loop_, .break_, .continue_, .join_point, .jump, .return_, .crash, .checked_error, .comptime_exhaustiveness_failed, .dbg, .expect, .expect_err, .literal_rejected => {},
        };

        switch (expr.data) {
            .local => |local| try self.unify(expected, self.localTy(local)),
            .unit, .int_lit, .frac_f32_lit, .frac_f64_lit, .dec_lit, .str_lit, .bytes_lit, .uninitialized, .uninitialized_payload, .crash, .checked_error, .comptime_exhaustiveness_failed, .@"unreachable" => {},
            .comptime_value => |value| {
                if (cursor == 0) return .{ .expr = .{ .id = value.initializer } };
                try self.unifyComptimeValueRead(expr.ty, expected, value.initializer);
            },
            .static_data_candidate => |candidate| switch (candidate.value) {
                .runtime => |runtime| if (cursor == 0) return .{ .expr = .{ .id = runtime, .expected = expected } },
                .stored => {},
            },
            .typed_boundary => |boundary| {
                if (cursor == 0) return .{ .expr = .{ .id = boundary.value } };
                try self.unify(expected, self.inferredExpr(boundary.value));
            },
            // A row join is a return boundary without control flow: the
            // value's rows and the destination's rows become one row each,
            // so the value already has the destination's representation
            // (design.md "Row Joins").
            .row_widen => |widen| {
                if (cursor == 0) return .{ .expr = .{ .id = widen.value } };
                try self.relateReturnedExpr(widen.value, expected);
            },
            .list => |items| {
                const children = self.lifted.exprSpan(items);
                if (cursor < children.len) return .{ .expr = .{ .id = children[cursor], .expected = try self.listElem(expected) } };
            },
            .tuple => |items| {
                const tys = try self.tupleItemsSpan(expected);
                const children = self.lifted.exprSpan(items);
                if (tys.count() != children.len) Common.invariant("tuple expression arity differs from its checked type");
                if (cursor < children.len) return .{ .expr = .{ .id = children[cursor], .expected = self.program.types.spanItem(tys, cursor) } };
            },
            .record => |fields| {
                const children = self.lifted.fieldExprSpan(fields);
                if (cursor < children.len) {
                    const field = children[cursor];
                    return .{ .expr = .{ .id = field.value, .expected = try self.recordField(expected, field.name) } };
                }
            },
            .record_update => |update| {
                if (cursor == 0) return .{ .expr = .{ .id = update.base } };
                if (cursor == 1) try self.relateRecordUpdate(expected, self.inferredExpr(update.base), update.fields);
                const children = self.lifted.fieldExprSpan(update.fields);
                if (cursor - 1 < children.len) {
                    const field = children[cursor - 1];
                    return .{ .expr = .{ .id = field.value, .expected = try self.recordField(expected, field.name) } };
                }
            },
            .tag => |tag| {
                const tys = try self.tagPayloadsSpanFor(expected, tag.name, expr.ty);
                const children = self.lifted.exprSpan(tag.payloads);
                if (tys.count() != children.len) Common.invariant("tag expression payload arity differs from its checked type");
                if (cursor < children.len) return .{ .expr = .{ .id = children[cursor], .expected = self.program.types.spanItem(tys, cursor) } };
            },
            .nominal => |backing| {
                if (cursor == 0) {
                    if (try self.namedBacking(expected)) |ty| {
                        if (try self.hasBuiltinOwner(expected, .fields) or try self.hasBuiltinOwner(expected, .field)) {
                            return .{ .expr = .{ .id = backing, .generated_backing = true } };
                        }
                        return .{ .expr = .{ .id = backing, .expected = ty } };
                    }
                    return .{ .expr = .{ .id = backing } };
                }
            },
            .let_ => |let_| {
                if (cursor == 0) return .{ .expr = .{ .id = let_.value } };
                if (cursor == 1) {
                    try self.bindPattern(let_.bind, self.inferredExpr(let_.value));
                    return .{ .expr = .{ .id = let_.rest, .expected = expected } };
                }
            },
            .lambda, .def_ref, .fn_def => Common.invariant("pre-lift function expression reached Lambda Solved"),
            .fn_ref => |ref| {
                if (cursor == 0) try self.unify(expected, try self.referenceFnType(expr_id, ref.fn_id));
                return try self.captureRequest(expr_id, ref.fn_id, ref.captures, cursor);
            },
            .call_value => |call| {
                if (cursor == 0) return .{ .expr = .{ .id = call.callee } };
                const func = try self.functionShape(self.inferredExpr(call.callee));
                const args = self.lifted.exprSpan(call.args);
                if (func.args.count() != args.len) Common.invariant("value call arity differs from its checked type");
                if (cursor == 1) try self.unify(expected, func.ret);
                if (cursor - 1 < args.len) return .{ .expr = .{ .id = args[cursor - 1], .expected = self.program.types.spanItem(func.args, cursor - 1) } };
            },
            .call_proc => |call| {
                const args = self.lifted.exprSpan(call.args);
                // A demand-shaped callee's signature holds no function type, so
                // no lambda set crosses the call: its operands and result keep
                // the call's own types (design.md "Specialization By Demand").
                if (call.demand_shaped) {
                    if (call.captures.len != 0) Common.invariant("a demand-shaped call passed captures");
                    if (cursor < args.len) return .{ .expr = .{ .id = args[cursor] } };
                    return null;
                }
                switch (Lifted.directCallee(call)) {
                    .local => |callee| {
                        const func = try self.functionShape(try self.referenceFnType(expr_id, callee));
                        if (func.args.count() != args.len) Common.invariant("procedure call arity differs from its checked type");
                        if (cursor == 0) try self.unify(expected, func.ret);
                        if (cursor < args.len) return .{ .expr = .{ .id = args[cursor], .expected = self.program.types.spanItem(func.args, cursor) } };
                        return try self.captureRequest(expr_id, callee, call.captures, cursor - args.len);
                    },
                }
            },
            .low_level => |call| {
                const args = self.lifted.exprSpan(call.args);
                if (cursor < args.len) return .{ .expr = .{ .id = args[cursor] } };
                const scratch_start = self.span_scratch.items.len;
                defer self.span_scratch.shrinkRetainingCapacity(scratch_start);
                const tys = try self.span_scratch.addManyAsSlice(self.allocator, args.len);
                for (args, tys) |arg, *ty| ty.* = self.inferredExpr(arg);
                try self.bindLowLevelTypes(call.op, expected, self.span_scratch.items[scratch_start..]);
            },
            .field_access => |field| {
                if (cursor == 0) return .{ .expr = .{ .id = field.receiver } };
                var ty = self.inferredExpr(field.receiver);
                const segments = self.lifted.fieldAccessSegmentSpan(field.segments);
                if (segments.len == 0) Common.invariant("field access path had no segments");
                for (segments) |segment| ty = try self.recordField(ty, segment.field);
                try self.unify(expected, ty);
            },
            .tuple_access => |access| {
                if (cursor == 0) return .{ .expr = .{ .id = access.tuple } };
                const items = try self.tupleItemsSpan(self.inferredExpr(access.tuple));
                if (access.elem_index >= items.count()) Common.invariant("tuple access index exceeds tuple arity");
                try self.unify(expected, self.program.types.spanItem(items, access.elem_index));
            },
            .structural_eq => |eq| {
                if (cursor == 0) return .{ .expr = .{ .id = eq.lhs } };
                if (cursor == 1) return .{ .expr = .{ .id = eq.rhs } };
                try self.unify(self.inferredExpr(eq.lhs), self.inferredExpr(eq.rhs));
            },
            .structural_hash => |h| {
                if (cursor == 0) return .{ .expr = .{ .id = h.value } };
                if (cursor == 1) return .{ .expr = .{ .id = h.hasher } };
                try self.unify(expected, self.inferredExpr(h.hasher));
            },
            .match_ => |match| {
                if (cursor == 0) return .{ .expr = .{ .id = match.scrutinee } };
                const branches = self.lifted.branchSpan(match.branches);
                while (frame.branch < branches.len) {
                    const branch = branches[frame.branch];
                    switch (frame.match_phase) {
                        .bind_pattern => {
                            try self.bindPattern(branch.pat, self.inferredExpr(match.scrutinee));
                            frame.binding = 0;
                            frame.match_phase = .bindings;
                        },
                        .bindings => {
                            const bindings = self.lifted.stmtSpan(branch.bindings);
                            if (frame.binding < bindings.len) {
                                const stmt = bindings[frame.binding];
                                frame.binding += 1;
                                return .{ .stmt = stmt };
                            }
                            frame.match_phase = .guard;
                        },
                        .guard => {
                            frame.match_phase = .body;
                            if (branch.guard.get()) |guard| return .{ .expr = .{ .id = guard } };
                        },
                        .body => {
                            frame.match_phase = .next_branch;
                            return .{ .expr = .{ .id = branch.body, .expected = expected } };
                        },
                        .next_branch => {
                            frame.branch += 1;
                            frame.match_phase = .bind_pattern;
                        },
                    }
                }
            },
            .if_ => |if_| {
                const branches = self.lifted.ifBranchSpan(if_.branches);
                if (cursor / 2 < branches.len) {
                    const branch = branches[cursor / 2];
                    return .{ .expr = if (cursor % 2 == 0) .{ .id = branch.cond } else .{ .id = branch.body, .expected = expected } };
                }
                if (cursor == 2 * branches.len) return .{ .expr = .{ .id = if_.final_else, .expected = expected } };
            },
            .if_initialized_payload => |payload| {
                if (cursor == 0) return .{ .expr = .{ .id = payload.cond } };
                if (cursor == 1) {
                    _ = self.localTy(payload.payload);
                    return .{ .expr = .{ .id = payload.initialized, .expected = expected } };
                }
                if (cursor == 2) return .{ .expr = .{ .id = payload.uninitialized, .expected = expected } };
            },
            .try_sequence, .try_record_sequence => {
                const input = if (expr.data == .try_sequence) expr.data.try_sequence.try_expr else expr.data.try_record_sequence.try_expr;
                if (cursor == 0) return .{ .expr = .{ .id = input } };
                if (cursor == 1) {
                    const content = try self.shapeContent(self.inferredExpr(input));
                    if (content != .tag_union) Common.invariant("try sequence input was not a Try tag union");
                    var ok_ty: ?Type.TypeVarId = null;
                    var err_tag: ?Type.Tag = null;
                    for (0..content.tag_union.count()) |index| {
                        const tag = self.program.types.tagItem(content.tag_union, index);
                        const name = self.lifted.names.tagLabelText(tag.name);
                        if (std.mem.eql(u8, name, "Ok") or std.mem.eql(u8, name, "Err")) {
                            if (tag.payloads.count() != 1) Common.invariant("try sequence tag had unexpected payload arity");
                            if (std.mem.eql(u8, name, "Ok")) ok_ty = self.program.types.spanItem(tag.payloads, 0) else err_tag = tag;
                        }
                    }
                    const ok = ok_ty orelse Common.invariant("try sequence input had no Ok tag");
                    const target = if (expr.data == .try_sequence) expr.data.try_sequence.err_target else expr.data.try_record_sequence.err_target;
                    if (expr.data == .try_sequence) {
                        try self.unify(self.localTy(expr.data.try_sequence.ok_local), ok);
                    } else {
                        const seq = expr.data.try_record_sequence;
                        try self.unify(self.localTy(seq.value_local), try self.recordField(ok, seq.value_field));
                        try self.unify(self.localTy(seq.rest_local), try self.recordField(ok, seq.rest_field));
                    }
                    const error_tag = err_tag orelse Common.invariant("try sequence input had no Err tag");
                    const error_ty = self.program.types.spanItem(error_tag.payloads, 0);
                    if (target) |id| {
                        const params = self.activeJoinPoint(id).params;
                        if (params.count() != 1) Common.invariant("try sequence error target did not have one parameter");
                        try self.unify(self.program.types.spanItem(params, 0), error_ty);
                    } else {
                        // Inline propagation forwards this payload into the
                        // result just as a shared error continuation does.
                        // Later row joins must change both representations.
                        const output_payloads = try self.tagPayloadsSpanFor(expected, error_tag.name, expr.ty);
                        if (output_payloads.count() != 1) Common.invariant("try sequence result Err tag had unexpected payload arity");
                        try self.unify(self.program.types.spanItem(output_payloads, 0), error_ty);
                    }
                    const body = if (expr.data == .try_sequence) expr.data.try_sequence.ok_body else expr.data.try_record_sequence.ok_body;
                    return .{ .expr = .{ .id = body, .expected = expected } };
                }
            },
            .block => |block| {
                const statements = self.lifted.stmtSpan(block.statements);
                if (cursor < statements.len) return .{ .stmt = statements[cursor] };
                if (cursor == statements.len) return .{ .expr = .{ .id = block.final_expr, .expected = expected } };
            },
            .loop_ => |loop| {
                const params = self.lifted.typedLocalSpan(loop.params);
                const initials = self.lifted.exprSpan(loop.initial_values);
                if (params.len != initials.len) Common.invariant("loop parameter count differs from initial value count");
                if (cursor < params.len) return .{ .expr = .{ .id = initials[cursor], .expected = self.localTy(params[cursor].local) } };
                if (cursor == params.len) {
                    const tys = try self.program.types.addSpanSlots(params.len);
                    for (params, tys.slots) |param, *ty| ty.* = self.localTy(param.local);
                    try self.loop_results.append(self.allocator, expected);
                    try self.loop_params.append(self.allocator, tys.span);
                    return .{ .expr = .{ .id = loop.body, .expected = expected } };
                }
                _ = self.loop_params.pop();
                _ = self.loop_results.pop();
            },
            .break_ => |value| {
                if (cursor == 0) if (value) |child| return .{ .expr = .{ .id = child, .expected = self.currentLoopResult() } };
            },
            .continue_ => |cont| {
                const params = self.currentLoopParams();
                const values = self.lifted.exprSpan(cont.values);
                if (params.count() != values.len) Common.invariant("continue value count differs from loop parameter count");
                if (cursor < values.len) return .{ .expr = .{ .id = values[cursor], .expected = self.program.types.spanItem(params, cursor) } };
            },
            .join_point => |join| {
                if (cursor == 0) {
                    const params = self.lifted.typedLocalSpan(join.params);
                    const tys = try self.program.types.addSpanSlots(params.len);
                    for (params, tys.slots) |param, *ty| ty.* = self.localTy(param.local);
                    try self.join_points.append(self.allocator, .{ .id = join.id, .params = tys.span });
                    return .{ .expr = .{ .id = join.body, .expected = expected } };
                }
                if (cursor == 1) return .{ .expr = .{ .id = join.remainder, .expected = expected } };
                _ = self.join_points.pop();
            },
            .jump => |jump| {
                const params = self.activeJoinPoint(jump.target).params;
                const args = self.lifted.exprSpan(jump.args);
                if (params.count() != args.len) Common.invariant("jump argument count differs from join-point parameter count");
                if (cursor < args.len) return .{ .expr = .{ .id = args[cursor], .expected = self.program.types.spanItem(params, cursor) } };
                const loop_params = self.lifted.typedLocalSpan(jump.loop_params);
                const values = self.lifted.exprSpan(jump.loop_values);
                if (loop_params.len != values.len) Common.invariant("jump loop-update parameter count differs from value count");
                if (cursor - args.len < values.len) return .{ .expr = .{ .id = values[cursor - args.len], .expected = self.localTy(loop_params[cursor - args.len].local) } };
            },
            .return_ => |ret| {
                if (cursor == 0) return .{ .expr = .{ .id = ret.value } };
                try self.relateReturnedExpr(ret.value, try self.returnTargetTy(ret.target));
            },
            .dbg, .expect => |child| {
                if (cursor == 0) return .{ .expr = .{ .id = child } };
            },
            .expect_err => |err| {
                if (cursor == 0) return .{ .expr = .{ .id = err.msg } };
            },
            .literal_rejected => |rejected| {
                if (cursor == 0) return .{ .expr = .{ .id = rejected.msg } };
            },
        }
        return null;
    }

    /// Every returned value that reaches its destination
    /// (`Mono.returnedValueArrives`) is unified with it: a tag row the value
    /// carries and the row it flows into become one row holding both rows'
    /// tags, so the value already has the destination's representation and
    /// nothing converts it (design.md "Row Joins").
    fn relateReturnedExpr(self: *Solver, value: Lifted.ExprId, target: Type.TypeVarId) Allocator.Error!void {
        if (!Mono.returnedValueArrives(&self.lifted, value)) return;
        try self.unify(self.inferredExpr(value), target);
    }

    /// Only unchanged fields flow from the base. Replacement fields may have
    /// distinct specialized representations and callable sets.
    fn relateRecordUpdate(self: *Solver, result: Type.TypeVarId, base: Type.TypeVarId, updates: Lifted.Span(Lifted.FieldExpr)) Allocator.Error!void {
        const result_content = try self.shapeContent(result);
        const base_content = try self.shapeContent(base);
        if (result_content != .record or base_content != .record) Common.invariant("record update had a non-record type");
        const result_fields = result_content.record;
        const base_fields = base_content.record;
        if (result_fields.count() != base_fields.count()) Common.invariant("record update changed its field names");
        for (0..result_fields.count()) |index| {
            const result_field = self.program.types.fieldItem(result_fields, index);
            const base_field = self.program.types.fieldItem(base_fields, index);
            if (result_field.name != base_field.name) Common.invariant("record update changed its ordered field names");
            const replaced = for (self.lifted.fieldExprSpan(updates)) |field| {
                if (field.name == result_field.name) break true;
            } else false;
            if (!replaced) try self.unify(result_field.ty, base_field.ty);
        }
    }

    fn captureRequest(self: *Solver, expr_id: Lifted.ExprId, fn_id: Lifted.FnId, span: Lifted.Span(Lifted.CaptureOperand), index: usize) Allocator.Error!?ExprRequest {
        const captures = self.liftedCapturesForFn(fn_id);
        const operands = self.lifted.captureOperandSpan(span);
        if (captures.len != operands.len) Common.invariant("capture operand count differs from its target");
        if (index == operands.len) return null;
        if (operands[index].id != self.lifted.captureIdOfLocal(captures[index].local)) Common.invariant("capture operand CaptureId did not match its slot");
        return .{ .expr = .{ .id = operands[index].value, .expected = try self.referenceVarType(expr_id, fn_id, self.localTy(captures[index].local)) } };
    }

    fn bindPattern(self: *Solver, pat_id: Lifted.PatId, value_ty: Type.TypeVarId) Allocator.Error!void {
        try self.runPatternBinds(.{ .pattern = .{ .pat = pat_id, .value_ty = value_ty } });
    }

    /// One pending step of binding a pattern.
    const PatternBind = union(enum) {
        /// Bind a pattern against the value type it matches.
        pattern: struct { pat: Lifted.PatId, value_ty: Type.TypeVarId },
        /// Bind a pattern at its own type.
        at_type: struct { pat: Lifted.PatId, ty: Type.TypeVarId },
        /// Bind the next subpattern of a destructuring pattern.
        child: PatternChildren,
    };

    const PatternChildren = struct {
        pat: Lifted.PatId,
        ty: Type.TypeVarId,
        index: usize = 0,
        /// A tuple's item types or a tag's payload types.
        component_tys: Type.Span = undefined,
        /// A list's element type.
        elem_ty: Type.TypeVarId = undefined,
    };

    /// Bind patterns on an explicit stack, so pattern nesting never becomes
    /// native call depth. Each subpattern is bound, and each subpattern's
    /// type is read, in the order a direct recursive binding did.
    fn runPatternBinds(self: *Solver, root: PatternBind) Allocator.Error!void {
        var pending: std.ArrayList(PatternBind) = .empty;
        defer pending.deinit(self.allocator);
        try pending.append(self.allocator, root);
        while (pending.pop()) |step| switch (step) {
            .pattern => |bind| {
                const index = @backingInt(bind.pat);
                if (self.generated_backing_pats.isSet(index)) {
                    const pat_ty = self.pat_tys[index].get() orelse Common.invariant("generated backing pattern was marked before its type was assigned");
                    try self.unifyGeneratedOpaqueBacking(pat_ty, bind.value_ty);
                    continue;
                }
                const pat_ty = try self.expectPat(bind.pat, bind.value_ty);
                try pending.append(self.allocator, .{ .at_type = .{ .pat = bind.pat, .ty = pat_ty } });
            },
            .at_type => |bind| try self.bindPatternNode(bind.pat, bind.ty, &pending),
            .child => |children| {
                var next = children;
                const child = try self.nextPatternChild(&next) orelse continue;
                try pending.append(self.allocator, .{ .child = next });
                try pending.append(self.allocator, .{ .pattern = child });
            },
        };
    }

    /// Bind a pattern's own variables at `pat_ty` and queue its subpatterns.
    fn bindPatternNode(
        self: *Solver,
        pat_id: Lifted.PatId,
        pat_ty: Type.TypeVarId,
        pending: *std.ArrayList(PatternBind),
    ) Allocator.Error!void {
        const pat = self.lifted.pats[@backingInt(pat_id)];
        var children = PatternChildren{ .pat = pat_id, .ty = pat_ty };
        switch (pat.data) {
            .bind => |local| return try self.unify(self.localTy(local), pat_ty),
            .wildcard,
            .int_lit,
            .dec_lit,
            .frac_f32_lit,
            .frac_f64_lit,
            .str_lit,
            => return,
            .as => |as| {
                try self.unify(self.localTy(as.local), pat_ty);
                return try pending.append(self.allocator, .{ .pattern = .{ .pat = as.pattern, .value_ty = pat_ty } });
            },
            .str_pattern, .record => {},
            .tuple => |items| {
                children.component_tys = try self.tupleItemsSpan(pat_ty);
                if (children.component_tys.count() != self.lifted.patSpan(items).len) Common.invariant("tuple pattern arity differs from its checked type");
            },
            .list => children.elem_ty = try self.listElem(pat_ty),
            .tag => |tag| {
                children.component_tys = try self.tagPayloadsSpanFor(pat_ty, tag.name, pat.ty);
                if (children.component_tys.count() != self.lifted.patSpan(tag.payloads).len) Common.invariant("tag pattern payload arity differs from its checked type");
            },
            .nominal => |backing| {
                if (try self.hasBuiltinOwner(pat_ty, .fields) or try self.hasBuiltinOwner(pat_ty, .field)) {
                    const backing_index = @backingInt(backing);
                    if (self.generated_backing_pats.isSet(backing_index)) return;
                    self.generated_backing_pats.set(backing_index);
                    const backing_ty = try self.lowerTypeFresh(self.lifted.pats[backing_index].ty);
                    self.pat_tys[backing_index] = .of(backing_ty);
                    return try pending.append(self.allocator, .{ .at_type = .{ .pat = backing, .ty = backing_ty } });
                }
                const backing_ty = try self.namedBacking(pat_ty) orelse pat_ty;
                return try pending.append(self.allocator, .{ .pattern = .{ .pat = backing, .value_ty = backing_ty } });
            },
        }
        try pending.append(self.allocator, .{ .child = children });
    }

    /// The next subpattern of a destructuring pattern with the type it is
    /// bound against, advancing `children`; null after the last.
    fn nextPatternChild(self: *Solver, children: *PatternChildren) Allocator.Error!?@FieldType(PatternBind, "pattern") {
        const pat = self.lifted.pats[@backingInt(children.pat)];
        const index = children.index;
        children.index += 1;
        switch (pat.data) {
            .str_pattern => |str| {
                const steps = self.lifted.strPatternStepSpan(str.steps);
                var step_index = index;
                while (step_index < steps.len) : (step_index += 1) {
                    if (steps[step_index].capture.get()) |capture| {
                        children.index = step_index + 1;
                        return .{ .pat = capture, .value_ty = children.ty };
                    }
                }
                return null;
            },
            .record => |fields| {
                const destructs = self.lifted.recordDestructSpan(fields);
                if (index == destructs.len) return null;
                const field = destructs[index];
                return .{ .pat = field.pattern, .value_ty = try self.recordField(children.ty, field.name) };
            },
            .tuple => |items| {
                const pats = self.lifted.patSpan(items);
                if (index == pats.len) return null;
                return .{ .pat = pats[index], .value_ty = self.program.types.spanItem(children.component_tys, index) };
            },
            .list => |list| {
                const pats = self.lifted.patSpan(list.patterns);
                if (index < pats.len) return .{ .pat = pats[index], .value_ty = children.elem_ty };
                // A captured rest is itself a list with the same element type.
                if (index == pats.len) if (list.rest.get()) |rest| if (rest.pattern.get()) |rest_pattern| return .{ .pat = rest_pattern, .value_ty = children.ty };
                return null;
            },
            .tag => |tag| {
                const payloads = self.lifted.patSpan(tag.payloads);
                if (index == payloads.len) return null;
                return .{ .pat = payloads[index], .value_ty = self.program.types.spanItem(children.component_tys, index) };
            },
            .bind, .wildcard, .int_lit, .dec_lit, .frac_f32_lit, .frac_f64_lit, .str_lit, .as, .nominal => Common.invariant("pattern without subpattern children resumed its children"),
        }
    }

    fn unifyGeneratedOpaqueBacking(self: *Solver, generated_ty: Type.TypeVarId, expected_ty: Type.TypeVarId) Allocator.Error!void {
        const generated = self.program.types.rootCompressed(generated_ty);
        const expected = self.program.types.rootCompressed(expected_ty);
        if (generated == expected) return;
        // The caller reached this path only through the backing pattern of a
        // `Fields` or `Field` nominal, whose backing is compiler-generated.
        // Preserve that explicit generated backing deterministically;
        // structural size is not an authority signal.
        try self.program.types.setLink(expected, generated);
    }

    fn expectExpr(self: *Solver, expr_id: Lifted.ExprId, expected: Type.TypeVarId) Allocator.Error!Type.TypeVarId {
        const slot = try self.expectExprSlot(expr_id, expected);
        const inferred = try self.inferExpr(expr_id);
        try self.unify(slot, inferred);
        return self.program.types.rootCompressed(slot);
    }

    fn exprSlot(self: *Solver, expr_id: Lifted.ExprId) Allocator.Error!Type.TypeVarId {
        const index = @backingInt(expr_id);
        if (self.expr_tys[index].get()) |ty| return ty;

        const expr = self.lifted.exprs[index];
        const tag = std.meta.activeTag(expr.data);
        const ty = if (tag == .local)
            self.localTy(expr.data.local)
        else if (tag == .fn_ref)
            try self.referenceFnType(expr_id, expr.data.fn_ref.fn_id)
        else if (tag == .call_proc and !expr.data.call_proc.demand_shaped)
            switch (Lifted.directCallee(expr.data.call_proc)) {
                .local => |callee| (try self.functionShape(try self.referenceFnType(expr_id, callee))).ret,
            }
        else
            try self.lowerTypeFresh(expr.ty);
        self.expr_tys[index] = .of(ty);
        return ty;
    }

    fn expectExprSlot(self: *Solver, expr_id: Lifted.ExprId, expected: Type.TypeVarId) Allocator.Error!Type.TypeVarId {
        const index = @backingInt(expr_id);
        if (self.expr_tys[index].get()) |ty| {
            try self.unify(ty, expected);
            return self.program.types.rootCompressed(ty);
        }

        const expr = self.lifted.exprs[index];
        const tag = std.meta.activeTag(expr.data);
        const ty = if (tag == .local)
            self.localTy(expr.data.local)
        else if (tag == .fn_ref)
            try self.referenceFnType(expr_id, expr.data.fn_ref.fn_id)
        else
            expected;
        try self.unify(ty, expected);
        self.expr_tys[index] = .of(ty);
        return self.program.types.rootCompressed(ty);
    }

    fn expectPat(self: *Solver, pat_id: Lifted.PatId, expected: Type.TypeVarId) Allocator.Error!Type.TypeVarId {
        const index = @backingInt(pat_id);
        if (self.pat_tys[index].get()) |ty| {
            try self.unify(ty, expected);
            return self.program.types.rootCompressed(ty);
        }

        const pat = self.lifted.pats[index];
        const tag = std.meta.activeTag(pat.data);
        const ty = if (tag == .bind)
            self.localTy(pat.data.bind)
        else if (tag == .as)
            self.localTy(pat.data.as.local)
        else
            expected;
        try self.unify(ty, expected);
        self.pat_tys[index] = .of(ty);
        return self.program.types.rootCompressed(ty);
    }

    fn functionShape(self: *Solver, ty: Type.TypeVarId) Allocator.Error!FunctionShape {
        const content = try self.shapeContent(ty);
        if (std.meta.activeTag(content) != .func) Common.invariant("call expression had a non-function checked type");
        return .{ .args = content.func.args, .callable = content.func.callable, .ret = content.func.ret };
    }

    fn liftedCapturesForFn(self: *Solver, fn_id: Lifted.FnId) []const Lifted.TypedLocal {
        return self.lifted.typedLocalSpan(self.lifted.fns[@backingInt(fn_id)].captures);
    }

    fn localTy(self: *Solver, local: Lifted.LocalId) Type.TypeVarId {
        return self.local_tys.get(@backingInt(local));
    }

    /// The enclosing function's solved return slot, carried from where its
    /// return context was entered. The return's own Monotype target only
    /// cross-checks it in debug builds.
    fn returnTargetTy(self: *Solver, target: MonoType.TypeId) Allocator.Error!Type.TypeVarId {
        if (self.return_contexts.items.len == 0) Common.invariant("return expression reached Lambda Solved outside a function");
        const context = self.return_contexts.items[self.return_contexts.items.len - 1];
        if (@import("builtin").mode == .debug and !try self.sameMonoType(target, context.mono_ret)) {
            Common.invariant("return target type differed from enclosing function return type");
        }
        return context.solved_ret;
    }

    fn sameMonoType(self: *Solver, a: MonoType.TypeId, b: MonoType.TypeId) Allocator.Error!bool {
        if (a == b) return true;
        return try self.lifted.types.typeEql(self.allocator, self.lifted.names, a, b);
    }

    fn currentLoopResult(self: *Solver) Type.TypeVarId {
        if (self.loop_results.items.len == 0) Common.invariant("break expression reached Lambda Solved outside a loop");
        return self.loop_results.items[self.loop_results.items.len - 1];
    }

    fn currentLoopParams(self: *Solver) Type.Span {
        if (self.loop_params.items.len == 0) Common.invariant("continue expression reached Lambda Solved outside a loop");
        return self.loop_params.items[self.loop_params.items.len - 1];
    }

    fn activeJoinPoint(self: *Solver, id: Lifted.JoinPointId) ActiveJoinPoint {
        var index = self.join_points.items.len;
        while (index > 0) {
            index -= 1;
            const join_point = self.join_points.items[index];
            if (join_point.id == id) return join_point;
        }
        Common.invariant("jump expression referenced a join point outside its lexical scope");
    }

    fn markErasedCallablesReachedByType(self: *Solver, ty: Type.TypeVarId) Allocator.Error!void {
        self.countWork(.erasure_queries, 1);
        const epoch = self.program.types.analysis_changes.epoch;
        if (self.erased_reachability_epoch != epoch) {
            self.erased_reachability.clearRetainingCapacity();
            self.erased_reachability_epoch = epoch;
        }
        if (self.erased_reachability.contains(self.program.types.rootCompressed(ty))) {
            self.countWork(.erasure_cache_hits, 1);
            return;
        }
        var visited = self.solved_set_pool.acquire();
        defer self.solved_set_pool.release(&visited);
        try self.markErasedCallablesReachedByTypeInner(ty, &visited);
        // A walk that performed unification or expanded a leaf keeps no
        // certificate. Only a completed walk over an unchanged graph proves
        // that every visited root already has the marking's entire effect.
        if (self.program.types.analysis_changes.epoch == epoch) {
            var roots = visited.keyIterator();
            while (roots.next()) |root| try self.erased_reachability.put(self.allocator, root.*, {});
        }
    }

    /// Erase every function held by a box written from `start` on in
    /// `program.types.boxes`, including a box whose type no operation of this
    /// program touches and whose callable slots would otherwise close as empty
    /// lambda sets. A specialization request whose function types all sit
    /// inside a `Box` is closed, so its key must name the same solved types in
    /// every program. One traversal covers every box: marking a root twice
    /// changes nothing, and a callable-free leaf ends the walk where it
    /// stands. Expanding a leaf may materialize more boxes, so the bound is
    /// re-read every iteration.
    fn eraseCallablesHeldByBoxes(self: *Solver, start: usize) Allocator.Error!void {
        var visited = self.solved_set_pool.acquire();
        defer self.solved_set_pool.release(&visited);
        var index: usize = start;
        while (index < self.program.types.boxes.items.len) : (index += 1) {
            const ty = self.program.types.boxes.items[index];
            const content = self.program.types.get(ty);
            if (std.meta.activeTag(content) == .box) try self.markErasedCallablesReachedByTypeInner(content.box, &visited);
        }
    }

    /// Marking a root erases every callable it reaches, and marking it again
    /// in the same traversal changes nothing, so each root is visited once.
    /// Types are visited in preorder on an explicit stack.
    fn markErasedCallablesReachedByTypeInner(
        self: *Solver,
        ty: Type.TypeVarId,
        visited: *collections.DenseMap(Type.TypeVarId, void),
    ) Allocator.Error!void {
        const types = &self.program.types;
        var pending: std.ArrayList(Type.TypeVarId) = .empty;
        defer pending.deinit(self.allocator);
        try pending.append(self.allocator, ty);
        while (pending.pop()) |next| {
            const root = types.rootCompressed(next);
            if ((try visited.getOrPut(root)).found_existing) continue;
            if (self.erased_reachability_epoch == types.analysis_changes.epoch and self.erased_reachability.contains(root)) {
                self.countWork(.erasure_cache_hits, 1);
                continue;
            }
            self.countWork(.erasure_nodes, 1);

            const content = types.get(root);
            const resolved = if (std.meta.activeTag(content) == .mono)
                // Callable-free leaves contain nothing this walk could mark.
                if (self.contains_callable.isSet(@backingInt(content.mono.id)))
                    try self.expandMonoRoot(root, content.mono)
                else
                    continue
            else if (content == .image)
                try self.expandImage(root)
            else
                content;
            // Children are pushed last-first so the first child is visited
            // next.
            const children_start = pending.items.len;
            switch (resolved) {
                .mono, .image => Common.invariant("lazy leaf reached erased-callable marking unexpanded"),
                .link => Common.invariant("Lambda Solved root returned a link"),
                .unbound, .primitive, .zst, .hole => {},
                .erased => |erased| try self.appendCallableCaptureTypes(erased.members, &pending),
                .func => |func| {
                    // An erased callable already has this marking's effect.
                    if ((try self.resolvedContent(func.callable)) != .erased) {
                        const erased = try types.add(.{ .erased = .{
                            .source_fn_ty = try self.solvedTypeDigest(root),
                            .members = .empty(),
                            .abi_fn = root,
                        } });
                        try self.unify(func.callable, erased);
                    }
                    for (0..func.args.count()) |index| try pending.append(self.allocator, types.spanItem(func.args, index));
                    try pending.append(self.allocator, func.ret);
                },
                .list, .box => |elem| try pending.append(self.allocator, elem),
                .tuple => |items| for (0..items.count()) |index| try pending.append(self.allocator, types.spanItem(items, index)),
                .record => |fields| for (0..fields.count()) |index| {
                    const field = types.fieldItem(fields, index);
                    try pending.append(self.allocator, field.ty);
                    if (field.value_ty.get()) |value_ty| try pending.append(self.allocator, value_ty);
                },
                .tag_union => |tags| for (0..tags.count()) |tag_index| {
                    const tag = types.tagItem(tags, tag_index);
                    for (0..tag.payloads.count()) |payload_index| try pending.append(self.allocator, types.spanItem(tag.payloads, payload_index));
                },
                .named => |named| {
                    for (0..named.args.count()) |index| try pending.append(self.allocator, types.spanItem(named.args, index));
                    if (named.backing.get()) |backing| try pending.append(self.allocator, backing.ty);
                },
                .lambda_set => |members| try self.appendCallableCaptureTypes(members, &pending),
            }
            std.mem.reverse(Type.TypeVarId, pending.items[children_start..]);
        }
    }

    /// New lazy leaf for a lifted Monotype. Each use owns its var; the leaf
    /// materializes one level at a time as unification or shape reads touch
    /// it, and `finalizeMonoLeaves` replaces whatever survives solving.
    fn monoLeaf(self: *Solver, ty: MonoType.TypeId) Allocator.Error!Type.TypeVarId {
        const leaf = try self.program.types.add(.{ .mono = .{ .id = ty } });
        try self.leaf_origins.put(leaf, ty);
        return leaf;
    }

    fn lowerTypeFresh(self: *Solver, ty: MonoType.TypeId) Allocator.Error!Type.TypeVarId {
        return try self.monoLeaf(ty);
    }

    const MonoLeaf = std.meta.fieldInfo(Type.Content, .mono).type;

    /// Materialize a lazy leaf's root one level in place: children become new
    /// leaves and function callable slots start unbound. The leaf's clone
    /// context ties recursive back-references to their existing vars, so a
    /// recursive Monotype materializes as a cyclic graph with one var per
    /// type of each instance of its cycle. A leaf that lies on a cycle and
    /// has no context yet begins a new instance of that cycle; any other
    /// leaf without a context expands in none, since nothing beneath it can
    /// lead back to it (`TypeCloner.existingClone`).
    fn expandMonoRoot(self: *Solver, root: Type.TypeVarId, leaf: MonoLeaf) Allocator.Error!Type.Content {
        self.countWork(.expansions, 1);
        // A leaf's parts belong to whoever owns the leaf, whichever group's
        // solving first reads them.
        const outer_owner = self.program.types.current_owner;
        self.program.types.current_owner = self.program.types.ownerOf(root);
        defer self.program.types.current_owner = outer_owner;
        const sharing = self.leafSharing(leaf.id);
        const ctx: collections.OptionalU32 = if (leaf.ctx != .none) leaf.ctx else switch (sharing) {
            .shared => .some(try self.sharedLeafContext()),
            .positional => .none,
            .context => if (self.cycle_components[@backingInt(leaf.id)] != .none)
                .some(try self.newLeafContext())
            else
                .none,
        };
        if (sharing != .positional) if (ctx.get()) |context| {
            if (self.leaf_contexts.items[context].get(leaf.id)) |existing| {
                const existing_root = self.program.types.rootCompressed(existing);
                if (existing_root != root) {
                    try self.program.types.setLink(root, existing_root);
                    return try self.resolvedContentAt(existing_root);
                }
            } else {
                try self.leaf_contexts.items[context].put(leaf.id, root);
            }
        };
        var cloner = TypeCloner.init(self);
        cloner.lazy_ctx = ctx;
        cloner.lazy_parent = .some(leaf.id);
        defer cloner.deinit();
        const mono_content = self.lifted.types.get(leaf.id);
        // Only type arguments need ties to occurrences in the backing. A
        // non-generic named type has no such ties to preserve, and a
        // clone-invariant one has no occurrence a tie could change.
        cloner.arg_scope = if (mono_content == .named and !self.isCloneInvariant(leaf.id))
            if (mono_content.named.args.len == 0) null else .{ .id = try self.newArgScope(), .registers = true }
        else if (self.leaf_arg_scopes.get(root)) |scope|
            .{ .id = scope, .registers = false }
        else
            null;
        const content = try cloner.lowerContent(mono_content);
        try self.program.types.set(root, content);
        self.registerNamedBacking(content);
        return content;
    }

    /// Whether clones of this Monotype carry no callable slot.
    fn isCallableFree(self: *const Solver, ty: MonoType.TypeId) bool {
        return !self.contains_callable.isSet(@backingInt(ty));
    }

    /// Whether every clone of this Monotype solves identically: it is
    /// callable-free and no row join can change a row it holds, so
    /// unification never changes it and one shared clone serves every use.
    fn isCloneInvariant(self: *const Solver, ty: MonoType.TypeId) bool {
        const raw_id = @backingInt(ty);
        return self.isCallableFree(ty) and (!self.contains_tag_row.isSet(raw_id) or !self.row_joined.isSet(raw_id));
    }

    /// A shared clone that holds a tag row: one var stands for every
    /// occurrence, so it must only ever meet instances of its own Monotype.
    fn isSharedRowClone(self: *const Solver, ty: MonoType.TypeId) bool {
        return self.contains_tag_row.isSet(@backingInt(ty)) and self.isCloneInvariant(ty);
    }

    /// How the lazy leaves of one Monotype relate to each other.
    const LeafSharing = enum {
        /// Clone-invariant: one clone, in the shared context, serves every
        /// occurrence in the program.
        shared,
        /// Callable-free, holding a tag row a row join can change, and
        /// reaching no cycle: each occurrence is its own clone, in no
        /// context. Rows join where values flow (design.md "Row Joins"), and
        /// two occurrences of one Monotype are two positions whose values flow
        /// to different places; tying them would join every row either
        /// reaches. No cycle can lead back to the occurrence, so nothing needs
        /// the tie.
        positional,
        /// Callable-bearing, or a row that reaches a cycle: occurrences within
        /// one clone context are one clone. A context instantiates one cycle,
        /// which ties a
        /// recursive type's back-references to the var they recur into; an
        /// occurrence on no cycle with its parent is its own clone, for the
        /// same reason a positional one is: callable slots join where values
        /// flow.
        context,
    };

    fn leafSharing(self: *const Solver, ty: MonoType.TypeId) LeafSharing {
        if (self.isCloneInvariant(ty)) return .shared;
        if (self.isCallableFree(ty) and !self.reaches_cycle.isSet(@backingInt(ty))) return .positional;
        return .context;
    }

    /// Give a build lists from the pool, or empty ones.
    fn acquireCloneLists(self: *Solver, build: *TypeCloner.CloneBuild) void {
        const lists = self.spare_clone_lists.pop() orelse TypeCloner.CloneLists{};
        build.parts = lists.parts;
        build.results = lists.results;
        build.spans = lists.spans;
    }

    /// Keep a build's lists for the next build; when the pool cannot grow,
    /// their capacity is released instead.
    fn releaseCloneLists(self: *Solver, build: *TypeCloner.CloneBuild) void {
        var lists = TypeCloner.CloneLists{ .parts = build.parts, .results = build.results, .spans = build.spans };
        build.parts = .empty;
        build.results = .empty;
        build.spans = .empty;
        lists.parts.clearRetainingCapacity();
        lists.results.clearRetainingCapacity();
        lists.spans.clearRetainingCapacity();
        self.spare_clone_lists.append(self.allocator, lists) catch lists.deinit(self.allocator);
    }

    /// The shared leaf context's var for a clone-invariant Monotype once
    /// solving has expanded it; null for a Monotype with no shared leaf or
    /// whose shared leaf is still lazy.
    fn expandedSharedLeaf(self: *const Solver, ty: MonoType.TypeId) ?Type.TypeVarId {
        const ctx = self.shared_leaf_context orelse return null;
        const leaf = self.leaf_contexts.items[ctx].get(ty) orelse return null;
        const root = self.program.types.rootCompressed(leaf);
        if (self.program.types.get(root) == .mono) return null;
        return root;
    }

    /// The one clone context every callable-free leaf materializes in.
    fn sharedLeafContext(self: *Solver) Allocator.Error!u32 {
        if (self.shared_leaf_context) |shared| return shared;
        const index = try self.newLeafContext();
        self.shared_leaf_context = index;
        return index;
    }

    fn newArgScope(self: *Solver) Allocator.Error!u32 {
        const index: u32 = @intCast(self.arg_scopes.items.len);
        try self.arg_scopes.append(self.allocator, ArgumentScope.init(self.allocator));
        return index;
    }

    fn newLeafContext(self: *Solver) Allocator.Error!u32 {
        const index: u32 = @intCast(self.leaf_contexts.items.len);
        try self.leaf_contexts.append(self.allocator, collections.DenseMap(MonoType.TypeId, Type.TypeVarId).init(self.allocator));
        return index;
    }

    fn registerNamedBacking(self: *Solver, content: Type.Content) void {
        if (content == .named) {
            if (content.named.backing.get()) |backing| self.program.types.markNamedBacking(backing.ty);
        }
    }

    fn resolvedContentAt(self: *Solver, root: Type.TypeVarId) Allocator.Error!Type.Content {
        const content = self.program.types.get(root);
        return switch (content) {
            // A scheme leaf is read through a fresh leaf of its own, as an
            // instantiation reads it, for the same reason.
            .mono => |leaf| if (self.isSealedSchemeNode(root)) blk: {
                const copy = try self.monoLeaf(leaf.id);
                break :blk try self.expandMonoRoot(copy, self.program.types.get(copy).mono);
            } else try self.expandMonoRoot(root, leaf),
            // A reader of a generalized group's types must leave them as
            // generalization found them, so it reads a delayed image there
            // without storing what it read.
            .image => |image| if (self.imageIsSealed(image.inst))
                try self.substituteContent(self.program.types.get(image.node), image.inst)
            else
                try self.expandImage(root),
            .link, .unbound, .primitive, .named, .record, .tuple, .tag_union, .list, .box, .func, .lambda_set, .erased, .zst, .hole => content,
        };
    }

    /// Whether the images of `inst` live in the types of a generalized group
    /// that has finished: every later reader reads those types through a
    /// further instantiation, so nothing expands or relates an image there.
    /// A generalized group nothing instantiated keeps its own types, which
    /// instance discovery opens for expansion (`opened_groups`).
    fn imageIsSealed(self: *const Solver, inst: Type.InstId) bool {
        const home = self.program.poly.row(inst).home;
        if (self.current_group == home) return false;
        if (self.opened_groups.capacity() != 0 and self.opened_groups.isSet(home)) return false;
        return self.program.poly.schemes.items[home].isGeneric();
    }

    /// Whether `root` is a scheme node of a generalized group that has
    /// finished, which nothing expands or relates.
    fn isSealedSchemeNode(self: *const Solver, root: Type.TypeVarId) bool {
        const owner = self.program.types.ownerOf(root);
        if (owner < Type.first_group_owner or owner >= Type.first_group_owner + self.program.poly.scheme_positions.items.len) return false;
        return self.program.poly.scheme_positions.items[owner - Type.first_group_owner].contains(root);
    }

    fn resolvedContent(self: *Solver, ty: Type.TypeVarId) Allocator.Error!Type.Content {
        return try self.resolvedContentAt(self.program.types.rootCompressed(ty));
    }

    /// Replace every output-reachable lazy leaf with a link to a materialized
    /// clone so program views never observe one. A leaf that survived solving
    /// was never unified: its clone's callable slots are erased under a box
    /// and otherwise close empty, so every untouched leaf of one Monotype
    /// shares one clone, callable-bearing or not. A scheme leaf takes the
    /// clone's content in place: a scheme node is named by its var, so two of
    /// them are never one class.
    fn finalizeMonoLeaves(self: *Solver) Allocator.Error!void {
        var visited = collections.DenseMap(Type.TypeVarId, void).init(self.allocator);
        defer visited.deinit();
        var work = std.ArrayList(Type.TypeVarId).empty;
        defer work.deinit(self.allocator);

        for (self.program.defs.items) |def| try work.append(self.allocator, def.ty);
        try work.appendSlice(self.allocator, self.program.fn_tys.items);
        try work.appendSlice(self.allocator, self.program.local_tys.items);
        try work.appendSlice(self.allocator, self.program.expr_tys.items);
        try work.appendSlice(self.allocator, self.program.pat_tys.items);
        for (self.program.layout_requests.items) |request| try work.append(self.allocator, request.ty);
        for (self.program.runtime_schema_requests.items) |request| try work.append(self.allocator, request.ty);
        // Instance discovery reads every scheme node and image, whether or
        // not a program view reaches it.
        for (self.program.poly.scheme_nodes.items) |node| {
            if (self.program.types.get(node) == .mono) try work.append(self.allocator, node);
        }
        for (self.program.poly.entries.items) |entry| try work.append(self.allocator, entry.image);

        while (work.pop()) |ty| {
            const root = self.program.types.rootCompressed(ty);
            const gop = try visited.getOrPut(root);
            if (gop.found_existing) continue;
            switch (self.program.types.get(root)) {
                .link => Common.invariant("Lambda Solved root returned a link"),
                .mono => |leaf| {
                    const clone = self.program.types.rootCompressed(try self.finalMonoClone(leaf.id));
                    if (self.isSealedSchemeNode(root)) {
                        const content = self.program.types.get(clone);
                        try self.program.types.set(root, content);
                        self.registerNamedBacking(content);
                    } else {
                        try self.program.types.setLink(root, clone);
                    }
                },
                .unbound, .primitive, .zst, .hole, .image => {},
                .list, .box => |elem| try work.append(self.allocator, elem),
                .tuple => |items| for (0..items.count()) |index| {
                    try work.append(self.allocator, self.program.types.spanItem(items, index));
                },
                .record => |fields| for (0..fields.count()) |index| {
                    const field = self.program.types.fieldItem(fields, index);
                    try work.append(self.allocator, field.ty);
                    if (field.value_ty.get()) |value_ty| try work.append(self.allocator, value_ty);
                },
                .tag_union => |tags| for (0..tags.count()) |tag_index| {
                    const tag = self.program.types.tagItem(tags, tag_index);
                    for (0..tag.payloads.count()) |payload_index| {
                        try work.append(self.allocator, self.program.types.spanItem(tag.payloads, payload_index));
                    }
                },
                .func => |func| {
                    for (0..func.args.count()) |index| {
                        try work.append(self.allocator, self.program.types.spanItem(func.args, index));
                    }
                    try work.append(self.allocator, func.callable);
                    try work.append(self.allocator, func.ret);
                },
                .named => |named| {
                    for (0..named.args.count()) |index| {
                        try work.append(self.allocator, self.program.types.spanItem(named.args, index));
                    }
                    if (named.backing.get()) |backing| try work.append(self.allocator, backing.ty);
                    for (0..named.declared_order.count()) |index| switch (self.program.types.declaredFieldItem(named.declared_order, index)) {
                        .named => {},
                        .padding => |padding_ty| try work.append(self.allocator, padding_ty),
                    };
                },
                .lambda_set => |members| for (0..members.count()) |member_index| {
                    const member = self.program.types.memberItem(members, member_index);
                    for (0..member.captures.count()) |capture_index| {
                        try work.append(self.allocator, self.program.types.captureItem(member.captures, capture_index).ty);
                    }
                },
                .erased => |erased| for (0..erased.members.count()) |member_index| {
                    const member = self.program.types.memberItem(erased.members, member_index);
                    for (0..member.captures.count()) |capture_index| {
                        try work.append(self.allocator, self.program.types.captureItem(member.captures, capture_index).ty);
                    }
                },
            }
        }
    }

    /// Materialized clone for a leaf that survived solving, shared with every
    /// other untouched leaf of the same Monotype.
    fn finalMonoClone(self: *Solver, id: MonoType.TypeId) Allocator.Error!Type.TypeVarId {
        var cloner = TypeCloner.init(self);
        cloner.share = true;
        defer cloner.deinit();
        return try cloner.lower(id);
    }

    fn listElem(self: *Solver, ty: Type.TypeVarId) Allocator.Error!Type.TypeVarId {
        const content = try self.shapeContent(ty);
        if (std.meta.activeTag(content) != .list) Common.invariant("list expression had a non-list checked type");
        return content.list;
    }

    fn tupleItemsSpan(self: *Solver, ty: Type.TypeVarId) Allocator.Error!Type.Span {
        const content = try self.shapeContent(ty);
        if (std.meta.activeTag(content) != .tuple) Common.invariant("tuple expression had a non-tuple checked type");
        return content.tuple;
    }

    fn recordField(self: *Solver, ty: Type.TypeVarId, name: Type.names.RecordFieldNameId) Allocator.Error!Type.TypeVarId {
        const content = try self.shapeContent(ty);
        if (std.meta.activeTag(content) != .record) Common.invariant("record field operation had a non-record checked type");
        const index = (try self.recordRowIndex(content.record)).get(name) orelse
            Common.invariant("record field was absent from checked record type");
        return self.program.types.fieldItem(content.record, index).ty;
    }

    fn recordFieldByLabel(self: *Solver, ty: Type.TypeVarId, label: []const u8) Allocator.Error!Type.TypeVarId {
        const content = try self.shapeContent(ty);
        if (std.meta.activeTag(content) != .record) Common.invariant("low-level record result had a non-record checked type");
        for (0..content.record.count()) |index| {
            const field = self.program.types.fieldItem(content.record, index);
            if (std.mem.eql(u8, self.lifted.names.recordFieldLabelText(field.name), label)) return field.ty;
        }
        Common.invariant("low-level record result was missing a required field");
    }

    /// The payloads of the tag `name` in the row of `ty`, as the static type
    /// `mono_ty` sees it. A joined row may hold the label at several payload
    /// types (`mergeTags`); the static type lists it once, and the variant
    /// whose payloads its own payload types can unify with is the one it
    /// constructs and matches.
    fn tagPayloadsSpanFor(self: *Solver, ty: Type.TypeVarId, name: Type.names.TagNameId, mono_ty: MonoType.TypeId) Allocator.Error!Type.Span {
        const content = try self.shapeContent(ty);
        if (std.meta.activeTag(content) != .tag_union) Common.invariant("tag operation had a non-tag-union checked type");
        const positions = (try self.tagRowIndex(content.tag_union)).positions(name);
        var counted = positions;
        const first = counted.next() orelse Common.invariant("tag was absent from checked tag-union type");
        if (counted.next() == null) return self.program.types.tagItem(content.tag_union, first).payloads;
        const static_payloads = self.monoTagPayloads(mono_ty, name);
        var selected: ?Type.Span = null;
        var candidates = positions;
        while (candidates.next()) |position| {
            const payloads = self.program.types.tagItem(content.tag_union, position).payloads;
            if (payloads.count() != static_payloads.len) continue;
            var compatible = true;
            for (0..static_payloads.len) |index| {
                const fresh = try self.lowerTypeFresh(static_payloads[index]);
                if (!try self.typesCompatible(self.program.types.spanItem(payloads, index), fresh)) {
                    compatible = false;
                    break;
                }
            }
            if (!compatible) continue;
            if (selected != null) Common.invariant("two variants of one label both fit a tag's static payloads");
            selected = payloads;
        }
        return selected orelse Common.invariant("no variant of a repeated label fit a tag's static payloads");
    }

    /// The payload types the static Monotype `mono_ty` gives the tag `name`,
    /// through named backings.
    fn monoTagPayloads(self: *Solver, mono_ty: MonoType.TypeId, name: Type.names.TagNameId) []const MonoType.TypeId {
        var current = mono_ty;
        var remaining = self.lifted.types.types.len;
        while (remaining > 0) : (remaining -= 1) {
            switch (self.lifted.types.get(current)) {
                .tag_union => |tags| {
                    const span = self.lifted.types.tagSpan(tags);
                    for (span) |tag| {
                        if (tag.name == name) return self.lifted.types.span(tag.payloads);
                    }
                    Common.invariant("tag was absent from its static Monotype row");
                },
                .named => |named| current = (named.backing.get() orelse Common.invariant("tag operation's static type named no backing row")).ty,
                .primitive, .record, .tuple, .list, .box, .func, .erased, .zst, .hole => Common.invariant("tag operation's static type was not a tag union"),
            }
        }
        Common.invariant("tag operation's static type chained named backings without end");
    }

    /// Whether two payload spans could unify without a structural conflict:
    /// the same count, and `typesCompatible` pairwise.
    fn payloadsCompatible(self: *Solver, lhs: Type.Span, rhs: Type.Span) Allocator.Error!bool {
        if (lhs.count() != rhs.count()) return false;
        for (0..lhs.count()) |index| {
            if (!try self.typesCompatible(self.program.types.spanItem(lhs, index), self.program.types.spanItem(rhs, index))) return false;
        }
        return true;
    }

    /// Whether unifying `a` with `b` would reach no structural conflict: the
    /// checks `unifyRoots` raises an invariant on, asked ahead of time so that
    /// two same-label tags whose payloads differ in shape become two variants
    /// of one joined row (`mergeTags`) rather than a failed relation. Anything
    /// unification can relate—unbound variables, callable slots, rows, named
    /// types with their own relations—is compatible. Preserve lazy identity
    /// proofs before materializing shapes that require a structural comparison.
    fn typesCompatible(self: *Solver, a: Type.TypeVarId, b: Type.TypeVarId) Allocator.Error!bool {
        if (diagnostics.isSet(.fresh_type_analysis)) self.compatibility_proofs.clear(self.allocator);
        self.countWork(.compatibility_queries, 1);
        const root_a = self.program.types.rootCompressed(a);
        const root_b = self.program.types.rootCompressed(b);
        if (root_a == root_b) return true;
        self.invalidateCompatibilityProofs();
        if (self.compatibility_proofs.get(UnifyPair.init(root_a, root_b))) |proven| {
            self.countWork(.compatibility_hits, 1);
            return proven.value != 0;
        }
        const epoch = self.program.types.analysis_changes.epoch;
        const dependencies = &self.compatibility_dependencies;
        dependencies.clearRetainingCapacity();
        self.countWork(.compatibility_walks, 1);
        var committable = true;
        const work = &self.compatibility_work;
        work.clearRetainingCapacity();
        const visited = &self.compatibility_visited;
        visited.clearRetainingCapacity();
        try work.append(self.allocator, .{ .first = a, .second = b });
        while (work.pop()) |pair| {
            const left = self.program.types.rootCompressed(pair.first);
            const right = self.program.types.rootCompressed(pair.second);
            if (left == right) continue;
            try dependencies.append(self.allocator, .{ .node = left });
            try dependencies.append(self.allocator, .{ .node = right });
            const raw_left = self.program.types.get(left);
            const raw_right = self.program.types.get(right);
            // Keep the same lazy relations that processUnifyPair uses. A
            // compatibility query must not expand these clones and thereby
            // destroy the proof that unification can join them directly.
            if (raw_left == .mono and raw_right == .mono and raw_left.mono.id == raw_right.mono.id) continue;
            if (try self.canLinkUntouchedLeafToInstance(left, raw_left, pair.second, right)) {
                // This answer also observes clone-context ownership. Keep its
                // direct lazy proof, but do not commit a structural certificate.
                committable = false;
                continue;
            }
            if (try self.canLinkUntouchedLeafToInstance(right, raw_right, pair.first, left)) {
                committable = false;
                continue;
            }
            const key = UnifyPair.init(left, right);
            if ((try visited.getOrPut(self.allocator, key)).found_existing) {
                self.countWork(.compatibility_cycles, 1);
                continue;
            }
            if (epoch == self.program.types.analysis_changes.epoch) if (self.compatibility_proofs.get(key)) |proven| {
                try dependencies.append(self.allocator, .{ .proof = proven.proof });
                self.countWork(.compatibility_hits, 1);
                if (proven.value == 0) return self.rejectCompatibility(UnifyPair.init(root_a, root_b), epoch, committable);
                continue;
            };
            self.countWork(.compatibility_pairs, 1);
            const left_content = try self.resolvedContentAt(left);
            const right_content = try self.resolvedContentAt(right);
            const left_tag = std.meta.activeTag(left_content);
            const right_tag = std.meta.activeTag(right_content);
            if (left_tag == .unbound or right_tag == .unbound) continue;
            // A named type and a bare structure are a lifted pair, which
            // unification relates through the named type's backing when it
            // may read that backing, and not at all otherwise.
            if (left_tag == .named and right_tag != .named) {
                const backing = liftedPairBacking(left_content, right_tag) orelse return self.rejectCompatibility(UnifyPair.init(root_a, root_b), epoch, committable);
                try work.append(self.allocator, .{ .first = backing, .second = right });
                continue;
            }
            if (right_tag == .named and left_tag != .named) {
                const backing = liftedPairBacking(right_content, left_tag) orelse return self.rejectCompatibility(UnifyPair.init(root_a, root_b), epoch, committable);
                try work.append(self.allocator, .{ .first = left, .second = backing });
                continue;
            }
            if (left_tag != right_tag) return self.rejectCompatibility(UnifyPair.init(root_a, root_b), epoch, committable);
            switch (left_content) {
                .link, .mono, .image, .unbound => unreachable, // resolvedContentAt follows links, monos and images, and unbound pairs continued above
                .primitive => |prim| if (prim != right_content.primitive) return self.rejectCompatibility(UnifyPair.init(root_a, root_b), epoch, committable),
                .zst, .hole, .lambda_set, .erased, .tag_union => {},
                .list => |elem| try work.append(self.allocator, .{ .first = elem, .second = right_content.list }),
                .box => |elem| try work.append(self.allocator, .{ .first = elem, .second = right_content.box }),
                .tuple => |items| {
                    const right_items = right_content.tuple;
                    if (items.count() != right_items.count()) return self.rejectCompatibility(UnifyPair.init(root_a, root_b), epoch, committable);
                    for (0..items.count()) |index| {
                        try work.append(self.allocator, .{ .first = self.program.types.spanItem(items, index), .second = self.program.types.spanItem(right_items, index) });
                    }
                },
                .record => |fields| {
                    const right_fields = right_content.record;
                    if (fields.count() != right_fields.count()) return self.rejectCompatibility(UnifyPair.init(root_a, root_b), epoch, committable);
                    for (0..fields.count()) |index| {
                        const field = self.program.types.fieldItem(fields, index);
                        const right_field = self.program.types.fieldItem(right_fields, index);
                        if (field.name != right_field.name) return self.rejectCompatibility(UnifyPair.init(root_a, root_b), epoch, committable);
                        if ((field.value_ty.get() == null) != (right_field.value_ty.get() == null)) return self.rejectCompatibility(UnifyPair.init(root_a, root_b), epoch, committable);
                        try work.append(self.allocator, .{ .first = field.ty, .second = right_field.ty });
                        if (field.value_ty.get()) |value_ty| try work.append(self.allocator, .{ .first = value_ty, .second = right_field.value_ty.get().? });
                    }
                },
                .func => |func| {
                    const right_func = right_content.func;
                    if (func.args.count() != right_func.args.count()) return self.rejectCompatibility(UnifyPair.init(root_a, root_b), epoch, committable);
                    for (0..func.args.count()) |index| {
                        try work.append(self.allocator, .{ .first = self.program.types.spanItem(func.args, index), .second = self.program.types.spanItem(right_func.args, index) });
                    }
                    try work.append(self.allocator, .{ .first = func.ret, .second = right_func.ret });
                },
                .named => |named| {
                    const right_named = right_content.named;
                    // Named types with different declarations have relations
                    // of their own (opaque views); only a pair of one
                    // declaration is examined further.
                    if (!std.meta.eql(named.def, right_named.def) or named.kind != right_named.kind or named.builtin_owner != right_named.builtin_owner) continue;
                    if (named.args.count() != right_named.args.count()) return self.rejectCompatibility(UnifyPair.init(root_a, root_b), epoch, committable);
                    for (0..named.args.count()) |index| {
                        try work.append(self.allocator, .{ .first = self.program.types.spanItem(named.args, index), .second = self.program.types.spanItem(right_named.args, index) });
                    }
                },
            }
        }
        // All visited pairs now hold, including mutually recursive ones.
        // A failed or graph-mutating walk never retains its assumptions.
        if (committable and epoch == self.program.types.analysis_changes.epoch) {
            self.compatibility_entries.clearRetainingCapacity();
            var entries = visited.keyIterator();
            while (entries.next()) |key| {
                if (!self.compatibility_proofs.proven.contains(key.*)) try self.compatibility_entries.append(self.allocator, .{ .key = key.*, .value = 1 });
            }
            try self.compatibility_proofs.commit(self.allocator, self.compatibility_entries.items, dependencies.items);
            self.recordCompatibilityStats();
        }
        return true;
    }

    fn recordCompatibilityStats(self: *Solver) void {
        if (comptime @import("builtin").is_test or diagnostics.available) {
            if (self.counters) |counters| {
                counters.compatibility_peak_entries = @max(counters.compatibility_peak_entries, self.compatibility_proofs.proven.count());
                counters.compatibility_peak_payload_bytes = @max(counters.compatibility_peak_payload_bytes, self.compatibility_proofs.retainedPayloadBytes());
            }
        }
    }

    /// A failed walk proves only the requested failure, never the provisional
    /// successes on its visited set. Retain that counterexample as one proven.
    fn rejectCompatibility(self: *Solver, key: UnifyPair, epoch: u64, committable: bool) Allocator.Error!bool {
        if (committable and epoch == self.program.types.analysis_changes.epoch) {
            try self.compatibility_proofs.commit(self.allocator, &.{.{ .key = key, .value = 0 }}, self.compatibility_dependencies.items);
            self.recordCompatibilityStats();
        }
        return false;
    }

    fn invalidateCompatibilityProofs(self: *Solver) void {
        const before = self.compatibility_proofs.invalidations;
        const nodes_before = self.compatibility_proofs.changed_nodes;
        const edges_before = self.compatibility_proofs.invalidation_edges;
        self.compatibility_proofs.refresh(self.allocator, self.program.types.analysis_changes.epoch, &self.program.types);
        self.countWork(.compatibility_invalidations, self.compatibility_proofs.invalidations - before);
        self.countWork(.compatibility_changed_nodes, self.compatibility_proofs.changed_nodes - nodes_before);
        self.countWork(.compatibility_invalidation_edges, self.compatibility_proofs.invalidation_edges - edges_before);
    }

    fn namedBacking(self: *Solver, ty: Type.TypeVarId) Allocator.Error!?Type.TypeVarId {
        const content = try self.resolvedContent(ty);
        if (std.meta.activeTag(content) != .named) return null;
        return if (content.named.backing.get()) |backing| backing.ty else null;
    }

    fn hasBuiltinOwner(self: *Solver, ty: Type.TypeVarId, owner: static_dispatch.BuiltinOwner) Allocator.Error!bool {
        const content = try self.resolvedContent(ty);
        if (std.meta.activeTag(content) != .named) return false;
        return if (content.named.builtin_owner.get()) |builtin_owner| builtin_owner == owner else false;
    }

    fn bindLowLevelTypes(
        self: *Solver,
        op: can.CIR.Expr.LowLevel,
        expected: Type.TypeVarId,
        args: []const Type.TypeVarId,
    ) Allocator.Error!void {
        switch (op) {
            .box_box => {
                expectLowLevelArity(op, args, 1);
                try self.unify(args[0], try self.boxElem(expected));
                try self.markErasedCallablesReachedByType(args[0]);
            },
            .box_unbox => {
                expectLowLevelArity(op, args, 1);
                try self.unify(expected, try self.boxElem(args[0]));
                try self.markErasedCallablesReachedByType(expected);
            },
            .list_get_unsafe => {
                expectLowLevelArity(op, args, 2);
                try self.unify(expected, try self.listElem(args[0]));
            },
            .list_append_unsafe => {
                expectLowLevelArity(op, args, 2);
                try self.unify(expected, args[0]);
                try self.unify(args[1], try self.listElem(expected));
            },
            .list_concat => {
                expectLowLevelArity(op, args, 2);
                try self.unify(expected, args[0]);
                try self.unify(expected, args[1]);
            },
            .list_reserve,
            .list_reserve_for_append,
            .list_drop_at,
            .list_sublist,
            => {
                expectLowLevelArity(op, args, 2);
                try self.unify(expected, args[0]);
            },
            .list_release_excess_capacity,
            .list_clear,
            .list_reverse,
            => {
                expectLowLevelArity(op, args, 1);
                try self.unify(expected, args[0]);
            },
            .list_set, .list_map_write_unsafe => {
                expectLowLevelArity(op, args, 3);
                try self.unify(expected, args[0]);
                try self.unify(args[2], try self.listElem(expected));
            },
            .list_replace_unsafe => {
                expectLowLevelArity(op, args, 3);
                const elem = try self.listElem(args[0]);
                try self.unify(args[2], elem);
                try self.unify(try self.recordFieldByLabel(expected, "list"), args[0]);
                try self.unify(try self.recordFieldByLabel(expected, "prev"), elem);
            },
            .list_swap => {
                expectLowLevelArity(op, args, 3);
                try self.unify(expected, args[0]);
            },
            .list_prepend => {
                expectLowLevelArity(op, args, 2);
                try self.unify(expected, args[0]);
                try self.unify(args[1], try self.listElem(expected));
            },
            .list_map_prepare_reuse => {
                expectLowLevelArity(op, args, 1);
                try self.unify(expected, args[0]);
            },
            .list_prefetched => {
                expectLowLevelArity(op, args, 2);
                try self.unify(expected, args[0]);
            },
            // The decision relates nothing: its output list operand is the
            // one `list_map_cast_unsafe` gives the retyped buffer, and an
            // item reaches the transform through `list_map_extract_unsafe`.
            .list_map_can_reuse => expectLowLevelArity(op, args, 2),
            // The buffer is typed by the output item, so only the input
            // list's type says that a slot read here holds one of its items.
            // The map's transform cannot say it: each reference to a known
            // transform function instantiates that function's group anew.
            .list_map_extract_unsafe => {
                expectLowLevelArity(op, args, 3);
                try self.unify(expected, try self.listElem(args[2]));
            },
            .list_move_out_unsafe => {
                expectLowLevelArity(op, args, 2);
                try self.unify(expected, try self.listElem(args[0]));
            },
            .list_set_len_unsafe => {
                expectLowLevelArity(op, args, 2);
                try self.unify(expected, args[0]);
            },
            .list_append_range_within => {
                expectLowLevelArity(op, args, 3);
                try self.unify(expected, args[0]);
            },
            .list_copy_range_within => {
                expectLowLevelArity(op, args, 4);
                try self.unify(expected, args[0]);
            },
            .list_append_sublist => {
                expectLowLevelArity(op, args, 4);
                try self.unify(expected, args[0]);
                try self.unify(expected, args[1]);
            },
            // Retyping keeps the input and output callable sets apart. The
            // result has the output list operand's type, the one
            // `list_map_can_reuse` compares with the input's, so every
            // callable set that reaches the returned items reaches both.
            .list_map_cast_unsafe => {
                expectLowLevelArity(op, args, 2);
                try self.unify(expected, args[1]);
            },
            .dict_pseudo_seed => expectLowLevelArity(op, args, 0),
            .hasher_finish => expectLowLevelArity(op, args, 1),
            .crypto_sha256_hash_bytes,
            .crypto_sha256_hasher_finish,
            .crypto_blake3_hash_bytes,
            .crypto_blake3_hasher_finish,
            => expectLowLevelArity(op, args, 1),
            .crypto_sha256_hasher_empty,
            .crypto_blake3_hasher_empty,
            => expectLowLevelArity(op, args, 0),
            .crypto_sha256_hasher_write,
            .crypto_blake3_hasher_write,
            .crypto_digest_is_eq,
            => expectLowLevelArity(op, args, 2),
            .hasher_write_bool,
            .hasher_write_u8,
            .hasher_write_u16,
            .hasher_write_u32,
            .hasher_write_u64,
            .hasher_write_u128,
            .hasher_write_i8,
            .hasher_write_i16,
            .hasher_write_i32,
            .hasher_write_i64,
            .hasher_write_i128,
            .hasher_write_f32,
            .hasher_write_f64,
            .hasher_write_dec,
            .hasher_write_bytes,
            .hasher_write_str,
            => expectLowLevelArity(op, args, 2),
            // Later stages build these from LIR, after solving has finished.
            .list_prefetch,
            .list_append_range_within_unsafe,
            .list_append_le_bytes_unsafe,
            .list_slack_unique,
            .list_set_in_place_unsafe,
            .list_sublist_borrowed,
            .str_from_parts_borrowed,
            .box_unbox_borrowed,
            .box_prepare_update,
            .box_alloc_zeroed,
            .erased_capture_load,
            .erased_capture_load_borrowed,
            .erased_capture_take,
            .ptr_alloca,
            .ptr_store,
            .ptr_load,
            .ptr_cast,
            => Common.invariantFmt("low-level op {s} reached Lambda Solved", .{@tagName(op)}),
            // No value of these flows from an operand into the result, because
            // their results hold no function: numbers, strings, and byte lists,
            // or an answer about an operand that the operation only reads.
            .str_is_eq,
            .str_static_small_word_caseless_eq,
            .str_concat,
            .str_append,
            .str_contains,
            .str_trim,
            .str_trim_start,
            .str_trim_end,
            .str_caseless_ascii_equals,
            .str_with_ascii_lowercased,
            .str_with_ascii_uppercased,
            .str_starts_with,
            .str_ends_with,
            .str_repeat,
            .str_drop_prefix,
            .str_drop_prefix_caseless_ascii,
            .str_drop_suffix,
            .str_split_first,
            .str_split_last,
            .str_count_utf8_bytes,
            .str_get_utf8_byte_unsafe,
            .str_substring_unsafe,
            .str_with_capacity,
            .str_reserve,
            .str_release_excess_capacity,
            .str_to_utf8,
            .str_from_utf8_lossy,
            .str_from_utf8_validated,
            .str_from_utf16_le_short,
            .str_from_utf16_be_short,
            .str_from_utf32_le_short,
            .str_from_utf32_be_short,
            .str_from_utf8,
            .str_split_on,
            .str_join_with,
            .str_from_parts,
            .str_inspect,
            .u8_to_str,
            .i8_to_str,
            .u16_to_str,
            .i16_to_str,
            .u32_to_str,
            .i32_to_str,
            .u64_to_str,
            .i64_to_str,
            .u128_to_str,
            .i128_to_str,
            .dec_to_str,
            .f32_to_str,
            .f64_to_str,
            .list_len,
            .list_capacity,
            .list_append_le_bytes,
            .list_owned_unique,
            .list_with_capacity,
            .list_item_size_at_most,
            .bool_not,
            .bool_likely,
            .num_is_eq,
            .num_is_gt,
            .num_is_gte,
            .num_is_lt,
            .num_is_lte,
            .num_negate,
            .num_abs,
            .num_abs_diff,
            .num_plus,
            .num_minus,
            .num_times,
            .num_int_add_wrap,
            .num_int_add_crash_on_overflow,
            .num_int_add_overflows,
            .num_int_add_proven_cannot_overflow,
            .num_int_sub_wrap,
            .num_int_sub_crash_on_overflow,
            .num_int_sub_overflows,
            .num_int_sub_proven_cannot_overflow,
            .num_int_mul_wrap,
            .num_int_mul_crash_on_overflow,
            .num_int_mul_overflows,
            .num_int_mul_proven_cannot_overflow,
            .u128_mul_high,
            .num_float_add,
            .num_float_sub,
            .num_float_mul,
            .dec_mul,
            .dec_mul_saturated,
            .num_div_by,
            .num_div_by_checked,
            .num_div_trunc_by,
            .num_div_trunc_by_checked,
            .num_rem_by,
            .num_rem_by_checked,
            .num_mod_by,
            .num_mod_by_checked,
            .num_negate_checked,
            .num_abs_checked,
            .num_pow,
            .num_atan2,
            .num_sqrt,
            .num_sin,
            .num_cos,
            .num_tan,
            .num_asin,
            .num_acos,
            .num_atan,
            .num_floor,
            .num_ceiling,
            .f32_to_bits,
            .f32_from_bits,
            .f64_to_bits,
            .f64_from_bits,
            .num_shift_left_by,
            .num_shift_right_by,
            .num_shift_right_zf_by,
            .num_bitwise_and,
            .num_bitwise_or,
            .num_bitwise_xor,
            .num_bitwise_not,
            .num_count_one_bits,
            .num_count_leading_zero_bits,
            .num_count_trailing_zero_bits,
            .num_from_le_bytes_unchecked,
            .simd_load_16_unchecked,
            .simd_store_16_unchecked,
            .simd_append_16,
            .simd_splat,
            .simd_get_lane_unchecked,
            .simd_with_lane_unchecked,
            .simd_to_u128_bits,
            .simd_from_u128_bits,
            .simd_add_wrap,
            .simd_sub_wrap,
            .simd_add_sat,
            .simd_sub_sat,
            .simd_neg_wrap,
            .simd_abs_wrap,
            .simd_min,
            .simd_max,
            .simd_abs_diff,
            .simd_avg_rounded,
            .simd_mul_wrap,
            .simd_mul_high,
            .simd_mul_q15_sat,
            .simd_mul_wide_lo,
            .simd_mul_wide_hi,
            .simd_dot_pairs,
            .simd_dot_pairs_sat,
            .simd_sad,
            .simd_and,
            .simd_or,
            .simd_xor,
            .simd_not,
            .simd_bit_select,
            .simd_eq_lanes,
            .simd_gt_lanes,
            .simd_gte_lanes,
            .simd_bitmask,
            .simd_shl_wrap,
            .simd_shr_wrap,
            .simd_shr_zf_wrap,
            .simd_shr_rounded,
            .simd_interleave_lo,
            .simd_interleave_hi,
            .simd_even_lanes,
            .simd_odd_lanes,
            .simd_reverse_lanes,
            .simd_table_lookup,
            .simd_concat_shift_bytes,
            .simd_widen_lo,
            .simd_widen_hi,
            .simd_pairwise_add_widen,
            .simd_narrow_wrap,
            .simd_narrow_sat,
            .simd_sum_lanes,
            .simd_sum_lanes_wrap,
            .simd_clmul_lo,
            .simd_clmul_hi,
            .u8_from_str,
            .i8_from_str,
            .u16_from_str,
            .i16_from_str,
            .u32_from_str,
            .i32_from_str,
            .u64_from_str,
            .i64_from_str,
            .u128_from_str,
            .i128_from_str,
            .dec_from_str,
            .dec_to_attos,
            .dec_from_attos,
            .f32_from_str,
            .f64_from_str,
            .u8_from_str_prefix,
            .u8_from_utf8_prefix,
            .i8_from_str_prefix,
            .i8_from_utf8_prefix,
            .u16_from_str_prefix,
            .u16_from_utf8_prefix,
            .i16_from_str_prefix,
            .i16_from_utf8_prefix,
            .u32_from_str_prefix,
            .u32_from_utf8_prefix,
            .i32_from_str_prefix,
            .i32_from_utf8_prefix,
            .u64_from_str_prefix,
            .u64_from_utf8_prefix,
            .i64_from_str_prefix,
            .i64_from_utf8_prefix,
            .u128_from_str_prefix,
            .u128_from_utf8_prefix,
            .i128_from_str_prefix,
            .i128_from_utf8_prefix,
            .dec_from_str_prefix,
            .dec_from_utf8_prefix,
            .f32_from_str_prefix,
            .f32_from_utf8_prefix,
            .f64_from_str_prefix,
            .f64_from_utf8_prefix,
            .u8_to_i8_wrap,
            .u8_to_i8_try,
            .u8_to_i16,
            .u8_to_i32,
            .u8_to_i64,
            .u8_to_i128,
            .u8_to_u16,
            .u8_to_u32,
            .u8_to_u64,
            .u8_to_u128,
            .u8_to_f32,
            .u8_to_f64,
            .u8_to_dec,
            .i8_to_i16,
            .i8_to_i32,
            .i8_to_i64,
            .i8_to_i128,
            .i8_to_u8_wrap,
            .i8_to_u8_try,
            .i8_to_u16_wrap,
            .i8_to_u16_try,
            .i8_to_u32_wrap,
            .i8_to_u32_try,
            .i8_to_u64_wrap,
            .i8_to_u64_try,
            .i8_to_u128_wrap,
            .i8_to_u128_try,
            .i8_to_f32,
            .i8_to_f64,
            .i8_to_dec,
            .u16_to_i8_wrap,
            .u16_to_i8_try,
            .u16_to_i16_wrap,
            .u16_to_i16_try,
            .u16_to_i32,
            .u16_to_i64,
            .u16_to_i128,
            .u16_to_u8_wrap,
            .u16_to_u8_try,
            .u16_to_u32,
            .u16_to_u64,
            .u16_to_u128,
            .u16_to_f32,
            .u16_to_f64,
            .u16_to_dec,
            .i16_to_i8_wrap,
            .i16_to_i8_try,
            .i16_to_i32,
            .i16_to_i64,
            .i16_to_i128,
            .i16_to_u8_wrap,
            .i16_to_u8_try,
            .i16_to_u16_wrap,
            .i16_to_u16_try,
            .i16_to_u32_wrap,
            .i16_to_u32_try,
            .i16_to_u64_wrap,
            .i16_to_u64_try,
            .i16_to_u128_wrap,
            .i16_to_u128_try,
            .i16_to_f32,
            .i16_to_f64,
            .i16_to_dec,
            .u32_to_i8_wrap,
            .u32_to_i8_try,
            .u32_to_i16_wrap,
            .u32_to_i16_try,
            .u32_to_i32_wrap,
            .u32_to_i32_try,
            .u32_to_i64,
            .u32_to_i128,
            .u32_to_u8_wrap,
            .u32_to_u8_try,
            .u32_to_u16_wrap,
            .u32_to_u16_try,
            .u32_to_u64,
            .u32_to_u128,
            .u32_to_f32,
            .u32_to_f64,
            .u32_to_dec,
            .i32_to_i8_wrap,
            .i32_to_i8_try,
            .i32_to_i16_wrap,
            .i32_to_i16_try,
            .i32_to_i64,
            .i32_to_i128,
            .i32_to_u8_wrap,
            .i32_to_u8_try,
            .i32_to_u16_wrap,
            .i32_to_u16_try,
            .i32_to_u32_wrap,
            .i32_to_u32_try,
            .i32_to_u64_wrap,
            .i32_to_u64_try,
            .i32_to_u128_wrap,
            .i32_to_u128_try,
            .i32_to_f32,
            .i32_to_f64,
            .i32_to_dec,
            .u64_to_i8_wrap,
            .u64_to_i8_try,
            .u64_to_i16_wrap,
            .u64_to_i16_try,
            .u64_to_i32_wrap,
            .u64_to_i32_try,
            .u64_to_i64_wrap,
            .u64_to_i64_try,
            .u64_to_i128,
            .u64_to_u8_wrap,
            .u64_to_u8_try,
            .u64_to_u16_wrap,
            .u64_to_u16_try,
            .u64_to_u32_wrap,
            .u64_to_u32_try,
            .u64_to_u128,
            .u64_to_f32,
            .u64_to_f64,
            .u64_to_dec,
            .i64_to_i8_wrap,
            .i64_to_i8_try,
            .i64_to_i16_wrap,
            .i64_to_i16_try,
            .i64_to_i32_wrap,
            .i64_to_i32_try,
            .i64_to_i128,
            .i64_to_u8_wrap,
            .i64_to_u8_try,
            .i64_to_u16_wrap,
            .i64_to_u16_try,
            .i64_to_u32_wrap,
            .i64_to_u32_try,
            .i64_to_u64_wrap,
            .i64_to_u64_try,
            .i64_to_u128_wrap,
            .i64_to_u128_try,
            .i64_to_f32,
            .i64_to_f64,
            .i64_to_dec,
            .u128_to_i8_wrap,
            .u128_to_i8_try,
            .u128_to_i16_wrap,
            .u128_to_i16_try,
            .u128_to_i32_wrap,
            .u128_to_i32_try,
            .u128_to_i64_wrap,
            .u128_to_i64_try,
            .u128_to_i128_wrap,
            .u128_to_i128_try,
            .u128_to_u8_wrap,
            .u128_to_u8_try,
            .u128_to_u16_wrap,
            .u128_to_u16_try,
            .u128_to_u32_wrap,
            .u128_to_u32_try,
            .u128_to_u64_wrap,
            .u128_to_u64_try,
            .u128_to_f32,
            .u128_to_f64,
            .u128_to_dec_try_unsafe,
            .i128_to_i8_wrap,
            .i128_to_i8_try,
            .i128_to_i16_wrap,
            .i128_to_i16_try,
            .i128_to_i32_wrap,
            .i128_to_i32_try,
            .i128_to_i64_wrap,
            .i128_to_i64_try,
            .i128_to_u8_wrap,
            .i128_to_u8_try,
            .i128_to_u16_wrap,
            .i128_to_u16_try,
            .i128_to_u32_wrap,
            .i128_to_u32_try,
            .i128_to_u64_wrap,
            .i128_to_u64_try,
            .i128_to_u128_wrap,
            .i128_to_u128_try,
            .i128_to_f32,
            .i128_to_f64,
            .i128_to_dec_try_unsafe,
            .f32_to_i8_trunc,
            .f32_to_i8_try_unsafe,
            .f32_to_i16_trunc,
            .f32_to_i16_try_unsafe,
            .f32_to_i32_trunc,
            .f32_to_i32_try_unsafe,
            .f32_to_i64_trunc,
            .f32_to_i64_try_unsafe,
            .f32_to_i128_trunc,
            .f32_to_i128_try_unsafe,
            .f32_to_u8_trunc,
            .f32_to_u8_try_unsafe,
            .f32_to_u16_trunc,
            .f32_to_u16_try_unsafe,
            .f32_to_u32_trunc,
            .f32_to_u32_try_unsafe,
            .f32_to_u64_trunc,
            .f32_to_u64_try_unsafe,
            .f32_to_u128_trunc,
            .f32_to_u128_try_unsafe,
            .f32_to_f64,
            .f64_to_i8_trunc,
            .f64_to_i8_try_unsafe,
            .f64_to_i16_trunc,
            .f64_to_i16_try_unsafe,
            .f64_to_i32_trunc,
            .f64_to_i32_try_unsafe,
            .f64_to_i64_trunc,
            .f64_to_i64_try_unsafe,
            .f64_to_i128_trunc,
            .f64_to_i128_try_unsafe,
            .f64_to_u8_trunc,
            .f64_to_u8_try_unsafe,
            .f64_to_u16_trunc,
            .f64_to_u16_try_unsafe,
            .f64_to_u32_trunc,
            .f64_to_u32_try_unsafe,
            .f64_to_u64_trunc,
            .f64_to_u64_try_unsafe,
            .f64_to_u128_trunc,
            .f64_to_u128_try_unsafe,
            .f64_to_f32_wrap,
            .f64_to_f32_try_unsafe,
            .dec_to_i8_trunc,
            .dec_to_i8_try_unsafe,
            .dec_to_i16_trunc,
            .dec_to_i16_try_unsafe,
            .dec_to_i32_trunc,
            .dec_to_i32_try_unsafe,
            .dec_to_i64_trunc,
            .dec_to_i64_try_unsafe,
            .dec_to_i128_trunc,
            .dec_to_u8_trunc,
            .dec_to_u8_try_unsafe,
            .dec_to_u16_trunc,
            .dec_to_u16_try_unsafe,
            .dec_to_u32_trunc,
            .dec_to_u32_try_unsafe,
            .dec_to_u64_trunc,
            .dec_to_u64_try_unsafe,
            .dec_to_u128_trunc,
            .dec_to_u128_try_unsafe,
            .dec_to_f32_wrap,
            .dec_to_f32_try_unsafe,
            .dec_to_f64,
            .compare,
            .crash,
            => {},
        }
    }

    fn expectLowLevelArity(
        op: can.CIR.Expr.LowLevel,
        args: []const Type.TypeVarId,
        expected: usize,
    ) void {
        if (args.len == expected) return;
        Common.invariantFmt("low-level op {s} had {d} args, expected {d}", .{ @tagName(op), args.len, expected });
    }

    fn boxElem(self: *Solver, ty: Type.TypeVarId) Allocator.Error!Type.TypeVarId {
        const content = try self.shapeContent(ty);
        if (std.meta.activeTag(content) != .box) Common.invariant("box low-level operation had a non-box checked type");
        return content.box;
    }

    fn shapeContent(self: *Solver, ty: Type.TypeVarId) Allocator.Error!Type.Content {
        var current = self.program.types.rootCompressed(ty);
        while (true) {
            const content = try self.resolvedContentAt(current);
            if (std.meta.activeTag(content) != .named) return content;
            const backing = content.named.backing.get() orelse return content;
            current = self.program.types.rootCompressed(backing.ty);
        }
    }

    /// Drive unification from an explicit stack so structural nesting costs
    /// heap frames instead of call frames. The loop only owns the frames it
    /// pushed above `base`, so the helpers below may call back into `unify`
    /// while an outer unification still has pending frames underneath.
    fn unify(self: *Solver, lhs: Type.TypeVarId, rhs: Type.TypeVarId) Allocator.Error!void {
        const base = self.unify_stack.items.len;
        try self.pushUnifyPair(&self.unify_stack, lhs, rhs);
        try self.drainUnifyStack(base);
    }

    /// Unify a root-slot read with the declared root's return, which owns
    /// the root's type. Each use of an imported constant is checked at its
    /// own copy of the constant's type, and a copy may lift a record or tag
    /// union into a nominal the root never names. Such a lifted pair, and
    /// every pair containing one, unifies its components without joining the
    /// two types: callable slots are shared, and no read changes the type
    /// the root is evaluated, stored, and cached at.
    fn unifyComptimeValueRead(
        self: *Solver,
        read_mono: MonoType.TypeId,
        read_ty: Type.TypeVarId,
        initializer: Lifted.ExprId,
    ) Allocator.Error!void {
        if (self.program.types.get(self.program.types.rootCompressed(read_ty)) == .unbound) {
            try self.unify(read_ty, try self.lowerTypeFresh(read_mono));
        }
        // Monotype sealed a type with no callable slot and no tag row, so a
        // read of one has no Lambda Solved evidence to take from its root. A
        // read whose type holds a tag row is unified with the root: the two
        // rows are one row (design.md "Row Joins"), so a read at a wider row
        // widens the root's type in this program, and the root's slot is laid
        // out at that joined type.
        if (self.isCallableFree(read_mono) and !self.contains_tag_row.isSet(@backingInt(read_mono))) return;
        const root_ty = self.inferredExpr(initializer);
        const initializer_expr = self.lifted.exprs[@backingInt(initializer)];
        if (initializer_expr.data != .call_proc) return self.unify(read_ty, root_ty);
        const root_fn = switch (Lifted.directCallee(initializer_expr.data.call_proc)) {
            .local => |callee| callee,
        };
        // A read at the root's own Monotype type cannot contain a lift.
        if (self.lifted.fns[@backingInt(root_fn)].ret == read_mono) return self.unify(read_ty, root_ty);

        const entry = try self.comptime_read_tys.getOrPut(self.allocator, .{ .root_fn = root_fn, .read_mono = read_mono });
        if (entry.found_existing) {
            const read_root = self.program.types.rootCompressed(read_ty);
            const shared = self.program.types.rootCompressed(entry.value_ptr.*);
            if (read_root == shared) return;
            const raw = self.program.types.get(read_root);
            if (raw == .mono and raw.mono.id == read_mono and raw.mono.ctx == .none and !self.leaf_arg_scopes.contains(read_root)) {
                try self.program.types.setLink(read_root, shared);
                return;
            }
            return self.unify(read_ty, shared);
        }
        entry.value_ptr.* = read_ty;

        const was_preserving = self.preserving_lifted_roots;
        self.preserving_lifted_roots = true;
        defer self.preserving_lifted_roots = was_preserving;
        try self.unify(read_ty, root_ty);
    }

    const ComptimeReadKey = struct { root_fn: Lifted.FnId, read_mono: MonoType.TypeId };

    /// Relate generated-private evidence from a checked-public shape into
    /// its private representation, on the unification stack.
    fn relateGeneratedPrivateEvidence(self: *Solver, public_ty: Type.TypeVarId, private_ty: Type.TypeVarId) Allocator.Error!void {
        const base = self.unify_stack.items.len;
        try self.pushRelate(&self.unify_stack, public_ty, private_ty);
        try self.drainUnifyStack(base);
    }

    fn drainUnifyStack(self: *Solver, base: usize) Allocator.Error!void {
        while (self.unify_stack.items.len > base) {
            const frame = self.unify_stack.pop().?;
            switch (frame) {
                .process => |process| try self.processUnifyPair(
                    &self.unify_stack,
                    process.lhs,
                    process.rhs,
                    process.structural_isolated,
                ),
                .finish => |finish| {
                    self.active_unifications.retire(finish.pair);
                    if (!(self.preserving_lifted_roots and finish.lifts_before != self.lift_count and joinsTypeRoots(finish.action))) {
                        try self.applyUnifyFinish(&self.unify_stack, finish.action, finish.structural_isolated);
                    }
                },
                .relate => |relate| try self.processRelate(&self.unify_stack, relate.public, relate.private),
                .relate_exit => |pair| self.active_private_evidence_relations.retire(pair),
            }
        }
    }

    fn pushUnifyPair(
        self: *Solver,
        stack: *std.ArrayList(UnifyFrame),
        lhs: Type.TypeVarId,
        rhs: Type.TypeVarId,
    ) Allocator.Error!void {
        try stack.append(self.allocator, .{ .process = .{
            .lhs = lhs,
            .rhs = rhs,
            .structural_isolated = false,
        } });
    }

    fn pushIsolatedStructuralPair(
        self: *Solver,
        stack: *std.ArrayList(UnifyFrame),
        structural_ty: Type.TypeVarId,
        backing_ty: Type.TypeVarId,
    ) Allocator.Error!void {
        try stack.append(self.allocator, .{
            .process = .{
                // Keep the owned backing as the representative when the
                // structural shapes are merged. The isolated clone may later be
                // related to a nominal root, but a backing must never resolve to
                // the nominal type that owns it.
                .lhs = backing_ty,
                .rhs = structural_ty,
                .structural_isolated = true,
            },
        });
    }

    fn processUnifyPair(
        self: *Solver,
        stack: *std.ArrayList(UnifyFrame),
        lhs: Type.TypeVarId,
        rhs: Type.TypeVarId,
        structural_isolated: bool,
    ) Allocator.Error!void {
        self.countWork(.unify_pairs, 1);
        var a = self.program.types.rootCompressed(lhs);
        var b = self.program.types.rootCompressed(rhs);
        if (a == b) return;
        if (@import("builtin").mode == .debug) try self.noteMonotypePair(a, b);

        const raw_left = self.program.types.get(a);
        const raw_right = self.program.types.get(b);
        if (raw_left == .mono and raw_right == .mono and raw_left.mono.id == raw_right.mono.id and
            self.leavesExpandAlike(a, raw_left.mono, b, raw_right.mono))
        {
            try self.program.types.setLink(b, a);
            return;
        }
        if (try self.linkUntouchedLeafToInstance(a, raw_left, rhs, b)) return;
        if (try self.linkUntouchedLeafToInstance(b, raw_right, lhs, a)) return;
        var left = if (std.meta.activeTag(raw_left) == .mono) try self.expandMonoRoot(a, raw_left.mono) else raw_left;
        var right = if (std.meta.activeTag(raw_right) == .mono) try self.expandMonoRoot(b, raw_right.mono) else raw_right;
        // Expanding a leaf already materialized in its context links the
        // root to that clone, so the pair may have become one class.
        a = self.program.types.rootCompressed(a);
        b = self.program.types.rootCompressed(b);
        if (a == b) return;
        left = self.program.types.get(a);
        right = self.program.types.get(b);
        // A delayed image joins an unbound variable without expanding: the
        // variable's class takes the image as it stands.
        if (left == .image and right == .unbound) return try self.program.types.setLink(b, a);
        if (right == .image and left == .unbound) return try self.program.types.setLink(a, b);
        if (left == .image) left = try self.expandImage(a);
        if (right == .image) right = try self.expandImage(b);

        const left_tag = std.meta.activeTag(left);
        if (left_tag == .link) Common.invariant("Lambda Solved root returned a link");
        if (left_tag == .unbound) {
            try self.program.types.setLink(a, b);
            return;
        }

        const right_tag = std.meta.activeTag(right);
        if (right_tag == .link) Common.invariant("Lambda Solved root returned a link");
        if (right_tag == .unbound) {
            try self.program.types.setLink(b, a);
            return;
        }

        const pair = UnifyPair.init(a, b);
        if (!try self.active_unifications.begin(self.allocator, pair)) {
            self.countWork(.active_cycles, 1);
            return;
        }
        errdefer self.active_unifications.retire(pair);

        // Reserve the finish frame before pushing any children so it pops last
        // and retires `pair` once every type it scheduled has been unified.
        const finish_index = stack.items.len;
        try stack.append(self.allocator, .{ .finish = .{ .pair = pair, .action = .none, .structural_isolated = structural_isolated, .lifts_before = self.lift_count } });
        try self.unifyRoots(stack, finish_index, a, b, left, right, structural_isolated);
    }

    /// Two classes instantiated from different Monotypes are a row join's
    /// two sides, so neither may be a shared row-bearing clone: the
    /// row-joined set (`RowJoins.joinedTypes`) holds both. A named type
    /// relating through its backing joins no row of its own; the relation of
    /// its backing is checked when unification reaches it.
    fn noteMonotypePair(self: *Solver, a: Type.TypeVarId, b: Type.TypeVarId) Allocator.Error!void {
        const left = self.leafOrigin(a) orelse return;
        const right = self.leafOrigin(b) orelse return;
        if (left == right) return;
        const left_content = self.lifted.types.get(left);
        const right_content = self.lifted.types.get(right);
        if (RowJoins.backingRelation(left_content, right_content) != null or
            RowJoins.backingRelation(right_content, left_content) != null) return;
        if (!self.isSharedRowClone(left) and !self.isSharedRowClone(right)) return;
        if (!try self.sameMonoType(left, right)) {
            Common.invariant("a shared row-bearing clone met a different Monotype in unification");
        }
    }

    /// An unexpanded leaf whose expansion nothing else can observe stands for
    /// a fresh clone of its Monotype. Unifying that clone with a class
    /// already instantiated from the same Monotype only joins the clone's
    /// fresh callable slots to the class's, so the leaf joins the class
    /// without materializing.
    ///
    /// The expansion is unobservable when the leaf reaches no cycle: a
    /// callable-bearing clone context instantiates a cycle, so a leaf that
    /// reaches none has no context and would begin a tree of its own. A
    /// cyclic Monotype keeps the ordinary relation, which joins the class's
    /// distinct cells at the positions the clone ties back together; so does an uninhabited one, whose class
    /// selection differs. A clone-invariant leaf already shares one clone.
    /// A positional leaf (`LeafSharing.positional`) holds only fresh rows
    /// and no callable slot, so relating it to a class instantiated from its
    /// Monotype joins nothing the class does not already have.
    ///
    /// A leaf in an argument scope keeps the ordinary relation if its
    /// expansion reads a binding from that scope, since a binding ties the
    /// clone to the scope's var. Without one, a fresh clone's only ties are
    /// those its own Monotype imposes on every instance of it (each cycle
    /// instance and each nested named type's scope), which any class
    /// instantiated from that Monotype already has, so the join adds
    /// nothing.
    fn canLinkUntouchedLeafToInstance(
        self: *Solver,
        leaf_root: Type.TypeVarId,
        leaf_content: Type.Content,
        other: Type.TypeVarId,
        other_root: Type.TypeVarId,
    ) Allocator.Error!bool {
        if (leaf_content != .mono) return false;
        const leaf = leaf_content.mono;
        const id = leaf.id;
        if (!self.leafOriginIs(other, id) and !self.leafOriginIs(other_root, id)) return false;
        if (self.joinedStructuralOriginIntoNominal(id, other_root)) return false;
        if (self.reaches_cycle.isSet(@backingInt(id)) and
            leaf.ctx == .none and !self.leaf_arg_scopes.contains(leaf_root) and
            !try self.monoProvenUninhabited(id))
        {
            if (try self.exactMonoClone(id, other_root)) return true;
        }
        if (self.isCallableFree(id) and self.leafSharing(id) != .positional) return false;
        if (self.leaf_arg_scopes.get(leaf_root)) |scope| {
            if (try self.expansionReadsArgScope(id, scope)) return false;
        }
        if (self.reaches_cycle.isSet(@backingInt(id))) return false;
        if (try self.monoProvenUninhabited(id)) return false;
        return true;
    }

    /// Whether `root`'s class is nominal while `id` is a structural Monotype.
    /// A structural instance joins a nominal class only through
    /// `link_structural_to_lifted_named`, which lifts it into that
    /// nominal type: the class is then an instance of the nominal type, though
    /// its structural vars keep their `leaf_origins` entry. A leaf of the
    /// structural Monotype linked there would resolve to the nominal type, and
    /// when the leaf is that nominal's own backing the backing would resolve
    /// to the nominal type itself.
    fn joinedStructuralOriginIntoNominal(self: *const Solver, id: MonoType.TypeId, root: Type.TypeVarId) bool {
        switch (self.lifted.types.get(id)) {
            .named => return false,
            .primitive, .record, .tuple, .tag_union, .list, .box, .func, .erased, .zst, .hole => {},
        }
        return switch (self.program.types.get(root)) {
            .named => |named| named.kind != .alias,
            .mono => |mono| switch (self.lifted.types.get(mono.id)) {
                .named => |named| named.kind != .alias,
                .primitive, .record, .tuple, .tag_union, .list, .box, .func, .erased, .zst, .hole => false,
            },
            .link => unreachable, // callers pass a class root
            // An image has the shape of the scheme node it stands for.
            .image => |image| self.joinedStructuralOriginIntoNominal(id, image.node),
            .unbound, .primitive, .record, .tuple, .tag_union, .list, .box, .func, .lambda_set, .erased, .zst, .hole => false,
        };
    }

    /// Prove that a materialized instance has exactly its source shape and
    /// already includes every recursive/argument tie a fresh clone
    /// would impose. Repeated mutable Monotypes must name one target class;
    /// this is stronger than shape equality and prevents dropping cyclic ties.
    /// No node is expanded or changed by this query. Producer writes invalidate
    /// the certificate through the graph-owned reverse dependency index.
    fn exactMonoClone(self: *Solver, mono: MonoType.TypeId, solved: Type.TypeVarId) Allocator.Error!bool {
        self.countWork(.exact_clone_queries, 1);
        const key: ExactClonePair = .{ .mono = mono, .solved = self.program.types.rootCompressed(solved) };
        self.exact_clone_proofs.refresh(self.allocator, self.program.types.analysis_changes.epoch, &self.program.types);
        if (self.exact_clone_proofs.get(key)) |known| {
            self.countWork(.exact_clone_hits, 1);
            return known.value != 0;
        }
        self.exact_clone_work.clearRetainingCapacity();
        self.exact_clone_pairs.clearRetainingCapacity();
        self.exact_clone_nodes.clearRetainingCapacity();
        self.exact_clone_dependencies.clearRetainingCapacity();
        try self.exact_clone_work.append(self.allocator, key);
        const matches = try self.walkExactMonoClone();
        try self.exact_clone_proofs.commit(self.allocator, &.{.{ .key = key, .value = @intFromBool(matches) }}, self.exact_clone_dependencies.items);
        return matches;
    }

    fn exactCloneSpans(self: *Solver, mono: MonoType.Span, solved: Type.Span) Allocator.Error!bool {
        if (mono.len != solved.count()) return false;
        for (self.lifted.types.span(mono), 0..) |child, i| {
            try self.exact_clone_work.append(self.allocator, .{ .mono = child, .solved = self.program.types.spanItem(solved, i) });
        }
        return true;
    }

    fn walkExactMonoClone(self: *Solver) Allocator.Error!bool {
        const mono_store = self.lifted.types;
        const solved_store = &self.program.types;
        while (self.exact_clone_work.pop()) |pair| {
            const root = solved_store.rootCompressed(pair.solved);
            if ((try self.exact_clone_pairs.getOrPut(self.allocator, .{ .mono = pair.mono, .solved = root })).found_existing) continue;
            // Every representative we read is a dependency, including one
            // which fails the sharing check below.
            try self.exact_clone_dependencies.append(self.allocator, .{ .node = root });
            const entry = try self.exact_clone_nodes.getOrPut(self.allocator, pair.mono);
            if (entry.found_existing) {
                if (entry.value_ptr.* == root) continue;
                if (!self.isCloneInvariant(pair.mono)) return false;
            } else entry.value_ptr.* = root;
            const actual = solved_store.get(root);
            if (actual == .mono) {
                if (actual.mono.id != pair.mono) return false;
                // Even an acyclic unexpanded subtree can hide a mutable
                // occurrence shared with a sibling (for example a function's
                // return cell). Its source shape is not evidence that those
                // target cells are already tied. Only immutable subtrees can
                // establish this proof without exposing their contents.
                if (!self.isCloneInvariant(pair.mono)) return false;
                continue;
            }
            const expected = mono_store.get(pair.mono);
            switch (expected) {
                .primitive => |prim| if (actual != .primitive or prim != actual.primitive) return false,
                .zst => if (actual != .zst) return false,
                .hole => if (actual != .hole) return false,
                .func => |function| {
                    if (actual != .func or !try self.exactCloneSpans(function.args, actual.func.args)) return false;
                    // The fresh clone's callable cell would be unbound. Joining
                    // it with this cell changes nothing, irrespective of the
                    // existing cell's lambda members. The repeated-node map
                    // still requires every repeated function occurrence to
                    // name one class, preserving the clone's callable ties.
                    try self.exact_clone_work.append(self.allocator, .{ .mono = function.ret, .solved = actual.func.ret });
                },
                .erased => return false,
                .list => |child| {
                    if (actual != .list) return false;
                    try self.exact_clone_work.append(self.allocator, .{ .mono = child, .solved = actual.list });
                },
                .box => |child| {
                    if (actual != .box) return false;
                    try self.exact_clone_work.append(self.allocator, .{ .mono = child, .solved = actual.box });
                },
                .tuple => |items| {
                    if (actual != .tuple or !try self.exactCloneSpans(items, actual.tuple)) return false;
                },
                .record => |fields| {
                    if (actual != .record or fields.len != actual.record.count()) return false;
                    for (mono_store.fieldSpan(fields), 0..) |field, i| {
                        const other = solved_store.fieldItem(actual.record, i);
                        if (field.name != other.name or !std.meta.eql(field.default, other.default)) return false;
                        if ((field.value_ty.get() == null) != (other.value_ty.get() == null)) return false;
                        try self.exact_clone_work.append(self.allocator, .{ .mono = field.ty, .solved = other.ty });
                        if (field.value_ty.get()) |ty| try self.exact_clone_work.append(self.allocator, .{ .mono = ty, .solved = other.value_ty.get().? });
                    }
                },
                .tag_union => |tags| {
                    if (actual != .tag_union or tags.len != actual.tag_union.count()) return false;
                    for (mono_store.tagSpan(tags), 0..) |tag, i| {
                        const other = solved_store.tagItem(actual.tag_union, i);
                        if (tag.name != other.name or tag.checked_name != other.checked_name or !try self.exactCloneSpans(tag.payloads, other.payloads)) return false;
                    }
                },
                .named => |named| {
                    if (actual != .named) return false;
                    const other = actual.named;
                    if (!std.meta.eql(named.named_type, other.named_type) or !std.meta.eql(named.def, other.def) or named.kind != other.kind or named.builtin_owner != other.builtin_owner) return false;
                    if (!try self.exactCloneSpans(named.args, other.args) or (named.backing.get() == null) != (other.backing.get() == null) or named.declared_order.len != other.declared_order.count()) return false;
                    if (named.backing.get()) |backing| {
                        if (backing.use != other.backing.get().?.use or backing.authority != other.backing.get().?.authority) return false;
                        try self.exact_clone_work.append(self.allocator, .{ .mono = backing.ty, .solved = other.backing.get().?.ty });
                    }
                    for (mono_store.declaredFieldSpan(named.declared_order), 0..) |field, i| {
                        const other_field = solved_store.declaredFieldItem(other.declared_order, i);
                        switch (field) {
                            .named => |name| if (other_field != .named or name != other_field.named) return false,
                            .padding => |ty| {
                                if (other_field != .padding) return false;
                                try self.exact_clone_work.append(self.allocator, .{ .mono = ty, .solved = other_field.padding });
                            },
                        }
                    }
                },
            }
        }
        return true;
    }

    /// A leaf can inherit a scope whose bindings are ancestors or unrelated
    /// arguments. Only bindings its expansion actually reads can make that
    /// expansion observable. Named children start their own scope.
    fn expansionReadsArgScope(self: *Solver, root: MonoType.TypeId, scope: u32) Allocator.Error!bool {
        self.countWork(.arg_scope_queries, 1);
        if (self.arg_scopes.items[scope].reads.get(root)) |answer| {
            self.countWork(.arg_scope_hits, 1);
            return answer;
        }
        const reachable = try self.expansionArgReachability(root);
        var bindings = self.arg_scopes.items[scope].bindings.keyIterator();
        const answer = found: {
            while (bindings.next()) |binding| {
                var lo: usize = 0;
                var hi: usize = reachable.len;
                while (lo < hi) {
                    const mid = lo + (hi - lo) / 2;
                    if (@backingInt(reachable[mid]) < @backingInt(binding.*)) lo = mid + 1 else hi = mid;
                }
                if (lo < reachable.len and reachable[lo] == binding.*) break :found true;
            }
            break :found false;
        };
        try self.arg_scopes.items[scope].reads.put(root, answer);
        return answer;
    }

    /// The exact immutable positions at which expansion can read a binding.
    /// Every scope asks about this same graph, stopping at nested named types.
    fn expansionArgReachability(self: *Solver, root: MonoType.TypeId) Allocator.Error![]const MonoType.TypeId {
        if (self.expansion_arg_reachability.get(root)) |known| return known;
        var seen = self.mono_set_pool.acquire();
        defer self.mono_set_pool.release(&seen);
        var pending = std.ArrayList(MonoType.TypeId).empty;
        defer pending.deinit(self.allocator);
        try pending.append(self.allocator, root);
        const types = self.lifted.types;
        while (pending.pop()) |id| {
            if (seen.contains(id)) continue;
            try seen.put(id, {});
            self.countWork(.arg_scope_walk_nodes, 1);

            // A clone-invariant type reads no scope, and a named type opens
            // its own.
            if (self.leafSharing(id) == .shared) continue;
            switch (types.get(id)) {
                .named, .primitive, .zst, .erased, .hole => {},
                .func => |func| {
                    try pending.appendSlice(self.allocator, types.span(func.args));
                    try pending.append(self.allocator, func.ret);
                },
                .list, .box => |child| try pending.append(self.allocator, child),
                .tuple => |items| try pending.appendSlice(self.allocator, types.span(items)),
                .record => |fields| for (types.fieldSpan(fields)) |field| {
                    try pending.append(self.allocator, field.ty);
                    if (field.value_ty.get()) |value_ty| try pending.append(self.allocator, value_ty);
                },
                .tag_union => |tags| for (types.tagSpan(tags)) |tag| {
                    try pending.appendSlice(self.allocator, types.span(tag.payloads));
                },
            }
        }
        _ = seen.remove(root);
        const reachable = try self.allocator.alloc(MonoType.TypeId, seen.count());
        errdefer self.allocator.free(reachable);
        var ids = seen.keyIterator();
        for (reachable) |*id| id.* = ids.next().?.*;
        std.mem.sort(MonoType.TypeId, reachable, {}, struct {
            fn less(_: void, a: MonoType.TypeId, b: MonoType.TypeId) bool {
                return @backingInt(a) < @backingInt(b);
            }
        }.less);
        try self.expansion_arg_reachability.put(self.allocator, root, reachable);
        return reachable;
    }

    fn linkUntouchedLeafToInstance(
        self: *Solver,
        leaf_root: Type.TypeVarId,
        leaf_content: Type.Content,
        other: Type.TypeVarId,
        other_root: Type.TypeVarId,
    ) Allocator.Error!bool {
        if (!try self.canLinkUntouchedLeafToInstance(leaf_root, leaf_content, other, other_root)) return false;
        try self.program.types.setLink(leaf_root, other_root);
        return true;
    }

    /// Whether two unexpanded leaves of one Monotype would expand to the same
    /// graph, so linking them is the unification of their expansions. A
    /// leaf's expansion reads its clone context (a cycle's back-references
    /// reach that context's registered nodes) and its inherited argument
    /// scope. Two leaves that differ in either expand to graphs tied to
    /// different nodes, and only unifying those expansions relates those
    /// nodes; linking one leaf to the other would drop that relation, so
    /// which nodes end up related would depend on whether the leaves met
    /// before or after one of them expanded.
    fn leavesExpandAlike(self: *const Solver, a: Type.TypeVarId, left: MonoLeaf, b: Type.TypeVarId, right: MonoLeaf) bool {
        if (left.ctx != right.ctx) return false;
        const left_scope = self.leaf_arg_scopes.get(a);
        const right_scope = self.leaf_arg_scopes.get(b);
        if ((left_scope == null) != (right_scope == null)) return false;
        return left_scope == null or left_scope.? == right_scope.?;
    }

    fn leafOriginIs(self: *const Solver, ty: Type.TypeVarId, id: MonoType.TypeId) bool {
        const origin = self.leafOrigin(ty) orelse return false;
        return origin == id;
    }

    /// The lifted Monotype `ty` was created for. A delayed image is an
    /// instance of the Monotype its scheme node is one of.
    fn leafOrigin(self: *const Solver, ty: Type.TypeVarId) ?MonoType.TypeId {
        if (self.leaf_origins.get(ty)) |origin| return origin;
        return switch (self.program.types.get(ty)) {
            .image => |image| self.leaf_origins.get(image.node),
            .link, .unbound, .primitive, .named, .record, .tuple, .tag_union, .list, .box, .func, .lambda_set, .erased, .zst, .hole, .mono => null,
        };
    }

    fn unifyRoots(
        self: *Solver,
        stack: *std.ArrayList(UnifyFrame),
        finish_index: usize,
        a: Type.TypeVarId,
        b: Type.TypeVarId,
        left: Type.Content,
        right: Type.Content,
        structural_isolated: bool,
    ) Allocator.Error!void {
        if (transparentAliasBacking(left)) |backing| {
            stack.items[finish_index].finish.action = .{ .link_var_to_root = .{ .var_ = a, .target = backing } };
            try self.pushUnifyPair(stack, backing, b);
            return;
        }
        if (transparentAliasBacking(right)) |backing| {
            stack.items[finish_index].finish.action = .{ .link_var_to_root = .{ .var_ = b, .target = backing } };
            try self.pushUnifyPair(stack, a, backing);
            return;
        }
        if (try self.unifyLiftedNamedBacking(stack, finish_index, a, b, left, right, structural_isolated)) return;
        if (try self.unifyLiftedNamedBacking(stack, finish_index, b, a, right, left, structural_isolated)) return;
        if (try self.unifyPublicNamedBacking(a, b, right)) return;
        if (try self.unifyPublicNamedBacking(b, a, left)) return;

        switch (left) {
            .mono, .image => Common.invariant("lazy leaf reached unification unexpanded"),
            .primitive => |left_primitive| {
                if (right != .primitive) Common.invariant("primitive type failed Lambda Solved unification");
                if (left_primitive != right.primitive) {
                    Common.invariant("primitive types failed Lambda Solved unification");
                }
                try self.program.types.setLink(b, a);
            },
            .hole => {
                if (right != .hole) Common.invariant("a demand hole failed Lambda Solved unification");
                try self.program.types.setLink(b, a);
            },
            .zst => {
                if (right != .zst) Common.invariant("zero-sized type failed Lambda Solved unification");
                try self.program.types.setLink(b, a);
            },
            .erased => |left_erased| {
                if (right == .erased) {
                    const right_erased = right.erased;
                    if (left_erased.abi_fn != null and right_erased.abi_fn != null) {
                        // Recursive signatures reached through different graph
                        // sharing can have different source digests. Concrete
                        // ABI types remain authoritative and must unify.
                        try self.pushUnifyPair(stack, left_erased.abi_fn.?, right_erased.abi_fn.?);
                    } else if (!std.mem.eql(u8, left_erased.source_fn_ty.bytes[0..], right_erased.source_fn_ty.bytes[0..])) {
                        Common.invariant("erased callable source function types failed Lambda Solved unification");
                    }
                    const merged = try self.mergeLambdaSets(left_erased.members, right_erased.members);
                    try self.setMergedLinkRight(a, b, .{ .erased = .{
                        .source_fn_ty = left_erased.source_fn_ty,
                        .members = merged,
                        .abi_fn = left_erased.abi_fn orelse right_erased.abi_fn,
                    } });
                } else if (right == .lambda_set) {
                    const right_members = right.lambda_set;
                    const merged = try self.mergeLambdaSets(left_erased.members, right_members);
                    try self.setMergedLinkRight(a, b, .{ .erased = .{
                        .source_fn_ty = left_erased.source_fn_ty,
                        .members = merged,
                        .abi_fn = left_erased.abi_fn,
                    } });
                } else {
                    Common.invariant("erased callable type failed Lambda Solved unification");
                }
            },
            .lambda_set => |left_members| {
                if (right == .erased) {
                    const right_erased = right.erased;
                    const merged = try self.mergeLambdaSets(left_members, right_erased.members);
                    try self.setMergedLinkRight(a, b, .{ .erased = .{
                        .source_fn_ty = right_erased.source_fn_ty,
                        .members = merged,
                        .abi_fn = right_erased.abi_fn,
                    } });
                } else if (right == .lambda_set) {
                    const right_members = right.lambda_set;
                    const merged = try self.mergeLambdaSets(left_members, right_members);
                    try self.setMergedLinkRight(a, b, .{ .lambda_set = merged });
                } else {
                    Common.invariant("lambda set failed Lambda Solved unification");
                }
            },
            .func => |left_fn| {
                if (right != .func) Common.invariant("function type failed Lambda Solved unification");
                const right_fn = right.func;
                stack.items[finish_index].finish.action = .{ .link_rhs_to_lhs = .{ .lhs = a, .rhs = b } };
                try self.pushUnifyPair(stack, left_fn.ret, right_fn.ret);
                try self.pushUnifyPair(stack, left_fn.callable, right_fn.callable);
                try self.pushSpanPairs(stack, left_fn.args, right_fn.args, "function argument lists failed Lambda Solved unification");
            },
            .list => |left_elem| {
                if (right != .list) Common.invariant("list type failed Lambda Solved unification");
                stack.items[finish_index].finish.action = .{ .link_rhs_to_lhs = .{ .lhs = a, .rhs = b } };
                try self.pushUnifyPair(stack, left_elem, right.list);
            },
            .box => |left_elem| {
                if (right != .box) Common.invariant("box type failed Lambda Solved unification");
                stack.items[finish_index].finish.action = .{ .link_rhs_to_lhs = .{ .lhs = a, .rhs = b } };
                try self.pushUnifyPair(stack, left_elem, right.box);
            },
            .tuple => |left_items| {
                if (right != .tuple) Common.invariant("tuple type failed Lambda Solved unification");
                stack.items[finish_index].finish.action = .{ .link_rhs_to_lhs = .{ .lhs = a, .rhs = b } };
                try self.pushSpanPairs(stack, left_items, right.tuple, "tuple item lists failed Lambda Solved unification");
            },
            .record => |left_fields| {
                if (right != .record) Common.invariant("record type failed Lambda Solved unification");
                stack.items[finish_index].finish.action = .{ .link_rhs_to_lhs = .{ .lhs = a, .rhs = b } };
                try self.pushFieldPairs(stack, left_fields, right.record);
            },
            .tag_union => |left_tags| {
                if (right != .tag_union) Common.invariant("tag-union type failed Lambda Solved unification");
                const right_tags = right.tag_union;
                // Two rows that flow together become one row holding both
                // rows' tags (design.md "Row Joins"). The empty row is
                // uninhabited, so it contributes no tag and takes the
                // populated peer's row.
                if (left_tags.count() == 0) {
                    try self.program.types.setLink(a, b);
                    return;
                }
                if (right_tags.count() == 0) {
                    try self.program.types.setLink(b, a);
                    return;
                }
                const pairs_start = self.payload_pairs.items.len;
                defer self.payload_pairs.shrinkRetainingCapacity(pairs_start);
                const merged = try self.mergeTags(left_tags, right_tags, &self.payload_pairs);
                if (self.preserving_lifted_roots) {
                    stack.items[finish_index].finish.action = .{ .merge_root_slot_tags = .{ .lhs = a, .rhs = b } };
                } else {
                    try self.setMergedLinkRight(a, b, .{ .tag_union = merged });
                }
                try self.pushPayloadSpanPairs(stack, self.payload_pairs.items[pairs_start..]);
            },
            .named => |left_named| {
                if (right != .named) Common.invariant("named type failed Lambda Solved unification");
                const right_named = right.named;
                if (!std.meta.eql(left_named.def, right_named.def) or
                    left_named.kind != right_named.kind or
                    left_named.builtin_owner != right_named.builtin_owner)
                {
                    if (try self.unifyNominalOpaqueViews(stack, finish_index, a, b, left_named, right_named)) return;
                    Common.invariant("named type identity failed Lambda Solved unification");
                }
                if (left_named.backing.get()) |left_backing| {
                    const right_backing = right_named.backing.get() orelse Common.invariant("named type backing differed during Lambda Solved unification");
                    if (left_backing.use != right_backing.use) Common.invariant("named type backing use differed during Lambda Solved unification");
                    if (left_backing.authority == right_backing.authority) {
                        stack.items[finish_index].finish.action = .{ .link_rhs_to_lhs = .{ .lhs = a, .rhs = b } };
                        try self.pushUnifyPair(stack, left_backing.ty, right_backing.ty);
                    } else if (left_backing.authority == .generated_private) {
                        stack.items[finish_index].finish.action = .{ .link_rhs_to_lhs = .{ .lhs = a, .rhs = b } };
                        try self.pushRelate(stack, right_backing.ty, left_backing.ty);
                    } else if (right_backing.authority == .generated_private) {
                        stack.items[finish_index].finish.action = .{ .link_rhs_to_lhs = .{ .lhs = b, .rhs = a } };
                        try self.pushRelate(stack, left_backing.ty, right_backing.ty);
                    } else {
                        Common.invariant("named type backing authorities were incompatible during Lambda Solved unification");
                    }
                } else if (right_named.backing.get() != null) {
                    Common.invariant("named type backing differed during Lambda Solved unification");
                } else {
                    stack.items[finish_index].finish.action = .{ .link_rhs_to_lhs = .{ .lhs = a, .rhs = b } };
                    try self.pushSpanPairs(stack, left_named.args, right_named.args, "named type arguments failed Lambda Solved unification");
                }
            },
            .link, .unbound => unreachable, // processUnifyPair, the only caller, links unbound roots and rejects link roots first
        }
    }

    /// Whether a finish action joins the two unified types into one type,
    /// as opposed to settling a callable slot or an alias's own backing.
    fn joinsTypeRoots(action: UnifyFinishAction) bool {
        return switch (action) {
            .link_rhs_to_lhs, .link_structural_to_lifted_named, .merge_root_slot_tags => true,
            .none, .link_var_to_root => false,
        };
    }

    /// Write a merged callable or tag union into `lhs` and link `rhs` to it
    /// as soon as the pair is processed. The payload or capture pairs pushed
    /// after this see one class, so a nested unification that reaches either
    /// side extends the merged content rather than a stale copy of it.
    fn setMergedLinkRight(self: *Solver, lhs: Type.TypeVarId, rhs: Type.TypeVarId, merged: Type.Content) Allocator.Error!void {
        try self.program.types.set(lhs, merged);
        try self.program.types.setLink(rhs, lhs);
    }

    fn applyUnifyFinish(
        self: *Solver,
        stack: *std.ArrayList(UnifyFrame),
        action: UnifyFinishAction,
        structural_isolated: bool,
    ) Allocator.Error!void {
        switch (action) {
            .none => {},
            .merge_root_slot_tags => |link| {
                if (self.program.types.rootCompressed(link.lhs) != link.lhs or
                    self.program.types.rootCompressed(link.rhs) != link.rhs)
                {
                    return self.reunifyMovedPair(stack, link.lhs, link.rhs, structural_isolated);
                }
                // Payload relations may have extended these tag types. Merge
                // their current contents, never the spans from before the children.
                const left = self.program.types.get(link.lhs).tag_union;
                const right = self.program.types.get(link.rhs).tag_union;
                const pairs_start = self.payload_pairs.items.len;
                defer self.payload_pairs.shrinkRetainingCapacity(pairs_start);
                const merged = try self.mergeTags(left, right, &self.payload_pairs);
                try self.setMergedLinkRight(link.lhs, link.rhs, .{ .tag_union = merged });
                try self.pushPayloadSpanPairs(stack, self.payload_pairs.items[pairs_start..]);
            },
            .link_rhs_to_lhs => |link| {
                if (self.program.types.rootCompressed(link.lhs) == link.lhs and
                    self.program.types.rootCompressed(link.rhs) == link.rhs)
                {
                    if (link.lhs != link.rhs) try self.program.types.setLink(link.rhs, link.lhs);
                    return;
                }
                try self.reunifyMovedPair(stack, link.lhs, link.rhs, structural_isolated);
            },
            .link_var_to_root => |link| {
                // The alias resolves to whatever its backing's class is now.
                if (self.program.types.rootCompressed(link.var_) == link.var_) {
                    const target = self.program.types.rootCompressed(link.target);
                    if (target != link.var_) try self.program.types.setLink(link.var_, target);
                    return;
                }
                try self.reunifyMovedPair(stack, link.var_, link.target, structural_isolated);
            },
            .link_structural_to_lifted_named => |link| {
                const structural_root = self.program.types.rootCompressed(link.structural);
                const named_root = self.program.types.rootCompressed(link.named);
                if (structural_root == named_root or self.program.types.isOwnedNamedBacking(structural_root)) return;
                try self.program.types.setLink(structural_root, named_root);
            },
        }
    }

    /// A cyclic type can bring an endpoint of a pair into another class while
    /// the pair's own children are unified. Writing the pair's deferred link
    /// over that endpoint would split the class it joined, so the pair instead
    /// re-enters unification with the roots of the classes both sides belong
    /// to now.
    fn reunifyMovedPair(
        self: *Solver,
        stack: *std.ArrayList(UnifyFrame),
        lhs: Type.TypeVarId,
        rhs: Type.TypeVarId,
        structural_isolated: bool,
    ) Allocator.Error!void {
        const lhs_root = self.program.types.rootCompressed(lhs);
        const rhs_root = self.program.types.rootCompressed(rhs);
        if (lhs_root == rhs_root) return;
        try stack.append(self.allocator, .{ .process = .{
            .lhs = lhs_root,
            .rhs = rhs_root,
            .structural_isolated = structural_isolated,
        } });
    }

    /// Relate the definition-private nominal and opaque interface views of one
    /// checked definition without widening the opaque side's inspectability.
    /// Checking and Monotype have already established the exact TypeDef
    /// identity; Lambda Solved consumes that relation solely to propagate
    /// callable flow through the shared runtime representation.
    fn unifyNominalOpaqueViews(
        self: *Solver,
        stack: *std.ArrayList(UnifyFrame),
        finish_index: usize,
        left_ty: Type.TypeVarId,
        right_ty: Type.TypeVarId,
        left: anytype,
        right: anytype,
    ) Allocator.Error!bool {
        if (!sameMonoTypeDef(left.def, right.def) or
            left.builtin_owner != right.builtin_owner)
        {
            return false;
        }
        const left_is_nominal = left.kind == .nominal;
        const right_is_nominal = right.kind == .nominal;
        const left_is_opaque = left.kind == .@"opaque";
        const right_is_opaque = right.kind == .@"opaque";
        if (!((left_is_nominal and right_is_opaque) or
            (left_is_opaque and right_is_nominal)))
        {
            return false;
        }

        const left_backing = left.backing.get() orelse
            Common.invariant("nominal/opaque visibility relation lacked a checked runtime backing");
        const right_backing = right.backing.get() orelse
            Common.invariant("nominal/opaque visibility relation lacked a checked runtime backing");
        if (left_backing.authority != .checked_public or
            right_backing.authority != .checked_public)
        {
            Common.invariant("nominal/opaque visibility relation lacked checked-public backing authority");
        }
        if (left_is_nominal and left_backing.use != .inspectable) {
            Common.invariant("definition-private nominal view lacked inspectable backing authority");
        }
        if (right_is_nominal and right_backing.use != .inspectable) {
            Common.invariant("definition-private nominal view lacked inspectable backing authority");
        }
        if (left_is_opaque and left_backing.use != .runtime_layout_only) {
            Common.invariant("opaque interface view carried inspectable backing authority");
        }
        if (right_is_opaque and right_backing.use != .runtime_layout_only) {
            Common.invariant("opaque interface view carried inspectable backing authority");
        }

        linkAtFinish(stack, finish_index, if (left_is_opaque) left_ty else right_ty, if (left_is_opaque) right_ty else left_ty);
        try self.pushUnifyPair(stack, left_backing.ty, right_backing.ty);
        try self.pushSpanPairs(
            stack,
            left.args,
            right.args,
            "nominal/opaque type arguments failed Lambda Solved unification",
        );
        return true;
    }

    fn unifyPublicNamedBacking(
        self: *Solver,
        backing_ty: Type.TypeVarId,
        named_ty: Type.TypeVarId,
        named_content: Type.Content,
    ) Allocator.Error!bool {
        if (std.meta.activeTag(named_content) != .named) return false;
        const named = named_content.named;
        switch (named.kind) {
            .nominal, .@"opaque" => {},
            .alias => return false,
        }
        const backing = named.backing.get() orelse return false;
        if (backing.authority != .checked_public or backing.use != .inspectable) return false;
        if (!try self.typeIsProvenUninhabited(backing_ty)) return false;
        const backing_root = self.program.types.rootCompressed(backing_ty);
        const named_root = self.program.types.rootCompressed(named_ty);
        if (backing_root != named_root) {
            try self.program.types.setLink(backing_root, named_root);
        }
        return true;
    }

    fn unifyLiftedNamedBacking(
        self: *Solver,
        stack: *std.ArrayList(UnifyFrame),
        finish_index: usize,
        structural_ty: Type.TypeVarId,
        named_ty: Type.TypeVarId,
        structural_content: Type.Content,
        named_content: Type.Content,
        structural_isolated: bool,
    ) Allocator.Error!bool {
        const structural_tag = std.meta.activeTag(structural_content);
        if (structural_tag == .named or structural_tag == .link or structural_tag == .unbound) return false;
        if (std.meta.activeTag(named_content) != .named) return false;
        if (named_content.named.kind == .alias) return false;
        const backing_ty = liftedPairBacking(named_content, structural_tag) orelse return false;

        const working_structural = if (structural_isolated)
            structural_ty
        else
            try self.program.types.add(structural_content);
        if (!structural_isolated) {
            self.lift_count += 1;
            stack.items[finish_index].finish.action = .{ .link_structural_to_lifted_named = .{
                .structural = structural_ty,
                .named = named_ty,
            } };
        }
        try self.pushIsolatedStructuralPair(stack, working_structural, backing_ty);
        return true;
    }

    fn typeIsProvenUninhabited(self: *Solver, ty: Type.TypeVarId) Allocator.Error!bool {
        // A remembered answer needs no scan.
        if (self.uninhabited_memo.get(self.program.types.rootCompressed(ty))) |answer| {
            if (answer.epoch == self.program.types.mutation_epoch) return answer.uninhabited;
        }
        const var_count = self.program.types.varCount();
        if (self.uninhabited_path.bit_length < var_count) {
            try self.uninhabited_path.resize(self.allocator, var_count, false);
        }
        var scan = SolvedUninhabitedScan{ .solver = self, .entry_marks = self.solved_entry_marks };
        self.solved_entry_marks = .empty;
        defer {
            // A scan that ran inside this one has already returned its
            // list; this one's is then released.
            scan.entry_marks.clearRetainingCapacity();
            if (self.solved_entry_marks.capacity == 0) {
                self.solved_entry_marks = scan.entry_marks;
            } else scan.entry_marks.deinit(self.allocator);
        }
        return try SolvedUninhabitedScan.Eval.runWith(self.allocator, &self.solved_uninhabited_scratch, &scan, ty);
    }

    /// `typeIsProvenUninhabited` over the lifted Monotype store, for lazy
    /// leaves that have not materialized.
    fn monoProvenUninhabited(self: *Solver, id: MonoType.TypeId) Allocator.Error!bool {
        if (self.mono_uninhabited.get(id)) |result| return result;
        const type_count = self.lifted.types.types.len;
        if (self.mono_uninhabited_path.bit_length < type_count) {
            try self.mono_uninhabited_path.resize(self.allocator, type_count, false);
        }
        var scan = MonoUninhabitedScan{ .solver = self, .entry_stops = self.mono_entry_stops };
        self.mono_entry_stops = .empty;
        defer {
            // A scan that ran inside this one has already returned its
            // list; this one's is then released.
            scan.entry_stops.clearRetainingCapacity();
            if (self.mono_entry_stops.capacity == 0) {
                self.mono_entry_stops = scan.entry_stops;
            } else scan.entry_stops.deinit(self.allocator);
        }
        return try MonoUninhabitedScan.Eval.runWith(self.allocator, &self.mono_uninhabited_scratch, &scan, id);
    }

    /// Transfer Lambda Solved callable evidence from a checked-public value
    /// shape into its producer-authored generated-private representation.
    /// Monotype has already sealed both representations, so this relation
    /// deliberately preserves every composite and named root. Only callable
    /// slots (and still-open Lambda Solved slots) are unified. A checked-public
    /// inspectable named type may correspond to its structural backing in the
    /// private witness; walk through that backing without linking either root.
    fn pushRelate(
        self: *Solver,
        stack: *std.ArrayList(UnifyFrame),
        public_ty: Type.TypeVarId,
        private_ty: Type.TypeVarId,
    ) Allocator.Error!void {
        try stack.append(self.allocator, .{ .relate = .{ .public = public_ty, .private = private_ty } });
    }

    /// Relates one public/private pair, pushing the pairs it relates next.
    /// The pair stays active until its `relate_exit` frame pops, after
    /// everything it pushed. Components are pushed in order and then
    /// reversed so they are related in order.
    fn processRelate(
        self: *Solver,
        stack: *std.ArrayList(UnifyFrame),
        public_ty: Type.TypeVarId,
        private_ty: Type.TypeVarId,
    ) Allocator.Error!void {
        const public_root = self.program.types.rootCompressed(public_ty);
        const private_root = self.program.types.rootCompressed(private_ty);
        if (public_root == private_root) return;

        const pair = UnifyPair.init(public_root, private_root);
        if (!try self.active_private_evidence_relations.begin(self.allocator, pair)) return;
        stack.append(self.allocator, .{ .relate_exit = pair }) catch |err| {
            self.active_private_evidence_relations.retire(pair);
            return err;
        };
        const mark = stack.items.len;
        defer std.mem.reverse(UnifyFrame, stack.items[mark..]);

        const public = try self.resolvedContentAt(public_root);
        const private = try self.resolvedContentAt(private_root);
        const private_content_tag = std.meta.activeTag(private);
        if (public == .unbound or private == .unbound or
            public == .lambda_set or private == .lambda_set or
            public == .erased or private == .erased)
        {
            try self.pushUnifyPair(stack, public_root, private_root);
            return;
        }

        switch (public) {
            .unbound, .lambda_set, .erased => unreachable, // the check above hands these pairs to pushUnifyPair and returns
            .link => Common.invariant("Lambda Solved root returned a link"),
            .mono, .image => Common.invariant("lazy leaf reached the generated-private evidence relation unexpanded"),
            .primitive => |public_primitive| {
                if (private_content_tag != .primitive) Common.invariant("generated-private evidence relation received different type structure");
                if (public_primitive != private.primitive) Common.invariant("generated-private evidence relation received different primitive types");
            },
            .zst => if (private != .zst) Common.invariant("generated-private evidence relation received different type structure"),
            .hole => if (private != .hole) Common.invariant("generated-private evidence relation received different type structure"),
            .list => |public_elem| {
                if (private_content_tag != .list) Common.invariant("generated-private evidence relation received different type structure");
                try self.pushRelate(stack, public_elem, private.list);
            },
            .box => |public_elem| {
                if (private_content_tag != .box) Common.invariant("generated-private evidence relation received different type structure");
                try self.pushRelate(stack, public_elem, private.box);
            },
            .tuple => |public_items| {
                if (private_content_tag != .tuple) Common.invariant("generated-private evidence relation received different type structure");
                const private_items = private.tuple;
                if (public_items.count() != private_items.count()) {
                    Common.invariant("generated-private evidence relation received tuples of different arity");
                }
                for (0..public_items.count()) |index| {
                    try self.pushRelate(
                        stack,
                        self.program.types.spanItem(public_items, index),
                        self.program.types.spanItem(private_items, index),
                    );
                }
            },
            .record => |public_fields| {
                if (private_content_tag != .record) Common.invariant("generated-private evidence relation received different type structure");
                const private_fields = private.record;
                if (public_fields.count() != private_fields.count()) {
                    Common.invariant("generated-private evidence relation received records with different fields");
                }
                for (0..public_fields.count()) |index| {
                    const public_field = self.program.types.fieldItem(public_fields, index);
                    const private_field = self.program.types.fieldItem(private_fields, index);
                    if (public_field.name != private_field.name) {
                        Common.invariant("generated-private evidence relation received records with different fields");
                    }
                    try self.pushRelate(stack, public_field.ty, private_field.ty);
                    if ((public_field.value_ty.get() == null) != (private_field.value_ty.get() == null)) {
                        Common.invariant("generated-private evidence relation received different record field kinds");
                    }
                    if (public_field.value_ty.get()) |public_value_ty| {
                        try self.pushRelate(stack, public_value_ty, private_field.value_ty.get().?);
                    }
                }
            },
            .tag_union => |public_tags| {
                if (private_content_tag != .tag_union) Common.invariant("generated-private evidence relation received different type structure");
                try self.relateTagRows(stack, public_tags, private_root, private.tag_union);
            },
            .func => |public_fn| {
                if (private_content_tag != .func) Common.invariant("generated-private evidence relation received different type structure");
                const private_fn = private.func;
                if (public_fn.args.count() != private_fn.args.count()) {
                    Common.invariant("generated-private evidence relation received functions of different arity");
                }
                // These are two views of the same callable. Values cross
                // the call in both directions, not just the callable slot:
                // a later row join at either view changes the one call ABI.
                try self.pushSpanPairs(stack, public_fn.args, private_fn.args, "generated-private function argument arity changed");
                try self.pushUnifyPair(stack, public_fn.callable, private_fn.callable);
                try self.pushUnifyPair(stack, public_fn.ret, private_fn.ret);
            },
            .named => |public_named| {
                if (private_content_tag != .named) {
                    const public_backing = public_named.backing.get() orelse
                        Common.invariant("generated-private evidence relation could not traverse a public named type without backing");
                    if (public_backing.authority != .checked_public or public_backing.use != .inspectable) {
                        Common.invariant("generated-private evidence relation could not traverse an opaque public named type");
                    }
                    try self.pushRelate(stack, public_backing.ty, private_root);
                    return;
                }
                const private_named = private.named;
                const same_identity = public_named.kind == private_named.kind and
                    std.meta.eql(public_named.def, private_named.def) and
                    public_named.builtin_owner == private_named.builtin_owner;
                if (!same_identity) {
                    Common.invariant("generated-private evidence relation received different named types");
                }
                if (public_named.args.count() != private_named.args.count()) {
                    Common.invariant("generated-private evidence relation received named types with different arity");
                }
                for (0..public_named.args.count()) |index| {
                    try self.pushRelate(
                        stack,
                        self.program.types.spanItem(public_named.args, index),
                        self.program.types.spanItem(private_named.args, index),
                    );
                }
                if (public_named.backing.get()) |public_backing| {
                    const private_backing = private_named.backing.get() orelse
                        Common.invariant("generated-private evidence relation received different named backing presence");
                    if (public_backing.use != private_backing.use) {
                        Common.invariant("generated-private evidence relation received different named backing uses");
                    }
                    try self.pushRelate(stack, public_backing.ty, private_backing.ty);
                } else if (private_named.backing.get() != null) {
                    Common.invariant("generated-private evidence relation received different named backing presence");
                }
            },
        }
    }

    /// Relate a public tag row to the private row representing the same
    /// values. Monotype related the two rows exactly, but a row join can grow
    /// either one afterwards (design.md "Row Joins"): a widened result joined
    /// into the private row grows the representation, and a join that reached
    /// the public view before the relation grows the view.
    /// The private row is the representation, so it carries every tag either
    /// row holds. A tag both rows list relates its payloads; a tag only the
    /// private row lists was joined into the representation; a tag only the
    /// public view lists joins the private row here, as unifying the two rows
    /// would.
    fn relateTagRows(
        self: *Solver,
        stack: *std.ArrayList(UnifyFrame),
        public_tags: Type.Span,
        private_root: Type.TypeVarId,
        private_tags: Type.Span,
    ) Allocator.Error!void {
        self.countWork(.row_members, public_tags.count() + private_tags.count());
        const private_index = try self.tagRowIndex(private_tags);
        const joined = &self.merge_tags;
        joined.clearRetainingCapacity();
        for (0..public_tags.count()) |public_index| {
            const public_tag = self.program.types.tagItem(public_tags, public_index);
            var private_positions = private_index.positions(public_tag.name);
            const private_tag = while (private_positions.next()) |private_position| {
                const candidate = self.program.types.tagItem(private_tags, private_position);
                if (candidate.checked_name == public_tag.checked_name and
                    candidate.payloads.count() == public_tag.payloads.count()) break candidate;
            } else {
                try joined.append(self.allocator, public_tag);
                continue;
            };
            for (0..public_tag.payloads.count()) |payload_index| {
                try self.pushRelate(
                    stack,
                    self.program.types.spanItem(public_tag.payloads, payload_index),
                    self.program.types.spanItem(private_tag.payloads, payload_index),
                );
            }
        }
        if (joined.items.len == 0) return;
        for (0..private_tags.count()) |position| {
            try joined.append(self.allocator, self.program.types.tagItem(private_tags, position));
        }
        try self.program.types.set(private_root, .{ .tag_union = try self.addLabelOrderedTags(joined.items) });
    }

    /// The backing `unifyRoots` relates a bare structure of kind
    /// `structural` to when it meets this named type: an alias's backing
    /// (`transparentAliasBacking`), an inspectable backing, and an opaque
    /// type's checked public backing when the structure is a record or a tag
    /// union (both `unifyLiftedNamedBacking`). Those are the structures
    /// checking lifts into a named type, an opaque one included in its own
    /// module, and a lift changes no layout (design.md "Uncommitted Record
    /// Tails"). An opaque type relates to no other bare structure.
    fn liftedPairBacking(named_content: Type.Content, structural: std.meta.Tag(Type.Content)) ?Type.TypeVarId {
        const named = named_content.named;
        const backing = named.backing.get() orelse return null;
        if (named.kind == .alias) return backing.ty;
        return switch (backing.use) {
            .inspectable => backing.ty,
            .runtime_layout_only => switch (structural) {
                .record, .tag_union => switch (backing.authority) {
                    .checked_public => backing.ty,
                    .generated_private => null,
                },
                .link, .mono, .image, .unbound, .primitive, .hole, .zst, .named, .tuple, .list, .box, .func, .lambda_set, .erased => null,
            },
        };
    }

    fn transparentAliasBacking(content: Type.Content) ?Type.TypeVarId {
        if (std.meta.activeTag(content) != .named or content.named.kind != .alias) return null;
        return (content.named.backing.get() orelse Common.invariant("transparent alias reached Lambda Solved without a backing type")).ty;
    }

    /// Links `rhs` to `lhs` when the pair's finish frame pops, after every
    /// relation the pair pushed has completed.
    fn linkAtFinish(stack: *std.ArrayList(UnifyFrame), finish_index: usize, lhs: Type.TypeVarId, rhs: Type.TypeVarId) void {
        stack.items[finish_index].finish.action = .{ .link_rhs_to_lhs = .{ .lhs = lhs, .rhs = rhs } };
    }

    /// Push one `process` frame per span element, in reverse so the stack
    /// pops them in span order.
    fn pushSpanPairs(
        self: *Solver,
        stack: *std.ArrayList(UnifyFrame),
        lhs: Type.Span,
        rhs: Type.Span,
        comptime message: []const u8,
    ) Allocator.Error!void {
        if (lhs.count() != rhs.count()) Common.invariant(message);
        var i = lhs.count();
        while (i > 0) {
            i -= 1;
            const left_ty = self.program.types.spanItem(lhs, i);
            const right_ty = self.program.types.spanItem(rhs, i);
            try self.pushUnifyPair(stack, left_ty, right_ty);
        }
    }

    fn pushFieldPairs(self: *Solver, stack: *std.ArrayList(UnifyFrame), lhs: Type.Span, rhs: Type.Span) Allocator.Error!void {
        if (lhs.count() != rhs.count()) Common.invariant("record field count failed Lambda Solved unification");
        var i = lhs.count();
        while (i > 0) {
            i -= 1;
            const left_field = self.program.types.fieldItem(lhs, i);
            const right_field = self.program.types.fieldItem(rhs, i);
            if (left_field.name != right_field.name) Common.invariant("record field order failed Lambda Solved unification");
            try self.pushUnifyPair(stack, left_field.ty, right_field.ty);
            if ((left_field.value_ty.get() == null) != (right_field.value_ty.get() == null)) {
                Common.invariant("record field kind failed Lambda Solved unification");
            }
            if (left_field.value_ty.get()) |left_value_ty| {
                try self.pushUnifyPair(stack, left_value_ty, right_field.value_ty.get().?);
            }
        }
    }

    fn pushPayloadSpanPairs(self: *Solver, stack: *std.ArrayList(UnifyFrame), pairs: []const DeferredSpanPair) Allocator.Error!void {
        var i = pairs.len;
        while (i > 0) {
            i -= 1;
            try self.pushSpanPairs(stack, pairs[i].lhs, pairs[i].rhs, "tag payload count failed Lambda Solved unification");
        }
    }

    /// Rows and lambda sets at most this long are searched in place: a scan
    /// of a few labels costs less than building and probing an index.
    const row_scan_limit = 8;

    /// Positions of a stored row's labels by name, sorted by name then by
    /// position for binary search. A tag row may repeat a label (design.md
    /// "Row Joins": one label at two payload types is two variants), so a
    /// name's entries form a range; a record row never repeats a label. A row
    /// is short and its label ids are spread over the whole name table, so a
    /// sorted run holds it more compactly than a direct-indexed map. Each label
    /// kind keeps every row's run in one shared entry pool.
    fn RowNameIndex(comptime Name: type) type {
        return struct {
            const Self = @This();
            const Entry = struct { name: Name, position: u32 };

            len: u32,
            /// The index's run in the pool; an index with no entries owns no
            /// run.
            entries_start: u32,
            entries_len: u32,

            const fresh: Self = .{ .len = 0, .entries_start = 0, .entries_len = 0 };

            fn lessThan(_: void, lhs: Entry, rhs: Entry) bool {
                const lhs_key = @backingInt(lhs.name);
                const rhs_key = @backingInt(rhs.name);
                return lhs_key < rhs_key or (lhs_key == rhs_key and lhs.position < rhs.position);
            }

            /// Index the row `span` of `types` into `pool`, reusing this
            /// index's run when it ends the pool.
            fn rebuild(self: *Self, allocator: Allocator, pool: *std.ArrayList(Entry), types: *const Type.Store, span: Type.Span) Allocator.Error!void {
                if (self.entries_len != 0 and @as(usize, self.entries_start) + self.entries_len == pool.items.len) pool.shrinkRetainingCapacity(self.entries_start);
                const start = std.math.cast(u32, pool.items.len) orelse return error.OutOfMemory;
                _ = std.math.add(u32, start, span.len) catch return error.OutOfMemory;
                try pool.ensureUnusedCapacity(allocator, span.count());
                for (0..span.count()) |position| pool.appendAssumeCapacity(.{ .name = labelAt(Name, types, span, position), .position = @intCast(position) });
                std.sort.pdq(Entry, pool.items[start..], {}, lessThan);
                self.* = .{ .len = span.len, .entries_start = start, .entries_len = @intCast(span.count()) };
            }
        };
    }

    fn labelAt(comptime Name: type, types: *const Type.Store, span: Type.Span, position: usize) Name {
        if (Name == Type.names.TagNameId) return types.tagItem(span, position).name;
        if (Name == Type.names.RecordFieldNameId) return types.fieldItem(span, position).name;
        @compileError("row labels are tag or record field names");
    }

    /// Label positions of one stored row: the row itself when it is short
    /// enough to scan, its sorted index run otherwise.
    fn RowLabels(comptime Name: type) type {
        return struct {
            const Entry = RowNameIndex(Name).Entry;

            types: *const Type.Store,
            span: Type.Span,
            entries: ?[]const Entry,

            /// The first position of `name`, if the row holds it.
            fn get(self: @This(), name: Name) ?usize {
                var found = self.positions(name);
                return found.next();
            }

            /// The positions of `name`, in row order. A tag row may hold one
            /// label several times (design.md "Row Joins": one label at two
            /// payload types is two variants); a record row holds each once.
            fn positions(self: @This(), name: Name) Positions {
                const entries = self.entries orelse return .{ .row = self, .name = name, .cursor = 0, .end = self.span.count() };
                const key = @backingInt(name);
                var low: usize = 0;
                var high: usize = entries.len;
                while (low < high) {
                    const mid = low + (high - low) / 2;
                    const mid_key = @backingInt(entries[mid].name);
                    if (mid_key < key) low = mid + 1 else high = mid;
                }
                var end = low;
                while (end < entries.len and entries[end].name == name) end += 1;
                return .{ .row = self, .name = name, .cursor = low, .end = end };
            }

            /// The positions of one label: a range of the sorted index run,
            /// or the row's positions still to scan.
            const Positions = struct {
                row: RowLabels(Name),
                name: Name,
                cursor: usize,
                end: usize,

                fn next(self: *Positions) ?usize {
                    if (self.row.entries) |entries| {
                        if (self.cursor == self.end) return null;
                        const position = entries[self.cursor].position;
                        self.cursor += 1;
                        return position;
                    }
                    while (self.cursor < self.end) {
                        const position = self.cursor;
                        self.cursor += 1;
                        if (labelAt(Name, self.row.types, self.row.span, position) == self.name) return position;
                    }
                    return null;
                }
            };
        };
    }

    const TagRowIndex = RowNameIndex(Type.names.TagNameId);
    const RecordRowIndex = RowNameIndex(Type.names.RecordFieldNameId);

    /// Tag positions by name in `span`. The result reads the shared entry
    /// pool, so it is used before another tag row is indexed.
    fn tagRowIndex(self: *Solver, span: Type.Span) Allocator.Error!RowLabels(Type.names.TagNameId) {
        return .{ .types = &self.program.types, .span = span, .entries = try self.rowIndexEntries(TagRowIndex, &self.tag_row_indexes, &self.tag_row_index_entries, span) };
    }

    /// Field positions by name in `span`. The result reads the shared entry
    /// pool, so it is used before another record row is indexed.
    fn recordRowIndex(self: *Solver, span: Type.Span) Allocator.Error!RowLabels(Type.names.RecordFieldNameId) {
        return .{ .types = &self.program.types, .span = span, .entries = try self.rowIndexEntries(RecordRowIndex, &self.record_row_indexes, &self.record_row_index_entries, span) };
    }

    fn rowIndexEntries(
        self: *Solver,
        comptime Index: type,
        indexes: *collections.DenseMapUnmanaged(u32, Index),
        pool: *std.ArrayList(Index.Entry),
        span: Type.Span,
    ) Allocator.Error!?[]const Index.Entry {
        if (span.count() <= row_scan_limit) return null;
        const gop = try indexes.getOrPut(self.allocator, span.start);
        // A fresh index owns no run, so filling it never reuses the pool's
        // last run.
        if (!gop.found_existing) gop.value_ptr.* = Index.fresh;
        if (gop.value_ptr.len != span.len) try gop.value_ptr.rebuild(self.allocator, pool, &self.program.types, span);
        return pool.items[gop.value_ptr.entries_start..][0..gop.value_ptr.entries_len];
    }

    /// Merge two tag rows into one holding both rows' tags (design.md "Row
    /// Joins"). A left tag pairs with a right tag of the same label whose
    /// payloads it can unify with (`payloadsCompatible`), and the pair's
    /// payloads are returned for the caller to unify; a tag with no such
    /// partner stays its own variant, so one label can stand twice in the
    /// merged row, at two payload types. Each static type that reaches the
    /// row lists the label once, and selects its variant by payload
    /// (`tagPayloadsSpanFor`), so no reader observes the other variant.
    fn mergeTags(
        self: *Solver,
        lhs: Type.Span,
        rhs: Type.Span,
        payload_pairs: *std.ArrayList(DeferredSpanPair),
    ) Allocator.Error!Type.Span {
        self.countWork(.row_members, lhs.count() + rhs.count());
        const right_index = try self.tagRowIndex(rhs);
        const right_paired = &self.merge_right_paired;
        try right_paired.resize(self.allocator, rhs.count(), false);
        right_paired.unsetAll();
        var left_unpaired: usize = 0;
        for (0..lhs.count()) |left_index| {
            const left_tag = self.program.types.tagItem(lhs, left_index);
            var right_positions = right_index.positions(left_tag.name);
            const paired = while (right_positions.next()) |right_position| {
                if (right_paired.isSet(right_position)) continue;
                const right_tag = self.program.types.tagItem(rhs, right_position);
                if (!try self.payloadsCompatible(left_tag.payloads, right_tag.payloads)) continue;
                try payload_pairs.append(self.allocator, .{ .lhs = left_tag.payloads, .rhs = right_tag.payloads });
                right_paired.set(right_position);
                break true;
            } else false;
            if (!paired) left_unpaired += 1;
        }

        // Two rows with no tag in common still join: a procedure shared by
        // specializations whose rows differ only in tag names relates each
        // caller's row to one result, and both callers then carry the union.

        // The right row already holds every left tag: the merge is the right
        // row itself.
        if (left_unpaired == 0) return rhs;

        const merged = &self.merge_tags;
        merged.clearRetainingCapacity();
        for (0..lhs.count()) |left_index| {
            try merged.append(self.allocator, self.program.types.tagItem(lhs, left_index));
        }
        for (0..rhs.count()) |right_position| {
            if (right_paired.isSet(right_position)) continue;
            try merged.append(self.allocator, self.program.types.tagItem(rhs, right_position));
        }
        // Every right tag already sits in the left row: the merge is the
        // left row itself.
        if (merged.items.len == lhs.count()) return lhs;
        return try self.addLabelOrderedTags(merged.items);
    }

    /// Store a joined row's tags. A row's tags are ordered by label, as
    /// Monotype orders them, so two rows holding the same tags are one
    /// representation.
    fn addLabelOrderedTags(self: *Solver, tags: []Type.Tag) Allocator.Error!Type.Span {
        const name_store = self.lifted.names;
        std.mem.sort(Type.Tag, tags, name_store, struct {
            fn lessThan(store: @TypeOf(name_store), a: Type.Tag, b: Type.Tag) bool {
                return store.tagLabelTextLessThan(a.name, b.name);
            }
        }.lessThan);
        return try self.program.types.addTags(tags);
    }

    /// Merge two lambda sets. Every member naming a lambda carries the one
    /// capture span `functionType` gave that lambda's function, so a lambda in
    /// both sets already agrees on its captures and the merge only adds the
    /// members one set lacks.
    fn mergeLambdaSets(self: *Solver, lhs: Type.Span, rhs: Type.Span) Allocator.Error!Type.Span {
        // The merge keeps one set's members in order and appends the other's
        // missing members. The kept set is one that can grow in place at the
        // end of the member pool, so growing a long set by a few members never
        // copies it.
        const keep_rhs = !self.lambdaSetGrowsInPlace(lhs) and self.lambdaSetGrowsInPlace(rhs);
        const kept = if (keep_rhs) rhs else lhs;
        const other = if (keep_rhs) lhs else rhs;
        const kept_index = try self.lambdaSetIndex(kept);
        // `added` is the scratch list's suffix past the kept members a copy
        // would put in front of it.
        const members = &self.merge_members;
        members.clearRetainingCapacity();

        self.countWork(.lambda_members, other.count());
        for (0..other.count()) |i| {
            const other_member = self.program.types.memberItem(other, i);
            if (self.lambdaSetPosition(kept_index, other_member, kept)) |position| {
                const kept_member = self.program.types.memberItem(kept, position);
                if (!std.meta.eql(kept_member.captures, other_member.captures)) {
                    Common.invariant("one lambda reached Lambda Solved unification with two capture spans");
                }
                continue;
            }
            try members.append(self.allocator, other_member);
        }

        // Every other member already sits in the kept set: the merge is the
        // kept set itself.
        if (members.items.len == 0) return kept;
        // A kept set at the end of the member pool grows in place. Every set
        // sharing its start stays a prefix of it, so they all read the same
        // stored members.
        if (self.lambdaSetGrowsInPlace(kept)) {
            const added_count = members.items.len;
            _ = try self.program.types.addMembers(members.items);
            return .{ .start = kept.start, .len = @intCast(kept.count() + added_count) };
        }
        self.countWork(.lambda_copies, kept.count());
        const added_count = members.items.len;
        try members.ensureUnusedCapacity(self.allocator, kept.count());
        members.items.len += kept.count();
        std.mem.copyBackwards(Type.FnMember, members.items[kept.count()..], members.items[0..added_count]);
        for (0..kept.count()) |i| members.items[i] = self.program.types.memberItem(kept, i);
        return try self.program.types.addMembers(members.items);
    }

    /// Whether `span` is a nonempty set ending at the end of the member pool,
    /// so members appended to the pool extend it.
    fn lambdaSetGrowsInPlace(self: *const Solver, span: Type.Span) bool {
        return span.count() != 0 and @as(usize, span.start) + span.count() == self.program.types.fn_members.items.len;
    }

    const LambdaSetIndex = struct {
        len: u32,
        /// Positions by lambda and instantiation (`memberKey`).
        by_lambda: std.AutoHashMapUnmanaged(u64, u32),
    };

    /// A member's identity: its lambda at its instantiation. One lambda
    /// at two instantiations is two members.
    fn memberKey(member: Type.FnMember) u64 {
        return (@as(u64, @backingInt(member.lambda)) << 32) | @backingInt(member.inst);
    }

    /// The first position of `member`'s identity within `span`, a set
    /// sharing `index`'s start, or scanned in place when the set has no
    /// index.
    fn lambdaSetPosition(self: *const Solver, index: ?*const LambdaSetIndex, member: Type.FnMember, span: Type.Span) ?usize {
        const set_index = index orelse {
            for (0..span.count()) |position| {
                const candidate = self.program.types.memberItem(span, position);
                if (candidate.lambda == member.lambda and candidate.inst == member.inst) return position;
            }
            return null;
        };
        const found = set_index.by_lambda.get(memberKey(member)) orelse return null;
        return if (found < span.count()) found else null;
    }

    /// Member positions by lambda per stored lambda set, keyed by the set's
    /// start; null for a set short enough to scan. Stored members never
    /// change and a set grows only in place, so every set sharing a start is
    /// a prefix of the longest, and one index serves them all, extended as
    /// the longest grows.
    fn lambdaSetIndex(self: *Solver, span: Type.Span) Allocator.Error!?*const LambdaSetIndex {
        if (span.count() <= row_scan_limit) return null;
        const gop = try self.lambda_set_indexes.getOrPut(self.allocator, span.start);
        if (!gop.found_existing) gop.value_ptr.* = .{ .len = 0, .by_lambda = .empty };
        if (gop.value_ptr.len >= span.len) return gop.value_ptr;
        try gop.value_ptr.by_lambda.ensureUnusedCapacity(self.allocator, span.len - gop.value_ptr.len);
        for (gop.value_ptr.len..span.count()) |index| {
            const entry = try gop.value_ptr.by_lambda.getOrPut(self.allocator, memberKey(self.program.types.memberItem(span, index)));
            if (!entry.found_existing) entry.value_ptr.* = @intCast(index);
        }
        gop.value_ptr.len = span.len;
        return gop.value_ptr;
    }

    fn solvedTypeDigest(self: *Solver, ty: Type.TypeVarId) Allocator.Error!Type.names.TypeDigest {
        var hasher = TypeDigestHasher.init();
        var active = self.solved_position_pool.acquire();
        defer self.solved_position_pool.release(&active);
        try self.writeSolvedTypeDigest(&hasher, ty, &active);
        return .{ .bytes = hasher.finalResult() };
    }

    /// One step of a solved type digest: a write, a type to digest, or the
    /// end of a type's digest.
    const DigestAction = union(enum) {
        visit: Type.TypeVarId,
        /// `writeBytes`
        bytes: []const u8,
        /// A raw 32-byte identity.
        raw: [32]u8,
        word: u32,
        optional_word: ?u32,
        field_default: ?MonoType.FieldDefault,
        /// The type left the active path.
        leave: Type.TypeVarId,
    };

    /// Write the digest of `ty`. Each type's digest is its writes and its
    /// components' digests in order; the pending steps wait on an explicit
    /// stack so type nesting never becomes native call depth.
    fn writeSolvedTypeDigest(
        self: *Solver,
        hasher: *TypeDigestHasher,
        ty: Type.TypeVarId,
        active: *collections.DenseMap(Type.TypeVarId, u32),
    ) Allocator.Error!void {
        var actions: std.ArrayList(DigestAction) = .empty;
        defer actions.deinit(self.allocator);
        errdefer for (actions.items) |action| switch (action) {
            .leave => |root| _ = active.remove(root),
            .visit, .bytes, .raw, .word, .optional_word, .field_default => {},
        };
        try actions.append(self.allocator, .{ .visit = ty });
        while (actions.pop()) |action| switch (action) {
            .visit => |child| try self.expandSolvedTypeDigest(hasher, child, active, &actions),
            .bytes => |bytes| writeBytes(hasher, bytes),
            .raw => |raw| hasher.update(&raw),
            .word => |word| writeU32(hasher, word),
            .optional_word => |word| writeOptionalU32(hasher, word),
            .field_default => |default| MonoType.writeFieldDefaultDigest(self.lifted.names, hasher, default),
            .leave => |root| _ = active.remove(root),
        };
    }

    /// Write a back reference for a type already on the active path, or
    /// push the steps of its digest.
    fn expandSolvedTypeDigest(
        self: *Solver,
        hasher: *TypeDigestHasher,
        ty: Type.TypeVarId,
        active: *collections.DenseMap(Type.TypeVarId, u32),
        actions: *std.ArrayList(DigestAction),
    ) Allocator.Error!void {
        var root = ty;
        var content: Type.Content = undefined;
        while (true) {
            root = self.program.types.rootCompressed(root);
            content = try self.resolvedContentAt(root);

            // Materializing a lazy leaf can link it to an existing clone.
            // Re-root before recording this node in the active traversal.
            const materialized_root = self.program.types.rootCompressed(root);
            if (materialized_root != root) {
                root = materialized_root;
                continue;
            }

            // Transparent aliases have no runtime or source-function identity;
            // their backing supplies the erased-callable digest identity.
            root = transparentAliasBacking(content) orelse break;
        }

        if (active.get(root)) |position| {
            // Stack positions, unlike TypeVarIds, are stable across separately
            // cloned but isomorphic recursive type graphs.
            writeBytes(hasher, "cycle");
            writeU32(hasher, position);
            return;
        }

        // This type's steps are listed in order, then reversed so the first
        // is popped next.
        const start = actions.items.len;
        try actions.append(self.allocator, .{ .leave = root });
        try active.putNoClobber(root, @intCast(active.count()));
        const types = &self.program.types;
        const name_store = self.lifted.names;
        switch (content) {
            .mono, .image => Common.invariant("lazy leaf reached digest hashing unexpanded"),
            .link => Common.invariant("Lambda Solved root returned a link"),
            .unbound => Common.invariant("unresolved Lambda Solved type reached erased callable digest"),
            .primitive => |primitive| {
                try self.addDigestActions(actions, &.{ .{ .bytes = "primitive" }, .{ .bytes = @tagName(primitive) } });
            },
            .zst => try self.addDigestActions(actions, &.{.{ .bytes = "zst" }}),
            .hole => try self.addDigestActions(actions, &.{.{ .bytes = "roc.monotype.hole" }}),
            .erased => |erased| try self.addDigestActions(actions, &.{ .{ .bytes = "erased" }, .{ .raw = erased.source_fn_ty.bytes } }),
            .func => |func| {
                try self.addDigestActions(actions, &.{.{ .bytes = "func" }});
                try self.addSpanDigestActions(actions, func.args);
                try self.addDigestActions(actions, &.{.{ .visit = func.ret }});
            },
            .list => |elem| try self.addDigestActions(actions, &.{ .{ .bytes = "list" }, .{ .visit = elem } }),
            .box => |elem| try self.addDigestActions(actions, &.{ .{ .bytes = "box" }, .{ .visit = elem } }),
            .tuple => |items| {
                try self.addDigestActions(actions, &.{.{ .bytes = "tuple" }});
                try self.addSpanDigestActions(actions, items);
            },
            .record => |fields| {
                try self.addDigestActions(actions, &.{ .{ .bytes = "record" }, .{ .word = @intCast(fields.count()) } });
                for (0..fields.count()) |index| {
                    const field = types.fieldItem(fields, index);
                    try self.addDigestActions(actions, &.{
                        .{ .bytes = name_store.recordFieldLabelText(field.name) },
                        .{ .field_default = field.default.get() },
                    });
                    if (field.value_ty.get()) |value_ty| {
                        try self.addDigestActions(actions, &.{ .{ .bytes = "field-optional-value" }, .{ .visit = value_ty } });
                    } else {
                        try self.addDigestActions(actions, &.{.{ .bytes = "field-inline-value" }});
                    }
                    try self.addDigestActions(actions, &.{.{ .visit = field.ty }});
                }
            },
            .tag_union => |tags| {
                try self.addDigestActions(actions, &.{ .{ .bytes = "tag_union" }, .{ .word = @intCast(tags.count()) } });
                for (0..tags.count()) |index| {
                    const tag = types.tagItem(tags, index);
                    try self.addDigestActions(actions, &.{.{ .bytes = name_store.tagLabelText(tag.name) }});
                    try self.addSpanDigestActions(actions, tag.payloads);
                }
            },
            .named => |named| {
                try self.addDigestActions(actions, &.{
                    .{ .bytes = "named" },
                    .{ .raw = named.named_type.module.bytes },
                    .{ .bytes = name_store.moduleIdentityBytes(named.def.module) },
                    .{ .optional_word = named.def.source_decl.get() },
                    .{ .bytes = name_store.typeNameText(named.def.type_name) },
                    .{ .bytes = @tagName(named.kind) },
                });
                if (named.builtin_owner.get()) |owner| {
                    try self.addDigestActions(actions, &.{ .{ .bytes = "builtin" }, .{ .bytes = @tagName(owner) } });
                } else {
                    try self.addDigestActions(actions, &.{.{ .bytes = "not-builtin" }});
                }
                try self.addSpanDigestActions(actions, named.args);
            },
            .lambda_set => |members| {
                try self.addDigestActions(actions, &.{ .{ .bytes = "lambda_set" }, .{ .word = @intCast(members.count()) } });
                for (0..members.count()) |member_index| {
                    const member = types.memberItem(members, member_index);
                    try self.addDigestActions(actions, &.{
                        .{ .word = @backingInt(member.lambda) },
                        .{ .word = @intCast(member.captures.count()) },
                    });
                    for (0..member.captures.count()) |capture_index| {
                        const capture = types.captureItem(member.captures, capture_index);
                        try self.addDigestActions(actions, &.{
                            .{ .word = @backingInt(capture.symbol) },
                            .{ .visit = capture.ty },
                        });
                    }
                }
            },
        }
        // The `leave` step stays last, below this type's other steps.
        std.mem.reverse(DigestAction, actions.items[start + 1 ..]);
    }

    fn addDigestActions(self: *Solver, actions: *std.ArrayList(DigestAction), steps: []const DigestAction) Allocator.Error!void {
        try actions.appendSlice(self.allocator, steps);
    }

    fn addSpanDigestActions(self: *Solver, actions: *std.ArrayList(DigestAction), span: Type.Span) Allocator.Error!void {
        try actions.append(self.allocator, .{ .word = @intCast(span.count()) });
        for (0..span.count()) |index| {
            try actions.append(self.allocator, .{ .visit = self.program.types.spanItem(span, index) });
        }
    }
};

fn writeBytes(hasher: *TypeDigestHasher, bytes: []const u8) void {
    writeU32(hasher, @intCast(bytes.len));
    hasher.update(bytes);
}

fn writeOptionalU32(hasher: *TypeDigestHasher, value: ?u32) void {
    if (value) |v| {
        hasher.update(&[_]u8{1});
        writeU32(hasher, v);
    } else {
        hasher.update(&[_]u8{0});
    }
}

fn writeU32(hasher: *TypeDigestHasher, value: u32) void {
    const little = std.mem.nativeToLittle(u32, value);
    hasher.update(std.mem.asBytes(&little));
}

const ReachabilityMasks = struct {
    contains_callable: std.DynamicBitSetUnmanaged,
    contains_tag_row: std.DynamicBitSetUnmanaged,
    reaches_cycle: std.DynamicBitSetUnmanaged,
    /// Per lifted Monotype: the cycle it lies on (`markCycleMembers`), if any.
    cycle_components: []collections.OptionalU32,

    fn deinit(self: *ReachabilityMasks, allocator: Allocator) void {
        allocator.free(self.cycle_components);
        self.reaches_cycle.deinit(allocator);
        self.contains_tag_row.deinit(allocator);
        self.contains_callable.deinit(allocator);
    }
};

/// Every lifted Monotype's parents: the types that hold it as a direct
/// component.
const ParentIndex = struct {
    /// `parents[starts[child]..starts[child + 1]]` are `child`'s parents.
    parents: []u32,
    starts: []u32,

    const Walk = struct {
        fn children(store: MonoType.Store.View, content: MonoType.Content, callback: anytype) void {
            switch (content) {
                .primitive, .zst, .hole, .erased => {},
                .list, .box => |elem| callback.child(elem),
                .tuple => |items| for (store.span(items)) |item| callback.child(item),
                .record => |fields| for (store.fieldSpan(fields)) |field| {
                    callback.child(field.ty);
                    if (field.value_ty.get()) |value_ty| callback.child(value_ty);
                },
                .tag_union => |tags| for (store.tagSpan(tags)) |tag| {
                    for (store.span(tag.payloads)) |payload| callback.child(payload);
                },
                .named => |named| {
                    for (store.span(named.args)) |arg| callback.child(arg);
                    if (named.backing.get()) |backing| callback.child(backing.ty);
                    for (store.declaredFieldSpan(named.declared_order)) |declared| switch (declared) {
                        .named => {},
                        .padding => |padding_ty| callback.child(padding_ty),
                    };
                },
                .func => |func| {
                    for (store.span(func.args)) |arg| callback.child(arg);
                    callback.child(func.ret);
                },
            }
        }
    };

    fn build(allocator: Allocator, types: MonoType.Store.View) Allocator.Error!ParentIndex {
        const count = types.types.len;
        const edge_counts = try allocator.alloc(u32, count);
        defer allocator.free(edge_counts);
        @memset(edge_counts, 0);
        for (0..count) |content_index| {
            const content = types.get(@fromBackingInt(@intCast(content_index)));
            const Counter = struct {
                counts: []u32,
                fn child(self: @This(), ty: MonoType.TypeId) void {
                    self.counts[@backingInt(ty)] += 1;
                }
            };
            Walk.children(types, content, Counter{ .counts = edge_counts });
        }

        const starts = try allocator.alloc(u32, count + 1);
        errdefer allocator.free(starts);
        starts[0] = 0;
        for (edge_counts, 0..) |edge_count, index| {
            starts[index + 1] = starts[index] + edge_count;
        }
        const parents = try allocator.alloc(u32, starts[count]);
        errdefer allocator.free(parents);
        const parent_writes = try allocator.dupe(u32, starts[0..count]);
        defer allocator.free(parent_writes);
        for (0..count) |parent_index| {
            const content = types.get(@fromBackingInt(@intCast(parent_index)));
            const Filler = struct {
                parents: []u32,
                writes: []u32,
                parent: u32,
                fn child(self: @This(), ty: MonoType.TypeId) void {
                    const child_index = @backingInt(ty);
                    self.parents[self.writes[child_index]] = self.parent;
                    self.writes[child_index] += 1;
                }
            };
            Walk.children(types, content, Filler{ .parents = parents, .writes = parent_writes, .parent = @intCast(parent_index) });
        }
        return .{ .parents = parents, .starts = starts };
    }

    fn deinit(self: *ParentIndex, allocator: Allocator) void {
        allocator.free(self.parents);
        allocator.free(self.starts);
    }

    /// Add to `set` every type that reaches a type already in it.
    fn markAncestors(self: *const ParentIndex, allocator: Allocator, set: *std.DynamicBitSetUnmanaged) Allocator.Error!void {
        var work = std.ArrayList(u32).empty;
        defer work.deinit(allocator);
        var members = set.iterator(.{});
        while (members.next()) |index| try work.append(allocator, @intCast(index));
        while (work.pop()) |index| {
            for (self.parents[self.starts[index]..self.starts[index + 1]]) |parent| {
                if (set.isSet(parent)) continue;
                set.set(parent);
                try work.append(allocator, parent);
            }
        }
    }
};

/// Reverse-reachability over the lifted Monotype store: from `func` and
/// `erased` nodes (types whose clones need fresh callable slots), and from
/// structural tag unions (types whose clones join
/// where their values flow).
fn computeReachabilityMasks(allocator: Allocator, types: MonoType.Store.View) Allocator.Error!ReachabilityMasks {
    const count = types.types.len;
    var index_ = try ParentIndex.build(allocator, types);
    defer index_.deinit(allocator);

    var flags = try std.DynamicBitSetUnmanaged.initEmpty(allocator, count);
    errdefer flags.deinit(allocator);
    var rows = try std.DynamicBitSetUnmanaged.initEmpty(allocator, count);
    errdefer rows.deinit(allocator);
    for (0..count) |index| {
        const content = types.get(@fromBackingInt(@intCast(index)));
        switch (std.meta.activeTag(content)) {
            .func, .erased => flags.set(index),
            .tag_union => rows.set(index),
            .primitive, .zst, .hole, .list, .box, .tuple, .record, .named => {},
        }
    }
    try index_.markAncestors(allocator, &flags);
    try index_.markAncestors(allocator, &rows);

    var cycle = try std.DynamicBitSetUnmanaged.initEmpty(allocator, count);
    errdefer cycle.deinit(allocator);
    const components = try allocator.alloc(collections.OptionalU32, count);
    errdefer allocator.free(components);
    try markCycleMembers(allocator, index_.parents, index_.starts, &cycle, components);
    try index_.markAncestors(allocator, &cycle);
    return .{
        .contains_callable = flags,
        .contains_tag_row = rows,
        .reaches_cycle = cycle,
        .cycle_components = components,
    };
}

/// A Monotype that lies on no cycle.
/// Mark every lifted Monotype that lies on a cycle: a member of a strongly
/// connected component with more than one type, or a type that is its own
/// child. Each such component gets its own id in `components`; every other
/// type's entry is absent. Two types share an id exactly when each
/// reaches the other. Tarjan's algorithm over child edges, on an explicit
/// stack.
fn markCycleMembers(
    allocator: Allocator,
    parents: []const u32,
    parent_starts: []const u32,
    cycle: *std.DynamicBitSetUnmanaged,
    components: []collections.OptionalU32,
) Allocator.Error!void {
    const count = cycle.bit_length;
    cycle.unsetAll();
    @memset(components, .none);
    var next_component: u32 = 0;
    // Child edges are the parent edges reversed.
    const child_starts = try allocator.alloc(u32, count + 1);
    defer allocator.free(child_starts);
    @memset(child_starts, 0);
    for (0..count) |child| {
        for (parents[parent_starts[child]..parent_starts[child + 1]]) |parent| child_starts[parent + 1] += 1;
    }
    for (0..count) |index| child_starts[index + 1] += child_starts[index];
    const children = try allocator.alloc(u32, child_starts[count]);
    defer allocator.free(children);
    const child_writes = try allocator.dupe(u32, child_starts[0..count]);
    defer allocator.free(child_writes);
    for (0..count) |child| {
        for (parents[parent_starts[child]..parent_starts[child + 1]]) |parent| {
            children[child_writes[parent]] = @intCast(child);
            child_writes[parent] += 1;
        }
    }
    // Visit indices are issued from one, so zero marks an unvisited node.
    const unvisited: u32 = 0;
    const index_of = try allocator.alloc(u32, count);
    defer allocator.free(index_of);
    @memset(index_of, unvisited);
    const low = try allocator.alloc(u32, count);
    defer allocator.free(low);
    const on_stack = try allocator.alloc(bool, count);
    defer allocator.free(on_stack);
    @memset(on_stack, false);
    var component = std.ArrayList(u32).empty;
    defer component.deinit(allocator);
    const Frame = struct { node: u32, next: u32 };
    var frames = std.ArrayList(Frame).empty;
    defer frames.deinit(allocator);
    var next_index: u32 = 1;

    for (0..count) |start| {
        if (index_of[start] != unvisited) continue;
        try frames.append(allocator, .{ .node = @intCast(start), .next = child_starts[start] });
        index_of[start] = next_index;
        low[start] = next_index;
        next_index += 1;
        try component.append(allocator, @intCast(start));
        on_stack[start] = true;
        while (frames.items.len > 0) {
            const frame = &frames.items[frames.items.len - 1];
            const node = frame.node;
            if (frame.next < child_starts[node + 1]) {
                const child = children[frame.next];
                frame.next += 1;
                if (child == node) cycle.set(node);
                if (index_of[child] == unvisited) {
                    index_of[child] = next_index;
                    low[child] = next_index;
                    next_index += 1;
                    try component.append(allocator, child);
                    on_stack[child] = true;
                    try frames.append(allocator, .{ .node = child, .next = child_starts[child] });
                } else if (on_stack[child]) {
                    low[node] = @min(low[node], index_of[child]);
                }
                continue;
            }
            frames.items.len -= 1;
            if (frames.items.len > 0) {
                const parent = frames.items[frames.items.len - 1].node;
                low[parent] = @min(low[parent], low[node]);
            }
            if (low[node] != index_of[node]) continue;
            const component_start = std.mem.findScalarLast(u32, component.items, node).?;
            const members = component.items[component_start..];
            for (members) |member| on_stack[member] = false;
            if (members.len > 1) {
                for (members) |member| cycle.set(member);
            }
            // A one-type component lies on a cycle only through its own child
            // edge, which marked it above.
            if (cycle.isSet(node)) {
                for (members) |member| components[member] = .some(next_component);
                next_component += 1;
            }
            component.items.len = component_start;
        }
    }
}

/// Decides whether a solved type is proven uninhabited. A type on the active
/// path is not.
const SolvedUninhabitedScan = struct {
    solver: *Solver,
    /// Path stops seen by this walk: a variable already on the path answers
    /// provisionally, so no answer above it is remembered.
    path_stops: u32 = 0,
    /// For each variable on the active path, the walk's state when it
    /// entered: its answer is remembered only when nothing below it stopped
    /// at the path and the type store was not mutated meanwhile.
    entry_marks: std.ArrayList(EntryMark) = .empty,

    const EntryMark = struct { path_stops: u32, mono_stops: u32, epoch: u64 };

    const Eval = AnyAll.Evaluation(Type.TypeVarId, SolvedUninhabitedScan);

    pub fn enter(self: *SolvedUninhabitedScan, items: Eval.Items, ty: Type.TypeVarId) Allocator.Error!Eval.Expansion {
        const types = &self.solver.program.types;
        const root = types.rootCompressed(ty);
        if (self.solver.uninhabited_memo.get(root)) |answer| {
            if (answer.epoch == types.mutation_epoch) return .{ .value = answer.uninhabited };
        }
        // Reading a delayed image makes the types it refers to, so the path
        // set grows with the store.
        if (self.solver.uninhabited_path.bit_length < types.varCount()) {
            try self.solver.uninhabited_path.resize(self.solver.allocator, types.varCount(), false);
        }
        if (self.solver.uninhabited_path.isSet(@backingInt(root))) {
            self.path_stops += 1;
            return .{ .value = false };
        }
        const raw = types.get(root);
        const scanned = if (raw == .image) try self.solver.resolvedContentAt(root) else raw;
        const expansion: Eval.Expansion = switch (scanned) {
            .image => unreachable, // resolvedContentAt returns an image's content
            // Probe leaves against the lifted store instead of materializing:
            // uninhabitedness is a pure function of the Monotype.
            .mono => |leaf| .{ .value = try self.solver.monoProvenUninhabited(leaf.id) },
            .named => |named| blk: {
                const backing = named.backing.get() orelse break :blk .{ .value = false };
                if (backing.use != .inspectable) break :blk .{ .value = false };
                try items.add(backing.ty);
                break :blk .{ .group = .any };
            },
            // Uninhabited when every tag has an uninhabited payload.
            .tag_union => |tags| blk: {
                if (tags.count() == 0) break :blk .{ .value = true };
                for (0..tags.count()) |tag_index| {
                    const tag = types.tagItem(tags, tag_index);
                    try items.group(.any, tag.payloads.count());
                    for (0..tag.payloads.count()) |payload_index| try items.add(types.spanItem(tag.payloads, payload_index));
                }
                break :blk .{ .group = .all };
            },
            .tuple => |elems| blk: {
                for (0..elems.count()) |index| try items.add(types.spanItem(elems, index));
                break :blk .{ .group = .any };
            },
            .record => |fields| blk: {
                for (0..fields.count()) |index| try items.add(types.fieldItem(fields, index).ty);
                break :blk .{ .group = .any };
            },
            .box => |payload| blk: {
                try items.add(payload);
                break :blk .{ .group = .any };
            },
            .list, .func, .primitive, .lambda_set, .erased, .zst, .hole, .link, .unbound => .{ .value = false },
        };
        if (expansion == .group) {
            try self.entry_marks.append(self.solver.allocator, .{
                .path_stops = self.path_stops,
                .mono_stops = self.solver.mono_uninhabited_path_stops,
                .epoch = types.mutation_epoch,
            });
            self.solver.uninhabited_path.set(@backingInt(root));
        }
        return expansion;
    }

    pub fn exit(self: *SolvedUninhabitedScan, ty: Type.TypeVarId, result: ?bool) std.mem.Allocator.Error!void {
        const types = &self.solver.program.types;
        const root = types.rootCompressed(ty);
        self.solver.uninhabited_path.unset(@backingInt(root));
        const mark = self.entry_marks.pop().?;
        const value = result orelse return;
        if (mark.path_stops != self.path_stops or
            mark.mono_stops != self.solver.mono_uninhabited_path_stops or
            mark.epoch != types.mutation_epoch) return;
        try self.solver.uninhabited_memo.put(root, .{ .epoch = mark.epoch, .uninhabited = value });
    }
};

/// Decides whether a lifted Monotype is proven uninhabited. A type on the
/// active path is not. A type's answer is remembered only when no type below
/// it stopped at the active path, since such an answer depends on the path.
const MonoUninhabitedScan = struct {
    solver: *Solver,
    /// The solver's path-stop count when each type on the active path entered.
    entry_stops: std.ArrayList(u32) = .empty,

    const Eval = AnyAll.Evaluation(MonoType.TypeId, MonoUninhabitedScan);

    pub fn enter(self: *MonoUninhabitedScan, items: Eval.Items, id: MonoType.TypeId) Allocator.Error!Eval.Expansion {
        if (self.solver.mono_uninhabited.get(id)) |result| return .{ .value = result };
        if (self.solver.mono_uninhabited_path.isSet(@backingInt(id))) {
            self.solver.mono_uninhabited_path_stops += 1;
            return .{ .value = false };
        }
        const types = self.solver.lifted.types;
        const expansion: Eval.Expansion = switch (types.get(id)) {
            .named => |named| blk: {
                const backing = named.backing.get() orelse break :blk .{ .value = false };
                if (backing.use != .inspectable) break :blk .{ .value = false };
                try items.add(backing.ty);
                break :blk .{ .group = .any };
            },
            // Uninhabited when every tag has an uninhabited payload.
            .tag_union => |tags| blk: {
                const tag_span = types.tagSpan(tags);
                if (tag_span.len == 0) break :blk .{ .value = true };
                for (tag_span) |tag| {
                    const payloads = types.span(tag.payloads);
                    try items.group(.any, payloads.len);
                    for (payloads) |payload| try items.add(payload);
                }
                break :blk .{ .group = .all };
            },
            .tuple => |elems| blk: {
                for (types.span(elems)) |item| try items.add(item);
                break :blk .{ .group = .any };
            },
            .record => |fields| blk: {
                for (types.fieldSpan(fields)) |field| try items.add(field.ty);
                break :blk .{ .group = .any };
            },
            .box => |payload| blk: {
                try items.add(payload);
                break :blk .{ .group = .any };
            },
            .list, .func, .primitive, .erased, .zst, .hole => .{ .value = false },
        };
        if (expansion == .group) {
            try self.entry_stops.append(self.solver.allocator, self.solver.mono_uninhabited_path_stops);
            self.solver.mono_uninhabited_path.set(@backingInt(id));
        }
        return expansion;
    }

    pub fn exit(self: *MonoUninhabitedScan, id: MonoType.TypeId, result: ?bool) std.mem.Allocator.Error!void {
        self.solver.mono_uninhabited_path.unset(@backingInt(id));
        const stops = self.entry_stops.pop().?;
        const value = result orelse return;
        if (stops == self.solver.mono_uninhabited_path_stops) try self.solver.mono_uninhabited.put(id, value);
    }
};

const TypeCloner = struct {
    solver: *Solver,
    map: collections.DenseMap(MonoType.TypeId, Type.TypeVarId),
    /// Unification rewrites var contents in place (alias backings, named
    /// absorption, uninhabited links), so clones that can still reach `unify`
    /// must stay per-use. After solving no var is unified again, and every
    /// unbound callable slot of a finalization clone closes empty, so
    /// finalization shares one clone per Monotype.
    share: bool = false,
    /// One-level mode: children lower to lazy leaves instead of eager clones,
    /// clone-invariant ones in the shared context and the rest as
    /// `existingClone` decides, reusing a context's existing var when the
    /// Monotype already occurs in it. Absent when the expanding leaf has no
    /// context. Read only in lazy mode (`lazy_parent` present). Used by
    /// `expandMonoRoot`.
    lazy_ctx: collections.OptionalU32 = .none,
    /// The Monotype of the leaf a lazy expansion materializes; present
    /// exactly in one-level mode.
    lazy_parent: MonoType.MaybeTypeId = .none,
    /// The argument scope (`Solver.arg_scopes`) of the lazy expansion: a
    /// named type's own, which registers its positional components, or the
    /// one the expanding leaf was created under, which only reads it.
    arg_scope: ?ArgScope = null,

    const ArgScope = struct { id: u32, registers: bool };

    fn init(solver: *Solver) TypeCloner {
        return .{
            .solver = solver,
            .map = solver.clone_map_pool.acquire(),
        };
    }

    fn deinit(self: *TypeCloner) void {
        self.solver.clone_map_pool.release(&self.map);
    }

    /// Clone a Monotype into the solver's store. Cloning a type clones its
    /// component types from inside its own clone; each unfinished clone waits
    /// in a `CloneFrame` on one heap-backed stack, so type nesting never
    /// becomes native call depth. Components clone, and spans are added, in
    /// the order a direct recursive clone visited them.
    fn lower(self: *TypeCloner, ty: MonoType.TypeId) Allocator.Error!Type.TypeVarId {
        if (try self.existingClone(ty)) |existing| return existing;
        const allocator = self.solver.allocator;
        var stack: std.ArrayList(CloneFrame) = self.solver.spare_clone_stacks.pop() orelse .empty;
        const frames = &stack;
        defer {
            while (frames.items.len > 0) {
                self.solver.releaseCloneLists(&frames.items[frames.items.len - 1].build);
                frames.items.len -= 1;
            }
            self.solver.spare_clone_stacks.append(allocator, stack) catch stack.deinit(allocator);
        }
        // A frame is built in place on the stack, so a begun frame's build
        // is always owned by the stack.
        try self.beginClone(try frames.addOne(allocator), ty);
        var input: ?Type.TypeVarId = null;
        while (true) {
            const frame = &frames.items[frames.items.len - 1];
            if (input) |lowered| try frame.build.results.append(allocator, lowered);
            input = null;
            const child = while (frame.build.next < frame.build.parts.items.len) {
                const part = frame.build.parts.items[frame.build.next];
                frame.build.next += 1;
                const child_ty = try self.issueClonePart(&frame.build, part) orelse continue;
                if (try self.existingClone(child_ty)) |existing| {
                    try frame.build.results.append(allocator, existing);
                    continue;
                }
                break child_ty;
            } else null;
            if (child) |child_ty| {
                try self.beginClone(try frames.addOne(allocator), child_ty);
                continue;
            }
            const finished = &frames.items[frames.items.len - 1];
            const lowered = try self.finishClone(&finished.build);
            const finished_ty = finished.ty;
            const reserved = finished.reserved;
            const shareable = finished.shareable;
            self.solver.releaseCloneLists(&finished.build);
            frames.items.len -= 1;
            try self.solver.program.types.set(reserved, lowered);
            self.solver.registerNamedBacking(lowered);
            if (shareable) try self.solver.shared_clones.put(finished_ty, reserved);
            if (frames.items.len == 0) return reserved;
            input = reserved;
        }
    }

    /// The clone `ty` already has, or that lazy mode creates without
    /// descending; null when it must be cloned.
    ///
    /// In lazy mode, two occurrences of one Monotype beneath one root are one
    /// var only where something requires it: a clone-invariant type is one
    /// shared clone everywhere; a named type's argument scope binds a
    /// backing position of an argument's Monotype to that argument; one
    /// instance of a cycle has one var per type on the cycle, so a recursive
    /// type's back-reference reaches the node it recurs into. Every other
    /// occurrence is a fresh leaf of its own, so two
    /// fields of one record, or a callback's argument and result, never
    /// share callable slots merely because their Monotypes are equal.
    fn existingClone(self: *TypeCloner, ty: MonoType.TypeId) Allocator.Error!?Type.TypeVarId {
        if (self.lazy_parent != .none) {
            const parent_ctx = self.lazy_ctx;
            // A clone-invariant child is the same shared clone wherever it
            // occurs, exactly as a clone-invariant root is: it has nothing to
            // solve, so unifying two of its occurrences reaches one var
            // instead of walking two copies of its structure. A positional
            // child (`LeafSharing.positional`) is a fresh leaf at every
            // occurrence, registered in no context.
            const sharing = self.solver.leafSharing(ty);
            if (sharing == .positional) {
                if (self.arg_scope) |scope| {
                    if (self.solver.arg_scopes.items[scope.id].get(ty)) |existing| return existing;
                }
                const created = try self.solver.program.types.add(.{ .mono = .{ .id = ty, .ctx = .none } });
                try self.solver.leaf_origins.put(created, ty);
                if (self.arg_scope) |scope| {
                    try self.solver.leaf_arg_scopes.put(created, scope.id);
                    if (scope.registers) try self.solver.arg_scopes.items[scope.id].put(ty, created);
                }
                return created;
            }
            if (sharing == .context) {
                if (self.arg_scope) |scope| {
                    if (self.solver.arg_scopes.items[scope.id].get(ty)) |existing| return existing;
                }
                if (!self.sameInstance(parent_ctx, ty)) {
                    // A child on no cycle with its parent begins a tree of its
                    // own: nothing beneath it leads back into this context.
                    const created = try self.solver.program.types.add(.{ .mono = .{ .id = ty, .ctx = .none } });
                    try self.solver.leaf_origins.put(created, ty);
                    try self.bindInArgScope(ty, created);
                    return created;
                }
            }
            const ctx: u32 = if (sharing == .shared) try self.solver.sharedLeafContext() else parent_ctx.get().?;
            const map = &self.solver.leaf_contexts.items[ctx];
            if (map.get(ty)) |existing| {
                if (sharing == .context) try self.registerInArgScope(ty, existing);
                return existing;
            }
            const created = try self.solver.program.types.add(.{ .mono = .{ .id = ty, .ctx = .some(ctx) } });
            try self.solver.leaf_origins.put(created, ty);
            try map.put(ty, created);
            if (sharing == .context) {
                try self.bindInArgScope(ty, created);
            } else if (self.arg_scope) |scope| {
                try self.solver.leaf_arg_scopes.put(created, scope.id);
            }
            return created;
        }
        if (self.map.get(ty)) |cached| return cached;
        if (self.share) {
            // A clone-invariant Monotype that solving expanded in the shared
            // leaf context is one var everywhere, so finalization clones
            // reuse it: a named type whose arguments were read lazily and
            // whose backing is cloned only here must agree with itself. A
            // shared leaf still lazy here is finalized through this clone
            // and links to it instead.
            if (self.solver.expandedSharedLeaf(ty)) |existing| return existing;
            // A shared clone stays out of this clone's memo.
            return self.solver.shared_clones.get(ty);
        }
        return null;
    }

    /// Whether a callable-bearing or cyclic child `ty` of this expansion
    /// joins the expanding leaf's context: when the child lies on the same
    /// cycle as its parent, so both are parts of one instance of that cycle.
    fn sameInstance(self: *const TypeCloner, parent_ctx: collections.OptionalU32, ty: MonoType.TypeId) bool {
        if (parent_ctx == .none) return false;
        const component = self.solver.cycle_components[@backingInt(ty)];
        return component != .none and component == self.solver.cycle_components[@backingInt(self.lazy_parent.get().?)];
    }

    /// Record that `created` reads this expansion's argument scope, and bind
    /// it there when the expansion is the named type that owns the scope.
    fn bindInArgScope(self: *TypeCloner, ty: MonoType.TypeId, created: Type.TypeVarId) Allocator.Error!void {
        const scope = self.arg_scope orelse return;
        try self.solver.leaf_arg_scopes.put(created, scope.id);
        try self.registerInArgScope(ty, created);
    }

    fn registerInArgScope(self: *TypeCloner, ty: MonoType.TypeId, node: Type.TypeVarId) Allocator.Error!void {
        const scope = self.arg_scope orelse return;
        if (scope.registers) try self.solver.arg_scopes.items[scope.id].put(ty, node);
    }

    const CloneFrame = struct {
        ty: MonoType.TypeId,
        reserved: Type.TypeVarId,
        shareable: bool,
        build: CloneBuild,
    };

    /// One component a clone lowers, or a store entry it adds, in order.
    const ClonePart = union(enum) {
        ty: MonoType.TypeId,
        /// Add the components lowered since result `start` as one span.
        span: usize,
        /// A function's fresh callable slot.
        callable,
        /// A named type's backing, found structurally when it is reached.
        backing: struct { def: MonoType.TypeDef, ty: MonoType.TypeId },
    };

    const CloneBuild = struct {
        content: MonoType.Content,
        parts: std.ArrayList(ClonePart) = .empty,
        next: usize = 0,
        results: std.ArrayList(Type.TypeVarId) = .empty,
        spans: std.ArrayList(Type.Span) = .empty,
    };

    /// A build's lists, pooled on the solver between builds.
    const CloneLists = struct {
        parts: std.ArrayList(ClonePart) = .empty,
        results: std.ArrayList(Type.TypeVarId) = .empty,
        spans: std.ArrayList(Type.Span) = .empty,

        fn deinit(self: *CloneLists, allocator: Allocator) void {
            self.parts.deinit(allocator);
            self.results.deinit(allocator);
            self.spans.deinit(allocator);
        }
    };

    /// Begin cloning `ty` in `frame`, which is written in place: a frame
    /// holds the type's content and three lists, so it is never copied.
    /// The frame's build owns its lists before anything can fail.
    fn beginClone(self: *TypeCloner, frame: *CloneFrame, ty: MonoType.TypeId) Allocator.Error!void {
        self.solver.countWork(.clones, 1);
        frame.* = .{
            .ty = ty,
            .reserved = undefined,
            .shareable = self.share,
            .build = .{ .content = self.solver.lifted.types.get(ty) },
        };
        self.solver.acquireCloneLists(&frame.build);
        const reserved = try self.solver.program.types.add(.unbound);
        try self.map.put(ty, reserved);
        frame.reserved = reserved;
        try self.planClone(&frame.build);
    }

    /// Lower one Monotype content whose components are cloned already or,
    /// in lazy mode, become lazy leaves.
    fn lowerContent(self: *TypeCloner, content: MonoType.Content) Allocator.Error!Type.Content {
        std.debug.assert(self.lazy_parent != .none);
        const allocator = self.solver.allocator;
        var build = CloneBuild{ .content = content };
        self.solver.acquireCloneLists(&build);
        defer self.solver.releaseCloneLists(&build);
        try self.planClone(&build);
        for (build.parts.items) |part| {
            const child = try self.issueClonePart(&build, part) orelse continue;
            try build.results.append(allocator, (try self.existingClone(child)).?);
        }
        return try self.finishClone(&build);
    }

    inline fn addClonePart(self: *TypeCloner, build: *CloneBuild, part: ClonePart) Allocator.Error!void {
        if (build.parts.items.len == build.parts.capacity) try build.parts.ensureUnusedCapacity(self.solver.allocator, 1);
        build.parts.appendAssumeCapacity(part);
    }

    fn addCloneSpanParts(self: *TypeCloner, build: *CloneBuild, start: *usize, span: MonoType.Span) Allocator.Error!void {
        const items = self.solver.lifted.types.span(span);
        for (items) |item| try self.addClonePart(build, .{ .ty = item });
        try self.addClonePart(build, .{ .span = start.* });
        start.* += items.len;
    }

    fn planClone(self: *TypeCloner, build: *CloneBuild) Allocator.Error!void {
        const types = self.solver.lifted.types;
        var start: usize = 0;
        switch (build.content) {
            .primitive, .zst, .hole, .erased => {},
            .list, .box => |elem| try self.addClonePart(build, .{ .ty = elem }),
            .tuple => |items| try self.addCloneSpanParts(build, &start, items),
            .record => |fields| for (types.fieldSpan(fields)) |field| {
                try self.addClonePart(build, .{ .ty = field.ty });
                if (field.value_ty.get()) |value_ty| try self.addClonePart(build, .{ .ty = value_ty });
            },
            .tag_union => |tags| for (types.tagSpan(tags)) |tag| try self.addCloneSpanParts(build, &start, tag.payloads),
            .named => |named| {
                try self.addCloneSpanParts(build, &start, named.args);
                if (named.backing.get()) |raw_backing| try self.addClonePart(build, if (raw_backing.authority == .generated_private)
                    .{ .ty = raw_backing.ty }
                else
                    .{ .backing = .{ .def = named.def, .ty = raw_backing.ty } });
                for (types.declaredFieldSpan(named.declared_order)) |entry| switch (entry) {
                    .named => {},
                    .padding => |ty| try self.addClonePart(build, .{ .ty = ty }),
                };
            },
            .func => |fn_ty| {
                try self.addCloneSpanParts(build, &start, fn_ty.args);
                try self.addClonePart(build, .callable);
                try self.addClonePart(build, .{ .ty = fn_ty.ret });
            },
        }
    }

    /// Carry out a part that needs no clone, or return the type it clones.
    fn issueClonePart(self: *TypeCloner, build: *CloneBuild, part: ClonePart) Allocator.Error!?MonoType.TypeId {
        const allocator = self.solver.allocator;
        switch (part) {
            .ty => |ty| return ty,
            .backing => |backing| return try self.structuralBackingForNamed(backing.def, backing.ty),
            .span => |start| {
                try build.spans.append(allocator, try self.solver.program.types.addSpan(build.results.items[start..]));
                return null;
            },
            .callable => {
                try build.results.append(allocator, try self.solver.program.types.add(.unbound));
                return null;
            },
        }
    }

    /// Reads a clone's lowered components and spans in the order it listed
    /// them.
    const CloneReader = struct {
        build: *const CloneBuild,
        result: usize = 0,
        span: usize = 0,

        fn next(self: *CloneReader) Type.TypeVarId {
            const lowered = self.build.results.items[self.result];
            self.result += 1;
            return lowered;
        }

        fn nextSpan(self: *CloneReader) Type.Span {
            const span = self.build.spans.items[self.span];
            self.span += 1;
            self.result += span.count();
            return span;
        }
    };

    fn finishClone(self: *TypeCloner, build: *CloneBuild) Allocator.Error!Type.Content {
        const allocator = self.solver.allocator;
        const types = self.solver.lifted.types;
        const store = &self.solver.program.types;
        var reader = CloneReader{ .build = build };
        return switch (build.content) {
            .primitive => |primitive| .{ .primitive = primitive },
            .zst => .zst,
            .hole => .hole,
            .erased => |source_fn_ty| .{ .erased = .{ .source_fn_ty = source_fn_ty, .members = .empty() } },
            .list => .{ .list = reader.next() },
            .box => .{ .box = reader.next() },
            .tuple => .{ .tuple = reader.nextSpan() },
            .record => |fields| blk: {
                const lowered = try allocator.alloc(Type.Field, fields.len);
                defer allocator.free(lowered);
                for (types.fieldSpan(fields), lowered) |field, *out| {
                    const field_ty = reader.next();
                    out.* = .{
                        .name = field.name,
                        .ty = field_ty,
                        .value_ty = .of(if (field.value_ty != .none) reader.next() else null),
                        .default = field.default,
                    };
                }
                break :blk .{ .record = try store.addFields(lowered) };
            },
            .tag_union => |tags| blk: {
                const lowered = try allocator.alloc(Type.Tag, tags.len);
                defer allocator.free(lowered);
                for (types.tagSpan(tags), lowered) |tag, *out| {
                    out.* = .{
                        .name = tag.name,
                        .checked_name = tag.checked_name,
                        .payloads = reader.nextSpan(),
                    };
                }
                break :blk .{ .tag_union = try store.addTags(lowered) };
            },
            .named => |named| blk: {
                const args = reader.nextSpan();
                const backing: Type.OptionalNamedBacking = .of(if (named.backing.get()) |raw_backing| .{
                    .ty = reader.next(),
                    .use = raw_backing.use,
                    .authority = raw_backing.authority,
                } else null);
                const declared = types.declaredFieldSpan(named.declared_order);
                const declared_order = if (declared.len == 0) Type.Span.empty() else declared: {
                    const lowered = try allocator.alloc(Type.DeclaredField, declared.len);
                    defer allocator.free(lowered);
                    for (declared, lowered) |entry, *out| out.* = switch (entry) {
                        .named => |name| .{ .named = name },
                        .padding => .{ .padding = reader.next() },
                    };
                    break :declared try store.addDeclaredFields(lowered);
                };
                break :blk .{ .named = .{
                    .named_type = named.named_type,
                    .def = named.def,
                    .kind = named.kind,
                    .builtin_owner = named.builtin_owner,
                    .args = args,
                    .backing = backing,
                    .declared_order = declared_order,
                } };
            },
            .func => blk: {
                const args = reader.nextSpan();
                const callable = reader.next();
                break :blk .{ .func = .{
                    .args = args,
                    .callable = callable,
                    .ret = reader.next(),
                } };
            },
        };
    }

    fn structuralBackingForNamed(
        self: *TypeCloner,
        owner_def: MonoType.TypeDef,
        backing: MonoType.TypeId,
    ) Allocator.Error!MonoType.TypeId {
        var seen = self.solver.mono_set_pool.acquire();
        defer self.solver.mono_set_pool.release(&seen);
        var current = backing;
        while (true) {
            if (seen.contains(current)) return current;
            try seen.put(current, {});
            const content = self.solver.lifted.types.get(current);
            if (std.meta.activeTag(content) != .named) return current;
            if (content.named.kind != .alias and !sameMonoTypeDef(content.named.def, owner_def)) return current;
            const next = content.named.backing.get() orelse return current;
            current = next.ty;
        }
    }
};

fn sameMonoTypeDef(left: MonoType.TypeDef, right: MonoType.TypeDef) bool {
    return left.module == right.module and
        left.type_name == right.type_name and
        left.source_decl == right.source_decl and
        left.site == right.site;
}

test "solved type digest treats a transparent alias as its backing" {
    const allocator = std.testing.allocator;

    var program = Ast.Program.init(allocator, emptyLiftedProgramForTest(allocator));
    defer program.deinit();
    const name_store = &program.lifted.names;

    var solver = try Solver.init(allocator, &program);
    defer solver.deinit();
    const backing = try program.types.add(.{ .primitive = .u64 });
    const module = try name_store.internModuleIdentity(&(@as([32]u8, @splat(0xA5))));
    const type_name = try name_store.internTypeName("Count");
    const alias = try program.types.add(.{ .named = .{
        .named_type = .{ .module = .{} },
        .def = .{ .module = module, .type_name = type_name },
        .kind = .alias,
        .args = .empty(),
        .backing = .some(.{ .ty = backing, .use = .inspectable }),
    } });

    const backing_digest = try solver.solvedTypeDigest(backing);
    const alias_digest = try solver.solvedTypeDigest(alias);
    try std.testing.expect(std.mem.eql(u8, backing_digest.bytes[0..], alias_digest.bytes[0..]));
}

test "solved type digest is stable across clone-isomorphic cycles" {
    const allocator = std.testing.allocator;

    var program = Ast.Program.init(allocator, emptyLiftedProgramForTest(allocator));
    defer program.deinit();
    const name_store = &program.lifted.names;

    var solver = try Solver.init(allocator, &program);
    defer solver.deinit();
    const field_name = try name_store.internRecordFieldLabel("step");
    const callable = try program.types.add(.{ .lambda_set = .empty() });

    const record_a = try program.types.add(.unbound);
    const function_a = try program.types.add(.{ .func = .{
        .args = .empty(),
        .callable = callable,
        .ret = record_a,
    } });
    const fields_a = try program.types.addFields(&.{.{ .name = field_name, .ty = function_a, .default = .none }});
    try program.types.set(record_a, .{ .record = fields_a });

    const record_b = try program.types.add(.unbound);
    const function_b = try program.types.add(.{ .func = .{
        .args = .empty(),
        .callable = callable,
        .ret = record_b,
    } });
    const fields_b = try program.types.addFields(&.{.{ .name = field_name, .ty = function_b, .default = .none }});
    try program.types.set(record_b, .{ .record = fields_b });

    const digest_a = try solver.solvedTypeDigest(record_a);
    const digest_b = try solver.solvedTypeDigest(record_b);
    try std.testing.expect(std.mem.eql(u8, digest_a.bytes[0..], digest_b.bytes[0..]));
}

test "lambda solved erased callable digest includes record field default identity" {
    const gpa = std.testing.allocator;

    var program = Ast.Program.init(gpa, emptyLiftedProgramForTest(gpa));
    defer program.deinit();
    const name_store = &program.lifted.names;
    const field_name = try name_store.internRecordFieldLabel("retries");
    const module = try name_store.internModuleIdentity(&(@as([32]u8, @splat(0xD5))));

    const value_ty = try program.types.add(.{ .primitive = .u8 });
    const plain_ty = try program.types.add(.{ .record = try program.types.addFields(&.{.{
        .name = field_name,
        .ty = value_ty,
        .default = .none,
    }}) });
    const first_default_ty = try program.types.add(.{ .record = try program.types.addFields(&.{.{
        .name = field_name,
        .ty = value_ty,
        .default = .some(.{ .module = module, .expr_node = 3 }),
    }}) });
    const second_default_ty = try program.types.add(.{ .record = try program.types.addFields(&.{.{
        .name = field_name,
        .ty = value_ty,
        .default = .some(.{ .module = module, .expr_node = 4 }),
    }}) });

    var solver = try Solver.init(gpa, &program);
    defer solver.deinit();

    const plain_digest = try solver.solvedTypeDigest(plain_ty);
    const first_default_digest = try solver.solvedTypeDigest(first_default_ty);
    const second_default_digest = try solver.solvedTypeDigest(second_default_ty);
    try std.testing.expect(!std.mem.eql(u8, plain_digest.bytes[0..], first_default_digest.bytes[0..]));
    try std.testing.expect(!std.mem.eql(u8, first_default_digest.bytes[0..], second_default_digest.bytes[0..]));
}

test "inspectable backing unification isolates the structural type variable once" {
    const allocator = std.testing.allocator;

    var program = Ast.Program.init(allocator, emptyLiftedProgramForTest(allocator));
    defer program.deinit();

    const structural = try program.types.add(.{ .primitive = .u64 });
    var backing = try program.types.add(.{ .primitive = .u64 });
    for (0..4) |_| {
        backing = try program.types.add(.{ .named = .{
            .named_type = undefined,
            .def = undefined,
            .kind = .nominal,
            .args = .empty(),
            .backing = .some(.{ .ty = backing, .use = .inspectable }),
        } });
    }
    const outer_named = backing;
    const vars_before_unify = program.types.varCount();

    var solver = try Solver.init(allocator, &program);
    defer solver.deinit();

    try solver.unify(structural, outer_named);

    try std.testing.expectEqual(vars_before_unify + 1, program.types.varCount());
    try std.testing.expectEqual(program.types.root(outer_named), program.types.root(structural));
    try std.testing.expectEqual(Type.Content{ .primitive = .u64 }, try solver.shapeContent(structural));
}

test "inspectable backing unification never redirects an owned backing to its nominal type" {
    const allocator = std.testing.allocator;

    var program = Ast.Program.init(allocator, emptyLiftedProgramForTest(allocator));
    defer program.deinit();

    const backing = try program.types.add(.{ .primitive = .u64 });
    const named = try program.types.add(.{ .named = .{
        .named_type = undefined,
        .def = undefined,
        .kind = .nominal,
        .args = .empty(),
        .backing = .some(.{ .ty = backing, .use = .inspectable }),
    } });
    const backing_representative = try program.types.add(.{ .primitive = .u64 });

    var solver = try Solver.init(allocator, &program);
    defer solver.deinit();
    program.types.markNamedBacking(backing);
    try program.types.setLink(backing, backing_representative);

    try solver.unify(backing, named);

    try std.testing.expectEqual(backing_representative, program.types.root(backing));
    try std.testing.expect(program.types.root(backing) != program.types.root(named));
    try std.testing.expect(program.types.isOwnedNamedBacking(backing));
    try std.testing.expectEqual(Type.Content{ .primitive = .u64 }, program.types.rootContent(backing));
}

test "generated-private evidence traverses a public inspectable named backing" {
    const allocator = std.testing.allocator;
    var lifted = emptyLiftedProgramForTest(allocator);
    var program = Ast.Program.init(allocator, lifted);
    lifted = undefined;
    defer program.deinit();

    const field_name = try program.lifted.names.internRecordFieldLabel("step");
    const tag_name = try program.lifted.names.internTagLabel("Done");
    const tags = try program.types.addTags(&.{.{ .name = tag_name, .checked_name = tag_name, .payloads = .empty() }});
    const public_ret = try program.types.add(.{ .tag_union = tags });
    const private_ret = try program.types.add(.{ .tag_union = tags });
    const public_callable = try program.types.add(.unbound);
    const private_callable = try program.types.add(.{ .lambda_set = try program.types.addMembers(&.{.{
        .lambda = @fromBackingInt(@intCast(1)),
        .captures = .empty(),
        .inst = Ast.Polymorphism.identity(0),
    }}) });
    const public_fn = try program.types.add(.{ .func = .{
        .args = .empty(),
        .callable = public_callable,
        .ret = public_ret,
    } });
    const private_fn = try program.types.add(.{ .func = .{
        .args = .empty(),
        .callable = private_callable,
        .ret = private_ret,
    } });
    const public_backing = try program.types.add(.{ .record = try program.types.addFields(&.{.{
        .name = field_name,
        .ty = public_fn,
        .default = .none,
    }}) });
    const private_record = try program.types.add(.{ .record = try program.types.addFields(&.{.{
        .name = field_name,
        .ty = private_fn,
        .default = .none,
    }}) });
    const public_named = try program.types.add(.{ .named = .{
        .named_type = undefined,
        .def = undefined,
        .kind = .nominal,
        .args = .empty(),
        .backing = .some(.{ .ty = public_backing, .use = .inspectable }),
    } });

    var solver = try Solver.init(allocator, &program);
    defer solver.deinit();
    try solver.relateGeneratedPrivateEvidence(public_named, private_record);

    try std.testing.expectEqual(
        program.types.rootCompressed(public_callable),
        program.types.rootCompressed(private_callable),
    );
    try std.testing.expectEqual(program.types.rootCompressed(public_ret), program.types.rootCompressed(private_ret));
    try std.testing.expect(program.types.rootCompressed(public_named) != program.types.rootCompressed(private_record));
    try std.testing.expect(program.types.rootCompressed(public_backing) != program.types.rootCompressed(private_record));
}

test "unifying a cyclic function type keeps a class its endpoint joined during the unification" {
    const allocator = std.testing.allocator;
    var program = Ast.Program.init(allocator, emptyLiftedProgramForTest(allocator));
    defer program.deinit();

    const field_name = try program.lifted.names.internRecordFieldLabel("rest");
    const callable = try program.types.add(.{ .lambda_set = .empty() });

    // `X = () -> { rest: X }` and `B = () -> { rest: B }` are each their own
    // cycle, and `A = () -> { rest: X }` enters X's. Unifying A with B unifies
    // X with B inside A and B's own return types, so B joins X's class before
    // A and B finish.
    const x_record = try program.types.add(.unbound);
    const x_fn = try program.types.add(.{ .func = .{ .args = .empty(), .callable = callable, .ret = x_record } });
    try program.types.set(x_record, .{ .record = try program.types.addFields(&.{.{ .name = field_name, .ty = x_fn, .default = .none }}) });

    const b_record = try program.types.add(.unbound);
    const b_fn = try program.types.add(.{ .func = .{ .args = .empty(), .callable = callable, .ret = b_record } });
    try program.types.set(b_record, .{ .record = try program.types.addFields(&.{.{ .name = field_name, .ty = b_fn, .default = .none }}) });

    const a_record = try program.types.add(.{ .record = try program.types.addFields(&.{.{ .name = field_name, .ty = x_fn, .default = .none }}) });
    const a_fn = try program.types.add(.{ .func = .{ .args = .empty(), .callable = callable, .ret = a_record } });

    var solver = try Solver.init(allocator, &program);
    defer solver.deinit();
    try solver.unify(a_fn, b_fn);

    const fn_root = program.types.root(a_fn);
    try std.testing.expectEqual(fn_root, program.types.root(b_fn));
    try std.testing.expectEqual(fn_root, program.types.root(x_fn));
    const record_root = program.types.root(a_record);
    try std.testing.expectEqual(record_root, program.types.root(b_record));
    try std.testing.expectEqual(record_root, program.types.root(x_record));
}

test "lambda sets merged in opposite encounter orders publish one member order" {
    const allocator = std.testing.allocator;
    var program = Ast.Program.init(allocator, emptyLiftedProgramForTest(allocator));
    defer program.deinit();

    const first_lambda: Common.Symbol = @fromBackingInt(1);
    const second_lambda: Common.Symbol = @fromBackingInt(2);
    const third_lambda: Common.Symbol = @fromBackingInt(3);
    const captured_ty = try program.types.add(.zst);
    // `functionType` gives each lambda one capture span, which every member
    // naming that lambda carries.
    const first_captures = try program.types.addCaptures(&.{.{ .local = undefined, .symbol = undefined, .binder = .none, .ty = captured_ty }});

    const forward_first = try program.types.add(.{ .lambda_set = try program.types.addMembers(&.{.{ .lambda = first_lambda, .captures = first_captures, .inst = Ast.Polymorphism.identity(0) }}) });
    const forward_rest = try program.types.add(.{ .lambda_set = try program.types.addMembers(&.{
        .{ .lambda = second_lambda, .captures = .empty(), .inst = Ast.Polymorphism.identity(0) },
        .{ .lambda = third_lambda, .captures = .empty(), .inst = Ast.Polymorphism.identity(0) },
    }) });
    const backward_rest = try program.types.add(.{ .lambda_set = try program.types.addMembers(&.{
        .{ .lambda = third_lambda, .captures = .empty(), .inst = Ast.Polymorphism.identity(0) },
        .{ .lambda = second_lambda, .captures = .empty(), .inst = Ast.Polymorphism.identity(0) },
    }) });
    const backward_first = try program.types.add(.{ .lambda_set = try program.types.addMembers(&.{.{ .lambda = first_lambda, .captures = first_captures, .inst = Ast.Polymorphism.identity(0) }}) });

    var solver = try Solver.init(allocator, &program);
    defer solver.deinit();
    try solver.unify(forward_first, forward_rest);
    try solver.unify(backward_rest, backward_first);
    try solver.canonicalizeCallableMemberOrder();

    for ([_]Type.TypeVarId{ forward_first, backward_rest }) |set| {
        const members = program.types.view().memberSpan(program.types.rootContent(set).lambda_set);
        try std.testing.expectEqual(@as(usize, 3), members.len);
        try std.testing.expectEqual(first_lambda, members[0].lambda);
        try std.testing.expectEqual(second_lambda, members[1].lambda);
        try std.testing.expectEqual(third_lambda, members[2].lambda);
        try std.testing.expectEqual(first_captures, members[0].captures);
    }
}

test "a merge of sets sharing a lambda keeps that lambda's one capture span" {
    const allocator = std.testing.allocator;
    var program = Ast.Program.init(allocator, emptyLiftedProgramForTest(allocator));
    defer program.deinit();

    const shared_lambda: Common.Symbol = @fromBackingInt(4);
    const other_lambda: Common.Symbol = @fromBackingInt(2);
    const captured_ty = try program.types.add(.zst);
    const shared_captures = try program.types.addCaptures(&.{.{ .local = undefined, .symbol = undefined, .binder = .none, .ty = captured_ty }});

    const left = try program.types.add(.{ .lambda_set = try program.types.addMembers(&.{.{ .lambda = shared_lambda, .captures = shared_captures, .inst = Ast.Polymorphism.identity(0) }}) });
    const right = try program.types.add(.{ .lambda_set = try program.types.addMembers(&.{
        .{ .lambda = shared_lambda, .captures = shared_captures, .inst = Ast.Polymorphism.identity(0) },
        .{ .lambda = other_lambda, .captures = .empty(), .inst = Ast.Polymorphism.identity(0) },
    }) });

    var solver = try Solver.init(allocator, &program);
    defer solver.deinit();
    try solver.unify(left, right);
    try std.testing.expectEqual(program.types.root(left), program.types.root(right));
    try solver.canonicalizeCallableMemberOrder();

    const members = program.types.view().memberSpan(program.types.rootContent(left).lambda_set);
    try std.testing.expectEqual(@as(usize, 2), members.len);
    try std.testing.expectEqual(other_lambda, members[0].lambda);
    try std.testing.expectEqual(shared_lambda, members[1].lambda);
    try std.testing.expectEqual(shared_captures, members[1].captures);
}

fn unifyOneLambdaWithTwoCaptureSpans() Allocator.Error!void {
    const allocator = std.testing.allocator;
    var program = Ast.Program.init(allocator, emptyLiftedProgramForTest(allocator));
    defer program.deinit();

    const lambda: Common.Symbol = @fromBackingInt(4);
    const captured_ty = try program.types.add(.zst);
    const left_captures = try program.types.addCaptures(&.{.{ .local = undefined, .symbol = undefined, .binder = .none, .ty = captured_ty }});
    const right_captures = try program.types.addCaptures(&.{.{ .local = undefined, .symbol = undefined, .binder = .none, .ty = captured_ty }});
    const left = try program.types.add(.{ .lambda_set = try program.types.addMembers(&.{.{ .lambda = lambda, .captures = left_captures, .inst = Ast.Polymorphism.identity(0) }}) });
    const right = try program.types.add(.{ .lambda_set = try program.types.addMembers(&.{.{ .lambda = lambda, .captures = right_captures, .inst = Ast.Polymorphism.identity(0) }}) });

    var solver = try Solver.init(allocator, &program);
    defer solver.deinit();
    try solver.unify(left, right);
}

test "unifying one lambda carrying two capture spans fails its invariant" {
    try @import("base").death_test.expectPanic("one lambda reached Lambda Solved unification with two capture spans", unifyOneLambdaWithTwoCaptureSpans, .{});
}

fn canonicalizeLambdaSetWithRepeatedMember() Allocator.Error!void {
    const allocator = std.testing.allocator;
    var program = Ast.Program.init(allocator, emptyLiftedProgramForTest(allocator));
    defer program.deinit();

    const repeated: Common.Symbol = @fromBackingInt(4);
    const other: Common.Symbol = @fromBackingInt(2);
    _ = try program.types.add(.{ .lambda_set = try program.types.addMembers(&.{
        .{ .lambda = repeated, .captures = .empty(), .inst = Ast.Polymorphism.identity(0) },
        .{ .lambda = other, .captures = .empty(), .inst = Ast.Polymorphism.identity(0) },
        .{ .lambda = repeated, .captures = .empty(), .inst = Ast.Polymorphism.identity(0) },
    }) });

    var solver = try Solver.init(allocator, &program);
    defer solver.deinit();
    try solver.canonicalizeCallableMemberOrder();
}

test "a lambda set that repeats a member fails canonicalization's invariant" {
    try @import("base").death_test.expectPanic("lambda set repeated a member", canonicalizeLambdaSetWithRepeatedMember, .{});
}

test "uninhabited types unify structurally and join their callable slots" {
    const allocator = std.testing.allocator;
    var program = Ast.Program.init(allocator, emptyLiftedProgramForTest(allocator));
    defer program.deinit();

    const run_field = try program.lifted.names.internRecordFieldLabel("run");
    const never_field = try program.lifted.names.internRecordFieldLabel("never");
    const left_lambda: Common.Symbol = @fromBackingInt(1);
    const right_lambda: Common.Symbol = @fromBackingInt(2);
    const ret_ty = try program.types.add(.zst);

    // `{ never : [], run : () -> {} }` has no values, but its function field
    // still carries callable flow; each side names a different lambda.
    const left_callable = try program.types.add(.{ .lambda_set = try program.types.addMembers(&.{.{
        .lambda = left_lambda,
        .captures = .empty(),
        .inst = Ast.Polymorphism.identity(0),
    }}) });
    const right_callable = try program.types.add(.{ .lambda_set = try program.types.addMembers(&.{.{
        .lambda = right_lambda,
        .captures = .empty(),
        .inst = Ast.Polymorphism.identity(0),
    }}) });
    const left_fn = try program.types.add(.{ .func = .{ .args = .empty(), .callable = left_callable, .ret = ret_ty } });
    const right_fn = try program.types.add(.{ .func = .{ .args = .empty(), .callable = right_callable, .ret = ret_ty } });
    const left_never = try program.types.add(.{ .tag_union = .empty() });
    const right_never = try program.types.add(.{ .tag_union = .empty() });
    const left = try program.types.add(.{ .record = try program.types.addFields(&.{
        .{ .name = never_field, .ty = left_never, .default = .none },
        .{ .name = run_field, .ty = left_fn, .default = .none },
    }) });
    const right = try program.types.add(.{ .record = try program.types.addFields(&.{
        .{ .name = never_field, .ty = right_never, .default = .none },
        .{ .name = run_field, .ty = right_fn, .default = .none },
    }) });

    var solver = try Solver.init(allocator, &program);
    defer solver.deinit();
    try std.testing.expect(try solver.typeIsProvenUninhabited(left));
    try solver.unify(left, right);

    // Being uninhabited never lets one side absorb the other unexamined: the
    // records, their empty rows, and their callable slots all join.
    try std.testing.expectEqual(program.types.root(left), program.types.root(right));
    try std.testing.expectEqual(program.types.root(left_never), program.types.root(right_never));
    try std.testing.expectEqual(program.types.root(left_callable), program.types.root(right_callable));
    const members = program.types.view().memberSpan(program.types.rootContent(left_callable).lambda_set);
    try std.testing.expectEqual(@as(usize, 2), members.len);
}

test "an opaque type relates to a bare record or tag union, the structures checking lifts, and to no other" {
    const allocator = std.testing.allocator;
    var lifted = emptyLiftedProgramForTest(allocator);
    const field_name = try lifted.names.internRecordFieldLabel("run");
    const tag_name = try lifted.names.internTagLabel("Run");
    const module = try lifted.names.internModuleIdentity(&(@as([32]u8, @splat(0x3D))));
    const type_name = try lifted.names.internTypeName("Show");
    var program = Ast.Program.init(allocator, lifted);
    lifted = undefined;
    defer program.deinit();
    var solver = try Solver.init(allocator, &program);
    defer solver.deinit();

    const Shape = enum { record, tag_union };
    const Fixture = struct {
        program: *Ast.Program,
        field: @TypeOf(field_name),
        tag: @TypeOf(tag_name),
        def: MonoType.TypeDef,

        /// `shape` holding a function whose callable slot is `callable`.
        fn structure(self: @This(), shape: Shape, callable: Type.TypeVarId) Allocator.Error!Type.TypeVarId {
            const types = &self.program.types;
            const func = try types.add(.{ .func = .{ .args = .empty(), .callable = callable, .ret = try types.add(.zst) } });
            return switch (shape) {
                .record => try types.add(.{ .record = try types.addFields(&.{.{ .name = self.field, .ty = func, .default = .none }}) }),
                .tag_union => try types.add(.{ .tag_union = try types.addTags(&.{.{ .name = self.tag, .checked_name = self.tag, .payloads = try types.addSpan(&.{func}) }}) }),
            };
        }

        fn opaqueOver(self: @This(), backing: Type.TypeVarId, authority: MonoType.BackingAuthority) Allocator.Error!Type.TypeVarId {
            return try self.program.types.add(.{ .named = .{
                .named_type = .{ .module = .{} },
                .def = self.def,
                .kind = .@"opaque",
                .args = .empty(),
                .backing = .some(.{ .ty = backing, .use = .runtime_layout_only, .authority = authority }),
            } });
        }
    };
    const fixture: Fixture = .{ .program = &program, .field = field_name, .tag = tag_name, .def = .{ .module = module, .type_name = type_name } };

    for ([_]Shape{ .record, .tag_union }, 1..) |shape, lambda| {
        const bare_callable = try program.types.add(.{ .lambda_set = try program.types.addMembers(&.{.{
            .lambda = @fromBackingInt(@intCast(lambda)),
            .captures = .empty(),
            .inst = Ast.Polymorphism.identity(0),
        }}) });
        const opaque_callable = try program.types.add(.unbound);
        const bare = try fixture.structure(shape, bare_callable);
        const opaque_ty = try fixture.opaqueOver(try fixture.structure(shape, opaque_callable), .checked_public);

        try std.testing.expect(try solver.typesCompatible(opaque_ty, bare));
        try std.testing.expect(try solver.typesCompatible(bare, opaque_ty));
        try solver.unify(opaque_ty, bare);
        try std.testing.expectEqual(program.types.rootCompressed(opaque_ty), program.types.rootCompressed(bare));
        try std.testing.expectEqual(program.types.rootCompressed(opaque_callable), program.types.rootCompressed(bare_callable));
        try std.testing.expect(program.types.rootContent(bare) == .named);
    }

    const u64_ty = try program.types.add(.{ .primitive = .u64 });
    const opaque_u64 = try fixture.opaqueOver(try program.types.add(.{ .primitive = .u64 }), .checked_public);
    try std.testing.expect(!try solver.typesCompatible(opaque_u64, u64_ty));
    const record = try fixture.structure(.record, try program.types.add(.unbound));
    const private = try fixture.opaqueOver(try fixture.structure(.record, try program.types.add(.unbound)), .generated_private);
    try std.testing.expect(!try solver.typesCompatible(private, record));
}

test "root-slot read unification shares callables without joining a lifted pair" {
    const allocator = std.testing.allocator;
    var lifted = emptyLiftedProgramForTest(allocator);
    var program = Ast.Program.init(allocator, lifted);
    lifted = undefined;
    defer program.deinit();

    const field_name = try program.lifted.names.internRecordFieldLabel("step");
    const ret_ty = try program.types.add(.zst);
    const read_callable = try program.types.add(.unbound);
    const root_callable = try program.types.add(.{ .lambda_set = try program.types.addMembers(&.{.{
        .lambda = @fromBackingInt(@intCast(1)),
        .captures = .empty(),
        .inst = Ast.Polymorphism.identity(0),
    }}) });
    const read_fn = try program.types.add(.{ .func = .{
        .args = .empty(),
        .callable = read_callable,
        .ret = ret_ty,
    } });
    const root_fn = try program.types.add(.{ .func = .{
        .args = .empty(),
        .callable = root_callable,
        .ret = ret_ty,
    } });
    const read_backing = try program.types.add(.{ .record = try program.types.addFields(&.{.{
        .name = field_name,
        .ty = read_fn,
        .default = .none,
    }}) });
    const root_record = try program.types.add(.{ .record = try program.types.addFields(&.{.{
        .name = field_name,
        .ty = root_fn,
        .default = .none,
    }}) });
    const read_named = try program.types.add(.{ .named = .{
        .named_type = undefined,
        .def = undefined,
        .kind = .nominal,
        .args = .empty(),
        .backing = .some(.{ .ty = read_backing, .use = .inspectable }),
    } });
    const tag_name = try program.lifted.names.internTagLabel("Value");
    const read_tags = try program.types.add(.{ .tag_union = try program.types.addTags(&.{.{ .name = tag_name, .checked_name = tag_name, .payloads = try program.types.addSpan(&.{read_named}) }}) });
    const root_tags = try program.types.add(.{ .tag_union = try program.types.addTags(&.{.{ .name = tag_name, .checked_name = tag_name, .payloads = try program.types.addSpan(&.{root_record}) }}) });
    const read_list = try program.types.add(.{ .list = read_tags });
    const root_list = try program.types.add(.{ .list = root_tags });

    var solver = try Solver.init(allocator, &program);
    defer solver.deinit();
    solver.preserving_lifted_roots = true;
    try solver.unify(read_list, root_list);
    solver.preserving_lifted_roots = false;

    // The function beneath the lift is one type with one callable slot.
    try std.testing.expectEqual(program.types.rootCompressed(read_fn), program.types.rootCompressed(root_fn));
    try std.testing.expectEqual(program.types.rootCompressed(read_callable), program.types.rootCompressed(root_callable));
    // The lifted pair and the list containing it keep their own types.
    try std.testing.expect(program.types.rootCompressed(read_named) != program.types.rootCompressed(root_record));
    try std.testing.expect(program.types.rootCompressed(read_backing) != program.types.rootCompressed(root_record));
    try std.testing.expect(program.types.rootCompressed(read_tags) != program.types.rootCompressed(root_tags));
    try std.testing.expect(program.types.rootCompressed(read_list) != program.types.rootCompressed(root_list));
    try std.testing.expect(program.types.rootContent(root_record) == .record);
    try std.testing.expectEqual(program.types.rootCompressed(root_tags), program.types.rootContent(root_list).list);

    // Ordinary unification of the same pair joins the record into the nominal.
    try solver.unify(read_named, root_record);
    try std.testing.expectEqual(program.types.rootCompressed(read_named), program.types.rootCompressed(root_record));
}

test "lambda solved solve declarations are referenced" {
    std.testing.refAllDecls(@This());
}

test "lambda solved list map primitives preserve callable element flow" {
    const allocator = std.testing.allocator;
    var program = Ast.Program.init(allocator, emptyLiftedProgramForTest(allocator));
    defer program.deinit();
    var solver = try Solver.init(allocator, &program);
    defer solver.deinit();

    const scalar = try program.types.add(.{ .primitive = .u64 });
    var callables: [5]Type.TypeVarId = undefined;
    var elements: [5]Type.TypeVarId = undefined;
    var lists: [5]Type.TypeVarId = undefined;
    for (&callables, &elements, &lists) |*callable, *element, *list| {
        callable.* = try program.types.add(.unbound);
        element.* = try program.types.add(.{ .func = .{
            .args = .empty(),
            .callable = callable.*,
            .ret = scalar,
        } });
        list.* = try program.types.add(.{ .list = element.* });
    }
    // The reuse decision relates neither list to the other.
    const reuse_result = try program.types.add(.{ .primitive = .u8 });
    try solver.bindLowLevelTypes(.list_map_can_reuse, reuse_result, &.{ lists[0], lists[2] });
    try std.testing.expect(program.types.rootCompressed(callables[0]) != program.types.rootCompressed(callables[2]));

    // The retyped buffer has the output list operand's callable set, and not
    // the input's.
    try solver.bindLowLevelTypes(.list_map_cast_unsafe, lists[3], &.{ lists[0], lists[2] });
    try std.testing.expectEqual(program.types.rootCompressed(callables[2]), program.types.rootCompressed(callables[3]));

    // An item extracted from the buffer has the input list's callable set,
    // and not the buffer's.
    try solver.bindLowLevelTypes(.list_map_extract_unsafe, elements[1], &.{ lists[3], scalar, lists[0] });
    try std.testing.expectEqual(program.types.rootCompressed(callables[0]), program.types.rootCompressed(callables[1]));
    try std.testing.expect(program.types.rootCompressed(callables[1]) != program.types.rootCompressed(callables[3]));

    // A write preserves the buffer's element representation, including the
    // lambda set, both in the stored value and in the returned list handle.
    try solver.bindLowLevelTypes(.list_map_write_unsafe, lists[4], &.{ lists[2], scalar, elements[3] });
    try std.testing.expectEqual(program.types.rootCompressed(callables[2]), program.types.rootCompressed(callables[3]));
    try std.testing.expectEqual(program.types.rootCompressed(callables[2]), program.types.rootCompressed(callables[4]));
    // Reuse does not make the input and output callable sets interchangeable.
    try std.testing.expect(program.types.rootCompressed(callables[0]) != program.types.rootCompressed(callables[2]));
}

test "lambda solved reading a retyped list buffer keeps the input callable flow" {
    const allocator = std.testing.allocator;
    var program = Ast.Program.init(allocator, emptyLiftedProgramForTest(allocator));
    defer program.deinit();
    var solver = try Solver.init(allocator, &program);
    defer solver.deinit();

    const scalar = try program.types.add(.{ .primitive = .u64 });
    var callables: [3]Type.TypeVarId = undefined;
    var elements: [3]Type.TypeVarId = undefined;
    for (&callables, &elements) |*callable, *element| {
        callable.* = try program.types.add(.unbound);
        element.* = try program.types.add(.{ .func = .{
            .args = .empty(),
            .callable = callable.*,
            .ret = scalar,
        } });
    }
    const input_list = try program.types.add(.{ .list = elements[0] });
    const buffer = try program.types.add(.{ .list = elements[1] });

    // The item read from the buffer has the input list's callable set, though
    // the buffer's type names only the output item.
    try solver.bindLowLevelTypes(.list_map_extract_unsafe, elements[2], &.{ buffer, scalar, input_list });
    try std.testing.expectEqual(program.types.rootCompressed(callables[0]), program.types.rootCompressed(callables[2]));
    try std.testing.expect(program.types.rootCompressed(callables[2]) != program.types.rootCompressed(callables[1]));
}

test "lambda solved moving an item out of a list keeps its callable set" {
    const allocator = std.testing.allocator;
    var program = Ast.Program.init(allocator, emptyLiftedProgramForTest(allocator));
    defer program.deinit();
    var solver = try Solver.init(allocator, &program);
    defer solver.deinit();

    const scalar = try program.types.add(.{ .primitive = .u64 });
    const list_callable = try program.types.add(.unbound);
    const item_callable = try program.types.add(.unbound);
    const element = try program.types.add(.{ .func = .{ .args = .empty(), .callable = list_callable, .ret = scalar } });
    const item = try program.types.add(.{ .func = .{ .args = .empty(), .callable = item_callable, .ret = scalar } });
    const list = try program.types.add(.{ .list = element });
    try solver.bindLowLevelTypes(.list_move_out_unsafe, item, &.{ list, scalar });
    try std.testing.expectEqual(program.types.rootCompressed(list_callable), program.types.rootCompressed(item_callable));
}

test "lambda solved list range operations keep their operands' callable sets" {
    const allocator = std.testing.allocator;
    var program = Ast.Program.init(allocator, emptyLiftedProgramForTest(allocator));
    defer program.deinit();
    var solver = try Solver.init(allocator, &program);
    defer solver.deinit();

    const scalar = try program.types.add(.{ .primitive = .u64 });
    var callables: [7]Type.TypeVarId = undefined;
    var lists: [7]Type.TypeVarId = undefined;
    for (&callables, &lists) |*callable, *list| {
        callable.* = try program.types.add(.unbound);
        list.* = try program.types.add(.{ .list = try program.types.add(.{ .func = .{ .args = .empty(), .callable = callable.*, .ret = scalar } }) });
    }
    try solver.bindLowLevelTypes(.list_append_range_within, lists[1], &.{ lists[0], scalar, scalar });
    try std.testing.expectEqual(program.types.rootCompressed(callables[0]), program.types.rootCompressed(callables[1]));
    try solver.bindLowLevelTypes(.list_copy_range_within, lists[3], &.{ lists[2], scalar, scalar, scalar });
    try std.testing.expectEqual(program.types.rootCompressed(callables[2]), program.types.rootCompressed(callables[3]));
    // Both the list and the source of its appended items flow into the result.
    try solver.bindLowLevelTypes(.list_append_sublist, lists[6], &.{ lists[4], lists[5], scalar, scalar });
    try std.testing.expectEqual(program.types.rootCompressed(callables[4]), program.types.rootCompressed(callables[6]));
    try std.testing.expectEqual(program.types.rootCompressed(callables[5]), program.types.rootCompressed(callables[6]));
}

/// A lifted program with nothing in it, for tests that build a solved
/// program by hand.
pub fn emptyLiftedProgramForTest(allocator: Allocator) Lifted.Program {
    return Lifted.Program.init(
        allocator,
        names.NameStore.init(allocator),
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
        Lifted.ProcDebugNameMap.init(allocator),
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

test "issue 12595 shared recursive row payload compatibility work" {
    // Vary row width independently from the depth of its shared payload.
    // Each graph has `depth` tuples ending in a recursive callable. Every
    // tag relates those same two graphs before mergeTags schedules unification.
    for ([_]usize{ 1, 16, 64 }) |width| {
        for ([_]usize{ 1, 16, 64 }) |depth| {
            var allocations = std.testing.FailingAllocator.init(std.testing.allocator, .{});
            const allocator = allocations.allocator();
            var lifted = emptyLiftedProgramForTest(allocator);
            var left_tags: std.ArrayList(Type.Tag) = .empty;
            defer left_tags.deinit(allocator);
            var right_tags: std.ArrayList(Type.Tag) = .empty;
            defer right_tags.deinit(allocator);
            for (0..width) |index| {
                var buf: [32]u8 = undefined;
                const name = try lifted.names.internTagLabel(try std.fmt.bufPrint(&buf, "Tag{d:0>4}", .{index}));
                try left_tags.append(allocator, .{ .name = name, .checked_name = name, .payloads = .empty() });
            }
            var program = Ast.Program.init(allocator, lifted);
            defer program.deinit();
            var solver = try Solver.init(allocator, &program);
            defer solver.deinit();
            var counts: WorkCounters = .{};
            solver.counters = &counts;
            const types = &program.types;
            const value = try types.add(.{ .primitive = .u64 });
            // The captured symbol is distinct from every lambda symbol here.
            const captured_local: Lifted.LocalId = @fromBackingInt(1);
            const captured_symbol: Common.Symbol = @fromBackingInt(4);
            const captures = try types.addCaptures(&.{.{ .local = captured_local, .symbol = captured_symbol, .binder = .none, .ty = value }});
            const common: Type.FnMember = .{ .lambda = @fromBackingInt(3), .captures = captures, .inst = Ast.Polymorphism.identity(0) };
            const left_callable = try types.add(.{ .lambda_set = try types.addMembers(&.{ common, .{ .lambda = @fromBackingInt(2), .captures = .empty(), .inst = Ast.Polymorphism.identity(0) } }) });
            const right_callable = try types.add(.{ .lambda_set = try types.addMembers(&.{ .{ .lambda = @fromBackingInt(1), .captures = .empty(), .inst = Ast.Polymorphism.identity(0) }, common }) });
            const left_fn = try types.add(.unbound);
            const right_fn = try types.add(.unbound);
            var left = left_fn;
            var right = right_fn;
            for (0..depth) |_| {
                left = try types.add(.{ .tuple = try types.addSpan(&.{left}) });
                right = try types.add(.{ .tuple = try types.addSpan(&.{right}) });
            }
            try types.set(left_fn, .{ .func = .{ .args = .empty(), .callable = left_callable, .ret = left } });
            try types.set(right_fn, .{ .func = .{ .args = .empty(), .callable = right_callable, .ret = right } });
            const left_payload = try types.addSpan(&.{left});
            const right_payload = try types.addSpan(&.{right});
            for (left_tags.items) |*tag| {
                tag.payloads = left_payload;
                var right_tag = tag.*;
                right_tag.payloads = right_payload;
                try right_tags.append(allocator, right_tag);
            }
            const left_row = try types.add(.{ .tag_union = try types.addTags(left_tags.items) });
            const right_row = try types.add(.{ .tag_union = try types.addTags(right_tags.items) });
            const before = allocations.alloc_index;
            try solver.unify(left_row, right_row);
            const used = allocations.alloc_index - before;
            try solver.canonicalizeCallableMemberOrder();
            try std.testing.expectEqual(types.root(left_row), types.root(right_row));
            try std.testing.expectEqual(width, types.rootContent(left_row).tag_union.count());
            try std.testing.expectEqual(types.root(left_fn), types.root(right_fn));
            const members = types.view().memberSpan(types.rootContent(left_callable).lambda_set);
            try std.testing.expectEqual(@as(usize, 3), members.len);
            for (members, 1..) |member, symbol| try std.testing.expectEqual(symbol, @backingInt(member.lambda));
            try std.testing.expectEqual(captures, members[2].captures);
            if (diagnostics.isSet(.lambda_solve_stats)) std.debug.print("12595 width={d} depth={d} queries={d} pairs={d} cycles={d} unify={d} allocations={d}\n", .{
                width, depth, counts.compatibility_queries, counts.compatibility_pairs, counts.compatibility_cycles, counts.unify_pairs, used,
            });
            try std.testing.expectEqual(width, counts.compatibility_queries);
            try std.testing.expectEqual(depth + 1, counts.compatibility_pairs);
            try std.testing.expectEqual(width - 1, counts.compatibility_hits);
            try std.testing.expectEqual(@as(u64, 1), counts.compatibility_cycles);
            try std.testing.expectEqual(depth + 1, counts.compatibility_peak_entries);
        }
    }
}

test "issue 12595 compatibility proofs invalidate on mutation but not compression" {
    var allocations = std.testing.FailingAllocator.init(std.testing.allocator, .{});
    const allocator = allocations.allocator();
    var program = Ast.Program.init(allocator, emptyLiftedProgramForTest(allocator));
    defer program.deinit();
    var solver = try Solver.init(allocator, &program);
    defer solver.deinit();
    var counts: WorkCounters = .{};
    solver.counters = &counts;
    const types = &program.types;
    const left = try types.add(.{ .primitive = .u64 });
    const right = try types.add(.unbound);
    const a = try types.add(.{ .list = left });
    const b = try types.add(.{ .list = right });
    try std.testing.expect(try solver.typesCompatible(a, b));
    const pairs = counts.compatibility_pairs;
    const before = allocations.alloc_index;
    for (0..100) |_| try std.testing.expect(try solver.typesCompatible(b, a));
    try std.testing.expectEqual(before, allocations.alloc_index);
    try std.testing.expectEqual(pairs, counts.compatibility_pairs);

    // Allocating fresh nodes and compressing links preserve old meanings.
    const alias = try types.add(.{ .link = a });
    const alias2 = try types.add(.{ .link = alias });
    _ = types.rootCompressed(alias2);
    try std.testing.expect(try solver.typesCompatible(alias2, b));
    try std.testing.expectEqual(@as(u64, 0), counts.compatibility_invalidations);

    // A previously unconstrained payload can become incompatible.
    try types.set(right, .{ .primitive = .str });
    try std.testing.expect(!try solver.typesCompatible(a, b));
    try std.testing.expectEqual(@as(u64, 1), counts.compatibility_invalidations);
    try std.testing.expectEqual(@as(u2, 0), solver.compatibility_proofs.get(UnifyPair.init(a, b)).?.value);
    try types.set(right, .{ .primitive = .u64 });
    try std.testing.expect(try solver.typesCompatible(a, b));
    const string = try types.add(.{ .primitive = .str });
    try types.setLink(right, string);
    try std.testing.expect(!try solver.typesCompatible(a, b));
    try std.testing.expectEqual(@as(u64, 3), counts.compatibility_invalidations);
}

test "issue 12595 failed cyclic compatibility retains no assumptions" {
    const allocator = std.testing.allocator;
    var program = Ast.Program.init(allocator, emptyLiftedProgramForTest(allocator));
    defer program.deinit();
    var solver = try Solver.init(allocator, &program);
    defer solver.deinit();
    var counts: WorkCounters = .{};
    solver.counters = &counts;
    const types = &program.types;
    const number = try types.add(.{ .primitive = .u64 });
    const string = try types.add(.{ .primitive = .str });
    const a = try types.add(.unbound);
    const b = try types.add(.unbound);
    const a_list = try types.add(.{ .list = a });
    const b_list = try types.add(.{ .list = b });
    try types.set(a, .{ .tuple = try types.addSpan(&.{ number, a_list }) });
    try types.set(b, .{ .tuple = try types.addSpan(&.{ string, b_list }) });
    // The LIFO walk cuts the cycle before finding the conflicting sibling.
    try std.testing.expect(!try solver.typesCompatible(a, b));
    try std.testing.expectEqual(@as(u64, 1), counts.compatibility_cycles);
    try std.testing.expectEqual(@as(usize, 1), solver.compatibility_proofs.proven.count());
    try std.testing.expectEqual(@as(u2, 0), solver.compatibility_proofs.get(UnifyPair.init(a, b)).?.value);
    try std.testing.expect(!solver.compatibility_proofs.proven.contains(UnifyPair.init(a_list, b_list)));
    try std.testing.expect(!try solver.typesCompatible(a_list, b_list));
    try std.testing.expectEqual(@as(u64, 1), counts.compatibility_hits);
}

test "issue 12595 compatibility that expands lazy types retains no proofs" {
    const allocator = std.testing.allocator;
    var lifted = emptyLiftedProgramForTest(allocator);
    const mono_number = try lifted.types.add(.{ .primitive = .u64 });
    const mono_list = try lifted.types.add(.{ .list = mono_number });
    var program = Ast.Program.init(allocator, lifted);
    defer program.deinit();
    var solver = try Solver.init(allocator, &program);
    defer solver.deinit();
    var counts: WorkCounters = .{};
    solver.counters = &counts;
    const number = try program.types.add(.{ .primitive = .u64 });
    const materialized = try program.types.add(.{ .list = number });
    const lazy = try solver.lowerTypeFresh(mono_list);
    try std.testing.expect(try solver.typesCompatible(lazy, materialized));
    try std.testing.expect(counts.expansions > 0);
    try std.testing.expectEqual(@as(usize, 0), solver.compatibility_proofs.proven.count());
    try std.testing.expect(try solver.typesCompatible(lazy, materialized));
    try std.testing.expect(solver.compatibility_proofs.proven.count() > 0);
}

test "issue 12616 completed compatibility retains disjoint proofs and still propagates erasure" {
    const allocator = std.testing.allocator;
    var program = Ast.Program.init(allocator, emptyLiftedProgramForTest(allocator));
    defer program.deinit();
    var solver = try Solver.init(allocator, &program);
    defer solver.deinit();
    const types = &program.types;
    const number = try types.add(.{ .primitive = .u64 });
    // Independent live queries retain their own proofs within the function scope.
    for (0..100) |index| {
        const a = try types.add(.{ .list = number });
        const b = try types.add(.{ .list = number });
        try std.testing.expect(try solver.typesCompatible(a, b));
        try std.testing.expectEqual(index + 1, solver.compatibility_proofs.proven.count());
    }
    // Erasure digests the capture symbol, so it is distinct from the lambda symbol.
    const captured_local: Lifted.LocalId = @fromBackingInt(1);
    const captured_symbol: Common.Symbol = @fromBackingInt(2);
    const captures = try types.addCaptures(&.{.{ .local = captured_local, .symbol = captured_symbol, .binder = .none, .ty = number }});
    const callable = try types.add(.{ .lambda_set = try types.addMembers(&.{.{ .lambda = @fromBackingInt(1), .captures = captures, .inst = Ast.Polymorphism.identity(0) }}) });
    const empty = try types.add(.{ .lambda_set = .empty() });
    const a = try types.add(.{ .func = .{ .args = .empty(), .callable = callable, .ret = number } });
    const b = try types.add(.{ .func = .{ .args = .empty(), .callable = empty, .ret = number } });
    try std.testing.expect(try solver.typesCompatible(a, b));
    try std.testing.expect(try solver.typesCompatible(a, b));
    try solver.markErasedCallablesReachedByType(b);
    try std.testing.expect(try solver.typesCompatible(a, b));
    try solver.unify(a, b);
    const erased = types.rootContent(callable).erased;
    try std.testing.expectEqual(@as(usize, 1), erased.members.count());
    try std.testing.expectEqual(captures, types.memberItem(erased.members, 0).captures);
    try std.testing.expectEqual(types.root(callable), types.root(empty));
}

test "lambda solved traverses deep sequential and nested expressions without native recursion" {
    const allocator = std.testing.allocator;
    var lifted = emptyLiftedProgramForTest(allocator);
    var lifted_owned = true;
    errdefer if (lifted_owned) lifted.deinit();
    const unit_ty = try lifted.types.add(.zst);
    const unit = try lifted.addExpr(.{ .ty = unit_ty, .data = .unit });
    var body = unit;
    for (0..50_000) |_| {
        const local = try lifted.addLocal(@fromBackingInt(@intCast(@as(u32, @intCast(lifted.localsView().len)))), unit_ty);
        const bind = try lifted.addPat(.{ .ty = unit_ty, .data = .{ .bind = local } });
        body = try lifted.addExpr(.{ .ty = unit_ty, .data = .{ .typed_boundary = .{ .value = body } } });
        body = try lifted.addExpr(.{ .ty = unit_ty, .data = .{ .let_ = .{ .bind = bind, .value = unit, .rest = body } } });
    }
    _ = try lifted.addFn(.{ .symbol = @fromBackingInt(@intCast(50_001)), .args = .empty(), .captures = .empty(), .body = .{ .roc = body }, .ret = unit_ty });
    var program = Ast.Program.init(allocator, lifted);
    lifted_owned = false;
    lifted = undefined;
    defer program.deinit();
    program.binding_groups = try program.lifted.bindingGroups(allocator);
    var solver = try Solver.init(allocator, &program);
    defer solver.deinit();
    try solver.solve();
    try std.testing.expectEqual(solver.expr_done.bit_length, solver.expr_done.count());
    try std.testing.expectEqual(solver.inferredExpr(unit), solver.inferredExpr(body));
}

test "issue 13197: a monomorphic group's function type stays its group's when a later group relates it" {
    // design.md "Lambda Set Generalization": `shared_a` shares its body
    // expression with another function, so its group is monomorphic, and
    // nothing in that group relates its argument's callable slot.
    // `pass` relates it to its own argument; `use` then calls `shared_a`
    // directly before instantiating `pass`. That argument type is
    // `shared_a`'s, an older class to `pass`, never a node of its scheme.
    const allocator = std.testing.allocator;
    var lifted = emptyLiftedProgramForTest(allocator);
    var lifted_owned = true;
    errdefer if (lifted_owned) lifted.deinit();
    var symbols: Common.SymbolGen = .{};
    const int = try lifted.types.add(.{ .primitive = .i64 });
    const callback = try lifted.types.add(.{ .func = .{ .args = try lifted.types.addSpan(&.{int}), .ret = int } });
    const pair = try lifted.types.add(.{ .tuple = try lifted.types.addSpan(&.{ int, int }) });
    // Only type flow is under test; no execution reads this value.
    const shared = try lifted.addExpr(.{ .ty = int, .data = .uninitialized });

    const ignored = try lifted.addLocal(symbols.fresh(), callback);
    const shared_a = try lifted.addFn(.{ .symbol = symbols.fresh(), .args = try lifted.addTypedLocalSpan(&.{.{ .local = ignored, .ty = callback }}), .captures = .empty(), .body = .{ .roc = shared }, .ret = int });
    _ = try lifted.addFn(.{ .symbol = symbols.fresh(), .args = .empty(), .captures = .empty(), .body = .{ .roc = shared }, .ret = int });

    const passed = try lifted.addLocal(symbols.fresh(), callback);
    const pass_arg = try lifted.addExpr(.{ .ty = callback, .data = .{ .local = passed } });
    const pass_body = try lifted.addExpr(.{ .ty = int, .data = .{ .call_proc = .{ .callee = .{ .lifted = shared_a }, .args = try lifted.addExprSpan(&.{pass_arg}) } } });
    const pass = try lifted.addFn(.{ .symbol = symbols.fresh(), .args = try lifted.addTypedLocalSpan(&.{.{ .local = passed, .ty = callback }}), .captures = .empty(), .body = .{ .roc = pass_body }, .ret = int });

    const used = try lifted.addLocal(symbols.fresh(), callback);
    const direct_arg = try lifted.addExpr(.{ .ty = callback, .data = .{ .local = used } });
    const direct = try lifted.addExpr(.{ .ty = int, .data = .{ .call_proc = .{ .callee = .{ .lifted = shared_a }, .args = try lifted.addExprSpan(&.{direct_arg}) } } });
    const through_arg = try lifted.addExpr(.{ .ty = callback, .data = .{ .local = used } });
    const through = try lifted.addExpr(.{ .ty = int, .data = .{ .call_proc = .{ .callee = .{ .lifted = pass }, .args = try lifted.addExprSpan(&.{through_arg}) } } });
    const use_body = try lifted.addExpr(.{ .ty = pair, .data = .{ .tuple = try lifted.addExprSpan(&.{ direct, through }) } });
    _ = try lifted.addFn(.{ .symbol = symbols.fresh(), .args = try lifted.addTypedLocalSpan(&.{.{ .local = used, .ty = callback }}), .captures = .empty(), .body = .{ .roc = use_body }, .ret = pair });

    var program = Ast.Program.init(allocator, lifted);
    lifted_owned = false;
    lifted = undefined;
    defer program.deinit();
    program.binding_groups = try program.lifted.bindingGroups(allocator);
    var solver = try solveProgram(allocator, &program, .binding_groups, null, null);
    defer solver.deinit();

    const shared_group = program.poly.fn_groups.items[@backingInt(shared_a)];
    const pass_group = program.poly.fn_groups.items[@backingInt(pass)];
    try std.testing.expect(program.binding_groups.shares_exprs[shared_group]);
    try std.testing.expect(program.poly.schemes.items[pass_group].isGeneric());
    const shared_fn = program.types.rootContentCompressed(program.fn_tys.items[@backingInt(shared_a)]).func;
    const argument = program.types.rootCompressed(program.types.spanItem(shared_fn.args, 0));
    try std.testing.expect(Type.ownerOlder(program.types.ownerOf(argument), Solver.groupOwner(pass_group)));
    try std.testing.expect(!program.poly.scheme_positions.items[pass_group].contains(argument));
}

test "lambda solved compact record updates relate only unchanged field representations" {
    const allocator = std.testing.allocator;
    var lifted = emptyLiftedProgramForTest(allocator);
    var lifted_owned = true;
    errdefer if (lifted_owned) lifted.deinit();
    const u8_ty = try lifted.types.add(.{ .primitive = .u8 });
    const u16_ty = try lifted.types.add(.{ .primitive = .u16 });
    const a = try lifted.names.internRecordFieldLabel("a");
    const b = try lifted.names.internRecordFieldLabel("b");
    const base_ty = try lifted.types.add(.{ .record = try lifted.types.addRecordFields(&lifted.names, &.{
        .{ .name = a, .ty = u8_ty, .default = .none },
        .{ .name = b, .ty = u8_ty, .default = .none },
    }) });
    const result_ty = try lifted.types.add(.{ .record = try lifted.types.addRecordFields(&lifted.names, &.{
        .{ .name = a, .ty = u8_ty, .default = .none },
        .{ .name = b, .ty = u16_ty, .default = .none },
    }) });
    const local = try lifted.addLocal(@fromBackingInt(@intCast(@as(u32, @intCast(lifted.localsView().len)))), base_ty);
    const base = try lifted.addExpr(.{ .ty = base_ty, .data = .{ .local = local } });
    const value = try lifted.addExpr(.{ .ty = u16_ty, .data = .{ .int_lit = .{ .bytes = @bitCast(@as(i128, 256)), .kind = .i128 } } });
    const update = try lifted.addExpr(.{ .ty = result_ty, .data = .{ .record_update = .{
        .base = base,
        .fields = try lifted.addFieldExprSpan(&.{.{ .name = b, .value = value }}),
    } } });
    _ = try lifted.addFn(.{ .symbol = @fromBackingInt(@intCast(1)), .args = try lifted.addTypedLocalSpan(&.{.{ .local = local, .ty = base_ty }}), .captures = .empty(), .body = .{ .roc = update }, .ret = result_ty });
    var program = Ast.Program.init(allocator, lifted);
    lifted_owned = false;
    lifted = undefined;
    defer program.deinit();
    program.binding_groups = try program.lifted.bindingGroups(allocator);
    var solver = try Solver.init(allocator, &program);
    defer solver.deinit();
    try solver.solve();
    const solved_base = solver.inferredExpr(base);
    const solved_update = solver.inferredExpr(update);
    try std.testing.expectEqual(try solver.recordField(solved_base, a), try solver.recordField(solved_update, a));
    try std.testing.expect((try solver.recordField(solved_base, b)) != (try solver.recordField(solved_update, b)));
}

test "lambda solved Try sequences join forwarded error payloads with their result" {
    const allocator = std.testing.allocator;
    for ([_]bool{ false, true }) |record_sequence| {
        for ([_]bool{ false, true }) |empty_error| {
            var lifted = emptyLiftedProgramForTest(allocator);
            var lifted_owned = true;
            errdefer if (lifted_owned) lifted.deinit();
            const ok = try lifted.names.internTagLabel("Ok");
            const err = try lifted.names.internTagLabel("Err");
            const format_error = try lifted.names.internTagLabel("FormatError");
            const trailing_input = try lifted.names.internTagLabel("TrailingInput");
            const value_field = try lifted.names.internRecordFieldLabel("value");
            const rest_field = try lifted.names.internRecordFieldLabel("rest");
            const number = try lifted.types.add(.{ .primitive = .u64 });
            const success = if (record_sequence)
                try lifted.types.add(.{ .record = try lifted.types.addRecordFields(&lifted.names, &.{
                    .{ .name = value_field, .ty = number, .default = .none },
                    .{ .name = rest_field, .ty = number, .default = .none },
                }) })
            else
                number;
            const errors = try lifted.types.add(.{ .tag_union = if (empty_error) .empty() else try lifted.types.addTags(&.{
                .{ .name = format_error, .checked_name = format_error, .payloads = .empty() },
            }) });
            const wider_errors = try lifted.types.add(.{ .tag_union = try lifted.types.addTags(&.{
                .{ .name = format_error, .checked_name = format_error, .payloads = .empty() },
                .{ .name = trailing_input, .checked_name = trailing_input, .payloads = .empty() },
            }) });
            const narrow_try = try lifted.types.add(.{ .tag_union = try lifted.types.addTags(&.{
                .{ .name = err, .checked_name = err, .payloads = try lifted.types.addSpan(&.{errors}) },
                .{ .name = ok, .checked_name = ok, .payloads = try lifted.types.addSpan(&.{success}) },
            }) });
            const wide_try = try lifted.types.add(.{ .tag_union = try lifted.types.addTags(&.{
                .{ .name = err, .checked_name = err, .payloads = try lifted.types.addSpan(&.{wider_errors}) },
                .{ .name = ok, .checked_name = ok, .payloads = try lifted.types.addSpan(&.{success}) },
            }) });
            var symbols: Common.SymbolGen = .{};
            const value_local = try lifted.addLocal(symbols.fresh(), if (record_sequence) number else success);
            const rest_local = try lifted.addLocal(symbols.fresh(), number);
            // Only type flow is under test; no execution reads these values.
            const input = try lifted.addExpr(.{ .ty = narrow_try, .data = .uninitialized });
            const ok_body = try lifted.addExpr(.{ .ty = narrow_try, .data = .uninitialized });
            const sequence = try lifted.addExpr(.{ .ty = narrow_try, .data = if (record_sequence)
                .{ .try_record_sequence = .{
                    .try_expr = input,
                    .value_local = value_local,
                    .rest_local = rest_local,
                    .value_field = value_field,
                    .rest_field = rest_field,
                    .ok_body = ok_body,
                } }
            else
                .{ .try_sequence = .{ .try_expr = input, .ok_local = value_local, .ok_body = ok_body } } });
            const widened = try lifted.addExpr(.{ .ty = wide_try, .data = .{ .row_widen = .{ .value = sequence } } });
            _ = try lifted.addFn(.{ .symbol = symbols.fresh(), .args = .empty(), .captures = .empty(), .body = .{ .roc = widened }, .ret = wide_try });
            var program = Ast.Program.init(allocator, lifted);
            lifted_owned = false;
            lifted = undefined;
            defer program.deinit();
            program.binding_groups = try program.lifted.bindingGroups(allocator);
            var solver = try solveProgram(allocator, &program, .binding_groups, null, null);
            defer solver.deinit();
            const input_payloads = try solver.tagPayloadsSpanFor(solver.inferredExpr(input), err, narrow_try);
            const output_payloads = try solver.tagPayloadsSpanFor(solver.inferredExpr(sequence), err, narrow_try);
            const input_error = program.types.spanItem(input_payloads, 0);
            const output_error = program.types.spanItem(output_payloads, 0);
            try std.testing.expectEqual(program.types.root(output_error), program.types.root(input_error));
            try std.testing.expectEqual(@as(usize, 2), (try solver.shapeContent(input_error)).tag_union.count());
        }
    }
}

test "issue 13498: a solve leaves unsolved only first-order functions with no row-joined type" {
    // design.md "First-Order Functions": `join` widens `[First]` into
    // `[First, Second]`. The solve leaves `other` unsolved, since its only
    // row is one no join changes, and solves `narrow`, whose row is joined.
    const allocator = std.testing.allocator;
    var lifted = emptyLiftedProgramForTest(allocator);
    var lifted_owned = true;
    errdefer if (lifted_owned) lifted.deinit();
    const first = try lifted.names.internTagLabel("First");
    const second = try lifted.names.internTagLabel("Second");
    const third = try lifted.names.internTagLabel("Third");
    const narrow = try lifted.types.add(.{ .tag_union = try lifted.types.addTags(&.{
        .{ .name = first, .checked_name = first, .payloads = .empty() },
    }) });
    const wide = try lifted.types.add(.{ .tag_union = try lifted.types.addTags(&.{
        .{ .name = first, .checked_name = first, .payloads = .empty() },
        .{ .name = second, .checked_name = second, .payloads = .empty() },
    }) });
    const other = try lifted.types.add(.{ .tag_union = try lifted.types.addTags(&.{
        .{ .name = third, .checked_name = third, .payloads = .empty() },
    }) });
    var symbols: Common.SymbolGen = .{};
    // Only type flow is under test; no execution reads these values.
    const joined_value = try lifted.addExpr(.{ .ty = narrow, .data = .uninitialized });
    const widened = try lifted.addExpr(.{ .ty = wide, .data = .{ .row_widen = .{ .value = joined_value } } });
    _ = try lifted.addFn(.{ .symbol = symbols.fresh(), .args = .empty(), .captures = .empty(), .body = .{ .roc = widened }, .ret = wide });
    const other_value = try lifted.addExpr(.{ .ty = other, .data = .uninitialized });
    _ = try lifted.addFn(.{ .symbol = symbols.fresh(), .args = .empty(), .captures = .empty(), .body = .{ .roc = other_value }, .ret = other });
    const narrow_value = try lifted.addExpr(.{ .ty = narrow, .data = .uninitialized });
    _ = try lifted.addFn(.{ .symbol = symbols.fresh(), .args = .empty(), .captures = .empty(), .body = .{ .roc = narrow_value }, .ret = narrow });
    var program = Ast.Program.init(allocator, lifted);
    lifted_owned = false;
    lifted = undefined;
    defer program.deinit();
    var masks = try computeReachabilityMasks(allocator, program.lifted.view().types);
    program.binding_groups = program.lifted.bindingGroupsClassified(allocator, .{
        .contains_callable = &masks.contains_callable,
        .contains_tag_row = &masks.contains_tag_row,
    }) catch |err| {
        masks.deinit(allocator);
        return err;
    };
    var counters: WorkCounters = .{};
    var solver = try solveProgramWithMasks(allocator, &program, masks, .binding_groups, &counters, null);
    defer solver.deinit();
    try std.testing.expectEqual(@as(u64, 1), counters.body_solves);
    try std.testing.expectEqual(@as(u64, 1), counters.bypassed_groups);
    try std.testing.expect(solver.row_joined.isSet(@backingInt(narrow)));
    try std.testing.expect(!solver.row_joined.isSet(@backingInt(other)));
    // The unsolved body's expression has its Monotype's own row.
    const other_ty = program.expr_tys.items[@backingInt(other_value)];
    try std.testing.expectEqual(@as(usize, 1), (try solver.shapeContent(other_ty)).tag_union.count());
    try std.testing.expectEqual(@as(usize, 2), (try solver.shapeContent(solver.inferredExpr(joined_value))).tag_union.count());
}

test "a program solves its bodies once whether or not a row join can change a row" {
    // design.md "Row Joins": the row-joined types are found from the
    // program's join edges, so no body is solved to find them.
    const allocator = std.testing.allocator;
    for ([_]bool{ false, true }) |joins| {
        var lifted = emptyLiftedProgramForTest(allocator);
        var lifted_owned = true;
        errdefer if (lifted_owned) lifted.deinit();
        const first = try lifted.names.internTagLabel("First");
        const second = try lifted.names.internTagLabel("Second");
        const narrow = try lifted.types.add(.{ .tag_union = try lifted.types.addTags(&.{
            .{ .name = first, .checked_name = first, .payloads = .empty() },
        }) });
        const wide = try lifted.types.add(.{ .tag_union = try lifted.types.addTags(&.{
            .{ .name = first, .checked_name = first, .payloads = .empty() },
            .{ .name = second, .checked_name = second, .payloads = .empty() },
        }) });
        var symbols: Common.SymbolGen = .{};
        // Only type flow is under test; no execution reads this value.
        const value = try lifted.addExpr(.{ .ty = narrow, .data = .uninitialized });
        const body = if (joins) try lifted.addExpr(.{ .ty = wide, .data = .{ .row_widen = .{ .value = value } } }) else value;
        _ = try lifted.addFn(.{ .symbol = symbols.fresh(), .args = .empty(), .captures = .empty(), .body = .{ .roc = body }, .ret = if (joins) wide else narrow });
        var program = Ast.Program.init(allocator, lifted);
        lifted_owned = false;
        lifted = undefined;
        defer program.deinit();
        var counters: WorkCounters = .{};
        program.binding_groups = try program.lifted.bindingGroups(allocator);
        var solver = try solveProgram(allocator, &program, .binding_groups, &counters, null);
        defer solver.deinit();
        try std.testing.expectEqual(@as(u64, 1), counters.body_solves);
        try std.testing.expectEqual(@as(u64, 1), counters.functions);
        try std.testing.expectEqual(joins, solver.row_joined.isSet(@backingInt(narrow)));
        try std.testing.expectEqual(@as(usize, if (joins) 2 else 1), (try solver.shapeContent(solver.inferredExpr(value))).tag_union.count());
    }
}

test "a rejected value returned into a row joins nothing to it" {
    // design.md "Row Joins": a value that never arrives makes no edge, so its
    // type does not stand for its destination's, and an edge into that same
    // destination still joins the rows inside its payloads.
    const allocator = std.testing.allocator;
    var lifted = emptyLiftedProgramForTest(allocator);
    var lifted_owned = true;
    errdefer if (lifted_owned) lifted.deinit();
    const first = try lifted.names.internTagLabel("First");
    const second = try lifted.names.internTagLabel("Second");
    const outer = try lifted.names.internTagLabel("Outer");
    const narrow = try lifted.types.add(.{ .tag_union = try lifted.types.addTags(&.{
        .{ .name = first, .checked_name = first, .payloads = .empty() },
    }) });
    const wide = try lifted.types.add(.{ .tag_union = try lifted.types.addTags(&.{
        .{ .name = first, .checked_name = first, .payloads = .empty() },
        .{ .name = second, .checked_name = second, .payloads = .empty() },
    }) });
    const narrow_outer = try lifted.types.add(.{ .tag_union = try lifted.types.addTags(&.{
        .{ .name = outer, .checked_name = outer, .payloads = try lifted.types.addSpan(&.{narrow}) },
    }) });
    const wide_outer = try lifted.types.add(.{ .tag_union = try lifted.types.addTags(&.{
        .{ .name = outer, .checked_name = outer, .payloads = try lifted.types.addSpan(&.{wide}) },
    }) });
    const unit = try lifted.types.add(.zst);
    var symbols: Common.SymbolGen = .{};
    const rejected = try lifted.addExpr(.{ .ty = unit, .data = .{ .checked_error = try lifted.addStringLiteral("rejected") } });
    const rejected_return = try lifted.addExpr(.{ .ty = wide_outer, .data = .{ .return_ = .{ .value = rejected, .target = wide_outer } } });
    _ = try lifted.addFn(.{ .symbol = symbols.fresh(), .args = .empty(), .captures = .empty(), .body = .{ .roc = rejected_return }, .ret = wide_outer });
    // Only type flow is under test; no execution reads this value.
    const value = try lifted.addExpr(.{ .ty = narrow_outer, .data = .uninitialized });
    const widened = try lifted.addExpr(.{ .ty = wide_outer, .data = .{ .row_widen = .{ .value = value } } });
    _ = try lifted.addFn(.{ .symbol = symbols.fresh(), .args = .empty(), .captures = .empty(), .body = .{ .roc = widened }, .ret = wide_outer });
    var program = Ast.Program.init(allocator, lifted);
    lifted_owned = false;
    lifted = undefined;
    defer program.deinit();
    program.binding_groups = try program.lifted.bindingGroups(allocator);
    var solver = try solveProgram(allocator, &program, .binding_groups, null, null);
    defer solver.deinit();
    for ([_]MonoType.TypeId{ narrow, wide, narrow_outer, wide_outer }) |ty| {
        try std.testing.expect(solver.row_joined.isSet(@backingInt(ty)));
    }
    try std.testing.expect(!solver.row_joined.isSet(@backingInt(unit)));
}

test "expressions and patterns no function body reaches share one type per Monotype" {
    const allocator = std.testing.allocator;
    var var_counts: [2]usize = undefined;
    for ([_]usize{ 1, 64 }, &var_counts) |unreached, *var_count| {
        var lifted = emptyLiftedProgramForTest(allocator);
        var lifted_owned = true;
        errdefer if (lifted_owned) lifted.deinit();
        const number = try lifted.types.add(.{ .primitive = .u64 });
        const items = try lifted.types.add(.{ .list = number });
        var symbols: Common.SymbolGen = .{};
        // Only type flow is under test; no execution reads these values.
        const body = try lifted.addExpr(.{ .ty = number, .data = .uninitialized });
        _ = try lifted.addFn(.{ .symbol = symbols.fresh(), .args = .empty(), .captures = .empty(), .body = .{ .roc = body }, .ret = number });
        var first_expr: ?Lifted.ExprId = null;
        var last_expr: Lifted.ExprId = undefined;
        var first_pat: ?Lifted.PatId = null;
        var last_pat: Lifted.PatId = undefined;
        for (0..unreached) |_| {
            last_expr = try lifted.addExpr(.{ .ty = items, .data = .uninitialized });
            if (first_expr == null) first_expr = last_expr;
            last_pat = try lifted.addPat(.{ .ty = items, .data = .wildcard });
            if (first_pat == null) first_pat = last_pat;
        }
        var program = Ast.Program.init(allocator, lifted);
        lifted_owned = false;
        lifted = undefined;
        defer program.deinit();
        program.binding_groups = try program.lifted.bindingGroups(allocator);
        var solver = try solveProgram(allocator, &program, .binding_groups, null, null);
        defer solver.deinit();
        const unreached_ty = program.types.root(program.expr_tys.items[@backingInt(first_expr.?)]);
        try std.testing.expectEqual(unreached_ty, program.types.root(program.expr_tys.items[@backingInt(last_expr)]));
        try std.testing.expectEqual(unreached_ty, program.types.root(program.pat_tys.items[@backingInt(first_pat.?)]));
        try std.testing.expectEqual(unreached_ty, program.types.root(program.pat_tys.items[@backingInt(last_pat)]));
        try std.testing.expect(program.types.get(unreached_ty) == .list);
        var_count.* = program.types.varCount();
    }
    try std.testing.expectEqual(var_counts[0], var_counts[1]);
}

test "lambda solved return boundaries join rows and propagate callable payloads" {
    // design.md "Row Joins": a returned value's rows and the destination's
    // rows become one row each, and callable payloads flow between them.
    const allocator = std.testing.allocator;
    var lifted = emptyLiftedProgramForTest(allocator);
    const ok_name = try lifted.names.internTagLabel("Ok");
    const err_name = try lifted.names.internTagLabel("Err");
    var program = Ast.Program.init(allocator, lifted);
    defer program.deinit();
    var solver = try Solver.init(allocator, &program);
    defer solver.deinit();

    const empty = try program.types.add(.{ .tag_union = .empty() });
    const str = try program.types.add(.{ .primitive = .str });
    const source_callable = try program.types.add(.{ .lambda_set = .empty() });
    const source_fn = try program.types.add(.{ .func = .{
        .args = .empty(),
        .callable = source_callable,
        .ret = str,
    } });
    const source = try program.types.add(.{ .tag_union = try program.types.addTags(&.{
        .{ .name = ok_name, .checked_name = ok_name, .payloads = try program.types.addSpan(&.{source_fn}) },
        .{ .name = err_name, .checked_name = err_name, .payloads = try program.types.addSpan(&.{empty}) },
    }) });
    const err_row = try program.types.add(.{ .tag_union = try program.types.addTags(&.{
        .{ .name = err_name, .checked_name = err_name, .payloads = try program.types.addSpan(&.{str}) },
    }) });
    const target_callable = try program.types.add(.unbound);
    const target_fn = try program.types.add(.{ .func = .{
        .args = .empty(),
        .callable = target_callable,
        .ret = str,
    } });
    const target = try program.types.add(.{ .tag_union = try program.types.addTags(&.{
        .{ .name = ok_name, .checked_name = ok_name, .payloads = try program.types.addSpan(&.{target_fn}) },
        .{ .name = err_name, .checked_name = err_name, .payloads = try program.types.addSpan(&.{err_row}) },
    }) });
    try solver.unify(source, target);
    try std.testing.expectEqual(program.types.rootCompressed(source_callable), program.types.rootCompressed(target_callable));
    try std.testing.expectEqual(program.types.rootCompressed(source), program.types.rootCompressed(target));
    // The uninhabited source payload row takes the destination's row.
    try std.testing.expectEqual(program.types.rootCompressed(empty), program.types.rootCompressed(err_row));
    try std.testing.expectEqual(@as(usize, 1), (try solver.shapeContent(empty)).tag_union.count());

    // A recursive payload joins once and ends up with the union of both rows.
    const source_cycle = try program.types.add(.unbound);
    const target_cycle = try program.types.add(.unbound);
    try program.types.set(source_cycle, .{ .tag_union = try program.types.addTags(&.{
        .{ .name = ok_name, .checked_name = ok_name, .payloads = try program.types.addSpan(&.{source_cycle}) },
    }) });
    try program.types.set(target_cycle, .{ .tag_union = try program.types.addTags(&.{
        .{ .name = ok_name, .checked_name = ok_name, .payloads = try program.types.addSpan(&.{target_cycle}) },
        .{ .name = err_name, .checked_name = err_name, .payloads = .empty() },
    }) });
    try solver.unify(source_cycle, target_cycle);
    try std.testing.expectEqual(program.types.rootCompressed(source_cycle), program.types.rootCompressed(target_cycle));
    try std.testing.expectEqual(@as(usize, 2), (try solver.shapeContent(source_cycle)).tag_union.count());
}

test "lambda solved row joins keep one label at two payload types as two variants" {
    // design.md "Row Joins": one value's row joined with two rows that name a
    // tag at two payload types holds both variants of that label, and the two
    // payload records stay their own types.
    const allocator = std.testing.allocator;
    var lifted = emptyLiftedProgramForTest(allocator);
    const shared_name = try lifted.names.internTagLabel("Shared");
    const conflict_name = try lifted.names.internTagLabel("Conflict");
    const a_field = try lifted.names.internRecordFieldLabel("a");
    const b_field = try lifted.names.internRecordFieldLabel("b");
    var program = Ast.Program.init(allocator, lifted);
    defer program.deinit();
    var solver = try Solver.init(allocator, &program);
    defer solver.deinit();

    const u64_ty = try program.types.add(.{ .primitive = .u64 });
    const str_ty = try program.types.add(.{ .primitive = .str });
    const a_record = try program.types.add(.{ .record = try program.types.addFields(&.{
        .{ .name = a_field, .ty = u64_ty, .default = .none },
    }) });
    const b_record = try program.types.add(.{ .record = try program.types.addFields(&.{
        .{ .name = b_field, .ty = str_ty, .default = .none },
    }) });
    const shared = try program.types.add(.{ .tag_union = try program.types.addTags(&.{
        .{ .name = shared_name, .checked_name = shared_name, .payloads = .empty() },
    }) });
    const a_row = try program.types.add(.{ .tag_union = try program.types.addTags(&.{
        .{ .name = conflict_name, .checked_name = conflict_name, .payloads = try program.types.addSpan(&.{a_record}) },
        .{ .name = shared_name, .checked_name = shared_name, .payloads = .empty() },
    }) });
    const b_row = try program.types.add(.{ .tag_union = try program.types.addTags(&.{
        .{ .name = conflict_name, .checked_name = conflict_name, .payloads = try program.types.addSpan(&.{b_record}) },
        .{ .name = shared_name, .checked_name = shared_name, .payloads = .empty() },
    }) });

    try solver.unify(shared, a_row);
    try solver.unify(shared, b_row);
    try std.testing.expectEqual(program.types.rootCompressed(a_row), program.types.rootCompressed(b_row));
    const joined = (try solver.shapeContent(shared)).tag_union;
    try std.testing.expectEqual(@as(usize, 3), joined.count());
    var conflicts: usize = 0;
    for (0..joined.count()) |index| {
        if (program.types.tagItem(joined, index).name == conflict_name) conflicts += 1;
    }
    try std.testing.expectEqual(@as(usize, 2), conflicts);
    try std.testing.expect(program.types.rootCompressed(a_record) != program.types.rootCompressed(b_record));
    try std.testing.expect(program.types.rootContent(a_record) == .record);
    try std.testing.expect(program.types.rootContent(b_record) == .record);
}

test "lambda solved row joins keep one label apart when one payload names an opaque type and the other its backing" {
    // design.md "Row Joins": two modules' error rows name `Order` at
    // `{ expected : Id }` and at `{ expected : U64 }`, where `Id` is an
    // opaque type whose backing is `U64`. Unification relates `Id` to no bare
    // `U64`, so the two payloads are two variants of the label.
    const allocator = std.testing.allocator;
    var lifted = emptyLiftedProgramForTest(allocator);
    const shared_name = try lifted.names.internTagLabel("Shared");
    const order_name = try lifted.names.internTagLabel("Order");
    const expected_field = try lifted.names.internRecordFieldLabel("expected");
    const module = try lifted.names.internModuleIdentity(&(@as([32]u8, @splat(0x3C))));
    const id_name = try lifted.names.internTypeName("Id");
    var program = Ast.Program.init(allocator, lifted);
    defer program.deinit();
    var solver = try Solver.init(allocator, &program);
    defer solver.deinit();

    const u64_ty = try program.types.add(.{ .primitive = .u64 });
    const id_backing = try program.types.add(.{ .primitive = .u64 });
    const id_ty = try program.types.add(.{ .named = .{
        .named_type = .{ .module = .{} },
        .def = .{ .module = module, .type_name = id_name },
        .kind = .@"opaque",
        .args = .empty(),
        .backing = .some(.{ .ty = id_backing, .use = .runtime_layout_only }),
    } });
    const id_record = try program.types.add(.{ .record = try program.types.addFields(&.{
        .{ .name = expected_field, .ty = id_ty, .default = .none },
    }) });
    const u64_record = try program.types.add(.{ .record = try program.types.addFields(&.{
        .{ .name = expected_field, .ty = u64_ty, .default = .none },
    }) });
    const shared = try program.types.add(.{ .tag_union = try program.types.addTags(&.{
        .{ .name = shared_name, .checked_name = shared_name, .payloads = .empty() },
    }) });
    const id_row = try program.types.add(.{ .tag_union = try program.types.addTags(&.{
        .{ .name = order_name, .checked_name = order_name, .payloads = try program.types.addSpan(&.{id_record}) },
        .{ .name = shared_name, .checked_name = shared_name, .payloads = .empty() },
    }) });
    const u64_row = try program.types.add(.{ .tag_union = try program.types.addTags(&.{
        .{ .name = order_name, .checked_name = order_name, .payloads = try program.types.addSpan(&.{u64_record}) },
        .{ .name = shared_name, .checked_name = shared_name, .payloads = .empty() },
    }) });

    try solver.unify(shared, id_row);
    try solver.unify(shared, u64_row);
    try std.testing.expectEqual(program.types.rootCompressed(id_row), program.types.rootCompressed(u64_row));
    const joined = (try solver.shapeContent(shared)).tag_union;
    try std.testing.expectEqual(@as(usize, 3), joined.count());
    var orders: usize = 0;
    for (0..joined.count()) |index| {
        if (program.types.tagItem(joined, index).name == order_name) orders += 1;
    }
    try std.testing.expectEqual(@as(usize, 2), orders);
    try std.testing.expect(program.types.rootCompressed(id_record) != program.types.rootCompressed(u64_record));
    try std.testing.expect(program.types.rootContent(id_ty) == .named);
    try std.testing.expect(program.types.rootContent(u64_ty) == .primitive);
}

test "lambda solved row joins reach every row of a value" {
    // design.md "Row Joins": a row in a tag payload and a row in a record
    // payload both join with their destination; nothing is out of reach.
    const allocator = std.testing.allocator;
    var lifted = emptyLiftedProgramForTest(allocator);
    const ok_name = try lifted.names.internTagLabel("Ok");
    const err_name = try lifted.names.internTagLabel("Err");
    const a_name = try lifted.names.internTagLabel("A");
    const b_name = try lifted.names.internTagLabel("B");
    const c_name = try lifted.names.internTagLabel("C");
    const x_name = try lifted.names.internRecordFieldLabel("x");
    var program = Ast.Program.init(allocator, lifted);
    defer program.deinit();
    var solver = try Solver.init(allocator, &program);
    defer solver.deinit();

    const source_inner = try program.types.add(.{ .tag_union = try program.types.addTags(&.{
        .{ .name = a_name, .checked_name = a_name, .payloads = .empty() },
    }) });
    const target_inner = try program.types.add(.{ .tag_union = try program.types.addTags(&.{
        .{ .name = a_name, .checked_name = a_name, .payloads = .empty() },
        .{ .name = b_name, .checked_name = b_name, .payloads = .empty() },
    }) });
    const source_record_row = try program.types.add(.{ .tag_union = try program.types.addTags(&.{
        .{ .name = a_name, .checked_name = a_name, .payloads = .empty() },
    }) });
    const target_record_row = try program.types.add(.{ .tag_union = try program.types.addTags(&.{
        .{ .name = c_name, .checked_name = c_name, .payloads = .empty() },
    }) });
    const source_record = try program.types.add(.{ .record = try program.types.addFields(&.{
        .{ .name = x_name, .ty = source_record_row, .default = .none },
    }) });
    const target_record = try program.types.add(.{ .record = try program.types.addFields(&.{
        .{ .name = x_name, .ty = target_record_row, .default = .none },
    }) });
    const source = try program.types.add(.{ .tag_union = try program.types.addTags(&.{
        .{ .name = ok_name, .checked_name = ok_name, .payloads = try program.types.addSpan(&.{ source_inner, source_record }) },
    }) });
    const target = try program.types.add(.{ .tag_union = try program.types.addTags(&.{
        .{ .name = ok_name, .checked_name = ok_name, .payloads = try program.types.addSpan(&.{ target_inner, target_record }) },
        .{ .name = err_name, .checked_name = err_name, .payloads = .empty() },
    }) });

    try solver.unify(source, target);
    try std.testing.expectEqual(program.types.rootCompressed(source), program.types.rootCompressed(target));
    try std.testing.expectEqual(@as(usize, 2), (try solver.shapeContent(source)).tag_union.count());
    try std.testing.expectEqual(program.types.rootCompressed(source_inner), program.types.rootCompressed(target_inner));
    try std.testing.expectEqual(@as(usize, 2), (try solver.shapeContent(source_inner)).tag_union.count());
    // Rows with no tag in common join too: a procedure shared by two
    // specializations relates both callers' rows to one result.
    try std.testing.expectEqual(program.types.rootCompressed(source_record_row), program.types.rootCompressed(target_record_row));
    try std.testing.expectEqual(@as(usize, 2), (try solver.shapeContent(source_record_row)).tag_union.count());
}

test "issue 12505 tag compatibility preserves lazy wide payloads for unification" {
    const allocator = std.testing.allocator;
    for ([_]bool{ false, true }) |materialize_left| {
        var lifted = emptyLiftedProgramForTest(allocator);
        var lifted_owned = true;
        errdefer if (lifted_owned) lifted.deinit();
        const u64_ty = try lifted.types.add(.{ .primitive = .u64 });
        const callback = try lifted.types.add(.{ .func = .{ .args = .empty(), .ret = u64_ty } });
        var fields: [64]MonoType.Field = undefined;
        for (&fields, 0..) |*field, index| {
            var buffer: [24]u8 = undefined;
            field.* = .{
                .name = try lifted.names.internRecordFieldLabel(try std.fmt.bufPrint(&buffer, "field{d:0>2}", .{index})),
                .ty = callback,
                .default = .none,
            };
        }
        const state = try lifted.types.add(.{ .record = try lifted.types.addRecordFields(&lifted.names, &fields) });
        const tag_name = try lifted.names.internTagLabel("State");
        var program = Ast.Program.init(allocator, lifted);
        lifted_owned = false;
        defer program.deinit();
        var solver = try Solver.init(allocator, &program);
        defer solver.deinit();
        const left = try solver.lowerTypeFresh(state);
        const right = try solver.lowerTypeFresh(state);
        if (materialize_left) _ = try solver.resolvedContent(left);
        const left_row = try program.types.add(.{ .tag_union = try program.types.addTags(&.{.{
            .name = tag_name,
            .checked_name = tag_name,
            .payloads = try program.types.addSpan(&.{left}),
        }}) });
        const right_row = try program.types.add(.{ .tag_union = try program.types.addTags(&.{.{
            .name = tag_name,
            .checked_name = tag_name,
            .payloads = try program.types.addSpan(&.{right}),
        }}) });
        const before = program.types.vars.items.len;
        try std.testing.expect(try solver.typesCompatible(left, right));
        try std.testing.expectEqual(before, program.types.vars.items.len);
        try std.testing.expect(program.types.rootContent(right) == .mono);
        try solver.unify(left_row, right_row);
        try std.testing.expectEqual(program.types.rootCompressed(left), program.types.rootCompressed(right));
        try std.testing.expectEqual(before, program.types.vars.items.len);
        try std.testing.expectEqual(@as(std.meta.Tag(Type.Content), if (materialize_left) .record else .mono), std.meta.activeTag(program.types.rootContent(left)));
    }
}

// repro for https://github.com/roc-lang/roc/issues/12630
test "every occurrence of a callable-free recursive nominal that no row join reaches shares one clone" {
    const allocator = std.testing.allocator;
    var lifted = emptyLiftedProgramForTest(allocator);
    var lifted_owned = true;
    errdefer if (lifted_owned) lifted.deinit();
    // Node := [Big({ count : U64, label : Str }), Branch(List(Node)), Leaf]
    const module = try lifted.names.internModuleIdentity(&(@as([32]u8, @splat(0x12))));
    const node_name = try lifted.names.internTypeName("Node");
    const slot = try lifted.types.beginRecursive();
    const u64_ty = try lifted.types.add(.{ .primitive = .u64 });
    const str_ty = try lifted.types.add(.{ .primitive = .str });
    const children = try lifted.types.add(.{ .list = slot.ty });
    const big = try lifted.types.add(.{ .record = try lifted.types.addRecordFields(&lifted.names, &.{
        .{ .name = try lifted.names.internRecordFieldLabel("count"), .ty = u64_ty, .default = .none },
        .{ .name = try lifted.names.internRecordFieldLabel("label"), .ty = str_ty, .default = .none },
    }) });
    const big_name = try lifted.names.internTagLabel("Big");
    const branch_name = try lifted.names.internTagLabel("Branch");
    const leaf_name = try lifted.names.internTagLabel("Leaf");
    const row = try lifted.types.add(.{ .tag_union = try lifted.types.addTags(&.{
        .{ .name = big_name, .checked_name = big_name, .payloads = try lifted.types.addSpan(&.{big}) },
        .{ .name = branch_name, .checked_name = branch_name, .payloads = try lifted.types.addSpan(&.{children}) },
        .{ .name = leaf_name, .checked_name = leaf_name, .payloads = .empty() },
    }) });
    lifted.types.finishRecursive(slot, .{ .named = .{
        .named_type = .{ .module = .{} },
        .def = .{ .module = module, .type_name = node_name },
        .kind = .nominal,
        .args = .empty(),
        .backing = .some(.{ .ty = row, .use = .inspectable }),
    } });
    const node = slot.ty;
    var program = Ast.Program.init(allocator, lifted);
    lifted_owned = false;
    defer program.deinit();
    var solver = try Solver.init(allocator, &program);
    defer solver.deinit();

    // The program has no expression, so no row join reaches `Node`'s row:
    // unification can never change it, and every occurrence of `Node` is
    // one solved type rather than a copy of its whole row per occurrence.
    const first = try solver.lowerTypeFresh(node);
    const first_backing = (try solver.resolvedContent(first)).named.backing.get().?.ty;
    try std.testing.expectEqual(@as(usize, 3), (try solver.resolvedContent(first_backing)).tag_union.count());

    const second = try solver.lowerTypeFresh(node);
    const before = program.types.vars.items.len;
    const second_backing = (try solver.resolvedContent(second)).named.backing.get().?.ty;
    try std.testing.expectEqual(@as(usize, 3), (try solver.resolvedContent(second_backing)).tag_union.count());
    try std.testing.expectEqual(before, program.types.vars.items.len);
}

test "issue 12505 scoped positional payloads only expand for reachable argument bindings" {
    const allocator = std.testing.allocator;
    for ([_]bool{ false, true }) |reachable_binding| {
        var lifted = emptyLiftedProgramForTest(allocator);
        var lifted_owned = true;
        errdefer if (lifted_owned) lifted.deinit();
        const a = try lifted.names.internTagLabel("A");
        const b = try lifted.names.internTagLabel("B");
        const row = try lifted.types.add(.{ .tag_union = try lifted.types.addTags(&.{.{ .name = a, .checked_name = a, .payloads = .empty() }}) });
        const tuple = try lifted.types.add(.{ .tuple = try lifted.types.addSpan(&.{row}) });
        const payload_name = try lifted.names.internTagLabel("Payload");
        const payload = try lifted.types.add(.{ .tag_union = try lifted.types.addTags(&.{.{ .name = payload_name, .checked_name = payload_name, .payloads = try lifted.types.addSpan(&.{tuple}) }}) });
        var fields: [64]MonoType.Field = undefined;
        for (&fields, 0..) |*field, index| {
            var buffer: [24]u8 = undefined;
            field.* = .{
                .name = try lifted.names.internRecordFieldLabel(try std.fmt.bufPrint(&buffer, "field{d:0>2}", .{index})),
                .ty = payload,
                .default = .none,
            };
        }
        const state = try lifted.types.add(.{ .record = try lifted.types.addRecordFields(&lifted.names, &fields) });
        const ancestor = try lifted.types.add(.{ .tuple = try lifted.types.addSpan(&.{state}) });
        var program = Ast.Program.init(allocator, lifted);
        lifted_owned = false;
        defer program.deinit();
        var solver = try Solver.init(allocator, &program);
        defer solver.deinit();
        // Every row here is one some row join reaches, so `state`'s
        // occurrences keep positional rows.
        solver.row_joined.setUnion(solver.contains_tag_row);
        const left = try solver.lowerTypeFresh(state);
        const right = try solver.lowerTypeFresh(state);
        _ = try solver.resolvedContent(right);
        const scope = try solver.newArgScope();
        const binding = try program.types.add(.{ .tag_union = try program.types.addTags(&.{
            .{ .name = a, .checked_name = a, .payloads = .empty() },
            .{ .name = b, .checked_name = b, .payloads = .empty() },
        }) });
        try solver.arg_scopes.items[scope].put(if (reachable_binding) row else ancestor, binding);
        try solver.leaf_arg_scopes.put(left, scope);
        const before = program.types.vars.items.len;
        try std.testing.expectEqual(reachable_binding, try solver.expansionReadsArgScope(state, scope));
        try solver.unify(left, right);
        try std.testing.expectEqual(program.types.rootCompressed(left), program.types.rootCompressed(right));
        if (reachable_binding) {
            const record = (try solver.resolvedContent(right)).record;
            const field = program.types.fieldItem(record, 0);
            const tags = (try solver.resolvedContent(field.ty)).tag_union;
            const tag = program.types.tagItem(tags, 0);
            const tuple_ty = program.types.spanItem(tag.payloads, 0);
            const items = (try solver.resolvedContent(tuple_ty)).tuple;
            const inner = program.types.spanItem(items, 0);
            try std.testing.expectEqual(program.types.rootCompressed(binding), program.types.rootCompressed(inner));
            try std.testing.expectEqual(@as(usize, 2), (try solver.resolvedContent(binding)).tag_union.count());
        } else {
            try std.testing.expectEqual(before, program.types.vars.items.len);
        }
    }
}

test "issue 12616 compatibility retains interleaved recursive proofs across unrelated writes" {
    var allocations = std.testing.FailingAllocator.init(std.testing.allocator, .{});
    const gpa = allocations.allocator();
    var program = Ast.Program.init(gpa, emptyLiftedProgramForTest(gpa));
    defer program.deinit();
    var solver = try Solver.init(gpa, &program);
    defer solver.deinit();
    var counters: WorkCounters = .{};
    solver.counters = &counters;
    const types = &program.types;
    const a = try types.add(.unbound);
    const b = try types.add(.unbound);
    const left_leaf = try types.add(.{ .primitive = .u64 });
    const right_leaf = try types.add(.{ .primitive = .u64 });
    try types.set(a, .{ .tuple = try types.addSpan(&.{ left_leaf, a }) });
    try types.set(b, .{ .tuple = try types.addSpan(&.{ right_leaf, b }) });
    const c = try types.add(.{ .box = left_leaf });
    const d = try types.add(.{ .box = left_leaf });
    try std.testing.expect(try solver.typesCompatible(a, b));
    try std.testing.expect(try solver.typesCompatible(c, d));
    const initial = counters.compatibility_pairs;
    const bytes = solver.compatibility_proofs.retainedPayloadBytes();
    const allocated = allocations.allocations;
    const total_allocated_bytes = allocations.allocated_bytes;
    for (0..512) |_| {
        try std.testing.expect(try solver.typesCompatible(a, b));
        try std.testing.expect(try solver.typesCompatible(c, d));
    }
    try std.testing.expectEqual(initial, counters.compatibility_pairs);
    try std.testing.expectEqual(bytes, solver.compatibility_proofs.retainedPayloadBytes());
    try std.testing.expectEqual(allocated, allocations.allocations);
    try std.testing.expectEqual(total_allocated_bytes, allocations.allocated_bytes);
    const unrelated = try types.add(.unbound);
    try types.set(unrelated, .{ .primitive = .str });
    try std.testing.expect(try solver.typesCompatible(a, b));
    try std.testing.expectEqual(initial, counters.compatibility_pairs);
    try types.set(right_leaf, .{ .primitive = .str });
    try std.testing.expect(!try solver.typesCompatible(a, b));
    const after = counters.compatibility_pairs;
    for (0..512) |_| try std.testing.expect(!try solver.typesCompatible(a, b));
    try std.testing.expect(try solver.typesCompatible(c, d));
    try std.testing.expectEqual(after, counters.compatibility_pairs);
    solver.compatibility_proofs.clear(gpa);
    try std.testing.expect(!try solver.typesCompatible(a, b));
    try std.testing.expect(try solver.typesCompatible(c, d));
}

test "issue 12616 compatibility publication is atomic on allocation failure" {
    var offset: usize = 0;
    while (true) : (offset += 1) {
        var failing = std.testing.FailingAllocator.init(std.testing.allocator, .{});
        const gpa = failing.allocator();
        var program = Ast.Program.init(gpa, emptyLiftedProgramForTest(gpa));
        defer program.deinit();
        var solver = try Solver.init(gpa, &program);
        defer solver.deinit();
        const types = &program.types;
        const scalar = try types.add(.{ .primitive = .u64 });
        const old_a = try types.add(.{ .list = scalar });
        const old_b = try types.add(.{ .list = scalar });
        try std.testing.expect(try solver.typesCompatible(old_a, old_b));
        const a = try types.add(.unbound);
        const b = try types.add(.unbound);
        try types.set(a, .{ .tuple = try types.addSpan(&.{ scalar, a }) });
        try types.set(b, .{ .tuple = try types.addSpan(&.{ scalar, b }) });
        const retained = solver.compatibility_proofs.proven.count();
        failing.fail_index = failing.alloc_index + offset;
        _ = solver.typesCompatible(a, b) catch |err| {
            try std.testing.expectEqual(error.OutOfMemory, err);
            try std.testing.expectEqual(retained, solver.compatibility_proofs.proven.count());
            failing.fail_index = std.math.maxInt(usize);
            try std.testing.expect(try solver.typesCompatible(old_a, old_b));
            try std.testing.expect(try solver.typesCompatible(a, b));
            continue;
        };
        try std.testing.expect(offset > 0);
        break;
    }
}

test "issue 12616 field presence changes retire compatibility proofs" {
    const gpa = std.testing.allocator;
    var program = Ast.Program.init(gpa, emptyLiftedProgramForTest(gpa));
    defer program.deinit();
    var solver = try Solver.init(gpa, &program);
    defer solver.deinit();
    const types = &program.types;
    const name = try program.lifted.names.internRecordFieldLabel("value");
    const scalar = try types.add(.{ .primitive = .u64 });
    const required = try types.addFields(&.{.{ .name = name, .ty = scalar, .value_ty = .none, .default = .none }});
    const a = try types.add(.{ .record = required });
    const b = try types.add(.{ .record = required });
    try std.testing.expect(try solver.typesCompatible(a, b));
    const optional = try types.addFields(&.{.{ .name = name, .ty = scalar, .value_ty = .of(scalar), .default = .none }});
    try types.set(b, .{ .record = optional });
    try std.testing.expect(!try solver.typesCompatible(a, b));
    solver.compatibility_proofs.clear(gpa);
    try std.testing.expect(!try solver.typesCompatible(a, b));
    try types.set(b, .{ .record = required });
    try std.testing.expect(try solver.typesCompatible(a, b));
}

test "exact cyclic clone proofs avoid repeated expansion and reject widened or untied rows" {
    const a = std.testing.allocator;
    var lifted = emptyLiftedProgramForTest(a);
    var lifted_owned = true;
    errdefer if (lifted_owned) lifted.deinit();
    const end = try lifted.names.internTagLabel("End");
    const next = try lifted.names.internTagLabel("Next");
    const other = try lifted.names.internTagLabel("Other");
    const recursive = try lifted.types.beginRecursive();
    const list = try lifted.types.add(.{ .list = recursive.ty });
    lifted.types.finishRecursive(recursive, .{ .tag_union = try lifted.types.addTags(&.{
        .{ .name = end, .checked_name = end, .payloads = .empty() },
        .{ .name = next, .checked_name = next, .payloads = try lifted.types.addSpan(&.{list}) },
    }) });
    const pair_mono = try lifted.types.add(.{ .tuple = try lifted.types.addSpan(&.{ recursive.ty, recursive.ty }) });
    var program = Ast.Program.init(a, lifted);
    lifted_owned = false;
    defer program.deinit();
    var solver = try Solver.init(a, &program);
    defer solver.deinit();
    // Every row here is one some row join reaches.
    solver.row_joined.setUnion(solver.contains_tag_row);
    var counts: WorkCounters = .{};
    solver.counters = &counts;
    const root = try solver.lowerTypeFresh(recursive.ty);
    const tags = (try solver.resolvedContent(root)).tag_union;
    const list_var = program.types.spanItem(program.types.tagItem(tags, 1).payloads, 0);
    _ = try solver.resolvedContent(list_var);
    try std.testing.expect(try solver.exactMonoClone(recursive.ty, root));
    const expanded = counts.expansions;
    const before = program.types.varCount();
    for (0..128) |_| {
        const fresh = try solver.lowerTypeFresh(recursive.ty);
        try solver.unify(fresh, root);
        try std.testing.expectEqual(program.types.root(root), program.types.root(fresh));
    }
    try std.testing.expectEqual(expanded, counts.expansions);
    try std.testing.expectEqual(before + 128, program.types.varCount());
    try std.testing.expect(counts.exact_clone_hits >= 128);

    // The proof requires every repeated source id to name one class, so it
    // rejects a pair of two distinct rows even though they are bisimilar.
    // The pair's two occurrences lie on no cycle together, so a fresh clone
    // of the pair leaves them independent too, and unifying it keeps the two
    // rows apart.
    const second = try solver.lowerTypeFresh(recursive.ty);
    const second_tags = (try solver.resolvedContent(second)).tag_union;
    const second_list = program.types.spanItem(program.types.tagItem(second_tags, 1).payloads, 0);
    _ = try solver.resolvedContent(second_list);
    const untied = try program.types.add(.{ .tuple = try program.types.addSpan(&.{ root, second }) });
    try solver.leaf_origins.put(untied, pair_mono);
    try std.testing.expect(!try solver.exactMonoClone(pair_mono, untied));
    const fresh_pair = try solver.lowerTypeFresh(pair_mono);
    try solver.unify(fresh_pair, untied);
    try std.testing.expect(program.types.root(root) != program.types.root(second));

    // A semantic write invalidates an earlier successful certificate. Exact
    // source shape no longer holds, and ordinary unification keeps the union.
    const canonical = program.types.rootCompressed(root);
    const current_tags = (try solver.resolvedContent(canonical)).tag_union;
    const first_tag = program.types.tagItem(current_tags, 0);
    const next_tag = program.types.tagItem(current_tags, 1);
    try program.types.set(canonical, .{ .tag_union = try program.types.addTags(&.{
        first_tag, next_tag, .{ .name = other, .checked_name = other, .payloads = .empty() },
    }) });
    try std.testing.expect(!try solver.exactMonoClone(recursive.ty, canonical));
    const fresh = try solver.lowerTypeFresh(recursive.ty);
    try solver.unify(fresh, canonical);
    try std.testing.expectEqual(@as(usize, 3), (try solver.resolvedContent(fresh)).tag_union.count());
}

test "exact cyclic clone proofs preserve populated callable cells and reject untied functions" {
    const a = std.testing.allocator;
    var lifted = emptyLiftedProgramForTest(a);
    var lifted_owned = true;
    errdefer if (lifted_owned) lifted.deinit();
    const end = try lifted.names.internTagLabel("End");
    const next = try lifted.names.internTagLabel("Next");
    const recursive = try lifted.types.beginRecursive();
    const callback = try lifted.types.add(.{ .func = .{ .args = .empty(), .ret = recursive.ty } });
    lifted.types.finishRecursive(recursive, .{ .tag_union = try lifted.types.addTags(&.{
        .{ .name = end, .checked_name = end, .payloads = .empty() },
        .{ .name = next, .checked_name = next, .payloads = try lifted.types.addSpan(&.{callback}) },
    }) });
    const pair = try lifted.types.add(.{ .tuple = try lifted.types.addSpan(&.{ callback, callback }) });
    var program = Ast.Program.init(a, lifted);
    lifted_owned = false;
    defer program.deinit();
    var solver = try Solver.init(a, &program);
    defer solver.deinit();
    var counts: WorkCounters = .{};
    solver.counters = &counts;
    const root = try solver.lowerTypeFresh(recursive.ty);
    const tags = (try solver.resolvedContent(root)).tag_union;
    const callback_var = program.types.spanItem(program.types.tagItem(tags, 1).payloads, 0);
    const function = (try solver.resolvedContent(callback_var)).func;
    const members = try program.types.addMembers(&.{.{ .lambda = @fromBackingInt(1), .captures = .empty(), .inst = Ast.Polymorphism.identity(0) }});
    try program.types.set(function.callable, .{ .lambda_set = members });
    try std.testing.expect(try solver.exactMonoClone(recursive.ty, root));
    const expansions = counts.expansions;
    for (0..128) |_| {
        const fresh = try solver.lowerTypeFresh(recursive.ty);
        try solver.unify(fresh, root);
        try std.testing.expectEqual(program.types.root(root), program.types.root(fresh));
    }
    try std.testing.expectEqual(expansions, counts.expansions);
    try std.testing.expectEqual(@as(usize, 1), (try solver.resolvedContent(function.callable)).lambda_set.count());
    const other_callable = try program.types.add(.unbound);
    const other_callback = try program.types.add(.{ .func = .{ .args = function.args, .ret = function.ret, .callable = other_callable } });
    const untied = try program.types.add(.{ .tuple = try program.types.addSpan(&.{ callback_var, other_callback }) });
    try std.testing.expect(!try solver.exactMonoClone(pair, untied));
}

test "argument scope expansion queries reuse exact answers and invalidate on new bindings" {
    const a = std.testing.allocator;
    var lifted = emptyLiftedProgramForTest(a);
    var lifted_owned = true;
    errdefer if (lifted_owned) lifted.deinit();
    const tag = try lifted.names.internTagLabel("A");
    const row = try lifted.types.add(.{ .tag_union = try lifted.types.addTags(&.{.{ .name = tag, .checked_name = tag, .payloads = .empty() }}) });
    const shape = try lifted.types.add(.{ .tuple = try lifted.types.addSpan(&.{ row, row }) });
    var program = Ast.Program.init(a, lifted);
    lifted_owned = false;
    defer program.deinit();
    var solver = try Solver.init(a, &program);
    defer solver.deinit();
    // Every row here is one some row join reaches.
    solver.row_joined.setUnion(solver.contains_tag_row);
    var counts: WorkCounters = .{};
    solver.counters = &counts;
    const scope = try solver.newArgScope();
    try std.testing.expect(!try solver.expansionReadsArgScope(shape, scope));
    const walked = counts.arg_scope_walk_nodes;
    for (0..128) |_| try std.testing.expect(!try solver.expansionReadsArgScope(shape, scope));
    try std.testing.expectEqual(walked, counts.arg_scope_walk_nodes);
    try std.testing.expectEqual(@as(u64, 128), counts.arg_scope_hits);
    const node = try solver.lowerTypeFresh(row);
    try solver.arg_scopes.items[scope].put(row, node);
    try std.testing.expect(try solver.expansionReadsArgScope(shape, scope));
    const changed_walked = counts.arg_scope_walk_nodes;
    const replacement = try solver.lowerTypeFresh(row);
    try solver.arg_scopes.items[scope].put(row, replacement);
    try std.testing.expect(try solver.expansionReadsArgScope(shape, scope));
    try std.testing.expectEqual(changed_walked, counts.arg_scope_walk_nodes);
    const independent = try solver.newArgScope();
    try std.testing.expect(!try solver.expansionReadsArgScope(shape, independent));
    try std.testing.expectEqual(walked, counts.arg_scope_walk_nodes);
    // A root binding does not count as a position within its own expansion.
    try solver.arg_scopes.items[independent].put(shape, node);
    try std.testing.expect(!try solver.expansionReadsArgScope(shape, independent));
    try solver.arg_scopes.items[independent].put(row, node);
    try std.testing.expect(try solver.expansionReadsArgScope(shape, independent));
    try std.testing.expectEqual(walked, counts.arg_scope_walk_nodes);
}

test "exact cyclic clone proof rejects unexpanded leaves that hide a mutable tie" {
    const a = std.testing.allocator;
    var lifted = emptyLiftedProgramForTest(a);
    var lifted_owned = true;
    errdefer if (lifted_owned) lifted.deinit();
    const end = try lifted.names.internTagLabel("End");
    const next = try lifted.names.internTagLabel("Next");
    const u8_type = try lifted.types.add(.{ .primitive = .u8 });
    const inner = try lifted.types.add(.{ .func = .{ .args = .empty(), .ret = u8_type } });
    const outer = try lifted.types.add(.{ .func = .{ .args = .empty(), .ret = inner } });
    const recursive = try lifted.types.beginRecursive();
    lifted.types.finishRecursive(recursive, .{ .tag_union = try lifted.types.addTags(&.{
        .{ .name = end, .checked_name = end, .payloads = .empty() },
        .{ .name = next, .checked_name = next, .payloads = try lifted.types.addSpan(&.{ recursive.ty, outer, inner }) },
    }) });
    var program = Ast.Program.init(a, lifted);
    lifted_owned = false;
    defer program.deinit();
    var solver = try Solver.init(a, &program);
    defer solver.deinit();
    const target = try program.types.add(.unbound);
    const outer_leaf = try solver.lowerTypeFresh(outer);
    const inner_instance = try solver.lowerTypeFresh(inner);
    _ = try solver.resolvedContent(inner_instance);
    try program.types.set(target, .{ .tag_union = try program.types.addTags(&.{
        .{ .name = end, .checked_name = end, .payloads = .empty() },
        .{ .name = next, .checked_name = next, .payloads = try program.types.addSpan(&.{ target, outer_leaf, inner_instance }) },
    }) });
    // Expanding a fresh R ties its inner function occurrence to the return
    // of outer. The unexpanded target outer has no such established tie.
    const count = program.types.varCount();
    try std.testing.expect(!try solver.exactMonoClone(recursive.ty, target));
    try std.testing.expectEqual(count, program.types.varCount());
}

test "erasure reachability skips completed subgraphs and revisits changed children" {
    const a = std.testing.allocator;
    var program = Ast.Program.init(a, emptyLiftedProgramForTest(a));
    defer program.deinit();
    var solver = try Solver.init(a, &program);
    defer solver.deinit();
    var counts: WorkCounters = .{};
    solver.counters = &counts;
    const types = &program.types;
    const number = try types.add(.{ .primitive = .u64 });
    const callable = try types.add(.{ .lambda_set = .empty() });
    const function = try types.add(.{ .func = .{ .args = .empty(), .callable = callable, .ret = number } });
    const root = try types.add(.{ .list = function });
    try solver.markErasedCallablesReachedByType(root);
    try std.testing.expect(types.get(types.root(callable)) == .erased);
    try solver.markErasedCallablesReachedByType(root);
    const before = counts.erasure_nodes;
    for (0..100) |_| try solver.markErasedCallablesReachedByType(root);
    try std.testing.expectEqual(before, counts.erasure_nodes);
    const wrapper = try types.add(.{ .box = root });
    try solver.markErasedCallablesReachedByType(wrapper);
    try std.testing.expectEqual(before + 1, counts.erasure_nodes);
    const next_callable = try types.add(.{ .lambda_set = .empty() });
    const next_function = try types.add(.{ .func = .{ .args = .empty(), .callable = next_callable, .ret = number } });
    try types.set(root, .{ .list = next_function });
    try solver.markErasedCallablesReachedByType(wrapper);
    try std.testing.expect(types.get(types.root(next_callable)) == .erased);
    const cycle = try types.add(.unbound);
    try types.set(cycle, .{ .tuple = try types.addSpan(&.{ cycle, wrapper }) });
    try solver.markErasedCallablesReachedByType(cycle);
    const after_cycle = counts.erasure_nodes;
    try solver.markErasedCallablesReachedByType(cycle);
    try std.testing.expectEqual(after_cycle, counts.erasure_nodes);
}

test "pre-allocated box holding a delayed image erases when its group finishes before sealing" {
    const allocator = std.testing.allocator;
    var lifted = emptyLiftedProgramForTest(allocator);
    var lifted_owned = true;
    errdefer if (lifted_owned) lifted.deinit();
    var symbols: Common.SymbolGen = .{};
    const int = try lifted.types.add(.{ .primitive = .i64 });
    const callback = try lifted.types.add(.{ .func = .{ .args = try lifted.types.addSpan(&.{int}), .ret = int } });
    const box_callback = try lifted.types.add(.{ .box = callback });
    const callback2 = try lifted.types.add(.{ .func = .{ .args = try lifted.types.addSpan(&.{int}), .ret = int } });
    const box_callback2 = try lifted.types.add(.{ .box = callback2 });

    // Solved in group 0 so later groups have `group_erasure_scan_start > 0`,
    // below the pre-allocated `fn_tys` and `local_tys` slots.
    const lam_param = try lifted.addLocal(symbols.fresh(), int);
    const lam_ret = try lifted.addExpr(.{ .ty = int, .data = .{ .local = lam_param } });
    const lam_fn = try lifted.addFn(.{
        .symbol = symbols.fresh(),
        .args = try lifted.addTypedLocalSpan(&.{.{ .local = lam_param, .ty = int }}),
        .captures = .empty(),
        .body = .{ .roc = lam_ret },
        .ret = int,
    });

    // Reserve `make_box` before `stub_box` (just as callers often precede
    // callees in `FnId` order), so `make_box`'s `fn_ty.ret` precedes `stub_box`'s
    // in `Type.Store`, while `bindingGroups` still solves `stub_box` first.
    const make_box = try lifted.reserveFnSlot();
    const stub_box = try lifted.reserveFnSlot();

    const stub_arg = try lifted.addLocal(symbols.fresh(), callback);
    const crash_msg = try lifted.addStringLiteral("stub");
    const stub_body = try lifted.addExpr(.{ .ty = box_callback, .data = .{ .crash = crash_msg } });
    lifted.setFn(stub_box, .{
        .symbol = symbols.fresh(),
        .args = try lifted.addTypedLocalSpan(&.{.{ .local = stub_arg, .ty = callback }}),
        .captures = .empty(),
        .body = .{ .roc = stub_body },
        .ret = box_callback,
    });

    const make_arg = try lifted.addLocal(symbols.fresh(), callback2);
    const make_arg_expr = try lifted.addExpr(.{ .ty = callback2, .data = .{ .local = make_arg } });
    const make_body = try lifted.addExpr(.{ .ty = box_callback2, .data = .{ .call_proc = .{
        .callee = .{ .lifted = stub_box },
        .args = try lifted.addExprSpan(&.{make_arg_expr}),
    } } });
    lifted.setFn(make_box, .{
        .symbol = symbols.fresh(),
        .args = try lifted.addTypedLocalSpan(&.{.{ .local = make_arg, .ty = callback2 }}),
        .captures = .empty(),
        .body = .{ .roc = make_body },
        .ret = box_callback2,
    });

    const lam_expr = try lifted.addExpr(.{ .ty = callback2, .data = .{ .fn_ref = .{
        .fn_id = lam_fn,
    } } });
    const call_make = try lifted.addExpr(.{ .ty = box_callback2, .data = .{ .call_proc = .{
        .callee = .{ .lifted = make_box },
        .args = try lifted.addExprSpan(&.{lam_expr}),
    } } });
    _ = try lifted.addFn(.{
        .symbol = symbols.fresh(),
        .args = .empty(),
        .captures = .empty(),
        .body = .{ .roc = call_make },
        .ret = box_callback2,
    });

    var program = Ast.Program.init(allocator, lifted);
    lifted_owned = false;
    lifted = undefined;
    defer program.deinit();
    program.binding_groups = try program.lifted.bindingGroups(allocator);
    var solver = try solveProgram(allocator, &program, .binding_groups, null, null);
    defer solver.deinit();
    const stub_group = program.poly.fn_groups.items[@backingInt(stub_box)];
    const make_group = program.poly.fn_groups.items[@backingInt(make_box)];
    try std.testing.expect(program.poly.schemes.items[stub_group].isGeneric());
    try std.testing.expect(program.poly.schemes.items[make_group].isGeneric());
    const make_fn_ty = program.types.rootContentCompressed(program.fn_tys.items[@backingInt(make_box)]).func;
    const ret_elem = program.types.rootContentCompressed(make_fn_ty.ret).box;
    const elem_fn = program.types.rootContentCompressed(ret_elem).func;
    try std.testing.expect(program.types.rootContentCompressed(elem_fn.callable) == .erased);
}
