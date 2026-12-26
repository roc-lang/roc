//! Promotes loop-carried append-only lists to slack-counted form.
//!
//! This runs after ScalarizeJoins and before ARC. A checked `List.append`
//! re-establishes every list invariant per element: it decodes the
//! seamless-slice tag, proves unique ownership through the refcount word, and
//! compares the grown length against capacity, all to almost always conclude
//! that one element may be stored. Inside a loop that only appends, those
//! facts are stable: ownership cannot change while the loop holds the only
//! reference, and capacity changes only when an append actually grows.
//!
//! The pass threads a fill limit (the length at which unchecked appends must
//! stop) alongside such a list. Entry computes it once as the list's length
//! plus `list_slack_unique`, which answers zero spare for shared or
//! slice-backed lists so their first append takes the checked path and
//! uniquifies. Each matched checked-append call is rewritten to
//!
//! ```text
//! if List.len(list) == limit { list = list_reserve_for_append(list, 1); limit = List.len(list) + list_slack_unique(list) }
//! list = list_append_unsafe(list, elem)
//! ```
//!
//! whose hot path is a compare against a loop-invariant register and the
//! store-plus-length-bump of the unchecked append; the length the append
//! already maintains doubles as the fill cursor, so nothing else is
//! decremented or tracked. Other
//! recognized list operations along the carried chain (range and sublist
//! appends, explicit reserves) are kept as they are, with the limit
//! recomputed after them because they may have grown or cloned the
//! allocation.
//!
//! Helper summaries describe the frozen phase input, so procedure rewrite
//! order cannot change qualification. Each successful parameter rewrite
//! invalidates its flow inventory; subsequent parameters qualify against a
//! fresh scan rather than a stale batched plan.
//!
//! Soundness rests on one invariant: a limit local is only ever consulted for
//! a value it was computed for, and the span from that value's length to the
//! limit under-approximates its true uniquely-owned spare capacity. The analysis works on a proc-wide value
//! flow graph: the carried chain is the forward closure of the loop parameter
//! through plain aliases, recognized operations, and join-parameter writes. A
//! merged carrier receives matching metadata on every definition: tracked
//! inputs forward it, and outside inputs transfer ownership before measuring
//! their own allocation. Chain membership alone does not initialize a merge.
//! A join parameter that some edge assigns directly merges the same way: its
//! parameter writes and its assignments all set one shared pair of metadata
//! locals, where a parameter written on every edge gets metadata parameters.
//! A chain value with any unrecognized use is tainted (something may retain or
//! observe it); a tainted value may end the chain (escape to the loop's
//! result) but must not feed further chain edges, since a later unchecked
//! append through it could write into shared memory. In addition, control-flow
//! use ordering follows pure aliases: a consumption with another live use
//! splits the value, so its outgoing transfers establish fresh metadata instead
//! of forwarding a uniqueness observation made before that split.
//!
//! Element overwrites on a carried list thread an owned flag beside the
//! limit. A flag of one states that the list is the only reference to the
//! items in its window: nothing else holds its allocation, if it has one.
//! Such a list may still be a seamless slice, or hold no allocation at all,
//! because a checked operation that needs no new allocation works on a
//! unique list in place and hands it back (`RocList.makeUnique` keeps a
//! unique slice): a set, a reserve of nothing, a copy of a range onto
//! itself, an append of no items. A flag of zero states nothing. The flag is
//! measured on entry by `list_owned_unique`, which is stricter (one only for
//! a unique non-slice allocation), and re-established by every recognized
//! operation. A set guarded by
//! that flag still costs a branch per element and keeps a checked call in the
//! loop body, which is enough to stop the backend from vectorizing the loop.
//! Once the flag reaches one it never drops back, so a loop whose flags are
//! all one is versioned: its head dispatches on the flags to a nested copy of
//! the body in which every set whose flag is known one runs the unchecked
//! store outright and every back edge that keeps the flags at one returns to
//! the copy. The original body stays as the cold arm for shared entries and
//! for edges that bring in a list of unknown ownership; those re-enter the
//! head, which measures again. Both bodies share the loop's parameter locals,
//! so the dispatch needs no argument copies, and the copy is lexically nested
//! inside the head's body so every jump still targets an enclosing join.
//!
//! Only the loop exists twice. The statements a pass through the body runs
//! after it has decided to leave (those from which no jump back to the head
//! is reachable) are moved out of the body before it is copied, into joins
//! declared at the top of the head's body, around the dispatch
//! (`body_clone.shareLoopExits`). Both versions jump to them, so the code
//! after a loop in the middle of a procedure is emitted once. Such an exit
//! is the body as promoted: a set in it dispatches on its flag and an
//! append in it tests its limit, whichever version of the loop ran, and
//! both versions pass it the flags and limits it reads as the join's
//! parameters.
//! The slack dispatch still counts the appends an exit performs, which
//! only makes it ask for more spare capacity than the copy needs.
//!
//! An update that moves an element out of its slot and back in reaches the
//! same flag through other operations, and the chain follows them. The
//! ownership transfer `list_map_prepare_reuse` returns the list it consumed,
//! so the limit and the flag pass through it. `list_move_out_unsafe` is a
//! read. `list_map_write_unsafe` stores into a slot of the window it was
//! given, which only the sole reference to those items may do, so having run
//! it leaves the flag at one and the limit unchanged. A transfer whose result
//! has a use the pass does not model stays an unmodeled use of its input, so
//! the chain ends there rather than flowing into operations it cannot follow.
//!
//! Such an update asks `list_owned_unique` before choosing between the
//! in-place arm and the copying one. That query is a read of a carried
//! value, and it asks about what the value's flag records, so it is a
//! site like a set: its chain threads the flag, and in the unique-only copy
//! a query whose flag is known one becomes the constant, with the switch on
//! its result reduced to the arm the constant selects. The cold body keeps
//! the query as written. The argument is the one for sets. The flag is
//! consulted only for the value it was computed for: a query on a value
//! that a consuming use can split from another live use is left alone, as
//! is one whose flag was measured inside the copy. An unsplit value has had
//! no second reference made since its flag was established, so a flag of
//! one still states that the value is the only reference to its items.
//!
//! The query itself asks more: it answers zero for a unique seamless slice
//! and for a list that holds no allocation, where the flag is one. The
//! difference cannot matter, because the flag is read only where the window
//! is all that is needed: by the unchecked store of a set
//! (`list_set_in_place_unsafe`, whose ownership assumption is `window`), and
//! by a query that `owned_query_gate.zig` admits. That check computes a
//! per-procedure union-find gate (`ProcGate`) together with a bottom-up
//! call-graph SCC parameter summary (`CalleeSummary`) over direct
//! `assign_call` edges, following every local that may hold the queried
//! value (aliases, join parameters, operation results, pointer stores/loads,
//! dynamic value ops, containers, and callee parameters) and refusing the
//! query when any of them reaches an operation assuming a whole allocation
//! (`LowLevel.listOwnershipAssumption`). A refused query is not a site and
//! is never answered from the flag; the runtime check decides it. ARC
//! applies the same gate before it stamps a query check-free.

const std = @import("std");
const builtins = @import("builtins");
const Allocator = std.mem.Allocator;
const collections = @import("collections");
const core = @import("lir_core");
const layout_mod = @import("layout");
const body_clone = @import("body_clone.zig");
const UseOrder = @import("use_order.zig").UseOrder;
const owned_query_gate = @import("owned_query_gate.zig");

const LIR = core.LIR;
const LirStore = core.LirStore;
const GuardedList = LirStore.GuardedList;
const CFStmtId = LIR.CFStmtId;
const LocalId = LIR.LocalId;
const LowLevelOp = LIR.LowLevel;

/// Allocation failure raised while rewriting append statements.
pub const ResourceError = Allocator.Error;

/// Rewrite qualifying loops in every proc.
pub fn run(store: *LirStore, layouts: *const layout_mod.Store) ResourceError!void {
    var analysis = body_clone.AnalysisScratch.init(store.allocator);
    defer analysis.deinit();
    var callee_summary = try owned_query_gate.CalleeSummary.init(store, store.allocator);
    defer callee_summary.deinit(store.allocator);
    var pass = Pass.init(store.allocator);
    defer pass.deinit();
    pass.attach(store, layouts, &analysis, &callee_summary);
    const proc_count = store.procSpecCount();
    var proc_index: usize = 0;
    while (proc_index < proc_count) : (proc_index += 1) {
        try pass.transformProc(@fromBackingInt(@intCast(proc_index)));
    }
}

/// Rewrite one procedure.
pub fn runProc(store: *LirStore, layouts: *const layout_mod.Store, proc_id: LIR.LirProcSpecId, scratch_allocator: Allocator) ResourceError!void {
    var analysis = body_clone.AnalysisScratch.init(scratch_allocator);
    defer analysis.deinit();
    try runProcWithScratch(store, layouts, proc_id, scratch_allocator, &analysis);
}

/// Rewrite with independent pooled counts for the procedure and its loop body.
pub fn runProcWithScratch(store: *LirStore, layouts: *const layout_mod.Store, proc_id: LIR.LirProcSpecId, scratch_allocator: Allocator, analysis: *body_clone.AnalysisScratch) ResourceError!void {
    var callee_summary = try owned_query_gate.CalleeSummary.init(store, scratch_allocator);
    defer callee_summary.deinit(scratch_allocator);
    var lane = LaneScratch.init(scratch_allocator);
    defer lane.deinit();
    try runProcInLane(store, layouts, proc_id, &lane, analysis, &callee_summary);
}

/// Promotion storage one executor lane retains across procedures; only
/// empty storage survives a procedure.
pub const LaneScratch = struct {
    pass: Pass,

    pub fn init(allocator: Allocator) LaneScratch {
        return .{ .pass = Pass.init(allocator) };
    }

    pub fn deinit(self: *LaneScratch) void {
        self.pass.deinit();
    }
};

/// `runProcWithScratch` with lane-retained promotion storage.
pub fn runProcInLane(
    store: *LirStore,
    layouts: *const layout_mod.Store,
    proc_id: LIR.LirProcSpecId,
    lane: *LaneScratch,
    analysis: *body_clone.AnalysisScratch,
    callee_summary: ?*const owned_query_gate.CalleeSummary,
) ResourceError!void {
    const pass = &lane.pass;
    pass.attach(store, layouts, analysis, callee_summary);
    defer pass.release();
    try pass.transformProc(proc_id);
}

/// One definition of an owned-flag local.
const OwnedSource = union(enum) {
    /// The literal one a rewritten site establishes.
    one,
    /// A `list_owned_unique` measurement of a list the chain did not carry.
    measured,
    /// A copy of, or a parameter write from, another owned-flag local.
    local: LocalId,
};

/// Versioning bookkeeping for one promoted loop.
const LoopVersion = struct {
    /// Owned-flag parameters the loop carries, one per promoted list parameter.
    owned_params: std.ArrayList(LocalId) = .empty,
    /// Every jump into the loop, with the owned values written on that edge.
    edge_values: collections.DenseMap(CFStmtId, std.ArrayList(LocalId)),
    /// An edge's jump could not be located, so the loop keeps its flag form.
    unresolved: bool = false,

    fn deinit(self: *LoopVersion, allocator: Allocator) void {
        self.owned_params.deinit(allocator);
        var values = self.edge_values.valueIterator();
        while (values.next()) |list| list.deinit(allocator);
        self.edge_values.deinit();
    }
};

/// One rewritten checked-append site, kept so a slack-versioned copy of its
/// loop can emit the append unchecked in place of the whole diamond.
const AppendSite = struct {
    target: LocalId,
    list: LocalId,
    elem: LocalId,
    slack_in: LocalId,
    slack_out: LocalId,
    owned_out: ?LocalId,
    /// The site's original continuation.
    next: CFStmtId,
};

/// One promoted list parameter of a loop that may version on slack: its
/// fill limit and how many appends the rest of the loop can perform on it.
/// Entered with `remaining` iterations left, the body runs at most
/// `remaining` passes that end in a back edge and then one pass that leaves
/// the loop or never ends, and each pass runs each append site at most once,
/// so at most `back_appends * remaining + exit_appends` appends follow.
const SlackChain = struct {
    list_param: LocalId,
    limit_param: LocalId,
    /// The chain's append sites in the body.
    sites: u32,
    /// Sites from which the loop's back edge is reachable.
    back_appends: u32,
    /// Sites from which a statement leaving the loop is reachable, or from
    /// which neither that nor the back edge is, so the pass never ends.
    exit_appends: u32,
};

/// Slack-versioning bookkeeping for one promoted loop.
const SlackLoop = struct {
    chains: std.ArrayList(SlackChain) = .empty,
    /// A chain of the loop carries an operation whose effect on the slack a
    /// trip bound cannot account for, so the loop keeps its per-append checks.
    unbounded: bool = false,

    fn deinit(self: *SlackLoop, allocator: Allocator) void {
        self.chains.deinit(allocator);
    }
};

/// How many more iterations a loop can run, read off its counter parameter
/// at the loop head: the counter steps by one each iteration toward `limit`
/// and the loop continues while it has not reached it.
const TripBound = struct {
    counter: LocalId,
    direction: enum { down, up },
    limit: union(enum) { literal: i128, local: LocalId },
};

/// What a helper proc's linear body reduces to.
const ProcKind = enum {
    /// `list_reserve_for_append(arg0, arg1)`.
    reserve,
    /// `list_append_unsafe(arg0, arg1)`.
    append_unsafe,
    /// `list_append_unsafe(list_reserve_for_append(arg0, <literal >= 1>), arg1)`.
    checked_append,
};

/// How one statement uses one chain local.
const EdgeKind = enum {
    /// `target = ref.local source`.
    alias,
    /// A matched checked-append call: `target = append(source, elem)`.
    append_call,
    /// A kept list operation returning the (possibly reallocated) list.
    refresh_op,
    /// A matched range-within append: `target = list_append_range_within(source, start, count)`.
    range_append,
    /// A matched element overwrite: `target = list_set(source, index, elem)`.
    set_op,
    /// `target = list_append_le_bytes(source, value, count)`: an append of
    /// up to one word, which takes a slack-guarded diamond with a spare of
    /// one word and runs its unchecked variant on the hot path.
    le_bytes_append,
    /// A reserve whose spare is a literal of at least one:
    /// `target = list_reserve_for_append(source, spare)` or the exact
    /// `list_reserve`. It is the growth step of an unchecked append written
    /// out in place, and takes the same slack-guarded diamond.
    reserve_op,
    /// `target = list_append_unsafe(source, elem)`: the length it bumps is
    /// the fill cursor, so the limit and the owned flag pass through.
    unsafe_append,
    /// `target = list_map_prepare_reuse(source)`: the same list under the
    /// ownership unit it consumed, so the limit and the owned flag pass
    /// through.
    transfer,
    /// `target = list_map_write_unsafe(source, index, elem)`: a store into a
    /// slot of the list's window, which only the sole reference to its items
    /// may make, so the owned flag comes out one; the capacity is unchanged,
    /// so the limit passes through.
    write_in_place,
    /// `set param := source` with initialize-join-param mode.
    param_write,
};

/// One `target = list_owned_unique(source)` in the procedure: a read that
/// asks what an owned flag records.
const OwnedQuery = struct {
    stmt: CFStmtId,
    source: LocalId,
    target: LocalId,
    /// False when the queried value can be split from another live use, so
    /// a flag computed for it may no longer describe it at the query.
    preserves_metadata: bool = true,
    /// False when some local that may hold the queried value is the list an
    /// operation assuming a whole allocation works on, so an answer of one
    /// from the flag could select code that a unique seamless slice or a
    /// list with no allocation breaks (`owned_query_gate.zig`).
    needs_only_window: bool = true,

    /// Whether a flag of one may answer this query.
    fn answerable(self: OwnedQuery) bool {
        return self.preserves_metadata and self.needs_only_window;
    }
};

/// A query on a carried list that the owned flag `flag` answers: wherever
/// the flag is one, the unique-only copy takes the query's answer as one.
/// The query itself would answer zero there for a unique seamless slice or
/// a list with no allocation, which `OwnedQuery.needs_only_window` makes
/// indistinguishable to every operation the answer can reach.
const AnsweredQuery = struct {
    flag: LocalId,
    target: LocalId,
    /// The query is the only definition of `target`, so every read of it
    /// reads this query's answer.
    sole_definition: bool,
};

/// One forward value edge of the chain graph.
const Edge = struct {
    kind: EdgeKind,
    stmt: CFStmtId,
    source: LocalId,
    target: LocalId,
    /// Classified once for the current candidate, before validating or emitting
    /// metadata. Entry definitions supply a new list rather than chain facts.
    flow: enum { outside, carried, entry } = .outside,
    /// False when this transfer can split a value from another live use.
    preserves_metadata: bool = true,
};

/// Source adjacency is immutable for one scan round. A carrier is enqueued only
/// on discovery, so cycles and reverse-ordered definitions cost one visit per
/// reachable edge, rather than one whole-graph pass per propagation step.
const EdgeIndex = struct {
    heads: collections.DenseMap(LocalId, u32),
    /// Storage for the chains; the live prefix covers the indexed edges.
    next: []collections.OptionalU32,

    fn init(allocator: Allocator, edges: []const Edge) ResourceError!EdgeIndex {
        var self = EdgeIndex{
            .heads = collections.DenseMap(LocalId, u32).init(allocator),
            .next = &.{},
        };
        errdefer self.deinit(allocator);
        try self.rebuild(allocator, edges);
        return self;
    }

    /// Index another edge list, keeping the storage already held.
    fn rebuild(self: *EdgeIndex, allocator: Allocator, edges: []const Edge) ResourceError!void {
        self.heads.clearRetainingCapacity();
        // Every edge index, plus one in its biased form, fits a `u32`.
        _ = try collections.nextBiasedId(edges.len);
        if (self.next.len < edges.len) {
            allocator.free(self.next);
            self.next = &.{};
            self.next = try allocator.alloc(collections.OptionalU32, edges.len);
        }
        for (edges, 0..) |edge, i| {
            const entry = try self.heads.getOrPut(edge.source);
            self.next[i] = if (entry.found_existing) .some(entry.value_ptr.*) else .none;
            entry.value_ptr.* = @intCast(i);
        }
    }

    fn deinit(self: *EdgeIndex, allocator: Allocator) void {
        self.heads.deinit();
        allocator.free(self.next);
    }

    /// Returns the exact edge work, also used by the scaling tests.
    fn closure(self: *const EdgeIndex, allocator: Allocator, edges: []const Edge, root: LocalId, carriers: *collections.DenseMap(LocalId, void)) ResourceError!usize {
        var queue = std.ArrayList(LocalId).empty;
        defer queue.deinit(allocator);
        try carriers.put(root, {});
        try queue.append(allocator, root);
        var cursor: usize = 0;
        var edge_visits: usize = 0;
        while (cursor < queue.items.len) : (cursor += 1) {
            var next = self.heads.get(queue.items[cursor]);
            while (next) |index| : (next = self.next[index].get()) {
                edge_visits += 1;
                const target = edges[index].target;
                const entry = try carriers.getOrPut(target);
                if (!entry.found_existing) {
                    entry.value_ptr.* = {};
                    try queue.append(allocator, target);
                }
            }
        }
        return edge_visits;
    }
};

const Pass = struct {
    store: *LirStore,
    layouts: *const layout_mod.Store,
    allocator: Allocator,
    /// Helper summaries classified on demand for the callees the current
    /// procedure's loops reach. The classifier reads the frozen phase input,
    /// so a task-local memo is exact for every callee it meets.
    classifier: CalleeClassifier,
    /// Definitions of every owned-flag local threaded in the current proc.
    owned_defs: collections.DenseMap(LocalId, std.ArrayList(OwnedSource)),
    /// Set-site dispatch switches of the current proc.
    set_dispatches: collections.DenseMap(CFStmtId, void),
    /// Ownership queries of the current proc that an owned flag answers,
    /// keyed by the query statement.
    answered_queries: collections.DenseMap(CFStmtId, AnsweredQuery),
    /// Ownership transfers of the current proc through which a list entered
    /// a promoted chain. Each is followed by a measurement of the list it
    /// acquires, so it bounds its chain: no later chain flows through it.
    entry_transfers: collections.DenseMap(CFStmtId, void),
    /// Promoted loops of the current proc, keyed by their join statement.
    loop_versions: collections.DenseMap(CFStmtId, LoopVersion),
    /// Rewritten append sites of the current proc, keyed by the join that
    /// replaced the call.
    append_sites: collections.DenseMap(CFStmtId, AppendSite),
    /// Promoted loops of the current proc, keyed by their join statement,
    /// with what slack versioning needs to know about each.
    slack_loops: collections.DenseMap(CFStmtId, SlackLoop),
    /// Scratch of `classifyMetadataTransfers`, kept across the rounds of a
    /// procedure: the alias families' union-find parents, their members
    /// sorted by root, the split families, and a family's consuming
    /// statements with their occurrence counts.
    family_parents: collections.DenseMap(LocalId, LocalId),
    family_members: std.ArrayList(FamilyMember),
    family_split: collections.DenseMap(LocalId, void),
    family_consumes: collections.DenseMap(CFStmtId, void),
    family_occurrences: collections.DenseMap(CFStmtId, usize),
    /// `transformProc`'s per-round scan, its edge index, the procedure's
    /// argument set, the parameters already attempted, and the locals the
    /// rewrites create.
    scan: Scan,
    edge_index: EdgeIndex,
    proc_args: collections.DenseMap(LocalId, void),
    attempted: collections.DenseMap(LocalId, void),
    candidate_carriers: collections.DenseMap(LocalId, void),
    new_locals: std.ArrayList(LocalId) = .empty,
    /// `scanProc`'s work stack, visited statements, open join bodies, and
    /// the stack depth at which each open body ends.
    scan_stack: std.ArrayList(CFStmtId) = .empty,
    scan_visited: collections.DenseMap(CFStmtId, void),
    scan_scopes: std.ArrayList(BodyScope) = .empty,
    scan_active_bodies: collections.DenseMap(LIR.JoinPointId, ?usize),

    analysis: *body_clone.AnalysisScratch,
    callee_summary: ?*const owned_query_gate.CalleeSummary = null,
    proc_gate: ?owned_query_gate.ProcGate = null,

    const BodyScope = struct { id: LIR.JoinPointId, stack_depth: usize };

    /// Empty promotion storage; `attach` names the store a procedure is
    /// rewritten in.
    fn init(allocator: Allocator) Pass {
        return .{
            .store = undefined,
            .analysis = undefined,
            .layouts = undefined,
            .allocator = allocator,
            .classifier = .{
                .store = undefined,
                .allocator = allocator,
                .append_kind = collections.DenseMap(LIR.LirProcSpecId, ?ProcKind).init(allocator),
                .env = collections.DenseMap(LocalId, CalleeClassifier.Abstract).init(allocator),
                .provenance = collections.DenseMap(LocalId, usize).init(allocator),
            },
            .owned_defs = collections.DenseMap(LocalId, std.ArrayList(OwnedSource)).init(allocator),
            .set_dispatches = collections.DenseMap(CFStmtId, void).init(allocator),
            .answered_queries = collections.DenseMap(CFStmtId, AnsweredQuery).init(allocator),
            .entry_transfers = collections.DenseMap(CFStmtId, void).init(allocator),
            .loop_versions = collections.DenseMap(CFStmtId, LoopVersion).init(allocator),
            .append_sites = collections.DenseMap(CFStmtId, AppendSite).init(allocator),
            .slack_loops = collections.DenseMap(CFStmtId, SlackLoop).init(allocator),
            .family_parents = collections.DenseMap(LocalId, LocalId).init(allocator),
            .family_members = .empty,
            .family_split = collections.DenseMap(LocalId, void).init(allocator),
            .family_consumes = collections.DenseMap(CFStmtId, void).init(allocator),
            .family_occurrences = collections.DenseMap(CFStmtId, usize).init(allocator),
            .scan = .{
                .total_uses = collections.DenseMap(LocalId, u32).init(allocator),
                .tracked_uses = collections.DenseMap(LocalId, u32).init(allocator),
                .param_join = collections.DenseMap(LocalId, CFStmtId).init(allocator),
                .literals = collections.DenseMap(LocalId, u64).init(allocator),
                .scalar_aliases = collections.DenseMap(LocalId, LocalId).init(allocator),
                .dirty_targets = collections.DenseMap(LocalId, void).init(allocator),
                .assigned_targets = collections.DenseMap(LocalId, u32).init(allocator),
            },
            .edge_index = .{ .heads = collections.DenseMap(LocalId, u32).init(allocator), .next = &.{} },
            .proc_args = collections.DenseMap(LocalId, void).init(allocator),
            .attempted = collections.DenseMap(LocalId, void).init(allocator),
            .candidate_carriers = collections.DenseMap(LocalId, void).init(allocator),
            .scan_visited = collections.DenseMap(CFStmtId, void).init(allocator),
            .scan_active_bodies = collections.DenseMap(LIR.JoinPointId, ?usize).init(allocator),
        };
    }

    fn attach(self: *Pass, store: *LirStore, layouts: *const layout_mod.Store, analysis: *body_clone.AnalysisScratch, callee_summary: ?*const owned_query_gate.CalleeSummary) void {
        self.store = store;
        self.layouts = layouts;
        self.analysis = analysis;
        self.callee_summary = callee_summary;
        self.classifier.store = store;
    }

    /// Empty every table for the next procedure, keeping capacity: the
    /// helper memo too, since the next procedure may read another store.
    fn release(self: *Pass) void {
        self.resetProcState();
        self.classifier.append_kind.clearRetainingCapacity();
        self.candidate_carriers.clearRetainingCapacity();
        self.family_parents.clearRetainingCapacity();
        self.family_members.clearRetainingCapacity();
        self.family_split.clearRetainingCapacity();
        self.family_consumes.clearRetainingCapacity();
        self.family_occurrences.clearRetainingCapacity();
        self.store = undefined;
        self.layouts = undefined;
        self.analysis = undefined;
        self.callee_summary = null;
        self.classifier.store = undefined;
    }

    fn deinit(self: *Pass) void {
        self.resetProcState();
        self.classifier.append_kind.deinit();
        self.classifier.env.deinit();
        self.classifier.provenance.deinit();
        self.scan.deinit(self.allocator);
        self.edge_index.deinit(self.allocator);
        self.proc_args.deinit();
        self.attempted.deinit();
        self.candidate_carriers.deinit();
        self.new_locals.deinit(self.allocator);
        self.scan_stack.deinit(self.allocator);
        self.scan_visited.deinit();
        self.scan_scopes.deinit(self.allocator);
        self.scan_active_bodies.deinit();
        self.owned_defs.deinit();
        self.set_dispatches.deinit();
        self.answered_queries.deinit();
        self.entry_transfers.deinit();
        self.loop_versions.deinit();
        self.append_sites.deinit();
        self.slack_loops.deinit();
        self.family_parents.deinit();
        self.family_members.deinit(self.allocator);
        self.family_split.deinit();
        self.family_consumes.deinit();
        self.family_occurrences.deinit();
    }

    fn resetProcState(self: *Pass) void {
        const allocator = self.allocator;
        if (self.proc_gate) |*gate| {
            gate.deinit(allocator);
            self.proc_gate = null;
        }
        var defs = self.owned_defs.valueIterator();
        while (defs.next()) |list| list.deinit(allocator);
        self.owned_defs.clearRetainingCapacity();
        self.set_dispatches.clearRetainingCapacity();
        self.answered_queries.clearRetainingCapacity();
        self.entry_transfers.clearRetainingCapacity();
        var versions = self.loop_versions.valueIterator();
        while (versions.next()) |version| version.deinit(allocator);
        self.loop_versions.clearRetainingCapacity();
        self.append_sites.clearRetainingCapacity();
        var slack = self.slack_loops.valueIterator();
        while (slack.next()) |loop| loop.deinit(allocator);
        self.slack_loops.clearRetainingCapacity();
        self.scan.clear();
        self.edge_index.heads.clearRetainingCapacity();
        self.proc_args.clearRetainingCapacity();
        self.attempted.clearRetainingCapacity();
        self.new_locals.clearRetainingCapacity();
    }

    fn slackLoop(self: *Pass, loop_stmt: CFStmtId) ResourceError!*SlackLoop {
        const entry = try self.slack_loops.getOrPut(loop_stmt);
        if (!entry.found_existing) entry.value_ptr.* = .{};
        return entry.value_ptr;
    }

    fn noteOwnedDef(self: *Pass, local: LocalId, source: OwnedSource) ResourceError!void {
        const entry = try self.owned_defs.getOrPut(local);
        if (!entry.found_existing) entry.value_ptr.* = .empty;
        try entry.value_ptr.append(self.allocator, source);
    }

    fn loopVersion(self: *Pass, loop_stmt: CFStmtId) ResourceError!*LoopVersion {
        const entry = try self.loop_versions.getOrPut(loop_stmt);
        if (!entry.found_existing) {
            entry.value_ptr.* = .{ .edge_values = collections.DenseMap(CFStmtId, std.ArrayList(LocalId)).init(self.allocator) };
        }
        return entry.value_ptr;
    }

    // Helper-proc classification

    const CalleeClassifier = struct {
        store: *LirStore,
        allocator: Allocator,
        append_kind: collections.DenseMap(LIR.LirProcSpecId, ?ProcKind),
        /// One helper body's symbolic values and the operation each list
        /// value extends, refilled per classified helper.
        env: collections.DenseMap(LocalId, Abstract),
        provenance: collections.DenseMap(LocalId, usize),

        /// Symbolic value of a local inside a linear helper body.
        const Abstract = union(enum) {
            arg: u32,
            literal: u64,
            /// `list_reserve_for_append(arg0, arg1)`: the spare is forwarded.
            reserve_forward,
            /// `list_reserve_for_append(arg0, <literal >= 1>)`.
            reserve_lit,
            /// `list_append_unsafe(arg0, arg1)`.
            unsafe_of_args,
            /// `list_append_unsafe(<reserve of arg0 with spare >= 1>, arg1)`.
            append_of_reserve,
            other,
        };

        fn classifyProc(self: *CalleeClassifier, proc_id: LIR.LirProcSpecId) ResourceError!?ProcKind {
            if (self.append_kind.get(proc_id)) |cached| return cached;
            // Explicit DFS continuations keep helper depth off the native stack.
            // Pending null cuts a back edge; whole-body rejection then propagates
            // around the cycle and to its callers, independent of proc order.
            const Frame = struct { proc: LIR.LirProcSpecId, current: ?CFStmtId };
            var work = std.ArrayList(Frame).empty;
            defer work.deinit(self.allocator);
            try self.append_kind.put(proc_id, null);
            try work.append(self.allocator, .{ .proc = proc_id, .current = self.store.getProcSpecImmediate(proc_id).body.get() });
            while (work.items.len != 0) {
                const frame = &work.items[work.items.len - 1];
                if (frame.current) |current| {
                    switch (self.store.getCFStmtImmediate(current).*) {
                        inline .assign_ref, .assign_literal, .assign_low_level => |a| frame.current = a.next,
                        .assign_call => |a| {
                            frame.current = a.next;
                            if (!self.append_kind.contains(a.proc)) {
                                try self.append_kind.put(a.proc, null);
                                try work.append(self.allocator, .{ .proc = a.proc, .current = self.store.getProcSpecImmediate(a.proc).body.get() });
                            }
                        },
                        .ret,
                        .init_uninitialized,
                        .assign_call_erased,
                        .assign_packed_erased_fn,
                        .assign_list,
                        .assign_struct,
                        .assign_tag,
                        .store_struct,
                        .store_tag,
                        .set_local,
                        .dyn,
                        .debug,
                        .expect,
                        .expect_err,
                        .runtime_error,
                        .comptime_exhaustiveness_failed,
                        .incref,
                        .decref,
                        .decref_if_initialized,
                        .free,
                        .switch_stmt,
                        .switch_initialized_payload,
                        .str_match,
                        .str_match_set,
                        .join,
                        .jump,
                        .crash,
                        => frame.current = null,
                    }
                } else {
                    const finished = work.pop().?.proc;
                    try self.append_kind.put(finished, try self.classifyProcUncached(finished));
                }
            }
            return self.append_kind.get(proc_id).?;
        }

        fn classifyProcUncached(self: *CalleeClassifier, proc_id: LIR.LirProcSpecId) ResourceError!?ProcKind {
            const proc = self.store.getProcSpec(proc_id);
            if (proc.body == .none or proc.hosted.get() != null or proc.abi != .roc) return null;
            const params = self.store.getLocalSpan(proc.args);
            if (GuardedList.borrowLen(params) != 2) return null;

            const env = &self.env;
            env.clearRetainingCapacity();
            // Every operation must extend the latest list value, which must be
            // returned. Aliases preserve identity, not merely abstract shape.
            const provenance = &self.provenance;
            provenance.clearRetainingCapacity();
            var last_operation: usize = 0;
            try env.put(GuardedList.at(params, 0), .{ .arg = 0 });
            try env.put(GuardedList.at(params, 1), .{ .arg = 1 });

            var current = proc.body.get().?;
            while (true) {
                switch (self.store.getCFStmtImmediate(current).*) {
                    .assign_ref => |assign| {
                        const value: Abstract = switch (assign.op.kind) {
                            .local => env.get(assign.op.source) orelse .other,
                            .discriminant, .field, .tag_payload, .tag_payload_struct, .list_reinterpret, .nominal => .other,
                        };
                        try env.put(assign.target, value);
                        const origin = switch (assign.op.kind) {
                            .local => provenance.get(assign.op.source) orelse 0,
                            .discriminant, .field, .tag_payload, .tag_payload_struct, .list_reinterpret, .nominal => 0,
                        };
                        try provenance.put(assign.target, origin);
                        current = assign.next;
                    },
                    .assign_literal => |assign| {
                        const value: Abstract = switch (assign.value) {
                            .i64_literal => |lit| if (lit.value >= 0) .{ .literal = @intCast(lit.value) } else Abstract.other,
                            .i128_literal => |lit_id| blk_lit: {
                                const lit = self.store.stmtRow(lit_id);
                                break :blk_lit if (std.math.cast(u64, lit.value)) |value| .{ .literal = value } else Abstract.other;
                            },
                            .f64_literal, .f32_literal, .dec_literal, .str_literal, .static_data, .bytes_literal, .proc_ref => .other,
                        };
                        try env.put(assign.target, value);
                        try provenance.put(assign.target, 0);
                        current = assign.next;
                    },
                    .assign_low_level => |assign| {
                        const value = try self.classifyStep(env, assign.op, assign.args, null);
                        if (value == .other) return null;
                        const source = GuardedList.at(self.store.getLocalSpan(assign.args), 0);
                        if ((provenance.get(source) orelse 0) != last_operation) return null;
                        last_operation += 1;
                        try provenance.put(assign.target, last_operation);
                        try env.put(assign.target, value);
                        current = assign.next;
                    },
                    .assign_call => |assign| {
                        const value = try self.classifyStep(env, null, assign.args, assign.proc);
                        if (value == .other) return null;
                        const source = GuardedList.at(self.store.getLocalSpan(assign.args), 0);
                        if ((provenance.get(source) orelse 0) != last_operation) return null;
                        last_operation += 1;
                        try provenance.put(assign.target, last_operation);
                        try env.put(assign.target, value);
                        current = assign.next;
                    },
                    .ret => |ret_stmt| {
                        if ((provenance.get(ret_stmt.value) orelse 0) != last_operation) return null;
                        const value = env.get(ret_stmt.value) orelse return null;
                        return switch (value) {
                            .reserve_forward, .reserve_lit => .reserve,
                            .unsafe_of_args => .append_unsafe,
                            .append_of_reserve => .checked_append,
                            .arg, .literal, .other => null,
                        };
                    },
                    .init_uninitialized,
                    .dyn,
                    .assign_call_erased,
                    .assign_packed_erased_fn,
                    .assign_list,
                    .assign_struct,
                    .assign_tag,
                    .store_struct,
                    .store_tag,
                    .set_local,
                    .debug,
                    .expect,
                    .expect_err,
                    .runtime_error,
                    .comptime_exhaustiveness_failed,
                    .incref,
                    .decref,
                    .decref_if_initialized,
                    .free,
                    .switch_stmt,
                    .switch_initialized_payload,
                    .str_match,
                    .str_match_set,
                    .join,
                    .jump,
                    .crash,
                    => return null,
                }
            }
        }

        /// Abstract outcome of one call or low-level step of a helper body.
        fn classifyStep(
            self: *CalleeClassifier,
            env: *collections.DenseMap(LocalId, Abstract),
            op: ?LowLevelOp,
            args_span: LIR.LocalSpan,
            callee: ?LIR.LirProcSpecId,
        ) ResourceError!Abstract {
            const args = self.store.getLocalSpan(args_span);
            if (GuardedList.borrowLen(args) != 2) return .other;
            const a0 = env.get(GuardedList.at(args, 0)) orelse return .other;
            const a1 = env.get(GuardedList.at(args, 1)) orelse return .other;

            const step: enum { reserve, append_unsafe, checked_append, other } = blk: {
                if (op) |low_level| {
                    // An exact `list_reserve` is an explicit request, not the
                    // growth step of an append, so it never forms one.
                    if (low_level == .list_reserve_for_append) break :blk .reserve;
                    if (low_level == .list_append_unsafe) break :blk .append_unsafe;
                    break :blk .other;
                }
                const kind = self.append_kind.get(callee.?).? orelse break :blk .other;
                break :blk switch (kind) {
                    .reserve => .reserve,
                    .append_unsafe => .append_unsafe,
                    .checked_append => .checked_append,
                };
            };

            return switch (step) {
                .reserve => switch (a0) {
                    .arg => |n| blk: {
                        if (n != 0) break :blk .other;
                        break :blk switch (a1) {
                            .literal => |k| if (k >= 1) Abstract.reserve_lit else .other,
                            .arg => |m| if (m == 1) Abstract.reserve_forward else .other,
                            .reserve_forward, .reserve_lit, .unsafe_of_args, .append_of_reserve, .other => .other,
                        };
                    },
                    .literal, .reserve_forward, .reserve_lit, .unsafe_of_args, .append_of_reserve, .other => .other,
                },
                .append_unsafe => switch (a0) {
                    // The spare must be a known positive literal by the time the
                    // unsafe append consumes the reserved list; a still-forwarded
                    // spare could be zero at runtime.
                    .reserve_lit => switch (a1) {
                        .arg => |n| if (n == 1) Abstract.append_of_reserve else .other,
                        .literal, .reserve_forward, .reserve_lit, .unsafe_of_args, .append_of_reserve, .other => .other,
                    },
                    .arg => |n| blk: {
                        if (n != 0) break :blk .other;
                        break :blk switch (a1) {
                            .arg => |m| if (m == 1) Abstract.unsafe_of_args else .other,
                            .literal, .reserve_forward, .reserve_lit, .unsafe_of_args, .append_of_reserve, .other => .other,
                        };
                    },
                    .literal, .reserve_forward, .unsafe_of_args, .append_of_reserve, .other => .other,
                },
                .checked_append => switch (a0) {
                    .arg => |n| if (n == 0 and a1 == .arg and a1.arg == 1) Abstract.append_of_reserve else .other,
                    .literal, .reserve_forward, .reserve_lit, .unsafe_of_args, .append_of_reserve, .other => .other,
                },
                .other => .other,
            };
        }
    };

    // Proc scan: flow edges, use accounting, joins

    const JoinInfo = struct {
        stmt: CFStmtId,
        has_back_edge: bool,
    };

    const Scan = struct {
        /// Forward value edges of every potentially chain-relevant statement.
        edges: std.ArrayList(Edge) = .empty,
        /// Every `list_owned_unique` read of a list local.
        queries: std.ArrayList(OwnedQuery) = .empty,
        /// Per-local counts of total operand uses and of uses this pass
        /// understands. A carrier with untracked uses is tainted.
        total_uses: collections.DenseMap(LocalId, u32),
        tracked_uses: collections.DenseMap(LocalId, u32),
        /// Owning join statement of every join parameter.
        param_join: collections.DenseMap(LocalId, CFStmtId),
        /// Non-negative integer literals and the scalar aliases that carry
        /// them, so a reserve's spare can be read at its site.
        literals: collections.DenseMap(LocalId, u64),
        scalar_aliases: collections.DenseMap(LocalId, LocalId),
        joins: std.ArrayList(JoinInfo) = .empty,
        max_join_id: u32 = 0,
        /// Exact structural work for regression tests, independent of wall time.
        statement_visits: usize = 0,
        jump_visits: usize = 0,
        /// Locals written by `set_local` in any mode other than
        /// initialize-join-param; a chain parameter in this set has writes the
        /// analysis does not model.
        dirty_targets: collections.DenseMap(LocalId, void),
        /// Direct-assignment definition counts per local. A join parameter
        /// initialized this way on some edge has no place to receive a slack
        /// write there, so it merges its metadata the way a value defined
        /// by more than one statement does: branches can assign the same
        /// result local and converge without a join parameter, and every
        /// such definition writes the value's one shared slack local.
        assigned_targets: collections.DenseMap(LocalId, u32),

        /// Empty the scan for another pass over the procedure, keeping its
        /// storage.
        fn clear(self: *Scan) void {
            self.edges.clearRetainingCapacity();
            self.queries.clearRetainingCapacity();
            self.total_uses.clearRetainingCapacity();
            self.tracked_uses.clearRetainingCapacity();
            self.param_join.clearRetainingCapacity();
            self.literals.clearRetainingCapacity();
            self.scalar_aliases.clearRetainingCapacity();
            self.joins.clearRetainingCapacity();
            self.max_join_id = 0;
            self.statement_visits = 0;
            self.jump_visits = 0;
            self.dirty_targets.clearRetainingCapacity();
            self.assigned_targets.clearRetainingCapacity();
        }

        /// The literal a scalar operand carries, read through aliases. Only
        /// locals with exactly one plain definition count: a join parameter
        /// or a local a set-local writes may hold other values on other
        /// paths.
        fn literalOf(self: *const Scan, local: LocalId) ?u64 {
            var cursor = local;
            var hops: u32 = 0;
            while (hops < 16) : (hops += 1) {
                if ((self.assigned_targets.get(cursor) orelse 0) != 1) return null;
                if (self.param_join.contains(cursor) or self.dirty_targets.contains(cursor)) return null;
                if (self.literals.get(cursor)) |value| return value;
                cursor = self.scalar_aliases.get(cursor) orelse return null;
            }
            return null;
        }

        fn deinit(self: *Scan, allocator: Allocator) void {
            self.edges.deinit(allocator);
            self.queries.deinit(allocator);
            self.total_uses.deinit();
            self.tracked_uses.deinit();
            self.param_join.deinit();
            self.literals.deinit();
            self.scalar_aliases.deinit();
            self.joins.deinit(allocator);
            self.dirty_targets.deinit();
            self.assigned_targets.deinit();
        }
    };

    fn bumpUse(map: *collections.DenseMap(LocalId, u32), local: LocalId) ResourceError!void {
        const entry = try map.getOrPut(local);
        if (!entry.found_existing) entry.value_ptr.* = 0;
        entry.value_ptr.* += 1;
    }

    fn noteUse(scan: *Scan, local: LocalId, tracked: bool) ResourceError!void {
        try bumpUse(&scan.total_uses, local);
        if (tracked) try bumpUse(&scan.tracked_uses, local);
    }

    /// Whether a local's layout is a list; only list locals join the chain.
    fn isListLocal(self: *Pass, local: LocalId) bool {
        return self.layouts.getLayout(self.store.getLocal(local).layout_idx).tag == .list;
    }

    fn scanProc(self: *Pass, body: CFStmtId, scan: *Scan) ResourceError!void {
        const allocator = self.allocator;
        const stack = &self.scan_stack;
        const visited = &self.scan_visited;
        const scopes = &self.scan_scopes;
        const active_bodies = &self.scan_active_bodies;
        stack.clearRetainingCapacity();
        visited.clearRetainingCapacity();
        scopes.clearRetainingCapacity();
        active_bodies.clearRetainingCapacity();
        defer {
            stack.clearRetainingCapacity();
            visited.clearRetainingCapacity();
            scopes.clearRetainingCapacity();
            active_bodies.clearRetainingCapacity();
        }
        try stack.append(allocator, body);
        while (stack.items.len > 0) {
            while (scopes.items.len > 0 and scopes.items[scopes.items.len - 1].stack_depth == stack.items.len) {
                const scope = scopes.pop().?;
                active_bodies.getPtr(scope.id).?.* = null;
            }
            const current = stack.pop().?;
            if (visited.contains(current)) continue;
            try visited.put(current, {});
            scan.statement_visits += 1;
            const stmt = self.store.getCFStmt(current);
            switch (stmt) {
                .assign_ref => |assign| {
                    try bumpUse(&scan.assigned_targets, assign.target);
                    switch (assign.op.kind) {
                        .local => {
                            if (self.isListLocal(assign.op.source) and self.isListLocal(assign.target)) {
                                try scan.edges.append(allocator, .{ .kind = .alias, .stmt = current, .source = assign.op.source, .target = assign.target });
                                try noteUse(scan, assign.op.source, true);
                            } else {
                                if (!self.isListLocal(assign.op.source) and !self.isListLocal(assign.target)) try scan.scalar_aliases.put(assign.target, assign.op.source);
                                try noteUse(scan, assign.op.source, false);
                            }
                        },
                        inline .discriminant, .field, .tag_payload, .tag_payload_struct => try noteUse(scan, assign.op.source, false),
                        inline .list_reinterpret, .nominal => try noteUse(scan, assign.op.source, false),
                    }
                    try stack.append(allocator, assign.next);
                },
                .assign_call => |assign| {
                    try bumpUse(&scan.assigned_targets, assign.target);
                    const args = self.store.getLocalSpan(assign.args);
                    const arg_count = GuardedList.borrowLen(args);
                    var matched = false;
                    if (arg_count == 2 and self.isListLocal(GuardedList.at(args, 0)) and self.isListLocal(assign.target) and !self.isListLocal(GuardedList.at(args, 1))) {
                        if ((try self.classifier.classifyProc(assign.proc)) == ProcKind.checked_append) {
                            matched = true;
                            try scan.edges.append(allocator, .{
                                .kind = .append_call,
                                .stmt = current,
                                .source = GuardedList.at(args, 0),
                                .target = assign.target,
                            });
                        }
                    }
                    for (0..arg_count) |i| {
                        const arg = GuardedList.at(args, i);
                        // The list argument of a matched append is tracked;
                        // its element argument is an ordinary consumed value
                        // that the rewrite passes through unchanged, so it is
                        // tracked for the element local too.
                        try noteUse(scan, arg, matched);
                    }
                    try stack.append(allocator, assign.next);
                },
                .assign_low_level => |assign| {
                    try bumpUse(&scan.assigned_targets, assign.target);
                    const args = self.store.getLocalSpan(assign.args);
                    const arg_count = GuardedList.borrowLen(args);
                    const list_arg0 = arg_count > 0 and self.isListLocal(GuardedList.at(args, 0));
                    const rebinds = assign.op == .list_reserve or assign.op == .list_reserve_for_append or assign.op == .list_append_unsafe or assign.op == .list_append_range_within or assign.op == .list_copy_range_within or assign.op == .list_append_sublist or assign.op == .list_append_le_bytes or assign.op == .list_set or assign.op == .list_clear;
                    // A transfer through which a list entered a promoted
                    // chain stays the unmodeled use that bounds that chain.
                    const transfers = assign.op == .list_map_prepare_reuse and !self.entry_transfers.contains(current);
                    const writes_in_place = assign.op == .list_map_write_unsafe;
                    const read_ok = assign.op == .list_len or assign.op == .list_get_unsafe or assign.op == .list_move_out_unsafe or assign.op == .list_slack_unique or assign.op == .list_owned_unique or assign.op == .list_prefetch;
                    if (assign.op == .list_owned_unique and list_arg0) {
                        try scan.queries.append(allocator, .{ .stmt = current, .source = GuardedList.at(args, 0), .target = assign.target });
                    }
                    if ((transfers or writes_in_place) and list_arg0 and self.isListLocal(assign.target)) {
                        // Neither depends on the element size: both hand on
                        // the allocation they were given.
                        try scan.edges.append(allocator, .{
                            .kind = if (transfers) .transfer else .write_in_place,
                            .stmt = current,
                            .source = GuardedList.at(args, 0),
                            .target = assign.target,
                        });
                    } else if (rebinds and list_arg0 and self.isListLocal(assign.target)) {
                        // Range-within appends promote to a slack-guarded
                        // diamond of their own; zero-sized elements have no
                        // bytes to copy, so they keep the checked call.
                        const elem_size = self.layouts.builtinListAbi(self.store.getLocal(assign.target).layout_idx).elem_size;
                        const kind: EdgeKind = if (elem_size == 0)
                            .refresh_op
                        else if (assign.op == .list_append_range_within)
                            .range_append
                        else if (assign.op == .list_set)
                            .set_op
                        else if (assign.op == .list_append_le_bytes)
                            .le_bytes_append
                        else if (assign.op == .list_reserve_for_append or assign.op == .list_reserve)
                            .reserve_op
                        else if (assign.op == .list_append_unsafe)
                            .unsafe_append
                        else
                            .refresh_op;
                        try scan.edges.append(allocator, .{
                            .kind = kind,
                            .stmt = current,
                            .source = GuardedList.at(args, 0),
                            .target = assign.target,
                        });
                    }
                    for (0..arg_count) |i| {
                        const arg = GuardedList.at(args, i);
                        // The first argument of the recognized operations is a
                        // modeled use; any list appearing in another operand
                        // position (a source list to copy from, say) is a
                        // borrow the chain analysis treats as foreign.
                        const tracked = (i == 0 and list_arg0 and (rebinds or transfers or writes_in_place or read_ok)) or
                            (i > 0 and !self.isListLocal(arg));
                        try noteUse(scan, arg, tracked);
                    }
                    try stack.append(allocator, assign.next);
                },
                .set_local => |assign| {
                    if (assign.mode == .initialize_join_param and self.isListLocal(assign.value) and self.isListLocal(assign.target)) {
                        try scan.edges.append(allocator, .{ .kind = .param_write, .stmt = current, .source = assign.value, .target = assign.target });
                        try noteUse(scan, assign.value, true);
                    } else {
                        try noteUse(scan, assign.value, false);
                        try scan.dirty_targets.put(assign.target, {});
                    }
                    try stack.append(allocator, assign.next);
                },
                .ret => |ret_stmt| {
                    // Returning ends the chain; the slack local dies with the
                    // frame.
                    try noteUse(scan, ret_stmt.value, true);
                },
                .join => |join| {
                    const index = scan.joins.items.len;
                    try scan.joins.append(allocator, .{ .stmt = current, .has_back_edge = false });
                    scan.max_join_id = @max(scan.max_join_id, @backingInt(join.id) + 1);
                    const params = self.store.getLocalSpan(join.params);
                    for (0..GuardedList.borrowLen(params)) |i| {
                        try scan.param_join.put(GuardedList.at(params, i), current);
                    }
                    // Visit the body first: a continuation shared with the
                    // remainder must count as a back edge if the body reaches
                    // it. Lexical jump targets cannot enter a sibling's join.
                    try stack.append(allocator, join.remainder);
                    try scopes.append(allocator, .{ .id = join.id, .stack_depth = stack.items.len });
                    try active_bodies.put(join.id, index);
                    try stack.append(allocator, join.body);
                },
                .switch_stmt => |s| {
                    try noteUse(scan, s.cond, false);
                    try body_clone.appendSuccessorsInOrder(self.store, stack, current, allocator, .{ .switch_edges = .arms_first });
                },
                .switch_initialized_payload => |s| {
                    try noteUse(scan, s.cond, false);
                    try body_clone.appendSuccessorsInOrder(self.store, stack, current, allocator, .{ .switch_edges = .arms_first });
                },
                .jump => |jump| {
                    scan.jump_visits += 1;
                    if (active_bodies.get(jump.target)) |active| {
                        if (active) |index| scan.joins.items[index].has_back_edge = true;
                    }
                },
                .assign_literal => |assign| {
                    try bumpUse(&scan.assigned_targets, assign.target);
                    const literal: ?u64 = switch (assign.value) {
                        .i64_literal => |lit| if (lit.value >= 0) @intCast(lit.value) else null,
                        .i128_literal => |lit_id| blk_lit: {
                            const lit = self.store.stmtRow(lit_id);
                            break :blk_lit std.math.cast(u64, lit.value);
                        },
                        .f64_literal, .f32_literal, .dec_literal, .str_literal, .static_data, .bytes_literal, .proc_ref => null,
                    };
                    if (literal) |value| try scan.literals.put(assign.target, value);
                    try stack.append(allocator, assign.next);
                },
                .init_uninitialized,
                .assign_call_erased,
                .assign_packed_erased_fn,
                .assign_list,
                .assign_struct,
                .assign_tag,
                .dyn,
                .store_struct,
                .store_tag,
                .debug,
                .expect,
                .expect_err,
                .runtime_error,
                .comptime_exhaustiveness_failed,
                .incref,
                .decref,
                .decref_if_initialized,
                .free,
                .crash,
                .str_match,
                .str_match_set,
                => {
                    if (body_clone.definedTarget(stmt)) |target| try bumpUse(&scan.assigned_targets, target);
                    try body_clone.tryForEachStmtRead(self.store, stmt, scan, noteUntrackedUse);
                    try body_clone.appendSuccessorsInOrder(self.store, stack, current, allocator, .{ .switch_edges = .arms_first });
                },
            }
        }
        dropUnmodeledTransfers(scan);
        if (scan.queries.items.len > 0) {
            if (self.proc_gate == null) {
                self.proc_gate = try owned_query_gate.ProcGate.init(allocator, allocator, self.store, body, self.callee_summary);
            }
            const gate = &self.proc_gate.?;
            for (scan.queries.items) |*query| {
                query.needs_only_window = gate.needsOnlyWindow(query.source);
            }
        }
    }

    /// An ownership transfer joins the chain graph only when every use of
    /// its result is modeled. Otherwise it is an unmodeled use of its input:
    /// the chain may end at the input, and nothing flows through the transfer
    /// into operations the analysis could not follow to their end. Dropping a
    /// transfer makes its input's use unmodeled, which can in turn unmodel a
    /// transfer that produced the input, so this runs to a fixpoint.
    fn dropUnmodeledTransfers(scan: *Scan) void {
        var dropping = true;
        while (dropping) {
            dropping = false;
            var kept: usize = 0;
            for (scan.edges.items) |edge| {
                if (edge.kind == .transfer and
                    (scan.total_uses.get(edge.target) orelse 0) != (scan.tracked_uses.get(edge.target) orelse 0))
                {
                    scan.tracked_uses.getPtr(edge.source).?.* -= 1;
                    dropping = true;
                    continue;
                }
                scan.edges.items[kept] = edge;
                kept += 1;
            }
            scan.edges.shrinkRetainingCapacity(kept);
        }
    }

    /// An operand read the chain analysis does not model.
    fn noteUntrackedUse(scan: *Scan, local: LocalId) ResourceError!void {
        return noteUse(scan, local, false);
    }

    /// Alias families describe one logical list value. A join write or a
    /// merged definition starts a new family; an operation result also starts
    /// a new value even when its allocation can be reused at runtime.
    ///
    /// Metadata can cross a consuming use only if that family has no other
    /// live use. Otherwise every transfer out of the family re-establishes
    /// metadata after acquiring its own unit. Looking through aliases is
    /// essential: an old view can outlive a redefinition of its source.
    fn classifyMetadataTransfers(self: *Pass, scan: *Scan, proc_id: LIR.LirProcSpecId) ResourceError!void {
        const allocator = self.allocator;
        const parents = &self.family_parents;
        parents.clearRetainingCapacity();
        for (scan.edges.items) |edge| {
            if (!parents.contains(edge.source)) try parents.put(edge.source, edge.source);
            if (!parents.contains(edge.target)) try parents.put(edge.target, edge.target);
        }
        for (scan.queries.items) |query| {
            if (!parents.contains(query.source)) try parents.put(query.source, query.source);
        }
        const Family = struct {
            fn root(map: *collections.DenseMap(LocalId, LocalId), local: LocalId) LocalId {
                var result = local;
                while (map.get(result).? != result) result = map.get(result).?;
                var cursor = local;
                while (cursor != result) {
                    const next = map.get(cursor).?;
                    map.getPtr(cursor).?.* = result;
                    cursor = next;
                }
                return result;
            }
        };
        for (scan.edges.items) |edge| {
            if (edge.kind != .alias or scan.param_join.contains(edge.target) or
                (scan.assigned_targets.get(edge.target) orelse 0) != 1) continue;
            const source = Family.root(parents, edge.source);
            const target = Family.root(parents, edge.target);
            parents.getPtr(target).?.* = source;
        }
        // Resolve before iterating so path compression cannot invalidate
        // keys; the members of a family are then contiguous once sorted by
        // root.
        const members_by_root = &self.family_members;
        members_by_root.clearRetainingCapacity();
        var locals = parents.keyIterator();
        while (locals.next()) |local| {
            try members_by_root.append(allocator, .{ .root = Family.root(parents, local.*), .local = local.* });
        }
        std.mem.sortUnstable(FamilyMember, members_by_root.items, {}, FamilyMember.lessThan);
        var order = try UseOrder.initFromStore(allocator, self.store, proc_id);
        defer order.deinit();
        const split = &self.family_split;
        split.clearRetainingCapacity();
        const consumes = &self.family_consumes;
        const occurrences = &self.family_occurrences;
        var group_start: usize = 0;
        while (group_start < members_by_root.items.len) {
            var group_end = group_start + 1;
            while (group_end < members_by_root.items.len and members_by_root.items[group_end].root == members_by_root.items[group_start].root) group_end += 1;
            const group_root = members_by_root.items[group_start].root;
            const group_members = members_by_root.items[group_start..group_end];
            group_start = group_end;
            consumes.clearRetainingCapacity();
            occurrences.clearRetainingCapacity();
            for (group_members) |member_entry| {
                const member = member_entry.local;
                for (order.topology.reads_of.row(member)) |raw| {
                    const stmt_id: CFStmtId = @fromBackingInt(@intCast(raw));
                    const stmt = self.store.getCFStmtImmediate(stmt_id);
                    // A transparent alias names the same value; account for
                    // its actual uses, including ones after its source dies.
                    if (stmt.* == .assign_ref and stmt.assign_ref.op.kind == .local and
                        parents.contains(stmt.assign_ref.target) and
                        Family.root(parents, stmt.assign_ref.target) == group_root) continue;
                    const occurrence = try occurrences.getOrPut(stmt_id);
                    if (!occurrence.found_existing) occurrence.value_ptr.* = 0;
                    occurrence.value_ptr.* += 1;
                    if (stmt.* == .assign_low_level) {
                        const op = stmt.assign_low_level.op;
                        if (op == .list_len or op == .list_get_unsafe or op == .list_move_out_unsafe or op == .list_prefetch or
                            op == .list_slack_unique or op == .list_owned_unique) continue;
                    }
                    try consumes.put(stmt_id, {});
                }
            }
            var shared = false;
            var consume_it = consumes.keyIterator();
            while (consume_it.next()) |stmt| {
                if (occurrences.get(stmt.*).? > 1) {
                    shared = true;
                    break;
                }
            }
            // Group by member so the backward reachability marks are built
            // once per local, then reused for all its consumption queries.
            // A jump that leaves a member in place hands its list to the
            // next round, whose uses follow this round's consume. A consume
            // that writes a member hands the list on to it: the member's
            // reads from there are uses of what was handed on, and the value
            // it held before ends at the write.
            outer: for (group_members) |member_entry| {
                if (shared) break;
                consume_it = consumes.keyIterator();
                while (consume_it.next()) |stmt| {
                    if (try order.operandUsedAfter(@backingInt(stmt.*), member_entry.local)) {
                        shared = true;
                        break :outer;
                    }
                }
            }
            if (shared) try split.put(group_root, {});
        }
        for (scan.edges.items) |*edge| {
            const root = Family.root(parents, edge.source);
            const same_value_alias = edge.kind == .alias and Family.root(parents, edge.target) == root;
            edge.preserves_metadata = same_value_alias or !split.contains(root);
        }
        for (scan.queries.items) |*query| {
            query.preserves_metadata = !split.contains(Family.root(parents, query.source));
        }
    }

    const FamilyMember = struct {
        root: LocalId,
        local: LocalId,

        fn lessThan(_: void, a: FamilyMember, b: FamilyMember) bool {
            if (a.root != b.root) return @backingInt(a.root) < @backingInt(b.root);
            return @backingInt(a.local) < @backingInt(b.local);
        }
    };

    // Per-parameter qualification and rewrite

    fn transformProc(self: *Pass, proc_id: LIR.LirProcSpecId) ResourceError!void {
        const proc = self.store.getProcSpecImmediate(proc_id);
        if (proc.body == .none or proc.hosted.get() != null) return;
        const allocator = self.allocator;
        self.resetProcState();

        const proc_args = &self.proc_args;
        {
            const args = self.store.getLocalSpan(proc.args);
            for (0..GuardedList.borrowLen(args)) |i| try proc_args.put(GuardedList.at(args, i), {});
        }

        const new_locals = &self.new_locals;
        // A promotion rewrites statements the scan indexed, so each round
        // works from a fresh scan and promotes at most one parameter;
        // already-promoted parameters are skipped by identity on later
        // rounds.
        const attempted = &self.attempted;

        var max_join_id: u32 = 0;
        var promoting = true;
        // The scan and its index are emptied and refilled per round rather
        // than remade: a procedure may promote hundreds of parameters, and
        // on an arena every round's fresh tables would stay allocated.
        const scan = &self.scan;
        const edge_index = &self.edge_index;
        while (promoting) {
            promoting = false;
            scan.clear();
            try self.scanProc(self.store.getProcSpecImmediate(proc_id).body.get().?, scan);
            max_join_id = @max(max_join_id, scan.max_join_id);
            if (scan.edges.items.len == 0) break;
            try edge_index.rebuild(allocator, scan.edges.items);
            // Metadata lifetime analysis cannot enable a rewrite when no
            // remaining list parameter reaches any operation we can promote.
            // This is an exact necessary condition over the scan's edges.
            self.candidate_carriers.clearRetainingCapacity();
            for (scan.joins.items) |info| {
                if (!info.has_back_edge) continue;
                const params = self.store.getLocalSpan(self.store.getCFStmtImmediate(info.stmt).join.params);
                for (0..GuardedList.borrowLen(params)) |index| {
                    const param = GuardedList.at(params, index);
                    if (!self.isListLocal(param) or attempted.contains(param) or self.candidate_carriers.contains(param)) continue;
                    _ = try edge_index.closure(allocator, scan.edges.items, param, &self.candidate_carriers);
                }
            }
            const has_candidate = candidate: {
                for (scan.edges.items) |edge| {
                    if (!self.candidate_carriers.contains(edge.source)) continue;
                    switch (edge.kind) {
                        .append_call, .range_append, .le_bytes_append, .reserve_op, .set_op => break :candidate true,
                        .param_write, .alias, .refresh_op, .unsafe_append, .transfer, .write_in_place => {},
                    }
                }
                for (scan.queries.items) |query| {
                    if (self.candidate_carriers.contains(query.source)) break :candidate true;
                }
                break :candidate false;
            };
            if (!has_candidate) break;
            var metadata_classified = false;
            outer: for (scan.joins.items) |info| {
                if (!info.has_back_edge) continue;
                const join = self.store.getCFStmtImmediate(info.stmt).join;
                const params = self.store.getLocalSpan(join.params);
                const param_count = GuardedList.borrowLen(params);
                var position: usize = 0;
                while (position < param_count) : (position += 1) {
                    const param = GuardedList.at(params, position);
                    if (!self.isListLocal(param)) continue;
                    if (attempted.contains(param)) continue;
                    try attempted.put(param, {});
                    if (try self.promoteParam(scan, edge_index, proc_args, proc_id, &metadata_classified, info.stmt, param, &max_join_id, new_locals)) {
                        if (self.proc_gate) |*gate| {
                            gate.deinit(allocator);
                            self.proc_gate = null;
                        }
                        promoting = true;
                        break :outer;
                    }
                }
            }
        }

        try self.versionLoops(self.store.getProcSpecImmediate(proc_id).body.get().?, &max_join_id, new_locals);
        try self.versionSlackLoops(self.store.getProcSpecImmediate(proc_id).body.get().?, &max_join_id, new_locals);

        if (new_locals.items.len > 0) {
            const spec = self.store.getProcSpecImmediate(proc_id);
            const frame = self.store.getLocalSpan(spec.frame_locals);
            var combined = std.ArrayList(LocalId).empty;
            defer combined.deinit(allocator);
            for (0..GuardedList.borrowLen(frame)) |i| try combined.append(allocator, GuardedList.at(frame, i));
            try combined.appendSlice(allocator, new_locals.items);
            const frame_span = try self.store.addLocalSpan(combined.items);
            self.store.getProcSpecPtr(proc_id).frame_locals = frame_span;
        }
    }

    fn promoteParam(
        self: *Pass,
        scan: *Scan,
        edge_index: *const EdgeIndex,
        proc_args: *collections.DenseMap(LocalId, void),
        proc_id: LIR.LirProcSpecId,
        metadata_classified: *bool,
        loop_stmt: CFStmtId,
        list_param: LocalId,
        max_join_id: *u32,
        new_locals: *std.ArrayList(LocalId),
    ) ResourceError!bool {
        const allocator = self.allocator;

        // Forward closure of the loop parameter over the chain edges.
        var carriers = collections.DenseMap(LocalId, void).init(allocator);
        defer carriers.deinit();
        _ = try edge_index.closure(allocator, scan.edges.items, list_param, &carriers);

        var rewrite_site_count: u32 = 0;
        var threads_owned = false;
        var chain_params = collections.DenseMap(LocalId, CFStmtId).init(allocator);
        defer chain_params.deinit();
        try chain_params.put(list_param, loop_stmt);
        var merged_params = collections.DenseMap(LocalId, CFStmtId).init(allocator);
        defer merged_params.deinit();

        // A reserve is a growth step only when its spare is a known positive
        // literal; any other spare keeps the checked call and re-measures.
        for (scan.edges.items) |*edge| {
            if (edge.kind != .reserve_op) continue;
            const args = self.store.getLocalSpan(self.store.getCFStmtImmediate(edge.stmt).assign_low_level.args);
            if ((scan.literalOf(GuardedList.at(args, 1)) orelse 0) == 0) edge.kind = .refresh_op;
        }

        for (scan.edges.items) |*edge| {
            edge.flow = if (!carriers.contains(edge.target)) .outside else if (carriers.contains(edge.source) and edge.preserves_metadata) .carried else .entry;
            if (edge.flow != .outside and edge.kind == .param_write) {
                const owner = scan.param_join.get(edge.target) orelse return false;
                // A parameter that some edge assigns directly cannot take
                // its metadata through parameter writes alone. It is a
                // merged carrier instead: each of its definitions, write or
                // assignment, sets the shared metadata locals beside it.
                // The promoted loop's own parameter must be a parameter in
                // full, since versioning dispatches on its flag.
                if (edge.target != list_param and scan.assigned_targets.contains(edge.target)) {
                    try merged_params.put(edge.target, owner);
                } else {
                    try chain_params.put(edge.target, owner);
                }
            }
            if (edge.flow != .carried) continue;
            switch (edge.kind) {
                .append_call, .range_append, .le_bytes_append, .reserve_op => rewrite_site_count += 1,
                .set_op => {
                    rewrite_site_count += 1;
                    threads_owned = true;
                },
                .param_write, .alias, .refresh_op, .unsafe_append, .transfer, .write_in_place => {},
            }
        }
        // A query on a carried value is a site too: the owned flag threaded
        // for it answers the query wherever the flag is known to be one.
        for (scan.queries.items) |query| {
            if (!carriers.contains(query.source) or !query.answerable()) continue;
            rewrite_site_count += 1;
            threads_owned = true;
        }
        if (rewrite_site_count == 0) return false;

        // A chain parameter that is also a procedure argument (the loop of a
        // tail-recursive procedure) is entered by jumps that write nothing:
        // the argument already holds the incoming list. Each such entry gets
        // a measurement of the argument in front of its jump.
        var argument_entries = std.ArrayList(ArgumentEntry).empty;
        defer argument_entries.deinit(allocator);
        {
            const proc_body = self.store.getProcSpecImmediate(proc_id).body.get().?;
            var it = chain_params.iterator();
            while (it.next()) |entry| {
                if (!proc_args.contains(entry.key_ptr.*)) continue;
                if (!try self.planArgumentEntries(scan, &carriers, proc_body, entry.value_ptr.*, entry.key_ptr.*, &argument_entries)) return false;
            }
        }

        // Chain parameters must not be conditionally initialized: that
        // machinery names whole locals and is not modeled here.
        for ([_]*collections.DenseMap(LocalId, CFStmtId){ &chain_params, &merged_params }) |params| {
            var it = params.valueIterator();
            while (it.next()) |owner| {
                const join = self.store.getCFStmtImmediate(owner.*).join;
                const maybe = self.store.getLocalSpan(self.store.stmtRowOrDefault(join.extra).maybe_uninitialized_params);
                for (0..GuardedList.borrowLen(maybe)) |i| {
                    if (carriers.contains(GuardedList.at(maybe, i))) return false;
                }
            }
        }
        // A merged parameter is written only by modeled definitions, and is
        // never the list a procedure was called with.
        {
            var it = merged_params.keyIterator();
            while (it.next()) |param| {
                if (scan.dirty_targets.contains(param.*)) return false;
                if (proc_args.contains(param.*)) return false;
            }
        }

        // A chain parameter's non-carrier writes are entry edges: the wiring
        // in `apply` measures the incoming list's slack fresh at each one, so
        // a foreign value never runs under a slack computed for another list.
        // This covers both the promoted loop's own parameter and any nested
        // header a shape split introduced.
        // Writes to a chain parameter by any other set-local mode, or by a
        // direct assignment on some edge, leave paths with no place to hand
        // over a slack value.
        {
            var it = chain_params.keyIterator();
            while (it.next()) |param| {
                if (scan.dirty_targets.contains(param.*)) return false;
                if (scan.assigned_targets.contains(param.*)) return false;
            }
        }

        // Every definition of a non-parameter carrier must have an edge plan.
        // Locals are not single-assignment: branch results converge by
        // assigning one local in each arm, so a carrier may have several
        // definitions. Carried definitions forward metadata, and entry
        // definitions measure the incoming list. Unmodeled definitions cannot
        // supply metadata on their paths.
        var chain_defs = collections.DenseMap(LocalId, u32).init(allocator);
        defer chain_defs.deinit();
        {
            for (scan.edges.items) |edge| {
                if (edge.kind == .param_write) continue;
                if (edge.flow == .outside) continue;
                try bumpUse(&chain_defs, edge.target);
            }
            var it = chain_defs.iterator();
            while (it.next()) |entry| {
                if (chain_params.contains(entry.key_ptr.*)) continue;
                const assigned = scan.assigned_targets.get(entry.key_ptr.*) orelse 0;
                if (assigned != entry.value_ptr.*) return false;
            }
            // A merged parameter's writes are definitions too, so it always
            // has several and shares its metadata locals among them. Its
            // direct assignments must all be chain edges, like any other
            // carrier's.
            var merged_it = merged_params.keyIterator();
            while (merged_it.next()) |param| {
                if ((chain_defs.get(param.*) orelse 0) != scan.assigned_targets.get(param.*).?) return false;
            }
            for (scan.edges.items) |edge| {
                if (edge.kind != .param_write or edge.flow == .outside) continue;
                if (merged_params.contains(edge.target)) try bumpUse(&chain_defs, edge.target);
            }
        }

        // A tainted carrier (one with uses this analysis does not understand)
        // must be terminal: if it feeds any chain edge, an unchecked append
        // could later run on a value whose uniqueness the untracked use may
        // have broken.
        var carrier_it = carriers.keyIterator();
        while (carrier_it.next()) |source| {
            if (!edge_index.heads.contains(source.*)) continue;
            const total = scan.total_uses.get(source.*) orelse 0;
            const tracked = scan.tracked_uses.get(source.*) orelse 0;
            if (total != tracked) return false;
        }

        // All structural prerequisites hold. Only now build ordered-use
        // topology to decide which transfers preserve metadata. Until this
        // point carried and entry edges differ in no prerequisite above:
        // both define the same carrier and require the same wiring.
        if (!metadata_classified.*) {
            try self.classifyMetadataTransfers(scan, proc_id);
            metadata_classified.* = true;
        }
        rewrite_site_count = 0;
        threads_owned = false;
        for (scan.edges.items) |*edge| {
            edge.flow = if (!carriers.contains(edge.target)) .outside else if (carriers.contains(edge.source) and edge.preserves_metadata) .carried else .entry;
            if (edge.flow != .carried) continue;
            switch (edge.kind) {
                .append_call, .range_append, .le_bytes_append, .reserve_op => rewrite_site_count += 1,
                .set_op => {
                    rewrite_site_count += 1;
                    threads_owned = true;
                },
                .param_write, .alias, .refresh_op, .unsafe_append, .transfer, .write_in_place => {},
            }
        }
        // A query on a carried value is a site too: the owned flag threaded
        // for it answers the query wherever the flag is known to be one.
        for (scan.queries.items) |query| {
            if (!carriers.contains(query.source) or !query.answerable()) continue;
            rewrite_site_count += 1;
            threads_owned = true;
        }
        if (rewrite_site_count == 0) return false;

        // Qualified: thread the slack.
        try self.apply(scan, &chain_defs, &chain_params, argument_entries.items, threads_owned, loop_stmt, list_param, max_join_id, new_locals);
        return true;
    }

    /// A jump that enters a loop whose parameter is a procedure argument
    /// without writing that parameter.
    const ArgumentEntry = struct {
        param: LocalId,
        jump: CFStmtId,
    };

    /// Whether the loop `owner` can carry metadata for `param`, a chain
    /// parameter that is also an argument of the procedure, collecting the
    /// jumps that enter the loop from outside its body into `entries`.
    ///
    /// Inside the body (the statements reachable from the join's body
    /// without returning to its head), every jump back to the head must
    /// write `param`. A back edge that leaves it unwritten passes the
    /// head's list along with no statement that hands it on, and the entry
    /// plan follows a list only through such statements. Outside the body (the statements
    /// reachable from the procedure's start without entering it), the
    /// argument is the list on every path to the loop: nothing there writes
    /// `param` or defines or reads a chain carrier through a chain edge,
    /// so the only metadata the loop needs from that region is the
    /// measurement each entry jump receives. The two regions share no
    /// statement, so no statement runs both before metadata exists and
    /// under it.
    fn planArgumentEntries(
        self: *Pass,
        scan: *const Scan,
        carriers: *const collections.DenseMap(LocalId, void),
        proc_body: CFStmtId,
        owner: CFStmtId,
        param: LocalId,
        entries: *std.ArrayList(ArgumentEntry),
    ) ResourceError!bool {
        const allocator = self.allocator;
        const loop = self.store.getCFStmtImmediate(owner).join;
        var join_bodies = collections.DenseMap(LIR.JoinPointId, CFStmtId).init(allocator);
        defer join_bodies.deinit();
        for (scan.joins.items) |info| {
            const join = self.store.getCFStmtImmediate(info.stmt).join;
            try join_bodies.put(join.id, join.body);
        }

        var body_region = collections.DenseMap(CFStmtId, bool).init(allocator);
        defer body_region.deinit();
        var back_edges = std.ArrayList(CFStmtId).empty;
        defer back_edges.deinit(allocator);
        try self.walkParamWrites(loop.body, loop.id, param, &join_bodies, &body_region, &back_edges);
        for (back_edges.items) |jump| {
            if (!body_region.get(jump).?) return false;
        }

        var outer_region = collections.DenseMap(CFStmtId, bool).init(allocator);
        defer outer_region.deinit();
        var entry_jumps = std.ArrayList(CFStmtId).empty;
        defer entry_jumps.deinit(allocator);
        try self.walkParamWrites(proc_body, loop.id, param, &join_bodies, &outer_region, &entry_jumps);
        {
            var it = outer_region.iterator();
            while (it.next()) |entry| {
                if (body_region.contains(entry.key_ptr.*)) return false;
                switch (self.store.getCFStmtImmediate(entry.key_ptr.*).*) {
                    .set_local => |s| if (s.target == param) return false,
                    .init_uninitialized, .assign_ref, .assign_literal, .assign_call, .assign_call_erased, .assign_packed_erased_fn, .assign_low_level, .assign_list, .assign_struct, .assign_tag, .store_struct, .store_tag, .dyn, .debug, .expect, .expect_err, .runtime_error, .comptime_exhaustiveness_failed, .incref, .decref, .decref_if_initialized, .free, .switch_stmt, .switch_initialized_payload, .str_match, .str_match_set, .join, .jump, .ret, .crash => {},
                }
            }
        }
        for (scan.edges.items) |edge| {
            if (!outer_region.contains(edge.stmt)) continue;
            if (carriers.contains(edge.source) or carriers.contains(edge.target)) return false;
        }
        for (entry_jumps.items) |jump| try entries.append(allocator, .{ .param = param, .jump = jump });
        return true;
    }

    /// Walk forward from `root`, entering the bodies of joins other than
    /// `loop_id` through the jumps that target them and stopping at jumps
    /// to `loop_id`, which are collected into `loop_jumps`. `region` maps
    /// every statement reached to whether every path from `root` to it
    /// passes an initializing write of `param`.
    fn walkParamWrites(
        self: *Pass,
        root: CFStmtId,
        loop_id: LIR.JoinPointId,
        param: LocalId,
        join_bodies: *const collections.DenseMap(LIR.JoinPointId, CFStmtId),
        region: *collections.DenseMap(CFStmtId, bool),
        loop_jumps: *std.ArrayList(CFStmtId),
    ) ResourceError!void {
        const allocator = self.allocator;
        const Item = struct { stmt: CFStmtId, written: bool };
        var work = std.ArrayList(Item).empty;
        defer work.deinit(allocator);
        var successors = std.ArrayList(CFStmtId).empty;
        defer successors.deinit(allocator);
        try work.append(allocator, .{ .stmt = root, .written = false });
        while (work.pop()) |item| {
            const entry = try region.getOrPut(item.stmt);
            if (entry.found_existing) {
                // A statement's state only falls from written to unwritten,
                // so each is revisited at most once.
                if (!entry.value_ptr.* or item.written) continue;
                entry.value_ptr.* = false;
            } else {
                entry.value_ptr.* = item.written;
            }
            const written = entry.value_ptr.*;
            switch (self.store.getCFStmtImmediate(item.stmt).*) {
                .jump => |jump| {
                    if (jump.target == loop_id) {
                        if (!entry.found_existing) try loop_jumps.append(allocator, item.stmt);
                    } else {
                        try work.append(allocator, .{ .stmt = join_bodies.get(jump.target).?, .written = written });
                    }
                },
                .set_local => |s| try work.append(allocator, .{
                    .stmt = s.next,
                    .written = written or (s.mode == .initialize_join_param and s.target == param),
                }),
                .init_uninitialized, .assign_ref, .assign_literal, .assign_call, .assign_call_erased, .assign_packed_erased_fn, .assign_low_level, .assign_list, .assign_struct, .assign_tag, .store_struct, .store_tag, .dyn, .debug, .expect, .expect_err, .runtime_error, .comptime_exhaustiveness_failed, .incref, .decref, .decref_if_initialized, .free, .switch_stmt, .switch_initialized_payload, .str_match, .str_match_set, .join, .ret, .crash => {
                    successors.clearRetainingCapacity();
                    try body_clone.appendSuccessorsInOrder(self.store, &successors, item.stmt, allocator, .{ .join_body = false });
                    for (successors.items) |successor| try work.append(allocator, .{ .stmt = successor, .written = written });
                },
            }
        }
    }

    // Rewrite

    /// Emit `limit_target = List.len(list) + list_slack_unique(list)` ending
    /// at `next`, returning the head statement. The sum cannot wrap: length
    /// plus spare is the capacity, which is bounded by the allocator.
    fn seedLimit(
        self: *Pass,
        list: LocalId,
        limit_target: LocalId,
        next: CFStmtId,
        new_locals: *std.ArrayList(LocalId),
        origin: LIR.StmtOrigin,
    ) ResourceError!CFStmtId {
        const spare = try self.freshLocal(.u64, new_locals);
        const len = try self.freshLocal(.u64, new_locals);
        const add = try self.store.addLowLevelStmt(limit_target, .num_int_add_wrap, &.{ len, spare }, next, origin);
        const measure_len = try self.store.addLowLevelStmt(len, .list_len, &.{list}, add, origin);
        return try self.store.addLowLevelStmt(spare, .list_slack_unique, &.{list}, measure_len, origin);
    }

    fn freshLocal(self: *Pass, layout_idx: layout_mod.Idx, new_locals: *std.ArrayList(LocalId)) ResourceError!LocalId {
        const local = try self.store.addLocal(.{ .layout_idx = layout_idx });
        try new_locals.append(self.allocator, local);
        return local;
    }

    /// Observe an incoming ownership unit after its consuming definition. Both
    /// measurements describe this list, including its current slice encoding.
    fn seedMetadata(self: *Pass, list: LocalId, limit: LocalId, owned: ?LocalId, next: CFStmtId, new_locals: *std.ArrayList(LocalId), origin: LIR.StmtOrigin) ResourceError!CFStmtId {
        var continuation = next;
        if (owned) |flag| {
            try self.noteOwnedDef(flag, .measured);
            continuation = try self.store.addLowLevelStmt(flag, .list_owned_unique, &.{list}, continuation, origin);
        }
        return self.seedLimit(list, limit, continuation, new_locals, origin);
    }

    fn apply(
        self: *Pass,
        scan: *Scan,
        chain_defs: *collections.DenseMap(LocalId, u32),
        chain_params: *collections.DenseMap(LocalId, CFStmtId),
        argument_entries: []const ArgumentEntry,
        threads_owned: bool,
        loop_stmt: CFStmtId,
        list_param: LocalId,
        max_join_id: *u32,
        new_locals: *std.ArrayList(LocalId),
    ) ResourceError!void {
        const allocator = self.allocator;

        // One slack parameter per chain join; chains containing element
        // overwrites or ownership queries also carry an owned flag (one
        // when the list is the only reference to its items, so a set may
        // run in place and the unique-only copy answers a query one).
        var slack_params = collections.DenseMap(LocalId, LocalId).init(allocator);
        defer slack_params.deinit();
        var owned_params = collections.DenseMap(LocalId, LocalId).init(allocator);
        defer owned_params.deinit();
        {
            var it = chain_params.iterator();
            while (it.next()) |entry| {
                const slack_param = try self.freshLocal(.u64, new_locals);
                try slack_params.put(entry.key_ptr.*, slack_param);
                // Extend the owning join's parameter span.
                const join_ptr = &self.store.getCFStmtPtr(entry.value_ptr.*).join;
                const old_params = self.store.getLocalSpan(join_ptr.params);
                var params = std.ArrayList(LocalId).empty;
                defer params.deinit(allocator);
                for (0..GuardedList.borrowLen(old_params)) |i| try params.append(allocator, GuardedList.at(old_params, i));
                try params.append(allocator, slack_param);
                if (threads_owned) {
                    const owned_param = try self.freshLocal(.u64, new_locals);
                    try owned_params.put(entry.key_ptr.*, owned_param);
                    try params.append(allocator, owned_param);
                    try self.owned_defs.put(owned_param, .empty);
                    if (entry.key_ptr.* == list_param) {
                        const version = try self.loopVersion(loop_stmt);
                        try version.owned_params.append(allocator, owned_param);
                    }
                }
                join_ptr.params = try self.store.addLocalSpan(params.items);
            }
        }

        // Slack local per carrier. Chain parameters have theirs up front;
        // tracked sites derive theirs from their input and entry sites measure
        // their result. The scan visits statements in stack order,
        // so resolution runs to a fixpoint over the edges instead of assuming
        // definition order. Every carrier is reachable from a chain parameter
        // through these edges, so the fixpoint resolves them all.
        var slack_of = collections.DenseMap(LocalId, LocalId).init(allocator);
        defer slack_of.deinit();
        var owned_of = collections.DenseMap(LocalId, LocalId).init(allocator);
        defer owned_of.deinit();
        {
            var it = chain_params.keyIterator();
            while (it.next()) |param| {
                try slack_of.put(param.*, slack_params.get(param.*).?);
                if (threads_owned) try owned_of.put(param.*, owned_params.get(param.*).?);
            }
        }

        // A carrier defined by several edges gets one shared slack
        // local, defined next to each of its definitions: the materialized
        // form of the slack's control-flow merge.
        var shared_slack = collections.DenseMap(LocalId, LocalId).init(allocator);
        defer shared_slack.deinit();
        var shared_owned = collections.DenseMap(LocalId, LocalId).init(allocator);
        defer shared_owned.deinit();
        {
            var it = chain_defs.iterator();
            while (it.next()) |entry| {
                if (chain_params.contains(entry.key_ptr.*)) continue;
                if (entry.value_ptr.* > 1) {
                    const sx = try self.freshLocal(.u64, new_locals);
                    try shared_slack.put(entry.key_ptr.*, sx);
                    try slack_of.put(entry.key_ptr.*, sx);
                    if (threads_owned) {
                        const ox = try self.freshLocal(.u64, new_locals);
                        try shared_owned.put(entry.key_ptr.*, ox);
                        try owned_of.put(entry.key_ptr.*, ox);
                        try self.owned_defs.put(ox, .empty);
                    }
                }
            }
        }

        var rewritten = collections.DenseMap(CFStmtId, void).init(allocator);
        defer rewritten.deinit();
        var resolving = true;
        while (resolving) {
            resolving = false;
            for (scan.edges.items) |edge| {
                if (edge.flow == .outside) continue;
                if (edge.kind == .param_write) {
                    // Only a merged parameter's write defines metadata
                    // here; chain parameters are wired below.
                    if (chain_params.contains(edge.target) or rewritten.contains(edge.stmt)) continue;
                    const limit = shared_slack.get(edge.target).?;
                    const owned: ?LocalId = if (threads_owned) shared_owned.get(edge.target).? else null;
                    const original = self.store.getCFStmtImmediate(edge.stmt).set_local;
                    const original_origin = self.store.stmtOrigin(edge.stmt);
                    const origin = promoteOrigin(original_origin);
                    if (edge.flow == .entry) {
                        // Acquire the incoming ownership unit, measure it,
                        // then write the acquired list.
                        const incoming = try self.freshLocal(self.store.getLocal(edge.source).layout_idx, new_locals);
                        var acquired = original;
                        acquired.value = incoming;
                        const write = try self.store.addCFStmt(.{ .set_local = acquired }, original_origin);
                        const seed = try self.seedMetadata(incoming, limit, owned, write, new_locals, origin);
                        try self.store.replaceCFStmt(edge.stmt, .{ .assign_low_level = .{
                            .target = incoming,
                            .op = .list_map_prepare_reuse,
                            .rc_effect = try self.store.addRcEffect(LowLevelOp.list_map_prepare_reuse.rcEffect()),
                            .args = try self.store.addLocalSpan(&.{edge.source}),
                            .next = seed,
                        } }, origin);
                        try self.entry_transfers.put(edge.stmt, {});
                    } else {
                        const source_slack = slack_of.get(edge.source) orelse continue;
                        const source_owned = if (threads_owned) owned_of.get(edge.source) orelse continue else undefined;
                        var next = original.next;
                        if (owned) |flag| {
                            try self.noteOwnedDef(flag, .{ .local = source_owned });
                            next = try self.store.addCFStmt(.{ .assign_ref = .{
                                .target = flag,
                                .op = .local(source_owned),
                                .next = next,
                            } }, origin);
                        }
                        next = try self.store.addCFStmt(.{ .assign_ref = .{
                            .target = limit,
                            .op = .local(source_slack),
                            .next = next,
                        } }, origin);
                        self.store.getCFStmtPtr(edge.stmt).set_local.next = next;
                    }
                    try rewritten.put(edge.stmt, {});
                    resolving = true;
                    continue;
                }
                if (slack_of.contains(edge.target) and !shared_slack.contains(edge.target)) continue;
                if (rewritten.contains(edge.stmt)) continue;
                const origin = promoteOrigin(self.store.stmtOrigin(edge.stmt));
                if (edge.flow == .entry) {
                    const limit = shared_slack.get(edge.target) orelse try self.freshLocal(.u64, new_locals);
                    const owned = try self.ownedOutFor(edge.target, threads_owned, &shared_owned, new_locals);
                    const stmt = self.store.getCFStmt(edge.stmt);
                    const next = switch (edge.kind) {
                        .alias => stmt.assign_ref.next,
                        .append_call => stmt.assign_call.next,
                        .refresh_op, .range_append, .set_op, .le_bytes_append, .reserve_op, .unsafe_append, .transfer, .write_in_place => stmt.assign_low_level.next,
                        .param_write => unreachable, // the loop skips param_write edges above
                    };
                    const seed = try self.seedMetadata(edge.target, limit, owned, next, new_locals, origin);
                    switch (edge.kind) {
                        // A plain alias can still borrow from an outside holder.
                        // Transfer ownership before observing its refcount, so
                        // ARC preserves any other live uses before the query.
                        .alias => {
                            try self.store.replaceCFStmt(edge.stmt, .{ .assign_low_level = .{
                                .target = edge.target,
                                .op = .list_map_prepare_reuse,
                                .rc_effect = try self.store.addRcEffect(LowLevelOp.list_map_prepare_reuse.rcEffect()),
                                .args = try self.store.addLocalSpan(&.{edge.source}),
                                .next = seed,
                            } }, origin);
                            try self.entry_transfers.put(edge.stmt, {});
                        },
                        .append_call => self.store.getCFStmtPtr(edge.stmt).assign_call.next = seed,
                        // The transfer already acquired the unit measured.
                        .transfer => {
                            self.store.getCFStmtPtr(edge.stmt).assign_low_level.next = seed;
                            try self.entry_transfers.put(edge.stmt, {});
                        },
                        .refresh_op, .range_append, .set_op, .le_bytes_append, .reserve_op, .unsafe_append, .write_in_place => self.store.getCFStmtPtr(edge.stmt).assign_low_level.next = seed,
                        .param_write => unreachable, // the loop skips param_write edges above
                    }
                    try slack_of.put(edge.target, limit);
                    if (owned) |flag| try owned_of.put(edge.target, flag);
                    try rewritten.put(edge.stmt, {});
                    resolving = true;
                    continue;
                }
                switch (edge.kind) {
                    .alias => {
                        const source_slack = slack_of.get(edge.source) orelse continue;
                        const source_owned = if (threads_owned) owned_of.get(edge.source) orelse continue else undefined;
                        if (shared_slack.get(edge.target)) |sx| {
                            // Materialize this definition's contribution to
                            // the shared slack right after the alias.
                            try rewritten.put(edge.stmt, {});
                            const alias = self.store.getCFStmtImmediate(edge.stmt).assign_ref;
                            var next = alias.next;
                            if (threads_owned) {
                                const flag = shared_owned.get(edge.target).?;
                                try self.noteOwnedDef(flag, .{ .local = source_owned });
                                next = try self.store.addCFStmt(.{ .assign_ref = .{
                                    .target = flag,
                                    .op = .local(source_owned),
                                    .next = next,
                                } }, origin);
                            }
                            const copy = try self.store.addCFStmt(.{ .assign_ref = .{
                                .target = sx,
                                .op = .local(source_slack),
                                .next = next,
                            } }, origin);
                            self.store.getCFStmtPtr(edge.stmt).assign_ref.next = copy;
                        } else {
                            try slack_of.put(edge.target, source_slack);
                            if (threads_owned) try owned_of.put(edge.target, source_owned);
                        }
                        resolving = true;
                    },
                    .append_call => {
                        const slack_in = slack_of.get(edge.source) orelse continue;
                        try rewritten.put(edge.stmt, {});
                        const slack_out = shared_slack.get(edge.target) orelse try self.freshLocal(.u64, new_locals);
                        const owned_out = try self.ownedOutFor(edge.target, threads_owned, &shared_owned, new_locals);
                        try self.rewriteAppendSite(edge, slack_in, slack_out, owned_out, max_join_id, new_locals);
                        try slack_of.put(edge.target, slack_out);
                        if (owned_out) |flag| try owned_of.put(edge.target, flag);
                        resolving = true;
                    },
                    .le_bytes_append => {
                        const slack_in = slack_of.get(edge.source) orelse continue;
                        try rewritten.put(edge.stmt, {});
                        const slack_out = shared_slack.get(edge.target) orelse try self.freshLocal(.u64, new_locals);
                        const owned_out = try self.ownedOutFor(edge.target, threads_owned, &shared_owned, new_locals);
                        try self.rewriteLeBytesAppendSite(edge, slack_in, slack_out, owned_out, max_join_id, new_locals);
                        try slack_of.put(edge.target, slack_out);
                        if (owned_out) |flag| try owned_of.put(edge.target, flag);
                        resolving = true;
                    },
                    .range_append => {
                        const slack_in = slack_of.get(edge.source) orelse continue;
                        try rewritten.put(edge.stmt, {});
                        const slack_out = shared_slack.get(edge.target) orelse try self.freshLocal(.u64, new_locals);
                        const owned_out = try self.ownedOutFor(edge.target, threads_owned, &shared_owned, new_locals);
                        try self.rewriteRangeAppendSite(edge, slack_in, slack_out, owned_out, max_join_id, new_locals);
                        try slack_of.put(edge.target, slack_out);
                        if (owned_out) |flag| try owned_of.put(edge.target, flag);
                        resolving = true;
                    },
                    .reserve_op => {
                        const slack_in = slack_of.get(edge.source) orelse continue;
                        try rewritten.put(edge.stmt, {});
                        const slack_out = shared_slack.get(edge.target) orelse try self.freshLocal(.u64, new_locals);
                        const owned_out = try self.ownedOutFor(edge.target, threads_owned, &shared_owned, new_locals);
                        try self.rewriteReserveSite(edge, slack_in, slack_out, owned_out, max_join_id, new_locals);
                        try slack_of.put(edge.target, slack_out);
                        if (owned_out) |flag| try owned_of.put(edge.target, flag);
                        resolving = true;
                    },
                    .unsafe_append, .transfer => {
                        const source_slack = slack_of.get(edge.source) orelse continue;
                        const source_owned = if (threads_owned) owned_of.get(edge.source) orelse continue else undefined;
                        try rewritten.put(edge.stmt, {});
                        if (shared_slack.get(edge.target)) |sx| {
                            // Materialize this definition's contribution to
                            // the shared slack right after the operation.
                            const assign = self.store.getCFStmtImmediate(edge.stmt).assign_low_level;
                            var next = assign.next;
                            if (threads_owned) {
                                const flag = shared_owned.get(edge.target).?;
                                try self.noteOwnedDef(flag, .{ .local = source_owned });
                                next = try self.store.addCFStmt(.{ .assign_ref = .{
                                    .target = flag,
                                    .op = .local(source_owned),
                                    .next = next,
                                } }, origin);
                            }
                            const copy = try self.store.addCFStmt(.{ .assign_ref = .{
                                .target = sx,
                                .op = .local(source_slack),
                                .next = next,
                            } }, origin);
                            self.store.getCFStmtPtr(edge.stmt).assign_low_level.next = copy;
                        } else {
                            try slack_of.put(edge.target, source_slack);
                            if (threads_owned) try owned_of.put(edge.target, source_owned);
                        }
                        resolving = true;
                    },
                    .set_op => {
                        const slack_in = slack_of.get(edge.source) orelse continue;
                        const owned_in = owned_of.get(edge.source) orelse continue;
                        try rewritten.put(edge.stmt, {});
                        const slack_out = shared_slack.get(edge.target) orelse try self.freshLocal(.u64, new_locals);
                        const owned_out = shared_owned.get(edge.target) orelse try self.freshLocal(.u64, new_locals);
                        try self.rewriteSetSite(edge, owned_in, owned_out, slack_in, slack_out, max_join_id);
                        try slack_of.put(edge.target, slack_out);
                        try owned_of.put(edge.target, owned_out);
                        resolving = true;
                    },
                    .write_in_place => {
                        const source_slack = slack_of.get(edge.source) orelse continue;
                        try rewritten.put(edge.stmt, {});
                        const assign = self.store.getCFStmtImmediate(edge.stmt).assign_low_level;
                        var next = assign.next;
                        if (try self.ownedOutFor(edge.target, threads_owned, &shared_owned, new_locals)) |flag| {
                            // The store ran, so its contract held: the list
                            // is the only reference to its items.
                            try self.noteOwnedDef(flag, .one);
                            next = try self.store.addCFStmt(.{ .assign_literal = .{
                                .target = flag,
                                .value = .{ .i64_literal = .{ .value = 1, .layout_idx = .u64 } },
                                .next = next,
                            } }, origin);
                            try owned_of.put(edge.target, flag);
                        }
                        if (shared_slack.get(edge.target)) |sx| {
                            next = try self.store.addCFStmt(.{ .assign_ref = .{
                                .target = sx,
                                .op = .local(source_slack),
                                .next = next,
                            } }, origin);
                        } else {
                            try slack_of.put(edge.target, source_slack);
                        }
                        self.store.getCFStmtPtr(edge.stmt).assign_low_level.next = next;
                        resolving = true;
                    },
                    .refresh_op => {
                        try rewritten.put(edge.stmt, {});
                        const assign = self.store.getCFStmtImmediate(edge.stmt).assign_low_level;
                        const slack_out = shared_slack.get(edge.target) orelse try self.freshLocal(.u64, new_locals);
                        var next = assign.next;
                        if (try self.ownedOutFor(edge.target, threads_owned, &shared_owned, new_locals)) |flag| {
                            // Every kept list operation returns the only
                            // reference to its items: a fresh copy, or its
                            // unique input as it was, which may be a
                            // seamless slice or hold no allocation.
                            try self.noteOwnedDef(flag, .one);
                            next = try self.store.addCFStmt(.{ .assign_literal = .{
                                .target = flag,
                                .value = .{ .i64_literal = .{ .value = 1, .layout_idx = .u64 } },
                                .next = next,
                            } }, origin);
                            try owned_of.put(edge.target, flag);
                        }
                        const recompute = try self.seedLimit(edge.target, slack_out, next, new_locals, origin);
                        self.store.getCFStmtPtr(edge.stmt).assign_low_level.next = recompute;
                        try slack_of.put(edge.target, slack_out);
                        resolving = true;
                    },
                    .param_write => {},
                }
            }
        }

        // Metadata availability in the map is not proof that every incoming
        // definition initialized it. Check the emitted definitions themselves.
        if (std.debug.runtime_safety) {
            for (scan.edges.items) |edge| {
                if (edge.flow == .outside) continue;
                if (edge.kind == .param_write) {
                    std.debug.assert(chain_params.contains(edge.target) or rewritten.contains(edge.stmt));
                    continue;
                }
                std.debug.assert(slack_of.contains(edge.target));
                if (shared_slack.contains(edge.target) or edge.kind != .alias) {
                    std.debug.assert(rewritten.contains(edge.stmt));
                }
                if (threads_owned) std.debug.assert(owned_of.contains(edge.target));
            }
        }

        // A query on a carried value asks about what that value's flag
        // records. The flag was computed for exactly this value, and no
        // other live use can have split the value since, so a flag of one
        // means the value is the only reference to its items, and loop
        // versioning answers the query one where it knows the flag. A query
        // whose answer could reach code that assumes a whole allocation is
        // not answerable, so the answer never stands in for the runtime
        // check where a unique seamless slice or a list with no allocation
        // would tell them apart.
        if (threads_owned) {
            for (scan.queries.items) |query| {
                if (!query.answerable()) continue;
                const flag = owned_of.get(query.source) orelse continue;
                try self.answered_queries.put(query.stmt, .{
                    .flag = flag,
                    .target = query.target,
                    .sole_definition = (scan.assigned_targets.get(query.target) orelse 0) == 1 and
                        !scan.dirty_targets.contains(query.target) and !scan.param_join.contains(query.target),
                });
            }
        }

        // Wire every write of a chain parameter: carrier values hand over
        // their slack local; the loop entry computes a fresh one from the
        // incoming list.
        for (scan.edges.items) |edge| {
            if (edge.kind != .param_write) continue;
            if (!chain_params.contains(edge.target)) continue;
            const slack_param = slack_params.get(edge.target).?;
            const original = self.store.getCFStmtImmediate(edge.stmt).set_local;
            const original_origin = self.store.stmtOrigin(edge.stmt);
            const origin = promoteOrigin(original_origin);
            if (edge.flow == .carried) {
                // Resolved by the fixpoint: every carrier's slack derives from
                // a chain parameter.
                const slack = slack_of.get(edge.source).?;
                var forward = try self.store.addCFStmt(.{ .set_local = original }, original_origin);
                if (threads_owned) {
                    const owned_param = owned_params.get(edge.target).?;
                    const owned = owned_of.get(edge.source).?;
                    try self.noteOwnedDef(owned_param, .{ .local = owned });
                    if (edge.target == list_param) try self.noteLoopEdge(loop_stmt, original.next, owned);
                    forward = try self.store.addCFStmt(.{ .set_local = .{
                        .target = owned_param,
                        .value = owned,
                        .mode = .initialize_join_param,
                        .next = forward,
                    } }, origin);
                }
                try self.store.replaceCFStmt(edge.stmt, .{ .set_local = .{
                    .target = slack_param,
                    .value = slack,
                    .mode = .initialize_join_param,
                    .next = forward,
                } }, origin);
            } else {
                std.debug.assert(edge.flow == .entry);
                try self.wireEntryWrite(edge.stmt, edge.target, edge.source, original.next, original_origin, slack_param, if (threads_owned) owned_params.get(edge.target).? else null, loop_stmt, list_param, new_locals);
            }
        }

        // An argument entry hands the loop the procedure argument its
        // parameter already holds, so the jump is preceded by an entry write
        // of that argument into its own parameter.
        for (argument_entries) |entry| {
            const jump_origin = self.store.stmtOrigin(entry.jump);
            const jump = try self.store.addCFStmt(self.store.getCFStmt(entry.jump), jump_origin);
            try self.wireEntryWrite(entry.jump, entry.param, entry.param, jump, jump_origin, slack_params.get(entry.param).?, if (threads_owned) owned_params.get(entry.param).? else null, loop_stmt, list_param, new_locals);
        }

        try self.noteSlackChains(scan, chain_params, &slack_params, threads_owned);
    }

    /// Replace `stmt`, a write of `source` into the chain parameter `param`
    /// continuing at `next`, with an entry write: acquire the incoming
    /// ownership unit before measuring it, just as for an outside alias
    /// definition, then write the measured metadata beside the list.
    fn wireEntryWrite(
        self: *Pass,
        stmt: CFStmtId,
        param: LocalId,
        source: LocalId,
        next: CFStmtId,
        write_origin: LIR.StmtOrigin,
        slack_param: LocalId,
        owned_param: ?LocalId,
        loop_stmt: CFStmtId,
        list_param: LocalId,
        new_locals: *std.ArrayList(LocalId),
    ) ResourceError!void {
        const origin = promoteOrigin(write_origin);
        const incoming = try self.freshLocal(self.store.getLocal(source).layout_idx, new_locals);
        const measured = try self.freshLocal(.u64, new_locals);
        var forward = try self.store.addCFStmt(.{ .set_local = .{
            .target = param,
            .value = incoming,
            .mode = .initialize_join_param,
            .next = next,
        } }, write_origin);
        var owned: ?LocalId = null;
        if (owned_param) |flag_param| {
            const measured_owned = try self.freshLocal(.u64, new_locals);
            owned = measured_owned;
            try self.noteOwnedDef(flag_param, .{ .local = measured_owned });
            if (param == list_param) try self.noteLoopEdge(loop_stmt, next, measured_owned);
            forward = try self.store.addCFStmt(.{ .set_local = .{
                .target = flag_param,
                .value = measured_owned,
                .mode = .initialize_join_param,
                .next = forward,
            } }, origin);
        }
        const write_slack = try self.store.addCFStmt(.{ .set_local = .{
            .target = slack_param,
            .value = measured,
            .mode = .initialize_join_param,
            .next = forward,
        } }, origin);
        const seed = try self.seedMetadata(incoming, measured, owned, write_slack, new_locals, origin);
        try self.store.replaceCFStmt(stmt, .{ .assign_low_level = .{
            .target = incoming,
            .op = .list_map_prepare_reuse,
            .rc_effect = try self.store.addRcEffect(LowLevelOp.list_map_prepare_reuse.rcEffect()),
            .args = try self.store.addLocalSpan(&.{source}),
            .next = seed,
        } }, origin);
        try self.entry_transfers.put(stmt, {});
    }

    /// The owned-flag local a chain-op definition of `target` must write, or
    /// null when the chain threads no owned flag.
    fn ownedOutFor(
        self: *Pass,
        target: LocalId,
        threads_owned: bool,
        shared_owned: *const collections.DenseMap(LocalId, LocalId),
        new_locals: *std.ArrayList(LocalId),
    ) ResourceError!?LocalId {
        if (!threads_owned) return null;
        if (shared_owned.get(target)) |flag| return flag;
        return try self.freshLocal(.u64, new_locals);
    }

    /// Rewrite `target = list_set(list, index, elem); next` into an
    /// owned-guarded pair: the hot side stores in place with no ownership
    /// check, the cold side keeps the checked call (which uniquifies).
    /// Either way the result is uniquely owned and the capacity unchanged,
    /// so the flag comes out one and the slack is carried through.
    fn rewriteSetSite(
        self: *Pass,
        edge: Edge,
        owned_in: LocalId,
        owned_out: LocalId,
        slack_in: LocalId,
        slack_out: LocalId,
        max_join_id: *u32,
    ) ResourceError!void {
        const origin = promoteOrigin(self.store.stmtOrigin(edge.stmt));
        const call = self.store.getCFStmtImmediate(edge.stmt).assign_low_level;

        const join_id: LIR.JoinPointId = @fromBackingInt(@intCast(max_join_id.*));
        max_join_id.* += 1;

        // Merged continuation: both sides leave a uniquely owned list with
        // the same spare capacity.
        const slack_copy = try self.store.addCFStmt(.{ .assign_ref = .{
            .target = slack_out,
            .op = .local(slack_in),
            .next = call.next,
        } }, origin);
        try self.noteOwnedDef(owned_out, .one);
        const owned_lit = try self.store.addCFStmt(.{ .assign_literal = .{
            .target = owned_out,
            .value = .{ .i64_literal = .{ .value = 1, .layout_idx = .u64 } },
            .next = slack_copy,
        } }, origin);

        // A flag of one proves only that the list is the only reference to
        // the items in its window, and that is all the unchecked store needs.
        comptime std.debug.assert(LowLevelOp.list_set_in_place_unsafe.listOwnershipAssumption() == .window);
        const hot_jump = try self.store.addCFStmt(.{ .jump = .{ .target = join_id } }, origin);
        const hot_set = try self.store.addCFStmt(.{ .assign_low_level = .{
            .target = call.target,
            .op = .list_set_in_place_unsafe,
            .rc_effect = try self.store.addRcEffect(LowLevelOp.list_set_in_place_unsafe.rcEffect()),
            .args = call.args,
            .next = hot_jump,
        } }, origin);

        const cold_jump = try self.store.addCFStmt(.{ .jump = .{ .target = join_id } }, origin);
        const cold_set = try self.store.addCFStmt(.{ .assign_low_level = .{
            .target = call.target,
            .op = call.op,
            .rc_effect = call.rc_effect,
            .args = call.args,
            .next = cold_jump,
        } }, origin);

        const branches = try self.store.addCFSwitchBranches(&.{.{ .value = 1, .body = hot_set }});
        const dispatch = try self.store.addCFStmt(.{ .switch_stmt = .{
            .cond = owned_in,
            .branches = branches,
            .default_branch = cold_set,
            .default_is_cold = true,
            .continuation = null,
        } }, origin);
        try self.set_dispatches.put(dispatch, {});

        try self.store.replaceCFStmt(edge.stmt, .{ .join = .{
            .id = join_id,
            .params = try self.store.addLocalSpan(&.{}),
            .body = owned_lit,
            .remainder = dispatch,
        } }, origin);
    }

    /// Rewrite `target = append(list, elem); next` into the slack-guarded
    /// grow/fast diamond, returning the slack local valid for `target`.
    fn rewriteAppendSite(
        self: *Pass,
        edge: Edge,
        slack_in: LocalId,
        slack_out: LocalId,
        owned_out: ?LocalId,
        max_join_id: *u32,
        new_locals: *std.ArrayList(LocalId),
    ) ResourceError!void {
        const origin = promoteOrigin(self.store.stmtOrigin(edge.stmt));
        const call = self.store.getCFStmtImmediate(edge.stmt).assign_call;
        const args = self.store.getLocalSpan(call.args);
        const list_arg = GuardedList.at(args, 0);
        const elem_arg = GuardedList.at(args, 1);
        const list_layout = self.store.getLocal(list_arg).layout_idx;

        const merged_list = try self.freshLocal(list_layout, new_locals);
        const merged_slack = try self.freshLocal(.u64, new_locals);
        const cur_len = try self.freshLocal(.u64, new_locals);
        const is_full = try self.freshLocal(.bool, new_locals);
        const grown = try self.freshLocal(list_layout, new_locals);
        const grown_slack = try self.freshLocal(.u64, new_locals);
        const grow_spare = try self.freshLocal(.u64, new_locals);

        const join_id: LIR.JoinPointId = @fromBackingInt(@intCast(max_join_id.*));
        max_join_id.* += 1;

        // Join body: the unchecked append bumps the length, which is the
        // fill cursor, so the limit passes through untouched.
        const forward_limit = try self.store.addCFStmt(.{ .assign_ref = .{
            .target = slack_out,
            .op = .local(merged_slack),
            .next = call.next,
        } }, origin);
        const unsafe_append = try self.store.addLowLevelStmt(call.target, .list_append_unsafe, &.{ merged_list, elem_arg }, forward_limit, origin);

        // Fast path: hand the list and its remaining slack to the join.
        const fast_jump = try self.store.addCFStmt(.{ .jump = .{ .target = join_id } }, origin);
        const fast_set_slack = try self.store.addCFStmt(.{ .set_local = .{
            .target = merged_slack,
            .value = slack_in,
            .mode = .initialize_join_param,
            .next = fast_jump,
        } }, origin);
        const fast_set_list = try self.store.addCFStmt(.{ .set_local = .{
            .target = merged_list,
            .value = list_arg,
            .mode = .initialize_join_param,
            .next = fast_set_slack,
        } }, origin);

        // Grow path: the checked reserve uniquifies and grows, then the slack
        // is measured fresh.
        const grow_jump = try self.store.addCFStmt(.{ .jump = .{ .target = join_id } }, origin);
        const grow_set_slack = try self.store.addCFStmt(.{ .set_local = .{
            .target = merged_slack,
            .value = grown_slack,
            .mode = .initialize_join_param,
            .next = grow_jump,
        } }, origin);
        const grow_set_list = try self.store.addCFStmt(.{ .set_local = .{
            .target = merged_list,
            .value = grown,
            .mode = .initialize_join_param,
            .next = grow_set_slack,
        } }, origin);
        const grow_measure = try self.seedLimit(grown, grown_slack, grow_set_list, new_locals, origin);
        const grow_reserve = try self.store.addLowLevelStmt(grown, .list_reserve_for_append, &.{ list_arg, grow_spare }, grow_measure, origin);
        const grow_spare_lit = try self.store.addCFStmt(.{ .assign_literal = .{
            .target = grow_spare,
            .value = .{ .i64_literal = .{ .value = 1, .layout_idx = .u64 } },
            .next = grow_reserve,
        } }, origin);

        // Dispatch: a list filled to its limit takes the cold grow path.
        const branches = try self.store.addCFSwitchBranches(&.{.{ .value = 0, .body = fast_set_list }});
        const dispatch = try self.store.addCFStmt(.{ .switch_stmt = .{
            .cond = is_full,
            .branches = branches,
            .default_branch = grow_spare_lit,
            .default_is_cold = true,
            .continuation = null,
        } }, origin);
        const compare = try self.store.addLowLevelStmt(is_full, .num_is_eq, &.{ cur_len, slack_in }, dispatch, origin);
        const measure_len = try self.store.addLowLevelStmt(cur_len, .list_len, &.{list_arg}, compare, origin);

        // The call statement becomes the whole construct in place.
        var body = unsafe_append;
        if (owned_out) |flag| {
            // Both sides guarantee a uniquely owned non-slice list.
            try self.noteOwnedDef(flag, .one);
            body = try self.store.addCFStmt(.{ .assign_literal = .{
                .target = flag,
                .value = .{ .i64_literal = .{ .value = 1, .layout_idx = .u64 } },
                .next = body,
            } }, origin);
        }
        try self.store.replaceCFStmt(edge.stmt, .{ .join = .{
            .id = join_id,
            .params = try self.store.addLocalSpan(&.{ merged_list, merged_slack }),
            .body = body,
            .remainder = measure_len,
        } }, origin);
        try self.append_sites.put(edge.stmt, .{
            .target = call.target,
            .list = list_arg,
            .elem = elem_arg,
            .slack_in = slack_in,
            .slack_out = slack_out,
            .owned_out = owned_out,
            .next = call.next,
        });
    }

    /// Rewrite `target = list_append_le_bytes(list, value, count); next`
    /// into a slack-guarded diamond. The unchecked variant stores a whole
    /// word at the length and bumps it by `count`, so the hot path runs it
    /// while a word still fits under the limit, which is exactly when the
    /// checked append takes its own in-place path; the cold path keeps the
    /// checked call (which uniquifies and grows) and measures the slack
    /// fresh. The limit names the capacity rather than the spare, so it
    /// passes through the hot path unchanged. A word under the limit means
    /// the list was uniquely owned and not a slice when measured, and the
    /// checked call returns the only reference to its items: a grown copy,
    /// or, for a count of zero, its unique input as it was, which may be a
    /// seamless slice. The owned flag is one on both sides.
    fn rewriteLeBytesAppendSite(
        self: *Pass,
        edge: Edge,
        slack_in: LocalId,
        slack_out: LocalId,
        owned_out: ?LocalId,
        max_join_id: *u32,
        new_locals: *std.ArrayList(LocalId),
    ) ResourceError!void {
        const origin = promoteOrigin(self.store.stmtOrigin(edge.stmt));
        const append = self.store.getCFStmtImmediate(edge.stmt).assign_low_level;
        const args = self.store.getLocalSpan(append.args);
        const list_arg = GuardedList.at(args, 0);
        const value_arg = GuardedList.at(args, 1);
        const count_arg = GuardedList.at(args, 2);
        const list_layout = self.store.getLocal(list_arg).layout_idx;

        const merged_list = try self.freshLocal(list_layout, new_locals);
        const merged_slack = try self.freshLocal(.u64, new_locals);
        const word_spare = try self.freshLocal(.u64, new_locals);
        const cur_len = try self.freshLocal(.u64, new_locals);
        const remaining = try self.freshLocal(.u64, new_locals);
        const fits = try self.freshLocal(.bool, new_locals);
        const stored = try self.freshLocal(list_layout, new_locals);
        const grown = try self.freshLocal(list_layout, new_locals);
        const grown_slack = try self.freshLocal(.u64, new_locals);

        const join_id: LIR.JoinPointId = @fromBackingInt(@intCast(max_join_id.*));
        max_join_id.* += 1;

        // Join body: the append's result is whichever list arrived, with the
        // limit that vouches for it.
        const forward_limit = try self.store.addCFStmt(.{ .assign_ref = .{
            .target = slack_out,
            .op = .local(merged_slack),
            .next = append.next,
        } }, origin);
        const forward_list = try self.store.addCFStmt(.{ .assign_ref = .{
            .target = append.target,
            .op = .local(merged_list),
            .next = forward_limit,
        } }, origin);

        // Fast path: the unchecked store, under the limit that still holds.
        const fast_jump = try self.store.addCFStmt(.{ .jump = .{ .target = join_id } }, origin);
        const fast_set_slack = try self.store.addCFStmt(.{ .set_local = .{
            .target = merged_slack,
            .value = slack_in,
            .mode = .initialize_join_param,
            .next = fast_jump,
        } }, origin);
        const fast_set_list = try self.store.addCFStmt(.{ .set_local = .{
            .target = merged_list,
            .value = stored,
            .mode = .initialize_join_param,
            .next = fast_set_slack,
        } }, origin);
        const fast_append = try self.store.addLowLevelStmt(stored, .list_append_le_bytes_unsafe, &.{ list_arg, value_arg, count_arg }, fast_set_list, origin);

        // Grow path: the checked append uniquifies and grows, then the slack
        // is measured fresh.
        const grow_jump = try self.store.addCFStmt(.{ .jump = .{ .target = join_id } }, origin);
        const grow_set_slack = try self.store.addCFStmt(.{ .set_local = .{
            .target = merged_slack,
            .value = grown_slack,
            .mode = .initialize_join_param,
            .next = grow_jump,
        } }, origin);
        const grow_set_list = try self.store.addCFStmt(.{ .set_local = .{
            .target = merged_list,
            .value = grown,
            .mode = .initialize_join_param,
            .next = grow_set_slack,
        } }, origin);
        const grow_measure = try self.seedLimit(grown, grown_slack, grow_set_list, new_locals, origin);
        const grow_append = try self.store.addLowLevelStmt(grown, append.op, &.{ list_arg, value_arg, count_arg }, grow_measure, origin);

        // Dispatch: a word fits when eight is no more than the limit's
        // distance from the length. The limit never sits below the length,
        // so the subtraction cannot wrap.
        const branches = try self.store.addCFSwitchBranches(&.{.{ .value = 1, .body = fast_append }});
        const dispatch = try self.store.addCFStmt(.{ .switch_stmt = .{
            .cond = fits,
            .branches = branches,
            .default_branch = grow_append,
            .default_is_cold = true,
            .continuation = null,
        } }, origin);
        const compare = try self.store.addLowLevelStmt(fits, .num_is_lte, &.{ word_spare, remaining }, dispatch, origin);
        const distance = try self.store.addLowLevelStmt(remaining, .num_int_sub_wrap, &.{ slack_in, cur_len }, compare, origin);
        const measure_len = try self.store.addLowLevelStmt(cur_len, .list_len, &.{list_arg}, distance, origin);
        const spare_literal = try self.store.addCFStmt(.{ .assign_literal = .{
            .target = word_spare,
            .value = .{ .i64_literal = .{ .value = 8, .layout_idx = .u64 } },
            .next = measure_len,
        } }, origin);

        var body = forward_list;
        if (owned_out) |flag| {
            try self.noteOwnedDef(flag, .one);
            body = try self.store.addCFStmt(.{ .assign_literal = .{
                .target = flag,
                .value = .{ .i64_literal = .{ .value = 1, .layout_idx = .u64 } },
                .next = body,
            } }, origin);
        }
        try self.store.replaceCFStmt(edge.stmt, .{ .join = .{
            .id = join_id,
            .params = try self.store.addLocalSpan(&.{ merged_list, merged_slack }),
            .body = body,
            .remainder = spare_literal,
        } }, origin);
    }

    /// Rewrite `target = list_reserve_for_append(list, spare); next` (or the
    /// exact `list_reserve`), `spare` a literal of at least one, into a
    /// slack-guarded diamond. The hot path hands the list on untouched while
    /// the spare still fits under the limit, which is exactly when the
    /// checked reserve would leave it alone; the cold path keeps the checked
    /// call (which uniquifies and grows) and measures the slack fresh. An
    /// unchecked append that follows runs on a list the limit vouches for,
    /// as after a checked append's own growth step. A positive spare under
    /// the limit means the measured spare was positive, so the list was
    /// uniquely owned and not a slice when measured, and the owned flag is
    /// one on both sides.
    fn rewriteReserveSite(
        self: *Pass,
        edge: Edge,
        slack_in: LocalId,
        slack_out: LocalId,
        owned_out: ?LocalId,
        max_join_id: *u32,
        new_locals: *std.ArrayList(LocalId),
    ) ResourceError!void {
        const origin = promoteOrigin(self.store.stmtOrigin(edge.stmt));
        const reserve = self.store.getCFStmtImmediate(edge.stmt).assign_low_level;
        const args = self.store.getLocalSpan(reserve.args);
        const list_arg = GuardedList.at(args, 0);
        const spare_arg = GuardedList.at(args, 1);
        const list_layout = self.store.getLocal(list_arg).layout_idx;

        const merged_list = try self.freshLocal(list_layout, new_locals);
        const merged_slack = try self.freshLocal(.u64, new_locals);
        const cur_len = try self.freshLocal(.u64, new_locals);
        const remaining = try self.freshLocal(.u64, new_locals);
        const fits = try self.freshLocal(.bool, new_locals);
        const grown = try self.freshLocal(list_layout, new_locals);
        const grown_slack = try self.freshLocal(.u64, new_locals);

        const join_id: LIR.JoinPointId = @fromBackingInt(@intCast(max_join_id.*));
        max_join_id.* += 1;

        // Join body: the reserve's result is whichever list arrived, with
        // the limit that vouches for it.
        const forward_limit = try self.store.addCFStmt(.{ .assign_ref = .{
            .target = slack_out,
            .op = .local(merged_slack),
            .next = reserve.next,
        } }, origin);
        const forward_list = try self.store.addCFStmt(.{ .assign_ref = .{
            .target = reserve.target,
            .op = .local(merged_list),
            .next = forward_limit,
        } }, origin);

        // Fast path: the list and its limit pass straight through.
        const fast_jump = try self.store.addCFStmt(.{ .jump = .{ .target = join_id } }, origin);
        const fast_set_slack = try self.store.addCFStmt(.{ .set_local = .{
            .target = merged_slack,
            .value = slack_in,
            .mode = .initialize_join_param,
            .next = fast_jump,
        } }, origin);
        const fast_set_list = try self.store.addCFStmt(.{ .set_local = .{
            .target = merged_list,
            .value = list_arg,
            .mode = .initialize_join_param,
            .next = fast_set_slack,
        } }, origin);

        // Grow path: the checked reserve uniquifies and grows, then the slack
        // is measured fresh.
        const grow_jump = try self.store.addCFStmt(.{ .jump = .{ .target = join_id } }, origin);
        const grow_set_slack = try self.store.addCFStmt(.{ .set_local = .{
            .target = merged_slack,
            .value = grown_slack,
            .mode = .initialize_join_param,
            .next = grow_jump,
        } }, origin);
        const grow_set_list = try self.store.addCFStmt(.{ .set_local = .{
            .target = merged_list,
            .value = grown,
            .mode = .initialize_join_param,
            .next = grow_set_slack,
        } }, origin);
        const grow_measure = try self.seedLimit(grown, grown_slack, grow_set_list, new_locals, origin);
        const grow_reserve = try self.store.addLowLevelStmt(grown, reserve.op, &.{ list_arg, spare_arg }, grow_measure, origin);

        // Dispatch: the spare fits when it is no more than the limit's
        // distance from the length. The limit never sits below the length,
        // so the subtraction cannot wrap.
        const branches = try self.store.addCFSwitchBranches(&.{.{ .value = 1, .body = fast_set_list }});
        const dispatch = try self.store.addCFStmt(.{ .switch_stmt = .{
            .cond = fits,
            .branches = branches,
            .default_branch = grow_reserve,
            .default_is_cold = true,
            .continuation = null,
        } }, origin);
        const compare = try self.store.addLowLevelStmt(fits, .num_is_lte, &.{ spare_arg, remaining }, dispatch, origin);
        const distance = try self.store.addLowLevelStmt(remaining, .num_int_sub_wrap, &.{ slack_in, cur_len }, compare, origin);
        const measure_len = try self.store.addLowLevelStmt(cur_len, .list_len, &.{list_arg}, distance, origin);

        var body = forward_list;
        if (owned_out) |flag| {
            try self.noteOwnedDef(flag, .one);
            body = try self.store.addCFStmt(.{ .assign_literal = .{
                .target = flag,
                .value = .{ .i64_literal = .{ .value = 1, .layout_idx = .u64 } },
                .next = body,
            } }, origin);
        }
        try self.store.replaceCFStmt(edge.stmt, .{ .join = .{
            .id = join_id,
            .params = try self.store.addLocalSpan(&.{ merged_list, merged_slack }),
            .body = body,
            .remainder = measure_len,
        } }, origin);
    }

    /// Rewrite `target = list_append_range_within(list, start, count); next`
    /// into a slack-guarded diamond. The hot path runs the unchecked variant
    /// and pays a subtraction; the cold path keeps the checked call (which
    /// uniquifies and grows, reserving the copy scratch itself) and measures
    /// the slack fresh. The guard demands `slack >= count + slop` where slop
    /// covers the unchecked copy's overshooting word stores, phrased as two
    /// compares joined by an AND so a huge `count` cannot wrap the sum: the
    /// subtraction in the second compare may wrap, but only when the first
    /// compare already vetoes the fast path.
    fn rewriteRangeAppendSite(
        self: *Pass,
        edge: Edge,
        slack_in: LocalId,
        slack_out: LocalId,
        owned_out: ?LocalId,
        max_join_id: *u32,
        new_locals: *std.ArrayList(LocalId),
    ) ResourceError!void {
        const origin = promoteOrigin(self.store.stmtOrigin(edge.stmt));
        const call = self.store.getCFStmtImmediate(edge.stmt).assign_low_level;
        const args = self.store.getLocalSpan(call.args);
        const list_arg = GuardedList.at(args, 0);
        const count_arg = GuardedList.at(args, 2);

        const elem_size = self.layouts.builtinListAbi(self.store.getLocal(list_arg).layout_idx).elem_size;
        std.debug.assert(elem_size != 0);
        const slop_elements: u64 = (builtins.list.append_range_within_scratch_bytes + elem_size - 1) / elem_size;

        const slop = try self.freshLocal(.u64, new_locals);
        const cur_len = try self.freshLocal(.u64, new_locals);
        const spare = try self.freshLocal(.u64, new_locals);
        const enough_for_slop = try self.freshLocal(.u8, new_locals);
        const adjusted = try self.freshLocal(.u64, new_locals);
        const enough_for_count = try self.freshLocal(.u8, new_locals);
        const fits = try self.freshLocal(.u8, new_locals);

        const join_id: LIR.JoinPointId = @fromBackingInt(@intCast(max_join_id.*));
        max_join_id.* += 1;

        // Hot path: the unchecked append bumps the length by the count, so
        // the limit passes through untouched.
        const hot_jump = try self.store.addCFStmt(.{ .jump = .{ .target = join_id } }, origin);
        const hot_forward = try self.store.addCFStmt(.{ .assign_ref = .{
            .target = slack_out,
            .op = .local(slack_in),
            .next = hot_jump,
        } }, origin);
        const hot_append = try self.store.addCFStmt(.{ .assign_low_level = .{
            .target = call.target,
            .op = .list_append_range_within_unsafe,
            .rc_effect = try self.store.addRcEffect(LowLevelOp.list_append_range_within_unsafe.rcEffect()),
            .args = call.args,
            .next = hot_forward,
        } }, origin);

        // Cold path: the original checked call, then a fresh measurement.
        const cold_jump = try self.store.addCFStmt(.{ .jump = .{ .target = join_id } }, origin);
        const cold_measure = try self.seedLimit(call.target, slack_out, cold_jump, new_locals, origin);
        const cold_append = try self.store.addCFStmt(.{ .assign_low_level = .{
            .target = call.target,
            .op = call.op,
            .rc_effect = call.rc_effect,
            .args = call.args,
            .next = cold_measure,
        } }, origin);

        // Dispatch: only `fits == 1` takes the unchecked path.
        const branches = try self.store.addCFSwitchBranches(&.{.{ .value = 1, .body = hot_append }});
        const dispatch = try self.store.addCFStmt(.{ .switch_stmt = .{
            .cond = fits,
            .branches = branches,
            .default_branch = cold_append,
            .default_is_cold = true,
            .continuation = null,
        } }, origin);
        const combine = try self.store.addLowLevelStmt(fits, .num_bitwise_and, &.{ enough_for_slop, enough_for_count }, dispatch, origin);
        const compare_count = try self.store.addLowLevelStmt(enough_for_count, .num_is_gte, &.{ adjusted, count_arg }, combine, origin);
        const subtract_slop = try self.store.addLowLevelStmt(adjusted, .num_int_sub_wrap, &.{ spare, slop }, compare_count, origin);
        const compare_slop = try self.store.addLowLevelStmt(enough_for_slop, .num_is_gte, &.{ spare, slop }, subtract_slop, origin);
        // The chain invariant keeps the length at most the limit, so this
        // difference cannot wrap.
        const measure_spare = try self.store.addLowLevelStmt(spare, .num_int_sub_wrap, &.{ slack_in, cur_len }, compare_slop, origin);
        const measure_len = try self.store.addLowLevelStmt(cur_len, .list_len, &.{list_arg}, measure_spare, origin);
        const slop_lit = try self.store.addCFStmt(.{ .assign_literal = .{
            .target = slop,
            .value = .{ .i64_literal = .{ .value = @intCast(slop_elements), .layout_idx = .u64 } },
            .next = measure_len,
        } }, origin);

        // The call statement becomes the whole construct in place.
        var body = call.next;
        if (owned_out) |flag| {
            // Both sides leave the only reference to the list's items. The
            // hot side ran on a measured non-slice allocation; the checked
            // call copies, or for a count of zero hands its unique input
            // back as it was, which may be a seamless slice.
            try self.noteOwnedDef(flag, .one);
            body = try self.store.addCFStmt(.{ .assign_literal = .{
                .target = flag,
                .value = .{ .i64_literal = .{ .value = 1, .layout_idx = .u64 } },
                .next = body,
            } }, origin);
        }
        try self.store.replaceCFStmt(edge.stmt, .{ .join = .{
            .id = join_id,
            .params = try self.store.addLocalSpan(&.{}),
            .body = body,
            .remainder = slop_lit,
        } }, origin);
    }

    // Loop versioning

    /// The jump that a run of parameter writes starting at `start` ends in,
    /// or null when control branches before reaching one.
    fn jumpAfter(self: *Pass, start: CFStmtId) ?CFStmtId {
        var current = start;
        while (true) {
            switch (self.store.getCFStmtImmediate(current).*) {
                .jump => return current,
                inline .assign_ref, .assign_literal, .init_uninitialized, .assign_call, .assign_call_erased, .assign_packed_erased_fn, .assign_low_level, .assign_list, .assign_struct, .assign_tag, .store_struct, .store_tag, .set_local, .dyn, .debug, .expect, .incref, .decref, .decref_if_initialized, .free => |s| current = s.next,
                .switch_stmt, .switch_initialized_payload, .str_match, .str_match_set, .join, .ret, .crash, .expect_err, .runtime_error, .comptime_exhaustiveness_failed => return null,
            }
        }
    }

    /// Record the owned value a loop's own parameter receives on the edge
    /// whose writes begin at `start`, keyed by the jump that ends the edge.
    fn noteLoopEdge(self: *Pass, loop_stmt: CFStmtId, start: CFStmtId, owned: LocalId) ResourceError!void {
        const loop_id = self.store.getCFStmtImmediate(loop_stmt).join.id;
        const version = try self.loopVersion(loop_stmt);
        const jump = self.jumpAfter(start) orelse {
            version.unresolved = true;
            return;
        };
        if (self.store.getCFStmtImmediate(jump).jump.target != loop_id) {
            version.unresolved = true;
            return;
        }
        const entry = try version.edge_values.getOrPut(jump);
        if (!entry.found_existing) entry.value_ptr.* = .empty;
        try entry.value_ptr.append(self.allocator, owned);
    }

    /// Version every promoted loop whose edges were all traced, innermost
    /// first so an outer loop's copy carries the already-versioned inner one.
    fn versionLoops(self: *Pass, proc_body: CFStmtId, max_join_id: *u32, new_locals: *std.ArrayList(LocalId)) ResourceError!void {
        const allocator = self.allocator;
        var candidates = std.ArrayList(CFStmtId).empty;
        defer candidates.deinit(allocator);
        var candidate_set = collections.DenseMap(CFStmtId, void).init(allocator);
        defer candidate_set.deinit();
        var it = self.loop_versions.iterator();
        while (it.next()) |entry| {
            const version = entry.value_ptr;
            if (version.unresolved or version.owned_params.items.len == 0) continue;
            const join = self.store.getCFStmtImmediate(entry.key_ptr.*).join;
            // Retained and conditionally initialized environments are
            // released per join under conditions ARC tracks; the copy would
            // need that environment duplicated, which is not modeled here.
            if (self.store.getLocalSpan(self.store.stmtRowOrDefault(join.extra).retained).len != 0) continue;
            if (self.store.getLocalSpan(self.store.stmtRowOrDefault(join.extra).maybe_uninitialized_params).len != 0) continue;
            try candidates.append(allocator, entry.key_ptr.*);
            try candidate_set.put(entry.key_ptr.*, {});
        }
        // Only leaf loops are versioned: promoted loops that contain neither
        // another promoted loop nor a procedure call. Versioning exists to
        // take the per-set flag branch out of a loop the backend could
        // otherwise vectorize or schedule as one block; a loop that calls a
        // procedure or nests another versioned loop is not such a loop, and
        // cloning its body doubles the emitted code for every level of
        // nesting while removing one predictable branch per site next to a
        // call. Such a loop keeps its flag-dispatched sets.
        var leaves = std.ArrayList(CFStmtId).empty;
        defer leaves.deinit(allocator);
        for (candidates.items) |candidate| {
            var leaf = true;
            var stmts = try body_clone.ReachableStmts.initWithScratch(self.store, self.store.getCFStmtImmediate(candidate).join.body, self.analysis);
            defer stmts.deinit();
            while (try stmts.next()) |stmt_id| {
                if (stmt_id != candidate and candidate_set.contains(stmt_id)) leaf = false;
                switch (self.store.getCFStmtImmediate(stmt_id).*) {
                    .assign_call, .assign_call_erased => leaf = false,
                    .init_uninitialized,
                    .assign_ref,
                    .assign_literal,
                    .assign_packed_erased_fn,
                    .assign_low_level,
                    .assign_list,
                    .assign_struct,
                    .dyn,
                    .assign_tag,
                    .store_struct,
                    .store_tag,
                    .set_local,
                    .debug,
                    .expect,
                    .expect_err,
                    .runtime_error,
                    .comptime_exhaustiveness_failed,
                    .incref,
                    .decref,
                    .decref_if_initialized,
                    .free,
                    .switch_stmt,
                    .switch_initialized_payload,
                    .str_match,
                    .str_match_set,
                    .join,
                    .jump,
                    .ret,
                    .crash,
                    => {},
                }
                if (!leaf) break;
            }
            if (leaf) try leaves.append(allocator, candidate);
        }
        for (leaves.items) |candidate| {
            try self.versionLoop(proc_body, candidate, max_join_id, new_locals);
        }
    }

    /// Record what slack versioning needs about the chain just promoted, for
    /// every loop the chain passes through: the loop's limit parameter, how
    /// many of the chain's append sites its body holds, and how many of them
    /// can run on a pass that returns to the loop's head and on a pass that
    /// does not (one that leaves the loop or never ends). A loop is unbounded
    /// when one pass can run a site more than once (the site sits in a loop
    /// nested in the body), or when its body holds any other chain operation
    /// or a list entering the chain, since neither keeps the limit the head
    /// measured; a chain with element overwrites or ownership queries carries
    /// owned flags and versions on those instead. An ownership transfer hands
    /// its list on unchanged, so a carried one counts as an alias does.
    fn noteSlackChains(self: *Pass, scan: *const Scan, chain_params: *collections.DenseMap(LocalId, CFStmtId), slack_params: *const collections.DenseMap(LocalId, LocalId), threads_owned: bool) ResourceError!void {
        var body_stmts = collections.DenseMap(CFStmtId, void).init(self.allocator);
        defer body_stmts.deinit();
        var inner_joins = collections.DenseMap(LIR.JoinPointId, CFStmtId).init(self.allocator);
        defer inner_joins.deinit();
        var it = chain_params.iterator();
        while (it.next()) |entry| {
            const loop_stmt = entry.value_ptr.*;
            var is_loop = false;
            for (scan.joins.items) |info| {
                if (info.stmt == loop_stmt) is_loop = info.has_back_edge;
            }
            if (!is_loop) continue;
            const loop = try self.slackLoop(loop_stmt);
            if (threads_owned) {
                loop.unbounded = true;
                continue;
            }
            body_stmts.clearRetainingCapacity();
            inner_joins.clearRetainingCapacity();
            {
                var stmts = try body_clone.ReachableStmts.initWithScratch(self.store, self.store.getCFStmtImmediate(loop_stmt).join.body, self.analysis);
                defer stmts.deinit();
                while (try stmts.next()) |stmt_id| {
                    try body_stmts.put(stmt_id, {});
                    switch (self.store.getCFStmtImmediate(stmt_id).*) {
                        .join => |inner| try inner_joins.put(inner.id, inner.body),
                        .init_uninitialized, .assign_ref, .assign_literal, .assign_call, .assign_call_erased, .assign_packed_erased_fn, .assign_low_level, .assign_list, .assign_struct, .assign_tag, .store_struct, .store_tag, .set_local, .dyn, .debug, .expect, .expect_err, .runtime_error, .comptime_exhaustiveness_failed, .incref, .decref, .decref_if_initialized, .free, .switch_stmt, .switch_initialized_payload, .str_match, .str_match_set, .jump, .ret, .crash => {},
                    }
                }
            }
            var sites: u32 = 0;
            var back_appends: u32 = 0;
            var exit_appends: u32 = 0;
            for (scan.edges.items) |edge| {
                if (edge.flow == .outside or !body_stmts.contains(edge.stmt)) continue;
                switch (edge.kind) {
                    .append_call => if (edge.flow == .carried) {
                        sites += 1;
                        const ends = try self.passEnds(loop_stmt, &inner_joins, edge.stmt, .after);
                        // A site that one pass can reach again, through a
                        // loop nested in the body, has no bound per pass.
                        if (ends.repeats) loop.unbounded = true;
                        if (ends.back_edge) back_appends += 1;
                        // A site from which no back edge is reachable runs
                        // at most once: its pass leaves the loop or never ends.
                        if (ends.exit or !ends.back_edge) exit_appends += 1;
                    } else {
                        loop.unbounded = true;
                    },
                    .range_append, .set_op, .refresh_op, .le_bytes_append, .reserve_op, .unsafe_append, .write_in_place => loop.unbounded = true,
                    .alias, .transfer, .param_write => if (edge.flow == .entry) {
                        loop.unbounded = true;
                    },
                }
            }
            if (sites == 0) continue;
            try loop.chains.append(self.allocator, .{
                .list_param = entry.key_ptr.*,
                .limit_param = slack_params.get(entry.key_ptr.*).?,
                .sites = sites,
                .back_appends = back_appends,
                .exit_appends = exit_appends,
            });
        }
    }

    const PassEnds = struct {
        back_edge: bool = false,
        exit: bool = false,
        /// The walk started after a statement and came back to it.
        repeats: bool = false,
    };

    /// Where a walk over one pass starts: at a statement, or just after it.
    const PassStart = enum { at, after };

    /// How a pass through the loop's body can go on from `start`: by jumping
    /// back to the loop's head, by leaving the loop (returning, jumping to an
    /// enclosing join, or stopping), or either, and, from just after `start`,
    /// whether it can run `start` again. Jumps to the joins of
    /// `inner_joins`, the joins declared inside the body by id, continue
    /// into their bodies.
    fn passEnds(self: *Pass, loop_stmt: CFStmtId, inner_joins: *const collections.DenseMap(LIR.JoinPointId, CFStmtId), start: CFStmtId, from: PassStart) ResourceError!PassEnds {
        const allocator = self.allocator;
        const join = self.store.getCFStmtImmediate(loop_stmt).join;
        var ends: PassEnds = .{};
        var work = std.ArrayList(CFStmtId).empty;
        defer work.deinit(allocator);
        var visited = collections.DenseMap(CFStmtId, void).init(allocator);
        defer visited.deinit();
        switch (from) {
            .at => try work.append(allocator, start),
            .after => try body_clone.appendSuccessors(self.store, &work, start, allocator),
        }
        while (work.pop()) |stmt_id| {
            if ((try visited.getOrPut(stmt_id)).found_existing) continue;
            if (from == .after and stmt_id == start) ends.repeats = true;
            switch (self.store.getCFStmt(stmt_id)) {
                .jump => |jump| {
                    if (jump.target == join.id) {
                        ends.back_edge = true;
                    } else if (inner_joins.get(jump.target)) |inner_body| {
                        try work.append(allocator, inner_body);
                    } else {
                        ends.exit = true;
                    }
                },
                // A join's body runs only when something jumps to it.
                .join => |inner| try work.append(allocator, inner.remainder),
                .ret, .crash, .runtime_error, .comptime_exhaustiveness_failed, .expect_err => ends.exit = true,
                .init_uninitialized, .assign_ref, .assign_literal, .assign_call, .assign_call_erased, .assign_packed_erased_fn, .assign_low_level, .assign_list, .assign_struct, .assign_tag, .store_struct, .store_tag, .set_local, .dyn, .debug, .expect, .incref, .decref, .decref_if_initialized, .free, .switch_stmt, .switch_initialized_payload, .str_match, .str_match_set => try body_clone.appendSuccessors(self.store, &work, stmt_id, allocator),
            }
        }
        return ends;
    }

    /// Version every promoted loop whose remaining iterations a counter
    /// parameter bounds: the head compares each chain's remaining slack
    /// against the appends the rest of the loop can perform and, when every
    /// chain fits, runs a copy of the body whose appends carry no check.
    fn versionSlackLoops(self: *Pass, proc_body: CFStmtId, max_join_id: *u32, new_locals: *std.ArrayList(LocalId)) ResourceError!void {
        const allocator = self.allocator;
        var candidates = std.ArrayList(CFStmtId).empty;
        defer candidates.deinit(allocator);
        var it = self.slack_loops.iterator();
        while (it.next()) |entry| {
            if (entry.value_ptr.unbounded or entry.value_ptr.chains.items.len == 0) continue;
            // A loop with owned flags is versioned on those instead.
            if (self.loop_versions.get(entry.key_ptr.*)) |version| {
                if (version.owned_params.items.len != 0) continue;
            }
            const join = self.store.getCFStmtImmediate(entry.key_ptr.*).join;
            if (self.store.getLocalSpan(self.store.stmtRowOrDefault(join.extra).retained).len != 0) continue;
            if (self.store.getLocalSpan(self.store.stmtRowOrDefault(join.extra).maybe_uninitialized_params).len != 0) continue;
            try candidates.append(allocator, entry.key_ptr.*);
        }
        // Deterministic order: statement ids are allocation order.
        std.mem.sort(CFStmtId, candidates.items, {}, struct {
            fn lessThan(_: void, a: CFStmtId, b: CFStmtId) bool {
                return @backingInt(a) < @backingInt(b);
            }
        }.lessThan);
        for (candidates.items) |loop_stmt| {
            if (!try self.slackVersionable(loop_stmt, candidates.items)) continue;
            const bound = (try self.tripBound(loop_stmt)) orelse continue;
            try self.versionSlackLoop(proc_body, loop_stmt, bound, max_join_id, new_locals);
        }
    }

    /// The number of append sites the loop's body holds. The copy makes every
    /// one of them unchecked, so each must belong to a chain the head checks:
    /// a chain of a list that never passes through the loop's parameters (a
    /// list built afresh inside the body, say) has no bound at the head.
    fn bodyAppendSites(self: *Pass, loop_stmt: CFStmtId) ResourceError!u32 {
        const join = self.store.getCFStmtImmediate(loop_stmt).join;
        var stmts = try body_clone.ReachableStmts.initWithScratch(self.store, join.body, self.analysis);
        defer stmts.deinit();
        var count: u32 = 0;
        while (try stmts.next()) |stmt_id| {
            if (self.append_sites.contains(stmt_id)) count += 1;
        }
        return count;
    }

    /// Whether the loop's body is one slack versioning may copy: every
    /// append site it holds belongs to a chain the head checks, no other
    /// promoted loop is nested in it (each level of nesting would double the
    /// copied code). Unlike flag versioning, a procedure call in the body is
    /// no obstacle: the copy removes a carried limit and a branch per append
    /// whether or not the backend can schedule the loop as one block.
    fn slackVersionable(self: *Pass, loop_stmt: CFStmtId, promoted: []const CFStmtId) ResourceError!bool {
        const join = self.store.getCFStmtImmediate(loop_stmt).join;
        var checked_sites: u32 = 0;
        for (self.slack_loops.get(loop_stmt).?.chains.items) |chain| checked_sites += chain.sites;
        if (checked_sites != try self.bodyAppendSites(loop_stmt)) return false;
        var stmts = try body_clone.ReachableStmts.initWithScratch(self.store, join.body, self.analysis);
        defer stmts.deinit();
        while (try stmts.next()) |stmt_id| {
            for (promoted) |other| {
                if (other != loop_stmt and other == stmt_id) return false;
            }
        }
        return true;
    }

    /// The local a chain of pure aliases denotes, following at most a bounded
    /// number of hops through `defs`.
    fn aliasRoot(self: *Pass, defs: *const collections.DenseMap(LocalId, collections.OptionalId(CFStmtId)), local: LocalId) LocalId {
        var current = local;
        var hops: usize = 0;
        while (hops < 64) : (hops += 1) {
            const definition = (defs.get(current) orelse return current).get() orelse return current;
            switch (self.store.getCFStmtImmediate(definition).*) {
                .assign_ref => |s| switch (s.op.kind) {
                    .local => current = s.op.source,
                    .field, .discriminant, .tag_payload, .tag_payload_struct, .list_reinterpret, .nominal => return current,
                },
                .assign_low_level => |s| {
                    if (s.op != .bool_likely) return current;
                    const args = self.store.getLocalSpan(s.args);
                    if (GuardedList.borrowLen(args) != 1) return current;
                    current = GuardedList.at(args, 0);
                },
                .init_uninitialized, .assign_literal, .assign_call, .assign_call_erased, .assign_packed_erased_fn, .assign_list, .assign_struct, .assign_tag, .store_struct, .store_tag, .set_local, .dyn, .debug, .expect, .expect_err, .runtime_error, .comptime_exhaustiveness_failed, .incref, .decref, .decref_if_initialized, .free, .switch_stmt, .switch_initialized_payload, .str_match, .str_match_set, .join, .jump, .ret, .crash => return current,
            }
        }
        return current;
    }

    /// The literal a local holds when its single definition is an integer
    /// literal.
    fn literalOf(self: *Pass, defs: *const collections.DenseMap(LocalId, collections.OptionalId(CFStmtId)), local: LocalId) ?i128 {
        const definition = (defs.get(local) orelse return null).get() orelse return null;
        switch (self.store.getCFStmtImmediate(definition).*) {
            .assign_literal => |s| return switch (s.value) {
                .i64_literal => |lit| lit.value,
                .i128_literal => |lit_id| blk_lit: {
                    const lit = self.store.stmtRow(lit_id);
                    break :blk_lit lit.value;
                },
                .f64_literal, .f32_literal, .dec_literal, .str_literal, .bytes_literal, .proc_ref, .static_data => null,
            },
            .init_uninitialized, .assign_ref, .assign_call, .assign_call_erased, .assign_packed_erased_fn, .assign_low_level, .assign_list, .assign_struct, .assign_tag, .store_struct, .store_tag, .set_local, .dyn, .debug, .expect, .expect_err, .runtime_error, .comptime_exhaustiveness_failed, .incref, .decref, .decref_if_initialized, .free, .switch_stmt, .switch_initialized_payload, .str_match, .str_match_set, .join, .jump, .ret, .crash => return null,
        }
    }

    /// The relation under which the loop continues, on the counter side.
    const Continue = enum { ne, lt, gt };

    /// A bound on the loop's remaining iterations, or null when the loop's
    /// shape does not give one.
    ///
    /// The loop head tests one `u64` parameter `c` against `n`, a literal or
    /// a value the body never defines, before anything else branches, and
    /// exactly one arm of that test can reach a back edge, counting jumps
    /// into joins declared in the body: the loop continues while `c != n`,
    /// `c < n` or `c > n`. Every back edge writes `c` from `c + 1` or
    /// `c - 1`, all in the direction that approaches `n`, and nothing else in
    /// the body defines `c`. The remaining iterations are then exactly
    /// `|c - n|` at the head, and no append site lies before the test, so an
    /// iteration that exits performs none.
    fn tripBound(self: *Pass, loop_stmt: CFStmtId) ResourceError!?TripBound {
        const allocator = self.allocator;
        const join = self.store.getCFStmtImmediate(loop_stmt).join;
        const params = self.store.getLocalSpan(join.params);

        // Single definitions in the body (null once a local has several),
        // the counter writes on back edges, and the back-edge count.
        var defs = collections.DenseMap(LocalId, collections.OptionalId(CFStmtId)).init(allocator);
        defer defs.deinit();
        var writes = std.ArrayList(CFStmtId).empty;
        defer writes.deinit(allocator);
        var inner_joins = collections.DenseMap(LIR.JoinPointId, CFStmtId).init(allocator);
        defer inner_joins.deinit();
        var back_edges: u32 = 0;
        {
            var stmts = try body_clone.ReachableStmts.initWithScratch(self.store, join.body, self.analysis);
            defer stmts.deinit();
            while (try stmts.next()) |stmt_id| {
                switch (self.store.getCFStmtImmediate(stmt_id).*) {
                    inline .init_uninitialized, .assign_ref, .assign_literal, .assign_call, .assign_call_erased, .assign_packed_erased_fn, .assign_low_level, .assign_list, .assign_struct, .assign_tag => |st| {
                        const entry = try defs.getOrPut(st.target);
                        entry.value_ptr.* = if (entry.found_existing) .none else .some(stmt_id);
                    },
                    inline .store_struct, .store_tag => |st| {
                        const entry = try defs.getOrPut(st.dest);
                        entry.value_ptr.* = if (entry.found_existing) .none else .some(stmt_id);
                    },
                    .dyn => |st| if (st.target) |target| {
                        const entry = try defs.getOrPut(target);
                        entry.value_ptr.* = if (entry.found_existing) .none else .some(stmt_id);
                    },
                    .set_local => |st| {
                        try defs.put(st.target, .none);
                        if (st.mode == .initialize_join_param) try writes.append(allocator, stmt_id);
                    },
                    .join => |inner| {
                        try inner_joins.put(inner.id, inner.body);
                        const inner_params = self.store.getLocalSpan(inner.params);
                        for (0..GuardedList.borrowLen(inner_params)) |i| try defs.put(GuardedList.at(inner_params, i), .none);
                    },
                    .jump => |jump| if (jump.target == join.id) {
                        back_edges += 1;
                    },
                    .debug, .expect, .expect_err, .runtime_error, .comptime_exhaustiveness_failed, .incref, .decref, .decref_if_initialized, .free, .switch_stmt, .switch_initialized_payload, .str_match, .str_match_set, .ret, .crash => {},
                }
            }
        }
        if (back_edges == 0) return null;

        // The head test: the first switch reached from the body along the
        // fall-through chain, with no append site before it.
        var current = join.body;
        const test_stmt = while (true) {
            switch (self.store.getCFStmtImmediate(current).*) {
                .switch_stmt => break current,
                .join => |inner| {
                    if (self.append_sites.contains(current)) return null;
                    current = inner.remainder;
                },
                inline .assign_ref, .assign_literal, .init_uninitialized, .assign_low_level, .assign_list, .assign_struct, .assign_tag, .store_struct, .store_tag, .set_local, .debug, .expect, .incref, .decref, .decref_if_initialized, .free => |st| current = st.next,
                .assign_call, .assign_call_erased, .assign_packed_erased_fn, .dyn, .switch_initialized_payload, .str_match, .str_match_set, .jump, .ret, .crash, .expect_err, .runtime_error, .comptime_exhaustiveness_failed => return null,
            }
        };
        const test_switch = self.store.getCFStmtImmediate(test_stmt).switch_stmt;
        const branches = self.store.getCFSwitchBranches(test_switch.branches);
        if (GuardedList.borrowLen(branches) != 1) return null;
        const branch = GuardedList.at(branches, 0);
        if (branch.value > 1) return null;
        const branch_continues = (try self.passEnds(loop_stmt, &inner_joins, branch.body, .at)).back_edge;
        const default_continues = (try self.passEnds(loop_stmt, &inner_joins, test_switch.default_branch, .at)).back_edge;
        if (branch_continues == default_continues) return null;
        // The condition value under which the loop continues.
        var continue_when_true = if (branch_continues) branch.value == 1 else branch.value == 0;

        // The comparison the condition denotes, through aliases, markers and
        // negations (`!=` lowers as the negation of an equality).
        var cond_root = self.aliasRoot(&defs, test_switch.cond);
        var cond_def = (defs.get(cond_root) orelse return null).get() orelse return null;
        var negations: usize = 0;
        while (negations < 8) : (negations += 1) {
            const negation = switch (self.store.getCFStmtImmediate(cond_def).*) {
                .assign_low_level => |st| if (st.op == .bool_not) st else break,
                .init_uninitialized, .assign_ref, .assign_literal, .assign_call, .assign_call_erased, .assign_packed_erased_fn, .assign_list, .assign_struct, .assign_tag, .store_struct, .store_tag, .set_local, .dyn, .debug, .expect, .expect_err, .runtime_error, .comptime_exhaustiveness_failed, .incref, .decref, .decref_if_initialized, .free, .switch_stmt, .switch_initialized_payload, .str_match, .str_match_set, .join, .jump, .ret, .crash => break,
            };
            const negation_args = self.store.getLocalSpan(negation.args);
            if (GuardedList.borrowLen(negation_args) != 1) return null;
            continue_when_true = !continue_when_true;
            cond_root = self.aliasRoot(&defs, GuardedList.at(negation_args, 0));
            cond_def = (defs.get(cond_root) orelse return null).get() orelse return null;
        }
        const compare = switch (self.store.getCFStmtImmediate(cond_def).*) {
            .assign_low_level => |st| st,
            .init_uninitialized, .assign_ref, .assign_literal, .assign_call, .assign_call_erased, .assign_packed_erased_fn, .assign_list, .assign_struct, .assign_tag, .store_struct, .store_tag, .set_local, .dyn, .debug, .expect, .expect_err, .runtime_error, .comptime_exhaustiveness_failed, .incref, .decref, .decref_if_initialized, .free, .switch_stmt, .switch_initialized_payload, .str_match, .str_match_set, .join, .jump, .ret, .crash => return null,
        };
        const compare_args = self.store.getLocalSpan(compare.args);
        if (GuardedList.borrowLen(compare_args) != 2) return null;
        const lhs = self.aliasRoot(&defs, GuardedList.at(compare_args, 0));
        const rhs = self.aliasRoot(&defs, GuardedList.at(compare_args, 1));
        var counter: LocalId = undefined;
        var other: LocalId = undefined;
        var counter_on_left = true;
        if (isLoopParam(params, lhs) and self.store.getLocal(lhs).layout_idx == .u64) {
            counter = lhs;
            other = rhs;
        } else if (isLoopParam(params, rhs) and self.store.getLocal(rhs).layout_idx == .u64) {
            counter = rhs;
            other = lhs;
            counter_on_left = false;
        } else return null;
        // `other` is a literal or a value the body never defines.
        const limit: @FieldType(TripBound, "limit") = if (self.literalOf(&defs, other)) |value|
            .{ .literal = value }
        else if (defs.contains(other) or isLoopParam(params, other))
            return null
        else
            .{ .local = other };
        // The relation on the counter's side under which the loop continues.
        const relation: Continue = if (compare.op == .num_is_eq)
            (if (continue_when_true) return null else .ne)
        else if (compare.op == .num_is_lt)
            (if (!continue_when_true) return null else if (counter_on_left) .lt else .gt)
        else if (compare.op == .num_is_gt)
            (if (!continue_when_true) return null else if (counter_on_left) .gt else .lt)
        else
            return null;

        // Every back edge writes the counter from a step of one, all the
        // same direction, and the body defines it nowhere else.
        var direction: ?@FieldType(TripBound, "direction") = null;
        var counter_writes: u32 = 0;
        for (writes.items) |write_stmt| {
            const write = self.store.getCFStmtImmediate(write_stmt).set_local;
            if (write.target != counter) continue;
            const jump_stmt = self.jumpAfter(write.next) orelse return null;
            if (self.store.getCFStmtImmediate(jump_stmt).jump.target != join.id) return null;
            counter_writes += 1;
            const value_root = self.aliasRoot(&defs, write.value);
            const value_def = (defs.get(value_root) orelse return null).get() orelse return null;
            const step = switch (self.store.getCFStmtImmediate(value_def).*) {
                .assign_low_level => |st| st,
                .init_uninitialized, .assign_ref, .assign_literal, .assign_call, .assign_call_erased, .assign_packed_erased_fn, .assign_list, .assign_struct, .assign_tag, .store_struct, .store_tag, .set_local, .dyn, .debug, .expect, .expect_err, .runtime_error, .comptime_exhaustiveness_failed, .incref, .decref, .decref_if_initialized, .free, .switch_stmt, .switch_initialized_payload, .str_match, .str_match_set, .join, .jump, .ret, .crash => return null,
            };
            const step_direction: @FieldType(TripBound, "direction") = if (step.op == .num_int_add_wrap or step.op == .num_int_add_crash_on_overflow or step.op == .num_int_add_proven_cannot_overflow)
                .up
            else if (step.op == .num_int_sub_wrap or step.op == .num_int_sub_crash_on_overflow or step.op == .num_int_sub_proven_cannot_overflow)
                .down
            else
                return null;
            const step_args = self.store.getLocalSpan(step.args);
            if (GuardedList.borrowLen(step_args) != 2) return null;
            const step_lhs = self.aliasRoot(&defs, GuardedList.at(step_args, 0));
            const step_rhs = GuardedList.at(step_args, 1);
            if (step_lhs != counter) return null;
            if ((self.literalOf(&defs, step_rhs) orelse return null) != 1) return null;
            if (direction) |known| {
                if (known != step_direction) return null;
            } else direction = step_direction;
        }
        if (counter_writes != back_edges) return null;
        if (defs.get(counter)) |definition| {
            // The counter's only definitions in the body are the back-edge
            // writes; a direct assignment would step it out of the bound.
            if (definition != .none) return null;
        }
        var direct_defs: u32 = 0;
        {
            var stmts = try body_clone.ReachableStmts.initWithScratch(self.store, join.body, self.analysis);
            defer stmts.deinit();
            while (try stmts.next()) |stmt_id| {
                switch (self.store.getCFStmtImmediate(stmt_id).*) {
                    inline .init_uninitialized, .assign_ref, .assign_literal, .assign_call, .assign_call_erased, .assign_packed_erased_fn, .assign_low_level, .assign_list, .assign_struct, .assign_tag => |st| if (st.target == counter) {
                        direct_defs += 1;
                    },
                    .set_local => |st| if (st.target == counter and st.mode != .initialize_join_param) {
                        direct_defs += 1;
                    },
                    .dyn => |st| if (st.target == counter) {
                        direct_defs += 1;
                    },
                    .join => |inner| {
                        const inner_params = self.store.getLocalSpan(inner.params);
                        for (0..GuardedList.borrowLen(inner_params)) |i| {
                            if (GuardedList.at(inner_params, i) == counter) direct_defs += 1;
                        }
                    },
                    .store_struct, .store_tag, .debug, .expect, .expect_err, .runtime_error, .comptime_exhaustiveness_failed, .incref, .decref, .decref_if_initialized, .free, .switch_stmt, .switch_initialized_payload, .str_match, .str_match_set, .jump, .ret, .crash => {},
                }
            }
        }
        if (direct_defs != 0) return null;
        const resolved = direction orelse return null;
        // The counter must approach the limit: down toward a limit it stays
        // above, up toward one it stays below.
        switch (relation) {
            .ne => {},
            .lt => if (resolved != .up) return null,
            .gt => if (resolved != .down) return null,
        }
        return .{ .counter = counter, .direction = resolved, .limit = limit };
    }

    fn isLoopParam(params: anytype, local: LocalId) bool {
        for (0..GuardedList.borrowLen(params)) |i| {
            if (GuardedList.at(params, i) == local) return true;
        }
        return false;
    }

    /// Split one promoted loop into a head that dispatches on its slack and
    /// a nested copy of its body whose appends carry no check.
    fn versionSlackLoop(self: *Pass, proc_body: CFStmtId, loop_stmt: CFStmtId, bound: TripBound, max_join_id: *u32, new_locals: *std.ArrayList(LocalId)) ResourceError!void {
        const origin = promoteOrigin(self.store.stmtOrigin(loop_stmt));
        const allocator = self.allocator;
        const join = self.store.getCFStmtImmediate(loop_stmt).join;
        const chains = self.slack_loops.get(loop_stmt).?.chains.items;

        // What the loop runs only after it has exited stays out of the copy:
        // both versions continue into the same statements.
        var exits = std.ArrayList(body_clone.LoopExit).empty;
        defer exits.deinit(allocator);
        try body_clone.shareLoopExits(self.store, join, proc_body, max_join_id, self.analysis, allocator, &exits, new_locals, origin.kind);

        var renamable = try body_clone.renamableBodyLocals(self.store, join.body, proc_body, self.analysis, allocator);
        defer renamable.deinit();
        body_clone.keepExitParams(self.store, exits.items, &renamable);

        const fast_id: LIR.JoinPointId = @fromBackingInt(@intCast(max_join_id.*));
        max_join_id.* += 1;
        const rewriter = SlackVersionRewriter{
            .loop_id = join.id,
            .fast_id = fast_id,
            .sites = &self.append_sites,
            .renamable = &renamable,
            .join_map = collections.DenseMap(LIR.JoinPointId, LIR.JoinPointId).init(allocator),
            .max_join_id = max_join_id,
        };
        var cloner = try body_clone.BodyCloner(SlackVersionRewriter).initWithAllocator(self.store, rewriter, allocator);
        defer cloner.deinit();
        defer cloner.rewriter.join_map.deinit();
        const body_copy = try cloner.cloneStmt(join.body);
        try new_locals.appendSlice(allocator, cloner.new_locals.items);

        const back = try self.store.addCFStmt(.{ .jump = .{ .target = fast_id } }, origin);
        const fast_loop = try self.store.addCFStmt(.{ .join = .{
            .id = fast_id,
            .params = join.params,
            .body = body_copy,
            .remainder = back,
        } }, origin);

        // The remaining iterations: `counter - limit` going down, `limit -
        // counter` going up. A counter past its limit wraps to a count no
        // slack covers, which sends that entry to the checked body.
        const remaining = try self.freshLocal(.u64, new_locals);
        const limit_local: LocalId = switch (bound.limit) {
            .local => |local| local,
            .literal => try self.freshLocal(.u64, new_locals),
        };

        // Dispatch, innermost chain first: every chain's remaining slack must
        // cover the appends the rest of the loop can perform on it. A chain
        // that does not fit takes the body as promoted.
        var head = fast_loop;
        var index = chains.len;
        while (index > 0) {
            index -= 1;
            head = try self.emitChainFits(chains[index], remaining, head, join.body, new_locals, origin);
        }
        const operands: [2]LocalId = switch (bound.direction) {
            .down => .{ bound.counter, limit_local },
            .up => .{ limit_local, bound.counter },
        };
        head = try self.store.addCFStmt(.{ .assign_low_level = .{
            .target = remaining,
            .op = .num_int_sub_wrap,
            .rc_effect = try self.store.addRcEffect(LowLevelOp.num_int_sub_wrap.rcEffect()),
            .args = try self.store.addLocalSpan(&operands),
            .next = head,
        } }, origin);
        if (bound.limit == .literal) {
            head = try self.store.addCFStmt(.{ .assign_literal = .{
                .target = limit_local,
                .value = .{ .i128_literal = try self.store.addStmtRow(LIR.I128Literal, .{ .value = bound.limit.literal, .layout_idx = .u64 }) },
                .next = head,
            } }, origin);
        }
        const loop_body = try body_clone.declareLoopExits(self.store, exits.items, head, origin);
        self.store.getCFStmtPtr(loop_stmt).join.body = loop_body;
    }

    /// Emit the dispatch for one chain, continuing at `fits` when its spare
    /// capacity covers the appends the rest of the loop can perform on it
    /// and at `slow` otherwise, returning the head statement:
    ///
    /// ```text
    /// spare = limit - len(list)
    /// if spare >= exit_appends and (spare - exit_appends) / back_appends >= remaining { fits } else { slow }
    /// ```
    ///
    /// A comparison, subtraction, or division that cannot change the outcome
    /// is left out.
    fn emitChainFits(self: *Pass, chain: SlackChain, remaining: LocalId, fits: CFStmtId, slow: CFStmtId, new_locals: *std.ArrayList(LocalId), origin: LIR.StmtOrigin) ResourceError!CFStmtId {
        const len = try self.freshLocal(.u64, new_locals);
        const spare = try self.freshLocal(.u64, new_locals);
        var head = fits;
        if (chain.back_appends != 0) {
            const after_exits = if (chain.exit_appends != 0) try self.freshLocal(.u64, new_locals) else spare;
            const covers = try self.freshLocal(.bool, new_locals);
            head = try self.switchOn(covers, head, slow, origin);
            if (chain.back_appends > 1) {
                const covered = try self.freshLocal(.u64, new_locals);
                const divisor = try self.freshLocal(.u64, new_locals);
                head = try self.store.addLowLevelStmt(covers, .num_is_gte, &.{ covered, remaining }, head, origin);
                head = try self.store.addLowLevelStmt(covered, .num_div_trunc_by, &.{ after_exits, divisor }, head, origin);
                head = try self.literalU64(divisor, chain.back_appends, head, origin);
            } else {
                head = try self.store.addLowLevelStmt(covers, .num_is_gte, &.{ after_exits, remaining }, head, origin);
            }
            if (chain.exit_appends != 0) {
                const exits = try self.freshLocal(.u64, new_locals);
                head = try self.store.addLowLevelStmt(after_exits, .num_int_sub_wrap, &.{ spare, exits }, head, origin);
                head = try self.literalU64(exits, chain.exit_appends, head, origin);
            }
        }
        if (chain.exit_appends != 0) {
            // Checked first, so the subtraction above cannot wrap.
            const exits = try self.freshLocal(.u64, new_locals);
            const holds_exits = try self.freshLocal(.bool, new_locals);
            head = try self.switchOn(holds_exits, head, slow, origin);
            head = try self.store.addLowLevelStmt(holds_exits, .num_is_gte, &.{ spare, exits }, head, origin);
            head = try self.literalU64(exits, chain.exit_appends, head, origin);
        }
        head = try self.store.addLowLevelStmt(spare, .num_int_sub_wrap, &.{ chain.limit_param, len }, head, origin);
        return try self.store.addLowLevelStmt(len, .list_len, &.{chain.list_param}, head, origin);
    }

    fn switchOn(self: *Pass, cond: LocalId, on_true: CFStmtId, on_false: CFStmtId, origin: LIR.StmtOrigin) ResourceError!CFStmtId {
        const branches = try self.store.addCFSwitchBranches(&.{.{ .value = 1, .body = on_true }});
        return try self.store.addCFStmt(.{ .switch_stmt = .{
            .cond = cond,
            .branches = branches,
            .default_branch = on_false,
            .default_is_cold = true,
            .continuation = null,
        } }, origin);
    }

    fn literalU64(self: *Pass, target: LocalId, value: u32, next: CFStmtId, origin: LIR.StmtOrigin) ResourceError!CFStmtId {
        return try self.store.addCFStmt(.{ .assign_literal = .{
            .target = target,
            .value = .{ .i128_literal = try self.store.addStmtRow(LIR.I128Literal, .{ .value = value, .layout_idx = .u64 }) },
            .next = next,
        } }, origin);
    }

    fn containsLocal(locals: []const LocalId, local: LocalId) bool {
        for (locals) |candidate| {
            if (candidate == local) return true;
        }
        return false;
    }

    /// Split one promoted loop into a head that dispatches on its owned
    /// flags and a nested unique-only copy of its body.
    fn versionLoop(self: *Pass, proc_body: CFStmtId, loop_stmt: CFStmtId, max_join_id: *u32, new_locals: *std.ArrayList(LocalId)) ResourceError!void {
        const origin = promoteOrigin(self.store.stmtOrigin(loop_stmt));
        const allocator = self.allocator;
        const join = self.store.getCFStmtImmediate(loop_stmt).join;
        const version = self.loop_versions.getPtr(loop_stmt).?;
        const flags = version.owned_params.items;

        // What the loop runs only after it has exited stays out of the copy:
        // both versions continue into the same statements.
        var exits = std.ArrayList(body_clone.LoopExit).empty;
        defer exits.deinit(allocator);
        try body_clone.shareLoopExits(self.store, join, proc_body, max_join_id, self.analysis, allocator, &exits, new_locals, origin.kind);

        // Flags that may be zero inside the copy: measurements of lists the
        // chain did not carry, and every flag fed by one, to a fixpoint. The
        // loop's own flags are one throughout the copy, which is entered only
        // when they are and re-entered only by edges that keep them so.
        var non_static = collections.DenseMap(LocalId, void).init(allocator);
        defer non_static.deinit();
        {
            var changed = true;
            while (changed) {
                changed = false;
                var defs = self.owned_defs.iterator();
                while (defs.next()) |entry| {
                    const flag = entry.key_ptr.*;
                    if (non_static.contains(flag) or containsLocal(flags, flag)) continue;
                    for (entry.value_ptr.items) |def| {
                        const unknown = switch (def) {
                            .one => false,
                            .measured => true,
                            .local => |source| non_static.contains(source),
                        };
                        if (unknown) {
                            try non_static.put(flag, {});
                            changed = true;
                            break;
                        }
                    }
                }
            }
        }

        var retarget = collections.DenseMap(CFStmtId, void).init(allocator);
        defer retarget.deinit();
        {
            var edges = version.edge_values.iterator();
            while (edges.next()) |entry| {
                var keeps_flags = entry.value_ptr.items.len == flags.len;
                for (entry.value_ptr.items) |value| {
                    if (non_static.contains(value)) keeps_flags = false;
                }
                if (keeps_flags) try retarget.put(entry.key_ptr.*, {});
            }
        }
        var fold = collections.DenseMap(CFStmtId, void).init(allocator);
        defer fold.deinit();
        {
            var sites = self.set_dispatches.keyIterator();
            while (sites.next()) |site| {
                const cond = self.store.getCFStmtImmediate(site.*).switch_stmt.cond;
                if (!non_static.contains(cond)) try fold.put(site.*, {});
            }
        }

        // Queries in the body whose flag is one throughout the copy: the
        // copy states their answer, and a switch on a local only such a
        // query defines keeps the arm that answer selects. LIR initializes
        // a local on every path to a read, so within one pass through the
        // body the query runs before any switch on its result.
        var answered = collections.DenseMap(CFStmtId, void).init(allocator);
        defer answered.deinit();
        var known_one = collections.DenseMap(LocalId, void).init(allocator);
        defer known_one.deinit();
        if (self.answered_queries.count() != 0) {
            var stmts = try body_clone.ReachableStmts.initWithScratch(self.store, join.body, self.analysis);
            defer stmts.deinit();
            while (try stmts.next()) |stmt_id| {
                const query = self.answered_queries.get(stmt_id) orelse continue;
                if (non_static.contains(query.flag)) continue;
                try answered.put(stmt_id, {});
                if (query.sole_definition) try known_one.put(query.target, {});
            }
        }

        // The copy gets fresh locals for values that live entirely inside the
        // body, so its stores and loads never share a slot with the cold
        // arm's calls; everything else, the parameters included, is shared.
        var renamable = try body_clone.renamableBodyLocals(self.store, join.body, proc_body, self.analysis, allocator);
        defer renamable.deinit();
        body_clone.keepExitParams(self.store, exits.items, &renamable);

        const unique_id: LIR.JoinPointId = @fromBackingInt(@intCast(max_join_id.*));
        max_join_id.* += 1;
        const rewriter = VersionRewriter{
            .loop_id = join.id,
            .unique_id = unique_id,
            .retarget = &retarget,
            .fold = &fold,
            .answered = &answered,
            .known_one = &known_one,
            .renamable = &renamable,
            .join_map = collections.DenseMap(LIR.JoinPointId, LIR.JoinPointId).init(allocator),
            .max_join_id = max_join_id,
        };
        var cloner = try body_clone.BodyCloner(VersionRewriter).initWithAllocator(self.store, rewriter, allocator);
        defer cloner.deinit();
        defer cloner.rewriter.join_map.deinit();
        const body_copy = try cloner.cloneStmt(join.body);
        try new_locals.appendSlice(allocator, cloner.new_locals.items);

        const back = try self.store.addCFStmt(.{ .jump = .{ .target = unique_id } }, origin);
        const unique_loop = try self.store.addCFStmt(.{ .join = .{
            .id = unique_id,
            .params = join.params,
            .body = body_copy,
            .remainder = back,
        } }, origin);

        // Dispatch on the conjunction of the flags; a shared entry takes the
        // cold arm, which is the body as promoted.
        var combined = std.ArrayList(LocalId).empty;
        defer combined.deinit(allocator);
        for (1..flags.len) |_| try combined.append(allocator, try self.freshLocal(.u64, new_locals));
        const cond = if (combined.items.len == 0) flags[0] else combined.items[combined.items.len - 1];
        const branches = try self.store.addCFSwitchBranches(&.{.{ .value = 1, .body = unique_loop }});
        var head = try self.store.addCFStmt(.{ .switch_stmt = .{
            .cond = cond,
            .branches = branches,
            .default_branch = join.body,
            .default_is_cold = true,
            .continuation = null,
        } }, origin);
        var index = combined.items.len;
        while (index > 0) {
            index -= 1;
            const left = if (index == 0) flags[0] else combined.items[index - 1];
            head = try self.store.addCFStmt(.{ .assign_low_level = .{
                .target = combined.items[index],
                .op = .num_bitwise_and,
                .rc_effect = try self.store.addRcEffect(LowLevelOp.num_bitwise_and.rcEffect()),
                .args = try self.store.addLocalSpan(&.{ left, flags[index + 1] }),
                .next = head,
            } }, origin);
        }
        const loop_body = try body_clone.declareLoopExits(self.store, exits.items, head, origin);
        self.store.getCFStmtPtr(loop_stmt).join.body = loop_body;
    }
};

/// Origin of a statement this pass produces for, or in place of, `anchor`.
fn promoteOrigin(anchor: LIR.StmtOrigin) LIR.StmtOrigin {
    var origin = anchor;
    origin.kind = .loop_append_promote;
    return origin;
}

/// Clones a promoted loop body into its unique-only copy: nested joins get
/// fresh ids, back edges that keep the flags at one return to the copy,
/// set-site dispatches whose flag is one collapse to the unchecked store,
/// and ownership queries whose flag is one become that answer, with each
/// switch on such an answer collapsing to the arm it selects.
const VersionRewriter = struct {
    loop_id: LIR.JoinPointId,
    unique_id: LIR.JoinPointId,
    retarget: *const collections.DenseMap(CFStmtId, void),
    fold: *const collections.DenseMap(CFStmtId, void),
    /// Query statements the copy answers with one.
    answered: *const collections.DenseMap(CFStmtId, void),
    /// Locals that hold one wherever the copy reads them.
    known_one: *const collections.DenseMap(LocalId, void),
    renamable: *const collections.DenseMap(LocalId, void),
    join_map: collections.DenseMap(LIR.JoinPointId, LIR.JoinPointId),
    max_join_id: *u32,

    /// Preserve by default, including locals mentioned only by metadata.
    /// Only explicit body-local definitions authorize a fresh clone local.
    pub fn preserveLocal(self: *VersionRewriter, local: LocalId) bool {
        return !self.renamable.contains(local);
    }

    pub fn cloneRet(_: *VersionRewriter, cloner: anytype, value: LocalId, origin: LIR.StmtOrigin) ResourceError!CFStmtId {
        return try cloner.store.addCFStmt(.{ .ret = .{ .value = try cloner.mapLocal(value) } }, origin);
    }

    pub fn interceptStmt(self: *VersionRewriter, cloner: anytype, old_id: CFStmtId, stmt: LIR.CFStmt, origin: LIR.StmtOrigin) ResourceError!body_clone.Intercept {
        switch (stmt) {
            .join => |s| {
                const fresh: LIR.JoinPointId = @fromBackingInt(@intCast(self.max_join_id.*));
                self.max_join_id.* += 1;
                try self.join_map.put(s.id, fresh);
                return body_clone.Intercept.two(s.body, s.remainder);
            },
            .jump => |s| {
                const target = if (s.target == self.loop_id)
                    (if (self.retarget.contains(old_id)) self.unique_id else self.loop_id)
                else
                    (self.join_map.get(s.target) orelse s.target);
                return .{ .done = try cloner.store.addCFStmt(.{ .jump = .{ .target = target } }, origin) };
            },
            .switch_stmt => |s| {
                const branches = cloner.store.getCFSwitchBranches(s.branches);
                if (self.fold.contains(old_id)) return body_clone.Intercept.one(GuardedList.at(branches, 0).body);
                if (!self.known_one.contains(s.cond)) return .none;
                for (0..GuardedList.borrowLen(branches)) |i| {
                    const branch = GuardedList.at(branches, i);
                    if (branch.value == 1) return body_clone.Intercept.one(branch.body);
                }
                return body_clone.Intercept.one(s.default_branch);
            },
            .assign_low_level => |s| {
                if (!self.answered.contains(old_id)) return .none;
                return body_clone.Intercept.one(s.next);
            },
            .init_uninitialized,
            .assign_ref,
            .assign_literal,
            .assign_call,
            .assign_call_erased,
            .assign_packed_erased_fn,
            .assign_list,
            .assign_struct,
            .assign_tag,
            .store_struct,
            .store_tag,
            .set_local,
            .dyn,
            .debug,
            .expect,
            .expect_err,
            .runtime_error,
            .comptime_exhaustiveness_failed,
            .incref,
            .decref,
            .decref_if_initialized,
            .free,
            .switch_initialized_payload,
            .str_match,
            .str_match_set,
            .ret,
            .crash,
            => return .none,
        }
    }

    pub fn finishIntercept(
        self: *VersionRewriter,
        cloner: anytype,
        _: CFStmtId,
        stmt: LIR.CFStmt,
        origin: LIR.StmtOrigin,
        cloned: []const CFStmtId,
    ) ResourceError!CFStmtId {
        switch (stmt) {
            .join => |s| return try cloner.store.addCFStmt(.{ .join = .{
                .id = self.join_map.get(s.id).?,
                .params = try cloner.mapLocalSpan(s.params),
                .body = cloned[0],
                .remainder = cloned[1],
                .extra = try cloner.mapJoinExtra(s.extra),
            } }, origin),
            .switch_stmt => return cloned[0],
            .assign_low_level => |s| {
                const target = try cloner.mapLocal(s.target);
                return try cloner.store.addCFStmt(.{ .assign_literal = .{
                    .target = target,
                    .value = .{ .i64_literal = .{ .value = 1, .layout_idx = cloner.store.getLocal(target).layout_idx } },
                    .next = cloned[0],
                } }, origin);
            },
            .init_uninitialized, .assign_ref, .assign_literal, .assign_call, .assign_call_erased, .assign_packed_erased_fn, .assign_list, .assign_struct, .assign_tag, .store_struct, .store_tag, .set_local, .dyn, .debug, .expect, .expect_err, .runtime_error, .comptime_exhaustiveness_failed, .incref, .decref, .decref_if_initialized, .free, .switch_initialized_payload, .str_match, .str_match_set, .jump, .ret, .crash => unreachable, // interceptStmt returns children only for join, switch_stmt and an answered query
        }
    }
};

/// Clones a promoted loop body into its slack-versioned copy: nested joins
/// get fresh ids, every back edge returns to the copy, and each append site
/// of the loop collapses to the unchecked append with its slack carried
/// through, since the head proved the slack covers every remaining append.
const SlackVersionRewriter = struct {
    loop_id: LIR.JoinPointId,
    fast_id: LIR.JoinPointId,
    sites: *const collections.DenseMap(CFStmtId, AppendSite),
    renamable: *const collections.DenseMap(LocalId, void),
    join_map: collections.DenseMap(LIR.JoinPointId, LIR.JoinPointId),
    max_join_id: *u32,

    pub fn preserveLocal(self: *SlackVersionRewriter, local: LocalId) bool {
        return !self.renamable.contains(local);
    }

    pub fn cloneRet(_: *SlackVersionRewriter, cloner: anytype, value: LocalId, origin: LIR.StmtOrigin) ResourceError!CFStmtId {
        return try cloner.store.addCFStmt(.{ .ret = .{ .value = try cloner.mapLocal(value) } }, origin);
    }

    pub fn interceptStmt(self: *SlackVersionRewriter, cloner: anytype, old_id: CFStmtId, stmt: LIR.CFStmt, origin: LIR.StmtOrigin) ResourceError!body_clone.Intercept {
        switch (stmt) {
            .join => |s| {
                // Every append site the body holds belongs to a chain the
                // head checked: the body is copied only when all of them fit.
                if (self.sites.get(old_id)) |site| return body_clone.Intercept.one(site.next);
                const fresh: LIR.JoinPointId = @fromBackingInt(@intCast(self.max_join_id.*));
                self.max_join_id.* += 1;
                try self.join_map.put(s.id, fresh);
                return body_clone.Intercept.two(s.body, s.remainder);
            },
            .jump => |s| {
                const target = if (s.target == self.loop_id) self.fast_id else (self.join_map.get(s.target) orelse s.target);
                return .{ .done = try cloner.store.addCFStmt(.{ .jump = .{ .target = target } }, origin) };
            },
            .init_uninitialized,
            .assign_ref,
            .assign_literal,
            .assign_call,
            .assign_call_erased,
            .assign_packed_erased_fn,
            .assign_low_level,
            .assign_list,
            .assign_struct,
            .assign_tag,
            .store_struct,
            .store_tag,
            .set_local,
            .dyn,
            .debug,
            .expect,
            .expect_err,
            .runtime_error,
            .comptime_exhaustiveness_failed,
            .incref,
            .decref,
            .decref_if_initialized,
            .free,
            .switch_stmt,
            .switch_initialized_payload,
            .str_match,
            .str_match_set,
            .ret,
            .crash,
            => return .none,
        }
    }

    pub fn finishIntercept(
        self: *SlackVersionRewriter,
        cloner: anytype,
        old_id: CFStmtId,
        stmt: LIR.CFStmt,
        origin: LIR.StmtOrigin,
        cloned: []const CFStmtId,
    ) ResourceError!CFStmtId {
        const s = switch (stmt) {
            .join => |join| join,
            .init_uninitialized, .assign_ref, .assign_literal, .assign_call, .assign_call_erased, .assign_packed_erased_fn, .assign_low_level, .assign_list, .assign_struct, .assign_tag, .store_struct, .store_tag, .set_local, .dyn, .debug, .expect, .expect_err, .runtime_error, .comptime_exhaustiveness_failed, .incref, .decref, .decref_if_initialized, .free, .switch_stmt, .switch_initialized_payload, .str_match, .str_match_set, .jump, .ret, .crash => unreachable, // interceptStmt returns children only for join
        };
        if (self.sites.get(old_id)) |site| {
            var next = cloned[0];
            if (site.owned_out) |flag| {
                next = try cloner.store.addCFStmt(.{ .assign_literal = .{
                    .target = try cloner.mapLocal(flag),
                    .value = .{ .i64_literal = .{ .value = 1, .layout_idx = .u64 } },
                    .next = next,
                } }, origin);
            }
            next = try cloner.store.addCFStmt(.{ .assign_ref = .{
                .target = try cloner.mapLocal(site.slack_out),
                .op = .local(try cloner.mapLocal(site.slack_in)),
                .next = next,
            } }, origin);
            return try cloner.store.addCFStmt(.{ .assign_low_level = .{
                .target = try cloner.mapLocal(site.target),
                .op = .list_append_unsafe,
                .rc_effect = try cloner.store.addRcEffect(LowLevelOp.list_append_unsafe.rcEffect()),
                .args = try cloner.store.addLocalSpan(&.{ try cloner.mapLocal(site.list), try cloner.mapLocal(site.elem) }),
                .next = next,
            } }, origin);
        }
        return try cloner.store.addCFStmt(.{ .join = .{
            .id = self.join_map.get(s.id).?,
            .params = try cloner.mapLocalSpan(s.params),
            .body = cloned[0],
            .remainder = cloned[1],
            .extra = try cloner.mapJoinExtra(s.extra),
        } }, origin);
    }
};

// Tests

const testing = std.testing;

fn testEdge(store: *LirStore, source: LocalId, target: LocalId) Allocator.Error!Edge {
    const ret = try store.addCFStmt(.{ .ret = .{ .value = target } }, .test_fixture);
    const stmt = try store.addCFStmt(.{ .assign_ref = .{
        .target = target,
        .op = .local(source),
        .next = ret,
    } }, .test_fixture);
    return .{ .kind = .alias, .stmt = stmt, .source = source, .target = target };
}

test "promote carrier index handles empty acyclic and cyclic graphs exactly" {
    var store = LirStore.init(testing.allocator);
    defer store.deinit();
    const root = try store.addLocal(.{ .layout_idx = .u8 });
    const a = try store.addLocal(.{ .layout_idx = .u8 });
    const b = try store.addLocal(.{ .layout_idx = .u8 });
    const c = try store.addLocal(.{ .layout_idx = .u8 });
    const cases = [_]struct { edges: []const Edge, vertices: usize, visits: usize }{
        .{ .edges = &.{}, .vertices = 1, .visits = 0 },
        .{ .edges = &.{try testEdge(&store, a, b)}, .vertices = 1, .visits = 0 },
        .{ .edges = &.{try testEdge(&store, root, root)}, .vertices = 1, .visits = 1 },
        .{ .edges = &.{ try testEdge(&store, a, root), try testEdge(&store, root, a) }, .vertices = 2, .visits = 2 },
        .{ .edges = &.{ try testEdge(&store, a, c), try testEdge(&store, b, c), try testEdge(&store, root, a), try testEdge(&store, root, b) }, .vertices = 4, .visits = 4 },
    };
    for (cases) |case| {
        var index = try EdgeIndex.init(testing.allocator, case.edges);
        defer index.deinit(testing.allocator);
        var carriers = collections.DenseMap(LocalId, void).init(testing.allocator);
        defer carriers.deinit();
        try testing.expectEqual(case.visits, try index.closure(testing.allocator, case.edges, root, &carriers));
        try testing.expectEqual(case.vertices, carriers.count());
    }
}

test "promote carrier index visits reverse ordered edges once and excludes unrelated chains" {
    const n = 2048;
    var store = LirStore.init(testing.allocator);
    defer store.deinit();
    const nodes = try testing.allocator.alloc(LocalId, 2 * n + 2);
    defer testing.allocator.free(nodes);
    for (nodes) |*node| node.* = try store.addLocal(.{ .layout_idx = .u8 });
    var edges = std.ArrayList(Edge).empty;
    defer edges.deinit(testing.allocator);
    for (0..n) |i| {
        try edges.append(testing.allocator, try testEdge(&store, nodes[n - i - 1], nodes[n - i]));
        try edges.append(testing.allocator, try testEdge(&store, nodes[2 * n - i], nodes[2 * n - i + 1]));
    }
    try edges.append(testing.allocator, try testEdge(&store, nodes[n], nodes[0]));
    var index = try EdgeIndex.init(testing.allocator, edges.items);
    defer index.deinit(testing.allocator);
    var carriers = collections.DenseMap(LocalId, void).init(testing.allocator);
    defer carriers.deinit();
    try testing.expectEqual(n + 1, try index.closure(testing.allocator, edges.items, nodes[0], &carriers));
    try testing.expectEqual(n + 1, carriers.count());
    for (nodes[0 .. n + 1]) |node| try testing.expect(carriers.contains(node));
    try testing.expect(!carriers.contains(nodes[n + 1]));
}

/// Whether some statement reachable from `body` jumps to `id`.
fn jumpsReachableFrom(store: *LirStore, body: CFStmtId, id: LIR.JoinPointId) Allocator.Error!bool {
    var stmts = try body_clone.ReachableStmts.init(store, body);
    defer stmts.deinit();
    while (try stmts.next()) |stmt_id| {
        switch (store.getCFStmtImmediate(stmt_id).*) {
            .jump => |jump| if (jump.target == id) return true,
            .init_uninitialized, .assign_ref, .assign_literal, .assign_call, .assign_call_erased, .assign_packed_erased_fn, .assign_low_level, .assign_list, .assign_struct, .assign_tag, .store_struct, .store_tag, .set_local, .dyn, .debug, .expect, .expect_err, .runtime_error, .comptime_exhaustiveness_failed, .incref, .decref, .decref_if_initialized, .free, .switch_stmt, .switch_initialized_payload, .str_match, .str_match_set, .join, .ret, .crash => {},
        }
    }
    return false;
}

/// Compare the once-only scan against the original subtree definition, not
/// another lexical-scope algorithm, and account for every visited statement.
fn expectLoopScan(f: *PromoteTest, body: CFStmtId, statements: usize, jumps: usize, loops: usize) (Allocator.Error || error{TestExpectedEqual})!void {
    var analysis = body_clone.AnalysisScratch.init(testing.allocator);
    defer analysis.deinit();
    var pass = Pass.init(testing.allocator);
    defer pass.deinit();
    pass.attach(&f.store, &f.layouts, &analysis, null);
    var scan = Pass.Scan{
        .total_uses = collections.DenseMap(LocalId, u32).init(testing.allocator),
        .tracked_uses = collections.DenseMap(LocalId, u32).init(testing.allocator),
        .param_join = collections.DenseMap(LocalId, CFStmtId).init(testing.allocator),
        .literals = collections.DenseMap(LocalId, u64).init(testing.allocator),
        .scalar_aliases = collections.DenseMap(LocalId, LocalId).init(testing.allocator),
        .dirty_targets = collections.DenseMap(LocalId, void).init(testing.allocator),
        .assigned_targets = collections.DenseMap(LocalId, u32).init(testing.allocator),
    };
    defer scan.deinit(testing.allocator);
    try pass.scanProc(body, &scan);
    try testing.expectEqual(statements, scan.statement_visits);
    try testing.expectEqual(jumps, scan.jump_visits);
    var found: usize = 0;
    for (scan.joins.items) |info| {
        const join = f.store.getCFStmtImmediate(info.stmt).join;
        try testing.expectEqual(try jumpsReachableFrom(&f.store, join.body, join.id), info.has_back_edge);
        found += @intFromBool(info.has_back_edge);
    }
    try testing.expectEqual(loops, found);
}

test "promote loop scan counts independent loops and remainder-only entries once" {
    var f = try PromoteTest.init(testing.allocator);
    defer f.deinit();
    const value = try f.store.addLocal(.{ .layout_idx = .u8 });
    const ret = try f.store.addCFStmt(.{ .ret = .{ .value = value } }, .test_fixture);
    try expectLoopScan(&f, ret, 1, 0, 0);
    var root = ret;
    const n = 128;
    for (0..n) |_| {
        const id = f.freshJoinPointId();
        const jump = try f.store.addCFStmt(.{ .jump = .{ .target = id } }, .test_fixture);
        root = try f.store.addCFStmt(.{ .join = .{
            .id = id,
            .params = LIR.LocalSpan.empty(),
            .body = jump,
            .remainder = root,
        } }, .test_fixture);
    }
    try expectLoopScan(&f, root, 2 * n + 1, n, n);

    // Each remainder enters its own join; its body only enters other joins.
    root = ret;
    for (0..n) |_| {
        const id = f.freshJoinPointId();
        const jump = try f.store.addCFStmt(.{ .jump = .{ .target = id } }, .test_fixture);
        root = try f.store.addCFStmt(.{ .join = .{
            .id = id,
            .params = LIR.LocalSpan.empty(),
            .body = root,
            .remainder = jump,
        } }, .test_fixture);
    }
    try expectLoopScan(&f, root, 2 * n + 1, n, 0);
}

test "promote loop scan counts nested loops with shared continuations once" {
    var f = try PromoteTest.init(testing.allocator);
    defer f.deinit();
    const value = try f.store.addLocal(.{ .layout_idx = .u8 });
    var root = try f.store.addCFStmt(.{ .ret = .{ .value = value } }, .test_fixture);
    const n = 128;
    for (0..n) |_| {
        const id = f.freshJoinPointId();
        const jump = try f.store.addCFStmt(.{ .jump = .{ .target = id } }, .test_fixture);
        const body = try f.store.addCFStmt(.{ .switch_stmt = .{
            .cond = value,
            .branches = try f.store.addCFSwitchBranches(&.{.{ .value = 1, .body = jump }}),
            .default_branch = root,
            .continuation = jump,
        } }, .test_fixture);
        root = try f.store.addCFStmt(.{ .join = .{
            .id = id,
            .params = LIR.LocalSpan.empty(),
            .body = body,
            .remainder = jump,
        } }, .test_fixture);
    }
    try expectLoopScan(&f, root, 3 * n + 1, n, n);

    // The inner join's body and remainder share an outer back edge.
    const outer_id = f.freshJoinPointId();
    const inner_id = f.freshJoinPointId();
    const jump = try f.store.addCFStmt(.{ .jump = .{ .target = outer_id } }, .test_fixture);
    const inner = try f.store.addCFStmt(.{ .join = .{
        .id = inner_id,
        .params = LIR.LocalSpan.empty(),
        .body = jump,
        .remainder = jump,
    } }, .test_fixture);
    const outer = try f.store.addCFStmt(.{ .join = .{
        .id = outer_id,
        .params = LIR.LocalSpan.empty(),
        .body = inner,
        .remainder = jump,
    } }, .test_fixture);
    try expectLoopScan(&f, outer, 3, 1, 1);
}

const PromoteTest = struct {
    store: LirStore,
    layouts: layout_mod.Store,
    list: layout_mod.Idx,
    next_join_point: u32 = 0,

    fn init(allocator: Allocator) Allocator.Error!PromoteTest {
        var layouts = try layout_mod.Store.init(allocator, .u64);
        errdefer layouts.deinit();
        const list = try layouts.insertList(.u8);
        return .{
            .store = LirStore.init(allocator),
            .layouts = layouts,
            .list = list,
        };
    }

    fn deinit(self: *PromoteTest) void {
        self.store.deinit();
        self.layouts.deinit();
    }

    fn freshJoinPointId(self: *PromoteTest) LIR.JoinPointId {
        const id: LIR.JoinPointId = @fromBackingInt(@intCast(self.next_join_point));
        self.next_join_point += 1;
        return id;
    }

    /// A checked-append helper in the fully lowered direct form:
    /// `append(list, elem) = list_append_unsafe(list_reserve_for_append(list, 1), elem)`.
    fn addAppendHelper(self: *PromoteTest) Allocator.Error!LIR.LirProcSpecId {
        const store = &self.store;
        const list_arg = try store.addLocal(.{ .layout_idx = self.list });
        const elem_arg = try store.addLocal(.{ .layout_idx = .u8 });
        const spare = try store.addLocal(.{ .layout_idx = .u64 });
        const reserved = try store.addLocal(.{ .layout_idx = self.list });
        const appended = try store.addLocal(.{ .layout_idx = self.list });

        const ret = try store.addCFStmt(.{ .ret = .{ .value = appended } }, .test_fixture);
        const unsafe_append = try store.addCFStmt(.{ .assign_low_level = .{
            .target = appended,
            .op = .list_append_unsafe,
            .rc_effect = try store.addRcEffect(LowLevelOp.list_append_unsafe.rcEffect()),
            .args = try store.addLocalSpan(&.{ reserved, elem_arg }),
            .next = ret,
        } }, .test_fixture);
        const reserve = try store.addCFStmt(.{ .assign_low_level = .{
            .target = reserved,
            .op = .list_reserve_for_append,
            .rc_effect = try store.addRcEffect(LowLevelOp.list_reserve_for_append.rcEffect()),
            .args = try store.addLocalSpan(&.{ list_arg, spare }),
            .next = unsafe_append,
        } }, .test_fixture);
        const spare_lit = try store.addCFStmt(.{ .assign_literal = .{
            .target = spare,
            .value = .{ .i128_literal = try store.addStmtRow(LIR.I128Literal, .{ .value = 1, .layout_idx = .u64 }) },
            .next = reserve,
        } }, .test_fixture);
        return try store.addProcSpec(.{
            .name = store.freshSyntheticSymbol(),
            .identity = LIR.ProcIdentity.forTest(99),
            .args = try store.addLocalSpan(&.{ list_arg, elem_arg }),
            .body = .some(spare_lit),
            .ret_layout = self.list,
        }, .none);
    }
};

/// Every procedure's helper classification, as the pass's on-demand
/// classifier computes it.
fn classifyEveryProc(store: *LirStore, allocator: Allocator) ResourceError!collections.DenseMap(LIR.LirProcSpecId, ?ProcKind) {
    var classifier = Pass.CalleeClassifier{
        .store = store,
        .allocator = allocator,
        .append_kind = collections.DenseMap(LIR.LirProcSpecId, ?ProcKind).init(allocator),
        .env = collections.DenseMap(LocalId, Pass.CalleeClassifier.Abstract).init(allocator),
        .provenance = collections.DenseMap(LocalId, usize).init(allocator),
    };
    defer classifier.env.deinit();
    defer classifier.provenance.deinit();
    errdefer classifier.append_kind.deinit();
    for (0..store.procSpecCount()) |i| {
        _ = try classifier.classifyProc(@fromBackingInt(@intCast(i)));
    }
    return classifier.append_kind;
}

test "promote summaries classify long forward helper chains and reject cycles" {
    var f = try PromoteTest.init(testing.allocator);
    defer f.deinit();
    const store = &f.store;
    var wrappers: [4096]LIR.LirProcSpecId = undefined;
    for (&wrappers) |*proc| {
        proc.* = try store.addProcSpec(.{
            .identity = LIR.ProcIdentity.forTest(@intCast(store.procSpecCount())),
            .name = store.freshSyntheticSymbol(),
            .args = LIR.LocalSpan.empty(),
            .body = .none,
            .ret_layout = f.list,
        }, .none);
    }
    const helper = try f.addAppendHelper();
    const args = store.getProcSpecImmediate(helper).args;
    const list_arg = GuardedList.at(store.getLocalSpan(args), 0);
    var helper_body = store.getProcSpecImmediate(helper).body.get().?;
    for (0..96) |_| {
        helper_body = try store.addCFStmt(.{ .assign_ref = .{
            .target = list_arg,
            .op = .local(list_arg),
            .next = helper_body,
        } }, .test_fixture);
    }
    store.getProcSpecPtr(helper).body = .some(helper_body);
    for (wrappers, 0..) |proc, i| {
        const result = try store.addLocal(.{ .layout_idx = f.list });
        const ret = try store.addCFStmt(.{ .ret = .{ .value = result } }, .test_fixture);
        const call = try store.addCFStmt(.{ .assign_call = .{
            .target = result,
            .proc = if (i + 1 < wrappers.len) wrappers[i + 1] else helper,
            .args = args,
            .next = ret,
        } }, .test_fixture);
        store.getProcSpecPtr(proc).args = args;
        store.getProcSpecPtr(proc).body = .some(call);
    }
    var prepared = try classifyEveryProc(store, testing.allocator);
    defer prepared.deinit();
    for (wrappers) |proc| try testing.expectEqual(ProcKind.checked_append, prepared.get(proc).?.?);

    // Closing the chain into a cycle must reject every wrapper exactly.
    const last_body = store.getProcSpecImmediate(wrappers[wrappers.len - 1]).body.get().?;
    store.getCFStmtPtr(last_body).assign_call.proc = wrappers[0];
    var recursive = try classifyEveryProc(store, testing.allocator);
    defer recursive.deinit();
    for (wrappers) |proc| try testing.expectEqual(@as(?ProcKind, null), recursive.get(proc).?);
}

test "promote summaries reject ignored recursive calls in either procedure order" {
    for ([_]bool{ false, true }) |reverse| {
        var f = try PromoteTest.init(testing.allocator);
        defer f.deinit();
        const first = try f.addAppendHelper();
        const second = try f.addAppendHelper();
        const a = if (reverse) second else first;
        const b = if (reverse) first else second;
        const args = f.store.getProcSpecImmediate(a).args;
        const ignored = try f.store.addLocal(.{ .layout_idx = f.list });
        const body = try f.store.addCFStmt(.{ .assign_call = .{
            .target = ignored,
            .proc = b,
            .args = args,
            .next = f.store.getProcSpecImmediate(a).body.get().?,
        } }, .test_fixture);
        f.store.getProcSpecPtr(a).body = .some(body);
        const ret = try f.store.addCFStmt(.{ .ret = .{ .value = ignored } }, .test_fixture);
        const recursive = try f.store.addCFStmt(.{ .assign_call = .{
            .target = ignored,
            .proc = a,
            .args = args,
            .next = ret,
        } }, .test_fixture);
        f.store.getProcSpecPtr(b).args = args;
        f.store.getProcSpecPtr(b).body = .some(recursive);
        var prepared = try classifyEveryProc(&f.store, testing.allocator);
        defer prepared.deinit();
        try testing.expectEqual(@as(?ProcKind, null), prepared.get(a).?);
        try testing.expectEqual(@as(?ProcKind, null), prepared.get(b).?);
    }
}

test "promote summaries reject discarded operations before checked append" {
    for ([_]?LowLevelOp{ null, .list_len, .list_reserve, .list_reserve_for_append, .list_append_unsafe }) |op| {
        var f = try PromoteTest.init(testing.allocator);
        defer f.deinit();
        const helper = try f.addAppendHelper();
        const args = f.store.getProcSpecImmediate(helper).args;
        const ignored = try f.store.addLocal(.{ .layout_idx = f.list });
        const next = f.store.getProcSpecImmediate(helper).body.get().?;
        const prefix = if (op) |low_level|
            try f.store.addCFStmt(.{ .assign_low_level = .{
                .target = ignored,
                .op = low_level,
                .rc_effect = try f.store.addRcEffect(low_level.rcEffect()),
                .args = args,
                .next = next,
            } }, .test_fixture)
        else blk: {
            const unknown = try f.store.addProcSpec(.{
                .identity = LIR.ProcIdentity.forTest(@intCast(f.store.procSpecCount())),
                .name = f.store.freshSyntheticSymbol(),
                .args = args,
                .body = .none,
                .ret_layout = f.list,
                .hosted = .some(.{
                    .symbol = try f.store.insertString("roc_test_ignored"),
                    .dispatch_index = 0,
                }),
            }, .none);
            break :blk try f.store.addCFStmt(.{ .assign_call = .{
                .target = ignored,
                .proc = unknown,
                .args = args,
                .next = next,
            } }, .test_fixture);
        };
        f.store.getProcSpecPtr(helper).body = .some(prefix);
        var prepared = try classifyEveryProc(&f.store, testing.allocator);
        defer prepared.deinit();
        try testing.expectEqual(@as(?ProcKind, null), prepared.get(helper).?);
    }
}

test "promote summaries do not treat an exact reserve as an append's growth step" {
    var f = try PromoteTest.init(testing.allocator);
    defer f.deinit();
    const helper = try f.addAppendHelper();
    const literal = f.store.getCFStmtImmediate(f.store.getProcSpecImmediate(helper).body.get().?).assign_literal;
    const reserve = f.store.getCFStmtPtr(literal.next);
    try testing.expectEqual(LowLevelOp.list_reserve_for_append, reserve.assign_low_level.op);
    reserve.assign_low_level.op = .list_reserve;
    reserve.assign_low_level.rc_effect = try f.store.addRcEffect(LowLevelOp.list_reserve.rcEffect());
    var prepared = try classifyEveryProc(&f.store, testing.allocator);
    defer prepared.deinit();
    try testing.expectEqual(@as(?ProcKind, null), prepared.get(helper).?);
}

test "promote summaries preserve direct reserve and unsafe append wrappers" {
    for ([_]LowLevelOp{ .list_reserve_for_append, .list_append_unsafe }) |op| {
        var f = try PromoteTest.init(testing.allocator);
        defer f.deinit();
        const helper = try f.addAppendHelper();
        const args = f.store.getProcSpecImmediate(helper).args;
        const result = try f.store.addLocal(.{ .layout_idx = f.list });
        const ret = try f.store.addCFStmt(.{ .ret = .{ .value = result } }, .test_fixture);
        const body = try f.store.addCFStmt(.{ .assign_low_level = .{
            .target = result,
            .op = op,
            .rc_effect = try f.store.addRcEffect(op.rcEffect()),
            .args = args,
            .next = ret,
        } }, .test_fixture);
        f.store.getProcSpecPtr(helper).body = .some(body);
        const wrapper_body = try f.store.addCFStmt(.{ .assign_call = .{
            .target = result,
            .proc = helper,
            .args = args,
            .next = ret,
        } }, .test_fixture);
        const wrapper = try f.store.addProcSpec(.{
            .identity = LIR.ProcIdentity.forTest(@intCast(f.store.procSpecCount())),
            .name = f.store.freshSyntheticSymbol(),
            .args = args,
            .body = .some(wrapper_body),
            .ret_layout = f.list,
        }, .none);
        var prepared = try classifyEveryProc(&f.store, testing.allocator);
        defer prepared.deinit();
        const expected: ProcKind = if (op == .list_reserve_for_append) .reserve else .append_unsafe;
        try testing.expectEqual(expected, prepared.get(helper).?.?);
        try testing.expectEqual(expected, prepared.get(wrapper).?.?);
    }
}

test "promote summary provenance distinguishes aliased reserve siblings" {
    for ([_]bool{ false, true }) |discard_sibling| {
        var f = try PromoteTest.init(testing.allocator);
        defer f.deinit();
        const helper = try f.addAppendHelper();
        const literal = f.store.getCFStmtImmediate(f.store.getProcSpecImmediate(helper).body.get().?).assign_literal;
        const reserve = f.store.getCFStmtImmediate(literal.next).assign_low_level;
        const append = f.store.getCFStmtImmediate(reserve.next).assign_low_level;
        const reserved_alias = try f.store.addLocal(.{ .layout_idx = f.list });
        const elem = GuardedList.at(f.store.getLocalSpan(append.args), 1);
        const args = try f.store.addLocalSpan(&.{ reserved_alias, elem });
        f.store.getCFStmtPtr(reserve.next).assign_low_level.args = args;
        var next = reserve.next;
        if (discard_sibling) {
            const sibling = try f.store.addLocal(.{ .layout_idx = f.list });
            next = try f.store.addCFStmt(.{ .assign_low_level = .{
                .target = sibling,
                .op = .list_reserve_for_append,
                .rc_effect = try f.store.addRcEffect(LowLevelOp.list_reserve_for_append.rcEffect()),
                .args = reserve.args,
                .next = next,
            } }, .test_fixture);
        }
        const alias = try f.store.addCFStmt(.{ .assign_ref = .{
            .target = reserved_alias,
            .op = .local(reserve.target),
            .next = next,
        } }, .test_fixture);
        f.store.getCFStmtPtr(literal.next).assign_low_level.next = alias;
        const result_alias = try f.store.addLocal(.{ .layout_idx = f.list });
        const ret = try f.store.addCFStmt(.{ .ret = .{ .value = result_alias } }, .test_fixture);
        const return_alias = try f.store.addCFStmt(.{ .assign_ref = .{
            .target = result_alias,
            .op = .local(append.target),
            .next = ret,
        } }, .test_fixture);
        f.store.getCFStmtPtr(reserve.next).assign_low_level.next = return_alias;
        var prepared = try classifyEveryProc(&f.store, testing.allocator);
        defer prepared.deinit();
        try testing.expectEqual(
            @as(?ProcKind, if (discard_sibling) null else .checked_append),
            prepared.get(helper).?,
        );
    }
}

/// Check the immutable metadata plan without changing the test procedure.
fn testMetadataTransfer(f: *PromoteTest, proc: LIR.LirProcSpecId, site_entry: CFStmtId, expected: bool) (Allocator.Error || error{ TestExpectedEqual, MissingTransfer })!void {
    // addSetSite emits the index and element literals before the actual set.
    const element = f.store.getCFStmtImmediate(site_entry).assign_literal.next;
    const site = f.store.getCFStmtImmediate(element).assign_literal.next;
    const allocator = testing.allocator;
    var analysis = body_clone.AnalysisScratch.init(allocator);
    defer analysis.deinit();
    var pass = Pass.init(allocator);
    defer pass.deinit();
    pass.attach(&f.store, &f.layouts, &analysis, null);
    var scan = Pass.Scan{
        .total_uses = collections.DenseMap(LocalId, u32).init(allocator),
        .tracked_uses = collections.DenseMap(LocalId, u32).init(allocator),
        .param_join = collections.DenseMap(LocalId, CFStmtId).init(allocator),
        .literals = collections.DenseMap(LocalId, u64).init(allocator),
        .scalar_aliases = collections.DenseMap(LocalId, LocalId).init(allocator),
        .dirty_targets = collections.DenseMap(LocalId, void).init(allocator),
        .assigned_targets = collections.DenseMap(LocalId, u32).init(allocator),
    };
    defer scan.deinit(allocator);
    try pass.scanProc(f.store.getProcSpecImmediate(proc).body.get().?, &scan);
    try pass.classifyMetadataTransfers(&scan, proc);
    for (scan.edges.items) |edge| if (edge.stmt == site) {
        try testing.expectEqual(expected, edge.preserves_metadata);
        return;
    };
    return error.MissingTransfer;
}

test "promote metadata follows alias observations across source redefinitions" {
    // The saved view remains observable even after its source is rebound.
    // Moving the observation before the mutation instead proves linear use.
    for ([_]bool{ false, true }) |observe_after| {
        var f = try PromoteTest.init(testing.allocator);
        defer f.deinit();
        const store = &f.store;
        const input = try store.addLocal(.{ .layout_idx = f.list });
        const saved = try store.addLocal(.{ .layout_idx = f.list });
        const changed = try store.addLocal(.{ .layout_idx = f.list });
        const item = try store.addLocal(.{ .layout_idx = .u8 });
        const index = try store.addLocal(.{ .layout_idx = .u64 });
        const done = try store.addCFStmt(.{ .ret = .{ .value = changed } }, .test_fixture);
        const read = try store.addCFStmt(.{ .assign_low_level = .{
            .target = item,
            .op = .list_get_unsafe,
            .rc_effect = try store.addRcEffect(LowLevelOp.list_get_unsafe.rcEffect()),
            .args = try store.addLocalSpan(&.{ saved, index }),
            .next = done,
        } }, .test_fixture);
        const rebind = try store.addCFStmt(.{ .set_local = .{
            .target = input,
            .value = changed,
            .mode = .initialize_join_param,
            .next = if (observe_after) read else done,
        } }, .test_fixture);
        const site = try addSetSite(&f, changed, input, rebind);
        if (!observe_after) store.getCFStmtPtr(read).assign_low_level.next = site;
        const alias = try store.addCFStmt(.{ .assign_ref = .{
            .target = saved,
            .op = .local(input),
            .next = if (observe_after) site else read,
        } }, .test_fixture);
        const proc = try store.addProcSpec(.{
            .name = store.freshSyntheticSymbol(),
            .identity = LIR.ProcIdentity.forTest(11661),
            .args = try store.addLocalSpan(&.{ input, index }),
            .body = .some(alias),
            .ret_layout = f.list,
        }, .none);
        try testMetadataTransfer(&f, proc, site, !observe_after);
    }
}

test "promote metadata preserves exclusive consuming branches" {
    var f = try PromoteTest.init(testing.allocator);
    defer f.deinit();
    const store = &f.store;
    const input = try store.addLocal(.{ .layout_idx = f.list });
    const output = try store.addLocal(.{ .layout_idx = f.list });
    const cond = try store.addLocal(.{ .layout_idx = .bool });
    const done = try store.addCFStmt(.{ .ret = .{ .value = output } }, .test_fixture);
    const left = try addSetSite(&f, output, input, done);
    const right = try addSetSite(&f, output, input, done);
    const branch = try store.addCFStmt(.{ .switch_stmt = .{
        .cond = cond,
        .branches = try store.addCFSwitchBranches(&.{.{ .value = 1, .body = left }}),
        .default_branch = right,
    } }, .test_fixture);
    const proc = try store.addProcSpec(.{
        .name = store.freshSyntheticSymbol(),
        .identity = LIR.ProcIdentity.forTest(11662),
        .args = try store.addLocalSpan(&.{ input, cond }),
        .body = .some(branch),
        .ret_layout = f.list,
    }, .none);
    try testMetadataTransfer(&f, proc, left, true);
    try testMetadataTransfer(&f, proc, right, true);
}

test "promote metadata splits a list a later round reads after a consume that leaves it in place" {
    // loop(state, kept):
    //   if flag { tmp = state; set kept := tmp; jump loop }
    //   else { changed = list_set(state, 0, 9); ret changed }
    // The copying round jumps without writing `state`, so the next round
    // sets the list `kept` holds too. A round that gives `state` another
    // list first leaves the set with the only use of its own.
    for ([_]bool{ false, true }) |rewritten| {
        var f = try PromoteTest.init(testing.allocator);
        defer f.deinit();
        const store = &f.store;
        const flag = try store.addLocal(.{ .layout_idx = .u64 });
        const input = try store.addLocal(.{ .layout_idx = f.list });
        const other = try store.addLocal(.{ .layout_idx = f.list });
        const state = try store.addLocal(.{ .layout_idx = f.list });
        const kept = try store.addLocal(.{ .layout_idx = f.list });
        const tmp = try store.addLocal(.{ .layout_idx = f.list });
        const changed = try store.addLocal(.{ .layout_idx = f.list });
        const loop = f.freshJoinPointId();
        const site = try addSetSite(&f, changed, state, try store.addCFStmt(.{ .ret = .{ .value = changed } }, .test_fixture));
        var again = try store.addCFStmt(.{ .jump = .{ .target = loop } }, .test_fixture);
        if (rewritten) again = try store.addCFStmt(.{ .set_local = .{ .target = state, .value = other, .mode = .initialize_join_param, .next = again } }, .test_fixture);
        const keep = try store.addCFStmt(.{ .set_local = .{ .target = kept, .value = tmp, .mode = .initialize_join_param, .next = again } }, .test_fixture);
        const copy = try store.addCFStmt(.{ .assign_ref = .{ .target = tmp, .op = .local(state), .next = keep } }, .test_fixture);
        const choose = try store.addCFStmt(.{ .switch_stmt = .{
            .cond = flag,
            .branches = try store.addCFSwitchBranches(&.{.{ .value = 1, .body = copy }}),
            .default_branch = site,
        } }, .test_fixture);
        const enter = try store.addCFStmt(.{ .jump = .{ .target = loop } }, .test_fixture);
        const start_kept = try store.addCFStmt(.{ .set_local = .{ .target = kept, .value = other, .mode = .initialize_join_param, .next = enter } }, .test_fixture);
        const start_state = try store.addCFStmt(.{ .set_local = .{ .target = state, .value = input, .mode = .initialize_join_param, .next = start_kept } }, .test_fixture);
        const join = try store.addCFStmt(.{ .join = .{
            .id = loop,
            .params = try store.addLocalSpan(&.{ state, kept }),
            .body = choose,
            .remainder = start_state,
        } }, .test_fixture);
        const proc = try store.addProcSpec(.{
            .name = store.freshSyntheticSymbol(),
            .identity = LIR.ProcIdentity.forTest(11663),
            .args = try store.addLocalSpan(&.{ input, other, flag }),
            .body = .some(join),
            .ret_layout = f.list,
        }, .none);
        try testMetadataTransfer(&f, proc, site, rewritten);
    }
}

test "promote metadata forwards a list a round writes back to its own loop variable" {
    // loop(state):
    //   if flag { tmp = state; set state := tmp; jump loop }
    //   else { changed = list_set(state, 0, 9); ret changed }
    // The write hands the list back to `state`, and the next round's reads
    // of `state` are reads of what was handed on. The value `state` held
    // ends at the write, so the list still has one use at a time.
    var f = try PromoteTest.init(testing.allocator);
    defer f.deinit();
    const store = &f.store;
    const flag = try store.addLocal(.{ .layout_idx = .u64 });
    const input = try store.addLocal(.{ .layout_idx = f.list });
    const state = try store.addLocal(.{ .layout_idx = f.list });
    const tmp = try store.addLocal(.{ .layout_idx = f.list });
    const changed = try store.addLocal(.{ .layout_idx = f.list });
    const loop = f.freshJoinPointId();
    const site = try addSetSite(&f, changed, state, try store.addCFStmt(.{ .ret = .{ .value = changed } }, .test_fixture));
    const again = try store.addCFStmt(.{ .jump = .{ .target = loop } }, .test_fixture);
    const hand_back = try store.addCFStmt(.{ .set_local = .{ .target = state, .value = tmp, .mode = .initialize_join_param, .next = again } }, .test_fixture);
    const copy = try store.addCFStmt(.{ .assign_ref = .{ .target = tmp, .op = .local(state), .next = hand_back } }, .test_fixture);
    const choose = try store.addCFStmt(.{ .switch_stmt = .{
        .cond = flag,
        .branches = try store.addCFSwitchBranches(&.{.{ .value = 1, .body = copy }}),
        .default_branch = site,
    } }, .test_fixture);
    const enter = try store.addCFStmt(.{ .jump = .{ .target = loop } }, .test_fixture);
    const start = try store.addCFStmt(.{ .set_local = .{ .target = state, .value = input, .mode = .initialize_join_param, .next = enter } }, .test_fixture);
    const join = try store.addCFStmt(.{ .join = .{
        .id = loop,
        .params = try store.addLocalSpan(&.{state}),
        .body = choose,
        .remainder = start,
    } }, .test_fixture);
    const proc = try store.addProcSpec(.{
        .name = store.freshSyntheticSymbol(),
        .identity = LIR.ProcIdentity.forTest(11664),
        .args = try store.addLocalSpan(&.{ input, flag }),
        .body = .some(join),
        .ret_layout = f.list,
    }, .none);
    try testMetadataTransfer(&f, proc, site, true);
}

test "promote threads slack through an append-only loop" {
    var f = try PromoteTest.init(testing.allocator);
    defer f.deinit();
    const store = &f.store;
    const append_proc = try f.addAppendHelper();

    // loop J(out):
    //   body: a = ref out; appended = call append(a, elem)
    //         b = ref appended; set out := b; jump J
    //   remainder: set out := init; jump J
    const out = try store.addLocal(.{ .layout_idx = f.list });
    const init_list = try store.addLocal(.{ .layout_idx = f.list });
    const elem = try store.addLocal(.{ .layout_idx = .u8 });
    const a = try store.addLocal(.{ .layout_idx = f.list });
    const appended = try store.addLocal(.{ .layout_idx = f.list });
    const b = try store.addLocal(.{ .layout_idx = f.list });
    const join_id = f.freshJoinPointId();

    const back_jump = try store.addCFStmt(.{ .jump = .{ .target = join_id } }, .test_fixture);
    const back_set = try store.addCFStmt(.{ .set_local = .{
        .target = out,
        .value = b,
        .mode = .initialize_join_param,
        .next = back_jump,
    } }, .test_fixture);
    const alias_b = try store.addCFStmt(.{ .assign_ref = .{
        .target = b,
        .op = .local(appended),
        .next = back_set,
    } }, .test_fixture);
    const append_call = try store.addCFStmt(.{ .assign_call = .{
        .target = appended,
        .proc = append_proc,
        .args = try store.addLocalSpan(&.{ a, elem }),
        .next = alias_b,
    } }, .test_fixture);
    const alias_a = try store.addCFStmt(.{ .assign_ref = .{
        .target = a,
        .op = .local(out),
        .next = append_call,
    } }, .test_fixture);

    const entry_jump = try store.addCFStmt(.{ .jump = .{ .target = join_id } }, .test_fixture);
    const entry_set = try store.addCFStmt(.{ .set_local = .{
        .target = out,
        .value = init_list,
        .mode = .initialize_join_param,
        .next = entry_jump,
    } }, .test_fixture);
    const loop = try store.addCFStmt(.{ .join = .{
        .id = join_id,
        .params = try store.addLocalSpan(&.{out}),
        .body = alias_a,
        .remainder = entry_set,
    } }, .test_fixture);
    const proc_id = try store.addProcSpec(.{
        .name = store.freshSyntheticSymbol(),
        .identity = LIR.ProcIdentity.forTest(6),
        .args = LIR.LocalSpan.empty(),
        .body = .some(loop),
        .ret_layout = f.list,
    }, .none);

    {
        var scratch = collections.SingleThreadArena.init(testing.allocator);
        defer scratch.deinit();
        try runProc(store, &f.layouts, proc_id, scratch.allocator());
    }

    // The loop gained a slack parameter.
    const new_loop = store.getCFStmtImmediate(loop).join;
    const params = store.getLocalSpan(new_loop.params);
    try testing.expectEqual(@as(usize, 2), params.len);
    try testing.expectEqual(out, GuardedList.at(params, 0));
    const slack_param = GuardedList.at(params, 1);

    // The entry edge measures the incoming list and seeds the fill limit:
    // its length plus its uniquely owned spare capacity.
    const entry_prepare = store.getCFStmtImmediate(entry_set).assign_low_level;
    try testing.expectEqual(LowLevelOp.list_map_prepare_reuse, entry_prepare.op);
    try testing.expectEqual(init_list, GuardedList.at(store.getLocalSpan(entry_prepare.args), 0));
    const entry_measure = store.getCFStmtImmediate(entry_prepare.next).assign_low_level;
    try testing.expectEqual(LowLevelOp.list_slack_unique, entry_measure.op);
    const entry_args = store.getLocalSpan(entry_measure.args);
    try testing.expectEqual(entry_prepare.target, GuardedList.at(entry_args, 0));
    const entry_len = store.getCFStmtImmediate(entry_measure.next).assign_low_level;
    try testing.expectEqual(LowLevelOp.list_len, entry_len.op);
    const entry_sum = store.getCFStmtImmediate(entry_len.next).assign_low_level;
    try testing.expectEqual(LowLevelOp.num_int_add_wrap, entry_sum.op);
    const entry_limit_write = store.getCFStmtImmediate(entry_sum.next).set_local;
    try testing.expectEqual(slack_param, entry_limit_write.target);
    try testing.expectEqual(entry_sum.target, entry_limit_write.value);
    const entry_list_write = store.getCFStmtImmediate(entry_limit_write.next).set_local;
    try testing.expectEqual(out, entry_list_write.target);
    try testing.expectEqual(entry_prepare.target, entry_list_write.value);
    try testing.expectEqual(entry_jump, entry_list_write.next);

    // The append call became the limit diamond: a join whose body is the
    // unchecked append with the limit passed through, and whose remainder
    // dispatches on the length reaching the limit.
    const site = store.getCFStmtImmediate(append_call).join;
    const site_params = store.getLocalSpan(site.params);
    try testing.expectEqual(@as(usize, 2), site_params.len);
    const unsafe_append = store.getCFStmtImmediate(site.body).assign_low_level;
    try testing.expectEqual(LowLevelOp.list_append_unsafe, unsafe_append.op);
    try testing.expectEqual(appended, unsafe_append.target);
    const unsafe_args = store.getLocalSpan(unsafe_append.args);
    try testing.expectEqual(GuardedList.at(site_params, 0), GuardedList.at(unsafe_args, 0));
    try testing.expectEqual(elem, GuardedList.at(unsafe_args, 1));
    const forward = store.getCFStmtImmediate(unsafe_append.next).assign_ref;
    try testing.expectEqual(GuardedList.at(site_params, 1), forward.op.source);
    try testing.expectEqual(alias_b, forward.next);

    // The back edge hands the unchanged limit to the loop parameter.
    const back_limit_write = store.getCFStmtImmediate(back_set).set_local;
    try testing.expectEqual(slack_param, back_limit_write.target);
    try testing.expectEqual(forward.target, back_limit_write.value);
    const back_list_write = store.getCFStmtImmediate(back_limit_write.next).set_local;
    try testing.expectEqual(out, back_list_write.target);
    try testing.expectEqual(b, back_list_write.value);
    try testing.expectEqual(back_jump, back_list_write.next);

    // The dispatch compares the list's length against the incoming limit,
    // with the grow path as the cold default.
    var dispatch_stmt = site.remainder;
    var found_switch = false;
    var steps: u32 = 0;
    while (steps < 8) : (steps += 1) {
        switch (store.getCFStmtImmediate(dispatch_stmt).*) {
            .assign_literal => |lit| dispatch_stmt = lit.next,
            .assign_low_level => |cmp| {
                try testing.expect(cmp.op == .num_is_eq or cmp.op == .list_len);
                dispatch_stmt = cmp.next;
            },
            .switch_stmt => |sw| {
                try testing.expect(sw.default_is_cold);
                found_switch = true;
                // The cold default grows through the checked reserve and
                // re-measures.
                var grow = sw.default_branch;
                var grow_steps: u32 = 0;
                var saw_reserve = false;
                var saw_measure = false;
                while (grow_steps < 12) : (grow_steps += 1) {
                    switch (store.getCFStmtImmediate(grow).*) {
                        .assign_literal => |lit| grow = lit.next,
                        .assign_low_level => |op| {
                            if (op.op == .list_reserve_for_append) saw_reserve = true;
                            if (op.op == .list_slack_unique) saw_measure = true;
                            grow = op.next;
                        },
                        .set_local => |set| grow = set.next,
                        .jump => break,
                        .init_uninitialized,
                        .assign_ref,
                        .assign_call,
                        .assign_call_erased,
                        .assign_packed_erased_fn,
                        .assign_list,
                        .assign_struct,
                        .assign_tag,
                        .dyn,
                        .store_struct,
                        .store_tag,
                        .debug,
                        .expect,
                        .expect_err,
                        .runtime_error,
                        .comptime_exhaustiveness_failed,
                        .incref,
                        .decref,
                        .decref_if_initialized,
                        .free,
                        .switch_stmt,
                        .switch_initialized_payload,
                        .str_match,
                        .str_match_set,
                        .join,
                        .ret,
                        .crash,
                        => return error.TestUnexpectedResult,
                    }
                }
                try testing.expect(saw_reserve);
                try testing.expect(saw_measure);
                break;
            },
            .init_uninitialized,
            .assign_ref,
            .assign_call,
            .assign_call_erased,
            .assign_packed_erased_fn,
            .assign_list,
            .assign_struct,
            .assign_tag,
            .store_struct,
            .store_tag,
            .set_local,
            .dyn,
            .debug,
            .expect,
            .expect_err,
            .runtime_error,
            .comptime_exhaustiveness_failed,
            .incref,
            .decref,
            .decref_if_initialized,
            .free,
            .switch_initialized_payload,
            .str_match,
            .str_match_set,
            .join,
            .jump,
            .ret,
            .crash,
            => return error.TestUnexpectedResult,
        }
    }
    try testing.expect(found_switch);
}

test "promote guards a byte append with a word of slack and runs it unchecked" {
    var f = try PromoteTest.init(testing.allocator);
    defer f.deinit();
    const store = &f.store;

    // loop J(out):
    //   body: a = ref out; v = 0x0102; n = 2; r = list_append_le_bytes(a, v, n)
    //         c = ref r; set out := c; jump J
    //   remainder: set out := init; jump J
    const out = try store.addLocal(.{ .layout_idx = f.list });
    const init_list = try store.addLocal(.{ .layout_idx = f.list });
    const value = try store.addLocal(.{ .layout_idx = .u64 });
    const count = try store.addLocal(.{ .layout_idx = .u64 });
    const a = try store.addLocal(.{ .layout_idx = f.list });
    const r = try store.addLocal(.{ .layout_idx = f.list });
    const c = try store.addLocal(.{ .layout_idx = f.list });
    const join_id = f.freshJoinPointId();

    const back_jump = try store.addCFStmt(.{ .jump = .{ .target = join_id } }, .test_fixture);
    const back_set = try store.addCFStmt(.{ .set_local = .{
        .target = out,
        .value = c,
        .mode = .initialize_join_param,
        .next = back_jump,
    } }, .test_fixture);
    const alias_c = try store.addCFStmt(.{ .assign_ref = .{
        .target = c,
        .op = .local(r),
        .next = back_set,
    } }, .test_fixture);
    const append = try store.addLowLevelStmt(r, .list_append_le_bytes, &.{ a, value, count }, alias_c, .test_fixture);
    const lit_count = try store.addCFStmt(.{ .assign_literal = .{
        .target = count,
        .value = .{ .i64_literal = .{ .value = 2, .layout_idx = .u64 } },
        .next = append,
    } }, .test_fixture);
    const lit_value = try store.addCFStmt(.{ .assign_literal = .{
        .target = value,
        .value = .{ .i64_literal = .{ .value = 0x0102, .layout_idx = .u64 } },
        .next = lit_count,
    } }, .test_fixture);
    const alias_a = try store.addCFStmt(.{ .assign_ref = .{
        .target = a,
        .op = .local(out),
        .next = lit_value,
    } }, .test_fixture);

    const entry_jump = try store.addCFStmt(.{ .jump = .{ .target = join_id } }, .test_fixture);
    const entry_set = try store.addCFStmt(.{ .set_local = .{
        .target = out,
        .value = init_list,
        .mode = .initialize_join_param,
        .next = entry_jump,
    } }, .test_fixture);
    const loop = try store.addCFStmt(.{ .join = .{
        .id = join_id,
        .params = try store.addLocalSpan(&.{out}),
        .body = alias_a,
        .remainder = entry_set,
    } }, .test_fixture);
    const proc_id = try store.addProcSpec(.{
        .name = store.freshSyntheticSymbol(),
        .identity = LIR.ProcIdentity.forTest(8),
        .args = LIR.LocalSpan.empty(),
        .body = .some(loop),
        .ret_layout = f.list,
    }, .none);

    {
        var scratch = collections.SingleThreadArena.init(testing.allocator);
        defer scratch.deinit();
        try runProc(store, &f.layouts, proc_id, scratch.allocator());
    }

    // The loop gained a slack parameter, seeded at the entry edge.
    const new_loop = store.getCFStmtImmediate(loop).join;
    const params = store.getLocalSpan(new_loop.params);
    try testing.expectEqual(@as(usize, 2), params.len);
    try testing.expectEqual(out, GuardedList.at(params, 0));
    const slack_param = GuardedList.at(params, 1);
    const entry_prepare = store.getCFStmtImmediate(entry_set).assign_low_level;
    try testing.expectEqual(LowLevelOp.list_map_prepare_reuse, entry_prepare.op);
    try testing.expectEqual(LowLevelOp.list_slack_unique, store.getCFStmtImmediate(entry_prepare.next).assign_low_level.op);

    // The append became a diamond whose join body hands the arriving list
    // to the append's own result local and passes the limit on.
    const site = store.getCFStmtImmediate(append).join;
    const site_params = store.getLocalSpan(site.params);
    try testing.expectEqual(@as(usize, 2), site_params.len);
    const forward_list = store.getCFStmtImmediate(site.body).assign_ref;
    try testing.expectEqual(r, forward_list.target);
    try testing.expectEqual(GuardedList.at(site_params, 0), forward_list.op.source);
    const forward_limit = store.getCFStmtImmediate(forward_list.next).assign_ref;
    try testing.expectEqual(GuardedList.at(site_params, 1), forward_limit.op.source);
    try testing.expectEqual(alias_c, forward_limit.next);

    // The dispatch asks for a whole word under the limit: literal eight,
    // the length, the limit's distance from it, and the comparison.
    const spare = store.getCFStmtImmediate(site.remainder).assign_literal;
    try testing.expectEqual(@as(i128, 8), spare.value.i64_literal.value);
    const measure_len = store.getCFStmtImmediate(spare.next).assign_low_level;
    try testing.expectEqual(LowLevelOp.list_len, measure_len.op);
    try testing.expectEqual(a, GuardedList.at(store.getLocalSpan(measure_len.args), 0));
    const distance = store.getCFStmtImmediate(measure_len.next).assign_low_level;
    try testing.expectEqual(LowLevelOp.num_int_sub_wrap, distance.op);
    try testing.expectEqual(slack_param, GuardedList.at(store.getLocalSpan(distance.args), 0));
    try testing.expectEqual(measure_len.target, GuardedList.at(store.getLocalSpan(distance.args), 1));
    const compare = store.getCFStmtImmediate(distance.next).assign_low_level;
    try testing.expectEqual(LowLevelOp.num_is_lte, compare.op);
    try testing.expectEqual(spare.target, GuardedList.at(store.getLocalSpan(compare.args), 0));
    try testing.expectEqual(distance.target, GuardedList.at(store.getLocalSpan(compare.args), 1));
    const dispatch = store.getCFStmtImmediate(compare.next).switch_stmt;
    try testing.expect(dispatch.default_is_cold);
    try testing.expectEqual(compare.target, dispatch.cond);

    // The hot arm runs the unchecked store on the original operands and
    // forwards the limit unchanged.
    const branches = store.getCFSwitchBranches(dispatch.branches);
    try testing.expectEqual(@as(usize, 1), branches.len);
    const fast = store.getCFStmtImmediate(GuardedList.at(branches, 0).body).assign_low_level;
    try testing.expectEqual(LowLevelOp.list_append_le_bytes_unsafe, fast.op);
    const fast_args = store.getLocalSpan(fast.args);
    try testing.expectEqual(a, GuardedList.at(fast_args, 0));
    try testing.expectEqual(value, GuardedList.at(fast_args, 1));
    try testing.expectEqual(count, GuardedList.at(fast_args, 2));
    const fast_set_list = store.getCFStmtImmediate(fast.next).set_local;
    try testing.expectEqual(fast.target, fast_set_list.value);
    const fast_set_slack = store.getCFStmtImmediate(fast_set_list.next).set_local;
    try testing.expectEqual(slack_param, fast_set_slack.value);
    try testing.expect(store.getCFStmt(fast_set_slack.next) == .jump);

    // The cold arm keeps the checked append and re-measures.
    var grow = dispatch.default_branch;
    var saw_checked = false;
    var saw_measure = false;
    var grow_steps: u32 = 0;
    while (grow_steps < 12) : (grow_steps += 1) {
        const stmt = store.getCFStmt(grow);
        if (stmt == .assign_low_level) {
            if (stmt.assign_low_level.op == .list_append_le_bytes) {
                saw_checked = true;
                try testing.expectEqual(a, GuardedList.at(store.getLocalSpan(stmt.assign_low_level.args), 0));
            }
            if (stmt.assign_low_level.op == .list_slack_unique) saw_measure = true;
            grow = stmt.assign_low_level.next;
        } else if (stmt == .set_local) {
            grow = stmt.set_local.next;
        } else {
            try testing.expect(stmt == .jump);
            break;
        }
    }
    try testing.expect(saw_checked);
    try testing.expect(saw_measure);

    // The back edge hands the forwarded limit to the loop parameter.
    const back_limit_write = store.getCFStmtImmediate(back_set).set_local;
    try testing.expectEqual(slack_param, back_limit_write.target);
    try testing.expectEqual(forward_limit.target, back_limit_write.value);
    const back_list_write = store.getCFStmtImmediate(back_limit_write.next).set_local;
    try testing.expectEqual(out, back_list_write.target);
    try testing.expectEqual(c, back_list_write.value);
    try testing.expectEqual(back_jump, back_list_write.next);
}

test "promote threads slack through an inline reserve and unchecked append pair" {
    var f = try PromoteTest.init(testing.allocator);
    defer f.deinit();
    const store = &f.store;

    // loop J(out):
    //   body: a = ref out; one = 1; r = list_reserve_for_append(a, one)
    //         b = ref r; appended = list_append_unsafe(b, elem); c = ref appended
    //         set out := c; jump J
    //   remainder: set out := init; jump J
    const out = try store.addLocal(.{ .layout_idx = f.list });
    const init_list = try store.addLocal(.{ .layout_idx = f.list });
    const elem = try store.addLocal(.{ .layout_idx = .u8 });
    const one = try store.addLocal(.{ .layout_idx = .u64 });
    const a = try store.addLocal(.{ .layout_idx = f.list });
    const r = try store.addLocal(.{ .layout_idx = f.list });
    const b = try store.addLocal(.{ .layout_idx = f.list });
    const appended = try store.addLocal(.{ .layout_idx = f.list });
    const c = try store.addLocal(.{ .layout_idx = f.list });
    const join_id = f.freshJoinPointId();

    const back_jump = try store.addCFStmt(.{ .jump = .{ .target = join_id } }, .test_fixture);
    const back_set = try store.addCFStmt(.{ .set_local = .{
        .target = out,
        .value = c,
        .mode = .initialize_join_param,
        .next = back_jump,
    } }, .test_fixture);
    const alias_c = try store.addCFStmt(.{ .assign_ref = .{
        .target = c,
        .op = .local(appended),
        .next = back_set,
    } }, .test_fixture);
    const unsafe_append = try store.addLowLevelStmt(appended, .list_append_unsafe, &.{ b, elem }, alias_c, .test_fixture);
    const alias_b = try store.addCFStmt(.{ .assign_ref = .{
        .target = b,
        .op = .local(r),
        .next = unsafe_append,
    } }, .test_fixture);
    const reserve = try store.addLowLevelStmt(r, .list_reserve_for_append, &.{ a, one }, alias_b, .test_fixture);
    const lit_one = try store.addCFStmt(.{ .assign_literal = .{
        .target = one,
        .value = .{ .i64_literal = .{ .value = 1, .layout_idx = .u64 } },
        .next = reserve,
    } }, .test_fixture);
    const alias_a = try store.addCFStmt(.{ .assign_ref = .{
        .target = a,
        .op = .local(out),
        .next = lit_one,
    } }, .test_fixture);

    const entry_jump = try store.addCFStmt(.{ .jump = .{ .target = join_id } }, .test_fixture);
    const entry_set = try store.addCFStmt(.{ .set_local = .{
        .target = out,
        .value = init_list,
        .mode = .initialize_join_param,
        .next = entry_jump,
    } }, .test_fixture);
    const loop = try store.addCFStmt(.{ .join = .{
        .id = join_id,
        .params = try store.addLocalSpan(&.{out}),
        .body = alias_a,
        .remainder = entry_set,
    } }, .test_fixture);
    const proc_id = try store.addProcSpec(.{
        .name = store.freshSyntheticSymbol(),
        .identity = LIR.ProcIdentity.forTest(7),
        .args = LIR.LocalSpan.empty(),
        .body = .some(loop),
        .ret_layout = f.list,
    }, .none);

    {
        var scratch = collections.SingleThreadArena.init(testing.allocator);
        defer scratch.deinit();
        try runProc(store, &f.layouts, proc_id, scratch.allocator());
    }

    // The loop gained a slack parameter, seeded at the entry edge.
    const new_loop = store.getCFStmtImmediate(loop).join;
    const params = store.getLocalSpan(new_loop.params);
    try testing.expectEqual(@as(usize, 2), params.len);
    try testing.expectEqual(out, GuardedList.at(params, 0));
    const slack_param = GuardedList.at(params, 1);
    const entry_prepare = store.getCFStmtImmediate(entry_set).assign_low_level;
    try testing.expectEqual(LowLevelOp.list_map_prepare_reuse, entry_prepare.op);
    try testing.expectEqual(LowLevelOp.list_slack_unique, store.getCFStmtImmediate(entry_prepare.next).assign_low_level.op);

    // The reserve became the limit diamond: its join body hands the arriving
    // list to the reserve's own result local and passes the limit on.
    const site = store.getCFStmtImmediate(reserve).join;
    const site_params = store.getLocalSpan(site.params);
    try testing.expectEqual(@as(usize, 2), site_params.len);
    const forward_list = store.getCFStmtImmediate(site.body).assign_ref;
    try testing.expectEqual(r, forward_list.target);
    try testing.expectEqual(GuardedList.at(site_params, 0), forward_list.op.source);
    const forward_limit = store.getCFStmtImmediate(forward_list.next).assign_ref;
    try testing.expectEqual(GuardedList.at(site_params, 1), forward_limit.op.source);
    try testing.expectEqual(alias_b, forward_limit.next);

    // The dispatch measures the length, takes the limit's distance from it,
    // and compares the spare against that; the cold default keeps the checked
    // reserve and re-measures.
    const measure_len = store.getCFStmtImmediate(site.remainder).assign_low_level;
    try testing.expectEqual(LowLevelOp.list_len, measure_len.op);
    try testing.expectEqual(a, GuardedList.at(store.getLocalSpan(measure_len.args), 0));
    const distance = store.getCFStmtImmediate(measure_len.next).assign_low_level;
    try testing.expectEqual(LowLevelOp.num_int_sub_wrap, distance.op);
    try testing.expectEqual(slack_param, GuardedList.at(store.getLocalSpan(distance.args), 0));
    try testing.expectEqual(measure_len.target, GuardedList.at(store.getLocalSpan(distance.args), 1));
    const compare = store.getCFStmtImmediate(distance.next).assign_low_level;
    try testing.expectEqual(LowLevelOp.num_is_lte, compare.op);
    try testing.expectEqual(one, GuardedList.at(store.getLocalSpan(compare.args), 0));
    try testing.expectEqual(distance.target, GuardedList.at(store.getLocalSpan(compare.args), 1));
    const dispatch = store.getCFStmtImmediate(compare.next).switch_stmt;
    try testing.expect(dispatch.default_is_cold);
    try testing.expectEqual(compare.target, dispatch.cond);
    var grow = dispatch.default_branch;
    var saw_reserve = false;
    var saw_measure = false;
    var grow_steps: u32 = 0;
    while (grow_steps < 12) : (grow_steps += 1) {
        const stmt = store.getCFStmt(grow);
        if (stmt == .assign_low_level) {
            if (stmt.assign_low_level.op == .list_reserve_for_append) {
                saw_reserve = true;
                try testing.expectEqual(a, GuardedList.at(store.getLocalSpan(stmt.assign_low_level.args), 0));
                try testing.expectEqual(one, GuardedList.at(store.getLocalSpan(stmt.assign_low_level.args), 1));
            }
            if (stmt.assign_low_level.op == .list_slack_unique) saw_measure = true;
            grow = stmt.assign_low_level.next;
        } else if (stmt == .set_local) {
            grow = stmt.set_local.next;
        } else {
            try testing.expect(stmt == .jump);
            break;
        }
    }
    try testing.expect(saw_reserve);
    try testing.expect(saw_measure);

    // The unchecked append is untouched and nothing re-measures after it:
    // the back edge hands the forwarded limit to the loop parameter.
    const kept_append = store.getCFStmtImmediate(unsafe_append).assign_low_level;
    try testing.expectEqual(LowLevelOp.list_append_unsafe, kept_append.op);
    try testing.expectEqual(alias_c, kept_append.next);
    const back_limit_write = store.getCFStmtImmediate(back_set).set_local;
    try testing.expectEqual(slack_param, back_limit_write.target);
    try testing.expectEqual(forward_limit.target, back_limit_write.value);
    const back_list_write = store.getCFStmtImmediate(back_limit_write.next).set_local;
    try testing.expectEqual(out, back_list_write.target);
    try testing.expectEqual(c, back_list_write.value);
    try testing.expectEqual(back_jump, back_list_write.next);
}

/// A counted append loop for the slack-versioning tests:
///
///   loop J(out, cur):
///     body: z = 0; done = num_is_eq(cur, z)
///           switch done { 1 => ret out; default =>
///             one = 1; cur1 = cur - <step>; a = ref out
///             appended = call append(a, elem); b = ref appended
///             set out := b; set cur := cur1; jump J }
///     remainder: set out := init; set cur := n; jump J
const CountedLoop = struct {
    loop: CFStmtId,
    join_id: LIR.JoinPointId,
    append_call: CFStmtId,
    out: LocalId,
    cur: LocalId,

    fn build(f: *PromoteTest, step: i64, negated: bool) Allocator.Error!CountedLoop {
        const store = &f.store;
        const append_proc = try f.addAppendHelper();
        const out = try store.addLocal(.{ .layout_idx = f.list });
        const cur = try store.addLocal(.{ .layout_idx = .u64 });
        const init_list = try store.addLocal(.{ .layout_idx = f.list });
        const n = try store.addLocal(.{ .layout_idx = .u64 });
        const elem = try store.addLocal(.{ .layout_idx = .u8 });
        const zero = try store.addLocal(.{ .layout_idx = .u64 });
        const done = try store.addLocal(.{ .layout_idx = .bool });
        const one = try store.addLocal(.{ .layout_idx = .u64 });
        const cur1 = try store.addLocal(.{ .layout_idx = .u64 });
        const a = try store.addLocal(.{ .layout_idx = f.list });
        const appended = try store.addLocal(.{ .layout_idx = f.list });
        const b = try store.addLocal(.{ .layout_idx = f.list });
        const join_id = f.freshJoinPointId();

        const back_jump = try store.addCFStmt(.{ .jump = .{ .target = join_id } }, .test_fixture);
        const set_cur = try store.addCFStmt(.{ .set_local = .{ .target = cur, .value = cur1, .mode = .initialize_join_param, .next = back_jump } }, .test_fixture);
        const set_out = try store.addCFStmt(.{ .set_local = .{ .target = out, .value = b, .mode = .initialize_join_param, .next = set_cur } }, .test_fixture);
        const alias_b = try store.addCFStmt(.{ .assign_ref = .{ .target = b, .op = .local(appended), .next = set_out } }, .test_fixture);
        const append_call = try store.addCFStmt(.{ .assign_call = .{
            .target = appended,
            .proc = append_proc,
            .args = try store.addLocalSpan(&.{ a, elem }),
            .next = alias_b,
        } }, .test_fixture);
        const alias_a = try store.addCFStmt(.{ .assign_ref = .{ .target = a, .op = .local(out), .next = append_call } }, .test_fixture);
        const elem_lit = try store.addCFStmt(.{ .assign_literal = .{ .target = elem, .value = .{ .i64_literal = .{ .value = 7, .layout_idx = .u8 } }, .next = alias_a } }, .test_fixture);
        const decrement = try store.addCFStmt(.{ .assign_low_level = .{
            .target = cur1,
            .op = .num_int_sub_wrap,
            .rc_effect = try store.addRcEffect(LowLevelOp.num_int_sub_wrap.rcEffect()),
            .args = try store.addLocalSpan(&.{ cur, one }),
            .next = elem_lit,
        } }, .test_fixture);
        const one_lit = try store.addCFStmt(.{ .assign_literal = .{ .target = one, .value = .{ .i64_literal = .{ .value = step, .layout_idx = .u64 } }, .next = decrement } }, .test_fixture);
        const exit = try store.addCFStmt(.{ .ret = .{ .value = out } }, .test_fixture);
        // Plain: case 1 (`cur == 0`) exits, default continues. Negated: case
        // 1 (`cur != 0`) continues, default exits.
        const test_switch = try store.addCFStmt(.{ .switch_stmt = .{
            .cond = done,
            .branches = try store.addCFSwitchBranches(&.{.{ .value = 1, .body = if (negated) one_lit else exit }}),
            .default_branch = if (negated) exit else one_lit,
            .default_is_cold = false,
            .continuation = null,
        } }, .test_fixture);
        var compare_next = test_switch;
        var compare_target = done;
        if (negated) {
            // `while cur != 0` lowers as a negated equality whose true arm
            // continues.
            const equal = try store.addLocal(.{ .layout_idx = .bool });
            compare_next = try store.addCFStmt(.{ .assign_low_level = .{
                .target = done,
                .op = .bool_not,
                .rc_effect = try store.addRcEffect(LowLevelOp.bool_not.rcEffect()),
                .args = try store.addLocalSpan(&.{equal}),
                .next = test_switch,
            } }, .test_fixture);
            compare_target = equal;
        }
        const compare = try store.addCFStmt(.{ .assign_low_level = .{
            .target = compare_target,
            .op = .num_is_eq,
            .rc_effect = try store.addRcEffect(LowLevelOp.num_is_eq.rcEffect()),
            .args = try store.addLocalSpan(&.{ cur, zero }),
            .next = compare_next,
        } }, .test_fixture);
        const body = try store.addCFStmt(.{ .assign_literal = .{ .target = zero, .value = .{ .i64_literal = .{ .value = 0, .layout_idx = .u64 } }, .next = compare } }, .test_fixture);

        const entry_jump = try store.addCFStmt(.{ .jump = .{ .target = join_id } }, .test_fixture);
        const entry_cur = try store.addCFStmt(.{ .set_local = .{ .target = cur, .value = n, .mode = .initialize_join_param, .next = entry_jump } }, .test_fixture);
        const entry_out = try store.addCFStmt(.{ .set_local = .{ .target = out, .value = init_list, .mode = .initialize_join_param, .next = entry_cur } }, .test_fixture);
        const loop = try store.addCFStmt(.{ .join = .{
            .id = join_id,
            .params = try store.addLocalSpan(&.{ out, cur }),
            .body = body,
            .remainder = entry_out,
        } }, .test_fixture);
        _ = try store.addProcSpec(.{
            .name = store.freshSyntheticSymbol(),
            .identity = LIR.ProcIdentity.forTest(@intCast(store.procSpecCount())),
            .args = try store.addLocalSpan(&.{ init_list, n }),
            .body = .some(loop),
            .ret_layout = f.list,
        }, .none);
        return .{ .loop = loop, .join_id = join_id, .append_call = append_call, .out = out, .cur = cur };
    }
};

/// Counts of the operations that tell a checked append loop from its
/// slack-versioned copy.
const AppendShape = struct {
    switches: u32 = 0,
    unsafe_appends: u32 = 0,
    reserves: u32 = 0,
    jumps_to_head: u32 = 0,
    jumps_to_copy: u32 = 0,
};

fn appendShapeOf(store: *LirStore, root: CFStmtId, head: LIR.JoinPointId, copy: LIR.JoinPointId) Allocator.Error!AppendShape {
    var stmts = try body_clone.ReachableStmts.init(store, root);
    defer stmts.deinit();
    var shape = AppendShape{};
    while (try stmts.next()) |id| {
        switch (store.getCFStmtImmediate(id).*) {
            .switch_stmt => shape.switches += 1,
            .assign_low_level => |s| {
                if (s.op == .list_append_unsafe) shape.unsafe_appends += 1;
                if (s.op == .list_reserve_for_append) shape.reserves += 1;
            },
            .jump => |s| {
                if (s.target == head) shape.jumps_to_head += 1;
                if (s.target == copy) shape.jumps_to_copy += 1;
            },
            .init_uninitialized, .assign_ref, .assign_literal, .assign_call, .assign_call_erased, .assign_packed_erased_fn, .assign_list, .assign_struct, .assign_tag, .store_struct, .store_tag, .set_local, .dyn, .debug, .expect, .expect_err, .runtime_error, .comptime_exhaustiveness_failed, .incref, .decref, .decref_if_initialized, .free, .switch_initialized_payload, .str_match, .str_match_set, .join, .ret, .crash => {},
        }
    }
    return shape;
}

test "promote versions a counted append loop on its slack into a check-free copy" {
    for ([_]bool{ false, true }) |negated| {
        var f = try PromoteTest.init(testing.allocator);
        defer f.deinit();
        const store = &f.store;
        const built = try CountedLoop.build(&f, 1, negated);

        try run(store, &f.layouts);
        try expectSlackVersioned(store, built);
    }
}

test "promote keeps capacity checks when a back edge supplies an outside list" {
    var f = try PromoteTest.init(testing.allocator);
    defer f.deinit();
    const store = &f.store;
    const built = try CountedLoop.build(&f, 1, false);
    const alias = store.getCFStmt(built.append_call).assign_call.next;
    const back_write = store.getCFStmt(alias).assign_ref.next;
    const capacity = try store.addLocal(.{ .layout_idx = .u64 });
    const replacement = try store.addLocal(.{ .layout_idx = f.list });
    const allocate = try store.addLowLevelStmt(replacement, .list_with_capacity, &.{capacity}, back_write, .test_fixture);
    const zero = try store.addCFStmt(.{ .assign_literal = .{
        .target = capacity,
        .value = .{ .i64_literal = .{ .value = 0, .layout_idx = .u64 } },
        .next = allocate,
    } }, .test_fixture);
    store.getCFStmtPtr(alias).assign_ref.next = zero;
    store.getCFStmtPtr(back_write).set_local.value = replacement;

    // Each iteration replaces the carried list with a fresh empty allocation.
    // The capacity observed at entry cannot justify unchecked future appends.
    try run(store, &f.layouts);
    const head = store.getCFStmtImmediate(built.loop).join;
    const shape = try appendShapeOf(store, head.body, head.id, head.id);
    try testing.expectEqual(@as(u32, 1), shape.unsafe_appends);
    try testing.expectEqual(@as(u32, 1), shape.reserves);
    try testing.expectEqual(@as(u32, 2), shape.switches);
}

test "promote budgets an append whose pass ends in a non-terminating inner loop" {
    var f = try PromoteTest.init(testing.allocator);
    defer f.deinit();
    const store = &f.store;
    const built = try CountedLoop.build(&f, 1, false);

    // The body declares an inner loop `K` that never returns to `J` or
    // leaves it, and after the loop's append a pass may append once more and
    // then enter `K`:
    //
    //   loop J(out, cur):
    //     body: join K: body: jump K
    //           remainder: ... appended = call append(a, elem); b = ref appended
    //             switch num_is_eq(cur, 1) {
    //               1 => a2 = ref b; appended2 = call append(a2, elem); jump K
    //               default => set out := b; set cur := cur1; jump J }
    //
    // The last pass performs two appends, so entering an unchecked copy of
    // the body when the spare capacity merely equals the remaining
    // iterations writes one element past the capacity. The head's dispatch
    // must budget that extra append.
    const call = store.getCFStmt(built.append_call).assign_call;
    const elem = GuardedList.at(store.getLocalSpan(call.args), 1);
    const alias_b = call.next;
    const b = store.getCFStmt(alias_b).assign_ref.target;
    const set_out = store.getCFStmt(alias_b).assign_ref.next;

    const a2 = try store.addLocal(.{ .layout_idx = f.list });
    const appended2 = try store.addLocal(.{ .layout_idx = f.list });
    const last = try store.addLocal(.{ .layout_idx = .u64 });
    const hit = try store.addLocal(.{ .layout_idx = .bool });
    const spin_id = f.freshJoinPointId();
    const spin_body = try store.addCFStmt(.{ .jump = .{ .target = spin_id } }, .test_fixture);
    const spin = try store.addCFStmt(.{ .join = .{
        .id = spin_id,
        .params = try store.addLocalSpan(&.{}),
        .body = spin_body,
        .remainder = store.getCFStmtImmediate(built.loop).join.body,
    } }, .test_fixture);
    store.getCFStmtPtr(built.loop).join.body = spin;
    const enter_spin = try store.addCFStmt(.{ .jump = .{ .target = spin_id } }, .test_fixture);
    const append2 = try store.addCFStmt(.{ .assign_call = .{
        .target = appended2,
        .proc = call.proc,
        .args = try store.addLocalSpan(&.{ a2, elem }),
        .next = enter_spin,
    } }, .test_fixture);
    const alias_a2 = try store.addCFStmt(.{ .assign_ref = .{ .target = a2, .op = .local(b), .next = append2 } }, .test_fixture);
    const diverge = try store.addCFStmt(.{ .switch_stmt = .{
        .cond = hit,
        .branches = try store.addCFSwitchBranches(&.{.{ .value = 1, .body = alias_a2 }}),
        .default_branch = set_out,
        .default_is_cold = false,
        .continuation = null,
    } }, .test_fixture);
    const compare = try store.addCFStmt(.{ .assign_low_level = .{
        .target = hit,
        .op = .num_is_eq,
        .rc_effect = try store.addRcEffect(LowLevelOp.num_is_eq.rcEffect()),
        .args = try store.addLocalSpan(&.{ built.cur, last }),
        .next = diverge,
    } }, .test_fixture);
    const last_lit = try store.addCFStmt(.{ .assign_literal = .{ .target = last, .value = .{ .i64_literal = .{ .value = 1, .layout_idx = .u64 } }, .next = compare } }, .test_fixture);
    store.getCFStmtPtr(alias_b).assign_ref.next = last_lit;

    try run(store, &f.layouts);

    // Walk the head's dispatch to the unchecked copy, if there is one. The
    // copy may only be entered after some `spare >= k` check with a literal
    // `k >= 1`, which reserves room for the diverging pass's extra append.
    const head = store.getCFStmtImmediate(built.loop).join;
    var literals = collections.DenseMap(LocalId, i128).init(testing.allocator);
    defer literals.deinit();
    var budgets_extra = false;
    var reached_copy = false;
    var cursor = head.body;
    var steps: usize = 0;
    while (steps < 64) : (steps += 1) {
        switch (store.getCFStmtImmediate(cursor).*) {
            .assign_literal => |lit| {
                if (lit.value == .i128_literal) try literals.put(lit.target, store.stmtRow(lit.value.i128_literal).value);
                if (lit.value == .i64_literal) try literals.put(lit.target, lit.value.i64_literal.value);
                cursor = lit.next;
            },
            .assign_low_level => |ll| {
                if (ll.op == .num_is_gte) {
                    if (literals.get(GuardedList.at(store.getLocalSpan(ll.args), 1))) |k| {
                        if (k >= 1) budgets_extra = true;
                    }
                }
                cursor = ll.next;
            },
            .switch_stmt => |sw| {
                const branches = store.getCFSwitchBranches(sw.branches);
                if (!sw.default_is_cold or GuardedList.borrowLen(branches) != 1) break;
                cursor = GuardedList.at(branches, 0).body;
            },
            .join => |inner| {
                const shape = try appendShapeOf(store, inner.body, head.id, inner.id);
                if (shape.jumps_to_copy == 0) {
                    cursor = inner.remainder;
                    continue;
                }
                reached_copy = shape.reserves == 0;
                break;
            },
            .init_uninitialized, .assign_ref, .assign_call, .assign_call_erased, .assign_packed_erased_fn, .assign_list, .assign_struct, .assign_tag, .store_struct, .store_tag, .set_local, .dyn, .debug, .expect, .expect_err, .runtime_error, .comptime_exhaustiveness_failed, .incref, .decref, .decref_if_initialized, .free, .switch_initialized_payload, .str_match, .str_match_set, .jump, .ret, .crash => break,
        }
    }
    try testing.expect(reached_copy);
    try testing.expect(budgets_extra);
}

test "promote leaves a counted loop unversioned when its exit arm returns to the head through a join" {
    var f = try PromoteTest.init(testing.allocator);
    defer f.deinit();
    const store = &f.store;
    const built = try CountedLoop.build(&f, 1, false);
    const head_join = store.getCFStmtImmediate(built.loop).join;
    const zero_lit = store.getCFStmt(head_join.body).assign_literal;
    const compare = store.getCFStmt(zero_lit.next).assign_low_level;
    const test_stmt = compare.next;

    // The body declares a join `K` before the loop's exit test, and the
    // test's exiting arm jumps to it:
    //
    //   loop J(out, cur):
    //     body: join K: body: cur2 = cur - 1; set out := out; set cur := cur2; jump J
    //           remainder: zero = 0; done = num_is_eq(cur, zero)
    //             switch done { 1 => jump K, default => ... append ...; jump J }
    //
    // Once `cur` reaches zero, `K` steps it below zero and the loop goes on
    // far past the iterations the head counted, so the spare capacity the
    // head measured does not cover its appends.
    const k_id = f.freshJoinPointId();
    const one2 = try store.addLocal(.{ .layout_idx = .u64 });
    const cur2 = try store.addLocal(.{ .layout_idx = .u64 });
    const kept = try store.addLocal(.{ .layout_idx = f.list });
    const k_jump = try store.addCFStmt(.{ .jump = .{ .target = built.join_id } }, .test_fixture);
    const k_set_cur = try store.addCFStmt(.{ .set_local = .{ .target = built.cur, .value = cur2, .mode = .initialize_join_param, .next = k_jump } }, .test_fixture);
    const k_set_out = try store.addCFStmt(.{ .set_local = .{ .target = built.out, .value = kept, .mode = .initialize_join_param, .next = k_set_cur } }, .test_fixture);
    const k_alias = try store.addCFStmt(.{ .assign_ref = .{ .target = kept, .op = .local(built.out), .next = k_set_out } }, .test_fixture);
    const k_step = try store.addCFStmt(.{ .assign_low_level = .{
        .target = cur2,
        .op = .num_int_sub_wrap,
        .rc_effect = try store.addRcEffect(LowLevelOp.num_int_sub_wrap.rcEffect()),
        .args = try store.addLocalSpan(&.{ built.cur, one2 }),
        .next = k_alias,
    } }, .test_fixture);
    const k_body = try store.addCFStmt(.{ .assign_literal = .{ .target = one2, .value = .{ .i64_literal = .{ .value = 1, .layout_idx = .u64 } }, .next = k_step } }, .test_fixture);
    const k = try store.addCFStmt(.{ .join = .{
        .id = k_id,
        .params = try store.addLocalSpan(&.{}),
        .body = k_body,
        .remainder = head_join.body,
    } }, .test_fixture);
    store.getCFStmtPtr(built.loop).join.body = k;
    const enter_k = try store.addCFStmt(.{ .jump = .{ .target = k_id } }, .test_fixture);
    const exit_value = GuardedList.at(store.getCFSwitchBranches(store.getCFStmt(test_stmt).switch_stmt.branches), 0).value;
    const exit_arm = try store.addCFSwitchBranches(&.{.{ .value = exit_value, .body = enter_k }});
    store.getCFStmtPtr(test_stmt).switch_stmt.branches = exit_arm;

    try run(store, &f.layouts);
    const head = store.getCFStmtImmediate(built.loop).join;
    const no_copy: LIR.JoinPointId = @fromBackingInt(@intCast(std.math.maxInt(u32)));
    const shape = try appendShapeOf(store, head.body, head.id, no_copy);
    try testing.expectEqual(AppendShape{ .switches = 2, .unsafe_appends = 1, .reserves = 1, .jumps_to_head = 2 }, shape);
}

test "promote leaves a counted loop unversioned when an append repeats through a loop of joins" {
    var f = try PromoteTest.init(testing.allocator);
    defer f.deinit();
    const store = &f.store;
    const built = try CountedLoop.build(&f, 1, false);

    // The loop's continuing arm enters `L`, which appends and may go back to
    // `L` through `M`, so one pass can run the append many times. Neither
    // join's own body jumps to it:
    //
    //   loop J(out, cur):
    //     body: join M(m): body: set lst := m; jump L
    //           remainder: join L(lst): body: ... a = ref lst; appended = append(a, elem); b = ref appended
    //                                     switch num_is_eq(cur, 1) {
    //                                       1 => set m := b; jump M
    //                                       default => set out := b; set cur := cur1; jump J }
    //             remainder: zero = 0; done = num_is_eq(cur, zero)
    //               switch done { 1 => ret out, default => set lst := out; jump L }
    const head_join = store.getCFStmtImmediate(built.loop).join;
    const zero_lit = store.getCFStmt(head_join.body).assign_literal;
    const test_stmt = store.getCFStmt(zero_lit.next).assign_low_level.next;
    const continue_arm = store.getCFStmt(test_stmt).switch_stmt.default_branch;
    const decrement = store.getCFStmt(continue_arm).assign_literal.next;
    const elem_lit = store.getCFStmt(decrement).assign_low_level.next;
    const alias_a = store.getCFStmt(elem_lit).assign_literal.next;
    const alias_b = store.getCFStmt(built.append_call).assign_call.next;
    const b = store.getCFStmt(alias_b).assign_ref.target;
    const set_out = store.getCFStmt(alias_b).assign_ref.next;

    const l_id = f.freshJoinPointId();
    const m_id = f.freshJoinPointId();
    const lst = try store.addLocal(.{ .layout_idx = f.list });
    const m = try store.addLocal(.{ .layout_idx = f.list });
    const last = try store.addLocal(.{ .layout_idx = .u64 });
    const hit = try store.addLocal(.{ .layout_idx = .bool });
    store.getCFStmtPtr(alias_a).assign_ref.op = .local(lst);

    const enter_m = try store.addCFStmt(.{ .jump = .{ .target = m_id } }, .test_fixture);
    const set_m = try store.addCFStmt(.{ .set_local = .{ .target = m, .value = b, .mode = .initialize_join_param, .next = enter_m } }, .test_fixture);
    const again = try store.addCFStmt(.{ .switch_stmt = .{
        .cond = hit,
        .branches = try store.addCFSwitchBranches(&.{.{ .value = 1, .body = set_m }}),
        .default_branch = set_out,
        .default_is_cold = false,
        .continuation = null,
    } }, .test_fixture);
    const compare = try store.addCFStmt(.{ .assign_low_level = .{
        .target = hit,
        .op = .num_is_eq,
        .rc_effect = try store.addRcEffect(LowLevelOp.num_is_eq.rcEffect()),
        .args = try store.addLocalSpan(&.{ built.cur, last }),
        .next = again,
    } }, .test_fixture);
    const last_lit = try store.addCFStmt(.{ .assign_literal = .{ .target = last, .value = .{ .i64_literal = .{ .value = 1, .layout_idx = .u64 } }, .next = compare } }, .test_fixture);
    store.getCFStmtPtr(alias_b).assign_ref.next = last_lit;
    const l = try store.addCFStmt(.{ .join = .{
        .id = l_id,
        .params = try store.addLocalSpan(&.{lst}),
        .body = continue_arm,
        .remainder = head_join.body,
    } }, .test_fixture);
    const m_jump = try store.addCFStmt(.{ .jump = .{ .target = l_id } }, .test_fixture);
    const m_body = try store.addCFStmt(.{ .set_local = .{ .target = lst, .value = m, .mode = .initialize_join_param, .next = m_jump } }, .test_fixture);
    const m_join = try store.addCFStmt(.{ .join = .{
        .id = m_id,
        .params = try store.addLocalSpan(&.{m}),
        .body = m_body,
        .remainder = l,
    } }, .test_fixture);
    store.getCFStmtPtr(built.loop).join.body = m_join;
    const enter_l = try store.addCFStmt(.{ .jump = .{ .target = l_id } }, .test_fixture);
    const set_lst = try store.addCFStmt(.{ .set_local = .{ .target = lst, .value = built.out, .mode = .initialize_join_param, .next = enter_l } }, .test_fixture);
    store.getCFStmtPtr(test_stmt).switch_stmt.default_branch = set_lst;

    try run(store, &f.layouts);

    // Promoted, so the append checks its limit, but not versioned: no copy
    // runs it unchecked.
    const head = store.getCFStmtImmediate(built.loop).join;
    try testing.expectEqual(@as(usize, 3), store.getLocalSpan(head.params).len);
    const no_copy: LIR.JoinPointId = @fromBackingInt(@intCast(std.math.maxInt(u32)));
    const shape = try appendShapeOf(store, head.body, head.id, no_copy);
    try testing.expectEqual(AppendShape{ .switches = 3, .unsafe_appends = 1, .reserves = 1, .jumps_to_head = 1 }, shape);
}

fn expectSlackVersioned(store: *LirStore, built: CountedLoop) (Allocator.Error || error{ TestExpectedEqual, TestUnexpectedResult })!void {

    // The loop carries the list, the counter and the limit.
    const head = store.getCFStmtImmediate(built.loop).join;
    const params = store.getLocalSpan(head.params);
    try testing.expectEqual(@as(usize, 3), params.len);
    const limit_param = GuardedList.at(params, 2);

    // The head computes the remaining iterations (`cur - 0`) and the
    // chain's spare (`limit - len(out)`), then dispatches on spare covering
    // the remaining iterations.
    const limit_lit = store.getCFStmtImmediate(head.body).assign_literal;
    try testing.expectEqual(@as(i128, 0), store.stmtRow(limit_lit.value.i128_literal).value);
    const remaining = store.getCFStmtImmediate(limit_lit.next).assign_low_level;
    try testing.expectEqual(LowLevelOp.num_int_sub_wrap, remaining.op);
    try testing.expectEqual(built.cur, GuardedList.at(store.getLocalSpan(remaining.args), 0));
    const len = store.getCFStmtImmediate(remaining.next).assign_low_level;
    try testing.expectEqual(LowLevelOp.list_len, len.op);
    try testing.expectEqual(built.out, GuardedList.at(store.getLocalSpan(len.args), 0));
    const spare = store.getCFStmtImmediate(len.next).assign_low_level;
    try testing.expectEqual(LowLevelOp.num_int_sub_wrap, spare.op);
    try testing.expectEqual(limit_param, GuardedList.at(store.getLocalSpan(spare.args), 0));
    const fits = store.getCFStmtImmediate(spare.next).assign_low_level;
    try testing.expectEqual(LowLevelOp.num_is_gte, fits.op);
    try testing.expectEqual(spare.target, GuardedList.at(store.getLocalSpan(fits.args), 0));
    try testing.expectEqual(remaining.target, GuardedList.at(store.getLocalSpan(fits.args), 1));
    const dispatch = store.getCFStmtImmediate(fits.next).switch_stmt;
    try testing.expectEqual(fits.target, dispatch.cond);
    try testing.expect(dispatch.default_is_cold);
    const branches = store.getCFSwitchBranches(dispatch.branches);
    try testing.expectEqual(@as(usize, 1), branches.len);
    const copy = store.getCFStmtImmediate(GuardedList.at(branches, 0).body).join;
    try testing.expect(copy.id != head.id);
    try testing.expectEqual(head.params, copy.params);
    try testing.expectEqual(copy.id, store.getCFStmtImmediate(copy.remainder).jump.target);

    // The copy appends unchecked and returns to itself: its one switch is
    // the loop's own exit test. The checked body keeps the limit diamond
    // and returns to the head.
    const fast = try appendShapeOf(store, copy.body, head.id, copy.id);
    try testing.expectEqual(AppendShape{ .switches = 1, .unsafe_appends = 1, .jumps_to_copy = 1 }, fast);
    const checked = try appendShapeOf(store, dispatch.default_branch, head.id, copy.id);
    try testing.expectEqual(AppendShape{ .switches = 2, .unsafe_appends = 1, .reserves = 1, .jumps_to_head = 1 }, checked);
}

test "promote leaves a counted append loop unversioned when its counter steps by more than one" {
    var f = try PromoteTest.init(testing.allocator);
    defer f.deinit();
    const store = &f.store;
    const built = try CountedLoop.build(&f, 2, false);

    try run(store, &f.layouts);

    // Promoted (the limit parameter is there), but the body still starts
    // with the loop's own exit test rather than a slack dispatch.
    const head = store.getCFStmtImmediate(built.loop).join;
    try testing.expectEqual(@as(usize, 3), store.getLocalSpan(head.params).len);
    const first = store.getCFStmt(head.body);
    try testing.expect(first == .assign_literal);
    try testing.expectEqual(@as(i64, 0), first.assign_literal.value.i64_literal.value);
    const shape = try appendShapeOf(store, head.body, head.id, @fromBackingInt(@intCast(std.math.maxInt(u32))));
    try testing.expectEqual(AppendShape{ .switches = 2, .unsafe_appends = 1, .reserves = 1, .jumps_to_head = 1 }, shape);
}

test "promote leaves a tainted chain alone" {
    var f = try PromoteTest.init(testing.allocator);
    defer f.deinit();
    const store = &f.store;
    const append_proc = try f.addAppendHelper();

    // Same loop, but the appended value also escapes into a struct build
    // before feeding the back edge, so the chain is tainted mid-spine.
    const pair = try f.layouts.putStructFields(&[_]layout_mod.StructField{
        .{ .index = 0, .layout = f.list },
    });
    const out = try store.addLocal(.{ .layout_idx = f.list });
    const init_list = try store.addLocal(.{ .layout_idx = f.list });
    const elem = try store.addLocal(.{ .layout_idx = .u8 });
    const a = try store.addLocal(.{ .layout_idx = f.list });
    const appended = try store.addLocal(.{ .layout_idx = f.list });
    const boxed = try store.addLocal(.{ .layout_idx = pair });
    const join_id = f.freshJoinPointId();

    const back_jump = try store.addCFStmt(.{ .jump = .{ .target = join_id } }, .test_fixture);
    const back_set = try store.addCFStmt(.{ .set_local = .{
        .target = out,
        .value = appended,
        .mode = .initialize_join_param,
        .next = back_jump,
    } }, .test_fixture);
    const escape = try store.addCFStmt(.{ .assign_struct = .{
        .target = boxed,
        .fields = try store.addLocalSpan(&.{appended}),
        .next = back_set,
    } }, .test_fixture);
    const append_call = try store.addCFStmt(.{ .assign_call = .{
        .target = appended,
        .proc = append_proc,
        .args = try store.addLocalSpan(&.{ a, elem }),
        .next = escape,
    } }, .test_fixture);
    const alias_a = try store.addCFStmt(.{ .assign_ref = .{
        .target = a,
        .op = .local(out),
        .next = append_call,
    } }, .test_fixture);

    const entry_jump = try store.addCFStmt(.{ .jump = .{ .target = join_id } }, .test_fixture);
    const entry_set = try store.addCFStmt(.{ .set_local = .{
        .target = out,
        .value = init_list,
        .mode = .initialize_join_param,
        .next = entry_jump,
    } }, .test_fixture);
    const loop = try store.addCFStmt(.{ .join = .{
        .id = join_id,
        .params = try store.addLocalSpan(&.{out}),
        .body = alias_a,
        .remainder = entry_set,
    } }, .test_fixture);
    _ = try store.addProcSpec(.{
        .name = store.freshSyntheticSymbol(),
        .identity = LIR.ProcIdentity.forTest(5),
        .args = LIR.LocalSpan.empty(),
        .body = .some(loop),
        .ret_layout = f.list,
    }, .none);

    const before = @import("use_order.zig").topology_builds;
    try run(store, &f.layouts);
    try testing.expectEqual(before, @import("use_order.zig").topology_builds);

    // Nothing changed: the call is still a call and the loop still has one
    // parameter.
    try testing.expect(store.getCFStmtImmediate(append_call).* == .assign_call);
    const unchanged = store.getCFStmtImmediate(loop).join;
    try testing.expectEqual(@as(usize, 1), store.getLocalSpan(unchanged.params).len);
}

test "promote ignores a join without a back edge" {
    var f = try PromoteTest.init(testing.allocator);
    defer f.deinit();
    const store = &f.store;
    const append_proc = try f.addAppendHelper();

    // join J(out): body appends once and returns; remainder enters. No jump
    // back to J from its body, so J is not a loop.
    const out = try store.addLocal(.{ .layout_idx = f.list });
    const init_list = try store.addLocal(.{ .layout_idx = f.list });
    const elem = try store.addLocal(.{ .layout_idx = .u8 });
    const a = try store.addLocal(.{ .layout_idx = f.list });
    const appended = try store.addLocal(.{ .layout_idx = f.list });
    const join_id = f.freshJoinPointId();

    const ret = try store.addCFStmt(.{ .ret = .{ .value = appended } }, .test_fixture);
    const append_call = try store.addCFStmt(.{ .assign_call = .{
        .target = appended,
        .proc = append_proc,
        .args = try store.addLocalSpan(&.{ a, elem }),
        .next = ret,
    } }, .test_fixture);
    const alias_a = try store.addCFStmt(.{ .assign_ref = .{
        .target = a,
        .op = .local(out),
        .next = append_call,
    } }, .test_fixture);
    const entry_jump = try store.addCFStmt(.{ .jump = .{ .target = join_id } }, .test_fixture);
    const entry_set = try store.addCFStmt(.{ .set_local = .{
        .target = out,
        .value = init_list,
        .mode = .initialize_join_param,
        .next = entry_jump,
    } }, .test_fixture);
    const loop = try store.addCFStmt(.{ .join = .{
        .id = join_id,
        .params = try store.addLocalSpan(&.{out}),
        .body = alias_a,
        .remainder = entry_set,
    } }, .test_fixture);
    _ = try store.addProcSpec(.{
        .name = store.freshSyntheticSymbol(),
        .identity = LIR.ProcIdentity.forTest(4),
        .args = LIR.LocalSpan.empty(),
        .body = .some(loop),
        .ret_layout = f.list,
    }, .none);

    const before = @import("use_order.zig").topology_builds;
    try run(store, &f.layouts);
    try testing.expectEqual(before, @import("use_order.zig").topology_builds);

    try testing.expect(store.getCFStmtImmediate(append_call).* == .assign_call);
    const unchanged = store.getCFStmtImmediate(loop).join;
    try testing.expectEqual(@as(usize, 1), store.getLocalSpan(unchanged.params).len);
}

/// What one loop body contains, for checking a versioned loop's two arms.
const BodyShape = struct {
    switches: u32 = 0,
    checked_sets: u32 = 0,
    unchecked_sets: u32 = 0,
    jumps_to_head: u32 = 0,
    jumps_to_copy: u32 = 0,
};

fn shapeOf(store: *LirStore, root: CFStmtId, head: LIR.JoinPointId, copy: LIR.JoinPointId) Allocator.Error!BodyShape {
    var stmts = try body_clone.ReachableStmts.init(store, root);
    defer stmts.deinit();
    var shape = BodyShape{};
    while (try stmts.next()) |id| {
        switch (store.getCFStmtImmediate(id).*) {
            .switch_stmt => shape.switches += 1,
            .assign_low_level => |s| {
                if (s.op == .list_set) shape.checked_sets += 1;
                if (s.op == .list_set_in_place_unsafe) shape.unchecked_sets += 1;
            },
            .jump => |s| {
                if (s.target == head) shape.jumps_to_head += 1;
                if (s.target == copy) shape.jumps_to_copy += 1;
            },
            .init_uninitialized,
            .assign_ref,
            .assign_literal,
            .assign_call,
            .assign_call_erased,
            .assign_packed_erased_fn,
            .assign_list,
            .assign_struct,
            .assign_tag,
            .store_struct,
            .store_tag,
            .set_local,
            .dyn,
            .debug,
            .expect,
            .expect_err,
            .runtime_error,
            .comptime_exhaustiveness_failed,
            .incref,
            .decref,
            .decref_if_initialized,
            .free,
            .switch_initialized_payload,
            .str_match,
            .str_match_set,
            .join,
            .ret,
            .crash,
            => {},
        }
    }
    return shape;
}

/// A set site `target = list_set(list, 0, 9)` followed by `next`, returning
/// the head statement.
fn addSetSite(f: *PromoteTest, target: LocalId, list: LocalId, next: CFStmtId) Allocator.Error!CFStmtId {
    const store = &f.store;
    const idx = try store.addLocal(.{ .layout_idx = .u64 });
    const elem = try store.addLocal(.{ .layout_idx = .u8 });
    const set_stmt = try store.addCFStmt(.{ .assign_low_level = .{
        .target = target,
        .op = .list_set,
        .rc_effect = try store.addRcEffect(LowLevelOp.list_set.rcEffect()),
        .args = try store.addLocalSpan(&.{ list, idx, elem }),
        .next = next,
    } }, .test_fixture);
    const elem_lit = try store.addCFStmt(.{ .assign_literal = .{
        .target = elem,
        .value = .{ .i64_literal = .{ .value = 9, .layout_idx = .u8 } },
        .next = set_stmt,
    } }, .test_fixture);
    return try store.addCFStmt(.{ .assign_literal = .{
        .target = idx,
        .value = .{ .i64_literal = .{ .value = 0, .layout_idx = .u64 } },
        .next = elem_lit,
    } }, .test_fixture);
}

test "promote versions a set loop into a dispatching head and a unique-only copy" {
    var f = try PromoteTest.init(testing.allocator);
    defer f.deinit();
    const store = &f.store;

    // loop J(out):
    //   body: a = ref out; s = list_set(a, 0, 9); b = ref s
    //         set out := b; jump J
    //   remainder: set out := init; jump J
    const out = try store.addLocal(.{ .layout_idx = f.list });
    const init_list = try store.addLocal(.{ .layout_idx = f.list });
    const a = try store.addLocal(.{ .layout_idx = f.list });
    const s = try store.addLocal(.{ .layout_idx = f.list });
    const b = try store.addLocal(.{ .layout_idx = f.list });
    const join_id = f.freshJoinPointId();

    const back_jump = try store.addCFStmt(.{ .jump = .{ .target = join_id } }, .test_fixture);
    const back_set = try store.addCFStmt(.{ .set_local = .{
        .target = out,
        .value = b,
        .mode = .initialize_join_param,
        .next = back_jump,
    } }, .test_fixture);
    const alias_b = try store.addCFStmt(.{ .assign_ref = .{
        .target = b,
        .op = .local(s),
        .next = back_set,
    } }, .test_fixture);
    const site = try addSetSite(&f, s, a, alias_b);
    const alias_a = try store.addCFStmt(.{ .assign_ref = .{
        .target = a,
        .op = .local(out),
        .next = site,
    } }, .test_fixture);

    const entry_jump = try store.addCFStmt(.{ .jump = .{ .target = join_id } }, .test_fixture);
    const entry_set = try store.addCFStmt(.{ .set_local = .{
        .target = out,
        .value = init_list,
        .mode = .initialize_join_param,
        .next = entry_jump,
    } }, .test_fixture);
    const loop = try store.addCFStmt(.{ .join = .{
        .id = join_id,
        .params = try store.addLocalSpan(&.{out}),
        .body = alias_a,
        .remainder = entry_set,
    } }, .test_fixture);
    _ = try store.addProcSpec(.{
        .name = store.freshSyntheticSymbol(),
        .identity = LIR.ProcIdentity.forTest(3),
        .args = LIR.LocalSpan.empty(),
        .body = .some(loop),
        .ret_layout = f.list,
    }, .none);

    try run(store, &f.layouts);

    // The loop carries the list, its limit, and its owned flag.
    const head = store.getCFStmtImmediate(loop).join;
    const params = store.getLocalSpan(head.params);
    try testing.expectEqual(@as(usize, 3), params.len);
    const owned_param = GuardedList.at(params, 2);

    // The head dispatches on the flag: the hot arm is a nested join sharing
    // the parameters, entered directly from its remainder; the cold arm is
    // the body as promoted.
    const dispatch = store.getCFStmtImmediate(head.body).switch_stmt;
    try testing.expectEqual(owned_param, dispatch.cond);
    try testing.expect(dispatch.default_is_cold);
    try testing.expectEqual(alias_a, dispatch.default_branch);
    const branches = store.getCFSwitchBranches(dispatch.branches);
    try testing.expectEqual(@as(usize, 1), branches.len);
    try testing.expectEqual(@as(u64, 1), GuardedList.at(branches, 0).value);
    const copy = store.getCFStmtImmediate(GuardedList.at(branches, 0).body).join;
    try testing.expect(copy.id != head.id);
    try testing.expectEqual(head.params, copy.params);
    try testing.expectEqual(copy.id, store.getCFStmtImmediate(copy.remainder).jump.target);

    // The copy stores in place with no dispatch and returns to itself; the
    // cold arm keeps the guarded pair and returns to the head.
    const hot = try shapeOf(store, copy.body, head.id, copy.id);
    try testing.expectEqual(BodyShape{ .unchecked_sets = 1, .jumps_to_copy = 1 }, hot);
    const cold = try shapeOf(store, alias_a, head.id, copy.id);
    try testing.expectEqual(BodyShape{ .switches = 1, .checked_sets = 1, .unchecked_sets = 1, .jumps_to_head = 1 }, cold);
}

test "promote keeps a foreign back edge on the head inside the copy" {
    var f = try PromoteTest.init(testing.allocator);
    defer f.deinit();
    const store = &f.store;

    // loop J(out):
    //   body: a = ref out; c = 1
    //         switch c { 1: s = list_set(a, 0, 9); b = ref s; set out := b; jump J
    //                    default: o = ref other; set out := o; jump J }
    //   remainder: set out := init; jump J
    // `other` is a proc argument the chain never carried, so its edge must
    // measure ownership again and re-enter the head.
    const out = try store.addLocal(.{ .layout_idx = f.list });
    const init_list = try store.addLocal(.{ .layout_idx = f.list });
    const other = try store.addLocal(.{ .layout_idx = f.list });
    const a = try store.addLocal(.{ .layout_idx = f.list });
    const c = try store.addLocal(.{ .layout_idx = .u8 });
    const s = try store.addLocal(.{ .layout_idx = f.list });
    const b = try store.addLocal(.{ .layout_idx = f.list });
    const o = try store.addLocal(.{ .layout_idx = f.list });
    const join_id = f.freshJoinPointId();

    const set_jump = try store.addCFStmt(.{ .jump = .{ .target = join_id } }, .test_fixture);
    const set_write = try store.addCFStmt(.{ .set_local = .{
        .target = out,
        .value = b,
        .mode = .initialize_join_param,
        .next = set_jump,
    } }, .test_fixture);
    const alias_b = try store.addCFStmt(.{ .assign_ref = .{
        .target = b,
        .op = .local(s),
        .next = set_write,
    } }, .test_fixture);
    const site = try addSetSite(&f, s, a, alias_b);

    const foreign_jump = try store.addCFStmt(.{ .jump = .{ .target = join_id } }, .test_fixture);
    const foreign_write = try store.addCFStmt(.{ .set_local = .{
        .target = out,
        .value = o,
        .mode = .initialize_join_param,
        .next = foreign_jump,
    } }, .test_fixture);
    const alias_o = try store.addCFStmt(.{ .assign_ref = .{
        .target = o,
        .op = .local(other),
        .next = foreign_write,
    } }, .test_fixture);

    const branch = try store.addCFStmt(.{ .switch_stmt = .{
        .cond = c,
        .branches = try store.addCFSwitchBranches(&.{.{ .value = 1, .body = site }}),
        .default_branch = alias_o,
        .continuation = null,
    } }, .test_fixture);
    const cond_lit = try store.addCFStmt(.{ .assign_literal = .{
        .target = c,
        .value = .{ .i64_literal = .{ .value = 1, .layout_idx = .u8 } },
        .next = branch,
    } }, .test_fixture);
    const alias_a = try store.addCFStmt(.{ .assign_ref = .{
        .target = a,
        .op = .local(out),
        .next = cond_lit,
    } }, .test_fixture);

    const entry_jump = try store.addCFStmt(.{ .jump = .{ .target = join_id } }, .test_fixture);
    const entry_set = try store.addCFStmt(.{ .set_local = .{
        .target = out,
        .value = init_list,
        .mode = .initialize_join_param,
        .next = entry_jump,
    } }, .test_fixture);
    const loop = try store.addCFStmt(.{ .join = .{
        .id = join_id,
        .params = try store.addLocalSpan(&.{out}),
        .body = alias_a,
        .remainder = entry_set,
    } }, .test_fixture);
    _ = try store.addProcSpec(.{
        .name = store.freshSyntheticSymbol(),
        .identity = LIR.ProcIdentity.forTest(2),
        .args = try store.addLocalSpan(&.{other}),
        .body = .some(loop),
        .ret_layout = f.list,
    }, .none);

    try run(store, &f.layouts);

    const head = store.getCFStmtImmediate(loop).join;
    const dispatch = store.getCFStmtImmediate(head.body).switch_stmt;
    const copy = store.getCFStmtImmediate(GuardedList.at(store.getCFSwitchBranches(dispatch.branches), 0).body).join;

    // Inside the copy the set edge returns to the copy while the foreign
    // edge, whose list was measured fresh, re-enters the head. Its own
    // condition switch survives; only the set dispatch folded.
    const hot = try shapeOf(store, copy.body, head.id, copy.id);
    try testing.expectEqual(BodyShape{ .switches = 1, .unchecked_sets = 1, .jumps_to_head = 1, .jumps_to_copy = 1 }, hot);
    const cold = try shapeOf(store, alias_a, head.id, copy.id);
    try testing.expectEqual(BodyShape{ .switches = 2, .checked_sets = 1, .unchecked_sets = 1, .jumps_to_head = 2 }, cold);
}

test "promote initializes merged metadata on every incoming definition" {
    var f = try PromoteTest.init(testing.allocator);
    defer f.deinit();
    const store = &f.store;

    // The merge has a tracked list_set result on one edge and an outside list
    // on the other. Both definitions must initialize the same metadata locals;
    // the outside edge must also prevent a direct back edge to the unique copy.
    const out = try store.addLocal(.{ .layout_idx = f.list });
    const initial = try store.addLocal(.{ .layout_idx = f.list });
    const other = try store.addLocal(.{ .layout_idx = f.list });
    const condition = try store.addLocal(.{ .layout_idx = .bool });
    const updated = try store.addLocal(.{ .layout_idx = f.list });
    const merged = try store.addLocal(.{ .layout_idx = f.list });
    const loop_id = f.freshJoinPointId();
    const merge_id = f.freshJoinPointId();
    const back_jump = try store.addCFStmt(.{ .jump = .{ .target = loop_id } }, .test_fixture);
    const back_write = try store.addCFStmt(.{ .set_local = .{
        .target = out,
        .value = merged,
        .mode = .initialize_join_param,
        .next = back_jump,
    } }, .test_fixture);
    const tracked_jump = try store.addCFStmt(.{ .jump = .{ .target = merge_id } }, .test_fixture);
    const tracked = try store.addCFStmt(.{ .assign_ref = .{
        .target = merged,
        .op = .local(updated),
        .next = tracked_jump,
    } }, .test_fixture);
    const set_site = try addSetSite(&f, updated, out, tracked);
    const foreign_jump = try store.addCFStmt(.{ .jump = .{ .target = merge_id } }, .test_fixture);
    const foreign = try store.addCFStmt(.{ .assign_ref = .{
        .target = merged,
        .op = .local(other),
        .next = foreign_jump,
    } }, .test_fixture);
    const branch = try store.addCFStmt(.{ .switch_stmt = .{
        .cond = condition,
        .branches = try store.addCFSwitchBranches(&.{.{ .value = 1, .body = set_site }}),
        .default_branch = foreign,
        .continuation = null,
    } }, .test_fixture);
    const merge = try store.addCFStmt(.{ .join = .{
        .id = merge_id,
        .params = LIR.LocalSpan.empty(),
        .body = back_write,
        .remainder = branch,
    } }, .test_fixture);
    const entry_jump = try store.addCFStmt(.{ .jump = .{ .target = loop_id } }, .test_fixture);
    const entry = try store.addCFStmt(.{ .set_local = .{
        .target = out,
        .value = initial,
        .mode = .initialize_join_param,
        .next = entry_jump,
    } }, .test_fixture);
    const loop = try store.addCFStmt(.{ .join = .{
        .id = loop_id,
        .params = try store.addLocalSpan(&.{out}),
        .body = merge,
        .remainder = entry,
    } }, .test_fixture);
    _ = try store.addProcSpec(.{
        .name = store.freshSyntheticSymbol(),
        .identity = LIR.ProcIdentity.forTest(1),
        .args = try store.addLocalSpan(&.{ initial, other, condition }),
        .body = .some(loop),
        .ret_layout = f.list,
    }, .none);

    try run(store, &f.layouts);

    const prepare = store.getCFStmtImmediate(foreign).assign_low_level;
    try testing.expectEqual(LowLevelOp.list_map_prepare_reuse, prepare.op);
    try testing.expectEqual(merged, prepare.target);
    try testing.expectEqual(other, GuardedList.at(store.getLocalSpan(prepare.args), 0));
    const spare = store.getCFStmtImmediate(prepare.next).assign_low_level;
    try testing.expectEqual(LowLevelOp.list_slack_unique, spare.op);
    try testing.expectEqual(merged, GuardedList.at(store.getLocalSpan(spare.args), 0));
    const length = store.getCFStmtImmediate(spare.next).assign_low_level;
    try testing.expectEqual(LowLevelOp.list_len, length.op);
    const limit = store.getCFStmtImmediate(length.next).assign_low_level;
    try testing.expectEqual(LowLevelOp.num_int_add_wrap, limit.op);
    const owned = store.getCFStmtImmediate(limit.next).assign_low_level;
    try testing.expectEqual(LowLevelOp.list_owned_unique, owned.op);
    try testing.expectEqual(merged, GuardedList.at(store.getLocalSpan(owned.args), 0));
    try testing.expectEqual(foreign_jump, owned.next);

    const forwarded_limit = store.getCFStmtImmediate(store.getCFStmtImmediate(tracked).assign_ref.next).assign_ref;
    try testing.expectEqual(limit.target, forwarded_limit.target);
    const forwarded_owned = store.getCFStmtImmediate(forwarded_limit.next).assign_ref;
    try testing.expectEqual(owned.target, forwarded_owned.target);
    try testing.expectEqual(tracked_jump, forwarded_owned.next);
    try testing.expectEqual(limit.target, store.getCFStmtImmediate(back_write).set_local.value);
    try testing.expectEqual(owned.target, store.getCFStmtImmediate(store.getCFStmtImmediate(back_write).set_local.next).set_local.value);

    const head = store.getCFStmtImmediate(loop).join;
    const dispatch = store.getCFStmtImmediate(head.body).switch_stmt;
    const copy = store.getCFStmtImmediate(GuardedList.at(store.getCFSwitchBranches(dispatch.branches), 0).body).join;
    const hot = try shapeOf(store, copy.body, head.id, copy.id);
    try testing.expectEqual(@as(u32, 1), hot.jumps_to_head);
    try testing.expectEqual(@as(u32, 0), hot.jumps_to_copy);
}

test "promote skips metadata topology for a read-only loop beside an unrelated append" {
    var f = try PromoteTest.init(testing.allocator);
    defer f.deinit();
    const store = &f.store;
    const append_proc = try f.addAppendHelper();
    const out = try store.addLocal(.{ .layout_idx = f.list });
    const initial = try store.addLocal(.{ .layout_idx = f.list });
    const other = try store.addLocal(.{ .layout_idx = f.list });
    const item = try store.addLocal(.{ .layout_idx = .u8 });
    const appended = try store.addLocal(.{ .layout_idx = f.list });
    const alias = try store.addLocal(.{ .layout_idx = f.list });
    const join = f.freshJoinPointId();
    const back = try store.addCFStmt(.{ .jump = .{ .target = join } }, .test_fixture);
    const set_back = try store.addCFStmt(.{ .set_local = .{ .target = out, .value = alias, .mode = .initialize_join_param, .next = back } }, .test_fixture);
    const body = try store.addCFStmt(.{ .assign_ref = .{ .target = alias, .op = .local(out), .next = set_back } }, .test_fixture);
    const entry = try store.addCFStmt(.{ .jump = .{ .target = join } }, .test_fixture);
    const initialize = try store.addCFStmt(.{ .set_local = .{ .target = out, .value = initial, .mode = .initialize_join_param, .next = entry } }, .test_fixture);
    const append = try store.addCFStmt(.{ .assign_call = .{ .target = appended, .proc = append_proc, .args = try store.addLocalSpan(&.{ other, item }), .next = initialize } }, .test_fixture);
    const loop = try store.addCFStmt(.{ .join = .{ .id = join, .params = try store.addLocalSpan(&.{out}), .body = body, .remainder = append } }, .test_fixture);
    _ = try store.addProcSpec(.{
        .name = store.freshSyntheticSymbol(),
        .identity = LIR.ProcIdentity.forTest(171),
        .args = try store.addLocalSpan(&.{ initial, other, item }),
        .body = .some(loop),
        .ret_layout = f.list,
    }, .none);
    const before = @import("use_order.zig").topology_builds;
    try run(store, &f.layouts);
    try testing.expectEqual(before, @import("use_order.zig").topology_builds);
    try testing.expect(store.getCFStmtImmediate(append).* == .assign_call);
    try testing.expectEqual(@as(usize, 1), store.getLocalSpan(store.getCFStmtImmediate(loop).join.params).len);
}

test "promote measures a tail-recursive loop's argument at its entry and versions the loop" {
    var f = try PromoteTest.init(testing.allocator);
    defer f.deinit();
    const store = &f.store;

    // The shape plain TCE gives a tail-recursive procedure: the loop's
    // parameter is the procedure's own argument, and the remainder enters
    // the loop without writing it.
    // proc(out):
    //   loop J(out):
    //     body: a = ref out; s = list_set(a, 0, 9); b = ref s
    //           set out := b; jump J
    //     remainder: jump J
    const out = try store.addLocal(.{ .layout_idx = f.list });
    const a = try store.addLocal(.{ .layout_idx = f.list });
    const s = try store.addLocal(.{ .layout_idx = f.list });
    const b = try store.addLocal(.{ .layout_idx = f.list });
    const join_id = f.freshJoinPointId();

    const back_jump = try store.addCFStmt(.{ .jump = .{ .target = join_id } }, .test_fixture);
    const back_set = try store.addCFStmt(.{ .set_local = .{
        .target = out,
        .value = b,
        .mode = .initialize_join_param,
        .next = back_jump,
    } }, .test_fixture);
    const alias_b = try store.addCFStmt(.{ .assign_ref = .{ .target = b, .op = .local(s), .next = back_set } }, .test_fixture);
    const site = try addSetSite(&f, s, a, alias_b);
    const alias_a = try store.addCFStmt(.{ .assign_ref = .{ .target = a, .op = .local(out), .next = site } }, .test_fixture);
    const entry_jump = try store.addCFStmt(.{ .jump = .{ .target = join_id } }, .test_fixture);
    const loop = try store.addCFStmt(.{ .join = .{
        .id = join_id,
        .params = try store.addLocalSpan(&.{out}),
        .body = alias_a,
        .remainder = entry_jump,
    } }, .test_fixture);
    _ = try store.addProcSpec(.{
        .name = store.freshSyntheticSymbol(),
        .identity = LIR.ProcIdentity.forTest(4),
        .args = try store.addLocalSpan(&.{out}),
        .body = .some(loop),
        .ret_layout = f.list,
    }, .none);

    try run(store, &f.layouts);

    const head = store.getCFStmtImmediate(loop).join;
    const params = store.getLocalSpan(head.params);
    try testing.expectEqual(@as(usize, 3), params.len);
    try testing.expectEqual(out, GuardedList.at(params, 0));
    const limit_param = GuardedList.at(params, 1);
    const owned_param = GuardedList.at(params, 2);

    // The entry acquires the argument's unit, measures it, and writes the
    // list and both metadata parameters before jumping to the head.
    const prepare = store.getCFStmtImmediate(head.remainder).assign_low_level;
    try testing.expectEqual(LowLevelOp.list_map_prepare_reuse, prepare.op);
    try testing.expectEqual(out, GuardedList.at(store.getLocalSpan(prepare.args), 0));
    const incoming = prepare.target;
    var measured_slack = false;
    var measured_owned = false;
    var wrote_limit = false;
    var wrote_owned = false;
    var wrote_list = false;
    var current = prepare.next;
    while (true) {
        switch (store.getCFStmtImmediate(current).*) {
            .assign_low_level => |st| {
                const operand = GuardedList.at(store.getLocalSpan(st.args), 0);
                if (st.op == .list_slack_unique) measured_slack = operand == incoming;
                if (st.op == .list_owned_unique) measured_owned = operand == incoming;
                current = st.next;
            },
            .set_local => |st| {
                try testing.expect(st.mode == .initialize_join_param);
                if (st.target == limit_param) wrote_limit = true;
                if (st.target == owned_param) wrote_owned = true;
                if (st.target == out) wrote_list = st.value == incoming;
                current = st.next;
            },
            .jump => |st| {
                try testing.expectEqual(join_id, st.target);
                break;
            },
            .init_uninitialized,
            .assign_ref,
            .assign_literal,
            .assign_call,
            .assign_call_erased,
            .assign_packed_erased_fn,
            .assign_list,
            .assign_struct,
            .assign_tag,
            .dyn,
            .store_struct,
            .store_tag,
            .debug,
            .expect,
            .expect_err,
            .runtime_error,
            .comptime_exhaustiveness_failed,
            .incref,
            .decref,
            .decref_if_initialized,
            .free,
            .switch_stmt,
            .switch_initialized_payload,
            .str_match,
            .str_match_set,
            .join,
            .ret,
            .crash,
            => return error.TestUnexpectedResult,
        }
    }
    try testing.expect(measured_slack and measured_owned and wrote_limit and wrote_owned and wrote_list);

    // The head dispatches on the flag measured at the entry; the copy stores
    // in place and returns to itself.
    const dispatch = store.getCFStmtImmediate(head.body).switch_stmt;
    try testing.expectEqual(owned_param, dispatch.cond);
    try testing.expectEqual(alias_a, dispatch.default_branch);
    const copy = store.getCFStmtImmediate(GuardedList.at(store.getCFSwitchBranches(dispatch.branches), 0).body).join;
    const hot = try shapeOf(store, copy.body, head.id, copy.id);
    try testing.expectEqual(BodyShape{ .unchecked_sets = 1, .jumps_to_copy = 1 }, hot);
    const cold = try shapeOf(store, alias_a, head.id, copy.id);
    try testing.expectEqual(BodyShape{ .switches = 1, .checked_sets = 1, .unchecked_sets = 1, .jumps_to_head = 1 }, cold);
}

test "promote leaves a tail-recursive loop alone when a back edge passes the argument along unwritten" {
    var f = try PromoteTest.init(testing.allocator);
    defer f.deinit();
    const store = &f.store;

    // proc(out, c):
    //   loop J(out, c):
    //     body: a = ref out; s = list_set(a, 0, 9)
    //           switch c { 1: set out := s; jump J
    //                      default: jump J }
    //     remainder: jump J
    // The default edge passes `out` along implicitly after its alias was
    // consumed, so the set must keep its uniqueness check.
    const out = try store.addLocal(.{ .layout_idx = f.list });
    const c = try store.addLocal(.{ .layout_idx = .u8 });
    const a = try store.addLocal(.{ .layout_idx = f.list });
    const s = try store.addLocal(.{ .layout_idx = f.list });
    const join_id = f.freshJoinPointId();

    const written_jump = try store.addCFStmt(.{ .jump = .{ .target = join_id } }, .test_fixture);
    const written = try store.addCFStmt(.{ .set_local = .{
        .target = out,
        .value = s,
        .mode = .initialize_join_param,
        .next = written_jump,
    } }, .test_fixture);
    const identity_jump = try store.addCFStmt(.{ .jump = .{ .target = join_id } }, .test_fixture);
    const branch = try store.addCFStmt(.{ .switch_stmt = .{
        .cond = c,
        .branches = try store.addCFSwitchBranches(&.{.{ .value = 1, .body = written }}),
        .default_branch = identity_jump,
        .continuation = null,
    } }, .test_fixture);
    const site = try addSetSite(&f, s, a, branch);
    const alias_a = try store.addCFStmt(.{ .assign_ref = .{ .target = a, .op = .local(out), .next = site } }, .test_fixture);
    const entry_jump = try store.addCFStmt(.{ .jump = .{ .target = join_id } }, .test_fixture);
    const loop = try store.addCFStmt(.{ .join = .{
        .id = join_id,
        .params = try store.addLocalSpan(&.{ out, c }),
        .body = alias_a,
        .remainder = entry_jump,
    } }, .test_fixture);
    _ = try store.addProcSpec(.{
        .name = store.freshSyntheticSymbol(),
        .identity = LIR.ProcIdentity.forTest(5),
        .args = try store.addLocalSpan(&.{ out, c }),
        .body = .some(loop),
        .ret_layout = f.list,
    }, .none);

    try run(store, &f.layouts);

    const head = store.getCFStmtImmediate(loop).join;
    try testing.expectEqual(@as(usize, 2), store.getLocalSpan(head.params).len);
    try testing.expectEqual(entry_jump, head.remainder);
    try testing.expect(store.getCFStmtImmediate(entry_jump).* == .jump);
    const shape = try shapeOf(store, head.body, head.id, head.id);
    try testing.expectEqual(@as(u32, 1), shape.checked_sets);
    try testing.expectEqual(@as(u32, 0), shape.unchecked_sets);
}

test "promote leaves a tail-recursive loop alone when the argument feeds a chain edge before the loop" {
    var f = try PromoteTest.init(testing.allocator);
    defer f.deinit();
    const store = &f.store;

    // proc(out, c):
    //   loop J(out):
    //     body: a = ref out; s = list_set(a, 0, 9); b = ref s
    //           set out := b; jump J
    //     remainder: switch c { 1: e = list_set(out, 0, 9); ret e
    //                           default: jump J }
    // The early exit's set runs before any entry measurement, so no metadata
    // exists for it and the loop stays unpromoted.
    const out = try store.addLocal(.{ .layout_idx = f.list });
    const c = try store.addLocal(.{ .layout_idx = .u8 });
    const a = try store.addLocal(.{ .layout_idx = f.list });
    const s = try store.addLocal(.{ .layout_idx = f.list });
    const b = try store.addLocal(.{ .layout_idx = f.list });
    const e = try store.addLocal(.{ .layout_idx = f.list });
    const join_id = f.freshJoinPointId();

    const back_jump = try store.addCFStmt(.{ .jump = .{ .target = join_id } }, .test_fixture);
    const back_set = try store.addCFStmt(.{ .set_local = .{
        .target = out,
        .value = b,
        .mode = .initialize_join_param,
        .next = back_jump,
    } }, .test_fixture);
    const alias_b = try store.addCFStmt(.{ .assign_ref = .{ .target = b, .op = .local(s), .next = back_set } }, .test_fixture);
    const site = try addSetSite(&f, s, a, alias_b);
    const alias_a = try store.addCFStmt(.{ .assign_ref = .{ .target = a, .op = .local(out), .next = site } }, .test_fixture);

    const exit_ret = try store.addCFStmt(.{ .ret = .{ .value = e } }, .test_fixture);
    const exit_site = try addSetSite(&f, e, out, exit_ret);
    const entry_jump = try store.addCFStmt(.{ .jump = .{ .target = join_id } }, .test_fixture);
    const branch = try store.addCFStmt(.{ .switch_stmt = .{
        .cond = c,
        .branches = try store.addCFSwitchBranches(&.{.{ .value = 1, .body = exit_site }}),
        .default_branch = entry_jump,
        .continuation = null,
    } }, .test_fixture);
    const loop = try store.addCFStmt(.{ .join = .{
        .id = join_id,
        .params = try store.addLocalSpan(&.{out}),
        .body = alias_a,
        .remainder = branch,
    } }, .test_fixture);
    _ = try store.addProcSpec(.{
        .name = store.freshSyntheticSymbol(),
        .identity = LIR.ProcIdentity.forTest(6),
        .args = try store.addLocalSpan(&.{ out, c }),
        .body = .some(loop),
        .ret_layout = f.list,
    }, .none);

    try run(store, &f.layouts);

    const head = store.getCFStmtImmediate(loop).join;
    try testing.expectEqual(@as(usize, 1), store.getLocalSpan(head.params).len);
    try testing.expect(store.getCFStmtImmediate(entry_jump).* == .jump);
    const shape = try shapeOf(store, loop, head.id, head.id);
    try testing.expectEqual(@as(u32, 2), shape.checked_sets);
    try testing.expectEqual(@as(u32, 0), shape.unchecked_sets);
}

fn countLowLevel(store: *LirStore, root: CFStmtId, op: LowLevelOp) Allocator.Error!u32 {
    var stmts = try body_clone.ReachableStmts.init(store, root);
    defer stmts.deinit();
    var count: u32 = 0;
    while (try stmts.next()) |id| {
        const stmt = store.getCFStmtImmediate(id);
        if (stmt.* == .assign_low_level and stmt.assign_low_level.op == op) count += 1;
    }
    return count;
}

/// An in-place update of `list` the way a checked index update lowers once
/// inlined, merging its two arms into `merged` through the join `merge`:
///
/// ```text
/// p = list_map_prepare_reuse(list); [boxed = struct { p }]; v = ref p
/// q = list_owned_unique(v)
/// switch q { 1: item = list_move_out_unsafe(p, i); w = list_map_write_unsafe(p, i, item)
///               set merged := w; jump merge
///            default: s = list_set(p, 0, 9); set merged := s; jump merge }
/// ```
const UpdateSite = struct {
    head: CFStmtId,
    query: CFStmtId,

    const CutKind = enum { none, set_len, sublist };

    /// `escape` stores the prepared list in a struct before the query.
    /// `cut` cuts the in-place arm's result with `list_set_len_unsafe` or
    /// `list_sublist` before it merges.
    fn build(f: *PromoteTest, list: LocalId, merged: LocalId, merge: LIR.JoinPointId, escape: bool, cut: CutKind) Allocator.Error!UpdateSite {
        const store = &f.store;
        const p = try store.addLocal(.{ .layout_idx = f.list });
        const v = try store.addLocal(.{ .layout_idx = f.list });
        const q = try store.addLocal(.{ .layout_idx = .u64 });
        const index = try store.addLocal(.{ .layout_idx = .u64 });
        const item = try store.addLocal(.{ .layout_idx = .u8 });
        const w = try store.addLocal(.{ .layout_idx = f.list });
        const s = try store.addLocal(.{ .layout_idx = f.list });

        const write_jump = try store.addCFStmt(.{ .jump = .{ .target = merge } }, .test_fixture);
        const in_place_result = if (cut != .none) try store.addLocal(.{ .layout_idx = f.list }) else w;
        const write_merge = try store.addCFStmt(.{ .set_local = .{ .target = merged, .value = in_place_result, .mode = .initialize_join_param, .next = write_jump } }, .test_fixture);
        const after_write = switch (cut) {
            .none => write_merge,
            .set_len => try store.addLowLevelStmt(in_place_result, .list_set_len_unsafe, &.{ w, index }, write_merge, .test_fixture),
            .sublist => try store.addLowLevelStmt(in_place_result, .list_sublist, &.{ w, index, index }, write_merge, .test_fixture),
        };
        const write = try store.addLowLevelStmt(w, .list_map_write_unsafe, &.{ p, index, item }, after_write, .test_fixture);
        const move_out = try store.addLowLevelStmt(item, .list_move_out_unsafe, &.{ p, index }, write, .test_fixture);

        const set_jump = try store.addCFStmt(.{ .jump = .{ .target = merge } }, .test_fixture);
        const set_merge = try store.addCFStmt(.{ .set_local = .{ .target = merged, .value = s, .mode = .initialize_join_param, .next = set_jump } }, .test_fixture);
        const set_site = try addSetSite(f, s, p, set_merge);

        const dispatch = try store.addCFStmt(.{ .switch_stmt = .{
            .cond = q,
            .branches = try store.addCFSwitchBranches(&.{.{ .value = 1, .body = move_out }}),
            .default_branch = set_site,
            .continuation = null,
        } }, .test_fixture);
        const query = try store.addLowLevelStmt(q, .list_owned_unique, &.{v}, dispatch, .test_fixture);
        const view = try store.addCFStmt(.{ .assign_ref = .{ .target = v, .op = .local(p), .next = query } }, .test_fixture);
        var after_prepare = view;
        if (escape) {
            const pair = try f.layouts.putStructFields(&[_]layout_mod.StructField{
                .{ .index = 0, .layout = f.list },
            });
            const boxed = try store.addLocal(.{ .layout_idx = pair });
            after_prepare = try store.addCFStmt(.{ .assign_struct = .{
                .target = boxed,
                .fields = try store.addLocalSpan(&.{p}),
                .next = view,
            } }, .test_fixture);
        }
        const prepare = try store.addLowLevelStmt(p, .list_map_prepare_reuse, &.{list}, after_prepare, .test_fixture);
        const index_lit = try store.addCFStmt(.{ .assign_literal = .{
            .target = index,
            .value = .{ .i64_literal = .{ .value = 0, .layout_idx = .u64 } },
            .next = prepare,
        } }, .test_fixture);
        return .{ .head = index_lit, .query = query };
    }
};

/// `loop J(out): a = ref out; <update of a into m>; M(m): set out := m; jump J`
/// entered by `set out := init; jump J`.
const UpdateLoop = struct {
    loop: CFStmtId,
    body: CFStmtId,
    site: UpdateSite,

    fn build(f: *PromoteTest, escape: bool, cut: UpdateSite.CutKind) Allocator.Error!UpdateLoop {
        const store = &f.store;
        const out = try store.addLocal(.{ .layout_idx = f.list });
        const init_list = try store.addLocal(.{ .layout_idx = f.list });
        const a = try store.addLocal(.{ .layout_idx = f.list });
        const m = try store.addLocal(.{ .layout_idx = f.list });
        const loop_id = f.freshJoinPointId();
        const merge_id = f.freshJoinPointId();

        const back_jump = try store.addCFStmt(.{ .jump = .{ .target = loop_id } }, .test_fixture);
        const back_set = try store.addCFStmt(.{ .set_local = .{ .target = out, .value = m, .mode = .initialize_join_param, .next = back_jump } }, .test_fixture);
        const site = try UpdateSite.build(f, a, m, merge_id, escape, cut);
        const alias_a = try store.addCFStmt(.{ .assign_ref = .{ .target = a, .op = .local(out), .next = site.head } }, .test_fixture);
        const merge = try store.addCFStmt(.{ .join = .{
            .id = merge_id,
            .params = try store.addLocalSpan(&.{m}),
            .body = back_set,
            .remainder = alias_a,
        } }, .test_fixture);

        const entry_jump = try store.addCFStmt(.{ .jump = .{ .target = loop_id } }, .test_fixture);
        const entry_set = try store.addCFStmt(.{ .set_local = .{ .target = out, .value = init_list, .mode = .initialize_join_param, .next = entry_jump } }, .test_fixture);
        const loop = try store.addCFStmt(.{ .join = .{
            .id = loop_id,
            .params = try store.addLocalSpan(&.{out}),
            .body = merge,
            .remainder = entry_set,
        } }, .test_fixture);
        _ = try store.addProcSpec(.{
            .name = store.freshSyntheticSymbol(),
            .identity = LIR.ProcIdentity.forTest(7),
            .args = LIR.LocalSpan.empty(),
            .body = .some(loop),
            .ret_layout = f.list,
        }, .none);
        return .{ .loop = loop, .body = merge, .site = site };
    }
};

test "promote answers an ownership query on a carried list in the unique-only copy" {
    var f = try PromoteTest.init(testing.allocator);
    defer f.deinit();
    const store = &f.store;
    const built = try UpdateLoop.build(&f, false, .none);

    try run(store, &f.layouts);

    // The loop carries the list, its limit, and its owned flag, and its
    // head dispatches on the flag.
    const head = store.getCFStmtImmediate(built.loop).join;
    const params = store.getLocalSpan(head.params);
    try testing.expectEqual(@as(usize, 3), params.len);
    const dispatch = store.getCFStmtImmediate(head.body).switch_stmt;
    try testing.expectEqual(GuardedList.at(params, 2), dispatch.cond);
    try testing.expectEqual(built.body, dispatch.default_branch);
    const copy = store.getCFStmtImmediate(GuardedList.at(store.getCFSwitchBranches(dispatch.branches), 0).body).join;

    // The copy asks nothing: the query is gone, its switch is the in-place
    // arm alone, and the merged list returns to the copy.
    const hot = try shapeOf(store, copy.body, head.id, copy.id);
    try testing.expectEqual(BodyShape{ .jumps_to_copy = 1 }, hot);
    try testing.expectEqual(@as(u32, 0), try countLowLevel(store, copy.body, .list_owned_unique));
    try testing.expectEqual(@as(u32, 1), try countLowLevel(store, copy.body, .list_map_prepare_reuse));
    try testing.expectEqual(@as(u32, 1), try countLowLevel(store, copy.body, .list_move_out_unsafe));
    try testing.expectEqual(@as(u32, 1), try countLowLevel(store, copy.body, .list_map_write_unsafe));

    // The cold arm keeps the query as written, with both of its arms; the
    // set in its copying arm is guarded by the flag.
    const query = store.getCFStmtImmediate(built.site.query).assign_low_level;
    try testing.expectEqual(LowLevelOp.list_owned_unique, query.op);
    try testing.expect(store.getCFStmtImmediate(query.next).* == .switch_stmt);
    const cold = try shapeOf(store, built.body, head.id, copy.id);
    try testing.expectEqual(BodyShape{ .switches = 2, .checked_sets = 1, .unchecked_sets = 1, .jumps_to_head = 1 }, cold);
    try testing.expectEqual(@as(u32, 1), try countLowLevel(store, built.body, .list_owned_unique));
    try testing.expectEqual(@as(u32, 1), try countLowLevel(store, built.body, .list_map_write_unsafe));

    // The transfer inside the body forwards the metadata it was handed:
    // only the entry edge measures.
    try testing.expectEqual(@as(u32, 1), try countLowLevel(store, head.remainder, .list_slack_unique));
    try testing.expectEqual(@as(u32, 0), try countLowLevel(store, built.body, .list_slack_unique));
}

test "promote leaves an ownership query alone when the answer could reach a length cut" {
    var f = try PromoteTest.init(testing.allocator);
    defer f.deinit();
    const store = &f.store;

    // The in-place arm cuts its result with `list_set_len_unsafe`, which a
    // seamless slice does not support. A flag of one holds for a unique
    // seamless slice, so it must not stand in for the query anywhere: every
    // version of the body that holds the in-place arm still asks first.
    const built = try UpdateLoop.build(&f, false, .set_len);

    try run(store, &f.layouts);

    const writes = try countLowLevel(store, built.loop, .list_map_write_unsafe);
    try testing.expect(writes >= 1);
    try testing.expectEqual(writes, try countDispatchedQueries(store, built.loop));
}

test "promote leaves an ownership query alone when a callee runs list_set_len_unsafe on the list" {
    var f = try PromoteTest.init(testing.allocator);
    defer f.deinit();
    const store = &f.store;

    const c_param = try store.addLocal(.{ .layout_idx = f.list });
    const c_len = try store.addLocal(.{ .layout_idx = .u64 });
    const c_cut = try store.addLocal(.{ .layout_idx = f.list });
    const c_ret = try store.addCFStmt(.{ .ret = .{ .value = c_cut } }, .test_fixture);
    const c_set_len = try store.addLowLevelStmt(c_cut, .list_set_len_unsafe, &.{ c_param, c_len }, c_ret, .test_fixture);
    const c_lit = try store.addCFStmt(.{ .assign_literal = .{
        .target = c_len,
        .value = .{ .i64_literal = .{ .value = 0, .layout_idx = .u64 } },
        .next = c_set_len,
    } }, .test_fixture);
    const callee = try store.addProcSpec(.{
        .name = store.freshSyntheticSymbol(),
        .identity = LIR.ProcIdentity.forTest(70),
        .args = try store.addLocalSpan(&.{c_param}),
        .body = .some(c_lit),
        .ret_layout = f.list,
    }, .none);

    const out = try store.addLocal(.{ .layout_idx = f.list });
    const init_list = try store.addLocal(.{ .layout_idx = f.list });
    const p = try store.addLocal(.{ .layout_idx = f.list });
    const q = try store.addLocal(.{ .layout_idx = .u8 });
    const idx = try store.addLocal(.{ .layout_idx = .u64 });
    const item = try store.addLocal(.{ .layout_idx = .u8 });
    const w = try store.addLocal(.{ .layout_idx = f.list });
    const s = try store.addLocal(.{ .layout_idx = f.list });
    const m = try store.addLocal(.{ .layout_idx = f.list });
    const loop_id = f.freshJoinPointId();
    const merge_id = f.freshJoinPointId();

    const back_jump = try store.addCFStmt(.{ .jump = .{ .target = loop_id } }, .test_fixture);
    const back_set = try store.addCFStmt(.{ .set_local = .{ .target = out, .value = m, .mode = .initialize_join_param, .next = back_jump } }, .test_fixture);
    const in_place_jump = try store.addCFStmt(.{ .jump = .{ .target = merge_id } }, .test_fixture);
    const in_place_set = try store.addCFStmt(.{ .set_local = .{ .target = m, .value = w, .mode = .initialize_join_param, .next = in_place_jump } }, .test_fixture);
    const write = try store.addLowLevelStmt(w, .list_map_write_unsafe, &.{ p, idx, item }, in_place_set, .test_fixture);
    const move_out = try store.addLowLevelStmt(item, .list_move_out_unsafe, &.{ p, idx }, write, .test_fixture);
    const set_jump = try store.addCFStmt(.{ .jump = .{ .target = merge_id } }, .test_fixture);
    const set_merge = try store.addCFStmt(.{ .set_local = .{ .target = m, .value = s, .mode = .initialize_join_param, .next = set_jump } }, .test_fixture);
    const set_site = try addSetSite(&f, s, p, set_merge);
    const dispatch = try store.addCFStmt(.{ .switch_stmt = .{
        .cond = q,
        .branches = try store.addCFSwitchBranches(&.{.{ .value = 1, .body = move_out }}),
        .default_branch = set_site,
        .continuation = null,
    } }, .test_fixture);
    const query = try store.addLowLevelStmt(q, .list_owned_unique, &.{p}, dispatch, .test_fixture);
    const prepare = try store.addLowLevelStmt(p, .list_map_prepare_reuse, &.{out}, query, .test_fixture);
    const idx_lit = try store.addCFStmt(.{ .assign_literal = .{
        .target = idx,
        .value = .{ .i64_literal = .{ .value = 0, .layout_idx = .u64 } },
        .next = prepare,
    } }, .test_fixture);
    const merge = try store.addCFStmt(.{ .join = .{
        .id = merge_id,
        .params = try store.addLocalSpan(&.{m}),
        .body = back_set,
        .remainder = idx_lit,
    } }, .test_fixture);

    // Remainder cuts `init_list` via `callee` before entering the loop, so
    // `init_list` -> `out` -> `p` reaches `whole_allocation` across the call.
    const cut_res = try store.addLocal(.{ .layout_idx = f.list });
    const entry_jump = try store.addCFStmt(.{ .jump = .{ .target = loop_id } }, .test_fixture);
    const entry_set = try store.addCFStmt(.{ .set_local = .{ .target = out, .value = cut_res, .mode = .initialize_join_param, .next = entry_jump } }, .test_fixture);
    const entry_call = try store.addCFStmt(.{ .assign_call = .{
        .target = cut_res,
        .proc = callee,
        .args = try store.addLocalSpan(&.{init_list}),
        .next = entry_set,
    } }, .test_fixture);
    const loop = try store.addCFStmt(.{ .join = .{
        .id = loop_id,
        .params = try store.addLocalSpan(&.{out}),
        .body = merge,
        .remainder = entry_call,
    } }, .test_fixture);
    _ = try store.addProcSpec(.{
        .name = store.freshSyntheticSymbol(),
        .identity = LIR.ProcIdentity.forTest(71),
        .args = try store.addLocalSpan(&.{init_list}),
        .body = .some(loop),
        .ret_layout = f.list,
    }, .none);

    try run(store, &f.layouts);

    const writes = try countLowLevel(store, loop, .list_map_write_unsafe);
    try testing.expect(writes >= 1);
    try testing.expectEqual(writes, try countDispatchedQueries(store, loop));
}

test "promote answers an ownership query when the in-place arm cuts with list_sublist" {
    var f = try PromoteTest.init(testing.allocator);
    defer f.deinit();
    const store = &f.store;

    // Like List.keep_if: the in-place arm uses .window moves and slices its
    // tail with `list_sublist`, which assumes only `.none`. The query in the
    // unique-only copy is answered by the carried flag.
    const built = try UpdateLoop.build(&f, false, .sublist);

    try run(store, &f.layouts);

    const head = store.getCFStmtImmediate(built.loop).join;
    const dispatch = store.getCFStmtImmediate(head.body).switch_stmt;
    const copy = store.getCFStmtImmediate(GuardedList.at(store.getCFSwitchBranches(dispatch.branches), 0).body).join;
    try testing.expectEqual(@as(u32, 0), try countDispatchedQueries(store, copy.body));
    try testing.expectEqual(@as(u32, 1), try countLowLevel(store, copy.body, .list_map_write_unsafe));
    try testing.expectEqual(@as(u32, 1), try countLowLevel(store, copy.body, .list_sublist));
}

/// The `list_owned_unique` statements under `root` whose next statement
/// switches on their answer: the queries an update asks, as opposed to the
/// flag measurements promotion adds.
fn countDispatchedQueries(store: *LirStore, root: CFStmtId) Allocator.Error!u32 {
    var stmts = try body_clone.ReachableStmts.init(store, root);
    defer stmts.deinit();
    var count: u32 = 0;
    while (try stmts.next()) |id| {
        const stmt = store.getCFStmtImmediate(id);
        if (stmt.* != .assign_low_level or stmt.assign_low_level.op != .list_owned_unique) continue;
        const next = store.getCFStmtImmediate(stmt.assign_low_level.next);
        if (next.* == .switch_stmt and next.switch_stmt.cond == stmt.assign_low_level.target) count += 1;
    }
    return count;
}

test "promote ends the chain at a transfer whose result escapes" {
    var f = try PromoteTest.init(testing.allocator);
    defer f.deinit();
    const store = &f.store;

    // The prepared list is also stored in a struct before the query, so the
    // struct may hold it when the query runs. The transfer is then an
    // unmodeled use of the loop's list and nothing past it is promoted.
    const built = try UpdateLoop.build(&f, true, .none);

    try run(store, &f.layouts);

    const unchanged = store.getCFStmtImmediate(built.loop).join;
    try testing.expectEqual(@as(usize, 1), store.getLocalSpan(unchanged.params).len);
    try testing.expectEqual(built.body, unchanged.body);
    try testing.expectEqual(LowLevelOp.list_owned_unique, store.getCFStmtImmediate(built.site.query).assign_low_level.op);
    try testing.expectEqual(@as(u32, 1), try countLowLevel(store, built.body, .list_owned_unique));
    try testing.expectEqual(@as(u32, 1), try countLowLevel(store, built.body, .list_set));
    try testing.expectEqual(@as(u32, 0), try countLowLevel(store, built.body, .list_set_in_place_unsafe));
}

test "promote keeps an ownership query on a list measured inside the copy" {
    var f = try PromoteTest.init(testing.allocator);
    defer f.deinit();
    const store = &f.store;

    // loop J(out):
    //   switch c { 1: s0 = list_set(out, 0, 9); set n := s0; jump N
    //              default: set n := other; jump N }
    //   N(n): <update of n into m>
    //   M(m): set out := m; jump J
    // `other` is a proc argument the chain never carried: the flag of `n`
    // is measured on that edge, so inside the copy the query on `n` still
    // has to ask.
    const out = try store.addLocal(.{ .layout_idx = f.list });
    const init_list = try store.addLocal(.{ .layout_idx = f.list });
    const other = try store.addLocal(.{ .layout_idx = f.list });
    const c = try store.addLocal(.{ .layout_idx = .u8 });
    const s0 = try store.addLocal(.{ .layout_idx = f.list });
    const n = try store.addLocal(.{ .layout_idx = f.list });
    const m = try store.addLocal(.{ .layout_idx = f.list });
    const loop_id = f.freshJoinPointId();
    const merge_id = f.freshJoinPointId();
    const incoming_id = f.freshJoinPointId();

    const back_jump = try store.addCFStmt(.{ .jump = .{ .target = loop_id } }, .test_fixture);
    const back_set = try store.addCFStmt(.{ .set_local = .{ .target = out, .value = m, .mode = .initialize_join_param, .next = back_jump } }, .test_fixture);
    const site = try UpdateSite.build(&f, n, m, merge_id, false, .none);
    const merge = try store.addCFStmt(.{ .join = .{
        .id = merge_id,
        .params = try store.addLocalSpan(&.{m}),
        .body = back_set,
        .remainder = site.head,
    } }, .test_fixture);

    const carried_jump = try store.addCFStmt(.{ .jump = .{ .target = incoming_id } }, .test_fixture);
    const carried_set = try store.addCFStmt(.{ .set_local = .{ .target = n, .value = s0, .mode = .initialize_join_param, .next = carried_jump } }, .test_fixture);
    const carried_site = try addSetSite(&f, s0, out, carried_set);
    const foreign_jump = try store.addCFStmt(.{ .jump = .{ .target = incoming_id } }, .test_fixture);
    const foreign_set = try store.addCFStmt(.{ .set_local = .{ .target = n, .value = other, .mode = .initialize_join_param, .next = foreign_jump } }, .test_fixture);
    const branch = try store.addCFStmt(.{ .switch_stmt = .{
        .cond = c,
        .branches = try store.addCFSwitchBranches(&.{.{ .value = 1, .body = carried_site }}),
        .default_branch = foreign_set,
        .continuation = null,
    } }, .test_fixture);
    const incoming = try store.addCFStmt(.{ .join = .{
        .id = incoming_id,
        .params = try store.addLocalSpan(&.{n}),
        .body = merge,
        .remainder = branch,
    } }, .test_fixture);

    const entry_jump = try store.addCFStmt(.{ .jump = .{ .target = loop_id } }, .test_fixture);
    const entry_set = try store.addCFStmt(.{ .set_local = .{ .target = out, .value = init_list, .mode = .initialize_join_param, .next = entry_jump } }, .test_fixture);
    const loop = try store.addCFStmt(.{ .join = .{
        .id = loop_id,
        .params = try store.addLocalSpan(&.{out}),
        .body = incoming,
        .remainder = entry_set,
    } }, .test_fixture);
    _ = try store.addProcSpec(.{
        .name = store.freshSyntheticSymbol(),
        .identity = LIR.ProcIdentity.forTest(8),
        .args = try store.addLocalSpan(&.{ other, c }),
        .body = .some(loop),
        .ret_layout = f.list,
    }, .none);

    try run(store, &f.layouts);

    const head = store.getCFStmtImmediate(loop).join;
    const dispatch = store.getCFStmtImmediate(head.body).switch_stmt;
    const copy = store.getCFStmtImmediate(GuardedList.at(store.getCFSwitchBranches(dispatch.branches), 0).body).join;

    // The copy still holds the query (beside the foreign edge's
    // measurement), its switch with both arms, and the flag-guarded set of
    // its copying arm. Only the set on the loop's own parameter, whose flag
    // the head tested, stores unchecked. Both arms leave a uniquely owned
    // list, so the back edge stays in the copy.
    const hot = try shapeOf(store, copy.body, head.id, copy.id);
    try testing.expectEqual(BodyShape{ .switches = 3, .checked_sets = 1, .unchecked_sets = 2, .jumps_to_copy = 1 }, hot);
    try testing.expectEqual(@as(u32, 2), try countLowLevel(store, copy.body, .list_owned_unique));
    try testing.expectEqual(@as(u32, 1), try countLowLevel(store, copy.body, .list_map_write_unsafe));
}

test "promote merges metadata into a join parameter that one edge assigns directly" {
    var f = try PromoteTest.init(testing.allocator);
    defer f.deinit();
    const store = &f.store;

    // loop J(out):
    //   switch c { 1: a = ref out; <update of a into m>
    //              default: m = ref out; jump M }
    //   M(m): set out := m; jump J
    // `m` is written as a parameter by the update's arms and assigned
    // directly by the arm that skips the update, so it cannot take its
    // metadata through parameter writes alone.
    const out = try store.addLocal(.{ .layout_idx = f.list });
    const init_list = try store.addLocal(.{ .layout_idx = f.list });
    const c = try store.addLocal(.{ .layout_idx = .u8 });
    const a = try store.addLocal(.{ .layout_idx = f.list });
    const m = try store.addLocal(.{ .layout_idx = f.list });
    const loop_id = f.freshJoinPointId();
    const merge_id = f.freshJoinPointId();

    const back_jump = try store.addCFStmt(.{ .jump = .{ .target = loop_id } }, .test_fixture);
    const back_set = try store.addCFStmt(.{ .set_local = .{ .target = out, .value = m, .mode = .initialize_join_param, .next = back_jump } }, .test_fixture);
    const site = try UpdateSite.build(&f, a, m, merge_id, false, .none);
    const alias_a = try store.addCFStmt(.{ .assign_ref = .{ .target = a, .op = .local(out), .next = site.head } }, .test_fixture);
    const skip_jump = try store.addCFStmt(.{ .jump = .{ .target = merge_id } }, .test_fixture);
    const skip = try store.addCFStmt(.{ .assign_ref = .{ .target = m, .op = .local(out), .next = skip_jump } }, .test_fixture);
    const branch = try store.addCFStmt(.{ .switch_stmt = .{
        .cond = c,
        .branches = try store.addCFSwitchBranches(&.{.{ .value = 1, .body = alias_a }}),
        .default_branch = skip,
        .continuation = null,
    } }, .test_fixture);
    const merge = try store.addCFStmt(.{ .join = .{
        .id = merge_id,
        .params = try store.addLocalSpan(&.{m}),
        .body = back_set,
        .remainder = branch,
    } }, .test_fixture);

    const entry_jump = try store.addCFStmt(.{ .jump = .{ .target = loop_id } }, .test_fixture);
    const entry_set = try store.addCFStmt(.{ .set_local = .{ .target = out, .value = init_list, .mode = .initialize_join_param, .next = entry_jump } }, .test_fixture);
    const loop = try store.addCFStmt(.{ .join = .{
        .id = loop_id,
        .params = try store.addLocalSpan(&.{out}),
        .body = merge,
        .remainder = entry_set,
    } }, .test_fixture);
    _ = try store.addProcSpec(.{
        .name = store.freshSyntheticSymbol(),
        .identity = LIR.ProcIdentity.forTest(9),
        .args = try store.addLocalSpan(&.{c}),
        .body = .some(loop),
        .ret_layout = f.list,
    }, .none);

    try run(store, &f.layouts);

    // The loop is promoted and versioned; the merge keeps its one parameter
    // and every definition of it sets the shared limit and flag locals.
    const head = store.getCFStmtImmediate(loop).join;
    try testing.expectEqual(@as(usize, 3), store.getLocalSpan(head.params).len);
    try testing.expectEqual(@as(usize, 1), store.getLocalSpan(store.getCFStmtImmediate(merge).join.params).len);
    const skip_limit = store.getCFStmtImmediate(store.getCFStmtImmediate(skip).assign_ref.next).assign_ref;
    const skip_flag = store.getCFStmtImmediate(skip_limit.next).assign_ref;
    try testing.expectEqual(skip_jump, skip_flag.next);
    const back_limit = store.getCFStmtImmediate(back_set).set_local;
    try testing.expectEqual(skip_limit.target, back_limit.value);
    try testing.expectEqual(skip_flag.target, store.getCFStmtImmediate(back_limit.next).set_local.value);

    // In the copy the query is answered and the merged list returns to the
    // copy: every definition of the merged flag is one there.
    const dispatch = store.getCFStmtImmediate(head.body).switch_stmt;
    const copy = store.getCFStmtImmediate(GuardedList.at(store.getCFSwitchBranches(dispatch.branches), 0).body).join;
    const hot = try shapeOf(store, copy.body, head.id, copy.id);
    try testing.expectEqual(BodyShape{ .switches = 1, .jumps_to_copy = 1 }, hot);
    try testing.expectEqual(@as(u32, 0), try countLowLevel(store, copy.body, .list_owned_unique));
    try testing.expectEqual(@as(u32, 1), try countLowLevel(store, copy.body, .list_map_write_unsafe));
}
