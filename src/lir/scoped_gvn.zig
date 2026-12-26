//! Exact pre-ARC Scoped Global Value Numbering (GVN), copy propagation,
//! aggregate beta-reduction, constant/branch-dominance switch folding, uniform
//! join-parameter collapse, and dead pure-definition elimination (#13461).
//!
//! Runs after `ReachableProcs` and before `ErasedOwner` and `Arc.insert` under
//! `--opt=speed` and `--opt=size`.
//!
//! Soundness invariants:
//! - Strictly pre-ARC: never reorders, merges, or deletes RC statements
//!   (`.incref`, `.decref`, `.decref_if_initialized`, `.free`) or `RefExtra`
//!   reads (`assign_ref.extra != .none`).
//! - Exact single-definition SSA gating (`isSsa`): a local is eligible for
//!   copy propagation, GVN, beta-reduction, or substitution only when it has
//!   exactly one definition across the entire procedure (`def_count == 1`), is
//!   not a `join` parameter, is not a `store_struct`/`store_tag` destination,
//!   and is neither a dynamic `.boxy` local (`local.dyn != null`) nor a
//!   `ProductShape` local (`local.product != .none`).
//! - Exact dominator-tree scoping: value numbering and branch-implied
//!   equalities traverse the structural DAG dominator tree in iterative
//!   pre-order with explicit undo trails popped on subtree exit. Sibling arms,
//!   shared merge nodes (`pred_count >= 2`), and `switch_stmt.continuation`
//!   suffixes never observe non-dominating bindings.
//! - Preserves ARC static uniqueness: GVN deduplication of `assign_literal`,
//!   `assign_struct`, `assign_tag`, pure `assign_low_level`, and `assign_ref`
//!   field/payload reads is restricted
//!   to non-refcounted target layouts (`!layouts.containsRefcounted(...)`) and
//!   never deduplicates `box_unbox`, `assign_list`, or any `LowLevel` op that
//!   is `.partial`, `.mutatesMemory()`, or `.observesRefcount()`. Copy
//!   propagation, aggregate beta-reduction, and DCE apply to all layouts, but
//!   a refcounted field is beta-reduced out of a struct only when the struct
//!   then dies (`collectSurvivingAggregates`), so the struct never holds a
//!   value its forwarded read also owns.
//! - Compile-time value guards & `.boxy` metadata: guarded `static_data`
//!   literals (`guarded_static_slots`), `Local.dyn.?.desc`,
//!   `ProductShape.descriptors` and `positions`, `JoinExtra` locals, `switch_initialized_payload`
//!   payloads, and hidden ABI locals are pinned and never deleted.
//! - Strictly monotonic termination: a follow-up round runs only when a
//!   `switch_stmt` was folded, a single-jump non-loop `join` was inlined, or a
//!   uniform `join` parameter was collapsed and pruned, strictly decreasing
//!   `reachable_switches + reachable_joins + total_join_params`.

const std = @import("std");
const base = @import("base");
const collections = @import("collections");
const core = @import("lir_core");
const layout_mod = @import("layout");
const BodyClone = @import("body_clone.zig");

const Allocator = std.mem.Allocator;
const LIR = core.LIR;
const LirStore = core.LirStore;
const CFStmtId = LIR.CFStmtId;
const JoinPointId = LIR.JoinPointId;
const LocalId = LIR.LocalId;
const LirProcSpecId = LIR.LirProcSpecId;
const GuardedList = LirStore.GuardedList;

/// Aggregate counters returned by `run` for testing and diagnostics.
pub const Stats = struct {
    /// Number of procedures rewritten.
    rewritten_procs: usize = 0,
    /// Number of statement read operands rewritten to canonical SSA locals.
    rewritten_reads: usize = 0,
    /// Number of scoped GVN hits.
    gvn_hits: usize = 0,
    /// Number of struct/tag beta-reductions.
    beta_reductions: usize = 0,
    /// Number of `switch_stmt`s folded to a single branch.
    folded_switches: usize = 0,
    /// Number of uniform `join` parameters collapsed.
    collapsed_join_params: usize = 0,
    /// Number of single-jump non-loop `join`s inlined at their sole jump site.
    inlined_single_joins: usize = 0,
    /// Number of dead pure statements, dead `set_local` writes, and unreachable
    /// `join`s deleted.
    deleted_stmts: usize = 0,
};

/// Run exact pre-ARC scoped GVN, beta-reduction, switch folding, uniform
/// join-param collapse, and dead pure-def elimination across every rewritable
/// non-static-initializer procedure in `store`.
pub fn run(
    allocator: Allocator,
    store: *LirStore,
    layouts: *const layout_mod.Store,
    guarded_static_slots: ?*const std.DynamicBitSetUnmanaged,
) Allocator.Error!Stats {
    var scratch = Scratch.init(allocator);
    defer scratch.deinit();

    var stats: Stats = .{};
    for (0..store.procSpecCount()) |proc_idx| {
        const proc_id: LirProcSpecId = @fromBackingInt(@as(u32, @intCast(proc_idx)));
        const before = stats;
        try runProc(&scratch, store, layouts, proc_id, guarded_static_slots, &stats);
        if (stats.rewritten_reads != before.rewritten_reads or
            stats.gvn_hits != before.gvn_hits or
            stats.beta_reductions != before.beta_reductions or
            stats.folded_switches != before.folded_switches or
            stats.collapsed_join_params != before.collapsed_join_params or
            stats.inlined_single_joins != before.inlined_single_joins or
            stats.deleted_stmts != before.deleted_stmts)
        {
            stats.rewritten_procs += 1;
        }
    }
    return stats;
}

const SlotRef = union(enum) {
    none,
    proc_body,
    linear_next: CFStmtId,
    switch_branch: struct { sw: CFStmtId, idx: usize },
    switch_default: CFStmtId,
    switch_cont: CFStmtId,
    switch_init_branch: CFStmtId,
    switch_uninit_branch: CFStmtId,
    str_match_hit: CFStmtId,
    str_match_miss: CFStmtId,
    str_match_set_arm: struct { stmt: CFStmtId, idx: usize },
    str_match_set_miss: CFStmtId,
    join_body: CFStmtId,
    join_remainder: CFStmtId,
};

const RawEdge = struct {
    from: u32,
    to: u32,
};

const ExprKey = struct {
    kind: Kind,
    tag_a: u32 = 0,
    tag_b: u32 = 0,
    layout_raw: u32 = 0,
    imm_lo: u64 = 0,
    imm_hi: u64 = 0,
    args_start: u32 = 0,
    args_len: u32 = 0,

    const Kind = enum(u8) {
        literal_i64,
        literal_i128,
        literal_f32,
        literal_f64,
        literal_dec,
        literal_proc_ref,
        ref_op,
        struct_val,
        tag_val,
        low_level,
    };
};

const ExprKeyContext = struct {
    args: *const std.ArrayList(LocalId),

    pub fn hash(self: ExprKeyContext, k: ExprKey) u64 {
        var h = std.hash.Wyhash.init(0x9e3779b97f4a7c15);
        const header = [_]u64{
            @as(u64, @backingInt(k.kind)) | (@as(u64, k.tag_a) << 8) | (@as(u64, k.tag_b) << 40),
            @as(u64, k.layout_raw) | (@as(u64, k.args_len) << 32),
            k.imm_lo,
            k.imm_hi,
        };
        h.update(std.mem.asBytes(&header));
        if (k.args_len > 0) {
            const slice = self.args.items[k.args_start .. k.args_start + k.args_len];
            h.update(std.mem.sliceAsBytes(slice));
        }
        return h.final();
    }

    pub fn eql(self: ExprKeyContext, a: ExprKey, b: ExprKey) bool {
        if (a.kind != b.kind or
            a.tag_a != b.tag_a or
            a.tag_b != b.tag_b or
            a.layout_raw != b.layout_raw or
            a.imm_lo != b.imm_lo or
            a.imm_hi != b.imm_hi or
            a.args_len != b.args_len)
        {
            return false;
        }
        if (a.args_len == 0) return true;
        const sa = self.args.items[a.args_start .. a.args_start + a.args_len];
        const sb = self.args.items[b.args_start .. b.args_start + b.args_len];
        return std.mem.eql(LocalId, sa, sb);
    }
};

const AliasUndo = struct {
    key: LocalId,
    prev: ?LocalId,
};

const ConstUndo = struct {
    key: LocalId,
    prev: ?u64,
};

const StmtUndo = struct {
    key: LocalId,
    prev: ?CFStmtId,
};

const DfsFrame = struct {
    node: u32,
    exit: bool,
    alias_mark: usize = 0,
    const_mark: usize = 0,
    struct_mark: usize = 0,
    tag_mark: usize = 0,
    gvn_mark: usize = 0,
    key_args_mark: usize = 0,
    implied_local: ?LocalId = null,
    implied_val: u64 = 0,
};

const DefSite = union(enum) {
    proc_entry,
    stmt: u32,
};

const JoinParamBinding = union(enum) {
    single: CFStmtId,
    multiple,
};

const ParamWriteState = union(enum) {
    none,
    single: LocalId,
    invalid,
};

const WriteLink = struct {
    stmt: CFStmtId,
    next: collections.OptionalU32,
};

const Scratch = struct {
    allocator: Allocator,

    // Structural DAG & dominator tree scratch.
    id_to_idx: collections.DenseMap(CFStmtId, u32),
    idx_to_id: std.ArrayList(CFStmtId) = .empty,
    in_slot: std.ArrayList(SlotRef) = .empty,
    edges: std.ArrayList(RawEdge) = .empty,
    pred_count: std.ArrayList(u32) = .empty,
    out_offsets: std.ArrayList(u32) = .empty,
    out_targets: std.ArrayList(u32) = .empty,
    in_offsets: std.ArrayList(u32) = .empty,
    in_sources: std.ArrayList(u32) = .empty,
    cursor: std.ArrayList(u32) = .empty,
    in_deg_rem: std.ArrayList(u32) = .empty,
    topo: std.ArrayList(u32) = .empty,
    idom: std.ArrayList(u32) = .empty,
    dom_depth: std.ArrayList(u32) = .empty,
    dom_up: std.ArrayList(u32) = .empty,
    dom_child_offsets: std.ArrayList(u32) = .empty,
    dom_children: std.ArrayList(u32) = .empty,
    dom_tin: std.ArrayList(u32) = .empty,
    dom_tout: std.ArrayList(u32) = .empty,
    euler_stack: std.ArrayList(struct { node: u32, exit: bool }) = .empty,

    // Exact per-local facts.
    def_count: collections.DenseMap(LocalId, u32),
    def_node: collections.DenseMap(LocalId, DefSite),
    join_params_set: collections.DenseMap(LocalId, JoinParamBinding),
    mutated_dest: collections.DenseMap(LocalId, void),
    pinned_local: collections.DenseMap(LocalId, void),
    opaque_read: collections.DenseMap(LocalId, void),
    meta_seen: collections.DenseMap(LocalId, void),
    /// Whether some reachable `assign_struct` builds a refcounted struct.
    builds_refcounted_struct: bool = false,
    /// SSA aggregates that stay after every projection of them has been
    /// forwarded (`collectSurvivingAggregates`).
    surviving: collections.DenseMap(LocalId, void),
    /// SSA aggregates holding, at some depth, an aggregate read out of them
    /// that survives.
    holds_surviving: collections.DenseMap(LocalId, void),

    // Scoped dominator-tree DFS state + undo trails.
    alias_map: collections.DenseMap(LocalId, LocalId),
    const_u64: collections.DenseMap(LocalId, u64),
    known_struct: collections.DenseMap(LocalId, CFStmtId),
    known_tag: collections.DenseMap(LocalId, CFStmtId),
    gvn_map: std.HashMapUnmanaged(ExprKey, LocalId, ExprKeyContext, std.hash_map.default_max_load_percentage) = .empty,
    key_args: std.ArrayList(LocalId) = .empty,
    alias_trail: std.ArrayList(AliasUndo) = .empty,
    const_trail: std.ArrayList(ConstUndo) = .empty,
    struct_trail: std.ArrayList(StmtUndo) = .empty,
    tag_trail: std.ArrayList(StmtUndo) = .empty,
    gvn_trail: std.ArrayList(ExprKey) = .empty,
    dfs_stack: std.ArrayList(DfsFrame) = .empty,
    tmp_locals: std.ArrayList(LocalId) = .empty,

    // Rewrites, redirects, uniform join-param collapse, and DCE scratch.
    redirects: collections.DenseMap(CFStmtId, CFStmtId),
    jump_counts: collections.DenseMap(JoinPointId, u32),
    sole_jump: collections.DenseMap(JoinPointId, CFStmtId),
    param_sole_write: collections.DenseMap(LocalId, collections.OptionalId(CFStmtId)),
    param_write_state: collections.DenseMap(LocalId, ParamWriteState),
    collapse_map: collections.DenseMap(LocalId, LocalId),
    read_counts: collections.DenseMap(LocalId, u32),
    pure_defs: collections.DenseMap(LocalId, collections.OptionalId(CFStmtId)),
    first_write: collections.DenseMap(LocalId, u32),
    writes: std.ArrayList(WriteLink) = .empty,
    pruned_params: collections.DenseMap(LocalId, void),
    qualified_params: std.ArrayList(LocalId) = .empty,
    orphans: std.ArrayList(LocalId) = .empty,
    kept_params: std.ArrayList(LocalId) = .empty,
    updated_join_params: collections.DenseMap(JoinPointId, LIR.LocalSpan),
    surviving_joins: collections.DenseMap(JoinPointId, void),
    kept_join_points: std.ArrayList(LIR.JoinPoint) = .empty,

    fn init(allocator: Allocator) Scratch {
        return .{
            .allocator = allocator,
            .id_to_idx = collections.DenseMap(CFStmtId, u32).init(allocator),
            .def_count = collections.DenseMap(LocalId, u32).init(allocator),
            .def_node = collections.DenseMap(LocalId, DefSite).init(allocator),
            .join_params_set = collections.DenseMap(LocalId, JoinParamBinding).init(allocator),
            .mutated_dest = collections.DenseMap(LocalId, void).init(allocator),
            .pinned_local = collections.DenseMap(LocalId, void).init(allocator),
            .opaque_read = collections.DenseMap(LocalId, void).init(allocator),
            .meta_seen = collections.DenseMap(LocalId, void).init(allocator),
            .surviving = collections.DenseMap(LocalId, void).init(allocator),
            .holds_surviving = collections.DenseMap(LocalId, void).init(allocator),
            .alias_map = collections.DenseMap(LocalId, LocalId).init(allocator),
            .const_u64 = collections.DenseMap(LocalId, u64).init(allocator),
            .known_struct = collections.DenseMap(LocalId, CFStmtId).init(allocator),
            .known_tag = collections.DenseMap(LocalId, CFStmtId).init(allocator),
            .redirects = collections.DenseMap(CFStmtId, CFStmtId).init(allocator),
            .jump_counts = collections.DenseMap(JoinPointId, u32).init(allocator),
            .sole_jump = collections.DenseMap(JoinPointId, CFStmtId).init(allocator),
            .param_sole_write = collections.DenseMap(LocalId, collections.OptionalId(CFStmtId)).init(allocator),
            .param_write_state = collections.DenseMap(LocalId, ParamWriteState).init(allocator),
            .collapse_map = collections.DenseMap(LocalId, LocalId).init(allocator),
            .read_counts = collections.DenseMap(LocalId, u32).init(allocator),
            .pure_defs = collections.DenseMap(LocalId, collections.OptionalId(CFStmtId)).init(allocator),
            .first_write = collections.DenseMap(LocalId, u32).init(allocator),
            .pruned_params = collections.DenseMap(LocalId, void).init(allocator),
            .updated_join_params = collections.DenseMap(JoinPointId, LIR.LocalSpan).init(allocator),
            .surviving_joins = collections.DenseMap(JoinPointId, void).init(allocator),
        };
    }

    fn deinit(self: *Scratch) void {
        const alloc = self.allocator;
        self.id_to_idx.deinit();
        self.idx_to_id.deinit(alloc);
        self.in_slot.deinit(alloc);
        self.edges.deinit(alloc);
        self.pred_count.deinit(alloc);
        self.out_offsets.deinit(alloc);
        self.out_targets.deinit(alloc);
        self.in_offsets.deinit(alloc);
        self.in_sources.deinit(alloc);
        self.cursor.deinit(alloc);
        self.in_deg_rem.deinit(alloc);
        self.topo.deinit(alloc);
        self.idom.deinit(alloc);
        self.dom_depth.deinit(alloc);
        self.dom_up.deinit(alloc);
        self.dom_child_offsets.deinit(alloc);
        self.dom_children.deinit(alloc);
        self.dom_tin.deinit(alloc);
        self.dom_tout.deinit(alloc);
        self.euler_stack.deinit(alloc);
        self.def_count.deinit();
        self.def_node.deinit();
        self.join_params_set.deinit();
        self.mutated_dest.deinit();
        self.pinned_local.deinit();
        self.opaque_read.deinit();
        self.meta_seen.deinit();
        self.surviving.deinit();
        self.holds_surviving.deinit();
        self.alias_map.deinit();
        self.const_u64.deinit();
        self.known_struct.deinit();
        self.known_tag.deinit();
        self.gvn_map.deinit(alloc);
        self.key_args.deinit(alloc);
        self.alias_trail.deinit(alloc);
        self.const_trail.deinit(alloc);
        self.struct_trail.deinit(alloc);
        self.tag_trail.deinit(alloc);
        self.gvn_trail.deinit(alloc);
        self.dfs_stack.deinit(alloc);
        self.tmp_locals.deinit(alloc);
        self.redirects.deinit();
        self.jump_counts.deinit();
        self.sole_jump.deinit();
        self.param_sole_write.deinit();
        self.param_write_state.deinit();
        self.collapse_map.deinit();
        self.read_counts.deinit();
        self.pure_defs.deinit();
        self.first_write.deinit();
        self.writes.deinit(alloc);
        self.pruned_params.deinit();
        self.qualified_params.deinit(alloc);
        self.orphans.deinit(alloc);
        self.kept_params.deinit(alloc);
        self.updated_join_params.deinit();
        self.surviving_joins.deinit();
        self.kept_join_points.deinit(alloc);
    }

    fn clearRound(self: *Scratch) void {
        self.id_to_idx.clearRetainingCapacity();
        self.idx_to_id.clearRetainingCapacity();
        self.in_slot.clearRetainingCapacity();
        self.edges.clearRetainingCapacity();
        self.pred_count.clearRetainingCapacity();
        self.out_offsets.clearRetainingCapacity();
        self.out_targets.clearRetainingCapacity();
        self.in_offsets.clearRetainingCapacity();
        self.in_sources.clearRetainingCapacity();
        self.cursor.clearRetainingCapacity();
        self.in_deg_rem.clearRetainingCapacity();
        self.topo.clearRetainingCapacity();
        self.idom.clearRetainingCapacity();
        self.dom_depth.clearRetainingCapacity();
        self.dom_up.clearRetainingCapacity();
        self.dom_child_offsets.clearRetainingCapacity();
        self.dom_children.clearRetainingCapacity();
        self.dom_tin.clearRetainingCapacity();
        self.dom_tout.clearRetainingCapacity();
        self.euler_stack.clearRetainingCapacity();
        self.def_count.clearRetainingCapacity();
        self.def_node.clearRetainingCapacity();
        self.join_params_set.clearRetainingCapacity();
        self.mutated_dest.clearRetainingCapacity();
        self.pinned_local.clearRetainingCapacity();
        self.opaque_read.clearRetainingCapacity();
        self.meta_seen.clearRetainingCapacity();
        self.builds_refcounted_struct = false;
        self.surviving.clearRetainingCapacity();
        self.holds_surviving.clearRetainingCapacity();
        self.alias_map.clearRetainingCapacity();
        self.const_u64.clearRetainingCapacity();
        self.known_struct.clearRetainingCapacity();
        self.known_tag.clearRetainingCapacity();
        self.gvn_map.clearRetainingCapacity();
        self.key_args.clearRetainingCapacity();
        self.alias_trail.clearRetainingCapacity();
        self.const_trail.clearRetainingCapacity();
        self.struct_trail.clearRetainingCapacity();
        self.tag_trail.clearRetainingCapacity();
        self.gvn_trail.clearRetainingCapacity();
        self.dfs_stack.clearRetainingCapacity();
        self.tmp_locals.clearRetainingCapacity();
        self.redirects.clearRetainingCapacity();
        self.jump_counts.clearRetainingCapacity();
        self.sole_jump.clearRetainingCapacity();
        self.param_sole_write.clearRetainingCapacity();
        self.param_write_state.clearRetainingCapacity();
        self.collapse_map.clearRetainingCapacity();
        self.read_counts.clearRetainingCapacity();
        self.pure_defs.clearRetainingCapacity();
        self.first_write.clearRetainingCapacity();
        self.writes.clearRetainingCapacity();
        self.pruned_params.clearRetainingCapacity();
        self.qualified_params.clearRetainingCapacity();
        self.orphans.clearRetainingCapacity();
        self.kept_params.clearRetainingCapacity();
        self.updated_join_params.clearRetainingCapacity();
        self.surviving_joins.clearRetainingCapacity();
        self.kept_join_points.clearRetainingCapacity();
    }
};

fn runProc(
    s: *Scratch,
    store: *LirStore,
    layouts: *const layout_mod.Store,
    proc_id: LirProcSpecId,
    guarded_static_slots: ?*const std.DynamicBitSetUnmanaged,
    stats: *Stats,
) Allocator.Error!void {
    if (BodyClone.rewritableProcBody(store, proc_id) == null) return;
    if (store.getProcSpecImmediate(proc_id).is_static_initializer) return;

    while (true) {
        const body = store.getProcSpecImmediate(proc_id).body.get() orelse return;
        s.clearRound();

        // Phase 1: Reachable DAG + exact dominator tree + exact local facts.
        try buildGraphAndDomTree(s, store, body);
        try collectLocalFacts(s, store, layouts, proc_id);
        try collectSurvivingAggregates(s, store, layouts);

        // Phase 2: Iterative dominator-tree pre-order scoped GVN / copy-prop /
        // beta-reduction / constant & branch-dominance switch folding.
        const folded_in_round = try runScopedDomPass(s, store, layouts, guarded_static_slots, stats);

        // Phase 3: If no switch folded, inline single-jump non-loop joins and
        // collapse uniform join parameters on the exact current dominator tree
        // (after switch folding we immediately commit + DCE and let the next
        // round compute the fresh dominator tree over the smaller CFG).
        var inlined_in_round: usize = 0;
        var collapsed_in_round: usize = 0;
        if (folded_in_round == 0) {
            inlined_in_round = try inlineSingleJumpJoins(s, store, stats);
            if (inlined_in_round == 0) {
                collapsed_in_round = try collapseUniformJoinParams(s, store, stats);
            }
        }

        // Phase 4: Exact dead unreachable-join, dead pure-def, and dead
        // join-param worklist elimination + redirect patching.
        const pruned_params_in_round = try runDeadCodeAndPatch(s, store, proc_id, guarded_static_slots, stats);

        // Strictly monotonic continuation: only repeat when at least one
        // `switch_stmt` was folded, one single-jump `join` was inlined, or
        // one collapsed `join` parameter was actually pruned.
        if (folded_in_round == 0 and inlined_in_round == 0 and (collapsed_in_round == 0 or pruned_params_in_round == 0)) break;
    }
}

fn buildGraphAndDomTree(s: *Scratch, store: *const LirStore, body: CFStmtId) Allocator.Error!void {
    const alloc = s.allocator;
    try s.id_to_idx.put(body, 0);
    try s.idx_to_id.append(alloc, body);
    try s.in_slot.append(alloc, .proc_body);

    var scan_idx: usize = 0;
    while (scan_idx < s.idx_to_id.items.len) : (scan_idx += 1) {
        const stmt_id = s.idx_to_id.items[scan_idx];
        const stmt = store.getCFStmt(stmt_id);
        try collectSlotEdges(s, store, @intCast(scan_idx), stmt_id, stmt);
    }

    const n: usize = s.idx_to_id.items.len;
    try s.pred_count.resize(alloc, n);
    @memset(s.pred_count.items, 0);
    try s.out_offsets.resize(alloc, n + 1);
    @memset(s.out_offsets.items, 0);
    for (s.edges.items) |e| {
        s.out_offsets.items[e.from + 1] += 1;
        s.pred_count.items[e.to] += 1;
    }
    for (0..n) |i| s.out_offsets.items[i + 1] += s.out_offsets.items[i];

    try s.in_offsets.resize(alloc, n + 1);
    s.in_offsets.items[0] = 0;
    for (0..n) |i| s.in_offsets.items[i + 1] = s.in_offsets.items[i] + s.pred_count.items[i];

    try s.out_targets.resize(alloc, s.edges.items.len);
    try s.in_sources.resize(alloc, s.edges.items.len);
    try s.cursor.resize(alloc, n);

    @memcpy(s.cursor.items, s.out_offsets.items[0..n]);
    for (s.edges.items) |e| {
        s.out_targets.items[s.cursor.items[e.from]] = e.to;
        s.cursor.items[e.from] += 1;
    }
    @memcpy(s.cursor.items, s.in_offsets.items[0..n]);
    for (s.edges.items) |e| {
        s.in_sources.items[s.cursor.items[e.to]] = e.from;
        s.cursor.items[e.to] += 1;
    }

    try s.in_deg_rem.resize(alloc, n);
    @memcpy(s.in_deg_rem.items, s.pred_count.items);
    if (s.in_deg_rem.items[0] != 0) {
        base.invariant("scoped_gvn: procedure entry statement has a structural predecessor", .{});
    }
    try s.topo.ensureTotalCapacity(alloc, n);
    s.topo.appendAssumeCapacity(0);
    var head: usize = 0;
    while (head < s.topo.items.len) : (head += 1) {
        const u = s.topo.items[head];
        for (s.out_targets.items[s.out_offsets.items[u]..s.out_offsets.items[u + 1]]) |v| {
            s.in_deg_rem.items[v] -= 1;
            if (s.in_deg_rem.items[v] == 0) {
                s.topo.appendAssumeCapacity(v);
            }
        }
    }
    if (s.topo.items.len != n) {
        base.invariant("scoped_gvn: structural LIR graph contains a cycle", .{});
    }

    const log_n: usize = if (n <= 1) 1 else @as(usize, @bitSizeOf(u32) - @clz(@as(u32, @intCast(n - 1)))) + 1;
    try s.idom.resize(alloc, n);
    try s.dom_depth.resize(alloc, n);
    try s.dom_up.resize(alloc, n * log_n);
    s.idom.items[0] = 0;
    s.dom_depth.items[0] = 0;
    for (0..log_n) |k| s.dom_up.items[k] = 0;

    for (s.topo.items[1..]) |u| {
        const preds = s.in_sources.items[s.in_offsets.items[u]..s.in_offsets.items[u + 1]];
        var d = preds[0];
        for (preds[1..]) |p| {
            d = domLca(d, p, s.dom_up.items, s.dom_depth.items, log_n);
        }
        s.idom.items[u] = d;
        s.dom_depth.items[u] = s.dom_depth.items[d] + 1;
        const row = u * log_n;
        s.dom_up.items[row] = d;
        for (1..log_n) |k| {
            const prev = s.dom_up.items[row + k - 1];
            s.dom_up.items[row + k] = s.dom_up.items[prev * log_n + k - 1];
        }
    }

    try s.dom_child_offsets.resize(alloc, n + 1);
    @memset(s.dom_child_offsets.items, 0);
    for (1..n) |i| s.dom_child_offsets.items[s.idom.items[i] + 1] += 1;
    for (0..n) |i| s.dom_child_offsets.items[i + 1] += s.dom_child_offsets.items[i];
    try s.dom_children.resize(alloc, n - 1);
    @memcpy(s.cursor.items, s.dom_child_offsets.items[0..n]);
    for (1..n) |i| {
        const parent = s.idom.items[i];
        s.dom_children.items[s.cursor.items[parent]] = @intCast(i);
        s.cursor.items[parent] += 1;
    }

    try s.dom_tin.resize(alloc, n);
    try s.dom_tout.resize(alloc, n);
    var timer: u32 = 0;
    try s.euler_stack.append(alloc, .{ .node = 0, .exit = false });
    while (s.euler_stack.pop()) |frame| {
        if (frame.exit) {
            s.dom_tout.items[frame.node] = timer;
            continue;
        }
        timer += 1;
        s.dom_tin.items[frame.node] = timer;
        try s.euler_stack.append(alloc, .{ .node = frame.node, .exit = true });
        const children = s.dom_children.items[s.dom_child_offsets.items[frame.node]..s.dom_child_offsets.items[frame.node + 1]];
        var ci = children.len;
        while (ci > 0) {
            ci -= 1;
            try s.euler_stack.append(alloc, .{ .node = children[ci], .exit = false });
        }
    }
}

fn collectLocalFacts(s: *Scratch, store: *const LirStore, layouts: *const layout_mod.Store, proc_id: LirProcSpecId) Allocator.Error!void {
    const proc = store.getProcSpecImmediate(proc_id);
    const proc_args = store.getLocalSpan(proc.args);
    for (0..GuardedList.borrowLen(proc_args)) |i| {
        const arg = GuardedList.at(proc_args, i);
        try noteDef(s, store, arg, .proc_entry);
        try s.pinned_local.put(arg, {});
    }
    if (proc.erased_reuse_arg.get()) |local_id| {
        try noteDef(s, store, local_id, .proc_entry);
        try s.pinned_local.put(local_id, {});
    }
    if (proc.erased_capture_arg.get()) |local_id| {
        try noteDef(s, store, local_id, .proc_entry);
        try s.pinned_local.put(local_id, {});
    }
    if (proc.dyn_result.get()) |local_id| {
        try noteDef(s, store, local_id, .proc_entry);
        try s.pinned_local.put(local_id, {});
    }
    const frame_locals = store.getLocalSpan(proc.frame_locals);
    for (0..GuardedList.borrowLen(frame_locals)) |i| {
        try pinLocalMetadata(s, store, GuardedList.at(frame_locals, i));
    }

    for (s.idx_to_id.items, 0..) |stmt_id, idx| {
        const stmt = store.getCFStmt(stmt_id);
        var def_ctx = DefCollectCtx{ .s = s, .store = store, .node_idx = @intCast(idx) };
        BodyClone.forEachStmtDef(store, stmt, &def_ctx, collectDef);
        if (def_ctx.failure) |err| return err;

        var meta_ctx = MetaPinCtx{ .s = s, .store = store };
        BodyClone.forEachStmtRead(store, stmt, &meta_ctx, collectReadMeta);
        if (meta_ctx.failure) |err| return err;

        switch (stmt) {
            .join => |j| {
                const params = store.getLocalSpan(j.params);
                for (0..GuardedList.borrowLen(params)) |pi| {
                    try recordJoinParamBinding(s, GuardedList.at(params, pi), stmt_id);
                }
                if (j.extra != .none) {
                    const extra = store.stmtRowOrDefault(j.extra);
                    try pinSpan(s, store, extra.retained);
                    try pinSpan(s, store, extra.maybe_uninitialized_params);
                    try pinSpan(s, store, extra.maybe_uninitialized_conditions);
                }
            },
            .assign_struct => |a| {
                if (isRefcountedAggregate(store, layouts, a.target)) s.builds_refcounted_struct = true;
            },
            .store_struct => |st| {
                try s.mutated_dest.put(st.dest, {});
                try s.pinned_local.put(st.dest, {});
            },
            .store_tag => |st| {
                try s.mutated_dest.put(st.dest, {});
                try s.pinned_local.put(st.dest, {});
            },
            .switch_initialized_payload => |sw| {
                try s.pinned_local.put(sw.payload, {});
                try s.opaque_read.put(sw.payload, {});
                try s.opaque_read.put(sw.cond, {});
            },
            .assign_call_erased,
            .assign_packed_erased_fn,
            .dyn,
            .incref,
            .decref,
            .decref_if_initialized,
            .free,
            => {
                var opq_ctx = OpaqueReadCtx{ .s = s };
                BodyClone.forEachStmtRead(store, stmt, &opq_ctx, collectOpaqueRead);
                if (opq_ctx.failure) |err| return err;
            },
            .init_uninitialized,
            .assign_ref,
            .assign_literal,
            .assign_call,
            .assign_low_level,
            .assign_list,
            .assign_tag,
            .set_local,
            .debug,
            .expect,
            .expect_err,
            .runtime_error,
            .comptime_exhaustiveness_failed,
            .switch_stmt,
            .str_match,
            .str_match_set,
            .jump,
            .ret,
            .crash,
            => {},
        }
    }
}

fn isRefcountedAggregate(store: *const LirStore, layouts: *const layout_mod.Store, local: LocalId) bool {
    const local_layout = layouts.getLayout(store.getLocal(local).layout_idx);
    return switch (local_layout.tag) {
        .struct_, .tag_union => layouts.layoutContainsRefcounted(local_layout),
        .scalar,
        .box,
        .box_of_zst,
        .list,
        .list_of_zst,
        .closure,
        .erased_callable,
        .zst,
        .ptr,
        .hole,
        .dynamic,
        => false,
    };
}

/// Find the refcounted aggregates that stay after every projection of them has
/// been forwarded, so that `forwardableField` never gives a refcounted value a
/// second owner.
///
/// An aggregate survives when something reads it other than by projecting it,
/// or when it is a struct with a field no projection can be replaced with. A
/// read by a copy, struct or tag counts only when that copy, struct or tag
/// survives itself, or when what it holds is read out again and survives.
/// Every use of an SSA local comes after its definition in the structural DAG,
/// so one walk in reverse topological order sees all of a local's uses first.
fn collectSurvivingAggregates(s: *Scratch, store: *const LirStore, layouts: *const layout_mod.Store) Allocator.Error!void {
    if (!s.builds_refcounted_struct) return;
    var ctx = SurvivingCtx{ .s = s, .store = store, .layouts = layouts };
    var i = s.topo.items.len;
    while (i > 0) {
        i -= 1;
        const stmt = store.getCFStmt(s.idx_to_id.items[s.topo.items[i]]);
        switch (stmt) {
            .assign_ref => |a| {
                const source = a.op.source;
                switch (a.op.kind) {
                    .local => {
                        const copies = a.extra == .none and isSsa(s, store, a.target) and
                            store.getLocal(a.target).layout_idx == store.getLocal(source).layout_idx;
                        if (!copies or s.surviving.contains(a.target)) {
                            noteSurviving(&ctx, source);
                        } else if (s.holds_surviving.contains(a.target)) {
                            try s.holds_surviving.put(source, {});
                        }
                    },
                    .field, .tag_payload, .tag_payload_struct => {
                        if (isRefcountedAggregate(store, layouts, a.target) and
                            (!isSsa(s, store, a.target) or outlivesProjections(s, a.target)))
                        {
                            try s.holds_surviving.put(source, {});
                        }
                    },
                    .discriminant => {},
                    .list_reinterpret, .nominal => noteSurviving(&ctx, source),
                }
            },
            .assign_struct => |a| {
                const fields = store.getLocalSpan(a.fields);
                const len = GuardedList.borrowLen(fields);
                for (0..len) |fi| {
                    if (!isSsa(s, store, GuardedList.at(fields, fi))) {
                        noteSurviving(&ctx, a.target);
                        break;
                    }
                }
                if (!isSsa(s, store, a.target) or outlivesProjections(s, a.target)) {
                    for (0..len) |fi| noteSurviving(&ctx, GuardedList.at(fields, fi));
                }
            },
            .assign_tag => |a| {
                if (a.payload) |payload| {
                    if (!isSsa(s, store, a.target) or outlivesProjections(s, a.target)) noteSurviving(&ctx, payload);
                }
            },
            .init_uninitialized,
            .assign_literal,
            .assign_call,
            .assign_call_erased,
            .assign_packed_erased_fn,
            .assign_low_level,
            .assign_list,
            .store_struct,
            .store_tag,
            .set_local,
            .debug,
            .expect,
            .expect_err,
            .dyn,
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
            => BodyClone.forEachStmtRead(store, stmt, &ctx, noteSurviving),
        }
        if (ctx.failure) |err| return err;
    }
}

/// Whether an SSA aggregate, or an aggregate read out of it, survives.
fn outlivesProjections(s: *const Scratch, local: LocalId) bool {
    return s.surviving.contains(local) or s.holds_surviving.contains(local);
}

const SurvivingCtx = struct {
    s: *Scratch,
    store: *const LirStore,
    layouts: *const layout_mod.Store,
    failure: ?Allocator.Error = null,
};

fn noteSurviving(ctx: *SurvivingCtx, local: LocalId) void {
    if (ctx.failure != null or !isRefcountedAggregate(ctx.store, ctx.layouts, local)) return;
    ctx.s.surviving.put(local, {}) catch |err| {
        ctx.failure = err;
    };
}

fn isSsa(s: *const Scratch, store: *const LirStore, local: LocalId) bool {
    if ((s.def_count.get(local) orelse 0) != 1) return false;
    if (s.join_params_set.contains(local)) return false;
    if (s.mutated_dest.contains(local)) return false;
    const info = store.getLocal(local);
    return info.dyn == null and info.product == .none;
}

fn runScopedDomPass(
    s: *Scratch,
    store: *LirStore,
    layouts: *const layout_mod.Store,
    guarded_static_slots: ?*const std.DynamicBitSetUnmanaged,
    stats: *Stats,
) Allocator.Error!usize {
    const alloc = s.allocator;
    var folded_here: usize = 0;

    try s.dfs_stack.append(alloc, .{ .node = 0, .exit = false });
    while (s.dfs_stack.pop()) |frame| {
        if (frame.exit) {
            undoTrails(s, frame);
            continue;
        }

        const alias_mark = s.alias_trail.items.len;
        const const_mark = s.const_trail.items.len;
        const struct_mark = s.struct_trail.items.len;
        const tag_mark = s.tag_trail.items.len;
        const gvn_mark = s.gvn_trail.items.len;
        const key_args_mark = s.key_args.items.len;

        try s.dfs_stack.append(alloc, .{
            .node = frame.node,
            .exit = true,
            .alias_mark = alias_mark,
            .const_mark = const_mark,
            .struct_mark = struct_mark,
            .tag_mark = tag_mark,
            .gvn_mark = gvn_mark,
            .key_args_mark = key_args_mark,
        });

        if (frame.implied_local) |imp_local| {
            try pushConst(s, imp_local, frame.implied_val);
        }

        const stmt_id = s.idx_to_id.items[frame.node];
        stats.rewritten_reads += try rewriteStmtReads(s, store, stmt_id, &s.alias_map);
        const stmt = store.getCFStmt(stmt_id);

        switch (stmt) {
            .assign_ref => |a| {
                if (a.extra == .none) {
                    if (isSsa(s, store, a.target)) {
                        try processAssignRef(s, store, layouts, stmt_id, a, stats);
                    } else {
                        rewriteFieldReadIntoWrittenLocal(s, store, layouts, stmt_id, a, stats);
                    }
                }
            },
            .assign_literal => |a| {
                if (isSsa(s, store, a.target) and !isGuardedStaticRead(a.value, guarded_static_slots)) {
                    try processAssignLiteral(s, store, layouts, a, stats);
                }
            },
            .assign_struct => |a| {
                if (isSsa(s, store, a.target)) {
                    try pushKnownStruct(s, a.target, stmt_id);
                    const target_layout = store.getLocal(a.target).layout_idx;
                    if (!layouts.layoutContainsRefcounted(layouts.getLayout(target_layout))) {
                        try internStruct(s, store, a, target_layout, stats);
                    }
                }
            },
            .assign_tag => |a| {
                if (isSsa(s, store, a.target)) {
                    try pushKnownTag(s, a.target, stmt_id);
                    const target_layout = store.getLocal(a.target).layout_idx;
                    if (!layouts.layoutContainsRefcounted(layouts.getLayout(target_layout))) {
                        try internTag(s, store, a, target_layout, stats);
                    }
                }
            },
            .assign_low_level => |a| {
                if (isSsa(s, store, a.target)) {
                    try processAssignLowLevel(s, store, layouts, a, stats);
                }
            },
            .switch_stmt => |sw| {
                const known_val: ?u64 = s.const_u64.get(sw.cond) orelse blk: {
                    if (s.known_tag.get(sw.cond)) |tag_stmt_id| {
                        break :blk @as(u64, store.getCFStmt(tag_stmt_id).assign_tag.discriminant);
                    }
                    break :blk null;
                };

                if (sw.continuation == null) {
                    if (known_val) |v| {
                        const branches = store.getCFSwitchBranches(sw.branches);
                        var chosen = sw.default_branch;
                        for (0..GuardedList.borrowLen(branches)) |bi| {
                            const br = GuardedList.at(branches, bi);
                            if (br.value == v) {
                                chosen = br.body;
                                break;
                            }
                        }
                        try s.redirects.put(stmt_id, chosen);
                        folded_here += 1;
                        stats.folded_switches += 1;

                        const chosen_idx = s.id_to_idx.get(chosen).?;
                        const children = s.dom_children.items[s.dom_child_offsets.items[frame.node]..s.dom_child_offsets.items[frame.node + 1]];
                        var ci = children.len;
                        while (ci > 0) {
                            ci -= 1;
                            const child = children[ci];
                            if (child != chosen_idx and s.pred_count.items[child] == 1) continue;
                            try s.dfs_stack.append(alloc, .{ .node = child, .exit = false });
                        }
                        continue;
                    }
                }

                // Not folded: push children, attaching branch-implied constants
                // onto unique-entry switch arms (`pred_count == 1`).
                const cond_ssa = isSsa(s, store, sw.cond);
                const cond_is_bool = store.getLocal(sw.cond).layout_idx == .bool;
                const branches = store.getCFSwitchBranches(sw.branches);
                const branch_len = GuardedList.borrowLen(branches);

                const children = s.dom_children.items[s.dom_child_offsets.items[frame.node]..s.dom_child_offsets.items[frame.node + 1]];
                var ci = children.len;
                while (ci > 0) {
                    ci -= 1;
                    const child = children[ci];
                    var next_frame = DfsFrame{ .node = child, .exit = false };
                    if (cond_ssa and s.pred_count.items[child] == 1) {
                        switch (s.in_slot.items[child]) {
                            .switch_branch => |sb| {
                                if (sb.sw == stmt_id) {
                                    next_frame.implied_local = sw.cond;
                                    next_frame.implied_val = GuardedList.at(branches, sb.idx).value;
                                }
                            },
                            .switch_default => |id| {
                                if (id == stmt_id and cond_is_bool and branch_len == 1) {
                                    const bv = GuardedList.at(branches, 0).value;
                                    if (bv == 0 or bv == 1) {
                                        next_frame.implied_local = sw.cond;
                                        next_frame.implied_val = 1 - bv;
                                    }
                                }
                            },
                            .none,
                            .proc_body,
                            .linear_next,
                            .switch_cont,
                            .switch_init_branch,
                            .switch_uninit_branch,
                            .str_match_hit,
                            .str_match_miss,
                            .str_match_set_arm,
                            .str_match_set_miss,
                            .join_body,
                            .join_remainder,
                            => {},
                        }
                    }
                    try s.dfs_stack.append(alloc, next_frame);
                }
                continue;
            },
            .init_uninitialized,
            .assign_call,
            .assign_call_erased,
            .assign_packed_erased_fn,
            .assign_list,
            .store_struct,
            .store_tag,
            .set_local,
            .debug,
            .expect,
            .expect_err,
            .dyn,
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
            => {},
        }

        const children = s.dom_children.items[s.dom_child_offsets.items[frame.node]..s.dom_child_offsets.items[frame.node + 1]];
        var ci = children.len;
        while (ci > 0) {
            ci -= 1;
            try s.dfs_stack.append(alloc, .{ .node = children[ci], .exit = false });
        }
    }

    return folded_here;
}

fn processAssignRef(
    s: *Scratch,
    store: *LirStore,
    layouts: *const layout_mod.Store,
    stmt_id: CFStmtId,
    a: @FieldType(LIR.CFStmt, "assign_ref"),
    stats: *Stats,
) Allocator.Error!void {
    const src = a.op.source;
    const target_layout = store.getLocal(a.target).layout_idx;
    if (!isSsa(s, store, src)) return;

    switch (a.op.kind) {
        .local => {
            if (store.getLocal(src).layout_idx == target_layout) {
                try pushAlias(s, a.target, src);
                return;
            }
        },
        .field => {
            if (s.known_struct.get(src)) |known| {
                if (forwardableField(s, store, layouts, known, a.op.index, target_layout)) |field_local| {
                    try pushAlias(s, a.target, field_local);
                    stats.beta_reductions += 1;
                    return;
                }
            }
        },
        .discriminant => {
            if (s.known_tag.get(src)) |tag_stmt_id| {
                const disc_u64: u64 = store.getCFStmt(tag_stmt_id).assign_tag.discriminant;
                try pushConst(s, a.target, disc_u64);
                stats.beta_reductions += 1;
                const lit_key = ExprKey{
                    .kind = .literal_i64,
                    .layout_raw = @backingInt(target_layout),
                    .imm_lo = disc_u64,
                };
                if (s.gvn_map.getContext(lit_key, .{ .args = &s.key_args })) |prev| {
                    try pushAlias(s, a.target, prev);
                    stats.gvn_hits += 1;
                    return;
                }
            }
        },
        .tag_payload_struct => {
            if (s.known_tag.get(src)) |tag_stmt_id| {
                const t = store.getCFStmt(tag_stmt_id).assign_tag;
                if (t.variant_index == a.op.variant_index and t.discriminant == a.op.tag_discriminant) {
                    if (t.payload) |raw_payload| {
                        const payload = resolveAlias(&s.alias_map, raw_payload);
                        if (isSsa(s, store, payload) and store.getLocal(payload).layout_idx == target_layout) {
                            try pushAlias(s, a.target, payload);
                            stats.beta_reductions += 1;
                            return;
                        }
                    }
                }
            }
        },
        .tag_payload => {
            if (s.known_tag.get(src)) |tag_stmt_id| {
                const t = store.getCFStmt(tag_stmt_id).assign_tag;
                if (t.variant_index == a.op.variant_index and t.discriminant == a.op.tag_discriminant) {
                    if (t.payload) |raw_payload| {
                        const payload = resolveAlias(&s.alias_map, raw_payload);
                        if (isSsa(s, store, payload)) {
                            const payload_layout = store.getLocal(payload).layout_idx;
                            if (layouts.getLayout(payload_layout).tag == .struct_) {
                                if (s.known_struct.get(payload)) |known| {
                                    if (forwardableField(s, store, layouts, known, a.op.index, target_layout)) |field_local| {
                                        try pushAlias(s, a.target, field_local);
                                        stats.beta_reductions += 1;
                                        return;
                                    }
                                }
                                // Rewrite `.tag_payload(tag, i)` to `.field(payload, i)` so
                                // the intermediate `assign_tag` can become dead.
                                store.getCFStmtPtr(stmt_id).assign_ref.op = LIR.RefOp.field(payload, a.op.index);
                                stats.beta_reductions += 1;
                                if (layouts.layoutContainsRefcounted(layouts.getLayout(target_layout))) return;
                                const field_key = ExprKey{
                                    .kind = .ref_op,
                                    .tag_a = @backingInt(LIR.RefOp.Kind.field),
                                    .tag_b = a.op.index,
                                    .layout_raw = @backingInt(target_layout),
                                    .imm_lo = @backingInt(payload),
                                };
                                try internSimpleKey(s, field_key, a.target, stats);
                                return;
                            } else if (a.op.index == 0 and payload_layout == target_layout) {
                                try pushAlias(s, a.target, payload);
                                stats.beta_reductions += 1;
                                return;
                            }
                        }
                    }
                }
            }
        },
        .list_reinterpret, .nominal => {},
    }

    // Two reads of one refcounted field are independent ownership decisions
    // for ARC: one may borrow while the other takes the field out of a dying
    // container. Merging them would give one binding both uses, and an owned
    // binding read again from its container pays a retain at the read.
    if (layouts.layoutContainsRefcounted(layouts.getLayout(target_layout))) return;

    const key = ExprKey{
        .kind = .ref_op,
        .tag_a = @backingInt(a.op.kind),
        .tag_b = a.op.index,
        .layout_raw = @backingInt(target_layout),
        .imm_lo = @backingInt(src),
        .imm_hi = (@as(u64, a.op.variant_index) << 32) | @as(u64, a.op.tag_discriminant),
    };
    try internSimpleKey(s, key, a.target, stats);
}

/// A field read whose target is a plain local written more than once cannot
/// become an alias, but it can read the field's SSA local instead of the
/// struct, so that a struct nothing else reads dies.
fn rewriteFieldReadIntoWrittenLocal(
    s: *const Scratch,
    store: *LirStore,
    layouts: *const layout_mod.Store,
    stmt_id: CFStmtId,
    a: @FieldType(LIR.CFStmt, "assign_ref"),
    stats: *Stats,
) void {
    if (a.op.kind != .field or !isSsa(s, store, a.op.source)) return;
    if (s.join_params_set.contains(a.target) or s.mutated_dest.contains(a.target)) return;
    const target_info = store.getLocal(a.target);
    if (target_info.dyn != null or target_info.product != .none) return;
    const known = s.known_struct.get(a.op.source) orelse return;
    const target_layout = store.getLocal(a.target).layout_idx;
    const field_local = forwardableField(s, store, layouts, known, a.op.index, target_layout) orelse return;
    store.getCFStmtPtr(stmt_id).assign_ref.op = LIR.RefOp.local(field_local);
    stats.beta_reductions += 1;
}

/// The SSA local that a read of field `index` of the struct built by
/// `struct_stmt` can be replaced with, or null when the read must stay.
///
/// A refcounted field is forwarded only out of a struct that dies once its
/// projections are forwarded. Forwarding one while the struct survives (passed
/// on whole, or kept by another projection) would make the struct and the
/// forwarded local two owners of one value: ARC would retain it before a
/// consuming use (turning an in-place update into a copy) and release the
/// struct's field afterward. Kept on the struct, the projections let ARC take
/// the field out of it.
fn forwardableField(
    s: *const Scratch,
    store: *const LirStore,
    layouts: *const layout_mod.Store,
    struct_stmt: CFStmtId,
    index: u32,
    target_layout: layout_mod.Idx,
) ?LocalId {
    const built = store.getCFStmt(struct_stmt).assign_struct;
    const fields = store.getLocalSpan(built.fields);
    if (index >= GuardedList.borrowLen(fields)) return null;
    const field_local = resolveAlias(&s.alias_map, GuardedList.at(fields, index));
    if (!isSsa(s, store, field_local) or store.getLocal(field_local).layout_idx != target_layout) return null;
    if (s.surviving.contains(built.target) and layouts.layoutContainsRefcounted(layouts.getLayout(target_layout))) return null;
    return field_local;
}

fn processAssignLiteral(
    s: *Scratch,
    store: *const LirStore,
    layouts: *const layout_mod.Store,
    a: @FieldType(LIR.CFStmt, "assign_literal"),
    stats: *Stats,
) Allocator.Error!void {
    const target_layout = store.getLocal(a.target).layout_idx;
    if (a.value == .i64_literal) {
        if (i64LiteralToSwitchU64(a.value.i64_literal.value, target_layout)) |u64_val| {
            try pushConst(s, a.target, u64_val);
        }
    }
    if (layouts.layoutContainsRefcounted(layouts.getLayout(target_layout))) return;

    const key: ExprKey = switch (a.value) {
        .i64_literal => |lit| .{
            .kind = .literal_i64,
            .layout_raw = @backingInt(target_layout),
            .imm_lo = i64LiteralToSwitchU64(lit.value, target_layout) orelse @bitCast(lit.value),
        },
        .i128_literal => |row_id| blk: {
            const lit = store.stmtRow(row_id);
            const bits: u128 = @bitCast(lit.value);
            break :blk .{
                .kind = .literal_i128,
                .layout_raw = @backingInt(target_layout),
                .imm_lo = @truncate(bits),
                .imm_hi = @truncate(bits >> 64),
            };
        },
        .f32_literal => |v| .{
            .kind = .literal_f32,
            .layout_raw = @backingInt(target_layout),
            .imm_lo = @as(u32, @bitCast(v)),
        },
        .f64_literal => |v| .{
            .kind = .literal_f64,
            .layout_raw = @backingInt(target_layout),
            .imm_lo = @bitCast(v),
        },
        .dec_literal => |v| blk: {
            const bits: u128 = @bitCast(v);
            break :blk .{
                .kind = .literal_dec,
                .layout_raw = @backingInt(target_layout),
                .imm_lo = @truncate(bits),
                .imm_hi = @truncate(bits >> 64),
            };
        },
        .proc_ref => |pid| .{
            .kind = .literal_proc_ref,
            .layout_raw = @backingInt(target_layout),
            .imm_lo = @backingInt(pid),
        },
        .str_literal, .static_data, .bytes_literal => return,
    };
    try internSimpleKey(s, key, a.target, stats);
}

fn internStruct(
    s: *Scratch,
    store: *const LirStore,
    a: @FieldType(LIR.CFStmt, "assign_struct"),
    target_layout: layout_mod.Idx,
    stats: *Stats,
) Allocator.Error!void {
    const fields = store.getLocalSpan(a.fields);
    const len = GuardedList.borrowLen(fields);
    const start: u32 = @intCast(s.key_args.items.len);
    for (0..len) |i| {
        const f = GuardedList.at(fields, i);
        if (!isSsa(s, store, f)) {
            s.key_args.shrinkRetainingCapacity(start);
            return;
        }
        try s.key_args.append(s.allocator, f);
    }
    const key = ExprKey{
        .kind = .struct_val,
        .layout_raw = @backingInt(target_layout),
        .args_start = start,
        .args_len = @intCast(len),
    };
    try internSliceKey(s, key, start, a.target, stats);
}

fn internTag(
    s: *Scratch,
    store: *const LirStore,
    a: @FieldType(LIR.CFStmt, "assign_tag"),
    target_layout: layout_mod.Idx,
    stats: *Stats,
) Allocator.Error!void {
    var payload_bits: u64 = 0;
    var has_payload: u32 = 0;
    if (a.payload) |p| {
        if (!isSsa(s, store, p)) return;
        payload_bits = @backingInt(p);
        has_payload = 1;
    }
    const key = ExprKey{
        .kind = .tag_val,
        .tag_a = a.variant_index,
        .tag_b = a.discriminant,
        .layout_raw = @backingInt(target_layout),
        .imm_lo = payload_bits,
        .imm_hi = has_payload,
    };
    try internSimpleKey(s, key, a.target, stats);
}

fn processAssignLowLevel(
    s: *Scratch,
    store: *const LirStore,
    layouts: *const layout_mod.Store,
    a: @FieldType(LIR.CFStmt, "assign_low_level"),
    stats: *Stats,
) Allocator.Error!void {
    const target_layout = store.getLocal(a.target).layout_idx;
    if (!isPureTotalLowLevel(store, a, target_layout)) return;
    if (a.op == .box_unbox) return;
    if (layouts.layoutContainsRefcounted(layouts.getLayout(target_layout))) return;

    const args = store.getLocalSpan(a.args);
    const len = GuardedList.borrowLen(args);

    // Trivial exact constant folding on SSA scalar ops.
    if (a.op == .bool_not and len == 1) {
        const arg0 = GuardedList.at(args, 0);
        if (s.const_u64.get(arg0)) |v| {
            if (v == 0 or v == 1) try pushConst(s, a.target, 1 - v);
        }
    } else if (a.op == .num_is_eq and len == 2) {
        const arg0 = GuardedList.at(args, 0);
        const arg1 = GuardedList.at(args, 1);
        const arg_layout = store.getLocal(arg0).layout_idx;
        if (isExactIntOrBoolLayout(arg_layout)) {
            if (isSsa(s, store, arg0) and arg0 == arg1) {
                try pushConst(s, a.target, 1);
            } else if (s.const_u64.get(arg0)) |v0| {
                if (s.const_u64.get(arg1)) |v1| {
                    try pushConst(s, a.target, if (v0 == v1) 1 else 0);
                }
            }
        }
    }

    const start: u32 = @intCast(s.key_args.items.len);
    for (0..len) |i| {
        const arg = GuardedList.at(args, i);
        if (!isSsa(s, store, arg)) {
            s.key_args.shrinkRetainingCapacity(start);
            return;
        }
        try s.key_args.append(s.allocator, arg);
    }
    if (len == 2 and isCommutativePureOp(a.op)) {
        const x = s.key_args.items[start];
        const y = s.key_args.items[start + 1];
        if (@backingInt(y) < @backingInt(x)) {
            s.key_args.items[start] = y;
            s.key_args.items[start + 1] = x;
        }
    }
    const key = ExprKey{
        .kind = .low_level,
        .tag_a = @backingInt(a.op),
        .layout_raw = @backingInt(target_layout),
        .args_start = start,
        .args_len = @intCast(len),
    };
    try internSliceKey(s, key, start, a.target, stats);
}

fn internSimpleKey(s: *Scratch, key: ExprKey, target: LocalId, stats: *Stats) Allocator.Error!void {
    const ctx = ExprKeyContext{ .args = &s.key_args };
    const gop = try s.gvn_map.getOrPutContext(s.allocator, key, ctx);
    if (gop.found_existing) {
        try pushAlias(s, target, gop.value_ptr.*);
        stats.gvn_hits += 1;
    } else {
        gop.value_ptr.* = target;
        try s.gvn_trail.append(s.allocator, key);
    }
}

fn internSliceKey(s: *Scratch, key: ExprKey, args_start: u32, target: LocalId, stats: *Stats) Allocator.Error!void {
    const ctx = ExprKeyContext{ .args = &s.key_args };
    const gop = try s.gvn_map.getOrPutContext(s.allocator, key, ctx);
    if (gop.found_existing) {
        s.key_args.shrinkRetainingCapacity(args_start);
        try pushAlias(s, target, gop.value_ptr.*);
        stats.gvn_hits += 1;
    } else {
        gop.value_ptr.* = target;
        try s.gvn_trail.append(s.allocator, key);
    }
}

fn pushAlias(s: *Scratch, key: LocalId, val: LocalId) Allocator.Error!void {
    const prev = s.alias_map.get(key);
    try s.alias_trail.append(s.allocator, .{ .key = key, .prev = prev });
    try s.alias_map.put(key, val);
}

fn pushConst(s: *Scratch, key: LocalId, val: u64) Allocator.Error!void {
    const prev = s.const_u64.get(key);
    try s.const_trail.append(s.allocator, .{ .key = key, .prev = prev });
    try s.const_u64.put(key, val);
}

fn pushKnownStruct(s: *Scratch, key: LocalId, stmt_id: CFStmtId) Allocator.Error!void {
    const prev = s.known_struct.get(key);
    try s.struct_trail.append(s.allocator, .{ .key = key, .prev = prev });
    try s.known_struct.put(key, stmt_id);
}

fn pushKnownTag(s: *Scratch, key: LocalId, stmt_id: CFStmtId) Allocator.Error!void {
    const prev = s.known_tag.get(key);
    try s.tag_trail.append(s.allocator, .{ .key = key, .prev = prev });
    try s.known_tag.put(key, stmt_id);
}

fn undoTrails(s: *Scratch, frame: DfsFrame) void {
    while (s.alias_trail.items.len > frame.alias_mark) {
        const entry = s.alias_trail.pop().?;
        if (entry.prev) |p| {
            s.alias_map.getPtr(entry.key).?.* = p;
        } else {
            _ = s.alias_map.remove(entry.key);
        }
    }
    while (s.const_trail.items.len > frame.const_mark) {
        const entry = s.const_trail.pop().?;
        if (entry.prev) |p| {
            s.const_u64.getPtr(entry.key).?.* = p;
        } else {
            _ = s.const_u64.remove(entry.key);
        }
    }
    while (s.struct_trail.items.len > frame.struct_mark) {
        const entry = s.struct_trail.pop().?;
        if (entry.prev) |p| {
            s.known_struct.getPtr(entry.key).?.* = p;
        } else {
            _ = s.known_struct.remove(entry.key);
        }
    }
    while (s.tag_trail.items.len > frame.tag_mark) {
        const entry = s.tag_trail.pop().?;
        if (entry.prev) |p| {
            s.known_tag.getPtr(entry.key).?.* = p;
        } else {
            _ = s.known_tag.remove(entry.key);
        }
    }
    const ctx = ExprKeyContext{ .args = &s.key_args };
    while (s.gvn_trail.items.len > frame.gvn_mark) {
        const key = s.gvn_trail.pop().?;
        _ = s.gvn_map.removeContext(key, ctx);
    }
    s.key_args.shrinkRetainingCapacity(frame.key_args_mark);
}

fn resolveAlias(alias_map: *const collections.DenseMap(LocalId, LocalId), local: LocalId) LocalId {
    return alias_map.get(local) orelse local;
}

/// Rewrite all directly-mutable read operand slots of `stmt_id` through
/// `alias_map`. Out-of-line rows (`ErasedCallData`, `PackedErasedFnData`,
/// `DynOp`) and presence-guarded `switch_initialized_payload` are left
/// untouched; Phase 4 DCE counts all their reads via `BodyClone.forEachStmtRead`.
fn rewriteStmtReads(
    s: *Scratch,
    store: *LirStore,
    stmt_id: CFStmtId,
    alias_map: *const collections.DenseMap(LocalId, LocalId),
) Allocator.Error!usize {
    if (alias_map.count() == 0) return 0;
    const stmt = store.getCFStmt(stmt_id);
    switch (stmt) {
        .assign_ref => |a| {
            const mapped = resolveAlias(alias_map, a.op.source);
            if (mapped != a.op.source) {
                store.getCFStmtPtr(stmt_id).assign_ref.op.source = mapped;
                return 1;
            }
            return 0;
        },
        .assign_call => |a| {
            const res = try remapSpanIfChanged(s, store, a.args, alias_map);
            if (res.changed > 0) store.getCFStmtPtr(stmt_id).assign_call.args = res.span;
            return res.changed;
        },
        .assign_low_level => |a| {
            const res = try remapSpanIfChanged(s, store, a.args, alias_map);
            if (res.changed > 0) store.getCFStmtPtr(stmt_id).assign_low_level.args = res.span;
            return res.changed;
        },
        .assign_list => |a| {
            const res = try remapSpanIfChanged(s, store, a.elems, alias_map);
            if (res.changed > 0) store.getCFStmtPtr(stmt_id).assign_list.elems = res.span;
            return res.changed;
        },
        .assign_struct => |a| {
            const res = try remapSpanIfChanged(s, store, a.fields, alias_map);
            if (res.changed > 0) store.getCFStmtPtr(stmt_id).assign_struct.fields = res.span;
            return res.changed;
        },
        .assign_tag => |a| {
            if (a.payload) |p| {
                const mapped = resolveAlias(alias_map, p);
                if (mapped != p) {
                    store.getCFStmtPtr(stmt_id).assign_tag.payload = mapped;
                    return 1;
                }
            }
            return 0;
        },
        .store_struct => |a| {
            const res = try remapSpanIfChanged(s, store, a.fields, alias_map);
            if (res.changed > 0) store.getCFStmtPtr(stmt_id).store_struct.fields = res.span;
            return res.changed;
        },
        .store_tag => |a| {
            if (a.payload) |p| {
                const mapped = resolveAlias(alias_map, p);
                if (mapped != p) {
                    store.getCFStmtPtr(stmt_id).store_tag.payload = mapped;
                    return 1;
                }
            }
            return 0;
        },
        .set_local => |a| {
            const mapped = resolveAlias(alias_map, a.value);
            if (mapped != a.value) {
                store.getCFStmtPtr(stmt_id).set_local.value = mapped;
                return 1;
            }
            return 0;
        },
        .debug => |a| {
            const mapped = resolveAlias(alias_map, a.message);
            if (mapped != a.message) {
                store.getCFStmtPtr(stmt_id).debug.message = mapped;
                return 1;
            }
            return 0;
        },
        .expect => |a| {
            const mapped = resolveAlias(alias_map, a.condition);
            if (mapped != a.condition) {
                store.getCFStmtPtr(stmt_id).expect.condition = mapped;
                return 1;
            }
            return 0;
        },
        .expect_err => |a| {
            const mapped = resolveAlias(alias_map, a.message);
            if (mapped != a.message) {
                store.getCFStmtPtr(stmt_id).expect_err.message = mapped;
                return 1;
            }
            return 0;
        },
        .switch_stmt => |a| {
            const mapped = resolveAlias(alias_map, a.cond);
            if (mapped != a.cond) {
                store.getCFStmtPtr(stmt_id).switch_stmt.cond = mapped;
                return 1;
            }
            return 0;
        },
        .str_match => |a| {
            const mapped = resolveAlias(alias_map, a.source);
            if (mapped != a.source) {
                store.getCFStmtPtr(stmt_id).str_match.source = mapped;
                return 1;
            }
            return 0;
        },
        .str_match_set => |a| {
            const mapped = resolveAlias(alias_map, a.source);
            if (mapped != a.source) {
                store.getCFStmtPtr(stmt_id).str_match_set.source = mapped;
                return 1;
            }
            return 0;
        },
        .ret => |a| {
            const mapped = resolveAlias(alias_map, a.value);
            if (mapped != a.value) {
                store.getCFStmtPtr(stmt_id).ret.value = mapped;
                return 1;
            }
            return 0;
        },
        .crash => |a| {
            if (a.msg == .local) {
                const mapped = resolveAlias(alias_map, a.msg.local);
                if (mapped != a.msg.local) {
                    store.getCFStmtPtr(stmt_id).crash.msg = .{ .local = mapped };
                    return 1;
                }
            }
            return 0;
        },
        .init_uninitialized,
        .assign_literal,
        .assign_call_erased,
        .assign_packed_erased_fn,
        .dyn,
        .runtime_error,
        .comptime_exhaustiveness_failed,
        .incref,
        .decref,
        .decref_if_initialized,
        .free,
        .switch_initialized_payload,
        .join,
        .jump,
        => return 0,
    }
}

fn remapSpanIfChanged(
    s: *Scratch,
    store: *LirStore,
    span: LIR.LocalSpan,
    alias_map: *const collections.DenseMap(LocalId, LocalId),
) Allocator.Error!struct { span: LIR.LocalSpan, changed: usize } {
    const locals = store.getLocalSpan(span);
    const len = GuardedList.borrowLen(locals);
    var changed: usize = 0;
    for (0..len) |i| {
        const old = GuardedList.at(locals, i);
        if (resolveAlias(alias_map, old) != old) changed += 1;
    }
    if (changed == 0) return .{ .span = span, .changed = 0 };

    s.tmp_locals.clearRetainingCapacity();
    try s.tmp_locals.ensureTotalCapacity(s.allocator, len);
    for (0..len) |i| {
        s.tmp_locals.appendAssumeCapacity(resolveAlias(alias_map, GuardedList.at(locals, i)));
    }
    const new_span = try store.addLocalSpan(s.tmp_locals.items);
    return .{ .span = new_span, .changed = changed };
}

/// Inline any `JoinExtra`-free non-loop `join J` that has exactly one reachable
/// `jump J` (`sole_jmp`) strictly dominated by `J.remainder` (`pred_count == 1`),
/// provided `J.body` also has `pred_count == 1` and every parameter of `J` is
/// initialized by a single `set_local(.initialize_join_param)` on the path from
/// `J.remainder` to `sole_jmp`. Rewrites each param's sole `set_local` into an
/// `assign_ref(.local)` and redirects `J -> J.remainder` and `sole_jmp -> J.body`
/// without allocating new statements or locals.
fn inlineSingleJumpJoins(s: *Scratch, store: *LirStore, stats: *Stats) Allocator.Error!usize {
    s.jump_counts.clearRetainingCapacity();
    s.sole_jump.clearRetainingCapacity();
    s.param_sole_write.clearRetainingCapacity();

    for (s.idx_to_id.items) |stmt_id| {
        const stmt = store.getCFStmt(stmt_id);
        switch (stmt) {
            .jump => |j| {
                const gop = try s.jump_counts.getOrPut(j.target);
                if (gop.found_existing) {
                    gop.value_ptr.* += 1;
                } else {
                    gop.value_ptr.* = 1;
                    try s.sole_jump.put(j.target, stmt_id);
                }
            },
            .set_local => |sl| {
                if (!s.join_params_set.contains(sl.target)) continue;
                const gop = try s.param_sole_write.getOrPut(sl.target);
                if (sl.mode != .initialize_join_param or gop.found_existing) {
                    gop.value_ptr.* = .none;
                } else {
                    gop.value_ptr.* = .some(stmt_id);
                }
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
            .debug,
            .expect,
            .expect_err,
            .dyn,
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
            => {},
        }
    }

    const tin = s.dom_tin.items;
    const tout = s.dom_tout.items;
    var inlined_here: usize = 0;

    for (s.idx_to_id.items) |stmt_id| {
        const stmt = store.getCFStmt(stmt_id);
        if (stmt != .join) continue;
        const j = stmt.join;
        if (j.extra != .none) continue;
        if ((s.jump_counts.get(j.id) orelse 0) != 1) continue;
        const sole_jmp = s.sole_jump.get(j.id) orelse continue;
        if (s.redirects.contains(stmt_id) or s.redirects.contains(sole_jmp)) continue;

        const body_idx = s.id_to_idx.get(j.body).?;
        const rem_idx = s.id_to_idx.get(j.remainder).?;
        const jmp_idx = s.id_to_idx.get(sole_jmp).?;
        if (s.pred_count.items[body_idx] != 1 or s.pred_count.items[rem_idx] != 1) continue;
        // `sole_jmp` dominated by `J.remainder` (`pred_count == 1`) proves no
        // structural path from `J.body` can reach `sole_jmp`, guaranteeing an
        // acyclic structural DAG after redirecting `sole_jmp -> J.body`.
        if (!isDominatedBy(tin, tout, jmp_idx, rem_idx)) continue;

        // Validate every join parameter has a single `.initialize_join_param`
        // write dominating `sole_jmp` inside `J.remainder` (and no other def).
        const params = store.getLocalSpan(j.params);
        const param_len = GuardedList.borrowLen(params);
        var params_ok = true;
        for (0..param_len) |pi| {
            const p = GuardedList.at(params, pi);
            if (s.pinned_local.contains(p) or !isNonDynLocal(store, p)) {
                params_ok = false;
                break;
            }
            const binding = s.join_params_set.get(p) orelse {
                params_ok = false;
                break;
            };
            if (binding != .single) {
                params_ok = false;
                break;
            }
            if ((s.def_count.get(p) orelse 0) != 2) {
                params_ok = false;
                break;
            }
            const opt_w = s.param_sole_write.get(p) orelse {
                params_ok = false;
                break;
            };
            const write_id = opt_w.get() orelse {
                params_ok = false;
                break;
            };
            const write_idx = s.id_to_idx.get(write_id).?;
            if (!isDominatedBy(tin, tout, write_idx, rem_idx) or !isDominatedBy(tin, tout, jmp_idx, write_idx)) {
                params_ok = false;
                break;
            }
            const sl = store.getCFStmt(write_id).set_local;
            if (sl.value == p or !isNonDynLocal(store, sl.value) or store.getLocal(p).layout_idx != store.getLocal(sl.value).layout_idx) {
                params_ok = false;
                break;
            }
        }
        if (!params_ok) continue;

        // Convert every param's sole `set_local(.initialize_join_param)` to a
        // plain `assign_ref(.local)` so no non-join-param `.initialize_join_param`
        // remains.
        for (0..param_len) |pi| {
            const p = GuardedList.at(params, pi);
            const write_id = s.param_sole_write.get(p).?.get().?;
            const sl = store.getCFStmt(write_id).set_local;
            store.getCFStmtPtr(write_id).* = .{ .assign_ref = .{
                .target = p,
                .op = LIR.RefOp.local(sl.value),
                .next = sl.next,
            } };
        }

        try s.redirects.put(stmt_id, j.remainder);
        try s.redirects.put(sole_jmp, j.body);
        inlined_here += 1;
        stats.inlined_single_joins += 1;
    }

    return inlined_here;
}

/// Collapse any join parameter `p` of a `JoinExtra`-free join `J` whose every
/// non-join definition across the entire procedure is a
/// `set_local(.initialize_join_param, p, v)` writing the exact same SSA local
/// `v` whose definition strictly dominates `J`.
fn collapseUniformJoinParams(s: *Scratch, store: *LirStore, stats: *Stats) Allocator.Error!usize {
    if (s.join_params_set.count() == 0) return 0;

    for (s.idx_to_id.items) |stmt_id| {
        const stmt = store.getCFStmt(stmt_id);
        switch (stmt) {
            .join => {},
            .set_local => |sl| {
                if (!s.join_params_set.contains(sl.target)) continue;
                const gop = try s.param_write_state.getOrPut(sl.target);
                if (sl.mode != .initialize_join_param) {
                    gop.value_ptr.* = .invalid;
                } else if (!gop.found_existing) {
                    gop.value_ptr.* = .{ .single = sl.value };
                } else switch (gop.value_ptr.*) {
                    .none => gop.value_ptr.* = .{ .single = sl.value },
                    .single => |prev| if (prev != sl.value) {
                        gop.value_ptr.* = .invalid;
                    },
                    .invalid => {},
                }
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
            .debug,
            .expect,
            .expect_err,
            .dyn,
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
            .jump,
            .ret,
            .crash,
            => {
                var inv_ctx = InvalidateParamCtx{ .s = s };
                BodyClone.forEachStmtDef(store, stmt, &inv_ctx, invalidateParamDef);
                if (inv_ctx.failure) |err| return err;
            },
        }
    }

    var it = s.join_params_set.iterator();
    while (it.next()) |entry| {
        const param = entry.key_ptr.*;
        const join_stmt_id = switch (entry.value_ptr.*) {
            .single => |id| id,
            .multiple => continue,
        };
        if (s.pinned_local.contains(param) or s.opaque_read.contains(param) or !isNonDynLocal(store, param)) continue;
        const j = store.getCFStmt(join_stmt_id).join;
        if (j.extra != .none) continue;

        const state = s.param_write_state.get(param) orelse continue;
        const val = switch (state) {
            .single => |v| v,
            .none, .invalid => continue,
        };
        if (val == param) continue;
        if (!isSsa(s, store, val)) continue;
        if (store.getLocal(param).layout_idx != store.getLocal(val).layout_idx) continue;

        const join_idx = s.id_to_idx.get(join_stmt_id).?;
        const val_def_site = s.def_node.get(val) orelse continue;
        switch (val_def_site) {
            .proc_entry => {},
            .stmt => |val_def_idx| {
                if (val_def_idx == join_idx) continue;
                if (!isDominatedBy(s.dom_tin.items, s.dom_tout.items, join_idx, val_def_idx)) continue;
            },
        }

        try s.collapse_map.put(param, val);
    }

    const collapsed = s.collapse_map.count();
    if (collapsed == 0) return 0;

    for (s.idx_to_id.items) |stmt_id| {
        stats.rewritten_reads += try rewriteStmtReads(s, store, stmt_id, &s.collapse_map);
    }
    stats.collapsed_join_params += collapsed;
    return collapsed;
}

/// Phase 4: Remove unreachable joins (zero reachable jumps), dead pure
/// definitions, and dead join parameters (with cascading worklist DCE), then
/// redirect surviving edges and synchronize `proc.body` and `proc.join_points`.
fn runDeadCodeAndPatch(
    s: *Scratch,
    store: *LirStore,
    proc_id: LirProcSpecId,
    guarded_static_slots: ?*const std.DynamicBitSetUnmanaged,
    stats: *Stats,
) Allocator.Error!usize {
    // First apply any Phase 2/3 switch or single-jump join redirects so
    // reachability reflects only surviving control flow.
    if (s.redirects.count() > 0) {
        try patchRedirectsInProc(s, store, proc_id, false);
        s.redirects.clearRetainingCapacity();
    }
    s.jump_counts.clearRetainingCapacity();

    // Re-collect reachable statements from the live `proc.body`.
    const body = store.getProcSpecImmediate(proc_id).body.get() orelse return 0;
    s.idx_to_id.clearRetainingCapacity();
    s.id_to_idx.clearRetainingCapacity();
    try s.id_to_idx.put(body, 0);
    try s.idx_to_id.append(s.allocator, body);
    var scan: usize = 0;
    while (scan < s.idx_to_id.items.len) : (scan += 1) {
        const stmt_id = s.idx_to_id.items[scan];
        try collectReachableSuccessors(s, store, stmt_id);
    }

    // Count reachable jumps per join, reads per local, single pure defs, and
    // join-param `set_local` writes.
    s.pinned_local.clearRetainingCapacity();
    s.meta_seen.clearRetainingCapacity();
    s.join_params_set.clearRetainingCapacity();
    s.def_count.clearRetainingCapacity();

    const proc = store.getProcSpecImmediate(proc_id);
    const proc_args = store.getLocalSpan(proc.args);
    for (0..GuardedList.borrowLen(proc_args)) |i| {
        const arg = GuardedList.at(proc_args, i);
        try s.pinned_local.put(arg, {});
        try incrementDefOnly(s, arg);
    }
    if (proc.erased_reuse_arg.get()) |l| {
        try s.pinned_local.put(l, {});
        try incrementDefOnly(s, l);
    }
    if (proc.erased_capture_arg.get()) |l| {
        try s.pinned_local.put(l, {});
        try incrementDefOnly(s, l);
    }
    if (proc.dyn_result.get()) |l| {
        try s.pinned_local.put(l, {});
        try incrementDefOnly(s, l);
    }
    const frame_locals = store.getLocalSpan(proc.frame_locals);
    for (0..GuardedList.borrowLen(frame_locals)) |i| {
        try pinLocalMetadata(s, store, GuardedList.at(frame_locals, i));
    }

    for (s.idx_to_id.items) |stmt_id| {
        const stmt = store.getCFStmt(stmt_id);
        var read_ctx = ReadCountCtx{ .s = s, .store = store };
        BodyClone.forEachStmtRead(store, stmt, &read_ctx, countRead);
        if (read_ctx.failure) |err| return err;

        var def_ctx = PureDefCtx{
            .s = s,
            .store = store,
            .stmt_id = stmt_id,
            .guarded = guarded_static_slots,
        };
        BodyClone.forEachStmtDef(store, stmt, &def_ctx, notePureDef);
        if (def_ctx.failure) |err| return err;

        switch (stmt) {
            .join => |j| {
                const params = store.getLocalSpan(j.params);
                for (0..GuardedList.borrowLen(params)) |pi| {
                    try recordJoinParamBinding(s, GuardedList.at(params, pi), stmt_id);
                }
                if (j.extra != .none) {
                    const extra = store.stmtRowOrDefault(j.extra);
                    try pinSpan(s, store, extra.retained);
                    try pinSpan(s, store, extra.maybe_uninitialized_params);
                    try pinSpan(s, store, extra.maybe_uninitialized_conditions);
                }
            },
            .jump => |j| {
                const gop = try s.jump_counts.getOrPut(j.target);
                if (gop.found_existing) gop.value_ptr.* += 1 else gop.value_ptr.* = 1;
            },
            .set_local => |sl| {
                const first = try s.first_write.getOrPut(sl.target);
                try s.writes.append(s.allocator, .{
                    .stmt = stmt_id,
                    .next = if (first.found_existing) .some(first.value_ptr.*) else .none,
                });
                first.value_ptr.* = @intCast(s.writes.items.len - 1);
            },
            .store_struct => |st| try s.pinned_local.put(st.dest, {}),
            .store_tag => |st| try s.pinned_local.put(st.dest, {}),
            .switch_initialized_payload => |sw| try s.pinned_local.put(sw.payload, {}),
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
            .debug,
            .expect,
            .expect_err,
            .dyn,
            .runtime_error,
            .comptime_exhaustiveness_failed,
            .incref,
            .decref,
            .decref_if_initialized,
            .free,
            .switch_stmt,
            .str_match,
            .str_match_set,
            .ret,
            .crash,
            => {},
        }
    }

    // 1. Delete unreachable `JoinExtra`-free joins (zero reachable jumps), and
    // record every surviving reachable join ID so `proc.join_points` drops any
    // join eliminated by switch folding, single-jump inlining, or zero jumps.
    s.surviving_joins.clearRetainingCapacity();
    for (s.idx_to_id.items) |stmt_id| {
        const stmt = store.getCFStmt(stmt_id);
        if (stmt == .join) {
            const j = stmt.join;
            if (j.extra == .none and (s.jump_counts.get(j.id) orelse 0) == 0) {
                try s.redirects.put(stmt_id, j.remainder);
                stats.deleted_stmts += 1;
            } else {
                try s.surviving_joins.put(j.id, {});
            }
        }
    }

    // 2. Seed dead pure single-def statements.
    var pdef_it = s.pure_defs.iterator();
    while (pdef_it.next()) |entry| {
        const local = entry.key_ptr.*;
        if ((s.read_counts.get(local) orelse 0) == 0) {
            try tryDeletePureDef(s, store, local, stats);
        }
    }

    // 3. Seed dead join parameters (every non-join def is a `set_local`).
    var jp_it = s.join_params_set.iterator();
    while (jp_it.next()) |entry| {
        const param = entry.key_ptr.*;
        if ((s.read_counts.get(param) orelse 0) == 0) {
            try qualifyDeadParam(s, store, param);
        }
    }

    // 4. Cascade deletions through `qualified_params` and `orphans`.
    while (true) {
        if (s.qualified_params.pop()) |param| {
            var cursor = s.first_write.get(param);
            while (cursor) |idx| : (cursor = s.writes.items[idx].next.get()) {
                const write_id = s.writes.items[idx].stmt;
                if (s.redirects.contains(write_id)) continue;
                const sl = store.getCFStmt(write_id).set_local;
                try s.redirects.put(write_id, sl.next);
                stats.deleted_stmts += 1;
                try s.orphans.append(s.allocator, sl.value);
            }
            continue;
        }
        const local = s.orphans.pop() orelse break;
        const rc_ptr = s.read_counts.getPtr(local) orelse base.invariant("scoped_gvn: orphan local missing from read_counts", .{});
        if (rc_ptr.* == 0) base.invariant("scoped_gvn: orphan read_counts underflow", .{});
        rc_ptr.* -= 1;
        if (rc_ptr.* != 0) continue;

        if (s.join_params_set.contains(local)) {
            try qualifyDeadParam(s, store, local);
        } else {
            try tryDeletePureDef(s, store, local, stats);
        }
    }

    // 5. Prune `join.params` on surviving joins and sync `proc.join_points`.
    var pruned_count: usize = 0;
    if (s.pruned_params.count() > 0) {
        for (s.idx_to_id.items) |stmt_id| {
            if (s.redirects.contains(stmt_id)) continue;
            const stmt = store.getCFStmt(stmt_id);
            if (stmt != .join) continue;
            const params = store.getLocalSpan(stmt.join.params);
            const len = GuardedList.borrowLen(params);
            s.kept_params.clearRetainingCapacity();
            for (0..len) |pi| {
                const p = GuardedList.at(params, pi);
                if (!s.pruned_params.contains(p)) try s.kept_params.append(s.allocator, p);
            }
            if (s.kept_params.items.len != len) {
                pruned_count += len - s.kept_params.items.len;
                const new_span = try store.addLocalSpan(s.kept_params.items);
                store.getCFStmtPtr(stmt_id).join.params = new_span;
                try s.updated_join_params.put(stmt.join.id, new_span);
            }
        }
    }

    try patchRedirectsInProc(s, store, proc_id, true);
    return pruned_count;
}

fn tryDeletePureDef(s: *Scratch, store: *const LirStore, local: LocalId, stats: *Stats) Allocator.Error!void {
    if (s.pinned_local.contains(local) or s.join_params_set.contains(local)) return;
    const opt_stmt = s.pure_defs.get(local) orelse return;
    const def_id = opt_stmt.get() orelse return;
    if (s.redirects.contains(def_id)) return;
    const stmt = store.getCFStmt(def_id);
    const next = BodyClone.linearNext(stmt);
    try s.redirects.put(def_id, next);
    stats.deleted_stmts += 1;
    var orphan_ctx = OrphanCtx{ .s = s };
    BodyClone.forEachStmtRead(store, stmt, &orphan_ctx, appendOrphan);
    if (orphan_ctx.failure) |err| return err;
}

fn qualifyDeadParam(s: *Scratch, store: *const LirStore, param: LocalId) Allocator.Error!void {
    if (s.pinned_local.contains(param)) return;
    const binding = s.join_params_set.get(param) orelse return;
    const join_stmt_id = switch (binding) {
        .single => |id| id,
        .multiple => return,
    };
    // Every definition other than the `join` itself must be a `set_local`.
    var write_count: u32 = 0;
    var cursor = s.first_write.get(param);
    while (cursor) |idx| : (cursor = s.writes.items[idx].next.get()) {
        write_count += 1;
    }
    const total_defs = s.def_count.get(param) orelse 0;
    // `join` contributes 1 def; every other def must be accounted for by `set_local`.
    if (total_defs != 1 + write_count) return;
    if (store.getCFStmt(join_stmt_id).join.extra != .none) return;
    if ((try s.pruned_params.getOrPut(param)).found_existing) return;
    try s.qualified_params.append(s.allocator, param);
}

fn patchRedirectsInProc(
    s: *Scratch,
    store: *LirStore,
    proc_id: LirProcSpecId,
    prune_unreachable_joins: bool,
) Allocator.Error!void {
    const has_redirects = s.redirects.count() > 0;
    const has_param_updates = s.updated_join_params.count() > 0;

    var drop_any_join = false;
    if (prune_unreachable_joins) {
        const join_points = store.getJoinPointSpan(store.getProcSpecImmediate(proc_id).join_points);
        for (0..GuardedList.borrowLen(join_points)) |i| {
            if (!s.surviving_joins.contains(GuardedList.at(join_points, i).id)) {
                drop_any_join = true;
                break;
            }
        }
    }

    if (!has_redirects and !has_param_updates and !drop_any_join) return;

    if (has_redirects) {
        const proc = store.getProcSpecPtr(proc_id);
        if (proc.body.get()) |body| {
            proc.body = .some(resolveRedirect(s, body));
        }
    }

    if (drop_any_join) {
        s.kept_join_points.clearRetainingCapacity();
        const join_points = store.getJoinPointSpan(store.getProcSpecImmediate(proc_id).join_points);
        for (0..GuardedList.borrowLen(join_points)) |i| {
            var jp = GuardedList.at(join_points, i);
            if (!s.surviving_joins.contains(jp.id)) continue;
            if (has_redirects) jp.body = resolveRedirect(s, jp.body);
            if (s.updated_join_params.get(jp.id)) |new_params| jp.params = new_params;
            try s.kept_join_points.append(s.allocator, jp);
        }
        const new_jps = try store.addJoinPointSpan(s.kept_join_points.items);
        store.getProcSpecPtr(proc_id).join_points = new_jps;
    } else if (has_redirects or has_param_updates) {
        const join_points = store.getJoinPointSpanMut(store.getProcSpecImmediate(proc_id).join_points);
        for (0..GuardedList.borrowLen(join_points)) |i| {
            const jp = GuardedList.atPtr(join_points, i);
            if (has_redirects) jp.body = resolveRedirect(s, jp.body);
            if (s.updated_join_params.get(jp.id)) |new_params| {
                jp.params = new_params;
            }
        }
    }

    if (has_redirects) {
        for (s.idx_to_id.items) |stmt_id| {
            if (s.redirects.contains(stmt_id)) continue;
            BodyClone.redirectSuccessors(store, stmt_id, s, resolveRedirect);
        }
    }
}

fn resolveRedirect(s: *Scratch, stmt_id: CFStmtId) CFStmtId {
    var cur = stmt_id;
    var steps: usize = 0;
    const limit = s.redirects.count();
    while (s.redirects.get(cur)) |next| {
        cur = next;
        steps += 1;
        if (steps > limit) base.invariant("scoped_gvn: redirect cycle detected", .{});
    }
    if (steps > 1) {
        var walk = stmt_id;
        while (s.redirects.getPtr(walk)) |ptr| {
            const next = ptr.*;
            if (next == cur) break;
            ptr.* = cur;
            walk = next;
        }
    }
    return cur;
}

fn recordJoinParamBinding(s: *Scratch, param: LocalId, join_stmt_id: CFStmtId) Allocator.Error!void {
    const gop = try s.join_params_set.getOrPut(param);
    if (gop.found_existing) {
        gop.value_ptr.* = .multiple;
    } else {
        gop.value_ptr.* = .{ .single = join_stmt_id };
    }
}

fn isPureTotalLowLevel(
    store: *const LirStore,
    stmt: @FieldType(LIR.CFStmt, "assign_low_level"),
    target_layout: layout_mod.Idx,
) bool {
    if (stmt.op.mutatesMemory() or stmt.op.observesRefcount()) return false;
    if (store.stmtRowOrDefault(stmt.extra).dyn_elem_desc) return false;
    return switch (stmt.op.totality()) {
        .total => true,
        .total_non_dec => target_layout == .f32 or target_layout == .f64,
        .partial => false,
    };
}

fn isPureDeletableStmt(
    store: *const LirStore,
    stmt: LIR.CFStmt,
    guarded_static_slots: ?*const std.DynamicBitSetUnmanaged,
) bool {
    return switch (stmt) {
        .assign_ref => |a| a.extra == .none and isNonDynLocal(store, a.target),
        .assign_literal => |a| isNonDynLocal(store, a.target) and !isGuardedStaticRead(a.value, guarded_static_slots),
        .assign_struct => |a| isNonDynLocal(store, a.target),
        .assign_tag => |a| isNonDynLocal(store, a.target),
        .assign_list => |a| isNonDynLocal(store, a.target),
        .assign_low_level => |a| isNonDynLocal(store, a.target) and isPureTotalLowLevel(store, a, store.getLocal(a.target).layout_idx),
        .init_uninitialized,
        .assign_call,
        .assign_call_erased,
        .assign_packed_erased_fn,
        .store_struct,
        .store_tag,
        .set_local,
        .debug,
        .expect,
        .expect_err,
        .dyn,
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
        => false,
    };
}

fn isNonDynLocal(store: *const LirStore, local_id: LocalId) bool {
    const info = store.getLocal(local_id);
    return info.dyn == null and info.product == .none;
}

fn isGuardedStaticRead(
    value: LIR.LiteralValue,
    guarded_static_slots: ?*const std.DynamicBitSetUnmanaged,
) bool {
    const guarded = guarded_static_slots orelse return false;
    return switch (value) {
        .static_data => |sd| guarded.isSet(@backingInt(sd.id)),
        .i64_literal, .i128_literal, .f64_literal, .f32_literal, .dec_literal, .str_literal, .bytes_literal, .proc_ref => false,
    };
}

fn isExactIntOrBoolLayout(layout_idx: layout_mod.Idx) bool {
    return layout_idx == .bool or
        layout_idx == .u8 or layout_idx == .i8 or
        layout_idx == .u16 or layout_idx == .i16 or
        layout_idx == .u32 or layout_idx == .i32 or
        layout_idx == .u64 or layout_idx == .i64 or
        layout_idx == .u128 or layout_idx == .i128;
}

fn i64LiteralToSwitchU64(value: i64, layout_idx: layout_mod.Idx) ?u64 {
    const bits: u64 = @bitCast(value);
    if (layout_idx == .bool) return bits & 1;
    if (layout_idx == .u8 or layout_idx == .i8) return bits & 0xFF;
    if (layout_idx == .u16 or layout_idx == .i16) return bits & 0xFFFF;
    if (layout_idx == .u32 or layout_idx == .i32) return bits & 0xFFFF_FFFF;
    if (layout_idx == .u64 or layout_idx == .i64) return bits;
    return null;
}

fn isCommutativePureOp(op: LIR.LowLevel) bool {
    return op == .num_is_eq or
        op == .num_int_add_wrap or
        op == .num_int_mul_wrap or
        op == .num_int_add_overflows or
        op == .num_int_mul_overflows or
        op == .u128_mul_high or
        op == .num_bitwise_and or
        op == .num_bitwise_or or
        op == .num_bitwise_xor;
}

fn collectSlotEdges(
    s: *Scratch,
    store: *const LirStore,
    from: u32,
    stmt_id: CFStmtId,
    stmt: LIR.CFStmt,
) Allocator.Error!void {
    switch (stmt) {
        inline .init_uninitialized,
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
        .debug,
        .expect,
        .incref,
        .decref,
        .decref_if_initialized,
        .free,
        .dyn,
        => |a| try addEdge(s, from, a.next, .{ .linear_next = stmt_id }),
        .switch_stmt => |sw| {
            const branches = store.getCFSwitchBranches(sw.branches);
            for (0..GuardedList.borrowLen(branches)) |bi| {
                try addEdge(s, from, GuardedList.at(branches, bi).body, .{ .switch_branch = .{ .sw = stmt_id, .idx = bi } });
            }
            try addEdge(s, from, sw.default_branch, .{ .switch_default = stmt_id });
            if (sw.continuation) |cont| {
                try addEdge(s, from, cont, .{ .switch_cont = stmt_id });
            }
        },
        .switch_initialized_payload => |sw| {
            try addEdge(s, from, sw.initialized_branch, .{ .switch_init_branch = stmt_id });
            try addEdge(s, from, sw.uninitialized_branch, .{ .switch_uninit_branch = stmt_id });
        },
        .str_match => |sm| {
            try addEdge(s, from, sm.on_match, .{ .str_match_hit = stmt_id });
            try addEdge(s, from, sm.on_miss, .{ .str_match_miss = stmt_id });
        },
        .str_match_set => |sms| {
            const arms = store.getStrMatchArms(sms.arms);
            for (0..GuardedList.borrowLen(arms)) |ai| {
                try addEdge(s, from, GuardedList.at(arms, ai).on_match, .{ .str_match_set_arm = .{ .stmt = stmt_id, .idx = ai } });
            }
            try addEdge(s, from, sms.on_miss, .{ .str_match_set_miss = stmt_id });
        },
        .join => |j| {
            try addEdge(s, from, j.body, .{ .join_body = stmt_id });
            try addEdge(s, from, j.remainder, .{ .join_remainder = stmt_id });
        },
        .expect_err, .runtime_error, .comptime_exhaustiveness_failed, .jump, .ret, .crash => {},
    }
}

fn addEdge(s: *Scratch, from: u32, to_id: CFStmtId, slot: SlotRef) Allocator.Error!void {
    const gop = try s.id_to_idx.getOrPut(to_id);
    if (!gop.found_existing) {
        const idx: u32 = @intCast(s.idx_to_id.items.len);
        gop.value_ptr.* = idx;
        try s.idx_to_id.append(s.allocator, to_id);
        try s.in_slot.append(s.allocator, slot);
    }
    try s.edges.append(s.allocator, .{ .from = from, .to = gop.value_ptr.* });
}

fn collectReachableSuccessors(s: *Scratch, store: *const LirStore, stmt_id: CFStmtId) Allocator.Error!void {
    const stmt = store.getCFStmt(stmt_id);
    switch (stmt) {
        inline .init_uninitialized,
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
        .debug,
        .expect,
        .incref,
        .decref,
        .decref_if_initialized,
        .free,
        .dyn,
        => |a| try markReachable(s, a.next),
        .switch_stmt => |sw| {
            const branches = store.getCFSwitchBranches(sw.branches);
            for (0..GuardedList.borrowLen(branches)) |bi| {
                try markReachable(s, GuardedList.at(branches, bi).body);
            }
            try markReachable(s, sw.default_branch);
            if (sw.continuation) |cont| try markReachable(s, cont);
        },
        .switch_initialized_payload => |sw| {
            try markReachable(s, sw.initialized_branch);
            try markReachable(s, sw.uninitialized_branch);
        },
        .str_match => |sm| {
            try markReachable(s, sm.on_match);
            try markReachable(s, sm.on_miss);
        },
        .str_match_set => |sms| {
            const arms = store.getStrMatchArms(sms.arms);
            for (0..GuardedList.borrowLen(arms)) |ai| {
                try markReachable(s, GuardedList.at(arms, ai).on_match);
            }
            try markReachable(s, sms.on_miss);
        },
        .join => |j| {
            try markReachable(s, j.body);
            try markReachable(s, j.remainder);
        },
        .expect_err, .runtime_error, .comptime_exhaustiveness_failed, .jump, .ret, .crash => {},
    }
}

fn markReachable(s: *Scratch, id: CFStmtId) Allocator.Error!void {
    const gop = try s.id_to_idx.getOrPut(id);
    if (!gop.found_existing) {
        gop.value_ptr.* = @intCast(s.idx_to_id.items.len);
        try s.idx_to_id.append(s.allocator, id);
    }
}

fn noteDef(s: *Scratch, store: *const LirStore, local: LocalId, def_site: DefSite) Allocator.Error!void {
    const gop = try s.def_count.getOrPut(local);
    if (gop.found_existing) {
        gop.value_ptr.* += 1;
    } else {
        gop.value_ptr.* = 1;
        try s.def_node.put(local, def_site);
    }
    try pinLocalMetadata(s, store, local);
}

fn incrementDefOnly(s: *Scratch, local: LocalId) Allocator.Error!void {
    const gop = try s.def_count.getOrPut(local);
    if (gop.found_existing) gop.value_ptr.* += 1 else gop.value_ptr.* = 1;
}

fn pinLocalMetadata(s: *Scratch, store: *const LirStore, local_id: LocalId) Allocator.Error!void {
    if ((try s.meta_seen.getOrPut(local_id)).found_existing) return;
    const local = store.getLocal(local_id);
    if (local.dyn) |dyn_info| {
        try s.pinned_local.put(dyn_info.desc, {});
    }
    if (local.product != .none) {
        try pinSpan(s, store, store.stmtRow(local.product).descriptors);
        try pinSpan(s, store, store.stmtRow(local.product).positions);
    }
}

fn pinSpan(s: *Scratch, store: *const LirStore, span: LIR.LocalSpan) Allocator.Error!void {
    const locals = store.getLocalSpan(span);
    for (0..GuardedList.borrowLen(locals)) |i| {
        try s.pinned_local.put(GuardedList.at(locals, i), {});
    }
}

const DefCollectCtx = struct {
    s: *Scratch,
    store: *const LirStore,
    node_idx: u32,
    failure: ?Allocator.Error = null,
};

fn collectDef(ctx: *DefCollectCtx, local: LocalId) void {
    if (ctx.failure != null) return;
    noteDef(ctx.s, ctx.store, local, .{ .stmt = ctx.node_idx }) catch |err| {
        ctx.failure = err;
    };
}

const MetaPinCtx = struct {
    s: *Scratch,
    store: *const LirStore,
    failure: ?Allocator.Error = null,
};

fn collectReadMeta(ctx: *MetaPinCtx, local: LocalId) void {
    if (ctx.failure != null) return;
    pinLocalMetadata(ctx.s, ctx.store, local) catch |err| {
        ctx.failure = err;
    };
}

const OpaqueReadCtx = struct {
    s: *Scratch,
    failure: ?Allocator.Error = null,
};

fn collectOpaqueRead(ctx: *OpaqueReadCtx, local: LocalId) void {
    if (ctx.failure != null) return;
    ctx.s.opaque_read.put(local, {}) catch |err| {
        ctx.failure = err;
    };
}

const InvalidateParamCtx = struct {
    s: *Scratch,
    failure: ?Allocator.Error = null,
};

fn invalidateParamDef(ctx: *InvalidateParamCtx, local: LocalId) void {
    if (ctx.failure != null) return;
    if (!ctx.s.join_params_set.contains(local)) return;
    ctx.s.param_write_state.put(local, .invalid) catch |err| {
        ctx.failure = err;
    };
}

const ReadCountCtx = struct {
    s: *Scratch,
    store: *const LirStore,
    failure: ?Allocator.Error = null,
};

fn countRead(ctx: *ReadCountCtx, local: LocalId) void {
    if (ctx.failure != null) return;
    const gop = ctx.s.read_counts.getOrPut(local) catch |err| {
        ctx.failure = err;
        return;
    };
    if (gop.found_existing) gop.value_ptr.* += 1 else gop.value_ptr.* = 1;
    pinLocalMetadata(ctx.s, ctx.store, local) catch |err| {
        ctx.failure = err;
    };
}

const PureDefCtx = struct {
    s: *Scratch,
    store: *const LirStore,
    stmt_id: CFStmtId,
    guarded: ?*const std.DynamicBitSetUnmanaged,
    failure: ?Allocator.Error = null,
};

fn notePureDef(ctx: *PureDefCtx, local: LocalId) void {
    if (ctx.failure != null) return;
    incrementDefOnly(ctx.s, local) catch |err| {
        ctx.failure = err;
        return;
    };
    pinLocalMetadata(ctx.s, ctx.store, local) catch |err| {
        ctx.failure = err;
        return;
    };
    const gop = ctx.s.pure_defs.getOrPut(local) catch |err| {
        ctx.failure = err;
        return;
    };
    if (gop.found_existing) {
        gop.value_ptr.* = .none;
    } else {
        const stmt = ctx.store.getCFStmt(ctx.stmt_id);
        gop.value_ptr.* = if (isPureDeletableStmt(ctx.store, stmt, ctx.guarded)) .some(ctx.stmt_id) else .none;
    }
}

const OrphanCtx = struct {
    s: *Scratch,
    failure: ?Allocator.Error = null,
};

fn appendOrphan(ctx: *OrphanCtx, local: LocalId) void {
    if (ctx.failure != null) return;
    ctx.s.orphans.append(ctx.s.allocator, local) catch |err| {
        ctx.failure = err;
    };
}

fn domLift(node: u32, steps: u32, up: []const u32, log_n: usize) u32 {
    var cur = node;
    var diff = steps;
    var bit: usize = 0;
    while (diff > 0) : (bit += 1) {
        if ((diff & 1) != 0) cur = up[cur * log_n + bit];
        diff >>= 1;
    }
    return cur;
}

fn domLca(a_in: u32, b_in: u32, up: []const u32, depth: []const u32, log_n: usize) u32 {
    var a = a_in;
    var b = b_in;
    if (depth[a] < depth[b]) {
        const tmp = a;
        a = b;
        b = tmp;
    }
    a = domLift(a, depth[a] - depth[b], up, log_n);
    if (a == b) return a;
    var k = log_n;
    while (k > 0) {
        k -= 1;
        const pa = up[a * log_n + k];
        const pb = up[b * log_n + k];
        if (pa != pb) {
            a = pa;
            b = pb;
        }
    }
    return up[a * log_n];
}

fn isDominatedBy(tin: []const u32, tout: []const u32, node: u32, ancestor: u32) bool {
    return tin[ancestor] <= tin[node] and tin[node] <= tout[ancestor];
}

const testing = std.testing;
const Arc = @import("arc.zig");

fn addProc(
    store: *LirStore,
    args: []const LocalId,
    frame_locals: []const LocalId,
    join_points: []const LIR.JoinPoint,
    body: CFStmtId,
    ret_layout: layout_mod.Idx,
) Allocator.Error!LirProcSpecId {
    return store.addProcSpec(.{
        .name = LIR.Symbol.fromRaw(1),
        .identity = .{ .bytes = @splat(1) },
        .args = try store.addLocalSpan(args),
        .frame_locals = try store.addLocalSpan(frame_locals),
        .join_points = try store.addJoinPointSpan(join_points),
        .body = .some(body),
        .ret_layout = ret_layout,
        .shapes = .{ .switch_stmt = true },
    }, base.SourceLoc.none);
}

test "ScopedGvn eliminates copy chains, duplicate pure ops, and struct field beta-redexes" {
    var store = LirStore.init(testing.allocator);
    defer store.deinit();
    var layouts = try layout_mod.Store.init(testing.allocator, .u64);
    defer layouts.deinit();

    const pair_layout = try layouts.putCaptureStruct(&.{ .u64, .u64 });
    const a = try store.addLocal(.{ .layout_idx = .u64 });
    const b = try store.addLocal(.{ .layout_idx = .u64 });
    const a_copy = try store.addLocal(.{ .layout_idx = .u64 });
    const s = try store.addLocal(.{ .layout_idx = pair_layout });
    const f0 = try store.addLocal(.{ .layout_idx = .u64 });
    const sum1 = try store.addLocal(.{ .layout_idx = .u64 });
    const sum2 = try store.addLocal(.{ .layout_idx = .u64 });
    const final = try store.addLocal(.{ .layout_idx = .u64 });

    const ret_stmt = try store.addCFStmt(.{ .ret = .{ .value = final } }, .test_fixture);
    const add_final = try store.addCFStmt(.{ .assign_low_level = .{
        .target = final,
        .op = .num_int_add_wrap,
        .rc_effect = try store.addRcEffect(LIR.LowLevel.num_int_add_wrap.rcEffect()),
        .args = try store.addLocalSpan(&.{ sum1, sum2 }),
        .next = ret_stmt,
    } }, .test_fixture);
    // Commutative duplicate of `sum1 = a + b` via `b + f0` where `f0 == a_copy == a`.
    const add2 = try store.addCFStmt(.{ .assign_low_level = .{
        .target = sum2,
        .op = .num_int_add_wrap,
        .rc_effect = try store.addRcEffect(LIR.LowLevel.num_int_add_wrap.rcEffect()),
        .args = try store.addLocalSpan(&.{ b, f0 }),
        .next = add_final,
    } }, .test_fixture);
    const add1 = try store.addCFStmt(.{ .assign_low_level = .{
        .target = sum1,
        .op = .num_int_add_wrap,
        .rc_effect = try store.addRcEffect(LIR.LowLevel.num_int_add_wrap.rcEffect()),
        .args = try store.addLocalSpan(&.{ a, b }),
        .next = add2,
    } }, .test_fixture);
    const read_f0 = try store.addCFStmt(.{ .assign_ref = .{
        .target = f0,
        .op = LIR.RefOp.field(s, 0),
        .next = add1,
    } }, .test_fixture);
    const mk_s = try store.addCFStmt(.{ .assign_struct = .{
        .target = s,
        .fields = try store.addLocalSpan(&.{ a_copy, b }),
        .next = read_f0,
    } }, .test_fixture);
    const copy_a = try store.addCFStmt(.{ .assign_ref = .{
        .target = a_copy,
        .op = LIR.RefOp.local(a),
        .next = mk_s,
    } }, .test_fixture);

    const proc_id = try addProc(
        &store,
        &.{ a, b },
        &.{ a, b, a_copy, s, f0, sum1, sum2, final },
        &.{},
        copy_a,
        .u64,
    );

    const stats = try run(testing.allocator, &store, &layouts, null);
    try testing.expectEqual(@as(usize, 1), stats.rewritten_procs);
    try testing.expect(stats.beta_reductions >= 1);
    try testing.expect(stats.gvn_hits >= 1);
    // `copy_a`, `mk_s`, `read_f0`, and `add2` should all be deleted -> body starts at `add1`.
    try testing.expectEqual(add1, store.getProcSpecImmediate(proc_id).body.get().?);
    try testing.expectEqual(add_final, store.getCFStmt(add1).assign_low_level.next);
    const final_args = store.getLocalSpan(store.getCFStmt(add_final).assign_low_level.args);
    try testing.expectEqual(sum1, GuardedList.at(final_args, 0));
    try testing.expectEqual(sum1, GuardedList.at(final_args, 1));

    _ = try Arc.insert(&store, &layouts, .{ .roots = &.{proc_id} });
}

test "ScopedGvn resolves #13461 P2a phase-ordering inversion (dominated Bool switch -> uniform join -> tag fold)" {
    var store = LirStore.init(testing.allocator);
    defer store.deinit();
    var layouts = try layout_mod.Store.init(testing.allocator, .u64);
    defer layouts.deinit();

    const try_layout = try layouts.putTagUnion(&.{ .u64, .u64 });
    const a = try store.addLocal(.{ .layout_idx = .u64 });
    const b = try store.addLocal(.{ .layout_idx = .u64 });
    const c1 = try store.addLocal(.{ .layout_idx = .bool });
    const c2 = try store.addLocal(.{ .layout_idx = .bool });
    const ok_tag = try store.addLocal(.{ .layout_idx = try_layout });
    const err_tag = try store.addLocal(.{ .layout_idx = try_layout });
    const res_param = try store.addLocal(.{ .layout_idx = try_layout });
    const disc = try store.addLocal(.{ .layout_idx = .u8 });
    const ok_payload = try store.addLocal(.{ .layout_idx = .u64 });
    const err_payload = try store.addLocal(.{ .layout_idx = .u64 });
    const j_id: JoinPointId = @fromBackingInt(@as(u32, 1));

    // Join body switches on `disc(res_param)`: Ok (0) -> ret ok_payload, Err (1) -> ret err_payload.
    const ret_ok = try store.addCFStmt(.{ .ret = .{ .value = ok_payload } }, .test_fixture);
    const read_ok = try store.addCFStmt(.{ .assign_ref = .{
        .target = ok_payload,
        .op = LIR.RefOp.tagPayload(res_param, 0, 0, 0),
        .next = ret_ok,
    } }, .test_fixture);
    const ret_err = try store.addCFStmt(.{ .ret = .{ .value = err_payload } }, .test_fixture);
    const read_err = try store.addCFStmt(.{ .assign_ref = .{
        .target = err_payload,
        .op = LIR.RefOp.tagPayload(res_param, 0, 1, 1),
        .next = ret_err,
    } }, .test_fixture);
    const tag_br = try store.addCFSwitchBranches(&.{.{ .value = 0, .body = read_ok }});
    const tag_sw = try store.addCFStmt(.{ .switch_stmt = .{
        .cond = disc,
        .branches = tag_br,
        .default_branch = read_err,
    } }, .test_fixture);
    const read_disc = try store.addCFStmt(.{ .assign_ref = .{
        .target = disc,
        .op = LIR.RefOp.discriminant(res_param),
        .next = tag_sw,
    } }, .test_fixture);

    // Inner switch inside outer arm 1 recomputes `c2 = (a == b)`.
    const jmp_ok = try store.addCFStmt(.{ .jump = .{ .target = j_id } }, .test_fixture);
    const set_ok = try store.addCFStmt(.{ .set_local = .{
        .target = res_param,
        .value = ok_tag,
        .mode = .initialize_join_param,
        .next = jmp_ok,
    } }, .test_fixture);
    const mk_ok = try store.addCFStmt(.{ .assign_tag = .{
        .target = ok_tag,
        .variant_index = 0,
        .discriminant = 0,
        .payload = a,
        .next = set_ok,
    } }, .test_fixture);

    const jmp_err = try store.addCFStmt(.{ .jump = .{ .target = j_id } }, .test_fixture);
    const set_err = try store.addCFStmt(.{ .set_local = .{
        .target = res_param,
        .value = err_tag,
        .mode = .initialize_join_param,
        .next = jmp_err,
    } }, .test_fixture);
    const mk_err = try store.addCFStmt(.{ .assign_tag = .{
        .target = err_tag,
        .variant_index = 1,
        .discriminant = 1,
        .payload = b,
        .next = set_err,
    } }, .test_fixture);

    const inner_br = try store.addCFSwitchBranches(&.{.{ .value = 1, .body = mk_ok }});
    const inner_sw = try store.addCFStmt(.{ .switch_stmt = .{
        .cond = c2,
        .branches = inner_br,
        .default_branch = mk_err,
    } }, .test_fixture);
    const cmp2 = try store.addCFStmt(.{ .assign_low_level = .{
        .target = c2,
        .op = .num_is_eq,
        .rc_effect = try store.addRcEffect(LIR.LowLevel.num_is_eq.rcEffect()),
        .args = try store.addLocalSpan(&.{ a, b }),
        .next = inner_sw,
    } }, .test_fixture);
    const join_stmt = try store.addCFStmt(.{ .join = .{
        .id = j_id,
        .params = try store.addLocalSpan(&.{res_param}),
        .body = read_disc,
        .remainder = cmp2,
    } }, .test_fixture);

    const outer_miss = try store.addCFStmt(.{ .ret = .{ .value = b } }, .test_fixture);
    const outer_br = try store.addCFSwitchBranches(&.{.{ .value = 1, .body = join_stmt }});
    const outer_sw = try store.addCFStmt(.{ .switch_stmt = .{
        .cond = c1,
        .branches = outer_br,
        .default_branch = outer_miss,
    } }, .test_fixture);
    const cmp1 = try store.addCFStmt(.{ .assign_low_level = .{
        .target = c1,
        .op = .num_is_eq,
        .rc_effect = try store.addRcEffect(LIR.LowLevel.num_is_eq.rcEffect()),
        .args = try store.addLocalSpan(&.{ a, b }),
        .next = outer_sw,
    } }, .test_fixture);

    const proc_id = try addProc(
        &store,
        &.{ a, b },
        &.{ a, b, c1, c2, ok_tag, err_tag, res_param, disc, ok_payload, err_payload },
        &.{.{ .id = j_id, .params = try store.addLocalSpan(&.{res_param}), .body = read_disc }},
        cmp1,
        .u64,
    );

    const stats = try run(testing.allocator, &store, &layouts, null);
    // Both `inner_sw` and `tag_sw` fold, the single-jump join `j_id` is inlined
    // and removed from `proc.join_points`, and `outer_sw` branch 1 directly
    // executes `ret_ok` returning `a`!
    try testing.expectEqual(@as(usize, 2), stats.folded_switches);
    try testing.expectEqual(@as(usize, 1), stats.inlined_single_joins);
    try testing.expectEqual(a, store.getCFStmt(ret_ok).ret.value);
    const outer_branches = store.getCFSwitchBranches(store.getCFStmt(outer_sw).switch_stmt.branches);
    try testing.expectEqual(ret_ok, GuardedList.at(outer_branches, 0).body);
    try testing.expectEqual(@as(u32, 0), store.getProcSpecImmediate(proc_id).join_points.len);

    _ = try Arc.insert(&store, &layouts, .{ .roots = &.{proc_id} });
}

test "ScopedGvn respects soundness barriers: mutable locals, trapping ops, guarded static_data, boxy descriptors, refcounted uniqueness" {
    // 1. Mutable local (`def_count >= 2`) must NOT be copy-propagated past overwrite.
    {
        var store = LirStore.init(testing.allocator);
        defer store.deinit();
        var layouts = try layout_mod.Store.init(testing.allocator, .u64);
        defer layouts.deinit();

        const x = try store.addLocal(.{ .layout_idx = .u64 });
        const snap = try store.addLocal(.{ .layout_idx = .u64 });
        const nine = try store.addLocal(.{ .layout_idx = .u64 });
        const ret_snap = try store.addCFStmt(.{ .ret = .{ .value = snap } }, .test_fixture);
        const overwrite = try store.addCFStmt(.{ .set_local = .{ .target = x, .value = nine, .mode = .replace_existing, .next = ret_snap } }, .test_fixture);
        const lit_nine = try store.addCFStmt(.{ .assign_literal = .{ .target = nine, .value = .{ .i64_literal = .{ .value = 9, .layout_idx = .u64 } }, .next = overwrite } }, .test_fixture);
        const copy_snap = try store.addCFStmt(.{ .assign_ref = .{ .target = snap, .op = LIR.RefOp.local(x), .next = lit_nine } }, .test_fixture);
        _ = try addProc(&store, &.{x}, &.{ x, snap, nine }, &.{}, copy_snap, .u64);

        _ = try run(testing.allocator, &store, &layouts, null);
        // `ret_snap` must STILL return `snap`, never the overwritten `x`!
        try testing.expectEqual(snap, store.getCFStmt(ret_snap).ret.value);
    }

    // 2. Crashing op (`num_negate_checked`), guarded `static_data`, and `.boxy`
    // `ProductShape.descriptors` are never deleted as dead code.
    {
        var store = LirStore.init(testing.allocator);
        defer store.deinit();
        var layouts = try layout_mod.Store.init(testing.allocator, .u64);
        defer layouts.deinit();
        var guarded = try std.DynamicBitSetUnmanaged.initEmpty(testing.allocator, 4);
        defer guarded.deinit(testing.allocator);
        guarded.set(1);

        const x = try store.addLocal(.{ .layout_idx = .i64 });
        const neg = try store.addLocal(.{ .layout_idx = .i64 });
        const sd = try store.addLocal(.{ .layout_idx = .u64 });
        const prod_desc = try store.addLocal(.{ .layout_idx = .u64 });
        const field_desc = try store.addLocal(.{ .layout_idx = .u64 });
        const shape = try store.addStmtRow(LIR.ProductShape, .{
            .layouts = try store.addU32Span(&.{@backingInt(layout_mod.Idx.u64)}),
            .slots = try store.addU32Span(&.{ 0, 0 }),
            .descriptors = try store.addLocalSpan(&.{field_desc}),
        });
        const prod = try store.addLocal(.{
            .layout_idx = .opaque_ptr,
            .dyn = .{ .desc = prod_desc, .storage = .frame },
            .product = shape,
        });

        const ret_x = try store.addCFStmt(.{ .ret = .{ .value = x } }, .test_fixture);
        const def_fdesc = try store.addCFStmt(.{ .assign_literal = .{
            .target = field_desc,
            .value = .{ .i64_literal = .{ .value = 7, .layout_idx = .u64 } },
            .next = ret_x,
        } }, .test_fixture);
        const load_sd = try store.addCFStmt(.{ .assign_literal = .{
            .target = sd,
            .value = .{ .static_data = .{ .id = @fromBackingInt(@as(u32, 1)) } },
            .next = def_fdesc,
        } }, .test_fixture);
        const neg_stmt = try store.addCFStmt(.{ .assign_low_level = .{
            .target = neg,
            .op = .num_negate_checked,
            .rc_effect = try store.addRcEffect(LIR.LowLevel.num_negate_checked.rcEffect()),
            .args = try store.addLocalSpan(&.{x}),
            .next = load_sd,
        } }, .test_fixture);
        const proc_id = try addProc(&store, &.{ x, prod_desc }, &.{ x, neg, sd, prod_desc, field_desc, prod }, &.{}, neg_stmt, .i64);

        const stats = try run(testing.allocator, &store, &layouts, &guarded);
        try testing.expectEqual(@as(usize, 0), stats.deleted_stmts);
        try testing.expectEqual(neg_stmt, store.getProcSpecImmediate(proc_id).body.get().?);
    }

    // 3. Two fresh refcounted `assign_list` allocations must NOT be GVN-merged
    // (preserves ARC static uniqueness).
    {
        var store = LirStore.init(testing.allocator);
        defer store.deinit();
        var layouts = try layout_mod.Store.init(testing.allocator, .u64);
        defer layouts.deinit();

        const list_u64 = try layouts.insertList(.u64);
        const pair_lists = try layouts.putCaptureStruct(&.{ list_u64, list_u64 });
        const l1 = try store.addLocal(.{ .layout_idx = list_u64 });
        const l2 = try store.addLocal(.{ .layout_idx = list_u64 });
        const out = try store.addLocal(.{ .layout_idx = pair_lists });

        const ret_out = try store.addCFStmt(.{ .ret = .{ .value = out } }, .test_fixture);
        const mk_out = try store.addCFStmt(.{ .assign_struct = .{ .target = out, .fields = try store.addLocalSpan(&.{ l1, l2 }), .next = ret_out } }, .test_fixture);
        const mk_l2 = try store.addCFStmt(.{ .assign_list = .{ .target = l2, .elems = LIR.LocalSpan.empty(), .next = mk_out } }, .test_fixture);
        const mk_l1 = try store.addCFStmt(.{ .assign_list = .{ .target = l1, .elems = LIR.LocalSpan.empty(), .next = mk_l2 } }, .test_fixture);
        _ = try addProc(&store, &.{}, &.{ l1, l2, out }, &.{}, mk_l1, pair_lists);

        const stats = try run(testing.allocator, &store, &layouts, null);
        try testing.expectEqual(@as(usize, 0), stats.gvn_hits);
        const fields = store.getLocalSpan(store.getCFStmt(mk_out).assign_struct.fields);
        try testing.expectEqual(l1, GuardedList.at(fields, 0));
        try testing.expectEqual(l2, GuardedList.at(fields, 1));
    }

    // 4. Sibling switch arms do NOT leak GVN/constant bindings across branches.
    {
        var store = LirStore.init(testing.allocator);
        defer store.deinit();
        var layouts = try layout_mod.Store.init(testing.allocator, .u64);
        defer layouts.deinit();

        const cond = try store.addLocal(.{ .layout_idx = .bool });
        const x = try store.addLocal(.{ .layout_idx = .u64 });
        const y = try store.addLocal(.{ .layout_idx = .u64 });
        const s1 = try store.addLocal(.{ .layout_idx = .u64 });
        const s2 = try store.addLocal(.{ .layout_idx = .u64 });

        const r1 = try store.addCFStmt(.{ .ret = .{ .value = s1 } }, .test_fixture);
        const add_arm1 = try store.addCFStmt(.{ .assign_low_level = .{
            .target = s1,
            .op = .num_int_add_wrap,
            .rc_effect = try store.addRcEffect(LIR.LowLevel.num_int_add_wrap.rcEffect()),
            .args = try store.addLocalSpan(&.{ x, y }),
            .next = r1,
        } }, .test_fixture);
        const r2 = try store.addCFStmt(.{ .ret = .{ .value = s2 } }, .test_fixture);
        const add_arm2 = try store.addCFStmt(.{ .assign_low_level = .{
            .target = s2,
            .op = .num_int_add_wrap,
            .rc_effect = try store.addRcEffect(LIR.LowLevel.num_int_add_wrap.rcEffect()),
            .args = try store.addLocalSpan(&.{ x, y }),
            .next = r2,
        } }, .test_fixture);
        const br = try store.addCFSwitchBranches(&.{.{ .value = 1, .body = add_arm1 }});
        const sw = try store.addCFStmt(.{ .switch_stmt = .{ .cond = cond, .branches = br, .default_branch = add_arm2 } }, .test_fixture);
        _ = try addProc(&store, &.{ cond, x, y }, &.{ cond, x, y, s1, s2 }, &.{}, sw, .u64);

        const stats = try run(testing.allocator, &store, &layouts, null);
        try testing.expectEqual(@as(usize, 0), stats.gvn_hits);
        try testing.expectEqual(s2, store.getCFStmt(r2).ret.value);
    }
}

test "ScopedGvn merges repeated scalar field reads but keeps repeated refcounted field reads separate" {
    var store = LirStore.init(testing.allocator);
    defer store.deinit();
    var layouts = try layout_mod.Store.init(testing.allocator, .u64);
    defer layouts.deinit();

    // `{ list, count }` read twice per field. ARC solves the two list reads'
    // ownership separately (one may borrow while the other takes the list
    // out of the dying record), so only the scalar reads merge.
    const list_u64 = try layouts.insertList(.u64);
    const model_layout = try layouts.putCaptureStruct(&.{ list_u64, .u64 });
    const out_layout = try layouts.putCaptureStruct(&.{ list_u64, list_u64, .u64, .u64 });
    const model = try store.addLocal(.{ .layout_idx = model_layout });
    const list1 = try store.addLocal(.{ .layout_idx = list_u64 });
    const count1 = try store.addLocal(.{ .layout_idx = .u64 });
    const list2 = try store.addLocal(.{ .layout_idx = list_u64 });
    const count2 = try store.addLocal(.{ .layout_idx = .u64 });
    const out = try store.addLocal(.{ .layout_idx = out_layout });

    const ret_out = try store.addCFStmt(.{ .ret = .{ .value = out } }, .test_fixture);
    const mk_out = try store.addCFStmt(.{ .assign_struct = .{ .target = out, .fields = try store.addLocalSpan(&.{ list1, list2, count1, count2 }), .next = ret_out } }, .test_fixture);
    const read_count2 = try store.addCFStmt(.{ .assign_ref = .{ .target = count2, .op = LIR.RefOp.field(model, 1), .next = mk_out } }, .test_fixture);
    const read_list2 = try store.addCFStmt(.{ .assign_ref = .{ .target = list2, .op = LIR.RefOp.field(model, 0), .next = read_count2 } }, .test_fixture);
    const read_count1 = try store.addCFStmt(.{ .assign_ref = .{ .target = count1, .op = LIR.RefOp.field(model, 1), .next = read_list2 } }, .test_fixture);
    const read_list1 = try store.addCFStmt(.{ .assign_ref = .{ .target = list1, .op = LIR.RefOp.field(model, 0), .next = read_count1 } }, .test_fixture);
    const proc_id = try addProc(&store, &.{model}, &.{ model, list1, count1, list2, count2, out }, &.{}, read_list1, out_layout);

    const stats = try run(testing.allocator, &store, &layouts, null);
    try testing.expectEqual(@as(usize, 1), stats.gvn_hits);
    const fields = store.getLocalSpan(store.getCFStmt(mk_out).assign_struct.fields);
    try testing.expectEqual(list1, GuardedList.at(fields, 0));
    try testing.expectEqual(list2, GuardedList.at(fields, 1));
    try testing.expectEqual(count1, GuardedList.at(fields, 2));
    try testing.expectEqual(count1, GuardedList.at(fields, 3));

    _ = try Arc.insert(&store, &layouts, .{ .roots = &.{proc_id} });
}

test "ScopedGvn keeps refcounted field reads on a struct that another field read keeps alive" {
    var store = LirStore.init(testing.allocator);
    defer store.deinit();
    var layouts = try layout_mod.Store.init(testing.allocator, .u64);
    defer layouts.deinit();

    // `s = { names, extra }` where `extra` is written twice, so its read stays
    // on `s` and `s` survives. Forwarding the `names` read to `names` would
    // leave `names` owned both by `s` and by the forwarded read, and ARC would
    // retain it before the consuming use. Both reads stay on `s`, where ARC can
    // take each field out of it.
    const list_u64 = try layouts.insertList(.u64);
    const pair_layout = try layouts.putCaptureStruct(&.{ list_u64, list_u64 });
    const names = try store.addLocal(.{ .layout_idx = list_u64 });
    const extra = try store.addLocal(.{ .layout_idx = list_u64 });
    const s = try store.addLocal(.{ .layout_idx = pair_layout });
    const names_read = try store.addLocal(.{ .layout_idx = list_u64 });
    const extra_read = try store.addLocal(.{ .layout_idx = list_u64 });
    const out = try store.addLocal(.{ .layout_idx = pair_layout });

    const ret_out = try store.addCFStmt(.{ .ret = .{ .value = out } }, .test_fixture);
    const mk_out = try store.addCFStmt(.{ .assign_struct = .{ .target = out, .fields = try store.addLocalSpan(&.{ names_read, extra_read }), .next = ret_out } }, .test_fixture);
    const read_extra = try store.addCFStmt(.{ .assign_ref = .{ .target = extra_read, .op = LIR.RefOp.field(s, 1), .next = mk_out } }, .test_fixture);
    const read_names = try store.addCFStmt(.{ .assign_ref = .{ .target = names_read, .op = LIR.RefOp.field(s, 0), .next = read_extra } }, .test_fixture);
    const mk_s = try store.addCFStmt(.{ .assign_struct = .{ .target = s, .fields = try store.addLocalSpan(&.{ names, extra }), .next = read_names } }, .test_fixture);
    const overwrite_extra = try store.addCFStmt(.{ .set_local = .{ .target = extra, .value = names, .mode = .replace_existing, .next = mk_s } }, .test_fixture);
    const proc_id = try addProc(&store, &.{ names, extra }, &.{ names, extra, s, names_read, extra_read, out }, &.{}, overwrite_extra, pair_layout);

    const stats = try run(testing.allocator, &store, &layouts, null);
    try testing.expectEqual(@as(usize, 0), stats.beta_reductions);
    try testing.expectEqual(LIR.RefOp.field(s, 0), store.getCFStmt(read_names).assign_ref.op);
    try testing.expectEqual(LIR.RefOp.field(s, 1), store.getCFStmt(read_extra).assign_ref.op);
    const fields = store.getLocalSpan(store.getCFStmt(mk_out).assign_struct.fields);
    try testing.expectEqual(names_read, GuardedList.at(fields, 0));
    try testing.expectEqual(extra_read, GuardedList.at(fields, 1));

    _ = try Arc.insert(&store, &layouts, .{ .roots = &.{proc_id} });
}

/// Builds `s = { names, count }; w = <s, held by a copy, tag or struct>; x =
/// s.names; <use of w>; ret { x, n }` and reports whether the read of
/// `s.names` still reads `s`.
fn keepsNamesReadBeside(holder: enum { whole, copied, read_back, dead_tag }) (Allocator.Error || error{TestUnexpectedResult})!bool {
    var store = LirStore.init(testing.allocator);
    defer store.deinit();
    var layouts = try layout_mod.Store.init(testing.allocator, .u64);
    defer layouts.deinit();

    const list_u64 = try layouts.insertList(.u64);
    const pair_layout = try layouts.putCaptureStruct(&.{ list_u64, .u64 });
    const outer_layout = try layouts.putCaptureStruct(&.{ pair_layout, .u64 });
    const tag_layout = try layouts.putTagUnion(&.{ pair_layout, .zst });
    const names = try store.addLocal(.{ .layout_idx = list_u64 });
    const count = try store.addLocal(.{ .layout_idx = .u64 });
    const s = try store.addLocal(.{ .layout_idx = pair_layout });
    const holder_local = try store.addLocal(.{ .layout_idx = switch (holder) {
        .whole, .copied => pair_layout,
        .read_back => outer_layout,
        .dead_tag => tag_layout,
    } });
    const passed = try store.addLocal(.{ .layout_idx = pair_layout });
    const x = try store.addLocal(.{ .layout_idx = list_u64 });
    const n = try store.addLocal(.{ .layout_idx = .u64 });
    const out = try store.addLocal(.{ .layout_idx = pair_layout });

    const helper_param = try store.addLocal(.{ .layout_idx = pair_layout });
    const helper_count = try store.addLocal(.{ .layout_idx = .u64 });
    const helper_ret = try store.addCFStmt(.{ .ret = .{ .value = helper_count } }, .test_fixture);
    const helper_read = try store.addCFStmt(.{ .assign_ref = .{ .target = helper_count, .op = LIR.RefOp.field(helper_param, 1), .next = helper_ret } }, .test_fixture);
    const helper = try addProc(&store, &.{helper_param}, &.{ helper_param, helper_count }, &.{}, helper_read, .u64);

    const ret_out = try store.addCFStmt(.{ .ret = .{ .value = out } }, .test_fixture);
    const mk_out = try store.addCFStmt(.{ .assign_struct = .{ .target = out, .fields = try store.addLocalSpan(&.{ x, n }), .next = ret_out } }, .test_fixture);
    const argument = switch (holder) {
        .whole => s,
        .copied => holder_local,
        .read_back => passed,
        .dead_tag => null,
    };
    const use = if (argument) |arg|
        try store.addCFStmt(.{ .assign_call = .{ .target = n, .proc = helper, .args = try store.addLocalSpan(&.{arg}), .next = mk_out } }, .test_fixture)
    else
        try store.addCFStmt(.{ .assign_ref = .{ .target = n, .op = LIR.RefOp.field(s, 1), .next = mk_out } }, .test_fixture);
    const read_names = try store.addCFStmt(.{ .assign_ref = .{ .target = x, .op = LIR.RefOp.field(s, 0), .next = use } }, .test_fixture);
    const hold = switch (holder) {
        .whole => read_names,
        .copied => try store.addCFStmt(.{ .assign_ref = .{ .target = holder_local, .op = LIR.RefOp.local(s), .next = read_names } }, .test_fixture),
        .read_back => blk: {
            const read_pair = try store.addCFStmt(.{ .assign_ref = .{ .target = passed, .op = LIR.RefOp.field(holder_local, 0), .next = read_names } }, .test_fixture);
            break :blk try store.addCFStmt(.{ .assign_struct = .{ .target = holder_local, .fields = try store.addLocalSpan(&.{ s, count }), .next = read_pair } }, .test_fixture);
        },
        .dead_tag => try store.addCFStmt(.{ .assign_tag = .{ .target = holder_local, .variant_index = 0, .discriminant = 0, .payload = s, .next = read_names } }, .test_fixture),
    };
    const mk_s = try store.addCFStmt(.{ .assign_struct = .{ .target = s, .fields = try store.addLocalSpan(&.{ names, count }), .next = hold } }, .test_fixture);
    const proc_id = try addProc(&store, &.{ names, count }, &.{ names, count, s, holder_local, passed, x, n, out }, &.{}, mk_s, pair_layout);

    _ = try run(testing.allocator, &store, &layouts, null);
    const first = GuardedList.at(store.getLocalSpan(store.getCFStmt(mk_out).assign_struct.fields), 0);
    try testing.expect(first == x or first == names);
    _ = try Arc.insert(&store, &layouts, .{ .roots = &.{proc_id} });
    return first == x;
}

test "ScopedGvn keeps refcounted field reads on a struct that is also passed whole" {
    try testing.expect(try keepsNamesReadBeside(.whole));
    try testing.expect(try keepsNamesReadBeside(.copied));
    try testing.expect(try keepsNamesReadBeside(.read_back));
}

test "ScopedGvn forwards refcounted fields out of a struct only a dead tag holds" {
    try testing.expect(!try keepsNamesReadBeside(.dead_tag));
}

test "ScopedGvn turns a field read into a local written twice into a copy of the field's local" {
    var store = LirStore.init(testing.allocator);
    defer store.deinit();
    var layouts = try layout_mod.Store.init(testing.allocator, .u64);
    defer layouts.deinit();

    // `s = { names, count }` with both fields SSA. `x` is written twice, so
    // its read of `s.names` cannot become an alias; it reads `names` instead,
    // so no read of `s` remains and `s` is deleted.
    const list_u64 = try layouts.insertList(.u64);
    const pair_layout = try layouts.putCaptureStruct(&.{ list_u64, .u64 });
    const names = try store.addLocal(.{ .layout_idx = list_u64 });
    const count = try store.addLocal(.{ .layout_idx = .u64 });
    const x = try store.addLocal(.{ .layout_idx = list_u64 });
    const s = try store.addLocal(.{ .layout_idx = pair_layout });

    const ret_x = try store.addCFStmt(.{ .ret = .{ .value = x } }, .test_fixture);
    const read_names = try store.addCFStmt(.{ .assign_ref = .{ .target = x, .op = LIR.RefOp.field(s, 0), .next = ret_x } }, .test_fixture);
    const mk_s = try store.addCFStmt(.{ .assign_struct = .{ .target = s, .fields = try store.addLocalSpan(&.{ names, count }), .next = read_names } }, .test_fixture);
    const proc_id = try addProc(&store, &.{ names, count, x }, &.{ names, count, x, s }, &.{}, mk_s, list_u64);

    const stats = try run(testing.allocator, &store, &layouts, null);
    try testing.expectEqual(@as(usize, 1), stats.beta_reductions);
    try testing.expectEqual(LIR.RefOp.local(names), store.getCFStmt(read_names).assign_ref.op);
    try testing.expectEqual(read_names, store.getProcSpecImmediate(proc_id).body.get().?);

    _ = try Arc.insert(&store, &layouts, .{ .roots = &.{proc_id} });
}

test "ScopedGvn collapses uniform multi-jump join params and passes ARC certify" {
    var store = LirStore.init(testing.allocator);
    defer store.deinit();
    var layouts = try layout_mod.Store.init(testing.allocator, .u64);
    defer layouts.deinit();

    const cond = try store.addLocal(.{ .layout_idx = .bool });
    const a = try store.addLocal(.{ .layout_idx = .u64 });
    const b = try store.addLocal(.{ .layout_idx = .u64 });
    const p_unif = try store.addLocal(.{ .layout_idx = .u64 });
    const p_var = try store.addLocal(.{ .layout_idx = .u64 });
    const sum = try store.addLocal(.{ .layout_idx = .u64 });
    const j_id: JoinPointId = @fromBackingInt(@as(u32, 1));

    const ret_sum = try store.addCFStmt(.{ .ret = .{ .value = sum } }, .test_fixture);
    const add_stmt = try store.addCFStmt(.{ .assign_low_level = .{
        .target = sum,
        .op = .num_int_add_wrap,
        .rc_effect = try store.addRcEffect(LIR.LowLevel.num_int_add_wrap.rcEffect()),
        .args = try store.addLocalSpan(&.{ p_unif, p_var }),
        .next = ret_sum,
    } }, .test_fixture);

    // Arm 1: p_unif := a, p_var := a, jump j
    const jmp1 = try store.addCFStmt(.{ .jump = .{ .target = j_id } }, .test_fixture);
    const s1_var = try store.addCFStmt(.{ .set_local = .{ .target = p_var, .value = a, .mode = .initialize_join_param, .next = jmp1 } }, .test_fixture);
    const s1_unif = try store.addCFStmt(.{ .set_local = .{ .target = p_unif, .value = a, .mode = .initialize_join_param, .next = s1_var } }, .test_fixture);

    // Arm 0: p_unif := a, p_var := b, jump j
    const jmp0 = try store.addCFStmt(.{ .jump = .{ .target = j_id } }, .test_fixture);
    const s0_var = try store.addCFStmt(.{ .set_local = .{ .target = p_var, .value = b, .mode = .initialize_join_param, .next = jmp0 } }, .test_fixture);
    const s0_unif = try store.addCFStmt(.{ .set_local = .{ .target = p_unif, .value = a, .mode = .initialize_join_param, .next = s0_var } }, .test_fixture);

    const br = try store.addCFSwitchBranches(&.{.{ .value = 1, .body = s1_unif }});
    const sw = try store.addCFStmt(.{ .switch_stmt = .{ .cond = cond, .branches = br, .default_branch = s0_unif } }, .test_fixture);
    const join_stmt = try store.addCFStmt(.{ .join = .{
        .id = j_id,
        .params = try store.addLocalSpan(&.{ p_unif, p_var }),
        .body = add_stmt,
        .remainder = sw,
    } }, .test_fixture);

    const proc_id = try addProc(
        &store,
        &.{ cond, a, b },
        &.{ cond, a, b, p_unif, p_var, sum },
        &.{.{ .id = j_id, .params = try store.addLocalSpan(&.{ p_unif, p_var }), .body = add_stmt }},
        join_stmt,
        .u64,
    );

    const stats = try run(testing.allocator, &store, &layouts, null);
    try testing.expectEqual(@as(usize, 1), stats.collapsed_join_params);
    try testing.expectEqual(@as(u32, 1), store.getCFStmt(join_stmt).join.params.len);
    const jps = store.getJoinPointSpan(store.getProcSpecImmediate(proc_id).join_points);
    try testing.expectEqual(@as(u32, 1), GuardedList.at(jps, 0).params.len);
    const add_args = store.getLocalSpan(store.getCFStmt(add_stmt).assign_low_level.args);
    try testing.expectEqual(a, GuardedList.at(add_args, 0));
    try testing.expectEqual(p_var, GuardedList.at(add_args, 1));

    _ = try Arc.insert(&store, &layouts, .{ .roots = &.{proc_id} });
}

test "ScopedGvn handles shared-parameter versioned loops without hanging or undominated substitution" {
    var store = LirStore.init(testing.allocator);
    defer store.deinit();
    var layouts = try layout_mod.Store.init(testing.allocator, .u64);
    defer layouts.deinit();

    // Models `BodyClone.cloneLoop` nested versioned joins J1(k) and J2(k)
    // sharing the exact same parameter LocalId `k`.
    const cond = try store.addLocal(.{ .layout_idx = .bool });
    const c_val = try store.addLocal(.{ .layout_idx = .u64 });
    const k = try store.addLocal(.{ .layout_idx = .u64 });
    const j1_id: JoinPointId = @fromBackingInt(@as(u32, 1));
    const j2_id: JoinPointId = @fromBackingInt(@as(u32, 2));

    const ret_k2 = try store.addCFStmt(.{ .ret = .{ .value = k } }, .test_fixture);
    const jmp_j2 = try store.addCFStmt(.{ .jump = .{ .target = j2_id } }, .test_fixture);
    const j2_stmt = try store.addCFStmt(.{ .join = .{
        .id = j2_id,
        .params = try store.addLocalSpan(&.{k}),
        .body = ret_k2,
        .remainder = jmp_j2,
    } }, .test_fixture);
    const ret_k1 = try store.addCFStmt(.{ .ret = .{ .value = k } }, .test_fixture);
    const j1_br = try store.addCFSwitchBranches(&.{.{ .value = 1, .body = j2_stmt }});
    const j1_body = try store.addCFStmt(.{ .switch_stmt = .{ .cond = cond, .branches = j1_br, .default_branch = ret_k1 } }, .test_fixture);

    const jmp_j1 = try store.addCFStmt(.{ .jump = .{ .target = j1_id } }, .test_fixture);
    const init_k = try store.addCFStmt(.{ .set_local = .{ .target = k, .value = c_val, .mode = .initialize_join_param, .next = jmp_j1 } }, .test_fixture);
    const j1_stmt = try store.addCFStmt(.{ .join = .{
        .id = j1_id,
        .params = try store.addLocalSpan(&.{k}),
        .body = j1_body,
        .remainder = init_k,
    } }, .test_fixture);

    const proc_id = try addProc(
        &store,
        &.{ cond, c_val },
        &.{ cond, c_val, k },
        &.{
            .{ .id = j1_id, .params = try store.addLocalSpan(&.{k}), .body = j1_body },
            .{ .id = j2_id, .params = try store.addLocalSpan(&.{k}), .body = ret_k2 },
        },
        j1_stmt,
        .u64,
    );

    const stats = try run(testing.allocator, &store, &layouts, null);
    try testing.expectEqual(@as(usize, 0), stats.collapsed_join_params);
    try testing.expectEqual(k, store.getCFStmt(ret_k1).ret.value);
    try testing.expectEqual(k, store.getCFStmt(ret_k2).ret.value);
    _ = try Arc.insert(&store, &layouts, .{ .roots = &.{proc_id} });
}

test "ScopedGvn removes dead joins from proc.join_points when switch folding drops a branch" {
    var store = LirStore.init(testing.allocator);
    defer store.deinit();
    var layouts = try layout_mod.Store.init(testing.allocator, .u64);
    defer layouts.deinit();

    const a = try store.addLocal(.{ .layout_idx = .u64 });
    const cond = try store.addLocal(.{ .layout_idx = .bool });
    const j_dead_id: JoinPointId = @fromBackingInt(@as(u32, 1));

    const live_ret = try store.addCFStmt(.{ .ret = .{ .value = a } }, .test_fixture);
    const dead_ret = try store.addCFStmt(.{ .ret = .{ .value = a } }, .test_fixture);
    const dead_jmp = try store.addCFStmt(.{ .jump = .{ .target = j_dead_id } }, .test_fixture);
    const dead_join = try store.addCFStmt(.{ .join = .{
        .id = j_dead_id,
        .params = LIR.LocalSpan.empty(),
        .body = dead_ret,
        .remainder = dead_jmp,
    } }, .test_fixture);

    const br = try store.addCFSwitchBranches(&.{.{ .value = 1, .body = live_ret }});
    const sw = try store.addCFStmt(.{ .switch_stmt = .{ .cond = cond, .branches = br, .default_branch = dead_join } }, .test_fixture);
    const lit_true = try store.addCFStmt(.{ .assign_literal = .{
        .target = cond,
        .value = .{ .i64_literal = .{ .value = 1, .layout_idx = .bool } },
        .next = sw,
    } }, .test_fixture);

    const proc_id = try addProc(
        &store,
        &.{a},
        &.{ a, cond },
        &.{.{ .id = j_dead_id, .params = LIR.LocalSpan.empty(), .body = dead_ret }},
        lit_true,
        .u64,
    );

    const stats = try run(testing.allocator, &store, &layouts, null);
    try testing.expectEqual(@as(usize, 1), stats.folded_switches);
    try testing.expectEqual(live_ret, store.getProcSpecImmediate(proc_id).body.get().?);
    try testing.expectEqual(@as(u32, 0), store.getProcSpecImmediate(proc_id).join_points.len);
    _ = try Arc.insert(&store, &layouts, .{ .roots = &.{proc_id} });
}

test "ScopedGvn rewrites tag_payload on struct-typed tag payload to field projection and passes ARC certify" {
    var store = LirStore.init(testing.allocator);
    defer store.deinit();
    var layouts = try layout_mod.Store.init(testing.allocator, .u64);
    defer layouts.deinit();

    const pair_layout = try layouts.putCaptureStruct(&.{ .u64, .u64 });
    const tu_layout = try layouts.putTagUnion(&.{ pair_layout, .u64 });

    const pair_arg = try store.addLocal(.{ .layout_idx = pair_layout });
    const tag_val = try store.addLocal(.{ .layout_idx = tu_layout });
    const f1 = try store.addLocal(.{ .layout_idx = .u64 });

    const ret_f1 = try store.addCFStmt(.{ .ret = .{ .value = f1 } }, .test_fixture);
    const read_p1 = try store.addCFStmt(.{ .assign_ref = .{
        .target = f1,
        .op = LIR.RefOp.tagPayload(tag_val, 1, 0, 0),
        .next = ret_f1,
    } }, .test_fixture);
    const mk_tag = try store.addCFStmt(.{ .assign_tag = .{
        .target = tag_val,
        .variant_index = 0,
        .discriminant = 0,
        .payload = pair_arg,
        .next = read_p1,
    } }, .test_fixture);

    const proc_id = try addProc(&store, &.{pair_arg}, &.{ pair_arg, tag_val, f1 }, &.{}, mk_tag, .u64);
    const stats = try run(testing.allocator, &store, &layouts, null);
    try testing.expectEqual(@as(usize, 1), stats.beta_reductions);
    // `mk_tag` becomes dead and is deleted; `read_p1` is rewritten to `.field(pair_arg, 1)`.
    try testing.expectEqual(read_p1, store.getProcSpecImmediate(proc_id).body.get().?);
    const op = store.getCFStmt(read_p1).assign_ref.op;
    try testing.expectEqual(LIR.RefOp.Kind.field, op.kind);
    try testing.expectEqual(pair_arg, op.source);
    try testing.expectEqual(@as(u32, 1), op.index);
    _ = try Arc.insert(&store, &layouts, .{ .roots = &.{proc_id} });
}

test "ScopedGvn switch edge cases: continuation, shared arm, Bool default negation, direct tag switch, signed i8" {
    // 1. `switch_stmt` with `continuation != null` must NOT fold.
    {
        var store = LirStore.init(testing.allocator);
        defer store.deinit();
        var layouts = try layout_mod.Store.init(testing.allocator, .u64);
        defer layouts.deinit();

        const a = try store.addLocal(.{ .layout_idx = .u64 });
        const cond = try store.addLocal(.{ .layout_idx = .bool });
        const r1 = try store.addCFStmt(.{ .ret = .{ .value = a } }, .test_fixture);
        const r2 = try store.addCFStmt(.{ .ret = .{ .value = a } }, .test_fixture);
        const cont = try store.addCFStmt(.{ .ret = .{ .value = a } }, .test_fixture);
        const br = try store.addCFSwitchBranches(&.{.{ .value = 1, .body = r1 }});
        const sw = try store.addCFStmt(.{ .switch_stmt = .{ .cond = cond, .branches = br, .default_branch = r2, .continuation = cont } }, .test_fixture);
        const lit = try store.addCFStmt(.{ .assign_literal = .{ .target = cond, .value = .{ .i64_literal = .{ .value = 1, .layout_idx = .bool } }, .next = sw } }, .test_fixture);
        _ = try addProc(&store, &.{a}, &.{ a, cond }, &.{}, lit, .u64);

        const stats = try run(testing.allocator, &store, &layouts, null);
        try testing.expectEqual(@as(usize, 0), stats.folded_switches);
    }

    // 2. Shared switch arm (`pred_count == 2`) must NOT receive branch-implied constant.
    {
        var store = LirStore.init(testing.allocator);
        defer store.deinit();
        var layouts = try layout_mod.Store.init(testing.allocator, .u64);
        defer layouts.deinit();

        const tag = try store.addLocal(.{ .layout_idx = .u64 });
        const a = try store.addLocal(.{ .layout_idx = .u64 });
        const b = try store.addLocal(.{ .layout_idx = .u64 });
        const r_a = try store.addCFStmt(.{ .ret = .{ .value = a } }, .test_fixture);
        const r_b = try store.addCFStmt(.{ .ret = .{ .value = b } }, .test_fixture);
        const inner_br = try store.addCFSwitchBranches(&.{.{ .value = 1, .body = r_a }});
        const inner_sw = try store.addCFStmt(.{ .switch_stmt = .{ .cond = tag, .branches = inner_br, .default_branch = r_b } }, .test_fixture);
        const outer_br = try store.addCFSwitchBranches(&.{
            .{ .value = 1, .body = inner_sw },
            .{ .value = 2, .body = inner_sw },
        });
        const outer_sw = try store.addCFStmt(.{ .switch_stmt = .{ .cond = tag, .branches = outer_br, .default_branch = r_b } }, .test_fixture);
        _ = try addProc(&store, &.{ tag, a, b }, &.{ tag, a, b }, &.{}, outer_sw, .u64);

        const stats = try run(testing.allocator, &store, &layouts, null);
        try testing.expectEqual(@as(usize, 0), stats.folded_switches);
    }

    // 3. Bool `default_branch` implies `cond == 0` when branch 0 matches `1`.
    {
        var store = LirStore.init(testing.allocator);
        defer store.deinit();
        var layouts = try layout_mod.Store.init(testing.allocator, .u64);
        defer layouts.deinit();

        const cond = try store.addLocal(.{ .layout_idx = .bool });
        const a = try store.addLocal(.{ .layout_idx = .u64 });
        const b = try store.addLocal(.{ .layout_idx = .u64 });
        const r_a = try store.addCFStmt(.{ .ret = .{ .value = a } }, .test_fixture);
        const r_b = try store.addCFStmt(.{ .ret = .{ .value = b } }, .test_fixture);
        const inner_br = try store.addCFSwitchBranches(&.{.{ .value = 0, .body = r_a }});
        const inner_sw = try store.addCFStmt(.{ .switch_stmt = .{ .cond = cond, .branches = inner_br, .default_branch = r_b } }, .test_fixture);
        const outer_br = try store.addCFSwitchBranches(&.{.{ .value = 1, .body = r_b }});
        const outer_sw = try store.addCFStmt(.{ .switch_stmt = .{ .cond = cond, .branches = outer_br, .default_branch = inner_sw } }, .test_fixture);
        _ = try addProc(&store, &.{ cond, a, b }, &.{ cond, a, b }, &.{}, outer_sw, .u64);

        const stats = try run(testing.allocator, &store, &layouts, null);
        try testing.expectEqual(@as(usize, 1), stats.folded_switches);
        try testing.expectEqual(r_a, store.getCFStmt(outer_sw).switch_stmt.default_branch);
    }

    // 4. Direct tag-union `switch_stmt` on `known_tag` AND negative `i8` (`-1 -> 255`) folding.
    {
        var store = LirStore.init(testing.allocator);
        defer store.deinit();
        var layouts = try layout_mod.Store.init(testing.allocator, .u64);
        defer layouts.deinit();

        const tu_layout = try layouts.putTagUnion(&.{ .u64, .u64 });
        const a = try store.addLocal(.{ .layout_idx = .u64 });
        const b = try store.addLocal(.{ .layout_idx = .u64 });
        const tag_val = try store.addLocal(.{ .layout_idx = tu_layout });
        const neg_one = try store.addLocal(.{ .layout_idx = .i8 });

        const r_a = try store.addCFStmt(.{ .ret = .{ .value = a } }, .test_fixture);
        const r_b = try store.addCFStmt(.{ .ret = .{ .value = b } }, .test_fixture);
        const i8_br = try store.addCFSwitchBranches(&.{.{ .value = 255, .body = r_a }});
        const i8_sw = try store.addCFStmt(.{ .switch_stmt = .{ .cond = neg_one, .branches = i8_br, .default_branch = r_b } }, .test_fixture);
        const lit_neg = try store.addCFStmt(.{ .assign_literal = .{
            .target = neg_one,
            .value = .{ .i64_literal = .{ .value = -1, .layout_idx = .i8 } },
            .next = i8_sw,
        } }, .test_fixture);

        const tag_br = try store.addCFSwitchBranches(&.{.{ .value = 1, .body = lit_neg }});
        const tag_sw = try store.addCFStmt(.{ .switch_stmt = .{ .cond = tag_val, .branches = tag_br, .default_branch = r_b } }, .test_fixture);
        const mk_tag = try store.addCFStmt(.{ .assign_tag = .{
            .target = tag_val,
            .variant_index = 1,
            .discriminant = 1,
            .payload = a,
            .next = tag_sw,
        } }, .test_fixture);

        const proc_id = try addProc(&store, &.{ a, b }, &.{ a, b, tag_val, neg_one }, &.{}, mk_tag, .u64);
        const stats = try run(testing.allocator, &store, &layouts, null);
        try testing.expectEqual(@as(usize, 2), stats.folded_switches);
        try testing.expectEqual(r_a, store.getProcSpecImmediate(proc_id).body.get().?);
    }
}

test "ScopedGvn respects F64 NaN equality, Dec total_non_dec, observesRefcount, and box_unbox barriers" {
    var store = LirStore.init(testing.allocator);
    defer store.deinit();
    var layouts = try layout_mod.Store.init(testing.allocator, .u64);
    defer layouts.deinit();

    const f = try store.addLocal(.{ .layout_idx = .f64 });
    const d = try store.addLocal(.{ .layout_idx = .dec });
    const list_p = try store.addLocal(.{ .layout_idx = .u64 });
    const box_p = try store.addLocal(.{ .layout_idx = .u64 });
    const a = try store.addLocal(.{ .layout_idx = .u64 });
    const b = try store.addLocal(.{ .layout_idx = .u64 });
    const feq = try store.addLocal(.{ .layout_idx = .bool });
    const dsqrt = try store.addLocal(.{ .layout_idx = .dec });
    const uniq1 = try store.addLocal(.{ .layout_idx = .bool });
    const uniq2 = try store.addLocal(.{ .layout_idx = .bool });
    const unbox1 = try store.addLocal(.{ .layout_idx = .u64 });
    const unbox2 = try store.addLocal(.{ .layout_idx = .u64 });
    const sum = try store.addLocal(.{ .layout_idx = .u64 });

    const r_sum = try store.addCFStmt(.{ .ret = .{ .value = sum } }, .test_fixture);
    const r_b = try store.addCFStmt(.{ .ret = .{ .value = b } }, .test_fixture);
    const sw_br = try store.addCFSwitchBranches(&.{.{ .value = 1, .body = r_sum }});
    const sw = try store.addCFStmt(.{ .switch_stmt = .{ .cond = feq, .branches = sw_br, .default_branch = r_b } }, .test_fixture);
    const add_unbox = try store.addCFStmt(.{ .assign_low_level = .{
        .target = sum,
        .op = .num_int_add_wrap,
        .rc_effect = try store.addRcEffect(LIR.LowLevel.num_int_add_wrap.rcEffect()),
        .args = try store.addLocalSpan(&.{ unbox1, unbox2 }),
        .next = sw,
    } }, .test_fixture);
    const ub2 = try store.addCFStmt(.{ .assign_low_level = .{
        .target = unbox2,
        .op = .box_unbox,
        .rc_effect = try store.addRcEffect(LIR.LowLevel.box_unbox.rcEffect()),
        .args = try store.addLocalSpan(&.{box_p}),
        .next = add_unbox,
    } }, .test_fixture);
    const ub1 = try store.addCFStmt(.{ .assign_low_level = .{
        .target = unbox1,
        .op = .box_unbox,
        .rc_effect = try store.addRcEffect(LIR.LowLevel.box_unbox.rcEffect()),
        .args = try store.addLocalSpan(&.{box_p}),
        .next = ub2,
    } }, .test_fixture);
    const uq2 = try store.addCFStmt(.{ .assign_low_level = .{
        .target = uniq2,
        .op = .list_owned_unique,
        .rc_effect = try store.addRcEffect(LIR.LowLevel.list_owned_unique.rcEffect()),
        .args = try store.addLocalSpan(&.{list_p}),
        .next = ub1,
    } }, .test_fixture);
    const uq1 = try store.addCFStmt(.{ .assign_low_level = .{
        .target = uniq1,
        .op = .list_owned_unique,
        .rc_effect = try store.addRcEffect(LIR.LowLevel.list_owned_unique.rcEffect()),
        .args = try store.addLocalSpan(&.{list_p}),
        .next = uq2,
    } }, .test_fixture);
    const dead_dec_sqrt = try store.addCFStmt(.{ .assign_low_level = .{
        .target = dsqrt,
        .op = .num_sqrt,
        .rc_effect = try store.addRcEffect(LIR.LowLevel.num_sqrt.rcEffect()),
        .args = try store.addLocalSpan(&.{d}),
        .next = uq1,
    } }, .test_fixture);
    // `f == f` on F64 must NOT fold to true (NaN != NaN).
    const f_eq_f = try store.addCFStmt(.{ .assign_low_level = .{
        .target = feq,
        .op = .num_is_eq,
        .rc_effect = try store.addRcEffect(LIR.LowLevel.num_is_eq.rcEffect()),
        .args = try store.addLocalSpan(&.{ f, f }),
        .next = dead_dec_sqrt,
    } }, .test_fixture);

    _ = try addProc(&store, &.{ f, d, list_p, box_p, a, b }, &.{ f, d, list_p, box_p, a, b, feq, dsqrt, uniq1, uniq2, unbox1, unbox2, sum }, &.{}, f_eq_f, .u64);
    const stats = try run(testing.allocator, &store, &layouts, null);
    try testing.expectEqual(@as(usize, 0), stats.folded_switches);
    try testing.expectEqual(@as(usize, 0), stats.gvn_hits);
    try testing.expectEqual(@as(usize, 0), stats.deleted_stmts);
}

test "ScopedGvn propagates allocation failures cleanly" {
    const TestFn = struct {
        fn runCheck(allocator: Allocator) Allocator.Error!void {
            var store = LirStore.init(allocator);
            defer store.deinit();
            var layouts = try layout_mod.Store.init(allocator, .u64);
            defer layouts.deinit();

            const a = try store.addLocal(.{ .layout_idx = .u64 });
            const b = try store.addLocal(.{ .layout_idx = .u64 });
            const c = try store.addLocal(.{ .layout_idx = .u64 });
            const s1 = try store.addLocal(.{ .layout_idx = .u64 });
            const s2 = try store.addLocal(.{ .layout_idx = .u64 });
            const ret_s = try store.addCFStmt(.{ .ret = .{ .value = s2 } }, .test_fixture);
            const add2 = try store.addCFStmt(.{ .assign_low_level = .{
                .target = s2,
                .op = .num_int_add_wrap,
                .rc_effect = try store.addRcEffect(LIR.LowLevel.num_int_add_wrap.rcEffect()),
                .args = try store.addLocalSpan(&.{ c, b }),
                .next = ret_s,
            } }, .test_fixture);
            const add1 = try store.addCFStmt(.{ .assign_low_level = .{
                .target = s1,
                .op = .num_int_add_wrap,
                .rc_effect = try store.addRcEffect(LIR.LowLevel.num_int_add_wrap.rcEffect()),
                .args = try store.addLocalSpan(&.{ a, b }),
                .next = add2,
            } }, .test_fixture);
            const copy_c = try store.addCFStmt(.{ .assign_ref = .{ .target = c, .op = LIR.RefOp.local(a), .next = add1 } }, .test_fixture);
            _ = try addProc(&store, &.{ a, b }, &.{ a, b, c, s1, s2 }, &.{}, copy_c, .u64);
            _ = try run(allocator, &store, &layouts, null);
        }
    };
    try testing.checkAllAllocationFailures(testing.allocator, TestFn.runCheck, .{});
}
