//! Splits struct-typed join parameters into one parameter per field.
//!
//! Match-arm and loop lowering shuttle multi-value state between joins inside
//! by-value wrapper structs: each jump builds a fresh struct, the join body
//! immediately reads the fields back out, and nothing else ever touches the
//! whole value. The wrapper costs a build, per-field reads, and—once ARC
//! runs—a retain on each refcounted field read paired with a release of the
//! wrapper, because the field read's lender dies at the jump.
//!
//! This pass runs after direct LIR lowering and before ARC insertion. For a
//! join parameter that is only ever read field-by-field and whose entries can
//! explicitly supply every field, it replaces the parameter with one parameter
//! per field. Each entry snapshots all replacement fields before writing any
//! parameter, so an old parameter that lends one replacement is not released
//! before the remaining replacements have been materialized. Single-use
//! literal builds are deleted or replaced, and field reads become local
//! aliases. Refcounted state then flows through pure alias chains that borrow
//! inference turns into moves, and the wrapper disappears entirely.
//!
//! A join's remainder (its run-once entry path) may enter the join without an
//! `initialize_join_param` write for a parameter—a plain tail-call
//! elimination loop header does this, entering with a bare jump because the
//! parameters are the proc's own argument locals. Such a parameter is still
//! scalarizable: its per-field parameters are seeded once on the remainder by
//! reading the incoming struct's fields. That read is sound only because the
//! sole write-less entry shape supplies the value through a proc argument, an
//! invariant the pass enforces.
//!
//! Every rewrite keeps each value read at the statement that read it. A join
//! parameter is written again on every edge into its join, so an alias of
//! it, or a deleted literal's operand that may be rewritten, is snapshotted
//! where it was read rather than read again at its uses: after a self tail
//! call copies one parameter aside to swap it with another, reading the
//! parameter again would see the other's value.
//!
//! A parameter can also be read whole, by a statement that names it as one
//! value. Such a read copies every field. When no field is reference counted,
//! a struct built from the field parameters is that same copy, so the
//! parameter splits and the read becomes the build. When one is, building
//! retains each field that is used again, and two cases split. In one, every
//! whole read is the last use of the value the parameter holds: the build
//! moves the fields. In the other, a loop hands its finished state on, to
//! calls after the loop or into the value it returns: the loop cannot be
//! entered again after any of the reads, so what they retain is retained once,
//! and every iteration saves its own.
//!
//! The pass iterates to a fixpoint so nested wrappers dissolve layer by
//! layer. Parameters with any other whole-value use or a shared initializer
//! keep their shape.

const std = @import("std");
const base = @import("base");
const collections = @import("collections");
const core = @import("lir_core");
const layout_mod = @import("layout");
const erased_owner = @import("erased_owner.zig");
const body_clone = @import("body_clone.zig");

const LIR = core.LIR;
const LirStore = core.LirStore;
const DynOps = core.DynOps;
const GuardedList = collections.GuardedList;
const Allocator = std.mem.Allocator;

pub const ScalarizeError = std.mem.Allocator.Error;

/// Internal aggregates can be scalarized under any procedure calling convention.
pub fn rewritableProcBody(store: *const LirStore, proc_id: LIR.LirProcSpecId) ?LIR.CFStmtId {
    return store.getProcSpecImmediate(proc_id).body.get();
}

/// Maximum scalarized field count per parameter; wider wrappers keep their
/// shape. This must comfortably exceed the loop-carried state of large
/// hand-written loops: a loop whose state struct stays unscalarized pays a
/// refcount round-trip per iteration on every refcounted field, and the
/// materialized struct holds a second reference to each of them across the
/// body's calls, turning every in-place list update into a copy.
const max_fields = 64;

/// Scalarizes eligible struct-typed join parameters across every proc in the
/// store, repeating until no parameter qualifies.
pub fn run(store: *LirStore, layouts: *const layout_mod.Store) ScalarizeError!void {
    return runMeasured(store, layouts, null);
}

const Metrics = struct {
    collected_statements: usize = 0,
    alias_edges: usize = 0,
    /// Statements visited to order a parameter's reads.
    followed_statements: usize = 0,
};

fn runMeasured(store: *LirStore, layouts: *const layout_mod.Store, metrics: ?*Metrics) ScalarizeError!void {
    var pass = Pass.init(store.allocator);
    defer pass.deinit();
    pass.attach(store, layouts, metrics);

    // Procs are independent (join parameters are proc-local), so each proc
    // converges on its own before moving on; a proc that changes nothing is
    // scanned exactly once instead of once per global round.
    for (0..store.procSpecCount()) |proc_index| {
        try pass.transformProc(@fromBackingInt(@intCast(@as(u32, @intCast(proc_index)))));
    }
}

/// Scalarize one procedure with task-local scratch; rewritten LIR stays in the store.
pub fn runProc(store: *LirStore, layouts: *const layout_mod.Store, proc_id: LIR.LirProcSpecId, scratch_allocator: Allocator) ScalarizeError!void {
    var lane = LaneScratch.init(scratch_allocator);
    defer lane.deinit();
    try runProcWithScratch(store, layouts, proc_id, &lane);
}

/// Analysis storage one executor lane retains across procedures; only empty
/// storage survives a procedure.
pub const LaneScratch = struct {
    pass: Pass,

    pub fn init(allocator: Allocator) LaneScratch {
        return .{ .pass = Pass.init(allocator) };
    }

    pub fn deinit(self: *LaneScratch) void {
        self.pass.deinit();
    }
};

/// Scalarize one procedure with lane-retained analysis storage.
pub fn runProcWithScratch(store: *LirStore, layouts: *const layout_mod.Store, proc_id: LIR.LirProcSpecId, lane: *LaneScratch) ScalarizeError!void {
    const pass = &lane.pass;
    pass.attach(store, layouts, null);
    defer pass.release();
    try pass.transformProc(proc_id);
}

/// Values noted per local during one collection walk, then frozen into one
/// shared buffer in which each local's values form a contiguous run in the
/// order they were noted. Membership is exact while noting; runs are
/// readable once frozen.
fn LocalRuns(comptime V: type) type {
    return struct {
        const Self = @This();
        const Run = struct { start: u32, len: u32 };
        const Pending = struct { local: LIR.LocalId, value: V };

        runs: collections.DenseMap(LIR.LocalId, Run),
        pending: std.ArrayList(Pending) = .empty,
        items: std.ArrayList(V) = .empty,

        fn init(allocator: Allocator) Self {
            return .{ .runs = collections.DenseMap(LIR.LocalId, Run).init(allocator) };
        }

        fn deinit(self: *Self) void {
            self.pending.deinit(self.runs.allocator);
            self.items.deinit(self.runs.allocator);
            self.runs.deinit();
        }

        fn clearRetainingCapacity(self: *Self) void {
            self.runs.clearRetainingCapacity();
            self.pending.clearRetainingCapacity();
            self.items.clearRetainingCapacity();
        }

        fn note(self: *Self, local: LIR.LocalId, value: V) ScalarizeError!void {
            // Run starts and lengths count pending values in a `u32`.
            if (std.math.cast(u32, self.pending.items.len + 1) == null) return error.OutOfMemory;
            try self.pending.ensureUnusedCapacity(self.runs.allocator, 1);
            const entry = try self.runs.getOrPut(local);
            if (!entry.found_existing) entry.value_ptr.* = .{ .start = 0, .len = 0 };
            entry.value_ptr.len += 1;
            self.pending.appendAssumeCapacity(.{ .local = local, .value = value });
        }

        fn contains(self: *const Self, local: LIR.LocalId) bool {
            return self.runs.contains(local);
        }

        /// Place every noted value in its local's run, keeping note order.
        fn freeze(self: *Self) ScalarizeError!void {
            var next: u32 = 0;
            var runs = self.runs.valueIterator();
            while (runs.next()) |span| {
                span.start = next;
                next += span.len;
                span.len = 0;
            }
            try self.items.resize(self.runs.allocator, next);
            for (self.pending.items) |pending| {
                const span = self.runs.getPtr(pending.local).?;
                self.items.items[span.start + span.len] = pending.value;
                span.len += 1;
            }
            self.pending.clearRetainingCapacity();
        }

        fn get(self: *const Self, local: LIR.LocalId) ?[]const V {
            const span = self.runs.get(local) orelse return null;
            return self.items.items[span.start..][0..span.len];
        }

        fn slice(self: *const Self, local: LIR.LocalId) []const V {
            return self.get(local) orelse &.{};
        }
    };
}

/// Use counts of a local defined by struct literals; the literals
/// themselves are `Pass.struct_sites`.
const StructBuild = struct {
    /// Uses other than being an `initialize_join_param` value.
    uses: u32,
    /// Uses as an `initialize_join_param` value; a wrapper temporary
    /// qualifies with exactly one.
    init_uses: u32,
    /// Whole-value uses: every use that is neither a field read, a
    /// transparent alias, nor an `initialize_join_param` value.
    whole_uses: u32 = 0,
    /// Whole-value uses as another struct literal's operand.
    operand_uses: u32 = 0,
};

/// A struct build whose every whole-value use was an operand of a build
/// eliminated this round. The eliminated build's field reads at those
/// operand positions now alias this build (`inherited`), so they are its
/// remaining uses alongside its own field reads.
const StructCascade = struct {
    local: LIR.LocalId,
    operand_uses: u32,
    inherited: std.ArrayList(LIR.CFStmtId),
};

/// A tag build that was the payload of a tag eliminated this round. The
/// eliminated tag's payload reads now alias it (`inherited`), so they are its
/// reads.
const TagCascade = struct {
    local: LIR.LocalId,
    payload_uses: u32,
    inherited: std.ArrayList(LIR.CFStmtId),
};

const BuildSite = struct {
    stmt: LIR.CFStmtId,
    fields: LIR.LocalSpan,
};

/// Use counts of a local defined by tag literals; the literals themselves
/// are `Pass.tag_sites`.
const TagBuild = struct {
    uses: u32,
    init_uses: u32,
    /// Whole-value uses: every use that is neither a tag read, a
    /// transparent alias, nor an `initialize_join_param` value.
    whole_uses: u32 = 0,
    /// Whole-value uses as another tag build's payload.
    payload_uses: u32 = 0,
};

const TagBuildSite = struct {
    stmt: LIR.CFStmtId,
    variant_index: u32,
    discriminant: u32,
    payload: collections.OptionalId(LIR.LocalId),
};

comptime {
    if (@sizeOf(usize) == 8) std.debug.assert(@sizeOf(TagBuildSite) == 16);
}

const AliasDef = struct {
    stmt: LIR.CFStmtId,
    source: LIR.LocalId,
    /// A local defined by more than one alias statement is never transparent.
    def_count: u32,
    next_sibling: collections.OptionalId(LIR.LocalId) = .none,
    root_state: enum { pending, active, complete } = .pending,
    /// Null for a transparent cycle, which cannot reach a constructor or a
    /// join parameter and therefore cannot authorize scalarizing either.
    root: collections.OptionalId(LIR.LocalId) = .none,
};

comptime {
    if (@sizeOf(usize) == 8) std.debug.assert(@sizeOf(AliasDef) == 24);
}

/// Compress the settled alias graph once per collection round. Every
/// transparent edge is followed once; an active node proves a cycle.
fn resolveTransparentRoots(
    allocator: Allocator,
    alias_defs: *collections.DenseMap(LIR.LocalId, AliasDef),
    transparent: *const collections.DenseMap(LIR.LocalId, void),
    metrics: ?*Metrics,
) ScalarizeError!void {
    var path = std.ArrayList(LIR.LocalId).empty;
    defer path.deinit(allocator);
    var aliases = alias_defs.iterator();
    while (aliases.next()) |entry| {
        const start = entry.key_ptr.*;
        if (!transparent.contains(start) or entry.value_ptr.root_state == .complete) continue;
        path.clearRetainingCapacity();
        var current = start;
        const root: ?LIR.LocalId = while (true) {
            if (!transparent.contains(current)) break current;
            const def = alias_defs.getPtr(current).?;
            switch (def.root_state) {
                .complete => break def.root.get(),
                .active => break null,
                .pending => {
                    if (metrics) |counts| counts.alias_edges += 1;
                    try path.append(allocator, current);
                    def.root_state = .active;
                    current = def.source;
                },
            }
        };
        for (path.items) |local| {
            const def = alias_defs.getPtr(local).?;
            def.root = .of(root);
            def.root_state = .complete;
        }
    }
}

/// Origin of a statement this pass produces for, or in place of, `anchor`.
fn scalarizeOrigin(anchor: LIR.StmtOrigin) LIR.StmtOrigin {
    var origin = anchor;
    origin.kind = .join_scalarize;
    return origin;
}

/// What leads to each statement of a procedure.
const Flow = struct {
    known: bool = false,
    edges: std.ArrayList(Edge) = .empty,
    /// The last edge into each statement. A jump leads to its join's body, and
    /// nothing else does: a join statement leads to its remainder.
    last_into: collections.DenseMap(LIR.CFStmtId, u32),
    /// The last jump to each join from inside its body, as an edge.
    last_repeat: collections.DenseMap(LIR.JoinPointId, u32),
    /// The first statement of each join's body.
    bodies: collections.DenseMap(LIR.JoinPointId, LIR.CFStmtId),

    /// One of a list of edges that share a target.
    const Edge = struct { source: LIR.CFStmtId, earlier: ?u32 };

    const Sources = struct {
        edges: []const Edge,
        at: ?u32,

        fn next(self: *Sources) ?LIR.CFStmtId {
            const edge = self.edges[self.at orelse return null];
            self.at = edge.earlier;
            return edge.source;
        }
    };

    fn init(allocator: Allocator) Flow {
        return .{
            .last_into = collections.DenseMap(LIR.CFStmtId, u32).init(allocator),
            .last_repeat = collections.DenseMap(LIR.JoinPointId, u32).init(allocator),
            .bodies = collections.DenseMap(LIR.JoinPointId, LIR.CFStmtId).init(allocator),
        };
    }

    fn deinit(self: *Flow, allocator: Allocator) void {
        self.edges.deinit(allocator);
        self.last_into.deinit();
        self.last_repeat.deinit();
        self.bodies.deinit();
    }

    fn clearRetainingCapacity(self: *Flow) void {
        self.known = false;
        self.edges.clearRetainingCapacity();
        self.last_into.clearRetainingCapacity();
        self.last_repeat.clearRetainingCapacity();
        self.bodies.clearRetainingCapacity();
    }

    fn into(self: *const Flow, stmt: LIR.CFStmtId) Sources {
        return .{ .edges = self.edges.items, .at = self.last_into.get(stmt) };
    }

    fn repeats(self: *const Flow, join: LIR.JoinPointId) Sources {
        return .{ .edges = self.edges.items, .at = self.last_repeat.get(join) };
    }

    /// Add an edge to the list `lists` holds for `target`.
    fn note(self: *Flow, allocator: Allocator, lists: anytype, target: anytype, source: LIR.CFStmtId) Allocator.Error!void {
        const entry = try lists.getOrPut(target);
        try self.edges.append(allocator, .{ .source = source, .earlier = if (entry.found_existing) entry.value_ptr.* else null });
        entry.value_ptr.* = @intCast(self.edges.items.len - 1);
    }

    /// Walk the procedure once, each join's body before its remainder. A jump
    /// lies in the scope of its join's declaration, so it is reached after
    /// the join, and while the body is open exactly when the body holds it.
    fn fill(self: *Flow, pass: *Pass, body: LIR.CFStmtId) Allocator.Error!void {
        const Step = union(enum) { visit: LIR.CFStmtId, close_body: LIR.JoinPointId };
        const allocator = pass.allocator;
        var open = collections.DenseMap(LIR.JoinPointId, void).init(allocator);
        defer open.deinit();
        var seen = collections.DenseMap(LIR.CFStmtId, void).init(allocator);
        defer seen.deinit();
        var work = std.ArrayList(Step).empty;
        defer work.deinit(allocator);
        var successors = std.ArrayList(LIR.CFStmtId).empty;
        defer successors.deinit(allocator);
        try work.append(allocator, .{ .visit = body });
        while (work.pop()) |step| {
            const stmt_id = switch (step) {
                .visit => |id| id,
                .close_body => |id| {
                    _ = open.remove(id);
                    continue;
                },
            };
            if ((try seen.getOrPut(stmt_id)).found_existing) continue;
            if (pass.metrics) |metrics| metrics.followed_statements += 1;
            const stmt = pass.store.getCFStmtImmediate(stmt_id);
            switch (stmt.*) {
                .join => |join| {
                    try self.bodies.put(join.id, join.body);
                    try open.put(join.id, {});
                    try self.note(allocator, &self.last_into, join.remainder, stmt_id);
                    try work.appendSlice(allocator, &.{ .{ .visit = join.remainder }, .{ .close_body = join.id }, .{ .visit = join.body } });
                },
                .jump => |jump| {
                    try self.note(allocator, &self.last_into, self.bodies.get(jump.target).?, stmt_id);
                    if (open.contains(jump.target)) try self.note(allocator, &self.last_repeat, jump.target, stmt_id);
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
                => {
                    successors.clearRetainingCapacity();
                    try body_clone.appendSuccessors(pass.store, &successors, stmt_id, allocator);
                    for (successors.items) |next| {
                        try self.note(allocator, &self.last_into, next, stmt_id);
                        try work.append(allocator, .{ .visit = next });
                    }
                },
            }
        }
        self.known = true;
    }
};

const Pass = struct {
    metrics: ?*Metrics,
    store: *LirStore,
    layouts: *const layout_mod.Store,
    allocator: Allocator,
    /// Locals with any use other than a field read.
    use_other: collections.DenseMap(LIR.LocalId, void),
    /// Field-read statements per source local.
    field_reads: LocalRuns(LIR.CFStmtId),
    /// `initialize_join_param` writes per target local.
    init_writes: LocalRuns(LIR.CFStmtId),
    /// Locals with any write other than an `initialize_join_param`, with the
    /// number of such writes.
    write_other: collections.DenseMap(LIR.LocalId, u32),
    /// Struct-literal defs per target local.
    struct_builds: collections.DenseMap(LIR.LocalId, StructBuild),
    /// Every struct-literal statement defining each local. A wrapper
    /// temporary qualifies with exactly one; a parameter built directly may
    /// have one per jump.
    struct_sites: LocalRuns(BuildSite),
    /// Tag payload/discriminant projections per source. Unlike a whole-value
    /// use, these remain transparent through `ref.local` chains.
    tag_reads: LocalRuns(LIR.CFStmtId),
    /// Literal tag constructors per target, used for exact scalar
    /// replacement.
    tag_builds: collections.DenseMap(LIR.LocalId, TagBuild),
    /// Every tag-literal statement defining each local.
    tag_sites: LocalRuns(TagBuildSite),
    /// Join-parameter initializers that forward a one-variant tag unchanged,
    /// keyed by their source. These are representation-transparent and are
    /// rewritten to forward the payload when the source parameter scalarizes.
    tag_forward_writes: LocalRuns(LIR.CFStmtId),
    /// Same-layout struct transfers between join parameters. They are broken
    /// by rebuilding from scalar fields while one side of a cycle scalarizes.
    struct_forward_writes: LocalRuns(LIR.CFStmtId),
    /// Whole-value reads of a struct join parameter through a `ref.local`
    /// alias, per parameter (`usedOnlyAfterLoop`).
    whole_reads: LocalRuns(LIR.CFStmtId),
    /// Direct `ref.local` assignments into a join parameter, per parameter.
    /// Lowering initializes a join parameter on some edges this way instead
    /// of with `set_local`; such a statement is an initializer that can seed
    /// per-field writes, exactly like a non-literal `set_local` initializer.
    alias_init_writes: LocalRuns(LIR.CFStmtId),
    /// Pure `ref.local` defs per target local. Lowered user code reads
    /// aggregates through such aliases, so the pass looks through them:
    /// an alias whose uses are all field reads (or further such aliases) is
    /// transparent, and its reads count as reads of the alias's source.
    alias_defs: collections.DenseMap(LIR.LocalId, AliasDef),
    /// How many join-parameter slots list each local. A join parameter can be
    /// written by a plain assignment on a jump edge, so an alias-shaped
    /// definition of one is an edge initializer, never a transparent alias.
    /// Lowering also shares one local across the parameter spans of nested
    /// joins; scalarizing such a local for one join would steal the shared
    /// initializers from the others, so only a local listed exactly once may
    /// scalarize.
    join_params: LocalRuns(LIR.CFStmtId),
    /// Aliases proved transparent this round.
    transparent: collections.DenseMap(LIR.LocalId, void),
    /// Explicit reverse alias dependencies; closure queries visit only members.
    alias_children: collections.DenseMap(LIR.LocalId, LIR.LocalId),
    /// Reusable worklist for alias propagation and closure traversal.
    alias_work: std.ArrayList(LIR.LocalId) = .empty,
    /// Deleted build statements mapped to their continuations, for edge
    /// patching.
    removed: collections.DenseMap(LIR.CFStmtId, LIR.CFStmtId),
    visited: collections.DenseMap(LIR.CFStmtId, void),
    stack: std.ArrayList(LIR.CFStmtId),
    /// Field-parameter locals created this round; they join the proc's
    /// frame locals so frame plans cover them.
    new_locals: std.ArrayList(LIR.LocalId) = .empty,
    /// Operand builds pending elimination behind a build eliminated this round.
    struct_cascade: std.ArrayList(StructCascade) = .empty,
    tag_cascade: std.ArrayList(TagCascade) = .empty,
    /// Statements that join rewrites committed this round mutate or delete,
    /// and the joins whose parameter spans they rewrite. A later rewrite
    /// planned against the same analysis commits only when it touches none
    /// of them; otherwise it waits for the next round's fresh analysis.
    round_claimed: collections.DenseMap(LIR.CFStmtId, void),
    /// Locals whose uses or definitions join rewrites committed this round
    /// change: each rewritten parameter, its transparent aliases, and the
    /// initializer values its writes seed field parameters from. A later
    /// rewrite whose own analysis names any of them waits for the next round.
    round_locals: collections.DenseMap(LIR.LocalId, void),
    /// Filled in when a rewrite first asks for it in a round (`flowOfRound`).
    flow: Flow,
    /// The first statement of the procedure this round rewrites.
    body: LIR.CFStmtId = undefined,

    /// Empty analysis storage; `attach` names the store a procedure is
    /// rewritten in.
    fn init(allocator: Allocator) Pass {
        return .{
            .metrics = null,
            .store = undefined,
            .layouts = undefined,
            .allocator = allocator,
            .use_other = collections.DenseMap(LIR.LocalId, void).init(allocator),
            .field_reads = LocalRuns(LIR.CFStmtId).init(allocator),
            .init_writes = LocalRuns(LIR.CFStmtId).init(allocator),
            .write_other = collections.DenseMap(LIR.LocalId, u32).init(allocator),
            .struct_builds = collections.DenseMap(LIR.LocalId, StructBuild).init(allocator),
            .struct_sites = LocalRuns(BuildSite).init(allocator),
            .tag_reads = LocalRuns(LIR.CFStmtId).init(allocator),
            .tag_builds = collections.DenseMap(LIR.LocalId, TagBuild).init(allocator),
            .tag_sites = LocalRuns(TagBuildSite).init(allocator),
            .tag_forward_writes = LocalRuns(LIR.CFStmtId).init(allocator),
            .struct_forward_writes = LocalRuns(LIR.CFStmtId).init(allocator),
            .whole_reads = LocalRuns(LIR.CFStmtId).init(allocator),
            .alias_init_writes = LocalRuns(LIR.CFStmtId).init(allocator),
            .alias_defs = collections.DenseMap(LIR.LocalId, AliasDef).init(allocator),
            .join_params = LocalRuns(LIR.CFStmtId).init(allocator),
            .transparent = collections.DenseMap(LIR.LocalId, void).init(allocator),
            .alias_children = collections.DenseMap(LIR.LocalId, LIR.LocalId).init(allocator),
            .removed = collections.DenseMap(LIR.CFStmtId, LIR.CFStmtId).init(allocator),
            .visited = collections.DenseMap(LIR.CFStmtId, void).init(allocator),
            .stack = .empty,
            .round_claimed = collections.DenseMap(LIR.CFStmtId, void).init(allocator),
            .round_locals = collections.DenseMap(LIR.LocalId, void).init(allocator),
            .flow = Flow.init(allocator),
        };
    }

    fn attach(self: *Pass, store: *LirStore, layouts: *const layout_mod.Store, metrics: ?*Metrics) void {
        self.store = store;
        self.layouts = layouts;
        self.metrics = metrics;
    }

    /// Empty every table for the next procedure, keeping capacity.
    fn release(self: *Pass) void {
        self.resetProc();
        for (self.struct_cascade.items) |*item| item.inherited.deinit(self.allocator);
        self.struct_cascade.clearRetainingCapacity();
        for (self.tag_cascade.items) |*item| item.inherited.deinit(self.allocator);
        self.tag_cascade.clearRetainingCapacity();
        self.store = undefined;
        self.layouts = undefined;
        self.metrics = null;
    }

    /// Every round that changes the procedure rewrites at least one
    /// parameter or build out of existence, so the rounds reach a fixed point.
    /// Field reads that become aliases change which allocation an owned
    /// erased call's closure resolves to, so a changed procedure's reuse
    /// sources are resolved again afterward.
    fn transformProc(self: *Pass, proc_id: LIR.LirProcSpecId) ScalarizeError!void {
        var changed = false;
        while (true) {
            const body = rewritableProcBody(self.store, proc_id) orelse break;
            if (!try self.scalarizeProc(proc_id, body)) break;
            changed = true;
        }
        if (changed) {
            var scratch = erased_owner.Scratch.init(self.allocator);
            defer scratch.deinit();
            try erased_owner.resolveProcReuseSources(&scratch, self.store, self.layouts, proc_id);
        }
    }

    fn deinit(self: *Pass) void {
        self.use_other.deinit();
        self.field_reads.deinit();
        self.init_writes.deinit();
        self.write_other.deinit();
        self.struct_builds.deinit();
        self.struct_sites.deinit();
        self.tag_reads.deinit();
        self.tag_builds.deinit();
        self.tag_sites.deinit();
        self.tag_forward_writes.deinit();
        self.struct_forward_writes.deinit();
        self.whole_reads.deinit();
        self.alias_init_writes.deinit();
        self.alias_defs.deinit();
        self.join_params.deinit();
        self.transparent.deinit();
        self.alias_children.deinit();
        self.alias_work.deinit(self.allocator);
        self.removed.deinit();
        self.visited.deinit();
        self.stack.deinit(self.allocator);
        self.round_claimed.deinit();
        self.round_locals.deinit();
        self.flow.deinit(self.allocator);
        self.new_locals.deinit(self.allocator);
        for (self.struct_cascade.items) |*item| item.inherited.deinit(self.allocator);
        self.struct_cascade.deinit(self.allocator);
        for (self.tag_cascade.items) |*item| item.inherited.deinit(self.allocator);
        self.tag_cascade.deinit(self.allocator);
    }

    fn resetProc(self: *Pass) void {
        self.use_other.clearRetainingCapacity();
        self.field_reads.clearRetainingCapacity();
        self.init_writes.clearRetainingCapacity();
        self.write_other.clearRetainingCapacity();
        self.struct_builds.clearRetainingCapacity();
        self.struct_sites.clearRetainingCapacity();
        self.tag_reads.clearRetainingCapacity();
        self.tag_builds.clearRetainingCapacity();
        self.tag_sites.clearRetainingCapacity();
        self.tag_forward_writes.clearRetainingCapacity();
        self.struct_forward_writes.clearRetainingCapacity();
        self.whole_reads.clearRetainingCapacity();
        self.alias_init_writes.clearRetainingCapacity();
        self.alias_defs.clearRetainingCapacity();
        self.join_params.clearRetainingCapacity();
        self.transparent.clearRetainingCapacity();
        self.alias_children.clearRetainingCapacity();
        self.alias_work.clearRetainingCapacity();
        self.removed.clearRetainingCapacity();
        self.visited.clearRetainingCapacity();
        self.stack.clearRetainingCapacity();
        self.round_claimed.clearRetainingCapacity();
        self.round_locals.clearRetainingCapacity();
        self.flow.clearRetainingCapacity();
        self.new_locals.clearRetainingCapacity();
    }

    fn noteUse(self: *Pass, local: LIR.LocalId) ScalarizeError!void {
        try self.use_other.put(local, {});
        if (self.struct_builds.getPtr(local)) |build| {
            build.uses += 1;
            build.whole_uses += 1;
        }
        if (self.tag_builds.getPtr(local)) |build| {
            build.uses += 1;
            build.whole_uses += 1;
        }
    }

    fn noteFieldRead(self: *Pass, source: LIR.LocalId, stmt: LIR.CFStmtId) ScalarizeError!void {
        try self.field_reads.note(source, stmt);
        if (self.struct_builds.getPtr(source)) |build| build.uses += 1;
    }

    fn noteTagRead(self: *Pass, source: LIR.LocalId, stmt: LIR.CFStmtId) ScalarizeError!void {
        try self.tag_reads.note(source, stmt);
        if (self.struct_builds.getPtr(source)) |build| build.uses += 1;
        if (self.tag_builds.getPtr(source)) |build| build.uses += 1;
    }

    fn noteTagForward(self: *Pass, source: LIR.LocalId, stmt: LIR.CFStmtId) ScalarizeError!void {
        try self.tag_forward_writes.note(source, stmt);
        if (self.tag_builds.getPtr(source)) |build| build.init_uses += 1;
    }

    fn noteStructForward(self: *Pass, source: LIR.LocalId, stmt: LIR.CFStmtId) ScalarizeError!void {
        try self.struct_forward_writes.note(source, stmt);
        if (self.struct_builds.getPtr(source)) |build| build.init_uses += 1;
    }

    /// Note that the alias defined by `stmt` uses `source` whole.
    fn noteAliasUse(self: *Pass, source: LIR.LocalId, target: LIR.LocalId, stmt: LIR.CFStmtId) ScalarizeError!void {
        if (!self.join_params.contains(source) or !self.isSameStruct(source, target)) return self.noteUse(source);
        try self.whole_reads.note(source, stmt);
        if (self.struct_builds.getPtr(source)) |build| {
            build.uses += 1;
            build.whole_uses += 1;
        }
    }

    fn isSameSingleVariantTag(self: *const Pass, lhs: LIR.LocalId, rhs: LIR.LocalId) bool {
        const lhs_payload = self.singleVariantPayloadLayout(lhs) orelse return false;
        const rhs_payload = self.singleVariantPayloadLayout(rhs) orelse return false;
        return lhs_payload == rhs_payload and self.store.getLocal(lhs).layout_idx == self.store.getLocal(rhs).layout_idx;
    }

    fn isSameStruct(self: *const Pass, lhs: LIR.LocalId, rhs: LIR.LocalId) bool {
        const lhs_data = self.store.getLocal(lhs);
        const rhs_data = self.store.getLocal(rhs);
        if (lhs_data.layout_idx != rhs_data.layout_idx) return false;
        return self.layouts.getLayout(lhs_data.layout_idx).tag == .struct_;
    }

    fn noteWrite(self: *Pass, target: LIR.LocalId) ScalarizeError!void {
        const entry = try self.write_other.getOrPut(target);
        entry.value_ptr.* = if (entry.found_existing) entry.value_ptr.* + 1 else 1;
    }

    fn noteStructBuild(self: *Pass, target: LIR.LocalId, stmt: LIR.CFStmtId, fields: LIR.LocalSpan) ScalarizeError!void {
        const entry = try self.struct_builds.getOrPut(target);
        if (!entry.found_existing) {
            entry.value_ptr.* = .{ .uses = 0, .init_uses = 0 };
        }
        try self.struct_sites.note(target, .{ .stmt = stmt, .fields = fields });
    }

    fn noteTagBuild(self: *Pass, target: LIR.LocalId, stmt: LIR.CFStmtId, assign: @FieldType(LIR.CFStmt, "assign_tag")) ScalarizeError!void {
        const entry = try self.tag_builds.getOrPut(target);
        if (!entry.found_existing) {
            entry.value_ptr.* = .{ .uses = 0, .init_uses = 0 };
        }
        try self.tag_sites.note(target, .{
            .stmt = stmt,
            .variant_index = assign.variant_index,
            .discriminant = assign.discriminant,
            .payload = .of(assign.payload),
        });
    }

    /// Decide which recorded aliases are transparent: a single-definition
    /// alias, not a join parameter, with no other writes, whose every use is a
    /// field read or another transparent alias. Everything else is an ordinary
    /// whole-value use of its source and is counted as one here, exactly as if
    /// collection had noted it directly. Demotion cascades: an opaque alias is
    /// a whole-value use of its source, which can demote the alias it was read
    /// through in turn.
    fn resolveAliases(self: *Pass) ScalarizeError!void {
        var it = self.alias_defs.iterator();
        while (it.next()) |entry| {
            const target = entry.key_ptr.*;
            const def = entry.value_ptr.*;
            if (def.def_count == 1 and
                !self.join_params.contains(target) and
                !self.write_other.contains(target) and
                !self.struct_builds.contains(target) and
                !self.tag_builds.contains(target) and
                !self.init_writes.contains(target))
            {
                try self.transparent.put(target, {});
                if (self.use_other.contains(target)) try self.alias_work.append(self.allocator, target);
            } else if (def.def_count == 1) {
                // Seed every initially opaque source before propagation, even
                // when its alias was excluded because of another definition.
                try self.noteAliasUse(def.source, target, def.stmt);
                try self.alias_work.append(self.allocator, def.source);
            }
        }
        // Each transparent alias can lose transparency once. Its source is
        // the only new dependency affected by that transition.
        while (self.alias_work.pop()) |target| {
            if (self.metrics) |metrics| metrics.alias_edges += 1;
            if (!self.transparent.remove(target)) continue;
            const def = self.alias_defs.get(target).?;
            try self.noteAliasUse(def.source, target, def.stmt);
            try self.alias_work.append(self.allocator, def.source);
        }
        try self.whole_reads.freeze();

        try resolveTransparentRoots(self.allocator, &self.alias_defs, &self.transparent, self.metrics);

        var settled = self.alias_defs.iterator();
        while (settled.next()) |entry| {
            const target = entry.key_ptr.*;
            if (!self.transparent.contains(target)) continue;
            const source = entry.value_ptr.source;
            entry.value_ptr.next_sibling = .of(self.alias_children.get(source));
            try self.alias_children.put(source, target);
            if (self.transparentRoot(source)) |root| {
                if (self.struct_builds.getPtr(root)) |build| build.uses += 1;
                if (self.tag_builds.getPtr(root)) |build| build.uses += 1;
            }
        }
    }

    fn transparentRoot(self: *const Pass, source: LIR.LocalId) ?LIR.LocalId {
        if (!self.transparent.contains(source)) return source;
        const def = self.alias_defs.get(source).?;
        std.debug.assert(def.root_state == .complete);
        return def.root.get();
    }

    /// The transparent aliases rooted at `param`, in dependency order, plus
    /// their field-read statements. Both are rewritten when the parameter
    /// scalarizes: the alias definitions become snapshots of the field
    /// parameters (see `AliasSnapshots`), and the reads become aliases of
    /// those snapshots.
    const AliasClosure = struct {
        locals: std.ArrayList(LIR.LocalId),
        stmts: std.ArrayList(LIR.CFStmtId),
        reads: std.ArrayList(LIR.CFStmtId),
        tag_reads: std.ArrayList(LIR.CFStmtId),
        tag_forwards: std.ArrayList(LIR.CFStmtId),
        struct_forwards: std.ArrayList(LIR.CFStmtId),

        fn deinit(closure: *AliasClosure, allocator: Allocator) void {
            closure.locals.deinit(allocator);
            closure.stmts.deinit(allocator);
            closure.reads.deinit(allocator);
            closure.tag_reads.deinit(allocator);
            closure.tag_forwards.deinit(allocator);
            closure.struct_forwards.deinit(allocator);
        }
    };

    fn aliasClosureOf(self: *Pass, param: LIR.LocalId) ScalarizeError!AliasClosure {
        var closure = AliasClosure{
            .locals = .empty,
            .stmts = .empty,
            .reads = .empty,
            .tag_reads = .empty,
            .tag_forwards = .empty,
            .struct_forwards = .empty,
        };
        errdefer closure.deinit(self.allocator);
        self.alias_work.clearRetainingCapacity();
        if (self.alias_children.get(param)) |child| try self.alias_work.append(self.allocator, child);
        while (self.alias_work.pop()) |target| {
            if (self.metrics) |metrics| metrics.alias_edges += 1;
            const def = self.alias_defs.get(target).?;
            try closure.locals.append(self.allocator, target);
            try closure.stmts.append(self.allocator, def.stmt);
            if (def.next_sibling.get()) |sibling| try self.alias_work.append(self.allocator, sibling);
            if (self.alias_children.get(target)) |child| try self.alias_work.append(self.allocator, child);
            if (self.field_reads.get(target)) |reads| {
                try closure.reads.appendSlice(self.allocator, reads);
            }
            if (self.tag_reads.get(target)) |reads| {
                try closure.tag_reads.appendSlice(self.allocator, reads);
            }
            if (self.tag_forward_writes.get(target)) |writes| {
                try closure.tag_forwards.appendSlice(self.allocator, writes);
            }
            if (self.struct_forward_writes.get(target)) |writes| {
                try closure.struct_forwards.appendSlice(self.allocator, writes);
            }
        }
        return closure;
    }

    fn scalarizeProc(self: *Pass, proc_id: LIR.LirProcSpecId, body: LIR.CFStmtId) ScalarizeError!bool {
        self.resetProc();
        self.body = body;
        try self.collect(body);
        inline for (.{ "field_reads", "init_writes", "tag_reads", "tag_forward_writes", "struct_forward_writes", "alias_init_writes", "join_params", "struct_sites", "tag_sites" }) |field| {
            try @field(self, field).freeze();
        }
        try self.resolveAliases();

        // Resolve proc-argument membership here, where the argument span is
        // freshly valid, and pass a plain bool into `tryScalarize`. The span is
        // a view into the store's local-id buffer, which `tryScalarize`
        // reallocates when it scalarizes, so it must not be read across that
        // call.
        const proc_args = try GuardedList.dupe(self.allocator, LIR.LocalId, self.store.getLocalSpan(self.store.getProcSpecImmediate(proc_id).args));
        defer self.allocator.free(proc_args);

        // Ordinary constructor candidates have disjoint definitions and
        // projections. A constructor used as another constructor's operand is
        // a whole-value use and cannot qualify in this analysis, so these
        // deletions can be committed together. Join rewrites change edge ABIs:
        // they are considered only against an analysis that no earlier
        // rewrite in the round invalidated (`round_claimed`), and never
        // alongside constructor deletions.
        var changed = false;

        // Eliminate ordinary constructor/projection temporaries before
        // considering join parameters. Case fusion exposes these when a tag
        // payload contains a wrapper struct: the wrapper has one literal
        // definition and is observed only through field projections, so its
        // operands can feed those projections directly without changing any
        // control-flow ABI.
        var tag_builds = self.tag_builds.iterator();
        while (tag_builds.next()) |entry| {
            if (try self.tryEliminateLocalTag(entry.key_ptr.*, entry.value_ptr.*)) {
                changed = true;
            }
        }

        var builds = self.struct_builds.iterator();
        while (builds.next()) |entry| {
            if (try self.tryEliminateLocalStruct(entry.key_ptr.*, entry.value_ptr.*)) {
                changed = true;
            }
        }

        if (!changed) {
            self.visited.clearRetainingCapacity();
            self.stack.clearRetainingCapacity();
            try self.stack.append(self.allocator, body);
            while (self.stack.pop()) |current| {
                if (self.visited.contains(current)) continue;
                try self.visited.put(current, {});
                const join_stmt = switch (self.store.getCFStmt(current)) {
                    .join => |j| j,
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
                    .jump,
                    .ret,
                    .crash,
                    => {
                        try body_clone.appendSuccessorsInOrder(self.store, &self.stack, current, self.allocator, .{ .switch_edges = .arms_first });
                        continue;
                    },
                };
                // A rewrite replaces the join's parameter span, so the join's
                // remaining parameters wait for the next round. The walk
                // continues from the join as it was before any rewrite.
                const params = self.store.getLocalSpan(join_stmt.params);
                for (0..params.len) |position| {
                    const param = GuardedList.at(params, position);
                    const param_is_proc_arg = std.mem.findScalar(LIR.LocalId, proc_args, param) != null;
                    if (try self.tryScalarizeTag(param_is_proc_arg, current, param)) {
                        changed = true;
                        break;
                    }
                    if (try self.tryScalarize(param_is_proc_arg, current, param)) {
                        changed = true;
                        break;
                    }
                }
                try self.stack.append(self.allocator, join_stmt.body);
                try self.stack.append(self.allocator, join_stmt.remainder);
            }
        }

        if (changed) {
            try self.patchRemovedEdges(proc_id);
            try self.extendFrameLocals(proc_id);
        }
        return changed;
    }

    fn tryEliminateLocalStruct(self: *Pass, local: LIR.LocalId, build: StructBuild) ScalarizeError!bool {
        if (!try self.eliminateStruct(local, build, 0, &.{})) return false;
        // Nested wrappers dissolve here rather than one layer per round: each
        // eliminated build hands its operand builds the reads that now alias
        // them.
        while (self.struct_cascade.pop()) |item| {
            var cascade = item;
            defer cascade.inherited.deinit(self.allocator);
            const operand_build = self.struct_builds.get(cascade.local).?;
            _ = try self.eliminateStruct(cascade.local, operand_build, cascade.operand_uses, cascade.inherited.items);
        }
        return true;
    }

    /// Whether `alias` (an eliminated build's field read, now `alias = ref.local
    /// source`) is a single-definition local observed only through field reads
    /// and transparent aliases, exactly as `resolveAliases` would have found it
    /// had the read been an alias when collected.
    fn inheritedAliasIsTransparent(self: *const Pass, alias: LIR.LocalId) bool {
        return (self.write_other.get(alias) orelse 0) == 1 and
            !self.use_other.contains(alias) and
            !self.join_params.contains(alias) and
            !self.init_writes.contains(alias) and
            !self.alias_defs.contains(alias) and
            !self.struct_builds.contains(alias) and
            !self.tag_builds.contains(alias) and
            !self.tag_reads.contains(alias) and
            !self.tag_forward_writes.contains(alias) and
            !self.struct_forward_writes.contains(alias);
    }

    /// Eliminates `local`'s single literal build when its only uses are field
    /// reads (direct, through transparent aliases, or through `inherited`
    /// aliases) plus `operand_uses` whole-value uses as operands of a build
    /// already eliminated this round.
    fn eliminateStruct(
        self: *Pass,
        local: LIR.LocalId,
        build: StructBuild,
        operand_uses: u32,
        inherited: []const LIR.CFStmtId,
    ) ScalarizeError!bool {
        if (self.join_params.contains(local) or self.write_other.contains(local) or self.alias_defs.contains(local)) return false;
        if (build.whole_uses != operand_uses or build.operand_uses != operand_uses or build.init_uses != 0) return false;
        const sites = self.struct_sites.slice(local);
        if (sites.len != 1) return false;
        const site = sites[0];
        const operands = self.store.getLocalSpan(site.fields);
        if (operands.len == 0 or operands.len > max_fields) return false;

        var closure = try self.aliasClosureOf(local);
        defer closure.deinit(self.allocator);
        for (inherited) |alias_stmt| {
            const alias = self.store.getCFStmtImmediate(alias_stmt).assign_ref.target;
            if (!self.inheritedAliasIsTransparent(alias)) return false;
            try closure.stmts.append(self.allocator, alias_stmt);
            if (self.field_reads.get(alias)) |reads| try closure.reads.appendSlice(self.allocator, reads);
            var alias_closure = try self.aliasClosureOf(alias);
            defer alias_closure.deinit(self.allocator);
            try closure.stmts.appendSlice(self.allocator, alias_closure.stmts.items);
            try closure.reads.appendSlice(self.allocator, alias_closure.reads.items);
            try closure.tag_reads.appendSlice(self.allocator, alias_closure.tag_reads.items);
            try closure.tag_forwards.appendSlice(self.allocator, alias_closure.tag_forwards.items);
            try closure.struct_forwards.appendSlice(self.allocator, alias_closure.struct_forwards.items);
        }
        const direct_tag_reads: []const LIR.CFStmtId = if (self.tag_reads.get(local)) |reads| reads else &.{};
        const direct_tag_forwards: []const LIR.CFStmtId = if (self.tag_forward_writes.get(local)) |writes| writes else &.{};
        const direct_struct_forwards: []const LIR.CFStmtId = if (self.struct_forward_writes.get(local)) |writes| writes else &.{};
        if (direct_tag_reads.len != 0 or closure.tag_reads.items.len != 0 or
            direct_tag_forwards.len != 0 or closure.tag_forwards.items.len != 0 or
            direct_struct_forwards.len != 0 or closure.struct_forwards.items.len != 0) return false;
        const direct_reads: []const LIR.CFStmtId = if (self.field_reads.get(local)) |reads| reads else &.{};
        if (direct_reads.len == 0 and closure.reads.items.len == 0) return false;
        for (direct_reads) |read_stmt| {
            if (self.store.getCFStmtImmediate(read_stmt).assign_ref.op.index >= operands.len) return false;
        }
        for (closure.reads.items) |read_stmt| {
            if (self.store.getCFStmtImmediate(read_stmt).assign_ref.op.index >= operands.len) return false;
        }

        // Group this build's reads by operand before rewriting them, so each
        // operand that is itself a build can inherit the reads that will alias
        // it.
        const cascade_start = self.struct_cascade.items.len;
        errdefer for (self.struct_cascade.items[cascade_start..]) |*item| item.inherited.deinit(self.allocator);
        errdefer self.struct_cascade.shrinkRetainingCapacity(cascade_start);
        for (0..operands.len) |position| {
            const operand = GuardedList.at(operands, position);
            // A rewritten operand is read through a snapshot, not directly.
            if (!self.struct_builds.contains(operand) or self.mayBeRewritten(operand)) continue;
            var seen_earlier = false;
            var occurrences: u32 = 0;
            for (0..operands.len) |other| {
                if (GuardedList.at(operands, other) != operand) continue;
                if (other < position) seen_earlier = true;
                occurrences += 1;
            }
            if (seen_earlier) continue;
            var item: StructCascade = .{ .local = operand, .operand_uses = occurrences, .inherited = .empty };
            errdefer item.inherited.deinit(self.allocator);
            for ([_][]const LIR.CFStmtId{ direct_reads, closure.reads.items }) |reads| for (reads) |read_stmt| {
                const field = self.store.getCFStmtImmediate(read_stmt).assign_ref.op.index;
                if (GuardedList.at(operands, field) == operand) try item.inherited.append(self.allocator, read_stmt);
            };
            try self.struct_cascade.append(self.allocator, item);
        }

        // The reads take the operands as the build read them.
        var values_buffer: [max_fields]LIR.LocalId = undefined;
        const values = values_buffer[0..operands.len];
        for (values, 0..) |*value, index| value.* = GuardedList.at(operands, index);
        try self.snapshotRewrittenOperands(site.stmt, self.store.getCFStmtImmediate(site.stmt).assign_struct.next, values);
        for (direct_reads) |read_stmt| {
            const read = self.store.getCFStmtPtr(read_stmt);
            read.assign_ref.op = .local(values[read.assign_ref.op.index]);
        }
        for (closure.reads.items) |read_stmt| {
            const read = self.store.getCFStmtPtr(read_stmt);
            read.assign_ref.op = .local(values[read.assign_ref.op.index]);
        }
        for (closure.stmts.items) |alias_stmt| {
            const alias = self.store.getCFStmtImmediate(alias_stmt).assign_ref;
            try self.removed.put(alias_stmt, alias.next);
        }
        return true;
    }

    fn singleVariantPayloadLayout(self: *const Pass, local: LIR.LocalId) ?layout_mod.Idx {
        const local_data = self.store.getLocal(local);
        const local_layout = self.layouts.getLayout(local_data.layout_idx);
        if (local_layout.tag != .tag_union) return null;
        const info = self.layouts.getTagUnionInfo(local_layout);
        if (info.variants.len != 1 or info.data.discriminant_size != 0) return null;
        return info.variants.get(0).payload_layout;
    }

    /// The one variant a tag local is known to hold.
    const HeldVariant = struct {
        variant_index: u32,
        discriminant: u32,
        payload_layout: layout_mod.Idx,

        /// The variant of a single-variant union with this payload.
        fn only(payload_layout: layout_mod.Idx) HeldVariant {
            return .{ .variant_index = 0, .discriminant = 0, .payload_layout = payload_layout };
        }
    };

    /// The variant `local`'s one build makes, when it is a tag union.
    fn builtVariant(self: *const Pass, local: LIR.LocalId, site: TagBuildSite) ?HeldVariant {
        const local_layout = self.layouts.getLayout(self.store.getLocal(local).layout_idx);
        if (local_layout.tag != .tag_union) return null;
        const variants = self.layouts.getTagUnionInfo(local_layout).variants;
        if (site.variant_index >= variants.len) return null;
        return .{
            .variant_index = site.variant_index,
            .discriminant = site.discriminant,
            .payload_layout = variants.get(site.variant_index).payload_layout,
        };
    }

    /// Whether the read's result is known from `held` and its payload.
    fn validVariantRead(self: *const Pass, stmt_id: LIR.CFStmtId, held: HeldVariant) bool {
        const stmt = self.store.getCFStmtImmediate(stmt_id);
        if (stmt.* != .assign_ref) return false;
        const op = stmt.assign_ref.op;
        if (op.kind == .discriminant) return true;
        if (op.kind == .tag_payload_struct) {
            return op.variant_index == held.variant_index and op.tag_discriminant == held.discriminant;
        }
        if (op.kind != .tag_payload) return false;
        const tag_payload = op;
        if (tag_payload.variant_index != held.variant_index or tag_payload.tag_discriminant != held.discriminant) return false;
        const payload = self.layouts.getLayout(held.payload_layout);
        if (payload.tag == .struct_) {
            const info = self.layouts.getStructInfo(payload);
            var field_count: usize = 0;
            for (0..info.fields.len) |index| {
                field_count = @max(field_count, @as(usize, info.fields.get(@intCast(index)).index) + 1);
            }
            return tag_payload.index < field_count;
        }
        return tag_payload.index == 0;
    }

    /// Replaces a read of a tag holding `held` with a direct read of `payload`.
    /// The replacement is a `join_scalarize` statement at the read's origin.
    fn rewriteVariantRead(self: *Pass, stmt_id: LIR.CFStmtId, payload: LIR.LocalId, held: HeldVariant) ScalarizeError!void {
        const assign = self.store.getCFStmtImmediate(stmt_id).assign_ref;
        const replacement: LIR.CFStmt = switch (assign.op.kind) {
            .discriminant => .{ .assign_literal = .{
                .target = assign.target,
                .value = .{ .i64_literal = .{
                    .value = held.discriminant,
                    .layout_idx = self.store.getLocal(assign.target).layout_idx,
                } },
                .next = assign.next,
            } },
            .tag_payload_struct => blk: {
                var updated = assign;
                updated.op = .local(payload);
                break :blk .{ .assign_ref = updated };
            },
            .tag_payload => blk: {
                var updated = assign;
                updated.op = if (self.layouts.getLayout(held.payload_layout).tag == .struct_)
                    LIR.RefOp.field(payload, assign.op.index)
                else
                    LIR.RefOp.local(payload);
                break :blk .{ .assign_ref = updated };
            },
            .local, .field, .list_reinterpret, .nominal => unreachable, // validVariantRead admitted only these reads
        };
        try self.store.replaceCFStmt(stmt_id, replacement, scalarizeOrigin(self.store.stmtOrigin(stmt_id)));
    }

    fn validateVariantReads(
        self: *const Pass,
        direct_reads: []const LIR.CFStmtId,
        closure_reads: []const LIR.CFStmtId,
        held: HeldVariant,
    ) bool {
        for (direct_reads) |stmt| if (!self.validVariantRead(stmt, held)) return false;
        for (closure_reads) |stmt| if (!self.validVariantRead(stmt, held)) return false;
        return true;
    }

    fn rewriteVariantReads(
        self: *Pass,
        direct_reads: []const LIR.CFStmtId,
        closure_reads: []const LIR.CFStmtId,
        payload: LIR.LocalId,
        held: HeldVariant,
    ) ScalarizeError!void {
        for (direct_reads) |stmt| try self.rewriteVariantRead(stmt, payload, held);
        for (closure_reads) |stmt| try self.rewriteVariantRead(stmt, payload, held);
    }

    fn removeAliasClosure(self: *Pass, closure: *const AliasClosure) ScalarizeError!void {
        for (closure.stmts.items) |alias_stmt| {
            const alias = self.store.getCFStmtImmediate(alias_stmt).assign_ref;
            try self.removed.put(alias_stmt, alias.next);
        }
    }

    /// Whether `local` can hold different values at different points of the
    /// procedure: a join parameter, which every entry edge writes, or a local
    /// with more than one defining statement. Reading such a local is only
    /// equivalent to reading it at another statement when no write of it can
    /// fall between the two, so the pass never moves a read of one.
    fn mayBeRewritten(self: *const Pass, local: LIR.LocalId) bool {
        if (self.join_params.contains(local)) return true;
        var defs: usize = self.write_other.get(local) orelse 0;
        if (self.alias_defs.get(local)) |def| defs += def.def_count;
        defs += self.struct_sites.slice(local).len + self.tag_sites.slice(local).len;
        return defs > 1;
    }

    /// Delete the constructor `stmt`, whose uses are about to read `values`
    /// (its operands) at other statements. Each operand that may be rewritten
    /// is instead snapshotted where the constructor read it: the constructor
    /// becomes `snapshot = ref.local operand` for each such operand, and its
    /// entries in `values` become the snapshots. Other operands hold one value
    /// everywhere and are read directly.
    fn snapshotRewrittenOperands(
        self: *Pass,
        stmt: LIR.CFStmtId,
        next_after: LIR.CFStmtId,
        values: []LIR.LocalId,
    ) ScalarizeError!void {
        var operands_buffer: [max_fields]LIR.LocalId = undefined;
        const operands = operands_buffer[0..values.len];
        @memcpy(operands, values);
        const first = for (operands, 0..) |operand, index| {
            if (self.mayBeRewritten(operand)) break index;
        } else {
            try self.removed.put(stmt, next_after);
            return;
        };
        const origin = scalarizeOrigin(self.store.stmtOrigin(stmt));
        var next = next_after;
        var index = operands.len;
        while (index > first) {
            index -= 1;
            const operand = operands[index];
            if (!self.mayBeRewritten(operand)) continue;
            // A repeated operand shares the snapshot of its first occurrence.
            if (std.mem.findScalar(LIR.LocalId, operands[0..index], operand) != null) continue;
            const snapshot = try self.store.addLocal(.{ .layout_idx = self.store.getLocal(operand).layout_idx });
            try self.new_locals.append(self.allocator, snapshot);
            for (operands[index..], values[index..]) |original, *value| {
                if (original == operand) value.* = snapshot;
            }
            const definition: LIR.CFStmt = .{ .assign_ref = .{
                .target = snapshot,
                .op = .local(operand),
                .next = next,
            } };
            if (index == first) {
                try self.store.replaceCFStmt(stmt, definition, origin);
            } else {
                next = try self.store.addCFStmt(definition, origin);
            }
        }
    }

    /// The transparent aliases of a join parameter being rewritten, grouped
    /// by the alias defined directly from the parameter that each descends
    /// from. A direct alias captured the parameter's value where it was
    /// defined, and a later write of the parameter does not change it, so its
    /// definition becomes snapshots of the replacement parameters rather than
    /// being deleted; aliases defined from it read those snapshots.
    const AliasSnapshots = struct {
        /// Each closure alias's group, by alias.
        group_of: collections.DenseMap(LIR.LocalId, u32),
        /// Each group's direct alias definition.
        stmts: std.ArrayList(LIR.CFStmtId) = .empty,
        /// Which replacement values each group's uses read, as a bit set over
        /// the replacement parameters.
        needed: std.ArrayList(u64) = .empty,
        /// `width` snapshot locals per group; only the needed ones are set.
        locals: std.ArrayList(LIR.LocalId) = .empty,
        width: usize,

        fn deinit(snapshots: *AliasSnapshots, allocator: Allocator) void {
            snapshots.group_of.deinit();
            snapshots.stmts.deinit(allocator);
            snapshots.needed.deinit(allocator);
            snapshots.locals.deinit(allocator);
        }

        fn group(snapshots: *const AliasSnapshots, alias: LIR.LocalId) u32 {
            return snapshots.group_of.get(alias) orelse
                base.invariant("scalarize joins invariant violated: local {d} is not an alias in the rewritten parameter's closure", .{@backingInt(alias)});
        }

        fn need(snapshots: *AliasSnapshots, alias: LIR.LocalId, bits: u64) void {
            snapshots.needed.items[snapshots.group(alias)] |= bits;
        }

        fn of(snapshots: *const AliasSnapshots, alias: LIR.LocalId) []const LIR.LocalId {
            return snapshots.locals.items[snapshots.group(alias) * snapshots.width ..][0..snapshots.width];
        }
    };

    /// Group `closure`'s aliases of `param` (see `AliasSnapshots`). The
    /// closure lists every alias after the alias it was defined from.
    fn aliasSnapshotGroups(
        self: *Pass,
        param: LIR.LocalId,
        closure: *const AliasClosure,
        width: usize,
    ) ScalarizeError!AliasSnapshots {
        var snapshots: AliasSnapshots = .{
            .group_of = collections.DenseMap(LIR.LocalId, u32).init(self.allocator),
            .width = width,
        };
        errdefer snapshots.deinit(self.allocator);
        for (closure.locals.items, closure.stmts.items) |alias, stmt| {
            const source = self.alias_defs.get(alias).?.source;
            const group: u32 = if (source == param) direct: {
                try snapshots.stmts.append(self.allocator, stmt);
                try snapshots.needed.append(self.allocator, 0);
                break :direct @intCast(snapshots.stmts.items.len - 1);
            } else snapshots.group(source);
            try snapshots.group_of.put(alias, group);
        }
        return snapshots;
    }

    /// Define each group's needed snapshots in place of its direct alias, as
    /// `snapshot_k = ref.local values[k]`, and delete every other alias
    /// definition in the closure.
    fn defineAliasSnapshots(
        self: *Pass,
        closure: *const AliasClosure,
        snapshots: *AliasSnapshots,
        values: []const LIR.LocalId,
    ) ScalarizeError!void {
        std.debug.assert(values.len == snapshots.width);
        try snapshots.locals.resize(self.allocator, snapshots.stmts.items.len * snapshots.width);
        for (snapshots.stmts.items, snapshots.needed.items, 0..) |stmt, needed, group| {
            const alias_next = self.store.getCFStmtImmediate(stmt).assign_ref.next;
            if (needed == 0) {
                try self.removed.put(stmt, alias_next);
                continue;
            }
            const origin = scalarizeOrigin(self.store.stmtOrigin(stmt));
            const first = @ctz(needed);
            var next = alias_next;
            var k = values.len;
            while (k > first) {
                k -= 1;
                if (needed & (@as(u64, 1) << @intCast(k)) == 0) continue;
                const snapshot = try self.store.addLocal(.{ .layout_idx = self.store.getLocal(values[k]).layout_idx });
                try self.new_locals.append(self.allocator, snapshot);
                snapshots.locals.items[group * snapshots.width + k] = snapshot;
                const definition: LIR.CFStmt = .{ .assign_ref = .{
                    .target = snapshot,
                    .op = .local(values[k]),
                    .next = next,
                } };
                if (k == first) {
                    try self.store.replaceCFStmt(stmt, definition, origin);
                } else {
                    next = try self.store.addCFStmt(definition, origin);
                }
            }
        }
        for (closure.locals.items, closure.stmts.items) |alias, stmt| {
            if (snapshots.stmts.items[snapshots.group(alias)] == stmt) continue;
            try self.removed.put(stmt, self.store.getCFStmtImmediate(stmt).assign_ref.next);
        }
    }

    /// The local a join-parameter forward copies from.
    fn forwardSource(self: *const Pass, stmt_id: LIR.CFStmtId) LIR.LocalId {
        const stmt = self.store.getCFStmtImmediate(stmt_id);
        if (stmt.* == .set_local) return stmt.set_local.value;
        if (stmt.* == .assign_ref) return stmt.assign_ref.op.source;
        base.invariant("scalarize joins invariant violated: forward {d} is a {s} statement, not set_local or assign_ref", .{ @backingInt(stmt_id), @tagName(stmt.*) });
    }

    /// Claim one statement for one mutation role. A scalarization plan is
    /// atomic only when every statement it will rewrite has exactly one role;
    /// otherwise the first rewrite would change the statement union tag or
    /// operands underneath the second.
    fn claimMutationSite(
        _: *Pass,
        claimed: *collections.DenseMap(LIR.CFStmtId, void),
        stmt: LIR.CFStmtId,
    ) ScalarizeError!bool {
        const entry = try claimed.getOrPut(stmt);
        return !entry.found_existing;
    }

    fn claimMutationSites(
        self: *Pass,
        claimed: *collections.DenseMap(LIR.CFStmtId, void),
        stmts: []const LIR.CFStmtId,
    ) ScalarizeError!bool {
        for (stmts) |stmt| if (!try self.claimMutationSite(claimed, stmt)) return false;
        return true;
    }

    /// Whether a join rewrite planned against this round's analysis touches
    /// a statement or join an earlier rewrite this round already committed to.
    fn conflictsWithRound(
        self: *Pass,
        claimed: *collections.DenseMap(LIR.CFStmtId, void),
        joins: []const LIR.CFStmtId,
        extra: []const LIR.CFStmtId,
    ) bool {
        var keys = claimed.keyIterator();
        while (keys.next()) |stmt| if (self.round_claimed.contains(stmt.*)) return true;
        for (joins) |stmt| if (self.round_claimed.contains(stmt)) return true;
        for (extra) |stmt| if (self.round_claimed.contains(stmt)) return true;
        return false;
    }

    fn commitRoundClaims(
        self: *Pass,
        claimed: *collections.DenseMap(LIR.CFStmtId, void),
        joins: []const LIR.CFStmtId,
        extra: []const LIR.CFStmtId,
        locals: []const LIR.LocalId,
    ) ScalarizeError!void {
        var keys = claimed.keyIterator();
        while (keys.next()) |stmt| try self.round_claimed.put(stmt.*, {});
        for (joins) |stmt| try self.round_claimed.put(stmt, {});
        for (extra) |stmt| try self.round_claimed.put(stmt, {});
        for (locals) |local| try self.round_locals.put(local, {});
    }

    /// Whether any of `lists` names a statement a rewrite committed earlier
    /// this round claimed. Such a statement may already be rewritten in
    /// place, so this round's analysis of it must not be read.
    fn anyRoundClaimed(self: *Pass, lists: []const []const LIR.CFStmtId) bool {
        for (lists) |stmts| {
            for (stmts) |stmt| if (self.round_claimed.contains(stmt)) return true;
        }
        return false;
    }

    fn anyRoundClaimedBuild(self: *Pass, sites: anytype) bool {
        for (sites) |site| if (self.round_claimed.contains(site.stmt)) return true;
        return false;
    }

    /// The locals whose uses a join-parameter rewrite changes: the parameter,
    /// its transparent aliases, and every initializer value its writes carry.
    fn rewriteLocals(
        self: *Pass,
        out: *std.ArrayList(LIR.LocalId),
        param: LIR.LocalId,
        closure: *const AliasClosure,
        writes: []const LIR.CFStmtId,
        alias_writes: []const LIR.CFStmtId,
    ) ScalarizeError!void {
        try out.append(self.allocator, param);
        try out.appendSlice(self.allocator, closure.locals.items);
        for (writes) |write_stmt| try out.append(self.allocator, self.store.getCFStmtImmediate(write_stmt).set_local.value);
        for (alias_writes) |write_stmt| try out.append(self.allocator, self.store.getCFStmtImmediate(write_stmt).assign_ref.op.source);
    }

    fn anyRoundLocal(self: *Pass, locals: []const LIR.LocalId) bool {
        for (locals) |local| if (self.round_locals.contains(local)) return true;
        return false;
    }

    fn tryEliminateLocalTag(self: *Pass, local: LIR.LocalId, build: TagBuild) ScalarizeError!bool {
        if (!try self.eliminateTag(local, build, 0, &.{})) return false;
        // Nested tags dissolve here rather than one layer per round: each
        // eliminated tag hands its payload build the reads that now alias it.
        while (self.tag_cascade.pop()) |item| {
            var cascade = item;
            defer cascade.inherited.deinit(self.allocator);
            const payload_build = self.tag_builds.get(cascade.local).?;
            _ = try self.eliminateTag(cascade.local, payload_build, cascade.payload_uses, cascade.inherited.items);
        }
        return true;
    }

    /// Whether `alias` (an eliminated tag's payload read, now `alias =
    /// ref.local payload`) is a single-definition local observed only through
    /// tag reads and transparent aliases, as `resolveAliases` would
    /// have found it had the read been an alias when collected.
    fn inheritedTagAliasIsTransparent(self: *const Pass, alias: LIR.LocalId) bool {
        return (self.write_other.get(alias) orelse 0) == 1 and
            !self.use_other.contains(alias) and
            !self.join_params.contains(alias) and
            !self.init_writes.contains(alias) and
            !self.alias_defs.contains(alias) and
            !self.struct_builds.contains(alias) and
            !self.tag_builds.contains(alias);
    }

    /// Eliminates `local`'s one tag build when its only uses are reads of the
    /// discriminant or of the payload of the variant it builds, direct,
    /// through transparent aliases, or through `inherited` aliases left by the
    /// tag it was the payload of, plus `payload_uses` whole-value uses as that
    /// tag's payload. A build a join parameter is initialized with is handed
    /// on whole, so it stays.
    fn eliminateTag(self: *Pass, local: LIR.LocalId, build: TagBuild, payload_uses: u32, inherited: []const LIR.CFStmtId) ScalarizeError!bool {
        const other_uses = self.use_other.contains(local) and
            !(payload_uses != 0 and build.whole_uses == payload_uses and build.payload_uses == payload_uses);
        if (self.join_params.contains(local) or self.write_other.contains(local) or other_uses or self.alias_defs.contains(local)) return false;
        if (build.init_uses != 0) return false;
        const sites = self.tag_sites.slice(local);
        if (sites.len != 1) return false;
        const site = sites[0];
        const held = self.builtVariant(local, site) orelse return false;
        if (self.removed.contains(site.stmt)) return false;
        const payload = site.payload.get() orelse return false;
        const assign = self.store.getCFStmtImmediate(site.stmt).assign_tag;
        if (self.store.getLocal(payload).layout_idx != held.payload_layout) return false;

        var closure = try self.aliasClosureOf(local);
        defer closure.deinit(self.allocator);
        for (inherited) |alias_stmt| {
            const alias = self.store.getCFStmtImmediate(alias_stmt).assign_ref.target;
            if (!self.inheritedTagAliasIsTransparent(alias)) return false;
            try closure.stmts.append(self.allocator, alias_stmt);
            if (self.field_reads.get(alias)) |reads| try closure.reads.appendSlice(self.allocator, reads);
            if (self.tag_reads.get(alias)) |reads| try closure.tag_reads.appendSlice(self.allocator, reads);
            if (self.tag_forward_writes.get(alias)) |writes| try closure.tag_forwards.appendSlice(self.allocator, writes);
            if (self.struct_forward_writes.get(alias)) |writes| try closure.struct_forwards.appendSlice(self.allocator, writes);
            var alias_closure = try self.aliasClosureOf(alias);
            defer alias_closure.deinit(self.allocator);
            try closure.stmts.appendSlice(self.allocator, alias_closure.stmts.items);
            try closure.reads.appendSlice(self.allocator, alias_closure.reads.items);
            try closure.tag_reads.appendSlice(self.allocator, alias_closure.tag_reads.items);
            try closure.tag_forwards.appendSlice(self.allocator, alias_closure.tag_forwards.items);
            try closure.struct_forwards.appendSlice(self.allocator, alias_closure.struct_forwards.items);
        }
        if (closure.struct_forwards.items.len != 0) return false;
        const direct_fields: []const LIR.CFStmtId = if (self.field_reads.get(local)) |reads| reads else &.{};
        if (direct_fields.len != 0 or closure.reads.items.len != 0) return false;
        const direct_forwards: []const LIR.CFStmtId = if (self.tag_forward_writes.get(local)) |writes| writes else &.{};
        if (direct_forwards.len != 0 or closure.tag_forwards.items.len != 0) return false;
        const direct_reads: []const LIR.CFStmtId = if (self.tag_reads.get(local)) |reads| reads else &.{};
        if (direct_reads.len == 0 and closure.tag_reads.items.len == 0) return false;
        if (!self.validateVariantReads(direct_reads, closure.tag_reads.items, held)) return false;

        // A payload that is itself a tag build inherits the payload
        // reads, which the rewrite below turns into aliases of it.
        // A rewritten payload is read through a snapshot, not directly.
        if (self.tag_builds.contains(payload) and !self.mayBeRewritten(payload)) {
            var item: TagCascade = .{ .local = payload, .payload_uses = 1, .inherited = .empty };
            errdefer item.inherited.deinit(self.allocator);
            for ([_][]const LIR.CFStmtId{ direct_reads, closure.tag_reads.items }) |reads| for (reads) |read_stmt| {
                switch (self.store.getCFStmtImmediate(read_stmt).assign_ref.op.kind) {
                    .tag_payload, .tag_payload_struct => try item.inherited.append(self.allocator, read_stmt),
                    .discriminant, .local, .field, .list_reinterpret, .nominal => {},
                }
            };
            try self.tag_cascade.append(self.allocator, item);
        }
        // The reads take the payload as the build read it.
        var value = [_]LIR.LocalId{payload};
        try self.snapshotRewrittenOperands(site.stmt, assign.next, &value);
        try self.rewriteVariantReads(direct_reads, closure.tag_reads.items, value[0], held);
        try self.removeAliasClosure(&closure);
        return true;
    }

    /// Adds the new field-parameter locals to the proc's frame locals so
    /// frame plans cover them.
    fn extendFrameLocals(self: *Pass, proc_id: LIR.LirProcSpecId) ScalarizeError!void {
        if (self.new_locals.items.len == 0) return;
        const proc = self.store.getProcSpecPtr(proc_id);
        var combined = std.ArrayList(LIR.LocalId).empty;
        defer combined.deinit(self.allocator);
        const frame_locals = self.store.getLocalSpan(proc.frame_locals);
        for (0..frame_locals.len) |index| try combined.append(self.allocator, GuardedList.at(frame_locals, index));
        try combined.appendSlice(self.allocator, self.new_locals.items);
        proc.frame_locals = try self.store.addLocalSpan(combined.items);
        if (self.store.procNeedsStackProbe(self.layouts, proc.*)) {
            proc.stack_probe = .required;
        }
    }

    /// `param_is_proc_arg` records whether this join parameter is also one of
    /// the proc's argument locals. Every jump that targets the join carries
    /// `initialize_join_param` writes for its parameters, which the rewrite
    /// below turns into per-field writes. The one entry that carries no such
    /// write is a plain-TCE loop header: it reuses the proc's own argument
    /// locals as the join parameters and enters with a bare jump, so the
    /// parameter's initial value arrives through the argument. That is the only
    /// shape in which a join parameter is also a proc argument, and it is
    /// exactly the shape whose field parameters must be seeded from the
    /// argument struct on entry. (Any future shape that entered a parameter
    /// without a write and without a seed would surface as an unbound local in
    /// the ARC borrow certifier, never as a silent miscompile.)
    fn tryScalarizeTag(
        self: *Pass,
        param_is_proc_arg: bool,
        join_stmt_id: LIR.CFStmtId,
        param: LIR.LocalId,
    ) ScalarizeError!bool {
        const payload_layout = self.singleVariantPayloadLayout(param) orelse return false;
        // A payload-less singleton is already a zero-sized value. Removing it
        // would change only the internal join ABI, with no generated-code win.
        if (self.layouts.getLayout(payload_layout).tag == .zst) return false;
        if (self.use_other.contains(param) or self.write_other.contains(param)) return false;

        const listing_joins: []const LIR.CFStmtId = if (self.join_params.get(param)) |list| list else &.{};
        if (listing_joins.len == 0) return false;
        if (param_is_proc_arg and listing_joins.len != 1) return false;
        if (self.anyRoundClaimed(&.{listing_joins})) return false;
        for (listing_joins) |listing_id| {
            const listing = self.store.getCFStmtImmediate(listing_id).join;
            const maybe_uninitialized = self.store.getLocalSpan(self.store.stmtRowOrDefault(listing.extra).maybe_uninitialized_params);
            for (0..GuardedList.borrowLen(maybe_uninitialized)) |index| {
                if (GuardedList.at(maybe_uninitialized, index) == param) return false;
            }
        }

        var closure = try self.aliasClosureOf(param);
        defer closure.deinit(self.allocator);
        const direct_fields: []const LIR.CFStmtId = if (self.field_reads.get(param)) |reads| reads else &.{};
        if (direct_fields.len != 0 or closure.reads.items.len != 0) return false;
        const direct_reads: []const LIR.CFStmtId = if (self.tag_reads.get(param)) |reads| reads else &.{};
        const direct_forwards: []const LIR.CFStmtId = if (self.tag_forward_writes.get(param)) |writes| writes else &.{};
        if (direct_reads.len == 0 and closure.tag_reads.items.len == 0 and
            direct_forwards.len == 0 and closure.tag_forwards.items.len == 0) return false;
        const writes: []const LIR.CFStmtId = if (self.init_writes.get(param)) |list| list else &.{};
        const alias_writes: []const LIR.CFStmtId = if (self.alias_init_writes.get(param)) |list| list else &.{};
        const direct_builds: []const TagBuildSite = self.tag_sites.slice(param);
        if (writes.len == 0 and alias_writes.len == 0 and direct_builds.len == 0) return false;
        if (self.anyRoundClaimed(&.{ direct_reads, closure.tag_reads.items, direct_forwards, closure.tag_forwards.items, closure.stmts.items, writes, alias_writes }) or
            self.anyRoundClaimedBuild(direct_builds)) return false;
        if (!self.validateVariantReads(direct_reads, closure.tag_reads.items, .only(payload_layout))) return false;

        for (writes) |write_stmt| {
            const write = self.store.getCFStmtImmediate(write_stmt).set_local;
            if (write.value == param or self.singleVariantPayloadLayout(write.value) != payload_layout) return false;
        }
        for (alias_writes) |write_stmt| {
            const write = self.store.getCFStmtImmediate(write_stmt).assign_ref;
            if (write.op.source == param or self.singleVariantPayloadLayout(write.op.source) != payload_layout) return false;
        }
        for (direct_builds) |site| {
            const payload = site.payload.get() orelse return false;
            if (site.variant_index != 0 or site.discriminant != 0) return false;
            if (self.store.getLocal(payload).layout_idx != payload_layout) return false;
        }

        var claimed = collections.DenseMap(LIR.CFStmtId, void).init(self.allocator);
        defer claimed.deinit();
        if (!try self.claimMutationSites(&claimed, direct_reads) or
            !try self.claimMutationSites(&claimed, closure.tag_reads.items) or
            !try self.claimMutationSites(&claimed, direct_forwards) or
            !try self.claimMutationSites(&claimed, closure.tag_forwards.items) or
            !try self.claimMutationSites(&claimed, closure.stmts.items) or
            !try self.claimMutationSites(&claimed, writes) or
            !try self.claimMutationSites(&claimed, alias_writes)) return false;
        for (direct_builds) |site| {
            if (!try self.claimMutationSite(&claimed, site.stmt)) return false;
        }
        const entry_join = [_]LIR.CFStmtId{join_stmt_id};
        var locals = std.ArrayList(LIR.LocalId).empty;
        defer locals.deinit(self.allocator);
        try self.rewriteLocals(&locals, param, &closure, writes, alias_writes);
        if (self.conflictsWithRound(&claimed, listing_joins, &entry_join) or self.anyRoundLocal(locals.items)) return false;
        try self.commitRoundClaims(&claimed, listing_joins, &entry_join, locals.items);

        const payload_param = try self.store.addLocal(.{ .layout_idx = payload_layout });
        try self.new_locals.append(self.allocator, payload_param);
        for (listing_joins) |listing_id| {
            const old_params = self.store.getLocalSpan(self.store.getCFStmtImmediate(listing_id).join.params);
            var new_params = std.ArrayList(LIR.LocalId).empty;
            defer new_params.deinit(self.allocator);
            for (0..GuardedList.borrowLen(old_params)) |index| {
                const old_param = GuardedList.at(old_params, index);
                try new_params.append(self.allocator, if (old_param == param) payload_param else old_param);
            }
            const new_param_span = try self.store.addLocalSpan(new_params.items);
            self.store.getCFStmtPtr(listing_id).join.params = new_param_span;
        }

        // A transparent alias captured the parameter where it was defined, and
        // the parameter is rewritten on every edge into its join, so the
        // alias's definition becomes a snapshot of the payload when its uses
        // read the payload.
        var snapshots = try self.aliasSnapshotGroups(param, &closure, 1);
        defer snapshots.deinit(self.allocator);
        for (closure.tag_reads.items) |read_stmt| {
            const read = self.store.getCFStmtImmediate(read_stmt).assign_ref;
            switch (read.op.kind) {
                .tag_payload, .tag_payload_struct => snapshots.need(read.op.source, 1),
                // A discriminant read becomes a literal.
                .discriminant => {},
                .local, .field, .list_reinterpret, .nominal => unreachable, // validVariantRead admitted only these reads
            }
        }
        for (closure.tag_forwards.items) |stmt| snapshots.need(self.forwardSource(stmt), 1);
        try self.defineAliasSnapshots(&closure, &snapshots, &.{payload_param});

        for (direct_reads) |stmt| try self.rewriteVariantRead(stmt, payload_param, .only(payload_layout));
        for (closure.tag_reads.items) |stmt| {
            const source = self.store.getCFStmtImmediate(stmt).assign_ref.op.source;
            const payload = switch (self.store.getCFStmtImmediate(stmt).assign_ref.op.kind) {
                .discriminant => payload_param,
                .tag_payload, .tag_payload_struct => snapshots.of(source)[0],
                .local, .field, .list_reinterpret, .nominal => unreachable, // validVariantRead admitted only these reads
            };
            try self.rewriteVariantRead(stmt, payload, .only(payload_layout));
        }
        for (direct_forwards) |stmt| try self.rewriteTagForward(stmt, payload_param, payload_layout);
        for (closure.tag_forwards.items) |stmt| try self.rewriteTagForward(stmt, snapshots.of(self.forwardSource(stmt))[0], payload_layout);

        for (writes) |write_stmt| {
            const write = self.store.getCFStmtImmediate(write_stmt).set_local;
            try self.seedTagWrite(write_stmt, write.value, write.next, payload_param, payload_layout);
        }
        for (alias_writes) |write_stmt| {
            const write = self.store.getCFStmtImmediate(write_stmt).assign_ref;
            try self.seedTagWrite(write_stmt, write.op.source, write.next, payload_param, payload_layout);
        }
        for (direct_builds) |site| {
            const assign = self.store.getCFStmtImmediate(site.stmt).assign_tag;
            try self.store.replaceCFStmt(site.stmt, .{ .set_local = .{
                .target = payload_param,
                .value = site.payload.get().?,
                .mode = .initialize_join_param,
                .next = assign.next,
            } }, scalarizeOrigin(self.store.stmtOrigin(site.stmt)));
        }
        if (param_is_proc_arg) {
            try self.seedTagProcArg(join_stmt_id, param, payload_param, payload_layout);
        }
        return true;
    }

    fn rewriteTagForward(
        self: *Pass,
        stmt_id: LIR.CFStmtId,
        payload: LIR.LocalId,
        payload_layout: layout_mod.Idx,
    ) ScalarizeError!void {
        const origin = scalarizeOrigin(self.store.stmtOrigin(stmt_id));
        const old = self.store.getCFStmt(stmt_id);
        const target: LIR.LocalId = if (old == .set_local)
            old.set_local.target
        else if (old == .assign_ref)
            old.assign_ref.target
        else
            base.invariant("scalarize joins invariant violated: tag forward {d} is a {s} statement, not set_local or assign_ref", .{ @backingInt(stmt_id), @tagName(old) });
        const next_after: LIR.CFStmtId = if (old == .set_local)
            old.set_local.next
        else if (old == .assign_ref)
            old.assign_ref.next
        else
            unreachable; // the target lookup above admits only set_local and assign_ref
        const target_layout = self.store.getLocal(target).layout_idx;
        const rebuilt = try self.store.addLocal(.{ .layout_idx = target_layout });
        try self.new_locals.append(self.allocator, rebuilt);
        const forward = if (old == .set_local)
            try self.store.addCFStmt(.{ .set_local = .{
                .target = target,
                .value = rebuilt,
                .mode = .initialize_join_param,
                .next = next_after,
            } }, origin)
        else if (old == .assign_ref)
            try self.store.addCFStmt(.{ .assign_ref = .{
                .target = target,
                .op = .local(rebuilt),
                .next = next_after,
            } }, origin)
        else
            unreachable; // the target lookup above admits only set_local and assign_ref
        try self.store.replaceCFStmt(stmt_id, .{ .assign_tag = .{
            .target = rebuilt,
            .variant_index = 0,
            .discriminant = 0,
            .payload = payload,
            .next = forward,
        } }, origin);
        std.debug.assert(self.store.getLocal(payload).layout_idx == payload_layout);
    }

    fn seedTagWrite(
        self: *Pass,
        stmt_id: LIR.CFStmtId,
        source: LIR.LocalId,
        next_after: LIR.CFStmtId,
        payload_param: LIR.LocalId,
        payload_layout: layout_mod.Idx,
    ) ScalarizeError!void {
        const origin = scalarizeOrigin(self.store.stmtOrigin(stmt_id));
        const tmp = try self.store.addLocal(.{ .layout_idx = payload_layout });
        try self.new_locals.append(self.allocator, tmp);
        const set_stmt = try self.store.addCFStmt(.{ .set_local = .{
            .target = payload_param,
            .value = tmp,
            .mode = .initialize_join_param,
            .next = next_after,
        } }, origin);
        try self.store.replaceCFStmt(stmt_id, .{ .assign_ref = .{
            .target = tmp,
            .op = .tagPayloadStruct(source, 0, 0),
            .next = set_stmt,
        } }, origin);
    }

    fn seedTagProcArg(
        self: *Pass,
        join_stmt_id: LIR.CFStmtId,
        arg_tag: LIR.LocalId,
        payload_param: LIR.LocalId,
        payload_layout: layout_mod.Idx,
    ) ScalarizeError!void {
        const origin = scalarizeOrigin(self.store.stmtOrigin(join_stmt_id));
        const tmp = try self.store.addLocal(.{ .layout_idx = payload_layout });
        try self.new_locals.append(self.allocator, tmp);
        const old_remainder = self.store.getCFStmtImmediate(join_stmt_id).join.remainder;
        const set_stmt = try self.store.addCFStmt(.{ .set_local = .{
            .target = payload_param,
            .value = tmp,
            .mode = .initialize_join_param,
            .next = old_remainder,
        } }, origin);
        const seeded_remainder = try self.store.addCFStmt(.{ .assign_ref = .{
            .target = tmp,
            .op = .tagPayloadStruct(arg_tag, 0, 0),
            .next = set_stmt,
        } }, origin);
        self.store.getCFStmtPtr(join_stmt_id).join.remainder = seeded_remainder;
    }

    fn tryScalarize(
        self: *Pass,
        param_is_proc_arg: bool,
        join_id: LIR.CFStmtId,
        param: LIR.LocalId,
    ) ScalarizeError!bool {
        const param_local = self.store.getLocal(param);
        const param_layout = self.layouts.getLayout(param_local.layout_idx);
        if (param_layout.tag != .struct_) return false;
        // A demand-shaped procedure reads nothing out of a value holding a
        // demand hole, so its fields must not become values of their own
        // (design.md "Specialization By Demand").
        if (self.layouts.layoutHoldsHole(param_local.layout_idx)) return false;

        const info = self.layouts.getStructInfo(param_layout);
        var field_count: usize = 0;
        for (0..info.fields.len) |i| {
            const field = info.fields.get(@intCast(i));
            field_count = @max(field_count, @as(usize, field.index) + 1);
        }
        if (field_count == 0 or field_count > max_fields) return false;

        // The parameter must be touched only by field reads (directly or
        // through transparent aliases), direct struct-literal builds, and
        // `initialize_join_param` writes.
        if (self.use_other.contains(param)) return false;
        if (self.write_other.contains(param)) return false;
        // Every join listing this parameter is rewritten in the same round,
        // sharing one set of field parameters exactly as they shared the
        // struct parameter. The write-less proc-entry seed reads the argument
        // struct in a specific join's remainder, so that shape keeps the
        // single-join requirement.
        const listing_joins: []const LIR.CFStmtId = if (self.join_params.get(param)) |list| list else &.{};
        if (listing_joins.len == 0) return false;
        if (param_is_proc_arg and listing_joins.len != 1) return false;
        if (self.anyRoundClaimed(&.{listing_joins})) return false;
        // A conditionally initialized parameter's metadata names the whole
        // local; splitting it is not modeled.
        for (listing_joins) |listing_id| {
            const listing = self.store.getCFStmtImmediate(listing_id).join;
            const maybe_uninitialized = self.store.getLocalSpan(self.store.stmtRowOrDefault(listing.extra).maybe_uninitialized_params);
            for (0..GuardedList.borrowLen(maybe_uninitialized)) |i| {
                if (GuardedList.at(maybe_uninitialized, i) == param) return false;
            }
        }
        var closure = try self.aliasClosureOf(param);
        defer closure.deinit(self.allocator);
        const direct_tag_reads: []const LIR.CFStmtId = if (self.tag_reads.get(param)) |list| list else &.{};
        const direct_tag_forwards: []const LIR.CFStmtId = if (self.tag_forward_writes.get(param)) |writes| writes else &.{};
        if (direct_tag_reads.len != 0 or closure.tag_reads.items.len != 0 or
            direct_tag_forwards.len != 0 or closure.tag_forwards.items.len != 0) return false;
        const empty_reads: []const LIR.CFStmtId = &.{};
        const direct_reads: []const LIR.CFStmtId = if (self.field_reads.get(param)) |list| list else empty_reads;
        const direct_forwards: []const LIR.CFStmtId = if (self.struct_forward_writes.get(param)) |writes| writes else &.{};
        // A parameter that is only handed on whole gains nothing from its own
        // fields. Splitting the parameter it is handed to makes the transfer a
        // read of each field, and the next round then finds those reads here.
        if (direct_reads.len == 0 and closure.reads.items.len == 0) return false;
        const empty_writes: []const LIR.CFStmtId = &.{};
        const writes: []const LIR.CFStmtId = if (self.init_writes.get(param)) |list| list else empty_writes;
        const alias_writes: []const LIR.CFStmtId = if (self.alias_init_writes.get(param)) |list| list else empty_writes;
        const empty_builds: []const BuildSite = &.{};
        const direct_builds: []const BuildSite = self.struct_sites.get(param) orelse empty_builds;
        if (writes.len == 0 and alias_writes.len == 0 and direct_builds.len == 0) return false;
        const whole_reads = self.whole_reads.slice(param);
        if (self.anyRoundClaimed(&.{ direct_reads, closure.reads.items, closure.stmts.items, whole_reads, direct_forwards, closure.struct_forwards.items, writes, alias_writes }) or
            self.anyRoundClaimedBuild(direct_builds)) return false;

        // A directly-built parameter's literals each become per-field
        // writes in place.
        for (direct_builds) |site| {
            if (self.store.getLocalSpan(site.fields).len != field_count) return false;
        }

        // A copied-in initializer that is a single-def, single-use struct
        // literal splats its operands onto the field parameters; any other
        // initializer value is seeded by reading its fields at the write.
        for (writes) |write_stmt| {
            const write = self.store.getCFStmtImmediate(write_stmt).set_local;
            if (write.value == param) return false;
            const build = self.struct_builds.get(write.value) orelse continue;
            const sites = self.struct_sites.slice(write.value);
            if (sites.len != 1 or build.uses != 0 or build.init_uses != 1) continue;
            if (self.write_other.contains(write.value)) continue;
            if (self.join_params.contains(write.value)) continue;
            if (self.store.getLocalSpan(sites[0].fields).len != field_count) return false;
        }
        for (direct_reads) |read_stmt| {
            const read = self.store.getCFStmtImmediate(read_stmt).assign_ref;
            if (read.op.index >= field_count) return false;
        }
        for (closure.reads.items) |read_stmt| {
            const read = self.store.getCFStmtImmediate(read_stmt).assign_ref;
            if (read.op.index >= field_count) return false;
        }

        if (whole_reads.len != 0 and self.layouts.layoutContainsRefcounted(param_layout) and
            !try self.usedOnlyAfterLoop(listing_joins, whole_reads) and
            !try self.lastUses(listing_joins, whole_reads, &.{ direct_reads, closure.reads.items, closure.stmts.items, whole_reads, direct_forwards, closure.struct_forwards.items })) return false;

        var claimed = collections.DenseMap(LIR.CFStmtId, void).init(self.allocator);
        defer claimed.deinit();
        if (!try self.claimMutationSites(&claimed, direct_reads) or
            !try self.claimMutationSites(&claimed, closure.reads.items) or
            !try self.claimMutationSites(&claimed, closure.stmts.items) or
            !try self.claimMutationSites(&claimed, whole_reads) or
            !try self.claimMutationSites(&claimed, direct_forwards) or
            !try self.claimMutationSites(&claimed, closure.struct_forwards.items) or
            !try self.claimMutationSites(&claimed, writes) or
            !try self.claimMutationSites(&claimed, alias_writes)) return false;
        for (direct_builds) |site| {
            if (!try self.claimMutationSite(&claimed, site.stmt)) return false;
        }
        // The qualifying initializer builds the rewrite deletes, and the
        // entry join whose remainder a proc-argument seed extends.
        var extra = std.ArrayList(LIR.CFStmtId).empty;
        defer extra.deinit(self.allocator);
        try extra.append(self.allocator, join_id);
        for (writes) |write_stmt| {
            const write = self.store.getCFStmtImmediate(write_stmt).set_local;
            const build = self.struct_builds.get(write.value) orelse continue;
            const sites = self.struct_sites.slice(write.value);
            if (sites.len != 1 or build.uses != 0 or build.init_uses != 1) continue;
            if (self.write_other.contains(write.value)) continue;
            if (self.join_params.contains(write.value)) continue;
            try extra.append(self.allocator, sites[0].stmt);
        }
        var locals = std.ArrayList(LIR.LocalId).empty;
        defer locals.deinit(self.allocator);
        try self.rewriteLocals(&locals, param, &closure, writes, alias_writes);
        for (whole_reads) |stmt| try locals.append(self.allocator, self.store.getCFStmtImmediate(stmt).assign_ref.target);
        if (self.conflictsWithRound(&claimed, listing_joins, extra.items) or self.anyRoundLocal(locals.items)) return false;
        try self.commitRoundClaims(&claimed, listing_joins, extra.items, locals.items);

        // Create the per-field parameter locals.
        var field_locals_buffer: [max_fields]LIR.LocalId = undefined;
        for (0..field_count) |k| {
            const field_layout = self.layouts.getStructFieldLayoutByOriginalIndex(
                param_layout.getStruct().idx,
                @intCast(k),
            );
            field_locals_buffer[k] = try self.store.addLocal(.{ .layout_idx = field_layout });
        }
        const field_locals = field_locals_buffer[0..field_count];
        try self.new_locals.appendSlice(self.allocator, field_locals);

        // Every listing join's parameter span gets the fields in the
        // parameter's place.
        for (listing_joins) |listing_id| {
            const old_params = self.store.getLocalSpan(self.store.getCFStmtImmediate(listing_id).join.params);
            var new_params = std.ArrayList(LIR.LocalId).empty;
            defer new_params.deinit(self.allocator);
            for (0..GuardedList.borrowLen(old_params)) |old_position| {
                const old_param = GuardedList.at(old_params, old_position);
                if (old_param == param) {
                    try new_params.appendSlice(self.allocator, field_locals);
                } else {
                    try new_params.append(self.allocator, old_param);
                }
            }
            const new_span = try self.store.addLocalSpan(new_params.items);
            self.store.getCFStmtPtr(listing_id).join.params = new_span;
        }

        // A transparent alias captured the parameter where it was defined, and
        // the parameter is rewritten on every edge into its join, so the
        // alias's definition becomes snapshots of the fields its uses read.
        var snapshots = try self.aliasSnapshotGroups(param, &closure, field_count);
        defer snapshots.deinit(self.allocator);
        const all_fields: u64 = if (field_count == 64) std.math.maxInt(u64) else (@as(u64, 1) << @intCast(field_count)) - 1;
        for (closure.reads.items) |read_stmt| {
            const read = self.store.getCFStmtImmediate(read_stmt).assign_ref;
            snapshots.need(read.op.source, @as(u64, 1) << @intCast(read.op.index));
        }
        for (closure.struct_forwards.items) |stmt| snapshots.need(self.forwardSource(stmt), all_fields);
        try self.defineAliasSnapshots(&closure, &snapshots, field_locals);

        // Field reads become aliases of the field parameters, or of the
        // snapshots of the transparent alias they read through.
        for (direct_reads) |read_stmt| {
            const read_ptr = self.store.getCFStmtPtr(read_stmt);
            const field_idx = read_ptr.assign_ref.op.index;
            read_ptr.assign_ref.op = .local(field_locals[field_idx]);
        }
        for (closure.reads.items) |read_stmt| {
            const read_ptr = self.store.getCFStmtPtr(read_stmt);
            const field_idx = read_ptr.assign_ref.op.index;
            read_ptr.assign_ref.op = .local(snapshots.of(read_ptr.assign_ref.op.source)[field_idx]);
        }

        for (direct_forwards) |stmt| try self.rewriteStructForward(stmt, field_locals);
        for (whole_reads) |stmt| try self.rebuildWholeRead(stmt, field_locals);
        for (closure.struct_forwards.items) |stmt| try self.rewriteStructForward(stmt, snapshots.of(self.forwardSource(stmt)));

        // Each jump-site write becomes one snapshotted write per field: a
        // qualifying struct literal supplies its operands and its build is
        // deleted; any other initializer is read field-by-field at the write.
        for (writes) |write_stmt| {
            const write = self.store.getCFStmtImmediate(write_stmt).set_local;
            const qualifying: ?StructBuild = qualifying: {
                const build = self.struct_builds.get(write.value) orelse break :qualifying null;
                if (self.struct_sites.slice(write.value).len != 1 or build.uses != 0 or build.init_uses != 1) break :qualifying null;
                if (self.write_other.contains(write.value)) break :qualifying null;
                // A join parameter's literal build is that join's edge
                // initialization, not a site-local wrapper temporary:
                // deleting it would leave the parameter uninitialized, and
                // its operands live at the other join's jump site, not
                // here. Seeding by field reads keeps the parameter intact
                // (and lets a later round scalarize it on its own).
                if (self.join_params.contains(write.value)) break :qualifying null;
                break :qualifying build;
            };
            if (qualifying) |_| {
                const site = self.struct_sites.slice(write.value)[0];
                const operands = self.store.getLocalSpan(site.fields);
                var values_buffer: [max_fields]LIR.LocalId = undefined;
                const values = values_buffer[0..operands.len];
                for (values, 0..) |*value, index| value.* = GuardedList.at(operands, index);

                const build_stmt = self.store.getCFStmtImmediate(site.stmt);
                std.debug.assert(build_stmt.* == .assign_struct);
                // The write reads the literal's operands where the literal
                // stood, not where the write stands.
                try self.snapshotRewrittenOperands(site.stmt, build_stmt.assign_struct.next, values);
                try self.writeFields(write_stmt, write.next, field_locals, values);
            } else {
                try self.seedWrite(write_stmt, write.value, write.next, field_locals);
            }
        }

        // Edge initializers seed the same way: the whole-value assignment
        // becomes per-field reads of its source.
        for (alias_writes) |write_stmt| {
            const write = self.store.getCFStmtImmediate(write_stmt).assign_ref;
            try self.seedWrite(write_stmt, write.op.source, write.next, field_locals);
        }

        // Each direct build becomes per-field writes in its place.
        for (direct_builds) |site| {
            const operands = self.store.getLocalSpan(site.fields);
            const build_stmt = self.store.getCFStmtImmediate(site.stmt);
            std.debug.assert(build_stmt.* == .assign_struct);
            const build_next = build_stmt.assign_struct.next;
            try self.writeFields(site.stmt, build_next, field_locals, operands);
        }

        // Seed the field parameters on the write-less proc-entry path (see the
        // comment at param_is_proc_arg above): reading the argument struct's
        // fields in the join's remainder, which runs once before the loop body.
        if (param_is_proc_arg) try self.seedFieldsFromArgStruct(join_id, param, field_locals);

        return true;
    }

    /// Define the alias at `stmt_id`, which reads a whole join parameter, as a
    /// struct built from the parameters replacing it. Each field is read
    /// through a local of its own, as lowering reads a join parameter, so the
    /// struct holds the value the parameter had here and is no use of the
    /// parameter itself.
    fn rebuildWholeRead(self: *Pass, stmt_id: LIR.CFStmtId, field_locals: []const LIR.LocalId) ScalarizeError!void {
        const origin = scalarizeOrigin(self.store.stmtOrigin(stmt_id));
        const read = self.store.getCFStmtImmediate(stmt_id).assign_ref;
        var values_buffer: [max_fields]LIR.LocalId = undefined;
        const values = values_buffer[0..field_locals.len];
        for (values, field_locals) |*value, field| {
            value.* = try self.store.addLocal(.{ .layout_idx = self.store.getLocal(field).layout_idx });
        }
        try self.new_locals.appendSlice(self.allocator, values);
        var next = try self.store.addCFStmt(.{ .assign_struct = .{
            .target = read.target,
            .fields = try self.store.addLocalSpan(values),
            .next = read.next,
        } }, origin);
        var index = values.len;
        while (index > 0) {
            index -= 1;
            const definition: LIR.CFStmt = .{ .assign_ref = .{
                .target = values[index],
                .op = .local(field_locals[index]),
                .next = next,
            } };
            if (index == 0) {
                try self.store.replaceCFStmt(stmt_id, definition, origin);
            } else {
                next = try self.store.addCFStmt(definition, origin);
            }
        }
    }

    /// Whether `joins` are entered again from their own bodies, but never
    /// after a statement of `reads`, all of which are in those bodies.
    fn usedOnlyAfterLoop(self: *Pass, joins: []const LIR.CFStmtId, reads: []const LIR.CFStmtId) ScalarizeError!bool {
        const flow = try self.flowOfRound();
        var before = std.ArrayList(LIR.CFStmtId).empty;
        defer before.deinit(self.allocator);
        for (joins) |join_id| {
            var jumps = flow.repeats(self.store.getCFStmtImmediate(join_id).join.id);
            while (jumps.next()) |jump| try before.append(self.allocator, jump);
        }
        if (before.items.len == 0) return false;
        return !try self.anyLeadsTo(flow, joins, reads, &before);
    }

    /// Whether no statement of `uses` follows one of `reads` before `joins`,
    /// whose bodies hold them all, are entered again. Entering them gives
    /// their parameter another value.
    fn lastUses(self: *Pass, joins: []const LIR.CFStmtId, reads: []const LIR.CFStmtId, uses: []const []const LIR.CFStmtId) ScalarizeError!bool {
        const flow = try self.flowOfRound();
        var before = std.ArrayList(LIR.CFStmtId).empty;
        defer before.deinit(self.allocator);
        for (uses) |list| for (list) |use| {
            if (self.isBodyOf(flow, joins, use)) continue;
            var sources = flow.into(use);
            while (sources.next()) |source| try before.append(self.allocator, source);
        };
        return !try self.anyLeadsTo(flow, joins, reads, &before);
    }

    /// Whether a statement of `reads` is one of `ends` or leads to one without
    /// entering `joins`. The walk goes backward from `ends`, which it empties,
    /// so it visits only statements where the parameter of `joins` is live.
    fn anyLeadsTo(self: *Pass, flow: *const Flow, joins: []const LIR.CFStmtId, reads: []const LIR.CFStmtId, ends: *std.ArrayList(LIR.CFStmtId)) ScalarizeError!bool {
        var wanted = collections.DenseMap(LIR.CFStmtId, void).init(self.allocator);
        defer wanted.deinit();
        for (reads) |read| try wanted.put(read, {});
        var followed = collections.DenseMap(LIR.CFStmtId, void).init(self.allocator);
        defer followed.deinit();
        while (ends.pop()) |stmt_id| {
            if ((try followed.getOrPut(stmt_id)).found_existing) continue;
            if (self.metrics) |metrics| metrics.followed_statements += 1;
            if (wanted.contains(stmt_id)) return true;
            if (self.isBodyOf(flow, joins, stmt_id)) continue;
            var sources = flow.into(stmt_id);
            while (sources.next()) |source| try ends.append(self.allocator, source);
        }
        return false;
    }

    /// Whether `stmt_id` is the first statement of the body of one of `joins`.
    fn isBodyOf(self: *const Pass, flow: *const Flow, joins: []const LIR.CFStmtId, stmt_id: LIR.CFStmtId) bool {
        for (joins) |join_id| {
            if (flow.bodies.get(self.store.getCFStmtImmediate(join_id).join.id).? == stmt_id) return true;
        }
        return false;
    }

    /// The procedure's control flow as this round found it. A rewrite puts
    /// statements where one statement was and keeps its id at their head, so
    /// what leads to what stays the same for every statement no rewrite of
    /// the round claimed.
    fn flowOfRound(self: *Pass) ScalarizeError!*const Flow {
        if (!self.flow.known) try self.flow.fill(self, self.body);
        return &self.flow;
    }

    fn rewriteStructForward(
        self: *Pass,
        stmt_id: LIR.CFStmtId,
        fields: []const LIR.LocalId,
    ) ScalarizeError!void {
        const origin = scalarizeOrigin(self.store.stmtOrigin(stmt_id));
        const old = self.store.getCFStmt(stmt_id);
        const target: LIR.LocalId = if (old == .set_local)
            old.set_local.target
        else if (old == .assign_ref)
            old.assign_ref.target
        else
            base.invariant("scalarize joins invariant violated: struct forward {d} is a {s} statement, not set_local or assign_ref", .{ @backingInt(stmt_id), @tagName(old) });
        const next_after: LIR.CFStmtId = if (old == .set_local)
            old.set_local.next
        else if (old == .assign_ref)
            old.assign_ref.next
        else
            unreachable; // the target lookup above admits only set_local and assign_ref
        const rebuilt = try self.store.addLocal(.{ .layout_idx = self.store.getLocal(target).layout_idx });
        try self.new_locals.append(self.allocator, rebuilt);
        const forward = if (old == .set_local)
            try self.store.addCFStmt(.{ .set_local = .{
                .target = target,
                .value = rebuilt,
                .mode = .initialize_join_param,
                .next = next_after,
            } }, origin)
        else if (old == .assign_ref)
            try self.store.addCFStmt(.{ .assign_ref = .{
                .target = target,
                .op = .local(rebuilt),
                .next = next_after,
            } }, origin)
        else
            unreachable; // the target lookup above admits only set_local and assign_ref
        try self.store.replaceCFStmt(stmt_id, .{ .assign_struct = .{
            .target = rebuilt,
            .fields = try self.store.addLocalSpan(fields),
            .next = forward,
        } }, origin);
    }

    /// Prepend, to the join's remainder, one `ref.field arg[k]` read plus an
    /// `initialize_join_param` write into the corresponding field parameter,
    /// so the field parameters carry the argument struct's fields on the
    /// proc-entry path. The read temporaries join the proc's frame locals.
    fn seedFieldsFromArgStruct(
        self: *Pass,
        join_id: LIR.CFStmtId,
        arg_struct: LIR.LocalId,
        field_locals: []const LIR.LocalId,
    ) ScalarizeError!void {
        const origin = scalarizeOrigin(self.store.stmtOrigin(join_id));
        var next = self.store.getCFStmtPtr(join_id).join.remainder;
        var k: usize = field_locals.len;
        while (k > 0) {
            k -= 1;
            const tmp = try self.store.addLocal(.{ .layout_idx = self.store.getLocal(field_locals[k]).layout_idx });
            try self.new_locals.append(self.allocator, tmp);
            const set_stmt = try self.store.addCFStmt(.{ .set_local = .{
                .target = field_locals[k],
                .value = tmp,
                .mode = .initialize_join_param,
                .next = next,
            } }, origin);
            next = try self.store.addCFStmt(.{ .assign_ref = .{
                .target = tmp,
                .op = .field(arg_struct, @intCast(k)),
                .next = set_stmt,
            } }, origin);
        }
        self.store.getCFStmtPtr(join_id).join.remainder = next;
    }

    /// Replaces an `initialize_join_param` write whose value is not a
    /// splattable struct literal with per-field reads of that value: each
    /// field is read into a temporary and written to its field parameter.
    /// The value stays defined by its own statement and simply dies here,
    /// which is what lets comptime-static and call-produced initializers
    /// scalarize.
    fn seedWrite(
        self: *Pass,
        write_stmt: LIR.CFStmtId,
        value: LIR.LocalId,
        next_after: LIR.CFStmtId,
        field_locals: []const LIR.LocalId,
    ) ScalarizeError!void {
        const origin = scalarizeOrigin(self.store.stmtOrigin(write_stmt));
        var temps_buffer: [max_fields]LIR.LocalId = undefined;
        for (field_locals, 0..) |field_local, k| {
            const tmp = try self.store.addLocal(.{ .layout_idx = self.store.getLocal(field_local).layout_idx });
            try self.new_locals.append(self.allocator, tmp);
            temps_buffer[k] = tmp;
        }
        const temps = temps_buffer[0..field_locals.len];

        // Snapshot every field before replacing any parameter. A source can
        // borrow through one of the old parameter values, so interleaving a
        // read with its set could release that lender before a later field
        // read. The original whole-struct assignment materialized all fields
        // before the jump changed any parameter; preserve that ordering.
        var next = next_after;
        var k: usize = field_locals.len;
        while (k > 0) {
            k -= 1;
            next = try self.store.addCFStmt(.{ .set_local = .{
                .target = field_locals[k],
                .value = temps[k],
                .mode = .initialize_join_param,
                .next = next,
            } }, origin);
        }
        k = field_locals.len;
        while (k > 0) {
            k -= 1;
            if (k == 0) {
                try self.store.replaceCFStmt(write_stmt, .{ .assign_ref = .{
                    .target = temps[0],
                    .op = .field(value, 0),
                    .next = next,
                } }, origin);
            } else {
                next = try self.store.addCFStmt(.{ .assign_ref = .{
                    .target = temps[k],
                    .op = .field(value, @intCast(k)),
                    .next = next,
                } }, origin);
            }
        }
    }

    /// Replaces `stmt` with a parallel parameter transfer: first snapshot all
    /// operands into fresh locals, then initialize the field parameters.
    /// Snapshotting preserves the whole-struct assignment's ordering when an
    /// operand borrows through an old parameter value that a set will replace.
    fn writeFields(
        self: *Pass,
        stmt: LIR.CFStmtId,
        next_after: LIR.CFStmtId,
        field_locals: []const LIR.LocalId,
        operands: anytype,
    ) ScalarizeError!void {
        const origin = scalarizeOrigin(self.store.stmtOrigin(stmt));
        var temps_buffer: [max_fields]LIR.LocalId = undefined;
        for (field_locals, 0..) |field_local, k| {
            const tmp = try self.store.addLocal(.{ .layout_idx = self.store.getLocal(field_local).layout_idx });
            try self.new_locals.append(self.allocator, tmp);
            temps_buffer[k] = tmp;
        }
        const temps = temps_buffer[0..field_locals.len];

        var next = next_after;
        var k: usize = field_locals.len;
        while (k > 0) {
            k -= 1;
            next = try self.store.addCFStmt(.{ .set_local = .{
                .target = field_locals[k],
                .value = temps[k],
                .mode = .initialize_join_param,
                .next = next,
            } }, origin);
        }
        k = field_locals.len;
        while (k > 0) {
            k -= 1;
            if (k == 0) {
                try self.store.replaceCFStmt(stmt, .{ .assign_ref = .{
                    .target = temps[0],
                    .op = .local(GuardedList.at(operands, 0)),
                    .next = next,
                } }, origin);
            } else {
                next = try self.store.addCFStmt(.{ .assign_ref = .{
                    .target = temps[k],
                    .op = .local(GuardedList.at(operands, k)),
                    .next = next,
                } }, origin);
            }
        }
    }

    /// Redirects every edge that targets a deleted build statement to that
    /// statement's continuation.
    fn patchRemovedEdges(self: *Pass, proc_id: LIR.LirProcSpecId) ScalarizeError!void {
        if (self.removed.count() == 0) return;
        const proc = self.store.getProcSpecPtr(proc_id);
        if (proc.body.get()) |body| {
            proc.body = .some(self.resolveRemoved(body));
        }

        self.visited.clearRetainingCapacity();
        self.stack.clearRetainingCapacity();
        try self.stack.append(self.allocator, proc.body.get().?);
        while (self.stack.pop()) |current| {
            if (self.visited.contains(current)) continue;
            try self.visited.put(current, {});
            const stmt = self.store.getCFStmtPtr(current);
            switch (stmt.*) {
                // String-match arms are rewritten into a fresh span.
                .str_match_set => |*s| {
                    const arms = self.store.getStrMatchArms(s.arms);
                    const rewritten_arms = try self.allocator.alloc(LIR.StrMatchArm, arms.len);
                    defer self.allocator.free(rewritten_arms);
                    for (0..arms.len) |index| {
                        rewritten_arms[index] = GuardedList.at(arms, index);
                        rewritten_arms[index].on_match = self.resolveRemoved(rewritten_arms[index].on_match);
                    }
                    s.arms = try self.store.addStrMatchArms(rewritten_arms);
                    s.on_miss = self.resolveRemoved(s.on_miss);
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
                .join,
                .jump,
                .ret,
                .crash,
                => body_clone.redirectSuccessors(self.store, current, self, resolveRemoved),
            }
            try body_clone.appendSuccessorsInOrder(self.store, &self.stack, current, self.allocator, .{ .switch_edges = .arms_first });
        }
    }

    fn resolveRemoved(self: *Pass, stmt: LIR.CFStmtId) LIR.CFStmtId {
        var root = stmt;
        var steps: usize = 0;
        while (self.removed.get(root)) |next| {
            root = next;
            steps += 1;
            std.debug.assert(steps <= self.removed.count());
        }
        // A batch can delete a long shared continuation. Compress its redirects
        // once, rather than walking the whole chain for every incoming edge.
        var cursor = stmt;
        while (self.removed.getPtr(cursor)) |edge| {
            const next = edge.*;
            edge.* = root;
            cursor = next;
        }
        return root;
    }

    fn collect(self: *Pass, body: LIR.CFStmtId) ScalarizeError!void {
        // First pass: struct-literal defs, so the use pass can attribute
        // uses to builds regardless of traversal order.
        self.visited.clearRetainingCapacity();
        self.stack.clearRetainingCapacity();
        try self.stack.append(self.allocator, body);
        while (self.stack.pop()) |current| {
            if (self.visited.contains(current)) continue;
            try self.visited.put(current, {});
            if (self.metrics) |metrics| metrics.collected_statements += 1;
            switch (self.store.getCFStmtImmediate(current).*) {
                .assign_struct => |assign| try self.noteStructBuild(assign.target, current, assign.fields),
                .assign_tag => |assign| try self.noteTagBuild(assign.target, current, assign),
                .join => |join_stmt| {
                    const params = self.store.getLocalSpan(join_stmt.params);
                    for (0..GuardedList.borrowLen(params)) |index| {
                        try self.join_params.note(GuardedList.at(params, index), current);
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
                .jump,
                .ret,
                .crash,
                => {},
            }
            try body_clone.appendSuccessorsInOrder(self.store, &self.stack, current, self.allocator, .{ .switch_edges = .arms_first });
        }

        self.visited.clearRetainingCapacity();
        self.stack.clearRetainingCapacity();
        try self.stack.append(self.allocator, body);
        while (self.stack.pop()) |current| {
            if (self.visited.contains(current)) continue;
            try self.visited.put(current, {});
            if (self.metrics) |metrics| metrics.collected_statements += 1;
            switch (self.store.getCFStmtImmediate(current).*) {
                .assign_ref => |assign| ref: {
                    switch (assign.op.kind) {
                        .field => try self.noteFieldRead(assign.op.source, current),
                        .local => {
                            if (assign.op.source == assign.target) {
                                try self.noteUse(assign.op.source);
                            } else if (self.join_params.contains(assign.target)) {
                                // An edge initializer. The source is treated
                                // as used whole for this round: if the target
                                // scalarizes, this statement becomes per-field
                                // reads of the source, and the source can
                                // qualify on a later round.
                                try self.alias_init_writes.note(assign.target, current);
                                if (self.isSameSingleVariantTag(assign.target, assign.op.source)) {
                                    try self.noteTagForward(assign.op.source, current);
                                } else if (self.isSameStruct(assign.target, assign.op.source)) {
                                    try self.noteStructForward(assign.op.source, current);
                                } else {
                                    try self.noteUse(assign.op.source);
                                }
                                break :ref;
                            } else {
                                // Recorded, not yet counted as a use: whether
                                // the source is used whole through this alias
                                // is decided by resolveAliases once every use
                                // of the alias target is known.
                                const entry = try self.alias_defs.getOrPut(assign.target);
                                if (entry.found_existing) {
                                    // A multiply-defined target is never
                                    // transparent, and its sources may differ,
                                    // so both count as whole-value uses here.
                                    entry.value_ptr.def_count += 1;
                                    try self.noteUse(entry.value_ptr.source);
                                    try self.noteUse(assign.op.source);
                                } else {
                                    entry.value_ptr.* = .{ .stmt = current, .source = assign.op.source, .def_count = 1 };
                                }
                                break :ref;
                            }
                        },
                        inline .discriminant, .tag_payload, .tag_payload_struct => try self.noteTagRead(assign.op.source, current),
                        inline .list_reinterpret, .nominal => try self.noteUse(assign.op.source),
                    }
                    try self.noteWrite(assign.target);
                },
                .assign_literal => |assign| try self.noteWrite(assign.target),
                .init_uninitialized => |initialize| try self.noteWrite(initialize.target),
                .assign_call => |assign| {
                    const args = self.store.getLocalSpan(assign.args);
                    for (0..args.len) |index| try self.noteUse(GuardedList.at(args, index));
                    try self.noteWrite(assign.target);
                },
                .assign_call_erased => |assign_stmt| {
                    const assign = self.store.stmtRow(assign_stmt.data);
                    try self.noteUse(assign.closure);
                    if (assign.reuse_source.get()) |reuse_source| try self.noteUse(reuse_source);
                    const args = self.store.getLocalSpan(assign.args);
                    for (0..args.len) |index| try self.noteUse(GuardedList.at(args, index));
                    try self.noteWrite(assign_stmt.target);
                },
                .assign_packed_erased_fn => |assign_stmt| {
                    const assign = self.store.stmtRow(assign_stmt.data);
                    if (assign.capture.get()) |capture| try self.noteUse(capture);
                    if (assign.reuse.get()) |reuse| try self.noteUse(reuse);
                    try self.noteWrite(assign_stmt.target);
                },
                .assign_low_level => |assign| {
                    const args = self.store.getLocalSpan(assign.args);
                    for (0..args.len) |index| try self.noteUse(GuardedList.at(args, index));
                    try self.noteWrite(assign.target);
                },
                .assign_list => |assign| {
                    const elems = self.store.getLocalSpan(assign.elems);
                    for (0..elems.len) |index| try self.noteUse(GuardedList.at(elems, index));
                    try self.noteWrite(assign.target);
                },
                .assign_struct => |assign| {
                    const fields = self.store.getLocalSpan(assign.fields);
                    for (0..fields.len) |index| {
                        const field = GuardedList.at(fields, index);
                        try self.noteUse(field);
                        if (self.struct_builds.getPtr(field)) |build| build.operand_uses += 1;
                    }
                },
                .assign_tag => |assign| {
                    if (assign.payload) |payload| {
                        try self.noteUse(payload);
                        if (self.tag_builds.getPtr(payload)) |build| build.payload_uses += 1;
                    }
                },
                .store_struct => |assign| {
                    try self.noteUse(assign.dest);
                    const fields = self.store.getLocalSpan(assign.fields);
                    for (0..fields.len) |index| try self.noteUse(GuardedList.at(fields, index));
                },
                .store_tag => |assign| {
                    try self.noteUse(assign.dest);
                    if (assign.payload) |payload| try self.noteUse(payload);
                },
                .dyn => |assign| {
                    if (assign.target) |target| try self.noteWrite(target);
                    try DynOps.Operands.of(self.store.stmtRow(assign.data)).each(self.store, self, noteUse);
                },
                .set_local => |assign| {
                    if (assign.mode == .initialize_join_param) {
                        try self.init_writes.note(assign.target, current);
                        if (self.isSameSingleVariantTag(assign.target, assign.value)) {
                            try self.noteTagForward(assign.value, current);
                        } else if (self.isSameStruct(assign.target, assign.value)) {
                            try self.noteStructForward(assign.value, current);
                        } else if (self.struct_builds.getPtr(assign.value)) |build| {
                            // Counted separately: a qualifying build's only
                            // use must be this write.
                            build.init_uses += 1;
                        } else if (self.tag_builds.getPtr(assign.value)) |build| {
                            build.init_uses += 1;
                        } else {
                            try self.noteUse(assign.value);
                        }
                    } else {
                        try self.noteUse(assign.value);
                        try self.noteWrite(assign.target);
                    }
                },
                .debug => |s| try self.noteUse(s.message),
                .expect_err => |s| try self.noteUse(s.message),
                .expect => |s| try self.noteUse(s.condition),
                .switch_stmt => |s| try self.noteUse(s.cond),
                .switch_initialized_payload => |s| try self.noteUse(s.cond),
                .str_match => |s_stmt| {
                    const s = self.store.stmtRow(s_stmt.data);
                    try self.noteUse(s_stmt.source);
                    const steps = self.store.getStrMatchSteps(s.steps);
                    for (0..steps.len) |index| {
                        const step = GuardedList.at(steps, index);
                        switch (step.capture) {
                            .discard => {},
                            .view => |local| try self.noteWrite(local),
                        }
                    }
                },
                .str_match_set => |s| {
                    try self.noteUse(s.source);
                    const arms = self.store.getStrMatchArms(s.arms);
                    for (0..arms.len) |arm_index| {
                        const arm = GuardedList.at(arms, arm_index);
                        const steps = self.store.getStrMatchSteps(arm.steps);
                        for (0..steps.len) |step_index| {
                            const step = GuardedList.at(steps, step_index);
                            switch (step.capture) {
                                .discard => {},
                                .view => |local| try self.noteWrite(local),
                            }
                        }
                    }
                },

                .ret => |ret_stmt| try self.noteUse(ret_stmt.value),
                .crash => |crash_stmt| if (crash_stmt.msg.localId()) |message| try self.noteUse(message),
                inline .incref, .decref, .free => |rc| try self.noteUse(rc.value),
                .decref_if_initialized => |rc| {
                    try self.noteUse(rc.cond);
                    try self.noteUse(rc.value);
                },
                .join, .jump, .runtime_error, .comptime_exhaustiveness_failed => {},
            }
            try body_clone.appendSuccessorsInOrder(self.store, &self.stack, current, self.allocator, .{ .switch_edges = .arms_first });
        }
    }
};

test "scalarize declarations are referenced" {
    std.testing.refAllDecls(@This());
}

const testing = std.testing;

const ScalarizeTest = struct {
    store: LirStore,
    layouts: layout_mod.Store,
    pair: layout_mod.Idx,
    next_join_point: u32 = 0,

    fn init(allocator: Allocator) Allocator.Error!ScalarizeTest {
        var layouts = try layout_mod.Store.init(allocator, .u64);
        errdefer layouts.deinit();
        const pair = try layouts.putStructFields(&[_]layout_mod.StructField{
            .{ .index = 0, .layout = .i64 },
            .{ .index = 1, .layout = .str },
        });
        return .{
            .store = LirStore.init(allocator),
            .layouts = layouts,
            .pair = pair,
        };
    }

    fn deinit(self: *ScalarizeTest) void {
        self.store.deinit();
        self.layouts.deinit();
    }

    fn freshJoinPointId(self: *ScalarizeTest) LIR.JoinPointId {
        const id: LIR.JoinPointId = @fromBackingInt(@intCast(self.next_join_point));
        self.next_join_point += 1;
        return id;
    }
};

test "scalarize splits a literal-initialized struct join parameter" {
    try testLiteralInitializedStruct(false);
    try testLiteralInitializedStruct(true);
}

fn testLiteralInitializedStruct(procedure_local: bool) (Allocator.Error || error{ TestExpectedEqual, TestUnexpectedResult })!void {
    var f = try ScalarizeTest.init(testing.allocator);
    defer f.deinit();
    const store = &f.store;

    // join J(state: {i64, str}):
    //   body: n = state.0; s = state.1; ret n
    //   remainder: num = 1; text = "x"; wrapper = {num, text};
    //              state := wrapper; jump J
    const state = try store.addLocal(.{ .layout_idx = f.pair });
    const num = try store.addLocal(.{ .layout_idx = .i64 });
    const text = try store.addLocal(.{ .layout_idx = .str });
    const wrapper = try store.addLocal(.{ .layout_idx = f.pair });
    const n = try store.addLocal(.{ .layout_idx = .i64 });
    const s = try store.addLocal(.{ .layout_idx = .str });
    const join_id = f.freshJoinPointId();

    const ret = try store.addCFStmt(.{ .ret = .{ .value = n } }, .test_fixture);
    const read_s = try store.addCFStmt(.{ .assign_ref = .{
        .target = s,
        .op = .field(state, 1),
        .next = ret,
    } }, .test_fixture);
    const read_n = try store.addCFStmt(.{ .assign_ref = .{
        .target = n,
        .op = .field(state, 0),
        .next = read_s,
    } }, .test_fixture);

    const jump = try store.addCFStmt(.{ .jump = .{ .target = join_id } }, .test_fixture);
    const set_state = try store.addCFStmt(.{ .set_local = .{
        .target = state,
        .value = wrapper,
        .mode = .initialize_join_param,
        .next = jump,
    } }, .test_fixture);
    const build = try store.addCFStmt(.{ .assign_struct = .{
        .target = wrapper,
        .fields = try store.addLocalSpan(&.{ num, text }),
        .next = set_state,
    } }, .test_fixture);
    const text_assign = try store.addCFStmt(.{ .assign_literal = .{
        .target = text,
        .value = .{ .str_literal = try store.insertStringView("x", 0, 1) },
        .next = build,
    } }, .test_fixture);
    const num_assign = try store.addCFStmt(.{ .assign_literal = .{
        .target = num,
        .value = .{ .i64_literal = .{ .value = 1, .layout_idx = .i64 } },
        .next = text_assign,
    } }, .test_fixture);
    const join = try store.addCFStmt(.{ .join = .{
        .id = join_id,
        .params = try store.addLocalSpan(&.{state}),
        .body = read_n,
        .remainder = num_assign,
    } }, .test_fixture);
    _ = try store.addProcSpec(.{
        .name = store.freshSyntheticSymbol(),
        .identity = LIR.ProcIdentity.forTest(12),
        .args = LIR.LocalSpan.empty(),
        .body = .some(join),
        .ret_layout = .i64,
    }, .none);

    const noop_arg = try store.addLocal(.{ .layout_idx = .i64 });
    const noop_body = try store.addCFStmt(.{ .ret = .{ .value = noop_arg } }, .test_fixture);
    const noop = try store.addProcSpec(.{
        .identity = LIR.ProcIdentity.forTest(@intCast(store.procSpecCount())),
        .name = store.freshSyntheticSymbol(),
        .args = try store.addLocalSpan(&.{noop_arg}),
        .body = .some(noop_body),
        .ret_layout = .i64,
    }, .none);
    if (procedure_local) {
        for (0..store.procSpecCount()) |index| {
            var scratch = collections.SingleThreadArena.init(testing.allocator);
            defer scratch.deinit();
            try runProc(store, &f.layouts, @fromBackingInt(@intCast(index)), scratch.allocator());
        }
    } else {
        try run(store, &f.layouts);
    }
    try testing.expectEqual(noop_body, store.getProcSpecImmediate(noop).body.get().?);
    try testing.expectEqual(noop_arg, store.getCFStmtImmediate(noop_body).ret.value);

    // The join now carries two parameters, the field reads are aliases of
    // them, the jump site snapshots both operands before writing either
    // parameter, and the wrapper's build is unreachable.
    const new_join = store.getCFStmtImmediate(join).join;
    const params = store.getLocalSpan(new_join.params);
    try testing.expectEqual(@as(usize, 2), params.len);

    const new_read_n = store.getCFStmtImmediate(read_n).assign_ref;
    try testing.expectEqual(GuardedList.at(params, 0), new_read_n.op.source);
    const new_read_s = store.getCFStmtImmediate(read_s).assign_ref;
    try testing.expectEqual(GuardedList.at(params, 1), new_read_s.op.source);

    const first_snapshot = store.getCFStmtImmediate(set_state).assign_ref;
    try testing.expectEqual(num, first_snapshot.op.source);
    const second_snapshot = store.getCFStmtImmediate(first_snapshot.next).assign_ref;
    try testing.expectEqual(text, second_snapshot.op.source);
    const first_set = store.getCFStmtImmediate(second_snapshot.next).set_local;
    try testing.expectEqual(GuardedList.at(params, 0), first_set.target);
    try testing.expectEqual(first_snapshot.target, first_set.value);
    const second_set = store.getCFStmtImmediate(first_set.next).set_local;
    try testing.expectEqual(GuardedList.at(params, 1), second_set.target);
    try testing.expectEqual(second_snapshot.target, second_set.value);
    try testing.expectEqual(jump, second_set.next);

    // The text literal now flows straight to the first snapshot.
    const new_text_assign = store.getCFStmtImmediate(text_assign).assign_literal;
    try testing.expectEqual(set_state, new_text_assign.next);
}

test "scalarize keeps parameters with whole-value uses" {
    var f = try ScalarizeTest.init(testing.allocator);
    defer f.deinit();
    const store = &f.store;

    const state = try store.addLocal(.{ .layout_idx = f.pair });
    const whole = try store.addLocal(.{ .layout_idx = f.pair });
    const num = try store.addLocal(.{ .layout_idx = .i64 });
    const text = try store.addLocal(.{ .layout_idx = .str });
    const wrapper = try store.addLocal(.{ .layout_idx = f.pair });
    const join_id = f.freshJoinPointId();

    // The body copies the whole parameter, which must block scalarization.
    const ret_local = try store.addLocal(.{ .layout_idx = .i64 });
    const ret = try store.addCFStmt(.{ .ret = .{ .value = ret_local } }, .test_fixture);
    const ret_assign = try store.addCFStmt(.{ .assign_literal = .{
        .target = ret_local,
        .value = .{ .i64_literal = .{ .value = 0, .layout_idx = .i64 } },
        .next = ret,
    } }, .test_fixture);
    const copy_whole = try store.addCFStmt(.{ .assign_ref = .{
        .target = whole,
        .op = .local(state),
        .next = ret_assign,
    } }, .test_fixture);

    const jump = try store.addCFStmt(.{ .jump = .{ .target = join_id } }, .test_fixture);
    const set_state = try store.addCFStmt(.{ .set_local = .{
        .target = state,
        .value = wrapper,
        .mode = .initialize_join_param,
        .next = jump,
    } }, .test_fixture);
    const build = try store.addCFStmt(.{ .assign_struct = .{
        .target = wrapper,
        .fields = try store.addLocalSpan(&.{ num, text }),
        .next = set_state,
    } }, .test_fixture);
    const text_assign = try store.addCFStmt(.{ .assign_literal = .{
        .target = text,
        .value = .{ .str_literal = try store.insertStringView("x", 0, 1) },
        .next = build,
    } }, .test_fixture);
    const num_assign = try store.addCFStmt(.{ .assign_literal = .{
        .target = num,
        .value = .{ .i64_literal = .{ .value = 1, .layout_idx = .i64 } },
        .next = text_assign,
    } }, .test_fixture);
    const join = try store.addCFStmt(.{ .join = .{
        .id = join_id,
        .params = try store.addLocalSpan(&.{state}),
        .body = copy_whole,
        .remainder = num_assign,
    } }, .test_fixture);
    _ = try store.addProcSpec(.{
        .name = store.freshSyntheticSymbol(),
        .identity = LIR.ProcIdentity.forTest(10),
        .args = LIR.LocalSpan.empty(),
        .body = .some(join),
        .ret_layout = .i64,
    }, .none);

    try run(store, &f.layouts);

    const unchanged_join = store.getCFStmtImmediate(join).join;
    try testing.expectEqual(@as(usize, 1), store.getLocalSpan(unchanged_join.params).len);
    const unchanged_set = store.getCFStmtImmediate(set_state).set_local;
    try testing.expectEqual(state, unchanged_set.target);
    try testing.expectEqual(wrapper, unchanged_set.value);
}

test "scalarize keeps procedure parameters that hold a demand hole" {
    // The same loop, which swaps its two parameters and reads a field of one
    // when it ends, with and without a hole in them: only the parameters
    // without one are split.
    for ([_]bool{ true, false }) |holds_hole| {
        var f = try ScalarizeTest.init(testing.allocator);
        defer f.deinit();
        const store = &f.store;

        const item = if (holds_hole) try f.layouts.insertLayout(layout_mod.Layout.hole()) else layout_mod.Idx.str;
        const record = try f.layouts.putStructFields(&.{
            .{ .index = 0, .layout = try f.layouts.insertList(item) },
            .{ .index = 1, .layout = .str },
        });
        const left = try store.addLocal(.{ .layout_idx = record });
        const right = try store.addLocal(.{ .layout_idx = record });
        const saved = try store.addLocal(.{ .layout_idx = record });
        const again = try store.addLocal(.{ .layout_idx = .i64 });
        const text = try store.addLocal(.{ .layout_idx = .str });
        const join_id = f.freshJoinPointId();
        const ret = try store.addCFStmt(.{ .ret = .{ .value = text } }, .test_fixture);
        const read_text = try store.addCFStmt(.{ .assign_ref = .{
            .target = text,
            .op = .field(left, 1),
            .next = ret,
        } }, .test_fixture);
        const back = try store.addCFStmt(.{ .jump = .{ .target = join_id } }, .test_fixture);
        const write_right = try store.addCFStmt(.{ .set_local = .{
            .target = right,
            .value = saved,
            .mode = .initialize_join_param,
            .next = back,
        } }, .test_fixture);
        const write_left = try store.addCFStmt(.{ .set_local = .{
            .target = left,
            .value = right,
            .mode = .initialize_join_param,
            .next = write_right,
        } }, .test_fixture);
        const save_left = try store.addCFStmt(.{ .assign_ref = .{
            .target = saved,
            .op = .local(left),
            .next = write_left,
        } }, .test_fixture);
        const body = try store.addCFStmt(.{ .switch_stmt = .{
            .cond = again,
            .branches = try store.addCFSwitchBranches(&.{.{ .value = 1, .body = save_left }}),
            .default_branch = read_text,
        } }, .test_fixture);
        const enter = try store.addCFStmt(.{ .jump = .{ .target = join_id } }, .test_fixture);
        const join = try store.addCFStmt(.{ .join = .{
            .id = join_id,
            .params = try store.addLocalSpan(&.{ left, right }),
            .body = body,
            .remainder = enter,
        } }, .test_fixture);
        const proc = try store.addProcSpec(.{
            .name = store.freshSyntheticSymbol(),
            .identity = LIR.ProcIdentity.forTest(10),
            .args = try store.addLocalSpan(&.{ left, right, again }),
            .body = .some(join),
            .ret_layout = .str,
        }, .none);

        try run(store, &f.layouts);

        const loop = store.getCFStmtImmediate(store.getProcSpecImmediate(proc).body.get().?).join;
        try testing.expectEqual(@as(usize, if (holds_hole) 2 else 4), store.getLocalSpan(loop.params).len);
    }
}

test "scalarize splits a parameter built directly by a struct literal" {
    var f = try ScalarizeTest.init(testing.allocator);
    defer f.deinit();
    const store = &f.store;

    // join J(state: {i64, str}):
    //   body: n = state.0; s = state.1; ret n
    //   remainder: num = 1; text = "x"; state = {num, text}; jump J
    const state = try store.addLocal(.{ .layout_idx = f.pair });
    const num = try store.addLocal(.{ .layout_idx = .i64 });
    const text = try store.addLocal(.{ .layout_idx = .str });
    const n = try store.addLocal(.{ .layout_idx = .i64 });
    const s = try store.addLocal(.{ .layout_idx = .str });
    const join_id = f.freshJoinPointId();

    const ret = try store.addCFStmt(.{ .ret = .{ .value = n } }, .test_fixture);
    const read_s = try store.addCFStmt(.{ .assign_ref = .{
        .target = s,
        .op = .field(state, 1),
        .next = ret,
    } }, .test_fixture);
    const read_n = try store.addCFStmt(.{ .assign_ref = .{
        .target = n,
        .op = .field(state, 0),
        .next = read_s,
    } }, .test_fixture);

    const jump = try store.addCFStmt(.{ .jump = .{ .target = join_id } }, .test_fixture);
    const build = try store.addCFStmt(.{ .assign_struct = .{
        .target = state,
        .fields = try store.addLocalSpan(&.{ num, text }),
        .next = jump,
    } }, .test_fixture);
    const text_assign = try store.addCFStmt(.{ .assign_literal = .{
        .target = text,
        .value = .{ .str_literal = try store.insertStringView("x", 0, 1) },
        .next = build,
    } }, .test_fixture);
    const num_assign = try store.addCFStmt(.{ .assign_literal = .{
        .target = num,
        .value = .{ .i64_literal = .{ .value = 1, .layout_idx = .i64 } },
        .next = text_assign,
    } }, .test_fixture);
    const join = try store.addCFStmt(.{ .join = .{
        .id = join_id,
        .params = try store.addLocalSpan(&.{state}),
        .body = read_n,
        .remainder = num_assign,
    } }, .test_fixture);
    _ = try store.addProcSpec(.{
        .name = store.freshSyntheticSymbol(),
        .identity = LIR.ProcIdentity.forTest(9),
        .args = LIR.LocalSpan.empty(),
        .body = .some(join),
        .ret_layout = .i64,
    }, .none);

    try run(store, &f.layouts);

    // The join now carries two parameters, the field reads are aliases of
    // them, and the build became snapshots followed by per-field writes.
    const new_join = store.getCFStmtImmediate(join).join;
    const params = store.getLocalSpan(new_join.params);
    try testing.expectEqual(@as(usize, 2), params.len);

    const new_read_n = store.getCFStmtImmediate(read_n).assign_ref;
    try testing.expectEqual(GuardedList.at(params, 0), new_read_n.op.source);
    const new_read_s = store.getCFStmtImmediate(read_s).assign_ref;
    try testing.expectEqual(GuardedList.at(params, 1), new_read_s.op.source);

    const first_snapshot = store.getCFStmtImmediate(build).assign_ref;
    try testing.expectEqual(num, first_snapshot.op.source);
    const second_snapshot = store.getCFStmtImmediate(first_snapshot.next).assign_ref;
    try testing.expectEqual(text, second_snapshot.op.source);
    const first_set = store.getCFStmtImmediate(second_snapshot.next).set_local;
    try testing.expectEqual(GuardedList.at(params, 0), first_set.target);
    try testing.expectEqual(first_snapshot.target, first_set.value);
    try testing.expectEqual(LIR.SetLocalWriteMode.initialize_join_param, first_set.mode);
    const second_set = store.getCFStmtImmediate(first_set.next).set_local;
    try testing.expectEqual(GuardedList.at(params, 1), second_set.target);
    try testing.expectEqual(second_snapshot.target, second_set.value);
    try testing.expectEqual(jump, second_set.next);
}

test "scalarize sees through pure aliases to field reads" {
    var f = try ScalarizeTest.init(testing.allocator);
    defer f.deinit();
    const store = &f.store;

    // join J(state: {i64, str}):
    //   body: view = state; n = view.0; s = view.1; ret n
    //   remainder: num = 1; text = "x"; wrapper = {num, text};
    //              state := wrapper; jump J
    //
    // Lowered user code reads aggregates through `ref.local` aliases like
    // `view`; the parameter must still scalarize, with the alias replaced by
    // snapshots of the field parameters it reads.
    const state = try store.addLocal(.{ .layout_idx = f.pair });
    const view = try store.addLocal(.{ .layout_idx = f.pair });
    const num = try store.addLocal(.{ .layout_idx = .i64 });
    const text = try store.addLocal(.{ .layout_idx = .str });
    const wrapper = try store.addLocal(.{ .layout_idx = f.pair });
    const n = try store.addLocal(.{ .layout_idx = .i64 });
    const s = try store.addLocal(.{ .layout_idx = .str });
    const join_id = f.freshJoinPointId();

    const ret = try store.addCFStmt(.{ .ret = .{ .value = n } }, .test_fixture);
    const read_s = try store.addCFStmt(.{ .assign_ref = .{
        .target = s,
        .op = .field(view, 1),
        .next = ret,
    } }, .test_fixture);
    const read_n = try store.addCFStmt(.{ .assign_ref = .{
        .target = n,
        .op = .field(view, 0),
        .next = read_s,
    } }, .test_fixture);
    const make_view = try store.addCFStmt(.{ .assign_ref = .{
        .target = view,
        .op = .local(state),
        .next = read_n,
    } }, .test_fixture);

    const jump = try store.addCFStmt(.{ .jump = .{ .target = join_id } }, .test_fixture);
    const set_state = try store.addCFStmt(.{ .set_local = .{
        .target = state,
        .value = wrapper,
        .mode = .initialize_join_param,
        .next = jump,
    } }, .test_fixture);
    const build = try store.addCFStmt(.{ .assign_struct = .{
        .target = wrapper,
        .fields = try store.addLocalSpan(&.{ num, text }),
        .next = set_state,
    } }, .test_fixture);
    const text_assign = try store.addCFStmt(.{ .assign_literal = .{
        .target = text,
        .value = .{ .str_literal = try store.insertStringView("x", 0, 1) },
        .next = build,
    } }, .test_fixture);
    const num_assign = try store.addCFStmt(.{ .assign_literal = .{
        .target = num,
        .value = .{ .i64_literal = .{ .value = 1, .layout_idx = .i64 } },
        .next = text_assign,
    } }, .test_fixture);
    const join = try store.addCFStmt(.{ .join = .{
        .id = join_id,
        .params = try store.addLocalSpan(&.{state}),
        .body = make_view,
        .remainder = num_assign,
    } }, .test_fixture);
    const proc = try store.addProcSpec(.{
        .name = store.freshSyntheticSymbol(),
        .identity = LIR.ProcIdentity.forTest(8),
        .args = LIR.LocalSpan.empty(),
        .body = .some(join),
        .ret_layout = .i64,
    }, .none);

    try run(store, &f.layouts);

    const new_join = store.getCFStmtImmediate(join).join;
    const params = store.getLocalSpan(new_join.params);
    try testing.expectEqual(@as(usize, 2), params.len);

    // The alias's definition now snapshots both field parameters, and the
    // reads alias those snapshots.
    try testing.expectEqual(make_view, store.getCFStmtImmediate(join).join.body);
    const view_0 = store.getCFStmtImmediate(make_view).assign_ref;
    try testing.expectEqual(GuardedList.at(params, 0), view_0.op.source);
    const view_1 = store.getCFStmtImmediate(view_0.next).assign_ref;
    try testing.expectEqual(GuardedList.at(params, 1), view_1.op.source);
    try testing.expectEqual(read_n, view_1.next);
    const new_read_n = store.getCFStmtImmediate(read_n).assign_ref;
    try testing.expectEqual(view_0.target, new_read_n.op.source);
    const new_read_s = store.getCFStmtImmediate(read_s).assign_ref;
    try testing.expectEqual(view_1.target, new_read_s.op.source);
    try testing.expectEqual(join, store.getProcSpecImmediate(proc).body.get().?);
}

test "scalarize reads a deleted struct literal's rewritten operand where the literal stood" {
    var f = try ScalarizeTest.init(testing.allocator);
    defer f.deinit();
    const store = &f.store;

    // v = 1; text = "x"; wrapper = {v, text}; v := 2; n = wrapper.0; t = wrapper.1; ret n
    //
    // `v` is written again after the literal reads it, so the read of
    // field 0 must keep the value the literal saw.
    const v = try store.addLocal(.{ .layout_idx = .i64 });
    const two = try store.addLocal(.{ .layout_idx = .i64 });
    const text = try store.addLocal(.{ .layout_idx = .str });
    const wrapper = try store.addLocal(.{ .layout_idx = f.pair });
    const n = try store.addLocal(.{ .layout_idx = .i64 });
    const t = try store.addLocal(.{ .layout_idx = .str });

    const ret = try store.addCFStmt(.{ .ret = .{ .value = n } }, .test_fixture);
    const read_t = try store.addCFStmt(.{ .assign_ref = .{ .target = t, .op = .field(wrapper, 1), .next = ret } }, .test_fixture);
    const read_n = try store.addCFStmt(.{ .assign_ref = .{ .target = n, .op = .field(wrapper, 0), .next = read_t } }, .test_fixture);
    const rewrite_v = try store.addCFStmt(.{ .set_local = .{ .target = v, .value = two, .mode = .replace_existing, .next = read_n } }, .test_fixture);
    const build = try store.addCFStmt(.{ .assign_struct = .{
        .target = wrapper,
        .fields = try store.addLocalSpan(&.{ v, text }),
        .next = rewrite_v,
    } }, .test_fixture);
    const text_assign = try store.addCFStmt(.{ .assign_literal = .{
        .target = text,
        .value = .{ .str_literal = try store.insertStringView("x", 0, 1) },
        .next = build,
    } }, .test_fixture);
    const two_assign = try store.addCFStmt(.{ .assign_literal = .{
        .target = two,
        .value = .{ .i64_literal = .{ .value = 2, .layout_idx = .i64 } },
        .next = text_assign,
    } }, .test_fixture);
    const v_assign = try store.addCFStmt(.{ .assign_literal = .{
        .target = v,
        .value = .{ .i64_literal = .{ .value = 1, .layout_idx = .i64 } },
        .next = two_assign,
    } }, .test_fixture);
    _ = try store.addProcSpec(.{
        .name = store.freshSyntheticSymbol(),
        .identity = LIR.ProcIdentity.forTest(14),
        .args = LIR.LocalSpan.empty(),
        .body = .some(v_assign),
        .ret_layout = .i64,
    }, .none);

    try run(store, &f.layouts);

    // The literal became a snapshot of `v` alone; `text` is written once and
    // is read directly.
    const snapshot = store.getCFStmtImmediate(build).assign_ref;
    try testing.expectEqual(v, snapshot.op.source);
    try testing.expectEqual(rewrite_v, snapshot.next);
    try testing.expectEqual(snapshot.target, store.getCFStmtImmediate(read_n).assign_ref.op.source);
    try testing.expectEqual(text, store.getCFStmtImmediate(read_t).assign_ref.op.source);
}

test "scalarize reads a deleted single-variant tag's rewritten payload where the tag stood" {
    var f = try ScalarizeTest.init(testing.allocator);
    defer f.deinit();
    const store = &f.store;
    const wrapped = try f.layouts.putTagUnion(&.{.i64});

    // v = 1; w = W(v); v := 2; n = w.payload; ret n
    const v = try store.addLocal(.{ .layout_idx = .i64 });
    const two = try store.addLocal(.{ .layout_idx = .i64 });
    const w = try store.addLocal(.{ .layout_idx = wrapped });
    const n = try store.addLocal(.{ .layout_idx = .i64 });

    const ret = try store.addCFStmt(.{ .ret = .{ .value = n } }, .test_fixture);
    const read_n = try store.addCFStmt(.{ .assign_ref = .{ .target = n, .op = .tagPayloadStruct(w, 0, 0), .next = ret } }, .test_fixture);
    const rewrite_v = try store.addCFStmt(.{ .set_local = .{ .target = v, .value = two, .mode = .replace_existing, .next = read_n } }, .test_fixture);
    const build = try store.addCFStmt(.{ .assign_tag = .{
        .target = w,
        .variant_index = 0,
        .discriminant = 0,
        .payload = v,
        .next = rewrite_v,
    } }, .test_fixture);
    const two_assign = try store.addCFStmt(.{ .assign_literal = .{
        .target = two,
        .value = .{ .i64_literal = .{ .value = 2, .layout_idx = .i64 } },
        .next = build,
    } }, .test_fixture);
    const v_assign = try store.addCFStmt(.{ .assign_literal = .{
        .target = v,
        .value = .{ .i64_literal = .{ .value = 1, .layout_idx = .i64 } },
        .next = two_assign,
    } }, .test_fixture);
    _ = try store.addProcSpec(.{
        .name = store.freshSyntheticSymbol(),
        .identity = LIR.ProcIdentity.forTest(15),
        .args = LIR.LocalSpan.empty(),
        .body = .some(v_assign),
        .ret_layout = .i64,
    }, .none);

    try run(store, &f.layouts);

    const snapshot = store.getCFStmtImmediate(build).assign_ref;
    try testing.expectEqual(v, snapshot.op.source);
    try testing.expectEqual(rewrite_v, snapshot.next);
    try testing.expectEqual(snapshot.target, store.getCFStmtImmediate(read_n).assign_ref.op.source);
}

/// Scalarize `t = B(x); view = t; d = discriminant view; n = payload view` over
/// `[A(i64), B(i64)]`, reading the payload of the variant `read`, and return
/// the statements that define `t`, `d` and `n`.
fn testLocalTagReads(read: u16) (Allocator.Error || error{ TestExpectedEqual, TestUnexpectedResult })![3]LIR.CFStmt {
    var f = try ScalarizeTest.init(testing.allocator);
    defer f.deinit();
    const store = &f.store;
    const x = try store.addLocal(.{ .layout_idx = .i64 });
    const t = try store.addLocal(.{ .layout_idx = try f.layouts.putTagUnion(&.{ .i64, .i64 }) });
    const view = try store.addLocal(.{ .layout_idx = store.getLocal(t).layout_idx });
    const d = try store.addLocal(.{ .layout_idx = .u32 });
    const n = try store.addLocal(.{ .layout_idx = .i64 });

    const ret = try store.addCFStmt(.{ .ret = .{ .value = n } }, .test_fixture);
    const debug = try store.addCFStmt(.{ .debug = .{ .message = d, .next = ret } }, .test_fixture);
    const read_n = try store.addCFStmt(.{ .assign_ref = .{ .target = n, .op = .tagPayloadStruct(view, read, read), .next = debug } }, .test_fixture);
    const read_d = try store.addCFStmt(.{ .assign_ref = .{ .target = d, .op = .discriminant(view), .next = read_n } }, .test_fixture);
    const alias = try store.addCFStmt(.{ .assign_ref = .{ .target = view, .op = .local(t), .next = read_d } }, .test_fixture);
    const build = try store.addCFStmt(.{ .assign_tag = .{ .target = t, .variant_index = 1, .discriminant = 1, .payload = x, .next = alias } }, .test_fixture);
    _ = try store.addProcSpec(.{
        .name = store.freshSyntheticSymbol(),
        .identity = LIR.ProcIdentity.forTest(16),
        .args = try store.addLocalSpan(&.{x}),
        .body = .some(build),
        .ret_layout = .i64,
    }, .none);
    try run(store, &f.layouts);
    const n_stmt = store.getCFStmtImmediate(read_n).*;
    if (n_stmt.assign_ref.op.kind == .local) try testing.expectEqual(x, n_stmt.assign_ref.op.source);
    return .{ store.getCFStmtImmediate(build).*, store.getCFStmtImmediate(read_d).*, n_stmt };
}

test "scalarize reads the payload and discriminant of the variant a local tag holds" {
    _, const d, const n = try testLocalTagReads(1);
    try testing.expectEqual(1, d.assign_literal.value.i64_literal.value);
    try testing.expectEqual(LIR.RefOp.Kind.local, n.assign_ref.op.kind);
}

test "scalarize keeps a local tag that a join parameter is initialized with" {
    // `t = B(x); d = discriminant t; join j [param] { ret param }; param := t; jump j`
    var f = try ScalarizeTest.init(testing.allocator);
    defer f.deinit();
    const store = &f.store;
    const union_layout = try f.layouts.putTagUnion(&.{ .i64, .i64 });
    const x = try store.addLocal(.{ .layout_idx = .i64 });
    const t = try store.addLocal(.{ .layout_idx = union_layout });
    const param = try store.addLocal(.{ .layout_idx = union_layout });
    const d = try store.addLocal(.{ .layout_idx = .u32 });
    const join_id = f.freshJoinPointId();

    const ret = try store.addCFStmt(.{ .ret = .{ .value = param } }, .test_fixture);
    const jump = try store.addCFStmt(.{ .jump = .{ .target = join_id } }, .test_fixture);
    const write = try store.addCFStmt(.{ .set_local = .{ .target = param, .value = t, .mode = .initialize_join_param, .next = jump } }, .test_fixture);
    const join = try store.addCFStmt(.{ .join = .{ .id = join_id, .params = try store.addLocalSpan(&.{param}), .body = ret, .remainder = write } }, .test_fixture);
    const debug = try store.addCFStmt(.{ .debug = .{ .message = d, .next = join } }, .test_fixture);
    const read_d = try store.addCFStmt(.{ .assign_ref = .{ .target = d, .op = .discriminant(t), .next = debug } }, .test_fixture);
    const build = try store.addCFStmt(.{ .assign_tag = .{ .target = t, .variant_index = 1, .discriminant = 1, .payload = x, .next = read_d } }, .test_fixture);
    const proc = try store.addProcSpec(.{
        .name = store.freshSyntheticSymbol(),
        .identity = LIR.ProcIdentity.forTest(17),
        .args = try store.addLocalSpan(&.{x}),
        .body = .some(build),
        .ret_layout = union_layout,
    }, .none);
    try run(store, &f.layouts);

    try testing.expectEqual(build, store.getProcSpecImmediate(proc).body.get().?);
    try testing.expectEqual(t, store.getCFStmtImmediate(build).assign_tag.target);
    try testing.expectEqual(t, store.getCFStmtImmediate(write).set_local.value);
}

test "scalarize keeps a local tag that is read as another variant" {
    const t, const d, const n = try testLocalTagReads(0);
    try testing.expect(t == .assign_tag);
    try testing.expectEqual(LIR.RefOp.Kind.discriminant, d.assign_ref.op.kind);
    try testing.expectEqual(LIR.RefOp.Kind.tag_payload_struct, n.assign_ref.op.kind);
}

test "scalarize keeps parameters whose alias escapes whole" {
    var f = try ScalarizeTest.init(testing.allocator);
    defer f.deinit();
    const store = &f.store;

    // Like the alias test, but the alias is also returned whole, so the
    // parameter must keep its shape.
    const state = try store.addLocal(.{ .layout_idx = f.pair });
    const view = try store.addLocal(.{ .layout_idx = f.pair });
    const num = try store.addLocal(.{ .layout_idx = .i64 });
    const text = try store.addLocal(.{ .layout_idx = .str });
    const wrapper = try store.addLocal(.{ .layout_idx = f.pair });
    const n = try store.addLocal(.{ .layout_idx = .i64 });
    const join_id = f.freshJoinPointId();

    const ret = try store.addCFStmt(.{ .ret = .{ .value = view } }, .test_fixture);
    const read_n = try store.addCFStmt(.{ .assign_ref = .{
        .target = n,
        .op = .field(view, 0),
        .next = ret,
    } }, .test_fixture);
    const make_view = try store.addCFStmt(.{ .assign_ref = .{
        .target = view,
        .op = .local(state),
        .next = read_n,
    } }, .test_fixture);

    const jump = try store.addCFStmt(.{ .jump = .{ .target = join_id } }, .test_fixture);
    const set_state = try store.addCFStmt(.{ .set_local = .{
        .target = state,
        .value = wrapper,
        .mode = .initialize_join_param,
        .next = jump,
    } }, .test_fixture);
    const build = try store.addCFStmt(.{ .assign_struct = .{
        .target = wrapper,
        .fields = try store.addLocalSpan(&.{ num, text }),
        .next = set_state,
    } }, .test_fixture);
    const text_assign = try store.addCFStmt(.{ .assign_literal = .{
        .target = text,
        .value = .{ .str_literal = try store.insertStringView("x", 0, 1) },
        .next = build,
    } }, .test_fixture);
    const num_assign = try store.addCFStmt(.{ .assign_literal = .{
        .target = num,
        .value = .{ .i64_literal = .{ .value = 1, .layout_idx = .i64 } },
        .next = text_assign,
    } }, .test_fixture);
    const join = try store.addCFStmt(.{ .join = .{
        .id = join_id,
        .params = try store.addLocalSpan(&.{state}),
        .body = make_view,
        .remainder = num_assign,
    } }, .test_fixture);
    _ = try store.addProcSpec(.{
        .name = store.freshSyntheticSymbol(),
        .identity = LIR.ProcIdentity.forTest(7),
        .args = LIR.LocalSpan.empty(),
        .body = .some(join),
        .ret_layout = f.pair,
    }, .none);

    try run(store, &f.layouts);

    const new_join = store.getCFStmtImmediate(join).join;
    const params = store.getLocalSpan(new_join.params);
    try testing.expectEqual(@as(usize, 1), params.len);
    try testing.expectEqual(state, GuardedList.at(params, 0));
}

test "scalarize seeds field parameters from a non-literal initializer" {
    var f = try ScalarizeTest.init(testing.allocator);
    defer f.deinit();
    const store = &f.store;

    // join J(state: {i64, str}):
    //   body: n = state.0; s = state.1; ret n
    //   remainder: init = <static literal>; state := init; jump J
    //
    // The initializer is not a struct build, so the write is replaced by
    // per-field reads of it. This is the shape comptime-evaluated initial
    // state lowers to.
    const state = try store.addLocal(.{ .layout_idx = f.pair });
    const init_value = try store.addLocal(.{ .layout_idx = f.pair });
    const n = try store.addLocal(.{ .layout_idx = .i64 });
    const s = try store.addLocal(.{ .layout_idx = .str });
    const join_id = f.freshJoinPointId();

    const ret = try store.addCFStmt(.{ .ret = .{ .value = n } }, .test_fixture);
    const read_s = try store.addCFStmt(.{ .assign_ref = .{
        .target = s,
        .op = .field(state, 1),
        .next = ret,
    } }, .test_fixture);
    const read_n = try store.addCFStmt(.{ .assign_ref = .{
        .target = n,
        .op = .field(state, 0),
        .next = read_s,
    } }, .test_fixture);

    const jump = try store.addCFStmt(.{ .jump = .{ .target = join_id } }, .test_fixture);
    const set_state = try store.addCFStmt(.{ .set_local = .{
        .target = state,
        .value = init_value,
        .mode = .initialize_join_param,
        .next = jump,
    } }, .test_fixture);
    const init_assign = try store.addCFStmt(.{ .assign_literal = .{
        .target = init_value,
        .value = .{ .i64_literal = .{ .value = 0, .layout_idx = .i64 } },
        .next = set_state,
    } }, .test_fixture);
    const join = try store.addCFStmt(.{ .join = .{
        .id = join_id,
        .params = try store.addLocalSpan(&.{state}),
        .body = read_n,
        .remainder = init_assign,
    } }, .test_fixture);
    _ = try store.addProcSpec(.{
        .name = store.freshSyntheticSymbol(),
        .identity = LIR.ProcIdentity.forTest(6),
        .args = LIR.LocalSpan.empty(),
        .body = .some(join),
        .ret_layout = .i64,
    }, .none);

    try run(store, &f.layouts);

    const new_join = store.getCFStmtImmediate(join).join;
    const params = store.getLocalSpan(new_join.params);
    try testing.expectEqual(@as(usize, 2), params.len);

    // The write became: read init.0; read init.1; set P0; set P1; jump.
    const first_read = store.getCFStmtImmediate(set_state).assign_ref;
    try testing.expectEqual(init_value, first_read.op.source);
    try testing.expectEqual(@as(u32, 0), first_read.op.index);
    const second_read = store.getCFStmtImmediate(first_read.next).assign_ref;
    try testing.expectEqual(init_value, second_read.op.source);
    try testing.expectEqual(@as(u32, 1), second_read.op.index);
    const first_set = store.getCFStmtImmediate(second_read.next).set_local;
    try testing.expectEqual(GuardedList.at(params, 0), first_set.target);
    try testing.expectEqual(first_read.target, first_set.value);
    const second_set = store.getCFStmtImmediate(first_set.next).set_local;
    try testing.expectEqual(GuardedList.at(params, 1), second_set.target);
    try testing.expectEqual(jump, second_set.next);

    // The field reads alias the new parameters.
    const new_read_n = store.getCFStmtImmediate(read_n).assign_ref;
    try testing.expectEqual(GuardedList.at(params, 0), new_read_n.op.source);
    const new_read_s = store.getCFStmtImmediate(read_s).assign_ref;
    try testing.expectEqual(GuardedList.at(params, 1), new_read_s.op.source);
}

test "scalarize splits a parameter shared by two joins" {
    var f = try ScalarizeTest.init(testing.allocator);
    defer f.deinit();
    const store = &f.store;

    // Lowering shares one local as the parameter of nested joins:
    //   join OUTER(state):
    //     body: n = state.0; ret n
    //     remainder:
    //       join INNER(state):
    //         body: s = state.1; jump OUTER
    //         remainder: num = 1; text = "x"; state = {num, text}; jump INNER
    //
    // Both joins scalarize in one round onto one shared set of field
    // parameters, exactly as they shared the struct parameter: the build's
    // splat initializes the fields for both, and values carried from INNER
    // to OUTER stay in the shared field locals across the jump.
    const state = try store.addLocal(.{ .layout_idx = f.pair });
    const num = try store.addLocal(.{ .layout_idx = .i64 });
    const text = try store.addLocal(.{ .layout_idx = .str });
    const n = try store.addLocal(.{ .layout_idx = .i64 });
    const s = try store.addLocal(.{ .layout_idx = .str });
    const outer_id = f.freshJoinPointId();
    const inner_id = f.freshJoinPointId();

    const ret = try store.addCFStmt(.{ .ret = .{ .value = n } }, .test_fixture);
    const read_n = try store.addCFStmt(.{ .assign_ref = .{
        .target = n,
        .op = .field(state, 0),
        .next = ret,
    } }, .test_fixture);

    const jump_outer = try store.addCFStmt(.{ .jump = .{ .target = outer_id } }, .test_fixture);
    const read_s = try store.addCFStmt(.{ .assign_ref = .{
        .target = s,
        .op = .field(state, 1),
        .next = jump_outer,
    } }, .test_fixture);

    const jump_inner = try store.addCFStmt(.{ .jump = .{ .target = inner_id } }, .test_fixture);
    const build = try store.addCFStmt(.{ .assign_struct = .{
        .target = state,
        .fields = try store.addLocalSpan(&.{ num, text }),
        .next = jump_inner,
    } }, .test_fixture);
    const text_assign = try store.addCFStmt(.{ .assign_literal = .{
        .target = text,
        .value = .{ .str_literal = try store.insertStringView("x", 0, 1) },
        .next = build,
    } }, .test_fixture);
    const num_assign = try store.addCFStmt(.{ .assign_literal = .{
        .target = num,
        .value = .{ .i64_literal = .{ .value = 1, .layout_idx = .i64 } },
        .next = text_assign,
    } }, .test_fixture);
    const inner = try store.addCFStmt(.{ .join = .{
        .id = inner_id,
        .params = try store.addLocalSpan(&.{state}),
        .body = read_s,
        .remainder = num_assign,
    } }, .test_fixture);
    const outer = try store.addCFStmt(.{ .join = .{
        .id = outer_id,
        .params = try store.addLocalSpan(&.{state}),
        .body = read_n,
        .remainder = inner,
    } }, .test_fixture);
    _ = try store.addProcSpec(.{
        .name = store.freshSyntheticSymbol(),
        .identity = LIR.ProcIdentity.forTest(5),
        .args = LIR.LocalSpan.empty(),
        .body = .some(outer),
        .ret_layout = .i64,
    }, .none);

    try run(store, &f.layouts);

    // Both spans carry the same field parameters in the struct's place.
    const outer_params = store.getLocalSpan(store.getCFStmtImmediate(outer).join.params);
    try testing.expectEqual(@as(usize, 2), outer_params.len);
    const inner_params = store.getLocalSpan(store.getCFStmtImmediate(inner).join.params);
    try testing.expectEqual(@as(usize, 2), inner_params.len);
    try testing.expectEqual(GuardedList.at(outer_params, 0), GuardedList.at(inner_params, 0));
    try testing.expectEqual(GuardedList.at(outer_params, 1), GuardedList.at(inner_params, 1));

    // The build became snapshot reads of its operands feeding per-field
    // writes.
    const first_snap = store.getCFStmtImmediate(build).assign_ref;
    try testing.expectEqual(num, first_snap.op.source);
    const second_snap = store.getCFStmtImmediate(first_snap.next).assign_ref;
    try testing.expectEqual(text, second_snap.op.source);
    const first_write = store.getCFStmtImmediate(second_snap.next).set_local;
    try testing.expectEqual(GuardedList.at(inner_params, 0), first_write.target);
    try testing.expectEqual(first_snap.target, first_write.value);
    const second_write = store.getCFStmtImmediate(first_write.next).set_local;
    try testing.expectEqual(GuardedList.at(inner_params, 1), second_write.target);
    try testing.expectEqual(second_snap.target, second_write.value);
    try testing.expectEqual(jump_inner, second_write.next);

    // Each join's field reads alias the shared field parameters.
    const new_read_n = store.getCFStmtImmediate(read_n).assign_ref;
    try testing.expectEqual(GuardedList.at(outer_params, 0), new_read_n.op.source);
    const new_read_s = store.getCFStmtImmediate(read_s).assign_ref;
    try testing.expectEqual(GuardedList.at(inner_params, 1), new_read_s.op.source);
}

test "scalarize batches independent constructors without recollecting each one" {
    var fixture = try ScalarizeTest.init(testing.allocator);
    defer fixture.deinit();
    const store = &fixture.store;
    const number = try store.addLocal(.{ .layout_idx = .i64 });
    const text = try store.addLocal(.{ .layout_idx = .str });
    var body = try store.addCFStmt(.{ .ret = .{ .value = number } }, .test_fixture);
    for (0..500) |_| {
        const wrapper = try store.addLocal(.{ .layout_idx = fixture.pair });
        const projected = try store.addLocal(.{ .layout_idx = .i64 });
        body = try store.addCFStmt(.{ .assign_ref = .{
            .target = projected,
            .op = .field(wrapper, 0),
            .next = body,
        } }, .test_fixture);
        body = try store.addCFStmt(.{ .assign_struct = .{
            .target = wrapper,
            .fields = try store.addLocalSpan(&.{ number, text }),
            .next = body,
        } }, .test_fixture);
    }
    _ = try store.addProcSpec(.{
        .name = store.freshSyntheticSymbol(),
        .identity = LIR.ProcIdentity.forTest(4),
        .args = try store.addLocalSpan(&.{ number, text }),
        .body = .some(body),
        .ret_layout = .i64,
    }, .none);
    var metrics = Metrics{};
    try runMeasured(store, &fixture.layouts, &metrics);
    try testing.expect(metrics.collected_statements < 5000);
}

test "scalarize dissolves nested wrappers in one round" {
    var fixture = try ScalarizeTest.init(testing.allocator);
    defer fixture.deinit();
    const store = &fixture.store;
    const depth = 1000;
    var layouts: [depth + 1]layout_mod.Idx = undefined;
    layouts[0] = .i64;
    for (1..depth + 1) |level| {
        layouts[level] = try fixture.layouts.putStructFields(&[_]layout_mod.StructField{
            .{ .index = 0, .layout = layouts[level - 1] },
        });
    }
    // wrappers[level] = struct(wrappers[level - 1]); reads[level] projects
    // field 0 out of reads[level + 1], starting from the outermost wrapper.
    var wrappers: [depth + 1]LIR.LocalId = undefined;
    var reads: [depth]LIR.LocalId = undefined;
    for (0..depth + 1) |level| wrappers[level] = try store.addLocal(.{ .layout_idx = layouts[level] });
    for (0..depth) |level| reads[level] = try store.addLocal(.{ .layout_idx = layouts[level] });
    var body = try store.addCFStmt(.{ .ret = .{ .value = reads[0] } }, .test_fixture);
    for (0..depth) |level| {
        body = try store.addCFStmt(.{ .assign_ref = .{
            .target = reads[level],
            .op = .field(if (level + 1 == depth) wrappers[depth] else reads[level + 1], 0),
            .next = body,
        } }, .test_fixture);
    }
    var level: usize = depth;
    while (level != 0) : (level -= 1) {
        body = try store.addCFStmt(.{ .assign_struct = .{
            .target = wrappers[level],
            .fields = try store.addLocalSpan(&.{wrappers[level - 1]}),
            .next = body,
        } }, .test_fixture);
    }
    _ = try store.addProcSpec(.{
        .name = store.freshSyntheticSymbol(),
        .identity = LIR.ProcIdentity.forTest(5),
        .args = try store.addLocalSpan(wrappers[0..1]),
        .body = .some(body),
        .ret_layout = .i64,
    }, .none);
    var metrics = Metrics{};
    try runMeasured(store, &fixture.layouts, &metrics);
    // One eliminating round and one confirming round, each collecting the
    // proc's statements twice.
    try testing.expect(metrics.collected_statements <= 4 * (2 * depth + 1));
    const final_body = store.getProcSpecImmediate(@fromBackingInt(@intCast(@as(u32, 0)))).body.get().?;
    const first = store.getCFStmt(final_body);
    try testing.expect(first == .assign_ref);
    try testing.expectEqual(reads[0], first.assign_ref.target);
    try testing.expectEqual(LIR.RefOp.local(wrappers[0]), first.assign_ref.op);
}

test "scalarize propagates escaping alias chains in linear work" {
    var fixture = try ScalarizeTest.init(testing.allocator);
    defer fixture.deinit();
    const store = &fixture.store;
    var aliases: [65]LIR.LocalId = undefined;
    for (&aliases) |*alias| alias.* = try store.addLocal(.{ .layout_idx = fixture.pair });
    var index: usize = aliases.len - 1;
    var body = try store.addCFStmt(.{ .ret = .{ .value = aliases[index] } }, .test_fixture);
    while (index != 0) {
        body = try store.addCFStmt(.{ .assign_ref = .{
            .target = aliases[index],
            .op = .local(aliases[index - 1]),
            .next = body,
        } }, .test_fixture);
        index -= 1;
    }
    _ = try store.addProcSpec(.{
        .name = store.freshSyntheticSymbol(),
        .identity = LIR.ProcIdentity.forTest(3),
        .args = try store.addLocalSpan(aliases[0..1]),
        .body = .some(body),
        .ret_layout = fixture.pair,
    }, .none);
    var metrics = Metrics{};
    try runMeasured(store, &fixture.layouts, &metrics);
    try testing.expect(metrics.alias_edges <= aliases.len);
    try testing.expectEqual(body, store.getProcSpecImmediate(@fromBackingInt(@intCast(@as(u32, 0)))).body.get().?);
}

test "scalarize keeps a constructor with an alias definition and its source" {
    var fixture = try ScalarizeTest.init(testing.allocator);
    defer fixture.deinit();
    const store = &fixture.store;
    const first = try store.addLocal(.{ .layout_idx = .i64 });
    const second = try store.addLocal(.{ .layout_idx = .i64 });
    const text = try store.addLocal(.{ .layout_idx = .str });
    const source = try store.addLocal(.{ .layout_idx = fixture.pair });
    const alias = try store.addLocal(.{ .layout_idx = fixture.pair });
    const result = try store.addLocal(.{ .layout_idx = .i64 });
    const ret = try store.addCFStmt(.{ .ret = .{ .value = result } }, .test_fixture);
    const overwrite = try store.addCFStmt(.{ .assign_struct = .{
        .target = alias,
        .fields = try store.addLocalSpan(&.{ second, text }),
        .next = ret,
    } }, .test_fixture);
    const read = try store.addCFStmt(.{ .assign_ref = .{
        .target = result,
        .op = .field(alias, 0),
        .next = overwrite,
    } }, .test_fixture);
    const copy = try store.addCFStmt(.{ .assign_ref = .{
        .target = alias,
        .op = .local(source),
        .next = read,
    } }, .test_fixture);
    const original = try store.addCFStmt(.{ .assign_struct = .{
        .target = source,
        .fields = try store.addLocalSpan(&.{ first, text }),
        .next = copy,
    } }, .test_fixture);
    const proc = try store.addProcSpec(.{
        .name = store.freshSyntheticSymbol(),
        .identity = LIR.ProcIdentity.forTest(2),
        .args = try store.addLocalSpan(&.{ first, second, text }),
        .body = .some(original),
        .ret_layout = .i64,
    }, .none);
    try run(store, &fixture.layouts);
    try testing.expectEqual(original, store.getProcSpecImmediate(proc).body.get().?);
    try testing.expect(store.getCFStmtImmediate(read).assign_ref.op.kind == .field);
    try testing.expectEqual(alias, store.getCFStmtImmediate(read).assign_ref.op.source);
}

test "scalarize propagates an escaping whole value through a long alias chain" {
    var f = try ScalarizeTest.init(testing.allocator);
    defer f.deinit();
    const store = &f.store;
    const num = try store.addLocal(.{ .layout_idx = .i64 });
    const text = try store.addLocal(.{ .layout_idx = .str });
    const record = try store.addLocal(.{ .layout_idx = f.pair });
    const field = try store.addLocal(.{ .layout_idx = .i64 });
    var locals = std.ArrayList(LIR.LocalId).empty;
    defer locals.deinit(testing.allocator);
    try locals.append(testing.allocator, record);
    for (0..5000) |_| try locals.append(testing.allocator, try store.addLocal(.{ .layout_idx = f.pair }));
    const result = locals.items[locals.items.len - 1];
    const ret = try store.addCFStmt(.{ .ret = .{ .value = result } }, .test_fixture);
    var body = ret;
    var index = locals.items.len - 1;
    while (index > 0) : (index -= 1) {
        body = try store.addCFStmt(.{ .assign_ref = .{
            .target = locals.items[index],
            .op = .local(locals.items[index - 1]),
            .next = body,
        } }, .test_fixture);
    }
    body = try store.addCFStmt(.{ .assign_ref = .{ .target = field, .op = .field(record, 0), .next = body } }, .test_fixture);
    const build = try store.addCFStmt(.{ .assign_struct = .{ .target = record, .fields = try store.addLocalSpan(&.{ num, text }), .next = body } }, .test_fixture);
    const proc_id = try store.addProcSpec(.{ .name = store.freshSyntheticSymbol(), .identity = LIR.ProcIdentity.forTest(1), .args = try store.addLocalSpan(&.{ num, text }), .body = .some(build), .ret_layout = f.pair }, .none);
    try run(store, &f.layouts);
    // The field read does not justify deleting the constructor: the last
    // alias returns the entire record, so that use must reach its producer.
    try testing.expectEqual(build, store.getProcSpecImmediate(proc_id).body.get().?);
    try testing.expect(store.getCFStmtImmediate(build).* == .assign_struct);
    try testing.expectEqual(result, store.getCFStmtImmediate(ret).ret.value);
}

test "scalarize alias roots share resolved tails and identify cycles explicitly" {
    const allocator = testing.allocator;
    var aliases = collections.DenseMap(LIR.LocalId, AliasDef).init(allocator);
    defer aliases.deinit();
    var transparent = collections.DenseMap(LIR.LocalId, void).init(allocator);
    defer transparent.deinit();
    // Root resolution never reads statement IDs; this fixture only supplies alias edges.
    const unused_stmt: LIR.CFStmtId = undefined;
    for (0..10_000) |index| {
        const local: LIR.LocalId = @fromBackingInt(@intCast(@as(u32, @intCast(index))));
        try aliases.put(local, .{ .stmt = unused_stmt, .source = @fromBackingInt(@intCast(@as(u32, @intCast(index + 1)))), .def_count = 1 });
        try transparent.put(local, {});
    }
    // A cycle and a separate incoming edge have no constructor/parameter
    // root. Their exact graph is retained instead of selecting a guessed root.
    for ([_]u32{ 10_002, 10_001, 10_002 }, 10_001..) |source, index| {
        const local: LIR.LocalId = @fromBackingInt(@intCast(@as(u32, @intCast(index))));
        try aliases.put(local, .{ .stmt = unused_stmt, .source = @fromBackingInt(@intCast(source)), .def_count = 1 });
        try transparent.put(local, {});
    }
    try resolveTransparentRoots(allocator, &aliases, &transparent, null);
    for (0..10_000) |index| {
        const def = aliases.get(@fromBackingInt(@intCast(@as(u32, @intCast(index))))).?;
        try testing.expectEqual(.complete, def.root_state);
        try testing.expectEqual(@as(LIR.LocalId, @fromBackingInt(@intCast(10_000))), def.root.get().?);
    }
    for (10_001..10_004) |index| {
        const def = aliases.get(@fromBackingInt(@intCast(@as(u32, @intCast(index))))).?;
        try testing.expectEqual(.complete, def.root_state);
        try testing.expectEqual(null, def.root.get());
    }
}

const WholeRead = enum {
    /// Before the iteration reads the fields.
    inside_loop,
    /// After the iteration has read the fields.
    last_in_iteration,
    after_loop,
};

/// `join j [state] { if more { state := struct(state.0, state.1); jump j } else ret }`,
/// where one of the two arms also reads `state` whole into a list. Returns how
/// many parameters `j` has after the pass, and how many structs the procedure
/// builds.
fn testLoopWithWholeRead(pair: enum { counted, uncounted }, read: WholeRead) (Allocator.Error || error{TestUnexpectedResult})!struct { params: usize, builds: usize } {
    var f = try ScalarizeTest.init(testing.allocator);
    defer f.deinit();
    const store = &f.store;
    const second: layout_mod.Idx = if (pair == .counted) .str else .i64;
    const state_layout = if (pair == .counted) f.pair else try f.layouts.putStructFields(&.{ .{ .index = 0, .layout = .i64 }, .{ .index = 1, .layout = .i64 } });
    const list = try f.layouts.insertList(state_layout);

    const more = try store.addLocal(.{ .layout_idx = .bool });
    const first_in = try store.addLocal(.{ .layout_idx = .i64 });
    const second_in = try store.addLocal(.{ .layout_idx = second });
    const initial = try store.addLocal(.{ .layout_idx = state_layout });
    const state = try store.addLocal(.{ .layout_idx = state_layout });
    const whole = try store.addLocal(.{ .layout_idx = state_layout });
    const held = try store.addLocal(.{ .layout_idx = list });
    const first = try store.addLocal(.{ .layout_idx = .i64 });
    const rest = try store.addLocal(.{ .layout_idx = second });
    const next_state = try store.addLocal(.{ .layout_idx = state_layout });
    const join_id = f.freshJoinPointId();

    const jump_back = try store.addCFStmt(.{ .jump = .{ .target = join_id } }, .test_fixture);
    var again = try store.addCFStmt(.{ .set_local = .{ .target = state, .value = next_state, .mode = .initialize_join_param, .next = jump_back } }, .test_fixture);
    again = try store.addCFStmt(.{ .assign_struct = .{ .target = next_state, .fields = try store.addLocalSpan(&.{ first, rest }), .next = again } }, .test_fixture);
    const list_whole = struct {
        fn add(to: *LirStore, target: LIR.LocalId, copy: LIR.LocalId, param: LIR.LocalId, next: LIR.CFStmtId) Allocator.Error!LIR.CFStmtId {
            const use = try to.addCFStmt(.{ .assign_list = .{ .target = target, .elems = try to.addLocalSpan(&.{copy}), .next = next } }, .test_fixture);
            return to.addCFStmt(.{ .assign_ref = .{ .target = copy, .op = .local(param), .next = use } }, .test_fixture);
        }
    }.add;
    if (read == .last_in_iteration) again = try list_whole(store, held, whole, state, again);
    again = try store.addCFStmt(.{ .assign_ref = .{ .target = rest, .op = .field(state, 1), .next = again } }, .test_fixture);
    again = try store.addCFStmt(.{ .assign_ref = .{ .target = first, .op = .field(state, 0), .next = again } }, .test_fixture);
    if (read == .inside_loop) again = try list_whole(store, held, whole, state, again);
    var done = try store.addCFStmt(.{ .ret = .{ .value = first_in } }, .test_fixture);
    if (read == .after_loop) done = try list_whole(store, held, whole, state, done);
    const body = try store.addCFStmt(.{ .switch_stmt = .{
        .cond = more,
        .branches = try store.addCFSwitchBranches(&.{.{ .value = 1, .body = again }}),
        .default_branch = done,
    } }, .test_fixture);

    var enter = try store.addCFStmt(.{ .jump = .{ .target = join_id } }, .test_fixture);
    enter = try store.addCFStmt(.{ .set_local = .{ .target = state, .value = initial, .mode = .initialize_join_param, .next = enter } }, .test_fixture);
    enter = try store.addCFStmt(.{ .assign_struct = .{ .target = initial, .fields = try store.addLocalSpan(&.{ first_in, second_in }), .next = enter } }, .test_fixture);
    const join = try store.addCFStmt(.{ .join = .{ .id = join_id, .params = try store.addLocalSpan(&.{state}), .body = body, .remainder = enter } }, .test_fixture);
    _ = try store.addProcSpec(.{
        .name = store.freshSyntheticSymbol(),
        .identity = LIR.ProcIdentity.forTest(10),
        .args = try store.addLocalSpan(&.{ more, first_in, second_in }),
        .body = .some(join),
        .ret_layout = .i64,
    }, .none);

    try run(store, &f.layouts);

    var builds: usize = 0;
    var walk = try body_clone.ReachableStmts.init(store, join);
    defer walk.deinit();
    while (try walk.next()) |stmt_id| {
        if (store.getCFStmtImmediate(stmt_id).* == .assign_struct) builds += 1;
    }
    return .{ .params = store.getLocalSpan(store.getCFStmtImmediate(join).join.params).len, .builds = builds };
}

test "scalarize splits loop state that is read whole only after the loop" {
    const split = try testLoopWithWholeRead(.counted, .after_loop);
    try testing.expectEqual(@as(usize, 2), split.params);
    // The one build left is the finished state's.
    try testing.expectEqual(@as(usize, 1), split.builds);
}

test "scalarize splits counted loop state whose last use in an iteration reads it whole" {
    const split = try testLoopWithWholeRead(.counted, .last_in_iteration);
    try testing.expectEqual(@as(usize, 2), split.params);
    try testing.expectEqual(@as(usize, 1), split.builds);
}

test "scalarize keeps counted loop state that is read whole before its fields are read" {
    const kept = try testLoopWithWholeRead(.counted, .inside_loop);
    try testing.expectEqual(@as(usize, 1), kept.params);
    try testing.expectEqual(@as(usize, 2), kept.builds);
}

test "scalarize splits uncounted loop state that is read whole inside the loop" {
    const split = try testLoopWithWholeRead(.uncounted, .inside_loop);
    try testing.expectEqual(@as(usize, 2), split.params);
    try testing.expectEqual(@as(usize, 1), split.builds);
}

test "scalarize orders whole reads in linear work" {
    var f = try ScalarizeTest.init(testing.allocator);
    defer f.deinit();
    const store = &f.store;
    const list = try f.layouts.insertList(f.pair);
    const count = 300;
    const number = try store.addLocal(.{ .layout_idx = .i64 });
    const text = try store.addLocal(.{ .layout_idx = .str });
    var body = try store.addCFStmt(.{ .ret = .{ .value = number } }, .test_fixture);
    // Each join's body reads a field of its parameter, then the parameter
    // whole, and then holds every later join.
    for (0..count) |_| {
        const initial = try store.addLocal(.{ .layout_idx = f.pair });
        const state = try store.addLocal(.{ .layout_idx = f.pair });
        const whole = try store.addLocal(.{ .layout_idx = f.pair });
        const first = try store.addLocal(.{ .layout_idx = .i64 });
        const held = try store.addLocal(.{ .layout_idx = list });
        const id = f.freshJoinPointId();
        body = try store.addCFStmt(.{ .assign_list = .{ .target = held, .elems = try store.addLocalSpan(&.{whole}), .next = body } }, .test_fixture);
        body = try store.addCFStmt(.{ .assign_ref = .{ .target = whole, .op = .local(state), .next = body } }, .test_fixture);
        body = try store.addCFStmt(.{ .assign_ref = .{ .target = first, .op = .field(state, 0), .next = body } }, .test_fixture);
        var enter = try store.addCFStmt(.{ .jump = .{ .target = id } }, .test_fixture);
        enter = try store.addCFStmt(.{ .set_local = .{ .target = state, .value = initial, .mode = .initialize_join_param, .next = enter } }, .test_fixture);
        enter = try store.addCFStmt(.{ .assign_struct = .{ .target = initial, .fields = try store.addLocalSpan(&.{ number, text }), .next = enter } }, .test_fixture);
        body = try store.addCFStmt(.{ .join = .{ .id = id, .params = try store.addLocalSpan(&.{state}), .body = body, .remainder = enter } }, .test_fixture);
    }
    _ = try store.addProcSpec(.{
        .name = store.freshSyntheticSymbol(),
        .identity = LIR.ProcIdentity.forTest(11),
        .args = try store.addLocalSpan(&.{ number, text }),
        .body = .some(body),
        .ret_layout = .i64,
    }, .none);

    var metrics = Metrics{};
    try runMeasured(store, &f.layouts, &metrics);

    var walk = try body_clone.ReachableStmts.init(store, body);
    defer walk.deinit();
    while (try walk.next()) |stmt_id| {
        const stmt = store.getCFStmtImmediate(stmt_id);
        if (stmt.* == .join) try testing.expectEqual(@as(usize, 2), store.getLocalSpan(stmt.join.params).len);
    }
    try testing.expect(metrics.followed_statements <= 20 * count);
}

test "scalarize keeps a parameter that is only handed to a parameter kept whole" {
    var f = try ScalarizeTest.init(testing.allocator);
    defer f.deinit();
    const store = &f.store;
    const list = try f.layouts.insertList(f.pair);
    const source = try store.addLocal(.{ .layout_idx = f.pair });
    const inner = try store.addLocal(.{ .layout_idx = f.pair });
    const outer = try store.addLocal(.{ .layout_idx = f.pair });
    const held = try store.addLocal(.{ .layout_idx = list });
    const outer_id = f.freshJoinPointId();
    const inner_id = f.freshJoinPointId();

    var use = try store.addCFStmt(.{ .ret = .{ .value = held } }, .test_fixture);
    use = try store.addCFStmt(.{ .assign_list = .{ .target = held, .elems = try store.addLocalSpan(&.{outer}), .next = use } }, .test_fixture);
    var pass_on = try store.addCFStmt(.{ .jump = .{ .target = outer_id } }, .test_fixture);
    pass_on = try store.addCFStmt(.{ .set_local = .{ .target = outer, .value = inner, .mode = .initialize_join_param, .next = pass_on } }, .test_fixture);
    var enter = try store.addCFStmt(.{ .jump = .{ .target = inner_id } }, .test_fixture);
    enter = try store.addCFStmt(.{ .set_local = .{ .target = inner, .value = source, .mode = .initialize_join_param, .next = enter } }, .test_fixture);
    const inner_join = try store.addCFStmt(.{ .join = .{ .id = inner_id, .params = try store.addLocalSpan(&.{inner}), .body = pass_on, .remainder = enter } }, .test_fixture);
    const outer_join = try store.addCFStmt(.{ .join = .{ .id = outer_id, .params = try store.addLocalSpan(&.{outer}), .body = use, .remainder = inner_join } }, .test_fixture);
    _ = try store.addProcSpec(.{
        .name = store.freshSyntheticSymbol(),
        .identity = LIR.ProcIdentity.forTest(10),
        .args = try store.addLocalSpan(&.{source}),
        .body = .some(outer_join),
        .ret_layout = list,
    }, .none);

    try run(store, &f.layouts);

    try testing.expectEqual(@as(usize, 1), store.getLocalSpan(store.getCFStmtImmediate(outer_join).join.params).len);
    try testing.expectEqual(@as(usize, 1), store.getLocalSpan(store.getCFStmtImmediate(inner_join).join.params).len);
    try testing.expectEqual(inner, store.getCFStmtImmediate(pass_on).set_local.value);
}
