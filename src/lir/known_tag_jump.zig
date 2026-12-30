//! Thread a jump that carries a known tag straight to the arm it selects.
//!
//! A loop written with a flag (`$done = Bool.True`) ends an iteration by
//! jumping to a merge join with a literal tag for the flag and the unchanged
//! loop state for everything else. The merge join forwards its parameters to
//! the loop header, whose body switches on the flag (or on `bool_not` of it,
//! for `while !$done`) and exits. Along that edge the switch outcome is
//! already explicit in the LIR: the edge constructs the tag. Rewriting the
//! edge to jump to the selected exit continuation removes the forwarded
//! state from the path, so
//! a value the exit never reads is no longer live across the iteration's
//! producers. Without this, ARC must retain loop state across the call that
//! consumes it on every iteration, and a list in that state is copied each
//! time it grows.
//!
//! The rewrite is exact. The edge's statements, the forwarding bodies, the
//! header's prefix before its switch, and the selected arm must have the
//! declared shapes; the exit continuation must lexically enclose the edge
//! (a selected arm that is not a bare jump becomes the body of a fresh join
//! declared around its switch, which encloses an edge inside that switch);
//! and nothing the exit executes may observe a local whose value the rewrite
//! would change. Any other shape is left unchanged.
//!
//! A tag can also reach its switch without any edge, built in straight-line
//! code. Once threading has nothing left to rewrite, its final analysis
//! folds every switch on the discriminant of a tag bound exactly once into
//! the arm that discriminant selects.

const std = @import("std");
const core = @import("lir_core");
const base = @import("base");
const body_clone = @import("body_clone.zig");
const collections = @import("collections");

const LIR = core.LIR;
const LirStore = core.LirStore;
const GuardedList = LirStore.GuardedList;
const Allocator = std.mem.Allocator;
const LocalId = LIR.LocalId;
const CFStmtId = LIR.CFStmtId;

/// Allocation failures produced while threading known-tag jumps.
pub const ResourceError = Allocator.Error;

/// What the rewritten edge knows about a local's value.
const Value = union(enum) {
    /// A tag with no payload and this discriminant.
    tag: u32,
    /// The discriminant of a tag, as read by `ref.discriminant`.
    discriminant: u32,
    /// A struct built on the edge, one value per field.
    fields: []const Value,
    /// Whatever this local holds when the edge runs.
    local: LocalId,
    /// A value the rewrite cannot describe.
    opaque_value,
};

const Env = collections.DenseMap(LocalId, Value);

const Candidate = struct {
    /// The edge's statements in execution order, ending with its jump.
    chain: []CFStmtId,
    exit: Exit,
};

/// Where the threaded edge jumps.
const Exit = union(enum) {
    /// A parameterless join the selected arm jumps to.
    join: LIR.JoinPointId,
    /// A selected arm that is not a bare jump. The rewrite declares a fresh
    /// parameterless join around the switch whose body is this arm, so the
    /// switch and the edge both jump to it.
    arm: struct { switch_stmt: CFStmtId, arm: CFStmtId },
};

/// Rewrite every eligible edge of one procedure, then fold every switch on
/// the discriminant of a tag bound exactly once. Layouts are not consulted:
/// only statement structure and explicit tag discriminants decide, where a
/// literal with the `bool` layout is a payload-free tag whose discriminant is
/// its value.
pub fn runProc(store: *LirStore, proc: LIR.LirProcSpecId, allocator: Allocator, joins: *body_clone.JoinParamIndex) ResourceError!void {
    var stats: WorkStats = .{};
    try runProcWithStats(store, proc, allocator, joins, &stats);
}

/// What a local bound exactly once is bound to, as far as folding a switch
/// on it needs.
const KnownDef = union(enum) {
    /// A tag with this discriminant.
    tag: u32,
    /// `ref.local` of this local.
    alias: LocalId,
    /// `ref.discriminant` of this local.
    discriminant_of: LocalId,
};

/// The discriminant a switch on `cond` reads, when `cond` is bound once to
/// a known tag's discriminant (or is such a tag itself), through locals each
/// bound once.
fn knownDiscriminant(known: *const collections.DenseMap(LocalId, KnownDef), defs: *const body_clone.ReadCounts, cond: LocalId) ?u32 {
    var local = cond;
    var read_discriminant = false;
    while (true) {
        if (defs.get(local) != 1) return null;
        switch (known.get(local) orelse return null) {
            .tag => |discriminant| return discriminant,
            .alias => |source| local = source,
            .discriminant_of => |source| {
                // A discriminant is a number, never a tag to read again.
                if (read_discriminant) return null;
                read_discriminant = true;
                local = source;
            },
        }
    }
}

fn selectedArmOf(store: *const LirStore, switch_stmt: @FieldType(LIR.CFStmt, "switch_stmt"), discriminant: u32) CFStmtId {
    const branches = store.getCFSwitchBranches(switch_stmt.branches);
    for (0..branches.len) |index| {
        const branch = GuardedList.at(branches, index);
        if (branch.value == discriminant) return branch.body;
    }
    return switch_stmt.default_branch;
}

/// Deterministic work counts for scaling tests.
const WorkStats = struct {
    /// Statements the procedure analyses, the scope checks and the exit
    /// probes visit.
    statement_visits: usize = 0,
    /// Analyses of the whole procedure.
    rounds: usize = 0,
};

fn runProcWithStats(store: *LirStore, proc: LIR.LirProcSpecId, allocator: Allocator, joins: *body_clone.JoinParamIndex, stats: *WorkStats) ResourceError!void {
    const body = body_clone.rewritableProcBody(store, proc) orelse return;
    // A round analyzes the procedure in one walk and tries every jump in
    // turn, rewriting each edge it can thread. A rewrite keeps the analysis
    // exact for the jumps after it, apart from `tag_defs`, which can lack a
    // tag whose other definition the rewrite deleted; that only rejects an
    // edge. A rewrite can also make an edge the round already rejected
    // threadable, so rounds repeat, each analyzing afresh, until one rewrites
    // nothing. Each rewrite replaces a jump to a parameterized join with a
    // jump to a parameterless join, so the number of jumps targeting
    // parameterized joins strictly decreases and the rounds end.
    var arena = collections.SingleThreadArena.init(allocator);
    defer arena.deinit();
    // What one jump's check allocates, given back before the next jump.
    var scratch = collections.SingleThreadArena.init(allocator);
    defer scratch.deinit();
    while (true) {
        _ = arena.reset(.retain_capacity);
        stats.rounds += 1;
        var analysis = try Analysis.init(store, body, arena.allocator(), stats);
        var rewrote = false;
        if (analysis.jumps.items.len != 0) try analysis.indexScopes();
        for (analysis.jumps.items) |jump| {
            _ = scratch.reset(.retain_capacity);
            analysis.scratch = scratch.allocator();
            const candidate = try analysis.candidateAt(jump) orelse continue;
            try analysis.apply(candidate, joins);
            rewrote = true;
        }
        // A round that rewrote nothing leaves its analysis exact for the
        // body as it stands, so folding reads it instead of walking again.
        if (!rewrote) return analysis.foldKnownSwitches(stats);
    }
}

const OutlinedScope = struct {
    parent_scope: CFStmtId,
    arm: CFStmtId,
};

const Analysis = struct {
    store: *LirStore,
    body: CFStmtId,
    stats: *WorkStats,
    /// Holds the analysis, which lasts the round.
    allocator: Allocator,
    /// Holds what checking or rewriting one jump allocates.
    scratch: Allocator,
    joins: collections.DenseMap(LIR.JoinPointId, CFStmtId),
    /// The unique structural predecessor of every statement that has one.
    single_pred: collections.DenseMap(CFStmtId, CFStmtId),
    /// Statements with more than one structural predecessor, and those
    /// predecessors.
    shared: collections.DenseMap(CFStmtId, std.ArrayList(CFStmtId)),
    /// Every reachable structural statement in reverse postorder.
    reverse_postorder: []const CFStmtId,
    /// Each statement's index in `reverse_postorder`.
    rpo_index: collections.DenseMap(CFStmtId, u32),
    /// Euler-tour intervals on the structural dominator tree (`rpo_index` keyed).
    dom_tin: []u32,
    dom_tout: []u32,
    /// Remainder switches introduced by `outlineArm` in this round.
    outlined_scopes: collections.DenseMap(CFStmtId, OutlinedScope),
    /// Discriminants of payload-free tags bound exactly once.
    tag_defs: collections.DenseMap(LocalId, u32),
    reads: body_clone.ReadCounts,
    /// Every jump to a join with parameters, in walk order: the edges a
    /// round tries to thread.
    jumps: std.ArrayList(CFStmtId),
    /// How many statements define each local.
    defs: body_clone.ReadCounts,
    /// The tag, alias, or discriminant read each local is defined by, for
    /// the locals defined by one; meaningful where `defs` counts one.
    known: collections.DenseMap(LocalId, KnownDef),
    /// Every switch statement, in walk order.
    switches: std.ArrayList(CFStmtId),

    /// Analyze the procedure in one walk.
    fn init(store: *LirStore, body: CFStmtId, allocator: Allocator, stats: *WorkStats) ResourceError!Analysis {
        var self: Analysis = .{
            .store = store,
            .body = body,
            .stats = stats,
            .allocator = allocator,
            .scratch = allocator,
            .joins = collections.DenseMap(LIR.JoinPointId, CFStmtId).init(allocator),
            .single_pred = collections.DenseMap(CFStmtId, CFStmtId).init(allocator),
            .shared = collections.DenseMap(CFStmtId, std.ArrayList(CFStmtId)).init(allocator),
            .reverse_postorder = &.{},
            .rpo_index = collections.DenseMap(CFStmtId, u32).init(allocator),
            .dom_tin = &.{},
            .dom_tout = &.{},
            .outlined_scopes = collections.DenseMap(CFStmtId, OutlinedScope).init(allocator),
            .tag_defs = collections.DenseMap(LocalId, u32).init(allocator),
            .reads = .{ .counts = collections.DenseMap(LocalId, u32).init(allocator) },
            .jumps = .empty,
            .defs = .{ .counts = collections.DenseMap(LocalId, u32).init(allocator) },
            .known = collections.DenseMap(LocalId, KnownDef).init(allocator),
            .switches = .empty,
        };
        const defs = &self.defs;
        // Payload-free tags, kept once the walk has counted every
        // definition of their targets.
        var tags = std.ArrayList(struct { target: LocalId, discriminant: u32 }).empty;
        var successors = std.ArrayList(CFStmtId).empty;
        var visited_dfs = collections.DenseMap(CFStmtId, void).init(allocator);
        const DfsFrame = struct { stmt: CFStmtId, exit: bool };
        var dfs_stack = std.ArrayList(DfsFrame).empty;
        try dfs_stack.append(allocator, .{ .stmt = body, .exit = false });
        var postorder = std.ArrayList(CFStmtId).empty;

        while (dfs_stack.pop()) |frame| {
            if (frame.exit) {
                try postorder.append(allocator, frame.stmt);
                continue;
            }
            if ((try visited_dfs.getOrPut(frame.stmt)).found_existing) continue;
            const stmt_id = frame.stmt;
            stats.statement_visits += 1;
            const stmt = store.getCFStmtImmediate(stmt_id);
            try body_clone.addStmtReads(store, &self.reads, stmt.*);
            try body_clone.addStmtDefs(store, defs, stmt.*);
            try self.noteKnownDef(stmt_id, stmt.*);
            if (stmt.* == .join) {
                try self.joins.put(stmt.join.id, stmt_id);
            } else if (stmt.* == .jump) {
                // A jump lies inside the join it targets, which the walk
                // reached first.
                const target = self.store.getCFStmtImmediate(self.joins.get(stmt.jump.target).?).join;
                if (target.params.len != 0) try self.jumps.append(allocator, stmt_id);
            } else if (stmt.* == .assign_tag) {
                const tag = stmt.assign_tag;
                if (tag.payload == null) try tags.append(allocator, .{ .target = tag.target, .discriminant = tag.discriminant });
            } else if (stmt.* == .assign_literal) {
                const literal = stmt.assign_literal;
                if (boolLiteralDiscriminant(store, literal.value)) |discriminant| {
                    try tags.append(allocator, .{ .target = literal.target, .discriminant = discriminant });
                }
            }
            try dfs_stack.append(allocator, .{ .stmt = stmt_id, .exit = true });
            successors.clearRetainingCapacity();
            try body_clone.appendSuccessors(store, &successors, stmt_id, allocator);
            for (successors.items) |successor| {
                if (self.shared.getPtr(successor)) |preds| {
                    try preds.append(allocator, stmt_id);
                } else if (self.single_pred.fetchRemove(successor)) |first| {
                    var preds = std.ArrayList(CFStmtId).empty;
                    try preds.appendSlice(allocator, &.{ first.value, stmt_id });
                    try self.shared.put(successor, preds);
                } else {
                    try self.single_pred.put(successor, stmt_id);
                }
                try dfs_stack.append(allocator, .{ .stmt = successor, .exit = false });
            }
        }
        for (tags.items) |tag| {
            if (defs.get(tag.target) == 1) try self.tag_defs.put(tag.target, tag.discriminant);
        }
        std.mem.reverse(CFStmtId, postorder.items);
        self.reverse_postorder = postorder.items;
        return self;
    }

    /// Build the structural dominator tree the lexical-scope check reads.
    /// Only a round with a jump to thread asks that question, so only such a
    /// round builds the tree.
    fn indexScopes(self: *Analysis) ResourceError!void {
        const allocator = self.allocator;
        const rpo = self.reverse_postorder;
        const node_count: u32 = @intCast(rpo.len);
        std.debug.assert(node_count > 0 and rpo[0] == self.body);
        try self.rpo_index.ensureTotalCapacity(node_count);
        for (rpo, 0..) |stmt_id, idx| {
            try self.rpo_index.put(stmt_id, @intCast(idx));
        }

        const invalid = std.math.maxInt(u32);
        const idom = try allocator.alloc(u32, node_count);
        @memset(idom, invalid);
        idom[0] = 0;

        if (self.shared.count() == 0) {
            for (1..node_count) |u_usize| {
                const pred = self.single_pred.get(rpo[u_usize]).?;
                idom[u_usize] = self.rpo_index.get(pred).?;
            }
        } else {
            var changed_idom = true;
            while (changed_idom) {
                changed_idom = false;
                for (1..node_count) |u_usize| {
                    const u: u32 = @intCast(u_usize);
                    const stmt_id = rpo[u];
                    var new_idom: u32 = invalid;
                    if (self.single_pred.get(stmt_id)) |pred| {
                        const p = self.rpo_index.get(pred).?;
                        if (idom[p] != invalid) new_idom = p;
                    } else if (self.shared.get(stmt_id)) |preds| {
                        for (preds.items) |pred| {
                            const p = self.rpo_index.get(pred).?;
                            if (idom[p] != invalid) {
                                new_idom = if (new_idom == invalid) p else intersectIdom(idom, new_idom, p);
                            }
                        }
                    }
                    std.debug.assert(new_idom != invalid);
                    if (idom[u] != new_idom) {
                        idom[u] = new_idom;
                        changed_idom = true;
                    }
                }
            }
        }

        const first_child = try allocator.alloc(u32, node_count);
        const next_sib = try allocator.alloc(u32, node_count);
        @memset(first_child, invalid);
        @memset(next_sib, invalid);
        for (1..node_count) |u_usize| {
            const u: u32 = @intCast(u_usize);
            const p = idom[u];
            next_sib[u] = first_child[p];
            first_child[p] = u;
        }

        self.dom_tin = try allocator.alloc(u32, node_count);
        self.dom_tout = try allocator.alloc(u32, node_count);
        const TourFrame = struct { node: u32, next_child: u32 };
        var tour_stack = std.ArrayList(TourFrame).empty;
        var timer: u32 = 0;
        self.dom_tin[0] = 0;
        try tour_stack.append(allocator, .{ .node = 0, .next_child = first_child[0] });
        while (tour_stack.items.len > 0) {
            const top = &tour_stack.items[tour_stack.items.len - 1];
            const child = top.next_child;
            if (child != invalid) {
                top.next_child = next_sib[child];
                timer += 1;
                self.dom_tin[child] = timer;
                try tour_stack.append(allocator, .{ .node = child, .next_child = first_child[child] });
            } else {
                self.dom_tout[top.node] = timer;
                _ = tour_stack.pop();
            }
        }
    }

    /// Record what folding a switch needs to know about one statement.
    fn noteKnownDef(self: *Analysis, stmt_id: CFStmtId, stmt: LIR.CFStmt) ResourceError!void {
        switch (stmt) {
            // Only a tag build: the phase admits a procedure without join
            // parameters by its tag builds, so folding a switch on anything
            // else could rewrite a procedure the phase never admitted.
            .assign_tag => |tag| try self.known.put(tag.target, .{ .tag = tag.discriminant }),
            .assign_ref => |assign| if (self.store.stmtRowOrDefault(assign.extra).take_kind == .none) switch (assign.op.kind) {
                .local => try self.known.put(assign.target, .{ .alias = assign.op.source }),
                .discriminant => try self.known.put(assign.target, .{ .discriminant_of = assign.op.source }),
                .field, .tag_payload, .tag_payload_struct, .list_reinterpret, .nominal => {},
            },
            .switch_stmt => try self.switches.append(self.allocator, stmt_id),
            .init_uninitialized,
            .assign_literal,
            .assign_call,
            .assign_call_erased,
            .assign_packed_erased_fn,
            .assign_low_level,
            .assign_list,
            .assign_struct,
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
            => {},
        }
    }

    /// Replace every switch on the discriminant of a tag bound exactly once
    /// with the arm that discriminant selects. `x = Ok(list.append(item))`
    /// followed by a match on `x` builds the tag in straight-line code, so no
    /// edge carries it into a join for tag-case fusion or edge threading to
    /// redirect, yet the switch outcome is explicit in the LIR: a local bound
    /// once holds its one definition's value wherever it is read. Without
    /// this, another arm still reads what it keeps (`Err(_) => list`), so
    /// that value is live across the producer, ARC retains it across the
    /// call that consumes it, and a list that grows in a loop is copied on
    /// every iteration.
    ///
    /// The rewrite is exact: the switch becomes its selected arm and the
    /// other arms become unreachable. A selected arm that another statement
    /// also reaches is taken only when it is a bare jump, so no join
    /// declaration becomes reachable twice. Folding creates no tag, so the
    /// analysis it reads stays exact for every switch it folds.
    fn foldKnownSwitches(self: *Analysis, stats: *WorkStats) ResourceError!void {
        // In reverse walk order a switch inside a selected arm folds before
        // the switch above it copies that arm into its own place.
        var index = self.switches.items.len;
        while (index > 0) {
            index -= 1;
            const switch_id = self.switches.items[index];
            stats.statement_visits += 1;
            const switch_stmt = self.store.getCFStmtImmediate(switch_id).switch_stmt;
            const discriminant = knownDiscriminant(&self.known, &self.defs, switch_stmt.cond) orelse continue;
            const arm = selectedArmOf(self.store, switch_stmt, discriminant);
            const arm_stmt = self.store.getCFStmt(arm);
            if (arm_stmt != .jump and self.single_pred.get(arm) != switch_id) continue;
            try self.store.replaceCFStmt(switch_id, arm_stmt, self.store.stmtOrigin(arm));
        }
    }

    fn intersectIdom(idom: []const u32, b1: u32, b2: u32) u32 {
        var f1 = b1;
        var f2 = b2;
        while (f1 != f2) {
            while (f1 > f2) f1 = idom[f1];
            while (f2 > f1) f2 = idom[f2];
        }
        return f1;
    }

    /// The edge ending at `jump_id`, when threading it is exact.
    fn candidateAt(self: *Analysis, jump_id: CFStmtId) ResourceError!?Candidate {
        const chain = try self.edgeChain(jump_id);
        const first_target = self.store.getCFStmtImmediate(jump_id).jump.target;

        // The values the edge passes to its target join's parameters.
        var env = Env.init(self.scratch);
        var pending = Env.init(self.scratch);
        var written = Env.init(self.scratch);
        for (chain[0 .. chain.len - 1]) |stmt_id| {
            const stmt = self.store.getCFStmt(stmt_id);
            if (stmt == .set_local) {
                try pending.put(stmt.set_local.target, self.resolve(&env, stmt.set_local.value));
                _ = written.remove(stmt.set_local.target);
            } else {
                const target_local = edgeTarget(stmt).?;
                const value = try self.edgeValue(&env, stmt);
                try env.put(target_local, value);
                try written.put(target_local, value);
                _ = pending.remove(target_local);
            }
        }

        // Forwarded parameters the edge does not pass unchanged, which hold
        // a different value on the threaded path, and the definitions the
        // threaded path skips, which hold none.
        var changed = collections.DenseMap(LocalId, void).init(self.scratch);
        var skipped = collections.DenseMap(LocalId, void).init(self.scratch);
        var target = first_target;
        var visited = collections.DenseMap(LIR.JoinPointId, void).init(self.scratch);
        const exit = while (true) {
            if ((try visited.getOrPut(target)).found_existing) return null;
            const join_stmt = self.joins.get(target) orelse return null;
            const join = self.store.getCFStmtImmediate(join_stmt).join;
            if (!plainJoin(self.store, join)) return null;
            const params = self.store.getLocalSpan(join.params);
            for (0..params.len) |index| {
                const param = GuardedList.at(params, index);
                const value = if (pending.fetchRemove(param)) |removed|
                    removed.value
                else
                    written.get(param) orelse return null;
                try env.put(param, value);
                const unchanged = value == .local and value.local == param;
                if (!unchanged) try changed.put(param, {});
            }
            if (pending.count() != 0) return null;
            written.clearRetainingCapacity();

            var cursor = join.body;
            const step: union(enum) { forward: LIR.JoinPointId, exit: Exit } = while (true) {
                const stmt = self.store.getCFStmtImmediate(cursor);
                if (stmt.* == .assign_ref) {
                    const assign = stmt.assign_ref;
                    const value: Value = switch (assign.op.kind) {
                        .local => self.resolve(&env, assign.op.source),
                        .discriminant => switch (self.resolve(&env, assign.op.source)) {
                            .tag => |discriminant| .{ .discriminant = discriminant },
                            .discriminant, .fields, .local, .opaque_value => .opaque_value,
                        },
                        .field => switch (self.resolve(&env, assign.op.source)) {
                            .fields => |fields| if (assign.op.index < fields.len) fields[assign.op.index] else return null,
                            .tag, .discriminant, .local, .opaque_value => .opaque_value,
                        },
                        .tag_payload, .tag_payload_struct, .list_reinterpret, .nominal => return null,
                    };
                    try env.put(assign.target, value);
                    try written.put(assign.target, value);
                    _ = pending.remove(assign.target);
                    try skipped.put(assign.target, {});
                    cursor = assign.next;
                } else if (stmt.* == .assign_tag and stmt.assign_tag.payload == null) {
                    const assign = stmt.assign_tag;
                    const value: Value = .{ .tag = assign.discriminant };
                    try env.put(assign.target, value);
                    try written.put(assign.target, value);
                    _ = pending.remove(assign.target);
                    try skipped.put(assign.target, {});
                    cursor = assign.next;
                } else if (stmt.* == .assign_literal) {
                    const value: Value = if (boolLiteralDiscriminant(self.store, stmt.assign_literal.value)) |discriminant|
                        .{ .tag = discriminant }
                    else
                        .opaque_value;
                    try env.put(stmt.assign_literal.target, value);
                    try written.put(stmt.assign_literal.target, value);
                    _ = pending.remove(stmt.assign_literal.target);
                    try skipped.put(stmt.assign_literal.target, {});
                    cursor = stmt.assign_literal.next;
                } else if (stmt.* == .assign_low_level and stmt.assign_low_level.op == .bool_not) {
                    const assign = stmt.assign_low_level;
                    const args = self.store.getLocalSpan(assign.args);
                    if (args.len != 1) return null;
                    const value: Value = switch (self.resolve(&env, GuardedList.at(args, 0))) {
                        .tag => |discriminant| switch (discriminant) {
                            0 => .{ .tag = 1 },
                            1 => .{ .tag = 0 },
                            else => return null,
                        },
                        .discriminant, .fields, .local, .opaque_value => .opaque_value,
                    };
                    try env.put(assign.target, value);
                    try written.put(assign.target, value);
                    _ = pending.remove(assign.target);
                    try skipped.put(assign.target, {});
                    cursor = assign.next;
                } else if (stmt.* == .assign_struct) {
                    const assign = stmt.assign_struct;
                    const value: Value = .{ .fields = try self.resolveSpan(&env, assign.fields) };
                    try env.put(assign.target, value);
                    try written.put(assign.target, value);
                    _ = pending.remove(assign.target);
                    try skipped.put(assign.target, {});
                    cursor = assign.next;
                } else if (stmt.* == .join) {
                    cursor = stmt.join.remainder;
                } else if (stmt.* == .set_local) {
                    const set = stmt.set_local;
                    if (set.mode != .initialize_join_param) return null;
                    try pending.put(set.target, self.resolve(&env, set.value));
                    _ = written.remove(set.target);
                    cursor = set.next;
                } else if (stmt.* == .jump) {
                    break .{ .forward = stmt.jump.target };
                } else if (stmt.* == .switch_stmt) {
                    if (pending.count() != 0) return null;
                    const discriminant = switch (self.resolve(&env, stmt.switch_stmt.cond)) {
                        .tag, .discriminant => |value| value,
                        .fields, .local, .opaque_value => return null,
                    };
                    const arm = self.selectedArm(stmt.switch_stmt, discriminant);
                    const arm_stmt = self.store.getCFStmtImmediate(arm);
                    const here_exit: ?Exit = if (arm_stmt.* == .jump)
                        .{ .join = arm_stmt.jump.target }
                    else if (!self.shared.contains(arm))
                        .{ .arm = .{ .switch_stmt = cursor, .arm = arm } }
                    else
                        null;
                    if (here_exit) |candidate_exit| {
                        if (try self.isValidExit(first_target, chain[0], candidate_exit, &changed, &skipped)) {
                            break .{ .exit = candidate_exit };
                        }
                    }
                    written.clearRetainingCapacity();
                    cursor = arm;
                } else {
                    return null;
                }
            };
            switch (step) {
                .forward => |next_target| target = next_target,
                .exit => |exit_target| break exit_target,
            }
        };

        return .{ .chain = chain, .exit = exit };
    }

    fn isValidExit(
        self: *Analysis,
        first_target: LIR.JoinPointId,
        edge_start: CFStmtId,
        exit: Exit,
        changed: *const collections.DenseMap(LocalId, void),
        skipped: *const collections.DenseMap(LocalId, void),
    ) ResourceError!bool {
        switch (exit) {
            .join => |exit_id| {
                if (exit_id == first_target) return false;
                const exit_stmt = self.joins.get(exit_id) orelse return false;
                const exit_join = self.store.getCFStmtImmediate(exit_stmt).join;
                if (!plainJoin(self.store, exit_join) or exit_join.params.len != 0) return false;
                if (try self.reachableOutside(edge_start, exit_stmt)) return false;
                if (try self.exitObserves(exit_join.body, changed, skipped)) return false;
            },
            .arm => |arm| {
                if (try self.reachableOutside(edge_start, arm.switch_stmt)) return false;
                if (try self.exitObserves(arm.arm, changed, skipped)) return false;
            },
        }
        return true;
    }

    /// The maximal linear run of edge statements ending at `jump_id`. Every
    /// statement has exactly one structural predecessor, so rewriting the
    /// run changes no other path.
    fn edgeChain(self: *Analysis, jump_id: CFStmtId) ResourceError![]CFStmtId {
        var reversed = std.ArrayList(CFStmtId).empty;
        try reversed.append(self.scratch, jump_id);
        var cursor = jump_id;
        while (true) {
            if (self.shared.contains(cursor)) break;
            const pred = self.single_pred.get(cursor) orelse break;
            if (!edgeStatement(self.store, self.store.getCFStmt(pred))) break;
            if (self.shared.contains(pred)) break;
            try reversed.append(self.scratch, pred);
            cursor = pred;
        }
        std.mem.reverse(CFStmtId, reversed.items);
        return reversed.items;
    }

    /// The value an edge definition binds.
    fn edgeValue(self: *Analysis, env: *const Env, stmt: LIR.CFStmt) ResourceError!Value {
        if (stmt == .assign_ref) return self.resolve(env, stmt.assign_ref.op.source);
        if (stmt == .assign_tag) return .{ .tag = stmt.assign_tag.discriminant };
        if (stmt == .assign_literal) {
            if (boolLiteralDiscriminant(self.store, stmt.assign_literal.value)) |discriminant| return .{ .tag = discriminant };
        }
        if (stmt == .assign_struct) return .{ .fields = try self.resolveSpan(env, stmt.assign_struct.fields) };
        return .opaque_value;
    }

    fn resolveSpan(self: *Analysis, env: *const Env, span: LIR.LocalSpan) ResourceError![]const Value {
        const locals = self.store.getLocalSpan(span);
        const values = try self.scratch.alloc(Value, locals.len);
        for (values, 0..) |*value, index| value.* = self.resolve(env, GuardedList.at(locals, index));
        return values;
    }

    fn resolve(self: *const Analysis, env: *const Env, local: LocalId) Value {
        if (env.get(local)) |value| return value;
        if (self.tag_defs.get(local)) |discriminant| return .{ .tag = discriminant };
        return .{ .local = local };
    }

    fn selectedArm(self: *const Analysis, switch_stmt: @FieldType(LIR.CFStmt, "switch_stmt"), discriminant: u32) CFStmtId {
        return selectedArmOf(self.store, switch_stmt, discriminant);
    }

    /// Whether `stmt` is reachable from the procedure body without entering
    /// the declaration `scope`. When it is not, `scope` lexically encloses
    /// every occurrence of `stmt`, so a jump there may target it.
    fn reachableOutside(self: *Analysis, stmt: CFStmtId, scope: CFStmtId) ResourceError!bool {
        if (self.rpo_index.get(stmt)) |stmt_idx| {
            if (self.rpo_index.get(scope)) |scope_idx| {
                return !(self.dom_tin[scope_idx] < self.dom_tin[stmt_idx] and self.dom_tout[stmt_idx] <= self.dom_tout[scope_idx]);
            }
            if (self.shared.count() == 0) {
                var cur = scope;
                while (self.outlined_scopes.get(cur)) |outlined| {
                    if (self.rpo_index.get(outlined.arm)) |arm_idx| {
                        if (self.dom_tin[arm_idx] <= self.dom_tin[stmt_idx] and self.dom_tout[stmt_idx] <= self.dom_tout[arm_idx]) {
                            return true;
                        }
                    }
                    cur = outlined.parent_scope;
                }
                if (self.rpo_index.get(cur)) |base_idx| {
                    return !(self.dom_tin[base_idx] < self.dom_tin[stmt_idx] and self.dom_tout[stmt_idx] <= self.dom_tout[base_idx]);
                }
            }
        }
        return self.reachableOutsideWalk(stmt, scope);
    }

    fn reachableOutsideWalk(self: *Analysis, stmt: CFStmtId, scope: CFStmtId) ResourceError!bool {
        // Search back from `stmt` through structural predecessors for the
        // procedure body, never past `scope`.
        var seen = collections.DenseMap(CFStmtId, void).init(self.scratch);
        var work = std.ArrayList(CFStmtId).empty;
        try work.append(self.scratch, stmt);
        while (work.pop()) |current| {
            if (current == scope and current != stmt) continue;
            if (current == self.body) return true;
            if ((try seen.getOrPut(current)).found_existing) continue;
            self.stats.statement_visits += 1;
            if (self.single_pred.get(current)) |pred| {
                try work.append(self.scratch, pred);
            } else if (self.shared.get(current)) |preds| {
                try work.appendSlice(self.scratch, preds.items);
            }
        }
        return false;
    }

    /// Whether anything the exit continuation executes, following jumps into
    /// join bodies, reads a definition in `skipped` or observes a value that
    /// differs because a parameter in `changed` does. A pure definition only
    /// carries a differing value to its target, and a struct built from one
    /// differs only in that field, so a read of a field the struct took
    /// unchanged observes nothing. A write of a join parameter likewise
    /// carries a differing value into the parameter, whose readers in the
    /// join's body then observe it. Every other statement observes what it
    /// reads.
    ///
    /// A local may be defined on several paths, and a join parameter has a
    /// write on every edge into its join, so how a local differs is the union
    /// over every definition the exit reaches. A walk can reach a read before
    /// a definition that widens what it reads, so the walk repeats until no
    /// definition widens any local, and only its last round, which reads
    /// against the complete union, can report nothing. Each repeat strictly
    /// widens some local's difference. A per-field difference comes only from
    /// a struct definition and nests no deeper than the struct layouts of the
    /// locals it describes, and a struct cannot hold itself by value, so each
    /// local can widen only finitely often and the walk terminates.
    fn exitObserves(
        self: *Analysis,
        exit_body: CFStmtId,
        changed: *const collections.DenseMap(LocalId, void),
        skipped: *const collections.DenseMap(LocalId, void),
    ) ResourceError!bool {
        var probe: ExitProbe = .{ .analysis = self, .skipped = skipped, .differs = collections.DenseMap(LocalId, Difference).init(self.scratch) };
        var params = changed.constIterator();
        while (params.next()) |entry| try probe.differs.put(entry.key_ptr.*, .whole);
        var seen = collections.DenseMap(CFStmtId, void).init(self.scratch);
        var work = std.ArrayList(CFStmtId).empty;
        while (true) {
            probe.widened = false;
            seen.clearRetainingCapacity();
            try work.append(self.scratch, exit_body);
            while (work.pop()) |current| {
                if ((try seen.getOrPut(current)).found_existing) continue;
                self.stats.statement_visits += 1;
                const stmt = self.store.getCFStmtImmediate(current);
                body_clone.forEachStmtRead(self.store, stmt.*, &probe, ExitProbe.noteSkipped);
                if (probe.hit) return true;
                if (!try probe.carry(stmt.*)) {
                    body_clone.forEachStmtRead(self.store, stmt.*, &probe, ExitProbe.noteObserved);
                    if (probe.hit) return true;
                }
                if (stmt.* == .jump) {
                    const target = self.joins.get(stmt.jump.target) orelse return true;
                    try work.append(self.scratch, self.store.getCFStmtImmediate(target).join.body);
                } else {
                    try body_clone.appendSuccessors(self.store, &work, current, self.scratch);
                }
            }
            if (!probe.widened) return false;
        }
    }

    /// Replace the edge with its surviving statements followed by a jump to
    /// the exit. Parameter writes go, and so does every edge definition left
    /// unread once they have.
    fn apply(self: *Analysis, candidate: Candidate, joins: *body_clone.JoinParamIndex) ResourceError!void {
        const exit = switch (candidate.exit) {
            .join => |exit_id| exit_id,
            .arm => |arm| try self.outlineArm(arm.switch_stmt, arm.arm, joins),
        };
        const chain = candidate.chain;
        const removed = try self.scratch.alloc(bool, chain.len);
        @memset(removed, false);
        var remaining = collections.DenseMap(LocalId, u32).init(self.scratch);
        for (chain[0 .. chain.len - 1], 0..) |stmt_id, index| {
            const stmt = self.store.getCFStmtImmediate(stmt_id);
            if (stmt.* == .set_local) removed[index] = true;
            const target = edgeTarget(stmt.*) orelse continue;
            try remaining.put(target, self.reads.get(target));
        }
        var index = chain.len - 1;
        while (index > 0) {
            index -= 1;
            const stmt = self.store.getCFStmtImmediate(chain[index]);
            if (!removed[index]) {
                const target = edgeTarget(stmt.*).?;
                if (remaining.get(target).? != 0) continue;
                removed[index] = true;
            }
            body_clone.forEachStmtRead(self.store, stmt.*, &remaining, releaseRead);
        }
        // Later jumps of the round decide which of their edge definitions
        // stay from the reads that remain.
        for (chain[0 .. chain.len - 1], removed[0 .. chain.len - 1]) |stmt_id, gone| {
            if (gone) body_clone.forEachStmtRead(self.store, self.store.getCFStmt(stmt_id), &self.reads.counts, releaseRead);
        }

        const old_jump = chain[chain.len - 1];
        var next = try self.store.addCFStmt(.{ .jump = .{ .target = exit } }, self.store.stmtOrigin(old_jump));
        index = chain.len - 1;
        while (index > 0) {
            index -= 1;
            if (removed[index]) continue;
            const stmt = withNext(self.store.getCFStmt(chain[index]), next);
            next = try self.store.addCFStmt(stmt, self.store.stmtOrigin(chain[index]));
        }
        try self.store.replaceCFStmt(chain[0], self.store.getCFStmt(next), self.store.stmtOrigin(next));
    }

    /// Declare a fresh parameterless join around `switch_id` whose body is
    /// `arm`, and make the switch jump to it where it ran `arm`.
    fn outlineArm(self: *Analysis, switch_id: CFStmtId, arm: CFStmtId, joins: *body_clone.JoinParamIndex) ResourceError!LIR.JoinPointId {
        const exit = joins.freshJoinPoint();
        const origin = self.store.stmtOrigin(switch_id);
        var switch_stmt = self.store.getCFStmtImmediate(switch_id).switch_stmt;
        const enter = try self.store.addCFStmt(.{ .jump = .{ .target = exit } }, self.store.stmtOrigin(arm));
        const old_branches = self.store.getCFSwitchBranches(switch_stmt.branches);
        const branches = try self.scratch.alloc(LIR.CFSwitchBranch, old_branches.len);
        for (branches, 0..) |*branch, index| {
            branch.* = GuardedList.at(old_branches, index);
            if (branch.body == arm) branch.body = enter;
        }
        switch_stmt.branches = try self.store.addCFSwitchBranches(branches);
        if (switch_stmt.default_branch == arm) switch_stmt.default_branch = enter;
        const remainder = try self.store.addCFStmt(.{ .switch_stmt = switch_stmt }, origin);
        const join: @FieldType(LIR.CFStmt, "join") = .{ .id = exit, .params = .empty(), .body = arm, .remainder = remainder };
        try self.store.replaceCFStmt(switch_id, .{ .join = join }, origin);
        try joins.record(self.store, join);
        try self.joins.put(exit, switch_id);
        try self.outlined_scopes.put(remainder, .{ .parent_scope = switch_id, .arm = arm });
        // The arm keeps its predecessor, now the join; the switch's other
        // successors move under the switch's copy.
        try self.single_pred.put(remainder, switch_id);
        try self.single_pred.put(enter, remainder);
        var successors = std.ArrayList(CFStmtId).empty;
        try body_clone.appendSuccessors(self.store, &successors, remainder, self.scratch);
        for (successors.items) |successor| {
            if (successor == enter) continue;
            if (self.single_pred.getPtr(successor)) |pred| {
                if (pred.* == switch_id) pred.* = remainder;
            } else if (self.shared.getPtr(successor)) |preds| {
                for (preds.items) |*pred| {
                    if (pred.* == switch_id) pred.* = remainder;
                }
            }
        }
        return exit;
    }
};

/// How a local's value on the threaded path differs from the original path.
const Difference = union(enum) {
    whole,
    /// A struct built in the exit, joined over every definition the walk
    /// reached; per field, how it differs, or null when the field is the same
    /// on every path.
    fields: []const ?Difference,
};

const ExitProbe = struct {
    analysis: *Analysis,
    skipped: *const collections.DenseMap(LocalId, void),
    differs: collections.DenseMap(LocalId, Difference),
    hit: bool = false,
    /// Whether this round of the walk widened how some local differs.
    widened: bool = false,

    fn noteSkipped(probe: *ExitProbe, local: LocalId) void {
        if (probe.skipped.contains(local)) probe.hit = true;
    }

    fn noteObserved(probe: *ExitProbe, local: LocalId) void {
        if (probe.differs.contains(local)) probe.hit = true;
    }

    /// Join `difference` into how `local` differs, noting whether that widened
    /// it.
    fn widen(probe: *ExitProbe, local: LocalId, difference: Difference) ResourceError!void {
        const entry = try probe.differs.getOrPut(local);
        if (!entry.found_existing) {
            entry.value_ptr.* = difference;
            probe.widened = true;
            return;
        }
        if (try joinDifference(probe.analysis.scratch, entry.value_ptr.*, difference)) |joined| {
            entry.value_ptr.* = joined;
            probe.widened = true;
        }
    }

    /// Record what a pure definition's target differs by and report true,
    /// or report false for a statement that observes its reads.
    fn carry(probe: *ExitProbe, stmt: LIR.CFStmt) ResourceError!bool {
        const store = probe.analysis.store;
        switch (stmt) {
            .assign_ref => |assign| {
                if (store.stmtRowOrDefault(assign.extra).take_kind != .none) return false;
                const source = probe.differs.get(assign.op.source) orelse return true;
                const target: ?Difference = switch (assign.op.kind) {
                    .local => source,
                    .field => switch (source) {
                        .whole => .whole,
                        .fields => |fields| if (assign.op.index < fields.len) fields[assign.op.index] else .whole,
                    },
                    .discriminant, .tag_payload, .tag_payload_struct, .list_reinterpret, .nominal => .whole,
                };
                if (target) |difference| try probe.widen(assign.target, difference);
                return true;
            },
            .assign_literal => return true,
            .set_local => |assign| switch (assign.mode) {
                .initialize_join_param => {
                    if (probe.differs.contains(assign.value)) try probe.widen(assign.target, .whole);
                    return true;
                },
                .replace_existing => return false,
            },
            .assign_struct => |assign| {
                const locals = store.getLocalSpan(assign.fields);
                const fields = try probe.analysis.scratch.alloc(?Difference, locals.len);
                var any = false;
                for (fields, 0..) |*field, index| {
                    field.* = probe.differs.get(GuardedList.at(locals, index));
                    if (field.* != null) any = true;
                }
                if (any) try probe.widen(assign.target, .{ .fields = fields });
                return true;
            },
            .init_uninitialized,
            .join,
            .assign_call,
            .assign_call_erased,
            .assign_packed_erased_fn,
            .dyn,
            .assign_low_level,
            .assign_list,
            .assign_tag,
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
            .jump,
            .ret,
            .crash,
            => return false,
        }
    }
};

/// The union of `old` and `new`, or null when `new` adds nothing to `old`.
/// A whole difference covers any per-field one; two per-field differences
/// join field by field. Nested structs nest as deeply as the source does, so
/// the walk keeps its frames in heap storage (design.md "Stack Safety").
fn joinDifference(allocator: Allocator, old: Difference, new: Difference) ResourceError!?Difference {
    const root_old = switch (old) {
        .whole => return null,
        .fields => |fields| fields,
    };
    const root_new = switch (new) {
        .whole => return .whole,
        .fields => |fields| fields,
    };
    var frames = std.ArrayList(JoinFrame).empty;
    defer frames.deinit(allocator);
    try frames.append(allocator, JoinFrame.init(root_old, root_new));
    while (true) {
        const frame = &frames.items[frames.items.len - 1];
        if (frame.next == frame.old.len) {
            const finished = frames.pop().?;
            const result: ?Difference = if (finished.joined) |fields| .{ .fields = fields } else null;
            if (frames.items.len == 0) return result;
            const parent = &frames.items[frames.items.len - 1];
            if (result) |widened| try parent.set(allocator, widened);
            parent.next += 1;
            continue;
        }
        const field = frame.new[frame.next] orelse {
            frame.next += 1;
            continue;
        };
        const existing = frame.old[frame.next] orelse {
            try frame.set(allocator, field);
            frame.next += 1;
            continue;
        };
        const old_fields = switch (existing) {
            .whole => {
                frame.next += 1;
                continue;
            },
            .fields => |fields| fields,
        };
        switch (field) {
            .whole => {
                try frame.set(allocator, .whole);
                frame.next += 1;
            },
            .fields => |new_fields| try frames.append(allocator, JoinFrame.init(old_fields, new_fields)),
        }
    }
}

/// One struct level of `joinDifference`: the field pairs left to join, and
/// the widened copy of `old`, made at the first field that widens.
const JoinFrame = struct {
    old: []const ?Difference,
    new: []const ?Difference,
    next: usize = 0,
    joined: ?[]?Difference = null,

    fn init(old: []const ?Difference, new: []const ?Difference) JoinFrame {
        if (old.len != new.len) base.invariant("{s}", .{"definitions of one local built structs with different field counts"});
        return .{ .old = old, .new = new };
    }

    /// Record `widened` as the joined difference of the field at `next`.
    fn set(frame: *JoinFrame, allocator: Allocator, widened: Difference) ResourceError!void {
        if (frame.joined == null) frame.joined = try allocator.dupe(?Difference, frame.old);
        frame.joined.?[frame.next] = widened;
    }
};

fn releaseRead(remaining: *collections.DenseMap(LocalId, u32), local: LocalId) void {
    if (remaining.getPtr(local)) |count| count.* -= 1;
}

/// The discriminant of a payload-free two-variant tag written as a `bool`
/// literal, whose value is its discriminant.
fn boolLiteralDiscriminant(store: *const LirStore, value: LIR.LiteralValue) ?u32 {
    return switch (value) {
        .i64_literal => |literal| if (literal.layout_idx == .bool) @intCast(literal.value) else null,
        .i128_literal => |id| blk: {
            const literal = store.stmtRow(id);
            break :blk if (literal.layout_idx == .bool) @intCast(literal.value) else null;
        },
        .f64_literal,
        .f32_literal,
        .dec_literal,
        .str_literal,
        .static_data,
        .bytes_literal,
        .proc_ref,
        => null,
    };
}

/// Statements an edge may consist of before its jump: pure local aliases,
/// payload-free tags, literals, structs, and join-parameter writes.
fn edgeStatement(store: *const LirStore, stmt: LIR.CFStmt) bool {
    if (stmt == .assign_ref) return stmt.assign_ref.op.kind == .local and store.stmtRowOrDefault(stmt.assign_ref.extra).take_kind == .none;
    if (stmt == .assign_tag) return stmt.assign_tag.payload == null;
    if (stmt == .assign_literal) return true;
    if (stmt == .assign_struct) return true;
    if (stmt == .set_local) return stmt.set_local.mode == .initialize_join_param;
    return false;
}

/// The local an edge definition binds; a join-parameter write rebinds one
/// instead.
fn edgeTarget(stmt: LIR.CFStmt) ?LocalId {
    return if (stmt == .set_local) null else body_clone.definedTarget(stmt);
}

/// An edge definition continuing at `next` instead.
fn withNext(stmt: LIR.CFStmt, next: CFStmtId) LIR.CFStmt {
    var updated = stmt;
    body_clone.setLinearNext(&updated, next);
    return updated;
}

/// A join with ordinary parameters only: no retained units and no
/// maybe-uninitialized environment.
fn plainJoin(store: *const LirStore, join: @FieldType(LIR.CFStmt, "join")) bool {
    return store.stmtRowOrDefault(join.extra).retained.len == 0 and store.stmtRowOrDefault(join.extra).maybe_uninitialized_params.len == 0;
}

const testing = std.testing;

const FlagLoop = struct {
    store: LirStore,
    proc: LIR.LirProcSpecId,
    /// The first statement of the loop body's `Done` arm.
    done_arm: CFStmtId,
    exit: LIR.JoinPointId,
    merge: LIR.JoinPointId,
    first_fresh_join: u32,

    fn deinit(self: *FlagLoop) void {
        self.store.deinit();
    }

    fn run(self: *FlagLoop) ResourceError!void {
        var joins = body_clone.JoinParamIndex.init(testing.allocator);
        defer joins.deinit();
        joins.next_join_point = self.first_fresh_join;
        try runProc(&self.store, self.proc, testing.allocator, &joins);
    }

    /// The join the `Done` arm finally jumps to, and whether it still writes
    /// join parameters on the way.
    fn doneEdge(self: *const FlagLoop) struct { target: LIR.JoinPointId, writes_params: bool } {
        var writes_params = false;
        var cursor = self.done_arm;
        while (true) {
            const stmt = self.store.getCFStmtImmediate(cursor);
            if (stmt.* == .jump) return .{ .target = stmt.jump.target, .writes_params = writes_params };
            if (stmt.* == .set_local) writes_params = true;
            cursor = if (stmt.* == .set_local)
                stmt.set_local.next
            else if (stmt.* == .assign_ref)
                stmt.assign_ref.next
            else if (stmt.* == .assign_tag)
                stmt.assign_tag.next
            else
                stmt.assign_literal.next;
        }
    }
};

/// `while !$done { match step($state) { Done => $done = True, Next(s) => { $state = s; $steps += 1 } } }`
/// lowered with the loop exit reading either `$steps` or `$done`, directly,
/// as a field of the `($done, $state, $steps)` tuple the exit packs, or as
/// the parameter of a join after the loop that the exit writes every loop
/// variable into. The tuple shapes also give the merge body the unit value a
/// statement-position assignment produces.
fn flagLoop(exit_reads: ExitReads, true_flag: TrueFlag, header_test: HeaderTest) Allocator.Error!FlagLoop {
    var store = LirStore.init(testing.allocator);
    errdefer store.deinit();
    var joins = body_clone.JoinParamIndex.init(testing.allocator);
    defer joins.deinit();
    const loop = try addFlagLoop(&store, &joins, exit_reads, true_flag, header_test, null);
    const proc = try store.addProcSpec(.{
        .name = store.freshSyntheticSymbol(),
        .identity = LIR.ProcIdentity.forTest(0),
        .args = .empty(),
        .body = .some(loop.body),
        .ret_layout = loop.ret_layout,
    }, .none);
    return .{ .store = store, .proc = proc, .done_arm = loop.done_arm, .exit = loop.exit, .merge = loop.merge, .first_fresh_join = joins.next_join_point };
}

const ExitReads = enum { steps, done, tuple_steps, tuple_done, carried_steps, carried_done, branch_alias_done, branch_tuples_done };
const TrueFlag = enum { tag, bool_literal };
const HeaderTest = enum { discriminant, bool_not, bool_not_inline_exit };

/// One flag loop of `flagLoop`'s shape, whose exit continues at `then`, or
/// returns its value when `then` is null.
fn addFlagLoop(
    store: *LirStore,
    joins: *body_clone.JoinParamIndex,
    exit_reads: ExitReads,
    true_flag: TrueFlag,
    header_test: HeaderTest,
    then: ?CFStmtId,
) Allocator.Error!struct { body: CFStmtId, done_arm: CFStmtId, exit: LIR.JoinPointId, merge: LIR.JoinPointId, ret_layout: @import("layout").Idx } {
    const header = joins.freshJoinPoint();
    const exit = joins.freshJoinPoint();
    const loop_body = joins.freshJoinPoint();
    const merge = joins.freshJoinPoint();
    const after = joins.freshJoinPoint();
    const shared = joins.freshJoinPoint();

    const local = struct {
        fn add(s: *LirStore, layout_idx: @import("layout").Idx) Allocator.Error!LocalId {
            return try s.addLocal(.{ .layout_idx = layout_idx });
        }
    }.add;
    const done = try local(store, .bool);
    const state = try local(store, .u64);
    const steps = try local(store, .u64);
    const merge_done = try local(store, .bool);
    const merge_state = try local(store, .u64);
    const merge_steps = try local(store, .u64);

    // Loop exit.
    const reads_steps = exit_reads == .steps or exit_reads == .tuple_steps or exit_reads == .carried_steps;
    const exit_value = try local(store, if (reads_steps) .u64 else .bool);
    const ret = then orelse try store.addCFStmt(.{ .ret = .{ .value = exit_value } }, .test_fixture);
    // The join after the loop, for the shapes that carry every loop variable
    // into it: its parameters, and the read of the one the exit uses.
    const after_done = try local(store, .bool);
    const after_state = try local(store, .u64);
    const after_steps = try local(store, .u64);
    const after_body = try store.addCFStmt(.{ .assign_ref = .{
        .target = exit_value,
        .op = .local(if (reads_steps) after_steps else after_done),
        .next = ret,
    } }, .test_fixture);
    const exit_body = switch (exit_reads) {
        .carried_steps, .carried_done => blk: {
            var carry = try store.addCFStmt(.{ .jump = .{ .target = after } }, .test_fixture);
            for ([_]LocalId{ after_steps, after_state, after_done }, [_]LocalId{ steps, state, done }) |param, value| {
                carry = try store.addCFStmt(.{ .set_local = .{ .target = param, .value = value, .mode = .initialize_join_param, .next = carry } }, .test_fixture);
            }
            break :blk carry;
        },
        .branch_alias_done, .branch_tuples_done => blk: {
            // `shared` is a parameterless join whose body reads `alias`, which
            // each arm of a switch on `$state` defines before jumping to it.
            // With `branch_alias_done` the first arm binds `alias` to a
            // literal and the default arm to `$done`; with
            // `branch_tuples_done` the arms build `(Bool.False, $done)` and
            // `($done, Bool.False)` and the body reads field 0, which is
            // `$done` on the default arm's path. The pass reads no layouts, so
            // the tuple's local takes any.
            const alias = try local(store, .bool);
            const read = try store.addCFStmt(.{ .assign_ref = .{
                .target = exit_value,
                .op = if (exit_reads == .branch_alias_done) .local(alias) else .field(alias, 0),
                .next = ret,
            } }, .test_fixture);
            const first_arm = if (exit_reads == .branch_alias_done)
                try store.addCFStmt(.{ .assign_literal = .{
                    .target = alias,
                    .value = .{ .i64_literal = .{ .value = 0, .layout_idx = .bool } },
                    .next = try store.addCFStmt(.{ .jump = .{ .target = shared } }, .test_fixture),
                } }, .test_fixture)
            else struct_first: {
                // `Bool.False` as a tuple field.
                const false_first = try local(store, .bool);
                const build = try store.addCFStmt(.{ .assign_struct = .{
                    .target = alias,
                    .fields = try store.addLocalSpan(&.{ false_first, done }),
                    .next = try store.addCFStmt(.{ .jump = .{ .target = shared } }, .test_fixture),
                } }, .test_fixture);
                break :struct_first try store.addCFStmt(.{ .assign_literal = .{
                    .target = false_first,
                    .value = .{ .i64_literal = .{ .value = 0, .layout_idx = .bool } },
                    .next = build,
                } }, .test_fixture);
            };
            const default_arm = if (exit_reads == .branch_alias_done)
                try store.addCFStmt(.{ .assign_ref = .{
                    .target = alias,
                    .op = .local(done),
                    .next = try store.addCFStmt(.{ .jump = .{ .target = shared } }, .test_fixture),
                } }, .test_fixture)
            else struct_default: {
                // `Bool.False` as a tuple field.
                const false_default = try local(store, .bool);
                const build = try store.addCFStmt(.{ .assign_struct = .{
                    .target = alias,
                    .fields = try store.addLocalSpan(&.{ done, false_default }),
                    .next = try store.addCFStmt(.{ .jump = .{ .target = shared } }, .test_fixture),
                } }, .test_fixture);
                break :struct_default try store.addCFStmt(.{ .assign_literal = .{
                    .target = false_default,
                    .value = .{ .i64_literal = .{ .value = 0, .layout_idx = .bool } },
                    .next = build,
                } }, .test_fixture);
            };
            const choose = try store.addCFStmt(.{ .switch_stmt = .{
                .cond = state,
                .branches = try store.addCFSwitchBranches(&.{.{ .value = 0, .body = first_arm }}),
                .default_branch = default_arm,
            } }, .test_fixture);
            break :blk try store.addCFStmt(.{ .join = .{
                .id = shared,
                .params = .empty(),
                .body = read,
                .remainder = choose,
            } }, .test_fixture);
        },
        .steps, .done => try store.addCFStmt(.{ .assign_ref = .{
            .target = exit_value,
            .op = .local(if (reads_steps) steps else done),
            .next = ret,
        } }, .test_fixture),
        .tuple_steps, .tuple_done => blk: {
            // The pass reads no layouts, so the tuple's local takes any.
            const tuple = try local(store, .u64);
            const read = try store.addCFStmt(.{ .assign_ref = .{
                .target = exit_value,
                .op = .field(tuple, if (reads_steps) 2 else 0),
                .next = ret,
            } }, .test_fixture);
            break :blk try store.addCFStmt(.{ .assign_struct = .{
                .target = tuple,
                .fields = try store.addLocalSpan(&.{ done, state, steps }),
                .next = read,
            } }, .test_fixture);
        },
    };

    // Merge join body: forward every parameter to the header.
    const back_edge = try store.addCFStmt(.{ .jump = .{ .target = header } }, .test_fixture);
    var forward = back_edge;
    for ([_]LocalId{ steps, state, done }, [_]LocalId{ merge_steps, merge_state, merge_done }) |header_param, merge_param| {
        const copy = try local(store, store.getLocal(merge_param).layout_idx);
        forward = try store.addCFStmt(.{ .set_local = .{ .target = header_param, .value = copy, .mode = .initialize_join_param, .next = forward } }, .test_fixture);
        forward = try store.addCFStmt(.{ .assign_ref = .{ .target = copy, .op = .local(merge_param), .next = forward } }, .test_fixture);
    }
    if (exit_reads == .tuple_steps or exit_reads == .tuple_done) {
        const unit = try local(store, .zst);
        forward = try store.addCFStmt(.{ .assign_struct = .{ .target = unit, .fields = .empty(), .next = forward } }, .test_fixture);
    }

    // `Done`: the flag becomes True, the rest of the state is unchanged.
    const done_jump = try store.addCFStmt(.{ .jump = .{ .target = merge } }, .test_fixture);
    const true_tag = try local(store, .bool);
    const same_state = try local(store, .u64);
    const same_steps = try local(store, .u64);
    var done_arm = done_jump;
    done_arm = try store.addCFStmt(.{ .set_local = .{ .target = merge_steps, .value = same_steps, .mode = .initialize_join_param, .next = done_arm } }, .test_fixture);
    done_arm = try store.addCFStmt(.{ .set_local = .{ .target = merge_state, .value = same_state, .mode = .initialize_join_param, .next = done_arm } }, .test_fixture);
    done_arm = try store.addCFStmt(.{ .set_local = .{ .target = merge_done, .value = true_tag, .mode = .initialize_join_param, .next = done_arm } }, .test_fixture);
    done_arm = try store.addCFStmt(.{ .assign_ref = .{ .target = same_steps, .op = .local(steps), .next = done_arm } }, .test_fixture);
    done_arm = try store.addCFStmt(.{ .assign_ref = .{ .target = same_state, .op = .local(state), .next = done_arm } }, .test_fixture);
    done_arm = try store.addCFStmt(switch (true_flag) {
        .tag => .{ .assign_tag = .{ .target = true_tag, .variant_index = 1, .discriminant = 1, .payload = null, .next = done_arm } },
        .bool_literal => .{ .assign_literal = .{ .target = true_tag, .value = .{ .i128_literal = try store.addStmtRow(LIR.I128Literal, .{ .value = 1, .layout_idx = .bool }) }, .next = done_arm } },
    }, .test_fixture);

    // `Next`: the flag is unchanged and the state is replaced.
    const next_jump = try store.addCFStmt(.{ .jump = .{ .target = merge } }, .test_fixture);
    const same_done = try local(store, .bool);
    const next_state = try local(store, .u64);
    const next_steps = try local(store, .u64);
    var next_arm = next_jump;
    next_arm = try store.addCFStmt(.{ .set_local = .{ .target = merge_steps, .value = next_steps, .mode = .initialize_join_param, .next = next_arm } }, .test_fixture);
    next_arm = try store.addCFStmt(.{ .set_local = .{ .target = merge_state, .value = next_state, .mode = .initialize_join_param, .next = next_arm } }, .test_fixture);
    next_arm = try store.addCFStmt(.{ .set_local = .{ .target = merge_done, .value = same_done, .mode = .initialize_join_param, .next = next_arm } }, .test_fixture);
    next_arm = try store.addCFStmt(.{ .assign_literal = .{ .target = next_steps, .value = .{ .i64_literal = .{ .value = 1, .layout_idx = .u64 } }, .next = next_arm } }, .test_fixture);
    next_arm = try store.addCFStmt(.{ .assign_literal = .{ .target = next_state, .value = .{ .i64_literal = .{ .value = 2, .layout_idx = .u64 } }, .next = next_arm } }, .test_fixture);
    next_arm = try store.addCFStmt(.{ .assign_ref = .{ .target = same_done, .op = .local(done), .next = next_arm } }, .test_fixture);

    // The step outcome, standing in for a call's result.
    const step = try store.addCFStmt(.{ .switch_stmt = .{
        .cond = state,
        .branches = try store.addCFSwitchBranches(&.{.{ .value = 0, .body = done_arm }}),
        .default_branch = next_arm,
    } }, .test_fixture);
    const merge_join = try store.addCFStmt(.{ .join = .{
        .id = merge,
        .params = try store.addLocalSpan(&.{ merge_done, merge_state, merge_steps }),
        .body = forward,
        .remainder = step,
    } }, .test_fixture);

    // Header: `while !$done`, either testing the flag's discriminant or
    // testing `bool_not` of the flag. With `bool_not_inline_exit` the switch
    // runs the loop body and the exit in its arms, with no joins for either.
    const flag_copy = try local(store, .bool);
    const header_entry = switch (header_test) {
        .discriminant => blk: {
            const flag_discriminant = try local(store, .u32);
            const test_flag = try store.addCFStmt(.{ .switch_stmt = .{
                .cond = flag_discriminant,
                .branches = try store.addCFSwitchBranches(&.{.{ .value = 1, .body = try store.addCFStmt(.{ .jump = .{ .target = exit } }, .test_fixture) }}),
                .default_branch = try store.addCFStmt(.{ .jump = .{ .target = loop_body } }, .test_fixture),
            } }, .test_fixture);
            const read_discriminant = try store.addCFStmt(.{ .assign_ref = .{ .target = flag_discriminant, .op = .discriminant(flag_copy), .next = test_flag } }, .test_fixture);
            break :blk try store.addCFStmt(.{ .assign_ref = .{ .target = flag_copy, .op = .local(done), .next = read_discriminant } }, .test_fixture);
        },
        .bool_not, .bool_not_inline_exit => blk: {
            const not_done = try local(store, .bool);
            const test_flag = try store.addCFStmt(.{ .switch_stmt = .{
                .cond = not_done,
                .branches = try store.addCFSwitchBranches(&.{.{ .value = 1, .body = if (header_test == .bool_not_inline_exit)
                    merge_join
                else
                    try store.addCFStmt(.{ .jump = .{ .target = loop_body } }, .test_fixture) }}),
                .default_branch = if (header_test == .bool_not_inline_exit)
                    exit_body
                else
                    try store.addCFStmt(.{ .jump = .{ .target = exit } }, .test_fixture),
            } }, .test_fixture);
            const negate = try store.addCFStmt(.{ .assign_low_level = .{
                .target = not_done,
                .op = .bool_not,
                .rc_effect = try store.addRcEffect(LIR.LowLevel.bool_not.rcEffect()),
                .args = try store.addLocalSpan(&.{flag_copy}),
                .next = test_flag,
            } }, .test_fixture);
            break :blk try store.addCFStmt(.{ .assign_ref = .{ .target = flag_copy, .op = .local(done), .next = negate } }, .test_fixture);
        },
    };
    const exit_join = if (header_test == .bool_not_inline_exit)
        header_entry
    else
        try store.addCFStmt(.{ .join = .{
            .id = exit,
            .params = .empty(),
            .body = exit_body,
            .remainder = try store.addCFStmt(.{ .join = .{ .id = loop_body, .params = .empty(), .body = merge_join, .remainder = header_entry } }, .test_fixture),
        } }, .test_fixture);

    // Entry.
    const enter = try store.addCFStmt(.{ .jump = .{ .target = header } }, .test_fixture);
    const initial_done = try local(store, .bool);
    const initial_state = try local(store, .u64);
    const initial_steps = try local(store, .u64);
    var entry = enter;
    entry = try store.addCFStmt(.{ .set_local = .{ .target = steps, .value = initial_steps, .mode = .initialize_join_param, .next = entry } }, .test_fixture);
    entry = try store.addCFStmt(.{ .set_local = .{ .target = state, .value = initial_state, .mode = .initialize_join_param, .next = entry } }, .test_fixture);
    entry = try store.addCFStmt(.{ .set_local = .{ .target = done, .value = initial_done, .mode = .initialize_join_param, .next = entry } }, .test_fixture);
    entry = try store.addCFStmt(.{ .assign_literal = .{ .target = initial_steps, .value = .{ .i64_literal = .{ .value = 0, .layout_idx = .u64 } }, .next = entry } }, .test_fixture);
    entry = try store.addCFStmt(.{ .assign_literal = .{ .target = initial_state, .value = .{ .i64_literal = .{ .value = 5, .layout_idx = .u64 } }, .next = entry } }, .test_fixture);
    entry = try store.addCFStmt(.{ .assign_tag = .{ .target = initial_done, .variant_index = 0, .discriminant = 0, .payload = null, .next = entry } }, .test_fixture);
    const header_join = try store.addCFStmt(.{ .join = .{
        .id = header,
        .params = try store.addLocalSpan(&.{ done, state, steps }),
        .body = exit_join,
        .remainder = entry,
    } }, .test_fixture);

    const body = switch (exit_reads) {
        .carried_steps, .carried_done => try store.addCFStmt(.{ .join = .{
            .id = after,
            .params = try store.addLocalSpan(&.{ after_done, after_state, after_steps }),
            .body = after_body,
            .remainder = header_join,
        } }, .test_fixture),
        .steps, .done, .tuple_steps, .tuple_done, .branch_alias_done, .branch_tuples_done => header_join,
    };
    return .{ .body = body, .done_arm = done_arm, .exit = exit, .merge = merge, .ret_layout = store.getLocal(exit_value).layout_idx };
}

test "known tag jump sends a flag loop's exit edge straight to the exit" {
    var fixture = try flagLoop(.steps, .tag, .discriminant);
    defer fixture.deinit();
    try fixture.run();
    const edge = fixture.doneEdge();
    try testing.expectEqual(fixture.exit, edge.target);
    try testing.expect(!edge.writes_params);
}

test "known tag jump keeps the edge when the exit reads the flag it sets" {
    var fixture = try flagLoop(.done, .tag, .discriminant);
    defer fixture.deinit();
    try fixture.run();
    const edge = fixture.doneEdge();
    try testing.expectEqual(fixture.merge, edge.target);
    try testing.expect(edge.writes_params);
}

test "known tag jump reads a bool literal flag as the tag it is" {
    var fixture = try flagLoop(.steps, .bool_literal, .discriminant);
    defer fixture.deinit();
    try fixture.run();
    const edge = fixture.doneEdge();
    try testing.expectEqual(fixture.exit, edge.target);
    try testing.expect(!edge.writes_params);
}

test "known tag jump evaluates bool_not of a known flag in the loop header" {
    var fixture = try flagLoop(.steps, .tag, .bool_not);
    defer fixture.deinit();
    try fixture.run();
    const edge = fixture.doneEdge();
    try testing.expectEqual(fixture.exit, edge.target);
    try testing.expect(!edge.writes_params);
}

test "known tag jump keeps a bool_not header edge when the exit reads the flag it sets" {
    var fixture = try flagLoop(.done, .tag, .bool_not);
    defer fixture.deinit();
    try fixture.run();
    const edge = fixture.doneEdge();
    try testing.expectEqual(fixture.merge, edge.target);
    try testing.expect(edge.writes_params);
}

test "known tag jump threads past an exit that reads an unchanged field of a tuple holding the flag" {
    var fixture = try flagLoop(.tuple_steps, .tag, .bool_not);
    defer fixture.deinit();
    try fixture.run();
    const edge = fixture.doneEdge();
    try testing.expectEqual(fixture.exit, edge.target);
    try testing.expect(!edge.writes_params);
}

test "known tag jump keeps the edge when the exit reads the flag's field of a tuple" {
    var fixture = try flagLoop(.tuple_done, .tag, .bool_not);
    defer fixture.deinit();
    try fixture.run();
    const edge = fixture.doneEdge();
    try testing.expectEqual(fixture.merge, edge.target);
    try testing.expect(edge.writes_params);
}

test "known tag jump outlines an inline exit arm into a join the edge jumps to" {
    var fixture = try flagLoop(.steps, .tag, .bool_not_inline_exit);
    defer fixture.deinit();
    try fixture.run();
    const edge = fixture.doneEdge();
    try testing.expectEqual(@as(LIR.JoinPointId, @fromBackingInt(@intCast(fixture.first_fresh_join))), edge.target);
    try testing.expect(!edge.writes_params);
}

test "known tag jump threads past an exit that carries the flag into a join whose body never reads it" {
    var fixture = try flagLoop(.carried_steps, .tag, .bool_not);
    defer fixture.deinit();
    try fixture.run();
    const edge = fixture.doneEdge();
    try testing.expectEqual(fixture.exit, edge.target);
    try testing.expect(!edge.writes_params);
}

test "known tag jump keeps the edge when the exit carries the flag into a join whose body reads it" {
    var fixture = try flagLoop(.carried_done, .tag, .bool_not);
    defer fixture.deinit();
    try fixture.run();
    const edge = fixture.doneEdge();
    try testing.expectEqual(fixture.merge, edge.target);
    try testing.expect(edge.writes_params);
}

test "known tag jump outlines an inline exit arm that carries the flag into a join whose body never reads it" {
    var fixture = try flagLoop(.carried_steps, .tag, .bool_not_inline_exit);
    defer fixture.deinit();
    try fixture.run();
    const edge = fixture.doneEdge();
    try testing.expectEqual(@as(LIR.JoinPointId, @fromBackingInt(@intCast(fixture.first_fresh_join))), edge.target);
    try testing.expect(!edge.writes_params);
}

test "known tag jump keeps an inline exit arm in place when the exit reads the flag it sets" {
    var fixture = try flagLoop(.done, .tag, .bool_not_inline_exit);
    defer fixture.deinit();
    try fixture.run();
    const edge = fixture.doneEdge();
    try testing.expectEqual(fixture.merge, edge.target);
    try testing.expect(edge.writes_params);
}

// The default arm binds a local the shared join's body reads to `$done`, so
// the exit observes the flag and the edge must keep writing it.
test "known tag jump keeps the edge when a shared join in the exit reads an alias of the flag one arm defines" {
    var fixture = try flagLoop(.branch_alias_done, .tag, .bool_not);
    defer fixture.deinit();
    try fixture.run();
    const edge = fixture.doneEdge();
    try testing.expectEqual(fixture.merge, edge.target);
    try testing.expect(edge.writes_params);
}

// The two arms build tuples holding `$done` in different fields, and the
// shared join's body reads the field that holds it on the default arm's path,
// so the exit observes the flag and the edge must keep writing it.
test "known tag jump keeps the edge when a shared join in the exit reads the flag's field of a tuple only one arm puts it in" {
    var fixture = try flagLoop(.branch_tuples_done, .tag, .bool_not);
    defer fixture.deinit();
    try fixture.run();
    const edge = fixture.doneEdge();
    try testing.expectEqual(fixture.merge, edge.target);
    try testing.expect(edge.writes_params);
}

test "known tag jump joins differences of structs nested far deeper than the call stack could hold" {
    var arena = std.heap.ArenaAllocator.init(testing.allocator);
    defer arena.deinit();
    const allocator = arena.allocator();
    const depth = 100_000;
    // Each level is a pair whose first field holds the next level. At the
    // bottom, `old` differs only in the first field and `new` only in the
    // second, so the join widens every level.
    var old_bottom = try allocator.alloc(?Difference, 2);
    old_bottom[0] = .whole;
    old_bottom[1] = null;
    var new_bottom = try allocator.alloc(?Difference, 2);
    new_bottom[0] = null;
    new_bottom[1] = .whole;
    var old: Difference = .{ .fields = old_bottom };
    var new: Difference = .{ .fields = new_bottom };
    for (0..depth) |_| {
        const old_level = try allocator.alloc(?Difference, 2);
        old_level[0] = old;
        old_level[1] = null;
        old = .{ .fields = old_level };
        const new_level = try allocator.alloc(?Difference, 2);
        new_level[0] = new;
        new_level[1] = null;
        new = .{ .fields = new_level };
    }

    var joined = (try joinDifference(allocator, old, new)).?;
    try testing.expectEqual(@as(?Difference, null), try joinDifference(allocator, joined, new));
    for (0..depth) |_| {
        try testing.expectEqual(@as(?Difference, null), joined.fields[1]);
        joined = joined.fields[0].?;
    }
    try testing.expectEqual(Difference.whole, joined.fields[0].?);
    try testing.expectEqual(Difference.whole, joined.fields[1].?);
}

/// `t = Tag; a = t; match a { Tag => r0, _ => r1 }` as a switch on `a`'s
/// discriminant, with `t` bound a second time to the other tag first when
/// `bound_twice` is set.
const KnownSwitch = struct {
    store: LirStore,
    proc: LIR.LirProcSpecId,
    switch_stmt: CFStmtId,
    selected_value: LocalId,

    fn init(bound_twice: bool) Allocator.Error!KnownSwitch {
        var store = LirStore.init(testing.allocator);
        errdefer store.deinit();
        const tag = try store.addLocal(.{ .layout_idx = .bool });
        const alias = try store.addLocal(.{ .layout_idx = .bool });
        const discriminant = try store.addLocal(.{ .layout_idx = .u32 });
        const selected_value = try store.addLocal(.{ .layout_idx = .u64 });
        const other_value = try store.addLocal(.{ .layout_idx = .u64 });
        const switch_stmt = try store.addCFStmt(.{ .switch_stmt = .{
            .cond = discriminant,
            .branches = try store.addCFSwitchBranches(&.{.{ .value = 0, .body = try store.addCFStmt(.{ .ret = .{ .value = selected_value } }, .test_fixture) }}),
            .default_branch = try store.addCFStmt(.{ .ret = .{ .value = other_value } }, .test_fixture),
        } }, .test_fixture);
        var entry = try store.addCFStmt(.{ .assign_ref = .{ .target = discriminant, .op = .discriminant(alias), .next = switch_stmt } }, .test_fixture);
        entry = try store.addCFStmt(.{ .assign_ref = .{ .target = alias, .op = .local(tag), .next = entry } }, .test_fixture);
        entry = try store.addCFStmt(.{ .assign_tag = .{ .target = tag, .variant_index = 0, .discriminant = 0, .payload = null, .next = entry } }, .test_fixture);
        if (bound_twice) {
            entry = try store.addCFStmt(.{ .assign_tag = .{ .target = tag, .variant_index = 1, .discriminant = 1, .payload = null, .next = entry } }, .test_fixture);
        }
        const proc = try store.addProcSpec(.{
            .name = store.freshSyntheticSymbol(),
            .identity = LIR.ProcIdentity.forTest(0),
            .args = .empty(),
            .body = .some(entry),
            .ret_layout = .u64,
        }, .none);
        return .{ .store = store, .proc = proc, .switch_stmt = switch_stmt, .selected_value = selected_value };
    }

    fn deinit(self: *KnownSwitch) void {
        self.store.deinit();
    }

    fn run(self: *KnownSwitch) ResourceError!void {
        var joins = body_clone.JoinParamIndex.init(testing.allocator);
        defer joins.deinit();
        joins.next_join_point = body_clone.firstFreshJoinPoint(&self.store);
        try runProc(&self.store, self.proc, testing.allocator, &joins);
    }
};

test "known switch folding replaces a switch on a tag bound once with the arm it selects" {
    var fixture = try KnownSwitch.init(false);
    defer fixture.deinit();
    try fixture.run();
    const folded = fixture.store.getCFStmt(fixture.switch_stmt);
    try testing.expect(folded == .ret);
    try testing.expectEqual(fixture.selected_value, folded.ret.value);
}

test "known switch folding keeps a switch on a tag bound more than once" {
    var fixture = try KnownSwitch.init(true);
    defer fixture.deinit();
    try fixture.run();
    try testing.expect(fixture.store.getCFStmt(fixture.switch_stmt) == .switch_stmt);
}

/// Bytes live at once through this allocator, at most.
const PeakBytesAllocator = struct {
    child: Allocator,
    live_bytes: usize = 0,
    peak_bytes: usize = 0,

    fn allocator(self: *PeakBytesAllocator) Allocator {
        return .{ .ptr = self, .vtable = &.{ .alloc = alloc, .resize = resize, .remap = remap, .free = free } };
    }

    fn grow(self: *PeakBytesAllocator, old_len: usize, new_len: usize) void {
        self.live_bytes = self.live_bytes - old_len + new_len;
        self.peak_bytes = @max(self.peak_bytes, self.live_bytes);
    }

    fn alloc(ctx: *anyopaque, len: usize, alignment: std.mem.Alignment, ret_addr: usize) ?[*]u8 {
        const self: *PeakBytesAllocator = @ptrCast(@alignCast(ctx));
        const result = self.child.rawAlloc(len, alignment, ret_addr);
        if (result != null) self.grow(0, len);
        return result;
    }

    fn resize(ctx: *anyopaque, memory: []u8, alignment: std.mem.Alignment, new_len: usize, ret_addr: usize) bool {
        const self: *PeakBytesAllocator = @ptrCast(@alignCast(ctx));
        if (!self.child.rawResize(memory, alignment, new_len, ret_addr)) return false;
        self.grow(memory.len, new_len);
        return true;
    }

    fn remap(ctx: *anyopaque, memory: []u8, alignment: std.mem.Alignment, new_len: usize, ret_addr: usize) ?[*]u8 {
        const self: *PeakBytesAllocator = @ptrCast(@alignCast(ctx));
        const result = self.child.rawRemap(memory, alignment, new_len, ret_addr);
        if (result != null) self.grow(memory.len, new_len);
        return result;
    }

    fn free(ctx: *anyopaque, memory: []u8, alignment: std.mem.Alignment, ret_addr: usize) void {
        const self: *PeakBytesAllocator = @ptrCast(@alignCast(ctx));
        self.child.rawFree(memory, alignment, ret_addr);
        self.grow(memory.len, 0);
    }
};

/// A procedure whose argument selects one of `count` flag loops, each
/// returning what its exit reads.
const FlagLoopSwitch = struct {
    store: LirStore,
    joins: body_clone.JoinParamIndex,
    proc: LIR.LirProcSpecId,

    fn init(count: usize, exit_reads: ExitReads) Allocator.Error!FlagLoopSwitch {
        var store = LirStore.init(testing.allocator);
        errdefer store.deinit();
        var joins = body_clone.JoinParamIndex.init(testing.allocator);
        errdefer joins.deinit();
        var branches = std.ArrayList(LIR.CFSwitchBranch).empty;
        defer branches.deinit(testing.allocator);
        var ret_layout: @import("layout").Idx = .u64;
        for (0..count) |index| {
            const loop = try addFlagLoop(&store, &joins, exit_reads, .tag, .discriminant, null);
            ret_layout = loop.ret_layout;
            try branches.append(testing.allocator, .{ .value = index, .body = loop.body });
        }
        const selector = try store.addLocal(.{ .layout_idx = .u64 });
        const fallback = try store.addLocal(.{ .layout_idx = ret_layout });
        const root = try store.addCFStmt(.{ .switch_stmt = .{
            .cond = selector,
            .branches = try store.addCFSwitchBranches(branches.items),
            .default_branch = try store.addCFStmt(.{ .ret = .{ .value = fallback } }, .test_fixture),
        } }, .test_fixture);
        const proc = try store.addProcSpec(.{
            .name = store.freshSyntheticSymbol(),
            .identity = LIR.ProcIdentity.forTest(0),
            .args = .empty(),
            .body = .some(root),
            .ret_layout = ret_layout,
        }, .none);
        return .{ .store = store, .joins = joins, .proc = proc };
    }

    fn deinit(self: *FlagLoopSwitch) void {
        self.joins.deinit();
        self.store.deinit();
    }
};

fn testThreadingWork(count: usize) (ResourceError || error{TestExpectedEqual})!WorkStats {
    var loops = try FlagLoopSwitch.init(count, .steps);
    defer loops.deinit();
    var stats: WorkStats = .{};
    try runProcWithStats(&loops.store, loops.proc, testing.allocator, &loops.joins, &stats);
    // One round threads every loop's exit edge, and one finds nothing left.
    try testing.expectEqual(@as(usize, 2), stats.rounds);
    return stats;
}

test "known tag jump work grows linearly with the edges it threads" {
    const small = try testThreadingWork(16);
    const medium = try testThreadingWork(32);
    const large = try testThreadingWork(64);
    // Doubling the loops, and with them the procedure, at most about
    // doubles the work; rebuilding the analysis after every rewrite
    // quadruples it.
    try testing.expect(medium.statement_visits * 2 <= small.statement_visits * 5);
    try testing.expect(large.statement_visits * 2 <= medium.statement_visits * 5);
}

/// Threads `count` flag loops that run one after another, each loop's exit
/// continuing into the next loop.
fn testSequentialLoopsWork(count: usize) (ResourceError || error{ TestExpectedEqual, TestUnexpectedResult })!WorkStats {
    var store = LirStore.init(testing.allocator);
    defer store.deinit();
    var joins = body_clone.JoinParamIndex.init(testing.allocator);
    defer joins.deinit();
    const Edge = struct { done_arm: CFStmtId, exit: LIR.JoinPointId };
    var edges = std.ArrayList(Edge).empty;
    defer edges.deinit(testing.allocator);
    var then: ?CFStmtId = null;
    for (0..count) |_| {
        const loop = try addFlagLoop(&store, &joins, .steps, .tag, .discriminant, then);
        try edges.append(testing.allocator, .{ .done_arm = loop.done_arm, .exit = loop.exit });
        then = loop.body;
    }
    const proc = try store.addProcSpec(.{
        .name = store.freshSyntheticSymbol(),
        .identity = LIR.ProcIdentity.forTest(0),
        .args = .empty(),
        .body = .some(then.?),
        .ret_layout = .u64,
    }, .none);
    var stats: WorkStats = .{};
    try runProcWithStats(&store, proc, testing.allocator, &joins, &stats);
    // One round threads every loop's exit edge, and one finds nothing left.
    try testing.expectEqual(@as(usize, 2), stats.rounds);
    for (edges.items) |edge| {
        var cursor = edge.done_arm;
        while (store.getCFStmt(cursor) != .jump) {
            const stmt = store.getCFStmt(cursor);
            // Threading leaves no parameter write on the edge.
            try testing.expect(edgeTarget(stmt) != null);
            cursor = switch (stmt) {
                .assign_ref => |assign| assign.next,
                .assign_tag => |assign| assign.next,
                else => return error.TestUnexpectedResult,
            };
        }
        try testing.expectEqual(edge.exit, store.getCFStmt(cursor).jump.target);
    }
    return stats;
}

// repro for https://github.com/roc-lang/roc/issues/13976
test "known tag jump work grows linearly when each loop's exit continues into the next loop" {
    const small = try testSequentialLoopsWork(16);
    const medium = try testSequentialLoopsWork(32);
    const large = try testSequentialLoopsWork(64);
    // Doubling the loops, and with them the procedure, at most about
    // doubles the work: deciding whether an exit observes what its edge
    // changes must not cost a walk of every loop after it.
    try testing.expect(medium.statement_visits * 2 <= small.statement_visits * 5);
    try testing.expect(large.statement_visits * 2 <= medium.statement_visits * 5);
}

fn testRejectingScratch(count: usize) ResourceError!usize {
    var loops = try FlagLoopSwitch.init(count, .done);
    defer loops.deinit();
    var peak: PeakBytesAllocator = .{ .child = testing.allocator };
    try runProc(&loops.store, loops.proc, peak.allocator(), &loops.joins);
    return peak.peak_bytes;
}

test "known tag jump scratch stays proportional to the procedure while it rejects many edges" {
    // Every loop's exit reads the flag its exit edge sets, so each exit
    // edge is checked in full and rejected.
    const small = try testRejectingScratch(16);
    const large = try testRejectingScratch(128);
    // Eight times the procedure needs at most about eight times the scratch,
    // up to the arenas' doubling growth; keeping every rejected edge's
    // scratch until the round ends needs about sixty-four times as much.
    try testing.expect(large <= 16 * small);
}

test "known tag jump threads a flag loop through a short-circuit header join" {
    // Models `while $going and $steps < 10 { match ... { Done => $going = False, ... } }`
    // where short-circuit `and` introduces `cond_join` in the header whose
    // `default` arm directly assigns `cond = tag v0 d0; jump cond_join`.
    var store = LirStore.init(testing.allocator);
    defer store.deinit();
    var joins = body_clone.JoinParamIndex.init(testing.allocator);
    defer joins.deinit();

    const addLocal = struct {
        fn add(s: *LirStore, layout_idx: @import("layout").Idx) Allocator.Error!LocalId {
            return try s.addLocal(.{ .layout_idx = layout_idx });
        }
    }.add;

    const after = joins.freshJoinPoint();
    const header = joins.freshJoinPoint();
    const cond_join = joins.freshJoinPoint();
    const merge = joins.freshJoinPoint();

    const going = try addLocal(&store, .bool);
    const state = try addLocal(&store, .u64);
    const steps = try addLocal(&store, .u64);
    const cond = try addLocal(&store, .bool);

    const after_going = try addLocal(&store, .bool);
    const after_state = try addLocal(&store, .u64);
    const after_steps = try addLocal(&store, .u64);

    const merge_going = try addLocal(&store, .bool);
    const merge_state = try addLocal(&store, .u64);
    const merge_steps = try addLocal(&store, .u64);

    // Loop exit (`after` body reads only `after_steps`).
    const ret = try store.addCFStmt(.{ .ret = .{ .value = after_steps } }, .test_fixture);

    // Merge body forwards back to `header`.
    var forward = try store.addCFStmt(.{ .jump = .{ .target = header } }, .test_fixture);
    for ([_]LocalId{ steps, state, going }, [_]LocalId{ merge_steps, merge_state, merge_going }) |h_param, m_param| {
        const copy = try addLocal(&store, store.getLocal(m_param).layout_idx);
        forward = try store.addCFStmt(.{ .set_local = .{ .target = h_param, .value = copy, .mode = .initialize_join_param, .next = forward } }, .test_fixture);
        forward = try store.addCFStmt(.{ .assign_ref = .{ .target = copy, .op = .local(m_param), .next = forward } }, .test_fixture);
    }

    // `Done` arm: `$going = False` (`tag v0 d0`), `$state` and `$steps` unchanged.
    const false_tag = try addLocal(&store, .bool);
    const same_state = try addLocal(&store, .u64);
    const same_steps = try addLocal(&store, .u64);
    var done_arm = try store.addCFStmt(.{ .jump = .{ .target = merge } }, .test_fixture);
    done_arm = try store.addCFStmt(.{ .set_local = .{ .target = merge_steps, .value = same_steps, .mode = .initialize_join_param, .next = done_arm } }, .test_fixture);
    done_arm = try store.addCFStmt(.{ .set_local = .{ .target = merge_state, .value = same_state, .mode = .initialize_join_param, .next = done_arm } }, .test_fixture);
    done_arm = try store.addCFStmt(.{ .set_local = .{ .target = merge_going, .value = false_tag, .mode = .initialize_join_param, .next = done_arm } }, .test_fixture);
    done_arm = try store.addCFStmt(.{ .assign_ref = .{ .target = same_steps, .op = .local(steps), .next = done_arm } }, .test_fixture);
    done_arm = try store.addCFStmt(.{ .assign_ref = .{ .target = same_state, .op = .local(state), .next = done_arm } }, .test_fixture);
    done_arm = try store.addCFStmt(.{ .assign_tag = .{ .target = false_tag, .variant_index = 0, .discriminant = 0, .payload = null, .next = done_arm } }, .test_fixture);

    // `Next` arm: `$going` unchanged, `$state` & `$steps` replaced.
    const same_going = try addLocal(&store, .bool);
    const next_state = try addLocal(&store, .u64);
    const next_steps = try addLocal(&store, .u64);
    var next_arm = try store.addCFStmt(.{ .jump = .{ .target = merge } }, .test_fixture);
    next_arm = try store.addCFStmt(.{ .set_local = .{ .target = merge_steps, .value = next_steps, .mode = .initialize_join_param, .next = next_arm } }, .test_fixture);
    next_arm = try store.addCFStmt(.{ .set_local = .{ .target = merge_state, .value = next_state, .mode = .initialize_join_param, .next = next_arm } }, .test_fixture);
    next_arm = try store.addCFStmt(.{ .set_local = .{ .target = merge_going, .value = same_going, .mode = .initialize_join_param, .next = next_arm } }, .test_fixture);
    next_arm = try store.addCFStmt(.{ .assign_literal = .{ .target = next_steps, .value = .{ .i64_literal = .{ .value = 1, .layout_idx = .u64 } }, .next = next_arm } }, .test_fixture);
    next_arm = try store.addCFStmt(.{ .assign_literal = .{ .target = next_state, .value = .{ .i64_literal = .{ .value = 2, .layout_idx = .u64 } }, .next = next_arm } }, .test_fixture);
    next_arm = try store.addCFStmt(.{ .assign_ref = .{ .target = same_going, .op = .local(going), .next = next_arm } }, .test_fixture);

    const step_switch = try store.addCFStmt(.{ .switch_stmt = .{
        .cond = state,
        .branches = try store.addCFSwitchBranches(&.{.{ .value = 0, .body = done_arm }}),
        .default_branch = next_arm,
    } }, .test_fixture);
    const merge_join = try store.addCFStmt(.{ .join = .{
        .id = merge,
        .params = try store.addLocalSpan(&.{ merge_going, merge_state, merge_steps }),
        .body = forward,
        .remainder = step_switch,
    } }, .test_fixture);

    // `cond_join` body: `switch cond { case 1: merge_join, default: set after_*; jump after }`.
    var exit_arm = try store.addCFStmt(.{ .jump = .{ .target = after } }, .test_fixture);
    for ([_]LocalId{ after_steps, after_state, after_going }, [_]LocalId{ steps, state, going }) |param, value| {
        exit_arm = try store.addCFStmt(.{ .set_local = .{ .target = param, .value = value, .mode = .initialize_join_param, .next = exit_arm } }, .test_fixture);
    }
    const cond_body = try store.addCFStmt(.{ .switch_stmt = .{
        .cond = cond,
        .branches = try store.addCFSwitchBranches(&.{.{ .value = 1, .body = merge_join }}),
        .default_branch = exit_arm,
    } }, .test_fixture);

    // `cond_join` remainder: `switch going { case 1: lt; set cond := lt; jump cond_join, default: cond = tag v0 d0; jump cond_join }`.
    const limit = try addLocal(&store, .u64);
    const lt_result = try addLocal(&store, .bool);
    const cond_true_arm = try store.addCFStmt(.{ .assign_low_level = .{
        .target = lt_result,
        .op = .num_is_lt,
        .rc_effect = try store.addRcEffect(LIR.LowLevel.num_is_lt.rcEffect()),
        .args = try store.addLocalSpan(&.{ steps, limit }),
        .next = try store.addCFStmt(.{ .set_local = .{
            .target = cond,
            .value = lt_result,
            .mode = .initialize_join_param,
            .next = try store.addCFStmt(.{ .jump = .{ .target = cond_join } }, .test_fixture),
        } }, .test_fixture),
    } }, .test_fixture);
    const cond_false_arm = try store.addCFStmt(.{ .assign_tag = .{
        .target = cond,
        .variant_index = 0,
        .discriminant = 0,
        .payload = null,
        .next = try store.addCFStmt(.{ .jump = .{ .target = cond_join } }, .test_fixture),
    } }, .test_fixture);
    const cond_remainder = try store.addCFStmt(.{ .switch_stmt = .{
        .cond = going,
        .branches = try store.addCFSwitchBranches(&.{.{ .value = 1, .body = cond_true_arm }}),
        .default_branch = cond_false_arm,
    } }, .test_fixture);

    const cond_join_stmt = try store.addCFStmt(.{ .join = .{
        .id = cond_join,
        .params = try store.addLocalSpan(&.{cond}),
        .body = cond_body,
        .remainder = cond_remainder,
    } }, .test_fixture);

    // `header` entry.
    const init_going = try addLocal(&store, .bool);
    const init_state = try addLocal(&store, .u64);
    const init_steps = try addLocal(&store, .u64);
    var entry = try store.addCFStmt(.{ .jump = .{ .target = header } }, .test_fixture);
    entry = try store.addCFStmt(.{ .set_local = .{ .target = steps, .value = init_steps, .mode = .initialize_join_param, .next = entry } }, .test_fixture);
    entry = try store.addCFStmt(.{ .set_local = .{ .target = state, .value = init_state, .mode = .initialize_join_param, .next = entry } }, .test_fixture);
    entry = try store.addCFStmt(.{ .set_local = .{ .target = going, .value = init_going, .mode = .initialize_join_param, .next = entry } }, .test_fixture);
    entry = try store.addCFStmt(.{ .assign_literal = .{ .target = limit, .value = .{ .i64_literal = .{ .value = 10, .layout_idx = .u64 } }, .next = entry } }, .test_fixture);
    entry = try store.addCFStmt(.{ .assign_literal = .{ .target = init_steps, .value = .{ .i64_literal = .{ .value = 0, .layout_idx = .u64 } }, .next = entry } }, .test_fixture);
    entry = try store.addCFStmt(.{ .assign_literal = .{ .target = init_state, .value = .{ .i64_literal = .{ .value = 5, .layout_idx = .u64 } }, .next = entry } }, .test_fixture);
    entry = try store.addCFStmt(.{ .assign_tag = .{ .target = init_going, .variant_index = 1, .discriminant = 1, .payload = null, .next = entry } }, .test_fixture);

    const header_join = try store.addCFStmt(.{ .join = .{
        .id = header,
        .params = try store.addLocalSpan(&.{ going, state, steps }),
        .body = cond_join_stmt,
        .remainder = entry,
    } }, .test_fixture);
    const after_join = try store.addCFStmt(.{ .join = .{
        .id = after,
        .params = try store.addLocalSpan(&.{ after_going, after_state, after_steps }),
        .body = ret,
        .remainder = header_join,
    } }, .test_fixture);

    const proc = try store.addProcSpec(.{
        .name = store.freshSyntheticSymbol(),
        .identity = LIR.ProcIdentity.forTest(0),
        .args = .empty(),
        .body = .some(after_join),
        .ret_layout = .u64,
    }, .none);

    var fixture: FlagLoop = .{
        .store = store,
        .proc = proc,
        .done_arm = done_arm,
        .exit = after,
        .merge = merge,
        .first_fresh_join = joins.next_join_point,
    };
    try fixture.run();
    const edge = fixture.doneEdge();
    try testing.expectEqual(@as(LIR.JoinPointId, @fromBackingInt(@intCast(fixture.first_fresh_join))), edge.target);
    try testing.expect(!edge.writes_params);
}

test "known tag jump rejects an unmatched set_local alongside a directly written parameter" {
    var store = LirStore.init(testing.allocator);
    defer store.deinit();
    var joins = body_clone.JoinParamIndex.init(testing.allocator);
    defer joins.deinit();

    const addLocal = struct {
        fn add(s: *LirStore, layout_idx: @import("layout").Idx) Allocator.Error!LocalId {
            return try s.addLocal(.{ .layout_idx = layout_idx });
        }
    }.add;

    const exit = joins.freshJoinPoint();
    const merge = joins.freshJoinPoint();
    const unused = try addLocal(&store, .bool);
    const param = try addLocal(&store, .bool);
    const result = try addLocal(&store, .u64);
    const ret = try store.addCFStmt(.{ .ret = .{ .value = result } }, .test_fixture);

    // `merge` takes `[param]`; `merge.body` switches on `param` and exits on `0`.
    const exit_jump = try store.addCFStmt(.{ .jump = .{ .target = exit } }, .test_fixture);
    const stay = try store.addCFStmt(.{ .ret = .{ .value = result } }, .test_fixture);
    const merge_body = try store.addCFStmt(.{ .switch_stmt = .{
        .cond = param,
        .branches = try store.addCFSwitchBranches(&.{.{ .value = 0, .body = exit_jump }}),
        .default_branch = stay,
    } }, .test_fixture);

    // Edge writes `unused` via `set_local` (not in `merge.params`) and `param` directly via `assign_tag`.
    const src_val = try addLocal(&store, .bool);
    var edge = try store.addCFStmt(.{ .jump = .{ .target = merge } }, .test_fixture);
    edge = try store.addCFStmt(.{ .assign_tag = .{ .target = param, .variant_index = 0, .discriminant = 0, .payload = null, .next = edge } }, .test_fixture);
    edge = try store.addCFStmt(.{ .set_local = .{ .target = unused, .value = src_val, .mode = .initialize_join_param, .next = edge } }, .test_fixture);
    edge = try store.addCFStmt(.{ .assign_tag = .{ .target = src_val, .variant_index = 1, .discriminant = 1, .payload = null, .next = edge } }, .test_fixture);

    const merge_join = try store.addCFStmt(.{ .join = .{
        .id = merge,
        .params = try store.addLocalSpan(&.{param}),
        .body = merge_body,
        .remainder = edge,
    } }, .test_fixture);
    const exit_join = try store.addCFStmt(.{ .join = .{
        .id = exit,
        .params = .empty(),
        .body = ret,
        .remainder = merge_join,
    } }, .test_fixture);
    const proc = try store.addProcSpec(.{
        .name = store.freshSyntheticSymbol(),
        .identity = LIR.ProcIdentity.forTest(0),
        .args = .empty(),
        .body = .some(exit_join),
        .ret_layout = .u64,
    }, .none);

    var fixture: FlagLoop = .{
        .store = store,
        .proc = proc,
        .done_arm = edge,
        .exit = exit,
        .merge = merge,
        .first_fresh_join = joins.next_join_point,
    };
    try fixture.run();
    const after = fixture.doneEdge();
    try testing.expectEqual(fixture.merge, after.target);
    try testing.expect(after.writes_params);
}

test "known tag jump lets a later direct assign_tag overwrite an earlier set_local" {
    var store = LirStore.init(testing.allocator);
    defer store.deinit();
    var joins = body_clone.JoinParamIndex.init(testing.allocator);
    defer joins.deinit();

    const addLocal = struct {
        fn add(s: *LirStore, layout_idx: @import("layout").Idx) Allocator.Error!LocalId {
            return try s.addLocal(.{ .layout_idx = layout_idx });
        }
    }.add;

    const exit_false = joins.freshJoinPoint();
    const exit_true = joins.freshJoinPoint();
    const merge = joins.freshJoinPoint();
    const param = try addLocal(&store, .bool);
    const ret_val_false = try addLocal(&store, .u64);
    const ret_val_true = try addLocal(&store, .u64);

    const merge_body = try store.addCFStmt(.{ .switch_stmt = .{
        .cond = param,
        .branches = try store.addCFSwitchBranches(&.{.{ .value = 0, .body = try store.addCFStmt(.{ .jump = .{ .target = exit_false } }, .test_fixture) }}),
        .default_branch = try store.addCFStmt(.{ .jump = .{ .target = exit_true } }, .test_fixture),
    } }, .test_fixture);

    // Edge first sets `param := True (1)` via `set_local`, then overwrites `param = False (0)` via `assign_tag`.
    const true_val = try addLocal(&store, .bool);
    var edge = try store.addCFStmt(.{ .jump = .{ .target = merge } }, .test_fixture);
    edge = try store.addCFStmt(.{ .assign_tag = .{ .target = param, .variant_index = 0, .discriminant = 0, .payload = null, .next = edge } }, .test_fixture);
    edge = try store.addCFStmt(.{ .set_local = .{ .target = param, .value = true_val, .mode = .initialize_join_param, .next = edge } }, .test_fixture);
    edge = try store.addCFStmt(.{ .assign_tag = .{ .target = true_val, .variant_index = 1, .discriminant = 1, .payload = null, .next = edge } }, .test_fixture);

    const merge_join = try store.addCFStmt(.{ .join = .{
        .id = merge,
        .params = try store.addLocalSpan(&.{param}),
        .body = merge_body,
        .remainder = edge,
    } }, .test_fixture);
    const exit_true_join = try store.addCFStmt(.{ .join = .{
        .id = exit_true,
        .params = .empty(),
        .body = try store.addCFStmt(.{ .ret = .{ .value = ret_val_true } }, .test_fixture),
        .remainder = merge_join,
    } }, .test_fixture);
    const exit_false_join = try store.addCFStmt(.{ .join = .{
        .id = exit_false,
        .params = .empty(),
        .body = try store.addCFStmt(.{ .ret = .{ .value = ret_val_false } }, .test_fixture),
        .remainder = exit_true_join,
    } }, .test_fixture);
    const proc = try store.addProcSpec(.{
        .name = store.freshSyntheticSymbol(),
        .identity = LIR.ProcIdentity.forTest(0),
        .args = .empty(),
        .body = .some(exit_false_join),
        .ret_layout = .u64,
    }, .none);

    var fixture: FlagLoop = .{
        .store = store,
        .proc = proc,
        .done_arm = edge,
        .exit = exit_false,
        .merge = merge,
        .first_fresh_join = joins.next_join_point,
    };
    try fixture.run();
    const after = fixture.doneEdge();
    try testing.expectEqual(exit_false, after.target);
    try testing.expect(!after.writes_params);
}

fn testNestedSwitchWork(depth: usize) ResourceError!WorkStats {
    var store = LirStore.init(testing.allocator);
    defer store.deinit();
    var joins = body_clone.JoinParamIndex.init(testing.allocator);
    defer joins.deinit();

    const merge = joins.freshJoinPoint();
    const header = joins.freshJoinPoint();
    const param = try store.addLocal(.{ .layout_idx = .bool });
    const h_param = try store.addLocal(.{ .layout_idx = .bool });
    const cond = try store.addLocal(.{ .layout_idx = .u64 });
    const flag = try store.addLocal(.{ .layout_idx = .bool });

    // Build `depth` nested non-matching switches inside header; each switch
    // forces `reachableOutside(edge_start, switch_stmt)` during `candidateAt`.
    const true_val = try store.addLocal(.{ .layout_idx = .bool });
    var body = try store.addCFStmt(.{ .ret = .{ .value = h_param } }, .test_fixture);
    for (0..depth) |_| {
        const alt = try store.addCFStmt(.{ .ret = .{ .value = h_param } }, .test_fixture);
        body = try store.addCFStmt(.{ .switch_stmt = .{
            .cond = cond,
            .branches = try store.addCFSwitchBranches(&.{.{ .value = 0, .body = body }}),
            .default_branch = alt,
        } }, .test_fixture);
    }
    const header_switch = try store.addCFStmt(.{ .switch_stmt = .{
        .cond = h_param,
        .branches = try store.addCFSwitchBranches(&.{.{ .value = 0, .body = body }}),
        .default_branch = try store.addCFStmt(.{ .ret = .{ .value = h_param } }, .test_fixture),
    } }, .test_fixture);

    var forward = try store.addCFStmt(.{ .jump = .{ .target = header } }, .test_fixture);
    forward = try store.addCFStmt(.{ .set_local = .{ .target = h_param, .value = param, .mode = .initialize_join_param, .next = forward } }, .test_fixture);

    var edge = try store.addCFStmt(.{ .jump = .{ .target = merge } }, .test_fixture);
    edge = try store.addCFStmt(.{ .set_local = .{ .target = param, .value = flag, .mode = .initialize_join_param, .next = edge } }, .test_fixture);
    edge = try store.addCFStmt(.{ .assign_tag = .{ .target = flag, .variant_index = 0, .discriminant = 0, .payload = null, .next = edge } }, .test_fixture);
    edge = try store.addCFStmt(.{ .assign_literal = .{ .target = cond, .value = .{ .i64_literal = .{ .value = 0, .layout_idx = .u64 } }, .next = edge } }, .test_fixture);

    const merge_join = try store.addCFStmt(.{ .join = .{
        .id = merge,
        .params = try store.addLocalSpan(&.{param}),
        .body = forward,
        .remainder = edge,
    } }, .test_fixture);
    const header_join = try store.addCFStmt(.{ .join = .{
        .id = header,
        .params = try store.addLocalSpan(&.{h_param}),
        .body = header_switch,
        .remainder = merge_join,
    } }, .test_fixture);
    // Nest `depth` switches above `header_join` too so `edge_start` sits at
    // O(depth) distance from `root` while each nested switch inside `header`
    // queries `reachableOutside(edge_start, switch_stmt)`.
    var outer_chain = header_join;
    for (0..depth) |_| {
        const outer_alt = try store.addCFStmt(.{ .ret = .{ .value = true_val } }, .test_fixture);
        outer_chain = try store.addCFStmt(.{ .switch_stmt = .{
            .cond = cond,
            .branches = try store.addCFSwitchBranches(&.{.{ .value = 0, .body = outer_chain }}),
            .default_branch = outer_alt,
        } }, .test_fixture);
    }
    const outer_switch = try store.addCFStmt(.{ .switch_stmt = .{
        .cond = true_val,
        .branches = try store.addCFSwitchBranches(&.{.{ .value = 0, .body = outer_chain }}),
        .default_branch = try store.addCFStmt(.{ .ret = .{ .value = true_val } }, .test_fixture),
    } }, .test_fixture);
    const root = try store.addCFStmt(.{ .assign_tag = .{ .target = true_val, .variant_index = 1, .discriminant = 1, .payload = null, .next = outer_switch } }, .test_fixture);

    const proc = try store.addProcSpec(.{
        .name = store.freshSyntheticSymbol(),
        .identity = LIR.ProcIdentity.forTest(0),
        .args = .empty(),
        .body = .some(root),
        .ret_layout = .bool,
    }, .none);
    try joins.record(&store, store.getCFStmtImmediate(merge_join).join);
    try joins.record(&store, store.getCFStmtImmediate(header_join).join);

    var stats: WorkStats = .{};
    try runProcWithStats(&store, proc, testing.allocator, &joins, &stats);
    return stats;
}

test "known tag jump scope dominance scales linearly across deep nested switches" {
    const small = try testNestedSwitchWork(32);
    const large = try testNestedSwitchWork(128);
    try testing.expectEqual(@as(usize, 1), small.rounds);
    try testing.expectEqual(@as(usize, 1), large.rounds);
    // 4x the nested switch depth scales statement visits linearly rather
    // than quadratically via repeated ancestor walks in `reachableOutside`.
    try testing.expect(large.statement_visits <= small.statement_visits * 6);
}

test "known tag jump reachableOutside agrees with predecessor walk across outlined arms and shared CFG nodes" {
    var arena = std.heap.ArenaAllocator.init(testing.allocator);
    defer arena.deinit();

    var store = LirStore.init(testing.allocator);
    defer store.deinit();
    var joins = body_clone.JoinParamIndex.init(testing.allocator);
    defer joins.deinit();

    // Case 1: tree CFG (`shared.count() == 0`) with an outlined remainder scope.
    {
        const cond = try store.addLocal(.{ .layout_idx = .bool });
        const ret_arm = try store.addCFStmt(.{ .ret = .{ .value = cond } }, .test_fixture);
        const ret_alt = try store.addCFStmt(.{ .ret = .{ .value = cond } }, .test_fixture);
        const extra_branch = try store.addCFStmt(.{ .ret = .{ .value = cond } }, .test_fixture);
        const outer = try store.addCFStmt(.{ .switch_stmt = .{
            .cond = cond,
            .branches = try store.addCFSwitchBranches(&.{.{ .value = 0, .body = ret_arm }}),
            .default_branch = ret_alt,
        } }, .test_fixture);
        const root_switch = try store.addCFStmt(.{ .switch_stmt = .{
            .cond = cond,
            .branches = try store.addCFSwitchBranches(&.{.{ .value = 0, .body = outer }}),
            .default_branch = extra_branch,
        } }, .test_fixture);

        var stats: WorkStats = .{};
        var analysis = try Analysis.init(&store, root_switch, arena.allocator(), &stats);
        try analysis.indexScopes();
        try testing.expectEqual(@as(usize, 0), analysis.shared.count());
        _ = try analysis.outlineArm(outer, ret_arm, &joins);
        const outlined = store.getCFStmtImmediate(outer).join.remainder;
        for ([_]CFStmtId{ root_switch, outer, outlined, ret_arm, ret_alt, extra_branch }) |stmt| {
            for ([_]CFStmtId{ root_switch, outer, outlined, ret_arm, ret_alt, extra_branch }) |scope| {
                try testing.expectEqual(
                    try analysis.reachableOutsideWalk(stmt, scope),
                    try analysis.reachableOutside(stmt, scope),
                );
            }
        }
    }

    // Case 2: shared CFG node (`shared.count() > 0`) updated by `outlineArm`.
    {
        const cond = try store.addLocal(.{ .layout_idx = .bool });
        const ret_arm = try store.addCFStmt(.{ .ret = .{ .value = cond } }, .test_fixture);
        const shared_ret = try store.addCFStmt(.{ .ret = .{ .value = cond } }, .test_fixture);
        const outer = try store.addCFStmt(.{ .switch_stmt = .{
            .cond = cond,
            .branches = try store.addCFSwitchBranches(&.{.{ .value = 0, .body = ret_arm }}),
            .default_branch = shared_ret,
        } }, .test_fixture);
        const root_switch = try store.addCFStmt(.{ .switch_stmt = .{
            .cond = cond,
            .branches = try store.addCFSwitchBranches(&.{.{ .value = 0, .body = outer }}),
            .default_branch = shared_ret,
        } }, .test_fixture);

        var stats: WorkStats = .{};
        var analysis = try Analysis.init(&store, root_switch, arena.allocator(), &stats);
        try analysis.indexScopes();
        try testing.expect(analysis.shared.count() > 0);
        _ = try analysis.outlineArm(outer, ret_arm, &joins);
        const outlined = store.getCFStmtImmediate(outer).join.remainder;
        for ([_]CFStmtId{ root_switch, outer, outlined, ret_arm, shared_ret }) |stmt| {
            for ([_]CFStmtId{ root_switch, outer, outlined, ret_arm, shared_ret }) |scope| {
                try testing.expectEqual(
                    try analysis.reachableOutsideWalk(stmt, scope),
                    try analysis.reachableOutside(stmt, scope),
                );
            }
        }
    }
}
