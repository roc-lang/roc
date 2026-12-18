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

/// Rewrite every eligible edge of one procedure. Layouts are not consulted:
/// only statement structure and explicit tag discriminants decide, where a
/// literal with the `bool` layout is a payload-free tag whose discriminant is
/// its value.
pub fn runProc(store: *LirStore, proc: LIR.LirProcSpecId, allocator: Allocator, joins: *body_clone.JoinParamIndex) ResourceError!void {
    var stats: WorkStats = .{};
    try runProcWithStats(store, proc, allocator, joins, &stats);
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
    // nothing. Each rewrite deletes at least one join-parameter write, so the
    // rounds end.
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
        for (analysis.jumps.items) |jump| {
            _ = scratch.reset(.retain_capacity);
            analysis.scratch = scratch.allocator();
            const candidate = try analysis.candidateAt(jump) orelse continue;
            try analysis.apply(candidate, joins);
            rewrote = true;
        }
        if (!rewrote) return;
    }
}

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
    /// Discriminants of payload-free tags bound exactly once.
    tag_defs: collections.DenseMap(LocalId, u32),
    reads: body_clone.ReadCounts,
    /// Every jump to a join with parameters, in walk order: the edges a
    /// round tries to thread.
    jumps: std.ArrayList(CFStmtId),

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
            .tag_defs = collections.DenseMap(LocalId, u32).init(allocator),
            .reads = .{ .counts = collections.DenseMap(LocalId, u32).init(allocator) },
            .jumps = .empty,
        };
        var defs: body_clone.ReadCounts = .{ .counts = collections.DenseMap(LocalId, u32).init(allocator) };
        // Payload-free tags, kept once the walk has counted every
        // definition of their targets.
        var tags = std.ArrayList(struct { target: LocalId, discriminant: u32 }).empty;
        var successors = std.ArrayList(CFStmtId).empty;
        var walk = try body_clone.ReachableStmts.initWithAllocator(store, body, allocator);
        while (try walk.next()) |stmt_id| {
            stats.statement_visits += 1;
            const stmt = store.getCFStmtImmediate(stmt_id);
            try body_clone.addStmtReads(store, &self.reads, stmt.*);
            try body_clone.addStmtDefs(store, &defs, stmt.*);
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
            }
        }
        for (tags.items) |tag| {
            if (defs.get(tag.target) == 1) try self.tag_defs.put(tag.target, tag.discriminant);
        }
        return self;
    }

    /// The edge ending at `jump_id`, when threading it is exact.
    fn candidateAt(self: *Analysis, jump_id: CFStmtId) ResourceError!?Candidate {
        const chain = try self.edgeChain(jump_id);
        const first_target = self.store.getCFStmtImmediate(jump_id).jump.target;

        // The values the edge passes to its target join's parameters.
        var env = Env.init(self.scratch);
        var pending = Env.init(self.scratch);
        for (chain[0 .. chain.len - 1]) |stmt_id| {
            const stmt = self.store.getCFStmt(stmt_id);
            if (stmt == .set_local) {
                try pending.put(stmt.set_local.target, self.resolve(&env, stmt.set_local.value));
            } else {
                try env.put(edgeTarget(stmt).?, try self.edgeValue(&env, stmt));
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
            if (params.len == 0 or pending.count() != params.len) return null;
            env.clearRetainingCapacity();
            for (0..params.len) |index| {
                const param = GuardedList.at(params, index);
                const value = pending.get(param) orelse return null;
                try env.put(param, value);
                const unchanged = value == .local and value.local == param;
                if (!unchanged) try changed.put(param, {});
            }
            pending.clearRetainingCapacity();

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
                    try skipped.put(assign.target, {});
                    cursor = assign.next;
                } else if (stmt.* == .assign_literal) {
                    try env.put(stmt.assign_literal.target, if (boolLiteralDiscriminant(self.store, stmt.assign_literal.value)) |discriminant|
                        .{ .tag = discriminant }
                    else
                        .opaque_value);
                    try skipped.put(stmt.assign_literal.target, {});
                    cursor = stmt.assign_literal.next;
                } else if (stmt.* == .assign_low_level and stmt.assign_low_level.op == .bool_not) {
                    const assign = stmt.assign_low_level;
                    const args = self.store.getLocalSpan(assign.args);
                    if (args.len != 1) return null;
                    try env.put(assign.target, switch (self.resolve(&env, GuardedList.at(args, 0))) {
                        .tag => |discriminant| switch (discriminant) {
                            0 => .{ .tag = 1 },
                            1 => .{ .tag = 0 },
                            else => return null,
                        },
                        .discriminant, .fields, .local, .opaque_value => .opaque_value,
                    });
                    try skipped.put(assign.target, {});
                    cursor = assign.next;
                } else if (stmt.* == .assign_struct) {
                    const assign = stmt.assign_struct;
                    try env.put(assign.target, .{ .fields = try self.resolveSpan(&env, assign.fields) });
                    try skipped.put(assign.target, {});
                    cursor = assign.next;
                } else if (stmt.* == .join) {
                    cursor = stmt.join.remainder;
                } else if (stmt.* == .set_local) {
                    const set = stmt.set_local;
                    if (set.mode != .initialize_join_param) return null;
                    try pending.put(set.target, self.resolve(&env, set.value));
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
                    if (arm_stmt.* == .jump) break .{ .exit = .{ .join = arm_stmt.jump.target } };
                    if (self.shared.contains(arm)) return null;
                    break .{ .exit = .{ .arm = .{ .switch_stmt = cursor, .arm = arm } } };
                } else {
                    return null;
                }
            };
            switch (step) {
                .forward => |next_target| target = next_target,
                .exit => |exit_target| break exit_target,
            }
        };

        switch (exit) {
            .join => |exit_id| {
                if (exit_id == first_target) return null;
                const exit_stmt = self.joins.get(exit_id) orelse return null;
                const exit_join = self.store.getCFStmtImmediate(exit_stmt).join;
                if (!plainJoin(self.store, exit_join) or exit_join.params.len != 0) return null;
                if (try self.reachableOutside(chain[0], exit_stmt)) return null;
                if (try self.exitObserves(exit_join.body, &changed, &skipped)) return null;
            },
            .arm => |arm| {
                if (try self.reachableOutside(chain[0], arm.switch_stmt)) return null;
                if (try self.exitObserves(arm.arm, &changed, &skipped)) return null;
            },
        }
        return .{ .chain = chain, .exit = exit };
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
        const branches = self.store.getCFSwitchBranches(switch_stmt.branches);
        for (0..branches.len) |index| {
            const branch = GuardedList.at(branches, index);
            if (branch.value == discriminant) return branch.body;
        }
        return switch_stmt.default_branch;
    }

    /// Whether `stmt` is reachable from the procedure body without entering
    /// the declaration `scope`. When it is not, `scope` lexically encloses
    /// every occurrence of `stmt`, so a jump there may target it.
    fn reachableOutside(self: *Analysis, stmt: CFStmtId, scope: CFStmtId) ResourceError!bool {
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
            const alias = try local(&store, .bool);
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
                const false_first = try local(&store, .bool);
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
                const false_default = try local(&store, .bool);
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
