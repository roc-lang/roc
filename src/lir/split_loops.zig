//! Give a loop one copy of its body per state its jumps already name.
//!
//! A loop that carries a tag in a parameter tests that tag on every pass,
//! even when every jump back to the loop writes a literal tag into it. A
//! first-pass flag, a hand-written state machine and an iterator with several
//! phases all have this shape. The outcome of the test is explicit in the LIR
//! on each such jump, so the loop is copied once per distinct state the jumps
//! name, the tests on that state are decided inside each copy, and each jump
//! goes to the copy for the state it writes.
//!
//! The state often reaches the loop's head through other joins: the code a
//! loop runs for each item is usually a join several arms jump to, which
//! takes the next state as a parameter and passes it on. Those joins are
//! copied per state too, for exactly the parameters that carry it.
//!
//! The rewrite is exact and predicts nothing. A state is the discriminants
//! the jumps write, or unknown where a jump writes a computed value; the copy
//! for an unknown discriminant keeps the test. A jump entering the loop with a
//! computed tag tests it once, before the first pass, and goes to the copy for
//! what it finds, when the loop's own jumps account for every tag it can find.
//! Copies are made only for the states a jump reaches, found by following the
//! procedure's own control flow from the loop's entries. LIR joins are lexically scoped, so
//! states whose copies would jump to each other with no nesting that expresses
//! it share one copy, which keeps the tests that tell them apart. A loop is
//! left as it is when its copies would exceed `max_copies`, or add more
//! statements than `max_added_stmts` in all or `max_added_stmts_per_copy`
//! each.

const std = @import("std");
const core = @import("lir_core");
const base = @import("base");
const body_clone = @import("body_clone.zig");
const collections = @import("collections");
const layout = @import("layout");
const KnownTagJump = @import("known_tag_jump.zig");

const LIR = core.LIR;
const LirStore = core.LirStore;
const GuardedList = LirStore.GuardedList;
const Allocator = std.mem.Allocator;
const LocalId = LIR.LocalId;
const CFStmtId = LIR.CFStmtId;
const JoinPointId = LIR.JoinPointId;
const Join = @FieldType(LIR.CFStmt, "join");

/// Allocation failures produced while splitting loops.
pub const ResourceError = Allocator.Error;

/// The most copies one loop and the joins inside it are split into.
pub const max_copies: usize = 64;

/// The most statements splitting one loop adds to its procedure.
pub const max_added_stmts: usize = 1024;

/// The most statements splitting one loop adds for each copy of the loop. A
/// copy adds about what one of its passes runs, and saves that pass a few
/// tests, which are a negligible part of a pass longer than this.
pub const max_added_stmts_per_copy: usize = 128;

/// What splitting one procedure remembers between its rounds.
pub const Progress = struct {
    /// The copies made so far. Every test a copy's state decides is already
    /// decided in it, so a copy is never split again.
    copies: collections.DenseMap(JoinPointId, void),
    /// Loops whose exits are already moved out of their bodies.
    shared_exits: collections.DenseMap(JoinPointId, void),

    /// Nothing split yet.
    pub fn init(allocator: Allocator) Progress {
        return .{
            .copies = collections.DenseMap(JoinPointId, void).init(allocator),
            .shared_exits = collections.DenseMap(JoinPointId, void).init(allocator),
        };
    }

    /// Release what the rounds recorded.
    pub fn deinit(self: *Progress) void {
        self.copies.deinit();
        self.shared_exits.deinit();
    }
};

/// Split every loop of the procedure worth splitting that `analysis` still
/// describes once the ones before it are split, which is every one that
/// neither lies in another of them nor is entered from one. Returns whether
/// the procedure changed, which leaves `analysis` stale and may leave more
/// loops to split. `analysis` must describe the procedure as it stands, with
/// its scopes indexed.
pub fn splitRound(
    analysis: *const KnownTagJump.Analysis,
    layouts: *const layout.Store,
    proc: LIR.LirProcSpecId,
    allocator: Allocator,
    joins: *body_clone.JoinParamIndex,
    scratch: *body_clone.AnalysisScratch,
    progress: *Progress,
) ResourceError!bool {
    if (!analysis.store.getProcSpecImmediate(proc).shapes.merged(analysis.store.shapes).loop) return false;
    var arena = collections.SingleThreadArena.init(allocator);
    defer arena.deinit();
    var plan = try Plan.init(analysis, layouts, arena.allocator()) orelse return false;
    var changed = std.ArrayList(Scope).empty;
    // An enclosing loop comes before the loops in its body.
    for (try plan.loops()) |loop| {
        if (progress.copies.contains(loop.id)) continue;
        if (changed.items.len != 0 and changed.items[changed.items.len - 1].holds(loop.scope)) continue;
        var test_entries = true;
        while (try plan.placedRegion(loop, changed.items, test_entries)) |placed| {
            var region = placed;
            if (region.exit_reached_twice and !progress.shared_exits.contains(loop.id)) {
                try progress.shared_exits.put(loop.id, {});
                if (try shareExits(analysis.store, analysis.body, proc, loop.stmt, allocator, joins, scratch)) {
                    try changed.append(plan.arena, loop.scope);
                    break;
                }
            }
            if (!region.withinBudget()) {
                if (region.tested.items.len == 0) break;
                test_entries = false;
                continue;
            }
            try region.rewrite(proc, joins);
            for (region.copies.items) |copy| try progress.copies.put(copy.join_id, {});
            try changed.append(plan.arena, loop.scope);
            break;
        }
    }
    return changed.items.len != 0;
}

/// Move the statements the loop at `join_stmt` runs only after it has exited
/// out of its body, so its copies continue into the same statements.
fn shareExits(
    store: *LirStore,
    proc_body: CFStmtId,
    proc: LIR.LirProcSpecId,
    join_stmt: CFStmtId,
    allocator: Allocator,
    joins: *body_clone.JoinParamIndex,
    scratch: *body_clone.AnalysisScratch,
) ResourceError!bool {
    var exits = std.ArrayList(body_clone.LoopExit).empty;
    defer exits.deinit(allocator);
    var new_locals = std.ArrayList(LocalId).empty;
    defer new_locals.deinit(allocator);
    const join = store.getCFStmt(join_stmt).join;
    var origin = store.stmtOrigin(join_stmt);
    try body_clone.shareLoopExits(store, join, proc_body, &joins.next_join_point, scratch, allocator, &exits, &new_locals, .split_loops);
    if (exits.items.len == 0) return false;
    const loop_stmt = try store.addCFStmt(.{ .join = join }, origin);
    origin.kind = .split_loops;
    const outermost = exits.items[exits.items.len - 1];
    const inner = try body_clone.declareLoopExits(store, exits.items[0 .. exits.items.len - 1], loop_stmt, origin);
    try store.replaceCFStmt(join_stmt, .{ .join = .{
        .id = outermost.id,
        .params = outermost.params,
        .body = outermost.body,
        .remainder = inner,
    } }, origin);
    try body_clone.addFrameLocals(store, proc, new_locals.items, allocator);
    return true;
}

/// A join parameter, by its join and position.
const ParamRef = struct { join: JoinPointId, index: u32 };

/// The value a jump writes into a parameter.
const Written = union(enum) {
    /// A tag with this discriminant.
    known: u32,
    /// What this parameter holds, through a Bool negation when `negated`.
    param: struct { local: LocalId, negated: bool },
    /// A value the LIR computes.
    computed,
};

/// One jump to a join with parameters.
const Edge = struct {
    jump: CFStmtId,
    /// The statement writing each parameter, in parameter order, or null for
    /// one that a jump back to a loop leaves as it is.
    writes: []const ?CFStmtId,
    values: []Written,
};

/// The part of the procedure reached only through one statement, as an
/// interval of the analysis's dominator tree.
const Scope = struct {
    first: u32,
    last: u32,

    fn of(analysis: *const KnownTagJump.Analysis, stmt: CFStmtId) Scope {
        const index = analysis.rpo_index.get(stmt).?;
        return .{ .first = analysis.dom_tin[index], .last = analysis.dom_tout[index] };
    }

    fn holds(self: Scope, inner: Scope) bool {
        return self.first <= inner.first and inner.last <= self.last;
    }
};

const Loop = struct {
    id: JoinPointId,
    stmt: CFStmtId,
    /// What the loop's `join` statement encloses, and what its body does.
    scope: Scope,
    body: Scope,
};

/// A switch deciding on what a join parameter holds.
const Test = struct { at: u32, param: LocalId };

/// The jumps, parameters and tests of the procedure the analysis describes.
const Plan = struct {
    analysis: *const KnownTagJump.Analysis,
    layouts: *const layout.Store,
    store: *LirStore,
    arena: Allocator,
    param_of: collections.DenseMap(LocalId, ParamRef),
    /// The jumps to each join with parameters, in walk order.
    jumps_to: collections.DenseMap(JoinPointId, std.ArrayList(CFStmtId)),
    /// The jumps to each join whose parameters were asked about, or none for
    /// a join some jump to which does not have the shape a copy needs
    /// (`edgeAt`).
    edges: collections.DenseMap(JoinPointId, []const Edge),
    /// The joins whose edges name every tag their writes agree on.
    settled: collections.DenseMap(JoinPointId, void),
    /// The answers `agreedTag` has given.
    agreed: collections.DenseMap(LocalId, ?u32),
    /// The tests, in the dominator tree's order, so those one scope holds
    /// are consecutive.
    tests: []const Test,

    /// Null when no switch decides on a join parameter.
    fn init(analysis: *const KnownTagJump.Analysis, layouts: *const layout.Store, arena: Allocator) ResourceError!?Plan {
        var self: Plan = .{
            .analysis = analysis,
            .layouts = layouts,
            .store = analysis.store,
            .arena = arena,
            .param_of = collections.DenseMap(LocalId, ParamRef).init(arena),
            .jumps_to = collections.DenseMap(JoinPointId, std.ArrayList(CFStmtId)).init(arena),
            .edges = collections.DenseMap(JoinPointId, []const Edge).init(arena),
            .settled = collections.DenseMap(JoinPointId, void).init(arena),
            .agreed = collections.DenseMap(LocalId, ?u32).init(arena),
            .tests = &.{},
        };
        for (analysis.jumps.items) |jump| {
            const id = self.store.getCFStmtImmediate(jump).jump.target;
            const jumps = try self.jumps_to.getOrPut(id);
            if (jumps.found_existing) {
                try jumps.value_ptr.append(arena, jump);
                continue;
            }
            jumps.value_ptr.* = .empty;
            try jumps.value_ptr.append(arena, jump);
            const params = self.store.getLocalSpan(self.joinOf(id).params);
            for (0..params.len) |index| {
                try self.param_of.put(GuardedList.at(params, index), .{ .join = id, .index = @intCast(index) });
            }
        }
        var tests = std.ArrayList(Test).empty;
        for (analysis.switches.items) |switch_id| {
            switch (self.trace(self.store.getCFStmtImmediate(switch_id).switch_stmt.cond)) {
                .param => |param| if (self.param_of.contains(param.local)) {
                    try tests.append(arena, .{ .at = Scope.of(analysis, switch_id).first, .param = param.local });
                },
                .known, .computed => {},
            }
        }
        if (tests.items.len == 0) return null;
        std.mem.sort(Test, tests.items, {}, struct {
            fn before(_: void, a: Test, b: Test) bool {
                return a.at < b.at;
            }
        }.before);
        self.tests = tests.items;
        return self;
    }

    /// Every loop with parameters whose body holds a test, an enclosing loop
    /// before the loops in its body.
    fn loops(self: *Plan) ResourceError![]const Loop {
        var found = std.ArrayList(Loop).empty;
        var targets = self.jumps_to.constIterator();
        while (targets.next()) |entry| {
            const id = entry.key_ptr.*;
            const stmt = self.analysis.joins.get(id).?;
            const body = Scope.of(self.analysis, self.joinOf(id).body);
            if (self.testsIn(body).len == 0) continue;
            for (entry.value_ptr.items) |jump| {
                if (!body.holds(Scope.of(self.analysis, jump))) continue;
                try found.append(self.arena, .{ .id = id, .stmt = stmt, .scope = Scope.of(self.analysis, stmt), .body = body });
                break;
            }
        }
        std.mem.sort(Loop, found.items, {}, struct {
            fn before(_: void, a: Loop, b: Loop) bool {
                return a.scope.first < b.scope.first;
            }
        }.before);
        return found.items;
    }

    fn testsIn(self: *const Plan, scope: Scope) []const Test {
        const after = struct {
            fn order(at: u32, item: Test) std.math.Order {
                return std.math.order(at, item.at);
            }
        }.order;
        const first = std.sort.lowerBound(Test, self.tests, scope.first, after);
        const end = std.sort.upperBound(Test, self.tests, scope.last, after);
        return self.tests[first..end];
    }

    /// The parameters that carry the loop's state: those of the loop and of
    /// the joins in its body whose value a test in the body decides on,
    /// directly or by being written into another of them, and into which some
    /// jump in the body writes a tag it names, directly or by writing another
    /// of them. Null when none of the loop's own parameters is one.
    fn stateOf(self: *Plan, loop: Loop) ResourceError!?[]const LocalId {
        var tested = std.ArrayList(LocalId).empty;
        // The tested parameters each parameter is written into.
        var feeds = collections.DenseMap(LocalId, std.ArrayList(LocalId)).init(self.arena);
        for (self.testsIn(loop.body)) |found| try self.noteTested(loop, found.param, &tested, &feeds);
        var named = collections.DenseMap(LocalId, void).init(self.arena);
        var work = std.ArrayList(LocalId).empty;
        var next: usize = 0;
        while (next < tested.items.len) : (next += 1) {
            const local = tested.items[next];
            const param = self.param_of.get(local).?;
            for (try self.edgesOf(param.join)) |edge| {
                if (!loop.body.holds(Scope.of(self.analysis, edge.jump))) continue;
                switch (edge.values[param.index]) {
                    .known => if (!(try named.getOrPut(local)).found_existing) try work.append(self.arena, local),
                    .param => |source| if (source.local != local and self.param_of.contains(source.local)) {
                        try self.noteTested(loop, source.local, &tested, &feeds);
                        if (feeds.getPtr(source.local)) |fed| try fed.append(self.arena, local);
                    },
                    .computed => {},
                }
            }
        }
        while (work.pop()) |local| {
            for (feeds.get(local).?.items) |fed| {
                if (!(try named.getOrPut(fed)).found_existing) try work.append(self.arena, fed);
            }
        }
        var state = std.ArrayList(LocalId).empty;
        var loop_carries = false;
        for (tested.items) |local| {
            if (!named.contains(local)) continue;
            try state.append(self.arena, local);
            if (self.param_of.get(local).?.join == loop.id) loop_carries = true;
        }
        return if (loop_carries) state.items else null;
    }

    /// The loop's copies, each with its place, or null when it is not split.
    /// When copies jump to each other in a way no nesting expresses, the
    /// parameters that tell those copies apart stop being part of the state,
    /// so the copies become one that keeps the tests on them, and the loop is
    /// still split by the rest. With `test_entries`, a jump entering the loop
    /// tests the tags it computes (`Region.arrive`), except those whose tests
    /// send it to copies that jump to each other that way.
    fn placedRegion(self: *Plan, loop: Loop, changed: []const Scope, test_entries: bool) ResourceError!?Region {
        var state = try self.stateOf(loop) orelse return null;
        var testing_entries = test_entries;
        var left_to_passes = collections.DenseMap(LocalId, void).init(self.arena);
        while (true) {
            var region = try Region.init(self, loop, state) orelse return null;
            if (region.enteredFrom(changed)) return null;
            switch (try region.explore(if (testing_entries) &left_to_passes else null)) {
                .rejected => {
                    if (region.tested.items.len == 0) return null;
                    testing_entries = false;
                    continue;
                },
                .accepted => {},
            }
            const tangled = try region.placeCopies() orelse {
                return if (try region.assignHomes()) region else null;
            };
            var tests_fewer = false;
            for (tangled) |local| {
                if (std.mem.findScalar(LocalId, region.tested.items, local) == null) continue;
                try left_to_passes.put(local, {});
                tests_fewer = true;
            }
            if (tests_fewer) continue;
            var kept = std.ArrayList(LocalId).empty;
            var loop_carries = false;
            for (state) |local| {
                if (std.mem.findScalar(LocalId, tangled, local) != null) continue;
                try kept.append(self.arena, local);
                if (self.param_of.get(local).?.join == loop.id) loop_carries = true;
            }
            if (!loop_carries) return null;
            state = kept.items;
        }
    }

    fn noteTested(self: *Plan, loop: Loop, local: LocalId, tested: *std.ArrayList(LocalId), feeds: *collections.DenseMap(LocalId, std.ArrayList(LocalId))) ResourceError!void {
        const join = self.param_of.get(local).?.join;
        if (join != loop.id and !loop.body.holds(Scope.of(self.analysis, self.analysis.joins.get(join).?))) return;
        const entry = try feeds.getOrPut(local);
        if (entry.found_existing) return;
        entry.value_ptr.* = .empty;
        try tested.append(self.arena, local);
    }

    fn joinOf(self: *const Plan, id: JoinPointId) Join {
        return self.store.getCFStmtImmediate(self.analysis.joins.get(id).?).join;
    }

    /// The jumps to `id`, or none when some jump to it does not have the
    /// shape a copy needs (`edgeAt`). A parameter one of them passes on is the
    /// tag that parameter always holds, when it always holds the same one.
    fn edgesOf(self: *Plan, id: JoinPointId) ResourceError![]const Edge {
        const edges = try self.writtenEdges(id);
        if ((try self.settled.getOrPut(id)).found_existing) return edges;
        for (edges) |edge| for (edge.values) |*value| switch (value.*) {
            .param => |param| if (try self.agreedTag(param.local)) |tag| {
                const held = if (param.negated) negatedTag(tag) else tag;
                value.* = if (held) |discriminant| .{ .known = discriminant } else .computed;
            },
            .known, .computed => {},
        };
        return edges;
    }

    /// The tag every jump writes into the join parameter `local`, directly or
    /// by passing on parameters that all hold it, or null when they differ or
    /// one of them is computed.
    fn agreedTag(self: *Plan, local: LocalId) ResourceError!?u32 {
        if (self.agreed.get(local)) |answer| return answer;
        const answer = try self.findAgreedTag(local);
        try self.agreed.put(local, answer);
        return answer;
    }

    fn findAgreedTag(self: *Plan, local: LocalId) ResourceError!?u32 {
        var sources = std.ArrayList(LocalId).empty;
        var seen = collections.DenseMap(LocalId, void).init(self.arena);
        try sources.append(self.arena, local);
        try seen.put(local, {});
        var agreed: ?u32 = null;
        while (sources.pop()) |source| {
            const param = self.param_of.get(source) orelse return null;
            const edges = try self.writtenEdges(param.join);
            if (edges.len == 0) return null;
            for (edges) |edge| switch (edge.values[param.index]) {
                .known => |tag| {
                    if (agreed) |other| if (other != tag) return null;
                    agreed = tag;
                },
                .param => |passed| {
                    if (passed.negated) return null;
                    if (!(try seen.getOrPut(passed.local)).found_existing) try sources.append(self.arena, passed.local);
                },
                .computed => return null,
            };
        }
        return agreed;
    }

    /// The jumps to `id` with the values as each one's own writes give them.
    fn writtenEdges(self: *Plan, id: JoinPointId) ResourceError![]const Edge {
        if (self.edges.get(id)) |existing| return existing;
        const edges = try self.collectEdges(id);
        try self.edges.put(id, edges);
        return edges;
    }

    fn collectEdges(self: *Plan, id: JoinPointId) ResourceError![]const Edge {
        const join = self.joinOf(id);
        const extra = self.store.stmtRowOrDefault(join.extra);
        if (extra.retained.len != 0 or extra.maybe_uninitialized_params.len != 0) return &.{};
        const params = self.store.getLocalSpan(join.params);
        var edges = std.ArrayList(Edge).empty;
        const jumps = self.jumps_to.get(id).?;
        for (jumps.items) |jump| {
            try edges.append(self.arena, try self.edgeAt(jump, id, params.len) orelse return &.{});
        }
        for (0..params.len) |index| {
            const param = GuardedList.at(params, index);
            const local = self.store.getLocal(param);
            if (local.dyn != null or local.product != .none) return &.{};
            // The join's own declaration, and the writes before its jumps.
            var defs: usize = 1;
            for (edges.items) |edge| defs += @intFromBool(edge.writes[index] != null);
            if (self.analysis.defs.get(param) != defs) return &.{};
        }
        return edges.items;
    }

    /// The jump's parameter writes, when each parameter is written in the
    /// straight line of statements ending at the jump and not read again
    /// before it. A jump back to the join from its own body may leave a
    /// parameter unwritten, which keeps the value it has.
    fn edgeAt(self: *Plan, jump: CFStmtId, id: JoinPointId, param_count: usize) ResourceError!?Edge {
        const writes = try self.arena.alloc(?CFStmtId, param_count);
        @memset(writes, null);
        const values = try self.arena.alloc(Written, param_count);
        const read_later = try self.arena.alloc(bool, param_count);
        @memset(read_later, false);
        var missing = param_count;
        var cursor = jump;
        while (missing > 0) {
            cursor = self.analysis.single_pred.get(cursor) orelse break;
            const stmt = self.store.getCFStmtImmediate(cursor);
            if (body_clone.linearNextOrNull(stmt.*) == null) break;
            if (body_clone.definedTarget(stmt.*)) |target| {
                if (self.param_of.get(target)) |param| if (param.join == id) {
                    if (writes[param.index] != null or read_later[param.index]) return null;
                    if (stmt.* != .set_local and body_clone.stmtReadsLocal(self.store, stmt.*, target)) return null;
                    missing -= 1;
                    writes[param.index] = cursor;
                    values[param.index] = self.writtenValue(stmt.*);
                };
            }
            var reads: LaterReads = .{ .plan = self, .join = id, .writes = writes, .read_later = read_later };
            body_clone.forEachStmtRead(self.store, stmt.*, &reads, LaterReads.note);
        }
        if (missing > 0) {
            const join = self.joinOf(id);
            if (!self.analysis.encloses(join.body, jump)) return null;
            const params = self.store.getLocalSpan(join.params);
            for (writes, values, 0..) |write, *value, index| {
                if (write == null) value.* = .{ .param = .{ .local = GuardedList.at(params, index), .negated = false } };
            }
        }
        return .{ .jump = jump, .writes = writes, .values = values };
    }

    /// Notes the parameters of the jump's join a statement of the line reads.
    /// An earlier statement of the line may not write one of them: the read
    /// would be of the value for the next pass.
    const LaterReads = struct {
        plan: *const Plan,
        join: JoinPointId,
        writes: []const ?CFStmtId,
        read_later: []bool,

        fn note(self: *LaterReads, local: LocalId) void {
            const param = self.plan.param_of.get(local) orelse return;
            if (param.join == self.join and self.writes[param.index] == null) self.read_later[param.index] = true;
        }
    };

    fn writtenValue(self: *const Plan, stmt: LIR.CFStmt) Written {
        if (stmt == .set_local) return self.trace(stmt.set_local.value);
        return switch (KnownTagJump.knownDefOf(self.store, stmt) orelse return .computed) {
            .tag, .literal => |discriminant| .{ .known = discriminant },
            .alias, .discriminant_of => |source| self.trace(source),
            .not => |source| negate(self.trace(source)),
        };
    }

    /// What `local` holds wherever it is read, followed back through locals
    /// each bound once to a tag or to a parameter.
    fn trace(self: *const Plan, local: LocalId) Written {
        var current = local;
        var negated = false;
        while (true) {
            const value: Written = if (self.analysis.defs.get(current) != 1)
                .{ .param = .{ .local = current, .negated = false } }
            else switch (self.analysis.known.get(current) orelse return .computed) {
                .tag, .literal => |discriminant| .{ .known = discriminant },
                .alias, .discriminant_of => |source| {
                    current = source;
                    continue;
                },
                .not => |source| {
                    current = source;
                    negated = !negated;
                    continue;
                },
            };
            return if (negated) negate(value) else value;
        }
    }

    fn negate(value: Written) Written {
        return switch (value) {
            .known => |discriminant| if (negatedTag(discriminant)) |negated| .{ .known = negated } else .computed,
            .param => |param| .{ .param = .{ .local = param.local, .negated = !param.negated } },
            .computed => .computed,
        };
    }

    /// The discriminant of `Bool.not` of a tag, or null when it is no Bool.
    fn negatedTag(discriminant: u32) ?u32 {
        return if (discriminant > 1) null else 1 - discriminant;
    }
};

/// A join copied per state: the loop being split, or a join in its body that
/// carries the state.
const Unit = struct {
    id: JoinPointId,
    stmt: CFStmtId,
    edges: []const Edge,
    /// Positions of the parameters whose tags make up this join's state.
    tags: std.ArrayList(u32),
    /// The unit whose body declares this one, or null for the loop.
    parent: ?u32,
};

/// One declaration of a unit: the loop's own, or a carrying join's within
/// one copy of the unit around it.
const Declaration = struct {
    unit: u32,
    /// The copy whose body holds this declaration, or null for the loop.
    container: ?u32,
    copies: std.ArrayList(u32) = .empty,
    /// The cloned declaration and its remainder, once cloned.
    stmt: CFStmtId = undefined,
    remainder: CFStmtId = undefined,
};

const Copy = struct {
    declaration: u32,
    /// The known discriminant of each of the unit's tags, or null.
    state: []const ?u32,
    /// The statements this copy runs.
    seen: collections.DenseMap(CFStmtId, void),
    /// Where each jump to a unit goes.
    targets: collections.DenseMap(CFStmtId, u32),
    /// The declarations in this copy's body.
    declarations: std.ArrayList(u32) = .empty,
    /// The other joins this copy declares and some jump reaches.
    live_joins: collections.DenseMap(JoinPointId, void),
    /// The identity this copy gives each of those joins.
    join_ids: collections.DenseMap(JoinPointId, JoinPointId),
    join_id: JoinPointId = undefined,
    params: LIR.LocalSpan = .empty(),
    locals: collections.DenseMap(LocalId, LocalId),
    body: CFStmtId = undefined,
    /// Copies of the same declaration declared directly inside this one's
    /// body, outermost first.
    nested: []const u32 = &.{},
};

/// What the loop's own jumps write into one of its tags.
const Named = struct {
    /// The discriminants they name.
    tags: std.ArrayList(u32) = .empty,
    /// Whether one of them writes a tag it computes.
    computed: bool = false,
};

/// Where a jump entering the loop goes.
const Arrival = union(enum) {
    copy: u32,
    /// To the arrival for the discriminant this tag of the loop holds, each
    /// in the same position as its discriminant. They cover every variant.
    by_tag: struct { tag: u32, discriminants: []const u32, arrivals: []const u32 },
};

const Region = struct {
    plan: *Plan,
    loop: Loop,
    store: *LirStore,
    arena: Allocator,
    units: std.ArrayList(Unit) = .empty,
    unit_of: collections.DenseMap(JoinPointId, u32),
    /// The unit and state position of each tag parameter.
    tag_of: collections.DenseMap(LocalId, struct { unit: u32, index: u32 }),
    declarations: std.ArrayList(Declaration) = .empty,
    copies: std.ArrayList(Copy) = .empty,
    /// Join bodies some jump reaches, each in the copy it runs in, whose
    /// statements are not followed yet.
    unexplored: std.ArrayList(Start) = .empty,
    /// Jumps between copies, and from outside every copy of a declaration
    /// (null) into it.
    links: std.ArrayList(Link) = .empty,
    /// Each arrival comes before the ones it leads to.
    arrivals: std.ArrayList(Arrival) = .empty,
    /// The arrivals of each jump entering the loop, the first one leading to
    /// the rest.
    entries: collections.DenseMap(CFStmtId, struct { first: u32, end: u32 }),
    /// The loop's tags some jump entering it tests.
    tested: std.ArrayList(LocalId) = .empty,
    /// Copies of the loop declared around its entries, outermost first.
    outermost: collections.DenseMap(u32, []const u32),
    added_stmts: usize = 0,
    exit_reached_twice: bool = false,
    /// The unit each local a copy renames belongs to.
    homes: collections.DenseMap(LocalId, u32),
    /// Each jump to a unit's position in the unit's edges.
    edge_of: collections.DenseMap(CFStmtId, u32),
    /// Which jump each parameter write belongs to.
    write_edges: collections.DenseMap(CFStmtId, struct { jump: CFStmtId, param: u32 }),

    const Start = struct { copy: u32, stmt: CFStmtId };
    const Link = struct { declaration: u32, from: ?u32, to: u32 };

    /// The loop and the joins in its body whose parameters are `state`
    /// (`Plan.stateOf`), or null when some jump to one of them does not have
    /// the shape a copy needs or there are more of them than copies allowed.
    fn init(plan: *Plan, loop: Loop, state: []const LocalId) ResourceError!?Region {
        const arena = plan.arena;
        var self: Region = .{
            .plan = plan,
            .loop = loop,
            .store = plan.store,
            .arena = arena,
            .unit_of = collections.DenseMap(JoinPointId, u32).init(arena),
            .tag_of = .init(arena),
            .entries = .init(arena),
            .outermost = .init(arena),
            .homes = collections.DenseMap(LocalId, u32).init(arena),
            .edge_of = collections.DenseMap(CFStmtId, u32).init(arena),
            .write_edges = .init(arena),
        };
        for (state) |local| {
            const param = plan.param_of.get(local).?;
            const unit = try self.unit_of.getOrPut(param.join);
            if (!unit.found_existing) {
                unit.value_ptr.* = @intCast(self.units.items.len);
                if (self.units.items.len == max_copies) return null;
                const edges = try plan.edgesOf(param.join);
                if (edges.len == 0) return null;
                try self.units.append(arena, .{
                    .id = param.join,
                    .stmt = plan.analysis.joins.get(param.join).?,
                    .edges = edges,
                    .tags = .empty,
                    .parent = null,
                });
            }
            const tags = &self.units.items[unit.value_ptr.*].tags;
            try self.tag_of.put(local, .{ .unit = unit.value_ptr.*, .index = @intCast(tags.items.len) });
            try tags.append(arena, param.index);
        }
        for (self.units.items, 0..) |*unit, index| {
            for (self.units.items, 0..) |outer, outer_index| {
                if (index == outer_index) continue;
                if (!plan.analysis.encloses(plan.joinOf(outer.id).body, unit.stmt)) continue;
                const nearer = if (unit.parent) |parent| plan.analysis.encloses(plan.joinOf(self.units.items[parent].id).body, outer.stmt) else true;
                if (nearer) unit.parent = @intCast(outer_index);
            }
            for (unit.edges, 0..) |edge, position| {
                try self.edge_of.put(edge.jump, @intCast(position));
                for (edge.writes, 0..) |write, param| {
                    try self.write_edges.put(write orelse continue, .{ .jump = edge.jump, .param = @intCast(param) });
                }
            }
        }
        return self;
    }

    /// Whether one of `scopes`, which are disjoint and in order, holds a
    /// jump that enters the loop.
    fn enteredFrom(self: *const Region, scopes: []const Scope) bool {
        if (scopes.len == 0) return false;
        for (self.units.items[self.unit_of.get(self.loop.id).?].edges) |edge| {
            const jump = Scope.of(self.plan.analysis, edge.jump);
            const after = std.sort.upperBound(Scope, scopes, jump.first, struct {
                fn order(at: u32, scope: Scope) std.math.Order {
                    return std.math.order(at, scope.first);
                }
            }.order);
            if (after != 0 and scopes[after - 1].holds(jump)) return true;
        }
        return false;
    }

    /// Find every copy the loop's entries reach, following each copy's
    /// control flow with the tests on its state decided. The entries test the
    /// tags they compute, apart from `left_to_passes`, unless that is null.
    fn explore(self: *Region, left_to_passes: ?*const collections.DenseMap(LocalId, void)) ResourceError!enum { accepted, rejected } {
        const root = self.unit_of.get(self.loop.id).?;
        try self.declarations.append(self.arena, .{ .unit = root, .container = null });
        const outcomes: []const ?[]const u32 = if (left_to_passes) |left| try self.outcomesOf(root, left) else &.{};
        for (self.units.items[root].edges) |edge| {
            if (self.plan.analysis.encloses(self.plan.joinOf(self.units.items[root].id).body, edge.jump)) continue;
            if (!try self.arrive(root, edge, outcomes)) return .rejected;
        }
        // Nothing enters the loop, so it has no states to split it by.
        if (self.copies.items.len == 0) return .rejected;
        var visits = collections.DenseMap(CFStmtId, void).init(self.arena);
        while (self.unexplored.pop()) |start| {
            try self.exploreFrom(start, &visits);
            if (self.copies.items.len > max_copies) return .rejected;
            // The exits a later round shares are not charged twice, so only
            // a region many times over the budget stops here.
            if (self.added_stmts > max_added_stmts * 8) return .rejected;
        }
        return .accepted;
    }

    /// What the jumps in the loop's body write into each of the loop's tags,
    /// directly or through the joins that carry the state.
    fn namedTags(self: *Region, root: u32) ResourceError![]const Named {
        const all = try self.arena.alloc([]Named, self.units.items.len);
        for (all, self.units.items) |*named, unit| {
            named.* = try self.arena.alloc(Named, unit.tags.items.len);
            @memset(named.*, .{});
        }
        var changed = true;
        while (changed) {
            changed = false;
            for (all, self.units.items) |named, unit| {
                for (unit.edges) |edge| {
                    if (!self.loop.body.holds(Scope.of(self.plan.analysis, edge.jump))) continue;
                    for (named, unit.tags.items) |*into, param| {
                        switch (edge.values[param]) {
                            .known => |discriminant| if (try self.nameTag(into, discriminant)) {
                                changed = true;
                            },
                            .param => |source| if (self.tag_of.get(source.local)) |tag| {
                                const from = all[tag.unit][tag.index];
                                if (from.computed and !into.computed) {
                                    into.computed = true;
                                    changed = true;
                                }
                                for (0..from.tags.items.len) |index| {
                                    const discriminant = from.tags.items[index];
                                    if (try self.nameTag(into, if (source.negated) Plan.negatedTag(discriminant) else discriminant)) changed = true;
                                }
                            } else if (!into.computed) {
                                into.computed = true;
                                changed = true;
                            },
                            .computed => if (!into.computed) {
                                into.computed = true;
                                changed = true;
                            },
                        }
                    }
                }
            }
        }
        return all[root];
    }

    /// Add `discriminant`, or a computed tag when it is null. Returns whether
    /// `named` changed.
    fn nameTag(self: *Region, named: *Named, discriminant: ?u32) ResourceError!bool {
        const tag = discriminant orelse {
            if (named.computed) return false;
            named.computed = true;
            return true;
        };
        if (std.mem.findScalar(u32, named.tags.items, tag) != null) return false;
        try named.tags.append(self.arena, tag);
        return true;
    }

    /// Send the jump `edge` into the loop to the copy for the state it writes.
    /// Where that leaves a tag unknown that the pass it starts may test, the
    /// jump tests it instead and goes to the copy for the outcome, so no copy
    /// of the loop runs for that pass alone. Returns false when that takes
    /// more copies than allowed.
    fn arrive(self: *Region, root: u32, edge: Edge, outcomes: []const ?[]const u32) ResourceError!bool {
        const Pending = struct { arrival: u32, state: []?u32 };
        const tags = self.units.items[root].tags.items;
        const params = self.plan.joinOf(self.loop.id).params;
        const written = try self.arena.alloc(?u32, tags.len);
        for (tags, written) |param, *tag| tag.* = self.knownValue(edge.values[param], null);
        const first: u32 = @intCast(self.arrivals.items.len);
        var pending = std.ArrayList(Pending).empty;
        try self.arrivals.append(self.arena, undefined); // set when its pending entry is taken below
        try pending.append(self.arena, .{ .arrival = first, .state = written });
        var next: usize = 0;
        while (next < pending.items.len) : (next += 1) {
            const arrival = pending.items[next];
            const tag = try self.undecidedTest(root, arrival.state, outcomes) orelse {
                const to = try self.copyOf(0, root, arrival.state);
                self.arrivals.items[arrival.arrival] = .{ .copy = to };
                try self.links.append(self.arena, .{ .declaration = 0, .from = null, .to = to });
                continue;
            };
            const tested = GuardedList.at(self.store.getLocalSpan(params), tags[tag]);
            if (std.mem.findScalar(LocalId, self.tested.items, tested) == null) try self.tested.append(self.arena, tested);
            const discriminants = outcomes[tag].?;
            // Each test has two outcomes or more, so an entry reaching
            // `max_copies` copies has fewer than twice as many arrivals.
            if (self.arrivals.items.len - first + discriminants.len > max_copies * 2) return false;
            const arrivals = try self.arena.alloc(u32, discriminants.len);
            for (arrivals, discriminants) |*outcome, discriminant| {
                outcome.* = @intCast(self.arrivals.items.len);
                try self.arrivals.append(self.arena, undefined); // set when its pending entry is taken above
                const state = try self.arena.dupe(?u32, arrival.state);
                state[tag] = discriminant;
                try pending.append(self.arena, .{ .arrival = outcome.*, .state = state });
            }
            self.arrivals.items[arrival.arrival] = .{ .by_tag = .{ .tag = tag, .discriminants = discriminants, .arrivals = arrivals } };
        }
        try self.entries.put(edge.jump, .{ .first = first, .end = @intCast(self.arrivals.items.len) });
        return true;
    }

    /// A tag of the loop with `outcomes` that `state` leaves unknown and a
    /// pass starting in that state may test.
    fn undecidedTest(self: *Region, root: u32, state: []const ?u32, outcomes: []const ?[]const u32) ResourceError!?u32 {
        for (state, 0..) |held, tag| {
            if (held == null and tag < outcomes.len and outcomes[tag] != null) break;
        } else return null;
        var seen = collections.DenseMap(CFStmtId, void).init(self.arena);
        var work = std.ArrayList(CFStmtId).empty;
        try work.append(self.arena, self.plan.joinOf(self.loop.id).body);
        while (work.pop()) |stmt_id| {
            if ((try seen.getOrPut(stmt_id)).found_existing) continue;
            const stmt = self.store.getCFStmtImmediate(stmt_id).*;
            if (stmt == .join) {
                try work.append(self.arena, stmt.join.remainder);
                continue;
            }
            if (stmt == .jump) {
                const target = stmt.jump.target;
                if (target != self.loop.id and self.insideLoop(target)) try work.append(self.arena, self.plan.joinOf(target).body);
                continue;
            }
            if (stmt == .switch_stmt) {
                const value = self.plan.trace(stmt.switch_stmt.cond);
                if (value == .param) if (self.tag_of.get(value.param.local)) |tag| if (tag.unit == root) {
                    if (state[tag.index]) |held| {
                        if (if (value.param.negated) Plan.negatedTag(held) else held) |discriminant| {
                            try work.append(self.arena, KnownTagJump.selectedArmOf(self.store, stmt.switch_stmt, discriminant));
                            continue;
                        }
                    } else if (outcomes[tag.index] != null) return tag.index;
                };
            }
            try body_clone.appendSuccessors(self.store, &work, stmt_id, self.arena);
        }
        return null;
    }

    /// For each tag of the loop outside `left_to_passes`, every discriminant
    /// it can hold, when the loop's own jumps name each, or name all but one
    /// and compute none, so that a copy which leaves the tag unknown would run
    /// for that one alone. Null for the other tags.
    fn outcomesOf(self: *Region, root: u32, left_to_passes: *const collections.DenseMap(LocalId, void)) ResourceError![]const ?[]const u32 {
        const named = try self.namedTags(root);
        const params = self.plan.joinOf(self.loop.id).params;
        const all = try self.arena.alloc(?[]const u32, named.len);
        for (all, named, self.units.items[root].tags.items) |*outcomes, by_jumps, position| {
            outcomes.* = null;
            const param = GuardedList.at(self.store.getLocalSpan(params), position);
            if (left_to_passes.contains(param)) continue;
            const param_layout = self.plan.layouts.getLayout(self.store.getLocal(param).layout_idx);
            if (param_layout.tag != .tag_union) continue;
            const variants = self.plan.layouts.getTagUnionInfo(param_layout).variants.len;
            if (variants < 2) continue;
            const unnamed = variants - by_jumps.tags.items.len;
            if (unnamed == 0) {
                outcomes.* = by_jumps.tags.items;
            } else if (unnamed == 1 and !by_jumps.computed) {
                const each = try self.arena.alloc(u32, variants);
                for (each, 0..) |*outcome, discriminant| outcome.* = @intCast(discriminant);
                outcomes.* = each;
            }
        }
        return all;
    }

    fn withinBudget(self: *const Region) bool {
        const loop_copies = self.declarations.items[0].copies.items.len;
        return self.added_stmts <= @min(max_added_stmts, loop_copies * max_added_stmts_per_copy);
    }

    /// The statements a copy runs from `start` on, the copies they jump to,
    /// and the joins they need.
    fn exploreFrom(self: *Region, start: Start, visits: *collections.DenseMap(CFStmtId, void)) ResourceError!void {
        const index = start.copy;
        var work = std.ArrayList(CFStmtId).empty;
        try work.append(self.arena, start.stmt);
        while (work.pop()) |stmt_id| {
            if ((try self.copies.items[index].seen.getOrPut(stmt_id)).found_existing) continue;
            const again = (try visits.getOrPut(stmt_id)).found_existing;
            if (again) self.added_stmts += 1;
            const stmt = self.store.getCFStmt(stmt_id);
            switch (stmt) {
                .join => |join| {
                    if (self.unit_of.get(join.id)) |inner| {
                        const declaration: u32 = @intCast(self.declarations.items.len);
                        try self.declarations.append(self.arena, .{ .unit = inner, .container = index });
                        try self.copies.items[index].declarations.append(self.arena, declaration);
                    }
                    try work.append(self.arena, join.remainder);
                },
                .jump => |jump| if (self.unit_of.get(jump.target)) |target_unit| {
                    const declaration = self.declarationInScope(index, target_unit);
                    const edge = self.edgeOf(self.units.items[target_unit], stmt_id);
                    const to = try self.copyFor(declaration, target_unit, edge, index);
                    try self.copies.items[index].targets.put(stmt_id, to);
                    try self.links.append(self.arena, .{ .declaration = declaration, .from = self.ancestorIn(index, declaration), .to = to });
                } else if (self.insideLoop(jump.target)) {
                    // The join belongs to the copy that declares it, which
                    // may be one around this copy.
                    const owner = self.ownerOf(index, jump.target);
                    if (!(try self.copies.items[owner].live_joins.getOrPut(jump.target)).found_existing) {
                        try self.unexplored.append(self.arena, .{ .copy = owner, .stmt = self.plan.joinOf(jump.target).body });
                    }
                } else if (again) {
                    self.exit_reached_twice = true;
                },
                .switch_stmt => |switch_stmt| if (self.knownTag(switch_stmt.cond, index)) |discriminant| {
                    try work.append(self.arena, KnownTagJump.selectedArmOf(self.store, switch_stmt, discriminant));
                } else {
                    try body_clone.appendSuccessors(self.store, &work, stmt_id, self.arena);
                },
                .ret => if (again) {
                    self.exit_reached_twice = true;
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
                .switch_initialized_payload,
                .str_match,
                .str_match_set,
                .crash,
                => try body_clone.appendSuccessors(self.store, &work, stmt_id, self.arena),
            }
        }
    }

    fn edgeOf(self: *const Region, unit: Unit, jump: CFStmtId) Edge {
        return unit.edges[self.edge_of.get(jump).?];
    }

    fn insideLoop(self: *const Region, id: JoinPointId) bool {
        return self.loop.body.holds(Scope.of(self.plan.analysis, self.plan.analysis.joins.get(id).?));
    }

    /// Copy `index` or the nearest copy around it whose unit's body holds the
    /// declaration of the join `id`.
    fn ownerOf(self: *const Region, index: u32, id: JoinPointId) u32 {
        const stmt = self.plan.analysis.joins.get(id).?;
        var current = index;
        while (!self.plan.analysis.encloses(self.plan.joinOf(self.units.items[self.unitOfCopy(current)].id).body, stmt)) {
            current = self.declarations.items[self.copies.items[current].declaration].container orelse
                base.invariant("{s}", .{"jump to a join outside its scope"});
        }
        return current;
    }

    fn unitOfCopy(self: *const Region, index: u32) u32 {
        return self.declarations.items[self.copies.items[index].declaration].unit;
    }

    /// The declaration of `unit` a jump in copy `index` targets.
    fn declarationInScope(self: *const Region, index: u32, unit: u32) u32 {
        var current = index;
        while (true) {
            for (self.copies.items[current].declarations.items) |declaration| {
                if (self.declarations.items[declaration].unit == unit) return declaration;
            }
            const declaration = self.copies.items[current].declaration;
            if (self.declarations.items[declaration].unit == unit) return declaration;
            current = self.declarations.items[declaration].container orelse
                base.invariant("{s}", .{"jump to a split join outside its scope"});
        }
    }

    /// The copy of `declaration` that copy `index` is, or is inside of.
    fn ancestorIn(self: *const Region, index: u32, declaration: u32) ?u32 {
        var current = index;
        while (true) {
            const own = self.copies.items[current].declaration;
            if (own == declaration) return current;
            current = self.declarations.items[own].container orelse return null;
        }
    }

    /// The copy of `declaration` for the state `edge` writes when it runs in
    /// copy `from`, or outside the loop when that is null.
    fn copyFor(self: *Region, declaration: u32, unit: u32, edge: Edge, from: ?u32) ResourceError!u32 {
        const tags = self.units.items[unit].tags.items;
        const state = try self.arena.alloc(?u32, tags.len);
        for (tags, state) |param, *tag| tag.* = self.knownValue(edge.values[param], from);
        return self.copyOf(declaration, unit, state);
    }

    /// The copy of `declaration`, which declares `unit`, for `state`.
    fn copyOf(self: *Region, declaration: u32, unit: u32, state: []const ?u32) ResourceError!u32 {
        for (self.declarations.items[declaration].copies.items) |existing| {
            if (sameState(self.copies.items[existing].state, state)) return existing;
        }
        const index: u32 = @intCast(self.copies.items.len);
        try self.copies.append(self.arena, .{
            .declaration = declaration,
            .state = state,
            .targets = collections.DenseMap(CFStmtId, u32).init(self.arena),
            .live_joins = collections.DenseMap(JoinPointId, void).init(self.arena),
            .locals = collections.DenseMap(LocalId, LocalId).init(self.arena),
            .join_ids = collections.DenseMap(JoinPointId, JoinPointId).init(self.arena),
            .seen = collections.DenseMap(CFStmtId, void).init(self.arena),
        });
        try self.unexplored.append(self.arena, .{ .copy = index, .stmt = self.plan.joinOf(self.units.items[unit].id).body });
        try self.declarations.items[declaration].copies.append(self.arena, index);
        return index;
    }

    fn sameState(a: []const ?u32, b: []const ?u32) bool {
        for (a, b) |left, right| if (left != right) return false;
        return true;
    }

    fn knownTag(self: *const Region, local: LocalId, copy: ?u32) ?u32 {
        return self.knownValue(self.plan.trace(local), copy);
    }

    fn knownValue(self: *const Region, value: Written, copy: ?u32) ?u32 {
        switch (value) {
            .computed => return null,
            .known => |discriminant| return discriminant,
            .param => |param| {
                const tag = self.tag_of.get(param.local) orelse return null;
                var current = copy orelse return null;
                while (self.unitOfCopy(current) != tag.unit) {
                    current = self.declarations.items[self.copies.items[current].declaration].container orelse return null;
                }
                const discriminant = self.copies.items[current].state[tag.index] orelse return null;
                return if (param.negated) Plan.negatedTag(discriminant) else discriminant;
            },
        }
    }

    /// Nest each declaration's copies so that every jump between them
    /// targets a join around it: a copy is declared in the body of the copy
    /// every path to it runs through last, and beside its siblings in an
    /// order that puts a jump's target around its source. When siblings jump
    /// to each other in a cycle, which no nesting expresses, returns the
    /// parameters whose tags tell them apart.
    fn placeCopies(self: *Region) ResourceError!?[]const LocalId {
        for (self.declarations.items, 0..) |declaration, declaration_index| {
            const copies = declaration.copies.items;
            const count = copies.len + 1;
            // Node 0 stands for the declaration's remainder.
            const reaches = try self.arena.alloc(bool, count * count);
            @memset(reaches, false);
            for (self.links.items) |link| {
                if (link.declaration != declaration_index) continue;
                const from = if (link.from) |from| 1 + std.mem.findScalar(u32, copies, from).? else 0;
                const to = 1 + std.mem.findScalar(u32, copies, link.to).?;
                reaches[from * count + to] = true;
            }
            // `dominated[a * count + b]`: every path to `b` runs through `a`.
            const dominated = try self.arena.alloc(bool, count * count);
            const reached = try self.arena.alloc(bool, count);
            var work = std.ArrayList(usize).empty;
            for (0..count) |without| {
                @memset(reached, false);
                if (without != 0) {
                    reached[0] = true;
                    try work.append(self.arena, 0);
                }
                while (work.pop()) |node| {
                    for (0..count) |to| {
                        if (!reaches[node * count + to] or reached[to] or to == without) continue;
                        reached[to] = true;
                        try work.append(self.arena, to);
                    }
                }
                for (0..count) |node| dominated[without * count + node] = !reached[node] and node != without;
            }
            const parents = try self.arena.alloc(usize, count);
            parents[0] = 0;
            for (1..count) |node| {
                var parent: usize = 0;
                for (1..count) |candidate| {
                    if (dominated[candidate * count + node] and dominated[parent * count + candidate]) parent = candidate;
                }
                parents[node] = parent;
            }
            for (0..count) |parent| {
                var children = std.ArrayList(usize).empty;
                for (1..count) |node| if (parents[node] == parent) try children.append(self.arena, node);
                const ordered = try self.arena.alloc(u32, children.items.len);
                for (ordered) |*slot| {
                    // The outermost of the remaining siblings jumps to none
                    // of the others. Following a jump out of each sibling
                    // finds it, or comes back around a cycle.
                    var path = std.ArrayList(usize).empty;
                    var child = children.items[0];
                    const chosen = while (true) {
                        try path.append(self.arena, child);
                        const target = for (children.items) |other| {
                            if (other == child) continue;
                            const jumps = for (1..count) |node| {
                                if ((node == child or dominated[child * count + node]) and reaches[node * count + other]) break true;
                            } else false;
                            if (jumps) break other;
                        } else break child;
                        if (std.mem.findScalar(usize, path.items, target)) |start| {
                            return try self.tagsApart(@intCast(declaration_index), path.items[start..]);
                        }
                        child = target;
                    };
                    _ = children.orderedRemove(std.mem.findScalar(usize, children.items, chosen).?);
                    slot.* = copies[chosen - 1];
                }
                if (parent == 0) {
                    try self.outermost.put(@intCast(declaration_index), ordered);
                } else {
                    self.copies.items[copies[parent - 1]].nested = ordered;
                }
            }
        }
        return null;
    }

    /// The parameters whose tags differ between the copies of a declaration
    /// that `nodes`, numbered as in `placeCopies`, stand for.
    fn tagsApart(self: *const Region, declaration_index: u32, nodes: []const usize) ResourceError![]const LocalId {
        const declaration = self.declarations.items[declaration_index];
        const unit = self.units.items[declaration.unit];
        const params = self.plan.joinOf(unit.id).params;
        const first = self.copies.items[declaration.copies.items[nodes[0] - 1]].state;
        var apart = std.ArrayList(LocalId).empty;
        for (unit.tags.items, first, 0..) |param, tag, position| {
            for (nodes[1..]) |node| {
                if (self.copies.items[declaration.copies.items[node - 1]].state[position] == tag) continue;
                try apart.append(self.arena, GuardedList.at(self.store.getLocalSpan(params), param));
                break;
            }
        }
        return apart.items;
    }

    /// Decide which locals each copy makes its own: a unit's parameters, and
    /// every local defined in one unit's body only and read there or in the
    /// units inside it. Every other local keeps its identity in every copy.
    /// Returns false when something outside a unit reads its parameters.
    fn assignHomes(self: *Region) ResourceError!bool {
        var defs = collections.DenseMap(LocalId, u32).init(self.arena);
        var reads = collections.DenseMap(LocalId, u32).init(self.arena);
        var mixed = collections.DenseMap(LocalId, void).init(self.arena);
        for (self.units.items, 0..) |unit, index| {
            const params = self.store.getLocalSpan(self.plan.joinOf(unit.id).params);
            for (0..params.len) |param| try self.homes.put(GuardedList.at(params, param), @intCast(index));
        }
        const UnitUses = struct {
            region: *Region,
            unit: u32,
            counts: *collections.DenseMap(LocalId, u32),
            mixed: *collections.DenseMap(LocalId, void),
            nested_allowed: bool,
            failure: ?Allocator.Error = null,

            fn note(uses: *@This(), local: LocalId) void {
                uses.noteLocal(local) catch |err| {
                    uses.failure = err;
                };
            }

            fn noteLocal(uses: *@This(), local: LocalId) Allocator.Error!void {
                const count = try uses.counts.getOrPut(local);
                count.value_ptr.* = if (count.found_existing) count.value_ptr.* + 1 else 1;
                const home = try uses.region.homes.getOrPut(local);
                if (!home.found_existing) {
                    home.value_ptr.* = uses.unit;
                    // A local read before any definition was seen is one its
                    // unit does not define.
                    if (uses.nested_allowed) try uses.mixed.put(local, {});
                } else if (home.value_ptr.* != uses.unit and !(uses.nested_allowed and uses.region.unitInside(uses.unit, home.value_ptr.*))) {
                    try uses.mixed.put(local, {});
                }
            }
        };
        const unit_stmts = try self.arena.alloc(std.ArrayList(CFStmtId), self.units.items.len);
        for (unit_stmts, 0..) |*stmts, index| stmts.* = try self.unitStmts(@intCast(index));
        for (unit_stmts, 0..) |stmts, index| {
            var uses: UnitUses = .{ .region = self, .unit = @intCast(index), .counts = &defs, .mixed = &mixed, .nested_allowed = false };
            for (stmts.items) |stmt_id| {
                if (self.write_edges.contains(stmt_id)) continue;
                const stmt = self.store.getCFStmt(stmt_id);
                if (stmt == .join and self.unit_of.contains(stmt.join.id)) continue;
                body_clone.forEachStmtDef(self.store, stmt, &uses, UnitUses.note);
                if (uses.failure) |err| return err;
            }
        }
        for (unit_stmts, 0..) |stmts, index| {
            var uses: UnitUses = .{ .region = self, .unit = @intCast(index), .counts = &reads, .mixed = &mixed, .nested_allowed = true };
            for (stmts.items) |stmt_id| {
                body_clone.forEachStmtRead(self.store, self.store.getCFStmt(stmt_id), &uses, UnitUses.note);
                if (uses.failure) |err| return err;
            }
        }
        for (self.units.items) |unit| {
            const params = self.store.getLocalSpan(self.plan.joinOf(unit.id).params);
            for (0..params.len) |param| {
                const local = GuardedList.at(params, param);
                if (mixed.contains(local) or (reads.get(local) orelse 0) != self.plan.analysis.reads.get(local)) return false;
                try defs.put(local, self.plan.analysis.defs.get(local));
            }
        }
        var homes = self.homes.constIterator();
        while (homes.next()) |entry| {
            const local = entry.key_ptr.*;
            if ((defs.get(local) orelse 0) != self.plan.analysis.defs.get(local) or
                (reads.get(local) orelse 0) != self.plan.analysis.reads.get(local)) try mixed.put(local, {});
        }
        var shared = mixed.constIterator();
        while (shared.next()) |entry| _ = self.homes.remove(entry.key_ptr.*);
        return true;
    }

    fn unitInside(self: *const Region, unit: u32, outer: u32) bool {
        var current = unit;
        while (true) {
            if (current == outer) return true;
            current = self.units.items[current].parent orelse return false;
        }
    }

    /// The statements of a unit's body outside the units inside it.
    fn unitStmts(self: *Region, index: u32) ResourceError!std.ArrayList(CFStmtId) {
        var stmts = std.ArrayList(CFStmtId).empty;
        var seen = collections.DenseMap(CFStmtId, void).init(self.arena);
        const root = self.plan.joinOf(self.units.items[index].id).body;
        try stmts.append(self.arena, root);
        try seen.put(root, {});
        var successors = std.ArrayList(CFStmtId).empty;
        var next: usize = 0;
        while (next < stmts.items.len) : (next += 1) {
            const stmt = self.store.getCFStmt(stmts.items[next]);
            successors.clearRetainingCapacity();
            if (stmt == .join and self.unit_of.contains(stmt.join.id)) {
                try successors.append(self.arena, stmt.join.remainder);
            } else {
                try body_clone.appendSuccessors(self.store, &successors, stmts.items[next], self.arena);
            }
            for (successors.items) |successor| {
                if (!(try seen.getOrPut(successor)).found_existing) try stmts.append(self.arena, successor);
            }
        }
        return stmts;
    }

    /// Clone every copy, declare them where they belong, and send the loop's
    /// entries to theirs.
    fn rewrite(self: *Region, proc: LIR.LirProcSpecId, joins: *body_clone.JoinParamIndex) ResourceError!void {
        var new_locals = std.ArrayList(LocalId).empty;
        for (0..self.copies.items.len) |index| {
            const copy = &self.copies.items[index];
            copy.join_id = joins.freshJoinPoint();
            const source = self.plan.joinOf(self.units.items[self.unitOfCopy(@intCast(index))].id).params;
            const params = try self.arena.alloc(LocalId, source.len);
            for (params, 0..) |*param, param_index| {
                const old = GuardedList.at(self.store.getLocalSpan(source), param_index);
                param.* = try self.store.addLocal(self.store.getLocal(old));
                try copy.locals.put(old, param.*);
            }
            try new_locals.appendSlice(self.arena, params);
            copy.params = try self.store.addLocalSpan(params);
        }
        // A copy is explored after the copy that contains it, so every local
        // an inner copy reads from around it is already renamed there.
        for (0..self.copies.items.len) |index| {
            const copy = &self.copies.items[index];
            var cloner = try body_clone.BodyCloner(CopyRewriter).initWithAllocator(self.store, .{
                .region = self,
                .index = @intCast(index),
                .joins = joins,
            }, self.arena);
            defer cloner.deinit();
            std.mem.swap(collections.DenseMap(LocalId, LocalId), &cloner.local_map, &copy.locals);
            copy.body = try cloner.cloneStmt(self.plan.joinOf(self.units.items[self.unitOfCopy(@intCast(index))].id).body);
            std.mem.swap(collections.DenseMap(LocalId, LocalId), &cloner.local_map, &copy.locals);
            try new_locals.appendSlice(self.arena, cloner.new_locals.items);
        }

        for (self.units.items[self.declarations.items[0].unit].edges) |edge| {
            const entry = self.entries.get(edge.jump) orelse continue;
            // An entry to the loop writes every parameter (`edgeAt`).
            switch (self.arrivals.items[entry.first]) {
                .copy => |target| {
                    const copy = &self.copies.items[target];
                    for (edge.writes, 0..) |write, param| {
                        setTarget(self.store.getCFStmtPtr(write.?), GuardedList.at(self.store.getLocalSpan(copy.params), param));
                    }
                    self.store.getCFStmtPtr(edge.jump).jump.target = copy.join_id;
                },
                .by_tag => try self.testEntry(edge, entry.first, entry.end, &new_locals),
            }
        }
        self.declarations.items[0].stmt = self.loop.stmt;
        self.declarations.items[0].remainder = self.store.getCFStmtImmediate(self.loop.stmt).join.remainder;
        for (self.declarations.items, 0..) |declaration, index| {
            if (declaration.copies.items.len == 0) continue;
            var origin = self.store.stmtOrigin(self.units.items[declaration.unit].stmt);
            origin.kind = .split_loops;
            const roots = self.outermost.get(@intCast(index)).?;
            // An inner copy is found after the copy it is nested in, or
            // before it; either way its own body is built once, from the
            // innermost nesting outwards.
            var order = std.ArrayList(u32).empty;
            try order.appendSlice(self.arena, roots);
            var next: usize = 0;
            while (next < order.items.len) : (next += 1) try order.appendSlice(self.arena, self.copies.items[order.items[next]].nested);
            while (order.pop()) |copy_index| {
                const copy = &self.copies.items[copy_index];
                copy.body = try self.declareAround(copy.nested, copy.body, origin);
            }
            const outer = try self.declareAround(roots[1..], declaration.remainder, origin);
            const first = &self.copies.items[roots[0]];
            try self.store.replaceCFStmt(declaration.stmt, .{ .join = .{
                .id = first.join_id,
                .params = first.params,
                .body = first.body,
                .remainder = outer,
            } }, origin);
        }
        try body_clone.addFrameLocals(self.store, proc, new_locals.items, self.arena);
    }

    /// Replace a jump entering the loop with the tests its arrivals, those
    /// from `first` up to `end`, make on what it writes.
    fn testEntry(self: *Region, edge: Edge, first: u32, end: u32, new_locals: *std.ArrayList(LocalId)) ResourceError!void {
        const store = self.store;
        const params = self.plan.joinOf(self.loop.id).params;
        const tags = self.units.items[self.unit_of.get(self.loop.id).?].tags.items;
        const values = try self.arena.alloc(LocalId, edge.writes.len);
        for (values, edge.writes, 0..) |*value, write, param| {
            value.* = try store.addLocal(store.getLocal(GuardedList.at(store.getLocalSpan(params), param)));
            const stmt = store.getCFStmt(write.?);
            if (stmt == .set_local) {
                store.getCFStmtPtr(write.?).* = .{ .assign_ref = .{ .target = value.*, .op = .local(stmt.set_local.value), .next = stmt.set_local.next } };
            } else setTarget(store.getCFStmtPtr(write.?), value.*);
        }
        try new_locals.appendSlice(self.arena, values);
        var origin = store.stmtOrigin(edge.jump);
        origin.kind = .split_loops;
        const code = try self.arena.alloc(CFStmtId, end - first);
        var index = end;
        while (index > first) {
            index -= 1;
            code[index - first] = switch (self.arrivals.items[index]) {
                .copy => |target| blk: {
                    const copy = &self.copies.items[target];
                    var done = try store.addCFStmt(.{ .jump = .{ .target = copy.join_id } }, origin);
                    for (values, 0..) |value, param| {
                        const into = GuardedList.at(store.getLocalSpan(copy.params), param);
                        done = try store.addCFStmt(.{ .set_local = .{ .target = into, .value = value, .mode = .initialize_join_param, .next = done } }, origin);
                    }
                    break :blk done;
                },
                .by_tag => |by_tag| blk: {
                    const tested = values[tags[by_tag.tag]];
                    const last = by_tag.discriminants.len - 1;
                    const branches = try self.arena.alloc(LIR.CFSwitchBranch, last);
                    for (branches, by_tag.discriminants[0..last], by_tag.arrivals[0..last]) |*branch, discriminant, arrival| {
                        branch.* = .{ .value = discriminant, .body = code[arrival - first] };
                    }
                    // A Bool is what a switch on it reads.
                    const is_bool = store.getLocal(tested).layout_idx == .bool;
                    const cond = if (is_bool) tested else try store.addLocal(.{ .layout_idx = .u32 });
                    const test_stmt = try store.addCFStmt(.{ .switch_stmt = .{
                        .cond = cond,
                        .branches = try store.addCFSwitchBranches(branches),
                        .default_branch = code[by_tag.arrivals[last] - first],
                    } }, origin);
                    if (is_bool) break :blk test_stmt;
                    try new_locals.append(self.arena, cond);
                    break :blk try store.addCFStmt(.{ .assign_ref = .{ .target = cond, .op = .discriminant(tested), .next = test_stmt } }, origin);
                },
            };
        }
        // Nothing else leads to the jump or to the statement standing for it.
        try store.replaceCFStmt(edge.jump, store.getCFStmt(code[0]), origin);
    }

    /// Declare `copies`, outermost first, around `inner`.
    fn declareAround(self: *Region, copies: []const u32, inner: CFStmtId, origin: LIR.StmtOrigin) ResourceError!CFStmtId {
        var stmt = inner;
        var index = copies.len;
        while (index > 0) {
            index -= 1;
            const copy = &self.copies.items[copies[index]];
            stmt = try self.store.addCFStmt(.{ .join = .{
                .id = copy.join_id,
                .params = copy.params,
                .body = copy.body,
                .remainder = stmt,
            } }, origin);
        }
        return stmt;
    }
};

/// Rebind an assigning statement's one target.
fn setTarget(stmt: *LIR.CFStmt, target: LocalId) void {
    switch (stmt.*) {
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
        .set_local,
        => |*s| s.target = target,
        .dyn => |*s| s.target = target,
        .join,
        .jump,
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
        .ret,
        .crash,
        => unreachable, // `edgeAt` accepts only writes with one defined target
    }
}

/// Clones one copy's body.
const CopyRewriter = struct {
    region: *Region,
    index: u32,
    joins: *body_clone.JoinParamIndex,

    /// The local a copy around this one gave `old`, or `old` itself when no
    /// copy renames it. Null when this copy makes its own.
    pub fn outerLocal(self: *CopyRewriter, old: LocalId) ?LocalId {
        const region = self.region;
        const home = region.homes.get(old) orelse return old;
        var current = self.index;
        if (region.unitOfCopy(current) == home) return null;
        while (region.unitOfCopy(current) != home) {
            current = region.declarations.items[region.copies.items[current].declaration].container orelse
                base.invariant("{s}", .{"split loop reads a renamed local outside its unit"});
        }
        return region.copies.items[current].locals.get(old) orelse
            base.invariant("{s}", .{"split loop reads a local its enclosing copy never defines"});
    }

    pub fn interceptStmt(self: *CopyRewriter, cloner: anytype, old_id: CFStmtId, stmt: LIR.CFStmt, origin: LIR.StmtOrigin) Allocator.Error!body_clone.Intercept {
        const region = self.region;
        const copy = &region.copies.items[self.index];
        if (region.write_edges.contains(old_id)) return .one(body_clone.linearNext(stmt));
        switch (stmt) {
            .join => |join| {
                if (region.unit_of.contains(join.id)) return .one(join.remainder);
                if (!copy.live_joins.contains(join.id)) return .one(join.remainder);
                try copy.join_ids.put(join.id, self.joins.freshJoinPoint());
                return .two(join.body, join.remainder);
            },
            .jump => |jump| {
                const target = if (copy.targets.get(old_id)) |to|
                    region.copies.items[to].join_id
                else if (region.insideLoop(jump.target))
                    region.copies.items[region.ownerOf(self.index, jump.target)].join_ids.get(jump.target).?
                else
                    jump.target;
                var done = try cloner.store.addCFStmt(.{ .jump = .{ .target = target } }, origin);
                if (copy.targets.get(old_id)) |to| {
                    // The parameters the jump leaves as they are live in
                    // another copy's locals when it goes to another copy.
                    const unit = region.units.items[region.unitOfCopy(to)];
                    const edge = region.edgeOf(unit, old_id);
                    const source = region.plan.joinOf(unit.id).params;
                    for (edge.writes, 0..) |write, param| {
                        if (write != null) continue;
                        const own = try cloner.mapLocal(GuardedList.at(cloner.store.getLocalSpan(source), param));
                        const next = GuardedList.at(cloner.store.getLocalSpan(region.copies.items[to].params), param);
                        if (own == next) continue;
                        done = try cloner.store.addCFStmt(.{ .set_local = .{ .target = next, .value = own, .mode = .initialize_join_param, .next = done } }, origin);
                    }
                }
                return .{ .done = done };
            },
            .switch_stmt => |switch_stmt| {
                const discriminant = region.knownTag(switch_stmt.cond, self.index) orelse return .none;
                return .one(KnownTagJump.selectedArmOf(region.store, switch_stmt, discriminant));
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
            .switch_initialized_payload,
            .str_match,
            .str_match_set,
            .ret,
            .crash,
            => return .none,
        }
    }

    pub fn finishIntercept(
        self: *CopyRewriter,
        cloner: anytype,
        old_id: CFStmtId,
        stmt: LIR.CFStmt,
        origin: LIR.StmtOrigin,
        cloned: []const CFStmtId,
    ) Allocator.Error!CFStmtId {
        const region = self.region;
        const copy = &region.copies.items[self.index];
        if (region.write_edges.get(old_id)) |write| {
            const target = &region.copies.items[copy.targets.get(write.jump).?];
            const param = GuardedList.at(cloner.store.getLocalSpan(target.params), write.param);
            // The write names the target copy's parameter, whose source local
            // may be one this copy reads as its own parameter.
            const old = body_clone.definedTarget(stmt).?;
            const own = cloner.local_map.get(old);
            try cloner.local_map.put(old, param);
            var built = try cloner.mapLinearHead(withoutOwnValue(stmt, old));
            if (own) |local| try cloner.local_map.put(old, local) else _ = cloner.local_map.remove(old);
            if (stmt == .set_local) built.set_local.value = try cloner.mapLocal(stmt.set_local.value);
            body_clone.setLinearNext(&built, cloned[0]);
            return try cloner.store.addCFStmt(built, origin);
        }
        switch (stmt) {
            .join => |join| {
                const unit = region.unit_of.get(join.id) orelse {
                    if (cloned.len == 1) return cloned[0];
                    return try cloner.store.addCFStmt(.{ .join = .{
                        .id = copy.join_ids.get(join.id).?,
                        .params = try cloner.mapLocalSpan(join.params),
                        .body = cloned[0],
                        .remainder = cloned[1],
                        .extra = try cloner.mapJoinExtra(join.extra),
                    } }, origin);
                };
                const declaration = for (copy.declarations.items) |index| {
                    if (region.declarations.items[index].unit == unit) break &region.declarations.items[index];
                } else base.invariant("{s}", .{"split loop cloned a declaration it never explored"});
                if (declaration.copies.items.len == 0) return cloned[0];
                declaration.remainder = cloned[0];
                // `Region.rewrite` replaces this with the declaration's
                // copies once their bodies exist.
                declaration.stmt = try cloner.store.addCFStmt(.{ .jump = .{ .target = join.id } }, origin);
                return declaration.stmt;
            },
            .switch_stmt => return cloned[0],
            .init_uninitialized, .assign_ref, .assign_literal, .assign_call, .assign_call_erased, .assign_packed_erased_fn, .assign_low_level, .assign_list, .assign_struct, .assign_tag, .store_struct, .store_tag, .set_local, .dyn, .debug, .expect, .expect_err, .runtime_error, .comptime_exhaustiveness_failed, .incref, .decref, .decref_if_initialized, .free, .switch_initialized_payload, .str_match, .str_match_set, .jump, .ret, .crash => unreachable, // interceptStmt returns children only for parameter writes, joins and switches
        }
    }

    /// `stmt` with a `set_local`'s value replaced by its target, which is
    /// mapped already, so mapping the head maps nothing the caller does not.
    fn withoutOwnValue(stmt: LIR.CFStmt, target: LocalId) LIR.CFStmt {
        if (stmt != .set_local) return stmt;
        var head = stmt;
        head.set_local.value = target;
        return head;
    }
};

const testing = std.testing;
const PruneJoinParams = @import("prune_join_params.zig");

/// Runs the procedures tests build at random.
pub const TestRun = struct {
    /// What the procedure returned.
    value: u64,
    /// Switches it executed.
    tests: usize,
    /// Those of them that splitting put before a loop.
    entry_tests: usize,

    /// Why a procedure could not be run.
    pub const Error = Allocator.Error || error{ ReadsUnwritten, JumpsOutOfScope };

    /// Run `proc`, which takes no arguments, to its `ret`.
    pub fn of(store: *const LirStore, proc: LIR.LirProcSpecId) Error!TestRun {
        var arena = std.heap.ArenaAllocator.init(testing.allocator);
        defer arena.deinit();
        // The joins around each statement, as the chain of their statements.
        var scopes = collections.DenseMap(CFStmtId, ?CFStmtId).init(arena.allocator());
        var outer = collections.DenseMap(CFStmtId, ?CFStmtId).init(arena.allocator());
        const body = store.getProcSpecImmediate(proc).body.get().?;
        try scopes.put(body, null);
        var values = collections.DenseMap(LocalId, u64).init(arena.allocator());
        var tests: usize = 0;
        var entry_tests: usize = 0;
        var at = body;
        while (true) {
            const scope = scopes.get(at).?;
            const stmt = store.getCFStmt(at);
            const next: CFStmtId = switch (stmt) {
                .assign_literal => |s| blk: {
                    try values.put(s.target, @bitCast(s.value.i64_literal.value));
                    break :blk s.next;
                },
                .assign_tag => |s| blk: {
                    try values.put(s.target, s.discriminant);
                    break :blk s.next;
                },
                .assign_ref => |s| blk: {
                    try values.put(s.target, values.get(s.op.source) orelse return error.ReadsUnwritten);
                    break :blk s.next;
                },
                .set_local => |s| blk: {
                    try values.put(s.target, values.get(s.value) orelse return error.ReadsUnwritten);
                    break :blk s.next;
                },
                .assign_low_level => |s| blk: {
                    const args = store.getLocalSpan(s.args);
                    const left = values.get(GuardedList.at(args, 0)) orelse return error.ReadsUnwritten;
                    const right = values.get(GuardedList.at(args, 1)) orelse return error.ReadsUnwritten;
                    try values.put(s.target, if (s.op == .num_is_eq) @intFromBool(left == right) else if (s.op == .num_int_mul_wrap) left *% right else left +% right);
                    break :blk s.next;
                },
                .switch_stmt => |s| blk: {
                    tests += 1;
                    if (store.stmtOrigin(at).kind == .split_loops) entry_tests += 1;
                    break :blk KnownTagJump.selectedArmOf(store, s, @intCast(values.get(s.cond) orelse return error.ReadsUnwritten));
                },
                .join => |s| {
                    try outer.put(at, scope);
                    try scopes.put(s.remainder, at);
                    at = s.remainder;
                    continue;
                },
                .jump => |s| {
                    var around = scope;
                    const join = while (around) |join| : (around = outer.get(join).?) {
                        if (store.getCFStmt(join).join.id == s.target) break join;
                    } else return error.JumpsOutOfScope;
                    at = store.getCFStmt(join).join.body;
                    try scopes.put(at, join);
                    continue;
                },
                .ret => |s| return .{ .value = values.get(s.value) orelse return error.ReadsUnwritten, .tests = tests, .entry_tests = entry_tests },
                // The tests that run procedures build no other statement.
                .init_uninitialized,
                .assign_call,
                .assign_call_erased,
                .assign_packed_erased_fn,
                .assign_list,
                .assign_struct,
                .store_struct,
                .store_tag,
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
                .crash,
                => unreachable,
            };
            try scopes.put(next, scope);
            at = next;
        }
    }
};

/// Builds a random procedure of nested joins that pass tags, a countdown and
/// a sum to each other. Every join's body returns the sum once the countdown
/// is over and otherwise lowers it, so every procedure ends.
const TestLoop = struct {
    store: *LirStore,
    joins: *body_clone.JoinParamIndex,
    random: std.Random,
    arena: Allocator,
    pending: std.ArrayList(Hole) = .empty,
    stmts_left: usize,
    /// The layout of the tags the joins pass on, and its variants.
    tag_layout: layout.Idx,
    variants: u16,

    const tag_count = 2;
    const Params = struct {
        id: JoinPointId,
        tags: [tag_count]LocalId,
        count: LocalId,
        sum: LocalId,
        /// Whether the code being built is in the join's body, where a jump
        /// to it may leave its parameters as they are.
        inside: bool,
    };
    /// What the code being built may read and jump to.
    const Env = struct {
        joins: []const Params,
        tags: []const LocalId,
        count: LocalId,
        sum: LocalId,
    };
    /// A statement whose code is still to be built.
    const Hole = struct { stmt: CFStmtId, env: Env, depth: usize };

    /// A program `random` picks.
    fn build(store: *LirStore, joins: *body_clone.JoinParamIndex, random: std.Random, arena: Allocator, tag_layout: layout.Idx, variants: u16) Allocator.Error!LIR.LirProcSpecId {
        var self: TestLoop = .{ .store = store, .joins = joins, .random = random, .arena = arena, .stmts_left = 24, .tag_layout = tag_layout, .variants = variants };
        const count = try self.local(.u64);
        const sum = try self.local(.u64);
        const body = try self.hole();
        try self.pending.append(arena, .{ .stmt = body, .env = .{ .joins = &.{}, .tags = &.{}, .count = count, .sum = sum }, .depth = 0 });
        while (self.pending.pop()) |next| try self.fill(next);
        const entry = try self.literal(sum, 1, try self.literal(count, 12, body));
        const proc = try store.addProcSpec(.{
            .name = store.freshSyntheticSymbol(),
            .identity = LIR.ProcIdentity.forTest(0),
            .args = .empty(),
            .body = .some(entry),
            .ret_layout = .u64,
        }, .none);
        store.getProcSpecPtr(proc).shapes.loop = true;
        return proc;
    }

    fn local(self: *TestLoop, layout_idx: layout.Idx) Allocator.Error!LocalId {
        return self.store.addLocal(.{ .layout_idx = layout_idx });
    }

    fn add(self: *TestLoop, stmt: LIR.CFStmt) Allocator.Error!CFStmtId {
        return self.store.addCFStmt(stmt, .test_fixture);
    }

    /// A statement `fill` replaces.
    fn hole(self: *TestLoop) Allocator.Error!CFStmtId {
        return self.add(.{ .jump = .{ .target = undefined } }); // `fill` replaces the statement before anything reads it
    }

    fn literal(self: *TestLoop, target: LocalId, value: i64, next: CFStmtId) Allocator.Error!CFStmtId {
        return self.add(.{ .assign_literal = .{ .target = target, .value = .{ .i64_literal = .{ .value = value, .layout_idx = .u64 } }, .next = next } });
    }

    fn fill(self: *TestLoop, at: Hole) Allocator.Error!void {
        const kind = if (at.env.joins.len == 0) 0 else if (at.depth > 7 or self.stmts_left == 0) 9 else self.random.uintLessThan(u32, 11);
        self.stmts_left -|= 1;
        const code = switch (kind) {
            0, 1 => try self.joinAt(at),
            2, 3, 4, 5 => try self.testAt(at),
            6, 7 => try self.sumAt(at),
            8 => try self.pickAt(at),
            else => try self.jumpAt(at),
        };
        self.store.getCFStmtPtr(at.stmt).* = self.store.getCFStmt(code);
    }

    fn joinAt(self: *TestLoop, at: Hole) Allocator.Error!CFStmtId {
        var params: Params = .{ .id = self.joins.freshJoinPoint(), .tags = undefined, .count = try self.local(.u64), .sum = try self.local(.u64), .inside = false };
        for (&params.tags) |*param| param.* = try self.local(self.tag_layout);
        const remainder = try self.hole();
        try self.pending.append(self.arena, .{ .stmt = remainder, .env = .{
            .joins = try std.mem.concat(self.arena, Params, &.{ at.env.joins, &.{params} }),
            .tags = at.env.tags,
            .count = at.env.count,
            .sum = at.env.sum,
        }, .depth = at.depth + 1 });
        params.inside = true;
        const lower = try self.local(.u64);
        const inner = try self.hole();
        try self.pending.append(self.arena, .{ .stmt = inner, .env = .{
            .joins = try std.mem.concat(self.arena, Params, &.{ at.env.joins, &.{params} }),
            .tags = try std.mem.concat(self.arena, LocalId, &.{ at.env.tags, &params.tags }),
            .count = lower,
            .sum = params.sum,
        }, .depth = at.depth + 1 });
        const minus_one = try self.local(.u64);
        const running = try self.literal(minus_one, -1, try self.store.addLowLevelStmt(lower, .num_int_add_wrap, &.{ params.count, minus_one }, inner, .test_fixture));
        const over = try self.add(.{ .ret = .{ .value = params.sum } });
        const zero = try self.local(.u64);
        const is_over = try self.local(.bool);
        const check = try self.add(.{ .switch_stmt = .{ .cond = is_over, .branches = try self.store.addCFSwitchBranches(&.{.{ .value = 1, .body = over }}), .default_branch = running } });
        const body = try self.literal(zero, 0, try self.store.addLowLevelStmt(is_over, .num_is_eq, &.{ params.count, zero }, check, .test_fixture));
        return self.add(.{ .join = .{
            .id = params.id,
            .params = try self.store.addLocalSpan(&.{ params.tags[0], params.count, params.tags[1], params.sum }),
            .body = body,
            .remainder = remainder,
        } });
    }

    fn testAt(self: *TestLoop, at: Hole) Allocator.Error!CFStmtId {
        const arms = [_]CFStmtId{ try self.hole(), try self.hole(), try self.hole() };
        for (arms) |arm| try self.pending.append(self.arena, .{ .stmt = arm, .env = at.env, .depth = at.depth + 1 });
        return self.testOf(at.env, arms, null);
    }

    /// Switch to one of `arms` on a tag or on where the countdown is.
    fn testOf(self: *TestLoop, env: Env, arms: [3]CFStmtId, continuation: ?CFStmtId) Allocator.Error!CFStmtId {
        const cond = try self.local(.bool);
        const branches = try self.store.addCFSwitchBranches(&.{ .{ .value = 0, .body = arms[0] }, .{ .value = 2, .body = arms[1] } });
        const check = try self.add(.{ .switch_stmt = .{ .cond = cond, .branches = branches, .default_branch = arms[2], .continuation = continuation } });
        if (env.tags.len != 0 and self.random.uintLessThan(u32, 4) != 0) {
            const tested = env.tags[self.random.uintLessThan(usize, env.tags.len)];
            return self.add(.{ .assign_ref = .{ .target = cond, .op = .discriminant(tested), .next = check } });
        }
        return self.compareAt(env, cond, check);
    }

    /// Bind a tag that switches pick, and go on with it to read.
    fn pickAt(self: *TestLoop, at: Hole) Allocator.Error!CFStmtId {
        const picked = try self.local(self.tag_layout);
        const inner = try self.hole();
        var env = at.env;
        env.tags = try std.mem.concat(self.arena, LocalId, &.{ at.env.tags, &.{picked} });
        try self.pending.append(self.arena, .{ .stmt = inner, .env = env, .depth = at.depth });
        return self.pick(at.env, picked, inner, 2);
    }

    /// A switch whose arms each write `target`, some through a switch of
    /// their own or sharing another arm's code, and all go on to `next`.
    fn pick(self: *TestLoop, env: Env, target: LocalId, next: CFStmtId, depth: usize) Allocator.Error!CFStmtId {
        var arms: [3]CFStmtId = undefined;
        for (&arms, 0..) |*arm, index| {
            arm.* = switch (self.random.uintLessThan(u32, 5)) {
                0 => if (depth == 0) try self.tag(target, next) else try self.pick(env, target, next, depth - 1),
                1 => if (index == 0) try self.tag(target, next) else arms[0],
                2 => try self.compareAt(env, target, next),
                else => try self.tag(target, next),
            };
        }
        return self.testOf(env, arms, next);
    }

    /// Bind `target` to some tag.
    fn tag(self: *TestLoop, target: LocalId, next: CFStmtId) Allocator.Error!CFStmtId {
        return self.add(.{ .assign_tag = .{ .target = target, .variant_index = 0, .discriminant = self.random.uintLessThan(u16, self.variants), .payload = null, .next = next } });
    }

    /// Bind `target` to whether the countdown is at some number.
    fn compareAt(self: *TestLoop, env: Env, target: LocalId, next: CFStmtId) Allocator.Error!CFStmtId {
        const number = try self.local(.u64);
        return self.literal(number, self.random.uintLessThan(u8, 12), try self.store.addLowLevelStmt(target, .num_is_eq, &.{ env.count, number }, next, .test_fixture));
    }

    fn sumAt(self: *TestLoop, at: Hole) Allocator.Error!CFStmtId {
        const number = try self.local(.u64);
        const scaled = try self.local(.u64);
        const sum = try self.local(.u64);
        const inner = try self.hole();
        var env = at.env;
        env.sum = sum;
        try self.pending.append(self.arena, .{ .stmt = inner, .env = env, .depth = at.depth });
        const plus = try self.store.addLowLevelStmt(sum, .num_int_add_wrap, &.{ scaled, number }, inner, .test_fixture);
        return self.literal(number, 3 + @as(i64, self.random.uintLessThan(u8, 90)), try self.store.addLowLevelStmt(scaled, .num_int_mul_wrap, &.{ at.env.sum, number }, plus, .test_fixture));
    }

    fn jumpAt(self: *TestLoop, at: Hole) Allocator.Error!CFStmtId {
        const to = at.env.joins[self.random.uintLessThan(usize, at.env.joins.len)];
        var code = try self.add(.{ .jump = .{ .target = to.id } });
        code = try self.write(to.count, at.env.count, code);
        if (!to.inside or at.env.sum != to.sum) code = try self.write(to.sum, at.env.sum, code);
        for (to.tags) |param| {
            switch (self.random.uintLessThan(u32, 10)) {
                0, 1, 2, 3 => {
                    const made = try self.local(self.tag_layout);
                    code = try self.tag(made, try self.write(param, made, code));
                },
                4, 5 => {
                    code = try self.tag(param, code);
                },
                6, 7 => {
                    const read = try self.local(self.tag_layout);
                    code = try self.write(param, read, code);
                    code = if (at.env.tags.len == 0)
                        try self.compareAt(at.env, read, code)
                    else
                        try self.add(.{ .assign_ref = .{ .target = read, .op = .local(at.env.tags[self.random.uintLessThan(usize, at.env.tags.len)]), .next = code } });
                },
                8 => {
                    const computed = try self.local(self.tag_layout);
                    code = try self.compareAt(at.env, computed, try self.write(param, computed, code));
                },
                else => if (!to.inside) {
                    code = try self.add(.{ .assign_tag = .{ .target = param, .variant_index = 0, .discriminant = 1, .payload = null, .next = code } });
                },
            }
        }
        return code;
    }

    fn write(self: *TestLoop, param: LocalId, value: LocalId, next: CFStmtId) Allocator.Error!CFStmtId {
        return self.add(.{ .set_local = .{ .target = param, .value = value, .mode = .initialize_join_param, .next = next } });
    }
};

test "splitting and pruning random loops keeps what they compute and tests no more in their passes" {
    var split_count: usize = 0;
    var tests_before: usize = 0;
    var tests_after: usize = 0;
    var scratch = body_clone.AnalysisScratch.init(testing.allocator);
    defer scratch.deinit();
    var layouts = try layout.Store.init(testing.allocator, .u64);
    defer layouts.deinit();
    const three_tags = try layouts.putTagUnion(&.{ .zst, .zst, .zst });
    for (0..3000) |seed| {
        var arena = std.heap.ArenaAllocator.init(testing.allocator);
        defer arena.deinit();
        var store = LirStore.init(testing.allocator);
        defer store.deinit();
        var joins = body_clone.JoinParamIndex.init(testing.allocator);
        defer joins.deinit();
        _ = joins.freshJoinPoint(); // `TestLoop.hole`'s target
        var prng = std.Random.DefaultPrng.init(seed);
        const proc = if (seed % 3 == 0)
            try TestLoop.build(&store, &joins, prng.random(), arena.allocator(), .bool, 2)
        else
            try TestLoop.build(&store, &joins, prng.random(), arena.allocator(), three_tags, 3);
        const before = try TestRun.of(&store, proc);
        errdefer std.debug.print("seed {d}\n", .{seed});
        const tests_named_tag = if (seed % 2 == 0) try PruneJoinParams.runProc(&store, proc, testing.allocator, null) else true;
        const pruned = try TestRun.of(&store, proc);
        try testing.expectEqual(before.value, pruned.value);
        try testing.expect(pruned.tests <= before.tests);
        const split = try KnownTagJump.runProcSplittingLoops(&store, &layouts, proc, testing.allocator, &joins, &scratch);
        const after = try TestRun.of(&store, proc);
        try testing.expectEqual(before.value, after.value);
        try testing.expect(after.tests - after.entry_tests <= pruned.tests);
        _ = try PruneJoinParams.runProc(&store, proc, testing.allocator, null);
        const finished = try TestRun.of(&store, proc);
        try testing.expectEqual(before.value, finished.value);
        try testing.expect(finished.tests <= after.tests);
        if (!split) continue;
        try testing.expect(tests_named_tag);
        split_count += 1;
        tests_before += pruned.tests;
        tests_after += after.tests;
    }
    // Enough of them split, and splitting pays where it happens.
    try testing.expect(split_count > 300);
    try testing.expect(tests_after * 10 < tests_before * 9);
}

/// Whether a loop that tests a first-pass flag after `work` other statements
/// is split.
fn splitsFlagLoop(work: usize) (TestRun.Error || error{TestExpectedEqual})!bool {
    var arena = std.heap.ArenaAllocator.init(testing.allocator);
    defer arena.deinit();
    var store = LirStore.init(testing.allocator);
    defer store.deinit();
    var joins = body_clone.JoinParamIndex.init(testing.allocator);
    defer joins.deinit();
    var scratch = body_clone.AnalysisScratch.init(testing.allocator);
    defer scratch.deinit();
    var layouts = try layout.Store.init(testing.allocator, .u64);
    defer layouts.deinit();
    var prng = std.Random.DefaultPrng.init(0);
    var code: TestLoop = .{ .store = &store, .joins = &joins, .random = prng.random(), .arena = arena.allocator(), .stmts_left = 0, .tag_layout = .bool, .variants = 2 };

    // loop(first, count): lower = count + -1; <work>; switch first {
    //     1 => { first := 0; count := lower; jump loop }
    //     else => switch lower { 0 => ret lower, else => { count := lower; jump loop } }
    // }
    const loop = joins.freshJoinPoint();
    const first = try code.local(.bool);
    const count = try code.local(.u64);
    const lower = try code.local(.u64);
    const again = try code.write(count, lower, try code.add(.{ .jump = .{ .target = loop } }));
    const done = try code.add(.{ .ret = .{ .value = lower } });
    const later = try code.add(.{ .switch_stmt = .{ .cond = lower, .branches = try store.addCFSwitchBranches(&.{.{ .value = 0, .body = done }}), .default_branch = again } });
    const no = try code.local(.bool);
    const back = try code.write(count, lower, try code.add(.{ .jump = .{ .target = loop } }));
    const was_first = try code.add(.{ .assign_tag = .{ .target = no, .variant_index = 0, .discriminant = 0, .payload = null, .next = try code.write(first, no, back) } });
    const cond = try code.local(.bool);
    const check = try code.add(.{ .switch_stmt = .{ .cond = cond, .branches = try store.addCFSwitchBranches(&.{.{ .value = 1, .body = was_first }}), .default_branch = later } });
    var body = try code.add(.{ .assign_ref = .{ .target = cond, .op = .discriminant(first), .next = check } });
    for (0..work) |_| body = try store.addLowLevelStmt(try code.local(.u64), .num_int_add_wrap, &.{ lower, lower }, body, .test_fixture);
    const minus_one = try code.local(.u64);
    body = try code.literal(minus_one, -1, try store.addLowLevelStmt(lower, .num_int_add_wrap, &.{ count, minus_one }, body, .test_fixture));

    const yes = try code.local(.bool);
    const start = try code.local(.u64);
    const enter = try code.write(first, yes, try code.write(count, start, try code.add(.{ .jump = .{ .target = loop } })));
    const entry = try code.literal(start, 9, try code.add(.{ .assign_tag = .{ .target = yes, .variant_index = 0, .discriminant = 1, .payload = null, .next = enter } }));
    const proc = try store.addProcSpec(.{
        .name = store.freshSyntheticSymbol(),
        .identity = LIR.ProcIdentity.forTest(0),
        .args = .empty(),
        .body = .some(try code.add(.{ .join = .{ .id = loop, .params = try store.addLocalSpan(&.{ first, count }), .body = body, .remainder = entry } })),
        .ret_layout = .u64,
    }, .none);
    store.getProcSpecPtr(proc).shapes.loop = true;

    const before = try TestRun.of(&store, proc);
    const split = try KnownTagJump.runProcSplittingLoops(&store, &layouts, proc, testing.allocator, &joins, &scratch);
    const after = try TestRun.of(&store, proc);
    try testing.expectEqual(before.value, after.value);
    try testing.expectEqual(split, after.tests < before.tests);
    return split;
}

test "a loop is split while saving tests matters to the length of its pass" {
    try testing.expect(try splitsFlagLoop(20));
    try testing.expect(!try splitsFlagLoop(4 * max_added_stmts_per_copy));
}

/// How a loop's first state is written.
const FirstState = enum {
    /// A computed tag.
    computed,
    /// A parameter of a join each jump to which writes the same tag.
    agreed,
};

/// The switches a two-state loop of nine passes and its finished state runs
/// before and after splitting.
fn twoStateTests(first_state: FirstState) TestRun.Error!struct { before: TestRun, after: TestRun } {
    var arena = std.heap.ArenaAllocator.init(testing.allocator);
    defer arena.deinit();
    var store = LirStore.init(testing.allocator);
    defer store.deinit();
    var joins = body_clone.JoinParamIndex.init(testing.allocator);
    defer joins.deinit();
    var scratch = body_clone.AnalysisScratch.init(testing.allocator);
    defer scratch.deinit();
    var layouts = try layout.Store.init(testing.allocator, .u64);
    defer layouts.deinit();
    var prng = std.Random.DefaultPrng.init(0);
    var code: TestLoop = .{ .store = &store, .joins = &joins, .random = prng.random(), .arena = arena.allocator(), .stmts_left = 0, .tag_layout = .bool, .variants = 2 };

    // loop(running, count): switch running {
    //     1 => { lower = count + -1; switch lower { 0 => { running := 0; jump loop } else => { running := 1; jump loop } } }
    //     else => ret count
    // }
    const loop = joins.freshJoinPoint();
    const running = try code.local(.bool);
    const count = try code.local(.u64);
    const lower = try code.local(.u64);
    var backs: [2]CFStmtId = undefined;
    for (&backs, 0..) |*back, discriminant| {
        const next = try code.local(.bool);
        const jump = try code.write(running, next, try code.write(count, lower, try code.add(.{ .jump = .{ .target = loop } })));
        back.* = try code.add(.{ .assign_tag = .{ .target = next, .variant_index = @intCast(discriminant), .discriminant = @intCast(discriminant), .payload = null, .next = jump } });
    }
    const pass = try code.add(.{ .switch_stmt = .{ .cond = lower, .branches = try store.addCFSwitchBranches(&.{.{ .value = 0, .body = backs[0] }}), .default_branch = backs[1] } });
    const minus_one = try code.local(.u64);
    const lowered = try code.literal(minus_one, -1, try store.addLowLevelStmt(lower, .num_int_add_wrap, &.{ count, minus_one }, pass, .test_fixture));
    const done = try code.add(.{ .ret = .{ .value = count } });
    const body = try code.add(.{ .switch_stmt = .{ .cond = running, .branches = try store.addCFSwitchBranches(&.{.{ .value = 1, .body = lowered }}), .default_branch = done } });

    const start = try code.local(.u64);
    const nine = try code.local(.u64);
    const is_nine = try code.local(.bool);
    const first = try code.local(.bool);
    const enter = try code.write(running, first, try code.write(count, start, try code.add(.{ .jump = .{ .target = loop } })));
    const entry = switch (first_state) {
        .computed => try store.addLowLevelStmt(first, .num_is_eq, &.{ start, nine }, enter, .test_fixture),
        .agreed => blk: {
            const ready = joins.freshJoinPoint();
            var arms: [2]CFStmtId = undefined;
            for (&arms) |*arm| {
                arm.* = try code.add(.{ .assign_tag = .{ .target = first, .variant_index = 1, .discriminant = 1, .payload = null, .next = try code.add(.{ .jump = .{ .target = ready } }) } });
            }
            const pick = try code.add(.{ .switch_stmt = .{ .cond = is_nine, .branches = try store.addCFSwitchBranches(&.{.{ .value = 1, .body = arms[0] }}), .default_branch = arms[1] } });
            break :blk try code.add(.{ .join = .{
                .id = ready,
                .params = try store.addLocalSpan(&.{first}),
                .body = enter,
                .remainder = try store.addLowLevelStmt(is_nine, .num_is_eq, &.{ start, nine }, pick, .test_fixture),
            } });
        },
    };
    const proc = try store.addProcSpec(.{
        .name = store.freshSyntheticSymbol(),
        .identity = LIR.ProcIdentity.forTest(0),
        .args = .empty(),
        .body = .some(try code.add(.{ .join = .{
            .id = loop,
            .params = try store.addLocalSpan(&.{ running, count }),
            .body = body,
            .remainder = try code.literal(start, 9, try code.literal(nine, 9, entry)),
        } })),
        .ret_layout = .u64,
    }, .none);
    store.getProcSpecPtr(proc).shapes.loop = true;

    const before = try TestRun.of(&store, proc);
    _ = try KnownTagJump.runProcSplittingLoops(&store, &layouts, proc, testing.allocator, &joins, &scratch);
    return .{ .before = before, .after = try TestRun.of(&store, proc) };
}

test "a loop entered in a computed state tests that state once" {
    const runs = try twoStateTests(.computed);
    try testing.expectEqual(runs.before.value, runs.after.value);
    try testing.expectEqual(19, runs.before.tests);
    try testing.expectEqual(10, runs.after.tests);
}

test "a loop entered in a state every path before it agrees on never tests that state" {
    const runs = try twoStateTests(.agreed);
    try testing.expectEqual(runs.before.value, runs.after.value);
    try testing.expectEqual(20, runs.before.tests);
    try testing.expectEqual(10, runs.after.tests);
}
