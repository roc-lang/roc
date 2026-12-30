//! Put the body of a join that one jump enters where that jump is, and drop a
//! join that none enters.
//!
//! A join exists so that several paths can meet. One that a single jump enters
//! only separates two halves of a straight line, and hides from later passes
//! that the statements before the jump lead to the ones in the body: a match
//! whose value reaches it through such a join does not look like the match of
//! the join the value comes from. Lowering declares one for every nested
//! expression whose alternatives all but one leave, and fusing a match with
//! what it matches leaves one for every variant that a single edge builds.
//!
//! The rewrite is exact. The jump becomes the join's body, the declaration
//! becomes its remainder, and the write that gave a parameter its value
//! becomes that parameter's definition. What follows a loop with one exit
//! comes to stand at that exit. A join stays when a parameter may be
//! uninitialized or has any other write, when any statement around it is
//! reached in two ways, and when its jump is in an arm that does not hold its
//! declaration, for a match in the body of a join that several jumps enter and
//! that is no loop: fusing such a join copies its arms, and the join in
//! question is what keeps the rest of the procedure out of them.
//!
//! Folding a match drops the arms its value rules out, and with them the only
//! jumps to the joins those arms led to. Such a join's body never runs, but a
//! pass that reads every write of a local would still count the ones in it, so
//! its declaration becomes its remainder. What the body jumps to and writes
//! is counted for no other join.

const std = @import("std");
const collections = @import("collections");
const core = @import("lir_core");
const body_clone = @import("body_clone.zig");

const LIR = core.LIR;
const LirStore = core.LirStore;
const GuardedList = LirStore.GuardedList;
const Allocator = std.mem.Allocator;
const CFStmtId = LIR.CFStmtId;
const JoinPointId = LIR.JoinPointId;
const LocalId = LIR.LocalId;

/// What a rewrite of one procedure keeps in step with its statements.
pub const Followers = struct {
    /// Receives every statement whose contents change.
    changed: *collections.DenseMap(CFStmtId, void),
    /// Loses every join that goes away.
    join_params: *body_clone.JoinParamIndex,
};

/// Inline or drop every such join of `proc_id`. Returns whether anything changed. No
/// statement or local is created: the rewrite replaces statements in place.
pub fn runProc(store: *LirStore, proc_id: LIR.LirProcSpecId, followers: ?Followers, allocator: Allocator) Allocator.Error!bool {
    const body = store.getProcSpecImmediate(proc_id).body.get() orelse return false;
    var pass = Pass.init(store, allocator);
    defer pass.deinit();
    try pass.collect(body);
    if (!pass.anyCandidate()) return false;
    try pass.countDefinitions(proc_id);
    try pass.findOnlyPaths(body);
    return try pass.rewrite(followers);
}

const Join = struct {
    stmt: CFStmtId,
    /// How many jump statements enter the join, and the last one seen.
    jumps: u32 = 0,
    jump: collections.OptionalId(CFStmtId) = .none,
    /// Whether the walk has left the join's remainder for its body.
    in_body: bool = false,
    /// Whether a jump inside the body enters the join again.
    loops: bool = false,
};

/// How a candidate's parameter is defined.
const Definition = struct {
    count: u32 = 0,
    stmt: collections.OptionalId(CFStmtId) = .none,
};

/// What holds a statement.
const Place = struct {
    /// The first statement of the innermost arm that holds it, of those in the
    /// body of a join that several jumps enter and that is no loop.
    arm: collections.OptionalId(CFStmtId) = .none,
    /// Whether the body of such a join holds it.
    shared: bool = false,
};

const Pass = struct {
    store: *LirStore,
    allocator: Allocator,
    /// Every reachable statement with its number of structural predecessors.
    preds: collections.DenseMap(CFStmtId, u32),
    order: std.ArrayList(CFStmtId) = .empty,
    joins: collections.DenseMap(JoinPointId, Join),
    join_order: std.ArrayList(JoinPointId) = .empty,
    /// The parameters of the candidate joins.
    definitions: collections.DenseMap(LocalId, Definition),
    /// Every statement exactly one path of structural edges reaches.
    only_path: collections.DenseMap(CFStmtId, Place),

    fn init(store: *LirStore, allocator: Allocator) Pass {
        return .{
            .store = store,
            .allocator = allocator,
            .preds = collections.DenseMap(CFStmtId, u32).init(allocator),
            .joins = collections.DenseMap(JoinPointId, Join).init(allocator),
            .definitions = collections.DenseMap(LocalId, Definition).init(allocator),
            .only_path = collections.DenseMap(CFStmtId, Place).init(allocator),
        };
    }

    fn deinit(self: *Pass) void {
        self.only_path.deinit();
        self.definitions.deinit();
        self.join_order.deinit(self.allocator);
        self.joins.deinit();
        self.order.deinit(self.allocator);
        self.preds.deinit();
    }

    /// Walk the procedure once, each join's remainder before its body, and the
    /// body only when a jump enters it. A jump lies in the scope of its join's
    /// declaration, so no statement that jumps to a join is reached before the
    /// join itself, and one first reached after the remainder is in the body.
    fn collect(self: *Pass, body: CFStmtId) Allocator.Error!void {
        const Step = union(enum) { visit: CFStmtId, enter_body: JoinPointId };
        var work = std.ArrayList(Step).empty;
        defer work.deinit(self.allocator);
        var successors = std.ArrayList(CFStmtId).empty;
        defer successors.deinit(self.allocator);
        try self.preds.put(body, 0);
        try work.append(self.allocator, .{ .visit = body });
        while (work.pop()) |step| {
            const stmt_id = switch (step) {
                .visit => |id| id,
                .enter_body => |id| {
                    const join = self.joins.getPtr(id).?;
                    if (join.jumps == 0) continue;
                    join.in_body = true;
                    const join_body = self.store.getCFStmtImmediate(join.stmt).join.body;
                    if (try self.arrive(join_body)) try work.append(self.allocator, .{ .visit = join_body });
                    continue;
                },
            };
            try self.order.append(self.allocator, stmt_id);
            const stmt = self.store.getCFStmtImmediate(stmt_id);
            if (stmt.* == .join) {
                const join = stmt.join;
                try self.joins.put(join.id, .{ .stmt = stmt_id });
                try self.join_order.append(self.allocator, join.id);
                try work.append(self.allocator, .{ .enter_body = join.id });
                if (try self.arrive(join.remainder)) try work.append(self.allocator, .{ .visit = join.remainder });
                continue;
            }
            if (stmt.* == .jump) {
                const target = self.joins.getPtr(stmt.jump.target).?;
                target.jumps += 1;
                target.jump = .some(stmt_id);
                if (target.in_body) target.loops = true;
                continue;
            }
            successors.clearRetainingCapacity();
            try body_clone.appendSuccessors(self.store, &successors, stmt_id, self.allocator);
            for (successors.items) |next| {
                if (try self.arrive(next)) try work.append(self.allocator, .{ .visit = next });
            }
        }
    }

    /// Count an edge into `stmt`; true for the first one.
    fn arrive(self: *Pass, stmt: CFStmtId) Allocator.Error!bool {
        const entry = try self.preds.getOrPut(stmt);
        if (entry.found_existing) {
            entry.value_ptr.* += 1;
            return false;
        }
        entry.value_ptr.* = 1;
        return true;
    }

    fn isCandidate(self: *const Pass, join: Join) bool {
        return join.jumps == 1 and !join.loops and self.store.getCFStmtImmediate(join.stmt).join.extra == .none;
    }

    fn anyCandidate(self: *const Pass) bool {
        for (self.join_order.items) |id| {
            const join = self.joins.get(id).?;
            if (join.jumps == 0 or self.isCandidate(join)) return true;
        }
        return false;
    }

    /// Record how each candidate's parameters are defined, procedure
    /// arguments included.
    fn countDefinitions(self: *Pass, proc_id: LIR.LirProcSpecId) Allocator.Error!void {
        for (self.join_order.items) |id| {
            const join = self.joins.get(id).?;
            if (!self.isCandidate(join)) continue;
            const params = self.store.getLocalSpan(self.store.getCFStmtImmediate(join.stmt).join.params);
            for (0..params.len) |index| try self.definitions.put(GuardedList.at(params, index), .{});
        }
        if (self.definitions.count() == 0) return;
        const args = self.store.getLocalSpan(self.store.getProcSpecImmediate(proc_id).args);
        for (0..args.len) |index| {
            if (self.definitions.getPtr(GuardedList.at(args, index))) |definition| definition.count += 1;
        }
        for (self.order.items) |stmt_id| {
            var noted: DefinitionsAt = .{ .definitions = &self.definitions, .stmt = stmt_id };
            body_clone.forEachStmtDef(self.store, self.store.getCFStmtImmediate(stmt_id).*, &noted, DefinitionsAt.note);
        }
    }

    const DefinitionsAt = struct {
        definitions: *collections.DenseMap(LocalId, Definition),
        stmt: CFStmtId,

        fn note(self: *DefinitionsAt, local: LocalId) void {
            const definition = self.definitions.getPtr(local) orelse return;
            definition.count += 1;
            definition.stmt = .some(self.stmt);
        }
    };

    /// Find the statements one path reaches, by following only edges into
    /// statements with a single predecessor.
    fn findOnlyPaths(self: *Pass, body: CFStmtId) Allocator.Error!void {
        const Item = struct { stmt: CFStmtId, place: Place };
        var work = std.ArrayList(Item).empty;
        defer work.deinit(self.allocator);
        var successors = std.ArrayList(CFStmtId).empty;
        defer successors.deinit(self.allocator);
        try work.append(self.allocator, .{ .stmt = body, .place = .{} });
        while (work.pop()) |item| {
            try self.only_path.put(item.stmt, item.place);
            const stmt = self.store.getCFStmtImmediate(item.stmt);
            if (stmt.* == .join) {
                const join = stmt.join;
                const facts = self.joins.get(join.id).?;
                var inside = item.place;
                if (facts.jumps > 1 and !facts.loops) inside.shared = true;
                if (facts.jumps != 0 and self.preds.get(join.body).? == 1) try work.append(self.allocator, .{ .stmt = join.body, .place = inside });
                if (self.preds.get(join.remainder).? == 1) try work.append(self.allocator, .{ .stmt = join.remainder, .place = item.place });
                continue;
            }
            successors.clearRetainingCapacity();
            try body_clone.appendSuccessors(self.store, &successors, item.stmt, self.allocator);
            const starts_arms = stmt.* == .switch_stmt and item.place.shared;
            for (successors.items) |next| {
                if (self.preds.get(next).? != 1) continue;
                var place = item.place;
                if (starts_arms) place.arm = .some(next);
                try work.append(self.allocator, .{ .stmt = next, .place = place });
            }
        }
    }

    fn rewrite(self: *Pass, followers: ?Followers) Allocator.Error!bool {
        // Every replaced declaration and jump, with the statement that takes
        // its place, which may itself be replaced.
        var replaced = collections.DenseMap(CFStmtId, CFStmtId).init(self.allocator);
        defer replaced.deinit();
        var dropped = std.ArrayList(CFStmtId).empty;
        defer dropped.deinit(self.allocator);
        for (self.join_order.items) |id| {
            const join = self.joins.get(id).?;
            if (join.jumps == 0) {
                const declaration = self.store.getCFStmtImmediate(join.stmt).join;
                if (self.preds.get(declaration.remainder).? != 1) continue;
                try replaced.put(join.stmt, declaration.remainder);
                try dropped.append(self.allocator, declaration.body);
                if (followers) |follow| follow.join_params.forget(self.store, id);
                continue;
            }
            if (!self.isCandidate(join)) continue;
            const jump = join.jump.get().?;
            const declaration = self.store.getCFStmtImmediate(join.stmt).join;
            const declared_in = self.only_path.get(join.stmt) orelse continue;
            const entered_from = self.only_path.get(jump) orelse continue;
            if (declared_in.arm != entered_from.arm) continue;
            if (!self.only_path.contains(declaration.body) or !self.only_path.contains(declaration.remainder)) continue;
            if (!self.paramsHaveOneWrite(declaration.params)) continue;
            try self.defineParams(declaration.params, followers);
            try replaced.put(join.stmt, declaration.remainder);
            try replaced.put(jump, declaration.body);
            if (followers) |follow| follow.join_params.forget(self.store, id);
        }
        if (replaced.count() == 0) return false;
        if (followers) |follow| try self.forgetJoinsIn(dropped.items, follow.join_params);
        // A statement that takes another's place is never one that is
        // replaced, so each still holds its own contents when it is copied.
        var entries = replaced.iterator();
        while (entries.next()) |entry| {
            var place = entry.value_ptr.*;
            while (replaced.get(place)) |next| place = next;
            try self.store.replaceCFStmt(entry.key_ptr.*, self.store.getCFStmt(place), self.store.stmtOrigin(place));
            if (followers) |follow| try follow.changed.put(entry.key_ptr.*, {});
        }
        return true;
    }

    /// Forget the joins that only the bodies of dropped joins declare.
    fn forgetJoinsIn(self: *const Pass, bodies: []const CFStmtId, join_params: *body_clone.JoinParamIndex) Allocator.Error!void {
        if (bodies.len == 0) return;
        var seen = collections.DenseMap(CFStmtId, void).init(self.allocator);
        defer seen.deinit();
        var work = std.ArrayList(CFStmtId).empty;
        defer work.deinit(self.allocator);
        try work.appendSlice(self.allocator, bodies);
        while (work.pop()) |stmt_id| {
            // The walk reached the statements the rest of the procedure has.
            if (self.preds.contains(stmt_id) or (try seen.getOrPut(stmt_id)).found_existing) continue;
            const stmt = self.store.getCFStmtImmediate(stmt_id);
            if (stmt.* == .join) join_params.forget(self.store, stmt.join.id);
            try body_clone.appendSuccessors(self.store, &work, stmt_id, self.allocator);
        }
    }

    /// Whether the declaration and one plain write are all that define each
    /// parameter. The join takes no parameter that may be uninitialized, so
    /// that write is on the way to its only jump.
    fn paramsHaveOneWrite(self: *const Pass, span: LIR.LocalSpan) bool {
        const params = self.store.getLocalSpan(span);
        for (0..params.len) |index| {
            const param = GuardedList.at(params, index);
            const definition = self.definitions.get(param).?;
            if (definition.count != 2) return false;
            const stmt = self.store.getCFStmtImmediate(definition.stmt.get().?).*;
            if (body_clone.definedTarget(stmt) != param) return false;
            if (stmt == .init_uninitialized) return false;
            if (stmt != .set_local) continue;
            const write = stmt.set_local;
            if (write.mode != .initialize_join_param or write.value == param) return false;
            const to = self.store.getLocal(param);
            const from = self.store.getLocal(write.value);
            if (to.layout_idx != from.layout_idx) return false;
            // A dynamic local's descriptor belongs to its writes.
            if (to.dyn != null or to.product != .none or from.dyn != null or from.product != .none) return false;
        }
        return true;
    }

    fn defineParams(self: *Pass, span: LIR.LocalSpan, followers: ?Followers) Allocator.Error!void {
        const params = self.store.getLocalSpan(span);
        for (0..params.len) |index| {
            const param = GuardedList.at(params, index);
            const stmt_id = self.definitions.get(param).?.stmt.get().?;
            const stmt = self.store.getCFStmtImmediate(stmt_id).*;
            if (stmt != .set_local) continue;
            const write = stmt.set_local;
            const definition: LIR.CFStmt = .{ .assign_ref = .{
                .target = param,
                .op = LIR.RefOp.local(write.value),
                .next = write.next,
            } };
            try self.store.replaceCFStmt(stmt_id, definition, self.store.stmtOrigin(stmt_id));
            self.store.noteStmtShapes(definition);
            if (followers) |follow| try follow.changed.put(stmt_id, {});
        }
    }
};

const testing = std.testing;

/// `join outer [n] { ret n } in <remainder>`, where the remainder reaches
/// `outer` in the way `shape` says.
const TestShape = enum {
    /// `join inner [m] { n := m; jump outer } in m := arg; jump inner`.
    chain,
    /// `if arg { n := arg; jump outer } else { n := arg; jump outer }`.
    two_jumps,
    /// `join inner [] { if arg { jump inner } else { n := arg; jump outer } } in jump inner`.
    out_of_loop,
    /// `join match [m] { if m { ret m } else { n := m; jump outer } } in if arg { m := arg; jump match } else { m := arg; jump match }`.
    out_of_arm,
    /// `join inner [m] { n := m; jump outer } in n := arg; jump outer`.
    unentered,
};

const TestResult = struct { joins: usize, jumps: usize, returned: bool };

fn testInline(shape: TestShape) Allocator.Error!TestResult {
    const allocator = testing.allocator;
    var store = LirStore.init(allocator);
    defer store.deinit();
    const arg = try store.addLocal(.{ .layout_idx = .u64 });
    const n = try store.addLocal(.{ .layout_idx = .u64 });
    const m = try store.addLocal(.{ .layout_idx = .u64 });
    const outer_id: JoinPointId = @fromBackingInt(1);
    const inner_id: JoinPointId = @fromBackingInt(2);
    const loop_id: JoinPointId = @fromBackingInt(3);
    const pass_on = struct {
        fn add(to: *LirStore, param: LocalId, value: LocalId, target: JoinPointId) Allocator.Error!CFStmtId {
            return to.addCFStmt(.{ .set_local = .{
                .target = param,
                .value = value,
                .mode = .initialize_join_param,
                .next = try to.addCFStmt(.{ .jump = .{ .target = target } }, .test_fixture),
            } }, .test_fixture);
        }
    }.add;
    const forward = if (shape == .unentered) try store.addCFStmt(.{ .join = .{
        .id = inner_id,
        .params = try store.addLocalSpan(&.{m}),
        .body = try pass_on(&store, n, m, outer_id),
        .remainder = try pass_on(&store, n, arg, outer_id),
    } }, .test_fixture) else if (shape != .chain) try pass_on(&store, n, if (shape == .out_of_arm) m else arg, outer_id) else try store.addCFStmt(.{ .join = .{
        .id = inner_id,
        .params = try store.addLocalSpan(&.{m}),
        .body = try pass_on(&store, n, m, outer_id),
        .remainder = try pass_on(&store, m, arg, inner_id),
    } }, .test_fixture);
    const remainder = switch (shape) {
        .chain, .unentered => forward,
        .two_jumps => try store.addCFStmt(.{ .switch_stmt = .{
            .cond = arg,
            .branches = try store.addCFSwitchBranches(&.{.{ .value = 0, .body = try pass_on(&store, n, arg, outer_id) }}),
            .default_branch = forward,
        } }, .test_fixture),
        .out_of_arm => try store.addCFStmt(.{ .join = .{
            .id = inner_id,
            .params = try store.addLocalSpan(&.{m}),
            .body = try store.addCFStmt(.{ .switch_stmt = .{
                .cond = m,
                .branches = try store.addCFSwitchBranches(&.{.{ .value = 0, .body = forward }}),
                .default_branch = try store.addCFStmt(.{ .ret = .{ .value = m } }, .test_fixture),
            } }, .test_fixture),
            .remainder = try store.addCFStmt(.{ .switch_stmt = .{
                .cond = arg,
                .branches = try store.addCFSwitchBranches(&.{.{ .value = 0, .body = try pass_on(&store, m, arg, inner_id) }}),
                .default_branch = try pass_on(&store, m, arg, inner_id),
            } }, .test_fixture),
        } }, .test_fixture),
        .out_of_loop => try store.addCFStmt(.{ .join = .{
            .id = loop_id,
            .params = .empty(),
            .body = try store.addCFStmt(.{ .switch_stmt = .{
                .cond = arg,
                .branches = try store.addCFSwitchBranches(&.{.{ .value = 0, .body = try store.addCFStmt(.{ .jump = .{ .target = loop_id } }, .test_fixture) }}),
                .default_branch = forward,
            } }, .test_fixture),
            .remainder = try store.addCFStmt(.{ .jump = .{ .target = loop_id } }, .test_fixture),
        } }, .test_fixture),
    };
    const body = try store.addCFStmt(.{ .join = .{
        .id = outer_id,
        .params = try store.addLocalSpan(&.{n}),
        .body = try store.addCFStmt(.{ .ret = .{ .value = n } }, .test_fixture),
        .remainder = remainder,
    } }, .test_fixture);
    const proc = try store.addProcSpec(.{
        .name = store.freshSyntheticSymbol(),
        .identity = LIR.ProcIdentity.forTest(1),
        .args = try store.addLocalSpan(&.{arg}),
        .body = .some(body),
        .ret_layout = .u64,
    }, .none);

    while (try runProc(&store, proc, null, allocator)) {}

    var result: TestResult = .{ .joins = 0, .jumps = 0, .returned = false };
    var walk = try body_clone.ReachableStmts.initWithAllocator(&store, store.getProcSpecImmediate(proc).body.get().?, allocator);
    defer walk.deinit();
    while (try walk.next()) |stmt_id| {
        const stmt = store.getCFStmtImmediate(stmt_id);
        if (stmt.* == .join) result.joins += 1;
        if (stmt.* == .jump) result.jumps += 1;
        if (stmt.* == .ret and stmt.ret.value == n) result.returned = true;
    }
    return result;
}

test "a chain of joins that one jump each enters becomes a straight line" {
    try testing.expectEqual(TestResult{ .joins = 0, .jumps = 0, .returned = true }, try testInline(.chain));
}

test "a join that two jumps enter stays" {
    try testing.expectEqual(TestResult{ .joins = 1, .jumps = 2, .returned = true }, try testInline(.two_jumps));
}

test "what follows a loop with one exit stands at that exit" {
    try testing.expectEqual(TestResult{ .joins = 1, .jumps = 2, .returned = true }, try testInline(.out_of_loop));
}

test "a join that a jump in an arm of a shared match enters stays outside the arm" {
    try testing.expectEqual(TestResult{ .joins = 2, .jumps = 3, .returned = true }, try testInline(.out_of_arm));
}

test "a join that nothing enters goes away, and what its body jumps to is entered once" {
    try testing.expectEqual(TestResult{ .joins = 0, .jumps = 0, .returned = true }, try testInline(.unentered));
}
