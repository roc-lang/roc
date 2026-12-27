//! Splits a loop whose cycle holds a branch with a `bool_likely`
//! expectation, when the uncommon arm continues the loop.
//!
//! Such a loop tests the expectation on every pass, and the arm that is
//! almost never taken rejoins the cycle, so everything that arm may do (grow
//! a list, say) is something every pass of the loop may do. The split gives
//! the common case a cycle of its own: the loop's uncommon arms, instead of
//! returning to the loop, continue in a second version of it that is the
//! loop as written.
//!
//! ```text
//! join loop(params) { body }            join rest() {
//! in remainder                  =>          join copy(params) { body' } in jump copy
//!                                       } in join loop(params) { body'' }
//!                                       in remainder
//! ```
//!
//! `body'` is `body` with every jump back to the loop going to the copy.
//! `body''` is `body` with each uncommon arm that leads back to the loop
//! replaced by a clone of that arm, and of the joins inside the body it
//! continues into, whose jumps back to the loop go to `rest`. The copy and
//! the loop are the same statements over the same parameters, and a local
//! defined only inside the body is written again on every pass before it is
//! read, so a pass that continues in either version computes what it
//! computed before. In `loop` an uncommon arm is therefore a way out, and
//! its cycle holds only what the common case runs.
//!
//! Which arm is uncommon is read from `branch_expectation.Expectations`, the
//! same statement of it the `branch_expectation` pass marks cold defaults
//! from. Only a loop that encloses no other loop is split.
const std = @import("std");
const collections = @import("collections");
const core = @import("lir_core");
const BodyClone = @import("body_clone.zig");
const BranchExpectation = @import("branch_expectation.zig");

const Allocator = std.mem.Allocator;
const LIR = core.LIR;
const LirStore = core.LirStore;
const CFStmtId = LIR.CFStmtId;
const LocalId = LIR.LocalId;
const JoinPointId = LIR.JoinPointId;
const GuardedList = LirStore.GuardedList;
const Expectations = BranchExpectation.Expectations;

/// Split every loop of one procedure that qualifies.
pub fn runProc(store: *LirStore, proc_id: LIR.LirProcSpecId, allocator: Allocator, analysis: *BodyClone.AnalysisScratch, joins: *BodyClone.JoinParamIndex) Allocator.Error!void {
    const proc_body = BodyClone.rewritableProcBody(store, proc_id) orelse return;
    // The loops split so far and their second versions. A second version is
    // its loop as written, uncommon arms included, and a split loop keeps any
    // uncommon arm whose joins declare more than their parameters; neither is
    // split again.
    var settled = collections.DenseMap(JoinPointId, void).init(allocator);
    defer settled.deinit();
    var new_locals: std.ArrayList(LocalId) = .empty;
    defer new_locals.deinit(allocator);
    var arms: std.ArrayList(CFStmtId) = .empty;
    defer arms.deinit(allocator);

    while (try findLoop(store, proc_body, allocator, analysis, &settled, &arms)) |join_stmt| {
        try splitLoop(store, proc_body, join_stmt, arms.items, allocator, analysis, joins, &settled, &new_locals);
    }

    if (new_locals.items.len == 0) return;
    const frame = store.getLocalSpan(store.getProcSpecImmediate(proc_id).frame_locals);
    var combined: std.ArrayList(LocalId) = .empty;
    defer combined.deinit(allocator);
    try combined.ensureTotalCapacityPrecise(allocator, GuardedList.borrowLen(frame) + new_locals.items.len);
    for (0..GuardedList.borrowLen(frame)) |i| combined.appendAssumeCapacity(GuardedList.at(frame, i));
    combined.appendSliceAssumeCapacity(new_locals.items);
    const frame_span = try store.addLocalSpan(combined.items);
    store.getProcSpecPtr(proc_id).frame_locals = frame_span;
}

/// The switch `stmt` is when its default arm is the uncommon one.
fn expectedSwitch(store: *const LirStore, expectations: *const Expectations, stmt: CFStmtId) ?@FieldType(LIR.CFStmt, "switch_stmt") {
    return switch (store.getCFStmtImmediate(stmt).*) {
        .switch_stmt => |sw| if (expectations.expectsBranch(store, sw)) sw else null,
        .init_uninitialized, .assign_ref, .assign_literal, .assign_call, .assign_call_erased, .assign_packed_erased_fn, .assign_low_level, .assign_list, .assign_struct, .assign_tag, .store_struct, .store_tag, .set_local, .dyn, .debug, .expect, .expect_err, .runtime_error, .comptime_exhaustiveness_failed, .incref, .decref, .decref_if_initialized, .free, .switch_initialized_payload, .str_match, .str_match_set, .join, .jump, .ret, .crash => null,
    };
}

/// Walk the statements `body` reaches without entering the uncommon arm of
/// an expected switch, appending each such switch to `switches` in the
/// order the walk meets them. Returns whether the walk meets a jump back to
/// `loop_id`.
fn walkCommonCase(
    store: *const LirStore,
    expectations: *const Expectations,
    body: CFStmtId,
    loop_id: JoinPointId,
    allocator: Allocator,
    switches: *std.ArrayList(CFStmtId),
) Allocator.Error!bool {
    var continues = false;
    var work: std.ArrayList(CFStmtId) = .empty;
    defer work.deinit(allocator);
    var visited = collections.DenseMap(CFStmtId, void).init(allocator);
    defer visited.deinit();
    try work.append(allocator, body);
    while (work.pop()) |stmt| {
        if ((try visited.getOrPut(stmt)).found_existing) continue;
        if (expectedSwitch(store, expectations, stmt)) |sw| {
            try switches.append(allocator, stmt);
            try work.append(allocator, GuardedList.at(store.getCFSwitchBranches(sw.branches), 0).body);
            continue;
        }
        switch (store.getCFStmtImmediate(stmt).*) {
            .jump => |jump| if (jump.target == loop_id) {
                continues = true;
            },
            .init_uninitialized, .assign_ref, .assign_literal, .assign_call, .assign_call_erased, .assign_packed_erased_fn, .assign_low_level, .assign_list, .assign_struct, .assign_tag, .store_struct, .store_tag, .set_local, .dyn, .debug, .expect, .expect_err, .runtime_error, .comptime_exhaustiveness_failed, .incref, .decref, .decref_if_initialized, .free, .switch_stmt, .switch_initialized_payload, .str_match, .str_match_set, .join, .ret, .crash => {},
        }
        try BodyClone.appendSuccessors(store, &work, stmt, allocator);
    }
    return continues;
}

/// A loop to split: a join that is neither split already nor a second
/// version, whose body
/// encloses no other loop and whose join declares its parameters and
/// nothing else, where the common case jumps back to the loop and so does
/// an uncommon arm. `arms` receives the expected switches of the loop's
/// common case.
fn findLoop(
    store: *LirStore,
    proc_body: CFStmtId,
    allocator: Allocator,
    analysis: *BodyClone.AnalysisScratch,
    settled: *const collections.DenseMap(JoinPointId, void),
    arms: *std.ArrayList(CFStmtId),
) Allocator.Error!?CFStmtId {
    var switches: std.ArrayList(CFStmtId) = .empty;
    defer switches.deinit(allocator);
    var expectations = try Expectations.collect(store, proc_body, allocator, &switches);
    defer expectations.deinit();
    for (switches.items) |stmt| {
        if (expectedSwitch(store, &expectations, stmt) != null) break;
    } else return null;

    var join_stmts: std.ArrayList(CFStmtId) = .empty;
    defer join_stmts.deinit(allocator);
    {
        var walk = try BodyClone.ReachableStmts.initWithScratch(store, proc_body, analysis);
        defer walk.deinit();
        while (try walk.next()) |stmt| {
            if (store.getCFStmtImmediate(stmt).* == .join) try join_stmts.append(allocator, stmt);
        }
    }

    for (join_stmts.items) |join_stmt| {
        const join = store.getCFStmtImmediate(join_stmt).join;
        if (settled.contains(join.id)) continue;
        if (join.extra != .none) continue;

        arms.clearRetainingCapacity();
        if (!try walkCommonCase(store, &expectations, join.body, join.id, allocator, arms)) continue;
        if (arms.items.len == 0) continue;
        var declared = try declaredJoins(store, join.body, allocator, analysis);
        defer declared.deinit();
        var continues = false;
        for (arms.items) |switch_stmt| {
            const arm = store.getCFStmtImmediate(switch_stmt).switch_stmt.default_branch;
            if (try armReachesLoop(store, &declared, arm, join.id, allocator)) continues = true;
        }
        if (!continues) continue;
        if (try enclosesLoop(store, &declared, analysis)) continue;
        return join_stmt;
    }
    return null;
}

/// Whether one of the joins in `declared` is a loop.
fn enclosesLoop(store: *const LirStore, declared: *collections.DenseMap(JoinPointId, CFStmtId), analysis: *BodyClone.AnalysisScratch) Allocator.Error!bool {
    var it = declared.iterator();
    while (it.next()) |entry| {
        var walk = try BodyClone.ReachableStmts.initWithScratch(store, store.getCFStmtImmediate(entry.value_ptr.*).join.body, analysis);
        defer walk.deinit();
        while (try walk.next()) |stmt| {
            const cf = store.getCFStmtImmediate(stmt);
            if (cf.* == .jump and cf.jump.target == entry.key_ptr.*) return true;
        }
    }
    return false;
}

fn splitLoop(
    store: *LirStore,
    proc_body: CFStmtId,
    join_stmt: CFStmtId,
    arms: []const CFStmtId,
    allocator: Allocator,
    analysis: *BodyClone.AnalysisScratch,
    joins: *BodyClone.JoinParamIndex,
    settled: *collections.DenseMap(JoinPointId, void),
    new_locals: *std.ArrayList(LocalId),
) Allocator.Error!void {
    const join = store.getCFStmtImmediate(join_stmt).join;
    const loop_origin = store.stmtOrigin(join_stmt);
    var origin = loop_origin;
    origin.kind = .expected_loop_split;

    // What the loop runs only after it has exited stays out of the copy:
    // both versions continue into the same statements.
    var exits: std.ArrayList(BodyClone.LoopExit) = .empty;
    defer exits.deinit(allocator);
    try BodyClone.shareLoopExits(store, join, proc_body, &joins.next_join_point, analysis, allocator, &exits, new_locals, .expected_loop_split);

    const copy_id = joins.freshJoinPoint();
    const rest_id = joins.freshJoinPoint();
    const copy_stmt = try BodyClone.cloneLoop(store, join, copy_id, proc_body, &joins.next_join_point, analysis, allocator, new_locals, exits.items, origin);
    try settled.put(copy_id, {});
    try settled.put(join.id, {});

    // The exits are declared around both versions, and the copy around the
    // loop, so the loop moves under them and the outermost declaration takes
    // its place.
    const loop_stmt = try store.addCFStmt(.{ .join = join }, loop_origin);
    const rest: LIR.CFStmt = .{ .join = .{
        .id = rest_id,
        .params = try store.addLocalSpan(&.{}),
        .body = copy_stmt,
        .remainder = loop_stmt,
    } };
    if (exits.items.len == 0) {
        try store.replaceCFStmt(join_stmt, rest, origin);
    } else {
        const rest_stmt = try store.addCFStmt(rest, origin);
        const outermost = exits.items[exits.items.len - 1];
        const inner = try BodyClone.declareLoopExits(store, exits.items[0 .. exits.items.len - 1], rest_stmt, origin);
        try store.replaceCFStmt(join_stmt, .{ .join = .{
            .id = outermost.id,
            .params = outermost.params,
            .body = outermost.body,
            .remainder = inner,
        } }, origin);
    }

    for (arms) |switch_stmt| {
        try continueArmInCopy(store, proc_body, join.body, switch_stmt, join.id, rest_id, allocator, analysis, joins, new_locals);
    }
}

/// The joins declared under `body`, each with the statement that declares it.
fn declaredJoins(store: *const LirStore, body: CFStmtId, allocator: Allocator, analysis: *BodyClone.AnalysisScratch) Allocator.Error!collections.DenseMap(JoinPointId, CFStmtId) {
    var declared = collections.DenseMap(JoinPointId, CFStmtId).init(allocator);
    errdefer declared.deinit();
    var walk = try BodyClone.ReachableStmts.initWithScratch(store, body, analysis);
    defer walk.deinit();
    while (try walk.next()) |stmt| {
        const cf = store.getCFStmtImmediate(stmt);
        if (cf.* == .join) try declared.put(cf.join.id, stmt);
    }
    return declared;
}

/// Whether control entering `arm` can jump to `loop_id`, directly or
/// through the joins in `declared`.
fn armReachesLoop(store: *const LirStore, declared: *const collections.DenseMap(JoinPointId, CFStmtId), arm: CFStmtId, loop_id: JoinPointId, allocator: Allocator) Allocator.Error!bool {
    var work: std.ArrayList(CFStmtId) = .empty;
    defer work.deinit(allocator);
    var visited = collections.DenseMap(CFStmtId, void).init(allocator);
    defer visited.deinit();
    try work.append(allocator, arm);
    while (work.pop()) |stmt| {
        if ((try visited.getOrPut(stmt)).found_existing) continue;
        const cf = store.getCFStmtImmediate(stmt);
        if (cf.* == .jump) {
            if (cf.jump.target == loop_id) return true;
            if (declared.get(cf.jump.target)) |join_stmt| try work.append(allocator, store.getCFStmtImmediate(join_stmt).join.body);
            continue;
        }
        try BodyClone.appendSuccessorsInOrder(store, &work, stmt, allocator, .{ .join_body = false });
    }
    return false;
}

/// Clones an uncommon arm together with the joins of the loop's body it
/// continues into, so that the arm's passes end in the loop's second version
/// instead of the loop.
const ArmRewriter = struct {
    loop_id: JoinPointId,
    rest_id: JoinPointId,
    /// The locals only the cloned statements define and read.
    private: *const collections.DenseMap(LocalId, void),
    /// The body's joins the arm continues into, each with its clone's id.
    continued: *const collections.DenseMap(JoinPointId, JoinPointId),
    join_map: collections.DenseMap(JoinPointId, JoinPointId),
    next_join_point: *u32,

    pub fn preserveLocal(self: *ArmRewriter, local: LocalId) bool {
        return !self.private.contains(local);
    }

    pub fn cloneRet(_: *ArmRewriter, cloner: anytype, value: LocalId, origin: LIR.StmtOrigin) Allocator.Error!CFStmtId {
        return try cloner.store.addCFStmt(.{ .ret = .{ .value = try cloner.mapLocal(value) } }, origin);
    }

    pub fn interceptStmt(self: *ArmRewriter, cloner: anytype, _: CFStmtId, stmt: LIR.CFStmt, origin: LIR.StmtOrigin) Allocator.Error!BodyClone.Intercept {
        switch (stmt) {
            .join => |s| {
                const fresh: JoinPointId = @fromBackingInt(@intCast(self.next_join_point.*));
                self.next_join_point.* += 1;
                try self.join_map.put(s.id, fresh);
                return BodyClone.Intercept.two(s.body, s.remainder);
            },
            .jump => |s| {
                const target = if (s.target == self.loop_id)
                    self.rest_id
                else
                    (self.continued.get(s.target) orelse self.join_map.get(s.target) orelse s.target);
                return .{ .done = try cloner.store.addCFStmt(.{ .jump = .{ .target = target } }, origin) };
            },
            .init_uninitialized, .assign_ref, .assign_literal, .assign_call, .assign_call_erased, .assign_packed_erased_fn, .assign_low_level, .assign_list, .assign_struct, .assign_tag, .store_struct, .store_tag, .set_local, .dyn, .debug, .expect, .expect_err, .runtime_error, .comptime_exhaustiveness_failed, .incref, .decref, .decref_if_initialized, .free, .switch_stmt, .switch_initialized_payload, .str_match, .str_match_set, .ret, .crash => return .none,
        }
    }

    pub fn finishIntercept(self: *ArmRewriter, cloner: anytype, _: CFStmtId, stmt: LIR.CFStmt, origin: LIR.StmtOrigin, cloned: []const CFStmtId) Allocator.Error!CFStmtId {
        const s = switch (stmt) {
            .join => |join| join,
            .init_uninitialized, .assign_ref, .assign_literal, .assign_call, .assign_call_erased, .assign_packed_erased_fn, .assign_low_level, .assign_list, .assign_struct, .assign_tag, .store_struct, .store_tag, .set_local, .dyn, .debug, .expect, .expect_err, .runtime_error, .comptime_exhaustiveness_failed, .incref, .decref, .decref_if_initialized, .free, .switch_stmt, .switch_initialized_payload, .str_match, .str_match_set, .jump, .ret, .crash => unreachable, // interceptStmt returns children only for join
        };
        return try cloner.store.addCFStmt(.{ .join = .{
            .id = self.join_map.get(s.id).?,
            .params = try cloner.mapLocalSpan(s.params),
            .body = cloned[0],
            .remainder = cloned[1],
            .extra = try cloner.mapJoinExtra(s.extra),
        } }, origin);
    }
};

/// Appends to `order` the joins of the loop's body an uncommon arm
/// continues into, each after the ones its own body continues into. Returns
/// false when one of them declares more than its parameters.
fn continuedJoins(
    store: *LirStore,
    declared: *const collections.DenseMap(JoinPointId, CFStmtId),
    arm: CFStmtId,
    loop_id: JoinPointId,
    allocator: Allocator,
    analysis: *BodyClone.AnalysisScratch,
    order: *std.ArrayList(JoinPointId),
) Allocator.Error!bool {
    const Frame = struct { join: ?JoinPointId, root: CFStmtId, expanded: bool };
    var stack: std.ArrayList(Frame) = .empty;
    defer stack.deinit(allocator);
    var seen = collections.DenseMap(JoinPointId, void).init(allocator);
    defer seen.deinit();
    var inside = collections.DenseMap(JoinPointId, void).init(allocator);
    defer inside.deinit();
    var targets: std.ArrayList(JoinPointId) = .empty;
    defer targets.deinit(allocator);

    try stack.append(allocator, .{ .join = null, .root = arm, .expanded = false });
    while (stack.items.len > 0) {
        const top = &stack.items[stack.items.len - 1];
        if (top.expanded) {
            if (top.join) |id| try order.append(allocator, id);
            _ = stack.pop();
            continue;
        }
        top.expanded = true;
        inside.clearRetainingCapacity();
        targets.clearRetainingCapacity();
        {
            var walk = try BodyClone.ReachableStmts.initWithScratch(store, top.root, analysis);
            defer walk.deinit();
            while (try walk.next()) |stmt| {
                switch (store.getCFStmtImmediate(stmt).*) {
                    .join => |j| try inside.put(j.id, {}),
                    .jump => |j| try targets.append(allocator, j.target),
                    .init_uninitialized, .assign_ref, .assign_literal, .assign_call, .assign_call_erased, .assign_packed_erased_fn, .assign_low_level, .assign_list, .assign_struct, .assign_tag, .store_struct, .store_tag, .set_local, .dyn, .debug, .expect, .expect_err, .runtime_error, .comptime_exhaustiveness_failed, .incref, .decref, .decref_if_initialized, .free, .switch_stmt, .switch_initialized_payload, .str_match, .str_match_set, .ret, .crash => {},
                }
            }
        }
        for (targets.items) |target| {
            if (target == loop_id or inside.contains(target)) continue;
            // A join declared outside the body is where both versions of
            // the loop leave it.
            const join_stmt = declared.get(target) orelse continue;
            if ((try seen.getOrPut(target)).found_existing) continue;
            const join = store.getCFStmtImmediate(join_stmt).join;
            if (join.extra != .none) return false;
            try stack.append(allocator, .{ .join = target, .root = join.body, .expanded = false });
        }
    }
    return true;
}

/// Replace the uncommon arm of `switch_stmt`, when it leads back to the
/// loop, with a clone of it that continues in the loop's second version.
fn continueArmInCopy(
    store: *LirStore,
    proc_body: CFStmtId,
    body: CFStmtId,
    switch_stmt: CFStmtId,
    loop_id: JoinPointId,
    rest_id: JoinPointId,
    allocator: Allocator,
    analysis: *BodyClone.AnalysisScratch,
    joins: *BodyClone.JoinParamIndex,
    new_locals: *std.ArrayList(LocalId),
) Allocator.Error!void {
    var declared = try declaredJoins(store, body, allocator, analysis);
    defer declared.deinit();
    const arm = store.getCFStmtImmediate(switch_stmt).switch_stmt.default_branch;
    if (!try armReachesLoop(store, &declared, arm, loop_id, allocator)) return;

    var order: std.ArrayList(JoinPointId) = .empty;
    defer order.deinit(allocator);
    if (!try continuedJoins(store, &declared, arm, loop_id, allocator, analysis, &order)) return;
    var continued = collections.DenseMap(JoinPointId, JoinPointId).init(allocator);
    defer continued.deinit();
    for (order.items) |id| try continued.put(id, joins.freshJoinPoint());

    // The clone makes its own every local that only the cloned statements
    // define and read. Every other local keeps its slot: on a pass through
    // the clone the statements it was cloned from do not run.
    var private = collections.DenseMap(LocalId, void).init(allocator);
    defer private.deinit();
    {
        var defs = collections.DenseMap(LocalId, u32).init(allocator);
        defer defs.deinit();
        var reads = collections.DenseMap(LocalId, u32).init(allocator);
        defer reads.deinit();
        try addCounts(&defs, try BodyClone.countReachableDefsWithScratch(store, arm, analysis));
        try addCounts(&reads, try BodyClone.countReachableReadsWithScratch(store, arm, analysis));
        for (order.items) |id| {
            const root = store.getCFStmtImmediate(declared.get(id).?).join.body;
            try addCounts(&defs, try BodyClone.countReachableDefsWithScratch(store, root, analysis));
            try addCounts(&reads, try BodyClone.countReachableReadsWithScratch(store, root, analysis));
        }
        var proc_defs = try BodyClone.countReachableDefsWithScratch(store, proc_body, analysis);
        defer proc_defs.deinit();
        var proc_reads = try BodyClone.countReachableReadsWithScratch(store, proc_body, analysis);
        defer proc_reads.deinit();
        var it = defs.iterator();
        while (it.next()) |entry| {
            const local = entry.key_ptr.*;
            if (entry.value_ptr.* == proc_defs.get(local) and (reads.get(local) orelse 0) == proc_reads.get(local)) {
                try private.put(local, {});
            }
        }
    }

    var cloner = try BodyClone.BodyCloner(ArmRewriter).initWithAllocator(store, .{
        .loop_id = loop_id,
        .rest_id = rest_id,
        .private = &private,
        .continued = &continued,
        .join_map = collections.DenseMap(JoinPointId, JoinPointId).init(allocator),
        .next_join_point = &joins.next_join_point,
    }, allocator);
    defer cloner.deinit();
    defer cloner.rewriter.join_map.deinit();

    var origin = store.stmtOrigin(switch_stmt);
    origin.kind = .expected_loop_split;
    var head = try cloner.cloneStmt(arm);
    var index = order.items.len;
    while (index > 0) {
        index -= 1;
        const id = order.items[index];
        const join = store.getCFStmtImmediate(declared.get(id).?).join;
        const cloned_body = try cloner.cloneStmt(join.body);
        head = try store.addCFStmt(.{ .join = .{
            .id = continued.get(id).?,
            .params = try cloner.mapLocalSpan(join.params),
            .body = cloned_body,
            .remainder = head,
        } }, origin);
    }
    try new_locals.appendSlice(allocator, cloner.new_locals.items);
    const rewritten = store.getCFStmtPtr(switch_stmt);
    rewritten.switch_stmt.default_branch = head;
    // The arm no longer reaches a suffix the branch for the common case
    // reaches.
    rewritten.switch_stmt.continuation = null;
}

fn addCounts(total: *collections.DenseMap(LocalId, u32), counted: BodyClone.ReadCounts) Allocator.Error!void {
    var counts = counted;
    defer counts.deinit();
    var it = counts.counts.iterator();
    while (it.next()) |entry| {
        if (entry.value_ptr.* == 0) continue;
        const slot = try total.getOrPut(entry.key_ptr.*);
        slot.value_ptr.* = if (slot.found_existing) slot.value_ptr.* + entry.value_ptr.* else entry.value_ptr.*;
    }
}
