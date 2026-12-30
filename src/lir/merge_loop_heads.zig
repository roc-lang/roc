//! Gives a loop and the loop its body starts with one head.
//!
//! An iterator step that skips items with a loop of its own, inlined into the
//! loop consuming the iterator, begins the consuming loop's body: the inner
//! loop takes over the state where the outer one left it, and hands it back
//! when it has found an item. A hand-written loop has one head, which an item
//! that is skipped and an item that is used both go back to. With two heads
//! the state is held twice, once for each loop, and moved between them on
//! every pass.
//!
//! The rewrite applies when each parameter of the inner loop starts as a
//! parameter of the outer one, so entering the inner loop computes nothing. A
//! jump to the outer loop then writes the inner loop's parameters itself, and
//! a jump to the inner loop goes to the outer loop's head with the rest of the
//! outer loop's parameters unchanged. An inner loop with a starting value of
//! its own, like the index of a nested loop over columns, keeps its head.

const std = @import("std");
const collections = @import("collections");
const core = @import("lir_core");
const BodyClone = @import("body_clone.zig");

const LIR = core.LIR;
const LirStore = core.LirStore;
const GuardedList = collections.GuardedList;
const Allocator = std.mem.Allocator;
const CFStmtId = LIR.CFStmtId;
const LocalId = LIR.LocalId;

/// Merge the head of every loop among the `join` statements `joins` with the
/// head of the loop its body starts with. Nothing jumps to a loop that merged
/// into another, so a later turn of it changes nothing.
pub fn runJoins(store: *LirStore, proc: LIR.LirProcSpecId, joins: []const CFStmtId, allocator: Allocator) Allocator.Error!void {
    var new_locals = std.ArrayList(LocalId).empty;
    defer new_locals.deinit(allocator);
    for (joins) |outer| {
        // The merged loop's body can start with a loop in turn.
        while (try mergeHeads(store, outer, allocator, &new_locals)) {}
    }
    try BodyClone.addFrameLocals(store, proc, new_locals.items, allocator);
}

/// A parameter of the outer loop.
const OuterParam = struct {
    local: LocalId,
    /// Whether anything but the inner loop's entry reads it.
    read: bool = false,
};

/// A copy of a parameter of the outer loop that the inner loop's entry makes.
const EntryCopy = struct {
    stmt: CFStmtId,
    local: LocalId,
    param: usize,
    /// Whether anything but the entry reads it.
    read: bool = false,
};

const Merge = struct {
    store: *LirStore,
    outer_id: LIR.JoinPointId,
    inner_id: LIR.JoinPointId,
    params: []OuterParam,
    /// The inner loop's parameters, and the outer parameter each starts as.
    inner_params: []LocalId,
    starts: []usize,
    /// Writes to parameters of the outer loop.
    writes: std.ArrayList(CFStmtId) = .empty,
    /// Jumps to the inner loop, from its own body.
    inner_jumps: std.ArrayList(CFStmtId) = .empty,
    outer_repeats: bool = false,
    /// The statements that enter the inner loop.
    entry: std.ArrayList(CFStmtId) = .empty,
    copies: std.ArrayList(EntryCopy) = .empty,

    fn outerIndex(self: *const Merge, local: LocalId) ?usize {
        for (self.params, 0..) |param, index| if (param.local == local) return index;
        return null;
    }

    fn noteRead(self: *Merge, local: LocalId) void {
        if (self.outerIndex(local)) |index| self.params[index].read = true;
        for (self.copies.items) |*copy| if (copy.local == local) {
            copy.read = true;
            self.params[copy.param].read = true;
        };
    }

    fn isParam(self: *const Merge, local: LocalId) bool {
        return self.outerIndex(local) != null or std.mem.findScalar(LocalId, self.inner_params, local) != null;
    }

    /// Whether `write`, to a parameter of the outer loop, leads straight to
    /// the jump, and nothing on the way reads a parameter of the inner loop.
    /// The merged loop writes those parameters here too, and such a read is of
    /// the value the parameter had before.
    fn canWriteInnerAt(self: *Merge, write: CFStmtId) bool {
        const Reads = struct {
            inner_params: []const LocalId,
            found: bool = false,

            fn note(reads: *@This(), local: LocalId) void {
                if (std.mem.findScalar(LocalId, reads.inner_params, local) != null) reads.found = true;
            }
        };
        var reads: Reads = .{ .inner_params = self.inner_params };
        var at = self.store.getCFStmt(write).set_local.next;
        while (true) {
            const stmt = self.store.getCFStmt(at);
            at = switch (stmt) {
                inline .set_local, .init_uninitialized, .assign_ref, .assign_literal, .assign_call, .assign_call_erased, .assign_packed_erased_fn, .assign_low_level, .assign_list, .assign_struct, .assign_tag, .store_struct, .store_tag, .debug, .expect, .incref, .decref, .decref_if_initialized, .free, .dyn => |linear| linear.next,
                .jump => |jump| return jump.target == self.outer_id,
                .expect_err, .runtime_error, .comptime_exhaustiveness_failed, .switch_stmt, .switch_initialized_payload, .str_match, .str_match_set, .join, .ret, .crash => return false,
            };
            BodyClone.forEachStmtRead(self.store, stmt, &reads, Reads.note);
            if (reads.found) return false;
        }
    }

    /// Collect the writes and jumps to rewrite that `walk` reaches past the
    /// inner loop's entry. Returns false when one of them cannot be rewritten.
    fn collect(self: *Merge, walk: *BodyClone.ReachableStmts, inside: bool, arena: Allocator) Allocator.Error!bool {
        while (try walk.next()) |id| {
            if (std.mem.findScalar(CFStmtId, self.entry.items, id) != null) continue;
            const stmt = self.store.getCFStmt(id);
            switch (stmt) {
                .set_local => |write| if (self.isParam(write.target)) {
                    // One parameter written straight into another would read
                    // what an earlier write of the same jump left there.
                    if (write.mode != .initialize_join_param or self.isParam(write.value)) return false;
                    if (self.outerIndex(write.target) != null) {
                        if (!self.canWriteInnerAt(id)) return false;
                        try self.writes.append(arena, id);
                    }
                },
                .jump => |jump| if (jump.target == self.inner_id) {
                    try self.inner_jumps.append(arena, id);
                } else if (inside and jump.target == self.outer_id) {
                    self.outer_repeats = true;
                },
                .init_uninitialized, .assign_ref, .assign_literal, .assign_call, .assign_call_erased, .assign_packed_erased_fn, .assign_low_level, .assign_list, .assign_struct, .assign_tag, .dyn, .store_struct, .store_tag, .debug, .expect, .expect_err, .runtime_error, .comptime_exhaustiveness_failed, .incref, .decref, .decref_if_initialized, .free, .switch_stmt, .switch_initialized_payload, .str_match, .str_match_set, .join, .ret, .crash => {},
            }
            if (inside) BodyClone.forEachStmtRead(self.store, stmt, self, noteRead);
        }
        return true;
    }
};

fn spanLocals(store: *const LirStore, span: LIR.LocalSpan, allocator: Allocator) Allocator.Error![]LocalId {
    const locals = store.getLocalSpan(span);
    const out = try allocator.alloc(LocalId, locals.len);
    for (out, 0..) |*local, index| local.* = GuardedList.at(locals, index);
    return out;
}

/// The first loop at the head of `body` whose entry only passes values on, and
/// what leads to it: copies of values, and joins whose remainder holds it.
fn innerLoop(store: *const LirStore, body: CFStmtId) ?struct { stmt: CFStmtId, before: ?CFStmtId } {
    var before: ?CFStmtId = null;
    var at = body;
    while (true) {
        switch (store.getCFStmt(at)) {
            .assign_ref => |read| {
                if (read.op.kind != .local) return null;
                before = at;
                at = read.next;
            },
            .join => |join| {
                if (join.params.len != 0 and join.extra == .none) {
                    var entry = join.remainder;
                    while (true) switch (store.getCFStmt(entry)) {
                        .assign_ref => |read| if (read.op.kind == .local) {
                            entry = read.next;
                        } else break,
                        .set_local => |write| entry = write.next,
                        .jump => |jump| if (jump.target == join.id) return .{ .stmt = at, .before = before } else break,
                        .init_uninitialized, .assign_literal, .assign_call, .assign_call_erased, .assign_packed_erased_fn, .assign_low_level, .assign_list, .assign_struct, .assign_tag, .dyn, .store_struct, .store_tag, .debug, .expect, .expect_err, .runtime_error, .comptime_exhaustiveness_failed, .incref, .decref, .decref_if_initialized, .free, .switch_stmt, .switch_initialized_payload, .str_match, .str_match_set, .join, .ret, .crash => break,
                    };
                }
                before = at;
                at = join.remainder;
            },
            .init_uninitialized, .assign_literal, .assign_call, .assign_call_erased, .assign_packed_erased_fn, .assign_low_level, .assign_list, .assign_struct, .assign_tag, .set_local, .dyn, .store_struct, .store_tag, .debug, .expect, .expect_err, .runtime_error, .comptime_exhaustiveness_failed, .incref, .decref, .decref_if_initialized, .free, .switch_stmt, .switch_initialized_payload, .str_match, .str_match_set, .jump, .ret, .crash => return null,
        }
    }
}

fn mergeHeads(store: *LirStore, outer_stmt: CFStmtId, allocator: Allocator, new_locals: *std.ArrayList(LocalId)) Allocator.Error!bool {
    const outer = store.getCFStmt(outer_stmt).join;
    if (outer.params.len == 0 or outer.extra != .none) return false;
    const found = innerLoop(store, outer.body) orelse return false;
    const inner = store.getCFStmt(found.stmt).join;

    var arena_state = collections.SingleThreadArena.init(allocator);
    defer arena_state.deinit();
    const arena = arena_state.allocator();
    const outer_locals = try spanLocals(store, outer.params, arena);
    const params = try arena.alloc(OuterParam, outer_locals.len);
    for (params, outer_locals) |*param, local| param.* = .{ .local = local };
    const inner_params = try spanLocals(store, inner.params, arena);
    const starts = try arena.alloc(?usize, inner_params.len);
    @memset(starts, null);
    var merge: Merge = .{
        .store = store,
        .outer_id = outer.id,
        .inner_id = inner.id,
        .params = params,
        .inner_params = inner_params,
        .starts = try arena.alloc(usize, inner_params.len),
    };

    // The inner loop's entry only passes parameters of the outer one on.
    var entry = inner.remainder;
    while (true) switch (store.getCFStmt(entry)) {
        .assign_ref => |read| {
            if (read.op.kind != .local) return false;
            try merge.entry.append(arena, entry);
            const param = merge.outerIndex(BodyClone.refOpSource(read.op)) orelse return false;
            try merge.copies.append(arena, .{ .stmt = entry, .local = read.target, .param = param });
            entry = read.next;
        },
        .set_local => |write| {
            const slot = std.mem.findScalar(LocalId, inner_params, write.target) orelse return false;
            if (write.mode != .initialize_join_param or starts[slot] != null) return false;
            starts[slot] = merge.outerIndex(write.value) orelse for (merge.copies.items) |copy| {
                if (copy.local == write.value) break copy.param;
            } else return false;
            try merge.entry.append(arena, entry);
            entry = write.next;
        },
        .jump => |jump| {
            if (jump.target != inner.id) return false;
            try merge.entry.append(arena, entry);
            break;
        },
        .init_uninitialized, .assign_literal, .assign_call, .assign_call_erased, .assign_packed_erased_fn, .assign_low_level, .assign_list, .assign_struct, .assign_tag, .dyn, .store_struct, .store_tag, .debug, .expect, .expect_err, .runtime_error, .comptime_exhaustiveness_failed, .incref, .decref, .decref_if_initialized, .free, .switch_stmt, .switch_initialized_payload, .str_match, .str_match_set, .join, .ret, .crash => return false,
    };
    for (merge.starts, starts) |*start, param| start.* = param orelse return false;

    var walk = try BodyClone.ReachableStmts.initWithAllocator(store, outer.body, arena);
    defer walk.deinit();
    if (!try merge.collect(&walk, true, arena)) return false;
    if (!merge.outer_repeats or merge.inner_jumps.items.len == 0) return false;
    // The same walk goes on, so a statement both share is collected once.
    try walk.work.append(walk.allocator, outer.remainder);
    if (!try merge.collect(&walk, false, arena)) return false;

    // A parameter only the inner loop's entry read is gone.
    var kept = std.ArrayList(LocalId).empty;
    for (params) |param| if (param.read) try kept.append(arena, param.local);

    for (merge.writes.items) |id| {
        const write = store.getCFStmt(id).set_local;
        const origin = store.stmtOrigin(id);
        const index = merge.outerIndex(write.target).?;
        var next = write.next;
        for (inner_params, merge.starts) |param, start| {
            if (start != index) continue;
            next = try store.addCFStmt(.{ .set_local = .{
                .target = param,
                .value = write.value,
                .mode = .initialize_join_param,
                .next = next,
            } }, origin);
        }
        if (params[index].read) next = try store.addCFStmt(.{ .set_local = .{
            .target = write.target,
            .value = write.value,
            .mode = write.mode,
            .next = next,
        } }, origin);
        try store.replaceCFStmt(id, store.getCFStmt(next), origin);
    }
    for (merge.inner_jumps.items) |id| {
        const origin = store.stmtOrigin(id);
        var next = try store.addCFStmt(.{ .jump = .{ .target = outer.id } }, origin);
        for (kept.items) |param| {
            const value = try store.addLocal(.{ .layout_idx = store.getLocal(param).layout_idx });
            try new_locals.append(allocator, value);
            const write = try store.addCFStmt(.{ .set_local = .{ .target = param, .value = value, .mode = .initialize_join_param, .next = next } }, origin);
            next = try store.addCFStmt(.{ .assign_ref = .{ .target = value, .op = .local(param), .next = write } }, origin);
        }
        try store.replaceCFStmt(id, store.getCFStmt(next), origin);
    }
    try kept.appendSlice(arena, inner_params);
    // What the inner loop's body reads of the outer loop's parameters stays at
    // the head, where they hold what they held when the inner loop began.
    var body = inner.body;
    for (merge.copies.items) |copy| {
        if (!copy.read) continue;
        store.getCFStmtPtr(copy.stmt).assign_ref.next = body;
        body = copy.stmt;
    }
    var merged = outer;
    merged.params = try store.addLocalSpan(kept.items);
    if (found.before) |last| switch (store.getCFStmtPtr(last).*) {
        .assign_ref => |*read| read.next = body,
        .join => |*join| join.remainder = body,
        .init_uninitialized, .assign_literal, .assign_call, .assign_call_erased, .assign_packed_erased_fn, .assign_low_level, .assign_list, .assign_struct, .assign_tag, .set_local, .dyn, .store_struct, .store_tag, .debug, .expect, .expect_err, .runtime_error, .comptime_exhaustiveness_failed, .incref, .decref, .decref_if_initialized, .free, .switch_stmt, .switch_initialized_payload, .str_match, .str_match_set, .jump, .ret, .crash => unreachable, // innerLoop passes only copies and joins
    } else merged.body = body;
    try store.replaceCFStmt(outer_stmt, .{ .join = merged }, store.stmtOrigin(outer_stmt));
    return true;
}

const testing = std.testing;
const TestRun = @import("split_loops.zig").TestRun;

/// Builds a random loop whose body starts with another loop. Both count down
/// the same fuel, so every procedure ends, and what one returns depends on
/// every parameter.
const TestLoops = struct {
    store: *LirStore,
    random: std.Random,
    arena: Allocator,
    outer_id: LIR.JoinPointId,
    inner_id: LIR.JoinPointId,
    outer: []LocalId,
    inner: []LocalId,
    /// What the inner loop's body can read besides its parameters.
    copies: []LocalId,
    /// Whether a jump computes each value right before writing it, so a value
    /// can be read after another parameter was written.
    interleaves: bool,

    /// One statement of a straight run of them, in the order they run.
    const Line = union(enum) {
        literal: struct { target: LocalId, value: i64 },
        copy: struct { target: LocalId, source: LocalId },
        op: struct { target: LocalId, op: LIR.LowLevel, args: [2]LocalId },
        write: struct { param: LocalId, value: LocalId },
    };

    fn local(self: *TestLoops) Allocator.Error!LocalId {
        return self.store.addLocal(.{ .layout_idx = .u64 });
    }

    fn run(self: *TestLoops, lines: []const Line, end: CFStmtId) Allocator.Error!CFStmtId {
        var next = end;
        var index = lines.len;
        while (index > 0) {
            index -= 1;
            next = switch (lines[index]) {
                .literal => |line| try self.store.addCFStmt(.{ .assign_literal = .{ .target = line.target, .value = .{ .i64_literal = .{ .value = line.value, .layout_idx = .u64 } }, .next = next } }, .test_fixture),
                .copy => |line| try self.store.addCFStmt(.{ .assign_ref = .{ .target = line.target, .op = .local(line.source), .next = next } }, .test_fixture),
                .op => |line| try self.store.addLowLevelStmt(line.target, line.op, &line.args, next, .test_fixture),
                .write => |line| try self.store.addCFStmt(.{ .set_local = .{ .target = line.param, .value = line.value, .mode = .initialize_join_param, .next = next } }, .test_fixture),
            };
        }
        return next;
    }

    /// Something the inner loop's body can read, or what two such give.
    fn value(self: *TestLoops, lines: *std.ArrayList(Line)) Allocator.Error!LocalId {
        const params = [_][]const LocalId{ self.inner, self.inner, self.outer };
        const pick = self.random.uintLessThan(usize, 5);
        if (pick == 3 and self.copies.len != 0) return self.copies[self.random.uintLessThan(usize, self.copies.len)];
        const target = try self.local();
        if (pick < 3) {
            const from = params[pick];
            try lines.append(self.arena, .{ .copy = .{ .target = target, .source = from[self.random.uintLessThan(usize, from.len)] } });
            return target;
        }
        const args = [2]LocalId{ try self.local(), try self.local() };
        for (args) |arg| try lines.append(self.arena, .{ .copy = .{ .target = arg, .source = self.inner[self.random.uintLessThan(usize, self.inner.len)] } });
        try lines.append(self.arena, .{ .op = .{ .target = target, .op = if (self.random.boolean()) .num_int_mul_wrap else .num_int_add_wrap, .args = args } });
        return target;
    }

    /// Go back to one of the loops, whose first parameter is the fuel.
    fn again(self: *TestLoops, params: []const LocalId, id: LIR.JoinPointId, fuel: LocalId) Allocator.Error!CFStmtId {
        var lines = std.ArrayList(Line).empty;
        if (self.interleaves) {
            for (params, 0..) |param, index| {
                const given = if (index == 0) fuel else try self.value(&lines);
                try lines.append(self.arena, .{ .write = .{ .param = param, .value = given } });
            }
            return self.run(lines.items, try self.store.addCFStmt(.{ .jump = .{ .target = id } }, .test_fixture));
        }
        const values = try self.arena.alloc(LocalId, params.len);
        for (values, 0..) |*slot, index| slot.* = if (index == 0) fuel else try self.value(&lines);
        for (params, values) |param, given| try lines.append(self.arena, .{ .write = .{ .param = param, .value = given } });
        return self.run(lines.items, try self.store.addCFStmt(.{ .jump = .{ .target = id } }, .test_fixture));
    }

    const Built = struct {
        proc: LIR.LirProcSpecId,
        /// How many loops there are after merging, when the shape decides it.
        merged_loops: ?usize,
    };

    fn build(store: *LirStore, joins: *BodyClone.JoinParamIndex, random: std.Random, arena: Allocator) Allocator.Error!Built {
        var self: TestLoops = .{
            .store = store,
            .random = random,
            .arena = arena,
            .outer_id = joins.freshJoinPoint(),
            .inner_id = joins.freshJoinPoint(),
            .outer = try arena.alloc(LocalId, 1 + random.uintLessThan(usize, 4)),
            .inner = try arena.alloc(LocalId, 1 + random.uintLessThan(usize, 4)),
            .copies = try arena.alloc(LocalId, random.uintLessThan(usize, 3)),
            .interleaves = random.uintLessThan(u8, 4) == 0,
        };
        for ([_][]LocalId{ self.outer, self.inner, self.copies }) |locals| for (locals) |*slot| {
            slot.* = try self.local();
        };

        // The inner loop starts from copies of the outer one's parameters or
        // from the parameters themselves.
        var entry = std.ArrayList(Line).empty;
        for (self.copies) |copy| try entry.append(arena, .{ .copy = .{ .target = copy, .source = self.outer[random.uintLessThan(usize, self.outer.len)] } });
        // The parameter that starts as something else, if there is one.
        const own = if (self.inner.len == 1 or random.uintLessThan(u32, 4) != 0) self.inner.len else 1 + random.uintLessThan(usize, self.inner.len - 1);
        for (self.inner, 0..) |param, index| {
            const from = if (index == 0) 0 else random.uintLessThan(usize, self.outer.len);
            const start = if (index != own and random.boolean()) self.outer[from] else try self.local();
            if (index == own) {
                try entry.append(arena, .{ .literal = .{ .target = start, .value = 3 } });
            } else if (start != self.outer[from]) {
                try entry.append(arena, .{ .copy = .{ .target = start, .source = self.outer[from] } });
            }
            try entry.append(arena, .{ .write = .{ .param = param, .value = start } });
        }

        // Out of fuel, the loops return a value made of everything.
        var last = std.ArrayList(Line).empty;
        const seven = try self.local();
        try last.append(arena, .{ .literal = .{ .target = seven, .value = 7 } });
        var result = seven;
        for ([_][]LocalId{ self.outer, self.inner, self.copies }) |locals| for (locals) |read| {
            const scaled = try self.local();
            const sum = try self.local();
            try last.append(arena, .{ .op = .{ .target = scaled, .op = .num_int_mul_wrap, .args = .{ result, seven } } });
            try last.append(arena, .{ .op = .{ .target = sum, .op = .num_int_add_wrap, .args = .{ scaled, read } } });
            result = sum;
        };
        const over = try self.run(last.items, try store.addCFStmt(.{ .ret = .{ .value = result } }, .test_fixture));

        const spent = [2]LocalId{ try self.local(), try self.local() };
        const minus_one = try self.local();
        const zero = try self.local();
        const is_over = try store.addLocal(.{ .layout_idx = .bool });
        const is_equal = try store.addLocal(.{ .layout_idx = .bool });
        const again_inner = try self.again(self.inner, self.inner_id, spent[1]);
        const again_outer = try self.again(self.outer, self.outer_id, spent[1]);
        var choice = std.ArrayList(Line).empty;
        try choice.append(arena, .{ .literal = .{ .target = minus_one, .value = -1 } });
        try choice.append(arena, .{ .op = .{ .target = spent[1], .op = .num_int_add_wrap, .args = .{ spent[0], minus_one } } });
        // Which loop goes on depends on where the fuel is.
        const at = try self.local();
        try choice.append(arena, .{ .literal = .{ .target = at, .value = 1 + random.uintLessThan(u8, 9) } });
        try choice.append(arena, .{ .op = .{ .target = is_equal, .op = .num_is_eq, .args = .{ spent[0], at } } });
        const go_on = try self.run(choice.items, try store.addCFStmt(.{ .switch_stmt = .{
            .cond = is_equal,
            .branches = try store.addCFSwitchBranches(&.{.{ .value = @intFromBool(random.boolean()), .body = again_inner }}),
            .default_branch = again_outer,
        } }, .test_fixture));
        const check = try store.addCFStmt(.{ .switch_stmt = .{
            .cond = is_over,
            .branches = try store.addCFSwitchBranches(&.{.{ .value = 1, .body = over }}),
            .default_branch = go_on,
        } }, .test_fixture);
        const inner_body = try self.run(&.{
            .{ .copy = .{ .target = spent[0], .source = self.inner[0] } },
            .{ .literal = .{ .target = zero, .value = 0 } },
            .{ .op = .{ .target = is_over, .op = .num_is_eq, .args = .{ spent[0], zero } } },
        }, check);
        const enter = try store.addCFStmt(.{ .jump = .{ .target = self.inner_id } }, .test_fixture);
        var outer_body = try store.addCFStmt(.{ .join = .{
            .id = self.inner_id,
            .params = try store.addLocalSpan(self.inner),
            .body = inner_body,
            .remainder = try self.run(entry.items, enter),
        } }, .test_fixture);
        // A join both loops can jump to may come before the inner loop.
        if (random.boolean()) outer_body = try store.addCFStmt(.{ .join = .{
            .id = joins.freshJoinPoint(),
            .params = .empty(),
            .body = try store.addCFStmt(.{ .ret = .{ .value = self.outer[0] } }, .test_fixture),
            .remainder = outer_body,
        } }, .test_fixture);

        var start = std.ArrayList(Line).empty;
        for (self.outer, 0..) |param, index| {
            const given = try self.local();
            try start.append(arena, .{ .literal = .{ .target = given, .value = if (index == 0) 9 else random.uintLessThan(u8, 100) } });
            try start.append(arena, .{ .write = .{ .param = param, .value = given } });
        }
        const loop = try store.addCFStmt(.{ .join = .{
            .id = self.outer_id,
            .params = try store.addLocalSpan(self.outer),
            .body = outer_body,
            .remainder = try self.run(start.items, try store.addCFStmt(.{ .jump = .{ .target = self.outer_id } }, .test_fixture)),
        } }, .test_fixture);
        // An inner loop with a start of its own keeps its head, and so does one
        // whose parameters a jump reads between its writes.
        const merged_loops: ?usize = if (own != self.inner.len) 2 else if (self.interleaves) null else 1;
        return .{ .merged_loops = merged_loops, .proc = try store.addProcSpec(.{
            .name = store.freshSyntheticSymbol(),
            .identity = LIR.ProcIdentity.forTest(0),
            .args = .empty(),
            .body = .some(loop),
            .ret_layout = .u64,
        }, .none) };
    }
};

test "merging random loop heads keeps what the loops compute" {
    for (0..2000) |seed| {
        errdefer std.debug.print("seed {d}\n", .{seed});
        var arena = std.heap.ArenaAllocator.init(testing.allocator);
        defer arena.deinit();
        var store = LirStore.init(testing.allocator);
        defer store.deinit();
        var joins = BodyClone.JoinParamIndex.init(testing.allocator);
        defer joins.deinit();
        var prng = std.Random.DefaultPrng.init(seed);
        const built = try TestLoops.build(&store, &joins, prng.random(), arena.allocator());
        const proc = built.proc;
        const before = try TestRun.of(&store, proc);
        const loop = store.getProcSpecImmediate(proc).body.get().?;
        try runJoins(&store, proc, &.{loop}, testing.allocator);
        const after = try TestRun.of(&store, proc);
        try testing.expectEqual(before.value, after.value);
        try testing.expectEqual(before.tests, after.tests);

        var loops: usize = 0;
        var walk = try BodyClone.ReachableStmts.initWithAllocator(&store, loop, testing.allocator);
        defer walk.deinit();
        while (try walk.next()) |id| {
            const stmt = store.getCFStmt(id);
            if (stmt == .join) loops += @intFromBool(stmt.join.params.len != 0);
        }
        if (built.merged_loops) |expected| try testing.expectEqual(expected, loops);
    }
}
