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
/// head of the loop its body starts with.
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

    fn outerIndex(self: *const Merge, local: LocalId) ?usize {
        for (self.params, 0..) |param, index| if (param.local == local) return index;
        return null;
    }

    fn noteRead(self: *Merge, local: LocalId) void {
        if (self.outerIndex(local)) |index| self.params[index].read = true;
    }

    fn isParam(self: *const Merge, local: LocalId) bool {
        return self.outerIndex(local) != null or std.mem.findScalar(LocalId, self.inner_params, local) != null;
    }

    /// Collect the writes and jumps to rewrite, reached from `start` past the
    /// inner loop's entry. Returns false when one of them is not a plain write
    /// of a value.
    fn collect(self: *Merge, start: CFStmtId, inside: bool, arena: Allocator) Allocator.Error!bool {
        var walk = try BodyClone.ReachableStmts.initWithAllocator(self.store, start, arena);
        defer walk.deinit();
        while (try walk.next()) |id| {
            if (std.mem.findScalar(CFStmtId, self.entry.items, id) != null) continue;
            const stmt = self.store.getCFStmt(id);
            switch (stmt) {
                .set_local => |write| if (self.isParam(write.target)) {
                    // One parameter written straight into another would read
                    // what an earlier write of the same jump left there.
                    if (write.mode != .initialize_join_param or self.isParam(write.value)) return false;
                    if (self.outerIndex(write.target) != null) try self.writes.append(arena, id);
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
    var copies = std.ArrayList(struct { local: LocalId, param: usize }).empty;
    var entry = inner.remainder;
    while (true) switch (store.getCFStmt(entry)) {
        .assign_ref => |read| {
            if (read.op.kind != .local) return false;
            try merge.entry.append(arena, entry);
            const param = merge.outerIndex(BodyClone.refOpSource(read.op)) orelse return false;
            try copies.append(arena, .{ .local = read.target, .param = param });
            entry = read.next;
        },
        .set_local => |write| {
            const slot = std.mem.findScalar(LocalId, inner_params, write.target) orelse return false;
            if (write.mode != .initialize_join_param or starts[slot] != null) return false;
            starts[slot] = merge.outerIndex(write.value) orelse for (copies.items) |copy| {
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

    if (!try merge.collect(outer.body, true, arena)) return false;
    if (!merge.outer_repeats or merge.inner_jumps.items.len == 0) return false;
    if (!try merge.collect(outer.remainder, false, arena)) return false;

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
    var merged = outer;
    merged.params = try store.addLocalSpan(kept.items);
    if (found.before) |last| switch (store.getCFStmtPtr(last).*) {
        .assign_ref => |*read| read.next = inner.body,
        .join => |*join| join.remainder = inner.body,
        .init_uninitialized, .assign_literal, .assign_call, .assign_call_erased, .assign_packed_erased_fn, .assign_low_level, .assign_list, .assign_struct, .assign_tag, .set_local, .dyn, .store_struct, .store_tag, .debug, .expect, .expect_err, .runtime_error, .comptime_exhaustiveness_failed, .incref, .decref, .decref_if_initialized, .free, .switch_stmt, .switch_initialized_payload, .str_match, .str_match_set, .jump, .ret, .crash => unreachable, // innerLoop passes only copies and joins
    } else merged.body = inner.body;
    try store.replaceCFStmt(outer_stmt, .{ .join = merged }, store.stmtOrigin(outer_stmt));
    return true;
}
