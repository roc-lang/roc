//! Procedure-local return-continuation proofs owned by LIR construction.
//!
//! Statement emission records direct calls and join definitions. Finalization
//! resolves only those calls' forwarding continuations, memoizing shared
//! suffixes. No control-flow walk, path enumeration, or proof budget is needed.
const std = @import("std");
const base = @import("base");
const collections = @import("collections");
const LIR = @import("LIR.zig");

const Self = @This();
const Proof = union(enum) { visiting, done: ?LIR.LocalId };

allocator: std.mem.Allocator,
proc: ?LIR.LirProcSpecId = null,
joins: collections.DenseMap(LIR.JoinPointId, LIR.CFStmtId),
calls: std.ArrayList(LIR.CFStmtId) = .empty,
proofs: collections.DenseMap(LIR.CFStmtId, Proof),
path: std.ArrayList(LIR.CFStmtId) = .empty,
next_join: u32 = 0,
published: bool = false,
/// How a proven call to the procedure itself is published: as a self-tail
/// site that TCE turns into a loop jump, or, like a tail call to any other
/// procedure, as a call that returns its value directly and so replaces the
/// frame. A `.boxy` procedure with a dynamic frame region whose parameters
/// are not known (`loop_params` is empty) takes the second: its next call's
/// dynamic arguments may live in that region, which a loop iteration would
/// write again while they are still read. With its parameters known, a self
/// call loops only when it passes each dynamic parameter along unchanged,
/// so it reads no argument from the region, or changes only dynamic loop
/// parameters its producer carries in frame storage (`keepsLoopParams`).
self_calls: enum { loop, replace_frame } = .loop,
/// The parameters of a `.boxy` procedure, and where its trailing parameters
/// that fix its instantiation (its descriptors, dictionaries, and literal
/// arguments) start. A call to the procedure itself is a loop only when it
/// passes each of those along unchanged, and each dynamic parameter too;
/// any other self call replaces the frame like a tail call to any other
/// procedure. Everything the body composes from its instance is composed at
/// entry, so a call at another instantiation (polymorphic recursion) needs
/// a new entry. A dynamic parameter is the address of storage its caller
/// owns, which a loop jump cannot rebind by writing bytes, while a
/// frame-replacing call moves its dynamic arguments.
loop_params: []const LIR.LocalId = &.{},
instance_start: usize = 0,
/// The statement a self-tail loop begins at, when it is not the body's
/// first: a `.boxy` procedure composes its descriptors at entry, before it.
loop_entry: ?LIR.CFStmtId = null,

/// Start recording one exact procedure identity.
pub fn init(allocator: std.mem.Allocator, proc: LIR.LirProcSpecId) Self {
    var self = initScratch(allocator);
    self.reset(proc, 0);
    return self;
}

/// Allocate reusable scratch before a procedure is selected. `reset` must
/// supply its exact identity before recording or publishing statements.
pub fn initScratch(allocator: std.mem.Allocator) Self {
    return .{
        .allocator = allocator,
        .joins = .init(allocator),
        .proofs = .init(allocator),
    };
}

/// Release the procedure-local proof scratch.
pub fn deinit(self: *Self) void {
    self.joins.deinit();
    self.calls.deinit(self.allocator);
    self.proofs.deinit();
    self.path.deinit(self.allocator);
}

/// Reuse the same worker-local buffers for the next procedure.
/// `first_join` is the first join id the producer mints for the procedure,
/// so the loop join id a self-tail loop takes is past every join the
/// producer declares in it and is numbered from the same base as they are,
/// whether or not the procedure declares any.
pub fn reset(self: *Self, proc: LIR.LirProcSpecId, first_join: u32) void {
    self.proc = proc;
    self.joins.clearRetainingCapacity();
    self.calls.clearRetainingCapacity();
    self.proofs.clearRetainingCapacity();
    self.path.clearRetainingCapacity();
    self.next_join = first_join;
    self.published = false;
    self.self_calls = .loop;
    self.loop_params = &.{};
    self.instance_start = 0;
    self.loop_entry = null;
}

/// Called by the statement producer, including when filling a placeholder.
pub fn record(self: *Self, id: LIR.CFStmtId, stmt: LIR.CFStmt) std.mem.Allocator.Error!void {
    std.debug.assert(!self.published);
    switch (stmt) {
        .join => |join| {
            try self.joins.put(join.id, join.body);
            self.next_join = @max(self.next_join, @backingInt(join.id) + 1);
        },
        .assign_call, .assign_call_erased => try self.calls.append(self.allocator, id),
        .init_uninitialized,
        .assign_ref,
        .assign_literal,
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
        => {},
    }
}

/// Publish the exact tail sites after all producer fixups are complete.
/// Self-tail sites are linked through the call nodes, so body-shard relocation
/// carries the proof along with the calls without another store-wide side
/// table. A proven tail call to any other procedure, or through an erased
/// function value, returns its value directly: its continuation is replaced
/// by a `ret` of the call target, which is the form ARC's tail rules read.
pub fn finish(self: *Self, store: anytype) std.mem.Allocator.Error!?LIR.TailCalls {
    std.debug.assert(!self.published);
    const proc = self.proc.?;
    const ret_layout = store.getProcSpecImmediate(proc).ret_layout;
    var head: ?LIR.CFStmtId = null;
    for (self.calls.items) |id| {
        const stmt = store.getCFStmt(id);
        if (stmt == .assign_call_erased) {
            const erased = stmt.assign_call_erased;
            if (store.getCFStmtImmediate(erased.next).* == .ret) continue;
            if (store.getLocal(erased.target).layout_idx != ret_layout) continue;
            const returned = try self.returnedLocal(store, erased.next) orelse continue;
            if (returned != erased.target) continue;
            const ret = try store.addCFStmt(.{ .ret = .{ .value = erased.target } }, store.stmtOrigin(id));
            store.getCFStmtPtr(id).assign_call_erased.next = ret;
            continue;
        }
        // A producer can move a provisional call and retire its old node.
        if (stmt != .assign_call) continue;
        const call = stmt.assign_call;
        if (call.tail_call.isSite()) continue;
        const returned = try self.returnedLocal(store, call.next) orelse continue;
        if (returned != call.target) continue;
        if (call.proc == proc and self.self_calls == .loop and self.keepsLoopParams(store, call.args)) {
            store.getCFStmtPtr(id).assign_call.tail_call = .site(head);
            head = id;
        } else if (store.getCFStmtImmediate(call.next).* != .ret and store.getLocal(call.target).layout_idx == ret_layout) {
            const ret = try store.addCFStmt(.{ .ret = .{ .value = call.target } }, store.stmtOrigin(id));
            store.getCFStmtPtr(id).assign_call.next = ret;
        }
    }
    self.published = true;
    return if (head) |first| .{ .head = first, .loop = @fromBackingInt(self.next_join), .entry = .of(self.loop_entry) } else null;
}

/// Whether a call to the procedure itself passes its instance parameters
/// and its dynamic parameters along unchanged (`loop_params`). A dynamic
/// loop parameter in frame storage, which a loop jump can write, may change
/// to an independent value (`carriesDynamic`).
fn keepsLoopParams(self: *const Self, store: anytype, args: LIR.LocalSpan) bool {
    if (self.loop_params.len == 0) return true;
    const passed = store.getLocalSpan(args);
    std.debug.assert(collections.GuardedList.borrowLen(passed) == self.loop_params.len);
    for (self.loop_params, 0..) |param, index| {
        const arg = collections.GuardedList.at(passed, index);
        if (arg == param) continue;
        if (index >= self.instance_start) return false;
        const dyn = store.getLocal(param).dyn orelse continue;
        if (dyn.storage != .frame or !self.carriesDynamic(store, arg)) return false;
    }
    return true;
}

/// Whether a loop jump can write `arg` into a dynamic loop parameter: it is
/// a frame local of its own, so its bytes overlap no loop parameter's, and it
/// is no loop parameter, so the jump's writes never form a cycle among
/// dynamic locals, which a temporary would have to break.
fn carriesDynamic(self: *const Self, store: anytype, arg: LIR.LocalId) bool {
    const dyn = store.getLocal(arg).dyn orelse return false;
    if (dyn.storage != .frame) return false;
    for (self.loop_params) |param| {
        if (param == arg) return false;
    }
    return true;
}

/// Mark in `changed`, by position in `loop_params`, each dynamic parameter
/// that a proven self-tail call passing the instance parameters along
/// unchanged changes to an independent value (`carriesDynamic`). A `.boxy`
/// producer carries such a parameter in a frame local instead, so that the
/// call loops rather than replacing the frame (`keepsLoopParams`). Returns
/// whether any is marked.
pub fn changedDynamicParams(self: *Self, store: anytype, changed: []bool) std.mem.Allocator.Error!bool {
    std.debug.assert(!self.published and changed.len == self.loop_params.len);
    @memset(changed, false);
    if (self.loop_params.len == 0 or self.self_calls != .loop) return false;
    const proc = self.proc.?;
    var any = false;
    calls: for (self.calls.items) |id| {
        const stmt = store.getCFStmt(id);
        if (stmt != .assign_call) continue;
        const call = stmt.assign_call;
        if (call.proc != proc or call.tail_call.isSite()) continue;
        const returned = try self.returnedLocal(store, call.next) orelse continue;
        if (returned != call.target) continue;
        const passed = store.getLocalSpan(call.args);
        for (self.loop_params, 0..) |param, index| {
            const arg = collections.GuardedList.at(passed, index);
            if (arg == param) continue;
            if (index >= self.instance_start) continue :calls;
            if (store.getLocal(param).dyn != null and !self.carriesDynamic(store, arg)) continue :calls;
        }
        for (self.loop_params, 0..) |param, index| {
            if (collections.GuardedList.at(passed, index) == param or store.getLocal(param).dyn == null) continue;
            changed[index] = true;
            any = true;
        }
    }
    return any;
}

fn successor(self: *const Self, stmt: LIR.CFStmt) ?LIR.CFStmtId {
    return switch (stmt) {
        .jump => |jump| self.joins.get(jump.target) orelse
            base.invariant("tail call builder invariant violated: jump to join {d}, which the producer never recorded", .{@backingInt(jump.target)}),
        .join => |join| join.remainder,
        .assign_ref => |assign| switch (assign.op.kind) {
            .local, .nominal, .list_reinterpret => assign.next,
            .discriminant,
            .field,
            .tag_payload,
            .tag_payload_struct,
            => null,
        },
        .set_local => |assign| if (assign.mode == .initialize_join_param) assign.next else null,
        .init_uninitialized,
        .assign_literal,
        .assign_call,
        .assign_call_erased,
        .assign_packed_erased_fn,
        .assign_low_level,
        .assign_list,
        .dyn,
        .assign_struct,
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
        .ret,
        .crash,
        => null,
    };
}

fn returnedLocal(self: *Self, store: anytype, start: LIR.CFStmtId) std.mem.Allocator.Error!?LIR.LocalId {
    self.path.clearRetainingCapacity();
    var current = start;
    var result: ?LIR.LocalId = while (true) {
        if (self.proofs.get(current)) |proof| break switch (proof) {
            // A forwarding cycle never returns. It is not a return proof.
            .visiting => null,
            .done => |local| local,
        };
        const stmt = store.getCFStmtImmediate(current);
        if (stmt.* == .ret) break stmt.ret.value;
        const next = self.successor(stmt.*) orelse break null;
        try self.proofs.put(current, .visiting);
        try self.path.append(self.allocator, current);
        current = next;
    };
    while (self.path.pop()) |id| {
        if (result) |local| {
            // The path holds only statements `successor` forwards through.
            switch (store.getCFStmtImmediate(id).*) {
                .assign_ref => |assign| {
                    result = if (assign.target != local) null else switch (assign.op.kind) {
                        .local => assign.op.source,
                        .nominal => assign.op.source,
                        .list_reinterpret => assign.op.source,
                        .discriminant,
                        .field,
                        .tag_payload,
                        .tag_payload_struct,
                        => unreachable, // successor forwards only through local, nominal, and list_reinterpret refs
                    };
                },
                .set_local => |assign| result = if (assign.target == local) assign.value else null,
                .join, .jump => {},
                .init_uninitialized,
                .assign_literal,
                .assign_call,
                .assign_call_erased,
                .assign_packed_erased_fn,
                .assign_low_level,
                .assign_list,
                .dyn,
                .assign_struct,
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
                .ret,
                .crash,
                => unreachable, // the path holds only statements successor forwards through
            }
        }
        self.proofs.getPtr(id).?.* = .{ .done = result };
    }
    return result;
}
