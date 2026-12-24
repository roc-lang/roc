//! Whole-program summary of the procedures whose execution can reach the host
//! other than through its allocator.
//!
//! A host observes when a program allocates relative to the calls it makes:
//! a hosted function can read the host's allocation counters. Code motion that
//! moves an allocation earlier or later therefore may not cross a statement
//! that can reach the host, even though the allocation is pure in Roc's value
//! semantics.
//!
//! A statement reaches the host when it calls a hosted or external procedure,
//! calls a callable it does not name, runs calls left pending, reports a `dbg`
//! or an `expect`, or calls a procedure whose body does any of these. Loops,
//! recursion and trapping operations do not count: a crash ends the program, so
//! nothing the program does afterward can observe an allocation it moved.
//! Neither do reference-counting statements, whose placement ARC chooses.

const std = @import("std");
const core = @import("lir_core");
const BodyClone = @import("body_clone.zig");

const Allocator = std.mem.Allocator;
const LIR = core.LIR;
const LirStore = core.LirStore;
const CFStmtId = LIR.CFStmtId;
const LirProcSpecId = LIR.LirProcSpecId;

/// Which procedures of a `LirStore` can reach the host.
pub const Summary = struct {
    procs: std.DynamicBitSetUnmanaged = .{},

    /// Release memory owned by this summary.
    pub fn deinit(self: *Summary, allocator: Allocator) void {
        self.procs.deinit(allocator);
    }

    /// Whether executing `stmt` can reach the host other than through its
    /// allocator.
    pub fn stmtReachesHost(self: *const Summary, store: *const LirStore, stmt: LIR.CFStmt) bool {
        return switch (stmtReach(store, stmt)) {
            .no => false,
            .yes => true,
            .callee => |proc| self.procs.isSet(@backingInt(proc)),
        };
    }
};

const Reach = union(enum) { no, yes, callee: LirProcSpecId };

fn stmtReach(store: *const LirStore, stmt: LIR.CFStmt) Reach {
    return switch (stmt) {
        .assign_call => |call| if (store.stmtRowOrDefault(call.extra).drive != .none) .yes else .{ .callee = call.proc },
        .assign_call_erased, .debug, .expect, .expect_err => .yes,
        .dyn => |dyn| switch (store.stmtRow(dyn.data)) {
            // Equality, hashing and inspection run a nominal type's override
            // through its descriptor.
            .call_erased, .eq, .hash, .inspect => .yes,
            .frame_alloc,
            .frame_region,
            .place,
            .address,
            .table_entry,
            .copy,
            .field_addr,
            .list_item_addr,
            .box_payload_addr,
            .tag_discriminant,
            .tag_payload_addr,
            .record,
            .record_update,
            .tag,
            .list,
            .box,
            .slot_alloc,
            .slot_store,
            .closure,
            .erased_slot,
            .view,
            .adapt,
            => .no,
        },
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
        => .no,
    };
}

/// Summarize every procedure of `store` in time linear in its procedures,
/// statements and calls. A procedure without a body here reaches the host.
pub fn compute(allocator: Allocator, store: *const LirStore) Allocator.Error!Summary {
    const proc_count = store.procSpecCount();
    var procs = try std.DynamicBitSetUnmanaged.initEmpty(allocator, proc_count);
    errdefer procs.deinit(allocator);

    const Edge = struct { caller: u32, callee: u32 };
    var edges: std.ArrayList(Edge) = .empty;
    defer edges.deinit(allocator);
    var reached: std.ArrayList(u32) = .empty;
    defer reached.deinit(allocator);
    var work: std.ArrayList(CFStmtId) = .empty;
    defer work.deinit(allocator);
    // By statement, one more than the last procedure whose walk visited it.
    const visited = try allocator.alloc(u32, store.cfStmtCount());
    defer allocator.free(visited);
    @memset(visited, 0);

    for (0..proc_count) |index| {
        const caller: u32 = @intCast(index);
        const proc = store.getProcSpecImmediate(@fromBackingInt(caller));
        const first_edge = edges.items.len;
        const reaches = if (proc.body.get()) |body| walk: {
            work.clearRetainingCapacity();
            try work.append(allocator, body);
            while (work.pop()) |stmt_id| {
                const mark = &visited[@backingInt(stmt_id)];
                if (mark.* == caller + 1) continue;
                mark.* = caller + 1;
                switch (stmtReach(store, store.getCFStmt(stmt_id))) {
                    .no => {},
                    .yes => break :walk true,
                    .callee => |callee| try edges.append(allocator, .{ .caller = caller, .callee = @backingInt(callee) }),
                }
                try BodyClone.appendSuccessors(store, &work, stmt_id, allocator);
            }
            break :walk false;
        } else true;
        if (reaches) {
            edges.shrinkRetainingCapacity(first_edge);
            procs.set(caller);
            try reached.append(allocator, caller);
        }
    }

    // Callers of each callee, as one array of runs.
    const starts = try allocator.alloc(u32, proc_count + 1);
    defer allocator.free(starts);
    @memset(starts, 0);
    for (edges.items) |edge| starts[edge.callee + 1] += 1;
    for (1..starts.len) |i| starts[i] += starts[i - 1];
    const callers = try allocator.alloc(u32, edges.items.len);
    defer allocator.free(callers);
    const cursors = try allocator.dupe(u32, starts[0..proc_count]);
    defer allocator.free(cursors);
    for (edges.items) |edge| {
        callers[cursors[edge.callee]] = edge.caller;
        cursors[edge.callee] += 1;
    }

    while (reached.pop()) |callee| {
        for (callers[starts[callee]..starts[callee + 1]]) |caller| {
            if (procs.isSet(caller)) continue;
            procs.set(caller);
            try reached.append(allocator, caller);
        }
    }
    return .{ .procs = procs };
}

const testing = std.testing;

fn testProc(store: *LirStore, id: u32, body: ?CFStmtId) Allocator.Error!LirProcSpecId {
    return store.addProcSpec(.{
        .name = .fromRaw(id),
        .identity = LIR.ProcIdentity.forTest(id),
        .args = LIR.LocalSpan.empty(),
        .body = if (body) |stmt| .some(stmt) else .none,
        .ret_layout = .str,
    }, .none);
}

fn testCaller(store: *LirStore, id: u32, callee: LirProcSpecId) Allocator.Error!LirProcSpecId {
    const value = try store.addLocal(.{ .layout_idx = .str });
    const ret = try store.addCFStmt(.{ .ret = .{ .value = value } }, .test_fixture);
    const call = try store.addCFStmt(.{ .assign_call = .{ .target = value, .proc = callee, .args = LIR.LocalSpan.empty(), .next = ret } }, .test_fixture);
    return testProc(store, id, call);
}

test "a procedure reaches the host through any chain of calls, and a recursive one that calls no host does not" {
    var store = LirStore.init(testing.allocator);
    defer store.deinit();
    const outside = try testProc(&store, 1, null);
    const near = try testCaller(&store, 2, outside);
    const far = try testCaller(&store, 3, near);
    // The next procedure's own id: a direct self-call.
    const itself: LirProcSpecId = @fromBackingInt(@as(u32, @intCast(store.procSpecCount())));
    const recursive = try testCaller(&store, 4, itself);
    try testing.expectEqual(itself, recursive);

    const message = try store.addLocal(.{ .layout_idx = .str });
    const ret = try store.addCFStmt(.{ .ret = .{ .value = message } }, .test_fixture);
    const debug = try testProc(&store, 5, try store.addCFStmt(.{ .debug = .{ .message = message, .next = ret } }, .test_fixture));

    var summary = try compute(testing.allocator, &store);
    defer summary.deinit(testing.allocator);
    for ([_]LirProcSpecId{ outside, near, far, debug }) |proc| try testing.expect(summary.procs.isSet(@backingInt(proc)));
    try testing.expect(!summary.procs.isSet(@backingInt(recursive)));
}
