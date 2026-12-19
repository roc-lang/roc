//! Repro for https://github.com/roc-lang/roc/issues/13861
//!
//! A boxed host model's `update` reads `model.points` into `p`, passes `p` to
//! `List.set` on the in-bounds path, and rereads `model.points` on the `Err`
//! and out-of-bounds paths. The model is uniquely owned, so the list must
//! reach `List.set` with no retain and be updated in place: nothing reachable
//! from the host's update wrapper may retain a list.

const std = @import("std");
const collections = @import("collections");
const layout = @import("layout");
const lir = @import("lir");

const harness = @import("lower_to_lir_harness.zig");

const app_path = "test/postcheck/issue_13861_list_set_sibling_reread/app.roc";

test "issue 13861: List.set on a record field reread on a sibling branch needs no list retain" {
    try harness.runAppPathLirInspection(
        app_path,
        .{ .inline_mode = .none, .consume_dead_boxes = true },
        expectNoListRetain,
    );
}

fn expectNoListRetain(store: *const lir.LirStore, layouts: *const layout.Store) harness.LowerToLirHarnessError!void {
    const root = findNamedProc(store, "update_straight_for_host") orelse return error.TestUnexpectedResult;

    var procs = std.ArrayList(lir.LIR.LirProcSpecId).empty;
    defer procs.deinit(std.testing.allocator);
    var visited_procs = collections.DenseMap(lir.LIR.LirProcSpecId, void).init(std.testing.allocator);
    defer visited_procs.deinit();
    try procs.append(std.testing.allocator, root);

    var list_set: usize = 0;
    var list_retain: usize = 0;
    while (procs.pop()) |proc_id| {
        const proc_entry = try visited_procs.getOrPut(proc_id);
        if (proc_entry.found_existing) continue;
        const body = store.getProcSpecImmediate(proc_id).body.get() orelse continue;

        var work = std.ArrayList(lir.LIR.CFStmtId).empty;
        defer work.deinit(std.testing.allocator);
        var visited = collections.DenseMap(lir.LIR.CFStmtId, void).init(std.testing.allocator);
        defer visited.deinit();
        try work.append(std.testing.allocator, body);
        while (work.pop()) |stmt_id| {
            const entry = try visited.getOrPut(stmt_id);
            if (entry.found_existing) continue;
            const stmt = store.getCFStmt(stmt_id);
            switch (stmt) {
                .assign_call => |call| try procs.append(std.testing.allocator, call.proc),
                .incref => |retain| {
                    const tag = layouts.getLayout(store.getLocal(retain.value).layout_idx).tag;
                    if (tag == .list) list_retain += 1;
                },
                .assign_low_level => |low_level| {
                    if (low_level.op == .list_set) list_set += 1;
                },
                else => {},
            }
            try lir.BodyClone.appendSuccessors(store, &work, stmt_id, std.testing.allocator);
        }
    }

    try std.testing.expect(list_set >= 1);
    try std.testing.expectEqual(@as(usize, 0), list_retain);
}

fn findNamedProc(store: *const lir.LirStore, expected_name: []const u8) ?lir.LIR.LirProcSpecId {
    for (store.getProcSpecs(), 0..) |_, index| {
        const proc_id: lir.LIR.LirProcSpecId = @fromBackingInt(@intCast(@as(u32, @intCast(index))));
        const name = store.procDebugName(proc_id) orelse continue;
        if (std.mem.eql(u8, name, expected_name)) return proc_id;
    }
    return null;
}
