//! Repro for https://github.com/roc-lang/roc/issues/13697
//!
//! `advance` unpacks `Ok(record)` from `step` with `?`. The record moves out of
//! the dying `Try`, `next.bytes.get(0)` only borrows it, and the final record
//! update consumes it, so `advance` has nothing to retain. An `incref` of the
//! record's lists on the `Ok` edge, paid back by dropping the `Try`, is
//! avoidable runtime work.
const std = @import("std");
const collections = @import("collections");
const lir = @import("lir");
const layout = @import("layout");
const harness = @import("lower_to_lir_harness.zig");

const source =
    \\State : { bytes : List(U8), other : List(U8), count : U64 }
    \\
    \\step : State, U64 -> Try(State, [Stopped])
    \\step = |state, n| {
    \\    if n == 0 return Err(Stopped)
    \\    if n == 1 return Ok(state)
    \\    Ok({ ..state, count: n })
    \\}
    \\
    \\advance = |state, n| {
    \\    next = step(state, n)?
    \\    first = next.bytes.get(0)?
    \\    Ok({ ..next, count: next.count + first.to_u64() })
    \\}
    \\
    \\main! = |args| {
    \\    n = U64.from_str(args.get(0) ?? "1")?
    \\    state = {
    \\        bytes: List.repeat(7.U8, args.len()),
    \\        other: List.repeat(9.U8, args.len() + 1),
    \\        count: 0,
    \\    }
    \\    match advance(state, n) {
    \\        Ok(s) => echo!("count=${s.count.to_str()}, lengths=${s.bytes.len().to_str()},${s.other.len().to_str()}\n")
    \\        Err(Stopped) => echo!("stopped\n")
    \\        Err(OutOfBounds) => echo!("empty\n")
    \\    }
    \\    Ok({})
    \\}
;

fn isAdvance(name: []const u8) bool {
    return std.mem.eql(u8, name, "advance") or std.mem.endsWith(u8, name, ".advance");
}

/// Fails when any reachable `advance` contains an `incref`.
fn inspect(store: *const lir.LirStore, _: *const layout.Store) harness.LowerToLirHarnessError!void {
    const allocator = std.testing.allocator;
    var found = false;
    var retained: usize = 0;
    for (store.getProcSpecs(), 0..) |proc, index| {
        const name = store.procDebugName(@fromBackingInt(@intCast(index))) orelse continue;
        if (!isAdvance(name)) continue;
        const body = proc.body.get() orelse continue;
        found = true;

        var pending: std.ArrayList(lir.LIR.CFStmtId) = .empty;
        defer pending.deinit(allocator);
        var seen = collections.DenseMap(lir.LIR.CFStmtId, void).init(allocator);
        defer seen.deinit();
        try pending.append(allocator, body);
        var proc_retained: usize = 0;
        while (pending.pop()) |id| {
            if ((try seen.getOrPut(id)).found_existing) continue;
            if (store.getCFStmt(id) == .incref) proc_retained += 1;
            try lir.BodyClone.appendSuccessors(store, &pending, id, allocator);
        }
        if (proc_retained != 0) std.debug.print("`{s}` retains {d} value(s) with incref\n", .{ name, proc_retained });
        retained += proc_retained;
    }
    try std.testing.expect(found);
    try std.testing.expectEqual(@as(usize, 0), retained);
}

test "issue 13697 unpacking Ok(record) with ? does not retain the record's lists" {
    try harness.expectLirInspection(source, inspect);
}
