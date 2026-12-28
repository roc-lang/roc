//! Repro for https://github.com/roc-lang/roc/issues/13491
//!
//! Under the non-specializing (Boxy) lowering, `push` takes a generic record
//! whose `node` field is a concrete record-like nominal on a recursive size
//! cycle. The record's fields must still be owned: both fields move out of the
//! dying record parameter, so `items` reaches `List.append` unique and grows in
//! place. `push` may not retain anything: an `incref` there makes the append
//! copy the whole list on every call.
const std = @import("std");
const collections = @import("collections");
const lir = @import("lir");
const layout = @import("layout");
const harness = @import("lower_to_lir_harness.zig");

const source =
    \\Probe :: [].{
    \\    Node := { next : [More(Node), End], label : Str }
    \\
    \\    push : { node : Node, items : List(a) }, a -> { node : Node, items : List(a) }
    \\    push = |{ node, items }, x| { node, items: items.append(x) }
    \\
    \\    build : U64 -> U64
    \\    build = |n| {
    \\        var $r = { node: Node.{ next: End, label: "plans" }, items: [] }
    \\        for _ in List.from_iter(U64.until(0, n)) {
    \\            $r = Probe.push($r, "Hello")
    \\        }
    \\        $r.items.len()
    \\    }
    \\}
    \\main! = |args| {
    \\    echo!(Str.inspect(Probe.build(args.len())))
    \\    Ok({})
    \\}
;

fn isPush(name: []const u8) bool {
    return std.mem.eql(u8, name, "push") or std.mem.endsWith(u8, name, ".push");
}

/// Fails when any reachable `push` contains an `incref`.
fn inspect(store: *const lir.LirStore, _: *const layout.Store) harness.LowerToLirHarnessError!void {
    const allocator = std.testing.allocator;
    var found = false;
    var retained: usize = 0;
    for (store.getProcSpecs(), 0..) |proc, index| {
        const name = store.procDebugName(@fromBackingInt(@intCast(index))) orelse continue;
        if (!isPush(name)) continue;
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

test "issue 13491 boxy generic record with a recursive struct-typed field moves its list field out" {
    try harness.expectLirInspectionWithOptions(
        source,
        .{ .specialization_strategy = .boxy },
        inspect,
    );
}
