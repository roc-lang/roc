//! Repro for https://github.com/roc-lang/roc/issues/13490
//!
//! Under the non-specializing (Boxy) lowering, `grow` matches the only payload
//! of `Wrap`, a record-like nominal (`Pair(a)`) that can sit in a recursion
//! box, and hands it to `items_of`. The payload must move out of the dying
//! union and its list field must move out of the dying `Pair`, so the list
//! reaches `List.append` unique and grows in place. Neither `grow` nor
//! `items_of` may retain anything: an `incref` there makes the append copy
//! the whole list on every call.
const std = @import("std");
const collections = @import("collections");
const lir = @import("lir");
const layout = @import("layout");
const harness = @import("lower_to_lir_harness.zig");

const source =
    \\Probe :: [].{
    \\    Pair(a) := { first : a, items : List(a) }
    \\
    \\    items_of : Pair(a) -> List(a)
    \\    items_of = |{ first: _, items }| items
    \\
    \\    grow : [Wrap(Pair(a)), Empty], a -> List(a)
    \\    grow = |value, x| match value {
    \\        Wrap(pair) => Probe.items_of(pair).append(x)
    \\        Empty => [x]
    \\    }
    \\
    \\    build : U64 -> U64
    \\    build = |n| {
    \\        var $items = []
    \\        for _ in List.from_iter(U64.until(0, n)) {
    \\            $items = Probe.grow(Wrap(Pair.{ first: "plans", items: $items }), "Hello")
    \\        }
    \\        $items.len()
    \\    }
    \\}
    \\main! = |args| {
    \\    echo!(Str.inspect(Probe.build(args.len())))
    \\    Ok({})
    \\}
;

fn isProc(name: []const u8, comptime short: []const u8) bool {
    return std.mem.eql(u8, name, short) or std.mem.endsWith(u8, name, "." ++ short);
}

/// Fails when any reachable `grow` or `items_of` contains an `incref`.
fn inspect(store: *const lir.LirStore, _: *const layout.Store) harness.LowerToLirHarnessError!void {
    const allocator = std.testing.allocator;
    var found_grow = false;
    var found_items_of = false;
    var retained: usize = 0;
    for (store.getProcSpecs(), 0..) |proc, index| {
        const name = store.procDebugName(@fromBackingInt(@intCast(index))) orelse continue;
        const is_grow = isProc(name, "grow");
        const is_items_of = isProc(name, "items_of");
        if (!is_grow and !is_items_of) continue;
        const body = proc.body.get() orelse continue;
        if (is_grow) found_grow = true;
        if (is_items_of) found_items_of = true;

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
    try std.testing.expect(found_grow);
    try std.testing.expect(found_items_of);
    try std.testing.expectEqual(@as(usize, 0), retained);
}

test "issue 13490 boxy only payload of a possibly-boxed record-like nominal moves its list out" {
    try harness.expectLirInspectionWithOptions(
        source,
        .{ .specialization_strategy = .boxy },
        inspect,
    );
}
