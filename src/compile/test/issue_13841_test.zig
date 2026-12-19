//! A `for` loop over a lazy cartesian product built with `Iter.custom`, whose
//! state holds two iterators (the outer one advanced only at the end of each
//! row, the inner one restarted from the captured original), fuses the way
//! the equivalent nested `for` loops over ranges do: no loop in the program
//! calls a procedure on each item, so `next_item`, `Iter.next`, and the
//! `Iter.custom` step function are all inlined into the loop.
//! https://github.com/roc-lang/roc/issues/13841

const std = @import("std");
const collections = @import("collections");
const layout = @import("layout");
const lir = @import("lir");

const harness = @import("lower_to_lir_harness.zig");

const app =
    \\next_item : Iter(a) -> Try((a, Iter(a)), [NoMore])
    \\next_item = |it| match it.next() {
    \\    One({ item, rest }) => Ok((item, rest))
    \\    Skip({ rest }) => next_item(rest)
    \\    Done => Err(NoMore)
    \\}
    \\
    \\product : Iter(a), Iter(b) -> Iter((a, b))
    \\product = |xs, ys| {
    \\    start = match next_item(xs) {
    \\        Ok((x, xs_rest)) => (xs_rest, Ok(x), ys)
    \\        Err(NoMore) => (xs, Err(NoMore), ys)
    \\    }
    \\    Iter.custom(
    \\        start,
    \\        Err(Unknown),
    \\        |(xs_rest, current, ys_rest)| {
    \\            x = current?
    \\            match next_item(ys_rest) {
    \\                Ok((y, ys_next)) => Ok(((x, y), (xs_rest, Ok(x), ys_next)))
    \\                Err(NoMore) => {
    \\                    (x_next, xs_next) = next_item(xs_rest)?
    \\                    (y, ys_next) = next_item(ys)?
    \\                    Ok(((x_next, y), (xs_next, Ok(x_next), ys_next)))
    \\                }
    \\            }
    \\        },
    \\    )
    \\}
    \\
    \\sum_product : U64, U64 -> U64
    \\sum_product = |k, m| {
    \\    var $sum = 0.U64
    \\    for (x, y) in product((0..<k).iter(), (0..<m).iter()) {
    \\        $sum = $sum + x + y
    \\    }
    \\    $sum
    \\}
    \\
    \\main! : List(Str) => Try({}, [Exit(I8), ..])
    \\main! = |args| {
    \\    k = 100 + args.len()
    \\    echo!(sum_product(k, 10000000 // k).to_str())
    \\    Ok({})
    \\}
    \\
;

var loops_found: usize = 0;
var loop_calls: usize = 0;

/// Whether the statements reachable from `start` jump to `target`, which
/// makes the join `target` a loop with a back edge from its own body.
fn bodyJumpsTo(store: *const lir.LirStore, start: lir.LIR.CFStmtId, target: lir.LIR.JoinPointId) std.mem.Allocator.Error!bool {
    const gpa = std.testing.allocator;
    var pending: std.ArrayList(lir.LIR.CFStmtId) = .empty;
    defer pending.deinit(gpa);
    var visited = collections.DenseMap(lir.LIR.CFStmtId, void).init(gpa);
    defer visited.deinit();
    try pending.append(gpa, start);
    while (pending.pop()) |id| {
        if ((try visited.getOrPut(id)).found_existing) continue;
        const stmt = store.getCFStmt(id);
        if (stmt == .jump and stmt.jump.target == target) return true;
        try lir.BodyClone.appendSuccessors(store, &pending, id, gpa);
    }
    return false;
}

/// Counts the procedure calls reachable from a loop's body.
fn countCallsIn(store: *const lir.LirStore, start: lir.LIR.CFStmtId) std.mem.Allocator.Error!usize {
    const gpa = std.testing.allocator;
    var pending: std.ArrayList(lir.LIR.CFStmtId) = .empty;
    defer pending.deinit(gpa);
    var visited = collections.DenseMap(lir.LIR.CFStmtId, void).init(gpa);
    defer visited.deinit();
    var calls: usize = 0;
    try pending.append(gpa, start);
    while (pending.pop()) |id| {
        if ((try visited.getOrPut(id)).found_existing) continue;
        switch (store.getCFStmt(id)) {
            .assign_call, .assign_call_erased => calls += 1,
            else => {},
        }
        try lir.BodyClone.appendSuccessors(store, &pending, id, gpa);
    }
    return calls;
}

/// Counts, across every loop in the program, the calls made from the loop's
/// body. The nested `for` loops this product stands for make none.
fn inspectLoops(store: *const lir.LirStore, _: *const layout.Store) harness.LowerToLirHarnessError!void {
    loops_found = 0;
    loop_calls = 0;
    const gpa = std.testing.allocator;
    for (store.getProcSpecs()) |proc| {
        const body = proc.body.get() orelse continue;
        var pending: std.ArrayList(lir.LIR.CFStmtId) = .empty;
        defer pending.deinit(gpa);
        var visited = collections.DenseMap(lir.LIR.CFStmtId, void).init(gpa);
        defer visited.deinit();
        try pending.append(gpa, body);
        while (pending.pop()) |id| {
            if ((try visited.getOrPut(id)).found_existing) continue;
            const stmt = store.getCFStmt(id);
            if (stmt == .join and try bodyJumpsTo(store, stmt.join.body, stmt.join.id)) {
                loops_found += 1;
                loop_calls += try countCallsIn(store, stmt.join.body);
            }
            try lir.BodyClone.appendSuccessors(store, &pending, id, gpa);
        }
    }
}

test "issue 13841: a lazy cartesian product built with Iter.custom fuses like nested loops" {
    try harness.expectLirInspectionWithOptions(app, .{ .inline_mode = .wrappers }, inspectLoops);
    try std.testing.expect(loops_found >= 1);
    try std.testing.expectEqual(@as(usize, 0), loop_calls);
}
