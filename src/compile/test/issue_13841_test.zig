//! A `for` loop over a lazy cartesian product built with `Iter.custom`, whose
//! state holds two iterators (the outer one advanced only at the end of each
//! row, the inner one restarted from the captured original) and whose step
//! function leaves early with `?`, carries what the equivalent nested `for`
//! loops over ranges carry: counters, and tags over a counter (a range's
//! position, its optional remaining length, the current outer item). No loop
//! carries the iterator, the state tuple, a step result's record or tuple,
//! or a closure from one item to the next.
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
var loop_carried_aggregates: usize = 0;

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

/// Counts the loop-carried parameters, across every loop in the program,
/// that are records, tuples, or closures. The iterator, its state tuple, the
/// payload of the `Try` its step function returns, and the step function
/// itself are each one of those; the counters, bounds, and tags over a
/// counter they are made of are not.
fn countLoopCarriedAggregates(store: *const lir.LirStore, layouts: *const layout.Store) harness.LowerToLirHarnessError!void {
    loops_found = 0;
    loop_carried_aggregates = 0;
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
                const params = store.getLocalSpan(stmt.join.params);
                for (0..collections.GuardedList.borrowLen(params)) |index| {
                    const param = collections.GuardedList.at(params, index);
                    const param_layout = layouts.getLayout(store.localLayout(param));
                    if (param_layout.tag == .struct_ or param_layout.tag == .closure) {
                        loop_carried_aggregates += 1;
                    }
                }
            }
            try lir.BodyClone.appendSuccessors(store, &pending, id, gpa);
        }
    }
}

test "issue 13841: a loop over a lazy cartesian product built with Iter.custom carries no record, tuple, or closure" {
    try harness.expectLirInspectionWithOptions(app, .{ .inline_mode = .wrappers }, countLoopCarriedAggregates);
    try std.testing.expect(loops_found >= 1);
    try std.testing.expectEqual(@as(usize, 0), loop_carried_aggregates);
}
