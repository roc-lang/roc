//! A `for` loop over `Iter.custom(seed, len, advance)`, and an `Iter.fold`
//! over one, carries only the seed and the loop's own state from one item to
//! the next. `advance` and its captures are loop invariants, so a loop whose
//! body leaves with `?`, or a fold with a `Try` accumulator, does not copy the
//! iterator's captures into a new `Iter` on every item.
//! https://github.com/roc-lang/roc/issues/13118

const std = @import("std");
const collections = @import("collections");
const layout = @import("layout");
const lir = @import("lir");

const harness = @import("lower_to_lir_harness.zig");

const app =
    \\walk : List(I64), U64 -> Iter(I64)
    \\walk = |values, start| {
    \\    end = start + 5
    \\    Iter.custom(start, Ok(5), |j| if (j < end) Ok((values.get(j) ?? 0, j + 1)) else Err(NoMore))
    \\}
    \\
    \\sum_try : List(I64), U64 -> Try(I64, [Overflow])
    \\sum_try = |values, start| {
    \\    var $sum = 0.I64
    \\    for v in walk(values, start) {
    \\        $sum = $sum.plus_try(v)?
    \\    }
    \\    Ok($sum)
    \\}
    \\
    \\sum_fold : List(I64), U64 -> Try(I64, [Overflow])
    \\sum_fold = |values, start| walk(values, start).fold(
    \\    Ok(0),
    \\    |acc, v| match acc {
    \\        Ok(s) => s.plus_try(v)
    \\        Err(_) => acc
    \\    },
    \\)
    \\
    \\main! : List(Str) => Try({}, [Exit(I8), ..])
    \\main! = |args| {
    \\    values = [1, 2, 3, 4, 5, 6, 7]
    \\    echo!(Str.inspect(sum_try(values, args.len())))
    \\    echo!(Str.inspect(sum_fold(values, args.len())))
    \\    Ok({})
    \\}
    \\
;

var loops_found: usize = 0;
var loop_params_with_captures: usize = 0;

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
/// whose layout holds refcounted data. The only refcounted value in either
/// loop is the `values` list that `advance` captures.
fn countLoopCarriedCaptures(store: *const lir.LirStore, layouts: *const layout.Store) harness.LowerToLirHarnessError!void {
    loops_found = 0;
    loop_params_with_captures = 0;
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
                    if (layouts.layoutContainsRefcounted(param_layout)) loop_params_with_captures += 1;
                }
            }
            try lir.BodyClone.appendSuccessors(store, &pending, id, gpa);
        }
    }
}

test "issue 13118: a for loop with `?` and a Try fold over Iter.custom carry only the seed, not advance's captures" {
    try harness.expectLirInspectionWithOptions(app, .{ .inline_mode = .wrappers }, countLoopCarriedCaptures);
    try std.testing.expect(loops_found >= 2);
    try std.testing.expectEqual(@as(usize, 0), loop_params_with_captures);
}
