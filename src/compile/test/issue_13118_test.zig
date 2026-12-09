//! A `for` loop over `Iter.custom(seed, len, advance)` carries the seed and
//! `advance`'s captures as separate scalars from one item to the next, even
//! when its body can leave the function with `?` or `return`, and so does an
//! `Iter.fold` with a `Try` accumulator. No loop carries the iterator record,
//! which would copy every capture into a new `Iter` on every item.
//! https://github.com/roc-lang/roc/issues/13118

const std = @import("std");
const collections = @import("collections");
const layout = @import("layout");
const lir = @import("lir");

const harness = @import("lower_to_lir_harness.zig");

const app =
    \\walk : List(I64), U64 -> Iter(Try(I64, [Null]))
    \\walk = |values, start| {
    \\    end = start + 5
    \\    Iter.custom(start, Ok(5), |j| if (j < end) Ok((if (j % 3 == 0) Err(Null) else Ok(values.get(j) ?? 0), j + 1)) else Err(NoMore))
    \\}
    \\
    \\sum_try : List(I64), U64 -> Try(I64, [Overflow])
    \\sum_try = |values, start| {
    \\    var $sum = 0.I64
    \\    for item in walk(values, start) {
    \\        match item {
    \\            Ok(v) => {
    \\                $sum = $sum.plus_try(v)?
    \\            }
    \\            Err(Null) => {}
    \\        }
    \\    }
    \\    Ok($sum)
    \\}
    \\
    \\first_negative : List(I64), U64 -> Try(I64, [NotFound])
    \\first_negative = |values, start| {
    \\    for item in walk(values, start) {
    \\        match item {
    \\            Ok(v) => if (v < 0) {
    \\                return Ok(v)
    \\            }
    \\            Err(Null) => {}
    \\        }
    \\    }
    \\    Err(NotFound)
    \\}
    \\
    \\sum_fold : List(I64), U64 -> Try(I64, [Overflow])
    \\sum_fold = |values, start| walk(values, start).fold(
    \\    Ok(0),
    \\    |acc, item| match (acc, item) {
    \\        (Ok(s), Ok(v)) => s.plus_try(v)
    \\        _ => acc
    \\    },
    \\)
    \\
    \\main! : List(Str) => Try({}, [Exit(I8), ..])
    \\main! = |args| {
    \\    values = [1, 2, 3, 4, 5, 6, 7]
    \\    echo!(Str.inspect(sum_try(values, args.len())))
    \\    echo!(Str.inspect(first_negative(values, args.len())))
    \\    echo!(Str.inspect(sum_fold(values, args.len())))
    \\    Ok({})
    \\}
    \\
;

var loops_found: usize = 0;
var loop_carried_records: usize = 0;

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
/// that are records or tag unions holding refcounted data. The only
/// refcounted value in these loops is the `values` list `advance` captures,
/// so such a parameter is the iterator (or a step result) holding it. The
/// list itself may be carried as its own parameter.
fn countLoopCarriedRecords(store: *const lir.LirStore, layouts: *const layout.Store) harness.LowerToLirHarnessError!void {
    loops_found = 0;
    loop_carried_records = 0;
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
                    const aggregate = switch (param_layout.tag) {
                        .struct_, .tag_union, .closure => true,
                        else => false,
                    };
                    if (aggregate and layouts.layoutContainsRefcounted(param_layout)) loop_carried_records += 1;
                }
            }
            try lir.BodyClone.appendSuccessors(store, &pending, id, gpa);
        }
    }
}

test "issue 13118: loops over Iter.custom that leave with `?` or `return`, and a Try fold, carry no iterator record" {
    try harness.expectLirInspectionWithOptions(app, .{ .inline_mode = .wrappers }, countLoopCarriedRecords);
    try std.testing.expect(loops_found >= 3);
    try std.testing.expectEqual(@as(usize, 0), loop_carried_records);
}
