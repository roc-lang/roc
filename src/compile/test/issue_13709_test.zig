//! Repro for https://github.com/roc-lang/roc/issues/13709
//!
//! At `--opt=speed`, `step` updates both `List` fields of a uniquely owned
//! `Pair` record that `run` threads through a loop. Both lists stay unique
//! the whole time, so no procedure in the program (`step`, any worker it is
//! lowered into, or the loop in `run`) may retain anything: an `incref` on
//! `p.a` or `p.b` makes the `List.set` on it copy the whole list on every
//! iteration.
const std = @import("std");
const collections = @import("collections");
const lir = @import("lir");
const layout = @import("layout");
const harness = @import("lower_to_lir_harness.zig");

const source =
    \\Pair : { a : List(U64), b : List(U64) }
    \\
    \\step : Pair, U64 -> Try(Pair, [Failed])
    \\step = |p, i| {
    \\    a1 = match List.set(p.a, 0, i) { Ok(x) => x, Err(_) => List.with_capacity(2) }
    \\    a2 = match List.set(a1, 1, i + 1) { Ok(x) => x, Err(_) => List.with_capacity(2) }
    \\    b1 = match List.set(p.b, 0, i + 2) { Ok(x) => x, Err(_) => List.with_capacity(2) }
    \\    b2 = match List.set(b1, 1, i + 3) { Ok(x) => x, Err(_) => List.with_capacity(2) }
    \\    Ok({ a: a2, b: b2 })
    \\}
    \\
    \\run : U64 -> U64
    \\run = |n| {
    \\    var $p = { a: [0, 0], b: [0, 0] }
    \\    var $i = 0
    \\    while $i < n {
    \\        $p = match step($p, $i) { Ok(x) => x, Err(_) => { a: [0, 0], b: [0, 0] } }
    \\        $p = match step($p, $i) { Ok(x) => x, Err(_) => { a: [0, 0], b: [0, 0] } }
    \\        $i = $i + 1
    \\    }
    \\    List.len($p.a) + List.len($p.b)
    \\}
    \\
    \\main! = |args| {
    \\    echo!(Str.inspect(run(args.len())))
    \\    Ok({})
    \\}
;

/// The post-check settings `roc build` uses at `--opt=speed`.
const speed_options: harness.LirLoweringOptions = .{
    .inline_mode = .wrappers,
    .spec_constr_clone_inlining = .all_calls,
    .consume_dead_boxes = true,
    .list_in_place_map = true,
    .prove_ranges = true,
};

/// Fails when any procedure in the program contains an `incref`.
fn inspect(store: *const lir.LirStore, _: *const layout.Store) harness.LowerToLirHarnessError!void {
    const allocator = std.testing.allocator;
    var found_step = false;
    var retained: usize = 0;
    for (store.getProcSpecs(), 0..) |proc, index| {
        const name = store.procDebugName(@fromBackingInt(@intCast(index))) orelse "<anonymous>";
        const body = proc.body.get() orelse continue;
        if (std.mem.eql(u8, name, "step")) found_step = true;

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
        if (proc_retained != 0) std.debug.print("`{s}` (proc {d}) retains {d} value(s) with incref\n", .{ name, index, proc_retained });
        retained += proc_retained;
    }
    try std.testing.expect(found_step);
    try std.testing.expectEqual(@as(usize, 0), retained);
}

test "issue 13709 speed-mode multi-list record update retains neither list" {
    try harness.expectLirInspectionWithOptions(source, speed_options, inspect);
}
