//! Repro for https://github.com/roc-lang/roc/issues/13717
//!
//! At `--opt=speed` under the non-specializing (Boxy) lowering, `step` takes
//! `ok.names` uniquely out of the dying `ok` record and hands it to
//! `List.append(..., "b")`, so the append grows the list in place. `step` must not retain anything: an `incref` there makes
//! the append copy the whole list on every call.
const std = @import("std");
const collections = @import("collections");
const lir = @import("lir");
const layout = @import("layout");
const harness = @import("lower_to_lir_harness.zig");

const app_body =
    \\State : { names : List(Str), extra : List(U64), count : U64 }
    \\
    \\step : State, U64 -> State
    \\step = |st, i| {
    \\    xs = st.extra
    \\    tr : Try(State, [Failed])
    \\    tr = Ok({
    \\        u_extra = if List.len(xs) > 0 { xs } else { List.append(xs, i) }
    \\        { names: List.append(st.names, "a"), extra: u_extra, count: st.count + 1 }
    \\    })
    \\    match tr {
    \\        Ok(ok) => { names: List.append(ok.names, "b"), extra: ok.extra, count: ok.count + 1 }
    \\        Err(_) => { names: List.with_capacity(8), extra: List.with_capacity(8), count: 0 }
    \\    }
    \\}
    \\
    \\run : U64 -> U64
    \\run = |n| {
    \\    var $st = { names: List.with_capacity(8), extra: List.with_capacity(8), count: 0 }
    \\    var $i = 0
    \\    while $i < n {
    \\        $st = step($st, $i)
    \\        $i = $i + 1
    \\    }
    \\    List.len($st.names) + List.len($st.extra) + $st.count
    \\}
    \\
    \\main! = |args| {
    \\    echo!(run(args.len()).to_str())
    \\    Ok({})
    \\}
;

/// The post-check settings `roc build --opt=speed --specialize=no` uses.
const speed_options: harness.LirLoweringOptions = .{
    .inline_mode = .wrappers,
    .spec_constr_clone_inlining = .all_calls,
    .consume_dead_boxes = true,
    .list_in_place_map = true,
    .prove_ranges = true,
    .optimized_lir_passes = true,
    .specialization_strategy = .boxy,
};

/// Fails when any reachable `step` contains an `incref`.
fn inspect(store: *const lir.LirStore, _: *const layout.Store) harness.LowerToLirHarnessError!void {
    const allocator = std.testing.allocator;
    var found = false;
    var retained: usize = 0;
    for (store.getProcSpecs(), 0..) |proc, index| {
        const name = store.procDebugName(@fromBackingInt(@intCast(index))) orelse continue;
        if (!std.mem.eql(u8, name, "step") and !std.mem.endsWith(u8, name, ".step")) continue;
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

test "issue 13717 speed boxy step appends to a field of a match-bound record in place" {
    try harness.expectLirInspectionWithOptions(app_body, speed_options, inspect);
}
