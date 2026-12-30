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
const eval = @import("eval");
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

/// Prefix functions of `step` read nested record fields and tuple items:
/// one run reads `o.inner` whole beside `o.inner.a`, so its argument is
/// `o.inner` and it reads the field inside, and the others read `o.c`,
/// `o.t.0` and `o.t.1`. `step` takes a function, so SpecConstr is the stage
/// that inlines it. The program must compute the same values it does without
/// SpecConstr.
const nested_source =
    \\Inner : { a : List(U64), b : List(U64) }
    \\Outer : { inner : Inner, c : List(U64), t : (List(U64), U64) }
    \\
    \\count : Inner -> U64
    \\count = |r| List.len(r.a) + List.len(r.b)
    \\
    \\step : Outer, U64, (U64 -> U64) -> Try(Outer, [Failed])
    \\step = |o, i, bump| {
    \\    a1 = match List.set(o.inner.a, 0, i + count(o.inner)) { Ok(x) => x, Err(_) => [] }
    \\    c1 = match List.set(o.c, 0, i + o.t.1) { Ok(x) => x, Err(_) => [] }
    \\    t1 = match List.set(o.t.0, 1, bump(i)) { Ok(x) => x, Err(_) => [] }
    \\    Ok({ inner: { a: a1, b: o.inner.b }, c: c1, t: (t1, o.t.1 + 1) })
    \\}
    \\
    \\run : U64 -> Outer
    \\run = |n| {
    \\    var $o = { inner: { a: [0, 0], b: [5] }, c: [0], t: ([0, 0], 1) }
    \\    var $i = 0
    \\    while $i < n {
    \\        $o = match step($o, $i, |x| x + 0) { Ok(x) => x, Err(_) => { inner: { a: [], b: [] }, c: [], t: ([], 0) } }
    \\        $o = match step($o, $i, |x| x + 0) { Ok(x) => x, Err(_) => { inner: { a: [], b: [] }, c: [], t: ([], 0) } }
    \\        $i = $i + 1
    \\    }
    \\    $o
    \\}
    \\
    \\main! = |args| {
    \\    if run(args.len() + 2) == { inner: { a: [4, 0], b: [5] }, c: [5], t: ([0, 1], 5) } {
    \\        Ok({})
    \\    } else {
    \\        Err(Exit(1))
    \\    }
    \\}
;

/// A run of `step` holds calls whose operands read parts of `p`, and each
/// passes `pick` a known tag that `pick` matches on, so writing the prefix
/// function asks whether inlining each call is productive.
const known_tag_source =
    \\Pair : { a : List(U64), b : List(U64) }
    \\
    \\pick : List(U64), [First, Last, Nth(U64)] -> U64
    \\pick = |list, which| {
    \\    index = match which {
    \\        First => 0
    \\        Last => if List.len(list) == 0 { 0 } else { List.len(list) - 1 }
    \\        Nth(n) => n
    \\    }
    \\    match List.get(list, index) { Ok(x) => x, Err(_) => 0 }
    \\}
    \\
    \\step : Pair, U64 -> Try(Pair, [Failed])
    \\step = |p, i| {
    \\    a1 = match List.set(p.a, 0, i + pick(p.a, Last) + pick(p.a, Nth(1))) { Ok(x) => x, Err(_) => [] }
    \\    b1 = match List.set(p.b, 0, i + pick(p.b, First) + pick(p.b, Last)) { Ok(x) => x, Err(_) => [] }
    \\    Ok({ a: a1, b: b1 })
    \\}
    \\
    \\run : U64 -> Pair
    \\run = |n| {
    \\    var $p = { a: [1, 2], b: [3, 4] }
    \\    var $i = 0
    \\    while $i < n {
    \\        $p = match step($p, $i) { Ok(x) => x, Err(_) => { a: [], b: [] } }
    \\        $p = match step($p, $i) { Ok(x) => x, Err(_) => { a: [], b: [] } }
    \\        $i = $i + 1
    \\    }
    \\    $p
    \\}
    \\
    \\main! = |args| {
    \\    if run(args.len() + 2) == { a: [5, 2], b: [21, 4] } {
    \\        Ok({})
    \\    } else {
    \\        Err(Exit(1))
    \\    }
    \\}
;

fn expectExitsZero(lowered: *const lir.CheckedPipeline.LoweredProgram) harness.LowerToLirHarnessError!void {
    const exit_code = runMain(lowered) catch |err| {
        std.log.err("issue 13709 nested program failed: {s}", .{@errorName(err)});
        return error.TestUnexpectedResult;
    };
    std.testing.expectEqual(@as(i8, 0), exit_code) catch return error.TestUnexpectedResult;
}

fn runMain(lowered: *const lir.CheckedPipeline.LoweredProgram) (eval.LirInterpreter.Error || eval.RuntimeHostEnv.LeakError)!i8 {
    var host = eval.RuntimeHostEnv.init(std.testing.allocator);
    defer host.deinit();
    const program = &lowered.lir_result;
    var static_data = try harness.interpreterStaticData(lowered);
    defer if (static_data) |*data| data.deinit();
    var static_strings = try eval.LirInterpreter.buildStaticStrings(std.testing.allocator, &program.store);
    defer static_strings.deinit();
    var interpreter = try eval.LirInterpreter.init(
        std.testing.allocator,
        &program.store,
        &program.layouts,
        static_strings.view(),
        host.get_ops(),
    );
    defer interpreter.deinit();
    if (static_data) |*data| {
        data.install(&interpreter);
        data.ownByInterpreter(&interpreter);
    }
    const root_id = program.root_procs.items[0];
    const root = program.store.getProcSpec(root_id);
    const args = program.store.getLocalSpan(root.args);
    const arg_layout = program.store.getLocal(lir.LirStore.GuardedList.at(args, 0)).layout_idx;
    var empty_args = [_]usize{ 0, 0, 0 };
    var exit_code: i8 = -1;
    _ = try interpreter.eval(.{
        .proc_id = root_id,
        .arg_layouts = &.{arg_layout},
        .ret_layout = root.ret_layout,
        .arg_ptr = @ptrCast(&empty_args),
        .ret_ptr = @ptrCast(&exit_code),
    });
    try host.checkForLeaks();
    return exit_code;
}

fn countPrefixFunctions(app_body: []const u8, opts: harness.LirLoweringOptions) harness.LowerToLirHarnessError!u64 {
    var metrics: lir.CheckedPipeline.SpecConstrParallelMetrics = .{};
    var with_metrics = opts;
    with_metrics.spec_constr_parallel_metrics_out = &metrics;
    try harness.expectLowersToLirWithOptions(app_body, with_metrics);
    return metrics.prefix_functions;
}

test "issue 13709 prefix functions reading nested fields and tuple items compute the same values" {
    try std.testing.expect(try countPrefixFunctions(nested_source, speed_options) >= 3);
    try harness.runLoweredInspection(nested_source, speed_options, expectExitsZero);
    try harness.runLoweredInspection(nested_source, .{}, expectExitsZero);
}

test "issue 13709 prefix functions decide inlining for calls that read record parts" {
    try std.testing.expect(try countPrefixFunctions(known_tag_source, speed_options) >= 2);
    try harness.runLoweredInspection(known_tag_source, speed_options, expectExitsZero);
    try harness.runLoweredInspection(known_tag_source, .{}, expectExitsZero);
}
