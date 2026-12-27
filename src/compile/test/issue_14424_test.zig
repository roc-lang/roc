//! Regression test for https://github.com/roc-lang/roc/issues/14424.
//!
//! A generic function over a recursive tag union passes the union's recursive
//! field to a call that consumes it. Under `--specialize=no` (Boxy) lowering,
//! a union that is still in use elsewhere must stay intact, and a union that
//! dies in the function must be freed completely. Each program runs in the LIR
//! interpreter, exits 0 only when every value is right, and must not leak.
const std = @import("std");
const base = @import("base");
const eval = @import("eval");
const lir = @import("lir");
const harness = @import("lower_to_lir_harness.zig");

const GuardedList = lir.LirStore.GuardedList;
const RunError = std.mem.Allocator.Error || eval.LirInterpreter.Error ||
    eval.RuntimeHostEnv.LeakError || error{ TestUnexpectedResult, TestExpectedEqual };

/// Sums over a chain twice while the chain and its string stay in use.
const total_of_shared_chain =
    \\Chain(a) := [End, Link({ item : a, next : Chain(a) })]
    \\
    \\total : Chain(a), (a -> U64) -> U64
    \\total = |chain, f| match chain {
    \\    End => 0
    \\    Link({ item, next }) => f(item) + total(next, f)
    \\}
    \\
    \\main! = |args| {
    \\    s = "a string long enough to be on the heap ${args.len().to_str()}"
    \\    chain = Chain.Link({ item: s, next: Chain.Link({ item: s, next: Chain.End }) })
    \\    first = total(chain, |x| x.count_utf8_bytes())
    \\    second = total(chain, |x| x.count_utf8_bytes())
    \\    if first != 80 {
    \\        Err(Exit(1))
    \\    } else if second != 80 {
    \\        Err(Exit(2))
    \\    } else if s != "a string long enough to be on the heap 0" {
    \\        Err(Exit(3))
    \\    } else {
    \\        Ok({})
    \\    }
    \\}
;

/// Maps a chain whose only use is the `map` call.
const map_of_unshared_chain =
    \\Chain(a) := [End, Link({ item : a, next : Chain(a) })]
    \\
    \\map : Chain(a), (a -> b) -> Chain(b)
    \\map = |chain, f| match chain {
    \\    End => Chain.End
    \\    Link({ item, next }) => Chain.Link({ item: f(item), next: map(next, f) })
    \\}
    \\
    \\main! = |args| {
    \\    match map(Chain.Link({ item: args.len(), next: Chain.End }), |x| x + 1) {
    \\        Link({ item, next: _ }) => if item == 1 { Ok({}) } else { Err(Exit(1)) }
    \\        End => Err(Exit(2))
    \\    }
    \\}
;

/// Maps a chain and then reads both the original chain and the result.
const map_of_shared_chain =
    \\Chain(a) := [End, Link({ item : a, next : Chain(a) })]
    \\
    \\map : Chain(a), (a -> b) -> Chain(b)
    \\map = |chain, f| match chain {
    \\    End => Chain.End
    \\    Link({ item, next }) => Chain.Link({ item: f(item), next: map(next, f) })
    \\}
    \\
    \\show : Chain(Str) -> Str
    \\show = |chain| match chain {
    \\    End => "."
    \\    Link({ item, next }) => "${item}, ${show(next)}"
    \\}
    \\
    \\main! = |args| {
    \\    n = args.len().to_str()
    \\    names = Chain.Link({
    \\        item: "the long name of the first person ${n}",
    \\        next: Chain.Link({ item: "the long name of the second person ${n}", next: Chain.End }),
    \\    })
    \\    loud = map(names, |x| "${x}!")
    \\    if show(names) != "the long name of the first person 0, the long name of the second person 0, ." {
    \\        Err(Exit(1))
    \\    } else if show(loud) != "the long name of the first person 0!, the long name of the second person 0!, ." {
    \\        Err(Exit(2))
    \\    } else {
    \\        Ok({})
    \\    }
    \\}
;

fn runApp(lowered: *const lir.CheckedPipeline.LoweredProgram) RunError!void {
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
    const arg_layout = program.store.getLocal(GuardedList.at(args, 0)).layout_idx;
    // A zeroed RocList is the empty args list.
    var empty_args = [_]usize{ 0, 0, 0 };
    var exit_code: i8 = -1;
    _ = interpreter.eval(.{
        .proc_id = root_id,
        .arg_layouts = &.{arg_layout},
        .ret_layout = root.ret_layout,
        .arg_ptr = @ptrCast(&empty_args),
        .ret_ptr = @ptrCast(&exit_code),
    }) catch |err| switch (err) {
        error.Crash => {
            std.log.err("issue 14424 app crashed: {s}", .{interpreter.getCrashMessage()});
            return err;
        },
        else => return err,
    };
    try std.testing.expectEqual(@as(i8, 0), exit_code);
    try host.checkForLeaks();
}

fn expectAppRuns(lowered: *const lir.CheckedPipeline.LoweredProgram) harness.LowerToLirHarnessError!void {
    runApp(lowered) catch |err| {
        std.log.err("issue 14424 app run failed: {s}", .{@errorName(err)});
        return error.TestUnexpectedResult;
    };
}

fn expectRunsUnder(source: []const u8, strategy: base.SpecializationStrategy) harness.LowerToLirHarnessError!void {
    try harness.runLoweredInspection(source, .{
        .specialization_strategy = strategy,
        .inline_mode = lir.CheckedPipeline.dev_inline_mode,
        .spec_constr_clone_inlining = lir.CheckedPipeline.dev_spec_constr_clone_inlining,
    }, expectAppRuns);
}

test "issue 14424: a generic map frees the recursive tag union it consumes under Boxy" {
    try expectRunsUnder(map_of_unshared_chain, .boxy);
}

test "issue 14424: a generic fold keeps a shared recursive tag union intact under Boxy" {
    try expectRunsUnder(total_of_shared_chain, .boxy);
}

test "issue 14424: a generic map keeps a shared recursive tag union intact under Boxy" {
    try expectRunsUnder(map_of_shared_chain, .boxy);
}

test "issue 14424: generic functions over recursive tag unions run correctly when specialized" {
    for ([_][]const u8{ map_of_unshared_chain, total_of_shared_chain, map_of_shared_chain }) |source| {
        try expectRunsUnder(source, .lss);
    }
}
