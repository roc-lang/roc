//! A record with exactly one refcounted field is updated by passing that field
//! to a list builtin that returns a `Try`, and the `??` fallback reads the same
//! field again. Under `--opt=dev --specialize=yes` settings this must lower to
//! LIR that passes ARC certification, and the program must produce the right
//! lists on both the `Ok` path and the fallback path without leaking.
const std = @import("std");
const eval = @import("eval");
const lir = @import("lir");
const harness = @import("lower_to_lir_harness.zig");

const GuardedList = lir.LirStore.GuardedList;
const RunError = std.mem.Allocator.Error || eval.LirInterpreter.Error ||
    eval.RuntimeHostEnv.LeakError || error{ TestUnexpectedResult, TestExpectedEqual };

/// The post-check settings `roc build --opt=dev --specialize=yes` uses.
const dev_options: harness.LirLoweringOptions = .{
    .specialization_strategy = .lss,
    .inline_mode = lir.CheckedPipeline.dev_inline_mode,
    .spec_constr_clone_inlining = lir.CheckedPipeline.dev_spec_constr_clone_inlining,
    .consume_dead_boxes = true,
    .dev_lir = true,
};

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
    var empty_args = [_]usize{ 0, 0, 0 };
    var exit_code: i8 = -1;
    _ = try interpreter.eval(.{
        .proc_id = root_id,
        .arg_layouts = &.{arg_layout},
        .ret_layout = root.ret_layout,
        .arg_ptr = @ptrCast(&empty_args),
        .ret_ptr = @ptrCast(&exit_code),
    });
    try std.testing.expectEqual(@as(i8, 0), exit_code);
    try host.checkForLeaks();
}

/// The app exits with 0 only when every updated record holds the right list.
fn expectAppRunsSuccessfully(lowered: *const lir.CheckedPipeline.LoweredProgram) harness.LowerToLirHarnessError!void {
    runApp(lowered) catch |err| {
        std.log.err("record field update run failed: {s}", .{@errorName(err)});
        return error.TestUnexpectedResult;
    };
}

test "issue 14077: List.update of a record's only refcounted field falls back to that field" {
    try harness.runLoweredInspection(
        \\Spec : { items : List(List(U8)), kind : U8 }
        \\
        \\change : Spec -> Spec
        \\change = |spec| {
        \\    ..spec,
        \\    items: spec.items.update(0, |x| x.update(0, |b| b + 1) ?? x) ?? spec.items,
        \\}
        \\
        \\main! = |args| {
        \\    n = args.len().to_u8_wrap()
        \\    updated = change({ items: [[n + 1]], kind: n })
        \\    inner_fallback = change({ items: [List.repeat(n, args.len())], kind: n })
        \\    fallback = change({ items: List.repeat([n], args.len()), kind: n })
        \\    if updated.items != [[2]] {
        \\        Err(Exit(1))
        \\    } else if inner_fallback.items != [[]] {
        \\        Err(Exit(2))
        \\    } else if fallback.items != [] {
        \\        Err(Exit(3))
        \\    } else {
        \\        Ok({})
        \\    }
        \\}
    , dev_options, expectAppRunsSuccessfully);
}

test "issue 14077: List.set of a record's only refcounted field falls back to that field" {
    try harness.runLoweredInspection(
        \\State : { xs : List(U64), n : U64 }
        \\
        \\step : State -> State
        \\step = |st| { ..st, xs: st.xs.set(2, (st.xs.get(2) ?? 0) + 1) ?? st.xs }
        \\
        \\main! = |args| {
        \\    n = args.len()
        \\    updated = step({ xs: [1, 2, n + 3], n })
        \\    fallback = step({ xs: [1, n + 2], n })
        \\    if updated.xs != [1, 2, 4] {
        \\        Err(Exit(1))
        \\    } else if fallback.xs != [1, 2] {
        \\        Err(Exit(2))
        \\    } else {
        \\        Ok({})
        \\    }
        \\}
    , dev_options, expectAppRunsSuccessfully);
}
