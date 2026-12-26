//! Regression test for https://github.com/roc-lang/roc/issues/15066.
//!
//! A function takes a field out of a record with a rest pattern, then puts
//! that field back in an update of the rest. Under the settings
//! `--opt=dev --specialize=yes` uses, the program must lower to LIR, and the
//! returned record must hold the updated field and every untouched field.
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

/// The app exits with 0 only when the updated record holds the right fields.
fn expectAppRunsSuccessfully(lowered: *const lir.CheckedPipeline.LoweredProgram) harness.LowerToLirHarnessError!void {
    runApp(lowered) catch |err| {
        std.log.err("record rest update run failed: {s}", .{@errorName(err)});
        return error.TestUnexpectedResult;
    };
}

test "issue 15066: a record rest updated with the field its pattern took out keeps every field" {
    try harness.runLoweredInspection(
        \\push_rest = |{ items, ..rest }, x| { ..rest, items: items.append(x) }
        \\
        \\main! = |_| {
        \\    r = push_rest({ count: 7.U64, items: ["kept"] }, "next")
        \\    if r.items != ["kept", "next"] {
        \\        Err(Exit(1))
        \\    } else if r.count != 7 {
        \\        Err(Exit(2))
        \\    } else {
        \\        Ok({})
        \\    }
        \\}
    , dev_options, expectAppRunsSuccessfully);
}

test "issue 15066: a rest reads a field its pattern destructures in every pattern position" {
    try harness.runLoweredInspection(
        \\parameter = |{ items, ..rest }| items.len() + rest.items.len() + rest.count
        \\
        \\statement = |r| {
        \\    { items, ..rest } = r
        \\    { ..rest, items: items.append("next") }
        \\}
        \\
        \\guarded = |r| match r {
        \\    { items, ..rest } if rest.items.len() < 2 => { ..rest, items: items.append("next") }
        \\    { items: _, ..rest } => rest
        \\}
        \\
        \\nested = |{ inner: { items, ..deep }, ..rest }| { ..rest, inner: { ..deep, items: items.append("next") } }
        \\
        \\main! = |_| {
        \\    r = { count: 7.U64, items: ["kept"] }
        \\    if parameter(r) != 9 {
        \\        Err(Exit(1))
        \\    } else if statement(r) != { count: 7, items: ["kept", "next"] } {
        \\        Err(Exit(2))
        \\    } else if guarded(guarded(r)) != { count: 7, items: ["kept", "next"] } {
        \\        Err(Exit(3))
        \\    } else if nested({ inner: r, name: "outer" }) != { inner: { count: 7, items: ["kept", "next"] }, name: "outer" } {
        \\        Err(Exit(4))
        \\    } else if statement({ items: [] }) != { items: ["next"] } {
        \\        Err(Exit(5))
        \\    } else {
        \\        Ok({})
        \\    }
        \\}
    , dev_options, expectAppRunsSuccessfully);
}

test "issue 15066: a row variable stands for a record naming the field written outside it" {
    try harness.runLoweredInspection(
        \\strip = |{ items: _, ..rest }| rest
        \\
        \\put_back = |r, x| { ..strip(r), items: r.items.append(x) }
        \\
        \\main! = |_| {
        \\    if put_back({ count: 7.U64, items: ["kept"] }, "next") != { count: 7, items: ["kept", "next"] } {
        \\        Err(Exit(1))
        \\    } else {
        \\        Ok({})
        \\    }
        \\}
    , dev_options, expectAppRunsSuccessfully);
}
