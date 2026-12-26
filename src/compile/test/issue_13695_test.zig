//! Regression test for https://github.com/roc-lang/roc/issues/13695.
//!
//! A loop that carries a record of two dictionaries without changing them
//! rebinds each loop parameter to a borrowed alias of itself on the back
//! edge. That rebinding hands the parameter the reference it already holds,
//! so ARC must neither release the old binding nor retain the new one. The
//! program exits 0 only when the loop leaves both dictionaries intact, and
//! ARC certification rejects a release of the value being rebound.

const std = @import("std");
const lir = @import("lir");
const eval = @import("eval");
const base = @import("base");
const harness = @import("lower_to_lir_harness.zig");

const GuardedList = lir.LirStore.GuardedList;
const RunError = std.mem.Allocator.Error || eval.LirInterpreter.Error || eval.RuntimeHostEnv.LeakError || error{ TestUnexpectedResult, TestExpectedEqual };

const carry_unchanged_record_of_dicts =
    \\main! = |args| {
    \\    n = args.len()
    \\    b0 = { table: Dict.empty(), seq: Dict.empty() }
    \\    b = match b0 { { table, seq } => { table: table.insert(n, n), seq: seq.insert(n, 0.U64) } }
    \\    var $o = b
    \\    for _ in [1.U64, 2] {
    \\        $o = { table: $o.table, seq: $o.seq }
    \\    }
    \\    if $o.table.len() == 1 and $o.seq.len() == 1 Ok({}) else Err(Exit(1))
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
    var interpreter = try eval.LirInterpreter.init(std.testing.allocator, &program.store, &program.layouts, static_strings.view(), host.get_ops());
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
    _ = try interpreter.eval(.{ .proc_id = root_id, .arg_layouts = &.{arg_layout}, .ret_layout = root.ret_layout, .arg_ptr = @ptrCast(&empty_args), .ret_ptr = @ptrCast(&exit_code) });
    try std.testing.expectEqual(@as(i8, 0), exit_code);
    try host.checkForLeaks();
}

fn inspect(lowered: *const lir.CheckedPipeline.LoweredProgram) harness.LowerToLirHarnessError!void {
    runApp(lowered) catch |err| {
        std.log.err("issue 13695 app run failed: {s}", .{@errorName(err)});
        return error.TestUnexpectedResult;
    };
}

test "issue 13695: a loop carrying an unchanged record of dicts keeps both dicts alive" {
    inline for (.{ base.SpecializationStrategy.lss, base.SpecializationStrategy.boxy }) |strategy| {
        inline for (.{ lir.CheckedPipeline.InlineMode.none, lir.CheckedPipeline.InlineMode.wrappers }) |inline_mode| {
            try harness.runLoweredInspection(carry_unchanged_record_of_dicts, .{
                .specialization_strategy = strategy,
                .inline_mode = inline_mode,
            }, inspect);
        }
    }
}
