//! Regression test for https://github.com/roc-lang/roc/issues/15131.
//!
//! An unannotated function that calls `is_eq` on its arguments can be used on
//! two records. Specializing it compares the records structurally, so the
//! program lowers, and running it finds equal records equal and different
//! records different.
const std = @import("std");
const eval = @import("eval");
const lir = @import("lir");
const harness = @import("lower_to_lir_harness.zig");

const source =
    \\same = |x, y| x.is_eq(y)
    \\
    \\main! = |args| {
    \\    n = args.len()
    \\    if !same({ n: n }, { n: 0 }) {
    \\        Err(Exit(1))
    \\    } else if same({ n: n }, { n: 1 }) {
    \\        Err(Exit(2))
    \\    } else {
    \\        Ok({})
    \\    }
    \\}
;

fn expectMainSucceeds(lowered: *const lir.CheckedPipeline.LoweredProgram) harness.LowerToLirHarnessError!void {
    const result = &lowered.lir_result;
    var host = eval.RuntimeHostEnv.init(std.testing.allocator);
    defer host.deinit();
    var static_data = try harness.interpreterStaticData(lowered);
    defer if (static_data) |*data| data.deinit();
    var strings = try eval.LirInterpreter.buildStaticStrings(std.testing.allocator, &result.store);
    defer strings.deinit();
    var interpreter = try eval.LirInterpreter.init(std.testing.allocator, &result.store, &result.layouts, strings.view(), host.get_ops());
    defer interpreter.deinit();
    if (static_data) |*data| {
        data.install(&interpreter);
        data.ownByInterpreter(&interpreter);
    }
    const root_id = result.root_procs.items[0];
    const root = result.store.getProcSpec(root_id);
    const args = result.store.getLocalSpan(root.args);
    const arg_layout = result.store.getLocal(lir.LirStore.GuardedList.at(args, 0)).layout_idx;
    // A zeroed RocList is the empty args list.
    var empty_args = [_]usize{ 0, 0, 0 };
    var exit_code: i8 = -1;
    _ = interpreter.eval(.{
        .proc_id = root_id,
        .arg_layouts = &.{arg_layout},
        .ret_layout = root.ret_layout,
        .arg_ptr = @ptrCast(&empty_args),
        .ret_ptr = @ptrCast(&exit_code),
    }) catch return error.TestUnexpectedResult;
    try std.testing.expectEqual(@as(i8, 0), exit_code);
    host.checkForLeaks() catch return error.TestUnexpectedResult;
}

test "issue 15131: an unannotated function calling is_eq compares two records when specialized" {
    try harness.runLoweredInspection(source, .{ .specialization_strategy = .lss }, expectMainSucceeds);
}
