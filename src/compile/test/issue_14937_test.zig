//! repro for https://github.com/roc-lang/roc/issues/14937
//!
//! A closure read out of an unboxed record calls another closure twice. The
//! program lowers to LIR that passes ARC certification, and running it applies
//! the inner closure twice and releases every allocation.
const std = @import("std");
const eval = @import("eval");
const lir = @import("lir");
const harness = @import("lower_to_lir_harness.zig");

const source =
    \\main! = |args| {
    \\    offset = List.len(args) + 3
    \\    back = Box.unbox(Box.box({ add: |n| n + offset, twice: |f| |n| f(f(n)) }))
    \\    if ((back.twice)(back.add))(1) == 7 { Ok({}) } else { Err(Exit(1)) }
    \\}
;

fn inspect(lowered: *const lir.CheckedPipeline.LoweredProgram) harness.LowerToLirHarnessError!void {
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
    var empty_args = [_]usize{ 0, 0, 0 };
    var exit_code: i8 = -1;
    _ = interpreter.eval(.{ .proc_id = root_id, .arg_layouts = &.{arg_layout}, .ret_layout = root.ret_layout, .arg_ptr = @ptrCast(&empty_args), .ret_ptr = @ptrCast(&exit_code) }) catch return error.TestUnexpectedResult;
    try std.testing.expectEqual(@as(i8, 0), exit_code);
    host.checkForLeaks() catch return error.TestUnexpectedResult;
}

test "issue 14937: a boxed record's closure calls another closure twice" {
    try harness.runLoweredInspection(source, .{}, inspect);
}
