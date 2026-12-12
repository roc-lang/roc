//! Repro for https://github.com/roc-lang/roc/issues/13532
//!
//! `List.swap(xs, i, i)`, an empty `List.append_sublist`, and
//! `U64.append_le_bytes_to(_, xs, 0)` are no-ops that may hand back `xs`
//! itself. When `xs` is still shared, a following `List.set` on the returned
//! list must copy it, so `xs` keeps its original contents and the run frees
//! every allocation exactly once.
const std = @import("std");
const eval = @import("eval");
const lir = @import("lir");
const harness = @import("lower_to_lir_harness.zig");

const GuardedList = lir.LirStore.GuardedList;
const RunError = std.mem.Allocator.Error || eval.LirInterpreter.Error ||
    eval.RuntimeHostEnv.LeakError || error{ TestUnexpectedResult, TestExpectedEqual, TestExpectedError, TestUnexpectedError };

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

fn expectAppRunsSuccessfully(lowered: *const lir.CheckedPipeline.LoweredProgram) harness.LowerToLirHarnessError!void {
    runApp(lowered) catch |err| {
        std.log.err("issue 13532 app run failed: {s}", .{@errorName(err)});
        return error.TestUnexpectedResult;
    };
}

// `base` is a runtime heap list that stays live after the no-op, so the list
// returned by the no-op is shared with it. Setting index 0 of the returned
// list must leave `base` as `[1, 1, 1]`: `main!` returns `Ok({})` (exit 0)
// only when `base` is unchanged and the updated list holds the new value.
fn appBody(comptime noop_expr: []const u8, comptime elem: []const u8) []const u8 {
    return 
    \\main! = |args| {
    \\    base = List.repeat(1.
    ++ elem ++
        \\, List.len(args) + 3)
        \\    same = 
    ++ noop_expr ++
        \\
        \\    match List.set(same, 0, 99) {
        \\        Ok(updated) =>
        \\            if List.get(base, 0) == Ok(1) and List.get(updated, 0) == Ok(99) and List.len(base) == 3 {
        \\                Ok({})
        \\            } else {
        \\                Err(Exit(1))
        \\            }
        \\        Err(_) => Err(Exit(2))
        \\    }
        \\}
    ;
}

test "issue 13532: List.set after List.swap(xs, 0, 0) leaves the shared xs unchanged" {
    try harness.runLoweredInspection(
        appBody("match List.swap(base, 0, 0) { Ok(l) => l, Err(_) => [] }", "U64"),
        .{ .inline_mode = .wrappers },
        expectAppRunsSuccessfully,
    );
}

test "issue 13532: List.set after an empty List.append_sublist leaves the shared xs unchanged" {
    try harness.runLoweredInspection(
        appBody("List.append_sublist(base, [], { start: 0, len: 0 })", "U64"),
        .{ .inline_mode = .wrappers },
        expectAppRunsSuccessfully,
    );
}

test "issue 13532: List.set after U64.append_le_bytes_to(_, xs, 0) leaves the shared xs unchanged" {
    try harness.runLoweredInspection(
        appBody("match U64.append_le_bytes_to(0, base, 0) { Ok(l) => l, Err(_) => [] }", "U8"),
        .{ .inline_mode = .wrappers },
        expectAppRunsSuccessfully,
    );
}
