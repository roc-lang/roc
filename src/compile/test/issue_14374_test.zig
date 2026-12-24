//! Regression tests for https://github.com/roc-lang/roc/issues/14374.
//!
//! A top-level function may be made by an expression that puts a lambda in a
//! `Box` and takes it out again, and that lambda may call the function by name.
//! Specialized lowering handles the program, and calling the function
//! recurses to its base case.
const std = @import("std");
const eval = @import("eval");
const lir = @import("lir");
const harness = @import("lower_to_lir_harness.zig");

const GuardedList = lir.LirStore.GuardedList;
const RunError = std.mem.Allocator.Error || eval.LirInterpreter.Error ||
    eval.RuntimeHostEnv.LeakError || error{ TestUnexpectedResult, TestExpectedEqual };

/// Run the lowered app's `main!`, which exits nonzero when the recursive
/// function returns the wrong value.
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

fn expectAppRuns(lowered: *const lir.CheckedPipeline.LoweredProgram) harness.LowerToLirHarnessError!void {
    runApp(lowered) catch |err| {
        std.log.err("issue 14374 app run failed: {s}", .{@errorName(err)});
        return error.TestUnexpectedResult;
    };
}

fn expectSpecializedAppRuns(app_body: []const u8) harness.LowerToLirHarnessError!void {
    for ([_]lir.CheckedPipeline.InlineMode{ .none, .wrappers }) |inline_mode| {
        try harness.runLoweredInspection(app_body, .{
            .specialization_strategy = .lss,
            .inline_mode = inline_mode,
        }, expectAppRuns);
    }
}

test "issue 14374: a recursive top-level function returned by a call that boxes and unboxes it" {
    try expectSpecializedAppRuns(
        \\hold = |f| Box.unbox(Box.box(f))
        \\
        \\f : U64 -> Bool
        \\f = hold(|x| if x == 0 { True } else { f(x - 1) })
        \\
        \\main! = |_args| if f(4) { Ok({}) } else { Err(Exit(1)) }
    );
}

test "issue 14374: a recursive top-level function boxed and unboxed in its own definition" {
    try expectSpecializedAppRuns(
        \\f : U64 -> Bool
        \\f = Box.unbox(Box.box(|x| if x == 0 { True } else { f(x - 1) }))
        \\
        \\main! = |_args| if f(4) { Ok({}) } else { Err(Exit(1)) }
    );
}

test "issue 14374: a recursive method boxed and unboxed in its own definition" {
    try expectSpecializedAppRuns(
        \\Counter := [Counter].{
        \\    f : U64 -> Bool
        \\    f = Box.unbox(Box.box(|x| if x == 0 { True } else { Counter.f(x - 1) }))
        \\}
        \\
        \\main! = |_args| if Counter.f(4) { Ok({}) } else { Err(Exit(1)) }
    );
}

test "issue 14374: a recursive boxed function" {
    try expectSpecializedAppRuns(
        \\b : Box(U64 -> Bool)
        \\b = Box.box(|x| if x == 0 { True } else { (Box.unbox(b))(x - 1) })
        \\
        \\main! = |_args| if (Box.unbox(b))(4) { Ok({}) } else { Err(Exit(1)) }
    );
}

test "issue 14374: local recursive functions and boxed functions bound by one tuple" {
    try expectSpecializedAppRuns(
        \\main! = |args| {
        \\    n = List.len(args)
        \\    (f, b) = (
        \\        Box.unbox(Box.box(|x| if x == n { True } else { Box.unbox(b)(x - 1) })),
        \\        Box.box(|x| if x == n { False } else { f(x - 1) }),
        \\    )
        \\    if f(4) and Box.unbox(b)(3) { Ok({}) } else { Err(Exit(1)) }
        \\}
    );
}
