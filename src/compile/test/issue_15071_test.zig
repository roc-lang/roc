//! Regression test for https://github.com/roc-lang/roc/issues/15071.
//!
//! `add_both` makes two chained calls that each take over a record and return
//! either an updated record or an error. Lowered as an optimized build with
//! `--specialize=no` lowers it, the program must pass the ARC certifier, which
//! runs in Debug compilers and panics on a violation. The test then runs the
//! program in the LIR interpreter, where the resulting record must hold both
//! strings and nothing may leak.
const std = @import("std");
const eval = @import("eval");
const lir = @import("lir");
const harness = @import("lower_to_lir_harness.zig");

const source =
    \\Builder : { limit : U64, payloads : List(Str) }
    \\
    \\add : Builder, Str -> Try({ builder : Builder, id : U64 }, [Full(U64)])
    \\add = |{ limit, payloads }, text| {
    \\    if payloads.len() >= limit {
    \\        Err(Full(payloads.len()))
    \\    } else {
    \\        Ok({ builder: { limit, payloads: payloads.append(text) }, id: payloads.len() })
    \\    }
    \\}
    \\
    \\add_both : Builder, { a : Str, b : Str } -> Try(Builder, [Object([Full(U64)])])
    \\add_both = |builder, texts| {
    \\    first = add(builder, texts.a) ? Object
    \\    second = add(first.builder, texts.b) ? Object
    \\    Ok(second.builder)
    \\}
    \\
    \\main! = |args| {
    \\    match add_both({ limit: args.len() + 5, payloads: [] }, { a: "a", b: "b" }) {
    \\        Ok(builder) => if builder.payloads == ["a", "b"] Ok({}) else Err(Exit(1))
    \\        Err(_) => Err(Exit(2))
    \\    }
    \\}
;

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
    // A zeroed RocList is the empty args list.
    var empty_args = [_]usize{ 0, 0, 0 };
    var exit_code: i8 = -1;
    _ = interpreter.eval(.{
        .proc_id = root_id,
        .arg_layouts = &.{arg_layout},
        .ret_layout = root.ret_layout,
        .arg_ptr = @ptrCast(&empty_args),
        .ret_ptr = @ptrCast(&exit_code),
    }) catch |err| {
        switch (err) {
            error.Crash => std.debug.print("issue 15071 program crashed with message: \"{s}\"\n", .{interpreter.getCrashMessage()}),
            else => {},
        }
        return err;
    };
    try host.checkForLeaks();
    return exit_code;
}

fn expectExitsZero(lowered: *const lir.CheckedPipeline.LoweredProgram) harness.LowerToLirHarnessError!void {
    const exit_code = runMain(lowered) catch |err| {
        std.debug.print("issue 15071 program failed: {s}\n", .{@errorName(err)});
        return error.TestUnexpectedResult;
    };
    std.testing.expectEqual(@as(i8, 0), exit_code) catch return error.TestUnexpectedResult;
}

/// The post-check settings `roc build --specialize=no` uses at
/// `--opt=speed`.
const optimized_options: harness.LirLoweringOptions = .{
    .specialization_strategy = .boxy,
    .inline_mode = .wrappers,
    .spec_constr_clone_inlining = .all_calls,
    .consume_dead_boxes = true,
    .list_in_place_map = true,
    .optimized_lir = true,
    .prove_ranges = true,
};

test "issue 15071: chained calls that return an updated record or an error certify and run" {
    try harness.runLoweredInspection(source, optimized_options, expectExitsZero);
}
