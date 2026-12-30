//! Regression tests for https://github.com/roc-lang/roc/issues/15066.
//!
//! A record pattern's `..rest` holds the fields the pattern does not name.
//! Under the settings `--opt=dev --specialize=yes` uses, programs that take
//! records apart that way must lower to LIR and give the right values.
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

test "issue 15066: a record rest holds, reads and updates the fields its pattern leaves in every pattern position" {
    try harness.runLoweredInspection(
        \\parameter = |{ count, ..rest }| rest.items.len() + count
        \\
        \\statement = |r| {
        \\    { count: _, ..rest } = r
        \\    { ..rest, items: rest.items.append("next") }
        \\}
        \\
        \\guarded = |r| match r {
        \\    { count, ..rest } if rest.items.len() < count => { ..rest, items: rest.items.append("next") }
        \\    { count: _, ..rest } => rest
        \\}
        \\
        \\nested = |{ inner: { count: _, ..deep }, ..rest }| ({ ..deep, items: deep.items.append("next") }, rest)
        \\
        \\strip = |{ count: _, ..rest }| rest
        \\
        \\push_stripped = |f, r| { ..f(r), items: r.items.append("next") }
        \\
        \\main! = |_| {
        \\    r = { count: 2.U64, items: ["kept"], tag: "t" }
        \\    full = { count: 1.U64, items: ["kept"], tag: "t" }
        \\    pushed = { items: ["kept", "next"], tag: "t" }
        \\    if parameter(r) != 3 {
        \\        Err(Exit(1))
        \\    } else if statement(r) != pushed {
        \\        Err(Exit(2))
        \\    } else if guarded(r) != pushed or guarded(full) != { items: ["kept"], tag: "t" } {
        \\        Err(Exit(3))
        \\    } else if nested({ inner: r, name: "outer" }) != (pushed, { name: "outer" }) {
        \\        Err(Exit(4))
        \\    } else if push_stripped(strip, r) != pushed {
        \\        Err(Exit(5))
        \\    } else {
        \\        Ok({})
        \\    }
        \\}
    , dev_options, expectAppRunsSuccessfully);
}

// The signature of `count_strips` does not show that the functions its body
// counts take a record with a second `items`, so its callers can pass a record
// that has one. No value has that record's type, so nothing can call them.
test "issue 15066: a generic function's instance whose hidden record type names a field twice still runs" {
    // With no other field, the rest's own row is empty once `items` is taken.
    inline for (.{ "3.U64", "\"three\"", "3.U64, tag: \"t\"", "\"three\", tag: \"t\"" }) |fields| {
        try harness.runLoweredInspection(
            \\strips : r -> List({ items : U64, ..r } -> r)
            \\strips = |_| [|{ items: _, ..rest }| rest]
            \\
            \\count_strips = |{ n: _, ..rest }| strips(rest).len()
            \\
            \\main! = |_| {
            \\    if count_strips({ n: 1.U64, items:
        ++ " " ++ fields ++
            \\ }) == 1 {
            \\        Ok({})
            \\    } else {
            \\        Err(Exit(1))
            \\    }
            \\}
        , dev_options, expectAppRunsSuccessfully);
    }
}

test "issue 15066: a hidden record type keeps each occurrence of its field through later uses of the row" {
    // Each body relates the row variable again after `items` is already in it.
    inline for (.{
        \\strips : r -> List({ items : U64, ..r } -> r)
        \\strips = |_| [|{ items: _, ..rest }| rest]
        \\
        \\count_strips = |{ n: _, ..rest }| {
        \\    var $count = 0.U64
        \\    for f in strips(rest) {
        \\        g = f
        \\        $count = $count + [g].len()
        \\    }
        \\    $count
        \\}
        ,
        \\strips : r -> List((r, { items : U64, ..r } -> U64))
        \\strips = |_| [|_, { items, .. }| items]
        \\
        \\count_strips = |{ n: _, ..rest }| strips(rest).map(|f| [f].len()).len()
    }) |functions| {
        inline for (.{ "3.U64", "\"three\", tag: \"t\"" }) |fields| {
            try harness.runLoweredInspection(functions ++ "\n\n" ++
                \\main! = |_| {
                \\    if count_strips({ n: 1.U64, items:
            ++ " " ++ fields ++
                \\ }) == 1 {
                \\        Ok({})
                \\    } else {
                \\        Err(Exit(1))
                \\    }
                \\}
            , dev_options, expectAppRunsSuccessfully);
        }
    }
}
