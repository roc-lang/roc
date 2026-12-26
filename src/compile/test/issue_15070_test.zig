//! repro for https://github.com/roc-lang/roc/issues/15070
//!
//! A function compares a string field of a record, passes the record to another
//! function, and then reads the same field again. Under `--specialize=yes`
//! settings this must lower to LIR that passes ARC certification, and the
//! program must echo the right string without leaking.
const std = @import("std");
const builtins = @import("builtins");
const eval = @import("eval");
const lir = @import("lir");
const harness = @import("lower_to_lir_harness.zig");

const GuardedList = lir.LirStore.GuardedList;
const RocStr = builtins.str.RocStr;
const RunError = std.mem.Allocator.Error || eval.LirInterpreter.Error ||
    eval.RuntimeHostEnv.LeakError || error{ TestUnexpectedResult, TestExpectedEqual };

/// The post-check settings `roc build --opt=dev --specialize=yes` uses.
const dev_options: harness.LirLoweringOptions = .{
    .specialization_strategy = .lss,
    .inline_mode = lir.CheckedPipeline.dev_inline_mode,
    .spec_constr_clone_inlining = lir.CheckedPipeline.dev_spec_constr_clone_inlining,
    .consume_dead_boxes = true,
    .dev_lir = true,
    .include_internal_static_data = true,
};

/// The post-check settings `roc build --opt=size --specialize=yes` uses.
const size_options: harness.LirLoweringOptions = .{
    .specialization_strategy = .lss,
    .inline_mode = .wrappers,
    .spec_constr_clone_inlining = .all_calls,
    .spec_constr_call_pattern_copies = .replacing_original,
    .consume_dead_boxes = true,
    .list_in_place_map = true,
    .prove_ranges = true,
    .optimized_lir = true,
    .include_internal_static_data = true,
};

const app =
    \\Candidate : { backend : Str, notes : List(Str), probes : List(Str) }
    \\
    \\status : Candidate, Str -> Str
    \\status = |candidate, suffix| {
    \\    var $text = suffix
    \\    for probe in candidate.probes {
    \\        $text = "${$text} ${probe}"
    \\    }
    \\    $text
    \\}
    \\
    \\explain : List(Candidate), Str, Candidate -> Str
    \\explain = |options, suffix, chosen| {
    \\    first = options.first() ?? chosen
    \\    why = if first.backend == chosen.backend {
    \\        "preferred"
    \\    } else {
    \\        probed = status(first, suffix)
    \\        "${first.backend} ${probed}"
    \\    }
    \\    "using ${chosen.backend} (${why})"
    \\}
    \\
    \\main! = |_| {
    \\    nix = { backend: "nix", notes: ["a"], probes: ["nix-build"] }
    \\    guix = { backend: "guix", notes: ["b"], probes: ["guix-build"] }
    \\    echo!("${explain([nix, guix], "missing", guix)}\n")
    \\    Ok({})
    \\}
;

/// Stands in for the platform's `Echo.line!`, collecting what the app echoes.
const EchoHost = struct {
    ops: *builtins.host_abi.RocOps,
    output: std.ArrayList(u8) = .empty,

    fn dispatch(context: *anyopaque, call: eval.LirInterpreter.HostedCall) eval.LirInterpreter.Error!void {
        const self: *EchoHost = @ptrCast(@alignCast(context));
        std.debug.assert(std.mem.eql(u8, call.symbol, "roc_echo_line"));
        const message = std.mem.bytesToValue(RocStr, call.args[call.arg_offsets[0]..][0..@sizeOf(RocStr)]);
        // A hosted function owns its arguments.
        defer message.decref(self.ops);
        try self.output.appendSlice(std.testing.allocator, message.asSlice());
    }
};

fn runApp(lowered: *const lir.CheckedPipeline.LoweredProgram) RunError!void {
    var host = eval.RuntimeHostEnv.init(std.testing.allocator);
    defer host.deinit();
    const program = &lowered.lir_result;
    var static_data = try harness.interpreterStaticData(lowered);
    defer if (static_data) |*data| data.deinit();
    var static_strings = try eval.LirInterpreter.buildStaticStrings(std.testing.allocator, &program.store);
    defer static_strings.deinit();
    var echo_host: EchoHost = .{ .ops = host.get_ops() };
    defer echo_host.output.deinit(std.testing.allocator);
    var interpreter = try eval.LirInterpreter.initWithHostedCallHandler(
        std.testing.allocator,
        &program.store,
        &program.layouts,
        static_strings.view(),
        host.get_ops(),
        .{ .context = &echo_host, .dispatch = EchoHost.dispatch },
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
    try std.testing.expectEqualStrings("using guix (nix missing nix-build)\n", echo_host.output.items);
    try host.checkForLeaks();
}

/// Runs the lowered app, which must echo the right string, exit with 0, and leak nothing.
fn expectAppRunsSuccessfully(lowered: *const lir.CheckedPipeline.LoweredProgram) harness.LowerToLirHarnessError!void {
    runApp(lowered) catch |err| {
        std.log.err("record field reread run failed: {s}", .{@errorName(err)});
        return error.TestUnexpectedResult;
    };
}

test "issue 15070: a record field is read again after the record is passed to a function (dev)" {
    try harness.runLoweredInspection(app, dev_options, expectAppRunsSuccessfully);
}

test "issue 15070: a record field is read again after the record is passed to a function (size)" {
    try harness.runLoweredInspection(app, size_options, expectAppRunsSuccessfully);
}
