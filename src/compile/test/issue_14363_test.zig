//! Repro for https://github.com/roc-lang/roc/issues/14363
//!
//! A function without an annotation can pass its argument on to a function
//! whose `where` clause requires an encoder for a row variable. The inferred
//! type keeps the whole row and its requirement, so each program checks
//! cleanly and encodes every field or tag its caller supplies. Each program
//! exits 0 only when the encoded text is correct. The number each one encodes is
//! the length of its (empty) argument list, so the comparison runs in the program.

const std = @import("std");
const base = @import("base");
const eval = @import("eval");
const lir = @import("lir");
const harness = @import("lower_to_lir_harness.zig");

const GuardedList = lir.LirStore.GuardedList;
const RunError = std.mem.Allocator.Error || eval.LirInterpreter.Error || eval.RuntimeHostEnv.LeakError || error{ TestUnexpectedResult, TestExpectedEqual };

const called_from_annotated_function =
    \\encode : { id : Str, ..rest } -> Str where [rest.Json.Encodable([])]
    \\encode = |r| Json.to_str(r)
    \\
    \\label = |r| encode(r)
    \\
    \\outer : { id : Str, ..rest } -> Str where [rest.Json.Encodable([])]
    \\outer = |r| label(r)
    \\
    \\main! = |args| {
    \\    if outer({ id: "a", n: args.len() }) == "{\"id\":\"a\",\"n\":0}" Ok({}) else Err(Exit(1))
    \\}
;

const tag_row =
    \\tagit : [A, ..r] -> Str where [r.Json.Encodable([])]
    \\tagit = |t| Json.to_str(t)
    \\
    \\via = |t| tagit(t)
    \\
    \\main! = |args| {
    \\    if via(B(args.len())) == tagit(B(args.len())) Ok({}) else Err(Exit(1))
    \\}
;

const called_directly =
    \\encode : { id : Str, ..rest } -> Str where [rest.Json.Encodable([])]
    \\encode = |r| Json.to_str(r)
    \\
    \\label = |r| encode(r)
    \\
    \\main! = |args| {
    \\    if label({ id: "a", n: args.len() }) == "{\"id\":\"a\",\"n\":0}" Ok({}) else Err(Exit(1))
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
        std.log.err("issue 14363 app run failed: {s}", .{@errorName(err)});
        return error.TestUnexpectedResult;
    };
}

fn expectExitsZero(source: []const u8, strategy: base.SpecializationStrategy) harness.LowerToLirHarnessError!void {
    try harness.runLoweredInspection(source, .{ .specialization_strategy = strategy }, inspect);
}

test "issue 14363: an annotated caller of an unannotated forwarder encodes the whole record under boxy" {
    try expectExitsZero(called_from_annotated_function, .boxy);
}

test "issue 14363: an annotated caller of an unannotated forwarder encodes the whole record under lss" {
    try expectExitsZero(called_from_annotated_function, .lss);
}

test "issue 14363: an unannotated forwarder of a tag row encodes the caller's tag under boxy" {
    try expectExitsZero(tag_row, .boxy);
}

test "issue 14363: an unannotated forwarder of a tag row encodes the caller's tag under lss" {
    try expectExitsZero(tag_row, .lss);
}

test "issue 14363: an unannotated forwarder of a record row encodes the whole record under boxy" {
    try expectExitsZero(called_directly, .boxy);
}

test "issue 14363: an unannotated forwarder of a record row encodes the whole record under lss" {
    try expectExitsZero(called_directly, .lss);
}
