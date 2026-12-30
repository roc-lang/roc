//! Repro for https://github.com/roc-lang/roc/issues/14173.
//!
//! A nominal type may have a method that is named `is_eq` or `to_hash` but
//! whose type is not that of an equality or hash method. Such a method is an
//! ordinary method: a program that never compares or hashes the type lowers
//! and runs under both specialization strategies. Each program exits 0 only
//! when the value it reads back is right.
const std = @import("std");
const base = @import("base");
const eval = @import("eval");
const lir = @import("lir");
const harness = @import("lower_to_lir_harness.zig");

const GuardedList = lir.LirStore.GuardedList;
const RunError = std.mem.Allocator.Error || eval.LirInterpreter.Error ||
    eval.RuntimeHostEnv.LeakError || error{ TestUnexpectedResult, TestExpectedEqual };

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
        std.log.err("issue 14173 app run failed: {s}", .{@errorName(err)});
        return error.TestUnexpectedResult;
    };
}

fn expectRuns(app_body: []const u8) harness.LowerToLirHarnessError!void {
    for ([_]base.SpecializationStrategy{ .lss, .boxy }) |strategy| {
        try harness.runLoweredInspection(app_body, .{ .specialization_strategy = strategy }, expectAppRuns);
    }
}

/// Passing the value to a generic function has boxy lowering describe
/// `Box2(U64)` at runtime, methods included.
const read_item =
    \\
    \\identity : a -> a
    \\identity = |x| x
    \\
    \\main! = |_args| {
    \\    x : Box2(U64)
    \\    x = identity({ item: 1 })
    \\    if x.item.to_str() == "1" { Ok({}) } else { Err(Exit(1)) }
    \\}
;

test "issue 14173: a generic type may have an is_eq method with one argument" {
    try expectRuns(
        \\Box2(a) := { item : a }.{
        \\    is_eq : Box2(a) -> Bool
        \\    is_eq = |_| True
        \\}
    ++ read_item);
}

test "issue 14173: a generic type may have an is_eq method with three arguments" {
    try expectRuns(
        \\Box2(a) := { item : a }.{
        \\    is_eq : Box2(a), Box2(a), Box2(a) -> Bool
        \\    is_eq = |_, _, _| True
        \\}
    ++ read_item);
}

test "issue 14173: a generic type may have a to_hash method with one argument" {
    try expectRuns(
        \\Box2(a) := { item : a }.{
        \\    to_hash : Box2(a) -> U64
        \\    to_hash = |_| 0
        \\}
    ++ read_item);
}

test "issue 14173: a generic type may have a to_hash method with three arguments" {
    try expectRuns(
        \\Box2(a) := { item : a }.{
        \\    to_hash : Box2(a), Hasher, U64 -> Hasher
        \\    to_hash = |_, hasher, _| hasher
        \\}
    ++ read_item);
}

test "issue 14173: a type may have an is_eq method whose first argument is another type" {
    try expectRuns(
        \\W := {}.{
        \\    is_eq : Try({}, {}), W -> Bool
        \\    is_eq = |_, _| True
        \\}
        \\
        \\main! = |_args| {
        \\    if Str.inspect(W.{}) == "{}" { Ok({}) } else { Err(Exit(1)) }
        \\}
    );
}
