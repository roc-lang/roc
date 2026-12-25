//! Regression tests for https://github.com/roc-lang/roc/issues/14394.
//!
//! A generic function encodes a structural value holding a type declared
//! inside the function, using a format whose type parameter is undetermined.
//! Calling it from a local function of another generic function hands its
//! captured codec requirement on, and the program lowers and produces the
//! encoded value under both specialization strategies.
const std = @import("std");
const base = @import("base");
const eval = @import("eval");
const lir = @import("lir");
const harness = @import("lower_to_lir_harness.zig");

const GuardedList = lir.LirStore.GuardedList;
const RunError = std.mem.Allocator.Error || eval.LirInterpreter.Error ||
    eval.RuntimeHostEnv.LeakError || error{ TestUnexpectedResult, TestExpectedEqual };

/// `run` encodes a record through a local function that it calls.
const called_local_function =
    \\Format(p) := [Default].{
    \\    rename_field : Format, Str -> Str
    \\    rename_field = |_, name| name
    \\
    \\    encode_record : s, U64, (s, (s, Str, (s -> Try(s, [])) -> Try(s, [])) -> Try(s, [])) -> Try(s, [])
    \\    encode_record = |state, _, write_fields| write_fields(state, |field_state, _name, write_value| write_value(field_state))
    \\}
    \\
    \\encode_wrapped : a -> Try(Str, [])
    \\    where [a.to_str : a -> Str]
    \\encode_wrapped = |x| {
    \\    Inner := [In(a)].{
    \\        encoder_for : Format -> (Inner, Str -> Try(Str, []))
    \\        encoder_for = |_format| |In(v), state| Ok(state.concat(v.to_str()))
    \\    }
    \\
    \\    encode : value -> Try(Str, [])
    \\        where [value.encoder_for : Format -> (value, Str -> Try(Str, []))]
    \\    encode = |v| {
    \\        Shape : value
    \\        Shape.encoder_for(Format.Default)(v, "")
    \\    }
    \\
    \\    encode({ inner: Inner.In(x) })
    \\}
    \\
    \\run : a -> Try(Str, [])
    \\    where [a.to_str : a -> Str]
    \\run = |x| {
    \\    go = |_| encode_wrapped(x)
    \\    go({})
    \\}
    \\
    \\main! = |_args| {
    \\    if run(5.U64) == Ok("5") { Ok({}) } else { Err(Exit(1)) }
    \\}
;

/// `run` declares a local function that encodes a tuple, and never calls it.
const uncalled_local_function =
    \\Fmt(p) := [Fmt].{
    \\    encode_tuple = |state, _, write| write(state, |st, w| w(st))
    \\}
    \\
    \\encode : v -> Try(U64, [])
    \\    where [v.encoder_for : Fmt -> (v, U64 -> Try(U64, []))]
    \\encode = |v| {
    \\    T : v
    \\    T.encoder_for(Fmt.Fmt)(v, 0)
    \\}
    \\
    \\encode_wrapped : a -> Try(U64, [])
    \\encode_wrapped = |x| {
    \\    Inner := [In(a)].{
    \\        encoder_for : Fmt -> (Inner, U64 -> Try(U64, []))
    \\        encoder_for = |_| |_, n| Ok(n + 1)
    \\    }
    \\    encode((Inner.In(x), Inner.In(x)))
    \\}
    \\
    \\run : a -> U64
    \\run = |x| {
    \\    _go = |_| encode_wrapped(x)
    \\    1.U64
    \\}
    \\
    \\main! = |_args| {
    \\    if run({}) == 1 { Ok({}) } else { Err(Exit(1)) }
    \\}
;

/// Run the lowered app's `main!`, which exits nonzero when a value comes
/// back wrong.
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
        std.log.err("issue 14394 app run failed: {s}", .{@errorName(err)});
        return error.TestUnexpectedResult;
    };
}

fn expectRuns(source: []const u8, strategy: base.SpecializationStrategy) harness.LowerToLirHarnessError!void {
    try harness.runLoweredInspection(source, .{ .specialization_strategy = strategy }, expectAppRuns);
}

test "issue 14394: a called local function encodes a record of a function-local type, specialized" {
    try expectRuns(called_local_function, .lss);
}

test "issue 14394: a called local function encodes a record of a function-local type, boxy" {
    try expectRuns(called_local_function, .boxy);
}

test "issue 14394: an uncalled local function encodes a tuple of a function-local type, specialized" {
    try expectRuns(uncalled_local_function, .lss);
}

test "issue 14394: an uncalled local function encodes a tuple of a function-local type, boxy" {
    try expectRuns(uncalled_local_function, .boxy);
}
