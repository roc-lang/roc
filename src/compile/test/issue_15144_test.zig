//! Regression test for https://github.com/roc-lang/roc/issues/15144.
//!
//! A record is encoded, and the `encoder_for` of its field's type requires a
//! method that belongs to a type declared inside a function. The program must
//! lower and run with `--specialize=no`, where the encoded text must contain
//! what that method returns and nothing may leak.
const std = @import("std");
const eval = @import("eval");
const lir = @import("lir");
const harness = @import("lower_to_lir_harness.zig");

/// `Inner`'s `text` calls the `status` method `describe` itself requires.
const generic_function_source =
    \\Format := [Default].{
    \\    rename_field : Format, Str -> Str
    \\    rename_field = |_, name| name
    \\
    \\    encode_record : s, U64, (s, (s, Str, (s -> Try(s, [])) -> Try(s, [])) -> Try(s, [])) -> Try(s, [])
    \\    encode_record = |state, _, write_fields| write_fields(state, |field_state, _name, write_value| write_value(field_state))
    \\}
    \\
    \\Wrap(v) := [W(v)].{
    \\    encoder_for : Format -> (Wrap(v), Str -> Try(Str, [])) where [v.text : v -> Str]
    \\    encoder_for = |_| |W(v), state| Ok(Str.concat(state, v.text()))
    \\}
    \\
    \\encode : value -> Try(Str, []) where [value.encoder_for : Format -> (value, Str -> Try(Str, []))]
    \\encode = |value| {
    \\    Shape : value
    \\    Shape.encoder_for(Format.Default)(value, "")
    \\}
    \\
    \\Job := [Pending].{
    \\    status : Job -> Str
    \\    status = |_| "pending"
    \\}
    \\
    \\describe : a -> Try(Str, []) where [a.status : a -> Str]
    \\describe = |x| {
    \\    Inner := [In(a)].{
    \\        text : Inner -> Str
    \\        text = |In(v)| v.status()
    \\    }
    \\    encode({ inner: Wrap.W(Inner.In(x)) })
    \\}
    \\
    \\main! = |_args| {
    \\    if describe(Job.Pending) == Ok("pending") Ok({}) else Err(Exit(1))
    \\}
;

/// `Id` is declared in `main!`, which has no requirements of its own.
const main_source =
    \\Page(item) := [Page(item)].{
    \\    encoder_for : encoding -> (Page(item), state -> Try(state, err)) where [item.encoder_for : encoding -> (item, state -> Try(state, err))]
    \\    encoder_for = |encoding| {
    \\        Item : item
    \\        encode = Item.encoder_for(encoding)
    \\        |Page(value), state| encode(value, state)
    \\    }
    \\}
    \\
    \\main! = |args| {
    \\    Id := [Id(U64)].{
    \\        encoder_for : encoding -> (Id, state -> Try(state, err)) where [encoding.encode_str : Str, state -> Try(state, err)]
    \\        encoder_for = |_| {
    \\            Encoding : encoding
    \\            |Id(n), state| Encoding.encode_str(n.to_str(), state)
    \\        }
    \\    }
    \\    json = Json.to_str({ page: Page.Page(Id.Id(args.len() + 3)) })
    \\    if json == "{\"page\":\"3\"}" Ok({}) else Err(Exit(1))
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
            error.Crash => std.debug.print("issue 15144 program crashed with message: \"{s}\"\n", .{interpreter.getCrashMessage()}),
            else => {},
        }
        return err;
    };
    try host.checkForLeaks();
    return exit_code;
}

fn expectExitsZero(lowered: *const lir.CheckedPipeline.LoweredProgram) harness.LowerToLirHarnessError!void {
    const exit_code = runMain(lowered) catch |err| {
        std.debug.print("issue 15144 program failed: {s}\n", .{@errorName(err)});
        return error.TestUnexpectedResult;
    };
    std.testing.expectEqual(@as(i8, 0), exit_code) catch return error.TestUnexpectedResult;
}

test "issue 15144: a record field's encoder uses a method of a type declared in a generic function (specialize=no)" {
    try harness.runLoweredInspection(generic_function_source, .{ .specialization_strategy = .boxy }, expectExitsZero);
}

test "issue 15144: a record field's encoder uses a method of a type declared in a generic function (specialize=yes)" {
    try harness.runLoweredInspection(generic_function_source, .{ .specialization_strategy = .lss }, expectExitsZero);
}

test "issue 15144: a record field's encoder uses the encoder of a type declared in main (specialize=no)" {
    try harness.runLoweredInspection(main_source, .{ .specialization_strategy = .boxy }, expectExitsZero);
}

test "issue 15144: a record field's encoder uses the encoder of a type declared in main (specialize=yes)" {
    try harness.runLoweredInspection(main_source, .{ .specialization_strategy = .lss }, expectExitsZero);
}
