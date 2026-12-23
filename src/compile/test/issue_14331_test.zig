//! Regression tests for https://github.com/roc-lang/roc/issues/14331.
//!
//! An unannotated function can `return` the result of a generic call that
//! produces no error on one path and return an error on another. Specializing
//! it gives both paths the function's one result type, so the program lowers
//! and every path returns its own value.
const std = @import("std");
const base = @import("base");
const eval = @import("eval");
const lir = @import("lir");
const harness = @import("lower_to_lir_harness.zig");

const GuardedList = lir.LirStore.GuardedList;
const RunError = std.mem.Allocator.Error || eval.LirInterpreter.Error ||
    eval.RuntimeHostEnv.LeakError || error{ TestUnexpectedResult, TestExpectedEqual };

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
        std.log.err("issue 14331 app run failed: {s}", .{@errorName(err)});
        return error.TestUnexpectedResult;
    };
}

test "issue 14331: an early return of an infallible generic call lowers beside an error with a payload" {
    try harness.runLoweredInspection(
        \\check = |n| if n > 3.I64 { Err(TooBig(n)) } else { Ok(n) }
        \\
        \\f = |n| {
        \\    if check(n)? > 1 {
        \\        return ["a"].map_try(|s| Ok(s))
        \\    }
        \\    Ok([])
        \\}
        \\
        \\main! = |_args| {
        \\    if Str.inspect(f(2)) == "Ok([\"a\"])" { Ok({}) } else { Err(Exit(1)) }
        \\}
    , .{ .specialization_strategy = .lss }, expectAppRuns);
}

test "issue 14331: an early return of an infallible generic call keeps an error without a payload" {
    try harness.runLoweredInspection(
        \\check = |n| if n > 3.I64 { Err(Neg) } else { Ok(n) }
        \\
        \\f = |n| {
        \\    if n == 1.I64 {
        \\        return ["a"].map_try(|s| Ok(s))
        \\    }
        \\    _v = check(n)?
        \\    Ok([])
        \\}
        \\
        \\main! = |_args| {
        \\    out = Str.concat(Str.inspect(f(2)), Str.inspect(f(9)))
        \\    if out == "Ok([])Err(Neg)" { Ok({}) } else { Err(Exit(1)) }
        \\}
    , .{ .specialization_strategy = .lss }, expectAppRuns);
}

test "issue 14331: early returns of every shape cross into a wider composed result" {
    const source =
        \\check = |n| if n > 3.I64 { Err(TooBig(n)) } else { Ok(n) }
        \\
        \\same = |x| x
        \\
        \\# A destructured argument binds around the body.
        \\destructured = |(n, s)| {
        \\    if check(n)? > 1 {
        \\        return [s].map_try(|x| Ok(x))
        \\    }
        \\    Ok([])
        \\}
        \\
        \\# The returned value is a read.
        \\named = |n, s| {
        \\    if check(n)? > 1 {
        \\        r = [s].map_try(|x| Ok(x))
        \\        return r
        \\    }
        \\    Ok([])
        \\}
        \\
        \\# One return is a construction and another a call, before a body that is a call.
        \\several = |n, s| {
        \\    if n == 0 {
        \\        return Ok([s, s])
        \\    }
        \\    if check(n)? > 1 {
        \\        return same(Ok([s]))
        \\    }
        \\    [s, s, s].map_try(|x| Ok(x))
        \\}
        \\
        \\# The return leaves a match inside a loop.
        \\looped = |items| {
        \\    for item in items {
        \\        match check(item)? {
        \\            2 => { return ["two"].map_try(|x| Ok(x)) }
        \\            _ => {}
        \\        }
        \\    }
        \\    Ok([])
        \\}
        \\
        \\# The payload is an iterator, whose representation the callee chooses.
        \\iterated = |n, s| {
        \\    if check(n)? > 1 {
        \\        return same(Ok([s, s].iter()))
        \\    }
        \\    Ok([s].iter())
        \\}
        \\
        \\count = |r| match r {
        \\    Ok(it) => {
        \\        var $c = 0.I64
        \\        for _x in it { $c = $c + 1 }
        \\        $c
        \\    }
        \\    Err(_) => -1
        \\}
        \\
        \\# The composed result has an error `?` wrapped beside one it passed on.
        \\wrapped = |n| {
        \\    _a = check(n) ? Wrapped
        \\    if check(n + 1)? > 2 {
        \\        return same(Ok("early"))
        \\    }
        \\    Ok("late")
        \\}
        \\
        \\main! = |_args| {
        \\    out = [
        \\        Str.inspect((destructured((1, "a")), destructured((2, "a")), destructured((9, "a")))),
        \\        Str.inspect((named(1, "a"), named(2, "a"), named(9, "a"))),
        \\        Str.inspect((several(0, "a"), several(1, "a"), several(2, "a"), several(9, "a"))),
        \\        Str.inspect((looped([1, 2]), looped([1]), looped([1, 8, 2]))),
        \\        Str.inspect((count(iterated(1, "a")), count(iterated(2, "a")), count(iterated(9, "a")))),
        \\        Str.inspect((wrapped(1), wrapped(2), wrapped(3), wrapped(4))),
        \\    ]
        \\    expected = [
        \\        "(Ok([]), Ok([\"a\"]), Err(TooBig(9)))",
        \\        "(Ok([]), Ok([\"a\"]), Err(TooBig(9)))",
        \\        "(Ok([\"a\", \"a\"]), Ok([\"a\", \"a\", \"a\"]), Ok([\"a\"]), Err(TooBig(9)))",
        \\        "(Ok([\"two\"]), Ok([]), Err(TooBig(8)))",
        \\        "(1, 2, -1)",
        \\        "(Ok(\"late\"), Ok(\"early\"), Err(TooBig(4)), Err(Wrapped(TooBig(4))))",
        \\    ]
        \\    if out == expected { Ok({}) } else { Err(Exit(1)) }
        \\}
    ;
    for ([_]base.SpecializationStrategy{ .lss, .boxy }) |strategy| {
        try harness.runLoweredInspection(source, .{ .specialization_strategy = strategy }, expectAppRuns);
    }
}
