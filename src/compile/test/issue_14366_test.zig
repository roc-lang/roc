//! Regression tests for https://github.com/roc-lang/roc/issues/14366.
//!
//! A local function may be called while its type is still being inferred,
//! because it calls its enclosing function or a method declared further down.
//! The call supplies everything the local function's `where` requirements and
//! literals need, so the program lowers and gives the right answer under both
//! specialization strategies.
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

fn inspectRun(lowered: *const lir.CheckedPipeline.LoweredProgram) harness.LowerToLirHarnessError!void {
    runApp(lowered) catch |err| {
        std.log.err("issue 14366 app run failed: {s}", .{@errorName(err)});
        return error.TestUnexpectedResult;
    };
}

fn expectAppRuns(app_body: []const u8, strategy: base.SpecializationStrategy) harness.LowerToLirHarnessError!void {
    try harness.runLoweredInspection(app_body, .{ .specialization_strategy = strategy }, inspectRun);
}

const recursive_find =
    \\find = |items, item| {
    \\    next = |rest, x| find(rest, x)
    \\    match items {
    \\        [] => False
    \\        [first, .. as rest] => first == item or next(rest, item)
    \\    }
    \\}
    \\
    \\main! = |_args| {
    \\    if find([1.U64, 2], 2) and !find([1.U64, 2], 3) { Ok({}) } else { Err(Exit(1)) }
    \\}
;

test "issue 14366: a recursive function calls itself from a local helper, specialized" {
    try expectAppRuns(recursive_find, .lss);
}

test "issue 14366: a recursive function calls itself from a local helper, boxy" {
    try expectAppRuns(recursive_find, .boxy);
}

const recursive_equality =
    \\outer = |v| {
    \\    inner = |x| outer(x)
    \\    if True { v == v } else { inner(v) }
    \\}
    \\
    \\main! = |_args| {
    \\    if outer("s") { Ok({}) } else { Err(Exit(1)) }
    \\}
;

test "issue 14366: a local helper calls its enclosing function, which needs is_eq, specialized" {
    try expectAppRuns(recursive_equality, .lss);
}

test "issue 14366: a local helper calls its enclosing function, which needs is_eq, boxy" {
    try expectAppRuns(recursive_equality, .boxy);
}

const recursive_literal =
    \\outer = |v| {
    \\    inner = |x| outer(x)
    \\    if True { v == "a" } else { inner(v) }
    \\}
    \\
    \\main! = |_args| {
    \\    if outer("a") { Ok({}) } else { Err(Exit(1)) }
    \\}
;

test "issue 14366: a local helper calls its enclosing function, which compares with a literal, specialized" {
    try expectAppRuns(recursive_literal, .lss);
}

test "issue 14366: a local helper calls its enclosing function, which compares with a literal, boxy" {
    try expectAppRuns(recursive_literal, .boxy);
}

const recursive_encoder =
    \\outer = |v, done| {
    \\    inner = |x| outer(x, True)
    \\    if done { Json.to_str(v) } else { inner(v) }
    \\}
    \\
    \\main! = |_args| {
    \\    if outer([1.U8], False) == "[1]" { Ok({}) } else { Err(Exit(1)) }
    \\}
;

test "issue 14366: a local helper calls its enclosing function, which needs an encoder, specialized" {
    try expectAppRuns(recursive_encoder, .lss);
}

test "issue 14366: a local helper calls its enclosing function, which needs an encoder, boxy" {
    try expectAppRuns(recursive_encoder, .boxy);
}

const later_method =
    \\main! = |_args| {
    \\    if receipt(3.I64) == "Bork: 3" { Ok({}) } else { Err(Exit(1)) }
    \\}
    \\
    \\receipt = |price| {
    \\    line = |item| Shop.("Bork").line(item)
    \\    line(price)
    \\}
    \\
    \\Shop := Str.{
    \\    line = |Shop.(name), item| "${name}: ${item.to_str()}"
    \\}
;

test "issue 14366: a local helper calls a method declared further down, specialized" {
    try expectAppRuns(later_method, .lss);
}

test "issue 14366: a local helper calls a method declared further down, boxy" {
    try expectAppRuns(later_method, .boxy);
}

const helper_as_value =
    \\outer = |v, n| {
    \\    inner = |x, m| outer(x, m)
    \\    helpers = [inner]
    \\    if n == 0.U64 {
    \\        v == v
    \\    } else {
    \\        match helpers {
    \\            [f, ..] => f(v, n - 1)
    \\            [] => False
    \\        }
    \\    }
    \\}
    \\
    \\main! = |_args| {
    \\    if outer("s", 2) { Ok({}) } else { Err(Exit(1)) }
    \\}
;

test "issue 14366: a local helper that calls its enclosing function is stored in a list, specialized" {
    try expectAppRuns(helper_as_value, .lss);
}

test "issue 14366: a local helper that calls its enclosing function is stored in a list, boxy" {
    try expectAppRuns(helper_as_value, .boxy);
}

// `inner` captures `k`, so it stays a local procedure, and `v == v` is a
// requirement about the whole record that `v`'s open row ends.
const capturing_open_record =
    \\outer = |v, n| {
    \\    k = n
    \\    inner = |x| outer(x, k - 1)
    \\    if n == 0.U64 { v == v and v.x == 1.U8 } else { inner(v) }
    \\}
    \\
    \\main! = |_args| {
    \\    if outer({ x: 1, y: "s" }, 2) { Ok({}) } else { Err(Exit(1)) }
    \\}
;

test "issue 14366: a capturing helper passes its enclosing function an open record, specialized" {
    try expectAppRuns(capturing_open_record, .lss);
}

test "issue 14366: a capturing helper passes its enclosing function an open record, boxy" {
    try expectAppRuns(capturing_open_record, .boxy);
}

// `outer` calls one method of its argument twice, and the method needs an
// encoder, so a use of `inner` states what each call's callable requires.
const method_called_twice =
    \\Shower(a) := { item : a }.{
    \\    show = |shower, value| Json.to_str((shower.item, value))
    \\}
    \\
    \\outer = |v, n| {
    \\    inner = |x, m| outer(x, m)
    \\    if n == 0.U64 { "${v.show(1.U8)} ${v.show(2.U8)}" } else { inner(v, n - 1) }
    \\}
    \\
    \\main! = |_args| {
    \\    if outer(Shower.{ item: "s" }, 2) == "[\"s\",1] [\"s\",2]" { Ok({}) } else { Err(Exit(1)) }
    \\}
;

test "issue 14366: a local helper's enclosing function calls a method twice, specialized" {
    try expectAppRuns(method_called_twice, .lss);
}

test "issue 14366: a local helper's enclosing function calls a method twice, boxy" {
    try expectAppRuns(method_called_twice, .boxy);
}

const capturing_method_called_twice =
    \\Shower(a) := { item : a }.{
    \\    show = |shower, value| Json.to_str((shower.item, value))
    \\}
    \\
    \\outer = |v, n| {
    \\    k = n
    \\    inner = |x| outer(x, k - 1)
    \\    if n == 0.U64 { "${v.show(1.U8)} ${v.show(2.U8)}" } else { inner(v) }
    \\}
    \\
    \\main! = |_args| {
    \\    if outer(Shower.{ item: "s" }, 2) == "[\"s\",1] [\"s\",2]" { Ok({}) } else { Err(Exit(1)) }
    \\}
;

test "issue 14366: a capturing helper's enclosing function calls a method twice, specialized" {
    try expectAppRuns(capturing_method_called_twice, .lss);
}

test "issue 14366: a capturing helper's enclosing function calls a method twice, boxy" {
    try expectAppRuns(capturing_method_called_twice, .boxy);
}
