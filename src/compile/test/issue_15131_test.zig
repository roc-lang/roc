//! Regression test for https://github.com/roc-lang/roc/issues/15131.
//!
//! An unannotated function that calls `is_eq` on its arguments can be used on
//! two records. Specializing it compares the records structurally, so the
//! program lowers, and running it finds equal records equal and different
//! records different.
const std = @import("std");
const eval = @import("eval");
const lir = @import("lir");
const harness = @import("lower_to_lir_harness.zig");

const source =
    \\same = |x, y| x.is_eq(y)
    \\
    \\main! = |args| {
    \\    n = args.len()
    \\    if !same({ n: n }, { n: 0 }) {
    \\        Err(Exit(1))
    \\    } else if same({ n: n }, { n: 1 }) {
    \\        Err(Exit(2))
    \\    } else {
    \\        Ok({})
    \\    }
    \\}
;

fn expectMainSucceeds(lowered: *const lir.CheckedPipeline.LoweredProgram) harness.LowerToLirHarnessError!void {
    const result = &lowered.lir_result;
    var host = eval.RuntimeHostEnv.init(std.testing.allocator);
    defer host.deinit();
    var static_data = try harness.interpreterStaticData(lowered);
    defer if (static_data) |*data| data.deinit();
    var strings = try eval.LirInterpreter.buildStaticStrings(std.testing.allocator, &result.store);
    defer strings.deinit();
    var interpreter = try eval.LirInterpreter.init(std.testing.allocator, &result.store, &result.layouts, strings.view(), host.get_ops());
    defer interpreter.deinit();
    if (static_data) |*data| {
        data.install(&interpreter);
        data.ownByInterpreter(&interpreter);
    }
    const root_id = result.root_procs.items[0];
    const root = result.store.getProcSpec(root_id);
    const args = result.store.getLocalSpan(root.args);
    const arg_layout = result.store.getLocal(lir.LirStore.GuardedList.at(args, 0)).layout_idx;
    // A zeroed RocList is the empty args list.
    var empty_args = [_]usize{ 0, 0, 0 };
    var exit_code: i8 = -1;
    _ = interpreter.eval(.{
        .proc_id = root_id,
        .arg_layouts = &.{arg_layout},
        .ret_layout = root.ret_layout,
        .arg_ptr = @ptrCast(&empty_args),
        .ret_ptr = @ptrCast(&exit_code),
    }) catch return error.TestUnexpectedResult;
    try std.testing.expectEqual(@as(i8, 0), exit_code);
    host.checkForLeaks() catch return error.TestUnexpectedResult;
}

test "issue 15131: an unannotated function calling is_eq compares two records when specialized" {
    try harness.runLoweredInspection(source, .{ .specialization_strategy = .lss }, expectMainSucceeds);
}

/// Every use of one unannotated function gets the `is_eq` of its own argument
/// types: the derived one, whose result a use may ignore, or a declared one,
/// whose result need not be a `Bool`. A map over an empty list never calls it.
const varied_uses_source =
    \\Odd := { n : U64 }.{
    \\    is_eq : Odd, U64 -> Str
    \\    is_eq = |odd, k| if odd.n == k "same" else "different"
    \\}
    \\
    \\same = |x, y| x.is_eq(y)
    \\
    \\main! = |args| {
    \\    n = args.len()
    \\    odd : Odd
    \\    odd = { n: n }
    \\    _ = same({ n: n }, { n: 1 })
    \\    never : List(Str)
    \\    never = List.map([], |x| same(x, x))
    \\    if same(odd, 0) != "same" {
    \\        Err(Exit(1))
    \\    } else if same(odd, 1) != "different" {
    \\        Err(Exit(2))
    \\    } else if !same([(n, "a")], [(0, "a")]) {
    \\        Err(Exit(3))
    \\    } else if same({ inner: { n: n } }, { inner: { n: 1 } }) {
    \\        Err(Exit(4))
    \\    } else if never.len() != 0 {
    \\        Err(Exit(5))
    \\    } else if !same(if n == 0 { Red } else { Blue }, Red) {
    \\        Err(Exit(6))
    \\    } else {
    \\        Ok({})
    \\    }
    \\}
;

test "issue 15131: each use of an unannotated is_eq call runs its own method when specialized" {
    try harness.runLoweredInspection(varied_uses_source, .{ .specialization_strategy = .lss }, expectMainSucceeds);
}

test "issue 15131: each use of an unannotated is_eq call runs its own method when not specialized" {
    try harness.runLoweredInspection(varied_uses_source, .{ .specialization_strategy = .boxy }, expectMainSucceeds);
}

/// A name taken out of a constant record is a use of its own: its open tag
/// union is decided as the plain one, so `==` and `is_eq` on it run the
/// derived comparison, at the top level and inside a function.
const destructured_constant_source =
    \\constant = { tag: Red, count: 1.U64 }
    \\{ tag, count } = constant
    \\
    \\same_tag = || tag.is_eq(tag)
    \\
    \\same_local_tag = |_| {
    \\    { tag: local, count: _ } = constant
    \\    local.is_eq(local)
    \\}
    \\
    \\main! = |args| {
    \\    n = args.len()
    \\    if tag != (if n == 0 { Red } else { Blue }) {
    \\        Err(Exit(1))
    \\    } else if tag == (if n == 0 { Blue } else { Red }) {
    \\        Err(Exit(2))
    \\    } else if same_tag() != (n == 0) {
    \\        Err(Exit(3))
    \\    } else if !same_local_tag(args) {
    \\        Err(Exit(4))
    \\    } else if n + count != 1 {
    \\        Err(Exit(5))
    \\    } else {
    \\        Ok({})
    \\    }
    \\}
;

test "issue 15131: a name taken out of a constant record compares when specialized" {
    try harness.runLoweredInspection(destructured_constant_source, .{ .specialization_strategy = .lss }, expectMainSucceeds);
}

test "issue 15131: a name taken out of a constant record compares when not specialized" {
    try harness.runLoweredInspection(destructured_constant_source, .{ .specialization_strategy = .boxy }, expectMainSucceeds);
}

/// A `match` on the result of a derived `is_eq` runs against `Bool`, wherever
/// the value compared gets its plain type: when the module ends, at a
/// function's boundary, and in an enclosing scope's constant.
const matched_result_source =
    \\constant = { tag: Red, count: 0.U64 }
    \\plain = Red
    \\
    \\at_top = match plain.is_eq(plain) {
    \\    True => 1.U64
    \\    False => 2
    \\}
    \\
    \\destructured = |_| {
    \\    { tag, count } = constant
    \\    match tag.is_eq(tag) {
    \\        True => 10 + count
    \\        False => 20
    \\    }
    \\}
    \\
    \\compared = |n| {
    \\    local = if n == 0 { Red } else { Blue }
    \\    same = local.is_eq(plain)
    \\    if same == True { 100 } else { 200 }
    \\}
    \\
    \\main! = |args| {
    \\    n = args.len()
    \\    if at_top + n != 1 {
    \\        Err(Exit(1))
    \\    } else if destructured(args) != 10 {
    \\        Err(Exit(2))
    \\    } else if compared(n) != 100.U64 {
    \\        Err(Exit(3))
    \\    } else if compared(n + 1) != 200 {
    \\        Err(Exit(4))
    \\    } else {
    \\        Ok({})
    \\    }
    \\}
;

test "issue 15131: a match on a derived is_eq result takes the right branch when specialized" {
    try harness.runLoweredInspection(matched_result_source, .{ .specialization_strategy = .lss }, expectMainSucceeds);
}

test "issue 15131: a match on a derived is_eq result takes the right branch when not specialized" {
    try harness.runLoweredInspection(matched_result_source, .{ .specialization_strategy = .boxy }, expectMainSucceeds);
}
