//! A value read out of a recursive tag union's slot can sit in a recursion box
//! under `--specialize=no` (Boxy) lowering. Its box is released exactly when the
//! value leaves the slot, whichever way the value is consumed. Each program runs
//! in the LIR interpreter over a union that stays in use and over one that dies,
//! exits 0 only when every value is right, and must not leak.
const std = @import("std");
const base = @import("base");
const eval = @import("eval");
const lir = @import("lir");
const harness = @import("lower_to_lir_harness.zig");

const GuardedList = lir.LirStore.GuardedList;
const RunError = std.mem.Allocator.Error || eval.LirInterpreter.Error ||
    eval.RuntimeHostEnv.LeakError || error{ TestUnexpectedResult, TestExpectedEqual };

/// Passes a tag's only payload, which is the union itself, to a call that
/// consumes it.
const payload_program =
    \\Tree(a) := [End, Link({ item : a, next : Tree(a) }), Wrap(Tree(a))]
    \\
    \\first : Tree(a), (a -> U64) -> U64
    \\first = |tree, f| match tree {
    \\    End => 0
    \\    Link({ item, next: _ }) => f(item)
    \\    Wrap(inner) => 1 + first(inner, f)
    \\}
    \\
    \\main! = |args| {
    \\    s = "a string long enough to be on the heap ${args.len().to_str()}"
    \\    shared = Tree.Wrap(Tree.Wrap(Tree.Link({ item: s, next: Tree.End })))
    \\    first_total = first(shared, |x| x.count_utf8_bytes())
    \\    second_total = first(shared, |x| x.count_utf8_bytes())
    \\    dying_total = first(Tree.Wrap(Tree.Wrap(Tree.Link({ item: s, next: Tree.End }))), |x| x.count_utf8_bytes())
    \\    if first_total != 42 {
    \\        Err(Exit(1))
    \\    } else if second_total != 42 {
    \\        Err(Exit(2))
    \\    } else if dying_total != 42 {
    \\        Err(Exit(3))
    \\    } else if s != "a string long enough to be on the heap 0" {
    \\        Err(Exit(4))
    \\    } else {
    \\        Ok({})
    \\    }
    \\}
;

/// Reads a record out of a union that is another union's only payload.
const nested_program =
    \\Tree(a) := [End, Link({ item : a, next : Tree(a) }), Wrap(Tree(a))]
    \\
    \\first : Tree(a), (a -> U64) -> U64
    \\first = |tree, f| match tree {
    \\    Wrap(Link({ item, next: _ })) => f(item)
    \\    _ => 7
    \\}
    \\
    \\main! = |args| {
    \\    s = "a string long enough to be on the heap ${args.len().to_str()}"
    \\    shared = Tree.Wrap(Tree.Link({ item: s, next: Tree.End }))
    \\    first_total = first(shared, |x| x.count_utf8_bytes())
    \\    second_total = first(shared, |x| x.count_utf8_bytes())
    \\    dying_total = first(Tree.Wrap(Tree.Link({ item: s, next: Tree.End })), |x| x.count_utf8_bytes())
    \\    if first_total != 40 {
    \\        Err(Exit(1))
    \\    } else if second_total != 40 {
    \\        Err(Exit(2))
    \\    } else if dying_total != 40 {
    \\        Err(Exit(3))
    \\    } else if s != "a string long enough to be on the heap 0" {
    \\        Err(Exit(4))
    \\    } else {
    \\        Ok({})
    \\    }
    \\}
;

/// Returns a tag's only payload, which is the union itself.
const returned_program =
    \\Tree(a) := [End, Link({ item : a, next : Tree(a) }), Wrap(Tree(a))]
    \\
    \\unwrap : Tree(a) -> Tree(a)
    \\unwrap = |tree| match tree {
    \\    Wrap(inner) => inner
    \\    other => other
    \\}
    \\
    \\first : Tree(a), (a -> U64) -> U64
    \\first = |tree, f| match unwrap(tree) {
    \\    Link({ item, next: _ }) => f(item)
    \\    _ => 7
    \\}
    \\
    \\main! = |args| {
    \\    s = "a string long enough to be on the heap ${args.len().to_str()}"
    \\    shared = Tree.Wrap(Tree.Link({ item: s, next: Tree.End }))
    \\    first_total = first(shared, |x| x.count_utf8_bytes())
    \\    second_total = first(shared, |x| x.count_utf8_bytes())
    \\    dying_total = first(Tree.Wrap(Tree.Link({ item: s, next: Tree.End })), |x| x.count_utf8_bytes())
    \\    if first_total != 40 {
    \\        Err(Exit(1))
    \\    } else if second_total != 40 {
    \\        Err(Exit(2))
    \\    } else if dying_total != 40 {
    \\        Err(Exit(3))
    \\    } else if s != "a string long enough to be on the heap 0" {
    \\        Err(Exit(4))
    \\    } else {
    \\        Ok({})
    \\    }
    \\}
;

/// Passes a record on while its recursive field is still needed.
const kept_program =
    \\Chain(a) := [End, Link({ item : a, next : Chain(a) })]
    \\
    \\head_size : { item : a, next : Chain(a) }, (a -> U64) -> U64
    \\head_size = |node, f| if f(node.item) > 1000 { head_size(node, f) } else { f(node.item) }
    \\
    \\is_end : Chain(a) -> U64
    \\is_end = |chain| match chain {
    \\    End => 1
    \\    Link(_) => 2
    \\}
    \\
    \\walk : Chain(a), (a -> U64) -> U64
    \\walk = |chain, f| match chain {
    \\    End => 0
    \\    Link(node) => {
    \\        n = head_size(node, f)
    \\        n + is_end(node.next)
    \\    }
    \\}
    \\
    \\main! = |args| {
    \\    s = "a string long enough to be on the heap ${args.len().to_str()}"
    \\    shared = Chain.Link({ item: s, next: Chain.Link({ item: s, next: Chain.End }) })
    \\    first_total = walk(shared, |x| x.count_utf8_bytes())
    \\    second_total = walk(shared, |x| x.count_utf8_bytes())
    \\    dying_total = walk(Chain.Link({ item: s, next: Chain.Link({ item: s, next: Chain.End }) }), |x| x.count_utf8_bytes())
    \\    if first_total != 42 {
    \\        Err(Exit(1))
    \\    } else if second_total != 42 {
    \\        Err(Exit(2))
    \\    } else if dying_total != 42 {
    \\        Err(Exit(3))
    \\    } else if s != "a string long enough to be on the heap 0" {
    \\        Err(Exit(4))
    \\    } else {
    \\        Ok({})
    \\    }
    \\}
;

/// Passes a recursive field to a call that can fail before using it.
const handback_program =
    \\Chain(a) := [End, Link({ item : a, next : Chain(a) })]
    \\
    \\try_first : Chain(a), (a -> U64), U64 -> Try(U64, [Nope])
    \\try_first = |chain, f, n| if n > 5 {
    \\    match chain {
    \\        End => Ok(0)
    \\        Link({ item, next: _ }) => Ok(f(item))
    \\    }
    \\} else {
    \\    Err(Nope)
    \\}
    \\
    \\size : Chain(a) -> U64
    \\size = |chain| match chain {
    \\    End => 0
    \\    Link({ item: _, next }) => match next {
    \\        End => 1
    \\        Link(_) => 2
    \\    }
    \\}
    \\
    \\walk : Chain(a), (a -> U64), U64 -> U64
    \\walk = |chain, f, n| match chain {
    \\    End => 0
    \\    Link(node) => match try_first(node.next, f, n) {
    \\        Ok(k) => k
    \\        Err(_) => size(node.next) + f(node.item)
    \\    }
    \\}
    \\
    \\main! = |args| {
    \\    s = "a string long enough to be on the heap ${args.len().to_str()}"
    \\    shared = Chain.Link({ item: s, next: Chain.Link({ item: s, next: Chain.End }) })
    \\    first_total = walk(shared, |x| x.count_utf8_bytes(), args.len())
    \\    second_total = walk(shared, |x| x.count_utf8_bytes(), args.len())
    \\    dying_total = walk(Chain.Link({ item: s, next: Chain.Link({ item: s, next: Chain.End }) }), |x| x.count_utf8_bytes(), args.len())
    \\    if first_total != 41 {
    \\        Err(Exit(1))
    \\    } else if second_total != 41 {
    \\        Err(Exit(2))
    \\    } else if dying_total != 41 {
    \\        Err(Exit(3))
    \\    } else if s != "a string long enough to be on the heap 0" {
    \\        Err(Exit(4))
    \\    } else {
    \\        Ok({})
    \\    }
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
    _ = interpreter.eval(.{
        .proc_id = root_id,
        .arg_layouts = &.{arg_layout},
        .ret_layout = root.ret_layout,
        .arg_ptr = @ptrCast(&empty_args),
        .ret_ptr = @ptrCast(&exit_code),
    }) catch |err| switch (err) {
        error.Crash => {
            std.log.err("boxy recursive payload app crashed: {s}", .{interpreter.getCrashMessage()});
            return err;
        },
        else => return err,
    };
    try std.testing.expectEqual(@as(i8, 0), exit_code);
    try host.checkForLeaks();
}

fn expectAppRuns(lowered: *const lir.CheckedPipeline.LoweredProgram) harness.LowerToLirHarnessError!void {
    runApp(lowered) catch |err| {
        std.log.err("boxy recursive payload app run failed: {s}", .{@errorName(err)});
        return error.TestUnexpectedResult;
    };
}

fn expectRunsUnder(source: []const u8, strategy: base.SpecializationStrategy) harness.LowerToLirHarnessError!void {
    try harness.runLoweredInspection(source, .{
        .specialization_strategy = strategy,
        .inline_mode = lir.CheckedPipeline.dev_inline_mode,
        .spec_constr_clone_inlining = lir.CheckedPipeline.dev_spec_constr_clone_inlining,
    }, expectAppRuns);
}

test "a union passed on from its own payload keeps its recursion box balanced under Boxy" {
    try expectRunsUnder(payload_program, .boxy);
    try expectRunsUnder(payload_program, .lss);
}

test "a field read out of a nested recursive payload keeps both boxes balanced under Boxy" {
    try expectRunsUnder(nested_program, .boxy);
    try expectRunsUnder(nested_program, .lss);
}

test "a recursive payload returned from its union keeps its box balanced under Boxy" {
    try expectRunsUnder(returned_program, .boxy);
    try expectRunsUnder(returned_program, .lss);
}

test "a recursive field kept past its record's move keeps its box balanced under Boxy" {
    try expectRunsUnder(kept_program, .boxy);
    try expectRunsUnder(kept_program, .lss);
}

test "a recursive field used after a failed call keeps its box balanced under Boxy" {
    try expectRunsUnder(handback_program, .boxy);
    try expectRunsUnder(handback_program, .lss);
}
