//! Regression test for https://github.com/roc-lang/roc/issues/13331.
//!
//! An unannotated function returns a recursive value whose nominal type
//! differs from its destination's only in a phantom argument's row, so both
//! types have one representation. Converting it at that boundary must keep
//! the value's storage, as the same function with an explicit signature
//! does, rather than rebuilding every list and box the value holds.

const std = @import("std");
const lir = @import("lir");
const eval = @import("eval");
const harness = @import("lower_to_lir_harness.zig");

const GuardedList = lir.LirStore.GuardedList;
const RunError = std.mem.Allocator.Error || eval.LirInterpreter.Error || eval.RuntimeHostEnv.LeakError || error{ TestUnexpectedResult, TestExpectedEqual };

const shared =
    \\Elem(msg) := [Text(Str), Group(List(Elem(msg)), Box(Elem(msg)))]
    \\
    \\tree : U64 -> Elem([Clicked])
    \\tree = |depth|
    \\    if depth == 0
    \\        Elem.Text("leaf")
    \\    else
    \\        Elem.Group([tree(depth - 1), tree(depth - 1)], Box.box(Elem.Text("boundary")))
    \\
    \\size : Elem([Clicked, Hovered]) -> U64
    \\size = |elem| match elem {
    \\    Elem.Text(_) => 1
    \\    Elem.Group(children, boundary) => {
    \\        var $total = 1 + size(Box.unbox(boundary))
    \\        for child in children {
    \\            $total = $total + size(child)
    \\        }
    \\        $total
    \\    }
    \\}
    \\
    \\main! = |_args| {
    \\    result = finish(3)
    \\    root : Elem([Clicked, Hovered])
    \\    root = result.root
    \\    if size(root) == 22 and result.route_index.len() == 1 and result.boundary_index == 3 Ok({}) else Err(Exit(1))
    \\}
    \\
;

/// The `finish_rebuild!` shape from the issue, without a signature.
const unannotated = shared ++
    \\finish = |depth| { root: tree(depth), route_index: [Route(depth)], boundary_index: depth }
;

/// The same function with the explicit signature of the issue's workaround.
const annotated = shared ++
    \\finish : U64 -> { root : Elem([Clicked, Hovered]), route_index : List([Route(U64)]), boundary_index : U64 }
    \\finish = |depth| { root: tree(depth), route_index: [Route(depth)], boundary_index: depth }
;

var allocations: [2]?u32 = .{ null, null };

fn runApp(lowered: *const lir.CheckedPipeline.LoweredProgram) RunError!u32 {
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
    host.resetAllocationTracker();
    _ = try interpreter.eval(.{ .proc_id = root_id, .arg_layouts = &.{arg_layout}, .ret_layout = root.ret_layout, .arg_ptr = @ptrCast(&empty_args), .ret_ptr = @ptrCast(&exit_code) });
    try std.testing.expectEqual(@as(i8, 0), exit_code);
    try host.checkForLeaks();
    return host.allocationCallCount();
}

fn recorder(comptime slot: usize) harness.LoweredInspectFn {
    return struct {
        fn inspect(lowered: *const lir.CheckedPipeline.LoweredProgram) harness.LowerToLirHarnessError!void {
            allocations[slot] = runApp(lowered) catch |err| {
                std.log.err("issue 13331 app run failed: {s}", .{@errorName(err)});
                return error.TestUnexpectedResult;
            };
        }
    }.inspect;
}

test "issue 13331: Boxy keeps a representation-equal recursive value's storage at an unannotated boundary" {
    allocations = .{ null, null };
    try harness.runLoweredInspection(annotated, .{ .specialization_strategy = .boxy }, recorder(0));
    try harness.runLoweredInspection(unannotated, .{ .specialization_strategy = .boxy }, recorder(1));
    // Without a signature the program allocates exactly what it does with one:
    // nothing rebuilds the tree's lists and boxes at the boundary.
    try std.testing.expectEqual(allocations[0].?, allocations[1].?);
}
