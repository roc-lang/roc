//! Regression test for https://github.com/roc-lang/roc/issues/14898.
//!
//! A recursive method whose argument is an inferred tag union, used through a
//! closure at two different nominal types, lowers in a bounded amount of work
//! under both specialization strategies, and the app computes the right value.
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
        std.log.err("issue 14898 app run failed: {s}", .{@errorName(err)});
        return error.TestUnexpectedResult;
    };
}

/// Wraps an allocator and counts every byte requested from it, freed or not.
/// Requests past `budget` fail, so lowering that never finishes ends in
/// `error.OutOfMemory` instead of hanging the test process.
const BudgetAllocator = struct {
    child: std.mem.Allocator,
    budget: usize,
    requested: std.atomic.Value(usize) = .init(0),

    fn allocator(self: *BudgetAllocator) std.mem.Allocator {
        return .{ .ptr = self, .vtable = &.{ .alloc = alloc, .resize = resize, .remap = remap, .free = free } };
    }

    fn spend(self: *BudgetAllocator, old_len: usize, new_len: usize) bool {
        const added = new_len -| old_len;
        return self.requested.fetchAdd(added, .monotonic) + added <= self.budget;
    }

    fn exhausted(self: *const BudgetAllocator) bool {
        return self.requested.load(.monotonic) > self.budget;
    }

    fn alloc(ctx: *anyopaque, len: usize, alignment: std.mem.Alignment, ret_addr: usize) ?[*]u8 {
        const self: *BudgetAllocator = @ptrCast(@alignCast(ctx));
        if (!self.spend(0, len)) return null;
        return self.child.rawAlloc(len, alignment, ret_addr);
    }

    fn resize(ctx: *anyopaque, memory: []u8, alignment: std.mem.Alignment, new_len: usize, ret_addr: usize) bool {
        const self: *BudgetAllocator = @ptrCast(@alignCast(ctx));
        if (new_len > memory.len and !self.spend(memory.len, new_len)) return false;
        return self.child.rawResize(memory, alignment, new_len, ret_addr);
    }

    fn remap(ctx: *anyopaque, memory: []u8, alignment: std.mem.Alignment, new_len: usize, ret_addr: usize) ?[*]u8 {
        const self: *BudgetAllocator = @ptrCast(@alignCast(ctx));
        if (new_len > memory.len and !self.spend(memory.len, new_len)) return null;
        return self.child.rawRemap(memory, alignment, new_len, ret_addr);
    }

    fn free(ctx: *anyopaque, memory: []u8, alignment: std.mem.Alignment, ret_addr: usize) void {
        const self: *BudgetAllocator = @ptrCast(@alignCast(ctx));
        self.child.rawFree(memory, alignment, ret_addr);
    }
};

/// An app that calls the recursive method's closure with a `Paint` and then
/// with a value of the nominal type `second`, and exits nonzero unless the
/// result is 1.
fn app(comptime second: []const u8) []const u8 {
    return
    \\Paint := [Red, Blue]
    \\Light := [Red, Blue]
    \\
    \\code = |c| match c {
    \\    Red => 1.U64
    \\    Blue => 2.U64
    \\}
    \\
    \\T := [T].{
    \\    step = |t, c| {
    \\        n = code(c)
    \\        |d| if code(d) == 1 { n } else { (t.step(d))(d) }
    \\    }
    \\    wrap = |t| |c| t.step(c)
    \\}
    \\
    \\first : Paint
    \\first = Red
    \\
    \\
    ++ "second : " ++ second ++ "\n" ++
        \\second = Red
        \\
        \\main! = |_args| {
        \\    f = T.T.wrap()
        \\    a = (f(first))(second)
        \\    if a == 1 { Ok({}) } else { Err(Exit(1)) }
        \\}
    ;
}

/// Lower and run the app within `budget` requested bytes, and return how many
/// bytes checking and lowering requested.
fn requestedBytes(source: []const u8, strategy: base.SpecializationStrategy, budget: usize) harness.LowerToLirHarnessError!usize {
    var budgeted: BudgetAllocator = .{ .child = std.testing.allocator, .budget = budget };
    harness.runLoweredInspection(source, .{
        .specialization_strategy = strategy,
        .allocator = budgeted.allocator(),
    }, expectAppRuns) catch |err| {
        if (budgeted.exhausted()) std.debug.print(
            "lowering with .{s} did not finish within {d} requested bytes\n",
            .{ @tagName(strategy), budget },
        );
        return err;
    };
    return budgeted.requested.load(.monotonic);
}

/// The two apps differ only in the nominal type of one argument, so the app
/// with two nominal types gets a generous multiple of the work the app with
/// one takes. `--specialize=no` is `.boxy` and `--specialize=yes` is `.lss`.
fn expectTwoNominalsLowerAndRun(strategy: base.SpecializationStrategy) harness.LowerToLirHarnessError!void {
    const one_nominal = try requestedBytes(comptime app("Paint"), strategy, std.math.maxInt(usize));
    _ = try requestedBytes(comptime app("Light"), strategy, one_nominal * 4);
}

test "issue 14898: a recursive method used at two nominal types lowers and runs without specialization" {
    try expectTwoNominalsLowerAndRun(.boxy);
}

test "issue 14898: a recursive method used at two nominal types lowers and runs with specialization" {
    try expectTwoNominalsLowerAndRun(.lss);
}
