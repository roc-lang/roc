//! repro for https://github.com/roc-lang/roc/issues/12910
//!
//! Lowering one module's Boxy unit runs the module's procedures as tasks on
//! the post-check executor it is given, as the unit's LIR passes and ARC do,
//! and lowers the same program it lowers without an executor.
const std = @import("std");
const base = @import("base");
const check = @import("check");
const eval = @import("eval");
const lir = @import("lir");
const boxy_interface = @import("../boxy_interface.zig");

const executor_api = base.post_check_task_executor;
const CheckedPipeline = lir.CheckedPipeline;
const Finalization = eval.CompileTimeFinalization;
const allocator = std.testing.allocator;

/// Runs tasks on the calling thread, each when its session receives, and
/// records how many tasks a session had outstanding at once while the Boxy
/// lowering stage was running and after it finished. No count depends on
/// elapsed time or on thread scheduling.
const StageExecutor = struct {
    const worker_count = 4;
    const max_depth = 8;

    const Session = struct {
        pending: [worker_count]executor_api.Task = undefined,
        len: usize = 0,
        open: bool = false,
    };

    /// The timing the lowering reports to, whose Boxy lowering time is
    /// recorded when that stage ends.
    timing: *CheckedPipeline.Timing,
    sessions: [max_depth]Session = @splat(.{}),
    lanes: [max_depth]executor_api.LaneState = @splat(executor_api.LaneState.init(allocator)),
    /// Tasks running now, one inside another.
    depth: usize = 0,
    peak_during_lowering: usize = 0,
    peak_after_lowering: usize = 0,

    fn deinit(self: *StageExecutor) void {
        for (&self.lanes) |*lane| lane.deinit();
    }

    fn begin(context: *anyopaque) std.mem.Allocator.Error!*anyopaque {
        const self: *StageExecutor = @ptrCast(@alignCast(context));
        for (&self.sessions) |*session| {
            if (session.open) continue;
            session.* = .{ .open = true };
            return session;
        }
        @panic("StageExecutor.begin: every session is open");
    }

    fn submit(context: *anyopaque, handle: *anyopaque, task: executor_api.Task) std.mem.Allocator.Error!void {
        const self: *StageExecutor = @ptrCast(@alignCast(context));
        const session: *Session = @ptrCast(@alignCast(handle));
        session.pending[session.len] = task;
        session.len += 1;
        const peak = if (self.timing.boxy_lowering_ns.load() == 0) &self.peak_during_lowering else &self.peak_after_lowering;
        peak.* = @max(peak.*, session.len);
    }

    /// Run the session's newest task, so completions arrive out of submission
    /// order.
    fn receive(context: *anyopaque, handle: *anyopaque) executor_api.Completion {
        const self: *StageExecutor = @ptrCast(@alignCast(context));
        const session: *Session = @ptrCast(@alignCast(handle));
        session.len -= 1;
        const task = session.pending[session.len];
        const lane = self.depth;
        self.depth += 1;
        defer self.depth -= 1;
        var scratch = std.heap.ArenaAllocator.init(allocator);
        defer scratch.deinit();
        return .{ .id = task.id, .worker_id = lane, .value = task.run(task.context, .{
            .id = lane,
            .allocator = allocator,
            .scratch = scratch.allocator(),
            .lane_state = &self.lanes[lane],
        }) };
    }

    fn tryReceive(_: *anyopaque, _: *anyopaque) ?executor_api.Completion {
        return null;
    }

    fn end(_: *anyopaque, handle: *anyopaque) void {
        const session: *Session = @ptrCast(@alignCast(handle));
        std.debug.assert(session.open and session.len == 0);
        session.open = false;
    }

    fn executor(self: *StageExecutor) executor_api.Executor {
        return .{
            .context = self,
            .worker_count = worker_count,
            .lane_count = max_depth,
            .beginFn = begin,
            .submitFn = submit,
            .receiveFn = receive,
            .tryReceiveFn = tryReceive,
            .endFn = end,
        };
    }
};

/// The LIR of `artifact`'s unit, every procedure's identity and body in
/// emission order. The module has no imports.
fn lowerUnit(
    artifact: *const check.CheckedArtifact.CheckedModuleArtifact,
    executor: ?executor_api.Executor,
    timing: *CheckedPipeline.Timing,
) (Finalization.RuntimeMaterializationError || std.Io.Writer.Error)![]u8 {
    var digests = try boxy_interface.Digests.init(allocator, std.testing.io, &.{artifact}, .none);
    defer digests.deinit();
    var interfaces = Finalization.ExportInterfaces.init(allocator, std.testing.io);
    defer interfaces.deinit();

    var lowered = try Finalization.lowerBoxyRuntime(allocator, .{
        .root = check.CheckedArtifact.loweringViewWithRelations(artifact, &.{}),
        .imports = &.{},
    }, .{ .requests = &.{} }, .{
        .specialization_strategy = .boxy,
        .owned_proc_signatures = true,
        .boxy_unit = .{ .imports = &interfaces, .root = false, .names = &digests.names },
        .post_check_executor = executor,
        .timing = timing,
    });
    defer lowered.deinit();

    var dump = std.Io.Writer.Allocating.init(allocator);
    defer dump.deinit();
    const store = &lowered.lir_result.store;
    for (store.getProcSpecs(), 0..) |proc, index| {
        try dump.writer.print("identity={x}\n", .{&proc.identity.bytes});
        try lir.DebugPrint.writeProc(allocator, store, &lowered.lir_result.layouts, @fromBackingInt(@intCast(index)), &dump.writer);
    }
    return try dump.toOwnedSlice();
}

test "issue 12910: a module's Boxy unit lowers its procedures across the executor's lanes" {
    // The Builtin module's unit: hundreds of procedures and no imports.
    var builtins = try eval.BuiltinModules.init(allocator, std.testing.io);
    defer builtins.deinit();
    const artifact = &builtins.checked_artifact;

    var serial_timing = CheckedPipeline.Timing.init(std.testing.io);
    const serial = try lowerUnit(artifact, null, &serial_timing);
    defer allocator.free(serial);

    var timing = CheckedPipeline.Timing.init(std.testing.io);
    var stages: StageExecutor = .{ .timing = &timing };
    defer stages.deinit();
    const parallel = try lowerUnit(artifact, stages.executor(), &timing);
    defer allocator.free(parallel);

    // The unit's output is the same whatever lanes lowered it.
    try std.testing.expect(serial.len != 0);
    try std.testing.expectEqualStrings(serial, parallel);
    // The LIR passes and ARC have enough procedures to occupy every worker.
    try std.testing.expectEqual(@as(usize, StageExecutor.worker_count), stages.peak_after_lowering);
    // So does the lowering, which must hand out more than one task at once.
    if (stages.peak_during_lowering <= 1) {
        std.debug.print("Boxy lowering had at most {d} executor task(s) outstanding, expected more than 1; the LIR passes and ARC had {d}\n", .{ stages.peak_during_lowering, stages.peak_after_lowering });
        return error.BoxyLoweringRanOnOneLane;
    }
}
