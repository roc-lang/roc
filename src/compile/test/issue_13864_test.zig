//! Regression coverage for Monotype scheduling:
//! a finished specialization body must hand out the bodies it requests right
//! away, even while an earlier body in dispatch order is still running.
//!
//! The controlled executor below holds `slow`'s body unfinished for as long as
//! any other task can run. `body1` is dispatched after `slow`, finishes, and
//! requests `body2`, which depends on nothing `slow` does. Expected: `body2`
//! (and every other job that does not wait on `slow`) is submitted while
//! `slow` is still held. Observed: discovery waits for `body1`'s in-order
//! acceptance, which waits for `slow`, so those jobs are submitted only after
//! the executor is forced to release `slow` with nothing else to run.
const std = @import("std");
const lir = @import("lir");
const harness = @import("lower_to_lir_harness.zig");

const app =
    \\slow : U64 -> U64
    \\slow = |value| value + 100
    \\
    \\body1 : U64 -> U64
    \\body1 = |value| body2(value) + 1
    \\
    \\body2 : U64 -> U64
    \\body2 = |value| value + 2
    \\
    \\main! : List(Str) => Try({}, [Exit(I8), ..])
    \\main! = |args| {
    \\    runtime = args.len()
    \\    total = slow(runtime) + body1(runtime)
    \\    echo!(total.to_str())
    \\    Ok({})
    \\}
;

/// Submission 0 is `main!`'s body; it requests `len`, `slow`, `body1`, ... in
/// source order, so `slow` is submission 2.
const held_submission: usize = 2;

// Runs callbacks only on receive, so the schedule is deterministic. Ordinary
// tasks run in submission order on lane zero; the held task runs on its own
// lane only once nothing else is pending.
const HoldingExecutor = struct {
    const executor_api = @import("base").post_check_task_executor;
    const Queued = struct { task: executor_api.Task, sequence: usize };
    pending: [4]?Queued = @splat(null),
    held: ?Queued = null,
    submitted: usize = 0,
    outstanding: usize = 0,
    open: bool = false,
    sessions_ended: usize = 0,
    /// Total submissions at the moment the held task had to be released.
    submitted_at_release: ?usize = null,
    /// Total submissions when the first (Monotype) session ended.
    submitted_in_first_session: ?usize = null,
    lanes: [2]executor_api.LaneState = @splat(executor_api.LaneState.init(std.testing.allocator)),

    fn deinit(self: *@This()) void {
        for (&self.lanes) |*lane| lane.deinit();
    }

    fn execute(self: *@This(), task: executor_api.Task, lane: usize) executor_api.Completion {
        var scratch = std.heap.ArenaAllocator.init(std.testing.allocator);
        defer scratch.deinit();
        return .{ .id = task.id, .worker_id = lane, .value = task.run(task.context, .{
            .id = lane,
            .allocator = std.testing.allocator,
            .scratch = scratch.allocator(),
            .lane_state = &self.lanes[lane],
        }) };
    }

    fn begin(context: *anyopaque) std.mem.Allocator.Error!*anyopaque {
        const self: *@This() = @ptrCast(@alignCast(context));
        std.debug.assert(!self.open and self.outstanding == 0);
        self.open = true;
        return context;
    }

    fn submit(context: *anyopaque, _: *anyopaque, task: executor_api.Task) std.mem.Allocator.Error!void {
        const self: *@This() = @ptrCast(@alignCast(context));
        std.debug.assert(self.open and self.outstanding < 4);
        if (self.sessions_ended == 0 and self.submitted == held_submission) {
            self.held = .{ .task = task, .sequence = self.submitted };
        } else {
            for (&self.pending) |*slot| if (slot.* == null) {
                slot.* = .{ .task = task, .sequence = self.submitted };
                break;
            };
        }
        self.submitted += 1;
        self.outstanding += 1;
    }

    fn receive(context: *anyopaque, _: *anyopaque) executor_api.Completion {
        const self: *@This() = @ptrCast(@alignCast(context));
        std.debug.assert(self.outstanding > 0);
        self.outstanding -= 1;
        var next: ?usize = null;
        for (self.pending, 0..) |slot, index| if (slot) |task| {
            if (next == null or task.sequence < self.pending[next.?].?.sequence) next = index;
        };
        if (next) |index| {
            const task = self.pending[index].?;
            self.pending[index] = null;
            return self.execute(task.task, 0);
        }
        const task = self.held.?;
        self.held = null;
        self.submitted_at_release = self.submitted;
        return self.execute(task.task, 1);
    }

    fn tryReceive(_: *anyopaque, _: *anyopaque) ?executor_api.Completion {
        return null;
    }

    fn end(context: *anyopaque, _: *anyopaque) void {
        const self: *@This() = @ptrCast(@alignCast(context));
        std.debug.assert(self.open and self.outstanding == 0);
        self.open = false;
        if (self.sessions_ended == 0) self.submitted_in_first_session = self.submitted;
        self.sessions_ended += 1;
    }

    fn executor(self: *@This()) executor_api.Executor {
        return .{
            .context = self,
            .worker_count = 4,
            .lane_count = 4,
            .beginFn = begin,
            .submitFn = submit,
            .receiveFn = receive,
            .tryReceiveFn = tryReceive,
            .endFn = end,
        };
    }
};

test "a finished body's requested specializations are dispatched before an earlier unfinished body is accepted" {
    var executor: HoldingExecutor = .{};
    defer executor.deinit();
    var timing: lir.CheckedPipeline.TimingSnapshot = .{};
    try harness.expectLowersToLirWithOptions(app, .{
        .specialization_workers = 4,
        .post_check_executor_override = executor.executor(),
        .timing_out = &timing,
    });
    const monotype = timing.monotype_parallel;
    try std.testing.expectEqual(@as(u64, 0), monotype.root_tasks_submitted);
    try std.testing.expectEqual(monotype.specialization_tasks_submitted, @as(u64, executor.submitted_in_first_session.?));
    const released_at = executor.submitted_at_release.?;
    const total = executor.submitted_in_first_session.?;
    // `slow` requests nothing new, so every Monotype job, including `body2`,
    // must already have been handed out before `slow` had to be released.
    if (released_at != total) {
        std.debug.print("only {d} of {d} Monotype specialization jobs were dispatched while `slow` was unfinished; the other {d} waited for its in-order acceptance\n", .{
            released_at, total, total - released_at,
        });
        return error.DiscoveryWaitedForInOrderAcceptance;
    }
}
