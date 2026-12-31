//! Deterministic procedure commits and worker-failure isolation at the LIR pass boundary.

const std = @import("std");
const core = @import("lir_core");
const layout = @import("layout");
const executor = @import("base").post_check_task_executor;
const passes = @import("proc_passes.zig");
const debug_print = @import("debug_print.zig");
const testing = std.testing;
const body_clone = @import("body_clone.zig");
const collections = @import("collections");

const FusionJoins = struct {
    candidate: core.LIR.JoinPointId,
    external: core.LIR.JoinPointId,
    nested: core.LIR.JoinPointId,
    forwarding: core.LIR.JoinPointId,
};

/// Every procedure deliberately reuses the same reserved source join IDs. The consumer
/// contains a nested binder and a jump to an enclosing, non-cloned binder.
fn fusionFixture(phase: passes.Phase) std.mem.Allocator.Error!Fixture {
    var fixture: Fixture = .{
        .store = core.LirStore.init(testing.allocator),
        .layouts = try layout.Store.init(testing.allocator, .u64),
    };
    errdefer fixture.deinit();
    const store = &fixture.store;
    var join_ids = body_clone.JoinParamIndex.init(testing.allocator);
    defer join_ids.deinit();
    const joins: FusionJoins = .{
        .candidate = join_ids.freshJoinPoint(),
        .external = join_ids.freshJoinPoint(),
        .nested = join_ids.freshJoinPoint(),
        .forwarding = join_ids.freshJoinPoint(),
    };
    fixture.fusion_joins = joins;
    for (0..8) |index| {
        const body_mark = store.bodyMark();
        const selector = try store.addLocal(.{ .layout_idx = .u64 });
        const result = try store.addLocal(.{ .layout_idx = .u64 });
        const outer = try store.addLocal(.{ .layout_idx = if (phase == .tag_fusion) .bool else .u64 });
        const inner = try store.addLocal(.{ .layout_idx = .u64 });
        const disc = try store.addLocal(.{ .layout_idx = .u16 });
        const carried = try store.addLocal(.{ .layout_idx = .u64 });
        const ret = try store.addCFStmt(.{ .ret = .{ .value = result } }, .test_fixture);
        const external_jump = try store.addCFStmt(.{ .jump = .{ .target = joins.external } }, .test_fixture);
        const internal_jump = try store.addCFStmt(.{ .jump = .{ .target = joins.nested } }, .test_fixture);
        const initialize = try store.addCFStmt(.{ .assign_literal = .{
            .target = result,
            .value = .{ .i64_literal = .{ .value = 42, .layout_idx = .u64 } },
            .next = internal_jump,
        } }, .test_fixture);
        // Tag fusion copies only arm statements that depend on the matched
        // union. Releasing it makes each fused variant copy the nested join;
        // neither variant has a payload, so the copies drop the release.
        const arm_start = if (phase == .tag_fusion) try store.addCFStmt(.{ .decref = .{
            .value = outer,
            .rc = try store.addRcHelperRef(.{ .concrete = .{ .op = .decref, .layout_idx = .bool } }),
            .atomicity = .single_thread,
            .next = initialize,
        } }, .test_fixture) else initialize;
        const arm = try store.addCFStmt(.{ .join = .{
            .id = joins.nested,
            .params = try store.addLocalSpan(&.{result}),
            .body = external_jump,
            .remainder = arm_start,
        } }, .test_fixture);
        const jump_outer = try store.addCFStmt(.{ .jump = .{ .target = joins.candidate } }, .test_fixture);
        var consumer = arm;
        var producer: core.LIR.CFStmtId = undefined;
        if (phase == .tag_fusion) {
            const choose = try store.addCFStmt(.{ .switch_stmt = .{
                .cond = disc,
                .branches = try store.addCFSwitchBranches(&.{.{ .value = 0, .body = arm }}),
                .default_branch = arm,
            } }, .test_fixture);
            consumer = try store.addCFStmt(.{ .assign_ref = .{
                .target = disc,
                .op = .discriminant(outer),
                .next = choose,
            } }, .test_fixture);
            const first = try store.addCFStmt(.{ .assign_tag = .{
                .target = outer,
                .variant_index = 0,
                .discriminant = 0,
                .payload = null,
                .next = jump_outer,
            } }, .test_fixture);
            const second = try store.addCFStmt(.{ .assign_tag = .{
                .target = outer,
                .variant_index = 1,
                .discriminant = 1,
                .payload = null,
                .next = try store.addCFStmt(.{ .jump = .{ .target = joins.candidate } }, .test_fixture),
            } }, .test_fixture);
            producer = try store.addCFStmt(.{ .switch_stmt = .{
                .cond = selector,
                .branches = try store.addCFSwitchBranches(&.{.{ .value = 0, .body = first }}),
                .default_branch = second,
            } }, .test_fixture);
        } else {
            const forward = try store.addCFStmt(.{ .set_local = .{
                .target = outer,
                .value = inner,
                .mode = .initialize_join_param,
                .next = jump_outer,
            } }, .test_fixture);
            const jump_inner = try store.addCFStmt(.{ .jump = .{ .target = joins.forwarding } }, .test_fixture);
            const set_inner = try store.addCFStmt(.{ .set_local = .{
                .target = inner,
                .value = selector,
                .mode = .initialize_join_param,
                .next = jump_inner,
            } }, .test_fixture);
            producer = try store.addCFStmt(.{ .join = .{
                .id = joins.forwarding,
                .params = try store.addLocalSpan(&.{inner}),
                .body = forward,
                .remainder = set_inner,
            } }, .test_fixture);
        }
        const candidate = try store.addCFStmt(.{ .join = .{
            .id = joins.candidate,
            .params = try store.addLocalSpan(&.{outer}),
            .body = consumer,
            .remainder = producer,
        } }, .test_fixture);
        const initialize_carried = try store.addCFStmt(.{ .assign_literal = .{
            .target = carried,
            .value = .{ .i64_literal = .{ .value = 17, .layout_idx = .u64 } },
            .next = candidate,
        } }, .test_fixture);
        const root = try store.addCFStmt(.{
            .join = .{
                .id = joins.external,
                // Keep this external continuation outside the one-parameter
                // forwarding rule, so its original identity survives the fixed point.
                .params = try store.addLocalSpan(&.{ result, carried }),
                .body = ret,
                .remainder = initialize_carried,
            },
        }, .test_fixture);
        const proc = try store.addProcSpec(.{
            .identity = core.LIR.ProcIdentity.forTest(@intCast(index)),
            .name = store.freshSyntheticSymbol(),
            .args = try store.addLocalSpan(&.{selector}),
            .frame_locals = try store.addLocalSpan(&.{ selector, result, outer, inner, disc, carried }),
            .body = .some(root),
            .ret_layout = .u64,
        }, .none);
        try store.recordBodyChunk(proc, body_mark);
    }
    return fixture;
}

const TestError = std.mem.Allocator.Error || std.Io.Writer.Error || error{ TestExpectedEqual, TestUnexpectedResult };

fn expectFusionJoins(fixture: *Fixture, phase: passes.Phase) TestError!void {
    const joins = fixture.fusion_joins.?;
    var fresh = collections.DenseMap(core.LIR.JoinPointId, void).init(testing.allocator);
    defer fresh.deinit();
    for (0..fixture.store.procSpecCount()) |index| {
        const proc = fixture.store.getProcSpec(@fromBackingInt(@intCast(index)));
        var walk = try body_clone.ReachableStmts.init(&fixture.store, proc.body.get().?);
        defer walk.deinit();
        var nested: usize = 0;
        var external_jumps: usize = 0;
        while (try walk.next()) |id| {
            const stmt = fixture.store.getCFStmt(id);
            if (stmt == .jump and stmt.jump.target == joins.external) external_jumps += 1;
            const last_source_join = if (phase == .tag_fusion) joins.nested else joins.forwarding;
            if (stmt != .join or @backingInt(stmt.join.id) <= @backingInt(last_source_join)) continue;
            try testing.expect(!fresh.contains(stmt.join.id));
            try fresh.put(stmt.join.id, {});
            const params = fixture.store.getLocalSpan(stmt.join.params);
            if (params.len == 0) continue;
            nested += 1;
            const initialized = fixture.store.getCFStmtImmediate(stmt.join.remainder).assign_literal;
            try testing.expectEqual(core.LirStore.GuardedList.at(params, 0), initialized.target);
            try testing.expectEqual(stmt.join.id, fixture.store.getCFStmtImmediate(initialized.next).jump.target);
            const bridge = fixture.store.getCFStmtImmediate(stmt.join.body).set_local;
            try testing.expectEqual(core.LirStore.GuardedList.at(params, 0), bridge.value);
            try testing.expectEqual(joins.external, fixture.store.getCFStmtImmediate(bridge.next).jump.target);
        }
        try testing.expectEqual(@as(usize, if (phase == .tag_fusion) 2 else 1), nested);
        try testing.expect(external_jumps > 0);
    }
}

const Fixture = struct {
    store: core.LirStore,
    layouts: layout.Store,
    fusion_joins: ?FusionJoins = null,

    fn init() std.mem.Allocator.Error!Fixture {
        var self: Fixture = .{
            .store = core.LirStore.init(testing.allocator),
            .layouts = try layout.Store.init(testing.allocator, .u64),
        };
        errdefer self.deinit();
        const pair = try self.layouts.putStructFields(&.{
            .{ .index = 0, .layout = .i64 },
            .{ .index = 1, .layout = .str },
        });
        // More procedures than lanes exercises replenishment as well as a
        // reversed first group. Each body has a concrete scalarization.
        for (0..8) |_| {
            const body_mark = self.store.bodyMark();
            const number = try self.store.addLocal(.{ .layout_idx = .i64 });
            const text = try self.store.addLocal(.{ .layout_idx = .str });
            const wrapper = try self.store.addLocal(.{ .layout_idx = pair });
            const projected = try self.store.addLocal(.{ .layout_idx = .i64 });
            const ret = try self.store.addCFStmt(.{ .ret = .{ .value = projected } }, .test_fixture);
            const read = try self.store.addCFStmt(.{ .assign_ref = .{
                .target = projected,
                .op = .field(wrapper, 0),
                .next = ret,
            } }, .test_fixture);
            const body = try self.store.addCFStmt(.{ .assign_struct = .{
                .target = wrapper,
                .fields = try self.store.addLocalSpan(&.{ number, text }),
                .next = read,
            } }, .test_fixture);
            const proc = try self.store.addProcSpec(.{
                .identity = core.LIR.ProcIdentity.forTest(@intCast(self.store.procSpecCount())),
                .name = self.store.freshSyntheticSymbol(),
                .args = try self.store.addLocalSpan(&.{ number, text }),
                .body = .some(body),
                .ret_layout = .i64,
            }, .none);
            try self.store.recordBodyChunk(proc, body_mark);
        }
        return self;
    }

    fn deinit(self: *Fixture) void {
        self.store.deinit();
        self.layouts.deinit();
    }

    fn dump(self: *Fixture, writer: *std.Io.Writer) (std.mem.Allocator.Error || std.Io.Writer.Error)!void {
        for (0..self.store.procSpecCount()) |index| {
            try debug_print.writeProc(testing.allocator, &self.store, &self.layouts, @fromBackingInt(@intCast(index)), writer);
        }
    }

    fn useErasedAbi(self: *Fixture) std.mem.Allocator.Error!void {
        const capture_layout = try self.layouts.insertPtr(.zst);
        const reuse_layout = try self.layouts.insertErasedCallable();
        for (0..self.store.procSpecCount()) |index| {
            const id: core.LIR.LirProcSpecId = @fromBackingInt(@intCast(index));
            const source_args = self.store.getLocalSpan(self.store.getProcSpecImmediate(id).args);
            const number = core.LirStore.GuardedList.at(source_args, 0);
            const text = core.LirStore.GuardedList.at(source_args, 1);
            const capture = try self.store.addLocal(.{ .layout_idx = capture_layout });
            const reuse = try self.store.addLocal(.{ .layout_idx = reuse_layout });
            const args = try self.store.addLocalSpan(&.{ number, text, capture, reuse });
            const proc = self.store.getProcSpecPtr(id);
            proc.abi = .erased_callable;
            proc.args = args;
            proc.erased_capture_arg = .of(capture);
            proc.erased_reuse_arg = .of(reuse);
        }
    }

    fn initJoins() std.mem.Allocator.Error!Fixture {
        var self: Fixture = .{
            .store = core.LirStore.init(testing.allocator),
            .layouts = try layout.Store.init(testing.allocator, .u64),
        };
        errdefer self.deinit();
        const pair = try self.layouts.putStructFields(&.{
            .{ .index = 0, .layout = .i64 },
            .{ .index = 1, .layout = .str },
        });
        for (0..8) |index| {
            const body_mark = self.store.bodyMark();
            const state = try self.store.addLocal(.{ .layout_idx = pair });
            const input = try self.store.addLocal(.{ .layout_idx = pair });
            const number = try self.store.addLocal(.{ .layout_idx = .i64 });
            const text = try self.store.addLocal(.{ .layout_idx = .str });
            const join_id: core.LIR.JoinPointId = @fromBackingInt(@intCast(index));
            const ret = try self.store.addCFStmt(.{ .ret = .{ .value = number } }, .test_fixture);
            const read_text = try self.store.addCFStmt(.{ .assign_ref = .{
                .target = text,
                .op = .field(state, 1),
                .next = ret,
            } }, .test_fixture);
            const read_number = try self.store.addCFStmt(.{ .assign_ref = .{
                .target = number,
                .op = .field(state, 0),
                .next = read_text,
            } }, .test_fixture);
            const jump = try self.store.addCFStmt(.{ .jump = .{ .target = join_id } }, .test_fixture);
            // A non-constructor initializer requires appended field reads and
            // assignments, rather than merely deleting an existing constructor.
            const set = try self.store.addCFStmt(.{ .set_local = .{
                .target = state,
                .value = input,
                .mode = .initialize_join_param,
                .next = jump,
            } }, .test_fixture);
            const body = try self.store.addCFStmt(.{ .join = .{
                .id = join_id,
                .params = try self.store.addLocalSpan(&.{state}),
                .body = read_number,
                .remainder = set,
            } }, .test_fixture);
            const proc = try self.store.addProcSpec(.{
                .identity = core.LIR.ProcIdentity.forTest(@intCast(self.store.procSpecCount())),
                .name = self.store.freshSyntheticSymbol(),
                .args = try self.store.addLocalSpan(&.{input}),
                .body = .some(body),
                .ret_layout = .i64,
            }, .none);
            try self.store.recordBodyChunk(proc, body_mark);
        }
        return self;
    }
};

/// Deliberately synchronous callbacks isolate ordering and allocator ownership
/// from OS scheduling; compile harness tests separately exercise real workers.
const ReverseExecutor = struct {
    lanes: usize,
    pending: [4]executor.Completion = undefined,
    pending_len: usize = 0,
    received: usize = 0,
    ended: bool = false,
    lane_states: [4]executor.LaneState = @splat(executor.LaneState.init(testing.allocator)),
    fail_output_task: ?usize = null,
    fail_scratch_task: ?usize = null,
    fail_submit_task: ?usize = null,
    // Successful shard allocations survive submit until the phase is drained.
    output_failure: testing.FailingAllocator = testing.FailingAllocator.init(testing.allocator, .{ .fail_index = 0 }),
    scratch_failure: testing.FailingAllocator = testing.FailingAllocator.init(testing.allocator, .{ .fail_index = 0 }),
    /// The lane the scratch-failing task runs on: passes retain their
    /// transient storage in lane state, so its allocator fails with the
    /// task's scratch.
    failing_lane: ?executor.LaneState = null,
    accepted: usize = 0,
    frozen_source: ?*const core.LirStore = null,
    frozen_prefix: core.LirStore.BodyPrefix = undefined,
    source_unchanged_until_end: bool = true,

    fn deinit(self: *ReverseExecutor) void {
        for (&self.lane_states) |*lane| lane.deinit();
        if (self.failing_lane) |*lane| lane.deinit();
    }

    fn begin(context: *anyopaque) std.mem.Allocator.Error!*anyopaque {
        const self: *ReverseExecutor = @ptrCast(@alignCast(context));
        std.debug.assert(self.pending_len == 0);
        self.ended = false;
        self.received = 0;
        self.accepted = 0;
        if (self.frozen_source) |source| self.frozen_prefix = source.captureBodyPrefix();
        return context;
    }

    fn submit(context: *anyopaque, _: *anyopaque, task: executor.Task) std.mem.Allocator.Error!void {
        const self: *ReverseExecutor = @ptrCast(@alignCast(context));
        if (self.fail_submit_task == task.id) return error.OutOfMemory;
        var scratch = collections.SingleThreadArena.init(testing.allocator);
        defer scratch.deinit();
        const worker_id = task.id % self.lanes;
        const fail_scratch = self.fail_scratch_task == task.id;
        if (fail_scratch and self.failing_lane == null) self.failing_lane = executor.LaneState.init(self.scratch_failure.allocator());
        const result = task.run(task.context, .{
            .id = worker_id,
            .allocator = if (self.fail_output_task == task.id) self.output_failure.allocator() else testing.allocator,
            .scratch = if (fail_scratch) self.scratch_failure.allocator() else scratch.allocator(),
            .lane_state = if (fail_scratch) &self.failing_lane.? else &self.lane_states[worker_id],
        });
        self.pending[self.pending_len] = .{ .id = task.id, .worker_id = worker_id, .value = result };
        self.pending_len += 1;
        self.accepted += 1;
    }

    fn receive(context: *anyopaque, _: *anyopaque) executor.Completion {
        const self: *ReverseExecutor = @ptrCast(@alignCast(context));
        self.pending_len -= 1;
        self.received += 1;
        return self.pending[self.pending_len];
    }

    fn tryReceive(_: *anyopaque, _: *anyopaque) ?executor.Completion {
        return null;
    }

    fn end(context: *anyopaque, _: *anyopaque) void {
        const self: *ReverseExecutor = @ptrCast(@alignCast(context));
        std.debug.assert(self.pending_len == 0);
        if (self.frozen_source) |source| {
            self.source_unchanged_until_end = self.source_unchanged_until_end and
                std.meta.eql(self.frozen_prefix, source.captureBodyPrefix());
        }
        self.ended = true;
    }

    fn interface(self: *ReverseExecutor) executor.Executor {
        return .{
            .context = self,
            .worker_count = self.lanes,
            .lane_count = self.lanes,
            .beginFn = begin,
            .submitFn = submit,
            .receiveFn = receive,
            .tryReceiveFn = tryReceive,
            .endFn = end,
        };
    }
};

test "LIR proc pass fusion relocates only generated joins in procedure order" {
    inline for (.{passes.Phase.tag_fusion}) |phase| {
        var serial = try fusionFixture(phase);
        defer serial.deinit();
        try passes.run(testing.allocator, &serial.store, &serial.layouts, phase, null, null);
        try expectFusionJoins(&serial, phase);
        var reference = std.Io.Writer.Allocating.init(testing.allocator);
        defer reference.deinit();
        try serial.dump(&reference.writer);
        var expected: ?passes.ParallelMetrics = null;
        for ([_]usize{ 2, 4 }) |lanes| {
            var fixture = try fusionFixture(phase);
            defer fixture.deinit();
            var runner: ReverseExecutor = .{ .lanes = lanes, .frozen_source = &fixture.store };
            defer runner.deinit();
            var metrics: passes.ParallelMetrics = .{};
            try passes.run(testing.allocator, &fixture.store, &fixture.layouts, phase, runner.interface(), &metrics);
            try expectFusionJoins(&fixture, phase);
            try testing.expect(runner.ended);
            try testing.expect(runner.source_unchanged_until_end);
            try testing.expect(runner.received >= 1);
            try testing.expectEqual(runner.accepted, runner.received);
            try testing.expectEqual(@as(u64, 8), metrics.tasks_submitted);
            try testing.expectEqual(@as(u64, 8), metrics.tasks_committed);
            for (metrics.changed_by_phase, metrics.committed_by_phase, 0..) |changed, committed, index| {
                try testing.expectEqual(@as(u64, if (index == @backingInt(phase)) 8 else 0), changed);
                try testing.expectEqual(changed, committed);
            }
            if (expected) |counts| try testing.expectEqualDeep(counts, metrics);
            expected = metrics;
            var output = std.Io.Writer.Allocating.init(testing.allocator);
            defer output.deinit();
            try fixture.dump(&output.writer);
            try testing.expectEqualStrings(reference.written(), output.written());
            // DebugPrint does not expose all procedure metadata.
            for (0..fixture.store.procSpecCount()) |index| {
                const id: core.LIR.LirProcSpecId = @fromBackingInt(@intCast(index));
                try testing.expectEqualDeep(serial.store.getProcSpec(id), fixture.store.getProcSpec(id));
                const serial_frame = serial.store.getLocalSpan(serial.store.getProcSpecImmediate(id).frame_locals);
                const parallel_frame = fixture.store.getLocalSpan(fixture.store.getProcSpecImmediate(id).frame_locals);
                try testing.expectEqual(serial_frame.len, parallel_frame.len);
                for (0..serial_frame.len) |local_index| {
                    const serial_local = core.LirStore.GuardedList.at(serial_frame, local_index);
                    const parallel_local = core.LirStore.GuardedList.at(parallel_frame, local_index);
                    try testing.expectEqual(serial_local, parallel_local);
                    try testing.expectEqualDeep(serial.store.getLocal(serial_local), fixture.store.getLocal(parallel_local));
                }
            }
        }
    }
}

test "LIR proc pass fusion output scratch and submission failures drain before commit" {
    inline for (.{passes.Phase.tag_fusion}) |phase| {
        for (0..3) |kind| {
            var fail_index: usize = 0;
            while (true) : (fail_index += 1) {
                var fixture = try fusionFixture(phase);
                defer fixture.deinit();
                var before = std.Io.Writer.Allocating.init(testing.allocator);
                defer before.deinit();
                try fixture.dump(&before.writer);
                const prefix = fixture.store.captureBodyPrefix();
                var procs: [8]core.LIR.LirProcSpec = undefined;
                for (&procs, 0..) |*proc, index| proc.* = fixture.store.getProcSpec(@fromBackingInt(@intCast(index)));
                var runner: ReverseExecutor = .{
                    .lanes = 4,
                    .frozen_source = &fixture.store,
                    .fail_output_task = if (kind == 0) 0 else null,
                    .fail_scratch_task = if (kind == 1) 0 else null,
                    .fail_submit_task = if (kind == 2) 0 else null,
                    .output_failure = testing.FailingAllocator.init(testing.allocator, .{ .fail_index = fail_index }),
                    .scratch_failure = testing.FailingAllocator.init(testing.allocator, .{ .fail_index = fail_index }),
                };
                defer runner.deinit();
                var metrics: passes.ParallelMetrics = .{};
                const result = passes.run(testing.allocator, &fixture.store, &fixture.layouts, phase, runner.interface(), &metrics);
                try testing.expect(runner.ended);
                try testing.expect(runner.source_unchanged_until_end);
                // Every procedure shares the run's one drain task, task 0.
                if (kind == 2) try testing.expectEqual(@as(usize, 0), runner.accepted) else try testing.expect(runner.accepted >= 1);
                try testing.expectEqual(runner.accepted, runner.received);
                try testing.expectEqual(@as(usize, 0), runner.pending_len);
                const failed = kind == 2 or (if (kind == 0) runner.output_failure.has_induced_failure else runner.scratch_failure.has_induced_failure);
                if (failed) {
                    try testing.expectError(error.OutOfMemory, result);
                    try testing.expectEqual(@as(u64, 0), metrics.tasks_committed);
                    try testing.expectEqualDeep(prefix, fixture.store.captureBodyPrefix());
                    for (procs, 0..) |proc, index| try testing.expectEqualDeep(proc, fixture.store.getProcSpec(@fromBackingInt(@intCast(index))));
                    var after = std.Io.Writer.Allocating.init(testing.allocator);
                    defer after.deinit();
                    try fixture.dump(&after.writer);
                    try testing.expectEqualStrings(before.written(), after.written());
                    if (kind == 2) break;
                } else {
                    try result;
                    try testing.expect(fail_index > 1);
                    try testing.expectEqual(@as(u64, 8), metrics.changed_by_phase[@backingInt(phase)]);
                    try expectFusionJoins(&fixture, phase);
                    break;
                }
            }
        }
    }
}

test "LIR proc pass scalarization keeps erased-body eligibility" {
    var direct = try Fixture.init();
    defer direct.deinit();
    try direct.useErasedAbi();
    var candidate = try Fixture.init();
    defer candidate.deinit();
    try candidate.useErasedAbi();
    try @import("scalarize_joins.zig").run(&direct.store, &direct.layouts);
    var runner: ReverseExecutor = .{ .lanes = 4 };
    defer runner.deinit();
    var metrics: passes.ParallelMetrics = .{};
    try passes.run(testing.allocator, &candidate.store, &candidate.layouts, .scalarize, runner.interface(), &metrics);
    var expected = std.Io.Writer.Allocating.init(testing.allocator);
    defer expected.deinit();
    var actual = std.Io.Writer.Allocating.init(testing.allocator);
    defer actual.deinit();
    try direct.dump(&expected.writer);
    try candidate.dump(&actual.writer);
    try testing.expectEqualStrings(expected.written(), actual.written());
    try testing.expectEqual(@as(u64, 8), metrics.changed_by_phase[@backingInt(passes.Phase.scalarize)]);
}

test "LIR proc pass reverse completions preserve serial scalarization and accounting" {
    var serial = try Fixture.init();
    defer serial.deinit();
    var before = std.Io.Writer.Allocating.init(testing.allocator);
    defer before.deinit();
    try serial.dump(&before.writer);
    try passes.run(testing.allocator, &serial.store, &serial.layouts, .scalarize, null, null);
    var reference = std.Io.Writer.Allocating.init(testing.allocator);
    defer reference.deinit();
    try serial.dump(&reference.writer);
    try testing.expect(!std.mem.eql(u8, before.written(), reference.written()));
    var expected: ?passes.ParallelMetrics = null;
    for ([_]usize{ 2, 4 }) |lanes| {
        var candidate = try Fixture.init();
        defer candidate.deinit();
        var mock: ReverseExecutor = .{ .lanes = lanes };
        defer mock.deinit();
        var metrics: passes.ParallelMetrics = .{};
        try passes.run(testing.allocator, &candidate.store, &candidate.layouts, .scalarize, mock.interface(), &metrics);
        try testing.expect(mock.ended);
        try testing.expect(mock.received >= 1);
        try testing.expectEqual(mock.accepted, mock.received);
        try testing.expectEqual(@as(u64, 8), metrics.tasks_submitted);
        try testing.expectEqual(metrics.tasks_submitted, metrics.tasks_committed);
        try testing.expectEqual(@as(u64, 8), metrics.changed_by_phase[@backingInt(passes.Phase.scalarize)]);
        if (expected) |counts| try testing.expectEqualDeep(counts, metrics);
        expected = metrics;
        var output = std.Io.Writer.Allocating.init(testing.allocator);
        defer output.deinit();
        try candidate.dump(&output.writer);
        try testing.expectEqualStrings(reference.written(), output.written());
    }
}

test "LIR proc pass no-op workers do not append duplicate source bodies" {
    var fixture = try Fixture.init();
    defer fixture.deinit();
    var before = std.Io.Writer.Allocating.init(testing.allocator);
    defer before.deinit();
    try fixture.dump(&before.writer);
    const prefix = fixture.store.captureBodyPrefix();
    var mock: ReverseExecutor = .{ .lanes = 4 };
    defer mock.deinit();
    var metrics: passes.ParallelMetrics = .{};
    // Constructor and field projection have no arithmetic facts to prove.
    try passes.run(testing.allocator, &fixture.store, &fixture.layouts, .range, mock.interface(), &metrics);
    // Excluded bodies are checked by verification workers only in Debug.
    try testing.expectEqual(@as(u64, if (@import("builtin").mode == .debug) 8 else 0), metrics.tasks_submitted);
    try testing.expectEqual(metrics.tasks_submitted, metrics.tasks_committed);
    try testing.expectEqual(@as(u64, 0), metrics.changed_by_phase[@backingInt(passes.Phase.range)]);
    try testing.expectEqual(@as(u64, 0), metrics.appended_statements);
    try testing.expectEqualDeep(prefix, fixture.store.captureBodyPrefix());
    var after = std.Io.Writer.Allocating.init(testing.allocator);
    defer after.deinit();
    try fixture.dump(&after.writer);
    try testing.expectEqualStrings(before.written(), after.written());
}

test "LIR proc pass worker and submission OOM drain without partial source mutation" {
    for (0..3) |failure| {
        var fixture = try Fixture.init();
        defer fixture.deinit();
        var before = std.Io.Writer.Allocating.init(testing.allocator);
        defer before.deinit();
        try fixture.dump(&before.writer);
        const prefix = fixture.store.captureBodyPrefix();
        var mock: ReverseExecutor = .{
            .lanes = 4,
            .fail_output_task = if (failure == 0) 0 else null,
            .fail_scratch_task = if (failure == 1) 0 else null,
            .fail_submit_task = if (failure == 2) 0 else null,
        };
        defer mock.deinit();
        var metrics: passes.ParallelMetrics = .{};
        try testing.expectError(error.OutOfMemory, passes.run(
            testing.allocator,
            &fixture.store,
            &fixture.layouts,
            .scalarize,
            mock.interface(),
            &metrics,
        ));
        try testing.expect(mock.ended);
        // Every procedure shares the run's one drain task, task 0.
        if (failure == 2) try testing.expectEqual(@as(usize, 0), mock.received) else try testing.expect(mock.received >= 1);
        try testing.expectEqual(mock.accepted, mock.received);
        try testing.expectEqual(@as(u64, 0), metrics.tasks_committed);
        try testing.expectEqualDeep(prefix, fixture.store.captureBodyPrefix());
        var after = std.Io.Writer.Allocating.init(testing.allocator);
        defer after.deinit();
        try fixture.dump(&after.writer);
        try testing.expectEqualStrings(before.written(), after.written());
        // The same source remains usable after failed shards are destroyed.
        try passes.run(testing.allocator, &fixture.store, &fixture.layouts, .scalarize, null, null);
    }
}

test "LIR proc pass sweeps output and scratch OOM through appended join rewrites" {
    for (0..2) |kind| {
        var fail_index: usize = 0;
        while (true) : (fail_index += 1) {
            var fixture = try Fixture.initJoins();
            defer fixture.deinit();
            var before = std.Io.Writer.Allocating.init(testing.allocator);
            defer before.deinit();
            try fixture.dump(&before.writer);
            const prefix = fixture.store.captureBodyPrefix();
            var runner: ReverseExecutor = .{
                .lanes = 4,
                .fail_output_task = if (kind == 0) 0 else null,
                .fail_scratch_task = if (kind == 1) 0 else null,
                .output_failure = testing.FailingAllocator.init(testing.allocator, .{ .fail_index = fail_index }),
                .scratch_failure = testing.FailingAllocator.init(testing.allocator, .{ .fail_index = fail_index }),
            };
            defer runner.deinit();
            var metrics: passes.ParallelMetrics = .{};
            const result = passes.run(testing.allocator, &fixture.store, &fixture.layouts, .scalarize, runner.interface(), &metrics);
            try testing.expect(runner.ended);
            try testing.expect(runner.accepted >= 1);
            try testing.expectEqual(runner.accepted, runner.received);
            try testing.expectEqual(@as(usize, 0), runner.pending_len);
            const failed = if (kind == 0) runner.output_failure.has_induced_failure else runner.scratch_failure.has_induced_failure;
            if (failed) {
                try testing.expectError(error.OutOfMemory, result);
                try testing.expectEqual(@as(u64, 0), metrics.tasks_committed);
                try testing.expectEqualDeep(prefix, fixture.store.captureBodyPrefix());
                var after = std.Io.Writer.Allocating.init(testing.allocator);
                defer after.deinit();
                try fixture.dump(&after.writer);
                try testing.expectEqualStrings(before.written(), after.written());
            } else {
                try result;
                try testing.expect(fail_index > 1);
                try testing.expectEqual(@as(u64, 8), metrics.tasks_committed);
                try testing.expectEqual(@as(u64, 8), metrics.changed_by_phase[@backingInt(passes.Phase.scalarize)]);
                try testing.expect(metrics.appended_statements > 0);
                const after = fixture.store.captureBodyPrefix();
                try testing.expect(after.locals > prefix.locals);
                try testing.expect(after.cf_stmts > prefix.cf_stmts);
                break;
            }
        }
    }
}

test "LIR proc pass prunes unread join parameters to a fixed point" {
    const LIR = core.LIR;
    var store = core.LirStore.init(testing.allocator);
    defer store.deinit();
    const body_mark = store.bodyMark();
    var layouts = try layout.Store.init(testing.allocator, .u64);
    defer layouts.deinit();
    var join_ids = body_clone.JoinParamIndex.init(testing.allocator);
    defer join_ids.deinit();
    const outer_join = join_ids.freshJoinPoint();
    const inner_join = join_ids.freshJoinPoint();

    const flag = try store.addLocal(.{ .layout_idx = .bool });
    const value = try store.addLocal(.{ .layout_idx = .u64 });
    const other = try store.addLocal(.{ .layout_idx = .u64 });
    const inner_dead = try store.addLocal(.{ .layout_idx = .u64 });
    const outer_dead = try store.addLocal(.{ .layout_idx = .u64 });
    const outer_live = try store.addLocal(.{ .layout_idx = .u64 });

    // `outer_dead` is only written; `inner_dead` is only read by a write of
    // `outer_dead`, so it becomes unread once that write is gone.
    const jump_outer = try store.addCFStmt(.{ .jump = .{ .target = outer_join } }, .test_fixture);
    const case_live = try store.addCFStmt(.{ .set_local = .{ .target = outer_live, .value = value, .mode = .initialize_join_param, .next = jump_outer } }, .test_fixture);
    const case_dead = try store.addCFStmt(.{ .set_local = .{ .target = outer_dead, .value = inner_dead, .mode = .initialize_join_param, .next = case_live } }, .test_fixture);
    const jump_outer_default = try store.addCFStmt(.{ .jump = .{ .target = outer_join } }, .test_fixture);
    const default_live = try store.addCFStmt(.{ .set_local = .{ .target = outer_live, .value = other, .mode = .initialize_join_param, .next = jump_outer_default } }, .test_fixture);
    const default_dead = try store.addCFStmt(.{ .set_local = .{ .target = outer_dead, .value = value, .mode = .initialize_join_param, .next = default_live } }, .test_fixture);
    const branches = try store.addCFSwitchBranches(&.{.{ .value = 1, .body = case_dead }});
    const inner_body = try store.addCFStmt(.{ .switch_stmt = .{ .cond = flag, .branches = branches, .default_branch = default_dead } }, .test_fixture);
    const jump_inner = try store.addCFStmt(.{ .jump = .{ .target = inner_join } }, .test_fixture);
    const inner_entry = try store.addCFStmt(.{ .set_local = .{ .target = inner_dead, .value = value, .mode = .initialize_join_param, .next = jump_inner } }, .test_fixture);
    const inner = try store.addCFStmt(.{ .join = .{
        .id = inner_join,
        .params = try store.addLocalSpan(&.{inner_dead}),
        .body = inner_body,
        .remainder = inner_entry,
    } }, .test_fixture);
    const outer_body = try store.addCFStmt(.{ .ret = .{ .value = outer_live } }, .test_fixture);
    const outer = try store.addCFStmt(.{ .join = .{
        .id = outer_join,
        .params = try store.addLocalSpan(&.{ outer_dead, outer_live }),
        .body = outer_body,
        .remainder = inner,
    } }, .test_fixture);
    const proc = try store.addProcSpec(.{
        .name = store.freshSyntheticSymbol(),
        .identity = LIR.ProcIdentity.forTest(0),
        .args = try store.addLocalSpan(&.{ flag, value, other }),
        .frame_locals = try store.addLocalSpan(&.{ flag, value, other, inner_dead, outer_dead, outer_live }),
        .body = .some(outer),
        .ret_layout = .u64,
    }, .none);
    try store.recordBodyChunk(proc, body_mark);

    var metrics: passes.ParallelMetrics = .{};
    try passes.run(testing.allocator, &store, &layouts, .prune_join_params, null, &metrics);

    var walk = try body_clone.ReachableStmts.init(&store, store.getProcSpecImmediate(proc).body.get().?);
    defer walk.deinit();
    var joins: usize = 0;
    var live_writes: usize = 0;
    while (try walk.next()) |stmt_id| {
        const stmt = store.getCFStmt(stmt_id);
        if (stmt == .set_local) {
            try testing.expectEqual(outer_live, stmt.set_local.target);
            live_writes += 1;
        }
        if (stmt != .join) continue;
        const join = stmt.join;
        joins += 1;
        const params = store.getLocalSpan(join.params);
        if (join.id == outer_join) {
            try testing.expectEqual(@as(usize, 1), params.len);
            try testing.expectEqual(outer_live, collections.GuardedList.at(params, 0));
        } else {
            try testing.expectEqual(inner_join, join.id);
            try testing.expectEqual(@as(usize, 0), params.len);
        }
    }
    try testing.expectEqual(@as(usize, 2), joins);
    try testing.expectEqual(@as(usize, 2), live_writes);
}

test "LIR proc pass deletes pure definitions that only fed pruned join parameter writes" {
    const LIR = core.LIR;
    var store = core.LirStore.init(testing.allocator);
    defer store.deinit();
    const body_mark = store.bodyMark();
    var layouts = try layout.Store.init(testing.allocator, .u64);
    defer layouts.deinit();
    var join_ids = body_clone.JoinParamIndex.init(testing.allocator);
    defer join_ids.deinit();
    const join_id = join_ids.freshJoinPoint();

    const value = try store.addLocal(.{ .layout_idx = .u64 });
    const sum = try store.addLocal(.{ .layout_idx = .u64 });
    const alias = try store.addLocal(.{ .layout_idx = .u64 });
    const reread = try store.addLocal(.{ .layout_idx = .u64 });
    const kept = try store.addLocal(.{ .layout_idx = .u64 });
    const dead_reread = try store.addLocal(.{ .layout_idx = .u64 });
    const dead_sum = try store.addLocal(.{ .layout_idx = .u64 });
    const dead_kept = try store.addLocal(.{ .layout_idx = .u64 });

    // `reread` reads `alias`, and both exist only for the write to
    // `dead_reread`. `sum` is computed by a low-level that can crash, which
    // stays even though its only read is a deleted write. `kept` is also
    // returned.
    const jump = try store.addCFStmt(.{ .jump = .{ .target = join_id } }, .test_fixture);
    const write_kept = try store.addCFStmt(.{ .set_local = .{ .target = dead_kept, .value = kept, .mode = .initialize_join_param, .next = jump } }, .test_fixture);
    const write_sum = try store.addCFStmt(.{ .set_local = .{ .target = dead_sum, .value = sum, .mode = .initialize_join_param, .next = write_kept } }, .test_fixture);
    const write_reread = try store.addCFStmt(.{ .set_local = .{ .target = dead_reread, .value = reread, .mode = .initialize_join_param, .next = write_sum } }, .test_fixture);
    const define_kept = try store.addCFStmt(.{ .assign_ref = .{ .target = kept, .op = LIR.RefOp.local(value), .next = write_reread } }, .test_fixture);
    const define_reread = try store.addCFStmt(.{ .assign_ref = .{ .target = reread, .op = LIR.RefOp.local(alias), .next = define_kept } }, .test_fixture);
    const define_alias = try store.addCFStmt(.{ .assign_ref = .{ .target = alias, .op = LIR.RefOp.local(value), .next = define_reread } }, .test_fixture);
    const define_sum = try store.addLowLevelStmt(sum, .num_int_add_crash_on_overflow, &.{ value, value }, define_alias, .test_fixture);
    const body = try store.addCFStmt(.{ .ret = .{ .value = kept } }, .test_fixture);
    const join = try store.addCFStmt(.{ .join = .{
        .id = join_id,
        .params = try store.addLocalSpan(&.{ dead_reread, dead_sum, dead_kept }),
        .body = body,
        .remainder = define_sum,
    } }, .test_fixture);
    const proc = try store.addProcSpec(.{
        .name = store.freshSyntheticSymbol(),
        .identity = LIR.ProcIdentity.forTest(0),
        .args = try store.addLocalSpan(&.{value}),
        .frame_locals = try store.addLocalSpan(&.{ value, sum, alias, reread, kept, dead_reread, dead_sum, dead_kept }),
        .body = .some(join),
        .ret_layout = .u64,
    }, .none);
    try store.recordBodyChunk(proc, body_mark);

    var metrics: passes.ParallelMetrics = .{};
    try passes.run(testing.allocator, &store, &layouts, .prune_join_params, null, &metrics);

    try testing.expectEqual(join, store.getProcSpecImmediate(proc).body.get().?);
    const pruned = store.getCFStmtImmediate(join).join;
    try testing.expectEqual(@as(usize, 0), store.getLocalSpan(pruned.params).len);
    try testing.expectEqual(define_sum, pruned.remainder);
    try testing.expectEqual(define_kept, store.getCFStmtImmediate(define_sum).assign_low_level.next);
    try testing.expectEqual(jump, store.getCFStmtImmediate(define_kept).assign_ref.next);
}

test "LIR proc pass prunes a join parameter whose only reader is a dead definition" {
    const LIR = core.LIR;
    var store = core.LirStore.init(testing.allocator);
    defer store.deinit();
    const body_mark = store.bodyMark();
    var layouts = try layout.Store.init(testing.allocator, .u64);
    defer layouts.deinit();
    var join_ids = body_clone.JoinParamIndex.init(testing.allocator);
    defer join_ids.deinit();
    const join_id = join_ids.freshJoinPoint();

    const value = try store.addLocal(.{ .layout_idx = .u64 });
    const unread = try store.addLocal(.{ .layout_idx = .u64 });
    const kept = try store.addLocal(.{ .layout_idx = .u64 });
    const alias = try store.addLocal(.{ .layout_idx = .u64 });

    // The join body binds `unread` to `alias`, which nothing reads, so
    // `unread` is unread too, and both its write and the alias go. `kept` is
    // read, but the one jump always gives it `value`.
    const jump = try store.addCFStmt(.{ .jump = .{ .target = join_id } }, .test_fixture);
    const write_kept = try store.addCFStmt(.{ .set_local = .{ .target = kept, .value = value, .mode = .initialize_join_param, .next = jump } }, .test_fixture);
    const write_unread = try store.addCFStmt(.{ .set_local = .{ .target = unread, .value = value, .mode = .initialize_join_param, .next = write_kept } }, .test_fixture);
    const ret = try store.addCFStmt(.{ .ret = .{ .value = kept } }, .test_fixture);
    const define_alias = try store.addCFStmt(.{ .assign_ref = .{ .target = alias, .op = LIR.RefOp.local(unread), .next = ret } }, .test_fixture);
    const join = try store.addCFStmt(.{ .join = .{
        .id = join_id,
        .params = try store.addLocalSpan(&.{ unread, kept }),
        .body = define_alias,
        .remainder = write_unread,
    } }, .test_fixture);
    const proc = try store.addProcSpec(.{
        .name = store.freshSyntheticSymbol(),
        .identity = LIR.ProcIdentity.forTest(0),
        .args = try store.addLocalSpan(&.{value}),
        .frame_locals = try store.addLocalSpan(&.{ value, unread, kept, alias }),
        .body = .some(join),
        .ret_layout = .u64,
    }, .none);
    try store.recordBodyChunk(proc, body_mark);

    var metrics: passes.ParallelMetrics = .{};
    try passes.run(testing.allocator, &store, &layouts, .prune_join_params, null, &metrics);

    try testing.expectEqual(join, store.getProcSpecImmediate(proc).body.get().?);
    const pruned = store.getCFStmtImmediate(join).join;
    try testing.expectEqual(@as(usize, 0), store.getLocalSpan(pruned.params).len);
    try testing.expectEqual(jump, pruned.remainder);
    try testing.expectEqual(ret, pruned.body);
    try testing.expectEqual(value, store.getCFStmtImmediate(ret).ret.value);
}

test "LIR proc pass keeps the name of a one-value join parameter only for an operand row that names it" {
    const LIR = core.LIR;
    var store = core.LirStore.init(testing.allocator);
    defer store.deinit();
    const body_mark = store.bodyMark();
    var layouts = try layout.Store.init(testing.allocator, .u64);
    defer layouts.deinit();
    const erased_callable = try layouts.insertErasedCallable();
    var join_ids = body_clone.JoinParamIndex.init(testing.allocator);
    defer join_ids.deinit();
    const join_id = join_ids.freshJoinPoint();

    const start = try store.addLocal(.{ .layout_idx = .u64 });
    const closure = try store.addLocal(.{ .layout_idx = erased_callable });
    const amount = try store.addLocal(.{ .layout_idx = .u64 });
    const callee = try store.addLocal(.{ .layout_idx = erased_callable });
    const result = try store.addLocal(.{ .layout_idx = .u64 });
    const sum = try store.addLocal(.{ .layout_idx = .u64 });

    // join(amount, callee): { result = callee(); sum = result + amount; ret sum }
    // amount := start; callee := closure; jump join
    const jump = try store.addCFStmt(.{ .jump = .{ .target = join_id } }, .test_fixture);
    const write_callee = try store.addCFStmt(.{ .set_local = .{ .target = callee, .value = closure, .mode = .initialize_join_param, .next = jump } }, .test_fixture);
    const write_amount = try store.addCFStmt(.{ .set_local = .{ .target = amount, .value = start, .mode = .initialize_join_param, .next = write_callee } }, .test_fixture);
    const ret = try store.addCFStmt(.{ .ret = .{ .value = sum } }, .test_fixture);
    const add = try store.addLowLevelStmt(sum, .num_int_add_wrap, &.{ result, amount }, ret, .test_fixture);
    const call = try store.addCFStmt(.{ .assign_call_erased = .{
        .target = result,
        .data = try store.addStmtRow(LIR.ErasedCallData, .{
            .closure = callee,
            .args = .empty(),
            .arg_plan = try store.internErasedCallArgsPlan(&layouts, &.{}),
        }),
        .next = add,
    } }, .test_fixture);
    const join = try store.addCFStmt(.{ .join = .{
        .id = join_id,
        .params = try store.addLocalSpan(&.{ amount, callee }),
        .body = call,
        .remainder = write_amount,
    } }, .test_fixture);
    const proc = try store.addProcSpec(.{
        .name = store.freshSyntheticSymbol(),
        .identity = LIR.ProcIdentity.forTest(0),
        .args = try store.addLocalSpan(&.{ start, closure }),
        .frame_locals = try store.addLocalSpan(&.{ start, closure, amount, callee, result, sum }),
        .body = .some(join),
        .ret_layout = .u64,
    }, .none);
    try store.recordBodyChunk(proc, body_mark);

    try passes.run(testing.allocator, &store, &layouts, .prune_join_params, null, null);

    const pruned = store.getCFStmtImmediate(join).join;
    try testing.expectEqual(@as(usize, 0), store.getLocalSpan(pruned.params).len);
    try testing.expectEqual(jump, pruned.remainder);
    // The call's operands are in a row, so `callee` is bound once for it.
    // The addition reads `start` itself, so `amount` is not bound at all.
    const bind_callee = store.getCFStmtImmediate(pruned.body).assign_ref;
    try testing.expectEqual(callee, bind_callee.target);
    try testing.expectEqual(closure, bind_callee.op.source);
    try testing.expectEqual(call, bind_callee.next);
    const operands = store.getLocalSpan(store.getCFStmtImmediate(add).assign_low_level.args);
    try testing.expectEqual(result, core.LirStore.GuardedList.at(operands, 0));
    try testing.expectEqual(start, core.LirStore.GuardedList.at(operands, 1));
}

test "LIR proc pass prunes a loop's length that only feeds itself and the switch that updates it" {
    const LIR = core.LIR;
    var store = core.LirStore.init(testing.allocator);
    defer store.deinit();
    const body_mark = store.bodyMark();
    var layouts = try layout.Store.init(testing.allocator, .u64);
    defer layouts.deinit();
    var join_ids = body_clone.JoinParamIndex.init(testing.allocator);
    defer join_ids.deinit();
    const loop_id = join_ids.freshJoinPoint();
    const merge_id = join_ids.freshJoinPoint();

    const start = try store.addLocal(.{ .layout_idx = .u64 });
    const count = try store.addLocal(.{ .layout_idx = .u64 });
    const length = try store.addLocal(.{ .layout_idx = .u64 });
    const next_length = try store.addLocal(.{ .layout_idx = .u64 });
    const grown = try store.addLocal(.{ .layout_idx = .u64 });
    const is_full = try store.addLocal(.{ .layout_idx = .bool });
    const lower = try store.addLocal(.{ .layout_idx = .u64 });

    // loop(count, length): switch count { 0 => ret count, else => {
    //     join merge(next_length): { lower = count - count; length := next_length; count := lower; jump loop }
    //     is_full = length == start
    //     switch is_full { 1 => { next_length := 0 written directly }, else => { grown = length + start; next_length := grown } }
    // } }
    // Nothing but the next length and `is_full` reads `length`.
    const back = try store.addCFStmt(.{ .jump = .{ .target = loop_id } }, .test_fixture);
    const write_count = try store.addCFStmt(.{ .set_local = .{ .target = count, .value = lower, .mode = .initialize_join_param, .next = back } }, .test_fixture);
    const write_length = try store.addCFStmt(.{ .set_local = .{ .target = length, .value = next_length, .mode = .initialize_join_param, .next = write_count } }, .test_fixture);
    const merge_body = try store.addLowLevelStmt(lower, .num_int_sub_crash_on_overflow, &.{ count, count }, write_length, .test_fixture);
    const full_jump = try store.addCFStmt(.{ .jump = .{ .target = merge_id } }, .test_fixture);
    const full = try store.addCFStmt(.{ .assign_literal = .{ .target = next_length, .value = .{ .i64_literal = .{ .value = 0, .layout_idx = .u64 } }, .next = full_jump } }, .test_fixture);
    const grow_jump = try store.addCFStmt(.{ .jump = .{ .target = merge_id } }, .test_fixture);
    const write_grown = try store.addCFStmt(.{ .set_local = .{ .target = next_length, .value = grown, .mode = .initialize_join_param, .next = grow_jump } }, .test_fixture);
    const grow = try store.addLowLevelStmt(grown, .num_int_add_wrap, &.{ length, start }, write_grown, .test_fixture);
    const full_switch = try store.addCFStmt(.{ .switch_stmt = .{ .cond = is_full, .branches = try store.addCFSwitchBranches(&.{.{ .value = 1, .body = full }}), .default_branch = grow } }, .test_fixture);
    const compare = try store.addLowLevelStmt(is_full, .num_is_eq, &.{ length, start }, full_switch, .test_fixture);
    const merge = try store.addCFStmt(.{ .join = .{ .id = merge_id, .params = try store.addLocalSpan(&.{next_length}), .body = merge_body, .remainder = compare } }, .test_fixture);
    const done = try store.addCFStmt(.{ .ret = .{ .value = count } }, .test_fixture);
    const loop_body = try store.addCFStmt(.{ .switch_stmt = .{ .cond = count, .branches = try store.addCFSwitchBranches(&.{.{ .value = 0, .body = done }}), .default_branch = merge } }, .test_fixture);
    const enter = try store.addCFStmt(.{ .jump = .{ .target = loop_id } }, .test_fixture);
    const enter_length = try store.addCFStmt(.{ .set_local = .{ .target = length, .value = start, .mode = .initialize_join_param, .next = enter } }, .test_fixture);
    const enter_count = try store.addCFStmt(.{ .set_local = .{ .target = count, .value = start, .mode = .initialize_join_param, .next = enter_length } }, .test_fixture);
    const loop = try store.addCFStmt(.{ .join = .{ .id = loop_id, .params = try store.addLocalSpan(&.{ count, length }), .body = loop_body, .remainder = enter_count } }, .test_fixture);
    const proc = try store.addProcSpec(.{
        .name = store.freshSyntheticSymbol(),
        .identity = LIR.ProcIdentity.forTest(0),
        .args = try store.addLocalSpan(&.{start}),
        .frame_locals = try store.addLocalSpan(&.{ start, count, length, next_length, grown, is_full, lower }),
        .body = .some(loop),
        .ret_layout = .u64,
    }, .none);
    try store.recordBodyChunk(proc, body_mark);

    try passes.run(testing.allocator, &store, &layouts, .prune_join_params, null, null);

    const pruned = store.getCFStmtImmediate(loop).join;
    const params = store.getLocalSpan(pruned.params);
    try testing.expectEqual(@as(usize, 1), params.len);
    try testing.expectEqual(count, core.LirStore.GuardedList.at(params, 0));
    // The switch on `is_full` decides only the next length, so it goes, and
    // the comparison it read goes with it. The subtraction can crash, so it
    // would stay even if nothing read it.
    const pruned_merge = store.getCFStmtImmediate(store.getCFStmtImmediate(loop_body).switch_stmt.default_branch).join;
    try testing.expectEqual(@as(usize, 0), pruned_merge.params.len);
    try testing.expectEqual(merge_id, store.getCFStmtImmediate(pruned_merge.remainder).jump.target);
    try testing.expectEqual(merge_body, pruned_merge.body);
    try testing.expectEqual(write_count, store.getCFStmtImmediate(merge_body).assign_low_level.next);
}

test "LIR proc pass reads the one value of a join parameter that two joins only pass to each other" {
    const LIR = core.LIR;
    var store = core.LirStore.init(testing.allocator);
    defer store.deinit();
    const body_mark = store.bodyMark();
    var layouts = try layout.Store.init(testing.allocator, .u64);
    defer layouts.deinit();
    var join_ids = body_clone.JoinParamIndex.init(testing.allocator);
    defer join_ids.deinit();
    const loop_id = join_ids.freshJoinPoint();
    const skip_id = join_ids.freshJoinPoint();

    const start = try store.addLocal(.{ .layout_idx = .u64 });
    const count = try store.addLocal(.{ .layout_idx = .u64 });
    const limit = try store.addLocal(.{ .layout_idx = .u64 });
    const skip_limit = try store.addLocal(.{ .layout_idx = .u64 });
    const skip_count = try store.addLocal(.{ .layout_idx = .u64 });
    const limit_read = try store.addLocal(.{ .layout_idx = .u64 });
    const next = try store.addLocal(.{ .layout_idx = .u64 });

    // loop(count, limit): join skip(skip_count, skip_limit): {
    //     count := skip_count; limit := skip_limit; jump loop
    // }
    // switch count { 0 => ret limit, else => {
    //     limit_read = limit; next = count + limit_read
    //     skip_count := next; skip_limit := limit_read; jump skip
    // } }
    const back = try store.addCFStmt(.{ .jump = .{ .target = loop_id } }, .test_fixture);
    const back_limit = try store.addCFStmt(.{ .set_local = .{ .target = limit, .value = skip_limit, .mode = .initialize_join_param, .next = back } }, .test_fixture);
    const back_count = try store.addCFStmt(.{ .set_local = .{ .target = count, .value = skip_count, .mode = .initialize_join_param, .next = back_limit } }, .test_fixture);
    const to_skip = try store.addCFStmt(.{ .jump = .{ .target = skip_id } }, .test_fixture);
    const write_skip_limit = try store.addCFStmt(.{ .set_local = .{ .target = skip_limit, .value = limit_read, .mode = .initialize_join_param, .next = to_skip } }, .test_fixture);
    const write_skip_count = try store.addCFStmt(.{ .set_local = .{ .target = skip_count, .value = next, .mode = .initialize_join_param, .next = write_skip_limit } }, .test_fixture);
    const add = try store.addLowLevelStmt(next, .num_int_add_wrap, &.{ count, limit_read }, write_skip_count, .test_fixture);
    const read_limit = try store.addCFStmt(.{ .assign_ref = .{ .target = limit_read, .op = .local(limit), .next = add } }, .test_fixture);
    const done = try store.addCFStmt(.{ .ret = .{ .value = limit } }, .test_fixture);
    const test_count = try store.addCFStmt(.{ .switch_stmt = .{ .cond = count, .branches = try store.addCFSwitchBranches(&.{.{ .value = 0, .body = done }}), .default_branch = read_limit } }, .test_fixture);
    const skip = try store.addCFStmt(.{ .join = .{ .id = skip_id, .params = try store.addLocalSpan(&.{ skip_count, skip_limit }), .body = back_count, .remainder = test_count } }, .test_fixture);
    const enter = try store.addCFStmt(.{ .jump = .{ .target = loop_id } }, .test_fixture);
    const enter_limit = try store.addCFStmt(.{ .set_local = .{ .target = limit, .value = start, .mode = .initialize_join_param, .next = enter } }, .test_fixture);
    const enter_count = try store.addCFStmt(.{ .set_local = .{ .target = count, .value = start, .mode = .initialize_join_param, .next = enter_limit } }, .test_fixture);
    const loop = try store.addCFStmt(.{ .join = .{ .id = loop_id, .params = try store.addLocalSpan(&.{ count, limit }), .body = skip, .remainder = enter_count } }, .test_fixture);
    const proc = try store.addProcSpec(.{
        .name = store.freshSyntheticSymbol(),
        .identity = LIR.ProcIdentity.forTest(0),
        .args = try store.addLocalSpan(&.{start}),
        .frame_locals = try store.addLocalSpan(&.{ start, count, limit, skip_limit, skip_count, limit_read, next }),
        .body = .some(loop),
        .ret_layout = .u64,
    }, .none);
    try store.recordBodyChunk(proc, body_mark);

    try passes.run(testing.allocator, &store, &layouts, .prune_join_params, null, null);

    // `count` starts as `start` too, but the loop changes it, so it stays.
    const pruned = store.getCFStmtImmediate(loop).join;
    const params = store.getLocalSpan(pruned.params);
    try testing.expectEqual(@as(usize, 1), params.len);
    try testing.expectEqual(count, core.LirStore.GuardedList.at(params, 0));
    // Everything that read the limit reads `start`.
    try testing.expectEqual(skip, pruned.body);
    try testing.expectEqual(start, store.getCFStmtImmediate(done).ret.value);
    try testing.expectEqual(start, store.getCFStmtImmediate(read_limit).assign_ref.op.source);
    // Nothing reads the skip join's limit any more, and its count is always
    // `next`.
    const pruned_skip = store.getCFStmtImmediate(skip).join;
    try testing.expectEqual(@as(usize, 0), store.getLocalSpan(pruned_skip.params).len);
    try testing.expectEqual(to_skip, store.getCFStmtImmediate(add).assign_low_level.next);
    try testing.expectEqual(back_count, pruned_skip.body);
    try testing.expectEqual(next, store.getCFStmtImmediate(back_count).set_local.value);
    // The writes of both limits are gone.
    try testing.expectEqual(enter, store.getCFStmtImmediate(enter_count).set_local.next);
    try testing.expectEqual(back, store.getCFStmtImmediate(back_count).set_local.next);
}

test "LIR proc pass keeps join parameters that are read or are procedure arguments" {
    const LIR = core.LIR;
    var store = core.LirStore.init(testing.allocator);
    defer store.deinit();
    const body_mark = store.bodyMark();
    var layouts = try layout.Store.init(testing.allocator, .u64);
    defer layouts.deinit();
    var join_ids = body_clone.JoinParamIndex.init(testing.allocator);
    defer join_ids.deinit();
    const join_id = join_ids.freshJoinPoint();

    const arg = try store.addLocal(.{ .layout_idx = .u64 });
    const read = try store.addLocal(.{ .layout_idx = .u64 });

    const jump = try store.addCFStmt(.{ .jump = .{ .target = join_id } }, .test_fixture);
    const write_read = try store.addCFStmt(.{ .set_local = .{ .target = read, .value = arg, .mode = .initialize_join_param, .next = jump } }, .test_fixture);
    const write_arg = try store.addCFStmt(.{ .set_local = .{ .target = arg, .value = arg, .mode = .initialize_join_param, .next = write_read } }, .test_fixture);
    const body = try store.addCFStmt(.{ .ret = .{ .value = read } }, .test_fixture);
    const join = try store.addCFStmt(.{ .join = .{
        .id = join_id,
        .params = try store.addLocalSpan(&.{ arg, read }),
        .body = body,
        .remainder = write_arg,
    } }, .test_fixture);
    const proc = try store.addProcSpec(.{
        .name = store.freshSyntheticSymbol(),
        .identity = LIR.ProcIdentity.forTest(0),
        .args = try store.addLocalSpan(&.{arg}),
        .frame_locals = try store.addLocalSpan(&.{ arg, read }),
        .body = .some(join),
        .ret_layout = .u64,
    }, .none);
    try store.recordBodyChunk(proc, body_mark);

    var metrics: passes.ParallelMetrics = .{};
    try passes.run(testing.allocator, &store, &layouts, .prune_join_params, null, &metrics);

    try testing.expectEqual(join, store.getProcSpecImmediate(proc).body.get().?);
    try testing.expectEqual(@as(usize, 2), store.getLocalSpan(store.getCFStmtImmediate(join).join.params).len);
    try testing.expectEqual(write_arg, store.getCFStmtImmediate(join).join.remainder);
}

test "LIR proc pass range phase admits a body whose only provable statement is an unsigned comparison" {
    const LIR = core.LIR;
    var store = core.LirStore.init(testing.allocator);
    defer store.deinit();
    const body_mark = store.bodyMark();
    var layouts = try layout.Store.init(testing.allocator, .u64);
    defer layouts.deinit();

    // `10 == 10` with no switch and no arithmetic: the comparison alone is
    // what the range prover decides.
    const lhs = try store.addLocal(.{ .layout_idx = .u64 });
    const rhs = try store.addLocal(.{ .layout_idx = .u64 });
    const equal = try store.addLocal(.{ .layout_idx = .bool });
    const ret = try store.addCFStmt(.{ .ret = .{ .value = equal } }, .test_fixture);
    const compare = try store.addLowLevelStmt(equal, .num_is_eq, &.{ lhs, rhs }, ret, .test_fixture);
    const right = try store.addCFStmt(.{ .assign_literal = .{
        .target = rhs,
        .value = .{ .i64_literal = .{ .value = 10, .layout_idx = .u64 } },
        .next = compare,
    } }, .test_fixture);
    const body = try store.addCFStmt(.{ .assign_literal = .{
        .target = lhs,
        .value = .{ .i64_literal = .{ .value = 10, .layout_idx = .u64 } },
        .next = right,
    } }, .test_fixture);
    const proc = try store.addProcSpec(.{
        .name = store.freshSyntheticSymbol(),
        .identity = LIR.ProcIdentity.forTest(0),
        .args = .empty(),
        .frame_locals = try store.addLocalSpan(&.{ lhs, rhs, equal }),
        .body = .some(body),
        .ret_layout = .bool,
    }, .none);
    try store.recordBodyChunk(proc, body_mark);

    const shapes = store.getProcSpecImmediate(proc).shapes;
    try testing.expect(shapes.unsigned_compare);
    try testing.expect(!shapes.switch_stmt);
    try testing.expect(!shapes.checked_arithmetic);

    try passes.run(testing.allocator, &store, &layouts, .range, null, null);

    const folded = store.getCFStmt(compare);
    try testing.expect(folded == .assign_tag);
    try testing.expectEqual(equal, folded.assign_tag.target);
    try testing.expectEqual(@as(u16, 1), folded.assign_tag.discriminant);
}

test "LIR proc pass range phase admits a body whose only provable statement is a SIMD concat-shift" {
    const LIR = core.LIR;
    var store = core.LirStore.init(testing.allocator);
    defer store.deinit();
    const body_mark = store.bodyMark();
    var layouts = try layout.Store.init(testing.allocator, .u64);
    defer layouts.deinit();

    const lo = try store.addLocal(.{ .layout_idx = .u8x16 });
    const hi = try store.addLocal(.{ .layout_idx = .u8x16 });
    const count = try store.addLocal(.{ .layout_idx = .u8 });
    const shifted = try store.addLocal(.{ .layout_idx = .u8x16 });
    const ret = try store.addCFStmt(.{ .ret = .{ .value = shifted } }, .test_fixture);
    const shift = try store.addLowLevelStmt(shifted, .simd_concat_shift_bytes, &.{ lo, hi, count }, ret, .test_fixture);
    const body = try store.addCFStmt(.{ .assign_literal = .{
        .target = count,
        .value = .{ .i64_literal = .{ .value = 3, .layout_idx = .u8 } },
        .next = shift,
    } }, .test_fixture);
    const proc = try store.addProcSpec(.{
        .name = store.freshSyntheticSymbol(),
        .identity = LIR.ProcIdentity.forTest(0),
        .args = try store.addLocalSpan(&.{ lo, hi }),
        .frame_locals = try store.addLocalSpan(&.{ lo, hi, count, shifted }),
        .body = .some(body),
        .ret_layout = .u8x16,
    }, .none);
    try store.recordBodyChunk(proc, body_mark);

    const shapes = store.getProcSpecImmediate(proc).shapes;
    try testing.expect(shapes.simd_concat_shift);
    try testing.expect(!shapes.switch_stmt);
    try testing.expect(!shapes.checked_arithmetic);
    try testing.expect(!shapes.unsigned_compare);

    try passes.run(testing.allocator, &store, &layouts, .range, null, null);

    try testing.expectEqual(@as(?u5, 3), store.stmtRowOrDefault(store.getCFStmtImmediate(shift).assign_low_level.extra).simd_concat_count);
}

test "LIR store records an unsigned comparison shape only for range-tracked operand layouts" {
    var store = core.LirStore.init(testing.allocator);
    defer store.deinit();

    inline for (.{
        .{ layout.Idx.u8, true },
        .{ layout.Idx.u16, true },
        .{ layout.Idx.u32, true },
        .{ layout.Idx.u64, true },
        .{ layout.Idx.u128, false },
        .{ layout.Idx.i64, false },
        .{ layout.Idx.f64, false },
        .{ layout.Idx.dec, false },
    }) |case| {
        inline for (.{ .num_is_eq, .num_is_lt, .num_is_lte, .num_is_gt, .num_is_gte }) |op| {
            store.shapes = .{};
            const lhs = try store.addLocal(.{ .layout_idx = case[0] });
            const rhs = try store.addLocal(.{ .layout_idx = case[0] });
            const result = try store.addLocal(.{ .layout_idx = .bool });
            const ret = try store.addCFStmt(.{ .ret = .{ .value = result } }, .test_fixture);
            _ = try store.addLowLevelStmt(result, op, &.{ lhs, rhs }, ret, .test_fixture);
            try testing.expectEqual(case[1], store.shapes.unsigned_compare);
        }
    }
}

test "LIR proc pass phases on real threads match serial output at every worker count" {
    for ([_]passes.Phase{ .scalarize, .tag_fusion }) |phase| {
        var serial = if (phase == .scalarize) try Fixture.init() else try fusionFixture(phase);
        defer serial.deinit();
        try passes.run(testing.allocator, &serial.store, &serial.layouts, phase, null, null);
        var reference = std.Io.Writer.Allocating.init(testing.allocator);
        defer reference.deinit();
        try serial.dump(&reference.writer);
        for ([_]usize{ 0, 1, 2, 4, 8 }) |threads| {
            var candidate = if (phase == .scalarize) try Fixture.init() else try fusionFixture(phase);
            defer candidate.deinit();
            var pool = executor.ThreadedTestExecutor{};
            try pool.start(threads);
            defer pool.stop();
            var metrics: passes.ParallelMetrics = .{};
            try passes.run(testing.allocator, &candidate.store, &candidate.layouts, phase, pool.executor(), &metrics);
            var output = std.Io.Writer.Allocating.init(testing.allocator);
            defer output.deinit();
            try candidate.dump(&output.writer);
            try testing.expectEqualStrings(reference.written(), output.written());
        }
    }
}
