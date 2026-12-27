//! The compile-time producers each compile-time producer's evaluation reads
//! (design.md "Dependency-Ordered Compile-Time Evaluation"), computed from
//! the lifted program before any of its code is lowered.
//!
//! A producer's evaluation runs the functions its own function reaches
//! through direct calls. The compile-time values those functions read name
//! their producers, so a producer depends on the producers of every value the
//! functions it reaches read. A function referenced as a value runs only when
//! something calls a function value, so it joins a producer's evaluation
//! exactly when that evaluation makes such a call: then every function value
//! the evaluation creates may run, and so may every one a value it reads
//! holds. A value holds the function values its own evaluation creates and
//! those the values that evaluation reads hold, so a function value stays
//! reachable however many values carry it on.
//!
//! What a function reads is one row of the graph, however many producers
//! reach it, so the graph is as large as the code it is computed from. A
//! producer's reads are the producers reached from its row through the rows
//! of functions.
//!
//! The graph over-approximates what any one lowering of the program reads: a
//! value call may reach only some of the function values in scope, and a
//! specialization may drop code the lifted program still has.

const std = @import("std");
const collections = @import("collections");
const base = @import("base");
const check = @import("check");
const Lifted = @import("monotype_lifted/ast.zig");
const Common = @import("common.zig");

const Allocator = std.mem.Allocator;
const checked = check.CheckedModule;

/// One producer: the function its evaluation runs and the value it produces.
pub const Producer = struct {
    fn_id: Lifted.FnId,
    module: checked.ModuleId,
    root: Common.ComptimeProducer,
};

/// A row of the graph: a producer, by its position, or a row that producers
/// share.
pub const Node = enum(u32) { _ };
const NodeColumn = collections.OptionalIndexColumn(Node);

/// What each producer's evaluation reads. The first `producer_count` rows
/// are the producers'; the rest are shared. A row lists the producers whose
/// values it reads and the shared rows whose reads it has too.
pub const Graph = struct {
    producer_count: usize,
    /// Where each row starts in `reads`, then their count.
    starts: []const u32,
    reads: []const Node,

    pub fn deinit(self: *Graph, allocator: Allocator) void {
        allocator.free(self.starts);
        allocator.free(self.reads);
        self.* = undefined;
    }

    /// The reads of row `node`.
    pub fn row(self: *const Graph, node: usize) []const Node {
        return self.reads[self.starts[node]..self.starts[node + 1]];
    }
};

/// Why a function's reads are a producer's.
const Reach = enum(u2) {
    /// The evaluation runs the function and calls no function value: the
    /// values it reads, and what the functions it calls read.
    runs,
    /// The evaluation runs the function and calls function values: also what
    /// every function value it creates, or a value it reads holds, reads
    /// when it runs in turn.
    runs_and_calls_values,
    /// The evaluation calls function values and reads a value the function's
    /// run produces: what every function value that value holds reads when it
    /// runs.
    holds,
};

/// What one function's body does that matters to scheduling.
const Action = union(enum) {
    /// It calls this function directly.
    calls: u32,
    /// It creates this function as a value.
    creates: u32,
    /// It reads this producer's value.
    reads: u32,
};

/// The actions of every function some producer's evaluation reaches.
const Actions = struct {
    /// Where a function's actions are in `items`; empty for a function not
    /// reached.
    spans: []Span,
    items: std.ArrayList(Action) = .empty,
    /// Whether running the function calls a function value, in its own body
    /// or in a function it calls directly.
    calls_values: []bool,

    const Span = struct { start: u32 = 0, len: u32 = 0 };

    fn deinit(self: *Actions, allocator: Allocator) void {
        allocator.free(self.spans);
        self.items.deinit(allocator);
        allocator.free(self.calls_values);
    }

    fn of(self: *const Actions, fn_index: usize) []const Action {
        const span = self.spans[fn_index];
        return self.items.items[span.start..][0..span.len];
    }
};

const ProducerKey = struct {
    module: [32]u8,
    tag: u8,
    index: u32,

    fn of(module: checked.ModuleId, root: Common.ComptimeProducer) ProducerKey {
        return switch (root) {
            .checked => |id| .{ .module = module.bytes, .tag = 0, .index = @backingInt(id) },
            .literal => |id| .{ .module = module.bytes, .tag = 1, .index = @backingInt(id) },
        };
    }
};

/// Build the graph for `producers` over `program`. A value a producer's
/// evaluation can read is always one of `producers`; several producers may
/// name one value, and a read names the first of them.
pub fn build(allocator: Allocator, program: *const Lifted.Program, producers: []const Producer) Allocator.Error!Graph {
    var actions = try collectActions(allocator, program, producers);
    defer actions.deinit(allocator);

    // The node of each function's row for each `Reach`, once something
    // reads it, and the row each shared node is for, in node order.
    const Shared = struct { fn_index: u32, reach: Reach };
    const reach_count = @typeInfo(Reach).@"enum".field_names.len;
    var shared_nodes = try NodeColumn.initFilled(allocator, actions.spans.len * reach_count);
    defer shared_nodes.deinit(allocator);
    var shared = std.ArrayList(Shared).empty;
    defer shared.deinit(allocator);
    var starts = std.ArrayList(u32).empty;
    defer starts.deinit(allocator);
    var reads = std.ArrayList(Node).empty;
    defer reads.deinit(allocator);

    const Rows = struct {
        allocator: Allocator,
        producers: []const Producer,
        shared_nodes: *NodeColumn,
        shared: *std.ArrayList(Shared),
        reads: *std.ArrayList(Node),

        fn addProducer(self: @This(), producer: u32) Allocator.Error!void {
            try self.reads.append(self.allocator, @fromBackingInt(producer));
        }

        fn addShared(self: @This(), fn_index: u32, reach: Reach) Allocator.Error!void {
            const slot = @as(usize, fn_index) * reach_count + @backingInt(reach);
            const node = self.shared_nodes.get(slot) orelse node: {
                const node: Node = @fromBackingInt(@as(u32, @intCast(self.producers.len + self.shared.items.len)));
                try self.shared.append(self.allocator, .{ .fn_index = fn_index, .reach = reach });
                self.shared_nodes.set(slot, node);
                break :node node;
            };
            try self.reads.append(self.allocator, node);
        }
    };
    const rows: Rows = .{
        .allocator = allocator,
        .producers = producers,
        .shared_nodes = &shared_nodes,
        .shared = &shared,
        .reads = &reads,
    };

    for (producers) |producer| {
        const fn_index: u32 = @backingInt(producer.fn_id);
        try starts.append(allocator, @intCast(reads.items.len));
        try rows.addShared(fn_index, if (actions.calls_values[fn_index]) .runs_and_calls_values else .runs);
    }
    // A row can name shared nodes not yet met, whose rows follow it.
    var next: usize = 0;
    while (next < shared.items.len) : (next += 1) {
        const row = shared.items[next];
        try starts.append(allocator, @intCast(reads.items.len));
        for (actions.of(row.fn_index)) |action| switch (row.reach) {
            .runs => switch (action) {
                .calls => |callee| try rows.addShared(callee, .runs),
                .creates => {},
                .reads => |producer| try rows.addProducer(producer),
            },
            .runs_and_calls_values => switch (action) {
                .calls, .creates => |function| try rows.addShared(function, .runs_and_calls_values),
                .reads => |producer| {
                    try rows.addProducer(producer);
                    try rows.addShared(@backingInt(producers[producer].fn_id), .holds);
                },
            },
            .holds => switch (action) {
                .calls => |callee| try rows.addShared(callee, .holds),
                .creates => |function| try rows.addShared(function, .runs_and_calls_values),
                .reads => |producer| try rows.addShared(@backingInt(producers[producer].fn_id), .holds),
            },
        };
    }
    try starts.append(allocator, @intCast(reads.items.len));

    const owned_starts = try starts.toOwnedSlice(allocator);
    errdefer allocator.free(owned_starts);
    return .{ .producer_count = producers.len, .starts = owned_starts, .reads = try reads.toOwnedSlice(allocator) };
}

/// Scan every function the evaluations of `producers` reach, by a call or as
/// a value.
fn collectActions(allocator: Allocator, program: *const Lifted.Program, producers: []const Producer) Allocator.Error!Actions {
    var producer_of = std.AutoHashMap(ProducerKey, u32).init(allocator);
    defer producer_of.deinit();
    for (producers, 0..) |producer, index| {
        const entry = try producer_of.getOrPut(ProducerKey.of(producer.module, producer.root));
        if (!entry.found_existing) entry.value_ptr.* = @intCast(index);
    }

    const fn_count = program.fnCount();
    const spans = try allocator.alloc(Actions.Span, fn_count);
    errdefer allocator.free(spans);
    @memset(spans, .{});
    const calls_values = try allocator.alloc(bool, fn_count);
    errdefer allocator.free(calls_values);
    @memset(calls_values, false);
    var items = std.ArrayList(Action).empty;
    errdefer items.deinit(allocator);

    const queued = try allocator.alloc(bool, fn_count);
    defer allocator.free(queued);
    @memset(queued, false);
    var pending = std.ArrayList(u32).empty;
    defer pending.deinit(allocator);

    const Collector = struct {
        allocator: Allocator,
        program: *const Lifted.Program,
        producer_of: *const std.AutoHashMap(ProducerKey, u32),
        items: *std.ArrayList(Action),
        calls_value: *bool,
        queued: []bool,
        pending: *std.ArrayList(u32),

        fn reach(self: @This(), fn_index: u32) Allocator.Error!void {
            if (self.queued[fn_index]) return;
            self.queued[fn_index] = true;
            try self.pending.append(self.allocator, fn_index);
        }

        pub fn enterExpr(self: @This(), expr_id: Lifted.ExprId) Allocator.Error!Lifted.ExprWalk {
            switch (self.program.getExpr(expr_id).data) {
                .call_proc => |call| {
                    const callee: u32 = @backingInt(Lifted.localDirectCallee(call).?);
                    try self.items.append(self.allocator, .{ .calls = callee });
                    try self.reach(callee);
                },
                .fn_ref => |value| {
                    const fn_index: u32 = @backingInt(value.fn_id);
                    try self.items.append(self.allocator, .{ .creates = fn_index });
                    try self.reach(fn_index);
                },
                .call_value => self.calls_value.* = true,
                .comptime_value => |value| {
                    // The initializer only gives the read its type; a read
                    // runs none of it.
                    const root = self.program.getComptimeValueRoot(value.root);
                    const producer = self.producer_of.get(ProducerKey.of(root.module, root.root)) orelse
                        base.invariant("compile-time code read a value no producer of the program produces", .{});
                    try self.items.append(self.allocator, .{ .reads = producer });
                    return .skip;
                },
                .local, .unit, .@"unreachable", .int_lit, .frac_f32_lit, .frac_f64_lit, .dec_lit, .str_lit, .bytes_lit, .static_data_candidate, .typed_boundary, .row_widen, .list, .tuple, .record, .record_update, .tag, .nominal, .let_, .lambda, .def_ref, .fn_def, .low_level, .field_access, .tuple_access, .structural_eq, .structural_hash, .match_, .if_, .uninitialized, .uninitialized_payload, .if_initialized_payload, .try_sequence, .try_record_sequence, .block, .loop_, .break_, .continue_, .join_point, .jump, .return_, .crash, .checked_error, .comptime_exhaustiveness_failed, .dbg, .expect_err, .expect, .literal_rejected => {},
            }
            return .descend;
        }

        pub fn exitExpr(_: @This(), _: Lifted.ExprId) Allocator.Error!void {}
    };
    for (producers) |producer| {
        const fn_index: u32 = @backingInt(producer.fn_id);
        if (queued[fn_index]) continue;
        queued[fn_index] = true;
        try pending.append(allocator, fn_index);
    }
    while (pending.pop()) |fn_index| {
        const start: u32 = @intCast(items.items.len);
        const fn_id: Lifted.FnId = @fromBackingInt(fn_index);
        switch (program.getFn(fn_id).body) {
            .roc => |body| try Lifted.walkExprs(allocator, program, .{ .expr = body }, Collector{
                .allocator = allocator,
                .program = program,
                .producer_of = &producer_of,
                .items = &items,
                .calls_value = &calls_values[fn_index],
                .queued = queued,
                .pending = &pending,
            }),
            .hosted => {},
        }
        spans[fn_index] = .{ .start = start, .len = @as(u32, @intCast(items.items.len)) - start };
    }

    var actions: Actions = .{ .spans = spans, .items = items, .calls_values = calls_values };
    try closeValueCalls(allocator, &actions);
    return actions;
}

/// Mark every function that directly calls one marked in `calls_values`.
fn closeValueCalls(allocator: Allocator, actions: *Actions) Allocator.Error!void {
    // Each function's callers: those of function `f` are
    // `callers[starts[f]..starts[f + 1]]`.
    const fn_count = actions.spans.len;
    const starts = try allocator.alloc(u32, fn_count + 1);
    defer allocator.free(starts);
    @memset(starts, 0);
    var call_count: usize = 0;
    for (actions.items.items) |action| switch (action) {
        .calls => |callee| {
            starts[callee + 1] += 1;
            call_count += 1;
        },
        .creates, .reads => {},
    };
    for (1..starts.len) |index| starts[index] += starts[index - 1];
    const callers = try allocator.alloc(u32, call_count);
    defer allocator.free(callers);
    const next = try allocator.dupe(u32, starts[0..fn_count]);
    defer allocator.free(next);
    for (0..fn_count) |caller| for (actions.of(caller)) |action| switch (action) {
        .calls => |callee| {
            callers[next[callee]] = @intCast(caller);
            next[callee] += 1;
        },
        .creates, .reads => {},
    };
    var pending = std.ArrayList(u32).empty;
    defer pending.deinit(allocator);
    for (actions.calls_values, 0..) |calls_values, index| if (calls_values) try pending.append(allocator, @intCast(index));
    while (pending.pop()) |callee| {
        for (callers[starts[callee]..starts[callee + 1]]) |caller| {
            if (actions.calls_values[caller]) continue;
            actions.calls_values[caller] = true;
            try pending.append(allocator, caller);
        }
    }
}
