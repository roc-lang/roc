//! Where a procedure's LLVM local slots begin and end their lifetimes.
//!
//! Every fixed-size slot lives in the entry block, so without lifetime markers
//! LLVM keeps each one for the whole activation and a frame grows with the sum
//! of its slots instead of their peak. LLVM's stack coloring overlaps slots
//! only through `llvm.lifetime.start` / `llvm.lifetime.end`, so every slot the
//! frame holds gets markers at its storage owner's exact lifetime boundaries.
//! Which slots survive optimization is LLVM's decision, not the backend's:
//! SROA removes a slot only when it can rewrite every access to it, and
//! memcpy optimization moves block copies, so a slot whose LIR lifetime holds
//! no call can still keep its bytes across one. A slot SROA removes takes its
//! markers with it. Only aggregates have slots: a scalar local lives in SSA
//! values.
//!
//! The markers are `lir.StackPlan`'s lifetime boundaries over the explicit LIR
//! control-flow graph, each emitted at the entry of its statement. An end may
//! be reached along a path on which the slot is already dead, which LLVM
//! defines as having no effect.
//!
//! Locals the backend reads or writes outside the statements LIR says access
//! them keep their activation lifetime: procedure arguments, which the
//! prologue writes, every local that takes part in a deferred string-match
//! capture, which the backend materializes lazily, and every local that is
//! metadata of a dynamic local, which each access of that dynamic local reads.
//! A local defined in the caller's result storage, or in a list literal's
//! allocation, has no slot of its own to mark.
const std = @import("std");
const collections = @import("collections");
const lir = @import("lir");

const Allocator = std.mem.Allocator;
const CFStmtId = lir.CFStmtId;
const LocalId = lir.LocalId;
const LirStore = lir.LirStore;
const GuardedList = LirStore.GuardedList;
const StackPlan = lir.StackPlan;
const OptionalU32 = collections.OptionalU32;
const Self = @This();

/// One lifetime intrinsic to emit on a local's slot.
pub const Marker = struct {
    kind: StackPlan.Boundary.Kind,
    local: LocalId,
};

const Entry = struct {
    stmt: u32,
    marker: Marker,

    fn lessThan(_: void, a: Entry, b: Entry) bool {
        if (a.stmt != b.stmt) return a.stmt < b.stmt;
        if (a.marker.kind != b.marker.kind) return @backingInt(a.marker.kind) < @backingInt(b.marker.kind);
        return @backingInt(a.marker.local) < @backingInt(b.marker.local);
    }
};

const Span = struct { start: u32, len: u32 };

allocator: Allocator,
indexes: StackPlan.Indexes,
/// The current procedure's parameters, whose slots the prologue writes.
params: std.AutoHashMapUnmanaged(u32, void) = .empty,
planned: std.ArrayList(CFStmtId) = .empty,
entries: std.ArrayList(Entry) = .empty,
markers: std.ArrayList(Marker) = .empty,
by_stmt: std.AutoHashMapUnmanaged(u32, Span) = .empty,
/// The planned statement of each stack-plan node of the current procedure,
/// absent for a node with none. Read per boundary node, so it starts
/// cleared to absent (zero) for each procedure.
node_stmts: std.ArrayList(OptionalU32) = .empty,
boundaries: std.ArrayList(StackPlan.Boundary) = .empty,

pub fn init(allocator: Allocator) Self {
    return .{ .allocator = allocator, .indexes = StackPlan.Indexes.init(allocator) };
}

pub fn deinit(self: *Self) void {
    self.indexes.deinit();
    self.params.deinit(self.allocator);
    self.planned.deinit(self.allocator);
    self.entries.deinit(self.allocator);
    self.markers.deinit(self.allocator);
    self.by_stmt.deinit(self.allocator);
    self.node_stmts.deinit(self.allocator);
    self.boundaries.deinit(self.allocator);
}

/// Drop the current procedure's markers.
pub fn clear(self: *Self) void {
    self.markers.clearRetainingCapacity();
    self.by_stmt.clearRetainingCapacity();
}

/// The markers to emit at the entry of `stmt`, ends first.
pub fn at(self: *const Self, stmt: CFStmtId) []const Marker {
    const span = self.by_stmt.get(@backingInt(stmt)) orelse return &.{};
    return self.markers.items[span.start..][0..span.len];
}

/// Plan the markers of the procedure body rooted at `root` whose parameter
/// span is `params`. `owners.storageRoot(local)` is the local owning
/// `local`'s bytes, `owners.ownerDefinition(local)` how defining `local`
/// writes them, `owners.ownsSlot(local)` whether `local` owns a nonempty slot
/// in the frame, and `owners.isAccessedOutsideStatements(local)` whether the backend
/// accesses `local` outside the statements LIR says access it.
pub fn plan(self: *Self, store: *const LirStore, root: CFStmtId, params: anytype, owners: anytype) Allocator.Error!void {
    self.clear();
    self.params.clearRetainingCapacity();
    for (0..params.len) |i| try self.params.put(self.allocator, @backingInt(GuardedList.at(params, i)), {});

    var stack_plan = self.indexes.takePlan();
    defer self.indexes.keepPlan(&stack_plan);
    self.planned.clearRetainingCapacity();
    defer self.indexes.clear();
    try stack_plan.addProcGraph(store, &self.indexes, root, &self.planned, Tracked(@TypeOf(owners)){ .params = &self.params, .owners = owners });
    if (stack_plan.values.items.len == 0) return;
    // Views and parts extend their owner's lifetime. A view's definition does
    // not write the owner's bytes; a part's writes its own range of them.
    // StackPlan merges those accesses before solving.
    var index: usize = 0;
    while (index < stack_plan.values.items.len) : (index += 1) {
        const local = stack_plan.values.items[index].local;
        const owner = owners.storageRoot(local);
        if (owner != local) {
            const owner_index = try stack_plan.local(owner);
            stack_plan.values.items[index].representative = owner_index;
            stack_plan.values.items[index].alias_definition = owners.ownerDefinition(local);
        }
    }
    for (stack_plan.values.items) |*value| value.size = 1;
    try stack_plan.solveLifetimes();
    try self.placeMarkers(&stack_plan, root);
}

fn Tracked(comptime Owners: type) type {
    return struct {
        params: *const std.AutoHashMapUnmanaged(u32, void),
        owners: Owners,

        pub fn tracks(self: @This(), local: LocalId) bool {
            const owner = self.owners.storageRoot(local);
            return self.owners.ownsSlot(owner) and !self.owners.isAccessedOutsideStatements(owner) and
                !self.params.contains(@backingInt(owner));
        }

        pub fn statement(_: @This(), _: *StackPlan, _: u32, _: lir.LIR.CFStmt) Allocator.Error!void {}
    };
}

fn placeMarkers(self: *Self, stack_plan: *const StackPlan, root: CFStmtId) Allocator.Error!void {
    try self.node_stmts.resize(self.allocator, stack_plan.nodes.items.len);
    @memset(self.node_stmts.items, .none);
    for (self.planned.items) |stmt| self.node_stmts.items[self.indexes.nodeOf(stmt).?] = .some(@backingInt(stmt));
    self.boundaries.clearRetainingCapacity();
    try stack_plan.appendLifetimeBoundaries(self.indexes.nodeOf(root).?, &self.boundaries);

    self.entries.clearRetainingCapacity();
    for (self.boundaries.items) |boundary| {
        const local = stack_plan.values.items[boundary.value].local;
        const stmt = switch (boundary.kind) {
            .start => self.node_stmts.items[boundary.node].get().?,
            .end => self.statementEntry(stack_plan, boundary.node),
        };
        try self.entries.append(self.allocator, .{ .stmt = stmt, .marker = .{ .kind = boundary.kind, .local = local } });
    }

    std.mem.sort(Entry, self.entries.items, {}, Entry.lessThan);
    var index: usize = 0;
    while (index < self.entries.items.len) {
        const stmt = self.entries.items[index].stmt;
        const start: u32 = @intCast(self.markers.items.len);
        while (index < self.entries.items.len and self.entries.items[index].stmt == stmt) : (index += 1) {
            const marker = self.entries.items[index].marker;
            if (self.markers.items.len > start and std.meta.eql(self.markers.items[self.markers.items.len - 1], marker)) continue;
            try self.markers.append(self.allocator, marker);
        }
        try self.by_stmt.put(self.allocator, stmt, .{ .start = start, .len = @intCast(self.markers.items.len - start) });
    }
}

/// The statement whose entry stands for `node`'s. A pattern-match capture
/// node accesses no slot that has markers and has its arm's body as its only
/// successor, so its entry is that body's.
fn statementEntry(self: *const Self, stack_plan: *const StackPlan, node: u32) u32 {
    if (self.node_stmts.items[node].get()) |stmt| return stmt;
    var successors = stack_plan.nodeSuccessors(node);
    const body = successors.next().?;
    std.debug.assert(successors.next() == null);
    return self.node_stmts.items[body].get().?;
}

test "issue 12505 projected call arguments extend their storage owner's lifetime" {
    const gpa = std.testing.allocator;
    var store = LirStore.init(gpa);
    defer store.deinit();
    var layouts = try @import("layout").Store.init(gpa, .u64);
    defer layouts.deinit();
    const inner = try layouts.putStructFields(&.{ .{ .index = 0, .layout = .u64 }, .{ .index = 1, .layout = .str } });
    const outer = try layouts.putStructFields(&.{.{ .index = 0, .layout = inner }});
    const owner = try store.addLocal(.{ .layout_idx = outer });
    const view = try store.addLocal(.{ .layout_idx = inner });
    const result = try store.addLocal(.{ .layout_idx = .u64 });
    const producer = try store.addProcSpec(.{ .name = .fromRaw(1), .identity = lir.LIR.ProcIdentity.forTest(1), .args = .empty(), .ret_layout = outer }, .none);
    const param = try store.addLocal(.{ .layout_idx = inner });
    const consumer = try store.addProcSpec(.{ .name = .fromRaw(2), .identity = lir.LIR.ProcIdentity.forTest(2), .args = try store.addLocalSpan(&.{param}), .ret_layout = .u64 }, .none);
    const ret = try store.addCFStmt(.{ .ret = .{ .value = result } }, .test_fixture);
    const consume = try store.addCFStmt(.{ .assign_call = .{ .target = result, .proc = consumer, .args = try store.addLocalSpan(&.{view}), .next = ret } }, .test_fixture);
    const project = try store.addCFStmt(.{ .assign_ref = .{ .target = view, .op = lir.LIR.RefOp.field(owner, 0), .next = consume } }, .test_fixture);
    const produce = try store.addCFStmt(.{ .assign_call = .{ .target = owner, .proc = producer, .args = .empty(), .next = project } }, .test_fixture);
    const Owners = struct {
        owner: LocalId,
        view: LocalId,
        pub fn storageRoot(self: @This(), local: LocalId) LocalId {
            return if (local == self.view) self.owner else local;
        }
        pub fn ownerDefinition(_: @This(), _: LocalId) StackPlan.AliasDefinition {
            return .reads;
        }
        /// The `U64` result is a scalar, which has no slot.
        pub fn ownsSlot(self: @This(), local: LocalId) bool {
            return local == self.owner;
        }
        pub fn isAccessedOutsideStatements(_: @This(), _: LocalId) bool {
            return false;
        }
    };
    var lifetimes = Self.init(gpa);
    defer lifetimes.deinit();
    try lifetimes.plan(&store, produce, store.getLocalSpan(.empty()), Owners{ .owner = owner, .view = view });
    try std.testing.expectEqualSlices(Marker, &.{.{ .kind = .start, .local = owner }}, lifetimes.at(produce));
    try std.testing.expectEqual(@as(usize, 0), lifetimes.at(project).len);
    try std.testing.expectEqual(@as(usize, 0), lifetimes.at(consume).len);
    try std.testing.expectEqualSlices(Marker, &.{.{ .kind = .end, .local = owner }}, lifetimes.at(ret));
}
